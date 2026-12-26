import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { Duration, Effect } from "effect";

import { startDaLibp2pRetainedPayloadServerFromEnv } from "../da/libp2p-producer.create-da-libp2p-producer-transport.js";
import type {
  DaRetainedPayloadServer,
  DaRetainedPayloadServerLookups,
} from "../da/libp2p-producer.parse-committee-peers.js";
import { isRetryableProviderError } from "../provider-retry.js";
import {
  retryStartupStep,
  type StartupStepFailedError,
} from "../services/startup-waiting.js";

export const logStartupFailure = (message: string) => (error: unknown) =>
  Effect.logError(`${message}: ${formatUnknownError(error)}`);

/**
 * Runs a provider-backed startup step, waiting out a retryable provider
 * failure (`isRetryableProviderError`) every `retryDelayMs` for at most
 * `maxAttempts` attempts under the named reason. Any other failure, or the
 * last attempt's, fails the step (`StartupStepFailedError`).
 */
export const runStartupProviderStepWithRetry = <A, E, R>(
  key: string,
  step: Effect.Effect<A, E, R>,
  options: Readonly<{
    maxAttempts: number;
    retryDelayMs: number;
    reason: string | ((error: E) => string);
  }>,
): Effect.Effect<A, StartupStepFailedError, R> => {
  const retryDelayMs = Math.max(0, Math.floor(options.retryDelayMs));
  return retryStartupStep(step, {
    key,
    reason: options.reason,
    retryable: isRetryableProviderError,
    budget: { maxAttempts: options.maxAttempts },
    initialMs: retryDelayMs,
    maxMs: retryDelayMs,
  });
};

/** The retained-payload server's last known state. A start failure never
 * stops the node: the thread retries forever, warning on every attempt. */
export type RetainedPayloadServerStatus = Readonly<
  | { state: "starting" }
  | { state: "serving"; since: string }
  | { state: "not_configured"; reason: string }
  | {
      state: "retrying";
      since: string;
      attempts: number;
      lastError: string;
      retryInMs: number;
    }
>;
export const RETAINED_PAYLOAD_SERVER_RETRY_INITIAL_MS = 5_000;
export const RETAINED_PAYLOAD_SERVER_RETRY_MAX_MS = 60_000;

let status: RetainedPayloadServerStatus = { state: "starting" };
/** Read by readiness and operators; see {@link RetainedPayloadServerStatus}. */
export const retainedPayloadServerStatus = (): RetainedPayloadServerStatus =>
  status;

export const retainedPayloadServerThread = (
  lookups: DaRetainedPayloadServerLookups,
  options: {
    readonly start?: typeof startDaLibp2pRetainedPayloadServerFromEnv;
    readonly retryInitialMs?: number;
    readonly retryMaxMs?: number;
    readonly onStarted?: (
      server: DaRetainedPayloadServer,
    ) => Effect.Effect<void>;
    readonly onStopped?: () => Effect.Effect<void>;
  } = {},
): Effect.Effect<void, never> =>
  // A start in flight is not interrupted: libp2p would finish binding its
  // listener with nothing left to close it, and the open listener keeps a
  // stopping node's process alive. The node waits for the attempt and then
  // closes what it started.
  Effect.uninterruptibleMask((restore) =>
    Effect.gen(function* () {
      const start = options.start ?? startDaLibp2pRetainedPayloadServerFromEnv;
      const initialMs =
        options.retryInitialMs ?? RETAINED_PAYLOAD_SERVER_RETRY_INITIAL_MS;
      const maxMs = options.retryMaxMs ?? RETAINED_PAYLOAD_SERVER_RETRY_MAX_MS;
      status = { state: "starting" };
      let since: string | undefined;
      for (let attempts = 1; ; attempts += 1) {
        const started = yield* Effect.either(
          Effect.tryPromise({
            try: () => start(lookups),
            catch: (cause) => cause,
          }),
        );
        if (started._tag === "Right") return started.right;
        since ??= new Date().toISOString();
        const retryInMs = Math.min(maxMs, initialMs * 2 ** (attempts - 1));
        const lastError = formatUnknownError(started.left, {
          includeCause: true,
        });
        status = { state: "retrying", since, attempts, lastError, retryInMs };
        yield* Effect.logWarning(
          `DA libp2p retained-payload server failed to start (attempt ${attempts.toString()}); retrying in ${retryInMs.toString()}ms: ${lastError}`,
        ).pipe(
          Effect.annotateLogs({
            event: "da_retained_payload_server_retry",
            attempts,
            retryInMs,
          }),
        );
        yield* restore(Effect.sleep(Duration.millis(retryInMs)));
      }
    }).pipe(
      Effect.flatMap((server) => {
        status = server.configured
          ? { state: "serving", since: new Date().toISOString() }
          : {
              state: "not_configured",
              reason: server.reason ?? "not configured",
            };
        const log = server.configured
          ? Effect.logInfo(
              `Node libp2p server listening deployment_fingerprint=${server.deploymentFingerprint},local_peer_id=${server.localPeerId},listen=${server.listenMultiaddrs?.join(",") ?? ""},announce=${server.announceMultiaddrs?.join(",") ?? ""}${
                server.ephemeralIdentity === true
                  ? " (ephemeral peer identity; set P2P_PRIVATE_KEY_SOURCE or DA_LIBP2P_PRIVATE_KEY_SOURCE for a stable peerId across restarts)"
                  : ""
              }`,
            )
          : Effect.logInfo(
              `Node libp2p server skipped: ${server.reason ?? "not configured"}`,
            );
        if (!server.configured) return log;
        const stopAll = (options.onStopped ?? (() => Effect.void))().pipe(
          Effect.zipRight(
            server.close === undefined
              ? Effect.void
              : Effect.tryPromise({
                  try: () => server.close!(),
                  catch: (error) => error,
                }).pipe(
                  Effect.catchAll((error) =>
                    Effect.logWarning(
                      `DA libp2p retained-payload server stop failed: ${formatUnknownError(error)}`,
                    ),
                  ),
                ),
          ),
        );
        // A node stopped while the server bound skips the start hook. Once
        // begun, the hook is not interrupted, so it must end on its own:
        // what it starts is in place for `onStopped` to close.
        return log.pipe(
          Effect.zipRight(Effect.allowInterrupt),
          Effect.zipRight(
            options.onStarted !== undefined
              ? options.onStarted(server)
              : Effect.void,
          ),
          Effect.zipRight(restore(Effect.never)),
          Effect.ensuring(stopAll),
        );
      }),
    ),
  );
