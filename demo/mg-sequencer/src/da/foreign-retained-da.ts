import { DA_BLOCK_MAX_BYTES } from "@al-ft/midgard-core/da-blob";
import {
  decodeCelestiaDaCommitment,
  shareCommitmentV0,
} from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Clock, Effect } from "effect";

import { ForeignBlockVerificationError } from "../mpf/verified-block-import.js";
import { ContractDeploymentIdentity } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  computeDaPayloadRoots,
  headerCounts,
  headerRoots,
  type PayloadCountSet,
  rootMismatches,
} from "../workers/commit-block-header/da-payload.compute-da-payload-roots.js";
import { resolveCelestiaDaReader } from "./da-backend.js";
import { fetchFromCommittee } from "./da-thread.fetch.js";

/** Commitment verification authority: either committee-v1 geometry or celestia-v1 namespace. */
export type ForeignDaCommitmentAuthority =
  | SDKDa.DaPayloadAvailabilityAuthority
  | Readonly<{ readonly celestiaNamespace: Buffer }>;

/**
 * The block's state-queue DA commitment and optional availability challenge,
 * together with the deployment authority its commitment is verified against.
 */
export type ForeignDaBinding = Readonly<{
  daCommitment: string;
  availabilityChallenge: SDK.DaAvailabilityChallengeStatus | null;
  authority: () => ForeignDaCommitmentAuthority;
}>;

/** Verifies candidate block bytes against the block's on-chain `da_commitment` for either DA scheme. */
export const verifyForeignDaCommitmentBinding = (input: {
  readonly daCommitment: string;
  readonly availabilityChallenge?: SDK.DaAvailabilityChallengeStatus | null;
  readonly authority: ForeignDaCommitmentAuthority;
  readonly headerHash: string;
  readonly payload: Uint8Array;
}): boolean => {
  if ("celestiaNamespace" in input.authority) {
    try {
      const { shareCommitment } = decodeCelestiaDaCommitment(
        Buffer.from(input.daCommitment, "hex"),
      );
      return shareCommitmentV0(
        input.authority.celestiaNamespace,
        input.payload,
      ).equals(shareCommitment);
    } catch {
      return false;
    }
  }
  return (
    SDKDa.daPayloadAvailabilityBinding({
      daCommitment: input.daCommitment,
      availabilityChallenge: input.availabilityChallenge,
      authority: input.authority,
      headerHash: input.headerHash,
      payload: input.payload,
    }) === "bound"
  );
};

/** Acquire untrusted public bytes through the existing authenticated libp2p
 * transport. Peer metadata and signatures confer no block validity. A peer's
 * substituted body is skipped; only canonical-header-bound content leaves
 * this boundary, and the caller still must perform ordinary full replay.
 *
 * Every committed queue node carries a pre-commit `da_commitment`; a peer's
 * body must rebuild that commitment (`bound`), or the next peer is asked.
 */
export const fetchForeignRetainedDa = (
  headerHash: string,
  header: SDK.Header,
  options: Readonly<{
    binding?: ForeignDaBinding;
  }> = {},
) =>
  Effect.gen(function* () {
    const missing = (detail: string) =>
      new ForeignBlockVerificationError({
        foreignHeaderHash: headerHash,
        reason: "missing",
        detail,
      });
    const identity = yield* ContractDeploymentIdentity;
    const { binding } = options;
    const daCommitment = binding?.daCommitment ?? "";
    const availabilityChallenge = binding?.availabilityChallenge ?? null;
    const verifyDecodedPayload = (payloadBytes: Buffer, maxBytes: number) =>
      Effect.gen(function* () {
        if (payloadBytes.length > maxBytes)
          return yield* Effect.fail(
            missing("foreign public DA exceeds its admitted byte bound"),
          );
        const view = yield* Effect.tryPromise(() =>
          SDKDa.decodeDaBlockView(payloadBytes),
        );
        const roots = yield* computeDaPayloadRoots(view, header.utxosRoot);
        if (rootMismatches(headerRoots(header), roots).length !== 0)
          return yield* Effect.fail(
            missing("foreign peer body is not bound to canonical commitments"),
          );
        const counts: PayloadCountSet = {
          depositCount: BigInt(view.deposits.length),
          withdrawalCount: BigInt(view.withdrawals.length),
          forcedTransactionCount: BigInt(view.forced_transactions.length),
          l2TransactionCount: BigInt(view.transactions.length),
          totalEventCount: BigInt(
            view.deposits.length +
              view.withdrawals.length +
              view.forced_transactions.length +
              view.transactions.length,
          ),
          transitionStepCount: BigInt(view.transition_trace.length),
          validationTraceCount: 0n,
        };
        const expectedHeaderCounts = headerCounts(header);
        for (const key of Object.keys(counts) as (keyof PayloadCountSet)[]) {
          if (counts[key] !== expectedHeaderCounts[key])
            return yield* Effect.fail(
              missing(
                "foreign peer counts are not bound to canonical commitments",
              ),
            );
        }
        return { payloadBytes, view, roots, bound: true };
      });

    const celestiaReader = yield* Effect.try({
      try: () => resolveCelestiaDaReader(identity),
      catch: (cause) =>
        missing(
          `foreign Celestia DA configuration unavailable: ${String(cause)}`,
        ),
    });
    if (celestiaReader !== undefined) {
      if (daCommitment.length === 0) {
        return yield* Effect.fail(
          missing(
            "foreign Celestia DA fetch requires an on-chain da_commitment",
          ),
        );
      }
      const verified = yield* Effect.tryPromise({
        try: () =>
          celestiaReader.fetch({
            headerHash,
            daCommitment: Buffer.from(daCommitment, "hex"),
            challengeStatus: null,
          }),
        catch: (cause) =>
          missing(`foreign Celestia DA fetch failed: ${String(cause)}`),
      });
      return yield* verifyDecodedPayload(
        verified.payloadEnvelopeCbor,
        celestiaReader.maxEnvelopeBytes,
      ).pipe(
        Effect.mapError((cause) =>
          cause instanceof ForeignBlockVerificationError
            ? cause
            : missing(
                `foreign Celestia DA verification failed: ${String(cause)}`,
              ),
        ),
      );
    }

    if (daCommitment.length === 0) {
      return yield* Effect.fail(
        missing("foreign public DA fetch requires an on-chain da_commitment"),
      );
    }
    const authority =
      binding !== undefined
        ? yield* Effect.try({
            try: () => binding.authority(),
            catch: (cause) =>
              missing(
                `the deployment's availability parameters are unavailable: ${String(cause)}`,
              ),
          })
        : undefined;
    if (
      authority === undefined ||
      "celestiaNamespace" in authority ||
      authority.deploymentIdentity !== identity.hubOraclePolicyId
    )
      return yield* Effect.fail(
        missing(
          "foreign public DA deployment binding differs from the active manifest",
        ),
      );
    const bytes = yield* fetchFromCommittee({
      type: "fetch",
      headerHash,
      daCommitment,
      availabilityChallenge,
      authority,
    }).pipe(
      Effect.mapError((cause) =>
        missing(
          `foreign public DA unavailable or unauthenticated: ${String(cause)}`,
        ),
      ),
    );
    return yield* verifyDecodedPayload(bytes, DA_BLOCK_MAX_BYTES).pipe(
      Effect.mapError((cause) =>
        cause instanceof ForeignBlockVerificationError
          ? cause
          : missing(`foreign public DA verification failed: ${String(cause)}`),
      ),
    );
  });

/** The first wait after a failed foreign DA fetch; it doubles per failure. */
export const FOREIGN_DA_RETRY_BASE_MS = 1_000;
/** The longest wait between foreign DA fetches of one header. */
export const FOREIGN_DA_RETRY_MAX_MS = 60_000;
/** Headers the memo remembers; the oldest is forgotten past this. */
const FOREIGN_DA_MEMO_LIMIT = 1_024;

type Attempt = Readonly<{ atMs: number; failures: number }>;

/** Keeps `map` to `FOREIGN_DA_MEMO_LIMIT` keys, forgetting the oldest. */
const bounded = <V>(map: Map<string, V>) => {
  for (const oldest of map.keys()) {
    if (map.size <= FOREIGN_DA_MEMO_LIMIT) break;
    map.delete(oldest);
  }
};

/**
 * A per-header next-attempt memo for foreign DA fetches: after a failed
 * fetch, the header is not fetched again (no peer is asked) before its next
 * attempt time, which backs off exponentially from
 * `FOREIGN_DA_RETRY_BASE_MS` to `FOREIGN_DA_RETRY_MAX_MS`; a fetch that
 * succeeds forgets the header. Time is read from the Effect clock; nothing
 * sleeps: a fetch asked for early fails `missing` at once.
 */
export const foreignDaFetchMemo = () => {
  const attempts = new Map<string, Attempt>();
  const fetch = (
    headerHash: string,
    header: SDK.Header,
    binding?: ForeignDaBinding,
  ) =>
    Effect.gen(function* () {
      const now = yield* Clock.currentTimeMillis;
      const last = attempts.get(headerHash);
      if (last !== undefined && now < last.atMs)
        return yield* Effect.fail(
          new ForeignBlockVerificationError({
            foreignHeaderHash: headerHash,
            reason: "missing",
            detail: `foreign public DA fetch of ${headerHash} backs off ${(last.atMs - now).toString()} ms after ${last.failures.toString()} failed attempts`,
          }),
        );
      const fetched = yield* Effect.either(
        fetchForeignRetainedDa(headerHash, header, {
          ...(binding === undefined ? {} : { binding }),
        }),
      );
      if (fetched._tag === "Right") {
        attempts.delete(headerHash);
        return fetched.right;
      }
      const failures = (last?.failures ?? 0) + 1;
      attempts.delete(headerHash);
      attempts.set(headerHash, {
        atMs:
          (yield* Clock.currentTimeMillis) +
          Math.min(
            FOREIGN_DA_RETRY_BASE_MS * 2 ** Math.min(failures - 1, 30),
            FOREIGN_DA_RETRY_MAX_MS,
          ),
        failures,
      });
      bounded(attempts);
      return yield* Effect.fail(fetched.left);
    });
  return fetch;
};
