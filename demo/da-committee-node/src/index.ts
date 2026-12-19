#!/usr/bin/env node
import { runDaZstdStartupSelfTest } from "@al-ft/midgard-core/da-compression";
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import { loadRuntimeConfig } from "@al-ft/midgard-core/runtime-config";
import { FOLLOWER_TRANSIENT_EXHAUSTED } from "@al-ft/midgard-l1-follower";

import { createCommitteeApiServer } from "./api/server.js";
import { type LoadedCommitteeConfig } from "./config.committee-config.js";
import { loadCommitteeConfig } from "./config.load-committee-config.js";
import { committeeFailureExit } from "./config-refusal-exit.js";
import { DaPeerRegistry } from "./da/libp2p/DaPeerRegistry.js";
import {
  type CommitteeNodeLocalSetup,
  openCommitteeNodeRuntime,
} from "./node-runtime.js";
import { loadDaSigner, validateDaSignerMembership } from "./signer.js";
import { listenStartingServer, retryStartup, startOrHold } from "./startup.js";
import type { PostgresStoreInstanceLockEvents } from "./store/postgres.instance-lock.js";
import { transientExhaustionExit } from "./transient-exhaustion.js";

/** Why the store's instance lock refuses work. */
type StoreLockRefusal =
  | "store_instance_lock_reacquiring"
  | "store_instance_lock_held_elsewhere"
  | "store_instance_lock_failed";

const main = async (): Promise<void> => {
  loadRuntimeConfig();
  if (process.argv.includes("--help")) {
    printHelp();
    return;
  }
  // No port serves `/readyz` before the configuration loads: a failure exits
  // non-zero, a role L1 refusal 78 with its reason (config-refusal-exit.ts).
  const config = await loadCommitteeConfig();
  const write = (line: string): void => {
    process.stderr.write(line);
  };
  const exit = (code: number): void => process.exit(code);
  // eslint-disable-next-line prefer-const -- the shutdown, once it is built
  let shutdownOnExit: (() => Promise<void>) | undefined;
  const exhausted = transientExhaustionExit({
    write,
    shutdown: () => shutdownOnExit,
    exit,
  });

  // Why the store's instance lock refuses work, while it does: readiness
  // names the reason, and the lock keeps trying until it fails
  // (`store_instance_lock_failed`), the process exiting only when exhausted.
  let storeLockRefusal: StoreLockRefusal | undefined;
  const storeLockEvents: PostgresStoreInstanceLockEvents = {
    // Postgres went away: refuse work until the lock is held again.
    onInstanceLockSuspended: (error) => {
      storeLockRefusal = "store_instance_lock_reacquiring";
      write(
        `${JSON.stringify({ event: "committee_store_instance_lock_suspended", error: error.message })}\n`,
      );
    },
    // Another live process holds the lock: this one is the passive member
    // and takes over when that process's session ends.
    onInstanceLockHeldElsewhere: (error) => {
      storeLockRefusal = "store_instance_lock_held_elsewhere";
      write(
        `${JSON.stringify({ event: "committee_store_instance_lock_passive", error: error.message })}\n`,
      );
    },
    // Not taken again. Postgres unreachable past the reacquire budget
    // exits non-zero; a failure that is not transient is refused, the
    // process up, until it is restarted.
    onInstanceLockFailed: (error) => {
      storeLockRefusal = "store_instance_lock_failed";
      write(
        `${JSON.stringify({ event: "committee_store_instance_lock_failed", exhausted: error.exhausted, error: error.message })}\n`,
      );
      if (error.exhausted)
        exhausted({
          source: "store_instance_lock",
          reason: "store_instance_lock_failed",
          detail: error.message,
        });
    },
    onInstanceLockRestored: () => {
      storeLockRefusal = undefined;
      write(
        `${JSON.stringify({ event: "committee_store_instance_lock_restored" })}\n`,
      );
    },
  };

  // Dependencies that are down or not up yet are waited for, within the
  // startup budget; past it the process exits non-zero and its supervisor
  // restarts it. A failure no wait is known to repair holds the process up,
  // unready (`startupFailureOutcome`).
  const starting = await listenStartingServer(config.apiPort, config.apiHost);
  const onFollowerExhausted = (detail: string) =>
    exhausted({
      source: "l1_follower",
      reason: FOLLOWER_TRANSIENT_EXHAUSTED,
      detail,
    });
  const runtime = await startOrHold(starting, write, async () => {
    // Decoder-first rollout means every committee node must be capable of
    // safely decoding zstd envelopes before any producer is flipped.
    await runDaZstdStartupSelfTest();
    const setup = await loadLocalSetup(config);
    return retryStartup({
      attempt: () =>
        openCommitteeNodeRuntime(
          setup,
          storeLockEvents,
          onFollowerExhausted,
          exit,
        ),
      onFailure: (reason) => starting.setReason(reason),
      write,
    });
  });
  // Held: the starting server keeps the process up until it is restarted.
  if (runtime === undefined) return;

  // Assigned once the API server is built; shutdown closes it if it is.
  // eslint-disable-next-line prefer-const
  let api: ReturnType<typeof createCommitteeApiServer> | undefined;
  const shutdown = async (): Promise<void> => {
    await api?.close();
    await runtime.stop();
  };
  shutdownOnExit = shutdown;
  const stopOnSignal = (): void => {
    void shutdown().then(() => exit(0));
  };
  process.once("SIGINT", stopOnSignal);
  process.once("SIGTERM", stopOnSignal);

  await starting.close();
  api = createCommitteeApiServer({
    readiness: async () => {
      const snapshot = await runtime.readiness();
      const reasons = [
        ...snapshot.reasons,
        ...(storeLockRefusal === undefined ? [] : [storeLockRefusal]),
      ];
      return {
        ready: reasons.length === 0,
        reasons,
        l1Source: snapshot.l1Source,
        poolReadStartedAt: snapshot.poolReadStartedAt,
        deployment: { hubOraclePolicyId: config.hubOraclePolicyId },
        peer: {
          localPeerId: runtime.member.network!.node.peerId.toString(),
          signerIndex: config.signerIndex,
        },
      };
    },
    // Liveness and the member's health numbers.
    health: runtime.health,
    manifest: config.deploymentManifest,
  });
  await api.listen(config.apiPort, config.apiHost);
  process.stdout.write(
    `da-committee-node listening on http://${config.apiHost}:${config.apiPort.toString()}\n`,
  );
};

/**
 * Everything checked and loaded before any dependency is touched. A failure
 * here is the configuration's or the key material's: no restart repairs it,
 * so the process holds, unready.
 */
const loadLocalSetup = async (
  config: LoadedCommitteeConfig,
): Promise<CommitteeNodeLocalSetup> => {
  if (
    config.signerKeySource === undefined ||
    config.signerIndex === undefined
  ) {
    throw new Error(
      "da-committee-node requires DA_SIGNER_KEY_SOURCE and DA_SIGNER_INDEX: every member signs",
    );
  }
  const signer = await loadDaSigner(config.signerKeySource);
  // The committee's keys and hash, and this signer's seat among them.
  validateDaSignerMembership({
    daParams: config.daParams,
    signer,
    signerIndex: config.signerIndex,
  });
  if (config.daTransport.kind !== "libp2p") {
    throw new Error("da-committee-node requires libp2p DA transport mode");
  }
  if (config.libp2pPrivateKeySource === undefined) {
    throw new Error(
      "da-committee-node libp2p mode requires DA_LIBP2P_PRIVATE_KEY_SOURCE",
    );
  }
  const daIdentity = await loadDaLibp2pIdentity(config.libp2pPrivateKeySource);
  const daPeerRegistry = DaPeerRegistry.fromConfig(config.daTransport);
  const member = daPeerRegistry.requireKnownPeer(daIdentity.peerId);
  if (member.signerIndex !== config.signerIndex) {
    throw new Error(
      "DA libp2p identity and DA_SIGNER_INDEX name different members",
    );
  }
  return {
    config,
    signer,
    signerIndex: config.signerIndex,
    daIdentity,
    daPeerRegistry,
  };
};

const printHelp = (): void => {
  process.stdout.write(`da-committee-node

Usage:
  da-committee-node                              run the committee member: its API, libp2p node and tick

Required configuration follows demo/da-committee-node/docs/da-committee-node-architecture.md in the repository.
The member keeps blob files under DA_BLOB_STORE_PATH and checks block roots with
the native owner binary (MPF_NATIVE_OWNER_BINARY_PATH, pinned by
MPF_NATIVE_OWNER_BINARY_SHA256).
Availability challenge response requires DA_AVAILABILITY_SUBMITTER_KEY_SOURCE for a funded Cardano wallet.
The committee reads L1 through its own chain follower on the local node:
L1_ORIGIN, the native ledger (L1_NODE_SOCKET_PATH,
L1_NODE_CONFIG_PATH and L1_NODE_TRANSPORT_BINARY_PATH) and
the deployment's hubOracleOneShot. Until all are set it holds, unready, at startup.
The availability responder reads and submits through the same follower; no
chain index (Kupo, Ogmios) is configured.
`);
};

main().catch((error) => {
  const { code, line } = committeeFailureExit(error);
  process.stderr.write(line);
  process.exit(code);
});
