import { DatabaseSync } from "node:sqlite";

import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { L1FollowerProvider } from "@al-ft/midgard-l1-follower/provider";
import type { Emulator } from "@lucid-evolution/lucid";
import { expect, vi } from "vitest";

import type { WatcherOperationsMetrics } from "../../src/runtime/operations-observability.js";
import type { createEmulatorChainTransport } from "./emulator-chain-transport.js";

/**
 * Skip kernel fdatasync on throwaway test SQLite stores (`PRAGMA synchronous =
 * OFF`) so replaying the 2,161-block finality horizon does not pay 2,800 disk
 * flushes while keeping every WAL, transaction, FK and corruption check intact.
 */
export const disableTestSqliteFsync = () => {
  const exec = DatabaseSync.prototype.exec;
  return vi.spyOn(DatabaseSync.prototype, "exec").mockImplementation(function (
    this: DatabaseSync,
    sql: string,
  ) {
    return exec.call(
      this,
      sql.replace(
        /PRAGMA\s+synchronous\s*=\s*FULL/giu,
        "PRAGMA synchronous = OFF",
      ),
    );
  });
};

export const bindFollowerProviderToEmulator = (provider: Emulator): void => {
  vi.spyOn(
    L1FollowerProvider.prototype,
    "getProtocolParameters",
  ).mockImplementation(() => provider.getProtocolParameters());
  vi.spyOn(L1FollowerProvider.prototype, "getUtxos").mockImplementation(
    (address) => provider.getUtxos(address),
  );
  vi.spyOn(L1FollowerProvider.prototype, "getUtxosWithUnit").mockImplementation(
    (address, unit) => provider.getUtxosWithUnit(address, unit),
  );
  vi.spyOn(L1FollowerProvider.prototype, "getUtxosByOutRef").mockImplementation(
    (outRefs) => provider.getUtxosByOutRef(outRefs),
  );
  vi.spyOn(L1FollowerProvider.prototype, "getUtxoByUnit").mockImplementation(
    (unit) => provider.getUtxoByUnit(unit),
  );
  vi.spyOn(L1FollowerProvider.prototype, "getDelegation").mockImplementation(
    (address) => provider.getDelegation(address),
  );
  vi.spyOn(L1FollowerProvider.prototype, "getRewardAccount").mockImplementation(
    (address) => provider.getRewardAccount(address),
  );
  vi.spyOn(L1FollowerProvider.prototype, "submitTx").mockImplementation(
    (cbor) => provider.submitTx(cbor),
  );
  vi.spyOn(L1FollowerProvider.prototype, "awaitTx").mockImplementation((hash) =>
    provider.awaitTx(hash),
  );
};

/**
 * Advance genuine native frames only after the installed workflow reports
 * its removal included but not yet final: the proof step's latest status is
 * `confirmed`, and none is `completed`.
 */
export const createTerminalRelease = (
  chain: Pick<Awaited<ReturnType<typeof createEmulatorChainTransport>>, "grow">,
) => {
  const releaseDepth =
    DEPLOYMENT_MANIFEST_L1_FINALITY.automaticRecoveryMaxDepth + 2;
  let advanced = false;
  return {
    observe: async (steps: WatcherOperationsMetrics["proofSteps"]) => {
      if (advanced || steps.confirmed === "0") return;
      expect(steps.completed).toBe("0");
      await chain.grow(releaseDepth - 1);
      advanced = true;
    },
    /** A completion reported only after the chain grew past its release. */
    assertCompleted: () => {
      expect(advanced).toBe(true);
    },
  };
};
