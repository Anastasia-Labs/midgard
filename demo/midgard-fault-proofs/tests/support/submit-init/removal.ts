import { outRefLabel } from "@al-ft/midgard-core";
import {
  EMPTY_MERKLE_TREE_ROOT,
  type Header,
  SCHEDULER_ASSET_NAME,
  SchedulerDatum,
} from "@al-ft/midgard-sdk/core";
import { utxoToStateQueueUTxO } from "@al-ft/midgard-sdk/state-queue";
import {
  Data,
  Emulator,
  Lucid,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect } from "vitest";

import { buildRemoveFraudulentBlock } from "../../../src/remove-fraudulent-block.build-remove-fraudulent-block.js";
import type { StateQueueMutationLeaseCoordinator } from "../../../src/remove-fraudulent-block.remove-fraudulent-block-explicit-category.js";
import { submitRemoveFraudulentBlock } from "../../../src/remove-fraudulent-block.submit-remove-fraudulent-block.js";
import type { LocallyEvaluatedTransaction } from "../../../src/workflow/transaction-boundary.js";
import { network } from "../emulator/blueprints.js";
import { buildCatalogueDeploymentInfo } from "../emulator/catalogue.js";
import { buildMinimalFaultProofContracts } from "../emulator/contracts.build-minimal-fault-proof-contracts.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  expectSingleUtxoWithUnit,
  funderPaymentKeyHash,
} from "../emulator/emulator-context.js";
import {
  makeHeader,
  withPlaceholderDeposit,
} from "../emulator/header-fixtures.js";
import { submitSetupTx } from "../emulator/setup-tx.submit-setup-tx.js";
import { type ProvedDoubleSpendFixture } from "./double-spend.js";
import { expectStateQueueHeaderOrder } from "./queue-assertions.js";
import {
  EMULATOR_HEADER_CLOCK_HEADROOM_MS,
  emulatorSuccessorHeaderStart,
  submitSuccessorBlockTx,
} from "./successor.js";
import { countedTransactionsRoot } from "./transaction-material.js";

export type RemovalEvent =
  | { readonly kind: "stateQueue.root"; readonly call: number }
  | { readonly kind: "scheduler.utxosAtWithUnit"; readonly call: number }
  | { readonly kind: "awaitTx"; readonly txHash: string }
  | { readonly kind: "lease.acquire" }
  | { readonly kind: "lease.renew"; readonly call: number }
  | { readonly kind: "lease.release" }
  | { readonly kind: "lease.fail"; readonly error: string };

export const eventIndexes = (
  events: readonly RemovalEvent[],
  kind: RemovalEvent["kind"],
): number[] =>
  events.flatMap((event, index) => (event.kind === kind ? [index] : []));

export const createRecordingLeaseCoordinator = (
  events: RemovalEvent[],
): StateQueueMutationLeaseCoordinator => {
  let renewCalls = 0;
  return {
    acquire: async () => {
      events.push({ kind: "lease.acquire" });
      return {
        token: "emulator-fault-proof-removal",
        source: "emulator",
        renew: async () => {
          renewCalls += 1;
          events.push({ kind: "lease.renew", call: renewCalls });
        },
        release: async () => {
          events.push({ kind: "lease.release" });
        },
        fail: async (error: string) => {
          events.push({ kind: "lease.fail", error });
        },
      };
    },
  };
};

export const instrumentLucidForRemoval = ({
  fixture,
  events,
  failRootRead,
  failSchedulerUtxosAtWithUnitCall,
}: {
  readonly fixture: ProvedDoubleSpendFixture;
  readonly events: RemovalEvent[];
  readonly failRootRead?: number;
  readonly failSchedulerUtxosAtWithUnitCall?: number;
}): Awaited<ReturnType<typeof Lucid>> => {
  let rootReads = 0;
  let schedulerUtxosAtWithUnitCalls = 0;
  const { contracts, proverLucid, setup } = fixture;
  const schedulerUnit = toUnit(
    contracts.scheduler.policyId,
    SCHEDULER_ASSET_NAME,
  );
  return new Proxy(proverLucid, {
    get(target, property, receiver) {
      if (property === "utxosAt") {
        return async (address: string, ...rest: unknown[]) => {
          if (address === contracts.stateQueue.spendingScriptAddress) {
            throw new Error("Removal scanned the full state queue");
          }
          return await target.utxosAt(address, ...(rest as []));
        };
      }
      if (property === "utxosAtWithUnit") {
        return async (address: string, unit: string, ...rest: unknown[]) => {
          // Each neighborhood load reads the root once, alongside the target.
          if (
            address === contracts.stateQueue.spendingScriptAddress &&
            unit === setup.stateQueueRootUnit
          ) {
            rootReads += 1;
            events.push({ kind: "stateQueue.root", call: rootReads });
            if (rootReads === failRootRead) {
              throw new Error("instrumented state-queue topology load failure");
            }
          }
          if (
            address === contracts.scheduler.spendingScriptAddress &&
            unit === schedulerUnit
          ) {
            schedulerUtxosAtWithUnitCalls += 1;
            events.push({
              kind: "scheduler.utxosAtWithUnit",
              call: schedulerUtxosAtWithUnitCalls,
            });
            if (
              schedulerUtxosAtWithUnitCalls === failSchedulerUtxosAtWithUnitCall
            ) {
              throw new Error("instrumented scheduler lookup failure");
            }
          }
          return await target.utxosAtWithUnit(address, unit, ...(rest as []));
        };
      }
      if (property === "awaitTx") {
        return async (txHash: string, ...rest: unknown[]) => {
          events.push({ kind: "awaitTx", txHash });
          return await target.awaitTx(txHash, ...(rest as []));
        };
      }
      const value = Reflect.get(target, property, receiver);
      return typeof value === "function" ? value.bind(target) : value;
    },
  });
};

const removalArgsForFixture = (
  fixture: ProvedDoubleSpendFixture,
  lucid: Awaited<ReturnType<typeof Lucid>> | undefined,
) => {
  const removeNow = BigInt(fixture.emulator.now());
  return {
    lucid: lucid ?? fixture.proverLucid,
    blueprint: fixture.realBlueprint,
    deploymentInfo: fixture.deploymentInfo,
    network,
    signer: fixture.proverSigner,
    fraudulentHeaderHash: fixture.headerHash,
    requireReferenceScripts: true,
    validFrom: removeNow > 120_000n ? removeNow - 120_000n : 0n,
    validTo: removeNow + 300_000n,
  };
};

export const submitRemovalForFixture = async (
  fixture: ProvedDoubleSpendFixture,
  options: {
    readonly lucid?: Awaited<ReturnType<typeof Lucid>>;
    readonly stateQueueMutationLeaseCoordinator?: StateQueueMutationLeaseCoordinator;
    readonly beforeSubmit?: (
      transaction: LocallyEvaluatedTransaction,
    ) => Promise<void> | void;
  } = {},
) =>
  await submitRemoveFraudulentBlock({
    ...removalArgsForFixture(fixture, options.lucid),
    awaitConfirmation: true,
    ...(options.stateQueueMutationLeaseCoordinator === undefined
      ? {}
      : {
          stateQueueMutationLeaseCoordinator:
            options.stateQueueMutationLeaseCoordinator,
        }),
    ...(options.beforeSubmit === undefined
      ? {}
      : { beforeSubmit: options.beforeSubmit }),
  });

/** The fixture's next removal transaction, built and signed but not submitted. */
export const buildRemovalForFixture = async (
  fixture: ProvedDoubleSpendFixture,
): Promise<LocallyEvaluatedTransaction> =>
  (await buildRemoveFraudulentBlock(removalArgsForFixture(fixture, undefined)))
    .transaction;

export const expectRemovedFraudProofState = async (
  fixture: ProvedDoubleSpendFixture,
) => {
  await expectStateQueueHeaderOrder({
    lucid: fixture.funderLucid,
    contracts: fixture.contracts,
    expectedHeaderHashes: [],
  });
  await expect(
    fixture.funderLucid.utxosAtWithUnit(
      fixture.contracts.stateQueue.spendingScriptAddress,
      fixture.setup.stateQueueBlockUnit,
    ),
  ).resolves.toHaveLength(0);
  for (const successor of fixture.successors) {
    await expect(
      fixture.funderLucid.utxosAtWithUnit(
        fixture.contracts.stateQueue.spendingScriptAddress,
        successor.successorBlockUnit,
      ),
    ).resolves.toHaveLength(0);
  }
  await expect(
    fixture.funderLucid.utxosAtWithUnit(
      fixture.contracts.activeOperators.spendingScriptAddress,
      fixture.setup.activeOperatorNodeUnit,
    ),
  ).resolves.toHaveLength(0);
  const [finalSchedulerUtxo] = await fixture.funderLucid.utxosAtWithUnit(
    fixture.contracts.scheduler.spendingScriptAddress,
    toUnit(fixture.contracts.scheduler.policyId, SCHEDULER_ASSET_NAME),
  );
  if (finalSchedulerUtxo === undefined) {
    throw new Error("Remove transaction did not preserve the scheduler");
  }
  expect(Data.from(finalSchedulerUtxo.datum!, SchedulerDatum)).toBe(
    "NoActiveOperators",
  );
  const [finalRootUtxo] = await fixture.funderLucid.utxosAtWithUnit(
    fixture.contracts.stateQueue.spendingScriptAddress,
    fixture.setup.stateQueueRootUnit,
  );
  if (finalRootUtxo === undefined) {
    throw new Error("Remove transaction did not preserve the state-queue root");
  }
  const finalRoot = await Effect.runPromise(
    utxoToStateQueueUTxO(finalRootUtxo, fixture.contracts.stateQueue.policyId),
  );
  expect(finalRoot.datum.next).toBe("Empty");
  const retainedFraudProof = await expectSingleUtxoWithUnit(
    fixture.proverLucid,
    fixture.step04Result.fraudProofAddress,
    fixture.step04Result.fraudProofUnit,
  );
  expect(outRefLabel(retainedFraudProof)).toBe(
    outRefLabel(fixture.fraudProofUtxo),
  );
  expect(retainedFraudProof.assets[fixture.step04Result.fraudProofUnit]).toBe(
    1n,
  );
};

/**
 * Publish the fraudulent block the family suites then prove against: sample
 * the emulator clock one slot before the aligned boundary, commit the
 * fixture's raw transactions root under the counted-root domain, and submit
 * the setup transaction. Every caller passed the same code; only the fixture
 * type differed, so the parameter is structural.
 */
export const setupFraudulentBlock = async ({
  funderLucid,
  emulator,
  contracts,
  catalogue,
  fixture,
}: {
  readonly funderLucid: Awaited<ReturnType<typeof Lucid>>;
  readonly emulator: Emulator;
  readonly contracts: Awaited<
    ReturnType<typeof buildMinimalFaultProofContracts>
  >;
  readonly catalogue: Awaited<ReturnType<typeof buildCatalogueDeploymentInfo>>;
  readonly fixture: {
    readonly transactionsRoot: string;
    readonly l2TransactionCount: bigint;
    readonly prevUtxosRoot?: string;
    readonly utxosRoot?: string;
    /**
     * Optional predecessor duration for journeys whose setup transactions
     * advance the emulator beyond the one-second default header window.
     */
    readonly headerDurationMs?: number;
  };
}) => {
  const funderKeyHash = await funderPaymentKeyHash(funderLucid);
  const headerStartTime =
    alignUnixTimeToEmulatorSlotBoundary(funderLucid, emulator.now() + 120_000) -
    1;
  const transactionsHeader = makeHeader(
    funderKeyHash,
    headerStartTime,
    await countedTransactionsRoot(
      fixture.transactionsRoot,
      fixture.l2TransactionCount,
    ),
    fixture.l2TransactionCount,
  );
  // A fixture with no transactions (a ledger-only transition) carries one
  // placeholder deposit: a committed block carries at least one event.
  const baseHeader =
    fixture.l2TransactionCount === 0n
      ? withPlaceholderDeposit(transactionsHeader)
      : transactionsHeader;
  const requestedFraudulentHeader = {
    ...baseHeader,
    ...(fixture.headerDurationMs === undefined
      ? {}
      : {
          endTime: baseHeader.startTime + BigInt(fixture.headerDurationMs),
        }),
    ...(fixture.prevUtxosRoot === undefined
      ? {}
      : { prevUtxosRoot: fixture.prevUtxosRoot }),
    ...(fixture.utxosRoot === undefined
      ? {}
      : { utxosRoot: fixture.utxosRoot }),
  };
  const setup = await submitSetupTx({
    lucid: funderLucid,
    contracts,
    nonceUtxo: (await funderLucid.wallet().getUtxos())[0]!,
    catalogue,
    header: requestedFraudulentHeader,
  });
  const fraudulentHeader = setup.header;
  return { ...setup, header: fraudulentHeader };
};

export type SubjectBlockHarness = Pick<
  Parameters<typeof setupFraudulentBlock>[0],
  "funderLucid" | "emulator" | "contracts" | "catalogue"
> & { readonly nonceUtxo: UTxO };

type SubjectBlockCommit<Built> = {
  readonly harness: SubjectBlockHarness;
  /** The subject's predecessor ledger root. */
  readonly root: string;
  /** Builds the subject's block on the header frame its commit gives it. */
  readonly build: (frame: {
    readonly operatorVkey: string;
    readonly startTime: bigint;
    readonly prevHeaderHash?: string;
  }) => Promise<Built>;
};

/** Commits a queued anchor block whose UTxO root is `root`, then the
 * subject's block after it. */
export const commitSubjectBlockAfterAnchor = async <
  Built extends { readonly block: { readonly header: Header } },
>({
  harness,
  root,
  build,
}: SubjectBlockCommit<Built>) => {
  const anchor = await setupFraudulentBlock({
    funderLucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    catalogue: harness.catalogue,
    fixture: {
      transactionsRoot: EMPTY_MERKLE_TREE_ROOT,
      l2TransactionCount: 0n,
      utxosRoot: root,
      headerDurationMs: EMULATOR_HEADER_CLOCK_HEADROOM_MS,
    },
  });
  const built = await build({
    operatorVkey: anchor.header.operatorVkey,
    startTime: BigInt(
      emulatorSuccessorHeaderStart({
        predecessorEndTime: anchor.header.endTime,
        emulator: harness.emulator,
      }),
    ),
    prevHeaderHash: anchor.headerHash,
  });
  const target = await submitSuccessorBlockTx({
    lucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    anchorBlockUnit: anchor.stateQueueBlockUnit,
    header: built.block.header,
    hubOracle: anchor.hubOracle,
    scheduler: anchor.scheduler,
    activeOperatorNode: anchor.activeOperatorNode,
    activeOperatorNodeUnit: anchor.activeOperatorNodeUnit,
  });
  return {
    ...built,
    setup: {
      ...anchor,
      header: target.header,
      headerHash: target.successorHeaderHash,
      fraudulentBlockOutRef: target.successorOutRef,
      stateQueueBlockUnit: target.successorBlockUnit,
      activeOperatorNode: target.activeOperatorNode,
    },
  };
};

/**
 * Commits the subject's block on the emulator. A subject whose predecessor
 * ledger is empty commits directly after genesis; any other commits after a
 * queued anchor block whose UTxO root is its predecessor root, since the
 * genesis state's root is empty and a commit carries its anchor's root over.
 */
export const commitSubjectBlock = async <
  Built extends { readonly block: { readonly header: Header } },
>({
  harness,
  root,
  build,
}: SubjectBlockCommit<Built>) => {
  if (root !== EMPTY_MERKLE_TREE_ROOT)
    return await commitSubjectBlockAfterAnchor({ harness, root, build });
  const built = await build({
    operatorVkey: await funderPaymentKeyHash(harness.funderLucid),
    startTime: BigInt(
      alignUnixTimeToEmulatorSlotBoundary(
        harness.funderLucid,
        harness.emulator.now() + 120_000,
      ) - 1,
    ),
  });
  const setup = await submitSetupTx({
    lucid: harness.funderLucid,
    contracts: harness.contracts,
    nonceUtxo: harness.nonceUtxo,
    catalogue: harness.catalogue,
    header: built.block.header,
  });
  return { ...built, setup };
};
