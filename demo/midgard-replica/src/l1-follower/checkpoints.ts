import type {
  FraudProofRawL1Transaction,
  FraudProofRawL1Utxo,
} from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import type {
  DerivationContext,
  DerivationHook,
  DialectName,
  RedeemerSummary,
  SqlTx,
  TemporalTableSpec,
} from "@al-ft/midgard-l1-follower";
import type * as SDK from "@al-ft/midgard-sdk/state-queue";
import {
  CML,
  credentialToAddress,
  scriptHashToCredential,
} from "@lucid-evolution/lucid";

import { correctionLockWitness } from "../state-queue/authenticated-state-queue-observation.correction-lock-witness.js";
import {
  mintPolicyIds,
  outputHasPolicy,
  outputReferences,
  rawOutputHasPolicy,
} from "../state-queue/authenticated-state-queue-observation.parse-persisted-observation.js";
import {
  decodedQueueOutputs,
  lockOutput,
} from "../state-queue/authenticated-state-queue-observation.queue-output.js";
import {
  decodeLockOutputs,
  reconstructQueueDelta,
} from "../state-queue/authenticated-state-queue-observation.reconstruct-queue.js";
import {
  applyDeltaToOverlay,
  type BlockQueueOverlay,
  initBlockOverlay,
  isHeaderLiveIn,
  lookupLiveOutRefIn,
} from "./checkpoints.overlay.js";
import type { WatcherProjectionDeployment } from "./projection.js";
import { parseOutRefLabel, resolveRawUtxoIn } from "./reads.js";
import {
  WATCHER_QUEUE_CHECKPOINTS_TABLE,
  WATCHER_QUEUE_UNIT_HISTORY_TABLE,
} from "./tables.js";

/**
 * The watcher's O(1) delta state-queue transition checkpoints over the
 * follower's facts. One append-only D-t row per state-queue transaction of a
 * canonical block holds the compact transition delta (mint policies, redeemers,
 * spent and referenced outrefs, CorrectionLock witness, and bounded consumed
 * and produced queue nodes) — O(1) bytes per transaction regardless of queue
 * length.
 */

export const CHECKPOINT_TEMPORAL_TABLES: readonly TemporalTableSpec[] = [
  {
    name: WATCHER_QUEUE_CHECKPOINTS_TABLE,
    shape: "append_only",
    slotColumn: "block_slot",
    retention: { kind: "created_k_deep" },
    // A header's history stays readable until the header is merged and k deep.
    pinnedBy: [
      {
        column: "tx_hash",
        table: WATCHER_QUEUE_UNIT_HISTORY_TABLE,
        tableColumn: "tx_hash",
      },
    ],
  },
];

export const checkpointSchemaSql = (dialect: DialectName): string => {
  const bytes = dialect === "postgres" ? "bytea" : "BLOB";
  const int8 = dialect === "postgres" ? "bigint" : "INTEGER";
  return `
-- class: D-t; retention: rows once block_slot is k deep, unless a unit-history row names the tx
CREATE TABLE ${WATCHER_QUEUE_CHECKPOINTS_TABLE} (
  block_slot ${int8} NOT NULL,
  tx_index integer NOT NULL,
  tx_hash ${bytes} NOT NULL,
  block_hash ${bytes} NOT NULL,
  block_height ${int8} NOT NULL,
  transition text,
  failure text,
  PRIMARY KEY (block_slot, tx_index),
  CHECK ((transition IS NULL) <> (failure IS NULL))
);
CREATE INDEX ${WATCHER_QUEUE_CHECKPOINTS_TABLE}_tx ON ${WATCHER_QUEUE_CHECKPOINTS_TABLE} (tx_hash);
CREATE INDEX ${WATCHER_QUEUE_CHECKPOINTS_TABLE}_failure ON ${WATCHER_QUEUE_CHECKPOINTS_TABLE} (block_slot) WHERE failure IS NOT NULL;
`;
};

/** The redeemer spelling of the old L1 adapter (`witnessRedeemer`). */
const PURPOSES: Readonly<Record<RedeemerSummary["purpose"], string>> = {
  spend: "spend",
  mint: "mint",
  cert: "certificate",
  reward: "withdrawal",
  voting: "vote",
  proposing: "propose",
};
const PURPOSE_ORDER = [
  "spend",
  "mint",
  "certificate",
  "withdrawal",
  "vote",
  "propose",
];

/** The tx's redeemers as the authenticated checkpoint records them: canonical data, adapter order. */
export const transitionRedeemers = (
  redeemers: readonly RedeemerSummary[],
): readonly SDK.StateQueueTransitionRedeemer[] =>
  redeemers
    .map((redeemer) => {
      const data = CML.PlutusData.from_cbor_bytes(redeemer.data);
      try {
        return {
          purpose: PURPOSES[redeemer.purpose],
          index: redeemer.index.toString(),
          cborHex: data.to_canonical_cbor_hex(),
        };
      } finally {
        data.free();
      }
    })
    .sort(
      (left, right) =>
        PURPOSE_ORDER.indexOf(left.purpose) -
          PURPOSE_ORDER.indexOf(right.purpose) ||
        Number(left.index) - Number(right.index),
    );

/** One stored O(1) delta transition: everything the SDK checkpoint needs but read-time point and depth. */
export type WatcherQueueTransition = Readonly<{
  transactionHash: string;
  transactionIndex: string;
  mintPolicyIds: readonly string[];
  redeemers: readonly SDK.StateQueueTransitionRedeemer[];
  spentInputOutRefs: readonly string[];
  referenceInputOutRefs: readonly string[];
  correctionLockWitness: SDK.StateQueueCorrectionLockWitness;
  queueDelta: SDK.StateQueueTransitionDelta;
}>;

type Addresses = Readonly<{
  stateQueue: string;
  correctionLock: string;
  fraudProof: string;
}>;

const describe = (error: unknown): string =>
  error instanceof Error ? error.message : String(error);

/** The tracked outputs among `labels`, in label order. */
const resolveTracked = async (
  tx: SqlTx,
  labels: readonly string[],
): Promise<FraudProofRawL1Utxo[]> =>
  (
    await Promise.all(
      labels.map((label) => resolveRawUtxoIn(tx, parseOutRefLabel(label))),
    )
  ).filter((utxo): utxo is FraudProofRawL1Utxo => utxo !== null);

/**
 * Whether a tx mints, burns or creates an output holding a state-queue or
 * hub-oracle token. By conservation of value one that does not spends none
 * either, so it can move neither the queue nor the CorrectionLock.
 */
const movesQueueOrHubToken = (
  { mint, outputs }: DerivationContext["qualified"][number]["tx"],
  deployment: WatcherProjectionDeployment,
): boolean =>
  [deployment.stateQueueMint, deployment.hubOracleMint].some(
    (policy) =>
      mint.has(policy) || outputs.some(({ assets }) => assets.has(policy)),
  );

/**
 * Evaluates one transaction in O(1). Returns null when the tx neither touches
 * the state queue nor moves the CorrectionLock.
 */
const transition = async (
  tx: SqlTx,
  entry: DerivationContext["qualified"][number],
  getOverlay: () => Promise<BlockQueueOverlay>,
  deployment: WatcherProjectionDeployment,
  addresses: Addresses,
): Promise<
  | Readonly<{ kind: "skip" }>
  | Readonly<{ kind: "unhealthy"; reason: string }>
  | Readonly<{ kind: "transition"; value: WatcherQueueTransition }>
> => {
  const txHash = entry.tx.hash.toString("hex");
  const body = CML.TransactionBody.from_cbor_bytes(entry.tx.bodyCbor);
  try {
    const spentInputOutRefs = outputReferences(body.inputs());
    const referenceInputOutRefs = outputReferences(body.reference_inputs());
    const resolvedInputs = await resolveTracked(tx, spentInputOutRefs);
    const resolvedReferenceInputs = await resolveTracked(
      tx,
      referenceInputOutRefs,
    );
    const policies = mintPolicyIds(body);
    const outputs = body.outputs();
    let outputTouchesQueue = false;
    for (let index = 0; index < outputs.len(); index += 1)
      outputTouchesQueue ||= outputHasPolicy(
        outputs.get(index),
        deployment.stateQueueMint,
      );
    const touchesQueue =
      policies.includes(deployment.stateQueueMint) ||
      outputTouchesQueue ||
      resolvedInputs.some(({ outputCbor }) =>
        rawOutputHasPolicy(outputCbor, deployment.stateQueueMint),
      );
    if (!touchesQueue) {
      const consumesLock = resolvedInputs.some(({ outRef, outputCbor }) => {
        const parsed = CML.TransactionOutput.from_cbor_hex(outputCbor);
        try {
          return (
            lockOutput({
              output: parsed,
              outRef,
              correctionLockAddress: addresses.correctionLock,
              hubOraclePolicyId: deployment.hubOracleMint,
            }) !== null
          );
        } finally {
          parsed.free();
        }
      });
      const producesLock =
        decodeLockOutputs({
          body,
          transactionHash: txHash,
          correctionLockAddress: addresses.correctionLock,
          hubOraclePolicyId: deployment.hubOracleMint,
        }).length > 0;
      if (consumesLock || producesLock)
        throw new Error(
          "CorrectionLock changed without an authenticated state-queue transition",
        );
      return { kind: "skip" };
    }

    const overlay = await getOverlay();
    if (!overlay.healthy) {
      return {
        kind: "unhealthy",
        reason: overlay.unhealthyReason ?? "unknown",
      };
    }

    const queueOutputs = decodedQueueOutputs({
      body,
      transactionHash: txHash,
      stateQueueAddress: addresses.stateQueue,
      stateQueuePolicyId: deployment.stateQueueMint,
    });
    const queueDelta = await reconstructQueueDelta({
      previousLength: overlay.length,
      transactionHash: txHash,
      spentInputOutRefs,
      resolvedInputs,
      outputs: queueOutputs,
      stateQueueAddress: addresses.stateQueue,
      stateQueuePolicyId: deployment.stateQueueMint,
      lookupLiveOutRef: (outRef) => lookupLiveOutRefIn(tx, overlay, outRef),
      isHeaderLive: (headerHash) => isHeaderLiveIn(tx, overlay, headerHash),
    });
    const redeemers = transitionRedeemers(entry.tx.redeemers);
    const witness = correctionLockWitness({
      raw: {
        txHash,
        resolvedInputs,
        resolvedReferenceInputs,
      } as unknown as FraudProofRawL1Transaction,
      body,
      mintPolicies: policies,
      redeemers,
      stateQueuePolicyId: deployment.stateQueueMint,
      correctionLockAddress: addresses.correctionLock,
      hubOraclePolicyId: deployment.hubOracleMint,
      fraudProofPolicyId: deployment.fraudProofMint,
      fraudProofAddress: addresses.fraudProof,
      availabilityChallengePolicyId: deployment.availabilityChallengeMint,
    });
    applyDeltaToOverlay(overlay, queueDelta);
    return {
      kind: "transition",
      value: {
        transactionHash: txHash,
        transactionIndex: entry.tx.index.toString(),
        mintPolicyIds: policies,
        redeemers,
        spentInputOutRefs,
        referenceInputOutRefs,
        correctionLockWitness: witness,
        queueDelta,
      },
    };
  } finally {
    body.free();
  }
};

const insert = async (
  context: DerivationContext,
  entry: DerivationContext["qualified"][number],
  row: Readonly<{ transition: string | null; failure: string | null }>,
): Promise<void> => {
  await context.tx.query(
    `INSERT INTO ${WATCHER_QUEUE_CHECKPOINTS_TABLE} (block_slot, tx_index, tx_hash, block_hash, block_height, transition, failure) VALUES (?, ?, ?, ?, ?, ?, ?)`,
    [
      context.block.point.slot,
      entry.tx.index,
      entry.tx.hash,
      context.block.point.hash,
      context.block.height,
      row.transition,
      row.failure,
    ],
  );
};

/**
 * The O(1) checkpoint derivation. Checks queue health and resolves only the
 * 0–2 consumed queue inputs by PK in `watcher_queue_outputs`, recording an
 * O(1) `queueDelta` per state-queue transaction.
 */
export const checkpointDerivation = (
  deployment: WatcherProjectionDeployment,
): DerivationHook => {
  const address = (hash: string): string =>
    credentialToAddress(deployment.network, scriptHashToCredential(hash));
  const addresses: Addresses = {
    stateQueue: address(deployment.stateQueueSpend),
    correctionLock: address(deployment.correctionLockSpend),
    fraudProof: address(deployment.fraudProofSpend),
  };
  return {
    name: "watcher_state_queue_checkpoints",
    writes: [WATCHER_QUEUE_CHECKPOINTS_TABLE],
    apply: async (context) => {
      let overlay: BlockQueueOverlay | null = null;
      const getOverlay = async (): Promise<BlockQueueOverlay> => {
        if (overlay === null) {
          overlay = await initBlockOverlay(
            context.tx,
            context.previous.point.slot,
          );
        }
        return overlay;
      };
      for (const entry of context.qualified) {
        // A phase-2 failure creates only its collateral return: no queue
        // transition.
        if (!entry.tx.isValid || !movesQueueOrHubToken(entry.tx, deployment))
          continue;
        try {
          const outcome = await transition(
            context.tx,
            entry,
            getOverlay,
            deployment,
            addresses,
          );
          if (outcome.kind === "skip") continue;
          if (outcome.kind === "unhealthy") {
            await insert(context, entry, {
              transition: null,
              failure: `the queue before this block is unhealthy: ${outcome.reason}`,
            });
            continue;
          }
          await insert(context, entry, {
            transition: JSON.stringify(outcome.value),
            failure: null,
          });
        } catch (error) {
          const reason = describe(error);
          if (overlay !== null) {
            overlay.healthy = false;
            overlay.unhealthyReason = reason;
          } else {
            overlay = {
              healthy: false,
              unhealthyReason: reason,
              length: 0,
              spentOutRefs: new Set(),
              createdByOutRef: new Map(),
              addedHeaders: new Set(),
              removedHeaders: new Set(),
            };
          }
          await insert(context, entry, {
            transition: null,
            failure: reason,
          });
        }
      }
    },
  };
};
