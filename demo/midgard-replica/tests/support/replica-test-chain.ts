import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  encodeEventToStepValueCbor,
  encodeTransactionRootValue,
  encodeTransitionIntegerCbor,
  encodeTransitionStepCbor,
} from "@al-ft/midgard-fault-proofs/block-replay";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import type { BlockReplayMaterial } from "@al-ft/midgard-fault-proofs/replayed-ledger";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  FUNDED_OUTPUT_LOVELACE,
  makeNativeTx,
  makeOutput,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { ledgerRootOver } from "@al-ft/midgard-validation/tests/validation-ledger-trie";
import {
  placeholderValidationTraceDescriptorV1,
  replayValidationVerdictEvent,
  validationTransactionCommitmentV1,
} from "@al-ft/midgard-validation/validation-machine";
import { CML, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect } from "vitest";

import type {
  ReplicaAppliedBlock,
  ReplicaQueuedBlock,
  ReplicaRollbackEvent,
  ReplicaSnapshotBootstrapEvent,
} from "../../src/index.js";

export const TEST_KEY = CML.PrivateKey.from_normal_bytes(
  Buffer.alloc(32, 0x42),
);
export const FIXTURE_ADDRESS = Buffer.from(
  CML.EnterpriseAddress.new(
    0,
    CML.Credential.new_pub_key(TEST_KEY.to_public().hash()),
  )
    .to_address()
    .to_raw_bytes(),
);
export const OPERATOR_VKEY = "11".repeat(28);
const ZERO_ROOT = "00".repeat(32);

export type BuiltBlock = Readonly<{
  headerHash: string;
  prevHeaderHash: string;
  header: SDK.Header;
  payload: SDKDa.DaPayload;
  material: BlockReplayMaterial;
  postLedger: ReadonlyMap<string, Buffer>;
  txIds: readonly string[];
}>;

export type BlockAction =
  | {
      readonly kind: "deposit";
      readonly outRef: Buffer;
      readonly lovelace?: bigint;
    }
  | {
      readonly kind: "tx";
      readonly spend: readonly Buffer[];
      readonly lovelace?: bigint;
    };

export const buildChainBlock = async (input: {
  readonly prevHeaderHash: string;
  readonly preLedger: ReadonlyMap<string, Buffer>;
  readonly endTime: bigint;
  readonly actions: readonly BlockAction[];
}): Promise<BuiltBlock> => {
  const ledger = new Map<string, Buffer>(input.preLedger);
  const rootOf = async (
    entries: ReadonlyMap<string, Buffer>,
  ): Promise<string> =>
    entries.size === 0
      ? EMPTY_LEDGER_ROOT
      : (
          await ledgerRootOver(
            [...entries].map(([key, output]) => ({
              outRef: Buffer.from(key, "hex"),
              output,
            })),
          )
        ).toString("hex");
  const preRoot = await rootOf(ledger);
  let currentRoot = preRoot;
  const userEvents = new Map<
    string,
    { readonly key: string; readonly output: Buffer | null }
  >();
  const body = {
    withdrawals: [] as SDKDa.DaPayloadEntry[],
    forced_transactions: [] as SDKDa.DaPayloadEntry[],
    transactions: [] as SDKDa.DaPayloadEntry[],
    deposits: [] as SDKDa.DaPayloadEntry[],
    transition_trace: [] as SDKDa.DaPayloadEntry[],
    event_to_step: [] as SDKDa.DaPayloadEntry[],
    validation_traces: [] as SDKDa.DaPayloadEntry[],
    transaction_preimages: [] as SDKDa.DaPayloadEntry[],
    forced_transaction_preimages: [] as SDKDa.DaPayloadEntry[],
  };
  const txIds: string[] = [];

  for (const [index, action] of input.actions.entries()) {
    let eventKey: SDK.EventKey;
    let phase: SDK.TransitionPhase;
    if (action.kind === "deposit") {
      phase = "Deposit";
      const output = makeOutput(
        action.lovelace ?? FUNDED_OUTPUT_LOVELACE,
        FIXTURE_ADDRESS,
      );
      const id = {
        transactionId: (0xa0 + index).toString(16).padStart(2, "0").repeat(32),
        outputIndex: BigInt(index),
      };
      const idCbor = Data.to(id, SDK.OutputReference);
      eventKey = { DepositEventKey: { deposit_id: id } };
      body.deposits.push([idCbor, "00"]);
      const keyHex = action.outRef.toString("hex");
      userEvents.set(idCbor, { key: keyHex, output });
      ledger.set(keyHex, output);
    } else {
      phase = "L2Transaction";
      const output = makeOutput(
        action.lovelace ?? FUNDED_OUTPUT_LOVELACE * BigInt(action.spend.length),
        FIXTURE_ADDRESS,
      );
      const { txId, txCbor: cbor } = makeNativeTx({
        spendInputs: [...action.spend].sort(Buffer.compare),
        referenceInputs: [],
        outputs: [output],
        privateKey: TEST_KEY,
      });
      const txIdHex = txId.toString("hex");
      txIds.push(txIdHex);
      const replay = await Effect.runPromise(
        replayValidationVerdictEvent({
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          consensusProfile: MIDGARD_CONSENSUS_PROFILE,
          canonicalTransactionCbor: cbor,
          ledgerWitnessEntries: [...ledger].map(([key, value]) => ({
            outRef: Buffer.from(key, "hex"),
            output: value,
          })),
          blockTimeMs: Number(input.endTime),
          expectedNetworkId: 0n,
          minFeeA: 0n,
          minFeeB: 0n,
          blockSlot: 0n,
          sourceKind: "normal",
        }),
      );
      expect(replay.verdict).toBe("accepted");
      for (const deleted of replay.statePatch.deletedOutRefs)
        ledger.delete(deleted);
      for (const [key, value] of replay.statePatch.upsertedOutRefs)
        ledger.set(key, value);
      eventKey = { L2TransactionEventKey: { tx_id: txIdHex } };
      body.transactions.push([
        txIdHex,
        encodeTransactionRootValue(cbor).toString("hex"),
      ]);
      body.transaction_preimages.push([txIdHex, cbor.toString("hex")]);
      const eventKeyCbor = Data.to(eventKey, SDK.EventKey);
      body.validation_traces.push([
        eventKeyCbor,
        Data.to(
          SDKDa.validationTraceDescriptorDataFromCore(
            placeholderValidationTraceDescriptorV1(
              {
                eventKeyCbor: Buffer.from(eventKeyCbor, "hex"),
                transactionCommitment: validationTransactionCommitmentV1({
                  canonicalTransactionCbor: cbor,
                  sourceKind: "normal",
                }),
              },
              replay.verdict,
              null,
            ),
          ),
          SDK.ValidationTraceDescriptor,
        ),
      ]);
    }

    const postRoot = await rootOf(ledger);
    body.transition_trace.push([
      encodeTransitionIntegerCbor(BigInt(index)).toString("hex"),
      encodeTransitionStepCbor({
        schema_version: 1n,
        step_index: BigInt(index),
        event_key: eventKey,
        phase,
        pre_utxos_root: currentRoot,
        post_utxos_root: postRoot,
      }).toString("hex"),
    ]);
    body.event_to_step.push([
      Data.to(eventKey, SDK.EventKey),
      encodeEventToStepValueCbor({
        step_index: BigInt(index),
        phase,
      }).toString("hex"),
    ]);
    currentRoot = postRoot;
  }

  const header: SDK.Header = {
    prevUtxosRoot: preRoot,
    utxosRoot: currentRoot,
    withdrawalsRoot: ZERO_ROOT,
    forcedTransactionsRoot: ZERO_ROOT,
    transactionsRoot: ZERO_ROOT,
    depositsRoot: ZERO_ROOT,
    transitionTraceRoot: ZERO_ROOT,
    eventToStepRoot: ZERO_ROOT,
    validationTracesRoot: ZERO_ROOT,
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    l2TransactionCount: BigInt(body.transactions.length),
    depositCount: BigInt(body.deposits.length),
    totalEventCount: BigInt(input.actions.length),
    transitionStepCount: BigInt(body.transition_trace.length),
    validationTraceCount: BigInt(body.validation_traces.length),
    startTime: input.endTime - 10_000n,
    endTime: input.endTime,
    blockSlot: 0n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    prevHeaderHash: input.prevHeaderHash,
    operatorVkey: OPERATOR_VKEY,
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const payload = {
    version: 1n,
    block_body: {
      header,
      header_hash: headerHash,
      ...body,
      validation_trace_witnesses: [],
    },
  } as unknown as SDKDa.DaPayload;

  return {
    headerHash,
    prevHeaderHash: input.prevHeaderHash,
    header,
    payload,
    material: {
      blockTimeMs: Number(input.endTime),
      replayUserEvent: ({ source }) =>
        Effect.sync(() => {
          const entry = userEvents.get(source[0]);
          if (entry === undefined) throw new Error("missing test user event");
          return [entry];
        }),
      verifyForcedSource: () => Effect.void,
    },
    postLedger: ledger,
    txIds,
  };
};

export const queuedBlock = (
  block: BuiltBlock,
  anchorHeight: number,
  headLevel: "landed" | "safe",
): ReplicaQueuedBlock => ({
  headerHash: block.headerHash,
  prevHeaderHash: block.prevHeaderHash,
  header: block.header,
  blockTimeMs: Number(block.header.endTime),
  anchorSlot: anchorHeight * 20,
  anchorHeight,
  headLevel,
});

/** Minimal in-memory projection + undo log matching mg-node's rollback contract. */
export const createProjectedState = () => {
  const liveUtxos = new Map<string, Buffer>();
  const undo = new Map<
    string,
    {
      readonly restored: readonly [string, Buffer][];
      readonly removed: readonly string[];
    }
  >();
  return {
    liveUtxos,
    onSnapshotBootstrapped: async (event: ReplicaSnapshotBootstrapEvent) => {
      liveUtxos.clear();
      undo.clear();
      for await (const { outRef, output } of event.ledger.entries()) {
        liveUtxos.set(outRef.toString("hex"), Buffer.from(output));
      }
    },
    onBlockApplied: (block: ReplicaAppliedBlock) => {
      const restored: [string, Buffer][] = [];
      for (const outRef of block.spent) {
        const previous = liveUtxos.get(outRef);
        if (previous !== undefined) restored.push([outRef, previous]);
        liveUtxos.delete(outRef);
      }
      const removed: string[] = [];
      for (const [outRef, output] of block.produced) {
        liveUtxos.set(outRef, output);
        removed.push(outRef);
      }
      undo.set(block.headerHash, { restored, removed });
    },
    onRollback: (event: ReplicaRollbackEvent) => {
      for (const headerHash of event.rolledBackHeaders) {
        const entry = undo.get(headerHash);
        if (entry === undefined)
          throw new Error(`missing undo for ${headerHash}`);
        for (const outRef of entry.removed) liveUtxos.delete(outRef);
        for (const [outRef, output] of entry.restored)
          liveUtxos.set(outRef, output);
        undo.delete(headerHash);
      }
    },
  };
};

export const sortedHexMap = (map: ReadonlyMap<string, Buffer>) =>
  [...map.entries()]
    .map(([key, value]): [string, string] => [key, value.toString("hex")])
    .sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
