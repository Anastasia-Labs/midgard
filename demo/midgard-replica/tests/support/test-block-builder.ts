/**
 * Builds L2 blocks for the replica and mg-node test chains: deposits and
 * native transactions replayed through the validation machine, the header and
 * DA payload they commit to, and the replay material a replica needs.
 */
import { decodeMidgardNativeTxFullFromCanonicalCbor } from "@al-ft/midgard-core/codec";
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  encodeEventToStepValueCbor,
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

import type { ReplicaQueuedBlock } from "../../src/landed-tip-replay.js";

export const ALICE_KEY = CML.PrivateKey.from_normal_bytes(
  Buffer.alloc(32, 0x42),
);
export const ALICE_ADDR_BYTES = Buffer.from(
  CML.EnterpriseAddress.new(
    0,
    CML.Credential.new_pub_key(ALICE_KEY.to_public().hash()),
  )
    .to_address()
    .to_raw_bytes(),
);
const OPERATOR_VKEY = "11".repeat(28);
const ZERO_ROOT = "00".repeat(32);

export type BuiltTestBlock = Readonly<{
  headerHash: string;
  prevHeaderHash: string;
  header: SDK.Header;
  /** The block's DA payload envelope bytes. */
  payloadEnvelopeCbor: Buffer;
  material: BlockReplayMaterial;
  postLedger: ReadonlyMap<string, Buffer>;
  txIds: readonly string[];
  depositEventIds: readonly string[];
}>;

export type TestBlockAction =
  | Readonly<{
      kind: "deposit";
      outRef: Buffer;
      /** The deposit's L1 id; derived from the action's index when absent. */
      txHashHex?: string;
      outputIndex?: number;
      addressBytes?: Buffer;
      lovelace?: bigint;
    }>
  | Readonly<{
      kind: "tx";
      spend: readonly Buffer[];
      recipientBytes?: Buffer;
      signer?: CML.PrivateKey;
      lovelace?: bigint;
    }>;

export const buildTestBlock = async (
  input: Readonly<{
    prevHeaderHash: string;
    preLedger: ReadonlyMap<string, Buffer>;
    endTime: bigint;
    actions: readonly TestBlockAction[];
  }>,
): Promise<BuiltTestBlock> => {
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
  const depositEventIds: string[] = [];
  let runningFees = 0n;

  for (const [index, action] of input.actions.entries()) {
    let eventKey: SDK.EventKey;
    let phase: SDK.TransitionPhase;
    let stepFee = 0n;
    if (action.kind === "deposit") {
      phase = "Deposit";
      const output = makeOutput(
        action.lovelace ?? FUNDED_OUTPUT_LOVELACE,
        action.addressBytes ?? ALICE_ADDR_BYTES,
      );
      const id = {
        transactionId:
          action.txHashHex ??
          (0xa0 + index).toString(16).padStart(2, "0").repeat(32),
        outputIndex: BigInt(action.outputIndex ?? index),
      };
      const idCbor = Data.to(id, SDK.OutputReference);
      depositEventIds.push(idCbor);
      eventKey = { DepositEventKey: { deposit_id: id } };
      body.deposits.push([idCbor, "00"]);
      const keyHex = action.outRef.toString("hex");
      userEvents.set(idCbor, { key: keyHex, output });
      ledger.set(keyHex, output);
    } else {
      phase = "L2Transaction";
      const output = makeOutput(
        action.lovelace ?? FUNDED_OUTPUT_LOVELACE * BigInt(action.spend.length),
        action.recipientBytes ?? ALICE_ADDR_BYTES,
      );
      const { txId, txCbor: cbor } = makeNativeTx({
        spendInputs: [...action.spend].sort(Buffer.compare),
        referenceInputs: [],
        outputs: [output],
        privateKey: action.signer ?? ALICE_KEY,
      });
      stepFee = decodeMidgardNativeTxFullFromCanonicalCbor(cbor).body.fee;
      const txIdHex = txId.toString("hex");
      txIds.push(txIdHex);
      const replay = await Effect.runPromise(
        replayValidationVerdictEvent({
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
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
      if (replay.verdict !== "accepted") {
        throw new Error(`test tx rejected: ${replay.verdict}`);
      }
      for (const deleted of replay.statePatch.deletedOutRefs) {
        ledger.delete(deleted);
      }
      for (const [key, value] of replay.statePatch.upsertedOutRefs) {
        ledger.set(key, value);
      }
      eventKey = { L2TransactionEventKey: { tx_id: txIdHex } };
      body.transactions.push([
        txIdHex,
        SDK.encodeTransactionRootValue(cbor).toString("hex"),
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
    const preFees = runningFees;
    runningFees += stepFee;
    body.transition_trace.push([
      encodeTransitionIntegerCbor(BigInt(index)).toString("hex"),
      encodeTransitionStepCbor({
        schema_version: 1n,
        step_index: BigInt(index),
        event_key: eventKey,
        phase,
        pre_utxos_root: currentRoot,
        post_utxos_root: postRoot,
        pre_fees_collected: preFees,
        post_fees_collected: runningFees,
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
    startTime: input.endTime - 1_000n,
    endTime: input.endTime,
    blockSlot: 0n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: runningFees,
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
      counts: {
        withdrawalCount: header.withdrawalCount,
        forcedTransactionCount: header.forcedTransactionCount,
        l2TransactionCount: header.l2TransactionCount,
        depositCount: header.depositCount,
        totalEventCount: header.totalEventCount,
        transitionStepCount: header.transitionStepCount,
        validationTraceCount: header.validationTraceCount,
      },
    },
  } as unknown as SDKDa.DaPayload;
  const material: BlockReplayMaterial = {
    blockTimeMs: Number(input.endTime),
    replayUserEvent: ({ source }) => {
      const event = userEvents.get(source[0]);
      if (event === undefined) {
        return Effect.fail(new Error(`missing user event ${source[0]}`));
      }
      return Effect.succeed([event]);
    },
    verifyForcedSource: () => Effect.void,
  };
  return {
    headerHash,
    prevHeaderHash: input.prevHeaderHash,
    header,
    payloadEnvelopeCbor: await wrapDaPayload(SDKDa.encodeDaPayload(payload), {
      mode: "identity",
    }),
    material,
    postLedger: ledger,
    txIds,
    depositEventIds,
  };
};

export const queuedFrom = (
  block: BuiltTestBlock,
  headLevel: "landed" | "safe",
  slot: number,
  height: number,
): ReplicaQueuedBlock => ({
  headerHash: block.headerHash,
  prevHeaderHash: block.prevHeaderHash,
  header: block.header,
  blockTimeMs: Number(block.header.endTime),
  anchorSlot: slot,
  anchorHeight: height,
  headLevel,
});
