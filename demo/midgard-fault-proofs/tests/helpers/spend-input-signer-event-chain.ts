/** A committed block of normal and forced transactions over the chronology
 * seed ledger, in step order, each between the roots its effects leave: an
 * accepted normal transaction or a valid forced one applies, a rejected forced
 * one changes nothing. A signed transaction carries the seed owner's witness;
 * the seed outputs and `OWNED_OUTPUT` are locked to that owner's key. */
import {
  computeHash28,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeMidgardSpendInputItem,
  hashMidgardValidationRejectionReasonV1,
} from "@al-ft/midgard-core";
import {
  deriveMidgardForcedTxProofSource,
  encodeMidgardForcedTxCanonical,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";

import { canonicalBlockEvidenceFromVerifiedPayload } from "../../src/evidence/canonical-block-evidence.js";
import { type LedgerEntry } from "../../src/ledger-at.js";
import { buildCountedRoot } from "../../src/transition-trace/phas.js";
import { admitCompleteCanonicalReplayPredecessor } from "../../src/workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import { createCompleteCanonicalReplayUnion } from "../../src/workflow/complete-replay.create-complete-canonical-replay-union.js";
import type { CompleteCanonicalReplay } from "../../src/workflow/complete-replay.replay-context-identity.js";
import { oracleLedgerRoot } from "../support/ledger-root-oracle.js";
import { singleLedgerAt } from "../support/predecessor-ledger.js";
import {
  authenticatedHeaderObservation,
  buildCanonicalBlockFixture,
  buildFixtureTransaction,
  type FixtureTransaction,
  type FixtureTransactionInput,
  outRefCbor,
  reencodeFixturePayload,
} from "./canonical-block-evidence-fixture.js";
import {
  chronologySeedEntries,
  signedChronologyTransaction,
} from "./input-existence-chronology-seed.js";

const SEEDS = chronologySeedEntries();
/** Owner-locked seed outputs of the predecessor ledger. */
export const SEED = SEEDS[0]!.outRef;
export const SECOND_SEED = SEEDS[1]!.outRef;
/** An output locked to the seed owner's key, of the seed's value. */
export const OWNED_OUTPUT = SEEDS[0]!.output;
/** An out-ref no ledger of the chain holds. */
export const ABSENT = outRefCbor(0x99, 4n);
/** The root of the ledger the chain's block starts from. */
export const seedLedgerRoot = (): Promise<string> => oracleLedgerRoot(SEEDS);

export type ChainEvent = Readonly<{
  input: FixtureTransactionInput;
  signed: boolean;
}> &
  (
    | Readonly<{ kind: "normal" }>
    | Readonly<{
        kind: "forced";
        /** The operator's committed verdict; a valid one applies. */
        verdict: SDK.ForcedInclusionTxV1["verdict"];
      }>
  );

/** The out-ref of output `index` of the chain's event `tx`. */
export const createdBy = (tx: FixtureTransaction, index = 0): Buffer =>
  encodeMidgardSpendInputItem({
    txId: Buffer.from(tx.txId, "hex"),
    outputIndex: index,
  });

/** The transaction an event commits, signed by the seed owner when asked. */
export const chainTransaction = (event: ChainEvent): FixtureTransaction =>
  event.signed
    ? signedChronologyTransaction(event.input)
    : buildFixtureTransaction(event.input);

export const spendSignerEventChain = async (
  chain: readonly ChainEvent[],
  /** Header fields an L1 state queue needs from the block it commits: the
   * block spans one second from `startTime` and commits at `blockSlot`. */
  header?: Readonly<{
    operatorVkey: string;
    startTime: bigint;
    blockSlot: bigint;
    prevHeaderHash: string;
  }>,
) => {
  const predecessorFixture = await buildCanonicalBlockFixture({
    transactions: [],
    utxos: SEEDS.map(({ outRef, output }) => ({ key: outRef, value: output })),
  });
  const entries = new Map<string, LedgerEntry>(
    SEEDS.map((entry) => [entry.outRef.toString("hex"), entry]),
  );
  const txs = chain.map(chainTransaction);
  const normals: FixtureTransaction[] = [];
  const forced: SDKDa.DaPayloadEntry[] = [];
  const forcedPreimages: SDKDa.DaPayloadEntry[] = [];
  const trace: SDKDa.DaPayloadEntry[] = [];
  const events: SDKDa.DaPayloadEntry[] = [];
  const validations: SDKDa.DaPayloadEntry[] = [];
  const keys: SDK.EventKey[] = [];
  const orders: (SDK.OutputReference | null)[] = [];
  for (const [index, event] of chain.entries()) {
    const tx = txs[index]!;
    const before = await oracleLedgerRoot([...entries.values()]);
    const applies =
      event.kind === "normal" || event.verdict === "ForcedTxValid";
    if (applies) {
      for (const key of event.input.spendInputs)
        entries.delete(key.toString("hex"));
      for (const [outputIndex, output] of (
        event.input.outputs ?? []
      ).entries()) {
        const key = createdBy(tx, outputIndex);
        entries.set(key.toString("hex"), { outRef: key, output });
      }
    }
    const after = await oracleLedgerRoot([...entries.values()]);
    let eventKey: SDK.EventKey;
    let phase: SDK.TransitionPhase;
    let rejection: SDK.RejectionReason | null = null;
    if (event.kind === "normal") {
      normals.push(tx);
      eventKey = { L2TransactionEventKey: { tx_id: tx.txId } };
      phase = "L2Transaction";
      orders.push(null);
    } else {
      const full = materializeMidgardForcedTxFromCanonical(
        decodeMidgardNativeTxFullFromCanonicalCbor(tx.canonicalCbor),
      );
      const source = deriveMidgardForcedTxProofSource(full);
      const order: SDK.OutputReference = {
        transactionId: (0xc1 + index).toString(16).repeat(32),
        outputIndex: 0n,
      };
      const orderCbor = Data.to(order, SDK.OutputReference);
      forced.push([
        orderCbor,
        Data.to(
          {
            tx_id: tx.txId,
            submitted_source: {
              compact_cbor: source.compactCbor.toString("hex"),
              witness_set_compact_cbor:
                source.witnessSetCompactCbor.toString("hex"),
              field_preimage_lengths_cbor:
                source.fieldPreimageLengthsCbor.toString("hex"),
            },
            verdict: event.verdict,
          } satisfies SDK.ForcedInclusionTxV1,
          SDK.ForcedInclusionTxV1,
        ),
      ]);
      forcedPreimages.push([
        orderCbor,
        encodeMidgardForcedTxCanonical(full).toString("hex"),
      ]);
      eventKey = { ForcedTransactionEventKey: { tx_order_id: order } };
      phase = "ForcedTransaction";
      if (event.verdict !== "ForcedTxValid")
        rejection = event.verdict.ForcedTxInvalid.reason;
      orders.push(order);
    }
    keys.push(eventKey);
    const step = BigInt(index);
    trace.push([
      Data.to(step),
      Data.to(
        {
          schema_version: 1n,
          step_index: step,
          event_key: eventKey,
          phase,
          pre_utxos_root: before,
          post_utxos_root: after,
        },
        SDK.TransitionStep,
      ),
    ]);
    events.push([
      Data.to(eventKey, SDK.EventKey),
      Data.to({ step_index: step, phase }, SDK.EventToStepValue),
    ]);
    validations.push([
      Data.to(eventKey, SDK.EventKey),
      Data.to(
        {
          schema_version: 1n,
          machine_version: 1n,
          trace_root: "91".repeat(32),
          step_count: 1n,
          initial_state_hash: "92".repeat(32),
          terminal_state_hash: "93".repeat(32),
          verdict: rejection === null ? "Accepted" : "Rejected",
          rejection_code_hash:
            rejection === null
              ? "00".repeat(32)
              : hashMidgardValidationRejectionReasonV1(rejection).toString(
                  "hex",
                ),
        },
        SDK.ValidationTraceDescriptor,
      ),
    ]);
  }
  for (const rows of [forced, forcedPreimages, trace, events, validations])
    rows.sort(([left], [right]) => (left < right ? -1 : left > right ? 1 : 0));
  const base = await buildCanonicalBlockFixture({
    transactions: normals,
    prevHeaderHash: header?.prevHeaderHash ?? predecessorFixture.headerHash,
    prevUtxosRoot: predecessorFixture.header.utxosRoot,
  });
  const root = async (domain: SDK.RootDomain, rows: SDKDa.DaPayloadEntry[]) =>
    (
      await buildCountedRoot(
        domain,
        rows.map(([key, value]) => ({
          key: Buffer.from(key, "hex"),
          value: Buffer.from(value, "hex"),
        })),
      )
    ).root;
  const committed: SDK.Header = {
    ...base.header,
    ...(header === undefined
      ? {}
      : {
          operatorVkey: header.operatorVkey,
          startTime: header.startTime,
          endTime: header.startTime + 1_000n,
          blockSlot: header.blockSlot,
        }),
    forcedTransactionCount: BigInt(forced.length),
    totalEventCount: BigInt(trace.length),
    transitionStepCount: BigInt(trace.length),
    validationTraceCount: 0n,
    utxosRoot: await oracleLedgerRoot([...entries.values()]),
    forcedTransactionsRoot: await root(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      forced,
    ),
    transitionTraceRoot: await root(SDK.ROOT_DOMAINS.transitionTrace, trace),
    eventToStepRoot: await root(SDK.ROOT_DOMAINS.eventToStep, events),
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  };
  const headerHash = computeHash28(SDK.encodeHeaderCbor(committed)).toString(
    "hex",
  );
  const body = base.payload.block_body;
  const payload: SDKDa.DaPayload = {
    ...base.payload,
    block_body: {
      ...body,
      header: committed,
      header_hash: headerHash,
      forced_transactions: forced,
      forced_transaction_preimages: forcedPreimages,
      transition_trace: trace,
      event_to_step: events,
      validation_traces: validations,
      counts: {
        ...body.counts,
        forcedTransactionCount: committed.forcedTransactionCount,
        totalEventCount: committed.totalEventCount,
        transitionStepCount: committed.transitionStepCount,
        validationTraceCount: BigInt(validations.length),
      },
    },
  };
  const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation({
      header: committed,
      headerHash,
    }),
    payloadEnvelopeCbor: await reencodeFixturePayload(payload),
    daProvenance: {
      trustClass: "public_or_permissionless_da",
      sourceId: "test/spend-signer-event-chain",
      grade: "security",
    },
  });
  const context = {
    predecessor: await admitCompleteCanonicalReplayPredecessor({
      currentEvidence: evidence,
      ledgerAt: singleLedgerAt(
        committed.prevHeaderHash,
        SEEDS,
        committed.prevUtxosRoot,
      ),
    }),
  };
  return {
    evidence,
    context,
    txs,
    keys,
    /** Event `index`'s forced order, or null for a normal transaction. */
    order: (index: number) => orders[index] ?? null,
    /** Event `index`'s position in its own source frontier. */
    position: (index: number) =>
      BigInt(
        orders[index] === null
          ? evidence.reconstruction.transactions.findIndex(
              ({ txId }) => txId === txs[index]!.txId,
            )
          : evidence.reconstruction.forcedTransactions.findIndex(
              ({ value }) => value.tx_id === txs[index]!.txId,
            ),
      ),
    replay: async (members: readonly CompleteCanonicalReplay[]) =>
      (members.length === 1
        ? members[0]!
        : createCompleteCanonicalReplayUnion(members)
      ).replay(evidence, context),
  };
};
