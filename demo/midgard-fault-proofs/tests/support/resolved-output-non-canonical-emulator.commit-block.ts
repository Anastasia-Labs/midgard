import { Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import {
  computeMidgardNativeTxId,
  deriveMidgardNativeTxWitnessSetCompact,
  encodeMidgardNativeTxCanonical,
  encodeMidgardNativeTxCompact,
  encodeMidgardNativeTxWitnessSetCompact,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core";
import {
  deriveMidgardForcedTxProofSource,
  encodeMidgardForcedTxCanonical,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import {
  type EventKey,
  EventKeySchema,
  type EventToStepValue,
  EventToStepValueSchema,
  type ForcedInclusionTxV1,
  ForcedInclusionTxV1Schema,
  type Header,
  OutputReference,
  Proof,
  type RejectionReason,
  ROOT_DOMAINS,
  type RootMembershipProof,
  type TransitionStep,
  TransitionStepSchema,
} from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import type { ResolvedOutputPreStateMaterial } from "../../src/resolved-output-non-canonical/authenticated-workflow.resolved-output-non-canonical-config-from-binding.js";
import { buildResolvedOutputNonCanonicalStep01Accepted } from "../../src/resolved-output-non-canonical/submit-step-01-accepted.js";
import { nativeTxFromCoreCompact } from "../../src/step-support.js";
import { buildCountedRoot } from "../../src/transition-trace/phas.js";
import { membershipProof } from "../../src/transition-trace/witnesses.build-source-membership-proof.js";
import {
  makeHeader,
  transitionTraceDaEntry,
  transitionTraceOutRef,
} from "./emulator/header-fixtures.js";
import { l2TransactionSourceCbor } from "./emulator/native-tx.js";
import { type ResolvedOutputContext } from "./resolved-output-non-canonical-emulator.build-prior-ledger.js";
import { setupFraudulentBlock } from "./submit-init/removal.js";
import {
  EMULATOR_HEADER_CLOCK_HEADROOM_MS,
  emulatorSuccessorHeaderStart,
  submitSuccessorBlockTx,
} from "./submit-init/successor.js";
import { countedTransactionsRoot } from "./submit-init/transaction-material.js";

export type CommittedBlock = Readonly<{
  fraudulentBlockOutRef: string;
  headerHash: string;
  header: Header;
  nativeTx: MidgardNativeTxFull;
  nativeTxId: string;
  canonicalCbor: Buffer;
  /** Exact source-kind compact bytes step 02 anchors on. */
  compactCborHex: string;
  witnessSetCompactCborHex: string;
  accepted?: {
    readonly txInclusion: Parameters<
      typeof buildResolvedOutputNonCanonicalStep01Accepted
    >[0]["txInclusion"];
    readonly transactionsRoot: string;
  };
  forced?: {
    readonly leaf: ForcedInclusionTxV1;
    readonly membership: RootMembershipProof<
      OutputReference,
      ForcedInclusionTxV1
    >;
    readonly reason: RejectionReason;
  };
  /** The openings of the subject's own event and transition step. */
  preState: ResolvedOutputPreStateMaterial;
  /** The same openings for the forced creator applied before the subject. */
  precedingPreState?: ResolvedOutputPreStateMaterial;
}>;

/** One event of the challenged block and the transition step applying it. */
type BlockEvent = Readonly<{
  eventKey: EventKey;
  phase: TransitionStep["phase"];
  preRoot: string;
  postRoot: string;
}>;

/**
 * The transition-trace and event-to-step roots over `events`, in step order,
 * with the openings of each event under them.
 */
const commitEvents = async (events: readonly BlockEvent[]) => {
  const steps = events.map(
    ({ eventKey, phase, preRoot, postRoot }, index): TransitionStep => ({
      schema_version: 1n,
      step_index: BigInt(index),
      event_key: eventKey,
      phase,
      pre_utxos_root: preRoot,
      post_utxos_root: postRoot,
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    }),
  );
  const values = events.map(
    ({ phase }, index): EventToStepValue => ({
      step_index: BigInt(index),
      phase,
    }),
  );
  const traceRows = steps.map((step) =>
    transitionTraceDaEntry({
      key: step.step_index,
      keySchema: Data.Integer() as never,
      value: step,
      valueSchema: TransitionStepSchema,
    }),
  );
  const eventRows = events.map(({ eventKey }, index) =>
    transitionTraceDaEntry({
      key: eventKey,
      keySchema: EventKeySchema,
      value: values[index]!,
      valueSchema: EventToStepValueSchema,
    }),
  );
  const counted = async (
    domain: Parameters<typeof buildCountedRoot>[0],
    rows: readonly (readonly [string, string])[],
  ) =>
    await buildCountedRoot(
      domain,
      rows.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    );
  const [transitionRoot, eventRoot] = await Promise.all([
    counted(ROOT_DOMAINS.transitionTrace, traceRows),
    counted(ROOT_DOMAINS.eventToStep, eventRows),
  ]);
  const openings = async (header: Header, index: number) => ({
    header,
    eventMembership: await membershipProof({
      root: eventRoot,
      entry: {
        key: events[index]!.eventKey,
        value: values[index]!,
        keyBytes: Buffer.from(eventRows[index]![0], "hex"),
        valueBytes: Buffer.from(eventRows[index]![1], "hex"),
      },
    }),
    stepMembership: await membershipProof({
      root: transitionRoot,
      entry: {
        key: BigInt(index),
        value: steps[index]!,
        keyBytes: Buffer.from(traceRows[index]![0], "hex"),
        valueBytes: Buffer.from(traceRows[index]![1], "hex"),
      },
    }),
  });
  return {
    transitionTraceRoot: transitionRoot.root,
    eventToStepRoot: eventRoot.root,
    openings,
  };
};

const forcedLeafOf = (
  nativeTx: MidgardNativeTxFull,
  verdict: ForcedInclusionTxV1["verdict"],
): ForcedInclusionTxV1 => {
  const source = deriveMidgardForcedTxProofSource(
    materializeMidgardForcedTxFromCanonical(nativeTx),
  );
  return {
    tx_id: computeMidgardNativeTxId(nativeTx).toString("hex"),
    submitted_source: {
      compact_cbor: source.compactCbor.toString("hex"),
      witness_set_compact_cbor: source.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        source.fieldPreimageLengthsCbor.toString("hex"),
    },
    verdict,
  };
};

/**
 * Commits a predecessor, then the challenged successor: an accepted block
 * carrying `nativeTx` under its transactions root, or a forced block whose
 * counted forced-transactions root carries the leaf rejected for `reason`.
 * The subject's transition step starts from `priorRoot`. Without `preceding`
 * that is the block-start ledger; with it, a valid forced creator applies
 * first, moving the ledger from `preceding.blockStartRoot` to `priorRoot`.
 */
export const commitBlock = async ({
  context,
  nativeTx,
  priorRoot,
  reason,
  preceding,
}: {
  readonly context: ResolvedOutputContext;
  readonly nativeTx: MidgardNativeTxFull;
  readonly priorRoot: string;
  /** Present for a forced (rejected) leaf, absent for an accepted transaction. */
  readonly reason?: RejectionReason;
  /** A valid forced transaction the block applies before the subject. */
  readonly preceding?: Readonly<{
    nativeTx: MidgardNativeTxFull;
    blockStartRoot: string;
  }>;
}): Promise<CommittedBlock> => {
  if (preceding !== undefined && reason === undefined)
    throw new Error("a preceding forced creator needs a forced subject");
  const blockStartRoot = preceding?.blockStartRoot ?? priorRoot;
  const { harness, catalogue } = context;
  const nativeTxId = computeMidgardNativeTxId(nativeTx).toString("hex");
  const canonicalCbor = (
    reason === undefined
      ? encodeMidgardNativeTxCanonical
      : encodeMidgardForcedTxCanonical
  )(nativeTx);
  const witnessSetCompactCborHex = encodeMidgardNativeTxWitnessSetCompact(
    deriveMidgardNativeTxWitnessSetCompact(nativeTx.witnessSet),
  ).toString("hex");

  let accepted: CommittedBlock["accepted"];
  let forced: CommittedBlock["forced"];
  let compactCborHex = encodeMidgardNativeTxCompact(nativeTx.compact).toString(
    "hex",
  );
  // The transactions trie carrying the subject. The accepted successor
  // commits it; the predecessor of either shape commits it too, as a valid
  // one-transaction block whose content the proofs never touch.
  const sourceCbor = l2TransactionSourceCbor(nativeTx);
  const store = new Store(undefined);
  await store.ready();
  const trie = new Trie(store);
  await trie.insert(
    Buffer.from(nativeTxId, "hex"),
    Buffer.from(sourceCbor, "hex"),
  );
  const proof = await trie.prove(Buffer.from(nativeTxId, "hex"));
  const transactionsRoot = Buffer.from(trie.hash).toString("hex");
  if (reason === undefined) {
    accepted = {
      transactionsRoot,
      txInclusion: {
        nativeTxId,
        nativeTx: nativeTxFromCoreCompact(nativeTx.compact),
        nativeTxCompactCbor: compactCborHex,
        l2TransactionSourceCbor: sourceCbor,
        transactionsPhasRoot: transactionsRoot,
        txMembershipProof: Data.from(proof.toCBOR().toString("hex"), Proof),
        txMembershipProofCbor: proof.toCBOR().toString("hex"),
      },
    };
  }
  const predecessor = await setupFraudulentBlock({
    funderLucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    catalogue,
    fixture: {
      transactionsRoot,
      l2TransactionCount: 1n,
      utxosRoot: blockStartRoot,
      headerDurationMs: EMULATOR_HEADER_CLOCK_HEADROOM_MS,
    },
  });
  const targetStart = emulatorSuccessorHeaderStart({
    predecessorEndTime: predecessor.header.endTime,
    emulator: harness.emulator,
  });
  let header: Header;
  let events: Awaited<ReturnType<typeof commitEvents>>;
  if (reason === undefined) {
    // An accepted transaction is the block's one event.
    events = await commitEvents([
      {
        eventKey: { L2TransactionEventKey: { tx_id: nativeTxId } },
        phase: "L2Transaction",
        preRoot: priorRoot,
        postRoot: priorRoot,
      },
    ]);
    header = {
      ...makeHeader(
        predecessor.header.operatorVkey,
        targetStart,
        await countedTransactionsRoot(transactionsRoot, 1n),
        1n,
      ),
      prevHeaderHash: predecessor.headerHash,
      prevUtxosRoot: priorRoot,
      transitionTraceRoot: events.transitionTraceRoot,
      eventToStepRoot: events.eventToStepRoot,
    };
  } else {
    const leaf = forcedLeafOf(nativeTx, { ForcedTxInvalid: { reason } });
    compactCborHex = leaf.submitted_source.compact_cbor;
    const key = transitionTraceOutRef("f1");
    const leaves = [
      ...(preceding === undefined
        ? []
        : [
            {
              key: transitionTraceOutRef("f0"),
              leaf: forcedLeafOf(preceding.nativeTx, "ForcedTxValid"),
            },
          ]),
      { key, leaf },
    ].map((entry) => ({
      ...entry,
      keyBytes: Buffer.from(Data.to(entry.key, OutputReference), "hex"),
      valueBytes: Buffer.from(
        Data.to(entry.leaf as never, ForcedInclusionTxV1Schema as never),
        "hex",
      ),
    }));
    const counted = await buildCountedRoot(
      ROOT_DOMAINS.forcedTransactionsV1,
      leaves.map(({ keyBytes, valueBytes }) => ({
        key: keyBytes,
        value: valueBytes,
      })),
    );
    const forcedStore = new Store(undefined);
    await forcedStore.ready();
    const forcedTrie = new Trie(forcedStore);
    for (const { keyBytes, valueBytes } of leaves)
      await forcedTrie.insert(keyBytes, valueBytes);
    const keyBytes = leaves[leaves.length - 1]!.keyBytes;
    const membership: RootMembershipProof<
      OutputReference,
      ForcedInclusionTxV1
    > = {
      domain: ROOT_DOMAINS.forcedTransactionsV1,
      root: counted.root,
      phas_root: counted.phasRoot,
      count: counted.count,
      key,
      value: leaf,
      proof: Data.from(
        (await forcedTrie.prove(keyBytes)).toCBOR().toString("hex"),
        Proof,
      ),
    };
    forced = { leaf, membership, reason };
    // The header's other event commitments carry every forced event too
    // (`header_v1_is_valid`). The creator moves the
    // ledger to `priorRoot`; the rejected subject leaves it there.
    events = await commitEvents([
      ...(preceding === undefined
        ? []
        : [
            {
              eventKey: {
                ForcedTransactionEventKey: {
                  tx_order_id: transitionTraceOutRef("f0"),
                },
              },
              phase: "ForcedTransaction" as const,
              preRoot: blockStartRoot,
              postRoot: priorRoot,
            },
          ]),
      {
        eventKey: { ForcedTransactionEventKey: { tx_order_id: key } },
        phase: "ForcedTransaction",
        preRoot: priorRoot,
        postRoot: priorRoot,
      },
    ]);
    const eventCount = BigInt(leaves.length);
    header = {
      ...makeHeader(predecessor.header.operatorVkey, targetStart),
      prevHeaderHash: predecessor.headerHash,
      prevUtxosRoot: blockStartRoot,
      utxosRoot: priorRoot,
      forcedTransactionsRoot: counted.root,
      transitionTraceRoot: events.transitionTraceRoot,
      eventToStepRoot: events.eventToStepRoot,
      forcedTransactionCount: eventCount,
      totalEventCount: eventCount,
      transitionStepCount: eventCount,
    };
  }
  const target = await submitSuccessorBlockTx({
    lucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    anchorBlockUnit: predecessor.stateQueueBlockUnit,
    header,
    hubOracle: predecessor.hubOracle,
    scheduler: predecessor.scheduler,
    activeOperatorNode: predecessor.activeOperatorNode,
    activeOperatorNodeUnit: predecessor.activeOperatorNodeUnit,
  });
  const subjectStep = preceding === undefined ? 0 : 1;
  return {
    preState: await events.openings(target.header, subjectStep),
    ...(preceding === undefined
      ? {}
      : { precedingPreState: await events.openings(target.header, 0) }),
    fraudulentBlockOutRef: target.successorOutRef,
    headerHash: target.successorHeaderHash,
    header: target.header,
    nativeTx,
    nativeTxId,
    canonicalCbor,
    compactCborHex,
    witnessSetCompactCborHex,
    ...(accepted === undefined ? {} : { accepted }),
    ...(forced === undefined ? {} : { forced }),
  };
};
