import {
  decodeMidgardNativeTxProofFieldLengths,
  EMPTY_CBOR_LIST,
  encodeMidgardNativeTxProofFieldLengths,
} from "@al-ft/midgard-core/codec";
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  computeDaSha256Hash,
  DaRequestResponseProtocol,
  decodeDaEventToStepByEventRequestCbor,
  decodeDaPayloadByHeaderRequestCbor,
  decodeDaProofBundleByHeaderRequestCbor,
  decodeDaTraceStepByIndexRequestCbor,
  encodeDaEventToStepByEventResponseCbor,
  encodeDaMetadataByHeaderResponseCbor,
  encodeDaPayloadByHeaderResponseCbor,
  encodeDaProofBundleByHeaderResponseCbor,
  encodeDaTraceStepByIndexResponseCbor,
} from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { h28, h32 } from "@al-ft/midgard-test-support/hex";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { fetchFraudProofEvidence } from "../src/evidence/fraud-proof-evidence.js";
import { detectFieldPreimageLengthCompleteReplay } from "../src/field-preimage-length-mismatch/evidence.js";
import { prepareAcceptedFieldPreimageLengthMismatch } from "../src/field-preimage-length-mismatch/prepare-accepted.js";
import { detectTransitionTraceFaults } from "../src/transition-trace/detect.detect-single-ledger-transitions.js";
import type { RetainedDaLibp2pTransport } from "../src/transition-trace/fetch.admit-retained-da-provenance.js";
import { DaLibp2pRetainedDaSource } from "../src/transition-trace/fetch.da-libp2p-retained-da-source.js";
import { fetchRetainedDaPayloadByHeaderHash } from "../src/transition-trace/fetch.fetch-retained-da-payload-by-header-hash.js";
import { reconstructDaPayload } from "../src/transition-trace/reconstruct.reconstruct-da-payload.js";
import {
  buildInvalidForcedTransactionNoOpWitness,
  buildL2TransactionTransitionWitness,
  buildOmittedDueL1EventFault,
  type OmittedDueL1EventEvidence,
  type OutOfWindowSourceEventEvidence,
} from "../src/transition-trace/witnesses.build-omitted-due-l1-event-fault.js";
import {
  buildOutOfWindowSourceEventFault,
  buildTransitionFaultProof,
} from "../src/transition-trace/witnesses.build-out-of-window-source-event-fault.js";
import { buildIndexedTraceProof } from "../src/transition-trace/witnesses.build-source-membership-proof.js";
import {
  buildEventToStepMismatchFault,
  buildSourceNonMembershipProof,
  buildSourcePhaseMismatchFault,
  buildTraceBoundaryFault,
} from "../src/transition-trace/witnesses.build-source-non-membership-proof.js";
import { buildL2ReplayFixture } from "./transition-trace-challenger.build-l2-replay-fixture.js";
import {
  authenticatedObservation,
  buildPayloadFixture,
  depositEventKey,
  detectInDomainFieldPreimageLength,
  forcedEventKey,
  type L2ReplayFixture,
  reconstruct,
  retainedSource,
  withdrawalEventKey,
} from "./transition-trace-challenger.build-payload-fixture.js";
import {
  address,
  depositInfo,
  encodedEntry,
  entry,
  eventToStepEntry,
  forcedTx,
  forcedTxInvalidPlutus,
  LEDGER_OUTPUT_CBOR,
  nativeMaterial,
  outRef,
  rawLedgerEntry,
  spendInputItem,
  TAG4_OUTPUT_REQUIRED_FIELDS,
  tag4OutputWithNonMinimalLovelace,
  tag4OutputWithNonMinimalQuantity,
  tag4OutputWithOpaqueDatum,
  tag4OutputWithOpaqueNativeScript,
  tag4OutputWithPreservedAssetOrder,
  traceEntryWithKey,
  utxoRootWithDescriptors,
  withdrawalInfo,
} from "./transition-trace-challenger.native-material.js";

describe("transition-trace challenger tooling", () => {
  it("reconstructs exact Aiken withdrawal asset maps and refuses alternate framing or root substitution", async () => {
    const info = withdrawalInfo(2);
    info.body.l2_value.set(h28(8), new Map([["01", 5n]]));
    const key = Data.to(outRef(4), SDK.OutputReference);
    const encoded = SDKFraudProof.committedWithdrawalValueBytes(info);
    const lucidEncoded = Data.to(info, SDK.WithdrawalInfo);
    expect(encoded).not.toBe(lucidEncoded);
    const eventKey = withdrawalEventKey(outRef(4));
    const source = {
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "Withdrawal" as const,
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(eventKey, { step_index: 0n, phase: "Withdrawal" }),
      ],
    };
    const fixture = await buildPayloadFixture({
      ...source,
      withdrawals: [[key, encoded]],
    });
    const admitted = await reconstruct(fixture);
    expect(admitted.withdrawals[0]!.valueBytes.toString("hex")).toBe(encoded);
    const alternate = await buildPayloadFixture({
      ...source,
      withdrawals: [[key, lucidEncoded]],
    });
    await expect(reconstruct(alternate)).rejects.toThrow(
      /Failed to decode withdrawals/u,
    );
    await expect(
      reconstructDaPayload({
        payloadEnvelopeCbor: alternate.payloadEnvelopeCbor,
        expectedHeaderHash: fixture.headerHash,
        committedHeader: fixture.header,
      }),
    ).rejects.toThrow();
  });

  const expectBuildableDetection = (
    detections: readonly unknown[],
    expected: {
      readonly kind: string;
      readonly invariant: string;
    },
  ) =>
    expect(detections).toEqual(
      expect.arrayContaining([
        expect.objectContaining({
          buildable: true,
          ...expected,
        }),
      ]),
    );

  it("reconstructs every DA payload V1 root and rejects header/root mismatches", async () => {
    const txOrderId = outRef(1);
    const forced = forcedTx(10);
    const finalUtxo = rawLedgerEntry(1);
    const finalRoot = await utxoRootWithDescriptors([finalUtxo]);
    const eventKey = forcedEventKey(txOrderId);
    const step: SDK.TransitionStep = {
      schema_version: 1n,
      step_index: 0n,
      event_key: eventKey,
      phase: "ForcedTransaction",
      pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
      post_utxos_root: finalRoot.root,
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    };
    const fixture = await buildPayloadFixture({
      utxos: [finalUtxo],
      forcedTransactions: [
        encodedEntry({
          key: txOrderId,
          keySchema: SDK.OutputReference as never,
          value: forced,
          valueSchema: SDK.ForcedInclusionTxV1Schema,
        }),
      ],
      steps: [step],
      eventToStep: [
        eventToStepEntry(eventKey, {
          step_index: 0n,
          phase: "ForcedTransaction",
        }),
      ],
    });

    const result = await reconstruct(fixture);

    expect(result.roots).toEqual({
      withdrawalsRoot: fixture.header.withdrawalsRoot,
      forcedTransactionsRoot: fixture.header.forcedTransactionsRoot,
      transactionsRoot: fixture.header.transactionsRoot,
      depositsRoot: fixture.header.depositsRoot,
      transitionTraceRoot: fixture.header.transitionTraceRoot,
      eventToStepRoot: fixture.header.eventToStepRoot,
      validationTracesRoot: fixture.header.validationTracesRoot,
    });
    expect(result.counts.totalEventCount).toBe(1n);

    const badHeader = {
      ...fixture.header,
      withdrawalsRoot: h32(99),
    };
    const badHeaderHash = await Effect.runPromise(
      SDK.hashBlockHeader(badHeader),
    );
    const badPayload: SDKDa.DaPayload = {
      ...fixture.payload,
      block_body: {
        ...fixture.payload.block_body,
        header_hash: badHeaderHash,
        header: badHeader,
      },
    };
    await expect(
      reconstructDaPayload({
        payloadEnvelopeCbor: await wrapDaPayload(
          SDKDa.encodeDaPayload(badPayload),
          { mode: "identity" },
        ),
        expectedHeaderHash: badHeaderHash,
        committedHeader: badHeader,
      }),
    ).rejects.toMatchObject({ code: "rootMismatch" });
  });

  it("rejects sparse, out-of-range, and key/value-mismatched transition traces", async () => {
    const sparseSteps: SDK.TransitionStep[] = [
      {
        schema_version: 1n,
        step_index: 0n,
        event_key: depositEventKey(outRef(2)),
        phase: "Deposit",
        pre_utxos_root: h32(2),
        post_utxos_root: h32(3),
        pre_fees_collected: 0n,
        post_fees_collected: 0n,
      },
      {
        schema_version: 1n,
        step_index: 2n,
        event_key: depositEventKey(outRef(3)),
        phase: "Deposit",
        pre_utxos_root: h32(4),
        post_utxos_root: h32(5),
        pre_fees_collected: 0n,
        post_fees_collected: 0n,
      },
    ];
    await expect(
      reconstruct(await buildPayloadFixture({ steps: sparseSteps })),
    ).rejects.toMatchObject({
      code: "invalidPayloadEntries",
      message: expect.stringContaining("outside"),
    });

    const mismatchedStep: SDK.TransitionStep = {
      schema_version: 1n,
      step_index: 1n,
      event_key: depositEventKey(outRef(4)),
      phase: "Deposit",
      pre_utxos_root: h32(6),
      post_utxos_root: h32(7),
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    };
    await expect(
      reconstruct(
        await buildPayloadFixture({
          steps: [mismatchedStep],
          transitionTraceEntries: [traceEntryWithKey(0n, mismatchedStep)],
        }),
      ),
    ).rejects.toMatchObject({
      code: "invalidPayloadEntries",
      message: expect.stringContaining("must equal"),
    });
  });

  it("reconstructs a dense zero-based transition trace", async () => {
    const steps: SDK.TransitionStep[] = [
      {
        schema_version: 1n,
        step_index: 0n,
        event_key: depositEventKey(outRef(5)),
        phase: "Deposit",
        pre_utxos_root: h32(8),
        post_utxos_root: h32(9),
        pre_fees_collected: 0n,
        post_fees_collected: 0n,
      },
      {
        schema_version: 1n,
        step_index: 1n,
        event_key: depositEventKey(outRef(6)),
        phase: "Deposit",
        pre_utxos_root: h32(10),
        post_utxos_root: h32(11),
        pre_fees_collected: 0n,
        post_fees_collected: 0n,
      },
    ];
    const reconstruction = await reconstruct(
      await buildPayloadFixture({ steps }),
    );

    expect(reconstruction.transitionTrace.map(({ key }) => key)).toEqual([
      0n,
      1n,
    ]);
    expect(reconstruction.traceByStepIndex.has(0n)).toBe(true);
    expect(reconstruction.traceByStepIndex.has(1n)).toBe(true);
  });

  it("builds witness redeemers for each Task08 proof family from reconstructed DA data", async () => {
    const withdrawalId = outRef(2);
    const eventKey = withdrawalEventKey(withdrawalId);
    const withdrawalInfo: SDK.WithdrawalInfo = {
      body: {
        l2_outref: outRef(22),
        l2_owner: h28(23),
        l2_value: new Map(),
        l1_address: address(24),
        l1_datum: "NoDatum",
      },
      signature: [h32(25), h32(26)],
      validity: "IncorrectWithdrawalSignature",
    };
    const step: SDK.TransitionStep = {
      schema_version: 1n,
      step_index: 0n,
      event_key: eventKey,
      phase: "Deposit",
      pre_utxos_root: h32(30),
      post_utxos_root: h32(31),
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    };
    const fixture = await buildPayloadFixture({
      prevUtxosRoot: h32(29),
      withdrawals: [
        encodedEntry({
          key: withdrawalId,
          keySchema: SDK.OutputReference as never,
          value: withdrawalInfo,
          valueSchema: SDK.WithdrawalInfoSchema,
        }),
      ],
      steps: [step],
      eventToStep: [
        eventToStepEntry(eventKey, {
          step_index: 0n,
          phase: "Deposit",
        }),
      ],
    });
    const reconstruction = await reconstruct(fixture);

    const boundary = await buildTraceBoundaryFault({
      reconstruction,
      side: "TraceStart",
      stepIndex: 0n,
    });
    const eventMismatch = await buildEventToStepMismatchFault({
      reconstruction,
      stepIndex: 0n,
    });
    const sourcePhase = await buildSourcePhaseMismatchFault({
      reconstruction,
      stepIndex: 0n,
    });
    const invalidNoOp = SDKFraudProof.invalidOneStepTransitionFault(
      await buildInvalidForcedTransactionNoOpWitness({
        reconstruction: await reconstruct(
          await buildPayloadFixture({
            forcedTransactions: [
              encodedEntry({
                key: outRef(3),
                keySchema: SDK.OutputReference as never,
                value: forcedTx(40, forcedTxInvalidPlutus),
                valueSchema: SDK.ForcedInclusionTxV1Schema,
              }),
            ],
            steps: [
              {
                schema_version: 1n,
                step_index: 0n,
                event_key: forcedEventKey(outRef(3)),
                phase: "ForcedTransaction",
                pre_utxos_root: h32(41),
                post_utxos_root: h32(42),
                pre_fees_collected: 0n,
                post_fees_collected: 0n,
              },
            ],
            eventToStep: [
              eventToStepEntry(forcedEventKey(outRef(3)), {
                step_index: 0n,
                phase: "ForcedTransaction",
              }),
            ],
          }),
        ),
        stepIndex: 0n,
      }),
    );
    const omittedEvidence: OmittedDueL1EventEvidence = {
      kind: "forcedTransaction",
      txOrderId: outRef(4),
      eventRefInputIndex: 0n,
      eventAssetName: "aa",
      validityOverride: forcedTxInvalidPlutus,
    };
    const omitted = await buildOmittedDueL1EventFault({
      reconstruction,
      evidence: omittedEvidence,
    });
    const outOfWindowEvidence: OutOfWindowSourceEventEvidence = {
      kind: "withdrawal",
      withdrawalId,
    };
    const outOfWindow = await buildOutOfWindowSourceEventFault({
      reconstruction,
      evidence: outOfWindowEvidence,
    });
    const count = SDKFraudProof.countFault("HeaderTotalCountMismatch");

    for (const fault of [
      boundary,
      eventMismatch,
      sourcePhase,
      invalidNoOp,
      omitted,
      outOfWindow,
      count,
    ]) {
      const proof = buildTransitionFaultProof({ reconstruction, fault });
      expect(() =>
        Data.from(
          Data.to(proof as never, SDKFraudProof.TransitionFaultProof as never),
          SDKFraudProof.TransitionFaultProof as never,
        ),
      ).not.toThrow();
    }
    await expect(
      buildIndexedTraceProof({ reconstruction, stepIndex: 0n }),
    ).resolves.toMatchObject({ key: 0n });
  });

  it("reconstructs authenticated L2 preimages and builds the tag-4 replay witness", async () => {
    const material = nativeMaterial(70);
    const source: SDK.L2TransactionSource = {
      tx_id: material.txId,
      source: material.source,
    };
    const eventKey: SDK.EventKey = {
      L2TransactionEventKey: { tx_id: material.txId },
    };
    const fixture = await buildPayloadFixture({
      transactions: [
        entry(
          Buffer.from(material.txId, "hex"),
          Buffer.from(Data.to(source, SDK.L2TransactionSource), "hex"),
        ),
      ],
      transactionPreimages: [
        entry(Buffer.from(material.txId, "hex"), material.canonicalCbor),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "L2Transaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: h32(71),
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(eventKey, {
          step_index: 0n,
          phase: "L2Transaction",
        }),
      ],
    });
    const reconstruction = await reconstruct(fixture);
    const witness = await buildL2TransactionTransitionWitness({
      reconstruction,
      stepIndex: 0n,
    });

    expect(reconstruction.transactions[0]).toMatchObject({
      txId: material.txId,
      validity: "TxIsValid",
      spendInputsPreimage: Buffer.from(EMPTY_CBOR_LIST),
      outputsPreimage: Buffer.from(EMPTY_CBOR_LIST),
    });
    expect(witness).toHaveProperty("L2TransactionTransition.source_membership");
    expect(
      Data.to(
        witness as never,
        SDKFraudProof.InvalidOneStepTransitionWitnessSchema as never,
      ),
    ).toMatch(/^d87d/);

    const detections = await detectTransitionTraceFaults(reconstruction, {
      l2TransactionTransitions: [
        { stepIndex: 0n, spentUtxos: [], producedUtxos: [] },
      ],
    });
    expectBuildableDetection(detections, {
      kind: "invalidOneStepTransition",
      invariant: "l2_transaction_transition_matches_authenticated_replay",
    });
    expect(
      detections.find(
        (detection) => detection.kind === "invalidOneStepTransition",
      ),
    ).toMatchObject({
      l2Replay: {
        spendInputCbors: [],
        outputCbors: [],
        spentUtxos: [],
        producedUtxos: [],
      },
    });
  });

  it("rejects whole-block reconstruction but directly prepares an authenticated accepted length mismatch", async () => {
    const material = nativeMaterial(72);
    const lengths = [
      ...decodeMidgardNativeTxProofFieldLengths(
        Buffer.from(material.source.field_preimage_lengths_cbor, "hex"),
      ),
    ];
    lengths[0] = lengths[0]! + 1;
    const source: SDK.L2TransactionSource = {
      tx_id: material.txId,
      source: {
        ...material.source,
        field_preimage_lengths_cbor:
          encodeMidgardNativeTxProofFieldLengths(lengths).toString("hex"),
      },
    };
    const sourceCbor = Data.to(source, SDK.L2TransactionSource);
    const eventKey: SDK.EventKey = {
      L2TransactionEventKey: { tx_id: material.txId },
    };
    const transactions = [
      entry(Buffer.from(material.txId, "hex"), Buffer.from(sourceCbor, "hex")),
    ];
    const fixture = await buildPayloadFixture({
      transactions,
      transactionPreimages: [
        entry(Buffer.from(material.txId, "hex"), material.canonicalCbor),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "L2Transaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(eventKey, {
          step_index: 0n,
          phase: "L2Transaction",
        }),
      ],
    });
    await expect(reconstruct(fixture)).rejects.toMatchObject({
      code: "malformedPayload",
    });
    const direct = await prepareAcceptedFieldPreimageLengthMismatch({
      headerHash: fixture.headerHash,
      committedTransactionsRoot: fixture.header.transactionsRoot,
      l2TransactionCount: fixture.header.l2TransactionCount,
      entries: transactions,
      transactionId: material.txId,
      canonicalTransactionCbor: material.canonicalCbor,
      fieldIndex: 0,
    });
    expect(direct.prepared).toMatchObject({
      direction: "wrongfulAcceptance",
      declaredLength: lengths[0],
      actualLength: lengths[0]! - 1,
    });
    expect(direct.inclusion.l2TransactionSourceCbor).toBe(sourceCbor);
    const production = await detectInDomainFieldPreimageLength(fixture);
    expect(production.prepared).toEqual(direct.prepared);
    expect(production.stageEvidence.acceptedInclusion).toMatchObject({
      nativeTxId: material.txId,
      l2TransactionSourceCbor: sourceCbor,
    });
    const routed = await fetchFraudProofEvidence({
      observation: authenticatedObservation(fixture),
      sources: [retainedSource(fixture)],
      minimumConfirmationDepth: 30,
    });
    expect(routed).toMatchObject({
      kind: "field_preimage_length_mismatch",
      evidence: {
        position: 0n,
        prepared: direct.prepared,
      },
    });
  });

  it("derives an exact forced length-rejection finding and its membership from canonical retained DA", async () => {
    const txOrderId = outRef(73);
    const reason: SDK.RejectionReason = {
      FieldPreimageLengthMismatch: { field_index: 0n },
    };
    const forced = forcedTx(73, {
      ForcedTxInvalid: { reason },
    });
    const eventKey = forcedEventKey(txOrderId);
    const fixture = await buildPayloadFixture({
      forcedTransactions: [
        encodedEntry({
          key: txOrderId,
          keySchema: SDK.OutputReference as never,
          value: forced,
          valueSchema: SDK.ForcedInclusionTxV1Schema,
        }),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(eventKey, {
          step_index: 0n,
          phase: "ForcedTransaction",
        }),
      ],
    });
    const production = await detectInDomainFieldPreimageLength(fixture);
    expect(production.prepared).toMatchObject({
      direction: "wrongfulRejection",
      fieldIndex: 0,
      declaredLength: production.prepared.actualLength,
    });
    expect(production.stageEvidence.forcedMembership).toMatchObject({
      key: txOrderId,
      value: forced,
    });
    expect(production.prepared.direction).toBe("wrongfulRejection");
  });

  it("does not classify an honest forced field-length rejection", async () => {
    const txOrderId = outRef(74);
    const forced = forcedTx(74, {
      ForcedTxInvalid: {
        reason: { FieldPreimageLengthMismatch: { field_index: 0n } },
      },
    });
    const lengths = decodeMidgardNativeTxProofFieldLengths(
      Buffer.from(forced.submitted_source.field_preimage_lengths_cbor, "hex"),
    );
    const honestForced: SDK.ForcedInclusionTxV1 = {
      ...forced,
      submitted_source: {
        ...forced.submitted_source,
        field_preimage_lengths_cbor: encodeMidgardNativeTxProofFieldLengths([
          lengths[0]! + 1,
          ...lengths.slice(1),
        ]).toString("hex"),
      },
    };
    const eventKey = forcedEventKey(txOrderId);
    const fixture = await buildPayloadFixture({
      forcedTransactions: [
        encodedEntry({
          key: txOrderId,
          keySchema: SDK.OutputReference as never,
          value: forced,
          valueSchema: SDK.ForcedInclusionTxV1Schema,
        }),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(eventKey, {
          step_index: 0n,
          phase: "ForcedTransaction",
        }),
      ],
    });
    const reconstruction = await reconstruct(fixture);
    const [entry] = reconstruction.forcedTransactions;
    expect(entry).toBeDefined();
    const block = {
      headerHash: fixture.headerHash,
      header: fixture.header,
      reconstruction: {
        ...reconstruction,
        forcedTransactions: [
          {
            ...entry!,
            value: honestForced,
          },
        ],
      },
    } as never;

    expect(detectFieldPreimageLengthCompleteReplay(block)).toEqual([]);
  });

  it("returns no tag-4 fault when verified delete/insert replay matches the committed post-root", async () => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: true,
    });
    const detections = await detectTransitionTraceFaults(
      fixture.reconstruction,
      { l2TransactionTransitions: [fixture.evidence] },
    );

    expect(
      detections.filter(
        ({ invariant }) =>
          invariant ===
          "l2_transaction_transition_matches_authenticated_replay",
      ),
    ).toEqual([]);
  });

  it("builds a tag-4 fault only after verified delete/insert replay disagrees with the committed post-root", async () => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: false,
    });
    const detections = await detectTransitionTraceFaults(
      fixture.reconstruction,
      { l2TransactionTransitions: [fixture.evidence] },
    );

    expectBuildableDetection(detections, {
      kind: "invalidOneStepTransition",
      invariant: "l2_transaction_transition_matches_authenticated_replay",
    });
  });

  // The challenger side of this arm. `utxos_root` is
  // descriptor-valued everywhere it is produced, so a witness carrying the full
  // output bytes describes an insert the ledger never performed. It must be
  // refused here rather than replayed into a post-root no honest block can
  // equal — on-chain `apply_l2_outputs` binds the same value with `expect`, so
  // a witness that got past this check could not mint either.
  it("refuses a full-output-bytes insert witness against a descriptor-built ledger", async () => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: true,
      producedWitnessValue: "fullOutputBytes",
    });

    await expect(
      detectTransitionTraceFaults(fixture.reconstruction, {
        l2TransactionTransitions: [fixture.evidence],
      }),
    ).rejects.toMatchObject({
      code: "missingWitnessData",
      message: expect.stringContaining(
        "bound to its authenticated transaction output",
      ),
    });
  });

  // The honest half of the pair: byte-for-byte the same block and the same
  // fault, with the descriptor as the inserted value.
  it("accepts a descriptor insert witness against the same descriptor-built ledger", async () => {
    const honest = await buildL2ReplayFixture({
      matchingCommittedRoot: false,
    });
    const replayed = await buildL2ReplayFixture({
      matchingCommittedRoot: false,
      producedWitnessValue: "fullOutputBytes",
    });
    expect(honest.evidence.producedUtxos[0]!.value).not.toEqual(
      replayed.evidence.producedUtxos[0]!.value,
    );

    const detections = await detectTransitionTraceFaults(
      honest.reconstruction,
      {
        l2TransactionTransitions: [honest.evidence],
      },
    );

    expectBuildableDetection(detections, {
      kind: "invalidOneStepTransition",
      invariant: "l2_transaction_transition_matches_authenticated_replay",
    });
  });

  it("replays real four-neighbor MPF branch proofs from a multi-leaf ledger", async () => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: true,
      withBranchProof: true,
    });
    const spent = fixture.evidence.spentUtxos[0]!;
    const produced = fixture.evidence.producedUtxos[0]!;
    const proofSteps = [...spent.delete_proof, ...produced.insert_proof];
    expect(
      proofSteps.some(
        (step) =>
          "Branch" in step &&
          Buffer.from(step.Branch.neighbors, "hex").length === 4 * 32,
      ),
    ).toBe(true);

    const detections = await detectTransitionTraceFaults(
      fixture.reconstruction,
      { l2TransactionTransitions: [fixture.evidence] },
    );
    expect(
      detections.filter(
        ({ invariant }) =>
          invariant ===
          "l2_transaction_transition_matches_authenticated_replay",
      ),
    ).toEqual([]);
  });

  // These output shapes survive the authenticated outputs preimage byte for
  // byte — the Aiken tag-4 encoder neither reorders nor re-canonicalises them,
  // and the field-commitment check below still passes on them. What they do
  // not have is a §5.3 ledger value: the canonical ledger-output decoder
  // refuses a datum that is not canonical Plutus data and a Value whose policy
  // or asset keys are out of order, in both languages alike. With the trie
  // valued by the descriptor rather than the full output bytes, an output with
  // no descriptor is an output `utxos_root` cannot hold, so the replay has
  // nothing to insert and the challenger must fail closed instead of inventing
  // a value. On-chain `apply_l2_outputs` binds the same derivation with
  // `expect`, so the arm aborts on exactly these inputs.
  it.each([
    {
      label: "opaque datum byte ff",
      outputCbor: tag4OutputWithOpaqueDatum(),
    },
    {
      label: "unsorted policy and asset order",
      outputCbor: tag4OutputWithPreservedAssetOrder(),
    },
  ])(
    "refuses to replay $label, which has no canonical ledger value",
    async ({ outputCbor }) => {
      const fixture = await buildL2ReplayFixture({
        matchingCommittedRoot: true,
        outputCbor,
        includeProducedPayloadUtxo: false,
      });

      await expect(
        detectTransitionTraceFaults(fixture.reconstruction, {
          l2TransactionTransitions: [fixture.evidence],
        }),
      ).rejects.toMatchObject({
        code: "missingWitnessData",
        message: expect.stringContaining("no canonical ledger value"),
      });
    },
  );

  // The one shape where the two ledger-output decoders do not yet agree: Aiken
  // `ledger_output_v1.parse_script_ref` treats a native script reference as
  // opaque bytes and builds a descriptor over them, while
  // `decodeMidgardTxOutput` parses the script structurally and rejects bytes
  // that are not a well-formed native script. The divergence predates the trie
  // value moving to the descriptor and is not this arm's to settle; what
  // matters here is the direction. The challenger declines to build a witness
  // it cannot value, which is the safe half — it can only cost a fault proof,
  // never mint one.
  it("refuses to replay opaque native-script bytes the canonical decoder rejects", async () => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: true,
      outputCbor: tag4OutputWithOpaqueNativeScript(),
      includeProducedPayloadUtxo: false,
    });

    await expect(
      detectTransitionTraceFaults(fixture.reconstruction, {
        l2TransactionTransitions: [fixture.evidence],
      }),
    ).rejects.toMatchObject({
      code: "missingWitnessData",
      message: expect.stringContaining("no canonical ledger value"),
    });
  });

  it.each([
    {
      label: "non-minimal lovelace",
      outputCbor: tag4OutputWithNonMinimalLovelace(),
      replayedOutputCbor: Buffer.from(LEDGER_OUTPUT_CBOR, "hex"),
    },
    {
      label: "non-minimal asset quantity",
      outputCbor: tag4OutputWithNonMinimalQuantity(),
      replayedOutputCbor: tag4OutputWithPreservedAssetOrder(),
    },
  ])(
    "rejects $label when canonical outputs disagree with the authenticated compact",
    async ({ outputCbor, replayedOutputCbor }) => {
      const fixture = await buildL2ReplayFixture({
        matchingCommittedRoot: false,
        outputCbor,
        replayedOutputCbor,
        includeProducedPayloadUtxo: false,
      });

      await expect(
        detectTransitionTraceFaults(fixture.reconstruction, {
          l2TransactionTransitions: [fixture.evidence],
        }),
      ).rejects.toMatchObject({
        code: "missingWitnessData",
        message: expect.stringContaining("canonical field commitment"),
      });
    },
  );

  it("rejects a malformed tag-4 mutation proof before reporting a fault", async () => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: false,
    });
    const spent = fixture.evidence.spentUtxos[0]!;
    const malformed: SDKFraudProof.LedgerDeleteWitness = {
      ...spent,
      delete_proof: [
        {
          Branch: {
            skip: 0n,
            neighbors: "00",
          },
        },
      ],
    };

    await expect(
      detectTransitionTraceFaults(fixture.reconstruction, {
        l2TransactionTransitions: [
          {
            ...fixture.evidence,
            spentUtxos: [malformed],
          },
        ],
      }),
    ).rejects.toMatchObject({ code: "missingWitnessData" });
  });

  // §5.3 fields 0/1 fix the item at `82 ‖ 58 20 tx_id(32) ‖ 19 index_be16`, a
  // FIXED 38 bytes with a non-minimal 3-byte index head. Every other spelling
  // of the same out-ref — including the minimal-index CBOR that CML's
  // `TransactionInput` emits, and the one-byte `18 XX` form — is a distinct,
  // rejected encoding, and 65,536 is outside the admissible index domain
  // altogether so it has no canonical spelling at all.
  it.each([
    {
      label: "malformed native spend input",
      spendInputCbor: Buffer.from([0]),
    },
    {
      label: "minimal-index native spend input (CML's 36-byte spelling)",
      spendInputCbor: Buffer.concat([
        Buffer.from([0x82, 0x58, 0x20]),
        Buffer.from(h32(88), "hex"),
        Buffer.from([0x00]),
      ]),
    },
    {
      label: "one-byte-index native spend input",
      spendInputCbor: Buffer.concat([
        Buffer.from([0x82, 0x58, 0x20]),
        Buffer.from(h32(88), "hex"),
        Buffer.from([0x18, 0]),
      ]),
    },
    {
      label: "native spend index above the §5.3 uint16 domain",
      spendInputCbor: Buffer.concat([
        Buffer.from([0x82, 0x58, 0x20]),
        Buffer.from(h32(89), "hex"),
        // 65,536 needs a four-byte payload; the fixed form cannot express it.
        Buffer.from([0x1a, 0x00, 0x01, 0x00, 0x00]),
      ]),
    },
  ])("rejects $label before MPF replay", async ({ spendInputCbor }) => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: false,
      spendInputCbor,
    });

    await expect(
      detectTransitionTraceFaults(fixture.reconstruction, {
        l2TransactionTransitions: [fixture.evidence],
      }),
    ).rejects.toMatchObject({ code: "missingWitnessData" });
  });

  it.each([
    {
      label: "malformed native output",
      outputCbor: Buffer.from([0]),
    },
    {
      label: "non-canonical native output",
      outputCbor: Buffer.concat([
        Buffer.from([0xa2, 0x18, 0]),
        Buffer.from(LEDGER_OUTPUT_CBOR, "hex").subarray(2),
      ]),
    },
    {
      label: "zero asset quantity",
      outputCbor: tag4OutputWithPreservedAssetOrder(0),
    },
    {
      label: "unsupported script language",
      outputCbor: Buffer.concat([
        Buffer.from([0xa3]),
        TAG4_OUTPUT_REQUIRED_FIELDS,
        Buffer.from([3, 0x82, 1, 0x40]),
      ]),
    },
  ])("rejects $label before MPF replay", async ({ outputCbor }) => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: false,
      outputCbor,
      includeProducedPayloadUtxo: false,
    });

    await expect(
      detectTransitionTraceFaults(fixture.reconstruction, {
        l2TransactionTransitions: [fixture.evidence],
      }),
    ).rejects.toMatchObject({ code: "missingWitnessData" });
  });

  it.each([
    {
      label: "missing delete proof",
      mutate: (fixture: L2ReplayFixture) => ({
        ...fixture.evidence,
        spentUtxos: [],
      }),
    },
    {
      label: "extra delete proof",
      mutate: (fixture: L2ReplayFixture) => ({
        ...fixture.evidence,
        spentUtxos: [
          fixture.evidence.spentUtxos[0]!,
          fixture.evidence.spentUtxos[0]!,
        ],
      }),
    },
    {
      label: "missing insert proof",
      mutate: (fixture: L2ReplayFixture) => ({
        ...fixture.evidence,
        producedUtxos: [],
      }),
    },
    {
      label: "extra insert proof",
      mutate: (fixture: L2ReplayFixture) => ({
        ...fixture.evidence,
        producedUtxos: [
          fixture.evidence.producedUtxos[0]!,
          fixture.evidence.producedUtxos[0]!,
        ],
      }),
    },
  ])("rejects $label before reporting a tag-4 fault", async ({ mutate }) => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: false,
    });

    await expect(
      detectTransitionTraceFaults(fixture.reconstruction, {
        l2TransactionTransitions: [mutate(fixture)],
      }),
    ).rejects.toMatchObject({ code: "missingWitnessData" });
  });

  it.each([
    {
      label: "wrong delete key",
      mutate: (fixture: L2ReplayFixture) => ({
        ...fixture.evidence,
        spentUtxos: [
          {
            ...fixture.evidence.spentUtxos[0]!,
            key: spendInputItem(h32(84), 0).toString("hex"),
          },
        ],
      }),
    },
    {
      label: "wrong delete value",
      mutate: (fixture: L2ReplayFixture) => ({
        ...fixture.evidence,
        spentUtxos: [
          {
            ...fixture.evidence.spentUtxos[0]!,
            value: h32(85),
          },
        ],
      }),
    },
    {
      label: "wrong insert key",
      mutate: (fixture: L2ReplayFixture) => ({
        ...fixture.evidence,
        producedUtxos: [
          {
            ...fixture.evidence.producedUtxos[0]!,
            key: spendInputItem(h32(86), 0).toString("hex"),
          },
        ],
      }),
    },
    {
      label: "wrong insert value",
      mutate: (fixture: L2ReplayFixture) => ({
        ...fixture.evidence,
        producedUtxos: [
          {
            ...fixture.evidence.producedUtxos[0]!,
            value: h32(87),
          },
        ],
      }),
    },
  ])("rejects $label before reporting a tag-4 fault", async ({ mutate }) => {
    const fixture = await buildL2ReplayFixture({
      matchingCommittedRoot: false,
    });

    await expect(
      detectTransitionTraceFaults(fixture.reconstruction, {
        l2TransactionTransitions: [mutate(fixture)],
      }),
    ).rejects.toMatchObject({ code: "missingWitnessData" });
  });

  it("detects a wrong final root caused by an invalid forced no-op step", async () => {
    const txOrderId = outRef(5);
    const finalUtxo = rawLedgerEntry(5);
    const finalRoot = await utxoRootWithDescriptors([finalUtxo]);
    const fixture = await buildPayloadFixture({
      utxos: [finalUtxo],
      forcedTransactions: [
        encodedEntry({
          key: txOrderId,
          keySchema: SDK.OutputReference as never,
          value: forcedTx(50, forcedTxInvalidPlutus),
          valueSchema: SDK.ForcedInclusionTxV1Schema,
        }),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: forcedEventKey(txOrderId),
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: finalRoot.root,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(forcedEventKey(txOrderId), {
          step_index: 0n,
          phase: "ForcedTransaction",
        }),
      ],
    });

    const detections = await detectTransitionTraceFaults(
      await reconstruct(fixture),
    );

    expect(detections).toEqual(
      expect.arrayContaining([
        expect.objectContaining({
          buildable: true,
          kind: "invalidOneStepTransition",
          invariant: "invalid_forced_transaction_is_no_op",
        }),
      ]),
    );
  });

  it("detects trace start, link, and final-root faults", async () => {
    const firstDepositId = outRef(6);
    const secondDepositId = outRef(7);
    const firstKey = depositEventKey(firstDepositId);
    const secondKey = depositEventKey(secondDepositId);
    const fixture = await buildPayloadFixture({
      prevUtxosRoot: h32(60),
      deposits: [
        encodedEntry({
          key: firstDepositId,
          keySchema: SDK.OutputReference as never,
          value: depositInfo(61),
          valueSchema: SDK.DepositInfoSchema,
        }),
        encodedEntry({
          key: secondDepositId,
          keySchema: SDK.OutputReference as never,
          value: depositInfo(62),
          valueSchema: SDK.DepositInfoSchema,
        }),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: firstKey,
          phase: "Deposit",
          pre_utxos_root: h32(63),
          post_utxos_root: h32(64),
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        {
          schema_version: 1n,
          step_index: 1n,
          event_key: secondKey,
          phase: "Deposit",
          pre_utxos_root: h32(65),
          post_utxos_root: h32(66),
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(firstKey, {
          step_index: 0n,
          phase: "Deposit",
        }),
        eventToStepEntry(secondKey, {
          step_index: 1n,
          phase: "Deposit",
        }),
      ],
    });

    const detections = await detectTransitionTraceFaults(
      await reconstruct(fixture),
    );

    expectBuildableDetection(detections, {
      kind: "traceBoundary",
      invariant: "trace_start_prev_utxos_root",
    });
    expectBuildableDetection(detections, {
      kind: "traceLink",
      invariant: "adjacent_trace_roots",
    });
    expectBuildableDetection(detections, {
      kind: "traceBoundary",
      invariant: "trace_end_utxos_root",
    });
  });

  it("detects header and committed-root count faults", async () => {
    const reconstruction = await reconstruct(await buildPayloadFixture({}));

    const totalMismatch = await detectTransitionTraceFaults({
      ...reconstruction,
      header: {
        ...reconstruction.header,
        totalEventCount: 1n,
      },
    });
    expectBuildableDetection(totalMismatch, {
      kind: "countFault",
      invariant: "header_total_event_count",
    });

    const stepCountMismatch = await detectTransitionTraceFaults({
      ...reconstruction,
      header: {
        ...reconstruction.header,
        transitionStepCount: 1n,
      },
    });
    expectBuildableDetection(stepCountMismatch, {
      kind: "countFault",
      invariant: "header_transition_step_count",
    });
    expectBuildableDetection(stepCountMismatch, {
      kind: "countFault",
      invariant: "transition_trace_root_count",
    });

    const committedRootMismatch = await detectTransitionTraceFaults({
      ...reconstruction,
      header: {
        ...reconstruction.header,
        depositCount: 1n,
        totalEventCount: 1n,
        transitionStepCount: 1n,
      },
    });
    expectBuildableDetection(committedRootMismatch, {
      kind: "countFault",
      invariant: "deposits_root_count",
    });
    expectBuildableDetection(committedRootMismatch, {
      kind: "countFault",
      invariant: "event_to_step_root_count",
    });
    expectBuildableDetection(committedRootMismatch, {
      kind: "countFault",
      invariant: "transition_trace_root_count",
    });
  });

  it("detects dangling trace, source, and event-to-step mappings", async () => {
    const txOrderId = outRef(8);
    const eventKey = forcedEventKey(txOrderId);
    const baseFixture = await buildPayloadFixture({
      forcedTransactions: [
        encodedEntry({
          key: txOrderId,
          keySchema: SDK.OutputReference as never,
          value: forcedTx(70, forcedTxInvalidPlutus),
          valueSchema: SDK.ForcedInclusionTxV1Schema,
        }),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(eventKey, {
          step_index: 0n,
          phase: "ForcedTransaction",
        }),
      ],
    });
    const base = await reconstruct(baseFixture);
    const empty = await reconstruct(await buildPayloadFixture({}));

    const mappedMissingSource = await detectTransitionTraceFaults({
      ...base,
      forcedTransactions: [],
      sourceEvents: [],
      sourceEventsByFingerprint: new Map(),
      rootData: {
        ...base.rootData,
        forcedTransactions: empty.rootData.forcedTransactions,
      },
    });
    expectBuildableDetection(mappedMissingSource, {
      kind: "sourceMembershipMismatch",
      invariant: "mapped_event_has_source_member",
    });

    const sourceMissingTraceMapping = await detectTransitionTraceFaults({
      ...base,
      eventToStep: [],
      eventToStepByFingerprint: new Map(),
      rootData: {
        ...base.rootData,
        eventToStep: empty.rootData.eventToStep,
      },
    });
    expectBuildableDetection(sourceMissingTraceMapping, {
      kind: "eventToStepMismatch",
      invariant: "event_to_step_matches_trace",
    });
    expectBuildableDetection(sourceMissingTraceMapping, {
      kind: "sourceMembershipMismatch",
      invariant: "source_event_has_event_to_step_member",
    });
  });

  it("detects omitted L1 events, out-of-window source events, and duplicate trace events", async () => {
    const depositId = outRef(6);
    const txOrderId = outRef(7);
    const duplicateKey = forcedEventKey(txOrderId);
    const duplicateFixture = await buildPayloadFixture({
      forcedTransactions: [
        encodedEntry({
          key: txOrderId,
          keySchema: SDK.OutputReference as never,
          value: forcedTx(60, forcedTxInvalidPlutus),
          valueSchema: SDK.ForcedInclusionTxV1Schema,
        }),
      ],
      deposits: [
        encodedEntry({
          key: depositId,
          keySchema: SDK.OutputReference as never,
          value: depositInfo(61),
          valueSchema: SDK.DepositInfoSchema,
        }),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: duplicateKey,
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        {
          schema_version: 1n,
          step_index: 1n,
          event_key: duplicateKey,
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(duplicateKey, {
          step_index: 0n,
          phase: "ForcedTransaction",
        }),
        eventToStepEntry(depositEventKey(depositId), {
          step_index: 1n,
          phase: "Deposit",
        }),
      ],
    });
    const duplicateDetections = await detectTransitionTraceFaults(
      await reconstruct(duplicateFixture),
    );
    expect(duplicateDetections).toEqual(
      expect.arrayContaining([
        expect.objectContaining({
          buildable: true,
          kind: "duplicateTraceEvent",
          invariant: "trace_event_key_unique",
        }),
      ]),
    );

    const omittedFixture = await buildPayloadFixture({});
    const omittedDetections = await detectTransitionTraceFaults(
      await reconstruct(omittedFixture),
      {
        omittedDueL1Events: [
          {
            kind: "deposit",
            depositId: outRef(8),
          },
          {
            kind: "withdrawal",
            withdrawalId: outRef(9),
          },
          {
            kind: "forcedTransaction",
            txOrderId: outRef(10),
            eventRefInputIndex: 2n,
            eventAssetName: "cc",
            validityOverride: forcedTxInvalidPlutus,
          },
        ],
      },
    );
    expect(omittedDetections).toEqual(
      expect.arrayContaining([
        expect.objectContaining({
          buildable: true,
          kind: "omittedDueL1Event",
          invariant: "due_l1_event_is_in_source_root",
        }),
      ]),
    );
    expect(
      omittedDetections.filter(
        (detection) =>
          detection.buildable &&
          detection.kind === "omittedDueL1Event" &&
          detection.invariant === "due_l1_event_is_in_source_root",
      ),
    ).toHaveLength(3);

    const withdrawalId = outRef(11);
    const outOfWindowForcedId = outRef(12);
    const outOfWindowDepositKey = depositEventKey(depositId);
    const outOfWindowWithdrawalKey = withdrawalEventKey(withdrawalId);
    const outOfWindowForcedKey = forcedEventKey(outOfWindowForcedId);
    const outOfWindowFixture = await buildPayloadFixture({
      deposits: [
        encodedEntry({
          key: depositId,
          keySchema: SDK.OutputReference as never,
          value: depositInfo(71),
          valueSchema: SDK.DepositInfoSchema,
        }),
      ],
      withdrawals: [
        encodedEntry({
          key: withdrawalId,
          keySchema: SDK.OutputReference as never,
          value: withdrawalInfo(72),
          valueSchema: SDK.WithdrawalInfoSchema,
        }),
      ],
      forcedTransactions: [
        encodedEntry({
          key: outOfWindowForcedId,
          keySchema: SDK.OutputReference as never,
          value: forcedTx(73, forcedTxInvalidPlutus),
          valueSchema: SDK.ForcedInclusionTxV1Schema,
        }),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: outOfWindowWithdrawalKey,
          phase: "Withdrawal",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        {
          schema_version: 1n,
          step_index: 1n,
          event_key: outOfWindowForcedKey,
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        {
          schema_version: 1n,
          step_index: 2n,
          event_key: outOfWindowDepositKey,
          phase: "Deposit",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(outOfWindowWithdrawalKey, {
          step_index: 0n,
          phase: "Withdrawal",
        }),
        eventToStepEntry(outOfWindowForcedKey, {
          step_index: 1n,
          phase: "ForcedTransaction",
        }),
        eventToStepEntry(outOfWindowDepositKey, {
          step_index: 2n,
          phase: "Deposit",
        }),
      ],
    });
    const outOfWindowDetections = await detectTransitionTraceFaults(
      await reconstruct(outOfWindowFixture),
      {
        outOfWindowSourceEvents: [
          {
            kind: "deposit",
            depositId,
          },
          {
            kind: "withdrawal",
            withdrawalId,
          },
          {
            kind: "forcedTransaction",
            txOrderId: outOfWindowForcedId,
            eventRefInputIndex: 2n,
            eventAssetName: "cc",
            validityOverride: forcedTxInvalidPlutus,
          },
        ],
      },
    );
    expect(
      outOfWindowDetections.filter(
        (detection) =>
          detection.buildable &&
          detection.kind === "outOfWindowSourceEvent" &&
          detection.invariant === "source_event_is_within_block_window",
      ),
    ).toHaveLength(3);
  });

  it("builds L2 source membership-mismatch witnesses against raw transaction roots", async () => {
    const material = nativeMaterial(12);
    const txId = material.txId;
    const source: SDK.L2TransactionSource = {
      tx_id: txId,
      source: material.source,
    };
    const eventKey: SDK.EventKey = { L2TransactionEventKey: { tx_id: txId } };
    const phaseMismatchFixture = await buildPayloadFixture({
      transactions: [
        entry(
          Buffer.from(txId, "hex"),
          Buffer.from(Data.to(source, SDK.L2TransactionSource), "hex"),
        ),
      ],
      transactionPreimages: [
        entry(Buffer.from(txId, "hex"), material.canonicalCbor),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "Deposit",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(eventKey, {
          step_index: 0n,
          phase: "Deposit",
        }),
      ],
    });
    const phaseMismatchDetections = await detectTransitionTraceFaults(
      await reconstruct(phaseMismatchFixture),
    );

    expect(phaseMismatchDetections).toEqual(
      expect.arrayContaining([
        expect.objectContaining({
          buildable: true,
          kind: "sourceMembershipMismatch",
          invariant: "source_phase_matches_trace_phase",
        }),
      ]),
    );

    const emptyReconstruction = await reconstruct(
      await buildPayloadFixture({}),
    );
    await expect(
      buildSourceNonMembershipProof({
        reconstruction: emptyReconstruction,
        eventKey,
      }),
    ).resolves.toMatchObject({
      L2TransactionSourceNonMembership: {
        non_membership: {
          key: txId,
          domain: SDK.ROOT_DOMAINS.transactionsV1,
        },
      },
    });
  });

  it("builds both normal/forced classification fault directions", async () => {
    const forcedId = outRef(13);
    const forcedKey = forcedEventKey(forcedId);
    const forcedFixture = await buildPayloadFixture({
      forcedTransactions: [
        encodedEntry({
          key: forcedId,
          keySchema: SDK.OutputReference as never,
          value: forcedTx(13, "ForcedTxValid"),
          valueSchema: SDK.ForcedInclusionTxV1Schema,
        }),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: forcedKey,
          phase: "L2Transaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(forcedKey, {
          step_index: 0n,
          phase: "L2Transaction",
        }),
      ],
    });
    const material = nativeMaterial(14);
    const normalSource: SDK.L2TransactionSource = {
      tx_id: material.txId,
      source: material.source,
    };
    const normalKey: SDK.EventKey = {
      L2TransactionEventKey: { tx_id: material.txId },
    };
    const normalFixture = await buildPayloadFixture({
      transactions: [
        entry(
          Buffer.from(material.txId, "hex"),
          Buffer.from(Data.to(normalSource, SDK.L2TransactionSource), "hex"),
        ),
      ],
      transactionPreimages: [
        entry(Buffer.from(material.txId, "hex"), material.canonicalCbor),
      ],
      steps: [
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: normalKey,
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
      ],
      eventToStep: [
        eventToStepEntry(normalKey, {
          step_index: 0n,
          phase: "ForcedTransaction",
        }),
      ],
    });

    for (const fixture of [forcedFixture, normalFixture]) {
      const reconstruction = await reconstruct(fixture);
      const detections = await detectTransitionTraceFaults(reconstruction);
      expectBuildableDetection(detections, {
        kind: "sourceMembershipMismatch",
        invariant: "source_phase_matches_trace_phase",
      });
      const fault = await buildSourcePhaseMismatchFault({
        reconstruction,
        stepIndex: 0n,
      });
      expect(() =>
        Data.from(
          Data.to(fault as never, SDKFraudProof.TransitionFault as never),
          SDKFraudProof.TransitionFault as never,
        ),
      ).not.toThrow();
    }
  });

  it("fetches retained DA payloads and proof material over libp2p protocols", async () => {
    const fixture = await buildPayloadFixture({});
    const deploymentFingerprint = "11".repeat(28);
    const headerHashBytes = Buffer.from(fixture.headerHash, "hex");
    const payloadHash = computeDaSha256Hash(fixture.payloadEnvelopeCbor);
    const proofBundleBytes = Buffer.from("retained proof bundle");
    const proofBundleHash = computeDaSha256Hash(proofBundleBytes);
    const transitionStepBytes = Buffer.from("transition step");
    const traceMembershipProofBytes = Buffer.from("trace membership proof");
    const eventKeyBytes = Buffer.from("aabbcc", "hex");
    const eventToStepEntryBytes = Buffer.from("event to step entry");
    const eventProofBytes = Buffer.from("event proof");
    const calls: Array<{
      readonly peerId: string;
      readonly protocol: DaRequestResponseProtocol;
    }> = [];

    const transport: RetainedDaLibp2pTransport = {
      request: async ({ peer, protocol, payload }) => {
        calls.push({ peerId: peer.peerId, protocol });
        // This fixture implements only the proof surfaces exercised here.
        // eslint-disable-next-line @typescript-eslint/switch-exhaustiveness-check
        switch (protocol) {
          case DaRequestResponseProtocol.payloadByHeader: {
            const request = decodeDaPayloadByHeaderRequestCbor(payload);
            expect(request.headerHash.equals(headerHashBytes)).toBe(true);
            return encodeDaPayloadByHeaderResponseCbor({
              status: "found_inline",
              headerHash: request.headerHash,
              payloadHash,
              payloadBytes: fixture.payloadEnvelopeCbor,
              chunkManifest: null,
              reasonCode: null,
            });
          }
          case DaRequestResponseProtocol.metadataByHeader: {
            const request = decodeDaPayloadByHeaderRequestCbor(payload);
            expect(request.headerHash.equals(headerHashBytes)).toBe(true);
            return encodeDaMetadataByHeaderResponseCbor({
              status: "found",
              headerHash: request.headerHash,
              payloadHash,
              payloadSchemaVersion: 1,
              payloadBytes: fixture.payloadEnvelopeCbor.length,
              rootSummaryHash: computeDaSha256Hash(Buffer.from("root summary")),
              proofBundleHash,
              transitionTraceRoot: Buffer.from(
                fixture.header.transitionTraceRoot,
                "hex",
              ),
              eventToStepRoot: Buffer.from(
                fixture.header.eventToStepRoot,
                "hex",
              ),
              retainedUntilSlot: 123,
              localStatus: "verified",
            });
          }
          case DaRequestResponseProtocol.proofBundleByHeader: {
            const request = decodeDaProofBundleByHeaderRequestCbor(payload);
            expect(request.headerHash.equals(headerHashBytes)).toBe(true);
            return encodeDaProofBundleByHeaderResponseCbor({
              status: "found_inline",
              headerHash: request.headerHash,
              proofBundleHash,
              proofBundleBytes,
              chunkManifest: null,
              reasonCode: null,
            });
          }
          case DaRequestResponseProtocol.traceStepByIndex: {
            const request = decodeDaTraceStepByIndexRequestCbor(payload);
            expect(request.headerHash.equals(headerHashBytes)).toBe(true);
            expect(request.stepIndex).toBe(0);
            return encodeDaTraceStepByIndexResponseCbor({
              status: "found",
              headerHash: request.headerHash,
              stepIndex: request.stepIndex,
              transitionStepBytes,
              membershipProofBytes: traceMembershipProofBytes,
            });
          }
          case DaRequestResponseProtocol.eventToStepByEvent: {
            const request = decodeDaEventToStepByEventRequestCbor(payload);
            expect(request.headerHash.equals(headerHashBytes)).toBe(true);
            expect(request.eventKey.equals(eventKeyBytes)).toBe(true);
            return encodeDaEventToStepByEventResponseCbor({
              status: "found",
              headerHash: request.headerHash,
              eventKey: request.eventKey,
              eventToStepEntryBytes,
              membershipOrNonmembershipProofBytes: eventProofBytes,
            });
          }
          default:
            throw new Error(`unexpected protocol ${protocol}`);
        }
      },
    };
    const source = new DaLibp2pRetainedDaSource({
      sourceId: "committee-libp2p",
      deploymentFingerprint,
      peers: [{ peerId: "peer-a" }],
      transport,
    });

    const result = await fetchRetainedDaPayloadByHeaderHash({
      headerHash: fixture.headerHash,
      sources: [source],
      retries: 0,
    });

    expect(result.sourceId).toBe("committee-libp2p");
    expect(result.sourcePeerId).toBe("peer-a");
    expect(result.payloadEnvelopeCbor.equals(fixture.payloadEnvelopeCbor)).toBe(
      true,
    );
    expect(result.metadata).toMatchObject({
      status: "found",
      payloadBytes: fixture.payloadEnvelopeCbor.length,
      localStatus: "verified",
    });

    const proofBundle = await source.fetchProofBundleByHeaderHash(
      fixture.headerHash,
    );
    if (!proofBundle.ok) {
      throw new Error("expected proof bundle response");
    }
    expect(proofBundle.proofBundleHash.equals(proofBundleHash)).toBe(true);
    expect(proofBundle.proofBundleBytes.equals(proofBundleBytes)).toBe(true);

    const traceStep = await source.fetchTraceStepByIndex({
      headerHash: fixture.headerHash,
      stepIndex: 0,
    });
    if (!traceStep.ok) {
      throw new Error("expected trace step response");
    }
    expect(traceStep.transitionStepBytes.equals(transitionStepBytes)).toBe(
      true,
    );
    expect(
      traceStep.membershipProofBytes.equals(traceMembershipProofBytes),
    ).toBe(true);

    const eventToStep = await source.fetchEventToStepByEvent({
      headerHash: fixture.headerHash,
      eventKey: eventKeyBytes,
    });
    if (!eventToStep.ok) {
      throw new Error("expected event-to-step response");
    }
    if (
      eventToStep.eventToStepEntryBytes === null ||
      eventToStep.membershipOrNonmembershipProofBytes === null
    ) {
      throw new Error("expected event-to-step proof bytes");
    }
    expect(
      eventToStep.eventToStepEntryBytes.equals(eventToStepEntryBytes),
    ).toBe(true);
    expect(
      eventToStep.membershipOrNonmembershipProofBytes.equals(eventProofBytes),
    ).toBe(true);

    expect(calls).toEqual([
      {
        peerId: "peer-a",
        protocol: DaRequestResponseProtocol.payloadByHeader,
      },
      {
        peerId: "peer-a",
        protocol: DaRequestResponseProtocol.metadataByHeader,
      },
      {
        peerId: "peer-a",
        protocol: DaRequestResponseProtocol.proofBundleByHeader,
      },
      {
        peerId: "peer-a",
        protocol: DaRequestResponseProtocol.traceStepByIndex,
      },
      {
        peerId: "peer-a",
        protocol: DaRequestResponseProtocol.eventToStepByEvent,
      },
    ]);
  });

  it("fails closed when libp2p sources do not retain the requested payload", async () => {
    const fixture = await buildPayloadFixture({});
    const source = {
      sourceId: "empty-libp2p",
      fetchPayloadByHeaderHash: async () => ({
        ok: false as const,
        sourceId: "empty-libp2p",
        attempts: [
          {
            sourceId: "empty-libp2p",
            sourcePeerId: "peer-a",
            protocol: DaRequestResponseProtocol.payloadByHeader,
            status: "not_found" as const,
            detail: "payload not found",
          },
        ],
      }),
    };

    await expect(
      fetchRetainedDaPayloadByHeaderHash({
        headerHash: fixture.headerHash,
        sources: [source],
        retries: 0,
      }),
    ).rejects.toMatchObject({ code: "fetchFailed" });
  });
});
