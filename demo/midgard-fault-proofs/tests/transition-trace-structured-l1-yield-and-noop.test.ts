import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  makeTransitionFaultProof,
  TransitionTraceCarriedL1EventFinalSpendRedeemer,
  TransitionTraceCarriedL1EventStepDatum,
  TransitionTraceCarriedYieldFinalSpendRedeemer,
  TransitionTraceStructuredProofCommitmentDatum,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Constr, Data, type UTxO } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { detectTransitionTraceFaults } from "../src/transition-trace/detect.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import {
  authenticateTransitionThreadDatum,
  buildTransitionCheckpointRedeemerCbor,
  computeYieldStructuredCommitment,
  encodeTransitionCheckpointDatum,
  isStructuredTransitionThreadDatum,
  l1EventWitnessTag,
  planTransitionTraceStructuredCarriage,
  transitionTraceStructuredRouteDatum,
} from "../src/transition-trace/structured-carriage.js";
import {
  makeTransitionTraceFinalSpendRedeemer,
  transitionTraceFinalIndex,
} from "../src/transition-trace/submit.make-transition-trace-final-spend-redeemer.js";
import { reconstruct } from "./submit-init-emulator-transition-trace-subvariants.setup-challenge.js";
import {
  makeHeader,
  transitionTraceDaEntry,
} from "./support/emulator/header-fixtures.js";

const h28 = (b: number) => b.toString(16).padStart(2, "0").repeat(28);
const h32 = (b: number) => b.toString(16).padStart(2, "0").repeat(32);

const mkUtxo = (txByte: number, outputIndex: number, datum?: string): UTxO => ({
  txHash: h32(txByte),
  outputIndex,
  assets: { lovelace: 2_000_000n },
  address: "addr_test1materials",
  ...(datum === undefined ? {} : { datum }),
});

const sampleHeader = makeHeader(h28(0xbb), 1_000);
const sampleHeaderHash = h28(0xaa);
const sampleProver = h28(0x55);
const sampleId = { transactionId: h32(0x11), outputIndex: 0n };
const sampleAddr: SDK.AddressData = {
  paymentCredential: { PublicKeyCredential: [h28(0x22)] },
  stakeCredential: null,
};

const mkCtx = ({
  threadUtxo,
  outputUtxo,
  referenceInputs,
  fraudProofPolicyId,
}: {
  readonly threadUtxo: UTxO;
  readonly outputUtxo: UTxO;
  readonly referenceInputs: readonly UTxO[];
  readonly fraudProofPolicyId?: string;
}) =>
  ({
    ownPurpose: { tag: "spend", input: threadUtxo },
    inputs: [threadUtxo],
    outputs: [outputUtxo],
    referenceInputs,
    inputIndex: (u: UTxO) =>
      u.txHash === threadUtxo.txHash && u.outputIndex === threadUtxo.outputIndex
        ? 0n
        : undefined,
    referenceInputIndex: (u: UTxO) => {
      const idx = referenceInputs.findIndex(
        (r) => r.txHash === u.txHash && r.outputIndex === u.outputIndex,
      );
      return idx < 0 ? undefined : BigInt(idx);
    },
    redeemers:
      fraudProofPolicyId === undefined
        ? []
        : [{ tag: "mint", index: 1n, policyId: fraudProofPolicyId }],
  }) as never;

describe("transition_trace Wave-1 StructuredCarriage (L1-event, yield & NoOp fee mismatch)", () => {
  it("encodes compact L1-event (Constr 1 [B hash28, I wTag]) and yield (proof_commitment = Constr 1 [B structCommit32]) datums and redeemers", () => {
    const l1Proof = makeTransitionFaultProof({
      challengedHeaderHash: sampleHeaderHash,
      header: sampleHeader,
      fault: {
        OmittedDueL1Event: {
          witness: {
            OmittedDueDeposit: {
              source_non_membership: {
                domain: SDK.ROOT_DOMAINS.deposits,
                root: SDK.EMPTY_MERKLE_TREE_ROOT,
                phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                count: 1n,
                key: sampleId,
                proof: [],
              },
            },
          },
        },
      },
    });
    expect(transitionTraceFinalIndex(l1Proof)).toBe(6);
    expect(l1EventWitnessTag(l1Proof)).toBe(0n);
    const l1Datum = transitionTraceStructuredRouteDatum(l1Proof, sampleProver);
    expect(isStructuredTransitionThreadDatum(l1Datum, 6)).toBe(true);
    expect(
      Data.from(l1Datum, TransitionTraceCarriedL1EventStepDatum).data,
    ).toEqual({
      CarriedL1Event: {
        challenged_header_hash: sampleHeaderHash,
        witness_tag: 0n,
      },
    });

    const plan = planTransitionTraceStructuredCarriage(l1Proof);
    const pubUtxos = plan.publicationDatums.map((d, i) =>
      mkUtxo(0x40 + i, 0, d),
    );
    const [hubUtxo, orderUtxo, yieldUtxo] = [
      mkUtxo(0x80, 0),
      mkUtxo(0x81, 0),
      mkUtxo(0x82, 0),
    ];
    const fpPolicy = h28(0x92);
    const fpUnit = `${fpPolicy}${h32(0x78)}`;
    const fpDatum = Data.to(new Constr(0, [sampleProver]));
    const threadUtxo = mkUtxo(0x10, 0, l1Datum);
    const fpOut = {
      ...mkUtxo(0x98, 0, fpDatum),
      address: "addr_test1fp",
      assets: { lovelace: 2_000_000n, [fpUnit]: 1n },
    };
    const l1RedCbor = makeTransitionTraceFinalSpendRedeemer({
      threadUtxo,
      hubOracleUtxo: hubUtxo,
      fraudProofAddress: fpOut.address,
      fraudProofPolicyId: fpPolicy,
      fraudProofUnit: fpUnit,
      fraudProofDatum: fpDatum,
      yieldReferences: [yieldUtxo],
      proofReferences: pubUtxos,
      structuredEvidence: (ctx) => plan.evidenceData(ctx, pubUtxos),
      l1Event: true,
      eventReference: { order: orderUtxo },
      completedFraudWitness: () => ({
        PreviouslyRecorded: { reference_input_index: 0n },
      }),
      onLayout: () => undefined,
    })(
      mkCtx({
        threadUtxo,
        outputUtxo: fpOut,
        referenceInputs: [hubUtxo, orderUtxo, yieldUtxo, ...pubUtxos],
        fraudProofPolicyId: fpPolicy,
      }),
    );
    expect(
      "Continue" in
        Data.from(l1RedCbor, TransitionTraceCarriedL1EventFinalSpendRedeemer),
    ).toBe(true);
    const rawL1Args = (Data.from(l1RedCbor) as Constr<Data>)
      .fields[0] as Constr<Data>;
    expect(rawL1Args.fields).toHaveLength(8);
    expect((rawL1Args.fields[7] as Constr<Data>).index).toBe(1);

    const txId = h32(0x77);
    const evKey: SDK.EventKey = { L2TransactionEventKey: { tx_id: txId } };
    const l2Proof = makeTransitionFaultProof({
      challengedHeaderHash: sampleHeaderHash,
      header: sampleHeader,
      fault: {
        InvalidOneStepTransition: {
          witness: {
            L2TransactionTransition: {
              trace_proof: {
                domain: SDK.ROOT_DOMAINS.transitionTrace,
                root: SDK.EMPTY_MERKLE_TREE_ROOT,
                phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                count: 1n,
                key: 0n,
                value: {
                  schema_version: 1n,
                  step_index: 0n,
                  event_key: evKey,
                  phase: "L2Transaction",
                  pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                  post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                  pre_fees_collected: 0n,
                  post_fees_collected: 0n,
                },
                proof: [],
              },
              event_to_step: {
                domain: SDK.ROOT_DOMAINS.eventToStep,
                root: SDK.EMPTY_MERKLE_TREE_ROOT,
                phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                count: 1n,
                key: evKey,
                value: { step_index: 0n, phase: "L2Transaction" },
                proof: [],
              },
              source_membership: {
                domain: SDK.ROOT_DOMAINS.transactionsV1,
                root: SDK.EMPTY_MERKLE_TREE_ROOT,
                phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                count: 1n,
                key: txId,
                value: "deadbeef",
                proof: [],
              },
            },
          },
        },
      },
    });
    const yieldDatum = transitionTraceStructuredRouteDatum(
      l2Proof,
      sampleProver,
    );
    expect(isStructuredTransitionThreadDatum(yieldDatum, 4)).toBe(true);
    expect(
      Data.from(yieldDatum, TransitionTraceStructuredProofCommitmentDatum).data
        ?.proof_commitment,
    ).toEqual({
      StructuredCommitment: { hash: computeYieldStructuredCommitment(l2Proof) },
    });
    const auth = authenticateTransitionThreadDatum({
      datumCbor: yieldDatum,
      finalIndex: 4,
      proofInput: l2Proof,
      prover: sampleProver,
      legacyRouteDatum: yieldDatum,
    });
    expect(auth.structured).toBe(true);
    expect(
      isStructuredTransitionThreadDatum(
        encodeTransitionCheckpointDatum(
          sampleProver,
          auth.checkpoint!.data,
          true,
        ),
        4,
      ),
    ).toBe(true);

    const l2Plan = planTransitionTraceStructuredCarriage(l2Proof);
    const l2Utxos = l2Plan.publicationDatums.map((d, i) =>
      mkUtxo(0x50 + i, 0, d),
    );
    const cpRedCbor = buildTransitionCheckpointRedeemerCbor({
      ctx: mkCtx({ threadUtxo, outputUtxo: fpOut, referenceInputs: l2Utxos }),
      proofReferences: l2Utxos,
      structuredEvidence: (ctx) => l2Plan.evidenceData(ctx, l2Utxos),
      commonArgs: {
        input_index: 0n,
        output_index: 0n,
        hub_ref_input_index: 0n,
        fraud_proof_mint_redeemer_index: 0n,
        yield_ref_input_indices: [],
        output_ref_indices: [],
        deposit_event_ref_index: 0n,
        deposit_external_ref_index: null,
        deposit_opening: null,
        completed_fraud_witness: null,
      },
    });
    expect(
      "Continue" in
        Data.from(cpRedCbor, TransitionTraceCarriedYieldFinalSpendRedeemer),
    ).toBe(true);
    const rawYieldArgs = (Data.from(cpRedCbor) as Constr<Data>)
      .fields[0] as Constr<Data>;
    expect(rawYieldArgs.fields).toHaveLength(11);
    expect((rawYieldArgs.fields[5] as Constr<Data>).index).toBe(1);
  });

  it("detects InvalidWithdrawalNoOpTransition when pre_utxos_root == post_utxos_root but pre_fees_collected != post_fees_collected", async () => {
    const buildWithdrawalRecon = async (postFees: bigint) => {
      const eventKey: SDK.EventKey = {
        WithdrawalEventKey: { withdrawal_id: sampleId },
      };
      const withdrawalInfo: SDK.WithdrawalInfo = {
        body: {
          l2_outref: sampleId,
          l2_owner: h28(0x22),
          l2_value: new Map([["", new Map([["", 5_000_000n]])]]),
          l1_address: sampleAddr,
          l1_datum: "NoDatum",
        },
        signature: [h32(0x33), "44".repeat(64)],
        validity: "IncorrectWithdrawalSignature",
      };
      const withdrawals: SDKDa.DaPayloadEntry[] = [
        [
          Data.to(sampleId, SDK.OutputReference),
          aikenSerialisedPlutusDataCborPreservingMapOrder(
            Data.to(withdrawalInfo, SDK.WithdrawalInfo),
          ),
        ],
      ];
      const transitionTrace = [
        transitionTraceDaEntry({
          key: 0n,
          keySchema: Data.Integer() as never,
          value: {
            schema_version: 1n,
            step_index: 0n,
            event_key: eventKey,
            phase: "Withdrawal",
            pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
            post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
            pre_fees_collected: 0n,
            post_fees_collected: postFees,
          } satisfies SDK.TransitionStep,
          valueSchema: SDK.TransitionStepSchema,
        }),
      ];
      const eventToStep = [
        transitionTraceDaEntry({
          key: eventKey,
          keySchema: SDK.EventKeySchema,
          value: { step_index: 0n, phase: "Withdrawal" },
          valueSchema: SDK.EventToStepValueSchema,
        }),
      ];
      const counted = (
        domain: SDK.RootDomain,
        entries: readonly SDKDa.DaPayloadEntry[],
      ) =>
        buildCountedRoot(
          domain,
          entries.map(([k, v]) => ({
            key: Buffer.from(k, "hex"),
            value: Buffer.from(v, "hex"),
          })),
        );
      const header: SDK.Header = {
        ...sampleHeader,
        withdrawalsRoot: (
          await counted(SDK.ROOT_DOMAINS.withdrawals, withdrawals)
        ).root,
        transitionTraceRoot: (
          await counted(SDK.ROOT_DOMAINS.transitionTrace, transitionTrace)
        ).root,
        eventToStepRoot: (
          await counted(SDK.ROOT_DOMAINS.eventToStep, eventToStep)
        ).root,
        withdrawalCount: 1n,
        totalEventCount: 1n,
        transitionStepCount: 1n,
        totalFees: postFees,
      };
      return await reconstruct({
        header,
        withdrawals,
        transitionTrace,
        eventToStep,
      });
    };

    const badDetections = (
      await detectTransitionTraceFaults(await buildWithdrawalRecon(500_000n))
    ).filter((d) => d.invariant === "invalid_withdrawal_is_no_op");
    expect(badDetections).toHaveLength(1);
    const bad = badDetections[0]!;
    expect(bad.diagnostic).toContain("fees_collected");
    expect(bad.buildable).toBe(true);
    if (!bad.buildable) throw new Error("expected buildable detection");
    expect(transitionTraceFinalIndex(bad.proof)).toBe(2);

    const honestDetections = (
      await detectTransitionTraceFaults(await buildWithdrawalRecon(0n))
    ).filter((d) => d.invariant === "invalid_withdrawal_is_no_op");
    expect(honestDetections).toHaveLength(0);
  });
});
