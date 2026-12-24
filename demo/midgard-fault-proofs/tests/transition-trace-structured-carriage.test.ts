import { computeHash32 } from "@al-ft/midgard-core/codec/hash";
import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  type InvalidOneStepTransitionWitness,
  makeTransitionFaultProof,
  TransitionTraceCarriedDirectStepDatum,
  TransitionTraceCarriedFinalSpendRedeemer,
  TransitionTraceRouteCarriedSpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Constr, Data, type UTxO } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { transitionProofCbor } from "../src/transition-trace/proof-material.js";
import {
  computeYieldStructuredCommitment,
  isStructuredTransitionThreadDatum,
  planTransitionTraceStructuredCarriage,
  resolveStructuredDataTreeLocally,
  transitionTraceProofNeedsStructuredCarriage,
  transitionTraceStructuredRouteDatum,
} from "../src/transition-trace/structured-carriage.js";
import {
  makeTransitionTraceFinalSpendRedeemer,
  transitionTraceFinalIndex,
} from "../src/transition-trace/submit.make-transition-trace-final-spend-redeemer.js";
import { makeTransitionTraceRouteSpendRedeemer } from "../src/transition-trace/submit.make-transition-trace-route-spend-redeemer.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";
import { syntheticDeepMembershipProof } from "./support/synthetic-deep-proof.js";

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

const mkTraceProof = (
  eventKey: SDK.EventKey,
  phase: SDK.TransitionPhase,
  proof: SDK.Proof = [],
): SDK.IndexedTraceProof => ({
  domain: SDK.ROOT_DOMAINS.transitionTrace,
  root: SDK.EMPTY_MERKLE_TREE_ROOT,
  phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
  count: 1n,
  key: 0n,
  value: {
    schema_version: 1n,
    step_index: 0n,
    event_key: eventKey,
    phase,
    pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
    post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
    pre_fees_collected: 0n,
    post_fees_collected: 0n,
  },
  proof,
});

const mkEventToStep = (
  eventKey: SDK.EventKey,
  phase: SDK.TransitionPhase,
  proof: SDK.Proof = [],
): SDK.EventToStepMembershipProof => ({
  domain: SDK.ROOT_DOMAINS.eventToStep,
  root: SDK.EMPTY_MERKLE_TREE_ROOT,
  phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
  count: 1n,
  key: eventKey,
  value: { step_index: 0n, phase },
  proof,
});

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

describe("transition_trace Wave-1 StructuredCarriage (commitments & deep direct proofs)", () => {
  it("computes pyieldStructuredCommitment byte-for-byte for Deposit (wTag=3), L2 (wTag=4), and Forced (wTag=5)", () => {
    const depEventKey: SDK.EventKey = {
      DepositEventKey: { deposit_id: sampleId },
    };
    const depStep = mkTraceProof(depEventKey, "Deposit");
    const depProof = makeTransitionFaultProof({
      challengedHeaderHash: sampleHeaderHash,
      header: sampleHeader,
      fault: {
        InvalidOneStepTransition: {
          witness: {
            ValidDepositTransition: {
              trace_proof: depStep,
              event_to_step: mkEventToStep(depEventKey, "Deposit"),
              source_membership: {
                domain: SDK.ROOT_DOMAINS.deposits,
                root: SDK.EMPTY_MERKLE_TREE_ROOT,
                phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                count: 1n,
                key: sampleId,
                value: "aabbccdd",
                proof: [],
              },
              projected_utxo: {
                key: "1234",
                value: "56789a",
                insert_proof: [],
              },
            },
          },
        },
      },
    });
    const expectedDep = aikenSerialisedPlutusDataCborPreservingMapOrder(
      Data.to(
        new Constr(0, [
          sampleHeaderHash,
          Data.from(Data.to(sampleHeader, SDK.Header)),
          3n,
          Data.from(Data.to(depStep.value, SDK.TransitionStep)),
          Data.from(Data.to(sampleId, SDK.OutputReference)),
          computeHash32(Buffer.from("aabbccdd", "hex")).toString("hex"),
          "1234",
          computeHash32(Buffer.from("56789a", "hex")).toString("hex"),
        ]),
      ),
    );
    expect(computeYieldStructuredCommitment(depProof)).toBe(
      computeHash32(Buffer.from(expectedDep, "hex")).toString("hex"),
    );

    for (const [wTag, kind] of [
      [4n, "L2TransactionTransition"],
      [5n, "ValidForcedTransactionTransition"],
    ] as const) {
      const txId = h32(0x77);
      const evKey: SDK.EventKey =
        wTag === 4n
          ? { L2TransactionEventKey: { tx_id: txId } }
          : { ForcedTransactionEventKey: { tx_order_id: sampleId } };
      const phase: SDK.TransitionPhase =
        wTag === 4n ? "L2Transaction" : "ForcedTransaction";
      const tp = mkTraceProof(evKey, phase);
      const srcKey =
        wTag === 4n ? txId : Data.to(sampleId, SDK.OutputReference);
      const srcBase = {
        root: SDK.EMPTY_MERKLE_TREE_ROOT,
        phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        count: 1n,
        key: srcKey,
        value: "deadbeef",
        proof: [] as SDK.Proof,
      };
      const witness: InvalidOneStepTransitionWitness =
        kind === "L2TransactionTransition"
          ? {
              L2TransactionTransition: {
                trace_proof: tp,
                event_to_step: mkEventToStep(evKey, phase),
                source_membership: {
                  ...srcBase,
                  domain: SDK.ROOT_DOMAINS.transactionsV1,
                },
              },
            }
          : {
              ValidForcedTransactionTransition: {
                trace_proof: tp,
                event_to_step: mkEventToStep(evKey, phase),
                source_membership: {
                  ...srcBase,
                  domain: SDK.ROOT_DOMAINS.forcedTransactionsV1,
                },
              },
            };
      const proof = makeTransitionFaultProof({
        challengedHeaderHash: sampleHeaderHash,
        header: sampleHeader,
        fault: { InvalidOneStepTransition: { witness } },
      });
      const expected = aikenSerialisedPlutusDataCborPreservingMapOrder(
        Data.to(
          new Constr(0, [
            sampleHeaderHash,
            Data.from(Data.to(sampleHeader, SDK.Header)),
            wTag,
            Data.from(Data.to(tp.value, SDK.TransitionStep)),
            srcKey,
            computeHash32(Buffer.from("deadbeef", "hex")).toString("hex"),
          ]),
        ),
      );
      expect(computeYieldStructuredCommitment(proof)).toBe(
        computeHash32(Buffer.from(expected, "hex")).toString("hex"),
      );
    }
  });

  it("plans & round-trips a 4x 64-depth Branch MPF ValidWithdrawalTransition via route_v1 Arm 1 + compact datum + direct final redeemer", () => {
    const deep = (seed: number) =>
      Data.from(
        syntheticDeepMembershipProof({
          key: Buffer.from(h32(seed), "hex"),
          value: Buffer.from("beef", "hex"),
          branchLevels: 64,
        }).proofCbor,
        SDK.Proof,
      );
    const evKey: SDK.EventKey = {
      WithdrawalEventKey: { withdrawal_id: sampleId },
    };
    const deepWdProof = makeTransitionFaultProof({
      challengedHeaderHash: sampleHeaderHash,
      header: sampleHeader,
      fault: {
        InvalidOneStepTransition: {
          witness: {
            ValidWithdrawalTransition: {
              trace_proof: mkTraceProof(evKey, "Withdrawal", deep(0x11)),
              event_to_step: mkEventToStep(evKey, "Withdrawal", deep(0x12)),
              source_membership: {
                domain: SDK.ROOT_DOMAINS.withdrawals,
                root: SDK.EMPTY_MERKLE_TREE_ROOT,
                phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                count: 1n,
                key: sampleId,
                value: {
                  body: {
                    l2_outref: sampleId,
                    l2_owner: h28(0x22),
                    l2_value: new Map([["", new Map([["", 5_000_000n]])]]),
                    l1_address: sampleAddr,
                    l1_datum: "NoDatum",
                  },
                  signature: [h32(0x33), "44".repeat(64)],
                  validity: "WithdrawalIsValid",
                },
                proof: deep(0x13),
              },
              spent_utxo: {
                key: "00",
                value: "01",
                opening: "",
                delete_proof: deep(0x14),
              },
            },
          },
        },
      },
    });
    expect(transitionTraceFinalIndex(deepWdProof)).toBe(2);
    expect(transitionTraceProofNeedsStructuredCarriage(deepWdProof)).toBe(true);

    const plan = planTransitionTraceStructuredCarriage(deepWdProof);
    expect(plan.publicationDatums.length).toBeGreaterThan(1);
    for (const datum of plan.publicationDatums) {
      expect(datum.length / 2).toBeLessThanOrEqual(14_000);
    }
    const reconstructed = resolveStructuredDataTreeLocally(
      plan.tree,
      plan.publicationDatums,
    );
    expect(
      aikenSerialisedPlutusDataCborPreservingMapOrder(Data.to(reconstructed)),
    ).toBe(
      aikenSerialisedPlutusDataCborPreservingMapOrder(
        transitionProofCbor(deepWdProof),
      ),
    );

    const compactDatum = transitionTraceStructuredRouteDatum(
      deepWdProof,
      sampleProver,
    );
    expect(isStructuredTransitionThreadDatum(compactDatum, 2)).toBe(true);
    expect(
      Data.from(compactDatum, TransitionTraceCarriedDirectStepDatum).data,
    ).toEqual({
      CarriedHeaderHash: { challenged_header_hash: sampleHeaderHash },
    });

    const unit = `${h28(0x66)}${h32(0x77)}`;
    const threadUtxo = {
      ...mkUtxo(0x10, 0),
      assets: { lovelace: 2_000_000n, [unit]: 1n },
    };
    const outUtxo = {
      ...mkUtxo(0x99, 0, compactDatum),
      address: "addr_test1withdrawal",
      assets: { lovelace: 2_000_000n, [unit]: 1n },
    };
    const pubUtxos = plan.publicationDatums.map((d, i) =>
      mkUtxo(0x30 + i, 0, d),
    );
    const routeRedCbor = makeTransitionTraceRouteSpendRedeemer({
      threadUtxo,
      routeAddress: outUtxo.address,
      routeDatum: compactDatum,
      computationThreadUnit: unit,
      proof: deepWdProof,
      proofReferences: pubUtxos,
      structuredCarriage: { plan, utxos: pubUtxos },
      onLayout: () => undefined,
    })(mkCtx({ threadUtxo, outputUtxo: outUtxo, referenceInputs: pubUtxos }));
    const routeRed = Data.from(
      routeRedCbor,
      TransitionTraceRouteCarriedSpendRedeemer,
    );
    expect(
      "Continue" in routeRed && "StructuredCarriage" in routeRed.Continue[0],
    ).toBe(true);
    expect(
      ((Data.from(routeRedCbor) as Constr<Data>).fields[0] as Constr<Data>)
        .index,
    ).toBe(1);

    const hubUtxo = mkUtxo(0x88, 0);
    const fpPolicy = h28(0x91);
    const fpUnit = `${fpPolicy}${h32(0x77)}`;
    const fpDatum = Data.to(new Constr(0, [sampleProver]));
    const fpOut = {
      ...mkUtxo(0x98, 0, fpDatum),
      address: "addr_test1fp",
      assets: { lovelace: 2_000_000n, [fpUnit]: 1n },
    };
    const finalRedCbor = makeTransitionTraceFinalSpendRedeemer({
      threadUtxo,
      hubOracleUtxo: hubUtxo,
      fraudProofAddress: fpOut.address,
      fraudProofPolicyId: fpPolicy,
      fraudProofUnit: fpUnit,
      fraudProofDatum: fpDatum,
      proofReferences: pubUtxos,
      structuredEvidence: (ctx) => plan.evidenceData(ctx, pubUtxos),
      yieldFinal: false,
      onLayout: () => undefined,
    })(
      mkCtx({
        threadUtxo,
        outputUtxo: fpOut,
        referenceInputs: [hubUtxo, ...pubUtxos],
        fraudProofPolicyId: fpPolicy,
      }),
    );
    expect(
      "Continue" in
        Data.from(finalRedCbor, TransitionTraceCarriedFinalSpendRedeemer),
    ).toBe(true);
    const rawFinalArgs = (Data.from(finalRedCbor) as Constr<Data>)
      .fields[0] as Constr<Data>;
    expect(rawFinalArgs.fields).toHaveLength(5);
    expect((rawFinalArgs.fields[4] as Constr<Data>).index).toBe(1);
  });
});
