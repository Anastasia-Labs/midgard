import * as SDK from "@al-ft/midgard-sdk/core";
import {
  type InvalidOneStepTransitionWitness,
  makeTransitionFaultProof,
  type TransitionFaultProof,
  TransitionTraceRouteSpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data, type UTxO } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  transitionTraceProofChunks,
  transitionTraceRouteProofNeedsCarriage,
  transitionTraceWithdrawalProofNeedsChunks,
} from "../src/transition-trace/proof-carriage.js";
import { transitionTraceFinalIndex } from "../src/transition-trace/submit.make-transition-trace-final-spend-redeemer.js";
import { makeTransitionTraceRouteSpendRedeemer } from "../src/transition-trace/submit.make-transition-trace-route-spend-redeemer.js";
import { transitionTraceRouteDatum } from "../src/transition-trace/submit.transition-trace-route-datum.js";
import { transitionTraceYieldData } from "../src/transition-trace/yield-data.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";
import { buildAcceptedTransitionFixture } from "./support/transition-trace-final-fixtures.js";

const proofFor = (
  witness: InvalidOneStepTransitionWitness,
): Pick<TransitionFaultProof, "fault"> => ({
  fault: { InvalidOneStepTransition: { witness } },
});

const placeholder = {} as never;

describe("transition-trace final routing", () => {
  it.each([
    {
      name: "ValidWithdrawalTransition",
      witness: { ValidWithdrawalTransition: placeholder },
      expected: 2,
    },
    {
      name: "InvalidWithdrawalNoOpTransition",
      witness: { InvalidWithdrawalNoOpTransition: placeholder },
      expected: 2,
    },
    {
      name: "InvalidForcedTransactionNoOpTransition",
      witness: { InvalidForcedTransactionNoOpTransition: placeholder },
      expected: 3,
    },
    {
      name: "L2TransactionTransition",
      witness: { L2TransactionTransition: placeholder },
      expected: 4,
    },
    {
      name: "ValidDepositTransition",
      witness: { ValidDepositTransition: placeholder },
      expected: 5,
    },
  ] satisfies readonly {
    readonly name: string;
    readonly witness: InvalidOneStepTransitionWitness;
    readonly expected: number;
  }[])("routes $name to final validator $expected", ({ witness, expected }) => {
    expect(transitionTraceFinalIndex(proofFor(witness))).toBe(expected);
  });

  it.each([
    {
      name: "StepFeeFault.NonFeeStepFeeDelta",
      fault: {
        StepFeeFault: { witness: { NonFeeStepFeeDelta: placeholder } },
      } as unknown as TransitionFaultProof["fault"],
      expected: 3,
    },
    {
      name: "StepFeeFault.AcceptedL2TxFeeFault",
      fault: {
        StepFeeFault: { witness: { AcceptedL2TxFeeFault: placeholder } },
      } as unknown as TransitionFaultProof["fault"],
      expected: 3,
    },
    {
      name: "StepFeeFault.AcceptedForcedTxFeeFault",
      fault: {
        StepFeeFault: { witness: { AcceptedForcedTxFeeFault: placeholder } },
      } as unknown as TransitionFaultProof["fault"],
      expected: 3,
    },
  ])("routes $name to final validator $expected", ({ fault, expected }) => {
    expect(transitionTraceFinalIndex({ fault })).toBe(expected);
  });

  it("refreshes yields when either field preimage changes beside the same proof", async () => {
    const { proof } = await buildAcceptedTransitionFixture({
      operatorVkey: "89".repeat(28),
      now: 0,
      spentCount: 1,
    });
    const replay = proof.l2Replay!;
    const project = (l2Replay: typeof replay) =>
      transitionTraceYieldData({
        proof: { ...proof, l2Replay },
        network: "Custom",
        depositPolicyId: "34".repeat(28),
      })[0]!;
    const initial = project(replay);
    expect(initial.spendInputCbors).toHaveLength(1);
    expect(initial.outputDescriptors).toHaveLength(1);
    expect(project({ ...replay, spendInputCbors: [] }).spendInputCbors).toEqual(
      [],
    );
    expect(project(replay).spendInputCbors).toEqual(replay.spendInputCbors);
    expect(project({ ...replay, outputCbors: [] }).outputDescriptors).toEqual(
      [],
    );
  });

  it("fails closed for an unknown one-step constructor", () => {
    expect(() =>
      transitionTraceFinalIndex({
        fault: {
          InvalidOneStepTransition: {
            witness: { FutureTransition: {} },
          },
        } as never,
      }),
    ).toThrow(/Unsupported transition-trace proof variant/);
  });

  it("routes oversized ValidWithdrawalTransition and InvalidWithdrawalNoOpTransition proofs via Arm 1 proof carriage", () => {
    const id = { transactionId: "11".repeat(32), outputIndex: 0n };
    const address: SDK.AddressData = {
      paymentCredential: { PublicKeyCredential: ["22".repeat(28)] },
      stakeCredential: null,
    };
    const makeWithdrawalProof = (
      kind: "ValidWithdrawalTransition" | "InvalidWithdrawalNoOpTransition",
      datumBytesHex: string,
    ): TransitionFaultProof => {
      const eventKey: SDK.EventKey = {
        WithdrawalEventKey: { withdrawal_id: id },
      };
      const traceProof: SDK.IndexedTraceProof = {
        domain: SDK.ROOT_DOMAINS.transitionTrace,
        root: SDK.EMPTY_MERKLE_TREE_ROOT,
        phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        count: 1n,
        key: 0n,
        value: {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "Withdrawal",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        proof: [],
      };
      const eventToStep: SDK.EventToStepMembershipProof = {
        domain: SDK.ROOT_DOMAINS.eventToStep,
        root: SDK.EMPTY_MERKLE_TREE_ROOT,
        phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        count: 1n,
        key: eventKey,
        value: { step_index: 0n, phase: "Withdrawal" },
        proof: [],
      };
      const sourceMembership: SDK.WithdrawalSourceMembershipProof = {
        domain: SDK.ROOT_DOMAINS.withdrawals,
        root: SDK.EMPTY_MERKLE_TREE_ROOT,
        phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        count: 1n,
        key: id,
        value: {
          body: {
            l2_outref: id,
            l2_owner: "22".repeat(28),
            l2_value: new Map([["", new Map([["", 5_000_000n]])]]),
            l1_address: address,
            l1_datum: { InlineDatum: { data: datumBytesHex } },
          },
          signature: ["33".repeat(32), "44".repeat(64)],
          validity:
            kind === "ValidWithdrawalTransition"
              ? "WithdrawalIsValid"
              : "IncorrectWithdrawalSignature",
        },
        proof: [],
      };
      const witness: InvalidOneStepTransitionWitness =
        kind === "ValidWithdrawalTransition"
          ? {
              ValidWithdrawalTransition: {
                trace_proof: traceProof,
                event_to_step: eventToStep,
                source_membership: sourceMembership,
                spent_utxo: {
                  key: "",
                  value: "",
                  opening: "",
                  delete_proof: [],
                },
              },
            }
          : {
              InvalidWithdrawalNoOpTransition: {
                trace_proof: traceProof,
                event_to_step: eventToStep,
                source_membership: sourceMembership,
              },
            };
      return makeTransitionFaultProof({
        challengedHeaderHash: "aa".repeat(28),
        header: makeHeader("bb".repeat(28), 1_000),
        fault: { InvalidOneStepTransition: { witness } },
      });
    };

    for (const kind of [
      "ValidWithdrawalTransition",
      "InvalidWithdrawalNoOpTransition",
    ] as const) {
      const small = makeWithdrawalProof(kind, "ab".repeat(32));
      expect(transitionTraceFinalIndex(small)).toBe(2);
      expect(transitionTraceWithdrawalProofNeedsChunks(small)).toBe(false);
      expect(transitionTraceRouteProofNeedsCarriage(small)).toBe(false);

      const oversized = makeWithdrawalProof(kind, "cd".repeat(5_000));
      expect(transitionTraceFinalIndex(oversized)).toBe(2);
      const { chunks } = transitionTraceProofChunks(oversized);
      expect(chunks.length).toBeGreaterThan(1);
      expect(transitionTraceWithdrawalProofNeedsChunks(oversized)).toBe(true);
      expect(transitionTraceRouteProofNeedsCarriage(oversized)).toBe(true);

      const prover = "55".repeat(28);
      const routeAddress = "addr_test1withdrawal_v1";
      const unit = `${"66".repeat(28)}${"77".repeat(32)}`;
      const routeDatum = transitionTraceRouteDatum(oversized, prover);
      const threadUtxo: UTxO = {
        txHash: "10".repeat(32),
        outputIndex: 0,
        assets: { lovelace: 2_000_000n, [unit]: 1n },
        address: "addr_test1route_v1",
      };
      const chunkUtxos: UTxO[] = chunks.map((chunk, index) => ({
        txHash: `${(0x20 + index).toString(16).padStart(2, "0")}`.repeat(32),
        outputIndex: 0,
        assets: { lovelace: 2_000_000n },
        address: "addr_test1materials",
        datum: Data.to(chunk),
      }));
      let resolvedLayout:
        | { inputIndex: bigint; outputIndex: bigint }
        | undefined;
      const redeemerBuilder = makeTransitionTraceRouteSpendRedeemer({
        threadUtxo,
        routeAddress,
        routeDatum,
        computationThreadUnit: unit,
        proof: oversized,
        proofReferences: chunkUtxos,
        onLayout: (layout) => {
          resolvedLayout = layout;
        },
      });
      const redeemerCbor = redeemerBuilder({
        ownPurpose: {
          tag: "spend",
          input: threadUtxo,
        },
        inputIndex: (input: UTxO) =>
          input.txHash === threadUtxo.txHash &&
          input.outputIndex === threadUtxo.outputIndex
            ? 0n
            : undefined,
        inputs: [threadUtxo],
        outputs: [
          {
            txHash: "99".repeat(32),
            outputIndex: 0,
            address: routeAddress,
            assets: { lovelace: 2_000_000n, [unit]: 1n },
            datum: routeDatum,
          },
        ],
        referenceInputs: chunkUtxos,
      } as never);
      expect(resolvedLayout).toEqual({ inputIndex: 0n, outputIndex: 0n });
      const decoded = Data.from(
        redeemerCbor,
        TransitionTraceRouteSpendRedeemer,
      );
      expect("Continue" in decoded).toBe(true);
      if ("Continue" in decoded) {
        expect(decoded.Continue[0].proof).toBeNull();
        expect(decoded.Continue[0].proof_ref_indices).toEqual(
          chunkUtxos.map((_, index) => BigInt(index)),
        );
      }
    }
  });
});
