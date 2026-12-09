import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import {
  type AbiFixtureValue,
  address,
  daPayloadBodyFixture,
  eventKeys,
  eventToStepValueFixture,
  forcedInclusionTxFixture,
  h28,
  h32,
  h64,
  headerFixture,
  l2TransactionSourceFixture,
  outputReference,
  proof,
  rootCountProof,
  secondTransitionStepFixture,
  transitionStepFixture,
  value,
} from "./sdk-abi-fixtures.header-fixture.js";
import { sourceKeyOpeningFixtures } from "./sdk-abi-fixtures.validation-run-fixtures.js";

export const buildTransitionTraceAbiFixtures = (): Record<
  string,
  AbiFixtureValue
> => {
  const withdrawalInfo: SDK.WithdrawalInfo = {
    body: {
      l2_outref: { transactionId: h32, outputIndex: 1n },
      l2_owner: h28,
      l2_value: value,
      l1_address: address,
      l1_datum: "NoDatum",
    },
    signature: [h32, h64],
    validity: "IncorrectWithdrawalSignature",
  };
  const validWithdrawalInfo: SDK.WithdrawalInfo = {
    ...withdrawalInfo,
    validity: "WithdrawalIsValid",
  };
  const depositInfo: SDK.DepositInfo = {
    l2_address: address,
    l2_network_id: 0n,
    l2_datum: null,
  };
  const ledgerDeleteWitness: SDKFraudProof.LedgerDeleteWitness = {
    key: "aa",
    value: "bb",
    opening: "",
    delete_proof: proof,
  };
  const ledgerInsertWitness: SDKFraudProof.LedgerInsertWitness = {
    key: "cc",
    value: "dd",
    insert_proof: proof,
  };
  const traceProof: SDK.IndexedTraceProof = {
    domain: SDK.ROOT_DOMAINS.transitionTrace,
    root: headerFixture.transitionTraceRoot,
    phas_root: "66".repeat(32),
    count: 2n,
    key: 0n,
    value: transitionStepFixture,
    proof,
  };
  const secondTraceProof: SDK.IndexedTraceProof = {
    ...traceProof,
    key: 1n,
    value: secondTransitionStepFixture,
  };
  const eventToStepMembership: SDK.EventToStepMembershipProof = {
    domain: SDK.ROOT_DOMAINS.eventToStep,
    root: headerFixture.eventToStepRoot,
    phas_root: "67".repeat(32),
    count: 1n,
    key: eventKeys[0]!,
    value: eventToStepValueFixture,
    proof,
  };
  const eventToStepNonMembership: SDK.EventToStepNonMembershipProof = {
    domain: SDK.ROOT_DOMAINS.eventToStep,
    root: headerFixture.eventToStepRoot,
    phas_root: "67".repeat(32),
    count: 1n,
    key: eventKeys[3]!,
    proof,
  };
  const mkNonMembership = (
    domain: SDK.RootDomain,
    root: string,
    phasRootByte: string,
  ) => ({
    domain,
    root,
    phas_root: phasRootByte.repeat(32),
    count: 1n,
    key: outputReference,
    proof,
  });
  const withdrawalSourceNonMembership: SDKFraudProof.WithdrawalSourceNonMembershipProof =
    mkNonMembership(
      SDK.ROOT_DOMAINS.withdrawals,
      headerFixture.withdrawalsRoot,
      "68",
    );
  const forcedSourceNonMembership: SDKFraudProof.ForcedTransactionSourceNonMembershipProof =
    mkNonMembership(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      headerFixture.forcedTransactionsRoot,
      "69",
    );
  const depositSourceNonMembership: SDKFraudProof.DepositSourceNonMembershipProof =
    mkNonMembership(
      SDK.ROOT_DOMAINS.deposits,
      headerFixture.depositsRoot,
      "70",
    );
  const withdrawalSourceMembership: SDK.WithdrawalSourceMembershipProof = {
    ...withdrawalSourceNonMembership,
    value: withdrawalInfo,
  };
  const validWithdrawalSourceMembership: SDK.WithdrawalSourceMembershipProof = {
    ...withdrawalSourceNonMembership,
    value: validWithdrawalInfo,
  };
  const forcedSourceMembership: SDK.ForcedTransactionSourceMembershipProof = {
    ...forcedSourceNonMembership,
    value: forcedInclusionTxFixture,
  };
  const forcedRawSourceMembership: SDK.RawRootMembershipProof = {
    ...forcedSourceMembership,
    key: Data.to(outputReference, SDK.OutputReference),
    value: Data.to(
      { ...forcedInclusionTxFixture, verdict: "ForcedTxValid" },
      SDK.ForcedInclusionTxV1,
    ),
  };
  const l2SourceMembership: SDKFraudProof.L2TransactionSourceMembershipProof = {
    domain: SDK.ROOT_DOMAINS.transactionsV1,
    root: headerFixture.transactionsRoot,
    phas_root: "71".repeat(32),
    count: 1n,
    key: h32,
    value: Data.to(l2TransactionSourceFixture, SDK.L2TransactionSource),
    proof,
  };
  const depositSourceMembership: SDK.DepositSourceLeafMembershipProof = {
    ...depositSourceNonMembership,
    value: Data.to(depositInfo, SDK.DepositInfo),
  };
  const sourceMemberships = sourceKeyOpeningFixtures(
    withdrawalSourceMembership,
    depositSourceMembership,
  );
  const sourceNonMemberships = {
    withdrawal: {
      WithdrawalSourceNonMembership: {
        non_membership: withdrawalSourceNonMembership,
      },
    },
  } satisfies Record<string, SDKFraudProof.TransitionSourceNonMembershipProof>;
  const transitionFaults: Record<string, SDKFraudProof.TransitionFault> = {
    "transition-fault.trace-boundary": SDKFraudProof.traceBoundaryFault({
      side: "TraceStart",
      traceProof,
    }),
    "transition-fault.trace-link": SDKFraudProof.traceLinkFault({
      lower: traceProof,
      upper: secondTraceProof,
    }),
    "transition-fault.event-to-step-mismatch-membership":
      SDKFraudProof.eventToStepMismatchFault({
        traceProof,
        eventToStep: {
          EventToStepMembership: { membership: eventToStepMembership },
        },
      }),
    "transition-fault.event-to-step-mismatch-non-membership":
      SDKFraudProof.eventToStepMismatchFault({
        traceProof,
        eventToStep: {
          EventToStepNonMembership: {
            non_membership: eventToStepNonMembership,
          },
        },
      }),
    "transition-fault.source-mapped-event-missing-from-source":
      SDKFraudProof.sourceMembershipMismatchFault({
        MappedEventMissingFromSource: {
          trace_proof: traceProof,
          event_to_step: eventToStepMembership,
          source_non_membership: sourceNonMemberships.withdrawal,
        },
      }),
    "transition-fault.source-event-missing-trace":
      SDKFraudProof.sourceMembershipMismatchFault({
        SourceEventMissingTrace: {
          source_membership: sourceMemberships.withdrawal,
          event_to_step_non_membership: eventToStepNonMembership,
        },
      }),
    "transition-fault.source-phase-mismatch":
      SDKFraudProof.sourceMembershipMismatchFault({
        SourcePhaseMismatch: {
          trace_proof: traceProof,
          source_membership: sourceMemberships.deposit,
        },
      }),
    "transition-fault.valid-withdrawal-transition":
      SDKFraudProof.invalidOneStepTransitionFault({
        ValidWithdrawalTransition: {
          trace_proof: traceProof,
          event_to_step: eventToStepMembership,
          source_membership: validWithdrawalSourceMembership,
          spent_utxo: ledgerDeleteWitness,
        },
      }),
    "transition-fault.invalid-withdrawal-no-op":
      SDKFraudProof.invalidOneStepTransitionFault({
        InvalidWithdrawalNoOpTransition: {
          trace_proof: traceProof,
          event_to_step: eventToStepMembership,
          source_membership: withdrawalSourceMembership,
        },
      }),
    "transition-fault.invalid-forced-no-op":
      SDKFraudProof.invalidOneStepTransitionFault({
        InvalidForcedTransactionNoOpTransition: {
          trace_proof: traceProof,
          event_to_step: eventToStepMembership,
          source_membership: forcedSourceMembership,
        },
      }),
    "transition-fault.valid-deposit-transition":
      SDKFraudProof.invalidOneStepTransitionFault({
        ValidDepositTransition: {
          trace_proof: traceProof,
          event_to_step: eventToStepMembership,
          source_membership: depositSourceMembership,
          projected_utxo: ledgerInsertWitness,
        },
      }),
    "transition-fault.l2-transaction-transition":
      SDKFraudProof.invalidOneStepTransitionFault({
        L2TransactionTransition: {
          trace_proof: traceProof,
          event_to_step: eventToStepMembership,
          source_membership: l2SourceMembership,
        },
      }),
    "transition-fault.valid-forced-transaction-transition":
      SDKFraudProof.invalidOneStepTransitionFault({
        ValidForcedTransactionTransition: {
          trace_proof: traceProof,
          event_to_step: eventToStepMembership,
          source_membership: forcedRawSourceMembership,
        },
      }),
    "transition-fault.omitted-deposit": SDKFraudProof.omittedDueL1EventFault({
      OmittedDueDeposit: {
        source_non_membership: depositSourceNonMembership,
      },
    }),
    "transition-fault.omitted-withdrawal": SDKFraudProof.omittedDueL1EventFault(
      {
        OmittedDueWithdrawal: {
          source_non_membership: withdrawalSourceNonMembership,
        },
      },
    ),
    "transition-fault.omitted-forced": SDKFraudProof.omittedDueL1EventFault({
      OmittedDueForcedTransaction: {
        event_ref_input_index: 2n,
        event_asset_name: "cc",
        validity_override: {
          ForcedTxInvalid: {
            reason: {
              PlutusExecutionFailed: { purpose_kind: 0n, purpose_index: 0n },
            },
          },
        },
        source_non_membership: forcedSourceNonMembership,
      },
    }),
    "transition-fault.duplicate-trace-event":
      SDKFraudProof.duplicateTraceEventFault({
        leftTrace: traceProof,
        rightTrace: secondTraceProof,
      }),
    "transition-fault.out-of-window-deposit":
      SDKFraudProof.outOfWindowSourceEventFault({
        OutOfWindowDeposit: {
          source_membership: depositSourceMembership,
        },
      }),
    "transition-fault.out-of-window-withdrawal":
      SDKFraudProof.outOfWindowSourceEventFault({
        OutOfWindowWithdrawal: {
          source_membership: withdrawalSourceMembership,
        },
      }),
    "transition-fault.out-of-window-forced":
      SDKFraudProof.outOfWindowSourceEventFault({
        OutOfWindowForcedTransaction: {
          event_ref_input_index: 2n,
          event_asset_name: "cc",
          validity_override: {
            ForcedTxInvalid: {
              reason: {
                PlutusExecutionFailed: { purpose_kind: 0n, purpose_index: 0n },
              },
            },
          },
          source_membership: forcedSourceMembership,
        },
      }),
    "transition-fault.count-header-total": SDKFraudProof.countFault(
      "HeaderTotalCountMismatch",
    ),
    "transition-fault.count-header-transition-step": SDKFraudProof.countFault(
      "HeaderTransitionStepCountMismatch",
    ),
    "transition-fault.count-source-root": SDKFraudProof.countFault({
      SourceRootCountMismatch: {
        proof: rootCountProof(
          SDK.ROOT_DOMAINS.withdrawals,
          headerFixture.withdrawalsRoot,
          "68".repeat(32),
          1n,
        ),
      },
    }),
    "transition-fault.count-event-to-step-root": SDKFraudProof.countFault({
      EventToStepRootCountMismatch: {
        proof: rootCountProof(
          SDK.ROOT_DOMAINS.eventToStep,
          headerFixture.eventToStepRoot,
          "67".repeat(32),
          1n,
        ),
      },
    }),
    "transition-fault.count-transition-trace-root": SDKFraudProof.countFault({
      TransitionTraceRootCountMismatch: {
        proof: rootCountProof(
          SDK.ROOT_DOMAINS.transitionTrace,
          headerFixture.transitionTraceRoot,
          "66".repeat(32),
          2n,
        ),
      },
    }),
    "transition-fault.step-fee-non-fee-delta": SDKFraudProof.stepFeeFault({
      NonFeeStepFeeDelta: {
        trace_proof: traceProof,
      },
    }),
    "transition-fault.step-fee-accepted-l2": SDKFraudProof.stepFeeFault({
      AcceptedL2TxFeeFault: {
        trace_proof: traceProof,
        source_membership: {
          ...l2SourceMembership,
          value: l2TransactionSourceFixture,
        },
      },
    }),
    "transition-fault.step-fee-accepted-forced": SDKFraudProof.stepFeeFault({
      AcceptedForcedTxFeeFault: {
        trace_proof: traceProof,
        source_membership: forcedSourceMembership,
      },
    }),
  };
  const proofFor = (
    fault: SDKFraudProof.TransitionFault,
  ): SDKFraudProof.TransitionFaultProof =>
    SDKFraudProof.makeTransitionFaultProof({
      challengedHeaderHash: h28,
      header: headerFixture,
      fault,
    });
  const routeArgsFor = (
    fault: SDKFraudProof.TransitionFault,
  ): SDKFraudProof.TransitionTraceRouteArgs => ({
    input_index: 0n,
    output_index: 1n,
    proof: proofFor(fault),
    proof_ref_indices: [],
  });
  const entry = (
    schemaName: string,
    value: unknown,
    schema: AbiFixtureValue["schema"],
  ): AbiFixtureValue => ({ schemaName, value, schema });
  const fixtures: Record<string, AbiFixtureValue> = {
    HeaderV1: entry("HeaderV1", headerFixture, SDK.Header),
    ForcedInclusionTxV1: entry(
      "ForcedInclusionTxV1",
      forcedInclusionTxFixture,
      SDK.ForcedInclusionTxV1,
    ),
    TransitionStep: entry(
      "TransitionStep",
      transitionStepFixture,
      SDK.TransitionStep,
    ),
    "EventKey.withdrawal": entry("EventKey", eventKeys[0]!, SDK.EventKey),
    "EventKey.forced": entry("EventKey", eventKeys[1]!, SDK.EventKey),
    "EventKey.l2": entry("EventKey", eventKeys[2]!, SDK.EventKey),
    "EventKey.deposit": entry("EventKey", eventKeys[3]!, SDK.EventKey),
    EventToStepValue: entry(
      "EventToStepValue",
      eventToStepValueFixture,
      SDK.EventToStepValue,
    ),
    DaPayloadBodyV1: entry(
      "DaPayloadBody",
      daPayloadBodyFixture,
      SDKDa.DaPayloadBody,
    ),
    // The descriptor the node commits as Plutus Data. Fields of one type all
    // differ, so the Aiken test that decodes these bytes field by field
    // (lib/midgard/validation-trace-v1.test.ak) fails if either side reorders
    // them; Rejected is constructor 2, which pins the verdict's index too.
    ValidationTraceDescriptorV1: {
      schemaName: "ValidationTraceDescriptor",
      value: {
        schema_version: 1n,
        machine_version: 2n,
        trace_root: "a1".repeat(32),
        step_count: 7n,
        initial_state_hash: "b2".repeat(32),
        terminal_state_hash: "c3".repeat(32),
        verdict: "Rejected",
        rejection_code_hash: "d4".repeat(32),
      } satisfies SDK.ValidationTraceDescriptor,
      schema: SDK.ValidationTraceDescriptor,
    },
    TransitionTraceRouteSpendRedeemerCancel: {
      schemaName: "TransitionTraceRouteSpendRedeemer",
      value: {
        Cancel: {
          input_index: 0n,
          computation_thread_mint_redeemer_index: 1n,
        },
      } satisfies SDKFraudProof.TransitionTraceRouteSpendRedeemer,
      schema: SDKFraudProof.TransitionTraceRouteSpendRedeemer,
    },
    TransitionTraceFinalSpendRedeemerContinue: {
      schemaName: "TransitionTraceFinalSpendRedeemer",
      value: {
        Continue: [
          {
            input_index: 0n,
            output_index: 1n,
            hub_ref_input_index: 2n,
            fraud_proof_mint_redeemer_index: 3n,
          },
        ],
      } satisfies SDKFraudProof.TransitionTraceFinalSpendRedeemer,
      schema: SDKFraudProof.TransitionTraceFinalSpendRedeemer,
    },
  };

  for (const [name, fault] of Object.entries(transitionFaults)) {
    fixtures[`${name}.fault`] = {
      schemaName: "TransitionFault",
      value: fault,
      schema: SDKFraudProof.TransitionFault,
    };
    fixtures[`${name}.proof`] = {
      schemaName: "TransitionFaultProof",
      value: proofFor(fault),
      schema: SDKFraudProof.TransitionFaultProof,
    };
    fixtures[`${name}.continue-redeemer`] = {
      schemaName: "TransitionTraceRouteSpendRedeemer",
      value: {
        Continue: [routeArgsFor(fault)],
      } satisfies SDKFraudProof.TransitionTraceRouteSpendRedeemer,
      schema: SDKFraudProof.TransitionTraceRouteSpendRedeemer,
    };
  }

  return fixtures;
};
