import { existsSync, readFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

import {
  decodeValidityCode,
  encodeValidityCode,
  type MidgardTxValidity as NativeMidgardTxValidity,
  MidgardTxValidityCodes,
} from "@al-ft/midgard-core/codec";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { parseBlueprintAbi, refines } from "../src/blueprint-abi/index.js";
import * as SDK from "../src/index.js";

const repoRoot = path.resolve(
  path.dirname(fileURLToPath(import.meta.url)),
  "../../..",
);
/**
 * Compares against the Plutarch blueprint (falling back to the tracked
 * CIP-57 `blueprint-schema.json` when `plutus.json` has not been built yet).
 * Point `MIDGARD_REAL_BLUEPRINT_PATH` at another build to check that instead.
 */
const builtBlueprintPath = path.join(repoRoot, "onchain/plutarch/plutus.json");
const schemaPath = path.join(
  repoRoot,
  "onchain/plutarch/blueprint-schema.json",
);
const blueprintPath =
  process.env.MIDGARD_REAL_BLUEPRINT_PATH ??
  (existsSync(builtBlueprintPath) ? builtBlueprintPath : schemaPath);
const blueprintAbi = parseBlueprintAbi(
  JSON.parse(readFileSync(blueprintPath, "utf8")) as unknown,
);

type SdkExport = keyof typeof SDK;

/**
 * Each SDK schema that mirrors a CIP-57 blueprint definition, keyed by its
 * export name, so renaming either side breaks typecheck or this test. The
 * event-history order shapes are the ones the follower decodes an admitted
 * order with, so they must match the types `order_facts.admit` reads.
 */
const MIRRORS = {
  ProofStepSchema: "aiken/merkle_patricia_forestry/ProofStep",
  NeighborSchema: "aiken/merkle_patricia_forestry/Neighbor",
  MidgardProtocolParamsSchema: "midgard/protocol_params/MidgardProtocolParams",
  MultisigConfigSchema: "midgard/protocol_params/MultisigConfig",
  ScheduledFeeUpdateSchema: "midgard/protocol_params/ScheduledFeeUpdate",
  ProtocolParamsUpdaterRedeemerSchema:
    "midgard/protocol_params/ProtocolParamsUpdaterRedeemer",
  HeaderSchema: "midgard/ledger_state/HeaderV1",
  TransitionStepSchema: "midgard/ledger_state/TransitionStep",
  EventKeySchema: "midgard/ledger_state/EventKey",
  EventToStepValueSchema: "midgard/ledger_state/EventToStepValue",
  ForcedInclusionTxV1Schema: "midgard/ledger_state/ForcedInclusionTxV1",
  L2TransactionSourceSchema: "midgard/ledger_state/L2TransactionSourceV1",
  NativeTxProofSourceSchema: "midgard/ledger_state/NativeTxProofSourceV1",
  TxOrderPayloadSchema: "midgard/ledger_state/TxOrderPayloadV1",
  TxOrderEventSchema: "midgard/ledger_state/TxOrderEventV1",
  TxOrderDatumSchema: "midgard/user_events/tx_order_v1/Datum",
  TxOrderSpendRedeemerSchema: "midgard/user_events/tx_order_v1/SpendRedeemer",
  TxOrderMintRedeemerSchema: "midgard/user_events/tx_order_v1/MintRedeemer",
  ValidationMachineStateSchema:
    "midgard/validation_trace_v1/ValidationMachineStateV1",
  ValidationTraceProofSchema:
    "midgard/validation_trace_v1/ValidationTraceProof",
  CaseSchema: "midgard/validation_case_v1/CaseV1",
  CaseThreadSchema: "midgard/validation_case_v1/CaseThreadV1",
  ThreadHeaderSchema: "midgard/validation_case_v1/ThreadHeaderV1",
  ThreadExpiryHeaderSchema: "midgard/validation_case_v1/ThreadExpiryHeaderV1",
  CaseRedeemerSchema: "midgard/validation_case_v1/CaseRedeemerV1",
  CaseThreadDatumSchema: "fraud_proofs/validation_trace/timeout_v1/Datum",
  ValidationTimeoutSpendRedeemerSchema:
    "fraud_proofs/validation_trace/timeout_v1/SpendRedeemer",
  ValidationDisputeTurnSchema: "midgard/validation_dispute_v1/DisputeTurn",
  DisputeWinnerSchema: "midgard/validation_dispute_v1/DisputeWinner",
  ReceiptRedeemerSchema: "midgard/validation_award_v1/ReceiptRedeemerV1",
  ValidationAwardSpendRedeemerSchema:
    "midgard/validation_award_v1/SpendRedeemer",
  SlashingReasonSchema: "midgard/operator_directory/SlashingReason",
  SlashingArgumentsSchema: "midgard/operator_directory/SlashingArguments",
  ValidationSourceMembershipSchema:
    "midgard/validation_claim_v1/ValidationSourceMembershipV1",
  ValidationClaimWitnessSchema:
    "midgard/validation_claim_v1/ValidationClaimWitnessV1",
  OperatorVerdictSchema: "midgard/rejection_reason_v1/OperatorVerdictV1",
  RejectionReasonSchema: "midgard/rejection_reason_v1/RejectionReasonV1",
  VerdictSubjectSchema:
    "midgard/fraud_proofs/proof_thread_substrate_v1/VerdictSubjectV1",
  StreamFrameSchema: "midgard/canonical_plutus_data_stream_v1/StreamFrameV1",
  FrontierPeakSchema: "midgard/validation_merkle_v1/FrontierPeak",
  BoundedBlobFrontierPeakSchema: "midgard/validation_merkle_v1/FrontierPeak",
  MinAdaOutputScanControlSchema:
    "midgard/ledger_output_scan_v1/LedgerOutputScanControlV1",
  CommittedFieldClaimSchema:
    "midgard/fraud_proofs/canonical_decodability/rule/CommittedFieldClaimV1",
  CanonicalDecodabilityStep02StateSchema:
    "midgard/fraud_proofs/canonical_decodability/step_02/State",
  CommittedFieldShapeStep02StateSchema:
    "midgard/fraud_proofs/committed_field_shape/step_02/State",
  AddressSchema: "cardano/address/Address",
  DepositInfoSchema: "midgard/ledger_state/DepositInfo",
  WithdrawalBodySchema: "midgard/ledger_state/WithdrawalBody",
  EventHistoryPayloadSchema: "midgard/event_history/order_facts/Payload",
  EventHistoryRetirementArgsSchema: "midgard/event_history/retirement/Args",
  EventHistoryObserveSchema: "midgard/event_history/actions/Observe",
  ReserveObserverRedeemerSchema: "midgard/reserve/ObserverRedeemer",
  FeeAccountsSpendRedeemerSchema: "midgard/fee_accounts/SpendRedeemer",
  FeeAccountsMintRedeemerSchema: "midgard/fee_accounts/MintRedeemer",
  FeeCreditApproachSchema: "midgard/state_queue/FeeCreditApproach",
  StepFeeFaultWitnessSchema:
    "midgard/fraud_proofs/transition_trace/proof/StepFeeFaultWitness",
  MmrAppendWitnessDataSchema: "midgard/common/mmr/MmrAppendWitness",
  EventBlockProofDataSchema: "midgard/common/mmr/EventBlockProof",
  WithdrawalBlockWitnessDataSchema:
    "midgard/event_history/retirement/WithdrawalBlockWitness",
  DaHashPreimageStep01ArgsSchema:
    "midgard/fraud_proofs/da_hash_preimage/step_01/Args",
  DaHashPreimageStep01SpendRedeemerSchema:
    "midgard/fraud_proofs/da_hash_preimage/step_01/SpendRedeemer",
  DaHashPreimageStep01OversizedLeafBlake2bStepArgsSchema:
    "midgard/fraud_proofs/da_hash_preimage/step_01/OversizedLeafBlake2bStep",
  DaHashPreimageStep01OversizedBlake2bStateSchema:
    "midgard/fraud_proofs/da_hash_preimage/step_01/OversizedBlake2bState",
  FieldPreimageLengthStep02StateSchema:
    "midgard/fraud_proofs/field_preimage_length_mismatch/step_02/State",
  FieldPreimageLengthStep02DatumSchema:
    "midgard/fraud_proofs/field_preimage_length_mismatch/step_02/Datum",
  FieldPreimageLengthStep02ArgsSchema:
    "midgard/fraud_proofs/field_preimage_length_mismatch/step_02/Args",
  FieldPreimageLengthStep02RedeemerSchema:
    "midgard/fraud_proofs/field_preimage_length_mismatch/step_02/SpendRedeemer",
  FieldPreimageLengthStep02AcceptedArgsSchema:
    "midgard/fraud_proofs/field_preimage_length_mismatch/step_02_accepted/Args",
  FieldPreimageLengthStep02AcceptedRedeemerSchema:
    "midgard/fraud_proofs/field_preimage_length_mismatch/step_02_accepted/SpendRedeemer",
  FieldPreimageLengthStep02AcceptedOversizedStepArgsSchema:
    "midgard/fraud_proofs/field_preimage_length_mismatch/step_02_accepted/ProveOversizedAcceptedStep",
  InputSetUniquenessUniqueScanStateSchema:
    "midgard/fraud_proofs/input_set_uniqueness/rule/UniqueScanStateV1",
  InputSetUniquenessStep04DatumSchema:
    "midgard/fraud_proofs/input_set_uniqueness/step_04/Datum",
  InputSetUniquenessStep04ArgsSchema:
    "midgard/fraud_proofs/input_set_uniqueness/step_04/Args",
  InputSetUniquenessStep04SpendRedeemerSchema:
    "midgard/fraud_proofs/input_set_uniqueness/step_04/SpendRedeemer",
  MissingSignatureStep02StateSchema:
    "midgard/fraud_proofs/missing_signature/step_02/State",
  MissingSignatureStep02DatumSchema:
    "midgard/fraud_proofs/missing_signature/step_02/Datum",
  MissingSignatureStep02ArgsSchema:
    "midgard/fraud_proofs/missing_signature/step_02/Args",
  MissingSignatureStep02SpendRedeemerSchema:
    "midgard/fraud_proofs/missing_signature/step_02/SpendRedeemer",
  MissingSignatureStep04StateSchema:
    "midgard/fraud_proofs/missing_signature/step_04/State",
  MissingSignatureStep04DatumSchema:
    "midgard/fraud_proofs/missing_signature/step_04/Datum",
  MissingSignatureStep04ArgsSchema:
    "midgard/fraud_proofs/missing_signature/step_04/Args",
  MissingSignatureStep04SpendRedeemerSchema:
    "midgard/fraud_proofs/missing_signature/step_04/SpendRedeemer",
  NativeScriptInvalidStep03StateSchema:
    "midgard/fraud_proofs/native_script_invalid/step_03/State",
  NativeScriptInvalidStep03DatumSchema:
    "midgard/fraud_proofs/native_script_invalid/step_03/Datum",
  NativeScriptInvalidStep03ArgsSchema:
    "midgard/fraud_proofs/native_script_invalid/step_03/Args",
  NativeScriptInvalidStep03SpendRedeemerSchema:
    "midgard/fraud_proofs/native_script_invalid/step_03/SpendRedeemer",
  NativeScriptInvalidStep05StateSchema:
    "midgard/fraud_proofs/native_script_invalid/step_05/State",
  NativeScriptInvalidStep05DatumSchema:
    "midgard/fraud_proofs/native_script_invalid/step_05/Datum",
  NativeScriptInvalidStep05ArgsSchema:
    "midgard/fraud_proofs/native_script_invalid/step_05/Args",
  NativeScriptInvalidStep05SpendRedeemerSchema:
    "midgard/fraud_proofs/native_script_invalid/step_05/SpendRedeemer",
} as const satisfies Partial<Record<SdkExport, string>>;

/**
 * SDK wire types whose on-chain twin no validator names in its ABI, so the
 * blueprint publishes no definition to refine against. Each names what pins
 * its encoding instead: a constant in this file or a Plutarch validator module.
 * Shrink-only: an entry whose definition the blueprint gains fails until it
 * moves to `MIRRORS`.
 */
const NO_BLUEPRINT_DEFINITION = {
  ValidationTraceDescriptorSchema: {
    definition: "midgard/validation_trace_v1/ValidationTraceDescriptorV1",
    pinnedBy: "onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/Core.hs",
    reason: "no validator interface carries the descriptor",
  },
  MidgardTxValiditySchema: {
    definition: "midgard/ledger_state/MidgardTxValidity",
    pinnedBy: "VALIDITY_VECTORS",
    reason: "the compact wire carries validity as a plain Int",
  },
  CaseConfigSchema: {
    definition: "midgard/validation_case_config_v1/CaseConfigV1",
    pinnedBy:
      "onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/CaseValidators.hs",
    reason: "an inline datum no validator names in its ABI",
  },
  LostDefenseReceiptSchema: {
    definition: "midgard/validation_case_v1/LostDefenseReceiptV1",
    pinnedBy:
      "onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/CaseValidators.hs",
    reason: "an inline datum no validator names in its ABI",
  },
  FeeAccountDatumSchema: {
    definition: "midgard/fee_accounts/NodeData",
    pinnedBy: "onchain/plutarch/src/Midgard/Validators/FeeAccounts.hs",
    reason: "an inline linked-list node datum no validator names in its ABI",
  },
  ValidationAuxiliaryWitnessSchema: {
    definition:
      "midgard/validation_machine/machine_types/ValidationAuxiliaryWitnessV1",
    pinnedBy:
      "onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/Resolution.hs",
    reason: "crosses the wire as Data into the yield dispatchers' decodes",
  },
  ValidationProofItemDatumSchema: {
    definition:
      "midgard/validation_machine/machine_types/ValidationProofItemDatumV1",
    pinnedBy:
      "onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/Resolution.hs",
    reason: "read as Data off an inline datum by the proof-item decoder",
  },
} as const satisfies Partial<
  Record<
    SdkExport,
    Readonly<{ definition: string; pinnedBy: string; reason: string }>
  >
>;

/** A copy of `schema` with constructor 0's fields `left` and `right` swapped. */
const withFieldsSwapped = (schema: unknown, left: number, right: number) => {
  const copy = structuredClone(schema) as { anyOf: [{ fields: unknown[] }] };
  const fields = copy.anyOf[0].fields;
  [fields[left], fields[right]] = [fields[right], fields[left]];
  return copy;
};

// The compact wire scalar is two-valued (0/1) and the rejection reason is the
// forced leaf's `OperatorVerdictV1`. Codes 2..5 do not decode.
const VALIDITY_VECTORS = [
  ["TxIsValid", 0n, "d87980"],
  ["TxIsInvalid", 1n, "d87a80"],
] as const satisfies readonly [NativeMidgardTxValidity, bigint, string][];

describe("SDK/blueprint canonical V1 schema parity", () => {
  it.each(Object.entries(MIRRORS))(
    "refines %s to %s recursively, field titles included",
    (name, definition) => {
      const schema: unknown = SDK[name as SdkExport];
      expect(schema, `missing SDK schema ${name}`).toBeDefined();
      expect(refines(schema, blueprintAbi.ref(definition))).toEqual([]);
    },
  );

  it.each(Object.entries(NO_BLUEPRINT_DEFINITION))(
    "%s has no blueprint definition and a pin that exists",
    (name, { definition, pinnedBy }) => {
      expect(
        SDK[name as SdkExport],
        `missing SDK schema ${name}`,
      ).toBeDefined();
      expect(() => blueprintAbi.ref(definition)).toThrow(
        `Blueprint is missing definition "${definition}"`,
      );
      expect(
        pinnedBy === "VALIDITY_VECTORS" ||
          existsSync(path.join(repoRoot, pinnedBy)),
        pinnedBy,
      ).toBe(true);
    },
  );

  it("reports two same-typed Int fields swapped in a TypeScript schema", () => {
    // withdrawal_count (8) and deposit_count (11) are both `Int`, so only
    // their titles tell the two encodings apart.
    expect(
      refines(
        withFieldsSwapped(SDK.HeaderSchema, 8, 11),
        blueprintAbi.ref("midgard/ledger_state/HeaderV1"),
      ),
    ).toEqual([
      {
        path: "$.HeaderV1.withdrawal_count",
        message:
          'field 8 is "withdrawal_count" in the blueprint, "depositCount" in TypeScript',
      },
      {
        path: "$.HeaderV1.deposit_count",
        message:
          'field 11 is "deposit_count" in the blueprint, "withdrawalCount" in TypeScript',
      },
    ]);
  });

  it.each(VALIDITY_VECTORS)(
    "binds raw native validity %s code %s to its Plutus constructor",
    (name, code, plutusDataCbor) => {
      expect(MidgardTxValidityCodes[name]).toBe(code);
      expect(encodeValidityCode(name)).toBe(code);
      expect(decodeValidityCode(code, "validity")).toBe(name);
      expect(Data.to(name as never, SDK.MidgardTxValiditySchema as never)).toBe(
        plutusDataCbor,
      );
      expect(Data.from(plutusDataCbor, SDK.MidgardTxValiditySchema)).toBe(name);
    },
  );

  it("rejects unknown raw and Plutus validity constructors", () => {
    expect(() => decodeValidityCode(2n, "validity")).toThrow(
      /Unsupported Midgard tx validity code/u,
    );
    expect(() => decodeValidityCode(6n, "validity")).toThrow(
      /Unsupported Midgard tx validity code/u,
    );
    expect(() => Data.from("d87b80", SDK.MidgardTxValiditySchema)).toThrow();
    expect(() => Data.from("d87f80", SDK.MidgardTxValiditySchema)).toThrow();
  });
});
