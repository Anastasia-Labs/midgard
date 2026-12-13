import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";
import type { LucidEvolution, Network } from "@lucid-evolution/lucid";

import { type FabricatedHistoryEnvironment } from "../fabricated-history-witness.js";
import {
  createValidationTraceReplayHolds,
  type ValidationTraceReplayHold,
} from "../validation-trace-dispute/replay-hold.js";
import { catalogues } from "./catalogue-classification.js";
import {
  type CompleteCanonicalReplayIsolation,
  createCompleteCanonicalReplayUnion,
  MINT_AUTHORIZATION_COMPLETE_CANONICAL_REPLAY,
  MINT_ITEM_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  OBSERVER_ORDER_INVALID_COMPLETE_CANONICAL_REPLAY,
  REDEEMER_CANONICITY_COMPLETE_CANONICAL_REPLAY,
  TRANSITION_TRACE_COMPLETE_CANONICAL_REPLAY,
  validationTraceReplayMember,
  VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY,
  WITHDRAWAL_MISTAG_COMPLETE_CANONICAL_REPLAY,
  WITHDRAWN_INPUT_COMPLETE_CANONICAL_REPLAY,
  WITHDRAWN_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY,
} from "./complete-replay.create-complete-canonical-replay-union.js";
import {
  CANONICAL_DECODABILITY_COMPLETE_CANONICAL_REPLAY,
  COMMITTED_FIELD_SHAPE_COMPLETE_CANONICAL_REPLAY,
  DA_HASH_PREIMAGE_COMPLETE_CANONICAL_REPLAY,
  DOUBLE_SPEND_COMPLETE_CANONICAL_REPLAY,
  INVALID_RANGE_COMPLETE_CANONICAL_REPLAY,
  MISSING_SIGNATURE_COMPLETE_CANONICAL_REPLAY,
  NETWORK_ID_COMPLETE_CANONICAL_REPLAY,
  NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY,
  NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY,
  ZERO_INPUT_COMPLETE_CANONICAL_REPLAY,
} from "./complete-replay.detect-double-withdraws.js";
import {
  createFabricatedDepositCompleteCanonicalReplay,
  createFabricatedWithdrawalCompleteCanonicalReplay,
  DISTINCT_ASSET_ACCUMULATION_LIMIT_COMPLETE_CANONICAL_REPLAY,
  DOUBLE_WITHDRAW_COMPLETE_CANONICAL_REPLAY,
  EXECUTION_NATIVE_SCRIPT_INVALID_COMPLETE_CANONICAL_REPLAY,
  EXECUTION_SOURCE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
  FIELD_ITEM_WIDTH_ILLEGAL_COMPLETE_CANONICAL_REPLAY,
  FIELD_PREIMAGE_LENGTH_MISMATCH_COMPLETE_CANONICAL_REPLAY,
  INPUT_NO_IDX_COMPLETE_CANONICAL_REPLAY,
  INPUT_SET_UNIQUENESS_COMPLETE_CANONICAL_REPLAY,
  INVALID_SIGNATURE_COMPLETE_CANONICAL_REPLAY,
  L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY,
  MIN_ADA_COMPLETE_CANONICAL_REPLAY,
  MIN_FEE_COMPLETE_CANONICAL_REPLAY,
  MINT_DECLARED_ASSET_LIMIT_COMPLETE_CANONICAL_REPLAY,
  MISSING_REDEEMER_COMPLETE_CANONICAL_REPLAY,
  MISSING_SCRIPT_SOURCE_COMPLETE_CANONICAL_REPLAY,
  NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
  NATIVE_SCRIPT_INVALID_COMPLETE_CANONICAL_REPLAY,
  OBSERVERS_FORBIDDEN_ON_UNTAGGED_NETWORK_COMPLETE_CANONICAL_REPLAY,
  OUTPUT_REFERENCE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
  PROTECTED_OUTPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
  RECEIVE_PURPOSE_LANGUAGE_COMPLETE_CANONICAL_REPLAY,
  REFERENCE_INPUT_NO_IDX_COMPLETE_CANONICAL_REPLAY,
  RESOLVED_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  SCRIPT_INTEGRITY_HASH_MISMATCH_COMPLETE_CANONICAL_REPLAY,
  SCRIPT_INTEGRITY_HASH_MISSING_COMPLETE_CANONICAL_REPLAY,
  SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
  TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  UNUSED_REDEEMER_COMPLETE_CANONICAL_REPLAY,
  UNUSED_SCRIPT_WITNESS_COMPLETE_CANONICAL_REPLAY,
  WITNESS_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
} from "./complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { createFabricatedDepositEvidenceAuthority } from "./fabricated-deposit-evidence.js";
import { createFabricatedWithdrawalEvidenceAuthority } from "./fabricated-withdrawal-evidence.js";

/**
 * Every installed category, with live event evidence and per-header replay
 * context. The deployment's slot mapping places each re-executed script's
 * validity range; `onReplayStuck` is told once each time a script
 * re-execution keeps failing the same way. With `isolation`, a category
 * whose replay fails in a way a retry would only repeat has its result
 * withheld while the others still decide the block.
 */
export const createCatalogueCompleteCanonicalReplay = (input: {
  readonly lucid: LucidEvolution;
  readonly l1SlotConfig: L1SlotConfig;
  readonly onReplayStuck?: (hold: ValidationTraceReplayHold) => void;
  readonly isolation?: CompleteCanonicalReplayIsolation;
  readonly network: Network;
  readonly hubOraclePolicyId: string;
  readonly minimumConfirmationDepth: number;
  readonly owner: string;
  readonly history: {
    readonly deposit: FabricatedHistoryEnvironment;
    readonly withdrawal: FabricatedHistoryEnvironment;
  };
}) => {
  const deposit = createFabricatedDepositEvidenceAuthority({
    ...input,
    history: input.history.deposit,
  });
  const withdrawal = createFabricatedWithdrawalEvidenceAuthority({
    ...input,
    history: input.history.withdrawal,
  });
  const holds = createValidationTraceReplayHolds(
    input.onReplayStuck === undefined ? {} : { onStuck: input.onReplayStuck },
  );
  const validation = validationTraceReplayMember(input.l1SlotConfig, holds);
  const members = [
    DOUBLE_SPEND_COMPLETE_CANONICAL_REPLAY,
    NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY,
    INPUT_NO_IDX_COMPLETE_CANONICAL_REPLAY,
    INVALID_RANGE_COMPLETE_CANONICAL_REPLAY,
    TRANSITION_TRACE_COMPLETE_CANONICAL_REPLAY,
    ZERO_INPUT_COMPLETE_CANONICAL_REPLAY,
    validation,
    DA_HASH_PREIMAGE_COMPLETE_CANONICAL_REPLAY,
    NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY,
    REFERENCE_INPUT_NO_IDX_COMPLETE_CANONICAL_REPLAY,
    INVALID_SIGNATURE_COMPLETE_CANONICAL_REPLAY,
    createFabricatedDepositCompleteCanonicalReplay({
      authority: deposit,
      owner: input.owner,
    }),
    createFabricatedWithdrawalCompleteCanonicalReplay({
      authority: withdrawal,
      owner: input.owner,
    }),
    NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
    MISSING_SIGNATURE_COMPLETE_CANONICAL_REPLAY,
    WITHDRAWN_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY,
    CANONICAL_DECODABILITY_COMPLETE_CANONICAL_REPLAY,
    COMMITTED_FIELD_SHAPE_COMPLETE_CANONICAL_REPLAY,
    MIN_FEE_COMPLETE_CANONICAL_REPLAY,
    WITHDRAWAL_MISTAG_COMPLETE_CANONICAL_REPLAY,
    DOUBLE_WITHDRAW_COMPLETE_CANONICAL_REPLAY,
    L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY,
    WITHDRAWN_INPUT_COMPLETE_CANONICAL_REPLAY,
    VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY,
    INPUT_SET_UNIQUENESS_COMPLETE_CANONICAL_REPLAY,
    MINT_AUTHORIZATION_COMPLETE_CANONICAL_REPLAY,
    NETWORK_ID_COMPLETE_CANONICAL_REPLAY,
    NATIVE_SCRIPT_INVALID_COMPLETE_CANONICAL_REPLAY,
    MIN_ADA_COMPLETE_CANONICAL_REPLAY,
    FIELD_PREIMAGE_LENGTH_MISMATCH_COMPLETE_CANONICAL_REPLAY,
    FIELD_ITEM_WIDTH_ILLEGAL_COMPLETE_CANONICAL_REPLAY,
    WITNESS_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
    SCRIPT_INTEGRITY_HASH_MISSING_COMPLETE_CANONICAL_REPLAY,
    TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
    RESOLVED_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
    MINT_DECLARED_ASSET_LIMIT_COMPLETE_CANONICAL_REPLAY,
    SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
    PROTECTED_OUTPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
    OBSERVERS_FORBIDDEN_ON_UNTAGGED_NETWORK_COMPLETE_CANONICAL_REPLAY,
    OBSERVER_ORDER_INVALID_COMPLETE_CANONICAL_REPLAY,
    REDEEMER_CANONICITY_COMPLETE_CANONICAL_REPLAY,
    OUTPUT_REFERENCE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
    EXECUTION_SOURCE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
    RECEIVE_PURPOSE_LANGUAGE_COMPLETE_CANONICAL_REPLAY,
    UNUSED_SCRIPT_WITNESS_COMPLETE_CANONICAL_REPLAY,
    MISSING_SCRIPT_SOURCE_COMPLETE_CANONICAL_REPLAY,
    MISSING_REDEEMER_COMPLETE_CANONICAL_REPLAY,
    UNUSED_REDEEMER_COMPLETE_CANONICAL_REPLAY,
    EXECUTION_NATIVE_SCRIPT_INVALID_COMPLETE_CANONICAL_REPLAY,
    SCRIPT_INTEGRITY_HASH_MISMATCH_COMPLETE_CANONICAL_REPLAY,
    DISTINCT_ASSET_ACCUMULATION_LIMIT_COMPLETE_CANONICAL_REPLAY,
    MINT_ITEM_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  ];
  const replay = createCompleteCanonicalReplayUnion(members, input.isolation);
  if (
    replay.launchScope.length !== FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.length ||
    replay.launchScope.some(
      (category, index) =>
        category !== FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER[index],
    )
  )
    throw new Error("Catalogue replay omits or reorders an installed category");
  const { hubOraclePolicyId, l1SlotConfig, isolation } = input;
  catalogues.set(replay, {
    holds,
    hubOraclePolicyId,
    l1SlotConfig,
    afterUnavailable: (unavailable) =>
      createCompleteCanonicalReplayUnion(
        members.map((member) =>
          member === validation
            ? validationTraceReplayMember(l1SlotConfig, holds, unavailable)
            : member,
        ),
        isolation,
      ),
  });
  return replay;
};
