/**
 * `fabricated-deposit` family — off-chain codec and rule twin.
 *
 * Proves a block header commits a deposit leaf that is not the authentic L1
 * deposit event pair: either no deposit event with the committed `DepositId` was
 * ever authenticated (`NonexistentDepositIdentity`), or the authentic event
 * exists and was due for the block but its `DepositInfo` is not the committed
 * one (`MismatchedDepositContent`).
 *
 * Violation: `fabricated-deposit`.
 * Production catalogue category: `fabricatedDeposit` (`0000000b`).
 *
 * Every schema below mirrors an Aiken type in
 * `onchain/aiken/lib/midgard/fraud-proofs/fabricated-deposit/step-0{1,2,3,4}.ak`
 * field for field and constructor index for constructor index, and the exact
 * bytes are pinned in `tests/fabricated-deposit.test.ts` against values
 * measured out of those Aiken modules.
 */

export {
  type ChallengedHeaderHash,
  ChallengedHeaderHashSchema,
  CommittedDepositSourceProofSchema,
  FABRICATED_DEPOSIT_FRAUD_CATEGORY_ID,
  FABRICATED_DEPOSIT_MAX_EVENT_LEAF_BYTES,
  FABRICATED_DEPOSIT_VIOLATION_ID,
  FabricatedDepositAuthenticContentOpening,
  FabricatedDepositAuthenticContentOpeningSchema,
  FabricatedDepositCarriedMembership,
  FabricatedDepositCarriedMembershipSchema,
  FabricatedDepositCommittedHashSchema,
  FabricatedDepositEvidence,
  FabricatedDepositEvidenceSchema,
  FabricatedDepositEvidenceVerdict,
  FabricatedDepositEvidenceVerdictSchema,
  FabricatedDepositFault,
  FabricatedDepositFaultSchema,
  type FabricatedDepositStep01Action,
  FabricatedDepositStep01ActionSchema,
  FabricatedDepositStep01ArgsSchema,
  FabricatedDepositStep01CarriedArgs,
  FabricatedDepositStep01CarriedArgsSchema,
  FabricatedDepositStep01CarriedSpendRedeemer,
  FabricatedDepositStep01CarriedSpendRedeemerSchema,
  FabricatedDepositStep01Datum,
  FabricatedDepositStep01DatumSchema,
  FabricatedDepositStep01SpendRedeemer,
  FabricatedDepositStep01SpendRedeemerSchema,
  FabricatedDepositStep02ArgsSchema,
  FabricatedDepositStep02Datum,
  FabricatedDepositStep02DatumSchema,
  FabricatedDepositStep02SpendRedeemer,
  FabricatedDepositStep02SpendRedeemerSchema,
  FabricatedDepositStep02State,
  FabricatedDepositStep02StateSchema,
  FabricatedDepositStep03ArgsSchema,
  FabricatedDepositStep03Datum,
  FabricatedDepositStep03DatumSchema,
  FabricatedDepositStep03SpendRedeemer,
  FabricatedDepositStep03SpendRedeemerSchema,
  FabricatedDepositStep03State,
  FabricatedDepositStep03StateSchema,
  FabricatedDepositStep04Datum,
  FabricatedDepositStep04DatumSchema,
  FabricatedDepositStep04State,
  FabricatedDepositStep04StateSchema,
  fabricatedDepositThreadTokenAssetName,
  FabricatedDepositValueBytesCarriage,
  FabricatedDepositValueBytesCarriageSchema,
} from "./fabricated-deposit.fabricated-deposit-fault-schema.js";
export {
  committedDepositKeyBytes,
  committedDepositValueBytes,
  depositCommittedInfoHashFromInlineDataCbor,
  depositCommittedInfoHashTotalCbor,
  depositEventDatumCommitment,
  depositEventNonce,
  depositInfoCommitment,
  depositInfoCommitmentCbor,
  fabricatedDepositStep03State,
  FabricatedDepositStep04ArgsSchema,
  FabricatedDepositStep04SpendRedeemer,
  FabricatedDepositStep04SpendRedeemerSchema,
  fabricatedDepositStep04State,
  isFabricatedDepositFault,
} from "./fabricated-deposit.fabricated-deposit-step02-state.js";
