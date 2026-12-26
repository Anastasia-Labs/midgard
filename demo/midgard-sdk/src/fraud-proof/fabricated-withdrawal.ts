/**
 * `fabricated-withdrawal` family — off-chain codec and rule
 * twin.
 *
 * Proves a block header commits a withdrawal leaf that is not the authentic L1
 * withdrawal event pair: either no withdrawal event with the committed
 * `WithdrawalId` was ever authenticated (`NonexistentWithdrawalIdentity`), or the
 * authentic event exists and was due for the block but its `(body, signature)`
 * content is not the committed one (`MismatchedWithdrawalContent`).
 *
 * The committed `validity` verdict is deliberately outside that comparison.
 * Decision 0007
 * (`docs/fault-proofs/decisions/0007-operator-owned-event-validity.md`) rules
 * that the operator owns the verdict a block stamps on a committed user event:
 * the L1 order datum's `WithdrawalIsValid` is a placeholder written at order
 * creation (`../user-events/withdrawal.ts`), so a committed verdict that differs
 * from it is the operator's adjudication of L2 state, judged by
 * `withdrawalMistag` against the authenticated ledger, not a fabrication of the
 * L1 order.
 *
 * Violation: `fabricated-withdrawal`.
 * Production catalogue category: `fabricatedWithdrawal` (`0000000c`).
 *
 * Every schema below mirrors an Aiken type in
 * `onchain/aiken/lib/midgard/fraud-proofs/fabricated-withdrawal/step-0{1,2,3,4}.ak`
 * field for field and constructor index for constructor index, and the exact
 * bytes are pinned in `tests/fabricated-withdrawal.test.ts` against values
 * measured out of those Aiken modules.
 *
 * ### Why the commitments normalise their CBOR
 *
 * A `WithdrawalInfo` embeds `WithdrawalBody.l2_value`, a `Value` map — and
 * Lucid's typed encoder writes non-empty Plutus maps in **indefinite** form
 * (`bf … ff`) while Plutus' own `serialiseData`, which is what Aiken's
 * `cbor.serialise` calls on chain, writes them **definite** (`a1 …`). Committed
 * withdrawal leaves are checked on chain by re-serialising the typed leaf
 * (`transition_trace.verify_root_membership_with_bytes` over
 * `cbor.serialise(membership.key/value)`, both in this family's step-01 and in
 * `transition_trace/proof`'s `WithdrawalSourceMembership` arm), so the bytes that
 * bind are the `serialiseData` ones. Every helper here therefore passes its Lucid
 * output through `aikenSerialisedPlutusDataCborPreservingMapOrder`, exactly as
 * the withdrawal MPF producer and reserve-payout override do. Map pair order
 * from Lucid is retained, including mixed-length asset names. Dropping that normalisation would silently produce
 * commitments and leaf bytes no on-chain step can reproduce; the twin test pins
 * both forms so the difference cannot regress unnoticed.
 */

export {
  CommittedWithdrawalSourceProofSchema,
  FABRICATED_WITHDRAWAL_FRAUD_CATEGORY_ID,
  FABRICATED_WITHDRAWAL_MAX_EVENT_LEAF_BYTES,
  FABRICATED_WITHDRAWAL_VIOLATION_ID,
  FabricatedWithdrawalAuthenticContentOpening,
  FabricatedWithdrawalAuthenticContentOpeningSchema,
  FabricatedWithdrawalCarriedMembership,
  FabricatedWithdrawalCarriedMembershipSchema,
  type FabricatedWithdrawalChallengedHeaderHash,
  FabricatedWithdrawalChallengedHeaderHashSchema,
  FabricatedWithdrawalCommittedHashSchema,
  FabricatedWithdrawalEvidence,
  FabricatedWithdrawalEvidenceSchema,
  FabricatedWithdrawalEvidenceVerdict,
  FabricatedWithdrawalEvidenceVerdictSchema,
  FabricatedWithdrawalFault,
  FabricatedWithdrawalFaultSchema,
  type FabricatedWithdrawalStep01Action,
  FabricatedWithdrawalStep01ActionSchema,
  FabricatedWithdrawalStep01ArgsSchema,
  FabricatedWithdrawalStep01CarriedArgs,
  FabricatedWithdrawalStep01CarriedArgsSchema,
  FabricatedWithdrawalStep01CarriedSpendRedeemer,
  FabricatedWithdrawalStep01CarriedSpendRedeemerSchema,
  FabricatedWithdrawalStep01Datum,
  FabricatedWithdrawalStep01DatumSchema,
  FabricatedWithdrawalStep01SpendRedeemer,
  FabricatedWithdrawalStep01SpendRedeemerSchema,
  FabricatedWithdrawalStep02ArgsSchema,
  FabricatedWithdrawalStep02Datum,
  FabricatedWithdrawalStep02DatumSchema,
  FabricatedWithdrawalStep02SpendRedeemer,
  FabricatedWithdrawalStep02SpendRedeemerSchema,
  FabricatedWithdrawalStep02State,
  FabricatedWithdrawalStep02StateSchema,
  FabricatedWithdrawalStep03ArgsSchema,
  FabricatedWithdrawalStep03Datum,
  FabricatedWithdrawalStep03DatumSchema,
  FabricatedWithdrawalStep03SpendRedeemer,
  FabricatedWithdrawalStep03SpendRedeemerSchema,
  FabricatedWithdrawalStep03State,
  FabricatedWithdrawalStep03StateSchema,
  fabricatedWithdrawalThreadTokenAssetName,
  FabricatedWithdrawalValueBytesCarriage,
  FabricatedWithdrawalValueBytesCarriageSchema,
} from "./fabricated-withdrawal.fabricated-withdrawal-fault-schema.js";
export {
  committedWithdrawalKeyBytes,
  committedWithdrawalValueBytes,
  fabricatedWithdrawalStep03State,
  FabricatedWithdrawalStep04ArgsSchema,
  FabricatedWithdrawalStep04Datum,
  FabricatedWithdrawalStep04DatumSchema,
  FabricatedWithdrawalStep04SpendRedeemer,
  FabricatedWithdrawalStep04SpendRedeemerSchema,
  FabricatedWithdrawalStep04State,
  fabricatedWithdrawalStep04State,
  FabricatedWithdrawalStep04StateSchema,
  isCanonicalWithdrawalInfoDataShape,
  isCanonicalWithdrawalValidityData,
  isFabricatedWithdrawalFault,
  withdrawalCommittedContentHashFromInlineDataCbor,
  withdrawalCommittedContentHashTotalCbor,
  WithdrawalContent,
  withdrawalContentBytes,
  withdrawalContentBytesCbor,
  withdrawalContentCommitment,
  withdrawalContentCommitmentCbor,
  withdrawalContentOf,
  WithdrawalContentSchema,
  withdrawalEventDatumBytes,
  withdrawalEventDatumCommitment,
  withdrawalEventNonce,
} from "./fabricated-withdrawal.fabricated-withdrawal-step02-state.js";
