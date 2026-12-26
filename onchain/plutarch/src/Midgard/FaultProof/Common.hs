{- | The small helpers the fraud-proof steps take from the general library and
that no landed module holds: from @midgard/common/utils@, @midgard/ledger_state@
and @midgard/state_queue@ (@onchain/aiken/lib/midgard@).

The rest of what the steps reach in those modules is already in the library
under other names:

* @get_inclusive_bounds_of_a_bounded_validity_range@ and
  @get_inclusive_bounds_of_a_short_validity_range@: 'pclosedBounds';
  @get_inclusive_lower_bound_of_interval@: 'Midgard.Lib.Interval.plowerBound'.
* @get_verification_key_hash@: the builtin @pblake2b_224@.
* @fraud_proof.asset_name_to_header_hash@: 'pnodeKey' of four bytes.
* @ledger_state.block_maturity_duration_v1@: 'blockMaturityDurationV1'.
* @operator_is_not_a_member@ run by @active_operators.finalize_linked_list@ or
  @retired_operators.finalize_linked_list@: 'Midgard.Lib.LinkedList.pnotMember'
  with the names of "Midgard.Lib.OperatorDirectory".
-}
module Midgard.FaultProof.Common (
  -- * @common/utils@
  phash28,
  phash32,
  pverifyHash28,
  pexcludesNonMembership,

  -- * @ledger_state@
  protocolVersionV1,
  transitionStepSchemaVersionV1,
  ptransitionStepIsValid,

  -- * @state_queue@
  prequireCompletedFraudWitness,
) where

import Midgard.Env (Env (..))
import Midgard.FaultProof.NativeTx (pexcludesNonMembership)
import Midgard.Lib.Context (pindexFrom0, pinput)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, (#&&), (#||))
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- common/utils ----------------------------------------------------------------

-- | @serialise_and_hash_28@: @blake2b_224@ of the data's serialisation.
phash28 :: Term s PData -> Term s PByteString
phash28 d = pblake2b_224 # (pserialiseData # d)

-- | @serialise_and_hash_32@: @blake2b_256@ of the data's serialisation.
phash32 :: Term s PData -> Term s PByteString
phash32 d = pblake2b_256 # (pserialiseData # d)

-- | @verify_hash_28@.
pverifyHash28 :: Term s PData -> Term s PByteString -> Term s PBool
pverifyHash28 d hash = phash28 d #== hash

-- ledger_state ----------------------------------------------------------------

-- | @protocol_version_v1@ and @transition_step_schema_version_v1@.
protocolVersionV1, transitionStepSchemaVersionV1 :: Integer
protocolVersionV1 = 1
transitionStepSchemaVersionV1 = 1

{- | @transition_step_v1_is_valid@: the step's @schema_version@, its first
field, is the V1 one. The step is read by position: a caller holds it from a
redeemer it reads the same way, or from a proof that binds its hash.
-}
ptransitionStepIsValid :: Term s PData -> Term s PBool
ptransitionStepIsValid step =
  pasInt # pat 0 (pconstrFields step) #== pconstant transitionStepSchemaVersionV1

-- state_queue -----------------------------------------------------------------

{- | @require_completed_fraud_witness@: the block node the witness points at,
the output at the index for @RecordedOutput@ (0) or the reference input at the
index for @PreviouslyRecorded@ (1), never a negative index, is a node of the
state queue that records a completed proof against the header the terminal
proof's token names, the very token when this transaction records it, and the
validity range lies after the block's commit time and before its maturity.

Takes the profile, the state-queue policy, the terminal proof's asset name,
the witness, and the transaction's outputs, reference inputs and validity
range. A node without a recorded proof, a root, an output that is no element
of the queue and a range that is not closed and short fail the script, in
that order, as in Aiken; the rest is the verdict. Aiken also compares the
recorded name's length with 32: a terminal name of 32 bytes whose last 28 are
the header hash, and a recorded name that ends in the same hash after its
first four bytes, leave it no other length.

The node datum is read by position (D1): the block time is the node's second
field and the recorded proof its fifth. Aiken casts the whole node; the
state-queue scripts are the only writers under the queue's token.
-}
prequireCompletedFraudWitness ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
prequireCompletedFraudWitness env policy terminal witness outputs referenceInputs range =
  pconstr witness $ \route fields ->
    plet (pasInt # pat 0 fields) $ \index ->
      plet (pcaseInt route [pindexFrom0 index outputs, pinput (pindexFrom0 index referenceInputs) (\_ output -> output)]) $ \node ->
        pnodeInfo policy (pconstant "MBLC") 4 node $ \_ _ name payload _ _ ->
          pats [1, 4] (pconstrFields payload) $ \case
            [blockTimeData, provenFraud] ->
              pconstr provenFraud $ \recordedTag recordedFields ->
                plet (pcaseInt recordedTag [pasByteStr # pat 0 recordedFields]) $ \recorded ->
                  pclosedBounds env.maxValidityRangeLength range $ \lower upper ->
                    plet (pnodeKey 4 name) $ \headerHash ->
                      plet (pasInt # blockTimeData) $ \blockTime ->
                        plengthBS # terminal #== 32
                          #&& pnodeKey 4 terminal #== headerHash
                          #&& pnodeKey 4 recorded #== headerHash
                          #&& (route #== 1 #|| recorded #== terminal)
                          #&& blockTime #< lower
                          #&& upper #< blockTime + pconstant env.blockMaturityDurationV1
            _ -> perror
