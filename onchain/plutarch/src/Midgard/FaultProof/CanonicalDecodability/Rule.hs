{- | The rule of the canonical-decodability fault proof: port of
@onchain/aiken/lib/midgard/fraud-proofs/canonical-decodability/rule.ak@
(@docs/spec/midgard-tx.md@ §12.7).

A committed field preimage is a §5.1 envelope or it is not: a minimal
definite array header, then exactly that many minimal byte-string items,
ending at the last byte. 'penvelopeWalk' reads one batch of that walk and ends
in a verdict code or in the cursor of the next batch; 'pclaimedPreimage'
authenticates the bytes it reads.

The verdict codes: 0 grammatical, 1 no array header, 2 not an array header,
3 non-minimal array header, 4 truncated array header, 5 missing item header,
6 not an item header, 7 non-minimal item header, 8 truncated item header,
9 truncated item payload, 10 trailing bytes.

@is_canonical_decodability_violation_v1@ is the family's last step,
'Midgard.Validators.FaultProofs.Finalizers.canonicalDecodabilityStep02'. Not
ported: @envelope_verdict_v1@ (the walk run to its end, no script calls it)
and the fixture builder @miscounted_field_preimage_v1@.
-}
module Midgard.FaultProof.CanonicalDecodability.Rule (
  Batches (..),
  penvelopeWalk,
  pclaimedPreimage,
  envelopeStep01,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (firstWitnessSetFieldIndex)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrFields, pfieldsN, pguard, pisEmpty, pnonEmpty, (#&&))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.FieldAccess.Doors (Source (Compact), pmaterialisedFieldPreimage)
import Midgard.Lib.NativeTx.FieldAccess.Views (Verified (..))
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @envelope_batch_items@: how many items one step reads.
envelopeBatchItems :: Integer
envelopeBatchItems = 1000

{- | @stopped_walk_base@. A walk position is a byte offset, or this plus the
verdict code the walk stopped on; a stopped position is past the end of every
preimage, so a later item read leaves it unchanged.
-}
stoppedWalkBase :: Integer
stoppedWalkBase = 4_294_967_296

-- | The two ways a step enters the walk.
data Batches s r = Batches
  { first :: Term s r
  -- ^ @envelope_first_batch_v1@: the array head, then a batch
  , resume :: Term s PInteger -> Term s PInteger -> Term s r
  -- ^ @envelope_items_batch_v1@ for the items owed and the byte they start at
  }

{- | One batch of the §5.1 walk over a preimage (bound). A batch that ends the
walk calls @verdict@ (a bound function) with its code; one that leaves items
owed calls @items@ with how many and the byte the next batch starts at.

Aiken reads every item head as two bytes through a clamping slice and
@bytearray_to_integer@ (about a million CPU a call). This reads one byte by
index behind a bound, the second and third only under @58@ and @59@. The
positions and verdicts are Aiken's for every offset from 0 and below 2^63 and
every count, negative ones included (a negative count reads until the bytes
run out, as in Aiken).

Outside that range the builds differ, on a resumed cursor only. Under a
negative offset Aiken's slice reads from byte 0 and its walk goes on, and
this fails. From 2^63 Aiken's slice fails (the builtin takes a machine
integer), and this reads no byte past the end and ends in the verdict
@offset - 2^32@, which step 2 refuses. S5: a step's spent state was written
under the thread token, and a batch writes an offset of 1, 2, 3 or a position
inside the preimage.
-}
penvelopeWalk ::
  Term s PByteString ->
  Term s (PInteger :--> r) ->
  (Term s PInteger -> Term s PInteger -> Term s r) ->
  (Batches s r -> Term s r) ->
  Term s r
penvelopeWalk preimage verdict items k =
  plet (plengthBS # preimage) $ \total ->
    plet (total - 1) $ \lastByte ->
      plet (pitem preimage total lastByte) $ \item ->
        plet (pheads total item) $ \heads ->
          -- `stopped_walk_verdict`, for a position past the end.
          let stopped reached = verdict # pif (reached #< pconstant stoppedWalkBase) 9 (reached - pconstant stoppedWalkBase)
              batch = plam $ \remaining offset ->
                pif
                  (pconstant envelopeBatchItems #< remaining)
                  ( plet (heads # offset # pconstant envelopeBatchItems) $ \reached ->
                      pif
                        (reached #< total)
                        (items (remaining - pconstant envelopeBatchItems) reached)
                        (pif (reached #== total) (verdict # 5) (stopped reached))
                  )
                  ( plet (heads # offset # remaining) $ \reached ->
                      pif (reached #== total) (verdict # 0) (pif (reached #< total) (verdict # 10) (stopped reached))
                  )
           in plet batch $ \batch ->
                k
                  Batches
                    { -- `envelope_array_head_v1`: `80 + N` to 23, `98 NN` from 24, `99 NNNN` from 256.
                      first =
                        pif (total #== 0) (verdict # 1) $
                          plet (pbyteAt preimage 0) $ \tag ->
                            pif (tag #< 128) (verdict # 2) $
                              pif (tag #< 152) (batch # (tag - 128) # 1) $
                                pif
                                  (tag #== 152)
                                  ( pif (total #< 2) (verdict # 4) $
                                      plet (pbyteAt preimage 1) $ \count ->
                                        pif (count #< 24) (verdict # 3) (batch # count # 2)
                                  )
                                  ( pif
                                      (tag #== 153)
                                      ( pif (total #< 3) (verdict # 4) $
                                          plet (pbyteAt preimage 1 * 256 + pbyteAt preimage 2) $ \count ->
                                            pif (count #< 256) (verdict # 3) (batch # count # 3)
                                      )
                                      (verdict # 2)
                                  )
                    , resume = \remaining offset -> batch # remaining # offset
                    }

{- | @item_head_verdict_in@ with @item_head_at_end@: the position after the
item at an offset, or a stopped position. With two bytes or more left the
head's first byte decides: @40 + L@ ends @L@ bytes on; @58 LL@ is minimal from
24 and @59 LLLL@ from 256, and a @59@ with one byte after it is truncated;
anything else is no item head. Otherwise the offset is the last byte (a head
there holds at most an empty item), the end (no item), past the end (the
payload before it ran over) or already stopped.
-}
pitem :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s (PInteger :--> PInteger)
pitem preimage total lastByte = plam $ \offset ->
  pif
    (offset #< lastByte)
    ( plet (pbyteAt preimage offset) $ \tag ->
        pif
          (tag #< 0x58)
          (pif (tag #< 0x40) (stopped 6) (offset + (tag - 63)))
          ( pif
              (tag #== 0x58)
              (plet (pbyteAt preimage (offset + 1)) $ \len -> pif (len #< 24) (stopped 7) (offset + len + 2))
              ( pif
                  (tag #== 0x59)
                  ( pif (offset + 2 #== total) (stopped 8) $
                      plet (pbyteAt preimage (offset + 1) * 256 + pbyteAt preimage (offset + 2)) $ \len ->
                        pif (len #< 256) (stopped 7) (offset + len + 3)
                  )
                  (stopped 6)
              )
          )
    )
    ( pif
        (offset #== lastByte)
        ( plet (pbyteAt preimage offset) $ \tag ->
            pif (tag #< 64) (stopped 6) $
              pif (tag #< 88) (offset + (tag - 63)) $
                pif (tag #< 90) (stopped 8) (stopped 6)
        )
        (pif (offset #== total) (stopped 5) (pif (offset #< pconstant stoppedWalkBase) (stopped 9) offset))
    )
  where
    stopped code = pconstant (stoppedWalkBase + code)

{- | @item_heads_verdict_in@: a number of items from an offset, eight at a
time with one check after them. A stopped or overrun position ends the walk.
-}
pheads :: Term s PInteger -> Term s (PInteger :--> PInteger) -> Term s (PInteger :--> PInteger :--> PInteger)
pheads total item = pfix $ \self -> plam $ \offset count ->
  pif
    (count #< 8)
    ( pif (count #== 0) offset $
        plet (item # offset) $ \reached ->
          pif (total #< reached) reached (self # reached # (count - 1))
    )
    ( plet (iterate (item #) offset !! 8) $ \reached ->
        pif (total #< reached) reached (self # reached # (count - 8))
    )

{- | @authenticated_claim_preimage_v1@: the field index a
@CommittedFieldClaimV1@ names and that field's committed bytes, held to the
§4 commitment of the verified compact view and to nothing about their shape.
A @BodyFieldClaim { field_index, carriage }@ (0) names a field below 6, a
@WitnessFieldClaim { field_index, witness_set, carriage }@ (1) one from 6,
whose witness set must hash to the view's @witness_set_hash@. The claim is
read by position (D1).

Takes the view, the claim, the reference inputs and the field-preimage
certificate policy.
-}
pclaimedPreimage ::
  Verified s ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
pclaimedPreimage verified claim refs policy k =
  pconstr claim $ \half fields ->
    pnonEmpty fields $ \indexData afterIndex ->
      plet (pasInt # indexData) $ \fieldIndex ->
        pnonEmpty afterIndex $ \second afterSecond ->
          pguard (pcaseInt half [fieldIndex #< pconstant firstWitnessSetFieldIndex, pconstant firstWitnessSetFieldIndex #<= fieldIndex]) $
            -- Twin to fold: `Doors.pmaterialisedFieldPreimage`, once it takes
            -- the witness set lazily.
            -- KERNEL MISFIT: `Doors.Source` fixes at build time whether a
            -- door reads a witness set, and this claim decides it at run
            -- time, so one door is opened with the claim's second field as
            -- the witness set. Under a body claim that field is the carriage:
            -- the door takes its fields apart and reads none of them below
            -- field 6, which the guard above has established.
            plet (pmaterialisedFieldPreimage (Compact verified (Just second)) fieldIndex (pcaseInt half [second, phead # afterSecond]) refs policy) $
              k fieldIndex


{- | Step 1 of the §5.1 envelope-walk families (@canonical_decodability/step_01@
and @committed_field_shape/step_01@). Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@, @field_preimage_certificate_policy_id@.

@renderVerdict@ maps @(fieldIndex, preimage, envelopeVerdict)@ to the verdict
written into step 2's @State { bad_tx_id, field_index, verdict }@.

The written state is a write under the thread token, read by position by the
next batch and by step 2: exact constructor, field count and kinds. The spent
state is read by position (S5). @Continue(Args { inclusion, claim })@ is read
by position (D1): nothing off chain decodes these redeemers.
-}
envelopeStep01 ::
  (forall s. Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger) ->
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
envelopeStep01 renderVerdict env = plam $ \step02 threadPolicy hub certificatePolicy ->
  classicStep threadPolicy [txReferenceInputs] $ \args continue ->
    pnonEmpty (pconstrFields args) $ \inclusion afterInclusion ->
      nativeTxContinue env hub inclusion continue $
        transition (pasByteStr # step02) (pasByteStr # certificatePolicy) (phead # afterInclusion)
  where
    transition step02 certificatePolicy claim m =
      -- Twins to fold: `L2TxMistag.transition`'s code check and `InputIndex.pvalid`.
      pmatch m.view.validityCode (\case PJust code -> code #== 0; PNothing -> pconstant False)
        #&& pclaimedPreimage
          Verified {verifiedTxId = m.txId, verifiedCompact = m.view}
          claim
          (pasList # m.move.field txReferenceInputs)
          certificatePolicy
          ( \fieldIndex preimage ->
              pconstr m.move.nextState $ \tag fields ->
                pfieldsN 2 fields $ \case
                  [txId, index] -> \derived ->
                    pguard (tag #== 0 #&& pasByteStr # txId #== m.txId #&& pasInt # index #== fieldIndex) $
                      plet
                        ( plam $ \verdict ->
                            m.move.nextHash #== step02
                              #&& pnonEmpty derived (\written more -> pisEmpty more #&& pasInt # written #== renderVerdict fieldIndex preimage verdict)
                        )
                        $ \finished ->
                          penvelopeWalk
                            preimage
                            finished
                            ( \remaining offset ->
                                m.move.nextHash #== m.move.thread.ownHash
                                  #&& pfieldsN 2 derived (\case
                                    [owed, next] -> \more ->
                                      pisEmpty more #&& pasInt # owed #== remaining #&& pasInt # next #== offset
                                    _ -> const perror)
                            )
                            $ \batches ->
                              pconstr m.move.thread.state $ \option optionFields ->
                                -- `when m_input_state is { None -> .., Some(..) -> .. }`
                                pif (option #== 1) batches.first $
                                  pfieldsN 4 (pconstrFields (pat 0 optionFields)) $ \case
                                    [walkedTxId, walkedIndex, remaining, offset] -> \_ ->
                                      pguard (pasByteStr # walkedTxId #== m.txId #&& pasInt # walkedIndex #== fieldIndex) $
                                        batches.resume (pasInt # remaining) (pasInt # offset)
                                    _ -> const perror
                  _ -> const perror
          )
