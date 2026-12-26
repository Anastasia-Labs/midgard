{- | §10.1 to §10.3 of @onchain/aiken/lib/midgard/native-tx-machine-walk-v1.ak@
(@native_tx_machine_walk_v1@): opening and resuming a walk and the grammar
certification, and the checkpoints' wire forms. The advancing half (§10.4,
@walk_is_complete@ to @walk_skip_by_walking@, and §10.5, @spend_input_at@ and
@spend_input_count@) is not here.

Both checkpoints are opaque in Aiken, so every value of them comes from a
function here: they are Haskell records of terms. A resume decodes the bytes
inside the resume only: the decoder checks the heads and the two order
conditions, and the binding to the freshly opened view supplies the Aiken
decoder's other range checks, so the bytes are the encoding of the checkpoint
and their digest is its digest.
-}
module Midgard.Lib.NativeTx.MachineWalk.Opening (
  fieldWalkCheckpointBytes,
  checkpointDomain,
  FieldWalkCheckpoint (..),
  FieldGrammarCheckpoint (..),

  -- * Wire forms
  pencodeFieldWalkCheckpoint,
  pdecodeFieldWalkCheckpoint,
  pfieldWalkCheckpointHash,
  pencodeFieldGrammarCheckpoint,
  pdecodeFieldGrammarCheckpoint,
  pfieldGrammarCheckpointHash,

  -- * Opening and resuming a walk
  pwalkAtStart,
  pwalkAtStartWithCount,
  pcheckpointIsBoundToView,
  popenFieldWalk,
  presumeFieldWalkFromCommitment,
  presumeBodyFieldWalkFromCommitment,

  -- * Grammar certification
  pfieldGrammarIsComplete,
  popenFieldGrammarCertification,
  popenWitnessFieldGrammarCertification,
  pcertifyFieldGrammarBudget,
  presumeFieldGrammarCertificationFromCommitment,
  popenCertifiedFieldWalkFromGrammarCommitment,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pguard, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (..),
  FieldView (..),
  Half (..),
  Verified (..),
  WitnessSet,
  noWitnessSet,
  pfieldItemCount,
  pfieldItemHeaderAt,
  pfieldView,
  pprovisionalFieldItemCount,
 )
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain, pbe2, pgrammarCheckpointPrefix)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- | @field_walk_checkpoint_bytes@.
fieldWalkCheckpointBytes :: Integer
fieldWalkCheckpointBytes = 53

-- | @checkpoint_domain@, ASCII @MidgardFieldWalkCheckpointV1@.
checkpointDomain :: ByteString
checkpointDomain = "MidgardFieldWalkCheckpointV1"

-- | @FieldWalkCheckpointV1@.
data FieldWalkCheckpoint s = FieldWalkCheckpoint
  { wcTxId :: Term s PByteString
  , wcFieldIndex :: Term s PInteger
  , wcTotal :: Term s PInteger
  , wcItemCount :: Term s PInteger
  , wcNext :: Term s PInteger
  , wcOffset :: Term s PInteger
  }

-- | @FieldGrammarCheckpointV1@.
data FieldGrammarCheckpoint s = FieldGrammarCheckpoint
  { gcTxId :: Term s PByteString
  , gcFieldIndex :: Term s PInteger
  , gcCommitment :: Term s PByteString
  , gcTotal :: Term s PInteger
  , gcDeclared :: Term s PInteger
  , gcNext :: Term s PInteger
  , gcOffset :: Term s PInteger
  }

-- Wire forms --------------------------------------------------------------------

{- Neither encoder repeats Aiken's range checks: every checkpoint here comes
from an opening (a verified 32-byte tx-id, a field index the door accepted, a
view's total in (0, 32768] and count of at most 65,535, item 0 at the header),
from a certification that stops at the declared count and the total, or from a
resume whose decoder refuses a next index past the count or an offset past the
total and whose binding equates the rest with the view's. A scalar of 65,536 or
more, or a negative one, still fails in 'pbe2' or @consByteString@.
-}

-- | @encode_field_walk_checkpoint@: 53 bytes.
pencodeFieldWalkCheckpoint :: FieldWalkCheckpoint s -> Term s PByteString
pencodeFieldWalkCheckpoint wc =
    pconstant "\x86\x58\x20"
      <> wc.wcTxId
      <> pconstant "\x41"
      <> ( pconsBS
            # punsafeCoerce wc.wcFieldIndex
            # ( pconstant "\x43\x00"
                  <> pbe2
                  # wc.wcTotal
                  <> pconstant "\x43\x00"
                  <> pbe2
                  # wc.wcItemCount
                  <> pconstant "\x43\x00"
                  <> pbe2
                  # wc.wcNext
                  <> pconstant "\x43\x00"
                  <> pbe2
                  # wc.wcOffset
              )
         )

-- | @field_walk_checkpoint_hash@.
pfieldWalkCheckpointHash :: FieldWalkCheckpoint s -> Term s PByteString
pfieldWalkCheckpointHash wc = pblake2b_256 # (pconstant checkpointDomain <> pencodeFieldWalkCheckpoint wc)

{- | Three big-endian bytes at an index, by one slice and @byteStringToInteger@:
about 1.21M CPU, 900 memory units and 13 bytes a use. The arithmetic of
`MachineWalk.pbe3` is about 0.29M CPU cheaper, 2,200 memory units dearer and
23 bytes larger a use; the eight uses here keep the smaller.
-}
pbe3 :: Term s PByteString -> Integer -> Term s PInteger
pbe3 bytes at = pbyteStringToInteger # pmostSignificantFirst # (psliceBS # pconstant at # 3 # bytes)

{- | @decode_field_walk_checkpoint@ inside a resume: the heads at 0, 35, 37,
41, 45 and 49 and the scalars after them, a next index within the count and an
offset within the total. The other range checks of the Aiken decoder follow
from the binding that comes next: the field index from the door's case, the
total and the count from their equality with the view's.
-}
pdecodeFieldWalkCheckpoint :: Term s PByteString -> (FieldWalkCheckpoint s -> Term s r) -> Term s r
pdecodeFieldWalkCheckpoint bytesTerm k =
  plet bytesTerm $ \bytes ->
    pguard
      ( plengthBS # bytes #== pconstant fieldWalkCheckpointBytes
          #&& pbytesAre bytes 0 "\x86\x58\x20"
          #&& pbyteAt bytes 35 #== 0x41
          #&& pbyteAt bytes 37 #== 0x43
          #&& pbyteAt bytes 41 #== 0x43
          #&& pbyteAt bytes 45 #== 0x43
          #&& pbyteAt bytes 49 #== 0x43
      )
      $ plet (pbyteAt bytes 36)
      $ \fieldIndex ->
        plet (pbe3 bytes 38) $ \total ->
          plet (pbe3 bytes 42) $ \count ->
            plet (pbe3 bytes 46) $ \next ->
              plet (pbe3 bytes 50) $ \offset ->
                -- The tx-id is 32 bytes and every scalar is at least 0 by position.
                pguard (next #<= count #&& offset #<= total)
                  $ k (FieldWalkCheckpoint (psliceBS # 3 # 32 # bytes) fieldIndex total count next offset)

-- | @encode_field_grammar_checkpoint@: 87 bytes (the commitment is a 32-byte slice of the compact view).
pencodeFieldGrammarCheckpoint :: FieldGrammarCheckpoint s -> Term s PByteString
pencodeFieldGrammarCheckpoint gc =
    pgrammarCheckpointPrefix gc.gcTxId gc.gcFieldIndex gc.gcCommitment gc.gcTotal gc.gcDeclared
      <> pconstant "\x00"
      <> pbe2
      # gc.gcNext
      <> pconstant "\x43\x00"
      <> pbe2
      # gc.gcOffset

-- | @field_grammar_checkpoint_hash@.
pfieldGrammarCheckpointHash :: FieldGrammarCheckpoint s -> Term s PByteString
pfieldGrammarCheckpointHash gc = pblake2b_256 # (pconstant grammarCheckpointDomain <> pencodeFieldGrammarCheckpoint gc)

-- | @decode_field_grammar_checkpoint@ inside a resume, as 'pdecodeFieldWalkCheckpoint' for the 87-byte form.
pdecodeFieldGrammarCheckpoint :: Term s PByteString -> (FieldGrammarCheckpoint s -> Term s r) -> Term s r
pdecodeFieldGrammarCheckpoint bytesTerm k =
  plet bytesTerm $ \bytes ->
    pguard
      ( plengthBS # bytes #== 87
          #&& pbytesAre bytes 0 "\x87\x58\x20"
          #&& pbytesAre bytes 35 "\x41"
          #&& pbytesAre bytes 37 "\x58\x20"
          #&& pbyteAt bytes 71 #== 0x43
          #&& pbyteAt bytes 75 #== 0x43
          #&& pbyteAt bytes 79 #== 0x43
          #&& pbyteAt bytes 83 #== 0x43
      )
      $ plet (pbyteAt bytes 36)
      $ \fieldIndex ->
        plet (pbe3 bytes 72) $ \total ->
          plet (pbe3 bytes 76) $ \declared ->
            plet (pbe3 bytes 80) $ \next ->
              plet (pbe3 bytes 84) $ \offset ->
                pguard (next #<= declared #&& offset #<= total)
                  $ k (FieldGrammarCheckpoint (psliceBS # 3 # 32 # bytes) fieldIndex (psliceBS # 39 # 32 # bytes) total declared next offset)

-- Opening and resuming a walk ---------------------------------------------------

{- | @walk_at_start@: the walk at item 0 of a view whose count is
authenticated. The count is bound here, so a provisional view fails whatever
the continuation reads, as the Aiken record is built in full.
-}
pwalkAtStart :: Term s PByteString -> Term s PInteger -> FieldView s -> (FieldWalkCheckpoint s -> Term s r) -> Term s r
pwalkAtStart txId fieldIndex view k = plet (pfieldItemCount view) $ \count -> k (pwalkAtStartWithCount txId fieldIndex view count)

-- | @walk_at_start_with_count@.
pwalkAtStartWithCount :: Term s PByteString -> Term s PInteger -> FieldView s -> Term s PInteger -> FieldWalkCheckpoint s
pwalkAtStartWithCount txId fieldIndex view count = FieldWalkCheckpoint txId fieldIndex view.fvTotal count 0 view.fvHeaderLen

{- | @checkpoint_is_bound_to_view@: the total and the count are the view's
(the count as the view declares it, which is what Aiken compares under either
branch), the offset is past the header, and the position is the end exactly
when the walk is complete, the arithmetic position for a fixed stride, and
otherwise a head whose item ends inside the bytes.
-}
pcheckpointIsBoundToView :: FieldView s -> FieldWalkCheckpoint s -> Term s PBool
pcheckpointIsBoundToView view wc =
  wc.wcTotal #== view.fvTotal
    #&& wc.wcItemCount #== view.fvDeclared
    #&& view.fvHeaderLen #<= wc.wcOffset
    #&& pif
      (wc.wcNext #== wc.wcItemCount)
      (wc.wcOffset #== wc.wcTotal)
      ( pif
          (0 #< view.fvStride)
          (wc.wcOffset #== view.fvHeaderLen + view.fvStride * wc.wcNext)
          (pfieldItemHeaderAt view wc.wcOffset $ \payload len -> payload + len #<= wc.wcTotal)
      )

{- | @open_field_walk@: the walked door, and the walk at item 0. A view whose
count is provisional (a variable-width field under tier 3) fails.
-}
popenFieldWalk ::
  Verified s ->
  WitnessSet s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
popenFieldWalk verified ws fieldIndexTerm carriage refs policy k =
  plet fieldIndexTerm $ \fieldIndex ->
    pfieldView AnyField Walked verified ws fieldIndex carriage refs policy $ \_ view ->
      pwalkAtStart verified.verifiedTxId fieldIndex view (k view)

{- | @resume_field_walk_from_commitment@ with @resume_field_walk@: the
checkpoint the bytes decode to, whose digest is the committed one, over this
transaction, bound to the field the resumable door opens for its index.
-}
presumeFieldWalkFromCommitment ::
  Verified s ->
  WitnessSet s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
presumeFieldWalkFromCommitment = presumeWalk AnyField

{- | @resume_body_field_walk_from_commitment@: the same through the body-only
door; the witness set is not read.
-}
presumeBodyFieldWalkFromCommitment ::
  Verified s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
presumeBodyFieldWalkFromCommitment verified = presumeWalk BodyField verified noWitnessSet

presumeWalk ::
  Half ->
  Verified s ->
  WitnessSet s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
presumeWalk half verified ws committed bytesTerm carriage refs policy k =
  plet bytesTerm $ \bytes ->
    pdecodeFieldWalkCheckpoint bytes $ \wc ->
      -- The re-encoding is the bytes, so this is `field_walk_checkpoint_hash`.
      pguard (pblake2b_256 # (pconstant checkpointDomain <> bytes) #== committed #&& wc.wcTxId #== verified.verifiedTxId) $
        pfieldView half Resumable verified ws wc.wcFieldIndex carriage refs policy $ \_ view ->
          pguard (pcheckpointIsBoundToView view wc) (k view wc)

-- Grammar certification ---------------------------------------------------------

-- | @field_grammar_is_complete@.
pfieldGrammarIsComplete :: FieldGrammarCheckpoint s -> Term s PBool
pfieldGrammarIsComplete gc = gc.gcNext #== gc.gcDeclared #&& gc.gcOffset #== gc.gcTotal

{- | @open_field_grammar_certification@: the resumable door, a view whose
count is provisional, and the grammar position at item 0.
-}
popenFieldGrammarCertification ::
  Verified s ->
  WitnessSet s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
popenFieldGrammarCertification = openGrammar AnyField

-- | @open_witness_field_grammar_certification@: the same through the witness-only door.
popenWitnessFieldGrammarCertification ::
  Verified s ->
  WitnessSet s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
popenWitnessFieldGrammarCertification = openGrammar WitnessField

openGrammar ::
  Half ->
  Verified s ->
  WitnessSet s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
openGrammar half verified ws fieldIndexTerm carriage refs policy k =
  plet fieldIndexTerm $ \fieldIndex ->
    pfieldView half Resumable verified ws fieldIndex carriage refs policy $ \commitment view ->
      plet (pprovisionalFieldItemCount view) $ \declared ->
        k view (FieldGrammarCheckpoint verified.verifiedTxId fieldIndex commitment view.fvTotal declared 0 view.fvHeaderLen)

{- | @certify_field_grammar@ (not `FieldGrammarCertification.pcertifyFieldGrammar`, which is
@field_grammar_certificate_after_batch@): at most @budget@ more item envelopes, against the
checkpoint's declared count and total. A negative budget fails; no budget or a
complete checkpoint returns it as it is, and otherwise the next index must be
below the declared count. After each item the end must be the total when the
item is the last declared one and below it otherwise; that second check is
what keeps the next index below the count, so it is checked once.
-}
pcertifyFieldGrammarBudget :: FieldView s -> FieldGrammarCheckpoint s -> Term s PInteger -> (FieldGrammarCheckpoint s -> Term s r) -> Term s r
pcertifyFieldGrammarBudget view gc budgetTerm k =
  plet budgetTerm $ \budget ->
    pguard (0 #<= budget) $
      pmatch
        ( pif
            (budget #== 0 #|| pfieldGrammarIsComplete gc)
            (pcon (PPair gc.gcNext gc.gcOffset))
            (pguard (gc.gcNext #< gc.gcDeclared) (pwalkItems view gc.gcDeclared gc.gcTotal # budget # gc.gcNext # gc.gcOffset))
        )
        $ \(PPair next offset) -> k gc {gcNext = next, gcOffset = offset}

{- | Walks @budget@ items (at least one) from an index below the declared
count, stopping after the last declared one.
-}
pwalkItems :: FieldView s -> Term s PInteger -> Term s PInteger -> Term s (PInteger :--> PInteger :--> PInteger :--> PPair PInteger PInteger)
pwalkItems view declared total = pfix $ \self -> plam $ \budget next offset ->
  pfieldItemHeaderAt view offset $ \payload len ->
    plet (payload + len) $ \end ->
      plet (next + 1) $ \reached ->
        pif
          (reached #== declared)
          (pguard (end #== total) (pcon (PPair reached end)))
          (pguard (end #< total) (pif (budget #== 1) (pcon (PPair reached end)) (self # (budget - 1) # reached # end)))

{- | @resume_field_grammar_certification_from_commitment@: the checkpoint the
bytes decode to, whose digest is the committed one; the resumable door for its
field, with a provisional count; and @grammar_checkpoint_is_bound_to_view@.
The decoder's range checks put the next index within the checkpoint's
declared count and the offset within its total, which the binding then
equates with the view's, so those two comparisons are not repeated.
-}
presumeFieldGrammarCertificationFromCommitment ::
  Verified s ->
  WitnessSet s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
presumeFieldGrammarCertificationFromCommitment verified ws committed bytesTerm carriage refs policy k =
  plet bytesTerm $ \bytes ->
    pdecodeFieldGrammarCheckpoint bytes $ \gc ->
      pguard (pblake2b_256 # (pconstant grammarCheckpointDomain <> bytes) #== committed) $
        pfieldView AnyField Resumable verified ws gc.gcFieldIndex carriage refs policy $ \commitment view ->
          plet (pprovisionalFieldItemCount view) $ \declared ->
            pguard
              ( gc.gcTxId #== verified.verifiedTxId
                  #&& gc.gcCommitment #== commitment
                  #&& gc.gcTotal #== view.fvTotal
                  #&& gc.gcDeclared #== declared
                  #&& view.fvHeaderLen #<= gc.gcOffset
                  #&& pif
                    (gc.gcNext #== declared)
                    (gc.gcOffset #== gc.gcTotal)
                    (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
              )
              (k view gc)

{- | @open_certified_field_walk_from_grammar_commitment@: a resumed grammar
position that is complete, and the semantic walk at item 0 with its count.
-}
popenCertifiedFieldWalkFromGrammarCommitment ::
  Verified s ->
  WitnessSet s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
popenCertifiedFieldWalkFromGrammarCommitment verified ws committed bytes carriage refs policy k =
  presumeFieldGrammarCertificationFromCommitment verified ws committed bytes carriage refs policy $ \view gc ->
    pguard (pfieldGrammarIsComplete gc) $
      k view (pwalkAtStartWithCount gc.gcTxId gc.gcFieldIndex view gc.gcDeclared)
