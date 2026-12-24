{- | The parts of @onchain/aiken/lib/midgard/native-tx-machine-walk-v1.ak@
(@native_tx_machine_walk_v1@) that the field grammar certificate reaches: the
grammar checkpoint's wire form, its hash, and the resume from a committed
digest with its binding to a freshly opened view.

A checkpoint is @87@, then @58 20 tx_id@, @41 field_index@,
@58 20 field_commitment@ and four @43@-headed three-byte scalars: total
length, declared count, next item index, next offset. The first 80 bytes, up
to the head of the next item index, are fixed by the transaction and the
view; only the last seven move as the walk advances.
-}
module Midgard.Lib.NativeTx.MachineWalk (
  pgrammarCheckpointPrefix,
  pgrammarCheckpointHash,
  presumeGrammarCheckpoint,
  pbe2,
  grammarCheckpointDomain,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pguard)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- | @grammar_checkpoint_domain@, ASCII @MidgardFieldGrammarCheckpointV1@.
grammarCheckpointDomain :: ByteString
grammarCheckpointDomain = "MidgardFieldGrammarCheckpointV1"

{- | Two big-endian bytes of a value in @[0, 65535]@. Every scalar of a
checkpoint and every waypoint is in that range: an offset is at most the
aggregate bound (32,768) and a count at most @max_field_item_count@.
-}
pbe2 :: Term s (PInteger :--> PByteString)
pbe2 = phoistAcyclic $ plam $ \x ->
  pconsBS # punsafeCoerce (pquot # x # 256) # (pconsBS # punsafeCoerce (prem # x # 256) # pconstant "")

{- | The first 80 bytes of @encode_field_grammar_checkpoint@: everything up to
the next item index, from the tx-id, field index, field commitment, total
length and declared count. A three-byte scalar below 65,536 is @00@ and its
two bytes. The encoder's range checks hold for every value given here: the
tx-id is a verified 32-byte hash, the commitment a 32-byte slice of the
compact structure, the field index 2, 5, 6 or 8, the total length the length
of a preimage within the aggregate bound with a header, the count the
header's.
-}
pgrammarCheckpointPrefix ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString
pgrammarCheckpointPrefix txId fieldIndex commitment total declared =
  pconstant "\x87\x58\x20"
    <> txId
    <> pconstant "\x41"
    <> ( pconsBS
          # punsafeCoerce fieldIndex
          # (pconstant "\x58\x20" <> commitment <> pconstant "\x43\x00" <> pbe2 # total <> pconstant "\x43\x00" <> pbe2 # declared <> pconstant "\x43")
       )

{- | @field_grammar_checkpoint_hash@ of the checkpoint with this prefix at a
next item index and offset. The walk keeps both within the declared count and
the total length, so the encoder's range checks hold.
-}
pgrammarCheckpointHash :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString
pgrammarCheckpointHash prefix next offset =
  pblake2b_256 # (pconstant grammarCheckpointDomain <> prefix <> pconstant "\x00" <> pbe2 # next <> pconstant "\x43\x00" <> pbe2 # offset)

{- | @resume_materialised_field_grammar_certification_from_commitment@'s
checks on the checkpoint, given the committed digest and the checkpoint
bytes; then the checkpoint's 80-byte prefix, next item index and offset.

Only the digest is compared. S3 (docs/cross-validator-facts.md): the
certificate token sits over a datum this validator computed, so the
committed digest is that of a checkpoint the walk wrote, and bytes of that
digest are that checkpoint. Its re-encoding is itself (87 bytes, every head
in place, every scalar in range); its tx-id, field index and commitment are
the datum's, which the caller binds to the door; its total length and count
are those of the bytes under that commitment; its offset is at least the
header's width. So @decode_field_grammar_checkpoint@ and
@grammar_checkpoint_is_bound_to_view@ cannot fail once the caller has
compared the door's commitment with the datum's field hash.
-}
presumeGrammarCheckpoint ::
  Term s PByteString ->
  Term s PByteString ->
  (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
presumeGrammarCheckpoint committed bytesTerm k =
  plet bytesTerm $ \bytes ->
    pguard (pblake2b_256 # (pconstant grammarCheckpointDomain <> bytes) #== committed) $
      k (psliceBS # 0 # 80 # bytes) (pbe3 bytes 80) (pbe3 bytes 84)

{- | Three big-endian bytes at an index, by arithmetic: about 0.92M CPU, 3,100
memory units and 36 bytes a use. The slice of `Opening.pbe3` is 23 bytes
smaller, 2,200 memory units cheaper and about 0.29M CPU dearer a use; the
landed certificate's two uses keep their form.
-}
pbe3 :: Term s PByteString -> Integer -> Term s PInteger
pbe3 bytes at = (pbyteAt bytes (pconstant at) * 256 + pbyteAt bytes (pconstant (at + 1))) * 256 + pbyteAt bytes (pconstant (at + 2))
