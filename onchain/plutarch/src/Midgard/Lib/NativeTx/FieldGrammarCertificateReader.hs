{- | @onchain/aiken/lib/midgard/field-grammar-certificate-v1.ak@
(@field_grammar_certificate_v1@): the field grammar certificate as a consuming
step reads it. The validator that writes it is
"Midgard.Validators.FieldGrammarCertificate"; the waypoint interval and the
asset name are in "Midgard.Lib.NativeTx.FieldGrammarCertification".

A certificate is read by position (fact S3, @docs/cross-validator-facts.md@:
a token of the policy always sits over a datum the validator computed, a
@Complete@ or @InProgress@ of seven fields).
-}
module Midgard.Lib.NativeTx.FieldGrammarCertificateReader (
  fieldGrammarWaypointBytes,
  CertifiedFieldGrammar,
  pbindCertifiedFieldGrammar,
  pcertifiedFieldGrammarAt,
  pcertifiedFieldItemCount,
  pcertifiedFieldItemExtent,
  pcertifiedFieldItemAt,
) where

import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, poutput, pquantityIn)
import Midgard.Lib.Data (pats, pconstr, pguard, (#&&))
import Midgard.Lib.NativeTx.FieldAccess.Doors (pitemsEndIn)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..), pfieldItemHeaderAt)
import Midgard.Lib.NativeTx.FieldGrammarCertification (fieldGrammarCertificateAssetName, fieldGrammarWaypointInterval)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @field_grammar_waypoint_bytes@: each waypoint is a two-byte big-endian offset.
fieldGrammarWaypointBytes :: Integer
fieldGrammarWaypointBytes = 2

{- | @CertifiedFieldGrammarV1@: a @Complete@ certificate bound to one field of
one transaction. Opaque, as in Aiken: only a binding gives one, with its
three parts bound, so nothing read from it later can fail.
-}
data CertifiedFieldGrammar s = CertifiedFieldGrammar
  { cgTotal :: Term s PInteger
  , cgItemCount :: Term s PInteger
  , cgWaypoints :: Term s PByteString
  }

{- | @bind_certified_field_grammar@: the certificate must be @Complete@
(constructor 1) and its tx-id, field index, field hash and total length must
equal the arguments.

It binds the certificate's count and waypoints to that transaction, field,
commitment and length. The caller must hold the tx-id from its thread's
anchor and the commitment and length from the view it opened itself, never
from a redeemer; then the count and the offsets are facts about the bytes the
view holds.

The certificate is read by position: fields 1 to 6 of a @Complete@ (tx id,
field index, field hash, total length, item count, waypoints), each covered
by S3 for a datum under the token. On a datum of another shape under the
token, which S3 excludes: a constructor other than 1 and a datum of fewer
than seven fields fail, a field of another kind fails where it is read, and
the owner's kind and any field after the seventh are not looked at, where
Aiken's cast refuses them.
-}
pbindCertifiedFieldGrammar ::
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  (CertifiedFieldGrammar s -> Term s r) ->
  Term s r
pbindCertifiedFieldGrammar certificate txId fieldIndex fieldHash totalTerm k =
  pconstr certificate $ \tag fields ->
    pats [1, 2, 3, 4, 5, 6] fields $ \case
      [certTxId, certFieldIndex, certFieldHash, certTotal, certCount, certWaypoints] ->
        plet totalTerm $ \total ->
          pguard
            ( tag #== 1
                #&& pasByteStr # certTxId #== txId
                #&& pasInt # certFieldIndex #== fieldIndex
                #&& pasByteStr # certFieldHash #== fieldHash
                #&& pasInt # certTotal #== total
            )
            $ plet (pasInt # certCount)
            $ \count ->
              plet (pasByteStr # certWaypoints) $ \waypoints -> k (CertifiedFieldGrammar total count waypoints)
      _ -> perror

{- | @certified_field_grammar_at@ (@field_grammar_certificate_at@, then the
binding): the reference input at the index must hold exactly one of the
certificate policy's tokens under the certificate name, and carry the
certificate as inline datum. A negative index and an index past
the inputs fail. What it binds, and what the caller must hold, is
'pbindCertifiedFieldGrammar''s.

The policy, name and quantity are checked as Aiken checks them. Aiken also
requires the input to sit at the policy's script: dropped on S3, by which
every holder of the token is at the script.

Takes the reference inputs, the index, the grammar certificate policy, then
the binding's arguments.
-}
pcertifiedFieldGrammarAt ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  (CertifiedFieldGrammar s -> Term s r) ->
  Term s r
pcertifiedFieldGrammarAt refs index policyTerm txId fieldIndex fieldHash total k =
  plet policyTerm $ \policy ->
    pinput (pindexFrom0 index refs) $ \_ output ->
      poutput output $ \_ value datum _ ->
        -- L3: `pquantityIn` walks the value after its Ada entry.
        pguard (pquantityIn # policy # pconstant fieldGrammarCertificateAssetName # value #== 1) $
          pbindCertifiedFieldGrammar (pinlineDatum datum) txId fieldIndex fieldHash total k

-- | @certified_field_item_count@: the certified item count of the bound field.
pcertifiedFieldItemCount :: CertifiedFieldGrammar s -> Term s PInteger
pcertifiedFieldItemCount certified = certified.cgItemCount

{- | @certified_field_item_extent@: the payload offset and length of an item,
from the nearest waypoint at or before it and at most fifteen item heads
more. The view must have the bound length and the index must be within the
certified count.

The waypoint is two bytes of the certificate's waypoints through a clamping
slice, as Aiken's is: a certificate short of entries reads 0 or one byte,
and the head decode at that offset decides. S3 gives a @Complete@ certificate
every entry.
-}
pcertifiedFieldItemExtent :: FieldView s -> CertifiedFieldGrammar s -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pcertifiedFieldItemExtent view certified indexTerm k =
  plet indexTerm $ \index ->
    pguard (view.fvTotal #== certified.cgTotal #&& 0 #<= index #&& index #< certified.cgItemCount) $
      plet (pquot # index # pconstant fieldGrammarWaypointInterval) $ \waypoint ->
        pfieldItemHeaderAt
          view
          ( pitemsEndIn view
              # (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (waypoint * pconstant fieldGrammarWaypointBytes) # pconstant fieldGrammarWaypointBytes # certified.cgWaypoints))
              # (index - waypoint * pconstant fieldGrammarWaypointInterval)
          )
          k

-- | @certified_field_item_at@: the payload of an item, by 'pcertifiedFieldItemExtent' and one read.
pcertifiedFieldItemAt :: FieldView s -> CertifiedFieldGrammar s -> Term s PInteger -> Term s PByteString
pcertifiedFieldItemAt view certified index =
  pcertifiedFieldItemExtent view certified index $ \offset len -> view.fvRead # offset # len
