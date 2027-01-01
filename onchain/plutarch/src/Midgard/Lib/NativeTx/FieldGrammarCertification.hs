{- | The parts of @onchain/aiken/lib/midgard/field-grammar-certification-v1.ak@
(@field_grammar_certification_v1@) that the field grammar certificate
validator reaches, with the constants of
@onchain/aiken/lib/midgard/field-grammar-certificate-v1.ak@ it uses: one
batch of the grammar walk with its waypoints.

@field_grammar_certificate_after_batch@ walks with
@certify_field_grammar_with_waypoints@, which splits the batch at the
waypoint grid and runs @certify_field_grammar_batch@ (@native_tx_machine_walk_v1@)
on each piece. Here the whole batch is one walk over the same items with the
same reads, cut at the same grid points.
-}
module Midgard.Lib.NativeTx.FieldGrammarCertification (
  fieldGrammarWaypointInterval,
  fieldGrammarCertificateAssetName,
  pcertifyFieldGrammar,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pguard, (#&&))
import Midgard.Lib.NativeTx.FieldAccess (ProvisionalView (..), pitemsEnd)
import Midgard.Lib.NativeTx.MachineWalk (pbe2)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @field_grammar_waypoint_interval@. Each waypoint is two bytes (@field_grammar_waypoint_bytes@).
fieldGrammarWaypointInterval :: Integer
fieldGrammarWaypointInterval = 16

-- | @field_grammar_certificate_asset_name@.
fieldGrammarCertificateAssetName :: ByteString
fieldGrammarCertificateAssetName = "MIDGARD_FIELD_GRAMMAR_CERT"

{- | The walk of @field_grammar_certificate_after_batch@ from a checkpoint at
@next@ and @offset@ with @waypoints@, over @batch@ items: the function gets the
reached index and offset and the waypoints after it. The walk is complete
exactly when the reached index is the declared count.

The Aiken walk stops when the budget is spent or the checkpoint is complete,
and fails at an index that is not below the declared count; otherwise it
walks @min(batch, declared - next)@ items. After each item it requires the end
to equal the total length when the item is the last declared one, and to be
below it otherwise. The second is checked here only for the last item of the
batch: after any other item the next item's head is read at that end, which
fails unless the end is inside the bytes, whose length is the total length.
-}
pcertifyFieldGrammar ::
  ProvisionalView s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PInteger :--> PInteger :--> PByteString :--> r) ->
  Term s r
pcertifyFieldGrammar view next offset waypoints batch k =
  pif
    (0 #< batch #&& next #< view.viewDeclared)
    ( plet (view.viewDeclared - next) $ \left ->
        plet (pif (batch #< left) batch left) $ \count ->
          plet (next + count) $ \stop ->
            pmatch (pwalk # view.viewBytes # (prem # next # pconstant fieldGrammarWaypointInterval) # count # offset # waypoints) $ \(PPair reached grown) ->
              pguard (pif (stop #== view.viewDeclared) (reached #== view.viewTotal) (reached #< view.viewTotal)) $
                k # stop # reached # grown
    )
    -- Nothing to walk: only a complete checkpoint is returned.
    (pguard (next #== view.viewDeclared #&& offset #== view.viewTotal) (k # next # offset # waypoints))

{- | Walks @count@ items (at least one) from an index at @within@ items past a
grid point, appending the wrapper offset of each grid item as the walk reaches
it.
-}
pwalk :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PByteString :--> PPair PInteger PByteString)
pwalk = phoistAcyclic $ plam $ \bytes within count offset waypoints ->
  plet (pitemsEnd # bytes) $ \span ->
    plet (psegments # bytes) $ \segments ->
      pif
        (within #== 0)
        (segments # count # offset # waypoints)
        ( plet (pconstant fieldGrammarWaypointInterval - within) $ \first ->
            pif
              (count #<= first)
              (pcon (PPair (span # offset # count) waypoints))
              (segments # (count - first) # (span # offset # first) # waypoints)
        )

-- | From a grid item: whole intervals, each appending its first item's offset.
psegments :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PPair PInteger PByteString)
psegments = phoistAcyclic $ plam $ \bytes ->
  plet (pitemsEnd # bytes) $ \span ->
    pfix $ \self -> plam $ \remaining offset waypoints ->
      pif (remaining #== 0) (pcon (PPair offset waypoints)) $
        plet (waypoints <> pbe2 # offset) $ \grown ->
          pif
            (remaining #<= pconstant fieldGrammarWaypointInterval)
            (pcon (PPair (span # offset # remaining) grown))
            (self # (remaining - pconstant fieldGrammarWaypointInterval) # (span # offset # pconstant fieldGrammarWaypointInterval) # grown)
