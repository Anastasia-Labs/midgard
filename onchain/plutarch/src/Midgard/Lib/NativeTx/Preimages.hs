{- | What a fraud-proof script reaches of
@onchain/aiken/lib/midgard/fraud-proofs/native-tx/preimages.ak@
(@fraud_proofs/native_tx/preimages@): the decoder of one field-5 (mint)
policy item, and with the two canonical head readers it uses, which are in
"Midgard.Lib.NativeTx.Codec.Heads" (@decode_canonical_bytes_at@,
@decode_canonical_map_header_at@). The field encoders and the whole-field
decoders are reached by no validator.
-}
module Midgard.Lib.NativeTx.Preimages (
  pdecodeMintPolicyItemCbor,
  pdecodeCanonicalBytesAt,
  pdecodeCanonicalMapHeaderAt,
) where

import Midgard.Lib.Data (pconsPair, pguard, pnilPairs, (#&&), (#/=), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Codec.Heads (pdecodeCanonicalBytesAt, pdecodeCanonicalIntAt, pdecodeCanonicalMapHeaderAt)
import Midgard.Lib.NativeTx.Components.Decode (pmkPairData)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @decode_mint_policy_item_cbor@: @82@, the 28-byte policy id under its
canonical byte-string head (@58 1c@; any wider canonical head or length other
than 28 fails either the length check or the map-header read after it), a
canonical map head of at least one asset, per asset a name of at most 32 bytes
under a canonical head, strictly after the one before it in byte order
(@asset_key_precedes@), and a canonical integer other than 0; and the end of
the bytes. The continuation takes the policy id and the assets as Aiken's
pairs, @(B name, I quantity)@, in order.
-}
pdecodeMintPolicyItemCbor :: Term s PByteString -> (Term s PByteString -> Term s (PBuiltinList (PBuiltinPair PData PData)) -> Term s r) -> Term s r
pdecodeMintPolicyItemCbor itemTerm k =
  plet itemTerm $ \item ->
    pguard (pbytesAre item 0 "\x82\x58\x1c") $
      pdecodeCanonicalMapHeaderAt item 31 $ \afterHeader count ->
        pguard (0 #< count) $
          pmatch (pmintAssets # item # count # afterHeader # pconstant "" # pconstant True) $ \(PPair end assets) ->
            pguard (end #== plengthBS # item) (k (psliceBS # 3 # 28 # item) assets)

{- | @decode_mint_assets_at@: the assets left, the offset, the name before
(not read for the first asset, which the flag marks). A canonical asset name
of at most 32 bytes that is followed by a quantity byte can only have head
@40@ to @57@ (0 to 23 bytes) or @58@ with length 24 to 32.
-}
pmintAssets :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PBool :--> PPair PInteger (PBuiltinList (PBuiltinPair PData PData)))
pmintAssets = phoistAcyclic $ pfix $ \self -> plam $ \item left offset previous first ->
  pif
    (0 #< left)
    ( plet (pbyteAt item offset) $ \tag ->
        pmatch
          ( pif
              (tag #< 88)
              (pguard (63 #< tag) (pcon (PPair (offset + 1) (tag - 64))))
              ( pguard (tag #== 88) $
                  plet (pbyteAt item (offset + 1)) $ \n ->
                    pguard (23 #< n #&& n #<= 32) (pcon (PPair (offset + 2) n))
              )
          )
          $ \(PPair payload len) ->
            plet (psliceBS # payload # len # item) $ \name ->
              pguard (first #|| previous #< name) $
                pdecodeCanonicalIntAt item (payload + len) $ \afterQuantity quantity ->
                  pguard (quantity #/= 0) $
                    pmatch (self # item # (left - 1) # afterQuantity # name # pconstant False) $ \(PPair end rest) ->
                      pcon (PPair end (pconsPair # (pmkPairData # pforgetData (pdata name) # pforgetData (pdata quantity)) # rest))
    )
    (pcon (PPair offset pnilPairs))
