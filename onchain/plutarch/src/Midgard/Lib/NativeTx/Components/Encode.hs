{- | The encoders of
@onchain/aiken/lib/midgard/fraud-proofs/native-tx/components.ak@ that
"Midgard.Lib.NativeTx.Components", "Midgard.Lib.ScriptProof"
(@encode_midgard_tx_input@) and "Midgard.Lib.LedgerOutput.Descriptor"
(@encode_midgard_address@, @encode_midgard_versioned_script@) do not hold: of
an output and of an address witness.
-}
module Midgard.Lib.NativeTx.Components.Encode (
  pencodeMidgardTxOutput,
  pencodeMidgardAddressWitness,
) where

import Midgard.Lib.Data (pat, pats, pconsByte, pconstr, pconstrFields, pguard, punpair, (#&&))
import Midgard.Lib.LedgerOutput.Descriptor (pencodeMidgardAddress, pencodeMidgardVersionedScript)
import Midgard.Lib.NativeTx.Codec (pbytesHead, pcborHead, pcborUint)
import Midgard.Lib.ScriptProof (planguageTag)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @encode_midgard_tx_output@ of the @Data@ of a @MidgardTxOutput@, read by
position: @a2@, @a3@ or @a4@ by the options present; @00@ and the address
under its byte-string head ('pencodeMidgardAddress'); @01@ and the value; @02@
and the datum's bytes under their head when present; @03@ and the versioned
script when present.

The value is @82@, @cbor.serialise@ of the lovelace (at least 0, any size),
and the map of policy groups: a run of adjacent units with one policy is one
group, @58 1c@ and the policy, the map head of the run's length, and per unit
its name under its head and @cbor.serialise@ of its quantity (above 0). Every
unit is 28 to 60 bytes. Nothing is sorted or checked for order: a policy that
appears in two runs is two groups.

Appends run left-to-right so large datums or scripts are copied once and match
Aiken's 65,536-byte @appendByteString@ boundary.
-}
pencodeMidgardTxOutput :: Term s (PData :--> PByteString)
pencodeMidgardTxOutput = phoistAcyclic $ plam $ \output ->
  pats [0, 1, 2, 3] (pconstrFields output) $ \case
    [addressD, valueD, datumD, scriptD] ->
      plet (pencodeMidgardAddress # addressD) $ \address ->
        pats [0, 1] (pconstrFields valueD) $ \case
          [lovelaceD, assetsD] ->
            plet (pasInt # lovelaceD) $ \lovelace ->
              pguard (0 #<= lovelace) $
                pmatch (pgroups # (pasMap # assetsD)) $ \(PPair groupCount groups) ->
                  pconstr datumD $ \noDatum datum ->
                    pconstr scriptD $ \noScript script ->
                      -- `address` is 29 or 57 bytes, so its CBOR head is always `58 LL`.
                      plet
                        ( ( ( ( pconsByte
                                  # (164 - noDatum - noScript)
                                  # (pconsByte # 0 # (pconsByte # 88 # (pconsByte # (plengthBS # address) # address)))
                                  <> pconstant "\x01\x82"
                              )
                                <> pnat lovelace
                            )
                              <> (pcborHead # 160 # groupCount)
                          )
                            <> groups
                        )
                        $ \base ->
                          plet
                            (pif (noDatum #== 1) base ((base <> pconstant "\x02") <> pbytes (pasByteStr # pat 0 datum)))
                            $ \withDatum ->
                              pif
                                (noScript #== 1)
                                withDatum
                                ( (withDatum <> pconstant "\x03")
                                    <> pats
                                      [0, 1]
                                      (pconstrFields (pat 0 script))
                                      (\case [language, bytes] -> pencodeMidgardVersionedScript # planguageTag language # (pasByteStr # bytes); _ -> perror)
                                )
          _ -> perror
    _ -> perror

-- | @cbor.serialise@ of an integer at least 0: the head up to @2^64 - 1@, the builtin's bignum past it.
pnat :: Term s PInteger -> Term s PByteString
pnat n = pif (n #< pconstant (2 ^ (64 :: Integer))) (pcborUint # n) (pserialiseData # pforgetData (pdata n))

-- | @encode_definite_bytes@.
pbytes :: Term s PByteString -> Term s PByteString
pbytes b = plet b $ \b -> pbytesHead # (plengthBS # b) <> b

{- | @count_policy_groups@ and @encode_midgard_policy_assets_body@ in a single
pass over the list: every entry is unpacked and validated once.
-}
pgroups :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PPair PInteger PByteString)
pgroups = phoistAcyclic $ plam $ \assets ->
  pmatch assets $ \case
    PNil -> pcon (PPair 0 (pconstant ""))
    PCons first rest ->
      pmatch (pencodeAsset # first) $ \(PPair policy entry) ->
        pgroupsGo # policy # 1 # entry # rest

pgroupsGo :: Term s (PByteString :--> PInteger :--> PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PPair PInteger PByteString)
pgroupsGo = phoistAcyclic $ pfix $ \self -> plam $ \policy count entries assets ->
  pmatch assets $ \case
    PNil -> pcon (PPair 1 (pfinishGroup # policy # count # entries))
    PCons item rest ->
      pmatch (pencodeAsset # item) $ \(PPair p entry) ->
        pif
          (p #== policy)
          (self # policy # (count + 1) # (entries <> entry) # rest)
          ( pmatch (self # p # 1 # entry # rest) $ \(PPair groupCount groups) ->
              pcon (PPair (groupCount + 1) (pfinishGroup # policy # count # entries <> groups))
          )

pfinishGroup :: Term s (PByteString :--> PInteger :--> PByteString :--> PByteString)
pfinishGroup = phoistAcyclic $ plam $ \policy count entries ->
  ((pconstant "\x58\x1c" <> policy) <> (pcborHead # 160 # count)) <> entries

{- | Validates one @(unit, quantity)@ pair (unit 28 to 60 bytes, quantity > 0)
and returns its 28-byte policy and encoded @(asset_name, quantity)@ bytes.
-}
pencodeAsset :: Term s (PBuiltinPair PData PData :--> PPair PByteString PByteString)
pencodeAsset = phoistAcyclic $ plam $ \item ->
  punpair item $ \unitD quantityD ->
    plet (pasByteStr # unitD) $ \unit ->
      plet (plengthBS # unit - 28) $ \nameLen ->
        pguard (0 #<= nameLen #&& nameLen #<= 32) $
          plet (pasInt # quantityD) $ \quantity ->
            pguard (0 #< quantity) $
              plet (psliceBS # 28 # nameLen # unit) $ \name ->
                pcon
                  ( PPair
                      (psliceBS # 0 # 28 # unit)
                      ( pif
                          (nameLen #<= 23)
                          (pconsByte # (64 + nameLen) # name)
                          (pconsByte # 88 # (pconsByte # nameLen # name))
                          <> pnat quantity
                      )
                  )

{- | @encode_midgard_address_witness@: @82 58 20@, the 32-byte key, @58 40@
and the 64-byte signature; a key or signature of another length fails.
-}
pencodeMidgardAddressWitness :: Term s PByteString -> Term s PByteString -> Term s PByteString
pencodeMidgardAddressWitness keyTerm signatureTerm =
  plet keyTerm $ \key ->
    plet signatureTerm $ \signature ->
      pguard (plengthBS # key #== 32 #&& plengthBS # signature #== 64) $
        pconstant "\x82\x58\x20" <> key <> pconstant "\x58\x40" <> signature
