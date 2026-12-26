{- | The decoders of
@onchain/aiken/lib/midgard/fraud-proofs/native-tx/components.ak@
(@fraud_proofs/native_tx/components@) that read an output, an address, a
versioned script and an address witness. The input decoder is
"Midgard.Lib.NativeTx.Components".

Aiken reads each of these from bytes, so every value it builds is of its kind
and nothing is left to fail when a field is read later: each decoder here makes
every check before its continuation runs, and its record holds terms computed
from the checked bytes where they are read (a caller that reads one twice binds
it). The decoders accept what Aiken's accept, which is wider than the format:
see 'pdecodeMidgardTxOutputCbor'.
-}
module Midgard.Lib.NativeTx.Components.Decode (
  -- * Addresses
  MidgardAddress (..),
  paddressData,
  pdecodeMidgardAddressBytes,

  -- * Outputs
  MidgardTxOutput (..),
  pdecodeMidgardTxOutputCbor,
  pdecodeMidgardTxOutputAddressCbor,
  pdecodeMidgardTxOutputNetworkIdCbor,
  pdecodeMidgardTxOutputNetworkIdCborMaybe,

  -- * Scripts
  VersionedScript (..),
  pversionedScriptData,
  pdecodeMidgardVersionedScriptAt,

  -- * Address witnesses
  MidgardAddressWitness (..),
  pdecodeMidgardAddressWitnessCbor,

  -- * Building Data
  pmkPairData,
) where

import Midgard.Lib.Data (pconsPair, pconstrOf, pguard, pnilPairs, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Codec.Heads (pdecodeDefiniteBytesAt, pdecodeDefiniteBytesHeadAt, pdecodeDefiniteMapHeaderAt, pdecodeUintAt)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (Constr))

-- Addresses -----------------------------------------------------------------------

{- | A @MidgardAddress@ whose payload is checked: 29 or 57 bytes at an offset
of some bytes, led by its header byte.
-}
data MidgardAddress s = MidgardAddress
  { protected :: Term s PBool
  , networkId :: Term s PInteger
  -- ^ 0 to 7
  , paymentIsScript :: Term s PBool
  , paymentHash :: Term s PByteString
  , hasStake :: Term s PBool
  , stakeIsScript :: Term s PBool
  -- ^ read only when 'hasStake'
  , stakeHash :: Term s PByteString
  -- ^ read only when 'hasStake'
  }

{- | @decode_midgard_address_payload(bytes, offset, length)@: the length is 29
or 57 and the header byte at the offset is there; with 57 bytes the address
type (the high nibble) is 0 to 3, with 29 it is 6 or 7. The low nibble is the
network id with bit 3 for @protected@. The two hashes are clamping slices, as
@slice_len@'s are: a payload that runs past the bytes is not refused here.
-}
paddressPayload :: Term s PByteString -> Term s PInteger -> Term s PInteger -> (MidgardAddress s -> Term s r) -> Term s r
paddressPayload bytes offset lenTerm k =
  plet lenTerm $ \len ->
    plet (pbyteAt bytes offset) $ \header ->
      plet (pdiv # header # 16) $ \addressType ->
        pguard (pif (len #== 57) (addressType #<= 3) (len #== 29 #&& (addressType #== 6 #|| addressType #== 7))) $
          k
            MidgardAddress
              { protected = 8 #<= pmod # header # 16
              , networkId = pmod # header # 8
              , -- Types 1, 3 and 7 of those accepted.
                paymentIsScript = pmod # addressType # 2 #== 1
              , paymentHash = psliceBS # (offset + 1) # 28 # bytes
              , hasStake = len #== 57
              , stakeIsScript = 2 #<= addressType
              , stakeHash = psliceBS # (offset + 29) # 28 # bytes
              }

-- | @decode_midgard_address_bytes@: the whole bytes are the payload.
pdecodeMidgardAddressBytes :: Term s PByteString -> (MidgardAddress s -> Term s r) -> Term s r
pdecodeMidgardAddressBytes bytes k = plet bytes $ \bytes -> paddressPayload bytes 0 (plengthBS # bytes) k

{- | The @Data@ of the @MidgardAddress@, as Aiken encodes it: what
"Midgard.Lib.LedgerOutput.Descriptor"'s @passemble@ takes.
-}
paddressData :: MidgardAddress s -> Term s PData
paddressData a =
  pconstrOf
    0
    [ pif a.protected (pconstant (Constr 1 [])) (pconstant (Constr 0 []))
    , pforgetData (pdata a.networkId)
    , credential a.paymentIsScript a.paymentHash
    , pif a.hasStake (pconstrOf 0 [credential a.stakeIsScript a.stakeHash]) (pconstant (Constr 1 []))
    ]
  where
    credential isScript hash = pforgetData $ pconstrBuiltin # pif isScript 1 0 # (pconsBuiltin # pforgetData (pdata hash) # pcon PNil)

-- Outputs ---------------------------------------------------------------------------

{- | A decoded @MidgardTxOutput@. The value's assets are the list Aiken builds,
in the order of the bytes, with each unit the policy id followed by the asset
name. The datum and the script reference are their @Option@s as @Data@.
-}
data MidgardTxOutput s = MidgardTxOutput
  { address :: MidgardAddress s
  , lovelace :: Term s PInteger
  , assets :: Term s (PBuiltinList (PBuiltinPair PData PData))
  , datumCbor :: Term s PData
  -- ^ @Option<ByteArray>@
  , scriptRef :: Term s PData
  -- ^ @Option<MidgardVersionedScript>@
  }

{- | @decode_midgard_tx_output_cbor@: a map head @a2@, @a3@ or @a4@; key @00@
and the address as @58 LL@ and its payload ('paddressPayload'); key @01@ and
the value; with three entries key @02@ and a byte string (the datum) or key
@03@ and a versioned script; with four, @02@ and the datum then @03@ and the
script; and the end of the bytes.

The value is @82@, @decode_uint_at@ for the lovelace (any width up to eight
bytes), @decode_definite_map_header_at@ for the number of policies (any
width), and per policy @58 1c@ and the 28-byte id, a map head of at least one
asset, and per asset a byte string of at most 32 bytes (any head width) and an
unsigned quantity above zero (any width).

What this does NOT refuse, as Aiken's does not, though the format (§5.5)
does: heads wider than needed (lovelace, quantities, the two map heads, an
asset name's or the datum's or script's byte-string head, a language @18 00@
or @18 03@), policies or asset names out of order or repeated (the assets come
back in the order of the bytes, duplicates included), an empty policy map.
A caller that relies on any of these must check it.
-}
pdecodeMidgardTxOutputCbor :: Term s PByteString -> (MidgardTxOutput s -> Term s r) -> Term s r
pdecodeMidgardTxOutputCbor outputTerm k =
  plet outputTerm $ \bytes ->
    plet (pbyteAt bytes 0 - 160) $ \entries ->
      pguard (2 #<= entries #&& entries #<= 4 #&& pbytesAre bytes 1 "\x00\x58") $
        plet (pbyteAt bytes 3) $ \addressLength ->
          paddressPayload bytes 4 addressLength $ \address ->
            plet (4 + addressLength) $ \valueKey ->
              pguard (pbytesAre bytes valueKey "\x01\x82") $
                pdecodeUintAt bytes (valueKey + 2) $ \afterLovelace lovelace ->
                  pdecodeDefiniteMapHeaderAt bytes afterLovelace $ \afterHeader policies ->
                    pmatch (ppolicyAssets # bytes # pconstant "" # 0 # policies # afterHeader) $ \(PPair afterValue assets) ->
                      -- Datum payload span (-1 for none) and decoded script (-1 tag for none).
                      pmatch (pextras bytes entries afterValue) $ \(PPair datumSpan scriptPair) ->
                        k
                          MidgardTxOutput
                            { address
                            , lovelace
                            , assets
                            , datumCbor =
                                pmatch datumSpan $ \(PPair payload len) ->
                                  pif
                                    (payload #< 0)
                                    (pconstant (Constr 1 []))
                                    (pconstrOf 0 [pforgetData (pdata (psliceBS # payload # len # bytes))])
                            , scriptRef =
                                pmatch scriptPair $ \(PPair tag scriptBytes) ->
                                  pif
                                    (tag #< 0)
                                    (pconstant (Constr 1 []))
                                    (pconstrOf 0 [pversionedScriptData (VersionedScript tag scriptBytes)])
                            }

{- | The entries after the value, up to the exact end: the datum's payload
offset and length (@-1@ for none, without slicing) and the decoded versioned
script (tag @-1@ for none, so a caller that reads @scriptRef@ does not decode
the script twice).
-}
pextras :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s (PPair (PPair PInteger PInteger) (PPair PInteger PByteString))
pextras bytes entries afterValue =
  plet (plengthBS # bytes) $ \end ->
    pif
      (entries #== 2)
      (pguard (afterValue #== end) (pcon (PPair noDatum noScript)))
      ( plet (pbyteAt bytes afterValue) $ \key ->
          plet (afterValue + 1) $ \at ->
            pif
              (key #== 2)
              ( pdecodeDefiniteBytesHeadAt bytes at $ \datumPayload datumLen ->
                  plet (datumPayload + datumLen) $ \afterDatum ->
                    pif
                      (entries #== 3)
                      (pguard (afterDatum #== end) (pcon (PPair (pcon (PPair datumPayload datumLen)) noScript)))
                      (pguard (entries #== 4 #&& pbyteAt bytes afterDatum #== 3) (scriptEnding bytes end (pcon (PPair datumPayload datumLen)) (afterDatum + 1)))
              )
              (pguard (key #== 3 #&& entries #== 3) (scriptEnding bytes end noDatum at))
      )
  where
    noDatum = pcon (PPair (-1) 0)
    noScript = pcon (PPair (-1) (pconstant ""))
    scriptEnding bytes end datum scriptAt =
      pmatch (pversionedScriptAt # bytes # scriptAt) $ \(PPair afterScript script) ->
        pguard (afterScript #== end) (pcon (PPair datum script))

{- | The policies of a value from an offset, Aiken's
@decode_midgard_policy_assets_at@ and @decode_midgard_asset_quantities_at@
in one loop: the policy being read, the assets left in it, the policies left,
the offset. Gives the offset after the last asset and the assets in order.
-}
ppolicyAssets :: Term s (PByteString :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PPair PInteger (PBuiltinList (PBuiltinPair PData PData)))
ppolicyAssets = phoistAcyclic $ pfix $ \self -> plam $ \bytes policy assetsLeft policiesLeft offset ->
  pif
    (0 #< assetsLeft)
    ( pdecodeDefiniteBytesAt bytes offset $ \afterName name ->
        plet name $ \name ->
          pguard (plengthBS # name #<= 32) $
            pdecodeUintAt bytes afterName $ \afterQuantity quantity ->
              pguard (0 #< quantity) $
                pmatch (self # bytes # policy # (assetsLeft - 1) # policiesLeft # afterQuantity) $ \(PPair end rest) ->
                  pcon (PPair end (pconsPair # (pmkPairData # pforgetData (pdata (policy <> name)) # pforgetData (pdata quantity)) # rest))
    )
    ( pif
        (0 #< policiesLeft)
        ( -- `decode_h28_at`: `58 1c` and a clamping slice; the map head after it is read, so it is there.
          pguard (pbytesAre bytes offset "\x58\x1c") $
            pdecodeDefiniteMapHeaderAt bytes (offset + 30) $ \afterHeader count ->
              pguard (0 #< count) $
                self # bytes # (psliceBS # (offset + 2) # 28 # bytes) # count # (policiesLeft - 1) # afterHeader
        )
        (pcon (PPair offset pnilPairs))
    )

-- | @mkPairData@, which "Midgard.Lib.Data" lacks beside 'pconsPair' (owed there).
pmkPairData :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPairData = punsafeBuiltin PLC.MkPairData

{- | Reads only the output map head (@a2@ to @a4@), key @00@ and the address
entry (@58 LL@ and its 29- or 57-byte payload), verifying that the address
bytes are present (@4 + addrLen <= length bytes@) without decoding the value,
datum or reference script.

Used by @protected_output_signer_missing/step_02@ and @network_id/step_02@:
O(1) regardless of native-asset count, and never crashes on a malformed
value/datum tail when only the address decides the step.
-}
pdecodeMidgardTxOutputAddressCbor :: Term s PByteString -> (MidgardAddress s -> Term s r) -> Term s r
pdecodeMidgardTxOutputAddressCbor outputTerm k =
  plet outputTerm $ \bytes ->
    plet (pbyteAt bytes 0) $ \tag ->
      pguard (162 #<= tag #&& tag #<= 164 #&& pbytesAre bytes 1 "\x00\x58") $
        plet (pbyteAt bytes 3) $ \addrLen ->
          pguard (4 + addrLen #<= plengthBS # bytes) $
            paddressPayload bytes 4 addrLen k

{- | @decode_midgard_tx_output_network_id_cbor@: the map head (@a2@ to @a4@),
key @00@ and the address entry, read as 'pdecodeMidgardTxOutputCbor' reads
them, and the address's network id. Nothing after the address's header byte
is read: bytes that end inside the address are accepted.
-}
pdecodeMidgardTxOutputNetworkIdCbor :: Term s (PByteString :--> PInteger)
pdecodeMidgardTxOutputNetworkIdCbor = phoistAcyclic $ plam $ \bytes ->
  plet (pbyteAt bytes 0) $ \tag ->
    pguard (162 #<= tag #&& tag #<= 164 #&& pbytesAre bytes 1 "\x00\x58") $
      paddressPayload bytes 4 (pbyteAt bytes 3) (.networkId)

{- | Total variant of 'pdecodeMidgardTxOutputNetworkIdCbor': validates the map
head (@a2@..@a4@), key @00@, address head @58 LL@, full address bytes
(@4 + addrLen <= length bytes@), and address payload length/type nibble before
returning @PJust networkId@, or @PNothing@ on any non-canonical header or
address.
-}
pdecodeMidgardTxOutputNetworkIdCborMaybe :: Term s (PByteString :--> PMaybe PInteger)
pdecodeMidgardTxOutputNetworkIdCborMaybe = phoistAcyclic $ plam $ \bytes ->
  plet (plengthBS # bytes) $ \len ->
    pif
      (33 #<= len)
      ( plet (pbyteAt bytes 0) $ \tag ->
          pif
            (162 #<= tag #&& tag #<= 164 #&& pbytesAre bytes 1 "\x00\x58")
            ( plet (pbyteAt bytes 3) $ \addrLen ->
                pif
                  (4 + addrLen #<= len)
                  ( plet (pbyteAt bytes 4) $ \hdr ->
                      plet (pdiv # hdr # 16) $ \addrType ->
                        pif
                          (pif (addrLen #== 57) (addrType #<= 3) (addrLen #== 29 #&& (addrType #== 6 #|| addrType #== 7)))
                          (pcon (PJust (pmod # hdr # 8)))
                          (pcon PNothing)
                  )
                  (pcon PNothing)
            )
            (pcon PNothing)
      )
      (pcon PNothing)

-- Scripts ---------------------------------------------------------------------------

-- | A @MidgardVersionedScript@: the language by its tag (0, 3 or 128) and the script's bytes.
data VersionedScript s = VersionedScript
  { languageTag :: Term s PInteger
  , scriptBytes :: Term s PByteString
  }

{- | @decode_midgard_versioned_script_at(bytes, offset)@: @82@, the language
tag and the script's bytes; the continuation takes the offset after them. The
tag is @00@, @03@ or @18@ and a byte that is 0, 3 or 128
(@midgard_script_language_from_tag@), so @18 00@ and @18 03@ are accepted for
0 and 3. The bytes are 'pdecodeDefiniteBytesAt''s: any head width, and a
clamping slice, so the offset after them may lie past the end; each caller
checks it or re-encodes the script.
-}
pdecodeMidgardVersionedScriptAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> VersionedScript s -> Term s r) -> Term s r
pdecodeMidgardVersionedScriptAt bytes offset k =
  pmatch (pversionedScriptAt # bytes # offset) $ \(PPair end script) ->
    pmatch script $ \(PPair tag scriptBytes) -> k end (VersionedScript tag scriptBytes)

pversionedScriptAt :: Term s (PByteString :--> PInteger :--> PPair PInteger (PPair PInteger PByteString))
pversionedScriptAt = phoistAcyclic $ plam $ \bytes offset ->
  pguard (pbyteAt bytes offset #== 0x82) $
    plet (pbyteAt bytes (offset + 1)) $ \first ->
      pmatch
        ( pif
            (first #== 0 #|| first #== 3)
            (pcon (PPair (offset + 2) first))
            ( pguard (first #== 24) $
                plet (pbyteAt bytes (offset + 2)) $ \tag ->
                  pguard (tag #== 0 #|| tag #== 3 #|| tag #== 128) (pcon (PPair (offset + 3) tag))
            )
        )
        $ \(PPair at tag) ->
          pdecodeDefiniteBytesAt bytes at $ \end scriptBytes -> pcon (PPair end (pcon (PPair tag scriptBytes)))

-- | The @Data@ of the @MidgardVersionedScript@.
pversionedScriptData :: VersionedScript s -> Term s PData
pversionedScriptData s =
  pconstrOf
    0
    [ plet s.languageTag $ \tag -> pif (tag #== 0) (pconstant (Constr 0 [])) (pif (tag #== 3) (pconstant (Constr 1 [])) (pconstant (Constr 2 [])))
    , pforgetData (pdata s.scriptBytes)
    ]

-- Address witnesses -----------------------------------------------------------------

-- | A @MidgardAddressWitness@.
data MidgardAddressWitness s = MidgardAddressWitness
  { verificationKey :: Term s PByteString
  , signature :: Term s PByteString
  }

{- | @decode_midgard_address_witness_cbor@: @82@, a 32-byte key and a 64-byte
signature, each under a byte-string head of any width, and the end of the
bytes. The heads are not held to @58 20@ and @58 40@: @82 59 0020 ...@ is
accepted, as in Aiken (§5.3 fixes the item at 101 bytes).
-}
pdecodeMidgardAddressWitnessCbor :: Term s PByteString -> (MidgardAddressWitness s -> Term s r) -> Term s r
pdecodeMidgardAddressWitnessCbor witnessTerm k =
  plet witnessTerm $ \bytes ->
    pguard (pbyteAt bytes 0 #== 0x82) $
      pdecodeDefiniteBytesAt bytes 1 $ \afterKey key ->
        plet key $ \key ->
          pdecodeDefiniteBytesAt bytes afterKey $ \end signature ->
            plet signature $ \signature ->
              pguard (plengthBS # key #== 32 #&& plengthBS # signature #== 64 #&& end #== plengthBS # bytes) $
                k (MidgardAddressWitness key signature)
