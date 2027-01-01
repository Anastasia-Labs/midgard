{- | The script integrity hash of
@onchain/aiken/lib/midgard/script-language-views-v1.ak@
(@midgard/script_language_views_v1@): what a transaction's
@script_integrity_hash@ must be, given the hash of its redeemers and which of
PlutusV3 and MidgardV1 it runs.
-}
module Midgard.Lib.ScriptLanguageViews (
  canonicalCostModelView,
  emptyScriptIntegrityHash,
  pexpectedScriptIntegrityHash,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (digitToInt)
import Midgard.Lib.Data (pcaseInt, pguard)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude
import PlutusTx.Builtins qualified as Builtins

{- | @canonical_cost_model_view@: the 350-entry Plutus V3 cost model as a
definite CBOR array, the view of both languages.
-}
canonicalCostModelView :: ByteString
canonicalCostModelView =
  unhex $
    "99015e1a000189b41901a401011903e818ad00011903e819ea350401192baf18201a000312591920a404193e80186419" <>
    "3e801864193e801864193e801864193e801864193e80186418641864193e8018641a000170a718201a00020782182019" <>
    "f016041a0001194a18b2000119568718201a0001643519030104021a00014f581a0001e143191c893903831906b41903" <>
    "c018391a00014f580001011903e819a7a9040219779f197053184b011a000db464196a8f0119ca3f19022e0119991019" <>
    "03e819ecb2011a00022a4718201a000144ce1820193bc318201a0001291101193371041956540a197147184a01197147" <>
    "184a0119a9151902280119aecd19021d0119843c18201a00010a9618201a00011aaa1820191c4b1820191cdf1820192d" <>
    "1a18201a00014f581a0001e143191c893903831906b41903c018391a00014f5800011a0001614219020700011a000122" <>
    "c118201a00014f581a0001e143191c893903831906b41903c018391a00014f580001011a00014f581a0001e143191c89" <>
    "3903831906b41903c018391a00014f5800011a000e94721a0003414000021a0004213c19583c041a00163cad19fc3604" <>
    "194ff30104001a00022aa818201a000189b41901a401011a00013eff182019e86a1820194eae182019600c1820195108" <>
    "182019654d182019602f18201a0290f1e70a1a032e93af1937fd0a1a0298e40b1966c40a193e801864193e8018641a00" <>
    "0eaf1f121a002a6e06061a0006be98011a0321aac7190eac121a00041699121a048e466e1922a4121a0327ec9a121a00" <>
    "1e743c18241a0031410f0c1a000dbf9e011a09f2f6d31910d318241a0004578218241a096e44021967b518241a0473ce" <>
    "e818241a13e62472011a0f23d40118481a00212c5618481a0022814619fc3b041a00032b00192076041a0013be041970" <>
    "2c183f00011a000f59d919aa6718fb00011a000187551902d61902cf00011a000187551902d61902cf00011a00018755" <>
    "1902d61902cf00011a0001a5661902a800011a00017468011a00044a391949a000011a0002bfe2189f01011a00026b37" <>
    "1922ee00011a00026e9219226d00011a0001a3e2190ce2011a00019e4919028f011a001df8bb195fc8031a000943b11a" <>
    "0003891119cf9800011a0001c7e71907a5041a000389cb0a1903e819610607011a00038a4a18201a132ed9841a017ece" <>
    "b5121a24d436c71a0402f5a818241a0005723c1947ed182d151a00035b2f1924e4011903e81a0002a0541a0002cb6e06" <>
    "1818151a000341231a00096fa11907ce196e62011903e819950f02161903e81a000176bd01010b1903e81a00043c490c" <>
    "15"
  where
    unhex (hi : lo : rest) = BS.cons (fromIntegral (16 * digitToInt hi + digitToInt lo)) (unhex rest)
    unhex _ = BS.empty

-- | @empty_script_integrity_hash@: @blake2b_256@ of CBOR null.
emptyScriptIntegrityHash :: ByteString
emptyScriptIntegrityHash = Builtins.fromBuiltin (Builtins.blake2b_256 (Builtins.toBuiltin (BS.singleton 0xf6)))

{- | @expected_script_integrity_hash@, given the hash of the redeemer witnesses
and the language bitmap: bit 0 is PlutusV3 (language 2), bit 1 MidgardV1
(language 128). No language gives the empty hash; otherwise it is the hash of
the array of the redeemer hash and the map of each language to the cost model
view. A redeemer hash that is not 32 bytes and a bitmap outside 0 to 3 fail,
for the empty bitmap too.

The view is 961 bytes and a script holds it once.
-}
pexpectedScriptIntegrityHash :: Term s PByteString -> Term s PInteger -> Term s PByteString
pexpectedScriptIntegrityHash redeemerWitnessHash languageBitmap =
  plet redeemerWitnessHash $ \redeemers ->
    pguard (plengthBS # redeemers #== 32) $
      pcaseInt
        languageBitmap
        [ pconstant emptyScriptIntegrityHash
        , hashed redeemers (pconstant "\xa1\x02" <> view)
        , hashed redeemers (pconstant "\xa1\x18\x80" <> view)
        , hashed redeemers (pconstant "\xa2\x02" <> view <> pconstant "\x18\x80" <> view)
        ]
  where
    hashed redeemers views = pblake2b_256 # (pconstant "\x82\x58\x20" <> redeemers <> views)
    view = phoistAcyclic (pconstant canonicalCostModelView)
