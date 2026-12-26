{- | What the ledger-output probe tests share: the ports' arguments and
results as the probes' @Data@, expectations from the model, and a
deterministic source of inputs.
-}
module Kernels.LedgerOutput.Support (
  -- * Arguments and results
  int,
  str,
  items,
  entries,
  boolD,
  bytesD,
  maybeD,
  commitmentOf,
  commitmentD,
  controlOf,
  controlD,

  -- * Expectations
  boolData,
  optionData,
  expecting,
  hexName,

  -- * Inputs
  Gen,
  runGen,
  below,
  pick,
  bytesOf,
  mutations,
  truncations,
) where

import Data.Bits (shiftR, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Data.Word (Word64)
import Midgard.Lib.Data (pat, pconstrFields, pconstrOf, pfieldsN)
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..))
import Midgard.Lib.LedgerOutput.Value (PValueControl (..))
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (Constr))
import Testing.Probe (Want (..))

-- Arguments and results -----------------------------------------------------------

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int n xs = pasInt # pat n xs

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n xs = pasByteStr # pat n xs

items :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
items n xs = pasList # pat n xs

entries :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList (PBuiltinPair PData PData))
entries n xs = pasMap # pat n xs

boolD :: Term s PBool -> Term s PData
boolD b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

bytesD :: Term s PByteString -> Term s PData
bytesD = pB

maybeD :: PlutusType a => (Term s a -> Term s PData) -> Term s (PMaybe a) -> Term s PData
maybeD f m = pmatch m $ \case
  PJust x -> pconstrOf 0 [f x]
  PNothing -> pconstant (Constr 1 [])

-- | The descriptor a probe's typed @LedgerOutputCommitmentV1@ holds.
commitmentOf :: Term s PData -> Term s PCommitment
commitmentOf d =
  pfieldsN 16 (pconstrFields d) $ \fields _ -> case fields of
    [v, index, total, item, addr, coin, count, frontier, size, language, hash, scriptTotal, scriptItem, s1, s2, s3] ->
      pcon
        PCommitment
          { descriptorVersion = pasInt # v
          , outputIndex = pasInt # index
          , totalLength = pasInt # total
          , itemCommitment = pasByteStr # item
          , address = pasByteStr # addr
          , lovelace = pasInt # coin
          , assetCount = pasInt # count
          , assetFrontierCommitment = pasByteStr # frontier
          , cardanoValueSize = pasInt # size
          , referenceScriptLanguage = pasInt # language
          , referenceScriptHash = pasByteStr # hash
          , referenceScriptTotalLength = pasInt # scriptTotal
          , referenceScriptItemCommitment = pasByteStr # scriptItem
          , cardanoTxOut = s1
          , midgardTxOut = s2
          , cardanoSpendDatum = s3
          }
    _ -> perror

commitmentD :: Term s PCommitment -> Term s PData
commitmentD descriptor = pmatch descriptor $ \c ->
  pconstrOf
    0
    [ pI c.descriptorVersion
    , pI c.outputIndex
    , pI c.totalLength
    , pB c.itemCommitment
    , pB c.address
    , pI c.lovelace
    , pI c.assetCount
    , pB c.assetFrontierCommitment
    , pI c.cardanoValueSize
    , pI c.referenceScriptLanguage
    , pB c.referenceScriptHash
    , pI c.referenceScriptTotalLength
    , pB c.referenceScriptItemCommitment
    , c.cardanoTxOut
    , c.midgardTxOut
    , c.cardanoSpendDatum
    ]

-- | The control a probe's typed @LedgerOutputValueControlV1@ holds.
controlOf :: Term s PData -> Term s PValueControl
controlOf d =
  pfieldsN 7 (pconstrFields d) $ \fields _ -> case fields of
    [v, stageD, remaining, policy, assets, valueEntriesD, resultD] ->
      pcon
        PValueControl
          { controlVersion = v
          , stage = stageD
          , assetRemaining = remaining
          , currentPolicy = policy
          , currentAssets = assets
          , valueEntries = valueEntriesD
          , result = resultD
          }
    _ -> perror

controlD :: Term s PValueControl -> Term s PData
controlD control = pmatch control $ \c ->
  pconstrOf 0 [c.controlVersion, c.stage, c.assetRemaining, c.currentPolicy, c.currentAssets, c.valueEntries, c.result]

-- Expectations --------------------------------------------------------------------

boolData :: Bool -> Data
boolData b = Constr (if b then 1 else 0) []

optionData :: Maybe Data -> Data
optionData = maybe (Constr 1 []) (\d -> Constr 0 [d])

-- | The model's verdict as a probe expectation: a failure, or the value.
expecting :: (a -> Data) -> Maybe a -> Want
expecting f = maybe Fails (Returns . f)

hexName :: ByteString -> String
hexName b
  | BS.length b <= 24 = Char8.unpack (Base16.encode b)
  | otherwise = Char8.unpack (Base16.encode (BS.take 12 b)) <> "..(" <> show (BS.length b) <> " bytes)"

-- Inputs --------------------------------------------------------------------------

-- | A deterministic generator: SplitMix64 threaded by hand.
newtype Gen a = Gen (Word64 -> (a, Word64))

instance Functor Gen where
  fmap f (Gen g) = Gen (\s -> let (a, s') = g s in (f a, s'))

instance Applicative Gen where
  pure a = Gen (a,)
  Gen f <*> Gen g = Gen (\s -> let (h, s') = f s; (a, s'') = g s' in (h a, s''))

instance Monad Gen where
  Gen g >>= f = Gen (\s -> let (a, s') = g s; Gen h = f a in h s')

runGen :: Word64 -> Gen a -> a
runGen seed (Gen g) = fst (g seed)

next :: Gen Word64
next = Gen $ \s ->
  let s' = s + 0x9e3779b97f4a7c15
      z1 = (s' `xor` (s' `shiftR` 30)) * 0xbf58476d1ce4e5b9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
   in (z2 `xor` (z2 `shiftR` 31), s')

-- | An integer from 0 below the bound.
below :: Integer -> Gen Integer
below n = (`mod` n) . toInteger <$> next

pick :: [a] -> Gen a
pick xs = (xs !!) . fromInteger <$> below (toInteger (length xs))

bytesOf :: Int -> Gen ByteString
bytesOf n = BS.pack <$> mapM (const (fromInteger <$> below 256)) [1 .. n]

{- | One-byte changes of the bytes: at each of @count@ positions spread over
them, the byte with each of the given masks applied.
-}
mutations :: Int -> [Int] -> ByteString -> [(String, ByteString)]
mutations count masks b =
  [ ("byte " <> show i <> " xor " <> show m <> " of " <> hexName b, BS.take i b <> BS.singleton (BS.index b i `xor` fromIntegral m) <> BS.drop (i + 1) b)
  | i <- positions
  , m <- masks
  ]
  where
    n = BS.length b
    positions = if n <= count then [0 .. n - 1] else [k * n `div` count | k <- [0 .. count - 1]]

-- | The bytes cut at every length below their own.
truncations :: ByteString -> [(String, ByteString)]
truncations b = [("cut to " <> show n <> " of " <> hexName b, BS.take n b) | n <- [0 .. BS.length b - 1]]
