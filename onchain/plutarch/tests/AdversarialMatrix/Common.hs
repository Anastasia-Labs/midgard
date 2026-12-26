{- | Shared harness for the 54-family single-party adversarial worst-case
ExUnits & L1 tx-size matrix.

Evaluates compiled validators from 'Testing.Differential.preprodScripts' under
Cardano's Plutus V3 semantics-variant-E cost model, sums CPU and memory across
all co-executing scripts in the same L1 transaction (spend validator,
@computation_thread.mint@ / @fraud_proof.mint@, @phas.membership@ /
@mpf_chunked_verify.verify@, and any co-executing yield observer), and computes
a conservative upper bound on the Conway L1 CBOR transaction size (including
all inline redeemers, created output inline datums, and @TxIn@ / ref-input
references).
-}
module AdversarialMatrix.Common (
  ScriptRun (..),
  MatrixRow (..),
  l1MaxCpu,
  l1MaxMem,
  l1MaxTxBytes,
  scriptOf,
  estTxBytes,
  runMatrixCase,
  formatRow,
  serialise,
  blake256,
  mkBranch64Neighbors,
  mkBranch64Root,
  mkBranch64StepChunks,
  splitBy,
) where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Plutarch.Script (Script)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (evaluated, preprodScripts, units)
import Testing.Tx (Tx (..))
import Text.Printf (printf)

-- | Cardano L1 Conway per-transaction execution and size limits.
l1MaxCpu, l1MaxMem, l1MaxTxBytes :: Integer
l1MaxCpu = 10_000_000_000
l1MaxMem = 14_000_000
l1MaxTxBytes = 16_384

-- | One Plutus script invocation co-executing in the same L1 transaction.
data ScriptRun = ScriptRun
  { srTitle :: !Text
  , srParams :: ![Data]
  , srContext :: !ScriptContext
  }

-- | Measured aggregate result for one adversarial worst-case L1 transaction.
data MatrixRow = MatrixRow
  { mrFamily :: !String
  , mrScenario :: !String
  , mrDirection :: !String
  , mrTotalCpu :: !Integer
  , mrTotalMem :: !Integer
  , mrTxBytes :: !Integer
  }

scriptOf :: Text -> Script
scriptOf title =
  case Map.lookup title preprodScripts of
    Just s -> s
    Nothing -> error ("AdversarialMatrix: missing script " <> T.unpack title)

serialise :: Data -> ByteString
serialise = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

blake256 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | Conservative Conway L1 CBOR transaction size upper bound in bytes:
-- * 400 B base framing (body map, fee, validity, signatories, vkey witness, margin)
-- * 38 B per spent input and per reference input (32 B txHash + index + framing)
-- * 70 B + inline datum CBOR per created output (ref inputs do NOT serialize datums/scripts)
-- * 12 B + redeemer CBOR per script redeemer entry
estTxBytes :: Tx -> Integer
estTxBytes tx =
  400
    + 38 * toInteger (length tx.inputs + length tx.referenceInputs)
    + sum (outputBytes <$> tx.outputs)
    + sum [12 + toInteger (BS.length (serialise r)) | (_, r) <- tx.redeemers]
  where
    outputBytes (TxOut _ _ dat _) =
      70 + case dat of
        OutputDatum (Datum bd) -> toInteger (BS.length (serialise (builtinDataToData bd)))
        OutputDatumHash _ -> 36
        NoOutputDatum -> 0

formatRow :: MatrixRow -> String
formatRow r =
  printf
    "MATRIX | %-40s | %-4s | CPU=%10d (%5.1f%%) | MEM=%9d (%5.1f%%) | TX=%5d B (%5.1f%%) | %s"
    r.mrFamily
    r.mrDirection
    r.mrTotalCpu
    (fromIntegral r.mrTotalCpu / (1e8 :: Double))
    r.mrTotalMem
    (fromIntegral r.mrTotalMem / (1.4e5 :: Double))
    r.mrTxBytes
    (fromIntegral r.mrTxBytes / (163.84 :: Double))
    r.mrScenario

-- | Evaluate all co-executing scripts in one L1 transaction, assert every
-- script accepts and the aggregate CPU/MEM/txBytes stay strictly below L1 limits.
runMatrixCase :: String -> String -> String -> Tx -> [ScriptRun] -> TestTree
runMatrixCase family dir scenario tx runs =
  testCase (family <> " [" <> dir <> "] " <> scenario) $ do
    results <- mapM evalOne runs
    let totalCpu = sum (fst <$> results)
        totalMem = sum (snd <$> results)
        txBytes = estTxBytes tx
        row = MatrixRow family scenario dir totalCpu totalMem txBytes
    putStrLn (formatRow row)
    assertBool
      (family <> " [" <> dir <> "] " <> scenario <> ": CPU " <> show totalCpu <> " >= " <> show l1MaxCpu)
      (totalCpu < l1MaxCpu)
    assertBool
      (family <> " [" <> dir <> "] " <> scenario <> ": MEM " <> show totalMem <> " >= " <> show l1MaxMem)
      (totalMem < l1MaxMem)
    assertBool
      (family <> " [" <> dir <> "] " <> scenario <> ": TX " <> show txBytes <> " B >= " <> show l1MaxTxBytes)
      (txBytes < l1MaxTxBytes)
  where
    evalOne sr =
      case evaluated (scriptOf sr.srTitle) (sr.srParams <> [toData sr.srContext]) of
        (Just _, ExBudget cpu mem) -> pure (units cpu, units mem)
        (Nothing, ExBudget cpu mem) ->
          assertFailure
            ( family
                <> " ["
                <> dir
                <> "] "
                <> scenario
                <> ": script "
                <> T.unpack sr.srTitle
                <> " REJECTED (cpu="
                <> show (units cpu)
                <> ", mem="
                <> show (units mem)
                <> ")"
            )

-- Shared 64-depth Branch MPF builders -----------------------------------------

splitBy :: Int -> ByteString -> [ByteString]
splitBy n bs
  | BS.null bs = []
  | otherwise = let (h, t) = BS.splitAt n bs in h : splitBy n t

nibbleAt :: ByteString -> Int -> Int
nibbleAt bs idx =
  let b = fromIntegral (BS.index bs (idx `div` 2))
   in if even idx then b `div` 16 else b `mod` 16

merkle16 :: [ByteString] -> Int -> ByteString -> ByteString
merkle16 [s8, s4, s2, s1] branch me =
  let h0 = if testBit branch 0 then blake256 (s1 <> me) else blake256 (me <> s1)
      h1 = if testBit branch 1 then blake256 (s2 <> h0) else blake256 (h0 <> s2)
      h2 = if testBit branch 2 then blake256 (s4 <> h1) else blake256 (h1 <> s4)
   in if testBit branch 3 then blake256 (s8 <> h2) else blake256 (h2 <> s8)
merkle16 _ _ _ = error "merkle16 requires 4 sibling hashes"

-- | 64 synthetic 4-sibling layers (128 B each) for a depth-64 all-Branch MPF proof.
mkBranch64Neighbors :: Int -> [ByteString]
mkBranch64Neighbors seed =
  [ BS.concat [blake256 (BS.pack [fromIntegral seed, fromIntegral i, fromIntegral j]) | j <- [0 .. 3 :: Int]]
  | i <- [0 .. 63 :: Int]
  ]

-- | Compute the MPF root for @(keyBytes, valBytes)@ under 64 Branch steps (depth 0..63).
mkBranch64Root :: ByteString -> ByteString -> [ByteString] -> ByteString
mkBranch64Root keyBytes valBytes neighs =
  let path = blake256 keyBytes
      leafH = blake256 (BS.cons 0xff (blake256 valBytes))
      stepAt cur (idx, n128) =
        let nib = nibbleAt path idx
            sibs = [BS.take 32 (BS.drop (32 * k) n128) | k <- [0 .. 3]]
         in blake256 (BS.empty <> merkle16 sibs nib cur)
   in foldl stepAt leafH (reverse (zip [0 .. 63] neighs))

-- | Pack 64 Branch steps into 4 @MpfProofChunk@ inline datums (16 steps = ~2.1 KB each).
mkBranch64StepChunks :: [ByteString] -> [Data]
mkBranch64StepChunks neighs =
  let steps = [Constr 0 [I 0, B n] | n <- neighs]
      chunks [] = []
      chunks xs = let (h, t) = splitAt 16 xs in Constr 0 [List h] : chunks t
   in chunks steps
