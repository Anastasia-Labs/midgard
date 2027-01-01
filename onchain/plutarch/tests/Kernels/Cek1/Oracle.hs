{- | The Plutus implementation as an oracle for the CEK kernel: the real
builtins and their costs under the cost model the repository pins, shared
with neither the Aiken source nor the port.

* The pinned parameters are the 350 integers of the canonical cost-model view
  ('canonicalCostModelView', the bytes Aiken's @script_language_views_v1@
  hashes), named in the order of the ledger's V3 parameter names and applied
  to plutus-core's variant-E model (protocol version 11).
* 'realBudget' runs a builtin's own runtime on constants: what the CEK
  machine charges for the call.
* 'costAt' runs the same builtin's costing function on given sizes.
* 'ledgerPayload' is the ledger's own @Data@ decoder, and 'g1Invalid',
  'g2Invalid' blst's uncompression.
-}
module Kernels.Cek1.Oracle (
  pinnedParameters,
  pinnedBuiltinCosts,
  realBudget,
  costAt,
  memoryOf,
  ledgerPayload,
  g1Invalid,
  g2Invalid,
  twoArguments,
  threeArguments,
) where

import Codec.Serialise (deserialiseOrFail, serialise)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Midgard.Lib.ScriptLanguageViews (canonicalCostModelView)
import PlutusCore (DefaultFun (..), DefaultUni, Some, ValueOf)
import PlutusCore.Builtin (BuiltinRuntime (..), BuiltinsRuntime, lookupBuiltin, toBuiltinsRuntime)
import PlutusCore.Crypto.BLS12_381.G1 qualified as G1
import PlutusCore.Crypto.BLS12_381.G2 qualified as G2
import PlutusCore.Data (Data)
import PlutusCore.Default (BuiltinSemanticsVariant (DefaultFunSemanticsVariantE))
import PlutusCore.Evaluation.Machine.BuiltinCostModel
import PlutusCore.Evaluation.Machine.CostModelInterface (applyCostModelParams)
import PlutusCore.Evaluation.Machine.CostStream (sumCostStream)
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusCore.Evaluation.Machine.ExBudgetStream (sumExBudgetStream)
import PlutusCore.Evaluation.Machine.ExBudgetingDefaults (cekCostModelForVariant)
import PlutusCore.Evaluation.Machine.ExMemoryUsage (ExMemoryUsage (..), flattenCostRose, singletonRose)
import PlutusCore.Evaluation.Machine.MachineParameters (CostModel (..))
import PlutusLedgerApi.Common (showParamName)
import PlutusLedgerApi.V3 (ParamName)
import Testing.Differential (units)
import UntypedPlutusCore.Evaluation.Machine.Cek.Internal (CekValue (VCon))

-- Parameters --------------------------------------------------------------------

-- | The integers of the view: a definite CBOR array of 350 integers.
pinnedParameters :: [Int64]
pinnedParameters = case BS.unpack canonicalCostModelView of
  0x99 : 0x01 : 0x5e : rest -> items rest
  _ -> error "the cost-model view is not an array of 350"
  where
    items [] = []
    items (b : bs) =
      let (n, rest) = argument (b `mod` 32) bs
       in (if b < 32 then fromInteger n else fromInteger (-1 - n)) : items rest
    argument info bs
      | info < 24 = (toInteger info, bs)
      | otherwise = let w = 2 ^ (fromIntegral info - 24 :: Int) in (foldl (\a x -> a * 256 + toInteger x) 0 (take w bs), drop w bs)

-- | The builtin cost model of the view: variant E with the pinned parameters.
pinnedBuiltinCosts :: BuiltinCostModel
pinnedBuiltinCosts =
  case applyCostModelParams (cekCostModelForVariant DefaultFunSemanticsVariantE) named of
    Right model -> _builtinCostModel model
    Left err -> error ("the pinned parameters do not apply: " <> show err)
  where
    names = [minBound .. maxBound :: ParamName]
    named
      | length names == length pinnedParameters = Map.fromList (zip (showParamName <$> names) pinnedParameters)
      | otherwise = error "the view and the V3 parameter names differ in number"

-- Budgets -----------------------------------------------------------------------

runtime :: BuiltinsRuntime DefaultFun (CekValue DefaultUni DefaultFun ())
runtime = toBuiltinsRuntime DefaultFunSemanticsVariantE pinnedBuiltinCosts

budget :: ExBudget -> (Integer, Integer)
budget (ExBudget cpu mem) = (units cpu, units mem)

{- | What the machine charges for a saturated call of the builtin on these
constants, under the pinned model; none if the arguments do not fit it.
-}
realBudget :: DefaultFun -> [Some (ValueOf DefaultUni)] -> Maybe (Integer, Integer)
realBudget fun = go (lookupBuiltin fun runtime) . fmap VCon
  where
    go (BuiltinExpectForce r) as = go r as
    go (BuiltinExpectArgument f) (a : as) = go (f a) as
    go (BuiltinCostedResult s _) [] = Just (budget (sumExBudgetStream s))
    go _ _ = Nothing

-- | A size as a costing function reads it.
newtype Sized = Sized Integer

instance ExMemoryUsage Sized where
  memoryUsage (Sized n) = singletonRose (fromInteger n)

-- | The memory usage of a value, as a builtin's costing reads it.
memoryOf :: ExMemoryUsage a => a -> Integer
memoryOf x = units (sumCostStream (flattenCostRose (memoryUsage x)))

{- | The builtin's costing function under the pinned model, on the given
sizes: for the builtins the kernel's tests run.
-}
costAt :: DefaultFun -> [Integer] -> (Integer, Integer)
costAt fun sizes = budget . sumExBudgetStream $ case (fun, Sized <$> sizes) of
  (AddInteger, [x, y]) -> runCostingFunTwoArguments (paramAddInteger m) x y
  (DivideInteger, [x, y]) -> runCostingFunTwoArguments (paramDivideInteger m) x y
  (QuotientInteger, [x, y]) -> runCostingFunTwoArguments (paramQuotientInteger m) x y
  (RemainderInteger, [x, y]) -> runCostingFunTwoArguments (paramRemainderInteger m) x y
  (ModInteger, [x, y]) -> runCostingFunTwoArguments (paramModInteger m) x y
  (AppendByteString, [x, y]) -> runCostingFunTwoArguments (paramAppendByteString m) x y
  (LengthOfByteString, [x]) -> runCostingFunOneArgument (paramLengthOfByteString m) x
  (AppendString, [x, y]) -> runCostingFunTwoArguments (paramAppendString m) x y
  (EqualsString, [x, y]) -> runCostingFunTwoArguments (paramEqualsString m) x y
  (EncodeUtf8, [x]) -> runCostingFunOneArgument (paramEncodeUtf8 m) x
  (DecodeUtf8, [x]) -> runCostingFunOneArgument (paramDecodeUtf8 m) x
  (IfThenElse, [x, y, z]) -> runCostingFunThreeArguments (paramIfThenElse m) x y z
  (ChooseUnit, [x, y]) -> runCostingFunTwoArguments (paramChooseUnit m) x y
  (Trace, [x, y]) -> runCostingFunTwoArguments (paramTrace m) x y
  (ChooseList, [x, y, z]) -> runCostingFunThreeArguments (paramChooseList m) x y z
  (MkCons, [x, y]) -> runCostingFunTwoArguments (paramMkCons m) x y
  (HeadList, [x]) -> runCostingFunOneArgument (paramHeadList m) x
  (NullList, [x]) -> runCostingFunOneArgument (paramNullList m) x
  (ChooseData, [a, b, c, d, e, f]) -> runCostingFunSixArguments (paramChooseData m) a b c d e f
  (ListData, [x]) -> runCostingFunOneArgument (paramListData m) x
  (EqualsData, [x, y]) -> runCostingFunTwoArguments (paramEqualsData m) x y
  (SerialiseData, [x]) -> runCostingFunOneArgument (paramSerialiseData m) x
  (Bls12_381_G1_add, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G1_add m) x y
  (Bls12_381_G1_compress, [x]) -> runCostingFunOneArgument (paramBls12_381_G1_compress m) x
  (Bls12_381_millerLoop, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_millerLoop m) x y
  (IntegerToByteString, [x, y, z]) -> runCostingFunThreeArguments (paramIntegerToByteString m) x y z
  (WriteBits, [x, y, z]) -> runCostingFunThreeArguments (paramWriteBits m) x y z
  (ReplicateByte, [x, y]) -> runCostingFunTwoArguments (paramReplicateByte m) x y
  (ShiftByteString, [x, y]) -> runCostingFunTwoArguments (paramShiftByteString m) x y
  (RotateByteString, [x, y]) -> runCostingFunTwoArguments (paramRotateByteString m) x y
  (CountSetBits, [x]) -> runCostingFunOneArgument (paramCountSetBits m) x
  _ -> error ("no costing function in the oracle for " <> show fun <> " on " <> show sizes)
  where
    m = pinnedBuiltinCosts

-- | plutus-core's evaluation of a two- or three-argument model on sizes.
twoArguments :: ModelTwoArguments -> Integer -> Integer -> Integer
twoArguments model x y = fst . budget . sumExBudgetStream $ runCostingFunTwoArguments (CostingFun model model) (Sized x) (Sized y)

threeArguments :: ModelThreeArguments -> Integer -> Integer -> Integer -> Integer
threeArguments model x y z = fst . budget . sumExBudgetStream $ runCostingFunThreeArguments (CostingFun model model) (Sized x) (Sized y) (Sized z)

-- Semantics ---------------------------------------------------------------------

{- | The ledger's decoding of a constant payload: the value whose own
serialisation the bytes are, if any, within the direct bound.
-}
ledgerPayload :: ByteString -> Maybe Data
ledgerPayload bytes
  | BS.length bytes > 9215 = Nothing
  | otherwise = case deserialiseOrFail (LBS.fromStrict bytes) of
      Right d | LBS.toStrict (serialise (d :: Data)) == bytes -> Just d
      _ -> Nothing

-- | Whether blst refuses a compressed G1 encoding.
g1Invalid :: ByteString -> Bool
g1Invalid = isLeft . G1.uncompress

-- | Whether blst refuses a compressed G2 encoding.
g2Invalid :: ByteString -> Bool
g2Invalid = isLeft . G2.uncompress
