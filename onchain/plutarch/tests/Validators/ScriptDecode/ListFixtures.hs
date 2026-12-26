{- | What the list staker's cases need beside "Validators.ScriptDecode.StakeFixtures":
the prover of the list class, constant types and values as Flat bits, and
the machines at a list's cons bit.
-}
module Validators.ScriptDecode.ListFixtures (
  -- * The prover
  listStepper,

  -- * Types
  tInt,
  tBytes,
  tString,
  tUnit,
  tBool,
  tList,
  tPair,
  tData,
  tG1,
  tArray,
  tValue,

  -- * Values
  V (..),
  bitsOfValue,
  zig,

  -- * Machines
  listFrame,
  listAt,
  outerFrame,
  innerFrame,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Data (pcaseList, pconstrOf, punpair)
import Midgard.Lib.ScriptDecode.Exec (Ex (..), penv, pmachineOfEx, prunTicks)
import Midgard.Lib.ScriptDecode.ListStep (plistTick, pnoDecoder)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script)
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (..))
import Unsafe.Coerce (unsafeCoerce)
import Validators.ScriptDecode.StakeFixtures (Bit, Stepper, bitsOf, bool, frame, machineAt, word)

-- The prover ------------------------------------------------------------------

-- | The representation of 'Stepper', whose constructor is not exported.
newtype ListStepper = ListStepper Script

{- | The port's segment of the list class with its decoder carried, returning
the machine and the frames above the base after it, as 'stepper' of
"Validators.ScriptDecode.StakeFixtures" does for a class that carries nothing.
That module's @stepper@ takes a tick of no part and its @Stepper@ has no
exported constructor, so this one is built here and given its type.
-}
listStepper :: Stepper
listStepper = unsafeCoerce (ListStepper script)
  where
    script = compiled $ plam $ \bytes flatStart flatLength byteLength machine reveals base fuel ->
      penv (pasByteStr # bytes) (pasInt # flatStart) (pasInt # flatLength) (pasInt # byteLength) $ \env ->
        prunTicks plistTick done pnoDecoder env machine (pasList # reveals) (pasByteStr # base) (pasInt # fuel)
    done ex = pconstrOf 0 [pmachineOfEx ex, punsafeBuiltin PLC.ListData # (pframes # ex.mem # ex.revealed)]
    pframes :: Term s (PBuiltinList PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList PData)
    pframes = pfix $ \self -> plam $ \m r ->
      pcaseList m (pcaseList r (pcon PNil) (\p rest -> punpair p $ \f _ -> pconsBuiltin # f # (self # m # rest))) $ \f rest ->
        pconsBuiltin # f # (self # rest # r)

-- Types -----------------------------------------------------------------------

tInt, tBytes, tString, tUnit, tBool, tData, tG1, tValue :: Data
tInt = Constr 0 []
tBytes = Constr 1 []
tString = Constr 2 []
tUnit = Constr 3 []
tBool = Constr 4 []
tData = Constr 7 []
tG1 = Constr 8 []
tValue = Constr 12 []

tList, tArray :: Data -> Data
tList e = Constr 5 [e]
tArray e = Constr 11 [e]

tPair :: Data -> Data -> Data
tPair a b = Constr 6 [a, b]

-- Values ----------------------------------------------------------------------

-- | A constant value as the Flat writer of @script-decode-v1.test.ak@ writes it.
data V
  = VI Integer
  | VB ByteString
  | VBool Bool
  | VUnit
  | VL [V]
  | VP V V
  | -- | A Value: currencies, each with its tokens and quantities.
    VV [(ByteString, [(ByteString, Integer)])]
  | -- | A byte string written in the given chunks, each of 1 to 255 bytes.
    VChunks [ByteString]
  | -- | Raw bits where a value goes.
    VBits [Bit]
  | -- | A byte-string filler that ends one bit past a byte boundary, then an empty chunk.
    VMisaligned

-- | @zigzag@'s inverse: the natural a Flat integer is written as.
zig :: Integer -> Integer
zig n = if n >= 0 then 2 * n else -2 * n - 1

-- | Bits written so far: their count and a difference list.
data W = W !Int ([Bit] -> [Bit])

put :: [Bit] -> W -> W
put bits (W n f) = W (n + length bits) (f . (bits <>))

{- | The bits of a value written after @before@ bits, which place the fillers
of its byte strings.
-}
bitsOfValue :: Int -> V -> [Bit]
bitsOfValue before v = let W _ f = enc v (W before id) in f []

enc :: V -> W -> W
enc v w@(W n _) = case v of
  VI i -> put (word (zig i)) w
  VB b -> put (chunks b) (put (replicate (7 - n `mod` 8) False <> [True]) w)
  VChunks cs -> put (concat [bitsOf 8 (toInteger (BS.length c)) <> concatMap (bitsOf 8 . toInteger) (BS.unpack c) | c <- cs] <> bitsOf 8 0) (put (replicate (7 - n `mod` 8) False <> [True]) w)
  VBool b -> put [b] w
  VUnit -> w
  VL vs -> put [False] (foldl (\acc x -> enc x (put [True] acc)) w vs)
  VP a b -> enc b (enc a w)
  VV cs -> enc (VL [VP (VB c) (VL [VP (VB t) (VI q) | (t, q) <- ts]) | (c, ts) <- cs]) w
  VBits bits -> put bits w
  VMisaligned -> put (replicate (8 - n `mod` 8) False <> [True] <> bitsOf 8 0) w
  where
    chunks b
      | BS.null b = bitsOf 8 0
      | otherwise =
          let (c, rest) = BS.splitAt 255 b
           in bitsOf 8 (toInteger (BS.length c)) <> concatMap (bitsOf 8 . toInteger) (BS.unpack c) <> chunks rest

-- Machines --------------------------------------------------------------------

-- | @FValueList { element, array, count, memory }@.
listFrame :: Data -> Bool -> Integer -> Integer -> Data
listFrame e array count memory = frame 10 [e, bool array, I count, I memory]

-- | A list of element type @e@ at its cons bit @cursor@, under its @FValueList@ and @below@.
listAt :: Integer -> Data -> Bool -> [Data] -> Data
listAt cursor e array below = machineAt cursor 12 0 0 False (listFrame e array 0 0 : below) (Constr 10 [e])

-- | @FAssetOuter { count, previous, invalid, total }@.
outerFrame :: Integer -> Data -> Bool -> Integer -> Data
outerFrame count previous invalid total = frame 14 [I count, previous, bool invalid, I total]

-- | @FAssetInner { currency, count, previous, invalid }@.
innerFrame :: ByteString -> Integer -> Data -> Bool -> Data
innerFrame currency count previous invalid = frame 15 [B currency, I count, previous, bool invalid]
