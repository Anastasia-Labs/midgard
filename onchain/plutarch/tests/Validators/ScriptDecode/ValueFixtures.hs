{- | What the value staker's cases need beside "Validators.ScriptDecode.StakeFixtures"
and "Validators.ScriptDecode.ListFixtures": the provers of every ported
class, constant programs as Flat bits, machines at a constant's value, and a
walk that steps a machine with whichever ported class holds its control.
-}
module Validators.ScriptDecode.ValueFixtures (
  -- * Provers
  valueProver,
  termProver,
  bytesProver,

  -- * Constants
  typeBits,
  valueRun,

  -- * Machines
  constFrame,
  valueAt,
  returnAt,
  at,
  pairFirst,
  pairSecond,
  controlIndex,
  initialMachine,

  -- * Walks
  Walked (..),
  settled,
  walk,
  ticks,
  bump,
) where

import Control.Exception (SomeException, evaluate, try)
import PlutusLedgerApi.V3 (Data (..))
import System.IO.Unsafe (unsafePerformIO)
import Midgard.Lib.ScriptDecode.BytesStep (pbytesTick)
import Midgard.Lib.ScriptDecode.TermStep (ptermTick)
import Midgard.Lib.ScriptDecode.ValueStep (pvalueTick)
import Validators.ScriptDecode.ListFixtures (V, bitsOfValue, listStepper)
import Validators.ScriptDecode.StakeFixtures

-- * Provers

valueProver, termProver, bytesProver :: Stepper
valueProver = stepper pvalueTick
termProver = stepper ptermTick
bytesProver = stepper pbytesTick

-- * Constants

-- | A constant's Flat type tags (applications included), each after a cons bit.
typeBits :: [Integer] -> [Bit]
typeBits tags = concat [True : bitsOf 4 t | t <- tags] <> [False]

-- | A run whose Flat bytes are @prefix@ zero bits, the value's bits and the final padding.
valueRun :: Int -> V -> Run
valueRun prefix v = runOf (padded (replicate prefix False <> bitsOfValue prefix v))

-- * Machines

-- | @FConstant { type_hash }@.
constFrame :: Data
constFrame = frame 9 [B (bs 32 0x71)]

-- | A machine of version 1.1.0 at bit @cursor@ over these frames.
at :: Integer -> [Data] -> Data -> Data
at cursor = machineAt cursor 12 0 0 False

-- | @CValue { ty }@ at bit @cursor@ over these frames.
valueAt :: Integer -> Data -> [Data] -> Data
valueAt cursor ty frames = at cursor frames (ctl 8 [ty])

-- | @CValueReturn { summary, memory }@ at bit @cursor@ over these frames.
returnAt :: Integer -> Data -> Integer -> [Data] -> Data
returnAt cursor summary memory frames = at cursor frames (ctl 9 [summary, I memory])

-- | @FValuePairFirst { second }@ and @FValuePairSecond { first, memory }@.
pairFirst :: Data -> Data
pairFirst second = frame 12 [second]

pairSecond :: Data -> Integer -> Data
pairSecond first memory = frame 13 [first, I memory]

-- | The control's constructor index.
controlIndex :: Data -> Integer
controlIndex m = case controlOf m of
  Constr i _ -> i
  _ -> -1

-- | @initial_machine_v1@.
initialMachine :: Data
initialMachine = machineAt 0 0 0 0 False [] (Constr 0 [Constr 0 [I 0], I 0, I 0, I 0, I 1, false])

-- * Walks

{- | A value evaluated to its head, or Nothing when that fails: the test tree
is built from walks, and a port that fails a step must fail its cases, not
the building of the tree.
-}
settled :: a -> Maybe a
settled x = either (\(_ :: SomeException) -> Nothing) Just (unsafePerformIO (try (evaluate x)))
{-# NOINLINE settled #-}

-- | One segment of up to @fuel@ ticks from a machine whose stack is @frames@, all revealed.
ticks :: Stepper -> Integer -> Run -> Data -> [Data] -> (Seg, Data)
ticks prover fuel run m frames = let seg = Seg m frames emptyRoot fuel in (seg, fst (step prover run seg))

-- | The machine with its cursor one bit further.
bump :: Data -> Data
bump = \case
  Constr 0 (I c : rest) -> Constr 0 (I (c + 1) : rest)
  d -> d

-- | A walk across the ported classes: the value and list segments, and where it ended.
data Walked = Walked
  { valueSegs :: [(Seg, Data)]
  , listSegs :: [(Seg, Data)]
  , end :: Data
  }

{- | Segments of up to @fuel@ ticks from a machine whose whole stack is
@frames@, each by the prover of the class of its control (term, value, list
or bytes), each revealing the whole stack, until a control of no ported class
(a fold, Data, done or refused) or a segment that changes nothing.
-}
walk :: Integer -> Run -> Data -> [Data] -> Walked
walk fuel run = go (4000 :: Int)
  where
    go 0 m _ = Walked [] [] m
    go n m frames = case proverOf (controlIndex m) of
      Nothing -> Walked [] [] m
      Just (prover, isValue, isList) ->
        let seg = Seg m frames emptyRoot fuel
            (m', frames') = step prover run seg
            rest = go (n - 1) m' frames'
         in if mh m' == mh m
              then Walked [] [] m
              else
                rest
                  { valueSegs = [(seg, m') | isValue] <> rest.valueSegs
                  , listSegs = [(seg, m') | isList] <> rest.listSegs
                  }
    proverOf i
      | i <= 7 || i == 17 = Just (termProver, False, False)
      | i == 8 || i == 9 = Just (valueProver, True, False)
      | i >= 10 && i <= 12 = Just (listStepper, False, True)
      | i == 13 || i == 14 = Just (bytesProver, False, False)
      | otherwise = Nothing
