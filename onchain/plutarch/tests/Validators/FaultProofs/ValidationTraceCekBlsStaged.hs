{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Comprehensive tests for Group 16 @bls12_381_finalVerify@ multi-hop DAG
folding and exact $F_{p^{12}}$ pairing fallback
(@fraud_proofs/validation_trace/cek_core_staged_bls_final_loop.main@):

* Compiled script size @< 14,500 B@, PV11 decodability, and @.else@ rejection;
* Direct differential check of Plutarch 'pmillerLoopFp12' + 'pfp12FinalExpAll'
  against Cardano's native UPLC @bls12_381_millerLoop@ \/ @bls12_381_finalVerify@
  across non-trivial generator, scalar-multiplied, negated, and @hashToGroup@
  points (both @True@ and @False@);
* @leftRoot == rightRoot@ 1-hop settle;
* 21-squaring DAG (2,097,152 and 4,194,304 virtual leaves) completing via
  Phase 0 + Phase 1a in 3–4 hops (@< 2B CPU@ per hop);
* 25-leaf and 38-leaf distinct pairings (both @True@ and @False@) completing
  via Phase 0 + 7-chunk Phase 1b (@Constr 2@ + 6x @Constr 4@) + 11-stage Phase 2
  (@Constr 3@ stages 0..10) strictly under @6.5B CPU@ and @7M MEM@ per hop,
  plus infinity leaves and adversarial negative tests;
* End-to-end routing through @cek_core_step_semantic_v1@ (arm 37 staged ->
  group 16, direct -> group 8) and @cek_core_settle@ (@arm_hop_counts[16] = 1@).
-}
module Validators.FaultProofs.ValidationTraceCekBlsStaged (tests) where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Kernels.VmWitness1Model qualified as VmW
import Midgard.Env (preprodTesting)
import Midgard.FaultProof.ValidationTrace.CekCoreBlsMap (vtCekCoreStagedBlsFinalLoop)
import Midgard.FaultProof.ValidationTrace.Core (phaseCek)
import Midgard.Lib.Cek.Bls (fieldPrime)
import Midgard.Lib.Cek.Builtin.Bls (
  pfinalVerify,
  pg1Neg,
  pg1Uncompress,
  pg2Uncompress,
  pmillerLoop,
 )
import Midgard.Lib.Cek.Staged.BlsFinal (
  blsGroupOrder,
  pfp12FinalExpAll,
  pfp12IsOne,
  pfp12Mul,
  pmillerLoopFp12,
 )
import Midgard.Lib.Data (pfieldsN, pnoMore)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Midgard.Scripts (compiled)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Script (Script, serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (
  Credential (ScriptCredential),
  Data (..),
  MajorProtocolVersion (MajorProtocolVersion),
  ScriptHash (..),
  ScriptPurpose (Minting, Rewarding),
  deserialiseScript,
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Testing.Differential (evaluated, preprodScripts, units)
import Testing.Tx (Tx (..), emptyTx, mintingContext, rewardingContext, spendingContext)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTraceCekCore1Model
import Validators.FaultProofs.ValidationTraceCekRestModel qualified as RestM
import Validators.FaultProofs.ValidationTraceNativeScriptsModel qualified as NsM

-- Compiled scripts & direct oracle harnesses -----------------------------------

blsStagedScript :: Script
blsStagedScript = compiled (vtCekCoreStagedBlsFinalLoop preprodTesting)
{-# NOINLINE blsStagedScript #-}

-- | Real Plutus V3 native BLS oracle: tests @e(P_a, Q_a) * e(P_b, Q_b) == 1@.
nativePairCheckScript :: Script
nativePairCheckScript = compiled $ plam $ \argsD ->
  pfieldsN 4 (pasList # argsD) $ \case
    [g1aD, g2aD, g1bD, g2bD] -> \more ->
      pnoMore more $
        plet (pmillerLoop # (pg1Uncompress # (pasByteStr # g1aD)) # (pg2Uncompress # (pasByteStr # g2aD))) $ \lhs ->
          plet (pmillerLoop # (pg1Neg # (pg1Uncompress # (pasByteStr # g1bD))) # (pg2Uncompress # (pasByteStr # g2bD))) $ \rhs ->
            pI (pif (pfinalVerify # lhs # rhs) 1 0)
    _ -> \_ -> perror
{-# NOINLINE nativePairCheckScript #-}

-- | Compiled Plutarch Fp12 oracle: tests @pfp12IsOne (pfp12FinalExpAll (mul mlA mlB))@.
fp12PairCheckScript :: Script
fp12PairCheckScript = compiled $ plam $ \argsD ->
  pfieldsN 12 (pasList # argsD) $ \case
    [x1a, y1a, x20a, x21a, y20a, y21a, x1b, y1b, x20b, x21b, y20b, y21b] -> \more ->
      pnoMore more $
        plet (pmillerLoopFp12 # (pasInt # x1a) # (pasInt # y1a) # (pasInt # x20a) # (pasInt # x21a) # (pasInt # y20a) # (pasInt # y21a)) $ \mlA ->
          plet (pmillerLoopFp12 # (pasInt # x1b) # (pasInt # y1b) # (pasInt # x20b) # (pasInt # x21b) # (pasInt # y20b) # (pasInt # y21b)) $ \mlB ->
            pI (pif (pfp12IsOne # (pfp12FinalExpAll # (pfp12Mul # mlA # mlB))) 1 0)
    _ -> \_ -> perror
{-# NOINLINE fp12PairCheckScript #-}

params2 :: [Data]
params2 = [B settleHashBS, B threadPolicyBS]

runOracleBool :: Script -> Data -> IO Bool
runOracleBool scr arg =
  case evaluated scr [arg] of
    (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData (I 1))), _) -> pure True
    (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData (I 0))), _) -> pure False
    (res, _) -> assertFailure ("oracle script failed unexpectedly: " <> show res)

assertSpendWithCaps :: Script -> String -> [Data] -> Tx -> Integer -> Integer -> Bool -> IO ()
assertSpendWithCaps scr label ps tx maxCpu maxMem expectAccept = do
  let ctx = spendingContext tx ownRefV3
      (res, ExBudget cpu mem) = evaluated scr (ps <> [toData ctx])
      accepted = case res of
        Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
        _ -> False
  if expectAccept
    then do
      assertBool ("expected accept on " <> label) accepted
      assertBool
        ("CPU cap exceeded on " <> label <> ": " <> show (units cpu) <> " > " <> show maxCpu)
        (units cpu <= maxCpu)
      assertBool
        ("MEM cap exceeded on " <> label <> ": " <> show (units mem) <> " > " <> show maxMem)
        (units mem <= maxMem)
    else assertBool ("expected reject on " <> label) (not accepted)

assertPreprod :: Text -> String -> [Data] -> Tx -> Bool -> IO ()
assertPreprod title label ps tx expectAccept =
  case Map.lookup (title <> ".spend") preprodScripts of
    Nothing -> assertFailure ("missing preprod script " <> show title)
    Just scr -> assertSpendWithCaps scr label ps tx 10_000_000_000 14_000_000 expectAccept

-- Pure-Haskell BLS12-381 & Fp12 tower reference model --------------------------

pMod :: Integer
pMod = fieldPrime

rOrder :: Integer
rOrder = blsGroupOrder

betaC, g110C, g111C, g13cC, g150C, g151C :: Integer
betaC = 0x5f19672fdf76ce51ba69c6076a0f77eaddb3a93be6f89688de17d813620a00022e01fffffffefffe
g110C = 0x1904d3bf02bb0667c231beb4202c0d1f0fd603fd3cbd5f4f7b2443d784bab9c4f67ea53d63e7813d8d0775ed92235fb8
g111C = 0xfc3e2b36c4e03288e9e902231f9fb854a14787b6c7b36fec0c8ec971f63c5f282d5ac14d6c7ec22cf78a126ddc4af3
g13cC = 0x6af0e0437ff400b6831e36d6bd17ffe48395dabc2d3435e77f76e17009241c5ee67992f72ec05f4c81084fbede3cc09
g150C = 0x5b2cfd9013a5fd8df47fa6b48b1e045f39816240c0b8fee8beadf4d8e9c0566c63a3e6e257f87329b18fae980078116
g151C = 0x144e4211384586c16bd3ad4afa99cc9170df3560e77982d0db45f3536814f0bd5871c1908bd478cd1ee605167ff82995

powMod :: Integer -> Integer -> Integer -> Integer
powMod _ 0 _ = 1
powMod b e mVal = go (b `mod` mVal) e 1
  where
    go _ 0 acc = acc
    go base k acc =
      let acc' = if odd k then (acc * base) `mod` mVal else acc
       in go ((base * base) `mod` mVal) (k `div` 2) acc'

fpSqrt :: Integer -> Integer
fpSqrt a = powMod a ((pMod + 1) `div` 4) pMod

bytesToIntBE :: ByteString -> Integer
bytesToIntBE = BS.foldl' (\acc b -> acc * 256 + toInteger b) 0

type Fp2 = (Integer, Integer)
type Fp6 = (Fp2, Fp2, Fp2)
type Fp12 = (Fp6, Fp6)

fpNeg :: Integer -> Integer
fpNeg a = if a == 0 then 0 else pMod - a

fp2AddU, fp2SubU, fp2MulU :: Fp2 -> Fp2 -> Fp2
fp2AddU (a0, a1) (b0, b1) = (a0 + b0, a1 + b1)
fp2SubU (a0, a1) (b0, b1) = (a0 - b0, a1 - b1)
fp2MulU (a0, a1) (b0, b1) =
  let aa = a0 * b0
      bb = a1 * b1
   in (aa - bb, (a0 + a1) * (b0 + b1) - aa - bb)

fp2SqrU, fp2XiU, fp2Mod, fp2Neg, fp2Conj, fp2Sqr, fp2Inv :: Fp2 -> Fp2
fp2SqrU (a0, a1) = ((a0 + a1) * (a0 - a1), (a0 + a0) * a1)
fp2XiU (a0, a1) = (a0 - a1, a0 + a1)
fp2Mod (a0, a1) = (a0 `mod` pMod, a1 `mod` pMod)
fp2Neg (a0, a1) = (fpNeg a0, fpNeg a1)
fp2Conj (a0, a1) = (a0, fpNeg a1)
fp2Sqr = fp2Mod . fp2SqrU
fp2Inv (a0, a1) =
  let norm = (a0 * a0 + a1 * a1) `mod` pMod
      invN = powMod norm (pMod - 2) pMod
   in ((a0 * invN) `mod` pMod, (negate a1 * invN) `mod` pMod)

fp2Scale :: Integer -> Fp2 -> Fp2
fp2Scale s (a0, a1) = ((s * a0) `mod` pMod, (s * a1) `mod` pMod)

fp2Mul :: Fp2 -> Fp2 -> Fp2
fp2Mul a b = fp2Mod (fp2MulU a b)

fp2Sqrt :: Fp2 -> Fp2
fp2Sqrt (a0, a1)
  | a1 == 0 =
      let s = fpSqrt a0
       in if (s * s) `mod` pMod == a0 then (s, 0) else (0, fpSqrt ((pMod - a0) `mod` pMod))
  | otherwise =
      let norm = (a0 * a0 + a1 * a1) `mod` pMod
          rt = fpSqrt norm
          half = (pMod + 1) `div` 2
          t0 = ((a0 + rt) * half) `mod` pMod
          s0 = fpSqrt t0
          t = if (s0 * s0) `mod` pMod == t0 then t0 else ((a0 - rt) * half) `mod` pMod
          y0 = fpSqrt t
          y1 = (a1 * powMod ((2 * y0) `mod` pMod) (pMod - 2) pMod) `mod` pMod
       in (y0, y1)

fp6AddU, fp6SubU, fp6MulU :: Fp6 -> Fp6 -> Fp6
fp6AddU (a0, a1, a2) (b0, b1, b2) = (fp2AddU a0 b0, fp2AddU a1 b1, fp2AddU a2 b2)
fp6SubU (a0, a1, a2) (b0, b1, b2) = (fp2SubU a0 b0, fp2SubU a1 b1, fp2SubU a2 b2)
fp6MulU (a0, a1, a2) (b0, b1, b2) =
  let t0 = fp2MulU a0 b0
      t1 = fp2MulU a1 b1
      t2 = fp2MulU a2 b2
      c0 = fp2AddU t0 (fp2XiU (fp2SubU (fp2SubU (fp2MulU (fp2AddU a1 a2) (fp2AddU b1 b2)) t1) t2))
      c1 = fp2AddU (fp2SubU (fp2SubU (fp2MulU (fp2AddU a0 a1) (fp2AddU b0 b1)) t0) t1) (fp2XiU t2)
      c2 = fp2AddU (fp2SubU (fp2SubU (fp2MulU (fp2AddU a0 a2) (fp2AddU b0 b2)) t0) t2) t1
   in (c0, c1, c2)

fp6Mul01U :: Fp6 -> Fp2 -> Fp2 -> Fp6
fp6Mul01U (a0, a1, a2) d0 d1 =
  let t0 = fp2MulU a0 d0
      t1 = fp2MulU a1 d1
      r0 = fp2AddU t0 (fp2XiU (fp2MulU a2 d1))
      r1 = fp2SubU (fp2SubU (fp2MulU (fp2AddU a0 a1) (fp2AddU d0 d1)) t0) t1
      r2 = fp2AddU t1 (fp2MulU a2 d0)
   in (r0, r1, r2)

fp6MulVU, fp6Mod, fp6Neg, fp6Inv :: Fp6 -> Fp6
fp6MulVU (a0, a1, a2) = (fp2XiU a2, a0, a1)
fp6Mod (a0, a1, a2) = (fp2Mod a0, fp2Mod a1, fp2Mod a2)
fp6Neg (a0, a1, a2) = (fp2Neg a0, fp2Neg a1, fp2Neg a2)
fp6Inv (a0, a1, a2) =
  let t0 = fp2Mod (fp2SubU (fp2SqrU a0) (fp2XiU (fp2MulU a1 a2)))
      t1 = fp2Mod (fp2SubU (fp2XiU (fp2SqrU a2)) (fp2MulU a0 a1))
      t2 = fp2Mod (fp2SubU (fp2SqrU a1) (fp2MulU a0 a2))
      denom = fp2Mod (fp2AddU (fp2MulU a0 t0) (fp2XiU (fp2AddU (fp2MulU a2 t1) (fp2MulU a1 t2))))
      dInv = fp2Inv denom
   in (fp2Mul t0 dInv, fp2Mul t1 dInv, fp2Mul t2 dInv)

fp12OneM :: Fp12
fp12OneM = (((1, 0), (0, 0), (0, 0)), ((0, 0), (0, 0), (0, 0)))

fp12ConjM, fp12SqrM, fp12InvM, fp12CycSqrM, fp12Frob1M, fp12Frob2M, fp12PowXHalf0M :: Fp12 -> Fp12
fp12ConjM (a, b) = (a, fp6Neg b)
fp12SqrM (a0, a1) =
  let ab = fp6MulU a0 a1
      sq = fp6MulU (fp6AddU a0 a1) (fp6AddU a0 (fp6MulVU a1))
   in (fp6Mod (fp6SubU (fp6SubU sq ab) (fp6MulVU ab)), fp6Mod (fp6AddU ab ab))
fp12InvM (a0, a1) =
  let t = fp6Mod (fp6SubU (fp6MulU a0 a0) (fp6MulVU (fp6MulU a1 a1)))
      tInv = fp6Inv t
   in (fp6Mod (fp6MulU a0 tInv), fp6Neg (fp6Mod (fp6MulU a1 tInv)))
fp12CycSqrM ((a0, a1, a2), (b0, b1, b2)) =
  let fp4 a b =
        let t0 = fp2SqrU a
            t1 = fp2SqrU b
         in (fp2AddU t0 (fp2XiU t1), fp2SubU (fp2SubU (fp2SqrU (fp2AddU a b)) t0) t1)
      (t00, t01) = fp4 a0 b1
      (t10, t11) = fp4 b0 a2
      (t20, t21) = fp4 a1 b2
      triSub (x0, x1) (o0, o1) = ((3 * x0 - 2 * o0) `mod` pMod, (3 * x1 - 2 * o1) `mod` pMod)
      triAdd (x0, x1) (o0, o1) = ((3 * x0 + 2 * o0) `mod` pMod, (3 * x1 + 2 * o1) `mod` pMod)
   in ( (triSub t00 a0, triSub t10 a1, triSub t20 a2)
      , (triAdd (fp2XiU t21) b0, triAdd t01 b1, triAdd t11 b2)
      )
fp12Frob1M ((a0, a1, a2), (b0, b1, b2)) =
  let s12 = pMod - betaC - 1
      (c0, c1) = fp2Conj a1
      ca1 = ((negate c1 * s12) `mod` pMod, (c0 * s12) `mod` pMod)
   in ( (fp2Conj a0, ca1, fp2Scale (pMod - betaC) (fp2Conj a2))
      , (fp2Mul (fp2Conj b0) (g110C, g111C), fp2Scale g13cC (fp2XiU (fp2Conj b1)), fp2Mul (fp2Conj b2) (g150C, g151C))
      )
fp12Frob2M ((a0, a1, a2), (b0, b1, b2)) =
  ( (a0, fp2Scale betaC a1, fp2Scale (pMod - betaC - 1) a2)
  , (fp2Scale (betaC + 1) b0, fp2Neg b1, fp2Scale (pMod - betaC) b2)
  )
fp12PowXHalf0M f =
  let cycN 0 x = x
      cycN n x = cycN (n - 1) (fp12CycSqrM x)
      step acc n = fp12MulM (cycN n acc) f
   in cycN (16 :: Int) (foldl step f [1, 2, 3, 9 :: Int])

fp12PowXHalf1M :: Fp12 -> Fp12 -> Fp12
fp12PowXHalf1M base mid =
  let cycN 0 x = x
      cycN n x = cycN (n - 1) (fp12CycSqrM x)
   in fp12ConjM (cycN (16 :: Int) (fp12MulM (cycN (16 :: Int) mid) base))

projToData :: (Fp2, Fp2, Fp2) -> Data
projToData ((x0, x1), (y0, y1), (z0, z1)) = List (map I [x0, x1, y0, y1, z0, z1])

fp12MulM :: Fp12 -> Fp12 -> Fp12
fp12MulM (a0, a1) (b0, b1) =
  let t0 = fp6MulU a0 b0
      t1 = fp6MulU a1 b1
      t01 = fp6MulU (fp6AddU a0 a1) (fp6AddU b0 b1)
   in (fp6Mod (fp6AddU t0 (fp6MulVU t1)), fp6Mod (fp6SubU (fp6SubU t01 t0) t1))

fp12MulBy014M :: Fp12 -> Fp2 -> Fp2 -> Fp2 -> Fp12
fp12MulBy014M (a0, a1@(a10, a11, a12)) d0 d1 d4 =
  let aa = fp6Mul01U a0 d0 d1
      bb = (fp2XiU (fp2MulU a12 d4), fp2MulU a10 d4, fp2MulU a11 d4)
      cc = fp6Mul01U (fp6AddU a0 a1) d0 (fp2AddU d1 d4)
   in (fp6Mod (fp6AddU aa (fp6MulVU bb)), fp6Mod (fp6SubU (fp6SubU cc aa) bb))

fp12ToData :: Fp12 -> Data
fp12ToData (((a00, a01), (a10, a11), (a20, a21)), ((b00, b01), (b10, b11), (b20, b21))) =
  List (map I [a00, a01, a10, a11, a20, a21, b00, b01, b10, b11, b20, b21])

doubleLineM :: (Fp2, Fp2, Fp2) -> Integer -> Integer -> ((Fp2, Fp2, Fp2), (Fp2, Fp2, Fp2))
doubleLineM (x, y, z) px3 negPy =
  let a = fp2Mul x y
      b = fp2Sqr y
      c@(c0, c1) = fp2Sqr z
      e@(e0, e1) = fp2Mod (12 * (c0 - c1), 12 * (c0 + c1))
      f = (3 * e0, 3 * e1)
      g = fp2Mod (fp2AddU b f)
      h = fp2Mod (fp2SubU (fp2SubU (fp2SqrU (fp2AddU y z)) b) c)
      j = fp2Sqr x
      (e20, e21) = fp2SqrU e
      (u0, u1) = fp2MulU a (fp2SubU b f)
      x3 = fp2Mod (u0 + u0, u1 + u1)
      (g0, g1) = fp2SqrU g
      y3 = fp2Mod (g0 - 12 * e20, g1 - 12 * e21)
      (v0, v1) = fp2MulU b h
      z3 = fp2Mod (4 * v0, 4 * v1)
   in ((x3, y3, z3), (fp2Mod (fp2SubU e b), fp2Scale px3 j, fp2Scale negPy h))

addLineM :: (Fp2, Fp2, Fp2) -> Fp2 -> Fp2 -> Integer -> Integer -> ((Fp2, Fp2, Fp2), (Fp2, Fp2, Fp2))
addLineM (x1, y1, z1) qx qy px negPy =
  let theta = fp2Mod (fp2SubU y1 (fp2MulU qy z1))
      lam = fp2Mod (fp2SubU x1 (fp2MulU qx z1))
      t2 = fp2Sqr theta
      l2 = fp2Sqr lam
      l3 = fp2Mul l2 lam
      x1l2 = fp2Mul x1 l2
      a = fp2Mod (fp2SubU (fp2AddU (fp2MulU t2 z1) l3) (fp2AddU x1l2 x1l2))
      x3 = fp2Mul lam a
      y3 = fp2Mod (fp2SubU (fp2MulU theta (fp2SubU x1l2 a)) (fp2MulU l3 y1))
      z3 = fp2Mul l3 z1
   in ((x3, y3, z3), (fp2Mod (fp2SubU (fp2MulU qy lam) (fp2MulU qx theta)), fp2Scale px theta, fp2Scale negPy lam))

millerChunksM :: Integer -> Integer -> Fp2 -> Fp2 -> ([((Fp2, Fp2, Fp2), Fp12)], Fp12)
millerChunksM px py qx qy =
  let px3 = (3 * px) `mod` pMod
      negPy = fpNeg py
      dblN 0 st = st
      dblN n (t, f) =
        let (t', (d0, d1, d4)) = doubleLineM t px3 negPy
         in dblN (n - 1) (t', fp12MulBy014M (fp12SqrM f) d0 d1 d4)
      step st n =
        let (t1, f1) = dblN n st
            (t2, (d0, d1, d4)) = addLineM t1 qx qy px negPy
         in (t2, fp12MulBy014M f1 d0 d1 d4)
      c0 = foldl step ((qx, qy, (1, 0)), fp12OneM) [1, 2, 3 :: Int]
      c1 = step c0 9
      c2 = dblN (11 :: Int) c1
      c3 = dblN (11 :: Int) c2
      c4 = step c3 10
      c5 = dblN (8 :: Int) c4
      (_, fOut) = dblN (8 :: Int) c5
   in ([c0, c1, c2, c3, c4, c5], fp12ConjM fOut)

finalExpStagesM :: Fp12 -> [(Fp12, [Fp12])]
finalExpStagesM f0 =
  let f1 = fp12MulM (fp12ConjM f0) (fp12InvM f0)
      fe = fp12MulM (fp12Frob2M f1) f1
      m1 = fp12PowXHalf0M fe
      t2 = fp12MulM (fp12PowXHalf1M fe m1) (fp12ConjM fe)
      m2 = fp12PowXHalf0M t2
      t4 = fp12MulM (fp12PowXHalf1M t2 m2) (fp12ConjM t2)
      m3 = fp12PowXHalf0M t4
      t6 = fp12MulM (fp12PowXHalf1M t4 m3) (fp12Frob1M t4)
      m4 = fp12PowXHalf0M t6
      t7 = fp12PowXHalf1M t6 m4
      m5 = fp12PowXHalf0M t7
   in [ (fe, [fe])
      , (m1, [fe])
      , (t2, [fe])
      , (m2, [fe, t2])
      , (t4, [fe])
      , (m3, [fe, t4])
      , (t6, [fe, t6])
      , (m4, [fe, t6])
      , (t7, [fe, t6])
      , (m5, [fe, t6, t7])
      ]

-- BLS point & expression builders ----------------------------------------------

g1GenBS, g2GenBS, g1InfBS, g2InfBS :: ByteString
g1GenBS = hexBS "97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb"
g2GenBS = hexBS "93e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc51051c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8"
g1InfBS = BS.cons 0xc0 (BS.replicate 47 0)
g2InfBS = BS.cons 0xc0 (BS.replicate 95 0)

g1GenEl :: Builtins.BuiltinBLS12_381_G1_Element
g1GenEl = Builtins.bls12_381_G1_uncompress (Builtins.toBuiltin g1GenBS)

g2GenEl :: Builtins.BuiltinBLS12_381_G2_Element
g2GenEl = Builtins.bls12_381_G2_uncompress (Builtins.toBuiltin g2GenBS)

g1CompressBS :: Builtins.BuiltinBLS12_381_G1_Element -> ByteString
g1CompressBS = Builtins.fromBuiltin . Builtins.bls12_381_G1_compress

g2CompressBS :: Builtins.BuiltinBLS12_381_G2_Element -> ByteString
g2CompressBS = Builtins.fromBuiltin . Builtins.bls12_381_G2_compress

g1MulBS :: Integer -> ByteString
g1MulBS k = g1CompressBS (Builtins.bls12_381_G1_scalarMul k g1GenEl)

g2MulBS :: Integer -> ByteString
g2MulBS k = g2CompressBS (Builtins.bls12_381_G2_scalarMul k g2GenEl)

g1ScaleBS :: Integer -> ByteString -> ByteString
g1ScaleBS c bs = g1CompressBS (Builtins.bls12_381_G1_scalarMul c (Builtins.bls12_381_G1_uncompress (Builtins.toBuiltin bs)))

decodeG1Affine :: ByteString -> Maybe (Integer, Integer)
decodeG1Affine bs =
  let b0 = BS.index bs 0
   in if b0 >= 0xc0
        then Nothing
        else
          let x = bytesToIntBE (BS.cons (b0 .&. 0x1f) (BS.drop 1 bs))
              sign = b0 >= 0xa0
              y0 = fpSqrt ((x * x * x + 4) `mod` pMod)
              y = if (pMod < y0 + y0) == sign then y0 else fpNeg y0
           in Just (x, y)

decodeG2Affine :: ByteString -> Maybe (Fp2, Fp2)
decodeG2Affine bs =
  let b0 = BS.index bs 0
   in if b0 >= 0xc0
        then Nothing
        else
          let x1 = bytesToIntBE (BS.cons (b0 .&. 0x1f) (BS.take 47 (BS.drop 1 bs)))
              x0 = bytesToIntBE (BS.drop 48 bs)
              sign = b0 >= 0xa0
              x = (x0, x1)
              rhs = fp2Mod (fp2AddU (fp2MulU (fp2Sqr x) x) (4, 4))
              y0@(r0, r1) = fp2Sqrt rhs
              isLarge (u0, u1) = if u1 == 0 then pMod < u0 + u0 else pMod < u1 + u1
              y = if isLarge y0 == sign then (r0, r1) else fp2Neg y0
           in Just (x, y)

g1ConstRoot :: ByteString -> ByteString
g1ConstRoot bs =
  let s = bytesSum 48 (flatRootModel bs)
   in constantHash (chunkRootModel "\x9f\x09\xff") (sumRoot s) (sumCbor s) (sumRoot s) 18

g2ConstRoot :: ByteString -> ByteString
g2ConstRoot bs =
  let s = bytesSum 96 (flatRootModel bs)
   in constantHash (chunkRootModel "\x9f\x0a\xff") (sumRoot s) (sumCbor s) (sumRoot s) 36

blsExprHash :: Integer -> ByteString -> ByteString -> ByteString
blsExprHash tag l r = blake ("MidgardCekBlsExpressionV1\x83" <> cborUint tag <> cborItem l <> cborItem r)

blsMlValH :: ByteString -> ByteString
blsMlValH e = valueHash ("\x82\x05" <> cborItem e)

leafHash :: ByteString -> ByteString -> ByteString
leafHash g1 g2 = blsExprHash 0 (g1ConstRoot g1) (g2ConstRoot g2)

mulHash :: ByteString -> ByteString -> ByteString
mulHash = blsExprHash 1

buildSquareChain :: Int -> ByteString -> (ByteString, [(ByteString, ByteString, ByteString)])
buildSquareChain 0 base = (base, [])
buildSquareChain n base =
  let (prev, rest) = buildSquareChain (n - 1) base
      cur = mulHash prev prev
   in (cur, (cur, prev, prev) : rest)

buildProductTree :: [ByteString] -> (ByteString, [(ByteString, ByteString, ByteString)])
buildProductTree [] = error "buildProductTree: empty"
buildProductTree [x] = (x, [])
buildProductTree xs =
  let mid = length xs `div` 2
      (lR, lExps) = buildProductTree (take mid xs)
      (rR, rExps) = buildProductTree (drop mid xs)
      cur = mulHash lR rR
   in (cur, (cur, lR, rR) : lExps <> rExps)

groupsOf :: Int -> [a] -> [[a]]
groupsOf _ [] = []
groupsOf n xs = take n xs : groupsOf n (drop n xs)

type Frontier = Map.Map ByteString Integer

initFrontierM :: ByteString -> ByteString -> Frontier
initFrontierM lr rr
  | lr == rr = Map.empty
  | otherwise = Map.fromList [(lr, 1), (rr, rOrder - 1)]

applyExpM :: Frontier -> (ByteString, ByteString, ByteString) -> Frontier
applyExpM fr (h, a, b) =
  case Map.lookup h fr of
    Nothing -> error "applyExpM: hash not in frontier"
    Just c ->
      let addCoeff k m0 =
            case Map.lookup k m0 of
              Nothing -> Map.insert k c m0
              Just c0 ->
                let c' = (c0 + c) `mod` rOrder
                 in if c' == 0 then Map.delete k m0 else Map.insert k c' m0
       in addCoeff b (addCoeff a (Map.delete h fr))

frontierToData :: Frontier -> Data
frontierToData fr = List [Constr 0 [B h, I c] | (h, c) <- Map.toAscList fr]

hopAct :: Integer -> Data -> Integer -> Data -> Data
hopAct outIdx wit end hop = continueRed (Constr 0 [I 0, I outIdx, wit, I end, hop])

mkStagedFixture :: ByteString -> ByteString -> Bool -> (Data, Data, Data, ByteString)
mkStagedFixture lr rr expectedRes =
  let (aR, aC) = argsRoot [blsMlValH lr, blsMlValH rr]
      pre = machineStateD 3 0 (builtinValH 70 0 aC aR) emptyEnvRootM emptyContRootM 0 100 100
      post = machineStateD 1 0 (inlineConstRoot TBool (boolD expectedRes)) emptyEnvRootM emptyContRootM 0 (100 + 333849714) 101
      wit = Constr 37 [B lr, B rr, Constr 2 [], Constr 2 [], boolV expectedRes]
      witH = blake (serialiseD wit)
   in (pre, post, wit, witH)

mkBound :: Data -> Data -> ByteString -> Integer -> Data -> Data
mkBound pre post witH = coreBoundD pre post witH 16 37

-- Multi-hop execution runners --------------------------------------------------

-- | Run Phase 0 (DAG fold) + Phase 1a (Native BLS finish) and assert every hop.
runDagAndNative ::
  String ->
  ByteString ->
  ByteString ->
  [(ByteString, ByteString, ByteString)] ->
  Map.Map ByteString (ByteString, ByteString) ->
  Bool ->
  Integer ->
  IO ()
runDagAndNative label lr rr exps leafMap expectedRes maxCpu = do
  let (pre, post, wit, witH) = mkStagedFixture lr rr expectedRes
      b0 = mkBound pre post witH 0 (Constr 0 [])
      bDone = mkBound pre post witH 1 (Constr 0 [])
      goDag cur inB fr [] = pure (cur, inB, fr)
      goDag cur inB fr (batch : rest) = do
        let fr' = foldl applyExpM fr batch
            hop = Constr 0 [List [Constr 0 [B h, B a, B b] | (h, a, b) <- batch]]
            nextCur = cur + 1
        if Map.null fr'
          then do
            let tx = mkCoreTx [] settleHash inB bDone (hopAct 0 wit nextCur hop)
            assertSpendWithCaps blsStagedScript (label <> " dag-settle@" <> show cur) params2 tx maxCpu 14_000_000 True
            pure (nextCur, bDone, fr')
          else do
            let nextB = mkBound pre post witH 0 (loopFactsD (Constr 0 []) nextCur (Constr 0 [frontierToData fr']))
                tx = mkCoreTx [] inHash inB nextB (hopAct 0 wit nextCur hop)
            assertSpendWithCaps blsStagedScript (label <> " dag@" <> show cur) params2 tx maxCpu 14_000_000 True
            goDag nextCur nextB fr' rest
  (cur1, b1, fr1) <- goDag 0 b0 (initFrontierM lr rr) (groupsOf 16 exps)
  if Map.null fr1 && not (null exps)
    then pure ()
    else do
      let leavesD = List [let (g1, g2) = leafMap Map.! h in Constr 0 [B g1, B g2] | (h, _) <- Map.toAscList fr1]
          tx = mkCoreTx [] settleHash b1 bDone (hopAct 0 wit (cur1 + 1) (Constr 1 [leavesD]))
      assertSpendWithCaps blsStagedScript (label <> " native-finish") params2 tx maxCpu 14_000_000 True

-- | Run Phase 0 + 7-chunk Phase 1b (Constr 2 + 6x Constr 4) + 11-stage Phase 2 (Constr 3).
runFp12Pipeline ::
  String ->
  ByteString ->
  ByteString ->
  [(ByteString, ByteString, ByteString)] ->
  Map.Map ByteString (ByteString, ByteString) ->
  Bool ->
  Integer ->
  Integer ->
  IO ()
runFp12Pipeline label lr rr exps leafMap expectedRes maxCpu maxMem = do
  let (pre, post, wit, witH) = mkStagedFixture lr rr expectedRes
      b0 = mkBound pre post witH 0 (Constr 0 [])
      bDone = mkBound pre post witH 1 (Constr 0 [])
      goDag cur inB fr [] = pure (cur, inB, fr)
      goDag cur inB fr (batch : rest) = do
        let fr' = foldl applyExpM fr batch
            hop = Constr 0 [List [Constr 0 [B h, B a, B b] | (h, a, b) <- batch]]
            nextCur = cur + 1
            nextB = mkBound pre post witH 0 (loopFactsD (Constr 0 []) nextCur (Constr 0 [frontierToData fr']))
            tx = mkCoreTx [] inHash inB nextB (hopAct 0 wit nextCur hop)
        assertSpendWithCaps blsStagedScript (label <> " dag@" <> show cur) params2 tx maxCpu maxMem True
        goDag nextCur nextB fr' rest
  (cur1, b1, fr1) <- goDag 0 b0 (initFrontierM lr rr) (groupsOf 16 exps)
  let goMiller cur inB acc [] = pure (cur, inB, acc)
      goMiller cur inB acc ((h, c) : rest) = do
        let (g1, g2) = leafMap Map.! h
            g1Scaled = g1ScaleBS c g1
            restD = List [Constr 0 [B rh, I rc] | (rh, rc) <- rest]
        case (decodeG1Affine g1Scaled, decodeG2Affine g2) of
          (Just (x1, y1Val), Just (qx@(x20Val, x21Val), qy@(y20Val, y21Val))) -> do
            let (mids, ml) = millerChunksM x1 y1Val qx qy
                (t0, f0) = case mids of (m0 : _) -> m0; [] -> error "mids: empty"
                mkMid sub (tM, fM) = Constr 0 [I sub, projToData tM, fp12ToData fM, I x1, I y1Val, I x20Val, I x21Val, I y20Val, I y21Val]
                hop0 = Constr 2 [B g1, B g2, I y1Val, I y20Val, I y21Val]
                curAfter0 = cur + 1
                bAfter0 = mkBound pre post witH 0 (loopFactsD (Constr 0 []) curAfter0 (Constr 1 [restD, fp12ToData acc, mkMid 1 (t0, f0)]))
                tx0 = mkCoreTx [] inHash inB bAfter0 (hopAct 0 wit curAfter0 hop0)
            assertSpendWithCaps blsStagedScript (label <> " miller-c0@" <> show cur) params2 tx0 maxCpu maxMem True
            let goSubs cIn bIn _ [] = pure (cIn, bIn)
                goSubs cIn bIn subIdx (mNext : mRest) = do
                  let cNext = cIn + 1
                      bNext = mkBound pre post witH 0 (loopFactsD (Constr 0 []) cNext (Constr 1 [restD, fp12ToData acc, mkMid (subIdx + 1) mNext]))
                      txS = mkCoreTx [] inHash bIn bNext (hopAct 0 wit cNext (Constr 4 []))
                  assertSpendWithCaps blsStagedScript (label <> " miller-s" <> show subIdx <> "@" <> show cIn) params2 txS maxCpu maxMem True
                  goSubs cNext bNext (subIdx + 1) mRest
            (curAfter5, bAfter5) <- goSubs curAfter0 bAfter0 (1 :: Integer) (drop 1 mids)
            let nextAcc = fp12MulM acc ml
                nextCur = curAfter5 + 1
                nextSt =
                  if null rest
                    then Constr 2 [I 0, fp12ToData nextAcc, List []]
                    else Constr 1 [restD, fp12ToData nextAcc, Constr 1 []]
                nextB = mkBound pre post witH 0 (loopFactsD (Constr 0 []) nextCur nextSt)
                tx6 = mkCoreTx [] inHash bAfter5 nextB (hopAct 0 wit nextCur (Constr 4 []))
            assertSpendWithCaps blsStagedScript (label <> " miller-s6@" <> show curAfter5) params2 tx6 maxCpu maxMem True
            goMiller nextCur nextB nextAcc rest
          _ -> do
            let hop = Constr 2 [B g1, B g2, I 0, I 0, I 0]
                nextCur = cur + 1
                nextSt =
                  if null rest
                    then Constr 2 [I 0, fp12ToData acc, List []]
                    else Constr 1 [restD, fp12ToData acc, Constr 1 []]
                nextB = mkBound pre post witH 0 (loopFactsD (Constr 0 []) nextCur nextSt)
                tx = mkCoreTx [] inHash inB nextB (hopAct 0 wit nextCur hop)
            assertSpendWithCaps blsStagedScript (label <> " miller-inf@" <> show cur) params2 tx maxCpu maxMem True
            goMiller nextCur nextB acc rest
  (cur2, b2, fp12Acc) <- goMiller cur1 b1 fp12OneM (Map.toAscList fr1)
  let stages = finalExpStagesM fp12Acc
      goFinal cur inB stageIdx [] = do
        let tx = mkCoreTx [] settleHash inB bDone (hopAct 0 wit (cur + 1) (Constr 3 []))
        assertSpendWithCaps blsStagedScript (label <> " final@" <> show stageIdx) params2 tx maxCpu maxMem True
      goFinal cur inB stageIdx ((nextF, nextAux) : rest) = do
        let nextCur = cur + 1
            nextSt = Constr 2 [I (stageIdx + 1), fp12ToData nextF, List (map fp12ToData nextAux)]
            nextB = mkBound pre post witH 0 (loopFactsD (Constr 0 []) nextCur nextSt)
            tx = mkCoreTx [] inHash inB nextB (hopAct 0 wit nextCur (Constr 3 []))
        assertSpendWithCaps blsStagedScript (label <> " final@" <> show stageIdx) params2 tx maxCpu maxMem True
        goFinal nextCur nextB (stageIdx + 1) rest
  goFinal cur2 b2 0 stages

-- Test groups ------------------------------------------------------------------

sizeAndElseTests :: [TestTree]
sizeAndElseTests =
  let title = "fraud_proofs/validation_trace/cek_core_staged_bls_final_loop.main"
      mintTx = emptyTx {mint = [(threadPolicyCs, tokName, 1)], redeemers = [(Minting threadPolicyCs, cancelRed)]}
      rewardTx = emptyTx {withdrawals = [(ScriptCredential inHash, 0)], redeemers = [(Rewarding (ScriptCredential inHash), cancelRed)]}
      elseReject label ctx = testCase label $ do
        case Map.lookup (title <> ".else") preprodScripts of
          Nothing -> assertFailure ("missing " <> show title <> ".else")
          Just scr -> do
            let (res, _) = evaluated scr (params2 <> [toData ctx])
                accepted = case res of
                  Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
                  _ -> False
            assertBool ("expected .else reject on " <> label) (not accepted)
   in [ testCase "cek_core_staged_bls_final_loop size < 14,500 B and PV11-decodable" $ do
          let sbs = serialiseScript blsStagedScript
              sz = SBS.length sbs
          assertBool ("script size " <> show sz <> " B >= 14,500 B") (sz < 14_500)
          case deserialiseScript (MajorProtocolVersion 11) sbs of
            Left err -> assertFailure ("PV11 decode failed: " <> show err)
            Right _ -> pure ()
      , elseReject ".else rejects minting" (mintingContext mintTx threadPolicyCs)
      , elseReject ".else rejects rewarding" (rewardingContext rewardTx (ScriptCredential inHash))
      ]

differentialFp12Tests :: [TestTree]
differentialFp12Tests =
  let pHash = Builtins.bls12_381_G1_hashToGroup (Builtins.toBuiltin ("midgard-bls-test-1" :: ByteString)) (Builtins.toBuiltin ("DST" :: ByteString))
      qHash = Builtins.bls12_381_G2_hashToGroup (Builtins.toBuiltin ("midgard-bls-test-2" :: ByteString)) (Builtins.toBuiltin ("DST" :: ByteString))
      checkPair label g1a g2a g1b g2b expected = testCase label $ do
        natRes <- runOracleBool nativePairCheckScript (List [B g1a, B g2a, B g1b, B g2b])
        case (decodeG1Affine g1a, decodeG2Affine g2a, decodeG1Affine g1b, decodeG2Affine g2b) of
          (Just (x1a, y1a), Just ((x20a, x21a), (y20a, y21a)), Just (x1b, y1b), Just ((x20b, x21b), (y20b, y21b))) -> do
            fpRes <- runOracleBool fp12PairCheckScript (List (map I [x1a, y1a, x20a, x21a, y20a, y21a, x1b, y1b, x20b, x21b, y20b, y21b]))
            natRes @?= expected
            fpRes @?= natRes
          _ -> assertFailure "expected finite affine points"
   in [ checkPair "e(7*G1, 11*G2) * e(-77*G1, G2) == 1 (True)" (g1MulBS 7) (g2MulBS 11) (g1MulBS (rOrder - 77)) g2GenBS True
      , checkPair "e(7*G1, 11*G2) * e(77*G1, G2) != 1 (False)" (g1MulBS 7) (g2MulBS 11) (g1MulBS 77) g2GenBS False
      , checkPair "e(G1, G2) * e(G1, -G2) == 1 (negated G2, True)" g1GenBS g2GenBS g1GenBS (g2CompressBS (Builtins.bls12_381_G2_neg g2GenEl)) True
      , checkPair "e(G1, G2) * e(-G1, G2) == 1 (negated G1, True)" g1GenBS g2GenBS (g1CompressBS (Builtins.bls12_381_G1_neg g1GenEl)) g2GenBS True
      , checkPair "e(G1, G2) * e(G1, G2) != 1 (non-trivial, False)" g1GenBS g2GenBS g1GenBS g2GenBS False
      , checkPair
          "hashToGroup: e(13*P', 19*Q') * e(-247*P', Q') == 1 (True)"
          (g1CompressBS (Builtins.bls12_381_G1_scalarMul 13 pHash))
          (g2CompressBS (Builtins.bls12_381_G2_scalarMul 19 qHash))
          (g1CompressBS (Builtins.bls12_381_G1_scalarMul (rOrder - 247) pHash))
          (g2CompressBS qHash)
          True
      , checkPair
          "hashToGroup: e(13*P', 19*Q') * e(-248*P', Q') != 1 (False)"
          (g1CompressBS (Builtins.bls12_381_G1_scalarMul 13 pHash))
          (g2CompressBS (Builtins.bls12_381_G2_scalarMul 19 qHash))
          (g1CompressBS (Builtins.bls12_381_G1_scalarMul (rOrder - 248) pHash))
          (g2CompressBS qHash)
          False
      ]

dagAndNativeTests :: [TestTree]
dagAndNativeTests =
  let baseLeafH = leafHash g1GenBS g2GenBS
      pow21 = (2 :: Integer) ^ (21 :: Int)
      (sq21LeftR, sq21Exps) = buildSquareChain 21 baseLeafH
      g1Pow21 = g1MulBS pow21
      sq21RightR = leafHash g1Pow21 g2GenBS
      sq21LeafMap = Map.fromList [(baseLeafH, (g1GenBS, g2GenBS)), (sq21RightR, (g1Pow21, g2GenBS))]

      -- 4,194,304 virtual leaves: 21 squarings on BOTH sides (2*2^21 leaves!)
      leaf2A = leafHash (g1MulBS 2) g2GenBS
      leaf2B = leafHash g1GenBS (g2MulBS 2)
      (sq21AR, sq21AExps) = buildSquareChain 21 leaf2A
      (sq21BR, sq21BExps) = buildSquareChain 21 leaf2B
      sq4MLeafMap = Map.fromList [(leaf2A, (g1MulBS 2, g2GenBS)), (leaf2B, (g1GenBS, g2MulBS 2))]

      -- False 21-squaring DAG (right = (2^21 + 1) * G1)
      g1Pow21Bad = g1MulBS (pow21 + 1)
      sq21BadRightR = leafHash g1Pow21Bad g2GenBS
      sq21BadLeafMap = Map.fromList [(baseLeafH, (g1GenBS, g2GenBS)), (sq21BadRightR, (g1Pow21Bad, g2GenBS))]

      -- Negative fixtures
      (preEq, postEqT, witEqT, witEqTH) = mkStagedFixture baseLeafH baseLeafH True
      (preEqF, postEqF, witEqF, witEqFH) = mkStagedFixture baseLeafH baseLeafH False
      eqTxT = mkCoreTx [] settleHash (mkBound preEq postEqT witEqTH 0 (Constr 0 [])) (mkBound preEq postEqT witEqTH 1 (Constr 0 [])) (hopAct 0 witEqT 1 (Constr 1 [List []]))
      eqTxF = mkCoreTx [] settleHash (mkBound preEqF postEqF witEqFH 0 (Constr 0 [])) (mkBound preEqF postEqF witEqFH 1 (Constr 0 [])) (hopAct 0 witEqF 1 (Constr 1 [List []]))

      (preSq, postSqF, witSqF, witSqFH) = mkStagedFixture sq21LeftR sq21RightR False
      bSq0 = mkBound preSq postSqF witSqFH 0 (Constr 0 [])
      bSqDone = mkBound preSq postSqF witSqFH 1 (Constr 0 [])
      frSqFinal = foldl applyExpM (initFrontierM sq21LeftR sq21RightR) sq21Exps
      bSqReadyF = mkBound preSq postSqF witSqFH 0 (loopFactsD (Constr 0 []) 2 (Constr 0 [frontierToData frSqFinal]))
      sqLeavesD = List [let (g1, g2) = sq21LeafMap Map.! h in Constr 0 [B g1, B g2] | (h, _) <- Map.toAscList frSqFinal]
      badVerdictTx = mkCoreTx [] settleHash bSqReadyF bSqDone (hopAct 0 witSqF 3 (Constr 1 [sqLeavesD]))

      -- Forged expansion hash (a, b do not hash to h)
      forgedHop = Constr 0 [List [Constr 0 [B sq21LeftR, B baseLeafH, B sq21RightR]]]
      forgedFr = Map.fromList [(baseLeafH, 1), (sq21RightR, 0)]
      forgedTx = mkCoreTx [] inHash bSq0 (mkBound preSq postSqF witSqFH 0 (loopFactsD (Constr 0 []) 1 (Constr 0 [frontierToData forgedFr]))) (hopAct 0 witSqF 1 forgedHop)

      -- Empty expansion list rejected
      emptyExpHop = Constr 0 [List []]
      emptyExpTx = mkCoreTx [] inHash bSq0 (mkBound preSq postSqF witSqFH 0 (loopFactsD (Constr 0 []) 1 (Constr 0 [frontierToData (initFrontierM sq21LeftR sq21RightR)]))) (hopAct 0 witSqF 1 emptyExpHop)

      -- 21 leaves rejected by Constr 1 native finish cap (<= 20)
      leaves21 = [(g1MulBS (toInteger k), g2MulBS (toInteger (k + 1))) | k <- [1 .. 21 :: Int]]
      fr21 = Map.fromList [(leafHash g1 g2, 1) | (g1, g2) <- leaves21]
      leaf21Map = Map.fromList [(leafHash g1 g2, (g1, g2)) | (g1, g2) <- leaves21]
      leaves21D = List [let (g1, g2) = leaf21Map Map.! h in Constr 0 [B g1, B g2] | (h, _) <- Map.toAscList fr21]
      (pre21, post21, wit21, wit21H) = mkStagedFixture baseLeafH sq21RightR True
      b21In = mkBound pre21 post21 wit21H 0 (loopFactsD (Constr 0 []) 1 (Constr 0 [frontierToData fr21]))
      b21Out = mkBound pre21 post21 wit21H 1 (Constr 0 [])
      over20Tx = mkCoreTx [] settleHash b21In b21Out (hopAct 0 wit21 2 (Constr 1 [leaves21D]))
   in [ testCase "leftRoot == rightRoot settles in 1 hop with res == True (< 2B CPU)" $
          assertSpendWithCaps blsStagedScript "lr==rr True" params2 eqTxT 2_000_000_000 14_000_000 True
      , testCase "leftRoot == rightRoot rejects res == False" $
          assertSpendWithCaps blsStagedScript "lr==rr False" params2 eqTxF 2_000_000_000 14_000_000 False
      , testCase "21-squaring DAG (2,097,152 leaves) completes via Phase 0 + Phase 1a in 3 hops (< 2B CPU/hop)" $
          runDagAndNative "sq21-3hop" sq21LeftR sq21RightR sq21Exps sq21LeafMap True 2_000_000_000
      , testCase "21-squaring both sides (4,194,304 virtual leaves) completes via Phase 0 + Phase 1a (< 2B CPU/hop)" $
          runDagAndNative "sq21-4M" sq21AR sq21BR (sq21AExps <> sq21BExps) sq4MLeafMap True 2_000_000_000
      , testCase "21-squaring DAG False pairing settles cleanly (< 2B CPU/hop)" $
          runDagAndNative "sq21-false" sq21LeftR sq21BadRightR sq21Exps sq21BadLeafMap False 2_000_000_000
      , testCase "neg: wrong verdict (res = False on True pairing) rejected" $
          assertSpendWithCaps blsStagedScript "wrong verdict" params2 badVerdictTx 2_000_000_000 14_000_000 False
      , testCase "neg: forged expansion hash rejected" $
          assertSpendWithCaps blsStagedScript "forged expansion" params2 forgedTx 2_000_000_000 14_000_000 False
      , testCase "neg: empty expansion list Constr 0 [[]] rejected" $
          assertSpendWithCaps blsStagedScript "empty expansions" params2 emptyExpTx 2_000_000_000 14_000_000 False
      , testCase "neg: Constr 1 native finish rejects 21 leaves (> 20 cap)" $
          assertSpendWithCaps blsStagedScript "21 leaves > 20" params2 over20Tx 10_000_000_000 14_000_000 False
      ]

distinctPairingFp12Tests :: [TestTree]
distinctPairingFp12Tests =
  let mkDistinctInstance n shift offset =
        let leftPairs = [(g1MulBS (toInteger k), g2MulBS (toInteger (k + shift))) | k <- [1 .. n - 1 :: Int]]
            totalScalar = sum [toInteger k * toInteger (k + shift) | k <- [1 .. n - 1 :: Int]] + offset
            rightPair = (g1MulBS totalScalar, g2GenBS)
            leftHs = [leafHash g1 g2 | (g1, g2) <- leftPairs]
            (lRoot, lExps) = buildProductTree leftHs
            rRoot = uncurry leafHash rightPair
            lMap = Map.fromList ([(leafHash g1 g2, (g1, g2)) | (g1, g2) <- leftPairs] <> [(rRoot, rightPair)])
         in (lRoot, rRoot, lExps, lMap)

      (l25T, r25T, exps25T, map25T) = mkDistinctInstance 25 1 0
      (l25F, r25F, exps25F, map25F) = mkDistinctInstance 25 1 1
      (l38T, r38T, exps38T, map38T) = mkDistinctInstance 38 2 0
      (l38F, r38F, exps38F, map38F) = mkDistinctInstance 38 2 1

      -- Infinity leaf test: e(O, G2) == e(G1, O) via Phase 1b + Phase 2
      infL = leafHash g1InfBS g2GenBS
      infR = leafHash g1GenBS g2InfBS
      infMap = Map.fromList [(infL, (g1InfBS, g2GenBS)), (infR, (g1GenBS, g2InfBS))]

      -- Negative tests on Constr 2 & Constr 3
      leafA = leafHash g1GenBS g2GenBS
      leafB = leafHash (g1MulBS 2) g2GenBS
      (preN, postN, witN, witNH) = mkStagedFixture leafA leafB False
      bN0 = mkBound preN postN witNH 0 (Constr 0 [])
      frN0 = initFrontierM leafA leafB
      (firstH, firstC, restN) = case Map.toAscList frN0 of
        (h0, c0) : rs -> (h0, c0, rs)
        [] -> error "frN0: empty"
      (firstG1, firstG2) = if firstH == leafA then (g1GenBS, g2GenBS) else (g1MulBS 2, g2GenBS)
      (fx1, fy1) = case decodeG1Affine (g1ScaleBS firstC firstG1) of
        Just pt -> pt
        Nothing -> error "firstG1: infinity"
      (fqx@(fx20, fx21), fqy@(fy20, fy21)) = case decodeG2Affine firstG2 of
        Just pt -> pt
        Nothing -> error "firstG2: infinity"
      (goodTMid, goodFMid) = case fst (millerChunksM fx1 fy1 fqx fqy) of
        (c0 : _) -> c0
        [] -> error "goodMid: empty"
      goodMidOpt = Constr 0 [I 1, projToData goodTMid, fp12ToData goodFMid, I fx1, I fy1, I fx20, I fx21, I fy20, I fy21]
      goodNextSt = Constr 1 [List [Constr 0 [B rh, I rc] | (rh, rc) <- restN], fp12ToData fp12OneM, goodMidOpt]
      goodNextB = mkBound preN postN witNH 0 (loopFactsD (Constr 0 []) 1 goodNextSt)
      badY1SignTx = mkCoreTx [] inHash bN0 goodNextB (hopAct 0 witN 1 (Constr 2 [B firstG1, B firstG2, I (fpNeg fy1), I fy20, I fy21]))
      badY1OffTx = mkCoreTx [] inHash bN0 goodNextB (hopAct 0 witN 1 (Constr 2 [B firstG1, B firstG2, I ((fy1 + 1) `mod` pMod), I fy20, I fy21]))
      badY2SignTx = mkCoreTx [] inHash bN0 goodNextB (hopAct 0 witN 1 (Constr 2 [B firstG1, B firstG2, I fy1, I (fpNeg fy20), I (fpNeg fy21)]))
      badCursorTx = mkCoreTx [] inHash bN0 (mkBound preN postN witNH 0 (loopFactsD (Constr 0 []) 2 goodNextSt)) (hopAct 0 witN 2 (Constr 2 [B firstG1, B firstG2, I fy1, I fy20, I fy21]))
      badFinalFromFrontierTx = mkCoreTx [] inHash bN0 goodNextB (hopAct 0 witN 1 (Constr 3 []))
      badHalf1FromNoneTx =
        let stNone = Constr 1 [List [Constr 0 [B rh, I rc] | (rh, rc) <- restN], fp12ToData fp12OneM, Constr 1 []]
            bNone = mkBound preN postN witNH 0 (loopFactsD (Constr 0 []) 1 stNone)
         in mkCoreTx [] inHash bNone (mkBound preN postN witNH 0 (loopFactsD (Constr 0 []) 2 stNone)) (hopAct 0 witN 2 (Constr 4 []))
      badHalf0FromSomeTx =
        mkCoreTx [] inHash goodNextB (mkBound preN postN witNH 0 (loopFactsD (Constr 0 []) 2 goodNextSt)) (hopAct 0 witN 2 (Constr 2 [B firstG1, B firstG2, I fy1, I fy20, I fy21]))
   in [ testCase "25-leaf distinct pairing (True) completes via Phase 0 + 7-chunk Phase 1b + 11-stage Phase 2 (< 6.5B CPU, < 7M MEM/hop)" $
          runFp12Pipeline "25-leaf-T" l25T r25T exps25T map25T True 6_500_000_000 7_000_000
      , testCase "25-leaf distinct pairing (False) completes via Phase 0 + 7-chunk Phase 1b + 11-stage Phase 2 (< 6.5B CPU, < 7M MEM/hop)" $
          runFp12Pipeline "25-leaf-F" l25F r25F exps25F map25F False 6_500_000_000 7_000_000
      , testCase "38-leaf distinct pairing (True) completes via Phase 0 + 7-chunk Phase 1b + 11-stage Phase 2 (< 6.5B CPU, < 7M MEM/hop)" $
          runFp12Pipeline "38-leaf-T" l38T r38T exps38T map38T True 6_500_000_000 7_000_000
      , testCase "38-leaf distinct pairing (False) completes via Phase 0 + 7-chunk Phase 1b + 11-stage Phase 2 (< 6.5B CPU, < 7M MEM/hop)" $
          runFp12Pipeline "38-leaf-F" l38F r38F exps38F map38F False 6_500_000_000 7_000_000
      , testCase "infinity leaves (O_G1, G2) & (G1, O_G2) settle via Phase 1b + 11-stage Phase 2 (True)" $
          runFp12Pipeline "infinity" infL infR [] infMap True 6_500_000_000 7_000_000
      , testCase "neg Phase 1b: wrong y1 sign (p - y1) rejected" $
          assertSpendWithCaps blsStagedScript "bad y1 sign" params2 badY1SignTx 6_500_000_000 7_000_000 False
      , testCase "neg Phase 1b: off-curve y1 (y1 + 1) rejected" $
          assertSpendWithCaps blsStagedScript "off-curve y1" params2 badY1OffTx 6_500_000_000 7_000_000 False
      , testCase "neg Phase 1b: wrong y2 sign (-y2) rejected" $
          assertSpendWithCaps blsStagedScript "bad y2 sign" params2 badY2SignTx 6_500_000_000 7_000_000 False
      , testCase "neg Phase 1b: non-monotonic cursor (end == 2 on hop 0) rejected" $
          assertSpendWithCaps blsStagedScript "bad cursor" params2 badCursorTx 6_500_000_000 7_000_000 False
      , testCase "neg Phase 1b: Constr 4 sub-step rejected when midOpt is None" $
          assertSpendWithCaps blsStagedScript "sub from None" params2 badHalf1FromNoneTx 6_500_000_000 7_000_000 False
      , testCase "neg Phase 1b: Constr 2 start rejected when midOpt is Some" $
          assertSpendWithCaps blsStagedScript "start from Some" params2 badHalf0FromSomeTx 6_500_000_000 7_000_000 False
      , testCase "neg: Constr 3 FinalExp hop rejected from Constr 0 frontier state" $
          assertSpendWithCaps blsStagedScript "final from frontier" params2 badFinalFromFrontierTx 6_500_000_000 7_000_000 False
      ]

e2eRoutingTests :: [TestTree]
e2eRoutingTests =
  let armHashes17 = [BS.replicate 28 (0xb0 + fromIntegral i) | i <- [0 .. 16 :: Int]]
      armHashAt i = ScriptHash (toBuiltin (armHashes17 !! i))
      armHopCounts17 = [1, 1, 1, 3, 3, 4, 3, 2, 3, 2, 2, 1, 2, 3, 2, 1, 1 :: Integer]
      awardHashBS = BS.replicate 28 0xef
      awardHash = ScriptHash (toBuiltin awardHashBS)
      stepParams = [List (map B armHashes17), B threadPolicyBS]
      settleParams = [B awardHashBS, List (map I armHopCounts17), B threadPolicyBS]

      mkFrame mPre mPost armWit =
        let nt = NsM.mkNtTx 0 SF.baseBody
            shPlutusV3 = BS.replicate 28 0x32
            dummyLeaf = h32 0x71
            baseNc =
              (NsM.mkBaseNativeCtrl nt [BS.replicate 28 0x11])
                { VmW.ncPurposeCount = 2
                , VmW.ncPurposePeaks = VmW.buildPeaks [dummyLeaf, dummyLeaf]
                , VmW.ncExecutionCount = 2
                , VmW.ncExecutionPeaks = VmW.buildPeaks [dummyLeaf, dummyLeaf]
                , VmW.ncExecutionCursor = 2
                , VmW.ncLanguageBitmap = 3
                }
            coreSpec =
              VmW.CekWitnessSpec
                { VmW.ckNatCtrl = baseNc
                , VmW.ckCtxCtrl = ""
                , VmW.ckExecCur = 0
                , VmW.ckCompCpu = 1_000
                , VmW.ckCompMem = 500
                , VmW.ckActiveHash = RestM.hashMachineStateModel mPre
                , VmW.ckProgHash = shPlutusV3
                , VmW.ckCpuLim = 10_000_000_000
                , VmW.ckMemLim = 14_000_000
                , VmW.ckPurpKind = 0
                , VmW.ckPurpIdx = 1
                }
            coreW = VmW.encodeCekWitnessModel coreSpec
            preS = RestM.mkCekState nt phaseCek 30 coreW (1_000 + mPre.msCpu) (500 + mPre.msMem)
            nextW = VmW.encodeCekWitnessModel (coreSpec {VmW.ckActiveHash = RestM.hashMachineStateModel mPost})
            postS = RestM.mkCekState nt phaseCek 31 nextW (1_000 + mPost.msCpu) (500 + mPost.msMem)
            preMD = RestM.machineStateD mPre
            postMD = RestM.machineStateD mPost
            stepD = Constr 0 [preMD, postMD, armWit]
            aux = Constr 12 [stepD]
            trans = VmW.transitionD coreW (RestM.cekStateD postS)
            resS = NsM.resolutionStateD (RestM.cekStateD preS) NsM.opHighOther (RestM.hashCekState postS)
            prepS = NsM.preparedStateD resS (NsM.hashOneStepEvidence trans aux)
         in (prepS, preMD, postMD, trans)

      leafR = leafHash g1GenBS g2GenBS
      (aR, aC) = argsRoot [blsMlValH leafR, blsMlValH leafR]
      bPreM = RestM.MachineStateSpec 3 0 (builtinValH 70 0 aC aR) emptyEnvRootM emptyContRootM 0 1_000 100
      bPostM = RestM.MachineStateSpec 1 0 (inlineConstRoot TBool (boolD True)) emptyEnvRootM emptyContRootM 0 (1_000 + 333849714) 101

      -- Staged arm 37 witness (Constr 2 [], Constr 2 []) -> group 16
      stagedWit = Constr 37 [B leafR, B leafR, Constr 2 [], Constr 2 [], boolV True]
      stagedWitH = blake (serialiseD stagedWit)
      (sPrep, sPreD, sPostD, sTrans) = mkFrame bPreM bPostM stagedWit
      mkSB prog facts = RestM.coreBoundD (RestM.CoreBoundSpec sPrep sPreD sPostD stagedWitH 37 16 prog facts)

      -- Direct arm 37 witness (Constr 0 [...]) -> group 8 (unchanged!)
      g1Wit = Constr 0 [B "\x9f\x09\xff", B (serialiseD (B g1GenBS))]
      g2Wit = Constr 0 [B "\x9f\x0a\xff", B (serialiseD (B g2GenBS))]
      directWit = Constr 37 [B leafR, B leafR, Constr 0 [g1Wit, g2Wit], Constr 0 [g1Wit, g2Wit], boolV True]
      directWitH = blake (serialiseD directWit)
      (dPrep, dPreD, dPostD, dTrans) = mkFrame bPreM bPostM directWit
      dBound0 = RestM.coreBoundD (RestM.CoreBoundSpec dPrep dPreD dPostD directWitH 37 8 0 (Constr 0 []))
   in [ testCase "E2E hop 0: cek_core_step_semantic_v1 routes staged arm 37 -> group 16" $
          assertPreprod
            "fraud_proofs/validation_trace/cek_core_step_semantic_v1.main"
            "step_semantic arm 37 staged -> 16"
            stepParams
            (mkCoreTx [] (armHashAt 16) sPrep (mkSB 0 (Constr 0 [])) (continueRed (RestM.verifyCoreStepActionD 0 0 sTrans (Constr 0 [sPreD, sPostD, stagedWit]))))
            True
      , testCase "E2E hop 1: cek_core_staged_bls_final_loop settles group 16 progress 0 -> 1" $
          assertSpendWithCaps
            blsStagedScript
            "bls_final_loop settle"
            params2
            (mkCoreTx [] settleHash (mkSB 0 (Constr 0 [])) (mkSB 1 (Constr 0 [])) (hopAct 0 stagedWit 1 (Constr 1 [List []])))
            2_000_000_000
            14_000_000
            True
      , testCase "E2E hop 2: cek_core_settle settles group 16 progress 1 (arm_hop_counts[16]=1) -> award" $
          assertPreprod
            "fraud_proofs/validation_trace/cek_core_settle.main"
            "core_settle group 16 -> award"
            settleParams
            (mkCoreTx [] awardHash (mkSB 1 (Constr 0 [])) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 sTrans stagedWit)))
            True
      , testCase "E2E control: direct arm 37 still routes to group 8 (unchanged)" $
          assertPreprod
            "fraud_proofs/validation_trace/cek_core_step_semantic_v1.main"
            "step_semantic arm 37 direct -> 8"
            stepParams
            (mkCoreTx [] (armHashAt 8) dPrep dBound0 (continueRed (RestM.verifyCoreStepActionD 0 0 dTrans (Constr 0 [dPreD, dPostD, directWit]))))
            True
      ]

tests :: TestTree
tests =
  testGroup
    "Group 16 cek_core_staged_bls_final_loop (DAG fold + Fp12 pairing fallback)"
    [ testGroup "Size, PV11 decode & .else" sizeAndElseTests
    , testGroup "Direct differential Fp12 MillerLoop + FinalExp vs native BLS" differentialFp12Tests
    , testGroup "Phase 0 DAG fold + Phase 1a native finish" dagAndNativeTests
    , testGroup "Phase 1b Fp12 Miller loop + Phase 2 FinalExp (25 & 38 leaves)" distinctPairingFp12Tests
    , testGroup "E2E routing (step_semantic -> group 16 -> settle)" e2eRoutingTests
    ]
