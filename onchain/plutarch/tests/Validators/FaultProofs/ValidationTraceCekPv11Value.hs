{-# LANGUAGE OverloadedStrings #-}

{- | Direct Plutarch evaluation tests for Wave-5 PV11 @Value@ loop validators
(@fraud_proofs/validation_trace/cek_core_staged_pv11_value_coin_loop.main@ for
@94@ @insertCoin@, @95@ @lookupCoin@, @100@ @scaleValue@, and
@fraud_proofs/validation_trace/cek_core_staged_pv11_value_map_loop.main@ for
@96@ @unionValue@, @97@ @valueContains@, @99@ @unValueData@) in both arm 31
(success) and arm 36 (failure) modes, plus Wave-5 dispatcher routing tests for
@cek_core_builtin_budget.main@ (slots @13..17@) and
@cek_core_semantic_failure_roots.main@.
-}
module Validators.FaultProofs.ValidationTraceCekPv11Value (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Plutarch.Script (serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (
  Credential (ScriptCredential),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (Minting, Rewarding),
  toBuiltin,
  toData,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (evaluated, preprodScripts, units)
import Testing.Tx (Tx (..), emptyTx, mintingContext, rewardingContext, spendingContext)
import Validators.FaultProofs.ValidationTraceCekCore1Model

-- Direct Plutarch assertion helpers --------------------------------------------

valCoinLoopTitle, valMapLoopTitle :: Text
valCoinLoopTitle = "fraud_proofs/validation_trace/cek_core_staged_pv11_value_coin_loop.main"
valMapLoopTitle = "fraud_proofs/validation_trace/cek_core_staged_pv11_value_map_loop.main"

params2 :: [Data]
params2 = [B settleHashBS, B threadPolicyBS]

failHashes8 :: [ByteString]
failHashes8 = [BS.replicate 28 (0xd1 + fromIntegral i) | i <- [0 .. 7 :: Int]]

failHashAt :: Int -> ScriptHash
failHashAt i = ScriptHash (toBuiltin (failHashes8 !! i))

params2FailureRoots :: [Data]
params2FailureRoots = [List (map B failHashes8), B threadPolicyBS]

portSpendCase :: Text -> String -> [Data] -> Tx -> Bool -> TestTree
portSpendCase title label ps tx expectAccept = testCase label $ do
  let script = case Map.lookup (title <> ".spend") preprodScripts of
        Just s -> s
        Nothing -> error ("portSpendCase: missing " <> show title)
      ctx = spendingContext tx ownRefV3
      (res, ExBudget cpu mem) = evaluated script (ps <> [toData ctx])
      accepted = case res of
        Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
        _ -> False
  if expectAccept
    then do
      assertBool ("expected Plutarch accept on " <> label) accepted
      assertBool
        ("L1 CPU cap exceeded on " <> label <> ": " <> show (units cpu))
        (units cpu <= 10_000_000_000)
      assertBool
        ("L1 MEM cap exceeded on " <> label <> ": " <> show (units mem))
        (units mem <= 14_000_000)
    else assertBool ("expected Plutarch reject on " <> label) (not accepted)

-- Pure-Haskell PV11 Value & DataPairNodeV1 spine model -------------------------

valueTypeBS :: ByteString
valueTypeBS = "\x9f\x0d\xff"

maxValQty :: Integer
maxValQty = 170141183460469231731687303715884105727

at :: Int -> [a] -> a
at i xs = xs !! i

bitLenM :: Integer -> Integer
bitLenM n
  | n < 2 = n
  | otherwise = 1 + bitLenM (n `div` 2)

satM :: Integer -> Integer
satM = min 9223372036854775807

hdrLenM :: Integer -> Integer
hdrLenM n
  | n < 24 = 1
  | n < 256 = 2
  | n < 65536 = 3
  | otherwise = 5

data MapSpine = MapSpine
  { msSum :: Sum
  , msRoot :: ByteString
  , msCount :: Integer
  , msPcl :: Integer
  , msMem :: Integer
  , msPairs :: [Data]
  }

buildPairSpine :: [(Sum, Sum)] -> MapSpine
buildPairSpine ps =
  let go [] = (emptyDataPairHash, 0 :: Integer, 0 :: Integer, 0 :: Integer, [])
      go ((ks, vs) : rest) =
        let (tr, tlen, tcl, tm, rps) = go rest
            len = tlen + 1
            pcl = sumCbor ks + sumCbor vs + tcl
            m = sumMem ks + sumMem vs + tm
            pn = pairNodeD ks vs tr len pcl m
            r =
              blake $
                "MidgardCekDataPairNodeV1\x8a"
                  <> cborItem (sumRoot ks)
                  <> cborUint (sumCbor ks)
                  <> cborUint (sumMem ks)
                  <> cborItem (sumRoot vs)
                  <> cborUint (sumCbor vs)
                  <> cborUint (sumMem vs)
                  <> cborItem tr
                  <> cborUint len
                  <> cborUint pcl
                  <> cborUint m
         in (r, len, pcl, m, pn : rps)
      (pr, cnt, pcl, pm, pairs) = go ps
      cl = hdrLenM cnt + pcl
      m = 4 + pm
      mr = blake ("MidgardCekDataNodeV1\x85\x02" <> cborUint cnt <> cborItem pr <> cborUint cl <> cborUint m)
   in MapSpine (Sum mr cl m) pr cnt pcl pm pairs

msCursor :: MapSpine -> Data
msCursor ms = Constr 0 [B (msRoot ms), I (msCount ms), I (msPcl ms), I (msMem ms)]

data PolicyModel = PolicyModel
  { pmKey :: ByteString
  , pmKeySum :: Sum
  , pmTokens :: [(ByteString, Integer)]
  , pmInner :: MapSpine
  }

data ValModel = ValModel
  { vmPolicies :: [PolicyModel]
  , vmOuter :: MapSpine
  , vmEntries :: Integer
  }

mkValModel :: [(ByteString, [(ByteString, Integer)])] -> ValModel
mkValModel rawPols =
  let pols =
        [ let toks = sortOn fst rawToks
              inner = buildPairSpine [(bytesSum (toInteger (BS.length tk)) (flatRootModel tk), intSum q) | (tk, q) <- toks]
           in PolicyModel p (bytesSum (toInteger (BS.length p)) (flatRootModel p)) toks inner
        | (p, rawToks) <- sortOn fst rawPols
        , not (null rawToks)
        ]
      outer = buildPairSpine [(pmKeySum pm, msSum (pmInner pm)) | pm <- pols]
      entries = sum [msCount (pmInner pm) | pm <- pols]
   in ValModel pols outer entries

vmSemVal :: ValModel -> Data
vmSemVal vm = semV valueTypeBS (sumToData (msSum (vmOuter vm))) (vmEntries vm)

vmDataVal :: ValModel -> Data
vmDataVal vm = semDataV (msSum (vmOuter vm))

vmDepth :: ValModel -> Integer
vmDepth vm =
  let pCnt = msCount (vmOuter vm)
      maxT = foldr (max . msCount . pmInner) 0 (vmPolicies vm)
   in bitLenM pCnt + bitLenM maxT

valHopD :: Maybe Data -> [Data] -> Maybe Data -> Data
valHopD s steps f = Constr 0 [optD s, List steps, optD f]

valHopAct :: Integer -> Integer -> Data -> Integer -> Data -> Data
valHopAct inIdx outIdx wit end hop = Constr 0 [I inIdx, I outIdx, wit, I end, hop]

semRootOfVal :: Data -> ByteString
semRootOfVal (Constr 1 [B tc, Constr 0 [B r, I cl, I _], I mem]) = constantHash (chunkRootModel tc) r cl r mem
semRootOfVal other = error ("semRootOfVal: " <> show other)

mkOkLoopTx ::
  Integer ->
  [Data] ->
  Data ->
  Integer ->
  Integer ->
  Maybe (Integer, Data) ->
  Maybe (Integer, Data) ->
  Integer ->
  Data ->
  Tx
mkOkLoopTx tag args res cpuDelta memDelta fromOpt nextStateOpt end hop =
  let (ar, ac) = argsRoot (map semRootOfVal args)
      bR = builtinValH tag 0 ac ar
      rR = semRootOfVal res
      pre = machineStateD 3 0 bR emptyEnvRootM emptyContRootM 0 100 100
      post = machineStateD 1 0 rR emptyEnvRootM emptyContRootM 0 (100 + cpuDelta) (100 + memDelta)
      wit = builtinSuccessWitD tag args res noMaterialD
      witH = blake (serialiseD wit)
      inner = semanticRootsOf ar ac rR bR args res
      inFacts = case fromOpt of
        Nothing -> inner
        Just (fc, st) -> loopFactsD inner fc st
      (outHash, outProg, outFacts) = case nextStateOpt of
        Nothing -> (settleHash, 4, inner)
        Just (nc, st) -> (inHash, 3, loopFactsD inner nc st)
      bIn = coreBoundD pre post witH 5 31 3 inFacts
      bOut = coreBoundD pre post witH 5 31 outProg outFacts
   in mkCoreTx [] outHash bIn bOut (continueRed (valHopAct 0 0 wit end hop))

mkFailLoopTx ::
  Integer ->
  [Data] ->
  Integer ->
  Integer ->
  Maybe (Integer, Data) ->
  Maybe (Integer, Data) ->
  Integer ->
  Data ->
  Tx
mkFailLoopTx tag args cpuDelta memDelta fromOpt nextStateOpt end hop =
  let (ar, ac) = argsRoot (map semRootOfVal args)
      bR = builtinValH tag 0 ac ar
      pre = machineStateD 3 0 bR emptyEnvRootM emptyContRootM 0 100 100
      post = exactStateModel pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 cpuDelta memDelta
      wit = builtinFailureWitD tag args noMaterialD
      witH = blake (serialiseD wit)
      inner = Constr 0 []
      inFacts = case fromOpt of
        Nothing -> inner
        Just (fc, st) -> loopFactsD inner fc st
      (outHash, outProg, outFacts) = case nextStateOpt of
        Nothing -> (settleHash, 2, inner)
        Just (nc, st) -> (inHash, 1, loopFactsD inner nc st)
      bIn = coreBoundD pre post witH 7 36 1 inFacts
      bOut = coreBoundD pre post witH 7 36 outProg outFacts
   in mkCoreTx [] outHash bIn bOut (continueRed (valHopAct 0 0 wit end hop))

-- Mode 1 helpers: insertCoin (94) & lookupCoin (95) ----------------------------

insertBudget :: ValModel -> (Integer, Integer)
insertBudget vm =
  let d = vmDepth vm
   in (satM (356924 + d * 18413), satM (45 + d * 21))

lookupBudget :: ValModel -> (Integer, Integer)
lookupBudget vm =
  let d = vmDepth vm
   in (satM (219951 + d * 9444), 1)

passOuterStep :: PolicyModel -> Data -> Maybe Data -> Maybe Data -> Data
passOuterStep pm inPair outPairOpt insPairOpt =
  Constr 0 [inPair, I (msCount (pmInner pm)), B (msRoot (pmInner pm)), B (pmKey pm), optD outPairOpt, optD insPairOpt]

enterOuterStep :: PolicyModel -> Data -> Maybe (Data, PolicyModel) -> Maybe Data -> Data
enterOuterStep pm inPair outOpt delTokOpt =
  case outOpt of
    Just (outPair, outPm) ->
      Constr 1 [inPair, I (msCount (pmInner pm)), B (msRoot (pmInner pm)), optD (Just outPair), I (msCount (pmInner outPm)), B (msRoot (pmInner outPm)), optD Nothing]
    Nothing ->
      Constr 1 [inPair, I (msCount (pmInner pm)), B (msRoot (pmInner pm)), optD Nothing, I 0, B BS.empty, optD delTokOpt]

tokStep :: Data -> ByteString -> Integer -> Maybe Data -> Maybe Data -> Data
tokStep inPair tk q outOpt insOpt =
  Constr 2 [inPair, B tk, I q, optD outOpt, optD insOpt]

-- Mode 2 helpers: unionValue (96) & valueContains (97) -------------------------

unionBudget :: ValModel -> ValModel -> (Integer, Integer)
unionBudget a b =
  let x = vmEntries a
      y = vmEntries b
   in (satM (1000 + 172116 * x + 183150 * y + 6 * x * y), satM (24 + (x + y) * 21))

containsBudget :: ValModel -> ValModel -> (Integer, Integer)
containsBudget a b =
  let x = vmEntries a
      y = vmEntries b
   in (satM (if x < y then 213283 else 618401 + 1998 * x + 28258 * y), 1)

-- | Build all merge steps for @unionValue@ (arm 31 success) across two sorted Values.
unionSteps :: ValModel -> ValModel -> ValModel -> [Data]
unionSteps a b r = goOuter (zip (vmPolicies a) (msPairs (vmOuter a))) (zip (vmPolicies b) (msPairs (vmOuter b))) (zip (vmPolicies r) (msPairs (vmOuter r)))
  where
    goOuter [] [] [] = []
    goOuter ((pa, pna) : ras) [] ((_, pnr) : rrs) =
      Constr 0 [pna, I (msCount (pmInner pa)), B (msRoot (pmInner pa)), optD Nothing, B (pmKey pa), B BS.empty, optD (Just pnr)]
        : goOuter ras [] rrs
    goOuter [] ((pb, pnb) : rbs) ((_, pnr) : rrs) =
      Constr 1 [pnb, I (msCount (pmInner pb)), B (msRoot (pmInner pb)), optD Nothing, B BS.empty, B (pmKey pb), optD (Just pnr)]
        : goOuter [] rbs rrs
    goOuter as@((pa, pna) : ras) bs@((pb, pnb) : rbs) rs =
      case compare (pmKey pa) (pmKey pb) of
        LT ->
          case rs of
            ((_, pnr) : rrs) ->
              Constr 0 [pna, I (msCount (pmInner pa)), B (msRoot (pmInner pa)), optD (Just pnb), B (pmKey pa), B (pmKey pb), optD (Just pnr)]
                : goOuter ras bs rrs
            [] -> error "unionSteps: missing left output policy"
        GT ->
          case rs of
            ((_, pnr) : rrs) ->
              Constr 1 [pnb, I (msCount (pmInner pb)), B (msRoot (pmInner pb)), optD (Just pna), B (pmKey pa), B (pmKey pb), optD (Just pnr)]
                : goOuter as rbs rrs
            [] -> error "unionSteps: missing right output policy"
        EQ ->
          let ta = zip (pmTokens pa) (msPairs (pmInner pa))
              tb = zip (pmTokens pb) (msPairs (pmInner pb))
           in case rs of
                ((pr, pnr) : rrs)
                  | pmKey pr == pmKey pa ->
                      let tr = zip (pmTokens pr) (msPairs (pmInner pr))
                          enter =
                            Constr
                              2
                              [ pna
                              , I (msCount (pmInner pa))
                              , B (msRoot (pmInner pa))
                              , pnb
                              , I (msCount (pmInner pb))
                              , B (msRoot (pmInner pb))
                              , optD (Just pnr)
                              , I (msCount (pmInner pr))
                              , B (msRoot (pmInner pr))
                              ]
                       in enter : goInner ta tb tr <> goOuter ras rbs rrs
                _ ->
                  let enter =
                        Constr
                          2
                          [ pna
                          , I (msCount (pmInner pa))
                          , B (msRoot (pmInner pa))
                          , pnb
                          , I (msCount (pmInner pb))
                          , B (msRoot (pmInner pb))
                          , optD Nothing
                          , I 0
                          , B BS.empty
                          ]
                   in enter : goInner ta tb [] <> goOuter ras rbs rs
    goOuter _ _ _ = error "unionSteps: mismatched outer tail"

    goInner [] [] [] = []
    goInner (((tkA, qA), pna) : ras) [] ((_, pnr) : rrs) =
      Constr 3 [pna, optD Nothing, B tkA, B BS.empty, I qA, optD (Just pnr)] : goInner ras [] rrs
    goInner [] (((tkB, qB), pnb) : rbs) ((_, pnr) : rrs) =
      Constr 4 [pnb, optD Nothing, B BS.empty, B tkB, I qB, optD (Just pnr)] : goInner [] rbs rrs
    goInner as@(((tkA, qA), pna) : ras) bs@(((tkB, qB), pnb) : rbs) rs =
      case compare tkA tkB of
        LT ->
          case rs of
            ((_, pnr) : rrs) ->
              Constr 3 [pna, optD (Just pnb), B tkA, B tkB, I qA, optD (Just pnr)] : goInner ras bs rrs
            [] -> error "unionSteps: missing left inner token"
        GT ->
          case rs of
            ((_, pnr) : rrs) ->
              Constr 4 [pnb, optD (Just pna), B tkA, B tkB, I qB, optD (Just pnr)] : goInner as rbs rrs
            [] -> error "unionSteps: missing right inner token"
        EQ ->
          if qA + qB == 0
            then Constr 5 [pna, pnb, I qA, I qB, optD Nothing] : goInner ras rbs rs
            else case rs of
              ((_, pnr) : rrs) ->
                Constr 5 [pna, pnb, I qA, I qB, optD (Just pnr)] : goInner ras rbs rrs
              [] -> error "unionSteps: missing summed inner token"
    goInner _ _ _ = error "unionSteps: mismatched inner tail"

-- | Build all merge steps for @valueContains@ (arm 31 success).
containsSteps :: ValModel -> ValModel -> [Data]
containsSteps a b = goOuter (zip (vmPolicies a) (msPairs (vmOuter a))) (zip (vmPolicies b) (msPairs (vmOuter b)))
  where
    goOuter [] [] = []
    goOuter ((pa, pna) : ras) [] =
      Constr 0 [pna, I (msCount (pmInner pa)), B (msRoot (pmInner pa)), optD Nothing, B (pmKey pa), B BS.empty, optD Nothing]
        : goInner (zip (pmTokens pa) (msPairs (pmInner pa))) []
        <> goOuter ras []
    goOuter [] ((pb, pnb) : rbs) =
      Constr 1 [pnb, I (msCount (pmInner pb)), B (msRoot (pmInner pb)), optD Nothing, B BS.empty, B (pmKey pb), optD Nothing]
        : goInner [] (zip (pmTokens pb) (msPairs (pmInner pb)))
        <> goOuter [] rbs
    goOuter as@((pa, pna) : ras) bs@((pb, pnb) : rbs) =
      case compare (pmKey pa) (pmKey pb) of
        LT ->
          Constr 0 [pna, I (msCount (pmInner pa)), B (msRoot (pmInner pa)), optD (Just pnb), B (pmKey pa), B (pmKey pb), optD Nothing]
            : goInner (zip (pmTokens pa) (msPairs (pmInner pa))) []
            <> goOuter ras bs
        GT ->
          Constr 1 [pnb, I (msCount (pmInner pb)), B (msRoot (pmInner pb)), optD (Just pna), B (pmKey pa), B (pmKey pb), optD Nothing]
            : goInner [] (zip (pmTokens pb) (msPairs (pmInner pb)))
            <> goOuter as rbs
        EQ ->
          Constr 2 [pna, I (msCount (pmInner pa)), B (msRoot (pmInner pa)), pnb, I (msCount (pmInner pb)), B (msRoot (pmInner pb)), optD Nothing, I 0, B BS.empty]
            : goInner (zip (pmTokens pa) (msPairs (pmInner pa))) (zip (pmTokens pb) (msPairs (pmInner pb)))
            <> goOuter ras rbs

    goInner [] [] = []
    goInner (((tkA, qA), pna) : ras) [] =
      Constr 3 [pna, optD Nothing, B tkA, B BS.empty, I qA, optD Nothing] : goInner ras []
    goInner [] (((tkB, qB), pnb) : rbs) =
      Constr 4 [pnb, optD Nothing, B BS.empty, B tkB, I qB, optD Nothing] : goInner [] rbs
    goInner as@(((tkA, qA), pna) : ras) bs@(((tkB, qB), pnb) : rbs) =
      case compare tkA tkB of
        LT -> Constr 3 [pna, optD (Just pnb), B tkA, B tkB, I qA, optD Nothing] : goInner ras bs
        GT -> Constr 4 [pnb, optD (Just pna), B tkA, B tkB, I qB, optD Nothing] : goInner as rbs
        EQ -> Constr 5 [pna, pnb, I qA, I qB, optD Nothing] : goInner ras rbs

-- Mode 3 helpers: unValueData (99) ---------------------------------------------

unValBudget :: Integer -> (Integer, Integer)
unValBudget s = (satM (1000 + s * (95933 + s)), satM (1 + s * 11))

unValOkSteps :: ValModel -> [Data]
unValOkSteps vm =
  concatMap
    ( \(pm, outPair) ->
        Constr 0 [outPair, B (pmKey pm), I (msCount (pmInner pm)), B (msRoot (pmInner pm))]
          : [Constr 1 [inPair, B tk, I q] | ((tk, q), inPair) <- zip (pmTokens pm) (msPairs (pmInner pm))]
    )
    (zip (vmPolicies vm) (msPairs (vmOuter vm)))

emptyValCountStackM :: ByteString
emptyValCountStackM = blake "MidgardCekValCountV1\x80"

pushCountFrameM :: Data -> ByteString -> ByteString
pushCountFrameM frame tailR = blake ("MidgardCekValCountV1" <> serialiseD frame <> tailR)

-- Mode 4 helpers: scaleValue (100) ---------------------------------------------

scaleBudget :: ValModel -> (Integer, Integer)
scaleBudget vm =
  let s = vmEntries vm
   in (satM (1000 + s * 277577), satM (12 + s * 21))

scaleOkSteps :: ValModel -> ValModel -> [Data]
scaleOkSteps inp res =
  concatMap
    ( \((pIn, pnIn), (pRes, pnRes)) ->
        Constr 0 [pnIn, I (msCount (pmInner pIn)), B (msRoot (pmInner pIn)), optD (Just pnRes), B (msRoot (pmInner pRes))]
          : [ Constr 1 [inP, I q, optD (Just resP)]
            | ((_, q), inP, resP) <- zip3 (pmTokens pIn) (msPairs (pmInner pIn)) (msPairs (pmInner pRes))
            ]
    )
    (zip (zip (vmPolicies inp) (msPairs (vmOuter inp))) (zip (vmPolicies res) (msPairs (vmOuter res))))

-- Test suite -------------------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "Wave-5 #3 cek_core_staged_pv11_value_{coin,map}_loop (94..97, 99, 100) & dispatcher wiring"
    [ testGroup "94 insertCoin (coin_loop: add/update/delete/long-key/failures)" insertCoinTests
    , testGroup "95 lookupCoin (coin_loop: multi-hop found/absent/long-key)" lookupCoinTests
    , testGroup "96 unionValue (map_loop: 22-entry multi-hop merge/zero-cancel/overflow)" unionValueTests
    , testGroup "97 valueContains (map_loop: true/false/negative-qty failure)" valueContainsTests
    , testGroup "99 unValueData (map_loop: 20-entry canonical/empty/non-canonical failures)" unValueDataTests
    , testGroup "100 scaleValue (coin_loop: multi-hop/scale-0 O(1)/empty O(1)/overflow)" scaleValueTests
    , testGroup "Dispatcher wiring (builtin_budget slots 13..17 & failure_roots), size caps & .else" dispatcherAndElseTests
    ]

-- 94 insertCoin ----------------------------------------------------------------

insertCoinTests :: [TestTree]
insertCoinTests =
  let p1 = BS.replicate 28 0x11
      p2 = BS.replicate 28 0x22
      p3 = BS.replicate 28 0x33
      p4 = BS.replicate 28 0x44
      vBase = mkValModel [(p1, [("a", 10), ("c", 30)]), (p3, [("x", 5)])]
      (insCpu, insMem) = insertBudget vBase

      -- Case A: insert new token "b" = 20 into existing policy p1 (mid-token insert)
      vInsTok = mkValModel [(p1, [("a", 10), ("b", 20), ("c", 30)]), (p3, [("x", 5)])]
      pm1 = at 0 (vmPolicies vBase)
      pm3 = at 1 (vmPolicies vBase)
      pm1Out = at 0 (vmPolicies vInsTok)
      op1 = at 0 (msPairs (vmOuter vBase))
      op3 = at 1 (msPairs (vmOuter vBase))
      op1Out = at 0 (msPairs (vmOuter vInsTok))
      op3Out = at 1 (msPairs (vmOuter vInsTok))
      tpA = at 0 (msPairs (pmInner pm1))
      tpC = at 1 (msPairs (pmInner pm1))
      tpAOut = at 0 (msPairs (pmInner pm1Out))
      tpBOut = at 1 (msPairs (pmInner pm1Out))
      tpCOut = at 2 (msPairs (pmInner pm1Out))
      insTokStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 2, B (msRoot (vmOuter vInsTok)), Constr 0 [B p1, B "b", I 20]]
      insTokSteps =
        [ enterOuterStep pm1 op1 (Just (op1Out, pm1Out)) Nothing
        , tokStep tpA "a" 10 (Just tpAOut) Nothing
        , tokStep tpC "c" 30 (Just tpCOut) (Just tpBOut)
        , passOuterStep pm3 op3 (Just op3Out) Nothing
        ]
      insTokArgs = [semBytesV p1, semBytesV "b", semIntV 20, vmSemVal vBase]
      insTokTx = mkOkLoopTx 94 insTokArgs (vmSemVal vInsTok) insCpu insMem Nothing Nothing 4 (valHopD (Just insTokStart) insTokSteps Nothing)

      -- Case B: update existing token ("p1", "c") -> 99
      vUpd = mkValModel [(p1, [("a", 10), ("c", 99)]), (p3, [("x", 5)])]
      pm1U = at 0 (vmPolicies vUpd)
      op1U = at 0 (msPairs (vmOuter vUpd))
      op3U = at 1 (msPairs (vmOuter vUpd))
      tpAU = at 0 (msPairs (pmInner pm1U))
      tpCU = at 1 (msPairs (pmInner pm1U))
      updStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 2, B (msRoot (vmOuter vUpd)), Constr 0 [B p1, B "c", I 99]]
      updSteps =
        [ enterOuterStep pm1 op1 (Just (op1U, pm1U)) Nothing
        , tokStep tpA "a" 10 (Just tpAU) Nothing
        , tokStep tpC "c" 30 (Just tpCU) Nothing
        , passOuterStep pm3 op3 (Just op3U) Nothing
        ]
      updTx = mkOkLoopTx 94 [semBytesV p1, semBytesV "c", semIntV 99, vmSemVal vBase] (vmSemVal vUpd) insCpu insMem Nothing Nothing 4 (valHopD (Just updStart) updSteps Nothing)

      -- Case C: delete ONLY token in policy p3 (qty = 0 -> drops entire policy p3!)
      vDelPol = mkValModel [(p1, [("a", 10), ("c", 30)])]
      op1D = at 0 (msPairs (vmOuter vDelPol))
      tpX = at 0 (msPairs (pmInner pm3))
      delPolStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 1, B (msRoot (vmOuter vDelPol)), Constr 0 [B p3, B "x", I 0]]
      delPolSteps =
        [ passOuterStep pm1 op1 (Just op1D) Nothing
        , enterOuterStep pm3 op3 Nothing (Just tpX)
        ]
      delPolTx = mkOkLoopTx 94 [semBytesV p3, semBytesV "x", semIntV 0, vmSemVal vBase] (vmSemVal vDelPol) insCpu insMem Nothing Nothing 2 (valHopD (Just delPolStart) delPolSteps Nothing)

      -- Case D: insert new policy p2 between p1 and p3, and trailing policy p4 across 2 hops!
      vInsMid = mkValModel [(p1, [("a", 10), ("c", 30)]), (p2, [("m", 7)]), (p3, [("x", 5)])]
      op1M = at 0 (msPairs (vmOuter vInsMid))
      op2M = at 1 (msPairs (vmOuter vInsMid))
      op3M = at 2 (msPairs (vmOuter vInsMid))
      insMidStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 3, B (msRoot (vmOuter vInsMid)), Constr 0 [B p2, B "m", I 7]]
      insMidSteps =
        [ passOuterStep pm1 op1 (Just op1M) Nothing
        , passOuterStep pm3 op3 (Just op3M) (Just op2M)
        ]
      insMidTx = mkOkLoopTx 94 [semBytesV p2, semBytesV "m", semIntV 7, vmSemVal vBase] (vmSemVal vInsMid) insCpu insMem Nothing Nothing 2 (valHopD (Just insMidStart) insMidSteps Nothing)

      -- Case E: trailing new policy p4 (uses finalOpt!) across 2 hops (hop 0 = 1 step -> LoopFacts, hop 1 = 1 step + finalOpt -> settle!)
      vInsEnd = mkValModel [(p1, [("a", 10), ("c", 30)]), (p3, [("x", 5)]), (p4, [("z", 11)])]
      op1E = at 0 (msPairs (vmOuter vInsEnd))
      op3E = at 1 (msPairs (vmOuter vInsEnd))
      op4E = at 2 (msPairs (vmOuter vInsEnd))
      insEndStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 3, B (msRoot (vmOuter vInsEnd)), Constr 0 [B p4, B "z", I 11]]
      -- Compute exact intermediate state after step 0 (pass pm1):
      outTailIn = buildPairSpine [(pmKeySum pm3, msSum (pmInner pm3))]
      outTailOut = buildPairSpine [(pmKeySum pm3, msSum (pmInner pm3)), (pmKeySum (vmPolicies vInsEnd !! 2), msSum (pmInner (vmPolicies vInsEnd !! 2)))]
      midEndState =
        Constr
          0
          [ msCursor outTailIn
          , msCursor outTailOut
          , I 2
          , I 2
          , I 0
          , I 0
          , Constr 0 [B p4, B "z", I 11, I 3, I 0]
          , optD Nothing
          ]
      insEndArgs = [semBytesV p4, semBytesV "z", semIntV 11, vmSemVal vBase]
      insEndHop0Tx =
        mkOkLoopTx 94 insEndArgs (vmSemVal vInsEnd) insCpu insMem Nothing (Just (1, midEndState)) 1 (valHopD (Just insEndStart) [passOuterStep pm1 op1 (Just op1E) Nothing] Nothing)
      insEndHop1Tx =
        mkOkLoopTx 94 insEndArgs (vmSemVal vInsEnd) insCpu insMem (Just (1, midEndState)) Nothing 2 (valHopD Nothing [passOuterStep pm3 op3 (Just op3E) Nothing] (Just op4E))

      -- Case F: qty == 0 with >32B key (40B) -> Plutus V3 no-op success!
      longKey = BS.replicate 40 0xab
      noopStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 0, B BS.empty, Constr 1 [optD (Just (bytesNodeD longKey)), optD Nothing]]
      noopSteps = [passOuterStep pm1 op1 Nothing Nothing, passOuterStep pm3 op3 Nothing Nothing]
      noopTx = mkOkLoopTx 94 [semBytesV longKey, semBytesV "t", semIntV 0, vmSemVal vBase] (vmSemVal vBase) insCpu insMem Nothing Nothing 2 (valHopD (Just noopStart) noopSteps Nothing)

      -- Case G: arm 36 failure — qty = 5 with 40B policy key
      failKeyStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 0, B BS.empty, Constr 2 [I 0, bytesNodeD longKey, optD (Just (I 5))]]
      failKeyTx = mkFailLoopTx 94 [semBytesV longKey, semBytesV "t", semIntV 5, vmSemVal vBase] insCpu insMem Nothing Nothing 2 (valHopD (Just failKeyStart) noopSteps Nothing)

      -- Case H: arm 36 failure — qty = 2^127 (int128 overflow) & huge 2^256 (O(1) memory >= 7)
      over127 = maxValQty + 1
      failOobStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 0, B BS.empty, Constr 2 [I 2, intNodeD over127, optD (Just (I over127))]]
      failOobTx = mkFailLoopTx 94 [semBytesV p1, semBytesV "t", semIntV over127, vmSemVal vBase] insCpu insMem Nothing Nothing 2 (valHopD (Just failOobStart) noopSteps Nothing)

      hugeQ = (2 :: Integer) ^ (256 :: Int)
      failHugeStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 0, B BS.empty, Constr 2 [I 2, intNodeD hugeQ, optD Nothing]]
      failHugeTx = mkFailLoopTx 94 [semBytesV p1, semBytesV "t", semIntV hugeQ, vmSemVal vBase] insCpu insMem Nothing Nothing 2 (valHopD (Just failHugeStart) noopSteps Nothing)

      -- Negative 1: arm 36 failure rejected when qty == 0 with 40B key (Plutus V3 succeeds!)
      badFailZeroStart = Constr 0 [I 2, B (msRoot (vmOuter vBase)), I 0, B BS.empty, Constr 2 [I 0, bytesNodeD longKey, optD (Just (I 0))]]
      badFailZeroTx = mkFailLoopTx 94 [semBytesV longKey, semBytesV "t", semIntV 0, vmSemVal vBase] insCpu insMem Nothing Nothing 2 (valHopD (Just badFailZeroStart) noopSteps Nothing)

      -- Negative 2: off-by-one CPU budget rejected
      badCpuTx = mkOkLoopTx 94 insTokArgs (vmSemVal vInsTok) (insCpu - 1) insMem Nothing Nothing 4 (valHopD (Just insTokStart) insTokSteps Nothing)

      -- Negative 3 & 4: wrong argument counts (3 args and 5 args) rejected
      ins3ArgsTx = mkOkLoopTx 94 [semBytesV p1, semBytesV "b", vmSemVal vBase] (vmSemVal vInsTok) insCpu insMem Nothing Nothing 4 (valHopD (Just insTokStart) insTokSteps Nothing)
      ins5ArgsTx = mkOkLoopTx 94 (insTokArgs <> [semIntV 0]) (vmSemVal vInsTok) insCpu insMem Nothing Nothing 4 (valHopD (Just insTokStart) insTokSteps Nothing)
   in [ portSpendCase valCoinLoopTitle "insertCoin: insert mid-policy token accepted" params2 insTokTx True
      , portSpendCase valCoinLoopTitle "insertCoin: update existing token accepted" params2 updTx True
      , portSpendCase valCoinLoopTitle "insertCoin: delete sole token drops policy" params2 delPolTx True
      , portSpendCase valCoinLoopTitle "insertCoin: insert new mid policy accepted" params2 insMidTx True
      , portSpendCase valCoinLoopTitle "insertCoin: multi-hop trailing policy hop 0 -> LoopFacts" params2 insEndHop0Tx True
      , portSpendCase valCoinLoopTitle "insertCoin: multi-hop trailing policy hop 1 -> settle" params2 insEndHop1Tx True
      , portSpendCase valCoinLoopTitle "insertCoin: qty == 0 with >32B key no-op accepted" params2 noopTx True
      , portSpendCase valCoinLoopTitle "insertCoin: arm 36 failure (>32B key, qty /= 0) accepted" params2 failKeyTx True
      , portSpendCase valCoinLoopTitle "insertCoin: arm 36 failure (int128 boundary 2^127) accepted" params2 failOobTx True
      , portSpendCase valCoinLoopTitle "insertCoin: arm 36 failure (huge 2^256 O(1) mem >= 7) accepted" params2 failHugeTx True
      , portSpendCase valCoinLoopTitle "insertCoin: arm 36 failure with qty == 0 rejected" params2 badFailZeroTx False
      , portSpendCase valCoinLoopTitle "insertCoin: off-by-one CPU budget rejected" params2 badCpuTx False
      , portSpendCase valCoinLoopTitle "insertCoin: 3 arguments rejected" params2 ins3ArgsTx False
      , portSpendCase valCoinLoopTitle "insertCoin: 5 arguments rejected" params2 ins5ArgsTx False
      ]

-- 95 lookupCoin ----------------------------------------------------------------

lookupCoinTests :: [TestTree]
lookupCoinTests =
  let p1 = BS.replicate 28 0x11
      p2 = BS.replicate 28 0x22
      p3 = BS.replicate 28 0x33
      vm = mkValModel [(p1, [("a", 10), ("b", 25)]), (p3, [("z", 77)])]
      (lkCpu, lkMem) = lookupBudget vm
      pm1 = at 0 (vmPolicies vm)
      pm3 = at 1 (vmPolicies vm)
      op1 = at 0 (msPairs (vmOuter vm))
      op3 = at 1 (msPairs (vmOuter vm))
      tpA = at 0 (msPairs (pmInner pm1))
      tpB = at 1 (msPairs (pmInner pm1))

      -- Found ("p1", "b") -> 25
      fStart = Constr 0 [I 2, B (msRoot (vmOuter vm)), I 0, B BS.empty, Constr 0 [B p1, B "b", I 0]]
      fSteps =
        [ enterOuterStep pm1 op1 Nothing Nothing
        , tokStep tpA "a" 10 Nothing Nothing
        , tokStep tpB "b" 25 Nothing Nothing
        , passOuterStep pm3 op3 Nothing Nothing
        ]
      fTx = mkOkLoopTx 95 [semBytesV p1, semBytesV "b", vmSemVal vm] (semIntV 25) lkCpu lkMem Nothing Nothing 4 (valHopD (Just fStart) fSteps Nothing)

      -- Absent policy p2 -> 0
      absStart = Constr 0 [I 2, B (msRoot (vmOuter vm)), I 0, B BS.empty, Constr 0 [B p2, B "x", I 0]]
      absSteps = [passOuterStep pm1 op1 Nothing Nothing, passOuterStep pm3 op3 Nothing Nothing]
      absTx = mkOkLoopTx 95 [semBytesV p2, semBytesV "x", vmSemVal vm] (semIntV 0) lkCpu lkMem Nothing Nothing 2 (valHopD (Just absStart) absSteps Nothing)

      -- Long key (>32B) -> 0
      longTok = BS.replicate 40 0xcd
      longStart = Constr 0 [I 2, B (msRoot (vmOuter vm)), I 0, B BS.empty, Constr 1 [optD Nothing, optD (Just (bytesNodeD longTok))]]
      longTx = mkOkLoopTx 95 [semBytesV p1, semBytesV longTok, vmSemVal vm] (semIntV 0) lkCpu lkMem Nothing Nothing 2 (valHopD (Just longStart) absSteps Nothing)

      -- Negative: wrong returned qty (26 instead of 25)
      badTx = mkOkLoopTx 95 [semBytesV p1, semBytesV "b", vmSemVal vm] (semIntV 26) lkCpu lkMem Nothing Nothing 4 (valHopD (Just fStart) fSteps Nothing)

      -- Negative: wrong argument counts (2 args and 4 args) rejected
      lk2ArgsTx = mkOkLoopTx 95 [semBytesV p1, semBytesV "b"] (semIntV 25) lkCpu lkMem Nothing Nothing 4 (valHopD (Just fStart) fSteps Nothing)
      lk4ArgsTx = mkOkLoopTx 95 [semBytesV p1, semBytesV "b", vmSemVal vm, semIntV 0] (semIntV 25) lkCpu lkMem Nothing Nothing 4 (valHopD (Just fStart) fSteps Nothing)
   in [ portSpendCase valCoinLoopTitle "lookupCoin: found token returns exact qty" params2 fTx True
      , portSpendCase valCoinLoopTitle "lookupCoin: absent policy returns 0" params2 absTx True
      , portSpendCase valCoinLoopTitle "lookupCoin: >32B token returns 0" params2 longTx True
      , portSpendCase valCoinLoopTitle "lookupCoin: wrong returned qty rejected" params2 badTx False
      , portSpendCase valCoinLoopTitle "lookupCoin: 2 arguments rejected" params2 lk2ArgsTx False
      , portSpendCase valCoinLoopTitle "lookupCoin: 4 arguments rejected" params2 lk4ArgsTx False
      ]

-- 96 unionValue ----------------------------------------------------------------

unionValueTests :: [TestTree]
unionValueTests =
  let pol i = BS.replicate 27 0x50 <> BS.singleton i
      -- 20+ combined entries across disjoint, overlapping, token-cancel, and whole-policy-cancel policies
      vA =
        mkValModel
          [ (pol 1, [("t1", 10), ("t2", 20), ("t3", 30)]) -- left-only policy (O(1) copy)
          , (pol 2, [("a", 5), ("b", -10), ("c", 15)]) -- shared: "b" cancels to 0!
          , (pol 4, [("k", 100)]) -- shared: whole policy cancels to 0!
          , (pol 5, [("m1", 1), ("m2", 2), ("m3", 3), ("m4", 4)]) -- left-only
          , (pol 7, [("z", 9)]) -- shared
          ]
      vB =
        mkValModel
          [ (pol 2, [("b", 10), ("c", 25), ("d", 40)]) -- "b" cancels, "c" sums to 40, "d" right-only
          , (pol 3, [("r1", 7), ("r2", 8), ("r3", 9)]) -- right-only policy (O(1) copy)
          , (pol 4, [("k", -100)]) -- whole policy cancels!
          , (pol 6, [("q1", 11), ("q2", 12)]) -- right-only
          , (pol 7, [("z", 1)]) -- sums to 10
          ]
      vRes =
        mkValModel
          [ (pol 1, [("t1", 10), ("t2", 20), ("t3", 30)])
          , (pol 2, [("a", 5), ("c", 40), ("d", 40)])
          , (pol 3, [("r1", 7), ("r2", 8), ("r3", 9)])
          , (pol 5, [("m1", 1), ("m2", 2), ("m3", 3), ("m4", 4)])
          , (pol 6, [("q1", 11), ("q2", 12)])
          , (pol 7, [("z", 10)])
          ]
      (uCpu, uMem) = unionBudget vA vB
      allSteps = unionSteps vA vB vRes
      uStart =
        Constr
          0
          [ I (msCount (vmOuter vA))
          , B (msRoot (vmOuter vA))
          , I (msCount (vmOuter vB))
          , B (msRoot (vmOuter vB))
          , I (msCount (vmOuter vRes))
          , B (msRoot (vmOuter vRes))
          ]
      uArgs = [vmSemVal vA, vmSemVal vB]
      -- Single-hop full 22-entry merge (13 steps, < 10B CPU)
      uFullTx = mkOkLoopTx 96 uArgs (vmSemVal vRes) uCpu uMem Nothing Nothing (toInteger (length allSteps)) (valHopD (Just uStart) allSteps Nothing)

      -- Multi-hop split right after pol 1 (step 0) -> LoopFacts, then remaining steps -> settle!
      remA = buildPairSpine [(pmKeySum pm, msSum (pmInner pm)) | pm <- drop 1 (vmPolicies vA)]
      remR = buildPairSpine [(pmKeySum pm, msSum (pmInner pm)) | pm <- drop 1 (vmPolicies vRes)]
      midUnionSt =
        Constr
          0
          [ msCursor remA
          , msCursor (vmOuter vB)
          , msCursor remR
          , I 3
          , I 0
          , Constr 0 [I (vmEntries vA), I (vmEntries vB), I 0]
          , optD Nothing
          ]
      uHop0Tx = mkOkLoopTx 96 uArgs (vmSemVal vRes) uCpu uMem Nothing (Just (1, midUnionSt)) 1 (valHopD (Just uStart) (take 1 allSteps) Nothing)
      uHop1Tx = mkOkLoopTx 96 uArgs (vmSemVal vRes) uCpu uMem (Just (1, midUnionSt)) Nothing (toInteger (length allSteps)) (valHopD Nothing (drop 1 allSteps) Nothing)

      -- Arm 36 overflow failure: maxValQty + 1 = 2^127
      vOvA = mkValModel [(pol 1, [("a", maxValQty)])]
      vOvB = mkValModel [(pol 1, [("a", 1)])]
      (ovCpu, ovMem) = unionBudget vOvA vOvB
      pmOvA = at 0 (vmPolicies vOvA)
      pmOvB = at 0 (vmPolicies vOvB)
      ovStart = Constr 0 [I 1, B (msRoot (vmOuter vOvA)), I 1, B (msRoot (vmOuter vOvB)), I 0, B BS.empty]
      ovSteps =
        [ Constr 2 [at 0 (msPairs (vmOuter vOvA)), I 1, B (msRoot (pmInner pmOvA)), at 0 (msPairs (vmOuter vOvB)), I 1, B (msRoot (pmInner pmOvB)), optD Nothing, I 0, B BS.empty]
        , Constr 5 [at 0 (msPairs (pmInner pmOvA)), at 0 (msPairs (pmInner pmOvB)), I maxValQty, I 1, optD Nothing]
        ]
      ovTx = mkFailLoopTx 96 [vmSemVal vOvA, vmSemVal vOvB] ovCpu ovMem Nothing Nothing 2 (valHopD (Just ovStart) ovSteps Nothing)

      -- Negative: non-overflowing sum (10 + 1) claimed as arm 36 failure rejected
      vOkA = mkValModel [(pol 1, [("a", 10)])]
      pmOkA = at 0 (vmPolicies vOkA)
      (okOvCpu, okOvMem) = unionBudget vOkA vOvB
      badOvStart = Constr 0 [I 1, B (msRoot (vmOuter vOkA)), I 1, B (msRoot (vmOuter vOvB)), I 0, B BS.empty]
      badOvSteps =
        [ Constr 2 [at 0 (msPairs (vmOuter vOkA)), I 1, B (msRoot (pmInner pmOkA)), at 0 (msPairs (vmOuter vOvB)), I 1, B (msRoot (pmInner pmOvB)), optD Nothing, I 0, B BS.empty]
        , Constr 5 [at 0 (msPairs (pmInner pmOkA)), at 0 (msPairs (pmInner pmOvB)), I 10, I 1, optD Nothing]
        ]
      badOvTx = mkFailLoopTx 96 [vmSemVal vOkA, vmSemVal vOvB] okOvCpu okOvMem Nothing Nothing 2 (valHopD (Just badOvStart) badOvSteps Nothing)
   in [ portSpendCase valMapLoopTitle "unionValue: 22-entry merge w/ zero-cancel & policy-drop accepted" params2 uFullTx True
      , portSpendCase valMapLoopTitle "unionValue: multi-hop hop 0 -> LoopFacts" params2 uHop0Tx True
      , portSpendCase valMapLoopTitle "unionValue: multi-hop hop 1 -> settle" params2 uHop1Tx True
      , portSpendCase valMapLoopTitle "unionValue: arm 36 int128 overflow failure accepted" params2 ovTx True
      , portSpendCase valMapLoopTitle "unionValue: arm 36 non-overflowing sum rejected" params2 badOvTx False
      ]

-- 97 valueContains -------------------------------------------------------------

valueContainsTests :: [TestTree]
valueContainsTests =
  let p1 = BS.replicate 28 0x61
      p2 = BS.replicate 28 0x62
      vBig = mkValModel [(p1, [("a", 10), ("b", 20)]), (p2, [("c", 5)])]
      vSub = mkValModel [(p1, [("a", 10)]), (p2, [("c", 3)])]
      vNotSub = mkValModel [(p1, [("a", 11)]), (p2, [("c", 3)])]

      -- True case
      (cTCpu, cTMem) = containsBudget vBig vSub
      cTStart = Constr 0 [I 2, B (msRoot (vmOuter vBig)), I 2, B (msRoot (vmOuter vSub)), I 0, B BS.empty]
      cTSteps = containsSteps vBig vSub
      cTTx = mkOkLoopTx 97 [vmSemVal vBig, vmSemVal vSub] (boolResultModel True) cTCpu cTMem Nothing Nothing (toInteger (length cTSteps)) (valHopD (Just cTStart) cTSteps Nothing)

      -- False case (qA = 10 < qB = 11)
      (cFCpu, cFMem) = containsBudget vBig vNotSub
      cFStart = Constr 0 [I 2, B (msRoot (vmOuter vBig)), I 2, B (msRoot (vmOuter vNotSub)), I 0, B BS.empty]
      cFSteps = containsSteps vBig vNotSub
      cFTx = mkOkLoopTx 97 [vmSemVal vBig, vmSemVal vNotSub] (boolResultModel False) cFCpu cFMem Nothing Nothing (toInteger (length cFSteps)) (valHopD (Just cFStart) cFSteps Nothing)

      -- Negative: claiming True on vNotSub rejected
      cBadTx = mkOkLoopTx 97 [vmSemVal vBig, vmSemVal vNotSub] (boolResultModel True) cFCpu cFMem Nothing Nothing (toInteger (length cFSteps)) (valHopD (Just cFStart) cFSteps Nothing)

      -- Arm 36 failure: negative qty in right Value (skipped straight to policy via step 6!)
      vNeg = mkValModel [(p1, [("a", 10)]), (p2, [("c", -5)])]
      (nCpu, nMem) = containsBudget vBig vNeg
      pmNeg2 = at 1 (vmPolicies vNeg)
      opNeg1 = at 0 (msPairs (vmOuter vNeg))
      opNeg2 = at 1 (msPairs (vmOuter vNeg))
      nStart = Constr 0 [I 2, B (msRoot (vmOuter vBig)), I 2, B (msRoot (vmOuter vNeg)), I 0, B BS.empty]
      nSteps =
        [ Constr 1 [opNeg1, I 0, B BS.empty, optD Nothing, B BS.empty, B BS.empty, optD Nothing]
        , Constr 6 [I 1, opNeg2, I 1, B (msRoot (pmInner pmNeg2))]
        , Constr 3 [at 0 (msPairs (pmInner pmNeg2)), optD Nothing, B BS.empty, B BS.empty, I (-5), optD Nothing]
        ]
      nTx = mkFailLoopTx 97 [vmSemVal vBig, vmSemVal vNeg] nCpu nMem Nothing Nothing 3 (valHopD (Just nStart) nSteps Nothing)
   in [ portSpendCase valMapLoopTitle "valueContains: True accepted" params2 cTTx True
      , portSpendCase valMapLoopTitle "valueContains: False (qA < qB) accepted" params2 cFTx True
      , portSpendCase valMapLoopTitle "valueContains: claiming True when False rejected" params2 cBadTx False
      , portSpendCase valMapLoopTitle "valueContains: arm 36 failure (negative qty in right) accepted" params2 nTx True
      ]

-- 99 unValueData ---------------------------------------------------------------

unValueDataTests :: [TestTree]
unValueDataTests =
  let pol i = BS.replicate 27 0x70 <> BS.singleton i
      -- Canonical 20-entry MapData across 4 policies (5 tokens each -> s = 1 + 8 + 40 = 49)
      v20 =
        mkValModel
          [ (pol i, [(BS.pack [0x61 + j], toInteger (i * 10 + j + 1)) | j <- [0 .. 4]])
          | i <- [1 .. 4]
          ]
      (uv20Cpu, uv20Mem) = unValBudget (1 + 2 * 4 + 2 * 20)
      uv20Steps = unValOkSteps v20
      uv20Start = Constr 0 [I 4, B (msRoot (vmOuter v20))]
      uv20Tx = mkOkLoopTx 99 [vmDataVal v20] (vmSemVal v20) uv20Cpu uv20Mem Nothing Nothing (toInteger (length uv20Steps)) (valHopD (Just uv20Start) uv20Steps Nothing)

      -- Empty MapData -> empty Value in 1 hop (s = 1)
      vEmpty = mkValModel []
      (uv0Cpu, uv0Mem) = unValBudget 1
      uv0Start = Constr 0 [I 0, B emptyDataPairHash]
      uv0Tx = mkOkLoopTx 99 [vmDataVal vEmpty] (vmSemVal vEmpty) uv0Cpu uv0Mem Nothing Nothing 1 (valHopD (Just uv0Start) [] Nothing)

      -- Arm 36 failure A: unsorted policy keys ("bb" before "aa") -> s = 1 + 2*2 + 2*2 = 9
      kBB = BS.replicate 28 0xbb
      kAA = BS.replicate 28 0xaa
      in1 = buildPairSpine [(bytesSum 1 (flatRootModel "t"), intSum 1)]
      in2 = buildPairSpine [(bytesSum 1 (flatRootModel "t"), intSum 2)]
      unsortedOuter = buildPairSpine [(bytesSum 28 (flatRootModel kBB), msSum in1), (bytesSum 28 (flatRootModel kAA), msSum in2)]
      unsortedRootNode = Constr 2 [I 2, B (msRoot unsortedOuter), I (sumCbor (msSum unsortedOuter)), I (sumMem (msSum unsortedOuter))]
      uo1 = at 0 (msPairs unsortedOuter)
      uo2 = at 1 (msPairs unsortedOuter)
      in1Node = Constr 2 [I 1, B (msRoot in1), I (sumCbor (msSum in1)), I (sumMem (msSum in1))]
      in2Node = Constr 2 [I 1, B (msRoot in2), I (sumCbor (msSum in2)), I (sumMem (msSum in2))]
      (ufACpu, ufAMem) = unValBudget 9
      ufAStart = Constr 0 [unsortedRootNode, optD Nothing, optD (Just uo1)]
      ufASteps =
        [ Constr 0 [uo1, bytesNodeD kBB, optD Nothing, optD Nothing, optD (Just (B kBB)), in1Node, optD Nothing, optD (Just (at 0 (msPairs in1)))]
        , Constr 1 [at 0 (msPairs in1), bytesNodeD "t", optD Nothing, optD Nothing, optD (Just (B "t")), intNodeD 1, optD Nothing, optD Nothing, optD (Just (I 1))]
        , Constr 0 [uo2, bytesNodeD kAA, optD Nothing, optD Nothing, optD (Just (B kAA)), in2Node, optD Nothing, optD (Just (at 0 (msPairs in2)))]
        , Constr 1 [at 0 (msPairs in2), bytesNodeD "t", optD Nothing, optD Nothing, optD (Just (B "t")), intNodeD 2, optD Nothing, optD Nothing, optD (Just (I 2))]
        ]
      ufATx = mkFailLoopTx 99 [semDataV (msSum unsortedOuter)] ufACpu ufAMem Nothing Nothing 4 (valHopD (Just ufAStart) ufASteps Nothing)

      -- Arm 36 failure B: zero qty (0) -> s = 1 + 2 + 2 = 5
      inZero = buildPairSpine [(bytesSum 1 (flatRootModel "t"), intSum 0)]
      zeroOuter = buildPairSpine [(bytesSum 28 (flatRootModel kAA), msSum inZero)]
      zeroRootNode = Constr 2 [I 1, B (msRoot zeroOuter), I (sumCbor (msSum zeroOuter)), I (sumMem (msSum zeroOuter))]
      zo1 = at 0 (msPairs zeroOuter)
      inZNode = Constr 2 [I 1, B (msRoot inZero), I (sumCbor (msSum inZero)), I (sumMem (msSum inZero))]
      (ufBCpu, ufBMem) = unValBudget 5
      ufBStart = Constr 0 [zeroRootNode, optD Nothing, optD (Just zo1)]
      ufBSteps =
        [ Constr 0 [zo1, bytesNodeD kAA, optD Nothing, optD Nothing, optD (Just (B kAA)), inZNode, optD Nothing, optD (Just (at 0 (msPairs inZero)))]
        , Constr 1 [at 0 (msPairs inZero), bytesNodeD "t", optD Nothing, optD Nothing, optD (Just (B "t")), intNodeD 0, optD Nothing, optD Nothing, optD (Just (I 0))]
        ]
      ufBTx = mkFailLoopTx 99 [semDataV (msSum zeroOuter)] ufBCpu ufBMem Nothing Nothing 2 (valHopD (Just ufBStart) ufBSteps Nothing)

      -- Arm 36 failure C: non-MapData root List [I 1, I 2] -> drains ListFrame + 2 NodeFrames -> s = 3!
      s1 = intSum 1
      s2 = intSum 2
      lTail = prependSeq s2 emptyDataSeq
      lFull = prependSeq s1 lTail
      lSum = listSum lFull
      lNode = listNodeD lFull
      lnk1 = listLinkD s1 lTail
      lnk2 = listLinkD s2 emptyDataSeq
      lCurFull = Constr 0 [B (seqRoot lFull), I 2, I (seqCbor lFull), I (seqMem lFull)]
      lCurTail = Constr 0 [B (seqRoot lTail), I 1, I (seqCbor lTail), I (seqMem lTail)]
      fListFull = Constr 2 [lCurFull]
      fListTail = Constr 2 [lCurTail]
      fNode1 = Constr 0 [sumToData s1]
      fNode2 = Constr 0 [sumToData s2]
      stkAfterList1 = pushCountFrameM fListTail emptyValCountStackM
      (ufCCpu, ufCMem) = unValBudget 3
      ufCStart = Constr 0 [lNode, optD (Just lnk1), optD Nothing]
      ufCSteps =
        [ Constr 2 [fListFull, B emptyValCountStackM, lnk1, optD Nothing, optD Nothing]
        , Constr 2 [fNode1, B stkAfterList1, intNodeD 1, optD Nothing, optD Nothing]
        , Constr 2 [fListTail, B emptyValCountStackM, lnk2, optD Nothing, optD Nothing]
        , Constr 2 [fNode2, B emptyValCountStackM, intNodeD 2, optD Nothing, optD Nothing]
        ]
      ufCTx = mkFailLoopTx 99 [semDataV lSum] ufCCpu ufCMem Nothing Nothing 4 (valHopD (Just ufCStart) ufCSteps Nothing)

      -- Negative: Arm 36 failure on canonical empty MapData rejected!
      badEmptyFailStart = Constr 0 [Constr 2 [I 0, B emptyDataPairHash, I 1, I 4], optD Nothing, optD Nothing]
      badEmptyFailTx = mkFailLoopTx 99 [vmDataVal vEmpty] uv0Cpu uv0Mem Nothing Nothing 1 (valHopD (Just badEmptyFailStart) [] Nothing)
   in [ portSpendCase valMapLoopTitle "unValueData: 20-entry canonical MapData -> ValueConstant accepted" params2 uv20Tx True
      , portSpendCase valMapLoopTitle "unValueData: empty MapData -> empty Value in 1 hop" params2 uv0Tx True
      , portSpendCase valMapLoopTitle "unValueData: arm 36 failure (unsorted policies) accepted" params2 ufATx True
      , portSpendCase valMapLoopTitle "unValueData: arm 36 failure (zero quantity) accepted" params2 ufBTx True
      , portSpendCase valMapLoopTitle "unValueData: arm 36 failure (non-MapData List [1,2], s=3) accepted" params2 ufCTx True
      , portSpendCase valMapLoopTitle "unValueData: arm 36 failure on valid empty MapData rejected" params2 badEmptyFailTx False
      ]

-- 100 scaleValue ---------------------------------------------------------------

scaleValueTests :: [TestTree]
scaleValueTests =
  let pol i = BS.replicate 27 0x80 <> BS.singleton i
      vIn =
        mkValModel
          [ (pol 1, [("a", 2), ("b", -3), ("c", 5)])
          , (pol 2, [("x", 10), ("y", 20), ("z", 30)])
          ]
      vScaled =
        mkValModel
          [ (pol 1, [("a", 6), ("b", -9), ("c", 15)])
          , (pol 2, [("x", 30), ("y", 60), ("z", 90)])
          ]
      vEmpty = mkValModel []
      (scCpu, scMem) = scaleBudget vIn
      scSteps = scaleOkSteps vIn vScaled
      scStart = Constr 1 [I 3, I 2, B (msRoot (vmOuter vIn)), B (msRoot (vmOuter vScaled))]
      scTx = mkOkLoopTx 100 [semIntV 3, vmSemVal vIn] (vmSemVal vScaled) scCpu scMem Nothing Nothing (toInteger (length scSteps)) (valHopD (Just scStart) scSteps Nothing)

      -- O(1) scale by 0 -> empty Value in 1 hop!
      sc0Tx = mkOkLoopTx 100 [semIntV 0, vmSemVal vIn] (vmSemVal vEmpty) scCpu scMem Nothing Nothing 1 (valHopD (Just (Constr 0 [])) [] Nothing)

      -- O(1) scale empty Value by huge 2^256 -> empty Value in 1 hop!
      hugeS = (2 :: Integer) ^ (256 :: Int)
      (eCpu, eMem) = scaleBudget vEmpty
      scEmptyTx = mkOkLoopTx 100 [semIntV hugeS, vmSemVal vEmpty] (vmSemVal vEmpty) eCpu eMem Nothing Nothing 1 (valHopD (Just (Constr 0 [])) [] Nothing)

      -- Arm 36 overflow failure A: scalar = 2, qty = maxValQty
      vMax = mkValModel [(pol 1, [("a", maxValQty)])]
      (ovCpu, ovMem) = scaleBudget vMax
      pmMax = at 0 (vmPolicies vMax)
      ovStart = Constr 2 [optD (Just (I 2)), optD Nothing, I 1, B (msRoot (vmOuter vMax))]
      ovSteps =
        [ Constr 0 [at 0 (msPairs (vmOuter vMax)), I 1, B (msRoot (pmInner pmMax)), optD Nothing, B BS.empty]
        , Constr 1 [at 0 (msPairs (pmInner pmMax)), I maxValQty, optD Nothing]
        ]
      ovTx = mkFailLoopTx 100 [semIntV 2, vmSemVal vMax] ovCpu ovMem Nothing Nothing 2 (valHopD (Just ovStart) ovSteps Nothing)

      -- Arm 36 overflow failure B: huge scalar 2^256 (O(1) scOpt = None!)
      hugeFailStart = Constr 2 [optD Nothing, optD (Just (intNodeD hugeS)), I 1, B (msRoot (vmOuter vMax))]
      hugeFailTx = mkFailLoopTx 100 [semIntV hugeS, vmSemVal vMax] ovCpu ovMem Nothing Nothing 2 (valHopD (Just hugeFailStart) ovSteps Nothing)

      -- Negative: wrong scaled result rejected
      vBadScaled =
        mkValModel
          [ (pol 1, [("a", 6), ("b", -9), ("c", 16)])
          , (pol 2, [("x", 30), ("y", 60), ("z", 90)])
          ]
      badStart = Constr 1 [I 3, I 2, B (msRoot (vmOuter vIn)), B (msRoot (vmOuter vBadScaled))]
      badTx = mkOkLoopTx 100 [semIntV 3, vmSemVal vIn] (vmSemVal vBadScaled) scCpu scMem Nothing Nothing (toInteger (length scSteps)) (valHopD (Just badStart) (scaleOkSteps vIn vBadScaled) Nothing)
   in [ portSpendCase valCoinLoopTitle "scaleValue: 6-entry scale by 3 accepted" params2 scTx True
      , portSpendCase valCoinLoopTitle "scaleValue: O(1) scale by 0 -> empty Value" params2 sc0Tx True
      , portSpendCase valCoinLoopTitle "scaleValue: O(1) scale empty Value by 2^256 -> empty Value" params2 scEmptyTx True
      , portSpendCase valCoinLoopTitle "scaleValue: arm 36 int128 overflow (2 * maxValQty) accepted" params2 ovTx True
      , portSpendCase valCoinLoopTitle "scaleValue: arm 36 O(1) huge scalar 2^256 overflow accepted" params2 hugeFailTx True
      , portSpendCase valCoinLoopTitle "scaleValue: wrong scaled quantity rejected" params2 badTx False
      ]

-- Dispatcher wiring (slots 13..17 & failure_roots), size caps & .else ----------

dispatcherAndElseTests :: [TestTree]
dispatcherAndElseTests =
  let semHashes19 = [BS.replicate 28 (0xc0 + fromIntegral i) | i <- [0 .. 18 :: Int]]
      semHashAt i = ScriptHash (toBuiltin (semHashes19 !! i))
      paramsBudget19 = [List (map B semHashes19), B threadPolicyBS]
      vEmpty = mkValModel []

      mkDeferredBudgetTx tag args res outSlot =
        let (ar, ac) = argsRoot (map semRootOfVal args)
            bR = builtinValH tag 0 ac ar
            rR = semRootOfVal res
            pre = machineStateD 3 0 bR emptyEnvRootM emptyContRootM 0 100 100
            wit = builtinSuccessWitD tag args res noMaterialD
            witH = blake (serialiseD wit)
            facts = semanticRootsOf ar ac rR bR args res
            bIn = coreBoundD pre pre witH 5 31 2 facts
            bOut = coreBoundD pre pre witH 5 31 3 facts
         in mkCoreTx [] (semHashAt outSlot) bIn bOut (continueRed (verifyArm 0 0 wit))

      mkDeferredFailRootsTx tag args outSlot =
        let (ar, ac) = argsRoot (map semRootOfVal args)
            pre = machineStateD 3 0 (builtinValH tag 0 ac ar) emptyEnvRootM (h32 0x33) 0 100 100
            post = exactStateModel pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 12345 67
            wit = builtinFailureWitD tag args noMaterialD
            witH = blake (serialiseD wit)
            bIn = coreBoundD pre post witH 7 36 0 (Constr 0 [])
            bOut = coreBoundD pre post witH 7 36 1 (Constr 0 [])
         in mkCoreTx [] (failHashAt outSlot) bIn bOut (continueRed (verifyArm 0 0 wit))

      mintTx = emptyTx {mint = [(threadPolicyCs, tokName, 1)], redeemers = [(Minting threadPolicyCs, cancelRed)]}
      rewardTx = emptyTx {withdrawals = [(ScriptCredential inHash, 0)], redeemers = [(Rewarding (ScriptCredential inHash), cancelRed)]}
      elseCase title label ctx = testCase label $ do
        let script = case Map.lookup (title <> ".else") preprodScripts of
              Just s -> s
              Nothing -> error ("missing .else script: " <> show title)
            (res, _) = evaluated script (params2 <> [toData ctx])
            accepted = case res of
              Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
              _ -> False
        assertBool ("expected .else reject on " <> label) (not accepted)

      sizeCapCase title label = testCase label $ do
        let script = case Map.lookup (title <> ".spend") preprodScripts of
              Just s -> s
              Nothing -> error ("missing .spend script: " <> show title)
            sz = SBS.length (serialiseScript script)
        assertBool (label <> " size " <> show sz <> " B exceeds 15,872 B cap") (sz <= 15_872)
   in [ sizeCapCase valCoinLoopTitle "cek_core_staged_pv11_value_coin_loop.main <= 15,872 B"
      , sizeCapCase valMapLoopTitle "cek_core_staged_pv11_value_map_loop.main <= 15,872 B"
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "dispatcher: tag 92 (G1_multiScalarMul) defers budget & routes to slot 13"
          paramsBudget19
          (mkDeferredBudgetTx 92 [semIntV 1, semIntV 2] (semIntV 0) 13)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "dispatcher: tag 88 (dropList) defers budget & routes to slot 14"
          paramsBudget19
          (mkDeferredBudgetTx 88 [semIntV 1, semIntV 2] (semIntV 0) 14)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "dispatcher: tag 94 (insertCoin) defers budget & routes to slot 15 (coin_loop)"
          paramsBudget19
          (mkDeferredBudgetTx 94 [semBytesV "", semBytesV "", semIntV 0, vmSemVal vEmpty] (vmSemVal vEmpty) 15)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "dispatcher: tag 100 (scaleValue) defers budget & routes to slot 15 (coin_loop)"
          paramsBudget19
          (mkDeferredBudgetTx 100 [semIntV 0, vmSemVal vEmpty] (vmSemVal vEmpty) 15)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "dispatcher: tag 87 (expModInteger) defers budget & routes to slot 16"
          paramsBudget19
          (mkDeferredBudgetTx 87 [semIntV 2, semIntV 3, semIntV 5] (semIntV 3) 16)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "dispatcher: tag 96 (unionValue) defers budget & routes to slot 17 (map_loop)"
          paramsBudget19
          (mkDeferredBudgetTx 96 [vmSemVal vEmpty, vmSemVal vEmpty] (vmSemVal vEmpty) 17)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "dispatcher: tag 99 (unValueData) defers budget & routes to slot 17 (map_loop)"
          paramsBudget19
          (mkDeferredBudgetTx 99 [vmDataVal vEmpty] (vmSemVal vEmpty) 17)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "dispatcher: tag 94 (insertCoin) arm 36 defers halt budget & routes to slot 5 (coin_loop)"
          params2FailureRoots
          (mkDeferredFailRootsTx 94 [semBytesV "", semBytesV "", semIntV 1, vmSemVal vEmpty] 5)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "dispatcher: tag 100 (scaleValue) arm 36 defers halt budget & routes to slot 5 (coin_loop)"
          params2FailureRoots
          (mkDeferredFailRootsTx 100 [semIntV 2, vmSemVal vEmpty] 5)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "dispatcher: tag 96 (unionValue) arm 36 defers halt budget & routes to slot 6 (map_loop)"
          params2FailureRoots
          (mkDeferredFailRootsTx 96 [vmSemVal vEmpty, vmSemVal vEmpty] 6)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "dispatcher: tag 97 (valueContains) arm 36 defers halt budget & routes to slot 6 (map_loop)"
          params2FailureRoots
          (mkDeferredFailRootsTx 97 [vmSemVal vEmpty, vmSemVal vEmpty] 6)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "dispatcher: tag 99 (unValueData) arm 36 defers halt budget & routes to slot 6 (map_loop)"
          params2FailureRoots
          (mkDeferredFailRootsTx 99 [vmDataVal vEmpty] 6)
          True
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "dispatcher neg: tag 94 (insertCoin) routed to slot 6 (map_loop) rejected"
          params2FailureRoots
          (mkDeferredFailRootsTx 94 [semBytesV "", semBytesV "", semIntV 1, vmSemVal vEmpty] 6)
          False
      , portSpendCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "dispatcher neg: tag 96 (unionValue) routed to slot 5 (coin_loop) rejected"
          params2FailureRoots
          (mkDeferredFailRootsTx 96 [vmSemVal vEmpty, vmSemVal vEmpty] 5)
          False
      , elseCase valCoinLoopTitle "cek_core_staged_pv11_value_coin_loop.else rejects minting" (mintingContext mintTx threadPolicyCs)
      , elseCase valCoinLoopTitle "cek_core_staged_pv11_value_coin_loop.else rejects rewarding" (rewardingContext rewardTx (ScriptCredential inHash))
      , elseCase valMapLoopTitle "cek_core_staged_pv11_value_map_loop.else rejects minting" (mintingContext mintTx threadPolicyCs)
      , elseCase valMapLoopTitle "cek_core_staged_pv11_value_map_loop.else rejects rewarding" (rewardingContext rewardTx (ScriptCredential inHash))
      ]
