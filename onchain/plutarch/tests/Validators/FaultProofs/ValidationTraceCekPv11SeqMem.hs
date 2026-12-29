{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Direct Plutarch unit & multi-hop execution tests for Wave-5 CEK loop
validators:

* @fraud_proofs/validation_trace/cek_core_staged_pv11_seq_loop.main@
  ('vtCekCoreStagedPv11SeqLoop': @dropList@ tag 88, @indexArray@ tag 91
  arm 31 success + arm 36 OOB failure);
* @fraud_proofs/validation_trace/cek_core_semantic_memory_loop.main@
  ('vtCekCoreSemanticMemoryLoop': 6c recursive multi-hop @ExMemory@ fold over
  arbitrary nested Plutus V3 constant types, semantic list\/pair builtins, and
  PV11 @CaseConstant@).

Asserts Plutus V3 PV11 deserialisation, script size @< 15,872 B@, and Cardano
L1 ExUnits ceilings (@<= 10B CPU@ and @<= 14M MEM@) on every accepting hop.
-}
module Validators.FaultProofs.ValidationTraceCekPv11SeqMem (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Kernels.VmWitness1Model qualified as VmW
import Midgard.Env (preprodTesting)
import Midgard.FaultProof.ValidationTrace.CekCorePv11SeqMem (
  vtCekCoreSemanticMemoryLoop,
  vtCekCoreStagedPv11SeqLoop,
 )
import Midgard.FaultProof.ValidationTrace.Core (phaseCek)
import Midgard.Scripts (compiled)
import Plutarch.Script (Script, serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (
  Data (..),
  MajorProtocolVersion (MajorProtocolVersion),
  ScriptHash (..),
  ScriptPurpose (Spending),
  TxInInfo (..),
  TxOut (..),
  deserialiseScript,
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (evaluated, preprodScripts, units)
import Testing.Tx (Tx (..), spendingContext)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTraceCekCore1Model
import Validators.FaultProofs.ValidationTraceCekRestModel qualified as RestM
import Validators.FaultProofs.ValidationTraceNativeScriptsModel qualified as NsM

-- Compiled scripts & direct evaluation harness ---------------------------------

seqLoopScript, memLoopScript :: Script
seqLoopScript = compiled (vtCekCoreStagedPv11SeqLoop preprodTesting)
memLoopScript = compiled (vtCekCoreSemanticMemoryLoop preprodTesting)
{-# NOINLINE seqLoopScript #-}
{-# NOINLINE memLoopScript #-}

params2 :: [Data]
params2 = [B settleHashBS, B threadPolicyBS]

checkScriptValid :: String -> Script -> TestTree
checkScriptValid label scr = testCase (label <> ": PV11 V3 decode & size < 15,872 B") $ do
  let bytes = serialiseScript scr
      sz = SBS.length bytes
  case deserialiseScript (MajorProtocolVersion 11) bytes of
    Left err -> assertFailure (label <> " failed PV11 V3 deserialise: " <> show err)
    Right _ -> pure ()
  assertBool
    (label <> " exceeds 15,872 B size bound: " <> show sz <> " B")
    (sz < 15_872)

runScriptWith :: Script -> String -> [Data] -> Tx -> Bool -> TestTree
runScriptWith scr label ps tx expectAccept = testCase label $ do
  let ctx = spendingContext tx ownRefV3
      (res, ExBudget cpu mem) = evaluated scr (ps <> [toData ctx])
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

runCase :: Script -> String -> Tx -> Bool -> TestTree
runCase scr label tx expectAccept = runScriptWith scr label params2 tx expectAccept

runPreprod :: Text -> String -> [Data] -> Tx -> Bool -> TestTree
runPreprod title label ps tx expectAccept =
  let scr = case Map.lookup (title <> ".spend") preprodScripts of
        Just s -> s
        Nothing -> error ("runPreprod: missing " <> show title)
   in runScriptWith scr label ps tx expectAccept

dupSiblingOf :: Tx -> Tx
dupSiblingOf tx = case (tx.inputs, tx.outputs) of
  ([TxInInfo _ inOut], [TxOut addr _ dat rs]) ->
    tx
      { inputs = [TxInInfo ownRefV3 inOut, TxInInfo (refOf 51) inOut]
      , outputs = [TxOut addr (threadVal 2_000_000) dat rs]
      }
  _ -> error "dupSiblingOf: expected single input and output"

-- Independent Haskell models for spines, PV11 budgets, and 6c Merkle stack -----

hopAct :: Integer -> Integer -> Data -> Integer -> Data -> Data
hopAct inIdx outIdx wit end hop = Constr 0 [I inIdx, I outIdx, wit, I end, hop]

seqHopD :: Maybe Data -> Data -> Data
seqHopD startOpt body = Constr 0 [optD startOpt, body]

seqStartD :: Data -> Maybe Data -> Data -> ByteString -> Data
seqStartD srcNode firstLinkOpt intNode rawInt =
  Constr 0 [srcNode, optD firstLinkOpt, intNode, B rawInt]

branchRootM :: ByteString -> ByteString -> Integer -> ByteString
branchRootM l r len =
  blake ("MidgardCekBlobBranchV1\x83\x58\x20" <> l <> "\x58\x20" <> r <> cborUint len)

flatLeftSpineModel :: ByteString -> (ByteString, [ByteString])
flatLeftSpineModel bs =
  let total = toInteger (BS.length bs)
      chunks = chunksOf bs
      chunk0 = case chunks of
        (c : _) -> c
        [] -> BS.empty
      leaves = map chunkRootModel chunks
      step _ [] _ = []
      step _ [x] _ = [x]
      step off (l : r : rest) w =
        let next = off + 2 * w
            end = min next total
         in branchRootM l r (end - off) : step next rest w
      spine [_] _ = []
      spine (l : r : rest) w = r : spine (step 0 (l : r : rest) w) (2 * w)
      spine [] _ = []
   in (chunk0, spine leaves (toInteger chunkBytesM))

seqStartHugeD :: Data -> Maybe Data -> Data -> ByteString -> [ByteString] -> Data
seqStartHugeD srcNode firstLinkOpt intNode chunk0 rightSibs =
  Constr 1 [srcNode, optD firstLinkOpt, intNode, B chunk0, List (map B rightSibs)]

seqWalkStateD ::
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Maybe Data ->
  Data
seqWalkStateD curR curL curCl curM remS dropped cs elemTc subOpt =
  Constr 0 [B curR, I curL, I curCl, I curM, I remS, I dropped, I cs, B elemTc, optD subOpt]

subMemStateD :: Maybe Data -> ByteString -> Integer -> Integer -> Data
subMemStateD targetSumOpt sRoot sDepth sAcc =
  Constr 0 [optD targetSumOpt, B sRoot, I sDepth, I sAcc]

seqFailHopD :: Data -> Maybe Data -> Maybe Data -> ByteString -> Data
seqFailHopD arrNode firstLinkOpt idxNodeOpt rawIdx =
  Constr 0 [arrNode, optD firstLinkOpt, optD idxNodeOpt, B rawIdx]

memStackDomainM :: ByteString
memStackDomainM = "MidgardCekMemStackV1"

emptyMemStackRootM :: ByteString
emptyMemStackRootM = blake (memStackDomainM <> "\x80")

cborShortBytesM :: ByteString -> ByteString
cborShortBytesM bs =
  let n = BS.length bs
   in if n < 24
        then BS.cons (fromIntegral (0x40 + n)) bs
        else BS.cons 0x58 (BS.cons (fromIntegral n) bs)

memStackHashM :: Integer -> ByteString -> ByteString -> Integer -> ByteString -> ByteString
memStackHashM fk tc nr rl tr =
  blake $
    memStackDomainM
      <> "\x85"
      <> cborUint fk
      <> cborShortBytesM tc
      <> cborItem nr
      <> cborUint rl
      <> cborItem tr

memFrameD :: Integer -> ByteString -> ByteString -> Integer -> ByteString -> Data
memFrameD fk tc nr rl tr = Constr 0 [I fk, B tc, B nr, I rl, B tr]

memFoldStateD :: ByteString -> Data -> ByteString -> Integer -> Integer -> Data
memFoldStateD tc s sr sd acc = Constr 0 [B tc, s, B sr, I sd, I acc]

caseMemFoldStateD :: ByteString -> Data -> ByteString -> Integer -> Integer -> ByteString -> Data -> Data
caseMemFoldStateD tc1 s1 sr sd acc tc2 s2 =
  Constr 1 [B tc1, s1, B sr, I sd, I acc, B tc2, s2]

memHopD :: Maybe Data -> [Data] -> Data
memHopD startOpt ops = Constr 0 [optD startOpt, List ops]

memStartD :: Data -> [Data] -> Data
memStartD srcNode links = Constr 0 [srcNode, List links]

-- | Build all suffix @SeqSum@s (length @n + 1@) and @DataListNodeV1@ links (length @n@).
buildListSpine :: [Sum] -> ([SeqSum], [Data])
buildListSpine [] = ([emptyDataSeq], [])
buildListSpine (s : rest) =
  case buildListSpine rest of
    (suf@(tl : _), links) ->
      let hdSeq = prependSeq s tl
       in (hdSeq : suf, listLinkD s tl : links)
    ([], _) -> error "buildListSpine: impossible empty suffix list"

-- | Build all suffix @(root, len, pcl, mem)@ tuples and @DataPairNodeV1@ links for a map.
buildPairSpine :: [(Sum, Sum)] -> (Sum, Data, [Data], [(ByteString, Integer, Integer, Integer)])
buildPairSpine ps =
  let go [] = ([], [(emptyDataPairHash, 0 :: Integer, 0 :: Integer, 0 :: Integer)])
      go ((ks, vs) : rest) =
        case go rest of
          (links, sufs@((tr, tlen, tcl, tm) : _)) ->
            let len = tlen + 1
                pcl = sumCbor ks + sumCbor vs + tcl
                m = sumMem ks + sumMem vs + tm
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
             in (pairNodeD ks vs tr len pcl m : links, (r, len, pcl, m) : sufs)
          (_, []) -> error "buildPairSpine: impossible empty suffix list"
   in case go ps of
        (allLinks, allSufs@((pr, plen, ppcl, pm) : _)) ->
          let hdrLen
                | plen < 24 = 1 :: Integer
                | plen < 256 = 2
                | plen < 65536 = 3
                | otherwise = 5
              cl = hdrLen + ppcl
              m = 4 + pm
              mapRoot = blake ("MidgardCekDataNodeV1\x85\x02" <> cborUint plen <> cborItem pr <> cborUint cl <> cborUint m)
           in (Sum mapRoot cl m, Constr 2 [I plen, B pr, I cl, I m], allLinks, allSufs)
        (_, []) -> error "buildPairSpine: impossible empty suffix list"

dropListCpuM :: Integer -> Integer
dropListCpuM cnt =
  let s = min (abs cnt) int64MaxM
   in min (116711 + s * 1957) int64MaxM

mkSemBuiltinEnvWith ::
  Data ->
  Integer ->
  [Data] ->
  Data ->
  Integer ->
  Integer ->
  (Data, Data, Data, ByteString, Data)
mkSemBuiltinEnvWith mat tag args res cpuDelta memDelta =
  let rootOf (Constr 1 [B tc, Constr 0 [B r, I cl, I _], I m]) = constantHash (chunkRootModel tc) r cl r m
      rootOf other = error ("mkSemBuiltinEnv.rootOf: " <> show other)
      (aR, aC) = argsRoot (map rootOf args)
      bR = builtinValH tag 0 aC aR
      rR = rootOf res
      pre = machineStateD 3 0 bR emptyEnvRootM emptyContRootM 0 1000 100
      post = machineStateD 1 0 rR emptyEnvRootM emptyContRootM 0 (1000 + cpuDelta) (100 + memDelta)
      wit = builtinSuccessWitD tag args res mat
      witH = blake (serialiseD wit)
      facts = semanticRootsOf aR aC rR bR args res
   in (pre, post, wit, witH, facts)

mkSemBuiltinEnv ::
  Integer ->
  [Data] ->
  Data ->
  Integer ->
  Integer ->
  (Data, Data, Data, ByteString, Data)
mkSemBuiltinEnv = mkSemBuiltinEnvWith noMaterialD

stagedMemMat :: Data
stagedMemMat = Constr 1 []

mkSemFailEnv ::
  Integer ->
  [Data] ->
  Integer ->
  Integer ->
  (Data, Data, Data, ByteString)
mkSemFailEnv tag args cpuDelta memDelta =
  let rootOf (Constr 0 [Constr 0 [B tc, B pc]]) =
        let p = deserialiseD pc
            s = case p of
              I n -> intSum n
              _ -> error "mkSemFailEnv: non-int inline"
            m = case p of
              I n -> integerMemoryModel n
              _ -> error "mkSemFailEnv: non-int mem"
         in constantHash (chunkRootModel tc) (sumRoot s) (sumCbor s) (sumRoot s) m
      rootOf (Constr 1 [B tc, Constr 0 [B r, I cl, I _], I m]) = constantHash (chunkRootModel tc) r cl r m
      rootOf other = error ("mkSemFailEnv.rootOf: " <> show other)
      (aR, aC) = argsRoot (map rootOf args)
      bR = builtinValH tag 0 aC aR
      pre = machineStateD 3 0 bR emptyEnvRootM emptyContRootM 0 1000 100
      post = exactStateModel pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 cpuDelta memDelta
      wit = builtinFailureWitD tag args noMaterialD
      witH = blake (serialiseD wit)
   in (pre, post, wit, witH)

-- Test suite 1: cek_core_staged_pv11_seq_loop (tags 88 & 91) -------------------

dropListTests :: [TestTree]
dropListTests =
  let listBsTc = "\x9f\x05\x01\xff"
      listStrTc = "\x9f\x05\x02\xff"
      -- 50 ByteStrings of 300 bytes each = 15,000 B (> 10 KB!)
      elems50 = [patternBytes 300 (fromIntegral i) | i <- [0 .. 49 :: Int]]
      sums50 = [bytesSum 300 (flatRootModel bs) | bs <- elems50]
      (sufs50, links50) = buildListSpine sums50
      fullSeq50 = sufs50 !! 0
      fullListSum50 = listSum fullSeq50
      fullListNode50 = listNodeD fullSeq50
      elemMem300 = bytesMemoryModel 300 -- (300 - 1) `div` 8 + 1 = 38
      fullMem50 = 50 * elemMem300
      srcVal50 = semV listBsTc (sumToData fullListSum50) fullMem50
      emptyListVal = semV listBsTc (sumToData (listSum emptyDataSeq)) 0

      -- 1a. O(1) count = 0
      (pre0, post0, wit0, witH0, facts0) = mkSemBuiltinEnv 88 [semIntV 0, srcVal50] srcVal50 (dropListCpuM 0) 4
      hop0 = seqHopD (Just (seqStartD fullListNode50 (Just (links50 !! 0)) (intNodeD 0) (serialiseD (I 0)))) (Constr 0 [List [], List []])
      tx0 = mkCoreTx [] settleHash (coreBoundD pre0 post0 witH0 5 31 3 facts0) (coreBoundD pre0 post0 witH0 5 31 4 facts0) (continueRed (hopAct 0 0 wit0 1 hop0))

      -- 1b. O(1) count = -3 (negative count charges abs(-3) = 3!)
      (preNeg, postNeg, witNeg, witHNeg, factsNeg) = mkSemBuiltinEnv 88 [semIntV (-3), srcVal50] srcVal50 (dropListCpuM (-3)) 4
      hopNeg = seqHopD (Just (seqStartD fullListNode50 (Just (links50 !! 0)) (intNodeD (-3)) (serialiseD (I (-3))))) (Constr 0 [List [], List []])
      txNeg = mkCoreTx [] settleHash (coreBoundD preNeg postNeg witHNeg 5 31 3 factsNeg) (coreBoundD preNeg postNeg witHNeg 5 31 4 factsNeg) (continueRed (hopAct 0 0 witNeg 1 hopNeg))

      -- 1c. O(1) count = 50 >= len (returns empty list, mem 0)
      (preAll, postAll, witAll, witHAll, factsAll) = mkSemBuiltinEnv 88 [semIntV 50, srcVal50] emptyListVal (dropListCpuM 50) 4
      hopAll = seqHopD (Just (seqStartD fullListNode50 (Just (links50 !! 0)) (intNodeD 50) (serialiseD (I 50)))) (Constr 0 [List [], List []])
      txAll = mkCoreTx [] settleHash (coreBoundD preAll postAll witHAll 5 31 3 factsAll) (coreBoundD preAll postAll witHAll 5 31 4 factsAll) (continueRed (hopAct 0 0 witAll 1 hopAll))

      -- 1d. Multi-hop count = 40 on 50-element >10 KB List<ByteString> (2 hops: 32 + 8)
      remSeq10 = sufs50 !! 40
      resVal10 = semV listBsTc (sumToData (listSum remSeq10)) (10 * elemMem300)
      (pre40, post40, wit40, witH40, facts40) = mkSemBuiltinEnv 88 [semIntV 40, srcVal50] resVal10 (dropListCpuM 40) 4
      suf32 = sufs50 !! 32
      stAfter32 =
        seqWalkStateD
          (seqRoot suf32)
          (seqLen suf32)
          (seqCbor suf32)
          (seqMem suf32)
          8
          (32 * elemMem300)
          40
          bytesTypeCborM
          Nothing
      hop40A = seqHopD (Just (seqStartD fullListNode50 (Just (links50 !! 0)) (intNodeD 40) (serialiseD (I 40)))) (Constr 0 [List (take 32 links50), List []])
      hop40B = seqHopD Nothing (Constr 0 [List (take 8 (drop 32 links50)), List []])
      bound40InA = coreBoundD pre40 post40 witH40 5 31 3 facts40
      bound40Mid = coreBoundD pre40 post40 witH40 5 31 3 (loopFactsD facts40 32 stAfter32)
      bound40Out = coreBoundD pre40 post40 witH40 5 31 4 facts40
      tx40Hop0 = mkCoreTx [] inHash bound40InA bound40Mid (continueRed (hopAct 0 0 wit40 32 hop40A))
      tx40Hop1 = mkCoreTx [] settleHash bound40Mid bound40Out (continueRed (hopAct 0 0 wit40 40 hop40B))

      -- 1e. dropList on List<String> (headNodes O(1) len/4 path: 3 strings, drop 2)
      strs3 = [BS.replicate 20 0x61, BS.replicate 40 0x62, BS.replicate 60 0x63]
      strSums3 = [bytesSum (toInteger (BS.length s)) (flatRootModel s) | s <- strs3]
      strNodes3 = [bytesNodeD s | s <- strs3]
      (strSufs3, strLinks3) = buildListSpine strSums3
      strSrcV = semV listStrTc (sumToData (listSum (strSufs3 !! 0))) (5 + 10 + 15)
      strResV = semV listStrTc (sumToData (listSum (strSufs3 !! 2))) 15
      (preS, postS, witS, witHS, factsS) = mkSemBuiltinEnv 88 [semIntV 2, strSrcV] strResV (dropListCpuM 2) 4
      hopS = seqHopD (Just (seqStartD (listNodeD (strSufs3 !! 0)) (Just (strLinks3 !! 0)) (intNodeD 2) (serialiseD (I 2)))) (Constr 0 [List (take 2 strLinks3), List (take 2 strNodes3)])
      txStrDrop = mkCoreTx [] settleHash (coreBoundD preS postS witHS 5 31 3 factsS) (coreBoundD preS postS witHS 5 31 4 factsS) (continueRed (hopAct 0 0 witS 2 hopS))

      -- 1f. O(1) huge-count (|n| >= 2^64, > 9,215 B CBOR) short-circuit via SeqStartV1 Constr 1
      hugePos = (2 :: Integer) ^ (80000 :: Int)
      hugeNeg = negate hugePos
      (hugePosC0, hugePosSibs) = flatLeftSpineModel (serialiseD (I hugePos))
      (hugeNegC0, hugeNegSibs) = flatLeftSpineModel (serialiseD (I hugeNeg))
      (preHP, postHP, witHP, witHHP, factsHP) = mkSemBuiltinEnv 88 [semIntV hugePos, srcVal50] emptyListVal (dropListCpuM hugePos) 4
      hopHP = seqHopD (Just (seqStartHugeD fullListNode50 (Just (links50 !! 0)) (intNodeD hugePos) hugePosC0 hugePosSibs)) (Constr 0 [List [], List []])
      txHugePos = mkCoreTx [] settleHash (coreBoundD preHP postHP witHHP 5 31 3 factsHP) (coreBoundD preHP postHP witHHP 5 31 4 factsHP) (continueRed (hopAct 0 0 witHP 1 hopHP))
      (preHN, postHN, witHN, witHHN, factsHN) = mkSemBuiltinEnv 88 [semIntV hugeNeg, srcVal50] srcVal50 (dropListCpuM hugeNeg) 4
      hopHN = seqHopD (Just (seqStartHugeD fullListNode50 (Just (links50 !! 0)) (intNodeD hugeNeg) hugeNegC0 hugeNegSibs)) (Constr 0 [List [], List []])
      txHugeNeg = mkCoreTx [] settleHash (coreBoundD preHN postHN witHHN 5 31 3 factsHN) (coreBoundD preHN postHN witHHN 5 31 4 factsHN) (continueRed (hopAct 0 0 witHN 1 hopHN))
      -- Negatives: flipped sign result on hugePos & tampered right sibling
      (preHPFlip, postHPFlip, witHPFlip, witHHPFlip, factsHPFlip) = mkSemBuiltinEnv 88 [semIntV hugePos, srcVal50] srcVal50 (dropListCpuM hugePos) 4
      txHugePosFlip = mkCoreTx [] settleHash (coreBoundD preHPFlip postHPFlip witHHPFlip 5 31 3 factsHPFlip) (coreBoundD preHPFlip postHPFlip witHHPFlip 5 31 4 factsHPFlip) (continueRed (hopAct 0 0 witHPFlip 1 hopHP))
      badSibs = case hugePosSibs of (_ : rest) -> h32 0xef : rest; [] -> [h32 0xef]
      hopHPBadSib = seqHopD (Just (seqStartHugeD fullListNode50 (Just (links50 !! 0)) (intNodeD hugePos) hugePosC0 badSibs)) (Constr 0 [List [], List []])
      txHugeBadSib = mkCoreTx [] settleHash (coreBoundD preHP postHP witHHP 5 31 3 factsHP) (coreBoundD preHP postHP witHHP 5 31 4 factsHP) (continueRed (hopAct 0 0 witHP 1 hopHPBadSib))

      -- Negatives for dropList
      -- Wrong end cursor (39 instead of 40) on hop 1
      txBadEnd = mkCoreTx [] settleHash bound40Mid bound40Out (continueRed (hopAct 0 0 wit40 39 hop40B))
      -- Off-by-one result memory
      badResVal10 = semV listBsTc (sumToData (listSum remSeq10)) (10 * elemMem300 - 1)
      (preBM, postBM, witBM, witHBM, factsBM) = mkSemBuiltinEnv 88 [semIntV 40, srcVal50] badResVal10 (dropListCpuM 40) 4
      txBadMem =
        mkCoreTx
          []
          settleHash
          (coreBoundD preBM postBM witHBM 5 31 3 (loopFactsD factsBM 32 stAfter32))
          (coreBoundD preBM postBM witHBM 5 31 4 factsBM)
          (continueRed (hopAct 0 0 witBM 40 hop40B))
      -- Off-by-one dropList CPU budget
      (preBB, postBB, witBB, witHBB, factsBB) = mkSemBuiltinEnv 88 [semIntV 40, srcVal50] resVal10 (dropListCpuM 40 - 1) 4
      txBadBud =
        mkCoreTx
          []
          settleHash
          (coreBoundD preBB postBB witHBB 5 31 3 (loopFactsD factsBB 32 stAfter32))
          (coreBoundD preBB postBB witHBB 5 31 4 factsBB)
          (continueRed (hopAct 0 0 witBB 40 hop40B))
      -- Cancel redeemer & D2 duplicate sibling input
      txCancel = tx0 {redeemers = [(Spending ownRefV3, cancelRed)]}
      txDup = dupSiblingOf tx0
   in [ runCase seqLoopScript "dropList O(1) count = 0 on >10 KB List<ByteString>" tx0 True
      , runCase seqLoopScript "dropList O(1) count = -3 charges abs(-3) = 3" txNeg True
      , runCase seqLoopScript "dropList O(1) count = 50 >= len returns empty list" txAll True
      , runCase seqLoopScript "dropList multi-hop count = 40 hop 0 (32 links -> self)" tx40Hop0 True
      , runCase seqLoopScript "dropList multi-hop count = 40 hop 1 (8 links -> settle)" tx40Hop1 True
      , runCase seqLoopScript "dropList on List<String> (headNodes len/4 path)" txStrDrop True
      , runCase seqLoopScript "dropList O(1) huge +2^80000 (>10 KB CBOR) returns empty list" txHugePos True
      , runCase seqLoopScript "dropList O(1) huge -2^80000 (>10 KB CBOR) returns source list" txHugeNeg True
      , runCase seqLoopScript "dropList negative: huge +2^80000 claiming source list rejected" txHugePosFlip False
      , runCase seqLoopScript "dropList negative: huge +2^80000 tampered right sibling rejected" txHugeBadSib False
      , runCase seqLoopScript "dropList negative: wrong end cursor rejected" txBadEnd False
      , runCase seqLoopScript "dropList negative: off-by-one result.memory rejected" txBadMem False
      , runCase seqLoopScript "dropList negative: off-by-one CPU budget rejected" txBadBud False
      , runCase seqLoopScript "dropList negative: Cancel redeemer rejected" txCancel False
      , runCase seqLoopScript "dropList negative: D2 duplicate sibling input rejected" txDup False
      ]

indexArrayTests :: [TestTree]
indexArrayTests =
  let arrBsTc = "\x9f\x0c\x01\xff"
      arrStrTc = "\x9f\x0c\x02\xff"
      arrListStrTc = "\x9f\x0c\x05\x02\xff"
      listStrTc = "\x9f\x05\x02\xff"
      -- 40 ByteStrings of 300 bytes each = 12,000 B (> 10 KB!)
      elems40 = [patternBytes 300 (fromIntegral (i + 10)) | i <- [0 .. 39 :: Int]]
      sums40 = [bytesSum 300 (flatRootModel bs) | bs <- elems40]
      (sufs40, links40) = buildListSpine sums40
      fullSeq40 = sufs40 !! 0
      arrNode40 = listNodeD fullSeq40
      arrVal40 = semV arrBsTc (sumToData (listSum fullSeq40)) 40

      -- 2a. Multi-hop indexArray idx = 35 on 40-element >10 KB Array<ByteString> (2 hops: 32 + 4)
      elemMem300 = bytesMemoryModel 300
      res35 = semV bytesTypeCborM (sumToData (sums40 !! 35)) elemMem300
      (pre35, post35, wit35, witH35, facts35) = mkSemBuiltinEnv 91 [arrVal40, semIntV 35] res35 232010 32
      suf32 = sufs40 !! 32
      stIdx32 =
        seqWalkStateD
          (seqRoot suf32)
          (seqLen suf32)
          (seqCbor suf32)
          (seqMem suf32)
          4
          0
          0
          bytesTypeCborM
          Nothing
      hop35A = seqHopD (Just (seqStartD arrNode40 (Just (links40 !! 0)) (intNodeD 35) (serialiseD (I 35)))) (Constr 0 [List (take 32 links40), List []])
      hop35B = seqHopD Nothing (Constr 0 [List (take 4 (drop 32 links40)), List []])
      b35In = coreBoundD pre35 post35 witH35 5 31 3 facts35
      b35Mid = coreBoundD pre35 post35 witH35 5 31 3 (loopFactsD facts35 32 stIdx32)
      b35Out = coreBoundD pre35 post35 witH35 5 31 4 facts35
      tx35Hop0 = mkCoreTx [] inHash b35In b35Mid (continueRed (hopAct 0 0 wit35 32 hop35A))
      tx35Hop1 = mkCoreTx [] settleHash b35Mid b35Out (continueRed (hopAct 0 0 wit35 36 hop35B))

      -- 2b. indexArray on Array<String> (1-node-open target BytesData)
      strs3 = [BS.replicate 16 0x61, BS.replicate 28 0x62, BS.replicate 44 0x63]
      strSums3 = [bytesSum (toInteger (BS.length s)) (flatRootModel s) | s <- strs3]
      (strSufs3, strLinks3) = buildListSpine strSums3
      arrStrVal = semV arrStrTc (sumToData (listSum (strSufs3 !! 0))) 3
      strRes2 = semV stringTypeCborM (sumToData (strSums3 !! 2)) (44 `div` 4)
      (preAS, postAS, witAS, witHAS, factsAS) = mkSemBuiltinEnv 91 [arrStrVal, semIntV 2] strRes2 232010 32
      hopAS = seqHopD (Just (seqStartD (listNodeD (strSufs3 !! 0)) (Just (strLinks3 !! 0)) (intNodeD 2) (serialiseD (I 2)))) (Constr 0 [List strLinks3, List [bytesNodeD (strs3 !! 2)]])
      txArrStr = mkCoreTx [] settleHash (coreBoundD preAS postAS witHAS 5 31 3 factsAS) (coreBoundD preAS postAS witHAS 5 31 4 factsAS) (continueRed (hopAct 0 0 witAS 3 hopAS))

      -- 2c. indexArray on nested Array<List<String>> (embedded 6c sub-fold across 2 hops!)
      nestedListSum = listSum (strSufs3 !! 0)
      nestedListNode = listNodeD (strSufs3 !! 0)
      (nestSufs, nestLinks) = buildListSpine [nestedListSum]
      arrNestVal = semV arrListStrTc (sumToData (listSum (nestSufs !! 0))) 1
      nestResVal = semV listStrTc (sumToData nestedListSum) (4 + 7 + 11)
      (preN, postN, witN, witHN, factsN) = mkSemBuiltinEnv 91 [arrNestVal, semIntV 0] nestResVal 232010 32
      subRoot0 = memStackHashM 0 listStrTc (sumRoot nestedListSum) 0 emptyMemStackRootM
      stNestSub =
        seqWalkStateD
          emptyDataListRootM
          0
          0
          0
          0
          0
          0
          listStrTc
          (Just (subMemStateD (Just (sumToData nestedListSum)) subRoot0 1 0))
      hopNest0 = seqHopD (Just (seqStartD (listNodeD (nestSufs !! 0)) (Just (nestLinks !! 0)) (intNodeD 0) (serialiseD (I 0)))) (Constr 0 [List nestLinks, List []])
      -- Sub-fold hop 1: op 0 expands NodeFrame(List<String>) -> ListSpineFrame(3); op 1 peels all 3 inline String nodes!
      topNodeFrame = memFrameD 0 listStrTc (sumRoot nestedListSum) 0 emptyMemStackRootM
      spineFrame = memFrameD 1 stringTypeCborM (seqRoot (strSufs3 !! 0)) 3 emptyMemStackRootM
      subOps =
        [ Constr 0 [topNodeFrame, nestedListNode, List []]
        , Constr 1 [spineFrame, List strLinks3, List [bytesNodeD s | s <- strs3]]
        ]
      hopNest1 = seqHopD Nothing (Constr 1 [List subOps])
      bNIn = coreBoundD preN postN witHN 5 31 3 factsN
      bNMid = coreBoundD preN postN witHN 5 31 3 (loopFactsD factsN 1 stNestSub)
      bNOut = coreBoundD preN postN witHN 5 31 4 factsN
      txNestHop0 = mkCoreTx [] inHash bNIn bNMid (continueRed (hopAct 0 0 witN 1 hopNest0))
      txNestHop1 = mkCoreTx [] settleHash bNMid bNOut (continueRed (hopAct 0 0 witN 5 hopNest1))

      -- 2d. Arm 36 OOB failures (1-hop O(1))
      -- Charged idx = 40 (compacted SemanticConstantValue)
      (preF40, postF40, witF40, witHF40) = mkSemFailEnv 91 [arrVal40, semIntV 40] 232010 32
      hopF40 = seqFailHopD arrNode40 (Just (links40 !! 0)) (Just (intNodeD 40)) (serialiseD (I 40))
      txFail40 = mkCoreTx [] settleHash (coreBoundD preF40 postF40 witHF40 7 36 1 (Constr 0 [])) (coreBoundD preF40 postF40 witHF40 7 36 2 (Constr 0 [])) (continueRed (hopAct 0 0 witF40 1 hopF40))

      -- Charged idx = -1 (inline ConstantValue)
      (preFM1, postFM1, witFM1, witHFM1) = mkSemFailEnv 91 [arrVal40, intV (-1)] 232010 32
      hopFM1 = seqFailHopD arrNode40 (Just (links40 !! 0)) Nothing BS.empty
      txFailNeg1 = mkCoreTx [] settleHash (coreBoundD preFM1 postFM1 witHFM1 7 36 1 (Constr 0 [])) (coreBoundD preFM1 postFM1 witHFM1 7 36 2 (Constr 0 [])) (continueRed (hopAct 0 0 witFM1 1 hopFM1))

      -- Uncharged idx = 2^63 (outsideInt64 -> (0, 0))
      idx2p63 = int64MaxM + 1
      (preF63, postF63, witF63, witHF63) = mkSemFailEnv 91 [arrVal40, semIntV idx2p63] 0 0
      hopF63 = seqFailHopD arrNode40 (Just (links40 !! 0)) (Just (intNodeD idx2p63)) (serialiseD (I idx2p63))
      txFail2p63 = mkCoreTx [] settleHash (coreBoundD preF63 postF63 witHF63 7 36 1 (Constr 0 [])) (coreBoundD preF63 postF63 witHF63 7 36 2 (Constr 0 [])) (continueRed (hopAct 0 0 witF63 1 hopF63))

      -- Uncharged idx = -2^63 - 1 (outsideInt64 -> (0, 0))
      idxMin63 = int64MinM - 1
      (preFM63, postFM63, witFM63, witHFM63) = mkSemFailEnv 91 [arrVal40, semIntV idxMin63] 0 0
      hopFM63 = seqFailHopD arrNode40 (Just (links40 !! 0)) (Just (intNodeD idxMin63)) (serialiseD (I idxMin63))
      txFailMin63 = mkCoreTx [] settleHash (coreBoundD preFM63 postFM63 witHFM63 7 36 1 (Constr 0 [])) (coreBoundD preFM63 postFM63 witHFM63 7 36 2 (Constr 0 [])) (continueRed (hopAct 0 0 witFM63 1 hopFM63))

      -- Uncharged huge compacted integer (> 9,215 B CBOR, empty rawIdxCbor, mem = 100 >= 6)
      hugeIntNode = Constr 4 [B (h32 0x77), I 12000, I 100]
      hugeIntRoot = blake ("MidgardCekDataNodeV1\x84\x04" <> cborItem (h32 0x77) <> cborUint 12000 <> cborUint 100)
      hugeIntVal = semV integerTypeCborM (Constr 0 [B hugeIntRoot, I 12000, I 100]) 96
      (preFH, postFH, witFH, witHFH) = mkSemFailEnv 91 [arrVal40, hugeIntVal] 0 0
      hopFH = seqFailHopD arrNode40 (Just (links40 !! 0)) (Just hugeIntNode) BS.empty
      txFailHuge = mkCoreTx [] settleHash (coreBoundD preFH postFH witHFH 7 36 1 (Constr 0 [])) (coreBoundD preFH postFH witHFH 7 36 2 (Constr 0 [])) (continueRed (hopAct 0 0 witFH 1 hopFH))

      -- Negatives for indexArray
      -- Wrong element returned (elem 34 instead of 35)
      badRes34 = semV bytesTypeCborM (sumToData (sums40 !! 34)) elemMem300
      (preBE, postBE, witBE, witHBE, factsBE) = mkSemBuiltinEnv 91 [arrVal40, semIntV 35] badRes34 232010 32
      txBadElem =
        mkCoreTx
          []
          settleHash
          (coreBoundD preBE postBE witHBE 5 31 3 (loopFactsD factsBE 32 stIdx32))
          (coreBoundD preBE postBE witHBE 5 31 4 factsBE)
          (continueRed (hopAct 0 0 witBE 36 hop35B))
      -- Off-by-one indexArray CPU budget (232009 instead of 232010)
      (preBIB, postBIB, witBIB, witHBIB, factsBIB) = mkSemBuiltinEnv 91 [arrVal40, semIntV 35] res35 232009 32
      txBadIdxBud =
        mkCoreTx
          []
          settleHash
          (coreBoundD preBIB postBIB witHBIB 5 31 3 (loopFactsD factsBIB 32 stIdx32))
          (coreBoundD preBIB postBIB witHBIB 5 31 4 factsBIB)
          (continueRed (hopAct 0 0 witBIB 36 hop35B))
      -- Arm 36 failure on IN-BOUNDS idx = 39 rejected
      (preF39, postF39, witF39, witHF39) = mkSemFailEnv 91 [arrVal40, semIntV 39] 232010 32
      hopF39 = seqFailHopD arrNode40 (Just (links40 !! 0)) (Just (intNodeD 39)) (serialiseD (I 39))
      txFailInBounds = mkCoreTx [] settleHash (coreBoundD preF39 postF39 witHF39 7 36 1 (Constr 0 [])) (coreBoundD preF39 postF39 witHF39 7 36 2 (Constr 0 [])) (continueRed (hopAct 0 0 witF39 1 hopF39))
      -- Arm 36 charging (232010, 32) on uncharged idx = 2^63 rejected
      (preFB63, postFB63, witFB63, witHFB63) = mkSemFailEnv 91 [arrVal40, semIntV idx2p63] 232010 32
      txFailBadCharge = mkCoreTx [] settleHash (coreBoundD preFB63 postFB63 witHFB63 7 36 1 (Constr 0 [])) (coreBoundD preFB63 postFB63 witHFB63 7 36 2 (Constr 0 [])) (continueRed (hopAct 0 0 witFB63 1 hopF63))
   in [ runCase seqLoopScript "indexArray multi-hop idx = 35 on >10 KB Array<ByteString> hop 0 (32 links)" tx35Hop0 True
      , runCase seqLoopScript "indexArray multi-hop idx = 35 on >10 KB Array<ByteString> hop 1 (4 links -> settle)" tx35Hop1 True
      , runCase seqLoopScript "indexArray on Array<String> (1-node-open target len/4)" txArrStr True
      , runCase seqLoopScript "indexArray on nested Array<List<String>> hop 0 (seed 6c sub-fold)" txNestHop0 True
      , runCase seqLoopScript "indexArray on nested Array<List<String>> hop 1 (complete 6c sub-fold)" txNestHop1 True
      , runCase seqLoopScript "indexArray arm 36 OOB idx = 40 charged (232010, 32)" txFail40 True
      , runCase seqLoopScript "indexArray arm 36 OOB idx = -1 inline charged (232010, 32)" txFailNeg1 True
      , runCase seqLoopScript "indexArray arm 36 OOB idx = 2^63 uncharged (0, 0)" txFail2p63 True
      , runCase seqLoopScript "indexArray arm 36 OOB idx = -2^63-1 uncharged (0, 0)" txFailMin63 True
      , runCase seqLoopScript "indexArray arm 36 OOB huge compacted int (>9KB) uncharged (0, 0)" txFailHuge True
      , runCase seqLoopScript "indexArray negative: wrong element returned rejected" txBadElem False
      , runCase seqLoopScript "indexArray negative: off-by-one CPU budget rejected" txBadIdxBud False
      , runCase seqLoopScript "indexArray arm 36 negative: in-bounds idx = 39 rejected" txFailInBounds False
      , runCase seqLoopScript "indexArray arm 36 negative: charged budget on idx = 2^63 rejected" txFailBadCharge False
      ]

-- Test suite 2: cek_core_semantic_memory_loop (6c Mode A & Mode B) -------------

semanticMemoryTests :: [TestTree]
semanticMemoryTests =
  let listStrTc = "\x9f\x05\x02\xff"
      listListStrTc = "\x9f\x05\x05\x02\xff"
      listListBsTc = "\x9f\x05\x05\x01\xff"
      listListListBsTc = "\x9f\x05\x05\x05\x01\xff"
      listBsTc = "\x9f\x05\x01\xff"
      listValTc = "\x9f\x05\x0d\xff"
      listListValTc = "\x9f\x05\x05\x0d\xff"
      valTc = "\x9f\x0d\xff"
      listG1Tc = "\x9f\x05\x09\xff"
      listListG1Tc = "\x9f\x05\x05\x09\xff"
      pairNestedTc = "\x9f\x06\x06\x01\x01\x00\xff"
      pairBsBsTc = "\x9f\x06\x01\x01\xff"
      pairOuterNestedTc = "\x9f\x06\x06\x06\x01\x01\x00\x00\xff"

      -- Helper: wrap any target SemanticConstantValue inside reachable Mode A headList (33)
      -- on a 1-element outer list List<targetTc>, yielding (pre, post, wit, witH, facts, startOpt).
      mkHeadWrap outerTc itemVal itemSum =
        let itemMem = case itemVal of Constr 1 [_, _, I m] -> m; _ -> error "mkHeadWrap"
            singleSeq = prependSeq itemSum emptyDataSeq
            singleVal = semV outerTc (sumToData (listSum singleSeq)) itemMem
            singleNode = listNodeD singleSeq
            singleLink = listLinkD itemSum emptyDataSeq
            (pre, post, wit, witH, facts) = mkSemBuiltinEnvWith stagedMemMat 33 [singleVal] itemVal 83150 32
         in (pre, post, wit, witH, facts, Just (memStartD singleNode [singleLink]))

      -- 3a. Multi-hop Mode A headList on >10 KB List<String> (40 strings x 300B = 12 KB; ExMemory = 3000)
      strs40 = [BS.replicate 300 (fromIntegral (0x41 + (i `mod` 26))) | i <- [0 .. 39 :: Int]]
      strSums40 = [bytesSum 300 (flatRootModel s) | s <- strs40]
      strNodes40 = [bytesNodeD s | s <- strs40]
      (strSufs40, strLinks40) = buildListSpine strSums40
      strListSum40 = listSum (strSufs40 !! 0)
      strListNode40 = listNodeD (strSufs40 !! 0)
      strMem40 = 40 * (300 `div` 4) -- 3000
      strSemVal40 = semV listStrTc (sumToData strListSum40) strMem40
      (preStr40, postStr40, witStr40, witHStr40, factsStr40, startStr40) =
        mkHeadWrap listListStrTc strSemVal40 strListSum40
      fStrNode0 = memFrameD 0 listStrTc (sumRoot strListSum40) 0 emptyMemStackRootM
      fStrSpine40 = memFrameD 1 stringTypeCborM (seqRoot (strSufs40 !! 0)) 40 emptyMemStackRootM
      rStrSpine25 = memStackHashM 1 stringTypeCborM (seqRoot (strSufs40 !! 15)) 25 emptyMemStackRootM
      fStrSpine25 = memFrameD 1 stringTypeCborM (seqRoot (strSufs40 !! 15)) 25 emptyMemStackRootM
      rStrSpine9 = memStackHashM 1 stringTypeCborM (seqRoot (strSufs40 !! 31)) 9 emptyMemStackRootM
      fStrSpine9 = memFrameD 1 stringTypeCborM (seqRoot (strSufs40 !! 31)) 9 emptyMemStackRootM
      hopStr0 =
        memHopD
          startStr40
          [ Constr 0 [fStrNode0, strListNode40, List []]
          , Constr 1 [fStrSpine40, List (take 15 strLinks40), List (take 15 strNodes40)]
          ]
      hopStr1 = memHopD Nothing [Constr 1 [fStrSpine25, List (take 16 (drop 15 strLinks40)), List (take 16 (drop 15 strNodes40))]]
      hopStr2 = memHopD Nothing [Constr 1 [fStrSpine9, List (drop 31 strLinks40), List (drop 31 strNodes40)]]
      stStr1 = memFoldStateD listStrTc (sumToData strListSum40) rStrSpine25 1 (15 * 75)
      stStr2 = memFoldStateD listStrTc (sumToData strListSum40) rStrSpine9 1 (31 * 75)
      bStrIn0 = coreBoundD preStr40 postStr40 witHStr40 5 31 3 factsStr40
      bStrMid1 = coreBoundD preStr40 postStr40 witHStr40 5 31 3 (loopFactsD factsStr40 16 stStr1)
      bStrMid2 = coreBoundD preStr40 postStr40 witHStr40 5 31 3 (loopFactsD factsStr40 32 stStr2)
      bStrOut = coreBoundD preStr40 postStr40 witHStr40 5 31 4 factsStr40
      txStrHop0 = mkCoreTx [] inHash bStrIn0 bStrMid1 (continueRed (hopAct 0 0 witStr40 16 hopStr0))
      txStrHop1 = mkCoreTx [] inHash bStrMid1 bStrMid2 (continueRed (hopAct 0 0 witStr40 32 hopStr1))
      txStrHop2 = mkCoreTx [] settleHash bStrMid2 bStrOut (continueRed (hopAct 0 0 witStr40 41 hopStr2))

      -- 3b. Multi-hop Mode A mkCons on List<List<ByteString>> (20 inner lists, 2 hops)
      mkInnerList i =
        let a = patternBytes 40 (fromIntegral (2 * i))
            b = patternBytes 64 (fromIntegral (2 * i + 1))
            (sufs, _) = buildListSpine [bytesSum 40 (flatRootModel a), bytesSum 64 (flatRootModel b)]
         in (listSum (sufs !! 0), listNodeD (sufs !! 0), bytesMemoryModel 40 + bytesMemoryModel 64)
      inner20 = [mkInnerList i | i <- [0 .. 19 :: Int]]
      (llSufs, llLinks) = buildListSpine [s | (s, _, _) <- inner20]
      llListSum = listSum (llSufs !! 0)
      llListNode = listNodeD (llSufs !! 0)
      llNodes = [n | (_, n, _) <- inner20]
      llPerInnerMem = bytesMemoryModel 40 + bytesMemoryModel 64 -- 5 + 8 = 13
      llTotalMem = 20 * llPerInnerMem -- 260
      (preLL, postLL, witLL, witHLL, factsLL, startLL) =
        mkHeadWrap listListListBsTc (semV listListBsTc (sumToData llListSum) llTotalMem) llListSum
      fLLNode0 = memFrameD 0 listListBsTc (sumRoot llListSum) 0 emptyMemStackRootM
      fLLSpine20 = memFrameD 1 listBsTc (seqRoot (llSufs !! 0)) 20 emptyMemStackRootM
      rLLSpine5 = memStackHashM 1 listBsTc (seqRoot (llSufs !! 15)) 5 emptyMemStackRootM
      fLLSpine5 = memFrameD 1 listBsTc (seqRoot (llSufs !! 15)) 5 emptyMemStackRootM
      hopLL0 =
        memHopD
          startLL
          [ Constr 0 [fLLNode0, llListNode, List []]
          , Constr 1 [fLLSpine20, List (take 15 llLinks), List (take 15 llNodes)]
          ]
      hopLL1 = memHopD Nothing [Constr 1 [fLLSpine5, List (drop 15 llLinks), List (drop 15 llNodes)]]
      stLLMid = memFoldStateD listListBsTc (sumToData llListSum) rLLSpine5 1 (15 * llPerInnerMem)
      bLLIn = coreBoundD preLL postLL witHLL 5 31 3 factsLL
      bLLMid = coreBoundD preLL postLL witHLL 5 31 3 (loopFactsD factsLL 16 stLLMid)
      bLLOut = coreBoundD preLL postLL witHLL 5 31 4 factsLL
      txLLHop0 = mkCoreTx [] inHash bLLIn bLLMid (continueRed (hopAct 0 0 witLL 16 hopLL0))
      txLLHop1 = mkCoreTx [] settleHash bLLMid bLLOut (continueRed (hopAct 0 0 witLL 21 hopLL1))

      -- 3c. Multi-hop Mode A mkCons on List<Value> (3 Values, 5 policies, 9 tokens)
      mkInnerTokMap n =
        let entries = [(bytesSum 4 (flatRootModel (BS.pack [0x74, 0, 0, fromIntegral j])), intSum (toInteger (j + 1))) | j <- [0 .. n - 1 :: Int]]
            (s, nd, _, _) = buildPairSpine entries
         in (s, nd)
      mkValueMap tokCounts =
        let pols =
              [ let (is, ind) = mkInnerTokMap tc
                    ks = bytesSum 28 (flatRootModel (BS.replicate 28 (fromIntegral (0x10 + idx))))
                 in ((ks, is), ind)
              | (idx, tc) <- zip [0 :: Int ..] tokCounts
              ]
            (vs, vnd, plinks, psufs) = buildPairSpine (map fst pols)
         in (vs, vnd, plinks, map snd pols, psufs)
      valSpecs = [mkValueMap [1, 2], mkValueMap [2, 1], mkValueMap [3]]
      (lvSufs, lvLinks) = buildListSpine [vs | (vs, _, _, _, _) <- valSpecs]
      lvSum = listSum (lvSufs !! 0)
      lvNode = listNodeD (lvSufs !! 0)
      (preLV, postLV, witLV, witHLV, factsLV, startLV) =
        mkHeadWrap listListValTc (semV listValTc (sumToData lvSum) 9) lvSum
      (v0Sum, v0Node, v0Links, v0Maps, v0Sufs) = valSpecs !! 0
      (v1Sum, v1Node, v1Links, v1Maps, v1Sufs) = valSpecs !! 1
      (v2Sum, v2Node, v2Links, v2Maps, v2Sufs) = valSpecs !! 2
      rV2 = memStackHashM 0 valTc (sumRoot v2Sum) 0 emptyMemStackRootM
      rV1 = memStackHashM 0 valTc (sumRoot v1Sum) 0 rV2
      rV0 = memStackHashM 0 valTc (sumRoot v0Sum) 0 rV1
      hopLV0 =
        memHopD
          startLV
          [ Constr 0 [memFrameD 0 listValTc (sumRoot lvSum) 0 emptyMemStackRootM, lvNode, List []]
          , Constr 1 [memFrameD 1 valTc (seqRoot (lvSufs !! 0)) 3 emptyMemStackRootM, List lvLinks, List []]
          ]
      stLVMid = memFoldStateD listValTc (sumToData lvSum) rV0 3 0
      (v0Pr, v0Pl, _, _) = v0Sufs !! 0
      (v1Pr, v1Pl, _, _) = v1Sufs !! 0
      (v2Pr, v2Pl, _, _) = v2Sufs !! 0
      hopLV1 =
        memHopD
          Nothing
          [ Constr 0 [memFrameD 0 valTc (sumRoot v0Sum) 0 rV1, v0Node, List []]
          , Constr 2 [memFrameD 2 valTc v0Pr v0Pl rV1, List v0Links, List v0Maps]
          , Constr 0 [memFrameD 0 valTc (sumRoot v1Sum) 0 rV2, v1Node, List []]
          , Constr 2 [memFrameD 2 valTc v1Pr v1Pl rV2, List v1Links, List v1Maps]
          , Constr 0 [memFrameD 0 valTc (sumRoot v2Sum) 0 emptyMemStackRootM, v2Node, List []]
          , Constr 2 [memFrameD 2 valTc v2Pr v2Pl emptyMemStackRootM, List v2Links, List v2Maps]
          ]
      bLVIn = coreBoundD preLV postLV witHLV 5 31 3 factsLV
      bLVMid = coreBoundD preLV postLV witHLV 5 31 3 (loopFactsD factsLV 4 stLVMid)
      bLVOut = coreBoundD preLV postLV witHLV 5 31 4 factsLV
      txLVHop0 = mkCoreTx [] inHash bLVIn bLVMid (continueRed (hopAct 0 0 witLV 4 hopLV0))
      txLVHop1 = mkCoreTx [] settleHash bLVMid bLVOut (continueRed (hopAct 0 0 witLV 12 hopLV1))

      -- 3d. Mode A fstPair (29) on Pair<Pair<Pair<ByteString, ByteString>, Integer>, Integer>
      bsA = patternBytes 100 1
      bsB = patternBytes 200 2
      sumBsA = bytesSum 100 (flatRootModel bsA)
      sumBsB = bytesSum 200 (flatRootModel bsB)
      (innerPairSufs, innerPairLinks) = buildListSpine [sumBsA, sumBsB]
      innerPairSum = smallConstrSum 0 (innerPairSufs !! 0)
      innerPairNode = smallConstrNodeD 0 (innerPairSufs !! 0)
      sumInt42 = intSum 42
      (outerPairSufs, outerPairLinks) = buildListSpine [innerPairSum, sumInt42]
      outerPairSum = smallConstrSum 0 (outerPairSufs !! 0)
      outerPairNode = smallConstrNodeD 0 (outerPairSufs !! 0)
      pairExpectedMem = bytesMemoryModel 100 + bytesMemoryModel 200 + integerMemoryModel 42
      (wrapPairSufs, wrapPairLinks) = buildListSpine [outerPairSum, sumInt42]
      wrapPairSum = smallConstrSum 0 (wrapPairSufs !! 0)
      wrapPairNode = smallConstrNodeD 0 (wrapPairSufs !! 0)
      wrapPairSemV = semV pairOuterNestedTc (sumToData wrapPairSum) (pairExpectedMem + integerMemoryModel 42)
      outerPairSemV = semV pairNestedTc (sumToData outerPairSum) pairExpectedMem
      (preDeepP, postDeepP, witDeepP, witHDeepP, factsDeepP) =
        mkSemBuiltinEnvWith stagedMemMat 29 [wrapPairSemV] outerPairSemV 141895 32
      rPInt = memStackHashM 0 integerTypeCborM (sumRoot sumInt42) 0 emptyMemStackRootM
      rPBsB = memStackHashM 0 bytesTypeCborM (sumRoot sumBsB) 0 rPInt
      hopPair =
        memHopD
          (Just (memStartD wrapPairNode wrapPairLinks))
          [ Constr 0 [memFrameD 0 pairNestedTc (sumRoot outerPairSum) 0 emptyMemStackRootM, outerPairNode, List outerPairLinks]
          , Constr 0 [memFrameD 0 pairBsBsTc (sumRoot innerPairSum) 0 rPInt, innerPairNode, List innerPairLinks]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsA) 0 rPBsB, bytesNodeD bsA, List []]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsB) 0 rPInt, bytesNodeD bsB, List []]
          , Constr 0 [memFrameD 0 integerTypeCborM (sumRoot sumInt42) 0 emptyMemStackRootM, intNodeD 42, List []]
          ]
      txPair =
        mkCoreTx
          []
          settleHash
          (coreBoundD preDeepP postDeepP witHDeepP 5 31 3 factsDeepP)
          (coreBoundD preDeepP postDeepP witHDeepP 5 31 4 factsDeepP)
          (continueRed (hopAct 0 0 witDeepP 5 hopPair))

      -- 3e. O(1) Mode A headList on List<BlsG1> (100 G1 elements -> ExMemory = 1800 in 1 op!)
      g1Dummy = BS.replicate 48 0xc0
      g1Sum = bytesSum 48 (flatRootModel g1Dummy)
      (g1Sufs, _) = buildListSpine (replicate 100 g1Sum)
      g1ListSum = listSum (g1Sufs !! 0)
      g1ListNode = listNodeD (g1Sufs !! 0)
      (preG1, postG1, witG1, witHG1, factsG1, startG1) =
        mkHeadWrap listListG1Tc (semV listG1Tc (sumToData g1ListSum) 1800) g1ListSum
      hopG1 = memHopD startG1 [Constr 0 [memFrameD 0 listG1Tc (sumRoot g1ListSum) 0 emptyMemStackRootM, g1ListNode, List []]]
      txG1 =
        mkCoreTx
          []
          settleHash
          (coreBoundD preG1 postG1 witHG1 5 31 3 factsG1)
          (coreBoundD preG1 postG1 witHG1 5 31 4 factsG1)
          (continueRed (hopAct 0 0 witG1 1 hopG1))

      -- 3f. Mode A semantic builtins (arm 31, group 5, progress 3, mat = Constr 1 [])
      -- headList (33) on >10 KB List<String>
      headStrRes = semV stringTypeCborM (sumToData (strSums40 !! 0)) 75
      (preHL, postHL, witHL, witHHL, factsHL) = mkSemBuiltinEnvWith stagedMemMat 33 [strSemVal40] headStrRes 83150 32
      hopHL =
        memHopD
          (Just (memStartD strListNode40 [strLinks40 !! 0]))
          [Constr 0 [memFrameD 0 stringTypeCborM (sumRoot (strSums40 !! 0)) 0 emptyMemStackRootM, strNodes40 !! 0, List []]]
      txHeadList =
        mkCoreTx
          []
          settleHash
          (coreBoundD preHL postHL witHHL 5 31 3 factsHL)
          (coreBoundD preHL postHL witHHL 5 31 4 factsHL)
          (continueRed (hopAct 0 0 witHL 1 hopHL))

      -- tailList (34) on >10 KB List<String>
      tailStrRes = semV listStrTc (sumToData (listSum (strSufs40 !! 1))) (strMem40 - 75)
      (preTL, postTL, witTL, witHTL, factsTL) = mkSemBuiltinEnvWith stagedMemMat 34 [strSemVal40] tailStrRes 81663 32
      txTailList =
        mkCoreTx
          []
          settleHash
          (coreBoundD preTL postTL witHTL 5 31 3 factsTL)
          (coreBoundD preTL postTL witHTL 5 31 4 factsTL)
          (continueRed (hopAct 0 0 witTL 1 hopHL))

      -- mkCons (32) is now O(1) in cek_core_semantic_list_construct and rejected here
      consNewSeq = prependSeq (strSums40 !! 0) (strSufs40 !! 0)
      consRes = semV listStrTc (sumToData (listSum consNewSeq)) (strMem40 + 75)
      (preMC, postMC, witMC, witHMC, factsMC) = mkSemBuiltinEnvWith stagedMemMat 32 [headStrRes, strSemVal40] consRes 72362 32
      txRejectMkCons =
        mkCoreTx
          []
          settleHash
          (coreBoundD preMC postMC witHMC 5 31 3 factsMC)
          (coreBoundD preMC postMC witHMC 5 31 4 factsMC)
          (continueRed (hopAct 0 0 witMC 1 hopHL))

      -- fstPair (29) on Pair<Pair<ByteString, ByteString>, Integer>
      fstPairRes = semV pairBsBsTc (sumToData innerPairSum) (bytesMemoryModel 100 + bytesMemoryModel 200)
      (preFP, postFP, witFP, witHFP, factsFP) = mkSemBuiltinEnvWith stagedMemMat 29 [outerPairSemV] fstPairRes 141895 32
      rFstB = memStackHashM 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM
      hopFP =
        memHopD
          (Just (memStartD outerPairNode outerPairLinks))
          [ Constr 0 [memFrameD 0 pairBsBsTc (sumRoot innerPairSum) 0 emptyMemStackRootM, innerPairNode, List innerPairLinks]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsA) 0 rFstB, bytesNodeD bsA, List []]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM, bytesNodeD bsB, List []]
          ]
      txFstPair =
        mkCoreTx
          []
          settleHash
          (coreBoundD preFP postFP witHFP 5 31 3 factsFP)
          (coreBoundD preFP postFP witHFP 5 31 4 factsFP)
          (continueRed (hopAct 0 0 witFP 3 hopFP))

      -- sndPair (30) on Pair<Integer, Pair<ByteString, ByteString>>
      pairIntInnerTc = "\x9f\x06\x00\x06\x01\x01\xff"
      (sndPairSufs, sndPairLinks) = buildListSpine [sumInt42, innerPairSum]
      sndPairSum = smallConstrSum 0 (sndPairSufs !! 0)
      sndPairNode = smallConstrNodeD 0 (sndPairSufs !! 0)
      sndPairSemV = semV pairIntInnerTc (sumToData sndPairSum) pairExpectedMem
      (preSP, postSP, witSP, witHSP, factsSP) = mkSemBuiltinEnvWith stagedMemMat 30 [sndPairSemV] fstPairRes 141992 32
      hopSP =
        memHopD
          (Just (memStartD sndPairNode sndPairLinks))
          [ Constr 0 [memFrameD 0 pairBsBsTc (sumRoot innerPairSum) 0 emptyMemStackRootM, innerPairNode, List innerPairLinks]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsA) 0 rFstB, bytesNodeD bsA, List []]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM, bytesNodeD bsB, List []]
          ]
      txSndPair =
        mkCoreTx
          []
          settleHash
          (coreBoundD preSP postSP witHSP 5 31 3 factsSP)
          (coreBoundD preSP postSP witHSP 5 31 4 factsSP)
          (continueRed (hopAct 0 0 witSP 3 hopSP))

      -- 3g. Mode B PV11 CaseConstant (arm 41, group 15, progress 0, material = Constr 1 []) on List<Value> across 2 hops!
      lvSemVal = semV listValTc (sumToData lvSum) 9
      brRoot = h32 0x51
      envRoot = h32 0x52
      tailCont = h32 0x53
      lvTailSum = listSum (lvSufs !! 1)
      headValRoot = semConstRoot valTc v0Sum 3
      tailValRoot = semConstRoot listValTc lvTailSum 6
      caseValSeqRoot = seqHash tailValRoot (seqHash headValRoot emptySeq 1) 2
      casePre = machineStateD 1 0 (semConstRoot listValTc lvSum 9) emptyEnvRootM (caseContH 2 brRoot envRoot tailCont) 0 500 50
      casePost = machineStateD 6 0 brRoot caseValSeqRoot (caseSelectContH envRoot tailCont 2) 0 500 50
      caseWit = Constr 41 [lvSemVal, stagedMemMat, I 2, B brRoot, B envRoot, B tailCont]
      caseWitH = blake (serialiseD caseWit)
      rCaseValSpine = memStackHashM 2 valTc v0Pr v0Pl emptyMemStackRootM
      hopCase0 =
        memHopD
          (Just (memStartD lvNode [lvLinks !! 0]))
          [Constr 0 [memFrameD 0 valTc (sumRoot v0Sum) 0 emptyMemStackRootM, v0Node, List []]]
      hopCase1 =
        memHopD
          Nothing
          [Constr 2 [memFrameD 2 valTc v0Pr v0Pl emptyMemStackRootM, List v0Links, List v0Maps]]
      stCaseMid = caseMemFoldStateD valTc (sumToData v0Sum) rCaseValSpine 1 0 listValTc (sumToData lvTailSum)
      bCaseIn = coreBoundD casePre casePost caseWitH 15 41 0 (Constr 0 [])
      bCaseMid = coreBoundD casePre casePost caseWitH 15 41 0 (loopFactsD (Constr 0 []) 1 stCaseMid)
      bCaseOut = coreBoundD casePre casePost caseWitH 15 41 1 (Constr 0 [])
      txCaseHop0 = mkCoreTx [] inHash bCaseIn bCaseMid (continueRed (hopAct 0 0 caseWit 1 hopCase0))
      txCaseHop1 = mkCoreTx [] settleHash bCaseMid bCaseOut (continueRed (hopAct 0 0 caseWit 3 hopCase1))

      -- 3h. Mode B PV11 CaseConstant (arm 41, group 15) on Pair<Pair<ByteString, ByteString>, Integer>
      casePairFstMem = bytesMemoryModel 100 + bytesMemoryModel 200
      casePairSndMem = integerMemoryModel 42
      casePairR1 = semConstRoot pairBsBsTc innerPairSum casePairFstMem
      casePairR2 = semConstRoot integerTypeCborM sumInt42 casePairSndMem
      casePairValSeqRoot = seqHash casePairR2 (seqHash casePairR1 emptySeq 1) 2
      casePairPre = machineStateD 1 0 (semConstRoot pairNestedTc outerPairSum pairExpectedMem) emptyEnvRootM (caseContH 1 brRoot envRoot tailCont) 0 500 50
      casePairPost = machineStateD 6 0 brRoot casePairValSeqRoot (caseSelectContH envRoot tailCont 2) 0 500 50
      casePairWit = Constr 41 [outerPairSemV, stagedMemMat, I 1, B brRoot, B envRoot, B tailCont]
      casePairWitH = blake (serialiseD casePairWit)
      txCasePair =
        mkCoreTx
          []
          settleHash
          (coreBoundD casePairPre casePairPost casePairWitH 15 41 0 (Constr 0 []))
          (coreBoundD casePairPre casePairPost casePairWitH 15 41 1 (Constr 0 []))
          (continueRed (hopAct 0 0 casePairWit 3 hopFP))

      -- Negatives for 6c semantic memory loop
      -- Off-by-one target memory (+1 and -1) on Mode A multi-hop List<String>
      (preSP1, postSP1, witSP1, witHSP1, factsSP1, _) =
        mkHeadWrap listListStrTc (semV listStrTc (sumToData strListSum40) (strMem40 + 1)) strListSum40
      txBadMemPlus1 =
        mkCoreTx
          []
          settleHash
          (coreBoundD preSP1 postSP1 witHSP1 5 31 3 (loopFactsD factsSP1 32 stStr2))
          (coreBoundD preSP1 postSP1 witHSP1 5 31 4 factsSP1)
          (continueRed (hopAct 0 0 witSP1 41 hopStr2))
      (preSM1, postSM1, witSM1, witHSM1, factsSM1, _) =
        mkHeadWrap listListStrTc (semV listStrTc (sumToData strListSum40) (strMem40 - 1)) strListSum40
      txBadMemMinus1 =
        mkCoreTx
          []
          settleHash
          (coreBoundD preSM1 postSM1 witHSM1 5 31 3 (loopFactsD factsSM1 32 stStr2))
          (coreBoundD preSM1 postSM1 witHSM1 5 31 4 factsSM1)
          (continueRed (hopAct 0 0 witSM1 41 hopStr2))
      -- Tampered stack root on continuation hop
      stBadRoot = memFoldStateD listStrTc (sumToData strListSum40) (h32 0xee) 1 (31 * 75)
      txBadStackRoot =
        mkCoreTx
          []
          settleHash
          (coreBoundD preStr40 postStr40 witHStr40 5 31 3 (loopFactsD factsStr40 32 stBadRoot))
          (coreBoundD preStr40 postStr40 witHStr40 5 31 4 factsStr40)
          (continueRed (hopAct 0 0 witStr40 41 hopStr2))
      -- Exceeding maxMemStepsPerHop (17 steps in 1 hop: NodeFrame + 16 inline strings)
      rStrSpine24 = memStackHashM 1 stringTypeCborM (seqRoot (strSufs40 !! 16)) 24 emptyMemStackRootM
      hopOver16 =
        memHopD
          startStr40
          [ Constr 0 [fStrNode0, strListNode40, List []]
          , Constr 1 [fStrSpine40, List (take 16 strLinks40), List (take 16 strNodes40)]
          ]
      stOver16 = memFoldStateD listStrTc (sumToData strListSum40) rStrSpine24 1 (16 * 75)
      txOver16 =
        mkCoreTx
          []
          inHash
          bStrIn0
          (coreBoundD preStr40 postStr40 witHStr40 5 31 3 (loopFactsD factsStr40 17 stOver16))
          (continueRed (hopAct 0 0 witStr40 17 hopOver16))
      -- Legacy Constr 0 material rejected on Mode A & Mode B; wrong group 11 on arm 41 rejected; dead arm 42 rejected
      (preHL0, postHL0, witHL0, witHHL0, factsHL0) = mkSemBuiltinEnv 33 [strSemVal40] headStrRes 83150 32
      txBadMatModeA =
        mkCoreTx
          []
          settleHash
          (coreBoundD preHL0 postHL0 witHHL0 5 31 3 factsHL0)
          (coreBoundD preHL0 postHL0 witHHL0 5 31 4 factsHL0)
          (continueRed (hopAct 0 0 witHL0 1 hopHL))
      caseWitMat0 = Constr 41 [lvSemVal, noMaterialD, I 2, B brRoot, B envRoot, B tailCont]
      caseWitMat0H = blake (serialiseD caseWitMat0)
      txBadMatModeB =
        mkCoreTx
          []
          inHash
          (coreBoundD casePre casePost caseWitMat0H 15 41 0 (Constr 0 []))
          (coreBoundD casePre casePost caseWitMat0H 15 41 0 (loopFactsD (Constr 0 []) 1 stCaseMid))
          (continueRed (hopAct 0 0 caseWitMat0 1 hopCase0))
      txBadGrpModeB =
        mkCoreTx
          []
          inHash
          (coreBoundD casePre casePost caseWitH 11 41 0 (Constr 0 []))
          (coreBoundD casePre casePost caseWitH 11 41 0 (loopFactsD (Constr 0 []) 1 stCaseMid))
          (continueRed (hopAct 0 0 caseWit 1 hopCase0))
      deadArm42Wit = Constr 42 [strSemVal40]
      deadArm42WitH = blake (serialiseD deadArm42Wit)
      txDeadArm42 =
        mkCoreTx
          []
          settleHash
          (coreBoundD casePre casePost deadArm42WitH 15 42 0 (Constr 0 []))
          (coreBoundD casePre casePost deadArm42WitH 15 42 1 (Constr 0 []))
          (continueRed (hopAct 0 0 deadArm42Wit 1 hopG1))
      -- Pair-link & MemOpV1 negatives (openPairNode, recursive verifyPairLinks, shared op decoding)
      hopFPBadFirst =
        memHopD
          (Just (memStartD outerPairNode [listLinkD sumBsA (outerPairSufs !! 1), outerPairLinks !! 1]))
          [ Constr 0 [memFrameD 0 pairBsBsTc (sumRoot innerPairSum) 0 emptyMemStackRootM, innerPairNode, List innerPairLinks]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsA) 0 rFstB, bytesNodeD bsA, List []]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM, bytesNodeD bsB, List []]
          ]
      txBadPairFirst =
        mkCoreTx
          []
          settleHash
          (coreBoundD preFP postFP witHFP 5 31 3 factsFP)
          (coreBoundD preFP postFP witHFP 5 31 4 factsFP)
          (continueRed (hopAct 0 0 witFP 3 hopFPBadFirst))
      hopFPBadSecond =
        memHopD
          (Just (memStartD outerPairNode [outerPairLinks !! 0, listLinkD (intSum 43) emptyDataSeq]))
          [ Constr 0 [memFrameD 0 pairBsBsTc (sumRoot innerPairSum) 0 emptyMemStackRootM, innerPairNode, List innerPairLinks]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsA) 0 rFstB, bytesNodeD bsA, List []]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM, bytesNodeD bsB, List []]
          ]
      txBadPairSecond =
        mkCoreTx
          []
          settleHash
          (coreBoundD preFP postFP witHFP 5 31 3 factsFP)
          (coreBoundD preFP postFP witHFP 5 31 4 factsFP)
          (continueRed (hopAct 0 0 witFP 3 hopFPBadSecond))
      hopFPBadRecFirst =
        memHopD
          (Just (memStartD outerPairNode outerPairLinks))
          [ Constr 0 [memFrameD 0 pairBsBsTc (sumRoot innerPairSum) 0 emptyMemStackRootM, innerPairNode, List [listLinkD sumBsB (innerPairSufs !! 1), innerPairLinks !! 1]]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsA) 0 rFstB, bytesNodeD bsA, List []]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM, bytesNodeD bsB, List []]
          ]
      txBadRecPairFirst =
        mkCoreTx
          []
          settleHash
          (coreBoundD preFP postFP witHFP 5 31 3 factsFP)
          (coreBoundD preFP postFP witHFP 5 31 4 factsFP)
          (continueRed (hopAct 0 0 witFP 3 hopFPBadRecFirst))
      hopFPBadRecSecond =
        memHopD
          (Just (memStartD outerPairNode outerPairLinks))
          [ Constr 0 [memFrameD 0 pairBsBsTc (sumRoot innerPairSum) 0 emptyMemStackRootM, innerPairNode, List [innerPairLinks !! 0, listLinkD sumBsA emptyDataSeq]]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsA) 0 rFstB, bytesNodeD bsA, List []]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM, bytesNodeD bsB, List []]
          ]
      txBadRecPairSecond =
        mkCoreTx
          []
          settleHash
          (coreBoundD preFP postFP witHFP 5 31 3 factsFP)
          (coreBoundD preFP postFP witHFP 5 31 4 factsFP)
          (continueRed (hopAct 0 0 witFP 3 hopFPBadRecSecond))
      g1TopFrame = memFrameD 0 listG1Tc (sumRoot g1ListSum) 0 emptyMemStackRootM
      mkBadOpTx badOp =
        mkCoreTx
          []
          settleHash
          (coreBoundD preG1 postG1 witHG1 5 31 3 factsG1)
          (coreBoundD preG1 postG1 witHG1 5 31 4 factsG1)
          (continueRed (hopAct 0 0 witG1 1 (memHopD startG1 [badOp])))
      txBadOpTag = mkBadOpTx (Constr 3 [g1TopFrame, g1ListNode, List []])
      txBadOpArityExtra = mkBadOpTx (Constr 0 [g1TopFrame, g1ListNode, List [], I 0])
      txBadOpArityShort = mkBadOpTx (Constr 0 [g1TopFrame, g1ListNode])
      txBadOpFrameKind = mkBadOpTx (Constr 1 [g1TopFrame, List [], List []])
      -- Cancel redeemer & D2 duplicate sibling input
      txMemCancel = txG1 {redeemers = [(Spending ownRefV3, cancelRed)]}
      txMemDup = dupSiblingOf txG1
   in [ runCase memLoopScript "6c Mode A: List<String> (>10 KB, 40 items) hop 0 (Node + 15 inline)" txStrHop0 True
      , runCase memLoopScript "6c Mode A: List<String> (>10 KB, 40 items) hop 1 (16 inline)" txStrHop1 True
      , runCase memLoopScript "6c Mode A: List<String> (>10 KB, 40 items) hop 2 (9 inline -> settle 3000)" txStrHop2 True
      , runCase memLoopScript "6c Mode A: List<List<ByteString>> (20 inner lists) hop 0 (Node + 15 inline)" txLLHop0 True
      , runCase memLoopScript "6c Mode A: List<List<ByteString>> (20 inner lists) hop 1 (5 inline -> settle 260)" txLLHop1 True
      , runCase memLoopScript "6c Mode A: List<Value> (3 Values, 5 policies, 9 tokens) hop 0 (push)" txLVHop0 True
      , runCase memLoopScript "6c Mode A: List<Value> (3 Values, 5 policies, 9 tokens) hop 1 (peel -> settle 9)" txLVHop1 True
      , runCase memLoopScript "6c Mode A: Pair<Pair<ByteString, ByteString>, Integer> recursive fold" txPair True
      , runCase memLoopScript "6c Mode A: List<BlsG1> (100 elements -> 1800) O(1) single hop" txG1 True
      , runCase memLoopScript "6c Mode A: headList (33) on >10 KB List<String>" txHeadList True
      , runCase memLoopScript "6c Mode A: tailList (34) on >10 KB List<String>" txTailList True
      , runCase memLoopScript "6c Mode A neg: mkCons (32) rejected (now O(1) in list_construct)" txRejectMkCons False
      , runCase memLoopScript "6c Mode A: fstPair (29) on Pair<Pair<ByteString, ByteString>, Integer>" txFstPair True
      , runCase memLoopScript "6c Mode A: sndPair (30) on Pair<Integer, Pair<ByteString, ByteString>>" txSndPair True
      , runCase memLoopScript "6c Mode B: PV11 CaseConstant (group 15) on List<Value> hop 0 (expand head Value)" txCaseHop0 True
      , runCase memLoopScript "6c Mode B: PV11 CaseConstant (group 15) on List<Value> hop 1 (peel -> modeCaseSelect)" txCaseHop1 True
      , runCase memLoopScript "6c Mode B: PV11 CaseConstant (group 15) on Pair<Pair<ByteString, ByteString>, Integer>" txCasePair True
      , runCase memLoopScript "6c negative: off-by-one targetMem + 1 rejected" txBadMemPlus1 False
      , runCase memLoopScript "6c negative: off-by-one targetMem - 1 rejected" txBadMemMinus1 False
      , runCase memLoopScript "6c negative: tampered stackRoot rejected" txBadStackRoot False
      , runCase memLoopScript "6c negative: >16 steps in single hop rejected" txOver16 False
      , runCase memLoopScript "6c negative: Mode A Constr 0 material rejected (requires Constr 1 [])" txBadMatModeA False
      , runCase memLoopScript "6c negative: Mode B Constr 0 material rejected (requires Constr 1 [])" txBadMatModeB False
      , runCase memLoopScript "6c negative: Mode B wrong group 11 rejected (requires group 15)" txBadGrpModeB False
      , runCase memLoopScript "6c negative: removed dead arm 42 rejected" txDeadArm42 False
      , runCase memLoopScript "6c negative: openPairNode wrong first pair link rejected" txBadPairFirst False
      , runCase memLoopScript "6c negative: openPairNode wrong second pair link rejected" txBadPairSecond False
      , runCase memLoopScript "6c negative: recursive fold wrong first pair link rejected" txBadRecPairFirst False
      , runCase memLoopScript "6c negative: recursive fold wrong second pair link rejected" txBadRecPairSecond False
      , runCase memLoopScript "6c negative: unsupported MemOpV1 tag 3 rejected" txBadOpTag False
      , runCase memLoopScript "6c negative: extra MemOpV1 field (arity 4) rejected" txBadOpArityExtra False
      , runCase memLoopScript "6c negative: short MemOpV1 field list (arity 2) rejected" txBadOpArityShort False
      , runCase memLoopScript "6c negative: mismatched MemOpV1 tag vs frameKind rejected" txBadOpFrameKind False
      , runCase memLoopScript "6c negative: Cancel redeemer rejected" txMemCancel False
      , runCase memLoopScript "6c negative: D2 duplicate sibling input rejected" txMemDup False
      ]

-- Test suite 3: End-to-end reachability (step/budget/failure_roots -> loops -> settle)

reachabilityTests :: [TestTree]
reachabilityTests =
  let armHashes16 = [BS.replicate 28 (0xb0 + fromIntegral i) | i <- [0 .. 15 :: Int]]
      armHashAt i = ScriptHash (toBuiltin (armHashes16 !! i))
      armHopCounts16 = [1, 1, 1, 3, 3, 4, 3, 2, 3, 2, 2, 1, 2, 3, 2, 1 :: Integer]
      semHashes19 = [BS.replicate 28 (0xc0 + fromIntegral i) | i <- [0 .. 18 :: Int]]
      semHashAt i = ScriptHash (toBuiltin (semHashes19 !! i))
      failHashes8 = [BS.replicate 28 (0xd1 + fromIntegral i) | i <- [0 .. 7 :: Int]]
      failHashAt i = ScriptHash (toBuiltin (failHashes8 !! i))
      awardHashBS = BS.replicate 28 0xef
      awardHash = ScriptHash (toBuiltin awardHashBS)
      stepParams = [List (map B armHashes16), B threadPolicyBS]
      budgetParams = [List (map B semHashes19), B threadPolicyBS]
      failRootsParams = [List (map B failHashes8), B threadPolicyBS]
      settleParams = [B awardHashBS, List (map I armHopCounts16), B threadPolicyBS]

      mkFrame mPre mPost armWit isHaltError =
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
            postS =
              if isHaltError
                then RestM.mkCekRejectPost preS (Constr 41 [I 0, I 1]) (1_000 + mPost.msCpu) (500 + mPost.msMem)
                else
                  let nextW = VmW.encodeCekWitnessModel (coreSpec {VmW.ckActiveHash = RestM.hashMachineStateModel mPost})
                   in RestM.mkCekState nt phaseCek 31 nextW (1_000 + mPost.msCpu) (500 + mPost.msMem)
            preMD = RestM.machineStateD mPre
            postMD = RestM.machineStateD mPost
            stepD = Constr 0 [preMD, postMD, armWit]
            aux = Constr 12 [stepD]
            trans = VmW.transitionD coreW (RestM.cekStateD postS)
            resS = NsM.resolutionStateD (RestM.cekStateD preS) NsM.opHighOther (RestM.hashCekState postS)
            prepS = NsM.preparedStateD resS (NsM.hashOneStepEvidence trans aux)
         in (prepS, preMD, postMD, trans)

      semRootOf (Constr 1 [B tc, Constr 0 [B r, I cl, I _], I m]) = constantHash (chunkRootModel tc) r cl r m
      semRootOf other = error ("semRootOf: " <> show other)

      -- 1. Mode B CaseConstant on List<Value>: step_semantic (group 15) -> mem_loop (2 hops) -> settle
      valTc = "\x9f\x0d\xff"
      listValTc = "\x9f\x05\x0d\xff"
      mkTokMap n =
        let es = [(bytesSum 4 (flatRootModel (BS.pack [0x74, 0, 0, fromIntegral j])), intSum (toInteger (j + 1))) | j <- [0 .. n - 1 :: Int]]
            (s, nd, _, _) = buildPairSpine es
         in (s, nd)
      (is0, ind0) = mkTokMap 2
      (v0Sum, v0Node, v0Links, v0Sufs) = buildPairSpine [(bytesSum 28 (flatRootModel (BS.replicate 28 0x10)), is0)]
      (lvSufs, lvLinks) = buildListSpine [v0Sum]
      lvSum = listSum (lvSufs !! 0)
      lvNode = listNodeD (lvSufs !! 0)
      lvSemVal = semV listValTc (sumToData lvSum) 2
      brRoot = h32 0x51
      envRoot = h32 0x52
      tailCont = h32 0x53
      lvTailSum = listSum (lvSufs !! 1)
      caseValSeqRoot = seqHash (semConstRoot listValTc lvTailSum 0) (seqHash (semConstRoot valTc v0Sum 2) emptySeq 1) 2
      cPreM = RestM.MachineStateSpec 1 0 (semConstRoot listValTc lvSum 2) emptyEnvRootM (caseContH 2 brRoot envRoot tailCont) 0 500 50
      cPostM = RestM.MachineStateSpec 6 0 brRoot caseValSeqRoot (caseSelectContH envRoot tailCont 2) 0 500 50
      cWit = Constr 41 [lvSemVal, stagedMemMat, I 2, B brRoot, B envRoot, B tailCont]
      cWitH = blake (serialiseD cWit)
      (cPrep, cPreD, cPostD, cTrans) = mkFrame cPreM cPostM cWit False
      mkCB prog facts = RestM.coreBoundD (RestM.CoreBoundSpec cPrep cPreD cPostD cWitH 41 15 prog facts)
      (v0Pr, v0Pl, _, _) = v0Sufs !! 0
      rCaseSpine = memStackHashM 2 valTc v0Pr v0Pl emptyMemStackRootM
      cHop0 = memHopD (Just (memStartD lvNode [lvLinks !! 0])) [Constr 0 [memFrameD 0 valTc (sumRoot v0Sum) 0 emptyMemStackRootM, v0Node, List []]]
      cHop1 = memHopD Nothing [Constr 2 [memFrameD 2 valTc v0Pr v0Pl emptyMemStackRootM, List v0Links, List [ind0]]]
      cStMid = caseMemFoldStateD valTc (sumToData v0Sum) rCaseSpine 1 0 listValTc (sumToData lvTailSum)

      -- 2. Mode A headList (33) on >10 KB List<String>: builtin_budget (slot 18) -> mem_loop -> settle
      listStrTc = "\x9f\x05\x02\xff"
      s300 = BS.replicate 300 0x41
      sum300 = bytesSum 300 (flatRootModel s300)
      (hlSufs, hlLinks) = buildListSpine (replicate 35 sum300)
      hlListSum = listSum (hlSufs !! 0)
      hlSrcV = semV listStrTc (sumToData hlListSum) (35 * 75)
      hlResV = semV stringTypeCborM (sumToData sum300) 75
      (hlAR, hlAC) = argsRoot [semRootOf hlSrcV]
      hlBR = builtinValH 33 0 hlAC hlAR
      hlRR = semRootOf hlResV
      hlPreM = RestM.MachineStateSpec 3 0 hlBR emptyEnvRootM emptyContRootM 0 1_000 100
      hlPostM = RestM.MachineStateSpec 1 0 hlRR emptyEnvRootM emptyContRootM 0 (1_000 + 83150) (100 + 32)
      hlWit = builtinSuccessWitD 33 [hlSrcV] hlResV stagedMemMat
      hlWitH = blake (serialiseD hlWit)
      (hlPrep, hlPreD, hlPostD, hlTrans) = mkFrame hlPreM hlPostM hlWit False
      hlFacts = semanticRootsOf hlAR hlAC hlRR hlBR [hlSrcV] hlResV
      mkHLB prog = RestM.coreBoundD (RestM.CoreBoundSpec hlPrep hlPreD hlPostD hlWitH 31 5 prog hlFacts)
      hlHop = memHopD (Just (memStartD (listNodeD (hlSufs !! 0)) [hlLinks !! 0])) [Constr 0 [memFrameD 0 stringTypeCborM (sumRoot sum300) 0 emptyMemStackRootM, bytesNodeD s300, List []]]
      -- Control: tag 33 with Constr 0 material routes to slot 2 (NOT slot 18)
      hlWitMat0 = builtinSuccessWitD 33 [hlSrcV] hlResV noMaterialD
      hlWitMat0H = blake (serialiseD hlWitMat0)
      mkHLB0 prog = RestM.coreBoundD (RestM.CoreBoundSpec hlPrep hlPreD hlPostD hlWitMat0H 31 5 prog hlFacts)

      -- 3. Mode A fstPair (29) on Pair<Pair<ByteString, ByteString>, Integer>: builtin_budget (slot 18) -> mem_loop -> settle
      pairNestedTc = "\x9f\x06\x06\x01\x01\x00\xff"
      pairBsBsTc = "\x9f\x06\x01\x01\xff"
      bsA = patternBytes 100 1
      bsB = patternBytes 200 2
      sumBsA = bytesSum 100 (flatRootModel bsA)
      sumBsB = bytesSum 200 (flatRootModel bsB)
      (inPSufs, inPLinks) = buildListSpine [sumBsA, sumBsB]
      inPSum = smallConstrSum 0 (inPSufs !! 0)
      inPNode = smallConstrNodeD 0 (inPSufs !! 0)
      (outPSufs, outPLinks) = buildListSpine [inPSum, intSum 42]
      outPSum = smallConstrSum 0 (outPSufs !! 0)
      outPNode = smallConstrNodeD 0 (outPSufs !! 0)
      fpSrcV = semV pairNestedTc (sumToData outPSum) (bytesMemoryModel 100 + bytesMemoryModel 200 + integerMemoryModel 42)
      fpResV = semV pairBsBsTc (sumToData inPSum) (bytesMemoryModel 100 + bytesMemoryModel 200)
      (fpAR, fpAC) = argsRoot [semRootOf fpSrcV]
      fpBR = builtinValH 29 0 fpAC fpAR
      fpRR = semRootOf fpResV
      fpPreM = RestM.MachineStateSpec 3 0 fpBR emptyEnvRootM emptyContRootM 0 1_000 100
      fpPostM = RestM.MachineStateSpec 1 0 fpRR emptyEnvRootM emptyContRootM 0 (1_000 + 141895) (100 + 32)
      fpWit = builtinSuccessWitD 29 [fpSrcV] fpResV stagedMemMat
      fpWitH = blake (serialiseD fpWit)
      (fpPrep, fpPreD, fpPostD, fpTrans) = mkFrame fpPreM fpPostM fpWit False
      fpFacts = semanticRootsOf fpAR fpAC fpRR fpBR [fpSrcV] fpResV
      mkFPB prog = RestM.coreBoundD (RestM.CoreBoundSpec fpPrep fpPreD fpPostD fpWitH 31 5 prog fpFacts)
      rFstB = memStackHashM 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM
      fpHop =
        memHopD
          (Just (memStartD outPNode outPLinks))
          [ Constr 0 [memFrameD 0 pairBsBsTc (sumRoot inPSum) 0 emptyMemStackRootM, inPNode, List inPLinks]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsA) 0 rFstB, bytesNodeD bsA, List []]
          , Constr 0 [memFrameD 0 bytesTypeCborM (sumRoot sumBsB) 0 emptyMemStackRootM, bytesNodeD bsB, List []]
          ]

      -- 4. indexArray (91) arm 36 OOB failure: failure_roots (slot 4) -> seq_loop -> settle
      arrBsTc = "\x9f\x0c\x01\xff"
      (arrSufs, arrLinks) = buildListSpine [sum300]
      arrV = semV arrBsTc (sumToData (listSum (arrSufs !! 0))) 1
      idxV = semIntV 1
      (iaAR, iaAC) = argsRoot [semRootOf arrV, semRootOf idxV]
      iaPreM = RestM.MachineStateSpec 3 0 (builtinValH 91 0 iaAC iaAR) emptyEnvRootM emptyContRootM 0 1_000 100
      iaPostM = RestM.MachineStateSpec 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 (1_000 + 232010) (100 + 32)
      iaWit = builtinFailureWitD 91 [arrV, idxV] noMaterialD
      iaWitH = blake (serialiseD iaWit)
      (iaPrep, iaPreD, iaPostD, iaTrans) = mkFrame iaPreM iaPostM iaWit True
      mkIAB prog = RestM.coreBoundD (RestM.CoreBoundSpec iaPrep iaPreD iaPostD iaWitH 36 7 prog (Constr 0 []))
      iaHop = seqFailHopD (listNodeD (arrSufs !! 0)) (Just (arrLinks !! 0)) (Just (intNodeD 1)) (serialiseD (I 1))

      -- 5. constrData (37) arm 36 out-of-range failure: failure_roots (slot 0) -> failure_material -> settle
      c37EmptyListV = semV (tyCbor (TList TData)) (sumToData (listSum emptyDataSeq)) 0
      c37Args = [semIntV (-1), c37EmptyListV]
      c37Mat = materialD [intNodeD (-1)] [] [] [B (serialiseD (I (-1)))]
      (c37AR, c37AC) = argsRoot (map semRootOf c37Args)
      c37PreM = RestM.MachineStateSpec 3 0 (builtinValH 37 0 c37AC c37AR) emptyEnvRootM emptyContRootM 0 1_000 100
      c37PostM = RestM.MachineStateSpec 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 1_000 100
      c37Wit = builtinFailureWitD 37 c37Args c37Mat
      c37WitH = blake (serialiseD c37Wit)
      (c37Prep, c37PreD, c37PostD, c37Trans) = mkFrame c37PreM c37PostM c37Wit True
      mkC37B prog = RestM.coreBoundD (RestM.CoreBoundSpec c37Prep c37PreD c37PostD c37WitH 36 7 prog (Constr 0 []))

      -- 6. G1_uncompress (59) > 9,215 B arm 36 failure: failure_roots (slot 0) -> failure_material -> settle
      u59Bs = BS.replicate 12000 0x2b
      u59Args = [semBytesV u59Bs]
      u59Mat = materialD [bytesNodeD u59Bs] [] [] []
      (u59AR, u59AC) = argsRoot (map semRootOf u59Args)
      u59PreM = RestM.MachineStateSpec 3 0 (builtinValH 59 0 u59AC u59AR) emptyEnvRootM emptyContRootM 0 1_000 100
      u59PostM = RestM.MachineStateSpec 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 1_000 100
      u59Wit = builtinFailureWitD 59 u59Args u59Mat
      u59WitH = blake (serialiseD u59Wit)
      (u59Prep, u59PreD, u59PostD, u59Trans) = mkFrame u59PreM u59PostM u59Wit True
      mkU59B prog = RestM.coreBoundD (RestM.CoreBoundSpec u59Prep u59PreD u59PostD u59WitH 36 7 prog (Constr 0 []))

      -- 7. G1_hashToGroup (60) 10,000 B msg success: step_semantic -> builtin_roots -> semantic_result -> builtin_budget (slot 7) -> staged_bytes -> settle
      resHashBS = BS.replicate 28 0xe1
      budHashBS = BS.replicate 28 0xe2
      resHash = ScriptHash (toBuiltin resHashBS)
      budHash = ScriptHash (toBuiltin budHashBS)
      h60Msg = patternBytes 10000 9
      h60Dst = "midgard-bls-dst"
      h60St = stageOperands [h60Msg]
      h60Out = Builtins.fromBuiltin (Builtins.bls12_381_G1_compress (Builtins.bls12_381_G1_hashToGroup (Builtins.toBuiltin h60Msg) (Builtins.toBuiltin h60Dst)))
      h60Args = [semanticBytesVal h60Msg False, semanticBytesVal h60Dst False]
      h60Res = semV "\x9f\x09\xff" (sumToData (bytesSum 48 (flatRootModel h60Out))) 18
      h60Mat = stagedMaterialD h60St [stagedOp 0, inlineOp h60Dst]
      (h60AR, h60AC) = argsRoot (map semRootOf h60Args)
      h60BR = builtinValH 60 0 h60AC h60AR
      h60RR = semRootOf h60Res
      h60Cpu = 52538055 + bytesMemoryModel 10000 * 3756
      h60PreM = RestM.MachineStateSpec 3 0 h60BR emptyEnvRootM emptyContRootM 0 1_000 100
      h60PostM = RestM.MachineStateSpec 1 0 h60RR emptyEnvRootM emptyContRootM 0 (1_000 + h60Cpu) (100 + 18)
      h60Wit = builtinSuccessWitD 60 h60Args h60Res h60Mat
      h60WitH = blake (serialiseD h60Wit)
      (h60Prep, h60PreD, h60PostD, h60Trans) = mkFrame h60PreM h60PostM h60Wit False
      h60ArgsFacts = semanticArgsD h60AR h60AC h60BR h60Args
      h60RootsFacts = semanticRootsOf h60AR h60AC h60RR h60BR h60Args h60Res
      mkH60B prog facts = RestM.coreBoundD (RestM.CoreBoundSpec h60Prep h60PreD h60PostD h60WitH 31 5 prog facts)
   in [ runPreprod
          "fraud_proofs/validation_trace/cek_core_step_semantic_v1.main"
          "Mode B E2E hop 0: step_semantic routes arm 41 Constr 1 -> group 15 (mem_loop)"
          stepParams
          (mkCoreTx [] (armHashAt 15) cPrep (mkCB 0 (Constr 0 [])) (continueRed (RestM.verifyCoreStepActionD 0 0 cTrans (Constr 0 [cPreD, cPostD, cWit]))))
          True
      , runCase
          memLoopScript
          "Mode B E2E hop 1: mem_loop expands head Value -> LoopFacts"
          (mkCoreTx [] inHash (mkCB 0 (Constr 0 [])) (mkCB 0 (loopFactsD (Constr 0 []) 1 cStMid)) (continueRed (hopAct 0 0 cWit 1 cHop0)))
          True
      , runCase
          memLoopScript
          "Mode B E2E hop 2: mem_loop peels Value spine -> progress 1 (settle)"
          (mkCoreTx [] settleHash (mkCB 0 (loopFactsD (Constr 0 []) 1 cStMid)) (mkCB 1 (Constr 0 [])) (continueRed (hopAct 0 0 cWit 2 cHop1)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "Mode B E2E hop 3: core_settle settles group 15 progress 1 -> award"
          settleParams
          (mkCoreTx [] awardHash (mkCB 1 (Constr 0 [])) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 cTrans cWit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "Mode A headList E2E hop 0: builtin_budget verifies (83150, 32) & routes Constr 1 -> slot 18"
          budgetParams
          (mkCoreTx [] (semHashAt 18) (mkHLB 2) (mkHLB 3) (continueRed (verifyArm 0 0 hlWit)))
          True
      , runCase
          memLoopScript
          "Mode A headList E2E hop 1: mem_loop certifies >10KB headList -> settle"
          (mkCoreTx [] settleHash (mkHLB 3) (mkHLB 4) (continueRed (hopAct 0 0 hlWit 1 hlHop)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "Mode A headList E2E hop 2: core_settle settles group 5 progress 4 -> award"
          settleParams
          (mkCoreTx [] awardHash (mkHLB 4) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 hlTrans hlWit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "Mode A control: headList (33) with Constr 0 material routes to slot 2 (NOT slot 18)"
          budgetParams
          (mkCoreTx [] (semHashAt 2) (mkHLB0 2) (mkHLB0 3) (continueRed (verifyArm 0 0 hlWitMat0)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "Mode A control neg: headList (33) with Constr 0 routed to slot 18 rejected"
          budgetParams
          (mkCoreTx [] (semHashAt 18) (mkHLB0 2) (mkHLB0 3) (continueRed (verifyArm 0 0 hlWitMat0)))
          False
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "Mode A fstPair E2E hop 0: builtin_budget verifies (141895, 32) & routes Constr 1 -> slot 18"
          budgetParams
          (mkCoreTx [] (semHashAt 18) (mkFPB 2) (mkFPB 3) (continueRed (verifyArm 0 0 fpWit)))
          True
      , runCase
          memLoopScript
          "Mode A fstPair E2E hop 1: mem_loop certifies nested Pair -> settle"
          (mkCoreTx [] settleHash (mkFPB 3) (mkFPB 4) (continueRed (hopAct 0 0 fpWit 3 fpHop)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "Mode A fstPair E2E hop 2: core_settle settles group 5 progress 4 -> award"
          settleParams
          (mkCoreTx [] awardHash (mkFPB 4) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 fpTrans fpWit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "indexArray arm 36 E2E hop 0: failure_roots routes tag 91 -> slot 4 (pv11_seq_loop)"
          failRootsParams
          (mkCoreTx [] (failHashAt 4) (mkIAB 0) (mkIAB 1) (continueRed (verifyArm 0 0 iaWit)))
          True
      , runCase
          seqLoopScript
          "indexArray arm 36 E2E hop 1: pv11_seq_loop verifies OOB idx=1 -> settle"
          (mkCoreTx [] settleHash (mkIAB 1) (mkIAB 2) (continueRed (hopAct 0 0 iaWit 1 iaHop)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "indexArray arm 36 E2E hop 2: core_settle settles group 7 progress 2 -> award"
          settleParams
          (mkCoreTx [] awardHash (mkIAB 2) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 iaTrans iaWit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "constrData (37) E2E hop 0: failure_roots routes tag 37 (0, 0) -> slot 0 (failure_material)"
          failRootsParams
          (mkCoreTx [] (failHashAt 0) (mkC37B 0) (mkC37B 1) (continueRed (verifyArm 0 0 c37Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "constrData (37) E2E hop 1: failure_material verifies idx=-1 -> progress 2 (settle)"
          params2
          (mkCoreTx [] settleHash (mkC37B 1) (mkC37B 2) (continueRed (verifyArm 0 0 c37Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "constrData (37) E2E hop 2: core_settle settles group 7 progress 2 -> award"
          settleParams
          (mkCoreTx [] awardHash (mkC37B 2) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 c37Trans c37Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_uncompress (59) >9KB E2E hop 0: failure_roots routes tag 59 (0, 0) -> slot 0 (failure_material)"
          failRootsParams
          (mkCoreTx [] (failHashAt 0) (mkU59B 0) (mkU59B 1) (continueRed (verifyArm 0 0 u59Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_uncompress (59) >9KB E2E hop 1: failure_material verifies len=12000 /= 48 -> progress 2 (settle)"
          params2
          (mkCoreTx [] settleHash (mkU59B 1) (mkU59B 2) (continueRed (verifyArm 0 0 u59Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "G1_uncompress (59) >9KB E2E hop 2: core_settle settles group 7 progress 2 -> award"
          settleParams
          (mkCoreTx [] awardHash (mkU59B 2) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 u59Trans u59Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_step_semantic_v1.main"
          "G1_hashToGroup (60) 10KB E2E hop 0: step_semantic routes arm 31 -> group 5"
          stepParams
          (mkCoreTx [] (armHashAt 5) h60Prep (mkH60B 0 (Constr 0 [])) (continueRed (RestM.verifyCoreStepActionD 0 0 h60Trans (Constr 0 [h60PreD, h60PostD, h60Wit]))))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_builtin_roots.main"
          "G1_hashToGroup (60) 10KB E2E hop 1: builtin_roots binds args -> SemanticArguments"
          [B resHashBS, B threadPolicyBS]
          (mkCoreTx [] resHash (mkH60B 0 (Constr 0 [])) (mkH60B 1 h60ArgsFacts) (continueRed (verifyArm 0 0 h60Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_semantic_result.main"
          "G1_hashToGroup (60) 10KB E2E hop 2: semantic_result binds result -> SemanticRoots"
          [B budHashBS, B threadPolicyBS]
          (mkCoreTx [] budHash (mkH60B 1 h60ArgsFacts) (mkH60B 2 h60RootsFacts) (continueRed (verifyArm 0 0 h60Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "G1_hashToGroup (60) 10KB E2E hop 3: builtin_budget verifies exact budget & routes -> slot 7 (staged_bytes)"
          budgetParams
          (mkCoreTx [] (semHashAt 7) (mkH60B 2 h60RootsFacts) (mkH60B 3 h60RootsFacts) (continueRed (verifyArm 0 0 h60Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_staged_bytes.main"
          "G1_hashToGroup (60) 10KB E2E hop 4: staged_bytes hashes 10KB msg to G1 -> progress 4 (settle)"
          params2
          (mkCoreTx (stRefInputs h60St) settleHash (mkH60B 3 h60RootsFacts) (mkH60B 4 h60RootsFacts) (continueRed (verifyArm 0 0 h60Wit)))
          True
      , runPreprod
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "G1_hashToGroup (60) 10KB E2E hop 5: core_settle settles group 5 progress 4 -> award"
          settleParams
          (mkCoreTx [] awardHash (mkH60B 4 h60RootsFacts) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 h60Trans h60Wit)))
          True
      ]

-- Top-level test tree ----------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "Wave-5 CEK loops: pv11_seq_loop (88/91) & semantic_memory_loop (6c)"
    [ testGroup
        "Script PV11 V3 deserialisation & size bounds"
        [ checkScriptValid "cek_core_staged_pv11_seq_loop" seqLoopScript
        , checkScriptValid "cek_core_semantic_memory_loop" memLoopScript
        ]
    , testGroup "cek_core_staged_pv11_seq_loop: dropList (88)" dropListTests
    , testGroup "cek_core_staged_pv11_seq_loop: indexArray (91)" indexArrayTests
    , testGroup "cek_core_semantic_memory_loop (6c Mode A & Mode B)" semanticMemoryTests
    , testGroup "End-to-end reachability (step/budget/failure_roots -> loops -> settle)" reachabilityTests
    ]
