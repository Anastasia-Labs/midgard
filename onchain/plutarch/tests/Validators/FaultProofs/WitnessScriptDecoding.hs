{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P071 (@witness_script_decoding@, all 4
validators, `.spend` + `.else`):

* @fraud_proofs/witness_script_decoding/step_01.main@
* @fraud_proofs/witness_script_decoding/step_02.main@
* @fraud_proofs/witness_script_decoding/step_03.main@
* @fraud_proofs/witness_script_decoding/step_04.main@
-}
module Validators.FaultProofs.WitnessScriptDecoding (tests) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Kernels.NativeTxSupport (blake, inlineC)
import Midgard.FaultProof.WitnessScriptDecoding (
  absentItemCommitment,
  resultDepthLimit,
  resultHeaderMalformed,
  resultNativeMalformed,
  resultNoFault,
  resultNodeLimit,
  resultPending,
  resultPlutusRefusedBase,
  resultUnreachableClass,
 )
import PlutusLedgerApi.V3 (Data (..), ScriptPurpose (..), TxInInfo (..), toData)
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..), emptyTx)
import Validators.FaultProofs.ScriptDecodingModel (
  FrameM (..),
  StructCtrlM (..),
  allNestedNativeItem,
  allNestedPayload,
  badNativePayloadItem,
  boundedItemChunkProofM,
  boundedItemCommM,
  decodePolicy,
  decodeRecordRefIn,
  emptyNativeItem,
  encodeStructCtrlM,
  frameDataExtraM,
  frameDataM,
  hashFrameM,
  initialStructCtrlM,
  malformedHeaderItem,
  plutusV3Item,
  plutusV3Payload,
  sigNativeItem,
  sigNativePayload,
  wsBoundData,
  wsStateData,
 )
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  none,
  prover,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture (
  BodySpec (..),
  TxFixture (..),
  acceptedBlockTx,
  acceptedContinueRed,
  acceptedSourceArg,
  acceptedSubject,
  baseBody,
  boolD,
  finalizeBaseTx,
  finalizeChecks,
  forcedContinueTx,
  forcedLeaf,
  forcedMembership,
  forcedSubject,
  fpPolicy,
  grammarCertOut,
  grammarPolicy,
  grammarRef,
  headerDataFor,
  inputAt,
  mkTxFixture,
  nextOut,
  outputAtAddr,
  ownScript,
  redeemerAt,
  refAtIdx,
  scanHash,
  scriptAddress,
  serialise,
  singleLeafRoot,
  spend,
  step1Params,
  symbolBytes,
  terminalHash,
  threadCs,
  threadIn,
  threadNameFor,
  threadOut,
  witnessOpening,
 )

cat4 :: [Word8]
cat4 = [0x57, 0x53, 0x44, 0x01]

d1Trailing :: Expect
d1Trailing =
  ShapeOnly
    "D1: unread trailing field on spend redeemer action changes no decision and reaches no output"

d1FrameExtra :: Expect
d1FrameExtra =
  ShapeOnly
    "D1: extra field on NativeScriptFrameV1 is unread; frame hash commits only the six canonical fields (Scan.hs)"

d2Sibling :: Expect
d2Sibling =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

-- Step 01 ---------------------------------------------------------------------

step01Tests :: Ledger -> TestTree
step01Tests ledger =
  let title :: Text
      title = "fraud_proofs/witness_script_decoding/step_01.main"
      psFor = step1Params
      ps = psFor threadCs

      tf = mkTxFixture baseBody {bScriptWits = [sigNativeItem]}
      txPhasRoot = singleLeafRoot tf.tfTxId tf.tfNormalSource
      accHeader = headerDataFor txPhasRoot 1 (blake "") 0 1_500 0 0
      accName = threadNameFor cat4 accHeader
      accOut0 = wsBoundData (acceptedSubject tf.tfTxId) tf.tfWitnessSetHash 0 resultPending
      (accTx, accIncl) = acceptedBlockTx cat4 accHeader tf txPhasRoot none accOut0
      accRed0 = Constr 1 [Constr 0 [acceptedSourceArg accIncl, I 0]]
      accRedShape = Constr 1 [Constr 0 [acceptedSourceArg accIncl, I 0, I 99]]

      keyD = Constr 0 [B (bytes 32 0x19), I 0]
      srcKey = serialise keyD
      mkForcedCase label expect reason idx accCls =
        let leaf = forcedLeaf tf (Just reason)
            (fPhas, memb) = forcedMembership keyD leaf
            fHeader = headerDataFor (blake "") 0 fPhas 1 1_500 0 0
            outSt = wsBoundData (forcedSubject tf.tfTxId srcKey (Just reason)) tf.tfWitnessSetHash idx accCls
            (tx, src) = forcedContinueTx cat4 fHeader memb none outSt
         in spend ps label expect tx (Constr 1 [Constr 0 [src, I idx]])

      (accNegTx, accNegIncl) = acceptedBlockTx cat4 accHeader tf txPhasRoot none (wsBoundData (acceptedSubject tf.tfTxId) tf.tfWitnessSetHash (-1) resultPending)

      spCases =
        [ spend ps "accepted source binds script_index=0" Accept accTx accRed0
        , spend ps "accepted source rejects negative script_index" Reject accNegTx (Constr 1 [Constr 0 [acceptedSourceArg accNegIncl, I (-1)]])
        , mkForcedCase "forced: WitnessScriptHeaderMalformed (tag 9)" Accept (Constr 9 [I 2]) 2 resultHeaderMalformed
        , mkForcedCase "forced: WitnessNativeScriptMalformed (tag 10)" Accept (Constr 10 [I 0]) 0 resultNativeMalformed
        , mkForcedCase "forced: WitnessNativeScriptNodeLimit (tag 11)" Accept (Constr 11 [I 1]) 1 resultNodeLimit
        , mkForcedCase "forced: WitnessNativeScriptDepthLimit (tag 12)" Accept (Constr 12 [I (-1)]) (-1) resultDepthLimit
        , mkForcedCase "forced: PlutusScriptUndecodable (kind=0, class=3 -> 103)" Accept (Constr 48 [I 0, I 0, I 3]) 0 (resultPlutusRefusedBase + 3)
        , mkForcedCase "forced: PlutusScriptUndecodable (kind=2 -> unreachable 100)" Accept (Constr 48 [I 2, I 0, I 3]) 0 resultUnreachableClass
        , mkForcedCase "forced: PlutusScriptUndecodable (kind=0, class=0 -> unreachable 100)" Accept (Constr 48 [I 0, I 0, I 0]) 0 resultUnreachableClass
        , mkForcedCase "forced: PlutusScriptUndecodable (kind=1 output_item_kind) refused" Reject (Constr 48 [I 1, I 0, I 3]) 0 (resultPlutusRefusedBase + 3)
        , mkForcedCase "forced: mismatched script_index refused" Reject (Constr 9 [I 2]) 1 resultHeaderMalformed
        , mkForcedCase "forced: outside reason (OutputNonCanonical tag 25) refused" Reject (Constr 25 [I 0]) 0 resultHeaderMalformed
        , mkForcedCase "forced compound: OutputNonCanonical (tag 25, Phase 8) binds resultPending" Accept (Constr 25 [I 0]) 0 resultPending
        , mkForcedCase "forced compound: PlutusScriptUndecodable (kind=1, Phase 8) binds resultPending" Accept (Constr 48 [I 1, I 0, I 3]) 0 resultPending
        , mkForcedCase "forced compound: ValueNotPreserved (tag 46, Phase 12) binds resultPending" Accept (Constr 46 []) 0 resultPending
        , mkForcedCase "forced compound: negative script_index refused" Reject (Constr 25 [I 0]) (-1) resultPending
        , spend ps "D1: trailing field on step_01 Args" d1Trailing accTx accRedShape
        ]
          <> cancelCases psFor accName none
          <> continueCases "accepted" ps threadCs accName accTx (acceptedContinueRed tf txPhasRoot (\s -> Constr 1 [Constr 0 [s, I 0]]))
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 02 ---------------------------------------------------------------------

step02Tests :: Ledger -> TestTree
step02Tests ledger =
  let title :: Text
      title = "fraud_proofs/witness_script_decoding/step_02.main"
      psFor th = [B scanHash, B (symbolBytes th), B fpPolicy, B decodePolicy, B grammarPolicy]
      ps = psFor threadCs

      wits = [sigNativeItem, malformedHeaderItem, emptyNativeItem, plutusV3Item, allNestedNativeItem]
      tf = mkTxFixture baseBody {bScriptWits = wits}
      hdr = headerDataFor (blake "") 0 (blake "") 0 1_500 0 0
      name = threadNameFor cat4 hdr
      f6 = tf.tfFields !! 6
      openingN = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC f6)
      openingF = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (inlineC f6)
      accSubj = acceptedSubject tf.tfTxId

      mkStep2Tx inSt outSt refs =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [nextOut scanHash name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkStep2Red opening recIdx absent gramOpt tx =
        Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress scanHash) tx), opening, I recIdx, boolD absent, gramOpt]]

      sigCtrlCbor = encodeStructCtrlM (initialStructCtrlM 4 (toInteger (BS.length sigNativePayload)))
      in0 = wsBoundData accSubj tf.tfWitnessSetHash 0 resultPending
      out0 = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending (toInteger (BS.length sigNativeItem)) (boundedItemCommM 6 0 sigNativeItem) sigCtrlCbor scanHash resultPending
      tx0 = mkStep2Tx in0 out0 []
      red0 = mkStep2Red openingN (-1) False none tx0
      red0Shape = Constr 1 [Constr 0 [I (inputAt tx0), I (outputAtAddr (scriptAddress scanHash) tx0), openingN, I (-1), boolD False, none, I 99]]

      in1 = wsBoundData accSubj tf.tfWitnessSetHash 1 resultPending
      out1 = wsStateData accSubj tf.tfWitnessSetHash 1 resultPending (toInteger (BS.length malformedHeaderItem)) (boundedItemCommM 6 1 malformedHeaderItem) "" scanHash resultHeaderMalformed
      tx1 = mkStep2Tx in1 out1 []

      in2 = wsBoundData accSubj tf.tfWitnessSetHash 2 resultPending
      out2 = wsStateData accSubj tf.tfWitnessSetHash 2 resultPending (toInteger (BS.length emptyNativeItem)) (boundedItemCommM 6 2 emptyNativeItem) "" scanHash resultNativeMalformed
      tx2 = mkStep2Tx in2 out2 []

      in3 = wsBoundData accSubj tf.tfWitnessSetHash 3 resultPending
      out3Dec = wsStateData accSubj tf.tfWitnessSetHash 3 resultPending (toInteger (BS.length plutusV3Item)) (boundedItemCommM 6 3 plutusV3Item) "" scanHash resultNoFault
      recDecIn = decodeRecordRefIn 3 plutusV3Payload Nothing
      tx3Dec = mkStep2Tx in3 out3Dec [recDecIn]

      out3Ref = wsStateData accSubj tf.tfWitnessSetHash 3 resultPending (toInteger (BS.length plutusV3Item)) (boundedItemCommM 6 3 plutusV3Item) "" scanHash (resultPlutusRefusedBase + 5)
      recRefIn = decodeRecordRefIn 3 plutusV3Payload (Just 5)
      tx3Ref = mkStep2Tx in3 out3Ref [recRefIn]

      allCtrlCbor = encodeStructCtrlM (initialStructCtrlM 4 (toInteger (BS.length allNestedPayload)))
      in4 = wsBoundData accSubj tf.tfWitnessSetHash 4 resultPending
      out4 = wsStateData accSubj tf.tfWitnessSetHash 4 resultPending (toInteger (BS.length allNestedNativeItem)) (boundedItemCommM 6 4 allNestedNativeItem) allCtrlCbor scanHash resultPending
      gramIn = TxInInfo grammarRef (grammarCertOut tf.tfTxId 6 wits)
      tx4Gram = mkStep2Tx in4 out4 [gramIn]

      mkAbsentCase label expect idx useGram =
        let reason = Constr 9 [I idx]
            fSubj = forcedSubject tf.tfTxId "\x81" (Just reason)
            inAbs = wsBoundData fSubj tf.tfWitnessSetHash idx resultHeaderMalformed
            outAbs = wsStateData fSubj tf.tfWitnessSetHash idx resultHeaderMalformed 0 absentItemCommitment "" scanHash resultNoFault
            refs = [gramIn | useGram]
            tx = mkStep2Tx inAbs outAbs refs
            gOpt = if useGram then some (I (refAtIdx tx grammarRef)) else none
         in spend ps label expect tx (mkStep2Red openingF (-1) True gOpt tx)

      tx0WithRec = mkStep2Tx in0 out0 [recDecIn]

      spCases =
        [ spend ps "walked: sigNativeItem -> pending with initial control" Accept tx0 red0
        , spend ps "walked: malformedHeaderItem -> resultHeaderMalformed" Accept tx1 (mkStep2Red openingN (-1) False none tx1)
        , spend ps "walked: emptyNativeItem -> resultNativeMalformed" Accept tx2 (mkStep2Red openingN (-1) False none tx2)
        , spend ps "walked: plutusV3Item Decoded -> resultNoFault" Accept tx3Dec (mkStep2Red openingN 0 False none tx3Dec)
        , spend ps "walked: plutusV3Item Refused(5) -> 105" Accept tx3Ref (mkStep2Red openingN 0 False none tx3Ref)
        , spend ps "walked: plutusV3Item without record (-1) refused" Reject tx3Dec (mkStep2Red openingN (-1) False none tx3Dec)
        , spend ps "walked: native script with record (>= 0) refused" Reject tx0WithRec (mkStep2Red openingN 0 False none tx0WithRec)
        , spend ps "grammar-certified: allNestedNativeItem at index 4" Accept tx4Gram (mkStep2Red openingN (-1) False (some (I (refAtIdx tx4Gram grammarRef))) tx4Gram)
        , mkAbsentCase "absent (walked): script_index at count (5)" Accept 5 False
        , mkAbsentCase "absent (walked): negative script_index (-1)" Accept (-1) False
        , mkAbsentCase "absent (walked): script_index = 2^63" Accept 9_223_372_036_854_775_808 False
        , mkAbsentCase "absent (walked): in-range script_index (4) refused" Reject 4 False
        , mkAbsentCase "absent (certified): script_index at count (5)" Accept 5 True
        , mkAbsentCase "absent (certified): in-range script_index (4) refused" Reject 4 True
        , spend ps "D1: trailing field on step_02 Args" d1Trailing tx0 red0Shape
        ]
          <> cancelCases psFor name (some in0)
          <> continueCases
            "walked"
            ps
            threadCs
            name
            tx0
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in Constr 1 [Constr 0 [I i, I o, openingN, I (-1), boolD False, none]])
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 03 ---------------------------------------------------------------------

step03Tests :: Ledger -> TestTree
step03Tests ledger =
  let title :: Text
      title = "fraud_proofs/witness_script_decoding/step_03.main"
      psFor th = [B terminalHash, B (symbolBytes th)]
      ps = psFor threadCs

      tf = mkTxFixture baseBody {bScriptWits = [sigNativeItem]}
      hdr = headerDataFor (blake "") 0 (blake "") 0 1_500 0 0
      name = threadNameFor cat4 hdr
      accSubj = acceptedSubject tf.tfTxId

      mkTx dest inSt outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut dest name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkRed dest ctrlCbor cProof nProof frames bud tx =
        Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress dest) tx), B ctrlCbor, cProof, nProof, List frames, I bud]]

      malComm = boundedItemCommM 6 1 malformedHeaderItem
      malIn = wsStateData accSubj tf.tfWitnessSetHash 1 resultPending (toInteger (BS.length malformedHeaderItem)) malComm "" ownScript resultHeaderMalformed
      malOut = wsStateData accSubj tf.tfWitnessSetHash 1 resultPending (toInteger (BS.length malformedHeaderItem)) malComm "" terminalHash resultHeaderMalformed
      txClosed = mkTx terminalHash malIn malOut
      redClosed = mkRed terminalHash "" none none [] 0 txClosed

      sigLen = toInteger (BS.length sigNativeItem)
      sigComm = boundedItemCommM 6 0 sigNativeItem
      sigProof0 = boundedItemChunkProofM 6 0 sigNativeItem 0
      sigInitCbor = encodeStructCtrlM (initialStructCtrlM 4 (toInteger (BS.length sigNativePayload)))
      sigIn = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending sigLen sigComm sigInitCbor ownScript resultPending
      sigOut = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending sigLen sigComm sigInitCbor terminalHash resultNoFault
      txSig = mkTx terminalHash sigIn sigOut
      redSig = mkRed terminalHash sigInitCbor (some sigProof0) none [] 4 txSig
      redSigShape = Constr 1 [Constr 0 [I (inputAt txSig), I (outputAtAddr (scriptAddress terminalHash) txSig), B sigInitCbor, some sigProof0, none, List [], I 4, I 99]]

      allLen = toInteger (BS.length allNestedNativeItem)
      allComm = boundedItemCommM 6 4 allNestedNativeItem
      allProof0 = boundedItemChunkProofM 6 4 allNestedNativeItem 0
      allInitCbor = encodeStructCtrlM (initialStructCtrlM 4 (toInteger (BS.length allNestedPayload)))
      frameRem2 = FrameM "" 1 2 2 0 0
      frameRem1 = FrameM "" 1 2 1 0 0
      midCtrl = StructCtrlM 1 4 39 (4 + toInteger (BS.length allNestedPayload)) (hashFrameM frameRem2) 1 2
      midCbor = encodeStructCtrlM midCtrl
      allIn0 = wsStateData accSubj tf.tfWitnessSetHash 4 resultPending allLen allComm allInitCbor ownScript resultPending
      allMid = wsStateData accSubj tf.tfWitnessSetHash 4 resultPending allLen allComm midCbor ownScript resultPending
      allDone = wsStateData accSubj tf.tfWitnessSetHash 4 resultPending allLen allComm midCbor terminalHash resultNoFault
      txAllA = mkTx ownScript allIn0 allMid
      redAllA = mkRed ownScript allInitCbor (some allProof0) none [] 2 txAllA
      txAllB = mkTx terminalHash allMid allDone
      redAllB = mkRed terminalHash midCbor (some allProof0) none [frameDataM frameRem2, frameDataM frameRem1] 6 txAllB
      redAllBFrameShape = mkRed terminalHash midCbor (some allProof0) none [frameDataExtraM frameRem2, frameDataM frameRem1] 6 txAllB

      badLen = toInteger (BS.length badNativePayloadItem)
      badComm = boundedItemCommM 6 0 badNativePayloadItem
      badProof0 = boundedItemChunkProofM 6 0 badNativePayloadItem 0
      badInitCbor = encodeStructCtrlM (initialStructCtrlM 3 2)
      badIn = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending badLen badComm badInitCbor ownScript resultPending
      badOut = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending badLen badComm badInitCbor terminalHash resultNativeMalformed
      txBad = mkTx terminalHash badIn badOut
      redBad = mkRed terminalHash badInitCbor (some badProof0) none [] 2 txBad

      txStall = mkTx ownScript sigIn sigIn
      redStall = mkRed ownScript sigInitCbor none none [] 2 txStall

      spCases =
        [ spend ps "closed pass-through forwards headerMalformed to step_04" Accept txClosed redClosed
        , spend ps "closed pass-through refuses non-zero budget" Reject txClosed (mkRed terminalHash "" none none [] 1 txClosed)
        , spend ps "single-segment sigNativeItem completes to resultNoFault" Accept txSig redSig
        , spend ps "multi-segment allNestedNativeItem seg A self-loops to ownScript" Accept txAllA redAllA
        , spend ps "multi-segment allNestedNativeItem seg B consumes 2 frames and closes" Accept txAllB redAllB
        , spend ps "D1: extra field on NativeScriptFrameV1 (Scan.hs)" d1FrameExtra txAllB redAllBFrameShape
        , spend ps "malformed native payload closes with resultNativeMalformed" Accept txBad redBad
        , spend ps "stalled scan (no progress) refused" Reject txStall redStall
        , spend ps "zero budget on pending state refused" Reject txSig (mkRed terminalHash sigInitCbor (some sigProof0) none [] 0 txSig)
        , spend ps "D1: trailing field on step_03 Args" d1Trailing txSig redSigShape
        ]
          <> cancelCases psFor name (some sigIn)
          <> continueCases
            "scan"
            ps
            threadCs
            name
            txSig
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx) in Constr 1 [Constr 0 [I i, I o, B sigInitCbor, some sigProof0, none, List [], I 4]])
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 04 ---------------------------------------------------------------------

step04Tests :: Ledger -> TestTree
step04Tests ledger =
  let title :: Text
      title = "fraud_proofs/witness_script_decoding/step_04.main"
      psFor th = [B (symbolBytes th), B (symbolBytes roles.proofPolicy), toData roles.proofAddress]
      ps = psFor roles.threadPolicy

      tf = mkTxFixture baseBody {bScriptWits = [malformedHeaderItem]}
      hdr = headerDataFor (blake "") 0 (blake "") 0 1_500 0 0
      name = threadNameFor cat4 hdr
      accSubj = acceptedSubject tf.tfTxId
      comm = boundedItemCommM 6 0 malformedHeaderItem

      mkFinRed i o pr = Constr 1 [Constr 0 [I i, I o, I pr]]
      runFin label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend ps label expect tx (mkFinRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)))

      accFaultSt = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultHeaderMalformed
      accPlutusFaultSt = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript (resultPlutusRefusedBase + 5)
      accNoFaultSt = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultNoFault
      accPendingSt = wsStateData accSubj tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultPending

      fSubjHdr = forcedSubject tf.tfTxId "\x81" (Just (Constr 9 [I 0]))
      rejContradictNoFault = wsStateData fSubjHdr tf.tfWitnessSetHash 0 resultHeaderMalformed 0 absentItemCommitment "" ownScript resultNoFault
      rejContradictDiffClass = wsStateData fSubjHdr tf.tfWitnessSetHash 0 resultHeaderMalformed 2 comm "" ownScript resultNativeMalformed
      rejMatchesAccused = wsStateData fSubjHdr tf.tfWitnessSetHash 0 resultHeaderMalformed 2 comm "" ownScript resultHeaderMalformed

      -- Compound-fault Direction B cases (accused = resultPending = -1, Phase 5 precedes Phase 6..12)
      fSubjPhase8 = forcedSubject tf.tfTxId "\x81" (Just (Constr 25 [I 0]))
      fSubjOutPlutus = forcedSubject tf.tfTxId "\x81" (Just (Constr 48 [I 1, I 0, I 3]))
      fSubjPhase12 = forcedSubject tf.tfTxId "\x81" (Just (Constr 46 []))
      fSubjPhase2 = forcedSubject tf.tfTxId "\x81" (Just (Constr 6 []))
      fSubjNetId = forcedSubject tf.tfTxId "\x81" (Just (Constr 5 []))
      fSubjPhase5Other = forcedSubject tf.tfTxId "\x81" (Just (Constr 9 [I 1]))
      cmpPhase8Convicts = wsStateData fSubjPhase8 tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultHeaderMalformed
      cmpOutPlutusConvicts = wsStateData fSubjOutPlutus tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript (resultPlutusRefusedBase + 5)
      cmpPhase12Convicts = wsStateData fSubjPhase12 tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultNativeMalformed
      cmpPhase8NoFault = wsStateData fSubjPhase8 tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultNoFault
      cmpPhase2Refused = wsStateData fSubjPhase2 tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultHeaderMalformed
      cmpNetIdRefused = wsStateData fSubjNetId tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultHeaderMalformed
      cmpPhase5Refused = wsStateData fSubjPhase5Other tf.tfWitnessSetHash 0 resultPending 2 comm "" ownScript resultHeaderMalformed

      tamperedSt = case accFaultSt of
        Constr 0 [b, l, c, cc, nh, _, rc] -> Constr 0 [b, l, c, cc, nh, B (bytes 32 0xff), rc]
        _ -> error "unreachable"

      baseTx = finalizeBaseTx name (some accFaultSt) []
      redShape = Constr 1 [Constr 0 [I (inputAt baseTx), I (outputAtAddr roles.proofAddress baseTx), I (redeemerAt baseTx (Minting roles.proofPolicy)), I 99]]
      sibIn = TxInInfo (refAt 0x44 2) (threadOut ownScript name (stepDatum (some accFaultSt)))
      sibTx = baseTx {inputs = baseTx.inputs <> [sibIn]}
      sibRed = mkFinRed (inputAt sibTx) (outputAtAddr roles.proofAddress sibTx) (redeemerAt sibTx (Minting roles.proofPolicy))

      spCases =
        [ runFin "wrongful acceptance: headerMalformed convicts" Accept accFaultSt
        , runFin "wrongful acceptance: plutus refused (105) convicts" Accept accPlutusFaultSt
        , runFin "wrongful acceptance: resultNoFault refused" Reject accNoFaultSt
        , runFin "wrongful acceptance: pending state refused" Reject accPendingSt
        , runFin "wrongful rejection: resultNoFault contradicts accused headerMalformed" Accept rejContradictNoFault
        , runFin "wrongful rejection: different fault class contradicts accused" Accept rejContradictDiffClass
        , runFin "wrongful rejection: matching accused class refused" Reject rejMatchesAccused
        , runFin "compound Direction B: Phase 5 headerMalformed convicts Phase 8 OutputNonCanonical" Accept cmpPhase8Convicts
        , runFin "compound Direction B: Phase 5 plutus refused convicts Phase 8 PlutusScriptUndecodable(kind=1)" Accept cmpOutPlutusConvicts
        , runFin "compound Direction B: Phase 5 nativeMalformed convicts Phase 12 ValueNotPreserved" Accept cmpPhase12Convicts
        , runFin "compound Direction B: resultNoFault does not convict Phase 8 OutputNonCanonical" Reject cmpPhase8NoFault
        , runFin "compound Direction B: Phase 5 fault does not convict Phase 2 FeeBelowMinimum" Reject cmpPhase2Refused
        , runFin "compound Direction B: Phase 5 fault does not convict NetworkIdMismatch (conservatively Phase 2)" Reject cmpNetIdRefused
        , runFin "compound Direction B: Phase 5 fault does not convict same-phase WitnessScriptHeaderMalformed" Reject cmpPhase5Refused
        , runFin "tampered checkpoint hash refused" Reject tamperedSt
        , spend ps "D1: trailing field on step_04 Args" d1Trailing baseTx redShape
        , spend ps "D2: sibling same-name thread spent alongside finalize" d2Sibling sibTx sibRed
        ]
          <> cancelCases psFor name (some accFaultSt)
          <> finalizeChecks ps name (some accFaultSt) [] mkFinRed
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "witness_script_decoding (P071)"
    [ step01Tests ledger
    , step02Tests ledger
    , step03Tests ledger
    , step04Tests ledger
    ]
