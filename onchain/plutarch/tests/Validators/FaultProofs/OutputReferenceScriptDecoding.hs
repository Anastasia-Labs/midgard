{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P072 (@output_reference_script_decoding@, all 6
validators, `.spend` + `.else`):

* @fraud_proofs/output_reference_script_decoding/step_01.main@
* @fraud_proofs/output_reference_script_decoding/step_02.main@
* @fraud_proofs/output_reference_script_decoding/step_03.main@
* @fraud_proofs/output_reference_script_decoding/step_04.main@
* @fraud_proofs/output_reference_script_decoding/step_05.main@
* @fraud_proofs/output_reference_script_decoding/step_06.main@
-}
module Validators.FaultProofs.OutputReferenceScriptDecoding (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Kernels.NativeTxSupport (blake, inlineC)
import Midgard.FaultProof.OutputReferenceScriptDecoding (
  absentOutputCommitment,
  outputCanonical,
  outputNonCanonical,
  outputScanning,
  resultDepthLimit,
  resultMalformed,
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
  orsdBoundData,
  orsdCtrlData,
  orsdInitialCtrlData,
  orsdOutputStateData,
  orsdScanStateData,
  plainOutputBytes,
  plutusV3Item,
  plutusV3Payload,
  scriptedOutputBytes,
  sigNativeItem,
  sigNativePayload,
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
  bodyOpening,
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
  hash28,
  headerDataFor,
  inputAt,
  mkTxFixture,
  nextHash,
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
 )

cat4 :: [Word8]
cat4 = [0x4f, 0x52, 0x53, 0x01]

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

addr29 :: ByteString
addr29 = "\x60" <> hash28 0x21

-- Step 01 ---------------------------------------------------------------------

step01Tests :: Ledger -> TestTree
step01Tests ledger =
  let title :: Text
      title = "fraud_proofs/output_reference_script_decoding/step_01.main"
      psFor = step1Params
      ps = psFor threadCs

      tf = mkTxFixture baseBody {bOutputs = [scriptedOutputBytes sigNativeItem]}
      txPhasRoot = singleLeafRoot tf.tfTxId tf.tfNormalSource
      accHeader = headerDataFor txPhasRoot 1 (blake "") 0 1_500 0 0
      accName = threadNameFor cat4 accHeader
      accOut0 = orsdBoundData (acceptedSubject tf.tfTxId) 0 resultPending
      (accTx, accIncl) = acceptedBlockTx cat4 accHeader tf txPhasRoot none accOut0
      accRed0 = Constr 1 [Constr 0 [acceptedSourceArg accIncl, I 0]]
      accRedShape = Constr 1 [Constr 0 [acceptedSourceArg accIncl, I 0, I 99]]
      (accNegTx, accNegIncl) = acceptedBlockTx cat4 accHeader tf txPhasRoot none (orsdBoundData (acceptedSubject tf.tfTxId) (-1) resultPending)

      keyD = Constr 0 [B (bytes 32 0x19), I 0]
      srcKey = serialise keyD
      mkForcedCase label expect reason idx accCls =
        let leaf = forcedLeaf tf (Just reason)
            (fPhas, memb) = forcedMembership keyD leaf
            fHeader = headerDataFor (blake "") 0 fPhas 1 1_500 0 0
            outSt = orsdBoundData (forcedSubject tf.tfTxId srcKey (Just reason)) idx accCls
            (tx, src) = forcedContinueTx cat4 fHeader memb none outSt
         in spend ps label expect tx (Constr 1 [Constr 0 [src, I idx]])

      spCases =
        [ spend ps "accepted source binds output_index=0" Accept accTx accRed0
        , spend ps "accepted source rejects negative output_index" Reject accNegTx (Constr 1 [Constr 0 [acceptedSourceArg accNegIncl, I (-1)]])
        , mkForcedCase "forced: OutputReferenceScriptMalformed (tag 26)" Accept (Constr 26 [I 0]) 0 resultMalformed
        , mkForcedCase "forced: OutputReferenceScriptNodeLimit (tag 27)" Accept (Constr 27 [I 2]) 2 resultNodeLimit
        , mkForcedCase "forced: OutputReferenceScriptDepthLimit (tag 28)" Accept (Constr 28 [I (-1)]) (-1) resultDepthLimit
        , mkForcedCase "forced: PlutusScriptUndecodable (kind=1, class=4 -> 104)" Accept (Constr 48 [I 1, I 0, I 4]) 0 (resultPlutusRefusedBase + 4)
        , mkForcedCase "forced: PlutusScriptUndecodable (kind=1, class=0 -> unreachable 100)" Accept (Constr 48 [I 1, I 0, I 0]) 0 resultUnreachableClass
        , mkForcedCase "forced: PlutusScriptUndecodable (kind=0 witness kind) refused" Reject (Constr 48 [I 0, I 0, I 4]) 0 (resultPlutusRefusedBase + 4)
        , mkForcedCase "forced: mismatched output_index refused" Reject (Constr 26 [I 1]) 0 resultMalformed
        , mkForcedCase "forced: outside reason (WitnessScriptHeaderMalformed tag 9) refused" Reject (Constr 9 [I 0]) 0 resultMalformed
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
      title = "fraud_proofs/output_reference_script_decoding/step_02.main"
      psFor th = [B scanHash, B terminalHash, B (symbolBytes th), B fpPolicy, B grammarPolicy]
      ps = psFor threadCs

      outs = [plainOutputBytes, scriptedOutputBytes sigNativeItem]
      tf = mkTxFixture baseBody {bOutputs = outs}
      hdr = headerDataFor (blake "") 0 (blake "") 0 1_500 0 0
      name = threadNameFor cat4 hdr
      f2 = tf.tfFields !! 2
      openN = bodyOpening tf.tfCompactNormal (inlineC f2)
      openF = bodyOpening tf.tfCompactForced (inlineC f2)
      accSubj = acceptedSubject tf.tfTxId
      gramIn = TxInInfo grammarRef (grammarCertOut tf.tfTxId 2 outs)

      mkTx dest inSt outSt refs =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [nextOut dest name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkRed dest opening absent gramOpt tx =
        Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress dest) tx), opening, boolD absent, gramOpt]]

      in0 = orsdBoundData accSubj 0 resultPending
      out0 = orsdOutputStateData in0 plainOutputBytes orsdInitialCtrlData outputScanning
      tx0 = mkTx scanHash in0 out0 []
      red0 = mkRed scanHash openN False none tx0
      red0Shape = Constr 1 [Constr 0 [I (inputAt tx0), I (outputAtAddr (scriptAddress scanHash) tx0), openN, boolD False, none, I 99]]

      in1 = orsdBoundData accSubj 1 resultPending
      out1 = orsdOutputStateData in1 (outs !! 1) orsdInitialCtrlData outputScanning
      tx1Gram = mkTx scanHash in1 out1 [gramIn]

      mkAbsent label expect idx useGram =
        let fSubj = forcedSubject tf.tfTxId "\x81" (Just (Constr 26 [I idx]))
            inAbs = orsdBoundData fSubj idx resultMalformed
            outAbs = orsdScanStateData fSubj idx resultMalformed 0 absentOutputCommitment "" terminalHash resultNoFault
            refs = [gramIn | useGram]
            tx = mkTx terminalHash inAbs outAbs refs
            gOpt = if useGram then some (I (refAtIdx tx grammarRef)) else none
         in spend ps label expect tx (mkRed terminalHash openF True gOpt tx)

      tfEmptyOut = mkTxFixture baseBody {bOutputs = [""]}
      openEmptyF = bodyOpening tfEmptyOut.tfCompactForced (inlineC (tfEmptyOut.tfFields !! 2))
      openEmptyN = bodyOpening tfEmptyOut.tfCompactNormal (inlineC (tfEmptyOut.tfFields !! 2))
      fSubjEmpty = forcedSubject tfEmptyOut.tfTxId "\x81" (Just (Constr 26 [I 0]))
      inEmptyB = orsdBoundData fSubjEmpty 0 resultMalformed
      outEmptyB = orsdScanStateData fSubjEmpty 0 resultMalformed 0 absentOutputCommitment "" terminalHash resultNoFault
      txEmptyB = mkTx terminalHash inEmptyB outEmptyB []
      accSubjEmpty = acceptedSubject tfEmptyOut.tfTxId
      inEmptyA = orsdBoundData accSubjEmpty 0 resultPending
      outEmptyA = orsdScanStateData accSubjEmpty 0 resultPending 0 absentOutputCommitment "" terminalHash resultNoFault
      txEmptyA = mkTx terminalHash inEmptyA outEmptyA []

      spCases =
        [ spend ps "walked: output 0 opens OutputDescriptorStateV1 at step_03" Accept tx0 red0
        , spend ps "grammar-certified: output 1 opens OutputDescriptorStateV1 at step_03" Accept tx1Gram (mkRed scanHash openN False (some (I (refAtIdx tx1Gram grammarRef))) tx1Gram)
        , mkAbsent "absent (walked): output_index at count (2) routes to step_06" Accept 2 False
        , mkAbsent "absent (walked): negative output_index (-1) routes to step_06" Accept (-1) False
        , mkAbsent "absent (walked): output_index = 2^63 routes to step_06" Accept 9_223_372_036_854_775_808 False
        , mkAbsent "absent (walked): in-range output_index (1) refused" Reject 1 False
        , mkAbsent "absent (certified): output_index at count (2) routes to step_06" Accept 2 True
        , mkAbsent "absent (certified): in-range output_index (1) refused" Reject 1 True
        , spend ps "Direction B: empty output routes directly to step_06 resultNoFault" Accept txEmptyB (mkRed terminalHash openEmptyF False none txEmptyB)
        , spend ps "Direction A: empty output refused" Reject txEmptyA (mkRed terminalHash openEmptyN False none txEmptyA)
        , spend ps "D1: trailing field on step_02 Args" d1Trailing tx0 red0Shape
        ]
          <> cancelCases psFor name (some in0)
          <> continueCases
            "walked"
            ps
            threadCs
            name
            tx0
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in Constr 1 [Constr 0 [I i, I o, openN, boolD False, none]])
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 03 ---------------------------------------------------------------------

step03Tests :: Ledger -> TestTree
step03Tests ledger =
  let title :: Text
      title = "fraud_proofs/output_reference_script_decoding/step_03.main"
      psFor th = [B nextHash, B (symbolBytes th)]
      ps = psFor threadCs

      scrOut = scriptedOutputBytes sigNativeItem
      tf = mkTxFixture baseBody {bOutputs = [scrOut]}
      hdr = headerDataFor (blake "") 0 (blake "") 0 1_500 0 0
      name = threadNameFor cat4 hdr
      accSubj = acceptedSubject tf.tfTxId
      bnd = orsdBoundData accSubj 0 resultPending

      mkTx dest inSt outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut dest name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkRed dest win tx =
        Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress dest) tx), B win]]

      ctrl0 = orsdInitialCtrlData
      ctrl1 = orsdCtrlData 1 33 3 0 addr29 0 0 0 (-1) (-1) (-1) 0
      ctrl2 = orsdCtrlData 4 41 3 0 addr29 2_000_000 5 0 (-1) (-1) (-1) 0
      ctrl3 = orsdCtrlData 6 46 3 1 addr29 2_000_000 5 32 0 42 46 32
      ctrl4 = orsdCtrlData 4 78 3 1 addr29 2_000_000 5 0 0 42 46 32
      ctrl5 = orsdCtrlData 7 78 3 1 addr29 2_000_000 5 0 0 42 46 32

      st0 = orsdOutputStateData bnd scrOut ctrl0 outputScanning
      st1 = orsdOutputStateData bnd scrOut ctrl1 outputScanning
      st2 = orsdOutputStateData bnd scrOut ctrl2 outputScanning
      st3 = orsdOutputStateData bnd scrOut ctrl3 outputScanning
      st4 = orsdOutputStateData bnd scrOut ctrl4 outputScanning
      st5 = orsdOutputStateData bnd scrOut ctrl5 outputCanonical

      tx01 = mkTx ownScript st0 st1
      red01 = mkRed ownScript scrOut tx01
      red01Shape = Constr 1 [Constr 0 [I (inputAt tx01), I (outputAtAddr (scriptAddress ownScript) tx01), B scrOut, I 99]]
      tx12 = mkTx ownScript st1 st2
      tx23 = mkTx ownScript st2 st3
      tx34 = mkTx ownScript st3 st4
      tx45 = mkTx nextHash st4 st5

      badWin = BS.cons 0xa2 (BS.drop 1 scrOut)
      badOut = "\x80" <> BS.drop 1 scrOut
      stBad = orsdOutputStateData bnd badOut ctrl0 outputScanning
      txBad = mkTx ownScript stBad (orsdOutputStateData bnd badOut ctrl0 2)
      fBnd = orsdBoundData (forcedSubject tf.tfTxId "\x81" (Just (Constr 26 [I 0]))) 0 resultMalformed
      stBadB = orsdOutputStateData fBnd badOut ctrl0 outputScanning
      txBadB = mkTx nextHash stBadB (orsdOutputStateData fBnd badOut ctrl0 outputNonCanonical)

      spCases =
        [ spend ps "step 0->1: required fields (self-loop)" Accept tx01 red01
        , spend ps "step 1->2: value header (self-loop)" Accept tx12 (mkRed ownScript scrOut tx12)
        , spend ps "step 2->3: optional ref-script header (self-loop)" Accept tx23 (mkRed ownScript scrOut tx23)
        , spend ps "step 3->4: ref-script payload chunk (self-loop)" Accept tx34 (mkRed ownScript scrOut tx34)
        , spend ps "step 4->5: finish -> outputCanonical routes to step_04" Accept tx45 (mkRed nextHash "" tx45)
        , spend ps "tampered window fails chunk hash check" Reject tx01 (mkRed ownScript badWin tx01)
        , spend ps "non-canonical output refused" Reject txBad (mkRed ownScript badOut txBad)
        , spend ps "Direction B: non-canonical output routes to step_04 outputNonCanonical" Accept txBadB (mkRed nextHash badOut txBadB)
        , spend ps "D1: trailing field on step_03 Args" d1Trailing tx01 red01Shape
        ]
          <> cancelCases psFor name (some st4)
          <> continueCases
            "finish"
            ps
            threadCs
            name
            tx45
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in Constr 1 [Constr 0 [I i, I o, B ""]])
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 04 ---------------------------------------------------------------------

step04Tests :: Ledger -> TestTree
step04Tests ledger =
  let title :: Text
      title = "fraud_proofs/output_reference_script_decoding/step_04.main"
      psFor th = [B scanHash, B (symbolBytes th), B fpPolicy, B decodePolicy, B grammarPolicy]
      ps = psFor threadCs

      outs =
        [ plainOutputBytes
        , scriptedOutputBytes sigNativeItem
        , scriptedOutputBytes emptyNativeItem
        , scriptedOutputBytes plutusV3Item
        , scriptedOutputBytes allNestedNativeItem
        ]
      tf = mkTxFixture baseBody {bOutputs = outs}
      hdr = headerDataFor (blake "") 0 (blake "") 0 1_500 0 0
      name = threadNameFor cat4 hdr
      f2 = tf.tfFields !! 2
      openN = bodyOpening tf.tfCompactNormal (inlineC f2)
      accSubj = acceptedSubject tf.tfTxId
      gramIn = TxInInfo grammarRef (grammarCertOut tf.tfTxId 2 outs)

      mkTx inSt outSt refs =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [nextOut scanHash name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkRed recIdx gramOpt tx =
        Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress scanHash) tx), openN, I recIdx, gramOpt]]

      ctrl0 = orsdCtrlData 7 41 2 0 addr29 2_000_000 5 0 (-1) (-1) (-1) 0
      st0 = orsdOutputStateData (orsdBoundData accSubj 0 resultPending) plainOutputBytes ctrl0 outputCanonical
      out0 = orsdScanStateData accSubj 0 resultPending 0 (boundedItemCommM 2 0 "") "" scanHash resultNoFault
      tx0 = mkTx st0 out0 []
      red0 = mkRed (-1) none tx0

      out1Bytes = outs !! 1
      ctrl1 = orsdCtrlData 7 (toInteger (BS.length out1Bytes)) 3 1 addr29 2_000_000 5 0 0 42 46 (toInteger (BS.length sigNativePayload))
      st1 = orsdOutputStateData (orsdBoundData accSubj 1 resultPending) out1Bytes ctrl1 outputCanonical
      sigCtrlCbor = encodeStructCtrlM (initialStructCtrlM 4 (toInteger (BS.length sigNativePayload)))
      out1 = orsdScanStateData accSubj 1 resultPending (toInteger (BS.length sigNativeItem)) (boundedItemCommM 2 1 sigNativeItem) sigCtrlCbor scanHash resultPending
      tx1 = mkTx st1 out1 []
      red1 = mkRed (-1) none tx1
      red1Shape = Constr 1 [Constr 0 [I (inputAt tx1), I (outputAtAddr (scriptAddress scanHash) tx1), openN, I (-1), none, I 99]]

      out2Bytes = outs !! 2
      ctrl2 = orsdCtrlData 7 (toInteger (BS.length out2Bytes)) 3 1 addr29 2_000_000 5 0 0 42 45 0
      st2 = orsdOutputStateData (orsdBoundData accSubj 2 resultPending) out2Bytes ctrl2 outputCanonical
      out2 = orsdScanStateData accSubj 2 resultPending (toInteger (BS.length emptyNativeItem)) (boundedItemCommM 2 2 emptyNativeItem) "" scanHash resultMalformed
      tx2 = mkTx st2 out2 []

      out3Bytes = outs !! 3
      ctrl3 = orsdCtrlData 7 (toInteger (BS.length out3Bytes)) 3 1 addr29 2_000_000 5 0 3 42 45 (toInteger (BS.length plutusV3Payload))
      st3 = orsdOutputStateData (orsdBoundData accSubj 3 resultPending) out3Bytes ctrl3 outputCanonical
      out3Dec = orsdScanStateData accSubj 3 resultPending (toInteger (BS.length plutusV3Item)) (boundedItemCommM 2 3 plutusV3Item) "" scanHash resultNoFault
      out3Ref = orsdScanStateData accSubj 3 resultPending (toInteger (BS.length plutusV3Item)) (boundedItemCommM 2 3 plutusV3Item) "" scanHash (resultPlutusRefusedBase + 7)
      recDecIn = decodeRecordRefIn 3 plutusV3Payload Nothing
      recRefIn = decodeRecordRefIn 3 plutusV3Payload (Just 7)
      tx3Dec = mkTx st3 out3Dec [recDecIn]
      tx3Ref = mkTx st3 out3Ref [recRefIn]

      out4Bytes = outs !! 4
      ctrl4 = orsdCtrlData 7 (toInteger (BS.length out4Bytes)) 3 1 addr29 2_000_000 5 0 0 42 46 (toInteger (BS.length allNestedPayload))
      st4 = orsdOutputStateData (orsdBoundData accSubj 4 resultPending) out4Bytes ctrl4 outputCanonical
      allCtrlCbor = encodeStructCtrlM (initialStructCtrlM 4 (toInteger (BS.length allNestedPayload)))
      out4 = orsdScanStateData accSubj 4 resultPending (toInteger (BS.length allNestedNativeItem)) (boundedItemCommM 2 4 allNestedNativeItem) allCtrlCbor scanHash resultPending
      tx4Gram = mkTx st4 out4 [gramIn]

      stNotCanon = orsdOutputStateData (orsdBoundData accSubj 1 resultPending) out1Bytes ctrl1 outputScanning
      txNotCanon = mkTx stNotCanon out1 []

      fSubjNC = forcedSubject tf.tfTxId "\x81" (Just (Constr 26 [I 0]))
      stNCB = orsdOutputStateData (orsdBoundData fSubjNC 0 resultMalformed) plainOutputBytes ctrl0 outputNonCanonical
      outNCB = orsdScanStateData fSubjNC 0 resultMalformed 0 absentOutputCommitment "" scanHash resultNoFault
      txNCB = mkTx stNCB outNCB []
      stNCA = orsdOutputStateData (orsdBoundData accSubj 0 resultPending) plainOutputBytes ctrl0 outputNonCanonical
      txNCA = mkTx stNCA out0 []

      spCases =
        [ spend ps "walked: output without ref script -> resultNoFault" Accept tx0 red0
        , spend ps "walked: native sig ref script -> resultPending" Accept tx1 red1
        , spend ps "walked: empty native ref script -> resultMalformed" Accept tx2 (mkRed (-1) none tx2)
        , spend ps "walked: PlutusV3 ref script Decoded -> resultNoFault" Accept tx3Dec (mkRed 0 none tx3Dec)
        , spend ps "walked: PlutusV3 ref script Refused(7) -> 107" Accept tx3Ref (mkRed 0 none tx3Ref)
        , spend ps "walked: PlutusV3 without record (-1) refused" Reject tx3Dec (mkRed (-1) none tx3Dec)
        , spend ps "grammar-certified: allNestedNativeItem at output 4" Accept tx4Gram (mkRed (-1) (some (I (refAtIdx tx4Gram grammarRef))) tx4Gram)
        , spend ps "non-canonical outcome refused" Reject txNotCanon (mkRed (-1) none txNotCanon)
        , spend ps "Direction B: outputNonCanonical routes to step_05 resultNoFault" Accept txNCB (mkRed (-1) none txNCB)
        , spend ps "Direction A: outputNonCanonical refused" Reject txNCA (mkRed (-1) none txNCA)
        , spend ps "D1: trailing field on step_04 Args" d1Trailing tx1 red1Shape
        ]
          <> cancelCases psFor name (some st1)
          <> continueCases
            "bind"
            ps
            threadCs
            name
            tx1
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in Constr 1 [Constr 0 [I i, I o, openN, I (-1), none]])
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 05 ---------------------------------------------------------------------

step05Tests :: Ledger -> TestTree
step05Tests ledger =
  let title :: Text
      title = "fraud_proofs/output_reference_script_decoding/step_05.main"
      psFor th = [B terminalHash, B (symbolBytes th)]
      ps = psFor threadCs

      tf = mkTxFixture baseBody {bOutputs = [scriptedOutputBytes sigNativeItem]}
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

      empComm = boundedItemCommM 2 2 emptyNativeItem
      empIn = orsdScanStateData accSubj 2 resultPending (toInteger (BS.length emptyNativeItem)) empComm "" ownScript resultMalformed
      empOut = orsdScanStateData accSubj 2 resultPending (toInteger (BS.length emptyNativeItem)) empComm "" terminalHash resultMalformed
      txClosed = mkTx terminalHash empIn empOut

      sigLen = toInteger (BS.length sigNativeItem)
      sigComm = boundedItemCommM 2 1 sigNativeItem
      sigProof0 = boundedItemChunkProofM 2 1 sigNativeItem 0
      sigInitCbor = encodeStructCtrlM (initialStructCtrlM 4 (toInteger (BS.length sigNativePayload)))
      sigIn = orsdScanStateData accSubj 1 resultPending sigLen sigComm sigInitCbor ownScript resultPending
      sigOut = orsdScanStateData accSubj 1 resultPending sigLen sigComm sigInitCbor terminalHash resultNoFault
      txSig = mkTx terminalHash sigIn sigOut
      redSig = mkRed terminalHash sigInitCbor (some sigProof0) none [] 4 txSig
      redSigShape = Constr 1 [Constr 0 [I (inputAt txSig), I (outputAtAddr (scriptAddress terminalHash) txSig), B sigInitCbor, some sigProof0, none, List [], I 4, I 99]]

      allLen = toInteger (BS.length allNestedNativeItem)
      allComm = boundedItemCommM 2 4 allNestedNativeItem
      allProof0 = boundedItemChunkProofM 2 4 allNestedNativeItem 0
      allInitCbor = encodeStructCtrlM (initialStructCtrlM 4 (toInteger (BS.length allNestedPayload)))
      frameRem2 = FrameM "" 1 2 2 0 0
      frameRem1 = FrameM "" 1 2 1 0 0
      midCtrl = StructCtrlM 1 4 39 (4 + toInteger (BS.length allNestedPayload)) (hashFrameM frameRem2) 1 2
      midCbor = encodeStructCtrlM midCtrl
      allIn0 = orsdScanStateData accSubj 4 resultPending allLen allComm allInitCbor ownScript resultPending
      allMid = orsdScanStateData accSubj 4 resultPending allLen allComm midCbor ownScript resultPending
      allDone = orsdScanStateData accSubj 4 resultPending allLen allComm midCbor terminalHash resultNoFault
      txAllA = mkTx ownScript allIn0 allMid
      txAllB = mkTx terminalHash allMid allDone
      redAllB = mkRed terminalHash midCbor (some allProof0) none [frameDataM frameRem2, frameDataM frameRem1] 6 txAllB
      redAllBFrameShape = mkRed terminalHash midCbor (some allProof0) none [frameDataExtraM frameRem2, frameDataM frameRem1] 6 txAllB

      badLen = toInteger (BS.length badNativePayloadItem)
      badComm = boundedItemCommM 2 0 badNativePayloadItem
      badProof0 = boundedItemChunkProofM 2 0 badNativePayloadItem 0
      badInitCbor = encodeStructCtrlM (initialStructCtrlM 3 2)
      badIn = orsdScanStateData accSubj 0 resultPending badLen badComm badInitCbor ownScript resultPending
      badOut = orsdScanStateData accSubj 0 resultPending badLen badComm badInitCbor terminalHash resultMalformed
      txBad = mkTx terminalHash badIn badOut

      spCases =
        [ spend ps "closed pass-through forwards resultMalformed to step_06" Accept txClosed (mkRed terminalHash "" none none [] 0 txClosed)
        , spend ps "closed pass-through refuses non-empty frames" Reject txClosed (mkRed terminalHash "" none none [frameDataM frameRem2] 0 txClosed)
        , spend ps "single-segment sigNativeItem completes to resultNoFault" Accept txSig redSig
        , spend ps "multi-segment allNestedNativeItem seg A self-loops to ownScript" Accept txAllA (mkRed ownScript allInitCbor (some allProof0) none [] 2 txAllA)
        , spend ps "multi-segment allNestedNativeItem seg B consumes 2 frames and closes" Accept txAllB redAllB
        , spend ps "D1: extra field on NativeScriptFrameV1 (Scan.hs)" d1FrameExtra txAllB redAllBFrameShape
        , spend ps "malformed native payload closes with resultMalformed" Accept txBad (mkRed terminalHash badInitCbor (some badProof0) none [] 2 txBad)
        , spend ps "D1: trailing field on step_05 Args" d1Trailing txSig redSigShape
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

-- Step 06 ---------------------------------------------------------------------

step06Tests :: Ledger -> TestTree
step06Tests ledger =
  let title :: Text
      title = "fraud_proofs/output_reference_script_decoding/step_06.main"
      psFor th = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes th)]
      ps = psFor roles.threadPolicy

      tf = mkTxFixture baseBody {bOutputs = [scriptedOutputBytes emptyNativeItem]}
      hdr = headerDataFor (blake "") 0 (blake "") 0 1_500 0 0
      name = threadNameFor cat4 hdr
      accSubj = acceptedSubject tf.tfTxId
      comm = boundedItemCommM 2 0 emptyNativeItem

      mkFinRed i o pr = Constr 1 [Constr 0 [I i, I o, I pr]]
      runFin label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend ps label expect tx (mkFinRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)))

      accFaultSt = orsdScanStateData accSubj 0 resultPending 3 comm "" ownScript resultMalformed
      accPlutusFaultSt = orsdScanStateData accSubj 0 resultPending 3 comm "" ownScript (resultPlutusRefusedBase + 7)
      accNoFaultSt = orsdScanStateData accSubj 0 resultPending 3 comm "" ownScript resultNoFault
      accPendingSt = orsdScanStateData accSubj 0 resultPending 3 comm "" ownScript resultPending

      fSubjMal = forcedSubject tf.tfTxId "\x81" (Just (Constr 26 [I 0]))
      rejContradictNoFault = orsdScanStateData fSubjMal 0 resultMalformed 0 absentOutputCommitment "" ownScript resultNoFault
      rejContradictDiffClass = orsdScanStateData fSubjMal 0 resultMalformed 3 comm "" ownScript resultNodeLimit
      rejMatchesAccused = orsdScanStateData fSubjMal 0 resultMalformed 3 comm "" ownScript resultMalformed

      baseTx = finalizeBaseTx name (some accFaultSt) []
      redShape = Constr 1 [Constr 0 [I (inputAt baseTx), I (outputAtAddr roles.proofAddress baseTx), I (redeemerAt baseTx (Minting roles.proofPolicy)), I 99]]
      sibIn = TxInInfo (refAt 0x44 2) (threadOut ownScript name (stepDatum (some accFaultSt)))
      sibTx = baseTx {inputs = baseTx.inputs <> [sibIn]}
      sibRed = mkFinRed (inputAt sibTx) (outputAtAddr roles.proofAddress sibTx) (redeemerAt sibTx (Minting roles.proofPolicy))

      spCases =
        [ runFin "wrongful acceptance: resultMalformed convicts" Accept accFaultSt
        , runFin "wrongful acceptance: plutus refused (107) convicts" Accept accPlutusFaultSt
        , runFin "wrongful acceptance: resultNoFault refused" Reject accNoFaultSt
        , runFin "wrongful acceptance: pending state refused" Reject accPendingSt
        , runFin "wrongful rejection: resultNoFault contradicts accused malformed" Accept rejContradictNoFault
        , runFin "wrongful rejection: different fault class contradicts accused" Accept rejContradictDiffClass
        , runFin "wrongful rejection: matching accused class refused" Reject rejMatchesAccused
        , spend ps "D1: trailing field on step_06 Args" d1Trailing baseTx redShape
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
    "output_reference_script_decoding (P072)"
    [ step01Tests ledger
    , step02Tests ledger
    , step03Tests ledger
    , step04Tests ledger
    , step05Tests ledger
    , step06Tests ledger
    ]
