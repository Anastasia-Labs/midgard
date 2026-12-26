{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P073 (@native_script_decoding@, all 6
validators, `.spend` + `.else`):

* @fraud_proofs/native_script_decoding/step_01.main@
* @fraud_proofs/native_script_decoding/step_02.main@
* @fraud_proofs/native_script_decoding/step_03_open_subject.main@
* @fraud_proofs/native_script_decoding/step_03_bind_descriptor.main@
* @fraud_proofs/native_script_decoding/step_03_advance_or_close.main@
* @fraud_proofs/native_script_decoding/step_04.main@
-}
module Validators.FaultProofs.NativeScriptDecoding (tests) where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Kernels.NativeTxSupport (blake, inlineC)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.NativeScriptDecoding.Engine (
  classPending,
  languageUnbound,
  machineControlDomain,
  outpointSourceReference,
  outpointSourceSpend,
  refusalClassDepthLimit,
  refusalClassMalformed,
  refusalClassNodeLimit,
 )
import Midgard.Lib.NativeScript.Scan (stageFinalize, stageFrame, stageTerminal, stageToken)
import Midgard.Lib.TransitionTrace (eventToStepRootDomain, transitionTraceRootDomain)
import PlutusLedgerApi.V3 (Credential (..), Data (..), ScriptHash (..), ScriptPurpose (..), TxInInfo (..), toBuiltin, toData)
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
  cborBytesM,
  cborUintM,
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
  acceptedSubject,
  baseBody,
  blake224,
  blockRef,
  bodyOpening,
  boolD,
  countedRoot,
  emptyRoot,
  finalizeBaseTx,
  finalizeChecks,
  forcedLeaf,
  forcedMembership,
  forcedSubject,
  hash28,
  headerDataFor,
  hubRef,
  inputAt,
  inputItem,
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
cat4 = [0x00, 0x00, 0x00, 0x0d]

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

-- Shared P073 model helpers ---------------------------------------------------

hashCtrlM :: ByteString -> ByteString
hashCtrlM ctrlCbor = blake (machineControlDomain <> ctrlCbor)

scanStateD ::
  Integer -> -- direction
  Integer -> -- source_kind
  ByteString -> -- verified_tx_id
  ByteString -> -- tx_order_id
  Integer -> -- scan_reason_class
  ByteString -> -- prior_ledger_root
  Integer -> -- outpoint_source_kind
  Integer -> -- outpoint_cursor
  ByteString -> -- outpoint_key_hash
  Integer -> -- reference_script_language
  Integer -> -- output_index
  Integer -> -- total_length
  ByteString -> -- item_commitment
  ByteString -> -- machine_state_hash
  Integer -> -- refusal_class
  Data
scanStateD dir src tid oid rcls prior opSrc opCur opKH rLang outIdx totLen comm mach refCls =
  Constr
    0
    [ I dir
    , I src
    , B tid
    , B oid
    , I rcls
    , B prior
    , I opSrc
    , I opCur
    , B opKH
    , I rLang
    , I outIdx
    , I totLen
    , B comm
    , B mach
    , I refCls
    ]

preBindStateD :: Integer -> Integer -> ByteString -> ByteString -> Integer -> ByteString -> Integer -> Integer -> Data
preBindStateD dir src tid oid rcls prior opSrc opCur =
  scanStateD dir src tid oid rcls prior opSrc opCur "" languageUnbound (-1) (-1) "" "" classPending

compoundStateWith :: Data -> Data -> Bool -> Data
compoundStateWith (Constr 0 fs) subj mismatch = Constr 0 (fs <> [subj, boolD mismatch])
compoundStateWith other _ _ = other

nibAt :: ByteString -> Int -> Int
nibAt bs i =
  let b = fromIntegral (BS.index bs (i `div` 2))
   in if even i then b `div` 16 else b `mod` 16

merkle16Branch :: Int -> ByteString -> ByteString -> ByteString
merkle16Branch nibble node neighbors =
  let s8 = BS.take 32 neighbors
      s4 = BS.take 32 (BS.drop 32 neighbors)
      s2 = BS.take 32 (BS.drop 64 neighbors)
      s1 = BS.take 32 (BS.drop 96 neighbors)
      comb a b = blake (a <> b)
      side b n s = if b then comb s n else comb n s
      pair = side (testBit nibble 0) node s1
      four = side (testBit nibble 1) pair s2
      eight = side (testBit nibble 2) four s4
   in side (testBit nibble 3) eight s8

depth64BranchMpf :: Data -> Data -> (ByteString, [Data])
depth64BranchMpf k v =
  let path = blake (serialise k)
      vh = blake (serialise v)
      neighs = [bytes 128 (fromIntegral (0x10 + i)) | i <- [0 :: Int .. 63]]
      steps = [Constr 0 [I 0, B n] | n <- neighs]
      leafH = blake ("\xff" <> vh)
      root = foldr (\(i, n) acc -> blake (merkle16Branch (nibAt path i) acc n)) leafH (zip [0 .. 63] neighs)
   in (root, steps)

chunkCredLocal :: Credential
chunkCredLocal = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

chunkPurposeLocal :: ScriptPurpose
chunkPurposeLocal = Rewarding chunkCredLocal

openedStateD :: Integer -> Integer -> ByteString -> ByteString -> Integer -> ByteString -> Integer -> Integer -> ByteString -> Integer -> Data
openedStateD dir src tid oid rcls prior opSrc opCur opKey outIdx =
  scanStateD dir src tid oid rcls prior opSrc opCur (blake opKey) languageUnbound outIdx (-1) "" "" classPending

boundStateD ::
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Data
boundStateD dir src tid oid rcls prior opSrc opCur opKey rLang outIdx totLen comm mach refCls =
  scanStateD dir src tid oid rcls prior opSrc opCur (blake opKey) rLang outIdx totLen comm mach refCls

canonicalAddr :: ByteString
canonicalAddr = BS.cons 0x60 (hash28 0x11)

-- | Build canonical @LedgerOutputCommitmentV1@ CBOR for a descriptor with the given reference script.
descriptorCborM :: Integer -> Integer -> ByteString -> (ByteString, ByteString)
descriptorCborM outIdx refLang refItem =
  let outComm = boundedItemCommM 2 outIdx "\xa2\x00\x40\x01\x00"
      emptyFront = blake "MidgardValidationMerkleFrontierV1\x00\x80"
      zeroRoot = bytes 32 0x00
      summary = "\x83\x58\x20" <> zeroRoot <> "\x01\x01"
      (langEnc, refHash, refTot, refComm) =
        if refLang == -1
          then ("\x20", "", 0, "")
          else
            let h = blake224 (BS.cons (fromInteger refLang) (if refLang == 0 then sigNativePayload else plutusV3Payload))
                comm = boundedItemCommM 2 outIdx refItem
             in (cborUintM refLang, h, toInteger (BS.length refItem), comm)
      desc =
        "\x90\x01"
          <> cborUintM outIdx
          <> cborUintM 42
          <> "\x58\x20"
          <> outComm
          <> cborBytesM canonicalAddr
          <> cborUintM 2_000_000
          <> cborUintM 0
          <> "\x58\x20"
          <> emptyFront
          <> cborUintM 5
          <> langEnc
          <> cborBytesM refHash
          <> cborUintM refTot
          <> cborBytesM refComm
          <> summary
          <> summary
          <> summary
   in (desc, refComm)

-- | Build header + event-to-step membership + transition-step membership for step-02.
claimHeaderAndProofs ::
  ByteString -> -- forced_transactions_root (counted)
  Integer -> -- forced_transaction_count
  Data -> -- eventKey (Constr 2 [B txId] or Constr 1 [keyD])
  Integer -> -- phaseTag (2 = L2Transaction, 1 = ForcedTransaction)
  ByteString -> -- prior_ledger_root
  (Data, Data, Data)
claimHeaderAndProofs forcedCountedRoot forcedCount evKey phaseTag priorRoot =
  let evVal = Constr 0 [I 0, Constr phaseTag []]
      stepVal = Constr 0 [I 1, I 0, evKey, Constr phaseTag [], B priorRoot, B (bytes 32 0xbb), I 0, I 0]
      evPhas = singleLeafRoot (serialise evKey) (serialise evVal)
      stepPhas = singleLeafRoot (serialise (I 0)) (serialise stepVal)
      evCounted = countedRoot eventToStepRootDomain evPhas 1
      stepCounted = countedRoot transitionTraceRootDomain stepPhas 1
      hdr =
        Constr
          0
          [ B emptyRoot -- 0 prev_utxos_root
          , B emptyRoot -- 1 utxos_root
          , B emptyRoot -- 2 withdrawals_root
          , B forcedCountedRoot -- 3 forced_transactions_root
          , B emptyRoot -- 4 transactions_root
          , B emptyRoot -- 5 deposits_root
          , B stepCounted -- 6 transition_trace_root
          , B evCounted -- 7 event_to_step_root
          , B emptyRoot -- 8 validation_traces_root
          , I 0 -- 9 withdrawal_count
          , I forcedCount -- 10 forced_transaction_count
          , I 0 -- 11 l2_transaction_count
          , I 0 -- 12 deposit_count
          , I 1 -- 13 total_event_count
          , I 1 -- 14 transition_step_count
          , I 0 -- 15 validation_trace_count
          , I 1_000 -- 16 start_time
          , I 2_000 -- 17 end_time
          , I 1_500 -- 18 block_slot
          , I 0 -- 19 expected_network_id
          , I 0 -- 20 min_fee_a
          , I 0 -- 21 min_fee_b
          , I 0 -- 22 total_fees
          , B (hash28 0x00) -- 23 prev_header_hash
          , B (hash28 0x01) -- 24 operator_vkey
          , I 1 -- 25 protocol_version
          ]
      evMemb = Constr 0 [Constr eventToStepRootDomain [], B evCounted, B evPhas, I 1, evKey, evVal, List []]
      stepMemb = Constr 0 [Constr transitionTraceRootDomain [], B stepCounted, B stepPhas, I 1, I 0, stepVal, List []]
   in (hdr, evMemb, stepMemb)

mkContTx :: ByteString -> ByteString -> Data -> Data -> Tx
mkContTx dest name inSt outSt =
  emptyTx
    { inputs = [threadIn name (stepDatum (some inSt))]
    , outputs = [nextOut dest name (stepDatum (some outSt))]
    , signatories = [prover]
    }

-- Step 01 ---------------------------------------------------------------------

step01Tests :: Ledger -> TestTree
step01Tests ledger =
  let title :: Text
      title = "fraud_proofs/native_script_decoding/step_01.main"
      psFor = step1Params
      ps = psFor threadCs

      tf = mkTxFixture baseBody
      txPhasRoot = singleLeafRoot tf.tfTxId tf.tfNormalSource
      accHeader = headerDataFor txPhasRoot 1 emptyRoot 0 1_500 0 0
      accName = threadNameFor cat4 accHeader
      boundAccSt = Constr 0 [acceptedSubject tf.tfTxId]
      (accTx, accIncl) = acceptedBlockTx cat4 accHeader tf txPhasRoot none boundAccSt
      accRed = Constr 1 [Constr 0 [accIncl]]
      accRedTrail = Constr 1 [Constr 0 [accIncl, I 99]]

      forcedOutSt = Constr 1 []
      forcedTx =
        emptyTx
          { inputs = [threadIn accName (stepDatum none)]
          , outputs = [nextOut nextHash accName (stepDatum (some forcedOutSt))]
          , signatories = [prover]
          }
      forcedRed = Constr 1 [Constr 1 [I 0, I 0]]
      forcedRedTrail = Constr 1 [Constr 1 [I 0, I 0, I 99]]

      -- Reject non-None input state on both arms
      (accPriorTx, accPriorIncl) = acceptedBlockTx cat4 accHeader tf txPhasRoot (some (I 0)) boundAccSt
      forcedPriorTx = forcedTx {inputs = [threadIn accName (stepDatum (some (I 0)))]}

      -- Reject invalid validity scalar on normal leaf
      tfInvalid = mkTxFixture baseBody {bValidityCode = 1}
      invRoot = singleLeafRoot tfInvalid.tfTxId tfInvalid.tfNormalSource
      invHdr = headerDataFor invRoot 1 emptyRoot 0 1_500 0 0
      (invTx, invIncl) = acceptedBlockTx cat4 invHdr tfInvalid invRoot none (Constr 0 [acceptedSubject tfInvalid.tfTxId])

      normContinueRed edit tx =
        let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
            incl =
              Constr
                0
                [ Constr
                    0
                    [ I i
                    , I o
                    , I (refAtIdx tx hubRef)
                    , I (refAtIdx tx blockRef)
                    , B tf.tfTxId
                    , B tf.tfNormalSource
                    , B txPhasRoot
                    , List []
                    ]
                ]
         in Constr 1 [Constr 0 [incl]]
      forcedContinueRed edit tx =
        let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
         in Constr 1 [Constr 1 [I i, I o]]

      spCases =
        [ spend ps "BindNormalTransaction: valid accepted tx -> BoundAccepted" Accept accTx accRed
        , spend ps "BindNormalTransaction: rejects non-None prior state" Reject accPriorTx (Constr 1 [Constr 0 [accPriorIncl]])
        , spend ps "BindNormalTransaction: rejects TxIsInvalid normal leaf" Reject invTx (Constr 1 [Constr 0 [invIncl]])
        , spend ps "RecordForcedSource: valid -> PendingForced" Accept forcedTx forcedRed
        , spend ps "RecordForcedSource: rejects non-None prior state" Reject forcedPriorTx forcedRed
        , spend ps "RecordForcedSource: rejects substituted output state" Reject (forcedTx {outputs = [nextOut nextHash accName (stepDatum (some (I 0)))]}) forcedRed
        , spend ps "D1: trailing field on BindNormalTransaction" d1Trailing accTx accRedTrail
        , spend ps "D1: trailing field on RecordForcedSource" d1Trailing forcedTx forcedRedTrail
        ]
          <> cancelCases psFor accName none
          <> continueCases "BindNormalTransaction" ps threadCs accName accTx normContinueRed
          <> continueCases "RecordForcedSource" ps threadCs accName forcedTx forcedContinueRed
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 02 ---------------------------------------------------------------------

step02Tests :: Ledger -> TestTree
step02Tests ledger =
  let title :: Text
      title = "fraud_proofs/native_script_decoding/step_02.main"
      psFor th = [B scanHash, B (symbolBytes th)]
      ps = psFor threadCs

      tf = mkTxFixture baseBody
      priorRoot = bytes 32 0x55
      keyD = Constr 0 [B (bytes 32 0x19), I 0]
      srcKey = serialise keyD

      -- Normal claim (Direction A)
      (nHdr, nEvM, nStepM) = claimHeaderAndProofs emptyRoot 0 (Constr 2 [B tf.tfTxId]) 2 priorRoot
      nName = threadNameFor cat4 nHdr
      nInSt = Constr 0 [acceptedSubject tf.tfTxId]
      nOutSpend = preBindStateD 0 0 tf.tfTxId "" classPending priorRoot outpointSourceSpend 0
      nOutRef = preBindStateD 0 0 tf.tfTxId "" classPending priorRoot outpointSourceReference 2
      mkStep02Red i o hdr evM stM fOpt ck cc =
        Constr 1 [Constr 0 [I i, I o, hdr, evM, stM, fOpt, I ck, I cc]]
      nTx = mkContTx scanHash nName nInSt nOutSpend
      nTxRef = mkContTx scanHash nName nInSt nOutRef
      nRed = mkStep02Red 0 0 nHdr nEvM nStepM none outpointSourceSpend 0

      -- Forced claim (Direction A: ForcedTxValid)
      leafValid = forcedLeaf tf Nothing
      (fPhasV, fMembV) = forcedMembership keyD leafValid
      fCountedV = countedRoot 1 fPhasV 1
      (fHdrV, fEvMV, fStepMV) = claimHeaderAndProofs fCountedV 1 (Constr 1 [keyD]) 1 priorRoot
      fNameV = threadNameFor cat4 fHdrV
      fOutV = preBindStateD 0 1 tf.tfTxId srcKey classPending priorRoot outpointSourceReference 1
      fTxV = mkContTx scanHash fNameV (Constr 1 []) fOutV
      fRedV = mkStep02Red 0 0 fHdrV fEvMV fStepMV (some fMembV) outpointSourceReference 1

      -- Forced claim (Direction B: ForcedTxInvalid with tags 20, 21, 22; chosen_* ignored)
      mkForcedDirB label expect reason cls accKind accCur chosenK chosenC =
        let leaf = forcedLeaf tf (Just reason)
            (fPhas, fMemb) = forcedMembership keyD leaf
            fCounted = countedRoot 1 fPhas 1
            (fHdr, fEvM, fStepM) = claimHeaderAndProofs fCounted 1 (Constr 1 [keyD]) 1 priorRoot
            fName = threadNameFor cat4 fHdr
            fOut = preBindStateD 1 1 tf.tfTxId srcKey cls priorRoot accKind accCur
            tx = mkContTx scanHash fName (Constr 1 []) fOut
            red = mkStep02Red 0 0 fHdr fEvM fStepM (some fMemb) chosenK chosenC
         in spend ps label expect tx red

      -- Wrong header for NFT
      badName = threadNameFor cat4 (headerDataFor emptyRoot 0 emptyRoot 0 9_999 0 0)

      -- Resumable depth-64 self-loop fixtures (OpenForced -> StageEvent -> FinishStep)
      chunkIdxs64 = [I 0, I 1, I 2, I 3]
      carriedChunk phas key val = Constr 0 [B phas, key, val, Constr 1 [Constr 0 [List chunkIdxs64]]]
      chunkClaim phas key val = Constr 0 [Constr 0 [], B phas, B (serialise key), B (blake (serialise val)), List chunkIdxs64]
      mkChunkContTx dest nm inSt outSt claim =
        (mkContTx dest nm inSt outSt)
          { withdrawals = [(chunkCredLocal, 0)]
          , redeemers = [(chunkPurposeLocal, claim)]
          }
      mkHeader64 forcedCounted forcedCnt evCounted stepCounted =
        Constr
          0
          [ B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B forcedCounted
          , B emptyRoot
          , B emptyRoot
          , B stepCounted
          , B evCounted
          , B emptyRoot
          , I 0
          , I forcedCnt
          , I 0
          , I 0
          , I 100
          , I 100
          , I 0
          , I 1_000
          , I 2_000
          , I 1_500
          , I 0
          , I 0
          , I 0
          , I 0
          , B (hash28 0x00)
          , B (hash28 0x01)
          , I 1
          ]
      -- (1) Accepted 2-hop depth-64 self-loop (StageEvent -> FinishStep)
      evKeyAcc64 = Constr 2 [B tf.tfTxId]
      evValAcc64 = Constr 0 [I 33, Constr 2 []]
      stepValAcc64 = Constr 0 [I 1, I 33, evKeyAcc64, Constr 2 [], B priorRoot, B (bytes 32 0xbb), I 0, I 0]
      (evPhasAcc64, _) = depth64BranchMpf evKeyAcc64 evValAcc64
      (stepPhasAcc64, _) = depth64BranchMpf (I 33) stepValAcc64
      hdrAcc64 = mkHeader64 emptyRoot 0 (countedRoot eventToStepRootDomain evPhasAcc64 100) (countedRoot transitionTraceRootDomain stepPhasAcc64 100)
      nameAcc64 = threadNameFor cat4 hdrAcc64
      accStaged = Constr 3 [acceptedSubject tf.tfTxId, I 33, boolD False]
      txAccStage = mkChunkContTx ownScript nameAcc64 nInSt accStaged (chunkClaim evPhasAcc64 evKeyAcc64 evValAcc64)
      txAccFinish = mkChunkContTx scanHash nameAcc64 accStaged nOutSpend (chunkClaim stepPhasAcc64 (I 33) stepValAcc64)
      redOpenForced h fm = Constr 1 [Constr 1 [I 0, I 0, h, fm]]
      redStageEv h evC = Constr 1 [Constr 2 [I 0, I 0, h, evC]]
      redFinishSt h stC ck cc = Constr 1 [Constr 3 [I 0, I 0, h, stC, I ck, I cc]]

      -- (2) Forced Dir A (ForcedTxValid) 3-hop depth-64 self-loop (OpenForced [depth-64 Branch MPF] -> StageEvent -> FinishStep)
      (fPhasV64, fStepsV64) = depth64BranchMpf keyD leafValid
      fMembV64 = Constr 0 [B fPhasV64, keyD, leafValid, List fStepsV64]
      evKeyF64 = Constr 1 [keyD]
      evValF64 = Constr 0 [I 19, Constr 1 []]
      stepValF64 = Constr 0 [I 1, I 19, evKeyF64, Constr 1 [], B priorRoot, B (bytes 32 0xbb), I 0, I 0]
      (evPhasF64, _) = depth64BranchMpf evKeyF64 evValF64
      (stepPhasF64, _) = depth64BranchMpf (I 19) stepValF64
      hdrFV64 = mkHeader64 (countedRoot 1 fPhasV64 64) 64 (countedRoot eventToStepRootDomain evPhasF64 100) (countedRoot transitionTraceRootDomain stepPhasF64 100)
      nameFV64 = threadNameFor cat4 hdrFV64
      subjFV = forcedSubject tf.tfTxId srcKey Nothing
      openedFV = Constr 2 [subjFV, boolD False]
      stagedFV = Constr 3 [subjFV, I 19, boolD False]
      txFVOpen = mkContTx ownScript nameFV64 (Constr 1 []) openedFV
      txFVStage = mkChunkContTx ownScript nameFV64 openedFV stagedFV (chunkClaim evPhasF64 evKeyF64 evValF64)
      txFVFinish = mkChunkContTx scanHash nameFV64 stagedFV fOutV (chunkClaim stepPhasF64 (I 19) stepValF64)

      -- (3) Forced Dir B exact (ResolvedReferenceScriptNodeLimit tag 21) 3-hop self-loop
      reason21 = Constr 21 [I 1, I 2]
      leaf21 = forcedLeaf tf (Just reason21)
      (fPhas21, fSteps21) = depth64BranchMpf keyD leaf21
      fMemb21 = Constr 0 [B fPhas21, keyD, leaf21, List fSteps21]
      hdrF21 = mkHeader64 (countedRoot 1 fPhas21 64) 64 (countedRoot eventToStepRootDomain evPhasF64 100) (countedRoot transitionTraceRootDomain stepPhasF64 100)
      nameF21 = threadNameFor cat4 hdrF21
      subjF21 = forcedSubject tf.tfTxId srcKey (Just reason21)
      openedF21 = Constr 2 [subjF21, boolD False]
      stagedF21 = Constr 3 [subjF21, I 19, boolD False]
      outF21 = preBindStateD 1 1 tf.tfTxId srcKey refusalClassNodeLimit priorRoot 1 2
      txF21Open = mkContTx ownScript nameF21 (Constr 1 []) openedF21
      txF21Stage = mkChunkContTx ownScript nameF21 openedF21 stagedF21 (chunkClaim evPhasF64 evKeyF64 evValF64)
      txF21Finish = mkChunkContTx scanHash nameF21 stagedF21 outF21 (chunkClaim stepPhasF64 (I 19) stepValF64)

      -- (4) Forced Dir B compound Phase-7 (Phase 12 OutputBelowMinAda tag 45, Phase 8 NetworkIdMismatch tag 5, Phase 2 NetworkIdMismatch rejected, Phase 7 tag 23 rejected)
      reason45 = Constr 45 [I 0]
      leaf45 = forcedLeaf tf (Just reason45)
      (fPhas45, fMemb45) = forcedMembership keyD leaf45
      (fHdr45, fEvM45, fStepM45) = claimHeaderAndProofs (countedRoot 1 fPhas45 1) 1 evKeyF64 1 priorRoot
      fName45 = threadNameFor cat4 fHdr45
      subjF45 = forcedSubject tf.tfTxId srcKey (Just reason45)
      outF45 = compoundStateWith (preBindStateD 1 1 tf.tfTxId srcKey classPending priorRoot outpointSourceSpend 0) subjF45 False
      txF45Inline = mkContTx scanHash fName45 (Constr 1 []) outF45
      stagedF45 = Constr 3 [subjF45, I 19, boolD False]
      txF45Finish = mkChunkContTx scanHash nameFV64 stagedF45 outF45 (chunkClaim stepPhasF64 (I 19) stepValF64)

      -- NetworkIdMismatch (tag 5): body.networkId == 0 == expected_network_id (0) -> Phase 8 > 7 (Accept); body.networkId == 1 /= 0 -> Phase 2 <= 7 (Reject)
      reasonNet = Constr 5 []
      leafNetPhase8 = forcedLeaf tf (Just reasonNet)
      (fPhasNet8, fMembNet8) = forcedMembership keyD leafNetPhase8
      (fHdrNet8, fEvMNet8, fStepMNet8) = claimHeaderAndProofs (countedRoot 1 fPhasNet8 1) 1 evKeyF64 1 priorRoot
      subjNet8 = forcedSubject tf.tfTxId srcKey (Just reasonNet)
      outNet8 = compoundStateWith (preBindStateD 1 1 tf.tfTxId srcKey classPending priorRoot outpointSourceSpend 0) subjNet8 False
      txNet8 = mkContTx scanHash (threadNameFor cat4 fHdrNet8) (Constr 1 []) outNet8

      tfNet1 = mkTxFixture baseBody {bNetworkId = 1}
      leafNetPhase2 = forcedLeaf tfNet1 (Just reasonNet)
      (fPhasNet2, fMembNet2) = forcedMembership keyD leafNetPhase2
      (fHdrNet2, fEvMNet2, fStepMNet2) = claimHeaderAndProofs (countedRoot 1 fPhasNet2 1) 1 evKeyF64 1 priorRoot
      subjNet2 = forcedSubject tfNet1.tfTxId srcKey (Just reasonNet)
      outNet2 = compoundStateWith (preBindStateD 1 1 tfNet1.tfTxId srcKey classPending priorRoot outpointSourceSpend 0) subjNet2 True
      txNet2 = mkContTx scanHash (threadNameFor cat4 fHdrNet2) (Constr 1 []) outNet2

      -- Phase 7 tag 23 rejected even with 17-field compound output
      reason23 = Constr 23 [I 0]
      leaf23 = forcedLeaf tf (Just reason23)
      (fPhas23, fMemb23) = forcedMembership keyD leaf23
      (fHdr23, fEvM23, fStepM23) = claimHeaderAndProofs (countedRoot 1 fPhas23 1) 1 evKeyF64 1 priorRoot
      subj23 = forcedSubject tf.tfTxId srcKey (Just reason23)
      out23Comp = compoundStateWith (preBindStateD 1 1 tf.tfTxId srcKey classPending priorRoot outpointSourceSpend 0) subj23 False
      tx23Comp = mkContTx scanHash (threadNameFor cat4 fHdr23) (Constr 1 []) out23Comp

      spCases =
        [ spend ps "BoundAccepted: spend source kind=0, cursor=0" Accept nTx nRed
        , spend ps "BoundAccepted: reference source kind=1, cursor=2" Accept nTxRef (mkStep02Red 0 0 nHdr nEvM nStepM none outpointSourceReference 2)
        , spend ps "BoundAccepted: rejects invalid source_kind=2" Reject (mkContTx scanHash nName nInSt (preBindStateD 0 0 tf.tfTxId "" classPending priorRoot 2 0)) (mkStep02Red 0 0 nHdr nEvM nStepM none 2 0)
        , spend ps "BoundAccepted: rejects negative cursor=-1" Reject (mkContTx scanHash nName nInSt (preBindStateD 0 0 tf.tfTxId "" classPending priorRoot 0 (-1))) (mkStep02Red 0 0 nHdr nEvM nStepM none 0 (-1))
        , spend ps "BoundAccepted: rejects unexpected forced_membership" Reject nTx (mkStep02Red 0 0 nHdr nEvM nStepM (some fMembV) 0 0)
        , spend ps "BoundAccepted: rejects header mismatch with thread NFT" Reject (mkContTx scanHash badName nInSt nOutSpend) nRed
        , spend ps "PendingForced (Dir A): ForcedTxValid opens" Accept fTxV fRedV
        , spend ps "PendingForced (Dir A): rejects missing forced_membership" Reject fTxV (mkStep02Red 0 0 fHdrV fEvMV fStepMV none 1 1)
        , mkForcedDirB "PendingForced (Dir B): ResolvedReferenceScriptMalformed (20)" Accept (Constr 20 [I 0, I 0]) refusalClassMalformed 0 0 99 (-5)
        , mkForcedDirB "PendingForced (Dir B): ResolvedReferenceScriptNodeLimit (21), out-of-domain unguarded" Accept (Constr 21 [I 7, I (-3)]) refusalClassNodeLimit 7 (-3) 0 0
        , mkForcedDirB "PendingForced (Dir B): ResolvedReferenceScriptDepthLimit (22)" Accept (Constr 22 [I 1, I 2]) refusalClassDepthLimit 1 2 0 0
        , mkForcedDirB "PendingForced (Dir B): rejects outside rejection reason (tag 23)" Reject (Constr 23 [I 0]) refusalClassMalformed 0 0 0 0
        , spend ps "Self-loop Accepted (depth-64): StageEvent -> StagedEvent" Accept txAccStage (redStageEv hdrAcc64 (carriedChunk evPhasAcc64 evKeyAcc64 evValAcc64))
        , spend ps "Self-loop Accepted (depth-64): FinishStep -> step_03_open_subject" Accept txAccFinish (redFinishSt hdrAcc64 (carriedChunk stepPhasAcc64 (I 33) stepValAcc64) outpointSourceSpend 0)
        , spend ps "Self-loop Forced Dir A (depth-64): OpenForced -> OpenedForced" Accept txFVOpen (redOpenForced hdrFV64 fMembV64)
        , spend ps "Self-loop Forced Dir A (depth-64): StageEvent -> StagedEvent" Accept txFVStage (redStageEv hdrFV64 (carriedChunk evPhasF64 evKeyF64 evValF64))
        , spend ps "Self-loop Forced Dir A (depth-64): FinishStep -> step_03_open_subject" Accept txFVFinish (redFinishSt hdrFV64 (carriedChunk stepPhasF64 (I 19) stepValF64) outpointSourceReference 1)
        , spend ps "Self-loop Forced Dir B exact (tag 21, depth-64): OpenForced" Accept txF21Open (redOpenForced hdrF21 fMemb21)
        , spend ps "Self-loop Forced Dir B exact (tag 21, depth-64): StageEvent" Accept txF21Stage (redStageEv hdrF21 (carriedChunk evPhasF64 evKeyF64 evValF64))
        , spend ps "Self-loop Forced Dir B exact (tag 21, depth-64): FinishStep" Accept txF21Finish (redFinishSt hdrF21 (carriedChunk stepPhasF64 (I 19) stepValF64) 0 0)
        , spend ps "Compound Phase-7 (inline): Phase 12 OutputBelowMinAda -> 17-field state" Accept txF45Inline (mkStep02Red 0 0 fHdr45 fEvM45 fStepM45 (some fMemb45) outpointSourceSpend 0)
        , spend ps "Compound Phase-7 (self-loop FinishStep): Phase 12 OutputBelowMinAda -> 17-field state" Accept txF45Finish (redFinishSt hdrFV64 (carriedChunk stepPhasF64 (I 19) stepValF64) outpointSourceSpend 0)
        , spend ps "Compound Phase-7: Phase 8 NetworkIdMismatch (bodyNet == expected) accepted" Accept txNet8 (mkStep02Red 0 0 fHdrNet8 fEvMNet8 fStepMNet8 (some fMembNet8) outpointSourceSpend 0)
        , spend ps "Compound Phase-7: Phase 2 NetworkIdMismatch (bodyNet /= expected) rejected" Reject txNet2 (mkStep02Red 0 0 fHdrNet2 fEvMNet2 fStepMNet2 (some fMembNet2) outpointSourceSpend 0)
        , spend ps "Compound Phase-7: Phase 7 SpendInputSignerMissing (tag 23) rejected even with 17-field output" Reject tx23Comp (mkStep02Red 0 0 fHdr23 fEvM23 fStepM23 (some fMemb23) outpointSourceSpend 0)
        , spend ps "Self-loop: StageEvent from PendingForced rejected" Reject (mkChunkContTx ownScript nameFV64 (Constr 1 []) stagedFV (chunkClaim evPhasF64 evKeyF64 evValF64)) (redStageEv hdrFV64 (carriedChunk evPhasF64 evKeyF64 evValF64))
        , spend ps "Self-loop: FinishStep from OpenedForced rejected" Reject (mkChunkContTx scanHash nameFV64 openedFV fOutV (chunkClaim stepPhasF64 (I 19) stepValF64)) (redFinishSt hdrFV64 (carriedChunk stepPhasF64 (I 19) stepValF64) outpointSourceReference 1)
        , spend ps "Self-loop: OpenForced from BoundAccepted rejected" Reject (mkContTx ownScript nameFV64 nInSt openedFV) (redOpenForced hdrFV64 fMembV64)
        , spend ps "Self-loop: StageEvent wrong header rejected" Reject txAccStage (redStageEv nHdr (carriedChunk evPhasAcc64 evKeyAcc64 evValAcc64))
        , spend ps "Self-loop: FinishStep wrong header rejected" Reject txAccFinish (redFinishSt nHdr (carriedChunk stepPhasAcc64 (I 33) stepValAcc64) outpointSourceSpend 0)
        , spend ps "D1: trailing field on step_02 Args" d1Trailing nTx (Constr 1 [Constr 0 [I 0, I 0, nHdr, nEvM, nStepM, none, I 0, I 0, I 99]])
        ]
          <> cancelCases psFor nName (some nInSt)
          <> continueCases
            "BoundAccepted"
            ps
            threadCs
            nName
            nTx
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in mkStep02Red i o nHdr nEvM nStepM none outpointSourceSpend 0)
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 03 / Open Subject ------------------------------------------------------

step03OpenSubjectTests :: Ledger -> TestTree
step03OpenSubjectTests ledger =
  let title :: Text
      title = "fraud_proofs/native_script_decoding/step_03_open_subject.main"
      bindDescHash = scanHash
      certPolicy = hash28 0x7c
      psFor th = [B bindDescHash, B terminalHash, B (symbolBytes th), B certPolicy]
      ps = psFor threadCs

      in0 = inputItem (bytes 32 0x11) 0
      ref0 = inputItem (bytes 32 0x22) 3
      tf = mkTxFixture baseBody {bInputs = [in0], bRefInputs = [ref0]}
      priorRoot = bytes 32 0x55
      hdr = headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0
      name = threadNameFor cat4 hdr

      spendOpenN = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
      refOpenN = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 1))
      spendOpenF = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))

      stSpend0 = preBindStateD 0 0 tf.tfTxId "" classPending priorRoot outpointSourceSpend 0
      outSpend0 = openedStateD 0 0 tf.tfTxId "" classPending priorRoot outpointSourceSpend 0 in0 0
      txSpend0 = mkContTx bindDescHash name stSpend0 outSpend0
      redSpend0 = Constr 1 [Constr 0 [I 0, I 0, some spendOpenN]]

      stRef0 = preBindStateD 0 0 tf.tfTxId "" classPending priorRoot outpointSourceReference 0
      outRef0 = openedStateD 0 0 tf.tfTxId "" classPending priorRoot outpointSourceReference 0 ref0 3
      txRef0 = mkContTx bindDescHash name stRef0 outRef0

      -- Dir B out-of-domain by cursor >= count (requires opening)
      stDirBOob = preBindStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassMalformed priorRoot outpointSourceSpend 1
      outDirBOob = scanStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassMalformed priorRoot outpointSourceSpend 1 "" languageUnbound (-1) (-1) "" "" refusalClassMalformed
      txDirBOob = mkContTx terminalHash name stDirBOob outDirBOob

      -- Dir B out-of-domain by invalid source_kind or negative cursor (requires None opening)
      stDirBBadKind = preBindStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassNodeLimit priorRoot 7 0
      outDirBBadKind = scanStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassNodeLimit priorRoot 7 0 "" languageUnbound (-1) (-1) "" "" refusalClassMalformed
      txDirBBadKind = mkContTx terminalHash name stDirBBadKind outDirBBadKind

      stDirBNegCur = preBindStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassDepthLimit priorRoot 0 (-1)
      outDirBNegCur = scanStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassDepthLimit priorRoot 0 (-1) "" languageUnbound (-1) (-1) "" "" refusalClassMalformed
      txDirBNegCur = mkContTx terminalHash name stDirBNegCur outDirBNegCur

      -- Dir A out-of-domain must be rejected
      stDirAOob = preBindStateD 0 0 tf.tfTxId "" classPending priorRoot outpointSourceSpend 1
      outDirAOob = scanStateD 0 0 tf.tfTxId "" classPending priorRoot outpointSourceSpend 1 "" languageUnbound (-1) (-1) "" "" refusalClassMalformed
      txDirAOob = mkContTx terminalHash name stDirAOob outDirAOob

      -- Compound Phase-7 (17-field state): preserves trailing [subj, mismatch], cannot close out-of-domain
      subjComp45 = forcedSubject tf.tfTxId (bytes 32 0x44) (Just (Constr 45 [I 0]))
      stCompIn = compoundStateWith (preBindStateD 1 1 tf.tfTxId (bytes 32 0x44) classPending priorRoot outpointSourceSpend 0) subjComp45 False
      outCompBind = compoundStateWith (openedStateD 1 1 tf.tfTxId (bytes 32 0x44) classPending priorRoot outpointSourceSpend 0 in0 0) subjComp45 False
      txCompBind = mkContTx bindDescHash name stCompIn outCompBind
      stCompOob = compoundStateWith (preBindStateD 1 1 tf.tfTxId (bytes 32 0x44) classPending priorRoot outpointSourceSpend 1) subjComp45 False
      outCompOob = compoundStateWith (scanStateD 1 1 tf.tfTxId (bytes 32 0x44) classPending priorRoot outpointSourceSpend 1 "" languageUnbound (-1) (-1) "" "" refusalClassMalformed) subjComp45 False
      txCompOob = mkContTx terminalHash name stCompOob outCompOob

      spCases =
        [ spend ps "in-domain spend input commits outpoint key hash and output_index" Accept txSpend0 redSpend0
        , spend ps "in-domain reference input commits outpoint key hash and output_index=3" Accept txRef0 (Constr 1 [Constr 0 [I 0, I 0, some refOpenN]])
        , spend ps "Dir B: cursor >= count closes to step_04 with class 0" Accept txDirBOob (Constr 1 [Constr 0 [I 0, I 0, some spendOpenF]])
        , spend ps "Dir B: invalid source_kind=7 closes without opening" Accept txDirBBadKind (Constr 1 [Constr 0 [I 0, I 0, none]])
        , spend ps "Dir B: negative cursor=-1 closes without opening" Accept txDirBNegCur (Constr 1 [Constr 0 [I 0, I 0, none]])
        , spend ps "Dir B: rejects Some opening when source_kind is invalid" Reject txDirBBadKind (Constr 1 [Constr 0 [I 0, I 0, some spendOpenF]])
        , spend ps "Dir A: out-of-domain cursor cannot close to step_04" Reject txDirAOob (Constr 1 [Constr 0 [I 0, I 0, some spendOpenN]])
        , spend ps "Compound Phase-7: in-domain spend input preserves 17-field state" Accept txCompBind (Constr 1 [Constr 0 [I 0, I 0, some spendOpenF]])
        , spend ps "Compound Phase-7: out-of-domain cursor cannot close to step_04" Reject txCompOob (Constr 1 [Constr 0 [I 0, I 0, some spendOpenF]])
        , spend ps "rejects already-opened state (non-empty outpoint_key_hash)" Reject (mkContTx bindDescHash name outSpend0 outSpend0) redSpend0
        , spend ps "D1: trailing field on OpenSubjectArgs" d1Trailing txSpend0 (Constr 1 [Constr 0 [I 0, I 0, some spendOpenN, I 99]])
        ]
          <> cancelCases psFor name (some stSpend0)
          <> continueCases
            "OpenSubject"
            ps
            threadCs
            name
            txSpend0
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress bindDescHash) tx) in Constr 1 [Constr 0 [I i, I o, some spendOpenN]])
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 03 / Bind Descriptor ---------------------------------------------------

step03BindDescriptorTests :: Ledger -> TestTree
step03BindDescriptorTests ledger =
  let title :: Text
      title = "fraud_proofs/native_script_decoding/step_03_bind_descriptor.main"
      advHash = scanHash
      psFor th = [B advHash, B terminalHash, B (symbolBytes th)]
      ps = psFor threadCs

      outIdx = 2
      opKey = inputItem (bytes 32 0x11) outIdx
      tf = mkTxFixture baseBody {bInputs = [opKey]}
      hdr = headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0
      name = threadNameFor cat4 hdr

      -- Case 1: Native tag-0 valid script -> initializes machine and advances to AdvanceOrClose
      (descSig, commSig) = descriptorCborM outIdx 0 sigNativeItem
      priorSig = singleLeafRoot opKey descSig
      inSig = openedStateD 0 0 tf.tfTxId "" classPending priorSig outpointSourceSpend 0 opKey outIdx
      initCtrlSig = initialStructCtrlM 4 (toInteger (BS.length sigNativePayload))
      outSig = boundStateD 0 0 tf.tfTxId "" classPending priorSig outpointSourceSpend 0 opKey 0 outIdx (toInteger (BS.length sigNativeItem)) commSig (hashCtrlM (encodeStructCtrlM initCtrlSig)) classPending
      fpSig = boundedItemChunkProofM 2 outIdx sigNativeItem 0
      txSig = mkContTx advHash name inSig outSig
      redSig = Constr 1 [Constr 0 [I 0, I 0, B opKey, B descSig, List [], some fpSig]]

      -- Case 2: Native tag-0 malformed wrapper header -> Dir A closes to step_04
      (descMalf, commMalf) = descriptorCborM outIdx 0 malformedHeaderItem
      priorMalf = singleLeafRoot opKey descMalf
      inMalfA = openedStateD 0 0 tf.tfTxId "" classPending priorMalf outpointSourceSpend 0 opKey outIdx
      outMalfA = boundStateD 0 0 tf.tfTxId "" classPending priorMalf outpointSourceSpend 0 opKey 0 outIdx (toInteger (BS.length malformedHeaderItem)) commMalf "" refusalClassMalformed
      fpMalf = boundedItemChunkProofM 2 outIdx malformedHeaderItem 0
      txMalfA = mkContTx terminalHash name inMalfA outMalfA

      -- Case 3: Native tag-0 empty payload -> Dir A closes to step_04
      (descEmpty, commEmpty) = descriptorCborM outIdx 0 emptyNativeItem
      priorEmpty = singleLeafRoot opKey descEmpty
      inEmptyA = openedStateD 0 0 tf.tfTxId "" classPending priorEmpty outpointSourceSpend 0 opKey outIdx
      outEmptyA = boundStateD 0 0 tf.tfTxId "" classPending priorEmpty outpointSourceSpend 0 opKey 0 outIdx (toInteger (BS.length emptyNativeItem)) commEmpty "" refusalClassMalformed
      fpEmpty = boundedItemChunkProofM 2 outIdx emptyNativeItem 0
      txEmptyA = mkContTx terminalHash name inEmptyA outEmptyA

      -- Case 4: Malformed wrapper on Dir B rejected when reasonCls == 0, accepted when wrong refusal class (1 or 2)
      inMalfB = openedStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassMalformed priorMalf outpointSourceSpend 0 opKey outIdx
      outMalfB = boundStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassMalformed priorMalf outpointSourceSpend 0 opKey 0 outIdx (toInteger (BS.length malformedHeaderItem)) commMalf "" refusalClassMalformed
      txMalfB = mkContTx terminalHash name inMalfB outMalfB

      inMalfBWrong1 = openedStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassNodeLimit priorMalf outpointSourceSpend 0 opKey outIdx
      outMalfBWrong1 = boundStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassNodeLimit priorMalf outpointSourceSpend 0 opKey 0 outIdx (toInteger (BS.length malformedHeaderItem)) commMalf "" refusalClassMalformed
      txMalfBWrong1 = mkContTx terminalHash name inMalfBWrong1 outMalfBWrong1

      inMalfBWrong2 = openedStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassDepthLimit priorMalf outpointSourceSpend 0 opKey outIdx
      outMalfBWrong2 = boundStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassDepthLimit priorMalf outpointSourceSpend 0 opKey 0 outIdx (toInteger (BS.length malformedHeaderItem)) commMalf "" refusalClassMalformed
      txMalfBWrong2 = mkContTx terminalHash name inMalfBWrong2 outMalfBWrong2

      subjComp45B = forcedSubject tf.tfTxId (bytes 32 0x44) (Just (Constr 45 [I 0]))
      inMalfComp = compoundStateWith (openedStateD 1 1 tf.tfTxId (bytes 32 0x44) classPending priorMalf outpointSourceSpend 0 opKey outIdx) subjComp45B False
      outMalfComp = compoundStateWith (boundStateD 1 1 tf.tfTxId (bytes 32 0x44) classPending priorMalf outpointSourceSpend 0 opKey 0 outIdx (toInteger (BS.length malformedHeaderItem)) commMalf "" refusalClassMalformed) subjComp45B False
      txMalfComp = mkContTx terminalHash name inMalfComp outMalfComp

      -- Case 5: Descriptor claims tag 0, but chunk wrapper claims Plutus V3 (non-native contradiction -> fail)
      (descContra, _) = descriptorCborM outIdx 0 plutusV3Item
      priorContra = singleLeafRoot opKey descContra
      inContra = openedStateD 0 0 tf.tfTxId "" classPending priorContra outpointSourceSpend 0 opKey outIdx
      fpContra = boundedItemChunkProofM 2 outIdx plutusV3Item 0
      txContra = mkContTx terminalHash name inContra outMalfA

      -- Case 6: Non-native descriptor (language = -1 absent or 3 Plutus V3) -> Dir B closes to step_04
      (descNoRef, _) = descriptorCborM outIdx (-1) ""
      priorNoRef = singleLeafRoot opKey descNoRef
      inNoRefB = openedStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassMalformed priorNoRef outpointSourceSpend 0 opKey outIdx
      outNoRefB = boundStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassMalformed priorNoRef outpointSourceSpend 0 opKey (-1) outIdx 0 "" "" refusalClassMalformed
      txNoRefB = mkContTx terminalHash name inNoRefB outNoRefB

      (descPlutus, commPlutus) = descriptorCborM outIdx 3 plutusV3Item
      priorPlutus = singleLeafRoot opKey descPlutus
      inPlutusB = openedStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassNodeLimit priorPlutus outpointSourceSpend 0 opKey outIdx
      outPlutusB = boundStateD 1 1 tf.tfTxId (bytes 32 0x44) refusalClassNodeLimit priorPlutus outpointSourceSpend 0 opKey 3 outIdx (toInteger (BS.length plutusV3Item)) commPlutus "" refusalClassMalformed
      txPlutusB = mkContTx terminalHash name inPlutusB outPlutusB

      -- Dir A with non-native descriptor must be rejected
      inNoRefA = openedStateD 0 0 tf.tfTxId "" classPending priorNoRef outpointSourceSpend 0 opKey outIdx
      outNoRefA = boundStateD 0 0 tf.tfTxId "" classPending priorNoRef outpointSourceSpend 0 opKey (-1) outIdx 0 "" "" refusalClassMalformed
      txNoRefA = mkContTx terminalHash name inNoRefA outNoRefA
      inNoRefComp = compoundStateWith (openedStateD 1 1 tf.tfTxId (bytes 32 0x44) classPending priorNoRef outpointSourceSpend 0 opKey outIdx) subjComp45B False
      outNoRefComp = compoundStateWith (boundStateD 1 1 tf.tfTxId (bytes 32 0x44) classPending priorNoRef outpointSourceSpend 0 opKey (-1) outIdx 0 "" "" refusalClassMalformed) subjComp45B False
      txNoRefComp = mkContTx terminalHash name inNoRefComp outNoRefComp

      spCases =
        [ spend ps "tag-0 native script initializes machine -> AdvanceOrClose" Accept txSig redSig
        , spend ps "tag-0 malformed wrapper closes Dir A -> step_04" Accept txMalfA (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descMalf, List [], some fpMalf]])
        , spend ps "tag-0 empty native payload closes Dir A -> step_04" Accept txEmptyA (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descEmpty, List [], some fpEmpty]])
        , spend ps "tag-0 malformed wrapper rejected on Dir B (reasonCls == 0)" Reject txMalfB (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descMalf, List [], some fpMalf]])
        , spend ps "tag-0 malformed wrapper closes Dir B wrong refusal class (reasonCls == 1) -> step_04" Accept txMalfBWrong1 (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descMalf, List [], some fpMalf]])
        , spend ps "tag-0 malformed wrapper closes Dir B wrong refusal class (reasonCls == 2) -> step_04" Accept txMalfBWrong2 (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descMalf, List [], some fpMalf]])
        , spend ps "tag-0 malformed wrapper closes Compound Phase-7 (17-field) -> step_04" Accept txMalfComp (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descMalf, List [], some fpMalf]])
        , spend ps "tag-0 descriptor with Plutus wrapper fails" Reject txContra (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descContra, List [], some fpContra]])
        , spend ps "absent ref script (-1) closes Dir B -> step_04" Accept txNoRefB (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descNoRef, List [], none]])
        , spend ps "absent ref script (-1) rejected on Compound Phase-7" Reject txNoRefComp (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descNoRef, List [], none]])
        , spend ps "Plutus V3 ref script (3) closes Dir B -> step_04" Accept txPlutusB (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descPlutus, List [], none]])
        , spend ps "absent ref script (-1) rejected on Dir A" Reject txNoRefA (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descNoRef, List [], none]])
        , spend ps "non-native rejects Some first_chunk_proof" Reject txNoRefB (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descNoRef, List [], some fpSig]])
        , spend ps "wrong outpoint_key_cbor rejected" Reject txSig (Constr 1 [Constr 0 [I 0, I 0, B (inputItem (bytes 32 0x99) outIdx), B descSig, List [], some fpSig]])
        , spend ps "D1: trailing field on BindDescriptorArgs" d1Trailing txSig (Constr 1 [Constr 0 [I 0, I 0, B opKey, B descSig, List [], some fpSig, I 99]])
        ]
          <> cancelCases psFor name (some inSig)
          <> continueCases
            "BindDescriptor"
            ps
            threadCs
            name
            txSig
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress advHash) tx) in Constr 1 [Constr 0 [I i, I o, B opKey, B descSig, List [], some fpSig]])
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 03 / Advance Or Close --------------------------------------------------

step03AdvanceOrCloseTests :: Ledger -> TestTree
step03AdvanceOrCloseTests ledger =
  let title :: Text
      title = "fraud_proofs/native_script_decoding/step_03_advance_or_close.main"
      psFor th = [B terminalHash, B (symbolBytes th)]
      ps = psFor threadCs

      outIdx = 2
      opKey = inputItem (bytes 32 0x11) outIdx
      tf = mkTxFixture baseBody {bInputs = [opKey]}
      hdr = headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0
      name = threadNameFor cat4 hdr
      priorRoot = bytes 32 0x55

      -- 1. All-nested script (dir B): partial advance -> frame step (with D1 extra field!) -> close at exact terminal
      itemAll = allNestedNativeItem
      totAll = toInteger (BS.length itemAll)
      commAll = boundedItemCommM 2 outIdx itemAll
      fpAll = boundedItemChunkProofM 2 outIdx itemAll 0
      ctrlAll0 = initialStructCtrlM 4 (toInteger (BS.length allNestedPayload))
      cborAll0 = encodeStructCtrlM ctrlAll0
      -- After 2 token steps (All + Sig1): stage=stageFrame, cursor=39, depth=1, nodes=2
      frameRem2 = FrameM "" 1 2 2 0 0
      frameRem1 = FrameM "" 1 2 1 0 0
      ctrlAllMid = StructCtrlM stageFrame 4 39 (4 + toInteger (BS.length allNestedPayload)) (hashFrameM frameRem2) 1 2
      cborAllMid = encodeStructCtrlM ctrlAllMid
      ctrlAllMid2 = StructCtrlM stageToken 4 39 (4 + toInteger (BS.length allNestedPayload)) (hashFrameM frameRem1) 1 2
      cborAllMid2 = encodeStructCtrlM ctrlAllMid2
      ctrlAllEnd = StructCtrlM stageTerminal 4 (4 + toInteger (BS.length allNestedPayload)) (4 + toInteger (BS.length allNestedPayload)) "" 0 3
      cborAllEnd = encodeStructCtrlM ctrlAllEnd

      mkAdvState dir rcls tot comm mach refCls =
        boundStateD dir (if dir == 1 then 1 else 0) tf.tfTxId (if dir == 1 then bytes 32 0x44 else "") rcls priorRoot outpointSourceSpend 0 opKey 0 outIdx tot comm mach refCls

      stAll0B = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAll0) classPending
      stAllMidB = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAllMid) classPending
      stAllMid2B = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAllMid2) classPending
      stAllEndB = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAllEnd) classPending
      stAllClosedB = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAll0) refusalClassMalformed
      stAllEndClosedB = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAllEnd) refusalClassMalformed

      txPartial = mkContTx ownScript name stAll0B stAllMidB
      redPartial = Constr 1 [Constr 0 [I 0, I 0, B cborAll0, some fpAll, none, List [], I 2]]

      txFrameStep = mkContTx ownScript name stAllMidB stAllMid2B
      redFrame = Constr 1 [Constr 0 [I 0, I 0, B cborAllMid, none, none, List [frameDataM frameRem2], I 1]]
      redFrameD1 = Constr 1 [Constr 0 [I 0, I 0, B cborAllMid, none, none, List [frameDataExtraM frameRem2], I 1]]

      -- One-shot Dir B advance straight to exact terminal -> closes to step_04
      txOneShotCloseB = mkContTx terminalHash name stAll0B stAllClosedB
      redOneShotCloseB = Constr 1 [Constr 0 [I 0, I 0, B cborAll0, some fpAll, none, List [frameDataM frameRem2, frameDataM frameRem1], I 10]]

      -- Canonical close from an already-committed exact terminal (Dir B)
      txPreTerminalCloseB = mkContTx terminalHash name stAllEndB stAllEndClosedB
      redPreTerminalCloseB = Constr 1 [Constr 0 [I 0, I 0, B cborAllEnd, none, none, List [], I 0]]

      -- 2. Bad native payload (Dir A refusal -> closes to step_04; Dir B refusal -> rejected)
      itemBad = badNativePayloadItem
      totBad = toInteger (BS.length itemBad)
      commBad = boundedItemCommM 2 outIdx itemBad
      fpBad = boundedItemChunkProofM 2 outIdx itemBad 0
      ctrlBad0 = initialStructCtrlM 3 2
      cborBad0 = encodeStructCtrlM ctrlBad0

      stBadA = mkAdvState 0 classPending totBad commBad (hashCtrlM cborBad0) classPending
      stBadClosedA = mkAdvState 0 classPending totBad commBad (hashCtrlM cborBad0) refusalClassMalformed
      txBadCloseA = mkContTx terminalHash name stBadA stBadClosedA
      redBadCloseA = Constr 1 [Constr 0 [I 0, I 0, B cborBad0, some fpBad, none, List [], I 4]]

      stBadB = mkAdvState 1 refusalClassMalformed totBad commBad (hashCtrlM cborBad0) classPending
      stBadClosedB = mkAdvState 1 refusalClassMalformed totBad commBad (hashCtrlM cborBad0) refusalClassMalformed
      txBadCloseB = mkContTx terminalHash name stBadB stBadClosedB

      -- Dir B wrong refusal class: Malformed refusal (0) when operator claimed NodeLimit (1) -> closes to step_04
      stBadBWrong1 = mkAdvState 1 refusalClassNodeLimit totBad commBad (hashCtrlM cborBad0) classPending
      stBadClosedBWrong1 = mkAdvState 1 refusalClassNodeLimit totBad commBad (hashCtrlM cborBad0) refusalClassMalformed
      txBadCloseBWrong1 = mkContTx terminalHash name stBadBWrong1 stBadClosedBWrong1

      -- Dir B wrong refusal class: NodeLimit (1) and DepthLimit (2) refusals vs claimed Malformed (0)
      endAll = 4 + toInteger (BS.length allNestedPayload)
      cborAtNodeMax = encodeStructCtrlM (StructCtrlM stageToken 4 4 endAll (bytes 32 0xaa) 1 16_384)
      cborAtDepthMax = encodeStructCtrlM (StructCtrlM stageToken 4 4 endAll (bytes 32 0xaa) 16_384 16_383)
      stNodeLimBWrong0 = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAtNodeMax) classPending
      stNodeLimBClosed0 = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAtNodeMax) refusalClassNodeLimit
      txNodeLimBWrong0 = mkContTx terminalHash name stNodeLimBWrong0 stNodeLimBClosed0
      redNodeLim = Constr 1 [Constr 0 [I 0, I 0, B cborAtNodeMax, some fpAll, none, List [], I 1]]
      stNodeLimBSame1 = mkAdvState 1 refusalClassNodeLimit totAll commAll (hashCtrlM cborAtNodeMax) classPending
      stNodeLimBClosed1 = mkAdvState 1 refusalClassNodeLimit totAll commAll (hashCtrlM cborAtNodeMax) refusalClassNodeLimit
      txNodeLimBSame1 = mkContTx terminalHash name stNodeLimBSame1 stNodeLimBClosed1
      stDepthLimBWrong0 = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAtDepthMax) classPending
      stDepthLimBClosed0 = mkAdvState 1 refusalClassMalformed totAll commAll (hashCtrlM cborAtDepthMax) refusalClassDepthLimit
      txDepthLimBWrong0 = mkContTx terminalHash name stDepthLimBWrong0 stDepthLimBClosed0
      redDepthLim = Constr 1 [Constr 0 [I 0, I 0, B cborAtDepthMax, some fpAll, none, List [], I 1]]

      -- Compound Phase-7 (17-field state): PScanRefused closes preserving 17 fields; valid exact terminal rejected
      subjComp45A = forcedSubject tf.tfTxId (bytes 32 0x44) (Just (Constr 45 [I 0]))
      stBadComp = compoundStateWith (mkAdvState 1 classPending totBad commBad (hashCtrlM cborBad0) classPending) subjComp45A False
      stBadCompClosed = compoundStateWith (mkAdvState 1 classPending totBad commBad (hashCtrlM cborBad0) refusalClassMalformed) subjComp45A False
      txBadComp = mkContTx terminalHash name stBadComp stBadCompClosed
      stValidCompEnd = compoundStateWith (mkAdvState 1 classPending totAll commAll (hashCtrlM cborAllEnd) classPending) subjComp45A False
      stValidCompClosed = compoundStateWith (mkAdvState 1 classPending totAll commAll (hashCtrlM cborAllEnd) refusalClassMalformed) subjComp45A False
      txValidCompClose = mkContTx terminalHash name stValidCompEnd stValidCompClosed

      -- 3. Finalize stage on single-sig script (Dir B -> closes to step_04)
      itemSig = sigNativeItem
      totSig = toInteger (BS.length itemSig)
      commSig = boundedItemCommM 2 outIdx itemSig
      ctrlSigFin = StructCtrlM stageFinalize 4 totSig totSig "" 0 1
      cborSigFin = encodeStructCtrlM ctrlSigFin
      stSigFinB = mkAdvState 1 refusalClassMalformed totSig commSig (hashCtrlM cborSigFin) classPending
      stSigClosedB = mkAdvState 1 refusalClassMalformed totSig commSig (hashCtrlM cborSigFin) refusalClassMalformed
      txSigFinB = mkContTx terminalHash name stSigFinB stSigClosedB

      -- 4. Multi-chunk window (2 chunks: payload > 4095 bytes)
      bigPayload = "\x82\x00\x58\x1c" <> hash28 0x51 <> BS.replicate 4100 0x00
      bigItem = "\x82\x00" <> cborBytesM bigPayload
      totBig = toInteger (BS.length bigItem)
      commBig = boundedItemCommM 2 outIdx bigItem
      fpBig0 = boundedItemChunkProofM 2 outIdx bigItem 0
      fpBig1 = boundedItemChunkProofM 2 outIdx bigItem 1
      ctrlBig0 = initialStructCtrlM 5 (toInteger (BS.length bigPayload))
      cborBig0 = encodeStructCtrlM ctrlBig0
      stBigA = mkAdvState 0 classPending totBig commBig (hashCtrlM cborBig0) classPending
      stBigClosedA = mkAdvState 0 classPending totBig commBig (hashCtrlM cborBig0) refusalClassMalformed
      txBigCloseA = mkContTx terminalHash name stBigA stBigClosedA

      spCases =
        [ spend ps "Dir B: partial token advance self-loops" Accept txPartial redPartial
        , spend ps "Dir B: frame step without chunk window self-loops" Accept txFrameStep redFrame
        , spend ps "D1: extra field on NativeScriptFrameV1" d1FrameExtra txFrameStep redFrameD1
        , spend ps "Dir B: multi-step advance reaching exact terminal closes to step_04" Accept txOneShotCloseB redOneShotCloseB
        , spend ps "Dir B: canonical close from pre-committed exact terminal" Accept txPreTerminalCloseB redPreTerminalCloseB
        , spend ps "Dir B: pre-committed terminal rejects non-zero step_budget" Reject txPreTerminalCloseB (Constr 1 [Constr 0 [I 0, I 0, B cborAllEnd, none, none, List [], I 1]])
        , spend ps "Dir B: finalize stage closes to step_04" Accept txSigFinB (Constr 1 [Constr 0 [I 0, I 0, B cborSigFin, none, none, List [], I 1]])
        , spend ps "Dir A: malformed payload refusal closes to step_04" Accept txBadCloseA redBadCloseA
        , spend ps "Dir B: refusal corroborates operator -> rejected" Reject txBadCloseB redBadCloseA
        , spend ps "Dir B: wrong refusal class (Malformed vs claimed NodeLimit) closes to step_04" Accept txBadCloseBWrong1 redBadCloseA
        , spend ps "Dir B: wrong refusal class (NodeLimit vs claimed Malformed) closes to step_04" Accept txNodeLimBWrong0 redNodeLim
        , spend ps "Dir B: NodeLimit corroborating claimed NodeLimit rejected" Reject txNodeLimBSame1 redNodeLim
        , spend ps "Dir B: wrong refusal class (DepthLimit vs claimed Malformed) closes to step_04" Accept txDepthLimBWrong0 redDepthLim
        , spend ps "Compound Phase-7: PScanRefused closes to step_04 preserving 17 fields" Accept txBadComp redBadCloseA
        , spend ps "Compound Phase-7: exact-terminal valid script rejected" Reject txValidCompClose redPreTerminalCloseB
        , spend ps "Dir A: 2-chunk window authenticates both chunks and refuses trailing bytes" Accept txBigCloseA (Constr 1 [Constr 0 [I 0, I 0, B cborBig0, some fpBig0, some fpBig1, List [], I 4]])
        , spend ps "Dir A: 2-chunk window rejects missing next_chunk_proof" Reject txBigCloseA (Constr 1 [Constr 0 [I 0, I 0, B cborBig0, some fpBig0, none, List [], I 4]])
        , spend ps "rejects control_cbor hash mismatch" Reject txPartial (Constr 1 [Constr 0 [I 0, I 0, B cborAllMid, some fpAll, none, List [], I 2]])
        , spend ps "rejects None chunk_proof with Some next_chunk_proof" Reject txFrameStep (Constr 1 [Constr 0 [I 0, I 0, B cborAllMid, none, some fpAll, List [frameDataM frameRem2], I 1]])
        , spend ps "D1: trailing field on AdvanceOrCloseArgs" d1Trailing txPartial (Constr 1 [Constr 0 [I 0, I 0, B cborAll0, some fpAll, none, List [], I 2, I 99]])
        ]
          <> cancelCases psFor name (some stAll0B)
          <> continueCases
            "AdvanceOrClose"
            ps
            threadCs
            name
            txOneShotCloseB
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx) in Constr 1 [Constr 0 [I i, I o, B cborAll0, some fpAll, none, List [frameDataM frameRem2, frameDataM frameRem1], I 10]])
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 04 ---------------------------------------------------------------------

step04Tests :: Ledger -> TestTree
step04Tests ledger =
  let title :: Text
      title = "fraud_proofs/native_script_decoding/step_04.main"
      -- Note parameter order: thread_policy FIRST, then fraud_proof_policy, then fraud_proof_address.
      psFor th = [B (symbolBytes th), B (symbolBytes roles.proofPolicy), toData roles.proofAddress]
      ps = psFor roles.threadPolicy

      tf = mkTxFixture baseBody
      hdr = headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0
      name = threadNameFor cat4 hdr
      proven dir src rcls refCls =
        scanStateD dir src tf.tfTxId (if src == 1 then bytes 32 0x44 else "") rcls (bytes 32 0x55) outpointSourceSpend 0 "" languageUnbound (-1) (-1) "" "" refCls
      mkFinRed i o pr = Constr 1 [Constr 0 [I i, I o, I pr]]
      runFin label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend ps label expect tx (mkFinRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)))

      stDirA0 = proven 0 0 classPending refusalClassMalformed
      stDirA1 = proven 0 1 classPending refusalClassNodeLimit
      stDirA2 = proven 0 1 classPending refusalClassDepthLimit
      stDirB0 = proven 1 1 refusalClassMalformed refusalClassMalformed
      stDirB1 = proven 1 1 refusalClassNodeLimit refusalClassMalformed
      stDirB2 = proven 1 1 refusalClassDepthLimit refusalClassMalformed
      provenComp refCls reason mismatch =
        compoundStateWith (proven 1 1 classPending refCls) (forcedSubject tf.tfTxId (bytes 32 0x44) reason) mismatch

      baseTx = finalizeBaseTx name (some stDirA0) []
      redShape = Constr 1 [Constr 0 [I (inputAt baseTx), I (outputAtAddr roles.proofAddress baseTx), I (redeemerAt baseTx (Minting roles.proofPolicy)), I 99]]
      sibIn = TxInInfo (refAt 0x44 2) (threadOut ownScript name (stepDatum (some stDirA0)))
      sibTx = baseTx {inputs = baseTx.inputs <> [sibIn]}
      sibRed = mkFinRed (inputAt sibTx) (outputAtAddr roles.proofAddress sibTx) (redeemerAt sibTx (Minting roles.proofPolicy))

      spCases =
        [ runFin "Dir A: class 0 (malformed) finalizes" Accept stDirA0
        , runFin "Dir A: class 1 (node limit, forced) finalizes" Accept stDirA1
        , runFin "Dir A: class 2 (depth limit, forced) finalizes" Accept stDirA2
        , runFin "Dir B: class 0 marker with reason 0 finalizes" Accept stDirB0
        , runFin "Dir B: class 0 marker with reason 1 finalizes" Accept stDirB1
        , runFin "Dir B: class 0 marker with reason 2 finalizes" Accept stDirB2
        , runFin "Dir B: wrong refusal class (claimed 0, actual 1) finalizes" Accept (proven 1 1 refusalClassMalformed refusalClassNodeLimit)
        , runFin "Dir B: wrong refusal class (claimed 0, actual 2) finalizes" Accept (proven 1 1 refusalClassMalformed refusalClassDepthLimit)
        , runFin "Dir B: wrong refusal class (claimed 1, actual 2) finalizes" Accept (proven 1 1 refusalClassNodeLimit refusalClassDepthLimit)
        , runFin "Dir B: wrong refusal class (claimed 2, actual 1) finalizes" Accept (proven 1 1 refusalClassDepthLimit refusalClassNodeLimit)
        , runFin "Dir A: pending class (-1) rejected" Reject (proven 0 0 classPending classPending)
        , runFin "Dir A: out-of-domain class (3) rejected" Reject (proven 0 0 classPending 3)
        , runFin "Dir B: matching non-zero refusal_class (1 vs 1) rejected" Reject (proven 1 1 refusalClassNodeLimit refusalClassNodeLimit)
        , runFin "Dir B: matching non-zero refusal_class (2 vs 2) rejected" Reject (proven 1 1 refusalClassDepthLimit refusalClassDepthLimit)
        , runFin "Compound Phase-7: Phase 12 OutputBelowMinAda (tag 45) convicts" Accept (provenComp refusalClassMalformed (Just (Constr 45 [I 0])) False)
        , runFin "Compound Phase-7: Phase 12 ValueNotPreserved (tag 46, depth limit) convicts" Accept (provenComp refusalClassDepthLimit (Just (Constr 46 [])) False)
        , runFin "Compound Phase-7: Phase 8 NetworkIdMismatch (mismatch=False) convicts" Accept (provenComp refusalClassMalformed (Just (Constr 5 [])) False)
        , runFin "Compound Phase-7: Phase 2 NetworkIdMismatch (mismatch=True) rejected" Reject (provenComp refusalClassMalformed (Just (Constr 5 [])) True)
        , runFin "Compound Phase-7: Phase 7 SpendInputSignerMissing (tag 23) rejected" Reject (provenComp refusalClassMalformed (Just (Constr 23 [I 0])) False)
        , runFin "Compound Phase-7: Phase 3 EmptyInputs (tag 2) rejected" Reject (provenComp refusalClassMalformed (Just (Constr 2 [])) False)
        , runFin "Compound Phase-7: ForcedTxValid subject in Dir B extra rejected" Reject (provenComp refusalClassMalformed Nothing False)
        , runFin "Dir A: extra trailing field rejected" Reject (compoundStateWith stDirA0 (forcedSubject tf.tfTxId (bytes 32 0x44) (Just (Constr 45 [I 0]))) False)
        , runFin "Dir B: normal source_kind (0) rejected" Reject (proven 1 0 refusalClassMalformed refusalClassMalformed)
        , runFin "Dir B: pending scan_reason_class (-1) rejected" Reject (proven 1 1 classPending refusalClassMalformed)
        , runFin "Dir B: out-of-domain scan_reason_class (3) rejected" Reject (proven 1 1 3 refusalClassMalformed)
        , runFin "unknown direction (2) rejected" Reject (proven 2 0 classPending refusalClassMalformed)
        , spend ps "D1: trailing field on step_04 Args" d1Trailing baseTx redShape
        , spend ps "D2: sibling thread input on finalize refused" d2Sibling sibTx sibRed
        ]
          <> cancelCases psFor name (some stDirA0)
          <> finalizeChecks ps name (some stDirA0) [] mkFinRed
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Suite -----------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "native_script_decoding (P073)"
    [ step01Tests ledger
    , step02Tests ledger
    , step03OpenSubjectTests ledger
    , step03BindDescriptorTests ledger
    , step03AdvanceOrCloseTests ledger
    , step04Tests ledger
    ]
