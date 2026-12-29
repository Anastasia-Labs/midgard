{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for the 7 remaining ScriptSources stage-one
redeemer pipeline validators (14 handlers `.spend` + `.else`) directly against
@onchain/aiken/plutus.json@:

1. @script_sources_stage_one_redeemer_cek_envelope.main@
2. @script_sources_stage_one_redeemer_cek_settlement.main@
3. @script_sources_stage_one_redeemer_envelope_v1.main@
4. @script_sources_stage_one_redeemer_execution_settlement_v1.main@
5. @script_sources_stage_one_redeemer_outer_normalizer_v1.main@
6. @script_sources_stage_one_redeemer_source_authenticator.main@
7. @script_sources_stage_one_redeemer_traversal_normalizer_v1.main@
-}
module Validators.FaultProofs.ValidationTraceSsS1Rest (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.VmSsRedeemerModel (
  RawWitnessSpec (..),
  RedeemerItemSpec (..),
  baseProvenanceIdModel,
  canonicalActionHashModel,
  canonicalAuxHashModel,
  carrierIdModel,
  chunkProofsForItem,
  dataSummaryIntD,
  defaultRawWitnessSpec,
  encodeRawWitnessCbor,
  encodeTravInitModel,
  encodeTravTerminalModel,
  envelopeCommitmentModel,
  hashItemControlModel,
  hashRejectionCodeModel,
  hashValidationContextModel,
  hashWorkWitnessModel,
  itemCtrlD,
  itemWitnessD,
  machineStateD,
  mkInitItemSpec,
  mkRedeemerItemCbor,
  oneStepWitD,
  redeemerItemLeafHashModel,
  sampleCompactNormal,
  sampleContextCbor,
  sampleLengthsCbor,
  sampleWsCompact,
  serialiseDataBS,
  travInitD,
  travIntStartD,
  travTerminalD,
  txProofCommitmentModel,
  winningResD,
 )
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Expect (..), Ledger, differentialPort)
import Validators.FaultProofs.ValidationTraceSsS1ExecModel (
  blake2b256,
  d2Defect,
  defBytes,
  deploymentId,
  elseCases,
  h28,
  h32,
  mkSpendTx,
  optionD,
  otherH,
  ownH,
  proverVkh,
  settleH,
  siblingIn,
  spendCase,
  stepDatumD,
  threadPolicy,
  zero32,
 )

shapeOnlyAction :: Expect
shapeOnlyAction =
  ShapeOnly "D1: unread trailing field on action constructor changes no decision and reaches no output"

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "ScriptSources stage-one redeemer pipeline (7 validators / 14 handlers)"
    [ cekEnvelopeTests ledger
    , cekSettlementTests ledger
    , envelopeV1Tests ledger
    , executionSettlementV1Tests ledger
    , outerNormalizerV1Tests ledger
    , sourceAuthenticatorTests ledger
    , traversalNormalizerV1Tests ledger
    ]

-- Shared pipeline identities & fixtures ---------------------------------------

travNormH, outerNormH, srcAuthH, retH, awardH :: ByteString
travNormH = h28 0xc2
outerNormH = h28 0xc3
srcAuthH = h28 0xc4
retH = h28 0xc5
awardH = h28 0xc6

execList21 :: [ByteString]
execList21 = [h28 (0x10 + i) | i <- [0 .. 20]]

execListD :: Data
execListD = List (B <$> execList21)

rawHash :: Data -> ByteString
rawHash = blake2b256 . serialiseDataBS

oneStepEvHash :: Data -> Data -> ByteString
oneStepEvHash tr aux = blake2b256 ("MidgardValidationOneStepEvidenceV1" <> serialiseDataBS (List [tr, aux]))

mkEnvD ::
  Integer ->
  Data ->
  ByteString ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  Data
mkEnvD car baseD expNextDataH fam auxH actH curPendH expNextH redCnt redTot bindH tNormH oNormH execH setH =
  let carId = carrierIdModel baseD
      comm =
        envelopeCommitmentModel
          deploymentId
          car
          carId
          fam
          auxH
          actH
          curPendH
          expNextH
          redCnt
          redTot
          bindH
          tNormH
          oNormH
          execH
          setH
          expNextDataH
   in Constr
        0
        [ I 1
        , B "MidgardScriptSourcesRedeemerEnvelopeV1"
        , B deploymentId
        , I car
        , baseD
        , B carId
        , B expNextDataH
        , I fam
        , B auxH
        , B actH
        , B curPendH
        , B expNextH
        , I redCnt
        , I redTot
        , B bindH
        , B tNormH
        , B oNormH
        , B execH
        , B setH
        , B comm
        ]

mkAttFromEnv :: Data -> ByteString -> ByteString -> Data
mkAttFromEnv (Constr 0 fs) witH actualNextH =
  let car = case fs !! 3 of I c -> c; _ -> error "car"
      carId = case fs !! 5 of B b -> b; _ -> error "carId"
      comm = case fs !! 19 of B b -> b; _ -> error "comm"
      provId = baseProvenanceIdModel car carId comm
   in Constr
        0
        [ I 1
        , B "MidgardScriptSourcesRedeemerExecutionAttestedV1"
        , fs !! 2 -- deployment_id
        , B provId
        , fs !! 14 -- binder
        , fs !! 15 -- trav norm
        , fs !! 16 -- outer norm
        , fs !! 17 -- executor
        , fs !! 18 -- settlement
        , fs !! 7 -- family
        , fs !! 9 -- canonical_action_hash
        , B witH
        , fs !! 10 -- cur_pending
        , fs !! 11 -- exp_next
        , B actualNextH
        , fs !! 12 -- red_cnt
        , fs !! 13 -- red_tot
        ]
mkAttFromEnv _ _ _ = error "mkAttFromEnv"

mkExecOutFromEnv :: Data -> ByteString -> Data
mkExecOutFromEnv envD@(Constr 0 fs) witH =
  let expNextH = case fs !! 11 of B b -> b; _ -> error "expNextH"
      att = mkAttFromEnv envD witH expNextH
   in Constr 0 [fs !! 2, fs !! 7, fs !! 17, fs !! 18, att]
mkExecOutFromEnv _ _ = error "mkExecOutFromEnv"

-- Common RedeemerItem fixtures ------------------------------------------------

itemData42 :: ByteString
itemData42 = "\x18\x2a"

sampleItemTuple :: (ByteString, Integer, Integer)
sampleItemTuple = mkRedeemerItemCbor 0 0 itemData42 100 200

sampleItemBytes :: ByteString
sampleItemBytes = let (b, _, _) = sampleItemTuple in b

sampleDOff, sampleDLen, sampleTotLen :: Integer
sampleDOff = let (_, o, _) = sampleItemTuple in o
sampleDLen = let (_, _, l) = sampleItemTuple in l
sampleTotLen = toInteger (BS.length sampleItemBytes)

sampleItemProofs :: (ByteString, [Data])
sampleItemProofs = chunkProofsForItem 8 0 sampleItemBytes

sampleItemComm :: ByteString
sampleItemComm = fst sampleItemProofs

sampleProof0 :: Data
sampleProof0 = head (snd sampleItemProofs)

stHeader, stTail, stData, stDataIntStart, stDataTravDone, stDescHeader :: RedeemerItemSpec
stHeader = mkInitItemSpec 1 0 2 sampleTotLen sampleItemComm (-1) (-1)
stTail = stHeader {riStage = 1, riPurpTag = 0, riPtrIdx = 0, riDataOff = sampleDOff, riDataLen = sampleDLen}
stData = stTail {riStage = 2, riExMem = 100, riExSteps = 200, riTrav = Just (travInitD sampleDOff sampleDLen, encodeTravInitModel sampleDOff sampleDLen)}
stDataIntStart = stData {riTrav = Just (travIntStartD sampleDOff sampleDLen, "")}
stDataTravDone = stData {riTrav = Just (travTerminalD sampleDOff sampleDLen (dataSummaryIntD 42), encodeTravTerminalModel sampleDOff sampleDLen (dataSummaryIntD 42))}
stDescHeader = mkInitItemSpec 0 0 2 sampleTotLen sampleItemComm (-1) (-1)

witOpenHeader, witHeadScalar, witFinishData, witInvalidTrav :: Data
witOpenHeader = itemWitnessD (Constr 0 []) (Just sampleProof0) Nothing
witHeadScalar = itemWitnessD (Constr 2 [Constr 1 []]) (Just sampleProof0) Nothing
witFinishData = itemWitnessD (Constr 3 []) Nothing Nothing
witInvalidTrav = itemWitnessD (Constr 2 [Constr 0 []]) (Just sampleProof0) Nothing

auxOf :: Data -> Data -> Data
auxOf curD witD = Constr 18 [optionD Nothing, curD, witD]

-- 1. cek_envelope -------------------------------------------------------------

cekEnvelopeTests :: Ledger -> TestTree
cekEnvelopeTests ledger =
  let ps = [B deploymentId, B travNormH, B outerNormH, execListD, B settleH, B threadPolicy]
      curD = itemCtrlD stHeader
      nextD = itemCtrlD stTail
      witD = witOpenHeader
      curH = hashItemControlModel stHeader
      nextH = hashItemControlModel stTail
      stagedD = Constr 0 [I 99]
      pendingD = Constr 0 [stagedD, curD, B (rawHash witD), nextD]
      auxD = auxOf curD witD
      expEnvD =
        mkEnvD
          1
          pendingD
          (rawHash nextD)
          2
          (canonicalAuxHashModel auxD)
          (canonicalActionHashModel auxD 2)
          curH
          nextH
          0
          2
          ownH
          travNormH
          outerNormH
          (execList21 !! 2)
          settleH
      red fam = Constr 1 [Constr 0 [I 0, I 0, witD, B curH, B nextH, I fam]]
      redTrail = Constr 1 [Constr 0 [I 0, I 0, witD, B curH, B nextH, I 2, I 77]]
      txOk = mkSpendTx (Just (stepDatumD proverVkh (Just pendingD))) travNormH (Just (stepDatumD proverVkh (Just expEnvD))) (red 2) 2_000_000 800_000 1_200_000 [proverVkh] []

      -- Second accepting case: family 4 (head_scalar -> executor index 4)
      cur4D = itemCtrlD stData
      next4D = itemCtrlD stDataIntStart
      wit4D = witHeadScalar
      cur4H = hashItemControlModel stData
      next4H = h32 0x44
      pending4D = Constr 0 [stagedD, cur4D, B (rawHash wit4D), next4D]
      aux4D = auxOf cur4D wit4D
      expEnv4D =
        mkEnvD
          1
          pending4D
          (rawHash next4D)
          4
          (canonicalAuxHashModel aux4D)
          (canonicalActionHashModel aux4D 4)
          cur4H
          next4H
          0
          2
          ownH
          travNormH
          outerNormH
          (execList21 !! 4)
          settleH
      txFam4 = mkSpendTx (Just (stepDatumD proverVkh (Just pending4D))) travNormH (Just (stepDatumD proverVkh (Just expEnv4D))) (Constr 1 [Constr 0 [I 0, I 0, wit4D, B cur4H, B next4H, I 4]]) 2_000_000 800_000 1_200_000 [proverVkh] []

      pendingBadWitH = Constr 0 [stagedD, curD, B (h32 0xee), nextD]
      expEnvBadWitH =
        mkEnvD 1 pendingBadWitH (rawHash nextD) 2 (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD 2) curH nextH 0 2 ownH travNormH outerNormH (execList21 !! 2) settleH
   in testGroup
        "script_sources_stage_one_redeemer_cek_envelope.main"
        [ differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_envelope.main.spend"
            [ spendCase ps "accepts family 2 (open_header) BindItem" Accept txOk
            , spendCase ps "accepts family 4 (head_scalar) BindItem" Accept txFam4
            , spendCase ps "rejects family 9 (invalid_family forbidden on CEK)" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just pendingD))) travNormH (Just (stepDatumD proverVkh (Just expEnvD))) (red 9) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects wrong item_witness_hash" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just pendingBadWitH))) travNormH (Just (stepDatumD proverVkh (Just expEnvBadWitH))) (red 2) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects wrong output script hash" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just pendingD))) otherH (Just (stepDatumD proverVkh (Just expEnvD))) (red 2) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects mismatched output state" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just pendingD))) travNormH (Just (stepDatumD proverVkh (Just (I 0)))) (red 2) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects missing prover signature" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just pendingD))) travNormH (Just (stepDatumD proverVkh (Just expEnvD))) (red 2) 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "D1: trailing field on BindItem" shapeOnlyAction (mkSpendTx (Just (stepDatumD proverVkh (Just pendingD))) travNormH (Just (stepDatumD proverVkh (Just expEnvD))) redTrail 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "D2: same-name sibling thread refused" d2Defect (mkSpendTx (Just (stepDatumD proverVkh (Just pendingD))) travNormH (Just (stepDatumD proverVkh (Just expEnvD))) (red 2) 2_000_000 2_000_000 1_200_000 [proverVkh] [siblingIn])
            ]
        , differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_envelope.main.else"
            (elseCases ps)
        ]

-- 2. cek_settlement -----------------------------------------------------------

cekSettlementTests :: Ledger -> TestTree
cekSettlementTests ledger =
  let ps = [B deploymentId, B travNormH, B outerNormH, execListD, B retH, B threadPolicy]
      curD = itemCtrlD stHeader
      nextD = itemCtrlD stTail
      witD = witOpenHeader
      curH = hashItemControlModel stHeader
      nextH = hashItemControlModel stTail
      stagedD = Constr 0 [I 99]
      pendingD = Constr 0 [stagedD, curD, B (rawHash witD), nextD]
      auxD = auxOf curD witD
      binderH = h28 0xd1
      envD =
        mkEnvD
          1
          pendingD
          (rawHash nextD)
          2
          (canonicalAuxHashModel auxD)
          (canonicalActionHashModel auxD 2)
          curH
          nextH
          0
          2
          binderH
          travNormH
          outerNormH
          (execList21 !! 2)
          ownH
      attD = mkAttFromEnv envD (rawHash witD) nextH
      expOutD = Constr 0 [stagedD, nextD]
      red e = Constr 1 [Constr 0 [I 0, I 0, e]]
      redTrail = Constr 1 [Constr 0 [I 0, I 0, envD, I 77]]
      txOk = mkSpendTx (Just (stepDatumD proverVkh (Just attD))) retH (Just (stepDatumD proverVkh (Just expOutD))) (red envD) 2_000_000 800_000 1_200_000 [proverVkh] []

      -- Bad carrier (script_sources = 0)
      envBadCar =
        mkEnvD 0 pendingD "" 2 (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD 2) curH nextH 0 2 binderH travNormH outerNormH (execList21 !! 2) ownH
      attBadCar = mkAttFromEnv envBadCar (rawHash witD) nextH

      -- Bad family (9 > finish_data)
      envBadFam =
        mkEnvD 1 pendingD (rawHash nextD) 9 (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD 9) curH nextH 0 2 binderH travNormH outerNormH (execList21 !! 17) ownH
      attBadFam = mkAttFromEnv envBadFam (rawHash witD) nextH

      -- Bad next_data_hash
      envBadNextH =
        mkEnvD 1 pendingD (h32 0xee) 2 (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD 2) curH nextH 0 2 binderH travNormH outerNormH (execList21 !! 2) ownH
      attBadNextH = mkAttFromEnv envBadNextH (rawHash witD) nextH

   in testGroup
        "script_sources_stage_one_redeemer_cek_settlement.main"
        [ differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_settlement.main.spend"
            [ spendCase ps "accepts valid ReturnItem" Accept txOk
            , spendCase ps "rejects script_sources carrier" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attBadCar))) retH (Just (stepDatumD proverVkh (Just expOutD))) (red envBadCar) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects family 9 (> finish_data)" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attBadFam))) retH (Just (stepDatumD proverVkh (Just expOutD))) (red envBadFam) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects mismatched next_data_hash" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attBadNextH))) retH (Just (stepDatumD proverVkh (Just expOutD))) (red envBadNextH) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects wrong return_script_hash" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) otherH (Just (stepDatumD proverVkh (Just expOutD))) (red envD) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects wrong output state" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) retH (Just (stepDatumD proverVkh (Just (I 0)))) (red envD) 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "rejects missing prover signature" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) retH (Just (stepDatumD proverVkh (Just expOutD))) (red envD) 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "D1: trailing field on ReturnItem" shapeOnlyAction (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) retH (Just (stepDatumD proverVkh (Just expOutD))) redTrail 2_000_000 800_000 1_200_000 [proverVkh] [])
            , spendCase ps "D2: same-name sibling thread refused" d2Defect (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) retH (Just (stepDatumD proverVkh (Just expOutD))) (red envD) 2_000_000 2_000_000 1_200_000 [proverVkh] [siblingIn])
            ]
        , differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_settlement.main.else"
            (elseCases ps)
        ]

-- 3. envelope_v1 --------------------------------------------------------------

envelopeV1Tests :: Ledger -> TestTree
envelopeV1Tests ledger =
  let ps = [B deploymentId, B travNormH, B outerNormH, execListD, B settleH, B threadPolicy]
      curPendH = h32 0xaa
      expNextH = h32 0xbb
      spec29 = defaultRawWitnessSpec {rwExt = Just curPendH}
      wit29 = encodeRawWitnessCbor spec29
      nextNormalCbor = encodeRawWitnessCbor defaultRawWitnessSpec {rwExt = Just expNextH}

      leaf0 = redeemerItemLeafHashModel 0 sampleTotLen sampleItemComm
      nextFinishCbor = encodeRawWitnessCbor defaultRawWitnessSpec {rwRedCnt = 1, rwRedPeaks = [(0, leaf0)], rwExt = Nothing}
      rejWitCbor = "\x84\x02" <> serialiseDataBS (Constr 24 [I 0]) <> defBytes (h32 0x12) <> "\x41\x80"

      txComm = txProofCommitmentModel 0 sampleCompactNormal sampleWsCompact sampleLengthsCbor
      ctxHash = hashValidationContextModel sampleContextCbor
      preSt = machineStateD txComm ctxHash 0 8 10 (hashWorkWitnessModel 8 10 wit29) 0 zero32
      preStWrongPhase = machineStateD txComm ctxHash 0 7 10 (hashWorkWitnessModel 7 10 wit29) 0 zero32

      mkBindCase fam auxD succSt expNext execIdx =
        let transD = oneStepWitD wit29 succSt
            resD = Constr 0 [I 1, preSt, B (h32 0x42), B (h32 0x43)]
            baseD = Constr 0 [I 1, resD, B (oneStepEvHash transD auxD)]
            expEnvD =
              mkEnvD
                0
                baseD
                ""
                fam
                (canonicalAuxHashModel auxD)
                (canonicalActionHashModel auxD fam)
                curPendH
                expNext
                0
                2
                ownH
                travNormH
                outerNormH
                (execList21 !! execIdx)
                settleH
            red = Constr 1 [Constr 0 [I 0, I 0, transD, auxD, B expNext, I fam]]
         in (baseD, expEnvD, transD, red)

      aux2 = auxOf (itemCtrlD stHeader) witOpenHeader
      succ2 = machineStateD txComm ctxHash 0 8 11 (hashWorkWitnessModel 8 11 nextNormalCbor) 0 zero32
      (base2, env2, trans2, red2) = mkBindCase 2 aux2 succ2 expNextH 2

      aux8 = auxOf (itemCtrlD stDataTravDone) witFinishData
      succ8 = machineStateD txComm ctxHash 0 8 11 (hashWorkWitnessModel 8 11 nextFinishCbor) 0 zero32
      (base8, env8, _, red8) = mkBindCase 8 aux8 succ8 expNextH 16

      succ9 = machineStateD txComm ctxHash 0 13 11 (hashWorkWitnessModel 13 11 rejWitCbor) 2 (hashRejectionCodeModel (Constr 24 [I 0]))
      (base9, env9, _, red9) = mkBindCase 9 aux2 succ9 zero32 17

      baseBadEv = Constr 0 [I 1, Constr 0 [I 1, preSt, B (h32 0x42), B (h32 0x43)], B (h32 0xee)]
      expectedEnvelope base = mkEnvD 0 base "" 2 (canonicalAuxHashModel aux2) (canonicalActionHashModel aux2 2) curPendH expNextH 0 2 ownH travNormH outerNormH (execList21 !! 2) settleH
      baseBadPhase = Constr 0 [I 1, Constr 0 [I 1, preStWrongPhase, B (h32 0x42), B (h32 0x43)], B (oneStepEvHash trans2 aux2)]
      transBadWork = oneStepWitD wit29 (machineStateD txComm ctxHash 0 8 11 (h32 0xee) 0 zero32)
      baseBadWork = Constr 0 [I 1, Constr 0 [I 1, preSt, B (h32 0x42), B (h32 0x43)], B (oneStepEvHash transBadWork aux2)]
      redBadWork = Constr 1 [Constr 0 [I 0, I 0, transBadWork, aux2, B expNextH, I 2]]
      redTrail = Constr 1 [Constr 0 [I 0, I 0, trans2, aux2, B expNextH, I 2, I 77]]

      mkTx bD outH oD r = mkSpendTx (Just (stepDatumD proverVkh (Just bD))) outH (Just (stepDatumD proverVkh (Just oD))) r 2_000_000 800_000 1_200_000 [proverVkh] []
   in testGroup
        "script_sources_stage_one_redeemer_envelope_v1.main"
        [ differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_envelope_v1.main.spend"
            [ spendCase ps "accepts family 2 (open_header) BindEnvelope" Accept (mkTx base2 travNormH env2 red2)
            , spendCase ps "accepts family 8 (finish_data) leaf fold + drop extension" Accept (mkTx base8 travNormH env8 red8)
            , spendCase ps "accepts family 9 (invalid) RedeemerMalformed successor" Accept (mkTx base9 travNormH env9 red9)
            , spendCase ps "rejects wrong evidence_hash" Reject (mkTx baseBadEv travNormH (expectedEnvelope baseBadEv) red2)
            , spendCase ps "rejects non-ScriptSources phase" Reject (mkTx baseBadPhase travNormH (expectedEnvelope baseBadPhase) red2)
            , spendCase ps "rejects verify_raw_envelope None (bad successor work_root)" Reject (mkTx baseBadWork travNormH (expectedEnvelope baseBadWork) redBadWork)
            , spendCase ps "rejects wrong output script hash" Reject (mkTx base2 otherH env2 red2)
            , spendCase ps "rejects mismatched output state" Reject (mkTx base2 travNormH (I 0) red2)
            , spendCase ps "rejects missing prover signature" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just base2))) travNormH (Just (stepDatumD proverVkh (Just env2))) red2 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "D1: trailing field on BindEnvelope" shapeOnlyAction (mkTx base2 travNormH env2 redTrail)
            , spendCase ps "D2: same-name sibling thread refused" d2Defect (mkSpendTx (Just (stepDatumD proverVkh (Just base2))) travNormH (Just (stepDatumD proverVkh (Just env2))) red2 2_000_000 2_000_000 1_200_000 [proverVkh] [siblingIn])
            ]
        , differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_envelope_v1.main.else"
            (elseCases ps)
        ]

-- 4. execution_settlement_v1 --------------------------------------------------

executionSettlementV1Tests :: Ledger -> TestTree
executionSettlementV1Tests ledger =
  let ps = [B deploymentId, B travNormH, B outerNormH, execListD, B awardH, B threadPolicy]
      preSt = machineStateD (h32 0x45) (h32 0x46) 0 8 10 (h32 0x47) 0 zero32
      prepResD = Constr 0 [I 1, Constr 0 [I 1, preSt, B (h32 0x42), B (h32 0x43)], B (h32 0x44)]
      binderH = h28 0xd1
      auxD = auxOf (itemCtrlD stHeader) witOpenHeader
      envD =
        mkEnvD
          0
          prepResD
          ""
          2
          (canonicalAuxHashModel auxD)
          (canonicalActionHashModel auxD 2)
          (h32 0xaa)
          (h32 0xbb)
          0
          2
          binderH
          travNormH
          outerNormH
          (execList21 !! 2)
          ownH
      attD = mkAttFromEnv envD (rawHash witOpenHeader) (h32 0xbb)
      red e = Constr 1 [Constr 0 [I 0, I 0, e]]
      redTrail = Constr 1 [Constr 0 [I 0, I 0, envD, I 77]]

      -- CEK carrier refused on script_sources settlement
      envCek =
        mkEnvD 1 prepResD (h32 0x88) 2 (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD 2) (h32 0xaa) (h32 0xbb) 0 2 binderH travNormH outerNormH (execList21 !! 2) ownH
      attCek = mkAttFromEnv envCek (rawHash witOpenHeader) (h32 0xbb)

   in testGroup
        "script_sources_stage_one_redeemer_execution_settlement_v1.main"
        [ differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_execution_settlement_v1.main.spend"
            [ spendCase ps "accepts valid settlement (Anyone: no prover sig needed)" Accept (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) awardH (Just (stepDatumD proverVkh (Just winningResD))) (red envD) 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "rejects cek_context carrier" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attCek))) awardH (Just (stepDatumD proverVkh (Just winningResD))) (red envCek) 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "rejects wrong award script hash" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) otherH (Just (stepDatumD proverVkh (Just winningResD))) (red envD) 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "rejects wrong output state" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) awardH (Just (stepDatumD proverVkh (Just (Constr 0 [I 2])))) (red envD) 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "rejects actual_next /= expected_next" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just (mkAttFromEnv envD (rawHash witOpenHeader) (h32 0xee))))) awardH (Just (stepDatumD proverVkh (Just winningResD))) (red envD) 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "D1: trailing field on SettleExecution" shapeOnlyAction (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) awardH (Just (stepDatumD proverVkh (Just winningResD))) redTrail 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "D2: same-name sibling thread refused" d2Defect (mkSpendTx (Just (stepDatumD proverVkh (Just attD))) awardH (Just (stepDatumD proverVkh (Just winningResD))) (red envD) 2_000_000 2_000_000 1_200_000 [] [siblingIn])
            ]
        , differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_execution_settlement_v1.main.else"
            (elseCases ps)
        ]

-- 5. outer_normalizer_v1 ------------------------------------------------------

outerNormalizerV1Tests :: Ledger -> TestTree
outerNormalizerV1Tests ledger =
  let ps = [B deploymentId, B threadPolicy, B srcAuthH]
      curH = hashItemControlModel stHeader
      nextH = hashItemControlModel stTail
      descH = hashItemControlModel stDescHeader
      witH = rawHash witOpenHeader
      binderH = h28 0xd1
      auxD = auxOf (itemCtrlD stHeader) witOpenHeader
      mkOEnv car fam cH nH =
        mkEnvD car (I 0) (if car == 0 then "" else h32 0x88) fam (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD fam) cH nH 0 2 binderH travNormH ownH (execList21 !! 2) settleH

      envNormal = mkOEnv 0 2 curH nextH
      envInvalid = mkOEnv 0 9 curH zero32
      envCekDesc = mkOEnv 1 2 descH nextH

      travCheckedD chk envD curD claimedNextD travCbor =
        Constr 0 [Constr (if chk then 1 else 0) [], envD, curD, claimedNextD, B witH, B travCbor]
      controlsCheckedD envD curD nxtD = Constr 0 [envD, curD, nxtD, B witH]
      currentCheckedD envD curD clmD = Constr 0 [envD, curD, clmD, B witH]

      noneCbor = "\xd8\x7a\x80"
      red = Constr 1 [Constr 0 [I 0, I 0]]
      redTrail = Constr 1 [Constr 0 [I 0, I 0, I 77]]

      inCurNormal = travCheckedD False envNormal (itemCtrlD stHeader) (itemCtrlD stTail) noneCbor
      outCurNormal = currentCheckedD envNormal (itemCtrlD stHeader) (itemCtrlD stTail)

      inCurInvalid = travCheckedD False envInvalid (itemCtrlD stHeader) (Constr 1 []) noneCbor
      outCurInvalid = controlsCheckedD envInvalid (itemCtrlD stHeader) (itemCtrlD stHeader)

      inNext = travCheckedD True envNormal (itemCtrlD stHeader) (itemCtrlD stTail) noneCbor
      outNext = controlsCheckedD envNormal (itemCtrlD stHeader) (itemCtrlD stTail)

      inCekDesc = travCheckedD False envCekDesc (itemCtrlD stDescHeader) (itemCtrlD stTail) noneCbor
      outCekDesc = currentCheckedD envCekDesc (itemCtrlD stDescHeader) (itemCtrlD stTail)

      -- ScriptSources carrier refuses mode_descriptor
      envSsDesc = mkOEnv 0 2 descH nextH
      inSsDesc = travCheckedD False envSsDesc (itemCtrlD stDescHeader) (itemCtrlD stTail) noneCbor
      outSsDesc = currentCheckedD envSsDesc (itemCtrlD stDescHeader) (itemCtrlD stTail)

      mkTx inD outH outD r = mkSpendTx (Just (stepDatumD proverVkh (Just inD))) outH (Just (stepDatumD proverVkh (Just outD))) r 2_000_000 800_000 1_200_000 [proverVkh] []
   in testGroup
        "script_sources_stage_one_redeemer_outer_normalizer_v1.main"
        [ differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_outer_normalizer_v1.main.spend"
            [ spendCase ps "accepts checking_next=False normal -> CurrentChecked" Accept (mkTx inCurNormal travNormH outCurNormal red)
            , spendCase ps "accepts checking_next=False invalid -> ControlsChecked" Accept (mkTx inCurInvalid srcAuthH outCurInvalid red)
            , spendCase ps "accepts checking_next=True -> ControlsChecked" Accept (mkTx inNext srcAuthH outNext red)
            , spendCase ps "accepts cek_context carrier mode_descriptor" Accept (mkTx inCekDesc travNormH outCekDesc red)
            , spendCase ps "rejects script_sources carrier mode_descriptor" Reject (mkTx inSsDesc travNormH outSsDesc red)
            , spendCase ps "rejects invalid family with claimed_next /= None" Reject (mkTx (travCheckedD False envInvalid (itemCtrlD stHeader) (itemCtrlD stTail) noneCbor) srcAuthH outCurInvalid red)
            , spendCase ps "rejects wrong hash on checking_next=True" Reject (mkTx (travCheckedD True envNormal (itemCtrlD stHeader) (itemCtrlD stHeader) noneCbor) srcAuthH outNext red)
            , spendCase ps "rejects wrong output script hash" Reject (mkTx inNext otherH outNext red)
            , spendCase ps "rejects missing prover signature" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just inNext))) srcAuthH (Just (stepDatumD proverVkh (Just outNext))) red 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "D1: trailing field on NormalizeOuter" shapeOnlyAction (mkTx inNext srcAuthH outNext redTrail)
            , spendCase ps "D2: same-name sibling thread refused" d2Defect (mkSpendTx (Just (stepDatumD proverVkh (Just inNext))) srcAuthH (Just (stepDatumD proverVkh (Just outNext))) red 2_000_000 2_000_000 1_200_000 [proverVkh] [siblingIn])
            ]
        , differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_outer_normalizer_v1.main.else"
            (elseCases ps)
        ]

-- 6. source_authenticator -----------------------------------------------------

sourceAuthenticatorTests :: Ledger -> TestTree
sourceAuthenticatorTests ledger =
  let ps = [B deploymentId, B threadPolicy]
      binderH = h28 0xd1
      mkSEnv fam auxD curH nextH execH =
        mkEnvD 0 (I 0) "" fam (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD fam) curH nextH 0 2 binderH travNormH outerNormH execH settleH

      -- Branch 1: OpenHeader -> OuterExecution
      env2 = mkSEnv 2 (auxOf (itemCtrlD stHeader) witOpenHeader) (hashItemControlModel stHeader) (hashItemControlModel stTail) (execList21 !! 2)
      wit2H = rawHash witOpenHeader
      in2 = Constr 0 [env2, itemCtrlD stHeader, itemCtrlD stTail, B wit2H]
      out2 = Constr 0 [mkExecOutFromEnv env2 wit2H, itemCtrlD stHeader, itemCtrlD stTail, Constr 0 [], optionD (Just (B sampleItemBytes))]
      red2 = Constr 1 [Constr 0 [I 0, I 0, witOpenHeader]]
      redTrail = Constr 1 [Constr 0 [I 0, I 0, witOpenHeader, I 77]]

      -- Branch 2: TraverseData normal -> TraversalExecution
      env4 = mkSEnv 4 (auxOf (itemCtrlD stData) witHeadScalar) (hashItemControlModel stData) (h32 0x44) (execList21 !! 4)
      wit4H = rawHash witHeadScalar
      in4 = Constr 0 [env4, itemCtrlD stData, itemCtrlD stDataIntStart, B wit4H]
      out4 = Constr 0 [mkExecOutFromEnv env4 wit4H, travInitD sampleDOff sampleDLen, travIntStartD sampleDOff sampleDLen, Constr 1 [], optionD (Just (B itemData42))]
      red4 = Constr 1 [Constr 0 [I 0, I 0, witHeadScalar]]

      -- Branch 3: TraverseData family 9 (invalid) -> OuterExecution
      env9 = mkSEnv 9 (auxOf (itemCtrlD stData) witInvalidTrav) (hashItemControlModel stData) zero32 (execList21 !! 19)
      wit9H = rawHash witInvalidTrav
      in9 = Constr 0 [env9, itemCtrlD stData, itemCtrlD stData, B wit9H]
      out9 = Constr 0 [mkExecOutFromEnv env9 wit9H, itemCtrlD stData, itemCtrlD stData, Constr 2 [Constr 0 []], optionD (Just (B itemData42))]
      red9 = Constr 1 [Constr 0 [I 0, I 0, witInvalidTrav]]

      -- Tampered outer field on next_control in TraverseData normal
      in4Tampered = Constr 0 [env4, itemCtrlD stData, itemCtrlD stDataIntStart {riExMem = 999}, B wit4H]

      mkTx inD outH outD r = mkSpendTx (Just (stepDatumD proverVkh (Just inD))) outH (Just (stepDatumD proverVkh (Just outD))) r 2_000_000 800_000 1_200_000 [proverVkh] []
   in testGroup
        "script_sources_stage_one_redeemer_source_authenticator.main"
        [ differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_source_authenticator.main.spend"
            [ spendCase ps "accepts OpenHeader -> OuterExecution" Accept (mkTx in2 (execList21 !! 2) out2 red2)
            , spendCase ps "accepts TraverseData normal -> TraversalExecution" Accept (mkTx in4 (execList21 !! 4) out4 red4)
            , spendCase ps "accepts TraverseData invalid (family 9) -> OuterExecution" Accept (mkTx in9 (execList21 !! 19) out9 red9)
            , spendCase ps "rejects wrong witness hash" Reject (mkTx (Constr 0 [env2, itemCtrlD stHeader, itemCtrlD stTail, B (h32 0xee)]) (execList21 !! 2) out2 red2)
            , spendCase ps "rejects tampered outer field on TraverseData next_control" Reject (mkTx in4Tampered (execList21 !! 4) out4 red4)
            , spendCase ps "rejects wrong output executor script hash" Reject (mkTx in2 otherH out2 red2)
            , spendCase ps "rejects missing prover signature" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just in2))) (execList21 !! 2) (Just (stepDatumD proverVkh (Just out2))) red2 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "D1: trailing field on AuthenticateSource" shapeOnlyAction (mkTx in2 (execList21 !! 2) out2 redTrail)
            , spendCase ps "D2: same-name sibling thread refused" d2Defect (mkSpendTx (Just (stepDatumD proverVkh (Just in2))) (execList21 !! 2) (Just (stepDatumD proverVkh (Just out2))) red2 2_000_000 2_000_000 1_200_000 [proverVkh] [siblingIn])
            ]
        , differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_source_authenticator.main.else"
            (elseCases ps)
        ]

-- 7. traversal_normalizer_v1 --------------------------------------------------

traversalNormalizerV1Tests :: Ledger -> TestTree
traversalNormalizerV1Tests ledger =
  let ps = [B deploymentId, B threadPolicy]
      binderH = h28 0xd1
      auxD = auxOf (itemCtrlD stData) witHeadScalar
      curH = hashItemControlModel stData
      nextD = itemCtrlD stDataTravDone
      nextH = hashItemControlModel stDataTravDone
      witH = rawHash witHeadScalar

      envSs =
        mkEnvD 0 (I 0) "" 4 (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD 4) curH nextH 0 2 binderH ownH outerNormH (execList21 !! 4) settleH
      envCek =
        mkEnvD 1 (I 0) (rawHash nextD) 4 (canonicalAuxHashModel auxD) (canonicalActionHashModel auxD 4) curH nextH 0 2 binderH ownH outerNormH (execList21 !! 4) settleH

      curTravCbor = "\xd8\x79\x9f" <> encodeTravInitModel sampleDOff sampleDLen <> "\xff"
      nextTravCbor = "\xd8\x79\x9f" <> encodeTravTerminalModel sampleDOff sampleDLen (dataSummaryIntD 42) <> "\xff"

      outCurSs = Constr 0 [Constr 0 [], envSs, itemCtrlD stData, nextD, B witH, B curTravCbor]
      outCurCek = Constr 0 [Constr 0 [], envCek, itemCtrlD stData, nextD, B witH, B curTravCbor]
      redCur = Constr 1 [Constr 0 [I 0, I 0, auxD, nextD]]
      redCurTrail = Constr 1 [Constr 0 [I 0, I 0, auxD, nextD, I 77]]

      inNext = Constr 0 [envSs, itemCtrlD stData, nextD, B witH]
      outNext = Constr 0 [Constr 1 [], envSs, itemCtrlD stData, nextD, B witH, B nextTravCbor]
      redNext = Constr 1 [Constr 1 [I 0, I 0]]
      redNextTrail = Constr 1 [Constr 1 [I 0, I 0, I 77]]

      mkTx inD outH outD r = mkSpendTx (Just (stepDatumD proverVkh (Just inD))) outH (Just (stepDatumD proverVkh (Just outD))) r 2_000_000 800_000 1_200_000 [proverVkh] []
   in testGroup
        "script_sources_stage_one_redeemer_traversal_normalizer_v1.main"
        [ differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_traversal_normalizer_v1.main.spend"
            [ spendCase ps "accepts NormalizeCurrent (script_sources carrier)" Accept (mkTx envSs outerNormH outCurSs redCur)
            , spendCase ps "accepts NormalizeCurrent (cek_context carrier)" Accept (mkTx envCek outerNormH outCurCek redCur)
            , spendCase ps "accepts NormalizeNext" Accept (mkTx inNext outerNormH outNext redNext)
            , spendCase ps "rejects NormalizeCurrent with wrong auxiliary" Reject (mkTx envSs outerNormH outCurSs (Constr 1 [Constr 0 [I 0, I 0, auxOf (itemCtrlD stHeader) witOpenHeader, nextD]]))
            , spendCase ps "rejects NormalizeCurrent CEK carrier with mismatched claimed_next" Reject (mkTx envCek outerNormH outCurCek (Constr 1 [Constr 0 [I 0, I 0, auxD, itemCtrlD stHeader]]))
            , spendCase ps "rejects NormalizeNext with wrong output script hash" Reject (mkTx inNext otherH outNext redNext)
            , spendCase ps "rejects missing prover signature" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just inNext))) outerNormH (Just (stepDatumD proverVkh (Just outNext))) redNext 2_000_000 800_000 1_200_000 [] [])
            , spendCase ps "D1: trailing field on NormalizeCurrent" shapeOnlyAction (mkTx envSs outerNormH outCurSs redCurTrail)
            , spendCase ps "D1: trailing field on NormalizeNext" shapeOnlyAction (mkTx inNext outerNormH outNext redNextTrail)
            , spendCase ps "D2: same-name sibling thread refused" d2Defect (mkSpendTx (Just (stepDatumD proverVkh (Just inNext))) outerNormH (Just (stepDatumD proverVkh (Just outNext))) redNext 2_000_000 2_000_000 1_200_000 [proverVkh] [siblingIn])
            ]
        , differentialPort
            ledger
            "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_traversal_normalizer_v1.main.else"
            (elseCases ps)
        ]
