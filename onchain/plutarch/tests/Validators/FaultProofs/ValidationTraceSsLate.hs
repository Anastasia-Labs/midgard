{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for all 19 ScriptSources late-stage semantic &
yield validators (38 handlers @.spend@+@.else@ and @.withdraw@+@.else@)
directly against @onchain/aiken/plutus.json@, plus direct runtime checks of
monolithic library exports in
"Midgard.FaultProof.ValidationMachine.ScriptSourcesLate78" and
"Midgard.FaultProof.ValidationMachine.ScriptSourcesLate912".
-}
module Validators.FaultProofs.ValidationTraceSsLate (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Kernels.VmSsRedeemerModel (
  RedeemerItemSpec (..),
  boundedCommitmentModel,
  cborInt,
  chunkProofsForItem,
  descStepClaimD,
  hashItemControlModel,
  itemCtrlD,
  itemDescriptorD,
  itemWitnessD,
  mkInitItemSpec,
  mkRedeemerItemCbor,
  merkleProofSiblings,
  redeemerItemLeafHashModel,
 )
import Kernels.VmWitness1Model (
  buildPeaks,
  h28,
  h32,
  stateD,
 )
import Kernels.VmWitness2Model (
  DiscoverySpec (..),
  ObserverSpec (..),
  ReceiveSpec (..),
  SsSpec (..),
  emptyDiscoverySpec,
  emptyObserverSpec,
  emptyReceiveSpec,
  encodeSs28M,
  exactSsControlM,
  resetDiscoveryM,
  ssControlD,
 )
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.ScriptSourcesLate78 (
  pscriptSourcesStageEight,
  pscriptSourcesStageSeven,
  pverifyScriptSourcesStageSevenObserverSemanticsV1,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSourcesLate912 (
  predeemerDescriptorMatchesCurrentPurpose,
  pscriptSourcesStageEleven,
  pscriptSourcesStageNine,
  pscriptSourcesStageTen,
  pscriptSourcesStageTwelve,
 )
import Midgard.FaultProof.ValidationTrace.Yields (observerBoundRole, observerItemRole)
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript)
import Plutarch.Prelude
import Plutarch.Script (Script)
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  OutputDatum (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..), adaValue, emptyTx, mintingContext, rewardingContext, spendingContext)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  certPolicy,
  d2Defect,
  elseCases,
  fieldChunkAuxD,
  inlineCarriageD,
  mkRawRefIn,
  noAuxD,
  otherRef,
  ownH,
  ownRef,
  rawCarriageD,
  shapeOnlyAction,
  siblingIn,
  spendCase,
 )
import Validators.FaultProofs.ValidationTraceSsEarlyModel (sem2Params)
import Validators.FaultProofs.ValidationTraceSsLateModel (
  LateTx (..),
  descStepAuxD,
  encodeNativeFromSs,
  executionLeafHashM,
  mkDiscoverySpec,
  mkLateRejectTransition,
  mkLateSpendTx,
  mkLateTransition,
  mkLateTx,
  mkLateYieldSpendTx,
  mkLateYieldWithdrawTx,
  mkNativeHandoffTransition,
  mkStage7Spec,
  mkYieldRefIn,
  obsBoundYieldH,
  obsItemYieldH,
  purposeAuxD,
  purposeLeafHashM,
  redStepYieldH,
  redeemerBeginAuxD,
  sem3Params,
  sourceAuxD,
  sourceDescriptorLeafHashM,
 )

-- Shared test group helpers ----------------------------------------------------

trd :: (a, b, c) -> c
trd (_, _, z) = z

fst3 :: (a, b, c) -> a
fst3 (x, _, _) = x

spendValidatorGroup ::
  Ledger ->
  Text ->
  [Data] ->
  [Case] ->
  TestTree
spendValidatorGroup ledger baseTitle ps spendCases =
  testGroup
    (Text.unpack baseTitle)
    [ differentialPort ledger (baseTitle <> ".spend") spendCases
    , differentialPort ledger (baseTitle <> ".else") (elseCases ps)
    ]

yieldValidatorGroup ::
  Ledger ->
  Text ->
  [Data] ->
  [Case] ->
  TestTree
yieldValidatorGroup ledger baseTitle ps withdrawCases =
  let ref0 = TxOutRef (TxId (toBuiltin (h32 0x41))) 0
      cs = CurrencySymbol (toBuiltin (h28 0xc1))
      spendTx =
        emptyTx
          { inputs =
              [ TxInInfo
                  ref0
                  TxOut
                    { txOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin ownH))) Nothing
                    , txOutValue = adaValue 2_000_000
                    , txOutDatum = NoOutputDatum
                    , txOutReferenceScript = Nothing
                    }
              ]
          , redeemers = [(Spending ref0, Constr 0 [])]
          }
      mintTx =
        emptyTx
          { mint = [(cs, TokenName (toBuiltin ("t" :: ByteString)), 1)]
          , redeemers = [(Minting cs, Constr 0 [])]
          }
      yElse =
        [ Case "else: spending rejected" ps (spendingContext spendTx ref0) Reject
        , Case "else: minting rejected" ps (mintingContext mintTx cs) Reject
        ]
   in testGroup
        (Text.unpack baseTitle)
        [ differentialPort ledger (baseTitle <> ".withdraw") withdrawCases
        , differentialPort ledger (baseTitle <> ".else") yElse
        ]

rewardCase :: [Data] -> ByteString -> String -> Expect -> Tx -> Case
rewardCase ps yieldSh lbl ex tx =
  Case lbl ps (rewardingContext tx (ScriptCredential (ScriptHash (toBuiltin yieldSh)))) ex

evalBoolTerm :: Script -> [Data] -> Bool
evalBoolTerm script args =
  case evalScript (applyArguments script args) of
    (Right _, _, _) -> True
    _ -> False

-- Shared fixtures --------------------------------------------------------------

shA, shB, shC, shD :: ByteString
shA = h28 0x11
shB = h28 0x22
shC = h28 0x33
shD = h28 0x44

refKey0 :: ByteString
refKey0 = SF.inputItem (h32 0x91) 0

redItemSpend0, redItemMint0 :: (ByteString, Integer, Integer)
redItemSpend0 = mkRedeemerItemCbor 0 0 "\x18\x2a" 100 200
redItemMint0 = mkRedeemerItemCbor 1 0 "\x05" 300 400

mkDescStepSpecs :: Integer -> Integer -> Integer -> Integer -> (ByteString, Integer, Integer) -> (RedeemerItemSpec, RedeemerItemSpec, RedeemerItemSpec, Data)
mkDescStepSpecs idx cnt pTag pIdx (cborBs, dataOff, dataLen) =
  let totLen = toInteger (BS.length cborBs)
      comm = boundedCommitmentModel 8 idx cborBs
      s0 = mkInitItemSpec 0 idx cnt totLen comm (-1) (-1)
      s1 = s0 {riStage = 1, riPurpTag = pTag, riPtrIdx = pIdx, riDataOff = dataOff, riDataLen = dataLen}
      s2 = s1 {riStage = 3, riExMem = if pTag == 0 then 100 else 300, riExSteps = if pTag == 0 then 200 else 400}
      cp = head (snd (chunkProofsForItem 8 idx cborBs))
   in (s0, s1, s2, cp)

-- Stage 7 tests (5 validators) -------------------------------------------------

stage7Tests :: Ledger -> [TestTree]
stage7Tests ledger =
  let ltNoObs = mkLateTx 0 [] []
      lt2Obs = mkLateTx 0 [shA, shB] []
      ltBadObs = mkLateTx 0 [shB, shA] []

      -- Receive source leaves: [shB, shA] at indices 0, 1
      rcvLeaf0 = purposeLeafHashM 3 0 shB shB
      rcvLeaf1 = purposeLeafHashM 3 1 shA shA
      rcvPeaks = buildPeaks [rcvLeaf0, rcvLeaf1]
      rcvSib0 = merkleProofSiblings [rcvLeaf0, rcvLeaf1] 0
      rcvSib1 = merkleProofSiblings [rcvLeaf0, rcvLeaf1] 1
      outPeaks2 = buildPeaks [h32 0x61, h32 0x62]
      descPeaks2 = buildPeaks [h32 0x71, h32 0x72]

      base7NoObs =
        (mkStage7Spec ltNoObs)
          { ssOutCnt = 2
          , ssOutTot = 2
          , ssOutPeaks = outPeaks2
          , ssRecvScan = ReceiveSpec 2 rcvPeaks 0 "" "" descPeaks2
          }

      -- 1. stage_seven_finish_semantic_v1
      finCandPre = base7NoObs {ssOutCur = 2, ssRecvScan = ReceiveSpec 2 rcvPeaks 0 "" shA descPeaks2}
      finCandPost =
        finCandPre
          { ssOutCur = 0
          , ssPurpCnt = 1
          , ssPurpPeaks = buildPeaks [purposeLeafHashM 3 0 shA shA]
          , ssRecvScan = ReceiveSpec 2 rcvPeaks 1 shA "" descPeaks2
          }
      trFinCand = mkLateTransition ltNoObs 10 (encodeSs28M finCandPre) (encodeSs28M finCandPost)

      finSt8Pre = base7NoObs {ssOutCur = 2, ssRecvScan = ReceiveSpec 2 rcvPeaks 0 "" "" descPeaks2}
      finSt8Post =
        finSt8Pre
          { ssStage = 8
          , ssOutCur = 2
          , ssRecvScan = emptyReceiveSpec {rcvDescPeaks = descPeaks2}
          , ssObsScan = emptyObserverSpec
          , ssDiscovery = emptyDiscoverySpec
          }
      trFinSt8 = mkLateTransition ltNoObs 10 (encodeSs28M finSt8Pre) (exactSsControlM finSt8Post)

      -- With completed observer scan (2/2)
      finWithObsPre =
        (mkStage7Spec lt2Obs)
          { ssOutCur = 0
          , ssOutCnt = 0
          , ssOutTot = 0
          , ssObsScan = ObserverSpec 2 2 shB
          }
      finWithObsPost =
        finWithObsPre
          { ssStage = 8
          , ssObsScan = emptyObserverSpec
          , ssDiscovery = emptyDiscoverySpec
          }
      trFinWithObs = mkLateTransition lt2Obs 10 (encodeSs28M finWithObsPre) (exactSsControlM finWithObsPost)

      finIncompObsPre = finWithObsPre {ssObsScan = ObserverSpec 2 1 shA}
      trFinIncompObs = mkLateTransition lt2Obs 10 (encodeSs28M finIncompObsPre) (exactSsControlM finWithObsPost)

      finBadCurPre = finSt8Pre {ssOutCur = 1}
      trFinBadCur = mkLateTransition ltNoObs 10 (encodeSs28M finBadCurPre) (exactSsControlM finSt8Post)

      mkNoAuxRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]
      mkNoAuxTrail tr = Constr 1 [Constr 0 [I 0, I 0, trd tr, I 99]]

      -- 2. stage_seven_receive_semantic_v1
      rcv0Pre = base7NoObs {ssOutCur = 0, ssRecvScan = ReceiveSpec 2 rcvPeaks 0 "" "" descPeaks2}
      rcv0Post = rcv0Pre {ssOutCur = 1, ssRecvScan = ReceiveSpec 2 rcvPeaks 0 "" shB descPeaks2}
      trRcv0 = mkLateTransition ltNoObs 10 (encodeSs28M rcv0Pre) (encodeSs28M rcv0Post)
      auxRcv0 = purposeAuxD 3 0 shB shB rcvSib0
      redRcv0 = Constr 1 [Constr 0 [I 0, I 0, trd trRcv0, I 3, I 0, B shB, B shB, List (B <$> rcvSib0)]]

      -- Strictly smaller candidate shA < shB updates candidate_hash
      rcv1Pre = rcv0Post
      rcv1Post = rcv1Pre {ssOutCur = 2, ssRecvScan = ReceiveSpec 2 rcvPeaks 0 "" shA descPeaks2}
      trRcv1 = mkLateTransition ltNoObs 11 (encodeSs28M rcv1Pre) (encodeSs28M rcv1Post)
      auxRcv1 = purposeAuxD 3 1 shA shA rcvSib1
      redRcv1 = Constr 1 [Constr 0 [I 0, I 0, trd trRcv1, I 3, I 1, B shA, B shA, List (B <$> rcvSib1)]]

      -- Larger item shB does NOT replace existing candidate shA
      rcvKeepPre = base7NoObs {ssOutCur = 0, ssRecvScan = ReceiveSpec 2 rcvPeaks 0 "" shA descPeaks2}
      rcvKeepPost = rcvKeepPre {ssOutCur = 1}
      trRcvKeep = mkLateTransition ltNoObs 10 (encodeSs28M rcvKeepPre) (encodeSs28M rcvKeepPost)
      redRcvKeep = Constr 1 [Constr 0 [I 0, I 0, trd trRcvKeep, I 3, I 0, B shB, B shB, List (B <$> rcvSib0)]]

      auxRcvBadPk = purposeAuxD 2 0 shB shB rcvSib0
      redRcvBadPk = Constr 1 [Constr 0 [I 0, I 0, trd trRcv0, I 2, I 0, B shB, B shB, List (B <$> rcvSib0)]]
      auxRcvBadSib = purposeAuxD 3 0 shB shB [h32 0xff]
      redRcvBadSib = Constr 1 [Constr 0 [I 0, I 0, trd trRcv0, I 3, I 0, B shB, B shB, List [B (h32 0xff)]]]
      redRcvTrail = Constr 1 [Constr 0 [I 0, I 0, trd trRcv0, I 3, I 0, B shB, B shB, List (B <$> rcvSib0), I 99]]

      -- 3, 4, 5. Observer dispatcher + bound yield + item yield
      obs0Pre = mkStage7Spec lt2Obs
      obs0Post =
        obs0Pre
          { ssPurpCnt = 1
          , ssPurpPeaks = buildPeaks [purposeLeafHashM 2 0 shA shA]
          , ssObsScan = ObserverSpec 2 1 shA
          }
      trObs0 = mkLateTransition lt2Obs 10 (encodeSs28M obs0Pre) (encodeSs28M obs0Post)
      obs1Pre = obs0Post
      obs1Post =
        obs1Pre
          { ssPurpCnt = 2
          , ssPurpPeaks = buildPeaks [purposeLeafHashM 2 0 shA shA, purposeLeafHashM 2 1 shB shB]
          , ssObsScan = ObserverSpec 2 2 shB
          }
      trObs1 = mkLateTransition lt2Obs 11 (encodeSs28M obs1Pre) (encodeSs28M obs1Post)

      -- Out-of-order observer (shB then shA -> ObserverOrderInvalid { observer_index: 1 })
      obsBadPre =
        (mkStage7Spec ltBadObs)
          { ssPurpCnt = 1
          , ssPurpPeaks = buildPeaks [purposeLeafHashM 2 0 shB shB]
          , ssObsScan = ObserverSpec 2 1 shB
          }
      trObsBadOrder = mkLateRejectTransition ltBadObs 11 (encodeSs28M obsBadPre) (Constr 16 [I 1])

      obsCarInline = inlineCarriageD lt2Obs.ltObserversField
      obsCarRaw = rawCarriageD 0
      obsRawRef = [mkRawRefIn lt2Obs.ltObserversField]
      auxObs0 = fieldChunkAuxD 3 0 obsCarInline
      redObsDisp0 = Constr 1 [Constr 0 [I 0, I 0, trd trObs0, I 3, I 0, obsCarInline, B shA, I 2, I 0, I 1]]
      redObsDispBadCnt = Constr 1 [Constr 0 [I 0, I 0, trd trObs0, I 3, I 0, obsCarInline, B shA, I 0, I 0, I 1]]
      redObsDispBadHash = Constr 1 [Constr 0 [I 0, I 0, trd trObs0, I 3, I 0, obsCarInline, B (BS.take 27 shA), I 2, I 0, I 1]]
      redObsDispTrail = Constr 1 [Constr 0 [I 0, I 0, trd trObs0, I 3, I 0, obsCarInline, B shA, I 2, I 0, I 1, I 99]]
      obsYieldRefs = [mkYieldRefIn 0 observerItemRole obsItemYieldH, mkYieldRefIn 1 observerBoundRole obsBoundYieldH]

      obsDispHashD = B ownH
      boundYieldPs = [obsDispHashD]
      itemYieldPs = [obsDispHashD, B certPolicy]
      redObs1 = Constr 1 [Constr 0 [I 0, I 0, trd trObs1, I 3, I 1, obsCarInline, B shB, I 2, I 0, I 1]]
      redObs1Raw = Constr 1 [Constr 0 [I 0, I 0, trd trObs1, I 3, I 1, obsCarRaw, B shB, I 2, I 0, I 1]]
      redObsBadOrd = Constr 1 [Constr 0 [I 0, I 0, trd trObsBadOrder, I 3, I 1, obsCarInline, B shA, I 2, I 0, I 1]]
      redObsWrongHash = Constr 1 [Constr 0 [I 0, I 0, trd trObs0, I 3, I 0, obsCarInline, B shC, I 2, I 0, I 1]]
      redObsWrongFi = Constr 1 [Constr 0 [I 0, I 0, trd trObs0, I 4, I 0, obsCarInline, B shA, I 2, I 0, I 1]]
      redObsWrongCnt = Constr 1 [Constr 0 [I 0, I 0, trd trObs0, I 3, I 0, obsCarInline, B shA, I 3, I 0, I 1]]

      obsCandBadPre = obs0Pre {ssRecvScan = emptyReceiveSpec {rcvCand = shA}}
      trObsCandBad = mkLateTransition lt2Obs 10 (encodeSs28M obsCandBadPre) (encodeSs28M obs0Post)
      redObsCandBad = Constr 1 [Constr 0 [I 0, I 0, trd trObsCandBad, I 3, I 0, obsCarInline, B shA, I 2, I 0, I 1]]

      obsDonePre = obs1Post
      trObsDone = mkLateTransition lt2Obs 12 (encodeSs28M obsDonePre) (encodeSs28M obsDonePre)
      redObsDone = Constr 1 [Constr 0 [I 0, I 0, trd trObsDone, I 3, I 2, obsCarInline, B shB, I 2, I 0, I 1]]
   in [ spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_seven_finish_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts receive candidate emit -> cursor 0" Accept (mkLateSpendTx trFinCand noAuxD (mkNoAuxRed trFinCand) [] [])
          , spendCase sem2Params "accepts empty candidate -> stage 8 discovery" Accept (mkLateSpendTx trFinSt8 noAuxD (mkNoAuxRed trFinSt8) [] [])
          , spendCase sem2Params "accepts completed non-empty observer scan -> stage 8" Accept (mkLateSpendTx trFinWithObs noAuxD (mkNoAuxRed trFinWithObs) [] [])
          , spendCase sem2Params "rejects incomplete observer scan" Reject (mkLateSpendTx trFinIncompObs noAuxD (mkNoAuxRed trFinIncompObs) [] [])
          , spendCase sem2Params "rejects output_cursor < receive source_count" Reject (mkLateSpendTx trFinBadCur noAuxD (mkNoAuxRed trFinBadCur) [] [])
          , spendCase sem2Params "D1: trailing field on VerifyFinish" shapeOnlyAction (mkLateSpendTx trFinSt8 noAuxD (mkNoAuxTrail trFinSt8) [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx trFinSt8 noAuxD (mkNoAuxRed trFinSt8) [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_seven_receive_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts first candidate shB" Accept (mkLateSpendTx trRcv0 auxRcv0 redRcv0 [] [])
          , spendCase sem2Params "accepts smaller candidate shA < shB" Accept (mkLateSpendTx trRcv1 auxRcv1 redRcv1 [] [])
          , spendCase sem2Params "accepts larger item shB keeping shA" Accept (mkLateSpendTx trRcvKeep auxRcv0 redRcvKeep [] [])
          , spendCase sem2Params "rejects wrong purpose_kind (2 != 3)" Reject (mkLateSpendTx trRcv0 auxRcvBadPk redRcvBadPk [] [])
          , spendCase sem2Params "rejects bad Merkle siblings" Reject (mkLateSpendTx trRcv0 auxRcvBadSib redRcvBadSib [] [])
          , spendCase sem2Params "D1: trailing field on VerifyReceive" shapeOnlyAction (mkLateSpendTx trRcv0 auxRcv0 redRcvTrail [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx trRcv0 auxRcv0 redRcv0 [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_seven_observer_semantic_v1.main"
          sem3Params
          [ spendCase sem3Params "accepts valid observer dispatch with both yields" Accept (mkLateYieldSpendTx trObs0 auxObs0 redObsDisp0 [] obsYieldRefs [obsItemYieldH, obsBoundYieldH])
          , spendCase sem3Params "rejects missing bound yield withdrawal" Reject (mkLateYieldSpendTx trObs0 auxObs0 redObsDisp0 [] obsYieldRefs [obsItemYieldH])
          , spendCase sem3Params "rejects claimed_active_count == 0" Reject (mkLateYieldSpendTx trObs0 auxObs0 redObsDispBadCnt [] obsYieldRefs [obsItemYieldH, obsBoundYieldH])
          , spendCase sem3Params "rejects 27-byte claimed_observer_hash" Reject (mkLateYieldSpendTx trObs0 auxObs0 redObsDispBadHash [] obsYieldRefs [obsItemYieldH, obsBoundYieldH])
          , spendCase sem3Params "D1: trailing field on VerifyObserver" shapeOnlyAction (mkLateYieldSpendTx trObs0 auxObs0 redObsDispTrail [] obsYieldRefs [obsItemYieldH, obsBoundYieldH])
          , spendCase sem3Params "D2: same-name sibling thread refused" d2Defect (mkLateYieldSpendTx trObs0 auxObs0 redObsDisp0 [siblingIn] obsYieldRefs [obsItemYieldH, obsBoundYieldH])
          ]
      , yieldValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_seven_observer_bound_yield_v1.main"
          boundYieldPs
          [ rewardCase boundYieldPs obsBoundYieldH "accepts observer 0 append" Accept (mkLateYieldWithdrawTx obsBoundYieldH [(ownRef, ownH, fst3 trObs0, redObsDisp0)] [])
          , rewardCase boundYieldPs obsBoundYieldH "accepts observer 1 ascending" Accept (mkLateYieldWithdrawTx obsBoundYieldH [(ownRef, ownH, fst3 trObs1, redObs1)] [])
          , rewardCase boundYieldPs obsBoundYieldH "accepts out-of-order -> ObserverOrderInvalid(1)" Accept (mkLateYieldWithdrawTx obsBoundYieldH [(ownRef, ownH, fst3 trObsBadOrder, redObsBadOrd)] [])
          , rewardCase boundYieldPs obsBoundYieldH "rejects non-empty receive candidate_hash" Reject (mkLateYieldWithdrawTx obsBoundYieldH [(ownRef, ownH, fst3 trObsCandBad, redObsCandBad)] [])
          , rewardCase boundYieldPs obsBoundYieldH "rejects seen >= active_count" Reject (mkLateYieldWithdrawTx obsBoundYieldH [(ownRef, ownH, fst3 trObsDone, redObsDone)] [])
          , rewardCase boundYieldPs obsBoundYieldH "rejects duplicate dispatcher inputs" Reject (mkLateYieldWithdrawTx obsBoundYieldH [(ownRef, ownH, fst3 trObs0, redObsDisp0), (otherRef, ownH, fst3 trObs0, redObsDisp0)] [])
          , rewardCase boundYieldPs obsBoundYieldH "rejects non-dispatcher script hash" Reject (mkLateYieldWithdrawTx obsBoundYieldH [(ownRef, shD, fst3 trObs0, redObsDisp0)] [])
          ]
      , yieldValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_seven_observer_item_yield_v1.main"
          itemYieldPs
          [ rewardCase itemYieldPs obsItemYieldH "accepts inline carriage item 0" Accept (mkLateYieldWithdrawTx obsItemYieldH [(ownRef, ownH, fst3 trObs0, redObsDisp0)] [])
          , rewardCase itemYieldPs obsItemYieldH "accepts inline carriage item 1" Accept (mkLateYieldWithdrawTx obsItemYieldH [(ownRef, ownH, fst3 trObs1, redObs1)] [])
          , rewardCase itemYieldPs obsItemYieldH "accepts raw ref carriage item 1" Accept (mkLateYieldWithdrawTx obsItemYieldH [(ownRef, ownH, fst3 trObs1, redObs1Raw)] obsRawRef)
          , rewardCase itemYieldPs obsItemYieldH "rejects wrong claimed_observer_hash" Reject (mkLateYieldWithdrawTx obsItemYieldH [(ownRef, ownH, fst3 trObs0, redObsWrongHash)] [])
          , rewardCase itemYieldPs obsItemYieldH "rejects wrong field_index (4 != 3)" Reject (mkLateYieldWithdrawTx obsItemYieldH [(ownRef, ownH, fst3 trObs0, redObsWrongFi)] [])
          , rewardCase itemYieldPs obsItemYieldH "rejects wrong claimed_active_count" Reject (mkLateYieldWithdrawTx obsItemYieldH [(ownRef, ownH, fst3 trObs0, redObsWrongCnt)] [])
          , rewardCase itemYieldPs obsItemYieldH "rejects already-complete observer scan" Reject (mkLateYieldWithdrawTx obsItemYieldH [(ownRef, ownH, fst3 trObsDone, redObsDone)] [])
          ]
      ]

-- Stages 8..12 + redeemer item step yield tests (14 validators) ----------------

stage8To12Tests :: Ledger -> [TestTree]
stage8To12Tests ledger =
  let (rSpendCbor, _, _) = redItemSpend0
      (rMintCbor, _, _) = redItemMint0
      lt = mkLateTx 0 [] [rSpendCbor, rMintCbor]

      -- Two purposes: spend 0 (shA, refKey0), receive 0 (shB, shB)
      pLeaf0 = purposeLeafHashM 0 0 shA refKey0
      pLeaf1 = purposeLeafHashM 3 0 shB shB
      pPeaks = buildPeaks [pLeaf0, pLeaf1]
      pSib0 = merkleProofSiblings [pLeaf0, pLeaf1] 0
      pSib1 = merkleProofSiblings [pLeaf0, pLeaf1] 1

      -- Three sources (inline_source_count = 2, total source_count = 3):
      --   physical 0 (inline 0): Native (lang 0), hash shA
      --   physical 1 (inline 1): PlutusV3 (lang 3), hash shC
      --   physical 2 (ref 0):    MidgardV1 (lang 128), hash shB
      -- Stage 9 reference-first order: cursor 0 -> phys 2, cursor 1 -> phys 0, cursor 2 -> phys 1
      sComm0 = h32 0x81
      sComm1 = h32 0x82
      sComm2 = h32 0x83
      sLeaf0 = sourceDescriptorLeafHashM 0 (cborInt 0) 0 shA 32 sComm0
      sLeaf1 = sourceDescriptorLeafHashM 0 (cborInt 1) 3 shC 64 sComm1
      sLeaf2 = sourceDescriptorLeafHashM 1 refKey0 128 shB 48 sComm2
      sLeaves = [sLeaf0, sLeaf1, sLeaf2]
      sPeaks = buildPeaks sLeaves
      sSib0 = merkleProofSiblings sLeaves 0
      sSib1 = merkleProofSiblings sLeaves 1
      sSib2 = merkleProofSiblings sLeaves 2

      -- Two redeemers: 0 = spend 0 (tag 0, ptr 0), 1 = mint 0 (tag 1, ptr 0)
      (rs0, rs1, rs2, rCp0) = mkDescStepSpecs 0 2 0 0 redItemSpend0
      (rm0, rm1, rm2, rCp1) = mkDescStepSpecs 1 2 1 0 redItemMint0
      rLeaf0 = redeemerItemLeafHashModel 0 rs0.riTotLen rs0.riComm
      rLeaf1 = redeemerItemLeafHashModel 1 rm0.riTotLen rm0.riComm
      rPeaks = buildPeaks [rLeaf0, rLeaf1]
      rSib0 = merkleProofSiblings [rLeaf0, rLeaf1] 0

      mkBaseDiscSs st disc =
        (mkDiscoverySpec lt st disc)
          { ssSrcCnt = 3
          , ssSrcPeaks = sPeaks
          , ssInlCnt = 2
          , ssRedCnt = 2
          , ssRedTot = 2
          , ssRedPeaks = rPeaks
          , ssPurpCnt = 2
          , ssPurpPeaks = pPeaks
          }

      mkNoAuxRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]
      mkNoAuxTrail tr = Constr 1 [Constr 0 [I 0, I 0, trd tr, I 99]]

      -- 6. stage_eight_finish_semantic_v1
      execLeaf0 = executionLeafHashM 0 pLeaf0 sLeaf0 ""
      execLeaf1 = executionLeafHashM 128 pLeaf1 sLeaf2 rLeaf0
      d8Fin = emptyDiscoverySpec {dsPurpCur = 2, dsExecCnt = 2, dsExecPeaks = buildPeaks [execLeaf0, execLeaf1], dsInlBmp = 1, dsRedBmp = 1}
      st8FinPre = mkBaseDiscSs 8 d8Fin
      st8FinPost = mkBaseDiscSs 11 (resetDiscoveryM d8Fin)
      tr8Fin = mkLateTransition lt 20 (exactSsControlM st8FinPre) (exactSsControlM st8FinPost)
      tr8FinEarly = mkLateTransition lt 20 (exactSsControlM (mkBaseDiscSs 8 emptyDiscoverySpec)) (exactSsControlM st8FinPost)
      tr8FinWrongSt = mkLateTransition lt 20 (exactSsControlM (mkBaseDiscSs 9 d8Fin)) (exactSsControlM st8FinPost)

      -- 7. stage_eight_purpose_semantic_v1
      st8Purp0Pre = mkBaseDiscSs 8 emptyDiscoverySpec
      d8Purp0Next = emptyDiscoverySpec {dsCurKind = 0, dsCurIdx = 0, dsCurSh = shA, dsCurSub = refKey0}
      st8Purp0Post = mkBaseDiscSs 9 d8Purp0Next
      tr8Purp0 = mkLateTransition lt 20 (exactSsControlM st8Purp0Pre) (exactSsControlM st8Purp0Post)
      aux8Purp0 = purposeAuxD 0 0 shA refKey0 pSib0
      red8Purp0 = Constr 1 [Constr 0 [I 0, I 0, trd tr8Purp0, I 0, I 0, B shA, B refKey0, List (B <$> pSib0)]]

      d8Purp1In = emptyDiscoverySpec {dsPurpCur = 1, dsExecCnt = 1, dsExecPeaks = buildPeaks [execLeaf0], dsInlBmp = 1}
      d8Purp1Next = d8Purp1In {dsCurKind = 3, dsCurIdx = 0, dsCurSh = shB, dsCurSub = shB}
      tr8Purp1 = mkLateTransition lt 21 (exactSsControlM (mkBaseDiscSs 8 d8Purp1In)) (exactSsControlM (mkBaseDiscSs 9 d8Purp1Next))
      aux8Purp1 = purposeAuxD 3 0 shB shB pSib1
      red8Purp1 = Constr 1 [Constr 0 [I 0, I 0, trd tr8Purp1, I 3, I 0, B shB, B shB, List (B <$> pSib1)]]

      aux8BadSib = purposeAuxD 0 0 shA refKey0 [h32 0xff]
      red8BadSib = Constr 1 [Constr 0 [I 0, I 0, trd tr8Purp0, I 0, I 0, B shA, B refKey0, List [B (h32 0xff)]]]
      aux8EmptySub = purposeAuxD 0 0 shA "" pSib0
      red8EmptySub = Constr 1 [Constr 0 [I 0, I 0, trd tr8Purp0, I 0, I 0, B shA, B "", List (B <$> pSib0)]]
      red8Trail = Constr 1 [Constr 0 [I 0, I 0, trd tr8Purp0, I 0, I 0, B shA, B refKey0, List (B <$> pSib0), I 99]]

      -- 8. stage_nine_native_match_semantic_v1
      -- Inline native match at cursor 1 -> physical 0 (sLeaf0, shA, lang 0)
      d9NatPre = d8Purp0Next {dsSrcCur = 1}
      d9NatPost = resetDiscoveryM d9NatPre {dsPurpCur = 1, dsInlBmp = 1, dsExecCnt = 1, dsExecPeaks = buildPeaks [execLeaf0]}
      tr9Nat = mkLateTransition lt 22 (exactSsControlM (mkBaseDiscSs 9 d9NatPre)) (exactSsControlM (mkBaseDiscSs 8 d9NatPost))
      aux9Nat = sourceAuxD 0 0 (cborInt 0) 0 shA 32 sComm0 sSib0
      red9Nat = Constr 1 [Constr 0 [I 0, I 0, trd tr9Nat, I 0, I 0, B (cborInt 0), B shA, I 32, B sComm0, List (B <$> sSib0)]]
      red9NatTrail = Constr 1 [Constr 0 [I 0, I 0, trd tr9Nat, I 0, I 0, B (cborInt 0), B shA, I 32, B sComm0, List (B <$> sSib0), I 99]]

      -- Reference native match (single ref source at phys 0, inlCnt = 0)
      sLeafRefNat = sourceDescriptorLeafHashM 1 refKey0 0 shA 32 sComm0
      execRefNat = executionLeafHashM 0 pLeaf0 sLeafRefNat ""
      st9RefNatPre = (mkBaseDiscSs 9 d8Purp0Next) {ssSrcCnt = 1, ssInlCnt = 0, ssSrcPeaks = buildPeaks [sLeafRefNat]}
      st9RefNatPost = (mkBaseDiscSs 8 (resetDiscoveryM d8Purp0Next {dsPurpCur = 1, dsExecCnt = 1, dsExecPeaks = buildPeaks [execRefNat]})) {ssSrcCnt = 1, ssInlCnt = 0, ssSrcPeaks = buildPeaks [sLeafRefNat]}
      tr9RefNat = mkLateTransition lt 22 (exactSsControlM st9RefNatPre) (exactSsControlM st9RefNatPost)
      aux9RefNat = sourceAuxD 0 1 refKey0 0 shA 32 sComm0 []
      red9RefNat = Constr 1 [Constr 0 [I 0, I 0, trd tr9RefNat, I 0, I 1, B refKey0, B shA, I 32, B sComm0, List []]]

      -- Rejects: wrong hash / wrong physical index (cursor 0 expects phys 2, not phys 0)
      tr9NatWrongIdx = mkLateTransition lt 22 (exactSsControlM (mkBaseDiscSs 9 d8Purp0Next)) (exactSsControlM (mkBaseDiscSs 8 d9NatPost))
      red9NatWrongIdx = Constr 1 [Constr 0 [I 0, I 0, trd tr9NatWrongIdx, I 0, I 0, B (cborInt 0), B shA, I 32, B sComm0, List (B <$> sSib0)]]
      aux9NatBadHash = sourceAuxD 0 0 (cborInt 0) 0 shB 32 sComm0 sSib0
      red9NatBadHash = Constr 1 [Constr 0 [I 0, I 0, trd tr9Nat, I 0, I 0, B (cborInt 0), B shB, I 32, B sComm0, List (B <$> sSib0)]]

      -- 9. stage_nine_effectful_match_semantic_v1
      -- MidgardV1 ref match at cursor 0 -> phys 2 (sLeaf2, shB, lang 128)
      d9EffRefPre = d8Purp1Next {dsSrcCur = 0}
      d9EffRefPost = d9EffRefPre {dsSrcCur = 1, dsRedCur = 0, dsMatchSrc = 2, dsMatchLang = 128, dsMatchLeaf = sLeaf2}
      tr9EffRef = mkLateTransition lt 23 (exactSsControlM (mkBaseDiscSs 9 d9EffRefPre)) (exactSsControlM (mkBaseDiscSs 10 d9EffRefPost))
      aux9EffRef = sourceAuxD 2 1 refKey0 128 shB 48 sComm2 sSib2
      red9EffRef = Constr 1 [Constr 0 [I 0, I 0, trd tr9EffRef, I 2, I 1, B refKey0, I 128, B shB, I 48, B sComm2, List (B <$> sSib2)]]

      -- PlutusV3 inline match at cursor 2 -> phys 1 (sLeaf1, shC, lang 3)
      d9EffInlPre = emptyDiscoverySpec {dsCurKind = 0, dsCurIdx = 0, dsCurSh = shC, dsCurSub = refKey0, dsSrcCur = 2}
      d9EffInlPost = d9EffInlPre {dsSrcCur = 3, dsRedCur = 0, dsMatchSrc = 1, dsMatchLang = 3, dsMatchLeaf = sLeaf1, dsInlBmp = 2}
      tr9EffInl = mkLateTransition lt 23 (exactSsControlM (mkBaseDiscSs 9 d9EffInlPre)) (exactSsControlM (mkBaseDiscSs 10 d9EffInlPost))
      aux9EffInl = sourceAuxD 1 0 (cborInt 1) 3 shC 64 sComm1 sSib1
      red9EffInl = Constr 1 [Constr 0 [I 0, I 0, trd tr9EffInl, I 1, I 0, B (cborInt 1), I 3, B shC, I 64, B sComm1, List (B <$> sSib1)]]
      red9EffTrail = Constr 1 [Constr 0 [I 0, I 0, trd tr9EffInl, I 1, I 0, B (cborInt 1), I 3, B shC, I 64, B sComm1, List (B <$> sSib1), I 99]]

      -- Rejects: lang 0 (native) on effectful match / mismatched hash
      aux9EffNatLang = sourceAuxD 0 0 (cborInt 0) 0 shA 32 sComm0 sSib0
      red9EffNatLang = Constr 1 [Constr 0 [I 0, I 0, trd tr9EffRef, I 0, I 0, B (cborInt 0), I 0, B shA, I 32, B sComm0, List (B <$> sSib0)]]
      aux9EffBadSh = sourceAuxD 2 1 refKey0 128 shD 48 sComm2 sSib2
      red9EffBadSh = Constr 1 [Constr 0 [I 0, I 0, trd tr9EffRef, I 2, I 1, B refKey0, I 128, B shD, I 48, B sComm2, List (B <$> sSib2)]]

      -- 10. stage_nine_mismatch_semantic_v1
      -- Cursor 0 -> phys 2 (shB /= shA) -> cursor 1
      d9MisPre = d8Purp0Next {dsSrcCur = 0}
      d9MisPost = d9MisPre {dsSrcCur = 1}
      tr9Mis = mkLateTransition lt 22 (exactSsControlM (mkBaseDiscSs 9 d9MisPre)) (exactSsControlM (mkBaseDiscSs 9 d9MisPost))
      aux9Mis = sourceAuxD 2 1 refKey0 128 shB 48 sComm2 sSib2
      red9Mis = Constr 1 [Constr 0 [I 0, I 0, trd tr9Mis, I 2, I 1, B refKey0, I 128, B shB, I 48, B sComm2, List (B <$> sSib2)]]
      red9MisTrail = Constr 1 [Constr 0 [I 0, I 0, trd tr9Mis, I 2, I 1, B refKey0, I 128, B shB, I 48, B sComm2, List (B <$> sSib2), I 99]]
      -- Reject when hash actually matches (d9NatPre expects shA and phys 0 has shA)
      tr9MisEq = mkLateTransition lt 22 (exactSsControlM (mkBaseDiscSs 9 d9NatPre)) (exactSsControlM (mkBaseDiscSs 9 d9NatPre {dsSrcCur = 2}))
      red9MisEq = Constr 1 [Constr 0 [I 0, I 0, trd tr9MisEq, I 0, I 0, B (cborInt 0), I 0, B shA, I 32, B sComm0, List (B <$> sSib0)]]
      aux9MisBadSib = sourceAuxD 2 1 refKey0 128 shB 48 sComm2 [h32 0xff]
      red9MisBadSib = Constr 1 [Constr 0 [I 0, I 0, trd tr9Mis, I 2, I 1, B refKey0, I 128, B shB, I 48, B sComm2, List [B (h32 0xff)]]]

      -- 11. stage_nine_missing_semantic_v1
      d9MissPre = d8Purp0Next {dsSrcCur = 3}
      tr9Miss = mkLateRejectTransition lt 24 (exactSsControlM (mkBaseDiscSs 9 d9MissPre)) (Constr 31 [I 0, I 0])
      tr9MissEarly = mkLateRejectTransition lt 24 (exactSsControlM (mkBaseDiscSs 9 d9MisPre)) (Constr 31 [I 0, I 0])
      tr9MissBadCoord = mkLateRejectTransition lt 24 (exactSsControlM (mkBaseDiscSs 9 d9MissPre)) (Constr 31 [I 0, I 1])

      -- 12, 13, 14. Stage 10 (match, mismatch [2 arms], missing)
      -- Setup: current purpose = spend 0 (kind 0, idx 0), matched source = sLeaf1 (lang 3)
      d10Base = emptyDiscoverySpec {dsCurKind = 0, dsCurIdx = 0, dsCurSh = shA, dsCurSub = refKey0, dsSrcCur = 2, dsMatchSrc = 1, dsMatchLang = 3, dsMatchLeaf = sLeaf1}
      redStepYieldRef = [mkYieldRefIn 0 "V1VtSsRedeemerItemStepYield" redStepYieldH]

      -- Stage 10 Match: claim takes rs1 -> rs2 (terminal, tag 0, ptr 0 matches spend 0!)
      d10MatchPre = d10Base {dsRedCur = 0, dsRedHash = hashItemControlModel rs1}
      execMatch = executionLeafHashM 3 pLeaf0 sLeaf1 rLeaf0
      d10MatchPost = resetDiscoveryM d10MatchPre {dsPurpCur = 1, dsRedBmp = 1, dsExecCnt = 1, dsExecPeaks = buildPeaks [execMatch]}
      tr10Match = mkLateTransition lt 25 (exactSsControlM (mkBaseDiscSs 10 d10MatchPre)) (exactSsControlM (mkBaseDiscSs 8 d10MatchPost))
      claimSpendTail = descStepClaimD rs1 True rCp0 Nothing rs2
      auxSpendTail = descStepAuxD rs1 True rCp0 Nothing
      red10Match = Constr 1 [Constr 0 [I 0, I 0, trd tr10Match, claimSpendTail, I 0]]
      red10MatchTrail = Constr 1 [Constr 0 [I 0, I 0, trd tr10Match, claimSpendTail, I 0, I 99]]

      -- Stage 10 Match rejects: non-terminal claim / non-matching pointer (mint 0)
      claimSpendHdr = descStepClaimD rs0 False rCp0 Nothing rs1
      auxSpendHdr = descStepAuxD rs0 False rCp0 Nothing
      red10MatchNonTerm = Constr 1 [Constr 0 [I 0, I 0, trd tr10Match, claimSpendHdr, I 0]]
      claimMintTail = descStepClaimD rm1 True rCp1 Nothing rm2
      auxMintTail = descStepAuxD rm1 True rCp1 Nothing
      d10MintPre = d10Base {dsRedCur = 1, dsRedHash = hashItemControlModel rm1}
      tr10MatchWrongPtr = mkLateTransition lt 25 (exactSsControlM (mkBaseDiscSs 10 d10MintPre)) (exactSsControlM (mkBaseDiscSs 8 d10MatchPost))
      red10MatchWrongPtr = Constr 1 [Constr 0 [I 0, I 0, trd tr10MatchWrongPtr, claimMintTail, I 0]]

      -- Stage 10 Mismatch:
      -- Arm 1 (VerifyRedeemerScanBegin): redHash "" -> hash(rs0)
      d10BeginPre = d10Base {dsRedCur = 0, dsRedHash = ""}
      d10BeginPost = d10BeginPre {dsRedHash = hashItemControlModel rs0}
      tr10Begin = mkLateTransition lt 25 (exactSsControlM (mkBaseDiscSs 10 d10BeginPre)) (exactSsControlM (mkBaseDiscSs 10 d10BeginPost))
      aux10Begin = redeemerBeginAuxD 0 2 rs0.riTotLen rs0.riComm rSib0
      red10Begin = Constr 1 [Constr 1 [I 0, I 0, trd tr10Begin, I 0, I 2, I rs0.riTotLen, B rs0.riComm, List (B <$> rSib0)]]
      red10BeginTrail = Constr 1 [Constr 1 [I 0, I 0, trd tr10Begin, I 0, I 2, I rs0.riTotLen, B rs0.riComm, List (B <$> rSib0), I 99]]
      -- Arm 1 reject: non-empty redHash
      tr10BeginNonEmpty = mkLateTransition lt 25 (exactSsControlM (mkBaseDiscSs 10 d10BeginPost)) (exactSsControlM (mkBaseDiscSs 10 d10BeginPost))
      red10BeginNonEmpty = Constr 1 [Constr 1 [I 0, I 0, trd tr10BeginNonEmpty, I 0, I 2, I rs0.riTotLen, B rs0.riComm, List (B <$> rSib0)]]

      -- Arm 0 intermediate (header -> tail): hash(rs0) -> hash(rs1)
      d10MidPre = d10BeginPost
      d10MidPost = d10MidPre {dsRedHash = hashItemControlModel rs1}
      tr10Mid = mkLateTransition lt 26 (exactSsControlM (mkBaseDiscSs 10 d10MidPre)) (exactSsControlM (mkBaseDiscSs 10 d10MidPost))
      red10Mid = Constr 1 [Constr 0 [I 0, I 0, trd tr10Mid, claimSpendHdr, I 0]]

      -- Arm 0 terminal non-matching (rm1 -> rm2, mint 0 != spend 0): cursor 1 -> 2, hash ""
      d10TermMisPost = d10MintPre {dsRedCur = 2, dsRedHash = ""}
      tr10TermMis = mkLateTransition lt 26 (exactSsControlM (mkBaseDiscSs 10 d10MintPre)) (exactSsControlM (mkBaseDiscSs 10 d10TermMisPost))
      red10TermMis = Constr 1 [Constr 0 [I 0, I 0, trd tr10TermMis, claimMintTail, I 0]]

      -- Arm 0 reject when terminal MATCHES current purpose
      d10MatchAsMisPost = d10MatchPre {dsRedCur = 1, dsRedHash = ""}
      tr10MatchAsMis = mkLateTransition lt 26 (exactSsControlM (mkBaseDiscSs 10 d10MatchPre)) (exactSsControlM (mkBaseDiscSs 10 d10MatchAsMisPost))
      red10MatchAsMis = Constr 1 [Constr 0 [I 0, I 0, trd tr10MatchAsMis, claimSpendTail, I 0]]
      redCancel = Constr 0 [I 0, I 0]

      -- Stage 10 Missing
      d10MissPre = d10Base {dsRedCur = 2, dsRedHash = ""}
      tr10Miss = mkLateRejectTransition lt 27 (exactSsControlM (mkBaseDiscSs 10 d10MissPre)) (Constr 32 [I 0, I 0])
      tr10MissEarly = mkLateRejectTransition lt 27 (exactSsControlM (mkBaseDiscSs 10 d10BeginPre)) (Constr 32 [I 0, I 0])

      -- 15, 16. Stage 11 (finish, source)
      d11Base = emptyDiscoverySpec {dsPurpCur = 2, dsExecCnt = 2, dsExecPeaks = buildPeaks [execLeaf0, execLeaf1], dsInlBmp = 1, dsRedBmp = 1}
      d11FinPre = d11Base {dsSrcCur = 3}
      d11FinPost = d11FinPre {dsRedCur = 0}
      tr11Fin = mkLateTransition lt 30 (exactSsControlM (mkBaseDiscSs 11 d11FinPre)) (exactSsControlM (mkBaseDiscSs 12 d11FinPost))
      tr11FinEarly = mkLateTransition lt 30 (exactSsControlM (mkBaseDiscSs 11 d11Base)) (exactSsControlM (mkBaseDiscSs 12 d11FinPost))

      -- Source 0 (inline 0, bit 0 SET in dsInlBmp=1) -> advances cursor 0 -> 1
      d11Src0Pre = d11Base {dsSrcCur = 0}
      d11Src0Post = d11Base {dsSrcCur = 1}
      tr11Src0 = mkLateTransition lt 30 (exactSsControlM (mkBaseDiscSs 11 d11Src0Pre)) (exactSsControlM (mkBaseDiscSs 11 d11Src0Post))
      aux11Src0 = sourceAuxD 0 0 (cborInt 0) 0 shA 32 sComm0 sSib0
      red11Src0 = Constr 1 [Constr 0 [I 0, I 0, trd tr11Src0, I 0, I 0, B (cborInt 0), I 0, B shA, I 32, B sComm0, List (B <$> sSib0)]]
      red11Src0Trail = Constr 1 [Constr 0 [I 0, I 0, trd tr11Src0, I 0, I 0, B (cborInt 0), I 0, B shA, I 32, B sComm0, List (B <$> sSib0), I 99]]

      -- Source 1 (inline 1, bit 1 NOT set in dsInlBmp=1) -> UnusedScriptWitness { script_index: 1 }
      d11Src1Pre = d11Base {dsSrcCur = 1}
      tr11Src1Unused = mkLateRejectTransition lt 31 (exactSsControlM (mkBaseDiscSs 11 d11Src1Pre)) (Constr 33 [I 1])
      aux11Src1 = sourceAuxD 1 0 (cborInt 1) 3 shC 64 sComm1 sSib1
      red11Src1Unused = Constr 1 [Constr 0 [I 0, I 0, trd tr11Src1Unused, I 1, I 0, B (cborInt 1), I 3, B shC, I 64, B sComm1, List (B <$> sSib1)]]

      -- Source 2 (ref 0, bit 2 NOT set) -> advances cursor 2 -> 3 (ref sources are never unused)
      d11Src2Pre = d11Base {dsSrcCur = 2}
      d11Src2Post = d11Base {dsSrcCur = 3}
      tr11Src2 = mkLateTransition lt 32 (exactSsControlM (mkBaseDiscSs 11 d11Src2Pre)) (exactSsControlM (mkBaseDiscSs 11 d11Src2Post))
      aux11Src2 = sourceAuxD 2 1 refKey0 128 shB 48 sComm2 sSib2
      red11Src2 = Constr 1 [Constr 0 [I 0, I 0, trd tr11Src2, I 2, I 1, B refKey0, I 128, B shB, I 48, B sComm2, List (B <$> sSib2)]]

      -- Reject wrong source_index (passing phys 2 when cursor is 0)
      red11BadIdx = Constr 1 [Constr 0 [I 0, I 0, trd tr11Src0, I 2, I 1, B refKey0, I 128, B shB, I 48, B sComm2, List (B <$> sSib2)]]

      -- 17, 18. Stage 12 (finish, redeemer [2 arms])
      d12Base = d11Base {dsSrcCur = 3, dsRedCur = 0, dsRedBmp = 1}
      st12FinPre = mkBaseDiscSs 12 (d12Base {dsRedCur = 2})
      nativeCbor = encodeNativeFromSs st12FinPre
      tr12Fin = mkNativeHandoffTransition lt 40 (exactSsControlM st12FinPre) nativeCbor
      tr12FinEarly = mkNativeHandoffTransition lt 40 (exactSsControlM (mkBaseDiscSs 12 d12Base)) nativeCbor
      tr12FinWrongPhase = mkLateTransition lt 40 (exactSsControlM st12FinPre) nativeCbor

      -- Stage 12 Redeemer Arm 1 (Begin): cursor 0, hash "" -> hash(rs0)
      d12BeginPost = d12Base {dsRedHash = hashItemControlModel rs0}
      tr12Begin = mkLateTransition lt 35 (exactSsControlM (mkBaseDiscSs 12 d12Base)) (exactSsControlM (mkBaseDiscSs 12 d12BeginPost))
      red12Begin = Constr 1 [Constr 1 [I 0, I 0, trd tr12Begin, I 0, I 2, I rs0.riTotLen, B rs0.riComm, List (B <$> rSib0)]]
      red12BeginTrail = Constr 1 [Constr 1 [I 0, I 0, trd tr12Begin, I 0, I 2, I rs0.riTotLen, B rs0.riComm, List (B <$> rSib0), I 99]]
      aux12BadSib = redeemerBeginAuxD 0 2 rs0.riTotLen rs0.riComm [h32 0xff]
      red12BadSib = Constr 1 [Constr 1 [I 0, I 0, trd tr12Begin, I 0, I 2, I rs0.riTotLen, B rs0.riComm, List [B (h32 0xff)]]]

      -- Stage 12 Redeemer Arm 0 intermediate (header -> tail): hash(rs0) -> hash(rs1)
      d12MidPost = d12Base {dsRedHash = hashItemControlModel rs1}
      tr12Mid = mkLateTransition lt 36 (exactSsControlM (mkBaseDiscSs 12 d12BeginPost)) (exactSsControlM (mkBaseDiscSs 12 d12MidPost))
      red12Mid = Constr 1 [Constr 0 [I 0, I 0, trd tr12Mid, claimSpendHdr, I 0]]

      -- Stage 12 Redeemer Arm 0 terminal USED (idx 0, bit 0 SET in dsRedBmp=1): cursor 0 -> 1, hash ""
      d12UsedPost = d12Base {dsRedCur = 1, dsRedHash = ""}
      tr12Used = mkLateTransition lt 37 (exactSsControlM (mkBaseDiscSs 12 d12MidPost)) (exactSsControlM (mkBaseDiscSs 12 d12UsedPost))
      red12Used = Constr 1 [Constr 0 [I 0, I 0, trd tr12Used, claimSpendTail, I 0]]

      -- Stage 12 Redeemer Arm 0 terminal UNUSED (idx 1, bit 1 NOT set in dsRedBmp=1) -> UnusedRedeemer(1)
      d12UnusedPre = d12Base {dsRedCur = 1, dsRedHash = hashItemControlModel rm1}
      tr12Unused = mkLateRejectTransition lt 38 (exactSsControlM (mkBaseDiscSs 12 d12UnusedPre)) (Constr 34 [I 1])
      red12Unused = Constr 1 [Constr 0 [I 0, I 0, trd tr12Unused, claimMintTail, I 0]]

      -- 19. script_sources_redeemer_item_step_yield_v1
      redYieldPs = [List [B ownH]]
      claimBadNext = descStepClaimD rs1 True rCp0 Nothing (rs2 {riExSteps = 999})
      redYieldBadNext = Constr 1 [Constr 0 [I 0, I 0, trd tr10Match, claimBadNext, I 0]]
      redYieldBadHash = Constr 1 [Constr 0 [I 0, I 0, trd tr10Mid, claimSpendTail, I 0]]
      redYieldBadStage = Constr 1 [Constr 0 [I 0, I 0, trd tr9Mis, claimSpendHdr, I 0]]
   in [ spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_eight_finish_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts purpose_cursor == purpose_count -> stage 11" Accept (mkLateSpendTx tr8Fin noAuxD (mkNoAuxRed tr8Fin) [] [])
          , spendCase sem2Params "rejects purpose_cursor < purpose_count" Reject (mkLateSpendTx tr8FinEarly noAuxD (mkNoAuxRed tr8FinEarly) [] [])
          , spendCase sem2Params "rejects wrong stage (stage 9)" Reject (mkLateSpendTx tr8FinWrongSt noAuxD (mkNoAuxRed tr8FinWrongSt) [] [])
          , spendCase sem2Params "D1: trailing field on VerifyFinish" shapeOnlyAction (mkLateSpendTx tr8Fin noAuxD (mkNoAuxTrail tr8Fin) [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr8Fin noAuxD (mkNoAuxRed tr8Fin) [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_eight_purpose_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts spend purpose (kind 0) -> stage 9" Accept (mkLateSpendTx tr8Purp0 aux8Purp0 red8Purp0 [] [])
          , spendCase sem2Params "accepts receive purpose (kind 3) -> stage 9" Accept (mkLateSpendTx tr8Purp1 aux8Purp1 red8Purp1 [] [])
          , spendCase sem2Params "rejects bad Merkle siblings" Reject (mkLateSpendTx tr8Purp0 aux8BadSib red8BadSib [] [])
          , spendCase sem2Params "rejects empty subject" Reject (mkLateSpendTx tr8Purp0 aux8EmptySub red8EmptySub [] [])
          , spendCase sem2Params "D1: trailing field on VerifyPurpose" shapeOnlyAction (mkLateSpendTx tr8Purp0 aux8Purp0 red8Trail [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr8Purp0 aux8Purp0 red8Purp0 [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_nine_native_match_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts inline native match -> stage 8 + bitmap bit" Accept (mkLateSpendTx tr9Nat aux9Nat red9Nat [] [])
          , spendCase sem2Params "accepts reference native match -> stage 8" Accept (mkLateSpendTx tr9RefNat aux9RefNat red9RefNat [] [])
          , spendCase sem2Params "rejects wrong physical source_index" Reject (mkLateSpendTx tr9NatWrongIdx aux9Nat red9NatWrongIdx [] [])
          , spendCase sem2Params "rejects mismatched script_hash" Reject (mkLateSpendTx tr9Nat aux9NatBadHash red9NatBadHash [] [])
          , spendCase sem2Params "D1: trailing field on VerifyNativeMatch" shapeOnlyAction (mkLateSpendTx tr9Nat aux9Nat red9NatTrail [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr9Nat aux9Nat red9Nat [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_nine_effectful_match_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts MidgardV1 reference match -> stage 10" Accept (mkLateSpendTx tr9EffRef aux9EffRef red9EffRef [] [])
          , spendCase sem2Params "accepts PlutusV3 inline match -> stage 10 + bitmap bit" Accept (mkLateSpendTx tr9EffInl aux9EffInl red9EffInl [] [])
          , spendCase sem2Params "rejects Native language tag (0)" Reject (mkLateSpendTx tr9EffRef aux9EffNatLang red9EffNatLang [] [])
          , spendCase sem2Params "rejects mismatched script_hash" Reject (mkLateSpendTx tr9EffRef aux9EffBadSh red9EffBadSh [] [])
          , spendCase sem2Params "D1: trailing field on VerifyEffectfulMatch" shapeOnlyAction (mkLateSpendTx tr9EffInl aux9EffInl red9EffTrail [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr9EffInl aux9EffInl red9EffInl [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_nine_mismatch_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts source hash mismatch -> cursor + 1" Accept (mkLateSpendTx tr9Mis aux9Mis red9Mis [] [])
          , spendCase sem2Params "rejects when script_hash matches current" Reject (mkLateSpendTx tr9MisEq aux9Nat red9MisEq [] [])
          , spendCase sem2Params "rejects bad source Merkle siblings" Reject (mkLateSpendTx tr9Mis aux9MisBadSib red9MisBadSib [] [])
          , spendCase sem2Params "D1: trailing field on VerifyMismatch" shapeOnlyAction (mkLateSpendTx tr9Mis aux9Mis red9MisTrail [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr9Mis aux9Mis red9Mis [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_nine_missing_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts source_cursor == source_count -> ScriptSourceMissing(0,0)" Accept (mkLateSpendTx tr9Miss noAuxD (mkNoAuxRed tr9Miss) [] [])
          , spendCase sem2Params "rejects source_cursor < source_count" Reject (mkLateSpendTx tr9MissEarly noAuxD (mkNoAuxRed tr9MissEarly) [] [])
          , spendCase sem2Params "rejects wrong rejection reason coordinate" Reject (mkLateSpendTx tr9MissBadCoord noAuxD (mkNoAuxRed tr9MissBadCoord) [] [])
          , spendCase sem2Params "D1: trailing field on VerifyMissing" shapeOnlyAction (mkLateSpendTx tr9Miss noAuxD (mkNoAuxTrail tr9Miss) [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr9Miss noAuxD (mkNoAuxRed tr9Miss) [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_ten_match_semantic_v1.main"
          sem3Params
          [ spendCase sem3Params "accepts terminal matching redeemer -> stage 8" Accept (mkLateYieldSpendTx tr10Match auxSpendTail red10Match [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "rejects missing redeemer step yield withdrawal" Reject (mkLateYieldSpendTx tr10Match auxSpendTail red10Match [] redStepYieldRef [])
          , spendCase sem3Params "rejects non-terminal claimed_next" Reject (mkLateYieldSpendTx tr10Match auxSpendHdr red10MatchNonTerm [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "rejects non-matching purpose pointer" Reject (mkLateYieldSpendTx tr10MatchWrongPtr auxMintTail red10MatchWrongPtr [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "D1: trailing field on VerifyRedeemerItemStep" shapeOnlyAction (mkLateYieldSpendTx tr10Match auxSpendTail red10MatchTrail [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "D2: same-name sibling thread refused" d2Defect (mkLateYieldSpendTx tr10Match auxSpendTail red10Match [siblingIn] redStepYieldRef [redStepYieldH])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_ten_mismatch_semantic_v1.main"
          sem3Params
          [ spendCase sem3Params "accepts VerifyRedeemerScanBegin -> sets initial control hash" Accept (mkLateSpendTx tr10Begin aux10Begin red10Begin [] [])
          , spendCase sem3Params "accepts intermediate header->tail step -> updates hash" Accept (mkLateYieldSpendTx tr10Mid auxSpendHdr red10Mid [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "accepts terminal non-matching redeemer -> cursor + 1" Accept (mkLateYieldSpendTx tr10TermMis auxMintTail red10TermMis [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "rejects terminal matching redeemer on mismatch validator" Reject (mkLateYieldSpendTx tr10MatchAsMis auxSpendTail red10MatchAsMis [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "rejects step arm missing yield withdrawal" Reject (mkLateYieldSpendTx tr10Mid auxSpendHdr red10Mid [] redStepYieldRef [])
          , spendCase sem3Params "rejects begin arm when hash already set" Reject (mkLateSpendTx tr10BeginNonEmpty aux10Begin red10BeginNonEmpty [] [])
          , spendCase sem3Params "rejects Cancel redeemer" Reject (mkLateSpendTx tr10Begin aux10Begin redCancel [] [])
          , spendCase sem3Params "D1: trailing field on VerifyRedeemerScanBegin" shapeOnlyAction (mkLateSpendTx tr10Begin aux10Begin red10BeginTrail [] [])
          , spendCase sem3Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr10Begin aux10Begin red10Begin [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_ten_missing_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts redeemer_cursor == redeemer_count -> RedeemerMissing(0,0)" Accept (mkLateSpendTx tr10Miss noAuxD (mkNoAuxRed tr10Miss) [] [])
          , spendCase sem2Params "rejects redeemer_cursor < redeemer_count" Reject (mkLateSpendTx tr10MissEarly noAuxD (mkNoAuxRed tr10MissEarly) [] [])
          , spendCase sem2Params "D1: trailing field on VerifyMissing" shapeOnlyAction (mkLateSpendTx tr10Miss noAuxD (mkNoAuxTrail tr10Miss) [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr10Miss noAuxD (mkNoAuxRed tr10Miss) [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_eleven_finish_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts source_cursor == source_count -> stage 12" Accept (mkLateSpendTx tr11Fin noAuxD (mkNoAuxRed tr11Fin) [] [])
          , spendCase sem2Params "rejects source_cursor < source_count" Reject (mkLateSpendTx tr11FinEarly noAuxD (mkNoAuxRed tr11FinEarly) [] [])
          , spendCase sem2Params "D1: trailing field on VerifyFinish" shapeOnlyAction (mkLateSpendTx tr11Fin noAuxD (mkNoAuxTrail tr11Fin) [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr11Fin noAuxD (mkNoAuxRed tr11Fin) [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_eleven_source_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts used inline source -> cursor + 1" Accept (mkLateSpendTx tr11Src0 aux11Src0 red11Src0 [] [])
          , spendCase sem2Params "accepts unused inline source -> UnusedScriptWitness(1)" Accept (mkLateSpendTx tr11Src1Unused aux11Src1 red11Src1Unused [] [])
          , spendCase sem2Params "accepts reference source (origin 1) -> cursor + 1" Accept (mkLateSpendTx tr11Src2 aux11Src2 red11Src2 [] [])
          , spendCase sem2Params "rejects wrong source_index (!= cursor)" Reject (mkLateSpendTx tr11Src0 aux11Src2 red11BadIdx [] [])
          , spendCase sem2Params "D1: trailing field on VerifySource" shapeOnlyAction (mkLateSpendTx tr11Src0 aux11Src0 red11Src0Trail [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr11Src0 aux11Src0 red11Src0 [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_twelve_finish_semantic_v1.main"
          sem2Params
          [ spendCase sem2Params "accepts redeemer_cursor == redeemer_count -> NativeScripts" Accept (mkLateSpendTx tr12Fin noAuxD (mkNoAuxRed tr12Fin) [] [])
          , spendCase sem2Params "rejects redeemer_cursor < redeemer_count" Reject (mkLateSpendTx tr12FinEarly noAuxD (mkNoAuxRed tr12FinEarly) [] [])
          , spendCase sem2Params "rejects wrong successor phase" Reject (mkLateSpendTx tr12FinWrongPhase noAuxD (mkNoAuxRed tr12FinWrongPhase) [] [])
          , spendCase sem2Params "D1: trailing field on VerifyFinish" shapeOnlyAction (mkLateSpendTx tr12Fin noAuxD (mkNoAuxTrail tr12Fin) [] [])
          , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr12Fin noAuxD (mkNoAuxRed tr12Fin) [siblingIn] [])
          ]
      , spendValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_stage_twelve_redeemer_semantic_v1.main"
          sem3Params
          [ spendCase sem3Params "accepts VerifyRedeemerScanBegin -> sets initial control hash" Accept (mkLateSpendTx tr12Begin aux10Begin red12Begin [] [])
          , spendCase sem3Params "accepts intermediate header->tail step -> updates hash" Accept (mkLateYieldSpendTx tr12Mid auxSpendHdr red12Mid [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "accepts terminal used redeemer -> cursor + 1" Accept (mkLateYieldSpendTx tr12Used auxSpendTail red12Used [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "accepts terminal unused redeemer -> UnusedRedeemer(1)" Accept (mkLateYieldSpendTx tr12Unused auxMintTail red12Unused [] redStepYieldRef [redStepYieldH])
          , spendCase sem3Params "rejects step arm missing yield withdrawal" Reject (mkLateYieldSpendTx tr12Mid auxSpendHdr red12Mid [] redStepYieldRef [])
          , spendCase sem3Params "rejects begin arm bad Merkle siblings" Reject (mkLateSpendTx tr12Begin aux12BadSib red12BadSib [] [])
          , spendCase sem3Params "rejects Cancel redeemer" Reject (mkLateSpendTx tr12Begin aux10Begin redCancel [] [])
          , spendCase sem3Params "D1: trailing field on VerifyRedeemerScanBegin" shapeOnlyAction (mkLateSpendTx tr12Begin aux10Begin red12BeginTrail [] [])
          , spendCase sem3Params "D2: same-name sibling thread refused" d2Defect (mkLateSpendTx tr12Begin aux10Begin red12Begin [siblingIn] [])
          ]
      , yieldValidatorGroup
          ledger
          "fraud_proofs/validation_trace/script_sources_redeemer_item_step_yield_v1.main"
          redYieldPs
          [ rewardCase redYieldPs redStepYieldH "accepts stage-10 header->tail descriptor step" Accept (mkLateYieldWithdrawTx redStepYieldH [(ownRef, ownH, fst3 tr10Mid, red10Mid)] [])
          , rewardCase redYieldPs redStepYieldH "accepts stage-10 tail->terminal descriptor step" Accept (mkLateYieldWithdrawTx redStepYieldH [(ownRef, ownH, fst3 tr10Match, red10Match)] [])
          , rewardCase redYieldPs redStepYieldH "accepts stage-12 header->tail descriptor step" Accept (mkLateYieldWithdrawTx redStepYieldH [(ownRef, ownH, fst3 tr12Mid, red12Mid)] [])
          , rewardCase redYieldPs redStepYieldH "accepts stage-12 tail->terminal descriptor step" Accept (mkLateYieldWithdrawTx redStepYieldH [(ownRef, ownH, fst3 tr12Used, red12Used)] [])
          , rewardCase redYieldPs redStepYieldH "rejects mutated claimed_next ex_steps" Reject (mkLateYieldWithdrawTx redStepYieldH [(ownRef, ownH, fst3 tr10Match, redYieldBadNext)] [])
          , rewardCase redYieldPs redStepYieldH "rejects control hash mismatch" Reject (mkLateYieldWithdrawTx redStepYieldH [(ownRef, ownH, fst3 tr10Mid, redYieldBadHash)] [])
          , rewardCase redYieldPs redStepYieldH "rejects wrong stage (stage 9)" Reject (mkLateYieldWithdrawTx redStepYieldH [(ownRef, ownH, fst3 tr9Mis, redYieldBadStage)] [])
          , rewardCase redYieldPs redStepYieldH "rejects duplicate dispatcher inputs" Reject (mkLateYieldWithdrawTx redStepYieldH [(ownRef, ownH, fst3 tr10Mid, red10Mid), (otherRef, ownH, fst3 tr10Mid, red10Mid)] [])
          , rewardCase redYieldPs redStepYieldH "rejects non-dispatcher script hash" Reject (mkLateYieldWithdrawTx redStepYieldH [(ownRef, shD, fst3 tr10Mid, red10Mid)] [])
          ]
      ]

-- Direct checks of monolithic library exports ----------------------------------

libraryExportTests :: TestTree
libraryExportTests =
  let lt2Obs = mkLateTx 0 [shA, shB] []
      obs0Pre = mkStage7Spec lt2Obs
      obs0Post =
        obs0Pre
          { ssPurpCnt = 1
          , ssPurpPeaks = buildPeaks [purposeLeafHashM 2 0 shA shA]
          , ssObsScan = ObserverSpec 2 1 shA
          }
      trObs0 = mkLateTransition lt2Obs 10 (encodeSs28M obs0Pre) (encodeSs28M obs0Post)
      carObs = inlineCarriageD lt2Obs.ltObserversField
      auxObs0 = fieldChunkAuxD 3 0 carObs

      (rSpendCbor, _, _) = redItemSpend0
      lt = mkLateTx 0 [] [rSpendCbor]
      pLeaf0 = purposeLeafHashM 0 0 shA refKey0
      pPeaks = buildPeaks [pLeaf0]
      sComm0 = h32 0x81
      sLeaf0 = sourceDescriptorLeafHashM 0 (cborInt 0) 0 shA 32 sComm0
      sPeaks = buildPeaks [sLeaf0]
      (rs0, rs1, rs2, rCp0) = mkDescStepSpecs 0 1 0 0 redItemSpend0
      rLeaf0 = redeemerItemLeafHashModel 0 rs0.riTotLen rs0.riComm
      rPeaks = buildPeaks [rLeaf0]
      mkSs st disc =
        (mkDiscoverySpec lt st disc)
          { ssSrcCnt = 1
          , ssSrcPeaks = sPeaks
          , ssInlCnt = 1
          , ssRedCnt = 1
          , ssRedTot = 1
          , ssRedPeaks = rPeaks
          , ssPurpCnt = 1
          , ssPurpPeaks = pPeaks
          }
      d8Fin = emptyDiscoverySpec {dsPurpCur = 1, dsExecCnt = 1, dsExecPeaks = buildPeaks [executionLeafHashM 0 pLeaf0 sLeaf0 ""], dsInlBmp = 1}
      st8Pre = mkSs 8 d8Fin
      tr8 = mkLateTransition lt 20 (exactSsControlM st8Pre) (exactSsControlM (mkSs 11 (resetDiscoveryM d8Fin)))

      d9Pre = emptyDiscoverySpec {dsCurKind = 0, dsCurIdx = 0, dsCurSh = shA, dsCurSub = refKey0}
      st9Pre = mkSs 9 d9Pre
      tr9 = mkLateTransition lt 21 (exactSsControlM st9Pre) (exactSsControlM (mkSs 8 d8Fin))
      aux9 = sourceAuxD 0 0 (cborInt 0) 0 shA 32 sComm0 []

      d10Pre = d9Pre {dsSrcCur = 1, dsMatchSrc = 0, dsMatchLang = 3, dsMatchLeaf = sLeaf0, dsRedHash = hashItemControlModel rs1}
      st10Pre = mkSs 10 d10Pre
      exec10 = executionLeafHashM 3 pLeaf0 sLeaf0 rLeaf0
      d10Post = resetDiscoveryM d10Pre {dsPurpCur = 1, dsRedBmp = 1, dsExecCnt = 1, dsExecPeaks = buildPeaks [exec10]}
      tr10 = mkLateTransition lt 22 (exactSsControlM st10Pre) (exactSsControlM (mkSs 8 d10Post))
      aux10 = Constr 18 [Constr 1 [], itemCtrlD rs1, itemWitnessD (Constr 1 []) (Just rCp0) Nothing]

      d11Pre = d8Fin {dsSrcCur = 1}
      st11Pre = mkSs 11 d11Pre
      tr11 = mkLateTransition lt 23 (exactSsControlM st11Pre) (exactSsControlM (mkSs 12 d11Pre {dsRedCur = 0}))

      st12Pre = mkSs 12 (d11Pre {dsRedCur = 1})
      tr12 = mkNativeHandoffTransition lt 24 (exactSsControlM st12Pre) (encodeNativeFromSs st12Pre)

      s7MonoScript =
        compiled $
          plam $ \pre wit aux ctrl ->
            pif
              (pscriptSourcesStageSeven (MachineFieldDoor (pcon PNil) (pconstant certPolicy)) pre wit aux ctrl)
              (pcon PUnit)
              perror
      s7ObsSemScript =
        compiled $
          plam $ \pre wit fi ii car ->
            pif
              (pverifyScriptSourcesStageSevenObserverSemanticsV1 (MachineFieldDoor (pcon PNil) (pconstant certPolicy)) pre wit (pasInt # fi) (pasInt # ii) car)
              (pcon PUnit)
              perror
      bool4Script :: (forall s. Term s (PData :--> PData :--> PData :--> PData :--> PBool)) -> Script
      bool4Script fn =
        compiled $
          plam $ \pre wit aux ctrl -> pif (fn # pre # wit # aux # ctrl) (pcon PUnit) perror
      matchDescScript =
        compiled $
          plam $ \descD discD -> pif (predeemerDescriptorMatchesCurrentPurpose # descD # discD) (pcon PUnit) perror
   in testGroup
        "Monolithic library exports (ScriptSourcesLate78 & ScriptSourcesLate912)"
        [ testCase "pscriptSourcesStageSeven accepts observer 0" $
            assertBool "stage 7 mono" (evalBoolTerm s7MonoScript [stateD (fst3 trObs0), trd trObs0, auxObs0, ssControlD obs0Pre])
        , testCase "pverifyScriptSourcesStageSevenObserverSemanticsV1 accepts observer 0" $
            assertBool "stage 7 obs sem" (evalBoolTerm s7ObsSemScript [stateD (fst3 trObs0), trd trObs0, I 3, I 0, carObs])
        , testCase "pscriptSourcesStageEight accepts finish -> stage 11" $
            assertBool "stage 8 mono" (evalBoolTerm (bool4Script pscriptSourcesStageEight) [stateD (fst3 tr8), trd tr8, noAuxD, ssControlD st8Pre])
        , testCase "pscriptSourcesStageNine accepts native match -> stage 8" $
            assertBool "stage 9 mono" (evalBoolTerm (bool4Script pscriptSourcesStageNine) [stateD (fst3 tr9), trd tr9, aux9, ssControlD st9Pre])
        , testCase "pscriptSourcesStageTen accepts redeemer tail match -> stage 8" $
            assertBool "stage 10 mono" (evalBoolTerm (bool4Script pscriptSourcesStageTen) [stateD (fst3 tr10), trd tr10, aux10, ssControlD st10Pre])
        , testCase "pscriptSourcesStageEleven accepts finish -> stage 12" $
            assertBool "stage 11 mono" (evalBoolTerm (bool4Script pscriptSourcesStageEleven) [stateD (fst3 tr11), trd tr11, noAuxD, ssControlD st11Pre])
        , testCase "pscriptSourcesStageTwelve accepts finish -> NativeScripts" $
            assertBool "stage 12 mono" (evalBoolTerm (bool4Script pscriptSourcesStageTwelve) [stateD (fst3 tr12), trd tr12, noAuxD, ssControlD st12Pre])
        , testCase "predeemerDescriptorMatchesCurrentPurpose matches spend 0 and rejects mint 0" $ do
            assertBool "matches spend 0" (evalBoolTerm matchDescScript [itemDescriptorD rs2, Constr 0 [I 0, I 0, I 0, I 0, I 0, B shA, B refKey0, I (-1), I (-1), B "", I 0, I 0, B "", I 0, List []]])
            assertBool "rejects mint 0" (not (evalBoolTerm matchDescScript [itemDescriptorD rs2, Constr 0 [I 0, I 0, I 0, I 1, I 0, B shA, B refKey0, I (-1), I (-1), B "", I 0, I 0, B "", I 0, List []]]))
        ]

-- Top-level suite --------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "ScriptSources late stages (19 validators / 38 handlers + monolithic exports)"
    (stage7Tests ledger <> stage8To12Tests ledger <> [libraryExportTests])
