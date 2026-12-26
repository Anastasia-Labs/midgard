{-# LANGUAGE DuplicateRecordFields #-}

{- | Input-existence fault-proof families (P040: @no_input@ and
@no_reference_input@): ports @onchain/aiken/lib/midgard/fraud-proofs/input-existence-v1/@
and @onchain/aiken/validators/fraud-proofs/{no-input,no-reference-input}/step-0{1,2,3,4}.ak@.

Steps 01, 03, and 04 are byte-identical between @no_input@ and
@no_reference_input@; step 02 differs only in the compile-time @field_index@
(@0@ for spend inputs, @1@ for reference inputs).
-}
module Midgard.FaultProof.InputExistence (
  -- * Constants
  inputNotFoundReasonTag,

  -- * Validators
  inputExistenceStep01,
  inputExistenceStep02,
  inputExistenceStep03,
  inputExistenceStep04,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (Anchor (BodyAnchor), popenedFieldView)
import Midgard.FaultProof.FirstFault (
  FaultPosition (ResolutionFault),
  ResolutionPosition (ResolutionPosition),
  inputAbsenceSubcheck,
  pleafAdmitsFault,
  presolutionCoordinateOfReason,
 )
import Midgard.FaultProof.Inclusion (pverifyNonMembershipCarried)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pboolData, pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate (psubjectIsCanonical)
import Midgard.FaultProof.Substrate.Proof (
  EventPreState (..),
  directionWrongfulRejection,
  psubjectEventStepIndexV1,
  psubjectSelectedEventPreStateV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.Mpf.Proof (phasValueHash)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputAt, pspendInputCount)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Constants -------------------------------------------------------------------

-- | Constructor index of @RejectionReasonV1.InputNotFound { source_kind, input_index }@.
inputNotFoundReasonTag :: Integer
inputNotFoundReasonTag = 18

-- Shared helpers --------------------------------------------------------------

{- | @reason_permits_absent_selection_v1(subject, field_index, index)@ given
@subject.rejection_reason@ as @Data@.
-}
preasonPermitsAbsentSelection :: Term s (PData :--> PInteger :--> PInteger :--> PBool)
preasonPermitsAbsentSelection = phoistAcyclic $ plam $ \reasonOptD fieldIndex index ->
  pconstr reasonOptD $ \oTag oFs ->
    pcaseInt
      oTag
      [ pconstr (pat 0 oFs) $ \rTag rFs ->
          rTag #== pconstant inputNotFoundReasonTag
            #&& pfieldsN
              2
              rFs
              ( \case
                  [skD, iiD] -> \_ ->
                    plet (pasInt # skD) $ \sk ->
                      pif (sk #== 0 #|| sk #== 1) (sk #== fieldIndex #&& pasInt # iiD #== index) (pconstant True)
                  _ -> \_ -> error "pfieldsN 2 binds two fields"
              )
      , pconstant False
      ]

-- | @encode_midgard_tx_input@ of a @MidgardTxInput@ Plutus @Data@ record.
pencodeInputData :: Term s (PData :--> PByteString)
pencodeInputData = phoistAcyclic $ plam $ \inp ->
  pfieldsN 2 (pconstrFields inp) $ \case
    [tidD, idxD] -> \_ -> pencodeMidgardTxInput (pasByteStr # tidD) (pasInt # idxD)
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Step 01 ---------------------------------------------------------------------

{- | @no_input/step_01.main@ and @no_reference_input/step_01.main@.
Parameters, in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
inputExistenceStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
inputExistenceStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  plet
    ( plam $ \subject headerFs b0 b1 b2 fee start end b3 b4 b5 b6 b7 netId wsHash valOptD ->
        pconstrOf
          0
          [ subject
          , pforgetData (pconstrBuiltin # 0 # headerFs)
          , pconstrOf
              0
              [ pconstrOf
                  0
                  [ pforgetData (pdata b0)
                  , pforgetData (pdata b1)
                  , pforgetData (pdata b2)
                  , pforgetData (pdata fee)
                  , pforgetData (pdata start)
                  , pforgetData (pdata end)
                  , pforgetData (pdata b3)
                  , pforgetData (pdata b4)
                  , pforgetData (pdata b5)
                  , pforgetData (pdata b6)
                  , pforgetData (pdata b7)
                  , pforgetData (pdata netId)
                  ]
              , pforgetData (pdata wsHash)
              , valOptD
              ]
          ]
    )
    $ \mkState ->
      psubjectStep01
        env
        True
        step02Hash
        threadPolicy
        hub
        ( \src ->
            let b = src.ssView.body
                valOptD = pmatch src.ssView.validityCode $ \case
                  PJust c -> pconstrOf 0 [pforgetData (pdata c)]
                  PNothing -> pconstant (Constr 1 [])
             in mkState
                  # src.ssSubject
                  # src.ssHeaderFields
                  # b.spendInputsHash
                  # b.referenceInputsHash
                  # b.outputsHash
                  # b.fee
                  # b.validityIntervalStart
                  # b.validityIntervalEnd
                  # b.requiredObserversHash
                  # b.requiredSignersHash
                  # b.mintHash
                  # b.scriptIntegrityHash
                  # b.auxiliaryDataHash
                  # b.networkId
                  # src.ssView.witnessSetHash
                  # valOptD
        )
        ctx

-- Step 02 ---------------------------------------------------------------------

{- | @no_input/step_02.main@ (@fieldIndex = 0@) and
@no_reference_input/step_02.main@ (@fieldIndex = 1@).
Parameters, in blueprint order: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
inputExistenceStep02 :: Env -> Integer -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
inputExistenceStep02 env fieldIndex = plam $ \step03HashData threadPolicy certPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs, txRedeemers]
    ( \_ args state move ->
        pfieldsN 4 args $ \case
          [inputsOpening, selectedIdxD, claimedOpeningOpt, eventMembership] -> \_ ->
            pfieldsN 3 (pconstrFields state) $ \case
              [subject, header, compact] -> \_ ->
                pats [2, 3, 5] (pconstrFields subject) $ \case
                  [srcKindD, txIdD, reasonOptD] ->
                    plet (pasInt # selectedIdxD) $ \selectedIdx ->
                      plet (preasonPermitsAbsentSelection # reasonOptD # pconstant fieldIndex # selectedIdx) $ \permitsAbsent ->
                        pguard (0 #<= selectedIdx #|| permitsAbsent) $
                          plet (pasByteStr # txIdD) $ \txId ->
                            plet (pasInt # srcKindD) $ \srcKind ->
                              plet (pasList # move.field txReferenceInputs) $ \refs ->
                                plet (pasByteStr # certPolicyData) $ \certPolicy ->
                                  plet
                                    ( plam $ \openingD fIdx ->
                                        popenedFieldView openingD (BodyAnchor txId srcKind) fIdx refs certPolicy $ \v ->
                                          plet (pspendInputCount v) $ \cnt ->
                                            plam $ \idx ->
                                              pif
                                                (0 #<= idx #&& idx #< cnt)
                                                ( pspendInputAt v idx $ \inp ->
                                                    pconstrOf 0 [pconstrOf 0 [pforgetData (pdata inp.inputTxId), pforgetData (pdata inp.inputOutputIndex)]]
                                                )
                                                (pconstant (Constr 1 []))
                                    )
                                    $ \openInputReader ->
                                      plet (openInputReader # inputsOpening # pconstant fieldIndex) $ \readObserved ->
                                        plet (readObserved # selectedIdx) $ \selectedInput ->
                                          pguard (pinvert (pisNone # selectedInput) #|| permitsAbsent) $
                                            let noClaim = pguard (pisNone # claimedOpeningOpt) (pconstant (Constr 1 []))
                                                claimedTerm =
                                                  pconstr reasonOptD $ \rOptTag rOptFs ->
                                                    pcaseInt
                                                      rOptTag
                                                      [ presolutionCoordinateOfReason
                                                          (pat 0 rOptFs)
                                                          noClaim
                                                          ( \kind cIdx ->
                                                              pif
                                                                (kind #< 0 #|| 1 #< kind #|| cIdx #< 0)
                                                                noClaim
                                                                ( pif
                                                                    (kind #== pconstant fieldIndex)
                                                                    (pguard (pisNone # claimedOpeningOpt) (readObserved # cIdx))
                                                                    ( pconstr claimedOpeningOpt $ \cTag cFs ->
                                                                        pguard (cTag #== 0) (openInputReader # pat 0 cFs # kind # cIdx)
                                                                    )
                                                                )
                                                          )
                                                      , noClaim
                                                      ]
                                             in plet claimedTerm $ \claimedInput ->
                                                  plet (psubjectEventStepIndexV1 env header subject eventMembership (pasMap # move.field txRedeemers)) $ \stepIdx ->
                                                    move.nextHash #== pasByteStr # step03HashData
                                                      #&& move.nextState
                                                      #== pconstrOf
                                                        0
                                                        [ subject
                                                        , header
                                                        , compact
                                                        , pconstant (I fieldIndex)
                                                        , selectedIdxD
                                                        , selectedInput
                                                        , claimedInput
                                                        , pforgetData (pdata stepIdx)
                                                        ]
                  _ -> perror
              _ -> \_ -> error "pfieldsN 3 binds three fields"
          _ -> \_ -> error "pfieldsN 4 binds four fields"
    )
    ctx

-- Step 03 ---------------------------------------------------------------------

{- | @no_input/step_03.main@ and @no_reference_input/step_03.main@.
Parameters, in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@.
-}
inputExistenceStep03 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
inputExistenceStep03 env = plam $ \step04HashData threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txRedeemers]
    ( \_ args state move ->
        pnonEmpty args $ \transitionMembership _ ->
          pfieldsN 8 (pconstrFields state) $ \case
            [subject, header, compact, sourceKindD, inputIdxD, selectedInputD, claimedInputD, stepIdxD] -> \_ ->
              psubjectSelectedEventPreStateV1 env header subject (pasInt # stepIdxD) transitionMembership (pasMap # move.field txRedeemers) $ \preState ->
                plet (pasInt # pat 11 (pconstrFields (pat 0 (pconstrFields compact)))) $ \bodyNetId ->
                  plet (pasInt # pat 19 (pconstrFields header)) $ \expectedNetId ->
                    plet (pconstrOf 0 [pboolData (bodyNetId #/= 255 #&& bodyNetId #/= expectedNetId)]) $ \netOrderCtx ->
                      move.nextHash #== pasByteStr # step04HashData
                        #&& move.nextState
                        #== pconstrOf
                          0
                          [ subject
                          , compact
                          , netOrderCtx
                          , sourceKindD
                          , inputIdxD
                          , selectedInputD
                          , claimedInputD
                          , pforgetData (pdata preState.preRoot)
                          ]
            _ -> \_ -> error "pfieldsN 8 binds eight fields"
    )
    ctx

-- Step 04 ---------------------------------------------------------------------

{- | @no_input/step_04.main@ and @no_reference_input/step_04.main@.
Parameters, in blueprint order: @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @computation_thread_token_policy_id@.
-}
inputExistenceStep04 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
inputExistenceStep04 env = plam $ \proofPolicy proofAddress threadPolicy ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \finish ->
        pfieldsN 3 finish.arguments $ \case
          [outIdxD, mintIdxD, evidenceD] -> \_ ->
            finish.closes (pasInt # outIdxD) (pasInt # mintIdxD)
              #&& pconstr finish.thread.state
                ( \optTag optFs ->
                    pguard (optTag #== 0) $
                      pats [0, 2, 3, 4, 5, 6, 7] (pconstrFields (pat 0 optFs)) $ \case
                        [subject, netCtxD, srcKindD, inpIdxD, selOptD, clmOptD, preRootD] ->
                          pguard (psubjectIsCanonical # subject) $
                            plet (pasInt # srcKindD) $ \srcKind ->
                              plet (pasInt # inpIdxD) $ \inpIdx ->
                                plet
                                  ( pdelay $
                                      pats [1, 5] (pconstrFields subject) $ \case
                                        [dirD, reasonOptD] ->
                                          pasInt # dirD #== pconstant directionWrongfulRejection
                                            #&& preasonPermitsAbsentSelection # reasonOptD # srcKind # inpIdx
                                        _ -> perror
                                  )
                                  $ \onNotAbsent ->
                                    pconstr evidenceD $ \evTag evFs ->
                                      pcaseInt
                                        evTag
                                        [ -- 0: OutOfDomain
                                          pguard (pisNone # selOptD) (pforce onNotAbsent)
                                        , -- 1: Present { value_hash, proof }
                                          pconstr selOptD $ \sTag sFs ->
                                            pguard (sTag #== 0) $
                                              plet (pencodeInputData # pat 0 sFs) $ \key ->
                                                pfieldsN 2 evFs $ \case
                                                  [vhD, proofD] -> \_ ->
                                                    pguard
                                                      (phasValueHash # (pasByteStr # preRootD) # key # (pasByteStr # vhD) # (pasList # proofD))
                                                      (pforce onNotAbsent)
                                                  _ -> \_ -> error "pfieldsN 2 binds two fields"
                                        , -- 2: Absent { non_membership }
                                          pconstr selOptD $ \sTag sFs ->
                                            pguard (sTag #== 0) $
                                              plet (pencodeInputData # pat 0 sFs) $ \key ->
                                                pguard
                                                  (pverifyNonMembershipCarried env (pat 0 evFs) (pasByteStr # preRootD) key (pasMap # finish.field txRedeemers))
                                                  $ let mismatch = pfromBoolData # pat 0 (pconstrFields netCtxD)
                                                        claimedRef =
                                                          pconstr clmOptD $ \cTag cFs ->
                                                            pcaseInt cTag [pcon (PJust (pencodeInputData # pat 0 cFs)), pcon PNothing]
                                                     in pinvert
                                                          ( pleafAdmitsFault
                                                              subject
                                                              (ResolutionFault mismatch (ResolutionPosition srcKind inpIdx key (pconstant inputAbsenceSubcheck)) claimedRef)
                                                          )
                                        ]
                        _ -> perror
                )
          _ -> \_ -> error "pfieldsN 3 binds three fields"
    )
    ctx
