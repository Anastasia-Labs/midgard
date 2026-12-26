{-# LANGUAGE DuplicateRecordFields #-}

{- | Network-id fault-proof family (P041): ports
@onchain/aiken/lib/midgard/fraud-proofs/network-id/{rule,step-01,forced-step,forced-scan,step-02}.ak@
and @onchain/aiken/validators/fraud-proofs/network-id/{step-01,forced-step,forced-scan,step-02}.ak@.
-}
module Midgard.FaultProof.NetworkId (
  -- * Constants
  nativeNetworkIdNone,
  networkIdMismatchReasonTag,
  networkScanBatch,
  networkGrammarBatch,

  -- * Validators
  networkIdStep01,
  networkIdForcedStep,
  networkIdForcedScan,
  networkIdStep02,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  outputsFieldIndex,
  popenedCertifiedFieldItem,
 )
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase, pleafAdmitsPhaseExclusive)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep, indexedStep)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  popenForcedSubjectV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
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
  pisEmpty,
  pisNone,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..), ValidationSourceKind (Forced), pverifyTxCompactCborV1Of)
import Midgard.Lib.NativeTx.Components.Decode (MidgardAddress (..), pdecodeMidgardTxOutputAddressCbor, pdecodeMidgardTxOutputNetworkIdCborMaybe)
import Midgard.Lib.NativeTx.FieldAccess.Views (Door (Resumable, Walked), FieldView (..), Half (BodyField), Verified (Verified), noWitnessSet, pfieldItemHeaderAt, pfieldView, pprovisionalFieldItemCount)
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkFold, pwalkIsComplete)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  pcertifyFieldGrammarBudget,
  pdecodeFieldGrammarCheckpoint,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  presumeBodyFieldWalkFromCommitment,
  pwalkAtStart,
  pwalkAtStartWithCount,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants -------------------------------------------------------------------

-- | Canonical native-V1 spelling of an absent optional Cardano network id.
nativeNetworkIdNone :: Integer
nativeNetworkIdNone = 255

-- | Constructor index of @RejectionReasonV1.NetworkIdMismatch@.
networkIdMismatchReasonTag :: Integer
networkIdMismatchReasonTag = 5

-- | @network_id/forced_scan.scan_batch@ and @grammar_batch@.
networkScanBatch, networkGrammarBatch :: Integer
networkScanBatch = 64
networkGrammarBatch = 128

-- Step 01 ---------------------------------------------------------------------

{- | @network_id/step_01.main@.
Parameters, in blueprint order: @step_02_validator_script_hash@,
@forced_step_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@, @expected_network_id@.
-}
networkIdStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
networkIdStep01 env = plam $ \step02HashData forcedStepHashData threadPolicy hub expectedNetIdData ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \args continue ->
        pfieldsN 3 (pconstrFields args) $ \case
          [txInclusionOpt, forcedSourceOpt, faultD] -> \_ ->
            pconstr forcedSourceOpt $ \fOptTag fOptFs ->
              pcaseInt
                fOptTag
                [ -- 0: Some(ForcedDispatchV1 { input_index, output_index })
                  pguard (pisNone # txInclusionOpt) $
                    plet
                      ( pconstr faultD $ \ftTag ftFs ->
                          pcaseInt
                            ftTag
                            [ pnoMore ftFs (pconstant (Constr 0 []))
                            , pnonEmpty ftFs $ \idxD more ->
                                pnoMore more (pguard (0 #<= pasInt # idxD) (pconstrOf 1 [idxD]))
                            , pnoMore ftFs (pconstant (Constr 2 []))
                            ]
                      )
                      $ \handoff ->
                        pfieldsN 2 (pconstrFields (pat 0 fOptFs)) $ \case
                          [inIdxD, outIdxD] -> \_ ->
                            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                              pisNone # move.thread.state
                                #&& move.nextHash #== pasByteStr # forcedStepHashData
                                #&& move.nextState #== handoff
                          _ -> \_ -> error "pfieldsN 2 binds two fields"
                , -- 1: None -> accepted normal transaction claim
                  pconstr faultD $ \ftTag ftFs ->
                    let runTxClaim faultCanon =
                          pconstr txInclusionOpt $ \tOptTag tOptFs ->
                            pguard (tOptTag #== 0) $
                              nativeTxContinue env hub (pat 0 tOptFs) continue $ \ntx ->
                                pguard
                                  ( pisNone # ntx.move.thread.state
                                      #&& pmatch ntx.view.validityCode (\case PJust c -> c #== 0; PNothing -> pconstant False)
                                  )
                                  $ ntx.move.nextHash #== pasByteStr # step02HashData
                                    #&& ntx.move.nextState
                                    #== pconstrOf
                                      0
                                      [ pforgetData (pdata ntx.txId)
                                      , pforgetData (pdata ntx.view.body.networkId)
                                      , expectedNetIdData
                                      , faultCanon
                                      , pconstant (Constr 1 [])
                                      ]
                     in pif
                          (ftTag #== 2)
                          (pnoMore ftFs (pconstant False))
                          ( plet
                              ( pcaseInt
                                  ftTag
                                  [ pnoMore ftFs (pconstant (Constr 0 []))
                                  , pnonEmpty ftFs $ \idxD more ->
                                      pnoMore more (pguard (0 #<= pasInt # idxD) (pconstrOf 1 [idxD]))
                                  ]
                              )
                              runTxClaim
                          )
                ]
          _ -> \_ -> error "pfieldsN 3 binds three fields"
    )
    ctx

-- Forced step -----------------------------------------------------------------

{- | @network_id/forced_step.main@.
Parameters, in blueprint order: @forced_scan_validator_script_hash@,
@step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@expected_network_id@.
-}
networkIdForcedStep :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
networkIdForcedStep = plam $ \forcedScanHashData step02HashData threadPolicy expectedNetIdData ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ args handoff move ->
        pfieldsN 2 args $ \case
          [header, membership] -> \_ ->
            popenForcedSubjectV1 move.thread.name header membership $ \subject view ->
              pats [1, 3, 4, 5] (pconstrFields subject) $ \case
                [dirD, txIdD, srcKeyD, reasonOptD] ->
                  plet view.body.networkId $ \committedNetId ->
                    pconstr handoff $ \hTag hFs ->
                      pif
                        (hTag #== 2)
                        ( pnoMore hFs $
                            pguard (pasInt # dirD #== pconstant directionWrongfulRejection) $
                              pconstr reasonOptD $ \roTag roFs ->
                                pguard (roTag #== 0) $
                                  pconstr (pat 0 roFs) $ \rTag rFs ->
                                    pguard
                                      ( rTag #== pconstant networkIdMismatchReasonTag
                                          #&& pisEmpty rFs
                                          #&& (committedNetId #== pconstant nativeNetworkIdNone #|| committedNetId #== pasInt # expectedNetIdData)
                                      )
                                      $ move.nextHash #== pasByteStr # forcedScanHashData
                                        #&& move.nextState #== pconstrOf 0 [pconstrOf 0 [txIdD, pforgetData (pdata committedNetId), expectedNetIdData, srcKeyD]]
                        )
                        ( pguard (hTag #== 0 #|| hTag #== 1) $
                            pguard
                              ( pasInt # dirD #== pconstant directionWrongfulAcceptance
                                  #|| pconstr
                                    reasonOptD
                                    ( \roTag roFs ->
                                        roTag #== 0
                                          #&& pconstr
                                            (pat 0 roFs)
                                            ( \rTag _ ->
                                                pif
                                                  (hTag #== 0)
                                                  ( rTag #/= pconstant networkIdMismatchReasonTag
                                                      #&& pinvert (pleafAdmitsPhaseExclusive subject (pconstant True) 2)
                                                  )
                                                  ( pinvert (pleafAdmitsPhase subject (pconstant True) 8)
                                                      #|| (30 #<= rTag #&& rTag #<= 34)
                                                      #|| rTag #== 47
                                                  )
                                            )
                                    )
                              )
                              $ move.nextHash #== pasByteStr # step02HashData
                                #&& move.nextState
                                #== pconstrOf
                                  0
                                  [ txIdD
                                  , pforgetData (pdata committedNetId)
                                  , expectedNetIdData
                                  , handoff
                                  , pconstrOf 0 [srcKeyD]
                                  ]
                        )
                _ -> perror
          _ -> \_ -> error "pfieldsN 2 binds two fields"
    )
    ctx

-- Forced scan -----------------------------------------------------------------

{- | @network_id/forced_scan.main@.
Parameters, in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
networkIdForcedScan :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
networkIdForcedScan = plam $ \step02HashData threadPolicy certPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm args state move ->
        pnonEmpty args $ \openingD afterOpening ->
          pconstr state $ \stTag stFs ->
            pnonEmpty stFs $ \bound afterBound ->
              pfieldsN 4 (pconstrFields bound) $ \case
                [badTxIdD, committedNetIdD, expectedNetIdD, forcedSourceKeyD] -> \_ ->
                  plet (pasByteStr # badTxIdD) $ \badTxId ->
                    plet (pasList # move.field txReferenceInputs) $ \refs ->
                      plet (pasByteStr # certPolicyData) $ \certPolicy ->
                        plet (plam $ \cpHash -> move.nextHash #== move.thread.ownHash #&& move.nextState #== pconstrOf 2 [bound, pforgetData (pdata cpHash)]) $ \emitScanning ->
                          let -- Hoisted grammar step shared by `StartGrammar` and `ResumeGrammar`.
                              runGrammar = plam $ \stride readRange byteAt fIdx comm total decl next off budget ->
                                let view = FieldView stride decl 0 total (pconstant True) readRange byteAt
                                    prior = FieldGrammarCheckpoint badTxId fIdx comm total decl next off
                                 in pcertifyFieldGrammarBudget view prior budget $ \nextGc ->
                                      move.nextHash #== move.thread.ownHash
                                        #&& move.nextState #== pconstrOf 1 [bound, pforgetData (pdata (pfieldGrammarCheckpointHash nextGc))]
                           in plet runGrammar $ \doGrammar ->
                                -- Pay `FieldOpeningV1` body check + `pverifyTxCompactCborV1Of Forced` once across all 5 arms.
                                pconstr openingD $ \opTag opFs ->
                                  pguard (opTag #== 0) $
                                    pnonEmpty opFs $ \compactD afterCompact ->
                                      plet (pnonEmpty afterCompact const) $ \carriage ->
                                        pverifyTxCompactCborV1Of Forced badTxId (pasByteStr # compactD) $ \compactView ->
                                          let verified = Verified badTxId compactView
                                              resumeGrammar cpBytesD k =
                                                pguard (stTag #== 1) $
                                                  plet (pasByteStr # cpBytesD) $ \cpBytes ->
                                                    pdecodeFieldGrammarCheckpoint cpBytes $ \gc ->
                                                      pguard (pblake2b_256 # (pconstant grammarCheckpointDomain <> cpBytes) #== pasByteStr # pat 0 afterBound) $
                                                        pfieldView BodyField Resumable verified noWitnessSet gc.gcFieldIndex carriage refs certPolicy $ \commitment view ->
                                                          plet (pprovisionalFieldItemCount view) $ \declared ->
                                                            pguard
                                                              ( gc.gcTxId #== badTxId
                                                                  #&& gc.gcCommitment #== commitment
                                                                  #&& gc.gcTotal #== view.fvTotal
                                                                  #&& gc.gcDeclared #== declared
                                                                  #&& view.fvHeaderLen #<= gc.gcOffset
                                                                  #&& pif
                                                                    (gc.gcNext #== declared)
                                                                    (gc.gcOffset #== gc.gcTotal)
                                                                    (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
                                                              )
                                                              (k view gc)
                                           in pif
                                                (arm #== 2 #|| arm #== 3)
                                                -- Share ONE copy of `presumeFieldGrammarCertificationFromCommitment` across `ResumeGrammar` (2) and `FinishGrammar` (3).
                                                ( pnonEmpty afterOpening $ \cpBytesD afterCp ->
                                                    resumeGrammar cpBytesD $ \view gc ->
                                                      pif
                                                        (arm #== 2)
                                                        ( plet (pasInt # pat 0 afterCp) $ \budget ->
                                                            pguard (0 #< budget #&& budget #<= pconstant networkGrammarBatch #&& pinvert (pfieldGrammarIsComplete gc)) $
                                                              doGrammar
                                                                # view.fvStride
                                                                # view.fvRead
                                                                # view.fvByteAt
                                                                # gc.gcFieldIndex
                                                                # gc.gcCommitment
                                                                # gc.gcTotal
                                                                # gc.gcDeclared
                                                                # gc.gcNext
                                                                # gc.gcOffset
                                                                # budget
                                                        )
                                                        ( pguard (pfieldGrammarIsComplete gc) $
                                                            emitScanning # pfieldWalkCheckpointHash (pwalkAtStartWithCount gc.gcTxId gc.gcFieldIndex view gc.gcDeclared)
                                                        )
                                                )
                                                ( pcaseInt
                                                    arm
                                                    [ -- 0: Open { input_index, output_index, opening }
                                                      pguard (stTag #== 0) $
                                                        pfieldView BodyField Walked verified noWitnessSet (pconstant outputsFieldIndex) carriage refs certPolicy $ \_ view ->
                                                          pwalkAtStart badTxId (pconstant outputsFieldIndex) view $ \start ->
                                                            emitScanning # pfieldWalkCheckpointHash start
                                                    , -- 1: StartGrammar { input_index, output_index, opening, item_budget }
                                                      pguard (stTag #== 0) $
                                                        plet (pasInt # pat 0 afterOpening) $ \budget ->
                                                          pguard (0 #< budget #&& budget #<= pconstant networkGrammarBatch) $
                                                            pfieldView BodyField Resumable verified noWitnessSet (pconstant outputsFieldIndex) carriage refs certPolicy $ \comm view ->
                                                              plet (pprovisionalFieldItemCount view) $ \decl ->
                                                                doGrammar
                                                                  # view.fvStride
                                                                  # view.fvRead
                                                                  # view.fvByteAt
                                                                  # pconstant outputsFieldIndex
                                                                  # comm
                                                                  # view.fvTotal
                                                                  # decl
                                                                  # 0
                                                                  # view.fvHeaderLen
                                                                  # budget
                                                    , perror -- 2 handled above
                                                    , perror -- 3 handled above
                                                    , -- 4: Advance { input_index, output_index, opening, checkpoint_bytes, item_budget }
                                                      pguard (stTag #== 2) $
                                                        pfieldsN 2 afterOpening $ \case
                                                          [cpBytesD, budgetD] -> \_ ->
                                                            plet (pasInt # budgetD) $ \budget ->
                                                              pguard (0 #< budget #&& budget #<= pconstant networkScanBatch) $
                                                                presumeBodyFieldWalkFromCommitment
                                                                  verified
                                                                  (pasByteStr # pat 0 afterBound)
                                                                  (pasByteStr # cpBytesD)
                                                                  carriage
                                                                  refs
                                                                  certPolicy
                                                                  $ \view resumed ->
                                                                    plet (pasInt # expectedNetIdD) $ \expectedNetId ->
                                                                      pwalkFold
                                                                        view
                                                                        resumed
                                                                        budget
                                                                        (0 :: Term s PInteger)
                                                                        ( \status _ item ->
                                                                            pif
                                                                              (status #== 0)
                                                                              ( pmatch (pdecodeMidgardTxOutputNetworkIdCborMaybe # item) $ \case
                                                                                  PNothing -> 1
                                                                                  PJust netId -> pif (netId #== expectedNetId) 0 2
                                                                              )
                                                                              status
                                                                        )
                                                                        $ \status next ->
                                                                          pguard (status #< 2) $
                                                                            pif
                                                                              (status #== 1 #|| pwalkIsComplete next)
                                                                              ( move.nextHash #== pasByteStr # step02HashData
                                                                                  #&& move.nextState
                                                                                  #== pconstrOf
                                                                                    0
                                                                                    [ badTxIdD
                                                                                    , committedNetIdD
                                                                                    , expectedNetIdD
                                                                                    , pconstant (Constr 2 [])
                                                                                    , pconstrOf 0 [forcedSourceKeyD]
                                                                                    ]
                                                                              )
                                                                              (emitScanning # pfieldWalkCheckpointHash next)
                                                          _ -> \_ -> error "pfieldsN 2 binds two fields"
                                                    ]
                                                )
                _ -> \_ -> error "pfieldsN 4 binds four fields"
    )
    ctx

-- Step 02 ---------------------------------------------------------------------

{- | @network_id/step_02.main@.
Parameters, in blueprint order: @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @field_grammar_certificate_policy_id@.
-}
networkIdStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
networkIdStep02 = plam $ \proofPolicy proofAddress threadPolicy fpCertPolicyData gramCertPolicyData ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pfieldsN 4 finish.arguments $ \case
          [outIdxD, mintIdxD, outputsOpeningOpt, gramRefIdxOpt] -> \_ ->
            finish.closes (pasInt # outIdxD) (pasInt # mintIdxD)
              #&& pconstr finish.thread.state
                ( \oTag oFs ->
                    pguard (oTag #== 0) $
                      pfieldsN 5 (pconstrFields (pat 0 oFs)) $ \case
                        [badTxIdD, committedNetIdD, expectedNetIdD, faultD, forcedKeyOptD] -> \_ ->
                          pconstr faultD $ \fTag fFs ->
                            pcaseInt
                              fTag
                              [ -- 0: TransactionNetwork
                                pguard (pisNone # outputsOpeningOpt #&& pisNone # gramRefIdxOpt) $
                                  plet (pasInt # committedNetIdD) $ \committed ->
                                    committed #/= pconstant nativeNetworkIdNone #&& committed #/= pasInt # expectedNetIdD
                              , -- 1: OutputNetwork { output_index }
                                pconstr outputsOpeningOpt $ \ooTag ooFs ->
                                  pguard (ooTag #== 0) $
                                    plet (pconstr forcedKeyOptD $ \fkTag _ -> pcaseInt fkTag [1, 0]) $ \sourceKind ->
                                      plet
                                        ( popenedCertifiedFieldItem
                                            (pat 0 ooFs)
                                            (BodyAnchor (pasByteStr # badTxIdD) sourceKind)
                                            (pconstant outputsFieldIndex)
                                            (pasInt # pat 0 fFs)
                                            gramRefIdxOpt
                                            (pasList # finish.field txReferenceInputs)
                                            (pasByteStr # fpCertPolicyData)
                                            (pasByteStr # gramCertPolicyData)
                                        )
                                        $ \outputCbor ->
                                          pdecodeMidgardTxOutputAddressCbor outputCbor $ \addr ->
                                            addr.networkId #/= pasInt # expectedNetIdD
                              , -- 2: ForcedNetworkIdMismatch
                                pguard (pisNone # outputsOpeningOpt #&& pisNone # gramRefIdxOpt) $
                                  pconstr forcedKeyOptD $ \fkTag _ -> fkTag #== 0
                              ]
                        _ -> \_ -> error "pfieldsN 5 binds five fields"
                )
          _ -> \_ -> error "pfieldsN 4 binds four fields"
    )
    ctx
