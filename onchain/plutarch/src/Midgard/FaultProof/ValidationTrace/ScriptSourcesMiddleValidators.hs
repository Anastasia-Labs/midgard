{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace ScriptSources middle-stage, output-proof, and main
validators (14 real blueprint validators, 28 handlers `.withdraw`/`.spend` +
`.else`, ALL @Env@-free) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

* 8 withdraw yields from @script_sources_middle_yields_v1@:
  1. @script_sources_middle_yields_v1.stage_two_advance@ ('vtSsMidStageTwoAdvance')
  2. @script_sources_middle_yields_v1.stage_three_replay@ ('vtSsMidStageThreeReplay')
  3. @script_sources_middle_yields_v1.stage_three_finish@ ('vtSsMidStageThreeFinish')
  4. @script_sources_middle_yields_v1.stage_four_begin@ ('vtSsMidStageFourBegin')
  5. @script_sources_middle_yields_v1.stage_four_finish@ ('vtSsMidStageFourFinish')
  6. @script_sources_middle_yields_v1.stage_six_begin_policy@ ('vtSsMidStageSixBeginPolicy')
  7. @script_sources_middle_yields_v1.stage_six_fold_asset@ ('vtSsMidStageSixFoldAsset')
  8. @script_sources_middle_yields_v1.stage_six_finish@ ('vtSsMidStageSixFinish')
* 6 @P137@ spend validators:
  9. @script_sources_v1.main@ ('vtScriptSourcesV1')
  10. @script_sources_non_output_semantic_v1.main@ ('vtSsNonOutputSemanticV1')
  11. @script_sources_output_proof_begin_semantic_v1.main@ ('vtSsOutputProofBeginSemanticV1')
  12. @script_sources_output_proof_step_semantic_v1.main@ ('vtSsOutputProofStepSemanticV1')
  13. @script_sources_output_proof_finalize_semantic_v1.main@ ('vtSsOutputProofFinalizeSemanticV1')
  14. @script_sources_output_proof_finish_semantic_v1.main@ ('vtSsOutputProofFinishSemanticV1')

All 6 spend validators route through "Midgard.FaultProof.ValidationTrace.Resolution"
('prepareSelectedValidator' / 'pcontinueWinning' / 'semanticWinningValidator'),
enforcing @ThreadFee maxDisputeMoveFeeLovelace@ and D2 same-name sibling-thread
uniqueness via 'pthreadInput'. All yield authenticators rely on L3, L8, L10, and
L17 via "Midgard.FaultProof.ValidationTrace.Yields".

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ never decodes spend
or withdraw redeemers for any of these 14 validators (it builds transactions
and reads datums / auxiliary evidence only).
-}
module Midgard.FaultProof.ValidationTrace.ScriptSourcesMiddleValidators (
  -- * 8 Middle-stage withdraw yields (@script_sources_middle_yields_v1@)
  vtSsMidStageTwoAdvance,
  vtSsMidStageThreeReplay,
  vtSsMidStageThreeFinish,
  vtSsMidStageFourBegin,
  vtSsMidStageFourFinish,
  vtSsMidStageSixBeginPolicy,
  vtSsMidStageSixFoldAsset,
  vtSsMidStageSixFinish,

  -- * 6 Spend validators (@P137@)
  vtScriptSourcesV1,
  vtSsNonOutputSemanticV1,
  vtSsOutputProofBeginSemanticV1,
  vtSsOutputProofStepSemanticV1,
  vtSsOutputProofFinalizeSemanticV1,
  vtSsOutputProofFinishSemanticV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.ScriptSources.RawFrame qualified as RawFrame
import Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages (
  auxNoAuxiliaryWitness,
  auxTransactionFieldChunkWitness,
  auxTransactionRedeemerItemBeginWitness,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSourcesMiddleSemantics (
  pdropN,
  pitemRangeFromStage8,
  pstageFourBegin,
  pstageFourFinish,
  pstageSixAsset,
  pstageSixBegin,
  pstageSixFinish,
  pstageThreeFinish,
  pstageThreeReplay,
  pstageTwoAdvance,
  pverifyScriptSourcesOutputProofBeginSemanticsV1,
  pverifyScriptSourcesStageFiveFinishSemanticsV1,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSourcesMiddleStages (
  auxLedgerOutputProofBeginWitness,
  auxLedgerOutputProofFinalizeWitness,
  auxLedgerOutputProofStepWitness,
  auxMintFoldAssetWitness,
  auxResolvedInputReplayWitness,
  pprotectedOutputAuthorizationAddr,
  preceiveSourceSuccessorAddr,
  reasonOutputNonCanonical,
  reasonOutputReferenceScriptDepthLimit,
  reasonOutputReferenceScriptMalformed,
  reasonOutputReferenceScriptNodeLimit,
  reasonProtectedOutputSignerMissing,
 )
import Midgard.FaultProof.ValidationMachine.Shared (
  ValidationContext (..),
  pdecodeValidationContext,
  pdefiniteBytes,
  prejectedSuccessorIsExact,
  reasonNetworkIdMismatch,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (pdecodeFrontierPeaks)
import Midgard.FaultProof.ValidationMachine.WitnessScriptSources (
  pencodeReceivePurposeScanControlData,
 )
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag, phaseScriptSources)
import Midgard.FaultProof.ValidationTrace.Resolution (
  prepareSelectedValidator,
  semanticWinningActionValidator,
  semanticWinningActionValidator3,
 )
import Midgard.FaultProof.ValidationTrace.Yields (
  pmiddleDispatch,
  pmiddleRole,
  pmiddleStage,
  prequireSemanticYieldV1,
  prequireSemanticYieldsV1,
 )
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pisEmpty,
  pnoMore,
  (#&&),
  (#/=),
 )
import Midgard.Lib.LedgerOutput (CanonicalAddress (..), pcanonicalAddress)
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Proof.Descriptor (prejectionClassOf)
import Midgard.Lib.LedgerOutput.Proof.Raw qualified as LopRaw
import Midgard.Lib.LedgerOutput.Proof.Stages qualified as LopStages
import Midgard.Lib.Mpf (pwithdrawOnly)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (poutputDescriptorLeafHash)
import Midgard.Lib.ValidationMerkle (pappendLeaf)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Shared builders -------------------------------------------------------------

catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

-- | 1-param @NoAuxiliaryWitness@ middle withdraw yield.
middleNoAuxYield ::
  Integer ->
  (forall s. Term s (PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PUnit)
middleNoAuxYield roleIdx semFn = plam $ \hashesD ctx ->
  pwithdrawOnly ctx $ \txFields _ ->
    pcheck $
      pmiddleDispatch (pasList # hashesD) txFields (pconstant roleIdx) (pconstant auxNoAuxiliaryWitness) $ \pre tr fields ->
        pnoMore fields (semFn # pre # tr)

-- | Convert a @PBuiltinList PByteString@ to @PBuiltinList PData@ of @B@ items.
pbytesListToData :: Term s (PBuiltinList PByteString :--> PBuiltinList PData)
pbytesListToData = phoistAcyclic $
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pcon PNil) $ \bs rest ->
      pconsBuiltin # pB bs # (self # rest)

-- | Map @LopRaw.pdescriptorRole@ over @attach_roles : List<Int>@ into @List<Data>@ of @B@ role names.
pdescriptorRolesData :: Term s (PBuiltinList PData :--> PBuiltinList PData)
pdescriptorRolesData = phoistAcyclic $
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pcon PNil) $ \rD rest ->
      pconsBuiltin # pB (LopRaw.pdescriptorRole # (pasInt # rD)) # (self # rest)

-- Group A: 8 Middle-stage withdraw yields -------------------------------------

-- | @fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_two_advance@.
vtSsMidStageTwoAdvance :: Term s (PData :--> PData :--> PUnit)
vtSsMidStageTwoAdvance = middleNoAuxYield 0 pstageTwoAdvance

-- | @fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_replay@.
vtSsMidStageThreeReplay :: Term s (PData :--> PData :--> PUnit)
vtSsMidStageThreeReplay = plam $ \hashesD ctx ->
  pwithdrawOnly ctx $ \txFields _ ->
    pcheck $
      pmiddleDispatch (pasList # hashesD) txFields 1 (pconstant auxResolvedInputReplayWitness) $ \pre tr fields ->
        pfieldsN 7 fields $ \case
          [kindD, iiD, keyD, nextD, valD, proofD, _sibsD] -> \more ->
            pnoMore more $
              pstageThreeReplay
                # pre
                # tr
                # (pasInt # kindD)
                # (pasInt # iiD)
                # (pasByteStr # keyD)
                # (pasByteStr # nextD)
                # (pasByteStr # valD)
                # (pasList # proofD)
          _ -> \_ -> perror

-- | @fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_finish@.
vtSsMidStageThreeFinish :: Term s (PData :--> PData :--> PUnit)
vtSsMidStageThreeFinish = middleNoAuxYield 2 pstageThreeFinish

-- | @fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_begin@.
vtSsMidStageFourBegin :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsMidStageFourBegin = plam $ \hashesD preimagePolicyD grammarPolicyD ctx ->
  pwithdrawOnly ctx $ \txFields route ->
    pcheck $
      pmiddleDispatch (pasList # hashesD) txFields 3 (pconstant auxTransactionRedeemerItemBeginWitness) $ \pre tr fields ->
        pfieldsN 1 fields $ \case
          [carriage] -> \more ->
            pnoMore more $
              let door = MachineFieldDoor (pasList # pat txReferenceInputs txFields) (pasByteStr # preimagePolicyD)
               in pstageFourBegin door (pasByteStr # grammarPolicyD) route carriage pre tr
          _ -> \_ -> perror

-- | @fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_finish@.
vtSsMidStageFourFinish :: Term s (PData :--> PData :--> PUnit)
vtSsMidStageFourFinish = middleNoAuxYield 4 pstageFourFinish

-- | @fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_begin_policy@.
vtSsMidStageSixBeginPolicy :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsMidStageSixBeginPolicy = plam $ \hashesD preimagePolicyD grammarPolicyD ctx ->
  pwithdrawOnly ctx $ \txFields route ->
    pcheck $
      pmiddleDispatch (pasList # hashesD) txFields 5 (pconstant auxTransactionFieldChunkWitness) $ \pre tr fields ->
        pfieldsN 3 fields $ \case
          [fiD, iiD, carriage] -> \more ->
            pnoMore more $
              let door = MachineFieldDoor (pasList # pat txReferenceInputs txFields) (pasByteStr # preimagePolicyD)
               in pstageSixBegin door (pasByteStr # grammarPolicyD) route (pasInt # fiD) (pasInt # iiD) carriage pre tr
          _ -> \_ -> perror

-- | @fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_fold_asset@.
vtSsMidStageSixFoldAsset :: Term s (PData :--> PData :--> PUnit)
vtSsMidStageSixFoldAsset = plam $ \hashesD ctx ->
  pwithdrawOnly ctx $ \txFields _ ->
    pcheck $
      pmiddleDispatch (pasList # hashesD) txFields 6 (pconstant auxMintFoldAssetWitness) $ \pre tr fields ->
        pfieldsN 2 fields $ \case
          [chunkD, nextChunkD] -> \more ->
            pnoMore more (pstageSixAsset # pre # tr # chunkD # nextChunkD)
          _ -> \_ -> perror

-- | @fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_finish@.
vtSsMidStageSixFinish :: Term s (PData :--> PData :--> PUnit)
vtSsMidStageSixFinish = middleNoAuxYield 7 pstageSixFinish

-- Group B: 6 P137 spend validators --------------------------------------------

-- 9. script_sources_v1.main ---------------------------------------------------

-- | @fraud_proofs/validation_trace/script_sources_v1.main@.
vtScriptSourcesV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtScriptSourcesV1 env = prepareSelectedValidator env phaseScriptSources

-- 10. script_sources_non_output_semantic_v1.main ------------------------------

-- | @fraud_proofs/validation_trace/script_sources_non_output_semantic_v1.main@.
vtSsNonOutputSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsNonOutputSemanticV1 env =
  semanticWinningActionValidator3 env phaseScriptSources $ \authPolicy action txFields k ->
    pfieldsN 6 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, auxiliary, yieldRoleIdxD, yieldRefIdxD] -> \_ ->
        plet (pasInt # yieldRoleIdxD) $ \roleIdx ->
          pevaluated (prequireSemanticYieldV1 txFields authPolicy (pmiddleRole # roleIdx) (pasInt # yieldRefIdxD)) $
            k (pasInt # inIdxD) (pasInt # outIdxD) transition auxiliary $ \pre ->
              pevaluated (RawFrame.popenFrameV1 # pre # transition # 28 # (pmiddleStage # roleIdx)) (pconstant True)
      _ -> \_ -> error "pfieldsN 6 binds six fields"

-- 11. script_sources_output_proof_begin_semantic_v1.main ----------------------

-- | @fraud_proofs/validation_trace/script_sources_output_proof_begin_semantic_v1.main@.
vtSsOutputProofBeginSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsOutputProofBeginSemanticV1 env =
  semanticWinningActionValidator env phaseScriptSources $ \action _ k ->
    pfieldsN 7 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, outIdxValD, totLenD, itemCommD, sibsD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxLedgerOutputProofBeginWitness [outIdxValD, totLenD, itemCommD, sibsD])
          ( \pre ->
              pverifyScriptSourcesOutputProofBeginSemanticsV1
                # pre
                # transition
                # (pasInt # outIdxValD)
                # (pasInt # totLenD)
                # (pasByteStr # itemCommD)
                # (pasList # sibsD)
          )
      _ -> \_ -> error "pfieldsN 7 binds seven fields"

-- 12. script_sources_output_proof_step_semantic_v1.main -----------------------

-- | @own_output_rejection(class, output_index)@.
pownOutputRejection :: Term s PInteger -> Term s PData -> Term s PData
pownOutputRejection cls outIdxD =
  pcaseInt
    cls
    [ pconstrOf reasonOutputNonCanonical [outIdxD]
    , pconstrOf reasonOutputReferenceScriptMalformed [outIdxD]
    , pconstrOf reasonOutputReferenceScriptNodeLimit [outIdxD]
    , pconstrOf reasonOutputReferenceScriptDepthLimit [outIdxD]
    ]

-- | @fraud_proofs/validation_trace/script_sources_output_proof_step_semantic_v1.main@.
vtSsOutputProofStepSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsOutputProofStepSemanticV1 env =
  semanticWinningActionValidator3 env phaseScriptSources $ \authPolicy action txFields k ->
    pfieldsN 9 (pconstrFields action) $ \case
        [inIdxD, outIdxD, transition, proofWitD, ctrlCborD, nextCtrlCborD, _claimedScalarD, roleIdxD, refIdxsD] -> \_ ->
          k
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            transition
            (pconstrOf auxLedgerOutputProofStepWitness [proofWitD])
            $ \pre ->
              plet (RawFrame.popenFrameV1 # pre # transition # 29 # 5) $ \frameD ->
                plet (pasInt # roleIdxD) $ \roleIdx ->
                  plet (pasByteStr # ctrlCborD) $ \ctrlCbor ->
                    plet (pasByteStr # nextCtrlCborD) $ \nextCtrlCbor ->
                      plet (pconsBuiltin # pB (LopRaw.pstageRole # roleIdx) # (pbytesListToData # (LopRaw.pstageAttestationRoles # roleIdx))) $ \roles ->
                        pats [18, 28] (pasList # pat 0 (pconstrFields frameD)) $ \case
                          [outCurD, extD] ->
                            prequireSemanticYieldsV1 txFields authPolicy roles (pasList # refIdxsD)
                              #&& pasByteStr # extD #== ctrlCbor
                              #&& pmatch
                                (prejectionClassOf # nextCtrlCbor)
                                ( \case
                                    PJust cls ->
                                      prejectedSuccessorIsExact
                                        # pre
                                        # pat 1 (pconstrFields transition)
                                        # pownOutputRejection cls outCurD
                                    PNothing ->
                                      RawFrame.psuccessorIsExactV1
                                        # pre
                                        # transition
                                        # (RawFrame.preplaceExtensionV1 # (pasByteStr # pat 0 (pconstrFields transition)) # ctrlCbor # nextCtrlCbor)
                                )
                          _ -> perror
        _ -> \_ -> error "pfieldsN 9 binds nine fields"

-- 13. script_sources_output_proof_finalize_semantic_v1.main -------------------

-- | @fraud_proofs/validation_trace/script_sources_output_proof_finalize_semantic_v1.main@.
vtSsOutputProofFinalizeSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsOutputProofFinalizeSemanticV1 env =
  semanticWinningActionValidator3 env phaseScriptSources $ \authPolicy action txFields k ->
    pfieldsN 10 (pconstrFields action) $ \case
        [inIdxD, outIdxD, transition, descCborD, signerProofD, ctrlCborD, valSumD, datSumD, attachRolesD, refIdxsD] -> \_ ->
          k
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            transition
            (pconstrOf auxLedgerOutputProofFinalizeWitness [signerProofD])
            $ \pre ->
              plet (RawFrame.popenFrameV1 # pre # transition # 29 # 5) $ \frameD ->
                plet (pasByteStr # ctrlCborD) $ \ctrlCbor ->
                  plet (LopRaw.popenDeserialise # ctrlCbor) $ \lopCtrl ->
                    pats [0, 3, 7] (pconstrFields frameD) $ \case
                      [itemsD, prefixLenD, ctxCborD] ->
                        plet (pasList # itemsD) $ \items ->
                          plet (pasByteStr # descCborD) $ \descCbor ->
                            plet (pasList # attachRolesD) $ \attachRoles ->
                              plet (pasList # refIdxsD) $ \refIdxs ->
                                plet (pasByteStr # pat 0 (pconstrFields transition)) $ \workCbor ->
                                  pasByteStr # pat 28 items #== ctrlCbor
                                    #&& pif
                                      (pisEmpty attachRoles)
                                      ( -- Thin terminal step
                                        pdropN 5 items $ \from5 ->
                                          pfieldsN 3 from5 $ \case
                                            [sigCntD, sigFrontD, _resPeaksD] -> \from8 ->
                                              pdropN 10 from8 $ \from18 ->
                                                pfieldsN 5 from18 $ \case
                                                  [outCurD, outCntD, _outPeaksD, _outTotD, recvScanRawD] -> \_ ->
                                                    plet (pasInt # outCurD) $ \outCur ->
                                                      pmatch (pdecodeCommitment # descCbor) $ \desc ->
                                                        pisEmpty refIdxs
                                                          #&& LopStages.pfactsAreExact # lopCtrl # descCbor
                                                          #&& outCur #< pasInt # outCntD
                                                          #&& desc.outputIndex #== outCur
                                                          #&& pcanonicalAddress
                                                            desc.address
                                                            perror
                                                            ( \addr ->
                                                                pdecodeValidationContext (pasByteStr # ctxCborD) $ \vctx ->
                                                                  pif
                                                                    (addr.networkId #/= vctx.vcExpectedNetworkId)
                                                                    ( prejectedSuccessorIsExact
                                                                        # pre
                                                                        # pat 1 (pconstrFields transition)
                                                                        # pconstant (PD.Constr reasonNetworkIdMismatch [])
                                                                    )
                                                                    ( plet (pprotectedOutputAuthorizationAddr addr (pasInt # sigCntD) (pasByteStr # sigFrontD) signerProofD) $ \authRes ->
                                                                        pcaseInt
                                                                          (pconstrTag authRes)
                                                                          [ -- 0: InputSignerAuthorized
                                                                            pfieldsN 6 (pasList # recvScanRawD) $ \case
                                                                              [rScD, rSpD, rRcD, rPrevD, rCandD, rDpD] -> \rMore ->
                                                                                pnoMore rMore $
                                                                                  plet
                                                                                    ( pconstrOf
                                                                                        0
                                                                                        [ pI (pasInt # rScD)
                                                                                        , plistData # (pdecodeFrontierPeaks # rSpD)
                                                                                        , pI (pasInt # rRcD)
                                                                                        , pB (pasByteStr # rPrevD)
                                                                                        , pB (pasByteStr # rCandD)
                                                                                        , plistData
                                                                                            # ( pappendLeaf
                                                                                                  # outCur
                                                                                                  # (pdecodeFrontierPeaks # rDpD)
                                                                                                  # poutputDescriptorLeafHash outCur descCbor
                                                                                              )
                                                                                        ]
                                                                                    )
                                                                                    $ \scanD ->
                                                                                      plet (pencodeReceivePurposeScanControlData # preceiveSourceSuccessorAddr scanD addr) $ \nextRecvCbor ->
                                                                                        plet (pdefiniteBytes # ctrlCbor) $ \encCtrl ->
                                                                                          plet (plengthBS # workCbor - plengthBS # encCtrl) $ \ctrlOff ->
                                                                                            pitemRangeFromStage8 from8 (pasInt # prefixLenD) 18 1 $ \s18 e19 ->
                                                                                              pmatch
                                                                                                ( ( pfix $ \skip -> plam $ \(remIdx :: Term s PInteger) acc ys ->
                                                                                                      pif
                                                                                                        (remIdx #== 0)
                                                                                                        ( pcaseList
                                                                                                            ys
                                                                                                            (pcon (PPair acc acc))
                                                                                                            (\v _ -> pcon (PPair acc (acc + RawFrame.pencodedItemLengthV1 # v)))
                                                                                                        )
                                                                                                        (pcaseList ys (pcon (PPair acc acc)) (\v rest -> skip # (remIdx - 1) # (acc + RawFrame.pencodedItemLengthV1 # v) # rest))
                                                                                                  )
                                                                                                    # 4
                                                                                                    # s18
                                                                                                    # from18
                                                                                                )
                                                                                                $ \(PPair s22 e23) ->
                                                                                                  pguard
                                                                                                    ( e23 #<= ctrlOff
                                                                                                        #&& psliceBS # ctrlOff # (plengthBS # encCtrl) # workCbor #== encCtrl
                                                                                                    )
                                                                                                    $ plet
                                                                                                      ( catBS
                                                                                                          [ pconstant "\x98\x1c"
                                                                                                          , psliceBS # 2 # (s18 - 2) # workCbor
                                                                                                          , pserialiseData # pI (outCur + 1)
                                                                                                          , psliceBS # e19 # (s22 - e19) # workCbor
                                                                                                          , nextRecvCbor
                                                                                                          , psliceBS # e23 # (ctrlOff - e23) # workCbor
                                                                                                          ]
                                                                                                      )
                                                                                                      $ \nextCbor ->
                                                                                                        RawFrame.psuccessorIsExactV1 # pre # transition # nextCbor
                                                                              _ -> \_ -> perror
                                                                          , -- 1: InputSignerMissing
                                                                            prejectedSuccessorIsExact
                                                                              # pre
                                                                              # pat 1 (pconstrFields transition)
                                                                              # pconstrOf reasonProtectedOutputSignerMissing [pI outCur]
                                                                          , -- 2: InputSignerProofMalformed
                                                                            pconstant False
                                                                          ]
                                                                    )
                                                            )
                                                  _ -> \_ -> perror
                                            _ -> \_ -> perror
                                      )
                                      ( -- Fact-attachment step
                                        prequireSemanticYieldsV1 txFields authPolicy (pdescriptorRolesData # attachRoles) refIdxs
                                          #&& pmatch
                                            (LopStages.pfactAttach # lopCtrl # attachRoles # descCbor # valSumD # datSumD)
                                            ( \case
                                                PNothing -> pconstant False
                                                PJust nextLopCtrl ->
                                                  RawFrame.psuccessorIsExactV1
                                                    # pre
                                                    # transition
                                                    # (RawFrame.preplaceExtensionV1 # workCbor # ctrlCbor # (LopRaw.pencode # nextLopCtrl))
                                            )
                                      )
                      _ -> perror
        _ -> \_ -> error "pfieldsN 10 binds ten fields"

-- 14. script_sources_output_proof_finish_semantic_v1.main ---------------------

-- | @fraud_proofs/validation_trace/script_sources_output_proof_finish_semantic_v1.main@.
vtSsOutputProofFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsOutputProofFinishSemanticV1 env =
  semanticWinningActionValidator env phaseScriptSources $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (PD.Constr auxNoAuxiliaryWitness []))
          (\pre -> pverifyScriptSourcesStageFiveFinishSemanticsV1 # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"
