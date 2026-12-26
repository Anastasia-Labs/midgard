{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace @ResolveInputs@ validators (P133: 7 real blueprint
validators, 14 handlers `.spend` + `.else`, ALL @Env@-free) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

1. @resolve_inputs_v1.main@ ('vtResolveInputsV1')
2. @resolve_inputs_initial_semantic_v1.main@ ('vtResolveInputsInitialSemanticV1')
3. @resolve_inputs_membership_begin_semantic_v1.main@ ('vtResolveInputsMembershipBeginSemanticV1')
4. @resolve_inputs_membership_step_semantic_v1.main@ ('vtResolveInputsMembershipStepSemanticV1')
5. @resolve_inputs_membership_finalize_semantic_v1.main@ ('vtResolveInputsMembershipFinalizeSemanticV1')
6. @resolve_inputs_non_membership_semantic_v1.main@ ('vtResolveInputsNonMembershipSemanticV1')
7. @resolve_inputs_finish_semantic_v1.main@ ('vtResolveInputsFinishSemanticV1')

All 7 spend validators route through "Midgard.FaultProof.ValidationTrace.Resolution"
('prepareSelectedValidator' / 'pcontinueWinning' / 'semanticWinningValidator'),
enforcing @ThreadFee maxDisputeMoveFeeLovelace@ and D2 same-name sibling-thread
uniqueness via 'pthreadInput'. Both yield-authenticating validators
(@membership_step@ and @membership_finalize@) rely on L3, L8, L10, and L17 via
'prequireSemanticYieldsV1'.

Optimization notes:

* 'vtResolveInputsMembershipFinalizeSemanticV1' decodes @pending.descriptor_cbor@
  once instead of Aiken's three decodes (reusing it across
  'pcontrolRawIsBoundWithPrefixAndDescriptor',
  'pcontrolRawLopIsPinnedWithDescriptor', and thin-terminal address decoding),
  uses 'psplicePendingSuccessorV1' on fact-attachment instead of re-encoding
  the full control + pending records, and reuses @prefix4@ on thin-terminal
  advancement.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ never decodes spend
redeemers for any of these 7 validators.
-}
module Midgard.FaultProof.ValidationTrace.ResolveInputsValidators (
  vtResolveInputsV1,
  vtResolveInputsInitialSemanticV1,
  vtResolveInputsMembershipBeginSemanticV1,
  vtResolveInputsMembershipStepSemanticV1,
  vtResolveInputsMembershipFinalizeSemanticV1,
  vtResolveInputsNonMembershipSemanticV1,
  vtResolveInputsFinishSemanticV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.ResolveInputs (
  auxLedgerOutputProofFinalizeWitness,
  auxLedgerOutputProofStepWitness,
  auxNoAuxiliaryWitness,
  auxScheduledLedgerMembershipWitness,
  auxScheduledLedgerNonMembershipWitness,
  pverifyResolveInputsFinishSemanticsV1,
  pverifyResolveInputsInitialSemanticsV1,
  pverifyResolveInputsMembershipBeginSemanticsV1,
  pverifyResolveInputsNonMembershipSemanticsV1,
  reasonInputSpentOutputNonCanonical,
  reasonResolvedReferenceScriptDepthLimit,
  reasonResolvedReferenceScriptMalformed,
  reasonResolvedReferenceScriptNodeLimit,
  reasonSpendInputSignerMissing,
 )
import Midgard.FaultProof.ValidationMachine.ResolveInputsControl (
  PendingRaw (..),
  ResolveInputsControlRaw (..),
  pcontrolRawFromWitness,
  pcontrolRawIsBoundWithDescriptor,
  pcontrolRawIsBoundWithPrefixAndDescriptor,
  pcontrolRawLopIsPinnedWithDescriptor,
  ppendingRawFromCbor,
  psplicePendingSuccessorV1,
 )
import Midgard.FaultProof.ValidationMachine.Shared (prejectedSuccessorIsExact)
import Midgard.FaultProof.ValidationMachine.SharedExt (
  inputSignerAuthorizedTag,
  inputSignerProofMalformedTag,
  ppaymentCredentialSignerAuthorization,
  unsetReasonCoordinate,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (pserInt)
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashWorkWitness,
  phaseResolveInputs,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (
  prepareSelectedValidator,
  semanticWinningActionValidator,
  semanticWinningActionValidator3,
 )
import Midgard.FaultProof.ValidationTrace.Yields (prequireSemanticYieldsV1)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pisEmpty,
  (#&&),
 )
import Midgard.Lib.LedgerOutput (CanonicalAddress (..), pcanonicalAddress)
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Proof.Descriptor (prejectionClassOf)
import Midgard.Lib.LedgerOutput.Proof.Raw qualified as LopRaw
import Midgard.Lib.LedgerOutput.Proof.Stages qualified as LopStages
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Shared helpers --------------------------------------------------------------

catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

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

-- | @resolved_output_rejection(class, source_kind)@.
presolvedOutputRejection :: Term s PInteger -> Term s PInteger -> Term s PData
presolvedOutputRejection cls srcKind =
  let fs = [pI srcKind, pconstant (PD.I unsetReasonCoordinate)]
   in pcaseInt
        cls
        [ pconstrOf reasonInputSpentOutputNonCanonical fs
        , pconstrOf reasonResolvedReferenceScriptMalformed fs
        , pconstrOf reasonResolvedReferenceScriptNodeLimit fs
        , pconstrOf reasonResolvedReferenceScriptDepthLimit fs
        ]

-- | @input_signer_authorization@ directly over a decoded 'CanonicalAddress'.
pinputSignerAuthorizationAddr ::
  Term s PInteger ->
  CanonicalAddress s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s PData
pinputSignerAuthorizationAddr srcKind addr sigCnt sigComm signerProof =
  pcaseInt
    srcKind
    [ -- 0: spend input
      pif
        addr.paymentIsScript
        (pif (pconstrTag signerProof #== 0) (pconstant (PD.Constr inputSignerAuthorizedTag [])) (pconstant (PD.Constr inputSignerProofMalformedTag [])))
        (ppaymentCredentialSignerAuthorization # pconstrOf 0 [pB addr.paymentHash] # sigCnt # sigComm # signerProof)
    , -- 1: reference input
      pif (pconstrTag signerProof #== 0) (pconstant (PD.Constr inputSignerAuthorizedTag [])) (pconstant (PD.Constr inputSignerProofMalformedTag []))
    ]

-- 1. resolve_inputs_v1.main ---------------------------------------------------

-- | @fraud_proofs/validation_trace/resolve_inputs_v1.main@.
vtResolveInputsV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtResolveInputsV1 env = prepareSelectedValidator env phaseResolveInputs

-- 2. resolve_inputs_initial_semantic_v1.main ----------------------------------

-- | @fraud_proofs/validation_trace/resolve_inputs_initial_semantic_v1.main@.
vtResolveInputsInitialSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtResolveInputsInitialSemanticV1 env =
  semanticWinningActionValidator env phaseResolveInputs $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (PD.Constr auxNoAuxiliaryWitness []))
          (\pre -> pverifyResolveInputsInitialSemanticsV1 # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- 3. resolve_inputs_membership_begin_semantic_v1.main -------------------------

-- | @fraud_proofs/validation_trace/resolve_inputs_membership_begin_semantic_v1.main@.
vtResolveInputsMembershipBeginSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtResolveInputsMembershipBeginSemanticV1 env =
  semanticWinningActionValidator env phaseResolveInputs $ \action _ k ->
    pfieldsN 10 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, skD, iiD, keyD, nextD, descD, proofD, sigProofD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxScheduledLedgerMembershipWitness [skD, iiD, keyD, nextD, descD, proofD, sigProofD])
          ( \pre ->
              pverifyResolveInputsMembershipBeginSemanticsV1
                # pre
                # transition
                # (pasInt # skD)
                # (pasInt # iiD)
                # (pasByteStr # keyD)
                # (pasByteStr # nextD)
                # (pasByteStr # descD)
                # (pasList # proofD)
                # sigProofD
          )
      _ -> \_ -> error "pfieldsN 10 binds ten fields"

-- 4. resolve_inputs_membership_step_semantic_v1.main --------------------------

-- | @fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1.main@.
vtResolveInputsMembershipStepSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtResolveInputsMembershipStepSemanticV1 env =
  semanticWinningActionValidator3 env phaseResolveInputs $ \authPolicy action txFields k ->
    pfieldsN 9 (pconstrFields action) $ \case
        [inIdxD, outIdxD, transition, proofWitD, ctrlCborD, nextCtrlCborD, _claimedScalarD, roleIdxD, refIdxsD] -> \_ ->
          k
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            transition
            (pconstrOf auxLedgerOutputProofStepWitness [proofWitD])
            $ \pre ->
              plet (pasByteStr # pat 0 (pconstrFields transition)) $ \workCbor ->
                pcontrolRawFromWitness workCbor $ \c ->
                  ppendingRawFromCbor c.rcrPendingCbor $ \p ->
                    plet (pasByteStr # ctrlCborD) $ \ctrlCbor ->
                      plet (LopRaw.popenDeserialise # ctrlCbor) $ \lopFrame ->
                        pmatch (pdecodeCommitment # p.prDescriptorCbor) $ \desc ->
                          plet (pasInt # roleIdxD) $ \roleIdx ->
                            plet (pconsBuiltin # pB (LopRaw.pstageRole # roleIdx) # (pbytesListToData # (LopRaw.pstageAttestationRoles # roleIdx))) $ \roles ->
                              plet (pasByteStr # nextCtrlCborD) $ \nextCtrlCbor ->
                                prequireSemanticYieldsV1 txFields authPolicy roles (pasList # refIdxsD)
                                  #&& ctrlCbor #== p.prOutputProofCbor
                                  #&& pcontrolRawIsBoundWithDescriptor pre transition c p desc
                                  #&& pcontrolRawLopIsPinnedWithDescriptor lopFrame desc
                                  #&& pmatch
                                    (prejectionClassOf # nextCtrlCbor)
                                    ( \case
                                        PJust cls ->
                                          prejectedSuccessorIsExact
                                            # pre
                                            # pat 1 (pconstrFields transition)
                                            # presolvedOutputRejection cls p.prSourceKind
                                        PNothing ->
                                          pats [7, 9] (pconstrFields (pat 1 (pconstrFields transition))) $ \case
                                            [postPhaseD, postWorkRootD] ->
                                              pconstrTag postPhaseD #== pconstant phaseResolveInputs
                                                #&& pasByteStr # postWorkRootD
                                                  #== phashWorkWitness
                                                    # pconstant phaseResolveInputs
                                                    # (pasInt # pat 8 (pconstrFields pre) + 1)
                                                    # (psplicePendingSuccessorV1 # workCbor # c.rcrPendingCbor # p.prOutputProofCbor # nextCtrlCbor)
                                            _ -> perror
                                    )
        _ -> \_ -> error "pfieldsN 9 binds nine fields"

-- 5. resolve_inputs_membership_finalize_semantic_v1.main ----------------------

-- | @fraud_proofs/validation_trace/resolve_inputs_membership_finalize_semantic_v1.main@.
vtResolveInputsMembershipFinalizeSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtResolveInputsMembershipFinalizeSemanticV1 env =
  semanticWinningActionValidator3 env phaseResolveInputs $ \authPolicy action txFields k ->
    pfieldsN 10 (pconstrFields action) $ \case
        [inIdxD, outIdxD, transition, descCborD, signerProofD, ctrlCborD, valSumD, datSumD, attachRolesD, refIdxsD] -> \_ ->
          k
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            transition
            (pconstrOf auxLedgerOutputProofFinalizeWitness [signerProofD])
            $ \pre ->
              plet (pasByteStr # pat 0 (pconstrFields transition)) $ \workCbor ->
                pcontrolRawFromWitness workCbor $ \c ->
                  ppendingRawFromCbor c.rcrPendingCbor $ \p ->
                    plet (pasByteStr # ctrlCborD) $ \ctrlCbor ->
                      plet (LopRaw.popenDeserialise # ctrlCbor) $ \lopFrame ->
                        plet (pasByteStr # descCborD) $ \descCbor ->
                          pmatch (pdecodeCommitment # p.prDescriptorCbor) $ \desc ->
                            plet (pasList # attachRolesD) $ \attachRoles ->
                              plet (pasList # refIdxsD) $ \refIdxs ->
                                descCbor #== p.prDescriptorCbor
                                  #&& ctrlCbor #== p.prOutputProofCbor
                                  #&& pcontrolRawIsBoundWithPrefixAndDescriptor
                                    pre
                                    transition
                                    c
                                    p
                                    desc
                                    ( \prefix4 ->
                                        pcontrolRawLopIsPinnedWithDescriptor lopFrame desc
                                          #&& pif
                                            (pisEmpty attachRoles)
                                            ( -- Thin terminal step
                                              pisEmpty refIdxs
                                                #&& LopStages.pfactsAreExact # lopFrame # descCbor
                                                #&& pcanonicalAddress
                                                  desc.address
                                                  perror
                                                  ( \addr ->
                                                      plet (pinputSignerAuthorizationAddr p.prSourceKind addr c.rcrSignerCount c.rcrSignerFrontierComm signerProofD) $ \authRes ->
                                                        pcaseInt
                                                          (pconstrTag authRes)
                                                          [ -- 0: InputSignerAuthorized
                                                            plet
                                                              ( catBS
                                                                  [ pconstant "\x8a"
                                                                  , prefix4
                                                                  , pserInt # (c.rcrCursor + 1)
                                                                  , pconstant "\x58\x20"
                                                                  , p.prNextSchedHash
                                                                  , pserInt # c.rcrSignerCount
                                                                  , pconstant "\x58\x20"
                                                                  , c.rcrSignerFrontierComm
                                                                  , pconstant "\x41\x00\x58\x20"
                                                                  , c.rcrResSchedHash
                                                                  ]
                                                              )
                                                              $ \nextCbor ->
                                                                pats [7, 9] (pconstrFields (pat 1 (pconstrFields transition))) $ \case
                                                                  [postPhaseD, postWorkRootD] ->
                                                                    pconstrTag postPhaseD #== pconstant phaseResolveInputs
                                                                      #&& pasByteStr # postWorkRootD
                                                                        #== phashWorkWitness # pconstant phaseResolveInputs # (pasInt # pat 8 (pconstrFields pre) + 1) # nextCbor
                                                                  _ -> perror
                                                          , -- 1: InputSignerMissing
                                                            prejectedSuccessorIsExact
                                                              # pre
                                                              # pat 1 (pconstrFields transition)
                                                              # pconstant (PD.Constr reasonSpendInputSignerMissing [PD.I unsetReasonCoordinate])
                                                          , -- 2: InputSignerProofMalformed
                                                            pconstant False
                                                          ]
                                                  )
                                            )
                                            ( -- Fact-attachment step (uses tail splice instead of full re-encode!)
                                              prequireSemanticYieldsV1 txFields authPolicy (pdescriptorRolesData # attachRoles) refIdxs
                                                #&& pmatch
                                                  (LopStages.pfactAttach # lopFrame # attachRoles # descCbor # valSumD # datSumD)
                                                  ( \case
                                                      PNothing -> pconstant False
                                                      PJust nextLopFrame ->
                                                        pats [7, 9] (pconstrFields (pat 1 (pconstrFields transition))) $ \case
                                                          [postPhaseD, postWorkRootD] ->
                                                            pconstrTag postPhaseD #== pconstant phaseResolveInputs
                                                              #&& pasByteStr # postWorkRootD
                                                                #== phashWorkWitness
                                                                  # pconstant phaseResolveInputs
                                                                  # (pasInt # pat 8 (pconstrFields pre) + 1)
                                                                  # (psplicePendingSuccessorV1 # workCbor # c.rcrPendingCbor # p.prOutputProofCbor # (LopRaw.pencode # nextLopFrame))
                                                          _ -> perror
                                                  )
                                            )
                                    )
        _ -> \_ -> error "pfieldsN 10 binds ten fields"

-- 6. resolve_inputs_non_membership_semantic_v1.main ---------------------------

-- | @fraud_proofs/validation_trace/resolve_inputs_non_membership_semantic_v1.main@.
vtResolveInputsNonMembershipSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtResolveInputsNonMembershipSemanticV1 env =
  semanticWinningActionValidator env phaseResolveInputs $ \action _ k ->
    pfieldsN 8 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, skD, iiD, keyD, nextD, proofD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxScheduledLedgerNonMembershipWitness [skD, iiD, keyD, nextD, proofD])
          ( \pre ->
              pverifyResolveInputsNonMembershipSemanticsV1
                # pre
                # transition
                # (pasInt # skD)
                # (pasInt # iiD)
                # (pasByteStr # keyD)
                # (pasByteStr # nextD)
                # (pasList # proofD)
          )
      _ -> \_ -> error "pfieldsN 8 binds eight fields"

-- 7. resolve_inputs_finish_semantic_v1.main -----------------------------------

-- | @fraud_proofs/validation_trace/resolve_inputs_finish_semantic_v1.main@.
vtResolveInputsFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtResolveInputsFinishSemanticV1 env =
  semanticWinningActionValidator env phaseResolveInputs $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (PD.Constr auxNoAuxiliaryWitness []))
          (\pre -> pverifyResolveInputsFinishSemanticsV1 # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"
