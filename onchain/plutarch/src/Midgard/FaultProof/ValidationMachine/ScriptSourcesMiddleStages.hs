{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-machine @ScriptSources@ middle stages (stages 3, 4, 5-begin, and 6):
ports the live engine of
@onchain/aiken/lib/midgard/validation-machine/script-sources-middle-stages.ak@:

* MPF membership & address/receive helpers:
  'pmpfHas', 'pprotectedOutputAuthorizationAddr', 'pprotectedOutputAuthorization',
  'preceiveSourceSuccessorAddr', 'preceiveSourceSuccessor';
* Stage 3 (resolved-input replay):
  'pscriptSourcesReplayItem', 'pscriptSourcesStageThree';
* Stage 4 (field-2 output frontier):
  'pscriptSourcesStageFourWithSuccessor', 'pscriptSourcesStageFour';
* Stage 5 (output-proof begin):
  'pscriptSourcesOutputProofBegin' (the dead monolithic wrappers around
  unported @ledger_output_proof_v1.{step_v1,fact_attach_v1,terminal_descriptor_v1}@
  are not reached by any validator and are omitted; split on-chain execution
  uses "Midgard.Lib.LedgerOutput.Proof.Stages" and
  "Midgard.FaultProof.ValidationTrace.ScriptSourcesMiddleValidators");
* Stage 6 (mint policy & asset fold):
  'pmintFoldChunkWindow', 'pscriptSourcesBeginMintPolicyFromPayload',
  'pscriptSourcesBeginMintPolicyWithSuccessor',
  'pscriptSourcesFoldMintAssetWithSuccessor', 'pscriptSourcesStageSix'.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSourcesMiddleStages (
  -- * Rejection reason & auxiliary witness tags
  reasonOutputNonCanonical,
  reasonOutputReferenceScriptMalformed,
  reasonOutputReferenceScriptNodeLimit,
  reasonOutputReferenceScriptDepthLimit,
  reasonProtectedOutputSignerMissing,
  reasonMintDeclaredAssetLimit,
  auxResolvedInputReplayWitness,
  auxLedgerOutputProofBeginWitness,
  auxLedgerOutputProofStepWitness,
  auxLedgerOutputProofFinalizeWitness,
  auxMintFoldAssetWitness,

  -- * MPF membership & protected-output / receive helpers
  pmpfHas,
  pprotectedOutputAuthorizationAddr,
  pprotectedOutputAuthorization,
  preceiveSourceSuccessorAddr,
  preceiveSourceSuccessor,

  -- * Stage 3 (@script-sources-middle-stages.ak:55-280@)
  pscriptSourcesReplayItemFromFields,
  pscriptSourcesReplayItem,
  pscriptSourcesStageThree,

  -- * Stage 4 (@script-sources-middle-stages.ak:282-394@)
  pscriptSourcesStageFourWithSuccessor,
  pscriptSourcesStageFour,

  -- * Stage 5 begin (@script-sources-middle-stages.ak:444-482@)
  pscriptSourcesOutputProofBegin,

  -- * Stage 6 (@script-sources-middle-stages.ak:710-1046@)
  pmintFoldChunkWindow,
  pscriptSourcesBeginMintPolicyFromPayload,
  pscriptSourcesBeginMintPolicyWithSuccessor,
  pscriptSourcesFoldMintAssetFromFold,
  pscriptSourcesFoldMintAssetWithSuccessor,
  pscriptSourcesStageSix,
) where

import Midgard.FaultProof.ValidationMachine.FieldDoor (
  MachineFieldDoor (..),
  MachineFieldItem (..),
  pmachineFieldItemChunk,
  pmachineFieldItemCommitment,
  pmachineFieldItemCount,
  pmachineFieldItemLength,
  popenMachineFieldItemByCommitment,
  popenMachineVariableFieldItemByCommitment,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages (
  auxNoAuxiliaryWitness,
  auxTransactionFieldChunkWitness,
  auxTransactionRedeemerItemBeginWitness,
  pscriptSourcesControlSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.Shared (
  emptyResolutionScheduleHash,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  inputSignerAuthorizedTag,
  inputSignerProofMalformedTag,
  maxAggregateFieldPreimageBytes,
  maxTxSizeDerivedCollectionItemCount,
  pmintAssetLeafHash,
  ppaymentCredentialSignerAuthorization,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (presolutionScheduleNodeHash)
import Midgard.FaultProof.ValidationMachine.WitnessScriptSources (
  pemptyReceivePurposeScanControlData,
  pexactScriptSourcesControl,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashWorkWitness,
  phaseScriptSources,
 )
import Midgard.Lib.Cbor.BoundedItem qualified as BoundedItem
import Midgard.Lib.Cbor.FixedItemLegality (maxSerializedOutputPreimageBytes)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisEmpty,
  pisNone,
  (#&&),
  (#/=),
 )
import Midgard.Lib.LedgerOutput (
  CanonicalAddress (..),
  maxDistinctAssetCount,
  pcanonicalAddress,
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Proof.Control qualified as LopControl
import Midgard.Lib.MintOrder (pmintAssetIsValid, pmintPolicyIsValid)
import Midgard.Lib.Mpf (Collapse (Never), pcombine, psuffix, pwalk)
import Midgard.Lib.NativeTx.Codec.Heads (
  pdecodeCanonicalBytesAt,
  pdecodeCanonicalIntAt,
  pdecodeCanonicalMapHeaderAt,
  pdecodeDefiniteArrayHeaderAt,
 )
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (pverifyTxProofSourceV1)
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (
  poutputItemLeafHash,
  ppurposeLeafHash,
  preferenceSourceLeafHash,
  presolvedContextItemLeafHash,
 )
import Midgard.Lib.ValidationMerkle (pappendLeaf, pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -------------------------------------------------------------------

reasonOutputNonCanonical
  , reasonOutputReferenceScriptMalformed
  , reasonOutputReferenceScriptNodeLimit
  , reasonOutputReferenceScriptDepthLimit
  , reasonProtectedOutputSignerMissing
  , reasonMintDeclaredAssetLimit ::
    Integer
reasonOutputNonCanonical = 25
reasonOutputReferenceScriptMalformed = 26
reasonOutputReferenceScriptNodeLimit = 27
reasonOutputReferenceScriptDepthLimit = 28
reasonProtectedOutputSignerMissing = 29
reasonMintDeclaredAssetLimit = 30

auxResolvedInputReplayWitness
  , auxLedgerOutputProofBeginWitness
  , auxLedgerOutputProofStepWitness
  , auxLedgerOutputProofFinalizeWitness
  , auxMintFoldAssetWitness ::
    Integer
auxResolvedInputReplayWitness = 7
auxLedgerOutputProofBeginWitness = 29
auxLedgerOutputProofStepWitness = 30
auxLedgerOutputProofFinalizeWitness = 31
auxMintFoldAssetWitness = 35

noAuxD :: Term s PData
noAuxD = pconstant (PD.Constr auxNoAuxiliaryWitness [])

-- MPF membership & protected-output / receive helpers -------------------------

-- | @mpf_proof_v1.has(root, key, value, proof)@ (1-pass walk).
pmpfHas ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pmpfHas = phoistAcyclic $ plam $ \root key val proof ->
  plet (pblake2b_256 # key) $ \path ->
    plet (pblake2b_256 # val) $ \valHash ->
      pwalk
        Never
        path
        (\oddBit q -> pcombine (psuffix path oddBit q) valHash)
        # pconstant False
        # 0
        # proof
        #== root

-- | @protected_output_authorization@ operating directly on 'CanonicalAddress'.
pprotectedOutputAuthorizationAddr ::
  CanonicalAddress s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s PData
pprotectedOutputAuthorizationAddr addr signerCnt signerFront signerProof =
  pif
    addr.protected
    ( pif
        addr.paymentIsScript
        noSignerCheck
        ( ppaymentCredentialSignerAuthorization
            # pconstrOf 0 [pB addr.paymentHash]
            # signerCnt
            # signerFront
            # signerProof
        )
    )
    noSignerCheck
  where
    noSignerCheck =
      pif
        (pconstrTag signerProof #== 0)
        (pconstant (PD.Constr inputSignerAuthorizedTag []))
        (pconstant (PD.Constr inputSignerProofMalformedTag []))

-- | @script_sources_middle_stages.protected_output_authorization@.
pprotectedOutputAuthorization ::
  Term s (PData :--> PInteger :--> PByteString :--> PData :--> PData)
pprotectedOutputAuthorization = phoistAcyclic $ plam $ \addrD signerCnt signerFront signerProof ->
  pfieldsN 4 (pconstrFields addrD) $ \case
    [protD, _netD, payCredD, _stakeD] -> \_ ->
      pif
        (pconstrTag protD #== 1)
        (ppaymentCredentialSignerAuthorization # payCredD # signerCnt # signerFront # signerProof)
        ( pif
            (pconstrTag signerProof #== 0)
            (pconstant (PD.Constr inputSignerAuthorizedTag []))
            (pconstant (PD.Constr inputSignerProofMalformedTag []))
        )
    _ -> \_ -> perror

-- | @receive_source_successor@ operating directly on 'CanonicalAddress'.
preceiveSourceSuccessorAddr ::
  Term s PData ->
  CanonicalAddress s ->
  Term s PData
preceiveSourceSuccessorAddr scanD addr =
  pif
    (addr.protected #&& addr.paymentIsScript)
    ( pfieldsN 6 (pconstrFields scanD) $ \case
        [scD, spD, rcD, prevD, candD, dpD] -> \_ ->
          plet (pasInt # scD) $ \sc ->
            plet addr.paymentHash $ \sh ->
              pconstrOf
                0
                [ pI (sc + 1)
                , plistData # (pappendLeaf # sc # (pasList # spD) # ppurposeLeafHash 3 sc sh sh)
                , rcD
                , prevD
                , candD
                , dpD
                ]
        _ -> \_ -> perror
    )
    scanD

-- | @script_sources_middle_stages.receive_source_successor@.
preceiveSourceSuccessor :: Term s (PData :--> PData :--> PData)
preceiveSourceSuccessor = phoistAcyclic $ plam $ \scanD addrD ->
  pats [0, 2] (pconstrFields addrD) $ \case
    [protD, payCredD] ->
      pif
        (pconstrTag protD #== 1)
        ( pconstr payCredD $ \cTag cFs ->
            pif
              (cTag #== 1)
              ( pfieldsN 6 (pconstrFields scanD) $ \case
                  [scD, spD, rcD, prevD, candD, dpD] -> \_ ->
                    plet (pasInt # scD) $ \sc ->
                      plet (pasByteStr # pat 0 cFs) $ \sh ->
                        pconstrOf
                          0
                          [ pI (sc + 1)
                          , plistData # (pappendLeaf # sc # (pasList # spD) # ppurposeLeafHash 3 sc sh sh)
                          , rcD
                          , prevD
                          , candD
                          , dpD
                          ]
                  _ -> \_ -> perror
              )
              scanD
        )
        scanD
    _ -> perror

-- Control field update helper -------------------------------------------------

-- | Update selected fields of a 31-field @ScriptSourcesControlV1@ @Data@.
pupdateSsCtrl ::
  Term s PData ->
  ( [Term s PData] ->
    Term s r
  ) ->
  Term s r
pupdateSsCtrl ctrlD k = pfieldsN 31 (pconstrFields ctrlD) $ \fs _ -> k fs

-- Stage 3 (@lines 55-280@) ----------------------------------------------------

{- | Core engine of @script_sources_replay_item@ working directly on the 8
stage-3 control fields so narrow yields do not unpack or re-encode a full
31-field @ScriptSourcesControlV1@.
-}
pscriptSourcesReplayItemFromFields ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  ( Term s (PBuiltinList PData) ->
    Term s PInteger ->
    Term s (PBuiltinList PData) ->
    Term s PInteger ->
    Term s PInteger ->
    Term s (PBuiltinList PData) ->
    Term s PBool
  ) ->
  Term s PBool
pscriptSourcesReplayItemFromFields
  priorRoot
  resPeaks
  srcCntTerm
  srcPeaks
  replayCurTerm
  replayRem
  spendIdxTerm
  purpCntTerm
  purpPeaks
  srcKind
  itemIdx
  key
  nextSched
  val
  proof
  onNext =
    pif
      ( presolutionScheduleNodeHash # srcKind # itemIdx # key # nextSched #== replayRem
          #&& pmpfHas # priorRoot # key # val # proof
      )
      ( pmatch (pdecodeCommitment # val) $ \desc ->
          plet srcCntTerm $ \srcCnt ->
            plet purpCntTerm $ \purpCnt ->
              plet spendIdxTerm $ \spendIdx ->
                plet replayCurTerm $ \replayCur ->
                  pcanonicalAddress desc.address perror $ \addr ->
                    let hasRef = desc.referenceScriptLanguage #/= -1
                        nextSrcCnt = pif hasRef (srcCnt + 1) srcCnt
                        nextSrcPeaks =
                          pif
                            hasRef
                            ( pappendLeaf
                                # srcCnt
                                # srcPeaks
                                # preferenceSourceLeafHash
                                  key
                                  desc.referenceScriptLanguage
                                  desc.referenceScriptHash
                                  desc.referenceScriptTotalLength
                                  desc.referenceScriptItemCommitment
                            )
                            srcPeaks
                        addsPurpose = srcKind #== 0 #&& addr.paymentIsScript
                        nextPurpCnt = pif addsPurpose (purpCnt + 1) purpCnt
                        nextPurpPeaks =
                          pif
                            addsPurpose
                            ( pappendLeaf
                                # purpCnt
                                # purpPeaks
                                # ppurposeLeafHash 0 spendIdx addr.paymentHash key
                            )
                            purpPeaks
                        nextResPeaks =
                          pappendLeaf
                            # replayCur
                            # resPeaks
                            # presolvedContextItemLeafHash srcKind replayCur key val
                        nextSpendIdx = pif (srcKind #== 0) (spendIdx + 1) spendIdx
                     in onNext nextResPeaks nextSrcCnt nextSrcPeaks nextSpendIdx nextPurpCnt nextPurpPeaks
      )
      (pconstant False)

-- | @script_sources_middle_stages.script_sources_replay_item@.
pscriptSourcesReplayItem ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pscriptSourcesReplayItem = phoistAcyclic $ plam $ \preD witnessD ctrlD srcKind itemIdx key nextSched val proof ->
  pupdateSsCtrl ctrlD $ \case
    [ f0, f1, f2, f3, f4, f5, f6, resPeaksD, _stageD, srcCntD, srcPeaksD, f11, f12, replayCurD, replayRemD, spendIdxD, purpCntD, purpPeaksD, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30 ] ->
      pats [6, 8] (pconstrFields preD) $ \case
        [priorRootD, pcD] ->
          plet (pasInt # replayCurD) $ \replayCur ->
            pscriptSourcesReplayItemFromFields
              (pasByteStr # priorRootD)
              (pasList # resPeaksD)
              (pasInt # srcCntD)
              (pasList # srcPeaksD)
              replayCur
              (pasByteStr # replayRemD)
              (pasInt # spendIdxD)
              (pasInt # purpCntD)
              (pasList # purpPeaksD)
              srcKind
              itemIdx
              key
              nextSched
              val
              proof
              $ \nextResPeaks nextSrcCnt nextSrcPeaks nextSpendIdx nextPurpCnt nextPurpPeaks ->
                let nextCtrlD =
                      pconstrOf
                        0
                        [ f0, f1, f2, f3, f4, f5, f6, plistData # nextResPeaks, pconstant (PD.I 3), pI nextSrcCnt, plistData # nextSrcPeaks, f11, f12, pI (replayCur + 1), pB nextSched, pI nextSpendIdx, pI nextPurpCnt, plistData # nextPurpPeaks, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30 ]
                    nextCbor = pexactScriptSourcesControl # nextCtrlD
                 in pats [7, 9] (pconstrFields (pat 1 (pconstrFields witnessD))) $ \case
                      [postPhaseD, postWorkRootD] ->
                        pconstrTag postPhaseD #== pconstant phaseScriptSources
                          #&& pasByteStr # postWorkRootD #== phashWorkWitness # pconstant phaseScriptSources # (pasInt # pcD + 1) # nextCbor
                      _ -> perror
        _ -> perror
    _ -> perror

-- | @script_sources_middle_stages.script_sources_stage_three@.
pscriptSourcesStageThree :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageThree = phoistAcyclic $ plam $ \preD witnessD auxD ctrlD ->
  pupdateSsCtrl ctrlD $ \case
    [ f0, f1, f2, f3, f4, f5, f6, f7, _stageD, f9, f10, f11, f12, f13, replayRemD, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30 ] ->
      pif
        (pasByteStr # replayRemD #== pconstant emptyResolutionScheduleHash)
        ( auxD #== noAuxD
            #&& pscriptSourcesControlSuccessorIsExact
              # preD
              # witnessD
              # pconstrOf
                0
                [ f0, f1, f2, f3, f4, f5, f6, f7, pconstant (PD.I 4), f9, f10, f11, f12, f13, replayRemD, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30 ]
        )
        ( pconstr auxD $ \aTag aFs ->
            pif
              (aTag #== pconstant auxResolvedInputReplayWitness)
              ( pfieldsN 7 aFs $ \case
                  [skD, iiD, keyD, nextD, valD, proofD, _sibsD] -> \_ ->
                    pscriptSourcesReplayItem
                      # preD
                      # witnessD
                      # ctrlD
                      # (pasInt # skD)
                      # (pasInt # iiD)
                      # (pasByteStr # keyD)
                      # (pasByteStr # nextD)
                      # (pasByteStr # valD)
                      # (pasList # proofD)
                  _ -> \_ -> perror
              )
              (pconstant False)
        )
    _ -> perror

-- Stage 4 (@lines 282-394@) ---------------------------------------------------

-- | @script_sources_middle_stages.script_sources_stage_four_with_successor@.
pscriptSourcesStageFourWithSuccessor ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  (Term s PData -> Term s PBool) ->
  Term s PBool
pscriptSourcesStageFourWithSuccessor preD auxD ctrlD door grammarPolicy route successorIsExact =
  pupdateSsCtrl ctrlD $ \case
    [ f0, f1, f2, f3, f4, f5, f6, f7, stageD, f9, f10, f11, f12, f13, f14, f15, f16, f17, outCurD, outCntD, outPeaksD, outTotD, recvScanD, f23, f24, f25, f26, f27, f28, f29, f30 ] ->
      pats [2, 5] (pconstrFields preD) $ \case
        [txIdD, srcKindD] ->
          plet (pasByteStr # txIdD) $ \txId ->
            pverifyTxProofSourceV1
              (pconstrTag srcKindD)
              txId
              (pasByteStr # f0)
              (pasByteStr # f1)
              (pasByteStr # f2)
              $ \view _ ->
                plet view.body.outputsHash $ \outComm ->
                  plet (pasInt # outCurD) $ \outCur ->
                    plet (pasInt # outCntD) $ \outCnt ->
                      plet (pasInt # outTotD) $ \outTot ->
                        let stage5Ctrl =
                              pconstrOf
                                0
                                [ f0, f1, f2, f3, f4, f5, f6, f7, pconstant (PD.I 5), f9, f10, f11, f12, f13, f14, f15, f16, f17, outCurD, outCntD, outPeaksD, outTotD, recvScanD, f23, f24, f25, f26, f27, f28, f29, f30 ]
                         in pif
                              (outComm #== pconstant emptyFieldCommitment)
                              ( auxD #== noAuxD
                                  #&& outCur #== 0
                                  #&& outCnt #== 0
                                  #&& outTot #== 0
                                  #&& pisEmpty (pasList # outPeaksD)
                                  #&& recvScanD #== pemptyReceivePurposeScanControlData
                                  #&& successorIsExact stage5Ctrl
                              )
                              ( pif
                                  (0 #< outTot #&& outCnt #== outTot)
                                  ( auxD #== noAuxD
                                      #&& outCur #== 0
                                      #&& recvScanD #== pemptyReceivePurposeScanControlData
                                      #&& successorIsExact stage5Ctrl
                                  )
                                  ( pconstr auxD $ \aTag aFs ->
                                      pguard (aTag #== pconstant auxTransactionRedeemerItemBeginWitness) $
                                        pfieldsN 1 aFs $ \case
                                          [carriage] -> \_ ->
                                            popenMachineVariableFieldItemByCommitment door grammarPolicy route txId outComm 2 outCnt carriage $ \item ->
                                              plet (pmachineFieldItemCount item) $ \itemCnt ->
                                                plet (pmachineFieldItemLength item) $ \itemLen ->
                                                  plet (pif (outTot #== 0) itemCnt outTot) $ \activeTotal ->
                                                    outCur #== 0
                                                      #&& recvScanD #== pemptyReceivePurposeScanControlData
                                                      #&& 0 #< activeTotal
                                                      #&& activeTotal #<= pconstant maxTxSizeDerivedCollectionItemCount
                                                      #&& itemCnt #== activeTotal
                                                      #&& itemLen #<= pconstant maxSerializedOutputPreimageBytes
                                                      #&& successorIsExact
                                                        ( pconstrOf
                                                            0
                                                            [ f0
                                                            , f1
                                                            , f2
                                                            , f3
                                                            , f4
                                                            , f5
                                                            , f6
                                                            , f7
                                                            , stageD
                                                            , f9
                                                            , f10
                                                            , f11
                                                            , f12
                                                            , f13
                                                            , f14
                                                            , f15
                                                            , f16
                                                            , f17
                                                            , outCurD
                                                            , pI (outCnt + 1)
                                                            , plistData
                                                                # ( pappendLeaf
                                                                      # outCnt
                                                                      # (pasList # outPeaksD)
                                                                      # poutputItemLeafHash outCnt itemLen (pmachineFieldItemCommitment item)
                                                                  )
                                                            , pI activeTotal
                                                            , recvScanD
                                                            , f23
                                                            , f24
                                                            , f25
                                                            , f26
                                                            , f27
                                                            , f28
                                                            , f29
                                                            , f30
                                                            ]
                                                        )
                                          _ -> \_ -> perror
                                  )
                              )
        _ -> perror
    _ -> perror

-- | @script_sources_middle_stages.script_sources_stage_four@.
pscriptSourcesStageFour ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pscriptSourcesStageFour door preD witnessD auxD ctrlD =
  pscriptSourcesStageFourWithSuccessor
    preD
    auxD
    ctrlD
    door
    (pconstant "")
    (pconstant (PD.Constr 0 []))
    (\next -> pscriptSourcesControlSuccessorIsExact # preD # witnessD # next)

-- Stage 5 begin (@lines 444-482@) ---------------------------------------------

-- | @script_sources_middle_stages.script_sources_output_proof_begin@.
pscriptSourcesOutputProofBegin ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pscriptSourcesOutputProofBegin = phoistAcyclic $ plam $ \preD witnessD ctrlD outIdx totLen itemComm sibs ->
  pupdateSsCtrl ctrlD $ \case
    [ f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, outCurD, outCntD, outPeaksD, f21, f22, f23, f24, f25, f26, outProofD, f28, f29, f30 ] ->
      pisNone # outProofD
        #&& outIdx #== pasInt # outCurD
        #&& pverifyMembership # (pasInt # outCntD) # (pasList # outPeaksD) # outIdx # poutputItemLeafHash outIdx totLen itemComm # sibs
        #&& pscriptSourcesControlSuccessorIsExact
          # preD
          # witnessD
          # pconstrOf
            0
            [ f0
            , f1
            , f2
            , f3
            , f4
            , f5
            , f6
            , f7
            , f8
            , f9
            , f10
            , f11
            , f12
            , f13
            , f14
            , f15
            , f16
            , f17
            , outCurD
            , outCntD
            , outPeaksD
            , f21
            , f22
            , f23
            , f24
            , f25
            , f26
            , pconstrOf 0 [LopControl.ptoProofControlData (LopControl.pinitialControl # outIdx # totLen # itemComm)]
            , f28
            , f29
            , f30
            ]
    _ -> perror

-- Stage 6 (@lines 710-1046@) --------------------------------------------------

{- | @mint_fold_chunk_window@: returns @PJust (bytes, offset, chunkIndex)@
encoded in continuation-passing style to avoid boxing @MintChunkWindowV1@.
-}
pmintFoldChunkWindow ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s r ->
  (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pmintFoldChunkWindow polCur itemLen itemComm itemCur chunkProofD nextChunkProofD onNone onSome =
  plet (pdiv # itemCur # pconstant BoundedItem.chunkBytes) $ \expChunkIdx ->
    plet (BoundedItem.pchunkCount # itemLen) $ \cnt ->
      pats [1, 2, 3, 4, 5] (pconstrFields chunkProofD) $ \case
        [cpFieldD, cpItemD, cpTotD, cpIdxD, cpChunkD] ->
          pif
            ( pasInt # cpFieldD #== 5
                #&& pasInt # cpItemD #== polCur
                #&& pasInt # cpTotD #== itemLen
                #&& pasInt # cpIdxD #== expChunkIdx
                #&& BoundedItem.pverifyChunk # itemComm # chunkProofD
            )
            ( plet (itemCur - expChunkIdx * pconstant BoundedItem.chunkBytes) $ \off ->
                plet (pasByteStr # cpChunkD) $ \chunk ->
                  pif
                    (expChunkIdx + 1 #< cnt)
                    ( pconstr nextChunkProofD $ \nTag nFs ->
                        pif
                          (nTag #== 0)
                          ( plet (pat 0 nFs) $ \nextD ->
                              pats [1, 2, 3, 4, 5] (pconstrFields nextD) $ \case
                                [npFieldD, npItemD, npTotD, npIdxD, npChunkD] ->
                                  pif
                                    ( pasInt # npFieldD #== 5
                                        #&& pasInt # npItemD #== polCur
                                        #&& pasInt # npTotD #== itemLen
                                        #&& pasInt # npIdxD #== expChunkIdx + 1
                                        #&& BoundedItem.pverifyChunk # itemComm # nextD
                                    )
                                    (onSome (chunk <> pasByteStr # npChunkD) off expChunkIdx)
                                    onNone
                                _ -> perror
                          )
                          onNone
                    )
                    ( pconstr nextChunkProofD $ \nTag nFs ->
                        pif (nTag #== 1 #&& pisEmpty nFs) (onSome chunk off expChunkIdx) onNone
                    )
            )
            onNone
        _ -> perror

{- | Core engine of @script_sources_begin_mint_policy_with_successor@ working
directly on @(purposeCount, purposePeaks, mintFoldData)@ and opened item
@(itemCount, itemLength, firstChunk, itemCommitment)@ so narrow yields do not
unpack or allocate a full 31-field @ScriptSourcesControlV1@.
-}
pscriptSourcesBeginMintPolicyFromPayload ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PBool) ->
  Term s PBool
pscriptSourcesBeginMintPolicyFromPayload
  preD
  witnessD
  purpCntTerm
  purpPeaks
  mintFoldD
  polItemCntTerm
  itemLenTerm
  firstChunk
  itemCommLazy
  fieldIdx
  itemIdx
  onNext =
    pfieldsN 12 (pconstrFields mintFoldD) $ \case
      [polCntD, polCurD, prevPolD, actPolD, _iLenD, _iCommD, _iCurD, _aRemD, _paCurD, _prevAD, aCntD, aPeaksD] -> \_ ->
        pdecodeDefiniteArrayHeaderAt firstChunk 0 $ \polOff arrCnt ->
          pguard (arrCnt #== 2) $
            pdecodeCanonicalBytesAt firstChunk polOff $ \assetsHdrOff polId ->
              pdecodeCanonicalMapHeaderAt firstChunk assetsHdrOff $ \assetsOff assetCnt ->
                plet polItemCntTerm $ \polItemCnt ->
                  plet itemLenTerm $ \itemLen ->
                    plet (pasInt # polCntD) $ \polCnt ->
                      plet (pasInt # polCurD) $ \polCur ->
                        plet (pasInt # aCntD) $ \aCnt ->
                          plet (pif (polCnt #== -1) polItemCnt polCnt) $ \activePolCnt ->
                            plet
                              ( pasByteStr # actPolD #== pconstant ""
                                  #&& polCur #< activePolCnt
                                  #&& fieldIdx #== 5
                                  #&& itemIdx #== polCur
                                  #&& polItemCnt #== activePolCnt
                                  #&& polItemCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
                                  #&& assetsOff #< itemLen
                                  #&& itemLen #<= pconstant maxAggregateFieldPreimageBytes
                                  #&& pmintPolicyIsValid # (polCur #== 0) # (pasByteStr # prevPolD) # polId # assetCnt
                              )
                              $ \commonValid ->
                                pif
                                  (commonValid #&& pconstant maxDistinctAssetCount #< aCnt + assetCnt)
                                  ( prejectedSuccessorIsExact
                                      # preD
                                      # pat 1 (pconstrFields witnessD)
                                      # pconstrOf reasonMintDeclaredAssetLimit [pI polCur]
                                  )
                                  ( commonValid
                                      #&& ( plet purpCntTerm $ \purpCnt ->
                                              plet (pappendLeaf # purpCnt # purpPeaks # ppurposeLeafHash 1 polCur polId polId) $ \nextPurpPeaks ->
                                                plet
                                                  ( pconstrOf
                                                      0
                                                      [ pI activePolCnt
                                                      , polCurD
                                                      , prevPolD
                                                      , pB polId
                                                      , pI itemLen
                                                      , pB itemCommLazy
                                                      , pI assetsOff
                                                      , pI assetCnt
                                                      , pconstant (PD.I 0)
                                                      , pconstant (PD.B "")
                                                      , aCntD
                                                      , aPeaksD
                                                      ]
                                                  )
                                                  $ \nextFoldD ->
                                                    onNext (purpCnt + 1) nextPurpPeaks nextFoldD
                                          )
                                  )
      _ -> \_ -> perror

-- | @script_sources_middle_stages.script_sources_begin_mint_policy_with_successor@.
pscriptSourcesBeginMintPolicyWithSuccessor ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  MachineFieldItem s ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PData -> Term s PBool) ->
  Term s PBool
pscriptSourcesBeginMintPolicyWithSuccessor preD witnessD ctrlD item fieldIdx itemIdx successorIsExact =
  pupdateSsCtrl ctrlD $ \case
    [ f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, purpCntD, purpPeaksD, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, mintFoldD, f30 ] ->
      pscriptSourcesBeginMintPolicyFromPayload
        preD
        witnessD
        (pasInt # purpCntD)
        (pasList # purpPeaksD)
        mintFoldD
        (pmachineFieldItemCount item)
        (pmachineFieldItemLength item)
        (pmachineFieldItemChunk item 0)
        (pmachineFieldItemCommitment item)
        fieldIdx
        itemIdx
        $ \nextPurpCnt nextPurpPeaks nextFoldD ->
          successorIsExact
            ( pconstrOf
                0
                [ f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, pI nextPurpCnt, plistData # nextPurpPeaks, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, nextFoldD, f30 ]
            )
    _ -> perror

{- | Core engine of @script_sources_fold_mint_asset_with_successor@ working
directly on @mintFoldData@ so narrow yields do not unpack all 31 control fields.
-}
pscriptSourcesFoldMintAssetFromFold ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (Term s PData -> Term s PBool) ->
  Term s PBool
pscriptSourcesFoldMintAssetFromFold mintFoldD chunkProofD nextChunkProofD onNextFold =
  pfieldsN 12 (pconstrFields mintFoldD) $ \case
    [polCntD, polCurD, _prevPolD, actPolD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD] -> \_ ->
      plet (pasInt # polCurD) $ \polCur ->
        plet (pasInt # iLenD) $ \itemLen ->
          plet (pasByteStr # iCommD) $ \itemComm ->
            plet (pasInt # iCurD) $ \itemCur ->
              pmintFoldChunkWindow polCur itemLen itemComm itemCur chunkProofD nextChunkProofD perror $ \winBytes winOff chunkIdx ->
                pdecodeCanonicalBytesAt winBytes winOff $ \qtyOff assetName ->
                  pdecodeCanonicalIntAt winBytes qtyOff $ \nextWinOff qty ->
                    plet (chunkIdx * pconstant BoundedItem.chunkBytes + nextWinOff) $ \nextItemCur ->
                      plet (pasInt # aCntD) $ \aCnt ->
                        plet (aCnt + 1) $ \nextAssetCnt ->
                          plet (pasByteStr # actPolD) $ \actPol ->
                            plet (pasInt # aRemD) $ \aRem ->
                              plet (pasInt # paCurD) $ \paCur ->
                                let lastAsset = aRem #== 1
                                    commonValid =
                                      plengthBS # actPol #== 28
                                        #&& 0 #< aRem
                                        #&& 0 #<= paCur
                                        #&& pmintAssetIsValid # (paCur #== 0) # (pasByteStr # prevAD) # assetName # qty
                                        #&& nextAssetCnt #<= pconstant maxDistinctAssetCount
                                        #&& pif lastAsset (nextItemCur #== itemLen) (nextItemCur #< itemLen)
                                 in commonValid
                                      #&& ( plet (plistData # (pappendLeaf # aCnt # (pasList # aPeaksD) # (pmintAssetLeafHash # actPol # assetName # qty))) $ \nextPeaksD ->
                                              plet
                                                ( pif
                                                    lastAsset
                                                    ( pconstrOf
                                                        0
                                                        [ polCntD
                                                        , pI (polCur + 1)
                                                        , actPolD
                                                        , pconstant (PD.B "")
                                                        , pconstant (PD.I 0)
                                                        , pconstant (PD.B "")
                                                        , pconstant (PD.I 0)
                                                        , pconstant (PD.I 0)
                                                        , pconstant (PD.I 0)
                                                        , pconstant (PD.B "")
                                                        , pI nextAssetCnt
                                                        , nextPeaksD
                                                        ]
                                                    )
                                                    ( pconstrOf
                                                        0
                                                        [ polCntD
                                                        , polCurD
                                                        , _prevPolD
                                                        , actPolD
                                                        , iLenD
                                                        , iCommD
                                                        , pI nextItemCur
                                                        , pI (aRem - 1)
                                                        , pI (paCur + 1)
                                                        , pB assetName
                                                        , pI nextAssetCnt
                                                        , nextPeaksD
                                                        ]
                                                    )
                                                )
                                                onNextFold
                                          )
    _ -> \_ -> perror

-- | @script_sources_middle_stages.script_sources_fold_mint_asset_with_successor@.
pscriptSourcesFoldMintAssetWithSuccessor ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (Term s PData -> Term s PBool) ->
  Term s PBool
pscriptSourcesFoldMintAssetWithSuccessor ctrlD chunkProofD nextChunkProofD successorIsExact =
  pupdateSsCtrl ctrlD $ \case
    [ f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, mintFoldD, f30 ] ->
      pscriptSourcesFoldMintAssetFromFold mintFoldD chunkProofD nextChunkProofD $ \nextFoldD ->
        successorIsExact
          ( pconstrOf
              0
              [ f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, nextFoldD, f30 ]
          )
    _ -> perror

-- | @script_sources_middle_stages.script_sources_stage_six@.
pscriptSourcesStageSix ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pscriptSourcesStageSix door preD witnessD auxD ctrlD =
  pupdateSsCtrl ctrlD $ \case
    [ f0, f1, f2, f3, f4, f5, f6, f7, _stageD, f9, f10, f11, f12, f13, f14, f15, f16, f17, _outCurD, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, mintFoldD, f30 ] ->
      pats [2, 5] (pconstrFields preD) $ \case
        [txIdD, srcKindD] ->
          plet (pasByteStr # txIdD) $ \txId ->
            pverifyTxProofSourceV1
              (pconstrTag srcKindD)
              txId
              (pasByteStr # f0)
              (pasByteStr # f1)
              (pasByteStr # f2)
              $ \view _ ->
                pfieldsN 12 (pconstrFields mintFoldD) $ \case
                  [polCntD, polCurD, prevPolD, actPolD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD] -> \_ ->
                    plet (pasInt # polCntD) $ \polCnt ->
                      plet (pasInt # polCurD) $ \polCur ->
                        plet (pasByteStr # actPolD) $ \actPol ->
                          pif
                            (polCnt #== -1 #&& view.body.mintHash #== pconstant emptyFieldCommitment)
                            ( auxD #== noAuxD
                                #&& pscriptSourcesControlSuccessorIsExact
                                  # preD
                                  # witnessD
                                  # pconstrOf
                                    0
                                    [ f0
                                    , f1
                                    , f2
                                    , f3
                                    , f4
                                    , f5
                                    , f6
                                    , f7
                                    , pconstant (PD.I 7)
                                    , f9
                                    , f10
                                    , f11
                                    , f12
                                    , f13
                                    , f14
                                    , f15
                                    , f16
                                    , f17
                                    , pconstant (PD.I 0)
                                    , f19
                                    , f20
                                    , f21
                                    , f22
                                    , f23
                                    , f24
                                    , f25
                                    , f26
                                    , f27
                                    , f28
                                    , pconstrOf 0 [pconstant (PD.I 0), polCurD, prevPolD, actPolD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD]
                                    , f30
                                    ]
                            )
                            ( pif
                                (0 #<= polCnt #&& polCur #== polCnt #&& actPol #== pconstant "")
                                ( auxD #== noAuxD
                                    #&& pscriptSourcesControlSuccessorIsExact
                                      # preD
                                      # witnessD
                                      # pconstrOf
                                        0
                                        [ f0, f1, f2, f3, f4, f5, f6, f7, pconstant (PD.I 7), f9, f10, f11, f12, f13, f14, f15, f16, f17, pconstant (PD.I 0), f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, mintFoldD, f30 ]
                                )
                                ( pif
                                    (actPol #== pconstant "")
                                    ( pconstr auxD $ \aTag aFs ->
                                        pguard (aTag #== pconstant auxTransactionFieldChunkWitness) $
                                          pfieldsN 3 aFs $ \case
                                            [fiD, iiD, carriage] -> \_ ->
                                              popenMachineFieldItemByCommitment door txId view.body.mintHash 5 polCur carriage $ \item ->
                                                pscriptSourcesBeginMintPolicyWithSuccessor
                                                  preD
                                                  witnessD
                                                  ctrlD
                                                  item
                                                  (pasInt # fiD)
                                                  (pasInt # iiD)
                                                  (\next -> pscriptSourcesControlSuccessorIsExact # preD # witnessD # next)
                                            _ -> \_ -> perror
                                    )
                                    ( pconstr auxD $ \aTag aFs ->
                                        pguard (aTag #== pconstant auxMintFoldAssetWitness) $
                                          pfieldsN 2 aFs $ \case
                                            [cpD, ncpD] -> \_ ->
                                              pscriptSourcesFoldMintAssetWithSuccessor
                                                ctrlD
                                                cpD
                                                ncpD
                                                (\next -> pscriptSourcesControlSuccessorIsExact # preD # witnessD # next)
                                            _ -> \_ -> perror
                                    )
                                )
                            )
                  _ -> \_ -> perror
        _ -> perror
    _ -> perror
