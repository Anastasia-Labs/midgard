{- | Validation-machine @PhaseANativeScripts@ verifiers (K103): ports 100% of
@onchain/aiken/lib/midgard/validation-machine/phase-a-native-scripts.ak@ (1,689 lines).

Optimization notes:
* 'pverifyPhaseANativeItemForeignPayloadV1' opens field 6 via
  'popenMachineCertifiedFieldPayloadByCommitment', never linking bounded-item
  chunk hashing ('pfromBytes') or variable-width field walking into the foreign
  item yield validator.
* 'pverifyPhaseANativeItemNativePayloadV1' opens field 6 via
  'popenMachineVariableFieldItemByCommitment' using the already-verified
  @scriptTxWitsHash@ commitment directly (zero @Verified@/@WitnessSet@ boxing).
* 'pverifyPhaseANativeSignatureBetweenPayloadSemanticsV1' computes
  @pfrontierCommitment@ and checks 'psignerFrontierMatches' once instead of
  twice across the lower and upper signer membership proofs.
* Execution-mode script completion slices the verified 22-field prefix off
  @continuation_cbor@ and replaces only @execution_cursor + 1@ (instead of
  re-encoding all 25 fields and 8 frontiers).
-}
module Midgard.FaultProof.ValidationMachine.PhaseANativeScripts (
  -- * Rejection reason tags (@rejection_reason_v1@)
  reasonWitnessScriptHeaderMalformed,
  reasonWitnessNativeScriptMalformed,
  reasonWitnessNativeScriptNodeLimit,
  reasonWitnessNativeScriptDepthLimit,
  reasonWitnessNativeScriptFalse,
  reasonExecutionNativeScriptMalformed,
  reasonExecutionNativeScriptNodeLimit,
  reasonExecutionNativeScriptDepthLimit,
  reasonExecutionNativeScriptFalse,

  -- * Auxiliary witness tags (@validation_machine/machine_types@)
  auxTransactionFieldChunkWitness,
  auxNativeScriptTokenWitness,
  auxNativeScriptFrameWitness,

  -- * Item dispatch & yield payloads (@phase-a-native-scripts.ak:320-475@)
  pverifyPhaseANativeItemDispatchV1,
  pverifyPhaseANativeItemNativePayloadV1,
  pverifyPhaseANativeItemForeignPayloadV1,

  -- * Aggregate scanner (@phase-a-native-scripts.ak:673-782@)
  pverifyPhaseANativeScriptsScan,

  -- * Per-kind semantic verifiers (@phase-a-native-scripts.ak:784-1689@)
  pverifyPhaseANativeAdvanceSemanticsV1,
  pverifyPhaseANativeItemSemanticsV1,
  pverifyPhaseANativeTokenHeadSemanticsV1,
  pverifyPhaseANativeAllOrAnyContainerFramePayloadSemanticsV1,
  pverifyPhaseANativeAllOrAnyEmptyContainerPayloadSemanticsV1,
  pverifyPhaseANativeAtLeastContainerFramePayloadSemanticsV1,
  pverifyPhaseANativeAtLeastEmptyContainerPayloadSemanticsV1,
  pverifyPhaseANativeTimelockPayloadSemanticsV1,
  pverifyPhaseANativeSignatureEmptyPayloadSemanticsV1,
  pverifyPhaseANativeSignatureBelowFirstPayloadSemanticsV1,
  pverifyPhaseANativeSignatureAboveLastPayloadSemanticsV1,
  pverifyPhaseANativeSignatureBetweenPayloadSemanticsV1,
  pverifyPhaseANativeSignatureMembershipOrNoProofV1,
  pverifyPhaseANativeFrameSemanticsV1,
) where

import Midgard.FaultProof.ValidationMachine.CanonicalDecode (auxNoAuxiliaryWitness)
import Midgard.FaultProof.ValidationMachine.FieldDoor (
  MachineFieldDoor (..),
  pmachineFieldItemChunk,
  pmachineFieldItemCommitment,
  pmachineFieldItemCount,
  pmachineFieldItemLength,
  popenMachineCertifiedFieldPayloadByCommitment,
  popenMachineFieldItemByCommitment,
  popenMachineVariableFieldItemByCommitment,
 )
import Midgard.FaultProof.ValidationMachine.NativeScripts (pnativeScriptsSuccessorRaw)
import Midgard.FaultProof.ValidationMachine.Shared (prejectedSuccessorIsExact)
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxAggregateFieldPreimageBytes,
  maxTxSizeDerivedCollectionItemCount,
  psignerFrontierMatches,
  psignerMembershipIsValid,
  psignerNonMembershipIsValid,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  NativeScriptsControl (..),
  pnativeScriptsControlFromWitness,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  PhaseANativeScriptsControl (..),
  pencodePhaseANativeScriptsScanWitness,
  pencodePhaseAScriptPreconditionsWitness,
  pphaseANativeControlFromWitness,
  pphaseANativeControlIsBound,
  pphaseANativeControlIsBoundCarried,
  pphaseANativeContinuationIsBound,
  pphaseANativePayloadControlIsBound,
  presetPhaseANativeControl,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phasePhaseANativeScripts,
  phasePhaseAScriptPreconditions,
  phashWorkWitness,
 )
import Midgard.Lib.Cbor.BoundedItem (chunkBytes, pchunkCount, pverifyChunk)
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
  pisBare,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeScript.Scan (
  PNativeFrameResultV1 (..),
  PNativeScriptTokenHeadV1 (..),
  PNativeScriptTokenV1 (..),
  PVersionedScriptHeaderV1 (..),
  afterNode,
  maxNativeScriptDepth,
  maxNativeScriptNodes,
  pallOrAnyPayloadAtV1,
  papplyChildV1,
  patLeastPayloadAtV1,
  pemptyContainerResultV1,
  pframeForTokenV1,
  pframeFromData,
  phashFrameV1,
  psignaturePayloadAtV1,
  ptimelockPayloadAtV1,
  ptokenHeadAtV1,
  ptokenHeadIsWellFormedV1,
  pversionedScriptHeaderV1,
 )
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
 )
import Midgard.Lib.NativeTx.Compact.Source (pverifyTxProofSourceV1)
import Midgard.Lib.ScriptProof (psignerLeafHash)
import Midgard.Lib.ValidationMerkle (pfrontierCommitment, pverifyMembership)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants -------------------------------------------------------------------

reasonWitnessScriptHeaderMalformed, reasonWitnessNativeScriptMalformed :: Integer
reasonWitnessNativeScriptNodeLimit, reasonWitnessNativeScriptDepthLimit, reasonWitnessNativeScriptFalse :: Integer
reasonWitnessScriptHeaderMalformed = 9
reasonWitnessNativeScriptMalformed = 10
reasonWitnessNativeScriptNodeLimit = 11
reasonWitnessNativeScriptDepthLimit = 12
reasonWitnessNativeScriptFalse = 13

reasonExecutionNativeScriptMalformed, reasonExecutionNativeScriptNodeLimit :: Integer
reasonExecutionNativeScriptDepthLimit, reasonExecutionNativeScriptFalse :: Integer
reasonExecutionNativeScriptMalformed = 35
reasonExecutionNativeScriptNodeLimit = 36
reasonExecutionNativeScriptDepthLimit = 37
reasonExecutionNativeScriptFalse = 38

auxTransactionFieldChunkWitness, auxNativeScriptTokenWitness, auxNativeScriptFrameWitness :: Integer
auxTransactionFieldChunkWitness = 1
auxNativeScriptTokenWitness = 3
auxNativeScriptFrameWitness = 4

-- Rejection reasons & exact successors ----------------------------------------

pnativeReason :: Integer -> Integer -> PhaseANativeScriptsControl s -> Term s PData
pnativeReason execTag witTag c =
  pif
    (pinvert (c.pnscContinuationCbor #== pconstant ""))
    (pexecutionReason c execTag)
    (pwitnessReason c witTag)

pexecutionReason, pwitnessReason :: PhaseANativeScriptsControl s -> Integer -> Term s PData
pexecutionReason c tag = pconstrOf tag [pforgetData (pdata c.pnscPurposeKind), pforgetData (pdata c.pnscPurposeIndex)]
pwitnessReason c tag = pconstrOf tag [pforgetData (pdata c.pnscScriptSeen)]

pmalformedReason, pnodeLimitReason, pdepthLimitReason :: PhaseANativeScriptsControl s -> Term s PData
pmalformedReason = pnativeReason reasonExecutionNativeScriptMalformed reasonWitnessNativeScriptMalformed
pnodeLimitReason = pnativeReason reasonExecutionNativeScriptNodeLimit reasonWitnessNativeScriptNodeLimit
pdepthLimitReason = pnativeReason reasonExecutionNativeScriptDepthLimit reasonWitnessNativeScriptDepthLimit

pphaseANativeSuccessorIsExact ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PBool
pphaseANativeSuccessorIsExact pre post c =
  pats [7, 9] (pconstrFields post) $ \case
    [postPhaseD, postWorkRootD] ->
      pconstrTag postPhaseD #== pconstant phasePhaseANativeScripts
        #&& pasByteStr # postWorkRootD
        #== phashWorkWitness
          # pconstant phasePhaseANativeScripts
          # (pasInt # pat 8 (pconstrFields pre) + 1)
          # pencodePhaseANativeScriptsScanWitness
            c.pnscCompactCbor
            c.pnscWitnessSetCompactCbor
            c.pnscFieldPreimageLengthsCbor
            c.pnscContextCbor
            c.pnscResolutionScheduleHash
            c.pnscStage
            c.pnscScriptCount
            c.pnscScriptSeen
            c.pnscContainsNonNativeScript
            c.pnscItemLength
            c.pnscItemCommitment
            c.pnscCursor
            c.pnscStackRoot
            c.pnscStackDepth
            c.pnscNodeCount
            c.pnscResult
            c.pnscSignerCount
            c.pnscSignerPeaks
            c.pnscContinuationCbor
            c.pnscPurposeKind
            c.pnscPurposeIndex
    _ -> perror

pphaseANativeToPreconditionsIsExact ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PBool
pphaseANativeToPreconditionsIsExact pre post c =
  pats [7, 9] (pconstrFields post) $ \case
    [postPhaseD, postWorkRootD] ->
      pconstrTag postPhaseD #== pconstant phasePhaseAScriptPreconditions
        #&& pasByteStr # postWorkRootD
        #== phashWorkWitness
          # pconstant phasePhaseAScriptPreconditions
          # (pasInt # pat 8 (pconstrFields pre) + 1)
          # pencodePhaseAScriptPreconditionsWitness
            c.pnscCompactCbor
            c.pnscWitnessSetCompactCbor
            c.pnscFieldPreimageLengthsCbor
            c.pnscContextCbor
            c.pnscResolutionScheduleHash
            c.pnscSignerCount
            (pfrontierCommitment # c.pnscSignerCount # c.pnscSignerPeaks)
            (c.pnscContainsNonNativeScript #== 1)
            0
            0
            (pconstant "")
    _ -> perror

-- | Completing a witness script either advances the scan or starts
-- preconditions. Foreign scripts can only complete in this mode.
pcompleteWitnessScript ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
pcompleteWitnessScript pre post c scriptCnt containsNonNat =
  let scriptSeen = c.pnscScriptSeen + 1
      nextCtrl = presetPhaseANativeControl c scriptCnt scriptSeen containsNonNat
   in pif
        (scriptSeen #== scriptCnt)
        (pphaseANativeToPreconditionsIsExact pre post nextCtrl)
        (pphaseANativeSuccessorIsExact pre post nextCtrl)

-- Witness unpacking helper ----------------------------------------------------

pwithWitness ::
  Term s PData ->
  (Term s PByteString -> Term s PData -> PhaseANativeScriptsControl s -> Term s r) ->
  Term s r
pwithWitness witness k =
  pfieldsN 2 (pconstrFields witness) $ \case
    [wwD, claimedSucc] -> \_ ->
      plet (pasByteStr # wwD) $ \ww ->
        pphaseANativeControlFromWitness ww $ \c -> k ww claimedSucc c
    _ -> \_ -> error "pfieldsN 2 binds two fields"

pwithSource ::
  Term s PData ->
  PhaseANativeScriptsControl s ->
  (TxCompactView s -> NativeTxWitnessSetCompact s -> Term s PByteString -> Term s r) ->
  Term s r
pwithSource pre c k =
  pats [2, 5] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD] ->
      plet (pasByteStr # preTxIdD) $ \txId ->
        pverifyTxProofSourceV1
          (pconstrTag preSrcKindD)
          txId
          c.pnscCompactCbor
          c.pnscWitnessSetCompactCbor
          c.pnscFieldPreimageLengthsCbor
          $ \view ws -> k view ws txId
    _ -> perror

-- Chunk window authentication (@phase-a-native-scripts.ak:498-541@) -----------

pwithChunkWindow ::
  PhaseANativeScriptsControl s ->
  Term s PData ->
  Term s PData ->
  (Term s PByteString -> Term s PInteger -> Term s PBool) ->
  Term s PBool
pwithChunkWindow c chunkProofD nextChunkOptD k =
  pif
    (c.pnscCursor #== c.pnscItemLength)
    (k (pconstant "") 0)
    ( plet (pquot # c.pnscCursor # pconstant chunkBytes) $ \expIdx ->
        plet (c.pnscCursor - expIdx * pconstant chunkBytes) $ \off ->
          pats [3, 4, 5] (pconstrFields chunkProofD) $ \case
            [cpTotalD, cpIdxD, cpChunkD] ->
              pasInt # cpTotalD #== c.pnscItemLength
                #&& pasInt # cpIdxD #== expIdx
                #&& pverifyChunk # c.pnscItemCommitment # chunkProofD
                #&& pif
                  (expIdx + 1 #< pchunkCount # c.pnscItemLength)
                  ( pconstr nextChunkOptD $ \oTag oFs ->
                      pcaseInt
                        oTag
                        [ pnonEmpty oFs $ \nextD moreO ->
                            pnoMore moreO $
                              pats [3, 4, 5] (pconstrFields nextD) $ \case
                                [nTotalD, nIdxD, nChunkD] ->
                                  pasInt # nTotalD #== c.pnscItemLength
                                    #&& pasInt # nIdxD #== expIdx + 1
                                    #&& pverifyChunk # c.pnscItemCommitment # nextD
                                    #&& k (pasByteStr # cpChunkD <> pasByteStr # nChunkD) off
                                _ -> perror
                        , pnoMore oFs (pconstant False)
                        ]
                  )
                  ( pconstr nextChunkOptD $ \oTag oFs ->
                      pcaseInt oTag [pconstant False, pnoMore oFs (k (pasByteStr # cpChunkD) off)]
                  )
            _ -> perror
    )

pwithPayloadWindow ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PData ->
  Term s PData ->
  Integer ->
  Integer ->
  (Term s PByteString -> Term s PInteger -> Term s PBool) ->
  Term s PBool
pwithPayloadWindow pre witness c chunkProofD nextChunkOptD minSt maxSt k =
  pphaseANativePayloadControlIsBound pre witness c (pconstant minSt) (pconstant maxSt)
    #&& pwithChunkWindow c chunkProofD nextChunkOptD k

-- Item dispatch & yield payloads (@phase-a-native-scripts.ak:237-475@) --------

-- | @verify_phase_a_native_item_dispatch_v1@.
pverifyPhaseANativeItemDispatchV1 ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
pverifyPhaseANativeItemDispatchV1 pre witness fieldIdx itemIdx =
  pwithWitness witness $ \_ _ c ->
    pwithSource pre c $ \_ ws _ ->
      -- Stage zero excludes a continuation, so there is no inner control to verify.
      pphaseANativeControlIsBoundCarried pre witness c ws
        #&& c.pnscStage #== 0
        #&& c.pnscScriptCount #/= 0
        #&& fieldIdx #== 6
        #&& itemIdx #== c.pnscScriptSeen

-- | @verify_phase_a_native_item_native_payload_v1@.
pverifyPhaseANativeItemNativePayloadV1 ::
  Term s PData ->
  Term s PData ->
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyPhaseANativeItemNativePayloadV1 pre witness door grammarPolicy route carriage =
  pwithWitness witness $ \_ claimedSucc c ->
    pwithSource pre c $ \_ ws txId ->
      popenMachineVariableFieldItemByCommitment door grammarPolicy route txId ws.scriptTxWitsHash 6 c.pnscScriptSeen carriage $ \item ->
        plet (pmachineFieldItemCount item) $ \itemCnt ->
          plet (pmachineFieldItemLength item) $ \itemLen ->
            plet (pif (c.pnscScriptCount #== (-1)) itemCnt c.pnscScriptCount) $ \activeCnt ->
              (c.pnscScriptCount #== (-1) #|| c.pnscScriptCount #== itemCnt)
                #&& 0 #< activeCnt
                #&& activeCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
                #&& itemCnt #== activeCnt
                #&& 0 #< itemLen
                #&& itemLen #<= pconstant maxAggregateFieldPreimageBytes
                #&& pmatch
                  (pversionedScriptHeaderV1 # pmachineFieldItemChunk item 0 # itemLen)
                  ( \case
                      PNothing ->
                        prejectedSuccessorIsExact
                          # pre
                          # claimedSucc
                          # pconstrOf reasonWitnessScriptHeaderMalformed [pforgetData (pdata c.pnscScriptSeen)]
                      PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 hLang hOff _) ->
                        hLang #== 0
                          #&& pphaseANativeSuccessorIsExact
                            pre
                            claimedSucc
                            c
                              { pnscStage = 1
                              , pnscScriptCount = activeCnt
                              , pnscItemLength = itemLen
                              , pnscItemCommitment = pmachineFieldItemCommitment item
                              , pnscCursor = hOff
                              }
                  )

-- | @verify_phase_a_native_item_foreign_payload_v1@.
-- Uses 'popenMachineCertifiedFieldPayloadByCommitment' directly so the foreign
-- yield links neither bounded-item chunking nor the variable-width field walker.
pverifyPhaseANativeItemForeignPayloadV1 ::
  Term s PData ->
  Term s PData ->
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyPhaseANativeItemForeignPayloadV1 pre witness door grammarPolicy route carriage =
  pwithWitness witness $ \_ claimedSucc c ->
    pwithSource pre c $ \_ ws txId ->
      pconstr route $ \rTag rFs ->
        pguard (rTag #== 1) $
          pnonEmpty rFs $ \certIdxD _ ->
            popenMachineCertifiedFieldPayloadByCommitment door grammarPolicy (pasInt # certIdxD) txId ws.scriptTxWitsHash 6 c.pnscScriptSeen carriage $ \itemCnt itemBytes ->
              plet (plengthBS # itemBytes) $ \itemLen ->
                plet (pif (c.pnscScriptCount #== (-1)) itemCnt c.pnscScriptCount) $ \activeCnt ->
                  (c.pnscScriptCount #== (-1) #|| c.pnscScriptCount #== itemCnt)
                    #&& 0 #< activeCnt
                    #&& activeCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
                    #&& itemCnt #== activeCnt
                    #&& 0 #< itemLen
                    #&& itemLen #<= pconstant maxAggregateFieldPreimageBytes
                    #&& pmatch
                      (pversionedScriptHeaderV1 # itemBytes # itemLen)
                      ( \case
                          PNothing -> pconstant False
                          PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 hLang _ _) ->
                            hLang #/= 0
                              -- C5: the item dispatcher requires stage zero on this transition.
                              #&& pcompleteWitnessScript pre claimedSucc c activeCnt 1
                      )

-- Advance / finalize / item / frame bodies ------------------------------------

padvanceOrFinalizeScan :: Term s PData -> Term s PData -> Term s PData -> PhaseANativeScriptsControl s -> Term s PBool
padvanceOrFinalizeScan pre witness claimedSucc c =
  pwithSource pre c $ \_ ws _ ->
    pphaseANativeControlIsBoundCarried pre witness c ws
      #&& pif
        (c.pnscStage #== 2)
        ( c.pnscStackRoot #== pconstant ""
            #&& c.pnscStackDepth #== 0
            #&& pif
              (c.pnscContinuationCbor #== pconstant "")
              ( finish
                  (pwitnessReason c reasonWitnessNativeScriptMalformed)
                  (pwitnessReason c reasonWitnessNativeScriptFalse)
                  (pcompleteWitnessScript pre claimedSucc c c.pnscScriptCount c.pnscContainsNonNativeScript)
              )
              ( pnativeScriptsControlFromWitness c.pnscContinuationCbor $ \natCtrl ->
                  pphaseANativeContinuationIsBound c natCtrl
                    #&& finish
                      (pexecutionReason c reasonExecutionNativeScriptMalformed)
                      (pexecutionReason c reasonExecutionNativeScriptFalse)
                      (pnativeScriptsSuccessorRaw (pasInt # pat 8 (pconstrFields pre)) c.pnscContinuationCbor claimedSucc natCtrl natCtrl.nscLanguageBitmap)
              )
        )
        ( c.pnscStage #== 0
            #&& c.pnscScriptCount #== 0
            #&& pphaseANativeToPreconditionsIsExact pre claimedSucc c
        )
  where
    finish malformed falseResult success =
      pif
        (c.pnscCursor #/= c.pnscItemLength)
        (prejectedSuccessorIsExact # pre # claimedSucc # malformed)
        (pif (c.pnscResult #== 0) (prejectedSuccessorIsExact # pre # claimedSucc # falseResult) success)

pitemScan ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  MachineFieldDoor s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
pitemScan pre witness claimedSucc c door fieldIdx itemIdx carriage =
  pwithSource pre c $ \_ ws txId ->
    popenMachineFieldItemByCommitment door txId ws.scriptTxWitsHash 6 c.pnscScriptSeen carriage $ \item ->
      plet (pmachineFieldItemCount item) $ \itemCnt ->
        plet (pmachineFieldItemLength item) $ \itemLen ->
          plet (pif (c.pnscScriptCount #== (-1)) itemCnt c.pnscScriptCount) $ \activeCnt ->
            pphaseANativeControlIsBoundCarried pre witness c ws
              #&& c.pnscStage #== 0
              #&& c.pnscScriptCount #/= 0
              #&& (c.pnscScriptCount #== (-1) #|| c.pnscScriptCount #== itemCnt)
              #&& 0 #< activeCnt
              #&& activeCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
              #&& fieldIdx #== 6
              #&& itemIdx #== c.pnscScriptSeen
              #&& itemCnt #== activeCnt
              #&& 0 #< itemLen
              #&& itemLen #<= pconstant maxAggregateFieldPreimageBytes
              #&& pmatch
                (pversionedScriptHeaderV1 # pmachineFieldItemChunk item 0 # itemLen)
                ( \case
                    PNothing ->
                      prejectedSuccessorIsExact
                        # pre
                        # claimedSucc
                        # pconstrOf reasonWitnessScriptHeaderMalformed [pforgetData (pdata c.pnscScriptSeen)]
                    PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 hLang hOff _) ->
                      pif
                        (hLang #== 0)
                        ( pphaseANativeSuccessorIsExact
                            pre
                            claimedSucc
                            c
                              { pnscStage = 1
                              , pnscScriptCount = activeCnt
                              , pnscItemLength = itemLen
                              , pnscItemCommitment = pmachineFieldItemCommitment item
                              , pnscCursor = hOff
                              }
                        )
                        (pcompleteWitnessScript pre claimedSucc c activeCnt 1)
                )

pframeScan :: Term s PData -> Term s PData -> Term s PData -> PhaseANativeScriptsControl s -> Term s PData -> Term s PBool
pframeScan pre witness claimedSucc c frameD =
  pwithSource pre c $ \_ ws _ ->
    plet (pframeFromData frameD) $ \frame ->
      pphaseANativeControlIsBound pre witness c ws
        #&& c.pnscStage #== 2
        #&& plengthBS # c.pnscStackRoot #== 32
        #&& 0 #< c.pnscStackDepth
        #&& phashFrameV1 # frame #== c.pnscStackRoot
        #&& pmatch
          (papplyChildV1 # frame # (c.pnscResult #== 1))
          ( \case
              PNothing -> pconstant False
              PJust res -> pmatch res $ \case
                PNativeFramePending nextFrame ->
                  pphaseANativeSuccessorIsExact
                    pre
                    claimedSucc
                    c
                      { pnscStage = 1
                      , pnscStackRoot = phashFrameV1 # nextFrame
                      , pnscResult = -1
                      }
                PNativeFrameComplete tailRoot valid ->
                  pphaseANativeSuccessorIsExact
                    pre
                    claimedSucc
                    c
                      { pnscStackRoot = tailRoot
                      , pnscStackDepth = c.pnscStackDepth - 1
                      , pnscResult = pif valid 1 0
                      }
          )

-- Token-head & payload scans (@phase-a-native-scripts.ak:866-1366@) -----------

ptokenHeadScan ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PData ->
  Term s PData ->
  Term s PBool
ptokenHeadScan pre witness claimedSucc c chunkProofD nextChunkOptD =
  pwithPayloadWindow pre witness c chunkProofD nextChunkOptD 1 1 $ \wBytes wOff ->
    pmatch (ptokenHeadAtV1 # wBytes # wOff) $ \case
      PNothing -> prejectedSuccessorIsExact # pre # claimedSucc # pmalformedReason c
      PJust h -> pmatch h $ \(PNativeScriptTokenHeadV1 _ tag nextOff) ->
        pif
          (pinvert (ptokenHeadIsWellFormedV1 # h))
          (prejectedSuccessorIsExact # pre # claimedSucc # pmalformedReason c)
          ( plet (c.pnscNodeCount + 1) $ \nextNodes ->
              plet (c.pnscCursor + nextOff - wOff) $ \nextCursor ->
                pif
                  (pconstant maxNativeScriptNodes #< nextNodes)
                  (prejectedSuccessorIsExact # pre # claimedSucc # pnodeLimitReason c)
                  ( nextCursor #<= c.pnscItemLength
                      #&& pphaseANativeSuccessorIsExact
                        pre
                        claimedSucc
                        c
                          { pnscStage = tag + 3
                          , pnscCursor = nextCursor
                          , pnscNodeCount = nextNodes
                          }
                  )
          )

pcontainerFrameSuccessor ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PNativeScriptTokenV1 ->
  Term s PBool
pcontainerFrameSuccessor pre claimedSucc c tok =
  pmatch tok $ \(PNativeScriptTokenV1 _ nextOff childCnt _ _ _) ->
    0 #< childCnt
      #&& pmatch
        (pframeForTokenV1 # tok # c.pnscStackRoot)
        ( \case
            PNothing -> pconstant False
            PJust frame ->
              plet (c.pnscStackDepth + 1) $ \nextDepth ->
                pif
                  (pconstant maxNativeScriptDepth #< nextDepth)
                  (prejectedSuccessorIsExact # pre # claimedSucc # pdepthLimitReason c)
                  ( nextOff #<= c.pnscItemLength
                      #&& pphaseANativeSuccessorIsExact
                        pre
                        claimedSucc
                        c
                          { pnscStage = 1
                          , pnscCursor = nextOff
                          , pnscStackRoot = phashFrameV1 # frame
                          , pnscStackDepth = nextDepth
                          }
                  )
        )

pemptyContainerSuccessor ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PNativeScriptTokenV1 ->
  Term s PBool
pemptyContainerSuccessor pre claimedSucc c tok =
  pmatch tok $ \(PNativeScriptTokenV1 _ nextOff childCnt _ _ _) ->
    childCnt #== 0
      #&& pmatch
        (pemptyContainerResultV1 # tok)
        ( \case
            PNothing -> pconstant False
            PJust valid ->
              nextOff #<= c.pnscItemLength
                #&& pphaseANativeSuccessorIsExact
                  pre
                  claimedSucc
                  c
                    { pnscStage = 2
                    , pnscCursor = nextOff
                    , pnscResult = pif valid 1 0
                    }
        )

pallOrAnyScan ::
  (Term s PData -> Term s PData -> PhaseANativeScriptsControl s -> Term s PNativeScriptTokenV1 -> Term s PBool) ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pallOrAnyScan onTok pre witness claimedSucc c chunkProofD nextChunkOptD =
  pwithPayloadWindow pre witness c chunkProofD nextChunkOptD 4 5 $ \wBytes wOff ->
    pmatch (pallOrAnyPayloadAtV1 # wBytes # wOff # c.pnscCursor # (c.pnscStage - 3)) $ \case
      PNothing -> prejectedSuccessorIsExact # pre # claimedSucc # pmalformedReason c
      PJust tok -> onTok pre claimedSucc c tok

patLeastScan ::
  (Term s PData -> Term s PData -> PhaseANativeScriptsControl s -> Term s PNativeScriptTokenV1 -> Term s PBool) ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PData ->
  Term s PData ->
  Term s PBool
patLeastScan onTok pre witness claimedSucc c chunkProofD nextChunkOptD =
  pwithPayloadWindow pre witness c chunkProofD nextChunkOptD 6 6 $ \wBytes wOff ->
    pmatch (patLeastPayloadAtV1 # wBytes # wOff # c.pnscCursor) $ \case
      PNothing -> prejectedSuccessorIsExact # pre # claimedSucc # pmalformedReason c
      PJust tok -> onTok pre claimedSucc c tok

ptimelockScan ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PData ->
  Term s PData ->
  Term s PBool
ptimelockScan pre witness claimedSucc c chunkProofD nextChunkOptD =
  pwithSource pre c $ \view ws _ ->
    pphaseANativeControlIsBoundCarried pre witness c ws
      #&& (c.pnscStage #== 7 #|| c.pnscStage #== 8)
      #&& pwithChunkWindow
        c
        chunkProofD
        nextChunkOptD
        ( \wBytes wOff ->
            pmatch (ptimelockPayloadAtV1 # wBytes # wOff # c.pnscCursor # (c.pnscStage - 3)) $ \case
              PNothing -> prejectedSuccessorIsExact # pre # claimedSucc # pmalformedReason c
              PJust tok -> pmatch tok $ \(PNativeScriptTokenV1 kind nextOff _ _ _ slot) ->
                let valid =
                      pif
                        (kind #== pconstant afterNode)
                        (plet view.body.validityIntervalStart (\s -> 0 #<= s #&& slot #<= s))
                        (plet view.body.validityIntervalEnd (\e -> 0 #<= e #&& e #<= slot))
                 in nextOff #<= c.pnscItemLength
                      #&& pphaseANativeSuccessorIsExact
                        pre
                        claimedSucc
                        c
                          { pnscStage = 2
                          , pnscCursor = nextOff
                          , pnscResult = pif valid 1 0
                          }
        )

psignaturePayloadWith ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PData ->
  Term s PData ->
  (Term s PByteString -> PhaseANativeScriptsControl s -> (Term s PBool -> Term s PBool) -> Term s PBool) ->
  Term s PBool
psignaturePayloadWith pre witness claimedSucc c chunkProofD nextChunkOptD withSigner =
  pwithPayloadWindow pre witness c chunkProofD nextChunkOptD 3 3 $ \wBytes wOff ->
    pmatch (psignaturePayloadAtV1 # wBytes # wOff # c.pnscCursor) $ \case
      PNothing -> prejectedSuccessorIsExact # pre # claimedSucc # pmalformedReason c
      PJust tok -> pmatch tok $ \(PNativeScriptTokenV1 _ nextOff _ _ keyHash _) ->
        withSigner keyHash c $ \valid ->
          nextOff #<= c.pnscItemLength
            #&& pphaseANativeSuccessorIsExact
              pre
              claimedSucc
              c
                { pnscStage = 2
                , pnscCursor = nextOff
                , pnscResult = pif valid 1 0
                }

-- Public per-kind semantic verifiers (@phase-a-native-scripts.ak:784-1689@) ---

-- | @verify_phase_a_native_advance_semantics_v1@.
pverifyPhaseANativeAdvanceSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyPhaseANativeAdvanceSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pwithWitness witness $ \_ claimedSucc c ->
    padvanceOrFinalizeScan pre witness claimedSucc c

-- | @verify_phase_a_native_item_semantics_v1@.
pverifyPhaseANativeItemSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  MachineFieldDoor s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
pverifyPhaseANativeItemSemanticsV1 pre witness door fieldIdx itemIdx carriage =
  pwithWitness witness $ \_ claimedSucc c ->
    pitemScan pre witness claimedSucc c door fieldIdx itemIdx carriage

-- | @verify_phase_a_native_token_head_semantics_v1@.
pverifyPhaseANativeTokenHeadSemanticsV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifyPhaseANativeTokenHeadSemanticsV1 = phoistAcyclic $ plam $ \pre witness chunkProofD nextChunkOptD ->
  pwithWitness witness $ \_ claimedSucc c ->
    ptokenHeadScan pre witness claimedSucc c chunkProofD nextChunkOptD

-- | @verify_phase_a_native_all_or_any_container_frame_payload_semantics_v1@.
pverifyPhaseANativeAllOrAnyContainerFramePayloadSemanticsV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifyPhaseANativeAllOrAnyContainerFramePayloadSemanticsV1 = phoistAcyclic $ plam $ \pre witness chunkProofD nextChunkOptD ->
  pwithWitness witness $ \_ claimedSucc c ->
    pallOrAnyScan pcontainerFrameSuccessor pre witness claimedSucc c chunkProofD nextChunkOptD

-- | @verify_phase_a_native_all_or_any_empty_container_payload_semantics_v1@.
pverifyPhaseANativeAllOrAnyEmptyContainerPayloadSemanticsV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifyPhaseANativeAllOrAnyEmptyContainerPayloadSemanticsV1 = phoistAcyclic $ plam $ \pre witness chunkProofD nextChunkOptD ->
  pwithWitness witness $ \_ claimedSucc c ->
    pallOrAnyScan pemptyContainerSuccessor pre witness claimedSucc c chunkProofD nextChunkOptD

-- | @verify_phase_a_native_at_least_container_frame_payload_semantics_v1@.
pverifyPhaseANativeAtLeastContainerFramePayloadSemanticsV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifyPhaseANativeAtLeastContainerFramePayloadSemanticsV1 = phoistAcyclic $ plam $ \pre witness chunkProofD nextChunkOptD ->
  pwithWitness witness $ \_ claimedSucc c ->
    patLeastScan pcontainerFrameSuccessor pre witness claimedSucc c chunkProofD nextChunkOptD

-- | @verify_phase_a_native_at_least_empty_container_payload_semantics_v1@.
pverifyPhaseANativeAtLeastEmptyContainerPayloadSemanticsV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifyPhaseANativeAtLeastEmptyContainerPayloadSemanticsV1 = phoistAcyclic $ plam $ \pre witness chunkProofD nextChunkOptD ->
  pwithWitness witness $ \_ claimedSucc c ->
    patLeastScan pemptyContainerSuccessor pre witness claimedSucc c chunkProofD nextChunkOptD

-- | @verify_phase_a_native_timelock_payload_semantics_v1@.
pverifyPhaseANativeTimelockPayloadSemanticsV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifyPhaseANativeTimelockPayloadSemanticsV1 = phoistAcyclic $ plam $ \pre witness chunkProofD nextChunkOptD ->
  pwithWitness witness $ \_ claimedSucc c ->
    ptimelockScan pre witness claimedSucc c chunkProofD nextChunkOptD

-- | @verify_phase_a_native_signature_empty_payload_semantics_v1@.
pverifyPhaseANativeSignatureEmptyPayloadSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyPhaseANativeSignatureEmptyPayloadSemanticsV1 pre witness chunkProofD nextChunkOptD peaks =
  pwithWitness witness $ \_ claimedSucc c ->
    psignaturePayloadWith pre witness claimedSucc c chunkProofD nextChunkOptD $ \_ ctrl k ->
      ctrl.pnscSignerCount #== 0
        #&& psignerFrontierMatches # ctrl.pnscSignerCount # (pfrontierCommitment # ctrl.pnscSignerCount # ctrl.pnscSignerPeaks) # peaks
        #&& k (pconstant False)

-- | @verify_phase_a_native_signature_below_first_payload_semantics_v1@.
pverifyPhaseANativeSignatureBelowFirstPayloadSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyPhaseANativeSignatureBelowFirstPayloadSemanticsV1 pre witness chunkProofD nextChunkOptD peaks firstHash siblings =
  pwithWitness witness $ \_ claimedSucc c ->
    psignaturePayloadWith pre witness claimedSucc c chunkProofD nextChunkOptD $ \keyHash ctrl k ->
      keyHash #< firstHash
        #&& psignerMembershipIsValid
          # firstHash
          # ctrl.pnscSignerCount
          # (pfrontierCommitment # ctrl.pnscSignerCount # ctrl.pnscSignerPeaks)
          # peaks
          # 0
          # siblings
        #&& k (pconstant False)

-- | @verify_phase_a_native_signature_above_last_payload_semantics_v1@.
pverifyPhaseANativeSignatureAboveLastPayloadSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyPhaseANativeSignatureAboveLastPayloadSemanticsV1 pre witness chunkProofD nextChunkOptD peaks lastHash siblings =
  pwithWitness witness $ \_ claimedSucc c ->
    psignaturePayloadWith pre witness claimedSucc c chunkProofD nextChunkOptD $ \keyHash ctrl k ->
      0 #< ctrl.pnscSignerCount
        #&& lastHash #< keyHash
        #&& psignerMembershipIsValid
          # lastHash
          # ctrl.pnscSignerCount
          # (pfrontierCommitment # ctrl.pnscSignerCount # ctrl.pnscSignerPeaks)
          # peaks
          # (ctrl.pnscSignerCount - 1)
          # siblings
        #&& k (pconstant False)

-- | @verify_phase_a_native_signature_between_payload_semantics_v1@.
-- Validates 'psignerFrontierMatches' once across both lower and upper membership proofs.
pverifyPhaseANativeSignatureBetweenPayloadSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyPhaseANativeSignatureBetweenPayloadSemanticsV1 pre witness chunkProofD nextChunkOptD peaks lowerIdx lowerHash lowerSibs upperHash upperSibs =
  pwithWitness witness $ \_ claimedSucc c ->
    psignaturePayloadWith pre witness claimedSucc c chunkProofD nextChunkOptD $ \keyHash ctrl k ->
      0 #<= lowerIdx
        #&& lowerIdx + 1 #< ctrl.pnscSignerCount
        #&& lowerHash #< keyHash
        #&& keyHash #< upperHash
        #&& plengthBS # lowerHash #== 28
        #&& plengthBS # upperHash #== 28
        #&& psignerFrontierMatches # ctrl.pnscSignerCount # (pfrontierCommitment # ctrl.pnscSignerCount # ctrl.pnscSignerPeaks) # peaks
        #&& pverifyMembership # ctrl.pnscSignerCount # peaks # lowerIdx # psignerLeafHash lowerHash # lowerSibs
        #&& pverifyMembership # ctrl.pnscSignerCount # peaks # (lowerIdx + 1) # psignerLeafHash upperHash # upperSibs
        #&& k (pconstant False)

-- | Single-instantiated @NoSignerSetProof@ / @SignerMembershipProof@ verifier
-- for @phase_a_native_scripts_signature_membership_payload_semantic_v1@.
pverifyPhaseANativeSignatureMembershipOrNoProofV1 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PBool)
pverifyPhaseANativeSignatureMembershipOrNoProofV1 = phoistAcyclic $ plam $ \pre witness chunkProofD nextChunkOptD sigPrfD ->
  pconstr sigPrfD $ \sTag sFs ->
    pif
      (sTag #== 0 #|| sTag #== 1)
      ( pwithWitness witness $ \_ claimedSucc c ->
          psignaturePayloadWith pre witness claimedSucc c chunkProofD nextChunkOptD $ \keyHash ctrl k ->
            pif
              (sTag #== 1)
              ( pfieldsN 3 sFs $ \case
                  [peaksD, idxD, sibsD] -> \_ ->
                    plet (pfrontierCommitment # ctrl.pnscSignerCount # ctrl.pnscSignerPeaks) $ \fComm ->
                      psignerMembershipIsValid # keyHash # ctrl.pnscSignerCount # fComm # (pasList # peaksD) # (pasInt # idxD) # (pasList # sibsD)
                        #&& k (pconstant True)
                  _ -> \_ -> error "pfieldsN 3 binds three fields"
              )
              (pnoMore sFs (pconstant False))
      )
      (pconstant False)

-- | @verify_phase_a_native_frame_semantics_v1@.
pverifyPhaseANativeFrameSemanticsV1 :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyPhaseANativeFrameSemanticsV1 = phoistAcyclic $ plam $ \pre witness frameD ->
  pwithWitness witness $ \_ claimedSucc c ->
    pframeScan pre witness claimedSucc c frameD

-- Aggregate scanner (@phase-a-native-scripts.ak:673-782@) ---------------------

-- | @verify_phase_a_native_scripts_scan@.
pverifyPhaseANativeScriptsScan ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  MachineFieldDoor s ->
  Term s PBool
pverifyPhaseANativeScriptsScan pre witness auxiliary door =
  pwithWitness witness $ \_ claimedSucc c ->
    pconstr auxiliary $ \aTag aFs ->
      pif
        (aTag #== pconstant auxNoAuxiliaryWitness)
        (pnoMore aFs $ padvanceOrFinalizeScan pre witness claimedSucc c)
        ( pif
            (aTag #== pconstant auxTransactionFieldChunkWitness)
            ( pfieldsN 3 aFs $ \case
                [fiD, iiD, carriage] -> \_ -> pitemScan pre witness claimedSucc c door (pasInt # fiD) (pasInt # iiD) carriage
                _ -> \_ -> error "pfieldsN 3 binds three fields"
            )
            ( pif
                (aTag #== pconstant auxNativeScriptTokenWitness)
                ( pfieldsN 3 aFs $ \case
                    [cpD, nextCpD, sigPrfD] -> \_ ->
                      let noSigPrf = pisBare 0 # sigPrfD
                       in pif
                            (c.pnscStage #== 1)
                            (noSigPrf #&& ptokenHeadScan pre witness claimedSucc c cpD nextCpD)
                            ( pif
                                (c.pnscStage #== 3)
                                ( psignaturePayloadWith pre witness claimedSucc c cpD nextCpD $ \keyHash ctrl k ->
                                    plet (pfrontierCommitment # ctrl.pnscSignerCount # ctrl.pnscSignerPeaks) $ \fComm ->
                                      pconstr sigPrfD $ \sTag sFs ->
                                        pif
                                          (sTag #== 1)
                                          ( pfieldsN 3 sFs $ \case
                                              [pksD, idxD, sibsD] -> \_ ->
                                                psignerMembershipIsValid # keyHash # ctrl.pnscSignerCount # fComm # (pasList # pksD) # (pasInt # idxD) # (pasList # sibsD)
                                                  #&& k (pconstant True)
                                              _ -> \_ -> error "pfieldsN 3 binds three fields"
                                          )
                                          (psignerNonMembershipIsValid # keyHash # ctrl.pnscSignerCount # fComm # sigPrfD #&& k (pconstant False))
                                )
                                ( pif
                                    (c.pnscStage #== 4 #|| c.pnscStage #== 5)
                                    ( noSigPrf
                                        #&& ( pallOrAnyScan pcontainerFrameSuccessor pre witness claimedSucc c cpD nextCpD
                                                #|| pallOrAnyScan pemptyContainerSuccessor pre witness claimedSucc c cpD nextCpD
                                            )
                                    )
                                    ( pif
                                        (c.pnscStage #== 6)
                                        ( noSigPrf
                                            #&& ( patLeastScan pcontainerFrameSuccessor pre witness claimedSucc c cpD nextCpD
                                                    #|| patLeastScan pemptyContainerSuccessor pre witness claimedSucc c cpD nextCpD
                                                )
                                        )
                                        ( pif
                                            (c.pnscStage #== 7 #|| c.pnscStage #== 8)
                                            (noSigPrf #&& ptimelockScan pre witness claimedSucc c cpD nextCpD)
                                            (pconstant False)
                                        )
                                    )
                                )
                            )
                    _ -> \_ -> error "pfieldsN 3 binds three fields"
                )
                ( pif
                    (aTag #== pconstant auxNativeScriptFrameWitness)
                    (pnonEmpty aFs $ \frameD more -> pnoMore more $ pframeScan pre witness claimedSucc c frameD)
                    (pconstant False)
                )
            )
        )
