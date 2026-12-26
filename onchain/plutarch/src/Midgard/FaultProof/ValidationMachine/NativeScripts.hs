{- | Validation-machine @NativeScripts@ phase verifiers (K102): ports 100% of
@onchain/aiken/lib/midgard/validation-machine/native-scripts.ak@ (566 lines),
re-exporting 'pscriptIntegrityControlAndStage' from
"Midgard.FaultProof.ValidationMachine.WitnessCore".

Optimization notes:
* Once @work_witness_cbor == encode_native_scripts_control_v1(control)@ holds:
  * the terminal handoff to @ScriptIntegrity@ wraps @work_witness_cbor@ directly
    via 'pencodeScriptIntegrityWitnessRaw' without re-encoding all 25 fields;
  * the native-script handoff to @PhaseANativeScripts@ uses @work_witness_cbor@
    directly as @continuation_cbor@;
  * the effectful arm replaces only the trailing 3 fields (@execution_cursor@,
    @language_bitmap@, @resolution_schedule_hash@) by slicing the verified
    22-field prefix off @work_witness_cbor@, avoiding a second 25-field +
    8-frontier re-encode.
* Direct unboxed entry points ('pverifyNativeScriptsNativeFields',
  'pverifyNativeScriptsEffectfulFields') let the split validators avoid packing
  and immediately unpacking @NativeExecutionDescriptorWitness@.
-}
module Midgard.FaultProof.ValidationMachine.NativeScripts (
  -- * Auxiliary witness tag (@validation_machine/machine_types@)
  auxNativeExecutionDescriptorWitness,

  -- * Re-exported @native-scripts.ak:25-38@
  pscriptIntegrityControlAndStage,

  -- * NativeScripts verifiers (@native-scripts.ak:221-566@)
  pverifyNativeScripts,
  pverifyNativeScriptsTerminalSemanticsV1,
  pverifyNativeScriptsNativeDescriptor,
  pverifyNativeScriptsEffectfulDescriptor,

  -- * Direct unboxed descriptor verifiers for split validators
  pverifyNativeScriptsNativeFields,
  pverifyNativeScriptsEffectfulFields,
) where

import Midgard.FaultProof.ValidationMachine.CanonicalDecode (auxNoAuxiliaryWitness)
import Midgard.FaultProof.ValidationMachine.SharedExt (maxAggregateFieldPreimageBytes)
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  NativeScriptsControl (..),
  pencodeNativeScriptsControlV1,
  pencodeScriptIntegrityWitnessRaw,
  pnativeScriptsControlFromWitness,
  pnativeScriptsControlIsWellFormed,
  pscriptIntegrityControlAndStage,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  pencodePhaseANativeScriptsScanWitness,
  pserInts,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashValidationContext,
  phashWorkWitness,
  phaseNativeScripts,
  phasePhaseANativeScripts,
  phaseScriptIntegrity,
 )
import Midgard.Lib.Cbor.BoundedItem (pverifyChunk)
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Data (
  pats,
  pconstr,
  pconstrFields,
  pfieldsN,
  pguard,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeScript.Scan (
  PVersionedScriptHeaderV1 (..),
  pversionedScriptHeaderV1,
 )
import Midgard.Lib.NativeTx.Compact.Source (ptxProofCommitmentV1)
import Midgard.Lib.ScriptProof (
  pexecutionLeafHash,
  ppurposeLeafHash,
  psourceDescriptorLeafHash,
 )
import Midgard.Lib.ValidationMerkle (
  pfrontierCommitment,
  pfrontierIsWellFormed,
  pverifyMembership,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))

-- Constants -------------------------------------------------------------------

auxNativeExecutionDescriptorWitness :: Integer
auxNativeExecutionDescriptorWitness = 33

-- Shared source binding, prefix-slicing successor, and descriptor gate --------

pwithBoundNativeScripts ::
  Term s PData ->
  Term s PData ->
  ( Term s PInteger ->
    Term s PByteString ->
    Term s PData ->
    NativeScriptsControl s ->
    Term s PBool ->
    Term s PBool
  ) ->
  Term s PBool
pwithBoundNativeScripts pre witness k =
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      plet (pasByteStr # workWitnessD) $ \workWitnessCbor ->
        pnativeScriptsControlFromWitness workWitnessCbor $ \c ->
          pats [3, 4, 5, 8] (pconstrFields pre) $ \case
            [preTxCommD, preCtxHashD, preSrcKindD, prePcD] ->
              plet (pconstrTag preSrcKindD) $ \srcKind ->
                let boundOk =
                      ptxProofCommitmentV1 srcKind c.nscCompactCbor c.nscWitnessSetCompactCbor c.nscFieldPreimageLengthsCbor #== pasByteStr # preTxCommD
                        #&& phashValidationContext c.nscContextCbor #== pasByteStr # preCtxHashD
                        #&& pnativeScriptsControlIsWellFormed c
                        #&& workWitnessCbor #== pencodeNativeScriptsControlV1 c
                 in k (pasInt # prePcD) workWitnessCbor claimedSucc c boundOk
            _ -> perror
    _ -> \_ -> error "pfieldsN 2 binds two fields"

{- | Replace only the trailing 3 fields (@execution_cursor@, @language_bitmap@,
@resolution_schedule_hash@) of a verified @encode_native_scripts_control_v1@
encoding, avoiding re-encoding the 22 earlier fields and 8 frontiers.
-}
pnativeScriptsSuccessorRaw ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s PBool
pnativeScriptsSuccessorRaw prePc workWitnessCbor claimedSucc c nextLangBmp =
  pats [7, 9] (pconstrFields claimedSucc) $ \case
    [postPhaseD, postWorkRootD] ->
      plet (plengthBS # pserInts [c.nscExecutionCursor, c.nscLanguageBitmap] + 34) $ \oldTailLen ->
        plet
          ( psliceBS # 0 # (plengthBS # workWitnessCbor - oldTailLen) # workWitnessCbor
              <> pserInts [c.nscExecutionCursor + 1, nextLangBmp]
              <> pconstant "\x58\x20"
              <> c.nscResolutionScheduleHash
          )
          $ \nextWitness ->
            pconstrTag postPhaseD #== pconstant phaseNativeScripts
              #&& pasByteStr # postWorkRootD #== phashWorkWitness # pconstant phaseNativeScripts # (prePc + 1) # nextWitness
    _ -> perror

pnextLanguageBitmap :: Term s PInteger -> Term s PInteger -> Term s PInteger
pnextLanguageBitmap langTag bmp =
  pif
    (langTag #== 3)
    (bmp + pif (pmod # bmp # 2 #== 0) 1 0)
    (bmp + pif (bmp #< 2) 2 0)

pdescriptorGate ::
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pdescriptorGate c execIdx langTag purpKind purpIdx scriptHash subject purpSibs srcIdx origKind srcKey scriptLen scriptComm srcSibs redLeaf execSibs =
  plet (ppurposeLeafHash purpKind purpIdx scriptHash subject) $ \purpLeaf ->
    plet (psourceDescriptorLeafHash (pdecode # pconstant dataBound) origKind srcKey langTag scriptHash scriptLen scriptComm) $ \srcLeaf ->
      plet (pexecutionLeafHash langTag purpLeaf srcLeaf redLeaf) $ \execLeaf ->
        execIdx #== c.nscExecutionCursor
          #&& c.nscExecutionCount #== c.nscPurposeCount
          #&& 0 #< scriptLen
          #&& scriptLen #<= pconstant maxAggregateFieldPreimageBytes
          #&& plengthBS # scriptComm #== 32
          #&& pverifyMembership # c.nscPurposeCount # c.nscPurposePeaks # execIdx # purpLeaf # purpSibs
          #&& pverifyMembership # c.nscSourceCount # c.nscSourcePeaks # srcIdx # srcLeaf # srcSibs
          #&& pverifyMembership # c.nscExecutionCount # c.nscExecutionPeaks # execIdx # execLeaf # execSibs

pnativeArm ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pnativeArm prePc workWitnessCbor claimedSucc c purpKind purpIdx scriptLen scriptComm redLeaf chunkProofD signerPeaks =
  pats [3, 4, 5] (pconstrFields chunkProofD) $ \case
    [cpTotalD, cpIdxD, cpChunkD] ->
      pmatch (pversionedScriptHeaderV1 # (pasByteStr # cpChunkD) # scriptLen) $ \case
        PNothing -> perror
        PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 hLang hOff _) ->
          redLeaf #== pconstant ""
            #&& pasInt # cpIdxD #== 0
            #&& pasInt # cpTotalD #== scriptLen
            #&& pverifyChunk # scriptComm # chunkProofD
            #&& hLang #== 0
            #&& pfrontierIsWellFormed # c.nscSignerCount # signerPeaks
            #&& pfrontierCommitment # c.nscSignerCount # signerPeaks #== c.nscSignerFrontierCommitment
            #&& pats
              [7, 9]
              (pconstrFields claimedSucc)
              ( \case
                  [postPhaseD, postWorkRootD] ->
                    pconstrTag postPhaseD #== pconstant phasePhaseANativeScripts
                      #&& pasByteStr # postWorkRootD
                      #== phashWorkWitness
                        # pconstant phasePhaseANativeScripts
                        # (prePc + 1)
                        # pencodePhaseANativeScriptsScanWitness
                          c.nscCompactCbor
                          c.nscWitnessSetCompactCbor
                          c.nscFieldPreimageLengthsCbor
                          c.nscContextCbor
                          (pblake2b_256 # workWitnessCbor)
                          1
                          1
                          0
                          0
                          scriptLen
                          scriptComm
                          hOff
                          (pconstant "")
                          0
                          0
                          (-1)
                          c.nscSignerCount
                          signerPeaks
                          workWitnessCbor
                          purpKind
                          purpIdx
                  _ -> perror
              )
    _ -> perror

peffectfulArm ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PBool
peffectfulArm prePc workWitnessCbor claimedSucc c langTag redLeaf =
  (langTag #== 3 #|| langTag #== 128)
    #&& plengthBS # redLeaf #== 32
    #&& pnativeScriptsSuccessorRaw prePc workWitnessCbor claimedSucc c (pnextLanguageBitmap langTag c.nscLanguageBitmap)

-- Public verifiers (@native-scripts.ak:221-566@) ------------------------------

-- | @validation_machine/native_scripts.verify_native_scripts@.
pverifyNativeScripts :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyNativeScripts = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pwithBoundNativeScripts pre witness $ \prePc workWitnessCbor claimedSucc c boundOk ->
    boundOk
      #&& pif
        (c.nscExecutionCursor #== c.nscExecutionCount)
        ( auxiliary #== pconstant (Constr auxNoAuxiliaryWitness [])
            #&& pats
              [7, 9]
              (pconstrFields claimedSucc)
              ( \case
                  [postPhaseD, postWorkRootD] ->
                    pconstrTag postPhaseD #== pconstant phaseScriptIntegrity
                      #&& pasByteStr # postWorkRootD
                      #== phashWorkWitness
                        # pconstant phaseScriptIntegrity
                        # (prePc + 1)
                        # (pencodeScriptIntegrityWitnessRaw # workWitnessCbor)
                  _ -> perror
              )
        )
        ( pconstr auxiliary $ \aTag aFs ->
            pguard (aTag #== pconstant auxNativeExecutionDescriptorWitness) $
              pfieldsN 17 aFs $ \case
                [execIdxD, langTagD, purpKindD, purpIdxD, scriptHashD, subjectD, purpSibsD, srcIdxD, origKindD, srcKeyD, scriptLenD, scriptCommD, srcSibsD, redLeafD, execSibsD, firstChunkOptD, signerPeaksD] -> \_ ->
                  plet (pasInt # langTagD) $ \langTag ->
                    plet (pasInt # purpKindD) $ \purpKind ->
                      plet (pasInt # purpIdxD) $ \purpIdx ->
                        plet (pasInt # scriptLenD) $ \scriptLen ->
                          plet (pasByteStr # scriptCommD) $ \scriptComm ->
                            plet (pasByteStr # redLeafD) $ \redLeaf ->
                              pdescriptorGate
                                c
                                (pasInt # execIdxD)
                                langTag
                                purpKind
                                purpIdx
                                (pasByteStr # scriptHashD)
                                (pasByteStr # subjectD)
                                (pasList # purpSibsD)
                                (pasInt # srcIdxD)
                                (pasInt # origKindD)
                                (pasByteStr # srcKeyD)
                                scriptLen
                                scriptComm
                                (pasList # srcSibsD)
                                redLeaf
                                (pasList # execSibsD)
                                #&& pif
                                  (langTag #== 0)
                                  ( pconstr firstChunkOptD $ \oTag oFs ->
                                      pguard (oTag #== 0) $
                                        pnonEmpty oFs $ \cpD moreO ->
                                          pnoMore moreO $
                                            pnativeArm prePc workWitnessCbor claimedSucc c purpKind purpIdx scriptLen scriptComm redLeaf cpD (pasList # signerPeaksD)
                                  )
                                  ( firstChunkOptD #== pconstant (Constr 1 [])
                                      #&& pisEmpty (pasList # signerPeaksD)
                                      #&& peffectfulArm prePc workWitnessCbor claimedSucc c langTag redLeaf
                                  )
                _ -> \_ -> error "pfieldsN 17 binds seventeen fields"
        )

-- | @validation_machine/native_scripts.verify_native_scripts_terminal_semantics_v1@.
-- Omits the unreachable descriptor branch so the terminal validator stays small.
pverifyNativeScriptsTerminalSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyNativeScriptsTerminalSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pwithBoundNativeScripts pre witness $ \prePc workWitnessCbor claimedSucc c boundOk ->
    boundOk
      #&& c.nscExecutionCursor #== c.nscExecutionCount
      #&& pats
        [7, 9]
        (pconstrFields claimedSucc)
        ( \case
            [postPhaseD, postWorkRootD] ->
              pconstrTag postPhaseD #== pconstant phaseScriptIntegrity
                #&& pasByteStr # postWorkRootD
                #== phashWorkWitness
                  # pconstant phaseScriptIntegrity
                  # (prePc + 1)
                  # (pencodeScriptIntegrityWitnessRaw # workWitnessCbor)
            _ -> perror
        )

-- | Direct unboxed native-descriptor verifier (avoids wrapping @NativeExecutionDescriptorWitness@).
pverifyNativeScriptsNativeFields ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyNativeScriptsNativeFields pre witness execIdx purpKind purpIdx scriptHash subject purpSibs srcIdx origKind srcKey scriptLen scriptComm srcSibs redLeaf execSibs chunkProofD signerPeaks =
  pwithBoundNativeScripts pre witness $ \prePc workWitnessCbor claimedSucc c boundOk ->
    boundOk
      #&& c.nscExecutionCursor #/= c.nscExecutionCount
      #&& pdescriptorGate c execIdx 0 purpKind purpIdx scriptHash subject purpSibs srcIdx origKind srcKey scriptLen scriptComm srcSibs redLeaf execSibs
      #&& pnativeArm prePc workWitnessCbor claimedSucc c purpKind purpIdx scriptLen scriptComm redLeaf chunkProofD signerPeaks

-- | @validation_machine/native_scripts.verify_native_scripts_native_descriptor@.
pverifyNativeScriptsNativeDescriptor :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyNativeScriptsNativeDescriptor = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pconstr auxiliary $ \aTag aFs ->
    pguard (aTag #== pconstant auxNativeExecutionDescriptorWitness) $
      pfieldsN 17 aFs $ \case
        [execIdxD, langTagD, purpKindD, purpIdxD, scriptHashD, subjectD, purpSibsD, srcIdxD, origKindD, srcKeyD, scriptLenD, scriptCommD, srcSibsD, redLeafD, execSibsD, firstChunkOptD, signerPeaksD] -> \_ ->
          pwithBoundNativeScripts pre witness $ \prePc workWitnessCbor claimedSucc c boundOk ->
            plet (pasInt # langTagD) $ \langTag ->
              plet (pasInt # purpKindD) $ \purpKind ->
                plet (pasInt # purpIdxD) $ \purpIdx ->
                  plet (pasInt # scriptLenD) $ \scriptLen ->
                    plet (pasByteStr # scriptCommD) $ \scriptComm ->
                      plet (pasByteStr # redLeafD) $ \redLeaf ->
                        boundOk
                          #&& c.nscExecutionCursor #/= c.nscExecutionCount
                          #&& pdescriptorGate c (pasInt # execIdxD) langTag purpKind purpIdx (pasByteStr # scriptHashD) (pasByteStr # subjectD) (pasList # purpSibsD) (pasInt # srcIdxD) (pasInt # origKindD) (pasByteStr # srcKeyD) scriptLen scriptComm (pasList # srcSibsD) redLeaf (pasList # execSibsD)
                          #&& langTag #== 0
                          #&& pconstr
                            firstChunkOptD
                            ( \oTag oFs ->
                                pguard (oTag #== 0) $
                                  pnonEmpty oFs $ \cpD moreO ->
                                    pnoMore moreO $
                                      pnativeArm prePc workWitnessCbor claimedSucc c purpKind purpIdx scriptLen scriptComm redLeaf cpD (pasList # signerPeaksD)
                            )
        _ -> \_ -> error "pfieldsN 17 binds seventeen fields"

-- | Direct unboxed effectful-descriptor verifier (avoids wrapping @NativeExecutionDescriptorWitness@).
pverifyNativeScriptsEffectfulFields ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyNativeScriptsEffectfulFields pre witness execIdx langTag purpKind purpIdx scriptHash subject purpSibs srcIdx origKind srcKey scriptLen scriptComm srcSibs redLeaf execSibs =
  pwithBoundNativeScripts pre witness $ \prePc workWitnessCbor claimedSucc c boundOk ->
    boundOk
      #&& c.nscExecutionCursor #/= c.nscExecutionCount
      #&& pdescriptorGate c execIdx langTag purpKind purpIdx scriptHash subject purpSibs srcIdx origKind srcKey scriptLen scriptComm srcSibs redLeaf execSibs
      #&& peffectfulArm prePc workWitnessCbor claimedSucc c langTag redLeaf

-- | @validation_machine/native_scripts.verify_native_scripts_effectful_descriptor@.
pverifyNativeScriptsEffectfulDescriptor :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyNativeScriptsEffectfulDescriptor = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pconstr auxiliary $ \aTag aFs ->
    pguard (aTag #== pconstant auxNativeExecutionDescriptorWitness) $
      pfieldsN 17 aFs $ \case
        [execIdxD, langTagD, purpKindD, purpIdxD, scriptHashD, subjectD, purpSibsD, srcIdxD, origKindD, srcKeyD, scriptLenD, scriptCommD, srcSibsD, redLeafD, execSibsD, firstChunkOptD, signerPeaksD] -> \_ ->
          pwithBoundNativeScripts pre witness $ \prePc workWitnessCbor claimedSucc c boundOk ->
            plet (pasInt # langTagD) $ \langTag ->
              plet (pasByteStr # redLeafD) $ \redLeaf ->
                boundOk
                  #&& c.nscExecutionCursor #/= c.nscExecutionCount
                  #&& pdescriptorGate c (pasInt # execIdxD) langTag (pasInt # purpKindD) (pasInt # purpIdxD) (pasByteStr # scriptHashD) (pasByteStr # subjectD) (pasList # purpSibsD) (pasInt # srcIdxD) (pasInt # origKindD) (pasByteStr # srcKeyD) (pasInt # scriptLenD) (pasByteStr # scriptCommD) (pasList # srcSibsD) redLeaf (pasList # execSibsD)
                  #&& firstChunkOptD #== pconstant (Constr 1 [])
                  #&& pisEmpty (pasList # signerPeaksD)
                  #&& peffectfulArm prePc workWitnessCbor claimedSucc c langTag redLeaf
        _ -> \_ -> error "pfieldsN 17 binds seventeen fields"
