{-# LANGUAGE OverloadedStrings #-}

{- | Live CEK validation-machine verifiers from
@onchain/aiken/lib/midgard/validation-machine/cek.ak@ called by the final 7
CEK blueprint validators (P098 + P153):

* Core frame & successor checks ('pverifyCekCoreFrame',
  'pverifyCekCoreSuccessor', @cek.ak:57-178@);
* Execution selection authentication & successor checks
  ('pauthenticateCekExecutionSelection',
  'pverifyCekExecutionSelectionSuccessor', 'pverifyCekExecutionSelection',
  @cek.ak:297-665@);
* CEK finish semantic verifier ('pverifyCekFinishSemanticsV1',
  @cek.ak:2067-2089, 2203-2212@).

Optimization notes:
* 'pverifyCekFinishSemanticsV1' encodes @NativeScriptsControlV1@ once and
  reuses those bytes for both the @cek_witness_is_well_formed_v1@ check and
  the @ValueAndMint@ successor witness.
* 'pverifyCekCoreSuccessor' and 'pverifyCekExecutionSelectionSuccessor' encode
  @NativeScriptsControlV1@ at most once on the non-error successor paths, and
  'pencodeInitialCekContextControl' emits the 16-field constant stage-0 tail
  directly from compile-time byte constants without allocating a 24-field
  @CekContextControlV1@ record or linking @pencodeCekContextControlV1@.
* 'pauthenticateCekExecutionSelection' fuses @source_descriptor_leaf_hash@
  with @first_source_chunk_identity_matches@, avoiding a second CBOR decode on
  inline sources and reading the validated 2-byte big-endian output index
  directly from canonical 38-byte reference source keys.
* 'pverifyCekCoreFrame' unpacks @machine_pre@ once via 'pwithState' and
  validates all bounds through 'phashMachineState' instead of calling
  @state_is_well_formed@ separately.
-}
module Midgard.FaultProof.ValidationMachine.Cek (
  -- * Rejection reason tags (@rejection_reason_v1@)
  reasonReceivePurposePlutusV3Forbidden,
  reasonPlutusExecutionFailed,

  -- * Core step frame & successor (@cek.ak:57-178@)
  pverifyCekCoreFrame,
  pverifyCekCoreSuccessorRaw,

  -- * Execution selection (@cek.ak:445-665@)
  pauthenticateCekExecutionSelection,
  pverifyCekExecutionSelectionSuccessor,

  -- * CEK finish semantics (@cek.ak:2067-2089, 2203-2212@)
  pverifyCekFinishSemanticsV1,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.FaultProof.ValidationMachine.Shared (
  pdefiniteBytes,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxAggregateFieldPreimageBytes,
  pcekMachineStateHash,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  NativeScriptsControl (..),
  pencodeNativeScriptsControlV1,
  pnativeScriptsControlIsWellFormed,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  emptyResolutionScheduleHash,
  pserInt,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPostResolve (
  CekWitnessControl (..),
  pcekControlIsFinishV1,
  pcekWitnessControlV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  pconstrTag,
  phaseCek,
  phaseValueAndMint,
  phashValidationContext,
  phashWorkWitness,
 )
import Midgard.Lib.Cbor.BoundedItem (pverifyChunk)
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Cek.Machine.Core (
  modeHaltError,
  modeHaltSuccess,
  pstateIsWellFormed,
  pwithState,
 )
import Midgard.Lib.Cek.Proof.Machine (phashMachineState)
import Midgard.Lib.CekData (emptyDataListRoot, emptyDataPairRoot)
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
  pnoMore,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeScript.Scan (
  PVersionedScriptHeaderV1 (..),
  pversionedScriptHeaderV1,
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact.Source (ptxProofCommitmentV1)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Midgard.Lib.ScriptDecode.Record (phase2None)
import Midgard.Lib.ScriptProof (
  pexecutionLeafHash,
  pinlineSourceLeafHash,
  ppurposeLeafHash,
  preferenceSourceLeafHash,
 )
import Midgard.Lib.ValidationMerkle (pverifyMembership)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Rejection reason tags (@rejection_reason_v1@) -------------------------------

reasonReceivePurposePlutusV3Forbidden, reasonPlutusExecutionFailed :: Integer
reasonReceivePurposePlutusV3Forbidden = 40
reasonPlutusExecutionFailed = 41

-- Pre-encoded witness & stage-0 context helpers -------------------------------

-- | Compile-time constant tail of @encode_value_and_mint_witness_v1@ after @native_control@.
initialValueAndMintTail :: ByteString
initialValueAndMintTail =
  let initAccCbor = "\x84\x00\x58\x20" <> noRejectionCodeHash <> "\x00\x00"
   in "\x00"
        <> "\x58\x20"
        <> emptyResolutionScheduleHash
        <> "\x00\x00"
        <> "\x58\x20"
        <> noRejectionCodeHash
        <> "\x58\x20"
        <> emptyResolutionScheduleHash
        <> "\x00\x00\x00"
        <> BS.pack [0x58, fromIntegral (BS.length initAccCbor)]
        <> initAccCbor

-- | @encode_value_and_mint_witness_v1@ using pre-encoded @native_control_cbor@.
pencodeValueAndMintWitnessRaw :: Term s PByteString -> Term s PByteString
pencodeValueAndMintWitnessRaw encodedNative =
  pconstant "\x8b" <> pdefiniteBytes # encodedNative <> pconstant initialValueAndMintTail

-- | @encode_cek_witness_v1@ using pre-encoded @native_control_cbor@ (hoisted once).
pencodeCekWitnessRaw ::
  Term
    s
    ( PByteString
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PByteString
    )
pencodeCekWitnessRaw = phoistAcyclic $
  plam $ \encodedNative execCount ctxCtrlCbor execCur compCpu compMem activeHash cpuLim memLim progHash purpKind purpIdx ->
    pguard
      ( 0 #<= execCur
          #&& execCur #<= execCount
          #&& 0 #<= compCpu
          #&& 0 #<= compMem
          #&& (plengthBS # activeHash #== 0 #|| plengthBS # activeHash #== 32)
          #&& 0 #<= cpuLim
          #&& 0 #<= memLim
          #&& (plengthBS # progHash #== 0 #|| plengthBS # progHash #== 28)
      )
      $ plet
        ( pserialiseData
            # ( plistData
                  # ( pconsBuiltin
                        # pI execCur
                        # (pconsBuiltin # pI compCpu # (pconsBuiltin # pI compMem # pcon PNil))
                    )
              )
        )
      $ \statsCbor ->
        plet
          ( pserialiseData
              # ( plistData
                    # ( pconsBuiltin
                          # pI cpuLim
                          # ( pconsBuiltin
                                # pI memLim
                                # (pconsBuiltin # pI purpKind # (pconsBuiltin # pI purpIdx # pcon PNil))
                            )
                      )
                )
          )
          $ \tailIntsCbor ->
            (pconstant "\x8b" <> pdefiniteBytes # encodedNative)
              <> (pdefiniteBytes # ctxCtrlCbor <> (psliceBS # 1 # (plengthBS # statsCbor - 2) # statsCbor))
              <> ( (pdefiniteBytes # activeHash <> pdefiniteBytes # progHash)
                     <> (psliceBS # 1 # (plengthBS # tailIntsCbor - 2) # tailIntsCbor)
                 )

emptyListSeqCbor, emptyPairSeqCbor, emptySumCbor :: ByteString
emptyListSeqCbor = "\x84\x58\x20" <> emptyDataListRoot <> "\x00\x00\x00"
emptyPairSeqCbor = "\x84\x58\x20" <> emptyDataPairRoot <> "\x00\x00\x00"
emptySumCbor = "\x83\x40\x00\x00"

mkInitialCekContextTail :: ByteString -> ByteString
mkInitialCekContextTail observerItemsCbor =
  "\x40\x00\x00" -- f8..f10: redeemer_context_control_hash="", mem_lim=0, cpu_lim=0
    <> emptyListSeqCbor -- f11: reference_items
    <> emptyListSeqCbor -- f12: spend_items
    <> emptyListSeqCbor -- f13: output_items
    <> emptyListSeqCbor -- f14: signer_items
    <> "\x00" -- f15: observer_count=0
    <> observerItemsCbor -- f16: observer_items
    <> "\x40" -- f17: previous_observer=""
    <> emptySumCbor -- f18: observer_summary
    <> "\x00\x40" -- f19..f20: mint_cursor=0, current_mint_policy=""
    <> emptyPairSeqCbor -- f21: current_mint_assets
    <> emptyPairSeqCbor -- f22: mint_policies
    <> emptySumCbor -- f23: mint_summary

initialCekContextTailMidgard, initialCekContextTailPlutusV3 :: ByteString
initialCekContextTailMidgard = mkInitialCekContextTail emptyListSeqCbor
initialCekContextTailPlutusV3 = mkInitialCekContextTail emptyPairSeqCbor

-- | Encode stage-0 @CekContextControlV1@ directly with compile-time constant tails.
pencodeInitialCekContextControl ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
pencodeInitialCekContextControl langTag termRoot purposeKind purposeIndex scriptHash subject redeemerLeaf =
  plet pserInt $ \si ->
    plet pdefiniteBytes $ \db ->
      (pconstant "\x98\x18\x00" <> (si # langTag) <> (db # termRoot))
        <> ((si # purposeKind) <> (si # purposeIndex) <> (db # scriptHash) <> (db # subject) <> (db # redeemerLeaf))
        <> pif
          (langTag #== 128)
          (pconstant initialCekContextTailMidgard)
          (pconstant initialCekContextTailPlutusV3)

-- Core frame & successor (@cek.ak:57-178@) ------------------------------------

-- | @validation_machine/cek.verify_cek_core_frame@.
pverifyCekCoreFrame ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  CekWitnessControl s ->
  Term s PBool
pverifyCekCoreFrame pre machinePre machinePost cek =
  pats [10, 11] (pconstrFields pre) $ \case
    [preCpuD, preMemD] ->
      pwithState machinePre $ \preMode preExecIdx preFocus preEnv preCont preAux preCpu preMem ->
        plengthBS # cek.cwcActiveStateHash #== 32
          #&& plengthBS # cek.cwcProgramScriptHash #== 28
          #&& 0 #<= cek.cwcExecutionCursor
          #&& cek.cwcExecutionCursor #< cek.cwcControl.nscExecutionCount
          #&& 0 #< cek.cwcExecutionCpuLimit
          #&& 0 #< cek.cwcExecutionMemoryLimit
          #&& preExecIdx #== cek.cwcExecutionCursor
          #&& phashMachineState # preMode # preExecIdx # preFocus # preEnv # preCont # preAux # preCpu # preMem #== cek.cwcActiveStateHash
          #&& pasInt # preCpuD #== cek.cwcCompletedCpu + preCpu
          #&& pasInt # preMemD #== cek.cwcCompletedMemory + preMem
          #&& pstateIsWellFormed # machinePost
          #&& preExecIdx #== pasInt # pat 1 (pconstrFields machinePost)
    _ -> perror

{- | Verify the CEK core successor transition for @cek_core_settle.main@: keeps
raw canonical @native_control_cbor@ from the authenticated 11-item work witness
without decoding & re-encoding all 25 fields and 8 frontiers, reading only
@execution_count@ (field 20) lazily on the non-error successor branch.
-}
pverifyCekCoreSuccessorRaw ::
  Term s (PData :--> PData :--> PData :--> PBool)
pverifyCekCoreSuccessorRaw = phoistAcyclic $ plam $ \pre witness post ->
  pats [0, 1] (pconstrFields witness) $ \case
    [workWitnessD, succD] ->
      plet (pasByteStr # workWitnessD) $ \workWitness ->
        plet (pdecode # (plengthBS # workWitness) # workWitness) $ \decoded ->
          pfieldsN 11 (pasList # decoded) $ \case
            [f0, _f1, f2, f3, f4, _f5, f6, f7, f8, f9, f10] -> \more ->
              pnoMore more $
                plet (pasInt # f3) $ \compCpu ->
                  plet (pasInt # f4) $ \compMem ->
                    pats [0, 6, 7] (pconstrFields post) $ \case
                      [postModeD, postCpuD, postMemD] ->
                        plet (pasInt # postModeD) $ \postMode ->
                          plet (pasInt # postCpuD) $ \postCpu ->
                            plet (pasInt # postMemD) $ \postMem ->
                              plet (compCpu + postCpu) $ \nextCpu ->
                                plet (compMem + postMem) $ \nextMem ->
                                  pats [7, 9, 10, 11] (pconstrFields succD) $ \case
                                    [succPhaseD, succWorkRootD, succCpuD, succMemD] ->
                                      plet (pasInt # f7) $ \cpuLim ->
                                        plet (pasInt # f8) $ \memLim ->
                                          pasInt # succCpuD #== nextCpu
                                            #&& pasInt # succMemD #== nextMem
                                            #&& pif
                                              (cpuLim #< postCpu #|| memLim #< postMem #|| postMode #== pconstant modeHaltError)
                                              ( prejectedSuccessorIsExact
                                                  # pre
                                                  # succD
                                                  # pconstrOf reasonPlutusExecutionFailed [f9, f10]
                                              )
                                              ( plet (pasInt # pat 8 (pconstrFields pre) + 1) $ \nextPc ->
                                                  plet (pasByteStr # f0) $ \encodedNative ->
                                                    plet (pasInt # pat 20 (pasList # (pdecode # (plengthBS # encodedNative) # encodedNative))) $ \execCount ->
                                                      plet (pasInt # f2) $ \execCursor ->
                                                        pif
                                                          (postMode #== pconstant modeHaltSuccess)
                                                          ( plet (execCursor + 1) $ \nextCursor ->
                                                              pif
                                                                (nextCursor #== execCount)
                                                                ( pconstrTag succPhaseD #== pconstant phaseValueAndMint
                                                                    #&& pasByteStr # succWorkRootD
                                                                      #== phashWorkWitness # pconstant phaseValueAndMint # nextPc # pencodeValueAndMintWitnessRaw encodedNative
                                                                )
                                                                ( pconstrTag succPhaseD #== pconstant phaseCek
                                                                    #&& pasByteStr # succWorkRootD
                                                                      #== phashWorkWitness
                                                                        # pconstant phaseCek
                                                                        # nextPc
                                                                        # ( pencodeCekWitnessRaw
                                                                              # encodedNative
                                                                              # execCount
                                                                              # pconstant ""
                                                                              # nextCursor
                                                                              # nextCpu
                                                                              # nextMem
                                                                              # pconstant ""
                                                                              # 0
                                                                              # 0
                                                                              # pconstant ""
                                                                              # (-1)
                                                                              # (-1)
                                                                          )
                                                                )
                                                          )
                                                          ( pconstrTag succPhaseD #== pconstant phaseCek
                                                              #&& pasByteStr # succWorkRootD
                                                                #== phashWorkWitness
                                                                  # pconstant phaseCek
                                                                  # nextPc
                                                                  # ( pencodeCekWitnessRaw
                                                                        # encodedNative
                                                                        # execCount
                                                                        # pconstant ""
                                                                        # execCursor
                                                                        # compCpu
                                                                        # compMem
                                                                        # (pcekMachineStateHash # post)
                                                                        # cpuLim
                                                                        # memLim
                                                                        # (pasByteStr # f6)
                                                                        # (pasInt # f9)
                                                                        # (pasInt # f10)
                                                                    )
                                                          )
                                              )
                                    _ -> perror
                      _ -> perror
            _ -> \_ -> error "pfieldsN 11 binds eleven fields"
    _ -> perror

-- Execution selection (@cek.ak:445-665@) --------------------------------------

-- | @validation_machine/cek.authenticate_cek_execution_selection@.
pauthenticateCekExecutionSelection ::
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s PBool
pauthenticateCekExecutionSelection auxiliary control execCursor =
  pconstr auxiliary $ \aTag aFs ->
    pguard (aTag #== 11) $
      pfieldsN 16 aFs $ \case
        [eiD, ltD, pkD, piD, shD, subD, pSibsD, siD, okD, skD, stlD, sicD, sSibsD, rlD, eSibsD, fcpD] -> \_ ->
          plet (pasInt # eiD) $ \execIdx ->
            plet (pasInt # ltD) $ \langTag ->
              plet (pasInt # pkD) $ \purpKind ->
                plet (pasInt # piD) $ \purpIdx ->
                  plet (pasByteStr # shD) $ \scriptHash ->
                    plet (pasByteStr # subD) $ \subject ->
                      plet (pasInt # okD) $ \originKind ->
                        plet (pasByteStr # skD) $ \sourceKey ->
                          plet (pasInt # stlD) $ \totalLen ->
                            plet (pasByteStr # sicD) $ \itemComm ->
                              plet (pasByteStr # rlD) $ \redLeaf ->
                                pats [1, 2, 3, 4, 5] (pconstrFields fcpD) $ \case
                                  [fcpFieldD, fcpItemD, fcpTotalD, fcpIdxD, fcpChunkD] ->
                                    plet (ppurposeLeafHash purpKind purpIdx scriptHash subject) $ \purposeLeaf ->
                                      plet
                                        ( plam $ \srcLeaf expField expItem ->
                                            plet (pexecutionLeafHash langTag purposeLeaf srcLeaf redLeaf) $ \execLeaf ->
                                              pmatch (pversionedScriptHeaderV1 # (pasByteStr # fcpChunkD) # totalLen) $ \case
                                                PNothing -> perror
                                                PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 hdrLang _ _) ->
                                                  execIdx #== execCursor
                                                    #&& execCursor #< control.nscExecutionCount
                                                    #&& control.nscExecutionCount #== control.nscPurposeCount
                                                    #&& 0 #< totalLen
                                                    #&& totalLen #<= pconstant maxAggregateFieldPreimageBytes
                                                    #&& plengthBS # itemComm #== 32
                                                    #&& pasInt # fcpIdxD #== 0
                                                    #&& pasInt # fcpTotalD #== totalLen
                                                    #&& pasInt # fcpFieldD #== expField
                                                    #&& pasInt # fcpItemD #== expItem
                                                    #&& pverifyChunk # itemComm # fcpD
                                                    #&& hdrLang #== langTag
                                                    #&& pverifyMembership # control.nscPurposeCount # control.nscPurposePeaks # execIdx # purposeLeaf # (pasList # pSibsD)
                                                    #&& pverifyMembership # control.nscSourceCount # control.nscSourcePeaks # (pasInt # siD) # srcLeaf # (pasList # sSibsD)
                                                    #&& pverifyMembership # control.nscExecutionCount # control.nscExecutionPeaks # execIdx # execLeaf # (pasList # eSibsD)
                                        )
                                        $ \withSourceLeaf ->
                                          pcaseInt
                                            originKind
                                            [ -- 0: inline witness script (field 6, item = decoded source_key index)
                                              plet (pasInt # (pdecode # pconstant dataBound # sourceKey)) $ \srcKeyIdx ->
                                                pguard (0 #<= srcKeyIdx #&& pserialiseData # pI srcKeyIdx #== sourceKey) $
                                                  withSourceLeaf # pinlineSourceLeafHash srcKeyIdx langTag scriptHash totalLen itemComm # 6 # srcKeyIdx
                                            , -- 1: reference script (field 2, item = 2-byte output_index inside canonical 38-byte out-ref)
                                              plet (preferenceSourceLeafHash sourceKey langTag scriptHash totalLen itemComm) $ \refLeaf ->
                                                withSourceLeaf # refLeaf # 2 # (pbyteAt sourceKey 36 * 256 + pbyteAt sourceKey 37)
                                            ]
                                  _ -> perror
        _ -> \_ -> perror

-- | @validation_machine/cek.verify_cek_execution_selection_successor@.
pverifyCekExecutionSelectionSuccessor ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PMaybe PData) ->
  Term s PBool
pverifyCekExecutionSelectionSuccessor pre witness auxiliary control execCursor compCpu compMem mRecord =
  pconstr auxiliary $ \aTag aFs ->
    pguard (aTag #== 11) $
      pats [1, 2, 3, 4, 5, 13] aFs $ \case
        [ltD, pkD, piD, shD, subD, rlD] ->
          plet (pasInt # ltD) $ \langTag ->
            plet (pasInt # pkD) $ \purpKind ->
              plet (pasInt # piD) $ \purpIdx ->
                plet (pasByteStr # rlD) $ \redLeaf ->
                  let succD = pat 1 (pconstrFields witness)
                   in pats [8, 10, 11] (pconstrFields pre) $ \case
                        [prePcD, preCpuD, preMemD] ->
                          pats [7, 9, 10, 11] (pconstrFields succD) $ \case
                            [succPhaseD, succWorkRootD, succCpuD, succMemD] ->
                              let sameBudget = pasInt # succCpuD #== pasInt # preCpuD #&& pasInt # succMemD #== pasInt # preMemD
                                  nextPc = pasInt # prePcD + 1
                               in plet (pdelay (pencodeNativeScriptsControlV1 control)) $ \encNatThunk ->
                                    pif
                                      (langTag #== 0)
                                      ( redLeaf #== pconstant ""
                                          #&& sameBudget
                                          #&& plet
                                            (execCursor + 1)
                                            ( \nextCursor ->
                                                plet (pforce encNatThunk) $ \encodedNative ->
                                                  pif
                                                    (nextCursor #== control.nscExecutionCount)
                                                    ( pconstrTag succPhaseD #== pconstant phaseValueAndMint
                                                        #&& pasByteStr # succWorkRootD
                                                          #== phashWorkWitness # pconstant phaseValueAndMint # nextPc # pencodeValueAndMintWitnessRaw encodedNative
                                                    )
                                                    ( pconstrTag succPhaseD #== pconstant phaseCek
                                                        #&& pasByteStr # succWorkRootD
                                                          #== phashWorkWitness
                                                            # pconstant phaseCek
                                                            # nextPc
                                                            # ( pencodeCekWitnessRaw
                                                                  # encodedNative
                                                                  # control.nscExecutionCount
                                                                  # pconstant ""
                                                                  # nextCursor
                                                                  # compCpu
                                                                  # compMem
                                                                  # pconstant ""
                                                                  # 0
                                                                  # 0
                                                                  # pconstant ""
                                                                  # (-1)
                                                                  # (-1)
                                                              )
                                                    )
                                            )
                                      )
                                      ( pif
                                          (langTag #== 3 #&& purpKind #== 3)
                                          ( plengthBS # redLeaf #== 32
                                              #&& prejectedSuccessorIsExact
                                                # pre
                                                # succD
                                                # pconstrOf reasonReceivePurposePlutusV3Forbidden [pI purpKind, pI purpIdx]
                                          )
                                          ( pmatch mRecord $ \case
                                              PNothing -> perror
                                              -- S4: record is authenticated by script_decode policy NFT inside precordAt (CekRestValidators.hs).
                                              PJust record ->
                                                pconstr record $ \recTag recFs ->
                                                  pguard (recTag #== 0) $
                                                    pats [0, 3, 4] recFs $ \case
                                                      [recHashD, termRootD, phase2ClassD] ->
                                                        plet (pasByteStr # shD) $ \scriptHash ->
                                                          plengthBS # redLeaf #== 32
                                                            #&& pasByteStr # recHashD #== scriptHash
                                                            #&& sameBudget
                                                            #&& pif
                                                              (pinvert (pasInt # phase2ClassD #== pconstant phase2None))
                                                              ( prejectedSuccessorIsExact
                                                                  # pre
                                                                  # succD
                                                                  # pconstrOf reasonPlutusExecutionFailed [pI purpKind, pI purpIdx]
                                                              )
                                                              ( pconstrTag succPhaseD #== pconstant phaseCek
                                                                  #&& pasByteStr # succWorkRootD
                                                                    #== phashWorkWitness
                                                                      # pconstant phaseCek
                                                                      # nextPc
                                                                      # ( pencodeCekWitnessRaw
                                                                            # pforce encNatThunk
                                                                            # control.nscExecutionCount
                                                                            # pencodeInitialCekContextControl
                                                                              langTag
                                                                              (pasByteStr # termRootD)
                                                                              purpKind
                                                                              purpIdx
                                                                              scriptHash
                                                                              (pasByteStr # subD)
                                                                              redLeaf
                                                                            # execCursor
                                                                            # compCpu
                                                                            # compMem
                                                                            # pconstant ""
                                                                            # 0
                                                                            # 0
                                                                            # scriptHash
                                                                            # (-1)
                                                                            # (-1)
                                                                        )
                                                              )
                                                      _ -> perror
                                          )
                                      )
                            _ -> perror
                        _ -> perror
        _ -> perror

-- CEK finish semantics (@cek.ak:2067-2089, 2203-2212@) ------------------------

{- | @validation_machine/cek.verify_cek_finish_semantics_v1@.
Encodes @NativeScriptsControlV1@ once and reuses those bytes for both the
@cek_witness_is_well_formed_v1@ work-witness check and the @ValueAndMint@
successor witness.
-}
pverifyCekFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyCekFinishSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pcekWitnessControlV1 witness $ \cek ->
    let c = cek.cwcControl
     in pats [3, 4, 5, 8, 10, 11] (pconstrFields pre) $ \case
          [preTxCommD, preCtxHashD, preSrcKindD, prePcD, preCpuD, preMemD] ->
            plet (pconstrTag preSrcKindD) $ \srcKind ->
              pats [0, 1] (pconstrFields witness) $ \case
                    [workWitnessD, succD] ->
                      pats [7, 9, 10, 11] (pconstrFields succD) $ \case
                        [succPhaseD, succWorkRootD, succCpuD, succMemD] ->
                          plet (pencodeNativeScriptsControlV1 c) $ \encodedNative ->
                            ptxProofCommitmentV1
                              srcKind
                              c.nscCompactCbor
                              c.nscWitnessSetCompactCbor
                              c.nscFieldPreimageLengthsCbor
                              #== pasByteStr # preTxCommD
                              #&& phashValidationContext c.nscContextCbor #== pasByteStr # preCtxHashD
                              #&& pnativeScriptsControlIsWellFormed c
                              #&& c.nscExecutionCursor #== c.nscExecutionCount
                              #&& 0 #<= cek.cwcExecutionCursor
                              #&& cek.cwcExecutionCursor #<= c.nscExecutionCount
                              #&& 0 #<= cek.cwcCompletedCpu
                              #&& 0 #<= cek.cwcCompletedMemory
                              #&& pasByteStr # workWitnessD
                                #== ( pencodeCekWitnessRaw
                                        # encodedNative
                                        # c.nscExecutionCount
                                        # cek.cwcContextControlCbor
                                        # cek.cwcExecutionCursor
                                        # cek.cwcCompletedCpu
                                        # cek.cwcCompletedMemory
                                        # cek.cwcActiveStateHash
                                        # cek.cwcExecutionCpuLimit
                                        # cek.cwcExecutionMemoryLimit
                                        # cek.cwcProgramScriptHash
                                        # cek.cwcPurposeKind
                                        # cek.cwcPurposeIndex
                                    )
                              #&& pcekControlIsFinishV1 cek
                              #&& cek.cwcExecutionCpuLimit #== 0
                              #&& cek.cwcExecutionMemoryLimit #== 0
                              #&& cek.cwcProgramScriptHash #== pconstant ""
                              #&& pconstrTag succPhaseD #== pconstant phaseValueAndMint
                              #&& pasInt # succCpuD #== pasInt # preCpuD
                              #&& pasInt # succMemD #== pasInt # preMemD
                              #&& pasByteStr # succWorkRootD
                                #== phashWorkWitness
                                  # pconstant phaseValueAndMint
                                  # (pasInt # prePcD + 1)
                                  # pencodeValueAndMintWitnessRaw encodedNative
                        _ -> perror
                    _ -> perror
          _ -> perror
