{- | Validation-machine core witness codecs and stage control helpers
(K086-vm-shared): ports

* @onchain/aiken/lib/midgard/validation-machine/witness.ak@ (K086 slice —
  'pdecodeFrontierPeaks' [lines 1678-1700], 'NativeScriptsControl' +
  'pnativeScriptsControlFromWitness' [lines 2835-2884],
  'pencodeNativeScriptsControlV1' [lines 2886-2935],
  'pnativeResolvedContextIsWellFormed' [lines 2937-2948],
  'pnativeScriptsControlIsWellFormed' [lines 2950-2995],
  'pencodeScriptIntegrityWitnessV1', 'pencodeScriptIntegrityCompactWitnessV1',
  'pencodeScriptIntegrityWitnessSetWitnessV1',
  'pencodeScriptIntegrityFinalizeWitnessV1' [lines 2997-3047], and
  'pencodeCekWitnessV1' [lines 3581-3626]; the remaining witness codecs belong
  to @K089-vm-witness@ and @K090-vm-witness@);
* @onchain/aiken/lib/midgard/validation-machine/native-scripts.ak@ (K086 base
  slice, lines 25-38 — 'pscriptIntegrityControlAndStage'; the remaining 490
  live lines of @native-scripts.ak@ belong to @K102-vm-native@).

Also exports pre-encoded-control builders ('pencodeScriptIntegrityWitnessRaw',
'pencodeScriptIntegrityCompactWitnessRaw',
'pencodeScriptIntegrityWitnessSetWitnessRaw',
'pencodeScriptIntegrityFinalizeWitnessRaw', 'pencodeCekInitialWitnessRaw') so
'Midgard.FaultProof.ValidationMachine.ScriptIntegrity' can reuse an already
authenticated @native_control_cbor@ without encoding all 25 fields twice.
-}
module Midgard.FaultProof.ValidationMachine.WitnessCore (
  -- * Constants
  maxDistinctAssetCount,

  -- * Frontier peak decoder (@witness.ak:1678-1700@)
  pdecodeFrontierPeaks,

  -- * Native-scripts control (@witness.ak:2835-2995@)
  NativeScriptsControl (..),
  pnativeScriptsControlFromWitness,
  pnativeScriptsControlFromData,
  pnativeScriptsControlToData,
  pencodeNativeScriptsControlV1,
  pnativeResolvedContextIsWellFormed,
  pnativeResolvedContextDataIsWellFormed,
  pnativeScriptsControlIsWellFormed,

  -- * Script-integrity & CEK witness encoders (@witness.ak:2997-3047, 3581-3626@)
  pencodeScriptIntegrityWitnessRaw,
  pencodeScriptIntegrityCompactWitnessRaw,
  pencodeScriptIntegrityWitnessSetWitnessRaw,
  pencodeScriptIntegrityFinalizeWitnessRaw,
  pencodeCekInitialWitnessRaw,
  pencodeScriptIntegrityWitnessV1,
  pencodeScriptIntegrityCompactWitnessV1,
  pencodeScriptIntegrityWitnessSetWitnessV1,
  pencodeScriptIntegrityFinalizeWitnessV1,
  pencodeCekWitnessV1,

  -- * Script-integrity stage control reader (@native-scripts.ak:25-38@)
  pscriptIntegrityControlAndStage,
  pscriptIntegrityRawControlAndStage,
) where

import Midgard.FaultProof.ValidationMachine.Shared (pdefiniteBytes)
import Midgard.Lib.Cbor.Deserialise (pdecode)
import Midgard.Lib.Data (
  pats,
  pcaseList,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.ValidationMerkle (pencodeFrontier, pfrontierIsWellFormed)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants -------------------------------------------------------------------

-- | @ledger_output_v1.max_distinct_asset_count@.
maxDistinctAssetCount :: Integer
maxDistinctAssetCount = 16_384

-- Frontier peak decoder (@witness.ak:1678-1700@) ------------------------------

{- | @validation_machine/witness.decode_frontier_peaks@.
Decodes a Plutus @List [List [I height, B hash]]@ into a list of
@FrontierPeak { height, hash }@ (@Constr 0 [I height, B hash]@). Forces both
@unIData@ and @unBData@ on every peak identically to Aiken.
-}
pdecodeFrontierPeaks :: Term s (PData :--> PBuiltinList PData)
pdecodeFrontierPeaks = phoistAcyclic $ plam $ \peaksData -> go # (pasList # peaksData)
  where
    go = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pcon PNil) $ \item rest ->
        pfieldsN 2 (pasList # item) $ \case
          [hD, hashD] -> \more ->
            pnoMore more $
              plet (pasInt # hD) $ \h ->
                plet (pasByteStr # hashD) $ \hash ->
                  pconsBuiltin
                    # pconstrOf 0 [pforgetData (pdata h), pforgetData (pdata hash)]
                    # (self # rest)
          _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Native-scripts control (@witness.ak:2835-2995@) -----------------------------

-- | @NativeScriptsControlV1@ (25 fields).
data NativeScriptsControl s = NativeScriptsControl
  { nscCompactCbor :: Term s PByteString
  , nscWitnessSetCompactCbor :: Term s PByteString
  , nscFieldPreimageLengthsCbor :: Term s PByteString
  , nscContextCbor :: Term s PByteString
  , nscResolvedInputCount :: Term s PInteger
  , nscSpendInputCount :: Term s PInteger
  , nscResolvedItemPeaks :: Term s (PBuiltinList PData)
  , nscSignerCount :: Term s PInteger
  , nscSignerFrontierCommitment :: Term s PByteString
  , nscSourceCount :: Term s PInteger
  , nscSourcePeaks :: Term s (PBuiltinList PData)
  , nscRedeemerCount :: Term s PInteger
  , nscRedeemerPeaks :: Term s (PBuiltinList PData)
  , nscPurposeCount :: Term s PInteger
  , nscPurposePeaks :: Term s (PBuiltinList PData)
  , nscOutputCount :: Term s PInteger
  , nscOutputPeaks :: Term s (PBuiltinList PData)
  , nscOutputDescriptorPeaks :: Term s (PBuiltinList PData)
  , nscMintCount :: Term s PInteger
  , nscMintPeaks :: Term s (PBuiltinList PData)
  , nscExecutionCount :: Term s PInteger
  , nscExecutionPeaks :: Term s (PBuiltinList PData)
  , nscExecutionCursor :: Term s PInteger
  , nscLanguageBitmap :: Term s PInteger
  , nscResolutionScheduleHash :: Term s PByteString
  }

-- | Unpack 25 list items (from CBOR list or @Data@ constructor fields) into 'NativeScriptsControl'.
pnativeScriptsControlFromItems ::
  Bool ->
  Term s (PBuiltinList PData) ->
  (NativeScriptsControl s -> Term s r) ->
  Term s r
pnativeScriptsControlFromItems decodePeaks items k =
  pfieldsN 25 items $ \case
    [ f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24 ] -> \more ->
      let unpack =
            plet pasByteStr $ \unB ->
              plet pasInt $ \unI ->
                let peakFn = if decodePeaks then pdecodeFrontierPeaks else pasList
                 in plet peakFn $ \unP ->
                      plet (unB # f0) $ \compact ->
                        plet (unB # f1) $ \ws ->
                          plet (unB # f2) $ \lengths ->
                            plet (unB # f3) $ \ctx ->
                              plet (unI # f4) $ \resInCnt ->
                                plet (unI # f5) $ \spendInCnt ->
                                  plet (unP # f6) $ \resPeaks ->
                                    plet (unI # f7) $ \sigCnt ->
                                      plet (unB # f8) $ \sigComm ->
                                        plet (unI # f9) $ \srcCnt ->
                                          plet (unP # f10) $ \srcPeaks ->
                                            plet (unI # f11) $ \redCnt ->
                                              plet (unP # f12) $ \redPeaks ->
                                                plet (unI # f13) $ \purpCnt ->
                                                  plet (unP # f14) $ \purpPeaks ->
                                                    plet (unI # f15) $ \outCnt ->
                                                      plet (unP # f16) $ \outPeaks ->
                                                        plet (unP # f17) $ \outDescPeaks ->
                                                          plet (unI # f18) $ \mintCnt ->
                                                            plet (unP # f19) $ \mintPeaks ->
                                                              plet (unI # f20) $ \execCnt ->
                                                                plet (unP # f21) $ \execPeaks ->
                                                                  plet (unI # f22) $ \execCur ->
                                                                    plet (unI # f23) $ \langBmp ->
                                                                      plet (unB # f24) $ \schedHash ->
                                                                        k
                                                                          NativeScriptsControl
                                                                            { nscCompactCbor = compact
                                                                            , nscWitnessSetCompactCbor = ws
                                                                            , nscFieldPreimageLengthsCbor = lengths
                                                                            , nscContextCbor = ctx
                                                                            , nscResolvedInputCount = resInCnt
                                                                            , nscSpendInputCount = spendInCnt
                                                                            , nscResolvedItemPeaks = resPeaks
                                                                            , nscSignerCount = sigCnt
                                                                            , nscSignerFrontierCommitment = sigComm
                                                                            , nscSourceCount = srcCnt
                                                                            , nscSourcePeaks = srcPeaks
                                                                            , nscRedeemerCount = redCnt
                                                                            , nscRedeemerPeaks = redPeaks
                                                                            , nscPurposeCount = purpCnt
                                                                            , nscPurposePeaks = purpPeaks
                                                                            , nscOutputCount = outCnt
                                                                            , nscOutputPeaks = outPeaks
                                                                            , nscOutputDescriptorPeaks = outDescPeaks
                                                                            , nscMintCount = mintCnt
                                                                            , nscMintPeaks = mintPeaks
                                                                            , nscExecutionCount = execCnt
                                                                            , nscExecutionPeaks = execPeaks
                                                                            , nscExecutionCursor = execCur
                                                                            , nscLanguageBitmap = langBmp
                                                                            , nscResolutionScheduleHash = schedHash
                                                                            }
       in if decodePeaks then pnoMore more unpack else unpack
    _ -> \_ -> error "pfieldsN 25 binds twenty-five fields"

-- | @validation_machine/witness.native_scripts_control_from_witness@.
pnativeScriptsControlFromWitness ::
  Term s PByteString ->
  (NativeScriptsControl s -> Term s r) ->
  Term s r
pnativeScriptsControlFromWitness workWitnessCborTerm k =
  plet workWitnessCborTerm $ \workWitnessCbor ->
    plet (pdecode # (plengthBS # workWitnessCbor) # workWitnessCbor) $ \decoded ->
      pnativeScriptsControlFromItems True (pasList # decoded) k

-- | Unpack a @NativeScriptsControlV1@ @Data@ record into 'NativeScriptsControl'.
pnativeScriptsControlFromData ::
  Term s PData ->
  (NativeScriptsControl s -> Term s r) ->
  Term s r
pnativeScriptsControlFromData d = pnativeScriptsControlFromItems False (pconstrFields d)

-- | Box 'NativeScriptsControl' into its @NativeScriptsControlV1@ @Data@ wire form.
pnativeScriptsControlToData :: NativeScriptsControl s -> Term s PData
pnativeScriptsControlToData c =
  pconstrOf
    0
    [ pforgetData (pdata c.nscCompactCbor)
    , pforgetData (pdata c.nscWitnessSetCompactCbor)
    , pforgetData (pdata c.nscFieldPreimageLengthsCbor)
    , pforgetData (pdata c.nscContextCbor)
    , pforgetData (pdata c.nscResolvedInputCount)
    , pforgetData (pdata c.nscSpendInputCount)
    , plistData # c.nscResolvedItemPeaks
    , pforgetData (pdata c.nscSignerCount)
    , pforgetData (pdata c.nscSignerFrontierCommitment)
    , pforgetData (pdata c.nscSourceCount)
    , plistData # c.nscSourcePeaks
    , pforgetData (pdata c.nscRedeemerCount)
    , plistData # c.nscRedeemerPeaks
    , pforgetData (pdata c.nscPurposeCount)
    , plistData # c.nscPurposePeaks
    , pforgetData (pdata c.nscOutputCount)
    , plistData # c.nscOutputPeaks
    , plistData # c.nscOutputDescriptorPeaks
    , pforgetData (pdata c.nscMintCount)
    , plistData # c.nscMintPeaks
    , pforgetData (pdata c.nscExecutionCount)
    , plistData # c.nscExecutionPeaks
    , pforgetData (pdata c.nscExecutionCursor)
    , pforgetData (pdata c.nscLanguageBitmap)
    , pforgetData (pdata c.nscResolutionScheduleHash)
    ]

-- | Serialise a single integer as Plutus Data CBOR.
pserInt :: Term s (PInteger :--> PByteString)
pserInt = phoistAcyclic $ plam $ \n -> pserialiseData # pforgetData (pdata n)

-- | Serialise two consecutive integers as one Data list slice (strips @9f..ff@).
pserInt2 :: Term s (PInteger :--> PInteger :--> PByteString)
pserInt2 = phoistAcyclic $ plam $ \a b ->
  plet
    ( pserialiseData
        # ( plistData
              # ( pconsBuiltin
                    # pforgetData (pdata a)
                    # (pconsBuiltin # pforgetData (pdata b) # pcon PNil)
                )
          )
    )
    $ \raw -> psliceBS # 1 # (plengthBS # raw - 2) # raw

-- | @validation_machine/witness.encode_native_scripts_control_v1@.
pencodeNativeScriptsControlV1 :: NativeScriptsControl s -> Term s PByteString
pencodeNativeScriptsControlV1 c =
  plet pdefiniteBytes $ \db ->
    plet pencodeFrontier $ \ef ->
      plet pserInt $ \si ->
        ( (pconstant "\x98\x19" <> db # c.nscCompactCbor <> db # c.nscWitnessSetCompactCbor)
            <> (db # c.nscFieldPreimageLengthsCbor <> db # c.nscContextCbor)
            <> (pserInt2 # c.nscResolvedInputCount # c.nscSpendInputCount <> ef # c.nscResolvedItemPeaks)
            <> (si # c.nscSignerCount <> db # c.nscSignerFrontierCommitment)
        )
          <> ( (si # c.nscSourceCount <> ef # c.nscSourcePeaks)
                 <> (si # c.nscRedeemerCount <> ef # c.nscRedeemerPeaks)
                 <> (si # c.nscPurposeCount <> ef # c.nscPurposePeaks)
                 <> (si # c.nscOutputCount <> ef # c.nscOutputPeaks <> ef # c.nscOutputDescriptorPeaks)
             )
          <> ( (si # c.nscMintCount <> ef # c.nscMintPeaks)
                 <> (si # c.nscExecutionCount <> ef # c.nscExecutionPeaks)
                 <> (pserInt2 # c.nscExecutionCursor # c.nscLanguageBitmap <> db # c.nscResolutionScheduleHash)
             )

-- | @validation_machine/witness.native_resolved_context_is_well_formed@.
pnativeResolvedContextIsWellFormed :: NativeScriptsControl s -> Term s PBool
pnativeResolvedContextIsWellFormed c =
  plet c.nscSpendInputCount $ \spend ->
    plet c.nscResolvedInputCount $ \resolved ->
      0 #<= spend
        #&& spend #<= resolved
        #&& pfrontierIsWellFormed # resolved # c.nscResolvedItemPeaks

-- | Data-level @native_resolved_context_is_well_formed@, reading only fields 4..6.
pnativeResolvedContextDataIsWellFormed :: Term s (PData :--> PBool)
pnativeResolvedContextDataIsWellFormed = phoistAcyclic $ plam $ \d ->
  pats [4, 5, 6] (pconstrFields d) $ \case
    [resCntD, spendCntD, resPeaksD] ->
      plet (pasInt # spendCntD) $ \spend ->
        plet (pasInt # resCntD) $ \resolved ->
          0 #<= spend
            #&& spend #<= resolved
            #&& pfrontierIsWellFormed # resolved # (pasList # resPeaksD)
    _ -> perror

-- | @validation_machine/witness.native_scripts_control_is_well_formed@.
pnativeScriptsControlIsWellFormed :: NativeScriptsControl s -> Term s PBool
pnativeScriptsControlIsWellFormed c =
  0 #<= c.nscResolvedInputCount
    #&& plengthBS # c.nscResolutionScheduleHash #== 32
    #&& pnativeResolvedContextIsWellFormed c
    #&& 0 #<= c.nscSignerCount
    #&& plengthBS # c.nscSignerFrontierCommitment #== 32
    #&& pfrontierIsWellFormed # c.nscSourceCount # c.nscSourcePeaks
    #&& pfrontierIsWellFormed # c.nscRedeemerCount # c.nscRedeemerPeaks
    #&& pfrontierIsWellFormed # c.nscPurposeCount # c.nscPurposePeaks
    #&& pfrontierIsWellFormed # c.nscOutputCount # c.nscOutputPeaks
    #&& pfrontierIsWellFormed # c.nscOutputCount # c.nscOutputDescriptorPeaks
    #&& 0 #<= c.nscMintCount
    #&& c.nscMintCount #<= pconstant maxDistinctAssetCount
    #&& pfrontierIsWellFormed # c.nscMintCount # c.nscMintPeaks
    #&& pfrontierIsWellFormed # c.nscExecutionCount # c.nscExecutionPeaks
    #&& c.nscExecutionCount #== c.nscPurposeCount
    #&& 0 #<= c.nscExecutionCursor
    #&& c.nscExecutionCursor #<= c.nscExecutionCount
    #&& 0 #<= c.nscLanguageBitmap
    #&& c.nscLanguageBitmap #<= 3

-- Script-integrity & CEK witness encoders (@witness.ak:2997-3047, 3581-3626@) -

-- | Encode stage-0 script-integrity witness from already-encoded control bytes.
pencodeScriptIntegrityWitnessRaw :: Term s (PByteString :--> PByteString)
pencodeScriptIntegrityWitnessRaw = phoistAcyclic $ plam $ \ctrlBytes ->
  pconstant "\x82" <> pdefiniteBytes # ctrlBytes <> pconstant "\x00"

-- | Encode stage-1 script-integrity witness from already-encoded control bytes.
pencodeScriptIntegrityCompactWitnessRaw :: Term s (PByteString :--> PByteString)
pencodeScriptIntegrityCompactWitnessRaw = phoistAcyclic $ plam $ \ctrlBytes ->
  pconstant "\x82" <> pdefiniteBytes # ctrlBytes <> pconstant "\x01"

-- | Encode stage-2 script-integrity witness from already-encoded control bytes.
pencodeScriptIntegrityWitnessSetWitnessRaw ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PByteString)
pencodeScriptIntegrityWitnessSetWitnessRaw = phoistAcyclic $ plam $ \ctrlBytes scriptIntegrityHash witnessSetHash ->
  pguard (plengthBS # scriptIntegrityHash #== 32 #&& plengthBS # witnessSetHash #== 32) $
    (pconstant "\x84" <> pdefiniteBytes # ctrlBytes)
      <> (pconstant "\x02\x58\x20" <> scriptIntegrityHash <> pconstant "\x58\x20" <> witnessSetHash)

-- | Encode stage-3 script-integrity witness from already-encoded control bytes.
pencodeScriptIntegrityFinalizeWitnessRaw ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PByteString)
pencodeScriptIntegrityFinalizeWitnessRaw = phoistAcyclic $ plam $ \ctrlBytes scriptIntegrityHash redeemerTxWitsHash ->
  pguard (plengthBS # scriptIntegrityHash #== 32 #&& plengthBS # redeemerTxWitsHash #== 32) $
    (pconstant "\x84" <> pdefiniteBytes # ctrlBytes)
      <> (pconstant "\x03\x58\x20" <> scriptIntegrityHash <> pconstant "\x58\x20" <> redeemerTxWitsHash)

{- | Encode initial CEK witness (@encode_cek_witness_v1(control, "", 0, 0, 0,
"", 0, 0, "", -1, -1)@) from already-encoded control bytes, keeping the
@0 <= execution_count@ check.
-}
pencodeCekInitialWitnessRaw :: Term s (PByteString :--> PInteger :--> PByteString)
pencodeCekInitialWitnessRaw = phoistAcyclic $ plam $ \ctrlBytes execCount ->
  pguard (0 #<= execCount) $
    pconstant "\x8b" <> pdefiniteBytes # ctrlBytes <> pconstant "\x40\x00\x00\x00\x40\x40\x00\x00\x20\x20"

-- | @validation_machine/witness.encode_script_integrity_witness_v1@.
pencodeScriptIntegrityWitnessV1 :: NativeScriptsControl s -> Term s PByteString
pencodeScriptIntegrityWitnessV1 c = pencodeScriptIntegrityWitnessRaw # pencodeNativeScriptsControlV1 c

-- | @validation_machine/witness.encode_script_integrity_compact_witness_v1@.
pencodeScriptIntegrityCompactWitnessV1 :: NativeScriptsControl s -> Term s PByteString
pencodeScriptIntegrityCompactWitnessV1 c = pencodeScriptIntegrityCompactWitnessRaw # pencodeNativeScriptsControlV1 c

-- | @validation_machine/witness.encode_script_integrity_witness_set_witness_v1@.
pencodeScriptIntegrityWitnessSetWitnessV1 ::
  NativeScriptsControl s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
pencodeScriptIntegrityWitnessSetWitnessV1 c scriptIntegrityHash witnessSetHash =
  pencodeScriptIntegrityWitnessSetWitnessRaw # pencodeNativeScriptsControlV1 c # scriptIntegrityHash # witnessSetHash

-- | @validation_machine/witness.encode_script_integrity_finalize_witness_v1@.
pencodeScriptIntegrityFinalizeWitnessV1 ::
  NativeScriptsControl s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
pencodeScriptIntegrityFinalizeWitnessV1 c scriptIntegrityHash redeemerTxWitsHash =
  pencodeScriptIntegrityFinalizeWitnessRaw # pencodeNativeScriptsControlV1 c # scriptIntegrityHash # redeemerTxWitsHash

{- | @validation_machine/witness.encode_cek_witness_v1@.
Note the wire order: @program_script_hash@ is encoded immediately after
@active_state_hash@ and BEFORE @execution_cpu_limit@ and @execution_memory_limit@
(matching @witness.ak:3612-3625@).
-}
pencodeCekWitnessV1 ::
  NativeScriptsControl s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString
pencodeCekWitnessV1 c ctxCtrlCbor execCurTerm compCpuTerm compMemTerm activeHashTerm cpuLimTerm memLimTerm progHashTerm purpKindTerm purpIdxTerm =
  plet execCurTerm $ \execCur ->
    plet compCpuTerm $ \compCpu ->
      plet compMemTerm $ \compMem ->
        plet activeHashTerm $ \activeHash ->
          plet cpuLimTerm $ \cpuLim ->
            plet memLimTerm $ \memLim ->
              plet progHashTerm $ \progHash ->
                pguard
                  ( 0 #<= execCur
                      #&& execCur #<= c.nscExecutionCount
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
                                    # pforgetData (pdata execCur)
                                    # ( pconsBuiltin
                                          # pforgetData (pdata compCpu)
                                          # (pconsBuiltin # pforgetData (pdata compMem) # pcon PNil)
                                      )
                                )
                          )
                    )
                  $ \statsCbor ->
                    plet
                      ( pserialiseData
                          # ( plistData
                                # ( pconsBuiltin
                                      # pforgetData (pdata cpuLim)
                                      # ( pconsBuiltin
                                            # pforgetData (pdata memLim)
                                            # ( pconsBuiltin
                                                  # pforgetData (pdata purpKindTerm)
                                                  # (pconsBuiltin # pforgetData (pdata purpIdxTerm) # pcon PNil)
                                              )
                                        )
                                  )
                            )
                      )
                      $ \tailIntsCbor ->
                        (pconstant "\x8b" <> pdefiniteBytes # pencodeNativeScriptsControlV1 c)
                          <> (pdefiniteBytes # ctxCtrlCbor <> (psliceBS # 1 # (plengthBS # statsCbor - 2) # statsCbor))
                          <> ( (pdefiniteBytes # activeHash <> pdefiniteBytes # progHash)
                                 <> (psliceBS # 1 # (plengthBS # tailIntsCbor - 2) # tailIntsCbor)
                             )

-- Script-integrity stage control reader (@native-scripts.ak:25-38@) -----------

{- | Like 'pscriptIntegrityControlAndStage', also passing the raw
@native_control_cbor@ byte string and any remaining list fields so stages 0-3
can reuse the authenticated control bytes without re-encoding all 25 fields.
-}
pscriptIntegrityRawControlAndStage ::
  Term s PByteString ->
  (Term s PByteString -> NativeScriptsControl s -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pscriptIntegrityRawControlAndStage workWitnessCborTerm k =
  plet workWitnessCborTerm $ \workWitnessCbor ->
    plet (pdecode # (plengthBS # workWitnessCbor) # workWitnessCbor) $ \decoded ->
      pnonEmpty (pasList # decoded) $ \ctrlCborD afterCtrl ->
        pnonEmpty afterCtrl $ \stageD rest ->
          plet (pasByteStr # ctrlCborD) $ \ctrlCbor ->
            pnativeScriptsControlFromWitness ctrlCbor $ \control ->
              plet (pasInt # stageD) $ \stage ->
                k ctrlCbor control stage rest

-- | @validation_machine/native_scripts.script_integrity_control_and_stage@.
pscriptIntegrityControlAndStage ::
  Term s PByteString ->
  (NativeScriptsControl s -> Term s PInteger -> Term s r) ->
  Term s r
pscriptIntegrityControlAndStage workWitnessCbor k =
  pscriptIntegrityRawControlAndStage workWitnessCbor $ \_ control stage _ ->
    k control stage
