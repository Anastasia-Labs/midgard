{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Narrow ledger-output-proof (LOP) stage transitions of
@onchain/aiken/lib/midgard/ledger-output-proof-stages.ak@ (100%, K127-lo-proof):

* 'PStepResult', 'pfactsEmpty', 'pextensionItemsEmpty', 'pfactAttach',
  'pfactsAreExact', 'pinitialDatumData', 'pinitialValueData',
  'pwindowFromFrame', 'pboundWindowSpan', 'pvalueFold', 'preferenceScript',
  'pscriptHash', 'pnativeScript', 'pstructureHeaders', 'pstructureAssets',
  'pstructureOptional', 'pstructureFinish'.

Every sub-control returned by a stage transition is converted directly into its
canonical wire @Data@ list form ('pscanToWireData', 'pvalueToWireData',
'pfrontierToWireData', 'pblakeToWireData', 'pnativeToWireData'), eliminating
the Aiken @encode_control_v1 |> cbor_deserialise.expect_deserialise@ roundtrip
and avoiding linking @cbor_deserialise@ or the sub-control CBOR encoders into
stage validators. Already-validated controls use 'Scan.pterminalIsExactWellFormed'
and 'Scan.pfinishWellFormed' to avoid re-walking 23-field invariants.
-}
module Midgard.Lib.LedgerOutput.Proof.Stages (
  -- * Step result type
  PStepResult (..),

  -- * Extension-item & fact helpers
  pfactsEmpty,
  pextensionItemsEmpty,
  pfactAttach,
  pfactsAreExact,

  -- * Initial sub-control wire builders
  pinitialDatumData,
  pinitialValueData,

  -- * Span-window helpers
  pwindowFromFrame,
  pboundWindowSpan,

  -- * Stage transitions
  pvalueFold,
  preferenceScript,
  pscriptHash,
  pnativeScript,
  pstructureHeaders,
  pstructureAssets,
  pstructureOptional,
  pstructureFinish,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.FaultProof.ValidationMachine.WitnessCore (pdecodeFrontierPeaks)
import Midgard.Lib.Blake2bTrace qualified as Blake2b
import Midgard.Lib.Cbor.BoundedItem (pchunkCount, phashChunk)
import Midgard.Lib.CekData (emptyDataPairRoot)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pguard,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Proof.Control (
  outputFieldIndex,
  pauthenticatedChunkWindowForOutput,
  pboundWindowBytes,
  pfactCommitment,
  pfactDigest,
  preferenceScriptChunkSpan,
  pscriptHashContentSpan,
  stageDatumTraversal,
  stageNativeScript,
  stageReferenceScriptCommitment,
  stageScriptHash,
  stageStructure,
  stageTerminal,
  stageValueFold,
 )
import Midgard.Lib.LedgerOutput.Proof.Raw (
  PFrame (..),
  pfact,
  pfactData,
  preplace,
  pspanWindow,
 )
import Midgard.Lib.LedgerOutput.Scan qualified as Scan
import Midgard.Lib.LedgerOutput.Value qualified as Value
import Midgard.Lib.NativeScript.Scan qualified as NativeScan
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (pappendLeaf, pfrontierIsWellFormed)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Step result ------------------------------------------------------------------

-- | @ledger_output_proof_stages.StepResult@.
data PStepResult (s :: S)
  = PAdvanced (Term s PFrame)
  | PInvalidOutput
  | PInvalidReferenceScript
  | PNativeScriptNodeLimit
  | PNativeScriptDepthLimit
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PStepResult instance PlutusType PStepResult

uint32Max :: Integer
uint32Max = 4_294_967_295

noneD, emptyListD :: Term s PData
noneD = pconstant (PD.Constr 1 [])
emptyListD = pconstant (PD.List [])

-- | Direct wire check for @LedgerOutputProofNoWitness@ (@Constr 0 []@).
pisNoWitness :: Term s PData -> Term s PBool
pisNoWitness w = w #== pconstant (PD.Constr 0 [])

-- Direct wire-Data converters (replacing encode_control_v1 |> expect_deserialise) --

-- | Convert @[Constr 0 [I h, B hash], ...]@ to @List [List [I h, B hash], ...]@.
pfrontierToWireData :: Term s (PBuiltinList PData :--> PData)
pfrontierToWireData = phoistAcyclic $ plam $ \peaks -> plistData # (go # peaks)
  where
    go = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pcon PNil) $ \p rest ->
        pconsBuiltin # (plistData # pconstrFields p) # (self # rest)

-- | Convert a well-formed 'Scan.PScanControl' to its 23-element wire @ListData@.
pscanToWireData :: Term s (Scan.PScanControl :--> PData)
pscanToWireData = phoistAcyclic $ plam $ \sc ->
  plistData # (go # pconstant 0 # pto sc)
  where
    go :: Term s' (PInteger :--> PBuiltinList PData :--> PBuiltinList PData)
    go = pfix $ \self -> plam $ \i xs ->
      pnonEmpty xs $ \h t ->
        pif
          (i #== 15)
          (pconsBuiltin # (pfrontierToWireData # (pasList # h)) # t)
          (pconsBuiltin # h # (self # (i + 1) # t))

-- | Convert a well-formed 'Value.PValueControl' to its 7-element wire @ListData@.
pvalueToWireData :: Term s (Value.PValueControl :--> PData)
pvalueToWireData = phoistAcyclic $ plam $ \vc ->
  pmatch vc $ \c ->
    let seqW s = plistData # pconstrFields s
        resW =
          pconstr c.result $ \t fs ->
            pif (t #== 1) noneD (pconstrOf 0 [plistData # pconstrFields (pat 0 fs)])
     in plistData
          # foldr
            (\x acc -> pconsBuiltin # x # acc)
            (pcon PNil)
            [c.controlVersion, c.stage, c.assetRemaining, c.currentPolicy, seqW c.currentAssets, seqW c.valueEntries, resW]

-- | Convert a well-formed 'NativeScan.PStructureControlV1' to its 8-element wire @ListData@.
pnativeToWireData :: Term s (NativeScan.PStructureControlV1 :--> PData)
pnativeToWireData = phoistAcyclic $ plam $ \nc ->
  pmatch nc $ \(NativeScan.PStructureControlV1 v st sOff cur eOff root dep nodes) ->
    plistData
      # foldr
        (\x acc -> pconsBuiltin # x # acc)
        (pcon PNil)
        [pI v, pI st, pI sOff, pI cur, pI eOff, pB root, pI dep, pI nodes]

-- | Wrap wire sub-control @Data@ in @Some(..)@ (@Constr 0 [d]@).
psomeWire :: Term s PData -> Term s PData
psomeWire d = pconstrOf 0 [d]

-- Extension items & facts ------------------------------------------------------

-- | @ledger_output_proof_stages.facts_empty(control)@.
pfactsEmpty :: Term s (PFrame :--> PBool)
pfactsEmpty = phoistAcyclic $ plam $ \frame ->
  pats [13, 14, 15, 16] (pto frame) $ \case
    [f0, f1, f2, f3] ->
      f0 #== noneD #&& f1 #== noneD #&& f2 #== noneD #&& f3 #== noneD
    _ -> perror

-- | @ledger_output_proof_stages.extension_items_empty(control)@.
pextensionItemsEmpty :: Term s (PFrame :--> PBool)
pextensionItemsEmpty = phoistAcyclic $ plam $ \frame ->
  pats [12, 13, 14, 15, 16] (pto frame) $ \case
    [w, f0, f1, f2, f3] ->
      w #== noneD #&& f0 #== noneD #&& f1 #== noneD #&& f2 #== noneD #&& f3 #== noneD
    _ -> perror

-- | Check whether a list of @PInteger@ matches a compile-time constant list.
pintsEq :: [Integer] -> Term s (PBuiltinList PData) -> Term s PBool
pintsEq [] xs = pisEmpty xs
pintsEq (k : ks) xs =
  pcaseList xs (pconstant False) $ \h t ->
    pasInt # h #== pconstant k #&& pintsEq ks t

-- | Check @raw.fact(frame, role) == None@ (validating the @Option<ByteArray>@ shape).
pfactIsNone :: Term s (PFrame :--> PInteger :--> PBool)
pfactIsNone = phoistAcyclic $ plam $ \frame role ->
  pmatch (pfact # frame # role) $ \case
    PNothing -> pconstant True
    PJust _ -> pconstant False

{- | @ledger_output_proof_stages.fact_attach(control, attach_roles,
descriptor_cbor, claimed_value_summary, claimed_datum_summary)@.
@attachRoles@ is the @PBuiltinList PData@ of @Int@ items.
-}
pfactAttach ::
  Term s (PFrame :--> PBuiltinList PData :--> PByteString :--> PData :--> PData :--> PMaybe PFrame)
pfactAttach = phoistAcyclic $ plam $ \frame attachRoles descCbor valSumD datSumD ->
  pguard (pasInt # pat 1 (pto frame) #== pconstant stageTerminal) $
    plet (pfactIsNone # frame # 2) $ \f2None ->
      pif
        (f2None #|| pfactIsNone # frame # 3)
        ( pif
            (pintsEq [2, 3] attachRoles)
            ( pguard (f2None #&& pfactIsNone # frame # 3) $
                plet (pfactData # (pfactDigest # (pconsBuiltin # datSumD # pcon PNil))) $ \d2 ->
                  plet (pfactData # (pfactDigest # (pconsBuiltin # valSumD # pcon PNil))) $ \d3 ->
                    pcon (PJust (preplace # (preplace # frame # 15 # d2) # 16 # d3))
            )
            (pcon PNothing)
        )
        ( pif
            (pfactIsNone # frame # 1)
            ( pif
                (pintsEq [1] attachRoles)
                ( plet (pfactData # (pfactCommitment # 1 # descCbor # valSumD # datSumD)) $ \d1 ->
                    pcon (PJust (preplace # frame # 14 # d1))
                )
                (pcon PNothing)
            )
            ( pif
                (pfactIsNone # frame # 0)
                ( pif
                    (pintsEq [0] attachRoles)
                    ( plet (pfactData # (pfactDigest # (pconsBuiltin # pB descCbor # pcon PNil))) $ \d0 ->
                        pcon (PJust (preplace # frame # 13 # d0))
                    )
                    (pcon PNothing)
                )
                (pcon PNothing)
            )
        )

-- | @ledger_output_proof_stages.facts_are_exact(control, descriptor_cbor)@.
pfactsAreExact :: Term s (PFrame :--> PByteString :--> PBool)
pfactsAreExact = phoistAcyclic $ plam $ \frame descCbor ->
  pasInt # pat 1 (pto frame) #== pconstant stageTerminal
    #&& pmatch
      (pfact # frame # 0)
      ( \case
          PNothing -> pconstant False
          PJust h -> h #== pfactDigest # (pconsBuiltin # pB descCbor # pcon PNil)
      )

-- Initial sub-control wire builders --------------------------------------------

-- | @ledger_output_proof_stages.initial_datum_data(offset, length)@.
pinitialDatumData :: Term s (PInteger :--> PInteger :--> PData)
pinitialDatumData = phoistAcyclic $ plam $ \off len ->
  pguard (0 #<= off #&& off #<= pconstant uint32Max #&& 0 #< len #&& len #<= pconstant uint32Max) $
    plistData
      # ( pconsBuiltin
            # pconstant (PD.I 1)
            # ( pconsBuiltin
                  # pconstant (PD.I 0)
                  # ( pconsBuiltin
                        # pI off
                        # (pconsBuiltin # pI len # datumTail)
                    )
              )
        )
  where
    datumTail :: Term s (PBuiltinList PData)
    datumTail = pconstant [PD.I 0, PD.B "", PD.Constr 1 [], PD.Constr 1 [], PD.Constr 1 []]

-- | @ledger_output_proof_stages.initial_value_data(asset_count)@.
pinitialValueData :: Term s (PInteger :--> PData)
pinitialValueData = phoistAcyclic $ plam $ \assetCount ->
  pguard (0 #<= assetCount #&& assetCount #<= pconstant uint32Max) $
    plistData
      # ( pconsBuiltin
            # pconstant (PD.I 1)
            # ( pconsBuiltin
                  # pconstant (PD.I 0)
                  # (pconsBuiltin # pI assetCount # valueTail)
              )
        )
  where
    emptySeq :: PD.Data
    emptySeq = PD.List [PD.B emptyDataPairRoot, PD.I 0, PD.I 0, PD.I 0]
    valueTail :: Term s (PBuiltinList PData)
    valueTail = pconstant [PD.B "", emptySeq, emptySeq, PD.Constr 1 []]

-- Span-window helpers ----------------------------------------------------------

{- | @ledger_output_proof_stages.window_from_frame(control)@, returned as @Data@
of @Option<LedgerOutputSpanWindowV1>@ (@Constr 1 []@ or @Constr 0 [Constr 0 [start, len, digest]]@).
-}
pwindowFromFrame :: Term s (PFrame :--> PData)
pwindowFromFrame = phoistAcyclic $ plam $ \frame ->
  pspanWindow frame noneD $ \s l d ->
    pconstrOf 0 [pconstrOf 0 [pI s, pI l, pB d]]

-- | @ledger_output_proof_stages.bound_window_span(control, start, length, witness)@.
pboundWindowSpan :: Term s (PFrame :--> PInteger :--> PInteger :--> PData :--> PMaybe PByteString)
pboundWindowSpan = phoistAcyclic $ plam $ \frame start len witness ->
  pconstr witness $ \wTag wFs ->
    pif
      (wTag #== 6)
      ( pboundWindowBytes
          # (pwindowFromFrame # frame)
          # start
          # len
          # (pasByteStr # pat 0 wFs)
      )
      (pcon PNothing)

-- Stage 1: value_fold ----------------------------------------------------------

-- | @ledger_output_proof_stages.value_fold(control, witness)@.
pvalueFold :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pvalueFold = phoistAcyclic $ plam $ \frame witness ->
  pats [1, 3, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16] (pto frame) $ \case
    [stD, lenD, scanD, valOptD, datD, refCntD, refPeaksD, hashD, natD, winD, f0, f1, f2, f3] ->
      pguard (pasInt # stD #== pconstant stageValueFold) $
        plet (Scan.pcontrolFromData # scanD) $ \scanC ->
          pguard (Scan.pterminalIsExactWellFormed # scanC # (pasInt # lenD)) $
            pconstr valOptD $ \vt vfs ->
              pguard (vt #== 0) $
                pnonEmpty vfs $ \valData vMore ->
                  pnoMore vMore $
                    plet (Value.pcontrolFromData # valData) $ \valC ->
                      pats [6, 14, 15, 16, 17, 19] (pto scanC) $ \case
                        [lovD, aCntD, aPeaksD, dOffD, dLenD, rLangD] ->
                          plet (pasInt # aCntD) $ \aCnt ->
                            pmatch valC $ \vc ->
                              pguard
                                ( pasInt # vc.assetRemaining #<= aCnt
                                    #&& datD #== noneD
                                    #&& pasInt # refCntD #== 0
                                    #&& refPeaksD #== emptyListD
                                    #&& hashD #== noneD
                                    #&& natD #== noneD
                                    #&& winD #== noneD
                                    #&& f0 #== noneD
                                    #&& f1 #== noneD
                                    #&& f2 #== noneD
                                    #&& f3 #== noneD
                                )
                                $ pif
                                  (pasInt # vc.stage #== pconstant Value.stageTerminal)
                                  ( pif
                                      (pisNoWitness witness)
                                      ( plet (pasInt # dOffD) $ \dOff ->
                                          pif
                                            (dOff #/= -1)
                                            ( pcon . PJust . pcon . PAdvanced $
                                                preplace
                                                  # (preplace # frame # 1 # pconstant (PD.I stageDatumTraversal))
                                                  # 7
                                                  # psomeWire (pinitialDatumData # dOff # (pasInt # dLenD))
                                            )
                                            ( plet
                                                (pif (pasInt # rLangD #== -1) (pconstant (PD.I stageTerminal)) (pconstant (PD.I stageReferenceScriptCommitment)))
                                                $ \nextStage ->
                                                  pcon . PJust . pcon . PAdvanced $ preplace # frame # 1 # nextStage
                                            )
                                      )
                                      (pcon PNothing)
                                  )
                                  ( pconstr witness $ \wTag wFs ->
                                      let runInner innerWit =
                                            pmatch (Value.pstepWellFormed # valC # aCnt # (pasList # aPeaksD) # (pasInt # lovD) # innerWit) $ \case
                                              PNothing -> pcon PNothing
                                              PJust nextVal ->
                                                pcon . PJust . pcon . PAdvanced $
                                                  preplace # frame # 6 # psomeWire (pvalueToWireData # nextVal)
                                       in pif
                                            (wTag #== 0)
                                            (pif (pisEmpty wFs) (runInner (pconstant (PD.Constr 0 []))) (pcon PNothing))
                                            ( pif
                                                (wTag #== 2)
                                                (runInner (pforgetData (pconstrBuiltin # 1 # wFs)))
                                                (pcon PNothing)
                                            )
                                  )
                        _ -> perror
    _ -> perror

-- Stage 3: reference_script ----------------------------------------------------

-- | @ledger_output_proof_stages.reference_script(control, witness)@.
preferenceScript :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
preferenceScript = phoistAcyclic $ plam $ \frame witness ->
  pats [1, 2, 3, 5, 8, 9, 10, 11, 13, 14, 15, 16] (pto frame) $ \case
    [stD, outIdxD, lenD, scanD, chunkIdxD, peaksD, hashD, natD, f0, f1, f2, f3] ->
      pguard
        ( pasInt # stD #== pconstant stageReferenceScriptCommitment
            #&& f0 #== noneD
            #&& f1 #== noneD
            #&& f2 #== noneD
            #&& f3 #== noneD
        )
        $ plet (Scan.pcontrolFromData # scanD)
        $ \scanC ->
          plet (pasInt # lenD) $ \totalLen ->
            pguard (Scan.pterminalIsExactWellFormed # scanC # totalLen) $
              pats [19, 20, 22] (pto scanC) $ \case
                [rLangD, rItemOffD, rLenD] ->
                  pguard (pasInt # rLangD #/= -1) $
                    plet (pasInt # rItemOffD) $ \itemOff ->
                      plet (totalLen - itemOff) $ \itemLen ->
                        pguard (0 #< itemLen) $
                          plet (pchunkCount # itemLen) $ \chunkCnt ->
                            plet (pasInt # chunkIdxD) $ \chunkIdx ->
                              plet (pdecodeFrontierPeaks # peaksD) $ \peaks ->
                                pguard
                                  ( 0 #<= chunkIdx
                                      #&& chunkIdx #<= chunkCnt
                                      #&& pfrontierIsWellFormed # chunkIdx # peaks
                                      #&& hashD #== noneD
                                      #&& natD #== noneD
                                  )
                                  $ pif
                                    (chunkIdx #== chunkCnt)
                                    ( pif
                                        (pisNoWitness witness)
                                        ( plet (Blake2b.p224InitialControl # (pasInt # rLenD + 1)) $ \initHash ->
                                            pcon . PJust . pcon . PAdvanced $
                                              preplace
                                                # (preplace # frame # 1 # pconstant (PD.I stageScriptHash))
                                                # 10
                                                # psomeWire (plistData # pto initHash)
                                        )
                                        (pcon PNothing)
                                    )
                                    ( pmatch (preferenceScriptChunkSpan # itemOff # itemLen # chunkIdx) $ \(PPair start chunkLen) ->
                                        pmatch (pboundWindowSpan # frame # start # chunkLen # witness) $ \case
                                          PNothing -> pcon PNothing
                                          PJust chunkBs ->
                                            plet (phashChunk # pconstant outputFieldIndex # (pasInt # outIdxD) # chunkIdx # chunkBs) $ \leaf ->
                                              plet (pappendLeaf # chunkIdx # peaks # leaf) $ \nextPeaks ->
                                                pcon . PJust . pcon . PAdvanced $
                                                  preplace
                                                    # (preplace # frame # 8 # pI (chunkIdx + 1))
                                                    # 9
                                                    # (pfrontierToWireData # nextPeaks)
                                    )
                _ -> perror
    _ -> perror

-- Stage 4: script_hash ---------------------------------------------------------

-- | @ledger_output_proof_stages.script_hash(control, witness)@.
pscriptHash :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pscriptHash = phoistAcyclic $ plam $ \frame witness ->
  pats [1, 5, 10, 11, 13, 14, 15, 16] (pto frame) $ \case
    [stD, scanD, hashOptD, natD, f0, f1, f2, f3] ->
      pguard
        ( pasInt # stD #== pconstant stageScriptHash
            #&& f0 #== noneD
            #&& f1 #== noneD
            #&& f2 #== noneD
            #&& f3 #== noneD
        )
        $ plet (Scan.pcontrolFromData # scanD)
        $ \scanC ->
          pconstr hashOptD $ \ht hfs ->
            pguard (ht #== 0) $
              pnonEmpty hfs $ \hashData hMore ->
                pnoMore hMore $
                  plet (Blake2b.p224ControlFromData # hashData) $ \hashC ->
                    pats [19, 21, 22] (pto scanC) $ \case
                      [rLangD, rOffD, rLenD] ->
                        pats [1, 2, 3] (pto hashC) $ \case
                          [hStD, hCurD, hTotD] ->
                            plet (pasInt # rLenD) $ \rLen ->
                              plet (pasInt # hTotD) $ \hTot ->
                                pguard (hTot #== rLen + 1 #&& natD #== noneD) $
                                  plet (pasInt # hStD) $ \hSt ->
                                    let wrapNext res =
                                          pmatch res $ \case
                                            PNothing -> pcon PNothing
                                            PJust nextH ->
                                              pcon . PJust . pcon . PAdvanced $
                                                preplace # frame # 10 # psomeWire (plistData # pto nextH)
                                     in pif
                                          (hSt #== pconstant Blake2b.stageTerminal)
                                          ( pif
                                              (pisNoWitness witness)
                                              ( pif
                                                  (pasInt # rLangD #/= 0)
                                                  (pcon . PJust . pcon . PAdvanced $ preplace # frame # 1 # pconstant (PD.I stageTerminal))
                                                  ( pif
                                                      (rLen #== 0)
                                                      (pcon (PJust (pcon PInvalidReferenceScript)))
                                                      ( plet (NativeScan.pinitialStructureControlV1 # (pasInt # rOffD) # rLen) $ \initNat ->
                                                          pcon . PJust . pcon . PAdvanced $
                                                            preplace
                                                              # (preplace # frame # 1 # pconstant (PD.I stageNativeScript))
                                                              # 11
                                                              # psomeWire (pnativeToWireData # initNat)
                                                      )
                                                  )
                                              )
                                              (pcon PNothing)
                                          )
                                          ( pif
                                              (hSt #== pconstant Blake2b.stageReady)
                                              ( plet (pasInt # hCurD) $ \hCur ->
                                                  plet (hCur #== 0) $ \incLang ->
                                                    pmatch (pscriptHashContentSpan # (pasInt # rOffD) # hCur # hTot) $ \(PPair start contentLen) ->
                                                      let stepWith bs =
                                                            plet (pif incLang (pconsByte # (pasInt # rLangD) # bs) bs) $ \blk ->
                                                              wrapNext (Blake2b.p224Step # hashC # pconstrOf 0 [pB blk])
                                                       in pif
                                                            (contentLen #== 0)
                                                            (pif (pisNoWitness witness) (stepWith (pconstant "")) (pcon PNothing))
                                                            ( pmatch (pboundWindowSpan # frame # start # contentLen # witness) $ \case
                                                                PNothing -> pcon PNothing
                                                                PJust bs -> stepWith bs
                                                            )
                                              )
                                              ( pif
                                                  (pisNoWitness witness)
                                                  (wrapNext (Blake2b.p224Step # hashC # noneD))
                                                  (pcon PNothing)
                                              )
                                          )
                          _ -> perror
                      _ -> perror
    _ -> perror

-- Stage 5: native_script -------------------------------------------------------

pmapNative :: Term s PFrame -> Term s (PMaybe NativeScan.PStructureStepV1) -> Term s (PMaybe PStepResult)
pmapNative frame res =
  pmatch res $ \case
    PNothing -> pcon PNothing
    PJust step ->
      pmatch step $ \case
        NativeScan.PStructureAdvanced nextNat ->
          pcon . PJust . pcon . PAdvanced $
            preplace # frame # 11 # psomeWire (pnativeToWireData # nextNat)
        NativeScan.PStructureInvalid -> pcon (PJust (pcon PInvalidReferenceScript))
        NativeScan.PStructureNodeLimit -> pcon (PJust (pcon PNativeScriptNodeLimit))
        NativeScan.PStructureDepthLimit -> pcon (PJust (pcon PNativeScriptDepthLimit))

-- | @ledger_output_proof_stages.native_script(control, witness)@.
pnativeScript :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pnativeScript = phoistAcyclic $ plam $ \frame witness ->
  pats [1, 2, 3, 4, 11, 13, 14, 15, 16] (pto frame) $ \case
    [stD, outIdxD, lenD, commD, natOptD, f0, f1, f2, f3] ->
      pguard
        ( pasInt # stD #== pconstant stageNativeScript
            #&& f0 #== noneD
            #&& f1 #== noneD
            #&& f2 #== noneD
            #&& f3 #== noneD
        )
        $ pconstr natOptD
        $ \nt nfs ->
          pguard (nt #== 0) $
            pnonEmpty nfs $ \natData nMore ->
              pnoMore nMore $
                plet (NativeScan.pstructureControlFromDataV1 # natData) $ \natC ->
                  pmatch natC $ \(NativeScan.PStructureControlV1 _ nSt _ nCur _ _ _ _) ->
                    pif
                      (nSt #== pconstant NativeScan.stageTerminal)
                      ( pif
                          (pisNoWitness witness)
                          (pcon . PJust . pcon . PAdvanced $ preplace # frame # 1 # pconstant (PD.I stageTerminal))
                          (pcon PNothing)
                      )
                      ( pif
                          (nSt #== pconstant NativeScan.stageToken)
                          ( pmatch
                              ( pauthenticatedChunkWindowForOutput
                                  # (pasInt # outIdxD)
                                  # (pasInt # lenD)
                                  # (pasByteStr # commD)
                                  # nCur
                                  # witness
                                  # pconstant True
                              )
                              $ \case
                                PNothing -> pcon PNothing
                                PJust pr ->
                                  pmatch pr $ \(PPair win off) ->
                                    pmapNative frame (NativeScan.pstructureTokenStepV1 # natC # win # off)
                          )
                          ( pif
                              (nSt #== pconstant NativeScan.stageFrame)
                              ( pconstr witness $ \wTag wFs ->
                                  pif
                                    (wTag #== 4)
                                    ( pmapNative
                                        frame
                                        (NativeScan.pstructureFrameStepV1 # natC # NativeScan.pframeFromData (pat 0 wFs))
                                    )
                                    (pcon PNothing)
                              )
                              ( pif
                                  (pisNoWitness witness)
                                  (pmapNative frame (NativeScan.pfinalizeStructureV1 # natC))
                                  (pcon PNothing)
                              )
                          )
                      )
    _ -> perror

-- Stage 0: structure_{headers,assets,optional,finish} --------------------------

pstructureScan ::
  Integer ->
  Term s (Scan.PScanControl :--> PInteger :--> PByteString :--> PInteger :--> PMaybe Scan.PScanControl) ->
  Term s (PFrame :--> PData :--> PMaybe PStepResult)
pstructureScan grp transition = plam $ \frame witness ->
  pats [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16] (pto frame) $ \case
    [stD, outIdxD, lenD, commD, scanD, valD, datD, refCntD, refPeaksD, hashD, natD, winD, f0, f1, f2, f3] ->
      pguard (pasInt # stD #== pconstant stageStructure) $
        plet (Scan.pcontrolFromData # scanD) $ \cur ->
          pats [1, 2] (pto cur) $ \case
            [curStD, curOffD] ->
              plet (pasInt # curStD) $ \curSt ->
                plet (pasInt # curOffD) $ \curOff ->
                  plet (pasInt # lenD) $ \totalLen ->
                    let stageOk = case grp of
                          0 -> curSt #== pconstant Scan.stageRequiredFields #|| curSt #== pconstant Scan.stageValueHeader
                          1 -> curSt #== pconstant Scan.stagePolicyHeader #|| curSt #== pconstant Scan.stageAsset
                          _ -> pconstant Scan.stageOptionalField #<= curSt #&& curSt #<= pconstant Scan.stageReferenceScriptPayload
                     in pguard
                          ( stageOk
                              #&& curOff #<= totalLen
                              #&& pmatch (Scan.pfinishWellFormed # cur # totalLen) (\case PNothing -> pconstant True; PJust _ -> pconstant False)
                              #&& valD #== noneD
                              #&& datD #== noneD
                              #&& pasInt # refCntD #== 0
                              #&& refPeaksD #== emptyListD
                              #&& hashD #== noneD
                              #&& natD #== noneD
                              #&& winD #== noneD
                              #&& f0 #== noneD
                              #&& f1 #== noneD
                              #&& f2 #== noneD
                              #&& f3 #== noneD
                          )
                          $ pmatch
                            ( pauthenticatedChunkWindowForOutput
                                # (pasInt # outIdxD)
                                # totalLen
                                # (pasByteStr # commD)
                                # curOff
                                # witness
                                # (curSt #<= pconstant Scan.stageOptionalField)
                            )
                          $ \case
                            PNothing -> pcon PNothing
                            PJust pr ->
                              pmatch pr $ \(PPair win off) ->
                                pmatch (transition # cur # totalLen # win # off) $ \case
                                PNothing -> pcon (PJust (pcon PInvalidOutput))
                                PJust nextScan ->
                                  pcon . PJust . pcon . PAdvanced $
                                    preplace # frame # 5 # (pscanToWireData # nextScan)
            _ -> perror
    _ -> perror

-- | @ledger_output_proof_stages.structure_headers(control, witness)@.
pstructureHeaders :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pstructureHeaders = phoistAcyclic $ pstructureScan 0 Scan.pstepHeadersWellFormed

-- | @ledger_output_proof_stages.structure_assets(control, witness)@.
pstructureAssets :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pstructureAssets = phoistAcyclic $ pstructureScan 1 Scan.pstepAssetsWellFormed

-- | @ledger_output_proof_stages.structure_optional(control, witness)@.
pstructureOptional :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pstructureOptional = phoistAcyclic $ pstructureScan 2 Scan.pstepOptionalWellFormed

-- | @ledger_output_proof_stages.structure_finish(control, witness)@.
pstructureFinish :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pstructureFinish = phoistAcyclic $ plam $ \frame witness ->
  pats [1, 3, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16] (pto frame) $ \case
    [stD, lenD, scanD, valD, datD, refCntD, refPeaksD, hashD, natD, winD, f0, f1, f2, f3] ->
      pguard (pasInt # stD #== pconstant stageStructure #&& pisNoWitness witness) $
        plet (Scan.pcontrolFromData # scanD) $ \cur ->
          plet (pasInt # lenD) $ \totalLen ->
            pguard
              ( valD #== noneD
                  #&& datD #== noneD
                  #&& pasInt # refCntD #== 0
                  #&& refPeaksD #== emptyListD
                  #&& hashD #== noneD
                  #&& natD #== noneD
                  #&& winD #== noneD
                  #&& f0 #== noneD
                  #&& f1 #== noneD
                  #&& f2 #== noneD
                  #&& f3 #== noneD
              )
              $ pif
                (Scan.pterminalIsExactWellFormed # cur # totalLen)
                ( pcon . PJust . pcon . PAdvanced $
                    preplace
                      # (preplace # frame # 1 # pconstant (PD.I stageValueFold))
                      # 6
                      # psomeWire (pinitialValueData # (pasInt # pat 14 (pto cur)))
                )
                ( pmatch (Scan.pfinishWellFormed # cur # totalLen) $ \case
                    PNothing -> pcon PNothing
                    PJust nextScan ->
                      pcon . PJust . pcon . PAdvanced $
                        preplace # frame # 5 # (pscanToWireData # nextScan)
                )
    _ -> perror
