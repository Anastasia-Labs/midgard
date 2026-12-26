{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Live ledger-output-proof control codec, chunk/span/window authentication,
and descriptor-fact commitment helpers of
@onchain/aiken/lib/midgard/ledger-output-proof-v1.ak@ (K127-lo-proof, Part 1 of 2):

* Stage constants: 'version', 'outputFieldIndex', 'stageStructure'..'stageTerminal'.
* Control codec & predicates (used by @validation-machine/witness.ak@,
  @script-sources.ak@, @resolve-inputs.ak@): 'PProofControl',
  'pcontrolIsWellFormed', 'pterminalIsExact', 'pinitialControl',
  'pencodeInitialControl', 'pencodeControl', 'pdecodeControl'.
* Chunk/span/window authentication (used by @stages.ak@, @datum.ak@, @span.ak@):
  'pauthenticatedChunkWindowForOutput', 'pauthenticatedOutputSpanForOutput',
  'pwindowCovers', 'pboundWindowBytes', 'preferenceScriptChunkSpan',
  'pscriptHashContentSpan', 'pattachWindowLength'.
* Descriptor-fact commitments (used by @stages.ak@, @descriptor.ak@):
  'pfactDigest', 'preferenceScriptFactPayload', 'pfactCommitment', 'pfactV1',
  'pwithFactV1', 'pfactsComplete', 'pfactAttachGroups', 'pfactsAreExact'.

Unreachable monolith helpers (@step_v1@, @demanded_span_v1@,
@terminal_descriptor_v1@, @fact_attach_v1@) are not called by any on-chain
validator and are omitted; split on-chain execution uses
"Midgard.Lib.LedgerOutput.Proof.Stages" and
"Midgard.Lib.LedgerOutput.Proof.Descriptor" (plus K128's @datum@ and @span@).
-}
module Midgard.Lib.LedgerOutput.Proof.Control (
  -- * Constants
  version,
  outputFieldIndex,
  stageStructure,
  stageValueFold,
  stageDatumTraversal,
  stageReferenceScriptCommitment,
  stageScriptHash,
  stageNativeScript,
  stageTerminal,

  -- * Control type & predicates
  PProofControl (..),
  pfromProofControlData,
  ptoProofControlData,
  pcontrolIsWellFormed,
  pterminalIsExact,
  pinitialControl,
  pencodeInitialControl,
  pencodeControl,
  pdecodeControl,

  -- * Chunk, span & window authentication
  pauthenticatedChunkWindowForOutput,
  pauthenticatedOutputSpanForOutput,
  pwindowCovers,
  pboundWindowBytes,
  preferenceScriptChunkSpan,
  pscriptHashContentSpan,
  pattachWindowLength,

  -- * Descriptor fact commitments
  pfactDigest,
  pfactDigestData,
  preferenceScriptFactPayload,
  preferenceScriptFactPayloadData,
  pfactCommitment,
  pfactV1,
  pwithFactV1,
  pfactsComplete,
  pfactsAreExact,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.FaultProof.ValidationMachine.WitnessCore (pdecodeFrontierPeaks)
import Midgard.Lib.Blake2bTrace qualified as Blake2b
import Midgard.Lib.Cbor.BoundedItem (
  chunkBytes,
  pchunkCount,
  pexpectedChunkLength,
  pverifyChunk,
 )
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.CekData.Traverse qualified as Traverse
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropStatic,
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
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Scan qualified as Scan
import Midgard.Lib.LedgerOutput.Value qualified as Value
import Midgard.Lib.NativeScript.Scan qualified as NativeScan
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (pencodeFrontier, pfrontierIsWellFormed)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants --------------------------------------------------------------------

version, outputFieldIndex :: Integer
version = 1
outputFieldIndex = 2

stageStructure, stageValueFold, stageDatumTraversal :: Integer
stageReferenceScriptCommitment, stageScriptHash, stageNativeScript, stageTerminal :: Integer
stageStructure = 0
stageValueFold = 1
stageDatumTraversal = 2
stageReferenceScriptCommitment = 3
stageScriptHash = 4
stageNativeScript = 5
stageTerminal = 6

-- Control representation -------------------------------------------------------

{- | @LedgerOutputProofControlV1@ as its 17-element @PBuiltinList PData@ of
fields (matching @Constr 0 [17 fields]@).
-}
newtype PProofControl (s :: S) = PProofControl (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PProofControl)

pfromProofControlData :: Term s PData -> Term s PProofControl
pfromProofControlData d = pcon (PProofControl (pconstrFields d))

ptoProofControlData :: Term s PProofControl -> Term s PData
ptoProofControlData c = pforgetData (pconstrBuiltin # 0 # pto c)

noneD :: Term s PData
noneD = pconstant (PD.Constr 1 [])

-- | Convert a @Constr 0 [7 fields]@ @Data@ of @LedgerOutputValueControlV1@ to 'Value.PValueControl'.
pvalueControlFromConstrData :: Term s PData -> Term s Value.PValueControl
pvalueControlFromConstrData d =
  pfieldsN 7 (pconstrFields d) $ \case
    [v, st, remD, pol, curA, valE, res] -> \_ ->
      pcon
        Value.PValueControl
          { Value.controlVersion = v
          , Value.stage = st
          , Value.assetRemaining = remD
          , Value.currentPolicy = pol
          , Value.currentAssets = curA
          , Value.valueEntries = valE
          , Value.result = res
          }
    _ -> \_ -> perror

-- | Convert 'Value.PValueControl' to @Constr 0 [7 fields]@ @Data@.
pvalueControlToConstrData :: Term s Value.PValueControl -> Term s PData
pvalueControlToConstrData vc =
  pmatch vc $ \c ->
    pconstrOf 0 [c.controlVersion, c.stage, c.assetRemaining, c.currentPolicy, c.currentAssets, c.valueEntries, c.result]

-- | Convert @Constr 0 [8 fields]@ @Data@ of @NativeScriptStructureControlV1@ to 'NativeScan.PStructureControlV1'.
pnativeFromConstrData :: Term s PData -> Term s NativeScan.PStructureControlV1
pnativeFromConstrData d =
  pfieldsN 8 (pconstrFields d) $ \case
    [v, st, sOff, cur, eOff, root, dep, nodes] -> \_ ->
      pcon $
        NativeScan.PStructureControlV1
          (pasInt # v)
          (pasInt # st)
          (pasInt # sOff)
          (pasInt # cur)
          (pasInt # eOff)
          (pasByteStr # root)
          (pasInt # dep)
          (pasInt # nodes)
    _ -> \_ -> perror

-- | Convert 'NativeScan.PStructureControlV1' to @Constr 0 [8 fields]@ @Data@.
pnativeToConstrData :: Term s NativeScan.PStructureControlV1 -> Term s PData
pnativeToConstrData nc =
  pmatch nc $ \(NativeScan.PStructureControlV1 v st sOff cur eOff root dep nodes) ->
    pconstrOf 0 [pI v, pI st, pI sOff, pI cur, pI eOff, pB root, pI dep, pI nodes]

-- | Wrap an encoded optional sub-control in @d8799f .. ff@ or @d87a80@.
pencodeOpt :: (Term s PData -> Term s PByteString) -> Term s PData -> Term s PByteString
pencodeOpt enc optD =
  pconstr optD $ \tag fs ->
    pif
      (tag #== 1)
      (pconstant "\xd8\x7a\x80")
      (pconstant "\xd8\x79\x9f" <> enc (pat 0 fs) <> pconstant "\xff")

-- | Balanced concatenation of byte-string chunks.
catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

-- Well-formedness & terminal predicate -----------------------------------------

pfactWf :: Term s PInteger -> Term s PData -> Term s PBool
pfactWf st optD =
  pconstr optD $ \tag fs ->
    pif
      (tag #== 1)
      (pconstant True)
      (st #== pconstant stageTerminal #&& plengthBS # (pasByteStr # pat 0 fs) #== 32)

-- | @ledger_output_proof_v1.control_is_well_formed(control)@.
pcontrolIsWellFormed :: Term s (PProofControl :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \control ->
  pfieldsN 17 (pto control) $ \case
    [vD, stD, idxD, lenD, commD, scanD, valOptD, datOptD, refCntD, refPeaksD, hashOptD, natOptD, winOptD, f0D, f1D, f2D, f3D] -> \_ ->
      plet (pasInt # stD) $ \st ->
        plet (pasInt # lenD) $ \totalLen ->
          plet (Scan.pfromControlData scanD) $ \scanC ->
            pasInt # vD #== pconstant version
              #&& pconstant stageStructure #<= st
              #&& st #<= pconstant stageTerminal
              #&& 0 #<= pasInt # idxD
              #&& 0 #< totalLen
              #&& plengthBS # (pasByteStr # commD) #== 32
              #&& pconstr
                winOptD
                ( \wt wfs ->
                    pif
                      (wt #== 1)
                      (pconstant True)
                      ( pfieldsN 3 (pconstrFields (pat 0 wfs)) $ \case
                          [wsD, wlD, wdD] -> \_ ->
                            plet (pasInt # wsD) $ \ws ->
                              plet (pasInt # wlD) $ \wl ->
                                pconstant stageDatumTraversal #<= st
                                  #&& 0 #<= ws
                                  #&& 0 #< wl
                                  #&& wl #<= pconstant chunkBytes
                                  #&& ws + wl #<= totalLen
                                  #&& plengthBS # (pasByteStr # wdD) #== 32
                          _ -> \_ -> perror
                      )
                )
              #&& pfactWf st f0D
              #&& pfactWf st f1D
              #&& pfactWf st f2D
              #&& pfactWf st f3D
              #&& Scan.pcontrolIsWellFormed # scanC
              #&& pats [2, 14, 16, 17, 19, 20, 21, 22] (pto scanC)
                ( \case
                    [scanCurD, scanACntD, scanDOffD, scanDLenD, scanRLangD, scanRItemD, scanROffD, scanRLenD] ->
                      pasInt # scanCurD #<= totalLen
                        #&& plet (pasInt # refCntD)
                          ( \refCnt ->
                              plet (pasList # refPeaksD) $ \refPeaks ->
                                let noRefAndHash =
                                      refCnt #== 0
                                        #&& pisEmpty refPeaks
                                        #&& pisNone # hashOptD
                                        #&& pisNone # natOptD
                                 in pif
                                      (st #== pconstant stageStructure)
                                      (pisNone # valOptD #&& pisNone # datOptD #&& noRefAndHash)
                                      ( Scan.pterminalIsExactWellFormed # scanC # totalLen
                                          #&& pconstr
                                            valOptD
                                            ( \vt vfs ->
                                                vt #== 0
                                                  #&& plet
                                                    (pvalueControlFromConstrData (pat 0 vfs))
                                                    ( \vc ->
                                                        Value.pcontrolIsWellFormed # vc
                                                          #&& pmatch vc (\c -> pasInt # c.assetRemaining #<= pasInt # scanACntD)
                                                          #&& pif
                                                            (st #== pconstant stageValueFold)
                                                            (pisNone # datOptD #&& noRefAndHash)
                                                            ( pmatch vc (\c -> pinvert (pisNone # c.result))
                                                                #&& plet
                                                                  (pasInt # scanDOffD)
                                                                  ( \dOff ->
                                                                      plet (dOff #/= -1) $ \datPresent ->
                                                                        plet (pasInt # scanDLenD) $ \dLen ->
                                                                          let datCheck needTerminal =
                                                                                pconstr datOptD $ \dt dfs ->
                                                                                  dt #== 0
                                                                                    #&& plet
                                                                                      (Traverse.pfromTraverseData (pat 0 dfs))
                                                                                      ( \dc ->
                                                                                          Traverse.pcontrolIsWellFormed # dc
                                                                                            #&& pats [1, 2, 3, 8] (pto dc)
                                                                                              ( \case
                                                                                                  [dcStD, dcStartD, dcLenD, dcResD] ->
                                                                                                    pasInt # dcStartD #== dOff
                                                                                                      #&& pasInt # dcLenD #== dLen
                                                                                                      #&& pif
                                                                                                        needTerminal
                                                                                                        (pasInt # dcStD #== pconstant Traverse.stageTerminal #&& pinvert (pisNone # dcResD))
                                                                                                        (pconstant True)
                                                                                                  _ -> perror
                                                                                              )
                                                                                      )
                                                                           in pif
                                                                                (st #== pconstant stageDatumTraversal)
                                                                                (datPresent #&& 0 #< dLen #&& datCheck (pconstant False) #&& noRefAndHash)
                                                                                ( pif datPresent (datCheck (pconstant True)) (pisNone # datOptD)
                                                                                    #&& plet
                                                                                      (pasInt # scanRLangD)
                                                                                      ( \refLang ->
                                                                                          pif
                                                                                            (refLang #== -1)
                                                                                            (st #== pconstant stageTerminal #&& noRefAndHash)
                                                                                            ( plet (totalLen - pasInt # scanRItemD) $ \refItemLen ->
                                                                                                0 #< refItemLen
                                                                                                  #&& plet (pchunkCount # refItemLen)
                                                                                                    ( \refChunks ->
                                                                                                        0 #<= refCnt
                                                                                                          #&& refCnt #<= refChunks
                                                                                                          #&& pfrontierIsWellFormed # refCnt # refPeaks
                                                                                                          #&& pif
                                                                                                            (st #== pconstant stageReferenceScriptCommitment)
                                                                                                            (pisNone # hashOptD #&& pisNone # natOptD)
                                                                                                            ( refCnt #== refChunks
                                                                                                                #&& pconstr
                                                                                                                  hashOptD
                                                                                                                  ( \ht hfs ->
                                                                                                                      ht #== 0
                                                                                                                        #&& plet
                                                                                                                          (Blake2b.pfromControlData (pat 0 hfs))
                                                                                                                          ( \hc ->
                                                                                                                              Blake2b.p224ControlIsWellFormed # hc
                                                                                                                                #&& pasInt # pat 3 (pto hc) #== pasInt # scanRLenD + 1
                                                                                                                                #&& pif
                                                                                                                                  (st #== pconstant stageScriptHash)
                                                                                                                                  (pisNone # natOptD)
                                                                                                                                  ( pasInt # pat 1 (pto hc) #== pconstant Blake2b.stageTerminal
                                                                                                                                      #&& let natCheck needTerm =
                                                                                                                                                pconstr natOptD $ \nt nfs ->
                                                                                                                                                  nt #== 0
                                                                                                                                                    #&& plet
                                                                                                                                                      (pnativeFromConstrData (pat 0 nfs))
                                                                                                                                                      ( \nc ->
                                                                                                                                                          NativeScan.pstructureControlIsWellFormedV1 # nc
                                                                                                                                                            #&& pmatch
                                                                                                                                                              nc
                                                                                                                                                              ( \(NativeScan.PStructureControlV1 _ _ nStart _ nEnd _ _ _) ->
                                                                                                                                                                  plet (pasInt # scanROffD) $ \rOff ->
                                                                                                                                                                    nStart #== rOff
                                                                                                                                                                      #&& nEnd #== rOff + pasInt # scanRLenD
                                                                                                                                                              )
                                                                                                                                                            #&& pif needTerm (NativeScan.pstructureTerminalIsExactV1 # nc) (pconstant True)
                                                                                                                                                      )
                                                                                                                                           in pif
                                                                                                                                                (refLang #== 0 #&& st #== pconstant stageNativeScript)
                                                                                                                                                (natCheck (pconstant False))
                                                                                                                                                ( st #== pconstant stageTerminal
                                                                                                                                                    #&& pif
                                                                                                                                                      (refLang #== 0)
                                                                                                                                                      (natCheck (pconstant True))
                                                                                                                                                      (pisNone # natOptD)
                                                                                                                                                )
                                                                                                                                  )
                                                                                                                          )
                                                                                                                  )
                                                                                                            )
                                                                                                    )
                                                                                            )
                                                                                      )
                                                                                )
                                                                  )
                                                            )
                                                    )
                                            )
                                      )
                          )
                    _ -> perror
                )
    _ -> \_ -> perror

-- | @ledger_output_proof_v1.terminal_is_exact_v1(control)@.
pterminalIsExact :: Term s (PProofControl :--> PBool)
pterminalIsExact = phoistAcyclic $ plam $ \control ->
  pcontrolIsWellFormed # control #&& pasInt # pat 1 (pto control) #== pconstant stageTerminal

-- Initial control & wire codec -------------------------------------------------

-- | @ledger_output_proof_v1.initial_control_v1(output_index, total_length, item_commitment)@.
pinitialControl :: Term s (PInteger :--> PInteger :--> PByteString :--> PProofControl)
pinitialControl = phoistAcyclic $ plam $ \outputIdx totalLen itemComm ->
  pguard (0 #<= outputIdx #&& 0 #< totalLen #&& plengthBS # itemComm #== 32) $
    pcon . PProofControl $
      foldr
        (\x acc -> pconsBuiltin # x # acc)
        initialTail
        [ pconstant (PD.I version)
        , pconstant (PD.I stageStructure)
        , pI outputIdx
        , pI totalLen
        , pB itemComm
        ]
  where
    initialTail :: Term s (PBuiltinList PData)
    initialTail =
      pconsBuiltin
        # Scan.ptoControlData Scan.pinitialControl
        # pconstant @(PBuiltinList PData)
          [ PD.Constr 1 []
          , PD.Constr 1 []
          , PD.I 0
          , PD.List []
          , PD.Constr 1 []
          , PD.Constr 1 []
          , PD.Constr 1 []
          , PD.Constr 1 []
          , PD.Constr 1 []
          , PD.Constr 1 []
          , PD.Constr 1 []
          ]

-- | Fixed trailing CBOR suffix for items 5..16 of an initial control.
initialControlSuffix :: ByteString
initialControlSuffix =
  Scan.initialControlCbor
    <> "\xd8\x7a\x80\xd8\x7a\x80\x00\x80\xd8\x7a\x80\xd8\x7a\x80"
    <> "\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80"

-- | @ledger_output_proof_v1.encode_initial_control_v1(output_index, total_length, item_commitment)@.
pencodeInitialControl :: Term s (PInteger :--> PInteger :--> PByteString :--> PByteString)
pencodeInitialControl = phoistAcyclic $ plam $ \outputIdx totalLen itemComm ->
  pguard (0 #<= outputIdx #&& 0 #< totalLen #&& plengthBS # itemComm #== 32) $
    pconstant "\x91\x01\x00"
      <> pserialiseData # pI outputIdx
      <> pserialiseData # pI totalLen
      <> pconstant "\x58\x20"
      <> itemComm
      <> pconstant initialControlSuffix

pencodeOptSpanWindow :: Term s (PData :--> PByteString)
pencodeOptSpanWindow = phoistAcyclic $ plam $ \optD ->
  pencodeOpt
    ( \w ->
        pfieldsN 3 (pconstrFields w) $ \case
          [sD, lD, dD] -> \_ ->
            pconstant "\x83" <> pserialiseData # sD <> pserialiseData # lD <> pconstant "\x58\x20" <> pasByteStr # dD
          _ -> \_ -> perror
    )
    optD

pencodeOptFact :: Term s (PData :--> PByteString)
pencodeOptFact = phoistAcyclic $ plam $ \optD ->
  pconstr optD $ \tag fs ->
    pif
      (tag #== 1)
      (pconstant "\xd8\x7a\x80")
      (pconstant "\xd8\x79\x9f\x58\x20" <> pasByteStr # pat 0 fs <> pconstant "\xff")

-- | @ledger_output_proof_v1.encode_control_v1(control)@.
pencodeControl :: Term s (PProofControl :--> PByteString)
pencodeControl = phoistAcyclic $ plam $ \control ->
  pguard (pcontrolIsWellFormed # control) $
    pfieldsN 17 (pto control) $ \case
      [_, stD, idxD, lenD, commD, scanD, valOptD, datOptD, refCntD, refPeaksD, hashOptD, natOptD, winOptD, f0D, f1D, f2D, f3D] -> \_ ->
        catBS
          [ pconstant "\x91\x01" <> pconsByte # (pasInt # stD) # (pserialiseData # idxD <> pserialiseData # lenD <> pconstant "\x58\x20" <> pasByteStr # commD)
          , Scan.pencodeControl # Scan.pfromControlData scanD
          , pencodeOpt (\v -> Value.pencodeControl # pvalueControlFromConstrData v) valOptD
          , pencodeOpt (\d -> Traverse.pencodeControl # Traverse.pfromTraverseData d) datOptD
          , pserialiseData # refCntD <> pencodeFrontier # (pasList # refPeaksD)
          , pencodeOpt (\h -> Blake2b.p224EncodeControl # Blake2b.pfromControlData h) hashOptD
          , pencodeOpt (\n -> NativeScan.pencodeStructureControlV1 # pnativeFromConstrData n) natOptD
          , pencodeOptSpanWindow # winOptD
          , pencodeOptFact # f0D <> pencodeOptFact # f1D <> pencodeOptFact # f2D <> pencodeOptFact # f3D
          ]
      _ -> \_ -> perror

pdecodeOpt :: (Term s PData -> Term s PData) -> Term s PData -> Term s PData
pdecodeOpt f optD =
  pconstr optD $ \tag fs ->
    pcaseInt
      tag
      [ pnonEmpty fs $ \v more -> pnoMore more (pconstrOf 0 [f v])
      , pnoMore fs noneD
      ]

pdecodeOptFact :: Term s (PData :--> PData)
pdecodeOptFact = phoistAcyclic $ plam $ \optD ->
  pdecodeOpt (\v -> pB (pasByteStr # v)) optD

-- | @ledger_output_proof_v1.decode_control_v1(control_cbor)@.
pdecodeControl :: Term s (PByteString :--> PProofControl)
pdecodeControl = phoistAcyclic $ plam $ \controlCbor ->
  plet (pdecode # pconstant dataBound # controlCbor) $ \decoded ->
    pfieldsN 17 (pasList # decoded) $ \case
      [vD, stD, idxD, lenD, commD, scanD, valOptD, datOptD, refCntD, refPeaksD, hashOptD, natOptD, winOptD, f0D, f1D, f2D, f3D] -> \more ->
        pnoMore more $
          plet
            ( pcon . PProofControl $
                foldr
                  (\x acc -> pconsBuiltin # x # acc)
                  (pcon PNil)
                  [ pI (pasInt # vD)
                  , pI (pasInt # stD)
                  , pI (pasInt # idxD)
                  , pI (pasInt # lenD)
                  , pB (pasByteStr # commD)
                  , Scan.ptoControlData (Scan.pcontrolFromData # scanD)
                  , pdecodeOpt (\v -> pvalueControlToConstrData (Value.pcontrolFromData # v)) valOptD
                  , pdecodeOpt (\d -> Traverse.ptoTraverseData (Traverse.pcontrolFromData # d)) datOptD
                  , pI (pasInt # refCntD)
                  , plistData # (pdecodeFrontierPeaks # refPeaksD)
                  , pdecodeOpt (\h -> Blake2b.ptoControlData (Blake2b.p224ControlFromData # h)) hashOptD
                  , pdecodeOpt (\n -> pnativeToConstrData (NativeScan.pstructureControlFromDataV1 # n)) natOptD
                  , pdecodeOpt
                      ( \w ->
                          pfieldsN 3 (pasList # w) $ \case
                            [sD, lD, dD] -> \wm ->
                              pnoMore wm $ pconstrOf 0 [pI (pasInt # sD), pI (pasInt # lD), pB (pasByteStr # dD)]
                            _ -> \_ -> perror
                      )
                      winOptD
                  , pdecodeOptFact # f0D
                  , pdecodeOptFact # f1D
                  , pdecodeOptFact # f2D
                  , pdecodeOptFact # f3D
                  ]
            )
            $ \control -> pguard (pencodeControl # control #== controlCbor) control
      _ -> \_ -> perror

-- Chunk, span & window authentication ------------------------------------------

poutputChunkProofMatches ::
  Term s (PInteger :--> PInteger :--> PByteString :--> PData :--> PInteger :--> PBool)
poutputChunkProofMatches = phoistAcyclic $ plam $ \outputIdx totalLen itemComm proofD chunkIdx ->
  pats [1, 2, 3, 4] (pconstrFields proofD) $ \case
    [fieldIdxD, itemIdxD, totLenD, cIdxD] ->
      pasInt # fieldIdxD #== pconstant outputFieldIndex
        #&& pasInt # itemIdxD #== outputIdx
        #&& pasInt # totLenD #== totalLen
        #&& pasInt # cIdxD #== chunkIdx
        #&& pverifyChunk # itemComm # proofD
    _ -> perror

-- | @ledger_output_proof_v1.authenticated_chunk_window_for_output@.
pauthenticatedChunkWindowForOutput ::
  Term s (PInteger :--> PInteger :--> PByteString :--> PInteger :--> PData :--> PBool :--> PMaybe (PPair PByteString PInteger))
pauthenticatedChunkWindowForOutput = phoistAcyclic $ plam $ \outputIdx totalLen itemComm cursor witness requireNext ->
  pconstr witness $ \wTag wFs ->
    pif
      (wTag #== 1)
      ( pfieldsN 2 wFs $ \case
          [chunkProofD, nextOptD] -> \_ ->
            plet (pdiv # cursor # pconstant chunkBytes) $ \chunkIdx ->
              plet (pchunkCount # totalLen) $ \chunkCnt ->
                pif
                  (pinvert (poutputChunkProofMatches # outputIdx # totalLen # itemComm # chunkProofD # chunkIdx))
                  (pcon PNothing)
                  ( plet (pasByteStr # pat 5 (pconstrFields chunkProofD)) $ \chunkBs ->
                      plet (cursor - chunkIdx * pconstant chunkBytes) $ \localOff ->
                        pif
                          (requireNext #&& chunkIdx + 1 #< chunkCnt)
                          ( pconstr nextOptD $ \nt nfs ->
                              pif
                                (nt #== 0)
                                ( plet (pat 0 nfs) $ \nextProofD ->
                                    pif
                                      (poutputChunkProofMatches # outputIdx # totalLen # itemComm # nextProofD # (chunkIdx + 1))
                                      (pcon (PJust (pcon (PPair (chunkBs <> pasByteStr # pat 5 (pconstrFields nextProofD)) localOff))))
                                      (pcon PNothing)
                                )
                                (pcon PNothing)
                          )
                          ( pif
                              (pisNone # nextOptD)
                              (pcon (PJust (pcon (PPair chunkBs localOff))))
                              (pcon PNothing)
                          )
                  )
          _ -> \_ -> perror
      )
      (pcon PNothing)

-- | @ledger_output_proof_v1.authenticated_output_span_for_output@.
pauthenticatedOutputSpanForOutput ::
  Term s (PInteger :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PData :--> PMaybe PByteString)
pauthenticatedOutputSpanForOutput = phoistAcyclic $ plam $ \outputIdx totalLen itemComm absStart len witness ->
  pif
    (len #<= 0 #|| pconstant chunkBytes #< len #|| absStart #< 0 #|| totalLen #< absStart + len)
    (pcon PNothing)
    ( pconstr witness $ \wTag wFs ->
        pif
          (wTag #== 1)
          ( pfieldsN 2 wFs $ \case
              [chunkProofD, nextOptD] -> \_ ->
                plet (pdiv # absStart # pconstant chunkBytes) $ \firstIdx ->
                  plet (pdiv # (absStart + len - 1) # pconstant chunkBytes) $ \lastIdx ->
                    plet (absStart - firstIdx * pconstant chunkBytes) $ \localStart ->
                      pif
                        ( firstIdx + 1 #< lastIdx
                            #|| pinvert (poutputChunkProofMatches # outputIdx # totalLen # itemComm # chunkProofD # firstIdx)
                        )
                        (pcon PNothing)
                        ( plet (pasByteStr # pat 5 (pconstrFields chunkProofD)) $ \firstBs ->
                            pif
                              (lastIdx #== firstIdx)
                              ( pif
                                  (pisNone # nextOptD)
                                  (pcon (PJust (psliceBS # localStart # len # firstBs)))
                                  (pcon PNothing)
                              )
                              ( pconstr nextOptD $ \nt nfs ->
                                  pif
                                    (nt #== 0)
                                    ( plet (pat 0 nfs) $ \nextProofD ->
                                        pif
                                          (poutputChunkProofMatches # outputIdx # totalLen # itemComm # nextProofD # lastIdx)
                                          (pcon (PJust (psliceBS # localStart # len # (firstBs <> pasByteStr # pat 5 (pconstrFields nextProofD)))))
                                          (pcon PNothing)
                                    )
                                    (pcon PNothing)
                              )
                        )
              _ -> \_ -> perror
          )
          (pcon PNothing)
    )

-- | @ledger_output_proof_v1.window_covers_v1(span_window, absolute_start, length)@.
pwindowCovers :: Term s (PData :--> PInteger :--> PInteger :--> PBool)
pwindowCovers = phoistAcyclic $ plam $ \spanWinOpt absStart len ->
  pconstr spanWinOpt $ \tag fs ->
    pif
      (tag #== 1)
      (pconstant False)
      ( pfieldsN 2 (pconstrFields (pat 0 fs)) $ \case
          [wsD, wlD] -> \_ ->
            plet (pasInt # wsD) $ \ws ->
              0 #< len #&& ws #<= absStart #&& absStart + len #<= ws + pasInt # wlD
          _ -> \_ -> perror
      )

-- | @ledger_output_proof_v1.bound_window_bytes_v1(span_window, absolute_start, length, bytes)@.
pboundWindowBytes :: Term s (PData :--> PInteger :--> PInteger :--> PByteString :--> PMaybe PByteString)
pboundWindowBytes = phoistAcyclic $ plam $ \spanWinOpt absStart len bs ->
  pconstr spanWinOpt $ \tag fs ->
    pif
      (tag #== 1)
      (pcon PNothing)
      ( pfieldsN 3 (pconstrFields (pat 0 fs)) $ \case
          [wsD, wlD, wdD] -> \_ ->
            plet (pasInt # wsD) $ \ws ->
              pif
                ( 0 #< len
                    #&& ws #<= absStart
                    #&& absStart + len #<= ws + pasInt # wlD
                    #&& pblake2b_256 # bs #== pasByteStr # wdD
                )
                (pcon (PJust (psliceBS # (absStart - ws) # len # bs)))
                (pcon PNothing)
          _ -> \_ -> perror
      )

-- | @ledger_output_proof_v1.reference_script_chunk_span_v1(item_offset, item_length, chunk_index)@.
preferenceScriptChunkSpan :: Term s (PInteger :--> PInteger :--> PInteger :--> PPair PInteger PInteger)
preferenceScriptChunkSpan = phoistAcyclic $ plam $ \itemOff itemLen chunkIdx ->
  pcon (PPair (itemOff + chunkIdx * pconstant chunkBytes) (pexpectedChunkLength # itemLen # chunkIdx))

-- | @ledger_output_proof_v1.script_hash_content_span_v1(reference_script_offset, cursor, total_length)@.
pscriptHashContentSpan :: Term s (PInteger :--> PInteger :--> PInteger :--> PPair PInteger PInteger)
pscriptHashContentSpan = phoistAcyclic $ plam $ \refOff cursor totalLen ->
  plet (totalLen - cursor) $ \remBytes ->
    plet (pif (remBytes #< pconstant Blake2b.blockBytes) remBytes (pconstant Blake2b.blockBytes)) $ \expectedLen ->
      pif
        (cursor #== 0)
        (pcon (PPair refOff (expectedLen - 1)))
        (pcon (PPair (refOff + cursor - 1) expectedLen))

-- | @ledger_output_proof_v1.attach_window_length_v1(total_length, start)@.
pattachWindowLength :: Term s (PInteger :--> PInteger :--> PInteger)
pattachWindowLength = phoistAcyclic $ plam $ \totalLen start ->
  plet (totalLen - start) $ \remBytes ->
    pif (remBytes #< pconstant chunkBytes) remBytes (pconstant chunkBytes)

-- Descriptor fact commitments --------------------------------------------------

-- | @ledger_output_proof_v1.fact_digest_v1(payload)@.
pfactDigest :: Term s (PBuiltinList PData :--> PByteString)
pfactDigest = phoistAcyclic $ plam $ \payload ->
  pblake2b_256 # (pserialiseData # (plistData # payload))

-- | @ledger_output_proof_v1.fact_digest_v1@ directly on a @ListData@ payload.
pfactDigestData :: Term s PData -> Term s PByteString
pfactDigestData d = pblake2b_256 # (pserialiseData # d)

-- | @ledger_output_proof_v1.reference_script_fact_payload_v1(descriptor)@ on an unpacked 'PCommitment'.
preferenceScriptFactPayload :: Term s (PCommitment :--> PBuiltinList PData)
preferenceScriptFactPayload = phoistAcyclic $ plam $ \desc ->
  pmatch desc $ \d ->
    pconsBuiltin
      # pI d.referenceScriptLanguage
      # ( pconsBuiltin
            # pB d.referenceScriptHash
            # ( pconsBuiltin
                  # pI d.referenceScriptTotalLength
                  # (pconsBuiltin # pB d.referenceScriptItemCommitment # pcon PNil)
              )
        )

-- | @ledger_output_proof_v1.reference_script_fact_payload_v1(descriptor)@ directly on @LedgerOutputCommitmentV1@ @Data@.
preferenceScriptFactPayloadData :: Term s (PData :--> PBuiltinList PData)
preferenceScriptFactPayloadData = phoistAcyclic $ plam $ \descD ->
  pfieldsN 4 (pdropStatic 9 (pconstrFields descD)) $ \case
    [langD, hashD, lenD, commD] -> \_ ->
      pconsBuiltin
        # langD
        # (pconsBuiltin # hashD # (pconsBuiltin # lenD # (pconsBuiltin # commD # pcon PNil)))
    _ -> \_ -> perror

-- | @ledger_output_proof_v1.fact_commitment_v1(role, descriptor_cbor, claimed_value_summary, claimed_datum_summary)@.
pfactCommitment :: Term s (PInteger :--> PByteString :--> PData :--> PData :--> PByteString)
pfactCommitment = phoistAcyclic $ plam $ \role descCbor valSumD datSumD ->
  pcaseInt
    role
    [ pfactDigest # (pconsBuiltin # pB descCbor # pcon PNil)
    , pfactDigest # (preferenceScriptFactPayload # (pdecodeCommitment # descCbor))
    , pfactDigest # (pconsBuiltin # datSumD # pcon PNil)
    , pfactDigest # (pconsBuiltin # valSumD # pcon PNil)
    ]

-- | @ledger_output_proof_v1.fact_v1(control, role)@.
pfactV1 :: Term s (PProofControl :--> PInteger :--> PData)
pfactV1 = phoistAcyclic $ plam $ \control role ->
  pats [13, 14, 15, 16] (pto control) $ \case
    [f0, f1, f2, f3] -> pcaseInt role [f0, f1, f2, f3]
    _ -> perror

-- | @ledger_output_proof_v1.with_fact_v1(control, role, commitment)@.
pwithFactV1 :: Term s (PProofControl :--> PInteger :--> PByteString :--> PProofControl)
pwithFactV1 = phoistAcyclic $ plam $ \control role comm ->
  pfieldsN 13 (pto control) $ \prefix rest ->
    pfieldsN 4 rest $ \case
      [f0, f1, f2, f3] -> \_ ->
        plet (pconstrOf 0 [pB comm]) $ \v ->
          plet
            ( pcaseInt
                role
                [ pconsBuiltin # v # (pconsBuiltin # f1 # (pconsBuiltin # f2 # (pconsBuiltin # f3 # pcon PNil)))
                , pconsBuiltin # f0 # (pconsBuiltin # v # (pconsBuiltin # f2 # (pconsBuiltin # f3 # pcon PNil)))
                , pconsBuiltin # f0 # (pconsBuiltin # f1 # (pconsBuiltin # v # (pconsBuiltin # f3 # pcon PNil)))
                , pconsBuiltin # f0 # (pconsBuiltin # f1 # (pconsBuiltin # f2 # (pconsBuiltin # v # pcon PNil)))
                ]
            )
            $ \tail4 ->
              pcon . PProofControl $ foldr (\x acc -> pconsBuiltin # x # acc) tail4 prefix
      _ -> \_ -> perror

-- | @ledger_output_proof_v1.facts_complete_v1(control)@.
pfactsComplete :: Term s (PProofControl :--> PBool)
pfactsComplete = phoistAcyclic $ plam $ \control ->
  pats [13, 14, 15, 16] (pto control) $ \case
    [f0, f1, f2, f3] ->
      pinvert (pisNone # f0)
        #&& pinvert (pisNone # f1)
        #&& pinvert (pisNone # f2)
        #&& pinvert (pisNone # f3)
    _ -> perror

-- | @ledger_output_proof_v1.facts_are_exact_v1(control, descriptor_cbor)@.
pfactsAreExact :: Term s (PProofControl :--> PByteString :--> PBool)
pfactsAreExact = phoistAcyclic $ plam $ \control descCbor ->
  pterminalIsExact # control
    #&& pconstr
      (pat 13 (pto control))
      ( \tag fs ->
          tag #== 0 #&& pasByteStr # pat 0 fs #== pfactDigest # (pconsBuiltin # pB descCbor # pcon PNil)
      )
