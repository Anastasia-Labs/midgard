{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Port of @onchain/aiken/lib/midgard/fraud-proofs/native-script-decoding/engine.ak@
(@midgard/fraud_proofs/native_script_decoding/engine@): shared scan engine for
@witness_script_decoding@ (P071), @output_reference_script_decoding@ (P072),
and @native_script_decoding@ (P073).

Exposes the constant-size thread-state helpers, bounded-item chunk-window
authentication, versioned-script machine bind, budgeted multi-step scan fold
over "Midgard.Lib.NativeScript.Scan", and direction-B accusation extractor.
-}
module Midgard.FaultProof.NativeScriptDecoding.Engine (
  -- * Constants
  outpointSourceSpend,
  outpointSourceReference,
  refusalClassMalformed,
  refusalClassNodeLimit,
  refusalClassDepthLimit,
  classPending,
  languageUnbound,
  maxTokenByteWidth,
  machineControlDomain,

  -- * Shared CBOR helpers
  pserialiseInt,
  pencodeDefiniteBytes,

  -- * Scan window & outcomes
  PScanWindowV1 (..),
  PMachineBindResultV1 (..),
  PScanOutcomeV1 (..),

  -- * Thread state helpers (@native_script_decoding@)
  ppreBindScanStateV1,
  phashMachineControlV1,

  -- * Chunk-window authentication
  pauthenticatedItemWindowV1,
  pauthenticatedScanWindowV1,

  -- * Machine bind & budgeted scan fold
  pbindMachineV1,
  pbudgetedScanV1,

  -- * Direction-B accusation extractor
  pscanAccusationOfV1,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.BoundedItem (chunkBytes, pchunkCount, pverifyChunk)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisNone,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (outputFieldIndex)
import Midgard.Lib.NativeScript.Scan (
  PStructureControlV1 (..),
  PStructureStepV1 (..),
  PVersionedScriptHeaderV1 (..),
  pfinalizeStructureV1,
  pframeFromData,
  pinitialStructureControlV1,
  pstructureFrameStepV1,
  pstructureTokenStepV1,
  pversionedScriptHeaderV1,
  stageFrame,
  stageTerminal,
  stageToken,
 )
import Midgard.Lib.NativeTx.Codec (pbytesHead, pcborUint)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, I))

-- Constants -------------------------------------------------------------------

outpointSourceSpend, outpointSourceReference :: Integer
outpointSourceSpend = 0
outpointSourceReference = 1

refusalClassMalformed, refusalClassNodeLimit, refusalClassDepthLimit :: Integer
refusalClassMalformed = 0
refusalClassNodeLimit = 1
refusalClassDepthLimit = 2

classPending, languageUnbound, maxTokenByteWidth :: Integer
classPending = -1
languageUnbound = -2
maxTokenByteWidth = 33

machineControlDomain :: ByteString
machineControlDomain = "midgard/fraud-proofs/native-script-decoding/control-v1"

-- Shared CBOR helpers ---------------------------------------------------------

{- | @cbor.serialise(n)@ for any integer: fast major-0 head below @2^64@,
@serialiseData@ for negative integers and bignums.
-}
pserialiseInt :: Term s (PInteger :--> PByteString)
pserialiseInt = plam $ \n ->
  pif
    (0 #<= n #&& n #< pconstant (18_446_744_073_709_551_616 :: Integer))
    (pcborUint # n)
    (pserialiseData # pforgetData (pdata n))

-- | @encode_definite_bytes(bs)@: canonical definite CBOR byte-string header + bytes.
pencodeDefiniteBytes :: Term s (PByteString :--> PByteString)
pencodeDefiniteBytes = plam $ \bs ->
  pbytesHead # (plengthBS # bs) <> bs

-- Scan window & outcome types -------------------------------------------------

-- | @ScanWindowV1 { bytes, start_offset }@.
data PScanWindowV1 (s :: S) = PScanWindowV1 (Term s PByteString) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PScanWindowV1 instance PlutusType PScanWindowV1

-- | @MachineBindResultV1@.
data PMachineBindResultV1 (s :: S)
  = PMachineBindMalformed
  | PMachineBindNonNative (Term s PInteger)
  | PMachineBound (Term s PStructureControlV1)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PMachineBindResultV1 instance PlutusType PMachineBindResultV1

-- | @ScanOutcomeV1@.
data PScanOutcomeV1 (s :: S)
  = PScanAdvanced (Term s PStructureControlV1)
  | PScanRefused (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PScanOutcomeV1 instance PlutusType PScanOutcomeV1

-- Thread state helpers --------------------------------------------------------

-- | @pre_bind_scan_state_v1@.
ppreBindScanStateV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData
ppreBindScanStateV1 dirD srcD txIdD orderIdD reasonD priorD opSrcD opCurD =
  pconstrOf
    0
    [ dirD
    , srcD
    , txIdD
    , orderIdD
    , reasonD
    , priorD
    , opSrcD
    , opCurD
    , pconstant (B "")
    , pconstant (I languageUnbound)
    , pconstant (I (-1))
    , pconstant (I (-1))
    , pconstant (B "")
    , pconstant (B "")
    , pconstant (I classPending)
    ]

-- | @hash_machine_control_v1(control_cbor)@.
phashMachineControlV1 :: Term s (PByteString :--> PByteString)
phashMachineControlV1 = plam $ \ctrlCbor ->
  pblake2b_256 # (pconstant machineControlDomain <> ctrlCbor)

-- Chunk-window authentication -------------------------------------------------

{- | Verify one @ChunkProofV1@ against @(fieldIdx, itemIdx, totalLen, comm,
expectedIdx)@ and return its @chunk@ bytes.
-}
pverifyBoundChunk :: Term s (PInteger :--> PInteger :--> PInteger :--> PByteString :--> PInteger :--> PData :--> PByteString)
pverifyBoundChunk = plam $ \fieldIdx itemIdx totalLen comm expectedIdx proofD ->
  pats [1, 2, 3, 4, 5] (pconstrFields proofD) $ \case
    [fD, iD, tD, cD, chunkD] ->
      pguard
        ( pasInt # fD #== fieldIdx
            #&& pasInt # iD #== itemIdx
            #&& pasInt # tD #== totalLen
            #&& pasInt # cD #== expectedIdx
            #&& pverifyChunk # comm # proofD
        )
        (pasByteStr # chunkD)
    _ -> perror

{- | Shared chunk-window authenticator for @witness_script_decoding@ (field 6)
and @output_reference_script_decoding@ (field 2). Does NOT enforce
@cursor < total_length@ directly (matching both families' @rule.ak@;
'pverifyChunk' still checks @chunk_index < chunk_count(total_length)@).
-}
pauthenticatedItemWindowV1 ::
  Term s (PInteger :--> PInteger :--> PInteger :--> PByteString :--> PInteger :--> PData :--> PData :--> PScanWindowV1)
pauthenticatedItemWindowV1 = plam $ \fieldIdx itemIdx totalLen comm cursor proofD nextProofOptD ->
  plet pverifyBoundChunk $ \verifyChunk ->
    plet (pquot # cursor # pconstant chunkBytes) $ \idx ->
      plet (verifyChunk # fieldIdx # itemIdx # totalLen # comm # idx # proofD) $ \chunk0 ->
        plet (idx * pconstant chunkBytes) $ \startOff ->
          pif
            (idx + 1 #< pchunkCount # totalLen)
            ( pconstr nextProofOptD $ \tag fs ->
                pguard (tag #== 0) $
                  plet (verifyChunk # fieldIdx # itemIdx # totalLen # comm # (idx + 1) # pat 0 fs) $ \chunk1 ->
                    pcon (PScanWindowV1 (chunk0 <> chunk1) startOff)
            )
            ( pguard (pisNone # nextProofOptD) $
                pcon (PScanWindowV1 chunk0 startOff)
            )

{- | @authenticated_scan_window_v1@ of @native_script_decoding/engine.ak@:
adds @0 <= cursor && cursor < total_length@ before authenticating field 2.
-}
pauthenticatedScanWindowV1 ::
  Term s (PInteger :--> PInteger :--> PByteString :--> PInteger :--> PData :--> PData :--> PScanWindowV1)
pauthenticatedScanWindowV1 = plam $ \outIdx totalLen comm cursor proofD nextProofOptD ->
  pguard (0 #<= cursor #&& cursor #< totalLen) $
    pauthenticatedItemWindowV1 # pconstant outputFieldIndex # outIdx # totalLen # comm # cursor # proofD # nextProofOptD

-- Machine bind & budgeted scan fold -------------------------------------------

-- | @bind_machine_v1(first_chunk, total_length)@.
pbindMachineV1 :: Term s (PByteString :--> PInteger :--> PMachineBindResultV1)
pbindMachineV1 = plam $ \firstChunk totalLen ->
  pmatch (pversionedScriptHeaderV1 # firstChunk # totalLen) $ \case
    PNothing -> pcon PMachineBindMalformed
    PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 lang payOff payLen) ->
      pif
        (lang #/= 0)
        (pcon (PMachineBindNonNative lang))
        ( pif
            (payLen #== 0)
            (pcon PMachineBindMalformed)
            (pcon (PMachineBound (pinitialStructureControlV1 # payOff # payLen)))
        )

{- | @budgeted_scan_v1(control, window, frames, max_steps)@: unpacks @window@
and computes @window_end@ once outside the loop, converting each
@NativeScriptFrameV1@ from @Data@ lazily only when consumed in @stageFrame@.
-}
pbudgetedScanV1 ::
  Term s (PStructureControlV1 :--> PMaybe PScanWindowV1 :--> PBuiltinList PData :--> PInteger :--> PScanOutcomeV1)
pbudgetedScanV1 = plam $ \initCtrl mWin initFrames initSteps ->
  let runLoop hasWin winBytes winStart winEnd =
        ( pfix $ \self -> plam $ \ctrl frames steps ->
            pif
              (steps #<= 0)
              (pcon (PScanAdvanced ctrl))
              ( pmatch ctrl $ \(PStructureControlV1 _ stage _ cursor end _ _ _) ->
                  let handleStep nextFrames mRes =
                        pmatch mRes $ \case
                          PNothing -> perror
                          PJust stRes -> pmatch stRes $ \case
                            PStructureAdvanced nextCtrl -> self # nextCtrl # nextFrames # (steps - 1)
                            PStructureInvalid -> pcon (PScanRefused (pconstant refusalClassMalformed))
                            PStructureNodeLimit -> pcon (PScanRefused (pconstant refusalClassNodeLimit))
                            PStructureDepthLimit -> pcon (PScanRefused (pconstant refusalClassDepthLimit))
                   in pif
                        (stage #== pconstant stageTerminal)
                        (pcon (PScanAdvanced ctrl))
                        ( pif
                            (stage #== pconstant stageToken)
                            ( pif
                                ( hasWin
                                    #&& winStart #<= cursor
                                    #&& cursor #< winEnd
                                    #&& (end #<= winEnd #|| pconstant maxTokenByteWidth #<= winEnd - cursor)
                                )
                                (handleStep frames (pstructureTokenStepV1 # ctrl # winBytes # (cursor - winStart)))
                                (pcon (PScanAdvanced ctrl))
                            )
                            ( pif
                                (stage #== pconstant stageFrame)
                                ( pcaseList frames (pcon (PScanAdvanced ctrl)) $ \frameD rest ->
                                    handleStep rest (pstructureFrameStepV1 # ctrl # pframeFromData frameD)
                                )
                                (handleStep frames (pfinalizeStructureV1 # ctrl))
                            )
                        )
              )
        )
          # initCtrl
          # initFrames
          # initSteps
   in pmatch mWin $ \case
        PNothing -> runLoop (pconstant False) (pconstant "") 0 0
        PJust w -> pmatch w $ \(PScanWindowV1 bytes startOff) ->
          plet (startOff + plengthBS # bytes) $ \winEnd ->
            runLoop (pconstant True) bytes startOff winEnd

-- Direction-B accusation extractor --------------------------------------------

{- | @scan_accusation_of_v1(reason)@: matches
@ResolvedReferenceScriptMalformed@ (20), @ResolvedReferenceScriptNodeLimit@ (21),
and @ResolvedReferenceScriptDepthLimit@ (22), handing @(scanClass, sourceKind,
inputIndex)@ to the continuation.
-}
pscanAccusationOfV1 ::
  Term s PData ->
  (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pscanAccusationOfV1 reason k =
  pconstr reason $ \tag fs ->
    pguard (20 #<= tag #&& tag #<= 22) $
      pfieldsN 2 fs $ \case
        [srcD, idxD] -> \_ -> k (tag - 20) (pasInt # srcD) (pasInt # idxD)
        _ -> \_ -> perror
