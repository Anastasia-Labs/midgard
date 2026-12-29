{-# LANGUAGE DuplicateRecordFields #-}

{- | Script-sources redeemer normalization envelopes, action identities,
execution attestations, and serialization templates of
@onchain/aiken/lib/midgard/script-sources-redeemer-normalization-v1.ak@ (100%).

Optimizations over the Aiken source:

* 'pverifyRawEnvelopeV1' on @action_family == finish_data_family@ (8) reuses
  the already-decoded 29-item @Data@ list and single-pass 'pitemRangeFromItemsV1'
  instead of calling @cbor_deserialise@ a second time inside @open_frame_v1@.
* 'pexecutionAttestationIsBoundToEnvelopeV1' checks inclusive-slice membership
  in one traversal without allocating an intermediate sliced list.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerNorm (
  -- * Constants
  version,
  foldMapFamily,
  finalizeFrameFamily,
  scriptSourcesCarrier,
  cekContextCarrier,
  openHeaderFamily,
  openTailFamily,
  headFamily,
  attachScalarFamily,
  foldListFamily,
  advanceFamily,
  finishDataFamily,
  invalidFamily,
  envelopeDomain,
  outerNormalizedDomain,
  executionAttestedDomain,

  -- * Action & auxiliary identities
  pnarrowPreimageHashV1,
  pcanonicalAuxiliaryHashV1,
  pauxiliaryItemFields,
  pitemAuxiliaryHashWithCbor,
  pcanonicalItemActionHashWithCbor,
  pcanonicalItemActionHash,
  pcanonicalActionHashV1,
  ptraversalActionIdentityV1,

  -- * Raw envelope & provenance
  pverifyRawEnvelopeV1,
  pcarrierIdentity,
  penvelopeCommitmentV1,
  penvelopeStateIsBoundV1,
  pbaseProvenanceIdentityV1,

  -- * Attestation, settlement & traversal templates
  pexecutionAttestationIsBoundToEnvelopeV1,
  pexecutionAttestationSettlementIsExactV1,
  pexecutionAttestationSettlementIsExactV1Fast,
  pexecutionAttestedStateV1,
  ptraversalSerializationTemplateV1,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.FaultProof.ValidationMachine.ScriptSources.RawFrame (
  pdropExtensionV1,
  pitemRangeFromItemsV1,
 )
import Midgard.FaultProof.ValidationMachine.Shared (prejectedSuccessorIsExact)
import Midgard.FaultProof.ValidationMachine.WitnessCore (pcheckedIntD, pdecodeFrontierPeaks, pserialiseFields)
import Midgard.FaultProof.ValidationMachine.WitnessScriptSources (pstageOneRawCommonInitial)
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phaseScriptSources,
  phashValidationContext,
  phashWorkWitness,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (
  pisWinningResolution,
  ppreparedResolutionIsWellFormed,
 )
import Midgard.Lib.Cbor.Deserialise (envelopeBound, pdecode)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropStatic,
  pfieldsN,
  pguard,
  pisEmpty,
  pisNone,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesHead)
import Midgard.Lib.NativeTx.Compact.Source (ptxProofCommitmentV1)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (predeemerItemLeafHash)
import Midgard.Lib.ValidationMerkle (pappendLeaf, pencodeFrontier)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B, I))

-- Constants -------------------------------------------------------------------

version :: Integer
version = 1

foldMapFamily, finalizeFrameFamily :: Integer
foldMapFamily = 0
finalizeFrameFamily = 1

scriptSourcesCarrier, cekContextCarrier :: Integer
scriptSourcesCarrier = 0
cekContextCarrier = 1

openHeaderFamily, openTailFamily, headFamily, attachScalarFamily :: Integer
foldListFamily, advanceFamily, finishDataFamily, invalidFamily :: Integer
openHeaderFamily = 2
openTailFamily = 3
headFamily = 4
attachScalarFamily = 5
foldListFamily = 6
advanceFamily = 7
finishDataFamily = 8
invalidFamily = 9

reasonRedeemerMalformedTag :: Integer
reasonRedeemerMalformedTag = 24

envelopeDomain, outerNormalizedDomain, executionAttestedDomain :: ByteString
envelopeDomain = "MidgardScriptSourcesRedeemerEnvelopeV1"
outerNormalizedDomain = "MidgardScriptSourcesOuterNormalizedV1"
executionAttestedDomain = "MidgardScriptSourcesRedeemerExecutionAttestedV1"

resolutionIdentityDomain, auxiliaryIdentityDomain, actionIdentityDomain :: ByteString
traversalActionIdentityDomain, envelopeCommitmentDomain, baseProvenanceIdentityDomain :: ByteString
resolutionIdentityDomain = "MidgardScriptSourcesResolutionIdentityV1"
auxiliaryIdentityDomain = "MidgardScriptSourcesAuxiliaryIdentityV1"
actionIdentityDomain = "MidgardScriptSourcesNarrowActionIdentityV1"
traversalActionIdentityDomain = "MidgardScriptSourcesTraversalActionIdentityV1"
envelopeCommitmentDomain = "MidgardScriptSourcesRedeemerEnvelopeCommitmentV1"
baseProvenanceIdentityDomain = "MidgardScriptSourcesBaseProvenanceIdentityV1"

zeroHash32 :: ByteString
zeroHash32 = BS.replicate 32 0

-- Internal helpers ------------------------------------------------------------

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

pencodeDefiniteBytes :: Term s PByteString -> Term s PByteString
pencodeDefiniteBytes bs = pbytesHead # (plengthBS # bs) <> bs

plistHasLen :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
plistHasLen n xs = pnonEmpty (pdropStatic (n - 1) xs) (\_ rest -> pisEmpty rest)

-- | Whether @target@ occurs in inclusive slice @[first .. last]@ of @xs@.
plistSliceHas :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s PBool
plistSliceHas first last' target xs =
  ( pfix $ \self -> plam $ \idx ys ->
      pcaseList
        ys
        (pconstant False)
        ( \h rest ->
            pif
              (idx #< first)
              (self # (idx + 1) # rest)
              ( pif
                  (last' #< idx)
                  (pconstant False)
                  (pif (pasByteStr # h #== target) (pconstant True) (self # (idx + 1) # rest))
              )
        )
  )
    # 0
    # xs

-- Action & auxiliary identities -----------------------------------------------

-- | @script_sources_redeemer_normalization_v1.narrow_preimage_hash_v1@.
pnarrowPreimageHashV1 :: Term s PData -> Term s PData -> Term s PByteString
pnarrowPreimageHashV1 curCtrlD travActD =
  pblake2b_256
    # ( pconstant actionIdentityDomain
          <> (pserialiseData # (plistToData # (pconsBuiltin # curCtrlD # (pconsBuiltin # travActD # pcon PNil))))
      )

-- | @script_sources_redeemer_normalization_v1.canonical_auxiliary_hash_v1@.
pcanonicalAuxiliaryHashV1 :: Term s PData -> Term s PByteString
pcanonicalAuxiliaryHashV1 auxD =
  pblake2b_256 # (pconstant auxiliaryIdentityDomain <> (pserialiseData # auxD))

-- | @script_sources_item_normalization.auxiliary_item_fields@.
pauxiliaryItemFields ::
  Term s PData ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
pauxiliaryItemFields auxD k =
  pconstr auxD $ \tag fields ->
    pguard (tag #== 18) $
      pfieldsN 3 fields $ \case
        [redCtrlD, curD, witD] -> \more ->
          pnoMore more $
            pconstr redCtrlD $ \optTag optFields ->
              pguard (optTag #== 1 #&& pisEmpty optFields) $
                k curD witD
        _ -> \_ -> perror

-- Constr 18 [None, current, witness] with the two payloads already encoded.
pitemAuxiliaryHashWithCbor :: Term s PByteString -> Term s PByteString -> Term s PByteString
pitemAuxiliaryHashWithCbor curCbor witCbor =
  pblake2b_256
    # ( pconstant (auxiliaryIdentityDomain <> "\xd9\x05\x0b\x9f\xd8\x7a\x80")
          <> (curCbor <> (witCbor <> pconstant "\xff"))
      )

-- | @script_sources_redeemer_normalization_v1.canonical_item_action_hash@ reusing
-- already-serialised @curCbor = pserialiseData # curCtrlD@ and
-- @witCbor = pserialiseData # itemWitnessD@ (since @itemWitnessD = Constr 0 [a,b,c]@
-- encodes as @d8 79 9f <a_cbor> <b_cbor> <c_cbor> ff@, slicing from byte 3 yields
-- the exact field sequence plus closing @ff@ without re-serialising chunk proofs).
pcanonicalItemActionHashWithCbor :: Term s (PByteString :--> PData :--> PByteString :--> PInteger :--> PByteString)
pcanonicalItemActionHashWithCbor = phoistAcyclic $ plam $ \curCbor itemWitnessD witCbor actionFamily ->
  pconstr itemWitnessD $ \wTag wFields ->
    pfieldsN 3 wFields $ \case
      [itemActD, chunkProofD, nextChunkProofD] -> \extra ->
        pnoMore extra $
          pguard (wTag #== 0) $
            pconstr itemActD $ \itemTag itemFields ->
              pif
                (pconstant foldMapFamily #<= actionFamily #&& actionFamily #<= pconstant finalizeFrameFamily)
                ( pfieldsN 1 itemFields $ \case
                    [travActD] -> \extraI ->
                      pnoMore extraI $
                        pconstr travActD $ \tTag tFields ->
                          pguard
                            ( itemTag #== 2
                                #&& pisNone # chunkProofD
                                #&& pisNone # nextChunkProofD
                                #&& pif
                                  (actionFamily #== pconstant foldMapFamily)
                                  (tTag #== 7 #&& plistHasLen 6 tFields)
                                  (tTag #== 8 #&& plistHasLen 2 tFields)
                            )
                            ( pblake2b_256
                                # ( pconstant (actionIdentityDomain <> "\x9f")
                                      <> (curCbor <> ((pserialiseData # travActD) <> pconstant "\xff"))
                                  )
                            )
                    _ -> \_ -> perror
                )
                ( plet
                    ( pdelay $
                        pnonEmpty itemFields $ \travActD more ->
                          pnoMore more $
                            pconstr travActD $ \tTag tFields ->
                              itemTag #== 2
                                #&& pcaseInt
                                  (actionFamily - 4)
                                  [ 1 #<= tTag #&& tTag #<= 4 #&& pisEmpty tFields
                                  , tTag #== 5 #&& plistHasLen 1 tFields #&& pisNone # chunkProofD #&& pisNone # nextChunkProofD
                                  , tTag #== 6 #&& plistHasLen 4 tFields #&& pisNone # chunkProofD #&& pisNone # nextChunkProofD
                                  , tTag #== 0 #&& pisEmpty tFields
                                  , perror
                                  , tTag #== 0 #&& pisEmpty tFields
                                  ]
                    )
                    $ \traversal ->
                      pguard
                        ( pcaseInt
                            (actionFamily - 2)
                            [ itemTag #== 0 #&& pisEmpty itemFields
                            , itemTag #== 1 #&& pisEmpty itemFields
                            , pforce traversal
                            , pforce traversal
                            , pforce traversal
                            , pforce traversal
                            , itemTag #== 3 #&& pisEmpty itemFields #&& pisNone # chunkProofD #&& pisNone # nextChunkProofD
                            , pif (itemTag #== 0 #|| itemTag #== 1) (pisEmpty itemFields) (pforce traversal)
                            ]
                        ) $
                        pblake2b_256
                          # ( pconstant (actionIdentityDomain <> "\x9f")
                                <> (curCbor <> psliceBS # 3 # (plengthBS # witCbor - 3) # witCbor)
                            )
                )
      _ -> \_ -> perror

-- | @script_sources_redeemer_normalization_v1.canonical_item_action_hash@.
pcanonicalItemActionHash :: Term s (PData :--> PData :--> PInteger :--> PByteString)
pcanonicalItemActionHash = phoistAcyclic $ plam $ \curCtrlD itemWitnessD actionFamily ->
  pcanonicalItemActionHashWithCbor
    # (pserialiseData # curCtrlD)
    # itemWitnessD
    # (pserialiseData # itemWitnessD)
    # actionFamily

-- | @script_sources_redeemer_normalization_v1.canonical_action_hash_v1@.
pcanonicalActionHashV1 :: Term s (PData :--> PInteger :--> PByteString)
pcanonicalActionHashV1 = phoistAcyclic $ plam $ \auxD actionFamily ->
  pauxiliaryItemFields auxD $ \curCtrlD itemWitD ->
    pcanonicalItemActionHash # curCtrlD # itemWitD # actionFamily

-- | @script_sources_redeemer_normalization_v1.traversal_action_identity_v1@.
ptraversalActionIdentityV1 :: Term s PData -> Term s PByteString
ptraversalActionIdentityV1 travActD =
  pblake2b_256 # (pconstant traversalActionIdentityDomain <> (pserialiseData # travActD))

-- Raw envelope & provenance ---------------------------------------------------

-- | @script_sources_redeemer_normalization_v1.verify_raw_envelope_v1@.
pverifyRawEnvelopeV1 :: Term s (PData :--> PData :--> PData :--> PByteString :--> PInteger :--> PMaybe PData)
pverifyRawEnvelopeV1 = phoistAcyclic $ plam $ \preD transitionD auxD expNextItemHash actionFamily ->
  pfieldsN 2 (pconstrFields transitionD) $ \case
    [workWitCborD, claimedSuccD] -> \_ ->
      plet (pasByteStr # workWitCborD) $ \workWitnessCbor ->
        plet (pasList # (pdecode # pconstant envelopeBound # workWitnessCbor)) $ \items ->
          pfieldsN 29 items $ \case
            [ compactD
              , wsD
              , lengthsD
              , contextD
              , resInCntD
              , sigCntD
              , sigFrontD
              , resPeaksD
              , stageD
              , srcCntD
              , _srcPeaksD
              , redCntD
              , redPeaksD
              , replayCurD
              , replayRemHashD
              , spendIdxD
              , purpCntD
              , purpPeaksD
              , outCurD
              , outCntD
              , outPeaksD
              , outTotCntD
              , recvScanD
              , inlineSrcCntD
              , redTotCntD
              , _obsScanD
              , _mintFoldD
              , resSchedHashD
              , pendingItemHashD
              ] -> \extra ->
                pnoMore extra $
                  plet (pasByteStr # compactD) $ \compactCbor ->
                    plet (pasByteStr # wsD) $ \wsCbor ->
                      plet (pasByteStr # lengthsD) $ \lengthsCbor ->
                        plet (pasByteStr # contextD) $ \contextCbor ->
                          plet (pasByteStr # pendingItemHashD) $ \curPendingHash ->
                            plet (pasInt # resInCntD) $ \resInCnt ->
                              plet (pasInt # sigCntD) $ \sigCnt ->
                                plet (pasByteStr # sigFrontD) $ \sigFront ->
                                  plet (pasInt # redCntD) $ \redCnt ->
                                    plet (pasInt # redTotCntD) $ \redTotCnt ->
                                      plet (plengthBS # workWitnessCbor) $ \witLen ->
                                        plet (psliceBS # 0 # (witLen - 34) # workWitnessCbor) $ \pendingPrefix ->
                                          plet
                                            ( pconstant "\x98\x1d"
                                                <> pencodeDefiniteBytes compactCbor
                                                <> pencodeDefiniteBytes wsCbor
                                                <> pencodeDefiniteBytes lengthsCbor
                                                <> pencodeDefiniteBytes contextCbor
                                                <> pserialiseFields [resInCntD, sigCntD]
                                                <> pencodeDefiniteBytes sigFront
                                            )
                                            $ \canonPrefixHead ->
                                              pats [3, 4, 5, 8] (pconstrFields preD) $ \case
                                                [preTxCommD, preCtxHashD, preSrcKindD, prePcD] ->
                                                  let nextWorkWitnessCbor =
                                                        pif
                                                          (actionFamily #== pconstant finishDataFamily)
                                                          ( -- Reuse already-decoded items without running cbor_deserialise twice.
                                                            pconstr auxD $ \_ auxFields ->
                                                              pfieldsN 3 auxFields $ \case
                                                                [_, curCtrlD, _] -> \exA ->
                                                                  pnoMore exA $
                                                                    pconstr curCtrlD $ \cTag cFields ->
                                                                      pguard (cTag #== 0) $
                                                                        pfieldsN 16 cFields $ \case
                                                                          [_, _, _, _, _, curTotLenD, curCommD, _, _, _, _, _, _, _, _, _] -> \exC ->
                                                                            pnoMore exC $
                                                                              -- Earlier checks already verified canonPrefixHead, resPeaks == [],
                                                                              -- txProofCommitment, hashValidationContext, and stage == 1;
                                                                              -- open_frame_v1 additionally checks canonical 0x80 for empty resPeaks.
                                                                              pguard
                                                                                (pbyteAt workWitnessCbor (plengthBS # canonPrefixHead) #== 0x80)
                                                                                $ plet
                                                                                  ( pappendLeaf
                                                                                      # redCnt
                                                                                      # (pdecodeFrontierPeaks # redPeaksD)
                                                                                      # predeemerItemLeafHash redCnt (pasInt # curTotLenD) (pasByteStr # curCommD)
                                                                                  )
                                                                                $ \nextPeaks ->
                                                                                  pitemRangeFromItemsV1 items 29 11 2 $ \start end ->
                                                                                    pguard (end #<= witLen) $
                                                                                      plet
                                                                                        ( (psliceBS # 0 # start # workWitnessCbor)
                                                                                            <> (pserialiseData # pI (redCnt + 1))
                                                                                            <> (pencodeFrontier # nextPeaks)
                                                                                            <> (psliceBS # end # (witLen - end) # workWitnessCbor)
                                                                                        )
                                                                                        $ \folded ->
                                                                                          pdropExtensionV1 # folded # curPendingHash
                                                                          _ -> \_ -> perror
                                                                _ -> \_ -> perror
                                                          )
                                                          (pendingPrefix <> pencodeDefiniteBytes expNextItemHash)
                                                      valid =
                                                        plengthBS # curPendingHash #== 32
                                                          #&& plengthBS # expNextItemHash #== 32
                                                          #&& 34 #<= witLen
                                                          #&& psliceBS # 0 # (plengthBS # canonPrefixHead) # pendingPrefix #== canonPrefixHead
                                                          #&& psliceBS # (witLen - 34) # 34 # workWitnessCbor #== (pconstant "\x58\x20" <> curPendingHash)
                                                          #&& pconstant foldMapFamily #<= actionFamily
                                                          #&& actionFamily #<= pconstant invalidFamily
                                                          #&& pasInt # stageD #== 1
                                                          #&& ptxProofCommitmentV1 (pconstrTag preSrcKindD) compactCbor wsCbor lengthsCbor #== pasByteStr # preTxCommD
                                                          #&& phashValidationContext contextCbor #== pasByteStr # preCtxHashD
                                                          #&& 0 #<= resInCnt
                                                          #&& 0 #<= sigCnt
                                                          #&& plengthBS # sigFront #== 32
                                                          #&& plengthBS # (pasByteStr # replayRemHashD) #== 32
                                                          #&& pisEmpty (pasList # purpPeaksD)
                                                          #&& pisEmpty (pasList # outPeaksD)
                                                          #&& pasInt # outTotCntD #== 0
                                                          #&& plengthBS # (pasByteStr # resSchedHashD) #== 32
                                                          #&& pstageOneRawCommonInitial resPeaksD srcCntD replayCurD spendIdxD purpCntD outCurD outCntD recvScanD inlineSrcCntD
                                                          #&& 0 #<= redCnt
                                                          #&& redCnt #< redTotCnt
                                                          #&& redTotCnt #<= 16_384
                                                          #&& pif
                                                            (actionFamily #== pconstant invalidFamily)
                                                            ( expNextItemHash #== pconstant zeroHash32
                                                                #&& prejectedSuccessorIsExact # preD # claimedSuccD # pconstrOf reasonRedeemerMalformedTag [pI redCnt]
                                                            )
                                                            ( pats [7, 9] (pconstrFields claimedSuccD) $ \case
                                                                [postPhaseD, postWorkRootD] ->
                                                                  pconstrTag postPhaseD #== pconstant phaseScriptSources
                                                                    #&& pasByteStr # postWorkRootD
                                                                      #== phashWorkWitness # pconstant phaseScriptSources # (pasInt # prePcD + 1) # nextWorkWitnessCbor
                                                                _ -> perror
                                                            )
                                                   in pif
                                                        valid
                                                        ( pauxiliaryItemFields auxD $ \curD witD ->
                                                            plet (pserialiseData # curD) $ \curCbor ->
                                                              plet (pserialiseData # witD) $ \witCbor ->
                                                                pcon $
                                                                  PJust $
                                                                    pconstrOf
                                                                      0
                                                                      [ pendingItemHashD
                                                                      , redCntD
                                                                      , redTotCntD
                                                                      , pB (pitemAuxiliaryHashWithCbor curCbor witCbor)
                                                                      , pB (pcanonicalItemActionHashWithCbor # curCbor # witD # witCbor # actionFamily)
                                                                      ]
                                                        )
                                                        (pcon PNothing)
                                                _ -> perror
            _ -> \_ -> perror
    _ -> \_ -> perror

-- | @script_sources_redeemer_normalization_v1.carrier_identity@.
pcarrierIdentity :: Term s PData -> Term s PByteString
pcarrierIdentity baseD =
  pblake2b_256 # (pconstant resolutionIdentityDomain <> (pserialiseData # baseD))

-- | @script_sources_redeemer_normalization_v1.envelope_commitment_v1@.
-- Callers establish carrier 0..1 and action family 0..9 before encoding.
penvelopeCommitmentV1 ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
penvelopeCommitmentV1 depId carrier carId actFam auxH actH curPendH expNextH redCnt redTotCnt bindH travH outH execH setH expNextDataH =
  pblake2b_256
    # ( pconstant (envelopeCommitmentDomain <> "\x91\x01")
          <> pencodeDefiniteBytes depId
          <> (pconsByte # carrier # pencodeDefiniteBytes carId)
          <> (pconsByte # actFam # pencodeDefiniteBytes auxH)
          <> pencodeDefiniteBytes actH
          <> pencodeDefiniteBytes curPendH
          <> pencodeDefiniteBytes expNextH
          <> pserialiseFields [pI redCnt, pI redTotCnt]
          <> pencodeDefiniteBytes bindH
          <> pencodeDefiniteBytes travH
          <> pencodeDefiniteBytes outH
          <> pencodeDefiniteBytes execH
          <> pencodeDefiniteBytes setH
          <> pencodeDefiniteBytes expNextDataH
      )

-- | @script_sources_redeemer_normalization_v1.envelope_state_is_bound_v1@.
penvelopeStateIsBoundV1 :: Term s (PData :--> PByteString :--> PByteString :--> PBool)
penvelopeStateIsBoundV1 = phoistAcyclic $ plam $ \stateD expDepId expBinderHash ->
  pfieldsN 20 (pconstrFields stateD) $ \case
    [ verD
      , domD
      , depIdD
      , carD
      , baseD
      , carIdD
      , expNextDataHD
      , actFamD
      , auxHD
      , actHD
      , curPendHD
      , expNextHD
      , redCntD
      , redTotCntD
      , bindHD
      , travHD
      , outHD
      , execHD
      , setHD
      , envCommD
      ] -> \_ ->
        plet (pasByteStr # depIdD) $ \depId ->
          plet (pasInt # carD) $ \car ->
            plet (pasByteStr # carIdD) $ \carId ->
              plet (pasByteStr # expNextDataHD) $ \expNextDataH ->
                plet (pasInt # actFamD) $ \actFam ->
                  plet (pasByteStr # auxHD) $ \auxH ->
                    plet (pasByteStr # actHD) $ \actH ->
                      plet (pasByteStr # curPendHD) $ \curPendH ->
                        plet (pasByteStr # expNextHD) $ \expNextH ->
                          plet (pasInt # redCntD) $ \redCnt ->
                            plet (pasInt # redTotCntD) $ \redTotCnt ->
                              plet (pasByteStr # bindHD) $ \bindH ->
                                plet (pasByteStr # travHD) $ \travH ->
                                  plet (pasByteStr # outHD) $ \outH ->
                                    plet (pasByteStr # execHD) $ \execH ->
                                      plet (pasByteStr # setHD) $ \setH ->
                                        plet (pasByteStr # envCommD) $ \envComm ->
                                          pasInt # verD #== pconstant version
                                            #&& pasByteStr # domD #== pconstant envelopeDomain
                                            #&& plengthBS # depId #== 32
                                            #&& depId #== expDepId
                                            #&& carId #== pcarrierIdentity baseD
                                            #&& pif
                                              (car #== pconstant scriptSourcesCarrier)
                                              (expNextDataH #== pconstant "")
                                              (car #== pconstant cekContextCarrier #&& plengthBS # expNextDataH #== 32)
                                            #&& pconstant foldMapFamily #<= actFam
                                            #&& actFam #<= pconstant invalidFamily
                                            #&& plengthBS # auxH #== 32
                                            #&& plengthBS # actH #== 32
                                            #&& plengthBS # curPendH #== 32
                                            #&& plengthBS # expNextH #== 32
                                            #&& 0 #<= redCnt
                                            #&& redCnt #< redTotCnt
                                            #&& redTotCnt #<= 16_384
                                            #&& plengthBS # bindH #== 28
                                            #&& bindH #== expBinderHash
                                            #&& plengthBS # travH #== 28
                                            #&& plengthBS # outH #== 28
                                            #&& plengthBS # execH #== 28
                                            #&& plengthBS # setH #== 28
                                            #&& plengthBS # envComm #== 32
                                            #&& envComm
                                              #== penvelopeCommitmentV1 depId car carId actFam auxH actH curPendH expNextH redCnt redTotCnt bindH travH outH execH setH expNextDataH
    _ -> \_ -> perror

-- | @script_sources_redeemer_normalization_v1.base_provenance_identity_v1@.
pbaseProvenanceIdentityV1 :: Term s (PData :--> PByteString)
pbaseProvenanceIdentityV1 = phoistAcyclic $ plam $ \stateD ->
  pats [3, 5, 19] (pconstrFields stateD) $ \case
    [carD, carIdD, envCommD] ->
      pblake2b_256
        # ( pconstant (baseProvenanceIdentityDomain <> "\x83")
              <> (pserialiseData # pcheckedIntD carD)
              <> pencodeDefiniteBytes (pasByteStr # carIdD)
              <> pencodeDefiniteBytes (pasByteStr # envCommD)
          )
    _ -> perror

-- Attestation, settlement & traversal templates -------------------------------

-- | @script_sources_redeemer_normalization_v1.execution_attestation_is_bound_to_envelope_v1@.
pexecutionAttestationIsBoundToEnvelopeV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PBool
pexecutionAttestationIsBoundToEnvelopeV1 stateD envD expDepId expBinderH expTravH expOutH expExecHs obsSetH =
  pfieldsN 17 (pconstrFields stateD) $ \case
    [ sVerD
      , sDomD
      , sDepD
      , sProvD
      , sBindD
      , sTravD
      , sOutD
      , sExecD
      , sSetD
      , sActFamD
      , sActHD
      , sTravActIdD
      , sCurPendD
      , sExpNextD
      , sActNextD
      , sRedCntD
      , sRedTotD
      ] -> \_ ->
        plet (pasInt # sActFamD) $ \actFam ->
          plet (pcaseInt actFam [0, 1, 2, 3, 4, 8, 10, 11, 16, 17 :: Term s PInteger]) $ \firstIdx ->
            plet (pcaseInt actFam [0, 1, 2, 3, 7, 9, 10, 15, 16, 20 :: Term s PInteger]) $ \lastIdx ->
              pats [7, 9, 10, 11, 12, 13, 15, 16, 17, 18] (pconstrFields envD) $ \case
                [eActFamD, eActHD, eCurPendD, eExpNextD, eRedCntD, eRedTotD, eTravD, eOutD, eExecD, eSetD] ->
                  plet (pasByteStr # sDepD) $ \sDep ->
                    plet (pasByteStr # sProvD) $ \sProv ->
                      plet (pasByteStr # sBindD) $ \sBind ->
                        plet (pasByteStr # sTravD) $ \sTrav ->
                          plet (pasByteStr # sOutD) $ \sOut ->
                            plet (pasByteStr # sExecD) $ \sExec ->
                              plet (pasByteStr # sSetD) $ \sSet ->
                                plet (pasByteStr # sActHD) $ \sActH ->
                                  plet (pasByteStr # sCurPendD) $ \sCurPend ->
                                    plet (pasByteStr # sExpNextD) $ \sExpNext ->
                                      plet (pasByteStr # sActNextD) $ \sActNext ->
                                        pasInt # sVerD #== pconstant version
                                          #&& pasByteStr # sDomD #== pconstant executionAttestedDomain
                                          #&& sDep #== expDepId
                                          #&& penvelopeStateIsBoundV1 # envD # expDepId # expBinderH
                                          #&& sProv #== pbaseProvenanceIdentityV1 # envD
                                          #&& sBind #== expBinderH
                                          #&& sTrav #== expTravH
                                          #&& pasByteStr # eTravD #== expTravH
                                          #&& sOut #== expOutH
                                          #&& pasByteStr # eOutD #== expOutH
                                          #&& sExec #== pasByteStr # eExecD
                                          #&& plistSliceHas firstIdx lastIdx sExec expExecHs
                                          #&& sSet #== obsSetH
                                          #&& pasByteStr # eSetD #== obsSetH
                                          #&& actFam #== pasInt # eActFamD
                                          #&& sActH #== pasByteStr # eActHD
                                          #&& plengthBS # (pasByteStr # sTravActIdD) #== 32
                                          #&& sCurPend #== pasByteStr # eCurPendD
                                          #&& sExpNext #== pasByteStr # eExpNextD
                                          #&& sActNext #== sExpNext
                                          #&& pasInt # sRedCntD #== pasInt # eRedCntD
                                          #&& pasInt # sRedTotD #== pasInt # eRedTotD
                _ -> perror
    _ -> \_ -> perror

type SettlementCheck s =
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PBool
-- | @script_sources_redeemer_normalization_v1.execution_attestation_settlement_is_exact_v1@.
pexecutionAttestationSettlementIsExactV1 :: SettlementCheck s
pexecutionAttestationSettlementIsExactV1 = pcheckSettlement True

-- | S5: the attestation binds the supplied envelope to the prepared base
-- via its provenance and carrier identity. Keep both bindings at settlement.
pexecutionAttestationSettlementIsExactV1Fast :: SettlementCheck s
pexecutionAttestationSettlementIsExactV1Fast = pcheckSettlement False

pcheckSettlement :: Bool -> SettlementCheck s
pcheckSettlement checkBase stateD envD expDepId expBinderH expTravH expOutH expExecHs obsSetH expAwardH obsOutH outStateD =
  let fields = pconstrFields envD
      exact =
        pexecutionAttestationIsBoundToEnvelopeV1 stateD envD expDepId expBinderH expTravH expOutH expExecHs obsSetH
          #&& obsOutH #== expAwardH
          #&& pisWinningResolution outStateD
   in if checkBase
        then pats [3, 4] fields $ \case
          [carD, baseD] ->
            pconstr baseD $ \bTag bFields ->
              pguard (bTag #== 0) $
                pfieldsN 3 bFields $ \case
                  [_, _, _] -> \extra ->
                    pnoMore extra $
                      pasInt # carD #== pconstant scriptSourcesCarrier
                        #&& ppreparedResolutionIsWellFormed # baseD
                        #&& exact
                  _ -> \_ -> perror
          _ -> perror
        else pasInt # pat 3 fields #== pconstant scriptSourcesCarrier #&& exact

-- | @script_sources_redeemer_normalization_v1.execution_attested_state_v1@.
pexecutionAttestedStateV1 :: Term s (PData :--> PByteString :--> PData)
pexecutionAttestedStateV1 = phoistAcyclic $ plam $ \outerNormD actualNextHash ->
  pfieldsN 19 (pconstrFields outerNormD) $ \case
    [ _ver
      , _dom
      , depIdD
      , provIdD
      , bindHD
      , travHD
      , outHD
      , execHD
      , setHD
      , actFamD
      , actHD
      , travActIdD
      , curPendHD
      , expNextHD
      , redCntD
      , redTotD
      , _prefixD
      , _travCtrlD
      , _tmplD
      ] -> \_ ->
        pconstrOf
          0
          [ pconstant (I version)
          , pconstant (B executionAttestedDomain)
          , depIdD
          , provIdD
          , bindHD
          , travHD
          , outHD
          , execHD
          , setHD
          , actFamD
          , actHD
          , travActIdD
          , curPendHD
          , expNextHD
          , pB actualNextHash
          , redCntD
          , redTotD
          ]
    _ -> \_ -> perror

-- | @script_sources_redeemer_normalization_v1.traversal_serialization_template_v1@.
ptraversalSerializationTemplateV1 :: Term s (PData :--> PInteger :--> PData)
ptraversalSerializationTemplateV1 = phoistAcyclic $ plam $ \travD actionFamily ->
  pats [0, 1, 2, 3, 4] (pconstrFields travD) $ \case
    [verD, stageD, srcStartD, srcLenD, offD] ->
      pif
        (actionFamily #== pconstant foldMapFamily)
        ( pconstrOf
            0
            [ pB
                ( pconstant "\x89"
                    <> pserialiseFields [pcheckedIntD verD, pcheckedIntD stageD, pcheckedIntD srcStartD, pcheckedIntD srcLenD, pcheckedIntD offD]
                )
            , pconstant (B "\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80")
            ]
        )
        ( pguard (actionFamily #== pconstant finalizeFrameFamily) $
            pconstrOf
              1
              [ pB (pconstant "\x89" <> (pserialiseData # pcheckedIntD verD))
              , pB
                  ( pserialiseFields [pcheckedIntD srcStartD, pcheckedIntD srcLenD, pcheckedIntD offD]
                  )
              , pconstant (B "\xd8\x7a\x80\xd8\x7a\x80")
              ]
        )
    _ -> perror
