{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Shared paged native-script evaluator over @ChunkProofV1@ windows
("Midgard.Lib.Cbor.BoundedItem") and @NativeScriptFrameV1@ hash-chained stacks
("Midgard.Lib.NativeScript.Scan").

Used by @fraud_proofs/execution_native_script_invalid/evaluate.main@
("Midgard.FaultProof.ExecutionNativeScriptInvalid") and
@fraud_proofs/native_script_invalid/step_05.main@
("Midgard.FaultProof.NativeScriptInvalid"). Parameterized at the Haskell level
over the caller's signer-frontier predicate so each family keeps its own signer
leaf hashing without extra UPLC closures or hoists.
-}
module Midgard.FaultProof.NativeScriptEval (
  -- * Evaluation stack & walk results
  PFrameStack (..),
  PWalkOut (..),
  PStart (..),

  -- * Shared helpers
  pfoldrFramesV1,
  pconcatChunksV1,
  pdecodePending,
  pencodePending,

  -- * Paged evaluator
  prunNativeScriptEval,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.Lib.Cbor.BoundedItem (chunkBytes, pverifyChunk)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pguard,
  pnonEmpty,
  (#&&),
  (#/=),
 )
import Midgard.Lib.NativeScript.Scan (
  PNativeFrameResultV1 (..),
  PNativeScriptFrameV1 (..),
  PNativeScriptTokenV1 (..),
  PVersionedScriptHeaderV1 (..),
  afterNode,
  beforeNode,
  papplyChildUnchecked,
  pemptyContainerResultV1,
  pframeForTokenV1,
  pframeFromData,
  phashFrameUnchecked,
  phashFrameV1,
  ptokenAtV1,
  pversionedScriptHeaderV1,
  signatureNode,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Types -----------------------------------------------------------------------

data PFrameStack (s :: S)
  = PFrameNil
  | PFrameCons (Term s PNativeScriptFrameV1) (Term s PFrameStack)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PFrameStack instance PlutusType PFrameStack

data PWalkOut (s :: S)
  = PWalkOut
      (Term s PInteger) -- cursor
      (Term s PInteger) -- pending: -1 = None, 0 = Some False, 1 = Some True
      (Term s PFrameStack) -- local
      (Term s PInteger) -- local_depth
      (Term s PByteString) -- root
      (Term s PInteger) -- depth
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PWalkOut instance PlutusType PWalkOut

data PStart (s :: S)
  = PStart
      (Term s PInteger) -- base
      (Term s PByteString) -- window
      (Term s PInteger) -- startedTotLen
      (Term s PInteger) -- startedCur
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PStart instance PlutusType PStart

-- Shared helpers --------------------------------------------------------------

-- | @evaluate.list_foldr_frames_v1@: re-links open local frames onto @root@.
-- Every local frame is guaranteed well-formed by 'pframeForTokenV1' /
-- 'papplyChildUnchecked', and @root@ has length 0 or 32.
pfoldrFramesV1 :: Term s (PFrameStack :--> PByteString :--> PByteString)
pfoldrFramesV1 = phoistAcyclic $ pfix $ \self -> plam $ \fs root ->
  pmatch fs $ \case
    PFrameNil -> root
    PFrameCons fr rest ->
      pmatch fr $ \(PNativeScriptFrameV1 _ kind cc rem' vc req) ->
        phashFrameUnchecked # pcon (PNativeScriptFrameV1 (self # rest # root) kind cc rem' vc req)

-- | @evaluate.concat_chunks_v1@: authenticates consecutive chunks against @commitment@.
pconcatChunksV1 :: Term s (PByteString :--> PInteger :--> PByteString :--> PBuiltinList PData :--> PByteString)
pconcatChunksV1 = phoistAcyclic $ pfix $ \self -> plam $ \comm expIdx acc chunks ->
  pcaseList chunks acc $ \proofD rest ->
    pats [4, 5] (pconstrFields proofD) $ \case
      [idxD, chunkD] ->
        pguard (pasInt # idxD #== expIdx #&& pverifyChunk # comm # proofD) $
          self # comm # (expIdx + 1) # (acc <> (pasByteStr # chunkD)) # rest
      _ -> perror

pdecodePending :: Term s PData -> Term s PInteger
pdecodePending optD =
  pconstr optD $ \tag fs ->
    pcaseInt
      tag
      [ pif (pfromBoolData # pat 0 fs) 1 0
      , -1
      ]

pencodePending :: Term s PInteger -> Term s PData
pencodePending p =
  pif (p #< 0) (pconstant (Constr 1 [])) (pconstrOf 0 [pboolData (p #== 1)])

-- Paged evaluator -------------------------------------------------------------

{- | Run up to @budget@ evaluation steps of a native script committed under
@itemCommD@ via @ChunkProofV1@ windows and @NativeScriptFrameV1@ hash chains.

@withSigner@ binds any caller-specific signer frontier state after window
opening and passes the @(queryData -> keyHash -> PBool)@ predicate to the loop.
Keeping both @withSigner@ and @k@ at the Haskell level preserves exact UPLC
inlining with zero extra closures or hoists.
-}
prunNativeScriptEval ::
  -- | Bind signer-frontier state and supply @(queryData -> keyHash -> PBool)@.
  (((Term s PData -> Term s PByteString -> Term s PBool) -> Term s r) -> Term s r) ->
  -- | Committed @BoundedItem@ commitment (@Data@ bytes).
  Term s PData ->
  -- | Validity interval bounds (@vStartD@, @vEndD@).
  Term s PData ->
  Term s PData ->
  -- | Carried cursor state (@totLenD@, @curD@, @stRootD@, @stDepthD@, @pendD@).
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  -- | Redeemer step inputs (@chunksD@, @framesD@, @signersD@, @budget@).
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  -- | Continuation receiving @(startedTotLen, walkOut)@.
  (Term s PInteger -> Term s PWalkOut -> Term s r) ->
  Term s r
prunNativeScriptEval withSigner itemCommD vStartD vEndD totLenD curD stRootD stDepthD pendD chunksD framesD signersD budget k =
  plet (pasByteStr # itemCommD) $ \itemComm ->
    plet (pasList # chunksD) $ \chunks ->
      plet (pasInt # curD) $ \initCur ->
        pmatch
          ( pcaseList
              chunks
              ( pguard (initCur #/= 0) $
                  pcon (PStart 0 (pconstant "") (pasInt # totLenD) initCur)
              )
              $ \firstD restChunks ->
                pats [3, 4, 5] (pconstrFields firstD) $ \case
                  [firstTotD, firstIdxD, firstChunkD] ->
                    plet (pasInt # firstIdxD) $ \firstIdx ->
                      pguard (pverifyChunk # itemComm # firstD) $
                        plet (pconcatChunksV1 # itemComm # (firstIdx + 1) # (pasByteStr # firstChunkD) # restChunks) $ \window ->
                          pif
                            (initCur #== 0)
                            ( pguard (firstIdx #== 0) $
                                plet (pasInt # firstTotD) $ \totLen ->
                                  pmatch (pversionedScriptHeaderV1 # window # totLen) $ \case
                                    PNothing -> perror
                                    PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 langTag payOff _) ->
                                      pguard (langTag #== 0) $
                                        pcon (PStart 0 window totLen payOff)
                            )
                            (pcon (PStart (firstIdx * pconstant chunkBytes) window (pasInt # totLenD) initCur))
                  _ -> perror
          )
          $ \(PStart base window startedTotLen startedCur) ->
            withSigner $ \signerHolds ->
              plet (pasInt # vStartD) $ \vStart ->
                plet (pasInt # vEndD) $ \vEnd ->
                  let walk = pfix $ \self -> plam $ \cur pend local lDepth root depth frames queries remB ->
                        pif
                          (remB #== 0)
                          (pcon (PWalkOut cur pend local lDepth root depth))
                          ( pif
                              (0 #<= pend)
                              ( pif
                                  (lDepth #== 0 #&& depth #== 0)
                                  (pcon (PWalkOut cur pend local lDepth root depth))
                                  ( pmatch local $ \case
                                      PFrameCons fr restLocal ->
                                        pmatch (papplyChildUnchecked # fr # (pend #== 1)) $ \case
                                          PNativeFramePending fr' ->
                                            self # cur # (-1 :: Term _ PInteger) # pcon (PFrameCons fr' restLocal) # lDepth # root # depth # frames # queries # (remB - 1)
                                          PNativeFrameComplete _ pValid ->
                                            self # cur # pif pValid (1 :: Term _ PInteger) 0 # restLocal # (lDepth - 1) # root # depth # frames # queries # (remB - 1)
                                      PFrameNil ->
                                        pnonEmpty frames $ \frD restFr ->
                                          plet (pframeFromData frD) $ \fr ->
                                            pguard (phashFrameV1 # fr #== root) $
                                              pmatch fr $ \(PNativeScriptFrameV1 frTail _ _ _ _ _) ->
                                                pmatch (papplyChildUnchecked # fr # (pend #== 1)) $ \case
                                                  PNativeFramePending fr' ->
                                                    self # cur # (-1 :: Term _ PInteger) # pcon (PFrameCons fr' (pcon PFrameNil)) # (1 :: Term _ PInteger) # frTail # (depth - 1) # restFr # queries # (remB - 1)
                                                  PNativeFrameComplete _ pValid ->
                                                    self # cur # pif pValid (1 :: Term _ PInteger) 0 # pcon PFrameNil # (0 :: Term _ PInteger) # frTail # (depth - 1) # restFr # queries # (remB - 1)
                                  )
                              )
                              ( pmatch (ptokenAtV1 # window # (cur - base) # cur) $ \case
                                  PNothing -> perror
                                  PJust tok -> pmatch tok $ \(PNativeScriptTokenV1 kind nextOff _ _ keyHash slot) ->
                                    pif
                                      (kind #== pconstant signatureNode)
                                      ( pnonEmpty queries $ \qD restQ ->
                                          let holds = signerHolds qD keyHash
                                           in self # nextOff # pif holds (1 :: Term _ PInteger) 0 # local # lDepth # root # depth # frames # restQ # (remB - 1)
                                      )
                                      ( pif
                                          (kind #== pconstant afterNode)
                                          ( let holds = 0 #<= vStart #&& slot #<= vStart
                                             in self # nextOff # pif holds (1 :: Term _ PInteger) 0 # local # lDepth # root # depth # frames # queries # (remB - 1)
                                          )
                                          ( pif
                                              (kind #== pconstant beforeNode)
                                              ( let holds = 0 #<= vEnd #&& vEnd #<= slot
                                                 in self # nextOff # pif holds (1 :: Term _ PInteger) 0 # local # lDepth # root # depth # frames # queries # (remB - 1)
                                              )
                                              ( pmatch (pemptyContainerResultV1 # tok) $ \case
                                                  PJust res ->
                                                    self # nextOff # pif res (1 :: Term _ PInteger) 0 # local # lDepth # root # depth # frames # queries # (remB - 1)
                                                  PNothing ->
                                                    pmatch (pframeForTokenV1 # tok # pconstant "") $ \case
                                                      PNothing -> perror
                                                      PJust fr ->
                                                        self # nextOff # (-1 :: Term _ PInteger) # pcon (PFrameCons fr local) # (lDepth + 1) # root # depth # frames # queries # (remB - 1)
                                              )
                                          )
                                      )
                              )
                          )
                   in k
                        startedTotLen
                        ( walk
                            # startedCur
                            # pdecodePending pendD
                            # pcon PFrameNil
                            # (0 :: Term _ PInteger)
                            # (pasByteStr # stRootD)
                            # (pasInt # stDepthD)
                            # (pasList # framesD)
                            # (pasList # signersD)
                            # budget
                        )
