{- | Port of @onchain/aiken/lib/midgard/mpf-chunked-proof-v1.ak@
(@midgard/mpf_chunked_proof_v1@): protocol bounds, header commitment binding,
challenge/chunk/index invariants, referenced chunk decoding and step
concatenation, terminal verification, and in-place published-chunk proof
verification.

Agreement holds on values of the Aiken types. On ill-typed @Data@ outside those
types, functions read the fields they use by position (while @pchunkDatumAt@
and @pverifyPublishedProof@ still abort on non-@ProofChunkDatum@ foreign inline
datums, matching Aiken's @expect chunk: ProofChunkDatum = chunk_data@).
-}
module Midgard.Lib.Mpf.Chunked (
  -- * Protocol bounds
  digestByteCount,
  headerHashByteCount,
  maximumChunkProofStepCount,
  maximumChunkDatumByteCount,
  maximumChunkCount,

  -- * Header binding
  pheaderCountedCommitment,
  pheaderCountedCommitmentData,
  pchallengeMatchesHeader,

  -- * Named invariants
  pchallengeDatumIsWellFormed,
  pchunkDatumIsWellFormed,
  pchunkIndicesAreWellFormed,

  -- * Chunk reading & concatenation
  pchunkDatumAt,
  pconcatenatePublishedSteps,

  -- * Verification
  pproofReachesChallengedTerminal,
  pverifyPublishedProof,
) where

import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pdropList,
  pfieldsN,
  pguard,
  pisEmpty,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.Mpf (Collapse (When), pcombine, plibraryRoot, pnullHash, psuffix)
import Midgard.Lib.Mpf.Proof (digestByteCount, pwalkTotal)
import Midgard.Lib.TransitionTrace (pcountedRootIsConsistent, pdomainTag)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Bounds ----------------------------------------------------------------------

headerHashByteCount, maximumChunkProofStepCount, maximumChunkDatumByteCount, maximumChunkCount :: Integer
headerHashByteCount = 28
maximumChunkProofStepCount = 16
maximumChunkDatumByteCount = 2304
maximumChunkCount = 8

-- Header binding --------------------------------------------------------------

{- | @header_counted_commitment(header, domain)@ in CPS.
@HeaderV1@ stores the 7 roots at fields 2..8 in @RootDomain@ order (0..6), and
the 7 counts at fields 9..15 with @total_event_count@ (13, domain 5) before
@transition_step_count@ (14, domain 4).
-}
pheaderCountedCommitment ::
  Term s PData ->
  Term s PData ->
  (Term s PByteString -> Term s PInteger -> Term s r) ->
  Term s r
pheaderCountedCommitment header domain k =
  plet (pdomainTag domain) $ \tag ->
    plet (pcaseInt tag [6, 6, 6, 6, 7, 5, 6]) $ \gap ->
      pnonEmpty (pdropList # (tag + 2) # pconstrFields header) $ \rootD afterRoot ->
        k (pasByteStr # rootD) (pasInt # pat 0 (pdropList # gap # afterRoot))

-- | @header_counted_commitment@ encoded as Aiken's 2-tuple @Data@ (@List [B root, I count]@).
pheaderCountedCommitmentData :: Term s (PData :--> PData :--> PData)
pheaderCountedCommitmentData = phoistAcyclic $ plam $ \header domain ->
  pheaderCountedCommitment header domain $ \root count ->
    plistData
      # ( pconsBuiltin
            # pforgetData (pdata root)
            # (pconsBuiltin # pforgetData (pdata count) # pcon PNil)
        )

-- | @challenge_matches_header(challenge, header, header_hash, domain)@.
pchallengeMatchesHeader :: Term s (PData :--> PData :--> PByteString :--> PData :--> PBool)
pchallengeMatchesHeader = phoistAcyclic $ plam $ \challenge header headerHash domain ->
  pats [1, 2, 5, 6] (pconstrFields challenge) $ \case
    [hdrHashD, chDomainD, expRootD, expCountD] ->
      plet (pdomainTag domain) $ \tag ->
        plet (pcaseInt tag [6, 6, 6, 6, 7, 5, 6]) $ \gap ->
          pnonEmpty (pdropList # (tag + 2) # pconstrFields header) $ \countedRootD afterRoot ->
            pasByteStr # hdrHashD #== headerHash
              #&& pdomainTag chDomainD #== tag
              #&& plet
                (pasInt # pat 0 (pdropList # gap # afterRoot))
                ( \leafCount ->
                    pasInt # expCountD #== leafCount
                      #&& pcountedRootIsConsistent # tag # (pasByteStr # countedRootD) # (pasByteStr # expRootD) # leafCount
                )
    _ -> perror

-- Named invariants ------------------------------------------------------------

-- | @challenge_datum_is_well_formed(challenge)@.
pchallengeDatumIsWellFormed :: Term s (PData :--> PBool)
pchallengeDatumIsWellFormed = phoistAcyclic $ plam $ \challenge ->
  pfieldsN 8 (pconstrFields challenge) $ \fields _ -> case fields of
    [ownerD, hdrHashD, _, keyD, valHashD, expRootD, countD, modeD] ->
      plengthBS # (pasByteStr # ownerD) #== pconstant headerHashByteCount
        #&& plengthBS # (pasByteStr # hdrHashD) #== pconstant headerHashByteCount
        #&& 0 #< plengthBS # (pasByteStr # keyD)
        #&& plengthBS # (pasByteStr # valHashD) #== pconstant digestByteCount
        #&& plengthBS # (pasByteStr # expRootD) #== pconstant digestByteCount
        #&& plet
          (pasInt # countD)
          ( \count ->
              0 #<= count
                #&& pconstr modeD (\tag _ -> pcaseInt tag [0 #< count, pconstant True])
          )
    _ -> perror

-- | Check @1 <= length steps <= 16@.
pstepsCountInBound :: Term s (PBuiltinList PData) -> Term s PBool
pstepsCountInBound steps =
  pcaseList steps (pconstant False) $ \_ _ ->
    pisEmpty (pdropList # pconstant maximumChunkProofStepCount # steps)

-- | @chunk_datum_is_well_formed(chunk)@.
pchunkDatumIsWellFormed :: Term s (PData :--> PBool)
pchunkDatumIsWellFormed = phoistAcyclic $ plam $ \chunk ->
  pstepsCountInBound (pasList # pat 0 (pconstrFields chunk))
    #&& plengthBS # (pserialiseData # chunk) #<= pconstant maximumChunkDatumByteCount

-- | @chunk_indices_are_well_formed(indices)@.
pchunkIndicesAreWellFormed :: Term s (PBuiltinList PData :--> PBool)
pchunkIndicesAreWellFormed = phoistAcyclic $ plam $ \indices ->
  pisEmpty (pdropList # pconstant maximumChunkCount # indices)

-- Chunk reading & concatenation -----------------------------------------------

{- | Extract a @ProofChunkDatum@'s steps from @InlineDatum(chunk_data)@. Aborts
if @chunk_data@ is not @Constr 0 [List _]@, matching Aiken's
@expect chunk: ProofChunkDatum = chunk_data@ on foreign inline datums.
-}
punwrapChunkDatum ::
  Term s PData ->
  (Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
punwrapChunkDatum chunkData k =
  pconstr chunkData $ \tag fs ->
    pguard (tag #== 0) $
      pnonEmpty fs $ \stepsD afterSteps ->
        pguard (pisEmpty afterSteps) $
          k (pasList # stepsD)

-- | @chunk_datum_at(reference_inputs, index)@.
pchunkDatumAt :: Term s (PBuiltinList PData :--> PInteger :--> PMaybe PData)
pchunkDatumAt = phoistAcyclic $ plam $ \refInputs idx ->
  pif
    (0 #<= idx)
    ( pcaseList (pdropList # idx # refInputs) (pcon PNothing) $ \inp _ ->
        pconstr (pat 2 (pconstrFields (pat 1 (pconstrFields inp)))) $ \dTag dFields ->
          pcaseInt
            dTag
            [ pcon PNothing
            , pcon PNothing
            , plet (pat 0 dFields) $ \chunkData ->
                punwrapChunkDatum chunkData $ \steps ->
                  pif
                    (pstepsCountInBound steps #&& plengthBS # (pserialiseData # chunkData) #<= pconstant maximumChunkDatumByteCount)
                    (pcon (PJust chunkData))
                    (pcon PNothing)
            ]
    )
    (pcon PNothing)

pappendList :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList PData)
pappendList = phoistAcyclic $ pfix $ \self -> plam $ \xs ys ->
  pcaseList xs ys $ \h t -> pconsBuiltin # h # (self # t # ys)

pconcatLoop ::
  Term s (PBuiltinList PData :--> PBuiltinList PData :--> PMaybe (PBuiltinList PData))
pconcatLoop = phoistAcyclic $ plam $ \refInputs ->
  pfix $ \self -> plam $ \remIdx ->
    pcaseList remIdx (pcon (PJust (pcon PNil))) $ \idxD rest ->
      pmatch (pchunkDatumAt # refInputs # (pasInt # idxD)) $ \case
        PNothing -> pcon PNothing
        PJust chunkData ->
          pmatch (self # rest) $ \case
            PNothing -> pcon PNothing
            PJust moreSteps ->
              pcon (PJust (pappendList # (pasList # pat 0 (pconstrFields chunkData)) # moreSteps))

-- | @concatenate_published_steps(reference_inputs, indices)@.
pconcatenatePublishedSteps ::
  Term s (PBuiltinList PData :--> PBuiltinList PData :--> PMaybe (PBuiltinList PData))
pconcatenatePublishedSteps = phoistAcyclic $ plam $ \refInputs indices ->
  pcaseList indices (pcon (PJust (pcon PNil))) $ \_ _ ->
    pconcatLoop # refInputs # indices

-- Verification ----------------------------------------------------------------

-- | @proof_reaches_challenged_terminal(challenge, proof)@.
pproofReachesChallengedTerminal :: Term s (PData :--> PBuiltinList PData :--> PBool)
pproofReachesChallengedTerminal = phoistAcyclic $ plam $ \challenge proof ->
  pats [3, 4, 5, 7] (pconstrFields challenge) $ \case
    [keyD, valHashD, expRootD, modeD] ->
      plet (pconstr modeD $ \mTag _ -> pcaseInt mTag [pconstant False, pconstant True]) $ \absent ->
        plet (pasByteStr # expRootD) $ \expRoot ->
          plet (pif absent (plibraryRoot expRoot) expRoot) $ \target ->
            plet (pasByteStr # valHashD) $ \valHash ->
              plengthBS # target #== pconstant digestByteCount
                #&& (absent #|| plengthBS # valHash #== pconstant digestByteCount)
                #&& plet
                  (pblake2b_256 # (pasByteStr # keyD))
                  ( \path ->
                      pwalkChunkTotal
                        # path
                        # absent
                        # plam (\odd q -> pif absent pnullHash (pcombine (psuffix path odd q) valHash))
                        # pconstant False
                        # 0
                        # proof
                        #== target
                  )
    _ -> perror

pwalkChunkTotal ::
  Term s (PByteString :--> PBool :--> (PBool :--> PInteger :--> PByteString) :--> PBool :--> PInteger :--> PBuiltinList PData :--> PByteString)
pwalkChunkTotal = phoistAcyclic $ plam $ \path lastOfAbsence onEnd ->
  pwalkTotal (When lastOfAbsence) path (\odd' q' -> onEnd # odd' # q')

{- | @verify_published_proof(reference_inputs, challenge, redeemer)@.
Walks published chunks in place without concatenating step lists or calling
@serialiseData@ per chunk: every well-formed 16-step chunk whose steps pass the
MPF walk serialises to at most @16 * 140 + 6 = 2,246 <= 2,304@ bytes, and any
step whose oversized fields push the chunk over 2,304 bytes is rejected by the
walk with the same @False@ result.
-}
pverifyPublishedProof :: Term s (PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifyPublishedProof = phoistAcyclic $ plam $ \refInputs challenge redeemer ->
  pfieldsN 8 (pconstrFields challenge) $ \fields _ -> case fields of
    [ownerD, hdrHashD, _, keyD, valHashD, expRootD, countD, modeD] ->
      plet (pasByteStr # keyD) $ \targetKey ->
        plet (pasByteStr # valHashD) $ \valHash ->
          plet (pasByteStr # expRootD) $ \expRoot ->
            plet (pasInt # countD) $ \leafCount ->
              plet (pconstr modeD $ \mTag _ -> pcaseInt mTag [pconstant False, pconstant True]) $ \absent ->
                plet (pasList # pat 0 (pconstrFields redeemer)) $ \indices ->
                  plengthBS # (pasByteStr # ownerD) #== pconstant headerHashByteCount
                    #&& plengthBS # (pasByteStr # hdrHashD) #== pconstant headerHashByteCount
                    #&& 0 #< plengthBS # targetKey
                    #&& plengthBS # valHash #== pconstant digestByteCount
                    #&& plengthBS # expRoot #== pconstant digestByteCount
                    #&& 0 #<= leafCount
                    #&& (absent #|| 0 #< leafCount)
                    #&& pisEmpty (pdropList # pconstant maximumChunkCount # indices)
                    #&& plet
                      (pblake2b_256 # targetKey)
                      ( \path ->
                          let walkChunks = pfix $ \self -> plam $ \remIdx odd q ->
                                pcaseList
                                  remIdx
                                  (pif absent pnullHash (pcombine (psuffix path odd q) valHash))
                                  $ \idxD later ->
                                    plet (pasInt # idxD) $ \idx ->
                                      pif
                                        (0 #<= idx)
                                        ( pcaseList (pdropList # idx # refInputs) mempty $ \inp _ ->
                                            pconstr (pat 2 (pconstrFields (pat 1 (pconstrFields inp)))) $ \dTag dFields ->
                                              pcaseInt
                                                dTag
                                                [ mempty
                                                , mempty
                                                , punwrapChunkDatum (pat 0 dFields) $ \steps ->
                                                    pif
                                                      (pstepsCountInBound steps)
                                                      ( pwalkChunkTotal
                                                          # path
                                                          # (absent #&& pisEmpty later)
                                                          # (self # later)
                                                          # odd
                                                          # q
                                                          # steps
                                                      )
                                                      mempty
                                                ]
                                        )
                                        mempty
                           in walkChunks # indices # pconstant False # 0 #== pif absent (plibraryRoot expRoot) expRoot
                      )
    _ -> perror
