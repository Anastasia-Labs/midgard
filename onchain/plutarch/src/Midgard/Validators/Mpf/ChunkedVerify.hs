{- | Port of @onchain/aiken/validators/mpf-chunked-verify.ak@, with
@lib/midgard/fraud-proofs/chunked-inclusion-v1.ak@ and the chunk reading of
@lib/midgard/mpf-chunked-proof-v1.ak@.
-}
module Midgard.Validators.Mpf.ChunkedVerify (mpfChunkedVerify) where

import Midgard.Lib.Context (pindexFrom0, pinlineDatum, txReferenceInputs)
import Midgard.Lib.Data (pat, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pdropList, pguard, pisEmpty, pnoMore, pnonEmpty, (#&&))
import Midgard.Lib.Mpf (Collapse (When), pcombine, plibraryRoot, pnullHash, psuffix, pwalk, pwithdrawOnly)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @mpf_chunked_verify.verify@: the redeemer is @ChunkedProofClaim { mode,
merkle_root, key_bytes, value_hash, ordered_chunk_reference_input_indices }@.
The proof is the steps of the inline datums of the reference inputs at the
given indices, in that order: at most eight chunks of one to sixteen steps.
It shows @key_bytes -> value_hash@ under @merkle_root@ (mode 0), or that
@key_bytes@ is absent (mode 1).

The chunks are walked in place, each from the cursor the one before it
reached, instead of being joined into one list first.

A chunk's datum is read by position: its first field is the list of steps.
The Aiken build also requires the datum to serialise to at most 2,304 bytes
(@chunk_datum_is_well_formed@). That holds for every datum of the declared
shape whose steps the walk accepts: sixteen steps of at most 140 bytes each
(a skip below 64, 128 bytes of neighbours, a prefix under 63 bytes, 32-byte
keys, values and roots) and six bytes of framing are 2,246. So the bound can
only refuse a datum that carries something the walk never reads, and it is
not computed here.
-}
mpfChunkedVerify :: Term s (PData :--> PUnit)
mpfChunkedVerify = plam $ \ctx ->
  pwithdrawOnly ctx $ \txFields redeemer ->
    pnonEmpty (pconstrFields redeemer) $ \modeData afterMode ->
      pnonEmpty afterMode $ \rootData afterRoot ->
        pnonEmpty afterRoot $ \keyData afterKey ->
          pnonEmpty afterKey $ \valueHashData afterValueHash ->
            plet (pasList # pat 0 afterValueHash) $ \indices ->
              plet (pasList # pat txReferenceInputs txFields) $ \referenceInputs ->
                plet (pblake2b_256 # (pasByteStr # keyData)) $ \path ->
                  plet (pasByteStr # rootData) $ \root ->
                    plet (pconstr modeData $ \tag _ -> pcaseInt tag [pconstant False, pconstant True]) $ \absent ->
                      let
                        -- Membership ends in the key's own leaf.
                        leaf odd q =
                          plet (pasByteStr # valueHashData) $ \valueHash ->
                            pguard (plengthBS # valueHash #== 32) $
                              pcombine (psuffix path odd q) valueHash
                        chunks = pfix $ \self -> plam $ \remaining odd q ->
                          pcaseList remaining (pif absent pnullHash (leaf odd q)) $ \index later ->
                            plet (psteps (pindexFrom0 (pasInt # index) referenceInputs)) $ \steps ->
                              -- One to sixteen steps.
                              pcaseList steps perror $ \_ _ ->
                                pnoMore (pdropList # 16 # steps) $
                                  plet (absent #&& pisEmpty later) $ \lastOfAbsence ->
                                    pwalk (When lastOfAbsence) path (\odd' q' -> self # later # odd' # q')
                                      # odd
                                      # q
                                      # steps
                       in
                        -- At most eight chunks.
                        pguard (pisEmpty (pdropList # 8 # indices)) $
                          pcheck $
                            chunks # indices # pconstant False # 0 #== pif absent (plibraryRoot root) root

-- | The proof steps of a chunk: the first field of an input's inline datum.
psteps :: Term s PData -> Term s (PBuiltinList PData)
psteps input =
  pasList # pat 0 (pconstrFields (pinlineDatum (pat 2 (pconstrFields (pat 1 (pconstrFields input))))))
