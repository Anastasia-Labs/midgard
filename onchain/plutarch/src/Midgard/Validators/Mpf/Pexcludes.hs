-- | Port of @onchain/aiken/validators/pexcludes.ak@.
module Midgard.Validators.Mpf.Pexcludes (pexcludesExclusion) where

import Midgard.Lib.Data (pat, pcheck, pnonEmpty)
import Midgard.Lib.Mpf (Collapse (Always), plibraryRoot, pnullHash, pwalk, pwithdrawOnly)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude

{- | @pexcludes.exclusion@: the redeemer is the list @[root, key, proof]@ and
the proof shows that @key@ is absent under @root@
(@mpf_proof_v1.does_not_have@). Items after the third are not read.
-}
pexcludesExclusion :: Term s (PData :--> PUnit)
pexcludesExclusion = plam $ \ctx ->
  pwithdrawOnly ctx $ \_ redeemer ->
    pnonEmpty (pasList # redeemer) $ \rootData afterRoot ->
      pnonEmpty afterRoot $ \keyData afterKey ->
        plet (pblake2b_256 # (pasByteStr # keyData)) $ \path ->
          plet (pasByteStr # rootData) $ \root ->
            pcheck $
              pwalk Always path (\_ _ -> pnullHash)
                # pconstant False
                # 0
                # (pasList # pat 0 afterKey)
                #== plibraryRoot root
