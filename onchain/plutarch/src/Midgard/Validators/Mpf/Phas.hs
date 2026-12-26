-- | Port of @onchain/aiken/validators/phas.ak@.
module Midgard.Validators.Mpf.Phas (phasMembership) where

import Midgard.Lib.Data (pat, pcheck, pnonEmpty)
import Midgard.Lib.Mpf (Collapse (Never), pcombine, psuffix, pwalk, pwithdrawOnly)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude

{- | @phas.membership@: the redeemer is the list @[root, key, value, proof]@
and the proof shows @key -> value@ under @root@. Items after the fourth are
not read.
-}
phasMembership :: Term s (PData :--> PUnit)
phasMembership = plam $ \ctx ->
  pwithdrawOnly ctx $ \_ redeemer ->
    pnonEmpty (pasList # redeemer) $ \rootData afterRoot ->
      pnonEmpty afterRoot $ \keyData afterKey ->
        pnonEmpty afterKey $ \valueData afterValue ->
          plet (pblake2b_256 # (pasByteStr # keyData)) $ \path ->
            pcheck $
              pwalk
                Never
                path
                (\odd q -> pcombine (psuffix path odd q) (pblake2b_256 # (pasByteStr # valueData)))
                # pconstant False
                # 0
                # (pasList # pat 0 afterValue)
                #== pasByteStr
                # rootData
