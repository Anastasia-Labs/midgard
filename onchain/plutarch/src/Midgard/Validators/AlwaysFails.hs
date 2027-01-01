{- | Port of @validator spend { else(_) { fail } }@ in
@onchain/aiken/validators/fraud-proof.ak@ and
@onchain/aiken/validators/fraud-proof-catalogue.ak@: one script under both
titles, which fails for every purpose.
-}
module Midgard.Validators.AlwaysFails (alwaysFails) where

import Plutarch.Prelude

{- | The script is @error@ itself: applied to the script context it fails
before reading anything, whatever the purpose.
-}
alwaysFails :: Term s (PData :--> PUnit)
alwaysFails = perror
