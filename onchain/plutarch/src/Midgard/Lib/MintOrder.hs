{- | Port of @onchain/aiken/lib/midgard/mint-order.ak@: canonical ordering and
width predicates for mint-field policies and assets.
-}
module Midgard.Lib.MintOrder (
  policyIdBytes,
  maxAssetNameBytes,
  pmintPolicyIsValid,
  pmintAssetIsValid,
) where

import Midgard.Lib.Data ((#&&), (#/=), (#||))
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @mint_order.policy_id_bytes@: the length of a policy id.
policyIdBytes :: Integer
policyIdBytes = 28

-- | @mint_order.max_asset_name_bytes@: the longest asset name.
maxAssetNameBytes :: Integer
maxAssetNameBytes = 32

{- | @mint_order.mint_policy_is_valid@: a 28-byte policy id strictly after the
previous policy (when not first), with at least one asset.
-}
pmintPolicyIsValid :: Term s (PBool :--> PByteString :--> PByteString :--> PInteger :--> PBool)
pmintPolicyIsValid = phoistAcyclic $ plam $ \first previousPolicy policyId assetCount ->
  plengthBS # policyId #== pconstant policyIdBytes
    #&& 0 #< assetCount
    #&& (first #|| previousPolicy #< policyId)

{- | @mint_order.mint_asset_is_valid@: an asset name of at most 32 bytes
strictly after the previous name (when not first), with a non-zero quantity.
-}
pmintAssetIsValid :: Term s (PBool :--> PByteString :--> PByteString :--> PInteger :--> PBool)
pmintAssetIsValid = phoistAcyclic $ plam $ \first previousAsset assetName quantity ->
  plengthBS # assetName #<= pconstant maxAssetNameBytes
    #&& quantity #/= 0
    #&& (first #|| previousAsset #< assetName)
