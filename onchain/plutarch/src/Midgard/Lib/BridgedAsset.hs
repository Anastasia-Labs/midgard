{- | The policy ids of L1 native assets bridged onto L2, of
@onchain/aiken/lib/midgard/bridged-asset-v1.ak@ (@midgard/bridged_asset_v1@).

A list of policies is the entries of a @Data@ map from a policy id to that
policy's tokens, which are carried as they are.
-}
module Midgard.Lib.BridgedAsset (
  bridgedL1PolicyDomainV1,
  pbridgedL2PolicyId,
  psortUniquePolicies,
  pprojectL1NonAdaPolicies,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pcaseList, pconsPair, pguard, pguardNot, pnilPairs, pnonEmpty, punpair)
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Builtin.Crypto (pblake2b_224)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

type Entries = PBuiltinList (PBuiltinPair PData PData)

-- | @bridged_l1_policy_domain_v1@: @0xff@, then @MidgardBridgedL1PolicyV1@.
bridgedL1PolicyDomainV1 :: ByteString
bridgedL1PolicyDomainV1 = "\xffMidgardBridgedL1PolicyV1"

-- | @bridged_l2_policy_id@: an L1 policy id that is not 28 bytes fails.
pbridgedL2PolicyId :: Term s (PByteString :--> PByteString)
pbridgedL2PolicyId = phoistAcyclic $ plam $ \l1PolicyId ->
  pguard (plengthBS # l1PolicyId #== 28) (pblake2b_224 # (pconstant bridgedL1PolicyDomainV1 <> l1PolicyId))

key :: Term s (PBuiltinPair PData PData) -> Term s PByteString
key entry = punpair entry (\k _ -> pasByteStr # k)

-- | @merge_unique_policies@: two ascending runs as one; a key in both fails.
pmerge :: Term s (Entries :--> Entries :--> Entries)
pmerge = phoistAcyclic $ pfix $ \self -> plam $ \left right ->
  pcaseList left right $ \l ls ->
    pcaseList right left $ \r rs ->
      plet (key l) $ \lk ->
        plet (key r) $ \rk ->
          pif
            (lk #< rk)
            (pconsPair # l # (self # ls # right))
            (pguardNot (lk #== rk) (pconsPair # r # (self # left # rs)))

-- | The first @n@ entries, one or more, sorted, and the entries after them.
psortRun :: Term s (PInteger :--> Entries :--> PPair Entries Entries)
psortRun = phoistAcyclic $ pfix $ \self -> plam $ \n entries ->
  pif
    (n #== 1)
    (pnonEmpty entries $ \entry rest -> pcon (PPair (pconsPair # entry # pnilPairs) rest))
    ( plet (pdiv # n # 2) $ \half ->
        pmatch (self # half # entries) $ \(PPair left afterLeft) ->
          pmatch (self # (n - half) # afterLeft) $ \(PPair right rest) ->
            pcon (PPair (pmerge # left # right) rest)
    )

{- | @sort_unique_policies@: the entries in strictly ascending key order; two
entries under one key fail. Aiken merges bottom up from pairs and this halves
from the top: both give the one ascending order of distinct keys, and both
compare any two equal keys, in the merge that first brings their runs together.
-}
psortUniquePolicies :: Term s (Entries :--> Entries)
psortUniquePolicies = phoistAcyclic $ plam $ \entries ->
  plet (plength # entries) $ \n ->
    pif (n #<= 1) entries (pmatch (psortRun # n # entries) $ \(PPair sorted _) -> sorted)

{- | @project_l1_non_ada_policies@ of the entries of an L1 @Value@: every
policy but Ada under its bridged id, sorted by that id. A policy id that is
neither empty nor 28 bytes fails.
-}
pprojectL1NonAdaPolicies :: Term s (Entries :--> Entries)
pprojectL1NonAdaPolicies = phoistAcyclic $ plam $ \entries -> psortUniquePolicies # (pmapNonAda # entries)
  where
    pmapNonAda :: Term s (Entries :--> Entries)
    pmapNonAda = pfix $ \self -> plam $ \entries ->
      pcaseList entries pnilPairs $ \entry rest ->
        punpair entry $ \policyD tokens ->
          plet (pasByteStr # policyD) $ \policy ->
            pif
              (policy #== pconstant "")
              (self # rest)
              (pconsPair # (punsafeBuiltin PLC.MkPairData # pB (pbridgedL2PolicyId # policy) # tokens) # (self # rest))
