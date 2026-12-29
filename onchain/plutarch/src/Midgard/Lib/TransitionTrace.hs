{- | Port of @onchain/aiken/lib/midgard/transition-trace.ak@
(@midgard/transition_trace@): counted Merkle roots, domain tags, consistency
checks, raw and counted membership openings (@mpf.has@), total canonical
non-membership openings (@mpf_proof_v1.does_not_have@), and indexed/adjacent
transition-trace proofs.

Membership openings in @transition_trace@ go through
@aiken/merkle_patricia_forestry.has@ (after @mpf_from_midgard_root@), while
non-membership openings go through @mpf_proof_v1.does_not_have@ (total:
malformed proofs return @False@ rather than failing the script). Both walks
share the byte-index/parity cursor and sixteen-slot merkle helpers here, while
preserving each function's exact failure-vs-@False@ boundary.
-}
module Midgard.Lib.TransitionTrace (
  -- * Root domains
  withdrawalsRootDomain,
  forcedTransactionsV1RootDomain,
  transactionsV1RootDomain,
  depositsRootDomain,
  transitionTraceRootDomain,
  eventToStepRootDomain,
  peventCount,
  psum4,
  pdomainTag,

  -- * Counted roots
  pcommitCountedRoot,
  pcommitCountedRootOf,
  pcommitCountedRootHash,
  pcommitCountedRootHashOf,
  pcountedRootIsConsistent,
  pcountedRootIsConsistentOf,
  pverifyRootCountProof,
  pverifyRootCountProofOf,

  -- * Membership and non-membership
  pmpfHas,
  pdoesNotHave,
  pverifyRootMembershipRaw,
  pverifyRootMembershipWithBytes,
  pverifyRootMembershipWithBytesOf,
  pverifyRootNonMembershipWithKeyBytes,
  pverifyRootNonMembershipWithKeyBytesOf,

  -- * Transition trace proofs
  pverifyIndexedTraceProof,
  pverifyAdjacentTraceProof,
) where

import Midgard.FaultProof.Common (transitionStepSchemaVersionV1)
import Midgard.FaultProof.NativeTx (pcountedRoot, transactionsV1RootDomain)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pconsByte, pconstr, pconstrFields, pfieldsN, pguard, pinvert, pisEmpty, pnonEmpty, (#&&), (#/=))
import Midgard.Lib.Mpf (
  emptyMerkleTreeRoot,
  pcombine,
  plibraryRoot,
  pmerkle16,
  pnibbleAt,
  pnibbles,
  pnullHash,
  psparse16,
  psuffix,
  psuffixEven,
  psuffixOdd,
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusTx.Builtins qualified as Builtins

-- Root domains ----------------------------------------------------------------

withdrawalsRootDomain, forcedTransactionsV1RootDomain, depositsRootDomain :: Integer
transitionTraceRootDomain, eventToStepRootDomain :: Integer
withdrawalsRootDomain = 0
forcedTransactionsV1RootDomain = 1
depositsRootDomain = 3
transitionTraceRootDomain = 4
eventToStepRootDomain = 5

-- | Every source event contributes one transition and one event-to-step entry.
peventCount :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PInteger
peventCount wd fc l2 dep = pasInt # wd + pasInt # fc + pasInt # l2 + pasInt # dep

-- | Hoisted sum of the four consecutive source-count fields starting at header index 8.
psum4 :: Term s (PBuiltinList PData :--> PInteger)
psum4 = phoistAcyclic $ plam $ \xs ->
  pfieldsN 4 xs $ \case
    [wd, fc, l2, dep] -> \_ -> peventCount wd fc l2 dep
    _ -> const perror

-- | The constructor index (0..5) of a @RootDomain@ encoded as @Data@.
pdomainTag :: Term s PData -> Term s PInteger
pdomainTag d = pconstr d (\tag _ -> tag)

pemptyMerkleTreeRoot :: Term s PByteString
pemptyMerkleTreeRoot = phoistAcyclic $ pconstant emptyMerkleTreeRoot

-- Counted roots ---------------------------------------------------------------

{- | Non-empty hash branch of @commit_counted_root(domain, phas_root, count)@:
@blake2b_256("MidgardRootCountV1" ++ serialise(domain) ++ phas_root ++ serialise(count))@.
For @domain@ in 0..5, @serialise(Constr domain [])@ is the 3 bytes
@d8 (0x79 + domain) 80@. Uses @serialiseData (iData count)@ directly, which
handles all integers (including negative and bignums) in fewer CEK steps and
far less memory than branching CBOR head assembly.
-}
pcommitCountedRootHash :: Term s (PInteger :--> PByteString :--> PInteger :--> PByteString)
pcommitCountedRootHash = phoistAcyclic $ plam $ \domain phasRoot count ->
  pblake2b_256
    # ( pconstant "MidgardRootCountV1\xd8"
          <> (pconsByte # (domain + 0x79) # pconstant "\x80")
          <> phasRoot
          <> (pserialiseData # pforgetData (pdata count))
      )

-- | @commit_counted_root@ for a runtime @RootDomain@ tag (0..5).
pcommitCountedRoot :: Term s (PInteger :--> PByteString :--> PInteger :--> PByteString)
pcommitCountedRoot = phoistAcyclic $ plam $ \domain phasRoot count ->
  pif
    (count #== 0 #&& phasRoot #== pemptyMerkleTreeRoot)
    pemptyMerkleTreeRoot
    ( pblake2b_256
        # ( pconstant "MidgardRootCountV1\xd8"
              <> (pconsByte # (domain + 0x79) # pconstant "\x80")
              <> phasRoot
              <> (pserialiseData # pforgetData (pdata count))
          )
    )

-- | @commit_counted_root@ for a compile-time @RootDomain@ tag (0..5).
pcommitCountedRootOf :: Integer -> Term s (PByteString :--> PInteger :--> PByteString)
pcommitCountedRootOf = pcountedRoot

-- | Non-empty hash branch of @commit_counted_root@ for a compile-time domain.
pcommitCountedRootHashOf :: Integer -> Term s (PByteString :--> PInteger :--> PByteString)
pcommitCountedRootHashOf domain = phoistAcyclic $ plam $ \phasRoot count ->
  pblake2b_256 # (pconstant prefix <> phasRoot <> (pserialiseData # pforgetData (pdata count)))
  where
    prefix = "MidgardRootCountV1" <> Builtins.fromBuiltin (Builtins.serialiseData (Builtins.mkConstr domain []))

{- | @counted_root_is_consistent(domain, root, phas_root, count)@ for a runtime
@RootDomain@ tag (0..5).
-}
pcountedRootIsConsistent :: Term s (PInteger :--> PByteString :--> PByteString :--> PInteger :--> PBool)
pcountedRootIsConsistent = phoistAcyclic $ plam $ \domain root phasRoot count ->
  pif
    (count #== 0)
    (phasRoot #== pemptyMerkleTreeRoot #&& root #== pemptyMerkleTreeRoot)
    ( 0 #< count
        #&& pinvert (phasRoot #== pemptyMerkleTreeRoot)
        #&& pinvert (root #== pemptyMerkleTreeRoot)
        #&& root #== pcommitCountedRootHash # domain # phasRoot # count
    )

-- | @counted_root_is_consistent@ for a compile-time @RootDomain@ tag (0..5).
pcountedRootIsConsistentOf :: Integer -> Term s (PByteString :--> PByteString :--> PInteger :--> PBool)
pcountedRootIsConsistentOf domain = phoistAcyclic $ plam $ \root phasRoot count ->
  pif
    (count #== 0)
    (phasRoot #== pemptyMerkleTreeRoot #&& root #== pemptyMerkleTreeRoot)
    ( 0 #< count
        #&& pinvert (phasRoot #== pemptyMerkleTreeRoot)
        #&& pinvert (root #== pemptyMerkleTreeRoot)
        #&& root #== pcommitCountedRootHashOf domain # phasRoot # count
    )

-- | @verify_root_count_proof@ for a runtime @RootDomain@ tag (0..5).
pverifyRootCountProof :: Term s (PData :--> PInteger :--> PByteString :--> PInteger :--> PBool)
pverifyRootCountProof = phoistAcyclic $ plam $ \proof expectedDomain expectedRoot expectedCount ->
  pats [0, 1, 2, 3] (pconstrFields proof) $ \case
    [domainData, rootData, phasRootData, countData] ->
      pdomainTag domainData #== expectedDomain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& pcountedRootIsConsistent # expectedDomain # expectedRoot # (pasByteStr # phasRootData) # expectedCount
    _ -> perror

-- | @verify_root_count_proof@ for a compile-time @RootDomain@ tag (0..5).
pverifyRootCountProofOf :: Integer -> Term s (PData :--> PByteString :--> PInteger :--> PBool)
pverifyRootCountProofOf domain = phoistAcyclic $ plam $ \proof expectedRoot expectedCount ->
  pats [0, 1, 2, 3] (pconstrFields proof) $ \case
    [domainData, rootData, phasRootData, countData] ->
      pdomainTag domainData #== pconstant domain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& pcountedRootIsConsistentOf domain # expectedRoot # (pasByteStr # phasRootData) # expectedCount
    _ -> perror

preplicateByte :: Term s PInteger -> Term s PInteger -> Term s PByteString
preplicateByte count byte = punsafeBuiltin PLC.ReplicateByte # count # byte

-- Membership (mpf.has) --------------------------------------------------------

{- | @aiken/merkle_patricia_forestry.has(from_root(root), key, value, proof)@
against a 32-byte library root (@pnullHash@ for an empty trie). Matches
@mpf.has@: fails on equal fork/leaf nibbles or out-of-range path/key indexing;
does not fail on unvalidated @neighbors@ lengths, @prefix@ bytes or negative
skips that stay in range.
-}
pmpfHas :: Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pmpfHas = phoistAcyclic $ plam $ \targetRoot keyBytes valueBytes proof ->
  plet (pblake2b_256 # keyBytes) $ \path ->
    plet (pblake2b_256 # valueBytes) $ \valHash ->
      (pwalkIncluding # path # valHash # pconstant False # 0 # proof) #== targetRoot

pwalkIncluding :: Term s (PByteString :--> PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> PByteString)
pwalkIncluding = phoistAcyclic $ pfix $ \self -> plam $ \path valHash odd q steps ->
  pcaseList steps (pcombine (psuffix path odd q) valHash) $ \step rest ->
    pconstr step $ \tag fields ->
      pnonEmpty fields $ \skipData afterSkip ->
        plet (pasInt # skipData) $ \skip ->
          let stepAt = plam $ \prefix bodd bq ->
                plet (pif bodd (self # path # valHash # pconstant False # (bq + 1) # rest) (self # path # valHash # pconstant True # bq # rest)) $ \below ->
                  plet (pnibbleAt path bodd bq) $ \nibble ->
                    pcaseInt
                      tag
                      [ plet (pasByteStr # pat 0 afterSkip) $ \neighbors ->
                          pcombine prefix $
                            pmerkle16
                              # nibble
                              # below
                              # (psliceBS # 0 # 32 # neighbors)
                              # (psliceBS # 32 # 32 # neighbors)
                              # (psliceBS # 64 # 32 # neighbors)
                              # (psliceBS # 96 # 32 # neighbors)
                      , pnonEmpty (pconstrFields (pat 0 afterSkip)) $ \nibbleData afterNibble ->
                          pnonEmpty afterNibble $ \prefixData afterPrefix ->
                            plet (pasInt # nibbleData) $ \otherNibble ->
                              pif
                                (0 #<= otherNibble #&& otherNibble #< 16)
                                ( pcombine prefix $
                                    psparse16
                                      # nibble
                                      # below
                                      # otherNibble
                                      # pcombine (pasByteStr # prefixData) (pasByteStr # pat 0 afterPrefix)
                                )
                                mempty
                      , pnonEmpty afterSkip $ \keyData afterKey ->
                          plet (pasByteStr # keyData) $ \key ->
                            pcombine prefix $
                              psparse16
                                # nibble
                                # below
                                # pnibbleAt key bodd bq
                                # pcombine (pif bodd (psuffixEven key (bq + 1)) (psuffixOdd key bq)) (pasByteStr # pat 0 afterKey)
                      ]
           in pif
                (skip #== 0)
                (stepAt # mempty # odd # q)
                ( plet (pif odd (q + q + 1) (q + q) + skip) $ \cursor ->
                    stepAt
                      # pif (0 #< skip) (pnibbles # path # odd # q # skip) mempty
                      # (pmod # cursor # 2 #== 1)
                      # (pdiv # cursor # 2)
                )

-- Total canonical non-membership (mpf_proof_v1.does_not_have) -----------------

{- | @mpf_proof_v1.does_not_have(root, key_bytes, proof)@: total, fail-closed
canonical non-membership verification with @library_root@ translation of
@empty_merkle_tree_root@. Malformed steps return @False@ instead of failing the
script. Uses empty bytes (@""@) as the internal invalid-proof sentinel after
checking that @target@ is 32 bytes, so @""@ can never match @target@.
-}
pdoesNotHave :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pdoesNotHave = phoistAcyclic $ plam $ \root keyBytes proof ->
  plet (plibraryRoot root) $ \target ->
    plengthBS # target #== 32
      #&& (pwalkExcluding # (pblake2b_256 # keyBytes) # pconstant False # 0 # proof) #== target

pwalkExcluding :: Term s (PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> PByteString)
pwalkExcluding = phoistAcyclic $ pfix $ \self -> plam $ \path odd q steps ->
  pcaseList steps pnullHash $ \step rest ->
    pconstr step $ \tag fields ->
      pnonEmpty fields $ \skipData afterSkip ->
        plet (pasInt # skipData) $ \skip ->
          let stepAt = plam $ \skipped bodd bq ->
                pif
                  (bq #< 32)
                  ( plet (pnibbleAt path bodd bq) $ \nibble ->
                      let belowWith f =
                            plet (pif bodd (self # path # pconstant False # (bq + 1) # rest) (self # path # pconstant True # bq # rest)) $ \below ->
                              pif (below #== mempty) mempty (f below)
                       in pcaseInt
                            tag
                            [ -- Branch { skip, neighbors }
                              plet (pasByteStr # pat 0 afterSkip) $ \neighbors ->
                                pif
                                  (plengthBS # neighbors #== 128)
                                  ( belowWith $ \below ->
                                      pcombine (pforce skipped) $
                                        pmerkle16
                                          # nibble
                                          # below
                                          # (psliceBS # 0 # 32 # neighbors)
                                          # (psliceBS # 32 # 32 # neighbors)
                                          # (psliceBS # 64 # 32 # neighbors)
                                          # (psliceBS # 96 # 32 # neighbors)
                                  )
                                  mempty
                            , -- Fork { skip, neighbor: Neighbor { nibble, prefix, root } }
                              pnonEmpty (pconstrFields (pat 0 afterSkip)) $ \nibbleData afterNibble ->
                                pnonEmpty afterNibble $ \prefixData afterPrefix ->
                                  plet (pasInt # nibbleData) $ \otherNibble ->
                                    plet (pasByteStr # prefixData) $ \otherPrefix ->
                                      plet (pasByteStr # pat 0 afterPrefix) $ \otherRoot ->
                                        plet (plengthBS # otherPrefix) $ \prefixLength ->
                                          pif
                                            ( 0 #<= otherNibble
                                                #&& otherNibble #< 16
                                                #&& otherNibble #/= nibble
                                                #&& plengthBS # otherRoot #== 32
                                                #&& pif
                                                  (prefixLength #== 0)
                                                  (pif bodd (bq #< 31) (pconstant True))
                                                  ( bq + bq + prefixLength #< pif bodd 62 63
                                                      #&& pandBS # ptruncation # otherPrefix # preplicateByte prefixLength 0x0f #== otherPrefix
                                                  )
                                            )
                                            ( pif
                                                (pisEmpty rest)
                                                (pblake2b_256 # (pforce skipped <> (pconsByte # otherNibble # otherPrefix) <> otherRoot))
                                                ( belowWith $ \below ->
                                                    pcombine (pforce skipped) $
                                                      psparse16 # nibble # below # otherNibble # pcombine otherPrefix otherRoot
                                                )
                                            )
                                            mempty
                            , -- Leaf { skip, key, value }
                              pnonEmpty afterSkip $ \keyData afterKey ->
                                plet (pasByteStr # keyData) $ \key ->
                                  plet (pasByteStr # pat 0 afterKey) $ \value ->
                                    pif
                                      (plengthBS # key #== 32 #&& plengthBS # value #== 32)
                                      ( plet (pnibbleAt key bodd bq) $ \otherNibble ->
                                          pif
                                            (otherNibble #/= nibble)
                                            ( pif
                                                (pisEmpty rest)
                                                ( pif
                                                    ( pif (skip #== 0) (pconstant True) $
                                                        plet (pif odd (q + 1) q) $ \from ->
                                                          pif odd (pmod # pbyteAt path q # 16 #== pmod # pbyteAt key q # 16) (pconstant True)
                                                            #&& pif bodd (pquot # pbyteAt path bq # 16 #== pquot # pbyteAt key bq # 16) (pconstant True)
                                                            #&& psliceBS # from # (bq - from) # path #== psliceBS # from # (bq - from) # key
                                                    )
                                                    (pcombine (psuffix key odd q) value)
                                                    mempty
                                                )
                                                ( belowWith $ \below ->
                                                    pcombine (pforce skipped) $
                                                      psparse16
                                                        # nibble
                                                        # below
                                                        # otherNibble
                                                        # pcombine (pif bodd (psuffixEven key (bq + 1)) (psuffixOdd key bq)) value
                                                )
                                            )
                                            mempty
                                      )
                                      mempty
                            ]
                  )
                  mempty
           in pif
                (skip #== 0)
                (stepAt # pdelay mempty # odd # q)
                ( pif
                    (0 #< skip)
                    ( plet (pif odd (q + q + 1) (q + q) + skip) $ \cursor ->
                        stepAt # pdelay (pnibbles # path # odd # q # skip) # (pmod # cursor # 2 #== 1) # (pquot # cursor # 2)
                    )
                    mempty
                )

-- Root membership & non-membership --------------------------------------------

{- | @verify_root_membership_raw(root, count, key_bytes, value_bytes, proof)@.
Short-circuits to @False@ when @count <= 0@; otherwise applies
@mpf_from_midgard_root@ (which fails if a non-empty root is not 32 bytes) and
@mpf.has@.
-}
pverifyRootMembershipRaw :: Term s (PByteString :--> PInteger :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyRootMembershipRaw = phoistAcyclic $ plam $ \root count keyBytes valueBytes proof ->
  0 #< count
    #&& plet
      (pif (root #== pemptyMerkleTreeRoot) pnullHash (pguard (plengthBS # root #== 32) root))
      (\target -> pmpfHas # target # keyBytes # valueBytes # proof)

{- | @verify_root_membership_with_bytes@ for a runtime @RootDomain@ tag (0..5).
@witness@ is @RootMembershipProof { domain, root, phas_root, count, key, value, proof }@.
-}
pverifyRootMembershipWithBytes ::
  Term s (PData :--> PInteger :--> PByteString :--> PInteger :--> PByteString :--> PByteString :--> PBool)
pverifyRootMembershipWithBytes = phoistAcyclic $ plam $ \witness expectedDomain expectedRoot expectedCount keyBytes valueBytes ->
  pats [0, 1, 2, 3, 6] (pconstrFields witness) $ \case
    [domainData, rootData, phasRootData, countData, proofData] ->
      pdomainTag domainData #== expectedDomain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& 0 #< expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pinvert (phasRoot #== pemptyMerkleTreeRoot)
                #&& pinvert (expectedRoot #== pemptyMerkleTreeRoot)
                #&& expectedRoot #== pcommitCountedRootHash # expectedDomain # phasRoot # expectedCount
                #&& pguard (plengthBS # phasRoot #== 32) (pmpfHas # phasRoot # keyBytes # valueBytes # (pasList # proofData))
          )
    _ -> perror

-- | @verify_root_membership_with_bytes@ for a compile-time @RootDomain@ tag (0..5).
pverifyRootMembershipWithBytesOf ::
  Integer -> Term s (PData :--> PByteString :--> PInteger :--> PByteString :--> PByteString :--> PBool)
pverifyRootMembershipWithBytesOf domain = phoistAcyclic $ plam $ \witness expectedRoot expectedCount keyBytes valueBytes ->
  pats [0, 1, 2, 3, 6] (pconstrFields witness) $ \case
    [domainData, rootData, phasRootData, countData, proofData] ->
      pdomainTag domainData #== pconstant domain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& 0 #< expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pinvert (phasRoot #== pemptyMerkleTreeRoot)
                #&& pinvert (expectedRoot #== pemptyMerkleTreeRoot)
                #&& expectedRoot #== pcommitCountedRootHashOf domain # phasRoot # expectedCount
                #&& pguard (plengthBS # phasRoot #== 32) (pmpfHas # phasRoot # keyBytes # valueBytes # (pasList # proofData))
          )
    _ -> perror

{- | @verify_root_non_membership_with_key_bytes@ for a runtime @RootDomain@ tag (0..5).
@witness@ is @RootNonMembershipProof { domain, root, phas_root, count, key, proof }@.
-}
pverifyRootNonMembershipWithKeyBytes ::
  Term s (PData :--> PInteger :--> PByteString :--> PInteger :--> PByteString :--> PBool)
pverifyRootNonMembershipWithKeyBytes = phoistAcyclic $ plam $ \witness expectedDomain expectedRoot expectedCount keyBytes ->
  pats [0, 1, 2, 3, 5] (pconstrFields witness) $ \case
    [domainData, rootData, phasRootData, countData, proofData] ->
      pdomainTag domainData #== expectedDomain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pcountedRootIsConsistent # expectedDomain # expectedRoot # phasRoot # expectedCount
                #&& pdoesNotHave # phasRoot # keyBytes # (pasList # proofData)
          )
    _ -> perror

-- | @verify_root_non_membership_with_key_bytes@ for a compile-time @RootDomain@ tag (0..5).
pverifyRootNonMembershipWithKeyBytesOf ::
  Integer -> Term s (PData :--> PByteString :--> PInteger :--> PByteString :--> PBool)
pverifyRootNonMembershipWithKeyBytesOf domain = phoistAcyclic $ plam $ \witness expectedRoot expectedCount keyBytes ->
  pats [0, 1, 2, 3, 5] (pconstrFields witness) $ \case
    [domainData, rootData, phasRootData, countData, proofData] ->
      pdomainTag domainData #== pconstant domain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pcountedRootIsConsistentOf domain # expectedRoot # phasRoot # expectedCount
                #&& pdoesNotHave # phasRoot # keyBytes # (pasList # proofData)
          )
    _ -> perror

-- Transition trace proofs -----------------------------------------------------

{- | @verify_indexed_trace_proof(witness, expected_root, expected_count)@.
@witness@ is @RootMembershipProof<Int, TransitionStep>@. Checks counted
membership under 'transitionTraceRootDomain' first (preserving Aiken's
evaluation order), then @key == value.step_index@, @value.schema_version == 1@,
and @0 <= key < count@.
-}
pverifyIndexedTraceProof :: Term s (PData :--> PByteString :--> PInteger :--> PBool)
pverifyIndexedTraceProof = phoistAcyclic $ plam $ \witness expectedRoot expectedCount ->
  pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields witness) $ \case
    [domainData, rootData, phasRootData, countData, keyData, valueData, proofData] ->
      plet (pasInt # keyData) $ \key ->
        pdomainTag domainData #== pconstant transitionTraceRootDomain
          #&& pasByteStr # rootData #== expectedRoot
          #&& pasInt # countData #== expectedCount
          #&& 0 #< expectedCount
          #&& plet (pasByteStr # phasRootData)
            ( \phasRoot ->
                pinvert (phasRoot #== pemptyMerkleTreeRoot)
                  #&& pinvert (expectedRoot #== pemptyMerkleTreeRoot)
                  #&& expectedRoot #== pcommitCountedRootHashOf transitionTraceRootDomain # phasRoot # expectedCount
                  #&& pguard
                    (plengthBS # phasRoot #== 32)
                    (pmpfHas # phasRoot # (pserialiseData # keyData) # (pserialiseData # valueData) # (pasList # proofData))
            )
          #&& pnonEmpty (pconstrFields valueData)
            ( \schemaVersionData afterSchema ->
                key #== pasInt # pat 0 afterSchema
                  #&& pasInt # schemaVersionData #== pconstant transitionStepSchemaVersionV1
            )
          #&& 0 #<= key
          #&& key #< expectedCount
    _ -> perror

{- | @verify_adjacent_trace_proof(witness, expected_root, expected_count)@.
@witness@ is @AdjacentTraceProof { lower, upper }@.
-}
pverifyAdjacentTraceProof :: Term s (PData :--> PByteString :--> PInteger :--> PBool)
pverifyAdjacentTraceProof = phoistAcyclic $ plam $ \witness expectedRoot expectedCount ->
  pnonEmpty (pconstrFields witness) $ \lower afterLower ->
    plet (pat 0 afterLower) $ \upper ->
      pverifyIndexedTraceProof # lower # expectedRoot # expectedCount
        #&& pverifyIndexedTraceProof # upper # expectedRoot # expectedCount
        #&& pasInt # pat 4 (pconstrFields upper) #== pasInt # pat 4 (pconstrFields lower) + 1
