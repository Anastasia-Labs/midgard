{- | The compact Merkle mountain range frontier of
@onchain/aiken/lib/midgard/validation-merkle-v1.ak@.

A frontier of @count@ leaves holds one peak per set bit of @count@, lowest
height first; the peak at height @h@ is the root of a full binary tree over
@2^h@ consecutive leaves, the highest peak holding the first leaves. A peak is
the @Data@ of @FrontierPeak { height, hash }@ and is read by position.

Each function gives the Aiken function's result, and fails where it fails, for
every argument of the Aiken types. The work is arranged differently:

* 'pfrontierCommitment' checks the frontier and encodes it in one walk;
* 'pappendLeaf' checks the frontier it is given as it carries, and does not
  check the frontier it built;
* 'pbuildFrontier' hashes the leaves level by level instead of appending them
  one at a time;
* 'pverifyMembership' checks the frontier, finds the leaf's peak and folds the
  siblings in one walk up the heights.
-}
module Midgard.Lib.ValidationMerkle (
  maximumLeafCount,
  phashBranch,
  pemptyFrontier,
  pencodeFrontier,
  pencodeRawFrontier,
  pfrontierIsWellFormed,
  pfrontierCommitment,
  pfrontierCommitmentFromReversed,
  pappendLeaf,
  pbuildFrontier,
  pverifyMembership,
) where

import Midgard.Lib.Data (pat, pcaseList, pconstrFields, pconstrOf, pguard, pisEmpty, pnoMore, pnonEmpty, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pcborHead)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- | @maximum_leaf_count@: @2^32 - 1@.
maximumLeafCount :: Integer
maximumLeafCount = 4_294_967_295

branchDomain, frontierDomain :: Term s PByteString
branchDomain = pconstant "MidgardValidationMerkleBranchV1"
frontierDomain = pconstant "MidgardValidationMerkleFrontierV1"

-- | @consByteString@, which fails on an integer that is not a byte.
byte :: Term s PInteger -> Term s PByteString -> Term s PByteString
byte b rest = pconsBS # punsafeCoerce b # rest

-- Hashing -----------------------------------------------------------------------

-- | @hash_children@: both children are 32 bytes, which the caller has shown.
phashChildren :: Term s PByteString -> Term s PByteString -> Term s PByteString
phashChildren left right = pblake2b_256 # (branchDomain <> left <> right)

-- | @hash_branch@.
phashBranch :: Term s (PByteString :--> PByteString :--> PByteString)
phashBranch = phoistAcyclic $ plam $ \left right ->
  pguard (plengthBS # left #== 32 #&& plengthBS # right #== 32) (phashChildren left right)

-- Frontiers ---------------------------------------------------------------------

-- | @empty_frontier@.
pemptyFrontier :: Term s (PBuiltinList PData)
pemptyFrontier = pcon PNil

peak :: Term s PInteger -> Term s PByteString -> Term s PData
peak height hash = pconstrOf 0 [pforgetData (pdata height), pforgetData (pdata hash)]

{- | @encode_frontier@, of any peaks: a definite array of
@[height, bytes(hash)]@ pairs.
-}
pencodeFrontier :: Term s (PBuiltinList PData :--> PByteString)
pencodeFrontier = phoistAcyclic $ plam (encodeFrontierWith pconstrFields (pat 0))

-- | Encode decoded CBOR peaks directly, requiring exactly two list elements.
pencodeRawFrontier :: Term s (PBuiltinList PData :--> PByteString)
pencodeRawFrontier = phoistAcyclic $ plam (encodeFrontierWith (pasList #) lastHash)
  where
    lastHash xs = pnonEmpty xs $ \hashD more -> pnoMore more hashD

encodeFrontierWith ::
  (Term s PData -> Term s (PBuiltinList PData)) ->
  (Term s (PBuiltinList PData) -> Term s PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString
encodeFrontierWith fields readHash peaks =
  ( pfix $ \self -> plam $ \rest n acc ->
      pcaseList rest (pcborHead # 128 # n <> acc) $ \p more ->
        pnonEmpty (fields p) $ \heightD afterHeight ->
          plet (pasInt # heightD) $ \height ->
            plet (pasByteStr # readHash afterHeight) $ \hash ->
              self
                # more
                # (n + 1)
                # ( acc
                      <> byte
                        0x82
                        ( pif
                            (height #< 0 #|| pconstant maximumLeafCount #< height)
                            (pserialiseData # heightD)
                            (pcborHead # 0 # height)
                            <> pcborHead # 64 # (plengthBS # hash)
                            <> hash
                        )
                  )
  )
    # peaks
    # 0
    # pconstant ""

{- | @expected_peaks_are_well_formed@: the peaks are exactly those of the set
bits of @remaining@, counted from @height@, each with a 32-byte hash.
-}
pwellFormedFrom :: Term s (PInteger :--> PInteger :--> PBuiltinList PData :--> PBool)
pwellFormedFrom = phoistAcyclic $ pfix $ \self -> plam $ \remaining height peaks ->
  pif (remaining #== 0) (pisEmpty peaks) $
    pif
      (pmod # remaining # 2 #== 0)
      (self # (pdiv # remaining # 2) # (height + 1) # peaks)
      ( pcaseList peaks (pconstant False) $ \p rest ->
          pnonEmpty (pconstrFields p) $ \heightD afterHeight ->
            pasInt # heightD #== height
              #&& plengthBS # (pasByteStr # pat 0 afterHeight) #== 32
              #&& self # (pdiv # remaining # 2) # (height + 1) # rest
      )

{- | @frontier_is_well_formed@. A negative count needs no check of its own:
halving never brings it to zero, so the walk asks for peaks until none is left.
-}
pfrontierIsWellFormed :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pfrontierIsWellFormed = phoistAcyclic $ plam $ \count peaks ->
  count #<= pconstant maximumLeafCount #&& pwellFormedFrom # count # 0 # peaks

{- | @frontier_commitment@. The walk that checks the frontier also encodes it:
a height is the walk's own counter, below 32, and a hash is 32 bytes, so its
head is @0x5820@.

A count outside the range fails without a check of its own: a negative one in
the walk, as in 'pfrontierIsWellFormed', and one from @2^32@ in its head.
-}
pfrontierCommitment :: Term s (PInteger :--> PBuiltinList PData :--> PByteString)
pfrontierCommitment = phoistAcyclic $ plam $ \count peaks ->
  pblake2b_256
    # ( frontierDomain
          <> pcborHead # 0 # count
          <> ( pfix $ \self -> plam $ \remaining height rest n acc ->
                pif (remaining #== 0) (pnoMore rest (pcborHead # 128 # n <> acc)) $
                  pif
                    (pmod # remaining # 2 #== 0)
                    (self # (pdiv # remaining # 2) # (height + 1) # rest # n # acc)
                    ( pnonEmpty rest $ \p more ->
                        pnonEmpty (pconstrFields p) $ \heightD afterHeight ->
                          plet (pasByteStr # pat 0 afterHeight) $ \hash ->
                            pguard (pasInt # heightD #== height #&& plengthBS # hash #== 32) $
                              self
                                # (pdiv # remaining # 2)
                                # (height + 1)
                                # more
                                # (n + 1)
                                # (acc <> byte 0x82 (pcborHead # 0 # height <> pconstant "\x58\x20" <> hash))
                    )
             )
            # count
            # 0
            # peaks
            # 0
            # pconstant ""
      )

{- | Direct frontier commitment from @count@ (@1 <= count <= 2^32 - 1@) 32-byte
leaves in reverse order (last leaf first), without wrapping and unwrapping
@Data@ peaks. Equivalent to 'pbuildFrontier' followed by 'pfrontierCommitment'.
-}
pfrontierCommitmentFromReversed :: Term s (PInteger :--> PBuiltinList PByteString :--> PByteString)
pfrontierCommitmentFromReversed = phoistAcyclic $ plam $ \count reversed ->
  pblake2b_256
    # ( frontierDomain
          <> pcborHead # 0 # count
          <> ( pfix $ \self -> plam $ \nodes height rev n acc ->
                pif (nodes #== 0) (pcborHead # 128 # n <> acc) $
                  pif
                    (pmod # nodes # 2 #== 0)
                    (self # (pdiv # nodes # 2) # (height + 1) # (ppairs # rev) # n # acc)
                    ( pnonEmpty rev $ \peakHash rest ->
                        self
                          # (pdiv # nodes # 2)
                          # (height + 1)
                          # (ppairs # rest)
                          # (n + 1)
                          # (acc <> byte 0x82 (pcborHead # 0 # height <> pconstant "\x58\x20" <> peakHash))
                    )
             )
            # count
            # 0
            # reversed
            # 0
            # pconstant ""
      )

{- | @append_leaf@. Aiken checks the frontier, carries, then checks the result.
Here a peak is checked as the carry takes it and the peaks above the carry's
resting height are checked once it rests, which together is the first check.
The second can then not fail and is not made: the result is the new peak at
the lowest clear bit of @count@, built here with a 32-byte hash (the leaf or
a blake2b-256 digest), in front of the checked peaks of the higher bits,
which are the bits of @count + 1@. A negative count fails in the carry or in
that check.
-}
pappendLeaf :: Term s (PInteger :--> PBuiltinList PData :--> PByteString :--> PBuiltinList PData)
pappendLeaf = phoistAcyclic $ plam $ \count peaks leaf ->
  pguard (count #< pconstant maximumLeafCount #&& plengthBS # leaf #== 32) $
    ( pfix $ \self -> plam $ \remaining height carry rest ->
        pif
          (pmod # remaining # 2 #== 0)
          ( pguard (pwellFormedFrom # (pdiv # remaining # 2) # (height + 1) # rest) $
              pconsBuiltin # peak height carry # rest
          )
          ( pnonEmpty rest $ \p more ->
              pnonEmpty (pconstrFields p) $ \heightD afterHeight ->
                plet (pasByteStr # pat 0 afterHeight) $ \hash ->
                  pguard (pasInt # heightD #== height #&& plengthBS # hash #== 32) $
                    self # (pdiv # remaining # 2) # (height + 1) # phashChildren hash carry # more
          )
    )
      # count
      # 0
      # leaf
      # peaks

{- | @build_frontier@: the count and the peaks of @BuiltFrontier@, for the
leaves as the @Data@ of a @List<ByteArray>@. A leaf that is not 32 bytes fails.

Aiken appends the leaves one at a time. The same peaks come from hashing level
by level: at each height adjacent nodes pair into the next level, and with an
odd number of nodes the last one is that height's peak. The nodes are kept
last first, so the odd one out is the head.

Aiken's @count < maximum_leaf_count@ before each append is one comparison of
the final count here.
-}
pbuildFrontier ::
  Term s (PBuiltinList PData) ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pbuildFrontier leaves k = pappendAll # leaves # 0 # pcon PNil # plam k

pappendAll :: Term s (PBuiltinList PData :--> PInteger :--> PBuiltinList PByteString :--> (PInteger :--> PBuiltinList PData :--> r) :--> r)
pappendAll = phoistAcyclic $ pfix $ \self -> plam $ \leaves count reversed k ->
  pcaseList
    leaves
    (pguard (count #<= pconstant maximumLeafCount) $ k # count # (plevel # count # 0 # reversed))
    $ \leafD rest ->
      plet (pasByteStr # leafD) $ \leaf ->
        pguard (plengthBS # leaf #== 32) $
          self # rest # (count + 1) # (pconsBuiltin # leaf # reversed) # k

-- | The peaks from a level of @nodes@ nodes at a height, last node first.
plevel :: Term s (PInteger :--> PInteger :--> PBuiltinList PByteString :--> PBuiltinList PData)
plevel = phoistAcyclic $ pfix $ \self -> plam $ \nodes height reversed ->
  pif (nodes #== 0) (pcon PNil) $
    pif
      (pmod # nodes # 2 #== 0)
      (self # (pdiv # nodes # 2) # (height + 1) # (ppairs # reversed))
      ( pnonEmpty reversed $ \last rest ->
          pconsBuiltin # peak height last # (self # (pdiv # nodes # 2) # (height + 1) # (ppairs # rest))
      )

-- | The parents of an even number of nodes, last first.
ppairs :: Term s (PBuiltinList PByteString :--> PBuiltinList PByteString)
ppairs = phoistAcyclic $ pfix $ \self -> plam $ \reversed ->
  pcaseList reversed (pcon PNil) $ \right afterRight ->
    pnonEmpty afterRight $ \left rest ->
      pconsBuiltin # phashChildren left right # (self # rest)

{- | @verify_membership@. Like the Aiken function it is false for a frontier
that is not well formed, an index outside the count, a leaf that is not 32
bytes, a number of siblings other than the height of the leaf's peak, and a
path that does not fold to that peak; and it fails for a sibling that is not
32 bytes when the number of siblings is right.

One walk up the heights does it. With @remaining = count >> height@ and
@index = leaf_index >> height@, a peak at this height holds the leaf exactly
when @index == remaining - 1@: the peak covers the last full block of
@2^height@ leaves, and a leaf past that block was in a lower peak. Below its
peak the leaf's node takes one sibling per height, on the side the low bit of
@index@ gives, which is @fold_membership_path@ on the index within the peak.
Whether every sibling was 32 bytes is only acted on once the number of
siblings is known to be right.

An index outside the count needs no check: below zero it stays below zero, and
from the count up @index >= remaining@ at every height, so no peak holds it and
the walk ends false when the siblings or the peaks run out.
-}
pverifyMembership :: Term s (PInteger :--> PBuiltinList PData :--> PInteger :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyMembership = phoistAcyclic $ plam $ \count peaks leafIndex leafHash siblings ->
  count #<= pconstant maximumLeafCount
    #&& plengthBS # leafHash #== 32
    #&& pclimb # count # leafIndex # 0 # leafHash # pconstant True # siblings # peaks

pclimb :: Term s (PInteger :--> PInteger :--> PInteger :--> PByteString :--> PBool :--> PBuiltinList PData :--> PBuiltinList PData :--> PBool)
pclimb = phoistAcyclic $ pfix $ \self -> plam $ \remaining index height node sized siblings peaks ->
  let up rest =
        pcaseList siblings (pconstant False) $ \siblingD more ->
          plet (pasByteStr # siblingD) $ \sibling ->
            self
              # (pdiv # remaining # 2)
              # (pdiv # index # 2)
              # (height + 1)
              # (pblake2b_256 # (branchDomain <> pif (pmod # index # 2 #== 0) (node <> sibling) (sibling <> node)))
              # (sized #&& plengthBS # sibling #== 32)
              # more
              # rest
   in pif (pmod # remaining # 2 #== 0) (up peaks) $
        pcaseList peaks (pconstant False) $ \p rest ->
          pnonEmpty (pconstrFields p) $ \heightD afterHeight ->
            plet (pasByteStr # pat 0 afterHeight) $ \hash ->
              pasInt # heightD #== height
                #&& plengthBS # hash #== 32
                #&& pif
                  (index #== remaining - 1)
                  ( pisEmpty siblings
                      #&& pwellFormedFrom # (pdiv # remaining # 2) # (height + 1) # rest
                      #&& pguard sized (node #== hash)
                  )
                  (up rest)
