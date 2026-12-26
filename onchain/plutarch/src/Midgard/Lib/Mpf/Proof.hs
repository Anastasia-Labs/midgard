{- | Port of the remaining public functions of
@onchain/aiken/lib/midgard/mpf-proof-v1.ak@ (@midgard/mpf_proof_v1@) beside
"Midgard.Lib.Mpf" (which holds the failing validator walk, @pcombine@,
@psuffix@, @pnullHash@, @plibraryRoot@, and @emptyMerkleTreeRoot@) and
"Midgard.Lib.TransitionTrace" (which holds @pdoesNotHave@).

Provides total, fail-closed membership (@phas@, @phasValueHash@), root sentinel
translation (@pcommittedRoot@), step-well-formedness and terminal-neighbour
predicates (@pforkNeighborIsWellFormed@, @pterminalLeafNeighborIsCanonical@,
@pterminalBranchKeepsTwoChildren@), single-pass paired-fold mutations
(@pinsertRoot@, @pinsertRootPairedFold@, @pupdateRootPairedFold@,
@pdeleteRootPairedFold@), bounded step-count checks (@pproofHasAtMostSteps@),
and a shared total walk ('pwalkTotal') reused by "Midgard.Lib.Mpf.Chunked".

Agreement holds on values of the Aiken types. On ill-typed @Data@ outside those
types, functions read the fields they use by position; callers pass typed or
previously authenticated validator inputs.
-}
module Midgard.Lib.Mpf.Proof (
  -- * Constants & re-exports
  digestByteCount,
  pathNibbleCount,
  emptyMerkleTreeRoot,
  pnullHash,
  plibraryRoot,
  pcommittedRoot,
  pdoesNotHave,

  -- * Step & terminal predicates
  pforkNeighborIsWellFormed,
  pterminalLeafNeighborIsCanonical,
  pterminalBranchKeepsTwoChildren,
  pproofHasAtMostSteps,

  -- * Total membership
  phas,
  phasValueHash,

  -- * Total paired-fold mutations
  POptPair (..),
  pinsertRoot,
  pinsertRootPairedFold,
  pupdateRootPairedFold,
  pdeleteRootPairedFold,
  pinsertOrUpdateRootPairedFold,
  pwalkMutatePair,

  -- * Shared failing & total walks
  pwalkPresence,
  phasFast,
  pdoesNotHaveFast,
  pwalkTotal,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pdropList,
  pguard,
  pinvert,
  pisEmpty,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.Mpf (
  Collapse (..),
  PBits (..),
  emptyMerkleTreeRoot,
  pbits,
  pcombine,
  plibraryRoot,
  pmerkle16Bits,
  pnibbleAt,
  pnibbles,
  pnullHash,
  pnullHash2,
  pnullHash4,
  pnullHash8,
  pside,
  psuffix,
  psuffixEven,
  psuffixOdd,
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.TransitionTrace (pdoesNotHave)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- Constants -------------------------------------------------------------------

digestByteCount, pathNibbleCount :: Integer
digestByteCount = 32
pathNibbleCount = 64

pemptyRoot :: Term s PByteString
pemptyRoot = phoistAcyclic $ pconstant emptyMerkleTreeRoot

preplicateByte :: Term s PInteger -> Term s PInteger -> Term s PByteString
preplicateByte count byte = punsafeBuiltin PLC.ReplicateByte # count # byte

pmerkle16 ::
  Term s (PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString :--> PByteString :--> PByteString)
pmerkle16 = phoistAcyclic $ plam $ \nibble node s8 s4 s2 s1 ->
  pmerkle16Bits # (pbits # nibble) # node # s8 # s4 # s2 # s1

psparse16 :: Term s (PInteger :--> PByteString :--> PInteger :--> PByteString :--> PByteString)
psparse16 = phoistAcyclic $ plam $ \nibble node otherNibble other ->
  plet (pbits # nibble) $ \myBits ->
    pmatch myBits $ \(PBits m0 m1 m2 m3) ->
      pmatch (pbits # otherNibble) $ \(PBits b0 b1 b2 b3) ->
        let root s8 s4 s2 s1 = pmerkle16Bits # myBits # node # s8 # s4 # s2 # s1
            differ m b = pif m (pinvert b) b
            pair = pside b0 other pnullHash
            four k = plet pair $ \p -> k (pside b1 p pnullHash2)
            eight k = four $ \f -> plet f $ \f' -> k (pside b2 f' pnullHash4)
         in pif (differ m3 b3) (eight $ \e -> root e pnullHash4 pnullHash2 pnullHash) $
              pif (differ m2 b2) (four $ \f -> root pnullHash8 f pnullHash2 pnullHash) $
                pif (differ m1 b1) (root pnullHash8 pnullHash4 pair pnullHash) $
                  pif (differ m0 b0) (root pnullHash8 pnullHash4 pnullHash2 other) perror

-- | Flat SOP result of a strict paired-fold traversal (no @Data@ wrapping).
data POptPair (s :: S)
  = PNoPair
  | PSomePair (Term s PByteString) (Term s PByteString)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct POptPair instance PlutusType POptPair

-- | Fold both predecessor and successor through one @Branch@ step, slicing
-- @neighbors@ and decoding @nibble@ bits once.
pbranchPair ::
  Term s (PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString :--> POptPair)
pbranchPair = phoistAcyclic $ plam $ \nibble prefix neighbors predNode succNode ->
  plet (pbits # nibble) $ \bits ->
    plet (psliceBS # 0 # 32 # neighbors) $ \s8 ->
      plet (psliceBS # 32 # 32 # neighbors) $ \s4 ->
        plet (psliceBS # 64 # 32 # neighbors) $ \s2 ->
          plet (psliceBS # 96 # 32 # neighbors) $ \s1 ->
            pcon $
              PSomePair
                (pcombine prefix (pmerkle16Bits # bits # predNode # s8 # s4 # s2 # s1))
                (pcombine prefix (pmerkle16Bits # bits # succNode # s8 # s4 # s2 # s1))

-- | Fold both predecessor and successor through one @Fork@ or non-terminal
-- @Leaf@ step, computing the neighbor's 16-slot sibling subtree once.
psparse16Pair ::
  Term s (PInteger :--> PByteString :--> PInteger :--> PByteString :--> PByteString :--> PByteString :--> POptPair)
psparse16Pair = phoistAcyclic $ plam $ \nibble prefix otherNibble otherHash predNode succNode ->
  plet (pbits # nibble) $ \myBits ->
    pmatch myBits $ \(PBits m0 m1 m2 m3) ->
      pmatch (pbits # otherNibble) $ \(PBits b0 b1 b2 b3) ->
        plet
          ( plam $ \s8 s4 s2 s1 ->
              pcon $
                PSomePair
                  (pcombine prefix (pmerkle16Bits # myBits # predNode # s8 # s4 # s2 # s1))
                  (pcombine prefix (pmerkle16Bits # myBits # succNode # s8 # s4 # s2 # s1))
          )
          $ \both ->
            let differ m b = pif m (pinvert b) b
                pair = pside b0 otherHash pnullHash
                four k = plet pair $ \p -> k (pside b1 p pnullHash2)
                eight k = four $ \f -> plet f $ \f' -> k (pside b2 f' pnullHash4)
             in pif (differ m3 b3) (eight $ \e -> both # e # pnullHash4 # pnullHash2 # pnullHash) $
                  pif (differ m2 b2) (four $ \f -> both # pnullHash8 # f # pnullHash2 # pnullHash) $
                    pif (differ m1 b1) (both # pnullHash8 # pnullHash4 # pair # pnullHash) $
                      pif (differ m0 b0) (both # pnullHash8 # pnullHash4 # pnullHash2 # otherHash) (pcon PNoPair)

-- | @mpf_proof_v1.committed_root(root)@: inverse of 'plibraryRoot'.
pcommittedRoot :: Term s (PByteString :--> PByteString)
pcommittedRoot = phoistAcyclic $ plam $ \root ->
  pif (root #== pnullHash) pemptyRoot root

-- | @mpf_proof_v1.proof_has_at_most_steps(proof, maximum)@.
pproofHasAtMostSteps :: Term s (PBuiltinList PData :--> PInteger :--> PBool)
pproofHasAtMostSteps = phoistAcyclic $ plam $ \proof maximum ->
  0 #<= maximum #&& pisEmpty (pdropList # maximum # proof)

-- Step & terminal predicates --------------------------------------------------

-- | @mpf_proof_v1.fork_neighbor_is_well_formed(next_cursor, neighbor)@.
pforkNeighborIsWellFormed :: Term s (PInteger :--> PData :--> PBool)
pforkNeighborIsWellFormed = phoistAcyclic $ plam $ \nextCursor neighbor ->
  pnonEmpty (pconstrFields neighbor) $ \nibbleD afterNibble ->
    pnonEmpty afterNibble $ \prefixD afterPrefix ->
      plet (pasByteStr # prefixD) $ \prefix ->
        plet (plengthBS # prefix) $ \len ->
          nextCursor + len #< pconstant pathNibbleCount
            #&& plet
              (pasInt # nibbleD)
              ( \nib ->
                  0 #<= nib
                    #&& nib #< 16
                    #&& plengthBS # (pasByteStr # pat 0 afterPrefix) #== pconstant digestByteCount
                    #&& pif
                      (len #== 0)
                      (pconstant True)
                      (pandBS # ptruncation # prefix # preplicateByte len 0x0f #== prefix)
              )

-- | @nibbles_agree@ using already-split cursor bounds @(odd, q)@ and @(bodd, bq)@.
pnibblesAgreeCursor ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PBool ->
  Term s PInteger ->
  Term s PBool ->
  Term s PInteger ->
  Term s PBool
pnibblesAgreeCursor path key skip odd q bodd bq =
  pif (skip #== 0) (pconstant True) $
    pif odd (pmod # pbyteAt path q # 16 #== pmod # pbyteAt key q # 16) (pconstant True)
      #&& pif bodd (pquot # pbyteAt path bq # 16 #== pquot # pbyteAt key bq # 16) (pconstant True)
      #&& plet
        (pif odd (q + 1) q)
        ( \start ->
            plet (bq - start) $ \len ->
              pif (0 #< len) (psliceBS # start # len # path #== psliceBS # start # len # key) (pconstant True)
        )

-- | @mpf_proof_v1.terminal_leaf_neighbor_is_canonical(path, key, cursor, next_cursor)@.
pterminalLeafNeighborIsCanonical ::
  Term s (PByteString :--> PByteString :--> PInteger :--> PInteger :--> PBool)
pterminalLeafNeighborIsCanonical = phoistAcyclic $ plam $ \path key cursor nextCursor ->
  plet (nextCursor - 1) $ \to ->
    pif (to #<= cursor) (pconstant True) $
      plet (pdiv # cursor # 2) $ \fq ->
        plet (pmod # cursor # 2 #== 1) $ \fromOdd ->
          pif fromOdd (pmod # pbyteAt path fq # 16 #== pmod # pbyteAt key fq # 16) (pconstant True)
            #&& plet
              (pdiv # to # 2)
              ( \tq ->
                  plet (pmod # to # 2 #== 1) $ \toOdd ->
                    pif toOdd (pquot # pbyteAt path tq # 16 #== pquot # pbyteAt key tq # 16) (pconstant True)
                      #&& plet
                        (pif fromOdd (fq + 1) fq)
                        ( \start ->
                            plet (tq - start) $ \len ->
                              pif (0 #< len) (psliceBS # start # len # path #== psliceBS # start # len # key) (pconstant True)
                        )
              )

phalfNull :: Term s PInteger -> Term s PByteString
phalfNull splitLog =
  pif (splitLog #== 1) pnullHash (pif (splitLog #== 2) pnullHash2 pnullHash4)

pneqBS :: Term s PByteString -> Term s PByteString -> Term s PBool
pneqBS a b = pinvert (a #== b)

pclimbStep :: Term s (PByteString :--> PByteString :--> PByteString :--> PInteger :--> PByteString)
pclimbStep = phoistAcyclic $ plam $ \cur empty opening idx ->
  pif (pbyteAt opening idx #== 0) (pcombine cur empty) (pcombine empty cur)

popenedGroupSplits :: Term s (PByteString :--> PInteger :--> PByteString :--> PBool)
popenedGroupSplits = phoistAcyclic $ plam $ \group groupLog opening ->
  plet (plengthBS # opening - 64) $ \depth ->
    plet (groupLog - depth) $ \splitLog ->
      0 #<= depth
        #&& 1 #<= splitLog
        #&& plet
          (psliceBS # depth # 32 # opening)
          ( \left ->
              plet (psliceBS # (depth + 32) # 32 # opening) $ \right ->
                plet (phalfNull splitLog) $ \empty ->
                  pneqBS left empty
                    #&& pneqBS right empty
                    #&& plet
                      (pcombine left right)
                      ( \h0 ->
                          pcaseInt
                            depth
                            [ h0
                            , pclimbStep # h0 # phalfNull (splitLog + 1) # opening # 0
                            , pclimbStep # (pclimbStep # h0 # pnullHash2 # opening # 1) # pnullHash4 # opening # 0
                            ]
                            #== group
                      )
          )

-- | @mpf_proof_v1.terminal_branch_keeps_two_children(neighbors, opening)@.
pterminalBranchKeepsTwoChildren :: Term s (PByteString :--> PByteString :--> PBool)
pterminalBranchKeepsTwoChildren = phoistAcyclic $ plam $ \neighbors opening ->
  plet (psliceBS # 0 # 32 # neighbors) $ \n8 ->
    pif
      (pneqBS n8 pnullHash8)
      ( pneqBS (psliceBS # 32 # 32 # neighbors) pnullHash4
          #|| pneqBS (psliceBS # 64 # 32 # neighbors) pnullHash2
          #|| pneqBS (psliceBS # 96 # 32 # neighbors) pnullHash
          #|| popenedGroupSplits # n8 # 3 # opening
      )
      ( plet (psliceBS # 32 # 32 # neighbors) $ \n4 ->
          pif
            (pneqBS n4 pnullHash4)
            ( pneqBS (psliceBS # 64 # 32 # neighbors) pnullHash2
                #|| pneqBS (psliceBS # 96 # 32 # neighbors) pnullHash
                #|| popenedGroupSplits # n4 # 2 # opening
            )
            ( plet (psliceBS # 64 # 32 # neighbors) $ \n2 ->
                pif
                  (pneqBS n2 pnullHash2)
                  ( pneqBS (psliceBS # 96 # 32 # neighbors) pnullHash
                      #|| popenedGroupSplits # n2 # 1 # opening
                  )
                  (pconstant False)
            )
      )

-- Shared fork-prefix check at split cursor (bodd, bq) -------------------------

pforkPrefixOk :: Term s PBool -> Term s PInteger -> Term s PByteString -> Term s PBool
pforkPrefixOk bodd bq otherPrefix =
  plet (plengthBS # otherPrefix) $ \prefixLength ->
    pif
      (prefixLength #== 0)
      (pif bodd (bq #< 31) (pconstant True))
      ( bq + bq + prefixLength #< pif bodd 62 63
          #&& pandBS # ptruncation # otherPrefix # preplicateByte prefixLength 0x0f #== otherPrefix
      )

-- Total single-pass MPF walk --------------------------------------------------

{- | Total single-pass walk returning the reconstructed 32-byte root, or
@""@ (empty bytestring) if any step fails well-formedness or @end@ returns @""@.
Callers comparing against a 32-byte target root get exact fail-closed totality.
-}
pwalkTotal ::
  Collapse s ->
  Term s PByteString ->
  (Term s PBool -> Term s PInteger -> Term s PByteString) ->
  Term s (PBool :--> PInteger :--> PBuiltinList PData :--> PByteString)
pwalkTotal collapse path end = pfix $ \self -> plam $ \odd q steps ->
  pcaseList steps (end odd q) $ \step rest ->
    pconstr step $ \tag fields ->
      pnonEmpty fields $ \skipData afterSkip ->
        plet (pasInt # skipData) $ \skip ->
          let collapsing collapsed kept = case collapse of
                Never -> kept
                Always -> pif (pisEmpty rest) collapsed kept
                When cond -> pif (cond #&& pisEmpty rest) collapsed kept
              stepAt = plam $ \skipped bodd bq ->
                pif
                  (bq #< 32)
                  ( plet (pnibbleAt path bodd bq) $ \nibble ->
                      let belowWith f =
                            plet (pif bodd (self # pconstant False # (bq + 1) # rest) (self # pconstant True # bq # rest)) $ \below ->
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
                                        pif
                                          ( 0 #<= otherNibble
                                              #&& otherNibble #< 16
                                              #&& otherNibble #/= nibble
                                              #&& plengthBS # otherRoot #== 32
                                              #&& pforkPrefixOk bodd bq otherPrefix
                                          )
                                          ( collapsing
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
                                            ( collapsing
                                                ( pif
                                                    (pnibblesAgreeCursor path key skip odd q bodd bq)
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

-- Total membership ------------------------------------------------------------

pwalkIncludingStrict :: Term s (PByteString :--> PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> PByteString)
pwalkIncludingStrict = phoistAcyclic $ plam $ \path valHash ->
  pwalkTotal Never path (\odd q -> pcombine (psuffix path odd q) valHash)

-- | @mpf_proof_v1.has_value_hash(root, key, value_hash, proof)@.
phasValueHash :: Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
phasValueHash = phoistAcyclic $ plam $ \root key valHash proof ->
  plengthBS # valHash #== pconstant digestByteCount
    #&& plengthBS # root #== pconstant digestByteCount
    #&& (pwalkIncludingStrict # (pblake2b_256 # key) # valHash # pconstant False # 0 # proof) #== root

-- | @mpf_proof_v1.has(root, key, value, proof)@.
phas :: Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
phas = phoistAcyclic $ plam $ \root key value proof ->
  plengthBS # root #== pconstant digestByteCount
    #&& (pwalkIncludingStrict # (pblake2b_256 # key) # (pblake2b_256 # value) # pconstant False # 0 # proof) #== root

{- | Shared failing single-pass walk for both MPF membership (@canCollapse == False@)
and canonical non-membership (@canCollapse == True@), using single-pbits
'pmerkle16'/'psparse16', 3-argument recursion, and zero total-walk sentinel overhead.
-}
pwalkPresence ::
  Term s (PBool :--> PByteString :--> PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> PByteString)
pwalkPresence = phoistAcyclic $ plam $ \canCollapse path valHash ->
  pfix $ \self -> plam $ \odd q steps ->
    pcaseList
      steps
      (pif canCollapse pnullHash (pcombine (psuffix path odd q) valHash))
      $ \step rest ->
        pconstr step $ \tag fields ->
          pnonEmpty fields $ \skipData afterSkip ->
            plet (pasInt # skipData) $ \skip ->
              let stepAt = plam $ \skipped bodd bq ->
                    pguard (bq #< 32) $
                      plet (pnibbleAt path bodd bq) $ \nibble ->
                        let nextPathSuffix = pif bodd (psuffixEven path (bq + 1)) (psuffixOdd path bq)
                            below =
                              pif
                                bodd
                                (self # pconstant False # (bq + 1) # rest)
                                (self # pconstant True # bq # rest)
                         in pcaseInt
                              tag
                              [ -- Branch { skip, neighbors }
                                plet (pasByteStr # pat 0 afterSkip) $ \neighbors ->
                                  pguard (plengthBS # neighbors #== 128) $
                                    pcombine (pforce skipped) $
                                      pmerkle16
                                        # nibble
                                        # below
                                        # (psliceBS # 0 # 32 # neighbors)
                                        # (psliceBS # 32 # 32 # neighbors)
                                        # (psliceBS # 64 # 32 # neighbors)
                                        # (psliceBS # 96 # 32 # neighbors)
                              , -- Fork { skip, neighbor: Neighbor { nibble, prefix, root } }
                                pnonEmpty (pconstrFields (pat 0 afterSkip)) $ \nibbleData afterNibble ->
                                  pnonEmpty afterNibble $ \prefixData afterPrefix ->
                                    plet (pasInt # nibbleData) $ \otherNibble ->
                                      plet (pasByteStr # prefixData) $ \otherPrefix ->
                                        plet (pasByteStr # pat 0 afterPrefix) $ \otherRoot ->
                                          pguard (0 #<= otherNibble) $
                                            pguard (otherNibble #< 16) $
                                              pguard (otherNibble #/= nibble) $
                                                pguard (plengthBS # otherRoot #== 32) $
                                                  pguard (pforkPrefixOk bodd bq otherPrefix) $
                                                    pif
                                                      (pisEmpty rest)
                                                      ( pif
                                                          canCollapse
                                                          (pblake2b_256 # (pforce skipped <> (pconsByte # otherNibble # otherPrefix) <> otherRoot))
                                                          (pcombine (pforce skipped) (psparse16 # nibble # pcombine nextPathSuffix valHash # otherNibble # pcombine otherPrefix otherRoot))
                                                      )
                                                      (pcombine (pforce skipped) (psparse16 # nibble # below # otherNibble # pcombine otherPrefix otherRoot))
                              , -- Leaf { skip, key, value }
                                pnonEmpty afterSkip $ \keyData afterKey ->
                                  plet (pasByteStr # keyData) $ \key ->
                                    plet (pasByteStr # pat 0 afterKey) $ \value ->
                                      pguard (plengthBS # key #== 32) $
                                        pguard (plengthBS # value #== 32) $
                                          plet (pnibbleAt key bodd bq) $ \otherNibble ->
                                            pguard (otherNibble #/= nibble) $
                                              let otherHash = pcombine (pif bodd (psuffixEven key (bq + 1)) (psuffixOdd key bq)) value
                                               in pif
                                                    (pisEmpty rest)
                                                    ( pif
                                                        canCollapse
                                                        ( let collapsedLeaf = pcombine (psuffix key odd q) value
                                                           in pif
                                                                (skip #== 0)
                                                                collapsedLeaf
                                                                ( pguard
                                                                    ( plet (pif odd (q + 1) q) $ \from ->
                                                                        pif odd (pmod # pbyteAt path q # 16 #== pmod # pbyteAt key q # 16) (pconstant True)
                                                                          #&& pif bodd (pquot # pbyteAt path bq # 16 #== pquot # pbyteAt key bq # 16) (pconstant True)
                                                                          #&& psliceBS # from # (bq - from) # path #== psliceBS # from # (bq - from) # key
                                                                    )
                                                                    collapsedLeaf
                                                                )
                                                        )
                                                        (pcombine (pforce skipped) (psparse16 # nibble # pcombine nextPathSuffix valHash # otherNibble # otherHash))
                                                    )
                                                    (pcombine (pforce skipped) (psparse16 # nibble # below # otherNibble # otherHash))
                              ]
               in pif
                    (skip #== 0)
                    (stepAt # pdelay mempty # odd # q)
                    ( pguard (0 #< skip) $
                        plet (pif odd (q + q + 1) (q + q) + skip) $ \cursor ->
                          stepAt # pdelay (pnibbles # path # odd # q # skip) # (pmod # cursor # 2 #== 1) # (pquot # cursor # 2)
                    )

-- | Failing membership guard sharing 'pwalkPresence' (for validators checking both present & absent paths).
phasFast :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s r -> Term s r
phasFast rootTerm key val proof k =
  plet rootTerm $ \root ->
    pguard (plengthBS # root #== pconstant digestByteCount) $
      pguard ((pwalkPresence # pconstant False # (pblake2b_256 # key) # (pblake2b_256 # val) # pconstant False # 0 # proof) #== root) k

-- | Failing canonical non-membership guard sharing 'pwalkPresence'.
pdoesNotHaveFast :: Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s r -> Term s r
pdoesNotHaveFast rootTerm key proof k =
  plet rootTerm $ \root ->
    plet (plibraryRoot root) $ \target ->
      pguard (plengthBS # target #== pconstant digestByteCount) $
        pguard ((pwalkPresence # pconstant True # (pblake2b_256 # key) # mempty # pconstant False # 0 # proof) #== target) k

-- Total paired-fold mutations -------------------------------------------------

data PairMode s
  = PairInsert (Term s PByteString)
  | PairUpdate (Term s PByteString) (Term s PByteString)
  | PairDelete (Term s PByteString) (Term s PByteString)
  | PairInsertOrUpdate (Term s PBool) (Term s PByteString) (Term s PByteString)

pwalkPair ::
  PairMode s ->
  Term s PByteString ->
  Term s (PBool :--> PInteger :--> PBuiltinList PData :--> POptPair)
pwalkPair mode path = pfix $ \self -> plam $ \odd q steps ->
  let onNil = case mode of
        PairInsert newVH -> pcon $ PSomePair pnullHash (pcombine (psuffix path odd q) newVH)
        PairUpdate oldVH newVH ->
          plet (psuffix path odd q) $ \suf ->
            pcon $ PSomePair (pcombine suf oldVH) (pcombine suf newVH)
        PairDelete oldVH _ -> pcon $ PSomePair (pcombine (psuffix path odd q) oldVH) pnullHash
        PairInsertOrUpdate wasPresent oldVH newVH ->
          plet (psuffix path odd q) $ \suf ->
            pcon $ PSomePair (pif wasPresent (pcombine suf oldVH) pnullHash) (pcombine suf newVH)
   in pcaseList steps onNil $ \step rest ->
        pconstr step $ \tag fields ->
          pnonEmpty fields $ \skipData afterSkip ->
            plet (pasInt # skipData) $ \skip ->
              let stepAt = plam $ \skipped bodd bq ->
                    pif
                      (bq #< 32)
                      ( plet (pnibbleAt path bodd bq) $ \nibble ->
                          let nextPathSuffix = pif bodd (psuffixEven path (bq + 1)) (psuffixOdd path bq)
                              belowPair f =
                                pmatch
                                  (pif bodd (self # pconstant False # (bq + 1) # rest) (self # pconstant True # bq # rest))
                                  (\case PNoPair -> pcon PNoPair; PSomePair pr su -> f pr su)
                           in pcaseInt
                                tag
                                [ -- Branch { skip, neighbors }
                                  plet (pasByteStr # pat 0 afterSkip) $ \neighbors ->
                                    pif
                                      (plengthBS # neighbors #== 128)
                                      ( let recBranch = belowPair $ \pr su -> pbranchPair # nibble # pforce skipped # neighbors # pr # su
                                         in case mode of
                                              PairDelete oldVH opening ->
                                                pif
                                                  (pisEmpty rest)
                                                  ( pif
                                                      (pterminalBranchKeepsTwoChildren # neighbors # opening)
                                                      ( pbranchPair
                                                          # nibble
                                                          # pforce skipped
                                                          # neighbors
                                                          # pcombine nextPathSuffix oldVH
                                                          # pnullHash
                                                      )
                                                      (pcon PNoPair)
                                                  )
                                                  recBranch
                                              _ -> recBranch
                                      )
                                      (pcon PNoPair)
                                , -- Fork { skip, neighbor }
                                  pnonEmpty (pconstrFields (pat 0 afterSkip)) $ \nibbleData afterNibble ->
                                    pnonEmpty afterNibble $ \prefixData afterPrefix ->
                                      plet (pasInt # nibbleData) $ \otherNibble ->
                                        plet (pasByteStr # prefixData) $ \otherPrefix ->
                                          plet (pasByteStr # pat 0 afterPrefix) $ \otherRoot ->
                                            pif
                                              ( 0 #<= otherNibble
                                                  #&& otherNibble #< 16
                                                  #&& otherNibble #/= nibble
                                                  #&& plengthBS # otherRoot #== 32
                                                  #&& pforkPrefixOk bodd bq otherPrefix
                                              )
                                              ( let recFork = belowPair $ \pr su -> psparse16Pair # nibble # pforce skipped # otherNibble # pcombine otherPrefix otherRoot # pr # su
                                                    termInsertFork newVH =
                                                      plet (pforce skipped) $ \prefix ->
                                                        pcon $
                                                          PSomePair
                                                            (pblake2b_256 # (prefix <> (pconsByte # otherNibble # otherPrefix) <> otherRoot))
                                                            ( pcombine prefix $
                                                                psparse16
                                                                  # nibble
                                                                  # pcombine nextPathSuffix newVH
                                                                  # otherNibble
                                                                  # pcombine otherPrefix otherRoot
                                                            )
                                                 in case mode of
                                                      PairInsert newVH ->
                                                        pif (pisEmpty rest) (termInsertFork newVH) recFork
                                                      PairDelete oldVH _ ->
                                                        pif
                                                          (pisEmpty rest)
                                                          ( plet (pforce skipped) $ \prefix ->
                                                              pcon $
                                                                PSomePair
                                                                  ( pcombine prefix $
                                                                      psparse16
                                                                        # nibble
                                                                        # pcombine nextPathSuffix oldVH
                                                                        # otherNibble
                                                                        # pcombine otherPrefix otherRoot
                                                                  )
                                                                  (pblake2b_256 # (prefix <> (pconsByte # otherNibble # otherPrefix) <> otherRoot))
                                                          )
                                                          recFork
                                                      PairUpdate _ _ -> recFork
                                                      PairInsertOrUpdate wasPresent _ newVH ->
                                                        pif (pisEmpty rest #&& pinvert wasPresent) (termInsertFork newVH) recFork
                                              )
                                              (pcon PNoPair)
                                , -- Leaf { skip, key, value }
                                  pnonEmpty afterSkip $ \keyData afterKey ->
                                    plet (pasByteStr # keyData) $ \key ->
                                      plet (pasByteStr # pat 0 afterKey) $ \value ->
                                        pif
                                          (plengthBS # key #== 32 #&& plengthBS # value #== 32)
                                          ( plet (pnibbleAt key bodd bq) $ \otherNibble ->
                                              pif
                                                (otherNibble #/= nibble)
                                                ( let otherHash = pcombine (pif bodd (psuffixEven key (bq + 1)) (psuffixOdd key bq)) value
                                                      recLeaf = belowPair $ \pr su -> psparse16Pair # nibble # pforce skipped # otherNibble # otherHash # pr # su
                                                      termInsertLeaf newVH =
                                                        pif
                                                          (pnibblesAgreeCursor path key skip odd q bodd bq)
                                                          ( pcon $
                                                              PSomePair
                                                                (pcombine (psuffix key odd q) value)
                                                                ( pcombine (pforce skipped) $
                                                                    psparse16 # nibble # pcombine nextPathSuffix newVH # otherNibble # otherHash
                                                                )
                                                          )
                                                          (pcon PNoPair)
                                                   in case mode of
                                                        PairInsert newVH ->
                                                          pif (pisEmpty rest) (termInsertLeaf newVH) recLeaf
                                                        PairDelete oldVH _ ->
                                                          pif
                                                            (pisEmpty rest)
                                                            ( pif
                                                                (pnibblesAgreeCursor path key skip odd q bodd bq)
                                                                ( pcon $
                                                                    PSomePair
                                                                      ( pcombine (pforce skipped) $
                                                                          psparse16 # nibble # pcombine nextPathSuffix oldVH # otherNibble # otherHash
                                                                      )
                                                                      (pcombine (psuffix key odd q) value)
                                                                )
                                                                (pcon PNoPair)
                                                            )
                                                            recLeaf
                                                        PairUpdate _ _ -> recLeaf
                                                        PairInsertOrUpdate wasPresent _ newVH ->
                                                          pif (pisEmpty rest #&& pinvert wasPresent) (termInsertLeaf newVH) recLeaf
                                                )
                                                (pcon PNoPair)
                                          )
                                          (pcon PNoPair)
                                ]
                      )
                      (pcon PNoPair)
               in pif
                    (skip #== 0)
                    (stepAt # pdelay mempty # odd # q)
                    ( pif
                        (0 #< skip)
                        ( plet (pif odd (q + q + 1) (q + q) + skip) $ \cursor ->
                            stepAt # pdelay (pnibbles # path # odd # q # skip) # (pmod # cursor # 2 #== 1) # (pquot # cursor # 2)
                        )
                        (pcon PNoPair)
                    )

pwalkInsertPair :: Term s (PByteString :--> PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> POptPair)
pwalkInsertPair = phoistAcyclic $ plam $ \path newVH -> pwalkPair (PairInsert newVH) path

pwalkUpdatePair :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> POptPair)
pwalkUpdatePair = phoistAcyclic $ plam $ \path oldVH newVH -> pwalkPair (PairUpdate oldVH newVH) path

pwalkDeletePair :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> POptPair)
pwalkDeletePair = phoistAcyclic $ plam $ \path oldVH opening -> pwalkPair (PairDelete oldVH opening) path

pwalkInsertOrUpdatePair ::
  Term s (PBool :--> PByteString :--> PByteString :--> PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> POptPair)
pwalkInsertOrUpdatePair = phoistAcyclic $ plam $ \wasPresent path oldVH newVH ->
  pwalkPair (PairInsertOrUpdate wasPresent oldVH newVH) path

{- | Unhoisted runtime-dispatched insert/update/delete paired-fold walk with
zero runtime 'pfix' allocation on empty proofs, 3-argument recursion on
non-empty proofs, zero @equalsInteger@ mode checks, and nested @pisEmpty rest@
checks (no @#&&@ overhead on non-terminal steps). Callers wrap once in a local
@plet@ inside their continue branch so cancel paths pay 0 extra top-level hoists.
-}
pwalkMutatePair ::
  Term s PBool ->
  Term s PBool ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s POptPair
pwalkMutatePair isInsert isDelete path oldVH newVH opening steps =
  let onNil sufTerm =
        pif
          isInsert
          (pcon $ PSomePair pnullHash (pcombine sufTerm newVH))
          ( pif
              isDelete
              (pcon $ PSomePair (pcombine sufTerm oldVH) pnullHash)
              (plet sufTerm $ \suf -> pcon $ PSomePair (pcombine suf oldVH) (pcombine suf newVH))
          )
   in pcaseList steps (onNil (psuffixEven path 0)) $ \_ _ ->
        ( pfix $ \self -> plam $ \odd q xs ->
            pcaseList xs (onNil (psuffix path odd q)) $ \step rest ->
              pconstr step $ \tag fields ->
                pnonEmpty fields $ \skipData afterSkip ->
                  plet (pasInt # skipData) $ \skip ->
                    let stepAt = plam $ \skipped bodd bq ->
                          pif
                            (bq #< 32)
                            ( plet (pnibbleAt path bodd bq) $ \nibble ->
                                let nextPathSuffix = pif bodd (psuffixEven path (bq + 1)) (psuffixOdd path bq)
                                    belowPair f =
                                      pmatch
                                        ( pif
                                            bodd
                                            (self # pconstant False # (bq + 1) # rest)
                                            (self # pconstant True # bq # rest)
                                        )
                                        (\case PNoPair -> pcon PNoPair; PSomePair pr su -> f pr su)
                                 in pcaseInt
                                      tag
                                      [ -- Branch { skip, neighbors }
                                        plet (pasByteStr # pat 0 afterSkip) $ \neighbors ->
                                          pif
                                            (plengthBS # neighbors #== 128)
                                            ( pif
                                                (pisEmpty rest)
                                                ( pif
                                                    isDelete
                                                    ( pif
                                                        (pterminalBranchKeepsTwoChildren # neighbors # opening)
                                                        ( pbranchPair
                                                            # nibble
                                                            # pforce skipped
                                                            # neighbors
                                                            # pcombine nextPathSuffix oldVH
                                                            # pnullHash
                                                        )
                                                        (pcon PNoPair)
                                                    )
                                                    ( pmatch (onNil nextPathSuffix) $ \case
                                                        PNoPair -> pcon PNoPair
                                                        PSomePair pr su -> pbranchPair # nibble # pforce skipped # neighbors # pr # su
                                                    )
                                                )
                                                (belowPair $ \pr su -> pbranchPair # nibble # pforce skipped # neighbors # pr # su)
                                            )
                                            (pcon PNoPair)
                                      , -- Fork { skip, neighbor }
                                        pnonEmpty (pconstrFields (pat 0 afterSkip)) $ \nibbleData afterNibble ->
                                          pnonEmpty afterNibble $ \prefixData afterPrefix ->
                                            plet (pasInt # nibbleData) $ \otherNibble ->
                                              plet (pasByteStr # prefixData) $ \otherPrefix ->
                                                plet (pasByteStr # pat 0 afterPrefix) $ \otherRoot ->
                                                  pif
                                                    ( 0 #<= otherNibble
                                                        #&& otherNibble #< 16
                                                        #&& otherNibble #/= nibble
                                                        #&& plengthBS # otherRoot #== 32
                                                        #&& pforkPrefixOk bodd bq otherPrefix
                                                    )
                                                    ( pif
                                                        (pisEmpty rest)
                                                        ( pif
                                                            (isInsert #|| isDelete)
                                                            ( plet (pforce skipped) $ \prefix ->
                                                                plet (pblake2b_256 # (prefix <> (pconsByte # otherNibble # otherPrefix) <> otherRoot)) $ \collapsed ->
                                                                  plet
                                                                    ( pcombine prefix $
                                                                        psparse16
                                                                          # nibble
                                                                          # pcombine nextPathSuffix (pif isInsert newVH oldVH)
                                                                          # otherNibble
                                                                          # pcombine otherPrefix otherRoot
                                                                    )
                                                                    $ \expanded ->
                                                                      pif isInsert (pcon $ PSomePair collapsed expanded) (pcon $ PSomePair expanded collapsed)
                                                            )
                                                            ( plet nextPathSuffix $ \suf ->
                                                                psparse16Pair # nibble # pforce skipped # otherNibble # pcombine otherPrefix otherRoot # pcombine suf oldVH # pcombine suf newVH
                                                            )
                                                        )
                                                        (belowPair $ \pr su -> psparse16Pair # nibble # pforce skipped # otherNibble # pcombine otherPrefix otherRoot # pr # su)
                                                    )
                                                    (pcon PNoPair)
                                      , -- Leaf { skip, key, value }
                                        pnonEmpty afterSkip $ \keyData afterKey ->
                                          plet (pasByteStr # keyData) $ \key ->
                                            plet (pasByteStr # pat 0 afterKey) $ \value ->
                                              pif
                                                (plengthBS # key #== 32 #&& plengthBS # value #== 32)
                                                ( plet (pnibbleAt key bodd bq) $ \otherNibble ->
                                                    pif
                                                      (otherNibble #/= nibble)
                                                      ( let otherHash = pcombine (pif bodd (psuffixEven key (bq + 1)) (psuffixOdd key bq)) value
                                                         in pif
                                                              (pisEmpty rest)
                                                              ( pif
                                                                  (isInsert #|| isDelete)
                                                                  ( pif
                                                                      (pnibblesAgreeCursor path key skip odd q bodd bq)
                                                                      ( plet (pcombine (psuffix key odd q) value) $ \collapsed ->
                                                                          plet
                                                                            ( pcombine (pforce skipped) $
                                                                                psparse16 # nibble # pcombine nextPathSuffix (pif isInsert newVH oldVH) # otherNibble # otherHash
                                                                            )
                                                                            $ \expanded ->
                                                                              pif isInsert (pcon $ PSomePair collapsed expanded) (pcon $ PSomePair expanded collapsed)
                                                                      )
                                                                      (pcon PNoPair)
                                                                  )
                                                                  ( plet nextPathSuffix $ \suf ->
                                                                      psparse16Pair # nibble # pforce skipped # otherNibble # otherHash # pcombine suf oldVH # pcombine suf newVH
                                                                  )
                                                              )
                                                              (belowPair $ \pr su -> psparse16Pair # nibble # pforce skipped # otherNibble # otherHash # pr # su)
                                                      )
                                                      (pcon PNoPair)
                                                )
                                                (pcon PNoPair)
                                      ]
                            )
                            (pcon PNoPair)
                     in pif
                          (skip #== 0)
                          (stepAt # pdelay mempty # odd # q)
                          ( pif
                              (0 #< skip)
                              ( plet (pif odd (q + q + 1) (q + q) + skip) $ \cursor ->
                                  stepAt # pdelay (pnibbles # path # odd # q # skip) # (pmod # cursor # 2 #== 1) # (pquot # cursor # 2)
                              )
                              (pcon PNoPair)
                          )
        )
          # pconstant False
          # 0
          # steps

pmatchPredecessor :: Term s PByteString -> Term s POptPair -> Term s (PMaybe PByteString)
pmatchPredecessor target res =
  pmatch res $ \case
    PNoPair -> pcon PNothing
    PSomePair pr su -> pif (pr #== target) (pcon (PJust su)) (pcon PNothing)

{- | @mpf_proof_v1.insert_root_paired_fold(root, key, value, proof)@: translates
the empty-trie sentinel via 'plibraryRoot' and derives the insertion successor
in a single bounded traversal.
-}
pinsertRootPairedFold ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PMaybe PByteString)
pinsertRootPairedFold = phoistAcyclic $ plam $ \root key value proof ->
  plet (plibraryRoot root) $ \target ->
    pif
      (plengthBS # target #== pconstant digestByteCount)
      (pmatchPredecessor target (pwalkInsertPair # (pblake2b_256 # key) # (pblake2b_256 # value) # pconstant False # 0 # proof))
      (pcon PNothing)

{- | @mpf_proof_v1.insert_root(root, key, value, proof)@: semantically identical
to 'pinsertRootPairedFold' across every input, computed in one pass instead of
Aiken's two-pass @does_not_have@ + @do_including@.
-}
pinsertRoot ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PMaybe PByteString)
pinsertRoot = pinsertRootPairedFold

-- | @mpf_proof_v1.update_root_paired_fold(root, key, old_value, new_value, proof)@.
pupdateRootPairedFold ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PMaybe PByteString)
pupdateRootPairedFold = phoistAcyclic $ plam $ \root key oldVal newVal proof ->
  pif
    (plengthBS # root #== pconstant digestByteCount)
    ( pmatchPredecessor
        root
        (pwalkUpdatePair # (pblake2b_256 # key) # (pblake2b_256 # oldVal) # (pblake2b_256 # newVal) # pconstant False # 0 # proof)
    )
    (pcon PNothing)

-- | @mpf_proof_v1.delete_root_paired_fold(root, key, value, proof, opening)@.
pdeleteRootPairedFold ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PByteString :--> PMaybe PByteString)
pdeleteRootPairedFold = phoistAcyclic $ plam $ \root key value proof opening ->
  pif
    (plengthBS # root #== pconstant digestByteCount)
    ( pmatchPredecessor
        root
        (pwalkDeletePair # (pblake2b_256 # key) # (pblake2b_256 # value) # opening # pconstant False # 0 # proof)
    )
    (pcon PNothing)

{- | Runtime-dispatched insert/update paired-fold mutation:
when @wasPresent == True@, identical to 'pupdateRootPairedFold'; when
@wasPresent == False@, identical to 'pinsertRootPairedFold' (ignoring and not
hashing @oldVal@).
-}
pinsertOrUpdateRootPairedFold ::
  Term s (PBool :--> PByteString :--> PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PMaybe PByteString)
pinsertOrUpdateRootPairedFold = phoistAcyclic $ plam $ \wasPresent root key oldVal newVal proof ->
  plet (pif wasPresent root (plibraryRoot root)) $ \target ->
    pif
      (plengthBS # target #== pconstant digestByteCount)
      ( pmatchPredecessor
          target
          ( pwalkInsertOrUpdatePair
              # wasPresent
              # (pblake2b_256 # key)
              # pif wasPresent (pblake2b_256 # oldVal) mempty
              # (pblake2b_256 # newVal)
              # pconstant False
              # 0
              # proof
          )
      )
      (pcon PNothing)
