{- | The Merkle Patricia Forestry proof walk of
@onchain/aiken/lib/midgard/mpf-proof-v1.ak@, shared by the ports of @phas@,
@pexcludes@ and @mpf_chunked_verify@.

The Aiken build casts the proof, checks that every step is well formed and
then folds it into a root: three passes. The walk here is one pass. A step is
read once, its checks run as it is read, and a step that fails one fails the
script, which is what a @False@ from @has@ or @does_not_have@ does to the
Aiken validators.

The cursor into the 64-nibble path is kept as a byte index and a parity
instead of one integer, so a nibble is one @indexByteString@ and one division
and the usual step, which skips nothing, does no cursor arithmetic beyond one
addition every second step.
-}
module Midgard.Lib.Mpf (
  Collapse (..),
  pwalk,
  pwithdrawOnly,
  pcombine,
  psuffix,
  pnullHash,
  pnullHash2,
  pnullHash4,
  pnullHash8,
  plibraryRoot,
  emptyMerkleTreeRoot,
  pnibbleAt,
  psuffixEven,
  psuffixOdd,
  pnibbles,
  PBits (..),
  pbits,
  pside,
  pmerkle16,
  pmerkle16Bits,
  psparse16,
) where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Context (pscriptContext)
import Midgard.Lib.Data (pat, pcaseInt, pcaseList, pconsByte, pconstr, pconstrFields, pguard, pisEmpty, pnonEmpty)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusTx.Builtins qualified as Builtins

-- Profile constants -------------------------------------------------------------

{- | @env.empty_merkle_tree_root@: @blake2b_256("")@, the root Midgard commits
for an empty trie. The same in every profile under @onchain/aiken/env@.
-}
emptyMerkleTreeRoot :: ByteString
emptyMerkleTreeRoot =
  BS.pack
    [ 0x0e, 0x57, 0x51, 0xc0, 0x26, 0xe5, 0x43, 0xb2, 0xe8, 0xab, 0x2e, 0xb0, 0x60, 0x99, 0xda, 0xa1
    , 0xd1, 0xe5, 0xdf, 0x47, 0x77, 0x8f, 0x77, 0x87, 0xfa, 0xab, 0x45, 0xcd, 0xf1, 0x2f, 0xe3, 0xa8
    ]

{- | The transaction's fields and the redeemer, for the withdraw handler. Every
other purpose fails, as the Aiken validators' @else@ does.
-}
pwithdrawOnly ::
  Term s PData ->
  (Term s (PBuiltinList PData) -> Term s PData -> Term s PUnit) ->
  Term s PUnit
pwithdrawOnly ctx k =
  pscriptContext ctx $ \txFields redeemer purpose _ ->
    pcaseInt purpose [perror, perror, k txFields redeemer]

-- Hashing -----------------------------------------------------------------------

-- | @helpers.combine@.
pcombine :: Term s PByteString -> Term s PByteString -> Term s PByteString
pcombine left right = pblake2b_256 # (left <> right)

combineBytes :: ByteString -> ByteString -> ByteString
combineBytes left right =
  Builtins.fromBuiltin (Builtins.blake2b_256 (Builtins.toBuiltin (left <> right)))

nullHash, nullHash2, nullHash4, nullHash8 :: ByteString
nullHash = BS.replicate 32 0
nullHash2 = combineBytes nullHash nullHash
nullHash4 = combineBytes nullHash2 nullHash2
nullHash8 = combineBytes nullHash4 nullHash4

-- | @merkling.null_hash@, the root of the library's empty trie.
pnullHash :: Term s PByteString
pnullHash = phoistAcyclic $ pconstant nullHash

pnullHash2, pnullHash4, pnullHash8 :: Term s PByteString
pnullHash2 = phoistAcyclic $ pconstant nullHash2
pnullHash4 = phoistAcyclic $ pconstant nullHash4
pnullHash8 = phoistAcyclic $ pconstant nullHash8

{- | @mpf_proof_v1.library_root@: the committed empty-trie sentinel names the
library's empty trie.
-}
plibraryRoot :: Term s PByteString -> Term s PByteString
plibraryRoot root = pif (root #== pconstant emptyMerkleTreeRoot) pnullHash root

-- Bytes and nibbles ---------------------------------------------------------------

{- | @helpers.nibble@ at cursor @2 * q + 1@ when @odd@, else at @2 * q@. A
cursor past the last byte fails.
-}
pnibbleAt :: Term s PByteString -> Term s PBool -> Term s PInteger -> Term s PInteger
pnibbleAt bytes odd q = pif odd (pmod # pbyteAt bytes q # 16) (pquot # pbyteAt bytes q # 16)

-- | @helpers.suffix@ at the even cursor @2 * q@.
psuffixEven :: Term s PByteString -> Term s PInteger -> Term s PByteString
psuffixEven bytes q = pconsByte # 0xff # (psliceBS # q # 32 # bytes)

-- | @helpers.suffix@ at the odd cursor @2 * q + 1@.
psuffixOdd :: Term s PByteString -> Term s PInteger -> Term s PByteString
psuffixOdd bytes q =
  pconsByte # 0x10 # (pconsByte # (pmod # pbyteAt bytes q # 16) # (psliceBS # (q + 1) # 32 # bytes))

-- | @helpers.suffix@ of a string of at most 32 bytes.
psuffix :: Term s PByteString -> Term s PBool -> Term s PInteger -> Term s PByteString
psuffix bytes odd q = pif odd (psuffixOdd bytes q) (psuffixEven bytes q)

{- | @helpers.nibbles@: the given number of nibbles from a cursor on, one byte
each. A count that runs past the last byte fails.
-}
pnibbles :: Term s (PByteString :--> PBool :--> PInteger :--> PInteger :--> PByteString)
pnibbles = phoistAcyclic $ pfix $ \self -> plam $ \bytes odd q count ->
  pif
    (count #== 0)
    mempty
    ( pconsByte
        # pnibbleAt bytes odd q
        # ( pif
            odd
            (self # bytes # pconstant False # (q + 1) # (count - 1))
            (self # bytes # pconstant True # q # (count - 1))
        )
    )

-- The sixteen-slot merkle tree of a branch node -------------------------------------

-- | The bits of a nibble, lowest first.
data PBits (s :: S) = PBits (Term s PBool) (Term s PBool) (Term s PBool) (Term s PBool)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PBits instance PlutusType PBits

-- | Any integer outside 0 to 15 fails.
pbits :: Term s (PInteger :--> PBits)
pbits = phoistAcyclic $ plam $ \nibble ->
  pcaseInt
    nibble
    [ pcon (PBits (bit 0) (bit 1) (bit 2) (bit 3))
    | n <- [0 .. 15 :: Int]
    , let bit i = pconstant (testBit n i)
    ]

-- | A node with its sibling: the node is the right child when its bit is set.
pside :: Term s PBool -> Term s PByteString -> Term s PByteString -> Term s PByteString
pside bit node sibling = pif bit (pcombine sibling node) (pcombine node sibling)

-- | 'pmerkle16' given already-decoded nibble bits, for paired-fold callers.
pmerkle16Bits ::
  Term s (PBits :--> PByteString :--> PByteString :--> PByteString :--> PByteString :--> PByteString :--> PByteString)
pmerkle16Bits = phoistAcyclic $ plam $ \bits node s8 s4 s2 s1 ->
  pmatch bits $ \(PBits b0 b1 b2 b3) ->
    plet (pside b0 node s1) $ \pair ->
      plet (pside b1 pair s2) $ \four ->
        plet (pside b2 four s4) $ \eight ->
          pside b3 eight s8

{- | @merkling.merkle_16@: the root of the sixteen slots from the node in slot
@nibble@ and the roots of the eight, four, two and one slots beside it.
-}
pmerkle16 ::
  Term s (PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString :--> PByteString :--> PByteString)
pmerkle16 = phoistAcyclic $ plam $ \nibble node s8 s4 s2 s1 ->
  pmatch (pbits # nibble) $ \(PBits b0 b1 b2 b3) ->
    plet (pside b0 node s1) $ \pair ->
      plet (pside b1 pair s2) $ \four ->
        plet (pside b2 four s4) $ \eight ->
          pside b3 eight s8

{- | @merkling.sparse_merkle_16@: the root of sixteen slots that are empty but
for two. It is 'pmerkle16' of the first, whose one non-empty sibling group is
the one holding the second: the group of eight when the nibbles differ in
their top bit, and so on down. Equal nibbles, and a second nibble outside 0 to
15, fail.
-}
psparse16 :: Term s (PInteger :--> PByteString :--> PInteger :--> PByteString :--> PByteString)
psparse16 = phoistAcyclic $ plam $ \nibble node otherNibble other ->
  pmatch (pbits # nibble) $ \(PBits m0 m1 m2 m3) ->
    pmatch (pbits # otherNibble) $ \(PBits b0 b1 b2 b3) ->
      plet (pmerkle16 # nibble # node) $ \root ->
        let differ m b = pif m (pif b (pconstant False) (pconstant True)) b
            pair = pside b0 other pnullHash
            four k = plet pair $ \p -> k (pside b1 p pnullHash2)
            eight k = four $ \f -> plet f $ \f' -> k (pside b2 f' pnullHash4)
         in pif (differ m3 b3) (eight $ \e -> root # e # pnullHash4 # pnullHash2 # pnullHash) $
              pif (differ m2 b2) (four $ \f -> root # pnullHash8 # f # pnullHash2 # pnullHash) $
                pif (differ m1 b1) (root # pnullHash8 # pnullHash4 # pair # pnullHash) $
                  pif (differ m0 b0) (root # pnullHash8 # pnullHash4 # pnullHash2 # other) perror

-- The walk ----------------------------------------------------------------------

{- | Whether a @Fork@ or @Leaf@ step with nothing after it collapses into its
neighbour, as the last step of a non-membership proof does
(@mpf_proof_v1.do_excluding@): never for membership, always for non-membership,
or on a condition found at run time.
-}
data Collapse (s :: S)
  = Never
  | Always
  | When (Term s PBool)

{- | The root a proof reconstructs from a cursor on: @do_including@ or
@do_excluding@ of @mpf_proof_v1@ with the checks of
@membership_proof_is_well_formed@ and @non_membership_proof_is_well_formed@.
@end@ gives the root under the last step from the cursor after it.

The arguments of the result are the cursor's parity, its byte index and the
steps.
-}
pwalk ::
  Collapse s ->
  Term s PByteString ->
  (Term s PBool -> Term s PInteger -> Term s PByteString) ->
  Term s (PBool :--> PInteger :--> PBuiltinList PData :--> PByteString)
pwalk collapse path end = pfix $ \self -> plam $ \odd q steps ->
  pcaseList steps (end odd q) $ \step rest ->
    pconstr step $ \tag fields ->
      pnonEmpty fields $ \skipData afterSkip ->
        plet (pasInt # skipData) $ \skip ->
          let collapsing collapsed kept = case collapse of
                Never -> kept
                Always -> pif (pisEmpty rest) collapsed kept
                When condition -> pif (pif condition (pisEmpty rest) (pconstant False)) collapsed kept
              -- The step's node from the nibbles it skips, which only a kept
              -- node hashes, and the position of the nibble it branches on.
              -- Reading that nibble fails past the path's end, which is
              -- @cursor + 1 + skip <= 64@.
              node = plam $ \skipped bodd bq ->
                plet (pnibbleAt path bodd bq) $ \nibble ->
                  let prefix = pforce skipped
                      below = pif bodd (self # pconstant False # (bq + 1) # rest) (self # pconstant True # bq # rest)
                   in pcaseInt
                        tag
                        [ -- Branch { skip, neighbors }
                          plet (pasByteStr # pat 0 afterSkip) $ \neighbors ->
                            pguard (plengthBS # neighbors #== 128) $
                              pcombine prefix $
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
                                    plet (plengthBS # otherPrefix) $ \prefixLength ->
                                      pguard (plengthBS # otherRoot #== 32) $
                                        -- The neighbour's own branching nibble fits
                                        -- after its prefix, and the prefix is nibbles.
                                        pguard
                                          ( pif
                                              (prefixLength #== 0)
                                              (pif bodd (bq #< 31) (pconstant True))
                                              ( pif
                                                  (bq + bq + prefixLength #< pif bodd 62 63)
                                                  (pandBS # ptruncation # otherPrefix # (preplicateByte prefixLength 0x0f) #== otherPrefix)
                                                  (pconstant False)
                                              )
                                          )
                                          $ collapsing
                                            ( pguard (0 #<= otherNibble) $
                                                pguard (otherNibble #< 16) $
                                                  pif (otherNibble #== nibble) perror $
                                                    pblake2b_256 # (prefix <> pconsByte # otherNibble # otherPrefix <> otherRoot)
                                            )
                                            (pcombine prefix (psparse16 # nibble # below # otherNibble # pcombine otherPrefix otherRoot))
                        , -- Leaf { skip, key, value }
                          pnonEmpty afterSkip $ \keyData afterKey ->
                            plet (pasByteStr # keyData) $ \key ->
                              plet (pasByteStr # pat 0 afterKey) $ \value ->
                                pguard (plengthBS # key #== 32) $
                                  pguard (plengthBS # value #== 32) $
                                    plet (pnibbleAt key bodd bq) $ \otherNibble ->
                                      collapsing
                                        ( pif (otherNibble #== nibble) perror $
                                            -- The leaf shares the nibbles the step skips
                                            -- (@nibbles_agree@): an odd end on either side
                                            -- by its nibble, the bytes between as one slice.
                                            pguard
                                              ( pif (skip #== 0) (pconstant True) $
                                                  plet (pif odd (q + 1) q) $ \from ->
                                                    pif
                                                      (pif odd (pmod # pbyteAt path q # 16 #== pmod # pbyteAt key q # 16) (pconstant True))
                                                      ( pif
                                                          (pif bodd (pquot # pbyteAt path bq # 16 #== pquot # pbyteAt key bq # 16) (pconstant True))
                                                          (psliceBS # from # (bq - from) # path #== psliceBS # from # (bq - from) # key)
                                                          (pconstant False)
                                                      )
                                                      (pconstant False)
                                              )
                                              $ pcombine (psuffix key odd q) value
                                        )
                                        ( pcombine prefix $
                                            psparse16
                                              # nibble
                                              # below
                                              # otherNibble
                                              # pcombine (pif bodd (psuffixEven key (bq + 1)) (psuffixOdd key bq)) value
                                        )
                        ]
           in plet node $ \at ->
                pif
                  (skip #== 0)
                  (at # pdelay mempty # odd # q)
                  ( pguard (0 #< skip) $
                      plet (pif odd (q + q + 1) (q + q) + skip) $ \cursor ->
                        at # pdelay (pnibbles # path # odd # q # skip) # (pmod # cursor # 2 #== 1) # (pquot # cursor # 2)
                  )

preplicateByte :: Term s PInteger -> Term s PInteger -> Term s PByteString
preplicateByte count byte = punsafeBuiltin PLC.ReplicateByte # count # byte
