{- | Resumable multi-hop DAG folding and exact $F_{p^{12}}$ pairing fallback for
@bls12_381_finalVerify@ (tag 70, arm 37, group 16,
@fraud_proofs/validation_trace/cek_core_staged_bls_final_loop.main@).

Supports arbitrary @BlsMillerLoopValue@ DAGs (e.g. repeated squarings with
millions of virtual leaves) and arbitrary distinct pairing counts (> 20 leaves)
strictly within Cardano L1 ExUnits while keeping the direct @<= 20@-leaf
group-8 pipeline unchanged:

* **Phase 0 (DAG fold, @hop = Constr 0 [expansions]@):** Expands 1..16
  @BlsMultiplyExpression@ nodes per hop in a strictly ascending frontier
  @[(hash32, coeff)]@ with coefficients reduced mod @r@ (dropping 0s). Settles
  immediately if @frontier@ cancels to @[]@ (requiring @res == True@).
* **Phase 1a (Native finish, @hop = Constr 1 [leaves]@):** For @len(frontier)
  <= 20@, authenticates every leaf hash, scales each G1 point by @coeff@, and
  settles in one hop using native @bls12_381_millerLoop@ \/ @mulMlResult@ \/
  @finalVerify@.
* **Phase 1b ($F_{p^{12}}$ Miller loop, 7 sub-stages per finite leaf):**
  @hop = Constr 2 [g1, g2, y1, y20, y21]@ pops 1 leaf, authenticates its hash
  and subgroup membership via @g1_uncompress@ \/ @g2_uncompress@, scales G1 by
  @coeff@, verifies affine y-coordinates & lexicographic signs, and runs Chunk 0
  (@step 1, 2, 3@ = 6 doublings + 3 additions), emitting
  @Constr 1 [tail, fp12Acc, Some (1, tProj6, fMid12, x1, y1, x20, x21, y20, y21)]@
  (infinity leaves finish immediately in 1 hop). Six @hop = Constr 4 []@ hops
  (@sub = 1..6@: @9+add@, @11@, @11@, @10+add@, @8@, @8+conj+mul@) finish the
  leaf and multiply into @fp12Acc@, keeping every hop @< 6.5M MEM@ and @< 4B CPU@.
* **Phase 2 ($F_{p^{12}}$ Final Exponentiation, @hop = Constr 3 []@):** Runs the
  easy part and the Hayashida–Hayasaka–Teruya hard part across 11 stages (0..10;
  splitting each @powX@ into 31+32 Granger–Scott cyclotomic squarings so every
  hop stays well under 6B CPU and 6M MEM), settling on stage 10 by verifying
  @(final == 1) == res@.
-}
module Midgard.Lib.Cek.Staged.BlsFinal (
  -- * Constants
  blsGroupOrder,

  -- * $F_{p^2}$ / $F_{p^6}$ / $F_{p^{12}}$ tower types & pairing kernels
  PFp2 (..),
  PFp6 (..),
  PFp12 (..),
  pfp12One,
  pfp12Mul,
  pfp12IsOne,
  pfp12ToList,
  pfp12FromList,
  pmillerLoopFp12,
  pfp12FinalExpAll,

  -- * Resumable loop advancer
  padvanceBlsFinal,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (ppostReturnBuiltin)
import Midgard.Lib.Cek.Bls (fieldPrime)
import Midgard.Lib.Cek.Builtin.Bls (
  PG1Element,
  PMlResult,
  pfinalVerify,
  pg1Compress,
  pg1ConstantRoot,
  pg1Neg,
  pg1ScalarMul,
  pg1Uncompress,
  pg2ConstantRoot,
  pg2Uncompress,
  pmillerLoop,
  pmulMlResult,
 )
import Midgard.Lib.Cek.Builtin.Scalar (pblsCompressedCoordinate)
import Midgard.Lib.Cek.Constant (booleanType)
import Midgard.Lib.Cek.Proof (
  emptySequenceRoot,
  phashBlsMillerLoopExpression,
  phashBlsMillerLoopValue,
  phashBlsMultiplyExpression,
  psequenceNode,
 )
import Midgard.Lib.CekData (emptyDataListRoot)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Builtin.Integer (pexpModInteger)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I, List))
import PlutusTx.Builtins qualified as Builtins

-- BLS12-381 & CEK constants ----------------------------------------------------

-- | Prime subgroup order @r@ of BLS12-381 G1/G2/GT.
blsGroupOrder :: Integer
blsGroupOrder = 0x73eda753299d7d483339d80809a1d80553bda402fffe5bfeffffffff00000001

blsBeta, g1_1_0, g1_1_1, g1_3_c, g1_5_0, g1_5_1 :: Integer
blsBeta = 0x5f19672fdf76ce51ba69c6076a0f77eaddb3a93be6f89688de17d813620a00022e01fffffffefffe
g1_1_0 = 0x1904d3bf02bb0667c231beb4202c0d1f0fd603fd3cbd5f4f7b2443d784bab9c4f67ea53d63e7813d8d0775ed92235fb8
g1_1_1 = 0xfc3e2b36c4e03288e9e902231f9fb854a14787b6c7b36fec0c8ec971f63c5f282d5ac14d6c7ec22cf78a126ddc4af3
g1_3_c = 0x6af0e0437ff400b6831e36d6bd17ffe48395dabc2d3435e77f76e17009241c5ee67992f72ec05f4c81084fbede3cc09
g1_5_0 = 0x5b2cfd9013a5fd8df47fa6b48b1e045f39816240c0b8fee8beadf4d8e9c0566c63a3e6e257f87329b18fae980078116
g1_5_1 = 0x144e4211384586c16bd3ad4afa99cc9170df3560e77982d0db45f3536814f0bd5871c1908bd478cd1ee605167ff82995

finalVerifyCpu, finalVerifyMem :: Integer
finalVerifyCpu = 333849714
finalVerifyMem = 1

g1Infinity, g2Infinity :: ByteString
g1Infinity = BS.cons 0xc0 (BS.replicate 47 0)
g2Infinity = BS.cons 0xc0 (BS.replicate 95 0)

pnoneD :: Term s PData
pnoneD = pconstant (Constr 1 [])

pfp12OneD :: Term s PData
pfp12OneD = pconstant (List (I 1 : replicate 11 (I 0)))

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

boolTypeRoot :: ByteString
boolTypeRoot = blake ("MidgardCekBlobChunkV1\x43" <> booleanType)

boolSummaryRoot :: Word8 -> ByteString
boolSummaryRoot tag =
  blake ("MidgardCekDataNodeV1\x86\x00" <> BS.singleton tag <> "\x00\x58\x20" <> emptyDataListRoot <> "\x03\x04")

falseSummaryRoot, trueSummaryRoot :: ByteString
falseSummaryRoot = boolSummaryRoot 0
trueSummaryRoot = boolSummaryRoot 1

boolValueRoot :: ByteString -> ByteString
boolValueRoot nodeRoot =
  blake
    ( "MidgardCekValueNodeV1\x86\x00\x58\x20"
        <> boolTypeRoot
        <> "\x58\x20"
        <> nodeRoot
        <> "\x03\x58\x20"
        <> nodeRoot
        <> "\x01"
    )

falseValueRoot, trueValueRoot :: ByteString
falseValueRoot = boolValueRoot falseSummaryRoot
trueValueRoot = boolValueRoot trueSummaryRoot

-- SOP data types ---------------------------------------------------------------

data PFp2 (s :: S) = PFp2 (Term s PInteger) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PFp2 instance PlutusType PFp2

data PFp6 (s :: S) = PFp6 (Term s PFp2) (Term s PFp2) (Term s PFp2)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PFp6 instance PlutusType PFp6

data PFp12 (s :: S) = PFp12 (Term s PFp6) (Term s PFp6)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PFp12 instance PlutusType PFp12

data PG2Proj (s :: S) = PG2Proj (Term s PFp2) (Term s PFp2) (Term s PFp2)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PG2Proj instance PlutusType PG2Proj

data PLineRes (s :: S) = PLineRes (Term s PG2Proj) (Term s PFp2) (Term s PFp2) (Term s PFp2)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PLineRes instance PlutusType PLineRes

data PMillerAcc (s :: S) = PMillerAcc (Term s PG2Proj) (Term s PFp12)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PMillerAcc instance PlutusType PMillerAcc

data PFrontier (s :: S)
  = PNilF
  | PConsF (Term s PByteString) (Term s PInteger) (Term s PFrontier)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PFrontier instance PlutusType PFrontier

-- Fp & Fp2 tower arithmetic (lazy reduction) -----------------------------------

p :: Term s PInteger
p = phoistAcyclic (pconstant fieldPrime)

m :: Term s PInteger -> Term s PInteger
m x = pmod # x # p

negP :: Term s PInteger -> Term s PInteger
negP x = pif (x #== 0) 0 (p - x)

pfp2AddU :: Term s (PFp2 :--> PFp2 :--> PFp2)
pfp2AddU = phoistAcyclic $ plam $ \a b ->
  pmatch a $ \(PFp2 a0 a1) ->
    pmatch b $ \(PFp2 b0 b1) ->
      pcon (PFp2 (a0 + b0) (a1 + b1))

pfp2SubU :: Term s (PFp2 :--> PFp2 :--> PFp2)
pfp2SubU = phoistAcyclic $ plam $ \a b ->
  pmatch a $ \(PFp2 a0 a1) ->
    pmatch b $ \(PFp2 b0 b1) ->
      pcon (PFp2 (a0 - b0) (a1 - b1))

pfp2XiU :: Term s (PFp2 :--> PFp2)
pfp2XiU = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp2 a0 a1) ->
    pcon (PFp2 (a0 - a1) (a0 + a1))

pfp2MulU :: Term s (PFp2 :--> PFp2 :--> PFp2)
pfp2MulU = phoistAcyclic $ plam $ \a b ->
  pmatch a $ \(PFp2 a0 a1) ->
    pmatch b $ \(PFp2 b0 b1) ->
      plet (a0 * b0) $ \aa ->
        plet (a1 * b1) $ \bb ->
          pcon (PFp2 (aa - bb) ((a0 + a1) * (b0 + b1) - aa - bb))

pfp2SqrU :: Term s (PFp2 :--> PFp2)
pfp2SqrU = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp2 a0 a1) ->
    pcon (PFp2 ((a0 + a1) * (a0 - a1)) ((a0 + a0) * a1))

pfp2Mod :: Term s (PFp2 :--> PFp2)
pfp2Mod = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp2 a0 a1) ->
    pcon (PFp2 (m a0) (m a1))

pfp2Neg :: Term s (PFp2 :--> PFp2)
pfp2Neg = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp2 a0 a1) ->
    pcon (PFp2 (negP a0) (negP a1))

pfp2Conj :: Term s (PFp2 :--> PFp2)
pfp2Conj = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp2 a0 a1) ->
    pcon (PFp2 a0 (negP a1))

pfp2Scale :: Term s (PInteger :--> PFp2 :--> PFp2)
pfp2Scale = phoistAcyclic $ plam $ \s a ->
  pmatch a $ \(PFp2 a0 a1) ->
    pcon (PFp2 (m (s * a0)) (m (s * a1)))

pfp2Mul :: Term s (PFp2 :--> PFp2 :--> PFp2)
pfp2Mul = phoistAcyclic $ plam $ \a b -> pfp2Mod # (pfp2MulU # a # b)

pfp2Sqr :: Term s (PFp2 :--> PFp2)
pfp2Sqr = phoistAcyclic $ plam $ \a -> pfp2Mod # (pfp2SqrU # a)

pfp2Inv :: Term s (PFp2 :--> PFp2)
pfp2Inv = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp2 a0 a1) ->
    plet (m (a0 * a0 + a1 * a1)) $ \norm ->
      pguard (norm #/= 0) $
        plet (pexpModInteger # norm # pconstant (fieldPrime - 2) # p) $ \invN ->
          pcon (PFp2 (m (a0 * invN)) (m (negate a1 * invN)))

-- Fp6 tower arithmetic ---------------------------------------------------------

pfp6AddU :: Term s (PFp6 :--> PFp6 :--> PFp6)
pfp6AddU = phoistAcyclic $ plam $ \a b ->
  pmatch a $ \(PFp6 a0 a1 a2) ->
    pmatch b $ \(PFp6 b0 b1 b2) ->
      pcon (PFp6 (pfp2AddU # a0 # b0) (pfp2AddU # a1 # b1) (pfp2AddU # a2 # b2))

pfp6SubU :: Term s (PFp6 :--> PFp6 :--> PFp6)
pfp6SubU = phoistAcyclic $ plam $ \a b ->
  pmatch a $ \(PFp6 a0 a1 a2) ->
    pmatch b $ \(PFp6 b0 b1 b2) ->
      pcon (PFp6 (pfp2SubU # a0 # b0) (pfp2SubU # a1 # b1) (pfp2SubU # a2 # b2))

pfp6MulVU :: Term s (PFp6 :--> PFp6)
pfp6MulVU = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp6 a0 a1 a2) ->
    pcon (PFp6 (pfp2XiU # a2) a0 a1)

pfp6Mod :: Term s (PFp6 :--> PFp6)
pfp6Mod = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp6 a0 a1 a2) ->
    pcon (PFp6 (pfp2Mod # a0) (pfp2Mod # a1) (pfp2Mod # a2))

pfp6Neg :: Term s (PFp6 :--> PFp6)
pfp6Neg = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp6 a0 a1 a2) ->
    pcon (PFp6 (pfp2Neg # a0) (pfp2Neg # a1) (pfp2Neg # a2))

pfp6MulU :: Term s (PFp6 :--> PFp6 :--> PFp6)
pfp6MulU = phoistAcyclic $ plam $ \a b ->
  pmatch a $ \(PFp6 a0 a1 a2) ->
    pmatch b $ \(PFp6 b0 b1 b2) ->
      plet (pfp2MulU # a0 # b0) $ \t0 ->
        plet (pfp2MulU # a1 # b1) $ \t1 ->
          plet (pfp2MulU # a2 # b2) $ \t2 ->
            plet
              ( pfp2AddU
                  # t0
                  # (pfp2XiU # (pfp2SubU # (pfp2SubU # (pfp2MulU # (pfp2AddU # a1 # a2) # (pfp2AddU # b1 # b2)) # t1) # t2))
              )
              $ \c0 ->
                plet
                  ( pfp2AddU
                      # (pfp2SubU # (pfp2SubU # (pfp2MulU # (pfp2AddU # a0 # a1) # (pfp2AddU # b0 # b1)) # t0) # t1)
                      # (pfp2XiU # t2)
                  )
                  $ \c1 ->
                    plet
                      ( pfp2AddU
                          # (pfp2SubU # (pfp2SubU # (pfp2MulU # (pfp2AddU # a0 # a2) # (pfp2AddU # b0 # b2)) # t0) # t2)
                          # t1
                      )
                      $ \c2 ->
                        pcon (PFp6 c0 c1 c2)

pfp6Mul01U :: Term s (PFp6 :--> PFp2 :--> PFp2 :--> PFp6)
pfp6Mul01U = phoistAcyclic $ plam $ \a d0 d1 ->
  pmatch a $ \(PFp6 a0 a1 a2) ->
    plet (pfp2MulU # a0 # d0) $ \t0 ->
      plet (pfp2MulU # a1 # d1) $ \t1 ->
        plet (pfp2AddU # t0 # (pfp2XiU # (pfp2MulU # a2 # d1))) $ \r0 ->
          plet (pfp2SubU # (pfp2SubU # (pfp2MulU # (pfp2AddU # a0 # a1) # (pfp2AddU # d0 # d1)) # t0) # t1) $ \r1 ->
            plet (pfp2AddU # t1 # (pfp2MulU # a2 # d0)) $ \r2 ->
              pcon (PFp6 r0 r1 r2)

pfp6Inv :: Term s (PFp6 :--> PFp6)
pfp6Inv = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp6 a0 a1 a2) ->
    plet (pfp2Mod # (pfp2SubU # (pfp2SqrU # a0) # (pfp2XiU # (pfp2MulU # a1 # a2)))) $ \t0 ->
      plet (pfp2Mod # (pfp2SubU # (pfp2XiU # (pfp2SqrU # a2)) # (pfp2MulU # a0 # a1))) $ \t1 ->
        plet (pfp2Mod # (pfp2SubU # (pfp2SqrU # a1) # (pfp2MulU # a0 # a2))) $ \t2 ->
          plet
            ( pfp2Mod
                # ( pfp2AddU
                      # (pfp2MulU # a0 # t0)
                      # (pfp2XiU # (pfp2AddU # (pfp2MulU # a2 # t1) # (pfp2MulU # a1 # t2)))
                  )
            )
            $ \denom ->
              plet (pfp2Inv # denom) $ \dInv ->
                pcon (PFp6 (pfp2Mul # t0 # dInv) (pfp2Mul # t1 # dInv) (pfp2Mul # t2 # dInv))

-- Fp12 tower arithmetic --------------------------------------------------------

pfp2Zero :: Term s PFp2
pfp2Zero = phoistAcyclic (pcon (PFp2 0 0))

pfp12One :: Term s PFp12
pfp12One = phoistAcyclic $
  pcon
    ( PFp12
        (pcon (PFp6 (pcon (PFp2 1 0)) pfp2Zero pfp2Zero))
        (pcon (PFp6 pfp2Zero pfp2Zero pfp2Zero))
    )

pfp12IsOne :: Term s (PFp12 :--> PBool)
pfp12IsOne = phoistAcyclic $ plam $ \f ->
  pmatch f $ \(PFp12 a b) ->
    pmatch a $ \(PFp6 a0 a1 a2) ->
      pmatch b $ \(PFp6 b0 b1 b2) ->
        pmatch a0 $ \(PFp2 a00 a01) ->
          pmatch a1 $ \(PFp2 a10 a11) ->
            pmatch a2 $ \(PFp2 a20 a21) ->
              pmatch b0 $ \(PFp2 b00 b01) ->
                pmatch b1 $ \(PFp2 b10 b11) ->
                  pmatch b2 $ \(PFp2 b20 b21) ->
                    a00 #== 1
                      #&& a01 #== 0
                      #&& a10 #== 0
                      #&& a11 #== 0
                      #&& a20 #== 0
                      #&& a21 #== 0
                      #&& b00 #== 0
                      #&& b01 #== 0
                      #&& b10 #== 0
                      #&& b11 #== 0
                      #&& b20 #== 0
                      #&& b21 #== 0

pfp12Conj :: Term s (PFp12 :--> PFp12)
pfp12Conj = phoistAcyclic $ plam $ \f ->
  pmatch f $ \(PFp12 a b) -> pcon (PFp12 a (pfp6Neg # b))

pfp12Mul :: Term s (PFp12 :--> PFp12 :--> PFp12)
pfp12Mul = phoistAcyclic $ plam $ \a b ->
  pmatch a $ \(PFp12 a0 a1) ->
    pmatch b $ \(PFp12 b0 b1) ->
      plet (pfp6MulU # a0 # b0) $ \t0 ->
        plet (pfp6MulU # a1 # b1) $ \t1 ->
          plet (pfp6MulU # (pfp6AddU # a0 # a1) # (pfp6AddU # b0 # b1)) $ \t01 ->
            pcon
              ( PFp12
                  (pfp6Mod # (pfp6AddU # t0 # (pfp6MulVU # t1)))
                  (pfp6Mod # (pfp6SubU # (pfp6SubU # t01 # t0) # t1))
              )

pfp12Sqr :: Term s (PFp12 :--> PFp12)
pfp12Sqr = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp12 a0 a1) ->
    plet (pfp6MulU # a0 # a1) $ \ab ->
      plet (pfp6MulU # (pfp6AddU # a0 # a1) # (pfp6AddU # a0 # (pfp6MulVU # a1))) $ \sq ->
        pcon
          ( PFp12
              (pfp6Mod # (pfp6SubU # (pfp6SubU # sq # ab) # (pfp6MulVU # ab)))
              (pfp6Mod # (pfp6AddU # ab # ab))
          )

pfp12MulBy014 :: Term s (PFp12 :--> PFp2 :--> PFp2 :--> PFp2 :--> PFp12)
pfp12MulBy014 = phoistAcyclic $ plam $ \a d0 d1 d4 ->
  pmatch a $ \(PFp12 a0 a1) ->
    pmatch a1 $ \(PFp6 a10 a11 a12) ->
      plet (pfp6Mul01U # a0 # d0 # d1) $ \aa ->
        plet (pcon (PFp6 (pfp2XiU # (pfp2MulU # a12 # d4)) (pfp2MulU # a10 # d4) (pfp2MulU # a11 # d4))) $ \bb ->
          plet (pfp6Mul01U # (pfp6AddU # a0 # a1) # d0 # (pfp2AddU # d1 # d4)) $ \cc ->
            pcon
              ( PFp12
                  (pfp6Mod # (pfp6AddU # aa # (pfp6MulVU # bb)))
                  (pfp6Mod # (pfp6SubU # (pfp6SubU # cc # aa) # bb))
              )

pfp12Inv :: Term s (PFp12 :--> PFp12)
pfp12Inv = phoistAcyclic $ plam $ \a ->
  pmatch a $ \(PFp12 a0 a1) ->
    plet (pfp6Mod # (pfp6SubU # (pfp6MulU # a0 # a0) # (pfp6MulVU # (pfp6MulU # a1 # a1)))) $ \t ->
      plet (pfp6Inv # t) $ \tInv ->
        pcon (PFp12 (pfp6Mod # (pfp6MulU # a0 # tInv)) (pfp6Neg # (pfp6Mod # (pfp6MulU # a1 # tInv))))

-- | Granger-Scott cyclotomic squaring (6 @fp2SqrU@ + 12 @modInteger@).
pfp4SqrU :: Term s (PFp2 :--> PFp2 :--> (PFp2 :--> PFp2 :--> r) :--> r)
pfp4SqrU = phoistAcyclic $ plam $ \a b k ->
  plet (pfp2SqrU # a) $ \t0 ->
    plet (pfp2SqrU # b) $ \t1 ->
      k
        # (pfp2AddU # t0 # (pfp2XiU # t1))
        # (pfp2SubU # (pfp2SubU # (pfp2SqrU # (pfp2AddU # a # b)) # t0) # t1)

ptriSub :: Term s (PFp2 :--> PFp2 :--> PFp2)
ptriSub = phoistAcyclic $ plam $ \t o ->
  pmatch t $ \(PFp2 t0 t1) ->
    pmatch o $ \(PFp2 o0 o1) ->
      pcon (PFp2 (m (3 * t0 - 2 * o0)) (m (3 * t1 - 2 * o1)))

ptriAdd :: Term s (PFp2 :--> PFp2 :--> PFp2)
ptriAdd = phoistAcyclic $ plam $ \t o ->
  pmatch t $ \(PFp2 t0 t1) ->
    pmatch o $ \(PFp2 o0 o1) ->
      pcon (PFp2 (m (3 * t0 + 2 * o0)) (m (3 * t1 + 2 * o1)))

pfp12CycSqr :: Term s (PFp12 :--> PFp12)
pfp12CycSqr = phoistAcyclic $ plam $ \f ->
  pmatch f $ \(PFp12 a b) ->
    pmatch a $ \(PFp6 a0 a1 a2) ->
      pmatch b $ \(PFp6 b0 b1 b2) ->
        pfp4SqrU # a0 # b1 # plam (\t00 t01 ->
          pfp4SqrU # b0 # a2 # plam (\t10 t11 ->
            pfp4SqrU # a1 # b2 # plam (\t20 t21 ->
              pcon
                ( PFp12
                    (pcon (PFp6 (ptriSub # t00 # a0) (ptriSub # t10 # a1) (ptriSub # t20 # a2)))
                    (pcon (PFp6 (ptriAdd # (pfp2XiU # t21) # b0) (ptriAdd # t01 # b1) (ptriAdd # t11 # b2)))
                ))))

pfp12Frob1 :: Term s (PFp12 :--> PFp12)
pfp12Frob1 = phoistAcyclic $ plam $ \f ->
  pmatch f $ \(PFp12 a b) ->
    pmatch a $ \(PFp6 a0 a1 a2) ->
      pmatch b $ \(PFp6 b0 b1 b2) ->
        plet (pconstant (fieldPrime - blsBeta - 1)) $ \s12 ->
          plet (pmatch (pfp2Conj # a1) $ \(PFp2 c0 c1) -> pcon (PFp2 (m (negate c1 * s12)) (m (c0 * s12)))) $ \ca1 ->
            pcon
              ( PFp12
                  ( pcon
                      ( PFp6
                          (pfp2Conj # a0)
                          ca1
                          (pfp2Scale # pconstant (fieldPrime - blsBeta) # (pfp2Conj # a2))
                      )
                  )
                  ( pcon
                      ( PFp6
                          (pfp2Mul # (pfp2Conj # b0) # pcon (PFp2 (pconstant g1_1_0) (pconstant g1_1_1)))
                          (pfp2Scale # pconstant g1_3_c # (pfp2XiU # (pfp2Conj # b1)))
                          (pfp2Mul # (pfp2Conj # b2) # pcon (PFp2 (pconstant g1_5_0) (pconstant g1_5_1)))
                      )
                  )
              )

pfp12Frob2 :: Term s (PFp12 :--> PFp12)
pfp12Frob2 = phoistAcyclic $ plam $ \f ->
  pmatch f $ \(PFp12 a b) ->
    pmatch a $ \(PFp6 a0 a1 a2) ->
      pmatch b $ \(PFp6 b0 b1 b2) ->
        pcon
          ( PFp12
              ( pcon
                  ( PFp6
                      a0
                      (pfp2Scale # pconstant blsBeta # a1)
                      (pfp2Scale # pconstant (fieldPrime - blsBeta - 1) # a2)
                  )
              )
              ( pcon
                  ( PFp6
                      (pfp2Scale # pconstant (blsBeta + 1) # b0)
                      (pfp2Neg # b1)
                      (pfp2Scale # pconstant (fieldPrime - blsBeta) # b2)
                  )
              )
          )

pfp12CycSqrN :: Term s (PInteger :--> PFp12 :--> PFp12)
pfp12CycSqrN = phoistAcyclic $ pfix $ \self -> plam $ \n f ->
  pif (n #== 0) f (self # (n - 1) # (pfp12CycSqr # f))

-- | First half of @f^|x|@: chain @[1, 2, 3, 9]@ + 16 cyclotomic squarings.
pfp12PowXHalf0 :: Term s (PFp12 :--> PFp12)
pfp12PowXHalf0 = phoistAcyclic $ plam $ \f ->
  plet (plam $ \n acc -> pfp12Mul # (pfp12CycSqrN # n # acc) # f) $ \step ->
    pfp12CycSqrN # 16 # (step # 9 # (step # 3 # (step # 2 # (step # 1 # f))))

-- | Second half of @f^x@: 16 sqrs, multiply by @base@, 16 sqrs, conjugate.
pfp12PowXHalf1 :: Term s (PFp12 :--> PFp12 :--> PFp12)
pfp12PowXHalf1 = phoistAcyclic $ plam $ \base mid ->
  pfp12Conj # (pfp12CycSqrN # 16 # (pfp12Mul # (pfp12CycSqrN # 16 # mid) # base))

-- | Compute @f^x@ in the cyclotomic subgroup ($x = -\text{0xd201000000010000}$).
pfp12PowX :: Term s (PFp12 :--> PFp12)
pfp12PowX = phoistAcyclic $ plam $ \f ->
  pfp12PowXHalf1 # f # (pfp12PowXHalf0 # f)

-- Projective G2 & Fp12 Data list serialization ---------------------------------

pprojToList :: Term s (PG2Proj :--> PBuiltinList PData)
pprojToList = phoistAcyclic $ plam $ \t ->
  pmatch t $ \(PG2Proj x y z) ->
    pmatch x $ \(PFp2 x0 x1) ->
      pmatch y $ \(PFp2 y0 y1) ->
        pmatch z $ \(PFp2 z0 z1) ->
          foldr (\v acc -> pconsBuiltin # pI v # acc) (pcon PNil) [x0, x1, y0, y1, z0, z1]

pprojFromList :: Term s (PBuiltinList PData :--> PG2Proj)
pprojFromList = phoistAcyclic $ plam $ \xs ->
  pfieldsN 6 xs $ \case
    [x0, x1, y0, y1, z0, z1] -> \more ->
      pnoMore more $
        pcon
          ( PG2Proj
              (pcon (PFp2 (pasInt # x0) (pasInt # x1)))
              (pcon (PFp2 (pasInt # y0) (pasInt # y1)))
              (pcon (PFp2 (pasInt # z0) (pasInt # z1)))
          )
    _ -> \_ -> perror

pfp12ToList :: Term s (PFp12 :--> PBuiltinList PData)
pfp12ToList = phoistAcyclic $ plam $ \f ->
  pmatch f $ \(PFp12 a b) ->
    pmatch a $ \(PFp6 a0 a1 a2) ->
      pmatch b $ \(PFp6 b0 b1 b2) ->
        pmatch a0 $ \(PFp2 a00 a01) ->
          pmatch a1 $ \(PFp2 a10 a11) ->
            pmatch a2 $ \(PFp2 a20 a21) ->
              pmatch b0 $ \(PFp2 b00 b01) ->
                pmatch b1 $ \(PFp2 b10 b11) ->
                  pmatch b2 $ \(PFp2 b20 b21) ->
                    foldr (\x acc -> pconsBuiltin # pI x # acc) (pcon PNil)
                      [a00, a01, a10, a11, a20, a21, b00, b01, b10, b11, b20, b21]

pfp12FromList :: Term s (PBuiltinList PData :--> PFp12)
pfp12FromList = phoistAcyclic $ plam $ \xs ->
  pfieldsN 12 xs $ \case
    [a00, a01, a10, a11, a20, a21, b00, b01, b10, b11, b20, b21] -> \more ->
      pnoMore more $
        pcon
          ( PFp12
              ( pcon
                  ( PFp6
                      (pcon (PFp2 (pasInt # a00) (pasInt # a01)))
                      (pcon (PFp2 (pasInt # a10) (pasInt # a11)))
                      (pcon (PFp2 (pasInt # a20) (pasInt # a21)))
                  )
              )
              ( pcon
                  ( PFp6
                      (pcon (PFp2 (pasInt # b00) (pasInt # b01)))
                      (pcon (PFp2 (pasInt # b10) (pasInt # b11)))
                      (pcon (PFp2 (pasInt # b20) (pasInt # b21)))
                  )
              )
          )
    _ -> \_ -> perror

-- Ate Miller loop & 6-stage Final Exponentiation -------------------------------

pdoubleLine :: Term s (PG2Proj :--> PInteger :--> PInteger :--> PLineRes)
pdoubleLine = phoistAcyclic $ plam $ \t px3 negPy ->
  pmatch t $ \(PG2Proj x y z) ->
    plet (pfp2Mul # x # y) $ \a ->
      plet (pfp2Sqr # y) $ \b ->
        plet (pfp2Sqr # z) $ \c ->
          plet (pmatch c $ \(PFp2 c0 c1) -> pcon (PFp2 (m (12 * (c0 - c1))) (m (12 * (c0 + c1))))) $ \e ->
            plet (pmatch e $ \(PFp2 e0 e1) -> pcon (PFp2 (3 * e0) (3 * e1))) $ \f ->
              plet (pfp2Mod # (pfp2AddU # b # f)) $ \g ->
                plet (pfp2Mod # (pfp2SubU # (pfp2SubU # (pfp2SqrU # (pfp2AddU # y # z)) # b) # c)) $ \h ->
                  plet (pfp2Sqr # x) $ \j ->
                    plet (pfp2SqrU # e) $ \e2 ->
                      plet (pfp2MulU # a # (pfp2SubU # b # f)) $ \abmf ->
                        plet (pmatch abmf $ \(PFp2 u0 u1) -> pcon (PFp2 (m (u0 + u0)) (m (u1 + u1)))) $ \x3 ->
                          plet (pfp2SqrU # g) $ \g2 ->
                            plet
                              ( pmatch g2 $ \(PFp2 g0 g1) ->
                                  pmatch e2 $ \(PFp2 e20 e21) ->
                                    pcon (PFp2 (m (g0 - 12 * e20)) (m (g1 - 12 * e21)))
                              )
                              $ \y3 ->
                                plet (pfp2MulU # b # h) $ \bh ->
                                  plet (pmatch bh $ \(PFp2 v0 v1) -> pcon (PFp2 (m (4 * v0)) (m (4 * v1)))) $ \z3 ->
                                    pcon
                                      ( PLineRes
                                          (pcon (PG2Proj x3 y3 z3))
                                          (pfp2Mod # (pfp2SubU # e # b))
                                          (pfp2Scale # px3 # j)
                                          (pfp2Scale # negPy # h)
                                      )

paddLine :: Term s (PG2Proj :--> PFp2 :--> PFp2 :--> PInteger :--> PInteger :--> PLineRes)
paddLine = phoistAcyclic $ plam $ \t qx qy px negPy ->
  pmatch t $ \(PG2Proj x1 y1 z1) ->
    plet (pfp2Mod # (pfp2SubU # y1 # (pfp2MulU # qy # z1))) $ \theta ->
      plet (pfp2Mod # (pfp2SubU # x1 # (pfp2MulU # qx # z1))) $ \lam ->
        plet (pfp2Sqr # theta) $ \t2 ->
          plet (pfp2Sqr # lam) $ \l2 ->
            plet (pfp2Mul # l2 # lam) $ \l3 ->
              plet (pfp2Mul # x1 # l2) $ \x1l2 ->
                plet (pfp2Mod # (pfp2SubU # (pfp2AddU # (pfp2MulU # t2 # z1) # l3) # (pfp2AddU # x1l2 # x1l2))) $ \a ->
                  plet (pfp2Mul # lam # a) $ \x3 ->
                    plet (pfp2Mod # (pfp2SubU # (pfp2MulU # theta # (pfp2SubU # x1l2 # a)) # (pfp2MulU # l3 # y1))) $ \y3 ->
                      plet (pfp2Mul # l3 # z1) $ \z3 ->
                        pcon
                          ( PLineRes
                              (pcon (PG2Proj x3 y3 z3))
                              (pfp2Mod # (pfp2SubU # (pfp2MulU # qy # lam) # (pfp2MulU # qx # theta)))
                              (pfp2Scale # px # theta)
                              (pfp2Scale # negPy # lam)
                          )

pdoubleN :: Term s (PInteger :--> PInteger :--> PInteger :--> PG2Proj :--> PFp12 :--> PMillerAcc)
pdoubleN = phoistAcyclic $ pfix $ \self -> plam $ \px3 negPy n t f ->
  pif
    (n #== 0)
    (pcon (PMillerAcc t f))
    ( pmatch (pdoubleLine # t # px3 # negPy) $ \(PLineRes t' d0 d1 d4) ->
        self # px3 # negPy # (n - 1) # t' # (pfp12MulBy014 # (pfp12Sqr # f) # d0 # d1 # d4)
    )

-- | Run @n@ doublings followed by one @addLine@ step.
pmillerStep :: Term s (PInteger :--> PInteger :--> PInteger :--> PFp2 :--> PFp2 :--> PInteger :--> PMillerAcc :--> PMillerAcc)
pmillerStep = phoistAcyclic $ plam $ \px px3 negPy qx qy n acc ->
  pmatch acc $ \(PMillerAcc t0 f0) ->
    pmatch (pdoubleN # px3 # negPy # n # t0 # f0) $ \(PMillerAcc t1 f1) ->
      pmatch (paddLine # t1 # qx # qy # px # negPy) $ \(PLineRes t2 d0 d1 d4) ->
        pcon (PMillerAcc t2 (pfp12MulBy014 # f1 # d0 # d1 # d4))

-- | Chunk 0 of BLS12-381 Ate Miller loop: @step 1, 2, 3@ (6 doublings + 3 adds).
pmillerChunk0 :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PMillerAcc)
pmillerChunk0 = phoistAcyclic $ plam $ \px py qx0 qx1 qy0 qy1 ->
  plet (m (3 * px)) $ \px3 ->
    plet (negP py) $ \negPy ->
      plet (pcon (PFp2 qx0 qx1)) $ \qx ->
        plet (pcon (PFp2 qy0 qy1)) $ \qy ->
          plet (pmillerStep # px # px3 # negPy # qx # qy) $ \st ->
            st # 3 # (st # 2 # (st # 1 # pcon (PMillerAcc (pcon (PG2Proj qx qy (pcon (PFp2 1 0)))) pfp12One)))

-- | Exact BLS12-381 Ate Miller loop $f_{x, Q}(P)$ on finite affine points.
pmillerLoopFp12 :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PFp12)
pmillerLoopFp12 = phoistAcyclic $ plam $ \px py qx0 qx1 qy0 qy1 ->
  plet (m (3 * px)) $ \px3 ->
    plet (negP py) $ \negPy ->
      plet (pcon (PFp2 qx0 qx1)) $ \qx ->
        plet (pcon (PFp2 qy0 qy1)) $ \qy ->
          plet (pmillerStep # px # px3 # negPy # qx # qy) $ \st ->
            pmatch (st # 9 # (pmillerChunk0 # px # py # qx0 # qx1 # qy0 # qy1)) $ \(PMillerAcc t1 f1) ->
              pmatch (pdoubleN # px3 # negPy # 22 # t1 # f1) $ \(PMillerAcc t3 f3) ->
                pmatch (st # 10 # pcon (PMillerAcc t3 f3)) $ \(PMillerAcc t4 f4) ->
                  pmatch (pdoubleN # px3 # negPy # 16 # t4 # f4) $ \(PMillerAcc _ fOut) ->
                    pfp12Conj # fOut

pfp12FinalExpEasy :: Term s (PFp12 :--> PFp12)
pfp12FinalExpEasy = phoistAcyclic $ plam $ \f ->
  plet (pfp12Mul # (pfp12Conj # f) # (pfp12Inv # f)) $ \f1 ->
    pfp12Mul # (pfp12Frob2 # f1) # f1

pfp12StepHalf1Conj :: Term s (PFp12 :--> PFp12 :--> PFp12)
pfp12StepHalf1Conj = phoistAcyclic $ plam $ \base mid ->
  pfp12Mul # (pfp12PowXHalf1 # base # mid) # (pfp12Conj # base)

pfp12FinalExpFinish :: Term s (PFp12 :--> PFp12 :--> PFp12 :--> PFp12)
pfp12FinalExpFinish = phoistAcyclic $ plam $ \fOrig t6 t8 ->
  plet (pfp12Mul # (pfp12Mul # t8 # (pfp12Frob2 # t6)) # (pfp12Conj # t6)) $ \t9 ->
    plet (pfp12Mul # (pfp12CycSqr # fOrig) # fOrig) $ \f3 ->
      pfp12Mul # t9 # f3

-- | Full single-call Final Exponentiation (shares exact stage kernels for tests).
pfp12FinalExpAll :: Term s (PFp12 :--> PFp12)
pfp12FinalExpAll = phoistAcyclic $ plam $ \f ->
  plet (pfp12FinalExpEasy # f) $ \fe ->
    plet (pfp12StepHalf1Conj # fe # (pfp12PowXHalf0 # fe)) $ \t2 ->
      plet (pfp12StepHalf1Conj # t2 # (pfp12PowXHalf0 # t2)) $ \t4 ->
        plet (pfp12Mul # (pfp12PowX # t4) # (pfp12Frob1 # t4)) $ \t6 ->
          plet (pfp12PowX # t6) $ \t7 ->
            pfp12FinalExpFinish # fe # t6 # (pfp12PowX # t7)

-- Boolean result decoder & frontier helpers ------------------------------------

-- | Validate @ValueWitnessV1@ is a canonical @BooleanConstant@ and return its @PBool@.
pdecodeBoolResult :: Term s (PData :--> PBool)
pdecodeBoolResult = phoistAcyclic $ plam $ \resD ->
  pconstr resD $ \ctor fs ->
    pcaseInt
      ctor
      [ pnonEmpty fs $ \w more ->
          pnoMore more $
            pconstr w $ \wt wfs ->
              pguard (wt #== 0) $
                pfieldsN 2 wfs $ \case
                  [tcD, pcD] -> \wm ->
                    pnoMore wm $
                      pguard (pasByteStr # tcD #== pconstant booleanType) $
                        plet (pasByteStr # pcD) $ \pc ->
                          pif
                            (pc #== pconstant "\xd8\x7a\x80")
                            (pconstant True)
                            (pguard (pc #== pconstant "\xd8\x79\x80") (pconstant False))
                  _ -> \_ -> perror
      , pfieldsN 3 fs $ \case
          [tcD, sumD, memD] -> \more ->
            pnoMore more $
              pguard (pasByteStr # tcD #== pconstant booleanType #&& pasInt # memD #== 1) $
                pconstr sumD $ \st sfs ->
                  pguard (st #== 0) $
                    pfieldsN 3 sfs $ \case
                      [rD, clD, smD] -> \sm ->
                        pnoMore sm $
                          pguard (pasInt # clD #== 3 #&& pasInt # smD #== 4) $
                            plet (pasByteStr # rD) $ \r ->
                              pif
                                (r #== pconstant trueSummaryRoot)
                                (pconstant True)
                                (pguard (r #== pconstant falseSummaryRoot) (pconstant False))
                      _ -> \_ -> perror
          _ -> \_ -> perror
      ]

pinitFrontierData :: Term s (PByteString :--> PByteString :--> PBuiltinList PData)
pinitFrontierData = phoistAcyclic $ plam $ \lr rr ->
  pif
    (lr #== rr)
    (pcon PNil)
    ( plet (pconstrOf 0 [pB lr, pI 1]) $ \lE ->
        plet (pconstrOf 0 [pB rr, pI (pconstant (blsGroupOrder - 1))]) $ \rE ->
          pif
            (lr #< rr)
            (pconsBuiltin # lE # (pconsBuiltin # rE # pcon PNil))
            (pconsBuiltin # rE # (pconsBuiltin # lE # pcon PNil))
    )

pfromFrontierData :: Term s (PBuiltinList PData :--> PFrontier)
pfromFrontierData = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNilF) $ \e rest ->
    pats [0, 1] (pconstrFields e) $ \case
      [hD, cD] -> pcon (PConsF (pasByteStr # hD) (pasInt # cD) (self # rest))
      _ -> perror

ptoFrontierData :: Term s (PFrontier :--> PBuiltinList PData)
ptoFrontierData = phoistAcyclic $ pfix $ \self -> plam $ \fr ->
  pmatch fr $ \case
    PNilF -> pcon PNil
    PConsF h c rest -> pconsBuiltin # pconstrOf 0 [pB h, pI c] # (self # rest)

pfrontierRemove :: Term s (PByteString :--> PFrontier :--> (PInteger :--> PFrontier :--> r) :--> r)
pfrontierRemove = phoistAcyclic $ pfix $ \self -> plam $ \target fr k ->
  pmatch fr $ \case
    PNilF -> perror
    PConsF h c rest ->
      pif
        (h #== target)
        (k # c # rest)
        ( pguard (h #< target) $
            self # target # rest # plam (\found rest' -> k # found # pcon (PConsF h c rest'))
        )

pfrontierMerge :: Term s (PByteString :--> PInteger :--> PFrontier :--> PFrontier)
pfrontierMerge = phoistAcyclic $ pfix $ \self -> plam $ \key delta fr ->
  pmatch fr $ \case
    PNilF -> pcon (PConsF key delta (pcon PNilF))
    PConsF h c rest ->
      pif
        (key #< h)
        (pcon (PConsF key delta fr))
        ( pif
            (key #== h)
            ( plet (c + delta) $ \s ->
                plet (pif (pconstant blsGroupOrder #<= s) (s - pconstant blsGroupOrder) s) $ \c' ->
                  pif (c' #== 0) rest (pcon (PConsF h c' rest))
            )
            (pcon (PConsF h c (self # key # delta # rest)))
        )

-- | Scale an uncompressed G1 point by @c@ in @[1, r - 1]@, optionally negating.
pscaleG1 :: Term s (PBool :--> PInteger :--> PG1Element :--> PG1Element)
pscaleG1 = phoistAcyclic $ plam $ \negFlag c pt ->
  pif
    negFlag
    ( pif
        (c #== pconstant (blsGroupOrder - 1))
        pt
        (pif (c #== 1) (pg1Neg # pt) (pg1Neg # (pg1ScalarMul # c # pt)))
    )
    ( pif
        (c #== 1)
        pt
        (pif (c #== pconstant (blsGroupOrder - 1)) (pg1Neg # pt) (pg1ScalarMul # c # pt))
    )

-- | Authenticate a @(frontierEntry, Constr 0 [B g1, B g2])@ leaf and run native @millerLoop@.
pauthNativeLeaf :: Term s (PBool :--> PData :--> PData :--> PMlResult)
pauthNativeLeaf = phoistAcyclic $ plam $ \negFlag fEntry lEntry ->
  pats [0, 1] (pconstrFields fEntry) $ \case
    [hD, cD] ->
      pconstr lEntry $ \lTag lFs ->
        pguard (lTag #== 0) $
          pfieldsN 2 lFs $ \case
            [g1D, g2D] -> \lMore ->
              pnoMore lMore $
                plet (pasByteStr # g1D) $ \g1 ->
                  plet (pasByteStr # g2D) $ \g2 ->
                    pguard
                      ( plengthBS # g1 #== 48
                          #&& plengthBS # g2 #== 96
                          #&& phashBlsMillerLoopExpression # (pg1ConstantRoot # g1) # (pg2ConstantRoot # g2) #== pasByteStr # hD
                      )
                      $ pmillerLoop # (pscaleG1 # negFlag # (pasInt # cD) # (pg1Uncompress # g1)) # (pg2Uncompress # g2)
            _ -> \_ -> perror
    _ -> perror

-- Hop handlers -----------------------------------------------------------------

pstepDagFold :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData :--> PMaybe PData)
pstepDagFold = phoistAcyclic $ plam $ \frontierD exps resD ->
  let go = pfix $ \self -> plam $ \xs cnt fr ->
        pcaseList
          xs
          ( pguard (1 #<= cnt #&& cnt #<= 16) $
              pmatch fr $ \case
                PNilF -> pguard (pdecodeBoolResult # resD) (pcon PNothing)
                PConsF _ _ _ -> pcon (PJust (pconstrOf 0 [plistData # (ptoFrontierData # fr)]))
          )
          ( \expD rest ->
              pconstr expD $ \eTag eFs ->
                pguard (eTag #== 0) $
                  pfieldsN 3 eFs $ \case
                    [hD, aD, bD] -> \eMore ->
                      pnoMore eMore $
                        plet (pasByteStr # hD) $ \h ->
                          plet (pasByteStr # aD) $ \a ->
                            plet (pasByteStr # bD) $ \b ->
                              pguard (phashBlsMultiplyExpression # a # b #== h) $
                                pfrontierRemove # h # fr # plam (\c fr1 ->
                                  plet (pfrontierMerge # a # c # fr1) $ \fr2 ->
                                    self # rest # (cnt + 1) # (pfrontierMerge # b # c # fr2))
                    _ -> \_ -> perror
          )
   in go # exps # pconstant @PInteger 0 # (pfromFrontierData # frontierD)

pstepNativeFinish :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData :--> PMaybe PData)
pstepNativeFinish = phoistAcyclic $ plam $ \frontierD leaves resD ->
  pcaseList
    frontierD
    (pnoMore leaves $ pguard (pdecodeBoolResult # resD) (pcon PNothing))
    ( \f0 fRest ->
        pnonEmpty leaves $ \l0 lRest ->
          plet (pauthNativeLeaf # pconstant False # f0 # l0) $ \lhs ->
            pcaseList
              fRest
              ( pnoMore lRest $
                  plet (pmillerLoop # (pg1Uncompress # pconstant g1Infinity) # (pg2Uncompress # pconstant g2Infinity)) $ \oneMl ->
                    pguard (pfinalVerify # lhs # oneMl #== pdecodeBoolResult # resD) (pcon PNothing)
              )
              ( \f1 fRest2 ->
                  pnonEmpty lRest $ \l1 lRest2 ->
                    let go = pfix $ \self -> plam $ \fs ls cnt acc ->
                          pcaseList
                            fs
                            (pnoMore ls $ pguard (pfinalVerify # lhs # acc #== pdecodeBoolResult # resD) (pcon PNothing))
                            ( \fi fTail ->
                                pnonEmpty ls $ \li lTail ->
                                  plet (cnt + 1) $ \cnt' ->
                                    pguard (cnt' #<= 20) $
                                      self # fTail # lTail # cnt' # (pmulMlResult # acc # (pauthNativeLeaf # pconstant True # fi # li))
                            )
                     in go # fRest2 # lRest2 # pconstant @PInteger 2 # (pauthNativeLeaf # pconstant True # f1 # l1)
              )
    )

pstepMillerStart ::
  Term
    s
    ( PBuiltinList PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PMaybe PData
    )
pstepMillerStart = phoistAcyclic $ plam $ \frontierD fp12AccD g1D g2D y1D y20D y21D ->
  pnonEmpty frontierD $ \headEntry tailFrontier ->
    pats [0, 1] (pconstrFields headEntry) $ \case
      [hD, cD] ->
        plet (pasByteStr # g1D) $ \g1 ->
          plet (pasByteStr # g2D) $ \g2 ->
            pguard
              ( plengthBS # g1 #== 48
                  #&& plengthBS # g2 #== 96
                  #&& phashBlsMillerLoopExpression # (pg1ConstantRoot # g1) # (pg2ConstantRoot # g2) #== pasByteStr # hD
              )
              $ plet (pg1Uncompress # g1)
              $ \p0 ->
                -- Force G2 uncompress even when G1*c is infinity (subgroup & curve check).
                pevaluated (pg2Uncompress # g2) $
                  plet (pg1Compress # (pscaleG1 # pconstant False # (pasInt # cD) # p0)) $ \g1Scaled ->
                    plet (pbyteAt g1Scaled 0) $ \b01 ->
                      plet (pbyteAt g2 0) $ \b02 ->
                        pif
                          (192 #<= b01 #|| 192 #<= b02)
                          ( pcaseList
                              tailFrontier
                              (pcon (PJust (pconstrOf 2 [pI 0, fp12AccD, plistData # pcon PNil])))
                              (\_ _ -> pcon (PJust (pconstrOf 1 [plistData # tailFrontier, fp12AccD, pnoneD])))
                          )
                          ( plet (pblsCompressedCoordinate # g1Scaled # 0) $ \x1 ->
                              plet (pasInt # y1D) $ \y1 ->
                                plet (pblsCompressedCoordinate # g2 # 0) $ \x21 ->
                                  plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 48 # 48 # g2)) $ \x20 ->
                                    plet (pasInt # y20D) $ \y20 ->
                                      plet (pasInt # y21D) $ \y21 ->
                                        plet (pcon (PFp2 x20 x21)) $ \x2 ->
                                          plet (pfp2Sqr # pcon (PFp2 y20 y21)) $ \y2Sq ->
                                            plet (pfp2Mod # (pfp2AddU # (pfp2MulU # (pfp2Sqr # x2) # x2) # pcon (PFp2 4 4))) $ \rhs2 ->
                                              plet
                                                ( pmatch y2Sq $ \(PFp2 l0 l1) ->
                                                    pmatch rhs2 $ \(PFp2 r0 r1) ->
                                                      l0 #== r0 #&& l1 #== r1
                                                )
                                                $ \g2OnCurve ->
                                                  plet (pif (y21 #== 0) (p #< y20 + y20) (p #< y21 + y21)) $ \y2Sign ->
                                                    pguard
                                                      ( 0 #<= y1
                                                          #&& y1 #< p
                                                          #&& m (y1 * y1) #== m (m (x1 * x1) * x1 + 4)
                                                          #&& (p #< y1 + y1) #== (160 #<= b01)
                                                          #&& 0 #<= y20
                                                          #&& y20 #< p
                                                          #&& 0 #<= y21
                                                          #&& y21 #< p
                                                          #&& g2OnCurve
                                                          #&& y2Sign #== (160 #<= b02)
                                                      )
                                                      $ pmatch (pmillerChunk0 # x1 # y1 # x20 # x21 # y20 # y21)
                                                      $ \(PMillerAcc tMid fMid) ->
                                                        plet
                                                          ( pconstrOf
                                                              0
                                                              [ pI 1
                                                              , plistData # (pprojToList # tMid)
                                                              , plistData # (pfp12ToList # fMid)
                                                              , pI x1
                                                              , pI y1
                                                              , pI x20
                                                              , pI x21
                                                              , pI y20
                                                              , pI y21
                                                              ]
                                                          )
                                                          $ \midSome ->
                                                            pcon (PJust (pconstrOf 1 [plistData # tailFrontier, fp12AccD, midSome]))
                          )
      _ -> perror

pstepMillerSub ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PMaybe PData
    )
pstepMillerSub = phoistAcyclic $ plam $ \tailD fp12AccD sub tProjD fMidD x1D y1D x20D x21D y20D y21D ->
  plet (pasInt # x1D) $ \px ->
    plet (m (3 * px)) $ \px3 ->
      plet (negP (pasInt # y1D)) $ \negPy ->
        plet (pprojFromList # (pasList # tProjD)) $ \t0 ->
          plet (pfp12FromList # (pasList # fMidD)) $ \f0 ->
            let runStep n =
                  pmillerStep
                    # px
                    # px3
                    # negPy
                    # pcon (PFp2 (pasInt # x20D) (pasInt # x21D))
                    # pcon (PFp2 (pasInt # y20D) (pasInt # y21D))
                    # n
                    # pcon (PMillerAcc t0 f0)
                emitSub nextSub acc =
                  pmatch acc $ \(PMillerAcc t' f') ->
                    pcon
                      ( PJust
                          ( pconstrOf
                              1
                              [ tailD
                              , fp12AccD
                              , pconstrOf
                                  0
                                  [ pI nextSub
                                  , plistData # (pprojToList # t')
                                  , plistData # (pfp12ToList # f')
                                  , x1D
                                  , y1D
                                  , x20D
                                  , x21D
                                  , y20D
                                  , y21D
                                  ]
                              ]
                          )
                      )
             in pcaseInt
                  (sub - 1)
                  [ -- sub 1: 9 doublings + addLine -> sub 2 (cumulative 15)
                    emitSub 2 (runStep 9)
                  , -- sub 2: 11 doublings -> sub 3 (cumulative 26)
                    emitSub 3 (pdoubleN # px3 # negPy # 11 # t0 # f0)
                  , -- sub 3: 11 doublings -> sub 4 (cumulative 37)
                    emitSub 4 (pdoubleN # px3 # negPy # 11 # t0 # f0)
                  , -- sub 4: 10 doublings + addLine -> sub 5 (cumulative 47 = 15 + 32)
                    emitSub 5 (runStep 10)
                  , -- sub 5: 8 doublings -> sub 6 (cumulative 55)
                    emitSub 6 (pdoubleN # px3 # negPy # 8 # t0 # f0)
                  , -- sub 6: 8 doublings + conj + multiply into fp12Acc (cumulative 63 = 47 + 16)
                    pmatch (pdoubleN # px3 # negPy # 8 # t0 # f0) $ \(PMillerAcc _ fOut) ->
                      plet (plistData # (pfp12ToList # (pfp12Mul # (pfp12FromList # (pasList # fp12AccD)) # (pfp12Conj # fOut)))) $ \nextAccD ->
                        pcaseList
                          (pasList # tailD)
                          (pcon (PJust (pconstrOf 2 [pI 0, nextAccD, plistData # pcon PNil])))
                          (\_ _ -> pcon (PJust (pconstrOf 1 [tailD, nextAccD, pnoneD])))
                  ]

pstepFinalExp :: Term s (PInteger :--> PData :--> PData :--> PData :--> PMaybe PData)
pstepFinalExp = phoistAcyclic $ plam $ \stage fp12D auxD resD ->
  plet (pfp12FromList # (pasList # fp12D)) $ \f ->
    plet (pasList # auxD) $ \aux ->
      let emit nextStage nextF nextAuxD =
            pcon (PJust (pconstrOf 2 [pI nextStage, plistData # (pfp12ToList # nextF), nextAuxD]))
          list1 a = plistData # (pconsBuiltin # a # pcon PNil)
          list2 a b = plistData # (pconsBuiltin # a # (pconsBuiltin # b # pcon PNil))
          list3 a b c = plistData # (pconsBuiltin # a # (pconsBuiltin # b # (pconsBuiltin # c # pcon PNil)))
       in pcaseInt
            stage
            [ -- 0: Easy part f^((p^6 - 1)(p^2 + 1)) -> (1, fe, [fe])
              pnoMore aux $
                plet (plistData # (pfp12ToList # (pfp12FinalExpEasy # f))) $ \feD ->
                  pcon (PJust (pconstrOf 2 [pI 1, feD, list1 feD]))
            , -- 1: m1 = powXHalf0(fe) -> (2, m1, [fe])
              emit 2 (pfp12PowXHalf0 # f) auxD
            , -- 2: t2 = powXHalf1(fe, m1) * conj(fe) -> (3, t2, [fe])
              pnonEmpty aux $ \feD moreA ->
                pnoMore moreA $
                  emit 3 (pfp12StepHalf1Conj # (pfp12FromList # (pasList # feD)) # f) auxD
            , -- 3: m2 = powXHalf0(t2) -> (4, m2, [fe, t2])
              pnonEmpty aux $ \feD moreA ->
                pnoMore moreA $
                  emit 4 (pfp12PowXHalf0 # f) (list2 feD fp12D)
            , -- 4: t4 = powXHalf1(t2, m2) * conj(t2) -> (5, t4, [fe])
              pfieldsN 2 aux $ \case
                [feD, t2D] -> \moreA ->
                  pnoMore moreA $
                    emit 5 (pfp12StepHalf1Conj # (pfp12FromList # (pasList # t2D)) # f) (list1 feD)
                _ -> \_ -> perror
            , -- 5: m3 = powXHalf0(t4) -> (6, m3, [fe, t4])
              pnonEmpty aux $ \feD moreA ->
                pnoMore moreA $
                  emit 6 (pfp12PowXHalf0 # f) (list2 feD fp12D)
            , -- 6: t6 = powXHalf1(t4, m3) * frob1(t4) -> (7, t6, [fe, t6])
              pfieldsN 2 aux $ \case
                [feD, t4D] -> \moreA ->
                  pnoMore moreA $
                    plet (pfp12FromList # (pasList # t4D)) $ \t4 ->
                      plet (plistData # (pfp12ToList # (pfp12Mul # (pfp12PowXHalf1 # t4 # f) # (pfp12Frob1 # t4)))) $ \t6D ->
                        pcon (PJust (pconstrOf 2 [pI 7, t6D, list2 feD t6D]))
                _ -> \_ -> perror
            , -- 7: m4 = powXHalf0(t6) -> (8, m4, [fe, t6])
              emit 8 (pfp12PowXHalf0 # f) auxD
            , -- 8: t7 = powXHalf1(t6, m4) -> (9, t7, [fe, t6])
              pfieldsN 2 aux $ \case
                [_, t6D] -> \moreA ->
                  pnoMore moreA $
                    emit 9 (pfp12PowXHalf1 # (pfp12FromList # (pasList # t6D)) # f) auxD
                _ -> \_ -> perror
            , -- 9: m5 = powXHalf0(t7) -> (10, m5, [fe, t6, t7])
              pfieldsN 2 aux $ \case
                [feD, t6D] -> \moreA ->
                  pnoMore moreA $
                    emit 10 (pfp12PowXHalf0 # f) (list3 feD t6D fp12D)
                _ -> \_ -> perror
            , -- 10: t8 = powXHalf1(t7, m5), t9 = t8 * frob2(t6) * conj(t6), final = t9 * fe^3 -> settle
              pfieldsN 3 aux $ \case
                [feD, t6D, t7D] -> \moreA ->
                  pnoMore moreA $
                    plet
                      ( pfp12FinalExpFinish
                          # (pfp12FromList # (pasList # feD))
                          # (pfp12FromList # (pasList # t6D))
                          # (pfp12PowXHalf1 # (pfp12FromList # (pasList # t7D)) # f)
                      )
                      $ \finalVal ->
                        pguard (pfp12IsOne # finalVal #== pdecodeBoolResult # resD) (pcon PNothing)
                _ -> \_ -> perror
            ]

pdispatchFromFrontier :: Term s (PBuiltinList PData :--> PData :--> PData :--> PMaybe PData)
pdispatchFromFrontier = phoistAcyclic $ plam $ \frontierD hop resD ->
  pconstr hop $ \hTag hFs ->
    pcaseInt
      hTag
      [ -- 0: DAG fold
        pnonEmpty hFs $ \expsD more ->
          pnoMore more $ pstepDagFold # frontierD # (pasList # expsD) # resD
      , -- 1: Native BLS finish (<= 20 leaves)
        pnonEmpty hFs $ \leavesD more ->
          pnoMore more $ pstepNativeFinish # frontierD # (pasList # leavesD) # resD
      , -- 2: Fp12 Miller loop Chunk 0 (first leaf from frontier)
        pfieldsN 5 hFs $ \case
          [g1D, g2D, y1D, y20D, y21D] -> \more ->
            pnoMore more $ pstepMillerStart # frontierD # pfp12OneD # g1D # g2D # y1D # y20D # y21D
          _ -> \_ -> perror
      ]

-- Loop advancer ----------------------------------------------------------------

{- | Resumable @bls12_381_finalVerify@ loop advancer for group 16
(@cek_core_staged_bls_final_loop.main@). Plugs directly into
'Midgard.Lib.Cek.SemanticChain.pcontinueLoopUnpacked'.
-}
padvanceBlsFinal ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvanceBlsFinal = phoistAcyclic $ plam $ \bound witness hop from end ->
  pmatch from $ \case
    PNothing ->
      pguard (end #== 1) $
        pconstr witness $ \wTag wFs ->
          pguard (wTag #== 37) $
            pfieldsN 5 wFs $ \case
              [lrD, rrD, _, _, resD] -> \wMore ->
                pnoMore wMore $
                  pats [1, 2] (pconstrFields bound) $ \case
                    [pre, post] ->
                      plet (pasByteStr # lrD) $ \lr ->
                        plet (pasByteStr # rrD) $ \rr ->
                          plet (pdecodeBoolResult # resD) $ \res ->
                            plet (phashBlsMillerLoopValue # lr) $ \lVal ->
                              plet (phashBlsMillerLoopValue # rr) $ \rVal ->
                                plet (psequenceNode # rVal # (psequenceNode # lVal # pconstant emptySequenceRoot # 1) # 2) $ \argsR ->
                                  plet (pblake2b_256 # (pconstant "MidgardCekValueNodeV1\x85\x04\x18\x46\x00\x02\x58\x20" <> argsR)) $ \expectedPre ->
                                    plet (pif res (pconstant trueValueRoot) (pconstant falseValueRoot)) $ \resRoot ->
                                      pguard
                                        ( pasByteStr # pat 2 (pconstrFields pre) #== expectedPre
                                            #&& ppostReturnBuiltin # pre # post # resRoot # pconstant finalVerifyCpu # pconstant finalVerifyMem
                                        )
                                        $ pdispatchFromFrontier # (pinitFrontierData # lr # rr) # hop # resD
                    _ -> perror
              _ -> \_ -> perror
    PJust pair ->
      pmatch pair $ \(PPair cursor st) ->
        pguard (end #== cursor + 1) $
          plet (pat 4 (pconstrFields witness)) $ \resD ->
            pconstr st $ \sTag sFs ->
              pcaseInt
                sTag
                [ -- 0: Frontier DAG state
                  pnonEmpty sFs $ \frontierD sMore ->
                    pnoMore sMore $ pdispatchFromFrontier # (pasList # frontierD) # hop # resD
                , -- 1: Fp12 Miller loop accumulator state (3 fields: rem, fp12Acc, midOpt)
                  pfieldsN 3 sFs $ \case
                    [remD, fp12D, midOpt] -> \sMore ->
                      pnoMore sMore $
                        pconstr midOpt $ \mTag mFs ->
                          pcaseInt
                            mTag
                            [ -- 0: Some [sub, tProj6, fMid12, x1, y1, x20, x21, y20, y21] -> requires hop Constr 4 []
                              pfieldsN 9 mFs $ \case
                                [subD, tProjD, fMidD, x1D, y1D, x20D, x21D, y20D, y21D] -> \mMore ->
                                  pnoMore mMore $
                                    pconstr hop $ \hTag hFs ->
                                      pguard (hTag #== 4) $
                                        pnoMore hFs $
                                          pstepMillerSub # remD # fp12D # (pasInt # subD) # tProjD # fMidD # x1D # y1D # x20D # x21D # y20D # y21D
                                _ -> \_ -> perror
                            , -- 1: None -> requires hop Constr 2 [g1, g2, y1, y20, y21]
                              pnoMore mFs $
                                pconstr hop $ \hTag hFs ->
                                  pguard (hTag #== 2) $
                                    pfieldsN 5 hFs $ \case
                                      [g1D, g2D, y1D, y20D, y21D] -> \hMore ->
                                        pnoMore hMore $
                                          pstepMillerStart # (pasList # remD) # fp12D # g1D # g2D # y1D # y20D # y21D
                                      _ -> \_ -> perror
                            ]
                    _ -> \_ -> perror
                , -- 2: Fp12 Final Exponentiation state (stages 0..10)
                  pfieldsN 3 sFs $ \case
                    [stageD, fp12D, auxD] -> \sMore ->
                      pnoMore sMore $
                        pconstr hop $ \hTag hFs ->
                          pguard (hTag #== 3) $
                            pnoMore hFs $
                              pstepFinalExp # (pasInt # stageD) # fp12D # auxD # resD
                    _ -> \_ -> perror
                ]
