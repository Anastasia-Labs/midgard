{- | BLS12-381 point validity, from
@onchain/aiken/lib/midgard/bls12-381-point-v1.ak@: whether a compressed G1 or
G2 point with a given x coordinate fails to uncompress (x off the curve, or
the point outside the prime-order subgroup), in integer field arithmetic.

No BLS builtin is used, as in Aiken: an uncompress builtin fails the script
on an invalid point, and these functions must return True there. The subgroup
tests are blst's, with the same addition chains, in Jacobian coordinates.

Aiken's @%@ is @modInteger@, so every reduced value lies in @[0, p)@; the
square-root candidate @a^((p + 1) / 4) mod p@, which Aiken computes by square
and multiply, is one @expModInteger@ call here, which gives the same value
for every @a >= 0@ (the exponent is positive).

The points are passed between steps as the arguments of a continuation, not
as records.
-}
module Midgard.Lib.Cek.Bls (
  fieldPrime,
  pg1PointIsInvalid,
  pg2PointIsInvalid,
) where

import Midgard.Lib.Data (pinvert, (#&&), (#||))
import Plutarch.Builtin.Integer (pexpModInteger)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @field_prime_v1()@.
fieldPrime :: Integer
fieldPrime = 0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaab

p :: Term s PInteger
p = phoistAcyclic (pconstant fieldPrime)

-- | @x % field_prime_v1()@.
m :: Term s PInteger -> Term s PInteger
m x = pmod # x # p

-- | @square_root_candidate(a)@ for @a >= 0@.
psqrt :: Term s (PInteger :--> PInteger)
psqrt = phoistAcyclic $ plam $ \a ->
  pexpModInteger # a # pconstant ((fieldPrime + 1) `div` 4) # p

half, beta, psiX1, psiY0, psiY1 :: Integer
half = (fieldPrime + 1) `div` 2
beta = 0x5f19672fdf76ce51ba69c6076a0f77eaddb3a93be6f89688de17d813620a00022e01fffffffefffe
psiX1 = 0x1a0111ea397fe699ec02408663d4de85aa0d857d89759ad4897d29650fb85f9b409427eb4f49fffd8bfd00000000aaad
psiY0 = 0x135203e60180a68ee2e9c448d77a2cd91c3dedd930b1cf60ef396489f61eb45e304466cf3e67fa0af1ee7b04121bdea2
psiY1 = 0x6af0e0437ff400b6831e36d6bd17ffe48395dabc2d3435e77f76e17009241c5ee67992f72ec05f4c81084fbede3cc09

-- G1 ----------------------------------------------------------------------------

type G1K r = PInteger :--> PInteger :--> PInteger :--> r

-- | @g1_double_n(x, y, z, n)@ handed to a continuation.
pg1DoubleN :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> G1K r :--> r)
pg1DoubleN = phoistAcyclic $ pfix $ \self -> plam $ \x y z n k ->
  pif (n #== 0) (k # x # y # z) $
    plet (m (x * x)) $ \a ->
      plet (m (y * y)) $ \b ->
        plet (m (b * b)) $ \c ->
          plet (x + b) $ \xb ->
            plet (m (2 * (xb * xb - a - c))) $ \d ->
              plet (3 * a) $ \e ->
                plet (m (e * e - 2 * d)) $ \nx ->
                  self # nx # m (e * (d - nx) - 8 * c) # m (2 * y * z) # (n - 1) # k

-- | @g1_add(left, right)@ handed to a continuation.
pg1Add :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> G1K r :--> r)
pg1Add = phoistAcyclic $ plam $ \x1 y1 z1 x2 y2 z2 k ->
  pif (m z1 #== 0) (k # x2 # y2 # z2) $
    plet (m (z1 * z1)) $ \z1z1 ->
      plet (m (z2 * z2)) $ \z2z2 ->
        plet (m (x1 * z2z2)) $ \u1 ->
          plet (m (m (y1 * z2) * z2z2)) $ \s1 ->
            plet (m (x2 * z1z1 - u1)) $ \h ->
              plet (m (m (y2 * z1) * z1z1 - s1)) $ \r ->
                pif
                  (h #== 0)
                  (pif (r #== 0) (pg1DoubleN # x1 # y1 # z1 # 1 # k) (k # 1 # 1 # 0))
                  ( plet (m (h * h)) $ \hh ->
                      plet (m (h * hh)) $ \hhh ->
                        plet (m (u1 * hh)) $ \v ->
                          plet (m (r * r - hhh - 2 * v)) $ \x3 ->
                            k # x3 # m (r * (v - x3) - s1 * hhh) # m (m (z1 * z2) * h)
                  )

-- | @g1_times_minus_z(base)@ handed to a continuation: blst's addition chain.
pg1TimesMinusZ :: Term s (PInteger :--> PInteger :--> PInteger :--> G1K r :--> r)
pg1TimesMinusZ = phoistAcyclic $ plam $ \bx by bz k ->
  let addDouble n next = plam $ \x y z -> pg1Add # x # y # z # bx # by # bz # plam (\ax ay az -> pg1DoubleN # ax # ay # az # pconstant n # next)
   in pg1DoubleN # bx # by # bz # 1 # foldr addDouble k [2, 3, 9, 32, 16]

{- | @g1_point_is_invalid_v1(x)@: True when @x^3 + 4@ has no square root, or
@[-z]([-z](x, y)) != (beta x, -y)@.
-}
pg1PointIsInvalid :: Term s (PInteger :--> PBool)
pg1PointIsInvalid = phoistAcyclic $ plam $ \x ->
  plet (m (m (x * x) * x + 4)) $ \rhs ->
    plet (psqrt # rhs) $ \y ->
      pif (m (y * y) #== rhs) (pinvert (inG1 x y)) (pconstant True)
  where
    inG1 x y =
      pg1TimesMinusZ # x # y # 1 # plam (\ax ay az -> pg1TimesMinusZ # ax # ay # az # plam (\zx zy zz ->
        plet (m (zz * zz)) $ \zz2 ->
          pinvert (zz #== 0)
            #&& m (zx - m (pconstant beta * x) * zz2) #== 0
            #&& m (zy + m (y * zz2) * zz) #== 0))

-- G2 ----------------------------------------------------------------------------

type Fp2K r = PInteger :--> PInteger :--> r

type G2K r = PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> r

-- | @fp2_multiply(a0, a1, b0, b1)@ handed to a continuation.
pfp2 :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> Fp2K r :--> r)
pfp2 = phoistAcyclic $ plam $ \a0 a1 b0 b1 k -> k # m (a0 * b0 - a1 * b1) # m (a0 * b1 + a1 * b0)

fp2 :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
fp2 a0 a1 b0 b1 k = pfp2 # a0 # a1 # b0 # b1 # plam k

-- | @g2_double_n(x0, x1, y0, y1, z0, z1, n)@ handed to a continuation.
pg2DoubleN :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> G2K r :--> r)
pg2DoubleN = phoistAcyclic $ pfix $ \self -> plam $ \x0 x1 y0 y1 z0 z1 n k ->
  pif (n #== 0) (k # x0 # x1 # y0 # y1 # z0 # z1) $
    plet (m ((x0 + x1) * (x0 - x1))) $ \a0 ->
      plet (m (2 * x0 * x1)) $ \a1 ->
        plet (m ((y0 + y1) * (y0 - y1))) $ \b0 ->
          plet (m (2 * y0 * y1)) $ \b1 ->
            plet (m ((b0 + b1) * (b0 - b1))) $ \c0 ->
              plet (m (2 * b0 * b1)) $ \c1 ->
                plet (x0 + b0) $ \xb0 ->
                  plet (x1 + b1) $ \xb1 ->
                    plet (m (2 * ((xb0 + xb1) * (xb0 - xb1) - a0 - c0))) $ \d0 ->
                      plet (m (2 * (2 * xb0 * xb1 - a1 - c1))) $ \d1 ->
                        plet (3 * a0) $ \e0 ->
                          plet (3 * a1) $ \e1 ->
                            plet (m ((e0 + e1) * (e0 - e1) - 2 * d0)) $ \nx0 ->
                              plet (m (2 * e0 * e1 - 2 * d1)) $ \nx1 ->
                                plet (d0 - nx0) $ \m0 ->
                                  plet (d1 - nx1) $ \m1 ->
                                    self
                                      # nx0
                                      # nx1
                                      # m (e0 * m0 - e1 * m1 - 8 * c0)
                                      # m (e0 * m1 + e1 * m0 - 8 * c1)
                                      # m (2 * (y0 * z0 - y1 * z1))
                                      # m (2 * (y0 * z1 + y1 * z0))
                                      # (n - 1)
                                      # k

-- | @g2_add(left, right)@ handed to a continuation.
pg2Add :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> G2K r :--> r)
pg2Add = phoistAcyclic $ plam $ \lx0 lx1 ly0 ly1 lz0 lz1 rx0 rx1 ry0 ry1 rz0 rz1 k ->
  pif (m lz0 #== 0 #&& m lz1 #== 0) (k # rx0 # rx1 # ry0 # ry1 # rz0 # rz1) $
    fp2 lz0 lz1 lz0 lz1 $ \lzz0 lzz1 ->
      fp2 rz0 rz1 rz0 rz1 $ \rzz0 rzz1 ->
        fp2 lx0 lx1 rzz0 rzz1 $ \u10 u11 ->
          fp2 rx0 rx1 lzz0 lzz1 $ \u20 u21 ->
            fp2 ly0 ly1 rz0 rz1 $ \lyz0 lyz1 ->
              fp2 lyz0 lyz1 rzz0 rzz1 $ \s10 s11 ->
                fp2 ry0 ry1 lz0 lz1 $ \ryz0 ryz1 ->
                  fp2 ryz0 ryz1 lzz0 lzz1 $ \s20 s21 ->
                    plet (m (u20 - u10)) $ \h0 ->
                      plet (m (u21 - u11)) $ \h1 ->
                        plet (m (s20 - s10)) $ \r0 ->
                          plet (m (s21 - s11)) $ \r1 ->
                            pif
                              (h0 #== 0 #&& h1 #== 0)
                              ( pif
                                  (r0 #== 0 #&& r1 #== 0)
                                  (pg2DoubleN # lx0 # lx1 # ly0 # ly1 # lz0 # lz1 # 1 # k)
                                  (k # 1 # 0 # 1 # 0 # 0 # 0)
                              )
                              ( fp2 h0 h1 h0 h1 $ \hh0 hh1 ->
                                  fp2 h0 h1 hh0 hh1 $ \hhh0 hhh1 ->
                                    fp2 u10 u11 hh0 hh1 $ \v0 v1 ->
                                      fp2 r0 r1 r0 r1 $ \rr0 rr1 ->
                                        plet (m (rr0 - hhh0 - 2 * v0)) $ \x30 ->
                                          plet (m (rr1 - hhh1 - 2 * v1)) $ \x31 ->
                                            fp2 r0 r1 (v0 - x30) (v1 - x31) $ \k0 k1 ->
                                              fp2 s10 s11 hhh0 hhh1 $ \l0 l1 ->
                                                fp2 lz0 lz1 rz0 rz1 $ \zz0 zz1 ->
                                                  fp2 zz0 zz1 h0 h1 $ \z30 z31 ->
                                                    k # x30 # x31 # (k0 - l0) # (k1 - l1) # z30 # z31
                              )

-- | @g2_times_minus_z(base)@ handed to a continuation.
pg2TimesMinusZ :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> G2K r :--> r)
pg2TimesMinusZ = phoistAcyclic $ plam $ \bx0 bx1 by0 by1 bz0 bz1 k ->
  let addDouble n next = plam $ \x0 x1 y0 y1 z0 z1 ->
        pg2Add # x0 # x1 # y0 # y1 # z0 # z1 # bx0 # bx1 # by0 # by1 # bz0 # bz1
          # plam (\a0 a1 b0 b1 c0 c1 -> pg2DoubleN # a0 # a1 # b0 # b1 # c0 # c1 # pconstant n # next)
   in pg2DoubleN # bx0 # bx1 # by0 # by1 # bz0 # bz1 # 1 # foldr addDouble k [2, 3, 9, 32, 16]

{- | @g2_outside_subgroup(x0, x1, y0, y1, w)@: the point @(x, (y0 + y1 u) / w)@
is outside G2, tested as @[-z]Q != -psi(Q)@.
-}
pg2OutsideSubgroup :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PBool)
pg2OutsideSubgroup = phoistAcyclic $ plam $ \x0 x1 y0 y1 w ->
  plet (m (w * w)) $ \ww ->
    pg2TimesMinusZ # m (x0 * ww) # m (x1 * ww) # m (y0 * ww) # m (y1 * ww) # w # 0 # plam (\zx0 zx1 zy0 zy1 zz0 zz1 ->
      fp2 zz0 zz1 zz0 zz1 $ \zz20 zz21 ->
        fp2 zz20 zz21 zz0 zz1 $ \zz30 zz31 ->
          fp2 (m (pconstant psiX1 * x1)) (m (pconstant psiX1 * x0)) zz20 zz21 $ \tx0 tx1 ->
            fp2 y0 (negate y1) (pconstant psiY0) (pconstant psiY1) $ \py0 py1 ->
              fp2 (negate py0) (negate py1) zz30 zz31 $ \ty0 ty1 ->
                pinvert $
                  (pinvert (zz0 #== 0) #|| pinvert (zz1 #== 0))
                    #&& m (zx0 - tx0) #== 0
                    #&& m (zx1 - tx1) #== 0
                    #&& m (zy0 * w - ty0) #== 0
                    #&& m (zy1 * w - ty1) #== 0)

{- | @g2_point_is_invalid_v1(x0, x1)@: True when @x^3 + 4(1 + u)@ has no
square root in Fp2, or the point is outside G2.
-}
pg2PointIsInvalid :: Term s (PInteger :--> PInteger :--> PBool)
pg2PointIsInvalid = phoistAcyclic $ plam $ \x0 x1 ->
  fp2 x0 x1 x0 x1 $ \xx0 xx1 ->
    fp2 xx0 xx1 x0 x1 $ \xxx0 xxx1 ->
      plet (m (xxx0 + 4)) $ \a0 ->
        plet (m (xxx1 + 4)) $ \a1 ->
          plet (m (a0 * a0 + a1 * a1)) $ \norm ->
            plet (psqrt # norm) $ \root ->
              pif (m (root * root) #== norm) (squareRoot x0 x1 a0 a1 root) (pconstant True)
  where
    squareRoot x0 x1 a0 a1 root =
      pif
        (a1 #== 0)
        ( plet (psqrt # a0) $ \s ->
            pif
              (m (s * s) #== a0)
              (pg2OutsideSubgroup # x0 # x1 # s # 0 # 1)
              (pg2OutsideSubgroup # x0 # x1 # 0 # s # 1)
        )
        ( plet (m ((a0 + root) * pconstant half)) $ \t ->
            plet (psqrt # t) $ \w ->
              pif
                (m (w * w) #== t)
                (pg2OutsideSubgroup # x0 # x1 # m (2 * t) # a1 # m (2 * w))
                (pg2OutsideSubgroup # x0 # x1 # a1 # m (-2 * t) # m (2 * w))
        )
