{- | The complete builtin budget model of @onchain/aiken/lib/midgard/cek-cost-v1.ak@
(completing "Midgard.Lib.Cek.Cost") and the builtin cost-size and budget layer
of @onchain/aiken/lib/midgard/cek-builtin-v1.ak@:

* @cek-cost-v1.ak@: @linear3_x@, @linear3_max_y_z@, @const_y_or_linear_z@,
  @saturated@, @signature_budget_v1@, @integer_to_bytes_budget_v1@,
  @write_bits_budget_v1@, @pv11_argument_count_v1@,
  @builtin_argument_count_v1@, @pv10_argument_count_v1@, @cpu_cost_v1@,
  @memory_cost_v1@, @pv11_builtin_budget_v1@, @builtin_budget_v1@,
  @pv10_builtin_budget_v1@.
* @cek-builtin-v1.ak@: @bit_length_v1@, @value_max_depth_v1@,
  @data_node_count_v1@, @pv11_cost_sizes_v1@, @staged_builtin_budget_v1@,
  @direct_builtin_budget_v1@, @pv11_direct_budget_v1@,
  @pv11_failure_budget_v1@, @authenticated_builtin_failure_budget@.

Arity lookups (@ppv10ArgumentCount@, @ppv11ArgumentCount@,
@pbuiltinArgumentCount@) index compact byte tables with @indexByteString@.
Both @ppv10BuiltinBudget@ (87 tags) and @ppv11BuiltinBudget@ (14 tags)
dispatch in O(1) via @pcaseInt@ and walk the size list once, avoiding both
Aiken's linear @if@/@else@ chains and @byteStringToInteger@ decoding of
@pv11_cost_rows_v1@.

@ppv11BuiltinBudget@ fails on tags outside @87..100@ where Aiken's
@(tag + 6) % 13@ wraps; every caller (@builtin_budget_v1@ and the protocol
version 11 budget arms) routes only tags @87..100@ there.
-}
module Midgard.Lib.Cek.Budget (
  -- * Shapes
  linear3X,
  linear3MaxYZ,
  constYOrLinearZ,
  psaturated,

  -- * Argument counts
  ppv11ArgumentCount,
  ppv10ArgumentCount,
  pbuiltinArgumentCount,

  -- * Family budgets
  psignatureBudget,
  pintegerToBytesBudget,
  pwriteBitsBudget,

  -- * Catalogue budgets
  ppv10BuiltinBudget,
  ppv11BuiltinBudget,
  pbuiltinBudget,

  -- * Builtin cost sizes and witness budgets
  pbitLength,
  pvalueMaxDepth,
  pdataNodeCount,
  ppv11CostSizes,
  pstagedBuiltinBudget,
  pstagedBuiltinBudgetV2,
  pdirectBuiltinBudget,
  ppv11DirectBudget,
  ppv11DirectBudgetFast,
  ppv11FailureBudget,
  ppv11FailureBudgetFast,
  pauthenticatedBuiltinFailureBudget,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Cek.Builtin (exactly, pbuiltinCostSizes, pconstantWitnessOf, pinteger, pliteralCostSize, pvalueMemorySize, pwidthCostSize)
import Midgard.Lib.Cek.Builtin.Scalar (pbytes, pconstantPayloadOf, poutsideInt64)
import Midgard.Lib.Cek.Constant (maxValueKeyBytes, maxValueQuantity, minValueQuantity, pconstantMemorySize, pdecodeConstantPayload, plengthOf)
import Midgard.Lib.Cek.Cost (
  linear1,
  linear2Add,
  linear2Mul,
  linear2Sub,
  linear2Y,
  linear3Y,
  linear3YZ,
  linear3Z,
  pdivisionCpu,
  pmaxI,
  pminI,
  psizes2,
  psizes3,
  quadratic2Y,
  quadratic3Z,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pevaluated,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Prelude hiding ((#&&), (#||))

type BudgetK r = PInteger :--> PInteger :--> r

-- Shapes ------------------------------------------------------------------------

c :: Integer -> Term s PInteger
c = pconstant

-- | @linear3_x(quote, slope, sizes)@.
linear3X :: Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
linear3X quote slope x _ _ = linear1 quote slope x

-- | @linear3_max_y_z(quote, slope, sizes)@.
linear3MaxYZ :: Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
linear3MaxYZ quote slope _ y z = linear1 quote slope (pmaxI y z)

-- | @const_y_or_linear_z(quote, slope, sizes)@.
constYOrLinearZ :: Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
constYOrLinearZ quote slope _ y z = pif (y #== 0) (c quote + c slope * z) y

-- | @saturated(cost)@: caps at @2^63 - 1@.
psaturated :: Term s (PInteger :--> PInteger)
psaturated = phoistAcyclic $ plam $ \cost -> pminI cost 9223372036854775807

-- Argument counts ---------------------------------------------------------------

pv10Arities, pv11Arities, allArities :: ByteString
pv10Arities =
  BS.pack
    [ 2, 2, 2, 2, 2, 2, 2, 2, 2, 2 -- 0..9
    , 2, 2, 3, 1, 2, 2, 2, 2, 1, 1 -- 10..19
    , 1, 3, 2, 2, 1, 1, 3, 2, 2, 1 -- 20..29
    , 1, 3, 2, 1, 1, 1, 6, 2, 1, 1 -- 30..39
    , 1, 1, 1, 1, 1, 1, 1, 2, 2, 1 -- 40..49
    , 1, 1, 3, 3, 2, 1, 2, 2, 1, 1 -- 50..59
    , 2, 2, 1, 2, 2, 1, 1, 2, 2, 2 -- 60..69
    , 2, 1, 1, 3, 2, 3, 3, 3, 1, 2 -- 70..79
    , 3, 2, 2, 2, 1, 1, 1 -- 80..86
    ]
pv11Arities = BS.pack [3, 2, 1, 1, 2, 2, 2, 4, 3, 2, 2, 1, 1, 2]
allArities = pv10Arities <> pv11Arities

-- | @pv11_argument_count_v1(tag)@ for tags @87..100@; fails outside.
ppv11ArgumentCount :: Term s (PInteger :--> PInteger)
ppv11ArgumentCount = phoistAcyclic $ plam $ \tag -> pbyteAt (pconstant pv11Arities) (tag - 87)

-- | @pv10_argument_count_v1(tag)@ for tags @0..86@; fails outside.
ppv10ArgumentCount :: Term s (PInteger :--> PInteger)
ppv10ArgumentCount = phoistAcyclic $ plam $ \tag -> pbyteAt (pconstant pv10Arities) tag

-- | @builtin_argument_count_v1(tag)@ for tags @0..100@; fails outside.
pbuiltinArgumentCount :: Term s (PInteger :--> PInteger)
pbuiltinArgumentCount = phoistAcyclic $ plam $ \tag -> pbyteAt (pconstant allArities) tag

-- Non-negative size destructuring -----------------------------------------------

sizes1NN :: Term s (PBuiltinList PInteger) -> (Term s PInteger -> Term s r) -> Term s r
sizes1NN xs k = pnonEmpty xs $ \x r -> pnoMore r (pguard (0 #<= x) (k x))

sizes2NN :: Term s (PBuiltinList PInteger) -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
sizes2NN xs k = pnonEmpty xs $ \x r -> pnonEmpty r $ \y r2 -> pnoMore r2 (pguard (0 #<= x #&& 0 #<= y) (k x y))

sizes3NN :: Term s (PBuiltinList PInteger) -> (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
sizes3NN xs k = pnonEmpty xs $ \x r -> pnonEmpty r $ \y r2 -> pnonEmpty r2 $ \z r3 -> pnoMore r3 (pguard (0 #<= x #&& 0 #<= y #&& 0 #<= z) (k x y z))

-- Family budgets ----------------------------------------------------------------

-- | @signature_budget_v1(tag, sizes)@ for tags 21, 52 and 53.
psignatureBudget :: Term s (PInteger :--> PBuiltinList PInteger :--> BudgetK r :--> r)
psignatureBudget = phoistAcyclic $ plam $ \tag sizes k ->
  sizes3NN sizes $ \_ y _ ->
    pif
      (tag #== 21)
      (k # (53384111 + y * 14333) # 10)
      (pif (tag #== 52) (k # 43053543 # 10) (pguard (tag #== 53) (k # (43574283 + y * 26308) # 10)))

{- | @integer_to_bytes_budget_v1(sizes)@: tag 73. Checks exact length 3 without
non-negativity, matching Aiken.
-}
pintegerToBytesBudget :: Term s (PBuiltinList PInteger :--> BudgetK r :--> r)
pintegerToBytesBudget = phoistAcyclic $ plam $ \sizes k ->
  psizes3 sizes $ \x y z ->
    k # quadratic3Z 1293828 28716 63 x y z # constYOrLinearZ 0 1 x y z

{- | @write_bits_budget_v1(sizes)@: tag 80. Checks exact length 3 without
non-negativity, matching Aiken.
-}
pwriteBitsBudget :: Term s (PBuiltinList PInteger :--> BudgetK r :--> r)
pwriteBitsBudget = phoistAcyclic $ plam $ \sizes k ->
  psizes3 sizes $ \x y z ->
    k # linear3Y 281145 18848 x y z # linear3X 0 1 x y z

-- PV10 budget table -------------------------------------------------------------

{- | @pv10_builtin_budget_v1(tag, sizes)@ for tags @0..86@, handed on as
@(cpu, memory)@. Refuses tags outside @0..86@, wrong arity, and negative sizes.
Multi-use row combinators are bound inside the function so callers that do not
invoke it (e.g. PV11 tags in 'pbuiltinBudget') pay no top-level hoist cost.
-}
ppv10BuiltinBudget :: Term s (PInteger :--> PBuiltinList PInteger :--> BudgetK r :--> r)
ppv10BuiltinBudget = phoistAcyclic $ plam $ \tag ->
  plet (plam $ \cpu mem sizes k -> sizes1NN sizes $ \_ -> k # cpu # mem) $ \c1 ->
    plet (plam $ \cpu -> c1 # cpu # 32) $ \c1_32 ->
      plet (plam $ \cpu mem sizes k -> sizes2NN sizes $ \_ _ -> k # cpu # mem) $ \c2 ->
        plet (plam $ \cpu mem sizes k -> sizes3NN sizes $ \_ _ _ -> k # cpu # mem) $ \c3 ->
          plet (plam $ \q s mem sizes k -> sizes1NN sizes $ \x -> k # (q + x * s) # mem) $ \l1C ->
            plet (plam $ \q s mq ms sizes k -> sizes1NN sizes $ \x -> k # (q + x * s) # (mq + x * ms)) $ \l1L ->
              plet (plam $ \q s sizes k -> sizes2NN sizes $ \x y -> k # (q + pminI x y * s) # 1) $ \l2Min1 ->
                plet (plam $ \q s mem sizes k -> sizes2NN sizes $ \x _ -> k # (q + x * s) # mem) $ \l2XC ->
                  plet (plam $ \q s mq sizes k -> sizes2NN sizes $ \x _ -> k # (q + x * s) # (mq + x)) $ \l2XL ->
                    plet (plam $ \dtag sizes k -> sizes2NN sizes $ \x y -> k # (pdivisionCpu # dtag # x # y) # pif (dtag #<= 4) (linear2Sub 0 1 1 x y) y) $ \divRow ->
                      plet (plam $ \sizes k -> sizes2NN sizes $ \x y -> plet (pmaxI x y) $ \m -> k # (100788 + m * 420) # (1 + m)) $ \addSub ->
                        plet (plam $ \sizes k -> sizes3NN sizes $ \x y z -> k # linear3YZ 100181 726 719 x y z # linear3MaxYZ 0 1 x y z) $ \bitwise ->
                          let l2Add q s mq = plam $ \sizes k -> sizes2NN sizes $ \x y -> plet (x + y) $ \xy -> k # (c q + xy * c s) # (c mq + xy)
                              l2Eq q s off = plam $ \sizes k -> sizes2NN sizes $ \x y -> k # pif (x #== y) (c q + x * c s) (c off) # 1
                              l3YC q s mem = plam $ \sizes k -> sizes3NN sizes $ \_ y _ -> k # (c q + y * c s) # c mem
                           in pcaseInt
                            tag
                            [ addSub -- 0 addInteger
                            , addSub -- 1 subtractInteger
                            , plam $ \sizes k -> sizes2NN sizes $ \x y -> k # linear2Mul 90434 519 x y # linear2Add 0 1 x y -- 2 multiplyInteger
                            , divRow # 3 -- 3 divideInteger
                            , divRow # 4 -- 4 quotientInteger
                            , divRow # 5 -- 5 remainderInteger
                            , divRow # 6 -- 6 modInteger
                            , l2Min1 # 51775 # 558 -- 7 equalsInteger
                            , l2Min1 # 44749 # 541 -- 8 lessThanInteger
                            , l2Min1 # 43285 # 552 -- 9 lessThanEqualsInteger
                            , l2Add 1000 173 0 -- 10 appendByteString
                            , plam $ \sizes k -> sizes2NN sizes $ \x y -> k # linear2Y 72010 178 x y # linear2Add 0 1 x y -- 11 consByteString
                            , plam $ \sizes k -> sizes3NN sizes $ \x y z -> k # linear3Z 20467 1 x y z # 4 -- 12 sliceByteString
                            , c1 # 22100 # 10 -- 13 lengthOfByteString
                            , c2 # 13169 # 4 -- 14 indexByteString
                            , l2Eq 28755 75 30623 -- 15 equalsByteString
                            , l2Min1 # 28999 # 74 -- 16 lessThanByteString
                            , l2Min1 # 28999 # 74 -- 17 lessThanEqualsByteString
                            , l1C # 270652 # 22588 # 4 -- 18 sha2_256
                            , l1C # 1457325 # 64566 # 4 -- 19 sha3_256
                            , l1C # 201305 # 8356 # 4 -- 20 blake2b_256
                            , l3YC 53384111 14333 10 -- 21 verifyEd25519Signature
                            , l2Add 1000 59957 4 -- 22 appendString
                            , l2Eq 1000 60594 39184 -- 23 equalsString
                            , l1L # 1000 # 42921 # 4 # 2 -- 24 encodeUtf8
                            , l1L # 91189 # 769 # 4 # 2 -- 25 decodeUtf8
                            , c3 # 76049 # 1 -- 26 ifThenElse
                            , c2 # 61462 # 4 -- 27 chooseUnit
                            , c2 # 59498 # 32 -- 28 trace
                            , c1_32 # 141895 -- 29 fstPair
                            , c1_32 # 141992 -- 30 sndPair
                            , c3 # 132994 # 32 -- 31 chooseList
                            , c2 # 72362 # 32 -- 32 mkCons
                            , c1_32 # 83150 -- 33 headList
                            , c1_32 # 81663 -- 34 tailList
                            , c1_32 # 74433 -- 35 nullList
                            , plam $ \sizes k -> -- 36 chooseData
                                pnonEmpty sizes $ \a r1 ->
                                  pnonEmpty r1 $ \b r2 ->
                                    pnonEmpty r2 $ \c' r3 ->
                                      pnonEmpty r3 $ \d r4 ->
                                        pnonEmpty r4 $ \e r5 ->
                                          pnonEmpty r5 $ \f r6 ->
                                            pnoMore r6 $
                                              pguard (0 #<= a #&& 0 #<= b #&& 0 #<= c' #&& 0 #<= d #&& 0 #<= e #&& 0 #<= f) (k # 94375 # 32)
                            , c2 # 22151 # 32 -- 37 constrData
                            , c1_32 # 68246 -- 38 mapData
                            , c1_32 # 33852 -- 39 listData
                            , c1_32 # 15299 -- 40 iData
                            , c1_32 # 11183 -- 41 bData
                            , c1_32 # 24588 -- 42 unConstrData
                            , c1_32 # 24623 -- 43 unMapData
                            , c1_32 # 25933 -- 44 unListData
                            , c1_32 # 20744 -- 45 unIData
                            , c1_32 # 20142 -- 46 unBData
                            , l2Min1 # 898148 # 27279 -- 47 equalsData
                            , c2 # 11546 # 32 -- 48 mkPairData
                            , c1_32 # 7243 -- 49 mkNilData
                            , c1_32 # 7391 -- 50 mkNilPairData
                            , l1L # 955506 # 213312 # 0 # 2 -- 51 serialiseData
                            , c3 # 43053543 # 10 -- 52 verifyEcdsaSecp256k1Signature
                            , l3YC 43574283 26308 10 -- 53 verifySchnorrSecp256k1Signature
                            , c2 # 962335 # 18 -- 54 G1_add
                            , c1 # 267929 # 18 -- 55 G1_neg
                            , l2XC # 76433006 # 8868 # 18 -- 56 G1_scalarMul
                            , c2 # 442008 # 1 -- 57 G1_equal
                            , c1 # 2780678 # 6 -- 58 G1_compress
                            , c1 # 52948122 # 18 -- 59 G1_uncompress
                            , l2XC # 52538055 # 3756 # 18 -- 60 G1_hashToGroup
                            , c2 # 1995836 # 36 -- 61 G2_add
                            , c1 # 284546 # 36 -- 62 G2_neg
                            , l2XC # 158221314 # 26549 # 36 -- 63 G2_scalarMul
                            , c2 # 901022 # 1 -- 64 G2_equal
                            , c1 # 3227919 # 12 -- 65 G2_compress
                            , c1 # 74698472 # 36 -- 66 G2_uncompress
                            , l2XC # 166917843 # 4307 # 36 -- 67 G2_hashToGroup
                            , c2 # 254006273 # 72 -- 68 millerLoop
                            , c2 # 2174038 # 72 -- 69 mulMlResult
                            , c2 # 333849714 # 1 -- 70 finalVerify
                            , l1C # 2261318 # 64571 # 4 -- 71 keccak_256
                            , l1C # 207616 # 8310 # 4 -- 72 blake2b_224
                            , plam $ \sizes k -> sizes3NN sizes $ \x y z -> k # quadratic3Z 1293828 28716 63 x y z # constYOrLinearZ 0 1 x y z -- 73 integerToByteString
                            , plam $ \sizes k -> sizes2NN sizes $ \x y -> k # quadratic2Y 1006041 43623 251 x y # y -- 74 byteStringToInteger
                            , bitwise -- 75 andByteString
                            , bitwise -- 76 orByteString
                            , bitwise -- 77 xorByteString
                            , l1L # 107878 # 680 # 0 # 1 -- 78 complementByteString
                            , c2 # 95336 # 1 -- 79 readBit
                            , plam $ \sizes k -> sizes3NN sizes $ \x y z -> k # linear3Y 281145 18848 x y z # linear3X 0 1 x y z -- 80 writeBits
                            , l2XL # 180194 # 159 # 1 -- 81 replicateByte
                            , l2XL # 158519 # 8942 # 0 -- 82 shiftByteString
                            , l2XL # 159378 # 8813 # 0 -- 83 rotateByteString
                            , l1C # 107490 # 3298 # 1 -- 84 countSetBits
                            , l1C # 106057 # 655 # 1 -- 85 findFirstSetBit
                            , l1C # 1964219 # 24520 # 3 -- 86 ripemd_160
                            ]

-- PV11 and combined budgets -----------------------------------------------------

{- | @pv11_builtin_budget_v1(tag, sizes)@ for tags @87..100@, handed on as
@(cpu, memory)@, saturated at @2^63 - 1@. Fails on tags outside @87..100@
(where Aiken's @(tag + 6) % 13@ wraps; callers route only @87..100@ here).
-}
ppv11BuiltinBudget :: Term s (PInteger :--> PBuiltinList PInteger :--> BudgetK r :--> r)
ppv11BuiltinBudget = phoistAcyclic $ plam $ \tag ->
  plet (plam $ \cq cs mq ms sizes k -> pnonEmpty sizes $ \s _ -> k # (psaturated # (cq + s * cs)) # (psaturated # (mq + s * ms))) $ \lin0 ->
    let const0 cpu mem = plam $ \sizes k -> pnonEmpty sizes $ \_ _ -> k # c cpu # c mem
        linAt idx cq cs mq ms = plam $ \sizes k -> plet (pat idx sizes) $ \s -> k # (psaturated # (c cq + s * c cs)) # (psaturated # (c mq + s * c ms))
     in pcaseInt
          (tag - 87)
          [ plam $ \sizes k -> -- 87 expModInteger
              psizes3 sizes $ \x y z ->
                plet (607153 + 231697 * y * z + 53144 * y * z * z) $ \cost ->
                  k # (psaturated # pif (z #< x) (cost + pdiv # cost # 2) cost) # (psaturated # z)
          , lin0 # 116711 # 1957 # 4 # 0 -- 88 dropList
          , const0 231883 10 -- 89 lengthOfArray
          , lin0 # 1000 # 24838 # 7 # 1 -- 90 listToArray
          , const0 232010 32 -- 91 indexArray
          , lin0 # 321837444 # 25087669 # 18 # 0 -- 92 G1_multiScalarMul
          , lin0 # 617887431 # 67302824 # 36 # 0 -- 93 G2_multiScalarMul
          , linAt 3 356924 18413 45 21 -- 94 insertCoin
          , linAt 2 219951 9444 1 0 -- 95 lookupCoin
          , plam $ \sizes k -> -- 96 unionValue
              psizes2 sizes $ \x y ->
                k # (psaturated # (1000 + 172116 * x + 183150 * y + 6 * x * y)) # (psaturated # (24 + (x + y) * 21))
          , plam $ \sizes k -> -- 97 valueContains
              psizes2 sizes $ \x y ->
                k # (psaturated # pif (x #< y) 213283 (618401 + 1998 * x + 28258 * y)) # 1
          , lin0 # 1000 # 38159 # 2 # 22 -- 98 valueData
          , plam $ \sizes k -> -- 99 unValueData
              pnonEmpty sizes $ \s _ ->
                k # (psaturated # (1000 + s * (95933 + s))) # (psaturated # (1 + s * 11))
          , linAt 1 1000 277577 12 21 -- 100 scaleValue
          ]

-- | Verifies a list of integers has length @expected@ and every item @>= 0@ in one walk.
pcheckLenNonNeg :: Term s (PInteger :--> PBuiltinList PInteger :--> PBool)
pcheckLenNonNeg = phoistAcyclic $ pfix $ \self -> plam $ \n xs ->
  pcaseList xs (n #== 0) $ \x rest -> 0 #<= x #&& self # (n - 1) # rest

-- | @builtin_budget_v1(tag, sizes)@ for tags @0..100@, handed on as @(cpu, memory)@.
pbuiltinBudget :: Term s (PInteger :--> PBuiltinList PInteger :--> BudgetK r :--> r)
pbuiltinBudget = phoistAcyclic $ plam $ \tag sizes k ->
  pif
    (86 #< tag)
    (pguard (pcheckLenNonNeg # (ppv11ArgumentCount # tag) # sizes) (ppv11BuiltinBudget # tag # sizes # k))
    (ppv10BuiltinBudget # tag # sizes # k)

-- Builtin cost sizes and witness budgets ----------------------------------------

-- | @bit_length_v1(size)@: 0 for 0, else @floor(log2 size) + 1@. Defined for @size >= 0@.
pbitLength :: Term s (PInteger :--> PInteger)
pbitLength = phoistAcyclic $ pfix $ \self -> plam $ \n ->
  pif (n #< 2) n (1 + self # (pdiv # n # 2))

-- | Validates a canonical Value token map while returning its token count.
pcanonicalTokenCount :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PBool :--> PByteString :--> PInteger :--> PInteger)
pcanonicalTokenCount = phoistAcyclic $ pfix $ \self -> plam $ \entries first prev acc ->
  pcaseList entries acc $ \entry rest ->
    punpair entry $ \tokD qtyD ->
      plet (pasByteStr # tokD) $ \tok ->
        plet (pasInt # qtyD) $ \qty ->
          pguard
            ( plengthBS # tok #<= pconstant maxValueKeyBytes
                #&& (first #|| prev #< tok)
                #&& pinvert (qty #== 0)
                #&& pconstant minValueQuantity #<= qty
                #&& qty #<= pconstant maxValueQuantity
            )
            (self # rest # pconstant False # tok # (acc + 1))

{- | @value_max_depth_v1(value)@: bit length of currency count plus bit length
of the largest token map. For a @ValueConstant@ (@9f 0d ff@), validates
canonicity and computes both counts in a single pass without decoding the
type CBOR or walking the map twice; other constant types fall back to
'pconstantPayloadOf'.
-}
pvalueMaxDepth :: Term s (PData :--> PInteger)
pvalueMaxDepth = phoistAcyclic $ plam $ \value ->
  pats [0, 1] (pconstrFields (pconstantWitnessOf # value)) $ \case
    [typeCborD, payloadCborD] ->
      pif
        (pasByteStr # typeCborD #== pconstant "\x9f\x0d\xff")
        ( ( pfix $ \self -> plam $ \cs first prev count largest ->
              pcaseList cs (pbitLength # count + pbitLength # largest) $ \cur rest ->
                punpair cur $ \polD tokensD ->
                  plet (pasByteStr # polD) $ \pol ->
                    pguard (plengthBS # pol #<= pconstant maxValueKeyBytes #&& (first #|| prev #< pol)) $
                      plet (pasMap # tokensD) $ \inner ->
                        pnonEmpty inner $ \_ _ ->
                          plet (pcanonicalTokenCount # inner # pconstant True # pconstant "" # 0) $ \tokens ->
                            self # rest # pconstant False # pol # (count + 1) # pmaxI largest tokens
          )
            # (pasMap # (pdecodeConstantPayload # (pasByteStr # payloadCborD)))
            # pconstant True
            # pconstant ""
            # 0
            # 0
        )
        ( ( pfix $ \self -> plam $ \cs count largest ->
              pcaseList cs (pbitLength # count + pbitLength # largest) $ \cur rest ->
                punpair cur $ \_ tokensD ->
                  plet (plengthOf # (pasMap # tokensD)) $ \tokens ->
                    self # rest # (count + 1) # pmaxI largest tokens
          )
            # (pasMap # (pconstantPayloadOf # value))
            # 0
            # 0
        )
    _ -> perror

-- | Node count of one @Data@ value.
pdataNodeCountOne :: Term s (PData :--> PInteger)
pdataNodeCountOne = phoistAcyclic $ pfix $ \self -> plam $ \d ->
  plet (pfix $ \go -> plam $ \xs -> pcaseList xs 0 (\x rest -> self # x + go # rest)) $ \goList ->
    1
      + pforce
        ( pchooseData
            # d
            # pdelay (goList # (pconstrFields d))
            # pdelay
              ( (pfix $ \go -> plam $ \ps -> pcaseList ps 0 (\e rest -> punpair e (\k v -> self # k + self # v) + go # rest))
                  # (pasMap # d)
              )
            # pdelay (goList # (pasList # d))
            # pdelay 0
            # pdelay 0
        )

-- | @data_node_count_v1(items)@.
pdataNodeCount :: Term s (PBuiltinList PData :--> PInteger)
pdataNodeCount = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs 0 $ \d rest -> pdataNodeCountOne # d + self # rest

ints :: [Term s PInteger] -> Term s (PBuiltinList PInteger)
ints = foldr (\x xs -> pconsBuiltin # x # xs) (pcon PNil)

-- | @standard_cost_sizes_v1(arguments)@.
pstandardSizes :: Term s (PBuiltinList PData :--> PBuiltinList PInteger)
pstandardSizes = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) $ \x rest -> pconsBuiltin # (pvalueMemorySize # x) # (self # rest)

-- | @pv11_cost_sizes_v1(tag, arguments)@.
ppv11CostSizes :: Term s (PInteger :--> PBuiltinList PData :--> PBuiltinList PInteger)
ppv11CostSizes = phoistAcyclic $ plam $ \tag arguments ->
  let listLen v = plengthOf # (pasList # (pconstantPayloadOf # v))
   in pif
        (87 #<= tag #&& tag #<= 100)
        ( pcaseInt
            (tag - 87)
            [ pstandardSizes # arguments -- 87 expModInteger
            , exactly 2 arguments (\case [count, _] -> ints [pliteralCostSize # (pinteger # count), 0]; _ -> perror) -- 88 dropList
            , pconstant [0] -- 89 lengthOfArray
            , exactly 1 arguments (\case [source] -> ints [listLen source]; _ -> perror) -- 90 listToArray
            , pconstant [0, 0] -- 91 indexArray
            , exactly 2 arguments (\case [scalars, _] -> ints [listLen scalars, 0]; _ -> perror) -- 92 G1_multiScalarMul
            , exactly 2 arguments (\case [scalars, _] -> ints [listLen scalars, 0]; _ -> perror) -- 93 G2_multiScalarMul
            , exactly 4 arguments (\case [_, _, _, v] -> ints [0, 0, 0, pvalueMaxDepth # v]; _ -> perror) -- 94 insertCoin
            , exactly 3 arguments (\case [_, _, v] -> ints [0, 0, pvalueMaxDepth # v]; _ -> perror) -- 95 lookupCoin
            , pstandardSizes # arguments -- 96 unionValue
            , pstandardSizes # arguments -- 97 valueContains
            , pstandardSizes # arguments -- 98 valueData
            , exactly 1 arguments (\case [source] -> ints [pdataNodeCountOne # (pconstantPayloadOf # source)]; _ -> perror) -- 99 unValueData
            , exactly 2 arguments (\case [_, v] -> ints [0, pvalueMemorySize # v]; _ -> perror) -- 100 scaleValue
            ]
        )
        (pstandardSizes # arguments)

-- | @direct_builtin_budget_v1(tag, arguments)@ for tags @0..86@.
pdirectBuiltinBudget :: Term s (PInteger :--> PBuiltinList PData :--> BudgetK r :--> r)
pdirectBuiltinBudget = phoistAcyclic $ plam $ \tag arguments k ->
  ppv10BuiltinBudget # tag # (pbuiltinCostSizes # tag # arguments) # k

-- | @staged_builtin_budget_v1(tag, arguments, result)@ for tags @0..86@.
pstagedBuiltinBudget :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> BudgetK r :--> r)
pstagedBuiltinBudget = phoistAcyclic $ plam $ \tag arguments result k ->
  pif
    (tag #== 82 #|| tag #== 83)
    ( exactly 2 arguments $ \case
        [source, _] ->
          plet (pvalueMemorySize # source) $ \s ->
            k # pif (tag #== 82) (158519 + s * 8942) (159378 + s * 8813) # s
        _ -> perror
    )
    ( pif
        (tag #== 73)
        ( exactly 3 arguments $ \case
            [endianness, _, input] ->
              pevaluated (pvalueMemorySize # endianness) $
                plet (pvalueMemorySize # result) $ \y ->
                  plet (pvalueMemorySize # input) $ \z ->
                    k # quadratic3Z 1293828 28716 63 0 y z # constYOrLinearZ 0 1 0 y z
            _ -> perror
        )
        (pdirectBuiltinBudget # tag # arguments # k)
    )

{- | Validator-internal @staged_builtin_budget_v1(tag, arguments, result)@
extending 'pstagedBuiltinBudget' with O(1) semantic costing for @trace@ (28),
@lengthOfArray@ (89), @listToArray@ (90, using authenticated @result.memory@
checked against @ListData.items_count@ in @cek_core_semantic_list_select@), and
@valueData@ (98, using authenticated @ValueConstant.memory@). Keeps saturation
inline in the PV11 branch to add zero top-level hoists.
-}
pstagedBuiltinBudgetV2 :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> BudgetK r :--> r)
pstagedBuiltinBudgetV2 = phoistAcyclic $ plam $ \tag arguments result k ->
  pif
    (tag #<= 72)
    ( pif
        (tag #== 28)
        ( exactly 2 arguments $ \case
            [msg, _] -> pevaluated (pvalueMemorySize # msg) (k # 59498 # 32)
            _ -> perror
        )
        (pdirectBuiltinBudget # tag # arguments # k)
    )
    ( pif
        (tag #<= 86)
        ( pif
            (tag #== 82 #|| tag #== 83)
            ( exactly 2 arguments $ \case
                [source, _] ->
                  plet (pvalueMemorySize # source) $ \s ->
                    k # pif (tag #== 82) (158519 + s * 8942) (159378 + s * 8813) # s
                _ -> perror
            )
            ( pif
                (tag #== 73)
                ( exactly 3 arguments $ \case
                    [endianness, _, input] ->
                      pevaluated (pvalueMemorySize # endianness) $
                        plet (pvalueMemorySize # result) $ \y ->
                          plet (pvalueMemorySize # input) $ \z ->
                            k # quadratic3Z 1293828 28716 63 0 y z # constYOrLinearZ 0 1 0 y z
                    _ -> perror
                )
                (pdirectBuiltinBudget # tag # arguments # k)
            )
        )
        ( plet (plam $ \x -> pminI x 9223372036854775807) $ \sat ->
            plet (plam $ \n -> sat # (1000 + n)) $ \sat1k ->
              pif
                (tag #== 89)
                (exactly 1 arguments $ \case [_] -> k # 231883 # 10; _ -> perror)
                ( pif
                    (tag #== 90)
                    ( exactly 1 arguments $ \case
                        [_] ->
                          plet (pvalueMemorySize # result) $ \n ->
                            k # (sat1k # (n * 24838)) # (sat # (7 + n))
                        _ -> perror
                    )
                    ( pguard (tag #== 98) $
                        exactly 1 arguments $ \case
                          [v] ->
                            plet (pvalueMemorySize # v) $ \s ->
                              k # (sat1k # (s * 38159)) # (sat # (2 + s * 22))
                          _ -> perror
                    )
                )
        )
    )

-- | Evaluates @pvalueMemorySize@ over a remaining list (for tag 98 trailing args).
pforceMemories :: Term s (PBuiltinList PData :--> PUnit)
pforceMemories = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pconstant ()) $ \x rest -> pevaluated (pvalueMemorySize # x) (self # rest)

-- | Single-call memory size of a @ConstantValue@ (tag 0), avoiding the extra
-- @pcaseInt@ arms of 'pvalueMemorySize' and avoiding a nested 'pconstantWitnessOf' call.
pconstValueMemorySize :: Term s (PData :--> PInteger)
pconstValueMemorySize = phoistAcyclic $ plam $ \v ->
  pconstr v $ \i fs -> pcaseInt i [pconstantMemorySize # pat 0 fs]

{- | @pv11_direct_budget_v1(tag, arguments)@ for tags @87..100@, fused to avoid
allocating the intermediate size list. When @forValidator@ is @True@, uses
'pconstValueMemorySize' (PV11 arguments are strictly @ConstantValue@) and
enforces @exactly 1@ on @valueData@ (tag 98, already arity-checked by
@cek_core_builtin_roots@).
-}
ppv11DirectBudgetWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> BudgetK r :--> r)
ppv11DirectBudgetWith forValidator = phoistAcyclic $ plam $ \tag arguments k ->
  let listLen v = plengthOf # (pasList # (pconstantPayloadOf # v))
      valMem v = (if forValidator then pconstValueMemorySize else pvalueMemorySize) # v
      out' cpu mem = k # (psaturated # cpu) # (psaturated # mem)
      lin' cq cs mq ms s = out' (c cq + s * c cs) (c mq + s * c ms)
   in pcaseInt
        (tag - 87)
        [ exactly 3 arguments $ \case -- 87 expModInteger
            [a0, a1, a2] ->
              plet (valMem a0) $ \x ->
                plet (valMem a1) $ \y ->
                  plet (valMem a2) $ \z ->
                    plet (607153 + 231697 * y * z + 53144 * y * z * z) $ \cost ->
                      out' (pif (z #< x) (cost + pdiv # cost # 2) cost) z
            _ -> perror
        , exactly 2 arguments $ \case -- 88 dropList
            [count, _] -> lin' 116711 1957 4 0 (pliteralCostSize # (pinteger # count))
            _ -> perror
        , k # 231883 # 10 -- 89 lengthOfArray
        , exactly 1 arguments $ \case -- 90 listToArray
            [source] -> lin' 1000 24838 7 1 (listLen source)
            _ -> perror
        , k # 232010 # 32 -- 91 indexArray
        , exactly 2 arguments $ \case -- 92 G1_multiScalarMul
            [scalars, _] -> lin' 321837444 25087669 18 0 (listLen scalars)
            _ -> perror
        , exactly 2 arguments $ \case -- 93 G2_multiScalarMul
            [scalars, _] -> lin' 617887431 67302824 36 0 (listLen scalars)
            _ -> perror
        , exactly 4 arguments $ \case -- 94 insertCoin
            [_, _, _, v] -> lin' 356924 18413 45 21 (pvalueMaxDepth # v)
            _ -> perror
        , exactly 3 arguments $ \case -- 95 lookupCoin
            [_, _, v] -> lin' 219951 9444 1 0 (pvalueMaxDepth # v)
            _ -> perror
        , exactly 2 arguments $ \case -- 96 unionValue
            [a0, a1] ->
              plet (valMem a0) $ \x ->
                plet (valMem a1) $ \y ->
                  out' (1000 + 172116 * x + 183150 * y + 6 * x * y) (24 + (x + y) * 21)
            _ -> perror
        , exactly 2 arguments $ \case -- 97 valueContains
            [a0, a1] ->
              plet (valMem a0) $ \x ->
                plet (valMem a1) $ \y ->
                  k # (psaturated # pif (x #< y) 213283 (618401 + 1998 * x + 28258 * y)) # 1
            _ -> perror
        , if forValidator -- 98 valueData
            then
              exactly 1 arguments $ \case
                [a0] -> lin' 1000 38159 2 22 (valMem a0)
                _ -> perror
            else
              pnonEmpty arguments $ \a0 rest ->
                plet (valMem a0) $ \s ->
                  pevaluated (pforceMemories # rest) (lin' 1000 38159 2 22 s)
        , exactly 1 arguments $ \case -- 99 unValueData
            [source] ->
              plet (pdataNodeCountOne # (pconstantPayloadOf # source)) $ \s ->
                out' (1000 + s * (95933 + s)) (1 + s * 11)
            _ -> perror
        , exactly 2 arguments $ \case -- 100 scaleValue
            [_, v] -> lin' 1000 277577 12 21 (valMem v)
            _ -> perror
        ]

ppv11DirectBudget :: Term s (PInteger :--> PBuiltinList PData :--> BudgetK r :--> r)
ppv11DirectBudget = ppv11DirectBudgetWith False

-- | Validator-internal @pv11_direct_budget_v1@ for @cek_core_pv11_budget.main@.
ppv11DirectBudgetFast :: Term s (PInteger :--> PBuiltinList PData :--> BudgetK r :--> r)
ppv11DirectBudgetFast = ppv11DirectBudgetWith True

-- | @pv11_failure_budget_v1(tag, arguments)@ for tags @87..100@.
ppv11FailureBudget :: Term s (PInteger :--> PBuiltinList PData :--> BudgetK r :--> r)
ppv11FailureBudget = phoistAcyclic $ plam $ \tag arguments k ->
  pif
    (tag #== 91)
    ( exactly 2 arguments $ \case
        [_, index] -> pif (poutsideInt64 # (pinteger # index)) (k # 0 # 0) (k # 232010 # 32)
        _ -> perror
    )
    (ppv11DirectBudget # tag # arguments # k)

-- | Validator-internal @pv11_failure_budget_v1@ for @cek_core_pv11_budget.main@.
ppv11FailureBudgetFast :: Term s (PInteger :--> PBuiltinList PData :--> BudgetK r :--> r)
ppv11FailureBudgetFast = phoistAcyclic $ plam $ \tag arguments k ->
  pif
    (tag #== 91)
    ( exactly 2 arguments $ \case
        [_, index] -> pif (poutsideInt64 # (pinteger # index)) (k # 0 # 0) (k # 232010 # 32)
        _ -> perror
    )
    (ppv11DirectBudgetFast # tag # arguments # k)

{- | @authenticated_builtin_failure_budget(tag, arguments)@. For tags 59, 66
and 73 decodes the checked argument once rather than decoding it again inside
@direct_builtin_budget_v1@.
-}
pauthenticatedBuiltinFailureBudget :: Term s (PInteger :--> PBuiltinList PData :--> BudgetK r :--> r)
pauthenticatedBuiltinFailureBudget = phoistAcyclic $ plam $ \tag arguments k ->
  pif
    (tag #== 59)
    ( exactly 1 arguments $ \case
        [source] -> pif (plengthBS # (pbytes # source) #== 48) (k # 52948122 # 18) (k # 0 # 0)
        _ -> perror
    )
    $ pif
      (tag #== 66)
      ( exactly 1 arguments $ \case
          [source] -> pif (plengthBS # (pbytes # source) #== 96) (k # 74698472 # 36) (k # 0 # 0)
          _ -> perror
      )
      $ pif
        (tag #== 73)
        ( exactly 3 arguments $ \case
            [endianness, width, input] ->
              plet (pinteger # width) $ \w ->
                pif
                  (0 #<= w #&& w #<= 8192)
                  ( pevaluated (pvalueMemorySize # endianness) $
                      plet (pwidthCostSize # w) $ \y ->
                        plet (pvalueMemorySize # input) $ \z ->
                          k # quadratic3Z 1293828 28716 63 0 y z # constYOrLinearZ 0 1 0 y z
                  )
                  (k # 0 # 0)
            _ -> perror
        )
        ( pif
            ( (3 #<= tag #&& tag #<= 6)
                #|| tag #== 21
                #|| tag #== 52
                #|| tag #== 53
                #|| tag #== 56
                #|| tag #== 60
                #|| tag #== 63
                #|| tag #== 67
            )
            (pdirectBuiltinBudget # tag # arguments # k)
            (k # 0 # 0)
        )
