{- | The cost-model arithmetic of @onchain/aiken/lib/midgard/cek-cost-v1.ak@:
the shapes of Plutus V3 costing functions, and the division builtins' row.

Aiken's helpers take the argument sizes as a list and destructure it with
@one@, @two@ or @three@, which fail unless the list has exactly that many
sizes; the cost tables call them twice per builtin (CPU and memory). Here
'psizes1' to 'psizes3' destructure the list once, failing as those do, and
the shapes are functions of the sizes themselves.
-}
module Midgard.Lib.Cek.Cost (
  -- * Sizes
  psizes1,
  psizes2,
  psizes3,

  -- * Shapes
  pmaxI,
  pminI,
  linear1,
  linear2X,
  linear2Y,
  linear2Add,
  linear2Mul,
  linear2Sub,
  linear2Min,
  linear2Max,
  linearOnEqual,
  linear3Y,
  linear3Z,
  linear3YZ,
  quadratic2Y,
  quadratic3Z,

  -- * Division
  pdivisionCpu,
  pdivisionBudget,
) where

import Midgard.Lib.Data (pcaseList, pguard, pnonEmpty, pnoMore, (#&&), (#||))
import Plutarch.Prelude hiding ((#&&), (#||))

-- Sizes -------------------------------------------------------------------------

-- | @one(sizes)@: exactly one size.
psizes1 :: Term s (PBuiltinList PInteger) -> (Term s PInteger -> Term s r) -> Term s r
psizes1 sizes k = pnonEmpty sizes $ \x rest -> pnoMore rest (k x)

-- | @two(sizes)@: exactly two sizes.
psizes2 :: Term s (PBuiltinList PInteger) -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
psizes2 sizes k = pnonEmpty sizes $ \x rest -> psizes1 rest (k x)

-- | @three(sizes)@: exactly three sizes.
psizes3 :: Term s (PBuiltinList PInteger) -> (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
psizes3 sizes k = pnonEmpty sizes $ \x rest -> psizes2 rest (k x)

-- Shapes ------------------------------------------------------------------------

-- | @max(left, right)@ and @min(left, right)@ of bound terms.
pmaxI, pminI :: Term s PInteger -> Term s PInteger -> Term s PInteger
pmaxI a b = pif (b #< a) a b
pminI a b = pif (a #< b) a b

c :: Integer -> Term s PInteger
c = pconstant

-- | @linear1(quote, slope, x)@.
linear1 :: Integer -> Integer -> Term s PInteger -> Term s PInteger
linear1 quote slope x = c quote + x * c slope

-- | @linear2_x@, @linear2_y@, @linear2_add@, @linear2_mul@ of the two sizes.
linear2X, linear2Y, linear2Add, linear2Mul, linear2Min, linear2Max :: Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger
linear2X quote slope x _ = linear1 quote slope x
linear2Y quote slope _ y = linear1 quote slope y
linear2Add quote slope x y = c quote + (x + y) * c slope
linear2Mul quote slope x y = c quote + x * y * c slope
linear2Min quote slope x y = linear1 quote slope (pminI x y)
linear2Max quote slope x y = linear1 quote slope (pmaxI x y)

-- | @linear2_sub(quote, slope, minimum, sizes)@.
linear2Sub :: Integer -> Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger
linear2Sub quote slope minimum x y = plet (x - y) $ \d -> linear1 quote slope (pmaxI (c minimum) d)

-- | @linear_on_equal(quote, slope, constant, sizes)@.
linearOnEqual :: Integer -> Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger
linearOnEqual quote slope constant x y = pif (x #== y) (linear1 quote slope x) (c constant)

-- | @linear3_y@, @linear3_z@ of the three sizes.
linear3Y, linear3Z :: Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
linear3Y quote slope _ y _ = linear1 quote slope y
linear3Z quote slope _ _ z = linear1 quote slope z

-- | @linear3_y_z(quote, y_slope, z_slope, sizes)@.
linear3YZ :: Integer -> Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
linear3YZ quote ySlope zSlope _ y z = c quote + y * c ySlope + z * c zSlope

-- | @quadratic2_y(x0, x1, x2, sizes)@ and @quadratic3_z@: of a bound size.
quadratic2Y :: Integer -> Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger
quadratic2Y x0 x1 x2 _ y = c x0 + c x1 * y + c x2 * y * y

quadratic3Z :: Integer -> Integer -> Integer -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
quadratic3Z x0 x1 x2 _ _ z = c x0 + c x1 * z + c x2 * z * z

-- Division ----------------------------------------------------------------------

{- | @division_cpu(tag, [x, y])@: the variant-E quadratic over the larger and
the smaller size, at least 85,848, except that quotientInteger (4) and
remainderInteger (5) cost the constant when the dividend is the smaller.
-}
pdivisionCpu :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger)
pdivisionCpu = phoistAcyclic $ plam $ \tag x y ->
  pif
    (x #< y #&& (tag #== 4 #|| tag #== 5))
    85848
    ( plet (pmaxI x y) $ \a ->
        plet (pminI x y) $ \b ->
          pmaxI 85848 (123203 + 1716 * a + 7305 * b + 57 * a * a + 960 * a * b - 900 * b * b)
    )

{- | @division_budget_v1(tag, sizes)@ handed on as CPU and memory: a tag from
3 to 6 and exactly two sizes, each at least 0. Memory is
@linear2_sub(0, 1, 1)@ for divideInteger and quotientInteger, the divisor's
size for the other two.
-}
pdivisionBudget :: Term s PInteger -> Term s (PBuiltinList PInteger) -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdivisionBudget tag sizes k =
  pguard (3 #<= tag #&& tag #<= 6 #&& pallNonNegative # sizes) $
    psizes2 sizes $ \x y ->
      k (pdivisionCpu # tag # x # y) (pif (tag #<= 4) (linear2Sub 0 1 1 x y) y)

-- | @list.all(sizes, fn(size) { size >= 0 })@.
pallNonNegative :: Term s (PBuiltinList PInteger :--> PBool)
pallNonNegative = phoistAcyclic $ pfix $ \self -> plam $ \xs -> pcaseList xs (pconstant True) (\x rest -> 0 #<= x #&& self # rest)
