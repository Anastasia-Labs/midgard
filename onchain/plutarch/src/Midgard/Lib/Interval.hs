{- | The transaction's validity range, read as Aiken's
@validity_range_normalization.normalize_time_range@ reads it: an exclusive
bound is moved one millisecond inward, and a finite lower bound at or past a
finite upper one is no range at all.
-}
module Midgard.Lib.Interval (
  pbound,
  pentirelyAfter,
  pclosedBounds,
  pclosedUpperBound,
  plowerBound,
  pupperBound,
) where

import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrFields, pguard, pnonEmpty, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | The parts of a bound @Constr 0 [extended, closure]@: the index of the
extended time (0 negative infinity, 1 finite, 2 positive infinity), its fields,
and whether the bound is inclusive.
-}
pbound :: Term s PData -> (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PBool -> Term s b) -> Term s b
pbound bound k =
  pnonEmpty (pconstrFields bound) $ \extended afterExtended ->
    pconstr extended $ \tag fields ->
      k tag fields (pconstr (pat 0 afterExtended) $ \closure _ -> closure #== 1)

{- | The inclusive bounds of a range with two finite bounds that is at most
the given length: @utils.get_inclusive_bounds_of_a_bounded_validity_range@.
Any other range fails the script.
-}
pclosedBounds :: Integer -> Term s PData -> (Term s PInteger -> Term s PInteger -> Term s b) -> Term s b
pclosedBounds maxLength range k =
  pnonEmpty (pconstrFields range) $ \lowerBound afterLower ->
    pbound lowerBound $ \lowerTag lowerFields lowerInclusive ->
      pbound (pat 0 afterLower) $ \upperTag upperFields upperInclusive ->
        pguard (lowerTag #== 1 #&& upperTag #== 1) $
          plet (pasInt # pat 0 lowerFields + pif lowerInclusive 0 1) $ \lower ->
            plet (pasInt # pat 0 upperFields - pif upperInclusive 0 1) $ \upper ->
              pguard (lower #< upper #&& upper - lower #<= pconstant maxLength) (k lower upper)

-- | The inclusive upper bound of such a range.
pclosedUpperBound :: Integer -> Term s PData -> Term s PInteger
pclosedUpperBound maxLength range = pclosedBounds maxLength range (\_ upper -> upper)

{- | The inclusive lower bound of a range whose lower bound is finite and
whose upper bound is positive infinity or finite and past it:
@utils.get_inclusive_lower_bound_of_interval@. Any other range fails.
-}
plowerBound :: Term s PData -> Term s PInteger
plowerBound range =
  pnonEmpty (pconstrFields range) $ \lowerBound afterLower ->
    pbound lowerBound $ \lowerTag lowerFields lowerInclusive ->
      pguard (lowerTag #== 1) $
        plet (pasInt # pat 0 lowerFields + pif lowerInclusive 0 1) $ \lower ->
          pbound (pat 0 afterLower) $ \upperTag upperFields upperInclusive ->
            pcaseInt
              upperTag
              [ perror
              , pguard (lower #< pasInt # pat 0 upperFields - pif upperInclusive 0 1) lower
              , lower
              ]

{- | The inclusive upper bound of a range whose upper bound is finite and
whose lower bound is negative infinity or finite and before it. Any other
range fails.
-}
pupperBound :: Term s PData -> Term s PInteger
pupperBound range =
  pnonEmpty (pconstrFields range) $ \lowerBound afterLower ->
    pbound (pat 0 afterLower) $ \upperTag upperFields upperInclusive ->
      pguard (upperTag #== 1) $
        plet (pasInt # pat 0 upperFields - pif upperInclusive 0 1) $ \upper ->
          pbound lowerBound $ \lowerTag lowerFields lowerInclusive ->
            pcaseInt
              lowerTag
              [ upper
              , pguard (pasInt # pat 0 lowerFields + pif lowerInclusive 0 1 #< upper) upper
              ]

{- | @interval.is_entirely_after(range, point)@: the lower bound is finite and
past the point (at it, when exclusive), or positive infinity.
-}
pentirelyAfter :: Term s PData -> Term s PInteger -> Term s PBool
pentirelyAfter range point =
  pbound (pat 0 (pconstrFields range)) $ \tag fields inclusive ->
    pcaseInt tag [pconstant False, point #< pasInt # pat 0 fields + pif inclusive 0 1, pconstant True]
