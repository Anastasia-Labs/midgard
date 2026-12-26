{- | The shape check Aiken makes when it casts @Data@ to a type.

Aiken checks a handler's redeemer, and every @expect x: T = data@, in full
before any field is read: the constructor index must name a constructor, the
field count must be exact, and every field must have its own shape, read or
not. (A spend handler's typed datum is not checked at all.)

A port does NOT repeat that check. It reads the fields it uses, and reading
them is what refuses a redeemer whose used parts are wrong. 'pcast' is for the
one place where the shape of data the validator does not otherwise read is
itself what keeps a transaction safe; every use carries a comment naming the
exploit its absence would allow.

@tests/Validators/CastProbe.hs@ holds this module to the pinned Aiken
compiler, so that what Aiken refuses for shape alone is known exactly.
-}
module Midgard.Lib.Cast (
  Shape (..),
  option,
  record,
  pcast,
  pthen,
) where

import Midgard.Lib.Data (pcaseInt, pcaseList, pconstr, pnonEmpty, punpair)
import Plutarch.Internal.Case (punsafeCase)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | The shape of an Aiken type as @Data@.
data Shape
  = -- | @Int@
    SInt
  | -- | @ByteArray@, and every alias of it (hashes, policy ids, asset names)
    SBytes
  | -- | @Data@: any value
    SData
  | -- | @Bool@
    SBool
  | -- | @List<a>@
    SList Shape
  | -- | @Pairs<k, v>@. Duplicate and unsorted keys pass, as they do in Aiken.
    SPairs Shape Shape
  | -- | A tuple: a list of exactly these elements
    STuple [Shape]
  | -- | A type with these constructors, in declaration order, each with
    -- exactly these fields
    SConstrs [[Shape]]

-- | @Option<a>@
option :: Shape -> Shape
option a = SConstrs [[a], []]

-- | A type with a single constructor
record :: [Shape] -> Shape
record fields = SConstrs [fields]

-- | Evaluates a check, then the rest. A failing check fails the script.
pthen :: Term s PUnit -> Term s b -> Term s b
pthen check rest = punsafeCase check [popaque rest]

-- | Unit when the data has the shape; the script fails otherwise.
pcast :: Shape -> Term s PData -> Term s PUnit
pcast shape d = case shape of
  SData -> pconstant ()
  SInt -> pforced (pasInt # d)
  SBytes -> pforced (pasByteStr # d)
  SBool -> pconstr d $ \tag fields -> pcaseInt tag [pfields [] fields, pfields [] fields]
  SConstrs alternatives ->
    pconstr d $ \tag fields -> pcaseInt tag [pfields alternative fields | alternative <- alternatives]
  STuple elements -> pfields elements (pasList # d)
  SList SData -> pforced (pasList # d)
  SList element -> peach element # (pasList # d)
  SPairs SData SData -> pforced (pasMap # d)
  SPairs key value -> peachPair key value # (pasMap # d)

-- | Evaluates a term for its failure alone.
pforced :: Term s a -> Term s PUnit
pforced term = plam (\_ -> pconstant ()) # term

-- | Exactly these fields, in order, and nothing after them.
pfields :: [Shape] -> Term s (PBuiltinList PData) -> Term s PUnit
pfields [] fields = pcaseList fields (pconstant ()) (\_ _ -> perror)
pfields (shape : rest) fields =
  pnonEmpty fields $ \field remaining -> pcast shape field `pthen` pfields rest remaining

peach :: Shape -> Term s (PBuiltinList PData :--> PUnit)
peach element = pfix $ \self -> plam $ \elements ->
  pcaseList elements (pconstant ()) $ \x rest -> pcast element x `pthen` (self # rest)

peachPair :: Shape -> Shape -> Term s (PBuiltinList (PBuiltinPair PData PData) :--> PUnit)
peachPair key value = pfix $ \self -> plam $ \entries ->
  pcaseList entries (pconstant ()) $ \entry rest ->
    punpair entry $ \k v -> pcast key k `pthen` (pcast value v `pthen` (self # rest))
