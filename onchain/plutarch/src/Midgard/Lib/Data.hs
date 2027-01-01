{- | Destructuring of builtin lists, pairs and @Data@ by UPLC @case@.

From protocol version 11 a @case@ on a builtin list or pair binds its parts in
one machine step. That is about a third of the cost of @headList@ with
@tailList@ or of @fstPair@ with @sndPair@, so every accessor here is a @case@;
@dropList@ takes over only where it is cheaper than a chain of them.
-}
module Midgard.Lib.Data (
  pnonEmpty,
  pcaseList,
  punpair,
  pconstr,
  pconstrFields,
  pcaseInt,
  pdropList,
  pdropStatic,
  pat,
  pats,
  pcheck,
  pguard,
  pguardNot,
  pisEmpty,
  pnoMore,
  pevaluated,
  pfieldsN,
  pexpectSome,
  pminInt,

  -- * Booleans
  (#&&),
  (#||),
  (#/=),
  pinvert,

  -- * Exact shapes
  pisBare,
  pisNone,
  pwrapsBytes,
  pwrapsInt,
  psameOption,
  psameOptionShared,

  -- * Building Data
  pconstrOf,
  pconsPair,
  pnilPairs,
  pmapData,
  pmkPairData,
  plistToData,

  -- * Bytes
  pconsByte,
  catBS,
  pverifyEd25519,
  preplicateByte,
) where

import Plutarch.Internal.Case (punsafeCase)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- | The head and tail of a list. An empty list fails the script.
pnonEmpty ::
  Term s (PBuiltinList a) ->
  (Term s a -> Term s (PBuiltinList a) -> Term s b) ->
  Term s b
pnonEmpty xs f = punsafeCase xs [popaque . plam $ \y ys -> f y ys]

-- | Either the head and tail of a list, or the result for an empty list.
pcaseList ::
  Term s (PBuiltinList a) ->
  Term s b ->
  (Term s a -> Term s (PBuiltinList a) -> Term s b) ->
  Term s b
pcaseList xs onNil onCons = punsafeCase xs [popaque . plam $ \y ys -> onCons y ys, popaque onNil]

punpair ::
  Term s (PBuiltinPair a b) ->
  (Term s a -> Term s b -> Term s c) ->
  Term s c
punpair p f = punsafeCase p [popaque . plam $ \x y -> f x y]

-- | The constructor index and fields of a @Constr@. Any other @Data@ fails.
pconstr ::
  Term s PData ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s b) ->
  Term s b
pconstr d = punpair (pasConstr # d)

-- | The fields of a @Constr@ whose index the caller does not need.
pconstrFields :: Term s PData -> Term s (PBuiltinList PData)
pconstrFields d = pconstr d (\_ fields -> fields)

{- | Selects the branch at an index: @pcaseInt i [b0, b1]@ is @b0@ for 0 and
@b1@ for 1. Any other index, a negative one included, fails the script.
-}
pcaseInt :: Term s PInteger -> [Term s b] -> Term s b
pcaseInt i branches = punsafeCase i (popaque <$> branches)

pdropList :: Term s (PInteger :--> PBuiltinList a :--> PBuiltinList a)
pdropList = phoistAcyclic $ pforce $ punsafeBuiltin PLC.DropList

{- | Skips a number of elements known at compile time. A list that is too short
fails for up to four elements; past that @dropList@ returns the empty list, as
the builtin does, and the caller's next access fails.
-}
pdropStatic :: Integer -> Term s (PBuiltinList a) -> Term s (PBuiltinList a)
pdropStatic n xs
  | n <= 0 = xs
  | n <= 4 = pnonEmpty xs (\_ rest -> pdropStatic (n - 1) rest)
  | otherwise = pdropList # pconstant n # xs

-- | The element at an index known at compile time.
pat :: Integer -> Term s (PBuiltinList a) -> Term s a
pat n xs = pnonEmpty (pdropStatic n xs) const

{- | Binds the elements at the given strictly ascending indices in one walk of
the list, for reading several fields of one record.
-}
pats :: [Integer] -> Term s (PBuiltinList a) -> ([Term s a] -> Term s b) -> Term s b
pats indices xs k = go 0 indices xs []
  where
    go _ [] _ acc = k (reverse acc)
    go at (i : rest) list acc =
      pnonEmpty (pdropStatic (i - at) list) $ \x list' -> go (i + 1) rest list' (x : acc)

-- | Unit when the condition holds; the script fails otherwise.
pcheck :: Term s PBool -> Term s PUnit
pcheck cond = pif cond (pconstant ()) perror

-- | The rest when the condition holds; the script fails otherwise.
pguard :: Term s PBool -> Term s a -> Term s a
pguard cond rest = pif cond rest perror

-- | The rest when the condition does not hold; the script fails otherwise.
pguardNot :: Term s PBool -> Term s a -> Term s a
pguardNot cond rest = pif cond perror rest

pisEmpty :: Term s (PBuiltinList a) -> Term s PBool
pisEmpty xs = pcaseList xs (pconstant True) (\_ _ -> pconstant False)

-- | The rest when the list is empty; the script fails otherwise.
pnoMore :: Term s (PBuiltinList a) -> Term s b -> Term s b
pnoMore xs rest = pcaseList xs rest (\_ _ -> perror)

{- | Evaluates a term only for its failure, then continues: for a field that
must be of a kind although its value is not read.
-}
pevaluated :: Term s a -> Term s b -> Term s b
pevaluated x rest = plam (\_ -> rest) # x

-- | The first @n@ elements of a list, and the rest. A shorter list fails.
pfieldsN :: Int -> Term s (PBuiltinList PData) -> ([Term s PData] -> Term s (PBuiltinList PData) -> Term s b) -> Term s b
pfieldsN n xs k = go n xs []
  where
    go 0 rest acc = k (reverse acc) rest
    go i list acc = pnonEmpty list $ \x rest -> go (i - 1) rest (x : acc)

pminInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminInt a b = plet a $ \a' -> plet b $ \b' -> pif (a' #< b') a' b'

-- | Read the first field of Some by position, as for a thread state.
pexpectSome :: Term s PData -> (Term s PData -> Term s r) -> Term s r
pexpectSome optD k = pconstr optD $ \tag fs -> pguard (tag #== 0) (k (pat 0 fs))

-- Booleans --------------------------------------------------------------------

{- | Lazy conjunction by a @case@ on the first operand: the second is
evaluated only when the first is true. Plutarch's own @#&&@ gives the same
value, evaluates in the same order and fails in the same cases, but applies
the hoisted @pand@ to the operand and a delayed second one and forces the
result: several machine steps more per conjunction. Every module of the port
hides the prelude's operator and uses this one, with the prelude's fixity.
-}
(#&&) :: Term s PBool -> Term s PBool -> Term s PBool
x #&& y = pif x y (pconstant False)

infixr 3 #&&

{- | Lazy disjunction by a @case@ on the first operand: the second is
evaluated only when the first is false. In place of the prelude's @#||@, as
'#&&'.
-}
(#||) :: Term s PBool -> Term s PBool -> Term s PBool
x #|| y = pif x (pconstant True) y

infixr 2 #||

{- | Negation by a @case@ on the operand, in place: the prelude's @pnot@ is a
hoisted function, and applying it costs three machine steps more.
-}
pinvert :: Term s PBool -> Term s PBool
pinvert x = pif x (pconstant False) (pconstant True)

-- | @a != b@.
(#/=) :: Term s PInteger -> Term s PInteger -> Term s PBool
a #/= b = pinvert (a #== b)

infix 4 #/=

-- Exact shapes ----------------------------------------------------------------

-- | Whether the data is exactly a constructor with no field: @Constr tag []@.
pisBare :: Integer -> Term s (PData :--> PBool)
pisBare wanted = phoistAcyclic $ plam $ \d -> pconstr d $ \tag fields -> tag #== pconstant wanted #&& pisEmpty fields

-- | Whether the data is exactly @None@: @Constr 1 []@.
pisNone :: Term s (PData :--> PBool)
pisNone = pisBare 1

{- | Whether the data is exactly @Constr 0 [B bytes]@: @Some(bytes)@, or a
record of one bytestring.
-}
pwrapsBytes :: Term s (PByteString :--> PData :--> PBool)
pwrapsBytes = phoistAcyclic $ plam $ \bytes d ->
  pconstr d $ \tag fields ->
    tag #== 0 #&& pnonEmpty fields (\x rest -> pisEmpty rest #&& pasByteStr # x #== bytes)

-- | Whether the data is exactly @Constr 0 [I n]@: a record of one integer.
pwrapsInt :: Term s (PInteger :--> PData :--> PBool)
pwrapsInt = phoistAcyclic $ plam $ \n d ->
  pconstr d $ \tag fields ->
    tag #== 0 #&& pnonEmpty fields (\x rest -> pisEmpty rest #&& pasInt # x #== n)

{- | A written @Option<ByteArray>@ equal to the spent one, a link or a fraud
marker: @None@ stays exactly @Constr 1 []@, @Some(bytes)@ exactly
@Constr 0 [bytes]@ with the same bytes. The spent one, given first, is of that
type (the arm that wrote it checked it) and is read by position, so this is
@==@ on the @Data@.
-}
psameOption :: Term s PData -> Term s PData -> Term s PBool
psameOption spent written =
  pconstr spent $ \spentTag spentFields ->
    pconstr written $ \tag fields ->
      pcaseInt
        spentTag
        [ tag #== 0
            #&& pnonEmpty fields (\bytes more -> pisEmpty more #&& pasByteStr # bytes #== pasByteStr # pat 0 spentFields)
        , tag #== 1 #&& pisEmpty fields
        ]

-- | 'psameOption' as one shared function, for a script that uses it more than once.
psameOptionShared :: Term s (PData :--> PData :--> PBool)
psameOptionShared = phoistAcyclic $ plam psameOption

-- Building Data ---------------------------------------------------------------

-- | @Constr tag@ with the given fields.
pconstrOf :: Integer -> [Term s PData] -> Term s PData
pconstrOf tag fields = pforgetData (pconstrBuiltin # pconstant tag # foldr (\x xs -> pconsBuiltin # x # xs) (pcon PNil) fields)

-- Builtins without a wrapper.

pconsPair :: Term s (PBuiltinPair PData PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList (PBuiltinPair PData PData))
pconsPair = pforce $ punsafeBuiltin PLC.MkCons

pnilPairs :: Term s (PBuiltinList (PBuiltinPair PData PData))
pnilPairs = punsafeBuiltin PLC.MkNilPairData # pconstant @PUnit ()

pmapData :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PData)
pmapData = punsafeBuiltin PLC.MapData

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

pmkPairData :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPairData = punsafeBuiltin PLC.MkPairData

-- | @builtin.cons_bytearray@: the byte is an integer, refused outside 0 to 255.
pconsByte :: Term s (PInteger :--> PByteString :--> PByteString)
pconsByte = punsafeBuiltin PLC.ConsByteString

preplicateByte :: Term s (PInteger :--> PInteger :--> PByteString)
preplicateByte = punsafeBuiltin PLC.ReplicateByte

pverifyEd25519 :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature

-- | Balanced concatenation limits the bytes copied by appendByteString.
catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r
