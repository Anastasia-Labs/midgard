{-# LANGUAGE GADTs #-}

{- | The Plutus Data CBOR decoder of @onchain/aiken/lib/midgard/cbor-deserialise.ak@
(@midgard/cbor_deserialise@): exactly one item of the Plutus Data CBOR the
Cardano ledger accepts, decoded to the same value; everything else refused.

The language, the same in every entry:

* heads may be non-minimal; additional information 28 to 30 is refused, and
  31 (indefinite) only opens a byte string, a list or a map;
* an integer is a major-type-0 or 1 head, or a bignum: @c2@ or @c3@ over a
  byte string, big-endian, the empty string being 0 or -1;
* a byte string is definite, or indefinite with definite chunks; under
  the Data entry a definite string and every chunk hold at most 64 bytes;
* lists and maps are definite or indefinite, map entries kept in order;
* a constructor is tag 121 to 127 or 1280 to 1400 over a list, or tag 102
  over a two-element array, definite or indefinite, of an unsigned integer and
  a list; any other tag is refused, and so are text strings, simple values,
  floats and a misplaced break;
* the input is exactly one item: trailing bytes are refused.

The reading is arranged for cost rather than as the Aiken code reads:

* One decoder serves both failing entries; the bound is its first argument.
* A head byte is dispatched by a chain of comparisons ordered by how often a
  head occurs in Plutus Data: @d8@ (constructors 0 to 6) first; then the
  integers below @40@, small unsigned ones first; the byte strings below
  @80@, short ones first; the lists below @a0@, inline lengths first; the
  maps; the other tags. A head with an argument in 1, 2, 4 or 8 bytes, or an
  indefinite one, is read by one function from its additional information
  less 24, as Aiken's @argument@ is, and a two-byte argument is read as two
  bytes, not through @bytearray_to_integer@ (about a million CPU a call).
* In the failing variant no read is checked against the length, and a head
  of no kind the position allows makes that function's @case@ fail. A read
  past the end fails in @indexByteString@; a byte string or wide argument that
  runs past the end is sliced short, but every later offset then lies past the
  end (offsets only grow), so a later read or the final check that the whole
  input was read fails, as in Aiken.
* The option variant checks every byte it indexes against the length, and
  every head before such a @case@, and refuses where a read would fail.
* The readers of rare forms (tag 102, indefinite byte strings and maps) are
  built where they are reached, not each time the decoder is called.
-}
module Midgard.Lib.Cbor.Deserialise (
  dataBound,
  envelopeBound,
  pdecode,
  pdeserialise,
) where

import Data.Kind (Type)
import Midgard.Lib.Data (pcaseInt, pconsPair, pmapData, pnilPairs, (#&&))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- | @data_bytes_bound@: the most bytes a definite byte string, or one chunk, may hold under the Data entry.
dataBound :: Integer
dataBound = 64

{- | The bound the envelope entry passes. Aiken passes the input's length; any
width that bounds is wider than the input, so its string ends past the end
and the final check refuses it, and no width can reach @2^64@: this bound
gives the same verdicts.
-}
envelopeBound :: Integer
envelopeBound = 18_446_744_073_709_551_616

{- | The failing decoder, given the bound on a byte string or chunk and the
bytes: the value, or the script fails. @pdecode # pconstant dataBound@ is
@expect_deserialise@, @pdecode # pconstant envelopeBound@ is
@expect_deserialise_envelope@: one decoder serves both. A caller binds the
result with @plet@ before any branch, so the decoding and its failure happen
on every path, as Aiken's @expect_decoded@ arranges.
-}
pdecode :: Term s (PInteger :--> PByteString :--> PData)
pdecode = phoistAcyclic $ plam $ \bound bytes -> decoder Failing bound bytes

{- | @deserialise@: @PJust@ the value when the bytes are exactly one item the
ledger accepts, @PNothing@ otherwise. It never fails.
-}
pdeserialise :: Term s (PByteString :--> PMaybe PData)
pdeserialise = phoistAcyclic $ plam $ \bytes -> decoder Optional (pconstant dataBound) bytes

-- The reader --------------------------------------------------------------------

-- | What a refusal is: a failure, or @PNothing@.
data Variant (r :: S -> Type) where
  Failing :: Variant PData
  Optional :: Variant (PMaybe PData)

-- | A head's argument and the offset after it.
type Head r = PInteger :--> PInteger :--> r

-- | An item's value and the offset after it.
type Kont r = PData :--> PInteger :--> r

type Item r = PInteger :--> Kont r :--> r

type BytesK r = PByteString :--> PInteger :--> r

type ListK r = PBuiltinList PData :--> PInteger :--> r

type PairsK r = PBuiltinList (PBuiltinPair PData PData) :--> PInteger :--> r

data Env s r = Env
  { variant :: Variant r
  , bound :: Term s PInteger
  , bytes :: Term s PByteString
  , len :: Term s PInteger
  }

refuse :: Env s r -> Term s r
refuse e = case e.variant of
  Failing -> perror
  Optional -> pcon PNothing

-- | The whole input was one item.
accepted :: Env s r -> Term s PData -> Term s r
accepted e d = case e.variant of
  Failing -> d
  Optional -> pcon (PJust d)

guarded :: Env s r -> Term s PBool -> Term s r -> Term s r
guarded e c x = pif c x (refuse e)

-- | The byte at an offset; the option variant refuses past the end.
at :: Env s r -> Term s PInteger -> (Term s PInteger -> Term s r) -> Term s r
at e o k = case e.variant of
  Failing -> plet (pbyteAt e.bytes o) k
  Optional -> guarded e (o #< e.len) (plet (pbyteAt e.bytes o) k)

{- | A class only some heads may have here. The case that follows fails on any
other in the failing variant; the option variant checks first.
-}
within :: Env s r -> Integer -> Integer -> Term s PInteger -> Term s r -> Term s r
within e lo hi c x = case e.variant of
  Failing -> x
  Optional -> guarded e (pconstant lo #<= c #&& c #<= pconstant hi) x

bounded :: Env s r -> Term s PInteger -> Term s r -> Term s r
bounded e w x = guarded e (w #<= e.bound) x

int :: Term s PInteger -> Term s PData
int n = pforgetData (pdata n)

constr :: Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData
constr ix xs = pforgetData (pconstrBuiltin # ix # xs)

pmkPairData :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPairData = punsafeBuiltin PLC.MkPairData

-- | Whether the byte at an offset is there, in the option variant.
present :: Env s r -> Term s PInteger -> Term s r -> Term s r
present e o x = case e.variant of
  Failing -> x
  Optional -> guarded e (o #< e.len) x

{- | @argument@: the argument of the head at an offset, given its additional
information less 24, in 1, 2, 4 or 8 bytes, and the offset after it; 28 to 30
are refused and 31 is the given reading of the indefinite form. Any other
index fails the @case@: callers in the option variant pass only 0 to 7. A
four- or eight-byte slice is total; one cut short leaves the offset past the
end, which every later read and the final check refuse.
-}
argumentOf :: Env s r -> Term s (PInteger :--> PInteger :--> Head r :--> PDelayed r :--> r)
argumentOf e = plam $ \i off kk indefinite ->
  let wide n = kk # (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (off + 1) # pconstant n # e.bytes)) # (off + pconstant (n + 1))
   in pcaseInt
        i
        [ at e (off + 1) $ \b -> kk # b # (off + 2)
        , present e (off + 2) (kk # (pbyteAt e.bytes (off + 1) * 256 + pbyteAt e.bytes (off + 2)) # (off + 3))
        , wide 4
        , wide 8
        , refuse e
        , refuse e
        , refuse e
        , pforce indefinite
        ]

-- | A definite byte string from its width and where it starts; @checked@ applies the bound.
definite :: Bool -> Env s r -> Term s (BytesK r :--> Head r)
definite checked e = plam $ \kb w start ->
  (if checked then bounded e w else id) $ kb # (psliceBS # start # w # e.bytes) # (start + w)

{- | The chunks of an indefinite byte string after its head, joined, and the
offset after the break: each a definite string of @40@ to @5b@.
-}
chunksOf :: Env s r -> Term s (PInteger :--> PInteger :--> Head r :--> PDelayed r :--> r) -> Term s (PInteger :--> PByteString :--> BytesK r :--> r)
chunksOf e argument = pfix $ \self -> plam $ \o acc kb ->
  at e o $ \h ->
    pif (h #== 0xff) (kb # acc # (o + 1)) $
      plet (plam $ \w start -> bounded e w (self # (start + w) # (acc <> (psliceBS # start # w # e.bytes)) # kb)) $ \chunk ->
        pif
          (h #< 0x58)
          (pif (h #< 0x40) (refuse e) (chunk # (h - 0x40) # (o + 1)))
          (within e 0x58 0x5f h $ argument # (h - 0x58) # o # chunk # pdelay (refuse e))

{- | A byte string, definite or indefinite, at an offset: a bignum's magnitude,
or a string whose head is @5f@.
-}
byteStringOf ::
  Env s r ->
  Term s (PInteger :--> PInteger :--> Head r :--> PDelayed r :--> r) ->
  Term s (BytesK r :--> Head r) ->
  Term s (BytesK r :--> Head r) ->
  Term s (PInteger :--> BytesK r :--> r)
byteStringOf e argument inline sized = plam $ \o kb ->
  at e o $ \h ->
    pif
      (h #< 0x58)
      (pif (h #< 0x40) (refuse e) (inline # kb # (h - 0x40) # (o + 1)))
      (within e 0x58 0x5f h $ argument # (h - 0x58) # o # (sized # kb) # pdelay (chunksOf e argument # (o + 1) # pconstant "" # kb))

-- Continuations that wrap a value as Data: closed, so hoisted once per script.

-- | @-1@ as a constant: the literal compiles to a negation at run time.
minusOne :: Term s PInteger
minusOne = pconstant (-1)

asInt :: Term s (Kont r :--> Head r)
asInt = phoistAcyclic $ plam $ \k v o -> k # int v # o

asNegative :: Term s (Kont r :--> Head r)
asNegative = phoistAcyclic $ plam $ \k v o -> k # int (minusOne - v) # o

asBytes :: Term s (Kont r :--> BytesK r)
asBytes = phoistAcyclic $ plam $ \k b o -> k # pforgetData (pdata b) # o

asList :: Term s (Kont r :--> ListK r)
asList = phoistAcyclic $ plam $ \k xs o -> k # (plistData # xs) # o

asMap :: Term s (Kont r :--> PairsK r)
asMap = phoistAcyclic $ plam $ \k ps o -> k # (pmapData # ps) # o

asConstr :: Term s (Kont r :--> PInteger :--> ListK r)
asConstr = phoistAcyclic $ plam $ \k ix xs o -> k # constr ix xs # o

-- | A bignum's value from its magnitude: @c2@ the magnitude, @c3@ minus one less it.
asBignum :: Term s (Kont r :--> PInteger :--> BytesK r)
asBignum = phoistAcyclic $ plam $ \k h magnitude o ->
  plet (pbyteStringToInteger # pmostSignificantFirst # magnitude) $ \n ->
    k # int (pif (h #== 0xc2) n (minusOne - n)) # o

{- | A definite list of a length, its items read by the given item reader:
@sized_items@. The length is the last argument but one, so that a head's
argument reader can be handed the list partly applied.
-}
sizedItemsOf :: Term s (Item r :--> ListK r :--> Head r)
sizedItemsOf = phoistAcyclic $ pfix $ \self -> plam $ \item kk n o ->
  pif (n #== 0) (kk # pcon PNil # o) $
    item # o # plam (\x o1 -> self # item # plam (\xs o2 -> kk # (pconsBuiltin # x # xs) # o2) # (n - 1) # o1)

-- | The items of an indefinite list after its head, up to and past the break.
itemsOf :: Env s r -> Term s (Item r :--> ListK r :--> PInteger :--> r)
itemsOf e = pfix $ \self -> plam $ \item kk o ->
  at e o $ \b ->
    pif (b #== 0xff) (kk # pcon PNil # (o + 1)) $
      item # o # plam (\x o1 -> self # item # plam (\xs o2 -> kk # (pconsBuiltin # x # xs) # o2) # o1)

sizedEntriesOf :: Term s (Item r :--> PairsK r :--> Head r)
sizedEntriesOf = phoistAcyclic $ pfix $ \self -> plam $ \item kk n o ->
  pif (n #== 0) (kk # pnilPairs # o) $
    item # o # plam (\key o1 -> item # o1 # plam (\value o2 -> self # item # plam (\ps o3 -> kk # (pconsPair # (pmkPairData # key # value) # ps) # o3) # (n - 1) # o2))

entriesOf :: Env s r -> Term s (Item r :--> PairsK r :--> PInteger :--> r)
entriesOf e = pfix $ \self -> plam $ \item kk o ->
  at e o $ \b ->
    pif (b #== 0xff) (kk # pnilPairs # (o + 1)) $
      item # o # plam (\key o1 -> item # o1 # plam (\value o2 -> self # item # plam (\ps o3 -> kk # (pconsPair # (pmkPairData # key # value) # ps) # o3) # o2))

decoder :: forall r s. Variant r -> Term s PInteger -> Term s PByteString -> Term s r
decoder variant bound bytes = unTermCont $ do
  -- The failing variant reads the length once, at the end.
  len <- case variant of
    Failing -> pure (plengthBS # bytes)
    Optional -> pletC (plengthBS # bytes)
  let e = Env {variant, bound, bytes, len}
      sizedItems = sizedItemsOf
      sizedEntries = sizedEntriesOf
  argument <- pletC (argumentOf e)
  inline <- pletC (definite False e)
  sized <- pletC (definite True e)
  byteString <- pletC (byteStringOf e argument inline sized)
  items <- pletC (itemsOf e)
  -- A constructor's fields: a list at an offset. A head below @80@ gives a
  -- negative length, which never comes to an end, so the reading refuses when
  -- it runs out of input, as Aiken's does.
  fields <- pletC $ plam $ \(item :: Term s (Item r)) kk o ->
    at e o $ \h ->
      pif (h #== 0x9f) (items # item # kk # (o + 1)) $
        pif
          (h #< 0x98)
          (sizedItems # item # kk # (h - 0x80) # (o + 1))
          (within e 0x98 0x9f h $ argument # (h - 0x98) # o # (sizedItems # item # kk) # pdelay (refuse e))
  -- A tag from 0 to 255 at its fields' offset: 102, or 121 to 127.
  smallTag <- pletC $ plam $ \(item :: Term s (Item r)) (k :: Term s (Kont r)) t o ->
    plet (t - 102) $ \i ->
      within e 0 25 i $
        plet (plam $ \ix -> fields # item # (asConstr # k # ix) # o) $ \compact ->
          pcaseInt i ([tag102 e argument fields item k o] <> replicate 18 (refuse e) <> [compact # pconstant ix | ix <- [0 .. 6]])
  item <- pletC $ pfix $ \self -> plam $ \off (k :: Term s (Kont r)) ->
    at e off $ \h ->
      let o1 = off + 1
          args base kk indefinite = argument # (h - pconstant base) # off # kk # pdelay indefinite
       in pif (h #== 0xd8) (at e o1 $ \t -> smallTag # self # k # t # (off + 2)) $
            pif
              (h #< 0x40)
              ( pif (h #< 0x18) (k # int h # o1) $
                  pif (h #< 0x20) (args 0x18 (asInt # k) (refuse e)) $
                    pif (h #< 0x38) (k # int (0x1f - h) # o1) (args 0x38 (asNegative # k) (refuse e))
              )
              $ pif
                (h #< 0x80)
                ( pif
                    (h #< 0x58)
                    (inline # (asBytes # k) # (h - 0x40) # o1)
                    (within e 0x58 0x5f h $ args 0x58 (sized # (asBytes # k)) (byteString # off # (asBytes # k)))
                )
              $ pif
                (h #< 0xa0)
                ( pif
                    (h #< 0x98)
                    (sizedItems # self # (asList # k) # (h - 0x80) # o1)
                    (args 0x98 (sizedItems # self # (asList # k)) (items # self # (asList # k) # o1))
                )
              $ pif
                (h #< 0xc0)
                ( pif
                    (h #< 0xb8)
                    (sizedEntries # self # (asMap # k) # (h - 0xa0) # o1)
                    (args 0xb8 (sizedEntries # self # (asMap # k)) (entriesOf e # self # (asMap # k) # o1))
                )
              $ pif
                (h #< 0xd8)
                (within e 0 1 (h - 0xc2) $ pcaseInt (h - 0xc2) (replicate 2 (byteString # o1 # (asBignum # k # h))))
                (within e 0xd8 0xdf h $ args 0xd8 (plam $ \t o -> anyTag e smallTag fields self k t o) (refuse e))
  pure $ item # 0 # plam (\d o -> pif (o #== len) (accepted e d) (refuse e))

-- | A tag in 2, 4 or 8 bytes: below 128 a small tag; 1280 to 1400 constructor 7 to 127.
anyTag ::
  Env s r ->
  Term s (Item r :--> Kont r :--> PInteger :--> PInteger :--> r) ->
  Term s (Item r :--> ListK r :--> PInteger :--> r) ->
  Term s (Item r) ->
  Term s (Kont r) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s r
anyTag e smallTag fields item k t o =
  pif
    (t #< 128)
    (smallTag # item # k # t # o)
    (guarded e (1280 #<= t #&& t #<= 1400) (fields # item # (asConstr # k # (t - 1273)) # o))

{- | Tag 102 at its array's offset: two elements, definite or indefinite, an
unsigned integer and the fields.
-}
tag102 ::
  Env s r ->
  Term s (PInteger :--> PInteger :--> Head r :--> PDelayed r :--> r) ->
  Term s (Item r :--> ListK r :--> PInteger :--> r) ->
  Term s (Item r) ->
  Term s (Kont r) ->
  Term s PInteger ->
  Term s r
tag102 e argument fields item k o =
  plet
    ( plam $ \indefinite o1 ->
        at e o1 $ \h ->
          plet
            ( plam $ \ix o2 ->
                fields
                  # item
                  # pif
                    indefinite
                    (plam $ \xs o3 -> at e o3 $ \b -> guarded e (b #== 0xff) (k # constr ix xs # (o3 + 1)))
                    (asConstr # k # ix)
                  # o2
            )
            $ \withIndex ->
              pif (h #< 0x18) (withIndex # h # (o1 + 1)) $
                within e 0x18 0x1f h $
                  argument # (h - 0x18) # o1 # withIndex # pdelay (refuse e)
    )
    $ \index ->
      at e o $ \h ->
        pif (h #== 0x82) (index # pconstant False # (o + 1)) $
          pif (h #== 0x9f) (index # pconstant True # (o + 1)) $
            pif (h #< 0x98) (refuse e) $
              within e 0x98 0x9f h $
                argument # (h - 0x98) # o # plam (\n o1 -> guarded e (n #== 2) (index # pconstant False # o1)) # pdelay (refuse e)
