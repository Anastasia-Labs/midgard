{- | The scan of @lib/midgard/script-decode-bulk-v1.ak@: the run of list
elements one tick decodes, metered in units, and the shapes it is compiled
from (@shape_v1@, @pair_shape@, @wrap_shape@, the bit-table grafts,
@scan_node@, @scan_kind@, @scan_list@, the leaf decoders, @scan_run_v1@);
and the summaries of the values no bits encode (@fixed_value@ of the walk,
@pair_summary_v1@).

A scan reads constant memory alone, so a shape here carries no entries,
sizes or wrap layers: @shape_v1@ builds them with summaries, but
@scan_node@ reads only the memory of a fixed leaf and the units and memory
of a wrap, and no entry decides any branch of the shape's construction. The
once and fold decoders, which use them, belong to the value and fold
classes.

A decoder is a closure over the window, compiled from a shape once and run
on every element: from the bit where the value began, the current bit and
the units left it calls @ok@ with the position after the value, its constant
memory and the units left, or @stop@ with the steps (@Within@, as @Data@)
from the value down to where it stopped.

For the value lane: the once and fold decoders' summarised shapes are a
second type, not a widening of 'PShape', so this staker hashes no shape it
never reads; @pdescend@ moves out of "Midgard.Lib.ScriptDecode.ListStep",
taking its reset part as an argument, when the value class needs it.
-}
module Midgard.Lib.ScriptDecode.Bulk (
  -- * Constants
  unitsPerTick,
  pairUnits,
  listCloseUnits,
  stringUnits,
  currencyUnits,
  tokenUnits,
  maxStringBytes,
  maxKeyBytes,
  quantityBound,

  -- * Decoders
  PDec,
  PShape (..),
  pshapeOf,
  pcompile,
  pscanRun,
  pstoppedDec,

  -- * Values no bits encode & descent
  pnoBits,
  pfixedValue,
  pdescend,
  pnodeValue,

  -- * Summaries
  emptyListSummary,
  emptyPairSummary,

  -- * Bits & keys
  preadBit,
  pbit,
  pfillerEnd,
  pkey,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Data (pats, pcaseInt, pcaseList, pconstr, pconstrOf, pnonEmpty, punpair, (#&&), (#/=), (#||))
import Midgard.Lib.ScriptDecode.BytesStep (putf8Push)
import Midgard.Lib.ScriptDecode.Exec (
  Env (..),
  Ex (..),
  K (..),
  classBlsConstant,
  frameAssetOuter,
  frameValueList,
  frameValuePairFirst,
  frameValuePairSecond,
  frameValueRun,
  pI,
  paligned,
  pbool,
  pfalse,
  pindexByte,
  pmkPair,
  pnextSetBit,
  prefuse,
 )
import Midgard.Lib.ScriptDecode.Machine (
  controlAssetOuterBit,
  controlFiller,
  controlListBit,
  controlNat,
  controlValue,
 )
import Midgard.Lib.ScriptDecode.Summary (
  emptyListSummary,
  emptyPairSummary,
  pbytesMemory,
  pintegerMemory,
  ppairSummary,
  unitSummary,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as PD

-- Constants -------------------------------------------------------------------

-- | @units_per_tick@, @element_units@, @pair_units@, @list_close_units@ and the leaf charges.
unitsPerTick, elementUnits, pairUnits, listCloseUnits, stringUnits, currencyUnits, tokenUnits :: Integer
unitsPerTick = 512
elementUnits = 2
pairUnits = 3
listCloseUnits = 32
stringUnits = 10
currencyUnits = 16
tokenUnits = 16

-- | @max_string_bytes@, @max_key_bytes@, @max_leaves@.
maxStringBytes, maxKeyBytes, maxLeaves :: Integer
maxStringBytes = 4095
maxKeyBytes = 32
maxLeaves = 4

-- | A quantity's natural @acc@ zigzags into @min_quantity..max_quantity@ when it is below this.
quantityBound :: Integer
quantityBound = 2 ^ (128 :: Integer)

-- Builtins --------------------------------------------------------------------

-- | The bit at an index counted from the last bit of the bytes.
preadBit :: Term s (PByteString :--> PInteger :--> PBool)
preadBit = punsafeBuiltin PLC.ReadBit

-- | The bit at @position@ of the Flat bytes.
pbit :: Env s -> Term s PInteger -> Term s PBool
pbit env position = preadBit # env.window # (env.flatBits + 7 - position)

pnilData :: Term s (PBuiltinList PData)
pnilData = pcon PNil

pconsData :: Term s PData -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
pconsData x xs = pconsBuiltin # x # xs

-- Shapes ----------------------------------------------------------------------

{- | @Shape@ with its @Kind@s, as a scan reads it: @SFixed@ keeps its
constant memory, @KWrap@ its units and memory; @SGen kind@ is the kind.
-}
data PShape (s :: S)
  = PSFixed (Term s PInteger)
  | PSBit (Term s PShape) (Term s PShape)
  | PSInteger
  | PSBytes
  | PSString
  | PSValue
  | PSList (Term s PShape) (Term s PBool)
  | PSPair (Term s PShape) (Term s PShape) (Term s PBool)
  | PSWrap (Term s PShape) (Term s PInteger) (Term s PInteger)
  | PSStop
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PShape instance PlutusType PShape

pfixed :: Integer -> Term s PShape
pfixed m = pcon (PSFixed (pconstant m))

-- | @shape_v1(ty, _)@ of a constant type as @Data@ (@ConstantTypeV1@).
pshapeOf :: Term s (PData :--> PShape)
pshapeOf = phoistAcyclic $ pfix $ \self -> plam $ \ty ->
  pconstr ty $ \tag fields ->
    let listOf array = pcon (PSBit (pfixed 0) (pcon (PSList (self # pnonEmpty fields const) (pconstant array))))
        stop = pcon PSStop
     in -- `_ -> SGen { kind: KStop }` takes Data, the BLS types and any index past Value.
        pif (12 #< tag) stop $
          pcaseInt
          tag
          [ pcon PSInteger
          , pcon PSBytes
          , pcon PSString
          , pfixed 1
          , pcon (PSBit (pfixed 1) (pfixed 1))
          , listOf False
          , pats [0, 1] fields $ \case
              [a, b] -> ppairShape # (self # a) # (self # b)
              _ -> perror
          , stop
          , stop
          , stop
          , stop
          , listOf True
          , pcon (PSBit (pfixed 0) (pcon PSValue))
          ]

-- | @never@: no value of the shape decodes here.
pnever :: Term s (PShape :--> PBool)
pnever = phoistAcyclic $ plam $ \shape ->
  pmatch shape $ \case
    PSStop -> pconstant True
    PSPair _ _ stops -> stops
    _ -> pconstant False

pleaves :: Term s (PShape :--> PInteger)
pleaves = phoistAcyclic $ pfix $ \self -> plam $ \shape ->
  pmatch shape $ \case
    PSBit zero one -> self # zero + self # one
    _ -> 1

phasFixed :: Term s (PShape :--> PBool)
phasFixed = phoistAcyclic $ pfix $ \self -> plam $ \shape ->
  pmatch shape $ \case
    PSFixed _ -> pconstant True
    PSBit zero one -> self # zero #|| self # one
    _ -> pconstant False

-- | The constant memory of a fixed shape, or -1.
pfixedOf :: Term s (PShape :--> PInteger)
pfixedOf = phoistAcyclic $ plam $ \shape ->
  pmatch shape $ \case
    PSFixed memory -> memory
    _ -> -1

-- | @pair_shape(a, b, _)@.
ppairShape :: Term s (PShape :--> PShape :--> PShape)
ppairShape = phoistAcyclic $ plam $ \a b ->
  let stops = pcon (PSPair a b (pconstant True))
   in plet (pfixedOf # a) $ \ma ->
        pif (0 #<= ma) (pif (pnever # b) stops (pwrapShape # ma # b)) $
          plet (pfixedOf # b) $ \mb ->
            pif (0 #<= mb) (pif (pnever # a) stops (pwrapShape # mb # a)) $
              plet (pcon (PSPair a b (pnever # a #|| pnever # b))) $ \general ->
                pif
                  (phasFixed # a #&& phasFixed # b #&& pleaves # a * pleaves # b #<= pconstant maxLeaves)
                  (pgraftFirst # general # b # a)
                  general

-- | @wrap_shape(shape, layer, memory, _)@: each leaf wrapped in a pair whose other component adds @memory@.
pwrapShape :: Term s (PInteger :--> PShape :--> PShape)
pwrapShape = phoistAcyclic $ plam $ \memory -> pfix $ \self -> plam $ \shape ->
  plet (pdelay (pcon (PSWrap shape (pconstant pairUnits) memory))) $ \wrapped ->
    pmatch shape $ \case
      PSFixed inner -> pcon (PSFixed (inner + memory))
      PSBit zero one -> pcon (PSBit (self # zero) (self # one))
      PSStop -> shape
      PSPair _ _ stops -> pif stops shape (pforce wrapped)
      PSWrap inner units innerMemory -> pcon (PSWrap inner (units + pconstant pairUnits) (innerMemory + memory))
      _ -> pforce wrapped

-- | @graft_first(a, b, general, _)@.
pgraftFirst :: Term s (PShape :--> PShape :--> PShape :--> PShape)
pgraftFirst = phoistAcyclic $ plam $ \general b -> pfix $ \self -> plam $ \a ->
  pmatch a $ \case
    PSFixed ma -> pgraftSecond # general # ma # b
    PSBit zero one -> pcon (PSBit (self # zero) (self # one))
    _ -> general

-- | @graft_second(SFixed(ma), b, general, _)@.
pgraftSecond :: Term s (PShape :--> PInteger :--> PShape :--> PShape)
pgraftSecond = phoistAcyclic $ plam $ \general ma -> pfix $ \self -> plam $ \b ->
  pmatch b $ \case
    PSFixed mb -> pcon (PSFixed (ma + mb))
    PSBit zero one -> pcon (PSBit (self # zero) (self # one))
    _ -> general

-- Decoders --------------------------------------------------------------------

-- | @ok(after, memory, left)@.
type POk = PInteger :--> PInteger :--> PInteger :--> PData

-- | @stop(path)@, the path as @Within@s in @Data@.
type PStop = PBuiltinList PData :--> PData

-- | @Decoder@ of a scan: origin, position, units, @ok@, @stop@.
type PDec = PInteger :--> PInteger :--> PInteger :--> POk :--> PStop :--> PData

{- | @scan_node(shape)@ over the window holding the Flat bytes and one zero
byte after them, @flat_bits@ of them read.
-}
pcompile :: Term s (PByteString :--> PInteger :--> PInteger :--> PShape :--> PDec)
pcompile = phoistAcyclic $ plam $ \window flatBits flatLength ->
  plet (flatBits + 7) $ \top ->
    pfix $ \self -> plam $ \shape ->
      pmatch shape $ \case
        PSFixed memory -> pfixedDec # memory
        PSBit zero one -> pbitDec # window # flatBits # top # (self # zero) # (self # one)
        PSInteger -> pintegerDec # window # flatBits # top
        PSBytes -> pbytesDec # window # flatLength
        PSString -> pstringDec # window # flatLength
        PSValue -> pvalueDec # window # flatBits # flatLength # top
        PSList element array -> plistDec # window # flatBits # top # (self # element) # array
        PSPair first second stops -> pif stops pstoppedDec (ppairDec # (self # first) # (self # second))
        PSWrap inner units memory -> pwrapDec # (self # inner) # units # memory
        PSStop -> pstoppedDec

-- | @fixed_decoder@: the value no bits encode, at the current bit.
pfixedDec :: Term s (PInteger :--> PDec)
pfixedDec = phoistAcyclic $ plam $ \memory _ position units ok _ -> ok # position # memory # units

-- | @stopped@.
pstoppedDec :: Term s PDec
pstoppedDec = phoistAcyclic $ plam $ \_ _ _ _ stop -> stop # pnilData

-- | @metered_bit@: one bit, stopping at the end of the bits.
pbitDec :: Term s (PByteString :--> PInteger :--> PInteger :--> PDec :--> PDec :--> PDec)
pbitDec = phoistAcyclic $ plam $ \window flatBits top zero one origin position units ok stop ->
  pif (flatBits #<= position) (stop # pnilData) $
    plet (position + 1) $ \next ->
      pif
        (preadBit # window # (top - position))
        (one # origin # next # units # ok # stop)
        (zero # origin # next # units # ok # stop)

{- | @integer_decoder@ without summaries: a Flat natural of at most 20 groups
from the origin, charged five units and one a group. Its constant memory is
that of @zigzag(acc)@, whose magnitude is @(acc + 1) / 2@: one word for nine
groups or fewer.
-}
pintegerDec :: Term s (PByteString :--> PInteger :--> PInteger :--> PDec)
pintegerDec = phoistAcyclic $ plam $ \window flatBits top origin _ units ok stop ->
  plet (origin + 8) $ \after ->
    pif (flatBits #< after) (stop # pnilData) $
      pif
        (preadBit # window # (top - origin))
        (pintegerGroups # window # flatBits # top # origin # units # ok # stop # after # 1)
        (pif (units #< 6) (stop # pnilData) (ok # after # 1 # (units - 6)))

-- | 'pintegerDec' past a first group that is not the last: @group@ groups read before @position@.
pintegerGroups :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> POk :--> PStop :--> PInteger :--> PInteger :--> PData)
pintegerGroups = phoistAcyclic $ plam $ \window flatBits top origin units ok stop -> pfix $ \self -> plam $ \position group ->
  plet (position + 8) $ \after ->
    pif (flatBits #< after) (stop # pnilData) $
      pif
        (preadBit # window # (top - position))
        (pif (group #== 19) (stop # pnilData) (self # after # (group + 1)))
        ( plet (units - 6 - group) $ \left ->
            pif (left #< 0) (stop # pnilData) $
              ok # after # pif (group #< 9) 1 (pintegerMemory # (pdiv # (pnaturalValue # window # origin # (group + 1) + 1) # 2)) # left
        )

-- | The value of a natural of @groups@ groups from bit @position@, read as far as the bits go.
pnaturalValue :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pnaturalValue = phoistAcyclic $ plam $ \window position groups ->
  plet (paligned # window # position # groups) $ \aligned ->
    ( pfix $ \self -> plam $ \i ->
        pif (groups #<= i) 0 (pmod # (pindexByte # aligned # i) # 128 + 128 * (self # (i + 1)))
    )
      # 0

-- | @filler_end@: the byte after the filler from bit @position@, or -1.
pfillerEnd :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pfillerEnd = phoistAcyclic $ plam $ \window flatLength position ->
  plet (pnextSetBit # window # position # flatLength + 1) $ \after ->
    pif (after #== 0 #|| pmod # after # 8 #/= 0) (-1) (pdiv # after # 8)

{- | @string_decoder@ and @byte_string@ without summaries, for a byte string:
the filler, its chunks and the empty chunk ending them. Chunks past the
first cost a unit each, and @n / 32@ for @n@ bytes.
-}
pbytesDec :: Term s (PByteString :--> PInteger :--> PDec)
pbytesDec = phoistAcyclic $ plam $ \window flatLength origin _ units ok stop ->
  pbyteString window flatLength origin units ok stop 1 $ \first n ->
    plet (units - pconstant stringUnits - pdiv # n # 32) $ \left ->
      pif (left #< 0) (stop # pnilData) $
        ( pfix $ \self -> plam $ \i n total left ->
            plet (i + 1 + n) $ \j ->
              plet (total + n) $ \total ->
                pif (flatLength #<= j) (stop # pnilData) $
                  plet (pindexByte # window # j) $ \m ->
                    pif (m #== 0) (ok # (8 * j + 8) # (pbytesMemory # total) # left) $
                      plet (left - 1 - pdiv # m # 32) $ \left ->
                        pif (left #< 0 #|| pconstant maxStringBytes #< total + m) (stop # pnilData) (self # j # m # total # left)
        )
          # first
          # n
          # 0
          # left

{- | The same for a string: each chunk costs a unit a byte, and its bytes go
through the UTF-8 state, which must be between characters at the end.
-}
pstringDec :: Term s (PByteString :--> PInteger :--> PDec)
pstringDec = phoistAcyclic $ plam $ \window flatLength origin _ units ok stop ->
  pbyteString window flatLength origin units ok stop 0 $ \first n ->
    plet (units - pconstant stringUnits - n) $ \left ->
      pif (left #< 0) (stop # pnilData) $
        ( pfix $ \self -> plam $ \i n total utf8 left ->
            plet (putf8Push # utf8 # (psliceBS # (i + 1) # n # window)) $ \utf8' ->
              pif (utf8' #< 0) (stop # pnilData) $
                plet (i + 1 + n) $ \j ->
                  plet (total + n) $ \total' ->
                    pif (flatLength #<= j) (stop # pnilData) $
                      plet (pindexByte # window # j) $ \m ->
                        pif
                          (m #== 0)
                          (pif (utf8' #/= 0) (stop # pnilData) (ok # (8 * j + 8) # (pdiv # total' # 4) # left))
                          ( plet (left - 1 - m) $ \left' ->
                              pif (left' #< 0 #|| pconstant maxStringBytes #< total' + m) (stop # pnilData) (self # j # m # total' # utf8' # left')
                          )
        )
          # first
          # n
          # 0
          # 0
          # left

{- | @byte_string@ up to its first chunk: a filler that ends on a byte
boundary inside the Flat bytes, then an empty byte string (two units, its
constant memory @empty@) or the first chunk's head index and length.
-}
pbyteString ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s POk ->
  Term s PStop ->
  Term s PInteger ->
  (Term s PInteger -> Term s PInteger -> Term s PData) ->
  Term s PData
pbyteString window flatLength origin units ok stop empty chunk =
  plet (pfillerEnd # window # flatLength # origin) $ \index ->
    pif (index #< 0 #|| flatLength #<= index) (stop # pnilData) $
      plet (pindexByte # window # index) $ \n ->
        pif
          (n #== 0)
          (plet (units - 2) $ \left -> pif (left #< 0) (stop # pnilData) (ok # (8 * index + 8) # empty # left))
          (chunk index n)

{- | @scan_value@ with @scan_currencies@ and @scan_tokens@: a non-empty Value
from its first cons bit, its currencies and tokens in strictly ascending
order, at least one token a currency, each quantity a non-zero integer of
128 bits; its constant memory is its token count.
-}
pvalueDec :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PDec)
pvalueDec = phoistAcyclic $ plam $ \window flatBits flatLength top origin _ units ok stop ->
  let bit p = preadBit # window # (top - p)
   in plet (pkey True # window # flatLength # stop) $ \key ->
      ( pfix $ \currencies -> plam $ \previous first position units total ->
          pif (flatBits #<= position) (stop # pnilData) $
            pif
              (bit position)
              ( plet (units - pconstant currencyUnits) $ \units ->
                  pif (units #< 0) (stop # pnilData) $
                    key # (position + 1) # units #$ plam $ \currency after units ->
                      pif (first #|| previous #< currency)
                        ( ( pfix $ \tokens -> plam $ \previous first position units count ->
                              pif (flatBits #<= position) (stop # pnilData) $
                                pif
                                  (bit position)
                                  ( plet (units - pconstant tokenUnits) $ \units ->
                                      pif (units #< 0) (stop # pnilData) $
                                        key # (position + 1) # units #$ plam $ \token after units ->
                                          pif (first #|| previous #< token)
                                            ( pquantity # window # flatBits # after # stop #$ plam $ \after groups acc ->
                                                plet (units - groups) $ \units ->
                                                  pif
                                                    (units #< 0 #|| acc #== 0 #|| pconstant quantityBound #<= acc)
                                                    (stop # pnilData)
                                                    (tokens # token # pconstant False # after # units # (count + 1))
                                            )
                                            (stop # pnilData)
                                  )
                                  (pif first (stop # pnilData) (currencies # currency # pconstant False # (position + 1) # units # (total + count)))
                          )
                            # pconstant ""
                            # pconstant True
                            # after
                            # units
                            # 0
                        )
                        (stop # pnilData)
              )
              (ok # (position + 1) # total # units)
      )
        # pconstant ""
        # pconstant True
        # origin
        # units
        # 0

{- | @v_key@ with @v_chunks@: a Value key from bit @position@, its chunks
charged a unit each past the first and, with @check@, at most 32 bytes; @k@
gets the key, the position after it and the units left.
-}
pkey :: Bool -> Term s (PByteString :--> PInteger :--> PStop :--> PInteger :--> PInteger :--> (PByteString :--> PInteger :--> PInteger :--> PData) :--> PData)
pkey True = phoistAcyclic $ plam $ \window flatLength stop position units k ->
  plet (pfillerEnd # window # flatLength # position) $ \index ->
    pif (index #< 0) (stop # pnilData) $
      ( pfix $ \self -> plam $ \i acc left ->
          pif (flatLength #<= i) (stop # pnilData) $
            plet (pindexByte # window # i) $ \n ->
              pif (n #== 0) (k # acc # (8 * i + 8) # left) $
                plet (pif (i #== index) left (left - 1)) $ \left' ->
                  pif (left' #< 0 #|| pconstant maxKeyBytes #< plengthBS # acc + n) (stop # pnilData) $
                    self # (i + 1 + n) # (acc <> psliceBS # (i + 1) # n # window) # left'
      )
        # index
        # pconstant ""
        # units
pkey False = phoistAcyclic $ plam $ \window flatLength _ position units k ->
  plet (pfillerEnd # window # flatLength # position) $ \index ->
    ( pfix $ \self -> plam $ \i acc ->
        plet (pindexByte # window # i) $ \n ->
          pif (n #== 0) (k # acc # (8 * i + 8) # units) $
            self # (i + 1 + n) # (acc <> psliceBS # (i + 1) # n # window)
    )
      # index
      # pconstant ""

{- | @natural@ for a quantity: at most 20 groups from byte-aligned bit
@position@ (every call follows 'pkey', which ends at @8 * i + 8@); @k@ gets
the position after it, its group count and its value.
-}
pquantity :: Term s (PByteString :--> PInteger :--> PInteger :--> PStop :--> (PInteger :--> PInteger :--> PInteger :--> PData) :--> PData)
pquantity = phoistAcyclic $ plam $ \window flatBits position stop k ->
  plet (pquot # position # 8) $ \base ->
    plet (base + 19) $ \lastIdx ->
      ( pfix $ \self -> plam $ \idx after acc scale ->
          pif (flatBits #< after) (stop # pnilData) $
            plet (pindexByte # window # idx) $ \v ->
              plet (acc + pmod # v # 128 * scale) $ \acc' ->
                pif
                  (128 #<= v)
                  (pif (idx #== lastIdx) (stop # pnilData) (self # (idx + 1) # (after + 8) # acc' # (128 * scale)))
                  (k # after # (idx - base + 1) # acc')
      )
        # base
        # (position + 8)
        # 0
        # 1

{- | @scan_list@ with @scan_items_from@: a list or array from its first cons
bit, which its bit table has read as set, its elements decoded by @element@
two units each. Its constant memory is its length for an array and its
elements' for a list. Where it stops, the path gains
@WList { count, memory, units, at }@.
-}
plistDec :: Term s (PByteString :--> PInteger :--> PInteger :--> PDec :--> PBool :--> PDec)
plistDec = phoistAcyclic $ plam $ \window flatBits top element array origin _ units ok stop ->
  plet (units - 1) $ \base ->
    plet (plam $ \at count memory now path -> stop # pconsData (pconstrOf 0 [pI count, pI memory, pI (base - now), pI at]) path) $ \level ->
      ( pfix $ \self -> plam $ \position units count memory ->
          pif (units #< pconstant elementUnits) (level # position # count # memory # units # pnilData) $
            plet (position + 1) $ \start ->
              element
                # start
                # start
                # (units - pconstant elementUnits)
                # plam
                  ( \middle valueMemory left ->
                      plet (count + 1) $ \count ->
                        plet (memory + valueMemory) $ \memory ->
                          pif (flatBits #<= middle) (level # middle # count # memory # left # pnilData) $
                            pif
                              (preadBit # window # (top - middle))
                              (self # middle # left # count # memory)
                              (ok # (middle + 1) # pif array count memory # left)
                  )
                # plam (\path -> level # position # count # memory # units # path)
      )
        # origin
        # base
        # 0
        # 0

{- | The @KPair@ decoder: both components from the origin, three units, the
path gaining @WFirst@ or @WSecond { middle, memory }@ where one stops.
-}
ppairDec :: Term s (PDec :--> PDec :--> PDec)
ppairDec = phoistAcyclic $ plam $ \first second origin _ units ok stop ->
  pif (units #< pconstant pairUnits) (stop # pnilData) $
    first
      # origin
      # origin
      # (units - pconstant pairUnits)
      # plam
        ( \middle firstMemory left ->
            second
              # middle
              # middle
              # left
              # plam (\after secondMemory rest -> ok # after # (firstMemory + secondMemory) # rest)
              # plam (\path -> stop # pconsData (pconstrOf 2 [pI middle, pI firstMemory]) path)
        )
      # plam (\path -> stop # pconsData (pconstant (PD.Constr 1 [])) path)

-- | The @KWrap@ decoder: the inner kind charged the pairs' units, its memory theirs added.
pwrapDec :: Term s (PDec :--> PInteger :--> PInteger :--> PDec)
pwrapDec = phoistAcyclic $ plam $ \inner pairs memory origin position units ok stop ->
  inner # origin # position # (units - pairs) # plam (\after innerMemory left -> ok # after # (innerMemory + memory) # left) # stop

{- | @scan_run_v1@: the run of elements from the cons bit at @position@ that
decode with @element@ within the tick's units, ending before a nil bit or
the end of the bits; @k@ gets its count, the position after it, its constant
memory, the units it spent and, when an element stopped it, the path down
from that element.
-}
pscanRun :: Term s (PByteString :--> PInteger :--> PDec :--> PInteger :--> (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PBuiltinList PData :--> PData) :--> PData)
pscanRun = phoistAcyclic $ plam $ \window top element position k ->
  ( pfix $ \self -> plam $ \position units count memory ->
      let end path = k # count # position # memory # (pconstant unitsPerTick - units) # path
       in -- No decoder ends past the bits, and the bit at `flat_bits` is the
          -- zero byte after them: the end of the bits reads as a nil bit, as
          -- `run_loop` ends at both alike.
          pif (preadBit # window # (top - position)) (pif (units #< pconstant elementUnits) (end pnilData) $
            plet (position + 1) $ \start ->
              element
                # start
                # start
                # (units - pconstant elementUnits)
                # plam (\after valueMemory left -> self # after # left # (count + 1) # (memory + valueMemory))
                # plam end) (end pnilData)
  )
    # position
    # pconstant unitsPerTick
    # 0
    # 0

-- Values no bits encode -------------------------------------------------------

-- | @no_bits@: a unit, or a pair of such.
pnoBits :: Term s (PData :--> PBool)
pnoBits = phoistAcyclic $ pfix $ \self -> plam $ \ty ->
  pconstr ty $ \tag fields ->
    pif (tag #== 3) (pconstant True) $
      pif (tag #== 6) (pats [0, 1] fields $ \case [a, b] -> self # a #&& self # b; _ -> perror) (pconstant False)

{- | @fixed_value@ of a type 'pnoBits' holds for: its summary
(@DataSummaryV1@) and constant memory, a unit's or @pair_summary_v1@ of its
components'.
-}
pfixedValue :: Term s (PData :--> PBuiltinPair PData PData)
pfixedValue = phoistAcyclic $ pfix $ \self -> plam $ \ty ->
  pconstr ty $ \tag fields ->
    pif (tag #== 3) (pmkPair # pconstant unitSummary # pI 1) $
      pats [0, 1] fields $ \case
        [a, b] ->
          punpair (self # a) $ \sa ma ->
            punpair (self # b) $ \sb mb ->
              pmkPair # (ppairSummary # sa # sb) # pI (pasInt # ma + pasInt # mb)
        _ -> perror

-- | @descend@ with @descend_list@ over a given @fixedValue@, @moveTo@ and @node@.
pdescend ::
  Term s (PData :--> PBuiltinPair PData PData) ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData) ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData) ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBuiltinList PData :--> PData)
pdescend fixedValue moveTo node =
  pfix $ \self -> plam $ \c m ty path ->
    pconstr ty $ \tag tyFields ->
      let push frame = pconsBuiltin # frame # m
          list = pnonEmpty tyFields $ \e _ ->
            pcaseList path (node # c # m # ty) $ \step rest ->
              pconstr step $ \stepTag stepFields ->
                pif
                  (stepTag #== 0)
                  ( pats [0, 1, 2, 3] stepFields $ \case
                      [count, memory, units, atD] ->
                        plet (pconsBuiltin # pconstrOf frameValueList [e, pbool (tag #== 11), count, memory] # pif (0 #< pasInt # count) (push (pconstrOf frameValueRun [pI c, count, units])) m) $ \held ->
                          plet (pasInt # atD) $ \at ->
                            pcaseList rest (moveTo # at # held # pconstrOf controlListBit [e]) (\_ _ -> self # (at + 1) # held # e # rest)
                      _ -> perror
                  )
                  (node # c # m # ty)
       in pif (tag #== 5 #|| tag #== 11) list $
            pif
              (tag #== 6)
              ( pats [0, 1] tyFields $ \case
                  [a, b] ->
                    pif (pnoBits # a) (punpair (fixedValue # a) $ \s memory -> self # c # push (pconstrOf frameValuePairSecond [s, memory]) # b # path) $
                      pif (pnoBits # b) (self # c # push (pconstrOf frameValuePairFirst [b]) # a # path) $
                        pcaseList path (node # c # m # ty) $ \step rest ->
                          pconstr step $ \stepTag _ ->
                            pif (stepTag #== 1) (self # c # push (pconstrOf frameValuePairFirst [b]) # a # rest) (node # c # m # ty)
                  _ -> perror
              )
              (node # c # m # ty)

{- | @node_value@: one node of a value of @ty@ at @cursor@ over @mem@.
@onUnit@ and @onBool@ supply the unit (tag 3) and bool (tag 4) leaves, which
differ between the list class (where neither can stop a scan) and the value class.
-}
pnodeValue ::
  Env s ->
  K p s ->
  Ex p s ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData) ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData) ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData) ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData)
pnodeValue env k ex moveTo onUnit onBool = plam $ \c m ty ->
  pconstr ty $ \tag tyFields ->
    let push frame = pconsBuiltin # frame # m
        refuse cls = prefuse env k ex {cursor = c, mem = m} cls c
     in plet (pdelay (refuse classBlsConstant)) $ \bls ->
          plet (pdelay (pnonEmpty tyFields $ \e _ -> moveTo # c # push (pconstrOf frameValueList [e, pbool (tag #== 11), pI 0, pI 0]) # pconstrOf controlListBit [e])) $ \list ->
            pif (12 #< tag) (pforce bls) $
              pcaseInt
                tag
                [ moveTo # c # m # pconstrOf controlNat [pconstant (PD.Constr 1 []), pI c, pI 0, pI 0, pI 1, pfalse]
                , moveTo # c # m # pconstant (PD.Constr controlFiller [PD.Constr 0 []])
                , moveTo # c # m # pconstant (PD.Constr controlFiller [PD.Constr 1 []])
                , onUnit c m
                , onBool c m
                , pforce list
                , pats [0, 1] tyFields $ \case
                    [a, b] -> moveTo # c # push (pconstrOf frameValuePairFirst [b]) # pconstrOf controlValue [a]
                    _ -> perror
                , moveTo # c # m # pconstant (PD.Constr controlFiller [PD.Constr 4 []])
                , pforce bls
                , pforce bls
                , pforce bls
                , pforce list
                , moveTo # c # push (pconstant (PD.Constr frameAssetOuter [PD.I 0, PD.Constr 1 [], PD.Constr 0 [], PD.I 0])) # pconstant (PD.Constr controlAssetOuterBit [])
                ]
