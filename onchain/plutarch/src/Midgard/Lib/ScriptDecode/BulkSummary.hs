{- | The summaries of @lib/midgard/script-decode-bulk-v1.ak@ and the shapes
that carry them: a decoded value travels as its entry (its root, then its
CBOR length and Data memory as @serialise_data@ writes them) with its CBOR
length, Data memory and constant memory beside it.

The shapes here are @shape_v1(ty, True)@: each fixed leaf carries its entry
and sizes, and a wrap its compiled layers. They are a second type beside the
scan's 'Midgard.Lib.ScriptDecode.Bulk.PShape', which carries none of these, so
the list staker hashes no shape it never reads.

Every count and size these helpers serialise is one the decoder computed from
the bits of one script, or read from a frame or control a step wrote (C4,
@docs/cross-validator-facts.md@): each is a natural, which 'pcborNat' writes as
@serialise_data(i_data(n))@ does.
-}
module Midgard.Lib.ScriptDecode.BulkSummary (
  -- * Summaries and entries
  pcborNat,
  pconsCborNat,
  listNodeHead,
  unitSummary,
  trueSummary,
  emptyBytesEntry,
  emptyPairsRoot,
  psummaryOf,
  pwithEntry,
  pprependRoot,
  plastRoot,
  ppairEntry,
  ppairSummary,
  plistEntry,
  plistOfOne,
  pbytesEntry,
  pintegerEntry,
  pprependPairRoot,
  pmapCborLength,
  pmapEntry,

  -- * Summarised shapes
  PLayer,
  PSumShape (..),
  pshapeS,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Data (pats, pcaseInt, pconsByte, pconstr, pconstrFields, pconstrOf, pnonEmpty, (#&&), (#||))
import Midgard.Lib.ScriptDecode.Bulk (emptyListSummary, emptyPairSummary)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (pbytesMemory, phashBlobChunk)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- Constants -------------------------------------------------------------------

bytes :: [Integer] -> ByteString
bytes = BS.pack . fmap fromInteger

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | @cbor.serialise(n)@ of a small natural, at compile time.
cborSmall :: Integer -> ByteString
cborSmall n
  | n < 24 = bytes [n]
  | otherwise = bytes [24, n]

dataNode, listNode, pairNode, blobChunk :: ByteString
dataNode = "MidgardCekDataNodeV1"
listNode = "MidgardCekDataListNodeV1"
pairNode = "MidgardCekDataPairNodeV1"
blobChunk = "MidgardCekBlobChunkV1"

-- | @list_node_head@, @pair_node_head@, @list_data_head@, @bytes_data_head@,
-- @integer_data_head@, @map_data_head@, @pair_node_list_head@.
listNodeHead, pairNodeHead, listDataHead, bytesDataHead, integerDataHead, mapDataHead, pairNodeListHead :: ByteString
listNodeHead = listNode <> bytes [0x87, 0x58, 0x20]
pairNodeHead = dataNode <> bytes [0x86, 0x00, 0x00, 0x02, 0x58, 0x20]
listDataHead = dataNode <> bytes [0x85, 0x03]
bytesDataHead = dataNode <> bytes [0x85, 0x05, 0x58, 0x20]
integerDataHead = dataNode <> bytes [0x84, 0x04, 0x58, 0x20]
mapDataHead = dataNode <> bytes [0x85, 0x02]
pairNodeListHead = pairNode <> bytes [0x8a, 0x58, 0x20]

rootOf :: PD.Data -> ByteString
rootOf = \case
  PD.Constr 0 (PD.B r : _) -> r
  _ -> error "a summary without a root"

-- | @empty_data_list_root_v1@ and @empty_data_pair_root_v1@.
emptyListRoot, emptyPairsRoot :: ByteString
emptyListRoot = rootOf emptyListSummary
emptyPairsRoot = rootOf emptyPairSummary

-- | @last_item_tail@: a one-item list node's empty tail and length 1.
lastItemTail :: ByteString
lastItemTail = bytes [0x58, 0x20] <> emptyListRoot <> bytes [0x01]

-- | A summary with the root of the data node of this preimage (after the domain).
summary :: ByteString -> Integer -> Integer -> PD.Data
summary preimage cbor memory = PD.Constr 0 [PD.B (blake (dataNode <> preimage <> cborSmall cbor <> cborSmall memory)), PD.I cbor, PD.I memory]

-- | @small_constr_data_summary_v1(c, empty_data_list_summary_v1())@ for @c@ 0 and 1.
unitSummary, trueSummary :: PD.Data
unitSummary = summary (bytes [0x86, 0x00, 0x00, 0x00, 0x58, 0x20] <> emptyListRoot) 3 4
trueSummary = summary (bytes [0x86, 0x00, 0x01, 0x00, 0x58, 0x20] <> emptyListRoot) 3 4

-- | @empty_list_value@, @empty_value_value@, @empty_bytes_value@.
emptyListValue, emptyValueValue, emptyBytesValue :: PD.Data
emptyListValue = summary (bytes [0x85, 0x03, 0x00, 0x58, 0x20] <> emptyListRoot) 1 4
emptyValueValue = summary (bytes [0x85, 0x02, 0x00, 0x58, 0x20] <> emptyPairsRoot) 1 4
emptyBytesValue = summary (bytes [0x85, 0x05, 0x58, 0x20] <> blake (blobChunk <> bytes [0x40]) <> bytes [0x00]) 1 5

-- | @entry_of_v1@ at compile time.
entry :: PD.Data -> ByteString
entry = \case
  PD.Constr 0 [PD.B r, PD.I c, PD.I m] -> r <> cborSmall c <> cborSmall m
  _ -> error "not a summary"

emptyBytesEntry :: ByteString
emptyBytesEntry = entry emptyBytesValue

-- Entries ---------------------------------------------------------------------

{- | @serialise_data(i_data(n))@ of a natural, prepended to @rest@: one byte
below 24 without a separate append, else the builtin (one-third the memory
of a second branch and faster in CPU from 256 up).
-}
pconsCborNat :: Term s (PInteger :--> PByteString :--> PByteString)
pconsCborNat = phoistAcyclic $ plam $ \n rest ->
  pif (n #< 24) (pconsByte # n # rest) (pserialiseData # pI n <> rest)

-- | @serialise_data(i_data(n))@ of a natural.
pcborNat :: Term s (PInteger :--> PByteString)
pcborNat = phoistAcyclic $ plam $ \n ->
  pif (n #< 24) (pconsByte # n # pconstant "") (pserialiseData # pI n)

-- | A summary's entry (@entry_of_v1@), CBOR length and Data memory.
pwithEntry :: Term s (PData :--> (PByteString :--> PInteger :--> PInteger :--> r) :--> r)
pwithEntry = phoistAcyclic $ plam $ \s k ->
  pats [0, 1, 2] (pconstrFields s) $ \case
    [root, cborD, dataD] ->
      plet (pasInt # cborD) $ \c ->
        plet (pasInt # dataD) $ \d ->
          k # (pasByteStr # root <> pconsCborNat # c # (pcborNat # d)) # c # d
    _ -> perror

-- | @summary_of_v1(entry, cbor, data)@.
psummaryOf :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PData
psummaryOf e c d = pconstrOf 0 [pB (psliceBS # 0 # 32 # e), pI c, pI d]

{- | @blake2b_256(prefix ++ sizes) ++ sizes@, @sizes@ the serialised CBOR
length and Data memory: the entry of a data node whose preimage, after the
domain, is @prefix@ then its sizes.
-}
psized :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString)
psized = phoistAcyclic $ plam $ \prefix c d ->
  plet (pconsCborNat # c # (pcborNat # d)) $ \sizes -> pblake2b_256 # (prefix <> sizes) <> sizes

-- | @prepend_root(head, tail, length, payload, data)@.
pprependRoot :: Term s (PByteString :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pprependRoot = phoistAcyclic $ plam $ \h tl len payload d ->
  pblake2b_256 # (pconstant listNodeHead <> h <> pconstant (bytes [0x58, 0x20]) <> tl <> pconsCborNat # len # (pconsCborNat # payload # (pcborNat # d)))

-- | @last_root(head)@: the root of the one-item sequence of the value with this entry.
plastRoot :: Term s (PByteString :--> PByteString)
plastRoot = phoistAcyclic $ plam $ \h ->
  pblake2b_256 # (pconstant listNodeHead <> h <> pconstant lastItemTail <> psliceBS # 32 # 64 # h)

-- | @pair_entry_of(items, payload, data)@.
ppairEntryOf :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString)
ppairEntryOf = phoistAcyclic $ plam $ \items payload d ->
  psized # (pconstant pairNodeHead <> pblake2b_256 # (items <> pconsCborNat # payload # (pcborNat # d))) # (4 + payload) # (4 + d)

-- | @pair_entry_v1(a, b, payload, data)@.
ppairEntry :: Term s (PByteString :--> PByteString :--> PInteger :--> PInteger :--> PByteString)
ppairEntry = phoistAcyclic $ plam $ \a b payload d ->
  ppairEntryOf # (pconstant listNodeHead <> a <> pconstant (bytes [0x58, 0x20]) <> plastRoot # b <> pconstant (bytes [0x02])) # payload # d

-- | @pair_summary_v1(a, b)@.
ppairSummary :: Term s (PData :--> PData :--> PData)
ppairSummary = phoistAcyclic $ plam $ \a b ->
  pwithEntry # a #$ plam $ \ea ca da ->
    pwithEntry # b #$ plam $ \eb cb db ->
      plet (ca + cb) $ \payload ->
        plet (da + db) $ \d ->
          psummaryOf (ppairEntry # ea # eb # payload # d) (4 + payload) (4 + d)

-- | @list_entry(root, length, cbor, data)@.
plistEntry :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
plistEntry = phoistAcyclic $ plam $ \root len c d ->
  psized # (pconstant listDataHead <> pconsCborNat # len # (pconstant (bytes [0x58, 0x20]) <> root)) # c # (4 + d)

{- | @list_data_summary_v1(prepend_v1(head, empty_data_list_summary_v1()))@ for
the head with this entry, CBOR length and Data memory, and the one-item
sequence's root: the list's summary and the sequence.
-}
plistOfOne :: Term s PByteString -> Term s PInteger -> Term s PInteger -> (Term s PData -> Term s PByteString -> Term s r) -> Term s r
plistOfOne e c d k =
  plet (plastRoot # e) $ \root ->
    plet (2 + c) $ \cbor ->
      k (psummaryOf (plistEntry # root # 1 # cbor # d) cbor (4 + d)) root

{- | The entry, CBOR length and Data memory of a byte string of one blob chunk
(at most 4,095 bytes): @bits.short_bytes_summary@ under @entry_of_v1@, and
@short_bytes_entry@ of a Value key. Its CBOR is that of
@bytes_data_summary_v1@: one definite head up to 64 bytes, else 64-byte
chunks between an indefinite head and its break.
-}
pbytesEntry :: Term s (PByteString :--> (PByteString :--> PInteger :--> PInteger :--> r) :--> r)
pbytesEntry = phoistAcyclic $ plam $ \b k ->
  plet (plengthBS # b) $ \len ->
    -- Both lengths whose head is written are at most 64.
    let headerLength n = pif (n #< 24) 1 2
     in plet
          ( pif
              (len #<= 64)
              (headerLength len + len)
              (plet (pmod # len # 64) $ \remainder -> 2 + pdiv # len # 64 * 66 + pif (remainder #== 0) 0 (headerLength remainder + remainder))
          )
          $ \c ->
            plet (4 + pbytesMemory # len) $ \d ->
              k # (psized # (pconstant bytesDataHead <> phashBlobChunk # b <> pcborNat # len) # c # d) # c # d

{- | @integer_entry(value)@: its canonical CBOR is one blob chunk. The integer's
constant memory, @integer_memory_size_v1@, is given.
-}
pintegerEntry :: Term s (PInteger :--> PInteger :--> (PByteString :--> PInteger :--> PInteger :--> r) :--> r)
pintegerEntry = phoistAcyclic $ plam $ \n memory k ->
  plet (pserialiseData # pI n) $ \encoded ->
    plet (plengthBS # encoded) $ \c ->
      plet (4 + memory) $ \d ->
        k # (psized # (pconstant integerDataHead <> phashBlobChunk # encoded) # c # d) # c # d

-- | @prepend_pair_root(key, value, tail, length, payload, data)@.
pprependPairRoot :: Term s (PByteString :--> PByteString :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pprependPairRoot = phoistAcyclic $ plam $ \key value tl len payload d ->
  pblake2b_256
    # ( pconstant pairNodeListHead
          <> key
          <> pconstant (bytes [0x58, 0x20])
          <> value
          <> pconstant (bytes [0x58, 0x20])
          <> tl
          <> pconsCborNat # len # (pconsCborNat # payload # (pcborNat # d))
      )

-- | @map_cbor_length(length, payload)@.
pmapCborLength :: Term s (PInteger :--> PInteger :--> PInteger)
pmapCborLength = phoistAcyclic $ plam $ \len payload ->
  payload + pif (len #< 24) 1 (pif (len #<= 255) 2 (pif (len #<= 65535) 3 5))

-- | @map_entry(root, length, cbor, data)@.
pmapEntry :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pmapEntry = phoistAcyclic $ plam $ \root len c d ->
  psized # (pconstant mapDataHead <> pconsCborNat # len # (pconstant (bytes [0x58, 0x20]) <> root)) # c # (4 + d)

-- Shapes ----------------------------------------------------------------------

{- | A compiled wrap (@compile_layers@): from a value's entry, CBOR length and
Data memory, the entry of the pairs it is wrapped in. Each pair's bytes that
do not depend on the value are computed once, when the layer is built.
-}
type PLayer = PByteString :--> PInteger :--> PInteger :--> PByteString

{- | @Shape@ with summaries and its @Kind@s. @PWrapS inner wrap cbor data
units memory@ is @KWrap@: the pairs add @cbor@ to the CBOR length and @data@
to the Data memory, are charged @units@ and add @memory@.
-}
data PSumShape (s :: S)
  = PFixedS (Term s PByteString) (Term s PInteger) (Term s PInteger) (Term s PInteger)
  | PBitS (Term s PSumShape) (Term s PSumShape)
  | PIntegerS
  | PBytesS
  | PStringS
  | PValueS
  | PListS (Term s PSumShape) (Term s PBool)
  | PPairS (Term s PSumShape) (Term s PSumShape) (Term s PBool)
  | PWrapS (Term s PSumShape) (Term s PLayer) (Term s PInteger) (Term s PInteger) (Term s PInteger) (Term s PInteger)
  | PStopS
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PSumShape instance PlutusType PSumShape

-- | A fixed leaf of a summary known at compile time.
pfixedS :: PD.Data -> Integer -> Term s PSumShape
pfixedS s memory = case s of
  PD.Constr 0 [_, PD.I c, PD.I d] -> pcon (PFixedS (pconstant (entry s)) (pconstant c) (pconstant d) (pconstant memory))
  _ -> error "not a summary"

-- | @shape_v1(ty, True)@ of a constant type as @Data@ (@ConstantTypeV1@).
pshapeS :: Term s (PData :--> PSumShape)
pshapeS = phoistAcyclic $ pfix $ \self -> plam $ \ty ->
  pconstr ty $ \tag fields ->
    let listOf array = pcon (PBitS (pfixedS emptyListValue 0) (pcon (PListS (self # pnonEmpty fields const) (pconstant array))))
        stop = pcon PStopS
     in pif (12 #< tag) stop $
          -- The unit's leaf is written once: a bool's zero is the unit.
          plet (pdelay (pfixedS unitSummary 1)) $ \unit ->
          pcaseInt
            tag
            [ pcon PIntegerS
            , pcon PBytesS
            , pcon PStringS
            , pforce unit
            , pcon (PBitS (pforce unit) (pfixedS trueSummary 1))
            , listOf False
            , pats [0, 1] fields $ \case
                [a, b] -> ppairShape # (self # a) # (self # b)
                _ -> perror
            , stop
            , stop
            , stop
            , stop
            , listOf True
            , pcon (PBitS (pfixedS emptyValueValue 0) (pcon PValueS))
            ]

-- | @never@.
pnever :: Term s (PSumShape :--> PBool)
pnever = phoistAcyclic $ plam $ \shape ->
  pmatch shape $ \case
    PStopS -> pconstant True
    PPairS _ _ stops -> stops
    _ -> pconstant False

pleaves :: Term s (PSumShape :--> PInteger)
pleaves = phoistAcyclic $ pfix $ \self -> plam $ \shape ->
  pmatch shape $ \case
    PBitS zero one -> self # zero + self # one
    _ -> 1

phasFixed :: Term s (PSumShape :--> PBool)
phasFixed = phoistAcyclic $ pfix $ \self -> plam $ \shape ->
  pmatch shape $ \case
    PFixedS {} -> pconstant True
    PBitS zero one -> self # zero #|| self # one
    _ -> pconstant False

-- | @pair_shape(a, b, True)@.
ppairShape :: Term s (PSumShape :--> PSumShape :--> PSumShape)
ppairShape = phoistAcyclic $ plam $ \a b ->
  -- A `_` branch is written once per constructor: it is bound first.
  plet
    ( pdelay $
        plet (pcon (PPairS a b (pnever # a #|| pnever # b))) $ \general ->
          pif
            (phasFixed # a #&& phasFixed # b #&& pleaves # a * pleaves # b #<= 4)
            (pgraftFirst # general # b # a)
            general
    )
    $ \neither ->
      plet
        ( pdelay $
            pmatch b $ \case
              PFixedS eb cb db mb ->
                pif
                  (pnever # a)
                  (pcon (PPairS a b (pconstant True)))
                  -- `LSecond`: the value comes first.
                  ( pwrapShape
                      # a
                      # plet (pconstant (bytes [0x58, 0x20]) <> plastRoot # eb <> pconstant (bytes [0x02])) (\suffix -> plam $ \e c d -> ppairEntryOf # (pconstant listNodeHead <> e <> suffix) # (c + cb) # (d + db))
                      # (4 + cb)
                      # (4 + db)
                      # mb
                  )
              _ -> pforce neither
        )
        $ \secondFixed ->
          pmatch a $ \case
            PFixedS ea ca da ma ->
              pif
                (pnever # b)
                (pcon (PPairS a b (pconstant True)))
                -- `LFirst`: the value comes second.
                ( pwrapShape
                    # b
                    # plet (pconstant listNodeHead <> ea <> pconstant (bytes [0x58, 0x20])) (\prefix -> plam $ \e c d -> ppairEntryOf # (prefix <> plastRoot # e <> pconstant (bytes [0x02])) # (ca + c) # (da + d))
                    # (4 + ca)
                    # (4 + da)
                    # ma
                )
            _ -> pforce secondFixed

{- | @wrap_shape(shape, layer, memory, True)@: the layer as compiled, the CBOR
length and Data memory it adds, and the constant memory.
-}
pwrapShape :: Term s (PSumShape :--> PLayer :--> PInteger :--> PInteger :--> PInteger :--> PSumShape)
pwrapShape = phoistAcyclic $ pfix $ \self -> plam $ \shape layer lc ld memory ->
  plet (pdelay (pcon (PWrapS shape layer lc ld 3 memory))) $ \wrapped ->
    pmatch shape $ \case
      PFixedS e c d m -> pcon (PFixedS (layer # e # c # d) (c + lc) (d + ld) (m + memory))
      PBitS zero one -> pcon (PBitS (self # zero # layer # lc # ld # memory) (self # one # layer # lc # ld # memory))
      PStopS -> shape
      PPairS _ _ stops -> pif stops shape (pforce wrapped)
      -- `append_layer`: the new pair is outermost.
      PWrapS inner w wc wd units m ->
        pcon (PWrapS inner (plam $ \e c d -> layer # (w # e # c # d) # (c + wc) # (d + wd)) (wc + lc) (wd + ld) (units + 3) (m + memory))
      _ -> pforce wrapped

-- | @graft_first(a, b, general, True)@.
pgraftFirst :: Term s (PSumShape :--> PSumShape :--> PSumShape :--> PSumShape)
pgraftFirst = phoistAcyclic $ plam $ \general b -> pfix $ \self -> plam $ \a ->
  pmatch a $ \case
    PFixedS ea ca da ma -> pgraftSecond # general # ea # ca # da # ma # b
    PBitS zero one -> pcon (PBitS (self # zero) (self # one))
    _ -> general

-- | @graft_second(SFixed { .. }, b, general, True)@.
pgraftSecond :: Term s (PSumShape :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PSumShape :--> PSumShape)
pgraftSecond = phoistAcyclic $ plam $ \general ea ca da ma -> pfix $ \self -> plam $ \b ->
  pmatch b $ \case
    PFixedS eb cb db mb ->
      plet (ca + cb) $ \payload ->
        plet (da + db) $ \d ->
          pcon (PFixedS (ppairEntry # ea # eb # payload # d) (4 + payload) (4 + d) (ma + mb))
    PBitS zero one -> pcon (PBitS (self # zero) (self # one))
    _ -> general
