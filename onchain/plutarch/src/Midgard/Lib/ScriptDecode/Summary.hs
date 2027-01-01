{- | The commitments the decoder writes into a machine: canonical CBOR heads
(those of "Midgard.Lib.NativeTx.Codec", re-exported), the blob chunk and branch hashes, and the semantic summaries of integer and
byte-string leaves (@lib/midgard/cek-data-v1.ak@, @cek-proof-v1.ak@ and
@script-decode-bits-v1.ak@).

The Aiken helpers check that every hash they combine is 32 bytes and that
every count and length fits 32 or 64 bits. The port does not: each value
they check here is a hash the decoder computed or a length of bytes of one
script (C4, @docs/cross-validator-facts.md@).
-}
module Midgard.Lib.ScriptDecode.Summary (
  pcborUint,
  pbytesHead,
  pheaderLength,
  phashBlobChunk,
  phashBlobBranch,
  pintegerMemory,
  pbytesMemory,
  pdataNode,
  pintegerNode,
  pintegerSummary,
  pbytesSummary,
  pshortBytesSummary,

  -- * Sequence & pair summaries (shared by Bulk and BulkSummary)
  dataNodeDomain,
  listNodeDomain,
  pairNodeDomain,
  blobChunkDomain,
  listNodeHead,
  pairNodeHead,
  emptyListRoot,
  emptyPairRoot,
  emptyListSummary,
  emptyPairSummary,
  unitSummary,
  cborSmall,
  pcborNat,
  pconsCborNat,
  psummaryOf,
  pwithEntry,
  psized,
  plastRoot,
  ppairEntryOf,
  ppairEntry,
  ppairSummary,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Data (pats, pconsByte, pconstrFields, pconstrOf)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.NativeTx.Codec (pbytesHead, pcborUint)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

bytes :: [Integer] -> ByteString
bytes = BS.pack . fmap fromInteger

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | @cbor.serialise(n)@ of a small natural, at compile time.
cborSmall :: Integer -> ByteString
cborSmall n
  | n < 24 = bytes [n]
  | otherwise = bytes [24, n]

blobChunkDomain, blobBranchDomain, dataNodeDomain, listNodeDomain, pairNodeDomain :: ByteString
blobChunkDomain = "MidgardCekBlobChunkV1"
blobBranchDomain = "MidgardCekBlobBranchV1"
dataNodeDomain = "MidgardCekDataNodeV1"
listNodeDomain = "MidgardCekDataListNodeV1"
pairNodeDomain = "MidgardCekDataPairNodeV1"

listNodeHead, pairNodeHead :: ByteString
listNodeHead = listNodeDomain <> bytes [0x87, 0x58, 0x20]
pairNodeHead = dataNodeDomain <> bytes [0x86, 0x00, 0x00, 0x02, 0x58, 0x20]

-- | @empty_data_list_root_v1@ and @empty_data_pair_root_v1@.
emptyListRoot, emptyPairRoot :: ByteString
emptyListRoot = blake (listNodeDomain <> bytes [0x80])
emptyPairRoot = blake (pairNodeDomain <> bytes [0x80])

-- | @empty_data_list_summary_v1@ and @empty_data_pair_summary_v1@.
emptyListSummary, emptyPairSummary :: PD.Data
emptyListSummary = PD.Constr 0 [PD.B emptyListRoot, PD.I 0, PD.I 0, PD.I 0]
emptyPairSummary = PD.Constr 0 [PD.B emptyPairRoot, PD.I 0, PD.I 0, PD.I 0]

-- | The unit's summary: @small_constr_data_summary_v1(0, empty list)@.
unitSummary :: PD.Data
unitSummary =
  PD.Constr 0 [PD.B (blake (dataNodeDomain <> bytes [0x86, 0x00, 0x00, 0x00, 0x58, 0x20] <> emptyListRoot <> bytes [0x03, 0x04])), PD.I 3, PD.I 4]

-- | @last_item_tail@: a one-item list node's empty tail and length 1.
lastItemTail :: ByteString
lastItemTail = bytes [0x58, 0x20] <> emptyListRoot <> bytes [0x01]

-- | @hash_blob_chunk_v1@.
phashBlobChunk :: Term s (PByteString :--> PByteString)
phashBlobChunk = phoistAcyclic $ plam $ \chunk ->
  pblake2b_256 # (pconstant blobChunkDomain <> pbytesHead # (plengthBS # chunk) <> chunk)

-- | @hash_blob_branch_v1(left, right, byte_length)@.
phashBlobBranch :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
phashBlobBranch = phoistAcyclic $ plam $ \left right len ->
  pblake2b_256
    # ( pconstant (blobBranchDomain <> bytes [0x83, 0x58, 0x20])
          <> left
          <> pconstant (bytes [0x58, 0x20])
          <> right
          <> pcborUint # len
      )

-- | @integer_memory_size_v1@: the 64-bit words of the magnitude, one for zero.
pintegerMemory :: Term s (PInteger :--> PInteger)
pintegerMemory = phoistAcyclic $ plam $ \value ->
  ( pfix $ \self -> plam $ \m ->
      pif (m #< 18446744073709551616) 1 (1 + self # (pdiv # m # 18446744073709551616))
  )
    # pif (value #< 0) (negate value) value

-- | @bytes_memory_size_v1@: the 8-byte words, one for the empty string.
pbytesMemory :: Term s (PInteger :--> PInteger)
pbytesMemory = phoistAcyclic $ plam $ \len -> pif (len #== 0) 1 (pdiv # (len - 1) # 8 + 1)

{- | @DataSummaryV1 { root, cbor_length, memory }@ of a data node
(@hash_data_node_v1@) whose encoded preimage, after the data node domain, is
@preimage@: the leaves here, and the constr, map and list nodes of
@encode_data_node_preimage_v1@ beside them.
-}
pdataNode :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PData
pdataNode preimage cborLength memory =
  pconstrOf 0 [pB (pblake2b_256 # (pconstant dataNodeDomain <> preimage)), pI cborLength, pI memory]

-- | The summary of @IntegerData { cbor_root, cbor_length, memory }@.
pintegerNode :: Term s (PByteString :--> PInteger :--> PInteger :--> PData)
pintegerNode = phoistAcyclic $ plam $ \cborRoot cborLength memory ->
  pdataNode
    (pconstant (bytes [0x84, 0x04, 0x58, 0x20]) <> cborRoot <> pcborUint # cborLength <> pcborUint # memory)
    cborLength
    memory

{- | @integer_summary@: the summary of an integer leaf whose canonical CBOR is
one chunk.
-}
pintegerSummary :: Term s (PInteger :--> PData)
pintegerSummary = phoistAcyclic $ plam $ \value ->
  plet (pserialiseData # (punsafeBuiltin PLC.IData # value)) $ \encoded ->
    pintegerNode # (phashBlobChunk # encoded) # (plengthBS # encoded) # (4 + pintegerMemory # value)

-- | @bytes_header_length@.
pheaderLength :: Term s PInteger -> Term s PInteger
pheaderLength len = pif (len #< 24) 1 (pif (len #<= 255) 2 (pif (len #<= 65535) 3 5))

-- | @bytes_data_summary_v1(bytes_length, bytes_root)@: a @BytesData@ node.
pbytesSummary :: Term s (PInteger :--> PByteString :--> PData)
pbytesSummary = phoistAcyclic $ plam $ \len root ->
  plet
    ( pif
        (len #<= 64)
        (pheaderLength len + len)
        ( plet (pmod # len # 64) $ \remainder ->
            2 + pdiv # len # 64 * 66 + pif (remainder #== 0) 0 (pheaderLength remainder + remainder)
        )
    )
    $ \cborLength ->
      plet (4 + pbytesMemory # len) $ \memory ->
        pdataNode
          (pconstant (bytes [0x85, 0x05, 0x58, 0x20]) <> root <> pcborUint # len <> pcborUint # cborLength <> pcborUint # memory)
          cborLength
          memory

-- | @short_bytes_summary@: the summary of a byte string of one blob chunk.
pshortBytesSummary :: Term s (PByteString :--> PData)
pshortBytesSummary = phoistAcyclic $ plam $ \b -> pbytesSummary # (plengthBS # b) # (phashBlobChunk # b)

-- Entries & pair summaries ----------------------------------------------------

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
