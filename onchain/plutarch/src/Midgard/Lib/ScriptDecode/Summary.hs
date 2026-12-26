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
  phashBlobChunk,
  phashBlobBranch,
  pintegerMemory,
  pbytesMemory,
  pdataNode,
  pintegerNode,
  pintegerSummary,
  pbytesSummary,
  pshortBytesSummary,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Data (pconstrOf)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.NativeTx.Codec (pbytesHead, pcborUint)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

bytes :: [Integer] -> ByteString
bytes = BS.pack . fmap fromInteger

blobChunkDomain, blobBranchDomain, dataNodeDomain :: ByteString
blobChunkDomain = "MidgardCekBlobChunkV1"
blobBranchDomain = "MidgardCekBlobBranchV1"
dataNodeDomain = "MidgardCekDataNodeV1"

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
