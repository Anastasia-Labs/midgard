{- | The semantic @Data@ commitments of @onchain/aiken/lib/midgard/cek-data-v1.ak@:
blob roots, data, list and pair node hashes, their summaries and the checks
of a revealed node.

A node, list node, pair node or summary is the @Data@ of its Aiken record,
read by position. Every function here takes values a fraud-proof script read
from a redeemer or a datum, so each keeps every check of its Aiken function
and fails, or returns False, exactly where it does on values of the Aiken
types. On @Data@ of another shape the port reads the fields it needs and
ignores the rest; callers validate outer shapes at their trust boundary.

The hashing is that of "Midgard.Lib.ScriptDecode.Summary", whose forms leave
out these checks (C4). Two facts make the checked forms cheap:

* 'pcborUint' already fails outside @0 .. 2^64 - 1@ (a negative byte, an
  eight-byte overflow), so it is @cbor.serialise(expect_uint64(n))@;
* every length or hash these functions compute themselves is in range, so the
  Aiken checks on it are left out where they cannot fail.

'psemanticDataSummary' computes each node's CBOR length from its children
where the Aiken function serialises every subtree again: the two agree on
every @Data@ whose constructor indices are below 2^512, which covers
everything the ledger decodes (its indices fit 64 bits). From 2^512 the
builtin writes the index inside a constructor as one definite byte string,
where @serialiseData (I c)@ chunks it past 64 bytes: the port's length is the
one 'pverifyDataNode' and 'plargeConstrDataSummary' hold the node to, the
Aiken function's is the builtin's.
-}
module Midgard.Lib.CekData (
  dataNodeDomain,
  dataListNodeDomain,
  dataPairNodeDomain,
  emptyDataListRoot,
  emptyDataPairRoot,
  maxBytesDataLength,
  phashBlobChunkChecked,
  pboundedBlobRoot,
  phashDataNode,
  phashDataListNode,
  phashDataPairNode,
  pdataNodeCborLength,
  pdataNodeMemory,
  pbytesDataCborLength,
  pverifyConstrSmallDataNode,
  pverifyListDataNode,
  pverifyDataNode,
  pverifyDataListLink,
  pintegerMemory,
  pbytesMemory,
  pemptyDataListSummary,
  pemptyDataPairSummary,
  emptyDataMapSummary,
  pprependDataListSummary,
  pprependDataPairSummary,
  pprependDataListUnchecked,
  pprependDataPairUnchecked,
  psmallConstrDataSummary,
  plargeConstrDataSummary,
  plargeConstrDataSummaryFromCbor,
  plistDataSummary,
  pmapDataSummary,
  pintegerDataSummary,
  pbytesDataSummary,
  pcommitDataList,
  psemanticDataSummary,
  psameSummary,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pats, pcaseInt, pcaseList, pconstr, pconstrFields, pconstrOf, pdropStatic, pguard, punpair, pat, (#&&))
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (
  pbytesMemory,
  pbytesSummary,
  pcborUint,
  pdataNode,
  phashBlobBranch,
  phashBlobChunk,
  pheaderLength,
  pintegerMemory,
  pintegerNode,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- Constants ---------------------------------------------------------------------

dataNodeDomain, dataListNodeDomain, dataPairNodeDomain :: ByteString
dataNodeDomain = "MidgardCekDataNodeV1"
dataListNodeDomain = "MidgardCekDataListNodeV1"
dataPairNodeDomain = "MidgardCekDataPairNodeV1"

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | @empty_data_list_root_v1()@ and @empty_data_pair_root_v1()@.
emptyDataListRoot, emptyDataPairRoot :: ByteString
emptyDataListRoot = blake (dataListNodeDomain <> "\x80")
emptyDataPairRoot = blake (dataPairNodeDomain <> "\x80")

uint32Bound, uint64Bound :: Integer
uint32Bound = 4_294_967_296
uint64Bound = 18_446_744_073_709_551_616

{- | The longest byte string whose @bytes_data_cbor_length_v1@ fits 32 bits,
which @bytes_data_summary_v1@ requires of its node (the length is increasing).
-}
maxBytesDataLength :: Integer
maxBytesDataLength = 4_164_816_768

-- | Compares two @DataSummaryV1@ records field-by-field, avoiding @equalsData@.
psameSummary :: Term s (PData :--> PData :--> PBool)
psameSummary = phoistAcyclic $ plam $ \a b ->
  pats [0, 1, 2] (pconstrFields a) $ \case
    [ar, acl, am] ->
      pats [0, 1, 2] (pconstrFields b) $ \case
        [br, bcl, bm] ->
          pasByteStr # ar #== pasByteStr # br
            #&& pasInt # acl #== pasInt # bcl
            #&& pasInt # am #== pasInt # bm
        _ -> perror
    _ -> perror

-- Checked items -----------------------------------------------------------------

int :: Term s PData -> Term s PInteger
int d = pasInt # d

bytes :: Term s PData -> Term s PByteString
bytes d = pasByteStr # d

-- | @cbor.serialise(expect_uint32(n))@; 'pcborUint' refuses a negative @n@.
pu32 :: Term s (PInteger :--> PByteString)
pu32 = phoistAcyclic $ plam $ \n -> pguard (n #< pconstant uint32Bound) (pcborUint # n)

-- | @encode_definite_bytes(expect_hash(h))@.
phashItem :: Term s (PByteString :--> PByteString)
phashItem = phoistAcyclic $ plam $ \h -> pguard (plengthBS # h #== 32) (pconstant "\x58\x20" <> h)

-- | @encode_definite_bytes(h)@ of a hash this module computed.
hashItem :: Term s PByteString -> Term s PByteString
hashItem h = pconstant "\x58\x20" <> h

{- | A hash or a 32-bit count as an item of a preimage; @checked@ says whether
its length or range is checked, which a value this module computed leaves out.
-}
item :: Bool -> Term s PByteString -> Term s PByteString
item checked h = if checked then phashItem # h else hashItem h

u32 :: Bool -> Term s PInteger -> Term s PByteString
u32 checked n = if checked then pu32 # n else pcborUint # n

-- | The tag of an option is that of @None@.
isNone :: Term s PData -> Term s PBool
isNone opt = pconstr opt $ \tag _ -> tag #== 1

-- Blobs -------------------------------------------------------------------------

-- | @hash_blob_chunk_v1@: a chunk of at most 4,095 bytes.
phashBlobChunkChecked :: Term s (PByteString :--> PByteString)
phashBlobChunkChecked = phoistAcyclic $ plam $ \chunk ->
  pguard (plengthBS # chunk #<= 4095) (phashBlobChunk # chunk)

{- | @blob_range_root_v1@. Every chunk it hashes is at most 4,095 bytes and
every branch joins two hashes over at most 16,384 bytes, so the unchecked
hashes are exact.
-}
prangeRoot :: Term s (PByteString :--> PByteString)
prangeRoot = phoistAcyclic $ pfix $ \self -> plam $ \b ->
  plet (plengthBS # b) $ \len ->
    pif (len #<= 4095) (phashBlobChunk # b) $
      plet (pif (len #<= 8190) 4095 (pif (len #<= 16380) 8190 16380)) $ \left ->
        phashBlobBranch # (self # (psliceBS # 0 # left # b)) # (self # (psliceBS # left # (len - left) # b)) # len

-- | @bounded_blob_root_v1@: a blob of at most 16,384 bytes.
pboundedBlobRoot :: Term s (PByteString :--> PByteString)
pboundedBlobRoot = phoistAcyclic $ plam $ \b -> pguard (plengthBS # b #<= 16384) (prangeRoot # b)

-- Node hashes -------------------------------------------------------------------

{- | @encode_data_node_preimage_v1@ of a @ConstrSmallData@, a
@ConstrLargeData@ and a @MapData@ (header @85 02@) or @ListData@ (@85 03@)
node, its hashes and 32-bit counts checked or not.
-}
smallPreimage :: Bool -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString
smallPreimage checked constructor count root cborLength memory =
  pconstant "\x86\x00"
    <> pcborUint # constructor
    <> u32 checked count
    <> item checked root
    <> pcborUint # cborLength
    <> pcborUint # memory

largePreimage :: Bool -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString
largePreimage checked constructorRoot constructorLength constructorMemory count root cborLength memory =
  pconstant "\x88\x01"
    <> item checked constructorRoot
    <> u32 checked constructorLength
    <> pcborUint # constructorMemory
    <> u32 checked count
    <> item checked root
    <> pcborUint # cborLength
    <> pcborUint # memory

sequencePreimage :: Bool -> ByteString -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString
sequencePreimage checked header count root cborLength memory =
  pconstant header <> u32 checked count <> item checked root <> pcborUint # cborLength <> pcborUint # memory

{- | @encode_data_node_preimage_v1@ of the node with this tag and these
fields. A tag above 5 fails.
-}
pnodePreimage :: Term s (PInteger :--> PBuiltinList PData :--> PByteString)
pnodePreimage = phoistAcyclic $ plam $ \tag fs ->
  pcaseInt
    tag
    [ pats [0, 1, 2, 3, 4] fs $ \case
        [c, count, root, cborLength, memory] ->
          plet (int c) $ \constructor ->
            -- A negative constructor fails in 'pcborUint'.
            pguard (constructor #<= 127) $
              smallPreimage True constructor (int count) (bytes root) (int cborLength) (int memory)
        _ -> perror
    , pats [0, 1, 2, 3, 4, 5, 6] fs $ \case
        [cborRoot, constructorLength, constructorMemory, count, root, cborLength, memory] ->
          largePreimage True (bytes cborRoot) (int constructorLength) (int constructorMemory) (int count) (bytes root) (int cborLength) (int memory)
        _ -> perror
    , sequenceNode "\x85\x02" fs
    , sequenceNode "\x85\x03" fs
    , pats [0, 1, 2] fs $ \case
        [cborRoot, cborLength, memory] ->
          pconstant "\x84\x04" <> phashItem # bytes cborRoot <> pu32 # int cborLength <> pcborUint # int memory
        _ -> perror
    , pats [0, 1, 2, 3] fs $ \case
        [root, len, cborLength, memory] ->
          pconstant "\x85\x05"
            <> phashItem # bytes root
            <> pu32 # int len
            <> pu32 # int cborLength
            <> pcborUint # int memory
        _ -> perror
    ]
  where
    sequenceNode :: forall s. ByteString -> Term s (PBuiltinList PData) -> Term s PByteString
    sequenceNode header fs = pats [0, 1, 2, 3] fs $ \case
      [count, root, cborLength, memory] -> sequencePreimage True header (int count) (bytes root) (int cborLength) (int memory)
      _ -> perror

-- | @hash_data_node_v1@.
phashDataNode :: Term s (PData :--> PByteString)
phashDataNode = phoistAcyclic $ plam $ \node ->
  pconstr node $ \tag fs -> pblake2b_256 # (pconstant dataNodeDomain <> pnodePreimage # tag # fs)

-- | @hash_data_list_node_v1@ of the list node's fields.
plistNodeHash :: Term s (PBuiltinList PData :--> PByteString)
plistNodeHash = phoistAcyclic $ plam $ \fs ->
  pats [0, 1, 2, 3, 4, 5, 6] fs $ \case
    [h, headLength, headMemory, t, len, payload, memory] ->
      pblake2b_256
        # ( pconstant (dataListNodeDomain <> "\x87")
              <> phashItem # bytes h
              <> pu32 # int headLength
              <> pcborUint # int headMemory
              <> phashItem # bytes t
              <> pu32 # int len
              <> pcborUint # int payload
              <> pcborUint # int memory
          )
    _ -> perror

-- | @hash_data_list_node_v1@.
phashDataListNode :: Term s (PData :--> PByteString)
phashDataListNode = phoistAcyclic $ plam $ \node -> plistNodeHash # pconstrFields node

-- | @hash_data_pair_node_v1@ of the pair node's fields.
ppairNodeHash :: Term s (PBuiltinList PData :--> PByteString)
ppairNodeHash = phoistAcyclic $ plam $ \fs ->
  pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9] fs $ \case
    [k, keyLength, keyMemory, v, valueLength, valueMemory, t, len, payload, memory] ->
      pblake2b_256
        # ( pconstant (dataPairNodeDomain <> "\x8a")
              <> phashItem # bytes k
              <> pu32 # int keyLength
              <> pcborUint # int keyMemory
              <> phashItem # bytes v
              <> pu32 # int valueLength
              <> pcborUint # int valueMemory
              <> phashItem # bytes t
              <> pu32 # int len
              <> pcborUint # int payload
              <> pcborUint # int memory
          )
    _ -> perror

-- | @hash_data_pair_node_v1@.
phashDataPairNode :: Term s (PData :--> PByteString)
phashDataPairNode = phoistAcyclic $ plam $ \node -> ppairNodeHash # pconstrFields node

-- Node fields -------------------------------------------------------------------

-- | The field at @offset@ from a node's CBOR length (0) or memory (1).
nodeField :: Integer -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PInteger
nodeField offset tag fs = int (pcaseInt tag [pat (3 + offset) fs, pat (5 + offset) fs, pat (2 + offset) fs, pat (2 + offset) fs, pat (1 + offset) fs, pat (2 + offset) fs])

-- | @data_node_cbor_length_v1@.
pdataNodeCborLength :: Term s (PData :--> PInteger)
pdataNodeCborLength = phoistAcyclic $ plam $ \node -> pconstr node (nodeField 0)

-- | @data_node_memory_v1@.
pdataNodeMemory :: Term s (PData :--> PInteger)
pdataNodeMemory = phoistAcyclic $ plam $ \node -> pconstr node (nodeField 1)

-- CBOR lengths ------------------------------------------------------------------

{- | @list_cbor_length(length, payload_cbor_length)@. A payload of 2^64 or
more is refused here only for an empty list: with items, a caller either
encodes the result, which is then over 64 bits, or has hashed the list node
that holds the payload.
-}
plistCborLength :: Term s (PInteger :--> PInteger :--> PInteger)
plistCborLength = phoistAcyclic $ plam $ \len payload ->
  pguard (0 #<= len #&& len #< pconstant uint32Bound #&& 0 #<= payload) $
    pif (len #== 0) (pguard (payload #< pconstant uint64Bound) 1) (2 + payload)

{- | @map_cbor_length(length, payload_cbor_length)@ without its checks of the
length and of the payload's upper bound: 'pverifyDataNode' has hashed the
pair node that holds both, and 'pmapDataSummary' encodes the length as 32
bits and the result as 64.
-}
pmapCborLength :: Term s (PInteger :--> PInteger :--> PInteger)
pmapCborLength = phoistAcyclic $ plam $ \len payload ->
  pguard (0 #<= payload) (pheaderLength len + payload)

-- | @bytes_data_cbor_length_v1@: the length of a byte string's canonical CBOR.
-- Twin of the formula in @pbytesSummary@ of "Midgard.Lib.ScriptDecode.Summary"; to be folded after landing.
pbytesDataCborLength :: Term s (PInteger :--> PInteger)
pbytesDataCborLength = phoistAcyclic $ plam $ \len ->
  pguard (0 #<= len #&& len #< pconstant uint32Bound) $
    pif (len #<= 64) (pif (len #< 24) 1 2 + len) $
      plet (pmod # len # 64) $ \remainder ->
        2 + pdiv # len # 64 * 66 + pif (remainder #== 0) 0 (pif (remainder #< 24) 1 2 + remainder)

-- | @length(cbor.serialise(i_data(n)))@: one to nine bytes below 2^64 in magnitude.
-- Twin of @pintLength@ in "Midgard.Validators.UserEvents.History"; to be folded after landing.
pintegerCborLength :: Term s (PInteger :--> PInteger)
pintegerCborLength = phoistAcyclic $ plam $ \n ->
  plet (pif (n #< 0) (-1 - n) n) $ \m ->
    pif (m #< 24) 1 $
      pif (m #< 256) 2 $
        pif (m #< 65536) 3 $
          pif (m #< pconstant uint32Bound) 5 $
            pif (m #< pconstant uint64Bound) 9 (plengthBS # (pserialiseData # pI n))

-- Node checks -------------------------------------------------------------------

{- | The payload length and memory of a list (@at@ 5) or pair (@at@ 8) node
option: the node's fields there, or 0 and 0 for @None@.
-}
optionParts :: Integer -> Term s PData -> (Term s PInteger -> Term s PInteger -> Term s b) -> Term s b
optionParts at opt k =
  pconstr opt $ \tag fs ->
    plet (pif (tag #== 0) (pdropStatic at (pconstrFields (pat 0 fs))) (pconstant [PD.I 0, PD.I 0])) $ \parts ->
      pats [0, 1] parts $ \case
        [payload, memory] -> k (int payload) (int memory)
        _ -> perror

{- | @empty_or_list_summary_matches(root, length, summary)@ (@at@ 4, the list
node's length) or @empty_or_pair_summary_matches@ (@at@ 7).
-}
emptyOrMatches :: ByteString -> (forall s'. Term s' (PBuiltinList PData :--> PByteString)) -> Integer -> Term s (PByteString :--> PInteger :--> PData :--> PBool)
emptyOrMatches emptyRoot hashNode at = phoistAcyclic $ plam $ \root len summary ->
  pconstr summary $ \tag fs ->
    pif
      (len #== 0)
      (root #== pconstant emptyRoot #&& tag #== 1)
      -- @expect Some(exact)@: @None@ has no field to read.
      ( plet (pconstrFields (pat 0 fs)) $ \exact ->
            root #== hashNode # exact #&& int (pat at exact) #== len
      )

plistMatches, ppairMatches :: Term s (PByteString :--> PInteger :--> PData :--> PBool)
plistMatches = emptyOrMatches emptyDataListRoot plistNodeHash 4
ppairMatches = emptyOrMatches emptyDataPairRoot ppairNodeHash 7

{- | @verify_constr_small_data_node_v1@. The fields' CBOR length is a @let@
the Aiken code uses on both sides of an @if@, so it is computed, and its
checks fail, before the conjunction.
-}
pverifyConstrSmallDataNode :: Term s (PInteger :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PData :--> PData :--> PBool)
pverifyConstrSmallDataNode = phoistAcyclic $ plam $ \c count root cborLength memory list pairs ->
  pguard (0 #<= c #&& c #<= 127) $
    optionParts 5 list $ \payload listMemory ->
      plet (plistCborLength # count # payload) $ \fieldsLength ->
        plistMatches # root # count # list
          #&& isNone pairs
          #&& cborLength #== pif (c #<= 6) 2 3 + fieldsLength
          #&& memory #== 4 + listMemory

-- | @verify_list_data_node_v1@.
pverifyListDataNode :: Term s (PInteger :--> PByteString :--> PInteger :--> PInteger :--> PData :--> PData :--> PBool)
pverifyListDataNode = phoistAcyclic $ plam $ \count root cborLength memory list pairs ->
  plistMatches # root # count # list
    #&& isNone pairs
    #&& optionParts 5 list (\payload listMemory -> cborLength #== plistCborLength # count # payload #&& memory #== 4 + listMemory)

-- | @verify_data_node_v1(node, list_summary, pair_summary)@.
pverifyDataNode :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyDataNode = phoistAcyclic $ plam $ \node list pairs ->
  pconstr node $ \tag fs ->
    pcaseInt
      tag
      [ pats [0, 1, 2, 3, 4] fs $ \case
          [c, count, root, cborLength, memory] ->
            pverifyConstrSmallDataNode # int c # int count # bytes root # int cborLength # int memory # list # pairs
          _ -> perror
      , pats [0, 1, 2, 3, 4, 5, 6] fs $ \case
          [cborRoot, constructorLength, constructorMemory, count, root, cborLength, memory] ->
            plet (int count) $ \n ->
              plet (int constructorLength) $ \ccl ->
                plistMatches # bytes root # n # list
                  #&& isNone pairs
                  #&& plengthBS # bytes cborRoot #== 32
                  #&& 0 #< ccl
                  #&& 5 #<= int constructorMemory
                  #&& optionParts
                    5
                    list
                    (\payload listMemory -> int cborLength #== 3 + ccl + plistCborLength # n # payload #&& int memory #== 4 + listMemory)
          _ -> perror
      , pats [0, 1, 2, 3] fs $ \case
          [count, root, cborLength, memory] ->
            plet (int count) $ \n ->
              ppairMatches # bytes root # n # pairs
                #&& isNone list
                #&& optionParts
                  8
                  pairs
                  (\payload pairMemory -> int cborLength #== pmapCborLength # n # payload #&& int memory #== 4 + pairMemory)
          _ -> perror
      , pats [0, 1, 2, 3] fs $ \case
          [count, root, cborLength, memory] ->
            pverifyListDataNode # int count # bytes root # int cborLength # int memory # list # pairs
          _ -> perror
      , pats [0, 1, 2] fs $ \case
          [cborRoot, cborLength, memory] ->
            isNone list
              #&& isNone pairs
              #&& plengthBS # bytes cborRoot #== 32
              #&& 0 #< int cborLength
              #&& 5 #<= int memory
          _ -> perror
      , pats [0, 1, 2, 3] fs $ \case
          [root, lenD, cborLength, memory] ->
            plet (int lenD) $ \len ->
              isNone list
                #&& isNone pairs
                #&& plengthBS # bytes root #== 32
                #&& 0 #<= len
                #&& int cborLength #== pbytesDataCborLength # len
                #&& int memory #== 4 + pbytesMemory # len
          _ -> perror
      ]

{- | @verify_data_list_link_v1(node, head, tail)@. The tail's root is hashed
only after the head's three checks hold: its @let@ is used once, inside the
conjunction.
-}
pverifyDataListLink :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyDataListLink = phoistAcyclic $ plam $ \node headNode tailOption ->
  pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields node) $ \case
    [h, headLengthD, headMemoryD, t, len, payload, memory] ->
      plet (int headLengthD) $ \headLength ->
        plet (int headMemoryD) $ \headMemory ->
          pconstr headNode $ \tag fs ->
            bytes h #== pblake2b_256 # (pconstant dataNodeDomain <> pnodePreimage # tag # fs)
              #&& headLength #== nodeField 0 tag fs
              #&& headMemory #== nodeField 1 tag fs
              #&& pconstr
                tailOption
                ( \tailTag tailFs ->
                    pcaseInt
                      tailTag
                      [ plet (pconstrFields (pat 0 tailFs)) $ \exact ->
                          bytes t #== plistNodeHash # exact
                            #&& pats [4, 5, 6] exact (\case
                              [tailLength, tailPayload, tailMemory] ->
                                int len #== int tailLength + 1
                                  #&& int payload #== headLength + int tailPayload
                                  #&& int memory #== headMemory + int tailMemory
                              _ -> perror)
                      , bytes t #== pconstant emptyDataListRoot
                          #&& int len #== 1
                          #&& int payload #== headLength
                          #&& int memory #== headMemory
                      ]
                )
    _ -> perror

-- Summaries ---------------------------------------------------------------------

-- | @empty_data_list_summary_v1()@: @DataSequenceSummaryV1 { root, 0, 0, 0 }@.
pemptyDataListSummary :: Term s PData
pemptyDataListSummary = pconstant (PD.Constr 0 [PD.B emptyDataListRoot, PD.I 0, PD.I 0, PD.I 0])

-- | @empty_data_pair_summary_v1()@.
pemptyDataPairSummary :: Term s PData
pemptyDataPairSummary = pconstant (PD.Constr 0 [PD.B emptyDataPairRoot, PD.I 0, PD.I 0, PD.I 0])

-- | @map_data_summary_v1(empty_data_pair_summary_v1())@.
emptyDataMapSummary :: PD.Data
emptyDataMapSummary = PD.Constr 0 [PD.B (blake (dataNodeDomain <> "\x85\x02\x00\x58\x20" <> emptyDataPairRoot <> "\x01\x04")), PD.I 1, PD.I 4]

{- | The parts of a summary (root, CBOR length, memory) and of a sequence
summary (root, length, payload length, memory).
-}
summaryParts :: Term s PData -> (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s b) -> Term s b
summaryParts d k = pats [0, 1, 2] (pconstrFields d) $ \case
  [root, cborLength, memory] -> plet (int cborLength) $ \c -> plet (int memory) $ \m -> k (bytes root) c m
  _ -> perror

sequenceParts :: Term s PData -> (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s b) -> Term s b
sequenceParts d k = pats [0, 1, 2, 3] (pconstrFields d) $ \case
  [root, len, payload, memory] -> plet (int len) $ \n -> plet (int payload) $ \p -> k (bytes root) n p (int memory)
  _ -> perror

-- | A sequence summary from its node's domain, encoded node and parts.
sequenceOf :: ByteString -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PData
sequenceOf domain body len payload memory =
  pconstrOf 0 [pB (pblake2b_256 # (pconstant domain <> body)), pI len, pI payload, pI memory]

{- | @prepend_data_list_summary_v1(head, tail)@; @checked@ says whether the
hashes and the 32-bit counts are checked, which the direct commitments, whose
parts are their own, leave out.
-}
prependList :: Bool -> Term s PData -> Term s PData -> Term s PData
prependList checked headSummary tailSummary =
  summaryParts headSummary $ \headRoot headLength headMemory ->
    sequenceParts tailSummary $ \tailRoot tailLength tailPayload tailMemory ->
      plet (tailLength + 1) $ \len ->
        plet (headLength + tailPayload) $ \payload ->
          plet (headMemory + tailMemory) $ \memory ->
            sequenceOf
              dataListNodeDomain
              ( (if checked then pconstant "\x87" <> phashItem # headRoot else pconstant "\x87\x58\x20" <> headRoot)
                  <> u32 checked headLength
                  <> pcborUint # headMemory
                  <> item checked tailRoot
                  <> u32 checked len
                  <> pcborUint # payload
                  <> pcborUint # memory
              )
              len
              payload
              memory

-- | @prepend_data_pair_summary_v1(key, value, tail)@, checked or not.
prependPair :: Bool -> Term s PData -> Term s PData -> Term s PData -> Term s PData
prependPair checked keySummary valueSummary tailSummary =
  summaryParts keySummary $ \keyRoot keyLength keyMemory ->
    summaryParts valueSummary $ \valueRoot valueLength valueMemory ->
      sequenceParts tailSummary $ \tailRoot tailLength tailPayload tailMemory ->
        plet (tailLength + 1) $ \len ->
          plet (keyLength + valueLength + tailPayload) $ \payload ->
            plet (keyMemory + valueMemory + tailMemory) $ \memory ->
              sequenceOf
                dataPairNodeDomain
                ( (if checked then pconstant "\x8a" <> phashItem # keyRoot else pconstant "\x8a\x58\x20" <> keyRoot)
                    <> u32 checked keyLength
                    <> pcborUint # keyMemory
                    <> item checked valueRoot
                    <> u32 checked valueLength
                    <> pcborUint # valueMemory
                    <> item checked tailRoot
                    <> u32 checked len
                    <> pcborUint # payload
                    <> pcborUint # memory
                )
                len
                payload
                memory

-- | @prepend_data_list_summary_v1(head, tail)@.
pprependDataListSummary :: Term s (PData :--> PData :--> PData)
pprependDataListSummary = phoistAcyclic $ plam $ prependList True

-- | @prepend_data_pair_summary_v1(key, value, tail)@.
pprependDataPairSummary :: Term s (PData :--> PData :--> PData :--> PData)
pprependDataPairSummary = phoistAcyclic $ plam $ prependPair True

-- | Unchecked 'pprependDataListSummary' for values computed by the decoder.
pprependDataListUnchecked :: Term s (PData :--> PData :--> PData)
pprependDataListUnchecked = phoistAcyclic $ plam $ prependList False

-- | Unchecked 'pprependDataPairSummary' for values computed by the decoder.
pprependDataPairUnchecked :: Term s (PData :--> PData :--> PData :--> PData)
pprependDataPairUnchecked = phoistAcyclic $ plam $ prependPair False

-- | A constructor node's fields: @list_cbor_length@ of the fields and their parts.
fieldsOf :: Term s PData -> (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s b) -> Term s b
fieldsOf fields k =
  sequenceParts fields $ \root len payload memory ->
    plet (plistCborLength # len # payload) $ \fieldsLength -> k root len fieldsLength memory

-- | @small_constr_data_summary_v1(constructor, fields)@.
psmallConstrDataSummary :: Term s (PInteger :--> PData :--> PData)
psmallConstrDataSummary = phoistAcyclic $ plam $ \c fields ->
  pguard (c #<= 127) $
    fieldsOf fields $ \root len fieldsLength fieldsMemory ->
      plet (pif (c #<= 6) 2 3 + fieldsLength) $ \cborLength ->
        plet (4 + fieldsMemory) $ \memory ->
          pdataNode (smallPreimage True c len root cborLength memory) cborLength memory

-- | A @ConstrLargeData@ summary; the constructor's root, length and memory are checked by the encoding.
largeConstr :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData
largeConstr constructorRoot constructorLength constructorMemory fields =
  fieldsOf fields $ \root len fieldsLength fieldsMemory ->
    plet (3 + constructorLength + fieldsLength) $ \cborLength ->
      plet (4 + fieldsMemory) $ \memory ->
        pdataNode
          (largePreimage True constructorRoot constructorLength constructorMemory len root cborLength memory)
          cborLength
          memory

{- | @large_constr_data_summary_from_cbor_v1(constructor_cbor_root,
constructor_cbor_length, constructor_memory, fields)@.
-}
plargeConstrDataSummaryFromCbor :: Term s (PByteString :--> PInteger :--> PInteger :--> PData :--> PData)
plargeConstrDataSummaryFromCbor = phoistAcyclic $ plam $ \constructorRoot constructorLength constructorMemory fields ->
  pguard (0 #< constructorLength #&& 5 #<= constructorMemory) $
    largeConstr constructorRoot constructorLength constructorMemory fields

{- | @large_constr_data_summary_v1(constructor, constructor_cbor_root, fields)@.
The constructor's CBOR length and memory are computed, so the checks of
@large_constr_data_summary_from_cbor_v1@ on them hold.
-}
plargeConstrDataSummary :: Term s (PInteger :--> PByteString :--> PData :--> PData)
plargeConstrDataSummary = phoistAcyclic $ plam $ \c constructorRoot fields ->
  pguard (127 #< c) $
    largeConstr constructorRoot (pintegerCborLength # c) (4 + pintegerMemory # c) fields

-- | @list_data_summary_v1(items)@.
plistDataSummary :: Term s (PData :--> PData)
plistDataSummary = phoistAcyclic $ plam $ \items ->
  fieldsOf items $ \root len cborLength itemsMemory ->
    plet (4 + itemsMemory) $ \memory ->
      pdataNode (sequencePreimage True "\x85\x03" len root cborLength memory) cborLength memory

-- | @map_data_summary_v1(entries)@.
pmapDataSummary :: Term s (PData :--> PData)
pmapDataSummary = phoistAcyclic $ plam $ \entries ->
  sequenceParts entries $ \root len payload entriesMemory ->
    plet (pmapCborLength # len # payload) $ \cborLength ->
      plet (4 + entriesMemory) $ \memory ->
        pdataNode (sequencePreimage True "\x85\x02" len root cborLength memory) cborLength memory

{- | @integer_data_summary_v1(integer, cbor_root)@. The CBOR length and the
memory are computed, so only the root is checked.
-}
pintegerDataSummary :: Term s (PInteger :--> PByteString :--> PData)
pintegerDataSummary = phoistAcyclic $ plam $ \n cborRoot ->
  pguard (plengthBS # cborRoot #== 32) $
    pintegerNode # cborRoot # (pintegerCborLength # n) # (4 + pintegerMemory # n)

{- | @bytes_data_summary_v1(bytes_length, bytes_root)@: a length from 0 to
'maxBytesDataLength', which covers the 32-bit checks of the length and of
its CBOR length, and a 32-byte root.
-}
pbytesDataSummary :: Term s (PInteger :--> PByteString :--> PData)
pbytesDataSummary = phoistAcyclic $ plam $ \len root ->
  pguard (0 #<= len #&& len #<= pconstant maxBytesDataLength #&& plengthBS # root #== 32) $
    pbytesSummary # len # root

-- Direct commitments ------------------------------------------------------------

-- | @commit_data_list@ with the given summary of an item.
commitList :: Term s (PData :--> PData) -> Term s (PBuiltinList PData :--> PData)
commitList summarise = pfix $ \self -> plam $ \xs ->
  pcaseList xs pemptyDataListSummary $ \x rest -> prependList False (summarise # x) (self # rest)

-- | @commit_data_pairs@ with the given summary of a key or value.
commitPairs :: Term s (PData :--> PData) -> Term s (PBuiltinList (PBuiltinPair PData PData) :--> PData)
commitPairs summarise = pfix $ \self -> plam $ \xs ->
  pcaseList xs pemptyDataPairSummary $ \entry rest ->
    punpair entry $ \k v -> prependPair False (summarise # k) (summarise # v) (self # rest)

{- | @semantic_data_summary_v1(data)@. The summaries it combines are its own,
so their hashes are 32 bytes and their counts in range; what can fail is a
byte string, an integer's CBOR or a large constructor's CBOR over 16,384
bytes (@bounded_blob_root_v1@), and a negative constructor (in 'pcborUint').
-}
psemanticDataSummary :: Term s (PData :--> PData)
psemanticDataSummary = phoistAcyclic $ pfix $ \self -> plam $ \d ->
  pforce $
    pchooseData
      # d
      # pdelay
        ( pconstr d $ \c fields ->
            sequenceParts (commitList self # fields) $ \root len payload fieldsMemory ->
              plet (pif (len #== 0) 1 (2 + payload)) $ \fieldsLength ->
                plet (4 + fieldsMemory) $ \memory ->
                  pif
                    (c #<= 127)
                    ( plet (pif (c #<= 6) 2 3 + fieldsLength) $ \cborLength ->
                        pdataNode (smallPreimage False c len root cborLength memory) cborLength memory
                    )
                    -- The builtin's length while @c@ is below 2^512; above, see the module's note.
                    ( plet (pserialiseData # pI c) $ \constructorCbor ->
                        plet (plengthBS # constructorCbor) $ \constructorLength ->
                          plet (3 + constructorLength + fieldsLength) $ \cborLength ->
                            pdataNode
                              (largePreimage False (pboundedBlobRoot # constructorCbor) constructorLength (4 + pintegerMemory # c) len root cborLength memory)
                              cborLength
                              memory
                    )
        )
      # pdelay
        ( sequenceParts (commitPairs self # (pasMap # d)) $ \root len payload entriesMemory ->
            plet (pheaderLength len + payload) $ \cborLength ->
              plet (4 + entriesMemory) $ \memory ->
                pdataNode (sequencePreimage False "\x85\x02" len root cborLength memory) cborLength memory
        )
      # pdelay
        ( sequenceParts (commitList self # (pasList # d)) $ \root len payload itemsMemory ->
            plet (pif (len #== 0) 1 (2 + payload)) $ \cborLength ->
              plet (4 + itemsMemory) $ \memory ->
                pdataNode (sequencePreimage False "\x85\x03" len root cborLength memory) cborLength memory
        )
      # pdelay
        ( plet (pserialiseData # d) $ \encoded ->
            pintegerNode # (pboundedBlobRoot # encoded) # (plengthBS # encoded) # (4 + pintegerMemory # (pasInt # d))
        )
      # pdelay
        ( plet (pasByteStr # d) $ \b ->
            pbytesSummary # (plengthBS # b) # (pboundedBlobRoot # b)
        )

-- | @commit_data_list(items)@.
pcommitDataList :: Term s (PBuiltinList PData :--> PData)
pcommitDataList = phoistAcyclic $ commitList psemanticDataSummary
