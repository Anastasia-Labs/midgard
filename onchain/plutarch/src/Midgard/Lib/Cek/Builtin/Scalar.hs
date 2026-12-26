{- | The second slice of the CEK builtin kernel (scalar relations, runtime
typing, BLS uncompress failure, semantic node helpers, and the remainder of
@cek-constant-v1.ak@ and @cek-proof-v1.ak@'s bounded blob root), from:

* @onchain/aiken/lib/midgard/cek-constant-v1.ak@ (completes the module:
  @encode_constant_type_v1@ with @constant_type_tags_v1@,
  @constant_semantic_projection@, @semantic_data_constant_root_v1@);
* @onchain/aiken/lib/midgard/cek-proof-v1.ak@ (@max_bounded_blob_bytes@,
  @bounded_blob_root_v1@);
* @onchain/aiken/lib/midgard/cek-builtin-v1.ak@ (the deferred readers
  @constant_type_v1@, @constant_payload_v1@, @bytes_v1@, @array_payload_v1@,
  @all_bit_indices_valid_v1@, @any_value_entry_v1@; @bool_data@,
  @power_of_256_v1@, @outside_signed_bound_v1@, @bls_scalar_in_bound_v1@,
  @outside_int64_v1@; @scalar_operands_v1@, @string_operands_v1@,
  @bytes_relation_v1@, @integer_order_relation_v1@, @result_is_constant_v1@,
  @result_is_selected_v1@, @result_is_scalar_v1@, @result_root_v1@;
  @bls_compressed_coordinate_v1@, @bls_uncompress_header_is_invalid_v1@,
  @bls_point_encoding_is_invalid_v1@, @bls_uncompress_encoding_is_invalid_v1@,
  @bls_uncompress_failure_v1@; @builtin_arguments_are_well_typed_v1@ with its
  kind tables and helpers, @revealed_runtime_payload_bytes_v1@;
  @summary_from_node_v1@, @top_node_matches_v1@, @canonical_integer_leaf_v1@,
  @case_constant_root_v1@, @case_constant_tag_v1@, @case_constant_values_v1@).

Every function takes values a fraud-proof script read from a redeemer or
datum, so each keeps every check of its Aiken function on values of the Aiken
types. On @Data@ of another shape the port reads the fields it uses by
position and ignores the rest.

Type equality in 'presultIsConstant', 'presultIsScalar' and
'pbuiltinArgumentsAreWellTyped' compares canonical type CBOR as bytes (see
"Midgard.Lib.Cek.Constant") after decoding the witness or type CBOR, replacing
@equalsData@ on @ConstantTypeV1@. 'pblsScalarInBound' divides @2 * scalar + 1@
by the constant @2^4096@ directly, matching what the Aiken compiler folds
@power_of_256_v1(512)@ into.
-}
module Midgard.Lib.Cek.Builtin.Scalar (
  -- * Constant completions
  pencodeConstantType,
  pconstantSemanticProjection,
  psemanticDataConstantRoot,

  -- * Proof bounded blob
  maxBoundedBlobBytes,
  pproofBoundedBlobRoot,

  -- * Constant readers and helpers
  pconstantTypeOf,
  pconstantPayloadOf,
  pbytes,
  parrayPayload,
  pboolData,
  pallBitIndicesValid,
  panyValueEntry,
  presultRoot,

  -- * Bounds
  ppowerOf256,
  poutsideSignedBound,
  pblsScalarInBound,
  poutsideInt64,

  -- * Scalar operands and relations
  pscalarOperands,
  pstringOperands,
  pbytesRelation,
  pintegerOrderRelation,
  presultIsConstant,
  presultIsSelected,
  presultIsScalar,

  -- * BLS uncompress failure
  pblsCompressedCoordinate,
  pblsUncompressHeaderIsInvalid,
  pblsPointEncodingIsInvalid,
  pblsUncompressEncodingIsInvalid,
  pblsUncompressFailure,

  -- * Runtime typing
  pbuiltinArgumentsAreWellTyped,
  prevealedRuntimePayloadBytes,

  -- * Semantic node and case-constant helpers
  psummaryFromNode,
  ptopNodeMatches,
  pcanonicalIntegerLeaf,
  pcaseConstantRoot,
  pcaseConstantTag,
  pcaseConstantValues,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Midgard.Lib.Cek.Bls (fieldPrime, pg1PointIsInvalid, pg2PointIsInvalid)
import Midgard.Lib.Cek.Builtin (exactly, pconstantWitnessOf, pvalueRoot)
import Midgard.Lib.Cek.Constant (
  booleanType,
  byteStringType,
  dataType,
  integerType,
  pconstantPayload,
  pconstantPayloadMemorySize,
  pconstantType,
  pdecodeConstantPayload,
  pdecodeConstantType,
  pdecodeConstantWitness,
  psemanticMemorySize,
  pstringMemorySize,
  stringType,
 )
import Midgard.Lib.Cek.Proof (emptySequenceRoot, phashConstantValueOf, psequenceNode)
import Midgard.Lib.CekData (
  emptyDataListRoot,
  pboundedBlobRoot,
  pbytesMemory,
  pdataNodeCborLength,
  pdataNodeMemory,
  phashBlobChunkChecked,
  phashDataNode,
  pintegerMemory,
  psameSummary,
  psemanticDataSummary,
  pverifyDataNode,
 )
import Midgard.Lib.CekStagedBlob (pconcatBalanced)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pguard,
  pinvert,
  pisEmpty,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (pbytesSummary, pintegerNode)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256, pkeccak_256, pripemd_160)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- Constant completions ----------------------------------------------------------

-- | Prepends the canonical type CBOR tags of a @ConstantTypeV1@ onto @suffix@.
pencodeTypeTags :: Term s (PData :--> PByteString :--> PByteString)
pencodeTypeTags = phoistAcyclic $ pfix $ \self -> plam $ \t suffix ->
  pconstr t $ \i fs ->
    let leaf tagByte = pconsByte # tagByte # suffix
        unary tagByte = pconsByte # tagByte # (self # pat 0 fs # suffix)
     in pcaseInt
          i
          [ leaf 0
          , leaf 1
          , leaf 2
          , leaf 3
          , leaf 4
          , unary 5
          , pats [0, 1] fs (\case [a, b] -> pconsByte # 6 # (self # a # (self # b # suffix)); _ -> perror)
          , leaf 8
          , leaf 9
          , leaf 10
          , leaf 11
          , unary 12
          , leaf 13
          ]

-- | @cek_constant_v1.encode_constant_type_v1(constant_type)@.
pencodeConstantType :: Term s (PData :--> PByteString)
pencodeConstantType = phoistAcyclic $ plam $ \t ->
  pconsByte # 0x9f # (pencodeTypeTags # t # pconstant "\xff")

-- | @cek_constant_v1.constant_semantic_projection(witness)@ handed on as @(summary, memory)@.
pconstantSemanticProjection :: Term s (PData :--> (PData :--> PInteger :--> r) :--> r)
pconstantSemanticProjection = phoistAcyclic $ plam $ \w k ->
  pdecodeConstantWitness w $ \t payload ->
    k # (psemanticDataSummary # payload) # (psemanticMemorySize # t # payload)

-- | @hash_blob_chunk_v1(#"9f08ff")@, precomputed for 'psemanticDataConstantRoot'.
dataTypeChunkHash :: ByteString
dataTypeChunkHash = Builtins.fromBuiltin (Builtins.blake2b_256 (Builtins.toBuiltin ("MidgardCekBlobChunkV1\x43" <> dataType)))

-- | @cek_constant_v1.semantic_data_constant_root_v1(summary)@.
psemanticDataConstantRoot :: Term s (PData :--> PByteString)
psemanticDataConstantRoot = phoistAcyclic $ plam $ \summary ->
  pats [0, 1, 2] (pconstrFields summary) $ \case
    [root, cborLength, memory] ->
      phashConstantValueOf True (pconstant dataTypeChunkHash) (pasByteStr # root) (pasInt # cborLength) (pasInt # memory)
    _ -> perror

-- Proof bounded blob ------------------------------------------------------------

-- | @cek_proof_v1.max_bounded_blob_bytes@.
maxBoundedBlobBytes :: Integer
maxBoundedBlobBytes = 9215

{- | @cek_proof_v1.bounded_blob_root_v1(bytes)@: at most 9,215 bytes, hashed
with the same flat-balanced 4,095-byte tree as 'pboundedBlobRoot'.
-}
pproofBoundedBlobRoot :: Term s (PByteString :--> PByteString)
pproofBoundedBlobRoot = phoistAcyclic $ plam $ \b ->
  pguard (plengthBS # b #<= pconstant maxBoundedBlobBytes) (pboundedBlobRoot # b)

-- Constant readers and helpers --------------------------------------------------

{- | @constant_type_v1(value)@: decodes the witness of a @ConstantValue@ or
the @type_cbor@ of a @SemanticConstantValue@; fails on opaque and Miller-loop
values.
-}
pconstantTypeOf :: Term s (PData :--> PData)
pconstantTypeOf = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ pconstantType # pat 0 fs
      , pdecodeConstantType # (pasByteStr # pat 0 fs)
      ]

-- | @constant_payload_v1(value)@.
pconstantPayloadOf :: Term s (PData :--> PData)
pconstantPayloadOf = phoistAcyclic $ plam $ \value ->
  pconstantPayload # (pconstantWitnessOf # value)

-- | @bytes_v1(value)@: decodes the witness once, matching @byteStringType@.
pbytes :: Term s (PData :--> PByteString)
pbytes = phoistAcyclic $ plam $ \value ->
  pats [0, 1] (pconstrFields (pconstantWitnessOf # value)) $ \case
    [typeCbor, payloadCbor] ->
      pguard (pasByteStr # typeCbor #== pconstant byteStringType) $
        pasByteStr # (pdecodeConstantPayload # (pasByteStr # payloadCbor))
    _ -> perror

-- | @array_payload_v1(value)@: the element type and the items, handed on.
parrayPayload :: Term s (PData :--> (PData :--> PBuiltinList PData :--> r) :--> r)
parrayPayload = phoistAcyclic $ plam $ \value k ->
  pdecodeConstantWitness (pconstantWitnessOf # value) $ \t payload ->
    pconstr t $ \i fs -> pguard (i #== 11) (k # pat 0 fs # (pasList # payload))

-- | @bool_data(value)@.
pboolData :: Term s PBool -> Term s PData
pboolData b = pif b (pconstant (PD.Constr 1 [])) (pconstant (PD.Constr 0 []))

-- | @all_bit_indices_valid_v1(indices, bit_length)@.
pallBitIndicesValid :: Term s (PBuiltinList PInteger :--> PInteger :--> PBool)
pallBitIndicesValid = phoistAcyclic $ pfix $ \self -> plam $ \indices bitLen ->
  pcaseList indices (pconstant True) $ \idx rest ->
    0 #<= idx #&& idx #< bitLen #&& self # rest # bitLen

-- | @any_value_entry_v1(currencies, predicate)@.
panyValueEntry ::
  Term s (PBuiltinList (PBuiltinPair PData PData) :--> (PByteString :--> PByteString :--> PInteger :--> PBool) :--> PBool)
panyValueEntry = phoistAcyclic $ plam $ \currencies pred' ->
  ( pfix $ \goCur -> plam $ \cs ->
      pcaseList cs (pconstant False) $ \cur restCur ->
        punpair cur $ \symD tokensD ->
          plet (pasByteStr # symD) $ \sym ->
            ( pfix $ \goTok -> plam $ \ts ->
                pcaseList ts (goCur # restCur) $ \tok restTok ->
                  punpair tok $ \nameD qtyD ->
                    pred' # sym # (pasByteStr # nameD) # (pasInt # qtyD) #|| goTok # restTok
            )
              # (pasMap # tokensD)
  )
    # currencies

-- | @result_root_v1(result)@.
presultRoot :: Term s (PData :--> PByteString)
presultRoot = pvalueRoot

-- Bounds ------------------------------------------------------------------------

-- | @replicateByte@ builtin taking integer count and byte.
preplicateByte :: Term s (PInteger :--> PInteger :--> PByteString)
preplicateByte = punsafeBuiltin PLC.ReplicateByte

-- | @power_of_256_v1(n)@. Fails outside @[0, 8192]@ as @replicateByte@ does.
ppowerOf256 :: Term s (PInteger :--> PInteger)
ppowerOf256 = phoistAcyclic $ plam $ \n ->
  pbyteStringToInteger # pmostSignificantFirst # (pconsByte # 1 # (preplicateByte # n # 0))

-- | @outside_signed_bound_v1(value, bound)@ for a power-of-two @bound@.
poutsideSignedBound :: Term s (PInteger :--> PInteger :--> PBool)
poutsideSignedBound = phoistAcyclic $ plam $ \value bound ->
  pquot # (2 * value + 1) # bound #/= 0

{- | @bls_scalar_in_bound_v1(scalar)@: whether @scalar@ lies in
@[-2^4095, 2^4095 - 1]@. Uses the single @2^4096@ literal (which the Aiken
compiler also constant-folds @power_of_256_v1(512)@ into).
-}
pblsScalarInBound :: Term s (PInteger :--> PBool)
pblsScalarInBound = phoistAcyclic $ plam $ \scalar ->
  pquot # (2 * scalar + 1) # pconstant (2 ^ (4096 :: Int)) #== 0

-- | @outside_int64_v1(value)@.
poutsideInt64 :: Term s (PInteger :--> PBool)
poutsideInt64 = phoistAcyclic $ plam $ \value ->
  value #< (-9223372036854775808) #|| 9223372036854775807 #< value

-- Scalar operands and relations -------------------------------------------------

listOf :: [Term s PData] -> Term s (PBuiltinList PData)
listOf = foldr (\x xs -> pconsBuiltin # x # xs) (pcon PNil)

-- | @scalar_operands_v1(tag, arguments)@, handed on as @(byteOperands, integerOperands)@.
pscalarOperands :: Term s (PInteger :--> PBuiltinList PData :--> (PBuiltinList PData :--> PBuiltinList PData :--> r) :--> r)
pscalarOperands = phoistAcyclic $ plam $ \tag arguments k ->
  pif
    (tag #== 11)
    (exactly 2 arguments (\case [byte, bs] -> k # listOf [bs] # listOf [byte]; _ -> perror))
    $ pif
      (tag #== 12)
      (exactly 3 arguments (\case [start, len, bs] -> k # listOf [bs] # listOf [start, len]; _ -> perror))
      $ pif
        (tag #== 14)
        (exactly 2 arguments (\case [bs, idx] -> k # listOf [bs] # listOf [idx]; _ -> perror))
        (k # arguments # pcon PNil)

-- | @string_operands_v1(tag)@.
pstringOperands :: Term s (PInteger :--> PBool)
pstringOperands = phoistAcyclic $ plam $ \tag -> 22 #<= tag #&& tag #<= 24

-- | Concatenates two builtin lists.
pconcatList :: Term s (PBuiltinList a :--> PBuiltinList a :--> PBuiltinList a)
pconcatList = phoistAcyclic $ pfix $ \self -> plam $ \xs ys ->
  pcaseList xs ys $ \x rest -> pconsBuiltin # x # (self # rest # ys)

{- | @bytes_relation_v1(tag, operands, integers)@ returning a @ScalarResultV1@
as @Data@: @BytesResult@ (0), @StringResult@ (1), @IntegerResult@ (2),
@BoolResult@ (3). Each element of @operands@ is a @Data@ @List@ of @B@ pieces.

For tag 25 (@decodeUtf8@), @pdecodeUtf8@ rejects invalid UTF-8 and its
re-encoding is always the input bytes, so it is not re-encoded. For tag 14
(@indexByteString@), @pbyteAt@ already fails outside @[0, length)@. For tag
11 (@consByteString@), Plutus V3 variant E already fails outside @[0, 255]@.
For tag 12 (@sliceByteString@), Plutus V3 already decodes both @start@ and
@length@ as signed 64-bit machine @Int@ even when the slice is empty.
-}
pbytesRelation :: Term s (PInteger :--> PBuiltinList PData :--> PBuiltinList PInteger :--> PData)
pbytesRelation = phoistAcyclic $ plam $ \tag operands integers ->
  let oneOp k = exactly 1 operands $ \case
        [op] -> k (pconcatBalanced # (pasList # op))
        _ -> perror
      twoOps k = exactly 2 operands $ \case
        [a, b] -> k (pconcatBalanced # (pasList # a)) (pconcatBalanced # (pasList # b))
        _ -> perror
      singleBytes b = pconstrOf 0 [plistData # listOf [pB b]]
      singleString b = pconstrOf 1 [plistData # listOf [pB b]]
      intResult n = pconstrOf 2 [pI n]
      boolResult b = pconstrOf 3 [pboolData b]
      joinLists ctor = exactly 2 operands $ \case
        [l, r] -> pconstrOf ctor [plistData # (pconcatList # (pasList # l) # (pasList # r))]
        _ -> perror
      hashOp h = oneOp (\bs -> singleBytes (h # bs))
   in pif
        (tag #<= 25)
        ( pcaseInt
            (tag - 10)
            [ joinLists 0 -- 10: appendByteString
            , exactly 1 operands $ \case -- 11: consByteString
                [op] ->
                  pnonEmpty (pasList # op) $ \first rest ->
                    exactly 1 integers $ \case
                      [byte] -> pconstrOf 0 [plistData # (pconsBuiltin # pB (pconsByte # byte # (pasByteStr # first)) # rest)]
                      _ -> perror
                _ -> perror
            , oneOp $ \bs -> -- 12: sliceByteString
                exactly 2 integers $ \case
                  [start, len] ->
                    singleBytes (psliceBS # start # len # bs)
                  _ -> perror
            , oneOp (\bs -> intResult (plengthBS # bs)) -- 13: lengthOfByteString
            , oneOp $ \bs -> -- 14: indexByteString
                exactly 1 integers $ \case
                  [pos] -> intResult (pbyteAt bs pos)
                  _ -> perror
            , twoOps (\a b -> boolResult (a #== b)) -- 15: equalsByteString
            , twoOps (\a b -> boolResult (a #< b)) -- 16: lessThanByteString
            , twoOps (\a b -> boolResult (a #<= b)) -- 17: lessThanEqualsByteString
            , hashOp psha2_256 -- 18: sha2_256
            , hashOp psha3_256 -- 19: sha3_256
            , hashOp pblake2b_256 -- 20: blake2b_256
            , perror -- 21: verifyEd25519Signature
            , joinLists 1 -- 22: appendString
            , twoOps (\a b -> boolResult (a #== b)) -- 23: equalsString
            , oneOp singleBytes -- 24: encodeUtf8
            , oneOp (\bs -> pevaluated (pdecodeUtf8 # bs) (singleString bs)) -- 25: decodeUtf8
            ]
        )
        ( pif
            (tag #== 71)
            (hashOp pkeccak_256)
            (pif (tag #== 72) (hashOp pblake2b_224) (pguard (tag #== 86) (hashOp pripemd_160)))
        )

{- | @integer_order_relation_v1(tag, order)@, where @order@ is the constructor
index of Aiken's @Ordering@ (0 @Less@, 1 @Equal@, 2 @Greater@).
-}
pintegerOrderRelation :: Term s (PInteger :--> PInteger :--> PBool)
pintegerOrderRelation = phoistAcyclic $ plam $ \tag order ->
  pcaseInt (tag - 7) [order #== 1, order #== 0, order #/= 2]

{- | @result_is_constant_v1(result, expected_type, expected_payload)@. Type
equality uses canonical type CBOR bytes after decoding, avoiding @equalsData@
on @ConstantTypeV1@.
-}
presultIsConstant :: Term s (PData :--> PData :--> PData :--> PBool)
presultIsConstant = phoistAcyclic $ plam $ \result expectedType expectedPayload ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ pats [0, 1] (pconstrFields (pat 0 fs)) $ \case
          [typeCborD, _] ->
            plet (pasByteStr # typeCborD) $ \typeCbor ->
              pdecodeConstantWitness (pat 0 fs) $ \_ payload ->
                typeCbor #== pencodeConstantType # expectedType #&& payload #== expectedPayload
          _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (pasByteStr # typeCborD) $ \typeCbor ->
              pevaluated (pdecodeConstantType # typeCbor) (typeCbor #== pencodeConstantType # expectedType)
                #&& psameSummary # summary # (psemanticDataSummary # expectedPayload)
                #&& pasInt # memory #== pconstantPayloadMemorySize # expectedType # expectedPayload
          _ -> perror
      , pconstant False
      , pconstant False
      ]

-- | @result_is_selected_v1(result, selected)@.
presultIsSelected :: Term s (PData :--> PData :--> PBool)
presultIsSelected = phoistAcyclic $ plam $ \result selected ->
  result #== selected #|| pvalueRoot # result #== pvalueRoot # selected

-- | Precomputed @DataSummaryV1@ root of @Constr 0 []@ (False) and @Constr 1 []@ (True).
boolSummaryRoot :: Word8 -> ByteString
boolSummaryRoot tag =
  Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin $
    "MidgardCekDataNodeV1\x86\x00" <> BS.singleton tag <> "\x00\x58\x20" <> emptyDataListRoot <> "\x03\x04"

falseSummaryRoot, trueSummaryRoot :: ByteString
falseSummaryRoot = boolSummaryRoot 0
trueSummaryRoot = boolSummaryRoot 1

{- | @result_is_scalar_v1(result, expected)@ without @equalsData@ on types,
leaf payloads or summaries. For @StringResult@ against a
@SemanticConstantValue@, validates UTF-8 before comparing memory, matching
@constant_payload_memory_size_v1@'s call to @payload_matches_type@.
-}
presultIsScalar :: Term s (PData :--> PData :--> PBool)
presultIsScalar = phoistAcyclic $ plam $ \result expected ->
  pconstr expected $ \ei efs ->
    pconstr result $ \ri rfs ->
      let checkConst expectedTypeCbor eqPayload =
            pats [0, 1] (pconstrFields (pat 0 rfs)) $ \case
              [typeCborD, _] ->
                pdecodeConstantWitness (pat 0 rfs) $ \_ payload ->
                  pasByteStr # typeCborD #== pconstant expectedTypeCbor #&& eqPayload payload
              _ -> perror
          checkSem expectedTypeCbor summaryCheck memCheck =
            pats [0, 1, 2] rfs $ \case
              [typeCborD, summary, memory] ->
                plet (pasByteStr # typeCborD) $ \typeCbor ->
                  pevaluated (pdecodeConstantType # typeCbor) (typeCbor #== pconstant expectedTypeCbor)
                    #&& summaryCheck summary
                    #&& memCheck (pasInt # memory)
              _ -> perror
          checkBytesResult expectedTypeCbor isStr =
            plet (pconcatBalanced # (pasList # pat 0 efs)) $ \bs ->
              pcaseInt
                ri
                [ checkConst expectedTypeCbor (\p -> pasByteStr # p #== bs)
                , checkSem
                    expectedTypeCbor
                    (\s -> psameSummary # s # (pbytesSummary # (plengthBS # bs) # (pboundedBlobRoot # bs)))
                    ( \m ->
                        if isStr
                          then pevaluated (pdecodeUtf8 # bs) (m #== pstringMemorySize # bs)
                          else m #== pbytesMemory # (plengthBS # bs)
                    )
                , pconstant False
                , pconstant False
                ]
       in pcaseInt
            ei
            [ checkBytesResult byteStringType False
            , checkBytesResult stringType True
            , plet (pasInt # pat 0 efs) $ \n ->
                pcaseInt
                  ri
                  [ checkConst integerType (\p -> pasInt # p #== n)
                  , checkSem
                      integerType
                      ( \s ->
                          plet (pserialiseData # pI n) $ \enc ->
                            psameSummary # s # (pintegerNode # (pboundedBlobRoot # enc) # (plengthBS # enc) # (4 + pintegerMemory # n))
                      )
                      (\m -> m #== pintegerMemory # n)
                  , pconstant False
                  , pconstant False
                  ]
            , pconstr (pat 0 efs) $ \bt _ ->
                pcaseInt
                  ri
                  [ checkConst booleanType (\p -> pconstr p (\pt _ -> pt #== bt))
                  , checkSem
                      booleanType
                      ( \s ->
                          pats [0, 1, 2] (pconstrFields s) $ \case
                            [r, cl, sm] ->
                              pasByteStr # r #== pif (bt #== 1) (pconstant trueSummaryRoot) (pconstant falseSummaryRoot)
                                #&& pasInt # cl #== 3
                                #&& pasInt # sm #== 4
                            _ -> perror
                      )
                      (\m -> m #== 1)
                  , pconstant False
                  , pconstant False
                  ]
            ]

-- BLS uncompress failure --------------------------------------------------------

-- | @bls_compressed_coordinate_v1(encoded, offset)@.
pblsCompressedCoordinate :: Term s (PByteString :--> PInteger :--> PInteger)
pblsCompressedCoordinate = phoistAcyclic $ plam $ \encoded offset ->
  pbyteStringToInteger
    # pmostSignificantFirst
    # (pconsByte # (pmod # pbyteAt encoded offset # 32) # (psliceBS # (offset + 1) # 47 # encoded))

g1Infinity, g2Infinity :: ByteString
g1Infinity = BS.cons 0xc0 (BS.replicate 47 0)
g2Infinity = BS.cons 0xc0 (BS.replicate 95 0)

-- | @bls_uncompress_header_is_invalid_v1(tag, encoded)@ for @tag@ 59 (G1) or 66 (G2).
pblsUncompressHeaderIsInvalid :: Term s (PInteger :--> PByteString :--> PBool)
pblsUncompressHeaderIsInvalid = phoistAcyclic $ plam $ \tag encoded ->
  plet (pbyteAt encoded 0) $ \first ->
    pif
      (first #< 128)
      (pconstant True)
      ( pif
          (192 #<= first)
          (pinvert (encoded #== pif (tag #== 66) (pconstant g2Infinity) (pconstant g1Infinity)))
          ( pconstant fieldPrime #<= pblsCompressedCoordinate # encoded # 0
              #|| (tag #== 66 #&& pconstant fieldPrime #<= pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 48 # 48 # encoded))
          )
      )

-- | @bls_point_encoding_is_invalid_v1(tag, encoded)@ for @tag@ 59 (G1) or 66 (G2).
pblsPointEncodingIsInvalid :: Term s (PInteger :--> PByteString :--> PBool)
pblsPointEncodingIsInvalid = phoistAcyclic $ plam $ \tag encoded ->
  pif
    (64 #<= pmod # pbyteAt encoded 0 # 128)
    (pconstant False)
    ( pif
        (tag #== 59)
        (pg1PointIsInvalid # (pblsCompressedCoordinate # encoded # 0))
        (pg2PointIsInvalid # (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 48 # 48 # encoded)) # (pblsCompressedCoordinate # encoded # 0))
    )

{- | @bls_uncompress_encoding_is_invalid_v1(tag, encoded)@ for @tag@ 59 (G1, 48
bytes) or 66 (G2, 96 bytes). Decodes each 48-byte coordinate once rather than
twice (header and point checks fused).
-}
pblsUncompressEncodingIsInvalid :: Term s (PInteger :--> PByteString :--> PBool)
pblsUncompressEncodingIsInvalid = phoistAcyclic $ plam $ \tag encoded ->
  plet (pbyteAt encoded 0) $ \first ->
    pif
      (first #< 128)
      (pconstant True)
      ( pif
          (192 #<= first)
          (pinvert (encoded #== pif (tag #== 59) (pconstant g1Infinity) (pconstant g2Infinity)))
          ( plet (pblsCompressedCoordinate # encoded # 0) $ \c1 ->
              pif
                (tag #== 59)
                (pconstant fieldPrime #<= c1 #|| pg1PointIsInvalid # c1)
                ( plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 48 # 48 # encoded)) $ \c0 ->
                    pconstant fieldPrime #<= c1 #|| pconstant fieldPrime #<= c0 #|| pg2PointIsInvalid # c0 # c1
                )
          )
      )

-- | @bls_uncompress_failure_v1(tag, arguments)@ for @tag@ 59 (G1) or 66 (G2).
pblsUncompressFailure :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pblsUncompressFailure = phoistAcyclic $ plam $ \tag arguments ->
  exactly 1 arguments $ \case
    [source] ->
      plet (pbytes # source) $ \encoded ->
        pif
          (plengthBS # encoded #/= pif (tag #== 59) 48 96)
          (pconstant True)
          (pblsUncompressEncodingIsInvalid # tag # encoded)
    _ -> perror

-- Runtime typing ----------------------------------------------------------------

{- | Packed 3-byte-per-tag argument kind table for tags 0..100 (sentinel 255 for
unused slots). Tags 32 (@mkCons@), 36 (@chooseData@, 6 args) and 94
(@insertCoin@, 4 args) are dispatched separately.

Kind codes: 0 Any, 1 Int, 2 BS, 3 Str, 4 Unit, 5 Bool, 6 List, 7 Pair, 8 Data,
9 G1, 10 G2, 11 ML, 12 ListData, 13 ListDataPair, 14 ListInt, 15 Array,
16 Value, 17 ListG1, 18 ListG2.
-}
kindTable :: ByteString
kindTable =
  BS.pack . concatMap pad3 $
    [ [1, 1] -- 0 addInteger
    , [1, 1] -- 1 subtractInteger
    , [1, 1] -- 2 multiplyInteger
    , [1, 1] -- 3 divideInteger
    , [1, 1] -- 4 quotientInteger
    , [1, 1] -- 5 remainderInteger
    , [1, 1] -- 6 modInteger
    , [1, 1] -- 7 equalsInteger
    , [1, 1] -- 8 lessThanInteger
    , [1, 1] -- 9 lessThanEqualsInteger
    , [2, 2] -- 10 appendByteString
    , [1, 2] -- 11 consByteString
    , [1, 1, 2] -- 12 sliceByteString
    , [2] -- 13 lengthOfByteString
    , [2, 1] -- 14 indexByteString
    , [2, 2] -- 15 equalsByteString
    , [2, 2] -- 16 lessThanByteString
    , [2, 2] -- 17 lessThanEqualsByteString
    , [2] -- 18 sha2_256
    , [2] -- 19 sha3_256
    , [2] -- 20 blake2b_256
    , [2, 2, 2] -- 21 verifyEd25519Signature
    , [3, 3] -- 22 appendString
    , [3, 3] -- 23 equalsString
    , [3] -- 24 encodeUtf8
    , [2] -- 25 decodeUtf8
    , [5, 0, 0] -- 26 ifThenElse
    , [4, 0] -- 27 chooseUnit
    , [3, 0] -- 28 trace
    , [7] -- 29 fstPair
    , [7] -- 30 sndPair
    , [6, 0, 0] -- 31 chooseList
    , [] -- 32 mkCons (special-cased)
    , [6] -- 33 headList
    , [6] -- 34 tailList
    , [6] -- 35 nullList
    , [] -- 36 chooseData (special-cased, 6 args)
    , [1, 12] -- 37 constrData
    , [13] -- 38 mapData
    , [12] -- 39 listData
    , [1] -- 40 iData
    , [2] -- 41 bData
    , [8] -- 42 unConstrData
    , [8] -- 43 unMapData
    , [8] -- 44 unListData
    , [8] -- 45 unIData
    , [8] -- 46 unBData
    , [8, 8] -- 47 equalsData
    , [8, 8] -- 48 mkPairData
    , [4] -- 49 mkNilData
    , [4] -- 50 mkNilPairData
    , [8] -- 51 serialiseData
    , [2, 2, 2] -- 52 verifyEcdsaSecp256k1Signature
    , [2, 2, 2] -- 53 verifySchnorrSecp256k1Signature
    , [9, 9] -- 54 G1_add
    , [9] -- 55 G1_neg
    , [1, 9] -- 56 G1_scalarMul
    , [9, 9] -- 57 G1_equal
    , [9] -- 58 G1_compress
    , [2] -- 59 G1_uncompress
    , [2, 2] -- 60 G1_hashToGroup
    , [10, 10] -- 61 G2_add
    , [10] -- 62 G2_neg
    , [1, 10] -- 63 G2_scalarMul
    , [10, 10] -- 64 G2_equal
    , [10] -- 65 G2_compress
    , [2] -- 66 G2_uncompress
    , [2, 2] -- 67 G2_hashToGroup
    , [9, 10] -- 68 millerLoop
    , [11, 11] -- 69 mulMlResult
    , [11, 11] -- 70 finalVerify
    , [2] -- 71 keccak_256
    , [2] -- 72 blake2b_224
    , [5, 1, 1] -- 73 integerToByteString
    , [5, 2] -- 74 byteStringToInteger
    , [5, 2, 2] -- 75 andByteString
    , [5, 2, 2] -- 76 orByteString
    , [5, 2, 2] -- 77 xorByteString
    , [2] -- 78 complementByteString
    , [2, 1] -- 79 readBit
    , [2, 14, 5] -- 80 writeBits
    , [1, 1] -- 81 replicateByte
    , [2, 1] -- 82 shiftByteString
    , [2, 1] -- 83 rotateByteString
    , [2] -- 84 countSetBits
    , [2] -- 85 findFirstSetBit
    , [2] -- 86 ripemd_160
    , [1, 1, 1] -- 87 expModInteger
    , [1, 6] -- 88 dropList
    , [15] -- 89 lengthOfArray
    , [6] -- 90 listToArray
    , [15, 1] -- 91 indexArray
    , [14, 17] -- 92 G1_multiScalarMul
    , [14, 18] -- 93 G2_multiScalarMul
    , [] -- 94 insertCoin (special-cased, 4 args)
    , [2, 2, 16] -- 95 lookupCoin
    , [16, 16] -- 96 unionValue
    , [16, 16] -- 97 valueContains
    , [16] -- 98 valueData
    , [8] -- 99 unValueData
    , [1, 16] -- 100 scaleValue
    ]
  where
    pad3 :: [Word8] -> [Word8]
    pad3 xs = take 3 (xs <> repeat 255)

-- | Whether a canonical (already decoded) @type_cbor@ matches kind code @1..18@.
ptypeCborMatchesKind :: Term s (PByteString :--> PInteger :--> PBool)
ptypeCborMatchesKind = phoistAcyclic $ plam $ \typeCbor kind ->
  pcaseInt
    (kind - 1)
    [ typeCbor #== pconstant integerType -- 1 Int
    , typeCbor #== pconstant byteStringType -- 2 BS
    , typeCbor #== pconstant stringType -- 3 Str
    , typeCbor #== pconstant "\x9f\x03\xff" -- 4 Unit
    , typeCbor #== pconstant booleanType -- 5 Bool
    , pbyteAt typeCbor 1 #== 5 -- 6 List
    , pbyteAt typeCbor 1 #== 6 -- 7 Pair
    , typeCbor #== pconstant dataType -- 8 Data
    , typeCbor #== pconstant "\x9f\x09\xff" -- 9 G1
    , typeCbor #== pconstant "\x9f\x0a\xff" -- 10 G2
    , pconstant False -- 11 ML (constant is never RuntimeBlsMillerLoopValue)
    , typeCbor #== pconstant "\x9f\x05\x08\xff" -- 12 ListData
    , typeCbor #== pconstant "\x9f\x05\x06\x08\x08\xff" -- 13 ListDataPair
    , typeCbor #== pconstant "\x9f\x05\x00\xff" -- 14 ListInt
    , pbyteAt typeCbor 1 #== 12 -- 15 Array
    , typeCbor #== pconstant "\x9f\x0d\xff" -- 16 Value
    , typeCbor #== pconstant "\x9f\x05\x09\xff" -- 17 ListG1
    , typeCbor #== pconstant "\x9f\x05\x0a\xff" -- 18 ListG2
    ]

-- | @runtime_value_matches_kind_v1(value, kind)@ for kind code @0..18@.
pruntimeValueMatchesKind :: Term s (PData :--> PInteger :--> PBool)
pruntimeValueMatchesKind = phoistAcyclic $ plam $ \value kind ->
  pif
    (kind #== 0)
    (pconstant True)
    ( pconstr value $ \i fs ->
        pcaseInt
          i
          [ plet (pat 0 fs) $ \w ->
              pdecodeConstantWitness w $ \_ _ ->
                ptypeCborMatchesKind # (pasByteStr # pat 0 (pconstrFields w)) # kind
          , pats [0, 1, 2] fs $ \case
              [typeCborD, summary, memory] ->
                pguard
                  ( pats [0, 1, 2] (pconstrFields summary) (\case
                      [r, cl, sm] -> plengthBS # (pasByteStr # r) #== 32 #&& 0 #<= pasInt # cl #&& 0 #<= pasInt # sm
                      _ -> perror)
                      #&& 0 #<= pasInt # memory
                  )
                  ( plet (pasByteStr # typeCborD) $ \typeCbor ->
                      pevaluated (pdecodeConstantType # typeCbor) (ptypeCborMatchesKind # typeCbor # kind)
                  )
              _ -> perror
          , pconstant False -- 2 Lambda
          , pconstant False -- 3 Delay
          , pconstant False -- 4 Constr
          , pconstant False -- 5 Builtin
          , kind #== 11 -- 6 BlsMillerLoopValue
          ]
    )

{- | Validated canonical @type_cbor@ of a @RuntimeConstantValue@ or
@RuntimeSemanticConstantValue@ (for @mkCons@); returns @False@ via the
continuations on any other runtime value. Matches @runtime_constant_type_v1@
(semantic payload/memory are not checked there).
-}
runtimeConstantTypeCbor :: Term s PData -> Term s PBool -> (Term s PByteString -> Term s PBool) -> Term s PBool
runtimeConstantTypeCbor value onNone onSome =
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pdecodeConstantWitness w $ \_ _ ->
            onSome (pasByteStr # pat 0 (pconstrFields w))
      , plet (pasByteStr # pat 0 fs) $ \typeCbor ->
          pevaluated (pdecodeConstantType # typeCbor) (onSome typeCbor)
      , onNone
      , onNone
      , onNone
      , onNone
      , onNone
      ]

-- | @mk_cons_arguments_are_well_typed_v1(arguments)@.
pmkConsWellTyped :: Term s (PBuiltinList PData :--> PBool)
pmkConsWellTyped = phoistAcyclic $ plam $ \args ->
  pcaseList args (pconstant False) $ \elemVal r1 ->
    pcaseList r1 (pconstant False) $ \listVal r2 ->
      pcaseList r2 (pconstant True) (\_ _ -> pconstant False)
        #&& runtimeConstantTypeCbor
          listVal
          (pconstant False)
          ( \listCbor ->
              pbyteAt listCbor 1 #== 5
                #&& runtimeConstantTypeCbor
                  elemVal
                  (pconstant False)
                  (\elemCbor -> elemCbor #== pconsByte # 0x9f # (psliceBS # 2 # (plengthBS # listCbor - 2) # listCbor))
          )

-- | Whether a list has exactly 5 items (without inspecting them).
phas5 :: Term s (PBuiltinList a) -> Term s PBool
phas5 l0 =
  pcaseList l0 (pconstant False) $ \_ l1 ->
    pcaseList l1 (pconstant False) $ \_ l2 ->
      pcaseList l2 (pconstant False) $ \_ l3 ->
        pcaseList l3 (pconstant False) $ \_ l4 ->
          pcaseList l4 (pconstant False) $ \_ l5 -> pisEmpty l5

-- | @builtin_arguments_are_well_typed_v1(tag, arguments)@.
pbuiltinArgumentsAreWellTyped :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pbuiltinArgumentsAreWellTyped = phoistAcyclic $ plam $ \tag args ->
  pif
    (tag #== 32)
    (pmkConsWellTyped # args)
    $ pguard (0 #<= tag #&& tag #<= 100)
    $ pif
      (tag #== 36)
      (pcaseList args (pconstant False) $ \a0 r1 -> pruntimeValueMatchesKind # a0 # 8 #&& phas5 r1)
      $ pif
        (tag #== 94)
        ( pcaseList args (pconstant False) $ \a0 r1 ->
            pruntimeValueMatchesKind # a0 # 2
              #&& pcaseList r1 (pconstant False)
                ( \a1 r2 ->
                    pruntimeValueMatchesKind # a1 # 2
                      #&& pcaseList r2 (pconstant False)
                        ( \a2 r3 ->
                            pruntimeValueMatchesKind # a2 # 1
                              #&& pcaseList r3 (pconstant False)
                                (\a3 r4 -> pruntimeValueMatchesKind # a3 # 16 #&& pisEmpty r4)
                        )
                )
        )
        ( plet (tag * 3) $ \off ->
            pcaseList args (pconstant False) $ \a0 r1 ->
              pruntimeValueMatchesKind # a0 # pbyteAt (pconstant kindTable) off
                #&& plet (pbyteAt (pconstant kindTable) (off + 1))
                  ( \k1 ->
                      pif
                        (k1 #== 255)
                        (pisEmpty r1)
                        ( pcaseList r1 (pconstant False) $ \a1 r2 ->
                            pruntimeValueMatchesKind # a1 # k1
                              #&& plet (pbyteAt (pconstant kindTable) (off + 2))
                                ( \k2 ->
                                    pif
                                      (k2 #== 255)
                                      (pisEmpty r2)
                                      ( pcaseList r2 (pconstant False) $ \a2 r3 ->
                                          pruntimeValueMatchesKind # a2 # k2 #&& pisEmpty r3
                                      )
                                )
                        )
                  )
        )

-- | @revealed_runtime_payload_bytes_v1(arguments)@.
prevealedRuntimePayloadBytes :: Term s (PBuiltinList PData :--> PInteger)
prevealedRuntimePayloadBytes = phoistAcyclic $ pfix $ \self -> plam $ \args ->
  pcaseList args 0 $ \arg rest ->
    pconstr arg (\i fs -> pif (i #== 0) (plengthBS # (pasByteStr # pat 1 (pconstrFields (pat 0 fs)))) 0)
      + self # rest

-- Semantic node and case-constant helpers ---------------------------------------

-- | @summary_from_node_v1(node)@.
psummaryFromNode :: Term s (PData :--> PData)
psummaryFromNode = phoistAcyclic $ plam $ \node ->
  pconstrOf 0 [pB (phashDataNode # node), pI (pdataNodeCborLength # node), pI (pdataNodeMemory # node)]

{- | @top_node_matches_v1(summary, node, list_summary, pair_summary)@. Compares
the summary's three fields by parts without allocating a @DataSummaryV1@ or
calling @equalsData@.
-}
ptopNodeMatches :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
ptopNodeMatches = phoistAcyclic $ plam $ \summary node listSummary pairSummary ->
  pats [0, 1, 2] (pconstrFields summary) $ \case
    [root, cborLength, memory] ->
      pasByteStr # root #== phashDataNode # node
        #&& pasInt # cborLength #== pdataNodeCborLength # node
        #&& pasInt # memory #== pdataNodeMemory # node
        #&& pverifyDataNode # node # listSummary # pairSummary
    _ -> perror

-- | @canonical_integer_leaf_v1(summary, node, raw_cbor)@.
pcanonicalIntegerLeaf :: Term s (PData :--> PData :--> PByteString :--> PInteger)
pcanonicalIntegerLeaf = phoistAcyclic $ plam $ \summary node rawCbor ->
  pconstr node $ \tag fs ->
    pguard (tag #== 4) $
      pats [0, 1, 2] fs $ \case
        [cborRoot, cborLen, _] ->
          plet (plengthBS # rawCbor) $ \rawLen ->
            pguard
              ( 0 #< rawLen
                  #&& rawLen #<= pconstant maxBoundedBlobBytes
                  #&& pasByteStr # cborRoot #== pboundedBlobRoot # rawCbor
                  #&& pasInt # cborLen #== rawLen
              )
              $ plet (pasInt # (pdecodeConstantPayload # rawCbor))
              $ \n ->
                pguard
                  (ptopNodeMatches # summary # node # pconstant (PD.Constr 1 []) # pconstant (PD.Constr 1 []))
                  n
        _ -> perror

-- | @case_constant_root_v1(type_cbor, summary, memory)@.
pcaseConstantRoot :: Term s (PByteString :--> PData :--> PInteger :--> PByteString)
pcaseConstantRoot = phoistAcyclic $ plam $ \typeCbor summary memory ->
  pats [0, 1] (pconstrFields summary) $ \case
    [root, cborLength] ->
      phashConstantValueOf True (phashBlobChunkChecked # typeCbor) (pasByteStr # root) (pasInt # cborLength) memory
    _ -> perror

-- | @case_constant_tag_v1(tag)@: @CaseConstantBranch { tag, 0, empty_sequence_root_v1 }@.
pcaseConstantTag :: Term s (PInteger :--> PData)
pcaseConstantTag = phoistAcyclic $ plam $ \tag ->
  pconstrOf 0 [pI tag, pI 0, pB (pconstant emptySequenceRoot)]

-- | @case_constant_values_v1(first, second)@: pushes @first@ below @second@.
pcaseConstantValues :: Term s (PByteString :--> PByteString :--> PData)
pcaseConstantValues = phoistAcyclic $ plam $ \first second ->
  pguard (plengthBS # first #== 32 #&& plengthBS # second #== 32) $
    pconstrOf
      0
      [ pI 0
      , pI 2
      , pB (psequenceNode # second # (psequenceNode # first # pconstant emptySequenceRoot # 1) # 2)
      ]
