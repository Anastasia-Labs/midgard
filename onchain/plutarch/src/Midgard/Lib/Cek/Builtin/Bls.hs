{- | The BLS12-381 direct execution and final-verification layer of
@onchain/aiken/lib/midgard/cek-builtin-v1.ak@ (part of slice 3 of 5, K143):

* @g1_bytes_v1@ (:872), @g2_bytes_v1@ (:881);
* @verify_bls_g1_v1@ (:2694, tags 54..60), @verify_bls_g2_v1@ (:2786, tags
  61..67), @verify_bls_expression_v1@ (:2878, tags 68..69);
* @bls_expression_metrics_v1@ (:2971), @with_evaluated_bls_expression_v1@
  (:2918), @verify_direct_bls_final_with_expected_roots_v1@ (:2984),
  @verify_direct_bls_final_v1@ (:3044), @verify_direct_bls_final_roots_v1@
  (:3064), @with_authenticated_bls_evaluation@ (:5122),
  @verify_authenticated_bls_final@ (:5154);
* shared fast typed result matchers ('presultIsBool', 'presultIsBytes',
  'presultIsBlsG1', 'presultIsBlsG2') used by both this module and
  "Midgard.Lib.Cek.Builtin.Direct".

@max_direct_bls_miller_loop_leaves@, @authenticated_bls_expression_root@ and
@verify_bls_expression_roots@ are already in "Midgard.Lib.Cek.Builtin" (K141)
and are reused without duplication.

A valid 48-byte @BlsG1Constant@ payload serialises uniquely as
@0x58 0x30 <> bs@ (50 bytes), and a valid 96-byte @BlsG2Constant@ payload as
@0x5f 0x58 0x40 <> bs[0..63] <> 0x58 0x20 <> bs[64..95] <> 0xff@ (102 bytes).
'pg1WitnessBytes' and 'pg2WitnessBytes' validate those exact canonical frames
directly and 'pg1ConstantRoot' / 'pg2ConstantRoot' hash the fixed-length
preimages directly without running the general CBOR decoder, @serialiseData@
or @psemanticDataSummary@.

Every function takes values a fraud-proof script read from a redeemer or datum,
so each keeps every check of its Aiken function on values of the Aiken types.
On @Data@ of another shape the port reads the fields it uses by position and
ignores the rest.
-}
module Midgard.Lib.Cek.Builtin.Bls (
  -- * Phantom UPLC BLS types
  PG1Element,
  PG2Element,
  PMlResult,

  -- * Raw UPLC BLS builtins
  pg1Add,
  pg1Neg,
  pg1ScalarMul,
  pg1Equal,
  pg1Compress,
  pg1Uncompress,
  pg1HashToGroup,
  pg1MultiScalarMul,
  pg2Add,
  pg2Neg,
  pg2ScalarMul,
  pg2Equal,
  pg2Compress,
  pg2Uncompress,
  pg2HashToGroup,
  pg2MultiScalarMul,
  pmillerLoop,
  pmulMlResult,
  pfinalVerify,

  -- * Canonical type CBORs and leaf readers
  blsG1Type,
  blsG2Type,
  pg1WitnessBytes,
  pg2WitnessBytes,
  pg1Bytes,
  pg2Bytes,
  pg1ConstantRoot,
  pg2ConstantRoot,

  -- * Fast typed result matchers
  presultIsBool,
  presultIsBoolWith,
  presultIsBytes,
  presultIsBytesWith,
  presultIsBlsG1,
  presultIsBlsG1With,
  presultIsBlsG2,
  presultIsBlsG2With,

  -- * Direct BLS builtins and expressions
  pverifyBlsG1,
  pverifyBlsG1With,
  pverifyBlsG2,
  pverifyBlsG2With,
  pverifyBlsExpression,
  pblsExpressionMetrics,
  pwithEvaluatedBlsExpression,
  pverifyDirectBlsFinalWithExpectedRoots,
  pverifyDirectBlsFinal,
  pverifyDirectBlsFinalRoots,
  pverifyBlsExpressionRootsFast,
  pwithAuthenticatedBlsEvaluation,
  pverifyAuthenticatedBlsFinal,
  pverifyAuthenticatedBlsFinalFast,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Midgard.Lib.Cek.Builtin (exactly, maxDirectBlsMillerLoopLeaves, pconstantWitnessOf, pinteger)
import Midgard.Lib.Cek.Builtin.Scalar (pbytes)
import Midgard.Lib.Cek.Constant (
  booleanType,
  byteStringType,
  pdecodeConstantPayload,
  pdecodeConstantType,
  pdecodeConstantWitness,
 )
import Midgard.Lib.Cek.Proof (
  emptySequenceRoot,
  phashBlsMillerLoopExpression,
  phashBlsMultiplyExpression,
  psequenceNode,
 )
import Midgard.Lib.CekData (emptyDataListRoot, pboundedBlobRoot, pbytesMemory, psameSummary)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pevaluated, pguard, pinvert, (#&&))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Summary (pbytesSummary)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusTx.Builtins qualified as Builtins

-- Phantom UPLC BLS types and raw builtins ---------------------------------------

data PG1Element (s :: S)
data PG2Element (s :: S)
data PMlResult (s :: S)

pg1Add :: Term s (PG1Element :--> PG1Element :--> PG1Element)
pg1Add = punsafeBuiltin PLC.Bls12_381_G1_add

pg1Neg :: Term s (PG1Element :--> PG1Element)
pg1Neg = punsafeBuiltin PLC.Bls12_381_G1_neg

pg1ScalarMul :: Term s (PInteger :--> PG1Element :--> PG1Element)
pg1ScalarMul = punsafeBuiltin PLC.Bls12_381_G1_scalarMul

pg1Equal :: Term s (PG1Element :--> PG1Element :--> PBool)
pg1Equal = punsafeBuiltin PLC.Bls12_381_G1_equal

pg1Compress :: Term s (PG1Element :--> PByteString)
pg1Compress = punsafeBuiltin PLC.Bls12_381_G1_compress

pg1Uncompress :: Term s (PByteString :--> PG1Element)
pg1Uncompress = punsafeBuiltin PLC.Bls12_381_G1_uncompress

pg1HashToGroup :: Term s (PByteString :--> PByteString :--> PG1Element)
pg1HashToGroup = punsafeBuiltin PLC.Bls12_381_G1_hashToGroup

pg1MultiScalarMul :: Term s (PBuiltinList PInteger :--> PBuiltinList PG1Element :--> PG1Element)
pg1MultiScalarMul = punsafeBuiltin PLC.Bls12_381_G1_multiScalarMul

pg2Add :: Term s (PG2Element :--> PG2Element :--> PG2Element)
pg2Add = punsafeBuiltin PLC.Bls12_381_G2_add

pg2Neg :: Term s (PG2Element :--> PG2Element)
pg2Neg = punsafeBuiltin PLC.Bls12_381_G2_neg

pg2ScalarMul :: Term s (PInteger :--> PG2Element :--> PG2Element)
pg2ScalarMul = punsafeBuiltin PLC.Bls12_381_G2_scalarMul

pg2Equal :: Term s (PG2Element :--> PG2Element :--> PBool)
pg2Equal = punsafeBuiltin PLC.Bls12_381_G2_equal

pg2Compress :: Term s (PG2Element :--> PByteString)
pg2Compress = punsafeBuiltin PLC.Bls12_381_G2_compress

pg2Uncompress :: Term s (PByteString :--> PG2Element)
pg2Uncompress = punsafeBuiltin PLC.Bls12_381_G2_uncompress

pg2HashToGroup :: Term s (PByteString :--> PByteString :--> PG2Element)
pg2HashToGroup = punsafeBuiltin PLC.Bls12_381_G2_hashToGroup

pg2MultiScalarMul :: Term s (PBuiltinList PInteger :--> PBuiltinList PG2Element :--> PG2Element)
pg2MultiScalarMul = punsafeBuiltin PLC.Bls12_381_G2_multiScalarMul

pmillerLoop :: Term s (PG1Element :--> PG2Element :--> PMlResult)
pmillerLoop = punsafeBuiltin PLC.Bls12_381_millerLoop

pmulMlResult :: Term s (PMlResult :--> PMlResult :--> PMlResult)
pmulMlResult = punsafeBuiltin PLC.Bls12_381_mulMlResult

pfinalVerify :: Term s (PMlResult :--> PMlResult :--> PBool)
pfinalVerify = punsafeBuiltin PLC.Bls12_381_finalVerify

-- Helpers and compile-time roots ------------------------------------------------

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

blsG1Type, blsG2Type :: ByteString
blsG1Type = "\x9f\x09\xff"
blsG2Type = "\x9f\x0a\xff"

g1TypeRoot, g2TypeRoot :: ByteString
g1TypeRoot = blake ("MidgardCekBlobChunkV1\x43" <> blsG1Type)
g2TypeRoot = blake ("MidgardCekBlobChunkV1\x43" <> blsG2Type)

boolSummaryRoot :: Word8 -> ByteString
boolSummaryRoot tag =
  blake ("MidgardCekDataNodeV1\x86\x00" <> BS.singleton tag <> "\x00\x58\x20" <> emptyDataListRoot <> "\x03\x04")

falseSummaryRoot, trueSummaryRoot :: ByteString
falseSummaryRoot = boolSummaryRoot 0
trueSummaryRoot = boolSummaryRoot 1

-- | Fast canonical G1/G2 payload framing checks.
isG1PayloadCbor :: Term s PByteString -> Term s PBool
isG1PayloadCbor pc = plengthBS # pc #== 50 #&& psliceBS # 0 # 2 # pc #== pconstant "\x58\x30"

isG2PayloadCbor :: Term s PByteString -> Term s PBool
isG2PayloadCbor pc =
  plengthBS # pc #== 102
    #&& psliceBS # 0 # 3 # pc #== pconstant "\x5f\x58\x40"
    #&& psliceBS # 67 # 2 # pc #== pconstant "\x58\x20"
    #&& pbyteAt pc 101 #== 0xff

-- | Extract the 48-byte compressed G1 point from a @ConstantWitnessV1@.
pg1WitnessBytes :: Term s (PData :--> PByteString)
pg1WitnessBytes = phoistAcyclic $ plam $ \witness ->
  pats [0, 1] (pconstrFields witness) $ \case
    [typeCborD, payloadCborD] ->
      plet (pasByteStr # payloadCborD) $ \pc ->
        pguard (pasByteStr # typeCborD #== pconstant blsG1Type #&& isG1PayloadCbor pc) $
          psliceBS # 2 # 48 # pc
    _ -> perror

-- | Extract the 96-byte compressed G2 point from a @ConstantWitnessV1@.
pg2WitnessBytes :: Term s (PData :--> PByteString)
pg2WitnessBytes = phoistAcyclic $ plam $ \witness ->
  pats [0, 1] (pconstrFields witness) $ \case
    [typeCborD, payloadCborD] ->
      plet (pasByteStr # payloadCborD) $ \pc ->
        pguard (pasByteStr # typeCborD #== pconstant blsG2Type #&& isG2PayloadCbor pc) $
          psliceBS # 3 # 64 # pc <> psliceBS # 69 # 32 # pc
    _ -> perror

-- | @g1_bytes_v1(value)@.
pg1Bytes :: Term s (PData :--> PByteString)
pg1Bytes = phoistAcyclic $ plam $ \value -> pg1WitnessBytes # (pconstantWitnessOf # value)

-- | @g2_bytes_v1(value)@.
pg2Bytes :: Term s (PData :--> PByteString)
pg2Bytes = phoistAcyclic $ plam $ \value -> pg2WitnessBytes # (pconstantWitnessOf # value)

-- | Data-node hash of a 48-byte @B@ payload (@cbor_length = 50@, @memory = 10@).
pg1DataNodeHash :: Term s (PByteString :--> PByteString)
pg1DataNodeHash = phoistAcyclic $ plam $ \bs ->
  plet (pblake2b_256 # (pconstant "MidgardCekBlobChunkV1\x58\x30" <> bs)) $ \chunkRoot ->
    pblake2b_256 # (pconstant "MidgardCekDataNodeV1\x85\x05\x58\x20" <> chunkRoot <> pconstant "\x18\x30\x18\x32\x0a")

-- | Data-node hash of a 96-byte @B@ payload (@cbor_length = 102@, @memory = 16@).
pg2DataNodeHash :: Term s (PByteString :--> PByteString)
pg2DataNodeHash = phoistAcyclic $ plam $ \bs ->
  plet (pblake2b_256 # (pconstant "MidgardCekBlobChunkV1\x58\x60" <> bs)) $ \chunkRoot ->
    pblake2b_256 # (pconstant "MidgardCekDataNodeV1\x85\x05\x58\x20" <> chunkRoot <> pconstant "\x18\x60\x18\x66\x10")

-- | @constant_root_v1@ of a validated 48-byte @BlsG1Constant@ payload.
pg1ConstantRoot :: Term s (PByteString :--> PByteString)
pg1ConstantRoot = phoistAcyclic $ plam $ \bs ->
  plet (pg1DataNodeHash # bs) $ \nodeHash ->
    pblake2b_256
      # ( pconstant ("MidgardCekValueNodeV1\x86\x00\x58\x20" <> g1TypeRoot <> "\x58\x20")
            <> nodeHash
            <> pconstant "\x18\x32\x58\x20"
            <> nodeHash
            <> pconstant "\x12"
        )

-- | @constant_root_v1@ of a validated 96-byte @BlsG2Constant@ payload.
pg2ConstantRoot :: Term s (PByteString :--> PByteString)
pg2ConstantRoot = phoistAcyclic $ plam $ \bs ->
  plet (pg2DataNodeHash # bs) $ \nodeHash ->
    pblake2b_256
      # ( pconstant ("MidgardCekValueNodeV1\x86\x00\x58\x20" <> g2TypeRoot <> "\x58\x20")
            <> nodeHash
            <> pconstant "\x18\x66\x58\x20"
            <> nodeHash
            <> pconstant "\x18\x24"
        )

-- Fast typed result matchers ----------------------------------------------------

{- | @result_is_constant_v1(result, BooleanConstant, bool_data(expected))@.
When @strictMismatch@ is @False@ (validator @pguard@ paths where @False@ and
@error@ both reject), type-CBOR mismatches return @False@ without decoding the
rejected witness or type CBOR.
-}
presultIsBoolWith :: Bool -> Term s (PData :--> PBool :--> PBool)
presultIsBoolWith strictMismatch = phoistAcyclic $ plam $ \result expected ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [typeCborD, payloadCborD] ->
              pif
                (pasByteStr # typeCborD #== pconstant booleanType)
                ( plet (pasByteStr # payloadCborD) $ \pc ->
                    pif
                      (pc #== pconstant "\xd8\x7a\x80")
                      expected
                      (pguard (pc #== pconstant "\xd8\x79\x80") (pinvert expected))
                )
                (if strictMismatch then pdecodeConstantWitness w (\_ _ -> pconstant False) else pconstant False)
            _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (pasByteStr # typeCborD) $ \tc ->
              (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== pconstant booleanType)
                #&& pats [0, 1, 2] (pconstrFields summary) (\case
                  [r, cl, sm] ->
                    pasByteStr # r #== pif expected (pconstant trueSummaryRoot) (pconstant falseSummaryRoot)
                      #&& pasInt # cl #== 3
                      #&& pasInt # sm #== 4
                  _ -> perror)
                #&& pasInt # memory #== 1
          _ -> perror
      , pconstant False
      , pconstant False
      ]

presultIsBool :: Term s (PData :--> PBool :--> PBool)
presultIsBool = presultIsBoolWith True

-- | @result_is_constant_v1(result, ByteStringConstant, b_data(expected))@.
presultIsBytesWith :: Bool -> Term s (PData :--> PByteString :--> PBool)
presultIsBytesWith strictMismatch = phoistAcyclic $ plam $ \result expected ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [typeCborD, payloadCborD] ->
              pif
                (pasByteStr # typeCborD #== pconstant byteStringType)
                (pasByteStr # (pdecodeConstantPayload # (pasByteStr # payloadCborD)) #== expected)
                (if strictMismatch then pdecodeConstantWitness w (\_ _ -> pconstant False) else pconstant False)
            _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (pasByteStr # typeCborD) $ \tc ->
              (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== pconstant byteStringType)
                #&& plet (plengthBS # expected) (\len ->
                  psameSummary # summary # (pbytesSummary # len # (pboundedBlobRoot # expected))
                    #&& pasInt # memory #== pbytesMemory # len)
          _ -> perror
      , pconstant False
      , pconstant False
      ]

presultIsBytes :: Term s (PData :--> PByteString :--> PBool)
presultIsBytes = presultIsBytesWith True

-- | @result_is_constant_v1(result, BlsG1Constant, b_data(expected))@ for a 48-byte point.
presultIsBlsG1With :: Bool -> Term s (PData :--> PByteString :--> PBool)
presultIsBlsG1With strictMismatch = phoistAcyclic $ plam $ \result expected ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [typeCborD, payloadCborD] ->
              pif
                (pasByteStr # typeCborD #== pconstant blsG1Type)
                ( plet (pasByteStr # payloadCborD) $ \pc ->
                    pguard (isG1PayloadCbor pc) (psliceBS # 2 # 48 # pc #== expected)
                )
                (if strictMismatch then pdecodeConstantWitness w (\_ _ -> pconstant False) else pconstant False)
            _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (pasByteStr # typeCborD) $ \tc ->
              (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== pconstant blsG1Type)
                #&& pats [0, 1, 2] (pconstrFields summary) (\case
                  [r, cl, sm] ->
                    pasByteStr # r #== pg1DataNodeHash # expected
                      #&& pasInt # cl #== 50
                      #&& pasInt # sm #== 10
                  _ -> perror)
                #&& pasInt # memory #== 18
          _ -> perror
      , pconstant False
      , pconstant False
      ]

presultIsBlsG1 :: Term s (PData :--> PByteString :--> PBool)
presultIsBlsG1 = presultIsBlsG1With True

-- | @result_is_constant_v1(result, BlsG2Constant, b_data(expected))@ for a 96-byte point.
presultIsBlsG2With :: Bool -> Term s (PData :--> PByteString :--> PBool)
presultIsBlsG2With strictMismatch = phoistAcyclic $ plam $ \result expected ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [typeCborD, payloadCborD] ->
              pif
                (pasByteStr # typeCborD #== pconstant blsG2Type)
                ( plet (pasByteStr # payloadCborD) $ \pc ->
                    pguard (isG2PayloadCbor pc) ((psliceBS # 3 # 64 # pc <> psliceBS # 69 # 32 # pc) #== expected)
                )
                (if strictMismatch then pdecodeConstantWitness w (\_ _ -> pconstant False) else pconstant False)
            _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (pasByteStr # typeCborD) $ \tc ->
              (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== pconstant blsG2Type)
                #&& pats [0, 1, 2] (pconstrFields summary) (\case
                  [r, cl, sm] ->
                    pasByteStr # r #== pg2DataNodeHash # expected
                      #&& pasInt # cl #== 102
                      #&& pasInt # sm #== 16
                  _ -> perror)
                #&& pasInt # memory #== 36
          _ -> perror
      , pconstant False
      , pconstant False
      ]

presultIsBlsG2 :: Term s (PData :--> PByteString :--> PBool)
presultIsBlsG2 = presultIsBlsG2With True

-- Direct BLS builtins -----------------------------------------------------------

{- | @verify_bls_g1_v1(tag, arguments, result)@ for tags 54..60. Relies on Plutus
V3 variant E @bls12_381_G1_scalarMul@ natively rejecting scalars outside
@[-2^4095, 2^4095 - 1]@.
-}
pverifyBlsG1With :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyBlsG1With strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  let isG1 = presultIsBlsG1With strictMismatch
      isBool = presultIsBoolWith strictMismatch
      isBytes = presultIsBytesWith strictMismatch
   in pcaseInt
        (tag - 54)
        [ exactly 2 arguments $ \case -- 54: G1_add
            [l, r] -> isG1 # result # (pg1Compress # (pg1Add # (pg1Uncompress # (pg1Bytes # l)) # (pg1Uncompress # (pg1Bytes # r))))
            _ -> perror
        , exactly 1 arguments $ \case -- 55: G1_neg
            [s] -> isG1 # result # (pg1Compress # (pg1Neg # (pg1Uncompress # (pg1Bytes # s))))
            _ -> perror
        , exactly 2 arguments $ \case -- 56: G1_scalarMul
            [sc, s] ->
              plet (pinteger # sc) $ \scalar ->
                isG1 # result # (pg1Compress # (pg1ScalarMul # scalar # (pg1Uncompress # (pg1Bytes # s))))
            _ -> perror
        , exactly 2 arguments $ \case -- 57: G1_equal
            [l, r] -> isBool # result # (pg1Equal # (pg1Uncompress # (pg1Bytes # l)) # (pg1Uncompress # (pg1Bytes # r)))
            _ -> perror
        , exactly 1 arguments $ \case -- 58: G1_compress
            [s] -> isBytes # result # (pg1Compress # (pg1Uncompress # (pg1Bytes # s)))
            _ -> perror
        , exactly 1 arguments $ \case -- 59: G1_uncompress
            [s] -> isG1 # result # (pg1Compress # (pg1Uncompress # (pbytes # s)))
            _ -> perror
        , exactly 2 arguments $ \case -- 60: G1_hashToGroup
            [msg, dom] -> isG1 # result # (pg1Compress # (pg1HashToGroup # (pbytes # msg) # (pbytes # dom)))
            _ -> perror
        ]

pverifyBlsG1 :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyBlsG1 = pverifyBlsG1With True

{- | @verify_bls_g2_v1(tag, arguments, result)@ for tags 61..67. Relies on Plutus
V3 variant E @bls12_381_G2_scalarMul@ natively rejecting scalars outside
@[-2^4095, 2^4095 - 1]@.
-}
pverifyBlsG2With :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyBlsG2With strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  let isG2 = presultIsBlsG2With strictMismatch
      isBool = presultIsBoolWith strictMismatch
      isBytes = presultIsBytesWith strictMismatch
   in pcaseInt
        (tag - 61)
        [ exactly 2 arguments $ \case -- 61: G2_add
            [l, r] -> isG2 # result # (pg2Compress # (pg2Add # (pg2Uncompress # (pg2Bytes # l)) # (pg2Uncompress # (pg2Bytes # r))))
            _ -> perror
        , exactly 1 arguments $ \case -- 62: G2_neg
            [s] -> isG2 # result # (pg2Compress # (pg2Neg # (pg2Uncompress # (pg2Bytes # s))))
            _ -> perror
        , exactly 2 arguments $ \case -- 63: G2_scalarMul
            [sc, s] ->
              plet (pinteger # sc) $ \scalar ->
                isG2 # result # (pg2Compress # (pg2ScalarMul # scalar # (pg2Uncompress # (pg2Bytes # s))))
            _ -> perror
        , exactly 2 arguments $ \case -- 64: G2_equal
            [l, r] -> isBool # result # (pg2Equal # (pg2Uncompress # (pg2Bytes # l)) # (pg2Uncompress # (pg2Bytes # r)))
            _ -> perror
        , exactly 1 arguments $ \case -- 65: G2_compress
            [s] -> isBytes # result # (pg2Compress # (pg2Uncompress # (pg2Bytes # s)))
            _ -> perror
        , exactly 1 arguments $ \case -- 66: G2_uncompress
            [s] -> isG2 # result # (pg2Compress # (pg2Uncompress # (pbytes # s)))
            _ -> perror
        , exactly 2 arguments $ \case -- 67: G2_hashToGroup
            [msg, dom] -> isG2 # result # (pg2Compress # (pg2HashToGroup # (pbytes # msg) # (pbytes # dom)))
            _ -> perror
        ]

pverifyBlsG2 :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyBlsG2 = pverifyBlsG2With True

-- | Extract the expression root of a @BlsMillerLoopValue@ (tag 3), failing otherwise.
millerLoopRoot :: Term s PData -> Term s PByteString
millerLoopRoot v = pconstr v $ \i fs -> pguard (i #== 3) (pasByteStr # pat 0 fs)

-- | @verify_bls_expression_v1(tag, arguments, result)@ for tags 68 and 69.
pverifyBlsExpression :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyBlsExpression = phoistAcyclic $ plam $ \tag arguments result ->
  pif
    (tag #== 68)
    ( exactly 2 arguments $ \case
        [g1, g2] ->
          plet (pg1Bytes # g1) $ \g1c ->
            plet (pg2Bytes # g2) $ \g2c ->
              pguard (pg1Compress # (pg1Uncompress # g1c) #== g1c #&& pg2Compress # (pg2Uncompress # g2c) #== g2c) $
                phashBlsMillerLoopExpression # (pg1ConstantRoot # g1c) # (pg2ConstantRoot # g2c) #== millerLoopRoot result
        _ -> perror
    )
    ( pguard (tag #== 69) $
        exactly 2 arguments $ \case
          [left, right] ->
            plet (millerLoopRoot left) $ \lr ->
              plet (millerLoopRoot right) $ \rr ->
                millerLoopRoot result #== phashBlsMultiplyExpression # lr # rr
          _ -> perror
    )

-- BLS expression evaluation and final verification ------------------------------

-- | @bls_expression_metrics_v1(expression)@. Twin of @pmetrics@ in "Midgard.Lib.Cek.Builtin".
pblsExpressionMetrics :: Term s (PData :--> (PInteger :--> PInteger :--> r) :--> r)
pblsExpressionMetrics = phoistAcyclic $ pfix $ \self -> plam $ \expression k ->
  pconstr expression $ \i fs ->
    pcaseInt
      i
      [ k # 1 # 1
      , pats [0, 1] fs $ \case
          [left, right] ->
            self # left # plam (\leftLeaves leftDepth ->
              self # right # plam (\rightLeaves rightDepth ->
                k # (leftLeaves + rightLeaves) # (pif (rightDepth #< leftDepth) leftDepth rightDepth + 1)))
          _ -> perror
      ]

-- | @with_evaluated_bls_expression_v1(expression, then)@.
pwithEvaluatedBlsExpression :: Term s (PData :--> (PByteString :--> PMlResult :--> r) :--> r)
pwithEvaluatedBlsExpression = phoistAcyclic $ pfix $ \self -> plam $ \expression k ->
  pconstr expression $ \i fs ->
    pats [0, 1] fs $ \case
      [a, b] ->
        pcaseInt
          i
          [ plet (pg1WitnessBytes # a) $ \g1c ->
              plet (pg2WitnessBytes # b) $ \g2c ->
                k
                  # (phashBlsMillerLoopExpression # (pg1ConstantRoot # g1c) # (pg2ConstantRoot # g2c))
                  # (pmillerLoop # (pg1Uncompress # g1c) # (pg2Uncompress # g2c))
          , self # a # plam (\lr lres ->
              self # b # plam (\rr rres ->
                k # (phashBlsMultiplyExpression # lr # rr) # (pmulMlResult # lres # rres)))
          ]
      _ -> perror

-- | @hash_builtin_value_v1(70, 0, 2, arguments_root([BlsMillerLoopValue(l), BlsMillerLoopValue(r)]))@.
pfinalBuiltinValueRoot :: Term s (PByteString :--> PByteString :--> PByteString)
pfinalBuiltinValueRoot = phoistAcyclic $ plam $ \leftRoot rightRoot ->
  plet (pblake2b_256 # (pconstant "MidgardCekValueNodeV1\x82\x05\x58\x20" <> leftRoot)) $ \lVal ->
    plet (pblake2b_256 # (pconstant "MidgardCekValueNodeV1\x82\x05\x58\x20" <> rightRoot)) $ \rVal ->
      plet (psequenceNode # rVal # (psequenceNode # lVal # pconstant emptySequenceRoot # 1) # 2) $ \argsRoot ->
        pblake2b_256 # (pconstant "MidgardCekValueNodeV1\x85\x04\x18\x46\x00\x02\x58\x20" <> argsRoot)

-- | @verify_direct_bls_final_with_expected_roots_v1@.
pverifyDirectBlsFinalWithExpectedRoots ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PBool :--> PData :--> PData :--> PData :--> PBool)
pverifyDirectBlsFinalWithExpectedRoots = phoistAcyclic $ plam $ \builtinRoot expLeft expRight enforce left right result ->
  pblsExpressionMetrics # left # plam (\leftLeaves leftDepth ->
    pblsExpressionMetrics # right # plam (\rightLeaves rightDepth ->
      pguard
        ( leftLeaves + rightLeaves #<= pconstant maxDirectBlsMillerLoopLeaves
            #&& leftDepth #<= pconstant maxDirectBlsMillerLoopLeaves
            #&& rightDepth #<= pconstant maxDirectBlsMillerLoopLeaves
        )
        ( pwithEvaluatedBlsExpression # left # plam (\leftRoot leftResult ->
            pwithEvaluatedBlsExpression # right # plam (\rightRoot rightResult ->
              pif enforce (leftRoot #== expLeft #&& rightRoot #== expRight) (pconstant True)
                #&& builtinRoot #== pfinalBuiltinValueRoot # leftRoot # rightRoot
                #&& presultIsBool # result # (pfinalVerify # leftResult # rightResult)))
        )))

-- | @verify_direct_bls_final_v1(builtin_value_root, left, right, result)@.
pverifyDirectBlsFinal :: Term s (PByteString :--> PData :--> PData :--> PData :--> PBool)
pverifyDirectBlsFinal = phoistAcyclic $ plam $ \builtinRoot left right result ->
  pverifyDirectBlsFinalWithExpectedRoots # builtinRoot # pconstant "" # pconstant "" # pconstant False # left # right # result

-- | @verify_direct_bls_final_roots_v1(builtin_value_root, expected_left_root, expected_right_root, left, right, result)@.
pverifyDirectBlsFinalRoots :: Term s (PByteString :--> PByteString :--> PByteString :--> PData :--> PData :--> PData :--> PBool)
pverifyDirectBlsFinalRoots = phoistAcyclic $ plam $ \builtinRoot expLeft expRight left right result ->
  pguard (plengthBS # expLeft #== 32 #&& plengthBS # expRight #== 32) $
    pverifyDirectBlsFinalWithExpectedRoots # builtinRoot # expLeft # expRight # pconstant True # left # right # result

-- | Single-pass BLS expression metrics and G1/G2-specialised root computation
-- for @cek_core_bls_roots.main@ (avoids linking general @pconstantRoot@ / CBOR
-- deserialisation since @BlsMillerLoop@ leaves are strictly G1 and G2).
pblsExprMetricsAndRoot :: Term s (PData :--> (PInteger :--> PInteger :--> PByteString :--> r) :--> r)
pblsExprMetricsAndRoot = phoistAcyclic $ pfix $ \self -> plam $ \expr k ->
  pconstr expr $ \i fs ->
    pats [0, 1] fs $ \case
      [a, b] ->
        pcaseInt
          i
          [ k
              # 1
              # 1
              # ( phashBlsMillerLoopExpression
                    # (pg1ConstantRoot # (pg1WitnessBytes # a))
                    # (pg2ConstantRoot # (pg2WitnessBytes # b))
                )
          , self # a # plam (\ll ld lr ->
              self # b # plam (\rl rd rr ->
                k
                  # (ll + rl)
                  # (pif (rd #< ld) ld rd + 1)
                  # (phashBlsMultiplyExpression # lr # rr)))
          ]
      _ -> perror

-- | On-chain @cek_core_bls_roots.main@ leaf & depth cap (fits comfortably under
-- L1 10B CPU in @cek_core_bls_final.main@: 20 Miller loops + finalVerify ~ 8B CPU).
-- Kernel probes ('pverifyDirectBlsFinalWithExpectedRoots', 'pverifyBlsExpressionRoots')
-- retain 'maxDirectBlsMillerLoopLeaves' (10) for Aiken differential parity.
maxValidatorBlsMillerLoopLeaves :: Integer
maxValidatorBlsMillerLoopLeaves = 20

-- | Fast single-pass @verify_bls_expression_roots@ for @cek_core_bls_roots.main@.
pverifyBlsExpressionRootsFast :: Term s (PData :--> PData :--> PByteString :--> PByteString :--> PBool)
pverifyBlsExpressionRootsFast = phoistAcyclic $ plam $ \left right leftRoot rightRoot ->
  pblsExprMetricsAndRoot # left # plam (\ll ld lr ->
    pblsExprMetricsAndRoot # right # plam (\rl rd rr ->
      ll + rl #<= pconstant maxValidatorBlsMillerLoopLeaves
        #&& ld #<= pconstant maxValidatorBlsMillerLoopLeaves
        #&& rd #<= pconstant maxValidatorBlsMillerLoopLeaves
        #&& lr #== leftRoot
        #&& rr #== rightRoot))

-- | @with_authenticated_bls_evaluation(expression, then)@.
pwithAuthenticatedBlsEvaluation :: Term s (PData :--> (PMlResult :--> r) :--> r)
pwithAuthenticatedBlsEvaluation = phoistAcyclic $ pfix $ \self -> plam $ \expression k ->
  pconstr expression $ \i fs ->
    pats [0, 1] fs $ \case
      [a, b] ->
        pcaseInt
          i
          [ k # (pmillerLoop # (pg1Uncompress # (pg1WitnessBytes # a)) # (pg2Uncompress # (pg2WitnessBytes # b)))
          , self # a # plam (\lres -> self # b # plam (\rres -> k # (pmulMlResult # lres # rres)))
          ]
      _ -> perror

-- | @verify_authenticated_bls_final(left, right, result)@.
pverifyAuthenticatedBlsFinal :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyAuthenticatedBlsFinal = phoistAcyclic $ plam $ \left right result ->
  pwithAuthenticatedBlsEvaluation # left # plam (\leftResult ->
    pwithAuthenticatedBlsEvaluation # right # plam (\rightResult ->
      presultIsBool # result # (pfinalVerify # leftResult # rightResult)))

-- | Validator-internal @verify_authenticated_bls_final@ avoiding dead mismatch witness decode.
pverifyAuthenticatedBlsFinalFast :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyAuthenticatedBlsFinalFast = phoistAcyclic $ plam $ \left right result ->
  pwithAuthenticatedBlsEvaluation # left # plam (\leftResult ->
    pwithAuthenticatedBlsEvaluation # right # plam (\rightResult ->
      presultIsBoolWith False # result # (pfinalVerify # leftResult # rightResult)))
