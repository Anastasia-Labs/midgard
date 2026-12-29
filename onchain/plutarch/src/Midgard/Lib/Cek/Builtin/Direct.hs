{- | Direct builtin execution, PV11 builtins, and shared leaf readers of
@onchain/aiken/lib/midgard/cek-builtin-v1.ak@ (slice 3 of 5, K143, paired with
"Midgard.Lib.Cek.Builtin.Bls"):

* leaf helpers and readers: @unit_data@ (:749), @pair_data@ (:753),
  @data_is_constr@ (:757), @data_is_map@ (:761), @data_is_list@ (:765),
  @data_is_integer@ (:769), @data_is_bytes@ (:773), @pair_payload_v1@ (:826),
  @data_payload_v1@ (:843), @value_payload_v1@ (:860), @ledger_value_v1@
  (:867), @semantic_integers_v1@ (:890),
  @max_direct_builtin_revealed_payload_bytes@ (:3277),
  @revealed_constant_payload_bytes_v1@ (:3279),
  @revealed_argument_payload_bytes_v1@ (:3288), @result_is_value_v1@ (:3088);
* direct verifiers for all 101 builtins (0..100):
  @verify_integer_binary_v1@ (:1077), @verify_bytes_v1@ (:1130),
  @verify_signature_v1@ (:1151), @verify_control_v1@ (:1189),
  @verify_pair_and_list_v1@ (:1217), @verify_choose_data_v1@ (:1276),
  @verify_data_v1@ (:1293), @verify_v3_bytes_v1@ (:2553),
  @verify_pv11_v1@ (:3101);
* top-level direct entry points:
  @verify_direct_scalar_semantics@ (:4682),
  @verify_direct_structured_semantics@ (:4723),
  @verify_pv11_semantics_v1@ (:4711),
  @verify_direct_builtin_v1@ (:3304).

Every function takes values a fraud-proof script read from a redeemer or datum,
so each keeps every check of its Aiken function on values of the Aiken types.
On @Data@ of another shape the port reads the fields it uses by position and
ignores the rest.

'pverifyBytes' executes directly on the constant payloads instead of building
single-piece @ScalarResultV1@ lists through @bytes_relation_v1@ and
@result_is_scalar_v1@. Known static result types ('presultIsInt',
'presultIsString', 'presultIsData', 'presultIsValue', plus
"Midgard.Lib.Cek.Builtin.Bls"'s 'presultIsBool', 'presultIsBytes',
'presultIsBlsG1', 'presultIsBlsG2') compare canonical type CBOR directly
without @equalsData@ on @ConstantTypeV1@ or @pencodeConstantType@.

Where this slice (K143, together with "Midgard.Lib.Cek.Builtin.Bls") ends and
K144 starts:

* Direct builtin execution (all 101 tags), BLS expressions and shared leaf
  readers: COMPLETE.
* Remaining in @cek-builtin-v1.ak@ for K144 and K145:
  1. Failure predicates (~675 lines): @verify_builtin_type_failure_v1@ (:3852),
     UTF-8 / integerToBytes / wrong_data_variant / secp256k1 / ECDSA / PV10 /
     PV11 failure predicates and verifiers (:3874-:4676, excluding BLS
     uncompress done in K142).
  2. Semantic builtin verification and case-constant selection (~1,689 lines):
     @semantic_constant_parts_v1@ and accessors (:534-:655, :673-:737),
     semantic Data / list / pair verifiers and helpers (:1426-:1974,
     :2370-:2552, :3349-:3470, :4749-:4980, :5022-:5085), and
     @case_constant_selection_v1@ (:2024-:2369).
-}
module Midgard.Lib.Cek.Builtin.Direct (
  -- * Phantom UPLC Value type and PV11 builtins
  PBuiltinValue,
  pinsertCoin,
  plookupCoin,
  punionValue,
  pvalueContains,
  pvalueData,
  punValueData,
  pscaleValue,

  -- * Leaf helpers and readers
  punitData,
  ppairData,
  pdataIsConstr,
  pdataIsMap,
  pdataIsList,
  pdataIsInteger,
  pdataIsBytes,
  ppairPayload,
  pdataPayload,
  pvaluePayload,
  pledgerValue,
  psemanticIntegers,
  maxDirectBuiltinRevealedPayloadBytes,
  prevealedConstantPayloadBytes,
  prevealedArgumentPayloadBytes,

  -- * Typed result matchers
  presultIsInt,
  presultIsString,
  presultIsData,
  presultIsValue,

  -- * Direct builtin verifiers
  pverifyIntegerBinary,
  pverifyBytes,
  pverifySignature,
  pverifyControl,
  pverifyPairAndList,
  pverifyChooseData,
  pverifyData,
  pverifyV3Bytes,
  pverifyPv11,

  -- * Top-level direct entry points
  pverifyDirectScalarSemantics,
  pverifyDirectScalarSemanticsFast,
  pverifyDirectStructuredSemantics,
  pverifyDirectStructuredSemanticsFast,
  pverifyPv11Semantics,
  pverifyPv11SemanticsFast,
  pverifyDirectBuiltin,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cek.Builtin (exactly, pboolean, pconstantWitnessOf, pinteger, pstringBytes, punit)
import Midgard.Lib.Cek.Builtin.Bls (
  PG1Element,
  PG2Element,
  pg1Compress,
  pg1MultiScalarMul,
  pg1Uncompress,
  pg2Compress,
  pg2MultiScalarMul,
  pg2Uncompress,
  presultIsBlsG1With,
  presultIsBlsG2With,
  presultIsBoolWith,
  presultIsBytesWith,
  pverifyBlsExpression,
  pverifyBlsG1,
  pverifyBlsG1With,
  pverifyBlsG2,
  pverifyBlsG2With,
 )
import Midgard.Lib.Cek.Builtin.Scalar (pbytes, pencodeConstantType, presultIsSelected)
import Midgard.Lib.Cek.Constant (
  dataType,
  integerType,
  pdataItemsMemory,
  pdataMemorySize,
  pdecodeConstantPayload,
  pdecodeConstantType,
  pdecodeConstantWitness,
  plengthOf,
  psemanticMemorySize,
  pstringMemorySize,
  pvalueDataIsCanonical,
  stringType,
 )
import Midgard.Lib.CekData (pboundedBlobRoot, pintegerMemory, psameSummary, psemanticDataSummary)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropList,
  pevaluated,
  pguard,
  pisEmpty,
  pnonEmpty,
  punpair,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (pbytesSummary, pintegerNode)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256, pkeccak_256, pripemd_160)
import Plutarch.Builtin.Integer (pexpModInteger)
import Plutarch.Internal.Term (punsafeConstantInternal)
import Plutarch.Prelude hiding (plistData, (#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- Phantom UPLC Value type and raw builtins --------------------------------------

data PBuiltinValue (s :: S)

pinsertCoin :: Term s (PByteString :--> PByteString :--> PInteger :--> PBuiltinValue :--> PBuiltinValue)
pinsertCoin = punsafeBuiltin PLC.InsertCoin

plookupCoin :: Term s (PByteString :--> PByteString :--> PBuiltinValue :--> PInteger)
plookupCoin = punsafeBuiltin PLC.LookupCoin

punionValue :: Term s (PBuiltinValue :--> PBuiltinValue :--> PBuiltinValue)
punionValue = punsafeBuiltin PLC.UnionValue

pvalueContains :: Term s (PBuiltinValue :--> PBuiltinValue :--> PBool)
pvalueContains = punsafeBuiltin PLC.ValueContains

pvalueData :: Term s (PBuiltinValue :--> PData)
pvalueData = punsafeBuiltin PLC.ValueData

punValueData :: Term s (PData :--> PBuiltinValue)
punValueData = punsafeBuiltin PLC.UnValueData

pscaleValue :: Term s (PInteger :--> PBuiltinValue :--> PBuiltinValue)
pscaleValue = punsafeBuiltin PLC.ScaleValue

pverifyEd25519 :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature

pverifyEcdsa :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEcdsa = punsafeBuiltin PLC.VerifyEcdsaSecp256k1Signature

pverifySchnorr :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifySchnorr = punsafeBuiltin PLC.VerifySchnorrSecp256k1Signature

pintegerToBytes :: Term s (PBool :--> PInteger :--> PInteger :--> PByteString)
pintegerToBytes = punsafeBuiltin PLC.IntegerToByteString

pbytesToInteger :: Term s (PBool :--> PByteString :--> PInteger)
pbytesToInteger = punsafeBuiltin PLC.ByteStringToInteger

pandBytes, porBytes, pxorBytes :: Term s (PBool :--> PByteString :--> PByteString :--> PByteString)
pandBytes = punsafeBuiltin PLC.AndByteString
porBytes = punsafeBuiltin PLC.OrByteString
pxorBytes = punsafeBuiltin PLC.XorByteString

pcomplementBytes :: Term s (PByteString :--> PByteString)
pcomplementBytes = punsafeBuiltin PLC.ComplementByteString

preadBit :: Term s (PByteString :--> PInteger :--> PBool)
preadBit = punsafeBuiltin PLC.ReadBit

pwriteBits :: Term s (PByteString :--> PBuiltinList PInteger :--> PBool :--> PByteString)
pwriteBits = punsafeBuiltin PLC.WriteBits

preplicateByte :: Term s (PInteger :--> PInteger :--> PByteString)
preplicateByte = punsafeBuiltin PLC.ReplicateByte

pshiftBytes, protateBytes :: Term s (PByteString :--> PInteger :--> PByteString)
pshiftBytes = punsafeBuiltin PLC.ShiftByteString
protateBytes = punsafeBuiltin PLC.RotateByteString

pcountSetBits, pfindFirstSetBit :: Term s (PByteString :--> PInteger)
pcountSetBits = punsafeBuiltin PLC.CountSetBits
pfindFirstSetBit = punsafeBuiltin PLC.FindFirstSetBit

pchooseDataB :: Term s (PData :--> a :--> a :--> a :--> a :--> a :--> a)
pchooseDataB = pforce (punsafeBuiltin PLC.ChooseData)

plistData :: Term s (PBuiltinList PData :--> PData)
plistData = punsafeBuiltin PLC.ListData

pconsG1 :: Term s (PG1Element :--> PBuiltinList PG1Element :--> PBuiltinList PG1Element)
pconsG1 = pforce (punsafeBuiltin PLC.MkCons)

pconsG2 :: Term s (PG2Element :--> PBuiltinList PG2Element :--> PBuiltinList PG2Element)
pconsG2 = pforce (punsafeBuiltin PLC.MkCons)

pnilG1 :: Term s (PBuiltinList PG1Element)
pnilG1 = punsafeConstantInternal (PLC.Some (PLC.ValueOf (PLC.DefaultUniApply PLC.DefaultUniProtoList PLC.DefaultUniBLS12_381_G1_Element) []))

pnilG2 :: Term s (PBuiltinList PG2Element)
pnilG2 = punsafeConstantInternal (PLC.Some (PLC.ValueOf (PLC.DefaultUniApply PLC.DefaultUniProtoList PLC.DefaultUniBLS12_381_G2_Element) []))

-- Canonical type CBORs ----------------------------------------------------------

listIntType, listDataType, listG1Type, listG2Type :: ByteString
listIntType = "\x9f\x05\x00\xff"
listDataType = "\x9f\x05\x08\xff"
listG1Type = "\x9f\x05\x09\xff"
listG2Type = "\x9f\x05\x0a\xff"

pairDataDataType, pairIntListDataType, listPairDataType, valueType :: ByteString
pairDataDataType = "\x9f\x06\x08\x08\xff"
pairIntListDataType = "\x9f\x06\x00\x05\x08\xff"
listPairDataType = "\x9f\x05\x06\x08\x08\xff"
valueType = "\x9f\x0d\xff"

-- Leaf helpers and readers ------------------------------------------------------

-- | @unit_data()@.
punitData :: Term s PData
punitData = pconstrOf 0 []

-- | @pair_data(first, second)@.
ppairData :: Term s (PData :--> PData :--> PData)
ppairData = phoistAcyclic $ plam $ \a b -> pconstrOf 0 [a, b]

-- | @data_is_constr@, @data_is_map@, @data_is_list@, @data_is_integer@, @data_is_bytes@.
pdataIsConstr, pdataIsMap, pdataIsList, pdataIsInteger, pdataIsBytes :: Term s (PData :--> PBool)
pdataIsConstr = phoistAcyclic $ plam $ \d -> pchooseDataB # d # pconstant True # pconstant False # pconstant False # pconstant False # pconstant False
pdataIsMap = phoistAcyclic $ plam $ \d -> pchooseDataB # d # pconstant False # pconstant True # pconstant False # pconstant False # pconstant False
pdataIsList = phoistAcyclic $ plam $ \d -> pchooseDataB # d # pconstant False # pconstant False # pconstant True # pconstant False # pconstant False
pdataIsInteger = phoistAcyclic $ plam $ \d -> pchooseDataB # d # pconstant False # pconstant False # pconstant False # pconstant True # pconstant False
pdataIsBytes = phoistAcyclic $ plam $ \d -> pchooseDataB # d # pconstant False # pconstant False # pconstant False # pconstant False # pconstant True

-- | @pair_payload_v1(value)@: hands on @(firstType, secondType, firstPayload, secondPayload)@.
ppairPayload :: Term s (PData :--> (PData :--> PData :--> PData :--> PData :--> r) :--> r)
ppairPayload = phoistAcyclic $ plam $ \value k ->
  pdecodeConstantWitness (pconstantWitnessOf # value) $ \t payload ->
    pconstr t $ \ti tfs ->
      pguard (ti #== 6) $
        pats [0, 1] tfs $ \case
          [ft, st] ->
            pats [0, 1] (pconstrFields payload) $ \case
              [fp, sp] -> k # ft # st # fp # sp
              _ -> perror
          _ -> perror

-- | @data_payload_v1(value)@.
pdataPayload :: Term s (PData :--> PData)
pdataPayload = phoistAcyclic $ plam $ \value ->
  pats [0, 1] (pconstrFields (pconstantWitnessOf # value)) $ \case
    [typeCborD, payloadCborD] ->
      pguard (pasByteStr # typeCborD #== pconstant dataType) $
        pdecodeConstantPayload # (pasByteStr # payloadCborD)
    _ -> perror

-- | Decode a @ValueConstant@'s canonical payload once.
pvalueConstantPayload :: Term s (PData :--> PData)
pvalueConstantPayload = phoistAcyclic $ plam $ \value ->
  pats [0, 1] (pconstrFields (pconstantWitnessOf # value)) $ \case
    [typeCborD, payloadCborD] ->
      pguard (pasByteStr # typeCborD #== pconstant valueType) $
        plet (pdecodeConstantPayload # (pasByteStr # payloadCborD)) $ \payload ->
          pguard (pvalueDataIsCanonical # payload) payload
    _ -> perror

-- | @value_payload_v1(value)@.
pvaluePayload :: Term s (PData :--> PBuiltinList (PBuiltinPair PData PData))
pvaluePayload = phoistAcyclic $ plam $ \value -> pasMap # (pvalueConstantPayload # value)

-- | @ledger_value_v1(value)@.
pledgerValue :: Term s (PData :--> PBuiltinValue)
pledgerValue = phoistAcyclic $ plam $ \value -> punValueData # (pvalueConstantPayload # value)

-- | @semantic_integers_v1(items)@.
psemanticIntegers :: Term s (PBuiltinList PData :--> PBuiltinList PInteger)
psemanticIntegers = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) $ \x rest -> pconsBuiltin # (pasInt # x) # (self # rest)

-- | @max_direct_builtin_revealed_payload_bytes@.
maxDirectBuiltinRevealedPayloadBytes :: Integer
maxDirectBuiltinRevealedPayloadBytes = 9215

-- | @revealed_constant_payload_bytes_v1(value)@.
prevealedConstantPayloadBytes :: Term s (PData :--> PInteger)
prevealedConstantPayloadBytes = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ plengthBS # (pasByteStr # pat 1 (pconstrFields (pat 0 fs)))
      , 0
      , 0
      , 0
      ]

-- | @revealed_argument_payload_bytes_v1(arguments)@.
prevealedArgumentPayloadBytes :: Term s (PBuiltinList PData :--> PInteger)
prevealedArgumentPayloadBytes = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs 0 $ \x rest -> prevealedConstantPayloadBytes # x + self # rest

-- Typed result matchers ---------------------------------------------------------

-- | @result_is_constant_v1(result, IntegerConstant, i_data(expected))@.
presultIsIntWith :: Bool -> Term s (PData :--> PInteger :--> PBool)
presultIsIntWith strictMismatch = phoistAcyclic $ plam $ \result expected ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [typeCborD, payloadCborD] ->
              pif
                (pasByteStr # typeCborD #== pconstant integerType)
                (pasInt # (pdecodeConstantPayload # (pasByteStr # payloadCborD)) #== expected)
                (if strictMismatch then pdecodeConstantWitness w (\_ _ -> pconstant False) else pconstant False)
            _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (pasByteStr # typeCborD) $ \tc ->
              (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== pconstant integerType)
                #&& plet (pserialiseData # pI expected) (\enc ->
                  plet (pintegerMemory # expected) (\m ->
                    psameSummary # summary # (pintegerNode # (pboundedBlobRoot # enc) # (plengthBS # enc) # (4 + m))
                      #&& pasInt # memory #== m))
          _ -> perror
      , pconstant False
      , pconstant False
      ]

presultIsInt :: Term s (PData :--> PInteger :--> PBool)
presultIsInt = presultIsIntWith True

{- | @result_is_constant_v1(result, StringConstant, b_data(expected))@ where
@expected@ is already valid UTF-8.
-}
presultIsStringWith :: Bool -> Term s (PData :--> PByteString :--> PBool)
presultIsStringWith strictMismatch = phoistAcyclic $ plam $ \result expected ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [typeCborD, payloadCborD] ->
              pif
                (pasByteStr # typeCborD #== pconstant stringType)
                ( plet (pasByteStr # (pdecodeConstantPayload # (pasByteStr # payloadCborD))) $ \pb ->
                    if strictMismatch
                      then pif (pb #== expected) (pconstant True) (pevaluated (pdecodeUtf8 # pb) (pconstant False))
                      else pb #== expected
                )
                (if strictMismatch then pdecodeConstantWitness w (\_ _ -> pconstant False) else pconstant False)
            _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (pasByteStr # typeCborD) $ \tc ->
              (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== pconstant stringType)
                #&& psameSummary # summary # (pbytesSummary # (plengthBS # expected) # (pboundedBlobRoot # expected))
                #&& pasInt # memory #== pstringMemorySize # expected
          _ -> perror
      , pconstant False
      , pconstant False
      ]

presultIsString :: Term s (PData :--> PByteString :--> PBool)
presultIsString = presultIsStringWith True

-- | @result_is_constant_v1(result, DataConstant, expected)@.
presultIsDataWith :: Bool -> Term s (PData :--> PData :--> PBool)
presultIsDataWith strictMismatch = phoistAcyclic $ plam $ \result expected ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [typeCborD, payloadCborD] ->
              pif
                (pasByteStr # typeCborD #== pconstant dataType)
                (pdecodeConstantPayload # (pasByteStr # payloadCborD) #== expected)
                (if strictMismatch then pdecodeConstantWitness w (\_ _ -> pconstant False) else pconstant False)
            _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (psemanticDataSummary # expected) $ \expSummary ->
              plet (pasByteStr # typeCborD) $ \tc ->
                (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== pconstant dataType)
                  #&& psameSummary # summary # expSummary
                  -- Field 2 of @psemanticDataSummary expected@ equals @pdataMemorySize expected@
                  -- by structural induction across all 5 Plutus Data constructors.
                  #&& pasInt # memory #== pasInt # pat 2 (pconstrFields expSummary)
          _ -> perror
      , pconstant False
      , pconstant False
      ]

presultIsData :: Term s (PData :--> PData :--> PBool)
presultIsData = presultIsDataWith True

-- | Entry count of a canonical @Value@ @Map@ payload (its semantic memory size).
pvalueEntries :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PInteger)
pvalueEntries = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs 0 $ \e rest -> punpair e (\_ tokens -> plengthOf # (pasMap # tokens)) + self # rest

-- | @result_is_value_v1(result, value)@.
presultIsValueWith :: Bool -> Term s (PData :--> PBuiltinValue :--> PBool)
presultIsValueWith strictMismatch = phoistAcyclic $ plam $ \result value ->
  plet (pvalueData # value) $ \expected ->
    pconstr result $ \i fs ->
      pcaseInt
        i
        [ plet (pat 0 fs) $ \w ->
            pats [0, 1] (pconstrFields w) $ \case
              [typeCborD, payloadCborD] ->
                pif
                  (pasByteStr # typeCborD #== pconstant valueType)
                  ( plet (pdecodeConstantPayload # (pasByteStr # payloadCborD)) $ \p ->
                      if strictMismatch
                        then pif (p #== expected) (pconstant True) (pguard (pvalueDataIsCanonical # p) (pconstant False))
                        else p #== expected
                  )
                  (if strictMismatch then pdecodeConstantWitness w (\_ _ -> pconstant False) else pconstant False)
              _ -> perror
        , pats [0, 1, 2] fs $ \case
            [typeCborD, summary, memory] ->
              plet (pasByteStr # typeCborD) $ \tc ->
                (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== pconstant valueType)
                  #&& psameSummary # summary # (psemanticDataSummary # expected)
                  #&& pasInt # memory #== pvalueEntries # (pasMap # expected)
            _ -> perror
        , pconstant False
        , pconstant False
        ]

presultIsValue :: Term s (PData :--> PBuiltinValue :--> PBool)
presultIsValue = presultIsValueWith True

{- | @result_is_constant_v1@ for a known canonical @type_cbor@ and valid
@expectedPayload@ whose semantic memory is forced only on the
@SemanticConstantValue@ arm.
-}
presultIsTypedCborWith :: Bool -> Term s (PData :--> PByteString :--> PData :--> PDelayed PInteger :--> PBool)
presultIsTypedCborWith strictMismatch = phoistAcyclic $ plam $ \result expectedTypeCbor expectedPayload expectedMemory ->
  pconstr result $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [typeCborD, payloadCborD] ->
              if strictMismatch
                then pdecodeConstantWitness w $ \_ payload ->
                  pasByteStr # typeCborD #== expectedTypeCbor #&& payload #== expectedPayload
                else
                  pasByteStr # typeCborD #== expectedTypeCbor
                    #&& pdecodeConstantPayload # (pasByteStr # payloadCborD) #== expectedPayload
            _ -> perror
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memory] ->
            plet (psemanticDataSummary # expectedPayload) $ \expSummary ->
              plet (pasByteStr # typeCborD) $ \tc ->
                (if strictMismatch then pevaluated (pdecodeConstantType # tc) else id) (tc #== expectedTypeCbor)
                  #&& psameSummary # summary # expSummary
                  #&& pasInt # memory #== pforce expectedMemory
          _ -> perror
      , pconstant False
      , pconstant False
      ]

-- Direct builtin verifiers ------------------------------------------------------

-- | @verify_integer_binary_v1(tag, arguments, result)@ for tags 0..9.
pverifyIntegerBinaryWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyIntegerBinaryWith strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  let isBool = presultIsBoolWith strictMismatch
      isInt = presultIsIntWith strictMismatch
   in exactly 2 arguments $ \case
        [leftVal, rightVal] ->
          plet (pinteger # leftVal) $ \left ->
            plet (pinteger # rightVal) $ \right ->
              pif
                (7 #<= tag)
                (isBool # result # pcaseInt (tag - 7) [left #== right, left #< right, left #<= right])
                ( isInt
                    # result
                    # pcaseInt
                      tag
                      [ left + right
                      , left - right
                      , left * right
                      , pdiv # left # right
                      , pquot # left # right
                      , prem # left # right
                      , pmod # left # right
                      ]
                )
        _ -> perror

pverifyIntegerBinary :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyIntegerBinary = pverifyIntegerBinaryWith True

-- | @verify_bytes_v1(tag, arguments, result)@ for tags 10..20, 22..25, 71, 72, 86.
pverifyBytesWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyBytesWith strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  let isBytes = presultIsBytesWith strictMismatch
      isInt = presultIsIntWith strictMismatch
      isBool = presultIsBoolWith strictMismatch
      isString = presultIsStringWith strictMismatch
      oneBytes k = exactly 1 arguments $ \case [a] -> k (pbytes # a); _ -> perror
      twoBytes k = exactly 2 arguments $ \case [a, b] -> k (pbytes # a) (pbytes # b); _ -> perror
      twoStrings k = exactly 2 arguments $ \case [a, b] -> k (pstringBytes # a) (pstringBytes # b); _ -> perror
      hashOp h = oneBytes (\bs -> isBytes # result # (h # bs))
   in pif
        (tag #<= 25)
        ( pcaseInt
            (tag - 10)
            [ twoBytes (\a b -> isBytes # result # (a <> b)) -- 10: appendByteString
            , exactly 2 arguments $ \case -- 11: consByteString
                [byteVal, bsVal] ->
                  plet (pbytes # bsVal) $ \bs ->
                    isBytes # result # (pconsByte # (pinteger # byteVal) # bs)
                _ -> perror
            , exactly 3 arguments $ \case -- 12: sliceByteString
                [startVal, lenVal, bsVal] ->
                  plet (pbytes # bsVal) $ \bs ->
                    isBytes # result # (psliceBS # (pinteger # startVal) # (pinteger # lenVal) # bs)
                _ -> perror
            , oneBytes (\bs -> isInt # result # (plengthBS # bs)) -- 13: lengthOfByteString
            , exactly 2 arguments $ \case -- 14: indexByteString
                [bsVal, idxVal] ->
                  plet (pbytes # bsVal) $ \bs ->
                    isInt # result # (pbyteAt bs (pinteger # idxVal))
                _ -> perror
            , twoBytes (\a b -> isBool # result # (a #== b)) -- 15: equalsByteString
            , twoBytes (\a b -> isBool # result # (a #< b)) -- 16: lessThanByteString
            , twoBytes (\a b -> isBool # result # (a #<= b)) -- 17: lessThanEqualsByteString
            , hashOp psha2_256 -- 18: sha2_256
            , hashOp psha3_256 -- 19: sha3_256
            , hashOp pblake2b_256 -- 20: blake2b_256
            , perror -- 21: verifyEd25519Signature
            , twoStrings (\a b -> isString # result # (a <> b)) -- 22: appendString
            , twoStrings (\a b -> isBool # result # (a #== b)) -- 23: equalsString
            , exactly 1 arguments $ \case -- 24: encodeUtf8
                [s] -> isBytes # result # (pstringBytes # s)
                _ -> perror
            , oneBytes (\bs -> pevaluated (pdecodeUtf8 # bs) (isString # result # bs)) -- 25: decodeUtf8
            ]
        )
        ( pif
            (tag #== 71)
            (hashOp pkeccak_256)
            (pif (tag #== 72) (hashOp pblake2b_224) (pguard (tag #== 86) (hashOp pripemd_160)))
        )

pverifyBytes :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyBytes = pverifyBytesWith True

{- | @verify_signature_v1(tag, arguments, result)@ for tags 21, 52 and 53.
Relies on Plutus V3's signature builtins enforcing exact key/message/signature
byte lengths.
-}
pverifySignatureWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifySignatureWith strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  exactly 3 arguments $ \case
    [keyVal, msgVal, sigVal] ->
      plet (pbytes # keyVal) $ \key ->
        plet (pbytes # msgVal) $ \msg ->
          plet (pbytes # sigVal) $ \sig ->
            presultIsBoolWith strictMismatch
              # result
              # pif
                (tag #== 21)
                (pverifyEd25519 # key # msg # sig)
                (pif (tag #== 52) (pverifyEcdsa # key # msg # sig) (pguard (tag #== 53) (pverifySchnorr # key # msg # sig)))
    _ -> perror

pverifySignature :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifySignature = pverifySignatureWith True

-- | @verify_control_v1(tag, arguments, result)@ for tags 26, 27 and 28.
pverifyControl :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyControl = phoistAcyclic $ plam $ \tag arguments result ->
  pcaseInt
    (tag - 26)
    [ exactly 3 arguments $ \case -- 26: ifThenElse
        [cond, whenTrue, whenFalse] -> presultIsSelected # result # pif (pboolean # cond) whenTrue whenFalse
        _ -> perror
    , exactly 2 arguments $ \case -- 27: chooseUnit
        [u, selected] -> pevaluated (punit # u) (presultIsSelected # result # selected)
        _ -> perror
    , exactly 2 arguments $ \case -- 28: trace
        [msg, selected] -> pevaluated (pstringBytes # msg) (presultIsSelected # result # selected)
        _ -> perror
    ]

-- | Decode a @ListConstant@ witness, passing its canonical @type_cbor@, decoded @ConstantTypeV1@ and items.
plistWitness :: Term s (PData :--> (PByteString :--> PData :--> PBuiltinList PData :--> r) :--> r)
plistWitness = phoistAcyclic $ plam $ \value k ->
  plet (pconstantWitnessOf # value) $ \w ->
    pdecodeConstantWitness w $ \t payload ->
      pconstr t $ \i _ ->
        pguard (i #== 5) (k # (pasByteStr # pat 0 (pconstrFields w)) # t # (pasList # payload))

-- | Decode a @ListConstant@ whose canonical @type_cbor@ is statically known.
pstaticListPayload :: Term s (PByteString :--> PData :--> PBuiltinList PData)
pstaticListPayload = phoistAcyclic $ plam $ \expectedTypeCbor value ->
  plet (pconstantWitnessOf # value) $ \w ->
    pguard (pasByteStr # pat 0 (pconstrFields w) #== expectedTypeCbor) $
      pdecodeConstantWitness w (\_ payload -> pasList # payload)

-- | @verify_pair_and_list_v1(tag, arguments, result)@ for tags 29..35.
pverifyPairAndListWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyPairAndListWith strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  let isTyped = presultIsTypedCborWith strictMismatch
      isBool = presultIsBoolWith strictMismatch
   in pcaseInt
        (tag - 29)
        [ exactly 1 arguments $ \case -- 29: fstPair
            [pair] ->
              ppairPayload # pair # plam (\ft _ fp _ ->
                isTyped # result # (pencodeConstantType # ft) # fp # pdelay (psemanticMemorySize # ft # fp))
            _ -> perror
        , exactly 1 arguments $ \case -- 30: sndPair
            [pair] ->
              ppairPayload # pair # plam (\_ st _ sp ->
                isTyped # result # (pencodeConstantType # st) # sp # pdelay (psemanticMemorySize # st # sp))
            _ -> perror
        , exactly 3 arguments $ \case -- 31: chooseList
            [src, whenEmpty, whenNonEmpty] ->
              plistWitness # src # plam (\_ _ items ->
                presultIsSelected # result # pif (pisEmpty items) whenEmpty whenNonEmpty)
            _ -> perror
        , exactly 2 arguments $ \case -- 32: mkCons
            [item, src] ->
              plistWitness # src # plam (\srcTypeCbor listType items ->
                plet (pconstantWitnessOf # item) $ \iw ->
                  pdecodeConstantWitness iw $ \_ itemPayload ->
                    pguard
                      ( pasByteStr # pat 0 (pconstrFields iw)
                          #== (pconsByte # 0x9f # (psliceBS # 2 # (plengthBS # srcTypeCbor - 2) # srcTypeCbor))
                      )
                      $ plet (plistData # (pconsBuiltin # itemPayload # items)) $ \out ->
                        isTyped # result # srcTypeCbor # out # pdelay (psemanticMemorySize # listType # out))
            _ -> perror
        , exactly 1 arguments $ \case -- 33: headList
            [src] ->
              plistWitness # src # plam (\srcTypeCbor listType items ->
                pnonEmpty items $ \hd _ ->
                  isTyped
                    # result
                    # (pconsByte # 0x9f # (psliceBS # 2 # (plengthBS # srcTypeCbor - 2) # srcTypeCbor))
                    # hd
                    # pdelay (psemanticMemorySize # pat 0 (pconstrFields listType) # hd))
            _ -> perror
        , exactly 1 arguments $ \case -- 34: tailList
            [src] ->
              plistWitness # src # plam (\srcTypeCbor listType items ->
                pnonEmpty items $ \_ tl ->
                  plet (plistData # tl) $ \out ->
                    isTyped # result # srcTypeCbor # out # pdelay (psemanticMemorySize # listType # out))
            _ -> perror
        , exactly 1 arguments $ \case -- 35: nullList
            [src] -> plistWitness # src # plam (\_ _ items -> isBool # result # pisEmpty items)
            _ -> perror
        ]

pverifyPairAndList :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyPairAndList = pverifyPairAndListWith True

-- | @verify_choose_data_v1(arguments, result)@ (tag 36).
pverifyChooseData :: Term s (PBuiltinList PData :--> PData :--> PBool)
pverifyChooseData = phoistAcyclic $ plam $ \arguments result ->
  exactly 6 arguments $ \case
    [src, wc, wm, wl, wi, wb] ->
      presultIsSelected # result # (pchooseDataB # (pdataPayload # src) # wc # wm # wl # wi # wb)
    _ -> perror

-- | @verify_data_v1(tag, arguments, result)@ for tags 37..51.
pverifyDataWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyDataWith strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  let isData = presultIsDataWith strictMismatch
      isTyped = presultIsTypedCborWith strictMismatch
      isInt = presultIsIntWith strictMismatch
      isBytes = presultIsBytesWith strictMismatch
      isBool = presultIsBoolWith strictMismatch
   in pif
        (37 #<= tag #&& tag #<= 51)
        ( pcaseInt
            (tag - 37)
            [ exactly 2 arguments $ \case -- 37: constrData
                [idxVal, fieldsVal] ->
                  plet (pstaticListPayload # pconstant listDataType # fieldsVal) $ \items ->
                    isData # result # pforgetData (pconstrBuiltin # (pinteger # idxVal) # items)
                _ -> perror
            , pconstant False -- 38: mapData (handled by StartBuiltinMapConversion)
            , exactly 1 arguments $ \case -- 39: listData
                [itemsVal] -> isData # result # (plistData # (pstaticListPayload # pconstant listDataType # itemsVal))
                _ -> perror
            , exactly 1 arguments $ \case -- 40: iData
                [intVal] -> isData # result # pI (pinteger # intVal)
                _ -> perror
            , exactly 1 arguments $ \case -- 41: bData
                [bsVal] -> isData # result # pB (pbytes # bsVal)
                _ -> perror
            , exactly 1 arguments $ \case -- 42: unConstrData
                [src] ->
                  pconstr (pdataPayload # src) $ \idx fs ->
                    isTyped
                      # result
                      # pconstant pairIntListDataType
                      # (ppairData # pI idx # (plistData # fs))
                      # pdelay (pintegerMemory # idx + pdataItemsMemory # fs)
                _ -> perror
            , pconstant False -- 43: unMapData (handled by StartBuiltinMapConversion)
            , exactly 1 arguments $ \case -- 44: unListData
                [src] ->
                  plet (pdataPayload # src) $ \d ->
                    plet (pasList # d) $ \items ->
                      isTyped # result # pconstant listDataType # d # pdelay (pdataItemsMemory # items)
                _ -> perror
            , exactly 1 arguments $ \case -- 45: unIData
                [src] -> isInt # result # (pasInt # (pdataPayload # src))
                _ -> perror
            , exactly 1 arguments $ \case -- 46: unBData
                [src] -> isBytes # result # (pasByteStr # (pdataPayload # src))
                _ -> perror
            , exactly 2 arguments $ \case -- 47: equalsData
                [l, r] -> isBool # result # (pdataPayload # l #== pdataPayload # r)
                _ -> perror
            , exactly 2 arguments $ \case -- 48: mkPairData
                [a, b] ->
                  plet (pdataPayload # a) $ \ap ->
                    plet (pdataPayload # b) $ \bp ->
                      isTyped
                        # result
                        # pconstant pairDataDataType
                        # (ppairData # ap # bp)
                        # pdelay (pdataMemorySize # ap + pdataMemorySize # bp)
                _ -> perror
            , exactly 1 arguments $ \case -- 49: mkNilData
                [u] -> pevaluated (punit # u) $ isTyped # result # pconstant listDataType # (plistData # pcon PNil) # pdelay 0
                _ -> perror
            , exactly 1 arguments $ \case -- 50: mkNilPairData
                [u] -> pevaluated (punit # u) $ isTyped # result # pconstant listPairDataType # (plistData # pcon PNil) # pdelay 0
                _ -> perror
            , exactly 1 arguments $ \case -- 51: serialiseData
                [src] -> isBytes # result # (pserialiseData # (pdataPayload # src))
                _ -> perror
            ]
        )
        (pconstant False)

pverifyData :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyData = pverifyDataWith True

{- | @verify_v3_bytes_v1(tag, arguments, result)@ for tags 71..86. Relies on
Plutus V3's @shiftByteString@ and @rotateByteString@ rejecting amounts outside
signed 64-bit @Int@ even on empty byte strings, @readBit@/@writeBits@ enforcing
bit index bounds, and @integerToByteString@/@replicateByte@ enforcing range
bounds.
-}
pverifyV3BytesWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyV3BytesWith strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  let isBytes = presultIsBytesWith strictMismatch
      isInt = presultIsIntWith strictMismatch
      isBool = presultIsBoolWith strictMismatch
      bitwise op = exactly 3 arguments $ \case
        [padVal, lVal, rVal] -> isBytes # result # (op # (pboolean # padVal) # (pbytes # lVal) # (pbytes # rVal))
        _ -> perror
      shiftOrRotate op = exactly 2 arguments $ \case
        [srcVal, offVal] -> isBytes # result # (op # (pbytes # srcVal) # (pinteger # offVal))
        _ -> perror
   in pcaseInt
        (tag - 71)
        [ exactly 1 arguments $ \case [s] -> isBytes # result # (pkeccak_256 # (pbytes # s)); _ -> perror -- 71: keccak_256
        , exactly 1 arguments $ \case [s] -> isBytes # result # (pblake2b_224 # (pbytes # s)); _ -> perror -- 72: blake2b_224
        , exactly 3 arguments $ \case -- 73: integerToByteString
            [endVal, sizeVal, intVal] ->
              plet (pinteger # sizeVal) $ \sz ->
                plet (pinteger # intVal) $ \n ->
                  pguard (0 #<= sz #&& 0 #<= n) $
                    isBytes # result # (pintegerToBytes # (pboolean # endVal) # sz # n)
            _ -> perror
        , exactly 2 arguments $ \case -- 74: byteStringToInteger
            [endVal, srcVal] -> isInt # result # (pbytesToInteger # (pboolean # endVal) # (pbytes # srcVal))
            _ -> perror
        , bitwise pandBytes -- 75: andByteString
        , bitwise porBytes -- 76: orByteString
        , bitwise pxorBytes -- 77: xorByteString
        , exactly 1 arguments $ \case [s] -> isBytes # result # (pcomplementBytes # (pbytes # s)); _ -> perror -- 78: complementByteString
        , exactly 2 arguments $ \case -- 79: readBit
            [srcVal, idxVal] -> isBool # result # (preadBit # (pbytes # srcVal) # (pinteger # idxVal))
            _ -> perror
        , exactly 3 arguments $ \case -- 80: writeBits
            [srcVal, idxsVal, bitVal] ->
              plet (pbytes # srcVal) $ \src ->
                pguard (plengthBS # src #<= 4096) $
                  plet (psemanticIntegers # (pstaticListPayload # pconstant listIntType # idxsVal)) $ \indices ->
                    isBytes # result # (pwriteBits # src # indices # (pboolean # bitVal))
            _ -> perror
        , exactly 2 arguments $ \case -- 81: replicateByte
            [lenVal, byteVal] -> isBytes # result # (preplicateByte # (pinteger # lenVal) # (pinteger # byteVal))
            _ -> perror
        , shiftOrRotate pshiftBytes -- 82: shiftByteString
        , shiftOrRotate protateBytes -- 83: rotateByteString
        , exactly 1 arguments $ \case [s] -> isInt # result # (pcountSetBits # (pbytes # s)); _ -> perror -- 84: countSetBits
        , exactly 1 arguments $ \case [s] -> isInt # result # (pfindFirstSetBit # (pbytes # s)); _ -> perror -- 85: findFirstSetBit
        , exactly 1 arguments $ \case [s] -> isBytes # result # (pripemd_160 # (pbytes # s)); _ -> perror -- 86: ripemd_160
        ]

pverifyV3Bytes :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyV3Bytes = pverifyV3BytesWith True

-- | Decode an @ArrayConstant@ witness, passing its canonical @type_cbor@, element @ConstantTypeV1@ and items.
parrayWitness :: Term s (PData :--> (PByteString :--> PData :--> PBuiltinList PData :--> r) :--> r)
parrayWitness = phoistAcyclic $ plam $ \value k ->
  plet (pconstantWitnessOf # value) $ \w ->
    pdecodeConstantWitness w $ \t payload ->
      pconstr t $ \i fs ->
        pguard (i #== 11) (k # (pasByteStr # pat 0 (pconstrFields w)) # pat 0 fs # (pasList # payload))

-- | Uncompress only up to @min(len(scalars), len(points))@ G1 points, avoiding
-- L1 CPU blowout when @multiScalarMul@ receives trailing unused points.
-- Takes 'pnilG1' as an argument to the 'pfix' loop so the constant occurs once
-- in the AST and is never hoisted to the top level of @cek_core_pv11_semantics@.
puncompressG1Zip :: Term s (PBuiltinList PG1Element :--> PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList PG1Element)
puncompressG1Zip = pfix $ \self -> plam $ \nil scs pts ->
  pcaseList scs nil $ \_ scRest ->
    pcaseList pts nil $ \p ptRest ->
      pconsG1 # (pg1Uncompress # (pasByteStr # p)) # (self # nil # scRest # ptRest)

-- | Uncompress only up to @min(len(scalars), len(points))@ G2 points.
-- Takes 'pnilG2' as an argument to the 'pfix' loop so the constant occurs once
-- in the AST and is never hoisted to the top level of @cek_core_pv11_semantics@.
puncompressG2Zip :: Term s (PBuiltinList PG2Element :--> PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList PG2Element)
puncompressG2Zip = pfix $ \self -> plam $ \nil scs pts ->
  pcaseList scs nil $ \_ scRest ->
    pcaseList pts nil $ \p ptRest ->
      pconsG2 # (pg2Uncompress # (pasByteStr # p)) # (self # nil # scRest # ptRest)

-- | Body of @verify_pv11_v1(tag, arguments, result)@ for tags 87..100. Fails outside @87..100@.
pverifyPv11Body :: Bool -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PBool
pverifyPv11Body strictMismatch tag arguments result =
  let isInt = presultIsIntWith strictMismatch
      isTyped = presultIsTypedCborWith strictMismatch
      isG1 = presultIsBlsG1With strictMismatch
      isG2 = presultIsBlsG2With strictMismatch
      isValue = presultIsValueWith strictMismatch
      isBool = presultIsBoolWith strictMismatch
      isData = presultIsDataWith strictMismatch
   in pcaseInt
        (tag - 87)
        [ exactly 3 arguments $ \case -- 87: expModInteger
            [b, e, m] -> isInt # result # (pexpModInteger # (pinteger # b) # (pinteger # e) # (pinteger # m))
            _ -> perror
        , exactly 2 arguments $ \case -- 88: dropList
            [cntVal, src] ->
              plistWitness # src # plam (\srcTypeCbor listType items ->
                plet (pinteger # cntVal) $ \cnt ->
                  plet
                    ( plistData
                        # pif
                          (cnt #<= 0)
                          items
                          (pif (plengthOf # items #<= cnt) (pcon PNil) (pdropList # cnt # items))
                    )
                    $ \dropped ->
                      isTyped # result # srcTypeCbor # dropped # pdelay (psemanticMemorySize # listType # dropped))
            _ -> perror
        , exactly 1 arguments $ \case -- 89: lengthOfArray
            [src] -> parrayWitness # src # plam (\_ _ items -> isInt # result # (plengthOf # items))
            _ -> perror
        , exactly 1 arguments $ \case -- 90: listToArray
            [src] ->
              plistWitness # src # plam (\srcTypeCbor _ items ->
                isTyped
                  # result
                  # (pconsByte # 0x9f # (pconsByte # 12 # (psliceBS # 2 # (plengthBS # srcTypeCbor - 2) # srcTypeCbor)))
                  # (plistData # items)
                  # pdelay (plengthOf # items))
            _ -> perror
        , exactly 2 arguments $ \case -- 91: indexArray
            [src, idxVal] ->
              parrayWitness # src # plam (\srcTypeCbor elemType items ->
                plet (pinteger # idxVal) $ \idx ->
                  pguard (0 #<= idx) $
                    pnonEmpty (pdropList # idx # items) $ \el _ ->
                      isTyped
                        # result
                        # (pconsByte # 0x9f # (psliceBS # 2 # (plengthBS # srcTypeCbor - 2) # srcTypeCbor))
                        # el
                        # pdelay (psemanticMemorySize # elemType # el))
            _ -> perror
        , exactly 2 arguments $ \case -- 92: G1_multiScalarMul
            [scalars, points] ->
              plet (pstaticListPayload # pconstant listIntType # scalars) $ \scData ->
                plet (psemanticIntegers # scData) $ \sc ->
                  plet (puncompressG1Zip # pnilG1 # scData # (pstaticListPayload # pconstant listG1Type # points)) $ \pts ->
                    isG1 # result # (pg1Compress # (pg1MultiScalarMul # sc # pts))
            _ -> perror
        , exactly 2 arguments $ \case -- 93: G2_multiScalarMul
            [scalars, points] ->
              plet (pstaticListPayload # pconstant listIntType # scalars) $ \scData ->
                plet (psemanticIntegers # scData) $ \sc ->
                  plet (puncompressG2Zip # pnilG2 # scData # (pstaticListPayload # pconstant listG2Type # points)) $ \pts ->
                    isG2 # result # (pg2Compress # (pg2MultiScalarMul # sc # pts))
            _ -> perror
        , exactly 4 arguments $ \case -- 94: insertCoin
            [curr, tok, qty, val] ->
              isValue # result # (pinsertCoin # (pbytes # curr) # (pbytes # tok) # (pinteger # qty) # (pledgerValue # val))
            _ -> perror
        , exactly 3 arguments $ \case -- 95: lookupCoin
            [curr, tok, val] ->
              isInt # result # (plookupCoin # (pbytes # curr) # (pbytes # tok) # (pledgerValue # val))
            _ -> perror
        , exactly 2 arguments $ \case -- 96: unionValue
            [l, r] -> isValue # result # (punionValue # (pledgerValue # l) # (pledgerValue # r))
            _ -> perror
        , exactly 2 arguments $ \case -- 97: valueContains
            [l, r] -> isBool # result # (pvalueContains # (pledgerValue # l) # (pledgerValue # r))
            _ -> perror
        , exactly 1 arguments $ \case -- 98: valueData
            [val] -> isData # result # (pvalueConstantPayload # val)
            _ -> perror
        , exactly 1 arguments $ \case -- 99: unValueData
            [src] -> isValue # result # (punValueData # (pdataPayload # src))
            _ -> perror
        , exactly 2 arguments $ \case -- 100: scaleValue
            [sc, val] -> isValue # result # (pscaleValue # (pinteger # sc) # (pledgerValue # val))
            _ -> perror
        ]

pverifyPv11 :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyPv11 = phoistAcyclic $ plam $ \tag arguments result ->
  pverifyPv11Body True tag arguments result

-- Top-level direct entry points -------------------------------------------------

guardRevealedBudget :: Term s (PBuiltinList PData) -> Term s PData -> Term s r -> Term s r
guardRevealedBudget arguments result =
  pguard (prevealedArgumentPayloadBytes # arguments + prevealedConstantPayloadBytes # result #<= pconstant maxDirectBuiltinRevealedPayloadBytes)

-- | @verify_direct_scalar_semantics(tag, arguments, result)@.
pverifyDirectScalarSemanticsWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyDirectScalarSemanticsWith strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  guardRevealedBudget arguments result $
    pif
      (0 #<= tag #&& tag #<= 9)
      (pverifyIntegerBinaryWith strictMismatch # tag # arguments # result)
      $ pif
        (10 #<= tag #&& tag #<= 20 #|| 22 #<= tag #&& tag #<= 25)
        (pverifyBytesWith strictMismatch # tag # arguments # result)
        $ pif
          (tag #== 21 #|| tag #== 52 #|| tag #== 53)
          (pverifySignatureWith strictMismatch # tag # arguments # result)
          $ pif
            (26 #<= tag #&& tag #<= 28)
            (pverifyControl # tag # arguments # result)
            $ pif
              (71 #<= tag #&& tag #<= 86)
              (pverifyV3BytesWith strictMismatch # tag # arguments # result)
              (pconstant False)

pverifyDirectScalarSemantics :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyDirectScalarSemantics = pverifyDirectScalarSemanticsWith True

-- | Validator-internal @verify_direct_scalar_semantics@ avoiding dead mismatch witness decode.
pverifyDirectScalarSemanticsFast :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyDirectScalarSemanticsFast = pverifyDirectScalarSemanticsWith False

-- | @verify_direct_structured_semantics(tag, arguments, result)@.
pverifyDirectStructuredSemanticsWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyDirectStructuredSemanticsWith strictMismatch = phoistAcyclic $ plam $ \tag arguments result ->
  guardRevealedBudget arguments result $
    pif
      (29 #<= tag #&& tag #<= 35)
      (pverifyPairAndListWith strictMismatch # tag # arguments # result)
      $ pif
        (tag #== 36)
        (pverifyChooseData # arguments # result)
        $ pif
          (37 #<= tag #&& tag #<= 51)
          (pverifyDataWith strictMismatch # tag # arguments # result)
          $ pif
            (54 #<= tag #&& tag #<= 60)
            (pverifyBlsG1With strictMismatch # tag # arguments # result)
            $ pif
              (61 #<= tag #&& tag #<= 67)
              (pverifyBlsG2With strictMismatch # tag # arguments # result)
              $ pif
                (tag #== 68 #|| tag #== 69)
                (pverifyBlsExpression # tag # arguments # result)
                (pconstant False)

pverifyDirectStructuredSemantics :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyDirectStructuredSemantics = pverifyDirectStructuredSemanticsWith True

-- | Validator-internal @verify_direct_structured_semantics@ avoiding dead mismatch witness decode.
pverifyDirectStructuredSemanticsFast :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyDirectStructuredSemanticsFast = pverifyDirectStructuredSemanticsWith False

-- | @verify_pv11_semantics_v1(tag, arguments, result)@.
pverifyPv11Semantics :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyPv11Semantics = phoistAcyclic $ plam $ \tag arguments result ->
  guardRevealedBudget arguments result (pverifyPv11 # tag # arguments # result)

-- | Validator-internal @verify_pv11_semantics_v1@ avoiding dead mismatch witness decode.
pverifyPv11SemanticsFast :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyPv11SemanticsFast = phoistAcyclic $ plam $ \tag arguments result ->
  guardRevealedBudget arguments result (pverifyPv11Body False tag arguments result)

-- | @verify_direct_builtin_v1(tag, arguments, result)@.
pverifyDirectBuiltin :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifyDirectBuiltin = phoistAcyclic $ plam $ \tag arguments result ->
  guardRevealedBudget arguments result $
    pif
      (tag #< 0 #|| 100 #< tag)
      (pconstant False)
      $ pif
        (tag #<= 28)
        ( pif
            (tag #<= 9)
            (pverifyIntegerBinary # tag # arguments # result)
            ( pif
                (tag #== 21)
                (pverifySignature # tag # arguments # result)
                (pif (tag #<= 25) (pverifyBytes # tag # arguments # result) (pverifyControl # tag # arguments # result))
            )
        )
        $ pif
          (tag #<= 53)
          ( pif
              (tag #<= 35)
              (pverifyPairAndList # tag # arguments # result)
              ( pif
                  (tag #== 36)
                  (pverifyChooseData # arguments # result)
                  (pif (tag #<= 51) (pverifyData # tag # arguments # result) (pverifySignature # tag # arguments # result))
              )
          )
          $ pif
            (tag #<= 69)
            ( pif
                (tag #<= 60)
                (pverifyBlsG1 # tag # arguments # result)
                (pif (tag #<= 67) (pverifyBlsG2 # tag # arguments # result) (pverifyBlsExpression # tag # arguments # result))
            )
            ( pif
                (tag #== 70)
                (pconstant False)
                (pif (tag #<= 86) (pverifyV3Bytes # tag # arguments # result) (pverifyPv11 # tag # arguments # result))
            )
