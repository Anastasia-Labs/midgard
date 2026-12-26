{- | Staged semantic arms (byte-string, string, signature, bitwise, conversion,
linear integer, and staged failure / failure budget) of
@onchain/aiken/lib/midgard/cek-staged-arm-v1.ak@ (K159 — part of the final 4
CEK staged modules completing 100% of all @cek-*@ kernels):

* constants: 'maxBoundedBytesCborLength', 'integerTypeCbor', 'bytesTypeCbor',
  'stringTypeCbor', 'trueResultData', 'falseResultData', 'zeroIntegerData';
* result builders: 'pbooleanResult', 'psmallIntegerResult';
* operand binding: 'pbindIntegerWith' (hoisted unboxed CPS form shared with
  "Midgard.Lib.Cek.Staged.Product") and 'pbindInteger' (Data adapter);
* staged semantic verifiers: 'pverifyStagedBytes', 'pverifyStagedConversion',
  'pverifyStagedInteger', 'pverifyStagedFailure', 'pstagedFailureBudget',
  'pstagedFailureBudgetData'.

Key optimisations over Aiken:

* Precomputed compile-time constants for @true_result@, @false_result@, and
  @zero_integer@ (zero runtime hashing or CBOR serialisation).
* Hoisted Plutarch-level CPS helpers ('pwithSemanticConstant',
  'pwithStagedMaterial', 'pbindBytesWith', 'pbindIntegerWith') so multi-call
  arms never duplicate continuations in UPLC.
* Unboxed piece lists (@PBuiltinList PByteString@) and unboxed integer/canonical
  tuples throughout, avoiding @ScalarResultV1@ and @B@-data boxing in
  'pverifyStagedBytes' and 'pverifyStagedConversion'.
* Field-by-field comparison of @SemanticConstantValue@ and @DataSummaryV1@
  without allocating expected wrapper constructors or calling @equalsData@.
* 'pbindOperandWith' supplies the bound byte length in the same pass that hashes
  staged chunks, avoiding a second pass to sum chunk lengths.
-}
module Midgard.Lib.Cek.Staged.Arm (
  -- * Constants
  maxBoundedBytesCborLength,
  integerTypeCbor,
  bytesTypeCbor,
  stringTypeCbor,
  trueResultData,
  falseResultData,
  zeroIntegerData,

  -- * Shared hoisted record helpers (reused by Product and Loops)
  psameSummary,
  pwithSemanticConstant,
  pisSemanticConstant,
  pwithStagedMaterial,
  pintegerInRange,
  pbindIntegerWith,

  -- * Public API (@cek_staged_arm_v1@)
  pbooleanResult,
  psmallIntegerResult,
  pbindInteger,
  pverifyStagedBytes,
  pverifyStagedConversion,
  pverifyStagedInteger,
  pverifyStagedFailure,
  pstagedFailureBudget,
  pstagedFailureBudgetData,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Midgard.Lib.Cek.Budget (pintegerToBytesBudget, psignatureBudget)
import Midgard.Lib.Cek.Builtin (exactly, pwidthCostSize)
import Midgard.Lib.Cek.Builtin.Bls (
  blsG1Type,
  blsG2Type,
  pg1Compress,
  pg1HashToGroup,
  pg2Compress,
  pg2HashToGroup,
 )
import Midgard.Lib.Cek.Builtin.Failure (pisValidUtf8, psecp256k1PublicKeyIsValid)
import Midgard.Lib.Cek.Builtin.Scalar (pintegerOrderRelation, pscalarOperands, pstringOperands)
import Midgard.Lib.Cek.Cost (pdivisionBudget)
import Midgard.Lib.Cek.SemanticChain (pdecodeBuiltinSuccess)
import Midgard.Lib.Cek.Staged.Blob (
  pbindOperandWith,
  pcollectRuns,
  pconcatBalancedBS,
  pflatRoot,
  pflatRootOfPieces,
 )
import Midgard.Lib.Cek.Staged.Integer (
  limbBytes,
  paddSigned,
  pcanonicalToData,
  pcompareCanonicalIntegers,
  pencodeIntegerCborBulk,
  pencodeIntegerCborPieces,
  pfromLimbs,
  pintegerLeafFromCbor,
  pmagnitudeWords,
  pparseIntegerCborBulk,
  psignedLimbs,
  psubLimbs,
  psubtractSigned,
  ptoLimbs,
 )
import Midgard.Lib.CekData (emptyDataListRoot, pbytesDataSummary, pbytesMemory, psameSummary)
import Midgard.Lib.Context (pindexFrom0)
import Midgard.Lib.Data (
  pcaseInt,
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (
  pblake2b_224,
  pblake2b_256,
  pkeccak_256,
  pripemd_160,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B, Constr, I))
import PlutusTx.Builtins qualified as Builtins

-- Raw PV10/PV11 builtins -------------------------------------------------------

pverifyEd25519, pverifySchnorr :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature
pverifySchnorr = punsafeBuiltin PLC.VerifySchnorrSecp256k1Signature

pandBytes, porBytes, pxorBytes :: Term s (PBool :--> PByteString :--> PByteString :--> PByteString)
pandBytes = punsafeBuiltin PLC.AndByteString
porBytes = punsafeBuiltin PLC.OrByteString
pxorBytes = punsafeBuiltin PLC.XorByteString

pcomplementBytes :: Term s (PByteString :--> PByteString)
pcomplementBytes = punsafeBuiltin PLC.ComplementByteString

preadBit :: Term s (PByteString :--> PInteger :--> PBool)
preadBit = punsafeBuiltin PLC.ReadBit

pshiftBytes :: Term s (PByteString :--> PInteger :--> PByteString)
pshiftBytes = punsafeBuiltin PLC.ShiftByteString

pcountSetBits, pfindFirstSetBit :: Term s (PByteString :--> PInteger)
pcountSetBits = punsafeBuiltin PLC.CountSetBits
pfindFirstSetBit = punsafeBuiltin PLC.FindFirstSetBit

pbytesToInteger :: Term s (PBool :--> PByteString :--> PInteger)
pbytesToInteger = punsafeBuiltin PLC.ByteStringToInteger

pintegerToBytes :: Term s (PBool :--> PInteger :--> PInteger :--> PByteString)
pintegerToBytes = punsafeBuiltin PLC.IntegerToByteString

preplicateByte :: Term s PInteger -> Term s PInteger -> Term s PByteString
preplicateByte count byte = punsafeBuiltin PLC.ReplicateByte # count # byte

pbyteAt :: Term s PByteString -> Term s PInteger -> Term s PInteger
pbyteAt bs idx = punsafeBuiltin PLC.IndexByteString # bs # idx

pmkPairData :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPairData = punsafeBuiltin PLC.MkPairData

-- Constants --------------------------------------------------------------------

maxBoundedBytesCborLength :: Integer
maxBoundedBytesCborLength = 67586

maxBoundedIntegerArgumentBytes :: Integer
maxBoundedIntegerArgumentBytes = 32768

maxBoundedBytesWords :: Integer
maxBoundedBytesWords = 8192

maxBoundedIntegerWords :: Integer
maxBoundedIntegerWords = 4096

maxWriteBitsInputWords :: Integer
maxWriteBitsInputWords = 512

maxIntegerToBytesWidth :: Integer
maxIntegerToBytesWidth = 8192

maxIntegerToBytesWords :: Integer
maxIntegerToBytesWords = 1024

int64Min, int64Max :: Integer
int64Min = -9223372036854775808
int64Max = 9223372036854775807

integerTypeCbor, bytesTypeCbor, stringTypeCbor, booleanTypeCbor :: ByteString
integerTypeCbor = "\x9f\x00\xff"
bytesTypeCbor = "\x9f\x01\xff"
stringTypeCbor = "\x9f\x02\xff"
booleanTypeCbor = "\x9f\x04\xff"

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

boolConstantData :: Word8 -> Data
boolConstantData tag =
  let root =
        blake $
          "MidgardCekDataNodeV1\x86\x00"
            <> BS.singleton tag
            <> "\x00\x58\x20"
            <> emptyDataListRoot
            <> "\x03\x04"
   in Constr 1 [B booleanTypeCbor, Constr 0 [B root, I 3, I 4], I 1]

trueResultData, falseResultData :: Data
trueResultData = boolConstantData 1
falseResultData = boolConstantData 0

zeroIntegerData :: Data
zeroIntegerData =
  let cborRoot = blake "MidgardCekBlobChunkV1\x41\x00"
      nodeRoot = blake ("MidgardCekDataNodeV1\x84\x04\x58\x20" <> cborRoot <> "\x01\x05")
   in Constr 1 [B integerTypeCbor, Constr 0 [B nodeRoot, I 1, I 5], I 1]

-- Shared hoisted record helpers ------------------------------------------------

-- | Hoisted unpacker for @SemanticConstantValue@ (tag 1, exact 3 fields).
pwithSemanticConstant ::
  Term s (PData :--> (PByteString :--> PData :--> PInteger :--> r) :--> r)
pwithSemanticConstant = phoistAcyclic $ plam $ \val k ->
  pconstr val $ \ctor fs ->
    pguard (ctor #== 1) $
      pfieldsN 3 fs $ \case
        [typeCborD, payload, memD] -> \more ->
          pnoMore more (k # (pasByteStr # typeCborD) # payload # (pasInt # memD))
        _ -> \_ -> perror

{- | Compare a @ValueWitnessV1@ against an expected @SemanticConstantValue@
without allocating wrapper constructors or calling @equalsData@.
-}
pisSemanticConstant :: Term s (PData :--> PByteString :--> PData :--> PInteger :--> PBool)
pisSemanticConstant = phoistAcyclic $ plam $ \val expectedType expectedPayload expectedMem ->
  pconstr val $ \ctor fs ->
    ctor #== 1
      #&& pats [0, 1, 2] fs
        ( \case
            [typeCborD, payload, memD] ->
              pasByteStr # typeCborD #== expectedType
                #&& pasInt # memD #== expectedMem
                #&& psameSummary # payload # expectedPayload
            _ -> perror
        )

-- | Hoisted unpacker for @StagedMaterialV1 { runs: StagedRunsV1 { refs, operands }, sources }@.
pwithStagedMaterial ::
  Term s (PData :--> (PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList PData :--> r) :--> r)
pwithStagedMaterial = phoistAcyclic $ plam $ \mat k ->
  pconstr mat $ \mCtor mFs ->
    pguard (mCtor #== 0) $
      pfieldsN 2 mFs $ \case
        [runsD, sourcesD] -> \mMore ->
          pnoMore mMore $
            pconstr runsD $ \rCtor rFs ->
              pguard (rCtor #== 0) $
                pfieldsN 2 rFs $ \case
                  [refsD, operandsD] -> \rMore ->
                    pnoMore rMore (k # (pasList # refsD) # (pasList # operandsD) # (pasList # sourcesD))
                  _ -> \_ -> perror
        _ -> \_ -> perror

-- | Unpack @SemanticRoots { roots, arguments, result }@.
withSemanticRoots ::
  Term s PData ->
  (Term s PData -> Term s (PBuiltinList PData) -> Term s PData -> Term s r) ->
  Term s r
withSemanticRoots facts k =
  pconstr facts $ \ctor fs ->
    pguard (ctor #== 0) $
      pfieldsN 3 fs $ \case
        [roots, argsD, res] -> \more ->
          pnoMore more (k roots (pasList # argsD) res)
        _ -> \_ -> perror

-- | Unpack @CoreBound@'s @(arm, facts)@ (field 4 is @arm@, field 7 is @facts@).
withBoundArmFacts ::
  Term s PData ->
  (Term s PInteger -> Term s PData -> Term s r) ->
  Term s r
withBoundArmFacts bound k =
  pats [4, 7] (pconstrFields bound) $ \case
    [armD, facts] -> k (pasInt # armD) facts
    _ -> perror

-- | Unpack @DecodeBuiltinSuccess@'s @(tag, material)@.
withDecodedSuccess ::
  Term s PInteger ->
  Term s PData ->
  (Term s PInteger -> Term s PData -> Term s r) ->
  Term s r
withDecodedSuccess arm witness k =
  pats [0, 3] (pconstrFields (pdecodeBuiltinSuccess # arm # witness)) $ \case
    [tagD, mat] -> k (pasInt # tagD) mat
    _ -> perror

-- | Append two unboxed byte-string lists.
pappendBS :: Term s (PBuiltinList PByteString :--> PBuiltinList PByteString :--> PBuiltinList PByteString)
pappendBS = phoistAcyclic $ pfix $ \self -> plam $ \xs ys ->
  pcaseList xs ys (\h t -> pconsBuiltin # h # (self # t # ys))

-- | Total byte length of a list of byte-string pieces.
ppiecesLength :: Term s (PBuiltinList PByteString :--> PInteger)
ppiecesLength = phoistAcyclic $ plam $ \xs ->
  ( pfix $ \self -> plam $ \ys acc ->
      pcaseList ys acc (\p rest -> self # rest # (acc + plengthBS # p))
  )
    # xs
    # 0

-- | Zip arguments and sources of equal length into builtin pairs.
pzipArgs :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList (PBuiltinPair PData PData))
pzipArgs = phoistAcyclic $ pfix $ \self -> plam $ \args srcs ->
  pcaseList
    args
    (pnoMore srcs (pcon PNil))
    ( \a arest ->
        pnonEmpty srcs $ \s srest ->
          pconsBuiltin # (pmkPairData # a # s) # (self # arest # srest)
    )

-- Result builders --------------------------------------------------------------

-- | @cek_staged_arm_v1.boolean_result_v1(value)@.
pbooleanResult :: Term s (PBool :--> PData)
pbooleanResult = plam $ \v -> pif v (pconstant trueResultData) (pconstant falseResultData)

-- | @cek_staged_arm_v1.small_integer_result_v1(value)@.
psmallIntegerResult :: Term s (PInteger :--> PData)
psmallIntegerResult = phoistAcyclic $ plam $ \v ->
  pguard (pconstant int64Min #<= v #&& v #<= pconstant int64Max) $
    plet (pserialiseData # pI v) $ \intCbor ->
      pconstrOf
        1
        [ pB (pconstant integerTypeCbor)
        , pintegerLeafFromCbor # (pflatRoot # intCbor) # (plengthBS # intCbor) # 1
        , pI 1
        ]

-- | Check @value == small_integer_result_v1(v)@ without allocating outer @Constr 1@.
pisSmallIntResult :: Term s (PData :--> PInteger :--> PBool)
pisSmallIntResult = phoistAcyclic $ plam $ \val v ->
  pguard (pconstant int64Min #<= v #&& v #<= pconstant int64Max) $
    plet (pserialiseData # pI v) $ \intCbor ->
      pisSemanticConstant
        # val
        # pconstant integerTypeCbor
        # (pintegerLeafFromCbor # (pflatRoot # intCbor) # (plengthBS # intCbor) # 1)
        # 1

-- | Check @value == boolean_result_v1(b)@.
pisBoolResult :: Term s PData -> Term s PBool -> Term s PBool
pisBoolResult val b = val #== pbooleanResult # b

-- | Decode a committed Boolean constant (must be @true_result@ or @false_result@).
pexpectBoolConstant :: Term s (PData :--> PBool)
pexpectBoolConstant = phoistAcyclic $ plam $ \v ->
  pif (v #== pconstant trueResultData) (pconstant True) (pguard (v #== pconstant falseResultData) (pconstant False))

-- | @bytes_memory_v1(string, length)@.
pbytesMemFor :: Term s PBool -> Term s PInteger -> Term s PInteger
pbytesMemFor isStr len = pif isStr (pquot # len # 4) (pbytesMemory # len)

-- | Check @result == SemanticConstantValue@ for a single revealed byte string or string.
presultIsSingleBytes :: Term s (PData :--> PBool :--> PByteString :--> PBool)
presultIsSingleBytes = phoistAcyclic $ plam $ \res isStr bs ->
  plet (plengthBS # bs) $ \len ->
    pisSemanticConstant
      # res
      # pif isStr (pconstant stringTypeCbor) (pconstant bytesTypeCbor)
      # (pbytesDataSummary # len # (pflatRoot # bs))
      # pbytesMemFor isStr len

-- | @result_is_pieces_v1(result, string, pieces)@.
presultIsPieces :: Term s (PData :--> PBool :--> PBuiltinList PByteString :--> PBool)
presultIsPieces = phoistAcyclic $ plam $ \res isStr pieces ->
  pcaseList
    pieces
    ( pisSemanticConstant
        # res
        # pif isStr (pconstant stringTypeCbor) (pconstant bytesTypeCbor)
        # (pbytesDataSummary # 0 # (pflatRootOfPieces # pcon PNil))
        # pbytesMemFor isStr 0
    )
    ( \first rest ->
        pcaseList
          rest
          (presultIsSingleBytes # res # isStr # first)
          ( \_ _ ->
              plet (ppiecesLength # pieces) $ \len ->
                pisSemanticConstant
                  # res
                  # pif isStr (pconstant stringTypeCbor) (pconstant bytesTypeCbor)
                  # (pbytesDataSummary # len # (pflatRootOfPieces # pieces))
                  # pbytesMemFor isStr len
          )
    )

-- Operand binding --------------------------------------------------------------

-- | @small_integer_v1(value, source)@.
psmallInteger :: Term s (PData :--> PData :--> PInteger)
psmallInteger = phoistAcyclic $ plam $ \val src ->
  pconstr src $ \ctor fs ->
    pguard (ctor #== 4) $
      pfieldsN 1 fs $ \case
        [vD] -> \more ->
          pnoMore more $
            plet (pasInt # vD) $ \v ->
              pguard (pisSmallIntResult # val # v) v
        _ -> \_ -> perror

-- | @one_word_integer_v1(value, source)@ (no 64-bit signed bound).
poneWordInteger :: Term s (PData :--> PData :--> PInteger)
poneWordInteger = phoistAcyclic $ plam $ \val src ->
  pconstr src $ \ctor fs ->
    pguard (ctor #== 4) $
      pfieldsN 1 fs $ \case
        [vD] -> \more ->
          pnoMore more $
            plet (pserialiseData # vD) $ \intCbor ->
              pguard
                ( pisSemanticConstant
                    # val
                    # pconstant integerTypeCbor
                    # (pintegerLeafFromCbor # (pflatRoot # intCbor) # (plengthBS # intCbor) # 1)
                    # 1
                )
                (pasInt # vD)
        _ -> \_ -> perror

-- | Hoisted @bind_bytes_v1@ in unboxed CPS form: passes @(root, length, Maybe pieces)@.
pbindBytesWith ::
  Term
    s
    ( PBuiltinList (PBuiltinList PByteString)
        :--> PBuiltinList PData
        :--> PData
        :--> PData
        :--> PBool
        :--> PBool
        :--> (PByteString :--> PInteger :--> PMaybe (PBuiltinList PByteString) :--> r)
        :--> r
    )
pbindBytesWith = phoistAcyclic $ plam $ \runs operands val src isStr bounded k ->
  pwithSemanticConstant # val # plam
    ( \typeCbor payload mem ->
        pguard (typeCbor #== pif isStr (pconstant stringTypeCbor) (pconstant bytesTypeCbor)) $
          pguard (pinvert bounded #|| pasInt # pat 1 (pconstrFields payload) #<= pconstant maxBoundedBytesCborLength) $
            plet
              ( plam $ \root len mPieces ->
                  pguard (psameSummary # (pbytesDataSummary # len # root) # payload #&& mem #== pbytesMemFor isStr len) $
                    k # root # len # mPieces
              )
              $ \finish ->
                pconstr src $ \ctor fs ->
                  pcaseInt
                    ctor
                    [ -- 0: InlineOperand { bytes }
                      pfieldsN 1 fs $ \case
                        [bsD] -> \more ->
                          pnoMore more $
                            plet (pasByteStr # bsD) $ \bs ->
                              finish # (pflatRoot # bs) # (plengthBS # bs) # pcon (PJust (pconsBuiltin # bs # pcon PNil))
                        _ -> \_ -> perror
                    , -- 1: StagedOperand { operand }
                      pfieldsN 1 fs $ \case
                        [opD] -> \more ->
                          pnoMore more $
                            pbindOperandWith runs (pasList # pindexFrom0 (pasInt # opD) operands) $ \root len chunks ->
                              finish # root # len # pcon (PJust chunks)
                        _ -> \_ -> perror
                    , -- 2: BytesLeafOperand { root, length }
                      pfieldsN 2 fs $ \case
                        [rootD, lenD] -> \more ->
                          pnoMore more $
                            finish # (pasByteStr # rootD) # (pasInt # lenD) # pcon PNothing
                        _ -> \_ -> perror
                    ]
    )

-- | @integer_in_range_v1(integer)@: whether @integer@ is in @[-2^262143, 2^262143 - 1]@.
pintegerInRange :: Term s (PPair PBool PByteString :--> PBool)
pintegerInRange = phoistAcyclic $ plam $ \canon ->
  pmatch canon $ \case
    PPair _ arg ->
      plet (plengthBS # arg) $ \sz ->
        sz #< pconstant maxBoundedIntegerArgumentBytes
          #|| (sz #== pconstant maxBoundedIntegerArgumentBytes #&& pbyteAt arg 0 #<= 0x7f)

{- | Hoisted @cek_staged_arm_v1.bind_integer_v1@ in unboxed CPS form, taking
@(runs, operands)@ directly so both "Midgard.Lib.Cek.Staged.Arm" and
"Midgard.Lib.Cek.Staged.Product" avoid allocating @ArmInputsV1@ and never
duplicate continuations.
-}
pbindIntegerWith ::
  Term
    s
    ( PBuiltinList (PBuiltinList PByteString)
        :--> PBuiltinList PData
        :--> PData
        :--> PData
        :--> PBool
        :--> (PByteString :--> PMaybe (PPair PBool PByteString) :--> r)
        :--> r
    )
pbindIntegerWith = phoistAcyclic $ plam $ \runs operands val src bounded k ->
  pwithSemanticConstant # val # plam
    ( \typeCbor payload mem ->
        pguard (typeCbor #== pconstant integerTypeCbor) $
          pconstr src $ \ctor fs ->
            pif
              (ctor #== 3)
              -- IntegerLeafOperand { cbor_root, cbor_length, words }
              ( pfieldsN 3 fs $ \case
                  [cborRootD, cborLenD, wordsD] -> \more ->
                    pnoMore more $
                      plet (pasInt # wordsD) $ \words ->
                        pguard
                          ( psameSummary # (pintegerLeafFromCbor # (pasByteStr # cborRootD) # (pasInt # cborLenD) # words) # payload
                              #&& mem #== words
                          )
                          (k # (pasByteStr # pat 0 (pconstrFields payload)) # pcon PNothing)
                  _ -> \_ -> perror
              )
              ( plet
                  ( plam $ \cborRoot intCbor ->
                      plet (pparseIntegerCborBulk # intCbor) $ \canon ->
                        plet (pmagnitudeWords # canon) $ \words ->
                          pguard
                            ( psameSummary # (pintegerLeafFromCbor # cborRoot # (plengthBS # intCbor) # words) # payload
                                #&& mem #== words
                                #&& (pinvert bounded #|| pintegerInRange # canon)
                            )
                            (k # (pasByteStr # pat 0 (pconstrFields payload)) # pcon (PJust canon))
                  )
                  $ \checkCbor ->
                    pcaseInt
                      ctor
                      [ -- 0: InlineOperand { bytes }
                        pfieldsN 1 fs $ \case
                          [bsD] -> \more ->
                            pnoMore more $
                              plet (pasByteStr # bsD) $ \bs ->
                                checkCbor # (pflatRoot # bs) # bs
                          _ -> \_ -> perror
                      , -- 1: StagedOperand { operand }
                        pfieldsN 1 fs $ \case
                          [opD] -> \more ->
                            pnoMore more $
                              pbindOperandWith runs (pasList # pindexFrom0 (pasInt # opD) operands) $ \root _ chunks ->
                                checkCbor # root # (pconcatBalancedBS # chunks)
                          _ -> \_ -> perror
                      ]
              )
    )

{- | Data-level @cek_staged_arm_v1.bind_integer_v1(inputs, value, source, bounded)@.
Takes @ArmInputsV1@ Data, @ValueWitnessV1@, @OperandSourceV1@, and @bounded@,
returning @Constr 0 [B root, Option<CanonicalIntegerV1>]@.
-}
pbindInteger :: Term s (PData :--> PData :--> PData :--> PBool :--> PData)
pbindInteger = phoistAcyclic $ plam $ \inputs val src bounded ->
  pats [4, 5] (pconstrFields inputs) $ \case
    [runsD, operandsD] ->
      let unboxRuns :: Term s (PBuiltinList PData :--> PBuiltinList (PBuiltinList PByteString))
          unboxRuns = pfix $ \self -> plam $ \rs ->
            pcaseList rs (pcon PNil) $ \r rest ->
              pconsBuiltin # (unboxBS # (pasList # r)) # (self # rest)
          unboxBS :: Term s (PBuiltinList PData :--> PBuiltinList PByteString)
          unboxBS = pfix $ \self -> plam $ \xs ->
            pcaseList xs (pcon PNil) (\x rest -> pconsBuiltin # (pasByteStr # x) # (self # rest))
       in pbindIntegerWith # (unboxRuns # (pasList # runsD)) # (pasList # operandsD) # val # src # bounded # plam
            ( \root mCanon ->
                pconstrOf
                  0
                  [ pB root
                  , pmatch mCanon $ \case
                      PNothing -> pconstant (Constr 1 [])
                      PJust canon -> pconstrOf 0 [pcanonicalToData canon]
                  ]
            )
    _ -> perror

-- Staged bytes arm (@verify_staged_bytes_v1@) ----------------------------------

-- | Bind a byte-string or string operand and require its pieces to be revealed.
pbindRevealedPieces ::
  Term s (PBuiltinList (PBuiltinList PByteString) :--> PBuiltinList PData :--> PBool :--> PBool :--> PBuiltinPair PData PData :--> PBuiltinList PByteString)
pbindRevealedPieces = phoistAcyclic $ plam $ \runs operands isStr bounded arg ->
  punpair arg $ \val src ->
    pbindBytesWith # runs # operands # val # src # isStr # bounded # plam
      ( \_ _ mPieces ->
          pmatch mPieces $ \case
            PNothing -> perror
            PJust ps -> ps
      )

pbindAllPieces ::
  Term s (PBuiltinList (PBuiltinList PByteString) :--> PBuiltinList PData :--> PBool :--> PBool :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList (PBuiltinList PByteString))
pbindAllPieces = phoistAcyclic $ plam $ \runs operands isStr bounded ->
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pcon PNil) $ \a rest ->
      pconsBuiltin # (pbindRevealedPieces # runs # operands # isStr # bounded # a) # (self # rest)

pmapSmallInts :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList PInteger)
pmapSmallInts = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) $ \a rest ->
    punpair a $ \val src ->
      pconsBuiltin # (psmallInteger # val # src) # (self # rest)

{- | @cek_staged_arm_v1.verify_staged_bytes_v1(bound, witness, reference_inputs)@.
Verifies byte-string, string, bitwise (75..79, 84, 85), Ed25519 (21), and
Schnorr secp256k1 (53) staged builtins directly over unboxed piece lists.
-}
pverifyStagedBytes :: Term s (PData :--> PData :--> PBuiltinList PData :--> PBool)
pverifyStagedBytes = phoistAcyclic $ plam $ \bound witness refInputs ->
  withBoundArmFacts bound $ \arm facts ->
    withDecodedSuccess arm witness $ \tag mat ->
      withSemanticRoots facts $ \_ args res ->
        pwithStagedMaterial # mat # plam
          ( \refs operands sources ->
              plet (pcollectRuns # refInputs # refs) $ \runs ->
                plet
                  ( plam $ \leading operandArgs ->
                      plet (pzipArgs # operandArgs # sources) $ \zipped ->
                        plet (pstringOperands # tag) $ \isStr ->
                          plet (tag #/= 13 #&& pinvert isStr) $ \bounded ->
                            -- Fast paths that allow BytesLeafOperand (tags 13, 15, 23, 24)
                            pif
                              (tag #== 13)
                              ( exactly 1 zipped $ \case
                                  [a0] ->
                                    punpair a0 $ \v0 s0 ->
                                      pbindBytesWith # runs # operands # v0 # s0 # isStr # bounded # plam
                                        (\_ len _ -> pisSmallIntResult # res # len)
                                  _ -> perror
                              )
                              $ pif
                                (tag #== 15 #|| tag #== 23)
                                ( exactly 2 zipped $ \case
                                    [a0, a1] ->
                                      punpair a0 $ \v0 s0 ->
                                        punpair a1 $ \v1 s1 ->
                                          pbindBytesWith # runs # operands # v0 # s0 # isStr # bounded # plam
                                            ( \lRoot _ _ ->
                                                pbindBytesWith # runs # operands # v1 # s1 # isStr # bounded # plam
                                                  (\rRoot _ _ -> pisBoolResult res (lRoot #== rRoot))
                                            )
                                    _ -> perror
                                )
                                $ pif
                                  (tag #== 24)
                                  ( exactly 1 zipped $ \case
                                      [a0] ->
                                        punpair a0 $ \v0 s0 ->
                                          pbindBytesWith # runs # operands # v0 # s0 # isStr # bounded # plam
                                            ( \root len _ ->
                                                pisSemanticConstant
                                                  # res
                                                  # pconstant bytesTypeCbor
                                                  # (pbytesDataSummary # len # root)
                                                  # (pbytesMemory # len)
                                            )
                                      _ -> perror
                                  )
                                  $ pif
                                    (tag #== 21 #|| tag #== 53)
                                    ( exactly 3 zipped $ \case
                                        [kArg, mArg, sArg] ->
                                          plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # kArg)) $ \key ->
                                            plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # mArg)) $ \msg ->
                                              plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # sArg)) $ \sig ->
                                                pisBoolResult
                                                  res
                                                  (pif (tag #== 21) (pverifyEd25519 # key # msg # sig) (pverifySchnorr # key # msg # sig))
                                        _ -> perror
                                    )
                                    $ pif
                                      (tag #== 60 #|| tag #== 67)
                                      ( exactly 2 zipped $ \case
                                          [mArg, dArg] ->
                                            plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # mArg)) $ \msg ->
                                              plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # dArg)) $ \dst ->
                                                pguard (plengthBS # dst #<= 255) $
                                                  pif
                                                    (tag #== 60)
                                                    ( plet (pg1Compress # (pg1HashToGroup # msg # dst)) $ \outBs ->
                                                        pisSemanticConstant # res # pconstant blsG1Type # (pbytesDataSummary # 48 # (pflatRoot # outBs)) # 18
                                                    )
                                                    ( plet (pg2Compress # (pg2HashToGroup # msg # dst)) $ \outBs ->
                                                        pisSemanticConstant # res # pconstant blsG2Type # (pbytesDataSummary # 96 # (pflatRoot # outBs)) # 36
                                                    )
                                          _ -> perror
                                      )
                                      $ pif
                                        (75 #<= tag #&& tag #<= 85)
                                      -- Bitwise builtins (75..79, 84, 85); 80..83 fail here as in Aiken.
                                      ( pif
                                          (tag #<= 77)
                                          ( exactly 1 leading $ \case
                                              [padVal] ->
                                                plet (pexpectBoolConstant # padVal) $ \pad ->
                                                  exactly 2 zipped $ \case
                                                    [lArg, rArg] ->
                                                      plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # lArg)) $ \l ->
                                                        plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # rArg)) $ \r ->
                                                          presultIsSingleBytes
                                                            # res
                                                            # pconstant False
                                                            # pif
                                                              (tag #== 75)
                                                              (pandBytes # pad # l # r)
                                                              (pif (tag #== 76) (porBytes # pad # l # r) (pxorBytes # pad # l # r))
                                                    _ -> perror
                                              _ -> perror
                                          )
                                          $ pif
                                            (tag #== 79)
                                            ( exactly 2 zipped $ \case
                                                [sArg, iArg] ->
                                                  plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # sArg)) $ \bs ->
                                                    punpair iArg $ \iv isrc ->
                                                      plet (psmallInteger # iv # isrc) $ \idx ->
                                                        pisBoolResult res (preadBit # bs # idx)
                                                _ -> perror
                                            )
                                            ( exactly 1 zipped $ \case
                                                [sArg] ->
                                                  plet (pconcatBalancedBS # (pbindRevealedPieces # runs # operands # isStr # bounded # sArg)) $ \bs ->
                                                    pif
                                                      (tag #== 78)
                                                      (presultIsSingleBytes # res # pconstant False # (pcomplementBytes # bs))
                                                      ( pif
                                                          (tag #== 84)
                                                          (pisSmallIntResult # res # (pcountSetBits # bs))
                                                          (pguard (tag #== 85) (pisSmallIntResult # res # (pfindFirstSetBit # bs)))
                                                      )
                                                _ -> perror
                                            )
                                      )
                                      -- Remaining scalar bytes/string/hash builtins (10, 11, 12, 14, 16..20, 22, 25, 71, 72, 86)
                                      ( plet
                                          ( plam $ \byteArgs intArgs ->
                                              plet (pbindAllPieces # runs # operands # isStr # bounded # byteArgs) $ \piecesList ->
                                                plet (pmapSmallInts # intArgs) $ \ints ->
                                                  let oneOp = plam $ \k -> exactly 1 piecesList $ \case
                                                        [ps] -> k # (pconcatBalancedBS # ps)
                                                        _ -> perror
                                                      twoOps = plam $ \k -> exactly 2 piecesList $ \case
                                                        [l, r] -> k # (pconcatBalancedBS # l) # (pconcatBalancedBS # r)
                                                        _ -> perror
                                                   in plet oneOp $ \withOne ->
                                                        plet (plam $ \h -> withOne # plam (\bs -> presultIsSingleBytes # res # pconstant False # (h # bs))) $ \hashOp ->
                                                          pif
                                                            (tag #<= 25)
                                                            ( pcaseInt
                                                                (tag - 10)
                                                                [ -- 10: appendByteString
                                                                  exactly 2 piecesList $ \case
                                                                    [l, r] -> presultIsPieces # res # pconstant False # (pappendBS # l # r)
                                                                    _ -> perror
                                                                , -- 11: consByteString
                                                                  exactly 1 piecesList $ \case
                                                                    [ps] ->
                                                                      pnonEmpty ps $ \p0 prest ->
                                                                        exactly 1 ints $ \case
                                                                          [b] -> presultIsPieces # res # pconstant False # (pconsBuiltin # (pconsByte # b # p0) # prest)
                                                                          _ -> perror
                                                                    _ -> perror
                                                                , -- 12: sliceByteString
                                                                  withOne # plam
                                                                    ( \bs ->
                                                                        exactly 2 ints $ \case
                                                                          [st, ln] -> presultIsSingleBytes # res # pconstant False # (psliceBS # st # ln # bs)
                                                                          _ -> perror
                                                                    )
                                                                , perror -- 13 handled above
                                                                , -- 14: indexByteString
                                                                  withOne # plam
                                                                    ( \bs ->
                                                                        exactly 1 ints $ \case
                                                                          [pos] -> pisSmallIntResult # res # pbyteAt bs pos
                                                                          _ -> perror
                                                                    )
                                                                , perror -- 15 handled above
                                                                , twoOps # plam (\a b -> pisBoolResult res (a #< b)) -- 16: lessThanByteString
                                                                , twoOps # plam (\a b -> pisBoolResult res (a #<= b)) -- 17: lessThanEqualsByteString
                                                                , hashOp # psha2_256 -- 18: sha2_256
                                                                , hashOp # psha3_256 -- 19: sha3_256
                                                                , hashOp # pblake2b_256 -- 20: blake2b_256
                                                                , perror -- 21 handled above
                                                                , -- 22: appendString
                                                                  exactly 2 piecesList $ \case
                                                                    [l, r] -> presultIsPieces # res # pconstant True # (pappendBS # l # r)
                                                                    _ -> perror
                                                                , perror -- 23 handled above
                                                                , perror -- 24 handled above
                                                                , -- 25: decodeUtf8
                                                                  withOne # plam (\bs -> pevaluated (pdecodeUtf8 # bs) (presultIsSingleBytes # res # pconstant True # bs))
                                                                ]
                                                            )
                                                            ( pif
                                                                (tag #== 71)
                                                                (hashOp # pkeccak_256)
                                                                (pif (tag #== 72) (hashOp # pblake2b_224) (pguard (tag #== 86) (hashOp # pripemd_160)))
                                                            )
                                          )
                                          $ \runScalar ->
                                            pif
                                              (tag #== 11)
                                              (exactly 2 zipped (\case [byte, bs] -> runScalar # (pconsBuiltin # bs # pcon PNil) # (pconsBuiltin # byte # pcon PNil); _ -> perror))
                                              $ pif
                                                (tag #== 12)
                                                (exactly 3 zipped (\case [st, ln, bs] -> runScalar # (pconsBuiltin # bs # pcon PNil) # (pconsBuiltin # st # (pconsBuiltin # ln # pcon PNil)); _ -> perror))
                                                $ pif
                                                  (tag #== 14)
                                                  (exactly 2 zipped (\case [bs, idx] -> runScalar # (pconsBuiltin # bs # pcon PNil) # (pconsBuiltin # idx # pcon PNil); _ -> perror))
                                                  (runScalar # zipped # pcon PNil)
                                      )
                  )
                  $ \runWith ->
                    pif
                      (75 #<= tag #&& tag #<= 77)
                      (pnonEmpty args $ \padding rest -> runWith # (pconsBuiltin # padding # pcon PNil) # rest)
                      (runWith # pcon PNil # args)
          )

-- Staged conversion & shift/rotate arm (@verify_staged_conversion_v1@) ---------

plittleEndianLimbs :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PInteger)
plittleEndianLimbs = phoistAcyclic $ pfix $ \self -> plam $ \bs start len ->
  pif
    (start #< len)
    ( pconsBuiltin
        # (pbytesToInteger # pconstant False # (psliceBS # start # pconstant limbBytes # bs))
        # (self # bs # (start + pconstant limbBytes) # len)
    )
    (pcon PNil)

patMost :: Term s PInteger -> Term s PInteger -> Term s PInteger
patMost v b = pif (v #< b) v b

pdropBytes :: Term s (PBuiltinList PByteString :--> PInteger :--> PBuiltinList PByteString)
pdropBytes = phoistAcyclic $ pfix $ \self -> plam $ \ps count ->
  pcaseList ps (pcon PNil) $ \p rest ->
    plet (plengthBS # p) $ \sz ->
      pif
        (sz #<= count)
        (self # rest # (count - sz))
        (pif (count #== 0) ps (pconsBuiltin # (psliceBS # count # (sz - count) # p) # rest))

ptakeBytes :: Term s (PBuiltinList PByteString :--> PInteger :--> PBuiltinList PByteString)
ptakeBytes = phoistAcyclic $ pfix $ \self -> plam $ \ps count ->
  pcaseList ps (pcon PNil) $ \p rest ->
    plet (plengthBS # p) $ \sz ->
      pif
        (sz #<= count)
        (pconsBuiltin # p # (self # rest # (count - sz)))
        (pif (count #== 0) (pcon PNil) (pconsBuiltin # (psliceBS # 0 # count # p) # pcon PNil))

pzeroPieces :: Term s (PInteger :--> PBuiltinList PByteString)
pzeroPieces = phoistAcyclic $ pfix $ \self -> plam $ \count ->
  pif
    (count #<= 0)
    (pcon PNil)
    ( pif
        (count #<= 8192)
        (pconsBuiltin # preplicateByte count 0 # pcon PNil)
        (pconsBuiltin # preplicateByte 8192 0 # (self # (count - 8192)))
    )

pshiftLeftPieces :: Term s (PBuiltinList PByteString :--> PInteger :--> PInteger :--> PBuiltinList PByteString)
pshiftLeftPieces = phoistAcyclic $ pfix $ \self -> plam $ \ps bits lastByte ->
  pcaseList ps (pcon PNil) $ \p rest ->
    plet (pcaseList rest lastByte (\f _ -> pbyteAt f 0)) $ \nextByte ->
      pconsBuiltin
        # (psliceBS # 0 # (plengthBS # p) # (pshiftBytes # (p <> (pconsByte # nextByte # pconstant "")) # bits))
        # (self # rest # bits # lastByte)

pshiftRightPieces :: Term s (PBuiltinList PByteString :--> PInteger :--> PInteger :--> PBuiltinList PByteString)
pshiftRightPieces = phoistAcyclic $ pfix $ \self -> plam $ \ps bits prevByte ->
  pcaseList ps (pcon PNil) $ \p rest ->
    plet (plengthBS # p) $ \sz ->
      pconsBuiltin
        # (psliceBS # 1 # sz # (pshiftBytes # (pconsByte # prevByte # p) # (0 - bits)))
        # (self # rest # bits # pbyteAt p (sz - 1))

{- | @cek_staged_arm_v1.verify_staged_conversion_v1(bound, witness, reference_inputs)@.
Verifies @byteStringToInteger@ (74), @integerToByteString@ (73),
@shiftByteString@ (82), and @rotateByteString@ (83).
-}
pverifyStagedConversion :: Term s (PData :--> PData :--> PBuiltinList PData :--> PBool)
pverifyStagedConversion = phoistAcyclic $ plam $ \bound witness refInputs ->
  withBoundArmFacts bound $ \arm facts ->
    withDecodedSuccess arm witness $ \tag mat ->
      withSemanticRoots facts $ \_ args res ->
        pwithStagedMaterial # mat # plam
          ( \refs operands sources ->
              plet (pcollectRuns # refInputs # refs) $ \runs ->
                pif
                  (tag #== 74)
                  -- byteStringToInteger
                  ( exactly 2 args $ \case
                      [endVal, inpVal] ->
                        exactly 1 sources $ \case
                          [src] ->
                            pbindBytesWith # runs # operands # inpVal # src # pconstant False # pconstant False # plam
                              ( \_ len mPieces ->
                                  pmatch mPieces $ \case
                                    PNothing -> perror
                                    PJust pieces ->
                                      plet (pconcatBalancedBS # pieces) $ \bs ->
                                        plet (pexpectBoolConstant # endVal) $ \bigEnd ->
                                          plet
                                            ( pcon
                                                ( PPair
                                                    (pconstant False)
                                                    (pfromLimbs # pif bigEnd (ptoLimbs # bs) (plittleEndianLimbs # bs # 0 # len))
                                                )
                                            )
                                            $ \canon ->
                                              plet (pencodeIntegerCborPieces # canon) $ \cborPieces ->
                                                plet (pmagnitudeWords # canon) $ \words ->
                                                  pisSemanticConstant
                                                    # res
                                                    # pconstant integerTypeCbor
                                                    # (pintegerLeafFromCbor # (pflatRootOfPieces # cborPieces) # (ppiecesLength # cborPieces) # words)
                                                    # words
                              )
                          _ -> perror
                      _ -> perror
                  )
                  $ pif
                    (tag #== 73)
                    -- integerToByteString
                    ( exactly 3 args $ \case
                        [endVal, widthVal, inpVal] ->
                          exactly 2 sources $ \case
                            [widthSrc, inpSrc] ->
                              pbindIntegerWith # runs # operands # inpVal # inpSrc # pconstant False # plam
                                ( \_ mCanon ->
                                    pmatch mCanon $ \case
                                      PNothing -> perror
                                      PJust canon ->
                                        pmatch canon $ \case
                                          PPair neg arg ->
                                            pguard (pinvert neg) $
                                              presultIsSingleBytes
                                                # res
                                                # pconstant False
                                                # ( pintegerToBytes
                                                      # (pexpectBoolConstant # endVal)
                                                      # (psmallInteger # widthVal # widthSrc)
                                                      # (pbytesToInteger # pconstant True # arg)
                                                  )
                                )
                            _ -> perror
                        _ -> perror
                    )
                    -- shiftByteString (82) and rotateByteString (83)
                    ( exactly 2 args $ \case
                        [inpVal, amtVal] ->
                          exactly 2 sources $ \case
                            [src, amtSrc] ->
                              pbindBytesWith # runs # operands # inpVal # src # pconstant False # pconstant False # plam
                                ( \_ len mPieces ->
                                    pmatch mPieces $ \case
                                      PNothing -> perror
                                      PJust pieces ->
                                        plet (psmallInteger # amtVal # amtSrc) $ \bits ->
                                          presultIsPieces
                                            # res
                                            # pconstant False
                                            # pif
                                              (len #== 0)
                                              (pcon PNil)
                                              ( pif
                                                  (tag #== 83)
                                                  ( plet (pmod # bits # (8 * len)) $ \turn ->
                                                      plet (pquot # turn # 8) $ \turnBytes ->
                                                        plet (pappendBS # (pdropBytes # pieces # turnBytes) # (ptakeBytes # pieces # turnBytes)) $ \stream ->
                                                          pnonEmpty stream $ \first _ ->
                                                            pshiftLeftPieces # stream # (prem # turn # 8) # pbyteAt first 0
                                                  )
                                                  ( pif
                                                      (0 #<= bits)
                                                      ( plet (patMost (pquot # bits # 8) len) $ \bytes ->
                                                          pappendBS
                                                            # (pshiftLeftPieces # (pdropBytes # pieces # bytes) # (prem # bits # 8) # 0)
                                                            # (pzeroPieces # bytes)
                                                      )
                                                      ( plet (0 - bits) $ \right ->
                                                          plet (patMost (pquot # right # 8) len) $ \bytes ->
                                                            pappendBS
                                                              # (pzeroPieces # bytes)
                                                              # (pshiftRightPieces # (ptakeBytes # pieces # (len - bytes)) # (prem # right # 8) # 0)
                                                      )
                                                  )
                                              )
                                )
                            _ -> perror
                        _ -> perror
                    )
          )

-- Staged integer arm (@verify_staged_integer_v1@) ------------------------------

presultIsInteger :: Term s (PData :--> PPair PBool (PBuiltinList PInteger) :--> PBool)
presultIsInteger = phoistAcyclic $ plam $ \res signed ->
  pmatch signed $ \case
    PPair neg mag ->
      plet
        ( pcon
            ( PPair
                neg
                (pfromLimbs # pif neg (psubLimbs # mag # (pconsBuiltin # 1 # pcon PNil)) mag)
            )
        )
        $ \canon ->
          plet (pencodeIntegerCborBulk # canon) $ \intCbor ->
            plet (pmagnitudeWords # canon) $ \words ->
              pisSemanticConstant
                # res
                # pconstant integerTypeCbor
                # (pintegerLeafFromCbor # (pflatRoot # intCbor) # (plengthBS # intCbor) # words)
                # words

{- | @cek_staged_arm_v1.verify_staged_integer_v1(bound, witness, reference_inputs)@.
Verifies @addInteger@ (0), @subtractInteger@ (1), @equalsInteger@ (7),
@lessThanInteger@ (8), and @lessThanEqualsInteger@ (9).
-}
pverifyStagedInteger :: Term s (PData :--> PData :--> PBuiltinList PData :--> PBool)
pverifyStagedInteger = phoistAcyclic $ plam $ \bound witness refInputs ->
  withBoundArmFacts bound $ \arm facts ->
    withDecodedSuccess arm witness $ \tag mat ->
      withSemanticRoots facts $ \_ args res ->
        pwithStagedMaterial # mat # plam
          ( \refs operands sources ->
              plet (pcollectRuns # refInputs # refs) $ \runs ->
                plet (pzipArgs # args # sources) $ \zipped ->
                  plet (tag #/= 7) $ \bounded ->
                      exactly 2 zipped $ \case
                        [lArg, rArg] ->
                          punpair lArg $ \lv ls ->
                            punpair rArg $ \rv rs ->
                              pbindIntegerWith # runs # operands # lv # ls # bounded # plam
                                ( \lRoot ml ->
                                    pbindIntegerWith # runs # operands # rv # rs # bounded # plam
                                      ( \rRoot mr ->
                                          pif
                                            (tag #== 7)
                                            (pisBoolResult res (lRoot #== rRoot))
                                            ( pmatch ml $ \case
                                                PNothing -> perror
                                                PJust li ->
                                                  pmatch mr $ \case
                                                    PNothing -> perror
                                                    PJust ri ->
                                                      pif
                                                        (tag #== 8 #|| tag #== 9)
                                                        (pisBoolResult res (pintegerOrderRelation # tag # (pcompareCanonicalIntegers # li # ri)))
                                                        ( plet (psignedLimbs # li) $ \ll ->
                                                            plet (psignedLimbs # ri) $ \rl ->
                                                              presultIsInteger
                                                                # res
                                                                # pcaseInt tag [paddSigned # ll # rl, psubtractSigned # ll # rl]
                                                        )
                                            )
                                      )
                                )
                        _ -> perror
          )

-- Staged failure & failure budget (@verify_staged_failure_v1@, @staged_failure_budget_v1@)

pmemoryPast :: Term s (PInteger :--> PData :--> PBool)
pmemoryPast = phoistAcyclic $ plam $ \words val ->
  pconstr val $ \ctor fs ->
    ctor #== 1 #&& words #< pasInt # pat 2 fs

panyMemoryPast :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
panyMemoryPast = phoistAcyclic $ plam $ \words ->
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pconstant False) (\v rest -> pmemoryPast # words # v #|| self # rest)

pintegerPastRange :: Term s (PBuiltinList PData :--> PData :--> PBuiltinList PData :--> PBool)
pintegerPastRange = phoistAcyclic $ plam $ \vals mat refInputs ->
  pwithStagedMaterial # mat # plam
    ( \refs operands sources ->
        plet (pcollectRuns # refInputs # refs) $ \runs ->
          let check = pfix $ \self -> plam $ \zs ->
                pcaseList zs (pconstant False) $ \pair rest ->
                  punpair pair $ \val src ->
                    pconstr
                      val
                      ( \ctor fs ->
                          ctor #== 1
                            #&& pasInt # pat 2 fs #== pconstant maxBoundedIntegerWords
                            #&& pbindIntegerWith
                              # runs
                              # operands
                              # val
                              # src
                              # pconstant False
                              # plam
                                ( \_ mCanon ->
                                    pmatch mCanon $ \case
                                      PNothing -> pconstant False
                                      PJust canon -> pinvert (pintegerInRange # canon)
                                )
                      )
                      #|| self # rest
           in check # (pzipArgs # vals # sources)
    )

pindexPastEnd :: Term s (PBuiltinList PData :--> PData :--> PBuiltinList PData :--> PInteger :--> PBool)
pindexPastEnd = phoistAcyclic $ plam $ \vals mat refInputs unit ->
  exactly 2 vals $ \case
    [bytesVal, idxVal] ->
      pwithStagedMaterial # mat # plam
        ( \refs operands sources ->
            exactly 2 sources $ \case
              [src, idxSrc] ->
                plet (poneWordInteger # idxVal # idxSrc) $ \v ->
                  plet (pcollectRuns # refInputs # refs) $ \runs ->
                    pbindBytesWith # runs # operands # bytesVal # src # pconstant False # pconstant True # plam
                      (\_ len _ -> v #< 0 #|| len * unit #<= v)
              _ -> perror
        )
    _ -> perror

pnotUtf8 :: Term s (PBuiltinList PData :--> PData :--> PBuiltinList PData :--> PBool)
pnotUtf8 = phoistAcyclic $ plam $ \vals mat refInputs ->
  exactly 1 vals $ \case
    [bytesVal] ->
      pwithStagedMaterial # mat # plam
        ( \refs operands sources ->
            exactly 2 sources $ \case
              [src, validSrc] ->
                pconstr validSrc $ \ctor fs ->
                  pguard (ctor #== 4) $
                    pfieldsN 1 fs $ \case
                      [validD] -> \more ->
                        pnoMore more $
                          plet (pasInt # validD) $ \valid ->
                            plet (pcollectRuns # refInputs # refs) $ \runs ->
                              pbindBytesWith # runs # operands # bytesVal # src # pconstant False # pconstant True # plam
                                ( \_ _ mPieces ->
                                    pmatch mPieces $ \case
                                      PNothing -> perror
                                      PJust pieces ->
                                        plet (pconcatBalancedBS # pieces) $ \whole ->
                                          pevaluated (pdecodeUtf8 # (psliceBS # 0 # valid # whole)) $
                                            plet (pbyteAt whole valid) $ \lead ->
                                              plet
                                                ( pif
                                                    (lead #< 0xc0)
                                                    1
                                                    (pif (lead #< 0xe0) 2 (pif (lead #< 0xf0) 3 4))
                                                )
                                                $ \width ->
                                                  pinvert (pisValidUtf8 # (psliceBS # valid # width # whole))
                                )
                      _ -> \_ -> perror
              _ -> perror
        )
    _ -> perror

-- | @cek_staged_arm_v1.verify_staged_failure_v1(tag, arguments, material, reference_inputs)@.
pverifyStagedFailure :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBuiltinList PData :--> PBool)
pverifyStagedFailure = phoistAcyclic $ plam $ \tag args mat refInputs ->
  pif
    (tag #<= 9)
    ( tag #/= 7
        #&& ( panyMemoryPast # pconstant maxBoundedIntegerWords # args
                #|| pintegerPastRange # args # mat # refInputs
            )
    )
    $ pif
      ( (10 #<= tag #&& tag #<= 20 #&& tag #/= 13)
          #|| tag #== 25
          #|| tag #== 71
          #|| tag #== 72
          #|| tag #== 86
      )
      ( pscalarOperands # tag # args # plam
          ( \byteArgs intArgs ->
              panyMemoryPast # pconstant maxBoundedBytesWords # byteArgs
                #|| panyMemoryPast # 1 # intArgs
                #|| (tag #== 14 #&& pindexPastEnd # args # mat # refInputs # 1)
                #|| (tag #== 25 #&& pnotUtf8 # args # mat # refInputs)
          )
      )
      $ pif
        (tag #== 21 #|| tag #== 53 #|| tag #== 74)
        (pmemoryPast # pconstant maxBoundedBytesWords # pindexFrom0 1 args)
        $ pif
          (tag #== 60 #|| tag #== 67)
          (pmemoryPast # pconstant maxBoundedBytesWords # pindexFrom0 0 args)
          $ pif
          ((75 #<= tag #&& tag #<= 79) #|| (82 #<= tag #&& tag #<= 85))
          ( (tag #/= 82 #&& tag #/= 83 #&& panyMemoryPast # pconstant maxBoundedBytesWords # args)
              #|| ( (tag #== 79 #|| tag #== 82 #|| tag #== 83)
                      #&& exactly 2 args
                        ( \case
                            [_, intVal] ->
                              pmemoryPast # 1 # intVal
                                #|| pif
                                  (tag #== 79)
                                  (pindexPastEnd # args # mat # refInputs # 8)
                                  ( pwithStagedMaterial # mat # plam
                                      ( \_ _ sources ->
                                          exactly 2 sources $ \case
                                            [_, src] ->
                                              plet (poneWordInteger # intVal # src) $ \v ->
                                                v #< pconstant int64Min #|| pconstant int64Max #< v
                                            _ -> perror
                                      )
                                  )
                            _ -> perror
                        )
                  )
          )
          $ pif
            (tag #== 73)
            ( exactly 3 args $ \case
                [_, widthVal, _] ->
                  pmemoryPast # 1 # widthVal
                    #|| pwithStagedMaterial # mat # plam
                      ( \_ _ sources ->
                          exactly 1 sources $ \case
                            [src] ->
                              plet (poneWordInteger # widthVal # src) $ \v ->
                                v #< 0 #|| pconstant maxIntegerToBytesWidth #< v
                            _ -> perror
                      )
                _ -> perror
            )
            $ pif
              (tag #== 80)
              ( exactly 3 args $ \case
                  [inp, _, _] -> pmemoryPast # pconstant maxWriteBitsInputWords # inp
                  _ -> perror
              )
              (pif (tag #== 81) (panyMemoryPast # 1 # args) (pconstant False))

pmalformedSignature :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBuiltinList PData :--> PBool)
pmalformedSignature = phoistAcyclic $ plam $ \tag args mat refInputs ->
  exactly 3 args $ \case
    [keyVal, msgVal, sigVal] ->
      pwithStagedMaterial # mat # plam
        ( \refs operands sources ->
            exactly 3 sources $ \case
              [keySrc, msgSrc, sigSrc] ->
                plet (pcollectRuns # refInputs # refs) $ \runs ->
                  pbindBytesWith # runs # operands # keyVal # keySrc # pconstant False # pconstant False # plam
                    ( \_ keyLen keyPieces ->
                        pbindBytesWith # runs # operands # sigVal # sigSrc # pconstant False # pconstant False # plam
                          ( \_ sigLen _ ->
                              pif
                                (tag #== 52)
                                ( keyLen #/= 33
                                    #|| sigLen #/= 64
                                    #|| pbindBytesWith # runs # operands # msgVal # msgSrc # pconstant False # pconstant False # plam (\_ msgLen _ -> msgLen #/= 32)
                                )
                                ( pguard (tag #== 21 #|| tag #== 53) $
                                    pwithSemanticConstant # msgVal # plam
                                      ( \msgType _ _ ->
                                          pguard (msgType #== pconstant bytesTypeCbor) $
                                            keyLen #/= 32
                                              #|| sigLen #/= 64
                                              #|| ( tag #== 53
                                                      #&& pmatch keyPieces
                                                        ( \case
                                                            PNothing -> perror
                                                            PJust ps ->
                                                              exactly 1 ps $ \case
                                                                [keyBytes] -> pinvert (psecp256k1PublicKeyIsValid # tag # keyBytes)
                                                                _ -> perror
                                                        )
                                                  )
                                      )
                                )
                          )
                    )
              _ -> perror
        )
    _ -> perror

pintegerToBytesCharge ::
  Term s (PBuiltinList PData :--> PData :--> (PInteger :--> PInteger :--> r) :--> r)
pintegerToBytesCharge = phoistAcyclic $ plam $ \args mat k ->
  exactly 3 args $ \case
    [endVal, widthVal, inpVal] ->
      pguard (endVal #== pconstant trueResultData #|| endVal #== pconstant falseResultData) $
        pwithStagedMaterial # mat # plam
          ( \_ _ sources ->
              exactly 1 sources $ \case
                [src] ->
                  plet (poneWordInteger # widthVal # src) $ \v ->
                    pwithSemanticConstant # inpVal # plam
                      ( \typeCbor _ mem ->
                          pguard (typeCbor #== pconstant integerTypeCbor #&& pconstant maxIntegerToBytesWords #< mem) $
                            pintegerToBytesBudget
                              # (pconsBuiltin # 1 # (pconsBuiltin # (pwidthCostSize # v) # (pconsBuiltin # mem # pcon PNil)))
                              # k
                      )
                _ -> perror
          )
    _ -> perror

{- | @cek_staged_arm_v1.staged_failure_budget_v1@ in CPS form passing
@(cpu, memory)@, avoiding @BuiltinBudgetV1@ allocation for validators.
-}
pstagedFailureBudget ::
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBuiltinList PData :--> (PInteger :--> PInteger :--> r) :--> r)
pstagedFailureBudget = phoistAcyclic $ plam $ \tag args mat refInputs k ->
  plet
    ( pdelay $
        pif
          (pverifyStagedFailure # tag # args # mat # refInputs)
          (k # 0 # 0)
          ( pif
              (tag #== 73)
              (pintegerToBytesCharge # args # mat # k)
              ( pguard (pmalformedSignature # tag # args # mat # refInputs) $
                  let mapMem :: Term s (PBuiltinList PData :--> PBuiltinList PInteger)
                      mapMem = pfix $ \self -> plam $ \xs ->
                        pcaseList xs (pcon PNil) $ \v rest ->
                          pwithSemanticConstant # v # plam (\_ _ m -> pconsBuiltin # m # (self # rest))
                   in psignatureBudget # tag # (mapMem # args) # k
              )
          )
    )
    $ \nonDivBranch ->
      pif
        (3 #<= tag #&& tag #<= 6)
        ( exactly 2 args $ \case
            [dividend, divisor] ->
              pconstr dividend $ \ctor fs ->
                pif
                  (ctor #== 1 #&& pasInt # pat 2 fs #== pconstant maxBoundedIntegerWords #&& divisor #== pconstant zeroIntegerData)
                  ( pwithStagedMaterial # mat # plam
                      ( \refs operands sources ->
                          exactly 2 sources $ \case
                            [src, _] ->
                              plet (pcollectRuns # refInputs # refs) $ \runs ->
                                pbindIntegerWith # runs # operands # dividend # src # pconstant False # plam
                                  ( \_ mCanon ->
                                      pmatch mCanon $ \case
                                        PNothing -> perror
                                        PJust canon ->
                                          pif
                                            (pintegerInRange # canon)
                                            ( pdivisionBudget
                                                tag
                                                (pconsBuiltin # pconstant maxBoundedIntegerWords # (pconsBuiltin # 1 # pcon PNil))
                                                (\cpu mem -> k # cpu # mem)
                                            )
                                            (k # 0 # 0)
                                  )
                            _ -> perror
                      )
                  )
                  (pforce nonDivBranch)
            _ -> perror
        )
        (pforce nonDivBranch)

-- | Data-returning @cek_staged_arm_v1.staged_failure_budget_v1@ -> @BuiltinBudgetV1@.
pstagedFailureBudgetData :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBuiltinList PData :--> PData)
pstagedFailureBudgetData = phoistAcyclic $ plam $ \tag args mat refInputs ->
  pstagedFailureBudget # tag # args # mat # refInputs # plam (\cpu mem -> pconstrOf 0 [pI cpu, pI mem])
