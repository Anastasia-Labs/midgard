{- | Builtin type-failure and known-failure predicates and verifiers of
@onchain/aiken/lib/midgard/cek-builtin-v1.ak@ (part of slice 4 of 5, K144,
paired with "Midgard.Lib.Cek.Builtin.Semantic.Core"):

* @verify_builtin_type_failure_v1@ (:3852);
* UTF-8 validation: @continuation_byte_v1@ (:3874), @utf8_tail_v1@ (:3881),
  @is_valid_utf8_from_v1@ (:3893), @is_valid_utf8_v1@ (:3965);
* integer-to-bytes and Data-variant failures:
  @unsigned_integer_byte_size_v1@ (:3969), @integer_to_bytes_fails_v1@ (:3979),
  @wrong_data_variant_v1@ (:4005);
* secp256k1 and signature failures: @secp256k1_group_order@ (:4022),
  @secp256k1_field_prime@ (:4025), @secp256k1_x_is_on_curve_v1@ (:4058),
  @secp256k1_public_key_is_valid_v1@ (:4077),
  @ecdsa_signature_scalar_overflows_v1@ (:4172), @is_inline_bytes_v1@ (:4216),
  @malformed_signature_lengths_v1@ (:4226);
* PV10 and PV11 failure predicates: @known_builtin_failure_v1@ (:4279),
  @known_builtin_failure_except_uncompress_v1@ (:4313),
  @greatest_common_divisor_v1@ (:4455), @quantity_out_of_bound_v1@ (:4463),
  @pv11_builtin_failure_v1@ (:4503);
* failure-arm verifiers: @direct_failure_value_root_v1@ (:4615),
  @verify_direct_builtin_failure_v1@ (:4629),
  @verify_pv11_builtin_failure_v1@ (:4647),
  @verify_bls_uncompress_failure_v1@ (:4666).

@bls_uncompress_failure_v1@, @any_value_entry_v1@, @power_of_256_v1@,
@outside_signed_bound_v1@, @bls_scalar_in_bound_v1@, @outside_int64_v1@ and
@all_bit_indices_valid_v1@ are already in "Midgard.Lib.Cek.Builtin.Scalar"
(K142) and are reused without duplication.

Every function takes values a fraud-proof script read from a redeemer or datum,
so each keeps every check and strict argument unlifting of its Aiken function
on values of the Aiken types. On @Data@ of another shape the port reads the
fields it uses by position and ignores the rest.

'psecp256k1XIsOnCurve' uses the PV11 @expModInteger@ builtin directly in place
of Aiken's software @modular_power_go_v1@ loop. 'pisValidUtf8' runs a single
flat byte loop over the input. 'punsignedIntegerByteSize' steps by 8-byte
words (@256^8@) before finishing byte-by-byte. 'pwrongDataVariant' maps the
@Data@ variant with one @chooseData@ call.
-}
module Midgard.Lib.Cek.Builtin.Failure (
  -- * Constants
  secp256k1GroupOrder,
  secp256k1FieldPrime,

  -- * Type-failure verifier
  pverifyBuiltinTypeFailure,

  -- * UTF-8 and integer-to-bytes checks
  pisValidUtf8,
  punsignedIntegerByteSize,
  pintegerToBytesFails,
  pwrongDataVariant,

  -- * secp256k1 and signature checks
  psecp256k1XIsOnCurve,
  psecp256k1PublicKeyIsValid,
  pecdsaSignatureScalarOverflows,
  pisInlineBytes,
  pmalformedSignatureLengths,

  -- * Known failure predicates
  pgreatestCommonDivisor,
  pquantityOutOfBound,
  pknownBuiltinFailureExceptUncompress,
  ppv11BuiltinFailure,
  pknownBuiltinFailure,

  -- * Failure-arm verifiers
  pdirectFailureValueRoot,
  pverifyDirectBuiltinFailure,
  pverifyPv11BuiltinFailure,
  pverifyBlsUncompressFailure,
) where

import Midgard.Lib.Cek.Budget (pbuiltinArgumentCount, ppv10ArgumentCount, ppv11ArgumentCount)
import Midgard.Lib.Cek.Builtin (pargumentsRoot, pboolean, pinteger, plistPayload, pruntimeArgumentsRoot)
import Midgard.Lib.Cek.Builtin.Bls (blsG1Type, blsG2Type)
import Midgard.Lib.Cek.Builtin.Direct (
  maxDirectBuiltinRevealedPayloadBytes,
  pdataPayload,
  pledgerValue,
  plookupCoin,
  prevealedArgumentPayloadBytes,
  pvaluePayload,
 )
import Midgard.Lib.Cek.Builtin.Scalar (
  panyValueEntry,
  parrayPayload,
  pblsUncompressFailure,
  pbuiltinArgumentsAreWellTyped,
  pbytes,
  poutsideInt64,
  poutsideSignedBound,
  ppowerOf256,
  prevealedRuntimePayloadBytes,
 )
import Midgard.Lib.Cek.Constant (
  booleanType,
  byteStringType,
  integerType,
  maxValueKeyBytes,
  maxValueQuantity,
  minValueQuantity,
  pdecodeConstantType,
  pdecodeConstantWitness,
  plengthOf,
  pvalueDataIsCanonical,
 )
import Midgard.Lib.Cek.Proof (phashBuiltinValue)
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pevaluated,
  pguard,
  pinvert,
  pisEmpty,
  pnonEmpty,
  pnoMore,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Integer (pexpModInteger)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- Strict local binding and raw helpers ------------------------------------------

-- | Forces @x@ before running @f@, never inlining @x@ into delayed branches.
pstrict :: Term s a -> (Term s a -> Term s b) -> Term s b
pstrict x f = plam f # x

pchooseDataB :: Term s (PData :--> a :--> a :--> a :--> a :--> a :--> a)
pchooseDataB = pforce (punsafeBuiltin PLC.ChooseData)

-- | Destructures a fixed-length argument list of 1, 2, 3 or 4 items.
pargs1 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s r) -> Term s r
pargs1 xs k = pnonEmpty xs $ \a r -> pnoMore r (k a)

pargs2 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s r) -> Term s r
pargs2 xs k = pnonEmpty xs $ \a r1 -> pnonEmpty r1 $ \b r2 -> pnoMore r2 (k a b)

pargs3 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s PData -> Term s r) -> Term s r
pargs3 xs k = pnonEmpty xs $ \a r1 -> pnonEmpty r1 $ \b r2 -> pnonEmpty r2 $ \c r3 -> pnoMore r3 (k a b c)

pargs4 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s r) -> Term s r
pargs4 xs k =
  pnonEmpty xs $ \a r1 ->
    pnonEmpty r1 $ \b r2 ->
      pnonEmpty r2 $ \c r3 ->
        pnonEmpty r3 $ \d r4 -> pnoMore r4 (k a b c d)

{- | @constant_type_v1(value) == expectedType@ via canonical type CBOR bytes,
validating the witness or @type_cbor@ and failing on opaque/Miller-loop values.
-}
pconstantHasType :: Term s (PByteString :--> PData :--> PBool)
pconstantHasType = phoistAcyclic $ plam $ \expectedTypeCbor value ->
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ plet (pat 0 fs) $ \w ->
          pdecodeConstantWitness w $ \_ _ ->
            pasByteStr # pat 0 (pconstrFields w) #== expectedTypeCbor
      , plet (pasByteStr # pat 0 fs) $ \typeCbor ->
          pevaluated (pdecodeConstantType # typeCbor) (typeCbor #== expectedTypeCbor)
      ]

-- Constants ---------------------------------------------------------------------

secp256k1GroupOrder, secp256k1FieldPrime, secp256k1EulerExp :: Integer
secp256k1GroupOrder = 115792089237316195423570985008687907852837564279074904382605163141518161494337
secp256k1FieldPrime = 115792089237316195423570985008687907853269984665640564039457584007908834671663
secp256k1EulerExp = (secp256k1FieldPrime - 1) `div` 2

word64Stride :: Integer
word64Stride = 18446744073709551616 -- 256^8

-- Type-failure verifier ---------------------------------------------------------

-- | @verify_builtin_type_failure_v1(tag, builtin_value_root, arguments)@.
pverifyBuiltinTypeFailure :: Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyBuiltinTypeFailure = phoistAcyclic $ plam $ \tag builtinValueRoot args ->
  pguard (prevealedRuntimePayloadBytes # args #<= pconstant maxDirectBuiltinRevealedPayloadBytes) $
    pruntimeArgumentsRoot # args # plam
      ( \argsRoot argsCount ->
          argsCount #== pbuiltinArgumentCount # tag
            #&& builtinValueRoot #== phashBuiltinValue # tag # 0 # argsCount # argsRoot
            #&& pinvert (pbuiltinArgumentsAreWellTyped # tag # args)
      )

-- UTF-8 validation --------------------------------------------------------------

isContinuation :: Term s PInteger -> Term s PBool
isContinuation b = 0x80 #<= b #&& b #< 0xc0

-- | @is_valid_utf8_v1(bytes)@. Total over any byte string (returns @False@ on invalid UTF-8).
pisValidUtf8 :: Term s (PByteString :--> PBool)
pisValidUtf8 = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    ( pfix $ \go -> plam $ \i ->
        pif
          (i #== len)
          (pconstant True)
          $ plet (pbyteAt bs i)
          $ \b0 ->
            pif
              (b0 #< 0x80)
              (go # (i + 1))
              $ pif
                (b0 #< 0xc2)
                (pconstant False)
                $ pif
                  (b0 #< 0xe0)
                  (i + 1 #< len #&& isContinuation (pbyteAt bs (i + 1)) #&& go # (i + 2))
                  $ pif
                    (b0 #< 0xf0)
                    ( i + 2 #< len
                        #&& plet
                          (pbyteAt bs (i + 1))
                          ( \b1 ->
                              pif
                                (b0 #== 0xe0)
                                (0xa0 #<= b1 #&& b1 #< 0xc0)
                                (pif (b0 #== 0xed) (0x80 #<= b1 #&& b1 #< 0xa0) (isContinuation b1))
                          )
                        #&& isContinuation (pbyteAt bs (i + 2))
                        #&& go # (i + 3)
                    )
                    $ pif
                      (b0 #<= 0xf4)
                      ( i + 3 #< len
                          #&& plet
                            (pbyteAt bs (i + 1))
                            ( \b1 ->
                                pif
                                  (b0 #== 0xf0)
                                  (0x90 #<= b1 #&& b1 #< 0xc0)
                                  (pif (b0 #== 0xf4) (0x80 #<= b1 #&& b1 #< 0x90) (isContinuation b1))
                            )
                          #&& isContinuation (pbyteAt bs (i + 2))
                          #&& isContinuation (pbyteAt bs (i + 3))
                          #&& go # (i + 4)
                      )
                      (pconstant False)
    )
      # 0

-- integerToByteString and Data variant failures ---------------------------------

-- | @unsigned_integer_byte_size_v1(value)@ for non-negative @value@.
punsignedIntegerByteSize :: Term s (PInteger :--> PInteger)
punsignedIntegerByteSize = phoistAcyclic $ plam $ \n0 ->
  pif
    (n0 #== 0)
    0
    $ ( pfix $ \goWord -> plam $ \n acc ->
          pif
            (n #< pconstant word64Stride)
            ( ( pfix $ \goByte -> plam $ \m a ->
                  pif (m #< 256) (a + 1) (goByte # (pquot # m # 256) # (a + 1))
              )
                # n
                # acc
            )
            (goWord # (pquot # n # pconstant word64Stride) # (acc + 8))
      )
      # n0
      # 0

-- | @integer_to_bytes_fails_v1(arguments)@.
pintegerToBytesFails :: Term s (PBuiltinList PData :--> PBool)
pintegerToBytesFails = phoistAcyclic $ plam $ \args ->
  pargs3 args $ \endianVal sizeVal intVal ->
    pevaluated (pboolean # endianVal) $
      pstrict (pinteger # sizeVal) $ \size ->
        pstrict (pinteger # intVal) $ \integer ->
          size #< 0
            #|| 8192 #< size
            #|| integer #< 0
            #|| plet
              (punsignedIntegerByteSize # integer)
              (\req -> 8192 #< req #|| (0 #< size #&& size #< req))

-- | @wrong_data_variant_v1(tag, arguments)@ for @tag@ in @42..46@.
pwrongDataVariant :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pwrongDataVariant = phoistAcyclic $ plam $ \tag args ->
  pargs1 args $ \source ->
    plet (pdataPayload # source) $ \d ->
      plet (tag - 42) $ \idx ->
        pguard (0 #<= idx #&& idx #<= 4) $
          pchooseDataB # d # 0 # 1 # 2 # 3 # 4 #/= idx

-- secp256k1 and signature failures ----------------------------------------------

-- | @secp256k1_x_is_on_curve_v1(x)@ via PV11 @expModInteger@.
psecp256k1XIsOnCurve :: Term s (PInteger :--> PBool)
psecp256k1XIsOnCurve = phoistAcyclic $ plam $ \x ->
  0 #<= x
    #&& x #< pconstant secp256k1FieldPrime
    #&& plet
      (pmod # (x * x * x + 7) # pconstant secp256k1FieldPrime)
      ( \ySq ->
          ySq #== 0 #|| pexpModInteger # ySq # pconstant secp256k1EulerExp # pconstant secp256k1FieldPrime #== 1
      )

-- | @secp256k1_public_key_is_valid_v1(tag, key)@ for @tag@ 52 (ECDSA) or 53 (Schnorr).
psecp256k1PublicKeyIsValid :: Term s (PInteger :--> PByteString :--> PBool)
psecp256k1PublicKeyIsValid = phoistAcyclic $ plam $ \tag key ->
  pif
    (tag #== 52)
    ( plengthBS # key #== 33
        #&& plet (pbyteAt key 0) (\b0 -> b0 #== 2 #|| b0 #== 3)
        #&& psecp256k1XIsOnCurve # (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 1 # 32 # key))
    )
    $ pguard (tag #== 53)
    $ plengthBS # key #== 32
      #&& psecp256k1XIsOnCurve # (pbyteStringToInteger # pmostSignificantFirst # key)

-- | @ecdsa_signature_scalar_overflows_v1(signature)@.
pecdsaSignatureScalarOverflows :: Term s (PByteString :--> PBool)
pecdsaSignatureScalarOverflows = phoistAcyclic $ plam $ \sig ->
  pguard (plengthBS # sig #== 64) $
    pconstant secp256k1GroupOrder #<= pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 0 # 32 # sig)
      #|| pconstant secp256k1GroupOrder #<= pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 32 # 32 # sig)

-- | @is_inline_bytes_v1(value)@.
pisInlineBytes :: Term s (PData :--> PBool)
pisInlineBytes = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pif
      (i #== 0)
      ( plet (pat 0 fs) $ \w ->
          pdecodeConstantWitness w $ \_ _ ->
            pasByteStr # pat 0 (pconstrFields w) #== pconstant byteStringType
      )
      (pconstant False)

-- | @malformed_signature_lengths_v1(tag, arguments)@ for @tag@ 21, 52 or 53.
pmalformedSignatureLengths :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pmalformedSignatureLengths = phoistAcyclic $ plam $ \tag args ->
  pargs3 args $ \keyVal msgVal sigVal ->
    pstrict (pbytes # keyVal) $ \key ->
      pstrict (pbytes # sigVal) $ \sig ->
        plet (plengthBS # key) $ \keyLen ->
          plet (plengthBS # sig) $ \sigLen ->
            pif
              (tag #== 52)
              ( pconstr msgVal $ \mi mfs ->
                  pif
                    (mi #== 0)
                    ( plet (pat 0 mfs) $ \mw ->
                        pdecodeConstantWitness mw $ \_ payload ->
                          pasByteStr # pat 0 (pconstrFields mw) #== pconstant byteStringType
                            #&& ( pif
                                    (keyLen #/= 33 #|| plengthBS # (pasByteStr # payload) #/= 32 #|| sigLen #/= 64)
                                    (pconstant True)
                                    (pinvert (psecp256k1PublicKeyIsValid # 52 # key) #|| pecdsaSignatureScalarOverflows # sig)
                                )
                    )
                    (pconstant False)
              )
              ( pisInlineBytes # msgVal
                  #&& pif
                    (tag #== 21)
                    (keyLen #/= 32 #|| sigLen #/= 64)
                    ( pguard (tag #== 53) $
                        pif
                          (keyLen #/= 32 #|| sigLen #/= 64)
                          (pconstant True)
                          (pinvert (psecp256k1PublicKeyIsValid # 53 # key))
                    )
              )

-- PV10 and PV11 failure predicates ----------------------------------------------

-- | @greatest_common_divisor_v1(left, right)@.
pgreatestCommonDivisor :: Term s (PInteger :--> PInteger :--> PInteger)
pgreatestCommonDivisor = phoistAcyclic $ pfix $ \self -> plam $ \l r ->
  pif (r #== 0) l (self # r # (prem # l # r))

-- | @quantity_out_of_bound_v1(quantity)@.
pquantityOutOfBound :: Term s (PInteger :--> PBool)
pquantityOutOfBound = phoistAcyclic $ plam $ \q ->
  q #< pconstant minValueQuantity #|| pconstant maxValueQuantity #< q

-- | Checks every @I n@ in a validated @List<Int>@ payload against @[0, bitLen)@.
pallDataBitIndicesValid :: Term s (PBuiltinList PData :--> PInteger :--> PBool)
pallDataBitIndicesValid = phoistAcyclic $ pfix $ \self -> plam $ \xs bitLen ->
  pcaseList xs (pconstant True) $ \x rest ->
    plet (pasInt # x) $ \idx ->
      0 #<= idx #&& idx #< bitLen #&& self # rest # bitLen

-- | @known_builtin_failure_except_uncompress_v1(tag, arguments)@.
pknownBuiltinFailureExceptUncompress :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pknownBuiltinFailureExceptUncompress = phoistAcyclic $ plam $ \tag args ->
  pif
    (tag #< 42)
    ( pif
        (tag #< 21)
        ( pif
            (tag #<= 6)
            ( 3 #<= tag
                #&& pargs2 args
                  ( \dividend divisor ->
                      pconstr
                        dividend
                        ( \i fs ->
                            pcaseInt
                              i
                              [ plet (pat 0 fs) $ \w ->
                                  pdecodeConstantWitness w $ \_ _ ->
                                    pasByteStr # pat 0 (pconstrFields w) #== pconstant integerType
                              , plet (pasByteStr # pat 0 fs) $ \typeCbor ->
                                  pevaluated (pdecodeConstantType # typeCbor) (typeCbor #== pconstant integerType)
                                    #&& pasInt # pat 2 fs #< 4096
                              ]
                        )
                        #&& pinteger # divisor #== 0
                  )
            )
            $ pif
              (tag #== 11)
              ( pargs2 args $ \byteVal source ->
                  pstrict (pinteger # byteVal) $ \v ->
                    pconstantHasType # pconstant byteStringType # source #&& (v #< 0 #|| 255 #< v)
              )
              $ pif
                (tag #== 12)
                ( pargs3 args $ \startVal lenVal source ->
                    pstrict (pinteger # startVal) $ \s ->
                      pstrict (pinteger # lenVal) $ \l ->
                        pconstantHasType # pconstant byteStringType # source
                          #&& (poutsideInt64 # s #|| poutsideInt64 # l)
                )
                $ pif
                  (tag #== 14)
                  ( pargs2 args $ \source indexVal ->
                      pstrict (pinteger # indexVal) $ \pos ->
                        plengthBS # (pbytes # source) #<= pos #|| pos #< 0
                  )
                  (pconstant False)
        )
        ( pif
            (tag #== 21)
            (pmalformedSignatureLengths # tag # args)
            $ pif
              (tag #== 25)
              (pargs1 args $ \source -> pinvert (pisValidUtf8 # (pbytes # source)))
              $ pif
                (tag #== 33 #|| tag #== 34)
                (pargs1 args $ \source -> plistPayload # source # plam (\_ items -> pisEmpty items))
                (pconstant False)
        )
    )
    ( pif
        (tag #<= 46)
        (pwrongDataVariant # tag # args)
        $ pif
          (tag #< 73)
          ( pif
              (tag #== 52 #|| tag #== 53)
              (pmalformedSignatureLengths # tag # args)
              $ pif
                (tag #== 56 #|| tag #== 63)
                ( pargs2 args $ \scalarVal source ->
                    pstrict (pinteger # scalarVal) $ \v ->
                      pconstantHasType # pif (tag #== 56) (pconstant blsG1Type) (pconstant blsG2Type) # source
                        #&& poutsideSignedBound # v # (ppowerOf256 # 512)
                )
                $ pif
                  (tag #== 60 #|| tag #== 67)
                  ( pargs2 args $ \msg domain ->
                      pconstantHasType # pconstant byteStringType # msg
                        #&& 255 #< plengthBS # (pbytes # domain)
                  )
                  (pconstant False)
          )
          ( pif
              (tag #== 73)
              (pintegerToBytesFails # args)
              $ pif
                (tag #== 79)
                ( pargs2 args $ \source indexVal ->
                    pstrict (pinteger # indexVal) $ \pos ->
                      plengthBS # (pbytes # source) * 8 #<= pos #|| pos #< 0
                )
                $ pif
                  (tag #== 80)
                  ( pargs3 args $ \source indices bit ->
                      plistPayload # indices # plam
                        ( \elemType indexData ->
                            pstrict (plengthBS # (pbytes # source)) $ \len ->
                              pconstr elemType (\ei _ -> ei #== 0)
                                #&& pconstantHasType # pconstant booleanType # bit
                                #&& (4096 #< len #|| pinvert (pallDataBitIndicesValid # indexData # (len * 8)))
                        )
                  )
                  $ pif
                    (tag #== 81)
                    ( pargs2 args $ \lenVal byteVal ->
                        pstrict (pinteger # lenVal) $ \len ->
                          pstrict (pinteger # byteVal) $ \byte ->
                            len #< 0 #|| 8192 #< len #|| byte #< 0 #|| 255 #< byte
                    )
                    $ pif
                      (tag #== 82 #|| tag #== 83)
                      ( pargs2 args $ \source amountVal ->
                          pconstantHasType # pconstant byteStringType # source
                            #&& poutsideInt64 # (pinteger # amountVal)
                      )
                      (pconstant False)
          )
    )

-- | Checks whether any @I n@ in @xs@ is outside @[-bound / 2, bound / 2 - 1]@.
panyOutsideBound :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
panyOutsideBound = phoistAcyclic $ plam $ \bound ->
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pconstant False) $ \x rest ->
      poutsideSignedBound # (pasInt # x) # bound #|| self # rest

-- | @pv11_builtin_failure_v1(tag, arguments)@.
ppv11BuiltinFailure :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
ppv11BuiltinFailure = phoistAcyclic $ plam $ \tag args ->
  pif
    (tag #< 94)
    ( pif
        (tag #== 87)
        ( pargs3 args $ \baseVal expVal modVal ->
            pstrict (pinteger # baseVal) $ \base ->
              pstrict (pinteger # expVal) $ \exponent ->
                pstrict (pinteger # modVal) $ \modulus ->
                  plet (ppowerOf256 # 1024) $ \bound ->
                    pif
                      (modulus #<= 0 #|| poutsideSignedBound # modulus # bound)
                      (pconstant True)
                      $ pif
                        (modulus #== 1)
                        (pconstant False)
                        ( poutsideSignedBound # base # bound
                            #|| poutsideSignedBound # exponent # bound
                            #|| (exponent #< 0 #&& pgreatestCommonDivisor # modulus # (pmod # base # modulus) #/= 1)
                        )
        )
        $ pif
          (tag #== 91)
          ( pargs2 args $ \source indexVal ->
              pstrict (pinteger # indexVal) $ \idx ->
                parrayPayload # source # plam (\_ items -> plengthOf # items #<= idx #|| idx #< 0)
          )
          $ pif
            (tag #== 92 #|| tag #== 93)
            ( pargs2 args $ \scalars points ->
                plistPayload # scalars # plam
                  ( \scalarType scalarItems ->
                      plistPayload # points # plam
                        ( \pointType _ ->
                            pconstr scalarType (\si _ -> si #== 0)
                              #&& pconstr pointType (\pi _ -> pi #== pif (tag #== 92) 8 9)
                              #&& panyOutsideBound # (ppowerOf256 # 512) # scalarItems
                        )
                  )
            )
            (pconstant False)
    )
    ( pif
        (tag #== 94)
        ( pargs4 args $ \currencyVal tokenVal qtyVal val ->
            pstrict (pinteger # qtyVal) $ \qty ->
              pevaluated (pvaluePayload # val) $
                pstrict (pbytes # currencyVal) $ \currency ->
                  pstrict (pbytes # tokenVal) $ \token ->
                    ( pconstant maxValueKeyBytes #< plengthBS # currency
                        #|| pconstant maxValueKeyBytes #< plengthBS # token
                        #|| pquantityOutOfBound # qty
                    )
                      #&& qty #/= 0
        )
        $ pif
          (tag #== 96)
          ( pargs2 args $ \left right ->
              pstrict (pledgerValue # right) $ \rightVal ->
                panyValueEntry
                  # (pvaluePayload # left)
                  # plam (\c t q -> pquantityOutOfBound # (q + plookupCoin # c # t # rightVal))
          )
          $ pif
            (tag #== 97)
            ( pargs2 args $ \left right ->
                pstrict (pvaluePayload # left) $ \leftCurrencies ->
                  pstrict (pvaluePayload # right) $ \rightCurrencies ->
                    plet (plam $ \_ _ q -> q #< 0) $ \isNeg ->
                      panyValueEntry # leftCurrencies # isNeg #|| panyValueEntry # rightCurrencies # isNeg
            )
            $ pif
              (tag #== 99)
              (pargs1 args $ \source -> pinvert (pvalueDataIsCanonical # (pdataPayload # source)))
              $ pif
                (tag #== 100)
                ( pargs2 args $ \scalarVal val ->
                    pstrict (pinteger # scalarVal) $ \scalar ->
                      panyValueEntry # (pvaluePayload # val) # plam (\_ _ q -> pquantityOutOfBound # (scalar * q))
                )
                (pconstant False)
    )

-- | @known_builtin_failure_v1(tag, arguments)@.
pknownBuiltinFailure :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pknownBuiltinFailure = phoistAcyclic $ plam $ \tag args ->
  pif
    (tag #== 59 #|| tag #== 66)
    (pblsUncompressFailure # tag # args)
    $ pif
      (87 #<= tag)
      (ppv11BuiltinFailure # tag # args)
      (pknownBuiltinFailureExceptUncompress # tag # args)

-- Failure-arm verifiers ---------------------------------------------------------

-- | @direct_failure_value_root_v1(tag, arguments)@, handed on as @(value_root, arguments_count)@.
pdirectFailureValueRoot :: Term s (PInteger :--> PBuiltinList PData :--> (PByteString :--> PInteger :--> r) :--> r)
pdirectFailureValueRoot = phoistAcyclic $ plam $ \tag args k ->
  pguard (prevealedArgumentPayloadBytes # args #<= pconstant maxDirectBuiltinRevealedPayloadBytes) $
    pargumentsRoot # args # plam (\argsRoot argsCount -> k # (phashBuiltinValue # tag # 0 # argsCount # argsRoot) # argsCount)

-- | @verify_direct_builtin_failure_v1(tag, builtin_value_root, arguments)@.
pverifyDirectBuiltinFailure :: Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyDirectBuiltinFailure = phoistAcyclic $ plam $ \tag builtinValueRoot args ->
  pdirectFailureValueRoot # tag # args # plam
    ( \valueRoot argsCount ->
        argsCount #== ppv10ArgumentCount # tag
          #&& builtinValueRoot #== valueRoot
          #&& pknownBuiltinFailureExceptUncompress # tag # args
    )

-- | @verify_pv11_builtin_failure_v1(tag, builtin_value_root, arguments)@.
pverifyPv11BuiltinFailure :: Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyPv11BuiltinFailure = phoistAcyclic $ plam $ \tag builtinValueRoot args ->
  pdirectFailureValueRoot # tag # args # plam
    ( \valueRoot argsCount ->
        argsCount #== ppv11ArgumentCount # tag
          #&& builtinValueRoot #== valueRoot
          #&& ppv11BuiltinFailure # tag # args
    )

-- | @verify_bls_uncompress_failure_v1(tag, builtin_value_root, arguments)@.
pverifyBlsUncompressFailure :: Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyBlsUncompressFailure = phoistAcyclic $ plam $ \tag builtinValueRoot args ->
  pdirectFailureValueRoot # tag # args # plam
    ( \valueRoot _ ->
        builtinValueRoot #== valueRoot
          #&& pblsUncompressFailure # tag # args
    )
