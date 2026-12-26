{- | The constants of the on-chain CEK machine, from
@onchain/aiken/lib/midgard/cek-constant-v1.ak@: their types, canonical
encodings, commitments and memory.

A constant type is the @Data@ of the Aiken @ConstantTypeV1@: constructor 0
to 12 (integer, byte string, string, unit, boolean, list, pair, data, G1, G2,
Miller-loop result, array, value), the list and array with their element, the
pair with its two components. A witness is @ConstantWitnessV1 { type_cbor,
payload_cbor }@, read by position.

Every function here takes values a fraud-proof script read from a redeemer or
a datum, so each fails, or returns False, exactly where its Aiken function
does on values of the Aiken types. On @Data@ of another shape the port reads
the fields it needs and ignores the rest.

The type CBOR is not run through the CBOR decoder. Aiken decodes it, requires
that it serialise back to itself and reads a list of integer tags; with every
tag a one-byte integer from 0 to 13, the only bytes that pass are @9f@, the
tags of one type in prefix order, @ff@ (@encode_constant_type_v1@ is the
inverse), and a type has exactly one such encoding. So the port reads those
bytes directly, and a type equals a leaf type exactly when its CBOR equals
that leaf's three bytes.

Memory is @semantic_memory_size_v1@'s. Variant E costs a string by its UTF-8
bytes / 4 (@TextCostedByByteLength@, in appendString, equalsString and
encodeUtf8), which is what @string_memory_size_v1@ computes; the cost cases
of those three builtins in the tests show it. @integer_memory_size_v1@ is
'pintegerMemory' of "Midgard.Lib.CekData".
-}
module Midgard.Lib.Cek.Constant (
  -- * Constants
  maxDirectPayloadBytes,
  maxTypeCborBytes,
  maxValueKeyBytes,
  minValueQuantity,
  maxValueQuantity,
  integerType,
  byteStringType,
  stringType,
  unitType,
  booleanType,
  dataType,

  -- * Types and payloads
  pdecodeConstantType,
  pconstantTypeIsKnown,
  pdecodeConstantPayload,
  pvalueDataIsCanonical,
  ppayloadMatchesType,
  pdecodeConstantWitness,
  pconstantType,
  pconstantPayload,

  -- * Commitments
  pconstantRoot,
  psemanticConstantRoot,

  -- * Memory
  plengthOf,
  pbytearrayMemorySize,
  pstringMemorySize,
  pdataItemsMemory,
  pdataMemorySize,
  psemanticMemorySize,
  pconstantMemorySize,
  pconstantPayloadMemorySize,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Cek.Proof (phashConstantValueOf)
import Midgard.Lib.CekData (pbytesMemory, pintegerMemory, psemanticDataSummary)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pconstr, pconstrFields, pevaluated, pguard, pinvert, pisEmpty, pnonEmpty, pnoMore, punpair, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Summary (phashBlobChunk)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants ---------------------------------------------------------------------

maxDirectPayloadBytes, maxTypeCborBytes, maxValueKeyBytes, minValueQuantity, maxValueQuantity :: Integer
maxDirectPayloadBytes = 9215
maxTypeCborBytes = 64
maxValueKeyBytes = 32
minValueQuantity = -170141183460469231731687303715884105728
maxValueQuantity = 170141183460469231731687303715884105727

-- | The canonical type CBOR of the leaf types the builtins read by kind.
integerType, byteStringType, stringType, unitType, booleanType, dataType :: ByteString
integerType = "\x9f\x00\xff"
byteStringType = "\x9f\x01\xff"
stringType = "\x9f\x02\xff"
unitType = "\x9f\x03\xff"
booleanType = "\x9f\x04\xff"
dataType = "\x9f\x08\xff"

-- Kinds of Data -----------------------------------------------------------------

isKind :: Int -> Term s PData -> Term s PBool
isKind k d = pchooseData # d # at 0 # at 1 # at 2 # at 3 # at 4
  where
    at i = pconstant (i == k)

-- | Kind tests, for 'pvalueDataIsCanonical', which returns False on data of another kind.
isMap, isInt, isBytes :: Term s PData -> Term s PBool
isMap = isKind 1
isInt = isKind 3
isBytes = isKind 4

-- Types -------------------------------------------------------------------------

leaf :: Integer -> Term s PData
leaf i = pconstant (PD.Constr i [])

push :: Term s PData -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
push x xs = pconsBuiltin # x # xs

wrap :: Integer -> [Term s PData] -> Term s PData
wrap i fields = pforgetData (pconstrBuiltin # pconstant i # foldr push (pcon PNil) fields)

{- | @decode_constant_type_v1(type_cbor)@: at most 64 bytes, @9f@, the tags
of one type, @ff@. The tags are read from the last to the first onto a stack
of decoded types: a leaf pushes, a list or array tag wraps the top, a pair
tag joins the top two (the first component on top). Prefix order is a type
exactly when no tag finds the stack too short and one type is left; anything
else fails, as in Aiken.
-}
pdecodeConstantType :: Term s (PByteString :--> PData)
pdecodeConstantType = phoistAcyclic $ plam $ \cbor ->
  plet (plengthBS # cbor) $ \n ->
    pguard (n #<= pconstant maxTypeCborBytes #&& pbyteAt cbor 0 #== 0x9f #&& pbyteAt cbor (n - 1) #== 0xff) $
      ( pfix $ \self -> plam $ \i stack ->
          pif
            (i #== 0)
            (pnonEmpty stack $ \t rest -> pnoMore rest t)
            ( let next x = self # (i - 1) # x
                  unary k = pnonEmpty stack $ \e rest -> next (push (wrap k [e]) rest)
               in pcaseInt
                    (pbyteAt cbor i)
                    [ next (push (leaf 0) stack)
                    , next (push (leaf 1) stack)
                    , next (push (leaf 2) stack)
                    , next (push (leaf 3) stack)
                    , next (push (leaf 4) stack)
                    , unary 5
                    , pnonEmpty stack $ \first rest -> pnonEmpty rest $ \second rest' -> next (push (wrap 6 [first, second]) rest')
                    , perror
                    , next (push (leaf 7) stack)
                    , next (push (leaf 8) stack)
                    , next (push (leaf 9) stack)
                    , next (push (leaf 10) stack)
                    , unary 11
                    , next (push (leaf 12) stack)
                    ]
            )
      )
        # (n - 2)
        # pcon PNil

-- | @constant_type_is_known_v1(type_cbor)@: True, or the decoding fails.
pconstantTypeIsKnown :: Term s (PByteString :--> PBool)
pconstantTypeIsKnown = phoistAcyclic $ plam $ \cbor -> pevaluated (pdecodeConstantType # cbor) (pconstant True)

-- Payloads ----------------------------------------------------------------------

{- | @decode_constant_payload_v1(payload_cbor)@: at most 9,215 bytes of Plutus
Data CBOR that are the value's own serialisation.
-}
pdecodeConstantPayload :: Term s (PByteString :--> PData)
pdecodeConstantPayload = phoistAcyclic $ plam $ \cbor ->
  pguard (plengthBS # cbor #<= pconstant maxDirectPayloadBytes) $
    plet (pdecode # pconstant dataBound # cbor) $ \d ->
      pguard (pserialiseData # d #== cbor) d

-- | @value_key_follows(key, previous)@, @first@ standing for @previous == None@.
keyFollows :: Term s PData -> Term s PBool -> Term s PByteString -> Term s PBool
keyFollows key first previous =
  isBytes key
    #&& plet (pasByteStr # key) (\b -> plengthBS # b #<= pconstant maxValueKeyBytes #&& (first #|| previous #< b))

-- | @value_tokens_are_canonical(tokens, previous)@.
ptokens :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PBool :--> PByteString :--> PBool)
ptokens = phoistAcyclic $ pfix $ \self -> plam $ \entries first previous ->
  pcaseList entries (pconstant True) $ \entry rest ->
    punpair entry $ \token quantity ->
      keyFollows token first previous
        #&& isInt quantity
        #&& plet
          (pasInt # quantity)
          ( \amount ->
              pinvert (amount #== 0)
                #&& pconstant minValueQuantity #<= amount
                #&& amount #<= pconstant maxValueQuantity
                #&& self # rest # pconstant False # (pasByteStr # token)
          )

-- | @value_policies_are_canonical(policies, previous)@.
ppolicies :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PBool :--> PByteString :--> PBool)
ppolicies = phoistAcyclic $ pfix $ \self -> plam $ \entries first previous ->
  pcaseList entries (pconstant True) $ \entry rest ->
    punpair entry $ \policy tokens ->
      keyFollows policy first previous
        #&& isMap tokens
        #&& plet
          (pasMap # tokens)
          ( \inner ->
              pcaseList inner (pconstant False) (\_ _ -> pconstant True)
                #&& ptokens # inner # pconstant True # pconstant ""
                #&& self # rest # pconstant False # (pasByteStr # policy)
          )

{- | @value_data_is_canonical_v1(payload)@: a map of ascending currencies of at
most 32 bytes to non-empty maps of ascending token names of at most 32 bytes
to non-zero signed 128-bit quantities.
-}
pvalueDataIsCanonical :: Term s (PData :--> PBool)
pvalueDataIsCanonical = phoistAcyclic $ plam $ \d ->
  isMap d #&& ppolicies # (pasMap # d) # pconstant True # pconstant ""

-- | Whether every item matches.
pallItems :: Term s (PData :--> PData :--> PBool) -> Term s (PData :--> PBuiltinList PData :--> PBool)
pallItems matches = pfix $ \self -> plam $ \t xs ->
  pcaseList xs (pconstant True) $ \x rest -> matches # t # x #&& self # t # rest

{- | @payload_matches_type(constant_type, payload)@. A string payload is
valid UTF-8 or the call FAILS, as Aiken's @decode_utf8@ does; once it decodes,
@encode_utf8@ gives the bytes back (the builtin decodes strictly), so the
port does not re-encode. Items of a list or array and the components of a
pair are checked in order and the first mismatch stops the check, so a
string after it is not decoded.

A payload of the wrong kind FAILS where Aiken returns False: the reader of
the kind (@unIData@, @unBData@, @unConstrData@, @unListData@) refuses it, and
the kind test before it is left out. No caller can tell the two apart: the
Aiken function is private and each of its six callers @expect@s it.
-}
ppayloadMatchesType :: Term s (PData :--> PData :--> PBool)
ppayloadMatchesType = phoistAcyclic $ pfix $ \self -> plam $ \t payload ->
  pconstr t $ \i fs ->
    let items = pallItems self # pat 0 fs # (pasList # payload)
        bytesOf len = plengthBS # (pasByteStr # payload) #== len
     in pcaseInt
          i
          [ pevaluated (pasInt # payload) (pconstant True)
          , pevaluated (pasByteStr # payload) (pconstant True)
          , pevaluated (pdecodeUtf8 # (pasByteStr # payload)) (pconstant True)
          , pconstr payload (\tag fields -> tag #== 0 #&& pisEmpty fields)
          , pconstr payload (\tag fields -> (tag #== 0 #|| tag #== 1) #&& pisEmpty fields)
          , items
          , pconstr
                payload
                ( \tag fields ->
                    pcaseList fields (pconstant False) $ \a rest ->
                      pcaseList rest (pconstant False) $ \b more ->
                        pcaseList
                          more
                          (tag #== 0 #&& pats [0, 1] fs (\case [first, second] -> self # first # a #&& self # second # b; _ -> perror))
                          (\_ _ -> pconstant False)
                )
          , pconstant True
          , bytesOf 48
          , bytesOf 96
          , pconstant False
          , items
          , pvalueDataIsCanonical # payload
          ]

-- | A witness's type CBOR, type and payload, the payload checked against the type.
decoded :: Term s PData -> (Term s PByteString -> Term s PData -> Term s PData -> Term s r) -> Term s r
decoded witness k =
  pats [0, 1] (pconstrFields witness) $ \case
    [typeCborD, payloadCbor] ->
      plet (pasByteStr # typeCborD) $ \typeCbor ->
        plet (pdecodeConstantType # typeCbor) $ \t ->
          plet (pdecodeConstantPayload # (pasByteStr # payloadCbor)) $ \payload ->
            pguard (ppayloadMatchesType # t # payload) (k typeCbor t payload)
    _ -> perror

{- | @decode_constant_witness_v1(witness)@: the type and the payload, the
payload checked against the type, handed on.
-}
pdecodeConstantWitness :: Term s PData -> (Term s PData -> Term s PData -> Term s r) -> Term s r
pdecodeConstantWitness witness k = decoded witness (const k)

-- | @constant_type_v1(witness)@.
pconstantType :: Term s (PData :--> PData)
pconstantType = phoistAcyclic $ plam $ \w -> pdecodeConstantWitness w const

-- | @constant_payload_v1(witness)@.
pconstantPayload :: Term s (PData :--> PData)
pconstantPayload = phoistAcyclic $ plam $ \w -> pdecodeConstantWitness w (\_ payload -> payload)

-- Commitments -------------------------------------------------------------------

{- | @constant_root_v1(witness)@. The type CBOR is at most 64 bytes once
decoded and every part of the hash is computed here, so the chunk hash and
the value hash are the unchecked forms. The payload is a value the ledger's
decoder reads, so its constructor indices are below 2^64 and
'psemanticDataSummary' gives the serialised length Aiken's summary does.
-}
pconstantRoot :: Term s (PData :--> PByteString)
pconstantRoot = phoistAcyclic $ plam $ \w ->
  decoded w $ \typeCbor t payload ->
    pats [0, 1] (pconstrFields (psemanticDataSummary # payload)) $ \case
      [root, cborLength] ->
        phashConstantValueOf
          False
          (phashBlobChunk # typeCbor)
          (pasByteStr # root)
          (pasInt # cborLength)
          (psemanticMemorySize # t # payload)
      _ -> perror

{- | @semantic_constant_root_v1(type_cbor, summary, memory)@. The decoding
checks the type's length and that it is known; 'pcborUint' refuses a
negative or over-wide CBOR length or memory; the summary's own memory, which
is not hashed, is checked here.
-}
psemanticConstantRoot :: Term s (PByteString :--> PData :--> PInteger :--> PByteString)
psemanticConstantRoot = phoistAcyclic $ plam $ \typeCbor summary memory ->
  pevaluated (pdecodeConstantType # typeCbor) $
    pats [0, 1, 2] (pconstrFields summary) $ \case
      [root, cborLength, summaryMemory] ->
        pguard (0 #<= pasInt # summaryMemory) $
          phashConstantValueOf True (phashBlobChunk # typeCbor) (pasByteStr # root) (pasInt # cborLength) memory
      _ -> perror

-- Memory ------------------------------------------------------------------------

-- | @bytearray_memory_size_v1(value)@.
pbytearrayMemorySize :: Term s (PByteString :--> PInteger)
pbytearrayMemorySize = phoistAcyclic $ plam $ \b -> pbytesMemory # (plengthBS # b)

-- | @string_memory_size_v1(utf8)@: whole four-byte units.
pstringMemorySize :: Term s (PByteString :--> PInteger)
pstringMemorySize = phoistAcyclic $ plam $ \b -> pdiv # (plengthBS # b) # 4

-- | Sum a node-memory function over a list of @Data@ items.
psumWith :: Term s ((PData :--> PInteger) :--> PBuiltinList PData :--> PInteger)
psumWith = phoistAcyclic $ plam $ \f ->
  pfix $ \go -> plam $ \xs -> pcaseList xs 0 (\x rest -> f # x + go # rest)

-- | @data_memory_size_v1(value)@: four per node, and the leaf's words.
-- Map entries sum @self # k + self # v@ directly without allocating a 2-element list.
pdataMemorySize :: Term s (PData :--> PInteger)
pdataMemorySize = phoistAcyclic $ pfix $ \self -> plam $ \d ->
  4
    + pforce
      ( pchooseData
          # d
          # pdelay (psumWith # self # pconstrFields d)
          # pdelay
            ( ( pfix $ \go -> plam $ \entries ->
                  pcaseList entries 0 (\e rest -> punpair e (\k v -> self # k + self # v) + go # rest)
              )
                # (pasMap # d)
            )
          # pdelay (psumWith # self # (pasList # d))
          # pdelay (pintegerMemory # (pasInt # d))
          # pdelay (pbytesMemory # (plengthBS # (pasByteStr # d)))
      )

-- | @data_items_memory_size_v1(items)@.
pdataItemsMemory :: Term s (PBuiltinList PData :--> PInteger)
pdataItemsMemory = phoistAcyclic $ psumWith # pdataMemorySize

{- | The length of a list, by @case@ (the prelude's @plength@ goes through
@chooseList@ and an accumulator).
-}
plengthOf :: Term s (PBuiltinList a :--> PInteger)
plengthOf = phoistAcyclic $ pfix $ \self -> plam $ \xs -> pcaseList xs 0 (\_ rest -> 1 + self # rest)

{- | @semantic_memory_size_v1(constant_type, payload)@. It reads the payload
as the type says and fails where Aiken's reads fail (a payload of another
kind, a pair that is not exactly @Constr 0 [a, b]@); it does not check what
it does not read.
-}
psemanticMemorySize :: Term s (PData :--> PData :--> PInteger)
psemanticMemorySize = phoistAcyclic $ pfix $ \self -> plam $ \t payload ->
  pconstr t $ \i fs ->
    pcaseInt
      i
      [ pintegerMemory # (pasInt # payload)
      , pbytesMemory # (plengthBS # (pasByteStr # payload))
      , pstringMemorySize # (pasByteStr # payload)
      , 1
      , 1
      , plet (pat 0 fs) (\e -> (pfix $ \go -> plam $ \xs -> pcaseList xs 0 (\x rest -> self # e # x + go # rest)) # (pasList # payload))
      , pconstr payload $ \tag fields ->
          pguard (tag #== 0) $
            pnonEmpty fields $ \a rest ->
              pnonEmpty rest $ \b more ->
                pnoMore more $
                  pats [0, 1] fs $ \case
                    [first, second] -> self # first # a + self # second # b
                    _ -> perror
      , pdataMemorySize # payload
      , 18
      , 36
      , 72
      , plengthOf # (pasList # payload)
      , ( pfix $ \go -> plam $ \xs -> pcaseList xs 0 (\e rest -> punpair e (\_ tokens -> plengthOf # (pasMap # tokens)) + go # rest)
        )
          # (pasMap # payload)
      ]

-- | @constant_payload_memory_size_v1(constant_type, payload)@.
pconstantPayloadMemorySize :: Term s (PData :--> PData :--> PInteger)
pconstantPayloadMemorySize = phoistAcyclic $ plam $ \t payload ->
  pguard (ppayloadMatchesType # t # payload) (psemanticMemorySize # t # payload)

-- | @constant_memory_size_v1(witness)@.
pconstantMemorySize :: Term s (PData :--> PInteger)
pconstantMemorySize = phoistAcyclic $ plam $ \w -> pdecodeConstantWitness w (\t payload -> psemanticMemorySize # t # payload)
