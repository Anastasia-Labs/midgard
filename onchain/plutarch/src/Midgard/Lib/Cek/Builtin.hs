{- | The foundations of the builtin kernel of
@onchain/aiken/lib/midgard/cek-builtin-v1.ak@: value and argument roots,
value memory, the argument sizes a builtin is costed on, the readers of
revealed constants, and the BLS expression roots.

A value witness is the @Data@ of the Aiken @ValueWitnessV1@
(@ConstantValue(witness)@ 0, @SemanticConstantValue { type_cbor, payload,
memory }@ 1, @OpaqueValue(root)@ 2, @BlsMillerLoopValue(root)@ 3), a runtime
value that of @RuntimeValueWitnessV1@ (constant 0, semantic constant 1,
lambda 2, delay 3, constr 4, builtin 5, Miller loop 6), a BLS expression that
of @BlsExpressionWitnessV1@ (Miller loop 0, multiply 1). They come from
redeemers, so every check of the Aiken functions is kept; on @Data@ of
another shape the port reads the fields it uses by position and ignores the
rest.

The readers of a constant of one leaf type (@integer_v1@ and the like) compare
the type CBOR with that leaf's three bytes (see "Midgard.Lib.Cek.Constant")
and decode the payload once, where Aiken decodes the witness twice (in
@constant_type_v1@, then in @constant_payload_v1@). Each succeeds exactly when
Aiken's does: a @ConstantValue@ whose payload has the type; any other value
fails, a semantic constant included (Aiken's @constant_witness_v1@ refuses it).
-}
module Midgard.Lib.Cek.Builtin (
  -- * Arity helper
  exactly,

  -- * Roots
  pvalueRoot,
  pruntimeValueRoot,
  pargumentsRoot,
  pruntimeArgumentsRoot,

  -- * Sizes
  pvalueMemorySize,
  pwidthCostSize,
  pliteralCostSize,
  pbuiltinCostSizes,

  -- * Constants
  pconstantWitnessOf,
  pinteger,
  pstringBytes,
  pboolean,
  punit,
  plistPayload,

  -- * BLS expressions
  maxDirectBlsMillerLoopLeaves,
  pauthenticatedBlsExpressionRoot,
  pverifyBlsExpressionRoots,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cek.Constant (
  booleanType,
  integerType,
  pconstantMemorySize,
  pconstantRoot,
  pconstantTypeIsKnown,
  pdecodeConstantPayload,
  pdecodeConstantWitness,
  plengthOf,
  psemanticConstantRoot,
  stringType,
  unitType,
 )
import Midgard.Lib.Cek.Proof (
  emptySequenceRoot,
  phashBlsMillerLoopExpression,
  phashBlsMillerLoopValue,
  phashBlsMultiplyExpression,
  phashBuiltinValue,
  phashConstrValue,
  phashDelayValue,
  phashLambdaValue,
  psequenceNode,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pconstr, pconstrFields, pevaluated, pguard, pisEmpty, pnonEmpty, pnoMore, (#&&), (#||))
import Plutarch.Prelude hiding ((#&&), (#||))

-- Roots -------------------------------------------------------------------------

-- | A semantic constant's root: @SemanticConstantValue { type_cbor, payload, memory }@'s fields.
semanticRoot :: Term s (PBuiltinList PData) -> Term s PByteString
semanticRoot fs = pats [0, 1, 2] fs $ \case
  [typeCbor, summary, memory] -> psemanticConstantRoot # (pasByteStr # typeCbor) # summary # (pasInt # memory)
  _ -> perror

{- | @value_root_v1(value)@. The semantic arm's @constant_type_is_known_v1@ is
the one @semantic_constant_root_v1@ makes again, so it is made once.
-}
pvalueRoot :: Term s (PData :--> PByteString)
pvalueRoot = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ pconstantRoot # pat 0 fs
      , semanticRoot fs
      , plet (pasByteStr # pat 0 fs) $ \root -> pguard (plengthBS # root #== 32) root
      , phashBlsMillerLoopValue # (pasByteStr # pat 0 fs)
      ]

-- | @runtime_value_root_v1(value)@.
pruntimeValueRoot :: Term s (PData :--> PByteString)
pruntimeValueRoot = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    let bytes j = pasByteStr # pat j fs
     in pcaseInt
          i
          [ pconstantRoot # pat 0 fs
          , semanticRoot fs
          , pats [0, 1] fs (\case [b, e] -> phashLambdaValue # (pasByteStr # b) # (pasByteStr # e); _ -> perror)
          , pats [0, 1] fs (\case [b, e] -> phashDelayValue # (pasByteStr # b) # (pasByteStr # e); _ -> perror)
          , pats [0, 1, 2] fs (\case [t, n, r] -> phashConstrValue # (pasInt # t) # (pasInt # n) # (pasByteStr # r); _ -> perror)
          , pats [0, 1, 2, 3] fs (\case [t, f, n, r] -> phashBuiltinValue # (pasInt # t) # (pasInt # f) # (pasInt # n) # (pasByteStr # r); _ -> perror)
          , phashBlsMillerLoopValue # bytes 0
          ]

{- | @accumulate_arguments_v1@ from the empty sequence: the root of the
arguments, each value root hashed onto the previous root as it is reached,
and the count, handed on. Every hash it chains is one it computed and every
count is counted from one, so the sequence hash is the unchecked one.
-}
accumulate :: Term s (PData :--> PByteString) -> Term s (PBuiltinList PData :--> (PByteString :--> PInteger :--> r) :--> r)
accumulate root = plam $ \arguments k ->
  ( pfix $ \self -> plam $ \xs acc count ->
      pcaseList xs (k # acc # count) $ \x rest ->
        plet (count + 1) $ \next ->
          self # rest # (psequenceNode # (root # x) # acc # next) # next
  )
    # arguments
    # pconstant emptySequenceRoot
    # 0

-- | @arguments_root_v1(arguments)@: the root and the count.
pargumentsRoot :: Term s (PBuiltinList PData :--> (PByteString :--> PInteger :--> r) :--> r)
pargumentsRoot = phoistAcyclic $ accumulate pvalueRoot

-- | @runtime_arguments_root_v1(arguments)@: the root and the count.
pruntimeArgumentsRoot :: Term s (PBuiltinList PData :--> (PByteString :--> PInteger :--> r) :--> r)
pruntimeArgumentsRoot = phoistAcyclic $ accumulate pruntimeValueRoot

-- Sizes -------------------------------------------------------------------------

{- | @value_memory_size_v1(value)@. An opaque value fails; a semantic
constant's memory is its own field once its type is known, its summary's
root 32 bytes and its lengths and memories at least 0.
-}
pvalueMemorySize :: Term s (PData :--> PInteger)
pvalueMemorySize = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ pconstantMemorySize # pat 0 fs
      , pats [0, 1, 2] fs $ \case
          [typeCbor, summary, memoryD] ->
            plet (pasInt # memoryD) $ \memory ->
              pguard
                ( pconstantTypeIsKnown # (pasByteStr # typeCbor)
                    #&& pats [0, 1, 2] (pconstrFields summary) (\case
                      [root, cborLength, summaryMemory] ->
                        plengthBS # (pasByteStr # root) #== 32
                          #&& 0 #<= pasInt # cborLength
                          #&& 0 #<= pasInt # summaryMemory
                      _ -> perror)
                    #&& 0 #<= memory
                )
                memory
          _ -> perror
      , perror
      , pguard (plengthBS # (pasByteStr # pat 0 fs) #== 32) 72
      ]

-- | @width_cost_size_v1(width)@: the words of a width, 0 for none.
pwidthCostSize :: Term s (PInteger :--> PInteger)
pwidthCostSize = phoistAcyclic $ plam $ \width -> pif (width #<= 0) 0 (pdiv # (width - 1) # 8 + 1)

-- | @literal_cost_size_v1(literal)@: the magnitude, at most @2^63 - 1@.
pliteralCostSize :: Term s (PInteger :--> PInteger)
pliteralCostSize = phoistAcyclic $ plam $ \literal ->
  plet (pif (literal #< 0) (negate literal) literal) $ \magnitude ->
    pif (9223372036854775807 #< magnitude) 9223372036854775807 magnitude

ints :: [Term s PInteger] -> Term s (PBuiltinList PInteger)
ints = foldr (\x xs -> pconsBuiltin # x # xs) (pcon PNil)

-- | The arguments, exactly @n@ of them, handed on.
exactly :: Int -> Term s (PBuiltinList a) -> ([Term s a] -> Term s r) -> Term s r
exactly n xs k = go n xs []
  where
    go 0 rest acc = pnoMore rest (k (reverse acc))
    go j list acc = pnonEmpty list $ \x rest -> go (j - 1) rest (x : acc)

{- | @builtin_cost_sizes_v1(tag, arguments)@: the sizes the cost of builtin
@tag@ (0 to 86) is taken over. The special tags check the arity and read the
arguments their sizes need; every other tag sizes each argument by its
memory. The condition of @ifThenElse@ (26) is read for its check: Aiken binds
it and tests it in an @expect@. The unit of @chooseUnit@ (27) is read too.
-}
pbuiltinCostSizes :: Term s (PInteger :--> PBuiltinList PData :--> PBuiltinList PInteger)
pbuiltinCostSizes = phoistAcyclic $ plam $ \tag arguments ->
  let mem v = pvalueMemorySize # v
      special = \case
        26 -> exactly 3 arguments $ \case
          (condition : _) -> pevaluated (pboolean # condition) (ints [1, 1, 1])
          _ -> perror
        27 -> exactly 2 arguments $ \case
          (u : _) -> pevaluated (punit # u) (ints [1, 1])
          _ -> perror
        28 -> exactly 2 arguments $ \case
          (message : _) -> ints [plengthBS # (pstringBytes # message), 1]
          _ -> perror
        31 -> exactly 3 arguments $ \case
          (source : _) -> ints [mem source, 1, 1]
          _ -> perror
        36 -> exactly 6 arguments $ \case
          (source : _) -> ints [mem source, 1, 1, 1, 1, 1]
          _ -> perror
        73 -> exactly 3 arguments $ \case
          [endianness, width, input] -> ints [mem endianness, pwidthCostSize # (pinteger # width), mem input]
          _ -> perror
        80 -> exactly 3 arguments $ \case
          [source, indices, value] -> ints [mem source, plistPayload # indices # plam (\_ items -> plengthOf # items), mem value]
          _ -> perror
        81 -> exactly 2 arguments $ \case
          [count, byte] -> ints [pwidthCostSize # (pinteger # count), mem byte]
          _ -> perror
        _ -> exactly 2 arguments $ \case
          [source, amount] -> ints [mem source, pliteralCostSize # (pinteger # amount)]
          _ -> perror
      standard = (pfix $ \self -> plam $ \xs -> pcaseList xs (pcon PNil) (\x rest -> pconsBuiltin # mem x # (self # rest))) # arguments
      dispatch = foldr (\t rest -> pif (tag #== pconstant t) (special t) rest) standard
   in pif (tag #== 82 #|| tag #== 83) (special 82) (dispatch [26, 27, 28, 31, 36, 73, 80, 81])

-- Constants ---------------------------------------------------------------------

-- | @constant_witness_v1(value)@: the witness of a @ConstantValue@; any other value fails.
pconstantWitnessOf :: Term s (PData :--> PData)
pconstantWitnessOf = phoistAcyclic $ plam $ \value -> pconstr value $ \i fs -> pguard (i #== 0) (pat 0 fs)

{- | The payload of a @ConstantValue@ whose type CBOR is @leafType@. Its kind
is not tested: the reader the continuation applies (@unIData@, @unBData@,
@unConstrData@) refuses another kind, where Aiken's check fails the same call.
-}
leafPayload :: ByteString -> Term s PData -> (Term s PData -> Term s r) -> Term s r
leafPayload leafType value k =
  pats [0, 1] (pconstrFields (pconstantWitnessOf # value)) $ \case
    [typeCbor, payloadCbor] ->
      pguard (pasByteStr # typeCbor #== pconstant leafType) $
        plet (pdecodeConstantPayload # (pasByteStr # payloadCbor)) $ \payload ->
          k payload
    _ -> perror

-- | @integer_v1(value)@.
pinteger :: Term s (PData :--> PInteger)
pinteger = phoistAcyclic $ plam $ \value -> leafPayload integerType value (pasInt #)

-- | @string_bytes_v1(value)@: valid UTF-8, or the call fails.
pstringBytes :: Term s (PData :--> PByteString)
pstringBytes = phoistAcyclic $ plam $ \value ->
  leafPayload stringType value $ \payload ->
    plet (pasByteStr # payload) $ \b -> pevaluated (pdecodeUtf8 # b) b

-- | @boolean_v1(value)@.
pboolean :: Term s (PData :--> PBool)
pboolean = phoistAcyclic $ plam $ \value ->
  leafPayload booleanType value $ \payload ->
    pconstr payload $ \tag fields -> pguard ((tag #== 0 #|| tag #== 1) #&& pisEmpty fields) (tag #== 1)

-- | @unit_v1(value)@: unit, or the call fails.
punit :: Term s (PData :--> PUnit)
punit = phoistAcyclic $ plam $ \value ->
  leafPayload unitType value $ \payload ->
    pconstr payload $ \tag fields -> pguard (tag #== 0 #&& pisEmpty fields) (pconstant ())

-- | @list_payload_v1(value)@: the element type and the items, handed on.
plistPayload :: Term s (PData :--> (PData :--> PBuiltinList PData :--> r) :--> r)
plistPayload = phoistAcyclic $ plam $ \value k ->
  pdecodeConstantWitness (pconstantWitnessOf # value) $ \t payload ->
    pconstr t $ \i fs -> pguard (i #== 5) (k # pat 0 fs # (pasList # payload))

-- BLS expressions -----------------------------------------------------------------

-- | @max_direct_bls_miller_loop_leaves@.
maxDirectBlsMillerLoopLeaves :: Integer
maxDirectBlsMillerLoopLeaves = 10

-- | @authenticated_bls_expression_root(expression)@.
pauthenticatedBlsExpressionRoot :: Term s (PData :--> PByteString)
pauthenticatedBlsExpressionRoot = phoistAcyclic $ pfix $ \self -> plam $ \expression ->
  pconstr expression $ \i fs ->
    pats [0, 1] fs $ \case
      [a, b] ->
        pcaseInt
          i
          [ phashBlsMillerLoopExpression # (pconstantRoot # a) # (pconstantRoot # b)
          , phashBlsMultiplyExpression # (self # a) # (self # b)
          ]
      _ -> perror

-- | @bls_expression_metrics_v1(expression)@: the leaves and the depth, handed on.
pmetrics :: Term s (PData :--> (PInteger :--> PInteger :--> r) :--> r)
pmetrics = phoistAcyclic $ pfix $ \self -> plam $ \expression k ->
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

{- | @verify_bls_expression_roots(left, right, left_root, right_root)@: at most
ten leaves on both sides, each side at most ten deep, and the roots. Both
expressions' metrics are computed before the conjunction, as Aiken binds them.
-}
pverifyBlsExpressionRoots :: Term s (PData :--> PData :--> PByteString :--> PByteString :--> PBool)
pverifyBlsExpressionRoots = phoistAcyclic $ plam $ \left right leftRoot rightRoot ->
  pmetrics # left # plam (\leftLeaves leftDepth ->
    pmetrics # right # plam (\rightLeaves rightDepth ->
      leftLeaves + rightLeaves #<= pconstant maxDirectBlsMillerLoopLeaves
        #&& leftDepth #<= pconstant maxDirectBlsMillerLoopLeaves
        #&& rightDepth #<= pconstant maxDirectBlsMillerLoopLeaves
        #&& pauthenticatedBlsExpressionRoot # left #== leftRoot
        #&& pauthenticatedBlsExpressionRoot # right #== rightRoot))
