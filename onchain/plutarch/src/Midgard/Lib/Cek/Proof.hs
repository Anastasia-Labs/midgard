{- | The value, BLS-expression and argument-sequence hashes of
@onchain/aiken/lib/midgard/cek-proof-v1.ak@ that the builtin kernel needs.

Each hash takes values a fraud-proof script read from a redeemer or a datum
(the @validation_trace@ and @transition_trace@ callers are not covered by C4),
so each exported function keeps every check of its Aiken function: a hash is
32 bytes, a count fits 32 bits, a tag, length or memory fits 64 bits, a
builtin tag is at most 100. 'pcborUint' fails outside @0 .. 2^64 - 1@, so it
is @cbor.serialise(expect_uint64(n))@.

'phashConstantValueOf' and 'psequenceNode' take a flag or are unchecked for
the callers here whose parts this kernel computed itself (a hash it made, a
count it incremented from zero): there the checks cannot fail. The term and
sequence hashes of "Midgard.Lib.ScriptDecode.TermStep" are the C4 forms; its
sequence hash is private there and is written again here.
-}
module Midgard.Lib.Cek.Proof (
  emptySequenceRoot,
  psequenceNode,
  phashConstantValue,
  phashConstantValueOf,
  phashLambdaValue,
  phashDelayValue,
  phashConstrValue,
  phashBuiltinValue,
  phashBlsMillerLoopValue,
  phashBlsMillerLoopExpression,
  phashBlsMultiplyExpression,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pguard)
import Midgard.Lib.NativeTx.Codec (pcborUint)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusTx.Builtins qualified as Builtins

valueDomain, sequenceDomain, blsExpressionDomain :: ByteString
valueDomain = "MidgardCekValueNodeV1"
sequenceDomain = "MidgardCekSequenceNodeV1"
blsExpressionDomain = "MidgardCekBlsExpressionV1"

-- | @empty_sequence_root_v1@.
emptySequenceRoot :: ByteString
emptySequenceRoot = Builtins.fromBuiltin (Builtins.blake2b_256 (Builtins.toBuiltin (sequenceDomain <> "\x81\x00")))

-- | @encode_definite_bytes(expect_hash(h))@. Twin of @phashItem@ in "Midgard.Lib.CekData".
phashItem :: Term s (PByteString :--> PByteString)
phashItem = phoistAcyclic $ plam $ \h -> pguard (plengthBS # h #== 32) (pconstant "\x58\x20" <> h)

-- | A hash as an item of a preimage, its length checked or not.
item :: Bool -> Term s PByteString -> Term s PByteString
item checked h = if checked then phashItem # h else pconstant "\x58\x20" <> h

-- | @cbor.serialise(expect_uint32(n))@; 'pcborUint' refuses a negative @n@. Twin of @pu32@ in "Midgard.Lib.CekData".
pu32 :: Term s (PInteger :--> PByteString)
pu32 = phoistAcyclic $ plam $ \n -> pguard (n #< 4_294_967_296) (pcborUint # n)

-- | @hash_value_preimage@: the value node hash of a preimage after its head.
valueNode :: ByteString -> Term s PByteString -> Term s PByteString
valueNode preimageHead rest = pblake2b_256 # (pconstant (valueDomain <> preimageHead) <> rest)

{- | @hash_sequence_node_v1(head, tail, length)@ of a head and tail this kernel
hashed and a length it counted from one, where its checks cannot fail. Twin
of @psequenceNode@ in "Midgard.Lib.ScriptDecode.TermStep".
-}
psequenceNode :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
psequenceNode = phoistAcyclic $ plam $ \h t len ->
  pblake2b_256 # (pconstant (sequenceDomain <> "\x84\x01\x58\x20") <> h <> pconstant "\x58\x20" <> t <> pcborUint # len)

{- | @hash_constant_value_v1(type_root, payload_root, payload_length,
semantic_root, memory)@ of a type root this kernel hashed, with the payload
root also the semantic root, as every caller passes it; @checked@ says
whether that root's length is checked. The length and memory always go
through 'pcborUint'.
-}
phashConstantValueOf :: Bool -> Term s PByteString -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString
phashConstantValueOf checked typeRoot root payloadLength memory =
  plet (item checked root) $ \rootItem ->
    valueNode "\x86\x00" (item False typeRoot <> rootItem <> pcborUint # payloadLength <> rootItem <> pcborUint # memory)

-- | @hash_constant_value_v1(type_root, payload_root, payload_length, semantic_root, memory)@.
phashConstantValue :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString :--> PInteger :--> PByteString)
phashConstantValue = phoistAcyclic $ plam $ \typeRoot payloadRoot payloadLength semanticRoot memory ->
  valueNode
    "\x86\x00"
    ( phashItem # typeRoot
        <> phashItem # payloadRoot
        <> pcborUint # payloadLength
        <> phashItem # semanticRoot
        <> pcborUint # memory
    )

-- | @hash_lambda_value_v1(body, environment)@.
phashLambdaValue :: Term s (PByteString :--> PByteString :--> PByteString)
phashLambdaValue = phoistAcyclic $ plam $ \body env -> valueNode "\x83\x01" (phashItem # body <> phashItem # env)

-- | @hash_delay_value_v1(body, environment)@.
phashDelayValue :: Term s (PByteString :--> PByteString :--> PByteString)
phashDelayValue = phoistAcyclic $ plam $ \body env -> valueNode "\x83\x02" (phashItem # body <> phashItem # env)

-- | @hash_constr_value_v1(tag, values_count, values_root)@.
phashConstrValue :: Term s (PInteger :--> PInteger :--> PByteString :--> PByteString)
phashConstrValue = phoistAcyclic $ plam $ \tag count root ->
  valueNode "\x84\x03" (pcborUint # tag <> pu32 # count <> phashItem # root)

{- | @hash_builtin_value_v1(tag, forces_remaining, arguments_count, arguments_root)@:
a tag from 0 to 100; 'pcborUint' refuses a negative one.
-}
phashBuiltinValue :: Term s (PInteger :--> PInteger :--> PInteger :--> PByteString :--> PByteString)
phashBuiltinValue = phoistAcyclic $ plam $ \tag forces count root ->
  pguard (tag #<= 100) $
    valueNode "\x85\x04" (pcborUint # tag <> pu32 # forces <> pu32 # count <> phashItem # root)

-- | @hash_bls_miller_loop_value_v1(expression_root)@.
phashBlsMillerLoopValue :: Term s (PByteString :--> PByteString)
phashBlsMillerLoopValue = phoistAcyclic $ plam $ \e -> valueNode "\x82\x05" (phashItem # e)

-- | The BLS expression node of a kind (0 Miller loop, 1 multiply) over two hashes.
expressionNode :: ByteString -> Term s (PByteString :--> PByteString :--> PByteString)
expressionNode kind = plam $ \a b -> pblake2b_256 # (pconstant (blsExpressionDomain <> kind) <> phashItem # a <> phashItem # b)

-- | @hash_bls_miller_loop_expression_v1(g1_value, g2_value)@.
phashBlsMillerLoopExpression :: Term s (PByteString :--> PByteString :--> PByteString)
phashBlsMillerLoopExpression = phoistAcyclic $ expressionNode "\x83\x00"

-- | @hash_bls_multiply_expression_v1(left, right)@.
phashBlsMultiplyExpression :: Term s (PByteString :--> PByteString :--> PByteString)
phashBlsMultiplyExpression = phoistAcyclic $ expressionNode "\x83\x01"
