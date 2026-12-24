{- | The remaining live commitments of @onchain/aiken/lib/midgard/cek-proof-v1.ak@
for the CEK machine (K146, completing 100% of @cek-proof-v1.ak@ together with
"Midgard.Lib.Cek.Proof" and 'Midgard.Lib.Cek.Builtin.Scalar.pproofBoundedBlobRoot'):

* constants: @max_blob_chunk_bytes@, @max_bounded_blob_bytes@, @max_builtin_tag@,
  @empty_environment_root_v1@, @empty_continuation_root_v1@, plus the precomputed
  @errorTermRoot@ (@hash_error_term_v1()@);
* term hashes: @hash_variable_term_v1@, @hash_delay_term_v1@,
  @hash_lambda_term_v1@, @hash_application_term_v1@, @hash_constant_term_v1@,
  @hash_context_constant_term_v1@, @hash_force_term_v1@, @hash_error_term_v1@,
  @hash_builtin_term_v1@, @hash_constr_term_v1@, @hash_case_term_v1@;
* checked sequence and environment hashes: @hash_sequence_node_v1@,
  @hash_environment_node_v1@;
* continuation hashes: @hash_force_continuation_v1@,
  @hash_apply_argument_continuation_v1@, @hash_apply_function_continuation_v1@,
  @hash_constr_continuation_v1@, @hash_case_continuation_v1@,
  @hash_apply_value_continuation_v1@, @hash_case_select_continuation_v1@,
  @hash_case_apply_continuation_v1@;
* checked blob-branch and machine-state hashes: @hash_blob_branch_v1@,
  @hash_machine_state_v1@.

Each exported function takes values a fraud-proof script read from a redeemer or
datum and keeps every check of its Aiken function: hashes are 32 bytes, 32-bit
counts fit @0 .. 2^32 - 1@, 64-bit tags/lengths/costs fit @0 .. 2^64 - 1@,
sequence and environment lengths are strictly positive, builtin tags are in
@0 .. 100@, and machine modes are in @0 .. 8@.

Domain prefixes for terms and continuations are shared through hoisted helpers
('ptermHash', 'pcontHash') so multi-hash callers such as
"Midgard.Lib.Cek.Machine.Core" carry each domain tag once.
-}
module Midgard.Lib.Cek.Proof.Machine (
  -- * Constants
  maxBlobChunkBytes,
  maxBoundedBlobBytes,
  maxBuiltinTag,
  emptyEnvironmentRoot,
  emptyContinuationRoot,
  errorTermRoot,

  -- * Checked item helpers
  phashItem,
  pu32,

  -- * Term hashes
  phashVariableTerm,
  phashDelayTerm,
  phashLambdaTerm,
  phashApplicationTerm,
  phashConstantTerm,
  phashContextConstantTerm,
  phashForceTerm,
  phashErrorTerm,
  phashBuiltinTerm,
  phashConstrTerm,
  phashCaseTerm,

  -- * Checked sequence and environment hashes
  phashSequenceNode,
  phashEnvironmentNode,

  -- * Continuation hashes
  phashForceContinuation,
  phashApplyArgumentContinuation,
  phashApplyFunctionContinuation,
  phashConstrContinuation,
  phashCaseContinuation,
  phashApplyValueContinuation,
  phashCaseSelectContinuation,
  phashCaseApplyContinuation,

  -- * Blob-branch and machine-state hashes
  phashBlobBranchChecked,
  phashMachineState,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cek.Builtin.Scalar (maxBoundedBlobBytes)
import Midgard.Lib.Data (pconsByte, pguard, (#&&))
import Midgard.Lib.NativeTx.Codec (pcborUint)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusTx.Builtins qualified as Builtins

-- Domains and constants ---------------------------------------------------------

termDomain, sequenceDomain, environmentDomain, continuationDomain, blobBranchDomain, machineStateDomain :: ByteString
termDomain = "MidgardCekTermNodeV1"
sequenceDomain = "MidgardCekSequenceNodeV1"
environmentDomain = "MidgardCekEnvironmentNodeV1"
continuationDomain = "MidgardCekContinuationNodeV1"
blobBranchDomain = "MidgardCekBlobBranchV1"
machineStateDomain = "MidgardCekMachineStateV1"

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | @max_blob_chunk_bytes@ (4,095).
maxBlobChunkBytes :: Integer
maxBlobChunkBytes = 4095

-- | @max_builtin_tag@ (100, Cardano PV 11 builtins @0..100@).
maxBuiltinTag :: Integer
maxBuiltinTag = 100

-- | @empty_environment_root_v1@.
emptyEnvironmentRoot :: ByteString
emptyEnvironmentRoot = blake (environmentDomain <> "\x81\x00")

-- | @empty_continuation_root_v1@.
emptyContinuationRoot :: ByteString
emptyContinuationRoot = blake (continuationDomain <> "\x81\x00")

-- | @hash_error_term_v1()@, precomputed at compile time.
errorTermRoot :: ByteString
errorTermRoot = blake (termDomain <> "\x81\x06")

-- Checked item helpers ----------------------------------------------------------

-- | @encode_definite_bytes(expect_hash(h))@.
phashItem :: Term s (PByteString :--> PByteString)
phashItem = phoistAcyclic $ plam $ \h -> pguard (plengthBS # h #== 32) (pconstant "\x58\x20" <> h)

-- | @cbor.serialise(expect_uint32(n))@; 'pcborUint' refuses negative @n@.
pu32 :: Term s (PInteger :--> PByteString)
pu32 = phoistAcyclic $ plam $ \n -> pguard (n #< 4_294_967_296) (pcborUint # n)

-- | Shared term-node domain hash.
ptermHash :: Term s (PByteString :--> PByteString)
ptermHash = phoistAcyclic $ plam $ \preimage -> pblake2b_256 # (pconstant termDomain <> preimage)

-- | Shared continuation-node domain hash.
pcontHash :: Term s (PByteString :--> PByteString)
pcontHash = phoistAcyclic $ plam $ \body -> pblake2b_256 # (pconstant continuationDomain <> body)

-- | One-hash term node @[\x82, tag, hash]@ with checked 32-byte hash.
termHash1 :: ByteString -> Term s (PByteString :--> PByteString)
termHash1 header = plam $ \h -> ptermHash # (pconstant header <> phashItem # h)

-- | Two-hash continuation node @[\x84, 1, tag, a, b]@ with checked 32-byte hashes.
contHash2 :: ByteString -> Term s (PByteString :--> PByteString :--> PByteString)
contHash2 header = plam $ \a b -> pcontHash # (pconstant header <> phashItem # a <> phashItem # b)

-- Term hashes -------------------------------------------------------------------

-- | @hash_variable_term_v1(index)@: de Bruijn index in @0 .. 2^64 - 1@.
phashVariableTerm :: Term s (PInteger :--> PByteString)
phashVariableTerm = phoistAcyclic $ plam $ \idx ->
  pblake2b_256
    # ( pconstant (termDomain <> "\x82\x00")
          <> pif
            (idx #< 24)
            (pconsByte # idx # pconstant "")
            (pguard (idx #< 18_446_744_073_709_551_616) (pserialiseData # pI idx))
      )

-- | @hash_delay_term_v1(body)@.
phashDelayTerm :: Term s (PByteString :--> PByteString)
phashDelayTerm = phoistAcyclic $ termHash1 "\x82\x01"

-- | @hash_lambda_term_v1(body)@.
phashLambdaTerm :: Term s (PByteString :--> PByteString)
phashLambdaTerm = phoistAcyclic $ termHash1 "\x82\x02"

-- | @hash_application_term_v1(function, argument)@.
phashApplicationTerm :: Term s (PByteString :--> PByteString :--> PByteString)
phashApplicationTerm = phoistAcyclic $ plam $ \fn arg ->
  ptermHash # (pconstant "\x83\x03" <> phashItem # fn <> phashItem # arg)

-- | @hash_constant_term_v1(value)@.
phashConstantTerm :: Term s (PByteString :--> PByteString)
phashConstantTerm = phoistAcyclic $ termHash1 "\x82\x04"

-- | @hash_context_constant_term_v1(value)@ (runtime-only tag 10).
phashContextConstantTerm :: Term s (PByteString :--> PByteString)
phashContextConstantTerm = phoistAcyclic $ termHash1 "\x82\x0a"

-- | @hash_force_term_v1(term)@.
phashForceTerm :: Term s (PByteString :--> PByteString)
phashForceTerm = phoistAcyclic $ termHash1 "\x82\x05"

-- | @hash_error_term_v1()@.
phashErrorTerm :: Term s PByteString
phashErrorTerm = pconstant errorTermRoot

-- | @hash_builtin_term_v1(tag)@ for tags @0 .. 100@.
phashBuiltinTerm :: Term s (PInteger :--> PByteString)
phashBuiltinTerm = phoistAcyclic $ plam $ \tag ->
  pguard (tag #<= pconstant maxBuiltinTag) $
    pblake2b_256
      # ( pif
            (tag #< 24)
            (pconstant (termDomain <> "\x82\x07") <> pconsByte # tag # pconstant "")
            (pconstant (termDomain <> "\x82\x07\x18") <> pconsByte # tag # pconstant "")
        )

-- | @hash_constr_term_v1(tag, terms_count, terms_root)@.
phashConstrTerm :: Term s (PInteger :--> PInteger :--> PByteString :--> PByteString)
phashConstrTerm = phoistAcyclic $ plam $ \tag termsCount termsRoot ->
  ptermHash # (pconstant "\x84\x08" <> pcborUint # tag <> pu32 # termsCount <> phashItem # termsRoot)

-- | @hash_case_term_v1(scrutinee, branches_count, branches_root)@.
phashCaseTerm :: Term s (PByteString :--> PInteger :--> PByteString :--> PByteString)
phashCaseTerm = phoistAcyclic $ plam $ \scrutinee branchesCount branchesRoot ->
  ptermHash # (pconstant "\x84\x09" <> phashItem # scrutinee <> pu32 # branchesCount <> phashItem # branchesRoot)

-- Checked sequence and environment hashes ---------------------------------------

-- | @hash_sequence_node_v1(head, tail, length)@ with @length > 0@ and 32-byte hash checks.
phashSequenceNode :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
phashSequenceNode = phoistAcyclic $ plam $ \h t len ->
  pguard (0 #< len) $
    pblake2b_256 # (pconstant (sequenceDomain <> "\x84\x01") <> phashItem # h <> phashItem # t <> pu32 # len)

-- | @hash_environment_node_v1(value, tail, length)@ with @length > 0@ and 32-byte hash checks.
phashEnvironmentNode :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
phashEnvironmentNode = phoistAcyclic $ plam $ \v t len ->
  pguard (0 #< len) $
    pblake2b_256 # (pconstant (environmentDomain <> "\x84\x01") <> phashItem # v <> phashItem # t <> pu32 # len)

-- Continuation hashes -----------------------------------------------------------

-- | @hash_force_continuation_v1(tail)@.
phashForceContinuation :: Term s (PByteString :--> PByteString)
phashForceContinuation = phoistAcyclic $ plam $ \t ->
  pcontHash # (pconstant "\x83\x01\x00" <> phashItem # t)

-- | @hash_apply_argument_continuation_v1(argument, environment, tail)@.
phashApplyArgumentContinuation :: Term s (PByteString :--> PByteString :--> PByteString :--> PByteString)
phashApplyArgumentContinuation = phoistAcyclic $ plam $ \arg env t ->
  pcontHash # (pconstant "\x85\x01\x01" <> phashItem # arg <> phashItem # env <> phashItem # t)

-- | @hash_apply_function_continuation_v1(function_value, tail)@.
phashApplyFunctionContinuation :: Term s (PByteString :--> PByteString :--> PByteString)
phashApplyFunctionContinuation = phoistAcyclic $ contHash2 "\x84\x01\x02"

-- | @hash_constr_continuation_v1(tag, rem_count, rem_root, val_count, val_root, env, tail)@.
phashConstrContinuation ::
  Term
    s
    ( PInteger
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PByteString
    )
phashConstrContinuation = phoistAcyclic $ plam $ \tag remCount remRoot valCount valRoot env t ->
  pcontHash
    # ( pconstant "\x89\x01\x03"
          <> pcborUint # tag
          <> pu32 # remCount
          <> phashItem # remRoot
          <> pu32 # valCount
          <> phashItem # valRoot
          <> phashItem # env
          <> phashItem # t
      )

-- | @hash_case_continuation_v1(branches_count, branches_root, environment, tail)@.
phashCaseContinuation :: Term s (PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString)
phashCaseContinuation = phoistAcyclic $ plam $ \branchesCount branchesRoot env t ->
  pcontHash # (pconstant "\x86\x01\x04" <> pu32 # branchesCount <> phashItem # branchesRoot <> phashItem # env <> phashItem # t)

-- | @hash_apply_value_continuation_v1(value, tail)@.
phashApplyValueContinuation :: Term s (PByteString :--> PByteString :--> PByteString)
phashApplyValueContinuation = phoistAcyclic $ contHash2 "\x84\x01\x05"

-- | @hash_case_select_continuation_v1(environment, tail, values_count)@.
phashCaseSelectContinuation :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
phashCaseSelectContinuation = phoistAcyclic $ plam $ \env t valuesCount ->
  pcontHash # (pconstant "\x85\x01\x06" <> phashItem # env <> phashItem # t <> pu32 # valuesCount)

-- | @hash_case_apply_continuation_v1(environment, built_continuation)@.
phashCaseApplyContinuation :: Term s (PByteString :--> PByteString :--> PByteString)
phashCaseApplyContinuation = phoistAcyclic $ contHash2 "\x84\x01\x07"

-- Blob-branch and machine-state hashes ------------------------------------------

-- | @hash_blob_branch_v1(left, right, byte_length)@ with 32-byte hash and @uint64@ checks.
phashBlobBranchChecked :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
phashBlobBranchChecked = phoistAcyclic $ plam $ \l r byteLen ->
  pblake2b_256 # (pconstant (blobBranchDomain <> "\x83") <> phashItem # l <> phashItem # r <> pcborUint # byteLen)

-- | @hash_machine_state_v1(mode, exec_index, focus, env, cont, aux, cpu, mem)@.
phashMachineState ::
  Term
    s
    ( PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PByteString
    )
phashMachineState = phoistAcyclic $ plam $ \mode execIdx focus env cont aux cpu mem ->
  pguard (0 #<= mode #&& mode #<= 8) $
    pblake2b_256
      # ( pconstant (machineStateDomain <> "\x89\x01")
            <> pconsByte
              # mode
              # ( pu32 # execIdx
                    <> phashItem # focus
                    <> phashItem # env
                    <> phashItem # cont
                    <> pcborUint # aux
                    <> pcborUint # cpu
                    <> pcborUint # mem
                )
        )
