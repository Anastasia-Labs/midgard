{- | Validation-trace entry phase verifiers and validators (P083 + P084): ports

* @onchain/aiken/lib/midgard/validation-machine/canonical-decode.ak@ (lines
  548-609 — 'pverifyCompactBinding'; the remaining 455 lines of canonical-decode
  field scanning belong to @K085-vm-decode@);
* @onchain/aiken/lib/midgard/validation-machine/static-rules.ak@ (100% —
  'pverifyStaticRules');
* @onchain/aiken/lib/midgard/validation-machine/one-step.ak@ (lines 127-145 —
  compact-binding and static-ledger-rules semantic entries);
* All 4 validators:
  - @fraud_proofs/validation_trace/compact_binding_v1.main@ ('compactBindingValidator')
  - @fraud_proofs/validation_trace/compact_binding_semantic_v1.main@ ('compactBindingSemanticValidator')
  - @fraud_proofs/validation_trace/static_ledger_rules_v1.main@ ('staticLedgerRulesValidator')
  - @fraud_proofs/validation_trace/static_ledger_rules_semantic_v1.main@ ('staticLedgerRulesSemanticValidator')

Canonical witness parsing note: Aiken's @verify_compact_binding@ and
@verify_static_rules@ decode @witness.work_witness_cbor@ via
@cbor_deserialise.expect_deserialise_envelope@ and immediately require
@witness.work_witness_cbor == encode_{compact_binding,static_rules}_witness(...)@.
Because @encode_*_witness@ is injective over canonical definite-length CBOR byte
strings, 'pverifyCompactBinding' and 'pverifyStaticRules' parse the canonical
witness directly via 'pcanonicalDefiniteBytesAt' and reuse the authenticated
byte slices directly for @tx_proof_commitment_v1@ and the successor work
witness. This matches Aiken's accept/reject set across every possible byte
string (both fail and @False@ reject the validator) without linking
@cbor_deserialise@ into @compact_binding_semantic_v1@ or re-encoding the witness.

All 4 validators route through 'prepareSelectedValidator' /
'semanticWinningValidator' ("Midgard.FaultProof.ValidationTrace.Resolution"),
enforcing D2 same-name sibling-thread uniqueness via 'pthreadInput'.
-}
module Midgard.FaultProof.ValidationMachine.Entry (
  -- * Semantic step verifiers
  pverifyCompactBinding,
  pverifyStaticRules,

  -- * Validators (P083 + P084)
  compactBindingValidator,
  compactBindingSemanticValidator,
  staticLedgerRulesValidator,
  staticLedgerRulesSemanticValidator,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.Shared (
  ValidationContext (..),
  emptyResolutionScheduleHash,
  pcanonicalDefiniteBytesAt,
  pdecodeValidationContext,
  prejectedSuccessorIsExact,
  reasonFeeBelowMinimum,
  reasonNetworkIdMismatch,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashValidationContext,
  phashWorkWitness,
  phaseCompactBinding,
  phaseInputSets,
  phaseStaticLedgerRules,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (
  prepareSelectedValidator,
  semanticWinningActionValidator,
 )
import Midgard.Lib.Data (
  pats,
  pcaseInt,
  pconsByte,
  pconstrFields,
  pfieldsN,
  pguard,
  (#&&),
  (#/=),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (
  pdecodeNativeTxFieldPreimageLengthsV1,
  pledgerTxSizeV1,
  pminFeeLovelaceV1,
  pverifyTxProofSourceV1,
 )
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants -------------------------------------------------------------------

nativeProofPrefix :: ByteString
nativeProofPrefix = "MidgardNativeTxProofSourceV1\x01\x83"

forcedProofPrefix :: ByteString
forcedProofPrefix = "MidgardForcedTxProofSourceV1\x01\x83"

-- | Trailing 7 constant fields of @encode_input_sets_scan_witness@ emitted by
-- @verify_static_rules@: @spend_seen=0, reference_seen=0, last_key="",
-- last_field=-1, last_item=-1, cached_other_head="", empty_resolution_schedule_hash()@.
inputSetsInitialSuffix :: ByteString
inputSetsInitialSuffix = "\x00\x00\x40\x20\x20\x40\x58\x20" <> emptyResolutionScheduleHash

-- Semantic step verifiers -----------------------------------------------------

{- | @validation_machine/canonical_decode.verify_compact_binding@ (lines 548-609).
Parses @work_witness_cbor@ directly as @0x86@ followed by six canonical
definite-length CBOR byte strings exhausting the input, and reuses the slice
@[compactOff .. ctxOff)@ for @tx_proof_commitment_v1@ and @[compactOff .. len)@
for @encode_static_rules_witness@.
-}
pverifyCompactBinding :: Term s (PData :--> PData :--> PBool)
pverifyCompactBinding = phoistAcyclic $ plam $ \pre witness ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessCborD, claimedSuccD] -> \_ ->
      plet (pasByteStr # workWitnessCborD) $ \w ->
        pguard (pbyteAt w 0 #== 0x86) $
          pmatch (pcanonicalDefiniteBytesAt # w # 1) $ \(PPair o1 txId) ->
            pmatch (pcanonicalDefiniteBytesAt # w # o1) $ \(PPair o2 commitment) ->
              pmatch (pcanonicalDefiniteBytesAt # w # o2) $ \(PPair o3 compact) ->
                pmatch (pcanonicalDefiniteBytesAt # w # o3) $ \(PPair o4 witnessSet) ->
                  pmatch (pcanonicalDefiniteBytesAt # w # o4) $ \(PPair o5 lengths) ->
                    pmatch (pcanonicalDefiniteBytesAt # w # o5) $ \(PPair o6 ctxCbor) ->
                      plet (plengthBS # w) $ \wLen ->
                        pguard (o6 #== wLen) $
                          pats [2, 3, 4, 5, 8] (pconstrFields pre) $ \case
                            [preTxIdD, preTxCommD, preCtxHashD, preSrcKindD, prePcD] ->
                              plet (pconstrTag preSrcKindD) $ \srcKind ->
                                pverifyTxProofSourceV1 srcKind txId compact witnessSet lengths $ \_ _ ->
                                  txId #== pasByteStr # preTxIdD
                                    #&& commitment #== pasByteStr # preTxCommD
                                    #&& commitment
                                      #== pblake2b_256
                                        # ( pcaseInt srcKind [pconstant nativeProofPrefix, pconstant forcedProofPrefix]
                                              <> (psliceBS # o2 # (o5 - o2) # w)
                                          )
                                    #&& phashValidationContext ctxCbor #== pasByteStr # preCtxHashD
                                    #&& pats
                                      [7, 9]
                                      (pconstrFields claimedSuccD)
                                      ( \case
                                          [postPhaseD, postWorkRootD] ->
                                            pconstrTag postPhaseD #== pconstant phaseStaticLedgerRules
                                              #&& pasByteStr # postWorkRootD
                                                #== phashWorkWitness
                                                  # pconstant phaseStaticLedgerRules
                                                  # (pasInt # prePcD + 1)
                                                  # (pconsByte # 0x84 # (psliceBS # o2 # (wLen - o2) # w))
                                          _ -> perror
                                      )
                            _ -> perror
    _ -> \_ -> error "pfieldsN 2 binds two fields"

{- | @validation_machine/static_rules.verify_static_rules@ (100% of
@static-rules.ak@). Parses @work_witness_cbor@ directly as @0x84@ followed by
four canonical definite-length CBOR byte strings exhausting the input, decodes
@context_cbor@ via 'pdecodeValidationContext' (full Plutus Data CBOR parity),
and checks @NetworkIdMismatch@ before @FeeBelowMinimum@ before advancing to
@InputSets@.
-}
pverifyStaticRules :: Term s (PData :--> PData :--> PBool)
pverifyStaticRules = phoistAcyclic $ plam $ \pre witness ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessCborD, claimedSuccD] -> \_ ->
      plet (pasByteStr # workWitnessCborD) $ \w ->
        pguard (pbyteAt w 0 #== 0x84) $
          pmatch (pcanonicalDefiniteBytesAt # w # 1) $ \(PPair o1 compact) ->
            pmatch (pcanonicalDefiniteBytesAt # w # o1) $ \(PPair o2 witnessSet) ->
              pmatch (pcanonicalDefiniteBytesAt # w # o2) $ \(PPair o3 lengths) ->
                pmatch (pcanonicalDefiniteBytesAt # w # o3) $ \(PPair o4 ctxCbor) ->
                  plet (plengthBS # w) $ \wLen ->
                    pguard (o4 #== wLen) $
                      pats [2, 3, 4, 5, 8] (pconstrFields pre) $ \case
                        [preTxIdD, preTxCommD, preCtxHashD, preSrcKindD, prePcD] ->
                          plet (pconstrTag preSrcKindD) $ \srcKind ->
                            pverifyTxProofSourceV1 srcKind (pasByteStr # preTxIdD) compact witnessSet lengths $ \view _ ->
                              pdecodeNativeTxFieldPreimageLengthsV1 lengths $ \fieldLengths ->
                                pdecodeValidationContext ctxCbor $ \ctx ->
                                  pblake2b_256
                                    # ( pcaseInt srcKind [pconstant nativeProofPrefix, pconstant forcedProofPrefix]
                                          <> (psliceBS # 1 # (o3 - 1) # w)
                                      )
                                    #== pasByteStr # preTxCommD
                                    #&& phashValidationContext ctxCbor #== pasByteStr # preCtxHashD
                                    #&& plet
                                      view.body.networkId
                                      ( \netId ->
                                          pif
                                            (netId #/= 255 #&& netId #/= ctx.vcExpectedNetworkId)
                                            (prejectedSuccessorIsExact # pre # claimedSuccD # pconstant (Constr reasonNetworkIdMismatch []))
                                            ( plet view.body.fee $ \fee ->
                                                let boundBody = view.body {networkId = netId, fee = fee}
                                                 in pif
                                                      (fee #< pminFeeLovelaceV1 ctx.vcMinFeeA ctx.vcMinFeeB (pledgerTxSizeV1 boundBody fieldLengths))
                                                      (prejectedSuccessorIsExact # pre # claimedSuccD # pconstant (Constr reasonFeeBelowMinimum []))
                                                      ( pats [7, 9] (pconstrFields claimedSuccD) $ \case
                                                          [postPhaseD, postWorkRootD] ->
                                                            pconstrTag postPhaseD #== pconstant phaseInputSets
                                                              #&& plet
                                                                ( pconsByte
                                                                    # 0x8d
                                                                    # ( (psliceBS # 1 # (wLen - 1) # w)
                                                                          <> ( pconsByte
                                                                                 # pif (view.body.spendInputsHash #== pconstant emptyFieldCommitment) 0x00 0x20
                                                                                 # ( pconsByte
                                                                                       # pif (view.body.referenceInputsHash #== pconstant emptyFieldCommitment) 0x00 0x20
                                                                                       # pconstant inputSetsInitialSuffix
                                                                                   )
                                                                             )
                                                                      )
                                                                )
                                                                ( \inputSetsWitness ->
                                                                    pasByteStr # postWorkRootD
                                                                      #== phashWorkWitness # pconstant phaseInputSets # (pasInt # prePcD + 1) # inputSetsWitness
                                                                )
                                                          _ -> perror
                                                      )
                                            )
                                      )
                        _ -> perror
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Validators (P083 + P084) ----------------------------------------------------

{- | Shared builder for @NoAuxiliaryWitness@ semantic winning validators
(@compact_binding_semantic_v1.main@ and @static_ledger_rules_semantic_v1.main@).
Parameters in blueprint order: @award_script_hash@, @computation_thread_policy_id@.
-}
noAuxSemanticValidator ::
  Env ->
  Integer ->
  (forall s. Term s (PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
noAuxSemanticValidator env expectedPhase verifyFn =
  semanticWinningActionValidator env expectedPhase $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> verifyFn # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | @fraud_proofs/validation_trace/compact_binding_v1.main@.
Parameters: @semantic_resolver_script_hashes@, @computation_thread_policy_id@.
-}
compactBindingValidator :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
compactBindingValidator env = prepareSelectedValidator env phaseCompactBinding

{- | @fraud_proofs/validation_trace/compact_binding_semantic_v1.main@.
Parameters: @award_script_hash@, @computation_thread_policy_id@.
-}
compactBindingSemanticValidator :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
compactBindingSemanticValidator env = noAuxSemanticValidator env phaseCompactBinding pverifyCompactBinding

{- | @fraud_proofs/validation_trace/static_ledger_rules_v1.main@.
Parameters: @semantic_resolver_script_hashes@, @computation_thread_policy_id@.
-}
staticLedgerRulesValidator :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
staticLedgerRulesValidator env = prepareSelectedValidator env phaseStaticLedgerRules

{- | @fraud_proofs/validation_trace/static_ledger_rules_semantic_v1.main@.
Parameters: @award_script_hash@, @computation_thread_policy_id@.
-}
staticLedgerRulesSemanticValidator :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
staticLedgerRulesSemanticValidator env = noAuxSemanticValidator env phaseStaticLedgerRules pverifyStaticRules
