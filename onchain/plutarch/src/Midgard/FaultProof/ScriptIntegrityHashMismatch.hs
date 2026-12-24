{-# LANGUAGE DuplicateRecordFields #-}

{- | Script-integrity-hash-mismatch fault-proof family (P028): ports
@onchain/aiken/lib/midgard/fraud-proofs/script-integrity-hash-mismatch/{entry,step-01,terminal}.ak@
and all three validators under
@onchain/aiken/validators/fraud-proofs/script-integrity-hash-mismatch/@:

* @step_01.main@: alias of 'directScriptDerivationStep01' (byte-identical to
  @fraud_proofs/direct_script_derivation/step_01.main@).
* @family_entry.main@: opens the all-purposes walk at field 0 (spend inputs)
  with @probe = None@; routes empty spend fields straight to
  @mint_grammar_hash@ and non-empty spend fields to @spend_scan_hash@.
* @terminal.main@: verifies the completed all-purposes walk at field 2,
  authenticates @witness_set_compact_cbor@ against the bound compact view,
  recomputes @expected_script_integrity_hash@, and convicts via
  @terminal_contradiction_v1@ and phase-10 @ScriptIntegrityFault@ precedence.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ and
@demo/midgard-sdk/src/fraud-proof/@ decode only step datums
(@DirectAllPurposesDatum@, etc.), never any spend redeemer. All written output
datums match the canonical wire layout exactly, and every spend redeemer is
read by position (D1).
-}
module Midgard.FaultProof.ScriptIntegrityHashMismatch (
  -- * Constants
  scriptIntegrityHashMismatchReasonTag,

  -- * Rule helpers
  pmismatchV1,
  pconvictsV1,

  -- * Validators
  scriptIntegrityHashMismatchFamilyEntry,
  scriptIntegrityHashMismatchTerminal,
) where

import Midgard.FaultProof.DirectScriptDerivation.Core (
  TxCompactDecoded (..),
  pallPurposesInitialV1,
  pallPurposesResultV1,
  pdecodeTxCompactViewV1,
 )
import Midgard.FaultProof.FirstFault (LaterFaultPosition (ScriptIntegrityFault), pleafAdmitsLaterFault)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
import Midgard.FaultProof.Substrate.Proof (pterminalContradictionV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Compact (NativeTxWitnessSetCompact (..), pdecodeNativeTxWitnessSetCompact)
import Midgard.Lib.ScriptLanguageViews (pexpectedScriptIntegrityHash)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | Constructor index of @RejectionReasonV1.ScriptIntegrityHashMismatch@ (phase 10).
scriptIntegrityHashMismatchReasonTag :: Integer
scriptIntegrityHashMismatchReasonTag = 39

{- | @fraud_proofs/script_integrity_hash_mismatch/family_entry.main@.

Parameters in blueprint order: @spend_scan_hash@, @mint_grammar_hash@,
@thread_policy@, @certificate_policy@, @ctx@.
-}
scriptIntegrityHashMismatchFamilyEntry ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMismatchFamilyEntry = plam $ \spendScanHashD mintGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest boundIndex move ->
        pguard (arm #== 0) $
          pallPurposesInitialV1
            boundIndex
            (pconstant (Constr 1 [])) -- probe: None
            (pat 0 rest)
            (pasList # move.field txReferenceInputs)
            (pasByteStr # certPolicyD)
            $ \opened complete ->
              move.nextHash #== pif complete (pasByteStr # mintGrammarHashD) (pasByteStr # spendScanHashD)
                #&& move.nextState #== opened
    )
    ctx

{- | @script_integrity_hash_mismatch/terminal.mismatch_v1@ given the decoded
@BoundV1@, @FactsV1@, and @witness_set_compact_cbor@.
-}
pmismatchV1 :: Term s PData -> Term s PData -> Term s PByteString -> Term s PBool
pmismatchV1 boundD factsD witnessSetCborTerm =
  plet witnessSetCborTerm $ \witnessSetCbor ->
    pats [0, 1] (pconstrFields boundD) $ \case
      [subjectD, compactCborD] ->
        pdecodeTxCompactViewV1 (pasInt # pat 2 (pconstrFields subjectD)) (pasByteStr # compactCborD) $ \compact ->
          pguard (pblake2b_256 # witnessSetCbor #== compact.tcdWitnessSetHash) $
            pdecodeNativeTxWitnessSetCompact witnessSetCbor $ \ws ->
              pinvert
                ( compact.tcdScriptIntegrityHash
                    #== pexpectedScriptIntegrityHash ws.redeemerTxWitsHash (pasInt # pat 0 (pconstrFields factsD))
                )
      _ -> perror

{- | @script_integrity_hash_mismatch/terminal.convicts_v1(state, witness_set_compact_cbor)@.

@body_network_mismatch@ is passed as @False@ to 'pleafAdmitsLaterFault':
@NetworkIdMismatch@ has phase 2 or 8, and both precede phase 10
(@ScriptIntegrityFault@) identically.
-}
pconvictsV1 :: Term s PData -> Term s PByteString -> Term s PBool
pconvictsV1 stateD witnessSetCbor =
  pallPurposesResultV1 stateD $ \boundD _ factsD ->
    plet (pat 0 (pconstrFields boundD)) $ \subject ->
      plet (pmismatchV1 boundD factsD witnessSetCbor) $ \mismatch ->
        pterminalContradictionV1
          # subject
          # ( pconstr (pat 5 (pconstrFields subject)) $ \rOptTag rOptFields ->
                pif
                  (rOptTag #== 1)
                  mismatch
                  ( pconstr (pat 0 rOptFields) $ \rTag rFields ->
                      pif
                        (rTag #== pconstant scriptIntegrityHashMismatchReasonTag)
                        (pnoMore rFields mismatch)
                        (pinvert mismatch #|| pleafAdmitsLaterFault subject (pconstant False) ScriptIntegrityFault)
                  )
            )

{- | @fraud_proofs/script_integrity_hash_mismatch/terminal.main@.

Parameters in blueprint order: @fraud_policy@, @fraud_address@,
@thread_policy@, @ctx@.
-}
scriptIntegrityHashMismatchTerminal ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMismatchTerminal = plam $ \proofPolicy proofAddress threadPolicy ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \finish ->
        pfieldsN 3 finish.arguments $ \case
          [outIdxD, fpIdxD, witsCborD] -> \_ ->
            finish.closes (pasInt # outIdxD) (pasInt # fpIdxD)
              #&& pconstr finish.thread.state (\opt fs -> pcaseInt opt [pconvictsV1 (pat 0 fs) (pasByteStr # witsCborD)])
          _ -> error "pfieldsN 3 binds three fields"
    )
    ctx
