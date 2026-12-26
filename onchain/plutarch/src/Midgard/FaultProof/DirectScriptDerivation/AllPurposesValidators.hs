{-# LANGUAGE DuplicateRecordFields #-}

{- | The eight @direct_script_derivation/all_purposes_*.main@ validators (P054):

* @all_purposes_spend.main@: takes a nonempty batch of spent-input items from
  field 0 and hands @PendingSpendsV1@ (recording its own hash) to
  @all_purposes_spend_resolve@.
* @all_purposes_spend_resolve.main@: authenticates each pending input's ledger
  descriptor against @event_pre_root@, admits script-locked spends into
  @FactsV1@ via the source MPF, refuses execution witnesses on key-locked
  spends, and routes to @mint_grammar_script_hash@ on completion or back to
  @pending.resume_script_hash@.
* @all_purposes_mint_grammar.main@: opens field 5 (@mint@) once field 0 is
  complete and certifies its grammar in bounded batches, looping to itself
  while certifying and routing to @observe_open_script_hash@ if empty or
  @mint_scan_script_hash@ if nonempty.
* @all_purposes_mint.main@: walks field 5 in nonempty batches, admitting each
  policy's execution source and routing to @observe_open_script_hash@ on
  completion or looping to itself.
* @all_purposes_observe_open.main@: opens fixed-stride field 3
  (@required_observers@) once field 5 is complete, routing to
  @receive_grammar_script_hash@ if empty or @observe_scan_script_hash@ if
  nonempty.
* @all_purposes_observe.main@: walks field 3 in nonempty batches, admitting
  each observer's execution source and routing to @receive_grammar_script_hash@
  on completion or looping to itself.
* @all_purposes_receive_grammar.main@: opens field 2 (@outputs@) once field 3
  is complete and certifies its grammar in bounded batches, looping to itself
  while certifying and routing to @next_script_hash@ if empty or
  @receive_scan_script_hash@ if nonempty.
* @all_purposes_receive.main@: walks field 2 in nonempty batches, admitting each
  protected-script output's execution source (requiring @None@ on non-receive
  outputs) and routing to @next_script_hash@ on completion or looping to itself.

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/direct-purpose-family/all-purposes-walk.ts@
encodes spend redeemers via @Data.to@ and decodes only step datums
(@DirectAllPurposesDatum@, @DirectAllPurposesPendingDatum@). All written output
datums match the canonical wire layout byte for byte, and spend redeemers are
read by position (D1).
-}
module Midgard.FaultProof.DirectScriptDerivation.AllPurposesValidators (
  dsdAllPurposesSpend,
  dsdAllPurposesSpendResolve,
  dsdAllPurposesMintGrammar,
  dsdAllPurposesMint,
  dsdAllPurposesObserveOpen,
  dsdAllPurposesObserve,
  dsdAllPurposesReceiveGrammar,
  dsdAllPurposesReceive,
) where

import Midgard.FaultProof.DirectScriptDerivation.AllPurposes (
  padvanceMintV1,
  padvanceObserversV1,
  padvanceReceiveV1,
  pbodyGrammarStepV1,
  popenNextWalkV1,
  presolveSpendsV1,
  ptakeSpendsBatchV1,
 )
import Midgard.FaultProof.FieldOpening (
  mintFieldIndex,
  outputsFieldIndex,
  requiredObserversFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.Step (Move (..), indexedStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data ((#&&), pat, pfieldsN)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proofs/direct_script_derivation/all_purposes_spend.main@.

Parameters in blueprint order: @resolve_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdAllPurposesSpend :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesSpend = plam $ \resolveHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, countD] -> \_ ->
            move.nextHash #== pasByteStr # resolveHashD
              #&& move.nextState
                #== ptakeSpendsBatchV1
                  state
                  move.thread.ownHash
                  openingD
                  (pasByteStr # cpBytesD)
                  (pasInt # countD)
                  (pasList # move.field txReferenceInputs)
                  (pasByteStr # certPolicyD)
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/all_purposes_spend_resolve.main@.

Parameters in blueprint order: @mint_grammar_script_hash@,
@computation_thread_token_policy_id@, @ctx@.
-}
dsdAllPurposesSpendResolve :: Term s (PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesSpendResolve = plam $ \mintGrammarHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest pending move ->
        presolveSpendsV1 pending (pasList # pat 0 rest) $ \expected resumeHashD complete ->
          move.nextHash #== pif complete (pasByteStr # mintGrammarHashD) (pasByteStr # resumeHashD)
            #&& move.nextState #== expected
    )
    ctx

-- | Shared body-field grammar validator for fields 5 (@mint@) and 2 (@outputs@).
dsdAllPurposesGrammar ::
  Integer ->
  Integer ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesGrammar prevField targetField = plam $ \scanHashD emptyNextHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest state move ->
        pbodyGrammarStepV1
          prevField
          targetField
          arm
          rest
          state
          (pasList # move.field txReferenceInputs)
          (pasByteStr # certPolicyD)
          $ \expected isWalking complete ->
            move.nextHash
              #== pif
                isWalking
                (pif complete (pasByteStr # emptyNextHashD) (pasByteStr # scanHashD))
                move.thread.ownHash
              #&& move.nextState #== expected
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/all_purposes_mint_grammar.main@.

Parameters in blueprint order: @mint_scan_script_hash@,
@observe_open_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @ctx@.
-}
dsdAllPurposesMintGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesMintGrammar = dsdAllPurposesGrammar spendInputsFieldIndex mintFieldIndex

{- | @fraud_proofs/direct_script_derivation/all_purposes_mint.main@.

Parameters in blueprint order: @observe_open_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdAllPurposesMint :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesMint = plam $ \observeOpenHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, witnessesD] -> \_ ->
            padvanceMintV1
              state
              openingD
              (pasByteStr # cpBytesD)
              (pasList # witnessesD)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
              $ \expected complete ->
                move.nextHash #== pif complete (pasByteStr # observeOpenHashD) move.thread.ownHash
                  #&& move.nextState #== expected
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/all_purposes_observe_open.main@.

Parameters in blueprint order: @observe_scan_script_hash@,
@receive_grammar_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @ctx@.
-}
dsdAllPurposesObserveOpen :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesObserveOpen = plam $ \observeScanHashD receiveGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        popenNextWalkV1
          state
          mintFieldIndex
          requiredObserversFieldIndex
          (pat 0 rest)
          (pasList # move.field txReferenceInputs)
          (pasByteStr # certPolicyD)
          $ \expected complete ->
            move.nextHash #== pif complete (pasByteStr # receiveGrammarHashD) (pasByteStr # observeScanHashD)
              #&& move.nextState #== expected
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/all_purposes_observe.main@.

Parameters in blueprint order: @receive_grammar_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdAllPurposesObserve :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesObserve = plam $ \receiveGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, witnessesD] -> \_ ->
            padvanceObserversV1
              state
              openingD
              (pasByteStr # cpBytesD)
              (pasList # witnessesD)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
              $ \expected complete ->
                move.nextHash #== pif complete (pasByteStr # receiveGrammarHashD) move.thread.ownHash
                  #&& move.nextState #== expected
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/all_purposes_receive_grammar.main@.

Parameters in blueprint order: @receive_scan_script_hash@,
@next_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @ctx@.
-}
dsdAllPurposesReceiveGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesReceiveGrammar = dsdAllPurposesGrammar requiredObserversFieldIndex outputsFieldIndex

{- | @fraud_proofs/direct_script_derivation/all_purposes_receive.main@.

Parameters in blueprint order: @next_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdAllPurposesReceive :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdAllPurposesReceive = plam $ \nextHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, witnessesD] -> \_ ->
            padvanceReceiveV1
              state
              openingD
              (pasByteStr # cpBytesD)
              (pasList # witnessesD)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
              $ \expected complete ->
                move.nextHash #== pif complete (pasByteStr # nextHashD) move.thread.ownHash
                  #&& move.nextState #== expected
          _ -> \_ -> perror
    )
    ctx
