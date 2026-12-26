{- | Validation-trace @ValueAndMint@ validators (P100 + P101): ports all 13
blueprint validators (26 handlers) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

* P100 (8 spend semantic validators):
  * @value_and_mint_begin_semantic_v1.main@ ('vtValueAndMintBeginSemanticV1')
  * @value_and_mint_finalize_semantic_v1.main@ ('vtValueAndMintFinalizeSemanticV1')
  * @value_and_mint_mint_finish_semantic_v1.main@ ('vtValueAndMintMintFinishSemanticV1')
  * @value_and_mint_output_finish_semantic_v1.main@ ('vtValueAndMintOutputFinishSemanticV1')
  * @value_and_mint_replay_begin_semantic_v1.main@ ('vtValueAndMintReplayBeginSemanticV1')
  * @value_and_mint_replay_finish_semantic_v1.main@ ('vtValueAndMintReplayFinishSemanticV1')
  * @value_and_mint_output_descriptor_semantic_v1.main@ ('vtValueAndMintOutputDescriptorSemanticV1', takes 'Env')
  * @value_and_mint_replay_input_semantic_v1.main@ ('vtValueAndMintReplayInputSemanticV1')
* P101 (5 validators: 3 yield-dispatched asset spend + 1 withdraw yield + 1 prepare):
  * @value_and_mint_v1.main@ ('vtValueAndMintV1')
  * @value_and_mint_asset_fold_yield.main@ ('vtValueAndMintAssetFoldYield', withdraw)
  * @value_and_mint_replay_asset_semantic_v1.main@ ('vtValueAndMintReplayAssetSemanticV1')
  * @value_and_mint_output_asset_semantic_v1.main@ ('vtValueAndMintOutputAssetSemanticV1')
  * @value_and_mint_mint_asset_semantic_v1.main@ ('vtValueAndMintMintAssetSemanticV1')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/@ builds transactions
and reads datums / auxiliary evidence only, never decoding spend redeemers. All
12 spend validators enforce D2 same-name sibling-thread uniqueness via
'pcontinueValidationTrace' / 'pthreadInput'; the 3 asset-fold spend validators
authenticate the shared rewarding yield via 'prequireSemanticYieldV1' (L3/L8/L17).
-}
module Midgard.FaultProof.ValidationTrace.ValueAndMintValidators (
  -- * P100 (8 validators)
  vtValueAndMintBeginSemanticV1,
  vtValueAndMintFinalizeSemanticV1,
  vtValueAndMintMintFinishSemanticV1,
  vtValueAndMintOutputFinishSemanticV1,
  vtValueAndMintReplayBeginSemanticV1,
  vtValueAndMintReplayFinishSemanticV1,
  vtValueAndMintOutputDescriptorSemanticV1,
  vtValueAndMintReplayInputSemanticV1,

  -- * P101 (5 validators)
  vtValueAndMintV1,
  vtValueAndMintAssetFoldYield,
  vtValueAndMintReplayAssetSemanticV1,
  vtValueAndMintOutputAssetSemanticV1,
  vtValueAndMintMintAssetSemanticV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.ValueAndMint (
  auxResolvedInputReplayWitness,
  auxValueInputAssetWitness,
  auxValueMintAssetWitness,
  auxValueOutputAssetWitness,
  auxValueOutputDescriptorWitness,
  pverifyAssetFoldClaim,
  pverifyValueAndMintBeginSemanticsV1,
  pverifyValueAndMintFinalizeSemanticsV1,
  pverifyValueAndMintMintAssetDispatch,
  pverifyValueAndMintMintFinishSemanticsV1,
  pverifyValueAndMintOutputAssetDispatch,
  pverifyValueAndMintOutputDescriptorSemanticsV1,
  pverifyValueAndMintOutputFinishSemanticsV1,
  pverifyValueAndMintReplayAssetDispatch,
  pverifyValueAndMintReplayBeginSemanticsV1,
  pverifyValueAndMintReplayFinishSemanticsV1,
  pverifyValueAndMintReplayInputSemanticsV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (phaseValueAndMint)
import Midgard.FaultProof.ValidationTrace.Resolution (
  prepareSelectedValidator,
  semanticWinningActionValidator,
  semanticWinningActionValidator3,
 )
import Midgard.FaultProof.ValidationTrace.Yields (
  assetFoldRole,
  prequireSemanticYieldV1,
  puniqueAssetFoldDispatch,
 )
import Midgard.Lib.Context (
  pscriptContext,
  purposeRewarding,
  txInputs,
  txRedeemers,
 )
import Midgard.Lib.Data (
  pats,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, List))

-- Shared builders -------------------------------------------------------------

vamNoAuxValidator ::
  Env ->
  (forall s. Term s (PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vamNoAuxValidator env verifyFn =
  semanticWinningActionValidator env phaseValueAndMint $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> verifyFn # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

prequireAssetFoldYield :: Term s (PBuiltinList PData) -> Term s PByteString -> Term s PData -> Term s r -> Term s r
prequireAssetFoldYield tx authPolicy yieldIdxD body =
  pevaluated
    (prequireSemanticYieldV1 tx authPolicy (pconstant assetFoldRole) (pasInt # yieldIdxD))
    body

-- P100: 8 spend semantic validators -------------------------------------------

-- | @fraud_proofs/validation_trace/value_and_mint_begin_semantic_v1.main@.
vtValueAndMintBeginSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintBeginSemanticV1 env = vamNoAuxValidator env pverifyValueAndMintBeginSemanticsV1

-- | @fraud_proofs/validation_trace/value_and_mint_finalize_semantic_v1.main@.
vtValueAndMintFinalizeSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintFinalizeSemanticV1 env = vamNoAuxValidator env pverifyValueAndMintFinalizeSemanticsV1

-- | @fraud_proofs/validation_trace/value_and_mint_mint_finish_semantic_v1.main@.
vtValueAndMintMintFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintMintFinishSemanticV1 env = vamNoAuxValidator env pverifyValueAndMintMintFinishSemanticsV1

-- | @fraud_proofs/validation_trace/value_and_mint_output_finish_semantic_v1.main@.
vtValueAndMintOutputFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintOutputFinishSemanticV1 env = vamNoAuxValidator env pverifyValueAndMintOutputFinishSemanticsV1

-- | @fraud_proofs/validation_trace/value_and_mint_replay_begin_semantic_v1.main@.
vtValueAndMintReplayBeginSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintReplayBeginSemanticV1 env = vamNoAuxValidator env pverifyValueAndMintReplayBeginSemanticsV1

-- | @fraud_proofs/validation_trace/value_and_mint_replay_finish_semantic_v1.main@.
vtValueAndMintReplayFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintReplayFinishSemanticV1 env = vamNoAuxValidator env pverifyValueAndMintReplayFinishSemanticsV1

{- | @fraud_proofs/validation_trace/value_and_mint_output_descriptor_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@, @computation_thread_policy_id@.
Reads @env.coins_per_utxo_byte@ from 'Env'.
-}
vtValueAndMintOutputDescriptorSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintOutputDescriptorSemanticV1 env =
  semanticWinningActionValidator env phaseValueAndMint $ \action _ k ->
    pfieldsN 6 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, ledOutIdxD, descCborD, sibsD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxValueOutputDescriptorWitness [ledOutIdxD, descCborD, sibsD])
          ( \pre ->
              pverifyValueAndMintOutputDescriptorSemanticsV1
                env
                pre
                transition
                (pasInt # ledOutIdxD)
                (pasByteStr # descCborD)
                (pasList # sibsD)
          )
      _ -> \_ -> error "pfieldsN 6 binds six fields"

{- | @fraud_proofs/validation_trace/value_and_mint_replay_input_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@, @computation_thread_policy_id@.
-}
vtValueAndMintReplayInputSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintReplayInputSemanticV1 env =
  semanticWinningActionValidator env phaseValueAndMint $ \action _ k ->
    pfieldsN 9 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, skD, iiD, keyD, nsD, valD, sibsD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxResolvedInputReplayWitness [skD, iiD, keyD, nsD, valD, pconstant (List []), sibsD])
          ( \pre ->
              pverifyValueAndMintReplayInputSemanticsV1
                pre
                transition
                (pasInt # skD)
                (pasInt # iiD)
                (pasByteStr # keyD)
                (pasByteStr # nsD)
                (pasByteStr # valD)
                (pasList # sibsD)
          )
      _ -> \_ -> error "pfieldsN 9 binds nine fields"

-- P101: 5 validators (prepare + withdraw yield + 3 asset-fold dispatchers) ----

{- | @fraud_proofs/validation_trace/value_and_mint_v1.main@.

Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
vtValueAndMintV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtValueAndMintV1 env = prepareSelectedValidator env phaseValueAndMint

{- | @fraud_proofs/validation_trace/value_and_mint_asset_fold_yield.main@.

Withdraw-only yield validator. Parameters in blueprint order:
@replay_asset_dispatcher_script_hash@, @output_asset_dispatcher_script_hash@,
@mint_asset_dispatcher_script_hash@.
-}
vtValueAndMintAssetFoldYield :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtValueAndMintAssetFoldYield = plam $ \replayHashD outputHashD mintHashD ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pguard (purpose #== pconstant purposeRewarding) $
      pcheck $
        pats [txInputs, txRedeemers] tx $ \case
          [inputsD, redeemersD] ->
            plet (pasByteStr # outputHashD) $ \outputHash ->
              plet (pasByteStr # mintHashD) $ \mintHash ->
                puniqueAssetFoldDispatch
                  (pasByteStr # replayHashD)
                  outputHash
                  mintHash
                  (pasList # inputsD)
                  (pasMap # redeemersD)
                  $ \dispatcher claim ->
                    pverifyAssetFoldClaim # claim # pinvert (dispatcher #== mintHash) # (dispatcher #== outputHash)
          _ -> perror

{- | @fraud_proofs/validation_trace/value_and_mint_replay_asset_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @reference_script_auth_policy_id@.
-}
vtValueAndMintReplayAssetSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtValueAndMintReplayAssetSemanticV1 env =
  semanticWinningActionValidator3 env phaseValueAndMint $ \authPolicy action tx k ->
    pfieldsN 9 (pconstrFields action) $ \case
      [claimD, inIdxD, outIdxD, transition, skD, iiD, keyD, nsD, yieldIdxD] -> \_ ->
        prequireAssetFoldYield tx authPolicy yieldIdxD $
          pats [0, 1, 2, 3, 6] (pconstrFields claimD) $ \case
            [polD, nmD, qtyD, mutD, descOptD] ->
              pconstr descOptD $ \dTag dFs ->
                pguard (dTag #== 0) $
                  pnonEmpty dFs $ \d moreD ->
                    pnoMore moreD $
                      pats [0, 1, 2, 3] (pconstrFields d) $ \case
                        [descCborD, assetIdxD, peaksD, sibsD] ->
                          k
                            (pasInt # inIdxD)
                            (pasInt # outIdxD)
                            transition
                            (pconstrOf auxValueInputAssetWitness [skD, iiD, keyD, nsD, descCborD, assetIdxD, polD, nmD, qtyD, peaksD, sibsD, mutD])
                            ( \pre ->
                                pverifyValueAndMintReplayAssetDispatch
                                  pre
                                  transition
                                  (pasInt # skD)
                                  (pasInt # iiD)
                                  (pasByteStr # keyD)
                                  (pasByteStr # nsD)
                                  claimD
                            )
                        _ -> perror
            _ -> perror
      _ -> \_ -> error "pfieldsN 9 binds nine fields"

{- | @fraud_proofs/validation_trace/value_and_mint_output_asset_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @reference_script_auth_policy_id@.
-}
vtValueAndMintOutputAssetSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtValueAndMintOutputAssetSemanticV1 env =
  semanticWinningActionValidator3 env phaseValueAndMint $ \authPolicy action tx k ->
    pfieldsN 6 (pconstrFields action) $ \case
      [claimD, inIdxD, outIdxD, transition, ledOutIdxD, yieldIdxD] -> \_ ->
        prequireAssetFoldYield tx authPolicy yieldIdxD $
          pats [0, 1, 2, 3, 6] (pconstrFields claimD) $ \case
            [polD, nmD, qtyD, mutD, descOptD] ->
              pconstr descOptD $ \dTag dFs ->
                pguard (dTag #== 0) $
                  pnonEmpty dFs $ \d moreD ->
                    pnoMore moreD $
                      pats [0, 1, 2, 3] (pconstrFields d) $ \case
                        [descCborD, assetIdxD, peaksD, sibsD] ->
                          k
                            (pasInt # inIdxD)
                            (pasInt # outIdxD)
                            transition
                            (pconstrOf auxValueOutputAssetWitness [ledOutIdxD, descCborD, assetIdxD, polD, nmD, qtyD, peaksD, sibsD, mutD])
                            ( \pre ->
                                pverifyValueAndMintOutputAssetDispatch
                                  pre
                                  transition
                                  (pasInt # ledOutIdxD)
                                  claimD
                            )
                        _ -> perror
            _ -> perror
      _ -> \_ -> error "pfieldsN 6 binds six fields"

{- | @fraud_proofs/validation_trace/value_and_mint_mint_asset_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @reference_script_auth_policy_id@.
-}
vtValueAndMintMintAssetSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtValueAndMintMintAssetSemanticV1 env =
  semanticWinningActionValidator3 env phaseValueAndMint $ \authPolicy action tx k ->
    pfieldsN 7 (pconstrFields action) $ \case
      [claimD, inIdxD, outIdxD, transition, mintIdxD, sibsD, yieldIdxD] -> \_ ->
        prequireAssetFoldYield tx authPolicy yieldIdxD $
          pats [0, 1, 2, 3] (pconstrFields claimD) $ \case
            [polD, nmD, qtyD, mutD] ->
              k
                (pasInt # inIdxD)
                (pasInt # outIdxD)
                transition
                (pconstrOf auxValueMintAssetWitness [mintIdxD, polD, nmD, qtyD, sibsD, mutD])
                ( \pre ->
                    pverifyValueAndMintMintAssetDispatch
                      pre
                      transition
                      (pasInt # mintIdxD)
                      (pasList # sibsD)
                      claimD
                )
            _ -> perror
      _ -> \_ -> error "pfieldsN 7 binds seven fields"
