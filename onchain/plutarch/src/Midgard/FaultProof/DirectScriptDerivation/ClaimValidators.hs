{-# LANGUAGE DuplicateRecordFields #-}

{- | The 12 claim-side validators of the @direct_script_derivation@ family
(P065 + P066):

* @fraud_proofs/direct_script_derivation/claim_start.main@
* @fraud_proofs/direct_script_derivation/claim_spend_start.main@
* @fraud_proofs/direct_script_derivation/claim_spend_scan.main@
* @fraud_proofs/direct_script_derivation/claim_mint_grammar.main@
* @fraud_proofs/direct_script_derivation/claim_mint_scan.main@
* @fraud_proofs/direct_script_derivation/claim_receive_grammar.main@
* @fraud_proofs/direct_script_derivation/claim_receive_outputs.main@
* @fraud_proofs/direct_script_derivation/claim_receive_finish.main@
* @fraud_proofs/direct_script_derivation/claim_receive_declaration.main@
* @fraud_proofs/direct_script_derivation/claimed_redeemer_grammar.main@
* @fraud_proofs/direct_script_derivation/claimed_redeemer_scan.main@
* @fraud_proofs/direct_script_derivation/claim_adjudicate.main@

Each validator uses a single 'indexedStep' (for index-led payloads) or a single
'classicStep' with one shared @continue@ invocation (for nested-@Scan@ payloads)
and shares a single continuation for the final @(output_hash, output_state)@
check.
-}
module Midgard.FaultProof.DirectScriptDerivation.ClaimValidators (
  claimStartMain,
  claimSpendStartMain,
  claimSpendScanMain,
  claimMintGrammarMain,
  claimMintScanMain,
  claimReceiveGrammarMain,
  claimReceiveOutputsMain,
  claimReceiveFinishMain,
  claimReceiveDeclarationMain,
  claimedRedeemerGrammarMain,
  claimedRedeemerScanMain,
  claimAdjudicateMain,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.DirectScriptDerivation.ClaimWork (
  pclaimAdjudicateStepV1,
  pclaimMintCertifyV1,
  pclaimMintScanStepV1,
  pclaimReceiveAdvanceDeclarationV1,
  pclaimReceiveAdvanceOutputsV1,
  pclaimReceiveCertifyV1,
  pclaimReceiveFinishDeclarationV1,
  pclaimReceiveFinishOutputsV1,
  pclaimSpendAdvanceV1,
  pclaimSpendFinishV1,
  pclaimSpendOpenV1,
  pclaimStartStepV1,
  pclaimedAdvanceV1,
  pclaimedCertifyV1,
  pclaimedDecisionV1,
 )
import Midgard.FaultProof.Step (Move (..), classicStep, indexedStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (
  (#&&),
  pat,
  pcaseInt,
  pconstr,
  pconstrFields,
  pfieldsN,
  pguard,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

{- | Shared helper for two-arm validators whose @Scan { args: ProgressArgsV1 }@
nests @(input_index, output_index)@ inside @args@ while @Finish { input_index,
output_index }@ carries them directly (@claim_spend_scan@,
@claimed_redeemer_scan@).
-}
nestedScanFlatFinishStep ::
  ( Term s PData ->
    Term s PData ->
    Term s PByteString ->
    Term s PInteger ->
    Term s (PBuiltinList PData) ->
    Term s PByteString ->
    Term s PData
  ) ->
  (Term s PData -> Term s PData) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
nestedScanFlatFinishStep advanceFn finishFn = plam $ \nextHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # nextHashData) $ \nextHash ->
    plet (pasByteStr # certPolicyData) $ \certPolicy ->
      classicStep
        threadPolicy
        [txReferenceInputs]
        ( \args continue ->
            pconstr args $ \aTag aFields ->
              pguard (0 #<= aTag #&& aTag #<= 1) $
                plet (pif (aTag #== 0) (pconstrFields (pat 0 aFields)) aFields) $ \idxFields ->
                  pfieldsN 2 idxFields $ \case
                    [inIdxD, outIdxD] -> \rest ->
                      continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                        pconstr move.thread.state $ \sTag sFields ->
                          pguard (sTag #== 0) $
                            plet (pat 0 sFields) $ \stateD ->
                              pif
                                (aTag #== 0)
                                ( pfieldsN 3 rest $ \case
                                    [openingD, cpBytesD, budgetD] -> \_ ->
                                      move.nextHash #== move.thread.ownHash
                                        #&& move.nextState
                                          #== advanceFn
                                            stateD
                                            openingD
                                            (pasByteStr # cpBytesD)
                                            (pasInt # budgetD)
                                            (pasList # move.field txReferenceInputs)
                                            certPolicy
                                    _ -> \_ -> perror
                                )
                                (move.nextHash #== nextHash #&& move.nextState #== finishFn stateD)
                    _ -> \_ -> perror
        )
        ctx

-- 1. claim_start.main ---------------------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_start.main@.
claimStartMain :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
claimStartMain = plam $ \adjHashData spendStartHashData mintGramHashData recGramHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # certPolicyData) $ \certPolicy ->
    indexedStep
      threadPolicy
      [txReferenceInputs]
      ( \arm rest stateD move ->
          pclaimStartStepV1
            adjHashData
            spendStartHashData
            mintGramHashData
            recGramHashData
            arm
            rest
            stateD
            (pasList # move.field txReferenceInputs)
            certPolicy
            $ \targetHashD expectedD ->
              move.nextHash #== (pasByteStr # targetHashD) #&& move.nextState #== expectedD
      )
      ctx

-- 2. claim_spend_start.main ---------------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_spend_start.main@.
claimSpendStartMain :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimSpendStartMain env = plam $ \spendScanHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # spendScanHashData) $ \spendScanHash ->
    plet (pasByteStr # certPolicyData) $ \certPolicy ->
      indexedStep
        threadPolicy
        [txReferenceInputs, txRedeemers]
        ( \arm rest contextD move ->
            pguard (arm #== 0) $
              pfieldsN 5 rest $ \case
                [rawIdxD, openingD, descCborD, membershipD, budgetD] -> \_ ->
                  move.nextHash #== spendScanHash
                    #&& move.nextState
                      #== pclaimSpendOpenV1
                        env
                        contextD
                        (pasInt # rawIdxD)
                        openingD
                        (pasByteStr # descCborD)
                        membershipD
                        (pasInt # budgetD)
                        (pasList # move.field txReferenceInputs)
                        (pasMap # move.field txRedeemers)
                        certPolicy
                _ -> \_ -> perror
        )
        ctx

-- 3. claim_spend_scan.main ----------------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_spend_scan.main@.
claimSpendScanMain :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimSpendScanMain = nestedScanFlatFinishStep pclaimSpendAdvanceV1 pclaimSpendFinishV1

-- 4. claim_mint_grammar.main --------------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_mint_grammar.main@.
claimMintGrammarMain :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimMintGrammarMain = plam $ \scanHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # scanHashData) $ \scanHash ->
    plet (pasByteStr # certPolicyData) $ \certPolicy ->
      indexedStep
        threadPolicy
        [txReferenceInputs]
        ( \arm rest stateD move ->
            pguard (arm #== 0) $
              pfieldsN 3 rest $ \case
                [openingD, cpBytesD, budgetD] -> \_ ->
                  pclaimMintCertifyV1
                    stateD
                    openingD
                    (pasByteStr # cpBytesD)
                    (pasInt # budgetD)
                    (pasList # move.field txReferenceInputs)
                    certPolicy
                    $ \expectedD isWalking ->
                      move.nextHash #== pif isWalking scanHash move.thread.ownHash
                        #&& move.nextState #== expectedD
                _ -> \_ -> perror
        )
        ctx

-- 5. claim_mint_scan.main -----------------------------------------------------

{- | @fraud_proofs/direct_script_derivation/claim_mint_scan.main@.
Both arms of @claim_mint.ActionV1@ wrap their argument record (@ProgressArgsV1@
or @FinishOpeningArgsV1@) as field 0, so a single @continue@ unwraps both.
-}
claimMintScanMain :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimMintScanMain = plam $ \adjHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # adjHashData) $ \adjHash ->
    plet (pasByteStr # certPolicyData) $ \certPolicy ->
      classicStep
        threadPolicy
        [txReferenceInputs]
        ( \args continue ->
            pconstr args $ \aTag aFields ->
              pguard (0 #<= aTag #&& aTag #<= 1) $
                pfieldsN 2 (pconstrFields (pat 0 aFields)) $ \case
                  [inIdxD, outIdxD] -> \rest ->
                    continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                      pconstr move.thread.state $ \sTag sFields ->
                        pguard (sTag #== 0) $
                          plet (pat 0 sFields) $ \stateD ->
                            plet (aTag #== 0) $ \isScan ->
                              move.nextHash #== pif isScan move.thread.ownHash adjHash
                                #&& move.nextState
                                  #== pclaimMintScanStepV1
                                    isScan
                                    rest
                                    stateD
                                    (pasList # move.field txReferenceInputs)
                                    certPolicy
                  _ -> \_ -> perror
        )
        ctx

-- 6. claim_receive_grammar.main -----------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_receive_grammar.main@.
claimReceiveGrammarMain :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimReceiveGrammarMain = plam $ \scanHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # scanHashData) $ \scanHash ->
    plet (pasByteStr # certPolicyData) $ \certPolicy ->
      indexedStep
        threadPolicy
        [txReferenceInputs]
        ( \arm rest stateD move ->
            pguard (arm #== 0) $
              pfieldsN 3 rest $ \case
                [openingD, cpBytesD, budgetD] -> \_ ->
                  pclaimReceiveCertifyV1
                    stateD
                    openingD
                    (pasByteStr # cpBytesD)
                    (pasInt # budgetD)
                    (pasList # move.field txReferenceInputs)
                    certPolicy
                    $ \expectedD isWalking ->
                      move.nextHash #== pif isWalking scanHash move.thread.ownHash
                        #&& move.nextState #== expectedD
                _ -> \_ -> perror
        )
        ctx

-- 7. claim_receive_outputs.main -----------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_receive_outputs.main@.
claimReceiveOutputsMain :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimReceiveOutputsMain = plam $ \finishHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # finishHashData) $ \finishHash ->
    plet (pasByteStr # certPolicyData) $ \certPolicy ->
      indexedStep
        threadPolicy
        [txReferenceInputs]
        ( \arm rest stateD move ->
            pcaseInt
              arm
              [ -- 0: Scan { opening, checkpoint_bytes, witnesses }
                pfieldsN 3 rest $ \case
                  [openingD, cpBytesD, witnessesD] -> \_ ->
                    move.nextHash #== move.thread.ownHash
                      #&& move.nextState
                        #== pclaimReceiveAdvanceOutputsV1
                          stateD
                          openingD
                          (pasByteStr # cpBytesD)
                          (pasList # witnessesD)
                          (pasList # move.field txReferenceInputs)
                          certPolicy
                  _ -> \_ -> perror
              , -- 1: Finish (forwards OutputStateV1 unchanged to claim_receive_finish)
                move.nextHash #== finishHash #&& move.nextState #== stateD
              ]
        )
        ctx

-- 8. claim_receive_finish.main ------------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_receive_finish.main@.
claimReceiveFinishMain :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimReceiveFinishMain = plam $ \declHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # declHashData) $ \declHash ->
    plet (pasByteStr # certPolicyData) $ \certPolicy ->
      indexedStep
        threadPolicy
        [txReferenceInputs]
        ( \arm rest stateD move ->
            pguard (arm #== 0) $
              pfieldsN 2 rest $ \case
                [openingD, cpBytesD] -> \_ ->
                  move.nextHash #== declHash
                    #&& move.nextState
                      #== pclaimReceiveFinishOutputsV1
                        stateD
                        openingD
                        (pasByteStr # cpBytesD)
                        (pasList # move.field txReferenceInputs)
                        certPolicy
                _ -> \_ -> perror
        )
        ctx

-- 9. claim_receive_declaration.main -------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_receive_declaration.main@.
claimReceiveDeclarationMain :: Term s (PData :--> PData :--> PData :--> PUnit)
claimReceiveDeclarationMain = plam $ \adjHashData threadPolicy ctx ->
  plet (pasByteStr # adjHashData) $ \adjHash ->
    indexedStep
      threadPolicy
      []
      ( \arm rest stateD move ->
          pcaseInt
            arm
            [ -- 0: Scan { entries }
              move.nextHash #== move.thread.ownHash
                #&& move.nextState #== pclaimReceiveAdvanceDeclarationV1 stateD (pasList # pat 0 rest)
            , -- 1: Finish
              move.nextHash #== adjHash
                #&& move.nextState #== pclaimReceiveFinishDeclarationV1 stateD
            ]
      )
      ctx

-- 10. claimed_redeemer_grammar.main -------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claimed_redeemer_grammar.main@.
claimedRedeemerGrammarMain :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimedRedeemerGrammarMain = plam $ \scanHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # scanHashData) $ \scanHash ->
    plet (pasByteStr # certPolicyData) $ \certPolicy ->
      indexedStep
        threadPolicy
        [txReferenceInputs]
        ( \arm rest stateD move ->
            pguard (arm #== 0) $
              pfieldsN 3 rest $ \case
                [openingD, cpBytesD, budgetD] -> \_ ->
                  pclaimedCertifyV1
                    stateD
                    openingD
                    (pasByteStr # cpBytesD)
                    (pasInt # budgetD)
                    (pasList # move.field txReferenceInputs)
                    certPolicy
                    $ \expectedD isWalking ->
                      move.nextHash #== pif isWalking scanHash move.thread.ownHash
                        #&& move.nextState #== expectedD
                _ -> \_ -> perror
        )
        ctx

-- 11. claimed_redeemer_scan.main ----------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claimed_redeemer_scan.main@.
claimedRedeemerScanMain :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimedRedeemerScanMain = nestedScanFlatFinishStep pclaimedAdvanceV1 pclaimedDecisionV1

-- 12. claim_adjudicate.main ---------------------------------------------------

-- | @fraud_proofs/direct_script_derivation/claim_adjudicate.main@.
claimAdjudicateMain :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
claimAdjudicateMain = plam $ \termHashData scanGramHashData threadPolicy certPolicyData ctx ->
  plet (pasByteStr # certPolicyData) $ \certPolicy ->
    indexedStep
      threadPolicy
      [txReferenceInputs]
      ( \arm rest stateD move ->
          pclaimAdjudicateStepV1
            termHashData
            scanGramHashData
            arm
            rest
            stateD
            (pasList # move.field txReferenceInputs)
            certPolicy
            $ \targetHashD expectedD ->
              move.nextHash #== (pasByteStr # targetHashD) #&& move.nextState #== expectedD
      )
      ctx
