{- | Validation case-thread moves and closing authenticator (K080-vt-case):
ports @onchain/aiken/lib/midgard/validation-case-thread-v1.ak@ (100% —
'prevealDefenderMidpoint', 'prevealChallengerMidpoint', 'penterResolution',
'ptimeoutWinner', and 'pclosesIntoCase').

Ledger invariants relied on:

* L3: the Ada entry is first in an input value; @thread_token_policy_id@ is a
  script hash, never Ada.
* L10: a transaction's redeemers map carries at most one entry per @ScriptPurpose@.
* L12: the transaction mint field carries no Ada entry.

Precondition notes for callers: functions taking @CaseThreadV1@,
@ValidationTraceProof@, or @DisputeWinner@ as raw @Data@ read fields by
position (D1) and expect well-typed Aiken representations.
-}
module Midgard.FaultProof.ValidationTrace.CaseThread (
  prevealDefenderMidpoint,
  prevealChallengerMidpoint,
  penterResolution,
  ptimeoutWinner,
  pclosesIntoCase,
) where

import Midgard.Env (Env (..))
import Midgard.FaultProof.ValidationTrace.Case (caseRedeemerThreadClose)
import Midgard.FaultProof.ValidationTrace.Core (
  pcharge,
  pconstrTag,
  pnextTurn,
  pverifyTraceProofAgainstRoot,
  turnAwaitingChallenger,
  turnAwaitingOperator,
  turnReadyForOneStep,
  winnerChallengerWins,
  winnerDefenderWins,
 )
import Midgard.FaultProof.ValidationTrace.Yields (pfindSpendRedeemer)
import Midgard.Lib.Context (
  pindexFrom0,
  pinput,
  poutRefEq,
  pquantity,
  ptokens,
  txInputs,
  txMint,
  txRedeemers,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | @validation_case_thread_v1.reveal_defender_midpoint@.
prevealDefenderMidpoint :: Term s (PData :--> PData :--> PInteger :--> PData :--> PData)
prevealDefenderMidpoint = phoistAcyclic $ plam $ \threadData proofData currentTimeLower currentTimeUpperD ->
  pfieldsN 16 (pconstrFields threadData) $ \case
    [f0, f1, f2, f3, defRootD, stepCountD, f6, f7, f8, f9, f10, f11, turnStartedD, defClockD, chClockD, turnD] -> \_ ->
      pconstr turnD $ \turnTag turnFs ->
        pguard (turnTag #== pconstant turnAwaitingOperator) $
          pnonEmpty turnFs $ \midpointD _ ->
            pfieldsN 2 (pconstrFields proofData) $ \case
              [proofIdxD, proofHashD] -> \_ ->
                pguard
                  ( pasInt # proofIdxD #== pasInt # midpointD
                      #&& pverifyTraceProofAgainstRoot # (pasByteStr # defRootD) # (pasInt # stepCountD) # proofData
                  )
                  $ plet (pcharge # (pasInt # defClockD) # (pasInt # turnStartedD) # currentTimeLower)
                  $ \newDefClock ->
                    pconstrOf
                      0
                      [ f0
                      , f1
                      , f2
                      , f3
                      , defRootD
                      , stepCountD
                      , f6
                      , f7
                      , f8
                      , f9
                      , f10
                      , f11
                      , currentTimeUpperD
                      , pforgetData (pdata newDefClock)
                      , chClockD
                      , pconstrOf turnAwaitingChallenger [midpointD, proofHashD]
                      ]
              _ -> \_ -> error "pfieldsN 2 binds two fields"
    _ -> \_ -> error "pfieldsN 16 binds sixteen fields"

{- | @validation_case_thread_v1.reveal_challenger_midpoint@.
Branches once on @operator_midpoint_hash == proof.state_hash@ instead of five
times, preserving @CaseThreadV1@ fields directly as @Data@ without re-wrapping.
-}
prevealChallengerMidpoint :: Env -> Term s (PData :--> PData :--> PInteger :--> PData :--> PData)
prevealChallengerMidpoint env = phoistAcyclic $ plam $ \threadData proofData currentTimeLower currentTimeUpperD ->
  pfieldsN 16 (pconstrFields threadData) $ \case
    [f0, f1, f2, chRootD, f4, stepCountD, lowIdxD, highIdxD, agreedLowD, defHighD, chHighD, roundD, turnStartedD, defClockD, chClockD, turnD] -> \_ ->
      pconstr turnD $ \turnTag turnFs ->
        pguard (turnTag #== pconstant turnAwaitingChallenger) $
          pfieldsN 2 turnFs $ \case
            [midpointD, opMidHashD] -> \_ ->
              pfieldsN 2 (pconstrFields proofData) $ \case
                [proofIdxD, proofHashD] -> \_ ->
                  plet (pasInt # midpointD) $ \midpoint ->
                    pguard
                      ( pasInt # proofIdxD #== midpoint
                          #&& pverifyTraceProofAgainstRoot # (pasByteStr # chRootD) # (pasInt # stepCountD) # proofData
                      )
                      $ plet
                        ( plam $ \nextLow nextHigh nextLowD nextHighD nextAgreedD nextDefHighD nextChHighD ->
                            pguard (nextLow #< nextHigh) $
                              plet (pasInt # roundD + 1) $ \nextRound ->
                                pguard (nextRound #<= pconstant env.maxBisectionRounds) $
                                  plet (pcharge # (pasInt # chClockD) # (pasInt # turnStartedD) # currentTimeLower) $ \newChClock ->
                                    pconstrOf
                                      0
                                      [ f0
                                      , f1
                                      , f2
                                      , chRootD
                                      , f4
                                      , stepCountD
                                      , nextLowD
                                      , nextHighD
                                      , nextAgreedD
                                      , nextDefHighD
                                      , nextChHighD
                                      , pforgetData (pdata nextRound)
                                      , currentTimeUpperD
                                      , defClockD
                                      , pforgetData (pdata newChClock)
                                      , pnextTurn # nextLow # nextHigh
                                      ]
                        )
                      $ \finish ->
                        pif
                          (pasByteStr # opMidHashD #== pasByteStr # proofHashD)
                          (finish # midpoint # (pasInt # highIdxD) # midpointD # highIdxD # proofHashD # defHighD # chHighD)
                          (finish # (pasInt # lowIdxD) # midpoint # lowIdxD # midpointD # agreedLowD # opMidHashD # proofHashD)
                _ -> \_ -> error "pfieldsN 2 binds two fields"
            _ -> \_ -> error "pfieldsN 2 binds two fields"
    _ -> \_ -> error "pfieldsN 16 binds sixteen fields"

-- | @validation_case_thread_v1.enter_resolution@.
penterResolution :: Term s (PData :--> PInteger :--> PData :--> PData)
penterResolution = phoistAcyclic $ plam $ \threadData currentTimeLower currentTimeUpperD ->
  pfieldsN 16 (pconstrFields threadData) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, turnStartedD, defClockD, chClockD, turnD] -> \_ ->
      pguard (pconstrTag turnD #== pconstant turnReadyForOneStep) $
        plet (pcharge # (pasInt # chClockD) # (pasInt # turnStartedD) # currentTimeLower) $ \newChClock ->
          pconstrOf
            0
            [ f0
            , f1
            , f2
            , f3
            , f4
            , f5
            , f6
            , f7
            , f8
            , f9
            , f10
            , f11
            , currentTimeUpperD
            , defClockD
            , pforgetData (pdata newChClock)
            , turnD
            ]
    _ -> \_ -> error "pfieldsN 16 binds sixteen fields"

-- | @validation_case_thread_v1.timeout_winner@.
ptimeoutWinner :: Term s (PData :--> PInteger :--> PData)
ptimeoutWinner = phoistAcyclic $ plam $ \threadData currentTimeLower ->
  pats [12, 13, 14, 15] (pconstrFields threadData) $ \case
    [turnStartedD, defClockD, chClockD, turnD] ->
      plet (pasInt # turnStartedD) $ \started ->
        pif
          (pconstrTag turnD #== pconstant turnAwaitingOperator)
          (pguard (started + pasInt # defClockD #< currentTimeLower) (pconstant (Constr winnerChallengerWins [])))
          (pguard (started + pasInt # chClockD #< currentTimeLower) (pconstant (Constr winnerDefenderWins [])))
    _ -> perror

{- | @validation_case_thread_v1.closes_into_case@.
L3: Ada is first in the thread input value; @threadPolicy@ is a script hash.
L10: unique spend redeemer per @OutputReference@.
L12: @tx.mint@ carries no Ada entry.
Validates the case spend redeemer against Aiken's @CaseRedeemerV1@ cast of
@ThreadClose { case_output_index, thread_input_index, outcome, defender_vkh }@.
-}
pclosesIntoCase ::
  Term s (PByteString :--> PInteger :--> PInteger :--> PData :--> PData :--> PBuiltinList PData :--> PBool)
pclosesIntoCase = phoistAcyclic $ plam $ \threadPolicy inputIdx caseInputIdx ownOutRef outcomeD txFields ->
  pats [txInputs, txMint, txRedeemers] txFields $ \case
    [inputsD, mintD, redeemersD] ->
      plet (pasList # inputsD) $ \inputs ->
        pinput (pindexFrom0 inputIdx inputs) $ \ref resolved ->
          pguard (poutRefEq # ref # ownOutRef) $
            pnonEmpty (pasMap # pat 1 (pconstrFields resolved)) $ \_ assets ->
              pnonEmpty (ptokens # threadPolicy # assets) $ \tokEntry moreToks ->
                pnoMore moreToks $
                  punpair tokEntry $ \nameD qtyD ->
                    pguard (pasInt # qtyD #== 1) $
                      plet (pasByteStr # nameD) $ \tokenName ->
                        pinput (pindexFrom0 caseInputIdx inputs) $ \caseOutRef caseResolved ->
                          pconstr (pfindSpendRedeemer # caseOutRef # (pasMap # redeemersD)) $ \crTag crFs ->
                            pguard (crTag #== pconstant caseRedeemerThreadClose) $
                              pfieldsN 4 crFs $ \case
                                [caseOutIdxD, threadInIdxD, closedAsD, defVkhD] -> \moreCR ->
                                  pnoMore moreCR $
                                    pevaluated (pasInt # caseOutIdxD) $
                                      pevaluated (pasInt # threadInIdxD) $
                                        pevaluated (pasByteStr # defVkhD) $
                                          pconstr closedAsD $ \closedTag closedFs ->
                                            pguard (0 #<= closedTag #&& closedTag #<= 2 #&& pisEmpty closedFs) $
                                              pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields caseResolved))))
                                                ( \cTag cFs ->
                                                    cTag #== 1 #&& pasByteStr # pat 0 cFs #== threadPolicy
                                                )
                                                #&& closedTag #== pconstrTag outcomeD
                                                #&& pquantity # tokenName # (ptokens # threadPolicy # (pasMap # mintD)) #== -1
                                _ -> \_ -> error "pfieldsN 4 binds four fields"
    _ -> perror
