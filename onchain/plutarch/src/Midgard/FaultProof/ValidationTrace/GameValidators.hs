{-# LANGUAGE DuplicateRecordFields #-}

{- | Validation-trace dispute opener, source verifier, bisection game, boundary
dispatcher, and timeout validators (P081 + P082):

* @fraud_proofs/validation_trace/timeout_v1.main@ ('vtTimeoutV1')
* @fraud_proofs/validation_trace/boundary_v1.main@ ('vtBoundaryV1')
* @fraud_proofs/validation_trace/game_v1.main@ ('vtGameV1')
* @fraud_proofs/validation_trace/dispute_v1.main@ ('vtDisputeV1')
* @fraud_proofs/validation_trace/source_v1.main@ ('vtSourceV1')

Together with "Midgard.FaultProof.ValidationTrace.CaseValidators",
'Midgard.FaultProof.ValidationTrace.Case.disputeBondValidator',
'Midgard.FaultProof.ValidationTrace.Expiry.threadExpiryValidator', and
'Midgard.Validators.AlwaysFails.alwaysFails' (@proof_item_v1.main@), this
covers all 11 validators of @P081@ + @P082@.

Invariants & D1/D2 notes:

* **D2 (same-name sibling-thread uniqueness)**: 'vtDisputeV1', 'vtSourceV1',
  'vtGameV1', and 'vtBoundaryV1' all authenticate the spent computation-thread
  input via 'Midgard.FaultProof.Thread.pthreadInput' (and 'pcancels' on cancel
  arms), rejecting transactions that spend two inputs holding the same thread
  token name.
* **Off-chain decoder audit**: @demo/mg-sequencer/src/validation-trace-defense/@
  and @demo/midgard-fault-proofs/src/validation-trace-dispute/@ decode only
  datums (@Case@, @CaseThreadDatum@), never spend redeemers. All written output
  datums match Aiken's wire layout byte for byte, and spend redeemers are read
  by position (D1), forcing scalar fields written into output datums
  (@challenger_root@, @step_count@ in 'vtDisputeV1').
-}
module Midgard.FaultProof.ValidationTrace.GameValidators (
  vtTimeoutV1,
  vtBoundaryV1,
  vtGameV1,
  vtDisputeV1,
  vtSourceV1,
) where

import Midgard.Lib.ProtocolParams (pblockSlotFromTime, pfindProtocolParamsFeesAndSlotConfig)
import Midgard.Env (Env (..))
import Midgard.FaultProof.Thread (Mover (..), Thread (..), pcancels, pthreadInput)
import Midgard.FaultProof.ValidationTrace.Case (
  caseFloorLovelace,
  pbondMarkerName,
  pcaseNftName,
  popenCase,
 )
import Midgard.FaultProof.ValidationTrace.CaseThread (
  pclosesIntoCase,
  penterResolution,
  prevealChallengerMidpoint,
  prevealDefenderMidpoint,
  ptimeoutWinner,
 )
import Midgard.FaultProof.ValidationTrace.Claim (
  pauthenticatedSourceWitnessSet,
  pclaimEventKey,
  pcommittedClaimStructureIsValid,
  pderiveInitialState,
  psourceRequiresTraceOf,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pcaseCanOpen,
  pconstrTag,
  phashMachineState,
  phaseTerminal,
  pverifyTraceProofAgainstRoot,
  verdictRejected,
  winnerChallengerWins,
  winnerNeitherClaimValid,
 )
import Midgard.FaultProof.ValidationTrace.Expiry (pholderReleasesToExpiry)
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueValidationTraceFull,
  pcontinueValidationTraceOpenerFull,
  pisWinningResolution,
  pprepareResolution,
  presolverIndex,
  pterminalFixedPointWinner,
 )
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinput,
  pisOnlyAsset,
  pnoReferenceScript,
  poutput,
  pscriptContext,
  pscriptHashOf,
  psignedBy,
  txInputs,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txSignatories,
  txValidRange,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropStatic,
  pevaluated,
  pfieldsN,
  pguard,
  pisEmpty,
  pisNone,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.Interval (pclosedBounds, plowerBound)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Shared helpers --------------------------------------------------------------

{- | Full validation-trace step continuation (matching
@common.continue_validation_trace@ plus D2 same-name sibling-thread uniqueness
via 'pthreadInput'). Hands @(inScriptHash, threadTokenName, inputStateOpt,
outScriptHash, outState)@ to @k@.
-}
pcontinueVtFull ::
  Env ->
  Mover ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PByteString -> Term s PData -> Term s PBool) ->
  Term s PBool
pcontinueVtFull env mover threadPolicy stepDatum inputIndex outputIndex ownOutRef txFields k =
  pcontinueValidationTraceFull env mover threadPolicy stepDatum inputIndex outputIndex ownOutRef txFields $ \inAddr tokenName prover inState outHash outState ->
    k (pscriptHashOf inAddr) tokenName prover inState outHash outState

{- | Pre-case opener continuation (2-field @StepDatum@, used only by @dispute_v1@). -}
pcontinueVtOpenerFull ::
  Env ->
  Mover ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PByteString -> Term s PData -> Term s PBool) ->
  Term s PBool
pcontinueVtOpenerFull env mover threadPolicy stepDatum inputIndex outputIndex ownOutRef txFields k =
  pcontinueValidationTraceOpenerFull env mover threadPolicy stepDatum inputIndex outputIndex ownOutRef txFields $ \inAddr tokenName prover inState outHash outState ->
    k (pscriptHashOf inAddr) tokenName prover inState outHash outState

-- | Cancel helper matching @common.cancel@ (with D2 uniqueness via 'pthreadInput').
pcancelVt ::
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pcancelVt threadPolicy optDatum armFields ownRef txFields =
  pconstr optDatum $ \optTag optFs ->
    pguard (optTag #== 0) $
      pnonEmpty (pconstrFields (pat 0 optFs)) $ \proverD afterProver ->
        pfieldsN 2 armFields $ \case
          [inIdxD, mintRedIdxD] -> \_ ->
            pats [txInputs, txSignatories, txRedeemers] txFields $ \case
              [inputsD, sigsD, redeemersD] ->
                pthreadInput threadPolicy ownRef (pasList # inputsD) (pasInt # inIdxD) $ \addr _ name ->
                  let thread = Thread {ownHash = pscriptHashOf addr, name, prover = pasByteStr # proverD, state = pat 0 afterProver}
                   in pcancels threadPolicy thread (pasList # sigsD) (pasMap # redeemersD) (pasInt # mintRedIdxD)
              _ -> perror
          _ -> \_ -> perror

-- | Check exact value equality against two single tokens (from distinct or equal policies).
pisTwoSingleTokens ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pisTwoSingleTokens p1 n1 p2 n2 assets =
  pif
    (p1 #== p2)
    ( pnonEmpty assets $ \entry rest ->
        pif
          (pisEmpty rest)
          ( punpair entry $ \polD toksD ->
              pasByteStr # polD #== p1
                #&& pnonEmpty
                  (pasMap # toksD)
                  ( \t1 after1 ->
                      pnonEmpty after1 $ \t2 after2 ->
                        pisEmpty after2
                          #&& punpair
                            t1
                            ( \tn1 q1 ->
                                punpair t2 $ \tn2 q2 ->
                                  pasInt # q1 #== 1
                                    #&& pasInt # q2 #== 1
                                    #&& pif
                                      (n1 #< n2)
                                      (pasByteStr # tn1 #== n1 #&& pasByteStr # tn2 #== n2)
                                      (n2 #< n1 #&& pasByteStr # tn1 #== n2 #&& pasByteStr # tn2 #== n1)
                            )
                  )
          )
          (pconstant False)
    )
    ( pnonEmpty assets $ \e1 after1 ->
        pnonEmpty after1 $ \e2 after2 ->
          pif
            (pisEmpty after2)
            ( plet (plam $ \entry pol name -> punpair entry $ \polD toksD -> pasByteStr # polD #== pol #&& pisOnlyTok name (pasMap # toksD)) $ \matchOne ->
                pif
                  (p1 #< p2)
                  (matchOne # e1 # p1 # n1 #&& matchOne # e2 # p2 # n2)
                  (matchOne # e1 # p2 # n2 #&& matchOne # e2 # p1 # n1)
            )
            (pconstant False)
    )
  where
    pisOnlyTok name toks =
      pnonEmpty toks $ \t rest ->
        pisEmpty rest #&& punpair t (\tn q -> pasByteStr # tn #== name #&& pasInt # q #== 1)

-- | Find the unique output paying to @Script(scriptHash)@, failing if 0 or >1.
puniqueOutputAtScript ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s r) ->
  Term s r
puniqueOutputAtScript scriptHash outputs k =
  let hasScript out =
        pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields out)))) $ \tag fs ->
          tag #== 1 #&& pasByteStr # pat 0 fs #== scriptHash
      noMoreAt = pfix $ \self -> plam $ \xs ->
        pcaseList xs (pconstant True) $ \o rest ->
          pif (hasScript o) (pconstant False) (self # rest)
   in ( pfix $ \self -> plam $ \xs ->
          pnonEmpty xs $ \o rest ->
            pif
              (hasScript o)
              (pguard (noMoreAt # rest) (k o))
              (self # rest)
      )
        # outputs

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/validation_trace/timeout_v1.main@.

Parameters in blueprint order: @computation_thread_token_policy_id@,
@thread_expiry_script_hash@.
-}
vtTimeoutV1 :: Term s (PData :--> PData :--> PData :--> PUnit)
vtTimeoutV1 = plam $ \threadPolicyD expiryHashD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pfieldsN 2 purposeFields $ \case
          [ownRef, optDatum] -> \_ ->
            plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
              pcheck $
                pholderReleasesToExpiry # threadPolicy # (pasByteStr # expiryHashD) # ownRef # tx
                  #|| pconstr
                    optDatum
                    ( \optTag optFs ->
                        pguard (optTag #== 0) $
                          pconstr (pat 1 (pconstrFields (pat 0 optFs))) $ \sTag sFs ->
                            pguard (sTag #== 0) $
                              pfieldsN 2 (pconstrFields redeemer) $ \case
                                [inIdxD, caseInIdxD] -> \_ ->
                                  pclosesIntoCase
                                    # threadPolicy
                                    # (pasInt # inIdxD)
                                    # (pasInt # caseInIdxD)
                                    # ownRef
                                    # (ptimeoutWinner # pat 0 sFs # plowerBound (pat txValidRange tx))
                                    # tx
                                _ -> \_ -> perror
                    )
          _ -> \_ -> perror
      ]

{- | @fraud_proofs/validation_trace/boundary_v1.main@.

Parameters in blueprint order: @one_step_resolver_script_hashes@,
@award_validator_script_hash@, @computation_thread_token_policy_id@,
@thread_expiry_script_hash@.
-}
vtBoundaryV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtBoundaryV1 env = plam $ \resolverHashesD awardHashD threadPolicyD expiryHashD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pfieldsN 2 purposeFields $ \case
          [ownRef, optDatum] -> \_ ->
            plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
              pcheck $
                pholderReleasesToExpiry # threadPolicy # (pasByteStr # expiryHashD) # ownRef # tx
                  #|| pconstr
                    redeemer
                    ( \rTag rFs ->
                        pcaseInt
                          rTag
                          [ pconstant False -- Cancel
                          , pconstr optDatum $ \optTag optFs ->
                              pguard (optTag #== 0) $
                                plet (pat 0 optFs) $ \stepDatum ->
                                  pconstr (pat 0 rFs) $ \actTag actFs ->
                                    pfieldsN 3 actFs $ \case
                                      [inIdxD, outIdxD, thirdD] -> \_ ->
                                        pcontinueVtFull env ProverOnly threadPolicy stepDatum (pasInt # inIdxD) (pasInt # outIdxD) ownRef tx $ \_ _ _ inStateOpt outHash outState ->
                                          pconstr inStateOpt $ \sTag sFs ->
                                            pguard (sTag #== 0) $
                                              pcaseInt
                                                actTag
                                                [ -- 0: PrepareResolution { input_index, output_index, evidence }
                                                  plet (pat 0 (pconstrFields thirdD)) $ \preState ->
                                                    plet (pasByteStr # pindexFrom0 (presolverIndex (pconstrTag (pat 7 (pconstrFields preState)))) (pasList # resolverHashesD)) $ \expectedHash ->
                                                      plet (pprepareResolution # pat 0 sFs # preState) $ \expectedState ->
                                                        outHash #== expectedHash #&& outState #== expectedState
                                                , -- 1: AwardTerminalPadding { input_index, output_index, terminal_state }
                                                  pconstrTag (pterminalFixedPointWinner # pat 0 sFs # thirdD) #== pconstant winnerChallengerWins
                                                    #&& outHash #== pasByteStr # awardHashD
                                                    #&& pisWinningResolution outState
                                                ]
                                      _ -> \_ -> perror
                          ]
                    )
          _ -> \_ -> perror
      ]

{- | @fraud_proofs/validation_trace/game_v1.main@.

Parameters in blueprint order: @boundary_validator_script_hash@,
@timeout_validator_script_hash@, @computation_thread_token_policy_id@,
@thread_expiry_script_hash@.
-}
vtGameV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtGameV1 env = plam $ \boundaryHashD timeoutHashD threadPolicyD expiryHashD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pfieldsN 2 purposeFields $ \case
          [ownRef, optDatum] -> \_ ->
            plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
              pcheck $
                pholderReleasesToExpiry # threadPolicy # (pasByteStr # expiryHashD) # ownRef # tx
                  #|| pconstr
                    optDatum
                    ( \optTag optFs ->
                        pguard (optTag #== 0) $
                          plet (pat 0 optFs) $ \stepDatum ->
                            pconstr redeemer $ \rTag rFs ->
                              pcaseInt
                                rTag
                                [ pconstant False -- Cancel
                                , pconstr (pat 0 rFs) $ \actTag actFs ->
                                    pfieldsN 2 actFs $ \case
                                      [inIdxD, outIdxD] -> \restFs ->
                                        pcontinueVtFull env Anyone threadPolicy stepDatum (pasInt # inIdxD) (pasInt # outIdxD) ownRef tx $ \inHash _ prover inStateOpt outHash outState ->
                                          pconstr inStateOpt $ \sTag sFs ->
                                            pguard (sTag #== 0) $
                                              pnonEmpty (pdropStatic txValidRange tx) $ \validRangeD after7 ->
                                                pclosedBounds env.disputeMaxValidityRangeMilliseconds validRangeD $ \lo hi ->
                                                  let thread = pat 0 sFs
                                                   in pcaseInt
                                                        actTag
                                                        [ -- 0: RevealOperator { input_index, output_index, proof }
                                                          pnonEmpty restFs $ \proofD _ ->
                                                            outHash #== inHash #&& outState #== prevealDefenderMidpoint # thread # proofD # lo # pI hi
                                                        , -- 1: RevealChallenger { input_index, output_index, proof }
                                                          pnonEmpty restFs $ \proofD _ ->
                                                            outHash #== inHash #&& outState #== prevealChallengerMidpoint env # thread # proofD # lo # pI hi
                                                        , -- 2: EnterResolution { input_index, output_index }
                                                          psignedBy # prover # (pasList # pat 0 after7)
                                                            #&& outHash #== pasByteStr # boundaryHashD
                                                            #&& outState #== penterResolution # thread # lo # pI hi
                                                        , -- 3: EnterChallengerTimeout { input_index, output_index }
                                                          pconstrTag (ptimeoutWinner # thread # lo) #/= pconstant winnerNeitherClaimValid
                                                            #&& outHash #== pasByteStr # timeoutHashD
                                                            #&& outState #== thread
                                                        ]
                                      _ -> \_ -> perror
                                ]
                    )
          _ -> \_ -> perror
      ]

{- | @fraud_proofs/validation_trace/dispute_v1.main@.

Parameters in blueprint order: @source_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
vtDisputeV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtDisputeV1 env = plam $ \sourceHashD threadPolicyD hubOracleD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pfieldsN 2 purposeFields $ \case
          [ownRef, optDatum] -> \_ ->
            plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
              pcheck $
                pconstr redeemer $ \rTag rFs ->
                  pcaseInt
                    rTag
                    [ -- 0: Cancel
                      pcancelVt threadPolicy optDatum rFs ownRef tx
                    , -- 1: Continue(Open { input_index, output_index, hub_ref_input_index, state_queue_node_ref_input_index, claim, challenger_root, step_count })
                      pfieldsN 7 (pconstrFields (pat 0 rFs)) $ \case
                        [inIdxD, outIdxD, hubRefIdxD, sqRefIdxD, claimD, chRootD, stepCountD] -> \_ ->
                          pevaluated (pasByteStr # chRootD) $
                            pevaluated (pasInt # stepCountD) $
                              plet (pasList # pat txReferenceInputs tx) $ \refs ->
                                plet (phubStateQueue (pasByteStr # hubOracleD) refs (pasInt # hubRefIdxD)) $ \sqPolicy ->
                                  pconstr optDatum $ \optTag optFs ->
                                    pguard (optTag #== 0) $
                                      pcontinueVtOpenerFull env ProverOnly threadPolicy (pat 0 optFs) (pasInt # inIdxD) (pasInt # outIdxD) ownRef tx $ \_ threadName _ inStateOpt outHash outState ->
                                        pguard (pisNone # inStateOpt) $
                                          pinput (pindexFrom0 (pasInt # sqRefIdxD) refs) $ \_ sqOut ->
                                            pnodeInfo sqPolicy (pconstant "MBLC") 4 sqOut $ \_ _ sqTokenName sqPayload _ _ ->
                                              plet (pnodeKey 4 sqTokenName) $ \headerHash ->
                                                pats [0, 1] (pconstrFields sqPayload) $ \case
                                                  [headerD, blockTimeD] ->
                                                    outHash #== pasByteStr # sourceHashD
                                                      #&& headerHash #== psliceBS # 4 # (plengthBS # threadName - 4) # threadName
                                                      #&& pcommittedClaimStructureIsValid # headerD # claimD
                                                      #&& outState #== pconstrOf 0 [pB headerHash, headerD, claimD, chRootD, stepCountD, blockTimeD]
                                                  _ -> perror
                        _ -> \_ -> perror
                    ]
          _ -> \_ -> perror
      ]

{- | @fraud_proofs/validation_trace/source_v1.main@.

Parameters in blueprint order: @case_v1_script_hash@,
@dispute_bond_validator_script_hash@, @dispute_bond_lovelace@,
@computation_thread_token_policy_id@, @protocol_params_policy_id@.
-}
vtSourceV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtSourceV1 env = plam $ \caseV1HashD bondValHashD bondLovelaceD threadPolicyD protocolPolicyD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pfieldsN 2 purposeFields $ \case
          [ownRef, optDatum] -> \_ ->
            plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
              pcheck $
                pconstr redeemer $ \rTag rFs ->
                  pcaseInt
                    rTag
                    [ -- 0: Cancel
                      pcancelVt threadPolicy optDatum rFs ownRef tx
                    , -- 1: Continue(VerifySource { input_index, output_index, challenger_terminal, challenger_terminal_proof })
                      pfieldsN 4 (pconstrFields (pat 0 rFs)) $ \case
                        [inIdxD, outIdxD, chTermD, chProofD] -> \_ ->
                          pats [txInputs, txReferenceInputs, txOutputs, txValidRange] tx $ \case
                            [inputsD, refsD, outputsD, validRangeD] ->
                              pconstr optDatum $ \optTag optFs ->
                                pguard (optTag #== 0) $
                                  pfieldsN 2 (pconstrFields (pat 0 optFs)) $ \case
                                    [proverD, stateOptD] -> \_ ->
                                      pconstr stateOptD $ \sTag sFs ->
                                        pguard (sTag #== 0) $
                                          pthreadInput threadPolicy ownRef (pasList # inputsD) (pasInt # inIdxD) $ \_ openerAda threadName ->
                                            pfieldsN 6 (pconstrFields (pat 0 sFs)) $ \case
                                              [hdrHashD, hdrD, claimD, chRootD, stepCountD, blockTimeD] -> \_ ->
                                                plet (pclaimEventKey claimD) $ \eventKeyD ->
                                                  plet (pat 3 (pconstrFields claimD)) $ \sourceD ->
                                                    pauthenticatedSourceWitnessSet hdrD eventKeyD sourceD perror $ \ws ->
                                                      pguard (psourceRequiresTraceOf sourceD ws) $
                                                        plet (phashMachineState # chTermD) $ \termHash ->
                                                          plet (pasInt # stepCountD) $ \stepCount ->
                                                            pats [7, 12] (pconstrFields chTermD) $ \case
                                                              [phaseD, verdictD] ->
                                                                pfieldsN 2 (pconstrFields chProofD) $ \case
                                                                  [pIdxD, pHashD] -> \_ ->
                                                                    pguard
                                                                      ( pconstrTag phaseD #== pconstant phaseTerminal
                                                                          #&& pconstrTag verdictD #== pconstant verdictRejected
                                                                          #&& pasInt # pIdxD #== stepCount
                                                                          #&& pasByteStr # pHashD #== termHash
                                                                          #&& pverifyTraceProofAgainstRoot # (pasByteStr # chRootD) # stepCount # chProofD
                                                                      )
                                                                      $ plet
                                                                        ( pasByteStr
                                                                            # pat 4 (pconstrFields (pat 5 (pconstrFields (pat 1 (pconstrFields claimD)))))
                                                                        )
                                                                      $ \preUtxosRoot ->
                                                                        plet (pasInt # blockTimeD) $ \blockTime ->
                                                                          plet
                                                                            ( pfindProtocolParamsFeesAndSlotConfig (pasByteStr # protocolPolicyD) (pasList # refsD) $ \a b slotCfgD ->
                                                                                phashMachineState # (pderiveInitialState # pconstant (I env.expectedNetworkId) # a # b # hdrD # (pblockSlotFromTime # slotCfgD # blockTime) # eventKeyD # sourceD # preUtxosRoot)
                                                                            )
                                                                            $ \initialHash ->
                                                                            pclosedBounds env.disputeMaxValidityRangeMilliseconds validRangeD $ \_ sourceTimeUpper ->
                                                                              pguard (pcaseCanOpen env # sourceTimeUpper # blockTime) $
                                                                              plet (pcaseNftName # (pasByteStr # hdrHashD) # eventKeyD # ownRef) $ \caseId ->
                                                                                plet (pasByteStr # caseV1HashD) $ \caseV1Hash ->
                                                                                  plet (pasList # outputsD) $ \outputs ->
                                                                                    puniqueOutputAtScript (pasByteStr # bondValHashD) outputs $ \bondOut ->
                                                                                      poutput bondOut $ \_ bondVal bondDatum _ ->
                                                                                        pnonEmpty (pasMap # bondVal) $ \bondAda bondAssets ->
                                                                                          poutput (pindexFrom0 (pasInt # outIdxD) outputs) $ \caseAddr caseVal caseDatum caseRef ->
                                                                                            pguard (pnoReferenceScript caseRef) $
                                                                                              pnonEmpty (pasMap # caseVal) $ \caseAda caseAssets ->
                                                                                                plet (padaOf caseAda) $ \caseLov ->
                                                                                                  plet (popenCase # hdrHashD # eventKeyD # chRootD # stepCountD # pB termHash # proverD # pB initialHash # pI sourceTimeUpper) $ \caseData ->
                                                                                                    pasInt # bondLovelaceD #<= padaOf bondAda
                                                                                                      #&& pisOnlyAsset # caseV1Hash # pbondMarkerName caseId # bondAssets
                                                                                                      #&& bondDatum #== pconstrOf 2 [pconstrOf 0 [hdrHashD, proverD, pB caseId]]
                                                                                                      #&& caseAddr #== pconstrOf 0 [pconstrOf 1 [caseV1HashD], pconstant (Constr 1 [])]
                                                                                                      #&& caseDatum #== pconstrOf 2 [caseData]
                                                                                                      #&& pisTwoSingleTokens threadPolicy threadName caseV1Hash caseId caseAssets
                                                                                                      #&& pconstant (caseFloorLovelace env) #<= caseLov
                                                                                                      #&& padaOf openerAda #<= caseLov
                                                                  _ -> \_ -> perror
                                                              _ -> perror
                                              _ -> \_ -> perror
                                    _ -> \_ -> perror
                            _ -> perror
                        _ -> \_ -> perror
                    ]
          _ -> \_ -> perror
      ]
