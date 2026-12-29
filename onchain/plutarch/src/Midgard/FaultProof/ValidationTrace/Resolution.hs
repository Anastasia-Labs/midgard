{- | Validation-trace one-step resolution, phase-prepare routing, and winning
semantic step builders (K079-vt-core): ports

* @onchain/aiken/lib/midgard/validation-resolution-v1.ak@ (100%);
* @onchain/aiken/lib/midgard/validation-resolver-v1.ak@ (100%);
* @onchain/aiken/lib/midgard/validation-semantic-v1.ak@ (100%).

Both 'pprepareSelected' and 'pcontinueWinning' route through
'pcontinueValidationTrace', which uses "Midgard.FaultProof.Thread"'s
'pthreadInput' so the D2 same-name thread-token uniqueness invariant is
enforced on every validation-trace step script.
-}
module Midgard.FaultProof.ValidationTrace.Resolution (
  -- * One-step resolution (@validation_resolution_v1@)
  phashOneStepEvidence,
  presolverIndex,
  poneStepBoundaryIsAuthenticated,
  pterminalFixedPointWinner,
  pprepareResolution,
  presolutionStateIsWellFormed,
  pprepareSemanticResolution,
  ppreparedResolutionIsWellFormed,
  pwinningResolution,
  pisWinningResolution,
  pwinningResolutionIsWellFormed,

  -- * Validation-trace step continuation (@common.continue_validation_trace@)
  pcontinueValidationTraceUnpacked,
  pcontinueValidationTraceOpenerFull,
  pcontinueValidationTraceFull,
  pcontinueValidationTrace,
  pwithVtSpendUnpacked,

  -- * Phase prepare & semantic winning (@validation_resolver_v1@, @validation_semantic_v1@)
  pcontinueAction,
  pprepareSelected,
  prepareSelectedValidator,
  pcontinueWinning,
  semanticWinningValidator,
  semanticWinningActionValidator,
  semanticWinningNoAuxWith,
  semanticWinningNoAuxValidator,
  semanticWinningActionValidator3,
  semanticWinningActionValidator4,
  pwithVtContextStep,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env (..))
import Midgard.FaultProof.Thread (Mover (..), psoleTokenName, pthreadInput)
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashMachineState,
  pmachineStateIsWellFormed,
  pstructuralTransitionIsValid,
  phaseTerminal,
  threadVersion,
  turnReadyForOneStep,
  winnerChallengerWins,
  winnerDefenderWins,
  winnerNeitherClaimValid,
 )
import Midgard.FaultProof.ValidationTrace.Expiry (pholderReleasesToExpiryUnpacked)
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pnoReferenceScript,
  poutput,
  pscriptContext,
  psignedBy,
  txFee,
  txInputs,
  txOutputs,
  txSignatories,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  pwrapsInt,
  (#&&),
  (#/=),
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Constants -------------------------------------------------------------------

resolutionVersion, preparedResolutionVersion, winningResolutionVersion :: Integer
resolutionVersion = 1
preparedResolutionVersion = 1
winningResolutionVersion = 1

oneStepEvidenceDomain :: ByteString
oneStepEvidenceDomain = "MidgardValidationOneStepEvidenceV1"

-- Resolution (@validation_resolution_v1@) -------------------------------------

-- | @validation_resolution_v1.hash_one_step_evidence@.
phashOneStepEvidence :: Term s PData -> Term s PData -> Term s PByteString
phashOneStepEvidence transition auxiliary =
  pblake2b_256
    # ( pconstant oneStepEvidenceDomain
          <> (pserialiseData # (plistData # (pconsBuiltin # transition # (pconsBuiltin # auxiliary # pcon PNil))))
      )

-- | @validation_resolution_v1.resolver_index@, taking the phase tag (0..13).
presolverIndex :: Term s PInteger -> Term s PInteger
presolverIndex phaseTag =
  pcaseInt phaseTag [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, -1]

-- | @validation_resolution_v1.one_step_boundary_is_authenticated@.
poneStepBoundaryIsAuthenticated :: Term s (PData :--> PData :--> PBool)
poneStepBoundaryIsAuthenticated = phoistAcyclic $ plam $ \dispute preState ->
  pats [1, 6, 7, 8, 15] (pconstrFields dispute) $ \case
    [verD, lowD, highD, agreedLowD, turnD] ->
      pasInt # verD #== pconstant threadVersion
        #&& pconstrTag turnD #== pconstant turnReadyForOneStep
        #&& pasInt # highD #== pasInt # lowD + 1
        #&& pconstrTag (pat 7 (pconstrFields preState)) #/= pconstant phaseTerminal
        #&& pmachineStateIsWellFormed # preState
        #&& phashMachineState # preState #== pasByteStr # agreedLowD
    _ -> perror

-- | @validation_resolution_v1.terminal_fixed_point_winner@.
pterminalFixedPointWinner :: Term s (PData :--> PData :--> PData)
pterminalFixedPointWinner = phoistAcyclic $ plam $ \dispute terminalState ->
  pats [1, 6, 7, 8, 9, 10, 15] (pconstrFields dispute) $ \case
    [verD, lowD, highD, agreedLowD, defHighD, chalHighD, turnD] ->
      plet (pasByteStr # agreedLowD) $ \agreedLow ->
        pguard
          ( pasInt # verD #== pconstant threadVersion
              #&& pconstrTag turnD #== pconstant turnReadyForOneStep
              #&& pasInt # highD #== pasInt # lowD + 1
              #&& pconstrTag (pat 7 (pconstrFields terminalState)) #== pconstant phaseTerminal
              #&& phashMachineState # terminalState #== agreedLow
          )
          $ pif
            (pasByteStr # defHighD #== agreedLow)
            (pconstant (Constr winnerDefenderWins []))
            ( pif
                (pasByteStr # chalHighD #== agreedLow)
                (pconstant (Constr winnerChallengerWins []))
                (pconstant (Constr winnerNeitherClaimValid []))
            )
    _ -> perror

-- | @validation_resolution_v1.prepare@.
pprepareResolution :: Term s (PData :--> PData :--> PData)
pprepareResolution = phoistAcyclic $ plam $ \dispute preState ->
  pats [1, 6, 7, 8, 9, 10, 15] (pconstrFields dispute) $ \case
    [verD, lowD, highD, agreedLowD, defHighD, chalHighD, turnD] ->
      pguard
        ( pasInt # verD #== pconstant threadVersion
            #&& pconstrTag turnD #== pconstant turnReadyForOneStep
            #&& pasInt # highD #== pasInt # lowD + 1
            #&& pconstrTag (pat 7 (pconstrFields preState)) #/= pconstant phaseTerminal
            #&& pmachineStateIsWellFormed # preState
            #&& phashMachineState # preState #== pasByteStr # agreedLowD
        )
        $ pconstrOf 0 [pconstant (I resolutionVersion), preState, defHighD, chalHighD]
    _ -> perror

-- | @validation_resolution_v1.state_is_well_formed@.
presolutionStateIsWellFormed :: Term s (PData :--> PBool)
presolutionStateIsWellFormed = phoistAcyclic $ plam $ \stateData ->
  pfieldsN 4 (pconstrFields stateData) $ \case
    [verD, preState, opHashD, chalHashD] -> \_ ->
      plet (pasByteStr # opHashD) $ \opHash ->
        plet (pasByteStr # chalHashD) $ \chalHash ->
          pasInt # verD #== pconstant resolutionVersion
            #&& pmachineStateIsWellFormed # preState
            #&& pconstrTag (pat 7 (pconstrFields preState)) #/= pconstant phaseTerminal
            #&& plengthBS # opHash #== 32
            #&& plengthBS # chalHash #== 32
            #&& pinvert (opHash #== chalHash)
    _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | @validation_resolution_v1.prepare_semantic_resolution@.
pprepareSemanticResolution :: Term s (PData :--> PData :--> PData :--> PData)
pprepareSemanticResolution = phoistAcyclic $ plam $ \stateData transition auxiliary ->
  pguard (presolutionStateIsWellFormed # stateData) $
    pfieldsN 4 (pconstrFields stateData) $ \case
      [_, preState, _, chalHashD] -> \_ ->
        pfieldsN 2 (pconstrFields transition) $ \case
          [_, claimedSuccessor] -> \_ ->
            pguard
              ( phashMachineState # claimedSuccessor #== pasByteStr # chalHashD
                  #&& pstructuralTransitionIsValid # preState # transition
              )
              $ pconstrOf
                0
                [ pconstant (I preparedResolutionVersion)
                , stateData
                , pforgetData (pdata (phashOneStepEvidence transition auxiliary))
                ]
          _ -> \_ -> error "pfieldsN 2 binds two fields"
      _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | @validation_resolution_v1.prepared_resolution_is_well_formed@.
ppreparedResolutionIsWellFormed :: Term s (PData :--> PBool)
ppreparedResolutionIsWellFormed = phoistAcyclic $ plam $ \stateData ->
  pfieldsN 3 (pconstrFields stateData) $ \case
    [verD, resolution, evidenceHashD] -> \_ ->
      pasInt # verD #== pconstant preparedResolutionVersion
        #&& presolutionStateIsWellFormed # resolution
        #&& plengthBS # (pasByteStr # evidenceHashD) #== 32
    _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @validation_resolution_v1.winning_resolution@.
pwinningResolution :: Term s PData
pwinningResolution = pconstant (Constr 0 [I winningResolutionVersion])

-- | A written winning state must match the exact constructor and arity.
pisWinningResolution :: Term s PData -> Term s PBool
pisWinningResolution stateData = pwrapsInt # pconstant winningResolutionVersion # stateData

-- | @validation_resolution_v1.winning_resolution_is_well_formed@.
pwinningResolutionIsWellFormed :: Term s PData -> Term s PBool
pwinningResolutionIsWellFormed stateData =
  pconstr stateData $ \_ fs -> pnonEmpty fs $ \ver _ -> pasInt # ver #== pconstant winningResolutionVersion

-- Validation-trace continuation (@common.continue_validation_trace@) ----------

pcontinueValidationTraceBody ::
  Bool ->
  Env ->
  Mover ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PBool) ->
  Term s PBool
pcontinueValidationTraceBody preserveExpiry env mover threadPolicy proverD inExpiryHeader inputIndex outputIndex ownOutRef txFields k =
  pats wanted txFields $ \bound ->
    let fieldAt i = case lookup i (zip wanted bound) of
          Just x -> x
          Nothing -> error $ "pcontinueValidationTraceBody: missing tx field " <> show i
        inputs = pasList # fieldAt txInputs
        outputs = pasList # fieldAt txOutputs
        fee = pasInt # fieldAt txFee
        withAuth body = case mover of
          Anyone -> body (pasByteStr # proverD)
          ProverOnly ->
            plet (pasByteStr # proverD) $ \prover ->
              pguard (psignedBy # prover # (pasList # fieldAt txSignatories)) (body prover)
     in withAuth $ \prover ->
          plet inputs $ \inps ->
            pthreadInput threadPolicy ownOutRef inps inputIndex $ \inAddr spentAda tokenName ->
              poutput (pindexFrom0 outputIndex outputs) $ \outAddr outValue outDatum outRefScript ->
                pconstr (pat 0 (pconstrFields outAddr)) $ \credTag credFs ->
                  pguard (credTag #== 1) $
                    pnonEmpty (pasMap # outValue) $ \outAda outAssets ->
                      plet (padaOf spentAda) $ \spentLov ->
                        plet (padaOf outAda) $ \keptLov ->
                          let feeOk =
                                pif
                                  (pnonEmpty inps (\_ rest -> pisEmpty rest))
                                  ( plet fee $ \f ->
                                      spentLov - keptLov #<= pif (f #<= pconstant env.maxDisputeMoveFeeLovelace) f (pconstant env.maxDisputeMoveFeeLovelace)
                                  )
                                  (spentLov #<= keptLov)
                           in pguard
                                ( feeOk
                                    #&& psoleTokenName # threadPolicy # outAssets #== tokenName
                                    #&& pnoReferenceScript outRefScript
                                )
                                $ pconstr (pinlineDatum outDatum)
                                $ \dTag dFs ->
                                  pguard (dTag #== 0) $
                                    unpackOut dFs $ \outProverD outStateOpt outExpiryHeader ->
                                      pguard
                                        ( let proverOk = pasByteStr # outProverD #== prover
                                           in if preserveExpiry then proverOk #&& outExpiryHeader #== inExpiryHeader else proverOk
                                        )
                                        $ pconstr outStateOpt
                                        $ \oTag oFs ->
                                          pguard (oTag #== 0) $
                                            pnonEmpty oFs $ \outState moreO ->
                                              pnoMore moreO $
                                                k inAddr tokenName prover (pasByteStr # pat 0 credFs) outState
  where
    wanted = case mover of
      Anyone -> [txInputs, txOutputs, txFee]
      ProverOnly -> [txInputs, txOutputs, txFee, txSignatories]
    unpackOut fs cont
      | preserveExpiry =
          pfieldsN 3 fs $ \case
            [p, s, h] -> \more -> pnoMore more (cont p s h)
            _ -> \_ -> error "pfieldsN 3 binds three fields"
      | otherwise =
          pfieldsN 2 fs $ \case
            [p, s] -> \more -> pnoMore more (cont p s (pconstant (Constr 0 [])))
            _ -> \_ -> error "pfieldsN 2 binds two fields"

{- | Unpacked 3-field validation-trace step continuation taking @(proverD,
expiryHeaderD)@ already unpacked by 'pwithVtSpendUnpacked' (avoiding any
re-unpack of input @StepDatum@). Passes
@(inAddr, tokenName, prover, outScriptHash, outState)@ to @k@.
-}
pcontinueValidationTraceUnpacked ::
  Env ->
  Mover ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PBool) ->
  Term s PBool
pcontinueValidationTraceUnpacked = pcontinueValidationTraceBody True

{- | Pre-case opener step continuation (2-field @StepDatum { fraud_prover, data }@,
used exclusively by @dispute_v1@ before a case or defender reserve exists).
-}
pcontinueValidationTraceOpenerFull ::
  Env ->
  Mover ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PByteString -> Term s PData -> Term s PBool) ->
  Term s PBool
pcontinueValidationTraceOpenerFull env mover threadPolicy stepDatum inputIndex outputIndex ownOutRef txFields k =
  pnonEmpty (pconstrFields stepDatum) $ \proverD afterP ->
    pcontinueValidationTraceBody False env mover threadPolicy proverD (pconstant (Constr 0 [])) inputIndex outputIndex ownOutRef txFields $ \inAddr tokenName prover outHash outState ->
      k inAddr tokenName prover (pat 0 afterP) outHash outState

{- | Full validation-trace step continuation (3-field @StepDatum { fraud_prover,
data, expiry_header }@ with @out_expiry_header == in_expiry_header@), passing
@(inAddr, tokenName, prover, inputStateOpt, outScriptHash, outState)@ to @k@.
Unused arguments are dropped at Haskell compile time.
-}
pcontinueValidationTraceFull ::
  Env ->
  Mover ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PByteString -> Term s PData -> Term s PBool) ->
  Term s PBool
pcontinueValidationTraceFull env mover threadPolicy stepDatum inputIndex outputIndex ownOutRef txFields k =
  pfieldsN 3 (pconstrFields stepDatum) $ \case
    [proverD, inStateOpt, inExpiryHeader] -> \_ ->
      pcontinueValidationTraceBody True env mover threadPolicy proverD inExpiryHeader inputIndex outputIndex ownOutRef txFields $ \inAddr tokenName prover outHash outState ->
        k inAddr tokenName prover inStateOpt outHash outState
    _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | Port of @fraud_proofs/common.continue_validation_trace@ for 3-field
validation-trace dispute threads: enforces mover authorization ('ProverOnly' or
'Anyone'), 'pthreadInput' (including D2 same-name sibling-thread uniqueness),
the @thread_fee@ lovelace rule at @env.maxDisputeMoveFeeLovelace@, continued
script output, thread token, absence of reference script, and exact 3-field
@StepDatum { fraud_prover, data: Some(output_state), expiry_header }@ with
verbatim @expiry_header@ preservation.
-}
pcontinueValidationTrace ::
  Env ->
  Mover ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PByteString -> Term s PData -> Term s PBool) ->
  Term s PBool
pcontinueValidationTrace env mover threadPolicy stepDatum inputIndex outputIndex ownOutRef txFields k =
  pcontinueValidationTraceFull env mover threadPolicy stepDatum inputIndex outputIndex ownOutRef txFields $ \_ _ _ inState outHash outState ->
    k inState outHash outState

{- | Single-unpack spend wrapper for validation-trace resolution, staging, and
CEK spend validators. Unpacks the 3-field @StepDatum@ once before branching on
the redeemer tag:

* @rTag == 0@ (@Cancel@ \/ @ReleaseToExpiry@): delegates directly to
  'pholderReleasesToExpiryUnpacked' before inspecting @stateOptD@, allowing
  @thread_expiry_v1@ to burn the thread token and refund the defender from any
  stage (even with @None@ inner state) after case expiry;
* @rTag == 1@ (@Continue(action)@): checks exact 1-field redeemer, unpacks
  @Some(inState)@ (L14), and invokes
  @k txFields ownOutRef proverD expiryHeaderD inState action@.
-}
pwithVtSpendUnpacked ::
  Term s PByteString ->
  Term s PData ->
  ( Term s (PBuiltinList PData) ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PBool
  ) ->
  Term s PUnit
pwithVtSpendUnpacked threadPolicy ctx k =
  pscriptContext ctx $ \txFields redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pnonEmpty purposeFields $ \ownOutRef afterRef ->
          pcheck $
            pconstr (pat 0 afterRef) $ \dOptTag dOptFs ->
              pguard (dOptTag #== 0) $
                pfieldsN 3 (pconstrFields (pat 0 dOptFs)) $ \case
                  [proverD, stateOptD, expiryHeaderD] -> \_ ->
                    pconstr redeemer $ \rTag rFs ->
                      pcaseInt
                        rTag
                        [ pholderReleasesToExpiryUnpacked # threadPolicy # expiryHeaderD # ownOutRef # txFields
                        , pnonEmpty rFs $ \action moreR ->
                            pnoMore moreR $
                              pconstr stateOptD $ \sTag sFs ->
                                pguard (sTag #== 0) $
                                  k txFields ownOutRef proverD expiryHeaderD (pat 0 sFs) action
                        ]
                  _ -> \_ -> error "pfieldsN 3 binds three fields"
      ]

-- Phase prepare (@validation_resolver_v1@) ------------------------------------

{- | @validation_resolver_v1.prepare_selected@. Matches Aiken's lazy binding of
@expected_output_state = prepare_semantic_resolution(...)@: evaluates it only
after @state.pre_state.phase == expected_phase@ and
@output_script_hash == semantic_resolver_script_hash@ pass.
-}
pprepareSelected ::
  Env ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pprepareSelected env expectedPhase resolverHashes threadPolicy datumOpt redeemer ownOutRef txFields =
  pconstr redeemer $ \rTag rFs ->
    pguard (rTag #== 1) $
      pnonEmpty rFs $ \action moreR ->
        pnoMore moreR $
          pfieldsN 5 (pconstrFields action) $ \case
            [inIdxD, outIdxD, resolverIdxD, transition, auxiliary] -> \_ ->
              pconstr datumOpt $ \dOptTag dOptFs ->
                pguard (dOptTag #== 0) $
                  plet (pasByteStr # pindexFrom0 (pasInt # resolverIdxD) resolverHashes) $ \selectedResolverHash ->
                    pcontinueValidationTrace
                      env
                      ProverOnly
                      threadPolicy
                      (pat 0 dOptFs)
                      (pasInt # inIdxD)
                      (pasInt # outIdxD)
                      ownOutRef
                      txFields
                      $ \inStateOpt outHash outState ->
                        pconstr inStateOpt $ \sTag sFs ->
                          pguard (sTag #== 0) $
                            plet (pat 0 sFs) $ \state ->
                              pconstrTag (pat 7 (pconstrFields (pat 1 (pconstrFields state)))) #== expectedPhase
                                #&& outHash #== selectedResolverHash
                                #&& outState #== pprepareSemanticResolution # state # transition # auxiliary
            _ -> \_ -> error "pfieldsN 5 binds five fields"

{- | Validator builder for all 13 phase-prepare validators
(@validation_trace/{compact_binding,input_sets,script_sources,cek,...}_v1.main@).
Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
prepareSelectedValidator :: Env -> Integer -> Term s (PData :--> PData :--> PData :--> PUnit)
prepareSelectedValidator env expectedPhase = plam $ \resolverHashesData threadPolicyData ctx ->
  plet (pasByteStr # threadPolicyData) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \tx ownRef proverD expiryHeaderD state action ->
      pfieldsN 5 (pconstrFields action) $ \case
        [inIdxD, outIdxD, resolverIdxD, transition, auxiliary] -> \_ ->
          plet (pasByteStr # pindexFrom0 (pasInt # resolverIdxD) (pasList # resolverHashesData)) $ \selectedResolverHash ->
            pcontinueValidationTraceUnpacked
              env
              ProverOnly
              threadPolicy
              proverD
              expiryHeaderD
              (pasInt # inIdxD)
              (pasInt # outIdxD)
              ownRef
              tx
              $ \_ _ _ outHash outState ->
                pconstrTag (pat 7 (pconstrFields (pat 1 (pconstrFields state)))) #== pconstant expectedPhase
                  #&& outHash #== selectedResolverHash
                  #&& outState #== pprepareSemanticResolution # state # transition # auxiliary
        _ -> \_ -> error "pfieldsN 5 binds five fields"

-- Semantic winning (@validation_semantic_v1@) ---------------------------------

{- | Core winning-resolution continuation taking already-unpacked @(proverD,
expiryHeaderD, prepared)@ from 'pwithVtSpendUnpacked'.
-}
pcontinueWinningState ::
  Env ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  (Term s PData -> Term s PBool) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pcontinueWinningState env expectedPhase awardHash threadPolicy proverD expiryHeaderD prepared inputIndex outputIndex transition auxiliary semanticPred ownOutRef txFields =
  pcontinueValidationTraceUnpacked
    env
    Anyone
    threadPolicy
    proverD
    expiryHeaderD
    inputIndex
    outputIndex
    ownOutRef
    txFields
    $ \_ _ _ outHash outState ->
      pfieldsN 3 (pconstrFields prepared) $ \case
        [_, resolution, evidenceHashD] -> \_ ->
          plet (pat 1 (pconstrFields resolution)) $ \preState ->
            pconstrTag (pat 7 (pconstrFields preState)) #== expectedPhase
              #&& phashOneStepEvidence transition auxiliary #== pasByteStr # evidenceHashD
              #&& semanticPred preState
              #&& outHash #== awardHash
              #&& pisWinningResolution outState
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @validation_semantic_v1.continue_winning@.
pcontinueWinning ::
  Env ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  (Term s PData -> Term s PBool) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pcontinueWinning env expectedPhase awardHash threadPolicy datumOpt inputIndex outputIndex transition auxiliary semanticPred ownOutRef txFields =
  pconstr datumOpt $ \dOptTag dOptFs ->
    pguard (dOptTag #== 0) $
      pfieldsN 3 (pconstrFields (pat 0 dOptFs)) $ \case
        [proverD, inStateOpt, expiryHeaderD] -> \_ ->
          pconstr inStateOpt $ \sTag sFs ->
            pguard (sTag #== 0) $
              pcontinueWinningState
                env
                expectedPhase
                awardHash
                threadPolicy
                proverD
                expiryHeaderD
                (pat 0 sFs)
                inputIndex
                outputIndex
                transition
                auxiliary
                semanticPred
                ownOutRef
                txFields
        _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | Validator builder for semantic winning validators that take
@(award_script_hash, computation_thread_policy_id)@ and unpack their own
@Continue@ redeemer before delegating to 'pcontinueWinningState'.
-}
semanticWinningValidator ::
  Env ->
  Integer ->
  (Term s PData -> Term s (PBuiltinList PData) -> (Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData -> (Term s PData -> Term s PBool) -> Term s PBool) -> Term s PBool) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
semanticWinningValidator env expectedPhase runAction = plam $ \awardHashData threadPolicyData ctx ->
  plet (pasByteStr # threadPolicyData) $ \threadPolicy ->
    pscriptContext ctx $ \txFields redeemer purpose purposeFields ->
      pcaseInt
        purpose
        [ perror
        , pnonEmpty purposeFields $ \ownOutRef afterRef ->
            pcheck $
              pconstr (pat 0 afterRef) $ \dOptTag dOptFs ->
                pguard (dOptTag #== 0) $
                  pfieldsN 3 (pconstrFields (pat 0 dOptFs)) $ \case
                    [proverD, stateOptD, expiryHeaderD] -> \_ ->
                      pconstr redeemer $ \rTag _ ->
                        pif
                          (rTag #== 0)
                          (pholderReleasesToExpiryUnpacked # threadPolicy # expiryHeaderD # ownOutRef # txFields)
                          ( pconstr stateOptD $ \sTag sFs ->
                              pguard (sTag #== 0) $
                                runAction redeemer txFields $ \inIdx outIdx transition auxiliary semanticPred ->
                                  pcontinueWinningState
                                    env
                                    (pconstant expectedPhase)
                                    (pasByteStr # awardHashData)
                                    threadPolicy
                                    proverD
                                    expiryHeaderD
                                    (pat 0 sFs)
                                    inIdx
                                    outIdx
                                    transition
                                    auxiliary
                                    semanticPred
                                    ownOutRef
                                    txFields
                          )
                    _ -> \_ -> error "pfieldsN 3 binds three fields"
        ]

runSemanticWinning ::
  Env ->
  Integer ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  ( Term s PData ->
    Term s (PBuiltinList PData) ->
    (Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData -> (Term s PData -> Term s PBool) -> Term s PBool) ->
    Term s PBool
  ) ->
  Term s PUnit
runSemanticWinning env expectedPhase awardHashData threadPolicyData ctx runAction =
  plet (pasByteStr # threadPolicyData) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \tx ownRef proverD expiryHeaderD prepared action ->
      runAction action tx $ \inIdx outIdx transition auxiliary semanticPred ->
        pcontinueWinningState
          env
          (pconstant expectedPhase)
          (pasByteStr # awardHashData)
          threadPolicy
          proverD
          expiryHeaderD
          prepared
          inIdx
          outIdx
          transition
          auxiliary
          semanticPred
          ownRef
          tx

{- | Action-unpacked semantic winning validator builder taking
@(award_script_hash, computation_thread_policy_id)@. Uses
'pwithVtSpendUnpacked' so @rTag == 0@ releases to @thread_expiry_v1@ and
@rTag == 1@ passes the unpacked @Continue@ action directly to @runAction@.
-}
semanticWinningActionValidator ::
  Env ->
  Integer ->
  ( Term s PData ->
    Term s (PBuiltinList PData) ->
    (Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData -> (Term s PData -> Term s PBool) -> Term s PBool) ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
semanticWinningActionValidator env expectedPhase runAction =
  plam $ \awardHashData threadPolicyData ctx ->
    runSemanticWinning env expectedPhase awardHashData threadPolicyData ctx runAction

{- | 2-parameter @NoAuxiliaryWitness@ semantic winning validator builder taking
@(award_script_hash, computation_thread_policy_id)@ and a Haskell-level check
@pre -> transition -> PBool@ (so fast wrappers such as
'pverifyScriptIntegrityStageSemanticsFast' inline with zero UPLC overhead).
-}
semanticWinningNoAuxWith ::
  Env ->
  Integer ->
  (forall s'. Term s' PData -> Term s' PData -> Term s' PBool) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
semanticWinningNoAuxWith env expectedPhase verifyFn =
  semanticWinningActionValidator env expectedPhase $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> verifyFn pre transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | 2-parameter @NoAuxiliaryWitness@ semantic winning validator builder taking
@(award_script_hash, computation_thread_policy_id)@. Unpacks the 3-field
@Continue(action)@ (@input_index@, @output_index@, @transition@) and verifies
@verifyFn # pre # transition@ under @Constr 0 []@ (@NoAuxiliaryWitness@).
-}
semanticWinningNoAuxValidator ::
  Env ->
  Integer ->
  (forall s'. Term s' (PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
semanticWinningNoAuxValidator env expectedPhase verifyFn =
  semanticWinningNoAuxWith env expectedPhase (\pre transition -> verifyFn # pre # transition)

{- | 3-parameter action-unpacked semantic winning validator builder taking
@(award_script_hash, computation_thread_policy_id, extra_policy_id)@.
-}
semanticWinningActionValidator3 ::
  Env ->
  Integer ->
  ( Term s PByteString ->
    Term s PData ->
    Term s (PBuiltinList PData) ->
    (Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData -> (Term s PData -> Term s PBool) -> Term s PBool) ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
semanticWinningActionValidator3 env expectedPhase runAction =
  plam $ \awardHashData threadPolicyData extraData ctx ->
    runSemanticWinning env expectedPhase awardHashData threadPolicyData ctx (runAction (pasByteStr # extraData))

{- | 4-parameter action-unpacked semantic winning validator builder taking
@(award_script_hash, computation_thread_policy_id, extra_1, extra_2)@.
-}
semanticWinningActionValidator4 ::
  Env ->
  Integer ->
  ( Term s PByteString ->
    Term s PByteString ->
    Term s PData ->
    Term s (PBuiltinList PData) ->
    (Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData -> (Term s PData -> Term s PBool) -> Term s PBool) ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
semanticWinningActionValidator4 env expectedPhase runAction =
  plam $ \awardHashData threadPolicyData extra1Data extra2Data ctx ->
    runSemanticWinning env expectedPhase awardHashData threadPolicyData ctx (runAction (pasByteStr # extra1Data) (pasByteStr # extra2Data))

{- | Shared @ProverOnly@ CEK context-step spend wrapper. Unpacks
@Continue(VerifyContext { input_index, output_index, _, auxiliary })@ (or
@{ input_index, output_index }@ when @readAux == False@) and
@Some(StepDatum { data: Some(inState) })@, delegating directly to
'pwithVtSpendUnpacked' and 'pcontinueValidationTraceUnpacked' so @stepDatum@
is unpacked only once.
-}
pwithVtContextStep ::
  Env ->
  Bool ->
  Term s PByteString ->
  Term s PData ->
  ( Term s (PBuiltinList PData) ->
    Term s PData ->
    Term s PData ->
    Term s PByteString ->
    Term s PData ->
    Term s PBool
  ) ->
  Term s PUnit
pwithVtContextStep env readAux threadPolicy ctx k =
  plet threadPolicy $ \tp ->
    pwithVtSpendUnpacked tp ctx $ \tx ownRef proverD expiryHeaderD inState action ->
      let idxs = if readAux then [0, 1, 3] else [0, 1]
       in pats idxs (pconstrFields action) $ \boundFs ->
            let (inIdxD, outIdxD, auxD) = case boundFs of
                  [a, b, c] -> (a, b, c)
                  [a, b] -> (a, b, pconstant (Constr 0 []))
                  _ -> error "pwithVtContextStep: unexpected field count"
             in pcontinueValidationTraceUnpacked
                  env
                  ProverOnly
                  tp
                  proverD
                  expiryHeaderD
                  (pasInt # inIdxD)
                  (pasInt # outIdxD)
                  ownRef
                  tx
                  $ \_ _ _ outHash outState ->
                    k tx inState auxD outHash outState

-- | Unpack @Continue(action)@ (tag 1) on a validation-trace spend redeemer.
pcontinueAction ::
  Term s PData ->
  (Term s (PBuiltinList PData) -> Term s PBool) ->
  Term s PBool
pcontinueAction redeemer k =
  pconstr redeemer $ \rTag rFs ->
    pguard (rTag #== 1) $
      pnonEmpty rFs $ \action moreR ->
        pnoMore moreR $
          k (pconstrFields action)
