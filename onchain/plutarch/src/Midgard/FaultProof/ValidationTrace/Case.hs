{- | Validation-case transitions, configuration lookups, and challenger bond
(K080-vt-case): ports

* @onchain/aiken/lib/midgard/validation-case-v1.ak@ (remaining 226 live lines
  beside @thread_version@ landed in @K079-vt-core@);
* @onchain/aiken/lib/midgard/validation-case-config-v1.ak@ (100% — config and
  hub-oracle reference-input lookups);
* @onchain/aiken/lib/midgard/dispute-bond-v1.ak@ (100% — challenger bond spend
  logic and validator builder).

Ledger invariants relied on:

* L3: the Ada entry is first in an input or reference-input value; case, config,
  and hub policies are script hashes, never Ada.
* L10: a transaction's redeemers map carries at most one entry per @ScriptPurpose@.

Precondition notes for callers: functions taking @CaseV1@, @ValidationMachineStateV1@,
@ValidationTraceProof@, @DisputeWinner@, @DisputeBondV1@, or @SpendRedeemer@ as
raw @Data@ read fields by position (D1) and expect well-typed Aiken
representations. 'pgetConfig' and 'phubFraudProof' validate the inline datum
shape of @CaseConfigV1@ and @Address@ to match Aiken's runtime casts verbatim.
-}
module Midgard.FaultProof.ValidationTrace.Case (
  -- * Case constants and tags (@validation_case_v1@)
  caseVersion,
  threadReserveLovelace,
  threadFloorLovelace,
  caseFloorLovelace,
  caseRedeemerVerifySource,
  caseRedeemerDefend,
  caseRedeemerThreadClose,
  caseRedeemerCaseClose,
  caseRedeemerBurnThreadToken,
  outcomeConvicted,
  outcomeDefenderWon,
  outcomeNoValidClaim,
  treasuryAddressData,
  ptreasuryAddress,

  -- * Token names (@validation_case_v1@)
  pcaseNftName,
  pbondMarkerName,
  pthreadTokenName,
  preceiptTokenName,

  -- * Case lifecycle (@validation_case_v1@)
  pdefenseDeadline,
  popenCase,
  pdefenseIsValid,
  pdefend,
  popenThread,
  pcloseThread,
  plostDefenseReceipt,
  pthreadLeftoverAddress,
  pcaseCanClose,
  pcaseOutcome,
  pchallengerBondAddress,

  -- * Case configuration and hub lookups (@validation_case_config_v1@)
  configAssetName,
  hubOracleAssetName,
  pgetConfig,
  phubActiveOperators,
  phubFraudProof,

  -- * Challenger bond (@dispute_bond_v1@)
  pdisputeBondSpend,
  disputeBondValidator,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env (..), protocolTreasuryScriptHash)
import Midgard.FaultProof.ValidationTrace.Core (
  maxDisputeDurationMilliseconds,
  pcharge,
  pconstrTag,
  phashMachineState,
  phaseTerminal,
  pverifyTraceProofAgainstRoot,
  threadFeeReserveLovelace,
  threadVersion,
  turnAwaitingOperator,
  turnReadyForOneStep,
  verdictAccepted,
 )
import Midgard.FaultProof.ValidationTrace.Yields (pfindSpendRedeemer)
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  poutRefEq,
  poutput,
  pquantityIn,
  pscriptContext,
  txInputs,
  txRedeemers,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.Mpf.Proof (pinsertRoot)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Case constants & tags -------------------------------------------------------

caseVersion :: Integer
caseVersion = 1

threadReserveLovelace :: Env -> Integer
threadReserveLovelace = threadFeeReserveLovelace

threadFloorLovelace :: Env -> Integer
threadFloorLovelace env = env.fraudProofOutputLovelace + threadReserveLovelace env

caseFloorLovelace :: Env -> Integer
caseFloorLovelace env = env.fraudProofOutputLovelace + env.maxDisputeMoveFeeLovelace

caseRedeemerVerifySource, caseRedeemerDefend, caseRedeemerThreadClose :: Integer
caseRedeemerCaseClose, caseRedeemerBurnThreadToken :: Integer
caseRedeemerVerifySource = 0
caseRedeemerDefend = 1
caseRedeemerThreadClose = 2
caseRedeemerCaseClose = 3
caseRedeemerBurnThreadToken = 4

outcomeConvicted, outcomeDefenderWon, outcomeNoValidClaim :: Integer
outcomeConvicted = 0
outcomeDefenderWon = 1
outcomeNoValidClaim = 2

-- | @validation_case_v1.treasury_address@ as Plutus @Data@.
treasuryAddressData :: Env -> Data
treasuryAddressData env =
  Constr 0 [Constr 1 [B (protocolTreasuryScriptHash env)], Constr 1 []]

-- | @validation_case_v1.treasury_address@.
ptreasuryAddress :: Env -> Term s PData
ptreasuryAddress = pconstant . treasuryAddressData

pfromVerificationKey :: Term s PData -> Term s PData
pfromVerificationKey vkhD =
  pconstrOf 0 [pconstrOf 0 [vkhD], pconstant (Constr 1 [])]

-- Token names (@validation_case_v1@) ------------------------------------------

-- | @validation_case_v1.case_nft_name@.
pcaseNftName :: Term s (PByteString :--> PData :--> PData :--> PByteString)
pcaseNftName = phoistAcyclic $ plam $ \blockHeaderHash eventKey openerOutRef ->
  pguard (plengthBS # blockHeaderHash #== 28) $
    pblake2b_256
      # (blockHeaderHash <> (pserialiseData # eventKey) <> (pserialiseData # openerOutRef))

-- | @validation_case_v1.bond_marker_name@.
pbondMarkerName :: Term s PByteString -> Term s PByteString
pbondMarkerName caseIdTerm =
  plet caseIdTerm $ \caseId ->
    pguard (plengthBS # caseId #== 32) $
      pblake2b_256 # (pconstant "bond" <> caseId)

-- | @validation_case_v1.thread_token_name@.
pthreadTokenName :: Term s PByteString -> Term s PByteString -> Term s PByteString
pthreadTokenName caseIdTerm operatorVkhTerm =
  plet caseIdTerm $ \caseId ->
    plet operatorVkhTerm $ \operatorVkh ->
      pguard (plengthBS # caseId #== 32 #&& plengthBS # operatorVkh #== 28) $
        pblake2b_256 # (caseId <> operatorVkh)

-- | @validation_case_v1.receipt_token_name@ (identical to 'pthreadTokenName').
preceiptTokenName :: Term s PByteString -> Term s PByteString -> Term s PByteString
preceiptTokenName = pthreadTokenName

-- Case lifecycle (@validation_case_v1@) ---------------------------------------

-- | @validation_case_v1.defense_deadline@.
pdefenseDeadline :: Env -> Term s PData -> Term s PInteger
pdefenseDeadline env caseData =
  pasInt # pat 8 (pconstrFields caseData)
    + pconstant (env.disputeSideClockMilliseconds + env.disputeMaxValidityRangeMilliseconds)

{- | @validation_case_v1.open_case@.
Takes raw @Data@ fields to avoid redundant @unBData@/@bData@ and @unIData@/@iData@
round-trips; checks @bytearray.length(fraud_prover) == 28@ and
@source_time_upper >= 0@ verbatim.
-}
popenCase ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
    )
popenCase = phoistAcyclic $ plam $ \hdrHashD eventKeyD chRootD stepCountD chTermD fraudProverD agreedInitD startedAtD ->
  pguard (plengthBS # (pasByteStr # fraudProverD) #== 28 #&& 0 #<= pasInt # startedAtD) $
    let tailFields =
          pconstant @(PBuiltinList PData)
            [I 0, B emptyMerkleTreeRoot, Constr 0 [], Constr 0 []]
     in pforgetData
          ( pconstrBuiltin
              # 0
              # ( pconsBuiltin
                    # pconstant (I caseVersion)
                    # ( pconsBuiltin
                          # hdrHashD
                          # ( pconsBuiltin
                                # eventKeyD
                                # ( pconsBuiltin
                                      # chRootD
                                      # ( pconsBuiltin
                                            # stepCountD
                                            # ( pconsBuiltin
                                                  # chTermD
                                                  # ( pconsBuiltin
                                                        # fraudProverD
                                                        # ( pconsBuiltin
                                                              # agreedInitD
                                                              # (pconsBuiltin # startedAtD # tailFields)
                                                          )
                                                    )
                                              )
                                        )
                                  )
                            )
                      )
                )
          )

{- | @validation_case_v1.defense_is_valid@.
Preserves Aiken's exact lazy @let@ order: @state_index == case.step_count@ is
checked BEFORE hashing @defender_state@, so a mismatched index returns @False@
without failing on a malformed @defender_state@.
-}
pdefenseIsValid :: Term s (PData :--> PByteString :--> PData :--> PData :--> PBool)
pdefenseIsValid = phoistAcyclic $ plam $ \caseData defenderRoot defenderState proofData ->
  plet (pasInt # pat 4 (pconstrFields caseData)) $ \stepCount ->
    pfieldsN 2 (pconstrFields proofData) $ \case
      [proofIdxD, proofHashD] -> \_ ->
        pasInt # proofIdxD #== stepCount
          #&& pasByteStr # proofHashD #== phashMachineState # defenderState
          #&& pverifyTraceProofAgainstRoot # defenderRoot # stepCount # proofData
          #&& pats
            [7, 12]
            (pconstrFields defenderState)
            ( \case
                [phaseD, verdictD] ->
                  pconstrTag phaseD #/= pconstant phaseTerminal
                    #|| pconstrTag verdictD #== pconstant verdictAccepted
                _ -> perror
            )
      _ -> \_ -> error "pfieldsN 2 binds two fields"

{- | @validation_case_v1.defend@, returning @Option<CaseV1>@ as @Data@.
Reuses fields 0..8 and the @[defender_won, neither_claim_valid]@ tail verbatim
and runs single-pass paired-fold MPF insertion via 'pinsertRoot'.
-}
pdefend :: Term s (PData :--> PByteString :--> PBuiltinList PData :--> PData)
pdefend = phoistAcyclic $ plam $ \caseData defenderVkh defendersProof ->
  pguard (plengthBS # defenderVkh #== 28) $
    pfieldsN 11 (pconstrFields caseData) $ \case
      [f0, f1, f2, f3, f4, f5, f6, f7, f8, openThreadsD, defendersRootD] -> \tail11_12 ->
        pmatch (pinsertRoot # (pasByteStr # defendersRootD) # defenderVkh # defenderVkh # defendersProof) $ \case
          PNothing -> pconstant (Constr 1 [])
          PJust newRoot ->
            let updatedFields =
                  foldr
                    (\x xs -> pconsBuiltin # x # xs)
                    ( pconsBuiltin
                        # pforgetData (pdata (pasInt # openThreadsD + 1))
                        # (pconsBuiltin # pforgetData (pdata newRoot) # tail11_12)
                    )
                    [f0, f1, f2, f3, f4, f5, f6, f7, f8]
             in pconstrOf 0 [pforgetData (pconstrBuiltin # 0 # updatedFields)]
      _ -> \_ -> error "pfieldsN 11 binds eleven fields"

-- | @validation_case_v1.open_thread@.
popenThread ::
  Env ->
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PData
        :--> PData
    )
popenThread env = phoistAcyclic $ plam $ \caseData caseIdD defenderVkhD defenderRootD defenderHighHashD defTimeLower defTimeUpperD ->
  pats [3, 4, 5, 7, 8] (pconstrFields caseData) $ \case
    [chRootD, stepCountD, chTermD, agreedInitD, startedAtD] ->
      plet (pasInt # stepCountD) $ \stepCount ->
        plet (pcharge # pconstant env.disputeSideClockMilliseconds # (pasInt # startedAtD) # defTimeLower) $ \defClock ->
          plet
            ( pif
                (stepCount #== 1)
                (pconstant (Constr turnReadyForOneStep []))
                (pconstrOf turnAwaitingOperator [pforgetData (pdata (pdiv # stepCount # 2))])
            )
            $ \firstTurnD ->
              pconstrOf
                0
                [ pconstrOf 0 [startedAtD, defenderVkhD]
                , pconstant (I threadVersion)
                , caseIdD
                , chRootD
                , defenderRootD
                , stepCountD
                , pconstant (I 0)
                , stepCountD
                , agreedInitD
                , defenderHighHashD
                , chTermD
                , pconstant (I 0)
                , defTimeUpperD
                , pforgetData (pdata defClock)
                , pconstant (I env.disputeSideClockMilliseconds)
                , firstTurnD
                ]
    _ -> perror

-- | @validation_case_v1.close_thread@.
pcloseThread :: Term s (PData :--> PData :--> PData)
pcloseThread = phoistAcyclic $ plam $ \caseData outcomeD ->
  pfieldsN 10 (pconstrFields caseData) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8, openThreadsD] -> \afterOpen ->
      plet (pasInt # openThreadsD) $ \openThreads ->
        pguard (1 #<= openThreads) $
          plet
            ( pcaseInt
                (pconstrTag outcomeD)
                [ -- DefenderWins (0): set defender_won = True
                  pfieldsN 3 afterOpen $ \case
                    [defendersRootD, _, neitherD] -> \_ ->
                      pconsBuiltin
                        # defendersRootD
                        # (pconsBuiltin # pconstant (Constr 1 []) # (pconsBuiltin # neitherD # pcon PNil))
                    _ -> \_ -> error "pfieldsN 3 binds three fields"
                , -- ChallengerWins (1): keep tail unchanged
                  afterOpen
                , -- NeitherClaimValid (2): set neither_claim_valid = True
                  pfieldsN 2 afterOpen $ \case
                    [defendersRootD, defWonD] -> \_ ->
                      pconsBuiltin
                        # defendersRootD
                        # (pconsBuiltin # defWonD # (pconsBuiltin # pconstant (Constr 1 []) # pcon PNil))
                    _ -> \_ -> error "pfieldsN 2 binds two fields"
                ]
            )
            $ \newTail ->
              let allFields =
                    foldr
                      (\x xs -> pconsBuiltin # x # xs)
                      (pconsBuiltin # pforgetData (pdata (openThreads - 1)) # newTail)
                      [f0, f1, f2, f3, f4, f5, f6, f7, f8]
               in pforgetData (pconstrBuiltin # 0 # allFields)
    _ -> \_ -> error "pfieldsN 10 binds ten fields"

-- | @validation_case_v1.lost_defense_receipt@, returning @Option<LostDefenseReceiptV1>@ as @Data@.
plostDefenseReceipt :: Term s (PData :--> PData :--> PData :--> PData :--> PData)
plostDefenseReceipt = phoistAcyclic $ plam $ \caseData caseIdD defenderVkhD outcomeD ->
  pif
    (pconstrTag outcomeD #== 0)
    (pconstant (Constr 1 []))
    ( pconstrOf
        0
        [ pconstrOf
            0
            [ caseIdD
            , defenderVkhD
            , outcomeD
            , pat 6 (pconstrFields caseData)
            ]
        ]
    )

-- | @validation_case_v1.thread_leftover_address@.
pthreadLeftoverAddress :: Env -> Term s (PData :--> PData :--> PData :--> PData)
pthreadLeftoverAddress env = plam $ \caseData defenderVkhD outcomeD ->
  pcaseInt
    (pconstrTag outcomeD)
    [ pfromVerificationKey defenderVkhD
    , pfromVerificationKey (pat 6 (pconstrFields caseData))
    , ptreasuryAddress env
    ]

-- | @validation_case_v1.case_can_close@.
pcaseCanClose :: Env -> Term s (PData :--> PInteger :--> PBool)
pcaseCanClose env = phoistAcyclic $ plam $ \caseData currentTimeLower ->
  pats [8, 9, 11] (pconstrFields caseData) $ \case
    [startedAtD, openThreadsD, defenderWonD] ->
      pif
        (pasInt # openThreadsD #== 0)
        ( pconstrTag defenderWonD #== 1
            #|| pasInt # startedAtD
              + pconstant (env.disputeSideClockMilliseconds + env.disputeMaxValidityRangeMilliseconds)
              #< currentTimeLower
        )
        ( pasInt # startedAtD + pconstant (maxDisputeDurationMilliseconds env) #< currentTimeLower
        )
    _ -> perror

-- | @validation_case_v1.case_outcome@.
pcaseOutcome :: Term s PData -> Term s PData
pcaseOutcome caseData =
  pats [9, 11, 12] (pconstrFields caseData) $ \case
    [openThreadsD, defenderWonD, neitherD] ->
      pif
        (pconstrTag defenderWonD #== 1 #|| 0 #< pasInt # openThreadsD)
        (pconstant (Constr outcomeDefenderWon []))
        ( pif
            (pconstrTag neitherD #== 1)
            (pconstant (Constr outcomeNoValidClaim []))
            (pconstant (Constr outcomeConvicted []))
        )
    _ -> perror

-- | @validation_case_v1.challenger_bond_address@.
pchallengerBondAddress :: Env -> Term s (PData :--> PData)
pchallengerBondAddress env = plam $ \caseData ->
  pats [6, 9, 11, 12] (pconstrFields caseData) $ \case
    [bountyD, openThreadsD, defenderWonD, neitherD] ->
      pif
        (pconstrTag defenderWonD #== 1 #|| 0 #< pasInt # openThreadsD #|| pconstrTag neitherD #== 1)
        (ptreasuryAddress env)
        (pfromVerificationKey bountyD)
    _ -> perror

-- Case configuration and hub lookups (@validation_case_config_v1@) ------------

configAssetName :: ByteString
configAssetName = "MIDGARD_CASE_CONFIG"

hubOracleAssetName :: ByteString
hubOracleAssetName = "MIDGARD_HUB_ORACLE"

{- | Finds the first reference input holding quantity 1 of @(policy, name)@
(L3: Ada is first) and extracts its @InlineDatum@; fails if absent or if the
first matching reference input carries @NoDatum@ / @DatumHash@.
-}
preferenceDatumWithNft :: Term s (PBuiltinList PData :--> PByteString :--> PByteString :--> PData)
preferenceDatumWithNft = phoistAcyclic $ plam $ \refs policy name ->
  ( pfix $ \self -> plam $ \xs ->
      pnonEmpty xs $ \inp rest ->
        pinput inp $ \_ resolved ->
          poutput resolved $ \_ val datum _ ->
            pif
              (pquantityIn # policy # name # val #== 1)
              (pinlineDatum datum)
              (self # rest)
  )
    # refs

pcheckCaseConfig :: Term s (PData :--> PData)
pcheckCaseConfig = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 7 fs $ \case
        [s0, s1, s2, s3, s4, s5, s6] -> \more ->
          pnoMore more $
            pevaluated (pasByteStr # s0) $
              pevaluated (pasByteStr # s1) $
                pevaluated (pasByteStr # s2) $
                  pevaluated (pasByteStr # s3) $
                    pevaluated (pasByteStr # s4) $
                      pevaluated (pasByteStr # s5) $
                        pevaluated (pasByteStr # s6) d
        _ -> \_ -> error "pfieldsN 7 binds seven fields"

pcheckCredential :: Term s (PData :--> PUnit)
pcheckCredential = phoistAcyclic $ plam $ \cred ->
  pconstr cred $ \tag fs ->
    pguard (tag #== 0 #|| tag #== 1) $
      pnonEmpty fs $ \h more -> pnoMore more $ pevaluated (pasByteStr # h) (pconstant ())

pcheckAddress :: Term s (PData :--> PData)
pcheckAddress = phoistAcyclic $ plam $ \addr ->
  pconstr addr $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 2 fs $ \case
        [payCred, stakeOpt] -> \more ->
          pnoMore more $
            pevaluated (pcheckCredential # payCred) $
              pconstr stakeOpt $ \oTag oFs ->
                pcaseInt
                  oTag
                  [ pnonEmpty oFs $ \sc moreO ->
                      pnoMore moreO $
                        pconstr sc $ \sTag sFs ->
                          pcaseInt
                            sTag
                            [ pnonEmpty sFs $ \c moreS ->
                                pnoMore moreS $ pevaluated (pcheckCredential # c) addr
                            , pfieldsN 3 sFs $ \case
                                [a, b, c] -> \moreP ->
                                  pnoMore moreP $
                                    pevaluated (pasInt # a) $
                                      pevaluated (pasInt # b) $
                                        pevaluated (pasInt # c) addr
                                _ -> \_ -> error "pfieldsN 3 binds three fields"
                            ]
                  , pnoMore oFs addr
                  ]
        _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @validation_case_config_v1.get_config@.
pgetConfig :: Term s (PBuiltinList PData :--> PByteString :--> PData)
pgetConfig = phoistAcyclic $ plam $ \refs configPolicyId ->
  pcheckCaseConfig # (preferenceDatumWithNft # refs # configPolicyId # pconstant configAssetName)

-- | @validation_case_config_v1.hub_active_operators@.
phubActiveOperators :: Term s (PBuiltinList PData :--> PByteString :--> PByteString)
phubActiveOperators = phoistAcyclic $ plam $ \refs hubPolicyId ->
  pasByteStr # pat 1 (pconstrFields (preferenceDatumWithNft # refs # hubPolicyId # pconstant hubOracleAssetName))

{- | @validation_case_config_v1.hub_fraud_proof@.
Hands @(fraud_proof_policy_id, fraud_proof_address)@ to @k@ without tuple
allocation, validating @fraud_proof_address@ against Aiken's @Address@ cast.
-}
phubFraudProof ::
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PByteString -> Term s PData -> Term s r) ->
  Term s r
phubFraudProof refs hubPolicyId k =
  pats [6, 16] (pconstrFields (preferenceDatumWithNft # refs # hubPolicyId # pconstant hubOracleAssetName)) $ \case
    [policyD, addrD] ->
      plet (pcheckAddress # addrD) $ \checkedAddr ->
        k (pasByteStr # policyD) checkedAddr
    _ -> perror

-- Challenger bond (@dispute_bond_v1@) -----------------------------------------

{- | @dispute_bond_v1.spend@.
L3: Ada is first in input values; @casePolicyId@ is a script hash.
L10: unique spend redeemer per @OutputReference@.
Evaluates 'pbondMarkerName' inside the third conjunct so a short @case_id@
returns @False@ when an earlier conjunct is @False@, matching Aiken's lazy @and@.
-}
pdisputeBondSpend ::
  Term s (PByteString :--> PData :--> PData :--> PData :--> PBuiltinList PData :--> PBool)
pdisputeBondSpend = phoistAcyclic $ plam $ \casePolicyId optDatum redeemer ownOutRef txFields ->
  pconstr optDatum $ \dTag dFs ->
    pguard (dTag #== 0) $
      plet (pasByteStr # pat 2 (pconstrFields (pat 0 dFs))) $ \caseId ->
        pconstr redeemer $ \rTag rFs ->
          pguard (rTag #== 0) $
            pnonEmpty rFs $ \caseIdxD moreR ->
              pnoMore moreR $
                pats [txInputs, txRedeemers] txFields $ \case
                  [inputsD, redeemersD] ->
                    plet (pasList # inputsD) $ \inputs ->
                      pinput (pindexFrom0 (pasInt # caseIdxD) inputs) $ \caseOutRef caseResolved ->
                        pconstr (pfindSpendRedeemer # caseOutRef # (pasMap # redeemersD)) $ \crTag crFs ->
                          pguard (crTag #== pconstant caseRedeemerCaseClose) $
                            pfieldsN 3 crFs $ \case
                              [bondIdxD, bondOutIdxD, remOutIdxD] -> \moreCR ->
                                pnoMore moreCR $
                                  pevaluated (pasInt # bondOutIdxD) $
                                    pevaluated (pasInt # remOutIdxD) $
                                      pinput (pindexFrom0 (pasInt # bondIdxD) inputs) $ \bondOutRef bondResolved ->
                                        pquantityIn # casePolicyId # caseId # pat 1 (pconstrFields caseResolved) #== 1
                                          #&& poutRefEq # bondOutRef # ownOutRef
                                          #&& pquantityIn # casePolicyId # pbondMarkerName caseId # pat 1 (pconstrFields bondResolved) #== 1
                              _ -> \_ -> error "pfieldsN 3 binds three fields"
                  _ -> perror

{- | Validator builder for @fraud_proofs/validation_trace/dispute_bond_v1.main@.
Parameter: @case_policy_id@.
-}
disputeBondValidator :: Term s (PData :--> PData :--> PUnit)
disputeBondValidator = plam $ \casePolicyData ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pfieldsN 2 purposeFields $ \case
          [ownOutRef, optDatum] -> \_ ->
            pcheck $ pdisputeBondSpend # (pasByteStr # casePolicyData) # optDatum # redeemer # ownOutRef # tx
          _ -> \_ -> error "pfieldsN 2 binds two fields"
      ]
