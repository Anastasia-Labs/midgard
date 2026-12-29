{-# LANGUAGE DuplicateRecordFields #-}

{- | Validation-trace case configuration, award/receipt policy, and case
mint/spend validators (P081):

* @fraud_proofs/validation_trace/case_config_v1.main@ ('vtCaseConfigV1')
* @fraud_proofs/validation_trace/award_v1.main@ ('vtAwardV1')
* @fraud_proofs/validation_trace/case_v1.main@ ('vtCaseV1')

Ledger invariants relied on:

* L3: the Ada entry is first in input, reference-input, and output values;
  policy ids are script hashes, never Ada.
* L5: no empty policy maps appear in a ledger value, and ledger values are
  sorted canonically by @(PolicyId, AssetName)@.
* L8: script credentials precede key credentials in withdrawals.
* L10: unique redeemer per @ScriptPurpose@.
* L12: @tx.mint@ carries no Ada entry.

Off-chain decoder audit: @demo/mg-sequencer/src/validation-trace-defense/@ and
@demo/midgard-fault-proofs/src/validation-trace-dispute/@ decode only datums
(@Case@, @CaseThreadDatum@), never spend/mint redeemers. Every written output
datum matches the canonical wire layout byte for byte, and @case_config_v1@
enforces the exact 7-ByteString shape of @CaseConfigV1@ at mint time.
-}
module Midgard.FaultProof.ValidationTrace.CaseValidators (
  vtCaseConfigV1,
  vtAwardV1,
  vtCaseV1,
) where

import Midgard.Env (Env (..))
import Midgard.FaultProof.ValidationTrace.Case (
  configAssetName,
  outcomeConvicted,
  pbondMarkerName,
  pcaseCanClose,
  pcaseOutcome,
  pchallengerBondAddress,
  pcloseThread,
  pdefend,
  pdefenseIsValid,
  pgetConfig,
  phubActiveOperators,
  phubFraudProof,
  plostDefenseReceipt,
  popenThread,
  preceiptTokenName,
  pthreadLeftoverAddress,
  pthreadTokenName,
  ptreasuryAddressFromCred,
  threadFloorLovelace,
 )
import Midgard.FaultProof.ValidationTrace.CaseThread (pclosesIntoCase)
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  winnerChallengerWins,
 )
import Midgard.FaultProof.ValidationTrace.Expiry (pholderReleasesToExpiry)
import Midgard.FaultProof.ValidationTrace.Resolution (pwinningResolutionIsWellFormed)
import Midgard.Lib.Context (
  padaOf,
  pfindInput,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pisSingleToken,
  pmintRedeemer,
  poutRefEq,
  poutput,
  pquantity,
  pquantityIn,
  pscriptContext,
  pscriptHashOf,
  pscriptUnstaked,
  psignedBy,
  pspendsRef,
  ptokens,
  pwithdrawalOf,
  txFee,
  txInputs,
  txMint,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txSignatories,
  txValidRange,
  txWithdrawals,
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
  pevaluated,
  pfieldsN,
  pguard,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#||),
 )
import Midgard.Lib.Hub (phubFields)
import Midgard.Lib.Interval (pclosedBounds, plowerBound)
import Midgard.Lib.LinkedList (pnotMember)
import Midgard.Lib.OperatorDirectory (
  activePrefix,
  activeRoot,
  directoryPrefixLength,
  retiredPrefix,
  retiredRoot,
 )
import Midgard.Lib.ScriptDecode.Exec (pI)
import Midgard.Lib.ProtocolParams (pfindProtocolParamsTreasury)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (Constr))

-- Low-level helpers -----------------------------------------------------------

pmapToData :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PData)
pmapToData = punsafeBuiltin PLC.MapData

pcheckCaseConfig7 :: Term s PData -> Term s PBool
pcheckCaseConfig7 d =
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
                        pevaluated (pasByteStr # s6) (pconstant True)
        _ -> \_ -> perror

-- | Find the first output holding quantity 1 of @(policy, name)@.
pfindOutputWithToken ::
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s r) ->
  Term s r
pfindOutputWithToken policy name outputs k =
  ( pfix $ \self -> plam $ \xs ->
      pnonEmpty xs $ \o rest ->
        pif
          (pquantityIn # policy # name # pat 1 (pconstrFields o) #== 1)
          (k o)
          (self # rest)
  )
    # outputs

-- | Check that a token map is exactly two distinct tokens @n1, n2@ both with quantity @qty@.
pisTwoTokensQty :: Term s (PByteString :--> PByteString :--> PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pisTwoTokensQty = phoistAcyclic $ plam $ \n1 n2 qty toks ->
  pnonEmpty toks $ \e1 after1 ->
    pnonEmpty after1 $ \e2 after2 ->
      pisEmpty after2
        #&& punpair
          e1
          ( \tn1 q1 ->
              punpair e2 $ \tn2 q2 ->
                pasInt # q1 #== qty
                  #&& pasInt # q2 #== qty
                  #&& pif
                    (n1 #< n2)
                    (pasByteStr # tn1 #== n1 #&& pasByteStr # tn2 #== n2)
                    (n2 #< n1 #&& pasByteStr # tn1 #== n2 #&& pasByteStr # tn2 #== n1)
          )

pmatchPolicySingle :: Term s (PByteString :--> PByteString :--> PInteger :--> PBuiltinPair PData PData :--> PBool)
pmatchPolicySingle = phoistAcyclic $ plam $ \pol name qty entry ->
  punpair entry (\pD tsD -> pasByteStr # pD #== pol #&& pisSingleToken # name # qty # (pasMap # tsD))

pmatchPolicyTwo :: Term s (PByteString :--> PByteString :--> PByteString :--> PInteger :--> PBuiltinPair PData PData :--> PBool)
pmatchPolicyTwo = phoistAcyclic $ plam $ \pol n1 n2 qty entry ->
  punpair entry (\pD tsD -> pasByteStr # pD #== pol #&& pisTwoTokensQty # n1 # n2 # qty # (pasMap # tsD))

-- | Check that a policy map @(PolicyId -> Map AssetName Int)@ is exactly @[(pol, [(name, qty)])]@.
pisOnlyPolicyAssetQty ::
  Term s (PByteString :--> PByteString :--> PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pisOnlyPolicyAssetQty = phoistAcyclic $ plam $ \pol name qty m ->
  pnonEmpty m $ \entry rest ->
    pisEmpty rest #&& pmatchPolicySingle # pol # name # qty # entry

-- | Check that a policy map is exactly @[(pol, [(n1, qty), (n2, qty)])]@.
pisOnlyPolicyTwoAssetsQty ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pisOnlyPolicyTwoAssetsQty = phoistAcyclic $ plam $ \pol n1 n2 qty m ->
  pnonEmpty m $ \entry rest ->
    pisEmpty rest #&& pmatchPolicyTwo # pol # n1 # n2 # qty # entry

{- | Check that a policy map equals the exact merge of @(p1, n1, q1)@ and
@(p2, n2, q2)@ for distinct policies (handling both @p1 < p2@ and @p2 < p1@).
-}
pisTwoPolicySingleAssets ::
  Term
    s
    ( PByteString
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PBool
    )
pisTwoPolicySingleAssets = phoistAcyclic $ plam $ \p1 n1 q1 p2 n2 q2 m ->
  pnonEmpty m $ \e1 after1 ->
    pnonEmpty after1 $ \e2 after2 ->
      pisEmpty after2
        #&& pif
          (p1 #< p2)
          (pmatchPolicySingle # p1 # n1 # q1 # e1 #&& pmatchPolicySingle # p2 # n2 # q2 # e2)
          (p2 #< p1 #&& pmatchPolicySingle # p2 # n2 # q2 # e1 #&& pmatchPolicySingle # p1 # n1 # q1 # e2)

{- | Check that a policy map equals the exact merge of @(p1, n1, q1)@ and
@(p2, {n2a: q2, n2b: q2})@ for distinct policies.
-}
pisOnePlusTwoPolicyAssets ::
  Term
    s
    ( PByteString
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PBool
    )
pisOnePlusTwoPolicyAssets = phoistAcyclic $ plam $ \p1 n1 q1 p2 n2a n2b q2 m ->
  pnonEmpty m $ \e1 after1 ->
    pnonEmpty after1 $ \e2 after2 ->
      pisEmpty after2
        #&& pif
          (p1 #< p2)
          (pmatchPolicySingle # p1 # n1 # q1 # e1 #&& pmatchPolicyTwo # p2 # n2a # n2b # q2 # e2)
          (p2 #< p1 #&& pmatchPolicyTwo # p2 # n2a # n2b # q2 # e1 #&& pmatchPolicySingle # p1 # n1 # q1 # e2)

{- | Whether no input other than @ownRef@ carries any unit of @(policy, name)@.
Mirrors @Thread.pnoOtherHolder@ keyed by 'TxOutRef', blocking multi-case
@Convicted@ @CaseClose@ thread-token detachment.
-}
pnoOtherHolder :: Term s (PByteString :--> PByteString :--> PData :--> PBuiltinList PData :--> PBool)
pnoOtherHolder = phoistAcyclic $ plam $ \policy name ownRef ->
  pfix $ \self -> plam $ \ins ->
    pcaseList ins (pconstant True) $ \inp rest ->
      pinput inp $ \ref resolved ->
        pif
          (poutRefEq # ref # ownRef)
          (self # rest)
          (pquantityIn # policy # name # pat 1 (pconstrFields resolved) #== 0 #&& self # rest)

-- | Check whether @inputs@ has length exactly 2 (for 2-input fee allowance).
phasTwoInputs :: Term s (PBuiltinList PData) -> Term s PBool
phasTwoInputs inps =
  pcaseList inps (pconstant False) $ \_ r1 ->
    pcaseList r1 (pconstant False) $ \_ r2 ->
      pisEmpty r2

-- | @min(fee, env.maxDisputeMoveFeeLovelace)@ when transaction has exactly 2 inputs, else 0.
ptwoInputFeeAllowance :: Env -> Term s (PBuiltinList PData) -> Term s PInteger -> Term s PInteger
ptwoInputFeeAllowance env inps fee =
  pif
    (phasTwoInputs inps)
    (pif (fee #<= pconstant env.maxDisputeMoveFeeLovelace) fee (pconstant env.maxDisputeMoveFeeLovelace))
    0

-- | @any(inputs, payment_credential == Script(policy))@.
panyInputAtScript :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
panyInputAtScript = phoistAcyclic $ plam $ \policy ->
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pconstant False) $ \inp rest ->
      pinput inp $ \_ out ->
        pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields out)))) $ \tag fs ->
          pif (tag #== 1 #&& pasByteStr # pat 0 fs #== policy) (pconstant True) (self # rest)

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/validation_trace/case_config_v1.main@.

Parameters in blueprint order: @init_utxo@.
-}
vtCaseConfigV1 :: Term s (PData :--> PData :--> PUnit)
vtCaseConfigV1 = plam $ \initUtxo ctx ->
  pscriptContext ctx $ \tx _ purpose purposeFields ->
    pcaseInt
      purpose
      [ -- 0: Minting
        pnonEmpty purposeFields $ \policyD _ ->
          plet (pasByteStr # policyD) $ \policyId ->
            pats [txInputs, txOutputs, txMint] tx $ \case
              [inputsD, outputsD, mintD] ->
                pcheck $
                  pnonEmpty (ptokens # policyId # (pasMap # mintD)) $ \entry more ->
                    pnoMore more $
                      punpair entry $ \nameD qtyD ->
                        pguard (pasInt # qtyD #== 1) $
                          plet (pasByteStr # nameD) $ \name ->
                            pfindOutputWithToken policyId name (pasList # outputsD) $ \configOut ->
                              poutput configOut $ \addr _ datum _ ->
                                pguard (pcheckCaseConfig7 (pinlineDatum datum)) $
                                  name #== pconstant configAssetName
                                    #&& pspendsRef # initUtxo # (pasList # inputsD)
                                    #&& pconstr (pat 0 (pconstrFields addr)) (\cTag cFs -> cTag #== 1 #&& pasByteStr # pat 0 cFs #== policyId)
              _ -> perror
      ]

{- | @fraud_proofs/validation_trace/award_v1.main@.

Parameters in blueprint order: @computation_thread_token_policy_id@,
@hub_oracle_script_hash@, @thread_expiry_script_hash@.
-}
vtAwardV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtAwardV1 = plam $ \threadPolicyD hubOracleD expiryHashD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
      pcaseInt
        purpose
        [ -- 0: Minting (ReceiptRedeemerV1)
          pnonEmpty purposeFields $ \policyD _ ->
            plet (pasByteStr # policyD) $ \policyId ->
              pcheck $
                pconstr redeemer $ \rTag rFs ->
                  pcaseInt
                    rTag
                    [ -- 0: MintReceipt { case_input_index }
                      pinput (pindexFrom0 (pasInt # pat 0 rFs) (pasList # pat txInputs tx)) $ \_ caseOut ->
                        pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields caseOut)))) $ \cTag cFs ->
                          cTag #== 1 #&& pasByteStr # pat 0 cFs #== threadPolicy
                    , -- 1: BurnReceipt { receipt_input_index, hub_oracle_ref_input_index, permission }
                      pfieldsN 3 rFs $ \case
                        [recInIdxD, hubRefIdxD, permD] -> \_ ->
                          pats [txInputs, txReferenceInputs, txMint, txRedeemers] tx $ \case
                            [inputsD, refsD, mintD, redeemersD] ->
                              pinput (pindexFrom0 (pasInt # recInIdxD) (pasList # inputsD)) $ \_ recOut ->
                                poutput recOut $ \_ recVal recDatum _ ->
                                  pats [0, 1] (pconstrFields (pinlineDatum recDatum)) $ \case
                                    [caseIdD, defenderVkhD] ->
                                      plet (pasByteStr # defenderVkhD) $ \defenderVkh ->
                                        plet (preceiptTokenName (pasByteStr # caseIdD) defenderVkh) $ \name ->
                                          plet (pasList # refsD) $ \refs ->
                                            plet (phubFields (pasByteStr # hubOracleD) refs (pasInt # hubRefIdxD)) $ \hubFs ->
                                              pquantityIn # policyId # name # recVal #== 1
                                                #&& pisSingleToken # name # (-1) # (ptokens # policyId # (pasMap # mintD))
                                                #&& pconstr
                                                  permD
                                                  ( \pTag pFs ->
                                                      pcaseInt
                                                        pTag
                                                        [ -- 0: SlashedForThisLoss { directory }
                                                          plet
                                                            ( pif
                                                                (pconstrTag (pat 0 pFs) #== 0)
                                                                (pasByteStr # pat 1 hubFs)
                                                                (pasByteStr # pat 2 hubFs)
                                                            )
                                                            $ \dirPolicy ->
                                                              pconstr (pmintRedeemer # dirPolicy # (pasMap # redeemersD)) $ \dTag dFs ->
                                                                pguard (dTag #== 4) $
                                                                  pconstr (pat 4 (pconstrFields (pat 0 dFs))) $ \tag fields ->
                                                                    pnonEmpty fields $ \idx more ->
                                                                      tag #== 1 #&& pisEmpty more #&& pasInt # idx #== pasInt # recInIdxD
                                                        , -- 1: DefenderAlreadySlashed { active_idx, retired_idx }
                                                          pfieldsN 2 pFs $ \case
                                                            [actIdxD, retIdxD] -> \_ ->
                                                              pats [1, 2] hubFs $ \case
                                                                [actPolD, retPolD] ->
                                                                  pnotMember directoryPrefixLength # (pasByteStr # actPolD) # activeRoot # activePrefix # defenderVkh # refs # (pasInt # actIdxD)
                                                                    #&& pnotMember directoryPrefixLength # (pasByteStr # retPolD) # retiredRoot # retiredPrefix # defenderVkh # refs # (pasInt # retIdxD)
                                                                _ -> perror
                                                            _ -> \_ -> perror
                                                        ]
                                                  )
                                    _ -> perror
                            _ -> perror
                        _ -> \_ -> perror
                    ]
        , -- 1: Spending (SpendRedeemer)
          pfieldsN 2 purposeFields $ \case
            [ownRef, optDatum] -> \_ ->
              pcheck $
                pholderReleasesToExpiry # threadPolicy # (pasByteStr # expiryHashD) # ownRef # tx
                  #|| pconstr
                    redeemer
                    ( \rTag rFs ->
                        pcaseInt
                          rTag
                          [ -- 0: CloseAwardedThread { input_index, case_input_index }
                            pfieldsN 2 rFs $ \case
                              [inIdxD, caseInIdxD] -> \_ ->
                                pconstr optDatum $ \optTag optFs ->
                                  pguard (optTag #== 0) $
                                    pconstr (pat 1 (pconstrFields (pat 0 optFs))) $ \sTag sFs ->
                                      pguard (sTag #== 0) $
                                        pwinningResolutionIsWellFormed (pat 0 sFs)
                                          #&& pclosesIntoCase
                                            # threadPolicy
                                            # (pasInt # inIdxD)
                                            # (pasInt # caseInIdxD)
                                            # ownRef
                                            # pconstant (Constr winnerChallengerWins [])
                                            # tx
                              _ -> \_ -> perror
                          , -- 1: SpendReceipt
                            pats [txInputs, txMint] tx $ \case
                              [inputsD, mintD] ->
                                poutput (pfindInput # ownRef # (pasList # inputsD)) $ \addr val _ _ ->
                                  plet (pscriptHashOf addr) $ \ownPolicy ->
                                    pnonEmpty (ptokens # ownPolicy # (pasMap # val)) $ \entry more ->
                                      pnoMore more $
                                        punpair entry $ \nameD qtyD ->
                                          pguard (pasInt # qtyD #== 1) $
                                            pquantity # (pasByteStr # nameD) # (ptokens # ownPolicy # (pasMap # mintD)) #== -1
                              _ -> perror
                          ]
                    )
            _ -> \_ -> perror
        ]

{- | @fraud_proofs/validation_trace/case_v1.main@.

Parameters in blueprint order: @hub_oracle@, @case_config_policy_id@,
@computation_thread_token_policy_id@, @dispute_bond_lovelace@, @protocol_params_policy_id@.
-}
vtCaseV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtCaseV1 env = plam $ \hubOracleD configPolicyD threadPolicyD bondLovelaceD protocolParamsD ctx ->
  let treasury refs = ptreasuryAddressFromCred (pfindProtocolParamsTreasury (pasByteStr # protocolParamsD) refs)
   in pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    plet (pasByteStr # configPolicyD) $ \configPolicy ->
      pcaseInt
        purpose
        [ -- 0: Minting (CaseRedeemerV1)
          pnonEmpty purposeFields $ \policyD _ ->
            plet (pasByteStr # policyD) $ \policyId ->
              pcheck $
                pconstr redeemer $ \rTag rFs ->
                  pcaseInt
                    rTag
                    [ -- 0: VerifySource { opener_input_index }
                      pats [txInputs, txReferenceInputs, txMint] tx $ \case
                        [inputsD, refsD, mintD] ->
                          plet (pgetConfig # (pasList # refsD) # configPolicy) $ \cfg ->
                            pinput (pindexFrom0 (pasInt # pat 0 rFs) (pasList # inputsD)) $ \_ openerOut ->
                              pnonEmpty (ptokens # policyId # (pasMap # mintD)) $ \e1 after1 ->
                                pnonEmpty after1 $ \e2 after2 ->
                                  pnoMore after2 $
                                    punpair e1 $ \n1D q1D ->
                                      punpair e2 $ \n2D q2D ->
                                        pguard (pasInt # q1D #== 1 #&& pasInt # q2D #== 1) $
                                          plet (pasByteStr # n1D) $ \firstName ->
                                            plet (pasByteStr # n2D) $ \secondName ->
                                              pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields openerOut))))
                                                ( \cTag cFs ->
                                                    cTag #== 1 #&& pasByteStr # pat 0 cFs #== pasByteStr # pat 0 (pconstrFields cfg)
                                                )
                                                #&& ( secondName #== pbondMarkerName firstName
                                                        #|| firstName #== pbondMarkerName secondName
                                                    )
                        _ -> perror
                    , -- 1: Defend
                      panyInputAtScript # policyId # (pasList # pat txInputs tx)
                    , -- 2: ThreadClose
                      panyInputAtScript # policyId # (pasList # pat txInputs tx)
                    , -- 3: CaseClose
                      panyInputAtScript # policyId # (pasList # pat txInputs tx)
                    , -- 4: BurnThreadToken
                      pats [txReferenceInputs, txMint, txWithdrawals] tx $ \case
                        [refsD, mintD, withdrawalsD] ->
                          plet (pgetConfig # (pasList # refsD) # configPolicy) $ \cfg ->
                            pnonEmpty (ptokens # policyId # (pasMap # mintD)) $ \entry more ->
                              pnoMore more $
                                punpair entry $ \_ qD ->
                                  pguard (pasInt # qD #== -1) $
                                    pwithdrawalOf # (pasByteStr # pat 6 (pconstrFields cfg)) # (pasMap # withdrawalsD)
                        _ -> perror
                    ]
        , -- 1: Spending (CaseRedeemerV1)
          pfieldsN 2 purposeFields $ \case
            [ownRef, optDatum] -> \_ ->
              pconstr optDatum $ \optTag optFs ->
                pguard (optTag #== 0) $
                  plet (pat 0 optFs) $ \caseData ->
                    plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
                      pats [txInputs, txReferenceInputs, txOutputs, txFee, txMint, txValidRange, txSignatories] tx $ \case
                        [inputsD, refsD, outputsD, feeD, mintD, validRangeD, sigsD] ->
                          plet (pasList # inputsD) $ \inputs ->
                            poutput (pfindInput # ownRef # inputs) $ \ownAddr ownVal _ _ ->
                              pconstr (pat 0 (pconstrFields ownAddr)) $ \ownCredTag ownCredFs ->
                                pguard (ownCredTag #== 1) $
                                  plet (pasByteStr # pat 0 ownCredFs) $ \ownPolicy ->
                                    pnonEmpty (pasMap # ownVal) $ \ownAda ownAssets ->
                                      pnonEmpty (ptokens # ownPolicy # ownAssets) $ \cTok moreC ->
                                        pnoMore moreC $
                                          punpair cTok $ \caseIdD cQtyD ->
                                            pguard (pasInt # cQtyD #== 1) $
                                              plet (pasByteStr # caseIdD) $ \caseId ->
                                                pnonEmpty (ptokens # threadPolicy # ownAssets) $ \tTok moreT ->
                                                  pnoMore moreT $
                                                    punpair tTok $ \tNameD tQtyD ->
                                                      pguard (pasInt # tQtyD #== 1) $
                                                        plet (pasByteStr # tNameD) $ \threadName ->
                                                          pguard (pnoOtherHolder # threadPolicy # threadName # ownRef # inputs) $
                                                            plet (pasList # refsD) $ \refs ->
                                                            plet (pasList # outputsD) $ \outputs ->
                                                              plet (pasMap # mintD) $ \mintMap ->
                                                                plet (pasByteStr # hubOracleD) $ \hubOracle ->
                                                                  pcheck $
                                                                    pconstr redeemer $ \rTag rFs ->
                                                                      pcaseInt
                                                                        rTag
                                                                        [ pconstant False -- 0: VerifySource
                                                                        , -- 1: Defend
                                                                          pfieldsN 8 rFs $ \case
                                                                            [caseOutIdxD, threadOutIdxD, activeRefIdxD, defVkhD, defProofD, defRootD, defStateD, defStateProofD] -> \_ ->
                                                                              plet (pgetConfig # refs # configPolicy) $ \cfg ->
                                                                                pats [1, 6] (pconstrFields cfg) $ \case
                                                                                  [gameV1D, expiryV1D] ->
                                                                                    plet (pasByteStr # defVkhD) $ \defVkh ->
                                                                                      pguard (pdefenseIsValid # caseData # (pasByteStr # defRootD) # defStateD # defStateProofD) $
                                                                                        pconstr (pdefend # caseData # defVkh # (pasList # defProofD)) $ \defTag defFs ->
                                                                                          pguard (defTag #== 0) $
                                                                                            pclosedBounds env.disputeMaxValidityRangeMilliseconds validRangeD $ \defLo defHi ->
                                                                                              pats [6, 8] (pconstrFields caseData) $ \case
                                                                                                [fraudProverD, startedAtD] ->
                                                                                                  plet
                                                                                                    ( pconstrOf
                                                                                                        0
                                                                                                        [ fraudProverD
                                                                                                        , pconstrOf
                                                                                                            0
                                                                                                            [ popenThread env
                                                                                                                # caseData
                                                                                                                # caseIdD
                                                                                                                # defVkhD
                                                                                                                # defRootD
                                                                                                                # pat 1 (pconstrFields defStateProofD)
                                                                                                                # defLo
                                                                                                                # pI defHi
                                                                                                            ]
                                                                                                        , pconstrOf 0 [startedAtD, defVkhD, expiryV1D]
                                                                                                        ]
                                                                                                    )
                                                                                                    $ \threadDatumD ->
                                                                                                      plet (pthreadTokenName caseId defVkh) $ \newThreadName ->
                                                                                                        poutput (pindexFrom0 (pasInt # caseOutIdxD) outputs) $ \cOutAddr cOutVal cOutDatum _ ->
                                                                                                          pnonEmpty (pasMap # cOutVal) $ \cOutAda cOutAssets ->
                                                                                                            poutput (pindexFrom0 (pasInt # threadOutIdxD) outputs) $ \tOutAddr tOutVal tOutDatum _ ->
                                                                                                              pnonEmpty (pasMap # tOutVal) $ \tOutAda tOutAssets ->
                                                                                                                pisOnlyPolicyAssetQty # ownPolicy # newThreadName # 1 # mintMap
                                                                                                                  #&& psignedBy # defVkh # (pasList # sigsD)
                                                                                                                  #&& pinput
                                                                                                                    (pindexFrom0 (pasInt # activeRefIdxD) refs)
                                                                                                                    ( \_ nodeOut ->
                                                                                                                        pquantityIn
                                                                                                                          # (phubActiveOperators # refs # hubOracle)
                                                                                                                          # (activePrefix <> defVkh)
                                                                                                                          # pat 1 (pconstrFields nodeOut)
                                                                                                                          #== 1
                                                                                                                    )
                                                                                                                  #&& cOutAddr #== ownAddr
                                                                                                                  #&& cOutDatum #== pconstrOf 2 [pat 0 defFs]
                                                                                                                  #&& pmapToData # cOutAssets #== pmapToData # ownAssets
                                                                                                                  #&& padaOf ownAda #<= padaOf cOutAda
                                                                                                                  #&& pscriptUnstaked # (pasByteStr # gameV1D) # tOutAddr
                                                                                                                  #&& tOutDatum #== pconstrOf 2 [threadDatumD]
                                                                                                                  #&& pisOnlyAsset # ownPolicy # newThreadName # tOutAssets
                                                                                                                  #&& pconstant (threadFloorLovelace env) #<= padaOf tOutAda
                                                                                                _ -> perror
                                                                                  _ -> perror
                                                                            _ -> \_ -> perror
                                                                        , -- 2: ThreadClose
                                                                          pfieldsN 4 rFs $ \case
                                                                            [caseOutIdxD, threadInIdxD, outcomeD, defVkhD] -> \_ ->
                                                                              plet (pgetConfig # refs # configPolicy) $ \cfg ->
                                                                                pats [3, 4] (pconstrFields cfg) $ \case
                                                                                  [awardV1D, timeoutV1D] ->
                                                                                    pinput (pindexFrom0 (pasInt # threadInIdxD) inputs) $ \threadOutRef threadOut ->
                                                                                      poutput threadOut $ \threadAddr threadVal _ _ ->
                                                                                        pconstr (pat 0 (pconstrFields threadAddr)) $ \hTag hFs ->
                                                                                          pguard (hTag #== 1) $
                                                                                            plet (pasByteStr # pat 0 hFs) $ \holder ->
                                                                                              plet (pasByteStr # defVkhD) $ \defVkh ->
                                                                                                plet (pthreadTokenName caseId defVkh) $ \closeThreadName ->
                                                                                                  plet (pasByteStr # awardV1D) $ \awardV1 ->
                                                                                                    plet
                                                                                                      ( pconstr (plostDefenseReceipt # caseData # caseIdD # defVkhD # outcomeD) $ \recTag recFs ->
                                                                                                          pcaseInt
                                                                                                            recTag
                                                                                                            [ -- 0: Some(receipt)
                                                                                                              plet (preceiptTokenName caseId defVkh) $ \recName ->
                                                                                                                ( pfix $ \self -> plam $ \xs ->
                                                                                                                    pnonEmpty xs $ \o rest ->
                                                                                                                      poutput o $ \rAddr rVal rDatum _ ->
                                                                                                                        pnonEmpty (pasMap # rVal) $ \rAda rAssets ->
                                                                                                                          pif
                                                                                                                            (pisOnlyAsset # awardV1 # recName # rAssets)
                                                                                                                            ( plet (padaOf rAda) $ \paid ->
                                                                                                                                pguard
                                                                                                                                  ( pisTwoPolicySingleAssets # ownPolicy # closeThreadName # (-1) # awardV1 # recName # 1 # mintMap
                                                                                                                                      #&& pscriptUnstaked # awardV1 # rAddr
                                                                                                                                      #&& rDatum #== pconstrOf 2 [pat 0 recFs]
                                                                                                                                      #&& pconstant env.fraudProofOutputLovelace #<= paid
                                                                                                                                      #&& paid #<= pconstant (env.fraudProofOutputLovelace + env.maxDisputeMoveFeeLovelace)
                                                                                                                                  )
                                                                                                                                  paid
                                                                                                                            )
                                                                                                                            (self # rest)
                                                                                                                )
                                                                                                                  # outputs
                                                                                                            , -- 1: None
                                                                                                              pguard (pisOnlyPolicyAssetQty # ownPolicy # closeThreadName # (-1) # mintMap) 0
                                                                                                            ]
                                                                                                      )
                                                                                                      $ \receiptLov ->
                                                                                                        plet (ptwoInputFeeAllowance env inputs (pasInt # feeD)) $ \feeAllow ->
                                                                                                          plet (pthreadLeftoverAddress (treasury refs) # caseData # defVkhD # outcomeD) $ \leftoverAddr ->
                                                                                                            pnonEmpty (pasMap # threadVal) $ \threadAda _ ->
                                                                                                              plet (padaOf threadAda - receiptLov - feeAllow) $ \leftover ->
                                                                                                                poutput (pindexFrom0 (pasInt # caseOutIdxD) outputs) $ \cOutAddr cOutVal cOutDatum _ ->
                                                                                                                  pnonEmpty (pasMap # cOutVal) $ \cOutAda cOutAssets ->
                                                                                                                    plet (pcloseThread # caseData # outcomeD) $ \closedD ->
                                                                                                                      (holder #== pasByteStr # timeoutV1D #|| holder #== awardV1)
                                                                                                                        #&& pquantityIn # ownPolicy # closeThreadName # threadVal #== 1
                                                                                                                        #&& cOutAddr #== ownAddr
                                                                                                                        #&& cOutDatum #== pconstrOf 2 [closedD]
                                                                                                                        #&& pmapToData # cOutAssets #== pmapToData # ownAssets
                                                                                                                        #&& padaOf ownAda #<= padaOf cOutAda
                                                                                                                        #&& ( pfix $ \self -> plam $ \xs ->
                                                                                                                                pcaseList xs (pconstant False) $ \o rest ->
                                                                                                                                  poutput o $ \oAddr oVal oDatum _ ->
                                                                                                                                    pif
                                                                                                                                      ( oAddr #== leftoverAddr
                                                                                                                                          #&& oDatum #== pconstrOf 2 [threadOutRef]
                                                                                                                                          #&& leftover #<= padaOf (pnonEmpty (pasMap # oVal) const)
                                                                                                                                      )
                                                                                                                                      (pconstant True)
                                                                                                                                      (self # rest)
                                                                                                                            )
                                                                                                                          # outputs
                                                                                  _ -> perror
                                                                            _ -> \_ -> perror
                                                                        , -- 3: CaseClose
                                                                          pfieldsN 3 rFs $ \case
                                                                            [bondInIdxD, bondOutIdxD, remOutIdxD] -> \_ ->
                                                                              plet (pgetConfig # refs # configPolicy) $ \cfg ->
                                                                                pguard (pcaseCanClose env # caseData # plowerBound validRangeD) $
                                                                                  pinput (pindexFrom0 (pasInt # bondInIdxD) inputs) $ \bondOutRef bondOut ->
                                                                                    poutput bondOut $ \bondAddr bondVal bondDatum _ ->
                                                                                      plet (pasByteStr # pat 2 (pconstrFields (pinlineDatum bondDatum))) $ \bondCaseId ->
                                                                                        plet (padaOf (pnonEmpty (pasMap # bondVal) const)) $ \bondLov ->
                                                                                          plet (pbondMarkerName caseId) $ \bondMarker ->
                                                                                            poutput (pindexFrom0 (pasInt # bondOutIdxD) outputs) $ \bOutAddr bOutVal bOutDatum _ ->
                                                                                              poutput (pindexFrom0 (pasInt # remOutIdxD) outputs) $ \remAddr remVal remDatum _ ->
                                                                                                plet
                                                                                                  ( pif
                                                                                                      (pconstrTag (pcaseOutcome caseData) #== pconstant outcomeConvicted)
                                                                                                      ( phubFraudProof refs hubOracle $ \fpPolicy fpAddr ->
                                                                                                          pfindOutputWithToken fpPolicy threadName outputs $ \fpOut ->
                                                                                                            poutput fpOut $ \fpOutAddr fpOutVal fpOutDatum _ ->
                                                                                                              pnonEmpty (pasMap # fpOutVal) $ \fpAda fpAssets ->
                                                                                                                plet (padaOf fpAda) $ \paid ->
                                                                                                                  pfindOutputWithToken ownPolicy caseId outputs $ \lockOut ->
                                                                                                                    poutput lockOut $ \lockAddr lockVal _ _ ->
                                                                                                                      pnonEmpty (pasMap # lockVal) $ \lockAda lockAssets ->
                                                                                                                        plet (padaOf lockAda) $ \locked ->
                                                                                                                          pguard
                                                                                                                            ( lockAddr #== fpAddr
                                                                                                                                #&& locked #<= pconstant env.fraudProofOutputLovelace
                                                                                                                                #&& pisOnlyPolicyTwoAssetsQty # ownPolicy # caseId # bondMarker # 1 # lockAssets
                                                                                                                                #&& pisTwoPolicySingleAssets # threadPolicy # threadName # (-1) # fpPolicy # threadName # 1 # mintMap
                                                                                                                                #&& fpOutAddr #== fpAddr
                                                                                                                                #&& pisOnlyAsset # fpPolicy # threadName # fpAssets
                                                                                                                                #&& fpOutDatum #== pconstrOf 2 [pconstrOf 0 [pat 6 (pconstrFields caseData)]]
                                                                                                                                #&& pconstant env.fraudProofOutputLovelace #<= paid
                                                                                                                                #&& paid #<= pconstant (env.fraudProofOutputLovelace + env.maxDisputeMoveFeeLovelace)
                                                                                                                            )
                                                                                                                            (paid + locked)
                                                                                                      )
                                                                                                      ( pguard
                                                                                                          (pisOnePlusTwoPolicyAssets # threadPolicy # threadName # (-1) # ownPolicy # caseId # bondMarker # (-1) # mintMap)
                                                                                                          0
                                                                                                      )
                                                                                                  )
                                                                                                  $ \fpLov ->
                                                                                                    plet (ptwoInputFeeAllowance env inputs (pasInt # feeD)) $ \feeAllow ->
                                                                                                      pconstr (pat 0 (pconstrFields bondAddr))
                                                                                                        ( \bTag bFs ->
                                                                                                            bTag #== 1 #&& pasByteStr # pat 0 bFs #== pasByteStr # pat 5 (pconstrFields cfg)
                                                                                                        )
                                                                                                        #&& pquantityIn # ownPolicy # bondMarker # bondVal #== 1
                                                                                                        #&& bondCaseId #== caseId
                                                                                                        #&& pasInt # bondLovelaceD #<= bondLov
                                                                                                        #&& bOutAddr #== pchallengerBondAddress (treasury refs) # caseData
                                                                                                        #&& bOutDatum #== pconstrOf 2 [bondOutRef]
                                                                                                        #&& bondLov #<= padaOf (pnonEmpty (pasMap # bOutVal) const)
                                                                                                        #&& remAddr #== pconstrOf 0 [pconstrOf 0 [pat 6 (pconstrFields caseData)], pconstant (Constr 1 [])]
                                                                                                        #&& remDatum #== pconstrOf 2 [ownRef]
                                                                                                        #&& padaOf ownAda - fpLov - feeAllow #<= padaOf (pnonEmpty (pasMap # remVal) const)
                                                                            _ -> \_ -> perror
                                                                        , pconstant False -- 4: BurnThreadToken
                                                                        ]
                        _ -> perror
            _ -> \_ -> perror
        ]
