{-# LANGUAGE DuplicateRecordFields #-}

{- | Claim custody start, domain reopenings, and adjudication transitions for
the @direct_script_derivation@ family (P065 + P066):

* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/claim-start.ak@
  (@coordinate_v1@, @distinct_coordinate_v1@, @finish_v1@, @complete_v1@,
  @spend_out_of_range_v1@, @observe_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/claim-spend.ak@
  (@open_v1@, @advance_v1@, @finish_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/claim-mint.ak@
  (@initial_v1@, @certify_v1@, @advance_v1@, @finish_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/claim-receive.ak@
  (@initial_v1@, @certify_v1@, @advance_outputs_v1@, @finish_outputs_v1@,
  @advance_declaration_v1@, @finish_declaration_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/claim-adjudicate.ak@
  (:37-262: @resolve_v1@, @lookup_v1@, @lookup_scan_v1@, @claimed_certify_v1@,
  @claimed_advance_v1@, @claimed_decision_v1@)

Separated from already-landed "Midgard.FaultProof.DirectScriptDerivation.Claim"
and "Midgard.FaultProof.DirectScriptDerivation.ClaimAdjudicate" (@convicts_v1@).
-}
module Midgard.FaultProof.DirectScriptDerivation.ClaimWork (
  -- * Claim start (@claim-start.ak@ + @claim-mint.initial_v1@ + @claim-receive.initial_v1@)
  pclaimStartStepV1,

  -- * Claim spend (@claim-spend.ak@)
  pclaimSpendOpenV1,
  pclaimSpendAdvanceV1,
  pclaimSpendFinishV1,

  -- * Claim mint (@claim-mint.ak@)
  pclaimMintCertifyV1,
  pclaimMintScanStepV1,

  -- * Claim receive (@claim-receive.ak@)
  pclaimReceiveCertifyV1,
  pclaimReceiveAdvanceOutputsV1,
  pclaimReceiveFinishOutputsV1,
  pclaimReceiveAdvanceDeclarationV1,
  pclaimReceiveFinishDeclarationV1,

  -- * Claim adjudicate & claimed redeemer scan (@claim-adjudicate.ak:37-262@)
  pclaimAdjudicateStepV1,
  pclaimedCertifyV1,
  pclaimedAdvanceV1,
  pclaimedDecisionV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.DirectScriptDerivation.AllPurposes (pcursorCertifyBodyV1, pmintPolicyV1)
import Midgard.FaultProof.DirectScriptDerivation.Core (
  pmatchesCoordinateV1,
  ppurposeCoordinateIsValidV1,
  predeemerInitialScanV1,
  purposeMint,
  purposeObserve,
  purposeReceive,
  purposeSpend,
 )
import Midgard.FaultProof.DirectScriptDerivation.Purpose (
  padvanceSpendRankV1,
  pfoldSpendRankV1,
  pspendCredentialInViewV1,
 )
import Midgard.FaultProof.DirectScriptDerivation.Receive (
  padvanceDeclarationV1,
  padvanceOutputsV1,
  pfinishOutputsV1,
  pinitialDeclarationV1,
 )
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (
  pcursorAfterWalkV1,
  pisRedeemerBearingLanguageV1,
  predeemerScanAdvanceV1,
  predeemerScanCertifyV1,
  predeemerScanDecisionV1,
  scanBatch,
 )
import Midgard.FaultProof.DirectScriptDerivation.Source (
  pcheckSourceV1Shape,
  pcursorResumeBodyV1,
 )
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  mintFieldIndex,
  outputsFieldIndex,
  popenedFieldWalk,
  requiredObserversFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.FirstFault (
  PurposeCoordinate (..),
  ppurposeCoordinateIsValid,
  ppurposeCoordinateOfReason,
 )
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.Lib.Data (
  (#&&),
  (#||),
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  pnoMore,
  pnonEmpty,
 )
import Midgard.Lib.Mpf.Proof (emptyMerkleTreeRoot, pdoesNotHaveFast, phasFast)
import Midgard.Lib.NativeTx.Compact (pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (Resumable),
  FieldView (..),
  Half (BodyField),
  Verified (Verified),
  noWitnessSet,
  pfieldItemAt,
  pfieldItemCount,
  pfieldView,
  pprovisionalFieldItemCount,
 )
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  pfieldGrammarCheckpointHash,
  pfieldWalkCheckpointHash,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Shared ClaimContextV1 helpers -----------------------------------------------

{- | @claim_start.coordinate_v1(context)@ given @boundIndexD@ and @targetD@ of
@ClaimContextV1@.
-}
pcoordinateV1 ::
  Term s PData ->
  Term s PData ->
  Term s r ->
  (PurposeCoordinate s -> Term s r) ->
  Term s r
pcoordinateV1 boundIndexD targetD none some =
  pconstr targetD $ \tTag tFields ->
    pcaseInt
      tTag
      [ -- 0: LeafPurpose
        let subjectD = pat 0 (pconstrFields (pat 0 (pconstrFields boundIndexD)))
         in pconstr (pat 5 (pconstrFields subjectD)) $ \rTag rFields ->
              pcaseInt
                rTag
                [ ppurposeCoordinateOfReason (pat 0 rFields) none some
                , none
                ]
      , -- 1: RedeemerPointer { redeemer_index, coordinate }
        pfieldsN 2 (pconstrFields (pat 1 tFields)) $ \case
          [kD, iD] -> \_ -> some (PurposeCoordinate (pasInt # kD) (pasInt # iD))
          _ -> \_ -> perror
      ]

{- | @claim_start.distinct_coordinate_v1(context, expectedKind)@: validates the
target coordinate has kind @expectedKind@ (in @0..3@), non-negative index, and
differs from @observed.authenticated.selection.coordinate@ when @observed@ is
@Some@. Calls @k coordIdx coordD@.
-}
pdistinctCoordinateV1 ::
  Term s PData ->
  Integer ->
  (Term s PInteger -> Term s PData -> Term s r) ->
  Term s r
pdistinctCoordinateV1 contextD expectedKind k =
  pfieldsN 3 (pconstrFields contextD) $ \case
    [boundIndexD, observedD, targetD] -> \_ ->
      pcoordinateV1 boundIndexD targetD perror $ \coord ->
        plet coord.pcIndex $ \idx ->
          pguard (coord.pcKind #== pconstant expectedKind #&& 0 #<= idx) $
            let distinct =
                  pconstr observedD $ \oTag oFields ->
                    pcaseInt
                      oTag
                      [ let obsCoordD =
                              pat 2 (pconstrFields (pat 0 (pconstrFields (pat 0 (pconstrFields (pat 0 oFields))))))
                         in pinvert (pmatchesCoordinateV1 (pconstant expectedKind) idx obsCoordD)
                      , pconstant True
                      ]
             in pguard distinct (k idx (pconstrOf 0 [pconstant (I expectedKind), pI idx]))
    _ -> \_ -> perror

{- | @claim_adjudicate.leaf_reason_v1(context)@ returning the constructor tag of
@context.bound.bound.subject.rejection_reason@ (requiring @Some@).
-}
pleafReasonTagV1 :: Term s PData -> Term s PInteger
pleafReasonTagV1 boundD =
  let subjectD = pat 0 (pconstrFields boundD)
   in pconstr (pat 5 (pconstrFields subjectD)) $ \rTag rFields ->
        pguard (rTag #== 0) $
          pconstr (pat 0 rFields) (\tag _ -> tag)

-- Claim start (claim-start.ak) ------------------------------------------------

-- | @claim_start.complete_v1(context)@.
pclaimStartCompleteV1 :: Term s PData -> Term s PData
pclaimStartCompleteV1 contextD =
  pfieldsN 3 (pconstrFields contextD) $ \case
    [boundIndexD, observedD, targetD] -> \_ ->
      pcoordinateV1
        boundIndexD
        targetD
        (pconstrOf 0 [contextD, pconstant (Constr 0 [])])
        $ \coord ->
          plet coord.pcKind $ \kind ->
            plet coord.pcIndex $ \idx ->
              plet (pconstrOf 0 [pI kind, pI idx]) $ \coordD ->
                pif
                  (pinvert (ppurposeCoordinateIsValid (PurposeCoordinate kind idx)))
                  (pconstrOf 0 [contextD, pconstrOf 1 [coordD]])
                  ( pconstr observedD $ \oTag oFields ->
                      pguard (oTag #== 0) $
                        let selD = pat 0 (pconstrFields (pat 0 (pconstrFields (pat 0 oFields))))
                         in pconstr (pat 3 (pconstrFields selD)) $ \pTag pFields ->
                              pguard (pTag #== 0) $
                                plet (pat 0 pFields) $ \actualD ->
                                  pguard (pmatchesCoordinateV1 kind idx (pat 0 (pconstrFields actualD))) $
                                    pconstrOf 0 [contextD, pconstrOf 2 [actualD]]
                  )
    _ -> \_ -> perror

{- | Combined 6-arm dispatch for @claim_start.main@:
@Complete@ (0), @Spend@ (1), @SpendOutOfRange@ (2, field 0), @Observe@ (3,
field 3), @Mint@ (4, field 5), @Receive@ (5, field 2).

Shares one compiled copy of 'pverifyTxCompactCborV1' and 'pfieldView'
('BodyField', 'Resumable') across all four body-opening arms (2..5) because
fixed-stride fields 0 (@stride = 40@) and 3 (@stride = 30@) are handled
identically by 'Resumable' and 'Walked'. Calls @k targetHashD expectedStateD@.
-}
pclaimStartStepV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
pclaimStartStepV1 adjHashD spendStartHashD mintGramHashD recGramHashD arm rest contextD refs certPolicy k =
  plet (plam $ \targetHashD expectedStateD -> k targetHashD expectedStateD) $ \done ->
    plet
      ( plam $ \fieldIndex openingD onOpened ->
          pfieldsN 2 (pconstrFields (pat 0 (pconstrFields contextD))) $ \case
            [boundD, sourceIndexD] -> \_ ->
              pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
                [sourceKindD, txIdD] ->
                  plet (pasByteStr # txIdD) $ \txId ->
                    pconstr openingD $ \oTag oFields ->
                      pguard (oTag #== 0) $
                        pfieldsN 2 oFields $ \case
                          [compactD, carriageD] -> \_ ->
                            pverifyTxCompactCborV1 (pasInt # sourceKindD) txId (pasByteStr # compactD) $ \compactView ->
                              pfieldView BodyField Resumable (Verified txId compactView) noWitnessSet fieldIndex carriageD refs certPolicy $ \commitment view ->
                                onOpened
                                  # boundD
                                  # sourceIndexD
                                  # txId
                                  # commitment
                                  # view.fvStride
                                  # view.fvDeclared
                                  # view.fvHeaderLen
                                  # view.fvTotal
                                  # view.fvProvisional
                                  # view.fvRead
                                  # view.fvByteAt
                          _ -> \_ -> perror
                _ -> perror
            _ -> \_ -> perror
      )
      $ \openBodyField ->
        pcaseInt
          arm
          [ -- 0: Complete
            done # adjHashD # pclaimStartCompleteV1 contextD
          , -- 1: Spend (forwards ClaimContextV1 unchanged to claim_spend_start)
            done # spendStartHashD # contextD
          , -- 2: SpendOutOfRange { opening }
            pdistinctCoordinateV1 contextD purposeSpend $ \coordIdx coordD ->
              openBodyField
                # pconstant spendInputsFieldIndex
                # pat 0 rest
                # plam
                  ( \_ _ _ _ stride declared headerLen total provisional readRange byteAt ->
                      let view = FieldView stride declared headerLen total provisional readRange byteAt
                       in pguard (pfieldItemCount view #<= coordIdx) $
                            done # adjHashD # pconstrOf 0 [contextD, pconstrOf 1 [coordD]]
                  )
          , -- 3: Observe { opening }
            pdistinctCoordinateV1 contextD purposeObserve $ \coordIdx coordD ->
              openBodyField
                # pconstant requiredObserversFieldIndex
                # pat 0 rest
                # plam
                  ( \_ _ _ _ stride declared headerLen total provisional readRange byteAt ->
                      let view = FieldView stride declared headerLen total provisional readRange byteAt
                          factD =
                            pif
                              (pfieldItemCount view #<= coordIdx)
                              (pconstrOf 1 [coordD])
                              ( plet (pfieldItemAt view coordIdx) $ \sh ->
                                  pguard (plengthBS # sh #== 28) $
                                    pconstrOf 2 [pconstrOf 0 [coordD, pB sh, pB sh]]
                              )
                       in done # adjHashD # pconstrOf 0 [contextD, factD]
                  )
          , -- 4: Mint { opening }
            pdistinctCoordinateV1 contextD purposeMint $ \coordIdx _ ->
              openBodyField
                # pconstant mintFieldIndex
                # pat 0 rest
                # plam
                  ( \boundD sourceIndexD txId commitment stride declared headerLen total provisional readRange byteAt ->
                      let view = FieldView stride declared headerLen total provisional readRange byteAt
                          provDecl = pprovisionalFieldItemCount view
                          gc = FieldGrammarCheckpoint txId (pconstant mintFieldIndex) commitment total provDecl 0 headerLen
                          curD = pconstrOf 0 [boundD, pconstant (I mintFieldIndex), pconstant (Constr 0 []), pB (pfieldGrammarCheckpointHash gc)]
                          scanD = pconstrOf 0 [curD, pI coordIdx, pconstant (B ""), pconstant (Constr 1 []), pconstant (Constr 0 [])]
                          workD = pconstrOf 0 [sourceIndexD, scanD]
                       in done # mintGramHashD # pconstrOf 0 [contextD, workD]
                  )
          , -- 5: Receive { opening }
            pdistinctCoordinateV1 contextD purposeReceive $ \coordIdx _ ->
              openBodyField
                # pconstant outputsFieldIndex
                # pat 0 rest
                # plam
                  ( \boundD sourceIndexD txId commitment stride declared headerLen total provisional readRange byteAt ->
                      let view = FieldView stride declared headerLen total provisional readRange byteAt
                          provDecl = pprovisionalFieldItemCount view
                          gc = FieldGrammarCheckpoint txId (pconstant outputsFieldIndex) commitment total provDecl 0 headerLen
                          curD = pconstrOf 0 [boundD, pconstant (I outputsFieldIndex), pconstant (Constr 0 []), pB (pfieldGrammarCheckpointHash gc)]
                          scanD = pconstrOf 0 [curD, sourceIndexD, pconstant (B emptyMerkleTreeRoot), pconstant (I 0), pconstant (Constr 0 [])]
                       in done # recGramHashD # pconstrOf 0 [contextD, pI coordIdx, scanD]
                  )
          ]

-- Claim spend (claim-spend.ak) ------------------------------------------------

-- | @claim_spend.open_v1@.
pclaimSpendOpenV1 ::
  Env ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PData
pclaimSpendOpenV1 env contextD rawIdxTerm openingD descBytes membershipD budgetTerm refs redeemers certPolicy =
  plet budgetTerm $ \budget ->
    pguard (0 #< budget #&& budget #<= pconstant scanBatch) $
      plet rawIdxTerm $ \rawIdx ->
        pfieldsN 2 (pconstrFields (pat 0 (pconstrFields contextD))) $ \case
          [boundD, sourceIndexD] -> \_ ->
            pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
              [sourceKindD, txIdD] ->
                popenedFieldWalk
                  openingD
                  (BodyAnchor (pasByteStr # txIdD) (pasInt # sourceKindD))
                  (pconstant spendInputsFieldIndex)
                  refs
                  certPolicy
                  $ \view position ->
                    pspendCredentialInViewV1 env boundD view rawIdx descBytes membershipD redeemers $ \isScript paymentHash subject ->
                      pfoldSpendRankV1 view position budget 0 subject $ \rank advanced ->
                        let cursorD =
                              pconstrOf
                                0
                                [ boundD
                                , pconstant (I spendInputsFieldIndex)
                                , pconstant (Constr 1 []) -- Walking
                                , pB (pfieldWalkCheckpointHash advanced)
                                ]
                            scriptHashOptD = pif isScript (pconstrOf 0 [pB paymentHash]) (pconstant (Constr 1 []))
                            targetD = pconstrOf 0 [scriptHashOptD, pB subject]
                         in pconstrOf
                              0
                              [ contextD
                              , sourceIndexD
                              , cursorD
                              , pI rawIdx
                              , targetD
                              , pI rank
                              , pboolData (pwalkIsComplete advanced)
                              ]
              _ -> perror
          _ -> \_ -> perror

-- | @claim_spend.advance_v1@.
pclaimSpendAdvanceV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pclaimSpendAdvanceV1 stateD opening cpBytes budget refs certPolicy =
  pfieldsN 7 (pconstrFields stateD) $ \case
    [contextD, sourceIndexD, cursorD, rawIdxD, targetD, rankD, completeD] -> \_ ->
      pguard (pinvert (pfromBoolData # completeD)) $
        padvanceSpendRankV1
          cursorD
          (pasByteStr # pat 1 (pconstrFields targetD))
          (pasInt # rankD)
          opening
          cpBytes
          budget
          refs
          certPolicy
          $ \nextCursor newRank complete ->
            pconstrOf 0 [contextD, sourceIndexD, nextCursor, rawIdxD, targetD, pI newRank, pboolData complete]
    _ -> \_ -> perror

-- | @claim_spend.finish_v1@.
pclaimSpendFinishV1 :: Term s PData -> Term s PData
pclaimSpendFinishV1 stateD =
  pfieldsN 7 (pconstrFields stateD) $ \case
    [contextD, sourceIndexD, cursorD, _, targetD, rankD, completeD] -> \_ ->
      pdistinctCoordinateV1 contextD purposeSpend $ \coordIdx coordD ->
        pats [0, 1, 2] (pconstrFields cursorD) $ \case
          [curBoundD, curFieldIdxD, curPhaseD] ->
            pguard
              ( pfromBoolData # completeD
                  #&& pconstr curPhaseD (\t _ -> t #== 1) -- Walking
                  #&& pasInt # curFieldIdxD #== pconstant spendInputsFieldIndex
                  #&& pasInt # rankD #== coordIdx
                  #&& pconstrOf 0 [curBoundD, sourceIndexD] #== pat 0 (pconstrFields contextD)
              )
              $ pfieldsN 2 (pconstrFields targetD)
              $ \case
                [scriptHashOptD, subjectD] -> \_ ->
                  let factD =
                        pconstr scriptHashOptD $ \sTag sFields ->
                          pcaseInt
                            sTag
                            [ pconstrOf 2 [pconstrOf 0 [coordD, pat 0 sFields, subjectD]]
                            , pconstrOf 1 [coordD]
                            ]
                   in pconstrOf 0 [contextD, factD]
                _ -> \_ -> perror
          _ -> perror
    _ -> \_ -> perror

-- Claim mint (claim-mint.ak) --------------------------------------------------

{- | @claim_mint.certify_v1@, calling @k nextStateD isWalking@. -}
pclaimMintCertifyV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
pclaimMintCertifyV1 stateD opening cpBytes budgetTerm refs certPolicy k =
  plet budgetTerm $ \budget ->
    pfieldsN 2 (pconstrFields stateD) $ \case
      [contextD, workD] -> \_ ->
        pfieldsN 2 (pconstrFields workD) $ \case
          [sourceIndexD, scanD] -> \_ ->
            pfieldsN 5 (pconstrFields scanD) $ \case
              [cursorD, targetOrdD, prevPolicyD, selectedD, completeD] -> \_ ->
                pguard
                  ( pinvert (pfromBoolData # completeD)
                      #&& pconstr selectedD (\t _ -> t #== 1)
                      #&& pasByteStr # prevPolicyD #== pconstant ""
                      #&& budget #<= pconstant scanBatch
                  )
                  $ pcursorCertifyBodyV1 cursorD mintFieldIndex opening cpBytes budget refs certPolicy
                  $ \nextCursor isWalking complete ->
                    let nextScan = pconstrOf 0 [nextCursor, targetOrdD, prevPolicyD, selectedD, pboolData complete]
                        nextWork = pconstrOf 0 [sourceIndexD, nextScan]
                     in k (pconstrOf 0 [contextD, nextWork]) isWalking
              _ -> \_ -> perror
          _ -> \_ -> perror
      _ -> \_ -> perror

{- | Combined 2-arm dispatch for @claim_mint_scan.main@ (@Scan@ = 0, @Finish@ = 1).

Shares a single compiled copy of 'pcursorResumeBodyV1' across both arms so
@claim_mint_scan.main@ links field-5 opening and checkpoint resumption once.
Calls @k expectedStateD@.
-}
pclaimMintScanStepV1 ::
  Term s PBool ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pclaimMintScanStepV1 isScan rest stateD refs certPolicy =
  pfieldsN 2 (pconstrFields stateD) $ \case
    [contextD, workD] -> \_ ->
      pfieldsN 2 (pconstrFields workD) $ \case
        [sourceIndexD, scanD] -> \_ ->
          pfieldsN 5 (pconstrFields scanD) $ \case
            [cursorD, targetOrdD, prevPolicyD, selectedD, completeD] -> \_ ->
              plet
                ( plam $ \openingD cpBytes onResumed ->
                    pcursorResumeBodyV1 cursorD (pconstant mintFieldIndex) openingD cpBytes refs certPolicy $ \boundD _ view position ->
                      onResumed
                        # boundD
                        # view.fvStride
                        # view.fvDeclared
                        # view.fvHeaderLen
                        # view.fvTotal
                        # view.fvProvisional
                        # view.fvRead
                        # view.fvByteAt
                        # position.wcTxId
                        # position.wcFieldIndex
                        # position.wcTotal
                        # position.wcItemCount
                        # position.wcNext
                        # position.wcOffset
                )
                $ \resumeMint ->
                  pif
                    isScan
                    ( pfieldsN 3 rest $ \case
                        [openingD, cpBytesD, budgetD] -> \_ ->
                          plet (pasInt # budgetD) $ \budget ->
                            pguard (pinvert (pfromBoolData # completeD) #&& 0 #< budget #&& budget #<= pconstant scanBatch) $
                              resumeMint
                                # openingD
                                # (pasByteStr # cpBytesD)
                                # plam
                                  ( \boundD stride declared headerLen total provisional readRange byteAt wcTxId wcFi wcTot wcDecl wcNext0 wcOff0 ->
                                      let view = FieldView stride declared headerLen total provisional readRange byteAt
                                          pos0 = FieldWalkCheckpoint wcTxId wcFi wcTot wcDecl wcNext0 wcOff0
                                       in plet (pasInt # targetOrdD) $ \targetOrd ->
                                            pmatch
                                              ( ( pfix $ \self -> plam $ \left prevPol sel next offset ->
                                                    let here = pos0 {wcNext = next, wcOffset = offset}
                                                     in pif
                                                          (left #== 0 #|| pwalkIsComplete here)
                                                          (pcon (PPair (pcon (PPair prevPol sel)) (pcon (PPair next offset))))
                                                          ( pmintPolicyV1 view here $ \policyId advanced ->
                                                              pguard (next #== 0 #|| prevPol #< policyId) $
                                                                let nextSel =
                                                                      pif
                                                                        (next #== targetOrd)
                                                                        (pconstrOf 0 [pconstrOf 0 [pconstrOf 0 [pconstant (I purposeMint), pI next], pB policyId, pB policyId]])
                                                                        sel
                                                                 in self # (left - 1) # policyId # nextSel # advanced.wcNext # advanced.wcOffset
                                                          )
                                                )
                                                  # budget
                                                  # (pasByteStr # prevPolicyD)
                                                  # selectedD
                                                  # wcNext0
                                                  # wcOff0
                                              )
                                              $ \(PPair polSel posRes) ->
                                                pmatch polSel $ \(PPair finalPrev finalSel) ->
                                                  pmatch posRes $ \(PPair endNext endOff) ->
                                                    let finalPos = pos0 {wcNext = endNext, wcOffset = endOff}
                                                        nextScan =
                                                          pconstrOf
                                                            0
                                                            [ pcursorAfterWalkV1 boundD mintFieldIndex finalPos
                                                            , targetOrdD
                                                            , pB finalPrev
                                                            , finalSel
                                                            , pboolData (pwalkIsComplete finalPos)
                                                            ]
                                                     in pconstrOf 0 [contextD, pconstrOf 0 [sourceIndexD, nextScan]]
                                  )
                        _ -> \_ -> perror
                    )
                    ( pfieldsN 2 rest $ \case
                        [openingD, cpBytesD] -> \_ ->
                          pdistinctCoordinateV1 contextD purposeMint $ \coordIdx coordD ->
                            pguard (pasInt # targetOrdD #== coordIdx #&& pfromBoolData # completeD) $
                              resumeMint
                                # openingD
                                # (pasByteStr # cpBytesD)
                                # plam
                                  ( \boundD _ _ _ _ _ _ _ wcTxId wcFi wcTot wcDecl wcNext0 wcOff0 ->
                                      let checkpoint = FieldWalkCheckpoint wcTxId wcFi wcTot wcDecl wcNext0 wcOff0
                                       in pguard
                                            ( pwalkIsComplete checkpoint
                                                #&& pconstrOf 0 [boundD, sourceIndexD] #== pat 0 (pconstrFields contextD)
                                            )
                                            $ let factD =
                                                    pconstr selectedD $ \sTag sFields ->
                                                      pcaseInt
                                                        sTag
                                                        [ plet (pat 0 sFields) $ \actualD ->
                                                            pguard (pmatchesCoordinateV1 (pconstant purposeMint) coordIdx (pat 0 (pconstrFields actualD)) #&& coordIdx #< wcNext0) $
                                                              pconstrOf 2 [actualD]
                                                        , pguard (wcNext0 #<= coordIdx) $
                                                            pconstrOf 1 [coordD]
                                                        ]
                                               in pconstrOf 0 [contextD, factD]
                                  )
                        _ -> \_ -> perror
                    )
            _ -> \_ -> perror
        _ -> \_ -> perror
    _ -> \_ -> perror

-- Claim receive (claim-receive.ak) --------------------------------------------

{- | @claim_receive.certify_v1@, calling @k nextStateD isWalking@. -}
pclaimReceiveCertifyV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
pclaimReceiveCertifyV1 stateD opening cpBytes budgetTerm refs certPolicy k =
  plet budgetTerm $ \budget ->
    pfieldsN 3 (pconstrFields stateD) $ \case
      [contextD, targetOrdD, scanD] -> \_ ->
        pfieldsN 5 (pconstrFields scanD) $ \case
          [cursorD, sourceIndexD, rootD, countD, completeD] -> \_ ->
            pguard
              ( pinvert (pfromBoolData # completeD)
                  #&& pasInt # countD #== 0
                  #&& pasByteStr # rootD #== pconstant emptyMerkleTreeRoot
                  #&& budget #<= pconstant scanBatch
              )
              $ pcursorCertifyBodyV1 cursorD outputsFieldIndex opening cpBytes budget refs certPolicy
              $ \nextCursor isWalking complete ->
                let nextScan = pconstrOf 0 [nextCursor, sourceIndexD, rootD, countD, pboolData complete]
                 in k (pconstrOf 0 [contextD, targetOrdD, nextScan]) isWalking
          _ -> \_ -> perror
      _ -> \_ -> perror

-- | @claim_receive.advance_outputs_v1@.
pclaimReceiveAdvanceOutputsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pclaimReceiveAdvanceOutputsV1 stateD opening cpBytes witnesses refs certPolicy =
  pfieldsN 3 (pconstrFields stateD) $ \case
    [contextD, targetOrdD, scanD] -> \_ ->
      pconstrOf 0 [contextD, targetOrdD, padvanceOutputsV1 scanD opening cpBytes witnesses refs certPolicy]
    _ -> \_ -> perror

-- | @claim_receive.finish_outputs_v1@.
pclaimReceiveFinishOutputsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pclaimReceiveFinishOutputsV1 stateD opening cpBytes refs certPolicy =
  pfieldsN 3 (pconstrFields stateD) $ \case
    [contextD, targetOrdD, scanD] -> \_ ->
      pfinishOutputsV1 scanD opening cpBytes refs certPolicy $ \boundD sourceIndexD outRootD expectedCountD ->
        pconstrOf
          0
          [ contextD
          , pinitialDeclarationV1 boundD sourceIndexD outRootD expectedCountD (pconstrOf 0 [targetOrdD])
          ]
    _ -> \_ -> perror

-- | Returns @True@ iff a list has at most @limit@ elements.
plistLenAtMost :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
plistLenAtMost limit xs =
  ( pfix $ \self -> plam $ \remCount ys ->
      pcaseList
        ys
        (pconstant True)
        (\_ rest -> pif (remCount #== 0) (pconstant False) (self # (remCount - 1) # rest))
  )
    # pconstant @PInteger limit
    # xs

-- | @claim_receive.advance_declaration_v1@.
pclaimReceiveAdvanceDeclarationV1 ::
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData
pclaimReceiveAdvanceDeclarationV1 stateD entriesTerm =
  plet entriesTerm $ \entries ->
    pguard (plistLenAtMost scanBatch entries) $
      pfieldsN 2 (pconstrFields stateD) $ \case
        [contextD, scanD] -> \_ ->
          pconstrOf 0 [contextD, padvanceDeclarationV1 scanD entries]
        _ -> \_ -> perror

-- | @claim_receive.finish_declaration_v1@.
pclaimReceiveFinishDeclarationV1 :: Term s PData -> Term s PData
pclaimReceiveFinishDeclarationV1 stateD =
  pfieldsN 2 (pconstrFields stateD) $ \case
    [contextD, scanD] -> \_ ->
      pdistinctCoordinateV1 contextD purposeReceive $ \coordIdx coordD ->
        pfieldsN 9 (pconstrFields scanD) $ \case
          [boundD, sourceIndexD, outRootD, expectedCountD, declRootD, declCountD, _, targetOrdOptD, selectedD] -> \_ ->
            plet (pasInt # declCountD) $ \declCount ->
              pguard
                ( pconstr targetOrdOptD (\tTag tFields -> tTag #== 0 #&& pasInt # pat 0 tFields #== coordIdx)
                    #&& declCount #== pasInt # expectedCountD
                    #&& pasByteStr # declRootD #== pasByteStr # outRootD
                    #&& pconstrOf 0 [boundD, sourceIndexD] #== pat 0 (pconstrFields contextD)
                )
                $ let factD =
                        pconstr selectedD $ \sTag sFields ->
                          pcaseInt
                            sTag
                            [ plet (pat 0 (pconstrFields (pat 0 sFields))) $ \purposeD ->
                                pguard (pmatchesCoordinateV1 (pconstant purposeReceive) coordIdx (pat 0 (pconstrFields purposeD)) #&& coordIdx #< declCount) $
                                  pconstrOf 2 [purposeD]
                            , pguard (declCount #<= coordIdx) $
                                pconstrOf 1 [coordD]
                            ]
                   in pconstrOf 0 [contextD, factD]
          _ -> \_ -> perror
    _ -> \_ -> perror

-- Claim adjudicate & claimed redeemer scan (claim-adjudicate.ak:37-262) -------

-- | @claim_adjudicate.resolve_v1@.
pclaimResolveV1 :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PData
pclaimResolveV1 contextD boundD observedD purposeFactD =
  let factD =
        pconstr purposeFactD $ \fTag fFields ->
          pcaseInt
            fTag
            [ -- 0: NotRequired
              pconstant (Constr 0 [])
            , -- 1: ImpossiblePurpose { coordinate }
              pconstrOf 1 [pat 0 fFields]
            , -- 2: ExistingPurpose { purpose }
              plet (pat 0 fFields) $ \purposeD ->
                pconstr observedD $ \oTag oFields ->
                  pguard (oTag #== 0) $
                    plet (pat 0 oFields) $ \decisionD ->
                      pfieldsN 2 (pconstrFields decisionD) $ \case
                        [authD, redeemerMissingD] -> \_ ->
                          pfieldsN 2 (pconstrFields authD) $ \case
                            [selD, srcOptD] -> \_ ->
                              pguard (pat 3 (pconstrFields selD) #== pconstrOf 0 [purposeD]) $
                                plet (pisNone # srcOptD) $ \srcIsNone ->
                                  plet (pleafReasonTagV1 boundD) $ \rTag ->
                                    pguard (rTag #== 31 #|| rTag #== 32) $
                                      pif
                                        srcIsNone
                                        (pconstrOf 2 [authD])
                                        ( pif
                                            (rTag #== 31)
                                            (pconstrOf 4 [authD])
                                            (pif (pfromBoolData # redeemerMissingD) (pconstrOf 6 [decisionD]) (pconstrOf 5 [decisionD]))
                                        )
                            _ -> \_ -> perror
                        _ -> \_ -> perror
            ]
   in pconstrOf 0 [contextD, factD]

{- | Combined 3-arm dispatch for @claim_adjudicate.main@:
@Resolve@ (0), @Lookup@ (1), and @LookupScan@ (2).

Shares one compiled copy of @ExistingPurpose@ extraction, strict
@SourceV1@ shape validation ('pcheckSourceV1Shape'), and MPF @has@ proof
verification across @Lookup@ and @LookupScan@. Calls @k targetHashD
expectedStateD@.
-}
pclaimAdjudicateStepV1 ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
pclaimAdjudicateStepV1 termHashD scanGramHashD arm rest stateD refs certPolicy k =
  plet (plam $ \targetHashD expectedStateD -> k targetHashD expectedStateD) $ \done ->
    pfieldsN 2 (pconstrFields stateD) $ \case
      [contextD, purposeFactD] -> \_ ->
        pfieldsN 3 (pconstrFields contextD) $ \case
          [boundIndexD, observedD, targetD] -> \_ ->
            pfieldsN 2 (pconstrFields boundIndexD) $ \case
              [boundD, sourceIndexD] -> \_ ->
                pif
                  (arm #== 0)
                  ( -- 0: Resolve
                    done # termHashD # pclaimResolveV1 contextD boundD observedD purposeFactD
                  )
                  ( pguard (arm #== 1 #|| arm #== 2) $
                      pconstr purposeFactD $ \fTag fFields ->
                        pguard (fTag #== 2) $
                          plet (pat 0 fFields) $ \purposeD ->
                            pats [0, 1] (pconstrFields purposeD) $ \case
                              [coordD, scriptHashD] ->
                                plet (pasByteStr # scriptHashD) $ \scriptHash ->
                                  pguard (ppurposeCoordinateIsValidV1 # coordD #&& plengthBS # scriptHash #== 28) $
                                    plet (pconstrOf 0 [boundD, sourceIndexD, coordD, pconstrOf 0 [purposeD]]) $ \selectionD ->
                                      pfieldsN 2 rest $ \case
                                        [sourceOptD, proofD] -> \afterProof ->
                                          plet (pasList # proofD) $ \proof ->
                                            plet
                                              ( plam $ \srcD ->
                                                  pcheckSourceV1Shape srcD $ \srcHash ->
                                                    pguard (srcHash #== scriptHash) $
                                                      phasFast (pasByteStr # pat 0 (pconstrFields sourceIndexD)) scriptHash (pserialiseData # srcD) proof $
                                                        pasInt # pat 3 (pconstrFields srcD)
                                              )
                                              $ \verifyPresentLang ->
                                                pconstr sourceOptD $ \sTag sFields ->
                                                  pif
                                                    (arm #== 1)
                                                    ( -- 1: Lookup { source, proof }
                                                      let isRedeemerPtr = pconstr targetD (\tTag _ -> tTag #== 1)
                                                       in done
                                                            # termHashD
                                                            # pconstrOf
                                                              0
                                                              [ contextD
                                                              , pcaseInt
                                                                  sTag
                                                                  [ -- Some(source)
                                                                    pfieldsN 1 sFields $ \case
                                                                      [srcD] -> \extra ->
                                                                        pnoMore extra $
                                                                          plet (verifyPresentLang # srcD) $ \langTag ->
                                                                            plet (pconstrOf 0 [selectionD, pconstrOf 0 [srcD]]) $ \authD ->
                                                                              pif
                                                                                isRedeemerPtr
                                                                                (pif (langTag #== 0) (pconstrOf 3 [authD]) (pconstrOf 4 [authD]))
                                                                                ( plet (pleafReasonTagV1 boundD) $ \rTag ->
                                                                                    pif
                                                                                      (rTag #== 31)
                                                                                      (pconstrOf 4 [authD])
                                                                                      (pguard (rTag #== 32 #&& langTag #== 0) (pconstrOf 3 [authD]))
                                                                                )
                                                                      _ -> \_ -> perror
                                                                  , -- None
                                                                    pnoMore sFields $
                                                                      pdoesNotHaveFast (pasByteStr # pat 0 (pconstrFields sourceIndexD)) scriptHash proof $
                                                                        pguard
                                                                          (isRedeemerPtr #|| plet (pleafReasonTagV1 boundD) (\rTag -> rTag #== 31 #|| rTag #== 32))
                                                                          (pconstrOf 2 [pconstrOf 0 [selectionD, sourceOptD]])
                                                                  ]
                                                              ]
                                                    )
                                                    ( -- 2: LookupScan { source, proof, opening }
                                                      pguard (pleafReasonTagV1 boundD #== 32 #&& sTag #== 0) $
                                                        pnonEmpty afterProof $ \openingD _ ->
                                                          pfieldsN 1 sFields $ \case
                                                            [srcD] -> \extra ->
                                                              pnoMore extra $
                                                                plet (verifyPresentLang # srcD) $ \langTag ->
                                                                  pguard (pisRedeemerBearingLanguageV1 langTag) $
                                                                    plet (pconstrOf 0 [selectionD, pconstrOf 0 [srcD]]) $ \authD ->
                                                                      predeemerInitialScanV1 authD selectionD openingD refs certPolicy $ \scanStateD ->
                                                                        done # scanGramHashD # pconstrOf 0 [contextD, scanStateD]
                                                            _ -> \_ -> perror
                                                    )
                                        _ -> \_ -> perror
                              _ -> perror
                  )
              _ -> \_ -> perror
          _ -> \_ -> perror
      _ -> \_ -> perror

{- | @claim_adjudicate.claimed_certify_v1@, calling @k nextStateD isWalking@. -}
pclaimedCertifyV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
pclaimedCertifyV1 stateD opening cpBytes budget refs certPolicy k =
  pfieldsN 2 (pconstrFields stateD) $ \case
    [contextD, scanD] -> \_ ->
      predeemerScanCertifyV1 scanD opening cpBytes budget refs certPolicy $ \nextScan isWalking ->
        k (pconstrOf 0 [contextD, nextScan]) isWalking
    _ -> \_ -> perror

-- | @claim_adjudicate.claimed_advance_v1@.
pclaimedAdvanceV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pclaimedAdvanceV1 stateD opening cpBytes budget refs certPolicy =
  pfieldsN 2 (pconstrFields stateD) $ \case
    [contextD, scanD] -> \_ ->
      pconstrOf 0 [contextD, predeemerScanAdvanceV1 scanD opening cpBytes budget refs certPolicy]
    _ -> \_ -> perror

-- | @claim_adjudicate.claimed_decision_v1@.
pclaimedDecisionV1 :: Term s PData -> Term s PData
pclaimedDecisionV1 stateD =
  pfieldsN 2 (pconstrFields stateD) $ \case
    [contextD, scanD] -> \_ ->
      predeemerScanDecisionV1 scanD $ \authenticatedD redeemerMissingD ->
        plet (pconstrOf 0 [authenticatedD, redeemerMissingD]) $ \decisionD ->
          let factD =
                pif
                  (pfromBoolData # redeemerMissingD)
                  (pconstrOf 6 [decisionD]) -- RedeemerAbsent
                  (pconstrOf 5 [decisionD]) -- RedeemerPresent
           in pconstrOf 0 [contextD, factD]
    _ -> \_ -> perror
