{-# LANGUAGE DuplicateRecordFields #-}

{- | Purpose selection, spend rank scanning, and mint policy scanning for the
@direct_script_derivation@ family (P059):

* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/purpose.ak@
  (@spend_credential_in_view_v1@, @open_spend_credential_v1@, @open_observe_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/mint-purpose.ak@
  (@initial_v1@, @advance_v1@, @selected_purpose_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/purpose-workers.ak@
  (@selected_v1@, @initial_mint_v1@, @finish_mint_v1@, @initial_spend_v1@,
  @fold_spend_rank_v1@, @advance_spend_rank_v1@, @advance_spend_v1@,
  @finish_spend_v1@)

Reusable by @P059-dsd-main@ and downstream @P065+P066@ (@claim_*@) lanes.
-}
module Midgard.FaultProof.DirectScriptDerivation.Purpose (
  -- * Spend credential opening (@purpose.ak@)
  pspendCredentialInViewV1,

  -- * Purpose selection door (@purpose_select.main@)
  ppurposeSelectStepV1,

  -- * Spend selection & rank pass (@purpose-workers.ak@)
  pinitialSpendV1,
  pfoldSpendRankV1,
  padvanceSpendRankV1,
  padvanceSpendV1,
  pfinishSpendV1,

  -- * Mint purpose scan (@mint-purpose.ak@ & @purpose-workers.ak@)
  pmintPurposeAdvanceV1,
  pfinishMintV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.DirectScriptDerivation.AllPurposes (pmintPolicyV1)
import Midgard.FaultProof.DirectScriptDerivation.Core (
  purposeMint,
  purposeObserve,
  purposeSpend,
 )
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (
  pcursorAfterWalkV1,
  scanBatch,
 )
import Midgard.FaultProof.DirectScriptDerivation.Source (pcursorResumeBodyV1)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  mintFieldIndex,
  popenedFieldWalk,
  requiredObserversFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.Inclusion (pverifyMembershipCarried)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.Lib.Data (
  (#&&),
  (#||),
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnonEmpty,
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..), pdecodeMidgardTxInputCbor)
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
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkFold, pwalkIsComplete)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  pfieldGrammarCheckpointHash,
  pfieldWalkCheckpointHash,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Spend credential opening (purpose.ak) ---------------------------------------

{- | @purpose.spend_credential_in_view_v1(bound, view, index, descriptor_cbor,
membership, redeemers)@.

Calls @k isScript paymentHash rawInputItem@. Uses 'pdecodeCommitment'
(matching @purpose.ak:110@ @ledger_output_commitment_v1.decode@), which
already guarantees 'pisCanonicalAddress' on @desc.address@.
-}
pspendCredentialInViewV1 ::
  Env ->
  Term s PData ->
  FieldView s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PBool -> Term s PByteString -> Term s PByteString -> Term s r) ->
  Term s r
pspendCredentialInViewV1 env boundD view idxTerm descBytesTerm membershipD redeemers k =
  plet idxTerm $ \idx ->
    pguard (0 #<= idx #&& idx #< pfieldItemCount view) $
      plet (pfieldItemAt view idx) $ \item ->
        pdecodeMidgardTxInputCbor item $ \inp ->
          plet descBytesTerm $ \descBytes ->
            pguard (pverifyMembershipCarried env membershipD (pasByteStr # pat 3 (pconstrFields boundD)) item descBytes redeemers) $
              pmatch (pdecodeCommitment # descBytes) $ \desc ->
                pguard (desc.outputIndex #== inp.inputOutputIndex) $
                  plet desc.address $ \addr ->
                    k (pmod # (pdiv # pbyteAt addr 0 # 16) # 2 #== 1) (psliceBS # 1 # 28 # addr) item

-- Purpose selection door (purpose_select.main) --------------------------------

{- | Combined body-field dispatch for @purpose_select.main@'s 4 arms:
@Spend@ (0), @Observe@ (1, field 3), @Mint@ (2, field 5), and @Receive@ (3).

Shares a single compiled copy of 'pverifyTxCompactCborV1' and 'pfieldView'
('BodyField', 'Resumable') across @Observe@ and @Mint@ because fixed-stride
field 3 (@stride = 30@) is handled identically by 'Resumable' and 'Walked'.
Calls @k targetHashD expectedStateD@.
-}
ppurposeSelectStepV1 ::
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
ppurposeSelectStepV1 lookupHashD spendSelHashD mintGramHashD recStartHashD arm rest boundIndexD refs certPolicy k =
  plet (plam $ \targetHashD expectedStateD -> k targetHashD expectedStateD) $ \done ->
    pfieldsN 2 (pconstrFields boundIndexD) $ \case
      [boundD, sourceIndexD] -> \_ ->
        pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
          [sourceKindD, txIdD] ->
            plet
              ( plam $ \fieldIndex openingD onOpened ->
                  plet (pasByteStr # txIdD) $ \txId ->
                    pconstr openingD $ \oTag oFields ->
                      pguard (oTag #== 0) $
                        pfieldsN 2 oFields $ \case
                          [compactD, carriageD] -> \_ ->
                            pverifyTxCompactCborV1 (pasInt # sourceKindD) txId (pasByteStr # compactD) $ \compactView ->
                              pfieldView BodyField Resumable (Verified txId compactView) noWitnessSet fieldIndex carriageD refs certPolicy $ \commitment view ->
                                onOpened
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
              )
              $ \openBodyField ->
                pcaseInt
                  arm
                  [ -- 0: Spend
                    done # spendSelHashD # boundIndexD
                  , -- 1: Observe { purpose_index, opening }
                    pfieldsN 2 rest $ \case
                      [purposeIdxD, openingD] -> \_ ->
                        plet (pasInt # purposeIdxD) $ \idx ->
                          openBodyField
                            # pconstant requiredObserversFieldIndex
                            # openingD
                            # plam
                              ( \_ _ stride declared headerLen total provisional readRange byteAt ->
                                  let view = FieldView stride declared headerLen total provisional readRange byteAt
                                   in plet (pfieldItemAt view idx) $ \scriptHash ->
                                        let coordD = pconstrOf 0 [pconstant (I purposeObserve), pI idx]
                                            purposeD = pconstrOf 0 [coordD, pB scriptHash, pB scriptHash]
                                         in done
                                              # lookupHashD
                                              # pconstrOf 0 [boundD, sourceIndexD, coordD, pconstrOf 0 [purposeD]]
                              )
                      _ -> \_ -> perror
                  , -- 2: Mint { purpose_index, opening }
                    pfieldsN 2 rest $ \case
                      [purposeIdxD, openingD] -> \_ ->
                        plet (pasInt # purposeIdxD) $ \targetOrd ->
                          pguard (0 #<= targetOrd) $
                            openBodyField
                              # pconstant mintFieldIndex
                              # openingD
                              # plam
                                ( \txId commitment stride declared headerLen total provisional readRange byteAt ->
                                    let view = FieldView stride declared headerLen total provisional readRange byteAt
                                        provDecl = pprovisionalFieldItemCount view
                                        gc = FieldGrammarCheckpoint txId (pconstant mintFieldIndex) commitment total provDecl 0 headerLen
                                        curD = pconstrOf 0 [boundD, pconstant (I mintFieldIndex), pconstant (Constr 0 []), pB (pfieldGrammarCheckpointHash gc)]
                                        scanD = pconstrOf 0 [curD, pI targetOrd, pconstant (B ""), pconstant (Constr 1 []), pconstant (Constr 0 [])]
                                     in done # mintGramHashD # pconstrOf 0 [sourceIndexD, scanD]
                                )
                      _ -> \_ -> perror
                  , -- 3: Receive
                    done # recStartHashD # boundIndexD
                  ]
          _ -> perror
      _ -> \_ -> perror

-- Spend selection & rank pass (purpose-workers.ak) ----------------------------

-- | @purpose_workers.initial_spend_v1@.
pinitialSpendV1 ::
  Env ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PData
pinitialSpendV1 env boundIndexD rawIdxTerm openingD descBytes membershipD refs redeemers certPolicy =
  plet rawIdxTerm $ \rawIdx ->
    pfieldsN 2 (pconstrFields boundIndexD) $ \case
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
                pspendCredentialInViewV1 env boundD view rawIdx descBytes membershipD redeemers $ \isScript scriptHash subject ->
                  pguard isScript $
                    pconstrOf
                      0
                      [ sourceIndexD
                      , pconstrOf
                          0
                          [ boundD
                          , pconstant (I spendInputsFieldIndex)
                          , pconstant (Constr 1 []) -- Walking
                          , pB (pfieldWalkCheckpointHash position)
                          ]
                      , pI rawIdx
                      , pconstrOf 0 [pB scriptHash, pB subject]
                      , pconstant (I 0)
                      , pboolData (pwalkIsComplete position)
                      ]
          _ -> perror
      _ -> \_ -> perror

-- | @purpose_workers.fold_spend_rank_v1@.
pfoldSpendRankV1 ::
  FieldView s ->
  FieldWalkCheckpoint s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  (Term s PInteger -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
pfoldSpendRankV1 view position budget initRank subjectTerm k =
  plet subjectTerm $ \subject ->
    pwalkFold view position budget initRank (\rank _ item -> pif (item #< subject) (rank + 1) rank) k

-- | @purpose_workers.advance_spend_rank_v1@, calling @k nextCursor newRank complete@.
padvanceSpendRankV1 ::
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PInteger -> Term s PBool -> Term s r) ->
  Term s r
padvanceSpendRankV1 cursorD subject initRank opening cpBytes budgetTerm refs certPolicy k =
  plet budgetTerm $ \budget ->
    pguard (0 #< budget #&& budget #<= pconstant scanBatch) $
      pcursorResumeBodyV1 cursorD (pconstant spendInputsFieldIndex) opening cpBytes refs certPolicy $ \boundD _ view position ->
        pfoldSpendRankV1 view position budget initRank subject $ \newRank advanced ->
          k (pcursorAfterWalkV1 boundD spendInputsFieldIndex advanced) newRank (pwalkIsComplete advanced)

-- | @purpose_workers.advance_spend_v1@.
padvanceSpendV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
padvanceSpendV1 stateD opening cpBytes budget refs certPolicy =
  pfieldsN 6 (pconstrFields stateD) $ \case
    [sourceIndexD, cursorD, rawIdxD, targetD, rankD, completeD] -> \_ ->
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
            pconstrOf 0 [sourceIndexD, nextCursor, rawIdxD, targetD, pI newRank, pboolData complete]
    _ -> \_ -> perror

-- | @purpose_workers.finish_spend_v1@.
pfinishSpendV1 :: Term s PData -> Term s PData
pfinishSpendV1 stateD =
  pfieldsN 6 (pconstrFields stateD) $ \case
    [sourceIndexD, cursorD, _, targetD, rankD, completeD] -> \_ ->
      plet (pasInt # rankD) $ \rank ->
        pguard (pfromBoolData # completeD #&& 0 #<= rank) $
          pfieldsN 2 (pconstrFields targetD) $ \case
            [scriptHashD, subjectD] -> \_ ->
              let coordD = pconstrOf 0 [pconstant (I purposeSpend), pI rank]
                  purposeD = pconstrOf 0 [coordD, scriptHashD, subjectD]
               in pconstrOf 0 [pat 0 (pconstrFields cursorD), sourceIndexD, coordD, pconstrOf 0 [purposeD]]
            _ -> \_ -> perror
    _ -> \_ -> perror

-- Mint purpose scan (mint-purpose.ak & purpose-workers.ak) --------------------

-- | @mint_purpose.advance_v1@ (returning only the updated @mint_purpose.StateV1@).
pmintPurposeAdvanceV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pmintPurposeAdvanceV1 scanStateD opening cpBytes budgetTerm refs certPolicy =
  plet budgetTerm $ \budget ->
    pfieldsN 5 (pconstrFields scanStateD) $ \case
      [cursorD, targetOrdD, prevPolicyD, selectedD, completeD] -> \_ ->
        pguard (pinvert (pfromBoolData # completeD) #&& 0 #< budget) $
          pcursorResumeBodyV1 cursorD (pconstant mintFieldIndex) opening cpBytes refs certPolicy $ \boundD _ view position ->
            plet (pasInt # targetOrdD) $ \targetOrd ->
              pmatch
                ( ( pfix $ \self -> plam $ \left prevPol sel next offset ->
                      let here = position {wcNext = next, wcOffset = offset}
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
                    # position.wcNext
                    # position.wcOffset
                )
                $ \(PPair polSel posRes) ->
                  pmatch polSel $ \(PPair finalPrev finalSel) ->
                    pmatch posRes $ \(PPair endNext endOff) ->
                      let finalPos = position {wcNext = endNext, wcOffset = endOff}
                       in pconstrOf
                            0
                            [ pcursorAfterWalkV1 boundD mintFieldIndex finalPos
                            , targetOrdD
                            , pB finalPrev
                            , finalSel
                            , pboolData (pwalkIsComplete finalPos)
                            ]
      _ -> \_ -> perror

-- | @purpose_workers.finish_mint_v1@.
pfinishMintV1 :: Term s PData -> Term s PData
pfinishMintV1 mintStateD =
  pfieldsN 2 (pconstrFields mintStateD) $ \case
    [sourceIndexD, scanD] -> \_ ->
      pfieldsN 5 (pconstrFields scanD) $ \case
        [cursorD, targetOrdD, _, selectedOptD, completeD] -> \_ ->
          plet (pasInt # targetOrdD) $ \targetOrd ->
            pguard (pfromBoolData # completeD #&& 0 #<= targetOrd) $
              let coordD = pconstrOf 0 [pconstant (I purposeMint), pI targetOrd]
                  checkSel =
                    pconstr selectedOptD $ \sTag sFields ->
                      pcaseInt
                        sTag
                        [ pat 0 (pconstrFields (pnonEmpty sFields const)) #== coordD
                        , pconstant True
                        ]
               in pguard checkSel $
                    pconstrOf 0 [pat 0 (pconstrFields cursorD), sourceIndexD, coordD, selectedOptD]
        _ -> \_ -> perror
    _ -> \_ -> perror
