{-# LANGUAGE DuplicateRecordFields #-}

{- | Field-item-width-illegal fault-proof family (P033): ports
@onchain/aiken/lib/midgard/fraud-proofs/field-item-width-illegal/rule.ak@ and
all three validators under
@onchain/aiken/validators/fraud-proofs/field-item-width-illegal/@:

* @step_01.main@: opens an accepted or forced @VerdictSubjectV1@ and binds
  @(field_index, item_index, compact)@ into @BoundCoordinateV1@.
* @step_02.main@: either authenticates an unsupported coordinate statically
  (@ItemOutOfDomain@), or opens the field (whole view or grammar-certified
  fields 2/5) and authenticates item legality into @AuthenticatedItemV1@.
* @step_03.main@: finalizer verifying either an exact wrongful-rejection naming
  of a legal/out-of-domain coordinate, or that an illegal item contradicts the
  subject via @first_fault_v1.leaf_admits_fault_v1@.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/field-item-width-illegal/@
never decodes any of the three spend redeemers; all written step datums match
the canonical constructor and field layout, and spend redeemers are read by
position (D1).
-}
module Midgard.FaultProof.FieldItemWidthIllegal (
  fieldItemWidthIllegalReasonTag,
  fieldItemWidthIllegalStep01,
  fieldItemWidthIllegalStep02,
  fieldItemWidthIllegalStep03,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor, WitnessAnchor),
  popenedCertifiedField,
  popenedWholeFieldView,
 )
import Midgard.FaultProof.FirstFault (FaultPosition (CanonicalFault), pleafAdmitsFault)
import Midgard.FaultProof.Step (Move (..), finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pboolData, pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenedRejectionReasonV1,
  psubjectIsCanonical,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Cbor.FixedItemLegality (
  pfixedItemIsLegalV1,
  pisFixedFieldV1,
  pitemWidthIsLegalV1,
 )
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pcaseInt,
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.FieldAccess.Doors (pfieldFixedEncodedItemAt)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView, pfieldItemAt, pfieldItemCount)
import Midgard.Lib.NativeTx.FieldGrammarCertificateReader (
  pcertifiedFieldItemCount,
  pcertifiedFieldItemExtent,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | Constructor index of @RejectionReasonV1.FieldItemWidthIllegal { field_index, item_index }@.
fieldItemWidthIllegalReasonTag :: Integer
fieldItemWidthIllegalReasonTag = 1

pcoordinateIsSupported :: Term s (PInteger :--> PInteger :--> PBool)
pcoordinateIsSupported = phoistAcyclic $ plam $ \fieldIdx itemIdx ->
  0 #<= itemIdx #&& (pisFixedFieldV1 # fieldIdx #|| fieldIdx #== 2 #|| fieldIdx #== 5)

-- | Encode a verified 'TxCompactView' into canonical @Data@.
ptxCompactViewData :: TxCompactView s -> Term s PData
ptxCompactViewData view =
  let b = view.body
      bodyData =
        pconstrOf
          0
          [ pB b.spendInputsHash
          , pB b.referenceInputsHash
          , pB b.outputsHash
          , pI b.fee
          , pI b.validityIntervalStart
          , pI b.validityIntervalEnd
          , pB b.requiredObserversHash
          , pB b.requiredSignersHash
          , pB b.mintHash
          , pB b.scriptIntegrityHash
          , pB b.auxiliaryDataHash
          , pI b.networkId
          ]
      optCode = pmatch view.validityCode $ \case
        PJust code -> pconstrOf 0 [pI code]
        PNothing -> pconstant (Constr 1 [])
   in pconstrOf 0 [bodyData, pB view.witnessSetHash, optCode]

-- | @field_item_width_illegal/step_01.main@.
-- Parameters: @step_02_validator_script_hash@, @computation_thread_token_policy_id@, @hub_oracle@.
fieldItemWidthIllegalStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fieldItemWidthIllegalStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  psubjectStep01
    env
    False
    step02Hash
    threadPolicy
    hub
    ( \src ->
        pfieldsN 2 src.ssExtraArgs $ \case
          [fieldIdxD, itemIdxD] -> \_ ->
            plet (pasInt # fieldIdxD) $ \fieldIdx ->
              plet (pasInt # itemIdxD) $ \itemIdx ->
                pguard
                  ( pcoordinateIsSupported # fieldIdx # itemIdx
                      #|| ( pasInt # pat 1 (pconstrFields src.ssSubject) #== pconstant directionWrongfulRejection
                              #&& popenedRejectionReasonV1 # src.ssSubject #== pconstrOf fieldItemWidthIllegalReasonTag [fieldIdxD, itemIdxD]
                          )
                  )
                  (pconstrOf 0 [src.ssSubject, fieldIdxD, itemIdxD, ptxCompactViewData src.ssView])
          _ -> \_ -> perror
    )
    ctx

pauthenticateWhole :: Term s PInteger -> Term s PInteger -> FieldView s -> Term s PData
pauthenticateWhole fieldIdx itemIdx view =
  pif
    (pfieldItemCount view #<= itemIdx)
    (pconstant (Constr 0 []))
    ( pconstrOf
        1
        [ pboolData $
            pif
              (pisFixedFieldV1 # fieldIdx)
              ( pfixedItemIsLegalV1
                  # fieldIdx
                  # pif
                    (itemIdx #== 0)
                    (pcon PNothing)
                    (pcon (PJust (pfieldFixedEncodedItemAt view (itemIdx - 1))))
                  # pfieldFixedEncodedItemAt view itemIdx
              )
              (pitemWidthIsLegalV1 # fieldIdx # (plengthBS # pfieldItemAt view itemIdx))
        ]
    )

-- | @field_item_width_illegal/step_02.main@.
-- Parameters: @step_03_validator_script_hash@, @computation_thread_token_policy_id@,
-- @field_preimage_certificate_policy_id@, @field_grammar_certificate_policy_id@.
fieldItemWidthIllegalStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
fieldItemWidthIllegalStep02 = plam $ \step03HashData threadPolicy certPolicyData grammarPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest bound move ->
        pfieldsN 2 rest $ \case
          [openingOptD, grammarOptD] -> \_ ->
            pfieldsN 4 (pconstrFields bound) $ \case
              [subject, fieldIdxD, itemIdxD, compactD] -> \_ ->
                plet (pasInt # fieldIdxD) $ \fieldIdx ->
                  plet (pasInt # itemIdxD) $ \itemIdx ->
                    plet (plam $ \obsD -> move.nextHash #== pasByteStr # step03HashData #&& move.nextState #== pconstrOf 0 [subject, fieldIdxD, itemIdxD, obsD]) $ \finish ->
                      pif
                        (pcoordinateIsSupported # fieldIdx # itemIdx)
                        ( pconstr openingOptD $ \oTag oFields ->
                            pguard (oTag #== 0) $
                              plet (pat 0 oFields) $ \opening ->
                                pats [2, 3] (pconstrFields subject) $ \case
                                  [kindD, txIdD] ->
                                    plet (pasByteStr # txIdD) $ \txId ->
                                      plet (pasInt # kindD) $ \sourceKind ->
                                        plet (pasList # move.field txReferenceInputs) $ \refs ->
                                          plet (pasByteStr # certPolicyData) $ \certPolicy ->
                                            pconstr grammarOptD $ \gTag gFields ->
                                              pif
                                                (gTag #== 1)
                                                ( pif
                                                    (fieldIdx #== 7)
                                                    ( popenedWholeFieldView
                                                        opening
                                                        (WitnessAnchor txId (pasByteStr # pat 1 (pconstrFields compactD)) sourceKind)
                                                        fieldIdx
                                                        refs
                                                        certPolicy
                                                        (\view -> finish # pauthenticateWhole fieldIdx itemIdx view)
                                                    )
                                                    ( popenedWholeFieldView
                                                        opening
                                                        (BodyAnchor txId sourceKind)
                                                        fieldIdx
                                                        refs
                                                        certPolicy
                                                        (\view -> finish # pauthenticateWhole fieldIdx itemIdx view)
                                                    )
                                                )
                                                ( pguard (gTag #== 0 #&& (fieldIdx #== 2 #|| fieldIdx #== 5)) $
                                                    popenedCertifiedField
                                                      opening
                                                      (BodyAnchor txId sourceKind)
                                                      fieldIdx
                                                      (pasInt # pat 0 gFields)
                                                      refs
                                                      certPolicy
                                                      (pasByteStr # grammarPolicyData)
                                                      $ \view certified ->
                                                        finish
                                                          # pif
                                                            (pcertifiedFieldItemCount certified #<= itemIdx)
                                                            (pconstant (Constr 0 []))
                                                            ( pcertifiedFieldItemExtent view certified itemIdx $ \_ width ->
                                                                pconstrOf 1 [pboolData (pitemWidthIsLegalV1 # fieldIdx # width)]
                                                            )
                                                )
                                  _ -> perror
                        )
                        ( pguard (pisNone # openingOptD #&& pisNone # grammarOptD) $
                            finish # pconstant (Constr 0 [])
                        )
              _ -> \_ -> perror
          _ -> error "pfieldsN 2 binds two fields"
    )
    ctx

-- | @field_item_width_illegal/step_03.main@.
-- Parameters: @fraud_proof_token_policy_id@, @fraud_proof_token_address@,
-- @computation_thread_token_policy_id@.
fieldItemWidthIllegalStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fieldItemWidthIllegalStep03 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) $
      pfieldsN 4 (pconstrFields (pat 0 optFields)) $ \case
        [subjectD, fieldIdxD, itemIdxD, obsD] -> \_ ->
          let refutesNamedRejection =
                psubjectIsCanonical # subjectD
                  #&& pasInt # pat 1 (pconstrFields subjectD) #== pconstant directionWrongfulRejection
                  #&& pat 5 (pconstrFields subjectD) #== pconstrOf 0 [pconstrOf fieldItemWidthIllegalReasonTag [fieldIdxD, itemIdxD]]
           in pconstr obsD $ \obsTag obsFields ->
                pcaseInt
                  obsTag
                  [ refutesNamedRejection
                  , pif
                      (pfromBoolData # pat 0 obsFields)
                      refutesNamedRejection
                      (pinvert (pleafAdmitsFault subjectD (CanonicalFault (pasInt # fieldIdxD) (pasInt # itemIdxD))))
                  ]
        _ -> \_ -> perror
