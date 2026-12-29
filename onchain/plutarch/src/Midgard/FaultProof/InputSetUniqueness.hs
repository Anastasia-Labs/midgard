{-# LANGUAGE DuplicateRecordFields #-}

{- | Input-set-uniqueness fault-proof family (P045): ports
@onchain/aiken/lib/midgard/fraud-proofs/input-set-uniqueness/{rule,step-01,step-02,step-03,step-04}.ak@
and @onchain/aiken/validators/fraud-proofs/input-set-uniqueness/step-0{1,2,3,4}.ak@.
-}
module Midgard.FaultProof.InputSetUniqueness (
  -- * Constants
  duplicateInputReasonTag,
  checkpointDomain,
  uniqueScanBatch,

  -- * Validators
  inputSetUniquenessStep01,
  inputSetUniquenessStep02,
  inputSetUniquenessStep03,
  inputSetUniquenessStep04,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  TxOpening (BodyTxOpening),
  panchoredFieldView,
  panchoredNativeTx,
  pfieldOpening,
  referenceInputsFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep, indexedStep)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  pencodeVerdictSubjectV1,
  popenForcedSubjectV1,
  popenedRejectionReasonV1,
 )
import Midgard.FaultProof.Thread (Mover (ProverOnly), Thread (..), ValueRule (Preserve))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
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
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbytesAre, pbytesHead)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..), pfieldItemAt, pfieldItemCount)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, I))

-- Constants -------------------------------------------------------------------

-- | Constructor index of @RejectionReasonV1.DuplicateInput@.
duplicateInputReasonTag :: Integer
duplicateInputReasonTag = 3

-- | Domain tag of @input_set_uniqueness/rule.checkpoint_v1@.
checkpointDomain :: ByteString
checkpointDomain = "midgard/fraud-proofs/input-set-uniqueness/checkpoint-v1"

-- | Maximum batch size of @input_set_uniqueness/step_04@ @Advance@.
uniqueScanBatch :: Integer
uniqueScanBatch = 32

-- Shared helpers --------------------------------------------------------------

pencodeDefiniteBytes :: Term s (PByteString :--> PByteString)
pencodeDefiniteBytes = phoistAcyclic $ plam $ \b -> pbytesHead # (plengthBS # b) <> b

pserInt :: Term s PInteger -> Term s PByteString
pserInt n = pserialiseData # pforgetData (pdata n)

{- | @input_set_uniqueness/rule.checkpoint_v1@.
Also checks @bound.subject@ canonicity via 'pencodeVerdictSubjectV1'.
-}
pcheckpointV1 ::
  Term
    s
    ( PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
    )
pcheckpointV1 = phoistAcyclic $ plam $ \bound spendCount refCount spendCursor refCursor prevItem nextHash ->
  pfieldsN 5 (pconstrFields bound) $ \case
    [subject, f1D, i1D, f2D, i2D] -> \_ ->
      pblake2b_256
        # ( pconstant checkpointDomain
              <> pencodeVerdictSubjectV1 # subject
              <> pserInt (pasInt # f1D)
              <> pserInt (pasInt # i1D)
              <> pserInt (pasInt # f2D)
              <> pserInt (pasInt # i2D)
              <> pserInt spendCount
              <> pserInt refCount
              <> pserInt spendCursor
              <> pserInt refCursor
              <> pencodeDefiniteBytes # prevItem
              <> pencodeDefiniteBytes # nextHash
          )
    _ -> \_ -> error "pfieldsN 5 binds five fields"

-- Step 01 ---------------------------------------------------------------------

{- | @input_set_uniqueness/step_01.main@.
Parameters, in blueprint order: @step_02_validator_script_hash@,
@step_03_validator_script_hash@, @computation_thread_token_policy_id@, @hub_oracle@.
-}
inputSetUniquenessStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
inputSetUniquenessStep01 env = plam $ \step02HashData step03HashData threadPolicy hub ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \args continue ->
        pconstr (pat 0 (pconstrFields args)) $ \srcTag srcFields ->
          pcaseInt
            srcTag
            [ -- 0: AcceptedSource { inclusion }
              nativeTxContinue env hub (pat 0 srcFields) continue $ \ntx ->
                pguard
                  ( pisNone # ntx.move.thread.state
                      #&& pmatch ntx.view.validityCode (\case PJust c -> c #== 0; PNothing -> pconstant False)
                  )
                  $ ntx.move.nextHash #== pasByteStr # step02HashData
                    #&& ntx.move.nextState #== pconstrOf 0 [pforgetData (pdata ntx.txId)]
            , -- 1: ForcedSource { input_index, output_index, header, membership }
              pfieldsN 4 srcFields $ \case
                [inIdxD, outIdxD, header, membership] -> \_ ->
                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pguard (pisNone # move.thread.state) $
                      popenForcedSubjectV1 move.thread.name header membership $ \subject _ ->
                        pats [1, 3] (pconstrFields subject) $ \case
                          [dirD, txIdD] ->
                            pif
                              (pasInt # dirD #== pconstant directionWrongfulAcceptance)
                              ( move.nextHash #== pasByteStr # step02HashData
                                  #&& move.nextState #== pconstrOf 0 [txIdD, pconstant (I 1)]
                              )
                              ( pguard (pasInt # dirD #== pconstant directionWrongfulRejection) $
                                  pconstr (popenedRejectionReasonV1 # subject) $ \rTag rFs ->
                                    pguard (rTag #== pconstant duplicateInputReasonTag) $
                                      pfieldsN 4 rFs $ \case
                                        [f1D, i1D, f2D, i2D] -> \more ->
                                          pnoMore more $
                                            plet (pasInt # f1D) $ \_ ->
                                              plet (pasInt # i1D) $ \_ ->
                                                plet (pasInt # f2D) $ \_ ->
                                                  plet (pasInt # i2D) $ \_ ->
                                                    move.nextHash #== pasByteStr # step03HashData
                                                      #&& move.nextState #== pconstrOf 0 [pconstrOf 0 [subject, f1D, i1D, f2D, i2D]]
                                        _ -> \_ -> error "pfieldsN 4 binds four fields"
                              )
                          _ -> perror
                _ -> \_ -> error "pfieldsN 4 binds four fields"
            ]
    )
    ctx

-- Step 02 ---------------------------------------------------------------------

{- | @input_set_uniqueness/step_02.main@.
Parameters, in blueprint order: @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@.
-}
inputSetUniquenessStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
inputSetUniquenessStep02 = plam $ \proofPolicy proofAddress threadPolicy certPolicyData ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pnonEmpty finish.arguments $ \outIdxD afterOut ->
          pnonEmpty afterOut $ \mintIdxD restArgs ->
            finish.closes (pasInt # outIdxD) (pasInt # mintIdxD)
              #&& pconstr finish.thread.state
                ( \oTag oFs ->
                    pguard (oTag #== 0) $
                      pnonEmpty (pconstrFields (pat 0 oFs)) $ \badTxIdD afterTxId ->
                        plet (pasByteStr # badTxIdD) $ \badTxId ->
                          plet
                            ( pcaseList
                                afterTxId
                                0
                                (\srcKindD more -> pnoMore more (pasInt # srcKindD))
                            )
                            $ \srcKind ->
                              plet (pasList # finish.field txReferenceInputs) $ \refs ->
                                plet (pasByteStr # certPolicyData) $ \certPolicy ->
                                  pconstr finish.payload $ \pTag _ ->
                                    pfieldsN 3 restArgs $ \case
                                      [idx1D, idx2D, arg3] -> \after3 ->
                                        let anchor = BodyAnchor badTxId srcKind
                                            compactTerm =
                                              pif
                                                (pTag #== 0 #|| pTag #== 1)
                                                (pfieldOpening anchor arg3 $ \txOpening _ -> case txOpening of BodyTxOpening c -> c; _ -> perror)
                                                (pguard (pTag #== 2) (pasByteStr # arg3))
                                         in panchoredNativeTx (BodyTxOpening compactTerm) anchor $ \anchored ->
                                              plet
                                                ( plam $ \fIdx carriageD ->
                                                    panchoredFieldView anchored fIdx carriageD refs certPolicy $ \v ->
                                                      plam (pfieldItemAt v)
                                                )
                                                $ \openItem ->
                                                  pif
                                                    (pTag #== 0 #|| pTag #== 1)
                                                    ( plet (openItem # pTag # pat 1 (pconstrFields arg3)) $ \itemAt ->
                                                        plet (pasInt # idx1D) $ \i1 ->
                                                          plet (pasInt # idx2D) $ \i2 ->
                                                            i1 #< i2 #&& (itemAt # i1 #== itemAt # i2)
                                                    )
                                                    ( pfieldsN 2 after3 $ \case
                                                        [spendCarriage, refCarriage] -> \_ ->
                                                          plet (openItem # pconstant spendInputsFieldIndex # spendCarriage) $ \spendAt ->
                                                            plet (openItem # pconstant referenceInputsFieldIndex # refCarriage) $ \refAt ->
                                                              (spendAt # (pasInt # idx1D)) #== (refAt # (pasInt # idx2D))
                                                        _ -> \_ -> error "pfieldsN 2 binds two fields"
                                                    )
                                      _ -> \_ -> error "pfieldsN 3 binds three fields"
                )
    )
    ctx

-- Step 03 ---------------------------------------------------------------------

{- | @input_set_uniqueness/step_03.main@.
Parameters, in blueprint order: @step_04_hash@, @thread_policy@,
@field_certificate_policy@.
-}
inputSetUniquenessStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
inputSetUniquenessStep03 = plam $ \step04HashData threadPolicy certPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ args state move ->
        pfieldsN 3 args $ \case
          [compactD, spendCarriage, refCarriage] -> \_ ->
            plet (pat 0 (pconstrFields state)) $ \bound ->
              pats [2, 3] (pconstrFields (pat 0 (pconstrFields bound))) $ \case
                [srcKindD, txIdD] ->
                  plet (pasByteStr # step04HashData) $ \step04Hash ->
                    plet (pasList # move.field txReferenceInputs) $ \refs ->
                      plet (pasByteStr # certPolicyData) $ \certPolicy ->
                        panchoredNativeTx (BodyTxOpening (pasByteStr # compactD)) (BodyAnchor (pasByteStr # txIdD) (pasInt # srcKindD)) $ \anchored ->
                          plet (plam $ \fIdx carriageD -> panchoredFieldView anchored fIdx carriageD refs certPolicy pfieldItemCount) $ \openCount ->
                            plet (openCount # pconstant spendInputsFieldIndex # spendCarriage) $ \spendCount ->
                              plet (openCount # pconstant referenceInputsFieldIndex # refCarriage) $ \refCount ->
                                pguard (0 #<= spendCount #&& 0 #<= refCount) $
                                  plet (pcheckpointV1 # bound # spendCount # refCount # 0 # 0 # mempty # step04Hash) $ \cpHash ->
                                    move.nextHash #== step04Hash
                                      #&& move.nextState
                                      #== pconstrOf
                                        0
                                        [ bound
                                        , pforgetData (pdata spendCount)
                                        , pforgetData (pdata refCount)
                                        , pconstant (I 0)
                                        , pconstant (I 0)
                                        , pconstant (B "")
                                        , pforgetData (pdata step04Hash)
                                        , pforgetData (pdata cpHash)
                                        ]
                _ -> perror
          _ -> \_ -> error "pfieldsN 3 binds three fields"
    )
    ctx

-- Step 04 ---------------------------------------------------------------------

{- | @input_set_uniqueness/step_04.main@.
Parameters, in blueprint order: @fraud_policy@, @fraud_address@,
@thread_policy@, @field_certificate_policy@.
-}
inputSetUniquenessStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
inputSetUniquenessStep04 = plam $ \proofPolicy proofAddress threadPolicy certPolicyData ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pnonEmpty finish.arguments $ \outIdxD afterOut ->
          plet (plam $ \fpIdx -> finish.closes (pasInt # outIdxD) fpIdx) $ \close ->
            pconstr finish.thread.state $ \oTag oFs ->
            pguard (oTag #== 0) $
              pfieldsN 8 (pconstrFields (pat 0 oFs)) $ \case
                [bound, spendCountD, refCountD, spendCursorD, refCursorD, prevItemD, nextExpectedHashD, cpHashD] -> \_ ->
                  plet (pasInt # spendCountD) $ \spendCount ->
                    plet (pasInt # refCountD) $ \refCount ->
                      plet (pasInt # spendCursorD) $ \spendCursor ->
                        plet (pasInt # refCursorD) $ \refCursor ->
                          plet (pasByteStr # prevItemD) $ \prevItem ->
                            plet (pasByteStr # nextExpectedHashD) $ \nextExpectedHash ->
                              plet (spendCursor + refCursor #== 0) $ \atStart ->
                                plet
                                  ( pdelay $
                                      0 #<= spendCount
                                        #&& 0 #<= refCount
                                        #&& 0 #<= spendCursor
                                        #&& spendCursor #<= spendCount
                                        #&& 0 #<= refCursor
                                        #&& refCursor #<= refCount
                                        #&& plengthBS # nextExpectedHash #== 28
                                        #&& pif atStart (prevItem #== mempty) (plengthBS # prevItem #== 38)
                                        #&& pasByteStr # cpHashD #== pcheckpointV1 # bound # spendCount # refCount # spendCursor # refCursor # prevItem # nextExpectedHash
                                  )
                                  $ \authentic ->
                                    pconstr finish.payload $ \pTag _ ->
                                      pcaseInt
                                        pTag
                                        [ -- 0: Advance { input_index, output_index, compact_bytes, spend_carriage, ref_carriage }
                                          finish.moves ProverOnly Preserve (pasInt # outIdxD) $ \outputHash outputState ->
                                            pguard (pforce authentic #&& nextExpectedHash #== finish.thread.ownHash) $
                                              pfieldsN 3 afterOut $ \case
                                                [compactD, spendCarriageD, refCarriageD] -> \_ ->
                                                  pats [2, 3] (pconstrFields (pat 0 (pconstrFields bound))) $ \case
                                                    [srcKindD, txIdD] ->
                                                      plet (pasList # finish.field txReferenceInputs) $ \refs ->
                                                        plet (pasByteStr # certPolicyData) $ \certPolicy ->
                                                          panchoredNativeTx (BodyTxOpening (pasByteStr # compactD)) (BodyAnchor (pasByteStr # txIdD) (pasInt # srcKindD)) $ \anchored ->
                                                            plet
                                                              ( plam $ \fIdx carriageD expectedCount cursor batchLen ->
                                                                  panchoredFieldView anchored fIdx carriageD refs certPolicy $ \view ->
                                                                    pguard (pfieldItemCount view #== expectedCount) $
                                                                      view.fvRead # (view.fvHeaderLen + 40 * cursor) # (40 * batchLen)
                                                              )
                                                              $ \readBatch ->
                                                                plet (spendCount - spendCursor) $ \sAvail ->
                                                                  plet (pif (sAvail #< pconstant uniqueScanBatch) sAvail (pconstant uniqueScanBatch)) $ \spendRem ->
                                                                    plet (refCount - refCursor) $ \rAvail ->
                                                                      plet (pif (rAvail #< pconstant uniqueScanBatch) rAvail (pconstant uniqueScanBatch)) $ \refRem ->
                                                                        plet (readBatch # pconstant spendInputsFieldIndex # spendCarriageD # spendCount # spendCursor # spendRem) $ \spendEnc ->
                                                                          plet (readBatch # pconstant referenceInputsFieldIndex # refCarriageD # refCount # refCursor # refRem) $ \refEnc ->
                                                                            plet
                                                                              ( plam $ \enc idx ->
                                                                                  plet (40 * idx) $ \off ->
                                                                                    pguard (pbytesAre enc off "\x58\x26") $
                                                                                      psliceBS # (off + 2) # 38 # enc
                                                                              )
                                                                              $ \readItem ->
                                                                                plet
                                                                                  ( plam $ \si ri newPrev ->
                                                                                      pguard (0 #< si + ri) $
                                                                                        plet (spendCursor + si) $ \newSpendCursor ->
                                                                                          plet (refCursor + ri) $ \newRefCursor ->
                                                                                            plet finish.thread.ownHash $ \ownHash ->
                                                                                              plet (pcheckpointV1 # bound # spendCount # refCount # newSpendCursor # newRefCursor # newPrev # ownHash) $ \newCp ->
                                                                                                outputHash #== ownHash
                                                                                                  #&& outputState
                                                                                                  #== pconstrOf
                                                                                                    0
                                                                                                    [ bound
                                                                                                    , spendCountD
                                                                                                    , refCountD
                                                                                                    , pforgetData (pdata newSpendCursor)
                                                                                                    , pforgetData (pdata newRefCursor)
                                                                                                    , pforgetData (pdata newPrev)
                                                                                                    , pforgetData (pdata ownHash)
                                                                                                    , pforgetData (pdata newCp)
                                                                                                    ]
                                                                                  )
                                                                                  $ \done ->
                                                                                    let merge = pfix $ \self -> plam $ \stepsLeft si ri isFirst prev ->
                                                                                          pif
                                                                                            (stepsLeft #== 0)
                                                                                            (done # si # ri # prev)
                                                                                            ( pif
                                                                                                (si #< spendRem)
                                                                                                ( pif
                                                                                                    (ri #< refRem)
                                                                                                    ( plet (readItem # spendEnc # si) $ \s ->
                                                                                                        plet (readItem # refEnc # ri) $ \r ->
                                                                                                          pif
                                                                                                            (s #< r)
                                                                                                            (pguard (isFirst #|| prev #< s) $ self # (stepsLeft - 1) # (si + 1) # ri # pconstant False # s)
                                                                                                            (pguard (r #< s #&& (isFirst #|| prev #< r)) $ self # (stepsLeft - 1) # si # (ri + 1) # pconstant False # r)
                                                                                                    )
                                                                                                    ( pif
                                                                                                        (refCursor + ri #== refCount)
                                                                                                        ( plet (readItem # spendEnc # si) $ \s ->
                                                                                                            pguard (isFirst #|| prev #< s) $
                                                                                                              self # (stepsLeft - 1) # (si + 1) # ri # pconstant False # s
                                                                                                        )
                                                                                                        (done # si # ri # prev)
                                                                                                    )
                                                                                                )
                                                                                                ( pif
                                                                                                    (ri #< refRem #&& spendCursor + si #== spendCount)
                                                                                                    ( plet (readItem # refEnc # ri) $ \r ->
                                                                                                        pguard (isFirst #|| prev #< r) $
                                                                                                          self # (stepsLeft - 1) # si # (ri + 1) # pconstant False # r
                                                                                                    )
                                                                                                    (done # si # ri # prev)
                                                                                                )
                                                                                            )
                                                                                     in merge # pconstant @PInteger uniqueScanBatch # 0 # 0 # atStart # prevItem
                                                    _ -> perror
                                                _ -> \_ -> error "pfieldsN 3 binds three fields"
                                        , -- 1: Finalize { input_index, output_index, fraud_proof_mint_redeemer_index }
                                          close # (pasInt # pat 0 afterOut)
                                            #&& pforce authentic
                                            #&& pfieldsN
                                              5
                                              (pconstrFields bound)
                                              ( \case
                                                  [subject, f1D, i1D, f2D, i2D] -> \_ ->
                                                    let inRange f i =
                                                          0 #<= i #&& pif (f #== 0) (i #< spendCount) (pif (f #== 1) (i #< refCount) (pconstant False))
                                                        noDup =
                                                          plet (pasInt # f1D) $ \f1 ->
                                                            plet (pasInt # i1D) $ \i1 ->
                                                              plet (pasInt # f2D) $ \f2 ->
                                                                plet (pasInt # i2D) $ \i2 ->
                                                                  (pif (inRange f1 i1) (pif (inRange f2 i2) (f1 #== f2 #&& i1 #== i2) (pconstant True)) (pconstant True))
                                                     in -- `authentic` already ran `pencodeVerdictSubjectV1 # subject` (which checks canonicity),
                                                        -- so `terminal_contradiction_v1(subject, False)` reduces to `direction == 1`.
                                                        ((spendCursor #== spendCount #&& refCursor #== refCount) #|| noDup)
                                                          #&& pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection
                                                  _ -> \_ -> error "pfieldsN 5 binds five fields"
                                              )
                                        , -- 2: ItemDistinct { input_index, output_index, fraud_proof_mint_redeemer_index, native_tx_compact_cbor, field1_carriage, field2_carriage }
                                          pfieldsN 4 afterOut $ \case
                                            [fpMintIdxD, compactD, carriage1D, carriage2D] -> \_ ->
                                              close # (pasInt # fpMintIdxD)
                                                #&& pforce authentic
                                                #&& pfieldsN
                                                  5
                                                  (pconstrFields bound)
                                                  ( \case
                                                      [subject, f1D, i1D, f2D, i2D] -> \_ ->
                                                        pats [1, 2, 3] (pconstrFields subject) $ \case
                                                          [dirD, srcKindD, txIdD] ->
                                                            pguard (pasInt # dirD #== pconstant directionWrongfulRejection) $
                                                              plet (pasInt # f1D) $ \f1 ->
                                                                plet (pasInt # f2D) $ \f2 ->
                                                                  pguard ((f1 #== 0 #|| f1 #== 1) #&& (f2 #== 0 #|| f2 #== 1)) $
                                                                    plet (pasList # finish.field txReferenceInputs) $ \refs ->
                                                                      plet (pasByteStr # certPolicyData) $ \certPolicy ->
                                                                        panchoredNativeTx (BodyTxOpening (pasByteStr # compactD)) (BodyAnchor (pasByteStr # txIdD) (pasInt # srcKindD)) $ \anchored ->
                                                                          plet
                                                                            ( plam $ \fIdx carriageD idx ->
                                                                                panchoredFieldView anchored fIdx carriageD refs certPolicy $ \v ->
                                                                                  pfieldItemAt v idx
                                                                            )
                                                                            $ \readItemAt ->
                                                                              pinvert
                                                                                ( readItemAt # f1 # carriage1D # (pasInt # i1D)
                                                                                    #== readItemAt # f2 # carriage2D # (pasInt # i2D)
                                                                                )
                                                          _ -> perror
                                                      _ -> \_ -> error "pfieldsN 5 binds five fields"
                                                  )
                                            _ -> \_ -> error "pfieldsN 4 binds four fields"
                                        ]
                _ -> \_ -> error "pfieldsN 8 binds eight fields"
    )
    ctx
