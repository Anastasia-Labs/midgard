{-# LANGUAGE DuplicateRecordFields #-}

{- | Unused-redeemer fault-proof family (P037): ports
@onchain/aiken/lib/midgard/fraud-proofs/unused-redeemer/walk.ak@ and all three
validators under @onchain/aiken/validators/fraud-proofs/unused-redeemer/@:

* @family_entry.main@: opens field 8 for grammar certification and seeds
  @WalkStateV1@ with the prover's declared @(redeemer_index, pointer_tag,
  pointer_index)@ (forced to @Int@ before writing into thread state to uphold
  @ClaimAdjudicate@ O4).
* @redeemer_grammar.main@: certifies up to 16 field-8 envelopes per batch,
  looping to itself while certifying and handing off to @redeemer_scan@ once
  the grammar pass completes.
* @redeemer_scan.main@: either advances the bounded field-8 pointer walk
  (recording any repeat before @redeemer_index@ and verifying the declared
  pointer at @redeemer_index@), or finishes to @claim_start@ (unrepeated hit)
  or @terminal@ (@RedeemerRepeated@ or @RedeemerOutOfRange@).

Off-chain decoder audit: @demo/midgard-fault-proofs/src/unused-redeemer/walk.ts@
encodes spend redeemers and decodes only step datums (@UnusedRedeemerWalkDatum@,
@DirectClaimStartDatum@, @DirectClaimFinalDatum@). Every written output datum
matches the canonical wire layout byte for byte, and spend redeemers are read
by position (D1).
-}
module Midgard.FaultProof.UnusedRedeemer (
  -- * Rule helpers
  pcoordinateOfPointerV1,
  pwalkOpenV1,
  pwalkCertifyV1,
  pwalkAdvanceV1,

  -- * Validators
  unusedRedeemerFamilyEntry,
  unusedRedeemerGrammar,
  unusedRedeemerScan,
) where

import Midgard.FaultProof.DirectScriptDerivation.Core (pcursorInitialRedeemersV1)
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (
  pcursorAfterWalkV1,
  pcursorCertifyWitnessV1,
  pcursorResumeWitnessV1,
  ppointerFromPrefixV1,
  scanBatch,
 )
import Midgard.FaultProof.FieldOpening (redeemersFieldIndex)
import Midgard.FaultProof.Step (Move (..), classicStep, indexedStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  (#&&),
  (#||),
  pat,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pinvert,
 )
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete, pwalkNextExtent)
import Midgard.Lib.NativeTx.MachineWalk.Opening (FieldWalkCheckpoint (..))
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Rule helpers ----------------------------------------------------------------

-- | @unused_redeemer/walk.coordinate_of_pointer_v1(tag, index)@.
pcoordinateOfPointerV1 :: Term s PInteger -> Term s PData -> Term s PData
pcoordinateOfPointerV1 ptrTag ptrIdxD =
  let kind =
        pif
          (ptrTag #== 0)
          0
          (pif (ptrTag #== 1) 1 (pif (ptrTag #== 3) 2 (pif (ptrTag #== 6) 3 (-1))))
   in pconstrOf 0 [pI kind, ptrIdxD]

{- | @unused_redeemer/walk.open_v1(bound, args, refs, certPolicy)@.
@redeemerIdxD@, @ptrTagD@ and @ptrIdxD@ come from the spend redeemer and are
written into thread state, so each is forced to @Int@ (upholding
@ClaimAdjudicate@ O4).
-}
pwalkOpenV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pwalkOpenV1 boundIndexD redeemerIdxD ptrTagD ptrIdxD opening refs certPolicy =
  pevaluated (pasInt # redeemerIdxD) $
    pevaluated (pasInt # ptrTagD) $
      pevaluated (pasInt # ptrIdxD) $
        pcursorInitialRedeemersV1 (pat 0 (pconstrFields boundIndexD)) opening refs certPolicy $ \cursorD ->
          pconstrOf
            0
            [ boundIndexD
            , redeemerIdxD
            , ptrTagD
            , ptrIdxD
            , cursorD
            , pconstant (Constr 0 []) -- repeated: False
            , pconstant (Constr 0 []) -- reached: False
            , pconstant (Constr 0 []) -- complete: False
            ]

-- | @unused_redeemer/walk.certify_v1@, passing @(nextWalkStateD, isWalking)@.
pwalkCertifyV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
pwalkCertifyV1 stateD opening cpBytes budgetTerm refs certPolicy k =
  plet budgetTerm $ \budget ->
    pguard (budget #<= pconstant scanBatch) $
      pfieldsN 8 (pconstrFields stateD) $ \case
        [boundIndexD, redeemerIdxD, ptrTagD, ptrIdxD, cursorD, repeatedD, reachedD, _] -> \_ ->
          pcursorCertifyWitnessV1 cursorD redeemersFieldIndex opening cpBytes budget refs certPolicy $ \nextCursor isWalking complete ->
            k
              ( pconstrOf
                  0
                  [ boundIndexD
                  , redeemerIdxD
                  , ptrTagD
                  , ptrIdxD
                  , nextCursor
                  , repeatedD
                  , reachedD
                  , pboolData complete
                  ]
              )
              isWalking
        _ -> \_ -> perror

{- | @unused_redeemer/walk.advance_v1(state, args, refs, certPolicy)@.
Matches @fold_v1@'s exact stopping condition (@budget == 0 || reached ||
walk_is_complete(position)@).
-}
pwalkAdvanceV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pwalkAdvanceV1 stateD opening cpBytes budgetTerm refs certPolicy =
  plet budgetTerm $ \budget ->
    pguard (budget #<= pconstant scanBatch) $
      pfieldsN 8 (pconstrFields stateD) $ \case
        [boundIndexD, redeemerIdxD, ptrTagD, ptrIdxD, cursorD, repeatedD, reachedD, _] -> \_ ->
          pcursorResumeWitnessV1 cursorD redeemersFieldIndex opening cpBytes refs certPolicy $ \boundD view position ->
            plet (pasInt # redeemerIdxD) $ \targetItemIdx ->
              plet (pasInt # ptrTagD) $ \targetTag ->
                plet (pasInt # ptrIdxD) $ \targetPtrIdx ->
                  ( pfix $ \self -> plam $ \left repeated reached next offset ->
                      let here = position {wcNext = next, wcOffset = offset}
                       in pif
                            (left #== 0 #|| reached #|| pwalkIsComplete here)
                            ( pconstrOf
                                0
                                [ boundIndexD
                                , redeemerIdxD
                                , ptrTagD
                                , ptrIdxD
                                , pcursorAfterWalkV1 boundD redeemersFieldIndex here
                                , pboolData repeated
                                , pboolData reached
                                , pboolData (pwalkIsComplete here)
                                ]
                            )
                            ( pwalkNextExtent view here $ \itemOff itemLen advanced ->
                                plet (view.fvRead # itemOff # pif (itemLen #< 19) itemLen 19) $ \prefix ->
                                  ppointerFromPrefixV1 prefix $ \ptrTag ptrIdx ->
                                    plet (ptrTag #== targetTag #&& ptrIdx #== targetPtrIdx) $ \declared ->
                                      pif
                                        (next #== targetItemIdx)
                                        (pguard declared (self # (left - 1) # repeated # pconstant True # advanced.wcNext # advanced.wcOffset))
                                        (self # (left - 1) # (repeated #|| declared) # reached # advanced.wcNext # advanced.wcOffset)
                            )
                  )
                    # budget
                    # (pfromBoolData # repeatedD)
                    # (pfromBoolData # reachedD)
                    # position.wcNext
                    # position.wcOffset
        _ -> \_ -> perror

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/unused_redeemer/family_entry.main@.

Parameters in blueprint order: @redeemer_grammar_hash@, @thread_policy@,
@certificate_policy@, @ctx@.
-}
unusedRedeemerFamilyEntry ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
unusedRedeemerFamilyEntry = plam $ \redeemerGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest boundIndex move ->
        pfieldsN 4 rest $ \case
          [redeemerIdxD, ptrTagD, ptrIdxD, openingD] -> \_ ->
            move.nextHash #== pasByteStr # redeemerGrammarHashD
              #&& move.nextState
                #== pwalkOpenV1
                  boundIndex
                  redeemerIdxD
                  ptrTagD
                  ptrIdxD
                  openingD
                  (pasList # move.field txReferenceInputs)
                  (pasByteStr # certPolicyD)
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/unused_redeemer/redeemer_grammar.main@.

Parameters in blueprint order: @redeemer_scan_hash@, @thread_policy@,
@certificate_policy@, @ctx@.
-}
unusedRedeemerGrammar ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
unusedRedeemerGrammar = plam $ \redeemerScanHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest walkState move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            pwalkCertifyV1
              walkState
              openingD
              (pasByteStr # cpBytesD)
              (pasInt # budgetD)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
              $ \expected isWalking ->
                move.nextHash #== pif isWalking (pasByteStr # redeemerScanHashD) move.thread.ownHash
                  #&& move.nextState #== expected
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/unused_redeemer/redeemer_scan.main@.

Parameters in blueprint order: @claim_start_hash@, @terminal_hash@,
@thread_policy@, @certificate_policy@, @ctx@.
-}
unusedRedeemerScan ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
unusedRedeemerScan = plam $ \claimStartHashD terminalHashD threadPolicy certPolicyD ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pconstr action $ \arm armFields ->
          pcaseInt
            arm
            [ -- 0: Scan { args: ProgressArgsV1 }
              pfieldsN 5 (pconstrFields (pat 0 armFields)) $ \case
                [inIdxD, outIdxD, openingD, cpBytesD, budgetD] -> \_ ->
                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pconstr move.thread.state $ \opt optFields ->
                      pguard (opt #== 0) $
                        move.nextHash #== move.thread.ownHash
                          #&& move.nextState
                            #== pwalkAdvanceV1
                              (pat 0 optFields)
                              openingD
                              (pasByteStr # cpBytesD)
                              (pasInt # budgetD)
                              (pasList # move.field txReferenceInputs)
                              (pasByteStr # certPolicyD)
                _ -> \_ -> perror
            , -- 1: Finish { input_index, output_index }
              pfieldsN 2 armFields $ \case
                [inIdxD, outIdxD] -> \_ ->
                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pconstr move.thread.state $ \opt optFields ->
                      pguard (opt #== 0) $
                        pfieldsN 8 (pconstrFields (pat 0 optFields)) $ \case
                          [boundIndexD, redeemerIdxD, ptrTagD, ptrIdxD, cursorD, repeatedD, reachedD, completeD] -> \_ ->
                            -- Both claim_context_v1 and final_state_v1 require cursor.phase == Walking (1).
                            pguard (pconstr (pat 2 (pconstrFields cursorD)) (\t _ -> t #== 1)) $
                              plet (pfromBoolData # reachedD) $ \reached ->
                                plet (pfromBoolData # repeatedD) $ \repeated ->
                                  plet
                                    ( pconstrOf
                                        0
                                        [ boundIndexD
                                        , pconstant (Constr 1 []) -- observed: None
                                        , pconstrOf 1 [redeemerIdxD, pcoordinateOfPointerV1 (pasInt # ptrTagD) ptrIdxD]
                                        ]
                                    )
                                    $ \claimCtx ->
                                      pif
                                        (reached #&& pinvert repeated)
                                        (move.nextHash #== pasByteStr # claimStartHashD #&& move.nextState #== claimCtx)
                                        ( let fact =
                                                pif
                                                  reached
                                                  (pconstant (Constr 7 [])) -- RedeemerRepeated (repeated already True)
                                                  (pguard (pfromBoolData # completeD) (pconstant (Constr 8 []))) -- RedeemerOutOfRange
                                           in move.nextHash #== pasByteStr # terminalHashD
                                                #&& move.nextState #== pconstrOf 0 [claimCtx, fact]
                                        )
                          _ -> \_ -> perror
                _ -> \_ -> perror
            ]
    )
    ctx
