{-# LANGUAGE DuplicateRecordFields #-}

{- | The twelve remaining non-claim @direct_script_derivation/*.main@
validators (P059 + P060):

* @bind_event.main@: opens @event_to_step_root@ into @EventSelectedV1@.
* @bind_pre_state.main@: opens @transition_trace_root@ and computes
  @network_order_context_v1@ into @BoundV1@.
* @purpose_select.main@: routes @Spend@ -> @spend_select@, @Observe@ ->
  @source_lookup@, @Mint@ -> @mint_grammar@, @Receive@ -> @receive_start@.
* @spend_select.main@: opens field 0 and the selected spent input's ledger
  descriptor into @SpendStateV1@ for @spend_scan@.
* @spend_scan.main@: folds spends-only sorted rank over field 0 and emits
  @SelectionV1@ to @source_lookup@.
* @mint_grammar.main@: certifies field-5 envelopes in bounded batches,
  self-looping while certifying and advancing to @mint_scan@ on completion.
* @mint_scan.main@: walks certified field-5 policy headers checking ascending
  order and recording @target_ordinal@, emitting @SelectionV1@ to
  @source_lookup@.
* @receive_start.main@: opens field 2 for grammar certification into
  @OutputStateV1@ for @receive_grammar@.
* @receive_grammar.main@: certifies field-2 envelopes, self-looping while
  certifying and advancing to @receive_outputs@ on completion.
* @receive_outputs.main@: folds protected-script output credentials into the
  output MPF, forwarding complete custody to @receive_finish@.
* @receive_finish.main@: independently reopens field 2 to prove exhaustion and
  seeds @DeclarationStateV1@ with @target_ordinal@ for @receive_declaration@.
* @receive_declaration.main@: reconstructs the sorted receive-credential MPF
  and checks equality with @output_root@, emitting @SelectionV1@ to
  @next_step_script_hash@.

Off-chain decoder audit: every file in
@demo/midgard-fault-proofs/src/direct-purpose-family/@ encodes spend redeemers
via @Data.to@ and never decodes spend redeemers. All written output datums
match the canonical wire layout byte for byte, and spend redeemers are read by
position (D1).
-}
module Midgard.FaultProof.DirectScriptDerivation.MainValidators (
  dsdBindEvent,
  dsdBindPreState,
  dsdPurposeSelect,
  dsdSpendSelect,
  dsdSpendScan,
  dsdMintGrammar,
  dsdMintScan,
  dsdReceiveStart,
  dsdReceiveGrammar,
  dsdReceiveOutputs,
  dsdReceiveFinish,
  dsdReceiveDeclaration,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.DirectScriptDerivation.AllPurposes (pcursorCertifyBodyV1)
import Midgard.FaultProof.DirectScriptDerivation.Bind (peventPreRootV1, pselectEventV1)
import Midgard.FaultProof.DirectScriptDerivation.Purpose (
  padvanceSpendV1,
  pfinishMintV1,
  pfinishSpendV1,
  pinitialSpendV1,
  pmintPurposeAdvanceV1,
  ppurposeSelectStepV1,
 )
import Midgard.FaultProof.DirectScriptDerivation.Receive (
  padvanceDeclarationV1,
  padvanceOutputsV1,
  pfinishOutputsV1,
  pfinishReceiveDeclarationV1,
  pinitialDeclarationV1,
  pinitialOutputsV1,
 )
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (scanBatch)
import Midgard.FaultProof.FieldOpening (mintFieldIndex, outputsFieldIndex)
import Midgard.FaultProof.Step (Move (..), classicStep, indexedStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (
  (#&&),
  pat,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnonEmpty,
 )
import Midgard.Lib.Mpf.Proof (emptyMerkleTreeRoot)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

{- | @fraud_proofs/direct_script_derivation/bind_event.main@.

Parameters in blueprint order: @next_step_script_hash@,
@computation_thread_token_policy_id@, @ctx@.
-}
dsdBindEvent :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
dsdBindEvent env = plam $ \nextHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txRedeemers]
    ( \_ rest state move ->
        move.nextHash #== pasByteStr # nextHashD
          #&& move.nextState #== pselectEventV1 env state (pat 0 rest) (pasMap # move.field txRedeemers)
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/bind_pre_state.main@.

Parameters in blueprint order: @next_step_script_hash@,
@computation_thread_token_policy_id@, @ctx@.
-}
dsdBindPreState :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
dsdBindPreState env = plam $ \nextHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txRedeemers]
    ( \_ rest state move ->
        move.nextHash #== pasByteStr # nextHashD
          #&& move.nextState #== peventPreRootV1 env state (pat 0 rest) (pasMap # move.field txRedeemers)
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/purpose_select.main@.

Parameters in blueprint order: @source_lookup_script_hash@,
@spend_select_script_hash@, @mint_grammar_script_hash@,
@receive_start_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @ctx@.
-}
dsdPurposeSelect ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
dsdPurposeSelect = plam $ \lookupHashD spendSelHashD mintGramHashD recStartHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest state move ->
        ppurposeSelectStepV1
          lookupHashD
          spendSelHashD
          mintGramHashD
          recStartHashD
          arm
          rest
          state
          (pasList # move.field txReferenceInputs)
          (pasByteStr # certPolicyD)
          $ \targetHashD expectedStateD ->
            move.nextHash #== pasByteStr # targetHashD #&& move.nextState #== expectedStateD
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/spend_select.main@.

Parameters in blueprint order: @spend_scan_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdSpendSelect :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdSpendSelect env = plam $ \spendScanHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs, txRedeemers]
    ( \_ rest state move ->
        pfieldsN 4 rest $ \case
          [rawIdxD, openingD, descCborD, membershipD] -> \_ ->
            move.nextHash #== pasByteStr # spendScanHashD
              #&& move.nextState
                #== pinitialSpendV1
                  env
                  state
                  (pasInt # rawIdxD)
                  openingD
                  (pasByteStr # descCborD)
                  membershipD
                  (pasList # move.field txReferenceInputs)
                  (pasMap # move.field txRedeemers)
                  (pasByteStr # certPolicyD)
          _ -> \_ -> perror
    )
    ctx

{- | Shared driver for @spend_scan.main@ and @mint_scan.main@ whose redeemer is
@MintActionV1 = Scan { args: ProgressArgsV1 } | Finish { input_index, output_index }@.
-}
mintActionStep ::
  Term s PData ->
  ( Term s PData ->
    Term s PData ->
    Term s PByteString ->
    Term s PInteger ->
    Term s (PBuiltinList PData) ->
    Term s PData
  ) ->
  (Term s PData -> Term s PData) ->
  Term s PData ->
  Term s PData ->
  Term s PUnit
mintActionStep lookupHashD onScan onFinish threadPolicy ctx =
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pconstr action $ \aTag aFields ->
          plet (pcaseInt aTag [pconstrFields (pnonEmpty aFields const), aFields]) $ \fields ->
            pnonEmpty fields $ \inIdxD afterIn ->
              pnonEmpty afterIn $ \outIdxD rest ->
                continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                  pconstr move.thread.state $ \sTag sFields ->
                    pguard (sTag #== 0) $
                      pnonEmpty sFields $ \stD _ ->
                        pif
                          (aTag #== 0)
                          ( pfieldsN 3 rest $ \case
                              [openingD, cpBytesD, budgetD] -> \_ ->
                                move.nextHash #== move.thread.ownHash
                                  #&& move.nextState
                                    #== onScan stD openingD (pasByteStr # cpBytesD) (pasInt # budgetD) (pasList # move.field txReferenceInputs)
                              _ -> \_ -> perror
                          )
                          ( move.nextHash #== pasByteStr # lookupHashD
                              #&& move.nextState #== onFinish stD
                          )
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/spend_scan.main@.

Parameters in blueprint order: @source_lookup_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdSpendScan :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdSpendScan = plam $ \lookupHashD threadPolicy certPolicyD ctx ->
  mintActionStep
    lookupHashD
    (\stD op cp bgt refs -> padvanceSpendV1 stD op cp bgt refs (pasByteStr # certPolicyD))
    pfinishSpendV1
    threadPolicy
    ctx

{- | @fraud_proofs/direct_script_derivation/mint_grammar.main@.

Parameters in blueprint order: @mint_scan_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdMintGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdMintGrammar = plam $ \mintScanHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            plet (pasInt # budgetD) $ \budget ->
              pfieldsN 2 (pconstrFields state) $ \case
                [sourceIndexD, scanD] -> \_ ->
                  pfieldsN 5 (pconstrFields scanD) $ \case
                    [cursorD, targetOrdD, prevPolicyD, selectedD, completeD] -> \_ ->
                      pguard
                        ( pinvert (pfromBoolData # completeD)
                            #&& selectedD #== pconstant (Constr 1 [])
                            #&& pasByteStr # prevPolicyD #== pconstant ""
                            #&& budget #<= pconstant scanBatch
                        )
                        $ pcursorCertifyBodyV1
                          cursorD
                          mintFieldIndex
                          openingD
                          (pasByteStr # cpBytesD)
                          budget
                          (pasList # move.field txReferenceInputs)
                          (pasByteStr # certPolicyD)
                        $ \nextCursor isWalking complete ->
                          move.nextHash #== pif isWalking (pasByteStr # mintScanHashD) move.thread.ownHash
                            #&& move.nextState
                              #== pconstrOf
                                0
                                [ sourceIndexD
                                , pconstrOf 0 [nextCursor, targetOrdD, prevPolicyD, selectedD, pboolData complete]
                                ]
                    _ -> \_ -> perror
                _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/mint_scan.main@.

Parameters in blueprint order: @source_lookup_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdMintScan :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdMintScan = plam $ \lookupHashD threadPolicy certPolicyD ctx ->
  mintActionStep
    lookupHashD
    ( \stD op cp bgt refs ->
        plet bgt $ \budget ->
          pguard (budget #<= pconstant scanBatch) $
            pfieldsN 2 (pconstrFields stD) $ \case
              [sourceIndexD, scanD] -> \_ ->
                pconstrOf 0 [sourceIndexD, pmintPurposeAdvanceV1 scanD op cp budget refs (pasByteStr # certPolicyD)]
              _ -> \_ -> perror
    )
    pfinishMintV1
    threadPolicy
    ctx

{- | @fraud_proofs/direct_script_derivation/receive_start.main@.

Parameters in blueprint order: @receive_grammar_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdReceiveStart :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdReceiveStart = plam $ \recGramHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        move.nextHash #== pasByteStr # recGramHashD
          #&& move.nextState
            #== pinitialOutputsV1
              state
              (pat 0 rest)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/receive_grammar.main@.

Parameters in blueprint order: @receive_outputs_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdReceiveGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdReceiveGrammar = plam $ \recOutHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            pfieldsN 5 (pconstrFields state) $ \case
              [cursorD, sourceIndexD, rootD, countD, completeD] -> \_ ->
                pguard
                  ( pinvert (pfromBoolData # completeD)
                      #&& pasInt # countD #== 0
                      #&& pasByteStr # rootD #== pconstant emptyMerkleTreeRoot
                  )
                  $ pcursorCertifyBodyV1
                    cursorD
                    outputsFieldIndex
                    openingD
                    (pasByteStr # cpBytesD)
                    (pasInt # budgetD)
                    (pasList # move.field txReferenceInputs)
                    (pasByteStr # certPolicyD)
                  $ \nextCursor isWalking complete ->
                    move.nextHash #== pif isWalking (pasByteStr # recOutHashD) move.thread.ownHash
                      #&& move.nextState
                        #== pconstrOf 0 [nextCursor, sourceIndexD, rootD, countD, pboolData complete]
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/receive_outputs.main@.

Parameters in blueprint order: @receive_finish_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdReceiveOutputs :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdReceiveOutputs = plam $ \recFinHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest state move ->
        pcaseInt
          arm
          [ -- 0: Scan { outputs_opening, checkpoint_bytes, witnesses }
            pfieldsN 3 rest $ \case
              [openingD, cpBytesD, witnessesD] -> \_ ->
                move.nextHash #== move.thread.ownHash
                  #&& move.nextState
                    #== padvanceOutputsV1
                      state
                      openingD
                      (pasByteStr # cpBytesD)
                      (pasList # witnessesD)
                      (pasList # move.field txReferenceInputs)
                      (pasByteStr # certPolicyD)
              _ -> \_ -> perror
          , -- 1: Finish
            pguard (pfromBoolData # pat 4 (pconstrFields state)) $
              move.nextHash #== pasByteStr # recFinHashD
                #&& move.nextState #== state
          ]
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/receive_finish.main@.

Parameters in blueprint order: @receive_declaration_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
dsdReceiveFinish :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
dsdReceiveFinish = plam $ \recDeclHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, targetOrdOptD] -> \_ ->
            pfinishOutputsV1
              state
              openingD
              (pasByteStr # cpBytesD)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
              $ \boundD sourceIndexD rootD countD ->
                pconstr targetOrdOptD $ \tTag tFields ->
                  pguard (tTag #== 0) $
                    plet (pasInt # pnonEmpty tFields const) $ \idx ->
                      pguard (0 #<= idx) $
                        move.nextHash #== pasByteStr # recDeclHashD
                          #&& move.nextState #== pinitialDeclarationV1 boundD sourceIndexD rootD countD (pconstrOf 0 [pI idx])
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/direct_script_derivation/receive_declaration.main@.

Parameters in blueprint order: @next_step_script_hash@,
@computation_thread_token_policy_id@, @ctx@.
-}
dsdReceiveDeclaration :: Term s (PData :--> PData :--> PData :--> PUnit)
dsdReceiveDeclaration = plam $ \nextHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \arm rest state move ->
        pcaseInt
          arm
          [ -- 0: Scan { entries }
            move.nextHash #== move.thread.ownHash
              #&& move.nextState #== padvanceDeclarationV1 state (pasList # pat 0 rest)
          , -- 1: Finish
            move.nextHash #== pasByteStr # nextHashD
              #&& move.nextState #== pfinishReceiveDeclarationV1 state
          ]
    )
    ctx
