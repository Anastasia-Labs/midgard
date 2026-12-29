{- | Validation-machine ScriptIntegrity verifiers and one-step semantic entries
(K086-vm-shared): ports

* @onchain/aiken/lib/midgard/validation-machine/script-integrity.ak@ (100% —
  all 5 @pub fn@s, 156/156 live lines);
* @onchain/aiken/lib/midgard/validation-machine/one-step.ak@ (all landed-dep
  entries — 'pverifyCanonicalDecodeOneStepV1' [lines 113-123] and all 4
  'pverifyScriptIntegrity*SemanticsV1' [lines 147-189]; compact-binding and
  static-ledger-rules semantics [lines 127-145] are in
  "Midgard.FaultProof.ValidationMachine.Entry"; @verify_cek_one_step_v1@ and
  @verify_value_and_mint_one_step_v1@ await @K099-vm-value@ and @K103-vm-cek@).

Optimization notes:
* Each of the four script-integrity stages authenticates @work_witness_cbor@
  against @pencodeNativeScriptsControlV1 control@ once and immediately reuses
  those authenticated @encodedCtrl@ bytes in the successor work witness (saving
  a full 25-field re-encode + 8 frontier encodes on every step while keeping
  exact @False@-vs-@Fails@ parity across every byte string).
* 'pverifyScriptIntegrity' decodes the witness and @NativeScriptsControlV1@
  ONCE instead of twice as in Aiken.
-}
module Midgard.FaultProof.ValidationMachine.ScriptIntegrity (
  -- * Rejection reason tag (@rejection_reason_v1@)
  reasonScriptIntegrityHashMismatch,

  -- * ScriptIntegrity verifiers (@validation_machine/script_integrity@ 100%)
  pverifyScriptIntegrityAuthentication,
  pverifyScriptIntegrityCompact,
  pverifyScriptIntegrityWitnessSet,
  pverifyScriptIntegrityFinalize,
  pverifyScriptIntegrity,

  -- * One-step semantic entries (@validation_machine/one_step@ K086 slice)
  pverifyCanonicalDecodeOneStepV1,
  pverifyScriptIntegrityStageSemanticsFast,
  pverifyScriptIntegrityAuthenticationSemanticsV1,
  pverifyScriptIntegrityCompactSemanticsV1,
  pverifyScriptIntegrityWitnessSetSemanticsV1,
  pverifyScriptIntegrityFinalizeSemanticsV1,
) where

import Midgard.FaultProof.ValidationMachine.CanonicalDecode (
  auxNoAuxiliaryWitness,
  pverifyCanonicalDecode,
 )
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor)
import Midgard.FaultProof.ValidationMachine.Shared (prejectedSuccessorIsExact)
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  NativeScriptsControl (..),
  pencodeCekInitialWitnessRaw,
  pencodeNativeScriptsControlV1,
  pencodeScriptIntegrityCompactWitnessRaw,
  pencodeScriptIntegrityFinalizeWitnessRaw,
  pencodeScriptIntegrityWitnessRaw,
  pencodeScriptIntegrityWitnessSetWitnessRaw,
  pnativeResolvedContextIsWellFormed,
  pscriptIntegrityRawControlAndStage,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashValidationContext,
  phashWorkWitness,
  phaseCanonicalDecode,
  phaseCek,
  phaseScriptIntegrity,
  pstructuralTransitionIsValid,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstrFields,
  pfieldsN,
  pnoMore,
  (#&&),
 )
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
  pdecodeNativeTxWitnessSetCompact,
  pverifyTxCompactCborV1,
 )
import Midgard.Lib.NativeTx.Compact.Source (ptxProofCommitmentV1)
import Midgard.Lib.ScriptLanguageViews (pexpectedScriptIntegrityHash)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants -------------------------------------------------------------------

-- | @rejection_reason_v1.ScriptIntegrityHashMismatch@ (arm 39).
reasonScriptIntegrityHashMismatch :: Integer
reasonScriptIntegrityHashMismatch = 39

pisNoAux :: Term s PData -> Term s PBool
pisNoAux aux = pconstrTag aux #== pconstant auxNoAuxiliaryWitness

psuccessorIs ::
  Term s PData ->
  Term s PData ->
  Integer ->
  Term s PByteString ->
  Term s PBool
psuccessorIs pre claimedSucc targetPhase nextWitness =
  pats [7, 9] (pconstrFields claimedSucc) $ \case
    [postPhaseD, postWorkRootD] ->
      pconstrTag postPhaseD #== pconstant targetPhase
        #&& pats
          [8]
          (pconstrFields pre)
          ( \case
              [prePcD] ->
                pasByteStr # postWorkRootD
                  #== phashWorkWitness # pconstant targetPhase # (pasInt # prePcD + 1) # nextWitness
              _ -> perror
          )
    _ -> perror

-- Stage 0: authentication (@script-integrity.ak:27-55@) -----------------------

pverifyAuthFrom ::
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s PBool
pverifyAuthFrom pre workWitness claimedSucc auxiliary control stage =
  pisNoAux auxiliary
    #&& stage #== 0
    #&& control.nscExecutionCursor #== control.nscExecutionCount
    #&& pnativeResolvedContextIsWellFormed control
    #&& pats
      [3, 4, 5]
      (pconstrFields pre)
      ( \case
          [preTxCommD, preCtxHashD, preSrcKindD] ->
            ptxProofCommitmentV1
              (pconstrTag preSrcKindD)
              control.nscCompactCbor
              control.nscWitnessSetCompactCbor
              control.nscFieldPreimageLengthsCbor
              #== pasByteStr # preTxCommD
              #&& phashValidationContext control.nscContextCbor #== pasByteStr # preCtxHashD
              #&& plet
                (pencodeNativeScriptsControlV1 control)
                ( \encodedCtrl ->
                    workWitness #== pencodeScriptIntegrityWitnessRaw # encodedCtrl
                      #&& psuccessorIs pre claimedSucc phaseScriptIntegrity (pencodeScriptIntegrityCompactWitnessRaw # encodedCtrl)
                )
          _ -> perror
      )

-- | @validation_machine/script_integrity.verify_script_integrity_authentication@.
pverifyScriptIntegrityAuthentication :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyScriptIntegrityAuthentication = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSuccD] -> \_ ->
      plet (pasByteStr # workWitnessD) $ \workWitness ->
        pscriptIntegrityRawControlAndStage workWitness $ \_ control stage _ ->
          pverifyAuthFrom pre workWitness claimedSuccD auxiliary control stage
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Stage 1: compact (@script-integrity.ak:57-87@) ------------------------------

pverifyCompactFrom ::
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s PBool
pverifyCompactFrom pre workWitness claimedSucc auxiliary control stage =
  pats [2, 5] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD] ->
      pverifyTxCompactCborV1 (pconstrTag preSrcKindD) (pasByteStr # preTxIdD) control.nscCompactCbor $ \view ->
        pisNoAux auxiliary
          #&& stage #== 1
          #&& plet
            (pencodeNativeScriptsControlV1 control)
            ( \encodedCtrl ->
                workWitness #== pencodeScriptIntegrityCompactWitnessRaw # encodedCtrl
                  #&& psuccessorIs
                    pre
                    claimedSucc
                    phaseScriptIntegrity
                    ( pencodeScriptIntegrityWitnessSetWitnessRaw
                        # encodedCtrl
                        # view.body.scriptIntegrityHash
                        # view.witnessSetHash
                    )
            )
    _ -> perror

-- | @validation_machine/script_integrity.verify_script_integrity_compact@.
pverifyScriptIntegrityCompact :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyScriptIntegrityCompact = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSuccD] -> \_ ->
      plet (pasByteStr # workWitnessD) $ \workWitness ->
        pscriptIntegrityRawControlAndStage workWitness $ \_ control stage _ ->
          pverifyCompactFrom pre workWitness claimedSuccD auxiliary control stage
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Stage 2: witness set (@script-integrity.ak:89-134@) -------------------------

pverifyWitnessSetFrom ::
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyWitnessSetFrom pre workWitness claimedSucc auxiliary control stage rest =
  pfieldsN 2 rest $ \case
    [sihD, wshD] -> \more ->
      pnoMore more $
        plet (pasByteStr # sihD) $ \scriptIntegrityHash ->
          plet (pasByteStr # wshD) $ \witnessSetHash ->
            pisNoAux auxiliary
              #&& stage #== 2
              #&& plengthBS # scriptIntegrityHash #== 32
              #&& plengthBS # witnessSetHash #== 32
              #&& pblake2b_256 # control.nscWitnessSetCompactCbor #== witnessSetHash
              #&& plet
                (pencodeNativeScriptsControlV1 control)
                ( \encodedCtrl ->
                    workWitness #== pencodeScriptIntegrityWitnessSetWitnessRaw # encodedCtrl # scriptIntegrityHash # witnessSetHash
                      #&& pats
                        [7, 9]
                        (pconstrFields claimedSucc)
                        ( \case
                            [postPhaseD, postWorkRootD] ->
                              pconstrTag postPhaseD #== pconstant phaseScriptIntegrity
                                #&& pdecodeNativeTxWitnessSetCompact
                                  control.nscWitnessSetCompactCbor
                                  ( \ws ->
                                      pats
                                        [8]
                                        (pconstrFields pre)
                                        ( \case
                                            [prePcD] ->
                                              pasByteStr # postWorkRootD
                                                #== phashWorkWitness
                                                  # pconstant phaseScriptIntegrity
                                                  # (pasInt # prePcD + 1)
                                                  # ( pencodeScriptIntegrityFinalizeWitnessRaw
                                                        # encodedCtrl
                                                        # scriptIntegrityHash
                                                        # ws.redeemerTxWitsHash
                                                    )
                                            _ -> perror
                                        )
                                  )
                            _ -> perror
                        )
                )
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @validation_machine/script_integrity.verify_script_integrity_witness_set@.
pverifyScriptIntegrityWitnessSet :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyScriptIntegrityWitnessSet = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSuccD] -> \_ ->
      plet (pasByteStr # workWitnessD) $ \workWitness ->
        pscriptIntegrityRawControlAndStage workWitness $ \_ control stage rest ->
          pverifyWitnessSetFrom pre workWitness claimedSuccD auxiliary control stage rest
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Stage 3: finalize (@script-integrity.ak:136-185@) ---------------------------

pverifyFinalizeFrom ::
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  NativeScriptsControl s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyFinalizeFrom pre workWitness claimedSucc auxiliary control stage rest =
  pfieldsN 2 rest $ \case
    [sihD, redHashD] -> \more ->
      pnoMore more $
        plet (pasByteStr # sihD) $ \scriptIntegrityHash ->
          plet (pasByteStr # redHashD) $ \redeemerTxWitsHash ->
            pisNoAux auxiliary
              #&& stage #== 3
              #&& plet
                (pencodeNativeScriptsControlV1 control)
                ( \encodedCtrl ->
                    workWitness #== pencodeScriptIntegrityFinalizeWitnessRaw # encodedCtrl # scriptIntegrityHash # redeemerTxWitsHash
                      #&& plet
                        (pexpectedScriptIntegrityHash redeemerTxWitsHash control.nscLanguageBitmap)
                        ( \expectedHash ->
                            pif
                              (scriptIntegrityHash #== expectedHash)
                              ( psuccessorIs
                                  pre
                                  claimedSucc
                                  phaseCek
                                  (pencodeCekInitialWitnessRaw # encodedCtrl # control.nscExecutionCount)
                              )
                              ( prejectedSuccessorIsExact
                                  # pre
                                  # claimedSucc
                                  # pconstant (Constr reasonScriptIntegrityHashMismatch [])
                              )
                        )
                )
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @validation_machine/script_integrity.verify_script_integrity_finalize@.
pverifyScriptIntegrityFinalize :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyScriptIntegrityFinalize = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSuccD] -> \_ ->
      plet (pasByteStr # workWitnessD) $ \workWitness ->
        pscriptIntegrityRawControlAndStage workWitness $ \_ control stage rest ->
          pverifyFinalizeFrom pre workWitness claimedSuccD auxiliary control stage rest
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Dispatcher (@script-integrity.ak:187-206@) ----------------------------------

{- | @validation_machine/script_integrity.verify_script_integrity@.
Decodes @work_witness_cbor@ and @NativeScriptsControlV1@ once and dispatches on
@stage@ in @0..3@ (returning @False@ for any other stage).
-}
pverifyScriptIntegrity :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyScriptIntegrity = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSuccD] -> \_ ->
      plet (pasByteStr # workWitnessD) $ \workWitness ->
        pscriptIntegrityRawControlAndStage workWitness $ \_ control stage rest ->
          pif
            (0 #<= stage #&& stage #<= 3)
            ( pcaseInt
                stage
                [ pverifyAuthFrom pre workWitness claimedSuccD auxiliary control stage
                , pverifyCompactFrom pre workWitness claimedSuccD auxiliary control stage
                , pverifyWitnessSetFrom pre workWitness claimedSuccD auxiliary control stage rest
                , pverifyFinalizeFrom pre workWitness claimedSuccD auxiliary control stage rest
                ]
            )
            (pconstant False)
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- One-step semantic entries (@one-step.ak:113-123, 147-189@) ------------------

-- | @validation_machine/one_step.verify_canonical_decode_one_step_v1@.
pverifyCanonicalDecodeOneStepV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyCanonicalDecodeOneStepV1 door pre evidence =
  pfieldsN 2 (pconstrFields evidence) $ \case
    [transition, auxiliary] -> \_ ->
      pconstrTag (pat 7 (pconstrFields pre)) #== pconstant phaseCanonicalDecode
        #&& pstructuralTransitionIsValid # pre # transition
        #&& pverifyCanonicalDecode door pre transition auxiliary
    _ -> \_ -> error "pfieldsN 2 binds two fields"

pverifyScriptIntegrityStageSemantics ::
  Term s (PData :--> PData :--> PData :--> PBool) ->
  Term s (PData :--> PData :--> PBool)
pverifyScriptIntegrityStageSemantics stageFn = plam $ \pre witness ->
  pconstrTag (pat 7 (pconstrFields pre)) #== pconstant phaseScriptIntegrity
    #&& pstructuralTransitionIsValid # pre # witness
    #&& pverifyScriptIntegrityStageSemanticsFast stageFn pre witness

-- | S5: preparation checked structure on the evidence that the winner
-- reopens. The winner also checks the phase in pcontinueWinningState.
pverifyScriptIntegrityStageSemanticsFast ::
  Term s (PData :--> PData :--> PData :--> PBool) ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyScriptIntegrityStageSemanticsFast stageFn pre witness =
  stageFn # pre # witness # pconstant (Constr auxNoAuxiliaryWitness [])

-- | @validation_machine/one_step.verify_script_integrity_authentication_semantics_v1@.
pverifyScriptIntegrityAuthenticationSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptIntegrityAuthenticationSemanticsV1 =
  phoistAcyclic $ pverifyScriptIntegrityStageSemantics pverifyScriptIntegrityAuthentication

-- | @validation_machine/one_step.verify_script_integrity_compact_semantics_v1@.
pverifyScriptIntegrityCompactSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptIntegrityCompactSemanticsV1 =
  phoistAcyclic $ pverifyScriptIntegrityStageSemantics pverifyScriptIntegrityCompact

-- | @validation_machine/one_step.verify_script_integrity_witness_set_semantics_v1@.
pverifyScriptIntegrityWitnessSetSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptIntegrityWitnessSetSemanticsV1 =
  phoistAcyclic $ pverifyScriptIntegrityStageSemantics pverifyScriptIntegrityWitnessSet

-- | @validation_machine/one_step.verify_script_integrity_finalize_semantics_v1@.
pverifyScriptIntegrityFinalizeSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptIntegrityFinalizeSemanticsV1 =
  phoistAcyclic $ pverifyScriptIntegrityStageSemantics pverifyScriptIntegrityFinalize
