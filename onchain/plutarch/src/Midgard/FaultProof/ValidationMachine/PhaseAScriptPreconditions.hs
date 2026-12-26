{- | Validation-machine @PhaseAScriptPreconditions@ phase verifiers (P091):
ports 100% of
@onchain/aiken/lib/midgard/validation-machine/phase-a-script-preconditions.ak@
(349/349 lines):

* 'pverifyPhaseAScriptPreconditions'
* 'pverifyPhaseAScriptPreconditionsFinalizeSemanticsV1'
* 'pverifyPhaseAScriptPreconditionsItemSemanticsV1'

Optimization notes:
* Field 3 (@required_observers@) is a fixed-stride §5.3 field (stride 30,
  28-byte payload under @58 1c@), so opening an observer item directly through
  'pmaterialisedFieldPreimage' with @observer_commitment@ avoids witness-set
  re-hashing and avoids linking the variable-width envelope walk and item-skip
  machinery (while guaranteeing item length 28 by construction).
* Finalization tests @script_integrity_hash == empty_script_integrity_hash@
  once and emits the @ResolveInputs@ handoff branch once.
* Post-state encoders after 'pphaseAScriptPreconditionsControlIsBound' skip
  redundant length checks already proven on the bound pre-state control.
-}
module Midgard.FaultProof.ValidationMachine.PhaseAScriptPreconditions (
  -- * Rejection reason tags (@rejection_reason_v1@)
  reasonScriptIntegrityHashMissing,
  reasonObserversForbiddenOnUntaggedNetwork,
  reasonObserverOrderInvalid,

  -- * Auxiliary witness tag (@validation_machine/machine_types@)
  auxTransactionFieldChunkWitness,

  -- * PhaseAScriptPreconditions verifiers (@validation_machine/phase_a_script_preconditions@ 100%)
  pverifyPhaseAScriptPreconditionsFinalizeSemanticsV1,
  pverifyPhaseAScriptPreconditionsItemSemanticsV1,
) where

import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.Shared (
  pdefiniteBytes,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxTxSizeDerivedCollectionItemCount,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  PhaseAScriptPreconditionsControl (..),
  pphaseAScriptPreconditionsControlFromWitness,
  pphaseAScriptPreconditionsControlIsBound,
  pserInt,
  pserInts,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashWorkWitness,
  phasePhaseAScriptPreconditions,
  phaseResolveInputs,
 )
import Midgard.Lib.Data (
  pats,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbytesAre)
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
 )
import Midgard.Lib.NativeTx.Compact.Source (pverifyTxProofSourceV1)
import Midgard.Lib.NativeTx.FieldAccess (
  maxTransactionAggregateFieldBytes,
  pdecodeArrayHeader,
 )
import Midgard.Lib.NativeTx.FieldAccess.Doors (
  Source (..),
  emptyFieldCommitment,
  pmaterialisedFieldPreimage,
 )
import Midgard.Lib.ScriptLanguageViews (emptyScriptIntegrityHash)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants -------------------------------------------------------------------

reasonScriptIntegrityHashMissing, reasonObserversForbiddenOnUntaggedNetwork, reasonObserverOrderInvalid :: Integer
reasonScriptIntegrityHashMissing = 14
reasonObserversForbiddenOnUntaggedNetwork = 15
reasonObserverOrderInvalid = 16

auxTransactionFieldChunkWitness :: Integer
auxTransactionFieldChunkWitness = 1

-- Fixed-stride field-3 opener (stride 30, payload 28 under 58 1c) -------------

popenObserverItemByCommitment ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
popenObserverItemByCommitment door txId expected itemIndexTerm carriage k =
  plet
    ( pmaterialisedFieldPreimage
        (Commitment txId expected)
        3
        carriage
        door.mfdReferenceInputs
        door.mfdCertificatePolicyId
    )
    $ \bytes ->
      plet (plengthBS # bytes) $ \total ->
        pguard (total #<= pconstant maxTransactionAggregateFieldBytes) $
          pdecodeArrayHeader bytes $ \headerLen countTerm ->
            plet countTerm $ \count ->
              pguard (headerLen + 30 * count #== total) $
                plet itemIndexTerm $ \idx ->
                  pguard (0 #<= idx #&& idx #< count) $
                    plet (headerLen + 30 * idx) $ \itemOffset ->
                      pguard (pbytesAre bytes itemOffset "\x58\x1c") $
                        k count (psliceBS # (itemOffset + 2) # 28 # bytes)

-- Shared finalize & item helpers ----------------------------------------------

pfinalizeStep ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  PhaseAScriptPreconditionsControl s ->
  NativeTxBodyCompact s ->
  Term s PBool ->
  Term s PInteger ->
  Term s PBool
pfinalizeStep pre prePc claimedSucc c body hasRedeemers obsCount =
  plet (body.scriptIntegrityHash #== pconstant emptyScriptIntegrityHash) $ \sihIsEmpty ->
    pif
      (sihIsEmpty #&& (c.pspcContainsNonNativeScript #== 1 #|| hasRedeemers))
      (prejectedSuccessorIsExact # pre # claimedSucc # pconstant (Constr reasonScriptIntegrityHashMissing []))
      ( pif
          (pinvert sihIsEmpty #&& 0 #< obsCount #&& body.networkId #== 255)
          (prejectedSuccessorIsExact # pre # claimedSucc # pconstant (Constr reasonObserversForbiddenOnUntaggedNetwork []))
          ( pats [7, 9] (pconstrFields claimedSucc) $ \case
              [postPhaseD, postWorkRootD] ->
                pconstrTag postPhaseD #== pconstant phaseResolveInputs
                  #&& ( pasByteStr # postWorkRootD
                          #== phashWorkWitness
                            # pconstant phaseResolveInputs
                            # (prePc + 1)
                            # ( plet pdefiniteBytes $ \db ->
                                  ( (pconstant "\x8a" <> db # c.pspcCompactCbor <> db # c.pspcWitnessSetCompactCbor)
                                      <> (db # c.pspcFieldPreimageLengthsCbor <> db # c.pspcContextCbor)
                                  )
                                    <> ( (pconstant "\x00\x58\x20" <> c.pspcResolutionScheduleHash)
                                           <> (pserInt # c.pspcSignerCount <> pconstant "\x58\x20" <> c.pspcSignerFrontierCommitment)
                                           <> (pconstant "\x41\x00\x58\x20" <> c.pspcResolutionScheduleHash)
                                       )
                              )
                      )
              _ -> perror
          )
      )

pobserverItemStep ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  PhaseAScriptPreconditionsControl s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
pobserverItemStep door pre txId prePc claimedSucc c observerComm fieldIndex itemIndex carriage =
  popenObserverItemByCommitment door txId observerComm c.pspcObserverSeen carriage $ \itemCount observerHash ->
    plet (pif (c.pspcObserverCount #== 0) itemCount c.pspcObserverCount) $ \activeCount ->
      0 #< activeCount
        #&& activeCount #<= pconstant maxTxSizeDerivedCollectionItemCount
        #&& fieldIndex #== 3
        #&& itemIndex #== c.pspcObserverSeen
        #&& itemCount #== activeCount
        #&& pif
          (0 #< c.pspcObserverSeen #&& pinvert (c.pspcPreviousObserver #< observerHash))
          ( prejectedSuccessorIsExact
              # pre
              # claimedSucc
              # pconstrOf reasonObserverOrderInvalid [pforgetData (pdata c.pspcObserverSeen)]
          )
          ( pats [7, 9] (pconstrFields claimedSucc) $ \case
              [postPhaseD, postWorkRootD] ->
                pconstrTag postPhaseD #== pconstant phasePhaseAScriptPreconditions
                  #&& ( pasByteStr # postWorkRootD
                          #== phashWorkWitness
                            # pconstant phasePhaseAScriptPreconditions
                            # (prePc + 1)
                            # ( plet pdefiniteBytes $ \db ->
                                  ( (pconstant "\x8b" <> db # c.pspcCompactCbor <> db # c.pspcWitnessSetCompactCbor)
                                      <> (db # c.pspcFieldPreimageLengthsCbor <> db # c.pspcContextCbor <> pconstant "\x58\x20" <> c.pspcResolutionScheduleHash)
                                  )
                                    <> ( (pserInt # c.pspcSignerCount <> pconstant "\x58\x20" <> c.pspcSignerFrontierCommitment)
                                           <> ( pif (c.pspcContainsNonNativeScript #== 1) (pconstant "\x01") (pconstant "\x00")
                                                  <> (db # observerHash <> pserInts [activeCount, c.pspcObserverSeen + 1])
                                              )
                                       )
                              )
                      )
              _ -> perror
          )

-- Public entrypoints (@phase-a-script-preconditions.ak:120-349@) --------------

-- | @validation_machine/phase_a_script_preconditions.verify_phase_a_script_preconditions_finalize_semantics_v1@.
pverifyPhaseAScriptPreconditionsFinalizeSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyPhaseAScriptPreconditionsFinalizeSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      pphaseAScriptPreconditionsControlFromWitness (pasByteStr # workWitnessD) $ \c ->
        pats [2, 5, 8] (pconstrFields pre) $ \case
          [preTxIdD, preSrcKindD, prePcD] ->
            pverifyTxProofSourceV1
              (pconstrTag preSrcKindD)
              (pasByteStr # preTxIdD)
              c.pspcCompactCbor
              c.pspcWitnessSetCompactCbor
              c.pspcFieldPreimageLengthsCbor
              $ \view ws ->
                plet view.body.requiredObserversHash $ \observerComm ->
                  plet (pinvert (ws.redeemerTxWitsHash #== pconstant emptyFieldCommitment)) $ \hasRedeemers ->
                    pphaseAScriptPreconditionsControlIsBound pre witness c observerComm
                      #&& ( observerComm #== pconstant emptyFieldCommitment
                              #|| (0 #< c.pspcObserverCount #&& c.pspcObserverSeen #== c.pspcObserverCount)
                          )
                      #&& pfinalizeStep pre (pasInt # prePcD) claimedSucc c view.body hasRedeemers c.pspcObserverCount
          _ -> perror
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @validation_machine/phase_a_script_preconditions.verify_phase_a_script_preconditions_item_semantics_v1@.
pverifyPhaseAScriptPreconditionsItemSemanticsV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
pverifyPhaseAScriptPreconditionsItemSemanticsV1 door pre witness fieldIndex itemIndex carriage =
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      pphaseAScriptPreconditionsControlFromWitness (pasByteStr # workWitnessD) $ \c ->
        pats [2, 5, 8] (pconstrFields pre) $ \case
          [preTxIdD, preSrcKindD, prePcD] ->
            plet (pasByteStr # preTxIdD) $ \txId ->
              pverifyTxProofSourceV1
                (pconstrTag preSrcKindD)
                txId
                c.pspcCompactCbor
                c.pspcWitnessSetCompactCbor
                c.pspcFieldPreimageLengthsCbor
                $ \view _ ->
                  plet view.body.requiredObserversHash $ \observerComm ->
                    pphaseAScriptPreconditionsControlIsBound pre witness c observerComm
                      #&& pinvert (observerComm #== pconstant emptyFieldCommitment)
                      #&& pinvert (0 #< c.pspcObserverCount #&& c.pspcObserverSeen #== c.pspcObserverCount)
                      #&& pobserverItemStep door pre txId (pasInt # prePcD) claimedSucc c observerComm fieldIndex itemIndex carriage
          _ -> perror
    _ -> \_ -> error "pfieldsN 2 binds two fields"
