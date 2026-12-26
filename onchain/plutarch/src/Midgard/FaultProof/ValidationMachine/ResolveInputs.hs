{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-machine @ResolveInputs@ live semantic verifiers: ports all live
semantic predicates of
@onchain/aiken/lib/midgard/validation-machine/resolve-inputs.ak@:

* 'pverifyResolveInputsInitialSemanticsV1' (@lines 464-505@);
* 'pverifyResolveInputsFinishSemanticsV1' (@lines 507-554@);
* 'pverifyResolveInputsMembershipBeginSemanticsV1' (@lines 556-610@);
* 'pverifyResolveInputsNonMembershipSemanticsV1' (@lines 654-683@);
* Shared rejection reason & auxiliary witness tags.

Unreachable monolith wrappers (@verify_resolve_inputs@,
@verify_resolve_inputs_membership_{step,finalize}_semantics_v1@) call unported
@ledger_output_proof_v1.{step_v1,fact_attach_v1,terminal_descriptor_v1}@ and
are not reached by any on-chain validator; split on-chain execution runs in
"Midgard.FaultProof.ValidationTrace.ResolveInputsValidators".

Optimization notes:

* 'pverifyResolveInputsInitialSemanticsV1',
  'pverifyResolveInputsFinishSemanticsV1', and
  'pverifyResolveInputsMembershipBeginSemanticsV1' reuse the pre-encoded 4-field
  envelope prefix @compact..context@ from 'pcontrolNoPendingIsBoundWithPrefix'
  so those 4 byte strings are never encoded twice.
* 'pverifyResolveInputsFinishSemanticsV1' emits the 20 constant empty
  @ScriptSources@ items (7..26) as a single hoisted byte-string constant
  ('emptyScriptSourcesMidBytes') without linking "WitnessScriptSources".
* MPF membership and non-membership use 'Midgard.Lib.Mpf.pwalk' (@Never@ /
  @Always@) with 'plibraryRoot' in a single pass.
-}
module Midgard.FaultProof.ValidationMachine.ResolveInputs (
  -- * Rejection reason & auxiliary witness tags
  reasonValidityIntervalExcludesBlockSlot,
  reasonInputNotFound,
  reasonInputSpentOutputNonCanonical,
  reasonResolvedReferenceScriptMalformed,
  reasonResolvedReferenceScriptNodeLimit,
  reasonResolvedReferenceScriptDepthLimit,
  reasonSpendInputSignerMissing,
  auxNoAuxiliaryWitness,
  auxScheduledLedgerMembershipWitness,
  auxScheduledLedgerNonMembershipWitness,
  auxLedgerOutputProofStepWitness,
  auxLedgerOutputProofFinalizeWitness,

  -- * Live semantic verifiers (@resolve-inputs.ak@)
  pverifyResolveInputsInitialSemanticsV1,
  pverifyResolveInputsFinishSemanticsV1,
  pverifyResolveInputsMembershipBeginSemanticsV1,
  pverifyResolveInputsNonMembershipSemanticsV1,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationMachine.ResolveInputsControl (
  ResolveInputsControlRaw (..),
  pcontrolNoPendingFromWitness,
  pcontrolNoPendingIsBoundWithPrefix,
  pencodePendingRaw,
 )
import Midgard.FaultProof.ValidationMachine.Shared (
  ValidationContext (..),
  emptyResolutionScheduleHash,
  pdecodeValidationContext,
  pdefiniteBytes,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  pvalidityIntervalContainsSlot,
  unsetReasonCoordinate,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  presolutionScheduleNodeHash,
  pserInt,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashWorkWitness,
  phaseResolveInputs,
  phaseScriptSources,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pconstrFields,
  pconstrOf,
  pinvert,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Proof.Control qualified as LopControl
import Midgard.Lib.Mpf (Collapse (Always, Never), pcombine, plibraryRoot, pnullHash, psuffix, pwalk)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (pverifyTxProofSourceV1)
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..), pdecodeMidgardTxInputCbor)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -------------------------------------------------------------------

reasonValidityIntervalExcludesBlockSlot
  , reasonInputNotFound
  , reasonInputSpentOutputNonCanonical
  , reasonResolvedReferenceScriptMalformed
  , reasonResolvedReferenceScriptNodeLimit
  , reasonResolvedReferenceScriptDepthLimit
  , reasonSpendInputSignerMissing ::
    Integer
reasonValidityIntervalExcludesBlockSlot = 17
reasonInputNotFound = 18
reasonInputSpentOutputNonCanonical = 19
reasonResolvedReferenceScriptMalformed = 20
reasonResolvedReferenceScriptNodeLimit = 21
reasonResolvedReferenceScriptDepthLimit = 22
reasonSpendInputSignerMissing = 23

auxNoAuxiliaryWitness
  , auxScheduledLedgerMembershipWitness
  , auxScheduledLedgerNonMembershipWitness
  , auxLedgerOutputProofStepWitness
  , auxLedgerOutputProofFinalizeWitness ::
    Integer
auxNoAuxiliaryWitness = 0
auxScheduledLedgerMembershipWitness = 5
auxScheduledLedgerNonMembershipWitness = 6
auxLedgerOutputProofStepWitness = 30
auxLedgerOutputProofFinalizeWitness = 31

-- | Exact CBOR encoding of items 7..26 of an initial 28-item @ScriptSources@ witness.
emptyScriptSourcesMidBytes :: ByteString
emptyScriptSourcesMidBytes =
  "\x80\x00\x00\x80\x00\x80\x00\x58\x20"
    <> emptyResolutionScheduleHash
    <> "\x00\x00\x80\x00\x00\x80\x00"
    <> "\x86\x00\x80\x00\x40\x40\x80"
    <> "\x00\x00"
    <> "\x83\x00\x40\x00"
    <> "\x8c\x20\x00\x40\x40\x00\x40\x00\x00\x00\x40\x00\x80"

catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

-- | Single-pass MPF membership (@mpf_proof_v1.has@).
pmpfHas :: Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pmpfHas = phoistAcyclic $ plam $ \root key val proof ->
  plet (pblake2b_256 # key) $ \path ->
    plet (pblake2b_256 # val) $ \valHash ->
      pwalk Never path (\odd q -> pcombine (psuffix path odd q) valHash) # pconstant False # 0 # proof
        #== plibraryRoot root

-- | Single-pass MPF non-membership (@mpf_proof_v1.does_not_have@).
pmpfDoesNotHave :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pmpfDoesNotHave = phoistAcyclic $ plam $ \root key proof ->
  plet (pblake2b_256 # key) $ \path ->
    pwalk Always path (\_ _ -> pnullHash) # pconstant False # 0 # proof
      #== plibraryRoot root

-- 1. verify_resolve_inputs_initial_semantics_v1 -------------------------------

-- | @resolve_inputs.verify_resolve_inputs_initial_semantics_v1@.
pverifyResolveInputsInitialSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyResolveInputsInitialSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD ->
  pcontrolNoPendingFromWitness (pasByteStr # pat 0 (pconstrFields witnessD)) $ \c ->
    pats [2, 5, 8] (pconstrFields preD) $ \case
      [txIdD, srcKindD, pcD] ->
        pverifyTxProofSourceV1
          (pconstrTag srcKindD)
          (pasByteStr # txIdD)
          c.rcrCompactCbor
          c.rcrWsCbor
          c.rcrLengthsCbor
          $ \view _ ->
            pdecodeValidationContext c.rcrContextCbor $ \vctx ->
              pcontrolNoPendingIsBoundWithPrefix preD witnessD c $ \prefix4 ->
                c.rcrCursor #== 0
                  #&& pif
                    (pvalidityIntervalContainsSlot view.body vctx.vcBlockSlot)
                    ( plet
                        ( catBS
                            [ pconstant "\x8a"
                            , prefix4
                            , pconstant "\x01\x58\x20"
                            , c.rcrRemSchedHash
                            , pserInt # c.rcrSignerCount
                            , pconstant "\x58\x20"
                            , c.rcrSignerFrontierComm
                            , pconstant "\x41\x00\x58\x20"
                            , c.rcrResSchedHash
                            ]
                        )
                        $ \nextCbor ->
                          pats [7, 9] (pconstrFields (pat 1 (pconstrFields witnessD))) $ \case
                            [postPhaseD, postWorkRootD] ->
                              pconstrTag postPhaseD #== pconstant phaseResolveInputs
                                #&& pasByteStr # postWorkRootD #== phashWorkWitness # pconstant phaseResolveInputs # (pasInt # pcD + 1) # nextCbor
                            _ -> perror
                    )
                    ( prejectedSuccessorIsExact
                        # preD
                        # pat 1 (pconstrFields witnessD)
                        # pconstant (PD.Constr reasonValidityIntervalExcludesBlockSlot [])
                    )
      _ -> perror

-- 2. verify_resolve_inputs_finish_semantics_v1 --------------------------------

-- | @resolve_inputs.verify_resolve_inputs_finish_semantics_v1@.
pverifyResolveInputsFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyResolveInputsFinishSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD ->
  pcontrolNoPendingFromWitness (pasByteStr # pat 0 (pconstrFields witnessD)) $ \c ->
    pcontrolNoPendingIsBoundWithPrefix preD witnessD c $ \prefix4 ->
      plet c.rcrCursor $ \cursor ->
        0 #< cursor
          #&& c.rcrRemSchedHash #== pconstant emptyResolutionScheduleHash
          #&& ( plet
                  ( catBS
                      [ pconstant "\x98\x1c"
                      , prefix4
                      , pserInt # (cursor - 1)
                      , pserInt # c.rcrSignerCount
                      , pconstant "\x58\x20"
                      , c.rcrSignerFrontierComm
                      , pconstant emptyScriptSourcesMidBytes
                      , pconstant "\x58\x20"
                      , c.rcrResSchedHash
                      ]
                  )
                  $ \nextCbor ->
                    pats [7, 9] (pconstrFields (pat 1 (pconstrFields witnessD))) $ \case
                      [postPhaseD, postWorkRootD] ->
                        pconstrTag postPhaseD #== pconstant phaseScriptSources
                          #&& pasByteStr # postWorkRootD
                            #== phashWorkWitness # pconstant phaseScriptSources # (pasInt # pat 8 (pconstrFields preD) + 1) # nextCbor
                      _ -> perror
              )

-- 3. verify_resolve_inputs_membership_begin_semantics_v1 ----------------------

-- | @resolve_inputs.verify_resolve_inputs_membership_begin_semantics_v1@.
pverifyResolveInputsMembershipBeginSemanticsV1 ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PBuiltinList PData
        :--> PData
        :--> PBool
    )
pverifyResolveInputsMembershipBeginSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD srcKind itemIdx key nextSched val proof signerProof ->
  pcontrolNoPendingFromWitness (pasByteStr # pat 0 (pconstrFields witnessD)) $ \c ->
    pmatch (pdecodeCommitment # val) $ \desc ->
      pdecodeMidgardTxInputCbor key $ \inp ->
        pcontrolNoPendingIsBoundWithPrefix preD witnessD c $ \prefix4 ->
          plet c.rcrCursor $ \cursor ->
            plet c.rcrRemSchedHash $ \remSched ->
              0 #< cursor
                #&& pinvert (remSched #== pconstant emptyResolutionScheduleHash)
                #&& signerProof #== pconstant (PD.Constr 0 [])
                #&& (srcKind #== 0 #|| srcKind #== 1)
                #&& presolutionScheduleNodeHash # srcKind # itemIdx # key # nextSched #== remSched
                #&& inp.inputOutputIndex #== desc.outputIndex
                #&& 0 #< desc.totalLength
                #&& pmpfHas # (pasByteStr # pat 6 (pconstrFields preD)) # key # val # proof
                #&& ( plet
                        ( pencodePendingRaw
                            srcKind
                            itemIdx
                            key
                            nextSched
                            val
                            (LopControl.pencodeInitialControl # desc.outputIndex # desc.totalLength # desc.itemCommitment)
                        )
                        $ \pendingCbor ->
                          plet
                            ( catBS
                                [ pconstant "\x8a"
                                , prefix4
                                , pserInt # cursor
                                , pconstant "\x58\x20"
                                , remSched
                                , pserInt # c.rcrSignerCount
                                , pconstant "\x58\x20"
                                , c.rcrSignerFrontierComm
                                , pdefiniteBytes # pendingCbor
                                , pconstant "\x58\x20"
                                , c.rcrResSchedHash
                                ]
                            )
                            $ \nextCbor ->
                              pats [7, 9] (pconstrFields (pat 1 (pconstrFields witnessD))) $ \case
                                [postPhaseD, postWorkRootD] ->
                                  pconstrTag postPhaseD #== pconstant phaseResolveInputs
                                    #&& pasByteStr # postWorkRootD
                                      #== phashWorkWitness # pconstant phaseResolveInputs # (pasInt # pat 8 (pconstrFields preD) + 1) # nextCbor
                                _ -> perror
                    )

-- 4. verify_resolve_inputs_non_membership_semantics_v1 ------------------------

-- | @resolve_inputs.verify_resolve_inputs_non_membership_semantics_v1@.
pverifyResolveInputsNonMembershipSemanticsV1 ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pverifyResolveInputsNonMembershipSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD srcKind itemIdx key nextSched proof ->
  pcontrolNoPendingFromWitness (pasByteStr # pat 0 (pconstrFields witnessD)) $ \c ->
    pcontrolNoPendingIsBoundWithPrefix preD witnessD c $ \_ ->
      plet c.rcrRemSchedHash $ \remSched ->
        0 #< c.rcrCursor
          #&& pinvert (remSched #== pconstant emptyResolutionScheduleHash)
          #&& presolutionScheduleNodeHash # srcKind # itemIdx # key # nextSched #== remSched
          #&& pmpfDoesNotHave # (pasByteStr # pat 6 (pconstrFields preD)) # key # proof
          #&& prejectedSuccessorIsExact
            # preD
            # pat 1 (pconstrFields witnessD)
            # pconstrOf reasonInputNotFound [pI srcKind, pconstant (PD.I unsetReasonCoordinate)]
