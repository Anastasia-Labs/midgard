{-# LANGUAGE DuplicateRecordFields #-}

{- | Port of the remaining public functions of
@onchain/aiken/lib/midgard/fraud-proofs/proof-thread-substrate-v1.ak@
(@midgard/fraud_proofs/proof_thread_substrate_v1@) beside
"Midgard.FaultProof.Substrate" (which holds the constants and
'psubjectIsCanonical'): subject openers, canonical CBOR subject encoding,
raw forced-leaf membership, event-key binding, event/step pre-state doors
(both inline and carried counted membership), typed rejection-reason binding,
and terminal contradiction polarity.

Agreement holds on values of the Aiken types. On ill-typed @Data@ outside those
types, functions read the fields they use by position; every caller passes
typed or previously authenticated validator inputs.
-}
module Midgard.FaultProof.Substrate.Proof (
  -- * Constants (including re-exports from "Midgard.FaultProof.Substrate")
  version,
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  sourceKindAccepted,
  sourceKindForced,
  psubjectIsCanonical,
  pcanonicalSubject,

  -- * Pre-state record
  EventPreState (..),
  peventPreStateData,

  -- * Subject opening & encoding
  popenAcceptedSubjectV1Of,
  popenAcceptedSubjectV1Data,
  popenForcedSubjectV1,
  popenForcedSubjectFromHeader,
  pwithForcedSubjectParts,
  popenSubjectV1,
  popenForcedLeafRawV1,
  pencodeVerdictSubjectV1,

  -- * Event-key binding & pre-state doors
  peventKeyMatchesSubjectV1,
  peventPreStateV1,
  psubjectEventPreRootV1,
  psubjectEventStepIndexV1,
  psubjectSelectedEventPreStateV1,

  -- * Rejection-reason accessors & terminal polarity
  prejectionReasonOfV1,
  pbindExactRejectionReasonV1,
  popenedRejectionReasonV1,
  pbindOpenedRejectionReasonV1,
  pterminalContradictionV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Common (phash28, transitionStepSchemaVersionV1)
import Midgard.FaultProof.Inclusion (pverifyCarriedCountedMembershipV1Of)
import Midgard.FaultProof.Substrate (
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  pcanonicalSubject,
  psubjectIsCanonical,
  version,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.LinkedList (pnodeKey)
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.NativeTx.Codec (pbytesHead)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (pverifyForcedTxProofSourceV1)
import Midgard.Lib.TransitionTrace (
  peventCount,
  eventToStepRootDomain,
  forcedTransactionsV1RootDomain,
  pcommitCountedRootHashOf,
  pmpfHas,
  pverifyIndexedTraceProof,
  pverifyRootMembershipWithBytesOf,
  transitionTraceRootDomain,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

-- | @source_kind_accepted@ and @source_kind_forced@.
sourceKindAccepted, sourceKindForced :: Integer
sourceKindAccepted = 0
sourceKindForced = 1

-- | @EventPreStateV1 { step_index, pre_root, post_root }@ as bound Plutarch terms.
data EventPreState s = EventPreState
  { stepIndex :: Term s PInteger
  , preRoot :: Term s PByteString
  , postRoot :: Term s PByteString
  }

-- | Encode an 'EventPreState' as Plutus @Data@ (@Constr 0 [I stepIndex, B preRoot, B postRoot]@).
peventPreStateData :: EventPreState s -> Term s PData
peventPreStateData st =
  pconstrOf 0 [pforgetData (pdata st.stepIndex), pforgetData (pdata st.preRoot), pforgetData (pdata st.postRoot)]

-- Internal helpers ------------------------------------------------------------

pemptyRoot :: Term s PByteString
pemptyRoot = phoistAcyclic $ pconstant emptyMerkleTreeRoot

{- | @forced_leaf_is_member_v1(header, raw_key, raw_value, phas_root, proof)@.
Reads @forced_transactions_root@ (field 3) and @forced_transaction_count@
(field 9) from @header@. Checks non-empty counted root under
'forcedTransactionsV1RootDomain' and @mpf.has@.
-}
pforcedLeafIsMemberV1 ::
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pforcedLeafIsMemberV1 header rawKey rawValue phasRoot proof =
  pats [3, 9] (pconstrFields header) $ \case
    [forcedRootD, countD] ->
      plet (pasInt # countD) $ \count ->
        0 #< count
          #&& plet (pasByteStr # forcedRootD)
            ( \forcedRoot ->
                pinvert (phasRoot #== pemptyRoot)
                  #&& pinvert (forcedRoot #== pemptyRoot)
                  #&& forcedRoot #== pcommitCountedRootHashOf forcedTransactionsV1RootDomain # phasRoot # count
                  #&& pguard (plengthBS # phasRoot #== 32) (pmpfHas # phasRoot # rawKey # rawValue # proof)
            )
    _ -> perror

{- | @phase == phase_for_event_key_v1(key)@. Both @EventKey@ and
@TransitionPhase@ assign constructor indices 0..3 in the same order:
Withdrawal (0), ForcedTransaction (1), L2Transaction (2), Deposit (3).
-}
pphaseMatchesEventKey :: Term s PData -> Term s PData -> Term s PBool
pphaseMatchesEventKey eventKey phase =
  pconstr eventKey $ \kTag _ ->
    pconstr phase $ \pTag _ -> pTag #== kTag

-- Subject opening & encoding --------------------------------------------------

pacceptedSubjectOf :: Term s PData -> Term s PData
pacceptedSubjectOf txIdD =
  pforgetData $
    pconstrBuiltin
      # 0
      # ( pconsBuiltin
            # pconstant (I version)
            # ( pconsBuiltin
                  # pconstant (I directionWrongfulAcceptance)
                  # ( pconsBuiltin
                        # pconstant (I sourceKindAccepted)
                        # (pconsBuiltin # txIdD # pconstant [B "", Constr 1 []])
                    )
              )
        )

{- | @open_accepted_subject_v1@ for a caller that already holds the bound
@txId@ and verified 'TxCompactView' (version 1). Enforces 32-byte @txId@ and
@validity_code == Some(0)@.
-}
popenAcceptedSubjectV1Of :: Term s PByteString -> TxCompactView s -> Term s PData
popenAcceptedSubjectV1Of txId view =
  pguard
    ( plengthBS # txId #== 32
        #&& pmatch view.validityCode (\case PJust c -> c #== 0; PNothing -> pconstant False)
    )
    (pacceptedSubjectOf (pforgetData (pdata txId)))

{- | @open_accepted_subject_v1(verified)@ taking a @VerifiedTxSourceView@
encoded as @Data@ (@Constr 0 [B tx_id, I version, Constr 0 [body, B wsh, Option Int]]@).
-}
popenAcceptedSubjectV1Data :: Term s (PData :--> PData)
popenAcceptedSubjectV1Data = phoistAcyclic $ plam $ \verified ->
  pats [0, 1, 2] (pconstrFields verified) $ \case
    [txIdD, verD, compactD] ->
      pguard
        ( pasInt # verD #== 1
            #&& plengthBS # (pasByteStr # txIdD) #== 32
            #&& pconstr (pat 2 (pconstrFields compactD)) (\tag fs -> tag #== 0 #&& pasInt # pat 0 fs #== 0)
        )
        (pacceptedSubjectOf txIdD)
    _ -> perror

{- | @open_forced_subject_v1(thread_name, header, membership)@: binds @header@
to @thread_name@, verifies the forced leaf's proof source and forced-root
membership, and passes the canonical @VerdictSubjectV1@ (as @Data@) and the
verified 'TxCompactView' to the continuation.
-}
popenForcedSubjectV1 ::
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  (Term s PData -> TxCompactView s -> Term s r) ->
  Term s r
popenForcedSubjectV1 threadName header membership k =
  pguard (phash28 header #== pnodeKey 4 threadName) $
    popenForcedSubjectFromHeader header membership k

-- | The caller has bound the header to the challenged block.
popenForcedSubjectFromHeader ::
  Term s PData ->
  Term s PData ->
  (Term s PData -> TxCompactView s -> Term s r) ->
  Term s r
popenForcedSubjectFromHeader header membership k =
  pwithForcedSubjectParts header membership $ \subject txId compact witnessSet lengths ->
    pverifyForcedTxProofSourceV1 txId compact witnessSet lengths $ \view _ -> k subject view

-- | Authenticate the leaf and select its verdict once. The caller must still
-- verify the three proof-source byte strings against the leaf's transaction id.
pwithForcedSubjectParts ::
  Term s PData ->
  Term s PData ->
  (Term s PData -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s r) ->
  Term s r
pwithForcedSubjectParts header membership k =
  pats [0, 1, 2, 3] (pconstrFields membership) $ \case
    [phasRootD, keyD, leafD, proofD] ->
      pats [0, 1, 2] (pconstrFields leafD) $ \case
        [txIdD, submittedSrcD, verdictD] ->
          pats [0, 1, 2] (pconstrFields submittedSrcD) $ \case
            [compactD, witnessSetD, lengthsD] ->
              plet (pserialiseData # keyD) $ \sourceKey ->
                pguard (pforcedLeafIsMemberV1 header sourceKey (pserialiseData # leafD) (pasByteStr # phasRootD) (pasList # proofD)) $
                  pconstr verdictD $ \vTag vFields ->
                    let subject dir reason =
                          pconstrOf
                            0
                            [ pconstant (I version)
                            , pconstant (I dir)
                            , pconstant (I sourceKindForced)
                            , txIdD
                            , pforgetData (pdata sourceKey)
                            , reason
                            ]
                     in plet
                          ( pcaseInt
                              vTag
                              [ subject directionWrongfulAcceptance (pconstant (Constr 1 []))
                              , subject directionWrongfulRejection (pconstrOf 0 [pat 0 vFields])
                              ]
                          )
                          $ \opened -> k opened (pasByteStr # txIdD) (pasByteStr # compactD) (pasByteStr # witnessSetD) (pasByteStr # lengthsD)
            _ -> perror
        _ -> perror
    _ -> perror

{- | @open_subject_v1(thread_name, source)@: dispatches @AcceptedSource@ (0) to
'popenAcceptedSubjectV1Data' and @ForcedSource@ (1) to 'popenForcedSubjectV1'.
-}
popenSubjectV1 :: Term s (PByteString :--> PData :--> PData)
popenSubjectV1 = phoistAcyclic $ plam $ \threadName source ->
  pconstr source $ \tag fields ->
    pcaseInt
      tag
      [ popenAcceptedSubjectV1Data # pat 1 fields
      , pnonEmpty fields $ \header afterHeader ->
          popenForcedSubjectV1 threadName header (pat 0 afterHeader) const
      ]

{- | @open_forced_leaf_raw_v1(header, raw_key, raw_value, phas_root, proof)@:
authenticates raw forced-leaf bytes against @header.forced_transactions_root@
and returns @raw_value@.
-}
popenForcedLeafRawV1 ::
  Term s (PData :--> PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PByteString)
popenForcedLeafRawV1 = phoistAcyclic $ plam $ \header rawKey rawValue phasRoot proof ->
  pguard (pforcedLeafIsMemberV1 header rawKey rawValue phasRoot proof) rawValue

{- | @encode_verdict_subject_v1(subject)@: single-pass canonicity check and
definite CBOR array encoding @[1, direction, source_kind, tx_id, source_key,
[] | [reason_data]]@. Fails on any non-canonical subject.
-}
pencodeVerdictSubjectV1 :: Term s (PData :--> PByteString)
pencodeVerdictSubjectV1 = phoistAcyclic $ plam $ \subject ->
  pfieldsN 6 (pconstrFields subject) $ \fields _ -> case fields of
    [versionD, dirD, kindD, txIdD, srcKeyD, reasonD] ->
      pguard (pasInt # versionD #== pconstant version) $
        plet (pasByteStr # txIdD) $ \txId ->
          pguard (plengthBS # txId #== 32) $
            plet (pasByteStr # srcKeyD) $ \srcKey ->
              pcaseInt
                (pasInt # kindD)
                [ -- source_kind_accepted (0)
                  pguard
                    (pasInt # dirD #== pconstant directionWrongfulAcceptance #&& srcKey #== mempty #&& pisNone # reasonD)
                    (pconstant "\x86\x01\x00\x00\x58\x20" <> txId <> pconstant "\x40\x80")
                , -- source_kind_forced (1)
                  plet (plengthBS # srcKey) $ \keyLen ->
                    pguard (0 #< keyLen) $
                      plet (pbytesHead # keyLen <> srcKey) $ \encKey ->
                        pcaseInt
                          (pasInt # dirD)
                          [ pguard
                              (pisNone # reasonD)
                              (pconstant "\x86\x01\x00\x01\x58\x20" <> txId <> (encKey <> pconstant "\x80"))
                          , pconstr reasonD $ \rTag rFields ->
                              pguard
                                (rTag #== 0)
                                ( pconstant "\x86\x01\x01\x01\x58\x20"
                                    <> txId
                                    <> (encKey <> (pconsByte # 0x81 # (pserialiseData # pat 0 rFields)))
                                )
                          ]
                ]
    _ -> perror

-- Event-key binding & pre-state doors -----------------------------------------

{- | @event_key_matches_subject_v1(key, subject)@: fails if @subject@ is not
canonical; otherwise binds @L2TransactionEventKey@ (2) to accepted subjects'
@transaction_id@ and @ForcedTransactionEventKey@ (1) to forced subjects'
@source_key@ (returns @False@ on withdrawal/deposit keys or mismatches).
-}
peventKeyMatchesSubjectV1 :: Term s (PData :--> PData :--> PBool)
peventKeyMatchesSubjectV1 = phoistAcyclic $ plam $ \key subject ->
  pguard (psubjectIsCanonical # subject) $
    pats [2, 3, 4] (pconstrFields subject) $ \case
      [kindD, txIdD, srcKeyD] ->
        pconstr key $ \kTag kFields ->
          pcaseInt
            kTag
            [ pconstant False
            , pasInt # kindD #== pconstant sourceKindForced #&& (pserialiseData # pat 0 kFields) #== pasByteStr # srcKeyD
            , pasInt # kindD #== pconstant sourceKindAccepted #&& pasByteStr # pat 0 kFields #== pasByteStr # txIdD
            , pconstant False
            ]
      _ -> perror

{- | @event_pre_state_v1(header, event_key, event_membership, step_membership)@:
authenticates both the transition-trace step and the event-to-step entry
against @header@, verifies cross-binding and phase agreement, and hands the
'EventPreState' to the continuation.
-}
peventPreStateV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (EventPreState s -> Term s r) ->
  Term s r
peventPreStateV1 header eventKey eventMembership stepMembership k =
  pats [6, 7, 8, 9, 10, 11] (pconstrFields header) $ \case
    [traceRootD, eventRootD, wd, fc, l2, dep] -> plet (peventCount wd fc l2 dep) $ \events ->
      pguard (pverifyIndexedTraceProof # stepMembership # (pasByteStr # traceRootD) # events) $
        pats [4, 5] (pconstrFields eventMembership) $ \case
          [evKeyD, evValD] ->
            pguard
              ( pverifyRootMembershipWithBytesOf eventToStepRootDomain
                  # eventMembership
                  # (pasByteStr # eventRootD)
                  # events
                  # (pserialiseData # evKeyD)
                  # (pserialiseData # evValD)
              )
              $ pats [1, 2, 3, 4, 5] (pconstrFields (pat 5 (pconstrFields stepMembership)))
              $ \case
                [stepIdxD, stepEvKey, stepPhase, preRootD, postRootD] ->
                  pnonEmpty (pconstrFields evValD) $ \evStepIdxD afterEvStepIdx ->
                    plet (pasInt # stepIdxD) $ \stepIndex ->
                      pguard
                        ( stepIndex #== pasInt # evStepIdxD
                            #&& evKeyD #== eventKey
                            #&& stepEvKey #== eventKey
                            #&& pconstr
                              eventKey
                              ( \kTag _ ->
                                  pconstr stepPhase (\spTag _ -> spTag #== kTag)
                                    #&& pconstr (pat 0 afterEvStepIdx) (\epTag _ -> epTag #== kTag)
                              )
                        )
                        $ k EventPreState {stepIndex, preRoot = pasByteStr # preRootD, postRoot = pasByteStr # postRootD}
                _ -> perror
          _ -> perror
    _ -> perror

{- | @subject_event_pre_root_v1(thread_name, subject, header, event_membership,
step_membership)@.
-}
psubjectEventPreRootV1 ::
  Term s (PByteString :--> PData :--> PData :--> PData :--> PData :--> PByteString)
psubjectEventPreRootV1 = phoistAcyclic $ plam $ \threadName subject header eventMembership stepMembership ->
  pguard (phash28 header #== pnodeKey 4 threadName) $
    plet (pat 4 (pconstrFields eventMembership)) $ \evKey ->
      pguard (peventKeyMatchesSubjectV1 # evKey # subject) $
        peventPreStateV1 header evKey eventMembership stepMembership (.preRoot)

{- | @subject_event_step_index_v1(header, subject, event_membership, redeemers)@:
physical event door authenticating the subject's @EventToStepValue@ via carried
counted membership and returning its bounded @step_index@.
-}
psubjectEventStepIndexV1 ::
  Env ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PInteger
psubjectEventStepIndexV1 env header subject eventMembership redeemers =
  pats [7, 8, 9, 10, 11] (pconstrFields header) $ \case
    [eventRootD, wd, fc, l2, dep] -> plet (peventCount wd fc l2 dep) $ \events ->
      pats [1, 2] (pconstrFields eventMembership) $ \case
        [keyD, valD] ->
          pnonEmpty (pconstrFields valD) $ \stepIdxD afterIdx ->
            plet (pasInt # stepIdxD) $ \stepIdx ->
              pguard
                ( peventKeyMatchesSubjectV1 # keyD # subject
                    #&& pverifyCarriedCountedMembershipV1Of
                      env
                      eventToStepRootDomain
                      eventMembership
                      (pasByteStr # eventRootD)
                      events
                      (pserialiseData # keyD)
                      (pserialiseData # valD)
                      redeemers
                    #&& pphaseMatchesEventKey keyD (pat 0 afterIdx)
                    #&& 0 #<= stepIdx
                    #&& stepIdx #< events
                )
                stepIdx
        _ -> perror
    _ -> perror

{- | @subject_selected_event_pre_state_v1(header, subject, selected_step_index,
step_membership, redeemers)@: physical transition door authenticating the
selected @TransitionStep@ via carried counted membership and handing its
'EventPreState' to the continuation.
-}
psubjectSelectedEventPreStateV1 ::
  Env ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (EventPreState s -> Term s r) ->
  Term s r
psubjectSelectedEventPreStateV1 env header subject selectedStepIndex stepMembership redeemers k =
  pats [6, 8, 9, 10, 11] (pconstrFields header) $ \case
    [traceRootD, wd, fc, l2, dep] -> plet (peventCount wd fc l2 dep) $ \events ->
      pats [1, 2] (pconstrFields stepMembership) $ \case
        [keyD, stepD] ->
          pats [0, 1, 2, 3, 4, 5] (pconstrFields stepD) $ \case
            [schemaVerD, stepIdxD, stepEvKey, stepPhase, preRootD, postRootD] ->
              plet (pasInt # stepIdxD) $ \stepIndex ->
                pguard
                  ( pverifyCarriedCountedMembershipV1Of
                      env
                      transitionTraceRootDomain
                      stepMembership
                      (pasByteStr # traceRootD)
                      events
                      (pserialiseData # keyD)
                      (pserialiseData # stepD)
                      redeemers
                      #&& plet (pasInt # keyD) (\kIdx -> selectedStepIndex #== kIdx #&& kIdx #== stepIndex)
                      #&& pasInt # schemaVerD #== pconstant transitionStepSchemaVersionV1
                      #&& peventKeyMatchesSubjectV1 # stepEvKey # subject
                      #&& pphaseMatchesEventKey stepEvKey stepPhase
                  )
                  $ k EventPreState {stepIndex, preRoot = pasByteStr # preRootD, postRoot = pasByteStr # postRootD}
            _ -> perror
        _ -> perror
    _ -> perror

-- Rejection-reason accessors & terminal polarity ------------------------------

{- | @rejection_reason_of_v1(subject)@: checks @subject_is_canonical_v1@ and
extracts the @Some(reason)@ payload; fails on non-canonical or @None@.
-}
prejectionReasonOfV1 :: Term s (PData :--> PData)
prejectionReasonOfV1 = phoistAcyclic $ plam $ \subject ->
  pcanonicalSubject subject $ \reasonOpt ->
    pconstr reasonOpt $ \tag fields -> pguard (tag #== 0) (pat 0 fields)

{- | @bind_exact_rejection_reason_v1(subject, expected)@: checks
'prejectionReasonOfV1' and requires exact @Data@ equality with @expected@
(equivalent to Aiken's @cbor.serialise(actual) == cbor.serialise(expected)@
since @serialiseData@ is injective on Plutus @Data@).
-}
pbindExactRejectionReasonV1 :: Term s (PData :--> PData :--> PData)
pbindExactRejectionReasonV1 = phoistAcyclic $ plam $ \subject expected ->
  plet (prejectionReasonOfV1 # subject) $ \actual ->
    pguard (actual #== expected) actual

{- | @opened_rejection_reason_v1(subject)@: extracts @Some(reason)@ from a
subject already constructed by an opener in the same validator run (skips
'psubjectIsCanonical').
-}
popenedRejectionReasonV1 :: Term s (PData :--> PData)
popenedRejectionReasonV1 = phoistAcyclic $ plam $ \subject ->
  pconstr (pat 5 (pconstrFields subject)) $ \tag fields -> pguard (tag #== 0) (pat 0 fields)

{- | @bind_opened_rejection_reason_v1(subject, expected)@: exact reason check
for a freshly opened subject.
-}
pbindOpenedRejectionReasonV1 :: Term s (PData :--> PData :--> PData)
pbindOpenedRejectionReasonV1 = phoistAcyclic $ plam $ \subject expected ->
  plet (popenedRejectionReasonV1 # subject) $ \actual ->
    pguard (actual #== expected) actual

{- | @terminal_contradiction_v1(subject, decisive_fault_holds)@: checks
@subject_is_canonical_v1@, then returns @decisive_fault_holds@ on wrongful
acceptance (direction 0) or its negation on wrongful rejection (direction 1,
whose @Some(_)@ reason is already guaranteed by 'psubjectIsCanonical').
-}
pterminalContradictionV1 :: Term s (PData :--> PBool :--> PBool)
pterminalContradictionV1 = phoistAcyclic $ plam $ \subject faultHolds ->
  pguard (psubjectIsCanonical # subject) $
    pif (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulAcceptance) faultHolds (pinvert faultHolds)
