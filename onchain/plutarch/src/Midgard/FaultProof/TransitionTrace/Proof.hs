{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Shared proof-checking, proof-carriage, final-yield delegation, and
timed-history helpers for the @fraud_proofs/transition_trace@ family (25
validators): ports of @proof.ak@, @proof-carriage.ak@, @final-yield.ak@,
@final-l1-event.ak@, and @timed-history.ak@.
-}
module Midgard.FaultProof.TransitionTrace.Proof (
  -- * Constants & envelope
  transitionTraceCategoryId,
  pvalidateTransitionHeaderEnvelope,

  -- * Ledger trie mutations & keys
  pledgerOutrefKey,
  papplyInsertWitness,
  papplyDeleteWitness,

  -- * Direct fault validators (proof.ak)
  pvalidateControlFaultProof,
  pvalidateSourceFaultProof,
  pvalidateWithdrawalFaultProof,
  pvalidateForcedFaultProof,
  pvalidateDuplicateFaultProof,

  -- * One-step binding & leaf decoders
  pvalidateDepositOneStepBinding,
  pvalidateL2OneStepBinding,
  pvalidateForcedValidOneStepBinding,
  pacceptedL2Leaf,
  pacceptedForcedLeaf,
  pvalidateForcedL1EventFault,

  -- * Proof carriage (proof-carriage.ak)
  pcarriageChunks,
  pcarriageRead,
  pcarriageFields,
  pverifyYieldCarriageEnvelope,
  pyieldStructuredCommitment,

  -- * Final-yield delegation (final-yield.ak)
  l2ScanRole,
  depositScanRole,
  l2ValueRole,
  depositValueRole,
  l2OpenRole,
  l2SummariesRole,
  l2AssemblyRole,
  depositAssemblyRole,
  l2ReplayRole,
  l2DeleteRole,
  l2OutputsRole,
  l2OutputStepRole,
  depositProjectionRole,
  depositReplayRole,
  depositSummariesRole,
  pinitialYieldState,
  pinitialYieldStateStructured,
  pupdateYieldState,
  pdispatchYield,
  pdispatchedYield,
  padvanceYield,
  poneStepWitness,
  poutputSkeleton,
  poutputBytes,

  -- * Final L1-event delegation (final-l1-event.ak) & timed history (timed-history.ak)
  l1EventYieldRole,
  forcedEventYieldRole,
  proleForL1Event,
  presolveL1EventProof,
  pdispatchL1Event,
  ptimedEventFault,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Env (Env (..))
import Midgard.FaultProof.Common (pverifyHash28)
import Midgard.FaultProof.StructuredDataCarriage (presolve)
import Midgard.Lib.Cbor.Deserialise (dataBound, envelopeBound, pdecode)
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  poutRefEq,
  poutput,
 )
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
  pisEmpty,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.EventHistory (pcapturePayloadWith, pcapturedAfterCoverage, peligible, pwithdrawalInfoMatches)
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.Mpf (
  Collapse (When),
  emptyMerkleTreeRoot,
  pcombine,
  plibraryRoot,
  pnullHash,
  psuffix,
  pwalk,
 )
import Midgard.Lib.Mpf.Proof qualified as MpfProof
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..), pverifyTxCompactCborV1)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Midgard.Lib.TransitionTrace (
  depositsRootDomain,
  eventToStepRootDomain,
  forcedTransactionsV1RootDomain,
  pdomainTag,
  pmpfHas,
  pverifyAdjacentTraceProof,
  pverifyIndexedTraceProof,
  pverifyRootMembershipWithBytesOf,
  transactionsV1RootDomain,
  transitionTraceRootDomain,
  withdrawalsRootDomain,
 )
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import PlutusTx.Builtins qualified as Builtins

-- Constants & envelope --------------------------------------------------------

-- | @transition_trace_fraud_category_id@ (@00000004@).
transitionTraceCategoryId :: ByteString
transitionTraceCategoryId = BS.pack [0x00, 0x00, 0x00, 0x04]

-- | Precomputed 21-byte counted-root domain prefix (@"MidgardRootCountV1" <> serialise(Constr domain [])@).
countedRootPrefix :: Integer -> ByteString
countedRootPrefix domain =
  "MidgardRootCountV1" <> Builtins.fromBuiltin (Builtins.serialiseData (Builtins.mkConstr domain []))

pemptyRoot :: Term s PByteString
pemptyRoot = phoistAcyclic $ pconstant emptyMerkleTreeRoot

{- | Failing single-walk MPF membership-by-value-hash (@isAbsent == False@) or
non-membership (@isAbsent == True@), sharing one 'pwalk' across source,
control, and timed-history checks without total-walk sentinel overhead.
-}
pverifyMpfPresenceHash ::
  Term s (PBool :--> PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyMpfPresenceHash = phoistAcyclic $ plam $ \isAbsent root key valHash proof ->
  plet (pif isAbsent (plibraryRoot root) root) $ \target ->
    plengthBS # target #== 32
      #&& pif isAbsent (pconstant True) (plengthBS # valHash #== 32)
      #&& plet (pblake2b_256 # key)
        ( \path ->
            ( pwalk
                (When isAbsent)
                path
                (\odd q -> pif isAbsent pnullHash (pcombine (psuffix path odd q) valHash))
                # pconstant False
                # 0
                # proof
            )
              #== target
        )

-- | Counted root membership taking precomputed domain prefix bytes (0 runtime prefix work).
pverifyRootMembershipPrefixed ::
  Term s (PData :--> PInteger :--> PByteString :--> PByteString :--> PInteger :--> PByteString :--> PByteString :--> PBool)
pverifyRootMembershipPrefixed = phoistAcyclic $ plam $ \witness expectedDomain prefix expectedRoot expectedCount keyBytes valueBytes ->
  pats [0, 1, 2, 3, 6] (pconstrFields witness) $ \case
    [domainData, rootData, phasRootData, countData, proofData] ->
      pdomainTag domainData #== expectedDomain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& 0 #< expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pinvert (phasRoot #== pemptyRoot)
                #&& pinvert (expectedRoot #== pemptyRoot)
                #&& expectedRoot #== pblake2b_256 # (prefix <> phasRoot <> (pserialiseData # pforgetData (pdata expectedCount)))
                #&& pguard (plengthBS # phasRoot #== 32) (pmpfHas # phasRoot # keyBytes # valueBytes # (pasList # proofData))
          )
    _ -> perror

-- | Counted root non-membership taking precomputed domain prefix bytes and failing 'pwalk'.
pverifyRootNonMembershipPrefixed ::
  Term s (PData :--> PInteger :--> PByteString :--> PByteString :--> PInteger :--> PByteString :--> PBool)
pverifyRootNonMembershipPrefixed = phoistAcyclic $ plam $ \witness expectedDomain prefix expectedRoot expectedCount keyBytes ->
  pats [0, 1, 2, 3, 5] (pconstrFields witness) $ \case
    [domainData, rootData, phasRootData, countData, proofData] ->
      pdomainTag domainData #== expectedDomain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pif
                (expectedCount #== 0)
                (phasRoot #== pemptyRoot #&& expectedRoot #== pemptyRoot)
                ( 0 #< expectedCount
                    #&& pinvert (phasRoot #== pemptyRoot)
                    #&& pinvert (expectedRoot #== pemptyRoot)
                    #&& expectedRoot #== pblake2b_256 # (prefix <> phasRoot <> (pserialiseData # pforgetData (pdata expectedCount)))
                )
                #&& pverifyMpfPresenceHash # pconstant True # phasRoot # keyBytes # mempty # (pasList # proofData)
          )
    _ -> perror

-- | Counted root count proof taking precomputed domain prefix bytes.
pverifyRootCountProofPrefixed ::
  Term s (PData :--> PInteger :--> PByteString :--> PByteString :--> PInteger :--> PBool)
pverifyRootCountProofPrefixed = phoistAcyclic $ plam $ \proof expectedDomain prefix expectedRoot expectedCount ->
  pats [0, 1, 2, 3] (pconstrFields proof) $ \case
    [domainData, rootData, phasRootData, countData] ->
      pdomainTag domainData #== expectedDomain
        #&& pasByteStr # rootData #== expectedRoot
        #&& pasInt # countData #== expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pif
                (expectedCount #== 0)
                (phasRoot #== pemptyRoot #&& expectedRoot #== pemptyRoot)
                ( 0 #< expectedCount
                    #&& pinvert (phasRoot #== pemptyRoot)
                    #&& pinvert (expectedRoot #== pemptyRoot)
                    #&& expectedRoot #== pblake2b_256 # (prefix <> phasRoot <> (pserialiseData # pforgetData (pdata expectedCount)))
                )
          )
    _ -> perror

-- | @validate_transition_header_envelope(challenged_header_hash, header, asset_name)@.
pvalidateTransitionHeaderEnvelope ::
  Term s (PByteString :--> PData :--> PByteString :--> PBool)
pvalidateTransitionHeaderEnvelope = phoistAcyclic $ plam $ \headerHash headerData assetName ->
  pverifyHash28 headerData headerHash
    #&& assetName #== (pconstant transitionTraceCategoryId <> headerHash)

-- Phase & counted root helpers ------------------------------------------------

-- | @phase_for_step_index(header, step_index)@ returning the @TransitionPhase@ tag (0..3).
pphaseForStepIndex :: Term s (PData :--> PInteger :--> PInteger)
pphaseForStepIndex = phoistAcyclic $ plam $ \headerD stepIdx ->
  pats [9, 10, 11, 12, 13, 14] (pconstrFields headerD) $ \case
    [wdD, fD, l2D, depD, totD, stepCntD] ->
      plet (pasInt # wdD) $ \wd ->
        plet (pasInt # fD) $ \fc ->
          plet (pasInt # l2D) $ \l2 ->
            plet (pasInt # depD) $ \dep ->
              plet (pasInt # totD) $ \tot ->
                pguard
                  ( 0 #<= wd
                      #&& 0 #<= fc
                      #&& 0 #<= l2
                      #&& 0 #<= dep
                      #&& 0 #<= tot
                      #&& 0 #<= pasInt # stepCntD
                      #&& 0 #<= stepIdx
                      #&& stepIdx #< tot
                  )
                  $ plet (wd + fc)
                  $ \forcedEnd ->
                    plet (forcedEnd + l2) $ \l2End ->
                      pif
                        (stepIdx #< wd)
                        0
                        ( pif
                            (stepIdx #< forcedEnd)
                            1
                            ( pif
                                (stepIdx #< l2End)
                                2
                                (pguard (stepIdx #< l2End + dep) 3)
                            )
                        )
    _ -> perror

-- | @event_key_phase(event_key)@: constructor tag of @EventKey@ equals @TransitionPhase@ tag (0..3).
peventKeyPhase :: Term s PData -> Term s PInteger
peventKeyPhase ekD =
  pconstr ekD $ \tag _ -> pguard (0 #<= tag #&& tag #<= 3) tag

pphaseTag :: Term s PData -> Term s PInteger
pphaseTag phaseD = pconstr phaseD $ \tag _ -> tag

pverifyEventToStepMembership :: Term s (PData :--> PData :--> PBool)
pverifyEventToStepMembership = phoistAcyclic $ plam $ \headerD membershipD ->
  pats [7, 13] (pconstrFields headerD) $ \case
    [rootD, countD] ->
      pats [4, 5] (pconstrFields membershipD) $ \case
        [keyD, valD] ->
          pverifyRootMembershipWithBytesOf eventToStepRootDomain
            # membershipD
            # (pasByteStr # rootD)
            # (pasInt # countD)
            # (pserialiseData # keyD)
            # (pserialiseData # valD)
        _ -> perror
    _ -> perror

pverifyEventToStepNonMembership :: Term s (PData :--> PData :--> PBool)
pverifyEventToStepNonMembership = phoistAcyclic $ plam $ \headerD nonMemD ->
  pats [7, 13] (pconstrFields headerD) $ \case
    [rootD, countD] ->
      pverifyRootNonMembershipPrefixed
        # nonMemD
        # pconstant eventToStepRootDomain
        # pconstant (countedRootPrefix eventToStepRootDomain)
        # (pasByteStr # rootD)
        # (pasInt # countD)
        # (pserialiseData # pat 4 (pconstrFields nonMemD))
    _ -> perror

pverifyTraceBindingToEventToStep :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyTraceBindingToEventToStep = phoistAcyclic $ plam $ \headerD traceProofD eventToStepD ->
  pats [6, 14] (pconstrFields headerD) $ \case
    [traceRootD, stepCntD] ->
      pverifyIndexedTraceProof # traceProofD # (pasByteStr # traceRootD) # (pasInt # stepCntD)
        #&& pverifyEventToStepMembership # headerD # eventToStepD
        #&& pats
          [1, 2, 3]
          (pconstrFields (pat 5 (pconstrFields traceProofD)))
          ( \case
              [tStepIdxD, tEventKeyD, tPhaseD] ->
                pats [4, 5] (pconstrFields eventToStepD) $ \case
                  [eKeyD, eValD] ->
                    pats [0, 1] (pconstrFields eValD) $ \case
                      [eStepIdxD, ePhaseD] ->
                        eKeyD #== tEventKeyD
                          #&& pasInt # eStepIdxD #== pasInt # tStepIdxD
                          #&& pphaseTag ePhaseD #== pphaseTag tPhaseD
                      _ -> perror
                  _ -> perror
              _ -> perror
          )
    _ -> perror

-- Ledger trie mutations & keys ------------------------------------------------

-- | @ledger_outref_key(outref)@: @encode_midgard_tx_input(outref.tx_id, outref.output_index)@.
pledgerOutrefKey :: Term s PData -> Term s PByteString
pledgerOutrefKey outRefD =
  pfieldsN 2 (pconstrFields outRefD) $ \case
    [txIdD, idxD] -> \_ -> pencodeMidgardTxInput (pasByteStr # txIdD) (pasInt # idxD)
    _ -> \_ -> perror

-- | @insert_root(root, key, value, proof)@.
pinsertRoot :: Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PByteString)
pinsertRoot = phoistAcyclic $ plam $ \root key val proof ->
  pmatch (MpfProof.pinsertRootPairedFold # plibraryRoot root # key # val # proof) $ \case
    PJust nextRoot -> nextRoot
    PNothing -> perror

-- | @delete_root(root, key, value, proof, opening)@.
pdeleteRoot ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PByteString :--> PByteString)
pdeleteRoot = phoistAcyclic $ plam $ \root key val proof opening ->
  pmatch (MpfProof.pdeleteRootPairedFold # plibraryRoot root # key # val # proof # opening) $ \case
    PJust nextRoot -> MpfProof.pcommittedRoot # nextRoot
    PNothing -> perror

-- | @apply_insert_witness(root, witness)@.
papplyInsertWitness :: Term s PByteString -> Term s PData -> Term s PByteString
papplyInsertWitness root witnessD =
  pfieldsN 3 (pconstrFields witnessD) $ \case
    [keyD, valD, proofD] -> \_ ->
      pinsertRoot # root # (pasByteStr # keyD) # (pasByteStr # valD) # (pasList # proofD)
    _ -> \_ -> perror

-- | @apply_delete_witness(root, witness)@.
papplyDeleteWitness :: Term s PByteString -> Term s PData -> Term s PByteString
papplyDeleteWitness root witnessD =
  pfieldsN 4 (pconstrFields witnessD) $ \case
    [keyD, valD, openingD, proofD] -> \_ ->
      pdeleteRoot # root # (pasByteStr # keyD) # (pasByteStr # valD) # (pasList # proofD) # (pasByteStr # openingD)
    _ -> \_ -> perror

-- Source membership / non-membership (Tag 3) ----------------------------------

pverifyKeyOpening ::
  Term s (PByteString :--> PByteString :--> PInteger :--> PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyKeyOpening = phoistAcyclic $ plam $ \prefix root count phasRoot key valHash proof ->
  0 #< count
    #&& root #== pblake2b_256 # (prefix <> phasRoot <> (pserialiseData # pforgetData (pdata count)))
    #&& pverifyMpfPresenceHash # pconstant False # phasRoot # key # valHash # proof

pverifySourceKeyOpening :: Term s (PData :--> PData :--> PBool)
pverifySourceKeyOpening = phoistAcyclic $ plam $ \headerD skD ->
  pconstr skD $ \tag fs ->
    pfieldsN 4 fs $ \case
      [idD, vhD, phasD, proofD] -> \_ ->
        plet
          ( plam $ \prefix rD cD keyBytes ->
              pverifyKeyOpening
                # prefix
                # (pasByteStr # rD)
                # (pasInt # cD)
                # (pasByteStr # phasD)
                # keyBytes
                # (pasByteStr # vhD)
                # (pasList # proofD)
          )
          $ \check ->
            pcaseInt
              tag
              [ -- 0: WithdrawalKeyOpening
                pats [2, 9] (pconstrFields headerD) $ \case
                  [rD, cD] -> check # pconstant (countedRootPrefix withdrawalsRootDomain) # rD # cD # (pserialiseData # idD)
                  _ -> perror
              , -- 1: ForcedKeyOpening
                pats [3, 10] (pconstrFields headerD) $ \case
                  [rD, cD] -> check # pconstant (countedRootPrefix forcedTransactionsV1RootDomain) # rD # cD # (pserialiseData # idD)
                  _ -> perror
              , -- 2: L2KeyOpening
                pats [4, 11] (pconstrFields headerD) $ \case
                  [rD, cD] -> check # pconstant (countedRootPrefix transactionsV1RootDomain) # rD # cD # (pasByteStr # idD)
                  _ -> perror
              , -- 3: DepositKeyOpening
                pats [5, 12] (pconstrFields headerD) $ \case
                  [rD, cD] -> check # pconstant (countedRootPrefix depositsRootDomain) # rD # cD # (pserialiseData # idD)
                  _ -> perror
              ]
      _ -> \_ -> perror

peventKeyFromSourceKeyOpening :: Term s PData -> Term s PData
peventKeyFromSourceKeyOpening skD =
  pconstr skD $ \tag fs ->
    pguard (0 #<= tag #&& tag #<= 3) (pforgetData (pconstrBuiltin # tag # (pconsBuiltin # pat 0 fs # pcon PNil)))

pverifySourceNonMembership :: Term s (PData :--> PData :--> PBool)
pverifySourceNonMembership = phoistAcyclic $ plam $ \headerD snmD ->
  pconstr snmD $ \tag fs ->
    plet (pat 0 fs) $ \nmD ->
      plet (pat 4 (pconstrFields nmD)) $ \keyD ->
        plet
          ( plam $ \dom prefix rD cD keyBytes ->
              pverifyRootNonMembershipPrefixed # nmD # dom # prefix # (pasByteStr # rD) # (pasInt # cD) # keyBytes
          )
          $ \check ->
            pcaseInt
              tag
              [ -- 0: WithdrawalSourceNonMembership
                pats [2, 9] (pconstrFields headerD) $ \case
                  [rD, cD] -> check # pconstant withdrawalsRootDomain # pconstant (countedRootPrefix withdrawalsRootDomain) # rD # cD # (pserialiseData # keyD)
                  _ -> perror
              , -- 1: ForcedTransactionSourceNonMembership
                pats [3, 10] (pconstrFields headerD) $ \case
                  [rD, cD] -> check # pconstant forcedTransactionsV1RootDomain # pconstant (countedRootPrefix forcedTransactionsV1RootDomain) # rD # cD # (pserialiseData # keyD)
                  _ -> perror
              , -- 2: L2TransactionSourceNonMembership
                pats [4, 11] (pconstrFields headerD) $ \case
                  [rD, cD] -> check # pconstant transactionsV1RootDomain # pconstant (countedRootPrefix transactionsV1RootDomain) # rD # cD # (pasByteStr # keyD)
                  _ -> perror
              , -- 3: DepositSourceNonMembership
                pats [5, 12] (pconstrFields headerD) $ \case
                  [rD, cD] -> check # pconstant depositsRootDomain # pconstant (countedRootPrefix depositsRootDomain) # rD # cD # (pserialiseData # keyD)
                  _ -> perror
              ]

peventKeyFromSourceNonMembership :: Term s PData -> Term s PData
peventKeyFromSourceNonMembership snmD =
  pconstr snmD $ \tag fs ->
    pguard (0 #<= tag #&& tag #<= 3) (pforgetData (pconstrBuiltin # tag # (pconsBuiltin # pat 4 (pconstrFields (pat 0 fs)) # pcon PNil)))

-- Direct fault validators (proof.ak) ------------------------------------------

-- | @validate_control_fault_proof(proof, asset_name)@.
pvalidateControlFaultProof :: Term s PData -> Term s PByteString -> Term s PBool
pvalidateControlFaultProof proofD assetName =
  pfieldsN 3 (pconstrFields proofD) $ \case
    [hashD, headerD, faultD] -> \_ ->
      pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # assetName
        #&& pconstr
          faultD
          ( \fTag fFs ->
              pif
                (fTag #== 0)
                -- TraceBoundaryFault { side, trace_proof }
                ( pfieldsN 2 fFs $ \case
                    [sideD, tpD] -> \_ ->
                      pats [0, 1, 6, 14, 22] (pconstrFields headerD) $ \case
                        [prevUtxosD, utxosD, traceRootD, stepCntD, totalFeesD] ->
                          plet (pasInt # stepCntD) $ \stepCnt ->
                            pguard (0 #< stepCnt #&& pverifyIndexedTraceProof # tpD # (pasByteStr # traceRootD) # stepCnt) $
                              pats [4, 5] (pconstrFields tpD) $ \case
                                [keyD, valD] ->
                                  pconstr sideD $ \sTag _ ->
                                    pcaseInt
                                      sTag
                                      [ -- 0: TraceStart
                                        pats [4, 6] (pconstrFields valD) $ \case
                                          [preRootD, preFeeD] ->
                                            pasInt # keyD #== 0
                                              #&& (pinvert (pasByteStr # preRootD #== pasByteStr # prevUtxosD) #|| pasInt # preFeeD #/= 0)
                                          _ -> perror
                                      , -- 1: TraceEnd
                                        pats [5, 7] (pconstrFields valD) $ \case
                                          [postRootD, postFeeD] ->
                                            pasInt # keyD #== stepCnt - 1
                                              #&& (pinvert (pasByteStr # postRootD #== pasByteStr # utxosD) #|| pasInt # postFeeD #/= pasInt # totalFeesD)
                                          _ -> perror
                                      ]
                                _ -> perror
                        _ -> perror
                    _ -> \_ -> perror
                )
                $ pif
                  (fTag #== 1)
                  -- TraceLinkFault { adjacent }
                  ( plet (pat 0 fFs) $ \adjD ->
                      pats [6, 14] (pconstrFields headerD) $ \case
                        [traceRootD, stepCntD] ->
                          pverifyAdjacentTraceProof # adjD # (pasByteStr # traceRootD) # (pasInt # stepCntD)
                            #&& pfieldsN
                              2
                              (pconstrFields adjD)
                              ( \case
                                  [lowD, upD] -> \_ ->
                                    pats [5, 7] (pconstrFields (pat 5 (pconstrFields lowD))) $ \case
                                      [lPostRootD, lPostFeeD] ->
                                        pats [4, 6] (pconstrFields (pat 5 (pconstrFields upD))) $ \case
                                          [uPreRootD, uPreFeeD] ->
                                            pinvert (pasByteStr # lPostRootD #== pasByteStr # uPreRootD)
                                              #|| pasInt # lPostFeeD #/= pasInt # uPreFeeD
                                          _ -> perror
                                      _ -> perror
                                  _ -> \_ -> perror
                              )
                        _ -> perror
                  )
                $ pif
                  (fTag #== 2)
                  -- EventToStepMismatch { trace_proof, event_to_step }
                  ( pfieldsN 2 fFs $ \case
                      [tpD, e2sD] -> \_ ->
                        pats [6, 14] (pconstrFields headerD) $ \case
                          [traceRootD, stepCntD] ->
                            pguard (pverifyIndexedTraceProof # tpD # (pasByteStr # traceRootD) # (pasInt # stepCntD)) $
                              pats [1, 2, 3] (pconstrFields (pat 5 (pconstrFields tpD))) $ \case
                                [tStepIdxD, tEventKeyD, tPhaseD] ->
                                  pconstr e2sD $ \eTag eFs ->
                                    pcaseInt
                                      eTag
                                      [ -- 0: EventToStepMembership { membership }
                                        plet (pat 0 eFs) $ \memD ->
                                          pguard (pverifyEventToStepMembership # headerD # memD) $
                                            pats [4, 5] (pconstrFields memD) $ \case
                                              [mKeyD, mValD] ->
                                                pats [0, 1] (pconstrFields mValD) $ \case
                                                  [mStepIdxD, mPhaseD] ->
                                                    plet (pasInt # tStepIdxD) $ \tStepIdx ->
                                                      plet (pphaseTag tPhaseD) $ \tPhase ->
                                                        mKeyD #== tEventKeyD
                                                          #&& ( pasInt # mStepIdxD #/= tStepIdx
                                                                  #|| pphaseTag mPhaseD #/= tPhase
                                                                  #|| tPhase #/= pphaseForStepIndex # headerD # tStepIdx
                                                                  #|| peventKeyPhase tEventKeyD #/= tPhase
                                                              )
                                                  _ -> perror
                                              _ -> perror
                                      , -- 1: EventToStepNonMembership { non_membership }
                                        plet (pat 0 eFs) $ \nmD ->
                                          pverifyEventToStepNonMembership # headerD # nmD
                                            #&& pat 4 (pconstrFields nmD) #== tEventKeyD
                                      ]
                                _ -> perror
                          _ -> perror
                      _ -> \_ -> perror
                  )
                $ pif
                  (fTag #== 8)
                  -- CountFault { witness }
                  ( pconstr (pat 0 fFs) $ \wTag wFs ->
                      pcaseInt
                        wTag
                        [ -- 0: HeaderTotalCountMismatch
                          pats [9, 10, 11, 12, 13] (pconstrFields headerD) $ \case
                            [wdD, fcD, l2D, depD, totD] ->
                              pasInt # totD #/= (pasInt # wdD + pasInt # fcD + pasInt # l2D + pasInt # depD)
                            _ -> perror
                        , -- 1: HeaderTransitionStepCountMismatch
                          pats [13, 14] (pconstrFields headerD) $ \case
                            [totD, stepD] -> pasInt # stepD #/= pasInt # totD
                            _ -> perror
                        , -- 2: SourceRootCountMismatch { proof }
                          plet (pat 0 wFs) $ \rcpD ->
                            pats [0, 3] (pconstrFields rcpD) $ \case
                              [domD, cntD] ->
                                plet (pdomainTag domD) $ \dom ->
                                  plet (pasInt # cntD) $ \pCnt ->
                                    plet
                                      ( plam $ \prefix rD cD ->
                                          pverifyRootCountProofPrefixed # rcpD # dom # prefix # (pasByteStr # rD) # pCnt #&& pCnt #/= pasInt # cD
                                      )
                                      $ \checkCnt ->
                                        pif
                                          (0 #<= dom #&& dom #<= 3)
                                          ( pcaseInt
                                              dom
                                              [ pats [2, 9] (pconstrFields headerD) $ \case
                                                  [rD, cD] -> checkCnt # pconstant (countedRootPrefix withdrawalsRootDomain) # rD # cD
                                                  _ -> perror
                                              , pats [3, 10] (pconstrFields headerD) $ \case
                                                  [rD, cD] -> checkCnt # pconstant (countedRootPrefix forcedTransactionsV1RootDomain) # rD # cD
                                                  _ -> perror
                                              , pats [4, 11] (pconstrFields headerD) $ \case
                                                  [rD, cD] -> checkCnt # pconstant (countedRootPrefix transactionsV1RootDomain) # rD # cD
                                                  _ -> perror
                                              , pats [5, 12] (pconstrFields headerD) $ \case
                                                  [rD, cD] -> checkCnt # pconstant (countedRootPrefix depositsRootDomain) # rD # cD
                                                  _ -> perror
                                              ]
                                          )
                                          (pconstant False)
                              _ -> perror
                        , -- 3: EventToStepRootCountMismatch { proof }
                          plet (pat 0 wFs) $ \rcpD ->
                            plet (pasInt # pat 3 (pconstrFields rcpD)) $ \pCnt ->
                              pats [7, 13] (pconstrFields headerD) $ \case
                                [rD, cD] ->
                                  pverifyRootCountProofPrefixed
                                    # rcpD
                                    # pconstant eventToStepRootDomain
                                    # pconstant (countedRootPrefix eventToStepRootDomain)
                                    # (pasByteStr # rD)
                                    # pCnt
                                    #&& pCnt #/= pasInt # cD
                                _ -> perror
                        , -- 4: TransitionTraceRootCountMismatch { proof }
                          plet (pat 0 wFs) $ \rcpD ->
                            plet (pasInt # pat 3 (pconstrFields rcpD)) $ \pCnt ->
                              pats [6, 14] (pconstrFields headerD) $ \case
                                [rD, cD] ->
                                  pverifyRootCountProofPrefixed
                                    # rcpD
                                    # pconstant transitionTraceRootDomain
                                    # pconstant (countedRootPrefix transitionTraceRootDomain)
                                    # (pasByteStr # rD)
                                    # pCnt
                                    #&& pCnt #/= pasInt # cD
                                _ -> perror
                        ]
                  )
                $ pconstant False
          )
    _ -> \_ -> perror

-- | @validate_source_fault_proof(proof, asset_name)@.
pvalidateSourceFaultProof :: Term s PData -> Term s PByteString -> Term s PBool
pvalidateSourceFaultProof proofD assetName =
  pfieldsN 3 (pconstrFields proofD) $ \case
    [hashD, headerD, faultD] -> \_ ->
      pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # assetName
        #&& pconstr
          faultD
          ( \fTag fFs ->
              fTag #== 3
                #&& pconstr
                  (pat 0 fFs)
                  ( \wTag wFs ->
                      pcaseInt
                        wTag
                        [ -- 0: MappedEventMissingFromSource { trace_proof, event_to_step, source_non_membership }
                          pfieldsN 3 wFs $ \case
                            [tpD, e2sD, snmD] -> \_ ->
                              pverifyTraceBindingToEventToStep # headerD # tpD # e2sD
                                #&& pverifySourceNonMembership # headerD # snmD
                                #&& peventKeyFromSourceNonMembership snmD #== pat 2 (pconstrFields (pat 5 (pconstrFields tpD)))
                            _ -> \_ -> perror
                        , -- 1: SourceEventMissingTrace { source_membership, event_to_step_non_membership }
                          pfieldsN 2 wFs $ \case
                            [smD, e2sNmD] -> \_ ->
                              plet (peventKeyFromSourceKeyOpening smD) $ \evKey ->
                                pverifySourceKeyOpening # headerD # smD
                                  #&& pverifyEventToStepNonMembership # headerD # e2sNmD
                                  #&& pat 4 (pconstrFields e2sNmD) #== evKey
                            _ -> \_ -> perror
                        , -- 2: SourcePhaseMismatch { trace_proof, source_membership }
                          pfieldsN 2 wFs $ \case
                            [tpD, smD] -> \_ ->
                              pats [6, 14] (pconstrFields headerD) $ \case
                                [traceRootD, stepCntD] ->
                                  plet (peventKeyFromSourceKeyOpening smD) $ \evKey ->
                                    pverifyIndexedTraceProof # tpD # (pasByteStr # traceRootD) # (pasInt # stepCntD)
                                      #&& pverifySourceKeyOpening # headerD # smD
                                      #&& pats
                                        [2, 3]
                                        (pconstrFields (pat 5 (pconstrFields tpD)))
                                        ( \case
                                            [tEvKeyD, tPhaseD] ->
                                              tEvKeyD #== evKey #&& pphaseTag tPhaseD #/= peventKeyPhase evKey
                                            _ -> perror
                                        )
                                _ -> perror
                            _ -> \_ -> perror
                        ]
                  )
          )
    _ -> \_ -> perror

pvalidateWithdrawalOneStepBinding :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pvalidateWithdrawalOneStepBinding = phoistAcyclic $ plam $ \headerD tpD e2sD smD ->
  pverifyTraceBindingToEventToStep # headerD # tpD # e2sD
    #&& pats
      [2, 9]
      (pconstrFields headerD)
      ( \case
          [wdRootD, wdCntD] ->
            pats [4, 5] (pconstrFields smD) $ \case
              [smKeyD, smValD] ->
                pverifyRootMembershipWithBytesOf withdrawalsRootDomain
                  # smD
                  # (pasByteStr # wdRootD)
                  # (pasInt # wdCntD)
                  # (pserialiseData # smKeyD)
                  # (pserialiseData # smValD)
                  #&& pats
                    [2, 3]
                    (pconstrFields (pat 5 (pconstrFields tpD)))
                    ( \case
                        [tEvKeyD, tPhaseD] ->
                          tEvKeyD #== pconstrOf 0 [smKeyD] #&& pphaseTag tPhaseD #== 0
                        _ -> perror
                    )
              _ -> perror
          _ -> perror
      )

-- | @validate_withdrawal_fault_proof(proof, asset_name)@.
pvalidateWithdrawalFaultProof :: Term s PData -> Term s PByteString -> Term s PBool
pvalidateWithdrawalFaultProof proofD assetName =
  pfieldsN 3 (pconstrFields proofD) $ \case
    [hashD, headerD, faultD] -> \_ ->
      pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # assetName
        #&& pconstr
          faultD
          ( \fTag fFs ->
              fTag #== 4
                #&& pconstr
                  (pat 0 fFs)
                  ( \wTag wFs ->
                      pif
                        (wTag #== 0)
                        -- ValidWithdrawalTransition { trace_proof, event_to_step, source_membership, spent_utxo }
                        ( pfieldsN 4 wFs $ \case
                            [tpD, e2sD, smD, spentUtxoD] -> \_ ->
                              pats [0, 2] (pconstrFields (pat 5 (pconstrFields smD))) $ \case
                                [wdBodyD, wdValD] ->
                                  pguard (pconstr wdValD (\vTag _ -> vTag #== 0)) $
                                    plet (pledgerOutrefKey (pat 0 (pconstrFields wdBodyD))) $ \expectedKey ->
                                      pguard (pasByteStr # pat 0 (pconstrFields spentUtxoD) #== expectedKey) $
                                        pats [4, 5] (pconstrFields (pat 5 (pconstrFields tpD))) $ \case
                                          [preRootD, postRootD] ->
                                            plet (papplyDeleteWitness (pasByteStr # preRootD) spentUtxoD) $ \expectedPostRoot ->
                                              pvalidateWithdrawalOneStepBinding # headerD # tpD # e2sD # smD
                                                #&& pinvert (expectedPostRoot #== pasByteStr # postRootD)
                                          _ -> perror
                                _ -> perror
                            _ -> \_ -> perror
                        )
                        $ pif
                          (wTag #== 1)
                          -- InvalidWithdrawalNoOpTransition { trace_proof, event_to_step, source_membership }
                          ( pfieldsN 3 wFs $ \case
                              [tpD, e2sD, smD] -> \_ ->
                                plet (pat 2 (pconstrFields (pat 5 (pconstrFields smD)))) $ \wdValD ->
                                  pguard (pconstr wdValD (\vTag _ -> vTag #/= 0)) $
                                    pvalidateWithdrawalOneStepBinding # headerD # tpD # e2sD # smD
                                      #&& pats
                                        [4, 5, 6, 7]
                                        (pconstrFields (pat 5 (pconstrFields tpD)))
                                        ( \case
                                            [preRootD, postRootD, preFeeD, postFeeD] ->
                                              pinvert (pasByteStr # preRootD #== pasByteStr # postRootD)
                                                #|| pasInt # preFeeD #/= pasInt # postFeeD
                                            _ -> perror
                                        )
                              _ -> \_ -> perror
                          )
                        $ pconstant False
                  )
          )
    _ -> \_ -> perror

-- | @validate_forced_fault_proof(proof, asset_name)@.
pvalidateForcedFaultProof :: Term s PData -> Term s PByteString -> Term s PBool
pvalidateForcedFaultProof proofD assetName =
  pfieldsN 3 (pconstrFields proofD) $ \case
    [hashD, headerD, faultD] -> \_ ->
      pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # assetName
        #&& pconstr
          faultD
          ( \fTag fFs ->
              pif
                (fTag #== 4)
                -- InvalidOneStepTransition(InvalidForcedTransactionNoOpTransition = tag 2)
                ( pconstr (pat 0 fFs) $ \wTag wFs ->
                    wTag #== 2
                      #&& pfieldsN
                        3
                        wFs
                        ( \case
                            [tpD, e2sD, smD] -> \_ ->
                              pats [4, 5] (pconstrFields smD) $ \case
                                [smKeyD, smValD] ->
                                  -- ForcedTxInvalid = tag 1 on OperatorVerdictV1 (field 2 of ForcedInclusionTxV1)
                                  pguard (pconstr (pat 2 (pconstrFields smValD)) (\vTag _ -> vTag #== 1)) $
                                    pverifyTraceBindingToEventToStep # headerD # tpD # e2sD
                                      #&& pats
                                        [3, 10]
                                        (pconstrFields headerD)
                                        ( \case
                                            [fRootD, fCntD] ->
                                              pverifyRootMembershipWithBytesOf forcedTransactionsV1RootDomain
                                                # smD
                                                # (pasByteStr # fRootD)
                                                # (pasInt # fCntD)
                                                # (pserialiseData # smKeyD)
                                                # (pserialiseData # smValD)
                                            _ -> perror
                                        )
                                      #&& pats
                                        [2, 3, 4, 5, 6, 7]
                                        (pconstrFields (pat 5 (pconstrFields tpD)))
                                        ( \case
                                            [tEvKeyD, tPhaseD, preRootD, postRootD, preFeeD, postFeeD] ->
                                              tEvKeyD #== pconstrOf 1 [smKeyD]
                                                #&& pphaseTag tPhaseD #== 1
                                                #&& ( pinvert (pasByteStr # preRootD #== pasByteStr # postRootD)
                                                        #|| pasInt # preFeeD #/= pasInt # postFeeD
                                                    )
                                            _ -> perror
                                        )
                                _ -> perror
                            _ -> \_ -> perror
                        )
                )
                $ pif
                  (fTag #== 9)
                  -- StepFeeFault { witness }
                  ( pconstr (pat 0 fFs) $ \wTag wFs ->
                      pcaseInt
                        wTag
                        [ -- 0: NonFeeStepFeeDelta { trace_proof }
                          plet (pat 0 wFs) $ \tpD ->
                            pats [6, 14] (pconstrFields headerD) $ \case
                              [traceRootD, stepCntD] ->
                                pverifyIndexedTraceProof # tpD # (pasByteStr # traceRootD) # (pasInt # stepCntD)
                                  #&& pats
                                    [3, 6, 7]
                                    (pconstrFields (pat 5 (pconstrFields tpD)))
                                    ( \case
                                        [tPhaseD, preFeeD, postFeeD] ->
                                          plet (pphaseTag tPhaseD) $ \ph ->
                                            (ph #== 0 #|| ph #== 3) #&& pasInt # postFeeD #/= pasInt # preFeeD
                                        _ -> perror
                                    )
                              _ -> perror
                        , -- 1: AcceptedL2TxFeeFault { trace_proof, source_membership }
                          pfieldsN 2 wFs $ \case
                            [tpD, smD] -> \_ ->
                              pats [2, 3, 6, 7] (pconstrFields (pat 5 (pconstrFields tpD))) $ \case
                                [tEvKeyD, tPhaseD, preFeeD, postFeeD] ->
                                  pconstr tEvKeyD $ \ekTag ekFs ->
                                    pguard (ekTag #== 2) $
                                      plet (pasByteStr # pat 0 ekFs) $ \txId ->
                                        pats [4, 5] (pconstrFields smD) $ \case
                                          [smKeyD, leafD] ->
                                            pats [0, 1] (pconstrFields leafD) $ \case
                                              [leafTxIdD, srcD] ->
                                                pats [4, 6, 11, 14] (pconstrFields headerD) $ \case
                                                  [txsRootD, traceRootD, l2CntD, stepCntD] ->
                                                    pguard
                                                      ( pverifyIndexedTraceProof # tpD # (pasByteStr # traceRootD) # (pasInt # stepCntD)
                                                          #&& pverifyRootMembershipWithBytesOf transactionsV1RootDomain
                                                            # smD
                                                            # (pasByteStr # txsRootD)
                                                            # (pasInt # l2CntD)
                                                            # (pasByteStr # smKeyD)
                                                            # (pserialiseData # leafD)
                                                          #&& pasByteStr # smKeyD #== txId
                                                          #&& pasByteStr # leafTxIdD #== txId
                                                          #&& pphaseTag tPhaseD #== 2
                                                      )
                                                      $ pverifyTxCompactCborV1 0 (pasByteStr # leafTxIdD) (pasByteStr # pat 0 (pconstrFields srcD))
                                                      $ \view ->
                                                        pmatch view.validityCode $ \case
                                                          PJust code -> pguard (code #== 0) (pasInt # postFeeD #/= pasInt # preFeeD + view.body.fee)
                                                          PNothing -> perror
                                                  _ -> perror
                                              _ -> perror
                                          _ -> perror
                                _ -> perror
                            _ -> \_ -> perror
                        , -- 2: AcceptedForcedTxFeeFault { trace_proof, source_membership }
                          pfieldsN 2 wFs $ \case
                            [tpD, smD] -> \_ ->
                              pats [2, 3, 6, 7] (pconstrFields (pat 5 (pconstrFields tpD))) $ \case
                                [tEvKeyD, tPhaseD, preFeeD, postFeeD] ->
                                  pconstr tEvKeyD $ \ekTag ekFs ->
                                    pguard (ekTag #== 1) $
                                      plet (pat 0 ekFs) $ \txOrderIdD ->
                                        pats [4, 5] (pconstrFields smD) $ \case
                                          [smKeyD, leafD] ->
                                            pats [0, 1, 2] (pconstrFields leafD) $ \case
                                              [leafTxIdD, subSrcD, verdictD] ->
                                                pguard (pconstr verdictD (\vTag _ -> vTag #== 0)) $
                                                  pats [3, 6, 10, 14] (pconstrFields headerD) $ \case
                                                    [fRootD, traceRootD, fCntD, stepCntD] ->
                                                      pguard
                                                        ( pverifyIndexedTraceProof # tpD # (pasByteStr # traceRootD) # (pasInt # stepCntD)
                                                            #&& pverifyRootMembershipWithBytesOf forcedTransactionsV1RootDomain
                                                              # smD
                                                              # (pasByteStr # fRootD)
                                                              # (pasInt # fCntD)
                                                              # (pserialiseData # smKeyD)
                                                              # (pserialiseData # leafD)
                                                            #&& smKeyD #== txOrderIdD
                                                            #&& pphaseTag tPhaseD #== 1
                                                        )
                                                        $ pverifyTxCompactCborV1 1 (pasByteStr # leafTxIdD) (pasByteStr # pat 0 (pconstrFields subSrcD))
                                                        $ \view ->
                                                          pasInt # postFeeD #/= pasInt # preFeeD + view.body.fee
                                                    _ -> perror
                                              _ -> perror
                                          _ -> perror
                                _ -> perror
                            _ -> \_ -> perror
                        ]
                  )
                $ pconstant False
          )
    _ -> \_ -> perror

-- | @validate_duplicate_fault_proof(proof, asset_name)@.
pvalidateDuplicateFaultProof :: Term s PData -> Term s PByteString -> Term s PBool
pvalidateDuplicateFaultProof proofD assetName =
  pfieldsN 3 (pconstrFields proofD) $ \case
    [hashD, headerD, faultD] -> \_ ->
      pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # assetName
        #&& pconstr
          faultD
          ( \fTag fFs ->
              fTag #== 6
                #&& pfieldsN
                  2
                  fFs
                  ( \case
                      [leftD, rightD] -> \_ ->
                        pats [6, 14] (pconstrFields headerD) $ \case
                          [traceRootD, stepCntD] ->
                            plet (pasByteStr # traceRootD) $ \traceRoot ->
                              plet (pasInt # stepCntD) $ \stepCnt ->
                                pverifyIndexedTraceProof # leftD # traceRoot # stepCnt
                                  #&& pverifyIndexedTraceProof # rightD # traceRoot # stepCnt
                                  #&& pats
                                    [4, 5]
                                    (pconstrFields leftD)
                                    ( \case
                                        [lKeyD, lValD] ->
                                          pats [4, 5] (pconstrFields rightD) $ \case
                                            [rKeyD, rValD] ->
                                              pasInt # lKeyD #/= pasInt # rKeyD
                                                #&& pat 2 (pconstrFields lValD) #== pat 2 (pconstrFields rValD)
                                            _ -> perror
                                        _ -> perror
                                    )
                          _ -> perror
                      _ -> \_ -> perror
                  )
          )
    _ -> \_ -> perror

-- One-step bindings & leaf decoders -------------------------------------------

-- | @validate_deposit_one_step_binding@.
pvalidateDepositOneStepBinding :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pvalidateDepositOneStepBinding = phoistAcyclic $ plam $ \headerD tpD e2sD smD ->
  pverifyTraceBindingToEventToStep # headerD # tpD # e2sD
    #&& pats
      [5, 12]
      (pconstrFields headerD)
      ( \case
          [depRootD, depCntD] ->
            pats [4, 5] (pconstrFields smD) $ \case
              [smKeyD, smValD] ->
                pverifyRootMembershipWithBytesOf depositsRootDomain
                  # smD
                  # (pasByteStr # depRootD)
                  # (pasInt # depCntD)
                  # (pserialiseData # smKeyD)
                  # (pasByteStr # smValD)
                  #&& pats
                    [2, 3]
                    (pconstrFields (pat 5 (pconstrFields tpD)))
                    ( \case
                        [tEvKeyD, tPhaseD] ->
                          tEvKeyD #== pconstrOf 3 [smKeyD] #&& pphaseTag tPhaseD #== 3
                        _ -> perror
                    )
              _ -> perror
          _ -> perror
      )

-- | @validate_l2_one_step_binding@.
pvalidateL2OneStepBinding :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pvalidateL2OneStepBinding = phoistAcyclic $ plam $ \headerD tpD e2sD smD ->
  pats [2, 3] (pconstrFields (pat 5 (pconstrFields tpD))) $ \case
    [tEvKeyD, tPhaseD] ->
      pconstr tEvKeyD $ \ekTag ekFs ->
        pguard (ekTag #== 2) $
          plet (pasByteStr # pat 0 ekFs) $ \txId ->
            pverifyTraceBindingToEventToStep # headerD # tpD # e2sD
              #&& pats
                [4, 11]
                (pconstrFields headerD)
                ( \case
                    [txsRootD, l2CntD] ->
                      pats [4, 5] (pconstrFields smD) $ \case
                        [smKeyD, smValD] ->
                          plet (pasByteStr # smKeyD) $ \smKey ->
                            pverifyRootMembershipWithBytesOf transactionsV1RootDomain
                              # smD
                              # (pasByteStr # txsRootD)
                              # (pasInt # l2CntD)
                              # smKey
                              # (pasByteStr # smValD)
                              #&& smKey #== txId
                              #&& pphaseTag tPhaseD #== 2
                        _ -> perror
                    _ -> perror
                )
    _ -> perror

-- | @validate_forced_valid_one_step_binding@.
pvalidateForcedValidOneStepBinding :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pvalidateForcedValidOneStepBinding = phoistAcyclic $ plam $ \headerD tpD e2sD smD ->
  pats [2, 3] (pconstrFields (pat 5 (pconstrFields tpD))) $ \case
    [tEvKeyD, tPhaseD] ->
      pconstr tEvKeyD $ \ekTag ekFs ->
        pguard (ekTag #== 1) $
          plet (pat 0 ekFs) $ \txOrderIdD ->
            pverifyTraceBindingToEventToStep # headerD # tpD # e2sD
              #&& pats
                [3, 10]
                (pconstrFields headerD)
                ( \case
                    [fRootD, fCntD] ->
                      pats [4, 5] (pconstrFields smD) $ \case
                        [smKeyD, smValD] ->
                          plet (pasByteStr # smKeyD) $ \smKey ->
                            pverifyRootMembershipWithBytesOf forcedTransactionsV1RootDomain
                              # smD
                              # (pasByteStr # fRootD)
                              # (pasInt # fCntD)
                              # smKey
                              # (pasByteStr # smValD)
                              #&& smKey #== pserialiseData # txOrderIdD
                              #&& pphaseTag tPhaseD #== 1
                        _ -> perror
                    _ -> perror
                )
    _ -> perror

-- | @accepted_l2_leaf(key, value)@ returning @(tx_id, compact_cbor)@.
pacceptedL2Leaf ::
  Term s PByteString ->
  Term s PByteString ->
  (Term s PByteString -> Term s PByteString -> Term s r) ->
  Term s r
pacceptedL2Leaf key val k =
  plet (pdecode # pconstant dataBound # val) $ \leafD ->
    pconstr leafD $ \tag fs ->
      pguard (tag #== 0) $
        pfieldsN 2 fs $ \case
          [txIdD, srcD] -> \rest ->
            pnoMore rest $
              pconstr srcD $ \sTag sFs ->
                pguard (sTag #== 0) $
                  pfieldsN 3 sFs $ \case
                    [compactD, wscD, fplD] -> \sRest ->
                      pnoMore sRest $
                        plet (pasByteStr # txIdD) $ \txId ->
                          plet (pasByteStr # compactD) $ \compact ->
                            plet (pasByteStr # wscD) $ \_ ->
                              plet (pasByteStr # fplD) $ \_ ->
                                pguard
                                  (pserialiseData # leafD #== val #&& txId #== key)
                                  (k txId compact)
                    _ -> \_ -> perror
          _ -> \_ -> perror

-- | @accepted_forced_leaf(value)@ returning @(tx_id, compact_cbor)@.
pacceptedForcedLeaf ::
  Term s PByteString ->
  (Term s PByteString -> Term s PByteString -> Term s r) ->
  Term s r
pacceptedForcedLeaf val k =
  plet (pdecode # pconstant dataBound # val) $ \leafD ->
    pconstr leafD $ \tag fs ->
      pguard (tag #== 0) $
        pfieldsN 3 fs $ \case
          [txIdD, srcD, verdictD] -> \rest ->
            pnoMore rest $
              pconstr verdictD $ \vTag vFs ->
                pguard (vTag #== 0 #&& pisEmpty vFs) $
                  pconstr srcD $ \sTag sFs ->
                    pguard (sTag #== 0) $
                      pfieldsN 3 sFs $ \case
                        [compactD, wscD, fplD] -> \sRest ->
                          pnoMore sRest $
                            plet (pasByteStr # txIdD) $ \txId ->
                              plet (pasByteStr # compactD) $ \compact ->
                                plet (pasByteStr # wscD) $ \_ ->
                                  plet (pasByteStr # fplD) $ \_ ->
                                    pguard
                                      (pserialiseData # leafD #== val)
                                      (k txId compact)
                        _ -> \_ -> perror
          _ -> \_ -> perror

-- | @get_tx_order_datum_with_nft@ returning the inline datum's fields.
pgetTxOrderDatumFields ::
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData)
pgetTxOrderDatumFields refs txOrderPolicy assetName idx =
  pinput (pindexFrom0 idx refs) $ \_ out ->
    poutput out $ \_ val datum _ ->
      pguard
        (pnonEmpty (pasMap # val) (\_ rest -> pisOnlyAsset # txOrderPolicy # assetName # rest))
        (pconstrFields (pinlineDatum datum))

-- | @validate_forced_l1_event_fault@ for fault tag 5 (omitted) or 7 (out-of-window), witness tag 2.
pvalidateForcedL1EventFault ::
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PBool
pvalidateForcedL1EventFault headerD faultTag eventAssetName validityD sourceD txOrderPolicy refs eventRefIdx =
  pats [0, 1] (pgetTxOrderDatumFields refs txOrderPolicy eventAssetName eventRefIdx) $ \case
    [evD, inclTimeD] ->
      plet (pasInt # inclTimeD) $ \inclTime ->
        pats [3, 10, 16, 17] (pconstrFields headerD) $ \case
          [fRootD, fCntD, startTimeD, endTimeD] ->
            plet (pasInt # startTimeD) $ \startTime ->
              plet (pasInt # endTimeD) $ \endTime ->
                pif
                  (faultTag #== 5)
                  ( plet (pat 4 (pconstrFields sourceD)) $ \srcKeyD ->
                      startTime #< inclTime
                        #&& inclTime #<= endTime
                        #&& srcKeyD #== pat 0 (pconstrFields evD)
                        #&& pverifyRootNonMembershipPrefixed
                          # sourceD
                          # pconstant forcedTransactionsV1RootDomain
                          # pconstant (countedRootPrefix forcedTransactionsV1RootDomain)
                          # (pasByteStr # fRootD)
                          # (pasInt # fCntD)
                          # (pserialiseData # srcKeyD)
                  )
                  $ pif
                    (faultTag #== 7)
                    ( pats [0, 1] (pconstrFields evD) $ \case
                        [evIdD, evTxD] ->
                          pats [0, 2] (pconstrFields evTxD) $ \case
                            [evTxIdD, subSrcD] ->
                              pats [4, 5] (pconstrFields sourceD) $ \case
                                [srcKeyD, srcValD] ->
                                  (inclTime #<= startTime #|| endTime #< inclTime)
                                    #&& srcKeyD #== evIdD
                                    #&& srcValD #== pconstrOf 0 [evTxIdD, subSrcD, validityD]
                                    #&& pverifyRootMembershipPrefixed
                                      # sourceD
                                      # pconstant forcedTransactionsV1RootDomain
                                      # pconstant (countedRootPrefix forcedTransactionsV1RootDomain)
                                      # (pasByteStr # fRootD)
                                      # (pasInt # fCntD)
                                      # (pserialiseData # srcKeyD)
                                      # (pserialiseData # srcValD)
                                _ -> perror
                            _ -> perror
                        _ -> perror
                    )
                  $ pconstant False
          _ -> perror
    _ -> perror

-- Proof carriage (proof-carriage.ak) ------------------------------------------

carriageChunkBytes :: Integer
carriageChunkBytes = 4096

-- | @proof_carriage.chunks(indices, references)@.
pcarriageChunks :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PByteString)
pcarriageChunks = phoistAcyclic $ plam $ \indices refs ->
  ( pfix $ \self -> plam $ \idxs ->
      pnonEmpty idxs $ \idxD rest ->
        pinput (pindexFrom0 (pasInt # idxD) refs) $ \_ out ->
          poutput out $ \_ _ datum _ ->
            plet (pasByteStr # pinlineDatum datum) $ \bs ->
              plet (plengthBS # bs) $ \len ->
                pguard (0 #< len) $
                  pif
                    (pisEmpty rest)
                    (pguard (len #<= pconstant carriageChunkBytes) bs)
                    (pguard (len #== pconstant carriageChunkBytes) (bs <> self # rest))
  )
    # indices

-- | @proof_carriage.open(indices, references)@ returning @(commitmentHash, data)@.
pcarriageOpen ::
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  (Term s PByteString -> Term s PData -> Term s r) ->
  Term s r
pcarriageOpen indices refs k =
  plet (pcarriageChunks # indices # refs) $ \bytes ->
    plet (pdecode # pconstant envelopeBound # bytes) $ \d ->
      k (pblake2b_256 # bytes) d

{- | Compact cryptographic commitment to a @StructuredDataCarriage@ yield
proof (@InvalidOneStepTransition@ with @ValidDepositTransition=3@,
@L2TransactionTransition=4@, or @ValidForcedTransactionTransition=5@).

Binds @header@, @TransitionStep@, source key, @blake2b_256(source_value)@,
and (for deposits) @projection.{key, blake2b_256(value)}@ without calling
@serialiseData@ on 64-depth MPF proof lists.
-}
pyieldStructuredCommitment :: Term s (PData :--> PByteString)
pyieldStructuredCommitment = phoistAcyclic $ plam $ \d ->
  pconstr d $ \dTag dFs ->
    pguard (dTag #== 0) $
      pfieldsN 3 dFs $ \case
        [hashD, headerD, faultD] -> \dRest ->
          pnoMore dRest $
            pconstr faultD $ \fTag fFs ->
              pguard (fTag #== 4) $
                pnonEmpty fFs $ \wD fRest ->
                  pnoMore fRest $
                    pconstr wD $ \wTag wFs ->
                      pif
                        (wTag #== 3)
                        ( pfieldsN 4 wFs $ \case
                            [tpD, _, srcD, projD] -> \wRest ->
                              pnoMore wRest $
                                pats [4, 5] (pconstrFields srcD) $ \case
                                  [srcKeyD, srcValD] ->
                                    pats [0, 1] (pconstrFields projD) $ \case
                                      [projKeyD, projValD] ->
                                        pblake2b_256
                                          # ( pserialiseData
                                                # pconstrOf
                                                  0
                                                  [ hashD
                                                  , headerD
                                                  , pI wTag
                                                  , pat 5 (pconstrFields tpD)
                                                  , srcKeyD
                                                  , pB (pblake2b_256 # (pasByteStr # srcValD))
                                                  , projKeyD
                                                  , pB (pblake2b_256 # (pasByteStr # projValD))
                                                  ]
                                            )
                                      _ -> perror
                                  _ -> perror
                            _ -> \_ -> perror
                        )
                        ( pguard (wTag #== 4 #|| wTag #== 5) $
                            pfieldsN 3 wFs $ \case
                              [tpD, _, srcD] -> \wRest ->
                                pnoMore wRest $
                                  pats [4, 5] (pconstrFields srcD) $ \case
                                    [srcKeyD, srcValD] ->
                                      pblake2b_256
                                        # ( pserialiseData
                                              # pconstrOf
                                                0
                                                [ hashD
                                                , headerD
                                                , pI wTag
                                                , pat 5 (pconstrFields tpD)
                                                , srcKeyD
                                                , pB (pblake2b_256 # (pasByteStr # srcValD))
                                                ]
                                          )
                                    _ -> perror
                              _ -> \_ -> perror
                        )
        _ -> \_ -> perror

{- | @proof_carriage.read(commitment, carrier, references)@:

* @Constr 0 [B cborHash]@: legacy CBOR chunk carriage; @carrier@ is
  @List [I refIdx, ...]@ decoded via @pdecode envelopeBound@.
* @Constr 1 [B structCommit]@: @StructuredDataCarriage@; @carrier@ is
  @InlineEvidence(0) | StructuredEvidence(1)@ resolved via 'presolve' and
  verified against 'pyieldStructuredCommitment'.
-}
pcarriageRead :: Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s PData
pcarriageRead commitmentD carrierD refs =
  pconstr commitmentD $ \cTag cFs ->
    pcaseInt
      cTag
      [ pcarriageOpen (pasList # carrierD) refs $ \actualHash d ->
          pguard (actualHash #== pasByteStr # pat 0 cFs) d
      , plet (presolve # carrierD # refs) $ \d ->
          pguard (pyieldStructuredCommitment # d #== pasByteStr # pat 0 cFs) d
      ]

-- | @proof_carriage.fields(data)@ returning @(header, fault)@.
pcarriageFields :: Term s PData -> (Term s PData -> Term s PData -> Term s r) -> Term s r
pcarriageFields d k =
  pfieldsN 3 (pconstrFields d) $ \case
    [_, headerD, faultD] -> \rest -> pnoMore rest (k headerD faultD)
    _ -> \_ -> perror

-- Zero-allocation CBOR envelope validator (route_v1) --------------------------

-- | Opened Plutus-Data CBOR @Constr@ header: @(tag, countOrNeg1, fieldsOff, extraBreak)@.
-- @countOrNeg1 == -1@ denotes an indefinite fields list (@0x9f@); @extraBreak@ is True
-- iff tag 102 used an indefinite outer array (@0x9f ... 0xff@).
data PEnvConstr (s :: S) = PEnvConstr (Term s PInteger) (Term s PInteger) (Term s PInteger) (Term s PBool)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PEnvConstr instance PlutusType PEnvConstr

{- | Zero-allocation validator of a yield carriage envelope for @route_v1@
(@fTag == 4@): verifies exact Plutus Data CBOR structure (envelope bound),
checks header hash envelope against @threadName@, skips @header@ and @witness@
without allocating @Data@, and passes @wTag@ to @k@.
-}
pverifyYieldCarriageEnvelope ::
  Term s PByteString ->
  Term s PByteString ->
  (Term s PInteger -> Term s r) ->
  Term s r
pverifyYieldCarriageEnvelope bytes threadName k =
  plet
    ( plam $ \i off ->
        let wide n = pcon (PPair (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (off + 1) # pconstant n # bytes)) (off + pconstant (n + 1)))
         in pcaseInt
              i
              [ pcon (PPair (pbyteAt bytes (off + 1)) (off + 2))
              , pcon (PPair (pbyteAt bytes (off + 1) * 256 + pbyteAt bytes (off + 2)) (off + 3))
              , wide 4
              , wide 8
              ]
    )
    $ \readArg ->
      plet
        ( plam $ \h o ->
            pif
              (h #< 0x58)
              (pguard (0x40 #<= h) (pcon (PPair (o + 1) (h - 0x40))))
              (pmatch (readArg # (h - 0x58) # o) $ \(PPair w s) -> pcon (PPair s w))
        )
        $ \defBS ->
          plet
            ( plam $ \off ->
                plet (pbyteAt bytes off) $ \h ->
                  pif
                    (h #== 0x9f)
                    (pcon (PPair (pconstant (-1)) (off + 1)))
                    ( pif
                        (h #< 0x98)
                        (pguard (0x80 #<= h) (pcon (PPair (h - 0x80) (off + 1))))
                        (readArg # (h - 0x98) # off)
                    )
            )
            $ \openList ->
              plet
                ( plam $ \off ->
                    plet
                      ( plam $ \t o ->
                          pif
                            (t #== 102)
                            ( plet
                                ( plam $ \extra o1 ->
                                    plet (pbyteAt bytes o1) $ \h ->
                                      pmatch
                                        ( pif
                                            (h #< 0x18)
                                            (pcon (PPair h (o1 + 1)))
                                            (readArg # (h - 0x18) # o1)
                                        )
                                        $ \(PPair ix o2) ->
                                          pmatch (openList # o2) $ \(PPair cnt fOff) ->
                                            pcon (PEnvConstr ix cnt fOff extra)
                                )
                                $ \body ->
                                  plet (pbyteAt bytes o) $ \h ->
                                    pif
                                      (h #== 0x82)
                                      (body # pconstant False # (o + 1))
                                      ( pif
                                          (h #== 0x9f)
                                          (body # pconstant True # (o + 1))
                                          ( pguard (0x98 #<= h) $
                                              pmatch (readArg # (h - 0x98) # o) $ \(PPair n o1) ->
                                                pguard (n #== 2) (body # pconstant False # o1)
                                          )
                                      )
                            )
                            ( pguard (121 #<= t #&& t #<= 127) $
                                pmatch (openList # o) $ \(PPair cnt fOff) ->
                                  pcon (PEnvConstr (t - 121) cnt fOff (pconstant False))
                            )
                      )
                      $ \smallTag ->
                        plet (pbyteAt bytes off) $ \h ->
                          pif
                            (h #== 0xd8)
                            (smallTag # pbyteAt bytes (off + 1) # (off + 2))
                            ( pguard (0xd8 #< h) $
                                pmatch (readArg # (h - 0xd8) # off) $ \(PPair t o) ->
                                  pif
                                    (t #< 128)
                                    (smallTag # t # o)
                                    ( pguard (1280 #<= t #&& t #<= 1400) $
                                        pmatch (openList # o) $ \(PPair cnt fOff) ->
                                          pcon (PEnvConstr (t - 1273) cnt fOff (pconstant False))
                                    )
                            )
                )
                $ \openConstr ->
                  plet
                    ( plam $ \extra o ->
                        pif extra (pguard (pbyteAt bytes o #== 0xff) (o + 1)) o
                    )
                    $ \closeExtra ->
                      plet
                        ( plam $ \o ->
                            plet (pbyteAt bytes o) $ \h ->
                              pif
                                (h #== 0x5f)
                                ( ( pfix $ \go -> plam $ \o' ->
                                      plet (pbyteAt bytes o') $ \c ->
                                        pif
                                          (c #== 0xff)
                                          (o' + 1)
                                          (pmatch (defBS # c # o') $ \(PPair s w) -> go # (s + w))
                                  )
                                    # (o + 1)
                                )
                                (pmatch (defBS # h # o) $ \(PPair s w) -> s + w)
                        )
                        $ \skipBytes ->
                          plet
                            ( pfix $ \go -> plam $ \item n o ->
                                pif (n #== 0) o (go # item # (n - 1) # (item # o))
                            )
                            $ \skipN ->
                              plet
                                ( pfix $ \go -> plam $ \step o ->
                                    pif (pbyteAt bytes o #== 0xff) (o + 1) (go # step # (step # o))
                                )
                                $ \skipIndef ->
                                  plet
                                    ( plam $ \item cnt o ->
                                        pif (cnt #< 0) (skipIndef # item # o) (skipN # item # cnt # o)
                                    )
                                    $ \skipMany ->
                                      plet
                                        ( pfix $ \self -> plam $ \off ->
                                            plet (pbyteAt bytes off) $ \h ->
                                              pif
                                                (h #< 0x40)
                                                ( plet (pif (h #< 0x20) h (h - 0x20)) $ \u ->
                                                    pif (u #< 0x18) (off + 1) (pmatch (readArg # (u - 0x18) # off) $ \(PPair _ s) -> s)
                                                )
                                                ( pif
                                                    (h #< 0x80)
                                                    (skipBytes # off)
                                                    ( pif
                                                        (h #< 0xa0)
                                                        (pmatch (openList # off) $ \(PPair cnt s) -> skipMany # self # cnt # s)
                                                        ( pif
                                                            (h #< 0xc0)
                                                            ( pif
                                                                (h #< 0xb8)
                                                                (plet (h - 0xa0) $ \n -> skipN # self # (n + n) # (off + 1))
                                                                ( pif
                                                                    (h #== 0xbf)
                                                                    (skipIndef # (plam $ \o -> self # (self # o)) # (off + 1))
                                                                    (pmatch (readArg # (h - 0xb8) # off) $ \(PPair n s) -> skipN # self # (n + n) # s)
                                                                )
                                                            )
                                                            ( pif
                                                                (h #< 0xd8)
                                                                (pguard (h #== 0xc2 #|| h #== 0xc3) (skipBytes # (off + 1)))
                                                                ( pmatch (openConstr # off) $ \(PEnvConstr _ cnt fOff extra) ->
                                                                    closeExtra # extra # (skipMany # self # cnt # fOff)
                                                                )
                                                            )
                                                        )
                                                    )
                                                )
                                        )
                                        $ \skipItem ->
                                          plet
                                            ( plam $ \cnt expected extra o ->
                                                closeExtra
                                                  # extra
                                                  # pif
                                                    (cnt #< 0)
                                                    (pguard (pbyteAt bytes o #== 0xff) (o + 1))
                                                    (pguard (cnt #== expected) o)
                                            )
                                            $ \closeExact ->
                                              pmatch (openConstr # 0) $ \(PEnvConstr dTag dCnt dOff dExtra) ->
                                                pguard (dTag #== 0) $
                                                  plet (pbyteAt bytes dOff) $ \h0 ->
                                                    pmatch
                                                      ( pif
                                                          (h0 #== 0x5f)
                                                          ( ( pfix $ \go -> plam $ \o' acc ->
                                                                plet (pbyteAt bytes o') $ \c ->
                                                                  pif
                                                                    (c #== 0xff)
                                                                    (pcon (PPair acc (o' + 1)))
                                                                    (pmatch (defBS # c # o') $ \(PPair s w) -> go # (s + w) # (acc <> psliceBS # s # w # bytes))
                                                            )
                                                              # (dOff + 1)
                                                              # mempty
                                                          )
                                                          (pmatch (defBS # h0 # dOff) $ \(PPair s w) -> pcon (PPair (psliceBS # s # w # bytes) (s + w)))
                                                      )
                                                      $ \(PPair hashBytes o1) ->
                                                        pguard (threadName #== pconstant transitionTraceCategoryId <> hashBytes) $
                                                          plet (skipItem # o1) $ \o2 ->
                                                            pguard (pblake2b_224 # (psliceBS # o1 # (o2 - o1) # bytes) #== hashBytes) $
                                                              pmatch (openConstr # o2) $ \(PEnvConstr fTag fCnt fOff fExtra) ->
                                                                pguard (fTag #== 4) $
                                                                  pmatch (openConstr # fOff) $ \(PEnvConstr wTag wCnt wOff wExtra) ->
                                                                    plet (closeExtra # wExtra # (skipMany # skipItem # wCnt # wOff)) $ \oWEnd ->
                                                                      plet (closeExact # fCnt # 1 # fExtra # oWEnd) $ \oFEnd ->
                                                                        plet (closeExact # dCnt # 3 # dExtra # oFEnd) $ \oEnd ->
                                                                          pguard (oEnd #== plengthBS # bytes) (k wTag)

-- Final-yield delegation (final-yield.ak) -------------------------------------

l2ScanRole, depositScanRole, l2ValueRole, depositValueRole, l2OpenRole :: ByteString
l2SummariesRole, l2AssemblyRole, depositAssemblyRole, l2ReplayRole, l2DeleteRole :: ByteString
l2OutputsRole, l2OutputStepRole, depositProjectionRole, depositReplayRole, depositSummariesRole :: ByteString
l2ScanRole = "V1FpTtF4ScanYield"
depositScanRole = "V1FpTtF5ScanYield"
l2ValueRole = "V1FpTtF4ValueYield"
depositValueRole = "V1FpTtF5ValueYield"
l2OpenRole = "V1FpTtF4L2OpenYield"
l2SummariesRole = "V1FpTtF4L2SummariesYield"
l2AssemblyRole = "V1FpTtF4L2AssemblyYield"
depositAssemblyRole = "V1FpTtF5AssemblyYield"
l2ReplayRole = "V1FpTtF4L2ReplayYield"
l2DeleteRole = "V1FpTtF4L2DeleteYield"
l2OutputsRole = "V1FpTtF4L2OutputsYield"
l2OutputStepRole = "V1FpTtF4L2OutputStepYield"
depositProjectionRole = "V1FpTtF5ProjectionYield"
depositReplayRole = "V1FpTtF5ReplayYield"
depositSummariesRole = "V1FpTtF5SummariesYield"

pinitialYieldStateOf :: Term s (PInteger :--> PInteger :--> PByteString :--> PData)
pinitialYieldStateOf = phoistAcyclic $ plam $ \commitTag kind commitHash ->
  pforgetData $
    pconstrBuiltin
      # 0
      # ( pconsBuiltin
            # pI kind
            # ( pconsBuiltin
                  # pconstant (I 6)
                  # ( pconsBuiltin
                        # pforgetData (pconstrBuiltin # commitTag # (pconsBuiltin # pB commitHash # pcon PNil))
                        # pconstant
                          [ B ""
                          , B ""
                          , B ""
                          , I 0
                          , B ""
                          , I 0
                          , B ""
                          , Constr 0 [List []]
                          , B ""
                          , B ""
                          , I 0
                          , I 0
                          , Constr 1 []
                          , B ""
                          , I 0
                          , B ""
                          , I 0
                          , Constr 1 []
                          ]
                    )
              )
        )

-- | @final_yield.initial(kind, commitmentHash)@ (legacy CBOR chunk carriage, tag 0).
pinitialYieldState :: Term s PInteger -> Term s PByteString -> Term s PData
pinitialYieldState kind commitHash = pinitialYieldStateOf # 0 # kind # commitHash

-- | @final_yield.initial(kind, structCommitHash)@ (@StructuredDataCarriage@, tag 1).
pinitialYieldStateStructured :: Term s PInteger -> Term s PByteString -> Term s PData
pinitialYieldStateStructured kind commitHash = pinitialYieldStateOf # 1 # kind # commitHash

{- | Update selected fields (0..20) of a @final_yield.State@ Data value in one
pass over its 21-field list.
-}
pupdateYieldState :: Term s PData -> [(Integer, Term s PData)] -> Term s PData
pupdateYieldState stateD updates =
  pfieldsN 21 (pconstrFields stateD) $ \fs rest ->
    pnoMore rest $
      pconstrOf 0 [maybe f id (lookup i updates) | (i, f) <- zip [0 :: Integer ..] fs]

-- | Whether an address pays to @Script(hash)@ (False on verification-key addresses).
paddrHasScript :: Term s PByteString -> Term s PData -> Term s PBool
paddrHasScript hash addr =
  pconstr (pat 0 (pconstrFields addr)) $ \tag fields ->
    tag #== 1 #&& pasByteStr # pat 0 fields #== hash

-- | Find the unique input paying to @Script(dispatcher)@ and its @Spend@ redeemer.
pfindUniqueDispatcher ::
  Term s (PByteString :--> PBuiltinList PData :--> PData)
pfindUniqueDispatcher = phoistAcyclic $ plam $ \dispatcher inputs ->
  ( pfix $ \self -> plam $ \xs ->
      pnonEmpty xs $ \inp rest ->
        pinput inp $ \_ out ->
          poutput out $ \addr _ _ _ ->
            pif
              (paddrHasScript dispatcher addr)
              (pguard (pnoneAt # dispatcher # rest) inp)
              (self # rest)
  )
    # inputs

pnoneAt :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoneAt = phoistAcyclic $ pfix $ \self -> plam $ \dispatcher xs ->
  pcaseList xs (pconstant True) $ \inp rest ->
    pinput inp $ \_ out ->
      poutput out $ \addr _ _ _ ->
        pif (paddrHasScript dispatcher addr) (pconstant False) (self # dispatcher # rest)

-- | L10: redeemers carry at most one entry per @ScriptPurpose@, so the first match is unique.
pfindUniqueSpendRedeemer ::
  Term s (PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PData)
pfindUniqueSpendRedeemer = phoistAcyclic $ pfix $ \self -> plam $ \outRef reds ->
  pnonEmpty reds $ \pair rest ->
    punpair pair $ \purp red ->
      pconstr purp $ \tag fs ->
        pif (tag #== 1 #&& poutRefEq # pat 0 fs # outRef) red (self # outRef # rest)

{- | @final_yield.dispatch(dispatcher, inputs, redeemers)@: passes @(proverD, stateOptD, argsD)@
to continuation @k@.
-}
pdispatchYield ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pdispatchYield dispatcher inputs redeemers k =
  plet (pfindUniqueDispatcher # dispatcher # inputs) $ \inp ->
    pinput inp $ \outRef out ->
      poutput out $ \_ _ datum _ ->
        plet (pfindUniqueSpendRedeemer # outRef # redeemers) $ \red ->
          pconstr red $ \rTag rFs ->
            pguard (rTag #== 1) $
              pfieldsN 2 (pconstrFields (pinlineDatum datum)) $ \case
                [proverD, stateOptD] -> \rest -> pnoMore rest (k proverD stateOptD (pat 0 rFs))
                _ -> \_ -> perror

-- | @final_yield.dispatched(dispatcher, inputs, redeemers, references)@.
pdispatchedYield ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pdispatchedYield dispatcher inputs redeemers refs k =
  pdispatchYield dispatcher inputs redeemers $ \_ stateOptD argsD ->
    pconstr stateOptD $ \oTag oFs ->
      pguard (oTag #== 0) $
        plet (pat 0 oFs) $ \stateD ->
          plet (pcarriageRead (pat 2 (pconstrFields stateD)) (pat 5 (pconstrFields argsD)) refs) $ \d ->
            pcarriageFields d $ \headerD faultD -> k headerD faultD argsD

-- | @final_yield.advance(proverD, outputIndex, outputs, nextStateD)@.
padvanceYield ::
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
padvanceYield proverD outIdx outputs nextStateD =
  poutput (pindexFrom0 outIdx outputs) $ \_ _ datum _ ->
    pinlineDatum datum #== pconstrOf 0 [proverD, pconstrOf 0 [nextStateD]]

-- | @final_yield.one_step_witness(fault, tag)@.
poneStepWitness :: Term s PData -> Term s PInteger -> Term s (PBuiltinList PData)
poneStepWitness faultD expectedTag =
  pconstr faultD $ \fTag fFs ->
    pguard (fTag #== 4) $
      pnonEmpty fFs $ \wD wRest ->
        pnoMore wRest $
          pconstr wD $ \wTag wFs ->
            pguard (wTag #== expectedTag) wFs

-- | @final_yield.output_skeleton(valueStart, valueEnd, bytes)@.
poutputSkeleton :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString
poutputSkeleton valStart valEnd bytes =
  psliceBS # 0 # valStart # bytes
    <> pconstant "\x01\x82\x00\xa0"
    <> psliceBS # valEnd # (plengthBS # bytes - valEnd) # bytes

-- | @final_yield.output_bytes(outputHash, outputRefIndices, references)@.
poutputBytes ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString
poutputBytes expectedHash indices refs =
  plet (pcarriageChunks # indices # refs) $ \bytes ->
    pguard (pblake2b_256 # bytes #== expectedHash) bytes

-- Final L1-event delegation (final-l1-event.ak) & timed history ---------------

l1EventYieldRole, forcedEventYieldRole :: ByteString
l1EventYieldRole = "V1FpTtF6L1EventYield"
forcedEventYieldRole = "V1FpTtF6ForcedTimeYield"

-- | @final_l1_event.role_for(raw)@: accepts both inline @Constr 0 [hash, header, fault]@
-- and compact carried @Constr 1 [B headerHash, I witnessTag]@.
proleForL1Event :: Term s PData -> Term s PByteString
proleForL1Event rawD =
  let roleForTag wTag =
        pcaseInt
          wTag
          [ pconstant l1EventYieldRole
          , pconstant l1EventYieldRole
          , pconstant forcedEventYieldRole
          ]
   in pconstr rawD $ \rTag rFs ->
        pcaseInt
          rTag
          [ pfieldsN 3 rFs $ \case
              [_, _, faultD] -> \rest ->
                pnoMore rest $
                  pconstr faultD $ \fTag fFs ->
                    pguard (fTag #== 5 #|| fTag #== 7) $
                      pnonEmpty fFs $ \wD wRest ->
                        pnoMore wRest $
                          pconstr wD $ \wTag _ -> roleForTag wTag
              _ -> \_ -> perror
          , pfieldsN 2 rFs $ \case
              [_, wTagD] -> \rest -> pnoMore rest (roleForTag (pasInt # wTagD))
              _ -> \_ -> perror
          ]

-- | Resolve an L1-event proof from inline @Constr 0 [hash, header, fault]@ or
-- compact carried @Constr 1 [B headerHash, I witnessTag]@ whose
-- @StructuredDataCarriage@ evidence sits at field 7 of @argsD@.
presolveL1EventProof ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData
presolveL1EventProof stateD argsD refs =
  pconstr stateD $ \rTag rFs ->
    pcaseInt
      rTag
      [ stateD
      , pfieldsN 2 rFs $ \case
          [expHashD, expWTagD] -> \rRest ->
            pnoMore rRest $
              plet (presolve # pat 7 (pconstrFields argsD) # refs) $ \proofD ->
                pconstr proofD $ \pTag pFs ->
                  pguard (pTag #== 0) $
                    pfieldsN 3 pFs $ \case
                      [pHashD, _, pFaultD] -> \pRest ->
                        pnoMore pRest $
                          pconstr pFaultD $ \_ pfFs ->
                            pnonEmpty pfFs $ \pwD pfRest ->
                              pnoMore pfRest $
                                pguard
                                  ( pasByteStr # pHashD #== pasByteStr # expHashD
                                      #&& pconstr pwD (\pwTag _ -> pwTag #== pasInt # expWTagD)
                                  )
                                  proofD
                      _ -> \_ -> perror
          _ -> \_ -> perror
      ]

{- | @final_l1_event.dispatch(dispatcher, inputs, redeemers)@: passes
@(inputD, proverD, stateOptD, argsD)@ to @k@.
-}
pdispatchL1Event ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pdispatchL1Event dispatcher inputs redeemers k =
  plet (pfindUniqueDispatcher # dispatcher # inputs) $ \inp ->
    pinput inp $ \outRef out ->
      poutput out $ \_ _ datum _ ->
        plet (pfindUniqueSpendRedeemer # outRef # redeemers) $ \red ->
          pconstr red $ \rTag rFs ->
            pguard (rTag #== 1) $
              pfieldsN 2 (pconstrFields (pinlineDatum datum)) $ \case
                [proverD, stateOptD] -> \rest -> pnoMore rest (k inp proverD stateOptD (pat 0 rFs))
                _ -> \_ -> perror

{- | Unified timed-history verifier for @l1_event_yield.timing@ covering all four
combinations of @(Omitted=5 | OutOfWindow=7) × (Deposit=0 | Withdrawal=1)@ with
a single compiled copy of 'pclosedBounds', 'pcapturePayloadWith', and 'peligible'.
-}
ptimedEventFault ::
  Env ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PBool
ptimedEventFault env tx rangeD fTag wTag depPolD wdPolD depAddrD wdAddrD depRetAddrD wdRetAddrD refD inlineLimit maxPayloadBytes headerD sourceD =
  pguard ((fTag #== 5 #|| fTag #== 7) #&& (wTag #== 0 #|| wTag #== 1)) $
    plet (wTag #== 0) $ \isDep ->
      pats [2, 5, 9, 12, 16, 17] (pconstrFields headerD) $ \case
        [wdRootD, depRootD, wdCntD, depCntD, startD, endD] ->
          plet (pat 4 (pconstrFields sourceD)) $ \srcKeyD ->
            pclosedBounds env.maxValidityRangeLength rangeD $ \lower upper ->
              pguard (pcapturedAfterCoverage # (pasInt # endD) # lower # upper) $
                pfieldsN 2 (pconstrFields refD) $ \case
                  [orderIdxD, extIdxOptD] -> \_ ->
                    pcapturePayloadWith
                      tx
                      (pasByteStr # pif isDep depPolD wdPolD)
                      (pif isDep depAddrD wdAddrD)
                      (pif isDep depRetAddrD wdRetAddrD)
                      (pif isDep (pconstant (Constr 0 [])) (pconstant (Constr 1 [])))
                      srcKeyD
                      inlineLimit
                      maxPayloadBytes
                      (pasInt # orderIdxD)
                      extIdxOptD
                      $ \factsD payloadD _ ->
                        plet (peligible # (pasInt # pat 1 (pconstrFields factsD)) # (pasInt # startD) # (pasInt # endD)) $ \elig ->
                          plet (pif isDep (pconstant depositsRootDomain) (pconstant withdrawalsRootDomain)) $ \dom ->
                            plet (pif isDep (pconstant (countedRootPrefix depositsRootDomain)) (pconstant (countedRootPrefix withdrawalsRootDomain))) $ \prefix ->
                              plet (pasByteStr # pif isDep depRootD wdRootD) $ \root ->
                                plet (pasInt # pif isDep depCntD wdCntD) $ \cnt ->
                                  pif
                                    (fTag #== 5)
                                    ( elig
                                        #&& pverifyRootNonMembershipPrefixed
                                          # sourceD
                                          # dom
                                          # prefix
                                          # root
                                          # cnt
                                          # (pserialiseData # srcKeyD)
                                    )
                                    ( plet (pat 5 (pconstrFields sourceD)) $ \srcValD ->
                                        pinvert elig
                                          #&& pif
                                            isDep
                                            ( pconstr payloadD $ \pTag pFs ->
                                                pguard (pTag #== 0) (pserialiseData # pat 1 (pconstrFields (pat 0 pFs)) #== pasByteStr # srcValD)
                                            )
                                            (pwithdrawalInfoMatches # payloadD # srcValD)
                                          #&& pverifyRootMembershipPrefixed
                                            # sourceD
                                            # dom
                                            # prefix
                                            # root
                                            # cnt
                                            # (pserialiseData # srcKeyD)
                                            # pif isDep (pasByteStr # srcValD) (pserialiseData # srcValD)
                                    )
                  _ -> \_ -> perror
        _ -> perror
