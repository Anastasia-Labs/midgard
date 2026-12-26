{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Raw resolve-inputs control carrier codec, binding, pinning, and pending
tail-splicing: ports 100% of
@onchain/aiken/lib/midgard/resolve-inputs-control-v1.ak@ (305/305 lines):

* 'ResolveInputsControlRaw', 'PendingRaw';
* 'pcontrolRawFromWitness', 'pencodeControlRaw', 'pcontrolNoPendingFromWitness',
  'pcontrolNoPendingIsBound', 'pcontrolNoPendingIsBoundWithPrefix';
* 'pencodePendingRaw', 'pencodePending', 'ppendingRawFromCbor';
* 'pcontrolRawIsBound', 'pcontrolRawIsBoundWithDescriptor',
  'pcontrolRawIsBoundWithPrefixAndDescriptor';
* 'psplicePendingSuccessorV1';
* 'pcontrolRawLopIsPinned', 'pcontrolRawLopIsPinnedWithDescriptor'.

Optimization notes:

* Known 32-byte hashes (@remaining_schedule_hash@,
  @signer_frontier_commitment@, @resolution_schedule_hash@) are encoded
  directly with @"\x58\x20"@ after length validation, and the empty-pending
  sentinel @"\x00"@ emits @"\x41\x00"@ directly.
* 'pcontrolNoPendingIsBoundWithPrefix' and
  'pcontrolRawIsBoundWithPrefixAndDescriptor' pass the pre-encoded 4-field
  envelope prefix (@compact_cbor .. context_cbor@) to their continuations so
  validators that advance a control never re-encode those 4 byte strings.
* 'pcontrolRawLopIsPinnedWithDescriptor' reads items 2, 3, 4 of the LOP frame
  in a single list walk via 'pats'.
-}
module Midgard.FaultProof.ValidationMachine.ResolveInputsControl (
  -- * Types
  ResolveInputsControlRaw (..),
  PendingRaw (..),

  -- * Raw control codec & no-pending binding
  pcontrolRawFromWitness,
  pencodeControlRaw,
  pcontrolNoPendingFromWitness,
  pcontrolNoPendingIsBoundWithPrefix,

  -- * Pending record codec & pending binding
  pencodePendingRaw,
  pencodePending,
  ppendingRawFromCbor,
  pcontrolRawIsBound,
  pcontrolRawIsBoundWithDescriptor,
  pcontrolRawIsBoundWithPrefixAndDescriptor,

  -- * Pending tail-splice & LOP scalar pinning
  psplicePendingSuccessorV1,
  pcontrolRawLopIsPinned,
  pcontrolRawLopIsPinnedWithDescriptor,
) where

import Midgard.FaultProof.ValidationMachine.Shared (pdefiniteBytes)
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  presolutionScheduleNodeHash,
  pserInt,
 )
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag, phashValidationContext)
import Midgard.Lib.Cbor.Deserialise (envelopeBound, pdecode)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstrFields,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Proof.Raw (PFrame)
import Midgard.Lib.NativeTx.Compact.Source (ptxProofCommitmentV1)
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..), pdecodeMidgardTxInputCbor)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Types -----------------------------------------------------------------------

-- | @resolve_inputs_control_v1.ResolveInputsControlRawV1@ (10 fields).
data ResolveInputsControlRaw s = ResolveInputsControlRaw
  { rcrCompactCbor :: Term s PByteString
  , rcrWsCbor :: Term s PByteString
  , rcrLengthsCbor :: Term s PByteString
  , rcrContextCbor :: Term s PByteString
  , rcrCursor :: Term s PInteger
  , rcrRemSchedHash :: Term s PByteString
  , rcrSignerCount :: Term s PInteger
  , rcrSignerFrontierComm :: Term s PByteString
  , rcrPendingCbor :: Term s PByteString
  , rcrResSchedHash :: Term s PByteString
  }

-- | @resolve_inputs_control_v1.PendingRawV1@ (6 fields).
data PendingRaw s = PendingRaw
  { prSourceKind :: Term s PInteger
  , prItemIndex :: Term s PInteger
  , prKey :: Term s PByteString
  , prNextSchedHash :: Term s PByteString
  , prDescriptorCbor :: Term s PByteString
  , prOutputProofCbor :: Term s PByteString
  }

-- Shared helpers --------------------------------------------------------------

catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

pencodePrefix4 :: ResolveInputsControlRaw s -> Term s PByteString
pencodePrefix4 c =
  catBS
    [ pdefiniteBytes # c.rcrCompactCbor
    , pdefiniteBytes # c.rcrWsCbor
    , pdefiniteBytes # c.rcrLengthsCbor
    , pdefiniteBytes # c.rcrContextCbor
    ]

-- | Encode a 10-field raw control given pre-encoded @prefix4@ and @pendingEncoded@.
pencodeControlFromPrefix ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
pencodeControlFromPrefix prefix4 cursor remSched sigCnt sigComm pendingEnc resSched =
  catBS
    [ pconstant "\x8a"
    , prefix4
    , pserInt # cursor
    , pconstant "\x58\x20"
    , remSched
    , pserInt # sigCnt
    , pconstant "\x58\x20"
    , sigComm
    , pendingEnc
    , pconstant "\x58\x20"
    , resSched
    ]

-- Raw control codec & no-pending binding --------------------------------------

-- | @resolve_inputs_control_v1.control_raw_from_witness@.
pcontrolRawFromWitness ::
  Term s PByteString ->
  (ResolveInputsControlRaw s -> Term s r) ->
  Term s r
pcontrolRawFromWitness witnessCbor k =
  pfieldsN 10 (pasList # (pdecode # pconstant envelopeBound # witnessCbor)) $ \case
    [cD, wsD, lenD, ctxD, curD, remD, scD, sfD, pendD, schedD] -> \more ->
      pnoMore more $
        k
          ResolveInputsControlRaw
            { rcrCompactCbor = pasByteStr # cD
            , rcrWsCbor = pasByteStr # wsD
            , rcrLengthsCbor = pasByteStr # lenD
            , rcrContextCbor = pasByteStr # ctxD
            , rcrCursor = pasInt # curD
            , rcrRemSchedHash = pasByteStr # remD
            , rcrSignerCount = pasInt # scD
            , rcrSignerFrontierComm = pasByteStr # sfD
            , rcrPendingCbor = pasByteStr # pendD
            , rcrResSchedHash = pasByteStr # schedD
            }
    _ -> \_ -> perror

-- | @resolve_inputs_control_v1.encode_control_raw@.
pencodeControlRaw :: ResolveInputsControlRaw s -> Term s PByteString
pencodeControlRaw c =
  plet c.rcrCursor $ \cursor ->
    plet c.rcrRemSchedHash $ \remSched ->
      plet c.rcrSignerCount $ \sigCnt ->
        plet c.rcrSignerFrontierComm $ \sigComm ->
          plet c.rcrResSchedHash $ \resSched ->
            pguard
              ( 0 #<= cursor
                  #&& plengthBS # remSched #== 32
                  #&& 0 #<= sigCnt
                  #&& plengthBS # sigComm #== 32
                  #&& plengthBS # resSched #== 32
              )
              $ pencodeControlFromPrefix (pencodePrefix4 c) cursor remSched sigCnt sigComm (pdefiniteBytes # c.rcrPendingCbor) resSched

-- | @resolve_inputs_control_v1.control_no_pending_from_witness@.
pcontrolNoPendingFromWitness ::
  Term s PByteString ->
  (ResolveInputsControlRaw s -> Term s r) ->
  Term s r
pcontrolNoPendingFromWitness witnessCbor k =
  pcontrolRawFromWitness witnessCbor $ \c ->
    pguard (c.rcrPendingCbor #== pconstant "\x00") (k c)

{- | @resolve_inputs_control_v1.control_no_pending_is_bound@, passing the
pre-encoded 4-field envelope prefix @compact..context@ to @k@ so successor
encoders avoid re-encoding those 4 byte strings.
-}
pcontrolNoPendingIsBoundWithPrefix ::
  Term s PData ->
  Term s PData ->
  ResolveInputsControlRaw s ->
  (Term s PByteString -> Term s PBool) ->
  Term s PBool
pcontrolNoPendingIsBoundWithPrefix preD witnessD c k =
  pats [3, 4, 5] (pconstrFields preD) $ \case
    [txCommD, ctxHashD, srcKindD] ->
      plet c.rcrCursor $ \cursor ->
        plet c.rcrRemSchedHash $ \remSched ->
          plet c.rcrSignerCount $ \sigCnt ->
            plet c.rcrSignerFrontierComm $ \sigComm ->
              plet c.rcrResSchedHash $ \resSched ->
                c.rcrPendingCbor #== pconstant "\x00"
                  #&& ptxProofCommitmentV1 (pconstrTag srcKindD) c.rcrCompactCbor c.rcrWsCbor c.rcrLengthsCbor #== pasByteStr # txCommD
                  #&& phashValidationContext c.rcrContextCbor #== pasByteStr # ctxHashD
                  #&& plengthBS # remSched #== 32
                  #&& plengthBS # resSched #== 32
                  #&& (1 #< cursor #|| remSched #== resSched)
                  #&& 0 #<= sigCnt
                  #&& plengthBS # sigComm #== 32
                  #&& 0 #<= cursor
                  #&& plet
                    (pencodePrefix4 c)
                    ( \prefix4 ->
                        pasByteStr # pat 0 (pconstrFields witnessD)
                          #== pencodeControlFromPrefix prefix4 cursor remSched sigCnt sigComm (pconstant "\x41\x00") resSched
                          #&& k prefix4
                    )
    _ -> perror

-- Pending record codec & pending binding --------------------------------------

-- | @resolve_inputs_control_v1.encode_pending_raw@.
pencodePendingRaw ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
pencodePendingRaw srcKind itemIdx key nextSched descCbor outProofCbor =
  catBS
    [ pconstant "\x86"
    , pserInt # srcKind
    , pserInt # itemIdx
    , pdefiniteBytes # key
    , pdefiniteBytes # nextSched
    , pdefiniteBytes # descCbor
    , pdefiniteBytes # outProofCbor
    ]

-- | @resolve_inputs_control_v1.encode_pending@.
pencodePending :: PendingRaw s -> Term s PByteString
pencodePending p =
  pencodePendingRaw p.prSourceKind p.prItemIndex p.prKey p.prNextSchedHash p.prDescriptorCbor p.prOutputProofCbor

-- | @resolve_inputs_control_v1.pending_raw_from_cbor@.
ppendingRawFromCbor ::
  Term s PByteString ->
  (PendingRaw s -> Term s r) ->
  Term s r
ppendingRawFromCbor pendingCborTerm k =
  plet pendingCborTerm $ \pendingCbor ->
    pguard (pinvert (pendingCbor #== pconstant "\x00")) $
      pfieldsN 6 (pasList # (pdecode # pconstant envelopeBound # pendingCbor)) $ \case
        [skD, iiD, keyD, nextD, descD, proofD] -> \more ->
          pnoMore more $
            k
              PendingRaw
                { prSourceKind = pasInt # skD
                , prItemIndex = pasInt # iiD
                , prKey = pasByteStr # keyD
                , prNextSchedHash = pasByteStr # nextD
                , prDescriptorCbor = pasByteStr # descD
                , prOutputProofCbor = pasByteStr # proofD
                }
        _ -> \_ -> perror

{- | @resolve_inputs_control_v1.control_raw_is_bound_with_descriptor@, handing
the pre-encoded @prefix4@ (@compact..context@) to @k@ for successor reuse.
-}
pcontrolRawIsBoundWithPrefixAndDescriptor ::
  Term s PData ->
  Term s PData ->
  ResolveInputsControlRaw s ->
  PendingRaw s ->
  PCommitment s ->
  (Term s PByteString -> Term s PBool) ->
  Term s PBool
pcontrolRawIsBoundWithPrefixAndDescriptor preD witnessD c p desc k =
  pdecodeMidgardTxInputCbor p.prKey $ \inp ->
    pats [3, 4, 5] (pconstrFields preD) $ \case
      [txCommD, ctxHashD, srcKindD] ->
        plet c.rcrCursor $ \cursor ->
          plet c.rcrRemSchedHash $ \remSched ->
            plet c.rcrSignerCount $ \sigCnt ->
              plet c.rcrSignerFrontierComm $ \sigComm ->
                plet c.rcrResSchedHash $ \resSched ->
                  plet c.rcrPendingCbor $ \pendCbor ->
                    plet p.prSourceKind $ \pSrcKind ->
                      pendCbor #== pencodePending p
                        #&& ptxProofCommitmentV1 (pconstrTag srcKindD) c.rcrCompactCbor c.rcrWsCbor c.rcrLengthsCbor #== pasByteStr # txCommD
                        #&& phashValidationContext c.rcrContextCbor #== pasByteStr # ctxHashD
                        #&& plengthBS # remSched #== 32
                        #&& plengthBS # resSched #== 32
                        #&& (1 #< cursor #|| remSched #== resSched)
                        #&& 0 #<= sigCnt
                        #&& plengthBS # sigComm #== 32
                        #&& 0 #< cursor
                        #&& (pSrcKind #== 0 #|| pSrcKind #== 1)
                        #&& presolutionScheduleNodeHash # pSrcKind # p.prItemIndex # p.prKey # p.prNextSchedHash #== remSched
                        #&& inp.inputOutputIndex #== desc.outputIndex
                        #&& plet
                          (pencodePrefix4 c)
                          ( \prefix4 ->
                              pasByteStr # pat 0 (pconstrFields witnessD)
                                #== pencodeControlFromPrefix prefix4 cursor remSched sigCnt sigComm (pdefiniteBytes # pendCbor) resSched
                                #&& k prefix4
                          )
      _ -> perror

-- | @resolve_inputs_control_v1.control_raw_is_bound_with_descriptor@.
pcontrolRawIsBoundWithDescriptor ::
  Term s PData ->
  Term s PData ->
  ResolveInputsControlRaw s ->
  PendingRaw s ->
  PCommitment s ->
  Term s PBool
pcontrolRawIsBoundWithDescriptor preD witnessD c p desc =
  pcontrolRawIsBoundWithPrefixAndDescriptor preD witnessD c p desc (\_ -> pconstant True)

-- | @resolve_inputs_control_v1.control_raw_is_bound@.
pcontrolRawIsBound ::
  Term s PData ->
  Term s PData ->
  ResolveInputsControlRaw s ->
  PendingRaw s ->
  Term s PBool
pcontrolRawIsBound preD witnessD c p =
  pmatch (pdecodeCommitment # p.prDescriptorCbor) $ \desc ->
    pcontrolRawIsBoundWithDescriptor preD witnessD c p desc

-- Pending tail-splice & LOP scalar pinning ------------------------------------

-- | @resolve_inputs_control_v1.splice_pending_successor_v1@.
psplicePendingSuccessorV1 ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PByteString :--> PByteString)
psplicePendingSuccessorV1 = phoistAcyclic $ plam $ \witnessCbor pendingCbor oldProofCbor nextProofCbor ->
  plet (pdefiniteBytes # oldProofCbor) $ \oldItem ->
    plet (plengthBS # oldItem) $ \oldItemLen ->
      plet (plengthBS # pendingCbor - oldItemLen) $ \itemOff ->
        pguard (0 #<= itemOff #&& psliceBS # itemOff # oldItemLen # pendingCbor #== oldItem) $
          plet (psliceBS # 0 # itemOff # pendingCbor <> pdefiniteBytes # nextProofCbor) $ \newPending ->
            plet (pdefiniteBytes # pendingCbor) $ \oldField ->
              plet (plengthBS # oldField) $ \oldFieldLen ->
                plet (plengthBS # witnessCbor - oldFieldLen - 34) $ \fieldOff ->
                  pguard (0 #<= fieldOff #&& psliceBS # fieldOff # oldFieldLen # witnessCbor #== oldField) $
                    catBS
                      [ psliceBS # 0 # fieldOff # witnessCbor
                      , pdefiniteBytes # newPending
                      , psliceBS # (fieldOff + oldFieldLen) # 34 # witnessCbor
                      ]

-- | @resolve_inputs_control_v1.control_raw_lop_is_pinned_with_descriptor@.
pcontrolRawLopIsPinnedWithDescriptor :: Term s PFrame -> PCommitment s -> Term s PBool
pcontrolRawLopIsPinnedWithDescriptor frame desc =
  pats [2, 3, 4] (pto frame) $ \case
    [idxD, lenD, commD] ->
      pasInt # idxD #== desc.outputIndex
        #&& pasInt # lenD #== desc.totalLength
        #&& pasByteStr # commD #== desc.itemCommitment
    _ -> perror

-- | @resolve_inputs_control_v1.control_raw_lop_is_pinned@.
pcontrolRawLopIsPinned :: Term s PFrame -> Term s PByteString -> Term s PBool
pcontrolRawLopIsPinned frame descCbor =
  pmatch (pdecodeCommitment # descCbor) $ \desc ->
    pcontrolRawLopIsPinnedWithDescriptor frame desc
