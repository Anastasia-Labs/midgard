{- | Validation-machine @InputSets@ phase verifiers (P096): ports 100% of
@onchain/aiken/lib/midgard/validation-machine/input-sets.ak@ (362/362 lines):

* 'pverifyInputSetsEmptySemanticsV1'
* 'pverifyInputSetsItemSemanticsV1'
* 'pverifyInputSets'

Optimization notes:
* Fields 0 (spend inputs) and 1 (reference inputs) are fixed-stride §5.3 fields
  (stride 40, 38-byte payload under @58 26@), so opening the tail item directly
  through 'pmaterialisedFieldPreimage' with the already-authenticated commitment
  from 'pverifyTxProofSourceV1' avoids re-hashing the witness set and avoids
  linking the variable-width envelope walk and item-skip machinery.
* Checking @encode_midgard_tx_input(decode_midgard_tx_input_cbor(key)) == key@
  on a 38-byte fixed-stride payload reduces to @82 58 20@ at offset 0 and @19@
  at offset 35, matching Aiken's fail-on-malformed behaviour without re-encoding.
* Hand-off into @Signatures@ uses the exact constant CBOR suffix for a fresh
  stage-0 scan (@stage=0, seen=0, prev="", signers=0, peaks=[], first_inv=-1@)
  so @input_sets_item_semantic_v1@ does not link frontier codecs.
-}
module Midgard.FaultProof.ValidationMachine.InputSets (
  -- * Rejection reason tags (@rejection_reason_v1@)
  reasonEmptyInputs,
  reasonDuplicateInput,
  reasonValidityIntervalMalformed,

  -- * InputSets verifiers (@validation_machine/input_sets@ 100%)
  pverifyInputSetsEmptySemanticsV1,
  pverifyInputSetsItemSemanticsV1,
) where

import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.Shared (
  pdefiniteBytes,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxTxSizeDerivedCollectionItemCount,
  pvalidityIntervalIsMalformed,
  unsetReasonCoordinate,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  InputSetsControl (..),
  pinputSetsControlFromWitness,
  pinputSetsControlIsBound,
  presolutionScheduleNodeHash,
  pserInts,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashWorkWitness,
  phaseInputSets,
  phaseSignatures,
 )
import Midgard.Lib.Data (
  pats,
  pconstrFields,
  pfieldsN,
  pguard,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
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
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))

-- Rejection reason tags (@rejection_reason_v1@) -------------------------------

reasonEmptyInputs, reasonDuplicateInput, reasonValidityIntervalMalformed :: Integer
reasonEmptyInputs = 2
reasonDuplicateInput = 3
reasonValidityIntervalMalformed = 4

pduplicateInputReason :: Term s PData
pduplicateInputReason =
  pconstant
    ( Constr
        reasonDuplicateInput
        [ I unsetReasonCoordinate
        , I unsetReasonCoordinate
        , I unsetReasonCoordinate
        , I unsetReasonCoordinate
        ]
    )

-- Fixed-stride tail opener for fields 0 and 1 (stride 40, payload 38) ---------

popenInputTailByCommitment ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
popenInputTailByCommitment door txId expected fieldIndex seen carriage k =
  plet
    ( pmaterialisedFieldPreimage
        (Commitment txId expected)
        fieldIndex
        carriage
        door.mfdReferenceInputs
        door.mfdCertificatePolicyId
    )
    $ \bytes ->
      plet (plengthBS # bytes) $ \total ->
        pguard (total #<= pconstant maxTransactionAggregateFieldBytes) $
          pdecodeArrayHeader bytes $ \headerLen countTerm ->
            plet countTerm $ \count ->
              pguard (headerLen + 40 * count #== total) $
                plet (count - seen - 1) $ \idx ->
                  pguard (0 #<= idx #&& idx #< count) $
                    plet (headerLen + 40 * idx) $ \itemOffset ->
                      pguard (pbytesAre bytes itemOffset "\x58\x26") $
                        k count (psliceBS # (itemOffset + 2) # 38 # bytes)

-- Empty spend-inputs step (@input-sets.ak:29-48@) -----------------------------

pverifyInputSetsEmptyWithControl ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  InputSetsControl s ->
  Term s PBool
pverifyInputSetsEmptyWithControl pre witness claimedSucc control =
  pats [2, 5] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD] ->
      pverifyTxProofSourceV1
        (pconstrTag preSrcKindD)
        (pasByteStr # preTxIdD)
        control.iscCompactCbor
        control.iscWitnessSetCompactCbor
        control.iscFieldPreimageLengthsCbor
        $ \view _ ->
          pinputSetsControlIsBound pre witness control view
            #&& control.iscSpendCount #== 0
            #&& control.iscSpendSeen #== 0
            #&& control.iscReferenceSeen #== 0
            #&& prejectedSuccessorIsExact # pre # claimedSucc # pconstant (Constr reasonEmptyInputs [])
    _ -> perror

-- Merge item step (@input-sets.ak:50-321@) ------------------------------------

pverifyInputSetsItemWithControl ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  InputSetsControl s ->
  Term s PData ->
  Term s PBool
pverifyInputSetsItemWithControl door pre witness claimedSucc control carriage =
  pats [2, 5, 8] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD, prePcD] ->
      plet (pasByteStr # preTxIdD) $ \txId ->
        pverifyTxProofSourceV1
          (pconstrTag preSrcKindD)
          txId
          control.iscCompactCbor
          control.iscWitnessSetCompactCbor
          control.iscFieldPreimageLengthsCbor
          $ \view ws ->
            let spendCount = control.iscSpendCount
                refCount = control.iscReferenceCount
                spendSeen = control.iscSpendSeen
                refSeen = control.iscReferenceSeen
                lastKey = control.iscLastKey
                cachedOtherHead = control.iscCachedOtherHead
             in plet
                  ( pif
                      (lastKey #== pconstant "")
                      (pif (cachedOtherHead #== pconstant "") 0 1)
                      ( pif
                          (control.iscLastField #== 0)
                          (pif (spendSeen #< spendCount) 0 1)
                          (pif (refSeen #< refCount) 1 0)
                      )
                  )
                  $ \field ->
                    plet (pif (field #== 0) view.body.spendInputsHash view.body.referenceInputsHash) $ \fieldComm ->
                      plet (pif (field #== 0) spendSeen refSeen) $ \seen ->
                        popenInputTailByCommitment door txId fieldComm field seen carriage $ \itemCount key ->
                          plet (pif (field #== 0) spendCount refCount) $ \priorCount ->
                            plet (pif (field #== 0) itemCount spendCount) $ \nextSpendCount ->
                              plet (pif (field #== 0) refCount itemCount) $ \nextRefCount ->
                                plet (cachedOtherHead #< key) $ \isGreater ->
                                  plet (key #== cachedOtherHead) $ \isEqual ->
                                    plet (pif isGreater key cachedOtherHead) $ \consumed ->
                                      plet
                                        ( plam $ \nSpendSeen nRefSeen nLastKey nLastField nLastItem nCachedHead nSchedHash ->
                                            pif
                                              ( 0 #< nextSpendCount
                                                  #&& 0 #<= nextRefCount
                                                  #&& nSpendSeen #== nextSpendCount
                                                  #&& nRefSeen #== nextRefCount
                                              )
                                              ( pif
                                                  (pvalidityIntervalIsMalformed # view.body.validityIntervalStart # view.body.validityIntervalEnd)
                                                  (prejectedSuccessorIsExact # pre # claimedSucc # pconstant (Constr reasonValidityIntervalMalformed []))
                                                  ( pats [7, 9] (pconstrFields claimedSucc) $ \case
                                                      [postPhaseD, postWorkRootD] ->
                                                        pconstrTag postPhaseD #== pconstant phaseSignatures
                                                          #&& ( pasByteStr # postWorkRootD
                                                                  #== phashWorkWitness
                                                                    # pconstant phaseSignatures
                                                                    # (pasInt # prePcD + 1)
                                                                    # ( plet pdefiniteBytes $ \db ->
                                                                          let txPrefix =
                                                                                (db # control.iscCompactCbor <> db # control.iscWitnessSetCompactCbor)
                                                                                  <> (db # control.iscFieldPreimageLengthsCbor <> db # control.iscContextCbor)
                                                                              addrByte = pif (ws.addrTxWitsHash #== pconstant emptyFieldCommitment) (pconstant "\x00") (pconstant "\x20")
                                                                              reqByte = pif (view.body.requiredSignersHash #== pconstant emptyFieldCommitment) (pconstant "\x00") (pconstant "\x20")
                                                                           in (pconstant "\x8e" <> txPrefix <> pconstant "\x58\x20" <> nSchedHash)
                                                                                <> (pconstant "\x00" <> addrByte <> reqByte <> pconstant "\x00\x00\x40\x00\x80\x20")
                                                                      )
                                                              )
                                                      _ -> perror
                                                  )
                                              )
                                              ( pats [7, 9] (pconstrFields claimedSucc) $ \case
                                                  [postPhaseD, postWorkRootD] ->
                                                    pconstrTag postPhaseD #== pconstant phaseInputSets
                                                      #&& ( pasByteStr # postWorkRootD
                                                              #== phashWorkWitness
                                                                # pconstant phaseInputSets
                                                                # (pasInt # prePcD + 1)
                                                                # ( plet pdefiniteBytes $ \db ->
                                                                      let txPrefix =
                                                                            (db # control.iscCompactCbor <> db # control.iscWitnessSetCompactCbor)
                                                                              <> (db # control.iscFieldPreimageLengthsCbor <> db # control.iscContextCbor)
                                                                       in (pconstant "\x8d" <> txPrefix)
                                                                            <> ( (pserInts [nextSpendCount, nextRefCount, nSpendSeen, nRefSeen] <> db # nLastKey)
                                                                                   <> (pserInts [nLastField, nLastItem] <> db # nCachedHead <> pconstant "\x58\x20" <> nSchedHash)
                                                                               )
                                                                  )
                                                          )
                                                  _ -> perror
                                              )
                                        )
                                        $ \successor ->
                                          pinputSetsControlIsBound pre witness control view
                                            #&& spendCount #/= 0
                                            #&& (priorCount #== (-1) #|| priorCount #== itemCount)
                                            #&& itemCount #<= pconstant maxTxSizeDerivedCollectionItemCount
                                            #&& pguard
                                              (pbytesAre key 0 "\x82\x58\x20" #&& pbyteAt key 35 #== 25)
                                              ( pif
                                                  (lastKey #== pconstant "" #&& cachedOtherHead #== pconstant "" #&& refCount #/= 0)
                                                  (successor # 0 # 0 # pconstant "" # (-1) # (-1) # key # control.iscResolutionScheduleHash)
                                                  ( pif
                                                      (isEqual #|| consumed #== lastKey)
                                                      (prejectedSuccessorIsExact # pre # claimedSucc # pduplicateInputReason)
                                                      ( plet (pif isGreater field (1 - field)) $ \consumedField ->
                                                          plet (pif (consumedField #== 0) (spendSeen + 1) spendSeen) $ \nextSpendSeen ->
                                                            plet (pif (consumedField #== 0) refSeen (refSeen + 1)) $ \nextRefSeen ->
                                                              plet (pif (consumedField #== 0) nextSpendCount nextRefCount) $ \consumedCount ->
                                                                plet (pif (consumedField #== 0) nextSpendSeen nextRefSeen) $ \consumedSeen ->
                                                                  plet (consumedCount - consumedSeen) $ \consumedItem ->
                                                                    successor
                                                                      # nextSpendSeen
                                                                      # nextRefSeen
                                                                      # consumed
                                                                      # consumedField
                                                                      # consumedItem
                                                                      # pif
                                                                        (consumedSeen #== consumedCount)
                                                                        (pconstant "")
                                                                        (pif isGreater cachedOtherHead key)
                                                                      # (presolutionScheduleNodeHash # consumedField # consumedItem # consumed # control.iscResolutionScheduleHash)
                                                      )
                                                  )
                                              )
    _ -> perror

-- Public entrypoints (@input-sets.ak:323-362@) --------------------------------

-- | @validation_machine/input_sets.verify_input_sets_empty_semantics_v1@.
pverifyInputSetsEmptySemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyInputSetsEmptySemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      pinputSetsControlFromWitness (pasByteStr # workWitnessD) $ \control ->
        pverifyInputSetsEmptyWithControl pre witness claimedSucc control
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @validation_machine/input_sets.verify_input_sets_item_semantics_v1@.
pverifyInputSetsItemSemanticsV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyInputSetsItemSemanticsV1 door pre witness carriage =
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      pinputSetsControlFromWitness (pasByteStr # workWitnessD) $ \control ->
        pverifyInputSetsItemWithControl door pre witness claimedSucc control carriage
    _ -> \_ -> error "pfieldsN 2 binds two fields"
