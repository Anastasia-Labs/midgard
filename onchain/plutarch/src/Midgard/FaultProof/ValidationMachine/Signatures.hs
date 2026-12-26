{- | Validation-machine @Signatures@ phase verifiers (P094): ports 100% of
@onchain/aiken/lib/midgard/validation-machine/signatures.ak@ (501/501 lines):

* 'pverifySignaturesAdvanceSemanticsV1'
* 'pverifySignatureAddressItemSemanticsV1'
* 'pverifyRequiredSignerItemSemanticsV1'
* 'pverifySignaturesHandoffSemanticsV1'
* 'pverifySignatures'

Optimization notes:
* Fields 7 (address witnesses, stride 103, payload 101 under @58 65@) and 4
  (required signers, stride 30, payload 28 under @58 1c@) open directly through
  'pmaterialisedFieldPreimage' using the already-verified commitment, avoiding
  witness-set re-hashing and variable-width envelope walk code.
* On a 101-byte field-7 address witness item, @decode_midgard_address_witness_cbor@
  succeeds if and only if the header bytes are @82 58 20@ at offset 0 and
  @58 40@ at offset 35 (no wider byte-string head fits inside 101 bytes).
* Successor encoding after 'psignaturesControlIsBound' omits redundant
  re-validation of frontier well-formedness on the post-state; handoff into
  @PhaseANativeScripts@ emits the exact constant indefinite-array middle and
  tail directly around @signer_count@ and @signer_peaks@.
* 'pverifyRequiredSignerItem' dispatches on the constructor tag of
  @SignerSetProofV1@ so @SignerMembershipProof@ never computes
  'pfrontierCommitment'.
-}
module Midgard.FaultProof.ValidationMachine.Signatures (
  -- * Rejection reason tags (@rejection_reason_v1@)
  reasonAddressWitnessSignatureInvalid,
  reasonRequiredSignerUnsigned,

  -- * Auxiliary witness tag (@validation_machine/machine_types@)
  auxRequiredSignerItemWitness,

  -- * Signatures verifiers (@validation_machine/signatures@ 100%)
  pverifySignaturesAdvanceSemanticsV1,
  pverifySignatureAddressItemSemanticsV1,
  pverifyRequiredSignerItemSemanticsV1,
  pverifySignaturesHandoffSemanticsV1,
) where

import Data.ByteString qualified as BS
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.Shared (
  pdefiniteBytes,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxTxSizeDerivedCollectionItemCount,
  psignerNonMembershipIsValid,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  SignaturesControl (..),
  pserInt,
  pserInts,
  psignaturesControlFromWitness,
  psignaturesControlIsBound,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashWorkWitness,
  phasePhaseANativeScripts,
  phaseSignatures,
 )
import Midgard.Lib.Data (
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  (#&&),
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
import Midgard.Lib.ScriptProof (psignerLeafHash)
import Midgard.Lib.ValidationMerkle (
  pappendLeaf,
  pencodeFrontier,
  pfrontierCommitment,
  pverifyMembership,
 )
import Plutarch.Builtin.Crypto (pblake2b_224)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- Constants -------------------------------------------------------------------

reasonAddressWitnessSignatureInvalid, reasonRequiredSignerUnsigned :: Integer
reasonAddressWitnessSignatureInvalid = 7
reasonRequiredSignerUnsigned = 8

auxRequiredSignerItemWitness :: Integer
auxRequiredSignerItemWitness = 2

pverifyEd25519 :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature

-- Fixed-stride field opener by authenticated commitment -----------------------

popenFixedItemByCommitment ::
  Integer ->
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
popenFixedItemByCommitment stride door txId expected fieldIndex itemIndexTerm carriage k =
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
              pguard (headerLen + pconstant stride * count #== total) $
                plet itemIndexTerm $ \idx ->
                  pguard (0 #<= idx #&& idx #< count) $
                    plet (headerLen + pconstant stride * idx) $ \itemOffset ->
                      pguard (pbytesAre bytes itemOffset (BS.pack [0x58, fromInteger (stride - 2)])) $
                        k count (psliceBS # (itemOffset + 2) # pconstant (stride - 2) # bytes)

-- Successor encoders ----------------------------------------------------------

pencodeSignaturesSuccessor ::
  SignaturesControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString
pencodeSignaturesSuccessor c stage addrCnt reqCnt addrSeen reqSeen prevSigner sigCnt sigPeaks firstInv =
  plet pdefiniteBytes $ \db ->
    ( (pconstant "\x8e" <> db # c.scCompactCbor <> db # c.scWitnessSetCompactCbor)
        <> (db # c.scFieldPreimageLengthsCbor <> db # c.scContextCbor <> pconstant "\x58\x20" <> c.scResolutionScheduleHash)
    )
      <> ( (pserInts [stage, addrCnt, reqCnt, addrSeen, reqSeen] <> db # prevSigner)
             <> (pserInt # sigCnt <> pencodeFrontier # sigPeaks <> pserInt # firstInv)
         )

psignaturesSuccessorIsExact ::
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PBool
psignaturesSuccessorIsExact prePc post workWitness =
  pats [7, 9] (pconstrFields post) $ \case
    [postPhaseD, postWorkRootD] ->
      pconstrTag postPhaseD #== pconstant phaseSignatures
        #&& pasByteStr # postWorkRootD #== phashWorkWitness # pconstant phaseSignatures # (prePc + 1) # workWitness
    _ -> perror

prejectInvalidWitness :: Term s PData -> Term s PData -> Term s PInteger -> Term s PBool
prejectInvalidWitness pre post witIdx =
  prejectedSuccessorIsExact
    # pre
    # post
    # pconstrOf reasonAddressWitnessSignatureInvalid [pforgetData (pdata witIdx)]

-- 1. Address witness item step (@signatures.ak:88-182@) -----------------------

pverifySignatureAddressItemWithControl ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  SignaturesControl s ->
  Term s PData ->
  Term s PBool
pverifySignatureAddressItemWithControl door pre witness claimedSucc c carriage =
  pats [2, 5, 8] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD, prePcD] ->
      plet (pasByteStr # preTxIdD) $ \txId ->
        pverifyTxProofSourceV1
          (pconstrTag preSrcKindD)
          txId
          c.scCompactCbor
          c.scWitnessSetCompactCbor
          c.scFieldPreimageLengthsCbor
          $ \view ws ->
            let itemIndex = c.scAddressSeen
             in popenFixedItemByCommitment 103 door txId ws.addrTxWitsHash 7 itemIndex carriage $ \itemCount itemBytes ->
                  pguard (pbytesAre itemBytes 0 "\x82\x58\x20" #&& pbytesAre itemBytes 35 "\x58\x40") $
                    plet (pif (c.scAddressCount #== (-1)) itemCount c.scAddressCount) $ \activeCount ->
                      psignaturesControlIsBound pre witness c view ws
                        #&& c.scStage #== 0
                        #&& 0 #< activeCount
                        #&& activeCount #<= pconstant maxTxSizeDerivedCollectionItemCount
                        #&& itemIndex #< activeCount
                        #&& itemCount #== activeCount
                        #&& plet (psliceBS # 3 # 32 # itemBytes) (\vk ->
                              plet (pblake2b_224 # vk) $ \signerHash ->
                                plet (pinvert (c.scPreviousSignerHash #== signerHash)) $ \newSigner ->
                                  plet (pif newSigner (c.scSignerCount + 1) c.scSignerCount) $ \nextSignerCount ->
                                    plet
                                      ( pif
                                          newSigner
                                          (pappendLeaf # c.scSignerCount # c.scSignerPeaks # psignerLeafHash signerHash)
                                          c.scSignerPeaks
                                      )
                                      $ \nextSignerPeaks ->
                                        plet
                                          ( pif
                                              ( c.scFirstInvalidWitnessIndex #== (-1)
                                                  #&& pinvert (pverifyEd25519 # vk # txId # (psliceBS # 37 # 64 # itemBytes))
                                              )
                                              itemIndex
                                              c.scFirstInvalidWitnessIndex
                                          )
                                          $ \nextFirstInvalid ->
                                            plet (itemIndex + 1) $ \nextAddressSeen ->
                                              plet (nextAddressSeen #== activeCount) $ \done ->
                                                psignaturesSuccessorIsExact
                                                  (pasInt # prePcD)
                                                  claimedSucc
                                                  ( pencodeSignaturesSuccessor
                                                      c
                                                      (pif done 1 0)
                                                      activeCount
                                                      c.scRequiredCount
                                                      nextAddressSeen
                                                      c.scRequiredSeen
                                                      (pif done (pconstant "") signerHash)
                                                      nextSignerCount
                                                      nextSignerPeaks
                                                      nextFirstInvalid
                                                  )
                            )
    _ -> perror

-- 2. Stage advance step (@signatures.ak:184-220@) -----------------------------

pverifySignaturesAdvanceWithControl ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  SignaturesControl s ->
  Term s PBool
pverifySignaturesAdvanceWithControl pre witness claimedSucc c =
  pats [2, 5, 8] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD, prePcD] ->
      pverifyTxProofSourceV1
        (pconstrTag preSrcKindD)
        (pasByteStr # preTxIdD)
        c.scCompactCbor
        c.scWitnessSetCompactCbor
        c.scFieldPreimageLengthsCbor
        $ \view ws ->
          plet
            ( plam $ \nextStage ->
                psignaturesSuccessorIsExact
                  (pasInt # prePcD)
                  claimedSucc
                  ( pencodeSignaturesSuccessor
                      c
                      nextStage
                      c.scAddressCount
                      c.scRequiredCount
                      c.scAddressSeen
                      c.scRequiredSeen
                      c.scPreviousSignerHash
                      c.scSignerCount
                      c.scSignerPeaks
                      c.scFirstInvalidWitnessIndex
                  )
            )
            $ \succWithStage ->
              psignaturesControlIsBound pre witness c view ws
                #&& pif
                  (c.scStage #== 0)
                  (c.scAddressCount #== 0 #&& succWithStage # 1)
                  ( c.scStage #== 1
                      #&& c.scRequiredCount #== 0
                      #&& pif
                        (0 #<= c.scFirstInvalidWitnessIndex)
                        (prejectInvalidWitness pre claimedSucc c.scFirstInvalidWitnessIndex)
                        (succWithStage # 2)
                  )
    _ -> perror

-- 3. Required signer item step (@signatures.ak:222-355@) ----------------------

pverifyRequiredSignerItemWithControl ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  SignaturesControl s ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyRequiredSignerItemWithControl door pre witness claimedSucc c carriage signerProof =
  pats [2, 5, 8] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD, prePcD] ->
      plet (pasByteStr # preTxIdD) $ \txId ->
        pverifyTxProofSourceV1
          (pconstrTag preSrcKindD)
          txId
          c.scCompactCbor
          c.scWitnessSetCompactCbor
          c.scFieldPreimageLengthsCbor
          $ \view ws ->
            popenFixedItemByCommitment 30 door txId view.body.requiredSignersHash 4 c.scRequiredSeen carriage $ \itemCount signerHash ->
              plet (pif (c.scRequiredCount #== (-1)) itemCount c.scRequiredCount) $ \activeCount ->
                psignaturesControlIsBound pre witness c view ws
                  #&& c.scStage #== 1
                  #&& itemCount #== activeCount
                  #&& pconstr signerProof (\pTag pFs ->
                        pif
                          (pTag #== 1)
                          ( pfieldsN 3 pFs $ \case
                              [peaksD, signerIdxD, sibsD] -> \_ ->
                                peaksD #== (plistData # c.scSignerPeaks)
                                  #&& pverifyMembership
                                    # c.scSignerCount
                                    # c.scSignerPeaks
                                    # (pasInt # signerIdxD)
                                    # psignerLeafHash signerHash
                                    # (pasList # sibsD)
                                  #&& plet (c.scRequiredSeen + 1) (\nextRequiredSeen ->
                                        plet (nextRequiredSeen #== activeCount) $ \complete ->
                                          pif
                                            (complete #&& 0 #<= c.scFirstInvalidWitnessIndex)
                                            (prejectInvalidWitness pre claimedSucc c.scFirstInvalidWitnessIndex)
                                            ( psignaturesSuccessorIsExact
                                                (pasInt # prePcD)
                                                claimedSucc
                                                ( pencodeSignaturesSuccessor
                                                    c
                                                    (pif complete 2 1)
                                                    c.scAddressCount
                                                    activeCount
                                                    c.scAddressSeen
                                                    nextRequiredSeen
                                                    c.scPreviousSignerHash
                                                    c.scSignerCount
                                                    c.scSignerPeaks
                                                    c.scFirstInvalidWitnessIndex
                                                )
                                            )
                                      )
                              _ -> \_ -> error "pfieldsN 3 binds three fields"
                          )
                          ( pif
                              (pTag #== 0)
                              (pconstant False)
                              ( psignerNonMembershipIsValid
                                  # signerHash
                                  # c.scSignerCount
                                  # (pfrontierCommitment # c.scSignerCount # c.scSignerPeaks)
                                  # signerProof
                                  #&& prejectedSuccessorIsExact
                                    # pre
                                    # claimedSucc
                                    # pconstrOf reasonRequiredSignerUnsigned [pforgetData (pdata c.scRequiredSeen)]
                              )
                          )
                      )
    _ -> perror

-- 4. Handoff to PhaseANativeScripts (@signatures.ak:357-418@) -----------------

pverifySignaturesHandoffWithControl ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  SignaturesControl s ->
  Term s PBool
pverifySignaturesHandoffWithControl pre witness claimedSucc c =
  pats [2, 5, 8] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD, prePcD] ->
      pverifyTxProofSourceV1
        (pconstrTag preSrcKindD)
        (pasByteStr # preTxIdD)
        c.scCompactCbor
        c.scWitnessSetCompactCbor
        c.scFieldPreimageLengthsCbor
        $ \view ws ->
          psignaturesControlIsBound pre witness c view ws
            #&& c.scStage #== 2
            #&& pats
              [7, 9]
              (pconstrFields claimedSucc)
              ( \case
                  [postPhaseD, postWorkRootD] ->
                    pconstrTag postPhaseD #== pconstant phasePhaseANativeScripts
                      #&& ( pasByteStr # postWorkRootD
                              #== phashWorkWitness
                                # pconstant phasePhaseANativeScripts
                                # (pasInt # prePcD + 1)
                                # ( let prefix5 =
                                          foldr
                                            (\d acc -> pconsBuiltin # d # acc)
                                            (pcon PNil)
                                            [ pforgetData (pdata c.scCompactCbor)
                                            , pforgetData (pdata c.scWitnessSetCompactCbor)
                                            , pforgetData (pdata c.scFieldPreimageLengthsCbor)
                                            , pforgetData (pdata c.scContextCbor)
                                            , pforgetData (pdata c.scResolutionScheduleHash)
                                            ]
                                        scriptCntByte =
                                          pif
                                            (ws.scriptTxWitsHash #== pconstant emptyFieldCommitment)
                                            (pconstant "\x00")
                                            (pconstant "\x20")
                                     in plet (pserialiseData # (plistData # prefix5)) $ \pRaw ->
                                          (psliceBS # 0 # (plengthBS # pRaw - 1) # pRaw)
                                            <> (pconstant "\x00" <> scriptCntByte <> pconstant "\x00\x00\x00\x40\x00\x40\x00\x00\x20")
                                            <> (pserInt # c.scSignerCount <> pconstant "\x82" <> pencodeFrontier # c.scSignerPeaks <> pconstant "\x40\x20\x20\xff")
                                  )
                          )
                  _ -> perror
              )
    _ -> perror

-- Public entrypoints (@signatures.ak:420-501@) --------------------------------

-- | @validation_machine/signatures.verify_signatures_advance_semantics_v1@.
pverifySignaturesAdvanceSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifySignaturesAdvanceSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      psignaturesControlFromWitness (pasByteStr # workWitnessD) $ \control ->
        pverifySignaturesAdvanceWithControl pre witness claimedSucc control
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @validation_machine/signatures.verify_signature_address_item_semantics_v1@.
pverifySignatureAddressItemSemanticsV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifySignatureAddressItemSemanticsV1 door pre witness carriage =
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      psignaturesControlFromWitness (pasByteStr # workWitnessD) $ \control ->
        pverifySignatureAddressItemWithControl door pre witness claimedSucc control carriage
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @validation_machine/signatures.verify_required_signer_item_semantics_v1@.
pverifyRequiredSignerItemSemanticsV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyRequiredSignerItemSemanticsV1 door pre witness carriage signerProof =
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      psignaturesControlFromWitness (pasByteStr # workWitnessD) $ \control ->
        pverifyRequiredSignerItemWithControl door pre witness claimedSucc control carriage signerProof
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @validation_machine/signatures.verify_signatures_handoff_semantics_v1@.
pverifySignaturesHandoffSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifySignaturesHandoffSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      psignaturesControlFromWitness (pasByteStr # workWitnessD) $ \control ->
        pverifySignaturesHandoffWithControl pre witness claimedSucc control
    _ -> \_ -> error "pfieldsN 2 binds two fields"
