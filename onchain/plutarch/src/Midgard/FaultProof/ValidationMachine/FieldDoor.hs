{- | Validation-machine field door and field-slot helpers (K085-vm-decode): ports

* @onchain/aiken/lib/midgard/validation-machine-field-door-v1.ak@ (100% — all
  15 @pub fn@s, 309/309 live lines, ready for all downstream validation-machine
  phases without rework in @K086-vm-shared@);
* @onchain/aiken/lib/midgard/validation-machine/shared.ak@ (K085 field-slot
  slice, lines 164-258 — 'pcanonicalArgumentHeaderSize',
  'ptransactionFieldPreimageLength', 'ptransactionFieldCommitment', and
  'ptransactionFieldItemEncodedLength'; the remaining live lines of @shared.ak@
  belong to @K086-vm-shared@).

Every opened 'MachineFieldItem' holds a 'FieldView' whose parts are already
bound once where the materialising door built it. Accessors ('pmachineFieldItemCount',
'pmachineFieldItemBytes', 'pmachineFieldItemChunk', 'pmachineFieldItemCommitment',
'pmachineFieldItemLength') read those bound fields directly; the fixed-stride
specialisations ('popenMachineFixedFieldItem', 'popenMachineFixedFieldTailItem',
'pmachineFixedFieldItemCount', 'pmachineFixedFieldItemBytes') open through
'EnvelopeFixed' so callers on fixed-stride fields never link the variable-width
walk.
-}
module Midgard.FaultProof.ValidationMachine.FieldDoor (
  -- * Field-slot shared helpers (@validation_machine/shared@ K085 slice)
  pcanonicalArgumentHeaderSize,
  ptransactionFieldPreimageLength,
  ptransactionFieldCommitment,
  ptransactionFieldItemEncodedLength,

  -- * Machine field door types (@validation_machine_field_door_v1@)
  MachineFieldDoor (..),
  MachineFieldItem (..),

  -- * General and routed openers (@validation_machine_field_door_v1@)
  popenMachineFieldItem,
  popenMachineFieldItemByCommitment,
  popenMachineVariableFieldItem,
  popenMachineVariableFieldItemByCommitment,
  popenMachineCertifiedFieldItem,
  popenMachineCertifiedFieldPayloadByCommitment,
  pmachineFieldCount,

  -- * Item accessors (@validation_machine_field_door_v1@)
  pmachineFieldItemCount,
  pmachineFieldItemBytes,
  pmachineFieldItemChunk,
  pmachineFieldItemCommitment,
  pmachineFieldItemLength,

  -- * Fixed-stride door (@validation_machine_field_door_v1@ §5.3)
  popenMachineFixedFieldItem,
  popenMachineFixedFieldTailItem,
  pmachineFixedFieldItemCount,
  pmachineFixedFieldItemBytes,
) where

import Midgard.Lib.Cbor.BoundedItem (chunkBytes, pexpectedChunkLength, pfromBytes)
import Midgard.Lib.Cbor.FixedItemLegality (maxSerializedOutputPreimageBytes)
import Midgard.Lib.Data (pcaseInt, pconstr, pguard, pnonEmpty, (#&&), (#||))
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
 )
import Midgard.Lib.NativeTx.Compact.Source (NativeTxFieldPreimageLengthsV1 (..))
import Midgard.Lib.NativeTx.FieldAccess.Doors (
  Envelope (..),
  Source (..),
  pfieldStride,
  pmaterialisedFieldPreimage,
  pmaterialisedFieldView,
  pwalkedFieldView,
 )
import Midgard.Lib.NativeTx.FieldAccess.Views (
  FieldView (..),
  Verified (..),
  pfieldItemCount,
  pfieldItemExtent,
  pwholeReadRange,
 )
import Midgard.Lib.NativeTx.FieldGrammarCertificateReader (
  pcertifiedFieldGrammarAt,
  pcertifiedFieldItemCount,
  pcertifiedFieldItemExtent,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- Field-slot shared helpers (@validation_machine/shared@ lines 164-258) -------

{- | @validation_machine/shared.canonical_argument_header_size@.
Minimal CBOR argument header byte width for non-negative integers; fails on
negative inputs.
-}
pcanonicalArgumentHeaderSize :: Term s (PInteger :--> PInteger)
pcanonicalArgumentHeaderSize = phoistAcyclic $ plam $ \value ->
  pguard (0 #<= value) $
    pif
      (value #< 24)
      1
      ( pif
          (value #< 256)
          2
          ( pif
              (value #< 65_536)
              3
              (pif (value #< pconstant 4_294_967_296) 5 9)
          )
      )

-- | @validation_machine/shared.transaction_field_preimage_length@.
-- Fails for any field index outside @0..8@.
ptransactionFieldPreimageLength ::
  NativeTxFieldPreimageLengthsV1 s ->
  Term s PInteger ->
  Term s PInteger
ptransactionFieldPreimageLength l fieldIndex =
  pcaseInt
    fieldIndex
    [ l.spendInputs
    , l.referenceInputs
    , l.outputs
    , l.requiredObservers
    , l.requiredSigners
    , l.mint
    , l.scriptWitnesses
    , l.addressWitnesses
    , l.redeemers
    ]

-- | @validation_machine/shared.transaction_field_commitment@.
-- Fails for any field index outside @0..8@.
ptransactionFieldCommitment ::
  TxCompactView s ->
  NativeTxWitnessSetCompact s ->
  Term s PInteger ->
  Term s PByteString
ptransactionFieldCommitment compact ws fieldIndex =
  pcaseInt
    fieldIndex
    [ compact.body.spendInputsHash
    , compact.body.referenceInputsHash
    , compact.body.outputsHash
    , compact.body.requiredObserversHash
    , compact.body.requiredSignersHash
    , compact.body.mintHash
    , ws.scriptTxWitsHash
    , ws.addrTxWitsHash
    , ws.redeemerTxWitsHash
    ]

{- | @validation_machine/shared.transaction_field_item_encoded_length@.
Returns @PNothing@ for an empty field-5 (mint) item or a field-2 (output) item
exceeding 'maxSerializedOutputPreimageBytes', and @PJust (header + len)@
otherwise (failing via 'pcanonicalArgumentHeaderSize' if @itemLen < 0@).
-}
ptransactionFieldItemEncodedLength :: Term s (PInteger :--> PInteger :--> PMaybe PInteger)
ptransactionFieldItemEncodedLength = phoistAcyclic $ plam $ \fieldIndex itemLen ->
  pif
    ( (fieldIndex #== 5 #&& itemLen #== 0)
        #|| (fieldIndex #== 2 #&& pconstant maxSerializedOutputPreimageBytes #< itemLen)
    )
    (pcon PNothing)
    (pcon (PJust (pcanonicalArgumentHeaderSize # itemLen + itemLen)))

-- Machine field door types (@validation_machine_field_door_v1@) ---------------

-- | @MachineFieldDoorV1@: the consuming tx's reference inputs and tier-3 policy.
data MachineFieldDoor s = MachineFieldDoor
  { mfdReferenceInputs :: Term s (PBuiltinList PData)
  , mfdCertificatePolicyId :: Term s PByteString
  }

-- | @MachineFieldItemV1@: an authenticated field view and one item's extent.
data MachineFieldItem s = MachineFieldItem
  { mfiView :: FieldView s
  , mfiFieldIndex :: Term s PInteger
  , mfiItemIndex :: Term s PInteger
  , mfiItemOffset :: Term s PInteger
  , mfiItemLength :: Term s PInteger
  }

-- General and routed openers (@validation_machine_field_door_v1@) -------------

-- | @open_machine_field_item@.
popenMachineFieldItem ::
  MachineFieldDoor s ->
  Verified s ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
popenMachineFieldItem door verified witnessSetData fieldIndexTerm itemIndexTerm carriage k =
  plet fieldIndexTerm $ \fieldIndex ->
    plet itemIndexTerm $ \itemIndex ->
      pmaterialisedFieldView
        EnvelopeWalked
        (Compact verified (Just witnessSetData))
        fieldIndex
        carriage
        door.mfdReferenceInputs
        door.mfdCertificatePolicyId
        $ \_ view ->
          pfieldItemExtent view itemIndex $ \itemOffset itemLength ->
            k (MachineFieldItem view fieldIndex itemIndex itemOffset itemLength)

{- | Commitment-sourced equivalent of 'popenMachineFieldItem' for callers (such
as @CanonicalDecode@) that have already verified the compact source and witness
set via 'pverifyTxProofSourceV1' and extracted the field commitment.
-}
popenMachineFieldItemByCommitment ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
popenMachineFieldItemByCommitment door txId commitment fieldIndexTerm itemIndexTerm carriage k =
  plet fieldIndexTerm $ \fieldIndex ->
    plet itemIndexTerm $ \itemIndex ->
      pmaterialisedFieldView
        EnvelopeWalked
        (Commitment txId commitment)
        fieldIndex
        carriage
        door.mfdReferenceInputs
        door.mfdCertificatePolicyId
        $ \_ view ->
          pfieldItemExtent view itemIndex $ \itemOffset itemLength ->
            k (MachineFieldItem view fieldIndex itemIndex itemOffset itemLength)

-- | @open_machine_variable_field_item@.
popenMachineVariableFieldItem ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Verified s ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
popenMachineVariableFieldItem door grammarPolicy route verified witnessSetData fieldIndexTerm itemIndexTerm carriage k =
  plet fieldIndexTerm $ \fieldIndex ->
    plet itemIndexTerm $ \itemIndex ->
      pmaterialisedFieldView
        EnvelopeProvisional
        (Compact verified (Just witnessSetData))
        fieldIndex
        carriage
        door.mfdReferenceInputs
        door.mfdCertificatePolicyId
        $ \fieldCommitment view ->
          proutedMachineFieldItem door grammarPolicy route verified.verifiedTxId fieldCommitment fieldIndex itemIndex view k

-- | @open_machine_variable_field_item_by_commitment@.
popenMachineVariableFieldItemByCommitment ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
popenMachineVariableFieldItemByCommitment door grammarPolicy route txIdTerm fieldCommitmentTerm fieldIndexTerm itemIndexTerm carriage k =
  plet txIdTerm $ \txId ->
    plet fieldCommitmentTerm $ \fieldCommitment ->
      plet fieldIndexTerm $ \fieldIndex ->
        plet itemIndexTerm $ \itemIndex ->
          pmaterialisedFieldView
            EnvelopeProvisional
            (Commitment txId fieldCommitment)
            fieldIndex
            carriage
            door.mfdReferenceInputs
            door.mfdCertificatePolicyId
            $ \_ view ->
              proutedMachineFieldItem door grammarPolicy route txId fieldCommitment fieldIndex itemIndex view k

-- | @routed_machine_field_item@: @WalkFieldItem@ (tag 0) or @CertifiedFieldItem@ (tag 1).
proutedMachineFieldItem ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  FieldView s ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
proutedMachineFieldItem door grammarPolicy route txId fieldCommitment fieldIndex itemIndex view k =
  pconstr route $ \tag fields ->
    pcaseInt
      tag
      [ pwalkedFieldView view $ \walked ->
          pfieldItemExtent walked itemIndex $ \itemOffset itemLength ->
            k (MachineFieldItem walked fieldIndex itemIndex itemOffset itemLength)
      , pnonEmpty fields $ \certIdxD _ ->
          pcertifiedMachineFieldItem door grammarPolicy (pasInt # certIdxD) txId fieldCommitment fieldIndex itemIndex view k
      ]

-- | @open_machine_certified_field_item@.
popenMachineCertifiedFieldItem ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PInteger ->
  Verified s ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
popenMachineCertifiedFieldItem door grammarPolicy certRefIdx verified witnessSetData fieldIndexTerm itemIndexTerm carriage k =
  plet fieldIndexTerm $ \fieldIndex ->
    plet itemIndexTerm $ \itemIndex ->
      pmaterialisedFieldView
        EnvelopeProvisional
        (Compact verified (Just witnessSetData))
        fieldIndex
        carriage
        door.mfdReferenceInputs
        door.mfdCertificatePolicyId
        $ \fieldCommitment view ->
          pcertifiedMachineFieldItem door grammarPolicy certRefIdx verified.verifiedTxId fieldCommitment fieldIndex itemIndex view k

-- | @certified_machine_field_item@: refuses fixed-stride views (@fvProvisional == False@).
pcertifiedMachineFieldItem ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  FieldView s ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
pcertifiedMachineFieldItem door grammarPolicy certRefIdx txId fieldCommitment fieldIndex itemIndex view k =
  pguard view.fvProvisional $
    pcertifiedFieldGrammarAt
      door.mfdReferenceInputs
      certRefIdx
      grammarPolicy
      txId
      fieldIndex
      fieldCommitment
      view.fvTotal
      $ \certified ->
        pcertifiedFieldItemExtent view certified itemIndex $ \itemOffset itemLength ->
          let wholeView =
                view
                  { fvDeclared = pcertifiedFieldItemCount certified
                  , fvProvisional = pconstant False
                  }
           in k (MachineFieldItem wholeView fieldIndex itemIndex itemOffset itemLength)

-- | @open_machine_certified_field_payload_by_commitment@.
popenMachineCertifiedFieldPayloadByCommitment ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
popenMachineCertifiedFieldPayloadByCommitment door grammarPolicy certRefIdx txIdTerm fieldCommitmentTerm fieldIndexTerm itemIndexTerm carriage k =
  plet fieldIndexTerm $ \fieldIndex ->
    pguard (pfieldStride fieldIndex #== 0) $
      plet txIdTerm $ \txId ->
        plet fieldCommitmentTerm $ \fieldCommitment ->
          plet
            ( pmaterialisedFieldPreimage
                (Commitment txId fieldCommitment)
                fieldIndex
                carriage
                door.mfdReferenceInputs
                door.mfdCertificatePolicyId
            )
            $ \bytes ->
              plet (plengthBS # bytes) $ \total ->
                pcertifiedFieldGrammarAt
                  door.mfdReferenceInputs
                  certRefIdx
                  grammarPolicy
                  txId
                  fieldIndex
                  fieldCommitment
                  total
                  $ \certified ->
                    plet (pcertifiedFieldItemCount certified) $ \itemCount ->
                      plet (pwholeReadRange # bytes # total) $ \readRange ->
                        plet (punsafeCoerce (pindexBS # bytes)) $ \byteAt ->
                          let view =
                                FieldView
                                  { fvStride = 0
                                  , fvDeclared = itemCount
                                  , fvHeaderLen = 0
                                  , fvTotal = total
                                  , fvProvisional = pconstant True
                                  , fvRead = readRange
                                  , fvByteAt = byteAt
                                  }
                           in pcertifiedFieldItemExtent view certified itemIndexTerm $ \itemOffset itemLength ->
                                k itemCount (readRange # itemOffset # itemLength)

-- | @machine_field_count@.
pmachineFieldCount ::
  MachineFieldDoor s ->
  Verified s ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PInteger
pmachineFieldCount door verified witnessSetData fieldIndex carriage =
  pmaterialisedFieldView
    EnvelopeWalked
    (Compact verified (Just witnessSetData))
    fieldIndex
    carriage
    door.mfdReferenceInputs
    door.mfdCertificatePolicyId
    $ \_ view -> pfieldItemCount view

-- Item accessors (@validation_machine_field_door_v1@) -------------------------

-- | @machine_field_item_count@.
pmachineFieldItemCount :: MachineFieldItem s -> Term s PInteger
pmachineFieldItemCount item = pfieldItemCount item.mfiView

-- | @machine_field_item_bytes@.
pmachineFieldItemBytes :: MachineFieldItem s -> Term s PByteString
pmachineFieldItemBytes item = item.mfiView.fvRead # item.mfiItemOffset # item.mfiItemLength

-- | @machine_field_item_chunk@.
pmachineFieldItemChunk :: MachineFieldItem s -> Term s PInteger -> Term s PByteString
pmachineFieldItemChunk item chunkIndexTerm =
  plet chunkIndexTerm $ \chunkIndex ->
    plet (pexpectedChunkLength # item.mfiItemLength # chunkIndex) $ \len ->
      item.mfiView.fvRead # (item.mfiItemOffset + chunkIndex * pconstant chunkBytes) # len

-- | @machine_field_item_commitment@.
pmachineFieldItemCommitment :: MachineFieldItem s -> Term s PByteString
pmachineFieldItemCommitment item =
  pfromBytes # item.mfiFieldIndex # item.mfiItemIndex # pmachineFieldItemBytes item

-- | @machine_field_item_length@.
pmachineFieldItemLength :: MachineFieldItem s -> Term s PInteger
pmachineFieldItemLength item = item.mfiItemLength

-- Fixed-stride door (@validation_machine_field_door_v1@ §5.3) -----------------

-- | @open_machine_fixed_field_item@.
popenMachineFixedFieldItem ::
  MachineFieldDoor s ->
  Verified s ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
popenMachineFixedFieldItem door verified witnessSetData fieldIndexTerm itemIndexTerm carriage k =
  plet fieldIndexTerm $ \fieldIndex ->
    plet itemIndexTerm $ \itemIndex ->
      pmaterialisedFieldView
        EnvelopeFixed
        (Compact verified (Just witnessSetData))
        fieldIndex
        carriage
        door.mfdReferenceInputs
        door.mfdCertificatePolicyId
        $ \_ view ->
          pfieldItemExtent view itemIndex $ \itemOffset itemLength ->
            k (MachineFieldItem view fieldIndex itemIndex itemOffset itemLength)

-- | @open_machine_fixed_field_tail_item@.
popenMachineFixedFieldTailItem ::
  MachineFieldDoor s ->
  Verified s ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (MachineFieldItem s -> Term s r) ->
  Term s r
popenMachineFixedFieldTailItem door verified witnessSetData fieldIndexTerm seen carriage k =
  plet fieldIndexTerm $ \fieldIndex ->
    pmaterialisedFieldView
      EnvelopeFixed
      (Compact verified (Just witnessSetData))
      fieldIndex
      carriage
      door.mfdReferenceInputs
      door.mfdCertificatePolicyId
      $ \_ view ->
        plet (pfieldItemCount view - seen - 1) $ \itemIndex ->
          pfieldItemExtent view itemIndex $ \itemOffset itemLength ->
            k (MachineFieldItem view fieldIndex itemIndex itemOffset itemLength)

-- | @machine_fixed_field_item_count@.
pmachineFixedFieldItemCount :: MachineFieldItem s -> Term s PInteger
pmachineFixedFieldItemCount item = pfieldItemCount item.mfiView

-- | @machine_fixed_field_item_bytes@.
pmachineFixedFieldItemBytes :: MachineFieldItem s -> Term s PByteString
pmachineFixedFieldItemBytes item = item.mfiView.fvRead # item.mfiItemOffset # item.mfiItemLength
