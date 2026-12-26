{- | Validation-machine CanonicalDecode step verifiers and witness control
(K085-vm-decode): ports

* @onchain/aiken/lib/midgard/validation-machine/witness.ak@ (K085 slice, lines
  659-717 — 'CanonicalDecodeControl', 'pcanonicalDecodeControlFromWitness',
  'pcanonicalDecodeControlIsBound'; @encode_transaction_field_scan_witness@
  [lines 63-90] is already landed in "Midgard.FaultProof.ValidationTrace.Claim",
  and the remaining witness codecs belong to @K089-vm-witness@ / @K090-vm-witness@);
* @onchain/aiken/lib/midgard/validation-machine/canonical-decode.ak@ (remaining
  393 live lines, completing 100% of @canonical-decode.ak@ alongside
  'pverifyCompactBinding' in "Midgard.FaultProof.ValidationMachine.Entry").

Carried-forward note (@PORT-STATE.md@ / @canonical-decode.ak:184@):
'pcanonicalItemOrderIsValid' passes @item.mfiItemLength@ unchecked into
'pfixedPayloadFollowsV1' (just like Aiken's @canonical_item_order_is_valid@),
so on field 7 a short payload under 35 bytes hashes the clamped vkey slice.
This matches Aiken exactly and is pinned by a dedicated test in @Kernels.VmDecode@.

Optimization note:
* 'pbindCanonicalDecodeItemSourceV1' (returns @CanonicalDecodeItemSourceV1@
  after @expect and { ..., work_witness_cbor == exact_witness }@) parses the
  canonical 9-element witness directly without linking @cbor_deserialise@,
  matching Aiken's accept/fail set across every byte string.
* 'pverifyCanonicalDecodeItemFromSourceV1' and 'pverifyCanonicalDecode' decode
  the control witness ONCE instead of 5x/7x as in Aiken, and reuse the verified
  compact/witness-set commitment directly through
  'popenMachineFieldItemByCommitment' without redundant witness-set re-hashing.
* 'pverifyCanonicalDecodeEmptySemanticsV1' and 'pverifyCanonicalDecode' preserve
  Aiken's exact @False@-vs-@Fails@ boundary on non-canonical envelope witnesses
  via 'pcanonicalDecodeControlFromWitness'.
-}
module Midgard.FaultProof.ValidationMachine.CanonicalDecode (
  -- * Rejection reason tags (@rejection_reason_v1@)
  reasonFieldPreimageLengthMismatch,
  reasonFieldItemWidthIllegal,

  -- * Auxiliary witness tags (@validation_machine/machine_types@)
  auxNoAuxiliaryWitness,
  auxTransactionFieldItemWitness,

  -- * CanonicalDecode control (@validation_machine/witness@ K085 slice)
  CanonicalDecodeControl (..),
  pcanonicalDecodeControlFromWitness,
  pcanonicalDecodeControlIsBound,

  -- * CanonicalDecode verifiers (@validation_machine/canonical_decode@)
  pcanonicalItemOrderIsValid,
  pbindCanonicalDecodeItemSourceV1,
  pobserveCanonicalDecodeItemV1,
  pobserveCanonicalDecodeItemRoutedV1,
  pverifyCanonicalDecodeItemObservationV1,
  pverifyCanonicalDecodeItemSuccessorV1,
  pverifyCanonicalDecodeItemFromSourceV1,
  pverifyCanonicalDecodeEmptySemanticsV1,
  pverifyCanonicalDecode,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationMachine.FieldDoor (
  MachineFieldDoor (..),
  MachineFieldItem (..),
  pcanonicalArgumentHeaderSize,
  pmachineFieldItemBytes,
  pmachineFieldItemCount,
  pmachineFieldItemLength,
  popenMachineFieldItemByCommitment,
  popenMachineVariableFieldItemByCommitment,
  ptransactionFieldCommitment,
  ptransactionFieldItemEncodedLength,
  ptransactionFieldPreimageLength,
 )
import Midgard.FaultProof.ValidationMachine.Shared (
  pcanonicalDefiniteBytesAt,
  pencodeCompactBindingWitness,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationTrace.Claim (pencodeTransactionFieldScanWitness)
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashValidationContext,
  phashWorkWitness,
  phaseCanonicalDecode,
  phaseCompactBinding,
 )
import Midgard.Lib.Cbor.Deserialise (pdecode)
import Midgard.Lib.Cbor.FixedItemLegality (pfixedPayloadFollowsV1)
import Midgard.Lib.Data (
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact.Source (
  pdecodeNativeTxFieldPreimageLengthsV1,
  ptxProofCommitmentV1,
  pverifyTxProofSourceV1,
 )
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment, pfieldStride)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..))
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants -------------------------------------------------------------------

reasonFieldPreimageLengthMismatch, reasonFieldItemWidthIllegal :: Integer
reasonFieldPreimageLengthMismatch = 0
reasonFieldItemWidthIllegal = 1

auxNoAuxiliaryWitness, auxTransactionFieldItemWitness :: Integer
auxNoAuxiliaryWitness = 0
auxTransactionFieldItemWitness = 28

nativeProofPrefix :: ByteString
nativeProofPrefix = "MidgardNativeTxProofSourceV1\x01\x83"

forcedProofPrefix :: ByteString
forcedProofPrefix = "MidgardForcedTxProofSourceV1\x01\x83"

-- Bool <-> Data helpers -------------------------------------------------------

ptoBoolData :: Term s PBool -> Term s PData
ptoBoolData b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pfromBoolData :: Term s PData -> Term s PBool
pfromBoolData d = pcaseInt (pconstrTag d) [pconstant False, pconstant True]

-- CanonicalDecode control (@validation_machine/witness@ lines 659-717) --------

-- | @CanonicalDecodeControlV1@.
data CanonicalDecodeControl s = CanonicalDecodeControl
  { cdcCompactCbor :: Term s PByteString
  , cdcWitnessSetCompactCbor :: Term s PByteString
  , cdcFieldPreimageLengthsCbor :: Term s PByteString
  , cdcContextCbor :: Term s PByteString
  , cdcFieldIndex :: Term s PInteger
  , cdcItemIndex :: Term s PInteger
  , cdcChunkIndex :: Term s PInteger
  , cdcItemCount :: Term s PInteger
  , cdcEncodedLength :: Term s PInteger
  }

{- | @validation_machine/witness.canonical_decode_control_from_witness@.
Decodes via 'pdecode' with envelope bound (@length bytes@), matching
@cbor_deserialise.expect_deserialise_envelope@ across every byte string.
-}
pcanonicalDecodeControlFromWitness ::
  Term s PByteString ->
  (CanonicalDecodeControl s -> Term s r) ->
  Term s r
pcanonicalDecodeControlFromWitness witnessCborTerm k =
  plet witnessCborTerm $ \witnessCbor ->
    plet (pdecode # (plengthBS # witnessCbor) # witnessCbor) $ \decoded ->
      pfieldsN 9 (pasList # decoded) $ \case
        [compactD, wsD, lengthsD, ctxD, fIdxD, iIdxD, cIdxD, cntD, encLenD] -> \more ->
          pnoMore more $
            plet pasByteStr $ \unB ->
              plet pasInt $ \unI ->
                plet (unB # compactD) $ \compact ->
                  plet (unB # wsD) $ \ws ->
                    plet (unB # lengthsD) $ \lengths ->
                      plet (unB # ctxD) $ \ctx ->
                        plet (unI # fIdxD) $ \fIdx ->
                          plet (unI # iIdxD) $ \iIdx ->
                            plet (unI # cIdxD) $ \cIdx ->
                              plet (unI # cntD) $ \cnt ->
                                plet (unI # encLenD) $ \encLen ->
                                  k
                                    CanonicalDecodeControl
                                      { cdcCompactCbor = compact
                                      , cdcWitnessSetCompactCbor = ws
                                      , cdcFieldPreimageLengthsCbor = lengths
                                      , cdcContextCbor = ctx
                                      , cdcFieldIndex = fIdx
                                      , cdcItemIndex = iIdx
                                      , cdcChunkIndex = cIdx
                                      , cdcItemCount = cnt
                                      , cdcEncodedLength = encLen
                                      }
        _ -> \_ -> error "pfieldsN 9 binds nine fields"

{- | @validation_machine/witness.canonical_decode_control_is_bound@.
Checks the six integer range bounds BEFORE calling
'pencodeTransactionFieldScanWitness' (matching Aiken's compiler inlining of
@exact_witness@ into the final conjunct of @and { ... }@, so out-of-range
control integers return @False@ rather than failing).
-}
pcanonicalDecodeControlIsBound ::
  Term s PData ->
  Term s PData ->
  CanonicalDecodeControl s ->
  Term s PBool
pcanonicalDecodeControlIsBound pre witness control =
  0 #<= control.cdcFieldIndex
    #&& control.cdcFieldIndex #<= 8
    #&& 0 #<= control.cdcItemIndex
    #&& 0 #<= control.cdcChunkIndex
    #&& (-1) #<= control.cdcItemCount
    #&& 0 #<= control.cdcEncodedLength
    #&& pats
      [3, 4, 5]
      (pconstrFields pre)
      ( \case
          [preTxCommD, preCtxHashD, preSrcKindD] ->
            pnonEmpty (pconstrFields witness) $ \workWitnessD _ ->
              ptxProofCommitmentV1
                (pconstrTag preSrcKindD)
                control.cdcCompactCbor
                control.cdcWitnessSetCompactCbor
                control.cdcFieldPreimageLengthsCbor
                #== pasByteStr # preTxCommD
                #&& phashValidationContext control.cdcContextCbor #== pasByteStr # preCtxHashD
                #&& pasByteStr # workWitnessD
                  #== ( pencodeTransactionFieldScanWitness
                          # control.cdcCompactCbor
                          # control.cdcWitnessSetCompactCbor
                          # control.cdcFieldPreimageLengthsCbor
                          # control.cdcContextCbor
                          # control.cdcFieldIndex
                          # control.cdcItemIndex
                          # control.cdcChunkIndex
                          # control.cdcItemCount
                          # control.cdcEncodedLength
                      )
          _ -> perror
      )

-- Direct canonical integer parser (matching `cbor.serialise(n)` for `n >= 0`) -

{- | Decode one canonical @cbor.serialise(n)@ encoding of a non-negative integer
starting at @offset@, returning @PPair nextOffset value@. Handles inline
@0..23@, 1/2/4/8-byte minimal unsigned ints, and canonical positive bignums
(@0xc2@ over a minimal definite byte string of >= 9 bytes with non-zero leading
byte — exact inverse of Plutus @serialiseData (I n)@ for @n >= 0@). Sound when
the caller checks @finalOffset == length bytes@.
-}
pcanonicalNonNegCborIntAt :: Term s (PByteString :--> PInteger :--> PPair PInteger PInteger)
pcanonicalNonNegCborIntAt = phoistAcyclic $ plam $ \bytes offset ->
  plet (pbyteAt bytes offset) $ \tag ->
    pif
      (tag #< 24)
      (pcon (PPair (offset + 1) tag))
      ( pif
          (tag #== 0xc2)
          ( pmatch (pcanonicalDefiniteBytesAt # bytes # (offset + 1)) $ \(PPair next mag) ->
              pguard (8 #< plengthBS # mag #&& pbyteAt mag 0 #/= 0) $
                pcon (PPair next (pbyteStringToInteger # pmostSignificantFirst # mag))
          )
          ( pcaseInt
              (tag - 24)
              [ plet (pbyteAt bytes (offset + 1)) $ \v ->
                  pguard (23 #< v) (pcon (PPair (offset + 2) v))
              , plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (offset + 1) # 2 # bytes)) $ \v ->
                  pguard (255 #< v) (pcon (PPair (offset + 3) v))
              , plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (offset + 1) # 4 # bytes)) $ \v ->
                  pguard (65_535 #< v) (pcon (PPair (offset + 5) v))
              , plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (offset + 1) # 8 # bytes)) $ \v ->
                  pguard (pconstant 4_294_967_295 #< v) (pcon (PPair (offset + 9) v))
              ]
          )
      )

-- | Like 'pcanonicalNonNegCborIntAt', also admitting @-1@ (@0x20@).
pcanonicalCountCborIntAt :: Term s (PByteString :--> PInteger :--> PPair PInteger PInteger)
pcanonicalCountCborIntAt = phoistAcyclic $ plam $ \bytes offset ->
  pif
    (pbyteAt bytes offset #== 0x20)
    (pcon (PPair (offset + 1) (-1)))
    (pcanonicalNonNegCborIntAt # bytes # offset)

-- | Direct canonical 9-item decoder for @work_witness_cbor@ matching
-- 'pencodeTransactionFieldScanWitness' without linking @cbor_deserialise@.
-- Used by post-source staged validators (@item_observe@, @item_proof@,
-- @item_settlement@) whose @work_witness_cbor@ was already bound canonically by
-- 'pbindCanonicalDecodeItemSourceV1'.
pcanonicalDecodeControlCanonical ::
  Term s PByteString ->
  (CanonicalDecodeControl s -> Term s r) ->
  Term s r
pcanonicalDecodeControlCanonical witnessCborTerm k =
  plet witnessCborTerm $ \w ->
    pguard (pbyteAt w 0 #== 0x89) $
      pmatch (pcanonicalDefiniteBytesAt # w # 1) $ \(PPair o1 compact) ->
        pmatch (pcanonicalDefiniteBytesAt # w # o1) $ \(PPair o2 witnessSet) ->
          pmatch (pcanonicalDefiniteBytesAt # w # o2) $ \(PPair o3 lengths) ->
            pmatch (pcanonicalDefiniteBytesAt # w # o3) $ \(PPair o4 ctxCbor) ->
              pmatch (pcanonicalNonNegCborIntAt # w # o4) $ \(PPair o5 fieldIdx) ->
                pmatch (pcanonicalNonNegCborIntAt # w # o5) $ \(PPair o6 itemIdx) ->
                  pmatch (pcanonicalNonNegCborIntAt # w # o6) $ \(PPair o7 chunkIdx) ->
                    pmatch (pcanonicalCountCborIntAt # w # o7) $ \(PPair o8 itemCnt) ->
                      pmatch (pcanonicalNonNegCborIntAt # w # o8) $ \(PPair o9 encLen) ->
                        pguard (o9 #== plengthBS # w) $
                          k
                            CanonicalDecodeControl
                              { cdcCompactCbor = compact
                              , cdcWitnessSetCompactCbor = witnessSet
                              , cdcFieldPreimageLengthsCbor = lengths
                              , cdcContextCbor = ctxCbor
                              , cdcFieldIndex = fieldIdx
                              , cdcItemIndex = itemIdx
                              , cdcChunkIndex = chunkIdx
                              , cdcItemCount = itemCnt
                              , cdcEncodedLength = encLen
                              }

-- Successor predicates (@validation_machine/canonical_decode@) ----------------

-- | @canonical_scan_successor_is_exact@.
pcanonicalScanSuccessorIsExact ::
  Term s PData ->
  Term s PData ->
  CanonicalDecodeControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
pcanonicalScanSuccessorIsExact pre post control fieldIdx itemIdx chunkIdx itemCnt encLen =
  pats [7, 9] (pconstrFields post) $ \case
    [postPhaseD, postWorkRootD] ->
      pconstrTag postPhaseD #== pconstant phaseCanonicalDecode
        #&& pats
          [8]
          (pconstrFields pre)
          ( \case
              [prePcD] ->
                pasByteStr # postWorkRootD
                  #== phashWorkWitness
                    # pconstant phaseCanonicalDecode
                    # (pasInt # prePcD + 1)
                    # ( pencodeTransactionFieldScanWitness
                          # control.cdcCompactCbor
                          # control.cdcWitnessSetCompactCbor
                          # control.cdcFieldPreimageLengthsCbor
                          # control.cdcContextCbor
                          # fieldIdx
                          # itemIdx
                          # chunkIdx
                          # itemCnt
                          # encLen
                      )
              _ -> perror
          )
    _ -> perror

-- | @canonical_scan_field_successor_is_exact@.
pcanonicalScanFieldSuccessorIsExact ::
  Term s PData ->
  Term s PData ->
  CanonicalDecodeControl s ->
  Term s PBool
pcanonicalScanFieldSuccessorIsExact pre post control =
  pif
    (control.cdcFieldIndex #< 8)
    ( pcanonicalScanSuccessorIsExact
        pre
        post
        control
        (control.cdcFieldIndex + 1)
        0
        0
        (-1)
        0
    )
    ( pats [2, 3, 8] (pconstrFields pre) $ \case
        [preTxIdD, preTxCommD, prePcD] ->
          pats [7, 9] (pconstrFields post) $ \case
            [postPhaseD, postWorkRootD] ->
              pconstrTag postPhaseD #== pconstant phaseCompactBinding
                #&& pasByteStr # postWorkRootD
                  #== phashWorkWitness
                    # pconstant phaseCompactBinding
                    # (pasInt # prePcD + 1)
                    # ( pencodeCompactBindingWitness
                          # (pasByteStr # preTxIdD)
                          # (pasByteStr # preTxCommD)
                          # control.cdcCompactCbor
                          # control.cdcWitnessSetCompactCbor
                          # control.cdcFieldPreimageLengthsCbor
                          # control.cdcContextCbor
                      )
            _ -> perror
        _ -> perror
    )

-- Item ordering (@canonical-decode.ak:164-190@) -------------------------------

{- | @validation_machine/canonical_decode.canonical_item_order_is_valid@.
Passes @item.mfiItemLength@ unchecked into 'pfixedPayloadFollowsV1' identically
to Aiken @canonical-decode.ak:184@.
-}
pcanonicalItemOrderIsValid :: MachineFieldItem s -> Term s PBool
pcanonicalItemOrderIsValid item =
  plet item.mfiFieldIndex $ \fi ->
    pif
      (item.mfiItemIndex #== 0 #|| (fi #/= 0 #&& fi #/= 1 #&& fi #/= 7))
      (pconstant True)
      ( plet (pmachineFieldItemBytes item) $ \current ->
          plet (item.mfiView.fvRead # (item.mfiItemOffset - pfieldStride fi) # item.mfiItemLength) $ \previous ->
            pfixedPayloadFollowsV1 # fi # previous # current
      )

-- Empty-field verifier (@canonical-decode.ak:108-157, 522-531@) ---------------

pverifyCanonicalDecodeEmpty ::
  Term s PData ->
  Term s PData ->
  CanonicalDecodeControl s ->
  Term s PBool
pverifyCanonicalDecodeEmpty pre witness control =
  pats [2, 5] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD] ->
      pverifyTxProofSourceV1
        (pconstrTag preSrcKindD)
        (pasByteStr # preTxIdD)
        control.cdcCompactCbor
        control.cdcWitnessSetCompactCbor
        control.cdcFieldPreimageLengthsCbor
        $ \view ws ->
          pdecodeNativeTxFieldPreimageLengthsV1 control.cdcFieldPreimageLengthsCbor $ \fieldLengths ->
            plet (ptransactionFieldPreimageLength fieldLengths control.cdcFieldIndex) $ \expectedLen ->
              plet (ptransactionFieldCommitment view ws control.cdcFieldIndex) $ \expectedComm ->
                pcanonicalDecodeControlIsBound pre witness control
                  #&& expectedComm #== pconstant emptyFieldCommitment
                  #&& control.cdcItemIndex #== 0
                  #&& control.cdcChunkIndex #== 0
                  #&& control.cdcItemCount #== (-1)
                  #&& control.cdcEncodedLength #== 0
                  #&& pfieldsN
                    2
                    (pconstrFields witness)
                    ( \case
                        [_, claimedSuccD] -> \_ ->
                          pif
                            (expectedLen #/= 1)
                            ( prejectedSuccessorIsExact
                                # pre
                                # claimedSuccD
                                # pconstrOf reasonFieldPreimageLengthMismatch [pforgetData (pdata control.cdcFieldIndex)]
                            )
                            (pcanonicalScanFieldSuccessorIsExact pre claimedSuccD control)
                        _ -> \_ -> error "pfieldsN 2 binds two fields"
                    )
    _ -> perror

-- | @validation_machine/canonical_decode.verify_canonical_decode_empty_semantics_v1@.
pverifyCanonicalDecodeEmptySemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyCanonicalDecodeEmptySemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pnonEmpty (pconstrFields witness) $ \workWitnessD _ ->
    pcanonicalDecodeControlFromWitness (pasByteStr # workWitnessD) $ \control ->
      pverifyCanonicalDecodeEmpty pre witness control

-- Staged item source binding (@canonical-decode.ak:208-252@) ------------------

{- | @validation_machine/canonical_decode.bind_canonical_decode_item_source_v1@.
Parses @witness.work_witness_cbor@ directly as @0x89@ followed by four canonical
definite-length CBOR byte strings and five canonical bounded integers
(@0..8, >=0, >=0, >=-1, >=0@) exhausting the input, and reuses the raw slice
@[1 .. o3)@ for @tx_proof_commitment_v1@. Matches Aiken's accept/fail set on
every byte string without linking @cbor_deserialise@.
-}
pbindCanonicalDecodeItemSourceV1 :: Term s (PData :--> PData :--> PData)
pbindCanonicalDecodeItemSourceV1 = phoistAcyclic $ plam $ \pre witness ->
  pnonEmpty (pconstrFields witness) $ \workWitnessD _ ->
    plet (pasByteStr # workWitnessD) $ \w ->
      pguard (pbyteAt w 0 #== 0x89) $
        pmatch (pcanonicalDefiniteBytesAt # w # 1) $ \(PPair o1 compact) ->
          pmatch (pcanonicalDefiniteBytesAt # w # o1) $ \(PPair o2 witnessSet) ->
            pmatch (pcanonicalDefiniteBytesAt # w # o2) $ \(PPair o3 lengths) ->
              pmatch (pcanonicalDefiniteBytesAt # w # o3) $ \(PPair o4 ctxCbor) ->
                plet (pbyteAt w o4) $ \fieldIdx ->
                  pguard (fieldIdx #<= 8) $
                    pmatch (pcanonicalNonNegCborIntAt # w # (o4 + 1)) $ \(PPair o6 _) ->
                      pmatch (pcanonicalNonNegCborIntAt # w # o6) $ \(PPair o7 _) ->
                        pmatch (pcanonicalCountCborIntAt # w # o7) $ \(PPair o8 _) ->
                          pmatch (pcanonicalNonNegCborIntAt # w # o8) $ \(PPair o9 _) ->
                            pguard (o9 #== plengthBS # w) $
                              pats [2, 3, 4, 5] (pconstrFields pre) $ \case
                                [preTxIdD, preTxCommD, preCtxHashD, preSrcKindD] ->
                                  plet (pconstrTag preSrcKindD) $ \srcKind ->
                                    pverifyTxProofSourceV1 srcKind (pasByteStr # preTxIdD) compact witnessSet lengths $ \view ws ->
                                      pdecodeNativeTxFieldPreimageLengthsV1 lengths $ \fieldLengths ->
                                        pguard
                                          ( pblake2b_256
                                              # ( pcaseInt srcKind [pconstant nativeProofPrefix, pconstant forcedProofPrefix]
                                                    <> (psliceBS # 1 # (o3 - 1) # w)
                                                )
                                              #== pasByteStr # preTxCommD
                                              #&& phashValidationContext ctxCbor #== pasByteStr # preCtxHashD
                                          )
                                          $ pconstrOf
                                            0
                                            [ pforgetData (pdata (ptransactionFieldCommitment view ws fieldIdx))
                                            , pforgetData (pdata (ptransactionFieldPreimageLength fieldLengths fieldIdx))
                                            ]
                                _ -> perror

-- Staged item observation (@canonical-decode.ak:289-354@) ---------------------

pbuildObservation :: MachineFieldItem s -> Term s PData
pbuildObservation item =
  pconstrOf
    0
    [ pforgetData (pdata (pmachineFieldItemCount item))
    , pforgetData (pdata (pmachineFieldItemLength item))
    , ptoBoolData (pcanonicalItemOrderIsValid item)
    ]

pobserveFromControl ::
  MachineFieldDoor s ->
  Term s PData ->
  CanonicalDecodeControl s ->
  Term s PData ->
  Term s PData
pobserveFromControl door pre control carriage =
  pats [2, 5] (pconstrFields pre) $ \case
    [preTxIdD, preSrcKindD] ->
      plet (pasByteStr # preTxIdD) $ \txId ->
        pverifyTxProofSourceV1
          (pconstrTag preSrcKindD)
          txId
          control.cdcCompactCbor
          control.cdcWitnessSetCompactCbor
          control.cdcFieldPreimageLengthsCbor
          $ \view ws ->
            popenMachineFieldItemByCommitment
              door
              txId
              (ptransactionFieldCommitment view ws control.cdcFieldIndex)
              control.cdcFieldIndex
              control.cdcItemIndex
              carriage
              pbuildObservation
    _ -> perror

-- | @validation_machine/canonical_decode.observe_canonical_decode_item_v1@.
pobserveCanonicalDecodeItemV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData
pobserveCanonicalDecodeItemV1 door pre witness carriage =
  pnonEmpty (pconstrFields witness) $ \workWitnessD _ ->
    pcanonicalDecodeControlFromWitness (pasByteStr # workWitnessD) $ \control ->
      pobserveFromControl door pre control carriage

-- | @validation_machine/canonical_decode.observe_canonical_decode_item_routed_v1@.
pobserveCanonicalDecodeItemRoutedV1 ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData
pobserveCanonicalDecodeItemRoutedV1 door grammarPolicy route pre witness carriage =
  pnonEmpty (pconstrFields witness) $ \workWitnessD _ ->
    pcanonicalDecodeControlCanonical (pasByteStr # workWitnessD) $ \control ->
      pats [2, 5] (pconstrFields pre) $ \case
        [preTxIdD, preSrcKindD] ->
          plet (pasByteStr # preTxIdD) $ \txId ->
            pverifyTxProofSourceV1
              (pconstrTag preSrcKindD)
              txId
              control.cdcCompactCbor
              control.cdcWitnessSetCompactCbor
              control.cdcFieldPreimageLengthsCbor
              $ \view ws ->
                popenMachineVariableFieldItemByCommitment
                  door
                  grammarPolicy
                  route
                  txId
                  (ptransactionFieldCommitment view ws control.cdcFieldIndex)
                  control.cdcFieldIndex
                  control.cdcItemIndex
                  carriage
                  pbuildObservation
        _ -> perror

-- Observation consistency & proof verification (@canonical-decode.ak:363-447@) -

pobservationConsistency ::
  CanonicalDecodeControl s ->
  Term s PByteString ->
  Term s PInteger ->
  (Term s PBool -> Term s PInteger -> Term s PBool -> Term s r) ->
  Term s r
pobservationConsistency control expectedFieldComm obsItemCount k =
  plet
    ( control.cdcItemIndex #== 0
        #&& control.cdcChunkIndex #== 0
        #&& control.cdcItemCount #== (-1)
        #&& control.cdcEncodedLength #== 0
    )
    $ \firstItem ->
      plet (pif firstItem obsItemCount control.cdcItemCount) $ \activeItemCount ->
        let continuingItem =
              control.cdcChunkIndex #== 0
                #&& 0 #< control.cdcItemCount
                #&& control.cdcItemIndex #< control.cdcItemCount
                #&& obsItemCount #== control.cdcItemCount
            consistent =
              pinvert (expectedFieldComm #== pconstant emptyFieldCommitment)
                #&& (firstItem #|| continuingItem)
                #&& 0 #< activeItemCount
                #&& obsItemCount #== activeItemCount
         in k firstItem activeItemCount consistent

pverifyObservationFromControl ::
  CanonicalDecodeControl s ->
  Term s PData ->
  Term s PData ->
  Term s PData
pverifyObservationFromControl control source observation =
  pnonEmpty (pconstrFields source) $ \expectedCommD _ ->
    pfieldsN 3 (pconstrFields observation) $ \case
      [obsCountD, obsLenD, obsOrderD] -> \_ ->
        plet (pasInt # obsCountD) $ \obsCount ->
          pobservationConsistency control (pasByteStr # expectedCommD) obsCount $ \firstItem activeItemCount consistent ->
            pguard consistent $
              plet (pif firstItem (pcanonicalArgumentHeaderSize # activeItemCount) control.cdcEncodedLength) $ \lenBefore ->
                pmatch
                  ( pif
                      (pfromBoolData obsOrderD)
                      (ptransactionFieldItemEncodedLength # control.cdcFieldIndex # (pasInt # obsLenD))
                      (pcon PNothing)
                  )
                  $ \case
                    PNothing ->
                      pconstrOf
                        0
                        [ pforgetData (pdata activeItemCount)
                        , pconstant (Constr 0 [])
                        , pforgetData (pdata (0 :: Term s PInteger))
                        ]
                    PJust itemEncLen ->
                      pconstrOf
                        0
                        [ pforgetData (pdata activeItemCount)
                        , pconstant (Constr 1 [])
                        , pforgetData (pdata (lenBefore + itemEncLen))
                        ]
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @validation_machine/canonical_decode.verify_canonical_decode_item_observation_v1@.
pverifyCanonicalDecodeItemObservationV1 :: Term s (PData :--> PData :--> PData :--> PData)
pverifyCanonicalDecodeItemObservationV1 = phoistAcyclic $ plam $ \witness source observation ->
  pnonEmpty (pconstrFields witness) $ \workWitnessD _ ->
    pcanonicalDecodeControlCanonical (pasByteStr # workWitnessD) $ \control ->
      pverifyObservationFromControl control source observation

-- Successor verification (@canonical-decode.ak:449-496@) ----------------------

pverifySuccessorFromControl ::
  Term s PData ->
  Term s PData ->
  CanonicalDecodeControl s ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifySuccessorFromControl pre claimedSucc control source proof =
  pfieldsN 3 (pconstrFields proof) $ \case
    [activeCountD, encValidD, nextEncLenD] -> \_ ->
      pif
        (pfromBoolData encValidD)
        ( plet (pasInt # nextEncLenD) $ \nextEncLen ->
            pif
              (control.cdcItemIndex + 1 #< pasInt # activeCountD)
              ( pcanonicalScanSuccessorIsExact
                  pre
                  claimedSucc
                  control
                  control.cdcFieldIndex
                  (control.cdcItemIndex + 1)
                  0
                  (pasInt # activeCountD)
                  nextEncLen
              )
              ( pfieldsN 2 (pconstrFields source) $ \case
                  [_, expectedLenD] -> \_ ->
                    pif
                      (nextEncLen #/= pasInt # expectedLenD)
                      ( prejectedSuccessorIsExact
                          # pre
                          # claimedSucc
                          # pconstrOf reasonFieldPreimageLengthMismatch [pforgetData (pdata control.cdcFieldIndex)]
                      )
                      (pcanonicalScanFieldSuccessorIsExact pre claimedSucc control)
                  _ -> \_ -> error "pfieldsN 2 binds two fields"
              )
        )
        ( prejectedSuccessorIsExact
            # pre
            # claimedSucc
            # pconstrOf
              reasonFieldItemWidthIllegal
              [ pforgetData (pdata control.cdcFieldIndex)
              , pforgetData (pdata control.cdcItemIndex)
              ]
        )
    _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @validation_machine/canonical_decode.verify_canonical_decode_item_successor_v1@.
pverifyCanonicalDecodeItemSuccessorV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifyCanonicalDecodeItemSuccessorV1 = phoistAcyclic $ plam $ \pre witness source proof ->
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSuccD] -> \_ ->
      pcanonicalDecodeControlCanonical (pasByteStr # workWitnessD) $ \control ->
        pverifySuccessorFromControl pre claimedSuccD control source proof
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Combined item & monolithic phase verifiers (@canonical-decode.ak:254-280, 533-546@)

pverifyItemObserved ::
  Term s PData ->
  Term s PData ->
  CanonicalDecodeControl s ->
  Term s PByteString ->
  Term s PInteger ->
  MachineFieldItem s ->
  Term s PBool
pverifyItemObserved pre claimedSucc control expectedComm expectedLen item =
  plet (pmachineFieldItemCount item) $ \obsCount ->
    pobservationConsistency control expectedComm obsCount $ \firstItem activeItemCount consistent ->
      consistent
        #&& plet (pif firstItem (pcanonicalArgumentHeaderSize # activeItemCount) control.cdcEncodedLength)
          ( \lenBefore ->
              pmatch
                ( pif
                    (pcanonicalItemOrderIsValid item)
                    (ptransactionFieldItemEncodedLength # control.cdcFieldIndex # pmachineFieldItemLength item)
                    (pcon PNothing)
                )
                $ \case
                  PNothing ->
                    prejectedSuccessorIsExact
                      # pre
                      # claimedSucc
                      # pconstrOf
                        reasonFieldItemWidthIllegal
                        [ pforgetData (pdata control.cdcFieldIndex)
                        , pforgetData (pdata control.cdcItemIndex)
                        ]
                  PJust itemEncLen ->
                    plet (lenBefore + itemEncLen) $ \nextEncLen ->
                      pif
                        (control.cdcItemIndex + 1 #< activeItemCount)
                        ( pcanonicalScanSuccessorIsExact
                            pre
                            claimedSucc
                            control
                            control.cdcFieldIndex
                            (control.cdcItemIndex + 1)
                            0
                            activeItemCount
                            nextEncLen
                        )
                        ( pif
                            (nextEncLen #/= expectedLen)
                            ( prejectedSuccessorIsExact
                                # pre
                                # claimedSucc
                                # pconstrOf reasonFieldPreimageLengthMismatch [pforgetData (pdata control.cdcFieldIndex)]
                            )
                            (pcanonicalScanFieldSuccessorIsExact pre claimedSucc control)
                        )
          )

-- | @validation_machine/canonical_decode.verify_canonical_decode_item_from_source_v1@.
pverifyCanonicalDecodeItemFromSourceV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyCanonicalDecodeItemFromSourceV1 door pre witness source carriage =
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSuccD] -> \_ ->
      pcanonicalDecodeControlFromWitness (pasByteStr # workWitnessD) $ \control ->
        pfieldsN 2 (pconstrFields source) $ \case
          [expectedCommD, expectedLenD] -> \_ ->
            pats [2, 5] (pconstrFields pre) $ \case
              [preTxIdD, preSrcKindD] ->
                plet (pasByteStr # preTxIdD) $ \txId ->
                  pverifyTxProofSourceV1
                    (pconstrTag preSrcKindD)
                    txId
                    control.cdcCompactCbor
                    control.cdcWitnessSetCompactCbor
                    control.cdcFieldPreimageLengthsCbor
                    $ \view ws ->
                      popenMachineFieldItemByCommitment
                        door
                        txId
                        (ptransactionFieldCommitment view ws control.cdcFieldIndex)
                        control.cdcFieldIndex
                        control.cdcItemIndex
                        carriage
                        (pverifyItemObserved pre claimedSuccD control (pasByteStr # expectedCommD) (pasInt # expectedLenD))
              _ -> perror
          _ -> \_ -> error "pfieldsN 2 binds two fields"
    _ -> \_ -> error "pfieldsN 2 binds two fields"

{- | @validation_machine/canonical_decode.verify_canonical_decode@.
Decodes the control witness and verifies the proof source ONCE, matching Aiken
on @NoAuxiliaryWitness@ (0), @TransactionFieldItemWitness@ (28), and returning
@False@ on all other @ValidationAuxiliaryWitnessV1@ constructors (after decoding
@control@, so malformed witness CBOR fails identically to Aiken).
-}
pverifyCanonicalDecode ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyCanonicalDecode door pre witness auxiliary =
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSuccD] -> \_ ->
      pcanonicalDecodeControlFromWitness (pasByteStr # workWitnessD) $ \control ->
        pconstr auxiliary $ \auxTag auxFs ->
          pif
            (auxTag #== pconstant auxNoAuxiliaryWitness)
            (pverifyCanonicalDecodeEmpty pre witness control)
            ( pif
                (auxTag #== pconstant auxTransactionFieldItemWitness)
                ( pnonEmpty auxFs $ \carriage _ ->
                    pats [2, 5] (pconstrFields pre) $ \case
                      [preTxIdD, preSrcKindD] ->
                        plet (pasByteStr # preTxIdD) $ \txId ->
                          pverifyTxProofSourceV1
                            (pconstrTag preSrcKindD)
                            txId
                            control.cdcCompactCbor
                            control.cdcWitnessSetCompactCbor
                            control.cdcFieldPreimageLengthsCbor
                            $ \view ws ->
                              pdecodeNativeTxFieldPreimageLengthsV1 control.cdcFieldPreimageLengthsCbor $ \fieldLengths ->
                                plet (ptransactionFieldCommitment view ws control.cdcFieldIndex) $ \expectedComm ->
                                  plet (ptransactionFieldPreimageLength fieldLengths control.cdcFieldIndex) $ \expectedLen ->
                                    pguard (pcanonicalDecodeControlIsBound pre witness control) $
                                      popenMachineFieldItemByCommitment
                                        door
                                        txId
                                        expectedComm
                                        control.cdcFieldIndex
                                        control.cdcItemIndex
                                        carriage
                                        (pverifyItemObserved pre claimedSuccD control expectedComm expectedLen)
                      _ -> perror
                )
                (pconstant False)
            )
    _ -> \_ -> error "pfieldsN 2 binds two fields"
