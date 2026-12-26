{- | Base validation-machine shared helpers and witness codecs (P083/P084
slice): ports

* @onchain/aiken/lib/midgard/validation-machine/shared.ak@ (base P084 slice —
  'pencodeTerminalRejectionWitness', 'terminalAcceptanceWitness',
  'pdecodeValidationContext', 'prejectedSuccessorIsExact',
  'pacceptedSuccessorIsExact'; the remaining live lines of field-length helpers,
  min-Ada, validity intervals, signers, script discovery, and CEK helpers belong
  to @K085-vm-decode@ and @K086-vm-shared@);
* @onchain/aiken/lib/midgard/validation-machine/witness.ak@ (base P083/P084
  slice — 'pencodeCompactBindingWitness' [lines 46-61],
  'pencodeStaticRulesWitness' [lines 92-103], 'pencodeInputSetsScanWitness'
  [lines 105-139], and 'emptyResolutionScheduleHash' [lines 304-309];
  @encode_transaction_field_scan_witness@ [lines 63-90] is already landed in
  "Midgard.FaultProof.ValidationTrace.Claim"; the remaining witness codecs
  belong to @K089-vm-witness@).
-}
module Midgard.FaultProof.ValidationMachine.Shared (
  -- * Rejection reason tags (@rejection_reason_v1@)
  reasonNetworkIdMismatch,
  reasonFeeBelowMinimum,

  -- * Canonical definite-bytes CBOR helpers
  pdefiniteBytes,
  pcanonicalDefiniteBytesAt,

  -- * Validation context (@validation_machine/shared@)
  ValidationContext (..),
  consensusProfileV1Id,
  pdecodeValidationContext,

  -- * Terminal witnesses & exact successors (@validation_machine/shared@)
  terminalAcceptanceWitness,
  pencodeTerminalRejectionWitness,
  prejectedSuccessorIsExact,
  pacceptedSuccessorIsExact,

  -- * Work-witness encoders (@validation_machine/witness@ P083/P084 slice)
  emptyResolutionScheduleHash,
  pencodeCompactBindingWitness,
  pencodeInputSetsScanWitness,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashRejectionCode,
  phashWorkWitness,
  phaseTerminal,
  verdictAccepted,
  verdictRejected,
 )
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Data (
  pats,
  pcaseInt,
  pconstrFields,
  pfieldsN,
  pguard,
  pnoMore,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesHead)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusTx.Builtins qualified as Builtins

-- Rejection reason tags (@rejection_reason_v1@) -------------------------------

reasonNetworkIdMismatch, reasonFeeBelowMinimum :: Integer
reasonNetworkIdMismatch = 5
reasonFeeBelowMinimum = 6

-- Canonical definite-bytes CBOR helpers ---------------------------------------

-- | @encode_definite_bytes@: minimal definite-length CBOR byte-string head + bytes.
pdefiniteBytes :: Term s (PByteString :--> PByteString)
pdefiniteBytes = phoistAcyclic $ plam $ \bytes -> pbytesHead # (plengthBS # bytes) <> bytes

{- | Decode one canonical minimal definite-length CBOR byte string starting at
@offset@, returning @PPair nextOffset payload@. Matches @encode_definite_bytes@
exactly for lengths @0..2^32 - 1@ (any larger length cannot fit in a Cardano
transaction); any non-minimal or other head fails. Sound when the caller checks
@finalOffset == length bytes@.
-}
pcanonicalDefiniteBytesAt :: Term s (PByteString :--> PInteger :--> PPair PInteger PByteString)
pcanonicalDefiniteBytesAt = phoistAcyclic $ plam $ \bytes offset ->
  plet (pbyteAt bytes offset) $ \tag ->
    pif
      (tag #< 0x58)
      ( pguard (0x40 #<= tag) $
          plet (tag - 0x40) $ \len ->
            pcon (PPair (offset + 1 + len) (psliceBS # (offset + 1) # len # bytes))
      )
      ( pcaseInt
          (tag - 0x58)
          [ plet (pbyteAt bytes (offset + 1)) $ \len ->
              pguard (23 #< len) $
                pcon (PPair (offset + 2 + len) (psliceBS # (offset + 2) # len # bytes))
          , plet (pbyteAt bytes (offset + 1) * 256 + pbyteAt bytes (offset + 2)) $ \len ->
              pguard (255 #< len) $
                pcon (PPair (offset + 3 + len) (psliceBS # (offset + 3) # len # bytes))
          , plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (offset + 1) # 4 # bytes)) $ \len ->
              pguard (65_535 #< len) $
                pcon (PPair (offset + 5 + len) (psliceBS # (offset + 5) # len # bytes))
          ]
      )

-- Validation context (@validation_machine/shared@) ----------------------------

-- | @ValidationContextV1@ decoded from CBOR.
data ValidationContext s = ValidationContext
  { vcBlockEndTimeMs :: Term s PInteger
  , vcExpectedNetworkId :: Term s PInteger
  , vcMinFeeA :: Term s PInteger
  , vcMinFeeB :: Term s PInteger
  , vcBlockSlot :: Term s PInteger
  }

consensusProfileV1Id :: ByteString
consensusProfileV1Id = "midgard-consensus-v1"

{- | @validation_machine/shared.decode_validation_context@.
Decodes via 'pdecode' with 'dataBound' (matching @cbor_deserialise.expect_deserialise@
verbatim across definite/indefinite lists, non-minimal heads, bignums, and the
64-byte string bound).
-}
pdecodeValidationContext ::
  Term s PByteString ->
  (ValidationContext s -> Term s r) ->
  Term s r
pdecodeValidationContext contextCbor k =
  plet (pdecode # pconstant dataBound # contextCbor) $ \decoded ->
    pfieldsN 7 (pasList # decoded) $ \case
      [verD, profD, endTimeD, netIdD, feeAD, feeBD, slotD] -> \more ->
        pnoMore more $
          plet (pasInt # endTimeD) $ \endTime ->
            plet (pasInt # netIdD) $ \netId ->
              plet (pasInt # feeAD) $ \feeA ->
                plet (pasInt # feeBD) $ \feeB ->
                  plet (pasInt # slotD) $ \slot ->
                    pguard
                      ( pasInt # verD #== 1
                          #&& pasByteStr # profD #== pconstant consensusProfileV1Id
                          #&& 0 #<= endTime
                          #&& (netId #== 0 #|| netId #== 1)
                          #&& 0 #<= feeA
                          #&& 0 #<= feeB
                          #&& 0 #<= slot
                      )
                      $ k
                        ValidationContext
                          { vcBlockEndTimeMs = endTime
                          , vcExpectedNetworkId = netId
                          , vcMinFeeA = feeA
                          , vcMinFeeB = feeB
                          , vcBlockSlot = slot
                          }
      _ -> \_ -> error "pfieldsN 7 binds seven fields"

-- Terminal witnesses & exact successors (@validation_machine/shared@) ---------

-- | @validation_machine/shared.terminal_acceptance_witness@: @[1, h'']@.
terminalAcceptanceWitness :: ByteString
terminalAcceptanceWitness = "\x82\x01\x40"

-- | @validation_machine/shared.encode_terminal_rejection_witness@.
pencodeTerminalRejectionWitness :: Term s PData -> Term s PByteString -> Term s PByteString
pencodeTerminalRejectionWitness reason priorLedgerRoot =
  pconstant "\x84\x02"
    <> (pserialiseData # reason)
    <> (pdefiniteBytes # priorLedgerRoot <> pconstant "\x41\x80")

-- | @validation_machine/shared.rejected_successor_is_exact@.
prejectedSuccessorIsExact :: Term s (PData :--> PData :--> PData :--> PBool)
prejectedSuccessorIsExact = phoistAcyclic $ plam $ \pre post reason ->
  pats [7, 9, 12, 13] (pconstrFields post) $ \case
    [postPhaseD, postWorkRootD, postVerdictD, postRejHashD] ->
      pconstrTag postPhaseD #== pconstant phaseTerminal
        #&& pconstrTag postVerdictD #== pconstant verdictRejected
        #&& pasByteStr # postRejHashD #== phashRejectionCode reason
        #&& pats
          [6, 8]
          (pconstrFields pre)
          ( \case
              [prePriorRootD, prePcD] ->
                pasByteStr # postWorkRootD
                  #== phashWorkWitness
                    # pconstant phaseTerminal
                    # (pasInt # prePcD + 1)
                    # pencodeTerminalRejectionWitness reason (pasByteStr # prePriorRootD)
              _ -> perror
          )
    _ -> perror

-- | @validation_machine/shared.accepted_successor_is_exact@.
pacceptedSuccessorIsExact :: Term s (PData :--> PData :--> PBool)
pacceptedSuccessorIsExact = phoistAcyclic $ plam $ \pre post ->
  pats [7, 9, 12] (pconstrFields post) $ \case
    [postPhaseD, postWorkRootD, postVerdictD] ->
      pconstrTag postPhaseD #== pconstant phaseTerminal
        #&& pconstrTag postVerdictD #== pconstant verdictAccepted
        #&& pats
          [8]
          (pconstrFields pre)
          ( \case
              [prePcD] ->
                pasByteStr # postWorkRootD
                  #== phashWorkWitness
                    # pconstant phaseTerminal
                    # (pasInt # prePcD + 1)
                    # pconstant terminalAcceptanceWitness
              _ -> perror
          )
    _ -> perror

-- Work-witness encoders (@validation_machine/witness@ P083/P084 slice) --------

-- | @validation_machine/witness.empty_resolution_schedule_hash()@.
emptyResolutionScheduleHash :: ByteString
emptyResolutionScheduleHash =
  Builtins.fromBuiltin
    (Builtins.blake2b_256 (Builtins.toBuiltin ("MidgardInputResolutionScheduleV1" :: ByteString)))

-- | @validation_machine/witness.encode_compact_binding_witness@ (lines 46-61).
pencodeCompactBindingWitness ::
  Term
    s
    ( PByteString
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PByteString
    )
pencodeCompactBindingWitness = phoistAcyclic $ plam $ \txId comm compact ws lengths ctx ->
  ((pconstant "\x86" <> pdefiniteBytes # txId) <> pdefiniteBytes # comm)
    <> ((pdefiniteBytes # compact <> pdefiniteBytes # ws) <> (pdefiniteBytes # lengths <> pdefiniteBytes # ctx))

-- | @validation_machine/witness.encode_input_sets_scan_witness@ (lines 105-139).
pencodeInputSetsScanWitness ::
  Term
    s
    ( PByteString
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
    )
pencodeInputSetsScanWitness = phoistAcyclic $ plam $ \compact ws lengths ctx spendCnt refCnt spendSeen refSeen lastKey lastField lastItem cachedHead schedHash ->
  pguard
    ( (-1) #<= spendCnt
        #&& (-1) #<= refCnt
        #&& 0 #<= spendSeen
        #&& 0 #<= refSeen
        #&& plengthBS # schedHash #== 32
    )
    $ plet
      ( pserialiseData
          # ( plistData
                # ( pconsBuiltin
                      # pforgetData (pdata spendCnt)
                      # ( pconsBuiltin
                            # pforgetData (pdata refCnt)
                            # ( pconsBuiltin
                                  # pforgetData (pdata spendSeen)
                                  # (pconsBuiltin # pforgetData (pdata refSeen) # pcon PNil)
                              )
                        )
                  )
            )
      )
    $ \countsCbor ->
      ((pconstant "\x8d" <> pdefiniteBytes # compact) <> (pdefiniteBytes # ws <> pdefiniteBytes # lengths))
        <> ( (pdefiniteBytes # ctx <> (psliceBS # 1 # (plengthBS # countsCbor - 2) # countsCbor))
               <> ( (pdefiniteBytes # lastKey <> (pserialiseData # pforgetData (pdata lastField)) <> (pserialiseData # pforgetData (pdata lastItem)))
                      <> (pdefiniteBytes # cachedHead <> (pconstant "\x58\x20" <> schedHash))
                  )
           )
