{- | Validation-claim derivation and authentication (K080-vt-case): ports

* @onchain/aiken/lib/midgard/validation-claim-v1.ak@ (100% — claim event key,
  validation context CBOR, initial machine state derivation, claim structure
  and source authentication, R-DESC trace requirement);
* @onchain/aiken/lib/midgard/validation-machine/witness.ak@ (base K080 slice,
  lines 63-90 — 'pencodeTransactionFieldScanWitness'; the remaining 3,773 lines
  of machine-step witness encoders and decoders belong to @K089-vm-witness@).

Precondition notes for callers: functions taking a @HeaderV1@, @EventKey@,
@ValidationSourceMembershipV1@, @ValidationClaimWitnessV1@, or
@NativeTxWitnessSetCompact@ as raw @Data@ read fields by position (D1) and
expect well-typed Aiken representations (matching the probe's typed redeemer;
on-chain callers authenticate headers via the state queue and proofs via root
commitments).
-}
module Midgard.FaultProof.ValidationTrace.Claim (
  -- * Constants
  claimVersion,
  validationContextVersionV1,
  validationContextProfileIdV1,

  -- * Field-scan witness (@validation_machine/witness@ K080 slice)
  pencodeTransactionFieldScanWitness,

  -- * Validation claim (@validation_claim_v1@)
  pclaimEventKey,
  pderiveValidationContextCbor,
  pderiveInitialState,
  pcommittedClaimStructureIsValid,
  pauthenticatedSourceWitnessSet,
  pcommittedClaimSourceWitnessSet,
  pcommittedClaimSourceIsAuthenticated,
  psourceRequiresTrace,
  psourceRequiresTraceOf,
  pcommittedClaimIsValid,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.Common (protocolVersionV1)
import Midgard.FaultProof.ValidationTrace.Core (
  machineVersion,
  noRejectionCodeHash,
  pconstrTag,
  phashValidationContext,
 )
import Midgard.Lib.Context (poutRefEq)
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
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.NativeTx.Codec (pbytesHead)
import Midgard.Lib.NativeTx.Compact (
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
 )
import Midgard.Lib.NativeTx.Compact.Source (
  pverifyForcedTxProofSourceV1,
  pverifyNativeTxProofSourceV1,
 )
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import Midgard.Lib.TransitionTrace (
  eventToStepRootDomain,
  forcedTransactionsV1RootDomain,
  pverifyIndexedTraceProof,
  pverifyRootMembershipWithBytesOf,
  transactionsV1RootDomain,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

claimVersion :: Integer
claimVersion = 1

validationContextVersionV1 :: Integer
validationContextVersionV1 = 1

validationContextProfileIdV1 :: ByteString
validationContextProfileIdV1 = "midgard-consensus-v1"

-- | @native_tx_proof_source_v1_domain <> cbor(1) <> 0x83@.
nativeProofPrefix :: ByteString
nativeProofPrefix = "MidgardNativeTxProofSourceV1\x01\x83"

-- | @forced_tx_proof_source_v1_domain <> cbor(1) <> 0x83@.
forcedProofPrefix :: ByteString
forcedProofPrefix = "MidgardForcedTxProofSourceV1\x01\x83"

-- | @workWitnessDomain <> 0x83 <> cbor(CanonicalDecode = 0) <> cbor(pc = 0)@.
initialWorkWitnessHashPrefix :: ByteString
initialWorkWitnessHashPrefix = "MidgardValidationWorkWitnessV1\x83\x00\x00"

-- | CBOR encoding of the five initial field-scan integers @(0, 0, 0, -1, 0)@.
firstFieldScanIntsCbor :: ByteString
firstFieldScanIntsCbor = "\x00\x00\x00\x20\x00"

-- Shared CBOR helper ----------------------------------------------------------

pdefiniteBytes :: Term s (PByteString :--> PByteString)
pdefiniteBytes = phoistAcyclic $ plam $ \bytes -> pbytesHead # (plengthBS # bytes) <> bytes

-- Field-scan witness (@validation_machine/witness@ K080 slice, lines 63-90) ---

{- | @validation_machine/witness.encode_transaction_field_scan_witness@.
Encodes @field_index@ (bounded in @0..8@) directly as one byte via
'pconsByte', and serialises the remaining four integers together as one
@Data@ list whose indefinite wrapper (@9f ... ff@) is sliced off, matching
Aiken's @cbor.serialise@ for every integer including bignums.
-}
pencodeTransactionFieldScanWitness ::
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
        :--> PInteger
        :--> PByteString
    )
pencodeTransactionFieldScanWitness = phoistAcyclic $ plam $ \compact witnessSet lengths context fieldIdx itemIdx chunkIdx itemCount encodedLen ->
  pguard
    ( 0 #<= fieldIdx
        #&& fieldIdx #<= 8
        #&& 0 #<= itemIdx
        #&& 0 #<= chunkIdx
        #&& (-1) #<= itemCount
        #&& 0 #<= encodedLen
    )
    $ plet
      ( pserialiseData
          # ( plistData
                # ( pconsBuiltin
                      # pforgetData (pdata itemIdx)
                      # ( pconsBuiltin
                            # pforgetData (pdata chunkIdx)
                            # ( pconsBuiltin
                                  # pforgetData (pdata itemCount)
                                  # (pconsBuiltin # pforgetData (pdata encodedLen) # pcon PNil)
                              )
                        )
                  )
            )
      )
    $ \tailInts ->
      ((pconstant "\x89" <> pdefiniteBytes # compact) <> pdefiniteBytes # witnessSet)
        <> ( (pdefiniteBytes # lengths <> pdefiniteBytes # context)
               <> (pconsByte # fieldIdx # (psliceBS # 1 # (plengthBS # tailInts - 2) # tailInts))
           )

-- Validation claim (@validation_claim_v1@) ------------------------------------

{- | @validation_claim_v1.claim_event_key@: the @key@ field (index 4) of
@claim.event_to_step_membership@ (index 2).
-}
pclaimEventKey :: Term s PData -> Term s PData
pclaimEventKey claim = pat 4 (pconstrFields (pat 2 (pconstrFields claim)))

{- | @validation_claim_v1.derive_validation_context_cbor@.
The header provides end time and slot. The deployment fixes the network and
source verification reads the current fee coefficients.
-}
pderiveValidationContextCbor :: Term s (PData :--> PData :--> PData :--> PData :--> PByteString)
pderiveValidationContextCbor = phoistAcyclic $ plam $ \netIdD minFeeAD minFeeBD header ->
  pats [17, 18] (pconstrFields header) $ \case
    [endTimeD, blockSlotD] ->
      pserialiseData
        # ( plistData
              # ( pconsBuiltin
                    # pconstant (I validationContextVersionV1)
                    # ( pconsBuiltin
                          # pconstant (B validationContextProfileIdV1)
                          # ( pconsBuiltin
                                # endTimeD
                                # ( pconsBuiltin
                                      # netIdD
                                      # ( pconsBuiltin
                                            # minFeeAD
                                            # ( pconsBuiltin
                                                  # minFeeBD
                                                  # (pconsBuiltin # blockSlotD # pcon PNil)
                                              )
                                        )
                                  )
                            )
                      )
                )
          )
    _ -> perror

{- | @validation_claim_v1.derive_initial_state@.
Encodes the three definite-length source byte strings once and reuses them for
both the proof commitment and the first field-scan witness (whose five constant
integers @(0, 0, 0, -1, 0)@ are the 5-byte literal @firstFieldScanIntsCbor@).
-}
pderiveInitialState :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PByteString :--> PData)
pderiveInitialState = phoistAcyclic $ plam $ \netIdD minFeeAD minFeeBD header eventKey source preUtxosRoot ->
  plet (pderiveValidationContextCbor # netIdD # minFeeAD # minFeeBD # header) $ \contextCbor ->
    pconstr source $ \srcTag srcFs ->
      pnonEmpty (pconstrFields (pat 5 (pconstrFields (pat 0 srcFs)))) $ \txIdD afterTxId ->
        pfieldsN 3 (pconstrFields (pat 0 afterTxId)) $ \case
          [compactD, witnessSetD, lengthsD] -> \_ ->
            plet
              ( (pdefiniteBytes # (pasByteStr # compactD))
                  <> ((pdefiniteBytes # (pasByteStr # witnessSetD)) <> (pdefiniteBytes # (pasByteStr # lengthsD)))
              )
              $ \encodedTriple ->
                plet
                  ( pblake2b_256
                      # ( pcaseInt srcTag [pconstant forcedProofPrefix, pconstant nativeProofPrefix]
                            <> encodedTriple
                        )
                  )
                  $ \txCommitment ->
                    plet
                      ( pconstant "\x89"
                          <> encodedTriple
                          <> (pdefiniteBytes # contextCbor <> pconstant firstFieldScanIntsCbor)
                      )
                      $ \firstWorkWitness ->
                        plet
                          ( pblake2b_256
                              # ( pconstant initialWorkWitnessHashPrefix
                                    <> (pserialiseData # pforgetData (pdata firstWorkWitness))
                                )
                          )
                          $ \workRoot ->
                            let sourceKindD = pcaseInt srcTag [pconstant (Constr 1 []), pconstant (Constr 0 [])]
                                tailFields =
                                  pconstant @(PBuiltinList PData)
                                    [I 0, I 0, Constr 0 [], B noRejectionCodeHash]
                             in pforgetData
                                  ( pconstrBuiltin
                                      # 0
                                      # ( pconsBuiltin
                                            # pconstant (I machineVersion)
                                            # ( pconsBuiltin
                                                  # pforgetData (pdata (pblake2b_256 # (pserialiseData # eventKey)))
                                                  # ( pconsBuiltin
                                                        # txIdD
                                                        # ( pconsBuiltin
                                                              # pforgetData (pdata txCommitment)
                                                              # ( pconsBuiltin
                                                                    # pforgetData (pdata (phashValidationContext contextCbor))
                                                                    # ( pconsBuiltin
                                                                          # sourceKindD
                                                                          # ( pconsBuiltin
                                                                                # pforgetData (pdata preUtxosRoot)
                                                                                # ( pconsBuiltin
                                                                                      # pconstant (Constr 0 [])
                                                                                      # ( pconsBuiltin
                                                                                            # pconstant (I 0)
                                                                                            # (pconsBuiltin # pforgetData (pdata workRoot) # tailFields)
                                                                                        )
                                                                                  )
                                                                            )
                                                                      )
                                                                )
                                                          )
                                                    )
                                              )
                                        )
                                  )
          _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @validation_claim_v1.committed_claim_structure_is_valid@.
pcommittedClaimStructureIsValid :: Term s (PData :--> PData :--> PBool)
pcommittedClaimStructureIsValid = phoistAcyclic $ plam $ \header witness ->
  pfieldsN 3 (pconstrFields witness) $ \case
    [versionD, tsmD, etsD] -> \_ ->
      pasInt # versionD #== pconstant claimVersion
        #&& pats [6, 7, 13, 14, 22] (pconstrFields header)
          ( \case
              [traceRootD, etsRootD, totalEventCountD, stepCountD, protoVerD] ->
                pasInt # protoVerD #== pconstant protocolVersionV1
                  #&& pverifyIndexedTraceProof # tsmD # (pasByteStr # traceRootD) # (pasInt # stepCountD)
                  #&& pats
                    [4, 5]
                    (pconstrFields etsD)
                    ( \case
                        [eventKeyD, etsValD] ->
                          pverifyRootMembershipWithBytesOf eventToStepRootDomain
                            # etsD
                            # (pasByteStr # etsRootD)
                            # (pasInt # totalEventCountD)
                            # (pserialiseData # eventKeyD)
                            # (pserialiseData # etsValD)
                            #&& pats
                              [4, 5]
                              (pconstrFields tsmD)
                              ( \case
                                  [tsmKeyD, tsValD] ->
                                    pfieldsN 2 (pconstrFields etsValD) $ \case
                                      [etsStepIdxD, etsPhaseD] -> \_ ->
                                        pasInt # tsmKeyD #== pasInt # etsStepIdxD
                                          #&& pats
                                            [2, 3]
                                            (pconstrFields tsValD)
                                            ( \case
                                                [tsEventKeyD, tsPhaseD] ->
                                                  tsEventKeyD #== eventKeyD
                                                    #&& plet
                                                      (pconstrTag tsPhaseD)
                                                      ( \tsPhaseTag ->
                                                          -- EventKey tags 0..3 match TransitionPhase tags 0..3 1-to-1.
                                                          tsPhaseTag #== pconstrTag eventKeyD
                                                            #&& tsPhaseTag #== pconstrTag etsPhaseD
                                                      )
                                                _ -> perror
                                            )
                                      _ -> \_ -> error "pfieldsN 2 binds two fields"
                                  _ -> perror
                              )
                        _ -> perror
                    )
              _ -> perror
          )
    _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | CPS core of @validation_claim_v1.authenticated_source_witness_set@.
Preserves Aiken's exact evaluation order: checks the @event_key@ constructor
against the source variant, runs @verify_*_tx_proof_source_v1@ BEFORE checking
root membership (so a malformed source fails even when the root disagrees), and
enforces @validity_code == Some(0)@ on normal sources. Avoids @Data@ wrapping
for callers that only inspect the witness set or test authentication.
-}
pauthenticatedSourceWitnessSet ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s r ->
  (NativeTxWitnessSetCompact s -> Term s r) ->
  Term s r
pauthenticatedSourceWitnessSet header eventKey source onNone onSome =
  pconstr source $ \srcTag srcFs ->
    plet (pat 0 srcFs) $ \membershipD ->
      pats [4, 5] (pconstrFields membershipD) $ \case
        [memKeyD, memValD] ->
          pnonEmpty (pconstrFields memValD) $ \valTxIdD afterTxId ->
            pfieldsN 3 (pconstrFields (pat 0 afterTxId)) $ \case
              [compactD, witnessSetD, lengthsD] -> \_ ->
                pconstr eventKey $ \ekTag ekFs ->
                  pcaseInt
                    srcTag
                    [ -- ForcedValidationSource (0): expects ForcedTransactionEventKey (1)
                      pguard (ekTag #== 1) $
                        pverifyForcedTxProofSourceV1
                          (pasByteStr # valTxIdD)
                          (pasByteStr # compactD)
                          (pasByteStr # witnessSetD)
                          (pasByteStr # lengthsD)
                          $ \_ witnessSet ->
                            pats [3, 10] (pconstrFields header) $ \case
                              [forcedRootD, forcedCountD] ->
                                pif
                                  ( pverifyRootMembershipWithBytesOf forcedTransactionsV1RootDomain
                                      # membershipD
                                      # (pasByteStr # forcedRootD)
                                      # (pasInt # forcedCountD)
                                      # (pserialiseData # memKeyD)
                                      # (pserialiseData # memValD)
                                      #&& poutRefEq # memKeyD # pat 0 ekFs
                                  )
                                  (onSome witnessSet)
                                  onNone
                              _ -> perror
                    , -- NormalValidationSource (1): expects L2TransactionEventKey (2)
                      pguard (ekTag #== 2) $
                        plet (pasByteStr # pat 0 ekFs) $ \txId ->
                          pverifyNativeTxProofSourceV1
                            txId
                            (pasByteStr # compactD)
                            (pasByteStr # witnessSetD)
                            (pasByteStr # lengthsD)
                            $ \view witnessSet ->
                              pats [4, 11] (pconstrFields header) $ \case
                                [txsRootD, txsCountD] ->
                                  plet (pasByteStr # memKeyD) $ \memKey ->
                                    plet (pasByteStr # valTxIdD) $ \valTxId ->
                                      pif
                                        ( pverifyRootMembershipWithBytesOf transactionsV1RootDomain
                                            # membershipD
                                            # (pasByteStr # txsRootD)
                                            # (pasInt # txsCountD)
                                            # memKey
                                            # (pserialiseData # memValD)
                                            #&& memKey #== valTxId
                                            #&& valTxId #== txId
                                            #&& pmatch
                                              view.validityCode
                                              ( \case
                                                  PJust c -> c #== 0
                                                  PNothing -> pconstant False
                                              )
                                        )
                                        (onSome witnessSet)
                                        onNone
                                _ -> perror
                    ]
              _ -> \_ -> error "pfieldsN 3 binds three fields"
        _ -> perror

-- | @validation_claim_v1.committed_claim_source_witness_set@ returning @Option<NativeTxWitnessSetCompact>@ as @Data@.
pcommittedClaimSourceWitnessSet :: Term s (PData :--> PData :--> PData)
pcommittedClaimSourceWitnessSet = phoistAcyclic $ plam $ \header witness ->
  pats [2, 3] (pconstrFields witness) $ \case
    [etsD, sourceD] ->
      pauthenticatedSourceWitnessSet
        header
        (pat 4 (pconstrFields etsD))
        sourceD
        (pconstant (Constr 1 []))
        ( \ws ->
            pconstrOf
              0
              [ pconstrOf
                  0
                  [ pforgetData (pdata ws.addrTxWitsHash)
                  , pforgetData (pdata ws.scriptTxWitsHash)
                  , pforgetData (pdata ws.redeemerTxWitsHash)
                  ]
              ]
        )
    _ -> perror

-- | @validation_claim_v1.committed_claim_source_is_authenticated@.
pcommittedClaimSourceIsAuthenticated :: Term s (PData :--> PData :--> PBool)
pcommittedClaimSourceIsAuthenticated = phoistAcyclic $ plam $ \header witness ->
  pats [2, 3] (pconstrFields witness) $ \case
    [etsD, sourceD] ->
      pauthenticatedSourceWitnessSet
        header
        (pat 4 (pconstrFields etsD))
        sourceD
        (pconstant False)
        (\_ -> pconstant True)
    _ -> perror

-- | @validation_claim_v1.source_requires_trace@ on an already-unpacked 'NativeTxWitnessSetCompact'.
psourceRequiresTraceOf :: Term s PData -> NativeTxWitnessSetCompact s -> Term s PBool
psourceRequiresTraceOf source ws =
  pcaseInt
    (pconstrTag source)
    [ pconstant False
    , pinvert (ws.redeemerTxWitsHash #== pconstant emptyFieldCommitment)
    ]

-- | @validation_claim_v1.source_requires_trace@ on @Data@-encoded arguments.
psourceRequiresTrace :: Term s PData -> Term s PData -> Term s PBool
psourceRequiresTrace source witnessSetData =
  pcaseInt
    (pconstrTag source)
    [ pconstant False
    , pinvert (pasByteStr # pat 2 (pconstrFields witnessSetData) #== pconstant emptyFieldCommitment)
    ]

{- | @validation_claim_v1.committed_claim_is_valid@.
Short-circuits to @False@ when 'pcommittedClaimStructureIsValid' is @False@
without authenticating the source.
-}
pcommittedClaimIsValid :: Term s (PData :--> PData :--> PBool)
pcommittedClaimIsValid = phoistAcyclic $ plam $ \header witness ->
  pcommittedClaimStructureIsValid # header # witness
    #&& pcommittedClaimSourceIsAuthenticated # header # witness
