{- | Remaining validation-machine shared helpers (K086-vm-shared): completes
100% of @onchain/aiken/lib/midgard/validation-machine/shared.ak@ alongside:

* @structural_transition_is_valid@ (lines 28-146, landed in
  "Midgard.FaultProof.ValidationTrace.Core");
* @encode_terminal_rejection_witness@, @terminal_acceptance_witness@,
  @decode_validation_context@, @rejected_successor_is_exact@,
  @accepted_successor_is_exact@ (landed in
  "Midgard.FaultProof.ValidationMachine.Shared");
* @canonical_argument_header_size@, @transaction_field_preimage_length@,
  @transaction_field_commitment@, @transaction_field_item_encoded_length@
  (landed in "Midgard.FaultProof.ValidationMachine.FieldDoor").

Everything left in @shared.ak@ lands here: min-Ada helpers, validity interval
checks, signer frontier membership / non-membership / authorization, script
discovery bitmaps and execution frontier append, redeemer pointer mapping,
mint asset leaf hashing, CEK machine-state hashing, and CEK observer / mint
Data summary helpers.

Optimization notes:
* 'pscriptDiscoveryBit' computes @2^index@ via O(log index) binary
  exponentiation instead of linear recursion, and 'pscriptDiscoveryBitmapInsert'
  computes the bit once.
* 'psignerNonMembershipIsValid' validates @signer_frontier_matches@ once on
  @SignerBetweenProof@ instead of twice.
* 'pprependCekObserverItemV1' and 'pprependMintAssetSummary' build exact
  @DataSummaryV1@ nodes directly through 'pbytesDataSummary',
  'pintegerDataSummary', and 'psmallConstrDataSummary' without linking the
  recursive 'psemanticDataSummary'.
-}
module Midgard.FaultProof.ValidationMachine.SharedExt (
  -- * Constants (@validation_machine/shared@)
  minAdaOutputOverheadBytes,
  unsetReasonCoordinate,
  maxTxSizeDerivedCollectionItemCount,
  maxAggregateFieldPreimageBytes,
  valueMapMaximumProofSteps,
  inputSignerAuthorizedTag,
  inputSignerMissingTag,
  inputSignerProofMalformedTag,

  -- * Minimum Ada (@shared.ak:333-350@)
  pminAdaLovelaceV1,
  poutputMeetsMinAdaV1,

  -- * Validity intervals (@shared.ak:420-447@)
  pvalidityIntervalIsMalformed,
  pvalidityIntervalContainsSlot,

  -- * Signer frontiers & authorization (@shared.ak:449-614@)
  psignerFrontierMatches,
  psignerMembershipIsValid,
  psignerNonMembershipIsValid,
  pinputSignerAuthorization,
  ppaymentCredentialSignerAuthorization,

  -- * Script discovery & redeemer mapping (@shared.ak:616-703@)
  pscriptDiscoveryBit,
  pscriptDiscoveryBitmapHas,
  pscriptDiscoveryBitmapInsert,
  pappendScriptExecution,
  pcurrentScriptPurposeLeaf,
  predeemerTagForPurposeKindV1,
  predeemerPointerMatchesPurposeV1,
  ppurposeKindToRedeemerTag,

  -- * Mint leaves & CEK data helpers (@shared.ak:712-784@)
  pmintAssetLeafHash,
  pcekMachineStateHash,
  pprependCekObserverItemV1,
  pfinalizeCekObserverItemsV1,
  pprependMintAssetSummary,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationMachine.Shared (pdefiniteBytes)
import Midgard.Lib.Cek.Proof.Machine (phashMachineState)
import Midgard.Lib.CekData (
  pboundedBlobRoot,
  pbytesDataSummary,
  pemptyDataListSummary,
  pintegerDataSummary,
  plistDataSummary,
  pmapDataSummary,
  pprependDataListSummary,
  pprependDataPairSummary,
  psmallConstrDataSummary,
 )
import Midgard.Lib.Data (
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..))
import Midgard.Lib.ScriptProof (pexecutionLeafHash, ppurposeLeafHash, psignerLeafHash)
import Midgard.Lib.ValidationMerkle (
  pappendLeaf,
  pfrontierCommitment,
  pfrontierIsWellFormed,
  pverifyMembership,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants -------------------------------------------------------------------

minAdaOutputOverheadBytes :: Integer
minAdaOutputOverheadBytes = 160

unsetReasonCoordinate :: Integer
unsetReasonCoordinate = -1

maxTxSizeDerivedCollectionItemCount :: Integer
maxTxSizeDerivedCollectionItemCount = 16_384

maxAggregateFieldPreimageBytes :: Integer
maxAggregateFieldPreimageBytes = 32_768

valueMapMaximumProofSteps :: Integer
valueMapMaximumProofSteps = 16

inputSignerAuthorizedTag, inputSignerMissingTag, inputSignerProofMalformedTag :: Integer
inputSignerAuthorizedTag = 0
inputSignerMissingTag = 1
inputSignerProofMalformedTag = 2

mintAssetLeafDomain :: ByteString
mintAssetLeafDomain = "MidgardMintAssetLeafV1"

-- Minimum Ada (@shared.ak:333-350@) -------------------------------------------

-- | @validation_machine/shared.min_ada_lovelace_v1@.
pminAdaLovelaceV1 :: Term s (PInteger :--> PInteger :--> PInteger)
pminAdaLovelaceV1 = phoistAcyclic $ plam $ \coinsPerUtxoByte serializedOutputBytes ->
  coinsPerUtxoByte * (pconstant minAdaOutputOverheadBytes + serializedOutputBytes)

-- | @validation_machine/shared.output_meets_min_ada_v1@.
poutputMeetsMinAdaV1 :: Term s (PInteger :--> PInteger :--> PInteger :--> PBool)
poutputMeetsMinAdaV1 = phoistAcyclic $ plam $ \coinsPerUtxoByte serializedOutputBytes lovelace ->
  pminAdaLovelaceV1 # coinsPerUtxoByte # serializedOutputBytes #<= lovelace

-- Validity intervals (@shared.ak:420-447@) ------------------------------------

-- | @validation_machine/shared.validity_interval_is_malformed@.
pvalidityIntervalIsMalformed :: Term s (PInteger :--> PInteger :--> PBool)
pvalidityIntervalIsMalformed = phoistAcyclic $ plam $ \start end ->
  0 #<= end #&& end #<= start

-- | @validation_machine/shared.validity_interval_contains_slot@.
pvalidityIntervalContainsSlot :: NativeTxBodyCompact s -> Term s PInteger -> Term s PBool
pvalidityIntervalContainsSlot body blockSlotTerm =
  plet blockSlotTerm $ \blockSlot ->
    plet body.validityIntervalStart $ \start ->
      plet body.validityIntervalEnd $ \end ->
        (start #< 0 #|| start #<= blockSlot)
          #&& (end #< 0 #|| blockSlot #< end)

-- Signer frontiers & authorization (@shared.ak:449-614@) ----------------------

-- | @validation_machine/shared.signer_frontier_matches@.
psignerFrontierMatches :: Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PBool)
psignerFrontierMatches = phoistAcyclic $ plam $ \signerCount frontierCommitment peaks ->
  pfrontierIsWellFormed # signerCount # peaks
    #&& pfrontierCommitment # signerCount # peaks #== frontierCommitment

-- | @validation_machine/shared.signer_membership_is_valid@.
psignerMembershipIsValid ::
  Term
    s
    ( PByteString
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PInteger
        :--> PBuiltinList PData
        :--> PBool
    )
psignerMembershipIsValid = phoistAcyclic $ plam $ \signerHash signerCount frontierCommitment peaks signerIndex siblings ->
  plengthBS # signerHash #== 28
    #&& psignerFrontierMatches # signerCount # frontierCommitment # peaks
    #&& pverifyMembership # signerCount # peaks # signerIndex # psignerLeafHash signerHash # siblings

{- | @validation_machine/shared.signer_non_membership_is_valid@.
Checks @psignerFrontierMatches@ once on @SignerBetweenProof@ instead of twice.
-}
psignerNonMembershipIsValid ::
  Term s (PByteString :--> PInteger :--> PByteString :--> PData :--> PBool)
psignerNonMembershipIsValid = phoistAcyclic $ plam $ \signerHash signerCount frontierCommitment proof ->
  pconstr proof $ \tag fields ->
    pcaseInt
      tag
      [ -- 0: NoSignerSetProof
        pconstant False
      , -- 1: SignerMembershipProof
        pconstant False
      , -- 2: EmptySignerSetProof { peaks }
        pnonEmpty fields $ \peaksD _ ->
          signerCount #== 0
            #&& psignerFrontierMatches # signerCount # frontierCommitment # (pasList # peaksD)
      , -- 3: SignerBelowFirstProof { peaks, first_signer_hash, siblings }
        pfieldsN 3 fields $ \case
          [peaksD, firstHashD, siblingsD] -> \_ ->
            plet (pasByteStr # firstHashD) $ \firstHash ->
              signerHash #< firstHash
                #&& psignerMembershipIsValid
                  # firstHash
                  # signerCount
                  # frontierCommitment
                  # (pasList # peaksD)
                  # 0
                  # (pasList # siblingsD)
          _ -> \_ -> error "pfieldsN 3 binds three fields"
      , -- 4: SignerAboveLastProof { peaks, last_signer_hash, siblings }
        pfieldsN 3 fields $ \case
          [peaksD, lastHashD, siblingsD] -> \_ ->
            plet (pasByteStr # lastHashD) $ \lastHash ->
              0 #< signerCount
                #&& lastHash #< signerHash
                #&& psignerMembershipIsValid
                  # lastHash
                  # signerCount
                  # frontierCommitment
                  # (pasList # peaksD)
                  # (signerCount - 1)
                  # (pasList # siblingsD)
          _ -> \_ -> error "pfieldsN 3 binds three fields"
      , -- 5: SignerBetweenProof { peaks, lower_index, lower_signer_hash, lower_siblings, upper_signer_hash, upper_siblings }
        pfieldsN 6 fields $ \case
          [peaksD, lowerIdxD, lowerHashD, lowerSibsD, upperHashD, upperSibsD] -> \_ ->
            plet (pasInt # lowerIdxD) $ \lowerIdx ->
              plet (pasByteStr # lowerHashD) $ \lowerHash ->
                plet (pasByteStr # upperHashD) $ \upperHash ->
                  0 #<= lowerIdx
                    #&& lowerIdx + 1 #< signerCount
                    #&& lowerHash #< signerHash
                    #&& signerHash #< upperHash
                    #&& plengthBS # lowerHash #== 28
                    #&& plet
                      (pasList # peaksD)
                      ( \peaks ->
                          psignerFrontierMatches # signerCount # frontierCommitment # peaks
                            #&& pverifyMembership # signerCount # peaks # lowerIdx # psignerLeafHash lowerHash # (pasList # lowerSibsD)
                            #&& plengthBS # upperHash #== 28
                            #&& pverifyMembership # signerCount # peaks # (lowerIdx + 1) # psignerLeafHash upperHash # (pasList # upperSibsD)
                      )
          _ -> \_ -> error "pfieldsN 6 binds six fields"
      ]

pisNoSignerSetProof :: Term s PData -> Term s PBool
pisNoSignerSetProof proof = pconstr proof $ \tag _ -> tag #== 0

-- | @validation_machine/shared.payment_credential_signer_authorization@.
-- Returns @InputSignerAuthorizationV1@ as @Data@ (@Constr 0/1/2 []@).
ppaymentCredentialSignerAuthorization ::
  Term s (PData :--> PInteger :--> PByteString :--> PData :--> PData)
ppaymentCredentialSignerAuthorization = phoistAcyclic $ plam $ \paymentCred signerCount frontierCommitment signerProof ->
  pconstr paymentCred $ \credTag credFs ->
    pcaseInt
      credTag
      [ -- 0: PubKeyCredential(signer_hash)
        pnonEmpty credFs $ \signerHashD _ ->
          plet (pasByteStr # signerHashD) $ \signerHash ->
            pconstr signerProof $ \pTag pFs ->
              pif
                (pTag #== 1)
                ( pfieldsN 3 pFs $ \case
                    [peaksD, idxD, sibsD] -> \_ ->
                      pif
                        ( psignerMembershipIsValid
                            # signerHash
                            # signerCount
                            # frontierCommitment
                            # (pasList # peaksD)
                            # (pasInt # idxD)
                            # (pasList # sibsD)
                        )
                        (pconstant (Constr inputSignerAuthorizedTag []))
                        (pconstant (Constr inputSignerProofMalformedTag []))
                    _ -> \_ -> error "pfieldsN 3 binds three fields"
                )
                ( pif
                    (psignerNonMembershipIsValid # signerHash # signerCount # frontierCommitment # signerProof)
                    (pconstant (Constr inputSignerMissingTag []))
                    (pconstant (Constr inputSignerProofMalformedTag []))
                )
      , -- 1: ScriptCredential(_)
        pif
          (pisNoSignerSetProof signerProof)
          (pconstant (Constr inputSignerAuthorizedTag []))
          (pconstant (Constr inputSignerProofMalformedTag []))
      ]

-- | @validation_machine/shared.input_signer_authorization@.
-- Fails unless @source_kind@ is 0 or 1; returns @InputSignerAuthorizationV1@ as @Data@.
pinputSignerAuthorization ::
  Term s (PInteger :--> PData :--> PInteger :--> PByteString :--> PData :--> PData)
pinputSignerAuthorization = phoistAcyclic $ plam $ \sourceKind address signerCount frontierCommitment signerProof ->
  pcaseInt
    sourceKind
    [ -- 0: normal
      pats [2] (pconstrFields address) $ \case
        [paymentCred] ->
          ppaymentCredentialSignerAuthorization # paymentCred # signerCount # frontierCommitment # signerProof
        _ -> perror
    , -- 1: forced
      pif
        (pisNoSignerSetProof signerProof)
        (pconstant (Constr inputSignerAuthorizedTag []))
        (pconstant (Constr inputSignerProofMalformedTag []))
    ]

-- Script discovery & redeemer mapping (@shared.ak:616-703@) -------------------

{- | @validation_machine/shared.script_discovery_bit@.
Computes @2^index@ via O(log index) binary exponentiation; fails if @index < 0@.
-}
pscriptDiscoveryBit :: Term s (PInteger :--> PInteger)
pscriptDiscoveryBit = phoistAcyclic $ plam $ \idx ->
  pguard (0 #<= idx) $
    ( pfix $ \self -> plam $ \base e acc ->
        pif
          (e #== 0)
          acc
          (self # (base * base) # (pquot # e # 2) # pif (prem # e # 2 #== 1) (acc * base) acc)
    )
      # 2
      # idx
      # 1

-- | @validation_machine/shared.script_discovery_bitmap_has@.
-- Uses floor 'pdiv'/'pmod' to match Aiken's @/@ and @%@ on all integers.
pscriptDiscoveryBitmapHas :: Term s (PInteger :--> PInteger :--> PBool)
pscriptDiscoveryBitmapHas = phoistAcyclic $ plam $ \bitmap idx ->
  plet (pscriptDiscoveryBit # idx) $ \bit ->
    pmod # (pdiv # bitmap # bit) # 2 #== 1

-- | @validation_machine/shared.script_discovery_bitmap_insert@.
pscriptDiscoveryBitmapInsert :: Term s (PInteger :--> PInteger :--> PInteger)
pscriptDiscoveryBitmapInsert = phoistAcyclic $ plam $ \bitmap idx ->
  plet (pscriptDiscoveryBit # idx) $ \bit ->
    pif (pmod # (pdiv # bitmap # bit) # 2 #== 1) bitmap (bitmap + bit)

-- | @validation_machine/shared.append_script_execution@.
-- Takes @ScriptDiscoveryControlV1@ as @Data@; returns @BuiltFrontier@ as @Data@.
pappendScriptExecution ::
  Term s (PData :--> PByteString :--> PByteString :--> PInteger :--> PByteString :--> PData)
pappendScriptExecution = phoistAcyclic $ plam $ \discovery purposeLeaf sourceLeaf languageTag redeemerLeaf ->
  pats [13, 14] (pconstrFields discovery) $ \case
    [execCountD, execPeaksD] ->
      plet (pasInt # execCountD) $ \execCount ->
        plet (pexecutionLeafHash languageTag purposeLeaf sourceLeaf redeemerLeaf) $ \leafHash ->
          pconstrOf
            0
            [ pforgetData (pdata (execCount + 1))
            , plistData # (pappendLeaf # execCount # (pasList # execPeaksD) # leafHash)
            ]
    _ -> perror

-- | @validation_machine/shared.current_script_purpose_leaf@.
-- Takes @ScriptDiscoveryControlV1@ as @Data@.
pcurrentScriptPurposeLeaf :: Term s (PData :--> PByteString)
pcurrentScriptPurposeLeaf = phoistAcyclic $ plam $ \discovery ->
  pats [3, 4, 5, 6] (pconstrFields discovery) $ \case
    [kindD, idxD, scriptHashD, subjectD] ->
      ppurposeLeafHash (pasInt # kindD) (pasInt # idxD) (pasByteStr # scriptHashD) (pasByteStr # subjectD)
    _ -> perror

-- | @validation_machine/shared.redeemer_tag_for_purpose_kind_v1@.
predeemerTagForPurposeKindV1 :: Term s (PInteger :--> PMaybe PInteger)
predeemerTagForPurposeKindV1 = phoistAcyclic $ plam $ \purposeKind ->
  pif
    (0 #<= purposeKind #&& purposeKind #<= 3)
    (pcon (PJust (pcaseInt purposeKind [0, 1, 3, 6])))
    (pcon PNothing)

-- | @validation_machine/shared.redeemer_pointer_matches_purpose_v1@.
predeemerPointerMatchesPurposeV1 ::
  Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PBool)
predeemerPointerMatchesPurposeV1 = phoistAcyclic $ plam $ \purposeKind purposeIndex redeemerTag redeemerIndex ->
  0 #<= purposeKind
    #&& purposeKind #<= 3
    #&& redeemerTag #== pcaseInt purposeKind [0, 1, 3, 6]
    #&& redeemerIndex #== purposeIndex

-- | @validation_machine/shared.purpose_kind_to_redeemer_tag@.
ppurposeKindToRedeemerTag :: Term s (PInteger :--> PInteger)
ppurposeKindToRedeemerTag = phoistAcyclic $ plam $ \purposeKind ->
  pcaseInt purposeKind [0, 1, 3, 6]

-- Mint leaves & CEK data helpers (@shared.ak:712-784@) ------------------------

-- | @validation_machine/shared.mint_asset_leaf_hash@.
pmintAssetLeafHash :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
pmintAssetLeafHash = phoistAcyclic $ plam $ \policyId assetName quantity ->
  pguard
    ( plengthBS # policyId #== 28
        #&& plengthBS # assetName #<= 32
        #&& quantity #/= 0
    )
    $ pblake2b_256
      # ( (pconstant (mintAssetLeafDomain <> "\x58\x1c") <> policyId)
            <> (pdefiniteBytes # assetName <> (pserialiseData # pforgetData (pdata quantity)))
        )

-- | @validation_machine/shared.cek_machine_state_hash@.
-- Takes @cek_machine_v1.MachineStateV1@ as @Data@.
pcekMachineStateHash :: Term s (PData :--> PByteString)
pcekMachineStateHash = phoistAcyclic $ plam $ \state ->
  pfieldsN 8 (pconstrFields state) $ \case
    [modeD, execIdxD, focusD, envD, contD, auxD, cpuD, memD] -> \_ ->
      phashMachineState
        # (pasInt # modeD)
        # (pasInt # execIdxD)
        # (pasByteStr # focusD)
        # (pasByteStr # envD)
        # (pasByteStr # contD)
        # (pasInt # auxD)
        # (pasInt # cpuD)
        # (pasInt # memD)
    _ -> \_ -> error "pfieldsN 8 binds eight fields"

-- | @semantic_data_summary_v1(I 0)@ hoisted once.
pzeroIntDataSummary :: Term s PData
pzeroIntDataSummary = phoistAcyclic $ pintegerDataSummary # 0 # (pboundedBlobRoot # pconstant "\x00")

{- | @validation_machine/shared.prepend_cek_observer_item_v1@.
Constructs @B observerHash@, @Constr 1 [B observerHash]@, and @I 0@ summaries
directly without linking recursive 'psemanticDataSummary'.
-}
pprependCekObserverItemV1 :: Term s (PByteString :--> PBool :--> PData :--> PData)
pprependCekObserverItemV1 = phoistAcyclic $ plam $ \observerHash midgardEncoding tailSeq ->
  pguard (plengthBS # observerHash #== 28) $
    plet (pbytesDataSummary # 28 # (pboundedBlobRoot # observerHash)) $ \obsSummary ->
      pif
        midgardEncoding
        (pprependDataListSummary # obsSummary # tailSeq)
        ( pprependDataPairSummary
            # (psmallConstrDataSummary # 1 # (pprependDataListSummary # obsSummary # pemptyDataListSummary))
            # pzeroIntDataSummary
            # tailSeq
        )

-- | @validation_machine/shared.finalize_cek_observer_items_v1@.
pfinalizeCekObserverItemsV1 :: Term s (PData :--> PBool :--> PData)
pfinalizeCekObserverItemsV1 = phoistAcyclic $ plam $ \items midgardEncoding ->
  pif midgardEncoding (plistDataSummary # items) (pmapDataSummary # items)

{- | @validation_machine/shared.prepend_mint_asset_summary@.
Constructs @B assetName@ and @I quantity@ summaries directly without linking
recursive 'psemanticDataSummary'.
-}
pprependMintAssetSummary :: Term s (PByteString :--> PInteger :--> PData :--> PData)
pprependMintAssetSummary = phoistAcyclic $ plam $ \assetName quantity tailSeq ->
  plet (pbytesDataSummary # (plengthBS # assetName) # (pboundedBlobRoot # assetName)) $ \nameSummary ->
    plet (pintegerDataSummary # quantity # (pboundedBlobRoot # (pserialiseData # pforgetData (pdata quantity)))) $ \qtySummary ->
      pprependDataPairSummary # nameSummary # qtySummary # tailSeq
