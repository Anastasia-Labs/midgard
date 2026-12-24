{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Kernel probe test suite for @K118-vm-ss-redeemer@:

* "Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem" (100% of
  @redeemer-item-proof-v1.ak@ + @script-sources-descriptor.ak@) against
  @ss_redeemer_item_v1.ak@ (27 probes);
* "Midgard.FaultProof.ValidationMachine.ScriptSources.RawFrame" (100% of
  @script-sources-raw-frame-v1.ak@) and
  "Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerNorm" (100% of
  @script-sources-redeemer-normalization-v1.ak@) against
  @ss_redeemer_norm_v1.ak@ (26 probes).
-}
module Kernels.VmSsRedeemer (tests) where

import Data.ByteString qualified as BS
import Kernels.VmSsRedeemerModel
import Midgard.FaultProof.ValidationMachine.ScriptSources.RawFrame (
  pappendExtensionV1,
  pdropExtensionV1,
  pitemBytesV1,
  pitemFrontierV1,
  pitemIntV1,
  pitemOffsetV1,
  popenFrameV1,
  preplaceExtensionV1,
  preplaceItemsV1,
  preplaceStageV1,
  pspliceV1,
  psuccessorIsExactV1,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem (
  pauthenticateSourceWindow,
  pcontrolIsWellFormed,
  pdecodeControlV1,
  pdescriptorAuxiliary,
  pdescriptorControlIsWellFormedV1,
  pdescriptorFullControl,
  pdescriptorNarrowControl,
  pdescriptorStepV1,
  pdescriptorV1,
  pencodeControlV1,
  pfinalizeV1,
  phashControlV1,
  phashDescriptorControlV1,
  phashOuterWithCheckedOptionalTraversal,
  phashStageDataFromAuthenticatedPrefixV1,
  phashStageDataOuterWithCheckedTraversalV1,
  pinitialControlHash,
  pinitialControlV1,
  pnextSourceSpanV1,
  pouterFieldsAreWellFormed,
  pprevalidatedNextSourceSpan,
  pprevalidatedOpenHeader,
  pprevalidatedOpenTail,
  pstageDataOuterControlPrefixV1,
  pstageDataOuterFieldsAreWellFormedV1,
  pstageDataSomeTraversalHashPrefixV1,
  pstepV1,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerNorm (
  pbaseProvenanceIdentityV1,
  pcanonicalActionHashV1,
  pcanonicalAuxiliaryHashV1,
  pcanonicalItemActionHash,
  pcarrierIdentity,
  penvelopeCommitmentV1,
  penvelopeStateIsBoundV1,
  pexecutionAttestationIsBoundToEnvelopeV1,
  pexecutionAttestationSettlementIsExactV1,
  pexecutionAttestedStateV1,
  pnarrowPreimageHashV1,
  ptraversalActionIdentityV1,
  ptraversalSerializationTemplateV1,
  pverifyRawEnvelopeV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag)
import Midgard.Lib.Data (pat, pconstrOf)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

-- Plutarch probe encoding adapters --------------------------------------------

pboolData :: Term s PBool -> Term s PData
pboolData b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pboolArg :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
pboolArg i args = pconstrTag (pat i args) #== 1

pmaybeData :: Term s (PMaybe PData) -> Term s PData
pmaybeData m = pmatch m $ \case
  PNothing -> pconstant (Constr 1 [])
  PJust x -> pconstrOf 0 [x]

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

-- Top-level suite -------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K118 script-sources redeemer & raw frame"
    [ redeemerItemTests ledger
    , rawFrameTests ledger
    , redeemerNormTests ledger
    ]

-- =============================================================================
-- 1. redeemer_item_proof_v1 + script_sources_descriptor (27 probes)

redeemerItemTests :: Ledger -> TestTree
redeemerItemTests ledger =
  testGroup
    "redeemer_item_proof_v1 & script_sources_descriptor"
    [ -- 1. stage_data_outer_fields_are_well_formed_v1
      probe
        ledger
        "ss_redeemer_item_v1.stage_data_outer_fields_are_well_formed_v1.mint"
        (plam $ \args -> pboolData (pstageDataOuterFieldsAreWellFormedV1 # pat 0 args))
        [ ProbeCase "cost: valid stage_data" [itemCtrlD stData] (Returns (boolD True))
        , ProbeCase "valid stage_data with expected pointer" [itemCtrlD stDataExpected] (Returns (boolD True))
        , ProbeCase "wrong stage (tail) -> False" [itemCtrlD stTail] (Returns (boolD False))
        , ProbeCase "wrong mode (descriptor) -> False" [itemCtrlD stData {riMode = 0}] (Returns (boolD False))
        , ProbeCase "traversal None -> False" [itemCtrlD stData {riTrav = Nothing}] (Returns (boolD False))
        , ProbeCase "traversal source_start mismatch -> False" [itemCtrlD stData {riTrav = Just (travInitD (dOff + 1) dLen, "")}] (Returns (boolD False))
        , ProbeCase "expected pointer mismatch -> False" [itemCtrlD stDataExpected {riExpPtr = 99}] (Returns (boolD False))
        , ProbeCase "tail_length > 19 -> False" [itemCtrlD stData {riTotLen = dOff + dLen + 20}] (Returns (boolD False))
        ]
    , -- 2. outer_fields_are_well_formed
      probe
        ledger
        "ss_redeemer_item_v1.outer_fields_are_well_formed.mint"
        (plam $ \args -> pboolData (pouterFieldsAreWellFormed # pat 0 args))
        [ ProbeCase "cost: valid stage_header (data)" [itemCtrlD stHeader] (Returns (boolD True))
        , ProbeCase "valid stage_tail (data)" [itemCtrlD stTail] (Returns (boolD True))
        , ProbeCase "valid stage_data" [itemCtrlD stData] (Returns (boolD True))
        , ProbeCase "valid stage_terminal (descriptor)" [itemCtrlD stDescTerm] (Returns (boolD True))
        , ProbeCase "valid stage_terminal (data)" [itemCtrlD stDataTerm] (Returns (boolD True))
        , ProbeCase "stage_header non-empty purpose -> False" [itemCtrlD stHeader {riPurpTag = 0}] (Returns (boolD False))
        , ProbeCase "stage_tail with ex_mem >= 0 -> False" [itemCtrlD stTail {riExMem = 0}] (Returns (boolD False))
        , ProbeCase "stage_terminal data with traversal None -> False" [itemCtrlD stDataTerm {riTrav = Nothing}] (Returns (boolD False))
        , ProbeCase "stage_terminal data with non-terminal traversal -> False" [itemCtrlD stDataTerm {riTrav = Just (travInitD dOff dLen, "")}] (Returns (boolD False))
        , ProbeCase "unsupported purpose tag 2 -> False" [itemCtrlD stTail {riPurpTag = 2}] (Returns (boolD False))
        , ProbeCase "item_commitment len 31 -> False" [itemCtrlD stHeader {riComm = BS.replicate 31 0xaa}] (Returns (boolD False))
        ]
    , -- 3. control_is_well_formed
      probe
        ledger
        "ss_redeemer_item_v1.control_is_well_formed.mint"
        (plam $ \args -> pboolData (pcontrolIsWellFormed # pat 0 args))
        [ ProbeCase "cost: valid stage_data with valid traversal" [itemCtrlD stData] (Returns (boolD True))
        , ProbeCase "valid stage_terminal data" [itemCtrlD stDataTerm] (Returns (boolD True))
        , ProbeCase "valid stage_header (no traversal)" [itemCtrlD stHeader] (Returns (boolD True))
        , ProbeCase "outer ok but invalid inner traversal (bad version) -> False" [itemCtrlD stData {riTrav = Just (Constr 0 [I 2, I 0, I dOff, I dLen, I 0, B (h32 0x01), optionD Nothing, optionD Nothing, optionD Nothing], "")}] (Returns (boolD False))
        ]
    , -- 4. initial_control_v1
      probe
        ledger
        "ss_redeemer_item_v1.initial_control_v1.mint"
        ( plam $ \args ->
            pinitialControlV1
              # (pasInt # pat 0 args)
              # (pasInt # pat 1 args)
              # (pasInt # pat 2 args)
              # (pasInt # pat 3 args)
              # (pasByteStr # pat 4 args)
              # (pasInt # pat 5 args)
              # (pasInt # pat 6 args)
        )
        [ ProbeCase "cost: mode_data absent expected" [I 1, I 0, I 2, I totLen, B itemComm, I (-1), I (-1)] (Returns (itemCtrlD stHeader))
        , ProbeCase "mode_descriptor with expected pointer (3, 1)" [I 0, I 1, I 3, I totLen, B itemComm, I 3, I 1] (Returns (itemCtrlD (mkInitItemSpec 0 1 3 totLen itemComm 3 1)))
        , ProbeCase "invalid mode 2 -> Fails" [I 2, I 0, I 2, I totLen, B itemComm, I (-1), I (-1)] Fails
        , ProbeCase "item_index >= item_count -> Fails" [I 1, I 2, I 2, I totLen, B itemComm, I (-1), I (-1)] Fails
        , ProbeCase "bad expected_purpose_tag 4 -> Fails" [I 1, I 0, I 2, I totLen, B itemComm, I 4, I 0] Fails
        , ProbeCase "bad commitment length 16 -> Fails" [I 1, I 0, I 2, I totLen, B (BS.replicate 16 0x01), I (-1), I (-1)] Fails
        ]
    , -- 5. initial_control_hash
      probe
        ledger
        "ss_redeemer_item_v1.initial_control_hash.mint"
        ( plam $ \args ->
            pB $
              pinitialControlHash
                # (pasInt # pat 0 args)
                # (pasInt # pat 1 args)
                # (pasInt # pat 2 args)
                # (pasInt # pat 3 args)
                # (pasByteStr # pat 4 args)
                # (pasInt # pat 5 args)
                # (pasInt # pat 6 args)
        )
        [ ProbeCase "cost: mode_data initial hash" [I 1, I 0, I 2, I totLen, B itemComm, I (-1), I (-1)] (Returns (B (hashItemControlModel stHeader)))
        , ProbeCase "mode_descriptor expected (6, 2)" [I 0, I 0, I 1, I totLen, B itemComm, I 6, I 2] (Returns (B (hashItemControlModel (mkInitItemSpec 0 0 1 totLen itemComm 6 2))))
        , ProbeCase "total_length = 0 -> Fails" [I 1, I 0, I 2, I 0, B itemComm, I (-1), I (-1)] Fails
        ]
    , -- 6. encode_control_v1
      probe
        ledger
        "ss_redeemer_item_v1.encode_control_v1.mint"
        (plam $ \args -> pB (pencodeControlV1 # pat 0 args))
        [ ProbeCase "cost: encode stage_data (with Some traversal)" [itemCtrlD stData] (Returns (B (encodeItemControlModel stData)))
        , ProbeCase "encode stage_header (None traversal)" [itemCtrlD stHeader] (Returns (B (encodeItemControlModel stHeader)))
        , ProbeCase "encode stage_terminal (data)" [itemCtrlD stDataTerm] (Returns (B (encodeItemControlModel stDataTerm)))
        , ProbeCase "ill-formed control -> Fails" [itemCtrlD stHeader {riVer = 2}] Fails
        ]
    , -- 7. hash_outer_with_checked_optional_traversal
      probe
        ledger
        "ss_redeemer_item_v1.hash_outer_with_checked_optional_traversal.mint"
        (plam $ \args -> pB (phashOuterWithCheckedOptionalTraversal # pat 0 args # (pasByteStr # pat 1 args)))
        [ ProbeCase "cost: stage_header with None cbor" [itemCtrlD stHeader, B "\xd8\x7a\x80"] (Returns (B (hashItemControlModel stHeader)))
        , ProbeCase "stage_data with Some trav cbor" [itemCtrlD stData, B ("\xd8\x79\x9f" <> encodeTravInitModel dOff dLen <> "\xff")] (Returns (B (hashItemControlModel stData)))
        , ProbeCase "ill-formed outer -> Fails" [itemCtrlD stHeader {riTotLen = 0}, B "\xd8\x7a\x80"] Fails
        ]
    , -- 8. stage_data_outer_control_prefix_v1
      probe
        ledger
        "ss_redeemer_item_v1.stage_data_outer_control_prefix_v1.mint"
        (plam $ \args -> pB (pstageDataOuterControlPrefixV1 # pat 0 args))
        [ ProbeCase "cost: valid stage_data prefix" [itemCtrlD stData] (Returns (B (encodeItemPrefixModel stData)))
        , ProbeCase "non-stage_data -> Fails" [itemCtrlD stHeader] Fails
        ]
    , -- 9. stage_data_some_traversal_hash_prefix_v1
      probe
        ledger
        "ss_redeemer_item_v1.stage_data_some_traversal_hash_prefix_v1.mint"
        (plam $ \args -> pB (pstageDataSomeTraversalHashPrefixV1 # pat 0 args))
        [ ProbeCase "cost: valid stage_data hash prefix" [itemCtrlD stData] (Returns (B ("MidgardRedeemerItemProofControlV1" <> encodeItemPrefixModel stData <> "\xd8\x79\x9f")))
        , ProbeCase "wrong stage -> Fails" [itemCtrlD stTail] Fails
        ]
    , -- 10. hash_stage_data_from_authenticated_prefix_v1
      probe
        ledger
        "ss_redeemer_item_v1.hash_stage_data_from_authenticated_prefix_v1.mint"
        (plam $ \args -> pB (phashStageDataFromAuthenticatedPrefixV1 # (pasByteStr # pat 0 args) # (pasByteStr # pat 1 args)))
        [ ProbeCase "cost: hash from prefix + traversal cbor" [B ("MidgardRedeemerItemProofControlV1" <> encodeItemPrefixModel stData <> "\xd8\x79\x9f"), B (encodeTravInitModel dOff dLen)] (Returns (B (hashItemControlModel stData)))
        ]
    , -- 11. hash_stage_data_outer_with_checked_traversal_v1
      probe
        ledger
        "ss_redeemer_item_v1.hash_stage_data_outer_with_checked_traversal_v1.mint"
        (plam $ \args -> pB (phashStageDataOuterWithCheckedTraversalV1 # pat 0 args # (pasByteStr # pat 1 args)))
        [ ProbeCase "cost: stage_data hash with checked traversal" [itemCtrlD stData, B (encodeTravInitModel dOff dLen)] (Returns (B (hashItemControlModel stData)))
        , ProbeCase "wrong stage -> Fails" [itemCtrlD stDataTerm, B (encodeTravTerminalModel dOff dLen sum42)] Fails
        ]
    , -- 12. decode_control_v1
      probe
        ledger
        "ss_redeemer_item_v1.decode_control_v1.mint"
        (plam $ \args -> pdecodeControlV1 # (pasByteStr # pat 0 args))
        [ ProbeCase "cost: decode stage_data (Some traversal)" [B (encodeItemControlModel stData)] (Returns (itemCtrlD stData))
        , ProbeCase "decode stage_header (None traversal)" [B (encodeItemControlModel stHeader)] (Returns (itemCtrlD stHeader))
        , ProbeCase "decode stage_terminal (data)" [B (encodeItemControlModel stDataTerm)] (Returns (itemCtrlD stDataTerm))
        , ProbeCase "decode big ex_steps >= 2^64 (bignum 0xc2)" [B (encodeItemControlModel stDescBigSteps)] (Returns (itemCtrlD stDescBigSteps))
        , ProbeCase "non-canonical indefinite array 0x9f -> Fails" [B ("\x9f" <> BS.drop 1 (encodeItemControlModel stHeader) <> "\xff")] Fails
        , ProbeCase "trailing byte -> Fails" [B (encodeItemControlModel stHeader <> "\x00")] Fails
        , ProbeCase "non-minimal uint encoding -> Fails" [B ("\x90\x18\x01" <> BS.drop 2 (encodeItemControlModel stHeader))] Fails
        , ProbeCase "non-canonical leading zero in bignum -> Fails" [B (BS.take (BS.length (encodeItemPrefixModel stDescTerm) - 2) (encodeItemPrefixModel stDescTerm) <> "\xc2\x49\x00\x00\x00\x00\x00\x00\x00\x00\x01\xd8\x7a\x80")] Fails
        ]
    , -- 13. hash_control_v1
      probe
        ledger
        "ss_redeemer_item_v1.hash_control_v1.mint"
        (plam $ \args -> pB (phashControlV1 # pat 0 args))
        [ ProbeCase "cost: hash stage_data" [itemCtrlD stData] (Returns (B (hashItemControlModel stData)))
        , ProbeCase "hash stage_header" [itemCtrlD stHeader] (Returns (B (hashItemControlModel stHeader)))
        , ProbeCase "ill-formed -> Fails" [itemCtrlD stHeader {riItemIdx = -1}] Fails
        ]
    , -- 14. descriptor_v1
      probe
        ledger
        "ss_redeemer_item_v1.descriptor_v1.mint"
        (plam $ \args -> pmaybeData (pdescriptorV1 # pat 0 args))
        [ ProbeCase "cost: stage_data -> Some descriptor" [itemCtrlD stData] (Returns (optionD (Just (itemDescriptorD stData))))
        , ProbeCase "stage_terminal descriptor -> Some descriptor" [itemCtrlD stDescTerm] (Returns (optionD (Just (itemDescriptorD stDescTerm))))
        , ProbeCase "stage_tail -> None" [itemCtrlD stTail] (Returns (optionD Nothing))
        , ProbeCase "stage_header -> None" [itemCtrlD stHeader] (Returns (optionD Nothing))
        , ProbeCase "ill-formed -> None" [itemCtrlD stData {riVer = 9}] (Returns (optionD Nothing))
        ]
    , -- 15. finalize_v1
      probe
        ledger
        "ss_redeemer_item_v1.finalize_v1.mint"
        (plam $ \args -> pmaybeData (pfinalizeV1 # pat 0 args))
        [ ProbeCase "cost: stage_terminal data -> Some summary" [itemCtrlD stDataTerm] (Returns (optionD (Just sum42)))
        , ProbeCase "stage_terminal descriptor -> None" [itemCtrlD stDescTerm] (Returns (optionD Nothing))
        , ProbeCase "stage_data (not terminal) -> None" [itemCtrlD stData] (Returns (optionD Nothing))
        ]
    , -- 16. next_source_span_v1
      probe
        ledger
        "ss_redeemer_item_v1.next_source_span_v1.mint"
        (plam $ \args -> pmaybeData (pnextSourceSpanV1 # pat 0 args))
        [ ProbeCase "cost: stage_header (totLen < 28)" [itemCtrlD stHeader] (Returns (optionD (Just (itemSpanD 0 totLen))))
        , ProbeCase "stage_header (totLen > 28 capped at 28)" [itemCtrlD stBigHeader] (Returns (optionD (Just (itemSpanD 0 28))))
        , ProbeCase "stage_tail" [itemCtrlD stTail] (Returns (optionD (Just (itemSpanD (dOff + dLen) (totLen - dOff - dLen)))))
        , ProbeCase "stage_data delegates to traversal" [itemCtrlD stData] (Returns (optionD (Just (itemSpanD dOff dLen))))
        , ProbeCase "stage_terminal -> None" [itemCtrlD stDataTerm] (Returns (optionD Nothing))
        , ProbeCase "ill-formed -> None" [itemCtrlD stHeader {riTotLen = 0}] (Returns (optionD Nothing))
        ]
    , -- 17. prevalidated_next_source_span
      probe
        ledger
        "ss_redeemer_item_v1.prevalidated_next_source_span.mint"
        (plam $ \args -> pmaybeData (pprevalidatedNextSourceSpan # pat 0 args))
        [ ProbeCase "cost: stage_data span" [itemCtrlD stData] (Returns (optionD (Just (itemSpanD dOff dLen))))
        , ProbeCase "stage_tail span" [itemCtrlD stTail] (Returns (optionD (Just (itemSpanD (dOff + dLen) (totLen - dOff - dLen)))))
        ]
    , -- 18. authenticate_source_window
      probe
        ledger
        "ss_redeemer_item_v1.authenticate_source_window.mint"
        (plam $ \args -> pauthenticateSourceWindow # pat 0 args # pat 1 args # pat 2 args)
        [ ProbeCase "cost: single-chunk header window" [itemCtrlD stHeader, optionD (Just (itemSpanD 0 totLen)), itemWitnessD (Constr 0 []) (Just proof0) Nothing] (Returns (optionD (Just (optionD (Just (B itemBytes))))))
        , ProbeCase "multi-chunk straddling tail window" [itemCtrlD stBigTail, optionD (Just (itemSpanD (bigDOff + bigDLen) (bigTotLen - bigDOff - bigDLen))), itemWitnessD (Constr 1 []) (Just bigProof0) (Just bigProof1)] (Returns (optionD (Just (optionD (Just (B (BS.drop (fromInteger (bigDOff + bigDLen)) bigItemBytes)))))))
        , ProbeCase "span=None with no proofs -> Some(None)" [itemCtrlD stDataTerm, optionD Nothing, itemWitnessD (Constr 3 []) Nothing Nothing] (Returns (optionD (Just (optionD Nothing))))
        , ProbeCase "span=None with extra proof -> None" [itemCtrlD stDataTerm, optionD Nothing, itemWitnessD (Constr 3 []) (Just proof0) Nothing] (Returns (optionD Nothing))
        , ProbeCase "zero-length span with no proofs -> Some(Some empty)" [itemCtrlD stHeader, optionD (Just (itemSpanD 2 0)), itemWitnessD (Constr 0 []) Nothing Nothing] (Returns (optionD (Just (optionD (Just (B ""))))))
        , ProbeCase "single-chunk with unexpected next_chunk_proof -> None" [itemCtrlD stHeader, optionD (Just (itemSpanD 0 totLen)), itemWitnessD (Constr 0 []) (Just proof0) (Just proof0)] (Returns (optionD Nothing))
        , ProbeCase "multi-chunk missing next_chunk_proof -> None" [itemCtrlD stBigTail, optionD (Just (itemSpanD (bigDOff + bigDLen) (bigTotLen - bigDOff - bigDLen))), itemWitnessD (Constr 1 []) (Just bigProof0) Nothing] (Returns (optionD Nothing))
        , ProbeCase "out-of-bounds span -> None" [itemCtrlD stHeader, optionD (Just (itemSpanD 0 (totLen + 1))), itemWitnessD (Constr 0 []) (Just proof0) Nothing] (Returns (optionD Nothing))
        ]
    , -- 19. prevalidated_open_header
      probe
        ledger
        "ss_redeemer_item_v1.prevalidated_open_header.mint"
        (plam $ \args -> pprevalidatedOpenHeader # pat 0 args # (pasByteStr # pat 1 args))
        [ ProbeCase "cost: valid open header" [itemCtrlD stHeader, B itemBytes] (Returns (Constr 0 [itemCtrlD stTail]))
        , ProbeCase "wrong outer array count 3 -> Invalid" [itemCtrlD stHeader, B "\x83\x00\x00\x41\x18"] (Returns (Constr 1 []))
        , ProbeCase "unsupported purpose tag 2 -> Invalid" [itemCtrlD stHeader, B "\x84\x02\x00\x42\x18\x2a\x82\x01\x02"] (Returns (Constr 1 []))
        , ProbeCase "expected pointer mismatch -> Invalid" [itemCtrlD (mkInitItemSpec 1 0 2 totLen itemComm 1 0), B itemBytes] (Returns (Constr 1 []))
        ]
    , -- 20. prevalidated_open_tail
      probe
        ledger
        "ss_redeemer_item_v1.prevalidated_open_tail.mint"
        (plam $ \args -> pprevalidatedOpenTail # pat 0 args # (pasByteStr # pat 1 args))
        [ ProbeCase "cost: valid open tail (mode_data -> stage_data)" [itemCtrlD stTail, B tailBytes] (Returns (Constr 0 [itemCtrlD stData]))
        , ProbeCase "valid open tail (mode_descriptor -> stage_terminal)" [itemCtrlD stDescTail, B tailBytes] (Returns (Constr 0 [itemCtrlD stDescTerm]))
        , ProbeCase "trailing byte in tail -> Invalid" [itemCtrlD stTail, B (tailBytes <> "\x00")] (Returns (Constr 1 []))
        , ProbeCase "wrong array count 3 -> Invalid" [itemCtrlD stTail, B "\x83\x01\x02\x03"] (Returns (Constr 1 []))
        ]
    , -- 21. step_v1
      probe
        ledger
        "ss_redeemer_item_v1.step_v1.mint"
        (plam $ \args -> pmaybeData (pstepV1 # pat 0 args # pat 1 args))
        [ ProbeCase "cost: header -> tail" [itemCtrlD stHeader, itemWitnessD (Constr 0 []) (Just proof0) Nothing] (Returns (optionD (Just (Constr 0 [itemCtrlD stTail]))))
        , ProbeCase "tail -> data" [itemCtrlD stTail, itemWitnessD (Constr 1 []) (Just proof0) Nothing] (Returns (optionD (Just (Constr 0 [itemCtrlD stData]))))
        , ProbeCase "data scalar traverse -> stage_integer" [itemCtrlD stData, itemWitnessD (Constr 2 [Constr 1 []]) (Just proof0) Nothing] (Returns (optionD (Just (Constr 0 [itemCtrlD stDataIntStart]))))
        , ProbeCase "finish data -> stage_terminal" [itemCtrlD stDataTravDone, itemWitnessD (Constr 3 []) Nothing Nothing] (Returns (optionD (Just (Constr 0 [itemCtrlD stDataTerm]))))
        , ProbeCase "malformed data CBOR -> Some(Invalid)" [itemCtrlD stBadData, itemWitnessD (Constr 2 [Constr 0 []]) (Just badProof0) Nothing] (Returns (optionD (Just (Constr 1 []))))
        , ProbeCase "wrong action at header -> None" [itemCtrlD stHeader, itemWitnessD (Constr 1 []) (Just proof0) Nothing] (Returns (optionD Nothing))
        , ProbeCase "stage_terminal -> None" [itemCtrlD stDataTerm, itemWitnessD (Constr 3 []) Nothing Nothing] (Returns (optionD Nothing))
        ]
    , -- 22. descriptor_control_is_well_formed_v1
      probe
        ledger
        "ss_redeemer_item_v1.descriptor_control_is_well_formed_v1.mint"
        (plam $ \args -> pboolData (pdescriptorControlIsWellFormedV1 # pat 0 args))
        [ ProbeCase "cost: valid descriptor terminal" [itemCtrlD stDescTerm] (Returns (boolD True))
        , ProbeCase "valid descriptor header" [itemCtrlD stDescHeader] (Returns (boolD True))
        , ProbeCase "mode_data refused -> False" [itemCtrlD stHeader] (Returns (boolD False))
        , ProbeCase "stage_data refused -> False" [itemCtrlD stData] (Returns (boolD False))
        ]
    , -- 23. hash_descriptor_control_v1
      probe
        ledger
        "ss_redeemer_item_v1.hash_descriptor_control_v1.mint"
        (plam $ \args -> pB (phashDescriptorControlV1 # pat 0 args))
        [ ProbeCase "cost: valid descriptor hash" [itemCtrlD stDescTerm] (Returns (B (hashItemControlModel stDescTerm)))
        , ProbeCase "mode_data -> Fails" [itemCtrlD stHeader] Fails
        ]
    , -- 24. descriptor_step_v1
      probe
        ledger
        "ss_redeemer_item_v1.descriptor_step_v1.mint"
        (plam $ \args -> pmaybeData (pdescriptorStepV1 # pat 0 args # pboolArg 1 args # pat 2 args # pat 3 args))
        [ ProbeCase "cost: descriptor open header" [itemCtrlD stDescHeader, boolD False, proof0, optionD Nothing] (Returns (optionD (Just (Constr 0 [itemCtrlD stDescTail]))))
        , ProbeCase "descriptor open tail -> terminal" [itemCtrlD stDescTail, boolD True, proof0, optionD Nothing] (Returns (optionD (Just (Constr 0 [itemCtrlD stDescTerm]))))
        , ProbeCase "multi-chunk straddling descriptor tail -> terminal" [itemCtrlD stBigDescTail, boolD True, bigProof0, optionD (Just bigProof1)] (Returns (optionD (Just (Constr 0 [itemCtrlD stBigDescTerm]))))
        , ProbeCase "open_tail=True on stage_header -> None" [itemCtrlD stDescHeader, boolD True, proof0, optionD Nothing] (Returns (optionD Nothing))
        , ProbeCase "mode_data -> None" [itemCtrlD stHeader, boolD False, proof0, optionD Nothing] (Returns (optionD Nothing))
        ]
    , -- 25. descriptor_full_control
      probe
        ledger
        "ss_redeemer_item_v1.descriptor_full_control.mint"
        (plam $ \args -> pdescriptorFullControl # pat 0 args)
        [ ProbeCase "cost: lift 15-field DescriptorControl" [descCtrlD stDescTail] (Returns (itemCtrlD stDescTail))
        ]
    , -- 26. descriptor_auxiliary
      probe
        ledger
        "ss_redeemer_item_v1.descriptor_auxiliary.mint"
        (plam $ \args -> pdescriptorAuxiliary # pat 0 args)
        [ ProbeCase "cost: open_tail=True -> Constr 18" [descStepClaimD stDescTail True proof0 Nothing stDescTerm] (Returns (Constr 18 [optionD Nothing, itemCtrlD stDescTail, itemWitnessD (Constr 1 []) (Just proof0) Nothing]))
        , ProbeCase "open_tail=False -> Constr 18" [descStepClaimD stDescHeader False proof0 Nothing stDescTail] (Returns (Constr 18 [optionD Nothing, itemCtrlD stDescHeader, itemWitnessD (Constr 0 []) (Just proof0) Nothing]))
        ]
    , -- 27. descriptor_narrow_control
      probe
        ledger
        "ss_redeemer_item_v1.descriptor_narrow_control.mint"
        (plam $ \args -> pdescriptorNarrowControl # pat 0 args)
        [ ProbeCase "cost: narrow None-traversal control" [itemCtrlD stDescTerm] (Returns (descCtrlD stDescTerm))
        , ProbeCase "Some traversal -> Fails" [itemCtrlD stData] Fails
        ]
    ]
  where
    -- Small valid redeemer item: [0, 0, h'182a', [100, 200]] (Plutus Data integer 42)
    data42 = "\x18\x2a"
    (itemBytes, dOff, dLen) = mkRedeemerItemCbor 0 0 data42 100 200
    totLen = toInteger (BS.length itemBytes)
    tailBytes = BS.drop (fromInteger (dOff + dLen)) itemBytes
    (itemComm, proofs) = chunkProofsForItem 8 0 itemBytes
    proof0 = head proofs

    sum42 = dataSummaryIntD 42
    travInit = (travInitD dOff dLen, encodeTravInitModel dOff dLen)
    travDone = (travTerminalD dOff dLen sum42, encodeTravTerminalModel dOff dLen sum42)

    stHeader = mkInitItemSpec 1 0 2 totLen itemComm (-1) (-1)
    stTail = stHeader {riStage = 1, riPurpTag = 0, riPtrIdx = 0, riDataOff = dOff, riDataLen = dLen}
    stData = stTail {riStage = 2, riExMem = 100, riExSteps = 200, riTrav = Just travInit}
    stDataExpected = stData {riExpTag = 0, riExpPtr = 0}
    stDataTravDone = stData {riTrav = Just travDone}
    stDataIntStart = stData {riTrav = Just (travIntStartD dOff dLen, "")}
    stDataTerm = stDataTravDone {riStage = 3}

    stDescHeader = mkInitItemSpec 0 0 2 totLen itemComm (-1) (-1)
    stDescTail = stDescHeader {riStage = 1, riPurpTag = 0, riPtrIdx = 0, riDataOff = dOff, riDataLen = dLen}
    stDescTerm = stDescTail {riStage = 3, riExMem = 100, riExSteps = 200}
    stDescBigSteps = stDescTerm {riExSteps = 18_446_744_073_709_551_616 + 7}

    -- Multi-chunk (>4095 B) redeemer item whose tail straddles byte 4095!
    -- Header = 6 bytes (84 00 00 59 0f fa), payload = 4087 bytes -> tail starts at 4093 (2 bytes in chunk 0, rest in chunk 1!)
    bigData = BS.replicate 4087 0x00
    (bigItemBytes, bigDOff, bigDLen) = mkRedeemerItemCbor 0 0 bigData 1000 2000
    bigTotLen = toInteger (BS.length bigItemBytes)
    (bigComm, bigProofs) = chunkProofsForItem 8 0 bigItemBytes
    bigProof0 = bigProofs !! 0
    bigProof1 = bigProofs !! 1
    stBigHeader = mkInitItemSpec 1 0 1 bigTotLen bigComm (-1) (-1)
    stBigTail = stBigHeader {riStage = 1, riPurpTag = 0, riPtrIdx = 0, riDataOff = bigDOff, riDataLen = bigDLen}
    stBigDescTail = stBigTail {riMode = 0}
    stBigDescTerm = stBigDescTail {riStage = 3, riExMem = 1000, riExSteps = 2000}

    -- Malformed Plutus Data payload (text string 0x61 'a') for step_v1 -> Some(Invalid)
    (badBytes, badDOff, badDLen) = mkRedeemerItemCbor 0 0 "\x61\x61" 10 20
    badTotLen = toInteger (BS.length badBytes)
    (badComm, badProofs) = chunkProofsForItem 8 0 badBytes
    badProof0 = head badProofs
    stBadData =
      (mkInitItemSpec 1 0 1 badTotLen badComm (-1) (-1))
        { riStage = 2
        , riPurpTag = 0
        , riPtrIdx = 0
        , riDataOff = badDOff
        , riDataLen = badDLen
        , riExMem = 10
        , riExSteps = 20
        , riTrav = Just (travInitD badDOff badDLen, encodeTravInitModel badDOff badDLen)
        }

-- =============================================================================
-- 2. script_sources_raw_frame_v1 (12 probes)

rawFrameTests :: Ledger -> TestTree
rawFrameTests ledger =
  testGroup
    "script_sources_raw_frame_v1"
    [ -- 1. raw_item_int_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_item_int_v1.mint"
        (plam $ \args -> pI (pitemIntV1 # pat 0 args # (pasInt # pat 1 args)))
        [ ProbeCase "cost: read stage (index 8)" [frame28, I 8] (Returns (I 1))
        , ProbeCase "read source_count (index 9)" [frame28, I 9] (Returns (I 3))
        , ProbeCase "out-of-range index 28 -> Fails" [frame28, I 28] Fails
        , ProbeCase "negative index -1 -> Fails" [frame28, I (-1)] Fails
        , ProbeCase "bytes field read as int -> Fails" [frame28, I 0] Fails
        ]
    , -- 2. raw_item_bytes_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_item_bytes_v1.mint"
        (plam $ \args -> pB (pitemBytesV1 # pat 0 args # (pasInt # pat 1 args)))
        [ ProbeCase "cost: read signer_frontier (index 6)" [frame28, I 6] (Returns (B (h32 0x31)))
        , ProbeCase "read extension (index 28)" [frame29, I 28] (Returns (B extA))
        , ProbeCase "int field read as bytes -> Fails" [frame28, I 4] Fails
        ]
    , -- 3. raw_item_frontier_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_item_frontier_v1.mint"
        (plam $ \args -> plistToData # (pitemFrontierV1 # pat 0 args # (pasInt # pat 1 args)))
        [ ProbeCase "cost: non-empty frontier peaks (index 7)" [frameWithPeaks, I 7] (Returns (List [peakD (0, h32 0x71)]))
        , ProbeCase "empty frontier (index 7)" [frame28, I 7] (Returns (List []))
        , ProbeCase "non-list field -> Fails" [frame28, I 4] Fails
        ]
    , -- 4. raw_open_frame_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_open_frame_v1.mint"
        (plam $ \args -> popenFrameV1 # pat 0 args # pat 1 args # (pasInt # pat 2 args) # (pasInt # pat 3 args))
        [ ProbeCase "cost: open 29-item stage 1 frame" [preState, wit29, I 29, I 1] (Returns frame29)
        , ProbeCase "open 28-item stage 1 frame" [preState, wit28, I 28, I 1] (Returns frame28)
        , ProbeCase "open with non-empty resolved peaks" [preState, witPeaks, I 28, I 1] (Returns frameWithPeaks)
        , ProbeCase "invalid expected_item_count 27 -> Fails" [preState, wit28, I 27, I 1] Fails
        , ProbeCase "wrong stage 2 -> Fails" [preState, wit28, I 28, I 2] Fails
        , ProbeCase "bad transaction commitment -> Fails" [preStateBadComm, wit28, I 28, I 1] Fails
        , ProbeCase "non-canonical indefinite array -> Fails" [preState, oneStepWitD ("\x9f" <> BS.drop 2 cbor28 <> "\xff") succState28, I 28, I 1] Fails
        ]
    , -- 5. raw_splice_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_splice_v1.mint"
        (plam $ \args -> pB (pspliceV1 # (pasByteStr # pat 0 args) # (pasInt # pat 1 args) # (pasByteStr # pat 2 args) # (pasByteStr # pat 3 args)))
        [ ProbeCase "cost: splice middle bytes" [B "abcdef", I 2, B "cd", B "XYZ"] (Returns (B "abXYZef"))
        , ProbeCase "mismatch old_encoding -> Fails" [B "abcdef", I 2, B "xx", B "Y"] Fails
        , ProbeCase "negative offset -> Fails" [B "abcdef", I (-1), B "a", B "b"] Fails
        , ProbeCase "past end -> Fails" [B "abcdef", I 5, B "fg", B "h"] Fails
        ]
    , -- 6. raw_item_offset_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_item_offset_v1.mint"
        (plam $ \args -> pI (pitemOffsetV1 # pat 0 args # (pasInt # pat 1 args)))
        [ ProbeCase "cost: offset of redeemer_count (index 11)" [frame29, I 11] (Returns (I (offsetOf spec29 11)))
        , ProbeCase "offset 0 is array header len 2" [frame29, I 0] (Returns (I 2))
        , ProbeCase "offset at end (index 29) equals total len" [frame29, I 29] (Returns (I (toInteger (BS.length cbor29))))
        , ProbeCase "index out of range (30) -> Fails" [frame29, I 30] Fails
        ]
    , -- 7. raw_replace_items_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_replace_items_v1.mint"
        (plam $ \args -> pB (preplaceItemsV1 # pat 0 args # (pasByteStr # pat 1 args) # (pasInt # pat 2 args) # (pasInt # pat 3 args) # (pasByteStr # pat 4 args)))
        [ ProbeCase "cost: replace items 11..12 (redeemer_count + peaks)" [frame29, B cbor29, I 11, I 2, B (cborInt 1 <> encodeFrontierCBOR [(0, h32 0x99)])] (Returns (B (encodeRawWitnessCbor spec29 {rwRedCnt = 1, rwRedPeaks = [(0, h32 0x99)]})))
        , ProbeCase "item_count = 0 -> Fails" [frame29, B cbor29, I 11, I 0, B ""] Fails
        ]
    , -- 8. raw_replace_stage_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_replace_stage_v1.mint"
        (plam $ \args -> pB (preplaceStageV1 # pat 0 args # (pasByteStr # pat 1 args) # (pasInt # pat 2 args)))
        [ ProbeCase "cost: stage 1 -> 2" [frame28, B cbor28, I 2] (Returns (B (encodeRawWitnessCbor spec28 {rwStage = 2})))
        , ProbeCase "negative next_stage -> Fails" [frame28, B cbor28, I (-1)] Fails
        ]
    , -- 9. raw_append_extension_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_append_extension_v1.mint"
        (plam $ \args -> pB (pappendExtensionV1 # (pasByteStr # pat 0 args) # (pasByteStr # pat 1 args)))
        [ ProbeCase "cost: append 32B extension (28 -> 29)" [B cbor28, B extA] (Returns (B cbor29))
        , ProbeCase "already 29 items -> Fails" [B cbor29, B extA] Fails
        ]
    , -- 10. raw_replace_extension_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_replace_extension_v1.mint"
        (plam $ \args -> pB (preplaceExtensionV1 # (pasByteStr # pat 0 args) # (pasByteStr # pat 1 args) # (pasByteStr # pat 2 args)))
        [ ProbeCase "cost: replace extension extA -> extB" [B cbor29, B extA, B extB] (Returns (B (encodeRawWitnessCbor spec28 {rwExt = Just extB})))
        , ProbeCase "wrong old extension -> Fails" [B cbor29, B extB, B extA] Fails
        , ProbeCase "28-item witness -> Fails" [B cbor28, B extA, B extB] Fails
        ]
    , -- 11. raw_drop_extension_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_drop_extension_v1.mint"
        (plam $ \args -> pB (pdropExtensionV1 # (pasByteStr # pat 0 args) # (pasByteStr # pat 1 args)))
        [ ProbeCase "cost: drop 32B extension (29 -> 28)" [B cbor29, B extA] (Returns (B cbor28))
        , ProbeCase "wrong old extension -> Fails" [B cbor29, B extB] Fails
        ]
    , -- 12. raw_successor_is_exact_v1
      probe
        ledger
        "ss_redeemer_norm_v1.raw_successor_is_exact_v1.mint"
        (plam $ \args -> pboolData (psuccessorIsExactV1 # pat 0 args # pat 1 args # (pasByteStr # pat 2 args)))
        [ ProbeCase "cost: matching ScriptSources successor" [preState, wit28, B nextCbor28] (Returns (boolD True))
        , ProbeCase "wrong work_root -> False" [preState, wit28, B cbor29] (Returns (boolD False))
        , ProbeCase "wrong phase (phase 9 instead of 8) -> False" [preState, oneStepWitD cbor28 succWrongPhase, B nextCbor28] (Returns (boolD False))
        ]
    ]
  where
    extA = h32 0xaa
    extB = h32 0xbb
    spec28 = defaultRawWitnessSpec
    spec29 = spec28 {rwExt = Just extA}
    specPeaks = spec28 {rwResPeaks = [(0, h32 0x71)]}

    cbor28 = encodeRawWitnessCbor spec28
    cbor29 = encodeRawWitnessCbor spec29
    cborPeaks = encodeRawWitnessCbor specPeaks
    nextCbor28 = encodeRawWitnessCbor spec28 {rwStage = 2}

    frame28 = rawFrameD spec28
    frame29 = rawFrameD spec29
    frameWithPeaks = rawFrameD specPeaks

    txComm = txProofCommitmentModel 0 sampleCompactNormal sampleWsCompact sampleLengthsCbor
    ctxHash = hashValidationContextModel sampleContextCbor
    preState = machineStateD txComm ctxHash 0 8 5 (hashWorkWitnessModel 8 5 cbor28) 0 zero32
    preStateBadComm = machineStateD (h32 0xff) ctxHash 0 8 5 (hashWorkWitnessModel 8 5 cbor28) 0 zero32
    succState28 = machineStateD txComm ctxHash 0 8 6 (hashWorkWitnessModel 8 6 nextCbor28) 0 zero32
    succWrongPhase = machineStateD txComm ctxHash 0 9 6 (hashWorkWitnessModel 8 6 nextCbor28) 0 zero32

    wit28 = oneStepWitD cbor28 succState28
    wit29 = oneStepWitD cbor29 succState28
    witPeaks = oneStepWitD cborPeaks succState28

    offsetOf sp idx = 2 + sum [toInteger (BS.length bs) | bs <- take idx (encodeRawWitnessItems sp)]

-- =============================================================================
-- 3. script_sources_redeemer_normalization_v1 (14 probes)

redeemerNormTests :: Ledger -> TestTree
redeemerNormTests ledger =
  testGroup
    "script_sources_redeemer_normalization_v1"
    [ -- 13. norm_narrow_preimage_hash_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_narrow_preimage_hash_v1.mint"
        (plam $ \args -> pB (pnarrowPreimageHashV1 (pat 0 args) (pat 1 args)))
        [ ProbeCase "cost: narrow preimage hash" [curCtrlD, travFoldMapAct] (Returns (B (narrowPreimageHashModel curCtrlD travFoldMapAct)))
        ]
    , -- 14. norm_canonical_auxiliary_hash_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_canonical_auxiliary_hash_v1.mint"
        (plam $ \args -> pB (pcanonicalAuxiliaryHashV1 (pat 0 args)))
        [ ProbeCase "cost: auxiliary hash" [auxOpenHeader] (Returns (B (canonicalAuxHashModel auxOpenHeader)))
        ]
    , -- 15. norm_canonical_item_action_hash
      probe
        ledger
        "ss_redeemer_norm_v1.norm_canonical_item_action_hash.mint"
        (plam $ \args -> pB (pcanonicalItemActionHash # pat 0 args # pat 1 args # (pasInt # pat 2 args)))
        [ ProbeCase "cost: family 0 (fold_map)" [curCtrlD, witFoldMap, I 0] (Returns (B (canonicalItemActionHashModel curCtrlD witFoldMap 0)))
        , ProbeCase "family 1 (finalize_frame)" [curCtrlD, witFinalizeFrame, I 1] (Returns (B (canonicalItemActionHashModel curCtrlD witFinalizeFrame 1)))
        , ProbeCase "family 2 (open_header)" [curCtrlD, witOpenHeader, I 2] (Returns (B (canonicalItemActionHashModel curCtrlD witOpenHeader 2)))
        , ProbeCase "family 3 (open_tail)" [curCtrlD, witOpenTail, I 3] (Returns (B (canonicalItemActionHashModel curCtrlD witOpenTail 3)))
        , ProbeCase "family 4 (head, tag 2)" [curCtrlD, witHead2, I 4] (Returns (B (canonicalItemActionHashModel curCtrlD witHead2 4)))
        , ProbeCase "family 5 (attach_scalar)" [curCtrlD, witAttachScalar, I 5] (Returns (B (canonicalItemActionHashModel curCtrlD witAttachScalar 5)))
        , ProbeCase "family 6 (fold_list)" [curCtrlD, witFoldList, I 6] (Returns (B (canonicalItemActionHashModel curCtrlD witFoldList 6)))
        , ProbeCase "family 7 (advance)" [curCtrlD, witAdvance, I 7] (Returns (B (canonicalItemActionHashModel curCtrlD witAdvance 7)))
        , ProbeCase "family 8 (finish_data)" [curCtrlD, witFinishData, I 8] (Returns (B (canonicalItemActionHashModel curCtrlD witFinishData 8)))
        , ProbeCase "family 9 (invalid via OpenHeader)" [curCtrlD, witOpenHeader, I 9] (Returns (B (canonicalItemActionHashModel curCtrlD witOpenHeader 9)))
        , ProbeCase "family 9 (invalid via Advance)" [curCtrlD, witAdvance, I 9] (Returns (B (canonicalItemActionHashModel curCtrlD witAdvance 9)))
        , ProbeCase "family 0 with chunk_proof=Some -> Fails" [curCtrlD, itemWitnessD (Constr 2 [travFoldMapAct]) (Just (I 1)) Nothing, I 0] Fails
        , ProbeCase "family 10 out of range -> Fails" [curCtrlD, witAdvance, I 10] Fails
        , ProbeCase "family 2 with wrong item_tag 1 -> Fails" [curCtrlD, witOpenTail, I 2] Fails
        ]
    , -- 16. norm_canonical_action_hash_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_canonical_action_hash_v1.mint"
        (plam $ \args -> pB (pcanonicalActionHashV1 # pat 0 args # (pasInt # pat 1 args)))
        [ ProbeCase "cost: Constr 18 family 2" [auxOpenHeader, I 2] (Returns (B (canonicalActionHashModel auxOpenHeader 2)))
        , ProbeCase "wrong aux tag 17 -> Fails" [Constr 17 [optionD Nothing, curCtrlD, witOpenHeader], I 2] Fails
        , ProbeCase "redeemer_control = Some -> Fails" [Constr 18 [optionD (Just (I 0)), curCtrlD, witOpenHeader], I 2] Fails
        ]
    , -- 17. norm_traversal_action_identity_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_traversal_action_identity_v1.mint"
        (plam $ \args -> pB (ptraversalActionIdentityV1 (pat 0 args)))
        [ ProbeCase "cost: Advance traversal action" [Constr 0 []] (Returns (B (travActionIdModel (Constr 0 []))))
        , ProbeCase "HeadScalar action" [Constr 1 []] (Returns (B (travActionIdModel (Constr 1 []))))
        ]
    , -- 18. norm_verify_raw_envelope_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_verify_raw_envelope_v1.mint"
        ( plam $ \args ->
            pmaybeData (pverifyRawEnvelopeV1 # pat 0 args # pat 1 args # pat 2 args # (pasByteStr # pat 3 args) # (pasInt # pat 4 args))
        )
        [ ProbeCase "cost: family 2 (open_header) normal step" [envPre, envTransNormal, auxOpenHeader, B expNextHash, I 2] (Returns (optionD (Just (envFactsD auxOpenHeader 2))))
        , ProbeCase "family 8 (finish_data) folds leaf & drops extension" [envPre, envTransFinish, auxFinishData, B expNextHash, I 8] (Returns (optionD (Just (envFactsD auxFinishData 8))))
        , ProbeCase "family 9 (invalid) rejected RedeemerMalformed successor" [envPre, envTransInvalid, auxOpenHeader, B zero32, I 9] (Returns (optionD (Just (envFactsD auxOpenHeader 9))))
        , ProbeCase "family 9 with non-zero expected_next -> None" [envPre, envTransInvalid, auxOpenHeader, B expNextHash, I 9] (Returns (optionD Nothing))
        , ProbeCase "wrong successor work_root -> None" [envPre, envTransBadSucc, auxOpenHeader, B expNextHash, I 2] (Returns (optionD Nothing))
        , ProbeCase "bad stage (2 instead of 1) on family 2 -> None" [envPre, envTransStage2, auxOpenHeader, B expNextHash, I 2] (Returns (optionD Nothing))
        , ProbeCase "bad stage (2) on family 8 short-circuits -> None" [envPre, envTransStage2, auxFinishData, B expNextHash, I 8] (Returns (optionD Nothing))
        , ProbeCase "28-item witness (missing extension) -> Fails" [envPre, oneStepWitD (encodeRawWitnessCbor defaultRawWitnessSpec) envSuccNormal, auxOpenHeader, B expNextHash, I 2] Fails
        , ProbeCase "non-initial output_total_count -> None" [envPre, envTransBadOutTot, auxOpenHeader, B expNextHash, I 2] (Returns (optionD Nothing))
        , ProbeCase "redeemer_count >= redeemer_total_count -> None" [envPre, envTransRedOob, auxOpenHeader, B expNextHash, I 2] (Returns (optionD Nothing))
        ]
    , -- 19. norm_carrier_identity
      probe
        ledger
        "ss_redeemer_norm_v1.norm_carrier_identity.mint"
        (plam $ \args -> pB (pcarrierIdentity (pat 0 args)))
        [ ProbeCase "cost: PreparedValidationResolutionStateV1" [preparedResD] (Returns (B (carrierIdModel preparedResD)))
        ]
    , -- 20. norm_envelope_commitment_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_envelope_commitment_v1.mint"
        ( plam $ \args ->
            pB $
              penvelopeCommitmentV1
                (pasByteStr # pat 0 args)
                (pasInt # pat 1 args)
                (pasByteStr # pat 2 args)
                (pasInt # pat 3 args)
                (pasByteStr # pat 4 args)
                (pasByteStr # pat 5 args)
                (pasByteStr # pat 6 args)
                (pasByteStr # pat 7 args)
                (pasInt # pat 8 args)
                (pasInt # pat 9 args)
                (pasByteStr # pat 10 args)
                (pasByteStr # pat 11 args)
                (pasByteStr # pat 12 args)
                (pasByteStr # pat 13 args)
                (pasByteStr # pat 14 args)
                (pasByteStr # pat 15 args)
        )
        [ ProbeCase
            "cost: envelope commitment"
            [ B es.esDepId
            , I es.esCarrier
            , B (carrierIdModel es.esBase)
            , I es.esActionFamily
            , B es.esAuxHash
            , B es.esActHash
            , B es.esCurPend
            , B es.esExpNext
            , I es.esRedCnt
            , I es.esRedTot
            , B es.esBinderH
            , B es.esTravH
            , B es.esOuterH
            , B es.esExecH
            , B es.esSettleH
            , B es.esExpNextDataH
            ]
            ( Returns
                ( B
                    ( envelopeCommitmentModel
                        es.esDepId
                        es.esCarrier
                        (carrierIdModel es.esBase)
                        es.esActionFamily
                        es.esAuxHash
                        es.esActHash
                        es.esCurPend
                        es.esExpNext
                        es.esRedCnt
                        es.esRedTot
                        es.esBinderH
                        es.esTravH
                        es.esOuterH
                        es.esExecH
                        es.esSettleH
                        es.esExpNextDataH
                    )
                )
            )
        ]
    , -- 21. norm_envelope_state_is_bound_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_envelope_state_is_bound_v1.mint"
        (plam $ \args -> pboolData (penvelopeStateIsBoundV1 # pat 0 args # (pasByteStr # pat 1 args) # (pasByteStr # pat 2 args)))
        [ ProbeCase "cost: valid script_sources carrier envelope" [envD, B es.esDepId, B es.esBinderH] (Returns (boolD True))
        , ProbeCase "valid cek_context carrier envelope" [envCekD, B es.esDepId, B es.esBinderH] (Returns (boolD True))
        , ProbeCase "script_sources carrier with non-empty next_control_data_hash -> False" [envelopeD es {esExpNextDataH = h32 0x77}, B es.esDepId, B es.esBinderH] (Returns (boolD False))
        , ProbeCase "wrong deployment_id -> False" [envD, B (h32 0xff), B es.esBinderH] (Returns (boolD False))
        , ProbeCase "wrong binder script hash -> False" [envD, B es.esDepId, B (h28 0xff)] (Returns (boolD False))
        , ProbeCase "redeemer_total_count > 16384 -> False" [envelopeD es {esRedTot = 16_385}, B es.esDepId, B es.esBinderH] (Returns (boolD False))
        ]
    , -- 22. norm_base_provenance_identity_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_base_provenance_identity_v1.mint"
        (plam $ \args -> pB (pbaseProvenanceIdentityV1 # pat 0 args))
        [ ProbeCase "cost: base provenance identity" [envD] (Returns (B provId))
        ]
    , -- 23. norm_execution_attestation_is_bound_to_envelope_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_execution_attestation_is_bound_to_envelope_v1.mint"
        ( plam $ \args ->
            pboolData $
              pexecutionAttestationIsBoundToEnvelopeV1
                (pat 0 args)
                (pat 1 args)
                (pasByteStr # pat 2 args)
                (pasByteStr # pat 3 args)
                (pasByteStr # pat 4 args)
                (pasByteStr # pat 5 args)
                (pasList # pat 6 args)
                (pasByteStr # pat 7 args)
        )
        [ ProbeCase "cost: valid family 4 executor in slice [4..7]" [attD, envD, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH] (Returns (boolD True))
        , ProbeCase "executor hash outside family 4 slice [4..7] (at index 3) -> False" [attWrongExecD, envWrongExecD, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH] (Returns (boolD False))
        , ProbeCase "actual_next != expected_next -> False" [attestedStateD es travActId (h32 0xee), envD, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH] (Returns (boolD False))
        , ProbeCase "action_family 10 out of range -> Fails" [attestedStateD es {esActionFamily = 10} travActId es.esExpNext, envD, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH] Fails
        ]
    , -- 24. norm_execution_attestation_settlement_is_exact_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_execution_attestation_settlement_is_exact_v1.mint"
        ( plam $ \args ->
            pboolData $
              pexecutionAttestationSettlementIsExactV1
                (pat 0 args)
                (pat 1 args)
                (pasByteStr # pat 2 args)
                (pasByteStr # pat 3 args)
                (pasByteStr # pat 4 args)
                (pasByteStr # pat 5 args)
                (pasList # pat 6 args)
                (pasByteStr # pat 7 args)
                (pasByteStr # pat 8 args)
                (pasByteStr # pat 9 args)
                (pat 10 args)
        )
        [ ProbeCase "cost: exact settlement" [attD, envD, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH, B awardH, B awardH, winningResD] (Returns (boolD True))
        , ProbeCase "wrong output script hash -> False" [attD, envD, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH, B awardH, B (h28 0xee), winningResD] (Returns (boolD False))
        , ProbeCase "wrong output state -> False" [attD, envD, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH, B awardH, B awardH, Constr 0 [I 2]] (Returns (boolD False))
        , ProbeCase "cek_context carrier refused -> False" [attCekD, envCekD, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH, B awardH, B awardH, winningResD] (Returns (boolD False))
        , ProbeCase "non-PreparedValidationResolutionStateV1 base -> Fails" [attD, envelopeD es {esBase = I 42}, B es.esDepId, B es.esBinderH, B es.esTravH, B es.esOuterH, List (B <$> execList21), B es.esSettleH, B awardH, B awardH, winningResD] Fails
        ]
    , -- 25. norm_execution_attested_state_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_execution_attested_state_v1.mint"
        (plam $ \args -> pexecutionAttestedStateV1 # pat 0 args # (pasByteStr # pat 1 args))
        [ ProbeCase "cost: build execution attested state" [outerNormD es travActId "pref" (travInitD 4 2) (foldMapTmplModel 1 0 4 2 0), B es.esExpNext] (Returns attD)
        ]
    , -- 26. norm_traversal_serialization_template_v1
      probe
        ledger
        "ss_redeemer_norm_v1.norm_traversal_serialization_template_v1.mint"
        (plam $ \args -> ptraversalSerializationTemplateV1 # pat 0 args # (pasInt # pat 1 args))
        [ ProbeCase "cost: fold_map template (family 0)" [travInitD 4 10, I 0] (Returns (foldMapTmplModel 1 0 4 10 0))
        , ProbeCase "finalize_frame template (family 1)" [travInitD 4 10, I 1] (Returns (finalizeFrameTmplModel 1 4 10 0))
        , ProbeCase "unsupported family 2 -> Fails" [travInitD 4 10, I 2] Fails
        ]
    ]
  where
    -- Action fixtures across all 10 families (0..9)
    curItemSpec = mkInitItemSpec 1 0 2 10 (h32 0x77) (-1) (-1)
    curCtrlD = itemCtrlD curItemSpec

    travFoldMapAct = Constr 7 [I 0, I 1, I 2, I 3, I 4, I 5]
    travFinalizeFrameAct = Constr 8 [I 0, I 1]
    travHead2Act = Constr 2 []
    travAttachScalarAct = Constr 5 [I 0]
    travFoldListAct = Constr 6 [I 0, I 1, I 2, I 3]
    travAdvanceAct = Constr 0 []

    witFoldMap = itemWitnessD (Constr 2 [travFoldMapAct]) Nothing Nothing
    witFinalizeFrame = itemWitnessD (Constr 2 [travFinalizeFrameAct]) Nothing Nothing
    witOpenHeader = itemWitnessD (Constr 0 []) Nothing Nothing
    witOpenTail = itemWitnessD (Constr 1 []) Nothing Nothing
    witHead2 = itemWitnessD (Constr 2 [travHead2Act]) Nothing Nothing
    witAttachScalar = itemWitnessD (Constr 2 [travAttachScalarAct]) Nothing Nothing
    witFoldList = itemWitnessD (Constr 2 [travFoldListAct]) Nothing Nothing
    witAdvance = itemWitnessD (Constr 2 [travAdvanceAct]) Nothing Nothing
    witFinishData = itemWitnessD (Constr 3 []) Nothing Nothing

    auxOpenHeader = Constr 18 [optionD Nothing, curCtrlD, witOpenHeader]
    auxFinishData = Constr 18 [optionD Nothing, curCtrlD, witFinishData]

    -- Envelope verification fixtures
    curPendingHash = h32 0xaa
    expNextHash = h32 0xbb
    envSpec29 = defaultRawWitnessSpec {rwExt = Just curPendingHash}
    witCbor29 = encodeRawWitnessCbor envSpec29
    nextNormalCbor = encodeRawWitnessCbor defaultRawWitnessSpec {rwExt = Just expNextHash}

    -- For family 8 (finish_data): folds redeemer_item_leaf_hash(0, 10, h32 0x77) & drops extension
    leaf0 = redeemerItemLeafHashModel 0 10 (h32 0x77)
    nextFinishCbor = encodeRawWitnessCbor defaultRawWitnessSpec {rwRedCnt = 1, rwRedPeaks = [(0, leaf0)], rwExt = Nothing}

    txComm = txProofCommitmentModel 0 sampleCompactNormal sampleWsCompact sampleLengthsCbor
    ctxHash = hashValidationContextModel sampleContextCbor
    envPre = machineStateD txComm ctxHash 0 8 10 (hashWorkWitnessModel 8 10 witCbor29) 0 zero32

    envSuccNormal = machineStateD txComm ctxHash 0 8 11 (hashWorkWitnessModel 8 11 nextNormalCbor) 0 zero32
    envSuccFinish = machineStateD txComm ctxHash 0 8 11 (hashWorkWitnessModel 8 11 nextFinishCbor) 0 zero32
    rejWitCbor = "\x84\x02" <> serialiseDataBS (Constr 24 [I 0]) <> defBytes (h32 0x12) <> "\x41\x80"
    envSuccInvalid = machineStateD txComm ctxHash 0 13 11 (hashWorkWitnessModel 13 11 rejWitCbor) 2 (hashRejectionCodeModel (Constr 24 [I 0]))
    envSuccBad = machineStateD txComm ctxHash 0 8 11 (h32 0xee) 0 zero32

    envTransNormal = oneStepWitD witCbor29 envSuccNormal
    envTransFinish = oneStepWitD witCbor29 envSuccFinish
    envTransInvalid = oneStepWitD witCbor29 envSuccInvalid
    envTransBadSucc = oneStepWitD witCbor29 envSuccBad
    envTransStage2 = oneStepWitD (encodeRawWitnessCbor envSpec29 {rwStage = 2}) envSuccNormal
    envTransBadOutTot = oneStepWitD (encodeRawWitnessCbor envSpec29 {rwOutTotCnt = 1}) envSuccNormal
    envTransRedOob = oneStepWitD (encodeRawWitnessCbor envSpec29 {rwRedCnt = 2, rwRedTotCnt = 2}) envSuccNormal

    envFactsD aux fam =
      Constr 0 [B curPendingHash, I 0, I 2, B (canonicalAuxHashModel aux), B (canonicalActionHashModel aux fam)]

    -- Attestation & settlement fixtures
    execList21 = [h28 (fromIntegral (0x10 + i)) | i <- [0 .. 20 :: Int]]
    execIdx5 = execList21 !! 5 -- inside family 4 slice [4..7]
    execIdx3 = execList21 !! 3 -- outside family 4 slice [4..7]
    es = defaultEnvelopeSpec {esExecH = execIdx5}
    esCek = es {esCarrier = 1, esExpNextDataH = h32 0x88}
    esWrongExec = es {esExecH = execIdx3}

    envD = envelopeD es
    envCekD = envelopeD esCek
    envWrongExecD = envelopeD esWrongExec

    travActId = h32 0x91
    awardH = h28 0x92
    attD = attestedStateD es travActId es.esExpNext
    attCekD = attestedStateD esCek travActId esCek.esExpNext
    attWrongExecD = attestedStateD esWrongExec travActId esWrongExec.esExpNext

    provId =
      baseProvenanceIdModel
        es.esCarrier
        (carrierIdModel es.esBase)
        (case envD of Constr 0 fs -> (case fs !! 19 of B h -> h; _ -> error "bad field 19"); _ -> error "bad env")
