{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

{- | Kernel probe test suite for @K127-lo-proof@ (Part 1 of 2 of
@ledger-output-proof-*@, 63 probes across @lo_proof_core_v1.ak@ and
@lo_proof_stages_v1.ak@):

* "Midgard.Lib.LedgerOutput.Proof.Raw" (100% of @ledger-output-proof-raw.ak@ +
  @ledger-output-proof-roles.ak@, 11 probes);
* "Midgard.Lib.LedgerOutput.Proof.Control" (all live functions of
  @ledger-output-proof-v1.ak@, 20 probes);
* "Midgard.Lib.LedgerOutput.Proof.Stages" (100% of
  @ledger-output-proof-stages.ak@, 16 probes);
* "Midgard.Lib.LedgerOutput.Proof.Descriptor" (100% of
  @ledger-output-proof-descriptor.ak@ + @ledger-output-descriptor-yield.ak@ +
  @ledger-output-proof-yield.ak@, 16 probes).
-}
module Kernels.LoProof1 (tests) where

import Data.ByteString qualified as BS
import Kernels.LoProof1Model
import Midgard.Lib.Context (txInputs, txRedeemers)
import Midgard.Lib.Data (pat, pcaseList, pconstr, pconstrOf)
import Midgard.Lib.LedgerOutput.Proof.Control hiding (pfactsAreExact)
import Midgard.Lib.LedgerOutput.Proof.Control qualified as Ctrl
import Midgard.Lib.LedgerOutput.Proof.Descriptor
import Midgard.Lib.LedgerOutput.Proof.Raw
import Midgard.Lib.LedgerOutput.Proof.Stages hiding (pfactsAreExact)
import Midgard.Lib.LedgerOutput.Proof.Stages qualified as Stg
import Midgard.Lib.LedgerOutput.Scan qualified as Scan
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxInInfo (..),
  TxId (..),
  TxOut (..),
  TxOutRef (..),
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), value)

-- Plutarch probe adapter helpers -----------------------------------------------

pboolD :: Term s PBool -> Term s PData
pboolD b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pfromBoolD :: Term s PData -> Term s PBool
pfromBoolD d = pconstr d (\t _ -> t #== 1)

pmaybeD :: (Term s a -> Term s PData) -> Term s (PMaybe a) -> Term s PData
pmaybeD f m = pmatch m $ \case
  PJust x -> pconstrOf 0 [f x]
  PNothing -> pconstant (Constr 1 [])

plistBS :: Term s (PBuiltinList PByteString) -> Term s PData
plistBS xs =
  plistData
    # ( ( pfix $ \self -> plam $ \ys ->
            pcaseList ys (pcon PNil) $ \h t -> pconsBuiltin # pB h # (self # t)
        )
          # xs
      )

pstepOutD :: Term s (PMaybe PStepResult) -> Term s PData
pstepOutD = pmaybeD $ \r ->
  pmatch r $ \case
    PAdvanced f -> pconstrOf 0 [pB (pencode # f)]
    PInvalidOutput -> pconstant (Constr 1 [])
    PInvalidReferenceScript -> pconstant (Constr 2 [])
    PNativeScriptNodeLimit -> pconstant (Constr 3 [])
    PNativeScriptDepthLimit -> pconstant (Constr 4 [])

-- Main test tree ---------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K127-lo-proof Part 1 (63 probes: raw, roles, control, stages, descriptor, yield)"
    [ testGroup "Raw & Roles (11 probes)" (rawAndRolesTests ledger)
    , testGroup "Control & Window/Fact Helpers (20 probes)" (controlTests ledger)
    , testGroup "Stages (16 probes)" (stagesTests ledger)
    , testGroup "Descriptor & Yield (16 probes)" (descriptorAndYieldTests ledger)
    ]

-- 1. Raw & Roles (11 probes) ---------------------------------------------------

rawAndRolesTests :: Ledger -> [TestTree]
rawAndRolesTests ledger =
  let (noRefCD, noRefW, noRefCbor, descD0, descCbor0, valSum0) = noRefFixture
      (_, noRefWAll, noRefCborAll, f0, f1, _, _) = withAllFacts noRefW descCbor0 descD0 noRefCD valSum0 Nothing
      winDig = h32 0xab
      noRefWithWinW = take 12 noRefW <> [Constr 0 [List [I 4, I 16, B winDig]]] <> drop 13 noRefW
      noRefWithWinCbor = encodeRawFrameM noRefWithWinW
      replacedIdxW = take 2 noRefW <> [I 7] <> drop 3 noRefW
      replacedIdxCbor = encodeRawFrameM replacedIdxW
   in [ probe
          ledger
          "lo_proof_core_v1.raw_encode_item.mint"
          (plam $ \args -> pB (pencodeItem # pat 0 args))
          [ ProbeCase "None -> d87a80" [Constr 1 []] (Returns (B "\xd8\x7a\x80"))
          , ProbeCase "Some(Int 5)" [Constr 0 [I 5]] (Returns (B "\xd8\x79\x9f\x05\xff"))
          , ProbeCase "cost: nested list with Some & bytes" [List [I 1, B "abc", Constr 0 [List [I 0, Constr 1 []]]]] (Returns (B (encodeRawItemM (List [I 1, B "abc", Constr 0 [List [I 0, Constr 1 []]]]))))
          , ProbeCase "map refused" [Map []] Fails
          , ProbeCase "foreign constr tag 2 refused" [Constr 2 []] Fails
          , ProbeCase "None with extra field refused" [Constr 1 [I 0]] Fails
          , ProbeCase "Some with 2 fields refused" [Constr 0 [I 0, I 1]] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.raw_open_encode.mint"
          (plam $ \args -> pB (pencode # (popen # (pasByteStr # pat 0 args))))
          [ ProbeCase "cost: long_terminal golden roundtrip" [B longTerminalCbor] (Returns (B longTerminalCbor))
          , ProbeCase "noRef terminal roundtrip" [B noRefCbor] (Returns (B noRefCbor))
          , ProbeCase "non-canonical indefinite array refused" [B ("\x9f" <> BS.drop 1 noRefCbor <> "\xff")] Fails
          , ProbeCase "wrong item count (16) refused" [B (encodeRawItemM (List (take 16 noRefW)))] Fails
          , ProbeCase "wrong version 2 refused" [B (encodeRawFrameM (I 2 : tail noRefW))] Fails
          , ProbeCase "stage 7 out of range refused" [B (encodeRawFrameM (take 1 noRefW <> [I 7] <> drop 2 noRefW))] Fails
          , ProbeCase "total_length 0 refused" [B (encodeRawFrameM (take 3 noRefW <> [I 0] <> drop 4 noRefW))] Fails
          , ProbeCase "31B item_commitment refused" [B (encodeRawFrameM (take 4 noRefW <> [B (BS.replicate 31 1)] <> drop 5 noRefW))] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.raw_item.mint"
          (plam $ \args -> pitem # (popen # (pasByteStr # pat 0 args)) # (pasInt # pat 1 args))
          [ ProbeCase "cost: stage item (index 1)" [B longTerminalCbor, I 1] (Returns (I 6))
          , ProbeCase "last fact item (index 16)" [B noRefCborAll, I 16] (Returns (noRefWAll !! 16))
          , ProbeCase "negative index refused" [B noRefCbor, I (-1)] Fails
          , ProbeCase "index 17 out of bounds refused" [B noRefCbor, I 17] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.raw_span_window.mint"
          ( plam $ \args ->
              pspanWindow
                (popen # (pasByteStr # pat 0 args))
                (pconstant (Constr 1 []))
                (\s l d -> pconstrOf 0 [plistData # (pconsBuiltin # pI s # (pconsBuiltin # pI l # (pconsBuiltin # pB d # pcon PNil)))])
          )
          [ ProbeCase "None window" [B noRefCbor] (Returns (Constr 1 []))
          , ProbeCase "cost: Some window (4, 16, digest)" [B noRefWithWinCbor] (Returns (Constr 0 [List [I 4, I 16, B winDig]]))
          ]
      , probe
          ledger
          "lo_proof_core_v1.raw_span_window_data.mint"
          (plam $ \args -> pspanWindowData # (pasInt # pat 0 args) # (pasInt # pat 1 args) # (pasByteStr # pat 2 args))
          [ ProbeCase "cost: encode span window data" [I 10, I 64, B winDig] (Returns (Constr 0 [List [I 10, I 64, B winDig]]))
          ]
      , probe
          ledger
          "lo_proof_core_v1.raw_fact.mint"
          (plam $ \args -> pmaybeD pB (pfact # (popen # (pasByteStr # pat 0 args)) # (pasInt # pat 1 args)))
          [ ProbeCase "empty fact role 0 -> None" [B noRefCbor, I 0] (Returns (Constr 1 []))
          , ProbeCase "cost: recorded fact role 0 -> Some" [B noRefCborAll, I 0] (Returns (Constr 0 [B f0]))
          , ProbeCase "recorded fact role 1 -> Some" [B noRefCborAll, I 1] (Returns (Constr 0 [B f1]))
          , ProbeCase "negative role refused" [B noRefCborAll, I (-1)] Fails
          , ProbeCase "role 4 out of range refused" [B noRefCborAll, I 4] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.raw_fact_data.mint"
          (plam $ \args -> pfactData # (pasByteStr # pat 0 args))
          [ ProbeCase "cost: wrap commitment" [B f0] (Returns (Constr 0 [B f0]))
          ]
      , probe
          ledger
          "lo_proof_core_v1.raw_replace.mint"
          (plam $ \args -> pB (pencode # (preplace # (popen # (pasByteStr # pat 0 args)) # (pasInt # pat 1 args) # pat 2 args)))
          [ ProbeCase "cost: replace output_index with 7" [B noRefCbor, I 2, I 7] (Returns (B replacedIdxCbor))
          , ProbeCase "replace fact 0" [B noRefCbor, I 13, Constr 0 [B f0]] (Returns (B (encodeRawFrameM (take 13 noRefW <> [Constr 0 [B f0]] <> drop 14 noRefW))))
          ]
      , probe
          ledger
          "lo_proof_core_v1.roles_stage_role.mint"
          (plam $ \args -> pB (pstageRole # (pasInt # pat 0 args)))
          [ ProbeCase "role 0 structure" [I 0] (Returns (B "V1VtLopStructureYield"))
          , ProbeCase "cost: role 11 structure assets" [I 11] (Returns (B "V1VtLopStructureAssetsYield"))
          , ProbeCase "role 22 datum close" [I 22] (Returns (B "V1VtLopDatumCloseYield"))
          , ProbeCase "role 23 span attestation" [I 23] (Returns (B "V1VtLopSpanYield"))
          , ProbeCase "role -1 refused" [I (-1)] Fails
          , ProbeCase "role 24 refused" [I 24] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.roles_descriptor_role.mint"
          (plam $ \args -> pB (pdescriptorRole # (pasInt # pat 0 args)))
          [ ProbeCase "role 0 scan facts" [I 0] (Returns (B "V1VtLopDescScanFactsYield"))
          , ProbeCase "cost: role 2 datum summary" [I 2] (Returns (B "V1VtLopDescDatumSummaryYield"))
          , ProbeCase "role 3 value summary" [I 3] (Returns (B "V1VtLopDescValueSummaryYield"))
          , ProbeCase "role 4 refused" [I 4] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.roles_stage_attestation_roles.mint"
          (plam $ \args -> plistBS (pstageAttestationRoles # (pasInt # pat 0 args)))
          [ ProbeCase "role 5 integer attach" [I 5] (Returns (List [B "V1VtLopScalarIntegerYield"]))
          , ProbeCase "role 7 integer advance" [I 7] (Returns (List [B "V1VtLopScalarIntegerYield"]))
          , ProbeCase "cost: role 17 bytes attach" [I 17] (Returns (List [B "V1VtLopScalarBytesYield"]))
          , ProbeCase "role 18 bytes advance" [I 18] (Returns (List [B "V1VtLopScalarBytesYield"]))
          , ProbeCase "role 0 no attestation roles" [I 0] (Returns (List []))
          ]
      ]

-- 2. Control & Window/Fact Helpers (20 probes) ---------------------------------

controlTests :: Ledger -> [TestTree]
controlTests ledger =
  let (noRefCD, noRefW, noRefCbor, noRefDescD, noRefDescCbor, noRefValSum) = noRefFixture
      (smallRefCD, _, smallRefCbor, smallRefDescD, smallRefDescCbor, smallRefValSum, smallRefDig, _) = smallRefFixture
      (smallDatCD, _, smallDatCbor, _, smallDatDescCbor, smallDatValSum, smallDatSum) = smallDatumFixture
      (natRefCD, _, natRefCbor, _, _, _) = nativeRefFixture
      (noRefCDAll, _, _, f0, f1, f2, f3) = withAllFacts noRefW noRefDescCbor noRefDescD noRefCD noRefValSum Nothing
      (initCD, _, initCbor) = mkProofCtrl 0 3 100 (h32 0xaa) initialScanCtrl Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      badStageCD = case initCD of
        Constr 0 fs -> Constr 0 (take 1 fs <> [I 6] <> drop 2 fs)
        _ -> error "badStageCD"
      badWinCD = case initCD of
        Constr 0 fs -> Constr 0 (take 12 fs <> [Constr 0 [Constr 0 [I 0, I 10, B (h32 1)]]] <> drop 13 fs)
        _ -> error "badWinCD"
      -- 1-chunk and 2-chunk items for chunk_window & output_span authentication
      oneChunkBs = smallRefOutput
      (oneComm, _, _) = boundedItemCommitmentM 2 0 oneChunkBs
      cpOne = chunkProofAt 2 0 oneChunkBs 0
      twoChunkBs = BS.replicate 4095 0x61 <> BS.replicate 100 0x62
      (twoComm, _, _) = boundedItemCommitmentM 2 1 twoChunkBs
      cpTwo0 = chunkProofAt 2 1 twoChunkBs 0
      cpTwo1 = chunkProofAt 2 1 twoChunkBs 1
      winBs = "0123456789abcdef"
      winRec = Constr 0 [Constr 0 [I 10, I 16, B (blake256 winBs)]]
   in [ probe
          ledger
          "lo_proof_core_v1.control_is_well_formed.mint"
          (plam $ \args -> pboolD (pcontrolIsWellFormed # pfromProofControlData (pat 0 args)))
          [ ProbeCase "initial control valid" [initCD] (Returns (boolD True))
          , ProbeCase "noRef terminal valid" [noRefCD] (Returns (boolD True))
          , ProbeCase "smallRef Plutus terminal valid" [smallRefCD] (Returns (boolD True))
          , ProbeCase "smallDatum terminal valid" [smallDatCD] (Returns (boolD True))
          , ProbeCase "cost: nativeRef terminal valid" [natRefCD] (Returns (boolD True))
          , ProbeCase "terminal with all 4 facts valid" [noRefCDAll] (Returns (boolD True))
          , ProbeCase "stage 6 with initial scan rejected" [badStageCD] (Returns (boolD False))
          , ProbeCase "span_window in stage 0 rejected" [badWinCD] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_terminal_is_exact.mint"
          (plam $ \args -> pboolD (pterminalIsExact # pfromProofControlData (pat 0 args)))
          [ ProbeCase "cost: terminal control -> True" [smallRefCD] (Returns (boolD True))
          , ProbeCase "initial stage 0 -> False" [initCD] (Returns (boolD False))
          , ProbeCase "malformed terminal -> False" [badStageCD] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_facts_complete.mint"
          (plam $ \args -> pboolD (pfactsComplete # pfromProofControlData (pat 0 args)))
          [ ProbeCase "no facts -> False" [noRefCD] (Returns (boolD False))
          , ProbeCase "cost: all 4 facts -> True" [noRefCDAll] (Returns (boolD True))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_initial.mint"
          (plam $ \args -> ptoProofControlData (pinitialControl # (pasInt # pat 0 args) # (pasInt # pat 1 args) # (pasByteStr # pat 2 args)))
          [ ProbeCase "cost: valid initial (3, 100, comm)" [I 3, I 100, B (h32 0xaa)] (Returns initCD)
          , ProbeCase "negative output_index refused" [I (-1), I 100, B (h32 0xaa)] Fails
          , ProbeCase "zero total_length refused" [I 0, I 0, B (h32 0xaa)] Fails
          , ProbeCase "short commitment refused" [I 0, I 10, B "short"] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_encode_initial.mint"
          (plam $ \args -> pB (pencodeInitialControl # (pasInt # pat 0 args) # (pasInt # pat 1 args) # (pasByteStr # pat 2 args)))
          [ ProbeCase "cost: matches raw frame encoding" [I 3, I 100, B (h32 0xaa)] (Returns (B initCbor))
          , ProbeCase "negative output_index refused" [I (-1), I 10, B (h32 0xaa)] Fails
          , ProbeCase "zero total_length refused" [I 0, I 0, B (h32 0xaa)] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_encode.mint"
          (plam $ \args -> pB (pencodeControl # pfromProofControlData (pat 0 args)))
          [ ProbeCase "initial control" [initCD] (Returns (B initCbor))
          , ProbeCase "noRef terminal" [noRefCD] (Returns (B noRefCbor))
          , ProbeCase "smallRef Plutus terminal" [smallRefCD] (Returns (B smallRefCbor))
          , ProbeCase "smallDatum terminal" [smallDatCD] (Returns (B smallDatCbor))
          , ProbeCase "cost: nativeRef terminal" [natRefCD] (Returns (B natRefCbor))
          , ProbeCase "ill-formed control refused" [badStageCD] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_decode.mint"
          (plam $ \args -> ptoProofControlData (pdecodeControl # (pasByteStr # pat 0 args)))
          [ ProbeCase "initial control roundtrip" [B initCbor] (Returns initCD)
          , ProbeCase "noRef terminal roundtrip" [B noRefCbor] (Returns noRefCD)
          , ProbeCase "smallRef Plutus terminal roundtrip" [B smallRefCbor] (Returns smallRefCD)
          , ProbeCase "smallDatum terminal roundtrip" [B smallDatCbor] (Returns smallDatCD)
          , ProbeCase "cost: nativeRef terminal roundtrip" [B natRefCbor] (Returns natRefCD)
          , ProbeCase "long_terminal golden decodes identically" [B longTerminalCbor] Succeeds
          , ProbeCase "truncated CBOR refused" [B (BS.take 10 noRefCbor)] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_auth_chunk_window.mint"
          ( plam $ \args ->
              pmaybeD
                (\pr -> pmatch pr $ \(PPair bs off) -> plistData # (pconsBuiltin # pB bs # (pconsBuiltin # pI off # pcon PNil)))
                ( pauthenticatedChunkWindowForOutput
                    # (pasInt # pat 0 args)
                    # (pasInt # pat 1 args)
                    # (pasByteStr # pat 2 args)
                    # (pasInt # pat 3 args)
                    # pat 4 args
                    # pfromBoolD (pat 5 args)
                )
          )
          [ ProbeCase "1-chunk window at offset 5" [I 0, I (toInteger (BS.length oneChunkBs)), B oneComm, I 5, Constr 1 [cpOne, Constr 1 []], boolD True] (Returns (Constr 0 [List [B oneChunkBs, I 5]]))
          , ProbeCase "cost: 2-chunk window with following chunk" [I 1, I (toInteger (BS.length twoChunkBs)), B twoComm, I 4090, Constr 1 [cpTwo0, Constr 0 [cpTwo1]], boolD True] (Returns (Constr 0 [List [B twoChunkBs, I 4090]]))
          , ProbeCase "2-chunk missing required following -> None" [I 1, I (toInteger (BS.length twoChunkBs)), B twoComm, I 4090, Constr 1 [cpTwo0, Constr 1 []], boolD True] (Returns (Constr 1 []))
          , ProbeCase "2-chunk single without following required" [I 1, I (toInteger (BS.length twoChunkBs)), B twoComm, I 10, Constr 1 [cpTwo0, Constr 1 []], boolD False] (Returns (Constr 0 [List [B (BS.take 4095 twoChunkBs), I 10]]))
          , ProbeCase "wrong witness tag -> None" [I 0, I (toInteger (BS.length oneChunkBs)), B oneComm, I 0, Constr 0 [], boolD False] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_auth_output_span.mint"
          ( plam $ \args ->
              pmaybeD
                pB
                ( pauthenticatedOutputSpanForOutput
                    # (pasInt # pat 0 args)
                    # (pasInt # pat 1 args)
                    # (pasByteStr # pat 2 args)
                    # (pasInt # pat 3 args)
                    # (pasInt # pat 4 args)
                    # pat 5 args
                )
          )
          [ ProbeCase "1-chunk slice [38, 6)" [I 0, I (toInteger (BS.length oneChunkBs)), B oneComm, I 38, I 6, Constr 1 [cpOne, Constr 1 []]] (Returns (Constr 0 [B (BS.take 6 (BS.drop 38 oneChunkBs))]))
          , ProbeCase "cost: cross-chunk slice [4090, 12)" [I 1, I (toInteger (BS.length twoChunkBs)), B twoComm, I 4090, I 12, Constr 1 [cpTwo0, Constr 0 [cpTwo1]]] (Returns (Constr 0 [B (BS.replicate 5 0x61 <> BS.replicate 7 0x62)]))
          , ProbeCase "zero length -> None" [I 0, I (toInteger (BS.length oneChunkBs)), B oneComm, I 0, I 0, Constr 1 [cpOne, Constr 1 []]] (Returns (Constr 1 []))
          , ProbeCase "past end -> None" [I 0, I (toInteger (BS.length oneChunkBs)), B oneComm, I 40, I 10, Constr 1 [cpOne, Constr 1 []]] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_window_covers.mint"
          (plam $ \args -> pboolD (pwindowCovers # pat 0 args # (pasInt # pat 1 args) # (pasInt # pat 2 args)))
          [ ProbeCase "None -> False" [Constr 1 [], I 10, I 4] (Returns (boolD False))
          , ProbeCase "cost: exact boundary [10, 26) -> True" [winRec, I 10, I 16] (Returns (boolD True))
          , ProbeCase "overruns end by 1 -> False" [winRec, I 11, I 16] (Returns (boolD False))
          , ProbeCase "before start -> False" [winRec, I 9, I 4] (Returns (boolD False))
          , ProbeCase "zero length -> False" [winRec, I 10, I 0] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_bound_window_bytes.mint"
          (plam $ \args -> pmaybeD pB (pboundWindowBytes # pat 0 args # (pasInt # pat 1 args) # (pasInt # pat 2 args) # (pasByteStr # pat 3 args)))
          [ ProbeCase "cost: valid digest & slice [12, 4)" [winRec, I 12, I 4, B winBs] (Returns (Constr 0 [B "2345"]))
          , ProbeCase "wrong digest -> None" [winRec, I 12, I 4, B "0123456789abcde0"] (Returns (Constr 1 []))
          , ProbeCase "out of window -> None" [winRec, I 12, I 20, B winBs] (Returns (Constr 1 []))
          , ProbeCase "None window -> None" [Constr 1 [], I 12, I 4, B winBs] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_ref_script_chunk_span.mint"
          ( plam $ \args ->
              pmatch (preferenceScriptChunkSpan # (pasInt # pat 0 args) # (pasInt # pat 1 args) # (pasInt # pat 2 args)) $ \(PPair s l) ->
                plistData # (pconsBuiltin # pI s # (pconsBuiltin # pI l # pcon PNil))
          )
          [ ProbeCase "cost: chunk 1 of 5000B at offset 100" [I 100, I 5000, I 1] (Returns (List [I 4195, I 905]))
          , ProbeCase "chunk 0 of 6B at offset 38" [I 38, I 6, I 0] (Returns (List [I 38, I 6]))
          , ProbeCase "chunk index out of bounds fails" [I 38, I 6, I 1] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_script_hash_content_span.mint"
          ( plam $ \args ->
              pmatch (pscriptHashContentSpan # (pasInt # pat 0 args) # (pasInt # pat 1 args) # (pasInt # pat 2 args)) $ \(PPair s l) ->
                plistData # (pconsBuiltin # pI s # (pconsBuiltin # pI l # pcon PNil))
          )
          [ ProbeCase "cursor 0 short script (total 4)" [I 41, I 0, I 4] (Returns (List [I 41, I 3]))
          , ProbeCase "cost: cursor 0 full block (total 300)" [I 41, I 0, I 300] (Returns (List [I 41, I 127]))
          , ProbeCase "cursor 128 second block (total 200)" [I 41, I 128, I 200] (Returns (List [I 168, I 72]))
          , ProbeCase "empty script (total 1, cursor 0)" [I 41, I 0, I 1] (Returns (List [I 41, I 0]))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_attach_window_length.mint"
          (plam $ \args -> pI (pattachWindowLength # (pasInt # pat 0 args) # (pasInt # pat 1 args)))
          [ ProbeCase "short remaining (100 - 38 = 62)" [I 100, I 38] (Returns (I 62))
          , ProbeCase "cost: clamped to chunk_bytes 4095" [I 10000, I 100] (Returns (I 4095))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_fact_digest.mint"
          (plam $ \args -> pB (pfactDigestData (pat 0 args)))
          [ ProbeCase "cost: single descriptor payload" [List [B noRefDescCbor]] (Returns (B (factDigestM [B noRefDescCbor])))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_ref_script_fact_payload.mint"
          (plam $ \args -> plistData # (preferenceScriptFactPayloadData # pat 0 args))
          [ ProbeCase "cost: Plutus V3 ref script descriptor" [smallRefDescD] (Returns (List [I 3, B smallRefDig, I 6, B (let (c, _, _) = boundedItemCommitmentM 2 0 (BS.drop 38 smallRefOutput) in c)]))
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_fact_commitment.mint"
          (plam $ \args -> pB (pfactCommitment # (pasInt # pat 0 args) # (pasByteStr # pat 1 args) # pat 2 args # pat 3 args))
          [ ProbeCase "role 0 descriptor" [I 0, B smallRefDescCbor, sumD smallRefValSum, Constr 1 []] (Returns (B (factDigestM [B smallRefDescCbor])))
          , ProbeCase "cost: role 1 ref script" [I 1, B smallRefDescCbor, sumD smallRefValSum, Constr 1 []] (Returns (B (case smallRefDescD of Constr 0 fs -> factDigestM [fs !! 9, fs !! 10, fs !! 11, fs !! 12]; _ -> "")))
          , ProbeCase "role 2 datum summary" [I 2, B smallDatDescCbor, sumD smallDatValSum, Constr 0 [sumD smallDatSum]] (Returns (B (factDigestM [Constr 0 [sumD smallDatSum]])))
          , ProbeCase "role 3 value summary" [I 3, B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (B (factDigestM [sumD noRefValSum])))
          , ProbeCase "role 4 refused" [I 4, B noRefDescCbor, sumD noRefValSum, Constr 1 []] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_fact_v1.mint"
          (plam $ \args -> pfactV1 # pfromProofControlData (pat 0 args) # (pasInt # pat 1 args))
          [ ProbeCase "cost: role 0 present" [noRefCDAll, I 0] (Returns (Constr 0 [B f0]))
          , ProbeCase "role 1 present" [noRefCDAll, I 1] (Returns (Constr 0 [B f1]))
          , ProbeCase "role 2 present" [noRefCDAll, I 2] (Returns (Constr 0 [B f2]))
          , ProbeCase "role 3 present" [noRefCDAll, I 3] (Returns (Constr 0 [B f3]))
          , ProbeCase "role 0 absent -> None" [noRefCD, I 0] (Returns (Constr 1 []))
          , ProbeCase "role 4 refused" [noRefCDAll, I 4] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_with_fact_v1.mint"
          (plam $ \args -> ptoProofControlData (pwithFactV1 # pfromProofControlData (pat 0 args) # (pasInt # pat 1 args) # (pasByteStr # pat 2 args)))
          [ ProbeCase "cost: set role 2" [noRefCD, I 2, B f2] (Returns (case noRefCD of Constr 0 fs -> Constr 0 (take 15 fs <> [Constr 0 [B f2]] <> drop 16 fs); _ -> noRefCD))
          , ProbeCase "role 4 refused" [noRefCD, I 4, B f0] Fails
          ]
      , probe
          ledger
          "lo_proof_core_v1.control_facts_are_exact.mint"
          (plam $ \args -> pboolD (Ctrl.pfactsAreExact # pfromProofControlData (pat 0 args) # (pasByteStr # pat 1 args)))
          [ ProbeCase "cost: exact role-0 fact -> True" [noRefCDAll, B noRefDescCbor] (Returns (boolD True))
          , ProbeCase "wrong descriptor bytes -> False" [noRefCDAll, B smallRefDescCbor] (Returns (boolD False))
          , ProbeCase "missing role-0 fact -> False" [noRefCD, B noRefDescCbor] (Returns (boolD False))
          ]
      ]

-- 3. Stages (16 probes) --------------------------------------------------------

stagesTests :: Ledger -> [TestTree]
stagesTests ledger =
  let (noRefCD, noRefW, noRefCbor, noRefDescD, noRefDescCbor, noRefValSum) = noRefFixture
      (_, _, noRefCborAll, _, f1, f2, f3) = withAllFacts noRefW noRefDescCbor noRefDescD noRefCD noRefValSum Nothing
      noRefW23 = take 15 noRefW <> [Constr 0 [B f2], Constr 0 [B f3]]
      noRefCbor23 = encodeRawFrameM noRefW23
      noRefW123 = take 14 noRefW <> [Constr 0 [B f1], Constr 0 [B f2], Constr 0 [B f3]]
      noRefCbor123 = encodeRawFrameM noRefW123
      -- Half-attached [2, 3] (role 2 present, role 3 None) must FAIL fact_attach
      noRefWHalf23 = take 15 noRefW <> [Constr 0 [B f2], Constr 1 []]
      noRefCborHalf23 = encodeRawFrameM noRefWHalf23
      winBs = BS.drop 38 smallRefOutput
      winData = mkSpanWin 38 6 (blake256 winBs)
      noRefWithWinCbor = encodeRawFrameM (take 12 noRefW <> [Constr 0 [snd winData]] <> drop 13 noRefW)

      -- Multi-asset output setup for structure_* and value_fold steps
      maLen = toInteger (BS.length multiAssetOutput)
      (maComm, _, _) = boundedItemCommitmentM 2 0 multiAssetOutput
      maCp = chunkProofAt 2 0 multiAssetOutput 0
      maLeaf = assetLeafHashM assetPol1 "abc" 5
      maPeaks = peaksOfM [maLeaf]
      -- Stage 0 required_fields (initial) -> advances via structure_headers
      (_, _, maInitCbor) = mkProofCtrl 0 0 maLen maComm initialScanCtrl Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      -- Stage 0 policy_header (cursor at 0xa1 of multi-asset map: 1+1+2+29+1+1+5 = 40)
      maScanPol = mkScanCtrl 2 40 2 0 entUnprotAddr 2000000 7 1 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      (_, _, maPolCbor) = mkProofCtrl 0 0 maLen maComm maScanPol Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      -- Stage 0 optional_field on smallRefOutput (cursor = 37 at key 0x03)
      srLen = toInteger (BS.length smallRefOutput)
      (srComm, _, _) = boundedItemCommitmentM 2 0 smallRefOutput
      srCp = chunkProofAt 2 0 smallRefOutput 0
      srScanOpt = mkScanCtrl 4 37 3 0 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      (_, _, srOptCbor) = mkProofCtrl 0 0 srLen srComm srScanOpt Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      -- Stage 0 structure_finish: (a) optional_field at end -> scan stage 7; (b) scan stage 7 -> LOP stage 1 (value_fold)
      nrLen = toInteger (BS.length noRefOutput)
      (nrComm, _, _) = boundedItemCommitmentM 2 0 noRefOutput
      nrScanOptEnd = mkScanCtrl 4 nrLen 2 0 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      (_, _, nrOptEndCbor) = mkProofCtrl 0 0 nrLen nrComm nrScanOptEnd Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      nrScanTerm = mkScanCtrl 7 nrLen 2 0 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      (_, _, nrScanTermCbor) = mkProofCtrl 0 0 nrLen nrComm nrScanTerm Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing

      -- Stage 1 value_fold on multiAssetOutput: asset step (asset_remaining=1) + terminal advance -> stage 6
      maScanTerm = mkScanCtrl 7 maLen 2 0 entUnprotAddr 2000000 43 0 0 0 assetPol1 "" "" 1 maPeaks (-1) 0 0 (-1) (-1) (-1) 0
      maValInit = mkValueCtrl 0 1 "" emptyPairSeqM emptyPairSeqM Nothing
      (_, _, maValStepCbor) = mkProofCtrl 1 0 maLen maComm maScanTerm (Just maValInit) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      nrValTerm = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just (mapSumM emptyPairSeqM))
      (_, _, nrValTermCbor) = mkProofCtrl 1 0 nrLen nrComm nrScanTerm (Just nrValTerm) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      -- Stage 1 value_fold terminal on smallDatumOutput -> enters stage 2 (datum_traversal)
      sdLen = toInteger (BS.length smallDatumOutput)
      (sdComm, _, _) = boundedItemCommitmentM 2 0 smallDatumOutput
      sdScanTerm = mkScanCtrl 7 sdLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] 39 3 0 (-1) (-1) (-1) 0
      (_, _, sdValTermCbor) = mkProofCtrl 1 0 sdLen sdComm sdScanTerm (Just nrValTerm) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing

      -- Stage 3 reference_script on smallRefOutput: chunk 0 -> chunk 1; chunk 1 (== chunk_count) -> stage 4 (script_hash)
      srScanTerm = mkScanCtrl 7 srLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 3 38 41 3
      (_, _, srRef0Cbor) = mkProofCtrl 3 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 0 [] Nothing Nothing (Just winData) Nothing Nothing Nothing Nothing
      (_, _, _, _, _, _, _, srRefPeaks) = smallRefFixture
      (_, _, srRef1Cbor) = mkProofCtrl 3 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 1 srRefPeaks Nothing Nothing (Just winData) Nothing Nothing Nothing Nothing

      -- Stage 4 script_hash on smallRefOutput: ready block -> round 0; terminal -> stage 6; native terminal -> stage 5
      srHashReady = mkBlake224Ctrl 0 0 4 initChaining224 "" 0 "" 0
      (_, _, srHashReadyCbor) = mkProofCtrl 4 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 1 srRefPeaks (Just srHashReady) Nothing (Just winData) Nothing Nothing Nothing Nothing
      srHashTerm = mkBlake224Ctrl 3 4 4 (blake224FinalCV "\x03\x6b\x6b\x6b") "" 0 "" 0
      (_, _, srHashTermCbor) = mkProofCtrl 4 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 1 srRefPeaks (Just srHashTerm) Nothing (Just winData) Nothing Nothing Nothing Nothing
      -- Native script_hash terminal -> enters stage 5 (native_script)
      natLen = toInteger (BS.length nativeRefOutput)
      (natComm, _, _) = boundedItemCommitmentM 2 0 nativeRefOutput
      natCp = chunkProofAt 2 0 nativeRefOutput 0
      natScanTerm = mkScanCtrl 7 natLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 0 38 42 32
      (_, natRefPeaks, _) = boundedItemCommitmentM 2 0 (BS.drop 38 nativeRefOutput)
      natHashTerm = mkBlake224Ctrl 3 33 33 (blake224FinalCV ("\x00" <> nativeScriptPayload)) "" 0 "" 0
      (_, _, natHashTermCbor) = mkProofCtrl 4 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) Nothing Nothing Nothing Nothing Nothing Nothing

      -- Stage 5 native_script on nativeRefOutput: token step -> finalize -> terminal -> stage 6
      natTokenCtrl = mkNativeCtrl 0 42 42 74 "" 0 0
      (_, _, natTokCbor) = mkProofCtrl 5 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) (Just natTokenCtrl) Nothing Nothing Nothing Nothing Nothing
      natFinCtrl = mkNativeCtrl 2 42 74 74 "" 0 1
      (_, _, natFinCbor) = mkProofCtrl 5 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) (Just natFinCtrl) Nothing Nothing Nothing Nothing Nothing
      natTermCtrl = mkNativeCtrl 3 42 74 74 "" 0 1
      (_, _, natTermCbor) = mkProofCtrl 5 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) (Just natTermCtrl) Nothing Nothing Nothing Nothing Nothing
   in [ probe
          ledger
          "lo_proof_stages_v1.stages_facts_empty.mint"
          (plam $ \args -> pboolD (pfactsEmpty # (popen # (pasByteStr # pat 0 args))))
          [ ProbeCase "cost: empty facts -> True" [B noRefCbor] (Returns (boolD True))
          , ProbeCase "non-empty facts -> False" [B noRefCborAll] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_extension_items_empty.mint"
          (plam $ \args -> pboolD (pextensionItemsEmpty # (popen # (pasByteStr # pat 0 args))))
          [ ProbeCase "cost: all extension items None -> True" [B noRefCbor] (Returns (boolD True))
          , ProbeCase "span window set -> False" [B noRefWithWinCbor] (Returns (boolD False))
          , ProbeCase "facts set -> False" [B noRefCborAll] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_fact_attach.mint"
          ( plam $ \args ->
              pmaybeD
                (\f -> pB (pencode # f))
                ( pfactAttach
                    # (popen # (pasByteStr # pat 0 args))
                    # (pasList # pat 1 args)
                    # (pasByteStr # pat 2 args)
                    # pat 3 args
                    # pat 4 args
                )
          )
          [ ProbeCase "cost: group [2, 3] leaf summaries" [B noRefCbor, List [I 2, I 3], B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (Constr 0 [B noRefCbor23]))
          , ProbeCase "group [1] ref script" [B noRefCbor23, List [I 1], B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (Constr 0 [B noRefCbor123]))
          , ProbeCase "group [0] scan facts" [B noRefCbor123, List [I 0], B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (Constr 0 [B noRefCborAll]))
          , ProbeCase "wrong role order [1] when [2, 3] pending -> None" [B noRefCbor, List [I 1], B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (Constr 1 []))
          , ProbeCase "all facts already attached -> None" [B noRefCborAll, List [I 0], B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (Constr 1 []))
          , ProbeCase "half-populated [2, 3] fails" [B noRefCborHalf23, List [I 2, I 3], B noRefDescCbor, sumD noRefValSum, Constr 1 []] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_facts_are_exact.mint"
          (plam $ \args -> pboolD (Stg.pfactsAreExact # (popen # (pasByteStr # pat 0 args)) # (pasByteStr # pat 1 args)))
          [ ProbeCase "cost: exact role-0 digest -> True" [B noRefCborAll, B noRefDescCbor] (Returns (boolD True))
          , ProbeCase "wrong descriptor -> False" [B noRefCborAll, B "wrong"] (Returns (boolD False))
          , ProbeCase "unattached -> False" [B noRefCbor, B noRefDescCbor] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_initial_datum_data.mint"
          (plam $ \args -> pinitialDatumData # (pasInt # pat 0 args) # (pasInt # pat 1 args))
          [ ProbeCase "cost: valid (39, 3)" [I 39, I 3] (Returns (List [I 1, I 0, I 39, I 3, I 0, B "", Constr 1 [], Constr 1 [], Constr 1 []]))
          , ProbeCase "zero length refused" [I 39, I 0] Fails
          , ProbeCase "negative offset refused" [I (-1), I 3] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_initial_value_data.mint"
          (plam $ \args -> pinitialValueData # (pasInt # pat 0 args))
          [ ProbeCase "cost: valid count 2" [I 2] (Returns (List [I 1, I 0, I 2, B "", seqWireD emptyPairSeqM, seqWireD emptyPairSeqM, Constr 1 []]))
          , ProbeCase "negative count refused" [I (-1)] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_window_from_frame.mint"
          (plam $ \args -> pwindowFromFrame # (popen # (pasByteStr # pat 0 args)))
          [ ProbeCase "None window" [B noRefCbor] (Returns (Constr 1 []))
          , ProbeCase "cost: Some window" [B noRefWithWinCbor] (Returns (Constr 0 [fst winData]))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_bound_window_span.mint"
          (plam $ \args -> pmaybeD pB (pboundWindowSpan # (popen # (pasByteStr # pat 0 args)) # (pasInt # pat 1 args) # (pasInt # pat 2 args) # pat 3 args))
          [ ProbeCase "cost: valid window witness slice [41, 3)" [B noRefWithWinCbor, I 41, I 3, Constr 6 [B winBs]] (Returns (Constr 0 [B "kkk"]))
          , ProbeCase "non-window witness -> None" [B noRefWithWinCbor, I 41, I 3, Constr 0 []] (Returns (Constr 1 []))
          , ProbeCase "bad digest -> None" [B noRefWithWinCbor, I 41, I 3, Constr 6 [B "badwin"]] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_value_fold.mint"
          (plam $ \args -> pstepOutD (pvalueFold # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: asset step on multiAssetOutput" [B maValStepCbor, Constr 2 [B assetPol1, B "abc", I 5, List []]] Succeeds
          , ProbeCase "terminal value_fold -> stage 6 (noRef)" [B nrValTermCbor, Constr 0 []] (Returns (Constr 0 [Constr 0 [B noRefCbor]]))
          , ProbeCase "terminal value_fold -> stage 2 (smallDatum)" [B sdValTermCbor, Constr 0 []] Succeeds
          , ProbeCase "wrong witness on terminal -> None" [B nrValTermCbor, Constr 6 [B "x"]] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_reference_script.mint"
          (plam $ \args -> pstepOutD (preferenceScript # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: append chunk 0 of smallRefOutput" [B srRef0Cbor, Constr 6 [B winBs]] (Returns (Constr 0 [Constr 0 [B srRef1Cbor]]))
          , ProbeCase "complete frontier -> stage 4 (script_hash)" [B srRef1Cbor, Constr 0 []] (Returns (Constr 0 [Constr 0 [B srHashReadyCbor]]))
          , ProbeCase "wrong witness on complete -> None" [B srRef1Cbor, Constr 6 [B winBs]] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_script_hash.mint"
          (plam $ \args -> pstepOutD (pscriptHash # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: ready block with language tag 3" [B srHashReadyCbor, Constr 6 [B winBs]] Succeeds
          , ProbeCase "terminal Plutus V3 -> stage 6" [B srHashTermCbor, Constr 0 []] Succeeds
          , ProbeCase "terminal Native (lang 0) -> stage 5" [B natHashTermCbor, Constr 0 []] (Returns (Constr 0 [Constr 0 [B natTokCbor]]))
          , ProbeCase "wrong witness on terminal -> None" [B srHashTermCbor, Constr 6 [B winBs]] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_native_script.mint"
          (plam $ \args -> pstepOutD (pnativeScript # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: token step on Sig native script" [B natTokCbor, Constr 1 [natCp, Constr 1 []]] (Returns (Constr 0 [Constr 0 [B natFinCbor]]))
          , ProbeCase "finalize step -> native terminal" [B natFinCbor, Constr 0 []] (Returns (Constr 0 [Constr 0 [B natTermCbor]]))
          , ProbeCase "native terminal -> stage 6" [B natTermCbor, Constr 0 []] Succeeds
          , ProbeCase "wrong witness on terminal -> None" [B natTermCbor, Constr 1 [natCp, Constr 1 []]] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_structure_headers.mint"
          (plam $ \args -> pstepOutD (pstructureHeaders # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: required fields step on multiAssetOutput" [B maInitCbor, Constr 1 [maCp, Constr 1 []]] Succeeds
          , ProbeCase "wrong witness -> None" [B maInitCbor, Constr 0 []] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_structure_assets.mint"
          (plam $ \args -> pstepOutD (pstructureAssets # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: policy header step on multiAssetOutput" [B maPolCbor, Constr 1 [maCp, Constr 1 []]] Succeeds
          , ProbeCase "wrong witness -> None" [B maPolCbor, Constr 0 []] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_structure_optional.mint"
          (plam $ \args -> pstepOutD (pstructureOptional # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: optional field (ref script) step on smallRefOutput" [B srOptCbor, Constr 1 [srCp, Constr 1 []]] Succeeds
          , ProbeCase "wrong witness -> None" [B srOptCbor, Constr 0 []] (Returns (Constr 1 []))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.stages_structure_finish.mint"
          (plam $ \args -> pstepOutD (pstructureFinish # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: finish scan optional_field -> stage 7" [B nrOptEndCbor, Constr 0 []] (Returns (Constr 0 [Constr 0 [B nrScanTermCbor]]))
          , ProbeCase "terminal scan -> stage 1 (value_fold)" [B nrScanTermCbor, Constr 0 []] Succeeds
          , ProbeCase "non-NoWitness refused" [B nrScanTermCbor, Constr 6 [B "x"]] Fails
          ]
      ]

-- 4. Descriptor & Yield (16 probes) --------------------------------------------

descriptorAndYieldTests :: Ledger -> [TestTree]
descriptorAndYieldTests ledger =
  let (noRefCD, noRefW, noRefCbor, noRefDescD, noRefDescCbor, noRefValSum) = noRefFixture
      (smallRefCD, smallRefW, smallRefCbor, smallRefDescD, smallRefDescCbor, smallRefValSum, _, _) = smallRefFixture
      (smallDatCD, smallDatW, smallDatCbor, smallDatDescD, smallDatDescCbor, smallDatValSum, smallDatSum) = smallDatumFixture
      (natRefCD, natRefW, natRefCbor, natRefDescD, natRefDescCbor, natRefValSum) = nativeRefFixture
      (baseCD, baseW, _, baseDescD, baseDescCbor, baseValSum) = baseAddrFixture
      (_, noRefWAll, noRefCborAll, _, _, _, _) = withAllFacts noRefW noRefDescCbor noRefDescD noRefCD noRefValSum Nothing
      noRefCborBadF3 = encodeRawFrameM (take 16 noRefWAll <> [Constr 0 [B (h32 0xee)]])
      (_, _, smallRefCborAll, _, _, _, _) = withAllFacts smallRefW smallRefDescCbor smallRefDescD smallRefCD smallRefValSum Nothing
      (_, _, smallDatCborAll, _, _, _, _) = withAllFacts smallDatW smallDatDescCbor smallDatDescD smallDatCD smallDatValSum (Just smallDatSum)
      (_, _, natRefCborAll, _, _, _, _) = withAllFacts natRefW natRefDescCbor natRefDescD natRefCD natRefValSum Nothing
      (_, _, baseCborAll, _, _, _, _) = withAllFacts baseW baseDescCbor baseDescD baseCD baseValSum Nothing
      wrongSum = SumM (h32 0xee) 1 4
      (_, _, initCbor) = mkProofCtrl 0 0 10 (h32 1) initialScanCtrl Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing

      -- Transaction builders for desc_yield_dispatch & yield_dispatch{,_attestation}
      dispHashBS = h28 0xa1
      otherHashBS = h28 0xa2
      dispRef = TxOutRef (TxId (toBuiltin (h32 7))) 0
      otherRef = TxOutRef (TxId (toBuiltin (h32 8))) 0
      dummyState =
        Constr
          0
          [ I 1
          , B (h32 1)
          , B (h32 2)
          , B (h32 3)
          , B (h32 4)
          , Constr 0 []
          , B (h32 5)
          , Constr 0 []
          , I 0
          , B (h32 6)
          , I 0
          , I 0
          , Constr 0 []
          , B ""
          ]
      dummyPrepState = Constr 0 [I 1, Constr 0 [I 1, dummyState, B (h32 7), B (h32 8)], B (h32 9)]
      dummyTransition = Constr 0 [B "", dummyState]
      dispOut =
        TxOut
          (Address (ScriptCredential (ScriptHash (toBuiltin dispHashBS))) Nothing)
          (value 2_000_000 [])
          (OutputDatum (Datum (toBuiltin (Constr 0 [B (h28 0xbb), Constr 0 [dummyPrepState]]))))
          Nothing
      otherOut =
        TxOut
          (Address (ScriptCredential (ScriptHash (toBuiltin otherHashBS))) Nothing)
          (value 2_000_000 [])
          (OutputDatum (Datum (toBuiltin (Constr 0 [B (h28 0xbb), Constr 0 [dummyPrepState]]))))
          Nothing
      descRed =
        Constr
          1
          [ Constr
              0
              [ I 0
              , I 0
              , dummyTransition
              , B noRefDescCbor
              , B ""
              , B noRefCborAll
              , sumD noRefValSum
              , Constr 1 []
              , List [I 0]
              , List [I 0]
              ]
          ]
      descTx tx =
        tx
          { inputs = [TxInInfo dispRef dispOut, TxInInfo otherRef otherOut]
          , redeemers = (Spending dispRef, descRed) : tx.redeemers
          }
      dupDispTx tx =
        tx
          { inputs = [TxInInfo dispRef dispOut, TxInInfo otherRef dispOut]
          , redeemers = (Spending dispRef, descRed) : tx.redeemers
          }
      stepWit = Constr 6 [B "window"]
      stepRed roleIdx =
        Constr
          1
          [ Constr
              0
              [ I 0
              , I 0
              , Constr 0 []
              , stepWit
              , B noRefCbor
              , B noRefCborAll
              , I 42
              , I roleIdx
              , List [I 0]
              ]
          ]
      stepTx roleIdx tx =
        tx
          { inputs = [TxInInfo dispRef dispOut, TxInInfo otherRef otherOut]
          , redeemers = (Spending dispRef, stepRed roleIdx) : tx.redeemers
          }
      dupStepTx roleIdx tx =
        tx
          { inputs = [TxInInfo dispRef dispOut, TxInInfo otherRef dispOut]
          , redeemers = (Spending dispRef, stepRed roleIdx) : tx.redeemers
          }

      -- Witnesses for yield_*_witness probes
      cp1 = chunkProofAt 2 0 smallRefOutput 0
      spanWitD = Constr 5 [cp1, Constr 1 []]
      chunkWitD = Constr 1 [cp1, Constr 1 []]
      valWitD = Constr 2 [B assetPol1, B "abc", I 5, List [B (h32 0x11)]]
      natFrameD = Constr 0 [B "", I 1, I 2, I 1, I 0, I 0]
      natWitD = Constr 4 [natFrameD]
   in [ probe
          ledger
          "lo_proof_stages_v1.desc_terminal_scan.mint"
          (plam $ \args -> Scan.ptoControlData (pterminalScan # (popen # (pasByteStr # pat 0 args))))
          [ ProbeCase "cost: noRef terminal scan" [B noRefCbor] Succeeds
          , ProbeCase "smallRef terminal scan" [B smallRefCbor] Succeeds
          , ProbeCase "non-terminal stage 0 refused" [B initCbor] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.desc_value_summary_is_pinned.mint"
          (plam $ \args -> pboolD (pvalueSummaryIsPinned # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "cost: honest noRef value summary -> True" [B noRefCbor, sumD noRefValSum] (Returns (boolD True))
          , ProbeCase "forged value summary -> False" [B noRefCbor, sumD wrongSum] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.desc_datum_summary_is_pinned.mint"
          (plam $ \args -> pboolD (pdatumSummaryIsPinned # (popen # (pasByteStr # pat 0 args)) # pat 1 args))
          [ ProbeCase "no datum claimed None -> True" [B noRefCbor, Constr 1 []] (Returns (boolD True))
          , ProbeCase "no datum claimed Some -> False" [B noRefCbor, Constr 0 [sumD wrongSum]] (Returns (boolD False))
          , ProbeCase "cost: inline datum claimed exact -> True" [B smallDatCbor, Constr 0 [sumD smallDatSum]] (Returns (boolD True))
          , ProbeCase "inline datum claimed forged -> False" [B smallDatCbor, Constr 0 [sumD wrongSum]] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.desc_reference_script_is_pinned.mint"
          (plam $ \args -> pboolD (preferenceScriptIsPinned # (popen # (pasByteStr # pat 0 args)) # (pasByteStr # pat 1 args)))
          [ ProbeCase "no ref script -> True" [B noRefCbor, B noRefDescCbor] (Returns (boolD True))
          , ProbeCase "Plutus V3 ref script -> True" [B smallRefCbor, B smallRefDescCbor] (Returns (boolD True))
          , ProbeCase "cost: Native ref script (lang 0) -> True" [B natRefCbor, B natRefDescCbor] (Returns (boolD True))
          , ProbeCase "mismatched descriptor -> False" [B smallRefCbor, B noRefDescCbor] (Returns (boolD False))
          ]
      , probe
          ledger
          "lo_proof_stages_v1.desc_scan_facts_are_pinned.mint"
          (plam $ \args -> pboolD (pscanFactsArePinned # (popen # (pasByteStr # pat 0 args)) # (pasByteStr # pat 1 args) # pat 2 args # pat 3 args))
          [ ProbeCase "protected enterprise noRef -> True" [B noRefCborAll, B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (boolD True))
          , ProbeCase "Plutus V3 ref script -> True" [B smallRefCborAll, B smallRefDescCbor, sumD smallRefValSum, Constr 1 []] (Returns (boolD True))
          , ProbeCase "cost: inline datum output -> True" [B smallDatCborAll, B smallDatDescCbor, sumD smallDatValSum, Constr 0 [sumD smallDatSum]] (Returns (boolD True))
          , ProbeCase "native ref script -> True" [B natRefCborAll, B natRefDescCbor, sumD natRefValSum, Constr 1 []] (Returns (boolD True))
          , ProbeCase "unprotected 57B base address -> True" [B baseCborAll, B baseDescCbor, sumD baseValSum, Constr 1 []] (Returns (boolD True))
          , ProbeCase "forged value summary -> False" [B noRefCborAll, B noRefDescCbor, sumD wrongSum, Constr 1 []] (Returns (boolD False))
          , ProbeCase "mismatched role-3 fact -> False" [B noRefCborBadF3, B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (boolD False))
          , ProbeCase "missing recorded facts -> False" [B noRefCbor, B noRefDescCbor, sumD noRefValSum, Constr 1 []] (Returns (boolD False))
          ]
      , probeWith
          ledger
          "lo_proof_stages_v1.desc_yield_dispatch.mint"
          ( ofTransaction $ \txFields args ->
              pdispatchDescriptor (pasList # pat 0 args) txFields $ \c ->
                pconstrOf 0 [pB (pencode # c.dcControl), pB c.dcDescriptorCbor, c.dcClaimedValueSummary, c.dcClaimedDatumSummary]
          )
          [ ( ProbeCase "cost: unique finalize dispatcher" [List [B dispHashBS]] (Returns (Constr 0 [B noRefCborAll, B noRefDescCbor, sumD noRefValSum, Constr 1 []]))
            , descTx
            )
          , ( ProbeCase "duplicate dispatcher inputs refused" [List [B dispHashBS]] Fails
            , dupDispTx
            )
          , ( ProbeCase "no matching dispatcher input refused" [List [B (h28 0xff)]] Fails
            , descTx
            )
          ]
      , probeWith
          ledger
          "lo_proof_stages_v1.yield_dispatch.mint"
          ( ofTransaction $ \txFields args ->
              pdispatchStage (pasList # pat 0 args) (pasInt # pat 1 args) (pasList # pat txInputs txFields) (pasMap # pat txRedeemers txFields) $ \c ->
                pconstrOf 0 [c.clWitness, pB (pencode # c.clControl), pB c.clNextControlCbor, c.clClaimedScalar]
          )
          [ ( ProbeCase "cost: matching stage role 8" [List [B dispHashBS], I 8] (Returns (Constr 0 [stepWit, B noRefCbor, B noRefCborAll, I 42]))
            , stepTx 8
            )
          , ( ProbeCase "wrong role 9 refused" [List [B dispHashBS], I 9] Fails
            , stepTx 8
            )
          , ( ProbeCase "duplicate dispatcher inputs refused" [List [B dispHashBS], I 8] Fails
            , dupStepTx 8
            )
          ]
      , probeWith
          ledger
          "lo_proof_stages_v1.yield_dispatch_attestation.mint"
          ( ofTransaction $ \txFields args ->
              pdispatchAttestation (pasList # pat 0 args) (pasList # pat txInputs txFields) (pasMap # pat txRedeemers txFields) $ \c ->
                pconstrOf 0 [c.clWitness, pB (pencode # c.clControl), pB c.clNextControlCbor, c.clClaimedScalar]
          )
          [ ( ProbeCase "cost: ignores stage role" [List [B dispHashBS]] (Returns (Constr 0 [stepWit, B noRefCbor, B noRefCborAll, I 42]))
            , stepTx 5
            )
          , ( ProbeCase "duplicate dispatcher refused" [List [B dispHashBS]] Fails
            , dupStepTx 5
            )
          ]
      , probe
          ledger
          "lo_proof_stages_v1.yield_span_attach_witness.mint"
          (plam $ \args -> pspanAttachWitness # pat 0 args)
          [ ProbeCase "cost: valid span attach witness" [spanWitD] (Returns spanWitD)
          , ProbeCase "wrong tag 1 refused" [chunkWitD] Fails
          , ProbeCase "malformed ChunkProof refused" [Constr 5 [Constr 0 [I 1], Constr 1 []]] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.yield_window_witness.mint"
          (plam $ \args -> pwindowWitness # pat 0 args)
          [ ProbeCase "NoWitness" [Constr 0 []] (Returns (Constr 0 []))
          , ProbeCase "cost: Window bytes" [Constr 6 [B "hello"]] (Returns (Constr 6 [B "hello"]))
          , ProbeCase "wrong tag 2 refused" [valWitD] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.yield_chunk_witness.mint"
          (plam $ \args -> pchunkWitness # pat 0 args)
          [ ProbeCase "NoWitness" [Constr 0 []] (Returns (Constr 0 []))
          , ProbeCase "cost: Chunks witness" [chunkWitD] (Returns chunkWitD)
          , ProbeCase "wrong tag 5 refused" [spanWitD] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.yield_value_witness.mint"
          (plam $ \args -> pvalueWitness # pat 0 args)
          [ ProbeCase "NoWitness" [Constr 0 []] (Returns (Constr 0 []))
          , ProbeCase "cost: Value witness" [valWitD] (Returns valWitD)
          , ProbeCase "wrong tag 6 refused" [Constr 6 [B "x"]] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.yield_native_witness.mint"
          (plam $ \args -> pnativeWitness # pat 0 args)
          [ ProbeCase "cost: NativeFrame witness" [natWitD] (Returns natWitD)
          , ProbeCase "Chunks fallback" [chunkWitD] (Returns chunkWitD)
          , ProbeCase "NoWitness fallback" [Constr 0 []] (Returns (Constr 0 []))
          , ProbeCase "wrong tag 2 refused" [valWitD] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.yield_rejection_class_of.mint"
          (plam $ \args -> pmaybeD pI (prejectionClassOf # (pasByteStr # pat 0 args)))
          [ ProbeCase "cost: marker 0x02 -> Some 2" [B "\x02"] (Returns (Constr 0 [I 2]))
          , ProbeCase "marker 0x00 -> Some 0" [B "\x00"] (Returns (Constr 0 [I 0]))
          , ProbeCase "marker 0x03 -> Some 3" [B "\x03"] (Returns (Constr 0 [I 3]))
          , ProbeCase "full control CBOR -> None" [B noRefCbor] (Returns (Constr 1 []))
          , ProbeCase "marker 0x04 out of range fails" [B "\x04"] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.yield_rejection_class_marker.mint"
          ( plam $ \args ->
              let k = pasInt # pat 1 args
                  res =
                    pif
                      (k #== 0)
                      (pcon (PAdvanced (popen # (pasByteStr # pat 0 args))))
                      ( pif
                          (k #== 1)
                          (pcon PInvalidOutput)
                          ( pif
                              (k #== 2)
                              (pcon PInvalidReferenceScript)
                              (pif (k #== 3) (pcon PNativeScriptNodeLimit) (pcon PNativeScriptDepthLimit))
                          )
                      )
               in pB (prejectionClassMarker # res)
          )
          [ ProbeCase "InvalidOutput -> 0x00" [B noRefCbor, I 1] (Returns (B "\x00"))
          , ProbeCase "cost: InvalidReferenceScript -> 0x01" [B noRefCbor, I 2] (Returns (B "\x01"))
          , ProbeCase "NativeScriptNodeLimit -> 0x02" [B noRefCbor, I 3] (Returns (B "\x02"))
          , ProbeCase "NativeScriptDepthLimit -> 0x03" [B noRefCbor, I 4] (Returns (B "\x03"))
          , ProbeCase "Advanced fails" [B noRefCbor, I 0] Fails
          ]
      , probe
          ledger
          "lo_proof_stages_v1.yield_attest.mint"
          ( plam $ \args ->
              let frame = popen # (pasByteStr # pat 0 args)
                  nextCbor = pasByteStr # pat 1 args
                  k = pasInt # pat 2 args
                  resOpt =
                    pif
                      (k #== 0)
                      (pcon PNothing)
                      ( pcon . PJust $
                          pif
                            (k #== 1)
                            (pcon (PAdvanced frame))
                            ( pif
                                (k #== 2)
                                (pcon PInvalidOutput)
                                ( pif
                                    (k #== 3)
                                    (pcon PInvalidReferenceScript)
                                    (pif (k #== 4) (pcon PNativeScriptNodeLimit) (pcon PNativeScriptDepthLimit))
                                )
                            )
                      )
               in pboolD (pattest # nextCbor # resOpt)
          )
          [ ProbeCase "None -> False" [B noRefCbor, B noRefCbor, I 0] (Returns (boolD False))
          , ProbeCase "cost: Advanced matching next_control_cbor -> True" [B noRefCbor, B noRefCbor, I 1] (Returns (boolD True))
          , ProbeCase "Advanced mismatched next_control_cbor -> False" [B noRefCbor, B noRefCborAll, I 1] (Returns (boolD False))
          , ProbeCase "InvalidOutput marker 0x00 -> True" [B noRefCbor, B "\x00", I 2] (Returns (boolD True))
          , ProbeCase "InvalidReferenceScript wrong marker 0x00 -> False" [B noRefCbor, B "\x00", I 3] (Returns (boolD False))
          , ProbeCase "NativeScriptDepthLimit marker 0x03 -> True" [B noRefCbor, B "\x03", I 5] (Returns (boolD True))
          ]
      ]
