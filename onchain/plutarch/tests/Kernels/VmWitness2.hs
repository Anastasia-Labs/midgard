{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

{- | Kernel probe test suite for @K090-vm-witness@ (Part 2 of 2 of
@onchain/aiken/lib/midgard/validation-machine/witness.ak@, 31 probes):

* "Midgard.FaultProof.ValidationMachine.WitnessScriptSources"
  (@vm_witness_ss_v1.ak@, 31 probes).
-}
module Kernels.VmWitness2 (tests) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Kernels.LoProof1Model (noRefFixture)
import Kernels.NativeTxSupport (boolD, pbool)
import Kernels.VmWitness1Model (
  buildPeaks,
  h28,
  h32,
  transitionD,
 )
import Kernels.VmWitness2Model
import Midgard.FaultProof.ValidationMachine.WitnessScriptSources
import Midgard.Lib.Data (pat, pconstrFields, pfieldsN)
import Midgard.Lib.LedgerOutput.Proof.Control qualified as LOP
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K090-vm-witness Part 2 (31 probes: script_sources)"
    [ testGroup "Script-Sources (31 probes)" (scriptSourcesTests ledger)
    ]

-- Script-sources (31 probes) ---------------------------------------------------

scriptSourcesTests :: Ledger -> [TestTree]
scriptSourcesTests ledger =
  let preD = samplePreStateD sampleTxFx 8
      (noRefCD, _, noRefCbor, _, _, _) = noRefFixture

      -- Sub-control fixtures
      obsPop = ObserverSpec 3 2 (h28 0x31)
      rcvPop = ReceiveSpec 2 (buildPeaks [h32 0x11, h32 0x12]) 1 (h28 0x20) (h28 0x25) (buildPeaks [h32 0x13])
      mfAct =
        MintFoldSpec
          { mfPolCnt = 2
          , mfPolCur = 1
          , mfPrevPol = h28 0x10
          , mfActPol = h28 0x20
          , mfItemLen = 64
          , mfItemComm = h32 0x22
          , mfItemCur = 12
          , mfAssetsRem = 3
          , mfPolAssetCur = 1
          , mfPrevAsset = "abc"
          , mfAssetCnt = 2
          , mfAssetPeaks = buildPeaks [h32 0x31, h32 0x32]
          }
      mfDone =
        emptyMintFoldSpec
          { mfPolCnt = 1
          , mfPolCur = 1
          , mfPrevPol = h28 0x10
          , mfAssetCnt = 1
          , mfAssetPeaks = buildPeaks [h32 0x31]
          }
      discPop =
        DiscoverySpec
          { dsPurpCur = 1
          , dsSrcCur = 1
          , dsRedCur = 0
          , dsCurKind = 0
          , dsCurIdx = 0
          , dsCurSh = h28 0x41
          , dsCurSub = "\x01\x02"
          , dsMatchSrc = 0
          , dsMatchLang = 3
          , dsMatchLeaf = h32 0x42
          , dsInlBmp = 1
          , dsRedBmp = 1
          , dsRedHash = h32 0x43
          , dsExecCnt = 1
          , dsExecPeaks = buildPeaks [h32 0x44]
          }
      ihCbor = encodeInlineHashM sampleInlineHash

      -- ScriptSourcesControlV1 stage fixtures (valid & bound for every stage!)
      -- Stage 0: empty pending & inline hash pending
      ssSt0 = (mkBaseSsSpec sampleTxFx 0) {ssInlCnt = 2, ssSrcCnt = 1, ssSrcPeaks = buildPeaks [h32 0x20]}
      ssSt0Pend = ssSt0 {ssPending = ihCbor}
      -- Stage 1: empty pending & 32B redeemer item hash
      ssSt1 = (mkBaseSsSpec sampleTxFx 1) {ssPending = h32 0x55}
      -- Stage 4: output_cursor == 0, output_total_count >= output_count
      ssSt4 = (mkBaseSsSpec sampleTxFx 4) {ssOutCur = 0, ssOutCnt = 1, ssOutPeaks = buildPeaks [h32 0x60], ssOutTot = 2}
      -- Stage 5: None & Some(noRefFixture)
      ssSt5None =
        (mkBaseSsSpec sampleTxFx 5)
          { ssOutCur = 0
          , ssOutCnt = 1
          , ssOutPeaks = buildPeaks [h32 0x60]
          , ssOutTot = 1
          , ssRecvScan = emptyReceiveSpec {rcvSrcCnt = 0, rcvDescPeaks = []}
          }
      ssSt5Proof = ssSt5None {ssOutProof = Just (noRefCD, noRefCbor)}
      -- Stage 6: active mint fold
      ssSt6 =
        (mkBaseSsSpec sampleTxFx 6)
          { ssOutCur = 1
          , ssOutCnt = 1
          , ssOutPeaks = buildPeaks [h32 0x60]
          , ssOutTot = 1
          , ssRecvScan = emptyReceiveSpec {rcvDescPeaks = buildPeaks [h32 0x61]}
          , ssMintFold = mfAct
          }
      -- Stage 7: observer + receive scans active
      ssSt7 =
        (mkBaseSsSpec sampleTxFx 7)
          { ssOutCur = 1
          , ssOutCnt = 1
          , ssOutPeaks = buildPeaks [h32 0x60]
          , ssOutTot = 1
          , ssRecvScan = ReceiveSpec 1 (buildPeaks [h32 0x62]) 1 (h28 0x20) (h28 0x25) (buildPeaks [h32 0x61])
          , ssObsScan = obsPop
          , ssMintFold = mfDone
          }
      -- Stages 8..12: discovery stages
      baseDiscSs st disc =
        (mkBaseSsSpec sampleTxFx st)
          { ssOutCur = 1
          , ssOutCnt = 1
          , ssOutPeaks = buildPeaks [h32 0x60]
          , ssOutTot = 1
          , ssRecvScan = emptyReceiveSpec {rcvDescPeaks = buildPeaks [h32 0x61]}
          , ssMintFold = mfDone
          , ssDiscovery = disc
          }
      discSt8 = emptyDiscoverySpec {dsPurpCur = 0, dsInlBmp = 0, dsRedBmp = 0, dsExecCnt = 0, dsExecPeaks = []}
      discSt9 =
        emptyDiscoverySpec
          { dsPurpCur = 0
          , dsCurKind = 0
          , dsCurIdx = 0
          , dsCurSh = h28 0x41
          , dsCurSub = "\xaa"
          }
      discSt10 =
        discSt9
          { dsMatchSrc = 0
          , dsMatchLang = 3
          , dsMatchLeaf = h32 0x42
          , dsRedHash = h32 0x43
          }
      discSt11 =
        emptyDiscoverySpec
          { dsPurpCur = 1
          , dsInlBmp = 1
          , dsRedBmp = 1
          , dsExecCnt = 1
          , dsExecPeaks = buildPeaks [h32 0x44]
          }
      discSt12 = discSt11 {dsRedHash = h32 0x45}
      ssSt8 = baseDiscSs 8 discSt8
      ssSt9 = baseDiscSs 9 discSt9
      ssSt10 = baseDiscSs 10 discSt10
      ssSt11 = baseDiscSs 11 discSt11
      ssSt12 = baseDiscSs 12 discSt12

      cborSt0 = exactSsControlM ssSt0
      cborSt0Pend = exactSsControlM ssSt0Pend
      cborSt1 = exactSsControlM ssSt1
      cborSt4 = exactSsControlM ssSt4
      cborSt5None = exactSsControlM ssSt5None
      cborSt5Proof = exactSsControlM ssSt5Proof
      cborSt6 = exactSsControlM ssSt6
      cborSt7 = exactSsControlM ssSt7
      cborSt8 = exactSsControlM ssSt8
      cborSt9 = exactSsControlM ssSt9
      cborSt10 = exactSsControlM ssSt10
      cborSt11 = exactSsControlM ssSt11
      cborSt12 = exactSsControlM ssSt12

      ssFromWitnessProbe :: Text -> (forall s. Term s (PByteString :--> PData)) -> [ProbeCase] -> TestTree
      ssFromWitnessProbe name fn cases =
        probe ledger name (plam $ \args -> fn # (pasByteStr # pat 0 args)) cases
   in [ -- 1. Observer & receive scans (4 probes)
        probe
          ledger
          "vm_witness_ss_v1.ss_empty_observer.mint"
          (plam $ \_ -> pemptyObserverPurposeScanControlData)
          [ProbeCase "cost: empty observer" [] (Returns (observerD emptyObserverSpec))]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_observer.mint"
          (plam $ \args -> pB (pencodeObserverPurposeScanControlData # pat 0 args))
          [ ProbeCase "empty observer" [observerD emptyObserverSpec] (Returns (B (encodeObserverM emptyObserverSpec)))
          , ProbeCase "cost: populated observer (2/3)" [observerD obsPop] (Returns (B (encodeObserverM obsPop)))
          , ProbeCase "seen > total refused" [observerD (ObserverSpec 1 2 (h28 1))] Fails
          , ProbeCase "seen == 0 with non-empty hash refused" [observerD (ObserverSpec 2 0 (h28 1))] Fails
          , ProbeCase "seen > 0 with 27B hash refused" [observerD (ObserverSpec 2 1 (BS.replicate 27 1))] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_empty_receive.mint"
          (plam $ \_ -> pemptyReceivePurposeScanControlData)
          [ProbeCase "cost: empty receive" [] (Returns (receiveD emptyReceiveSpec))]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_receive.mint"
          (plam $ \args -> pB (pencodeReceivePurposeScanControlData # pat 0 args))
          [ ProbeCase "empty receive" [receiveD emptyReceiveSpec] (Returns (B (encodeReceiveM emptyReceiveSpec)))
          , ProbeCase "cost: populated receive with ordered candidate" [receiveD rcvPop] (Returns (B (encodeReceiveM rcvPop)))
          , ProbeCase "candidate <= previous refused" [receiveD (rcvPop {rcvCand = h28 0x20})] Fails
          , ProbeCase "receive_count == 0 with non-empty previous refused" [receiveD (emptyReceiveSpec {rcvPrev = h28 1})] Fails
          , ProbeCase "bad source frontier refused" [receiveD (emptyReceiveSpec {rcvSrcCnt = 1})] Fails
          ]
      , -- 2. Mint fold & script discovery (8 probes)
        probe
          ledger
          "vm_witness_ss_v1.ss_empty_mint_fold.mint"
          (plam $ \_ -> pemptyMintFoldControlData)
          [ProbeCase "cost: empty mint fold" [] (Returns (mintFoldD emptyMintFoldSpec))]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_mint_fold.mint"
          (plam $ \args -> pB (pencodeMintFoldControlData # pat 0 args))
          [ ProbeCase "empty mint fold" [mintFoldD emptyMintFoldSpec] (Returns (B (encodeMintFoldM emptyMintFoldSpec)))
          , ProbeCase "cost: active mint fold with peaks" [mintFoldD mfAct] (Returns (B (encodeMintFoldM mfAct)))
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_mint_fold_active_empty.mint"
          (plam $ \args -> pbool (pmintFoldActiveStateIsEmptyData # pat 0 args))
          [ ProbeCase "cost: empty active state -> True" [mintFoldD mfDone] (Returns (boolD True))
          , ProbeCase "active policy set -> False" [mintFoldD mfAct] (Returns (boolD False))
          , ProbeCase "previous_asset set -> False" [mintFoldD (emptyMintFoldSpec {mfPrevAsset = "x"})] (Returns (boolD False))
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_empty_discovery.mint"
          (plam $ \_ -> pemptyScriptDiscoveryControlData)
          [ProbeCase "cost: empty discovery" [] (Returns (discoveryD emptyDiscoverySpec))]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_bitmap.mint"
          (plam $ \args -> pB (pencodeScriptDiscoveryBitmap # (pasInt # pat 0 args)))
          [ ProbeCase "zero -> empty bytes" [I 0] (Returns (B ""))
          , ProbeCase "cost: multi-byte bitmap 0x010203" [I 0x010203] (Returns (B "\x01\x02\x03"))
          , ProbeCase "negative refused" [I (-1)] Fails
          , ProbeCase "2049-byte overflow refused" [I (2 ^ (16384 :: Int))] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_decode_bitmap.mint"
          (plam $ \args -> pI (pdecodeScriptDiscoveryBitmap # (pasByteStr # pat 0 args)))
          [ ProbeCase "empty -> 0" [B ""] (Returns (I 0))
          , ProbeCase "cost: 0x010203 -> 66051" [B "\x01\x02\x03"] (Returns (I 0x010203))
          , ProbeCase "leading zero 0x0001 refused" [B "\x00\x01"] Fails
          , ProbeCase "2049 bytes refused" [B (BS.replicate 2049 1)] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_discovery.mint"
          (plam $ \args -> pB (pencodeScriptDiscoveryControlData # pat 0 args))
          [ ProbeCase "empty discovery" [discoveryD emptyDiscoverySpec] (Returns (B (encodeDiscoveryM emptyDiscoverySpec)))
          , ProbeCase "cost: populated discovery" [discoveryD discPop] (Returns (B (encodeDiscoveryM discPop)))
          , ProbeCase "negative bitmap refused" [discoveryD (discPop {dsInlBmp = -1})] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_reset_discovery.mint"
          (plam $ \args -> presetScriptDiscoveryCurrentData # pat 0 args)
          [ProbeCase "cost: preserves cursors/bitmaps/executions and resets current" [discoveryD discPop] (Returns (discoveryD (resetDiscoveryM discPop)))]
      , -- 3. Inline source hash control (2 probes)
        probe
          ledger
          "vm_witness_ss_v1.ss_encode_inline_hash.mint"
          (plam $ \args -> pB (pencodeInlineSourceHashControlV1Data # pat 0 args))
          [ ProbeCase "cost: valid Plutus V3 inline hash control" [inlineHashD sampleInlineHash] (Returns (B ihCbor))
          , ProbeCase "valid Native (lang 0)" [inlineHashD (sampleInlineHash {ihLang = 0})] (Returns (B (encodeInlineHashM (sampleInlineHash {ihLang = 0}))))
          , ProbeCase "wrong version 2 refused" [inlineHashD (sampleInlineHash {ihVersion = 2})] Fails
          , ProbeCase "invalid language 1 refused" [inlineHashD (sampleInlineHash {ihLang = 1})] Fails
          , ProbeCase "source_index == inline_source_count refused" [inlineHashD (sampleInlineHash {ihSrcIdx = 2})] Fails
          , ProbeCase "item_length mismatch refused" [inlineHashD (sampleInlineHash {ihItemLen = 7})] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_decode_inline_hash.mint"
          (plam $ \args -> pinlineSourceHashControlFromCbor # (pasByteStr # pat 0 args))
          [ ProbeCase "cost: canonical inline hash roundtrip" [B ihCbor] (Returns (inlineHashD sampleInlineHash))
          , ProbeCase "non-canonical indefinite outer array refused" [B ("\x9f" <> BS.drop 1 ihCbor <> "\xff")] Fails
          , ProbeCase "wrong language inside CBOR refused" [B (encodeInlineHashM (sampleInlineHash {ihLang = 2}))] Fails
          ]
      , -- 4. Script-sources witness encoders (6 probes)
        probe
          ledger
          "vm_witness_ss_v1.ss_encode_witness.mint"
          ( plam $ \args ->
              pfieldsN 31 (pconstrFields (pat 0 args)) $ \case
                [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, _, _, _, f29, f30] -> \_ ->
                  pB $
                    pencodeScriptSourcesWitness
                      # (pasByteStr # f0)
                      # (pasByteStr # f1)
                      # (pasByteStr # f2)
                      # (pasByteStr # f3)
                      # (pasInt # f4)
                      # (pasInt # f5)
                      # (pasByteStr # f6)
                      # (pasList # f7)
                      # (pasInt # f8)
                      # (pasInt # f9)
                      # (pasList # f10)
                      # (pasInt # f11)
                      # (pasList # f12)
                      # (pasInt # f13)
                      # (pasByteStr # f14)
                      # (pasInt # f15)
                      # (pasInt # f16)
                      # (pasList # f17)
                      # (pasInt # f18)
                      # (pasInt # f19)
                      # (pasList # f20)
                      # (pasInt # f21)
                      # f22
                      # (pasInt # f23)
                      # (pasInt # f24)
                      # f25
                      # f29
                      # (pasByteStr # f30)
                _ -> \_ -> perror
          )
          [ ProbeCase "stage 0 (inline >= source)" [ssControlD ssSt0] (Returns (B cborSt0))
          , ProbeCase "cost: stage 7 with active observer/receive/mint" [ssControlD ssSt7] (Returns (B cborSt7))
          , ProbeCase "stage 0 with inline < source refused" [ssControlD (ssSt0 {ssInlCnt = 0})] Fails
          , ProbeCase "stage 4 with inline > source refused" [ssControlD (ssSt4 {ssInlCnt = 2})] Fails
          , ProbeCase "negative stage refused" [ssControlD (ssSt0 {ssStage = -1})] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_pending_source.mint"
          (plam $ \args -> pB (pencodeScriptSourcesPendingSourceWitness # pat 0 args # (pasByteStr # pat 1 args)))
          [ ProbeCase "cost: stage 0 pending source" [ssControlD ssSt0, B ihCbor] (Returns (B cborSt0Pend))
          , ProbeCase "empty pending_source_cbor refused" [ssControlD ssSt0, B ""] Fails
          , ProbeCase "stage 1 refused" [ssControlD ssSt1, B ihCbor] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_output_proof.mint"
          (plam $ \args -> pB (pencodeScriptSourcesOutputProofWitness # pat 0 args # LOP.pfromProofControlData (pat 1 args)))
          [ ProbeCase "cost: stage 5 output proof" [ssControlD ssSt5None, noRefCD] (Returns (B cborSt5Proof))
          , ProbeCase "stage 4 refused" [ssControlD ssSt4, noRefCD] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_redeemer_item.mint"
          (plam $ \args -> pB (pencodeScriptSourcesRedeemerItemWitness # pat 0 args # (pasByteStr # pat 1 args)))
          [ ProbeCase "cost: stage 1 redeemer item hash" [ssControlD ssSt1, B (h32 0x55)] (Returns (B cborSt1))
          , ProbeCase "31B hash refused" [ssControlD ssSt1, B (BS.replicate 31 1)] Fails
          , ProbeCase "stage 0 refused" [ssControlD ssSt0, B (h32 0x55)] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_encode_discovery_witness.mint"
          (plam $ \args -> pB (pencodeScriptSourcesDiscoveryWitness # pat 0 args # (pasInt # pat 1 args) # pat 2 args))
          [ ProbeCase "cost: stage 10 discovery witness" [ssControlD ssSt10, I 10, discoveryD discSt10] (Returns (B cborSt10))
          , ProbeCase "stage 7 refused" [ssControlD ssSt7, I 7, discoveryD discSt8] Fails
          ]
      , probe
          ledger
          "vm_witness_ss_v1.ss_exact_control.mint"
          (plam $ \args -> pB (pexactScriptSourcesControl # pat 0 args))
          [ ProbeCase "stage 0 with pending" [ssControlD ssSt0Pend] (Returns (B cborSt0Pend))
          , ProbeCase "stage 1 with redeemer hash" [ssControlD ssSt1] (Returns (B cborSt1))
          , ProbeCase "stage 5 without output_proof" [ssControlD ssSt5None] (Returns (B cborSt5None))
          , ProbeCase "cost: stage 5 with output_proof" [ssControlD ssSt5Proof] (Returns (B cborSt5Proof))
          , ProbeCase "stage 4 (28-item)" [ssControlD ssSt4] (Returns (B cborSt4))
          , ProbeCase "stage 10 (discovery)" [ssControlD ssSt10] (Returns (B cborSt10))
          , ProbeCase "stage 4 with output_proof refused" [ssControlD (ssSt4 {ssOutProof = Just (noRefCD, noRefCbor)})] Fails
          ]
      , -- 5. Script-sources decoders (10 probes)
        probe
          ledger
          "vm_witness_ss_v1.ss_from_data_items.mint"
          (plam $ \args -> pscriptSourcesControlFromDataItems # (pasList # pat 0 args) # pat 1 args # pat 2 args)
          [ ProbeCase "cost: 28 items + discovery" [List (ssDataItemsM ssSt10), discoveryD discSt10, Constr 1 []] (Returns (ssControlD ssSt10))
          , ProbeCase "27 items refused" [List (take 27 (ssDataItemsM ssSt0)), discoveryD emptyDiscoverySpec, Constr 1 []] Fails
          , ProbeCase "31B resolution_schedule_hash refused" [List (take 27 (ssDataItemsM ssSt0) <> [B (BS.replicate 31 1)]), discoveryD emptyDiscoverySpec, Constr 1 []] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_from_witness.mint"
          pscriptSourcesControlFromWitness
          [ ProbeCase "28-item stage 4" [B cborSt4] (Returns (ssControlD ssSt4))
          , ProbeCase "29-item stage 0 pending" [B cborSt0Pend] (Returns (ssControlD ssSt0Pend))
          , ProbeCase "29-item stage 1 redeemer hash" [B cborSt1] (Returns (ssControlD ssSt1))
          , ProbeCase "cost: 29-item stage 5 output_proof" [B cborSt5Proof] (Returns (ssControlD ssSt5Proof))
          , ProbeCase "29-item stage 10 discovery" [B cborSt10] (Returns (ssControlD ssSt10))
          , ProbeCase "29-item stage 4 refused" [B ("\x98\x1d" <> BS.drop 2 cborSt4 <> "\x40")] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_stage_zero_from_witness.mint"
          pscriptSourcesStageZeroControlFromWitness
          [ ProbeCase "28-item stage 0" [B cborSt0] (Returns (ssControlD ssSt0))
          , ProbeCase "cost: 29-item stage 0 pending" [B cborSt0Pend] (Returns (ssControlD ssSt0Pend))
          , ProbeCase "29-item stage 1 refused" [B cborSt1] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_stage_seven_from_witness.mint"
          pscriptSourcesStageSevenControlFromWitness
          [ ProbeCase "cost: 28-item stage 7" [B cborSt7] (Returns (ssControlD ssSt7))
          , ProbeCase "stage 7 missing the final 32-byte schedule hash" [B ("\x98\x1b" <> BS.drop 2 (BS.take (BS.length cborSt7 - 34) cborSt7))] Fails
          , ProbeCase "stage 7 with an extra item" [B ("\x98\x1d" <> BS.drop 2 cborSt7 <> "\x40")] Fails
          , ProbeCase "28-item stage 4 refused" [B cborSt4] Fails
          , ProbeCase "29-item stage 8 refused" [B cborSt8] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_stage_eight_from_witness.mint"
          pscriptSourcesStageEightControlFromWitness
          [ ProbeCase "cost: stage 8 discovery" [B cborSt8] (Returns (ssControlD ssSt8))
          , ProbeCase "stage 9 refused" [B cborSt9] Fails
          , ProbeCase "stage 8 missing discovery" [B (encodeSs28M ssSt8)] Fails
          , ProbeCase "stage 8 with an extra item" [B ("\x98\x1e" <> BS.drop 2 cborSt8 <> "\x40")] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_stage_nine_from_witness.mint"
          pscriptSourcesStageNineControlFromWitness
          [ ProbeCase "cost: stage 9 discovery" [B cborSt9] (Returns (ssControlD ssSt9))
          , ProbeCase "stage 8 refused" [B cborSt8] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_redeemer_scan_from_witness.mint"
          pscriptSourcesRedeemerScanControlFromWitness
          [ ProbeCase "cost: stage 10 accepted" [B cborSt10] (Returns (ssControlD ssSt10))
          , ProbeCase "stage 12 accepted" [B cborSt12] (Returns (ssControlD ssSt12))
          , ProbeCase "stage 11 refused" [B cborSt11] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_stage_ten_from_witness.mint"
          pscriptSourcesStageTenControlFromWitness
          [ ProbeCase "cost: stage 10 discovery" [B cborSt10] (Returns (ssControlD ssSt10))
          , ProbeCase "stage 12 refused" [B cborSt12] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_stage_eleven_from_witness.mint"
          pscriptSourcesStageElevenControlFromWitness
          [ ProbeCase "cost: stage 11 discovery" [B cborSt11] (Returns (ssControlD ssSt11))
          , ProbeCase "stage 10 refused" [B cborSt10] Fails
          ]
      , ssFromWitnessProbe
          "vm_witness_ss_v1.ss_stage_twelve_from_witness.mint"
          pscriptSourcesStageTwelveControlFromWitness
          [ ProbeCase "cost: stage 12 discovery" [B cborSt12] (Returns (ssControlD ssSt12))
          , ProbeCase "stage 11 refused" [B cborSt11] Fails
          ]
      , -- 6. Script-sources binding (1 probe)
        probe
          ledger
          "vm_witness_ss_v1.ss_is_bound.mint"
          (plam $ \args -> pbool (pscriptSourcesControlIsBound # pat 0 args # pat 1 args # pat 2 args))
          [ ProbeCase "stage 0 with valid inline source hash -> True" [preD, transitionD cborSt0Pend preD, ssControlD ssSt0Pend] (Returns (boolD True))
          , ProbeCase "stage 1 with 32B redeemer hash -> True" [preD, transitionD cborSt1 preD, ssControlD ssSt1] (Returns (boolD True))
          , ProbeCase "cost: stage 5 with terminal output_proof -> True" [preD, transitionD cborSt5Proof preD, ssControlD ssSt5Proof] (Returns (boolD True))
          , ProbeCase "stage 6 with active mint fold -> True" [preD, transitionD cborSt6 preD, ssControlD ssSt6] (Returns (boolD True))
          , ProbeCase "stage 7 with active observer & receive -> True" [preD, transitionD cborSt7 preD, ssControlD ssSt7] (Returns (boolD True))
          , ProbeCase "stage 8 discovery -> True" [preD, transitionD cborSt8 preD, ssControlD ssSt8] (Returns (boolD True))
          , ProbeCase "stage 9 discovery -> True" [preD, transitionD cborSt9 preD, ssControlD ssSt9] (Returns (boolD True))
          , ProbeCase "stage 10 discovery -> True" [preD, transitionD cborSt10 preD, ssControlD ssSt10] (Returns (boolD True))
          , ProbeCase "stage 11 discovery -> True" [preD, transitionD cborSt11 preD, ssControlD ssSt11] (Returns (boolD True))
          , ProbeCase "stage 12 discovery -> True" [preD, transitionD cborSt12 preD, ssControlD ssSt12] (Returns (boolD True))
          , let badSt0 = ssSt0Pend {ssSrcCnt = 0, ssSrcPeaks = []}
             in ProbeCase "stage 0 wrong inline source_index -> False" [preD, transitionD (exactSsControlM badSt0) preD, ssControlD badSt0] (Returns (boolD False))
          , let badSt5 = ssSt5None {ssMintFold = mfDone}
             in ProbeCase "stage 5 non-empty mint fold -> False" [preD, transitionD (exactSsControlM badSt5) preD, ssControlD badSt5] (Returns (boolD False))
          , let badSt11 = ssSt11 {ssDiscovery = discSt11 {dsInlBmp = 2}}
             in ProbeCase "stage 11 bitmap overflow (>= 2^source_count) -> False" [preD, transitionD (exactSsControlM badSt11) preD, ssControlD badSt11] (Returns (boolD False))
          , ProbeCase "witness CBOR mismatch -> False" [preD, transitionD (cborSt7 <> "\x00") preD, ssControlD ssSt7] (Returns (boolD False))
          , ProbeCase "stage 0 malformed pending_source_cbor fails" [preD, transitionD cborSt0Pend preD, ssControlD (ssSt0Pend {ssPending = "\xff"})] Fails
          ]
      ]
