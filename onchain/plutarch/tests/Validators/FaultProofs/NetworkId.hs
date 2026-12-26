{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @network_id@ (P041: @step_01@, @forced_step@,
@forced_scan@, and @step_02@) against the Aiken build.
-}
module Validators.FaultProofs.NetworkId (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  blake,
  encItem,
  grammarCheckpoint,
  grammarDigest,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.FaultProof.NetworkId (
  networkGrammarBatch,
  networkIdMismatchReasonTag,
  networkScanBatch,
 )
import Midgard.Lib.NativeTx.FieldAccess (chunkBytesK, fieldPreimageCertificateAssetName)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 0x29]

-- Faults & reasons ------------------------------------------------------------

faultTx, faultForced :: Data
faultTx = Constr 0 []
faultForced = Constr 2 []

faultOut :: Integer -> Data
faultOut idx = Constr 1 [I idx]

netMismatchReason, wrongReason, phase0Reason, phase7Reason, outputNonCanonReason, unusedRedReason, valueNotPresReason :: Data
netMismatchReason = Constr networkIdMismatchReasonTag []
wrongReason = Constr 6 [] -- FeeBelowMinimum
phase0Reason = Constr 0 [I 0]
phase7Reason = Constr 17 []
outputNonCanonReason = Constr 25 [I 0]
unusedRedReason = Constr 34 [I 0]
valueNotPresReason = Constr 46 []

-- Fixtures --------------------------------------------------------------------

outNet :: Bool -> Word8 -> ByteString
outNet prot nid = outputItem prot False nid (bytes 28 0x21)

outMultiAssetNet :: Word8 -> ByteString
outMultiAssetNet nid =
  let hdr = 0x60 + nid
      policyEntry (i :: Word8) = "\x58\x1c" <> bytes 28 i <> "\xa1\x42" <> BS.pack [0x74, i] <> "\x01"
   in "\xa2\x00\x58\x1d"
        <> BS.singleton hdr
        <> bytes 28 0x21
        <> "\x01\x82\x1a\x00\x1e\x84\x80\xb4"
        <> mconcat (policyEntry <$> [1 .. 20])

txNet0, txNet1, txNet255, txInvalid, txForeignOut, txProtForeignOut, txNibble2, txProtNibble7, txTwoGood, txTwoBad, txForeignBadTail, txTruncatedOut, txMultiAssetForeign, txNonCanonSecond, txNonCanonBeforeForeign, txForeignBeforeNonCanon, txTruncatedScan :: TxFixture
txNet0 = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet False 0]}
txNet1 = mkTxFixture baseBody {bNetworkId = 1, bOutputs = [outNet False 0]}
txNet255 = mkTxFixture baseBody {bNetworkId = 255, bOutputs = [outNet False 0]}
txInvalid = mkTxFixture txNet1.tfSpec {bValidityCode = 1}
txForeignOut = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet False 1]}
txProtForeignOut = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet True 1]}
txNibble2 = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet False 2]}
txProtNibble7 = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet True 7]}
txTwoGood = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet False 0, outNet True 0]}
txTwoBad = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet False 0, outNet False 1]}
txForeignBadTail = mkTxFixture baseBody {bNetworkId = 0, bOutputs = ["\xa2\x00\x58\x1d\x61" <> bytes 28 0x21 <> "\x01\xff"]}
txTruncatedOut = mkTxFixture baseBody {bNetworkId = 0, bOutputs = ["\xa2\x00\x58\x1d\x61" <> bytes 16 0x21]}
txMultiAssetForeign = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outMultiAssetNet 1]}
txNonCanonSecond = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet False 0, "\xff"]}
txNonCanonBeforeForeign = mkTxFixture baseBody {bNetworkId = 0, bOutputs = ["\xff", outNet False 1]}
txForeignBeforeNonCanon = mkTxFixture baseBody {bNetworkId = 0, bOutputs = [outNet False 1, "\xff"]}
txTruncatedScan = mkTxFixture baseBody {bNetworkId = 0, bOutputs = ["\xa2\x00\x58\x1d\x60" <> bytes 16 0x21]}

-- 360 minimal 41-byte outputs -> 3 + 360*43 = 15,483 B > chunkBytesK (15,148),
-- exercising real 2-chunk tier-3 certified carriage in forced_scan.
txTier3 :: TxFixture
txTier3 = mkTxFixture baseBody {bNetworkId = 0, bOutputs = replicate 360 (outNet False 0)}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x77), I 0]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

forcedStepHash, forcedScanHash :: ByteString
forcedStepHash = scanHash
forcedScanHash = terminalHash

-- State constructors ----------------------------------------------------------

step02StateD :: ByteString -> Integer -> Integer -> Data -> Data -> Data
step02StateD tid commNet expNet fault fkOpt =
  Constr 0 [B tid, I commNet, I expNet, fault, fkOpt]

boundV1D :: TxFixture -> Integer -> Data
boundV1D tf expNet = Constr 0 [B tf.tfTxId, I tf.tfSpec.bNetworkId, I expNet, B forcedKeyBytes]

readyD :: TxFixture -> Integer -> Data
readyD tf expNet = Constr 0 [boundV1D tf expNet]

grammarD :: TxFixture -> Integer -> ByteString -> Data
grammarD tf expNet cpHash = Constr 1 [boundV1D tf expNet, B cpHash]

scanningD :: TxFixture -> Integer -> ByteString -> Data
scanningD tf expNet cpHash = Constr 2 [boundV1D tf expNet, B cpHash]

-- Tier-3 certified preimage helpers -------------------------------------------

certifiedSetup :: TxFixture -> ([TxInInfo], Data)
certifiedSetup tf =
  let preimage = tf.tfFields !! 2
      total = toInteger (BS.length preimage)
      k = fromInteger chunkBytesK
      c0 = BS.take k preimage
      c1 = BS.drop k preimage
      d0 = blake c0
      d1 = blake c1
      certDatum =
        Constr
          0
          [ B (bytes 28 0xab)
          , B tf.tfTxId
          , I 2
          , B (blake preimage)
          , I total
          , List [B d0, B d1]
          ]
      certRef =
        TxInInfo (refAt 0x60 0) $
          TxOut
            (scriptAddress fpPolicy)
            (value 2_000_000 [(cs fpPolicy, tn fieldPreimageCertificateAssetName, 1)])
            (inline certDatum)
            Nothing
      chunkRef0 = TxInInfo (refAt 0x61 0) (TxOut (scriptAddress fpPolicy) (value 2_000_000 []) (inline (B c0)) Nothing)
      chunkRef1 = TxInInfo (refAt 0x62 0) (TxOut (scriptAddress fpPolicy) (value 2_000_000 []) (inline (B c1)) Nothing)
      opening = bodyOpening tf.tfCompactForced (Constr 2 [I 0, List [I 1, I 2]])
   in ([certRef, chunkRef0, chunkRef1], opening)

-- Step 01 cases ---------------------------------------------------------------

step01Params :: CurrencySymbol -> [Data]
step01Params thread = [B nextHash, B forcedStepHash, B (symbolBytes thread), B hubHash, I 0]

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      nameAcc = threadNameFor cat4 hdrAcc
      outTx = step02StateD txNet1.tfTxId 1 0 faultTx none
      outOut = step02StateD txNet0.tfTxId 0 0 (faultOut 0) none
      (txAccTx, inclTx) = acceptedBlockTx cat4 hdrAcc txNet1 txPhasRoot none outTx
      (txAccTxChk, inclTxChk) = acceptedChunkedBlockTx cat4 hdrAcc txNet1 txPhasRoot none outTx
      (txAccOut, inclOut) = acceptedBlockTx cat4 hdrAcc txNet0 txPhasRoot none outOut
      (txInv, inclInv) = acceptedBlockTx cat4 hdrAcc txInvalid txPhasRoot none (step02StateD txInvalid.tfTxId 1 0 faultTx none)
      redAcc incl fault = Constr 1 [Constr 0 [some incl, none, fault]]
      redFrc inclOpt fault = Constr 1 [Constr 0 [inclOpt, some (Constr 0 [I 0, I 0]), fault]]
      mkDispatchTx inSt handoff =
        emptyTx
          { inputs = [threadIn nameAcc (stepDatum inSt)]
          , outputs = [nextOut forcedStepHash nameAcc (stepDatum (some handoff))]
          , signatories = [prover]
          }
      txDispForced = mkDispatchTx none faultForced
      txDispTx = mkDispatchTx none faultTx
      txDispOut2 = mkDispatchTx none (faultOut 2)
      txDispPopulated = mkDispatchTx (some faultForced) faultForced
      txDispBadHandoff = mkDispatchTx none (faultOut 1)
      contRed edit tx =
        let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
            incl =
              Constr
                0
                [ Constr
                    0
                    [ I i
                    , I o
                    , I (refAtIdx tx hubRef)
                    , I (refAtIdx tx blockRef)
                    , B txNet1.tfTxId
                    , B txNet1.tfNormalSource
                    , B txPhasRoot
                    , List []
                    ]
                ]
         in redAcc incl faultTx
   in [ spend (step01Params threadCs) "accepted: TransactionNetwork direct" Accept txAccTx (redAcc inclTx faultTx)
      , spend (step01Params threadCs) "accepted: TransactionNetwork chunked" Accept txAccTxChk (redAcc inclTxChk faultTx)
      , spend (step01Params threadCs) "accepted: OutputNetwork 0" Accept txAccOut (redAcc inclOut (faultOut 0))
      , spend (step01Params threadCs) "accepted: TxIsInvalid rejected" Reject txInv (redAcc inclInv faultTx)
      , spend (step01Params threadCs) "accepted: negative OutputNetwork rejected" Reject txAccOut (redAcc inclOut (faultOut (-1)))
      , spend (step01Params threadCs) "accepted: ForcedNetworkIdMismatch without forced_source rejected" Reject txAccOut (redAcc inclOut faultForced)
      , spend (step01Params threadCs) "forced dispatch: ForcedNetworkIdMismatch" Accept txDispForced (redFrc none faultForced)
      , spend (step01Params threadCs) "forced dispatch: TransactionNetwork" Accept txDispTx (redFrc none faultTx)
      , spend (step01Params threadCs) "forced dispatch: OutputNetwork 2" Accept txDispOut2 (redFrc none (faultOut 2))
      , spend (step01Params threadCs) "forced dispatch: negative OutputNetwork rejected" Reject txDispOut2 (redFrc none (faultOut (-1)))
      , spend (step01Params threadCs) "forced dispatch: populated prior state rejected" Reject txDispPopulated (redFrc none faultForced)
      , spend (step01Params threadCs) "forced dispatch: tx_inclusion Some rejected" Reject txDispForced (redFrc (some inclTx) faultForced)
      , spend (step01Params threadCs) "forced dispatch: mismatched handoff state rejected" Reject txDispBadHandoff (redFrc none (faultOut 2))
      ]
        <> cancelCases step01Params nameAcc none
        <> continueCases "continue" (step01Params threadCs) threadCs nameAcc txAccTx contRed

-- Forced step cases -----------------------------------------------------------

forcedStepParams :: CurrencySymbol -> [Data]
forcedStepParams thread = [B forcedScanHash, B nextHash, B (symbolBytes thread), I 0]

forcedStepCases :: [Case]
forcedStepCases =
  let mkForcedCase tf mReason handoff dest outSt =
        let (fRoot, fMem) = forcedMembership forcedKey (forcedLeaf tf mReason)
            hdr = headerDataFor emptyRoot 0 fRoot 1 10 44 155_381
            name = threadNameFor cat4 hdr
            tx =
              emptyTx
                { inputs = [threadIn name (stepDatum (some handoff))]
                , outputs = [nextOut dest name (stepDatum (some outSt))]
                , signatories = [prover]
                }
            red i o = Constr 1 [Constr 0 [I i, I o, hdr, fMem]]
         in (name, handoff, tx, red)
      (name0, h0, txRej0, redRej0) = mkForcedCase txNet0 (Just netMismatchReason) faultForced forcedScanHash (readyD txNet0 0)
      (_, _, txRej255, redRej255) = mkForcedCase txNet255 (Just netMismatchReason) faultForced forcedScanHash (readyD txNet255 0)
      (_, _, txRejHonest, redRejHonest) = mkForcedCase txNet1 (Just netMismatchReason) faultForced forcedScanHash (readyD txNet1 0)
      (_, _, txRejWrongR, redRejWrongR) = mkForcedCase txNet0 (Just wrongReason) faultForced forcedScanHash (readyD txNet0 0)
      (_, _, txRejValidLeaf, redRejValidLeaf) = mkForcedCase txNet0 Nothing faultForced forcedScanHash (readyD txNet0 0)
      (_, _, txAccTx, redAccTx) =
        mkForcedCase txNet1 Nothing faultTx nextHash (step02StateD txNet1.tfTxId 1 0 faultTx (some (B forcedKeyBytes)))
      (_, _, txAccOut, redAccOut) =
        mkForcedCase txNet0 Nothing (faultOut 0) nextHash (step02StateD txNet0.tfTxId 0 0 (faultOut 0) (some (B forcedKeyBytes)))
      (_, _, txAccRejLeaf, redAccRejLeaf) =
        mkForcedCase txNet1 (Just netMismatchReason) faultTx nextHash (step02StateD txNet1.tfTxId 1 0 faultTx (some (B forcedKeyBytes)))
      (_, _, txCompBodyFee, redCompBodyFee) =
        mkForcedCase txNet1 (Just wrongReason) faultTx nextHash (step02StateD txNet1.tfTxId 1 0 faultTx (some (B forcedKeyBytes)))
      (_, _, txCompBodyP12, redCompBodyP12) =
        mkForcedCase txNet1 (Just valueNotPresReason) faultTx nextHash (step02StateD txNet1.tfTxId 1 0 faultTx (some (B forcedKeyBytes)))
      (_, _, txCompBodyP0, redCompBodyP0) =
        mkForcedCase txNet1 (Just phase0Reason) faultTx nextHash (step02StateD txNet1.tfTxId 1 0 faultTx (some (B forcedKeyBytes)))
      (_, _, txCompOutP12, redCompOutP12) =
        mkForcedCase txForeignOut (Just valueNotPresReason) (faultOut 0) nextHash (step02StateD txForeignOut.tfTxId 0 0 (faultOut 0) (some (B forcedKeyBytes)))
      (_, _, txCompOutUnused, redCompOutUnused) =
        mkForcedCase txForeignOut (Just unusedRedReason) (faultOut 0) nextHash (step02StateD txForeignOut.tfTxId 0 0 (faultOut 0) (some (B forcedKeyBytes)))
      (_, _, txCompOutNonCanon, redCompOutNonCanon) =
        mkForcedCase txForeignOut (Just outputNonCanonReason) (faultOut 0) nextHash (step02StateD txForeignOut.tfTxId 0 0 (faultOut 0) (some (B forcedKeyBytes)))
      (_, _, txCompOutNet, redCompOutNet) =
        mkForcedCase txForeignOut (Just netMismatchReason) (faultOut 0) nextHash (step02StateD txForeignOut.tfTxId 0 0 (faultOut 0) (some (B forcedKeyBytes)))
      (_, _, txCompOutP7, redCompOutP7) =
        mkForcedCase txForeignOut (Just phase7Reason) (faultOut 0) nextHash (step02StateD txForeignOut.tfTxId 0 0 (faultOut 0) (some (B forcedKeyBytes)))
      contRed edit tx =
        let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress forcedScanHash) tx)
         in redRej0 i o
   in [ spend (forcedStepParams threadCs) "rejected forced leaf net 0 -> forced_scan.Ready" Accept txRej0 (redRej0 0 0)
      , spend (forcedStepParams threadCs) "rejected forced leaf net 255 -> forced_scan.Ready" Accept txRej255 (redRej255 0 0)
      , spend (forcedStepParams threadCs) "honest body network mismatch (net 1) refused" Reject txRejHonest (redRejHonest 0 0)
      , spend (forcedStepParams threadCs) "foreign rejection reason rejected" Reject txRejWrongR (redRejWrongR 0 0)
      , spend (forcedStepParams threadCs) "ForcedTxValid with ForcedNetworkIdMismatch handoff rejected" Reject txRejValidLeaf (redRejValidLeaf 0 0)
      , spend (forcedStepParams threadCs) "accepted forced leaf TransactionNetwork -> step_02" Accept txAccTx (redAccTx 0 0)
      , spend (forcedStepParams threadCs) "accepted forced leaf OutputNetwork -> step_02" Accept txAccOut (redAccOut 0 0)
      , spend (forcedStepParams threadCs) "rejected forced leaf with TransactionNetwork handoff rejected" Reject txAccRejLeaf (redAccRejLeaf 0 0)
      , spend (forcedStepParams threadCs) "compound fault: body mismatch precedes FeeBelowMinimum -> step_02" Accept txCompBodyFee (redCompBodyFee 0 0)
      , spend (forcedStepParams threadCs) "compound fault: body mismatch precedes ValueNotPreserved -> step_02" Accept txCompBodyP12 (redCompBodyP12 0 0)
      , spend (forcedStepParams threadCs) "compound fault: Phase 0 precedes body mismatch rejected" Reject txCompBodyP0 (redCompBodyP0 0 0)
      , spend (forcedStepParams threadCs) "compound fault: output mismatch precedes ValueNotPreserved -> step_02" Accept txCompOutP12 (redCompOutP12 0 0)
      , spend (forcedStepParams threadCs) "compound fault: output mismatch precedes UnusedRedeemer -> step_02" Accept txCompOutUnused (redCompOutUnused 0 0)
      , spend (forcedStepParams threadCs) "compound fault: OutputNonCanonical precedes output mismatch rejected" Reject txCompOutNonCanon (redCompOutNonCanon 0 0)
      , spend (forcedStepParams threadCs) "compound fault: exact NetworkIdMismatch with OutputNetwork rejected" Reject txCompOutNet (redCompOutNet 0 0)
      , spend (forcedStepParams threadCs) "compound fault: Phase 7 precedes output mismatch rejected" Reject txCompOutP7 (redCompOutP7 0 0)
      ]
        <> cancelCases forcedStepParams name0 (some h0)
        <> continueCases "continue" (forcedStepParams threadCs) threadCs name0 txRej0 contRed

-- Forced scan cases -----------------------------------------------------------

forcedScanParams :: CurrencySymbol -> [Data]
forcedScanParams thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

forcedScanCases :: [Case]
forcedScanCases =
  let name = threadNameFor cat4 (headerDataFor emptyRoot 0 (bytes 32 0x70) 1 10 44 155_381)
      mkLoopTx inSt outSt refs =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [nextOut ownScript name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkExitTx inSt outSt refs =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [nextOut nextHash name (stepDatum (some outSt))]
          , signatories = [prover]
          }

      -- 2-output inline walk: Open -> Advance(1) -> Advance(1) -> step_02
      open2 = bodyOpening txTwoGood.tfCompactForced (Constr 0 [B (txTwoGood.tfFields !! 2)])
      f2Bytes = txTwoGood.tfFields !! 2
      total2 = toInteger (BS.length f2Bytes)
      hdrLen2 = toInteger (BS.length (arrayHeader 2))
      off1 = hdrLen2 + toInteger (BS.length (encItem (outNet False 0)))
      wcStart2 = walkCheckpoint txTwoGood.tfTxId 2 total2 2 0 hdrLen2
      wcMid2 = walkCheckpoint txTwoGood.tfTxId 2 total2 2 1 off1
      stReady2 = readyD txTwoGood 0
      stScan0 = scanningD txTwoGood 0 (walkDigest wcStart2)
      stScan1 = scanningD txTwoGood 0 (walkDigest wcMid2)
      stDone2 = step02StateD txTwoGood.tfTxId 0 0 faultForced (some (B forcedKeyBytes))

      txOpen2 = mkLoopTx stReady2 stScan0 []
      txAdvMid = mkLoopTx stScan0 stScan1 []
      txAdvDone = mkExitTx stScan1 stDone2 []

      -- Foreign output refuses Advance; non-canonical output exits cleanly to step_02
      open2Bad = bodyOpening txTwoBad.tfCompactForced (Constr 0 [B (txTwoBad.tfFields !! 2)])
      total2Bad = toInteger (BS.length (txTwoBad.tfFields !! 2))
      wcStartBad = walkCheckpoint txTwoBad.tfTxId 2 total2Bad 2 0 hdrLen2
      stScanBad = scanningD txTwoBad 0 (walkDigest wcStartBad)
      stDoneBad = step02StateD txTwoBad.tfTxId 0 0 faultForced (some (B forcedKeyBytes))
      txAdvBad = mkExitTx stScanBad stDoneBad []

      mkScanStart tf count =
        let fBytes = tf.tfFields !! 2
            tot = toInteger (BS.length fBytes)
            hLen = toInteger (BS.length (arrayHeader count))
            wc = walkCheckpoint tf.tfTxId 2 tot (toInteger count) 0 hLen
            op = bodyOpening tf.tfCompactForced (Constr 0 [B fBytes])
            stS = scanningD tf 0 (walkDigest wc)
            stD = step02StateD tf.tfTxId 0 0 faultForced (some (B forcedKeyBytes))
         in (op, wc, mkExitTx stS stD [])
      (openNc2, wcNc2, txAdvNc2) = mkScanStart txNonCanonSecond 2
      (openNcFirst, wcNcFirst, txAdvNcFirst) = mkScanStart txNonCanonBeforeForeign 2
      (openForFirst, wcForFirst, txAdvForFirst) = mkScanStart txForeignBeforeNonCanon 2
      (openTrunc, wcTrunc, txAdvTrunc) = mkScanStart txTruncatedScan 1

      -- Tier-3 certified 360-output grammar + walk route
      (refs3, open3) = certifiedSetup txTier3
      f3Bytes = txTier3.tfFields !! 2
      total3 = toInteger (BS.length f3Bytes)
      f3Hash = blake f3Bytes
      hdrLen3 = toInteger (BS.length (arrayHeader 360))
      itemW3 = toInteger (BS.length (encItem (outNet False 0)))
      gc128 = grammarCheckpoint txTier3.tfTxId 2 f3Hash total3 360 128 (hdrLen3 + 128 * itemW3)
      gc256 = grammarCheckpoint txTier3.tfTxId 2 f3Hash total3 360 256 (hdrLen3 + 256 * itemW3)
      gc360 = grammarCheckpoint txTier3.tfTxId 2 f3Hash total3 360 360 total3
      wcStart3 = walkCheckpoint txTier3.tfTxId 2 total3 360 0 hdrLen3
      wcAfter64 = walkCheckpoint txTier3.tfTxId 2 total3 360 64 (hdrLen3 + 64 * itemW3)

      txOpen3Reject = mkLoopTx (readyD txTier3 0) (scanningD txTier3 0 (walkDigest wcStart3)) refs3
      txStartGram = mkLoopTx (readyD txTier3 0) (grammarD txTier3 0 (grammarDigest gc128)) refs3
      txResGram = mkLoopTx (grammarD txTier3 0 (grammarDigest gc128)) (grammarD txTier3 0 (grammarDigest gc256)) refs3
      txFinGram = mkLoopTx (grammarD txTier3 0 (grammarDigest gc360)) (scanningD txTier3 0 (walkDigest wcStart3)) refs3
      txAdvTier3 = mkLoopTx (scanningD txTier3 0 (walkDigest wcStart3)) (scanningD txTier3 0 (walkDigest wcAfter64)) refs3

      redOpen op i o = Constr 1 [Constr 0 [I i, I o, op]]
      redStartG op b i o = Constr 1 [Constr 1 [I i, I o, op, I b]]
      redResG op cp b i o = Constr 1 [Constr 2 [I i, I o, op, B cp, I b]]
      redFinG op cp i o = Constr 1 [Constr 3 [I i, I o, op, B cp]]
      redAdv op cp b i o = Constr 1 [Constr 4 [I i, I o, op, B cp, I b]]

      contRed edit tx =
        let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
         in redAdv open2 wcMid2 1 i o
   in [ spend (forcedScanParams threadCs) "Open: inline 2 outputs" Accept txOpen2 (redOpen open2 0 0)
      , spend (forcedScanParams threadCs) "Open: certified tier-3 rejected" Reject txOpen3Reject (redOpen open3 0 0)
      , spend (forcedScanParams threadCs) "Advance: batch 1 of 2 self-loops" Accept txAdvMid (redAdv open2 wcStart2 1 0 0)
      , spend (forcedScanParams threadCs) "Advance: batch 2 of 2 exits to step_02" Accept txAdvDone (redAdv open2 wcMid2 1 0 0)
      , spend (forcedScanParams threadCs) "Advance: foreign output network refused" Reject txAdvBad (redAdv open2Bad wcStartBad 2 0 0)
      , spend (forcedScanParams threadCs) "Advance: non-canonical second output exits cleanly to step_02" Accept txAdvNc2 (redAdv openNc2 wcNc2 2 0 0)
      , spend (forcedScanParams threadCs) "Advance: non-canonical before foreign exits cleanly to step_02 (batch 1)" Accept txAdvNcFirst (redAdv openNcFirst wcNcFirst 1 0 0)
      , spend (forcedScanParams threadCs) "Advance: non-canonical before foreign exits cleanly to step_02 (batch 2)" Accept txAdvNcFirst (redAdv openNcFirst wcNcFirst 2 0 0)
      , spend (forcedScanParams threadCs) "Advance: foreign before non-canonical stays refused" Reject txAdvForFirst (redAdv openForFirst wcForFirst 2 0 0)
      , spend (forcedScanParams threadCs) "Advance: truncated address output exits cleanly to step_02" Accept txAdvTrunc (redAdv openTrunc wcTrunc 1 0 0)
      , spend (forcedScanParams threadCs) "Advance: budget 0 rejected" Reject txAdvMid (redAdv open2 wcStart2 0 0 0)
      , spend (forcedScanParams threadCs) "Advance: budget > scan_batch rejected" Reject txAdvMid (redAdv open2 wcStart2 (networkScanBatch + 1) 0 0)
      , spend (forcedScanParams threadCs) "StartGrammar: tier-3 first 128 outputs" Accept txStartGram (redStartG open3 networkGrammarBatch 0 0)
      , spend (forcedScanParams threadCs) "StartGrammar: budget > grammar_batch rejected" Reject txStartGram (redStartG open3 (networkGrammarBatch + 1) 0 0)
      , spend (forcedScanParams threadCs) "ResumeGrammar: tier-3 128 -> 256" Accept txResGram (redResG open3 gc128 networkGrammarBatch 0 0)
      , spend (forcedScanParams threadCs) "ResumeGrammar: already complete rejected" Reject txFinGram (redResG open3 gc360 1 0 0)
      , spend (forcedScanParams threadCs) "FinishGrammar: complete grammar -> Scanning" Accept txFinGram (redFinG open3 gc360 0 0)
      , spend (forcedScanParams threadCs) "FinishGrammar: incomplete grammar rejected" Reject txFinGram (redFinG open3 gc256 0 0)
      , spend (forcedScanParams threadCs) "Advance: tier-3 certified batch of 64" Accept txAdvTier3 (redAdv open3 wcStart3 networkScanBatch 0 0)
      ]
        <> cancelCases forcedScanParams name (some stScan1)
        <> continueCases "continue" (forcedScanParams threadCs) threadCs name txAdvDone contRed

-- Step 02 cases ---------------------------------------------------------------

step02Params :: Roles -> [Data]
step02Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy), B fpPolicy, B grammarPolicy]

step02Cases :: [Case]
step02Cases =
  let name = threadNameFor cat4 (headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381)
      mkRed opOpt gramOpt i o m = Constr 1 [Constr 0 [I i, I o, I m, opOpt, gramOpt]]
      run label expect st refs opOpt gramOpt =
        let tx = finalizeBaseTx name (some st) refs
         in spend (step02Params roles) label expect tx (mkRed opOpt gramOpt (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)))

      stTxBad = step02StateD txNet1.tfTxId 1 0 faultTx none
      stTxGood = step02StateD txNet0.tfTxId 0 0 faultTx none
      stTxAbsent = step02StateD txNet255.tfTxId 255 0 faultTx none
      stOutBad = step02StateD txForeignOut.tfTxId 0 0 (faultOut 0) none
      stOutProtBad = step02StateD txProtForeignOut.tfTxId 0 0 (faultOut 0) none
      stOutNib2 = step02StateD txNibble2.tfTxId 0 0 (faultOut 0) none
      stOutProt7 = step02StateD txProtNibble7.tfTxId 0 0 (faultOut 0) none
      stOutGood = step02StateD txNet0.tfTxId 0 0 (faultOut 0) none
      stOutOob = step02StateD txForeignOut.tfTxId 0 0 (faultOut 5) none
      stFrcOutBad = step02StateD txForeignOut.tfTxId 0 0 (faultOut 0) (some (B forcedKeyBytes))
      stFrcOutGood = step02StateD txNet0.tfTxId 0 0 (faultOut 0) (some (B forcedKeyBytes))
      stFrcRejOk = step02StateD txNet0.tfTxId 0 0 faultForced (some (B forcedKeyBytes))
      stFrcRejNoKey = step02StateD txNet0.tfTxId 0 0 faultForced none
      stOutBadTail = step02StateD txForeignBadTail.tfTxId 0 0 (faultOut 0) none
      stOutTrunc = step02StateD txTruncatedOut.tfTxId 0 0 (faultOut 0) none
      stOutMulti = step02StateD txMultiAssetForeign.tfTxId 0 0 (faultOut 0) none

      openNormal tf = bodyOpening tf.tfCompactNormal (Constr 0 [B (tf.tfFields !! 2)])
      openForced tf = bodyOpening tf.tfCompactForced (Constr 0 [B (tf.tfFields !! 2)])

      -- Grammar certificate route
      gRefGood = TxInInfo grammarRef (grammarCertOut txForeignOut.tfTxId 2 txForeignOut.tfSpec.bOutputs)
      gRefWrongField = TxInInfo grammarRef (grammarCertOut txForeignOut.tfTxId 5 txForeignOut.tfSpec.bOutputs)
   in [ run "TransactionNetwork: explicit foreign 1 convicts" Accept stTxBad [] none none
      , run "TransactionNetwork: matching 0 refused" Reject stTxGood [] none none
      , run "TransactionNetwork: absent 255 refused" Reject stTxAbsent [] none none
      , run "TransactionNetwork: unused outputs_opening rejected" Reject stTxBad [] (some (openNormal txNet1)) none
      , run "TransactionNetwork: unused grammar_ref_input_index rejected" Reject stTxBad [] none (some (I 0))
      , run "OutputNetwork: foreign 1 convicts" Accept stOutBad [] (some (openNormal txForeignOut)) none
      , run "OutputNetwork: protected foreign 1 convicts" Accept stOutProtBad [] (some (openNormal txProtForeignOut)) none
      , run "OutputNetwork: raw nibble 2 convicts" Accept stOutNib2 [] (some (openNormal txNibble2)) none
      , run "OutputNetwork: protected foreign 7 (nibble 15) convicts" Accept stOutProt7 [] (some (openNormal txProtNibble7)) none
      , run "OutputNetwork: matching 0 refused" Reject stOutGood [] (some (openNormal txNet0)) none
      , run "OutputNetwork: out-of-range index rejected" Reject stOutOob [] (some (openNormal txForeignOut)) none
      , run "OutputNetwork: forged preimage rejected" Reject stOutGood [] (some (bodyOpening txNet0.tfCompactNormal (Constr 0 [B (txForeignOut.tfFields !! 2)]))) none
      , run "OutputNetwork: grammar certificate route convicts" Accept stOutBad [gRefGood] (some (openNormal txForeignOut)) (some (I 0))
      , run "OutputNetwork: wrong-field grammar certificate rejected" Reject stOutBad [gRefWrongField] (some (openNormal txForeignOut)) (some (I 0))
      , run "OutputNetwork: accepted forced leaf (source_kind 1) convicts" Accept stFrcOutBad [] (some (openForced txForeignOut)) none
      , run "OutputNetwork: accepted forced leaf honest output refused" Reject stFrcOutGood [] (some (openForced txNet0)) none
      , run "OutputNetwork: accepted forced leaf with normal compact rejected" Reject stFrcOutBad [] (some (openNormal txForeignOut)) none
      , run "ForcedNetworkIdMismatch: valid forced_source_key convicts" Accept stFrcRejOk [] none none
      , run "ForcedNetworkIdMismatch: missing forced_source_key rejected" Reject stFrcRejNoKey [] none none
      , run "ForcedNetworkIdMismatch: unexpected outputs_opening rejected" Reject stFrcRejOk [] (some (openForced txNet0)) none
      , run "ForcedNetworkIdMismatch: unexpected grammar_ref_input_index rejected" Reject stFrcRejOk [] none (some (I 0))
      , run
          "OutputNetwork: foreign 1 with malformed value/datum tail convicts"
          (ProvenRedundant "7c: network_id/step_02 decodes only the output address prefix; Aiken calls full decode_midgard_tx_output_cbor and crashes on a malformed value/datum tail")
          stOutBadTail
          []
          (some (openNormal txForeignBadTail))
          none
      , run "OutputNetwork: truncated output (< 4 + addrLen bytes) rejected" Reject stOutTrunc [] (some (openNormal txTruncatedOut)) none
      , run "OutputNetwork: 20-policy multi-asset foreign 1 convicts (O(1) address prefix)" Accept stOutMulti [] (some (openNormal txMultiAssetForeign)) none
      ]
        <> finalizeChecks (step02Params roles) name (some stTxBad) [] (mkRed none none)
        <> cancelCases (\thread -> step02Params roles {threadPolicy = thread}) name (some stTxBad)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "network_id"
    [ differentialPort
        ledger
        "fraud_proofs/network_id/step_01.main.spend"
        step01Cases
    , differentialPort
        ledger
        "fraud_proofs/network_id/step_01.main.else"
        (purposeCases (step01Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/network_id/forced_step.main.spend"
        forcedStepCases
    , differentialPort
        ledger
        "fraud_proofs/network_id/forced_step.main.else"
        (purposeCases (forcedStepParams threadCs))
    , differentialPort
        ledger
        "fraud_proofs/network_id/forced_scan.main.spend"
        forcedScanCases
    , differentialPort
        ledger
        "fraud_proofs/network_id/forced_scan.main.else"
        (purposeCases (forcedScanParams threadCs))
    , differentialPort
        ledger
        "fraud_proofs/network_id/step_02.main.spend"
        step02Cases
    , differentialPort
        ledger
        "fraud_proofs/network_id/step_02.main.else"
        (purposeCases (step02Params roles))
    ]
