{-# LANGUAGE DuplicateRecordFields #-}

{- | Tests for all six active @missing_signature@ validators (P044):

* @step_01.main@ (differential against Aiken)
* @step_02.main@ (direct Plutarch: hands 28-byte @missing_required_signer_hash@
  and empty checkpoint directly to @step_04@, retiring Aiken's @step_03@)
* @step_04.main@ (direct Plutarch: scans field 7 checking
  @blake2b_224(vk) /= missing_hash || not (verifyEd25519 vk txId sig)@,
  covering unrevealable hashes, forged-signature decoys, valid signatures, and
  multi-batch scans)
* @forced_step.main@ (differential against Aiken)
* @forced_signer.main@ (differential against Aiken)
* @forced_witness.main@ (differential against Aiken)
-}
module Validators.FaultProofs.MissingSignature (tests) where

import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  blake,
  encItem,
  inlineC,
  rawC,
  rawIn,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.MissingSignature (
  requiredSignerUnsignedReasonTag,
  witnessScanBatchSize,
 )
import Plutarch.Script (serialiseScript)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, preprodScripts, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  ownRef,
  purposeCases,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 8]

forcedStepHash, forcedSignerHash, forcedWitnessHash :: ByteString
forcedStepHash = hash28 0x61
forcedSignerHash = hash28 0x62
forcedWitnessHash = hash28 0x63

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x81

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 17]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

reqSignerReason :: Integer -> Data
reqSignerReason idx = Constr requiredSignerUnsignedReasonTag [I idx]

missingVkey :: ByteString
missingVkey = bytes 32 0x70

missingVkeyHash, unrevealableHash :: ByteString
missingVkeyHash = blake224 missingVkey
unrevealableHash = bytes 28 0xde

txWithSigners, txBadCode, txValidBase, tx35Wits, txEmptyWits, txUnrevealable :: TxFixture
txDecoy, txDecoyAndValid, txBadFrame1, txBadFrame2, tx35WithValidAt34, tx32Decoys :: TxFixture
txWithSigners =
  mkTxFixture
    baseBody
      { bSigners = [missingVkeyHash, otherVkeyHash]
      , bAddrWits = [witnessItem validVkey validSig, witnessItem otherVkey badSig]
      }
txBadCode =
  mkTxFixture
    baseBody
      { bSigners = [missingVkeyHash]
      , bValidityCode = 1
      }
txValidBase = mkTxFixture baseBody -- tfTxId == baseTxIdExpected so validSig verifies!
tx35Wits =
  mkTxFixture
    baseBody
      { bSigners = [missingVkeyHash]
      , bAddrWits = [witnessItem (bytes 32 (fromIntegral (0x10 + i))) badSig | i <- [0 .. 34 :: Int]]
      }
txEmptyWits =
  mkTxFixture
    baseBody
      { bSigners = [unrevealableHash]
      , bAddrWits = []
      }
txUnrevealable =
  mkTxFixture
    baseBody
      { bSigners = [unrevealableHash]
      , bAddrWits = [witnessItem validVkey validSig, witnessItem otherVkey badSig]
      }
-- Same body as baseBody (tfTxId == baseTxIdExpected), so validSig verifies and badSig fails Ed25519.
txDecoy =
  mkTxFixture
    baseBody
      { bAddrWits = [witnessItem validVkey badSig, witnessItem otherVkey badSig]
      }
txDecoyAndValid =
  mkTxFixture
    baseBody
      { bAddrWits = [witnessItem validVkey badSig, witnessItem validVkey validSig]
      }
txBadFrame1 =
  mkTxFixture
    baseBody
      { bAddrWits = ["\x83\x58\x20" <> validVkey <> "\x58\x40" <> badSig]
      }
txBadFrame2 =
  mkTxFixture
    baseBody
      { bAddrWits = ["\x82\x58\x20" <> validVkey <> "\x58\x41" <> badSig]
      }
tx35WithValidAt34 =
  mkTxFixture
    baseBody
      { bAddrWits =
          [witnessItem (bytes 32 (fromIntegral (0x10 + i))) badSig | i <- [0 .. 33 :: Int]]
            <> [witnessItem validVkey validSig]
      }
-- Worst-case 32-witness batch: all 32 witnesses match validVkeyHash with forged signatures (32 Ed25519 checks in 1 tx).
tx32Decoys =
  mkTxFixture
    baseBody
      { bAddrWits = replicate (fromInteger witnessScanBatchSize) (witnessItem validVkey badSig)
      }

walkCpFor :: TxFixture -> Integer -> Int -> ByteString
walkCpFor tf fieldIdx nextIdx =
  let items = case fieldIdx of
        7 -> tf.tfSpec.bAddrWits
        _ -> error "walkCpFor: unexpected field"
      fBytes = tf.tfFields !! fromInteger fieldIdx
      hdrLen = BS.length (arrayHeader (length items))
      off = hdrLen + sum (BS.length . encItem <$> take nextIdx items)
   in walkCheckpoint tf.tfTxId fieldIdx (toInteger (BS.length fBytes)) (toInteger (length items)) (toInteger nextIdx) (toInteger off)

roleThreadIn :: ByteString -> Data -> TxInInfo
roleThreadIn name dat =
  TxInInfo ownRef (TxOut (scriptAddress ownScript) (value threadLovelace [(roles.threadPolicy, tn name, 1)]) (inline dat) Nothing)

roleNextOut :: ByteString -> ByteString -> Data -> TxOut
roleNextOut h name dat =
  TxOut (scriptAddress h) (value threadLovelace [(roles.threadPolicy, tn name, 1)]) (inline dat) Nothing

contEdit :: ByteString -> (Integer -> Integer -> Data) -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
contEdit targetH mk edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress targetH) tx)
   in mk i o

-- 1. step_01.main -------------------------------------------------------------

step01Params :: CurrencySymbol -> [Data]
step01Params thread = [B nextHash, B forcedStepHash, B (symbolBytes thread), B hubHash]

step01Cases :: [Case]
step01Cases =
  let hdr = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      st2 = Constr 0 [B txWithSigners.tfTxId, B txWithSigners.tfWitnessSetHash]
      unwrapCarried (Constr 0 [inner]) = inner
      unwrapCarried x = x
      (txAcc, inclCarried) = acceptedBlockTx cat4 hdr txWithSigners txPhasRoot none st2
      inclArgs = unwrapCarried inclCarried
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdr txWithSigners txPhasRoot none st2
      -- Depth-64 chunked inclusion (4 × 16-level chunk indices via mpf_chunked_verify)
      depth64Indices = List [I 2, I 3, I 4, I 5]
      chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))
      depth64Claim = Constr 0 [Constr 0 [], B txPhasRoot, B txWithSigners.tfTxId, B (blake txWithSigners.tfNormalSource), depth64Indices]
      txChunk64 =
        txChunk
          { redeemers = [(Rewarding chunkCred, depth64Claim)]
          }
      inclChunk64 =
        Constr
          1
          [ Constr
              0
              [ I (inputAt txChunk64)
              , I (outputAtAddr (scriptAddress nextHash) txChunk64)
              , I (refAtIdx txChunk64 hubRef)
              , I (refAtIdx txChunk64 blockRef)
              , B txWithSigners.tfTxId
              , B txWithSigners.tfNormalSource
              , B txPhasRoot
              , depth64Indices
              ]
          ]
      txChunk64BadClaim =
        txChunk64
          { redeemers = [(Rewarding chunkCred, Constr 0 [Constr 0 [], B txPhasRoot, B txWithSigners.tfTxId, B (bytes 32 0xee), depth64Indices])]
          }
      (txBadC, inclBadCarried) = acceptedBlockTx cat4 hdr txBadCode txPhasRoot none (Constr 0 [B txBadCode.tfTxId, B txBadCode.tfWitnessSetHash])
      inclBadC = unwrapCarried inclBadCarried
      name = threadNameFor cat4 hdr
      forcedTx =
        emptyTx
          { inputs = [threadIn name (stepDatum none)]
          , outputs = [nextOut forcedStepHash name (stepDatum (some (I 1)))]
          , signatories = [prover]
          }
      forcedPriorSomeTx = forcedTx {inputs = [threadIn name (stepDatum (some (I 9)))]}
      -- Arm 3: ForcedAcceptedContinue (ForcedTxValid Dir A -> step_02 with [txId, wsHash, 1])
      (fRootValid, fMemValid) = forcedMembership forcedKey (forcedLeaf txWithSigners Nothing)
      hdrFValid = headerDataFor emptyRoot 0 fRootValid 1 10 44 155_381
      nameFValid = threadNameFor cat4 hdrFValid
      st2Forced = Constr 0 [B txWithSigners.tfTxId, B txWithSigners.tfWitnessSetHash, I 1]
      txForcedAcc =
        emptyTx
          { inputs = [threadIn nameFValid (stepDatum none)]
          , outputs = [nextOut nextHash nameFValid (stepDatum (some st2Forced))]
          , signatories = [prover]
          }
      redForcedAcc h m tx = Constr 3 [I (inputAt tx), I 0, h, m]
      (fRootRej, fMemRej) = forcedMembership forcedKey (forcedLeaf txWithSigners (Just (reqSignerReason 0)))
      hdrFRej = headerDataFor emptyRoot 0 fRootRej 1 10 44 155_381
      nameFRej = threadNameFor cat4 hdrFRej
      txForcedRejArm3 =
        emptyTx
          { inputs = [threadIn nameFRej (stepDatum none)]
          , outputs = [nextOut nextHash nameFRej (stepDatum (some st2Forced))]
          , signatories = [prover]
          }
      contRed args = Constr 1 [args]
      forcedRed tx = Constr 2 [I (inputAt tx), I 0]
      step1ContRed edit tx =
        let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
         in Constr
              1
              [ Constr
                  0
                  [ I i
                  , I o
                  , I (refAtIdx tx hubRef)
                  , I (refAtIdx tx blockRef)
                  , B txWithSigners.tfTxId
                  , B txWithSigners.tfNormalSource
                  , B txPhasRoot
                  , List []
                  ]
              ]
      continueSkeleton =
        continueCases "continue" (step01Params threadCs) threadCs name txAcc step1ContRed
   in [ spend (step01Params threadCs) "Continue: legacy bare NativeTxInclusionArgs -> step_02 State" Accept txAcc (contRed inclArgs)
      , spend (step01Params threadCs) "Continue: RedeemerCarriedInclusion carriage -> step_02 State" Accept txAcc (contRed inclCarried)
      , spend (step01Params threadCs) "Continue: PublishedChunkInclusion carriage -> step_02 State" Accept txChunk (contRed inclChunk)
      , spend (step01Params threadCs) "Continue: depth-64 PublishedChunkInclusion (4 chunks) -> step_02 State" Accept txChunk64 (contRed inclChunk64)
      , spend (step01Params threadCs) "Continue: depth-64 PublishedChunkInclusion mismatched claim refused" Reject txChunk64BadClaim (contRed inclChunk64)
      , spend (step01Params threadCs) "Continue: validity_code 1 refused" Reject txBadC (contRed inclBadC)
      , spend (step01Params threadCs) "Continue: wrong witness_set_hash refused" Reject txAcc {outputs = [nextOut nextHash name (stepDatum (some (Constr 0 [B txWithSigners.tfTxId, B (bytes 32 0xff)])))]} (contRed inclArgs)
      , spend (step01Params threadCs) "ForcedDispatch: None -> marker 1 at forced_step" Accept forcedTx (forcedRed forcedTx)
      , spend (step01Params threadCs) "ForcedDispatch: prior Some state refused" Reject forcedPriorSomeTx (forcedRed forcedPriorSomeTx)
      , spend (step01Params threadCs) "ForcedDispatch: wrong marker (2) refused" Reject forcedTx {outputs = [nextOut forcedStepHash name (stepDatum (some (I 2)))]} (forcedRed forcedTx)
      , spend (step01Params threadCs) "ForcedDispatch: wrong target script refused" Reject forcedTx {outputs = [nextOut nextHash name (stepDatum (some (I 1)))]} (forcedRed forcedTx)
      , spend (step01Params threadCs) "ForcedAcceptedContinue: ForcedTxValid -> step_02 State with srcKind=1" Accept txForcedAcc (redForcedAcc hdrFValid fMemValid txForcedAcc)
      , spend (step01Params threadCs) "ForcedAcceptedContinue: ForcedTxInvalid refused" Reject txForcedRejArm3 (redForcedAcc hdrFRej fMemRej txForcedRejArm3)
      , spend (step01Params threadCs) "ForcedAcceptedContinue: non-None prior state refused" Reject txForcedAcc {inputs = [threadIn nameFValid (stepDatum (some (I 0)))]} (redForcedAcc hdrFValid fMemValid txForcedAcc)
      , spend (step01Params threadCs) "ForcedAcceptedContinue: 2-field normal output state (missing srcKind=1) refused" Reject txForcedAcc {outputs = [nextOut nextHash nameFValid (stepDatum (some st2))]} (redForcedAcc hdrFValid fMemValid txForcedAcc)
      , spend (step01Params threadCs) "ForcedAcceptedContinue: wrong target script (forcedStepHash) refused" Reject txForcedAcc {outputs = [nextOut forcedStepHash nameFValid (stepDatum (some st2Forced))]} (redForcedAcc hdrFValid fMemValid txForcedAcc)
      ]
        <> cancelCases step01Params name none
        <> continueSkeleton

-- 2. step_02.main (direct Plutarch: routes directly to step_04) ---------------

step02Params :: CurrencySymbol -> [Data]
step02Params thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x51
      inStFor tf = Constr 0 [B tf.tfTxId, B tf.tfWitnessSetHash]
      inStKindFor tf k = Constr 0 [B tf.tfTxId, B tf.tfWitnessSetHash, I k]
      outStFor tf h cp = Constr 0 [B h, B tf.tfTxId, B tf.tfWitnessSetHash, B cp]
      outStForcedFor tf h cp = Constr 0 [B h, B tf.tfTxId, B tf.tfWitnessSetHash, B cp, I 1]
      inSt = inStFor txWithSigners
      opInlFor tf = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 4))
      opForcedFor tf = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 4))
      opInl = opInlFor txWithSigners
      opForced = opForcedFor txWithSigners
      opRaw = bodyOpening txWithSigners.tfCompactNormal (rawC 0)
      rawRefIn = rawIn 0 (B (txWithSigners.tfFields !! 4))
      mkTxWith inS refs outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , referenceInputs = refs
          , outputs = [nextOut nextHash name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkTx tf = mkTxWith (inStFor tf)
      mkRed op idx tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, op, I idx]]
      tx0 = mkTx txWithSigners [] (outStFor txWithSigners missingVkeyHash "")
      tx1 = mkTx txWithSigners [] (outStFor txWithSigners otherVkeyHash "")
      txRaw = mkTx txWithSigners [rawRefIn] (outStFor txWithSigners missingVkeyHash "")
      txUnrev = mkTx txUnrevealable [] (outStFor txUnrevealable unrevealableHash "")
      txForced0 = mkTxWith (inStKindFor txWithSigners 1) [] (outStForcedFor txWithSigners missingVkeyHash "")
      txForcedDropKind = mkTxWith (inStKindFor txWithSigners 1) [] (outStFor txWithSigners missingVkeyHash "")
      txNormKind0 = mkTxWith (inStKindFor txWithSigners 0) [] (outStFor txWithSigners missingVkeyHash "")
      txBadKind2 = mkTxWith (inStKindFor txWithSigners 2) [] (outStForcedFor txWithSigners missingVkeyHash "")
   in [ spend (step02Params threadCs) "select signer 0 (inline) -> step_04 datum with empty checkpoint" Accept tx0 (mkRed opInl 0 tx0)
      , spend (step02Params threadCs) "select signer 1 (inline) -> step_04 datum" Accept tx1 (mkRed opInl 1 tx1)
      , spend (step02Params threadCs) "select signer 0 (tier-2 RawUtxo) -> step_04 datum" Accept txRaw (mkRed opRaw 0 txRaw)
      , spend (step02Params threadCs) "unrevealable random 28-byte hash (0xde..de) -> step_04 datum" Accept txUnrev (mkRed (opInlFor txUnrevealable) 0 txUnrev)
      , spend (step02Params threadCs) "ForcedAccepted (srcKind=1): select signer 0 -> 5-field step_04 datum" Accept txForced0 (mkRed opForced 0 txForced0)
      , spend (step02Params threadCs) "ForcedAccepted (srcKind=1): normal compact opening refused" Reject txForced0 (mkRed opInl 0 txForced0)
      , spend (step02Params threadCs) "ForcedAccepted (srcKind=1): 4-field output datum dropping srcKind refused" Reject txForcedDropKind (mkRed opForced 0 txForcedDropKind)
      , spend (step02Params threadCs) "Normal (explicit 3-field srcKind=0): select signer 0 -> 4-field step_04 datum" Accept txNormKind0 (mkRed opInl 0 txNormKind0)
      , spend (step02Params threadCs) "invalid srcKind=2 refused" Reject txBadKind2 (mkRed opForced 0 txBadKind2)
      , spend (step02Params threadCs) "out-of-range signer index refused" Reject tx0 (mkRed opInl 2 tx0)
      , spend (step02Params threadCs) "negative signer index refused" Reject tx0 (mkRed opInl (-1) tx0)
      , spend (step02Params threadCs) "wrong output signer hash refused" Reject (mkTx txWithSigners [] (outStFor txWithSigners otherVkeyHash "")) (mkRed opInl 0 tx0)
      , spend (step02Params threadCs) "non-empty initial checkpoint hash refused" Reject (mkTx txWithSigners [] (outStFor txWithSigners missingVkeyHash "\x01")) (mkRed opInl 0 tx0)
      , spend (step02Params threadCs) "legacy 3-field step_03 datum refused" Reject (mkTx txWithSigners [] (Constr 0 [B missingVkeyHash, B txWithSigners.tfTxId, B txWithSigners.tfWitnessSetHash])) (mkRed opInl 0 tx0)
      , spend (step02Params threadCs) "ShapeOnly: extra trailing field on step_02 Args" (ShapeOnly "only four fields read (D1)") tx0 (Constr 1 [Constr 0 [I (inputAt tx0), I 0, opInl, I 0, I 99]])
      ]
        <> cancelCases step02Params name (some inSt)
        <> continueCases "step_02" (step02Params threadCs) threadCs name tx0 (contEdit nextHash (\i o -> Constr 1 [Constr 0 [I i, I o, opInl, I 0]]))

-- 3. step_04.main (direct Plutarch: hash + Ed25519 scan over field 7) ---------

step04Params :: Roles -> [Data]
step04Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy), B fpPolicy]

step04Cases :: [Case]
step04Cases =
  let name = BS.pack cat4 <> hash28 0x53
      params = step04Params roles
      st4 tf missingH cpH = Constr 0 [B missingH, B tf.tfTxId, B tf.tfWitnessSetHash, B cpH]
      st4Forced tf missingH cpH = Constr 0 [B missingH, B tf.tfTxId, B tf.tfWitnessSetHash, B cpH, I 1]
      op7 tf = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC (tf.tfFields !! 7))
      op7Forced tf = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (inlineC (tf.tfFields !! 7))
      finRed op cpOpt tx = Constr 1 [Constr 1 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), op, cpOpt]]
      scanRed op cpOpt tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, op, cpOpt]]
      -- Direct finalize on 0 witnesses (empty field 7)
      finEmpty = finalizeBaseTx name (some (st4 txEmptyWits unrevealableHash "")) []
      -- Direct finalize on 2 absent witnesses (missingVkeyHash absent)
      finBase = finalizeBaseTx name (some (st4 txWithSigners missingVkeyHash "")) []
      -- Direct finalize on unrevealable 0xde..de hash across 2 witnesses
      finUnrev = finalizeBaseTx name (some (st4 txUnrevealable unrevealableHash "")) []
      -- Decoy witness matching validVkeyHash with forged Ed25519 signature -> CONVICTED (Accept)!
      finDecoy = finalizeBaseTx name (some (st4 txDecoy validVkeyHash "")) []
      -- Genuine valid Ed25519 witness matching validVkeyHash over baseTxIdExpected -> REFUSED (Reject)!
      finValidPresent = finalizeBaseTx name (some (st4 txValidBase validVkeyHash "")) []
      -- Decoy witness (idx 0) followed by valid Ed25519 witness (idx 1) -> REFUSED (Reject)!
      finDecoyThenValid = finalizeBaseTx name (some (st4 txDecoyAndValid validVkeyHash "")) []
      -- Malformed 101-byte witness CBOR framing -> REFUSED (Reject)!
      finBadFrame1 = finalizeBaseTx name (some (st4 txBadFrame1 unrevealableHash "")) []
      finBadFrame2 = finalizeBaseTx name (some (st4 txBadFrame2 unrevealableHash "")) []
      -- Multi-batch 35 witnesses: Scan (0..32) -> loops to ownScript, then Finalize (32..35)!
      cp32 = walkCpFor tx35Wits 7 (fromInteger witnessScanBatchSize)
      cp32H = walkDigest cp32
      scanTx =
        emptyTx
          { inputs = [roleThreadIn name (stepDatum (some (st4 tx35Wits missingVkeyHash "")))]
          , outputs = [roleNextOut ownScript name (stepDatum (some (st4 tx35Wits missingVkeyHash cp32H)))]
          , signatories = [prover]
          }
      finResumeTx = finalizeBaseTx name (some (st4 tx35Wits missingVkeyHash cp32H)) []
      finBadCpHashTx = finalizeBaseTx name (some (st4 tx35Wits missingVkeyHash (bytes 32 0xaa))) []
      -- Multi-batch 35 witnesses with valid signature at index 34 (in batch 2):
      -- Batch 1 Scan accepts, Batch 2 Finalize refuses!
      cp32Valid34 = walkCpFor tx35WithValidAt34 7 (fromInteger witnessScanBatchSize)
      cp32Valid34H = walkDigest cp32Valid34
      scan35Valid34Tx =
        emptyTx
          { inputs = [roleThreadIn name (stepDatum (some (st4 tx35WithValidAt34 validVkeyHash "")))]
          , outputs = [roleNextOut ownScript name (stepDatum (some (st4 tx35WithValidAt34 validVkeyHash cp32Valid34H)))]
          , signatories = [prover]
          }
      fin35Valid34Tx = finalizeBaseTx name (some (st4 tx35WithValidAt34 validVkeyHash cp32Valid34H)) []
      -- Scan on <= 32 witnesses (txWithSigners has 2) refused!
      cp2 = walkCpFor txWithSigners 7 2
      badScanSmallTx =
        emptyTx
          { inputs = [roleThreadIn name (stepDatum (some (st4 txWithSigners missingVkeyHash "")))]
          , outputs = [roleNextOut ownScript name (stepDatum (some (st4 txWithSigners missingVkeyHash (walkDigest cp2))))]
          , signatories = [prover]
          }
      -- Finalize on > 32 remaining refused!
      badFinBigTx = finalizeBaseTx name (some (st4 tx35Wits missingVkeyHash "")) []
      -- Worst-case 32 forged-signature decoys matching validVkeyHash (32 Ed25519 checks in 1 tx)
      fin32Decoys = finalizeBaseTx name (some (st4 tx32Decoys validVkeyHash "")) []
      -- ForcedAccepted (Direction A, srcKind = 1) cases
      finForcedAbsent = finalizeBaseTx name (some (st4Forced txWithSigners missingVkeyHash "")) []
      finForcedValidPresent = finalizeBaseTx name (some (st4Forced txValidBase validVkeyHash "")) []
      scanForcedTx =
        emptyTx
          { inputs = [roleThreadIn name (stepDatum (some (st4Forced tx35Wits missingVkeyHash "")))]
          , outputs = [roleNextOut ownScript name (stepDatum (some (st4Forced tx35Wits missingVkeyHash cp32H)))]
          , signatories = [prover]
          }
      scanForcedDropKindTx =
        emptyTx
          { inputs = [roleThreadIn name (stepDatum (some (st4Forced tx35Wits missingVkeyHash "")))]
          , outputs = [roleNextOut ownScript name (stepDatum (some (st4 tx35Wits missingVkeyHash cp32H)))]
          , signatories = [prover]
          }
      finForcedResumeTx = finalizeBaseTx name (some (st4Forced tx35Wits missingVkeyHash cp32H)) []
   in [ spend params "Finalize: 0 witnesses (empty address_witnesses)" Accept finEmpty (finRed (op7 txEmptyWits) none finEmpty)
      , spend params "Finalize: 2 witnesses, missing signer hash absent" Accept finBase (finRed (op7 txWithSigners) none finBase)
      , spend params "Finalize: unrevealable 0xde..de hash across 2 witnesses" Accept finUnrev (finRed (op7 txUnrevealable) none finUnrev)
      , spend params "Finalize: decoy witness matching hash with invalid Ed25519 signature convicted" Accept finDecoy (finRed (op7 txDecoy) none finDecoy)
      , spend params "Finalize: 32 forged-signature decoys matching hash convicted (32 Ed25519 checks)" Accept fin32Decoys (finRed (op7 tx32Decoys) none fin32Decoys)
      , spend params "Finalize: valid Ed25519 witness matching hash over baseTxIdExpected refused" Reject finValidPresent (finRed (op7 txValidBase) none finValidPresent)
      , spend params "Finalize: decoy witness followed by valid Ed25519 witness refused" Reject finDecoyThenValid (finRed (op7 txDecoyAndValid) none finDecoyThenValid)
      , spend params "Finalize: malformed witness prefix (0x83) refused" Reject finBadFrame1 (finRed (op7 txBadFrame1) none finBadFrame1)
      , spend params "Finalize: malformed signature header (0x58 0x41) refused" Reject finBadFrame2 (finRed (op7 txBadFrame2) none finBadFrame2)
      , spend params "Scan: 35 witnesses -> first 32 batch loops to ownScript" Accept scanTx (scanRed (op7 tx35Wits) none scanTx)
      , spend params "Finalize: resume 35-witness walk at 32 -> 35" Accept finResumeTx (finRed (op7 tx35Wits) (some (B cp32)) finResumeTx)
      , spend params "Scan: 35 witnesses with valid sig at idx 34 -> batch 1 loops to ownScript" Accept scan35Valid34Tx (scanRed (op7 tx35WithValidAt34) none scan35Valid34Tx)
      , spend params "Finalize: 35 witnesses catches valid sig at idx 34 in batch 2 and refuses" Reject fin35Valid34Tx (finRed (op7 tx35WithValidAt34) (some (B cp32Valid34)) fin35Valid34Tx)
      , spend params "Finalize: wrong checkpoint hash refused" Reject finBadCpHashTx (finRed (op7 tx35Wits) (some (B cp32)) finBadCpHashTx)
      , spend params "Scan: remaining <= 32 refused" Reject badScanSmallTx (scanRed (op7 txWithSigners) none badScanSmallTx)
      , spend params "Finalize: remaining > 32 refused" Reject badFinBigTx (finRed (op7 tx35Wits) none badFinBigTx)
      , spend params "Finalize: Some checkpoint supplied on empty cpHash refused" Reject finBase (finRed (op7 txWithSigners) (some (B cp32)) finBase)
      , spend params "Finalize: None checkpoint supplied on non-empty cpHash refused" Reject finResumeTx (finRed (op7 tx35Wits) none finResumeTx)
      , spend params "Finalize (ForcedAccepted srcKind=1): missing signer hash absent convicts" Accept finForcedAbsent (finRed (op7Forced txWithSigners) none finForcedAbsent)
      , spend params "Finalize (ForcedAccepted srcKind=1): normal compact opening refused" Reject finForcedAbsent (finRed (op7 txWithSigners) none finForcedAbsent)
      , spend params "Finalize (ForcedAccepted srcKind=1): valid Ed25519 witness refused" Reject finForcedValidPresent (finRed (op7Forced txValidBase) none finForcedValidPresent)
      , spend params "Scan (ForcedAccepted srcKind=1): 35 witnesses batch 1 preserves 5-field forced state" Accept scanForcedTx (scanRed (op7Forced tx35Wits) none scanForcedTx)
      , spend params "Scan (ForcedAccepted srcKind=1): dropping srcKind=1 on self-loop refused" Reject scanForcedDropKindTx (scanRed (op7Forced tx35Wits) none scanForcedDropKindTx)
      , spend params "Finalize (ForcedAccepted srcKind=1): resume 35-witness walk at 32 -> 35 convicts" Accept finForcedResumeTx (finRed (op7Forced tx35Wits) (some (B cp32)) finForcedResumeTx)
      ]
        <> finalizeChecks params name (some (st4 txWithSigners missingVkeyHash "")) [] (\i o p -> Constr 1 [Constr 1 [I i, I o, I p, op7 txWithSigners, none]])
        <> cancelCases (\t -> step04Params roles {threadPolicy = t}) name (some (st4 txWithSigners missingVkeyHash ""))

-- 5. forced_step.main ---------------------------------------------------------

forcedStepParams :: CurrencySymbol -> [Data]
forcedStepParams thread = [B forcedSignerHash, B (symbolBytes thread)]

forcedStepCases :: [Case]
forcedStepCases =
  let (fRootOk, fMemOk) = forcedMembership forcedKey (forcedLeaf txWithSigners (Just (reqSignerReason 0)))
      (fRootWrongR, fMemWrongR) = forcedMembership forcedKey (forcedLeaf txWithSigners (Just (Constr 5 [])))
      (fRootValid, fMemValid) = forcedMembership forcedKey (forcedLeaf txWithSigners Nothing)
      hdrOk = headerDataFor emptyRoot 0 fRootOk 1 10 44 155_381
      hdrWrongR = headerDataFor emptyRoot 0 fRootWrongR 1 10 44 155_381
      hdrValid = headerDataFor emptyRoot 0 fRootValid 1 10 44 155_381
      nameOk = threadNameFor cat4 hdrOk
      outSt = Constr 0 [B txWithSigners.tfTxId, B txWithSigners.tfWitnessSetHash, B forcedKeyBytes, I 0]
      mkTx hdr mem inMarker =
        let n = threadNameFor cat4 hdr
         in ( emptyTx
                { inputs = [threadIn n (stepDatum inMarker)]
                , outputs = [nextOut forcedSignerHash n (stepDatum (some outSt))]
                , signatories = [prover]
                }
            , \tx -> Constr 1 [Constr 0 [I (inputAt tx), I 0, hdr, mem]]
            )
      (txOk, redOk) = mkTx hdrOk fMemOk (some (I 1))
      (txBadMark, redBadMark) = mkTx hdrOk fMemOk (some (I 2))
      (txWrongR, redWrongR) = mkTx hdrWrongR fMemWrongR (some (I 1))
      (txValid, redValid) = mkTx hdrValid fMemValid (some (I 1))
   in [ spend (forcedStepParams threadCs) "valid forced RequiredSignerUnsigned(0) -> forced_signer" Accept txOk (redOk txOk)
      , spend (forcedStepParams threadCs) "wrong marker (2) refused" Reject txBadMark (redBadMark txBadMark)
      , spend (forcedStepParams threadCs) "wrong rejection reason refused" Reject txWrongR (redWrongR txWrongR)
      , spend (forcedStepParams threadCs) "ForcedTxValid leaf refused" Reject txValid (redValid txValid)
      ]
        <> cancelCases forcedStepParams nameOk (some (I 1))
        <> continueCases "forced_step" (forcedStepParams threadCs) threadCs nameOk txOk (contEdit forcedSignerHash (\i o -> Constr 1 [Constr 0 [I i, I o, hdrOk, fMemOk]]))

-- 6. forced_signer.main -------------------------------------------------------

forcedSignerParams :: CurrencySymbol -> [Data]
forcedSignerParams thread = [B forcedWitnessHash, B (symbolBytes thread), B fpPolicy]

forcedSignerCases :: [Case]
forcedSignerCases =
  let name = BS.pack cat4 <> hash28 0x54
      inSt idx = Constr 0 [B txWithSigners.tfTxId, B txWithSigners.tfWitnessSetHash, B forcedKeyBytes, I idx]
      outSt idx mHash = Constr 0 [B txWithSigners.tfTxId, B txWithSigners.tfWitnessSetHash, B forcedKeyBytes, I idx, mHash]
      opForc = bodyOpening txWithSigners.tfCompactForced (inlineC (txWithSigners.tfFields !! 4))
      mkTx idx mHash =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (inSt idx)))]
          , outputs = [nextOut forcedWitnessHash name (stepDatum (some (outSt idx mHash)))]
          , signatories = [prover]
          }
      mkRed op tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, op]]
      tx0 = mkTx 0 (some (B missingVkeyHash))
      txOob = mkTx 2 none
      txNeg = mkTx (-1) none
   in [ spend (forcedSignerParams threadCs) "in-range signer_index 0 -> Some(hash)" Accept tx0 (mkRed opForc tx0)
      , spend (forcedSignerParams threadCs) "out-of-range signer_index 2 -> None" Accept txOob (mkRed opForc txOob)
      , spend (forcedSignerParams threadCs) "negative signer_index -1 -> None" Accept txNeg (mkRed opForc txNeg)
      , spend (forcedSignerParams threadCs) "in-range signer_index 0 with None refused" Reject (mkTx 0 none) (mkRed opForc tx0)
      , spend (forcedSignerParams threadCs) "normal compact on forced anchor refused" Reject tx0 (mkRed (bodyOpening txWithSigners.tfCompactNormal (inlineC (txWithSigners.tfFields !! 4))) tx0)
      ]
        <> cancelCases forcedSignerParams name (some (inSt 0))
        <> continueCases "forced_signer" (forcedSignerParams threadCs) threadCs name tx0 (contEdit forcedWitnessHash (\i o -> Constr 1 [Constr 0 [I i, I o, opForc]]))

-- 7. forced_witness.main ------------------------------------------------------

-- Note: forced_witness puts computation_thread_token_policy_id FIRST!
forcedWitnessParams :: Roles -> [Data]
forcedWitnessParams r = [B (symbolBytes r.threadPolicy), B (symbolBytes r.proofPolicy), toData r.proofAddress, B fpPolicy]

forcedWitnessCases :: [Case]
forcedWitnessCases =
  let name = BS.pack cat4 <> hash28 0x55
      params = forcedWitnessParams roles
      stW tf idx mHash = Constr 0 [B tf.tfTxId, B tf.tfWitnessSetHash, B forcedKeyBytes, I idx, mHash]
      opForc tf = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (inlineC (tf.tfFields !! 7))
      mkRed opOpt wIdx tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), opOpt, I wIdx]]
      -- Impossible coordinate (None)
      txNone = finalizeBaseTx name (some (stW txValidBase 5 none)) []
      -- Valid signature (Some validVkeyHash, witness 0 has validVkey + validSig over baseTxIdExpected!)
      txSomeOk = finalizeBaseTx name (some (stW txValidBase 0 (some (B validVkeyHash)))) []
      -- Wrong signer hash (Some otherVkeyHash)
      txWrongHash = finalizeBaseTx name (some (stW txValidBase 0 (some (B otherVkeyHash)))) []
      -- Forged signature (txWithSigners has different txId than baseTxIdExpected so validSig fails Ed25519!)
      txBadSig = finalizeBaseTx name (some (stW txWithSigners 0 (some (B validVkeyHash)))) []
   in [ spend params "None (impossible coordinate) finalizes" Accept txNone (mkRed none 0 txNone)
      , spend params "None with witness_index /= 0 refused" Reject txNone (mkRed none 1 txNone)
      , spend params "None with Some opening refused" Reject txNone (mkRed (some (opForc txValidBase)) 0 txNone)
      , spend params "Some(validVkeyHash) with valid Ed25519 witness 0 finalizes" Accept txSomeOk (mkRed (some (opForc txValidBase)) 0 txSomeOk)
      , spend params "Some(validVkeyHash) with None opening refused" Reject txSomeOk (mkRed none 0 txSomeOk)
      , spend params "Some(otherVkeyHash) mismatched vkey hash refused" Reject txWrongHash (mkRed (some (opForc txValidBase)) 0 txWrongHash)
      , spend params "Some(validVkeyHash) invalid Ed25519 signature refused" Reject txBadSig (mkRed (some (opForc txWithSigners)) 0 txBadSig)
      ]
        <> finalizeChecks params name (some (stW txValidBase 0 (some (B validVkeyHash)))) [] (\i o p -> Constr 1 [Constr 0 [I i, I o, I p, some (opForc txValidBase), I 0]])
        <> cancelCases (\t -> forcedWitnessParams roles {threadPolicy = t}) name (some (stW txValidBase 0 (some (B validVkeyHash))))

-- Direct Plutarch evaluator for upgraded ABI steps (step_02, step_04) ---------

plutarchPort :: Text -> [Case] -> TestTree
plutarchPort title cases =
  testGroup (Text.unpack title) $
    testCase "script decodes as Plutus V3 at protocol version 11" decodes
      : fmap one cases
  where
    ported = case Map.lookup title preprodScripts of
      Just s -> s
      Nothing -> error $ "no ported script is titled " <> Text.unpack title
    decodes =
      case deserialiseScript (MajorProtocolVersion 11) (serialiseScript ported) of
        Left err -> assertFailure ("the Plutarch script does not decode: " <> show err)
        Right _ -> pure ()
    one c = testCase c.name $ do
      _ <- evaluate (length (show (c.params, toData c.scriptContext)))
      let accepted = case evaluated ported (c.params <> [toData c.scriptContext]) of
            (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), _) -> True
            _ -> False
          wantAccept = case c.expect of
            Accept -> True
            Reject -> False
            ShapeOnly _ -> True
            ProvenRedundant _ -> True
            AikenDefect _ -> False
      assertBool
        ("the Plutarch script " <> (if accepted then "accepted" else "rejected") <> ", expected " <> (if wantAccept then "Accept" else "Reject"))
        (accepted == wantAccept)

step04WorstCaseBudgetTest :: TestTree
step04WorstCaseBudgetTest =
  testCase "step_04 Finalize: 32 forged-signature decoys (32 Ed25519 checks) [within L1 10B CPU / 14M MEM]" $ do
    let title = "fraud_proofs/missing_signature/step_04.main.spend"
        ported = case Map.lookup title preprodScripts of
          Just s -> s
          Nothing -> error $ "no ported script is titled " <> Text.unpack title
        name = BS.pack cat4 <> hash28 0x53
        st = Constr 0 [B validVkeyHash, B tx32Decoys.tfTxId, B tx32Decoys.tfWitnessSetHash, B ""]
        op7 = witnessOpening tx32Decoys.tfCompactNormal tx32Decoys.tfWitnessSetData (inlineC (tx32Decoys.tfFields !! 7))
        tx = finalizeBaseTx name (some st) []
        red = Constr 1 [Constr 1 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), op7, none]]
        ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
    _ <- evaluate (length (show (step04Params roles, toData ctx)))
    case evaluated ported (step04Params roles <> [toData ctx]) of
      (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), ExBudget cpu mem) -> do
        assertBool ("CPU " <> show (units cpu) <> " exceeds L1 10B cap") (units cpu < 10_000_000_000)
        assertBool ("MEM " <> show (units mem) <> " exceeds L1 14M cap") (units mem < 14_000_000)
      _ -> assertFailure "expected missing_signature/step_04 to accept 32 forged-signature decoys"

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "missing_signature (P044)"
    [ diff "fraud_proofs/missing_signature/step_01.main" step01Cases (purposeCases (step01Params threadCs))
    , direct "fraud_proofs/missing_signature/step_02.main" step02Cases (purposeCases (step02Params threadCs))
    , direct "fraud_proofs/missing_signature/step_04.main" step04Cases (purposeCases (step04Params roles))
    , step04WorstCaseBudgetTest
    , diff "fraud_proofs/missing_signature/forced_step.main" forcedStepCases (purposeCases (forcedStepParams threadCs))
    , diff "fraud_proofs/missing_signature/forced_signer.main" forcedSignerCases (purposeCases (forcedSignerParams threadCs))
    , diff "fraud_proofs/missing_signature/forced_witness.main" forcedWitnessCases (purposeCases (forcedWitnessParams roles))
    ]
  where
    diff title spCases elCases =
      testGroup
        (show title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") elCases
        ]
    direct title spCases elCases =
      testGroup
        (show title)
        [ plutarchPort (title <> ".spend") spCases
        , plutarchPort (title <> ".else") elCases
        ]
