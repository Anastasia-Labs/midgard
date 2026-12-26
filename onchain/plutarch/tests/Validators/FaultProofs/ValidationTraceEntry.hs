{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P083 + P084 (4 validation-trace entry
validators, `.spend` + `.else`):

* @fraud_proofs/validation_trace/compact_binding_v1.main@
* @fraud_proofs/validation_trace/compact_binding_semantic_v1.main@
* @fraud_proofs/validation_trace/static_ledger_rules_v1.main@
* @fraud_proofs/validation_trace/static_ledger_rules_semantic_v1.main@
-}
module Validators.FaultProofs.ValidationTraceEntry (tests) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationMachine.Shared (
  consensusProfileV1Id,
  emptyResolutionScheduleHash,
  reasonFeeBelowMinimum,
  reasonNetworkIdMismatch,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  machineVersion,
  noRejectionCodeHash,
  phaseCompactBinding,
  phaseInputSets,
  phaseStaticLedgerRules,
  phaseTerminal,
  sourceKindForced,
  sourceKindNormal,
  verdictAccepted,
  verdictPending,
  verdictRejected,
 )
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..), adaValue, emptyTx, mintingContext, rewardingContext, spendingContext, value)

-- Primitives & CBOR models ----------------------------------------------------

blake2b256 :: ByteString -> ByteString
blake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialiseDataBS :: Data -> ByteString
serialiseDataBS = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

cborInt :: Integer -> ByteString
cborInt = serialiseDataBS . I

be :: Int -> Integer -> ByteString
be w n = BS.pack [fromInteger ((n `shiftR` (8 * i)) `mod` 256) | i <- [w - 1, w - 2 .. 0]]

defBytes :: ByteString -> ByteString
defBytes bs
  | n < 24 = BS.cons (fromIntegral (0x40 + n)) bs
  | n <= 0xff = BS.pack [0x58, fromIntegral n] <> bs
  | n <= 0xffff = BS.cons 0x59 (be 2 (toInteger n)) <> bs
  | otherwise = BS.cons 0x5a (be 4 (toInteger n)) <> bs
  where
    n = BS.length bs

h28 :: Word8 -> ByteString
h28 = BS.replicate 28

h32 :: Word8 -> ByteString
h32 = BS.replicate 32

-- Machine-state & witness models ----------------------------------------------

data StateSpec = StateSpec
  { stEventKeyHash :: ByteString
  , stTxId :: ByteString
  , stTxComm :: ByteString
  , stCtxHash :: ByteString
  , stSourceKind :: Integer
  , stPriorRoot :: ByteString
  , stPhase :: Integer
  , stPc :: Integer
  , stWorkRoot :: ByteString
  , stVerdict :: Integer
  , stRejHash :: ByteString
  }

stateD :: StateSpec -> Data
stateD s =
  Constr
    0
    [ I machineVersion
    , B s.stEventKeyHash
    , B s.stTxId
    , B s.stTxComm
    , B s.stCtxHash
    , Constr s.stSourceKind []
    , B s.stPriorRoot
    , Constr s.stPhase []
    , I s.stPc
    , B s.stWorkRoot
    , I 0
    , I 0
    , Constr s.stVerdict []
    , B s.stRejHash
    ]

hashState :: StateSpec -> ByteString
hashState s =
  blake2b256 $
    "MidgardValidationMachineStateV1\x8e"
      <> cborInt machineVersion
      <> defBytes s.stEventKeyHash
      <> defBytes s.stTxId
      <> defBytes s.stTxComm
      <> defBytes s.stCtxHash
      <> cborInt s.stSourceKind
      <> defBytes s.stPriorRoot
      <> cborInt s.stPhase
      <> cborInt s.stPc
      <> defBytes s.stWorkRoot
      <> "\x00\x00"
      <> cborInt s.stVerdict
      <> defBytes s.stRejHash

hashWorkWitness :: Integer -> Integer -> ByteString -> ByteString
hashWorkWitness phaseTag pc wCbor =
  blake2b256 ("MidgardValidationWorkWitnessV1\x83" <> cborInt phaseTag <> cborInt pc <> serialiseDataBS (B wCbor))

hashValidationContext :: ByteString -> ByteString
hashValidationContext ctx = blake2b256 ("MidgardValidationContextV1" <> ctx)

hashRejectionCode :: Data -> ByteString
hashRejectionCode reason = blake2b256 ("MidgardValidationRejectCodeV1" <> serialiseDataBS reason)

hashOneStepEvidence :: Data -> Data -> ByteString
hashOneStepEvidence trans aux =
  blake2b256 ("MidgardValidationOneStepEvidenceV1" <> serialiseDataBS (List [trans, aux]))

encodeTerminalRejection :: Data -> ByteString -> ByteString
encodeTerminalRejection reason priorRoot =
  "\x84\x02" <> serialiseDataBS reason <> defBytes priorRoot <> "\x41\x80"

encodeCompactBindingW :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
encodeCompactBindingW txId comm c w l ctx =
  "\x86" <> defBytes txId <> defBytes comm <> defBytes c <> defBytes w <> defBytes l <> defBytes ctx

encodeStaticRulesW :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString
encodeStaticRulesW c w l ctx =
  "\x84" <> defBytes c <> defBytes w <> defBytes l <> defBytes ctx

encodeInputSetsW :: ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> ByteString
encodeInputSetsW c w l ctx spendCnt refCnt =
  "\x8d"
    <> defBytes c
    <> defBytes w
    <> defBytes l
    <> defBytes ctx
    <> cborInt spendCnt
    <> cborInt refCnt
    <> "\x00\x00\x40\x20\x20\x40\x58\x20"
    <> emptyResolutionScheduleHash

-- Compact transaction builder (exact §3 / §5.1 / §8.8 encoding) ---------------

data CompactTxFixture = CompactTxFixture
  { fxIsForced :: Bool
  , fxTxId :: ByteString
  , fxCommitment :: ByteString
  , fxCompact :: ByteString
  , fxWitnessSet :: ByteString
  , fxLengths :: ByteString
  , fxCanonicalSize :: Integer
  , fxSpendEmpty :: Bool
  , fxRefEmpty :: Bool
  }

defBytesEncodedSize :: Integer -> Integer
defBytesEncodedSize n
  | n < 24 = n + 1
  | n <= 255 = n + 2
  | n <= 65_535 = n + 3
  | otherwise = n + 5

buildTxFixture :: Bool -> ByteString -> ByteString -> Integer -> Integer -> CompactTxFixture
buildTxFixture isForced spendHash refHash fee netId =
  let outputsHash = emptyFieldCommitment
      obsHash = emptyFieldCommitment
      sigHash = emptyFieldCommitment
      mintHash = emptyFieldCommitment
      siHash = h32 0x01
      auxHash = h32 0x01
      wsCbor = "\x83" <> defBytes emptyFieldCommitment <> defBytes emptyFieldCommitment <> defBytes emptyFieldCommitment
      wsHash = blake2b256 wsCbor
      netCbor = if netId == 255 then "\x18\xff" else cborInt netId
      bodyCbor =
        "\x8c"
          <> defBytes spendHash
          <> defBytes refHash
          <> defBytes outputsHash
          <> cborInt fee
          <> "\x20\x20"
          <> defBytes obsHash
          <> defBytes sigHash
          <> defBytes mintHash
          <> defBytes siHash
          <> defBytes auxHash
          <> netCbor
      compactCbor =
        if isForced
          then "\x83\x01" <> bodyCbor <> defBytes wsHash
          else "\x84\x01" <> bodyCbor <> defBytes wsHash <> "\x00"
      txId = blake2b256 ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
      lens :: [Integer]
      lens = [if spendHash == emptyFieldCommitment then 1 else 41, if refHash == emptyFieldCommitment then 1 else 41, 1, 1, 1, 1, 1, 1, 1]
      lengthsCbor = "\x89" <> mconcat (cborInt <$> lens)
      domain = if isForced then "MidgardForcedTxProofSourceV1" else "MidgardNativeTxProofSourceV1"
      comm = blake2b256 (domain <> "\x01\x83" <> defBytes compactCbor <> defBytes wsCbor <> defBytes lengthsCbor)
      canonicalSize =
        73
          + sum (defBytesEncodedSize <$> lens)
          + toInteger (BS.length (cborInt fee))
          + 2 -- two -1 bounds (1 byte each)
          + toInteger (BS.length netCbor)
   in CompactTxFixture
        { fxIsForced = isForced
        , fxTxId = txId
        , fxCommitment = comm
        , fxCompact = compactCbor
        , fxWitnessSet = wsCbor
        , fxLengths = lengthsCbor
        , fxCanonicalSize = canonicalSize
        , fxSpendEmpty = spendHash == emptyFieldCommitment
        , fxRefEmpty = refHash == emptyFieldCommitment
        }

contextCborOf :: Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
contextCborOf endTime netId minFeeA minFeeB slot =
  serialiseDataBS $ List [I 1, B consensusProfileV1Id, I endTime, I netId, I minFeeA, I minFeeB, I slot]

-- | Definite-array CBOR context (valid Plutus Data CBOR, not emitted by @serialiseData@).
contextCborDefiniteOf :: Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
contextCborDefiniteOf endTime netId minFeeA minFeeB slot =
  "\x87"
    <> cborInt 1
    <> defBytes consensusProfileV1Id
    <> cborInt endTime
    <> cborInt netId
    <> cborInt minFeeA
    <> cborInt minFeeB
    <> cborInt slot

-- Shared validator addresses, datums & tx builders ----------------------------

threadPolicy :: ByteString
threadPolicy = h28 0xc1

threadTokenName :: ByteString
threadTokenName = h32 0x77

proverVkh :: ByteString
proverVkh = h28 0xa1

resolverA, resolverB, awardHash, prepareHash, semanticHash :: ByteString
resolverA = h28 0xb1
resolverB = h28 0xb2
awardHash = h28 0xb3
prepareHash = h28 0xb4
semanticHash = h28 0xb5

ownRef, otherRef :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (h32 0x01))) 0
otherRef = TxOutRef (TxId (toBuiltin (h32 0x02))) 0

stepDatumD :: ByteString -> Maybe Data -> Data
stepDatumD prover mState = Constr 0 [B prover, maybe (Constr 1 []) (\s -> Constr 0 [s]) mState]

resolutionStateD :: Data -> ByteString -> ByteString -> Data
resolutionStateD pre opHigh chalHigh = Constr 0 [I 1, pre, B opHigh, B chalHigh]

preparedStateD :: Data -> ByteString -> Data
preparedStateD res evHash = Constr 0 [I 1, res, B evHash]

winningStateD :: Data
winningStateD = Constr 0 [I 1]

transitionD :: ByteString -> Data -> Data
transitionD workCbor succState = Constr 0 [B workCbor, succState]

noAuxD :: Data
noAuxD = Constr 0 []

prepareRedeemerD :: Integer -> Integer -> Integer -> Data -> Data -> Data
prepareRedeemerD inIdx outIdx resIdx trans aux =
  Constr 1 [Constr 0 [I inIdx, I outIdx, I resIdx, trans, aux]]

semanticRedeemerD :: Integer -> Integer -> Data -> Data
semanticRedeemerD inIdx outIdx trans =
  Constr 1 [Constr 0 [I inIdx, I outIdx, trans]]

cancelRedeemerD :: Data
cancelRedeemerD = Constr 0 []

mkOut :: ByteString -> Integer -> [(ByteString, ByteString, Integer)] -> Maybe Data -> Maybe ScriptHash -> TxOut
mkOut sh lov toks mDatum mRefScript =
  TxOut
    { txOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin sh))) Nothing
    , txOutValue =
        if null toks
          then adaValue lov
          else value lov [(CurrencySymbol (toBuiltin p), TokenName (toBuiltin n), q) | (p, n, q) <- toks]
    , txOutDatum = maybe NoOutputDatum (OutputDatum . Datum . dataToBuiltinData) mDatum
    , txOutReferenceScript = mRefScript
    }

mkSpendTx ::
  ByteString ->
  Maybe Data ->
  ByteString ->
  Maybe Data ->
  Data ->
  Integer ->
  Integer ->
  Integer ->
  [ByteString] ->
  [TxInInfo] ->
  Tx
mkSpendTx inSh inDat outSh outDat red inLov outLov feeVal sigs extraIns =
  let ownIn = TxInInfo ownRef (mkOut inSh inLov [(threadPolicy, threadTokenName, 1)] inDat Nothing)
      contOut = mkOut outSh outLov [(threadPolicy, threadTokenName, 1)] outDat Nothing
   in emptyTx
        { inputs = ownIn : extraIns
        , outputs = [contOut]
        , fee = feeVal
        , signatories = PubKeyHash . toBuiltin <$> sigs
        , redeemers = [(Spending ownRef, red)]
        }

-- Prebuilt valid CompactBinding and StaticLedgerRules transition fixtures -----

ctxDefault :: ByteString
ctxDefault = contextCborOf 1_700_000_020_000 1 44 155_381 86_400

-- | Normal tx with non-empty spend inputs and fee = 200_000 (above min fee ~160_749).
fxNormalOk :: CompactTxFixture
fxNormalOk = buildTxFixture False (h32 0x11) emptyFieldCommitment 200_000 1

-- | Forced tx with empty spend/ref inputs, network_id = 255 (untagged), fee = 200_000.
fxForcedUntagged :: CompactTxFixture
fxForcedUntagged = buildTxFixture True emptyFieldCommitment emptyFieldCommitment 200_000 255

-- | Exact min-fee floor fixture at preprod snapshot (minFeeA=44, minFeeB=155_381):
-- probe_size for 4-byte fee (~160k) is identical at boundary_fee and boundary_fee - 1.
fxFeeAtFloor, fxFeeBelowFloor :: CompactTxFixture
(fxFeeAtFloor, fxFeeBelowFloor) =
  let probe = buildTxFixture False (h32 0x11) emptyFieldCommitment 155_381 1
      floorFee = 44 * probe.fxCanonicalSize + 155_381
   in ( buildTxFixture False (h32 0x11) emptyFieldCommitment floorFee 1
      , buildTxFixture False (h32 0x11) emptyFieldCommitment (floorFee - 1) 1
      )

-- | Both network_id mismatch (0 /= 1) AND fee below minimum (100 < floor).
fxBothNetAndFeeBad :: CompactTxFixture
fxBothNetAndFeeBad = buildTxFixture False (h32 0x11) emptyFieldCommitment 100 0

-- | Network_id mismatch only (0 /= 1, fee well above floor).
fxNetMismatchOnly :: CompactTxFixture
fxNetMismatchOnly = buildTxFixture False (h32 0x11) emptyFieldCommitment 200_000 0

-- | Non-empty reference inputs (spend empty, ref non-empty).
fxRefNonEmpty :: CompactTxFixture
fxRefNonEmpty = buildTxFixture False emptyFieldCommitment (h32 0x22) 200_000 1

mkCompactBindingPair :: CompactTxFixture -> ByteString -> (StateSpec, StateSpec, ByteString, Data)
mkCompactBindingPair fx ctx =
  let wPre = encodeCompactBindingW fx.fxTxId fx.fxCommitment fx.fxCompact fx.fxWitnessSet fx.fxLengths ctx
      wPost = encodeStaticRulesW fx.fxCompact fx.fxWitnessSet fx.fxLengths ctx
      srcKind = if fx.fxIsForced then sourceKindForced else sourceKindNormal
      pre =
        StateSpec
          { stEventKeyHash = h32 0xaa
          , stTxId = fx.fxTxId
          , stTxComm = fx.fxCommitment
          , stCtxHash = hashValidationContext ctx
          , stSourceKind = srcKind
          , stPriorRoot = h32 0xbb
          , stPhase = phaseCompactBinding
          , stPc = 9
          , stWorkRoot = hashWorkWitness phaseCompactBinding 9 wPre
          , stVerdict = verdictPending
          , stRejHash = noRejectionCodeHash
          }
      post =
        pre
          { stPhase = phaseStaticLedgerRules
          , stPc = 10
          , stWorkRoot = hashWorkWitness phaseStaticLedgerRules 10 wPost
          }
   in (pre, post, wPre, transitionD wPre (stateD post))

mkStaticRulesAdvancePair :: CompactTxFixture -> ByteString -> (StateSpec, StateSpec, ByteString, Data)
mkStaticRulesAdvancePair fx ctx =
  let wPre = encodeStaticRulesW fx.fxCompact fx.fxWitnessSet fx.fxLengths ctx
      spendCnt = if fx.fxSpendEmpty then 0 else -1
      refCnt = if fx.fxRefEmpty then 0 else -1
      wPost = encodeInputSetsW fx.fxCompact fx.fxWitnessSet fx.fxLengths ctx spendCnt refCnt
      srcKind = if fx.fxIsForced then sourceKindForced else sourceKindNormal
      pre =
        StateSpec
          { stEventKeyHash = h32 0xaa
          , stTxId = fx.fxTxId
          , stTxComm = fx.fxCommitment
          , stCtxHash = hashValidationContext ctx
          , stSourceKind = srcKind
          , stPriorRoot = h32 0xbb
          , stPhase = phaseStaticLedgerRules
          , stPc = 10
          , stWorkRoot = hashWorkWitness phaseStaticLedgerRules 10 wPre
          , stVerdict = verdictPending
          , stRejHash = noRejectionCodeHash
          }
      post =
        pre
          { stPhase = phaseInputSets
          , stPc = 11
          , stWorkRoot = hashWorkWitness phaseInputSets 11 wPost
          }
   in (pre, post, wPre, transitionD wPre (stateD post))

mkStaticRulesRejectPair :: CompactTxFixture -> ByteString -> Integer -> (StateSpec, StateSpec, ByteString, Data)
mkStaticRulesRejectPair fx ctx reasonTag =
  let wPre = encodeStaticRulesW fx.fxCompact fx.fxWitnessSet fx.fxLengths ctx
      reasonD = Constr reasonTag []
      srcKind = if fx.fxIsForced then sourceKindForced else sourceKindNormal
      priorRoot = h32 0xbb
      wPost = encodeTerminalRejection reasonD priorRoot
      pre =
        StateSpec
          { stEventKeyHash = h32 0xaa
          , stTxId = fx.fxTxId
          , stTxComm = fx.fxCommitment
          , stCtxHash = hashValidationContext ctx
          , stSourceKind = srcKind
          , stPriorRoot = priorRoot
          , stPhase = phaseStaticLedgerRules
          , stPc = 10
          , stWorkRoot = hashWorkWitness phaseStaticLedgerRules 10 wPre
          , stVerdict = verdictPending
          , stRejHash = noRejectionCodeHash
          }
      post =
        pre
          { stPhase = phaseTerminal
          , stPc = 11
          , stWorkRoot = hashWorkWitness phaseTerminal 11 wPost
          , stVerdict = verdictRejected
          , stRejHash = hashRejectionCode reasonD
          }
   in (pre, post, wPre, transitionD wPre (stateD post))

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "P083 + P084 validation-trace entry validators"
    [ compactBindingPrepareTests ledger
    , compactBindingSemanticTests ledger
    , staticLedgerRulesPrepareTests ledger
    , staticLedgerRulesSemanticTests ledger
    ]

-- 1. compact_binding_v1.main --------------------------------------------------

compactBindingPrepareTests :: Ledger -> TestTree
compactBindingPrepareTests ledger =
  let titleSpend = "fraud_proofs/validation_trace/compact_binding_v1.main.spend"
      titleElse = "fraud_proofs/validation_trace/compact_binding_v1.main.else"
      params = [List [B resolverA, B resolverB], B threadPolicy]
      (preN, postN, wPreN, transN) = mkCompactBindingPair fxNormalOk ctxDefault
      (preF, postF, _, transF) = mkCompactBindingPair fxForcedUntagged ctxDefault
      opHigh = h32 0xee
      chalHighN = hashState postN
      chalHighF = hashState postF
      resN = resolutionStateD (stateD preN) opHigh chalHighN
      resF = resolutionStateD (stateD preF) opHigh chalHighF
      prepN = preparedStateD resN (hashOneStepEvidence transN noAuxD)
      prepF = preparedStateD resF (hashOneStepEvidence transF noAuxD)
      mkCase lbl res prep outSh red inLov outLov feeVal sigs extraIns expect =
        Case
          { name = lbl
          , params = params
          , scriptContext =
              spendingContext
                (mkSpendTx prepareHash (Just (stepDatumD proverVkh (Just res))) outSh (Just (stepDatumD proverVkh (Just prep))) red inLov outLov feeVal sigs extraIns)
                ownRef
          , expect = expect
          }
      -- Wrong-phase resolution state (StaticLedgerRules instead of CompactBinding)
      (preStatic, postStatic, _, transStatic) = mkStaticRulesAdvancePair fxNormalOk ctxDefault
      resStatic = resolutionStateD (stateD preStatic) opHigh (hashState postStatic)
      prepStatic = preparedStateD resStatic (hashOneStepEvidence transStatic noAuxD)
      -- Duplicate same-name thread token in second input (D2 AikenDefect)
      siblingIn = TxInInfo otherRef (mkOut (h28 0xd9) 5_000_000 [(threadPolicy, threadTokenName, 1)] Nothing Nothing)
      -- Helper for non-Spend .else cases
      mintCs = CurrencySymbol (toBuiltin (h28 0x55))
      elseMintCtx =
        mintingContext
          emptyTx {mint = [(mintCs, TokenName "x", 1)], redeemers = [(Minting mintCs, Constr 0 [])]}
          mintCs
      elseRewardCtx =
        rewardingContext
          emptyTx
            { withdrawals = [(ScriptCredential (ScriptHash (toBuiltin prepareHash)), 0)]
            , redeemers = [(Rewarding (ScriptCredential (ScriptHash (toBuiltin prepareHash))), Constr 0 [])]
            }
          (ScriptCredential (ScriptHash (toBuiltin prepareHash)))
   in testGroup
        "compact_binding_v1"
        [ differentialPort
            ledger
            titleSpend
            [ mkCase "accept: normal CompactBinding -> resolver[0] (single-input fee)" resN prepN resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 4_500_000 500_000 [proverVkh] [] Accept
            , mkCase "accept: forced CompactBinding -> resolver[1] (fee clamped at max move fee)" resF prepF resolverB (prepareRedeemerD 0 0 1 transF noAuxD) 5_000_000 (5_000_000 - preprodTesting.maxDisputeMoveFeeLovelace) (preprodTesting.maxDisputeMoveFeeLovelace + 300_000) [proverVkh] [] Accept
            , mkCase "accept: multi-input preserves full lovelace" resN prepN resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 5_000_000 300_000 [proverVkh] [TxInInfo otherRef (mkOut (h28 0x99) 2_000_000 [] Nothing Nothing)] Accept
            , mkCase "reject: missing prover signature (ProverOnly)" resN prepN resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 5_000_000 200_000 [] [] Reject
            , mkCase "reject: wrong phase (StaticLedgerRules)" resStatic prepStatic resolverA (prepareRedeemerD 0 0 0 transStatic noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , mkCase "reject: output paid to unselected resolver" resN prepN resolverB (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , mkCase "reject: tampered prepared evidence_hash" resN (preparedStateD resN (h32 0x99)) resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , mkCase "reject: claimed_successor hash /= challenger_high_hash" (resolutionStateD (stateD preN) opHigh (h32 0x99)) (preparedStateD (resolutionStateD (stateD preN) opHigh (h32 0x99)) (hashOneStepEvidence transN noAuxD)) resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , mkCase "reject: op_high_hash == chal_high_hash (ill-formed resolution)" (resolutionStateD (stateD preN) chalHighN chalHighN) (preparedStateD (resolutionStateD (stateD preN) chalHighN chalHighN) (hashOneStepEvidence transN noAuxD)) resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , mkCase "reject: invalid structural transition (pc not incremented)" resN prepN resolverA (prepareRedeemerD 0 0 0 (transitionD wPreN (stateD postN {stPc = 99})) noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , mkCase "reject: lovelace drop exceeds tx fee" resN prepN resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 4_799_999 200_000 [proverVkh] [] Reject
            , mkCase "reject: lovelace drop exceeds maxDisputeMoveFeeLovelace" resN prepN resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 (5_000_000 - preprodTesting.maxDisputeMoveFeeLovelace - 1) (preprodTesting.maxDisputeMoveFeeLovelace + 500_000) [proverVkh] [] Reject
            , mkCase "reject: multi-input drops lovelace" resN prepN resolverA (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 4_999_999 200_000 [proverVkh] [TxInInfo otherRef (mkOut (h28 0x99) 2_000_000 [] Nothing Nothing)] Reject
            , mkCase "reject: negative semantic_resolver_index" resN prepN resolverA (prepareRedeemerD 0 0 (-1) transN noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , mkCase "reject: out-of-bounds semantic_resolver_index" resN prepN resolverA (prepareRedeemerD 0 0 2 transN noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , mkCase "reject: Cancel redeemer refused" resN prepN resolverA cancelRedeemerD 5_000_000 5_000_000 200_000 [proverVkh] [] Reject
            , Case
                { name = "reject: None datum"
                , params = params
                , scriptContext =
                    spendingContext
                      (mkSpendTx prepareHash Nothing resolverA (Just (stepDatumD proverVkh (Just prepN))) (prepareRedeemerD 0 0 0 transN noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [])
                      ownRef
                , expect = Reject
                }
            , mkCase
                "shape-only (D1): non-zero PrepareSelected action tag"
                resN
                prepN
                resolverA
                (Constr 1 [Constr 7 [I 0, I 0, I 0, transN, noAuxD]])
                5_000_000
                5_000_000
                200_000
                [proverVkh]
                []
                (ShapeOnly "single-constructor PrepareSelectedActionV1 read by position (D1); all 5 fields authenticated")
            , mkCase
                "shape-only (D1): trailing field on PrepareSelected action"
                resN
                prepN
                resolverA
                (Constr 1 [Constr 0 [I 0, I 0, I 0, transN, noAuxD, I 99]])
                5_000_000
                5_000_000
                200_000
                [proverVkh]
                []
                (ShapeOnly "trailing redeemer field ignored (D1); off-chain never decodes spend redeemers")
            , mkCase
                "D2 AikenDefect: duplicate same-name thread token in second input"
                resN
                prepN
                resolverA
                (prepareRedeemerD 0 0 0 transN noAuxD)
                5_000_000
                5_000_000
                200_000
                [proverVkh]
                [siblingIn]
                (AikenDefect "D2: continue_validation_trace in Aiken does not forbid a second spent input carrying a same-named thread token; port enforces uniqueness via pthreadInput")
            ]
        , differentialPort
            ledger
            titleElse
            [ Case "reject: minting purpose (.else)" params elseMintCtx Reject
            , Case "reject: rewarding purpose (.else)" params elseRewardCtx Reject
            ]
        ]

-- 2. compact_binding_semantic_v1.main -----------------------------------------

compactBindingSemanticTests :: Ledger -> TestTree
compactBindingSemanticTests ledger =
  let titleSpend = "fraud_proofs/validation_trace/compact_binding_semantic_v1.main.spend"
      titleElse = "fraud_proofs/validation_trace/compact_binding_semantic_v1.main.else"
      params = [B awardHash, B threadPolicy]
      opHigh = h32 0xee
      (preN, postN, wPreN, transN) = mkCompactBindingPair fxNormalOk ctxDefault
      (preF, postF, _, transF) = mkCompactBindingPair fxForcedUntagged ctxDefault
      mkPrepared pre post trans =
        preparedStateD (resolutionStateD (stateD pre) opHigh (hashState post)) (hashOneStepEvidence trans noAuxD)
      prepN = mkPrepared preN postN transN
      prepF = mkPrepared preF postF transF
      mkCase lbl prep outSh outState red inLov outLov feeVal extraIns expect =
        Case
          { name = lbl
          , params = params
          , scriptContext =
              spendingContext
                (mkSpendTx semanticHash (Just (stepDatumD proverVkh (Just prep))) outSh (Just (stepDatumD proverVkh (Just outState))) red inLov outLov feeVal [] extraIns)
                ownRef
          , expect = expect
          }
      -- Non-canonical CBOR work_witness_cbor variants (committed in pre.work_root & evidence_hash so ONLY witness parsing rejects them!)
      mkCustomWitnessCase lbl wBad =
        let preBad = preN {stWorkRoot = hashWorkWitness phaseCompactBinding 9 wBad}
            transBad = transitionD wBad (stateD postN)
            prepBad = mkPrepared preBad postN transBad
         in mkCase lbl prepBad awardHash winningStateD (semanticRedeemerD 0 0 transBad) 5_000_000 5_000_000 200_000 [] Reject
      indefListW = "\x9f" <> BS.drop 1 wPreN <> "\xff"
      nonMinHeadW =
        "\x86\x59\x00\x20" -- non-minimal 32-byte head on txId (canonical is 0x58 0x20), outside commitment/successor slices
          <> fxNormalOk.fxTxId
          <> "\x58\x20"
          <> fxNormalOk.fxCommitment
          <> defBytes fxNormalOk.fxCompact
          <> defBytes fxNormalOk.fxWitnessSet
          <> defBytes fxNormalOk.fxLengths
          <> defBytes ctxDefault
      trailingByteW = wPreN <> "\x00"
      fiveItemsW = "\x85" <> defBytes fxNormalOk.fxTxId <> defBytes fxNormalOk.fxCommitment <> defBytes fxNormalOk.fxCompact <> defBytes fxNormalOk.fxWitnessSet <> defBytes fxNormalOk.fxLengths
      -- Wrong commitment inside witness (matches pre.txComm, fails tx_proof_commitment_v1)
      wWrongComm = encodeCompactBindingW fxNormalOk.fxTxId (h32 0x99) fxNormalOk.fxCompact fxNormalOk.fxWitnessSet fxNormalOk.fxLengths ctxDefault
      preWrongComm = preN {stTxComm = h32 0x99, stWorkRoot = hashWorkWitness phaseCompactBinding 9 wWrongComm}
      transWrongComm = transitionD wWrongComm (stateD postN {stTxComm = h32 0x99})
      -- Wrong context hash inside witness
      otherCtx = contextCborOf 1_700_000_020_000 0 44 155_381 86_400
      wWrongCtx = encodeCompactBindingW fxNormalOk.fxTxId fxNormalOk.fxCommitment fxNormalOk.fxCompact fxNormalOk.fxWitnessSet fxNormalOk.fxLengths otherCtx
      preWrongCtx = preN {stWorkRoot = hashWorkWitness phaseCompactBinding 9 wWrongCtx}
      transWrongCtx = transitionD wWrongCtx (stateD postN)
      -- Wrong successor phase (InputSets instead of StaticLedgerRules)
      postBadPhase = postN {stPhase = phaseInputSets}
      transBadPhase = transitionD wPreN (stateD postBadPhase)
      -- Wrong successor work_root
      postBadWork = postN {stWorkRoot = h32 0x99}
      transBadWork = transitionD wPreN (stateD postBadWork)
      -- Corrupted compact_cbor inside witness
      wCorruptCompact = encodeCompactBindingW fxNormalOk.fxTxId fxNormalOk.fxCommitment "\x84\x01\x00" fxNormalOk.fxWitnessSet fxNormalOk.fxLengths ctxDefault
      -- Wrong pre.txId vs witness txId
      preWrongTxId = preN {stTxId = h32 0x55}
      -- Wrong phase in pre_state (StaticLedgerRules)
      (preStatic, postStatic, _, transStatic) = mkStaticRulesAdvancePair fxNormalOk ctxDefault
      siblingIn = TxInInfo otherRef (mkOut (h28 0xd9) 5_000_000 [(threadPolicy, threadTokenName, 1)] Nothing Nothing)
      mintCs = CurrencySymbol (toBuiltin (h28 0x55))
      elseMintCtx =
        mintingContext
          emptyTx {mint = [(mintCs, TokenName "x", 1)], redeemers = [(Minting mintCs, Constr 0 [])]}
          mintCs
   in testGroup
        "compact_binding_semantic_v1"
        [ differentialPort
            ledger
            titleSpend
            [ mkCase "accept: normal CompactBinding -> WinningResolution (Anyone, fee deducted)" prepN awardHash winningStateD (semanticRedeemerD 0 0 transN) 5_000_000 4_600_000 400_000 [] Accept
            , mkCase "accept: forced CompactBinding -> WinningResolution" prepF awardHash winningStateD (semanticRedeemerD 0 0 transF) 5_000_000 5_000_000 200_000 [] Accept
            , mkCase "reject: other transition (evidence_hash mismatch)" prepN awardHash winningStateD (semanticRedeemerD 0 0 transF) 5_000_000 5_000_000 200_000 [] Reject
            , mkCase "reject: wrong phase in pre_state (StaticLedgerRules)" (mkPrepared preStatic postStatic transStatic) awardHash winningStateD (semanticRedeemerD 0 0 transStatic) 5_000_000 5_000_000 200_000 [] Reject
            , mkCase "reject: commitment /= tx_proof_commitment_v1" (mkPrepared preWrongComm (postN {stTxComm = h32 0x99}) transWrongComm) awardHash winningStateD (semanticRedeemerD 0 0 transWrongComm) 5_000_000 5_000_000 200_000 [] Reject
            , mkCase "reject: pre.transaction_id /= witness.transaction_id" (mkPrepared preWrongTxId postN transN) awardHash winningStateD (semanticRedeemerD 0 0 transN) 5_000_000 5_000_000 200_000 [] Reject
            , mkCase "reject: context hash mismatch" (mkPrepared preWrongCtx postN transWrongCtx) awardHash winningStateD (semanticRedeemerD 0 0 transWrongCtx) 5_000_000 5_000_000 200_000 [] Reject
            , mkCase "reject: claimed_successor.phase /= StaticLedgerRules" (mkPrepared preN postBadPhase transBadPhase) awardHash winningStateD (semanticRedeemerD 0 0 transBadPhase) 5_000_000 5_000_000 200_000 [] Reject
            , mkCase "reject: claimed_successor.work_root mismatch" (mkPrepared preN postBadWork transBadWork) awardHash winningStateD (semanticRedeemerD 0 0 transBadWork) 5_000_000 5_000_000 200_000 [] Reject
            , mkCustomWitnessCase "reject: non-canonical indefinite list work_witness_cbor" indefListW
            , mkCustomWitnessCase "reject: non-minimal definite byte-string head in work_witness_cbor" nonMinHeadW
            , mkCustomWitnessCase "reject: trailing byte in work_witness_cbor" trailingByteW
            , mkCustomWitnessCase "reject: 5-element array work_witness_cbor" fiveItemsW
            , mkCustomWitnessCase "reject: corrupted compact_cbor inside work_witness_cbor" wCorruptCompact
            , mkCase "reject: output paid to wrong script (not award_script_hash)" prepN resolverA winningStateD (semanticRedeemerD 0 0 transN) 5_000_000 5_000_000 200_000 [] Reject
            , mkCase "reject: wrong output state (WinningResolution version=2)" prepN awardHash (Constr 0 [I 2]) (semanticRedeemerD 0 0 transN) 5_000_000 5_000_000 200_000 [] Reject
            , mkCase "reject: Cancel redeemer refused" prepN awardHash winningStateD cancelRedeemerD 5_000_000 5_000_000 200_000 [] Reject
            , mkCase
                "shape-only (D1): non-zero VerifyCompactBinding action tag"
                prepN
                awardHash
                winningStateD
                (Constr 1 [Constr 5 [I 0, I 0, transN]])
                5_000_000
                5_000_000
                200_000
                []
                (ShapeOnly "single-constructor VerifyCompactBindingActionV1 read by position (D1); transition authenticated by evidence_hash")
            , mkCase
                "shape-only (D1): trailing field on VerifyCompactBinding action"
                prepN
                awardHash
                winningStateD
                (Constr 1 [Constr 0 [I 0, I 0, transN, B "extra"]])
                5_000_000
                5_000_000
                200_000
                []
                (ShapeOnly "trailing redeemer field ignored (D1); off-chain never decodes spend redeemers")
            , mkCase
                "D2 AikenDefect: duplicate same-name thread token in second input"
                prepN
                awardHash
                winningStateD
                (semanticRedeemerD 0 0 transN)
                5_000_000
                5_000_000
                200_000
                [siblingIn]
                (AikenDefect "D2: continue_validation_trace in Aiken does not forbid a second spent input carrying a same-named thread token; port enforces uniqueness via pthreadInput")
            ]
        , differentialPort
            ledger
            titleElse
            [Case "reject: minting purpose (.else)" params elseMintCtx Reject]
        ]

-- 3. static_ledger_rules_v1.main ----------------------------------------------

staticLedgerRulesPrepareTests :: Ledger -> TestTree
staticLedgerRulesPrepareTests ledger =
  let titleSpend = "fraud_proofs/validation_trace/static_ledger_rules_v1.main.spend"
      titleElse = "fraud_proofs/validation_trace/static_ledger_rules_v1.main.else"
      params = [List [B resolverA, B resolverB], B threadPolicy]
      opHigh = h32 0xee
      (preAdv, postAdv, _, transAdv) = mkStaticRulesAdvancePair fxNormalOk ctxDefault
      (preRej, postRej, _, transRej) = mkStaticRulesRejectPair fxNetMismatchOnly ctxDefault reasonNetworkIdMismatch
      (preCB, postCB, _, transCB) = mkCompactBindingPair fxNormalOk ctxDefault
      mkCase lbl pre post trans outSh red sigs extraIns expect =
        let res = resolutionStateD (stateD pre) opHigh (hashState post)
            prep = preparedStateD res (hashOneStepEvidence trans noAuxD)
         in Case
              { name = lbl
              , params = params
              , scriptContext =
                  spendingContext
                    (mkSpendTx prepareHash (Just (stepDatumD proverVkh (Just res))) outSh (Just (stepDatumD proverVkh (Just prep))) red 5_000_000 4_800_000 200_000 sigs extraIns)
                    ownRef
              , expect = expect
              }
      siblingIn = TxInInfo otherRef (mkOut (h28 0xd9) 5_000_000 [(threadPolicy, threadTokenName, 1)] Nothing Nothing)
      mintCs = CurrencySymbol (toBuiltin (h28 0x55))
      elseMintCtx =
        mintingContext
          emptyTx {mint = [(mintCs, TokenName "x", 1)], redeemers = [(Minting mintCs, Constr 0 [])]}
          mintCs
   in testGroup
        "static_ledger_rules_v1"
        [ differentialPort
            ledger
            titleSpend
            [ mkCase "accept: StaticLedgerRules advancing -> InputSets" preAdv postAdv transAdv resolverA (prepareRedeemerD 0 0 0 transAdv noAuxD) [proverVkh] [] Accept
            , mkCase "accept: StaticLedgerRules rejecting -> Terminal Rejected" preRej postRej transRej resolverB (prepareRedeemerD 0 0 1 transRej noAuxD) [proverVkh] [] Accept
            , mkCase "reject: wrong phase (CompactBinding)" preCB postCB transCB resolverA (prepareRedeemerD 0 0 0 transCB noAuxD) [proverVkh] [] Reject
            , mkCase "reject: missing prover signature" preAdv postAdv transAdv resolverA (prepareRedeemerD 0 0 0 transAdv noAuxD) [] [] Reject
            , mkCase "reject: output paid to unselected resolver" preAdv postAdv transAdv resolverB (prepareRedeemerD 0 0 0 transAdv noAuxD) [proverVkh] [] Reject
            , mkCase "reject: Terminal Pending successor refused structurally" preRej (postRej {stVerdict = verdictPending, stRejHash = noRejectionCodeHash}) (transitionD (encodeStaticRulesW fxNetMismatchOnly.fxCompact fxNetMismatchOnly.fxWitnessSet fxNetMismatchOnly.fxLengths ctxDefault) (stateD postRej {stVerdict = verdictPending, stRejHash = noRejectionCodeHash})) resolverA (prepareRedeemerD 0 0 0 (transitionD (encodeStaticRulesW fxNetMismatchOnly.fxCompact fxNetMismatchOnly.fxWitnessSet fxNetMismatchOnly.fxLengths ctxDefault) (stateD postRej {stVerdict = verdictPending, stRejHash = noRejectionCodeHash})) noAuxD) [proverVkh] [] Reject
            , mkCase "reject: Cancel redeemer refused" preAdv postAdv transAdv resolverA cancelRedeemerD [proverVkh] [] Reject
            , mkCase
                "shape-only (D1): non-zero PrepareSelected action tag"
                preAdv
                postAdv
                transAdv
                resolverA
                (Constr 1 [Constr 3 [I 0, I 0, I 0, transAdv, noAuxD]])
                [proverVkh]
                []
                (ShapeOnly "single-constructor PrepareSelectedActionV1 read by position (D1); all 5 fields authenticated")
            , Case
                { name = "D2 AikenDefect: duplicate same-name thread token in second input"
                , params = params
                , scriptContext =
                    let res = resolutionStateD (stateD preAdv) opHigh (hashState postAdv)
                        prep = preparedStateD res (hashOneStepEvidence transAdv noAuxD)
                     in spendingContext
                          (mkSpendTx prepareHash (Just (stepDatumD proverVkh (Just res))) resolverA (Just (stepDatumD proverVkh (Just prep))) (prepareRedeemerD 0 0 0 transAdv noAuxD) 5_000_000 5_000_000 200_000 [proverVkh] [siblingIn])
                          ownRef
                , expect =
                    AikenDefect "D2: continue_validation_trace in Aiken does not forbid a second spent input carrying a same-named thread token; port enforces uniqueness via pthreadInput"
                }
            ]
        , differentialPort
            ledger
            titleElse
            [Case "reject: minting purpose (.else)" params elseMintCtx Reject]
        ]

-- 4. static_ledger_rules_semantic_v1.main -------------------------------------

staticLedgerRulesSemanticTests :: Ledger -> TestTree
staticLedgerRulesSemanticTests ledger =
  let titleSpend = "fraud_proofs/validation_trace/static_ledger_rules_semantic_v1.main.spend"
      titleElse = "fraud_proofs/validation_trace/static_ledger_rules_semantic_v1.main.else"
      params = [B awardHash, B threadPolicy]
      opHigh = h32 0xee
      mkCase lbl pre post trans outSh outState red extraIns expect =
        let res = resolutionStateD (stateD pre) opHigh (hashState post)
            prep = preparedStateD res (hashOneStepEvidence trans noAuxD)
         in Case
              { name = lbl
              , params = params
              , scriptContext =
                  spendingContext
                    (mkSpendTx semanticHash (Just (stepDatumD proverVkh (Just prep))) outSh (Just (stepDatumD proverVkh (Just outState))) red 5_000_000 5_000_000 200_000 [] extraIns)
                    ownRef
              , expect = expect
              }
      mkStep lbl (pre, post, _, trans) expect =
        mkCase lbl pre post trans awardHash winningStateD (semanticRedeemerD 0 0 trans) [] expect
      -- Valid advancing scenarios
      advNormal = mkStaticRulesAdvancePair fxNormalOk ctxDefault
      advForcedUntagged = mkStaticRulesAdvancePair fxForcedUntagged ctxDefault
      advRefNonEmpty = mkStaticRulesAdvancePair fxRefNonEmpty ctxDefault
      advAtFloor = mkStaticRulesAdvancePair fxFeeAtFloor ctxDefault
      ctxDefinite = contextCborDefiniteOf 1_700_000_020_000 1 44 155_381 86_400
      advDefiniteCtx = mkStaticRulesAdvancePair fxNormalOk ctxDefinite
      ctxNet0 = contextCborOf 1_700_000_020_000 0 44 155_381 86_400
      advNet0 = mkStaticRulesAdvancePair fxNetMismatchOnly ctxNet0
      -- Valid rejecting scenarios
      rejFeeBelow = mkStaticRulesRejectPair fxFeeBelowFloor ctxDefault reasonFeeBelowMinimum
      rejNetOnly = mkStaticRulesRejectPair fxNetMismatchOnly ctxDefault reasonNetworkIdMismatch
      rejBothNetWins = mkStaticRulesRejectPair fxBothNetAndFeeBad ctxDefault reasonNetworkIdMismatch
      -- Cross-attribution & priority negatives
      badAdvWhenFeeBelow = mkStaticRulesAdvancePair fxFeeBelowFloor ctxDefault
      badRejFeeWhenAtFloor = mkStaticRulesRejectPair fxFeeAtFloor ctxDefault reasonFeeBelowMinimum
      badRejFeeWhenNetBad = mkStaticRulesRejectPair fxBothNetAndFeeBad ctxDefault reasonFeeBelowMinimum
      badRejNetWhenUntagged = mkStaticRulesRejectPair fxForcedUntagged ctxDefault reasonNetworkIdMismatch
      badAdvWhenNetMismatch = mkStaticRulesAdvancePair fxNetMismatchOnly ctxDefault
      -- Wrong spend_count / reference_count in InputSets successor (flipped 0 vs -1)
      (preN, postN, wPreN, _) = advNormal
      wPostWrongSpendCnt = encodeInputSetsW fxNormalOk.fxCompact fxNormalOk.fxWitnessSet fxNormalOk.fxLengths ctxDefault 0 0
      postWrongSpendCnt = postN {stWorkRoot = hashWorkWitness phaseInputSets 11 wPostWrongSpendCnt}
      wPostWrongRefCnt = encodeInputSetsW fxNormalOk.fxCompact fxNormalOk.fxWitnessSet fxNormalOk.fxLengths ctxDefault (-1) (-1)
      postWrongRefCnt = postN {stWorkRoot = hashWorkWitness phaseInputSets 11 wPostWrongRefCnt}
      -- Wrong rejection terminal fields (Accepted verdict instead of Rejected, wrong rejection_code_hash, wrong work_root)
      (preRejF, postRejF, wPreRejF, _) = rejFeeBelow
      postRejWrongVerdict = postRejF {stVerdict = verdictAccepted, stRejHash = noRejectionCodeHash}
      postRejWrongHash = postRejF {stRejHash = h32 0x99}
      postRejWrongWork = postRejF {stWorkRoot = h32 0x99}
      -- Invalid context_cbor cases (committed in pre.ctxHash so ONLY decode_validation_context rejects them!)
      badCtxCase lbl badCtx =
        let pair = mkStaticRulesAdvancePair fxNormalOk badCtx
         in mkStep lbl pair Reject
      badCtxUntaggedCase lbl badCtx =
        let pair = mkStaticRulesAdvancePair fxForcedUntagged badCtx
         in mkStep lbl pair Reject
      badCtxVer = serialiseDataBS $ List [I 2, B consensusProfileV1Id, I 100, I 1, I 44, I 155_381, I 86_400]
      badCtxProf = serialiseDataBS $ List [I 1, B "wrong-profile", I 100, I 1, I 44, I 155_381, I 86_400]
      badCtxNet = contextCborOf 100 2 44 155_381 86_400
      badCtxFeeA = contextCborOf 100 1 (-1) 155_381 86_400
      badCtxFeeB = contextCborOf 100 1 44 (-1) 86_400
      badCtxSlot = contextCborOf 100 1 44 155_381 (-1)
      badCtxEndTime = contextCborOf (-1) 1 44 155_381 86_400
      badCtxTrailing = ctxDefault <> "\x00"
      -- Valid version/profile/network/fees, with a 65-byte positive CBOR bignum for block_slot (> 64-byte data_bytes_bound)
      badCtx65Bytes =
        "\x87"
          <> cborInt 1
          <> defBytes consensusProfileV1Id
          <> cborInt 100
          <> cborInt 1
          <> cborInt 44
          <> cborInt 155_381
          <> "\xc2\x58\x41"
          <> BS.cons 0x01 (BS.replicate 64 0x00)
      -- Non-canonical work_witness_cbor cases
      mkCustomStaticW lbl wBad =
        let preBad = preN {stWorkRoot = hashWorkWitness phaseStaticLedgerRules 10 wBad}
            transBad = transitionD wBad (stateD postN)
         in mkCase lbl preBad postN transBad awardHash winningStateD (semanticRedeemerD 0 0 transBad) [] Reject
      indefStaticW = "\x9f" <> BS.drop 1 wPreN <> "\xff"
      nonMinStaticW =
        "\x84"
          <> defBytes fxNormalOk.fxCompact
          <> defBytes fxNormalOk.fxWitnessSet
          <> "\x58\x0b"
          <> fxNormalOk.fxLengths
          <> defBytes ctxDefault
      -- Non-minimal 0x59 head on ctxCbor on a rejecting step (outside commitment slice and terminal witness, so ONLY pcanonicalDefiniteBytesAt minimality catches it)
      (preRejNet, postRejNet, _, _) = rejNetOnly
      nonMinStaticRejW =
        "\x84"
          <> defBytes fxNetMismatchOnly.fxCompact
          <> defBytes fxNetMismatchOnly.fxWitnessSet
          <> defBytes fxNetMismatchOnly.fxLengths
          <> "\x59"
          <> be 2 (toInteger (BS.length ctxDefault))
          <> ctxDefault
      nonMinStaticRejCase =
        let preBad = preRejNet {stWorkRoot = hashWorkWitness phaseStaticLedgerRules 10 nonMinStaticRejW}
            transBad = transitionD nonMinStaticRejW (stateD postRejNet)
         in mkCase "reject: non-minimal 0x59 head on context_cbor in rejecting work_witness_cbor" preBad postRejNet transBad awardHash winningStateD (semanticRedeemerD 0 0 transBad) [] Reject
      trailingStaticW = wPreN <> "\x00"
      -- Wrong commitment / wrong context hash / wrong phase
      preWrongComm = preN {stTxComm = h32 0x99}
      preWrongCtxHash = preN {stCtxHash = h32 0x99}
      (preCB, postCB, _, transCB) = mkCompactBindingPair fxNormalOk ctxDefault
      siblingIn = TxInInfo otherRef (mkOut (h28 0xd9) 5_000_000 [(threadPolicy, threadTokenName, 1)] Nothing Nothing)
      mintCs = CurrencySymbol (toBuiltin (h28 0x55))
      elseMintCtx =
        mintingContext
          emptyTx {mint = [(mintCs, TokenName "x", 1)], redeemers = [(Minting mintCs, Constr 0 [])]}
          mintCs
   in testGroup
        "static_ledger_rules_semantic_v1"
        [ differentialPort
            ledger
            titleSpend
            [ mkStep "accept: normal tx advances to InputSets (spend=-1, ref=0)" advNormal Accept
            , mkStep "accept: forced tx with untagged network_id=255 advances (spend=0, ref=0)" advForcedUntagged Accept
            , mkStep "accept: non-empty reference inputs (spend=0, ref=-1)" advRefNonEmpty Accept
            , mkStep "accept: exact min-fee floor boundary advances to InputSets" advAtFloor Accept
            , mkStep "accept: definite-list CBOR context_cbor advances" advDefiniteCtx Accept
            , mkStep "accept: testnet expected_network_id=0 matches body.network_id=0" advNet0 Accept
            , mkStep "accept: fee = floor - 1 rejects with FeeBelowMinimum" rejFeeBelow Accept
            , mkStep "accept: network_id 0 /= 1 rejects with NetworkIdMismatch" rejNetOnly Accept
            , mkStep "accept: NetworkIdMismatch takes precedence over FeeBelowMinimum" rejBothNetWins Accept
            , mkStep "reject: fee = floor - 1 cannot advance to InputSets" badAdvWhenFeeBelow Reject
            , mkStep "reject: fee at exact floor cannot reject with FeeBelowMinimum" badRejFeeWhenAtFloor Reject
            , mkStep "reject: FeeBelowMinimum refused when NetworkIdMismatch holds" badRejFeeWhenNetBad Reject
            , mkStep "reject: untagged network_id=255 cannot reject with NetworkIdMismatch" badRejNetWhenUntagged Reject
            , mkStep "reject: NetworkIdMismatch cannot advance to InputSets" badAdvWhenNetMismatch Reject
            , mkCase "reject: wrong spend_count (0 instead of -1) in InputSets successor" preN postWrongSpendCnt (transitionD wPreN (stateD postWrongSpendCnt)) awardHash winningStateD (semanticRedeemerD 0 0 (transitionD wPreN (stateD postWrongSpendCnt))) [] Reject
            , mkCase "reject: wrong reference_count (-1 instead of 0) in InputSets successor" preN postWrongRefCnt (transitionD wPreN (stateD postWrongRefCnt)) awardHash winningStateD (semanticRedeemerD 0 0 (transitionD wPreN (stateD postWrongRefCnt))) [] Reject
            , mkCase "reject: rejection successor with Accepted verdict" preRejF postRejWrongVerdict (transitionD wPreRejF (stateD postRejWrongVerdict)) awardHash winningStateD (semanticRedeemerD 0 0 (transitionD wPreRejF (stateD postRejWrongVerdict))) [] Reject
            , mkCase "reject: rejection successor with wrong rejection_code_hash" preRejF postRejWrongHash (transitionD wPreRejF (stateD postRejWrongHash)) awardHash winningStateD (semanticRedeemerD 0 0 (transitionD wPreRejF (stateD postRejWrongHash))) [] Reject
            , mkCase "reject: rejection successor with wrong work_root" preRejF postRejWrongWork (transitionD wPreRejF (stateD postRejWrongWork)) awardHash winningStateD (semanticRedeemerD 0 0 (transitionD wPreRejF (stateD postRejWrongWork))) [] Reject
            , badCtxCase "reject: context version = 2" badCtxVer
            , badCtxCase "reject: context wrong profile_id" badCtxProf
            , badCtxUntaggedCase "reject: context expected_network_id = 2" badCtxNet
            , badCtxCase "reject: context min_fee_a < 0" badCtxFeeA
            , badCtxCase "reject: context min_fee_b < 0" badCtxFeeB
            , badCtxCase "reject: context block_slot < 0" badCtxSlot
            , badCtxCase "reject: context block_end_time_ms < 0" badCtxEndTime
            , badCtxCase "reject: context trailing byte" badCtxTrailing
            , badCtxCase "reject: context 65-byte bignum exceeds data_bytes_bound" badCtx65Bytes
            , mkCustomStaticW "reject: non-canonical indefinite list work_witness_cbor" indefStaticW
            , mkCustomStaticW "reject: non-minimal definite byte-string head in work_witness_cbor" nonMinStaticW
            , nonMinStaticRejCase
            , mkCustomStaticW "reject: trailing byte in work_witness_cbor" trailingStaticW
            , mkCase "reject: pre.transaction_commitment mismatch" preWrongComm postN (transitionD wPreN (stateD postN)) awardHash winningStateD (semanticRedeemerD 0 0 (transitionD wPreN (stateD postN))) [] Reject
            , mkCase "reject: pre.validation_context_hash mismatch" preWrongCtxHash postN (transitionD wPreN (stateD postN)) awardHash winningStateD (semanticRedeemerD 0 0 (transitionD wPreN (stateD postN))) [] Reject
            , mkCase "reject: other transition (evidence_hash mismatch)" preN postN (transitionD wPreN (stateD postN)) awardHash winningStateD (semanticRedeemerD 0 0 transCB) [] Reject
            , mkCase "reject: wrong phase in pre_state (CompactBinding)" preCB postCB transCB awardHash winningStateD (semanticRedeemerD 0 0 transCB) [] Reject
            , mkCase "reject: output paid to wrong script" preN postN (transitionD wPreN (stateD postN)) resolverA winningStateD (semanticRedeemerD 0 0 (transitionD wPreN (stateD postN))) [] Reject
            , mkCase "reject: wrong WinningResolution version" preN postN (transitionD wPreN (stateD postN)) awardHash (Constr 0 [I 0]) (semanticRedeemerD 0 0 (transitionD wPreN (stateD postN))) [] Reject
            , mkCase "reject: Cancel redeemer refused" preN postN (transitionD wPreN (stateD postN)) awardHash winningStateD cancelRedeemerD [] Reject
            , mkCase
                "shape-only (D1): non-zero Verify action tag"
                preN
                postN
                (transitionD wPreN (stateD postN))
                awardHash
                winningStateD
                (Constr 1 [Constr 4 [I 0, I 0, transitionD wPreN (stateD postN)]])
                []
                (ShapeOnly "single-constructor ActionV1 read by position (D1); transition authenticated by evidence_hash")
            , mkCase
                "shape-only (D1): trailing field on Verify action"
                preN
                postN
                (transitionD wPreN (stateD postN))
                awardHash
                winningStateD
                (Constr 1 [Constr 0 [I 0, I 0, transitionD wPreN (stateD postN), I 123]])
                []
                (ShapeOnly "trailing redeemer field ignored (D1); off-chain never decodes spend redeemers")
            , mkCase
                "D2 AikenDefect: duplicate same-name thread token in second input"
                preN
                postN
                (transitionD wPreN (stateD postN))
                awardHash
                winningStateD
                (semanticRedeemerD 0 0 (transitionD wPreN (stateD postN)))
                [siblingIn]
                (AikenDefect "D2: continue_validation_trace in Aiken does not forbid a second spent input carrying a same-named thread token; port enforces uniqueness via pthreadInput")
            ]
        , differentialPort
            ledger
            titleElse
            [Case "reject: minting purpose (.else)" params elseMintCtx Reject]
        ]
