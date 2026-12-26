{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell specification model, Aiken unit-test goldens, and
Plutus Data / transaction fixtures for "Kernels.ValidationTraceCore".

Every fixed 'Testing.Probe.Returns' value comes from the pinned Aiken unit
tests (@validation-trace-v1.test.ak@, @validation-resolution-v1.test.ak@,
@validation-resolver-v1.test.ak@, @validation-semantic-yield-v1.test.ak@) or
from the pure Haskell model here — never from the Plutarch port.
-}
module Kernels.ValidationTraceCoreModel (
  -- * ByteString helpers & Aiken goldens
  fromHex,
  bytes32,
  bytes28,
  zero32,
  goldenStateCbor,
  goldenStateHash,
  goldenSecondStateHash,
  goldenTraceRoot,
  goldenWorkWitnessHash,
  goldenLongWorkWitnessBytes,
  goldenLongWorkWitnessHash,
  goldenValidationContextCbor,
  goldenValidationContextHash,

  -- * Pure Haskell specification models
  modelBlake2b256,
  modelSerialiseData,
  modelEncodeMachineState,
  modelHashMachineState,
  modelHashWorkWitness,
  modelHashRejectionCode,
  modelHashValidationContext,
  modelTraceLeafHash,
  modelTraceBranchHash,
  modelTraceDepth,
  modelHashOneStepEvidence,
  modelNextTurn,

  -- * Record builders (Plutus Data)
  MachineState (..),
  fixtureState,
  runningState,
  terminalAcceptedState,
  terminalRejectedState,
  stateToData,
  oneStepWitnessData,
  traceProofData,
  threadHeaderData,
  caseThreadData,
  resolutionStateData,
  preparedResolutionData,
  stepDatumData,
  prepareSelectedRedeemerData,
  phaseARedeemerData,
  assetFoldClaimData,
  assetFoldRedeemerData,

  -- * Transaction fixture constants & helpers
  threadPolicy,
  authPolicy,
  proverPkh,
  defenderPkh,
  otherPkh,
  prepareHash,
  resolverHash0,
  resolverHash1,
  awardHash,
  yieldHash0,
  yieldHash1,
  replayHash,
  outputHash,
  mintHash,
  expiryHash,
  threadAssetName,
  threadOutRef,
  otherOutRef,
  refOutRef0,
  refOutRef1,
  scriptAddress,
  pubKeyAddress,
  stakedPubKeyAddress,
  mkRefInput,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (digitToInt)
import Data.Word (Word8)
import PlutusLedgerApi.V3 (
  Address (..),
  BuiltinByteString,
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptHash (..),
  StakingCredential (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import PlutusTx.Builtins qualified as Builtins
import Testing.Tx (value)

-- ByteString helpers & Aiken unit-test goldens --------------------------------

fromHex :: String -> ByteString
fromHex (a : b : rest) = BS.cons (fromIntegral (digitToInt a * 16 + digitToInt b)) (fromHex rest)
fromHex _ = BS.empty

bytes32 :: Word8 -> ByteString
bytes32 = BS.replicate 32

bytes28 :: Word8 -> ByteString
bytes28 = BS.replicate 28

zero32 :: ByteString
zero32 = bytes32 0

-- | Verbatim from @onchain/aiken/lib/midgard/validation-trace-v1.test.ak:5@.
goldenStateCbor :: ByteString
goldenStateCbor =
  fromHex
    "8e015820010101010101010101010101010101010101010101010101010101010101010158200202020202020202020202020202020202020202020202020202020202020202582003030303030303030303030303030303030303030303030303030303030303035820040404040404040404040404040404040404040404040404040404040404040401582005050505050505050505050505050505050505050505050505050505050505050b1158200606060606060606060606060606060606060606060606060606060606060606187b182d0058200000000000000000000000000000000000000000000000000000000000000000"

-- | Verbatim from @validation-trace-v1.test.ak:8@.
goldenStateHash :: ByteString
goldenStateHash = fromHex "fae79f2d6059b1b07f78119d37a1a6a8004db1fb66faa5224f99a5581c2eb104"

-- | Verbatim from @validation-trace-v1.test.ak:11@.
goldenSecondStateHash :: ByteString
goldenSecondStateHash = bytes32 0x09

-- | Verbatim from @validation-trace-v1.test.ak:14@.
goldenTraceRoot :: ByteString
goldenTraceRoot = fromHex "434f72181d374538569f6b5ac8ae5c587a993cf00a9fda7330333b5fb4ddb9d7"

-- | Verbatim from @validation-trace-v1.test.ak:173@.
goldenWorkWitnessHash :: ByteString
goldenWorkWitnessHash = fromHex "36d4e5e57f9cbcca2fc621a5f9411251be1c31a39378089dff8d44e2caa8e2bc"

-- | Verbatim 200-byte witness from @validation-trace-v1.test.ak:182@.
goldenLongWorkWitnessBytes :: ByteString
goldenLongWorkWitnessBytes = BS.replicate 200 0xab

-- | Verbatim from @validation-trace-v1.test.ak:183@.
goldenLongWorkWitnessHash :: ByteString
goldenLongWorkWitnessHash = fromHex "c0e76d5f16d1f18c9e27ce0744c2e02e84a00ef55af81ce392137b2fdc9b8a53"

-- | Verbatim from @validation-trace-v1.test.ak:174@.
goldenValidationContextCbor :: ByteString
goldenValidationContextCbor = fromHex "83010203"

-- | Verbatim from @validation-trace-v1.test.ak:174@.
goldenValidationContextHash :: ByteString
goldenValidationContextHash = fromHex "e99abbeb7b56d9e4b72cbd1356b1dbacdc12f250dcda3ba4b86cea25ac3219bd"

-- Pure Haskell specification models -------------------------------------------

modelBlake2b256 :: ByteString -> ByteString
modelBlake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

modelSerialiseData :: Data -> ByteString
modelSerialiseData = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

data MachineState = MachineState
  { msVersion :: Integer
  , msEventKeyHash :: ByteString
  , msTxId :: ByteString
  , msTxCommitment :: ByteString
  , msValContextHash :: ByteString
  , msSourceKind :: Integer
  , msPriorLedgerRoot :: ByteString
  , msPhase :: Integer
  , msPc :: Integer
  , msWorkRoot :: ByteString
  , msCpu :: Integer
  , msMem :: Integer
  , msVerdict :: Integer
  , msRejectionCodeHash :: ByteString
  }

-- | Matches @fixture_state()@ in @validation-trace-v1.test.ak:23@.
fixtureState :: MachineState
fixtureState =
  MachineState
    { msVersion = 1
    , msEventKeyHash = bytes32 0x01
    , msTxId = bytes32 0x02
    , msTxCommitment = bytes32 0x03
    , msValContextHash = bytes32 0x04
    , msSourceKind = 1
    , msPriorLedgerRoot = bytes32 0x05
    , msPhase = 11
    , msPc = 17
    , msWorkRoot = bytes32 0x06
    , msCpu = 123
    , msMem = 45
    , msVerdict = 0
    , msRejectionCodeHash = zero32
    }

runningState :: Integer -> Integer -> ByteString -> MachineState
runningState phase pc workCbor =
  MachineState
    { msVersion = 1
    , msEventKeyHash = bytes32 0xaa
    , msTxId = bytes32 0xbb
    , msTxCommitment = bytes32 0xcc
    , msValContextHash = bytes32 0xdd
    , msSourceKind = 0
    , msPriorLedgerRoot = bytes32 0xee
    , msPhase = phase
    , msPc = pc
    , msWorkRoot = modelHashWorkWitness phase pc workCbor
    , msCpu = 100
    , msMem = 50
    , msVerdict = 0
    , msRejectionCodeHash = zero32
    }

terminalAcceptedState :: MachineState
terminalAcceptedState =
  (runningState 12 1 "\x80")
    { msPhase = 13
    , msPc = 2
    , msWorkRoot = bytes32 0xff
    , msVerdict = 1
    , msRejectionCodeHash = zero32
    }

terminalRejectedState :: MachineState
terminalRejectedState =
  (runningState 12 1 "\x80")
    { msPhase = 13
    , msPc = 2
    , msWorkRoot = bytes32 0xff
    , msVerdict = 2
    , msRejectionCodeHash = bytes32 0x77
    }

stateToData :: MachineState -> Data
stateToData st =
  Constr
    0
    [ I st.msVersion
    , B st.msEventKeyHash
    , B st.msTxId
    , B st.msTxCommitment
    , B st.msValContextHash
    , Constr st.msSourceKind []
    , B st.msPriorLedgerRoot
    , Constr st.msPhase []
    , I st.msPc
    , B st.msWorkRoot
    , I st.msCpu
    , I st.msMem
    , Constr st.msVerdict []
    , B st.msRejectionCodeHash
    ]

modelEncodeMachineState :: MachineState -> ByteString
modelEncodeMachineState st =
  BS.concat
    [ "\x8e"
    , modelSerialiseData (I st.msVersion)
    , "\x58\x20" <> st.msEventKeyHash
    , "\x58\x20" <> st.msTxId
    , "\x58\x20" <> st.msTxCommitment
    , "\x58\x20" <> st.msValContextHash
    , modelSerialiseData (I st.msSourceKind)
    , "\x58\x20" <> st.msPriorLedgerRoot
    , modelSerialiseData (I st.msPhase)
    , modelSerialiseData (I st.msPc)
    , "\x58\x20" <> st.msWorkRoot
    , modelSerialiseData (I st.msCpu)
    , modelSerialiseData (I st.msMem)
    , modelSerialiseData (I st.msVerdict)
    , "\x58\x20" <> st.msRejectionCodeHash
    ]

modelHashMachineState :: MachineState -> ByteString
modelHashMachineState st =
  modelBlake2b256 ("MidgardValidationMachineStateV1" <> modelEncodeMachineState st)

modelHashWorkWitness :: Integer -> Integer -> ByteString -> ByteString
modelHashWorkWitness phase pc witnessCbor =
  modelBlake2b256 $
    BS.concat
      [ "MidgardValidationWorkWitnessV1"
      , "\x83"
      , modelSerialiseData (I phase)
      , modelSerialiseData (I pc)
      , modelSerialiseData (B witnessCbor)
      ]

modelHashRejectionCode :: Data -> ByteString
modelHashRejectionCode reason =
  modelBlake2b256 ("MidgardValidationRejectCodeV1" <> modelSerialiseData reason)

modelHashValidationContext :: ByteString -> ByteString
modelHashValidationContext ctx =
  modelBlake2b256 ("MidgardValidationContextV1" <> ctx)

modelTraceLeafHash :: ByteString -> ByteString
modelTraceLeafHash h = modelBlake2b256 ("MidgardValidationTraceLeafV1" <> h)

modelTraceBranchHash :: ByteString -> ByteString -> ByteString
modelTraceBranchHash l r = modelBlake2b256 ("MidgardValidationTraceBranchV1" <> l <> r)

modelTraceDepth :: Integer -> Integer
modelTraceDepth stepCount = go (stepCount + 1) 1 0
  where
    go n cap d
      | cap >= n = d
      | otherwise = go n (cap * 2) (d + 1)

modelHashOneStepEvidence :: Data -> Data -> ByteString
modelHashOneStepEvidence transition auxiliary =
  modelBlake2b256 ("MidgardValidationOneStepEvidenceV1" <> modelSerialiseData (List [transition, auxiliary]))

modelNextTurn :: Integer -> Integer -> Data
modelNextTurn low high
  | high == low + 1 = Constr 2 []
  | otherwise = Constr 0 [I (low + (high - low) `div` 2)]

-- Record builders (Plutus Data) -----------------------------------------------

oneStepWitnessData :: ByteString -> MachineState -> Data
oneStepWitnessData workCbor post = Constr 0 [B workCbor, stateToData post]

traceProofData :: Integer -> ByteString -> [ByteString] -> Data
traceProofData idx stateHash sibs = Constr 0 [I idx, B stateHash, List (B <$> sibs)]

threadHeaderData :: Integer -> ByteString -> Data
threadHeaderData startedAt defVkh = Constr 0 [I startedAt, B defVkh]

caseThreadData ::
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  Data ->
  Data
caseThreadData ver low high agreedLow defHigh chalHigh turn =
  Constr
    0
    [ threadHeaderData 1000 (bytes28 0x11)
    , I ver
    , B (bytes32 0xaa)
    , B (bytes32 0xbb)
    , B (bytes32 0xcc)
    , I 4
    , I low
    , I high
    , B agreedLow
    , B defHigh
    , B chalHigh
    , I 1
    , I 100
    , I 1000
    , I 1000
    , turn
    ]

resolutionStateData :: Integer -> MachineState -> ByteString -> ByteString -> Data
resolutionStateData ver pre opHash chalHash =
  Constr 0 [I ver, stateToData pre, B opHash, B chalHash]

preparedResolutionData :: Integer -> Data -> ByteString -> Data
preparedResolutionData ver res evHash =
  Constr 0 [I ver, res, B evHash]

stepDatumData :: ByteString -> Maybe Data -> Data
stepDatumData prover mState =
  Constr 0 [B prover, maybe (Constr 1 []) (\s -> Constr 0 [s]) mState]

prepareSelectedRedeemerData :: Integer -> Integer -> Integer -> Data -> Data -> Data
prepareSelectedRedeemerData inIdx outIdx resolverIdx transition auxiliary =
  Constr 1 [Constr 0 [I inIdx, I outIdx, I resolverIdx, transition, auxiliary]]

phaseARedeemerData :: Integer -> Integer -> Data -> Integer -> Integer -> ByteString -> Integer -> Integer -> Data
phaseARedeemerData inIdx outIdx transition fieldIdx itemIdx inlineBytes yieldRefIdx yieldKind =
  Constr
    1
    [ Constr
        0
        [ I inIdx
        , I outIdx
        , transition
        , I fieldIdx
        , I itemIdx
        , Constr 0 [B inlineBytes] -- FieldCarriageV1.Inline
        , I yieldRefIdx
        , I yieldKind
        ]
    ]

assetFoldClaimData :: ByteString -> ByteString -> Integer -> Data
assetFoldClaimData pid aname qty =
  Constr
    0
    [ B pid
    , B aname
    , I qty
    , Constr 0 [Constr 0 [], I 0, List []] -- ValueAssetMutationWitnessV1 { False, 0, [] }
    , Constr 0 [I 0, B zero32, I 0, I 0] -- ValueAccumulatorV1
    , Constr 0 [Constr 0 [I 0, B (bytes32 0x12), I 1, I 1]] -- ValueAccumulatorUpdated
    , Constr 1 [] -- None descriptor
    ]

assetFoldRedeemerData :: Data -> Data
assetFoldRedeemerData claim = Constr 1 [Constr 0 [claim]]

-- Transaction fixture constants & helpers -------------------------------------

bb :: ByteString -> BuiltinByteString
bb = toBuiltin

threadPolicy :: CurrencySymbol
threadPolicy = CurrencySymbol (bb (bytes28 0x22))

authPolicy :: CurrencySymbol
authPolicy = CurrencySymbol (bb (bytes28 0x29))

proverPkh :: PubKeyHash
proverPkh = PubKeyHash (bb (bytes28 0x44))

defenderPkh :: PubKeyHash
defenderPkh = PubKeyHash (bb (bytes28 0x45))

otherPkh :: PubKeyHash
otherPkh = PubKeyHash (bb (bytes28 0x46))

prepareHash, resolverHash0, resolverHash1, awardHash :: ScriptHash
prepareHash = ScriptHash (bb (bytes28 0x33))
resolverHash0 = ScriptHash (bb (bytes28 0x34))
resolverHash1 = ScriptHash (bb (bytes28 0x35))
awardHash = ScriptHash (bb (bytes28 0x36))

yieldHash0, yieldHash1 :: ScriptHash
yieldHash0 = ScriptHash (bb (bytes28 0x37))
yieldHash1 = ScriptHash (bb (bytes28 0x38))

replayHash, outputHash, mintHash, expiryHash :: ScriptHash
replayHash = ScriptHash (bb (bytes28 0x39))
outputHash = ScriptHash (bb (bytes28 0x3a))
mintHash = ScriptHash (bb (bytes28 0x3b))
expiryHash = ScriptHash (bb (bytes28 0x3c))

threadAssetName :: TokenName
threadAssetName = TokenName (bb ("\x00\x00\x00\x06" <> bytes28 0xaa))

threadOutRef, otherOutRef, refOutRef0, refOutRef1 :: TxOutRef
threadOutRef = TxOutRef (TxId (bb (bytes32 0x55))) 0
otherOutRef = TxOutRef (TxId (bb (bytes32 0x56))) 1
refOutRef0 = TxOutRef (TxId (bb (bytes32 0x70))) 0
refOutRef1 = TxOutRef (TxId (bb (bytes32 0x71))) 0

scriptAddress :: ScriptHash -> Address
scriptAddress h = Address (ScriptCredential h) Nothing

pubKeyAddress :: PubKeyHash -> Address
pubKeyAddress pkh = Address (PubKeyCredential pkh) Nothing

stakedPubKeyAddress :: PubKeyHash -> Address
stakedPubKeyAddress pkh = Address (PubKeyCredential pkh) (Just (StakingHash (PubKeyCredential pkh)))

mkRefInput :: TxOutRef -> ScriptHash -> [(CurrencySymbol, TokenName, Integer)] -> Maybe ScriptHash -> TxInInfo
mkRefInput ref holder tokens mScript =
  TxInInfo
    { txInInfoOutRef = ref
    , txInInfoResolved =
        TxOut
          { txOutAddress = scriptAddress holder
          , txOutValue = value 2_000_000 tokens
          , txOutDatum = NoOutputDatum
          , txOutReferenceScript = mScript
          }
    }
