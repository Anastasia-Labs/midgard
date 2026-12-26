{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell specification models, verbatim Aiken goldens, and
fixture builders for K080-vt-case:

* @validation_machine/witness.encode_transaction_field_scan_witness@
* @validation_claim_v1@ (goldens verbatim from @validation-initial-state-v1-golden.test.ak@)
* @validation_case_v1@
* @validation_case_config_v1@
* @dispute_bond_v1@ (vectors from @dispute-bond-v1.test.ak@)
* @validation_case_thread_v1@
-}
module Kernels.ValidationTraceCaseModel (
  -- * Primitives & helpers
  fromHex,
  blake2b256,
  serialiseDataBS,
  boolD,
  optD,
  encodeDefiniteBytes,
  cborInt,
  h28,
  h32,
  zero32,
  outRefD,
  addrVkhD,
  addrScriptD,
  treasuryAddrModel,

  -- * MPF & counted-root models
  mpfRoot1,
  mpfRoot2,
  mpfLeafStep,
  commitCountedRootModel,
  rootMembershipD,

  -- * Trace tree models
  MachineStateSpec (..),
  machineStateD,
  defaultStateSpec,
  encodeMachineStateModel,
  hashMachineStateModel,
  traceLeafHashModel,
  traceBranchHashModel,
  traceProofD,
  buildTraceRoot,
  buildTraceProof,

  -- * Claim goldens & builders (@validation-initial-state-v1-golden.test.ak@)
  HeaderSpec (..),
  defaultHeaderSpec,
  headerD,
  headerSpecA,
  headerSpecB,
  goldenContextHeaderA,
  goldenContextHeaderB,
  minimalSpendTxId,
  minimalSpendCompact,
  minimalSpendWitnessSet,
  minimalSpendLengths,
  minimalSpendCompactInvalidValidity,
  multiRedeemerTxId,
  multiRedeemerCompact,
  multiRedeemerWitnessSet,
  multiRedeemerLengths,
  maxRedeemersTxId,
  maxRedeemersCompact,
  maxRedeemersWitnessSet,
  maxRedeemersLengths,
  forcedSpendTxId,
  forcedSpendOrderRef,
  forcedSpendCompact,
  forcedSpendWitnessSet,
  forcedSpendLengths,
  goldenMinimalSpendA_PreRoot,
  goldenMinimalSpendA_StateCbor,
  goldenMinimalSpendA_StateHash,
  goldenMinimalSpendB_PreRoot,
  goldenMinimalSpendB_StateCbor,
  goldenMinimalSpendB_StateHash,
  goldenMultiRedeemerA_PreRoot,
  goldenMultiRedeemerA_StateCbor,
  goldenMultiRedeemerA_StateHash,
  goldenMaxRedeemersA_PreRoot,
  goldenMaxRedeemersA_StateCbor,
  goldenMaxRedeemersA_StateHash,
  goldenForcedSpendA_PreRoot,
  goldenForcedSpendA_StateCbor,
  goldenForcedSpendA_StateHash,
  goldenForcedSpendB_PreRoot,
  goldenForcedSpendB_StateCbor,
  goldenForcedSpendB_StateHash,
  eventKeyWithdrawal,
  eventKeyForced,
  eventKeyL2,
  eventKeyDeposit,
  proofSourceD,
  l2TxSourceD,
  forcedInclusionTxD,
  forcedValidationSourceD,
  normalValidationSourceD,
  transitionStepD,
  eventToStepValD,
  claimWitnessD,
  witnessSetDataOf,

  -- * Independent Claim spec models
  encodeFieldScanWitnessModel,
  deriveValidationContextCborModel,
  deriveInitialStateModel,
  sourceRequiresTraceModel,

  -- * Case & Thread spec builders & models
  CaseSpec (..),
  caseD,
  openCaseSpec,
  caseNftNameModel,
  bondMarkerNameModel,
  threadTokenNameModel,
  defenseDeadlineModel,
  openCaseModel,
  defendModel,
  ThreadSpec (..),
  threadD,
  openThreadSpec,
  openThreadModel,
  closeThreadModel,
  lostDefenseReceiptModel,
  threadLeftoverAddressModel,
  caseCanCloseModel,
  caseOutcomeModel,
  challengerBondAddressModel,
  revealDefenderMidpointModel,
  revealChallengerMidpointModel,
  enterResolutionModel,
  timeoutWinnerModel,

  -- * Config & Bond builders
  caseConfigD,
  hubOracleDatumD,
  bondDatumD,
  settleWithCaseD,
  caseCloseRedeemerD,
  threadCloseRedeemerD,
  goldenTreasuryScriptHash,
) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (digitToInt)
import Data.Word (Word8)
import Midgard.Env (Env (..), preprodTesting, protocolTreasuryScriptHash)
import Midgard.FaultProof.ValidationTrace.Case (
  caseVersion,
  outcomeConvicted,
  outcomeDefenderWon,
  outcomeNoValidClaim,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  machineVersion,
  maxDisputeDurationMilliseconds,
  noRejectionCodeHash,
  phaseCanonicalDecode,
  sourceKindForced,
  sourceKindNormal,
  threadVersion,
  turnAwaitingChallenger,
  turnAwaitingOperator,
  turnReadyForOneStep,
  verdictPending,
  winnerChallengerWins,
  winnerDefenderWins,
  winnerNeitherClaimValid,
 )
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins

-- Primitives & helpers --------------------------------------------------------

fromHex :: String -> ByteString
fromHex (a : b : rest) = BS.cons (fromIntegral (digitToInt a * 16 + digitToInt b)) (fromHex rest)
fromHex _ = BS.empty

blake2b256 :: ByteString -> ByteString
blake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialiseDataBS :: Data -> ByteString
serialiseDataBS = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

boolD :: Bool -> Data
boolD False = Constr 0 []
boolD True = Constr 1 []

optD :: Maybe Data -> Data
optD Nothing = Constr 1 []
optD (Just d) = Constr 0 [d]

be :: Int -> Integer -> ByteString
be w n = BS.pack [fromInteger ((n `shiftR` (8 * i)) `mod` 256) | i <- [w - 1, w - 2 .. 0]]

encodeDefiniteBytes :: ByteString -> ByteString
encodeDefiniteBytes bs
  | n < 24 = BS.cons (fromIntegral (0x40 + n)) bs
  | n <= 0xff = BS.pack [0x58, fromIntegral n] <> bs
  | n <= 0xffff = BS.cons 0x59 (be 2 (toInteger n)) <> bs
  | otherwise = BS.cons 0x5a (be 4 (toInteger n)) <> bs
  where
    n = BS.length bs

cborInt :: Integer -> ByteString
cborInt = serialiseDataBS . I

h28 :: Word8 -> ByteString
h28 = BS.replicate 28

h32 :: Word8 -> ByteString
h32 = BS.replicate 32

zero32 :: ByteString
zero32 = h32 0

outRefD :: ByteString -> Integer -> Data
outRefD txId idx = Constr 0 [B txId, I idx]

addrVkhD :: ByteString -> Data
addrVkhD vkh = Constr 0 [Constr 0 [B vkh], Constr 1 []]

addrScriptD :: ByteString -> Data
addrScriptD sh = Constr 0 [Constr 1 [B sh], Constr 1 []]

treasuryAddrModel :: Env -> Data
treasuryAddrModel env = addrScriptD (protocolTreasuryScriptHash env)

goldenTreasuryScriptHash :: ByteString
goldenTreasuryScriptHash = fromHex "ab68ab329de629beaa7f6b56e67ed93ead3ccb7c82571c60f798fdcd"

-- MPF & counted-root models ---------------------------------------------------

mpfNull :: ByteString
mpfNull = zero32

mpfCombine :: ByteString -> ByteString -> ByteString
mpfCombine a b = blake2b256 (a <> b)

mpfNibble :: ByteString -> Int -> Int
mpfNibble bytes cursor =
  let b = fromIntegral (BS.index bytes (cursor `div` 2))
   in if even cursor then b `shiftR` 4 else b .&. 0x0f

mpfSuffix :: ByteString -> Int -> ByteString
mpfSuffix bytes cursor
  | even cursor = BS.cons 0xff (BS.drop (cursor `div` 2) bytes)
  | otherwise =
      let q = cursor `div` 2
       in BS.cons 0x10 (BS.cons (BS.index bytes q .&. 0x0f) (BS.drop (q + 1) bytes))

mpfSparse16 :: Int -> ByteString -> Int -> ByteString -> ByteString
mpfSparse16 n1 h1 n2 h2 = foldLevels [slot i | i <- [0 .. 15]]
  where
    slot i
      | i == n1 = h1
      | i == n2 = h2
      | otherwise = mpfNull
    foldLevels [r] = r
    foldLevels xs = foldLevels (pairUp xs)
    pairUp [] = []
    pairUp (a : b : rest) = mpfCombine a b : pairUp rest
    pairUp _ = error "mpfSparse16 expects power-of-two list"

commonNibbles :: ByteString -> ByteString -> Int
commonNibbles a b = go 0
  where
    go c
      | c >= 64 = error "commonNibbles: identical paths"
      | mpfNibble a c == mpfNibble b c = go (c + 1)
      | otherwise = c

mpfRoot1 :: ByteString -> ByteString -> ByteString
mpfRoot1 k v = mpfCombine (mpfSuffix (blake2b256 k) 0) (blake2b256 v)

mpfRoot2 :: (ByteString, ByteString) -> (ByteString, ByteString) -> (ByteString, Data, Data)
mpfRoot2 (k1, v1) (k2, v2) =
  let p1 = blake2b256 k1
      vh1 = blake2b256 v1
      p2 = blake2b256 k2
      vh2 = blake2b256 v2
      skip = commonNibbles p1 p2
      prefix = BS.pack [fromIntegral (mpfNibble p1 c) | c <- [0 .. skip - 1]]
      l1 = mpfCombine (mpfSuffix p1 (skip + 1)) vh1
      l2 = mpfCombine (mpfSuffix p2 (skip + 1)) vh2
      root = mpfCombine prefix (mpfSparse16 (mpfNibble p1 skip) l1 (mpfNibble p2 skip) l2)
      proof1 = Constr 2 [I (toInteger skip), B p2, B vh2]
      proof2 = Constr 2 [I (toInteger skip), B p1, B vh1]
   in (root, proof1, proof2)

mpfLeafStep :: ByteString -> ByteString -> ByteString -> Data
mpfLeafStep otherKey otherVal targetKey =
  let pOther = blake2b256 otherKey
      pTarget = blake2b256 targetKey
      skip = commonNibbles pOther pTarget
   in Constr 2 [I (toInteger skip), B pOther, B (blake2b256 otherVal)]

commitCountedRootModel :: Integer -> ByteString -> Integer -> ByteString
commitCountedRootModel domain phasRoot count
  | count == 0 && phasRoot == emptyMerkleTreeRoot = emptyMerkleTreeRoot
  | otherwise =
      blake2b256
        ("MidgardRootCountV1" <> serialiseDataBS (Constr domain []) <> phasRoot <> cborInt count)

rootMembershipD :: Integer -> ByteString -> ByteString -> Integer -> Data -> Data -> [Data] -> Data
rootMembershipD domain root phasRoot count key val proof =
  Constr 0 [Constr domain [], B root, B phasRoot, I count, key, val, List proof]

-- Trace tree models -----------------------------------------------------------

data MachineStateSpec = MachineStateSpec
  { msVersion :: Integer
  , msEventKeyHash :: ByteString
  , msTxId :: ByteString
  , msTxCommitment :: ByteString
  , msContextHash :: ByteString
  , msSourceKind :: Integer
  , msPriorLedgerRoot :: ByteString
  , msPhase :: Integer
  , msProgramCounter :: Integer
  , msWorkRoot :: ByteString
  , msCpu :: Integer
  , msMem :: Integer
  , msVerdict :: Integer
  , msRejectionCodeHash :: ByteString
  }

defaultStateSpec :: Integer -> Integer -> MachineStateSpec
defaultStateSpec phase verdict =
  MachineStateSpec
    { msVersion = machineVersion
    , msEventKeyHash = zero32
    , msTxId = zero32
    , msTxCommitment = zero32
    , msContextHash = zero32
    , msSourceKind = sourceKindNormal
    , msPriorLedgerRoot = zero32
    , msPhase = phase
    , msProgramCounter = 0
    , msWorkRoot = zero32
    , msCpu = 0
    , msMem = 0
    , msVerdict = verdict
    , msRejectionCodeHash = if verdict == 2 then h32 0xdd else noRejectionCodeHash
    }

machineStateD :: MachineStateSpec -> Data
machineStateD s =
  Constr
    0
    [ I s.msVersion
    , B s.msEventKeyHash
    , B s.msTxId
    , B s.msTxCommitment
    , B s.msContextHash
    , Constr s.msSourceKind []
    , B s.msPriorLedgerRoot
    , Constr s.msPhase []
    , I s.msProgramCounter
    , B s.msWorkRoot
    , I s.msCpu
    , I s.msMem
    , Constr s.msVerdict []
    , B s.msRejectionCodeHash
    ]

encodeMachineStateModel :: MachineStateSpec -> ByteString
encodeMachineStateModel s =
  "\x8e"
    <> cborInt s.msVersion
    <> encodeDefiniteBytes s.msEventKeyHash
    <> encodeDefiniteBytes s.msTxId
    <> encodeDefiniteBytes s.msTxCommitment
    <> encodeDefiniteBytes s.msContextHash
    <> cborInt s.msSourceKind
    <> encodeDefiniteBytes s.msPriorLedgerRoot
    <> cborInt s.msPhase
    <> cborInt s.msProgramCounter
    <> encodeDefiniteBytes s.msWorkRoot
    <> cborInt s.msCpu
    <> cborInt s.msMem
    <> cborInt s.msVerdict
    <> encodeDefiniteBytes s.msRejectionCodeHash

hashMachineStateModel :: MachineStateSpec -> ByteString
hashMachineStateModel s = blake2b256 ("MidgardValidationMachineStateV1" <> encodeMachineStateModel s)

traceLeafHashModel :: ByteString -> ByteString
traceLeafHashModel h = blake2b256 ("MidgardValidationTraceLeafV1" <> h)

traceBranchHashModel :: ByteString -> ByteString -> ByteString
traceBranchHashModel l r = blake2b256 ("MidgardValidationTraceBranchV1" <> l <> r)

traceProofD :: Integer -> ByteString -> [ByteString] -> Data
traceProofD idx h sibs = Constr 0 [I idx, B h, List (B <$> sibs)]

-- | Build full binary Merkle tree over @2^depth@ state hashes (padded with @zero32@).
buildTraceRoot :: [ByteString] -> ByteString
buildTraceRoot leaves = go (traceLeafHashModel <$> padded)
  where
    len = length leaves
    pow2 = head [p | p <- iterate (* 2) 1, p >= max 1 len]
    padded = leaves <> replicate (pow2 - len) zero32
    go [r] = r
    go xs = go (pairUp xs)
    pairUp [] = []
    pairUp (a : b : rest) = traceBranchHashModel a b : pairUp rest
    pairUp _ = error "buildTraceRoot: non-power-of-two"

buildTraceProof :: [ByteString] -> Int -> Data
buildTraceProof leaves idx =
  let len = length leaves
      pow2 = head [p | p <- iterate (* 2) 1, p >= max 1 len]
      padded = leaves <> replicate (pow2 - len) zero32
      go [_] _ = []
      go level i =
        let sibIdx = if even i then i + 1 else i - 1
            nextLevel = pairUp level
         in (level !! sibIdx) : go nextLevel (i `div` 2)
      pairUp [] = []
      pairUp (a : b : rest) = traceBranchHashModel a b : pairUp rest
      pairUp _ = error "buildTraceProof: non-power-of-two"
      sibs = go (traceLeafHashModel <$> padded) idx
   in traceProofD (toInteger idx) (padded !! idx) sibs

-- Claim goldens & builders ----------------------------------------------------

data HeaderSpec = HeaderSpec
  { hdrForcedRoot :: ByteString
  , hdrTxsRoot :: ByteString
  , hdrTraceRoot :: ByteString
  , hdrEtsRoot :: ByteString
  , hdrForcedCount :: Integer
  , hdrL2Count :: Integer
  , hdrTotalEventCount :: Integer
  , hdrTransitionStepCount :: Integer
  , hdrEndTime :: Integer
  , hdrBlockSlot :: Integer
  , hdrExpectedNetworkId :: Integer
  , hdrMinFeeA :: Integer
  , hdrMinFeeB :: Integer
  , hdrProtocolVersion :: Integer
  }

defaultHeaderSpec :: HeaderSpec
defaultHeaderSpec =
  HeaderSpec
    { hdrForcedRoot = emptyMerkleTreeRoot
    , hdrTxsRoot = emptyMerkleTreeRoot
    , hdrTraceRoot = emptyMerkleTreeRoot
    , hdrEtsRoot = emptyMerkleTreeRoot
    , hdrForcedCount = 0
    , hdrL2Count = 0
    , hdrTotalEventCount = 0
    , hdrTransitionStepCount = 0
    , hdrEndTime = 1_700_000_020_000
    , hdrBlockSlot = 86_400
    , hdrExpectedNetworkId = 1
    , hdrMinFeeA = 44
    , hdrMinFeeB = 155_381
    , hdrProtocolVersion = 1
    }

headerD :: HeaderSpec -> Data
headerD h =
  Constr
    0
    [ B emptyMerkleTreeRoot -- 0: prev_utxos_root
    , B emptyMerkleTreeRoot -- 1: utxos_root
    , B emptyMerkleTreeRoot -- 2: withdrawals_root
    , B h.hdrForcedRoot -- 3: forced_transactions_root
    , B h.hdrTxsRoot -- 4: transactions_root
    , B emptyMerkleTreeRoot -- 5: deposits_root
    , B h.hdrTraceRoot -- 6: transition_trace_root
    , B h.hdrEtsRoot -- 7: event_to_step_root
    , B emptyMerkleTreeRoot -- 8: validation_traces_root
    , I 0 -- 9: withdrawal_count
    , I h.hdrForcedCount -- 10: forced_transaction_count
    , I h.hdrL2Count -- 11: l2_transaction_count
    , I 0 -- 12: deposit_count
    , I h.hdrTotalEventCount -- 13: total_event_count
    , I h.hdrTransitionStepCount -- 14: transition_step_count
    , I 0 -- 15: validation_trace_count
    , I 0 -- 16: start_time
    , I h.hdrEndTime -- 17: end_time
    , I h.hdrBlockSlot -- 18: block_slot
    , I h.hdrExpectedNetworkId -- 19: expected_network_id
    , I h.hdrMinFeeA -- 20: min_fee_a
    , I h.hdrMinFeeB -- 21: min_fee_b
    , I 0 -- 22: total_fees
    , B (h28 0) -- 23: prev_header_hash
    , B (h28 0) -- 24: operator_vkey
    , I h.hdrProtocolVersion -- 25: protocol_version
    ]

headerSpecA :: HeaderSpec
headerSpecA = defaultHeaderSpec

headerSpecB :: HeaderSpec
headerSpecB =
  defaultHeaderSpec
    { hdrEndTime = 1_767_225_600_000
    , hdrBlockSlot = 4_294_967_296
    , hdrExpectedNetworkId = 0
    , hdrMinFeeA = 77
    , hdrMinFeeB = 1_000_000
    }

goldenContextHeaderA :: ByteString
goldenContextHeaderA =
  fromHex "9f01546d6964676172642d636f6e73656e7375732d76311b0000018bcfe5b62001182c1a00025ef51a00015180ff"

goldenContextHeaderB :: ByteString
goldenContextHeaderB =
  fromHex "9f01546d6964676172642d636f6e73656e7375732d76311b0000019b76daa80000184d1a000f42401b0000000100000000ff"

minimalSpendTxId, minimalSpendCompact, minimalSpendWitnessSet, minimalSpendLengths :: ByteString
minimalSpendTxId = fromHex "5a5f75ed79c576e48287abbbe187fdc314d04e5e5d2a5aab05404968f835f5b1"
minimalSpendCompact = fromHex "84018c58200e2116b60e68dfb2a1f3c469ee4427050922a4d46650e55abb825630557f134f582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c058201d60fec169a03c512e0ceac121cd2cd91fba4747bafe4423ea093f6829696a3c1a000298102020582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582001f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53582001f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53005820cee0bba8ada01ed45485d4dd135d9ad31c5f17f2f4e8732020bb8884513d6dfb00"
minimalSpendWitnessSet = fromHex "835820689a21cc220e27ce004c626a7604ab352e75cb87abaa0ad2c8b7ce8bff63e5f0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0"
minimalSpendLengths = fromHex "89182901182c01010101186801"

-- | Same as 'minimalSpendCompact' except trailing validity scalar is 1 (@TxIsInvalid@).
minimalSpendCompactInvalidValidity :: ByteString
minimalSpendCompactInvalidValidity = BS.init minimalSpendCompact <> "\x01"

multiRedeemerTxId, multiRedeemerCompact, multiRedeemerWitnessSet, multiRedeemerLengths :: ByteString
multiRedeemerTxId = fromHex "08dc05b804f1604a4affa513b09d61d1e83319802ab03f274ea8e92b96c535a6"
multiRedeemerCompact = fromHex "84018c58209bb6fb3ed350fab08b6fdfadeb533a6b962bd14eae3df4874adfd0bdeb50fedc582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c058200bf72da38c3ab609c833018d63926c2e49d1c9616630615293f9fba3aa52276a1a00064190201b0000018bcfe5dd30582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c05820add39a99fb384a8010eaa7014a115131712cb413043edd09aa811f9679b15be45820fb020910171e252c333a41484f565d646b727980878e959ca3aab1b8bfc6cdd4582001f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab5301582065d02b47b9507ff832dc5e5322381eb8d81b6c7f5c3560013b5fc671a9994e0200"
multiRedeemerWitnessSet = fromHex "83582018c84eb418a454e143a7e9db77844a5d2e0fe1aececfecfb1f05d91418e97de85820ae1ae090bc63fdc156c0b3b23fa4e4d03581fb0df427ab4aeae8ad615f6ec0d2582016c208f8c2e34a43adc6e459c6ac6b530201b72c118fc1fad088929e990b010a"
multiRedeemerLengths = fromHex "89185101182c0101182818d51868183e"

maxRedeemersTxId, maxRedeemersCompact, maxRedeemersWitnessSet, maxRedeemersLengths :: ByteString
maxRedeemersTxId = fromHex "4d6291bd4bec3144850f3c06430ab02209b65eff6e0bb19f36867d5b7570d59a"
maxRedeemersCompact = fromHex "84018c5820a9eec460cf55ef2a8fc2883a1e6fef3d6ecb4353b148861285d76f9a3ece5873582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c058202c84dee9ed670210154947eb4e47757879d0db6c7e1f86a1161b0ec8087ca63d1a0016e3602020582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582001f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53582001f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53005820468760a40a49d32c30b85cfe70d094b6dc37d753933b49b48a5b9bc1dde8c80e00"
maxRedeemersWitnessSet = fromHex "8358206434c5cb1bcb9774cc73ad339626266b5383cc5106bae8402704b9bee07c358f582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c05820177fa7a163857eeeed8376cb899cce44a32701e19d2a2ed73025784a207e16dc"
maxRedeemersLengths = fromHex "89182901182c010101011868198000"

forcedSpendTxId, forcedSpendCompact, forcedSpendWitnessSet, forcedSpendLengths :: ByteString
forcedSpendTxId = fromHex "b4c9a74bcd143185c3495b4601ec6b2a9e8d6d71385a37a5f9309bfdfaf81f8c"
forcedSpendCompact = fromHex "83018c582004cb77461062b5223ef6dd30f68ee4aa2919b77c5aa2b556ee0c7f1f60dd817a582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c058205693e4b563bbed40ead85291bcc83c4d9b723ccff08263fadadbf4e1cafb9da41a0002e6302020582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582001f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53582001f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab530058207d39fc0e1e3ddacdbee01fd5277aa6b43fb51edad520410ca23c3ea5694d8112"
forcedSpendWitnessSet = fromHex "835820453ca913fd9dd5d6acef62fbfdc70a22571e916190fa26780358907712ed5c44582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0"
forcedSpendLengths = fromHex "89182901182c01010101186801"

forcedSpendOrderRef :: Data
forcedSpendOrderRef = outRefD (fromHex "31383f464d545b626970777e858c939aa1a8afb6bdc4cbd2d9e0e7eef5fc030a") 3

goldenMinimalSpendA_PreRoot, goldenMinimalSpendA_StateCbor, goldenMinimalSpendA_StateHash :: ByteString
goldenMinimalSpendA_PreRoot = fromHex "dbe2e9f0f7fe050c131a21282f363d444b525960676e757c838a91989fa6adb4"
goldenMinimalSpendA_StateCbor = fromHex "8e015820aae6be2713cdd2b86d89e41617b89b0a1cadc4db8d77a6dd2c160946b1c2af8158205a5f75ed79c576e48287abbbe187fdc314d04e5e5d2a5aab05404968f835f5b15820e03409491243dd4cb4e5c7d9ba533db6d947478757ce68da618002827096b36658207cf785c458f82e2885d499081d55828fe6f3f3e4319020f70a4f6194f0c45c8e005820dbe2e9f0f7fe050c131a21282f363d444b525960676e757c838a91989fa6adb400005820da7efada13bdd5658eaa7dd1e17ff9675ed699af2c7a2b1c489d120a431b550400000058200000000000000000000000000000000000000000000000000000000000000000"
goldenMinimalSpendA_StateHash = fromHex "13f398aed79726910807d22459385fd1941819a32fdd4c6e10cd5080d257ee41"

goldenMinimalSpendB_PreRoot, goldenMinimalSpendB_StateCbor, goldenMinimalSpendB_StateHash :: ByteString
goldenMinimalSpendB_PreRoot = fromHex "fa01080f161d242b323940474e555c636a71787f868d949ba2a9b0b7bec5ccd3"
goldenMinimalSpendB_StateCbor = fromHex "8e015820aae6be2713cdd2b86d89e41617b89b0a1cadc4db8d77a6dd2c160946b1c2af8158205a5f75ed79c576e48287abbbe187fdc314d04e5e5d2a5aab05404968f835f5b15820e03409491243dd4cb4e5c7d9ba533db6d947478757ce68da618002827096b366582035f46221a8f38b4b37cde1837e2308c8c32019034fd17e7ba42680b767874172005820fa01080f161d242b323940474e555c636a71787f868d949ba2a9b0b7bec5ccd300005820213d645065fa4f4aac608ce38ba66a3602752441aac25ef268d43aa817ef677c00000058200000000000000000000000000000000000000000000000000000000000000000"
goldenMinimalSpendB_StateHash = fromHex "fced956bd025e94b7bd1e005ccadbbf25ad2f0c7544b212c5648117656c894e1"

goldenMultiRedeemerA_PreRoot, goldenMultiRedeemerA_StateCbor, goldenMultiRedeemerA_StateHash :: ByteString
goldenMultiRedeemerA_PreRoot = fromHex "1920272e353c434a51585f666d747b828990979ea5acb3bac1c8cfd6dde4ebf2"
goldenMultiRedeemerA_StateCbor = fromHex "8e0158205c5cdc7a4beeb5af1ffd58d1001f0076026c245f09888559ff20acb71c0b0433582008dc05b804f1604a4affa513b09d61d1e83319802ab03f274ea8e92b96c535a658203598b7d1d5ede3b7db41541f1f065199dcfaea9738791f2532d9b80f0e1e98a858207cf785c458f82e2885d499081d55828fe6f3f3e4319020f70a4f6194f0c45c8e0058201920272e353c434a51585f666d747b828990979ea5acb3bac1c8cfd6dde4ebf200005820c603a98aa74d0c0eabc782611e85287a0307c2efc02f2ae6b4118a6a36db994300000058200000000000000000000000000000000000000000000000000000000000000000"
goldenMultiRedeemerA_StateHash = fromHex "4716992ac0a4f7fd0889e68d3788cae9038d17a81b2fd8287a0c3010f0ea7e7c"

goldenMaxRedeemersA_PreRoot, goldenMaxRedeemersA_StateCbor, goldenMaxRedeemersA_StateHash :: ByteString
goldenMaxRedeemersA_PreRoot = fromHex "575e656c737a81888f969da4abb2b9c0c7ced5dce3eaf1f8ff060d141b222930"
goldenMaxRedeemersA_StateCbor = fromHex "8e0158201904fc7db012c36f991b2624d947b7a0b978066b1c8a5ecd1cf70b0f2e042d8958204d6291bd4bec3144850f3c06430ab02209b65eff6e0bb19f36867d5b7570d59a582085575be5d3ca8b41511a1a57e85a64c2cdfce33b8a9985d1dce71823acc40ca458207cf785c458f82e2885d499081d55828fe6f3f3e4319020f70a4f6194f0c45c8e005820575e656c737a81888f969da4abb2b9c0c7ced5dce3eaf1f8ff060d141b22293000005820703814d85d7ebbdbaed3cfa7988488c1263b779027444b2f06bd49f84a2f4c0c00000058200000000000000000000000000000000000000000000000000000000000000000"
goldenMaxRedeemersA_StateHash = fromHex "ca9546e9cf4ac863b6d2b4c5f675da7d639c6b83c8b181ef355043200ccc8344"

goldenForcedSpendA_PreRoot, goldenForcedSpendA_StateCbor, goldenForcedSpendA_StateHash :: ByteString
goldenForcedSpendA_PreRoot = fromHex "959ca3aab1b8bfc6cdd4dbe2e9f0f7fe050c131a21282f363d444b525960676e"
goldenForcedSpendA_StateCbor = fromHex "8e015820fc9a15867c56d2468ed639a93f89c87839cf72294b548cdf4205795983917dd35820b4c9a74bcd143185c3495b4601ec6b2a9e8d6d71385a37a5f9309bfdfaf81f8c5820aee2deb974473ca4cd0006b47697bd13f7407d7906a2aedef4dcbc977f07751958207cf785c458f82e2885d499081d55828fe6f3f3e4319020f70a4f6194f0c45c8e015820959ca3aab1b8bfc6cdd4dbe2e9f0f7fe050c131a21282f363d444b525960676e000058201e59e42ad18570695ba10c809678c59ae1ab95bd67447e5b2f6c03fb816fce7800000058200000000000000000000000000000000000000000000000000000000000000000"
goldenForcedSpendA_StateHash = fromHex "98c8ed18f6283fb3a9813809133ef706eaaae4c3e5ae3da3907e676977b0f16d"

goldenForcedSpendB_PreRoot, goldenForcedSpendB_StateCbor, goldenForcedSpendB_StateHash :: ByteString
goldenForcedSpendB_PreRoot = fromHex "b4bbc2c9d0d7dee5ecf3fa01080f161d242b323940474e555c636a71787f868d"
goldenForcedSpendB_StateCbor = fromHex "8e015820fc9a15867c56d2468ed639a93f89c87839cf72294b548cdf4205795983917dd35820b4c9a74bcd143185c3495b4601ec6b2a9e8d6d71385a37a5f9309bfdfaf81f8c5820aee2deb974473ca4cd0006b47697bd13f7407d7906a2aedef4dcbc977f077519582035f46221a8f38b4b37cde1837e2308c8c32019034fd17e7ba42680b767874172015820b4bbc2c9d0d7dee5ecf3fa01080f161d242b323940474e555c636a71787f868d00005820572e3ec9724cb25d82c7b34a44215a7eb0434a4df09037a910b37e7bdf9ea35f00000058200000000000000000000000000000000000000000000000000000000000000000"
goldenForcedSpendB_StateHash = fromHex "399b91bf3e6541d26238db5087784badfd693bc3f6d77483c42cf38daf1e764b"

eventKeyWithdrawal, eventKeyForced, eventKeyDeposit :: Data -> Data
eventKeyWithdrawal outRef = Constr 0 [outRef]
eventKeyForced outRef = Constr 1 [outRef]
eventKeyDeposit outRef = Constr 3 [outRef]

eventKeyL2 :: ByteString -> Data
eventKeyL2 txId = Constr 2 [B txId]

proofSourceD :: ByteString -> ByteString -> ByteString -> Data
proofSourceD c w l = Constr 0 [B c, B w, B l]

l2TxSourceD :: ByteString -> ByteString -> ByteString -> ByteString -> Data
l2TxSourceD txId c w l = Constr 0 [B txId, proofSourceD c w l]

forcedInclusionTxD :: ByteString -> ByteString -> ByteString -> ByteString -> Data -> Data
forcedInclusionTxD txId c w l verdict = Constr 0 [B txId, proofSourceD c w l, verdict]

forcedValidationSourceD :: Data -> Data
forcedValidationSourceD membership = Constr 0 [membership]

normalValidationSourceD :: Data -> Data
normalValidationSourceD membership = Constr 1 [membership]

transitionStepD :: Integer -> Integer -> Data -> Integer -> ByteString -> ByteString -> Data
transitionStepD schemaVer stepIdx eventKey phaseTag preRoot postRoot =
  Constr 0 [I schemaVer, I stepIdx, eventKey, Constr phaseTag [], B preRoot, B postRoot, I 0, I 0]

eventToStepValD :: Integer -> Integer -> Data
eventToStepValD stepIdx phaseTag = Constr 0 [I stepIdx, Constr phaseTag []]

claimWitnessD :: Integer -> Data -> Data -> Data -> Data
claimWitnessD ver tsm ets src = Constr 0 [I ver, tsm, ets, src]

witnessSetDataOf :: ByteString -> Data
witnessSetDataOf wsCbor =
  -- 83 58 20 <32> 58 20 <32> 58 20 <32>
  Constr
    0
    [ B (BS.take 32 (BS.drop 3 wsCbor))
    , B (BS.take 32 (BS.drop 37 wsCbor))
    , B (BS.take 32 (BS.drop 71 wsCbor))
    ]

-- Independent Claim spec models -----------------------------------------------

encodeFieldScanWitnessModel ::
  ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
encodeFieldScanWitnessModel c w l ctx fieldIdx itemIdx chunkIdx itemCount encLen =
  "\x89"
    <> encodeDefiniteBytes c
    <> encodeDefiniteBytes w
    <> encodeDefiniteBytes l
    <> encodeDefiniteBytes ctx
    <> cborInt fieldIdx
    <> cborInt itemIdx
    <> cborInt chunkIdx
    <> cborInt itemCount
    <> cborInt encLen

deriveValidationContextCborModel :: HeaderSpec -> ByteString
deriveValidationContextCborModel h =
  serialiseDataBS $
    List
      [ I 1
      , B "midgard-consensus-v1"
      , I h.hdrEndTime
      , I h.hdrExpectedNetworkId
      , I h.hdrMinFeeA
      , I h.hdrMinFeeB
      , I h.hdrBlockSlot
      ]

deriveInitialStateModel ::
  HeaderSpec -> Data -> Bool -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> MachineStateSpec
deriveInitialStateModel hdr eventKey isForced txId c w l preRoot =
  let ctxCbor = deriveValidationContextCborModel hdr
      domain = if isForced then "MidgardForcedTxProofSourceV1" else "MidgardNativeTxProofSourceV1"
      txComm = blake2b256 (domain <> "\x01\x83" <> encodeDefiniteBytes c <> encodeDefiniteBytes w <> encodeDefiniteBytes l)
      firstWitness = encodeFieldScanWitnessModel c w l ctxCbor 0 0 0 (-1) 0
      workRoot = blake2b256 ("MidgardValidationWorkWitnessV1\x83\x00\x00" <> serialiseDataBS (B firstWitness))
   in MachineStateSpec
        { msVersion = machineVersion
        , msEventKeyHash = blake2b256 (serialiseDataBS eventKey)
        , msTxId = txId
        , msTxCommitment = txComm
        , msContextHash = blake2b256 ("MidgardValidationContextV1" <> ctxCbor)
        , msSourceKind = if isForced then sourceKindForced else sourceKindNormal
        , msPriorLedgerRoot = preRoot
        , msPhase = phaseCanonicalDecode
        , msProgramCounter = 0
        , msWorkRoot = workRoot
        , msCpu = 0
        , msMem = 0
        , msVerdict = verdictPending
        , msRejectionCodeHash = noRejectionCodeHash
        }

sourceRequiresTraceModel :: Bool -> ByteString -> Bool
sourceRequiresTraceModel isForced redeemerHash =
  not isForced && redeemerHash /= emptyFieldCommitment

-- Case & Thread spec builders & models ----------------------------------------

data CaseSpec = CaseSpec
  { csVersion :: Integer
  , csBlockHeaderHash :: ByteString
  , csEventKey :: Data
  , csChallengerRoot :: ByteString
  , csStepCount :: Integer
  , csChallengerTerminalHash :: ByteString
  , csBountyClaimant :: ByteString
  , csAgreedInitialHash :: ByteString
  , csStartedAt :: Integer
  , csOpenThreads :: Integer
  , csDefendersRoot :: ByteString
  , csDefenderWon :: Bool
  , csNeitherClaimValid :: Bool
  }

caseD :: CaseSpec -> Data
caseD c =
  Constr
    0
    [ I c.csVersion
    , B c.csBlockHeaderHash
    , c.csEventKey
    , B c.csChallengerRoot
    , I c.csStepCount
    , B c.csChallengerTerminalHash
    , B c.csBountyClaimant
    , B c.csAgreedInitialHash
    , I c.csStartedAt
    , I c.csOpenThreads
    , B c.csDefendersRoot
    , boolD c.csDefenderWon
    , boolD c.csNeitherClaimValid
    ]

openCaseSpec :: ByteString -> Data -> ByteString -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> CaseSpec
openCaseSpec hdrHash ek chRoot stepCount chTerm prover initHash startedAt =
  CaseSpec
    { csVersion = caseVersion
    , csBlockHeaderHash = hdrHash
    , csEventKey = ek
    , csChallengerRoot = chRoot
    , csStepCount = stepCount
    , csChallengerTerminalHash = chTerm
    , csBountyClaimant = prover
    , csAgreedInitialHash = initHash
    , csStartedAt = startedAt
    , csOpenThreads = 0
    , csDefendersRoot = emptyMerkleTreeRoot
    , csDefenderWon = False
    , csNeitherClaimValid = False
    }

openCaseModel :: ByteString -> Data -> ByteString -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Data
openCaseModel hdrHash ek chRoot stepCount chTerm prover initHash startedAt =
  caseD (openCaseSpec hdrHash ek chRoot stepCount chTerm prover initHash startedAt)

caseNftNameModel :: ByteString -> Data -> Data -> ByteString
caseNftNameModel hdrHash eventKey outRef =
  blake2b256 (hdrHash <> serialiseDataBS eventKey <> serialiseDataBS outRef)

bondMarkerNameModel :: ByteString -> ByteString
bondMarkerNameModel caseId = blake2b256 ("bond" <> caseId)

threadTokenNameModel :: ByteString -> ByteString -> ByteString
threadTokenNameModel caseId vkh = blake2b256 (caseId <> vkh)

defenseDeadlineModel :: CaseSpec -> Integer
defenseDeadlineModel c = c.csStartedAt + preprodTesting.disputeSideClockMilliseconds + preprodTesting.disputeMaxValidityRangeMilliseconds

defendModel :: CaseSpec -> ByteString -> Data
defendModel c newRoot =
  optD (Just (caseD c {csOpenThreads = c.csOpenThreads + 1, csDefendersRoot = newRoot}))

data ThreadSpec = ThreadSpec
  { tsStartedAt :: Integer
  , tsDefenderVkh :: ByteString
  , tsVersion :: Integer
  , tsCaseId :: ByteString
  , tsChallengerRoot :: ByteString
  , tsDefenderRoot :: ByteString
  , tsStepCount :: Integer
  , tsLowIndex :: Integer
  , tsHighIndex :: Integer
  , tsAgreedLowHash :: ByteString
  , tsDefenderHighHash :: ByteString
  , tsChallengerHighHash :: ByteString
  , tsRound :: Integer
  , tsTurnStartedAt :: Integer
  , tsDefenderClockMs :: Integer
  , tsChallengerClockMs :: Integer
  , tsTurn :: Data
  }

threadD :: ThreadSpec -> Data
threadD t =
  Constr
    0
    [ Constr 0 [I t.tsStartedAt, B t.tsDefenderVkh]
    , I t.tsVersion
    , B t.tsCaseId
    , B t.tsChallengerRoot
    , B t.tsDefenderRoot
    , I t.tsStepCount
    , I t.tsLowIndex
    , I t.tsHighIndex
    , B t.tsAgreedLowHash
    , B t.tsDefenderHighHash
    , B t.tsChallengerHighHash
    , I t.tsRound
    , I t.tsTurnStartedAt
    , I t.tsDefenderClockMs
    , I t.tsChallengerClockMs
    , t.tsTurn
    ]

chargeModel :: Integer -> Integer -> Integer -> Integer
chargeModel clock started nowLower = clock - max 0 (nowLower - started)

nextTurnModel :: Integer -> Integer -> Data
nextTurnModel low high
  | high == low + 1 = Constr turnReadyForOneStep []
  | otherwise = Constr turnAwaitingOperator [I (low + (high - low) `div` 2)]

openThreadSpec :: CaseSpec -> ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> ThreadSpec
openThreadSpec c caseId defVkh defRoot defHighHash defTimeLower defTimeUpper =
  ThreadSpec
    { tsStartedAt = c.csStartedAt
    , tsDefenderVkh = defVkh
    , tsVersion = threadVersion
    , tsCaseId = caseId
    , tsChallengerRoot = c.csChallengerRoot
    , tsDefenderRoot = defRoot
    , tsStepCount = c.csStepCount
    , tsLowIndex = 0
    , tsHighIndex = c.csStepCount
    , tsAgreedLowHash = c.csAgreedInitialHash
    , tsDefenderHighHash = defHighHash
    , tsChallengerHighHash = c.csChallengerTerminalHash
    , tsRound = 0
    , tsTurnStartedAt = defTimeUpper
    , tsDefenderClockMs = chargeModel preprodTesting.disputeSideClockMilliseconds c.csStartedAt defTimeLower
    , tsChallengerClockMs = preprodTesting.disputeSideClockMilliseconds
    , tsTurn =
        if c.csStepCount == 1
          then Constr turnReadyForOneStep []
          else Constr turnAwaitingOperator [I (c.csStepCount `div` 2)]
    }

openThreadModel :: CaseSpec -> ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Data
openThreadModel c caseId defVkh defRoot defHighHash defTimeLower defTimeUpper =
  threadD (openThreadSpec c caseId defVkh defRoot defHighHash defTimeLower defTimeUpper)

closeThreadModel :: CaseSpec -> Integer -> Data
closeThreadModel c outcomeTag =
  caseD
    c
      { csOpenThreads = c.csOpenThreads - 1
      , csDefenderWon = c.csDefenderWon || outcomeTag == winnerDefenderWins
      , csNeitherClaimValid = c.csNeitherClaimValid || outcomeTag == winnerNeitherClaimValid
      }

lostDefenseReceiptModel :: CaseSpec -> ByteString -> ByteString -> Integer -> Data
lostDefenseReceiptModel c caseId defVkh outcomeTag
  | outcomeTag == winnerDefenderWins = optD Nothing
  | otherwise =
      optD $
        Just $
          Constr 0 [B caseId, B defVkh, Constr outcomeTag [], B c.csBountyClaimant]

threadLeftoverAddressModel :: CaseSpec -> ByteString -> Integer -> Data
threadLeftoverAddressModel c defVkh outcomeTag
  | outcomeTag == winnerDefenderWins = addrVkhD defVkh
  | outcomeTag == winnerChallengerWins = addrVkhD c.csBountyClaimant
  | otherwise = treasuryAddrModel preprodTesting

caseCanCloseModel :: CaseSpec -> Integer -> Bool
caseCanCloseModel c nowLower
  | c.csOpenThreads == 0 = c.csDefenderWon || nowLower > defenseDeadlineModel c
  | otherwise = nowLower > c.csStartedAt + maxDisputeDurationMilliseconds preprodTesting

caseOutcomeModel :: CaseSpec -> Data
caseOutcomeModel c
  | c.csDefenderWon || c.csOpenThreads > 0 = Constr outcomeDefenderWon []
  | c.csNeitherClaimValid = Constr outcomeNoValidClaim []
  | otherwise = Constr outcomeConvicted []

challengerBondAddressModel :: CaseSpec -> Data
challengerBondAddressModel c
  | c.csDefenderWon || c.csOpenThreads > 0 || c.csNeitherClaimValid = treasuryAddrModel preprodTesting
  | otherwise = addrVkhD c.csBountyClaimant

revealDefenderMidpointModel :: ThreadSpec -> Integer -> ByteString -> Integer -> Integer -> ThreadSpec
revealDefenderMidpointModel t midpoint proofHash lower upper =
  t
    { tsTurnStartedAt = upper
    , tsDefenderClockMs = chargeModel t.tsDefenderClockMs t.tsTurnStartedAt lower
    , tsTurn = Constr turnAwaitingChallenger [I midpoint, B proofHash]
    }

revealChallengerMidpointModel :: ThreadSpec -> Integer -> ByteString -> ByteString -> Integer -> Integer -> ThreadSpec
revealChallengerMidpointModel t midpoint opMidHash chMidHash lower upper =
  let agrees = opMidHash == chMidHash
      nextLow = if agrees then midpoint else t.tsLowIndex
      nextHigh = if agrees then t.tsHighIndex else midpoint
   in t
        { tsLowIndex = nextLow
        , tsHighIndex = nextHigh
        , tsAgreedLowHash = if agrees then chMidHash else t.tsAgreedLowHash
        , tsDefenderHighHash = if agrees then t.tsDefenderHighHash else opMidHash
        , tsChallengerHighHash = if agrees then t.tsChallengerHighHash else chMidHash
        , tsRound = t.tsRound + 1
        , tsTurnStartedAt = upper
        , tsChallengerClockMs = chargeModel t.tsChallengerClockMs t.tsTurnStartedAt lower
        , tsTurn = nextTurnModel nextLow nextHigh
        }

enterResolutionModel :: ThreadSpec -> Integer -> Integer -> ThreadSpec
enterResolutionModel t lower upper =
  t
    { tsTurnStartedAt = upper
    , tsChallengerClockMs = chargeModel t.tsChallengerClockMs t.tsTurnStartedAt lower
    }

timeoutWinnerModel :: ThreadSpec -> Data
timeoutWinnerModel t = case t.tsTurn of
  Constr tag _ | tag == turnAwaitingOperator -> Constr winnerChallengerWins []
  _ -> Constr winnerDefenderWins []

-- Config & Bond builders ------------------------------------------------------

caseConfigD :: [ByteString] -> Data
caseConfigD hashes = Constr 0 (B <$> hashes)

-- | 24-field @hub_oracle.Datum@ with @active_operators@ at index 1, @fraud_proof@
-- policy at index 6, and @fraud_proof_addr@ at index 16.
hubOracleDatumD :: ByteString -> ByteString -> Data -> Data
hubOracleDatumD activeOpsPolicy fpPolicy fpAddr =
  let dummyP = B (h28 0xee)
      dummyA = addrScriptD (h28 0xef)
   in Constr
        0
        [ dummyP -- 0: registered_operators
        , B activeOpsPolicy -- 1: active_operators
        , dummyP -- 2: retired_operators
        , dummyP -- 3: scheduler
        , dummyP -- 4: state_queue
        , dummyP -- 5: fraud_proof_catalogue
        , B fpPolicy -- 6: fraud_proof
        , dummyP -- 7: deposit
        , dummyP -- 8: withdrawal
        , dummyP -- 9: tx_order
        , dummyA -- 10: registered_operators_addr
        , dummyA -- 11: active_operators_addr
        , dummyA -- 12: retired_operators_addr
        , dummyA -- 13: scheduler_addr
        , dummyA -- 14: state_queue_addr
        , dummyA -- 15: fraud_proof_catalogue_addr
        , fpAddr -- 16: fraud_proof_addr
        , dummyA -- 17: deposit_addr
        , dummyA -- 18: withdrawal_addr
        , dummyA -- 19: tx_order_addr
        , dummyA -- 20: reserve_addr
        , dummyP -- 21: reserve_observer
        , dummyP -- 22: fee_accounts
        , dummyA -- 23: fee_accounts_addr
        ]

bondDatumD :: ByteString -> ByteString -> ByteString -> Data
bondDatumD hdrHash prover caseId = Constr 0 [B hdrHash, B prover, B caseId]

settleWithCaseD :: Integer -> Data
settleWithCaseD caseInputIdx = Constr 0 [I caseInputIdx]

caseCloseRedeemerD :: Integer -> Integer -> Integer -> Data
caseCloseRedeemerD bondIn bondOut remOut = Constr 3 [I bondIn, I bondOut, I remOut]

threadCloseRedeemerD :: Integer -> Integer -> Integer -> ByteString -> Data
threadCloseRedeemerD caseOut threadIn outcomeTag defVkh =
  Constr 2 [I caseOut, I threadIn, Constr outcomeTag [], B defVkh]
