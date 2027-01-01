{-# LANGUAGE DuplicateRecordFields #-}

{- | Shared fixtures for fault-proof families built on
@proof_thread_substrate_v1@ (@AcceptedSource | ForcedSource@, canonical
@VerdictSubjectV1@, single-leaf forced-transaction MPF membership, field
openings, field-grammar certificates, and a real Ed25519 signature over the
default transaction body).
-}
module Validators.FaultProofs.SubjectFixture (
  -- * Low-level bytes & hashing
  hex,
  hash28,
  blake224,
  serialise,
  h32,
  cs,
  tn,
  symbolBytes,
  scriptAddress,
  emptyRoot,
  singleLeafRoot,
  countedRoot,
  boolD,
  merkle16Branch,
  nibAt,

  -- * Crypto vectors for 'baseBody'
  baseTxIdExpected,
  validVkey,
  validVkeyHash,
  validSig,
  badSig,
  otherVkey,
  otherVkeyHash,

  -- * Native transaction fixtures
  BodySpec (..),
  baseBody,
  TxFixture (..),
  mkTxFixture,
  inputItem,
  outputItem,
  witnessItem,
  emptySih,
  nonEmptySih,

  -- * Block header, thread & L1 transactions
  nextHash,
  terminalHash,
  scanHash,
  hubHash,
  sqHash,
  ownScript,
  fpPolicy,
  grammarPolicy,
  threadCs,
  threadLovelace,
  hubRef,
  blockRef,
  hubRefIn,
  blockRefIn,
  rawRef,
  grammarRef,
  step1Params,
  protocolPolicy,
  protocolRef,
  protocolRefWithSlots,
  timedForcedContinueTx,
  step2FinalParams,
  threadNameFor,
  threadOut,
  threadIn,
  nextOut,
  mkContTx,
  contEdit,
  phasPurpose,
  chunkPurpose,
  position,
  inputAt,
  outputAtAddr,
  refAtIdx,
  redeemerAt,
  spend,
  prover,
  acceptedContinueRed,

  -- * Subjects, sources & openings
  acceptedSubject,
  forcedSubject,
  acceptedSourceArg,
  forcedSourceArg,
  forcedLeaf,
  forcedMembership,
  bodyOpening,
  witnessOpening,
  grammarCertOut,
  headerDataFor,
  acceptedBlockTx,
  acceptedChunkedBlockTx,
  forcedContinueTx,
  finalizeBaseTx,
  finalizeChecks,
) where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Data.Word (Word8)
import Kernels.NativeTxSupport (arrayHeader, be, blake, encItem, fieldOf)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.Lib.NativeTx.FieldGrammarCertification (fieldGrammarCertificateAssetName)
import Midgard.Lib.ScriptLanguageViews (emptyScriptIntegrityHash)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Testing.Differential (Case (..), Expect (..))
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  lateIn,
  none,
  ownRef,
  prover,
  refAt,
  roles,
  some,
  stepDatum,
  threadLovelace,
  wallet,
  walletIn,
  walletOut,
 )

-- Low-level bytes & hashing ---------------------------------------------------

hex :: String -> ByteString
hex = BS.pack . go
  where
    go (a : b : rest) = fromIntegral (digit a * 16 + digit b) : go rest
    go _ = []
    digit c = length (takeWhile (/= c) "0123456789abcdef")

hash28 :: Word8 -> ByteString
hash28 = bytes 28

blake224 :: ByteString -> ByteString
blake224 = fromBuiltin . Builtins.blake2b_224 . toBuiltin

serialise :: Data -> ByteString
serialise = fromBuiltin . Builtins.serialiseData . dataToBuiltinData

h32 :: ByteString -> ByteString
h32 b = "\x58\x20" <> b

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tn :: ByteString -> TokenName
tn = TokenName . toBuiltin

symbolBytes :: CurrencySymbol -> ByteString
symbolBytes (CurrencySymbol c) = fromBuiltin c

scriptAddress :: ByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

emptyRoot :: ByteString
emptyRoot = blake ""

singleLeafRoot :: ByteString -> ByteString -> ByteString
singleLeafRoot k v = blake (BS.cons 0xff (blake k) <> blake v)

countedRoot :: Integer -> ByteString -> Integer -> ByteString
countedRoot dom r n
  | n == 0 && r == emptyRoot = emptyRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialise (Constr dom []) <> r <> serialise (I n))

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

nibAt :: ByteString -> Int -> Int
nibAt bs i =
  let b = fromIntegral (BS.index bs (i `div` 2))
   in if even i then b `div` 16 else b `mod` 16

merkle16Branch :: Int -> ByteString -> ByteString -> ByteString
merkle16Branch nibble node neighbors =
  let s8 = BS.take 32 neighbors
      s4 = BS.take 32 (BS.drop 32 neighbors)
      s2 = BS.take 32 (BS.drop 64 neighbors)
      s1 = BS.take 32 (BS.drop 96 neighbors)
      comb a b = blake (a <> b)
      side b n s = if b then comb s n else comb n s
      pair = side (testBit nibble 0) node s1
      four = side (testBit nibble 1) pair s2
      eight = side (testBit nibble 2) four s4
   in side (testBit nibble 3) eight s8

-- Crypto vectors for 'baseBody' -----------------------------------------------

baseTxIdExpected, validVkey, validVkeyHash, validSig, badSig, otherVkey, otherVkeyHash :: ByteString
baseTxIdExpected = hex "17254250e7e2528ac6e1082cdca0a6b66a8e8a059fb0ed863f2889d8836bf234"
validVkey = hex "2152f8d19b791d24453242e15f2eab6cb7cffa7b6a5ed30097960e069881db12"
validVkeyHash = hex "93c191b1094746961f6f00fba27f3d8eff6a66490baf806d4e179fd8"
validSig = hex "1143108b009d036ee4e5c421e7128f40b76a411cfb8a084fd8dd9583bf11e45239d920fa704e664947bae5accc92f37815556f23ab62d5a1b8646dc196c34701"
badSig = bytes 64 0x99
otherVkey = bytes 32 0x77
otherVkeyHash = blake224 otherVkey

-- Native transaction fixtures -------------------------------------------------

inputItem :: ByteString -> Integer -> ByteString
inputItem tid index = "\x82\x58\x20" <> tid <> "\x19" <> be 2 index

-- | 29-byte enterprise address output: @protected@ (bit 3), @paymentIsScript@ (type 7 vs 6), @networkId@ (0..7).
outputItem :: Bool -> Bool -> Word8 -> ByteString -> ByteString
outputItem prot isScript netId payHash =
  let hdr = (if isScript then 0x70 else 0x60) + (if prot then 0x08 else 0x00) + netId
   in "\xa2\x00\x58\x1d" <> BS.singleton hdr <> payHash <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0"

witnessItem :: ByteString -> ByteString -> ByteString
witnessItem vk sig = "\x82\x58\x20" <> vk <> "\x58\x40" <> sig

emptySih, nonEmptySih :: ByteString
emptySih = emptyScriptIntegrityHash
nonEmptySih = bytes 32 0xee

cborUint :: Integer -> ByteString
cborUint n
  | n < 0 = error "cborUint negative"
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = "\x19" <> be 2 n
  | n < 4_294_967_296 = "\x1a" <> be 4 n
  | otherwise = "\x1b" <> be 8 n

cborBound :: Integer -> ByteString
cborBound (-1) = "\x20"
cborBound n = cborUint n

data BodySpec = BodySpec
  { bInputs :: [ByteString]
  , bRefInputs :: [ByteString]
  , bOutputs :: [ByteString]
  , bFee :: Integer
  , bStart :: Integer
  , bEnd :: Integer
  , bObservers :: [ByteString]
  , bSigners :: [ByteString]
  , bMint :: [ByteString]
  , bScriptIntegrityHash :: ByteString
  , bAuxHash :: ByteString
  , bNetworkId :: Integer
  , bScriptWits :: [ByteString]
  , bAddrWits :: [ByteString]
  , bRedeemers :: [ByteString]
  , bValidityCode :: Word8
  }

baseBody :: BodySpec
baseBody =
  BodySpec
    { bInputs = [inputItem (bytes 32 0x11) 0]
    , bRefInputs = []
    , bOutputs = [outputItem False False 0 (bytes 28 0x21)]
    , bFee = 200_000
    , bStart = -1
    , bEnd = -1
    , bObservers = []
    , bSigners = []
    , bMint = []
    , bScriptIntegrityHash = emptySih
    , bAuxHash = bytes 32 0x00
    , bNetworkId = 0
    , bScriptWits = []
    , bAddrWits = [witnessItem validVkey validSig]
    , bRedeemers = []
    , bValidityCode = 0
    }

data TxFixture = TxFixture
  { tfSpec :: BodySpec
  , tfFields :: [ByteString]
  -- ^ all 9 §5.1 field preimages in index order 0..8
  , tfBodyData :: Data
  , tfTxId :: ByteString
  , tfWitnessSetCbor :: ByteString
  , tfWitnessSetData :: Data
  , tfWitnessSetHash :: ByteString
  , tfLengthsCbor :: ByteString
  , tfCompactNormal :: ByteString
  , tfCompactForced :: ByteString
  , tfForcedCompactData :: Data
  , tfNormalSource :: ByteString
  }

mkTxFixture :: BodySpec -> TxFixture
mkTxFixture s =
  let f0 = fieldOf s.bInputs
      f1 = fieldOf s.bRefInputs
      f2 = fieldOf s.bOutputs
      f3 = fieldOf s.bObservers
      f4 = fieldOf s.bSigners
      f5 = fieldOf s.bMint
      f6 = fieldOf s.bScriptWits
      f7 = fieldOf s.bAddrWits
      f8 = fieldOf s.bRedeemers
      fs = [f0, f1, f2, f3, f4, f5, f6, f7, f8]
      hs = blake <$> fs
      bodyCbor =
        "\x8c"
          <> h32 (hs !! 0)
          <> h32 (hs !! 1)
          <> h32 (hs !! 2)
          <> cborUint s.bFee
          <> cborBound s.bStart
          <> cborBound s.bEnd
          <> h32 (hs !! 3)
          <> h32 (hs !! 4)
          <> h32 (hs !! 5)
          <> h32 s.bScriptIntegrityHash
          <> h32 s.bAuxHash
          <> cborUint s.bNetworkId
      bodyData =
        Constr
          0
          [ B (hs !! 0)
          , B (hs !! 1)
          , B (hs !! 2)
          , I s.bFee
          , I s.bStart
          , I s.bEnd
          , B (hs !! 3)
          , B (hs !! 4)
          , B (hs !! 5)
          , B s.bScriptIntegrityHash
          , B s.bAuxHash
          , I s.bNetworkId
          ]
      tid = blake ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
      -- Witness set compact: [addr_tx_wits_hash (field 7), script_tx_wits_hash (field 6), redeemer_tx_wits_hash (field 8)]
      wsCbor = "\x83" <> h32 (hs !! 7) <> h32 (hs !! 6) <> h32 (hs !! 8)
      wsData = Constr 0 [B (hs !! 7), B (hs !! 6), B (hs !! 8)]
      wsHash = blake wsCbor
      lensCbor = "\x89" <> mconcat (cborUint . toInteger . BS.length <$> fs)
      compactNormal = "\x84\x01" <> bodyCbor <> h32 wsHash <> BS.singleton s.bValidityCode
      compactForced = "\x83\x01" <> bodyCbor <> h32 wsHash
      forcedCompactData = Constr 0 [bodyData, B wsHash]
      normalSource = serialise (Constr 0 [B tid, Constr 0 [B compactNormal, B wsCbor, B lensCbor]])
   in TxFixture
        { tfSpec = s
        , tfFields = fs
        , tfBodyData = bodyData
        , tfTxId = tid
        , tfWitnessSetCbor = wsCbor
        , tfWitnessSetData = wsData
        , tfWitnessSetHash = wsHash
        , tfLengthsCbor = lensCbor
        , tfCompactNormal = compactNormal
        , tfCompactForced = compactForced
        , tfForcedCompactData = forcedCompactData
        , tfNormalSource = normalSource
        }

-- Roles, refs & helpers -------------------------------------------------------

nextHash, terminalHash, scanHash, hubHash, sqHash, ownScript, fpPolicy, grammarPolicy :: ByteString
nextHash = hash28 0x53
terminalHash = hash28 0x54
scanHash = hash28 0x55
hubHash = hash28 0x11
sqHash = hash28 0x22
ownScript = hash28 0x5c
fpPolicy = hash28 0x33
grammarPolicy = hash28 0x34

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

hubRef, blockRef, rawRef, grammarRef :: TxOutRef
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0
rawRef = refAt 0x46 0
grammarRef = refAt 0x47 0

protocolPolicy :: ByteString
protocolPolicy = bytes 28 0x85

protocolRef :: Integer -> Integer -> TxInInfo
protocolRef a b = protocolRefWithSlots a b (Constr 0 [I 1_699_999_999_001, I 86_400, I 1_000])

protocolRefWithSlots :: Integer -> Integer -> Data -> TxInInfo
protocolRefWithSlots a b slots =
  let key = B (bytes 28 0x86)
      datum = Constr 0 [key, Constr 0 [List [key], I 1], I a, I b, none, slots, Constr 0 [key], none]
      assets = value 3_000_000 [(cs protocolPolicy, tn "MIDGARD_PROTOCOL_PARAMS", 1)]
   in TxInInfo (refAt 0xfe 0) (TxOut (scriptAddress protocolPolicy) assets (inline datum) Nothing)

step1Params :: CurrencySymbol -> [Data]
step1Params thread = [B nextHash, B (symbolBytes thread), B hubHash]

step2FinalParams :: Roles -> [Data]
step2FinalParams r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy), B fpPolicy]

threadNameFor :: [Word8] -> Data -> ByteString
threadNameFor cat4 header = BS.pack cat4 <> blake224 (serialise header)

threadOut :: ByteString -> ByteString -> Data -> TxOut
threadOut at name d = TxOut (scriptAddress at) (value threadLovelace [(threadCs, tn name, 1)]) (inline d) Nothing

threadIn :: ByteString -> Data -> TxInInfo
threadIn name = TxInInfo ownRef . threadOut ownScript name

nextOut :: ByteString -> ByteString -> Data -> TxOut
nextOut at name = threadOut at name

mkContTx :: ByteString -> ByteString -> Data -> Data -> Tx
mkContTx dest name inSt outSt =
  emptyTx
    { inputs = [threadIn name (stepDatum (some inSt))]
    , outputs = [nextOut dest name (stepDatum (some outSt))]
    , signatories = [prover]
    }

contEdit :: ByteString -> (Integer -> Integer -> Data) -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
contEdit targetH mk edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress targetH) tx)
   in mk i o

position :: Eq a => a -> [a] -> Integer
position x xs = maybe (error "not in the list") toInteger (elemIndex x xs)

inputAt :: Tx -> Integer
inputAt tx = position ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx))

outputAtAddr :: Address -> Tx -> Integer
outputAtAddr at tx = maybe 0 toInteger (findIndex (\o -> txOutAddress o == at) tx.outputs)

refAtIdx :: Tx -> TxOutRef -> Integer
refAtIdx tx r = position r (txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx))

redeemerAt :: Tx -> ScriptPurpose -> Integer
redeemerAt tx p = position p (fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx {redeemers = (Spending ownRef, I 0) : tx.redeemers})))

spend :: [Data] -> String -> Expect -> Tx -> Data -> Case
spend parameters label expect tx redeemer =
  Case
    { name = label
    , params = parameters
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
    , expect
    }

-- Subjects, sources & openings ------------------------------------------------

acceptedSubject :: ByteString -> Data
acceptedSubject tid = Constr 0 [I 1, I 0, I 0, B tid, B "", none]

forcedSubject :: ByteString -> ByteString -> Maybe Data -> Data
forcedSubject tid srcKey = \case
  Nothing -> Constr 0 [I 1, I 0, I 1, B tid, B srcKey, none]
  Just r -> Constr 0 [I 1, I 1, I 1, B tid, B srcKey, some r]

acceptedSourceArg :: Data -> Data
acceptedSourceArg inclusion = Constr 0 [inclusion]

forcedSourceArg :: Integer -> Integer -> Data -> Data -> Data
forcedSourceArg inIdx outIdx header membership = Constr 1 [I inIdx, I outIdx, header, membership]

forcedLeaf :: TxFixture -> Maybe Data -> Data
forcedLeaf tf mReason =
  let verdict = case mReason of
        Nothing -> Constr 0 []
        Just r -> Constr 1 [r]
   in Constr 0 [B tf.tfTxId, Constr 0 [B tf.tfCompactForced, B tf.tfWitnessSetCbor, B tf.tfLengthsCbor], verdict]

forcedMembership :: Data -> Data -> (ByteString, Data)
forcedMembership keyData leafData =
  let phasRoot = singleLeafRoot (serialise keyData) (serialise leafData)
   in (phasRoot, Constr 0 [B phasRoot, keyData, leafData, List []])

bodyOpening :: ByteString -> Data -> Data
bodyOpening compact carriage = Constr 0 [B compact, carriage]

witnessOpening :: ByteString -> Data -> Data -> Data
witnessOpening compact wsData carriage = Constr 1 [B compact, wsData, carriage]

-- | Complete 'FieldGrammarCertificateV1' output carrying one token of 'grammarPolicy'.
grammarCertOut :: ByteString -> Integer -> [ByteString] -> TxOut
grammarCertOut tid fieldIdx items =
  let bytesAll = fieldOf items
      hdrLen = BS.length (arrayHeader (length items))
      itemLens = BS.length . encItem <$> items
      offs = scanl (+) hdrLen itemLens
      waypoints = mconcat [be 2 (toInteger o) | (i, o) <- zip [0 :: Int ..] offs, i `mod` 16 == 0]
      datum =
        Constr
          1
          [ B (bytes 28 0xab)
          , B tid
          , I fieldIdx
          , B (blake bytesAll)
          , I (toInteger (BS.length bytesAll))
          , I (toInteger (length items))
          , B waypoints
          ]
   in TxOut
        (scriptAddress grammarPolicy)
        (value 2_000_000 [(cs grammarPolicy, tn fieldGrammarCertificateAssetName, 1)])
        (inline datum)
        Nothing

-- | Block 'HeaderV1' with custom tx root, forced root, and source counts.
headerDataFor :: ByteString -> Integer -> ByteString -> Integer -> Data
headerDataFor txPhasRoot txCount forcedPhasRoot forcedCount =
  Constr
    0
    [ B emptyRoot -- 0 prev_utxos_root
    , B emptyRoot -- 1 utxos_root
    , B emptyRoot -- 2 withdrawals_root
    , B (countedRoot 1 forcedPhasRoot forcedCount) -- 3 forced_transactions_root
    , B (countedRoot 2 txPhasRoot txCount) -- 4 transactions_root
    , B emptyRoot -- 5 deposits_root
    , B emptyRoot -- 6 transition_trace_root
    , B emptyRoot -- 7 event_to_step_root
    , I 0 -- 8 withdrawal_count
    , I forcedCount -- 9 forced_transaction_count
    , I txCount -- 10 l2_transaction_count
    , I 0 -- 11 deposit_count
    , I 1_000 -- 12 start_time
    , I 2_000 -- 13 end_time
    , I 0 -- 14 total_fees
    , B (hash28 0x00) -- 15 prev_header_hash
    , B (hash28 0x01) -- 16 operator_vkey
    ]

hubRefIn :: TxInInfo
hubRefIn =
  TxInInfo hubRef $
    TxOut
      (scriptAddress hubHash)
      (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)])
      (inline (Constr 0 hubFields))
      Nothing
  where
    misc = hash28 0x58
    hubFields =
      fmap B [misc, misc, misc, misc, sqHash, misc, misc, misc, misc, misc]
        <> replicate 11 (toData (scriptAddress misc))
        <> [B misc, B misc, toData (scriptAddress misc)]

blockRefIn :: Data -> TxInInfo
blockRefIn header =
  let hHash = blake224 (serialise header)
   in TxInInfo blockRef $
        TxOut
          (scriptAddress sqHash)
          (value 2_000_000 [(cs sqHash, tn ("MBLC" <> hHash), 1)])
          (inline (Constr 0 [Constr 1 [Constr 0 [header, I 1_700_000_000_000, B (bytes 32 0xdc), none, none]], none]))
          Nothing

phasPurpose, chunkPurpose :: ScriptPurpose
phasPurpose = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)))
chunkPurpose = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)))

-- | L1 tx + direct @RedeemerCarriedInclusion@ carriage for @AcceptedSource@.
acceptedBlockTx :: [Word8] -> Data -> TxFixture -> ByteString -> Data -> Data -> (Tx, Data)
acceptedBlockTx cat4 header tf txPhasRoot inputState outState =
  let name = threadNameFor cat4 header
      tx =
        emptyTx
          { inputs = [threadIn name (stepDatum inputState)]
          , referenceInputs = [hubRefIn, blockRefIn header]
          , outputs = [nextOut nextHash name (stepDatum (some outState))]
          , signatories = [prover]
          , withdrawals = [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)), 0)]
          , redeemers = [(phasPurpose, List [B txPhasRoot, B tf.tfTxId, B tf.tfNormalSource, List []])]
          }
      inclusion =
        Constr
          0
          [ Constr
              0
              [ I (inputAt tx)
              , I (outputAtAddr (scriptAddress nextHash) tx)
              , I (refAtIdx tx hubRef)
              , I (refAtIdx tx blockRef)
              , B tf.tfTxId
              , B tf.tfNormalSource
              , B txPhasRoot
              , List []
              ]
          ]
   in (tx, inclusion)

-- | L1 tx + @PublishedChunkInclusion@ carriage for @AcceptedSource@.
acceptedChunkedBlockTx :: [Word8] -> Data -> TxFixture -> ByteString -> Data -> Data -> (Tx, Data)
acceptedChunkedBlockTx cat4 header tf txPhasRoot inputState outState =
  let name = threadNameFor cat4 header
      indices = List [I 2, I 3]
      claim = Constr 0 [Constr 0 [], B txPhasRoot, B tf.tfTxId, B (blake tf.tfNormalSource), indices]
      tx =
        emptyTx
          { inputs = [threadIn name (stepDatum inputState)]
          , referenceInputs = [hubRefIn, blockRefIn header]
          , outputs = [nextOut nextHash name (stepDatum (some outState))]
          , signatories = [prover]
          , withdrawals = [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)), 0)]
          , redeemers = [(chunkPurpose, claim)]
          }
      inclusion =
        Constr
          1
          [ Constr
              0
              [ I (inputAt tx)
              , I (outputAtAddr (scriptAddress nextHash) tx)
              , I (refAtIdx tx hubRef)
              , I (refAtIdx tx blockRef)
              , B tf.tfTxId
              , B tf.tfNormalSource
              , B txPhasRoot
              , indices
              ]
          ]
   in (tx, inclusion)

-- | L1 tx + @ForcedSource@ for step-01.
timedForcedContinueTx :: [Word8] -> Data -> Data -> Data -> Data -> (Tx, Data)
timedForcedContinueTx cat4 header membership inputState outState =
  let (tx, _) = forcedContinueTx cat4 header membership inputState outState
      src = Constr 1 [I (inputAt tx), I (outputAtAddr (scriptAddress nextHash) tx), I 0, I 1, membership]
   in (tx {referenceInputs = [hubRefIn, blockRefIn header]}, src)

forcedContinueTx :: [Word8] -> Data -> Data -> Data -> Data -> (Tx, Data)
forcedContinueTx cat4 header membership inputState outState =
  let name = threadNameFor cat4 header
      tx =
        emptyTx
          { inputs = [threadIn name (stepDatum inputState)]
          , outputs = [nextOut nextHash name (stepDatum (some outState))]
          , signatories = [prover]
          }
      src = forcedSourceArg (inputAt tx) (outputAtAddr (scriptAddress nextHash) tx) header membership
   in (tx, src)

-- | Redeemer builder for 'continueCases' on an @AcceptedSource@ step-01.
acceptedContinueRed :: TxFixture -> ByteString -> (Data -> Data) -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
acceptedContinueRed tf txPhasRoot wrapArgs edit tx =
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
              , B tf.tfTxId
              , B tf.tfNormalSource
              , B txPhasRoot
              , List []
              ]
          ]
   in wrapArgs (acceptedSourceArg incl)

-- | Base L1 transaction for a finalizer step-02 (burn thread, mint fraud proof).
finalizeBaseTx :: ByteString -> Data -> [TxInInfo] -> Tx
finalizeBaseTx name state refs =
  let proofOut = TxOut roles.proofAddress (value threadLovelace [(roles.proofPolicy, tn name, 1)]) (inline (Constr 0 [B (fromBuiltin (getPubKeyHash prover))])) Nothing
      tx =
        emptyTx
          { inputs = [threadIn name (stepDatum state)]
          , referenceInputs = refs
          , outputs = [proofOut]
          , mint = [(roles.threadPolicy, tn name, -1), (roles.proofPolicy, tn name, 1)]
          , redeemers =
              [ (Minting roles.threadPolicy, Constr 1 [B name])
              , (Minting roles.proofPolicy, I 0)
              ]
          }
      prRed = Constr 0 [B name, I (redeemerAt tx (Minting roles.threadPolicy))]
   in tx {redeemers = (Minting roles.proofPolicy, prRed) : [x | x <- tx.redeemers, fst x /= Minting roles.proofPolicy]}

-- | Standard finalize skeleton checks (extra inputs/outputs, missing proof mint, wrong proof address, wrong burn).
finalizeChecks :: [Data] -> ByteString -> Data -> [TxInInfo] -> (Integer -> Integer -> Integer -> Data) -> [Case]
finalizeChecks params name state refs mkRed =
  let base = finalizeBaseTx name state refs
      run label expect tx =
        spend params label expect tx (mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)))
      extraTx =
        base
          { inputs = walletIn : base.inputs <> [lateIn]
          , outputs = walletOut : base.outputs
          }
      wrongAddrTx =
        base
          { outputs = [TxOut wallet (value threadLovelace [(roles.proofPolicy, tn name, 1)]) (inline (Constr 0 [B (fromBuiltin (getPubKeyHash prover))])) Nothing]
          }
      noMintTx =
        base
          { mint = [(roles.threadPolicy, tn name, -1)]
          , redeemers = [(Minting roles.threadPolicy, Constr 2 [B name])]
          }
      lessAdaTx =
        base
          { outputs = [TxOut roles.proofAddress (value (threadLovelace - 1) [(roles.proofPolicy, tn name, 1)]) (inline (Constr 0 [B (fromBuiltin (getPubKeyHash prover))])) Nothing]
          }
   in [ run "finalize: among other inputs and outputs" Accept extraTx
      , spend params "finalize: proof output at wrong address" Reject wrongAddrTx (mkRed (inputAt wrongAddrTx) 0 (redeemerAt wrongAddrTx (Minting roles.proofPolicy)))
      , spend params "finalize: missing proof mint redeemer" Reject noMintTx (mkRed (inputAt noMintTx) 0 0)
      , run "finalize: lovelace removed from proof output" Reject lessAdaTx
      , spend params "finalize: thread with no state" Reject (finalizeBaseTx name none refs) (mkRed 0 0 (redeemerAt base (Minting roles.proofPolicy)))
      ]
