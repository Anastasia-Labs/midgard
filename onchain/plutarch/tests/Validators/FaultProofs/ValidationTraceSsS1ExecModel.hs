{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Self-contained independent Haskell golden fixtures and L1 transaction
builders for @Validators.FaultProofs.ValidationTraceSsS1Exec@ (all 21
ScriptSources stage-one redeemer executors). Does not import any module under
test.
-}
module Validators.FaultProofs.ValidationTraceSsS1ExecModel (
  -- * Shared constants & identities
  deploymentId,
  threadPolicy,
  proverVkh,
  ownH,
  settleH,
  otherH,
  threadTokenName,
  ownRef,
  otherRef,
  execParams,

  -- * Primitives & CBOR
  blake2b256,
  cborUint,
  defBytes,
  optionD,
  h28,
  h32,
  zero32,

  -- * Transaction & case helpers
  stepDatumD,
  execOutputD,
  execStateD,
  sampleAttestationD,
  mkExecTx,
  mkSpendTx,
  spendCase,
  elseCases,
  siblingIn,
  d2Defect,
  shapeOnlyAction,

  -- * CekData / SourceBlob / Integer / Bytes / Frame / Traverse golden models
  initChaining256,
  sbInitialD,
  sbTerminalSingleD,
  intInitialD,
  intBlobD,
  intTerminalD,
  bytesInitialD,
  bytesBlobD,
  bytesTerminalD,
  intSummaryD,
  bytesSummaryD,
  emptyListSeqD,
  emptyPairSeqD,
  prependListSeqD,
  prependPairSeqD,
  listDataSummaryD,
  mapDataSummaryD,
  DataFrameSpec (..),
  emptyListFrame,
  emptyMapFrame,
  largeConstrFrame,
  frameD,
  hashFrameModel,
  childLeafHashModel,
  merkleBranchModel,
  travD,

  -- * RedeemerItemControl golden models
  ItemCtrlSpec (..),
  mkItemCtrl,
  itemCtrlD,
  mkRedeemerItemCbor,
) where

import Data.Bits (shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word64)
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
import Testing.Differential (Case (..), Expect (..))
import Testing.Tx (
  Tx (..),
  adaValue,
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
  value,
 )

-- Shared identities & refs ----------------------------------------------------

deploymentId, threadPolicy, proverVkh, ownH, settleH, otherH, threadTokenName :: ByteString
deploymentId = h32 0xdd
threadPolicy = h28 0xc1
proverVkh = h28 0xa1
ownH = h28 0xbf
settleH = h28 0xb7
otherH = h28 0xbe
threadTokenName = h32 0x77

ownRef, otherRef :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (h32 0x01))) 0
otherRef = TxOutRef (TxId (toBuiltin (h32 0x02))) 0

execParams :: [Data]
execParams = [B deploymentId, B threadPolicy]

maxDisputeFee :: Integer
maxDisputeFee = 1_200_000

-- Primitives & CBOR -----------------------------------------------------------

blake2b256 :: ByteString -> ByteString
blake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

h28 :: Int -> ByteString
h28 b = BS.replicate 28 (fromIntegral b)

h32 :: Int -> ByteString
h32 b = BS.replicate 32 (fromIntegral b)

zero32 :: ByteString
zero32 = BS.replicate 32 0

optionD :: Maybe Data -> Data
optionD = maybe (Constr 1 []) (\d -> Constr 0 [d])

be :: Int -> Integer -> ByteString
be n v = BS.pack [fromIntegral ((v `shiftR` (8 * i)) .&. 0xff) | i <- [n - 1, n - 2 .. 0]]

defHeader :: Int -> Integer -> ByteString
defHeader major n
  | n < 0 = error "defHeader: negative"
  | n <= 23 = BS.singleton (fromIntegral (major + fromInteger n))
  | n <= 255 = BS.pack [fromIntegral (major + 24), fromInteger n]
  | n <= 65_535 = BS.singleton (fromIntegral (major + 25)) <> be 2 n
  | n <= 4_294_967_295 = BS.singleton (fromIntegral (major + 26)) <> be 4 n
  | n <= 18_446_744_073_709_551_615 = BS.singleton (fromIntegral (major + 27)) <> be 8 n
  | otherwise = error "defHeader: > u64"

cborUint :: Integer -> ByteString
cborUint = defHeader 0x00

defBytes :: ByteString -> ByteString
defBytes bs = defHeader 0x40 (toInteger (BS.length bs)) <> bs

defArrayHeader :: Int -> ByteString
defArrayHeader n = defHeader 0x80 (toInteger n)

encodeOptHash :: ByteString -> ByteString
encodeOptHash bs = if BS.null bs then "\x40" else "\x58\x20" <> bs

-- Transaction & case helpers --------------------------------------------------

stepDatumD :: ByteString -> Maybe Data -> Data
stepDatumD prover mState = Constr 0 [B prover, optionD mState]

execOutputD :: ByteString -> Integer -> ByteString -> ByteString -> Data -> Data
execOutputD depId fam execH setH att = Constr 0 [B depId, I fam, B execH, B setH, att]

execStateD :: Data -> Data -> Data -> Data -> Maybe ByteString -> Data
execStateD outD curD nextD actD srcOpt = Constr 0 [outD, curD, nextD, actD, optionD (B <$> srcOpt)]

sampleAttestationD :: Integer -> Data
sampleAttestationD fam =
  Constr
    0
    [ I 1
    , B "MidgardScriptSourcesRedeemerExecutionAttestedV1"
    , B deploymentId
    , B (h32 0x51)
    , B (h28 0x52)
    , B (h28 0x53)
    , B (h28 0x54)
    , B ownH
    , B settleH
    , I fam
    , B (h32 0x55)
    , B (h32 0x56)
    , B (h32 0x57)
    , B (h32 0x58)
    , B (h32 0x58)
    , I 0
    , I 2
    ]

mkOut :: ByteString -> Integer -> [(ByteString, ByteString, Integer)] -> Maybe Data -> TxOut
mkOut sh lov toks mDatum =
  TxOut
    { txOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin sh))) Nothing
    , txOutValue =
        if null toks
          then adaValue lov
          else value lov [(CurrencySymbol (toBuiltin p), TokenName (toBuiltin n), q) | (p, n, q) <- toks]
    , txOutDatum = maybe NoOutputDatum (OutputDatum . Datum . dataToBuiltinData) mDatum
    , txOutReferenceScript = Nothing
    }

mkSpendTx ::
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
mkSpendTx inDat outSh outDat red inLov outLov feeVal sigs extraIns =
  let ownIn = TxInInfo ownRef (mkOut ownH inLov [(threadPolicy, threadTokenName, 1)] inDat)
      contOut = mkOut outSh outLov [(threadPolicy, threadTokenName, 1)] outDat
   in emptyTx
        { inputs = ownIn : extraIns
        , outputs = [contOut]
        , fee = feeVal
        , signatories = PubKeyHash . toBuiltin <$> sigs
        , redeemers = [(Spending ownRef, red)]
        }

mkExecTx :: Integer -> Data -> Data -> Data -> Maybe ByteString -> Tx
mkExecTx fam curD nextD actD srcOpt =
  let att = sampleAttestationD fam
      st = execStateD (execOutputD deploymentId fam ownH settleH att) curD nextD actD srcOpt
      red = Constr 1 [Constr 0 [I 0, I 0]]
   in mkSpendTx
        (Just (stepDatumD proverVkh (Just st)))
        settleH
        (Just (stepDatumD proverVkh (Just att)))
        red
        2_000_000
        (2_000_000 - maxDisputeFee)
        maxDisputeFee
        [proverVkh]
        []

spendCase :: [Data] -> String -> Expect -> Tx -> Case
spendCase ps label expect tx =
  Case
    { name = label
    , params = ps
    , scriptContext = spendingContext tx ownRef
    , expect
    }

elseCases :: [Data] -> [Case]
elseCases ps =
  let mCs = CurrencySymbol (toBuiltin threadPolicy)
      rCred = ScriptCredential (ScriptHash (toBuiltin ownH))
   in [ Case "else: minting rejected" ps (mintingContext emptyTx {redeemers = [(Minting mCs, I 0)]} mCs) Reject
      , Case "else: rewarding rejected" ps (rewardingContext emptyTx {redeemers = [(Rewarding rCred, I 0)]} rCred) Reject
      ]

siblingIn :: TxInInfo
siblingIn = TxInInfo otherRef (mkOut ownH 2_000_000 [(threadPolicy, threadTokenName, 1)] Nothing)

d2Defect :: Expect
d2Defect =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

shapeOnlyAction :: Expect
shapeOnlyAction =
  ShapeOnly
    "D1: unread trailing field on single-constructor Execute action changes no decision and reaches no output"

-- CekData / SourceBlob / Integer / Bytes / Frame / Traverse models ------------

ivWords :: [Word64]
ivWords =
  [ 0x6a09e667f3bcc908
  , 0xbb67ae8584caa73b
  , 0x3c6ef372fe94f82b
  , 0xa54ff53a5f1d36f1
  , 0x510e527fade682d1
  , 0x9b05688c2b3e6c1f
  , 0x1f83d9abfb41bd6b
  , 0x5be0cd19137e2179
  ]

putLE64 :: Word64 -> ByteString
putLE64 w = BS.pack [fromIntegral ((w `shiftR` (8 * i)) .&. 0xff) | i <- [0 .. 7]]

initChaining256 :: ByteString
initChaining256 =
  let p0 = 16_842_752 + 32 :: Word64
   in mconcat (putLE64 <$> ((head ivWords `xor` p0) : tail ivWords))

hashInitD :: Integer -> Data
hashInitD totLen = Constr 0 [I 1, I 0, I 0, I totLen, B initChaining256, B "", I 0, B "", I 0]

chunkPrefixLen :: Integer -> Integer
chunkPrefixLen cl
  | cl < 24 = 22
  | cl <= 255 = 23
  | otherwise = 24

sbInitialD :: Integer -> Integer -> Data
sbInitialD start sl =
  let firstChunk = min sl 4095
      tot = chunkPrefixLen firstChunk + firstChunk
      emptyFront = Constr 0 [I 0, I 0, List []]
   in Constr 0 [I 1, I 0, I start, I sl, emptyFront, optionD (Just (hashInitD tot))]

sbTerminalSingleD :: Integer -> ByteString -> Data
sbTerminalSingleD start payload =
  let len = toInteger (BS.length payload)
      root = blake2b256 ("MidgardCekBlobChunkV1" <> defBytes payload)
      front = Constr 0 [I 1, I len, List [Constr 0 [I 0, B root, I len]]]
   in Constr 0 [I 1, I 1, I start, I len, front, optionD Nothing]

intInitialD :: Integer -> Integer -> Data
intInitialD start len = Constr 0 [I 1, I 0, I start, I len, I 0, optionD Nothing]

intBlobD :: Integer -> Integer -> Integer -> Data
intBlobD start len mem = Constr 0 [I 1, I 1, I start, I len, I mem, optionD (Just (sbInitialD start len))]

intTerminalD :: Integer -> ByteString -> Integer -> Data
intTerminalD start cborBytes mem =
  let len = toInteger (BS.length cborBytes)
   in Constr 0 [I 1, I 2, I start, I len, I mem, optionD (Just (sbTerminalSingleD start cborBytes))]

bytesInitialD :: Integer -> Integer -> Data
bytesInitialD start len = Constr 0 [I 1, I 0, I start, I len, I 0, optionD Nothing]

bytesBlobD :: Integer -> Integer -> Integer -> Data
bytesBlobD start len bytesLen = Constr 0 [I 1, I 1, I start, I len, I bytesLen, optionD (Just (sbInitialD 0 bytesLen))]

bytesTerminalD :: Integer -> Integer -> ByteString -> Data
bytesTerminalD start srcLen payload =
  let bytesLen = toInteger (BS.length payload)
   in Constr 0 [I 1, I 3, I start, I srcLen, I bytesLen, optionD (Just (sbTerminalSingleD 0 payload))]

intSummaryD :: Integer -> Data
intSummaryD n =
  let cbor = cborUint n
      cborLen = toInteger (BS.length cbor)
      cborRoot = blake2b256 ("MidgardCekBlobChunkV1" <> defBytes cbor)
      mem = 5
      h = blake2b256 ("MidgardCekDataNodeV1\x84\x04\x58\x20" <> cborRoot <> cborUint cborLen <> cborUint mem)
   in Constr 0 [B h, I cborLen, I mem]

bytesSummaryD :: ByteString -> Data
bytesSummaryD payload =
  let len = toInteger (BS.length payload)
      cborLen = (if len < 24 then 1 else 2) + len
      root = blake2b256 ("MidgardCekBlobChunkV1" <> defBytes payload)
      mem = 4 + (if len == 0 then 1 else (len - 1) `div` 8 + 1)
      h = blake2b256 ("MidgardCekDataNodeV1\x85\x05\x58\x20" <> root <> cborUint len <> cborUint cborLen <> cborUint mem)
   in Constr 0 [B h, I cborLen, I mem]

emptyListRoot, emptyPairRoot :: ByteString
emptyListRoot = blake2b256 "MidgardCekDataListNodeV1\x80"
emptyPairRoot = blake2b256 "MidgardCekDataPairNodeV1\x80"

emptyListSeqD, emptyPairSeqD :: Data
emptyListSeqD = Constr 0 [B emptyListRoot, I 0, I 0, I 0]
emptyPairSeqD = Constr 0 [B emptyPairRoot, I 0, I 0, I 0]

prependListSeqD :: Data -> Data -> Data
prependListSeqD (Constr 0 [B hR, I hLen, I hMem]) (Constr 0 [B tR, I tCnt, I tPay, I tMem]) =
  let cnt' = tCnt + 1
      pay' = hLen + tPay
      mem' = hMem + tMem
      r' =
        blake2b256
          ( "MidgardCekDataListNodeV1\x87\x58\x20"
              <> hR
              <> cborUint hLen
              <> cborUint hMem
              <> "\x58\x20"
              <> tR
              <> cborUint cnt'
              <> cborUint pay'
              <> cborUint mem'
          )
   in Constr 0 [B r', I cnt', I pay', I mem']
prependListSeqD _ _ = error "prependListSeqD: bad input"

prependPairSeqD :: Data -> Data -> Data -> Data
prependPairSeqD (Constr 0 [B kR, I kLen, I kMem]) (Constr 0 [B vR, I vLen, I vMem]) (Constr 0 [B tR, I tCnt, I tPay, I tMem]) =
  let cnt' = tCnt + 1
      pay' = kLen + vLen + tPay
      mem' = kMem + vMem + tMem
      r' =
        blake2b256
          ( "MidgardCekDataPairNodeV1\x8a\x58\x20"
              <> kR
              <> cborUint kLen
              <> cborUint kMem
              <> "\x58\x20"
              <> vR
              <> cborUint vLen
              <> cborUint vMem
              <> "\x58\x20"
              <> tR
              <> cborUint cnt'
              <> cborUint pay'
              <> cborUint mem'
          )
   in Constr 0 [B r', I cnt', I pay', I mem']
prependPairSeqD _ _ _ = error "prependPairSeqD: bad input"

listDataSummaryD :: Data -> Data
listDataSummaryD (Constr 0 [B r, I cnt, I pay, I mem]) =
  let cborLen = if cnt == 0 then 1 else 2 + pay
      totMem = 4 + mem
      h = blake2b256 ("MidgardCekDataNodeV1\x85\x03" <> cborUint cnt <> "\x58\x20" <> r <> cborUint cborLen <> cborUint totMem)
   in Constr 0 [B h, I cborLen, I totMem]
listDataSummaryD _ = error "listDataSummaryD: bad input"

mapDataSummaryD :: Data -> Data
mapDataSummaryD (Constr 0 [B r, I cnt, I pay, I mem]) =
  let hdrLen = if cnt < 24 then 1 else if cnt <= 255 then 2 else 3
      cborLen = hdrLen + pay
      totMem = 4 + mem
      h = blake2b256 ("MidgardCekDataNodeV1\x85\x02" <> cborUint cnt <> "\x58\x20" <> r <> cborUint cborLen <> cborUint totMem)
   in Constr 0 [B h, I cborLen, I totMem]
mapDataSummaryD _ = error "mapDataSummaryD: bad input"

childLeafHashModel :: Integer -> Data -> ByteString
childLeafHashModel idx (Constr 0 [B r, I cl, I m]) =
  blake2b256 ("MidgardCekDataFrameChildV1\x84" <> cborUint idx <> "\x58\x20" <> r <> cborUint cl <> cborUint m)
childLeafHashModel _ _ = error "childLeafHashModel: bad summary"

merkleBranchModel :: ByteString -> ByteString -> ByteString
merkleBranchModel l r = blake2b256 ("MidgardValidationMerkleBranchV1" <> l <> r)

data DataFrameSpec = DataFrameSpec
  { dfKind :: Integer
  , dfCtor :: Integer
  , dfCRoot :: ByteString
  , dfCLen :: Integer
  , dfCMem :: Integer
  , dfTail :: ByteString
  , dfExp :: Integer
  , dfCnt :: Integer
  , dfPeaks :: [(Integer, ByteString)]
  , dfCursor :: Integer
  , dfSeq :: Data
  }

emptyListFrame :: ByteString -> DataFrameSpec
emptyListFrame tl = DataFrameSpec 2 0 "" 0 0 tl 0 0 [] 0 emptyListSeqD

emptyMapFrame :: ByteString -> Integer -> DataFrameSpec
emptyMapFrame tl expCh = DataFrameSpec 3 0 "" 0 0 tl expCh 0 [] 0 emptyPairSeqD

largeConstrFrame :: ByteString -> Integer -> Integer -> ByteString -> DataFrameSpec
largeConstrFrame cRoot cLen cMem tl = DataFrameSpec 1 0 cRoot cLen cMem tl 0 0 [] 0 emptyListSeqD

frameD :: DataFrameSpec -> Data
frameD f =
  Constr
    0
    [ I f.dfKind
    , I f.dfCtor
    , B f.dfCRoot
    , I f.dfCLen
    , I f.dfCMem
    , B f.dfTail
    , I f.dfExp
    , I f.dfCnt
    , List [Constr 0 [I h, B r] | (h, r) <- f.dfPeaks]
    , I f.dfCursor
    , f.dfSeq
    ]

encodeSeqModel :: Data -> ByteString
encodeSeqModel (Constr 0 [B r, I l, I p, I m]) = "\x84\x58\x20" <> r <> cborUint l <> cborUint p <> cborUint m
encodeSeqModel _ = error "encodeSeqModel: bad seq"

hashFrameModel :: DataFrameSpec -> ByteString
hashFrameModel f =
  let encPeaks =
        defArrayHeader (length f.dfPeaks)
          <> mconcat ["\x82" <> cborUint h <> "\x58\x20" <> r | (h, r) <- f.dfPeaks]
      enc =
        "\x8b"
          <> cborUint f.dfKind
          <> cborUint f.dfCtor
          <> encodeOptHash f.dfCRoot
          <> cborUint f.dfCLen
          <> cborUint f.dfCMem
          <> encodeOptHash f.dfTail
          <> cborUint f.dfExp
          <> cborUint f.dfCnt
          <> encPeaks
          <> cborUint f.dfCursor
          <> encodeSeqModel f.dfSeq
   in blake2b256 ("MidgardCekDataFrameV1" <> enc)

travD :: Integer -> Integer -> Integer -> Integer -> ByteString -> Maybe Data -> Maybe Data -> Maybe Data -> Data
travD st start len off fRoot intOpt bytesOpt resOpt =
  Constr 0 [I 1, I st, I start, I len, I off, B fRoot, optionD intOpt, optionD bytesOpt, optionD resOpt]

-- RedeemerItemProofControlV1 models -------------------------------------------

data ItemCtrlSpec = ItemCtrlSpec
  { icMode :: Integer
  , icStage :: Integer
  , icItemIdx :: Integer
  , icItemCnt :: Integer
  , icTotLen :: Integer
  , icComm :: ByteString
  , icExpTag :: Integer
  , icExpPtr :: Integer
  , icPurpTag :: Integer
  , icPtrIdx :: Integer
  , icDataOff :: Integer
  , icDataLen :: Integer
  , icExMem :: Integer
  , icExSteps :: Integer
  , icTrav :: Maybe Data
  }

mkItemCtrl :: Integer -> Integer -> ItemCtrlSpec
mkItemCtrl mode totLen =
  ItemCtrlSpec
    { icMode = mode
    , icStage = 0
    , icItemIdx = 0
    , icItemCnt = 2
    , icTotLen = totLen
    , icComm = h32 0xaa
    , icExpTag = -1
    , icExpPtr = -1
    , icPurpTag = -1
    , icPtrIdx = -1
    , icDataOff = 0
    , icDataLen = 0
    , icExMem = -1
    , icExSteps = -1
    , icTrav = Nothing
    }

itemCtrlD :: ItemCtrlSpec -> Data
itemCtrlD s =
  Constr
    0
    [ I 1
    , I s.icMode
    , I s.icStage
    , I s.icItemIdx
    , I s.icItemCnt
    , I s.icTotLen
    , B s.icComm
    , I s.icExpTag
    , I s.icExpPtr
    , I s.icPurpTag
    , I s.icPtrIdx
    , I s.icDataOff
    , I s.icDataLen
    , I s.icExMem
    , I s.icExSteps
    , optionD s.icTrav
    ]

mkRedeemerItemCbor :: Integer -> Integer -> ByteString -> Integer -> Integer -> (ByteString, Integer, Integer)
mkRedeemerItemCbor purposeTag ptrIdx dataCbor mem steps =
  let header = "\x84" <> cborUint purposeTag <> cborUint ptrIdx <> defHeader 0x40 (toInteger (BS.length dataCbor))
      tailBytes = "\x82" <> cborUint mem <> cborUint steps
      full = header <> dataCbor <> tailBytes
   in (full, toInteger (BS.length header), toInteger (BS.length dataCbor))
