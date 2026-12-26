{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent pure-Haskell models, CEK machine/semantic/staged fixtures, and
validation-trace transaction builders for @lane-p-vt-cek-core1@
(P148 + P149 + P150 + P160 — 21 @validation_trace/cek_core_*@ validators).
-}
module Validators.FaultProofs.ValidationTraceCekCore1Model (
  -- * Re-exports from Kernels.CekStaged2Model
  module Kernels.CekStaged2Model,

  -- * Protocol identities & thread helpers
  threadPolicyBS,
  threadPolicyCs,
  proverBS,
  proverPkh,
  inHashBS,
  inHash,
  settleHashBS,
  settleHash,
  matHashBS,
  matHash,
  stagedFailHashBS,
  stagedFailHash,
  wbLoopHashBS,
  wbLoopHash,
  tokName,
  ownRefV3,
  threadVal,
  defaultExpiryHashBS,
  defaultExpiryHeader,
  stepDatumD,
  continueRed,
  cancelRed,
  verifyArm,
  loopArm,
  serialiseHopAct,
  writeBitsHopAct,
  loopFactsD,
  mkCoreTx,
  mkCoreTxWithVal,
  addTrailingActionField,
  CoreScenario (..),
  cekValidatorSuite,
  cekValidatorPortSuite,

  -- * CEK machine & constant models
  h32,
  cborItem,
  emptySeq,
  seqHash,
  valueHash,
  constantHash,
  termHash,
  contHash,
  varTermH,
  constTermH,
  envNodeH,
  applyArgContH,
  applyFnContH,
  caseContH,
  caseSelectContH,
  caseApplyContH,
  applyValContH,
  lambdaValH,
  builtinValH,
  argsRoot,
  Ty (..),
  tyCbor,
  witnessD,
  constV,
  semV,
  intV,
  bytesV,
  boolV,
  unitV,
  dataV,
  listV,
  pairV,
  inlineConstRoot,
  semConstRoot,
  controlD,
  hashControlModel,

  -- * Semantic Data & builtin witness models
  Sum (..),
  SeqSum (..),
  sumToData,
  emptyDataSeq,
  prependSeq,
  listLinkD,
  bytesSum,
  bytesNodeD,
  intSum,
  intNodeD,
  listSum,
  listNodeD,
  smallConstrSum,
  smallConstrNodeD,
  pairNodeD,
  mapSumAndNode,
  semDataV,
  semIntV,
  semBytesV,
  materialD,
  noMaterialD,
  semanticArgsD,
  semanticRootsOf,
  emptyDataPairHash,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Word (Word8)
import Kernels.CekStaged2Model
import Plutarch.Script (Script)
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
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  Value,
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differential, differentialPort)
import Testing.Tx (Tx (..), emptyTx, mintingContext, rewardingContext, spendingContext, value)

-- Protocol identities & thread helpers -----------------------------------------

h28 :: Word8 -> ByteString
h28 = BS.replicate 28

h32 :: Word8 -> ByteString
h32 = BS.replicate 32

threadPolicyBS, proverBS, inHashBS, settleHashBS, matHashBS, stagedFailHashBS, wbLoopHashBS :: ByteString
threadPolicyBS = h28 0xaa
proverBS = h28 0xbb
inHashBS = h28 0xcc
settleHashBS = h28 0xdd
matHashBS = h28 0xd1
stagedFailHashBS = h28 0xd2
wbLoopHashBS = h28 0xd3

threadPolicyCs :: CurrencySymbol
threadPolicyCs = CurrencySymbol (toBuiltin threadPolicyBS)

proverPkh :: PubKeyHash
proverPkh = PubKeyHash (toBuiltin proverBS)

inHash, settleHash, matHash, stagedFailHash, wbLoopHash :: ScriptHash
inHash = ScriptHash (toBuiltin inHashBS)
settleHash = ScriptHash (toBuiltin settleHashBS)
matHash = ScriptHash (toBuiltin matHashBS)
stagedFailHash = ScriptHash (toBuiltin stagedFailHashBS)
wbLoopHash = ScriptHash (toBuiltin wbLoopHashBS)

tokName :: TokenName
tokName = TokenName "cek-core-thread"

ownRefV3 :: TxOutRef
ownRefV3 = refOf 50

threadVal :: Integer -> Value
threadVal lov = value lov [(threadPolicyCs, tokName, 1)]

defaultExpiryHashBS :: ByteString
defaultExpiryHashBS = BS.replicate 28 0xee

defaultExpiryHeader :: Data
defaultExpiryHeader = Constr 0 [I 1000, B (BS.replicate 28 0xde), B defaultExpiryHashBS]

stepDatumD :: Data -> Data
stepDatumD bound = Constr 0 [B proverBS, Constr 0 [bound], defaultExpiryHeader]

continueRed :: Data -> Data
continueRed action = Constr 1 [action]

cancelRed :: Data
cancelRed = Constr 0 [I 0, I 0]

verifyArm :: Integer -> Integer -> Data -> Data
verifyArm inIdx outIdx wit = Constr 0 [I inIdx, I outIdx, wit]

loopArm :: Integer -> Integer -> Data -> Integer -> Data
loopArm inIdx outIdx wit end = Constr 0 [I inIdx, I outIdx, wit, I end]

serialiseHopAct :: Integer -> Integer -> Data -> Integer -> Data -> Data
serialiseHopAct inIdx outIdx wit end hop = Constr 0 [I inIdx, I outIdx, wit, I end, hop]

writeBitsHopAct :: Integer -> Integer -> Data -> Integer -> Data -> Data
writeBitsHopAct inIdx outIdx wit end hop = Constr 0 [I inIdx, I outIdx, wit, I end, hop]

loopFactsD :: Data -> Integer -> Data -> Data
loopFactsD inner cur st = Constr 1 [inner, I cur, st]

mkCoreTxWithVal :: Integer -> Integer -> Integer -> [TxInInfo] -> ScriptHash -> OutputDatum -> OutputDatum -> Data -> Tx
mkCoreTxWithVal inLov outLov txFee refIns outHash inDat outDat red =
  let inOut = TxOut (Address (ScriptCredential inHash) Nothing) (threadVal inLov) inDat Nothing
      outNext = TxOut (Address (ScriptCredential outHash) Nothing) (threadVal outLov) outDat Nothing
   in emptyTx
        { inputs = [TxInInfo ownRefV3 inOut]
        , referenceInputs = refIns
        , outputs = [outNext]
        , fee = txFee
        , signatories = [proverPkh]
        , redeemers = [(Spending ownRefV3, red)]
        }

mkCoreTx :: [TxInInfo] -> ScriptHash -> Data -> Data -> Data -> Tx
mkCoreTx refIns outHash boundIn boundOut red =
  mkCoreTxWithVal
    2_000_000
    1_900_000
    100_000
    refIns
    outHash
    (OutputDatum (Datum (toBuiltin (stepDatumD boundIn))))
    (OutputDatum (Datum (toBuiltin (stepDatumD boundOut))))
    red

addTrailingActionField :: Data -> Data
addTrailingActionField (Constr 1 [Constr tag fs]) = Constr 1 [Constr tag (fs <> [I 999])]
addTrailingActionField other = error ("addTrailingActionField: unexpected redeemer " <> show other)

data CoreScenario = CoreScenario
  { scRefInputs :: [TxInInfo]
  , scOutHash :: ScriptHash
  , scBoundIn :: Data
  , scBoundOut :: Data
  , scRedeemer :: Data
  , scCheckGroup :: Bool
  }

-- | Set field @i@ of a @CoreBound@ constructor.
setBoundField :: Int -> Data -> Data -> Data
setBoundField i v (Constr 0 fs) = Constr 0 (take i fs <> [v] <> drop (i + 1) fs)
setBoundField _ _ other = error ("setBoundField: " <> show other)

-- | Build spend and else cases for one @validation_trace/cek_core_*@ validator.
cekValidatorCases ::
  [Data] ->
  CoreScenario ->
  [Case] ->
  ([Case], [Case])
cekValidatorCases params sc extraCases =
  let baseTx = mkCoreTx sc.scRefInputs sc.scOutHash sc.scBoundIn sc.scBoundOut sc.scRedeemer
      inOut = case baseTx.inputs of
        [TxInInfo _ o] -> o
        _ -> error "cekValidatorSuite: unexpected inputs"
      otherTokOut =
        TxOut
          (Address (PubKeyCredential proverPkh) Nothing)
          (value 2_000_000 [(threadPolicyCs, TokenName "other-thread-tok", 1)])
          NoOutputDatum
          Nothing
      -- With 2 inputs, thread_fee requires spentLov <= keptLov, so keep full 2_000_000 ADA on output.
      twoInputBase =
        mkCoreTxWithVal
          2_000_000
          2_000_000
          100_000
          sc.scRefInputs
          sc.scOutHash
          (OutputDatum (Datum (toBuiltin (stepDatumD sc.scBoundIn))))
          (OutputDatum (Datum (toBuiltin (stepDatumD sc.scBoundOut))))
          sc.scRedeemer
      otherSiblingTx = twoInputBase {inputs = twoInputBase.inputs <> [TxInInfo (refOf 51) otherTokOut]}
      dupSiblingTx = twoInputBase {inputs = twoInputBase.inputs <> [TxInInfo (refOf 51) inOut]}

      mkCase nm tx exp' =
        Case
          { name = nm
          , params = params
          , scriptContext = spendingContext tx ownRefV3
          , expect = exp'
          }

      -- Wrong group (only when the validator enforces bound.group)
      wrongGroupBoundIn = setBoundField 5 (I 99) sc.scBoundIn
      wrongGroupBoundOut = setBoundField 5 (I 99) sc.scBoundOut
      wrongGroupCases =
        [ mkCase "wrong bound.group rejected" (mkCoreTx sc.scRefInputs sc.scOutHash wrongGroupBoundIn wrongGroupBoundOut sc.scRedeemer) Reject
        | sc.scCheckGroup
        ]

      -- Wrong progress
      wrongProgBoundIn = setBoundField 6 (I 99) sc.scBoundIn
      wrongProgBoundOut = setBoundField 6 (I 100) sc.scBoundOut

      -- Tampered witness hash
      badWitHashBoundIn = setBoundField 3 (B (h32 0xee)) sc.scBoundIn
      badWitHashBoundOut = setBoundField 3 (B (h32 0xee)) sc.scBoundOut

      -- Wrong output hash
      wrongOutHash = if sc.scOutHash == settleHash then ScriptHash (toBuiltin (h28 0xef)) else settleHash

      -- Wrong output bound (unchanged boundIn instead of boundOut)
      wrongOutBoundTx = mkCoreTx sc.scRefInputs sc.scOutHash sc.scBoundIn sc.scBoundIn sc.scRedeemer

      -- Missing datum / None data
      noDatumTx =
        mkCoreTxWithVal
          2_000_000
          1_900_000
          100_000
          sc.scRefInputs
          sc.scOutHash
          NoOutputDatum
          (OutputDatum (Datum (toBuiltin (stepDatumD sc.scBoundOut))))
          sc.scRedeemer
      noneDataTx =
        mkCoreTxWithVal
          2_000_000
          1_900_000
          100_000
          sc.scRefInputs
          sc.scOutHash
          (OutputDatum (Datum (toBuiltin (Constr 0 [B proverBS, Constr 1 []]))))
          (OutputDatum (Datum (toBuiltin (stepDatumD sc.scBoundOut))))
          sc.scRedeemer

      -- Excessive fee drain (single input drains 100_001 lovelace when tx.fee = 100_000)
      feeDrainTx =
        mkCoreTxWithVal
          2_000_000
          1_899_999
          100_000
          sc.scRefInputs
          sc.scOutHash
          (OutputDatum (Datum (toBuiltin (stepDatumD sc.scBoundIn))))
          (OutputDatum (Datum (toBuiltin (stepDatumD sc.scBoundOut))))
          sc.scRedeemer

      -- Cancel redeemer
      cancelTx = baseTx {redeemers = [(Spending ownRefV3, cancelRed)]}

      -- Missing prover signature
      noSigTx = baseTx {signatories = []}

      -- D1 ShapeOnly: extra trailing field on Continue(action)
      shapeOnlyTx = baseTx {redeemers = [(Spending ownRefV3, addTrailingActionField sc.scRedeemer)]}

      spendCases =
        [ mkCase "valid continue" baseTx Accept
        , mkCase "sibling input with distinct token name accepted" otherSiblingTx Accept
        , mkCase "Cancel redeemer rejected" cancelTx Reject
        , mkCase "missing inline datum rejected" noDatumTx Reject
        , mkCase "step.data = None rejected" noneDataTx Reject
        , mkCase "missing prover signature rejected" noSigTx Reject
        , mkCase "wrong bound.progress rejected" (mkCoreTx sc.scRefInputs sc.scOutHash wrongProgBoundIn wrongProgBoundOut sc.scRedeemer) Reject
        , mkCase "tampered witness_hash rejected" (mkCoreTx sc.scRefInputs sc.scOutHash badWitHashBoundIn badWitHashBoundOut sc.scRedeemer) Reject
        , mkCase "wrong output script hash rejected" (mkCoreTx sc.scRefInputs wrongOutHash sc.scBoundIn sc.scBoundOut sc.scRedeemer) Reject
        , mkCase "wrong output CoreBound rejected" wrongOutBoundTx Reject
        , mkCase "excessive fee drain rejected" feeDrainTx Reject
        , mkCase
            "extra trailing field on Continue action"
            shapeOnlyTx
            (ShapeOnly "D1: spend redeemer action read by position; all bound fields (input_index, output_index, witness_hash, end/hop) are still checked identically")
        , mkCase
            "D2: duplicate same-name sibling thread input"
            dupSiblingTx
            (AikenDefect "D2: common.continue_validation_trace lacks same-name sibling-thread uniqueness; port rejects via pthreadInput")
        ]
          <> wrongGroupCases
          <> extraCases

      mintTx =
        emptyTx
          { mint = [(threadPolicyCs, tokName, 1)]
          , redeemers = [(Minting threadPolicyCs, cancelRed)]
          }
      rewardTx =
        emptyTx
          { withdrawals = [(ScriptCredential inHash, 0)]
          , redeemers = [(Rewarding (ScriptCredential inHash), cancelRed)]
          }
      elseCases =
        [ Case "minting purpose rejected" params (mintingContext mintTx threadPolicyCs) Reject
        , Case "rewarding purpose rejected" params (rewardingContext rewardTx (ScriptCredential inHash)) Reject
        ]
   in (spendCases, elseCases)

cekValidatorSuite ::
  Ledger ->
  Text ->
  Script ->
  [Data] ->
  CoreScenario ->
  [Case] ->
  TestTree
cekValidatorSuite ledger baseTitle compiledScript params sc extraCases =
  let (spendCases, elseCases) = cekValidatorCases params sc extraCases
   in testGroup
        (show baseTitle)
        [ differential ledger (baseTitle <> ".spend") compiledScript spendCases
        , differential ledger (baseTitle <> ".else") compiledScript elseCases
        ]

cekValidatorPortSuite ::
  Ledger ->
  Text ->
  [Data] ->
  CoreScenario ->
  [Case] ->
  TestTree
cekValidatorPortSuite ledger baseTitle params sc extraCases =
  let (spendCases, elseCases) = cekValidatorCases params sc extraCases
   in testGroup
        (show baseTitle)
        [ differentialPort ledger (baseTitle <> ".spend") spendCases
        , differentialPort ledger (baseTitle <> ".else") elseCases
        ]

-- CEK machine & constant models ------------------------------------------------

cborItem :: ByteString -> ByteString
cborItem h = "\x58\x20" <> h

emptySeq :: ByteString
emptySeq = blake "MidgardCekSequenceNodeV1\x81\x00"

seqHash :: ByteString -> ByteString -> Integer -> ByteString
seqHash itemRoot tailRoot len =
  blake ("MidgardCekSequenceNodeV1\x84\x01" <> cborItem itemRoot <> cborItem tailRoot <> cborUint len)

valueHash :: ByteString -> ByteString
valueHash pre = blake ("MidgardCekValueNodeV1" <> pre)

constantHash :: ByteString -> ByteString -> Integer -> ByteString -> Integer -> ByteString
constantHash typeRoot payRoot payLen semRoot mem =
  valueHash ("\x86\x00" <> cborItem typeRoot <> cborItem payRoot <> cborUint payLen <> cborItem semRoot <> cborUint mem)

termHash, contHash :: ByteString -> ByteString
termHash pre = blake ("MidgardCekTermNodeV1" <> pre)
contHash pre = blake ("MidgardCekContinuationNodeV1" <> pre)

varTermH :: Integer -> ByteString
varTermH i = termHash ("\x82\x00" <> cborUint i)

constTermH :: ByteString -> ByteString
constTermH v = termHash ("\x82\x04" <> cborItem v)

envNodeH :: ByteString -> ByteString -> Integer -> ByteString
envNodeH v t len = blake ("MidgardCekEnvironmentNodeV1\x84\x01" <> cborItem v <> cborItem t <> cborUint len)

applyArgContH :: ByteString -> ByteString -> ByteString -> ByteString
applyArgContH a e t = contHash ("\x85\x01\x01" <> cborItem a <> cborItem e <> cborItem t)

applyFnContH :: ByteString -> ByteString -> ByteString
applyFnContH f t = contHash ("\x84\x01\x02" <> cborItem f <> cborItem t)

caseContH :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
caseContH bc br e t = contHash ("\x86\x01\x04" <> cborUint bc <> cborItem br <> cborItem e <> cborItem t)

caseSelectContH :: ByteString -> ByteString -> Integer -> ByteString
caseSelectContH e t vc = contHash ("\x85\x01\x06" <> cborItem e <> cborItem t <> cborUint vc)

caseApplyContH :: ByteString -> ByteString -> ByteString
caseApplyContH e bc = contHash ("\x84\x01\x07" <> cborItem e <> cborItem bc)

applyValContH :: ByteString -> ByteString -> ByteString
applyValContH v t = contHash ("\x84\x01\x05" <> cborItem v <> cborItem t)

lambdaValH :: ByteString -> ByteString -> ByteString
lambdaValH b e = valueHash ("\x83\x01" <> cborItem b <> cborItem e)

builtinValH :: Integer -> Integer -> Integer -> ByteString -> ByteString
builtinValH t fc ac ar = valueHash ("\x85\x04" <> cborUint t <> cborUint fc <> cborUint ac <> cborItem ar)

argsRoot :: [ByteString] -> (ByteString, Integer)
argsRoot = go emptySeq 0
  where
    go acc cnt [] = (acc, cnt)
    go acc cnt (r : rs) = go (seqHash r acc (cnt + 1)) (cnt + 1) rs

data Ty = TInt | TBytes | TStr | TUnit | TBool | TData | TList Ty | TPair Ty Ty

tyTags :: Ty -> [Word8]
tyTags = \case
  TInt -> [0]
  TBytes -> [1]
  TStr -> [2]
  TUnit -> [3]
  TBool -> [4]
  TData -> [8]
  TList a -> 5 : tyTags a
  TPair a b -> 6 : tyTags a <> tyTags b

tyCbor :: Ty -> ByteString
tyCbor t = "\x9f" <> BS.pack (tyTags t) <> "\xff"

witnessD :: Ty -> Data -> Data
witnessD t p = Constr 0 [B (tyCbor t), B (serialiseD p)]

constV :: Ty -> Data -> Data
constV t p = Constr 0 [witnessD t p]

semV :: ByteString -> Data -> Integer -> Data
semV tc s m = Constr 1 [B tc, s, I m]

intV :: Integer -> Data
intV = constV TInt . I

bytesV :: ByteString -> Data
bytesV = constV TBytes . B

boolV :: Bool -> Data
boolV = constV TBool . boolD

unitV :: Data
unitV = constV TUnit (Constr 0 [])

dataV :: Data -> Data
dataV = constV TData

listV :: Ty -> [Data] -> Data
listV e xs = constV (TList e) (List xs)

pairV :: Ty -> Ty -> Data -> Data -> Data
pairV a b x y = constV (TPair a b) (Constr 0 [x, y])

semMemoryM :: Ty -> Data -> Integer
semMemoryM TInt (I n) = integerMemoryModel n
semMemoryM TBytes (B b) = bytesMemoryModel (toInteger (BS.length b))
semMemoryM TStr (B b) = toInteger (BS.length b) `div` 4
semMemoryM TUnit _ = 1
semMemoryM TBool _ = 1
semMemoryM TData d = sumMem (dataSumM d)
semMemoryM (TList e) (List xs) = sum (map (semMemoryM e) xs)
semMemoryM (TPair a b) (Constr 0 [x, y]) = semMemoryM a x + semMemoryM b y
semMemoryM _ _ = error "semMemoryM: shape mismatch"

inlineConstRoot :: Ty -> Data -> ByteString
inlineConstRoot t d =
  let tc = tyCbor t
      s = dataSumM d
   in constantHash (chunkRootModel tc) (sumRoot s) (sumCbor s) (sumRoot s) (semMemoryM t d)

semConstRoot :: ByteString -> Sum -> Integer -> ByteString
semConstRoot tc s mem =
  constantHash (chunkRootModel tc) (sumRoot s) (sumCbor s) (sumRoot s) mem

controlD ::
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Data
controlD tag res src srem slen smem dst drem dlen dmem cp mm =
  Constr 0 [I tag, B res, B src, I srem, I slen, I smem, B dst, I drem, I dlen, I dmem, I cp, I mm]

hashControlModel ::
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString
hashControlModel tag res src srem slen smem dst drem dlen dmem cp mm =
  blake $
    "MidgardCekMapConversionControlV1\x8c"
      <> serialiseD (I tag)
      <> cborItem res
      <> cborItem src
      <> serialiseD (I srem)
      <> serialiseD (I slen)
      <> serialiseD (I smem)
      <> cborItem dst
      <> serialiseD (I drem)
      <> serialiseD (I dlen)
      <> serialiseD (I dmem)
      <> serialiseD (I cp)
      <> serialiseD (I mm)

-- Semantic Data & builtin witness models ---------------------------------------

emptyDataPairHash :: ByteString
emptyDataPairHash = blake "MidgardCekDataPairNodeV1\x80"

data Sum = Sum {sumRoot :: ByteString, sumCbor :: Integer, sumMem :: Integer}
  deriving stock (Eq, Show)

sumToData :: Sum -> Data
sumToData s = Constr 0 [B (sumRoot s), I (sumCbor s), I (sumMem s)]

data SeqSum = SeqSum {seqRoot :: ByteString, seqLen :: Integer, seqCbor :: Integer, seqMem :: Integer}
  deriving stock (Eq, Show)

emptyDataSeq :: SeqSum
emptyDataSeq = SeqSum emptyDataListRootM 0 0 0

prependSeq :: Sum -> SeqSum -> SeqSum
prependSeq hd tl =
  let len = seqLen tl + 1
      pcl = sumCbor hd + seqCbor tl
      mem = sumMem hd + seqMem tl
      r =
        blake $
          "MidgardCekDataListNodeV1\x87"
            <> cborItem (sumRoot hd)
            <> cborUint (sumCbor hd)
            <> cborUint (sumMem hd)
            <> cborItem (seqRoot tl)
            <> cborUint len
            <> cborUint pcl
            <> cborUint mem
   in SeqSum r len pcl mem

listLinkD :: Sum -> SeqSum -> Data
listLinkD hd tl =
  Constr
    0
    [ B (sumRoot hd)
    , I (sumCbor hd)
    , I (sumMem hd)
    , B (seqRoot tl)
    , I (seqLen tl + 1)
    , I (sumCbor hd + seqCbor tl)
    , I (sumMem hd + seqMem tl)
    ]

cborHeaderLen :: Integer -> Integer
cborHeaderLen n
  | n < 24 = 1
  | n < 256 = 2
  | n < 65536 = 3
  | otherwise = 5

bytesSum :: Integer -> ByteString -> Sum
bytesSum len br =
  let cl = bytesDataCborLengthModel len
      m = 4 + bytesMemoryModel len
      r = blake ("MidgardCekDataNodeV1\x85\x05" <> cborItem br <> cborUint len <> cborUint cl <> cborUint m)
   in Sum r cl m

bytesNodeD :: ByteString -> Data
bytesNodeD bs =
  let len = toInteger (BS.length bs)
      br = flatRootModel bs
      s = bytesSum len br
   in Constr 5 [B br, I len, I (sumCbor s), I (sumMem s)]

intSum :: Integer -> Sum
intSum n =
  let enc = serialiseD (I n)
      br = flatRootModel enc
      cl = toInteger (BS.length enc)
      m = 4 + integerMemoryModel n
      r = blake ("MidgardCekDataNodeV1\x84\x04" <> cborItem br <> cborUint cl <> cborUint m)
   in Sum r cl m

intNodeD :: Integer -> Data
intNodeD n =
  let enc = serialiseD (I n)
      br = flatRootModel enc
      s = intSum n
   in Constr 4 [B br, I (sumCbor s), I (sumMem s)]

listSum :: SeqSum -> Sum
listSum sq =
  let cl = if seqLen sq == 0 then 1 else 2 + seqCbor sq
      m = 4 + seqMem sq
      r = blake ("MidgardCekDataNodeV1\x85\x03" <> cborUint (seqLen sq) <> cborItem (seqRoot sq) <> cborUint cl <> cborUint m)
   in Sum r cl m

listNodeD :: SeqSum -> Data
listNodeD sq =
  let s = listSum sq
   in Constr 3 [I (seqLen sq), B (seqRoot sq), I (sumCbor s), I (sumMem s)]

smallConstrSum :: Integer -> SeqSum -> Sum
smallConstrSum tag sq =
  let cl = (if tag <= 6 then 2 else 3) + (if seqLen sq == 0 then 1 else 2 + seqCbor sq)
      m = 4 + seqMem sq
      r = blake ("MidgardCekDataNodeV1\x86\x00" <> cborUint tag <> cborUint (seqLen sq) <> cborItem (seqRoot sq) <> cborUint cl <> cborUint m)
   in Sum r cl m

smallConstrNodeD :: Integer -> SeqSum -> Data
smallConstrNodeD tag sq =
  let s = smallConstrSum tag sq
   in Constr 0 [I tag, I (seqLen sq), B (seqRoot sq), I (sumCbor s), I (sumMem s)]

largeConstrSum :: Integer -> SeqSum -> Sum
largeConstrSum tag sq =
  let raw = serialiseD (I tag)
      cr = flatRootModel raw
      ccl = toInteger (BS.length raw)
      cm = 4 + integerMemoryModel tag
      fcl = if seqLen sq == 0 then 1 else 2 + seqCbor sq
      cl = 3 + ccl + fcl
      m = 4 + seqMem sq
      r = blake ("MidgardCekDataNodeV1\x88\x01" <> cborItem cr <> cborUint ccl <> cborUint cm <> cborUint (seqLen sq) <> cborItem (seqRoot sq) <> cborUint cl <> cborUint m)
   in Sum r cl m

pairNodeD :: Sum -> Sum -> ByteString -> Integer -> Integer -> Integer -> Data
pairNodeD ks vs tr len pcl m =
  Constr 0 [B (sumRoot ks), I (sumCbor ks), I (sumMem ks), B (sumRoot vs), I (sumCbor vs), I (sumMem vs), B tr, I len, I pcl, I m]

mapSumAndNode :: [(Sum, Sum)] -> (Sum, Data, [Data])
mapSumAndNode [] =
  let r = blake ("MidgardCekDataNodeV1\x85\x02\x00" <> cborItem emptyDataPairHash <> cborUint 1 <> cborUint 4)
      s = Sum r 1 4
   in (s, Constr 2 [I 0, B emptyDataPairHash, I 1, I 4], [])
mapSumAndNode ps =
  let go [] = (emptyDataPairHash, 0 :: Integer, 0 :: Integer, 0 :: Integer, [])
      go ((ks, vs) : rest) =
        let (tr, tlen, tcl, tm, _) = go rest
            len = tlen + 1
            pcl = sumCbor ks + sumCbor vs + tcl
            m = sumMem ks + sumMem vs + tm
            r =
              blake $
                "MidgardCekDataPairNodeV1\x8a"
                  <> cborItem (sumRoot ks)
                  <> cborUint (sumCbor ks)
                  <> cborUint (sumMem ks)
                  <> cborItem (sumRoot vs)
                  <> cborUint (sumCbor vs)
                  <> cborUint (sumMem vs)
                  <> cborItem tr
                  <> cborUint len
                  <> cborUint pcl
                  <> cborUint m
         in (r, len, pcl, m, [pairNodeD ks vs tr len pcl m])
      (pr, plen, ppcl, pm, firstPair) = go ps
      cl = cborHeaderLen plen + ppcl
      m = 4 + pm
      r = blake ("MidgardCekDataNodeV1\x85\x02" <> cborUint plen <> cborItem pr <> cborUint cl <> cborUint m)
   in (Sum r cl m, Constr 2 [I plen, B pr, I cl, I m], firstPair)

dataSumM :: Data -> Sum
dataSumM = \case
  I n -> intSum n
  B bs -> bytesSum (toInteger (BS.length bs)) (flatRootModel bs)
  List xs -> listSum (foldr (prependSeq . dataSumM) emptyDataSeq xs)
  Constr tag fs
    | tag >= 0 && tag <= 127 -> smallConstrSum tag (foldr (prependSeq . dataSumM) emptyDataSeq fs)
    | tag > 127 -> largeConstrSum tag (foldr (prependSeq . dataSumM) emptyDataSeq fs)
    | otherwise -> error "dataSumM: negative constr tag"
  Map ps ->
    let (s, _, _) = mapSumAndNode [(dataSumM k, dataSumM v) | (k, v) <- ps]
     in s

semDataV :: Sum -> Data
semDataV s = semV (tyCbor TData) (sumToData s) (sumMem s)

semIntV :: Integer -> Data
semIntV n =
  let s = intSum n
   in semV (tyCbor TInt) (sumToData s) (sumMem s - 4)

semBytesV :: ByteString -> Data
semBytesV bs =
  let s = bytesSum (toInteger (BS.length bs)) (flatRootModel bs)
   in semV (tyCbor TBytes) (sumToData s) (sumMem s - 4)

materialD :: [Data] -> [Data] -> [Data] -> [Data] -> Data
materialD dn ln pn sp = Constr 0 [List dn, List ln, List pn, List sp]

noMaterialD :: Data
noMaterialD = materialD [] [] [] []

semanticArgsD :: ByteString -> Integer -> ByteString -> [Data] -> Data
semanticArgsD ar ac br args = Constr 0 [B ar, I ac, B br, List args]

semanticRootsOf :: ByteString -> Integer -> ByteString -> ByteString -> [Data] -> Data -> Data
semanticRootsOf ar ac rr br args res =
  Constr 0 [Constr 0 [B ar, I ac, B rr, B br], List args, res]
