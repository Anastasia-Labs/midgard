{- | The three steps of the withdrawn-input fault proofs (@withdrawn_input@ on
field 0 and @withdrawn_reference_input@ on field 1) against the Aiken build.

Covers all six scripts across both families:
* @withdrawn_input/step_01@ (carried @NativeTxInclusionCarriage@: direct phas
  and published-chunk routes) and @withdrawn_reference_input/step_01@ (direct
  @NativeTxInclusionArgs@);
* @withdrawn_input/step_02@ (field 0) and @withdrawn_reference_input/step_02@
  (field 1), via inline and certified field openings;
* @withdrawn_input/step_03@ and @withdrawn_reference_input/step_03@ (identical
  finalizer checked against both blueprint entries, 1-leaf and 2-leaf MPF
  membership openings, valid vs non-payable withdrawal verdicts).
-}
module Validators.FaultProofs.WithdrawnInput (tests) where

import Control.Exception (evaluate)
import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word8)
import Kernels.NativeTxSupport (be, blake, fieldOf)
import Midgard.Env (Env (..), preprodTesting)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, preprodScripts, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, lateIn, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum, wallet, walletIn, walletOut, withThread)

-- Bytes & MPF helpers ---------------------------------------------------------

hash28 :: Word8 -> ByteString
hash28 = bytes 28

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

nullH :: ByteString
nullH = BS.replicate 32 0

emptyRoot :: ByteString
emptyRoot = blake ""

comb :: ByteString -> ByteString -> ByteString
comb a b = blake (a <> b)

nib :: ByteString -> Int -> Int
nib bs i =
  let b = fromIntegral (BS.index bs (i `div` 2))
   in if even i then b `div` 16 else b `mod` 16

nibs :: ByteString -> Int -> Int -> ByteString
nibs bs s e = BS.pack [fromIntegral (nib bs i) | i <- [s .. e - 1]]

suf :: ByteString -> Int -> ByteString
suf bs c
  | even c = BS.cons 0xff (BS.drop (c `div` 2) bs)
  | otherwise = BS.cons 0x10 (BS.cons (fromIntegral (nib bs c)) (BS.drop ((c + 1) `div` 2) bs))

merkle16 :: [ByteString] -> ByteString
merkle16 [r] = r
merkle16 xs = merkle16 (pairs xs)
  where
    pairs (a : b : rest) = comb a b : pairs rest
    pairs _ = []

sparse16 :: Int -> ByteString -> Int -> ByteString -> ByteString
sparse16 a ah b bh = merkle16 [if i == a then ah else if i == b then bh else nullH | i <- [0 .. 15]]

commonPrefix :: ByteString -> ByteString -> Int
commonPrefix a b = go 0
  where
    go i | nib a i == nib b i = go (i + 1) | otherwise = i

oneLeafMpf :: Data -> Data -> (ByteString, Data)
oneLeafMpf k v = (comb (suf (blake (serialise k)) 0) (blake (serialise v)), List [])

twoLeafMpf :: (Data, Data) -> (Data, Data) -> (ByteString, Data, Data)
twoLeafMpf (k1, v1) (k2, v2) = (root, proof1, proof2)
  where
    p1 = blake (serialise k1)
    p2 = blake (serialise k2)
    vh1 = blake (serialise v1)
    vh2 = blake (serialise v2)
    sk = commonPrefix p1 p2
    pref = nibs p1 0 sk
    root = comb pref (sparse16 (nib p1 sk) (comb (suf p1 (sk + 1)) vh1) (nib p2 sk) (comb (suf p2 (sk + 1)) vh2))
    proof1 = List [Constr 2 [I (toInteger sk), B p2, B vh2]]
    proof2 = List [Constr 2 [I (toInteger sk), B p1, B vh1]]

merkle16Branch :: Int -> ByteString -> ByteString -> ByteString
merkle16Branch nibble node neighbors =
  let s8 = BS.take 32 neighbors
      s4 = BS.take 32 (BS.drop 32 neighbors)
      s2 = BS.take 32 (BS.drop 64 neighbors)
      s1 = BS.take 32 (BS.drop 96 neighbors)
      side b n s = if b then comb s n else comb n s
      pair = side (testBit nibble 0) node s1
      four = side (testBit nibble 1) pair s2
      eight = side (testBit nibble 2) four s4
   in side (testBit nibble 3) eight s8

depth64BranchMpf :: Data -> Data -> (ByteString, [Data])
depth64BranchMpf k v =
  let path = blake (serialise k)
      vh = blake (serialise v)
      neighs = [bytes 128 (fromIntegral (0x10 + i)) | i <- [0 :: Int .. 63]]
      steps = [Constr 0 [I 0, B n] | n <- neighs]
      leafH = comb "\xff" vh
      root = foldr (\(i, n) acc -> comb "" (merkle16Branch (nib path i) acc n)) leafH (zip [0 .. 63] neighs)
   in (root, steps)

countedRoot :: Integer -> ByteString -> Integer -> ByteString
countedRoot dom r n
  | n == 0 && r == emptyRoot = emptyRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialise (Constr dom []) <> r <> serialise (I n))

-- Native transaction fixtures -------------------------------------------------

inputItem :: ByteString -> Integer -> ByteString
inputItem tid index = "\x82\x58\x20" <> tid <> "\x19" <> be 2 index

witness :: ByteString
witness = "\x83" <> foldMap (h32 . bytes 32) [0x41, 0x42, 0x43]

lengths0 :: ByteString
lengths0 = "\x89" <> BS.replicate 9 0

data NativeTx = NativeTx
  { fields :: [ByteString]
  , ident :: ByteString
  , compact :: ByteString
  }

nativeTx :: [ByteString] -> Word8 -> NativeTx
nativeTx fs code = NativeTx fs (blake ("MidgardNativeTxBodyV1\x01" <> b)) ("\x84\x01" <> b <> h32 (blake witness) <> BS.singleton code)
  where
    b = "\x8c" <> foldMap (h32 . blake) fs <> "\x18\xc8\x20\x20" <> foldMap (h32 . bytes 32) [0x34 .. 0x38] <> "\x00"

sourceOf :: NativeTx -> ByteString
sourceOf t = serialise (Constr 0 [B t.ident, Constr 0 [B t.compact, B witness, B lengths0]])

badTxIdBytes, otherTxIdBytes :: ByteString
badTxIdBytes = bytes 32 0x71
otherTxIdBytes = bytes 32 0x72

badOutIdx :: Integer
badOutIdx = 2

disputedTx :: NativeTx
disputedTx =
  nativeTx
    [ fieldOf [inputItem otherTxIdBytes 0, inputItem badTxIdBytes badOutIdx]
    , fieldOf [inputItem badTxIdBytes badOutIdx, inputItem otherTxIdBytes 1]
    , fieldOf [bytes 41 0xa1]
    ]
    0

invalidDisputedTx :: NativeTx
invalidDisputedTx = nativeTx disputedTx.fields 1

-- Parameters & thread fixtures ------------------------------------------------

nextHash, hubHash, sqHash, ownScript, fpPolicy :: ByteString
nextHash = hash28 0x53
hubHash = hash28 0x11
sqHash = hash28 0x22
ownScript = hash28 0x5c
fpPolicy = hash28 0x33

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

step1Params :: CurrencySymbol -> [Data]
step1Params thread = [B nextHash, B (symbolBytes thread), B hubHash]

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

step3Params :: Roles -> [Data]
step3Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

headerHash, threadTokenName :: ByteString
headerHash = hash28 0x5a
threadTokenName = BS.pack [0, 0, 0, 5] <> headerHash

threadLovelace :: Integer
threadLovelace = 5_000_000

threadOut :: ByteString -> Data -> TxOut
threadOut at d = TxOut (scriptAddress at) (value threadLovelace [(threadCs, tn threadTokenName, 1)]) (inline d) Nothing

threadIn :: Data -> TxInInfo
threadIn = TxInInfo ownRef . threadOut ownScript

nextOut :: Data -> TxOut
nextOut = threadOut nextHash

hubRef, blockRef, rawRef :: TxOutRef
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0
rawRef = refAt 0x46 0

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

-- Header & inclusion fixtures -------------------------------------------------

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7a

sampleWithdrawalsRoot :: ByteString
sampleWithdrawalsRoot = bytes 32 0x51

sampleWithdrawalCount :: Integer
sampleWithdrawalCount = 3

headerWith :: ByteString -> Integer -> ByteString -> Integer -> [Data]
headerWith wRoot wCount txRoot txCount =
  [r31, r31, B wRoot, r31, B txRoot]
    <> replicate 4 r31
    <> fmap I [wCount, 0, txCount, 0, wCount + txCount, wCount + txCount, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
    <> [B (hash28 0x0a), B (hash28 0x0c), I 1]
  where
    r31 = B (bytes 32 0x31)
    t0 = 1_700_000_000_000 :: Integer

header1 :: [Data]
header1 = headerWith sampleWithdrawalsRoot sampleWithdrawalCount (countedRoot 2 txPhasRoot 3) 3

hubIn :: ByteString -> TxInInfo
hubIn sq =
  TxInInfo hubRef $
    TxOut (scriptAddress hubHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)]) (inline (Constr 0 hubFields)) Nothing
  where
    misc = hash28 0x58
    hubFields = fmap B [misc, misc, misc, misc, sq, misc, misc, misc, misc, misc] <> replicate 11 (toData (scriptAddress misc)) <> [B misc, B misc, toData (scriptAddress misc)]

blockIn :: [Data] -> TxInInfo
blockIn header =
  TxInInfo blockRef $
    TxOut
      (scriptAddress sqHash)
      (value 2_000_000 [(cs sqHash, tn ("MBLC" <> headerHash), 1)])
      (inline (Constr 0 [Constr 1 [Constr 0 [Constr 0 header, I 1_700_000_000_000, B (bytes 32 0xdc), none, none]], none]))
      Nothing

phasCred, chunkCred :: Credential
phasCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash))
chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

sampleProof :: Data
sampleProof = List [Constr 0 [I 0, B (bytes 128 0x0b)]]

-- States ----------------------------------------------------------------------

step2State :: ByteString -> ByteString -> Integer -> Data
step2State tid wRoot wCount = Constr 0 [B tid, B wRoot, I wCount]

step3State :: ByteString -> Integer -> ByteString -> Integer -> Data
step3State tid idx wRoot wCount = Constr 0 [Constr 0 [B tid, I idx], B wRoot, I wCount]

-- * Step 01 (carried vs direct) -----------------------------------------------

step1BaseTx :: NativeTx -> Data -> Bool -> Tx
step1BaseTx leaf written chunked =
  emptyTx
    { inputs = [threadIn (stepDatum none)]
    , referenceInputs = [hubIn sqHash, blockIn header1]
    , outputs = [nextOut written]
    , signatories = [prover]
    , withdrawals = [(if chunked then chunkCred else phasCred, 0)]
    , redeemers =
        if chunked
          then [(Rewarding chunkCred, Constr 0 [Constr 0 [], B txPhasRoot, B leaf.ident, B (blake (sourceOf leaf)), List [I 0]])]
          else [(Rewarding phasCred, List [B txPhasRoot, B leaf.ident, B (sourceOf leaf), sampleProof])]
    }

step1CarriedRed :: NativeTx -> Bool -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
step1CarriedRed leaf chunked edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
      args = Constr 0 [I i, I o, I (refAtIdx tx hubRef), I (refAtIdx tx blockRef), B leaf.ident, B (sourceOf leaf), B txPhasRoot, if chunked then List [I 0] else sampleProof]
   in Constr 1 [Constr (if chunked then 1 else 0) [args]]

withdrawnStep1Cases :: [Case]
withdrawnStep1Cases =
  cancelCases step1Params threadTokenName none
    <> continueCases "continue" (step1Params threadCs) threadCs threadTokenName baseTx (step1CarriedRed disputedTx False)
    <> [ spend (step1Params threadCs) "continue: validity code 1 rejected" Reject invTx (step1CarriedRed invalidDisputedTx False id invTx)
       , spend (step1Params threadCs) "continue: wrong bad_tx_id in output state" Reject (baseTx {outputs = [nextOut (stepDatum (some (step2State (bytes 32 0xee) sampleWithdrawalsRoot sampleWithdrawalCount)))]}) (step1CarriedRed disputedTx False id baseTx)
       , spend (step1Params threadCs) "continue: wrong withdrawals_root in output state" Reject (baseTx {outputs = [nextOut (stepDatum (some (step2State disputedTx.ident (bytes 32 0xee) sampleWithdrawalCount)))]}) (step1CarriedRed disputedTx False id baseTx)
       , spend (step1Params threadCs) "continue: wrong withdrawal_count in output state" Reject (baseTx {outputs = [nextOut (stepDatum (some (step2State disputedTx.ident sampleWithdrawalsRoot 4)))]}) (step1CarriedRed disputedTx False id baseTx)
       , spend (step1Params threadCs) "continue: output state extra field rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (Constr 0 [B disputedTx.ident, B sampleWithdrawalsRoot, I sampleWithdrawalCount, I 9])))]}) (step1CarriedRed disputedTx False id baseTx)
       , spend (step1Params threadCs) "continue: output state constructor 1 rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (Constr 1 [B disputedTx.ident, B sampleWithdrawalsRoot, I sampleWithdrawalCount])))]}) (step1CarriedRed disputedTx False id baseTx)
       , spend (step1Params threadCs) "continue: spent thread with Some state accepted (ignored as in Aiken)" Accept (withThread (threadOut ownScript (stepDatum (some (I 0)))) baseTx) (step1CarriedRed disputedTx False id baseTx)
       , spend (step1Params threadCs) "continue: wrong phas claim rejected" Reject (baseTx {redeemers = [(Rewarding phasCred, List [B txPhasRoot, B disputedTx.ident, B "wrong", sampleProof])]}) (step1CarriedRed disputedTx False id baseTx)
       , spend (step1Params threadCs) "continue: published-chunk inclusion route" Accept chunkTx (step1CarriedRed disputedTx True id chunkTx)
       ]
  where
    goodWritten = stepDatum (some (step2State disputedTx.ident sampleWithdrawalsRoot sampleWithdrawalCount))
    baseTx = step1BaseTx disputedTx goodWritten False
    chunkTx = step1BaseTx disputedTx goodWritten True
    invTx = step1BaseTx invalidDisputedTx (stepDatum (some (step2State invalidDisputedTx.ident sampleWithdrawalsRoot sampleWithdrawalCount))) False

-- * Step 02 (field 0 vs field 1) ----------------------------------------------

inlineOpening :: ByteString -> ByteString -> Data
inlineOpening compactBytes preimage = Constr 0 [B compactBytes, Constr 0 [B preimage]]

rawIn :: ByteString -> TxInInfo
rawIn preimage =
  TxInInfo rawRef $
    TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (hash28 0x66)))) Nothing) (adaValue 2_000_000) (inline (B preimage)) Nothing

withdrawnStep2Cases :: Int -> [Case]
withdrawnStep2Cases fieldIdx =
  cancelCases step2Params threadTokenName (some stIn)
    <> continueCases "continue" (step2Params threadCs) threadCs threadTokenName baseTx (red inlineOp goodIdx)
    <> [ spend (step2Params threadCs) "continue: raw reference UTxO field opening" Accept rawTx (red (Constr 0 [B disputedTx.compact, Constr 1 [I (refAtIdx rawTx rawRef)]]) goodIdx id rawTx)
       , spend (step2Params threadCs) "continue: other item index" Accept otherTx (red inlineOp otherIdx id otherTx)
       , spend (step2Params threadCs) "continue: substituted preimage rejected" Reject baseTx (red (inlineOpening disputedTx.compact (fieldOf [inputItem (bytes 32 0x34) 2])) goodIdx id baseTx)
       , spend (step2Params threadCs) "continue: other field preimage rejected" Reject baseTx (red (inlineOpening disputedTx.compact otherFieldBytes) goodIdx id baseTx)
       , spend (step2Params threadCs) "continue: out-of-range index 2 rejected" Reject baseTx (red inlineOp 2 id baseTx)
       , spend (step2Params threadCs) "continue: negative index -1 rejected" Reject baseTx (red inlineOp (-1) id baseTx)
       , spend (step2Params threadCs) "continue: missing input state (None) rejected" Reject (withThread (threadOut ownScript (stepDatum none)) baseTx) (red inlineOp goodIdx id baseTx)
       , spend (step2Params threadCs) "continue: wrong output tx_id rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (step3State otherTxIdBytes badOutIdx sampleWithdrawalsRoot sampleWithdrawalCount)))]}) (red inlineOp goodIdx id baseTx)
       , spend (step2Params threadCs) "continue: wrong output index rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (step3State badTxIdBytes 9 sampleWithdrawalsRoot sampleWithdrawalCount)))]}) (red inlineOp goodIdx id baseTx)
       , spend (step2Params threadCs) "continue: wrong output withdrawals_root rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (step3State badTxIdBytes badOutIdx (bytes 32 0xee) sampleWithdrawalCount)))]}) (red inlineOp goodIdx id baseTx)
       , spend (step2Params threadCs) "continue: wrong output withdrawal_count rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (step3State badTxIdBytes badOutIdx sampleWithdrawalsRoot 4)))]}) (red inlineOp goodIdx id baseTx)
       ]
  where
    goodIdx = if fieldIdx == 0 then 1 else 0
    otherIdx = if fieldIdx == 0 then 0 else 1
    otherOutIdx = if fieldIdx == 0 then 0 else 1
    fieldBytes = disputedTx.fields !! fieldIdx
    otherFieldBytes = disputedTx.fields !! (1 - fieldIdx)
    inlineOp = inlineOpening disputedTx.compact fieldBytes
    stIn = step2State disputedTx.ident sampleWithdrawalsRoot sampleWithdrawalCount
    stOut = step3State badTxIdBytes badOutIdx sampleWithdrawalsRoot sampleWithdrawalCount
    baseTx =
      emptyTx
        { inputs = [threadIn (stepDatum (some stIn))]
        , outputs = [nextOut (stepDatum (some stOut))]
        , signatories = [prover]
        }
    rawTx = baseTx {referenceInputs = [rawIn fieldBytes]}
    otherTx = baseTx {outputs = [nextOut (stepDatum (some (step3State otherTxIdBytes otherOutIdx sampleWithdrawalsRoot sampleWithdrawalCount)))]}
    red op idx edit tx =
      let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
       in Constr 1 [Constr 0 [I i, I o, op, I idx]]

-- * Step 03 (shared finalizer) ------------------------------------------------

withdrawalId1, withdrawalId2 :: Data
withdrawalId1 = Constr 0 [B (bytes 32 0x42), I 0]
withdrawalId2 = Constr 0 [B (bytes 32 0x43), I 1]

withdrawalInfo :: ByteString -> Integer -> Data -> Data
withdrawalInfo txId idx validity =
  Constr
    0
    [ Constr
        0
        [ Constr 0 [B txId, I idx]
        , B (hash28 0xb0)
        , Map []
        , toData roles.proofAddress
        , Constr 0 []
        ]
    , List [B (bytes 32 0xad), B (bytes 64 0xbe)]
    , validity
    ]

-- | Oversized (~10 KB) payable WithdrawalInfo with 150 multi-asset policy entries.
oversizedWithdrawalInfo :: ByteString -> Integer -> Data
oversizedWithdrawalInfo txId idx =
  Constr
    0
    [ Constr
        0
        [ Constr 0 [B txId, I idx]
        , B (hash28 0xb0)
        , Map [(B (bytes 28 (fromIntegral i)), Map [(B ("asset-" <> be 2 (toInteger i)), I (toInteger (i + 1)))]) | i <- [0 :: Int .. 149]]
        , toData roles.proofAddress
        , Constr 0 []
        ]
    , List [B (bytes 32 0xad), B (bytes 64 0xbe)]
    , Constr 0 []
    ]

dataRefIn :: Word8 -> Integer -> Data -> TxInInfo
dataRefIn tag idx dat =
  TxInInfo (refAt tag idx) $
    TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (hash28 0x67)))) Nothing) (adaValue 2_000_000) (inline dat) Nothing

structuredMembershipCarriage :: Integer -> Integer -> Integer -> Integer -> Data
structuredMembershipCarriage rMeta rVal rP1 rP2 =
  Constr
    1
    [ Constr
        1
        [ I 0
        , Constr
            5
            [ List
                [ Constr 0 [I rMeta]
                , Constr
                    2
                    [ List
                        [ Constr 0 [I rVal]
                        , Constr 5 [List [Constr 0 [I rP1], Constr 0 [I rP2]]]
                        ]
                    ]
                ]
            ]
        ]
    ]

depth64StructuredBundle :: (Data, Tx, Data, Tx)
depth64StructuredBundle =
  let infoBig = oversizedWithdrawalInfo badTxIdBytes badOutIdx
      (phas64, steps64) = depth64BranchMpf withdrawalId1 infoBig
      root64 = countedRoot 0 phas64 64
      st64 = step3State badTxIdBytes badOutIdx root64 64
      metaDat = List [Constr 0 [], B root64, B phas64, I 64, withdrawalId1]
      r0 = dataRefIn 0x70 0 metaDat
      r1 = dataRefIn 0x70 1 infoBig
      r2 = dataRefIn 0x70 2 (List (take 32 steps64))
      r3 = dataRefIn 0x70 3 (List (drop 32 steps64))
      r3Bad = dataRefIn 0x70 3 (List (Constr 0 [I 0, B (bytes 128 0xff)] : drop 33 steps64))
      txOk = (step3Tx roles (stepDatum (some st64))) {referenceInputs = [r0, r1, r2, r3]}
      txBad = (step3Tx roles (stepDatum (some st64))) {referenceInputs = [r0, r1, r2, r3Bad]}
      carr = structuredMembershipCarriage (refAtIdx txOk (refAt 0x70 0)) (refAtIdx txOk (refAt 0x70 1)) (refAtIdx txOk (refAt 0x70 2)) (refAtIdx txOk (refAt 0x70 3))
   in (st64, txOk, carr, txBad)

proofDatum :: Data
proofDatum = Constr 0 [B (hash28 0xb0)]

step3Tx :: Roles -> Data -> Tx
step3Tx r datum =
  let proofOut = TxOut r.proofAddress (value threadLovelace [(r.proofPolicy, tn threadTokenName, 1)]) (inline proofDatum) Nothing
      tx =
        emptyTx
          { inputs = [TxInInfo ownRef (TxOut (scriptAddress ownScript) (value threadLovelace [(r.threadPolicy, tn threadTokenName, 1)]) (inline datum) Nothing)]
          , outputs = [proofOut]
          , mint = [(r.threadPolicy, tn threadTokenName, -1), (r.proofPolicy, tn threadTokenName, 1)]
          , redeemers = [(Minting r.threadPolicy, Constr 1 [B threadTokenName]), (Minting r.proofPolicy, I 0)]
          }
      prRed = Constr 0 [B threadTokenName, I (redeemerAt tx (Minting r.threadPolicy))]
   in tx {redeemers = (Minting r.proofPolicy, prRed) : [x | x <- tx.redeemers, fst x /= Minting r.proofPolicy]}

step3Red :: Roles -> Data -> Tx -> Data
step3Red r mem tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr r.proofAddress tx), I (redeemerAt tx (Minting r.proofPolicy)), mem]]

siblingDefect :: String
siblingDefect =
  "threads of one name spent together are all satisfied by one burn or one continued output, so a thread token leaves the step scripts and can mint a fraud proof (lib/midgard/fraud-proofs/common.ak:474-517, :717, :979; PORT-STATE, Aiken defects)"

withdrawnStep3Cases :: [Case]
withdrawnStep3Cases =
  cancelCases (\t -> step3Params roles {threadPolicy = t}) threadTokenName (some st1)
    <> [ fin "1-leaf valid withdrawal commits withdrawn input" Accept roles st1 mem1
       , fin "InlineEvidence carriage wraps 1-leaf valid withdrawal" Accept roles st1 (Constr 0 [mem1])
       , spend (step3Params roles) "finalize: StructuredEvidence oversized WithdrawalInfo + depth-64 Branch MPF" Accept tx64Ok (step3Red roles carr64 tx64Ok)
       , spend (step3Params roles) "finalize: StructuredEvidence tampered depth-64 proof rejected" Reject tx64Bad (step3Red roles carr64 tx64Bad)
       , fin "2-leaf valid withdrawal with Leaf neighbor proof" Accept roles st2 mem2
       , fin "proof policy sorts first" Accept swapped st1 mem1
       , spend
          (step3Params roles)
          "finalize: among other inputs and outputs"
          Accept
          extraTx
          (step3Red roles mem1 extraTx)
       , fin "invalid withdrawal verdict (SpentWithdrawalUtxo) rejected" Reject roles stSpent memSpent
       , fin "invalid withdrawal verdict (NonExistentWithdrawalUtxo) rejected" Reject roles stDrained memDrained
       , fin "withdrawal targets different tx_id rejected" Reject roles st1 memOtherTx
       , fin "withdrawal targets different output_index rejected" Reject roles st1 memOtherIdx
       , fin "forged root (membership from another block) rejected" Reject roles st1 mem2
       , fin "wrong domain in membership rejected" Reject roles st1 (Constr 0 [Constr 1 [], B root1, B phas1, I 1, withdrawalId1, infoValid, p1])
       , fin "wrong count in membership rejected" Reject roles st1 (Constr 0 [Constr 0 [], B root1, B phas1, I 2, withdrawalId1, infoValid, p1])
       , spend (step3Params roles) "finalize: missing state (None) rejected" Reject (step3Tx roles (stepDatum none)) (step3Red roles mem1 (step3Tx roles (stepDatum none)))
       , spend (step3Params roles) "finalize: a sibling thread's token is kept" (AikenDefect siblingDefect) siblingTx (step3Red roles mem1 siblingTx)
       , spend (step3Params roles) "finalize: lovelace leaves the thread" Reject lowAdaTx (step3Red roles mem1 lowAdaTx)
       , spend
          (step3Params roles)
          "finalize: the thread is at a key address"
          (ProvenRedundant "L15: the output a spending script runs for has that script's hash as its payment credential")
          keyAddrTx
          (step3Red roles mem1 keyAddrTx)
       , spend (step3Params roles) "finalize: args extra 5th field" (ShapeOnly "the four fields are read and checked as before; the extra field is unread and reaches no output") baseTx (Constr 1 [Constr 0 [I (inputAt baseTx), I (outputAtAddr roles.proofAddress baseTx), I (redeemerAt baseTx (Minting roles.proofPolicy)), mem1, I 9]])
       ]
  where
    (_, tx64Ok, carr64, tx64Bad) = depth64StructuredBundle
    infoValid = withdrawalInfo badTxIdBytes badOutIdx (Constr 0 [])
    infoSpent = withdrawalInfo badTxIdBytes badOutIdx (Constr 2 [B (bytes 32 0x77)])
    infoDrained = withdrawalInfo badTxIdBytes badOutIdx (Constr 1 [])
    infoOtherTx = withdrawalInfo (bytes 32 0x99) badOutIdx (Constr 0 [])
    infoOtherIdx = withdrawalInfo badTxIdBytes 9 (Constr 0 [])

    (phas1, p1) = oneLeafMpf withdrawalId1 infoValid
    root1 = countedRoot 0 phas1 1
    st1 = step3State badTxIdBytes badOutIdx root1 1
    mem1 = Constr 0 [Constr 0 [], B root1, B phas1, I 1, withdrawalId1, infoValid, p1]

    (phas2, p2a, _) = twoLeafMpf (withdrawalId1, infoValid) (withdrawalId2, infoOtherTx)
    root2 = countedRoot 0 phas2 2
    st2 = step3State badTxIdBytes badOutIdx root2 2
    mem2 = Constr 0 [Constr 0 [], B root2, B phas2, I 2, withdrawalId1, infoValid, p2a]

    (phasSpent, pSpent) = oneLeafMpf withdrawalId1 infoSpent
    rootSpent = countedRoot 0 phasSpent 1
    stSpent = step3State badTxIdBytes badOutIdx rootSpent 1
    memSpent = Constr 0 [Constr 0 [], B rootSpent, B phasSpent, I 1, withdrawalId1, infoSpent, pSpent]

    (phasDrained, pDrained) = oneLeafMpf withdrawalId1 infoDrained
    rootDrained = countedRoot 0 phasDrained 1
    stDrained = step3State badTxIdBytes badOutIdx rootDrained 1
    memDrained = Constr 0 [Constr 0 [], B rootDrained, B phasDrained, I 1, withdrawalId1, infoDrained, pDrained]

    memOtherTx = Constr 0 [Constr 0 [], B root1, B phas1, I 1, withdrawalId1, infoOtherTx, p1]
    memOtherIdx = Constr 0 [Constr 0 [], B root1, B phas1, I 1, withdrawalId1, infoOtherIdx, p1]

    swapped = roles {proofPolicy = CurrencySymbol (toBuiltin (hash28 0x05))}
    baseTx = step3Tx roles (stepDatum (some st1))
    extraTx =
      baseTx
        { inputs = walletIn : lateIn : baseTx.inputs
        , outputs = walletOut : baseTx.outputs <> [walletOut]
        , redeemers = (Spending (refAt 0x66 0), I 0) : baseTx.redeemers
        }
    siblingTx =
      baseTx
        { inputs = TxInInfo (refAt 0x44 2) (threadOut ownScript (stepDatum (some st1))) : baseTx.inputs
        , outputs = baseTx.outputs <> [TxOut wallet (value 2_000_000 [(threadCs, tn threadTokenName, 1)]) NoOutputDatum Nothing]
        , redeemers = (Spending (refAt 0x44 2), I 0) : baseTx.redeemers
        }
    lowAdaTx = baseTx {outputs = [TxOut roles.proofAddress (value (threadLovelace - 1) [(roles.proofPolicy, tn threadTokenName, 1)]) (inline proofDatum) Nothing]}
    keyAddrTx = withThread ((threadOut ownScript (stepDatum (some st1))) {txOutAddress = wallet}) baseTx
    fin label expect r st mem =
      let tx = step3Tx r (stepDatum (some st))
       in spend (step3Params r) ("finalize: " <> label) expect tx (step3Red r mem tx)

-- Test tree -------------------------------------------------------------------

step3Depth64BudgetTest :: TestTree
step3Depth64BudgetTest =
  testCase "step_03 StructuredEvidence: oversized WithdrawalInfo + depth-64 Branch MPF [within L1 10B CPU / 14M MEM]" $ do
    let title = "fraud_proofs/withdrawn_input/step_03.main.spend"
        ported = case Map.lookup title preprodScripts of
          Just s -> s
          Nothing -> error $ "no ported script is titled " <> show title
        (_, tx64Ok, carr64, _) = depth64StructuredBundle
        red = step3Red roles carr64 tx64Ok
        ctx = spendingContext tx64Ok {redeemers = (Spending ownRef, red) : tx64Ok.redeemers} ownRef
    _ <- evaluate (length (show (step3Params roles, toData ctx)))
    case evaluated ported (step3Params roles <> [toData ctx]) of
      (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), ExBudget cpu mem) -> do
        assertBool ("CPU " <> show (units cpu) <> " exceeds L1 10B cap") (units cpu < 10_000_000_000)
        assertBool ("MEM " <> show (units mem) <> " exceeds L1 14M cap") (units mem < 14_000_000)
      _ -> assertFailure "expected withdrawn_input/step_03 to accept oversized depth-64 StructuredEvidence"

familyTests :: Ledger -> Text -> Int -> TestTree
familyTests ledger family fieldIdx =
  testGroup
    ("fraud_proofs/" <> show family)
    [ differentialPort ledger (t "step_01.main.spend") withdrawnStep1Cases
    , differentialPort ledger (t "step_01.main.else") (purposeCases (step1Params threadCs))
    , differentialPort ledger (t "step_02.main.spend") (withdrawnStep2Cases fieldIdx)
    , differentialPort ledger (t "step_02.main.else") (purposeCases (step2Params threadCs))
    , differentialPort ledger (t "step_03.main.spend") withdrawnStep3Cases
    , differentialPort ledger (t "step_03.main.else") (purposeCases (step3Params roles))
    ]
  where
    t s = "fraud_proofs/" <> family <> "/" <> s

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fraud_proofs/withdrawn_{input,reference_input}"
    [ familyTests ledger "withdrawn_input" 0
    , familyTests ledger "withdrawn_reference_input" 1
    , step3Depth64BudgetTest
    ]
