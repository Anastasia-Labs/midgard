{- | The four steps of the @double_spend@ fault proof against the Aiken build.

Drives all four steps on two distinct committed transactions sharing a spend
input (via direct @phas@ and published-chunk routes for steps 1-2, inline and
certified field openings for steps 3-4), plus @continueCases@, @cancelCases@,
finalize skeleton checks and @purposeCases@.
-}
module Validators.FaultProofs.DoubleSpend (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Data.Word (Word8)
import Kernels.NativeTxSupport (be, blake, fieldOf)
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, lateIn, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum, wallet, walletIn, walletOut, withThread)

-- Helpers ---------------------------------------------------------------------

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

emptyRoot :: ByteString
emptyRoot = blake ""

countedTxRoot :: ByteString -> Integer -> ByteString
countedTxRoot r n
  | n == 0 && r == emptyRoot = emptyRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialise (Constr 2 []) <> r <> serialise (I n))

inputItem :: ByteString -> Integer -> ByteString
inputItem tid index = "\x82\x58\x20" <> tid <> "\x19" <> be 2 index

witness :: ByteString
witness = "\x83" <> foldMap (h32 . bytes 32) [0x41, 0x42, 0x43]

lengths0 :: ByteString
lengths0 = "\x89" <> BS.replicate 9 0

data NativeTx = NativeTx
  { field0 :: ByteString
  , ident :: ByteString
  , compact :: ByteString
  }

nativeTx :: [ByteString] -> Word8 -> Word8 -> NativeTx
nativeTx ins feeByte code = NativeTx f0 (blake ("MidgardNativeTxBodyV1\x01" <> b)) ("\x84\x01" <> b <> h32 (blake witness) <> BS.singleton code)
  where
    f0 = fieldOf ins
    fs = [f0, fieldOf [], fieldOf [bytes 41 0xa1]]
    b = "\x8c" <> foldMap (h32 . blake) fs <> "\x18" <> BS.singleton feeByte <> "\x20\x20" <> foldMap (h32 . bytes 32) [0x34 .. 0x38] <> "\x00"

sourceOf :: NativeTx -> ByteString
sourceOf t = serialise (Constr 0 [B t.ident, Constr 0 [B t.compact, B witness, B lengths0]])

sharedInTxId, otherInTxId :: ByteString
sharedInTxId = bytes 32 0x81
otherInTxId = bytes 32 0x82

sharedInIdx :: Integer
sharedInIdx = 3

tx1, tx2, tx2Invalid :: NativeTx
tx1 = nativeTx [inputItem otherInTxId 0, inputItem sharedInTxId sharedInIdx] 0xc8 0
tx2 = nativeTx [inputItem sharedInTxId sharedInIdx, inputItem otherInTxId 1] 0xc9 0
tx2Invalid = nativeTx [inputItem sharedInTxId sharedInIdx, inputItem otherInTxId 1] 0xc9 1

-- Parameters & L1 context -----------------------------------------------------

nextHash, hubHash, sqHash, ownScript, fpPolicy :: ByteString
nextHash = hash28 0x53
hubHash = hash28 0x11
sqHash = hash28 0x22
ownScript = hash28 0x5c
fpPolicy = hash28 0x33

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

nativeParams :: CurrencySymbol -> [Data]
nativeParams thread = [B nextHash, B (symbolBytes thread), B hubHash]

step3Params :: CurrencySymbol -> [Data]
step3Params thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

step4Params :: Roles -> [Data]
step4Params r = [B (symbolBytes r.threadPolicy), B (symbolBytes r.proofPolicy), toData r.proofAddress, B fpPolicy]

headerHash, threadTokenName :: ByteString
headerHash = hash28 0x5a
threadTokenName = BS.pack [0, 0, 0, 1] <> headerHash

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

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7a

header1 :: [Data]
header1 =
  replicate 4 r31
    <> [B (countedTxRoot txPhasRoot 3)]
    <> replicate 4 r31
    <> fmap I [0, 0, 3, 0, 3, 3, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
    <> [B (hash28 0x0a), B (hash28 0x0c), I 1]
  where
    r31 = B (bytes 32 0x31)
    t0 = 1_700_000_000_000 :: Integer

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

s2State :: ByteString -> Data
s2State t1 = Constr 0 [B t1]

s3State :: ByteString -> ByteString -> Data
s3State t1 t2 = Constr 0 [B t1, B t2]

s4State :: ByteString -> ByteString -> Integer -> Data
s4State t2 inTid inIdx = Constr 0 [B t2, Constr 0 [B inTid, I inIdx]]

-- Native inclusion tx/redeemer builders ---------------------------------------

nativeTxOf :: NativeTx -> Data -> Data -> Bool -> Tx
nativeTxOf leaf spent written chunked =
  emptyTx
    { inputs = [threadIn spent]
    , referenceInputs = [hubIn sqHash, blockIn header1]
    , outputs = [nextOut written]
    , signatories = [prover]
    , withdrawals = [(if chunked then chunkCred else phasCred, 0)]
    , redeemers =
        if chunked
          then [(Rewarding chunkCred, Constr 0 [Constr 0 [], B txPhasRoot, B leaf.ident, B (blake (sourceOf leaf)), List [I 0]])]
          else [(Rewarding phasCred, List [B txPhasRoot, B leaf.ident, B (sourceOf leaf), sampleProof])]
    }

carriageRed :: NativeTx -> Bool -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
carriageRed leaf chunked edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
      args = Constr 0 [I i, I o, I (refAtIdx tx hubRef), I (refAtIdx tx blockRef), B leaf.ident, B (sourceOf leaf), B txPhasRoot, if chunked then List [I 0] else sampleProof]
   in Constr 1 [Constr (if chunked then 1 else 0) [args]]

-- * Step 01 -------------------------------------------------------------------

step1Cases :: [Case]
step1Cases =
  cancelCases nativeParams threadTokenName none
    <> continueCases "continue" (nativeParams threadCs) threadCs threadTokenName baseTx (carriageRed tx1 False)
    <> [ spend (nativeParams threadCs) "continue: published-chunk route" Accept chunkTx (carriageRed tx1 True id chunkTx)
       , spend (nativeParams threadCs) "continue: spent thread with Some state rejected" Reject (withThread (threadOut ownScript (stepDatum (some (s2State tx1.ident)))) baseTx) (carriageRed tx1 False id baseTx)
       , spend (nativeParams threadCs) "continue: validity code 1 rejected" Reject invTx (carriageRed tx2Invalid False id invTx)
       , spend (nativeParams threadCs) "continue: wrong output tx1_id rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (s2State tx2.ident)))]}) (carriageRed tx1 False id baseTx)
       , spend (nativeParams threadCs) "continue: output state extra field rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (Constr 0 [B tx1.ident, I 9])))]}) (carriageRed tx1 False id baseTx)
       , spend (nativeParams threadCs) "continue: output state constructor 1 rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (Constr 1 [B tx1.ident])))]}) (carriageRed tx1 False id baseTx)
       ]
  where
    written = stepDatum (some (s2State tx1.ident))
    baseTx = nativeTxOf tx1 (stepDatum none) written False
    chunkTx = nativeTxOf tx1 (stepDatum none) written True
    invTx = nativeTxOf tx2Invalid (stepDatum none) (stepDatum (some (s2State tx2Invalid.ident))) False

-- * Step 02 -------------------------------------------------------------------

step2Cases :: [Case]
step2Cases =
  cancelCases nativeParams threadTokenName (some (s2State tx1.ident))
    <> continueCases "continue" (nativeParams threadCs) threadCs threadTokenName baseTx (carriageRed tx2 False)
    <> [ spend (nativeParams threadCs) "continue: published-chunk route" Accept chunkTx (carriageRed tx2 True id chunkTx)
       , spend (nativeParams threadCs) "continue: same tx presented twice rejected" Reject sameTx (carriageRed tx1 False id sameTx)
       , spend (nativeParams threadCs) "continue: validity code 1 rejected" Reject invTx (carriageRed tx2Invalid False id invTx)
       , spend (nativeParams threadCs) "continue: missing input state (None) rejected" Reject (withThread (threadOut ownScript (stepDatum none)) baseTx) (carriageRed tx2 False id baseTx)
       , spend (nativeParams threadCs) "continue: wrong output tx1_id rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (s3State tx2.ident tx2.ident)))]}) (carriageRed tx2 False id baseTx)
       , spend (nativeParams threadCs) "continue: wrong output tx2_id rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (s3State tx1.ident (bytes 32 0xee))))]}) (carriageRed tx2 False id baseTx)
       , spend (nativeParams threadCs) "continue: output state extra field rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (Constr 0 [B tx1.ident, B tx2.ident, I 9])))]}) (carriageRed tx2 False id baseTx)
       ]
  where
    spent = stepDatum (some (s2State tx1.ident))
    written = stepDatum (some (s3State tx1.ident tx2.ident))
    baseTx = nativeTxOf tx2 spent written False
    chunkTx = nativeTxOf tx2 spent written True
    sameTx = nativeTxOf tx1 spent (stepDatum (some (s3State tx1.ident tx1.ident))) False
    invTx = nativeTxOf tx2Invalid spent (stepDatum (some (s3State tx1.ident tx2Invalid.ident))) False

-- * Step 03 -------------------------------------------------------------------

inlineOpening :: ByteString -> ByteString -> Data
inlineOpening compactBytes preimage = Constr 0 [B compactBytes, Constr 0 [B preimage]]

rawIn :: ByteString -> TxInInfo
rawIn preimage =
  TxInInfo rawRef $
    TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (hash28 0x66)))) Nothing) (adaValue 2_000_000) (inline (B preimage)) Nothing

step3Cases :: [Case]
step3Cases =
  cancelCases step3Params threadTokenName (some stIn)
    <> continueCases "continue" (step3Params threadCs) threadCs threadTokenName baseTx (red inlineOp 1)
    <> [ spend (step3Params threadCs) "continue: raw reference UTxO field opening" Accept rawTx (red (Constr 0 [B tx1.compact, Constr 1 [I (refAtIdx rawTx rawRef)]]) 1 id rawTx)
       , spend (step3Params threadCs) "continue: substituted preimage rejected" Reject baseTx (red (inlineOpening tx1.compact (fieldOf [inputItem (bytes 32 0x31) 1])) 0 id baseTx)
       , spend (step3Params threadCs) "continue: tx2 compact CBOR substituted for tx1 rejected" Reject baseTx (red (inlineOpening tx2.compact tx2.field0) 0 id baseTx)
       , spend (step3Params threadCs) "continue: out-of-range index 2 rejected" Reject baseTx (red inlineOp 2 id baseTx)
       , spend (step3Params threadCs) "continue: negative index -1 rejected" Reject baseTx (red inlineOp (-1) id baseTx)
       , spend (step3Params threadCs) "continue: missing state (None) rejected" Reject (withThread (threadOut ownScript (stepDatum none)) baseTx) (red inlineOp 1 id baseTx)
       , spend (step3Params threadCs) "continue: wrong output tx2_id rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (s4State tx1.ident sharedInTxId sharedInIdx)))]}) (red inlineOp 1 id baseTx)
       , spend (step3Params threadCs) "continue: wrong output double_spent_input rejected" Reject (baseTx {outputs = [nextOut (stepDatum (some (s4State tx2.ident otherInTxId 0)))]}) (red inlineOp 1 id baseTx)
       ]
  where
    stIn = s3State tx1.ident tx2.ident
    stOut = s4State tx2.ident sharedInTxId sharedInIdx
    inlineOp = inlineOpening tx1.compact tx1.field0
    baseTx =
      emptyTx
        { inputs = [threadIn (stepDatum (some stIn))]
        , outputs = [nextOut (stepDatum (some stOut))]
        , signatories = [prover]
        }
    rawTx = baseTx {referenceInputs = [rawIn tx1.field0]}
    red op idx edit tx =
      let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
       in Constr 1 [Constr 0 [I i, I o, op, I idx]]

-- * Step 04 (finalizer) -------------------------------------------------------

proofDatum :: Data
proofDatum = Constr 0 [B (hash28 0xb0)]

step4Tx :: Roles -> Data -> [TxInInfo] -> Tx
step4Tx r datum refs =
  let proofOut = TxOut r.proofAddress (value threadLovelace [(r.proofPolicy, tn threadTokenName, 1)]) (inline proofDatum) Nothing
      tx =
        emptyTx
          { inputs = [TxInInfo ownRef (TxOut (scriptAddress ownScript) (value threadLovelace [(r.threadPolicy, tn threadTokenName, 1)]) (inline datum) Nothing)]
          , referenceInputs = refs
          , outputs = [proofOut]
          , mint = [(r.threadPolicy, tn threadTokenName, -1), (r.proofPolicy, tn threadTokenName, 1)]
          , redeemers = [(Minting r.threadPolicy, Constr 1 [B threadTokenName]), (Minting r.proofPolicy, I 0)]
          }
      prRed = Constr 0 [B threadTokenName, I (redeemerAt tx (Minting r.threadPolicy))]
   in tx {redeemers = (Minting r.proofPolicy, prRed) : [x | x <- tx.redeemers, fst x /= Minting r.proofPolicy]}

step4Red :: Roles -> Data -> Integer -> Tx -> Data
step4Red r op idx tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr r.proofAddress tx), I (redeemerAt tx (Minting r.proofPolicy)), op, I idx]]

siblingDefect :: String
siblingDefect =
  "threads of one name spent together are all satisfied by one burn or one continued output, so a thread token leaves the step scripts and can mint a fraud proof (lib/midgard/fraud-proofs/common.ak:474-517, :717, :979; PORT-STATE, Aiken defects)"

step4Cases :: [Case]
step4Cases =
  cancelCases (\t -> step4Params roles {threadPolicy = t}) threadTokenName (some stIn)
    <> [ spend (step4Params roles) "finalize: shared spend input finalizes double-spend fault" Accept baseTx (step4Red roles inlineOp 0 baseTx)
       , spend (step4Params roles) "finalize: raw reference UTxO field opening" Accept rawTx (step4Red roles (Constr 0 [B tx2.compact, Constr 1 [I (refAtIdx rawTx rawRef)]]) 0 rawTx)
       , spend (step4Params swapped) "finalize: proof policy sorts first" Accept swappedTx (step4Red swapped inlineOp 0 swappedTx)
       , spend (step4Params roles) "finalize: among other inputs and outputs" Accept extraTx (step4Red roles inlineOp 0 extraTx)
       , spend (step4Params roles) "finalize: disjoint input at index 1 rejected" Reject baseTx (step4Red roles inlineOp 1 baseTx)
       , spend (step4Params roles) "finalize: carried input not in tx2 rejected" Reject disjointStateTx (step4Red roles inlineOp 0 disjointStateTx)
       , spend (step4Params roles) "finalize: substituted preimage rejected" Reject baseTx (step4Red roles (inlineOpening tx2.compact (fieldOf [inputItem sharedInTxId sharedInIdx])) 0 baseTx)
       , spend (step4Params roles) "finalize: tx1 compact CBOR substituted for tx2 rejected" Reject baseTx (step4Red roles (inlineOpening tx1.compact tx1.field0) 1 baseTx)
       , spend (step4Params roles) "finalize: out-of-range index 2 rejected" Reject baseTx (step4Red roles inlineOp 2 baseTx)
       , spend (step4Params roles) "finalize: negative index -1 rejected" Reject baseTx (step4Red roles inlineOp (-1) baseTx)
       , spend (step4Params roles) "finalize: missing state (None) rejected" Reject noneTx (step4Red roles inlineOp 0 noneTx)
       , spend (step4Params roles) "finalize: a sibling thread's token is kept" (AikenDefect siblingDefect) siblingTx (step4Red roles inlineOp 0 siblingTx)
       , spend (step4Params roles) "finalize: lovelace leaves the thread" Reject lowAdaTx (step4Red roles inlineOp 0 lowAdaTx)
       , spend
          (step4Params roles)
          "finalize: the thread is at a key address"
          (ProvenRedundant "L15: the output a spending script runs for has that script's hash as its payment credential")
          keyAddrTx
          (step4Red roles inlineOp 0 keyAddrTx)
       , spend (step4Params roles) "finalize: args extra 6th field" (ShapeOnly "the five fields are read and checked as before; the extra field is unread and reaches no output") baseTx (Constr 1 [Constr 0 [I (inputAt baseTx), I (outputAtAddr roles.proofAddress baseTx), I (redeemerAt baseTx (Minting roles.proofPolicy)), inlineOp, I 0, I 9]])
       ]
  where
    stIn = s4State tx2.ident sharedInTxId sharedInIdx
    inlineOp = inlineOpening tx2.compact tx2.field0
    swapped = roles {proofPolicy = CurrencySymbol (toBuiltin (hash28 0x05))}
    baseTx = step4Tx roles (stepDatum (some stIn)) []
    rawTx = step4Tx roles (stepDatum (some stIn)) [rawIn tx2.field0]
    swappedTx = step4Tx swapped (stepDatum (some stIn)) []
    extraTx =
      baseTx
        { inputs = walletIn : lateIn : baseTx.inputs
        , outputs = walletOut : baseTx.outputs <> [walletOut]
        , redeemers = (Spending (refAt 0x66 0), I 0) : baseTx.redeemers
        }
    disjointStateTx = step4Tx roles (stepDatum (some (s4State tx2.ident (bytes 32 0x99) 7))) []
    noneTx = step4Tx roles (stepDatum none) []
    siblingTx =
      baseTx
        { inputs = TxInInfo (refAt 0x44 2) (threadOut ownScript (stepDatum (some stIn))) : baseTx.inputs
        , outputs = baseTx.outputs <> [TxOut wallet (value 2_000_000 [(threadCs, tn threadTokenName, 1)]) NoOutputDatum Nothing]
        , redeemers = (Spending (refAt 0x44 2), I 0) : baseTx.redeemers
        }
    lowAdaTx = baseTx {outputs = [TxOut roles.proofAddress (value (threadLovelace - 1) [(roles.proofPolicy, tn threadTokenName, 1)]) (inline proofDatum) Nothing]}
    keyAddrTx = withThread ((threadOut ownScript (stepDatum (some stIn))) {txOutAddress = wallet}) baseTx

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fraud_proofs/double_spend"
    [ differentialPort ledger "fraud_proofs/double_spend/step_01.main.spend" step1Cases
    , differentialPort ledger "fraud_proofs/double_spend/step_01.main.else" (purposeCases (nativeParams threadCs))
    , differentialPort ledger "fraud_proofs/double_spend/step_02.main.spend" step2Cases
    , differentialPort ledger "fraud_proofs/double_spend/step_02.main.else" (purposeCases (nativeParams threadCs))
    , differentialPort ledger "fraud_proofs/double_spend/step_03.main.spend" step3Cases
    , differentialPort ledger "fraud_proofs/double_spend/step_03.main.else" (purposeCases (step3Params threadCs))
    , differentialPort ledger "fraud_proofs/double_spend/step_04.main.spend" step4Cases
    , differentialPort ledger "fraud_proofs/double_spend/step_04.main.else" (purposeCases (step4Params roles))
    ]
