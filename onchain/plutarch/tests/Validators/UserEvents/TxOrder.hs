module Validators.UserEvents.TxOrder (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.List (elemIndex, sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "user_events/tx_order_v1"
    [ differentialPort ledger "user_events/tx_order_v1.spend.spend" spendCases
    , differentialPort ledger "user_events/tx_order_v1.spend.else" spendPurposeCases
    , differentialPort ledger "user_events/tx_order_v1.mint.mint" mintCases
    , differentialPort ledger "user_events/tx_order_v1.mint.else" mintPurposeCases
    ]

-- * Bytes, hashes and names

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

hex :: ByteString -> ByteString
hex = either error id . Base16.decode

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

blake224 :: ByteString -> ByteString
blake224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

len :: ByteString -> Integer
len = toInteger . BS.length

hubH, sqH, depositHistoryH, withdrawalHistoryH, orderH, certH, otherH, lowH, ownerKey :: ByteString
hubH = bs 28 0x11
sqH = bs 28 0x22
depositHistoryH = bs 28 0xe7
withdrawalHistoryH = bs 28 0xe8
orderH = bs 28 0x55
certH = bs 28 0x66
otherH = bs 28 0x99
lowH = bs 28 0x03
ownerKey = bs 28 0x77

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tok :: ByteString -> TokenName
tok = TokenName . toBuiltin

orderCS :: CurrencySymbol
orderCS = cs orderH

ref :: Word8 -> Integer -> TxOutRef
ref b = TxOutRef (TxId (toBuiltin (bs 32 b)))

inlineD :: Data -> OutputDatum
inlineD = OutputDatum . Datum . dataToBuiltinData

scriptAddr, keyAddr :: ByteString -> Address
scriptAddr h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing
keyAddr h = Address (PubKeyCredential (PubKeyHash (toBuiltin h))) Nothing

orderAddress, refundAddress :: Address
orderAddress = scriptAddr orderH
refundAddress = keyAddr ownerKey

-- | @env.empty_merkle_tree_root@.
emptyRoot :: ByteString
emptyRoot = hex "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8"

-- | @blake2b_256(#"f6")@.
nullF6 :: ByteString
nullF6 = blake "\xf6"

-- | The position of a reference among inputs in ledger order.
position :: [TxInInfo] -> TxOutRef -> Integer
position ins r = toInteger . fromMaybe (error "no such input") $ elemIndex r (sort (txInInfoOutRef <$> ins))

-- * The hub oracle

hubDatum :: Data
hubDatum =
  Constr 0 $
    [B (bs 28 0xe0), B (bs 28 0xe1), B (bs 28 0xe2), B (bs 28 0xe3), B sqH, B (bs 28 0xe5), B (bs 28 0xe6), B depositHistoryH, B withdrawalHistoryH, B orderH]
      <> (toData . scriptAddr . bs 28 <$> [0xd0 .. 0xd8])
      <> [toData orderAddress, toData (scriptAddr (bs 28 0xda)), B (bs 28 0xdb), B (bs 28 0xdc), toData (scriptAddr (bs 28 0xdd))]

hubRef :: TxOutRef
hubRef = ref 0x10 0

hubWith :: Address -> Value -> OutputDatum -> TxInInfo
hubWith address v datum = TxInInfo hubRef (TxOut address v datum Nothing)

hubValue :: Value
hubValue = value 2_000_000 [(cs hubH, tok "MIDGARD_HUB_ORACLE", 1)]

hubInput :: TxInInfo
hubInput = hubWith (scriptAddr hubH) hubValue (inlineD hubDatum)

-- | Hub UTxOs that are not the authentic one, each for one reason.
badHubs :: [(String, TxInInfo)]
badHubs =
  [ ("the hub UTxO is at a key address", hubWith (keyAddr hubH) hubValue (inlineD hubDatum))
  , ("the hub UTxO is at another script", hubWith (scriptAddr otherH) hubValue (inlineD hubDatum))
  , ("the hub token has another name", hubWith (scriptAddr hubH) (value 2_000_000 [(cs hubH, tok "MIDGARD_HUB_ORACLF", 1)]) (inlineD hubDatum))
  , ("the hub token is of another policy", hubWith (scriptAddr hubH) (value 2_000_000 [(cs otherH, tok "MIDGARD_HUB_ORACLE", 1)]) (inlineD hubDatum))
  , ("the hub UTxO holds a second asset", hubWith (scriptAddr hubH) (value 2_000_000 [(cs hubH, tok "MIDGARD_HUB_ORACLE", 1), (cs otherH, tok "x", 1)]) (inlineD hubDatum))
  , ("the hub UTxO holds two hub tokens", hubWith (scriptAddr hubH) (value 2_000_000 [(cs hubH, tok "MIDGARD_HUB_ORACLE", 2)]) (inlineD hubDatum))
  , ("the hub UTxO holds no token", hubWith (scriptAddr hubH) (adaValue 2_000_000) (inlineD hubDatum))
  , ("the hub datum is a hash", hubWith (scriptAddr hubH) hubValue (OutputDatumHash (DatumHash (toBuiltin (bs 32 1)))))
  ]

-- * CBOR

be :: Int -> Integer -> ByteString
be n x = BS.pack [fromInteger (x `div` (256 ^ i) `mod` 256) | i <- reverse [0 .. n - 1]]

-- | The minimal head of a major type (given by its first tag) and an argument.
headOf :: Word8 -> Integer -> ByteString
headOf base n
  | n < 24 = BS.singleton (base + fromInteger n)
  | n < 0x100 = BS.cons (base + 24) (be 1 n)
  | n < 0x1_0000 = BS.cons (base + 25) (be 2 n)
  | n < 0x1_0000_0000 = BS.cons (base + 26) (be 4 n)
  | otherwise = BS.cons (base + 27) (be 8 n)

cuint, cint, carray, cmap :: Integer -> ByteString
cuint = headOf 0
cint n = if n >= 0 then cuint n else headOf 0x20 (-1 - n)
carray = headOf 0x80
cmap = headOf 0xa0

cbytes :: ByteString -> ByteString
cbytes b = headOf 0x40 (len b) <> b

-- | A field preimage: the array head and each item as a byte string.
preimage :: [ByteString] -> ByteString
preimage items = carray (toInteger (length items)) <> foldMap cbytes items

inputItem :: Word8 -> Integer -> ByteString
inputItem b i = "\x82" <> cbytes (bs 32 b) <> "\x19" <> be 2 i

witnessItem :: Word8 -> ByteString
witnessItem b = "\x82" <> cbytes (bs 32 b) <> cbytes (bs 64 b)

valueCbor :: Integer -> [(ByteString, [(ByteString, Integer)])] -> ByteString
valueCbor coin assets =
  "\x82"
    <> cuint coin
    <> cmap (toInteger (length assets))
    <> foldMap (\(p, as) -> cbytes p <> cmap (toInteger (length as)) <> foldMap (\(n, q) -> cbytes n <> cuint q) as) assets

outputItem2, outputItem3 :: ByteString -> ByteString -> ByteString
outputItem2 address v = "\xa2\x00" <> cbytes address <> "\x01" <> v
outputItem3 address v = "\xa3\x00" <> cbytes address <> "\x01" <> v <> "\x02" <> cbytes "datum"

mintItem :: ByteString -> [(ByteString, Integer)] -> ByteString
mintItem policy assets = "\x82" <> cbytes policy <> cmap (toInteger (length assets)) <> foldMap (\(n, q) -> cbytes n <> cint q) assets

scriptItem :: ByteString -> ByteString
scriptItem payload = "\x82\x00" <> cbytes payload

-- * The order's proof source

-- | The nine field preimages and the body's scalars, already encoded.
data Body = Body
  { pre :: [ByteString]
  , feeB, startB, endB, networkB :: ByteString
  , integrity, aux :: ByteString
  }

data Source = Source {compactS, witnessSetS, lengthsS, txIdS, commitmentS :: ByteString}

body0 :: Body
body0 =
  Body
    { pre = preimage [inputItem 0xa1 0] : replicate 8 (preimage [])
    , feeB = cuint 170_000
    , startB = cint (-1)
    , endB = cint (-1)
    , networkB = cuint 0
    , integrity = nullF6
    , aux = nullF6
    }

-- | The body with the given field preimages (by field index).
withFields :: [(Int, ByteString)] -> Body -> Body
withFields changes b = b {pre = [fromMaybe p (lookup i changes) | (i, p) <- zip [0 ..] b.pre]}

h32 :: ByteString -> ByteString
h32 = cbytes

bodyCbor :: Body -> ByteString
bodyCbor b =
  "\x8c" <> c 0 <> c 1 <> c 2 <> b.feeB <> b.startB <> b.endB <> c 3 <> c 4 <> c 5 <> h32 b.integrity <> h32 b.aux <> b.networkB
  where
    c i = h32 (blake (b.pre !! i))

wsCbor :: Body -> ByteString
wsCbor b = "\x83" <> c 7 <> c 6 <> c 8
  where
    c i = h32 (blake (b.pre !! i))

lengthsCbor :: Body -> ByteString
lengthsCbor b = "\x89" <> foldMap (cuint . len) b.pre

-- | The source of a compact transaction, with the id and commitment it gives.
sealCompact :: ByteString -> ByteString -> ByteString -> Source
sealCompact c ws ls =
  Source
    { compactS = c
    , witnessSetS = ws
    , lengthsS = ls
    , txIdS = blake ("MidgardNativeTxBodyV1\x01" <> BS.take (BS.length c - 36) (BS.drop 2 c))
    , commitmentS = blake ("MidgardForcedTxProofSourceV1\x01\x83" <> cbytes c <> cbytes ws <> cbytes ls)
    }

seal :: ByteString -> ByteString -> ByteString -> Source
seal body ws = sealCompact ("\x83\x01" <> body <> h32 (blake ws)) ws

sourceOf :: Body -> Source
sourceOf b = seal (bodyCbor b) (wsCbor b) (lengthsCbor b)

sourceData :: Source -> Data
sourceData s = Constr 0 [B s.compactS, B s.witnessSetS, B s.lengthsS]

-- | One inline carriage entry per field with material, in field order.
inlineCarriage :: Body -> [Data]
inlineCarriage b = [Constr 0 [B p] | p <- b.pre, p /= "\x80"]

-- * The order

nonceRef :: TxOutRef
nonceRef = ref 0x33 4

nonce :: ByteString
nonce = blake (serialised (toData nonceRef))

-- | @env.user_events_witness_script_prefix@.
witnessPrefix :: ByteString
witnessPrefix = preprodTesting.userEventsWitnessScriptPrefix

-- | The hash of the witness script applied to a nonce.
witnessOf :: ByteString -> ByteString
witnessOf n = blake224 (BS.cons 3 witnessPrefix <> n <> "\x00\x01")

witnessCred :: ByteString -> Credential
witnessCred = ScriptCredential . ScriptHash . toBuiltin . witnessOf

-- | The parts of an order datum.
data D = D {dId, dTxId, dCommitment, dSource, dInclusion, dWitness, dAddress, dRefundDatum :: Data}

datumOf :: D -> Data
datumOf d =
  Constr 0 [Constr 0 [d.dId, Constr 0 [d.dTxId, d.dCommitment, d.dSource]], d.dInclusion, d.dWitness, d.dAddress, d.dRefundDatum]

orderD :: Source -> D
orderD src =
  D
    { dId = toData nonceRef
    , dTxId = B src.txIdS
    , dCommitment = B src.commitmentS
    , dSource = sourceData src
    , dInclusion = I 302_000
    , dWitness = B (witnessOf nonce)
    , dAddress = toData refundAddress
    , dRefundDatum = Constr 0 []
    }

-- * Mint cases

data M = M
  { mOtherInputs :: [TxInInfo]
  , mNonceIndex :: Maybe Integer
  , mRefs :: [TxInInfo]
  , mHub :: TxInInfo
  , mHubIndex :: Maybe Integer
  , mD :: D
  , mOutAddress :: Address
  , mOutValue :: Value
  , mOutDatum :: Maybe OutputDatum
  , mOutScript :: Maybe ScriptHash
  , mOutputsBefore :: [TxOut]
  , mOutputIndex :: Maybe Integer
  , mMinted :: [(CurrencySymbol, TokenName, Integer)]
  , mCerts :: [TxCert]
  , mWitnessRedeemer :: Data
  , mWitnessIndex :: Maybe Integer
  , mOtherRedeemers :: [(ScriptPurpose, Data)]
  , mRange :: POSIXTimeRange
  , mCarriage :: Data
  , mEvent :: Maybe Data
  , mRedeemer :: Maybe Data
  }

closed :: Integer -> Integer -> POSIXTimeRange
closed a b = Interval (LowerBound (Finite (POSIXTime a)) True) (UpperBound (Finite (POSIXTime b)) True)

-- | The authentication of an order with the given source, carriage and
-- reference inputs beside the hub.
baseM :: Source -> [Data] -> [TxInInfo] -> M
baseM src carriage refs =
  M
    { mOtherInputs = []
    , mNonceIndex = Nothing
    , mRefs = refs
    , mHub = hubInput
    , mHubIndex = Nothing
    , mD = orderD src
    , mOutAddress = orderAddress
    , mOutValue = value 5_000_000 [(orderCS, tok nonce, 1)]
    , mOutDatum = Nothing
    , mOutScript = Nothing
    , mOutputsBefore = []
    , mOutputIndex = Nothing
    , mMinted = [(orderCS, tok nonce, 1)]
    , mCerts = [TxCertRegStaking (witnessCred nonce) Nothing]
    , mWitnessRedeemer = Constr 0 [B orderH]
    , mWitnessIndex = Nothing
    , mOtherRedeemers = []
    , mRange = closed 1_000 2_000
    , mCarriage = List carriage
    , mEvent = Nothing
    , mRedeemer = Nothing
    }

mintParams :: [Data]
mintParams = [B hubH, B certH]

walletInput :: TxOutRef -> TxInInfo
walletInput r = TxInInfo r (TxOut refundAddress (adaValue 10_000_000) NoOutputDatum Nothing)

mintTx :: M -> Tx
mintTx m =
  emptyTx
    { inputs = ins
    , referenceInputs = refs
    , outputs = m.mOutputsBefore <> [TxOut m.mOutAddress m.mOutValue (fromMaybe (inlineD (datumOf m.mD)) m.mOutDatum) m.mOutScript]
    , mint = m.mMinted
    , certs = m.mCerts
    , validRange = m.mRange
    , redeemers = (Minting orderCS, redeemer) : (Certifying 0 (head m.mCerts), m.mWitnessRedeemer) : m.mOtherRedeemers
    }
  where
    ins = walletInput nonceRef : m.mOtherInputs
    refs = m.mHub : m.mRefs
    scriptsBefore = toInteger (length [() | (Minting _, _) <- m.mOtherRedeemers]) + toInteger (length [() | (Spending _, _) <- m.mOtherRedeemers])
    event =
      Constr
        0
        [ I (fromMaybe (position ins nonceRef) m.mNonceIndex)
        , I (fromMaybe (toInteger (length m.mOutputsBefore)) m.mOutputIndex)
        , I (fromMaybe (position refs hubRef) m.mHubIndex)
        , I (fromMaybe (1 + scriptsBefore) m.mWitnessIndex)
        ]
    redeemer = fromMaybe (Constr 0 [fromMaybe event m.mEvent, m.mCarriage]) m.mRedeemer

mintCase :: String -> Expect -> M -> Case
mintCase label verdict m = Case label mintParams (mintingContext (mintTx m) orderCS) verdict

-- | A reference input whose inline datum is a field's bytes.
rawInput :: TxOutRef -> Data -> TxInInfo
rawInput r d = TxInInfo r (TxOut refundAddress (adaValue 3_000_000) (inlineD d) Nothing)

chunkK :: Int
chunkK = 15_148

chunksOf :: ByteString -> [ByteString]
chunksOf b = if BS.length b <= chunkK then [b] else BS.take chunkK b : chunksOf (BS.drop chunkK b)

certName :: TokenName
certName = tok "MIDGARD_FIELD_PREIMAGE_CERT"

-- | The certificate datum of a field of a source, over the given chunks.
certificate :: Source -> Integer -> ByteString -> [ByteString] -> Data
certificate src index p chunks =
  Constr 0 [B ownerKey, B src.txIdS, I index, B (blake p), I (len p), List (B . blake <$> chunks)]

certInput :: TxOutRef -> Value -> Data -> TxInInfo
certInput r v d = TxInInfo r (TxOut (scriptAddr certH) v (inlineD d) Nothing)

certValue :: Value
certValue = value 2_000_000 [(cs certH, certName, 1)]

-- | A body with every field but the redeemers holding material.
richBody :: Body
richBody =
  withFields
    [ (0, preimage [inputItem 0xa1 0, inputItem 0xa1 7, inputItem 0xa2 65_535])
    , (1, preimage [inputItem 0xb1 2])
    ,
      ( 2
      , preimage
          [ outputItem2 (bs 29 0x61) (cuint 2_000_000)
          , outputItem3 (bs 57 0x01) (valueCbor 3_000_000 [(bs 28 0xc1, [("", 1), ("token", 0x1_0000_0000)]), (bs 28 0xc2, [(bs 32 0xee, 700)])])
          , outputItem3 (bs 29 0x61) (valueCbor 5 [])
          , outputItem2 (bs 29 0x71) (valueCbor 1_000_000 [(bs 28 0xc1, [("a", 2)])])
          ]
      )
    , (3, preimage [bs 28 0x31, bs 28 0x32])
    , (4, preimage [bs 28 0x41])
    ,
      ( 5
      , preimage
          [ mintItem (bs 28 0x01) [("", 5), ("a", -1), ("ab", 300), ("b", -70_000)]
          , mintItem (bs 28 0x02) [(bs 32 0x10, -0x1_0000_0000)]
          ]
      )
    , (6, preimage [scriptItem (bs 5 0x80), scriptItem (bs 40 0x81), scriptItem (bs 300 0x82), scriptItem ""])
    , (7, preimage [witnessItem 0x51, witnessItem 0x52])
    ]
    body0 {networkB = cuint 1, feeB = cuint 0x1_0000_0001, startB = cint 70_000}

-- | Field 0 over two chunks (400 inputs) and field 3 over three (1,011 hashes).
bigInputs, bigObservers :: ByteString
bigInputs = preimage [inputItem 0xa1 i | i <- [0 .. 399]]
bigObservers = preimage [be 2 i <> bs 26 0x3a | i <- [0 .. 1010]]

mintCases :: [Case]
mintCases =
  authenticateAccepts
    <> authenticateRejects
    <> datumRejects
    <> sourceRejects
    <> carriageCases
    <> admissionRejects
    <> burnCases
    <> mintShapeCases

simple :: M
simple = baseM src0 (inlineCarriage body0) []

src0 :: Source
src0 = sourceOf body0

-- | An order whose body is the given one, carried inline.
inlineM :: Body -> M
inlineM b = baseM (sourceOf b) (inlineCarriage b) []

withD :: (D -> D) -> M -> M
withD f m = m {mD = f m.mD}

authenticateAccepts :: [Case]
authenticateAccepts =
  [ mintCase "AuthenticateEvent: one spend input, carried inline" Accept simple
  , mintCase "AuthenticateEvent: every field but the redeemers, carried inline" Accept (inlineM richBody)
  , mintCase
      "AuthenticateEvent: beside other inputs, outputs, mints and reference inputs"
      Accept
      (inlineM richBody)
        { mOtherInputs = [walletInput (ref 0x01 0), walletInput (ref 0x33 3), walletInput (ref 0x33 5)]
        , mRefs = [rawInput (ref 0x02 0) (B "x"), rawInput (ref 0x40 0) (I 1)]
        , mOutputsBefore = [TxOut refundAddress (adaValue 1_000_000) NoOutputDatum Nothing, TxOut orderAddress (adaValue 1_000_000) NoOutputDatum Nothing]
        , mMinted = [(cs lowH, tok "low", 3), (orderCS, tok nonce, 1), (cs otherH, tok nonce, 1)]
        , mOtherRedeemers = [(Minting (cs lowH), I 0), (Minting (cs otherH), I 0)]
        , mCerts = [TxCertRegStaking (witnessCred nonce) (Just 2_000_000), TxCertRegStaking (witnessCred "other") Nothing]
        }
  , mintCase "AuthenticateEvent: an exclusive upper bound, one millisecond later" Accept simple {mRange = Interval (LowerBound (Finite 999) False) (UpperBound (Finite 2_001) False)}
  , mintCase "AuthenticateEvent: a range of the greatest length" Accept (withD (\d -> d {dInclusion = I 901_000}) simple) {mRange = closed 1_000 601_000}
  , mintCase
      "AuthenticateEvent: a script refund address with a script stake part, a datum hash"
      Accept
      ( withD
          (\d -> d {dAddress = toData (Address (ScriptCredential (ScriptHash (toBuiltin otherH))) (Just (StakingHash (ScriptCredential (ScriptHash (toBuiltin lowH)))))), dRefundDatum = Constr 1 [B (bs 32 0x0d)]})
          simple
      )
  , mintCase
      "AuthenticateEvent: a key stake part, an inline refund datum"
      Accept
      ( withD
          (\d -> d {dAddress = toData (Address (PubKeyCredential (PubKeyHash (toBuiltin ownerKey))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin lowH)))))), dRefundDatum = Constr 2 [List [I 1, B "any"]]})
          simple
      )
  , mintCase "AuthenticateEvent: a script integrity hash without observers" Accept (inlineM body0 {integrity = bs 32 0x1f, networkB = cuint 255})
  , mintCase "AuthenticateEvent: a script integrity hash and observers on a tagged network" Accept (inlineM (withFields [(3, preimage [bs 28 0x31])] body0 {integrity = bs 32 0x1f, networkB = cuint 1}))
  , mintCase "AuthenticateEvent: observers on the untagged network, no script integrity hash" Accept (inlineM (withFields [(3, preimage [bs 28 0x31])] body0 {networkB = cuint 255}))
  , mintCase "AuthenticateEvent: 24 and 256 items under two- and three-byte array heads" Accept (inlineM (withFields [(0, preimage [inputItem 0xa1 i | i <- [0 .. 23]]), (4, preimage [be 2 i <> bs 26 4 | i <- [0 .. 255]])] body0))
  , mintCase
      "AuthenticateEvent: every field longer than 255 bytes, the lengths past 23"
      Accept
      ( inlineM
          ( withFields
              [ (0, preimage [inputItem 0xa1 i | i <- [0 .. 6]])
              , (1, preimage [inputItem 0xb1 i | i <- [0 .. 6]])
              , (2, preimage [outputItem3 (bs 57 0x01) (valueCbor 3_000_000 [(bs 28 0xc1, [(be 2 i, 5) | i <- [0 .. 60]])])])
              , (3, preimage [bs 28 i | i <- [1 .. 9]])
              , (4, preimage [bs 28 i | i <- [1 .. 9]])
              , (5, preimage [mintItem (bs 28 i) [(be 2 j, -3) | j <- [0 .. 20]] | i <- [1 .. 4]])
              , (6, preimage [scriptItem (bs 300 0x82)])
              , (7, preimage [witnessItem 0x51, witnessItem 0x52, witnessItem 0x53])
              ]
              body0 {networkB = cuint 1}
          )
      )
  , mintCase "AuthenticateEvent: an output whose value is exactly 5,000 bytes" Accept (inlineM (withFields [(2, preimage [outputItem2 (bs 29 0x61) (bs 5_000 0x00), outputItem3 (bs 29 0x61) bigValue])] body0))
  , let b = withFields [(1, preimage [inputItem 0xb1 2])] body0
        raw = ref 0x05 0
        m = baseM (sourceOf b) [] [rawInput raw (B (b.pre !! 1)), rawInput (ref 0x06 1) (B (b.pre !! 0))]
     in mintCase "AuthenticateEvent: fields carried by raw reference inputs" Accept m {mCarriage = List [Constr 1 [I 1], Constr 1 [I 0]]}
  , mintCase "AuthenticateEvent: the spend inputs certified over two chunks" Accept (certified 0 bigInputs id id)
  , mintCase "AuthenticateEvent: the observers certified over three chunks, other fields inline and raw" Accept threeChunks
  ]

{- | A value @[coin, assets]@ of 992 assets under one policy: 6 bytes of array
head and coin, 34 of map head, policy and asset map head, and five per asset,
which is exactly 5,000 bytes when every quantity takes two.
-}
bigValueWith :: Integer -> ByteString
bigValueWith firstQuantity =
  "\x82" <> cuint 0x1_0000 <> "\xa1" <> cbytes (bs 28 0xc1) <> cmap 992 <> foldMap (\i -> cbytes (be 2 i) <> cuint (if i == 0 then firstQuantity else 30)) [0 .. 991]

bigValue :: ByteString
bigValue = bigValueWith 30

{- | An order whose field @index@ is the given preimage, certified: the chunks
at reference inputs @0x70@ onward and the certificate at @0x80@, each open to
a change.
-}
certified :: Int -> ByteString -> (Data -> Data) -> (M -> M) -> M
certified index p changeCertificate change =
  change
    (baseM src [] (certInput certRef certValue (changeCertificate (certificate src (toInteger index) p chunks)) : chunkInputs))
      { mCarriage = List [Constr 2 [I (toInteger (length chunks) + 1), List (I <$> [1 .. toInteger (length chunks)])]]
      }
  where
    src = sourceOf (withFields [(index, p)] body0)
    chunks = chunksOf p
    certRef = ref 0x80 0
    chunkInputs = [rawInput (ref 0x70 i) (B c) | (i, c) <- zip [0 ..] chunks]

threeChunks :: M
threeChunks =
  (baseM src [] (certInput (ref 0x80 0) certValue (certificate src 3 bigObservers chunks) : rawInput (ref 0x90 0) (B (b.pre !! 4)) : chunkInputs))
    { mCarriage = List [Constr 0 [B (b.pre !! 0)], Constr 2 [I 4, List [I 1, I 2, I 3]], Constr 1 [I 5]]
    }
  where
    b = withFields [(3, bigObservers), (4, preimage [bs 28 0x41])] body0 {networkB = cuint 1}
    src = sourceOf b
    chunks = chunksOf bigObservers
    chunkInputs = [rawInput (ref 0x70 i) (B c) | (i, c) <- zip [0 ..] chunks]

authenticateRejects :: [Case]
authenticateRejects =
  [ mintCase "AuthenticateEvent: the nonce index names another input" Reject simple {mOtherInputs = [walletInput (ref 0x01 0)], mNonceIndex = Just 0}
  , mintCase "AuthenticateEvent: a negative nonce index" Reject simple {mNonceIndex = Just (-1)}
  , mintCase "AuthenticateEvent: the nonce index is past the inputs" Reject simple {mNonceIndex = Just 1}
  , mintCase "AuthenticateEvent: two tokens of the nonce are minted" Reject simple {mMinted = [(orderCS, tok nonce, 2)]}
  , mintCase "AuthenticateEvent: a second name is minted under the policy" Reject simple {mMinted = [(orderCS, tok nonce, 1), (orderCS, tok "second", 1)]}
  , mintCase "AuthenticateEvent: the minted token has another name" Reject simple {mMinted = [(orderCS, tok (bs 32 1), 1)]}
  , mintCase "AuthenticateEvent: the witness certificate deregisters" Reject simple {mCerts = [TxCertUnRegStaking (witnessCred nonce) Nothing]}
  , mintCase "AuthenticateEvent: the witness certificate delegates" Reject simple {mCerts = [TxCertDelegStaking (witnessCred nonce) (DelegStake (PubKeyHash (toBuiltin ownerKey)))]}
  , mintCase "AuthenticateEvent: the registered script is another nonce's" Reject simple {mCerts = [TxCertRegStaking (witnessCred (bs 32 1)) Nothing]}
  , mintCase "AuthenticateEvent: the registered credential is a key with the witness's hash" Reject simple {mCerts = [TxCertRegStaking (PubKeyCredential (PubKeyHash (toBuiltin (witnessOf nonce)))) Nothing]}
  , mintCase "AuthenticateEvent: the witness redeemer names another policy" Reject simple {mWitnessRedeemer = Constr 0 [B otherH]}
  , mintCase "AuthenticateEvent: the witness redeemer has a second field" Reject simple {mWitnessRedeemer = Constr 0 [B orderH, I 0]}
  , mintCase "AuthenticateEvent: the witness redeemer is another constructor" Reject simple {mWitnessRedeemer = Constr 1 [B orderH]}
  , mintCase "AuthenticateEvent: the witness index names the mint's own redeemer" Reject simple {mWitnessIndex = Just 0}
  , mintCase "AuthenticateEvent: a negative witness index" Reject simple {mWitnessIndex = Just (-1)}
  , mintCase "AuthenticateEvent: the witness index is past the redeemers" Reject simple {mWitnessIndex = Just 2}
  , mintCase
      "AuthenticateEvent: the witness index names another policy's well-formed redeemer"
      Reject
      simple {mMinted = [(orderCS, tok nonce, 1), (cs otherH, tok "x", 1)], mOtherRedeemers = [(Minting (cs otherH), Constr 0 [B orderH])], mWitnessIndex = Just 1}
  , mintCase "AuthenticateEvent: the order output carries a reference script" Reject simple {mOutScript = Just (ScriptHash (toBuiltin otherH))}
  , mintCase "AuthenticateEvent: the order output's datum is a hash" Reject simple {mOutDatum = Just (OutputDatumHash (DatumHash (toBuiltin (bs 32 1))))}
  , mintCase "AuthenticateEvent: the order output has no datum" Reject simple {mOutDatum = Just NoOutputDatum}
  , mintCase "AuthenticateEvent: the order output is at another address" Reject simple {mOutAddress = scriptAddr otherH}
  , mintCase "AuthenticateEvent: the order output has a stake part" Reject simple {mOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin orderH))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin ownerKey)))))}
  , mintCase "AuthenticateEvent: the output index names another output" Reject simple {mOutputsBefore = [TxOut refundAddress (adaValue 1_000_000) NoOutputDatum Nothing], mOutputIndex = Just 0}
  , mintCase "AuthenticateEvent: a negative output index" Reject simple {mOutputIndex = Just (-1)}
  , mintCase "AuthenticateEvent: the order output holds a second asset" Reject simple {mOutValue = value 5_000_000 [(orderCS, tok nonce, 1), (cs otherH, tok "x", 1)]}
  , mintCase "AuthenticateEvent: the order output holds no token" Reject simple {mOutValue = adaValue 5_000_000}
  , mintCase "AuthenticateEvent: the order output holds two of the token" Reject simple {mOutValue = value 5_000_000 [(orderCS, tok nonce, 2)]}
  , mintCase "AuthenticateEvent: the order output holds another name of the policy" Reject simple {mOutValue = value 5_000_000 [(orderCS, tok (bs 32 1), 1)]}
  , mintCase "AuthenticateEvent: the order output holds the nonce name of another policy" Reject simple {mOutValue = value 5_000_000 [(cs otherH, tok nonce, 1)]}
  , mintCase "AuthenticateEvent: the order id names another output index" Reject (withD (\d -> d {dId = toData (ref 0x33 5)}) simple)
  , mintCase "AuthenticateEvent: the order id names another transaction" Reject (withD (\d -> d {dId = toData (ref 0x34 4)}) simple)
  , mintCase "AuthenticateEvent: the inclusion time is a millisecond early" Reject (withD (\d -> d {dInclusion = I 301_999}) simple)
  , mintCase "AuthenticateEvent: the inclusion time is a millisecond late" Reject (withD (\d -> d {dInclusion = I 302_001}) simple)
  , mintCase "AuthenticateEvent: the validity range has no upper bound" Reject simple {mRange = Interval (LowerBound (Finite 1_000) True) (UpperBound PosInf True)}
  , mintCase "AuthenticateEvent: the validity range has no lower bound" Reject simple {mRange = Interval (LowerBound NegInf True) (UpperBound (Finite 2_000) True)}
  , mintCase "AuthenticateEvent: the validity range is a millisecond too long" Reject (withD (\d -> d {dInclusion = I 901_001}) simple) {mRange = closed 1_000 601_001}
  , mintCase "AuthenticateEvent: the datum's witness is another nonce's" Reject (withD (\d -> d {dWitness = B (witnessOf (bs 32 1))}) simple)
  , mintCase "AuthenticateEvent: a negative hub index" Reject simple {mHubIndex = Just (-1)}
  , mintCase "AuthenticateEvent: the hub index is past the reference inputs" Reject simple {mHubIndex = Just 1}
  , mintCase "AuthenticateEvent: the hub index names another reference input" Reject simple {mRefs = [rawInput (ref 0x02 0) (B "x")], mHubIndex = Just 0}
  ]
    <> [mintCase ("AuthenticateEvent: " <> why) Reject simple {mHub = hub} | (why, hub) <- badHubs]

datumRejects :: [Case]
datumRejects =
  [ bad "the datum has a sixth field" (\d -> appended (datumOf d) (I 0))
  , bad "the datum has four fields" (\d -> case datumOf d of Constr 0 fs -> Constr 0 (take 4 fs); x -> x)
  , bad "the datum is constructor 1" (\d -> case datumOf d of Constr _ fs -> Constr 1 fs; x -> x)
  , bad "the event has a third field" (\d -> Constr 0 [Constr 0 [d.dId, Constr 0 [d.dTxId, d.dCommitment, d.dSource], I 0], d.dInclusion, d.dWitness, d.dAddress, d.dRefundDatum])
  , bad "the event is constructor 1" (\d -> Constr 0 [Constr 1 [d.dId, Constr 0 [d.dTxId, d.dCommitment, d.dSource]], d.dInclusion, d.dWitness, d.dAddress, d.dRefundDatum])
  , bad "the payload has a fourth field" (\d -> Constr 0 [Constr 0 [d.dId, Constr 0 [d.dTxId, d.dCommitment, d.dSource, I 0]], d.dInclusion, d.dWitness, d.dAddress, d.dRefundDatum])
  , bad "the payload is constructor 1" (\d -> Constr 0 [Constr 0 [d.dId, Constr 1 [d.dTxId, d.dCommitment, d.dSource]], d.dInclusion, d.dWitness, d.dAddress, d.dRefundDatum])
  , part "the order id has a third field" (\d -> d {dId = appended d.dId (I 0)})
  , part "the order id is constructor 1" (\d -> d {dId = reconstructed 1 d.dId})
  , part "the source has a fourth field" (\d -> d {dSource = appended d.dSource (B "")})
  , part "the source is constructor 1" (\d -> d {dSource = reconstructed 1 d.dSource})
  , part "the inclusion time is bytes" (\d -> d {dInclusion = B "\x04\x9b\xb0"})
  , part "the refund address has a third field" (\d -> d {dAddress = appended d.dAddress (I 0)})
  , part "the refund address is constructor 1" (\d -> d {dAddress = reconstructed 1 d.dAddress})
  , part "the refund payment hash is 27 bytes" (\d -> d {dAddress = Constr 0 [Constr 0 [B (bs 27 7)], Constr 1 []]})
  , part "the refund payment hash is 29 bytes" (\d -> d {dAddress = Constr 0 [Constr 1 [B (bs 29 7)], Constr 1 []]})
  , part "the refund payment credential is constructor 2" (\d -> d {dAddress = Constr 0 [Constr 2 [B (bs 28 7)], Constr 1 []]})
  , part "the refund payment credential has a second field" (\d -> d {dAddress = Constr 0 [Constr 0 [B (bs 28 7), I 0], Constr 1 []]})
  , part "the refund stake part is a pointer" (\d -> d {dAddress = toData (Address (PubKeyCredential (PubKeyHash (toBuiltin ownerKey))) (Just (StakingPtr 1 2 3)))})
  , part "the refund stake hash is 27 bytes" (\d -> d {dAddress = Constr 0 [Constr 0 [B (bs 28 7)], Constr 0 [Constr 0 [Constr 0 [B (bs 27 7)]]]]})
  , part "the refund stake part is absent with a field" (\d -> d {dAddress = Constr 0 [Constr 0 [B (bs 28 7)], Constr 1 [I 0]]})
  , part "the refund stake part has a second field" (\d -> d {dAddress = Constr 0 [Constr 0 [B (bs 28 7)], Constr 0 [Constr 0 [Constr 0 [B (bs 28 7)]], I 0]]})
  , part "the refund stake part is constructor 2" (\d -> d {dAddress = Constr 0 [Constr 0 [B (bs 28 7)], Constr 2 []]})
  , part "the refund datum hash is 31 bytes" (\d -> d {dRefundDatum = Constr 1 [B (bs 31 0x0d)]})
  , part "the refund datum is constructor 3" (\d -> d {dRefundDatum = Constr 3 []})
  , part "no refund datum, with a field" (\d -> d {dRefundDatum = Constr 0 [I 0]})
  , part "the inline refund datum has a second field" (\d -> d {dRefundDatum = Constr 2 [I 0, I 0]})
  ]
  where
    bad why f = mintCase ("order datum: " <> why) Reject simple {mOutDatum = Just (inlineD (f simple.mD))}
    part why f = mintCase ("order datum: " <> why) Reject (withD f simple)

appended :: Data -> Data -> Data
appended (Constr i fs) x = Constr i (fs <> [x])
appended d _ = d

reconstructed :: Integer -> Data -> Data
reconstructed i (Constr _ fs) = Constr i fs
reconstructed _ d = d

-- | The pieces of the default source, for a case to change one of.
bodyB, wsB, lengthsB :: ByteString
bodyB = bodyCbor body0
wsB = wsCbor body0
lengthsB = lengthsCbor body0

-- | The bytes with the one at an index replaced.
patched :: Int -> Word8 -> ByteString -> ByteString
patched i b bytes = BS.take i bytes <> BS.singleton b <> BS.drop (i + 1) bytes

sourceRejects :: [Case]
sourceRejects =
  [ src "the transaction id is another" src0 {txIdS = bs 32 1}
  , src "the commitment is another" src0 {commitmentS = bs 32 1}
  , src "the compact transaction is the four-element form" (sealCompact ("\x84\x01" <> bodyB <> h32 (blake wsB) <> "\x00") wsB lengthsB)
  , src "the compact transaction's version is 2" (sealCompact ("\x83\x02" <> bodyB <> h32 (blake wsB)) wsB lengthsB)
  , src "the body is an array of eleven" (seal ("\x8b" <> BS.drop 1 bodyB) wsB lengthsB)
  , src "a body hash is 31 bytes under its own head" (seal ("\x8c\x58\x1f" <> BS.drop 4 bodyB) wsB lengthsB)
  , src "the second body hash is under the head of a 31-byte string" (seal (patched 36 0x1f bodyB) wsB lengthsB)
  , src "the second body hash is under the head of a 33-byte string" (seal (patched 36 0x21 bodyB) wsB lengthsB)
  , src "the last body hash is under the head of a 31-byte string" (seal (patched 247 0x1f bodyB) wsB lengthsB)
  , src "the second witness-set hash is under the head of a 31-byte string" (seal bodyB (patched 36 0x1f wsB) lengthsB)
  , src "the second witness-set hash is under the head of a 33-byte string" (seal bodyB (patched 36 0x21 wsB) lengthsB)
  , src "the third witness-set hash is under the head of a 31-byte string" (seal bodyB (patched 70 0x1f wsB) lengthsB)
  , body "the fee is not minimally encoded" body0 {feeB = "\x18\x05"}
  , body "the fee is negative" body0 {feeB = "\x20"}
  , body "the validity start is below the absent bound" body0 {startB = cint (-2)}
  , body "the validity start is not minimally encoded" body0 {startB = "\x19\x00\x05"}
  , body "the transaction has an upper validity bound" body0 {endB = cint 500}
  , body "the validity end is below the absent bound" body0 {endB = cint (-2)}
  , body "the network id is 2" body0 {networkB = cuint 2}
  , body "the network id is negative" body0 {networkB = "\x20"}
  , body "the transaction has auxiliary data" body0 {aux = bs 32 0x1f}
  , body "a script integrity hash, observers and the untagged network together" (withFields [(3, preimage [bs 28 0x31])] body0 {integrity = bs 32 0x1f, networkB = cuint 255})
  , src "a byte follows the witness-set hash" (sealCompact ("\x83\x01" <> bodyB <> h32 (blake wsB) <> "\x00") wsB lengthsB)
  , let b6 = withFields [(6, preimage [scriptItem "x"])] body0
     in mintCase
          "source: the witness set is not the one the compact transaction commits to"
          Reject
          (baseM (sealCompact ("\x83\x01" <> bodyCbor b6 <> h32 (blake wsB)) (wsCbor b6) (lengthsCbor b6)) (inlineCarriage b6) [])
  , src "a byte follows the witness set" (seal bodyB (wsB <> "\x00") lengthsB)
  , src "the witness set is an array of four" (seal bodyB ("\x84" <> BS.drop 1 wsB) lengthsB)
  , src "a witness-set hash under the head of a 31-byte string" (seal bodyB ("\x83\x58\x1f" <> BS.drop 3 wsB) lengthsB)
  , src "the lengths are an array of eight" (seal bodyB wsB ("\x88" <> BS.drop 1 lengthsB))
  , src "a byte follows the lengths" (seal bodyB wsB (lengthsB <> "\x00"))
  , src "a length is missing" (seal bodyB wsB (BS.init lengthsB))
  , src "a length is not minimally encoded" (seal bodyB wsB (BS.take 3 lengthsB <> "\x18\x01" <> BS.drop 4 lengthsB))
  , src "the spend inputs' declared length is one more" (seal bodyB wsB ("\x89\x18\x2a" <> BS.drop 3 lengthsB))
  , src "an empty field's declared length is 0" (seal bodyB wsB (BS.init lengthsB <> "\x00"))
  , src "an empty field's declared length is 2" (seal bodyB wsB (BS.take 4 lengthsB <> "\x02" <> BS.drop 5 lengthsB))
  ]
  where
    src why s = mintCase ("source: " <> why) Reject (baseM s (inlineCarriage body0) [])
    body why b = mintCase ("source: " <> why) Reject (inlineM b)

carriageCases :: [Case]
carriageCases =
  [ mintCase "carriage: no entry for a field with material" Reject simple {mCarriage = List []}
  , mintCase "carriage: an entry past the last field with material" Reject simple {mCarriage = List (inlineCarriage body0 <> [Constr 0 [B "\x80"]])}
  , mintCase "carriage: not a list" Reject simple {mCarriage = I 0}
  , mintCase "carriage: the inline preimage is other bytes" Reject simple {mCarriage = List [Constr 0 [B (preimage [inputItem 0xa1 1])]]}
  , mintCase "carriage: the entries of two fields are swapped" Reject (inlineM richBody) {mCarriage = List (swapped (inlineCarriage richBody))}
  , mintCase "carriage: an entry of constructor 3" Reject simple {mCarriage = List [Constr 3 [B (body0.pre !! 0)]]}
  , mintCase "carriage: one entry too few for the fields" Reject (inlineM richBody) {mCarriage = List (init (inlineCarriage richBody))}
  , field "a fixed-width field counts one item more than its bytes hold" 0 ("\x82" <> cbytes (inputItem 0xa1 0))
  , field "a fixed-width field holds a byte past its items" 0 (preimage [inputItem 0xa1 0] <> "\x00")
  , field "a variable-width field counts one item more than its bytes hold" 2 ("\x82" <> cbytes goodOutput)
  , field "a variable-width field holds a byte past its items" 2 (preimage [goodOutput] <> "\x40")
  , field "a variable-width field's last item runs past the end" 2 ("\x81\x58\x30" <> goodOutput)
  , field "an item head is not minimal" 2 ("\x81\x59\x00" <> BS.drop 1 (cbytes goodOutput))
  , field "an item head is a four-byte length" 2 ("\x81\x5a\x00\x00\x00" <> BS.drop 1 (cbytes goodOutput))
  , field "a one-byte item head is not minimal" 2 ("\x81\x58\x05\xa2\x00\x40\x01\x05")
  , field "an item is not a byte string" 2 ("\x81\x80")
  , field "the array head counts one under two argument bytes" 0 ("\x99\x00\x01" <> cbytes (inputItem 0xa1 0))
  , field "the array head counts 23 under an argument byte" 0 ("\x98\x17" <> foldMap (cbytes . inputItem 0xa1) [0 .. 22])
  , field "the array head is not minimal" 0 ("\x98\x01" <> cbytes (inputItem 0xa1 0))
  , field "the array head is a four-byte count" 0 ("\x9a\x00\x00\x00\x01" <> cbytes (inputItem 0xa1 0))
  , field "the preimage is not an array" 0 ("\xa1" <> cbytes (inputItem 0xa1 0))
  , field "the preimage is longer than the field bound" 0 (preimage [inputItem 0xa1 i | i <- [0 .. 819]])
  , mintCase "carriage: a field of exactly the field bound" Accept (inlineM (withFields [(2, preimage (outputItem2 (bs 29 0x61) (bs 3_012 0) : replicate 9 (outputItem2 (bs 29 0x61) (bs 3_265 0))))] body0))
  , raw "a negative raw index" (Constr 1 [I (-1)]) (B p1)
  , raw "the raw index is past the reference inputs" (Constr 1 [I 2]) (B p1)
  , raw "the raw index names the hub" (Constr 1 [I 1]) (B p1)
  , raw "the raw datum is other bytes" (Constr 1 [I 0]) (B (preimage [inputItem 0xb1 3]))
  , raw "the raw datum is not bytes" (Constr 1 [I 0]) (List [B p1])
  , mintCase "carriage: the raw reference input's datum is a hash" Reject (rawM (Constr 1 [I 0])) {mRefs = [TxInInfo (ref 0x05 0) (TxOut refundAddress (adaValue 3_000_000) (OutputDatumHash (DatumHash (toBuiltin (blake p1)))) Nothing)]}
  , -- Certified.
    cert "the certificate UTxO holds no certificate token" id (\m -> m {mRefs = certInput (ref 0x80 0) (adaValue 2_000_000) (certificateOfBig id) : drop 1 m.mRefs})
  , cert "the certificate token is of another policy" id (\m -> m {mRefs = certInput (ref 0x80 0) (value 2_000_000 [(cs otherH, certName, 1)]) (certificateOfBig id) : drop 1 m.mRefs})
  , cert "the certificate token has another name" id (\m -> m {mRefs = certInput (ref 0x80 0) (value 2_000_000 [(cs certH, tok "MIDGARD_FIELD_PREIMAGE_CERU", 1)]) (certificateOfBig id) : drop 1 m.mRefs})
  , cert "the certificate UTxO holds two certificate tokens" id (\m -> m {mRefs = certInput (ref 0x80 0) (value 2_000_000 [(cs certH, certName, 2)]) (certificateOfBig id) : drop 1 m.mRefs})
  , cert "the certificate's datum is a hash" id (\m -> m {mRefs = TxInInfo (ref 0x80 0) (TxOut (scriptAddr certH) certValue (OutputDatumHash (DatumHash (toBuiltin (bs 32 1)))) Nothing) : drop 1 m.mRefs})
  , cert "the certificate is of another transaction" (setField 1 (B (bs 32 1))) id
  , cert "the certificate is of another field" (setField 2 (I 1)) id
  , cert "the certificate's field hash is another" (setField 3 (B (bs 32 1))) id
  , cert "the certificate's total length is one less" (setField 4 (I (len bigInputs - 1))) id
  , cert "the certificate names three digests for two chunks" (setField 5 (List [B (bs 32 1), B (bs 32 2), B (bs 32 3)])) id
  , cert "the certificate names one digest for two chunks" (setField 5 (List [B (bs 32 1)])) id
  , cert "a negative certificate index" id (\m -> m {mCarriage = List [Constr 2 [I (-1), List [I 1, I 2]]]})
  , cert "the certificate index names a chunk" id (\m -> m {mCarriage = List [Constr 2 [I 1, List [I 1, I 2]]]})
  , cert "the carriage names one chunk" id (\m -> m {mCarriage = List [Constr 2 [I 3, List [I 1]]]})
  , cert "the carriage names a third chunk" id (\m -> m {mCarriage = List [Constr 2 [I 3, List [I 1, I 2, I 0]]]})
  , cert "the chunks are in the wrong order" id (\m -> m {mCarriage = List [Constr 2 [I 3, List [I 2, I 1]]]})
  , cert "a negative chunk index" id (\m -> m {mCarriage = List [Constr 2 [I 3, List [I 1, I (-1)]]]})
  , cert
      "the first chunk is a byte short and the second a byte long"
      id
      (\m -> m {mRefs = [head m.mRefs, rawInput (ref 0x70 0) (B (BS.take (chunkK - 1) bigInputs)), rawInput (ref 0x70 1) (B (BS.drop (chunkK - 1) bigInputs))]})
  , cert
      "the last chunk is other bytes of its length"
      id
      (\m -> m {mRefs = [head m.mRefs, rawInput (ref 0x70 0) (B (BS.take chunkK bigInputs)), rawInput (ref 0x70 1) (B (BS.map (+ 1) (BS.drop chunkK bigInputs)))]})
  , -- A field that fits one publication is not certified.
    let p = preimage [inputItem 0xa1 0]
        s = sourceOf body0
        m = baseM s [] [certInput (ref 0x80 0) certValue (certificate s 0 p [p]), rawInput (ref 0x70 0) (B p)]
     in mintCase "carriage: a certificate over a field of one chunk" Reject m {mCarriage = List [Constr 2 [I 2, List [I 1]]]}
  , -- Two chunks where the length splits into three.
    let p = preimage [be 2 i <> bs 26 0x3a | i <- [0 .. 1010]]
        s = sourceOf (withFields [(3, p)] body0 {networkB = cuint 1})
        halves = [BS.take chunkK p, BS.drop chunkK p]
        m = baseM s [] (certInput (ref 0x80 0) certValue (certificate s 3 p halves) : [rawInput (ref 0x70 i) (B c) | (i, c) <- zip [0 ..] halves])
     in mintCase "carriage: two chunks for a length that splits into three" Reject m {mCarriage = List [Constr 0 [B (body0.pre !! 0)], Constr 2 [I 3, List [I 1, I 2]]]}
  ]
  where
    goodOutput = outputItem2 (bs 29 0x61) (cuint 2_000_000)
    swapped (a : b : rest) = b : a : rest
    swapped xs = xs
    -- A field's preimage, committed as given and carried inline.
    field why index p = mintCase ("carriage: " <> why) Reject (inlineM (withFields [(index, p)] body0))
    p1 = preimage [inputItem 0xb1 2]
    rawBody = withFields [(1, p1)] body0
    rawM entry = (baseM (sourceOf rawBody) [] []) {mCarriage = List [Constr 0 [B (rawBody.pre !! 0)], entry]}
    raw why entry datum = mintCase ("carriage: " <> why) Reject (rawM entry) {mRefs = [rawInput (ref 0x05 0) datum]}
    certificateOfBig f = f (certificate (sourceOf (withFields [(0, bigInputs)] body0)) 0 bigInputs (chunksOf bigInputs))
    cert why changeCertificate change = mintCase ("carriage: " <> why) Reject (certified 0 bigInputs changeCertificate change)

setField :: Int -> Data -> Data -> Data
setField i x (Constr c fs) = Constr c (take i fs <> [x] <> drop (i + 1) fs)
setField _ _ d = d

admissionRejects :: [Case]
admissionRejects =
  [ rule "no spend input" 0 (preimage [])
  , mintCase "admission: redeemers, carried" Reject (inlineM (withFields [(8, preimage ["\x01"])] body0))
  , rule "an input item under another wrapper" 0 ("\x81\x58\x26\x83\x58\x20" <> bs 32 0xa1 <> "\x19\x00\x00")
  , rule "an input item whose index head is one byte" 0 (preimage ["\x82" <> cbytes (bs 32 0xa1) <> "\x18\x00\x00"])
  , rule "a reference input item whose transaction id head is short" 1 (preimage ["\x82\x58\x1f" <> bs 33 0xa1 <> "\x19\x00"])
  , rule "an observer of 27 bytes beside one of 29" 3 (preimage [bs 27 0x31, bs 29 0x32])
  , rule "a signer of 27 bytes beside one of 29" 4 (preimage [bs 27 0x31, bs 29 0x32])
  , rule "an address witness whose key head is short" 7 (preimage ["\x82\x58\x1f" <> bs 31 0x51 <> "\x00" <> cbytes (bs 64 0x51)])
  , rule "an address witness whose signature head is short" 7 (preimage ["\x82" <> cbytes (bs 32 0x51) <> "\x58\x3f" <> bs 64 0x51])
  , rule "an output with a reference script" 2 (preimage ["\xa4\x00" <> cbytes (bs 29 0x61) <> "\x01" <> valueCbor 5 [] <> "\x02" <> cbytes "d" <> "\x03" <> cbytes "s"])
  , rule "a three-entry output whose third key is the reference script's" 2 (preimage ["\xa3\x00" <> cbytes (bs 29 0x61) <> "\x01" <> valueCbor 5 [] <> "\x03" <> cbytes "s"])
  , rule "a one-entry output" 2 (preimage ["\xa1\x00" <> cbytes (bs 29 0x61)])
  , rule "a two-entry output whose value is 5,001 bytes" 2 (preimage [outputItem2 (bs 29 0x61) (bs 5_001 0)])
  , rule "a three-entry output whose value is 5,001 bytes" 2 (preimage [outputItem3 (bs 29 0x61) (bigValueWith 300)])
  , rule "a three-entry output whose value is a bare coin" 2 (preimage ["\xa3\x00" <> cbytes (bs 29 0x61) <> "\x01" <> cuint 5 <> "\x02" <> cbytes "d"])
  , rule "a second output with a reference script" 2 (preimage [outputItem2 (bs 29 0x61) (cuint 5), "\xa3\x00" <> cbytes (bs 29 0x61) <> "\x01" <> valueCbor 5 [] <> "\x03" <> cbytes "s"])
  , rule "an output whose address head has additional information 31" 2 (preimage ["\xa2\x00\x5f" <> bs 29 0x61 <> "\x01\x05"])
  , rule "an output whose coin head has additional information 28" 2 (preimage [a3 "\x82\x1c\xa0"])
  , rule "an output whose asset map head has additional information 31" 2 (preimage [a3 "\x82\x00\xbf"])
  , rule "an output whose policy head has additional information 31" 2 (preimage [a3 ("\x82\x00\xa1\x5f" <> bs 28 0xc1 <> "\xa0")])
  , rule "an output whose quantity head has additional information 28" 2 (preimage [a3 ("\x82\x00\xa1" <> cbytes (bs 28 0xc1) <> "\xa1\x41\x61\x1c")])
  , rule "a last output whose asset map head is cut short at the field's end" 2 (preimage [outputItem2 (bs 29 0x61) (cuint 5), "\xa3\x00" <> cbytes (bs 29 0x61) <> "\x01\x82\x00\xb9"])
  , rule "a script whose payload head is a four-byte length" 6 (preimage ["\x82\x00\x5a\x00\x00\x00\x05" <> bs 5 0x80])
  , rule "a Plutus script" 6 (preimage ["\x82\x03" <> cbytes (bs 5 0x80)])
  , rule "a script that is not a pair" 6 (preimage ["\x83\x00" <> cbytes (bs 5 0x80)])
  , rule "a script with a byte past its payload" 6 (preimage [scriptItem (bs 5 0x80) <> "\x00"])
  , rule "a script whose payload head is not minimal" 6 (preimage ["\x82\x00\x58\x05" <> bs 5 0x80])
  , rule "a script whose two-byte payload head is not minimal" 6 (preimage ["\x82\x00\x59\x00\x28" <> bs 40 0x80])
  , rule "a script whose payload is not bytes" 6 (preimage ["\x82\x00\x80"])
  , rule "a second script that is Plutus" 6 (preimage [scriptItem "", "\x82\x01" <> cbytes "x"])
  , rule "a mint item that is not a pair" 5 (preimage ["\x83" <> BS.drop 1 (mintItem (bs 28 1) [("a", 1)])])
  , rule "a mint policy of 27 bytes" 5 (preimage [mintItem (bs 27 1) [("a", 1)]])
  , rule "a mint policy with no asset" 5 (preimage [mintItem (bs 28 1) []])
  , rule "a mint quantity of zero" 5 (preimage [mintItem (bs 28 1) [("a", 0)]])
  , rule "mint asset names out of order" 5 (preimage [mintItem (bs 28 1) [("b", 1), ("a", 1)]])
  , rule "a mint asset name twice" 5 (preimage [mintItem (bs 28 1) [("a", 1), ("a", 2)]])
  , rule "mint policies out of order" 5 (preimage [mintItem (bs 28 2) [("a", 1)], mintItem (bs 28 1) [("a", 1)]])
  , rule "a mint policy twice" 5 (preimage [mintItem (bs 28 1) [("a", 1)], mintItem (bs 28 1) [("b", 1)]])
  , rule "a mint asset name of 33 bytes" 5 (preimage [mintItem (bs 28 1) [(bs 33 1, 1)]])
  , rule "a mint quantity not minimally encoded" 5 (preimage ["\x82" <> cbytes (bs 28 1) <> "\xa1\x41\x61\x18\x05"])
  , rule "a negative mint quantity not minimally encoded" 5 (preimage ["\x82" <> cbytes (bs 28 1) <> "\xa1\x41\x61\x38\x05"])
  , rule "a mint quantity that is not an integer" 5 (preimage ["\x82" <> cbytes (bs 28 1) <> "\xa1\x41\x61\x41\x05"])
  , rule "a mint asset name not minimally encoded" 5 (preimage ["\x82" <> cbytes (bs 28 1) <> "\xa1\x58\x01\x61\x05"])
  , rule "a mint asset map head not minimally encoded" 5 (preimage ["\x82" <> cbytes (bs 28 1) <> "\xb8\x01\x41\x61\x05"])
  , rule "a mint item with a byte past its last asset" 5 (preimage [mintItem (bs 28 1) [("a", 1)] <> "\x00"])
  , rule "a mint item that counts an asset more than it holds" 5 (preimage ["\x82" <> cbytes (bs 28 1) <> "\xa2\x41\x61\x05", mintItem (bs 28 2) [("a", 1)]])
  ]
  where
    a3 v = "\xa3\x00" <> cbytes (bs 29 0x61) <> "\x01" <> v <> "\x02" <> cbytes "d"
    rule why index p = mintCase ("admission: " <> why) Reject (inlineM (withFields [(index, p)] body0 {networkB = cuint 1}))

burnM :: M
burnM =
  (baseM src0 [] [])
    { mMinted = [(orderCS, tok nonce, -1)]
    , mCerts = [TxCertUnRegStaking (witnessCred nonce) Nothing]
    , mEvent = Just (Constr 1 [B nonce, I 1])
    }

burnCases :: [Case]
burnCases =
  [ mintCase "BurnEventNFT: the order's token is burned and its witness deregistered" Accept burnM
  , mintCase
      "BurnEventNFT: beside other mints and certificates, an arbitrary name"
      Accept
      burnM
        { mMinted = [(cs lowH, tok "low", 3), (orderCS, tok "any name", -1), (cs otherH, tok "any name", -1)]
        , mOtherRedeemers = [(Minting (cs lowH), I 0), (Minting (cs otherH), I 0)]
        , mCerts = [TxCertUnRegStaking (witnessCred "any name") (Just 2_000_000), TxCertRegStaking (witnessCred nonce) Nothing]
        , mEvent = Just (Constr 1 [B "any name", I 3])
        }
  , mintCase "BurnEventNFT: with a carriage entry" Reject burnM {mCarriage = List [Constr 0 [B "\x80"]]}
  , mintCase "BurnEventNFT: the carriage is not a list" Reject burnM {mCarriage = I 0}
  , mintCase "BurnEventNFT: two tokens are burned" Reject burnM {mMinted = [(orderCS, tok nonce, -2)]}
  , mintCase "BurnEventNFT: the token is minted" Reject burnM {mMinted = [(orderCS, tok nonce, 1)]}
  , mintCase "BurnEventNFT: a second name is burned" Reject burnM {mMinted = [(orderCS, tok nonce, -1), (orderCS, tok "second", -1)]}
  , mintCase "BurnEventNFT: the burned token has another name" Reject burnM {mMinted = [(orderCS, tok (bs 32 1), -1)]}
  , mintCase "BurnEventNFT: the witness certificate registers" Reject burnM {mCerts = [TxCertRegStaking (witnessCred nonce) Nothing]}
  , mintCase "BurnEventNFT: the deregistered script is another name's" Reject burnM {mCerts = [TxCertUnRegStaking (witnessCred (bs 32 1)) Nothing]}
  , mintCase "BurnEventNFT: the deregistered credential is a key" Reject burnM {mCerts = [TxCertUnRegStaking (PubKeyCredential (PubKeyHash (toBuiltin (witnessOf nonce)))) Nothing]}
  , mintCase "BurnEventNFT: the witness redeemer names another policy" Reject burnM {mWitnessRedeemer = Constr 0 [B otherH]}
  , mintCase "BurnEventNFT: the witness redeemer has a second field" Reject burnM {mWitnessRedeemer = Constr 0 [B orderH, I 0]}
  , mintCase "BurnEventNFT: the witness index names the mint's own redeemer" Reject burnM {mEvent = Just (Constr 1 [B nonce, I 0])}
  , mintCase "BurnEventNFT: a negative witness index" Reject burnM {mEvent = Just (Constr 1 [B nonce, I (-1)])}
  , mintCase
      "BurnEventNFT: the witness index names another policy's well-formed redeemer"
      Reject
      burnM {mMinted = [(orderCS, tok nonce, -1), (cs otherH, tok "x", 1)], mOtherRedeemers = [(Minting (cs otherH), Constr 0 [B orderH])], mEvent = Just (Constr 1 [B nonce, I 1])}
  , mintCase "no arm: event constructor 2" Reject simple {mEvent = Just (Constr 2 [I 0, I 0, I 0, I 1])}
  , mintCase "no arm: the redeemer is not a constructor" Reject simple {mRedeemer = Just (I 0)}
  ]

mintShapeCases :: [Case]
mintShapeCases =
  [ shape "the redeemer has a third field" simple {mRedeemer = Just (Constr 0 [event0, List (inlineCarriage body0), I 7])}
  , shape "the redeemer has one field" simple {mRedeemer = Just (Constr 0 [event0])}
  , shape "the redeemer is constructor 1" simple {mRedeemer = Just (Constr 1 [event0, List (inlineCarriage body0)])}
  , shape "AuthenticateEvent with a fifth field" simple {mEvent = Just (Constr 0 [I 0, I 0, I 0, I 1, B "junk"])}
  , shape "AuthenticateEvent with three fields" simple {mEvent = Just (Constr 0 [I 0, I 0, I 0])}
  , shape "AuthenticateEvent with an index that is bytes" simple {mEvent = Just (Constr 0 [I 0, I 0, B "", I 1])}
  , shape "BurnEventNFT with a third field" burnM {mEvent = Just (Constr 1 [B nonce, I 1, I 9])}
  , shape "BurnEventNFT with one field" burnM {mEvent = Just (Constr 1 [B nonce])}
  , shape "BurnEventNFT with a name that is an integer" burnM {mEvent = Just (Constr 1 [I 0, I 1])}
  , shape "BurnEventNFT with an index that is bytes" burnM {mEvent = Just (Constr 1 [B nonce, B "\x01"])}
  , shape "an inline carriage entry with a second field" simple {mCarriage = List [Constr 0 [B (body0.pre !! 0), I 0]]}
  , shape "an inline carriage entry with no field" simple {mCarriage = List [Constr 0 []]}
  , shape "an inline carriage entry whose preimage is an integer" simple {mCarriage = List [Constr 0 [I 0]]}
  , shape "a raw carriage entry with a second field" (rawShape (Constr 1 [I 0, I 0]))
  , shape "a raw carriage entry whose index is bytes" (rawShape (Constr 1 [B ""]))
  , shape "a certified carriage entry with a third field" (certified 0 bigInputs id (\m -> m {mCarriage = List [Constr 2 [I 3, List [I 1, I 2], I 0]]}))
  , shape "a certified carriage entry with one field" (certified 0 bigInputs id (\m -> m {mCarriage = List [Constr 2 [I 3]]}))
  , shape "a certified carriage entry whose certificate index is bytes" (certified 0 bigInputs id (\m -> m {mCarriage = List [Constr 2 [B "\x03", List [I 1, I 2]]]}))
  , shape "a certified carriage entry whose chunk indices are not a list" (certified 0 bigInputs id (\m -> m {mCarriage = List [Constr 2 [I 3, I 1]]}))
  , shape "a certified carriage entry with a chunk index that is bytes" (certified 0 bigInputs id (\m -> m {mCarriage = List [Constr 2 [I 3, List [I 1, B "\x02"]]]}))
  , mintCase
      "the hub datum has a 25th field and an integer where an unread address was"
      (ShapeOnly "the hub UTxO is authenticated by its token and address; only the tx-order address (field 19) is read, and it must still equal the order output's address")
      simple {mHub = hubWith (scriptAddr hubH) hubValue (inlineD (appended (setField 11 (I 0) hubDatum) (I 0)))}
  , mintCase
      "the certificate datum has a seventh field and an owner that is not bytes"
      (ShapeOnly "the certificate is authenticated by its token; the transaction id, field index, field hash, length and digest count are read and checked, and the joined chunks must still hash to the committed field")
      (certified 0 bigInputs (\d -> appended (setField 0 (I 0) d) (I 0)) id)
  ]
  where
    shape why = mintCase ("redeemer shape: " <> why) Reject
    event0 = Constr 0 [I 0, I 0, I 0, I 1]
    rawBody = withFields [(1, preimage [inputItem 0xb1 2])] body0
    rawShape entry =
      (baseM (sourceOf rawBody) [] [rawInput (ref 0x05 0) (B (rawBody.pre !! 1))]) {mCarriage = List [Constr 0 [B (rawBody.pre !! 0)], entry]}

mintPurposeCases :: [Case]
mintPurposeCases =
  [ Case "spending purpose" mintParams (spendingContext spendTx r) Reject
  , Case "rewarding purpose" mintParams (rewardingContext rewardTx cred) Reject
  , Case "certifying purpose" mintParams (certifyingContext certTx 0) Reject
  ]
  where
    base = mintTx simple
    redeemer = fromMaybe (error "no redeemer") (lookup (Minting orderCS) base.redeemers)
    r = nonceRef
    cred = ScriptCredential (ScriptHash (toBuiltin orderH))
    spendTx = base {redeemers = (Spending r, redeemer) : base.redeemers}
    rewardTx = base {withdrawals = [(cred, 0)], redeemers = (Rewarding cred, redeemer) : base.redeemers}
    certTx = base {redeemers = [(Minting orderCS, redeemer), (Certifying 0 (head base.certs), redeemer)]}

-- * The Merkle Patricia Forestry and the MMR, as the Aiken libraries compute them

data Step
  = Branch Integer ByteString
  | Fork Integer Integer ByteString ByteString
  | Leaf Integer ByteString ByteString

stepData :: Step -> Data
stepData = \case
  Branch skip neighbors -> Constr 0 [I skip, B neighbors]
  Fork skip nib prefix root -> Constr 1 [I skip, Constr 0 [I nib, B prefix, B root]]
  Leaf skip key v -> Constr 2 [I skip, B key, B v]

combine :: ByteString -> ByteString -> ByteString
combine a b = blake (a <> b)

nibble :: ByteString -> Integer -> Integer
nibble b i =
  let byte = toInteger (BS.index b (fromInteger (i `div` 2)))
   in if even i then byte `div` 16 else byte `mod` 16

nibbles :: ByteString -> Integer -> Integer -> ByteString
nibbles path start end = BS.pack [fromInteger (nibble path i) | i <- [start .. end - 1]]

suffix :: ByteString -> Integer -> ByteString
suffix path cursor
  | even cursor = BS.cons 0xff (BS.drop (fromInteger (cursor `div` 2)) path)
  | otherwise = BS.cons 0x10 (BS.cons (fromInteger (nibble path cursor)) (BS.drop (fromInteger ((cursor + 1) `div` 2)) path))

nullH :: Int -> ByteString
nullH n = iterate (\h -> combine h h) (bs 32 0) !! n

sparse4, sparse8, sparse16 :: Integer -> ByteString -> Integer -> ByteString -> ByteString
sparse4 me meHash nb nbHash
  | me <= 1 = if nb <= 1 then combine (cme nbHash) (nullH 1) else combine (cme (nullH 0)) (cnb (nullH 0))
  | otherwise = if nb >= 2 then combine (nullH 1) (cme nbHash) else combine (cnb (nullH 0)) (cme (nullH 0))
  where
    cme x = if even me then combine meHash x else combine x meHash
    cnb x = if even nb then combine nbHash x else combine x nbHash
sparse8 me meHash nb nbHash
  | me <= 3 = if nb <= 3 then combine (sparse4 me meHash nb nbHash) (nullH 2) else combine (alone me meHash) (alone (nb - 4) nbHash)
  | otherwise = if nb >= 4 then combine (nullH 2) (sparse4 (me - 4) meHash (nb - 4) nbHash) else combine (alone nb nbHash) (alone (me - 4) meHash)
  where
    alone b h = merkle4' b h (nullH 1) (nullH 0)
sparse16 me meHash nb nbHash
  | me <= 7 = if nb <= 7 then combine (sparse8 me meHash nb nbHash) (nullH 3) else combine (alone me meHash) (alone (nb - 8) nbHash)
  | otherwise = if nb >= 8 then combine (nullH 3) (sparse8 (me - 8) meHash (nb - 8) nbHash) else combine (alone nb nbHash) (alone (me - 8) meHash)
  where
    alone b h = merkle8' b h (nullH 2) (nullH 1) (nullH 0)

merkle4' :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
merkle4' branch root n2 n1
  | branch <= 1 = combine (if branch == 0 then combine root n1 else combine n1 root) n2
  | otherwise = combine n2 (if branch == 2 then combine root n1 else combine n1 root)

merkle8' :: Integer -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
merkle8' branch root n4 n2 n1
  | branch <= 3 = combine (merkle4' branch root n2 n1) n4
  | otherwise = combine n4 (merkle4' (branch - 4) root n2 n1)

merkle16' :: Integer -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
merkle16' branch root n8 n4 n2 n1
  | branch <= 7 = combine (merkle8' branch root n4 n2 n1) n8
  | otherwise = combine n8 (merkle8' (branch - 8) root n4 n2 n1)

-- | @do_including@, without @do_fork@'s refusal of a neighbour on the path's nibble.
including :: ByteString -> ByteString -> Integer -> [Step] -> ByteString
including path v cursor = \case
  [] -> combine (suffix path cursor) v
  Branch skip neighbors : steps ->
    let next = cursor + skip
        sl i = BS.take 32 (BS.drop i neighbors)
     in combine (nibbles path cursor next) (merkle16' (nibble path next) (including path v (next + 1) steps) (sl 0) (sl 32) (sl 64) (sl 96))
  Fork skip nib prefix root : steps ->
    let next = cursor + skip in fork next (including path v (next + 1) steps) nib prefix root
  Leaf skip key nv : steps ->
    let next = cursor + skip in fork next (including path v (next + 1) steps) (nibble key next) (suffix key (next + 1)) nv
  where
    fork next below nib prefix root =
      combine (nibbles path cursor next) (sparse16 (nibble path next) below nib (combine prefix root))

leafHash, nodeHash, bag :: ByteString -> ByteString -> ByteString
leafHash a b = blake ("\x00" <> a <> b)
nodeHash a b = blake ("\x01" <> a <> b)
bag a b = blake ("\x02" <> a <> b)

climb :: ByteString -> Integer -> [ByteString] -> ByteString
climb node _ [] = node
climb node bits (s : rest) =
  let half = bits `div` 2
   in climb (if half + half == bits then nodeHash node s else nodeHash s node) half rest

countedRoot :: ByteString -> Integer -> ByteString
countedRoot phasRoot count = blake ("MidgardRootCountV1" <> hex "d87a80" <> phasRoot <> serialised (I count))

-- * Spend cases

data S = S
  { sOrderRef :: TxOutRef
  , sOrderValue :: Value
  , sOrderDatum :: OutputDatum
  , sOtherInputs :: [TxInInfo]
  , sInputIndex :: Maybe Integer
  , sHub :: TxInInfo
  , sState :: TxInInfo
  , sOtherRefs :: [TxInInfo]
  , sHubIndex, sStateIndex :: Maybe Integer
  , sOutputsBefore :: [TxOut]
  , sOutput :: TxOut
  , sOutputIndex :: Maybe Integer
  , sMinted :: [(CurrencySymbol, TokenName, Integer)]
  , sWithdrawals :: [(Credential, Integer)]
  , sBurnRedeemer :: Data
  , sBurnIndex :: Maybe Integer
  , sOtherRedeemers :: [(ScriptPurpose, Data)]
  , sBlockProof :: Data
  , sMembership :: Data
  , sVerdict :: Data
  , sRedeemer :: Maybe Data
  }

-- | A membership proof and the block proof above it.
data P = P
  { steps :: [Step]
  , count :: Integer
  , wdRoot :: ByteString
  , bits :: Integer
  , siblings, peaks :: [ByteString]
  , tailBag :: ByteString
  }

p0 :: P
p0 = P {steps = [], count = 1, wdRoot = emptyRoot, bits = 0, siblings = [], peaks = [], tailBag = bs 32 0}

stateRef :: TxOutRef
stateRef = ref 0x12 0

stateDatum :: ByteString -> Data
stateDatum mmrRoot =
  Constr 0 [Constr 0 [Constr 0 [B (bs 28 1), B (bs 28 2), B (bs 32 3), I 0, I 500, I 1, I 1, B mmrRoot]], Constr 1 []]

stateWith :: Value -> Data -> TxInInfo
stateWith v d = TxInInfo stateRef (TxOut (scriptAddr sqH) v (inlineD d) Nothing)

stateValue :: Value
stateValue = value 2_000_000 [(cs sqH, tok "MIDGARD_CONFIRMED_STATE", 1)]

orderRef :: TxOutRef
orderRef = ref 0x44 0

validVerdict, invalidVerdict :: Data
validVerdict = Constr 0 []
invalidVerdict = Constr 1 [Constr 7 [I 2]]

orderPath :: D -> ByteString
orderPath d = blake (serialised d.dId)

leafOf :: D -> Data -> ByteString
leafOf d verdict = blake (serialised (Constr 0 [d.dTxId, d.dSource, verdict]))

-- | The settlement of the order with datum parts @d@ under a verdict and proofs.
baseS :: D -> Data -> P -> S
baseS d verdict p =
  S
    { sOrderRef = orderRef
    , sOrderValue = value 5_000_000 [(orderCS, tok nonce, 1)]
    , sOrderDatum = inlineD (datumOf d)
    , sOtherInputs = []
    , sInputIndex = Nothing
    , sHub = hubInput
    , sState = stateWith stateValue (stateDatum mmrRoot)
    , sOtherRefs = []
    , sHubIndex = Nothing
    , sStateIndex = Nothing
    , sOutputsBefore = []
    , sOutput = TxOut refundAddress (adaValue 5_000_000) NoOutputDatum Nothing
    , sOutputIndex = Nothing
    , sMinted = [(orderCS, tok nonce, -1)]
    , sWithdrawals = []
    , sBurnRedeemer = Constr 0 [Constr 1 [B nonce, I 2], List []]
    , sBurnIndex = Nothing
    , sOtherRedeemers = []
    , sBlockProof = Constr 0 [B p.wdRoot, B forcedRoot, I p.bits, List (B <$> p.siblings), List (B <$> p.peaks), B p.tailBag]
    , sMembership = Constr 0 [B phasRoot, I p.count, List (stepData <$> p.steps)]
    , sVerdict = verdict
    , sRedeemer = Nothing
    }
  where
    phasRoot = including (orderPath d) (leafOf d verdict) 0 p.steps
    forcedRoot = countedRoot phasRoot p.count
    mmrRoot = foldr bag (bag (climb (leafHash p.wdRoot forcedRoot) p.bits p.siblings) p.tailBag) p.peaks

spendTx :: S -> Tx
spendTx s =
  emptyTx
    { inputs = ins
    , referenceInputs = refs
    , outputs = s.sOutputsBefore <> [s.sOutput]
    , mint = s.sMinted
    , withdrawals = s.sWithdrawals
    , redeemers = (Spending s.sOrderRef, redeemer) : (Minting orderCS, s.sBurnRedeemer) : s.sOtherRedeemers
    }
  where
    ins = TxInInfo s.sOrderRef (TxOut orderAddress s.sOrderValue s.sOrderDatum Nothing) : s.sOtherInputs
    refs = s.sHub : s.sState : s.sOtherRefs
    spends = toInteger (length [() | (Spending _, _) <- s.sOtherRedeemers])
    mintsBefore = toInteger (length [() | (Minting c, _) <- s.sOtherRedeemers, c < orderCS])
    redeemer =
      fromMaybe
        ( Constr
            0
            [ I (fromMaybe (position ins s.sOrderRef) s.sInputIndex)
            , I (fromMaybe (toInteger (length s.sOutputsBefore)) s.sOutputIndex)
            , I (fromMaybe (position refs hubRef) s.sHubIndex)
            , I (fromMaybe (position refs stateRef) s.sStateIndex)
            , I (fromMaybe (1 + spends + mintsBefore) s.sBurnIndex)
            , s.sBlockProof
            , s.sMembership
            , s.sVerdict
            ]
        )
        s.sRedeemer

spendParams :: [Data]
spendParams = [B hubH]

spendCase :: String -> Expect -> S -> Case
spendCase label verdict s = Case label spendParams (spendingContext (spendTx s) s.sOrderRef) verdict

d0 :: D
d0 = orderD src0

settled :: S
settled = baseS d0 validVerdict p0

-- | The MMR root the default settlement's block proof reaches.
settledMmr :: ByteString
settledMmr = case settled.sBlockProof of
  Constr 0 [B wd, B forced, _, _, _, B tailB] -> bag (leafHash wd forced) tailB
  _ -> error "no proof"

-- | Neighbours of a branch step: four hashes.
neighbors4 :: ByteString
neighbors4 = bs 32 0x81 <> bs 32 0x82 <> bs 32 0x83 <> bs 32 0x84

-- | The order's path with the nibble at an index changed: a neighbouring key.
besidePath :: Integer -> ByteString
besidePath i =
  let path = orderPath d0
      at = fromInteger (i `div` 2)
      byte = BS.index path at
   in BS.take at path <> BS.singleton (byte + (if even i then 0x10 else 0x01) * (if nibble path i == 15 then 0xff else 1)) <> BS.drop (at + 1) path

-- | An order id whose path starts on the given nibble.
orderOn :: Integer -> TxOutRef
orderOn n = head [r | i <- [0 ..], let r = ref 0x33 i, nibble (orderPath (dOf r)) 0 == n]

-- | Datum parts and paths for an order with another id.
dOf :: TxOutRef -> D
dOf r = d0 {dId = toData r}

richDatum :: D
richDatum =
  d0
    { dAddress = toData (Address (PubKeyCredential (PubKeyHash (toBuiltin ownerKey))) (Just (StakingHash (ScriptCredential (ScriptHash (toBuiltin lowH))))))
    , dRefundDatum = Constr 2 [List [I 1, B "refund"]]
    }

richAddress :: Address
richAddress = Address (PubKeyCredential (PubKeyHash (toBuiltin ownerKey))) (Just (StakingHash (ScriptCredential (ScriptHash (toBuiltin lowH)))))

richP :: P
richP =
  P
    { steps = [Branch 0 neighbors4, Fork 2 ((nibble (orderPath d0) 3 + 5) `mod` 16) "\x07\x08" (bs 32 0x91), Leaf 1 (besidePath 5) (bs 32 0x92)]
    , count = 300
    , wdRoot = bs 32 0x0a
    , bits = 5
    , siblings = [bs 32 0xb1, bs 32 0xb2, bs 32 0xb3]
    , peaks = [bs 32 0xc1, bs 32 0xc2]
    , tailBag = bs 32 0xc3
    }

rich :: S
rich =
  (baseS richDatum invalidVerdict richP)
    { sOrderValue = value 7_000_000 [(cs lowH, tok "low", 3), (orderCS, tok nonce, 1), (cs otherH, tok "x", 1), (cs otherH, tok "y", 9)]
    , sOtherInputs = [walletInput (ref 0x01 0), walletInput (ref 0x45 1)]
    , sOtherRefs = [rawInput (ref 0x02 0) (B "x"), rawInput (ref 0x11 0) (I 1), rawInput (ref 0x13 0) (I 1)]
    , sOutputsBefore = [TxOut refundAddress (adaValue 1_000_000) NoOutputDatum Nothing, TxOut richAddress (adaValue 7_000_000) (inlineD (List [I 1, B "refund"])) Nothing]
    , sOutput = TxOut richAddress (value 7_000_000 [(cs lowH, tok "low", 3), (cs otherH, tok "x", 1), (cs otherH, tok "y", 9)]) (inlineD (List [I 1, B "refund"])) Nothing
    , sMinted = [(cs lowH, tok "low", -1), (orderCS, tok nonce, -1), (cs otherH, tok "z", 1)]
    , sOtherRedeemers = [(Minting (cs lowH), I 0), (Minting (cs otherH), I 0)]
    }

spendCases :: [Case]
spendCases =
  [ spendCase "a valid order, alone in its block and in the MMR" Accept settled
  , spendCase "a rejected order, deep in the trie and the MMR, beside other inputs, outputs and mints" Accept rich
  , spendCase
      "a refund datum hash, to a script address"
      Accept
      (baseS d0 {dAddress = toData (scriptAddr otherH), dRefundDatum = Constr 1 [B (bs 32 0x0d)]} validVerdict p0)
        { sOutput = TxOut (scriptAddr otherH) (adaValue 5_000_000) (OutputDatumHash (DatumHash (toBuiltin (bs 32 0x0d)))) Nothing
        }
  , spendCase
      "the order holds another name of the policy, which stays"
      Accept
      settled {sOrderValue = value 5_000_000 [(orderCS, tok "another", 1), (orderCS, tok nonce, 1)], sOutput = TxOut refundAddress (value 5_000_000 [(orderCS, tok "another", 1)]) NoOutputDatum Nothing}
  , spendCase
      "the order holds two of its token, and one stays"
      Accept
      settled {sOrderValue = value 5_000_000 [(orderCS, tok nonce, 2)], sOutput = TxOut refundAddress (value 5_000_000 [(orderCS, tok nonce, 1)]) NoOutputDatum Nothing}
  ]
    <> [ spendCase ("a branch step for an order on nibble " <> show n) Accept (baseS (dOf (orderOn n)) validVerdict p0 {steps = [Branch 0 neighbors4]})
       | n <- [0 .. 15]
       ]
    <> [ spendCase ("a fork step for an order on nibble " <> show n <> ", the neighbour on " <> show nib) Accept (baseS (dOf (orderOn n)) validVerdict p0 {steps = [Fork 0 nib "" (bs 32 0x91)]})
       | n <- [0, 6, 9, 15]
       , nib <- [(n + 1) `mod` 16, (n + 6) `mod` 16, (n + 11) `mod` 16]
       ]
    <> [ spendCase ("a fork step whose neighbour nibble is " <> show nib) Reject (baseS d0 validVerdict p0 {steps = [Fork 1 nib "\x01" (bs 32 0x91)]})
       | nib <- [-3, 16, 99]
       ]
    <> [ spendCase "a leaf step after a branch step, with skips" Accept (baseS d0 validVerdict p0 {steps = [Branch 3 neighbors4, Leaf 2 (besidePath 6) (bs 32 0x92)]})
       , spendCase "a branch step with short neighbours" Accept (baseS d0 validVerdict p0 {steps = [Branch 0 (bs 70 0x81)]})
       , spendCase "a left and a right sibling and one prefix peak" Accept (baseS d0 validVerdict p0 {bits = 2, siblings = [bs 32 0xb1, bs 32 0xb2], peaks = [bs 32 0xc1]})
       , spendCase "an unrelated script withdrawal is permitted alongside tx-order settlement" Accept settled {sWithdrawals = [(ScriptCredential (ScriptHash (toBuiltin otherH)), 0)]}
       ]
    <> spendRejects
    <> spendShapeCases

spendRejects :: [Case]
spendRejects =
  [ spendCase "the order has no datum" Reject settled {sOrderDatum = NoOutputDatum}
  , spendCase "a negative hub index" Reject settled {sHubIndex = Just (-1)}
  , spendCase "the hub index names the confirmed state" Reject settled {sHubIndex = Just 1}
  , spendCase "the hub index is past the reference inputs" Reject settled {sHubIndex = Just 2}
  , spendCase "a negative confirmed-state index" Reject settled {sStateIndex = Just (-1)}
  , spendCase "the confirmed-state index names the hub" Reject settled {sStateIndex = Just 0}
  , spendCase "the confirmed-state index is past the reference inputs" Reject settled {sStateIndex = Just 2}
  , state "the state UTxO holds a block's token" (value 2_000_000 [(cs sqH, tok ("MBLC" <> bs 28 1), 1)]) id
  , state "the state token is of another policy" (value 2_000_000 [(cs otherH, tok "MIDGARD_CONFIRMED_STATE", 1)]) id
  , state "the state UTxO holds a second asset" (value 2_000_000 [(cs sqH, tok "MIDGARD_CONFIRMED_STATE", 1), (cs otherH, tok "x", 1)]) id
  , state "the state UTxO holds two state tokens" (value 2_000_000 [(cs sqH, tok "MIDGARD_CONFIRMED_STATE", 2)]) id
  , state "the state UTxO holds no token" (adaValue 2_000_000) id
  , state "the state element is a node" stateValue (\case Constr 0 [Constr 0 fs, link] -> Constr 0 [Constr 1 fs, link]; d -> d)
  , spendCase "the state datum is a hash" Reject settled {sState = TxInInfo stateRef (TxOut (scriptAddr sqH) stateValue (OutputDatumHash (DatumHash (toBuiltin (bs 32 1)))) Nothing)}
  , spendCase "the confirmed MMR root is another" Reject settled {sState = stateWith stateValue (stateDatum (bs 32 0x0f))}
  , spendCase "the withdrawals root is 31 bytes, under an MMR root built over it" Reject (baseS d0 validVerdict p0 {wdRoot = bs 31 0x0e})
  , proof "the withdrawals root is another" (setField 0 (B (bs 32 0x0e)))
  , proof "the forced-transactions root is another" (setField 1 (B (bs 32 0x0e)))
  , proof "path bits without siblings" (setField 2 (I 1))
  , proof "negative path bits" (setField 2 (I (-1)))
  , proof "a sibling the root does not cover" (setField 3 (List [B (bs 32 1)]))
  , proof "a prefix peak the root does not cover" (setField 4 (List [B (bs 32 1)]))
  , proof "the tail bag is another" (setField 5 (B (bs 32 1)))
  , spendCase "path bits past the siblings" Reject (deep {sBlockProof = setField 2 (I 6) deep.sBlockProof})
  , spendCase "the siblings on the other sides" Reject (deep {sBlockProof = setField 2 (I 1) deep.sBlockProof})
  , spendCase "the burn index names the spend redeemer" Reject settled {sBurnIndex = Just 0}
  , spendCase "a negative burn index" Reject settled {sBurnIndex = Just (-1)}
  , spendCase "the burn index is past the redeemers" Reject settled {sBurnIndex = Just 2}
  , spendCase
      "the burn index names another policy's well-formed burn redeemer"
      Reject
      settled {sMinted = [(orderCS, tok nonce, -1), (cs otherH, tok nonce, -1)], sOtherRedeemers = [(Minting (cs otherH), Constr 0 [Constr 1 [B nonce, I 2], List []])], sBurnIndex = Just 2}
  , spendCase "the tx-order policy's redeemer authenticates an event" Reject settled {sBurnRedeemer = Constr 0 [Constr 0 [B nonce, I 2, I 0, I 0], List []]}
  , spendCase "the burn redeemer names another token" Reject settled {sBurnRedeemer = Constr 0 [Constr 1 [B (bs 32 1), I 2], List []]}
  , spendCase "the input index names another input" Reject settled {sOtherInputs = [walletInput (ref 0x01 0)], sInputIndex = Just 0}
  , spendCase "a negative input index" Reject settled {sInputIndex = Just (-1)}
  , spendCase "the input index is past the inputs" Reject settled {sInputIndex = Just 1}
  , spendCase "the output index names another output" Reject settled {sOutputsBefore = [TxOut refundAddress (adaValue 4_000_000) NoOutputDatum Nothing], sOutputIndex = Just 0}
  , spendCase "a negative output index" Reject settled {sOutputIndex = Just (-1)}
  , spendCase "the output index is past the outputs" Reject settled {sOutputIndex = Just 1}
  , out "the refund output carries a reference script" (TxOut refundAddress (adaValue 5_000_000) NoOutputDatum (Just (ScriptHash (toBuiltin otherH))))
  , out "the refund output is at another key" (TxOut (keyAddr otherH) (adaValue 5_000_000) NoOutputDatum Nothing)
  , out "the refund output is at a script of the same hash" (TxOut (scriptAddr ownerKey) (adaValue 5_000_000) NoOutputDatum Nothing)
  , out "the refund output has a stake part the order does not name" (TxOut richAddress (adaValue 5_000_000) NoOutputDatum Nothing)
  , out "the refund output has a datum the order does not name" (TxOut refundAddress (adaValue 5_000_000) (inlineD (I 0)) Nothing)
  , out "the refund output holds a lovelace less" (TxOut refundAddress (adaValue 4_999_999) NoOutputDatum Nothing)
  , out "the refund output holds a lovelace more" (TxOut refundAddress (adaValue 5_000_001) NoOutputDatum Nothing)
  , out "the refund output keeps the order's token" (TxOut refundAddress (value 5_000_000 [(orderCS, tok nonce, 1)]) NoOutputDatum Nothing)
  , out "the refund output holds an asset the order did not" (TxOut refundAddress (value 5_000_000 [(cs otherH, tok "x", 1)]) NoOutputDatum Nothing)
  , spendCase "the refund lacks an inline datum the order names" Reject (rich {sOutput = TxOut richAddress (txOutValue rich.sOutput) NoOutputDatum Nothing})
  , spendCase "the refund's inline datum differs" Reject (rich {sOutput = TxOut richAddress (txOutValue rich.sOutput) (inlineD (List [I 2, B "refund"])) Nothing})
  , spendCase "the refund has no stake part where the order names one" Reject (rich {sOutput = TxOut refundAddress (txOutValue rich.sOutput) (inlineD (List [I 1, B "refund"])) Nothing})
  , richOut "the refund lacks an asset before the policy" [(cs otherH, tok "x", 1), (cs otherH, tok "y", 9)]
  , richOut "the refund holds fewer of an asset before the policy" [(cs lowH, tok "low", 2), (cs otherH, tok "x", 1), (cs otherH, tok "y", 9)]
  , richOut "the refund lacks an asset after the policy" [(cs lowH, tok "low", 3), (cs otherH, tok "x", 1)]
  , richOut "the refund holds more of an asset after the policy" [(cs lowH, tok "low", 3), (cs otherH, tok "x", 1), (cs otherH, tok "y", 10)]
  , richOut "the refund holds a policy after the order's last" [(cs lowH, tok "low", 3), (cs otherH, tok "x", 1), (cs otherH, tok "y", 9), (cs (bs 28 0xff), tok "x", 1)]
  , richOut "the refund keeps the order's token beside the rest" [(cs lowH, tok "low", 3), (orderCS, tok nonce, 1), (cs otherH, tok "x", 1), (cs otherH, tok "y", 9)]
  , spendCase
      "the order holds another name of the policy, which the refund drops"
      Reject
      settled {sOrderValue = value 5_000_000 [(orderCS, tok "another", 1), (orderCS, tok nonce, 1)]}
  , spendCase
      "the order holds another name of the policy, and the refund more of it"
      Reject
      settled {sOrderValue = value 5_000_000 [(orderCS, tok "another", 1), (orderCS, tok nonce, 1)], sOutput = TxOut refundAddress (value 5_000_000 [(orderCS, tok "another", 2)]) NoOutputDatum Nothing}
  , spendCase "the spent UTxO holds no token of the policy" Reject settled {sOrderValue = adaValue 5_000_000}
  , spendCase
      "the spent UTxO holds another order's token"
      Reject
      settled {sOrderValue = value 5_000_000 [(orderCS, tok (bs 32 1), 1)], sOutput = TxOut refundAddress (value 5_000_000 [(orderCS, tok (bs 32 1), 1)]) NoOutputDatum Nothing}
  , spendCase "a count of zero, under roots built over it" Reject (baseS d0 validVerdict p0 {count = 0})
  , spendCase "a count of -1, under roots built over it" Reject (baseS d0 validVerdict p0 {count = -1})
  , member "another count than the root commits to" (setField 1 (I 2))
  , member "another membership root" (setField 0 (B (bs 32 1)))
  , member "a proof step the root does not cover" (setField 2 (List [stepData (Branch 0 neighbors4)]))
  , spendCase "another verdict than the block recorded" Reject settled {sVerdict = invalidVerdict}
  , spendCase "the proof is of another order's leaf" Reject (baseS (dOf (orderOn 2)) validVerdict p0) {sOrderDatum = inlineD (datumOf d0)}
  , spendCase "the order's transaction id is not the leaf's" Reject settled {sOrderDatum = inlineD (datumOf d0 {dTxId = B (bs 32 1)})}
  , spendCase "the order's source is not the leaf's" Reject settled {sOrderDatum = inlineD (datumOf d0 {dSource = sourceData (sourceOf richBody)})}
  , let mine = nibble (orderPath d0) 0
     in spendCase "a fork step whose neighbour is on the path's own nibble" Reject (baseS d0 validVerdict p0 {steps = [Fork 0 mine "" (bs 32 0x91)]})
  , spendCase "a leaf step whose key is on the path's own nibble" Reject (baseS d0 validVerdict p0 {steps = [Leaf 0 (orderPath d0) (bs 32 0x92)]})
  , spendCase "a step with a negative skip (no root exists for it; the root is the unstepped one)" Reject (withSteps [Constr 0 [I (-1), B neighbors4]])
  , spendCase "a step of constructor 3" Reject (withSteps [Constr 3 [I 0, B neighbors4]])
  , spendCase
      "a deposit history observer withdrawal in the same transaction is rejected"
      Reject
      settled {sWithdrawals = [(ScriptCredential (ScriptHash (toBuiltin depositHistoryH)), 0)]}
  , spendCase
      "a withdrawal history observer withdrawal in the same transaction is rejected"
      Reject
      settled {sWithdrawals = [(ScriptCredential (ScriptHash (toBuiltin withdrawalHistoryH)), 0)]}
  , spendCase
      "a deposit history observer withdrawal beside an unrelated script withdrawal is rejected"
      Reject
      settled {sWithdrawals = [(ScriptCredential (ScriptHash (toBuiltin lowH)), 0), (ScriptCredential (ScriptHash (toBuiltin depositHistoryH)), 0)]}
  ]
  where
    state why v f = spendCase why Reject settled {sState = stateWith v (f (stateDatum settledMmr))}
    proof why f = spendCase why Reject settled {sBlockProof = f settled.sBlockProof}
    member why f = spendCase why Reject settled {sMembership = f settled.sMembership}
    out why o = spendCase why Reject settled {sOutput = o}
    richOut why assets = spendCase why Reject rich {sOutput = TxOut richAddress (value 7_000_000 assets) (inlineD (List [I 1, B "refund"])) Nothing}
    deep = baseS d0 validVerdict p0 {bits = 2, siblings = [bs 32 0xb1, bs 32 0xb2]}
    withSteps ss = settled {sMembership = setField 2 (List ss) settled.sMembership}

spendShapeCases :: [Case]
spendShapeCases =
  [ spendCase
      "the spend redeemer has a ninth field"
      (ShapeOnly "the eight fields are read and each is checked as before; a ninth is read by no script and reaches no output")
      (withRedeemer (\r -> appended r (I 0)) settled)
  , spendCase
      "the spend redeemer is constructor 1"
      (ShapeOnly "the redeemer has one constructor, so its index selects nothing; every field is read and checked as before")
      (withRedeemer (reconstructed 1) settled)
  , let odd = Constr 77 [B "not a reason", List []]
     in spendCase
          "a verdict of no known constructor, as the block recorded it"
          (ShapeOnly "the verdict is only hashed into the leaf the membership proof must open in the confirmed root; whatever the block recorded settles the order, and nothing else reads it")
          (baseS d0 odd p0)
  , spendCase
      "a block proof and a membership with an extra field each"
      (ShapeOnly "the six and the three fields are read and the proofs must still reach the confirmed root; an extra field is read by no script")
      settled {sBlockProof = appended settled.sBlockProof (I 0), sMembership = appended settled.sMembership (I 0)}
  , spendCase
      "a branch step with a third field"
      (ShapeOnly "the skip and the neighbours are read and the proof must still give the membership root; a third field is read by no script")
      (let s = baseS d0 validVerdict p0 {steps = [Branch 0 neighbors4]} in s {sMembership = setField 2 (List [Constr 0 [I 0, B neighbors4, I 0]]) s.sMembership})
  , spendCase
      "the burn redeemer's carriage is not a list"
      (ShapeOnly "of the tx-order policy's redeemer the spend reads the event's constructor and the token name, which fix the token whose removal the refund value is held to; the carriage decides nothing here")
      settled {sBurnRedeemer = Constr 0 [Constr 1 [B nonce, I 2], I 0]}
  , spendCase
      "the order datum has a sixth field and its payload a fourth"
      (ShapeOnly "the order id, transaction id, source, refund address and refund datum are read by position and bind the leaf and the refund output exactly as before; the mint lets no such datum exist under the token")
      settled {sOrderDatum = inlineD (Constr 0 [Constr 0 [d0.dId, Constr 0 [d0.dTxId, d0.dCommitment, d0.dSource, I 0]], d0.dInclusion, d0.dWitness, d0.dAddress, d0.dRefundDatum, I 0])}
  , spendCase
      "the hub datum has a 25th field and an integer where an unread address was"
      (ShapeOnly "the hub UTxO is authenticated by its token and address; only the state-queue, deposit-history, withdrawal-history and tx-order policies (fields 4, 7, 8 and 9) are read")
      settled {sHub = hubWith (scriptAddr hubH) hubValue (inlineD (appended (setField 11 (I 0) hubDatum) (I 0)))}
  , spendCase
      "the confirmed state has a ninth field and its element a third"
      (ShapeOnly "the state UTxO is authenticated by the state queue's root token; only the MMR root (field 7) is read, and the block proof must still reach it")
      ( settled
          { sState = stateWith stateValue (case stateDatum settledMmr of Constr 0 [Constr 0 [Constr 0 fs], link] -> Constr 0 [Constr 0 [Constr 0 (fs <> [I 0])], link, I 0]; d -> d)
          }
      )
  ]
  where
    withRedeemer f s = s {sRedeemer = Just (f (fromMaybe (error "no redeemer") (lookup (Spending s.sOrderRef) (spendTx s).redeemers)))}

spendPurposeCases :: [Case]
spendPurposeCases =
  [ Case "minting purpose" spendParams (mintingContext mintTx' orderCS) Reject
  , Case "rewarding purpose" spendParams (rewardingContext rewardTx cred) Reject
  , Case "certifying purpose" spendParams (certifyingContext certTx 0) Reject
  ]
  where
    base = spendTx settled
    redeemer = fromMaybe (error "no redeemer") (lookup (Spending orderRef) base.redeemers)
    cred = ScriptCredential (ScriptHash (toBuiltin orderH))
    cert = TxCertUnRegStaking (witnessCred nonce) Nothing
    mintTx' = base {redeemers = [(Spending orderRef, redeemer), (Minting orderCS, redeemer)]}
    rewardTx = base {withdrawals = [(cred, 0)], redeemers = (Rewarding cred, redeemer) : base.redeemers}
    certTx = base {certs = [cert], redeemers = (Certifying 0 cert, redeemer) : base.redeemers}
