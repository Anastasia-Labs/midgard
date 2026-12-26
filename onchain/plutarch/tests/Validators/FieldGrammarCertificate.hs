module Validators.FieldGrammarCertificate (tests) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "field_grammar_certificate"
    [ differentialPort ledger "field_grammar_certificate.field_grammar_certificate.mint" mintCases
    , differentialPort ledger "field_grammar_certificate.field_grammar_certificate.spend" spendCases
    , differentialPort ledger "field_grammar_certificate.field_grammar_certificate.else" purposeCases
    ]

-- * Bytes, hashes and names

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

len :: ByteString -> Integer
len = toInteger . BS.length

-- | Big-endian, @w@ bytes.
be :: Int -> Integer -> ByteString
be w n = BS.pack [fromInteger ((n `shiftR` (8 * i)) `mod` 256) | i <- [w - 1, w - 2 .. 0]]

zero32 :: ByteString
zero32 = bs 32 0

certH, fpH, otherH, publisherKey, healerKey, walletKey :: ByteString
certH = bs 28 0x22
fpH = bs 28 0x33
otherH = bs 28 0x44
publisherKey = bs 28 0x66
healerKey = bs 28 0x77
walletKey = bs 28 0x88

certCs, fpCs, otherCs :: CurrencySymbol
certCs = CurrencySymbol (toBuiltin certH)
fpCs = CurrencySymbol (toBuiltin fpH)
otherCs = CurrencySymbol (toBuiltin otherH)

certName, otherName, fpName :: TokenName
certName = TokenName "MIDGARD_FIELD_GRAMMAR_CERT"
otherName = TokenName "MIDGARD_FIELD_GRAMMAR_CERU"
fpName = TokenName "MIDGARD_FIELD_PREIMAGE_CERT"

fpParams :: [Data]
fpParams = [B fpH]

scriptAddr :: ByteString -> Address
scriptAddr h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

keyAddr :: ByteString -> Address
keyAddr h = Address (PubKeyCredential (PubKeyHash (toBuiltin h))) Nothing

certAddr, stakedCertAddr, wallet :: Address
certAddr = scriptAddr certH
stakedCertAddr = Address (ScriptCredential (ScriptHash (toBuiltin certH))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin walletKey)))))
wallet = keyAddr walletKey

pkh :: ByteString -> PubKeyHash
pkh = PubKeyHash . toBuiltin

tid :: Word8 -> TxId
tid = TxId . toBuiltin . bs 32

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

setField :: Int -> Data -> Data -> Data
setField n x (Constr i fs) = Constr i [if j == n then x else f | (j, f) <- zip [0 ..] fs]
setField _ _ d = d

retag :: Integer -> Data -> Data
retag i (Constr _ fs) = Constr i fs
retag _ d = d

extraField :: Data -> Data
extraField (Constr i fs) = Constr i (fs <> [I 7])
extraField d = d

takeFields :: Int -> Data -> Data
takeFields n (Constr i fs) = Constr i (take n fs)
takeFields _ d = d

onBytes :: (ByteString -> ByteString) -> Data -> Data
onBytes f (B b) = B (f b)
onBytes _ d = d

(&) :: a -> (a -> b) -> b
x & f = f x

infixl 1 &

-- * §5.1 fields

encItem :: ByteString -> ByteString
encItem b
  | n < 24 = BS.cons (fromIntegral (64 + n)) b
  | n < 256 = BS.pack [0x58, fromIntegral n] <> b
  | otherwise = BS.cons 0x59 (be 2 (toInteger n)) <> b
  where
    n = BS.length b

arrayHeader :: Int -> ByteString
arrayHeader n
  | n < 24 = BS.singleton (fromIntegral (128 + n))
  | n < 256 = BS.pack [0x98, fromIntegral n]
  | otherwise = BS.cons 0x99 (be 2 (toInteger n))

fieldOf :: [ByteString] -> ByteString
fieldOf items = arrayHeader (length items) <> mconcat (encItem <$> items)

smallItems, mediumItems, bigItems, wideItems :: [ByteString]
smallItems = [bs 5 0x01, bs 24 0x02, bs 300 0x03]
mediumItems = [bs l (fromIntegral i) | (i, l) <- zip [1 :: Int ..] (take 40 (cycle [0, 3, 23, 24, 40, 255, 256]))]
bigItems = [bs 1000 (fromIntegral i) | i <- [1 :: Int .. 20]]
wideItems = [bs 1 (fromIntegral i) | i <- [1 :: Int .. 256]]

-- * A certification

{- | One field of one L2 transaction, with the scalars of the compact
structure fixed: which envelope, which field, the items (or a raw preimage),
the witness set when not the honest one, and the owner.
-}
data W = W
  { kind :: Integer
  , fi :: Integer
  , items :: [ByteString]
  , raw :: Maybe ByteString
  , witness :: Maybe ByteString
  , owner :: ByteString
  , declaredAs :: Maybe Integer
  -- ^ the header's count, when a raw preimage declares another than its items
  }

w :: Integer -> [ByteString] -> W
w f is = W {kind = 0, fi = f, items = is, raw = Nothing, witness = Nothing, owner = publisherKey, declaredAs = Nothing}

preimage :: W -> ByteString
preimage c = fromMaybe (fieldOf c.items) c.raw

commitment :: W -> ByteString
commitment c = blake (preimage c)

slot :: W -> Integer -> ByteString
slot c i = if i == c.fi then commitment c else zero32

h32 :: ByteString -> ByteString
h32 x = "\x58\x20" <> x

bodyOf :: W -> ByteString
bodyOf c =
  "\x8c"
    <> mconcat [h32 (slot c i) | i <- [0 .. 2]]
    <> "\x00\x00\x00"
    <> mconcat [h32 (slot c i) | i <- [3 .. 5]]
    <> h32 zero32
    <> h32 zero32
    <> "\x18\xff"

witnessOf :: W -> ByteString
witnessOf c = fromMaybe ("\x83" <> h32 (slot c 7) <> h32 (slot c 6) <> h32 (slot c 8)) c.witness

compactOf :: W -> ByteString
compactOf c
  | c.kind == 1 = "\x83\x01" <> bodyOf c <> h32 (blake (witnessOf c))
  | otherwise = "\x84\x01" <> bodyOf c <> h32 (blake (witnessOf c)) <> "\x00"

txIdOf :: W -> ByteString
txIdOf c = blake ("MidgardNativeTxBodyV1\x01" <> bodyOf c)

headerLen :: W -> Int
headerLen c = BS.length (arrayHeader (length c.items))

-- | The wrapper offset of every item, and the total length last.
offsets :: W -> [Integer]
offsets c = toInteger <$> scanl (+) (headerLen c) (BS.length . encItem <$> c.items)

declared :: W -> Integer
declared c = fromMaybe (toInteger (length c.items)) c.declaredAs

total :: W -> Integer
total c = len (preimage c)

encCheckpoint :: W -> Integer -> Integer -> ByteString
encCheckpoint c next off =
  "\x87"
    <> h32 (txIdOf c)
    <> "\x41"
    <> be 1 c.fi
    <> h32 (commitment c)
    <> mconcat ["\x43" <> be 3 x | x <- [total c, declared c, next, off]]

checkpointAt :: W -> Integer -> ByteString
checkpointAt c n = encCheckpoint c n (offsets c !! fromInteger n)

hashCheckpoint :: ByteString -> ByteString
hashCheckpoint enc = blake ("MidgardFieldGrammarCheckpointV1" <> enc)

waypointsTo :: W -> Integer -> ByteString
waypointsTo c n = mconcat [be 2 (offsets c !! fromInteger k) | k <- [0, 16 .. n - 1]]

-- | The certificate once the walk has passed @n@ items.
datumAt :: W -> Integer -> Data
datumAt c n
  | n == declared c = Constr 1 (common <> [I n, B (waypointsTo c n)])
  | otherwise = Constr 0 (common <> [B (hashCheckpoint (checkpointAt c n)), B (waypointsTo c n)])
  where
    common = [B c.owner, B (txIdOf c), I c.fi, B (commitment c), I (total c)]

reach :: W -> Integer -> Integer -> Integer
reach c from batch = if batch <= 0 then from else min (declared c) (from + batch)

-- * Carriage

data Carry = Inline | Raw | Chunked

k :: Int
k = 15_148

split :: ByteString -> [ByteString]
split b
  | BS.length b <= k = [b]
  | otherwise = BS.take k b : split (BS.drop k b)

carriageOf :: Carry -> W -> Data
carriageOf Inline c = Constr 0 [B (preimage c)]
carriageOf Raw _ = Constr 1 [I 0]
carriageOf Chunked c = Constr 2 [I 0, List [I n | n <- [1 .. toInteger (length (split (preimage c)))]]]

rawIn :: TxOutRef -> Data -> TxInInfo
rawIn ref d = TxInInfo ref (TxOut (keyAddr publisherKey) (adaValue 2_000_000) (inline d) Nothing)

fpDatum :: W -> Data
fpDatum c = Constr 0 [B c.owner, B (txIdOf c), I c.fi, B (commitment c), I (total c), List (B . blake <$> split (preimage c))]

fpIn :: TxOutRef -> Data -> TxInInfo
fpIn ref d = TxInInfo ref (TxOut (scriptAddr fpH) (value 2_000_000 [(fpCs, fpName, 1)]) (inline d) Nothing)

-- | Reference inputs in ledger order: the certificate first, then the chunks.
refsOf :: Carry -> W -> [TxInInfo]
refsOf Inline _ = []
refsOf Raw c = [rawIn (TxOutRef (tid 0x44) 0) (B (preimage c))]
refsOf Chunked c = fpIn (TxOutRef (tid 0x40) 0) (fpDatum c) : [rawIn (TxOutRef (tid 0x44) n) (B ch) | (n, ch) <- zip [0 ..] (split (preimage c))]

certOutput :: Data -> TxOut
certOutput d = TxOut certAddr (value 2_000_000 [(certCs, certName, 1)]) (inline d) Nothing

-- * Mint: Open

openR :: Carry -> W -> Integer -> Integer -> Data
openR carry c batch out = Constr 0 [I c.kind, B (compactOf c), B (witnessOf c), carriageOf carry c, I batch, I out]

openTx :: Carry -> W -> Integer -> Tx
openTx carry c batch =
  emptyTx
    { inputs = [walletIn (TxOutRef (tid 0x51) 0)]
    , referenceInputs = refsOf carry c
    , outputs = [certOutput (datumAt c (reach c 0 batch))]
    , mint = [(certCs, certName, 1)]
    , redeemers = [(Minting certCs, openR carry c batch 0)]
    }

onMintRedeemer :: (Data -> Data) -> Tx -> Tx
onMintRedeemer f tx = tx {redeemers = [(p, if p == Minting certCs then f r else r) | (p, r) <- tx.redeemers]}

onOutput :: Int -> (TxOut -> TxOut) -> Tx -> Tx
onOutput n f tx = tx {outputs = [if i == n then f o else o | (i, o) <- zip [0 ..] tx.outputs]}

onDatum :: Int -> (Data -> Data) -> Tx -> Tx
onDatum n f = onOutput n $ \o -> case txOutDatum o of
  OutputDatum (Datum d) -> o {txOutDatum = inline (f (builtinDataToData d))}
  _ -> o

onRef :: Integer -> (TxOut -> TxOut) -> Tx -> Tx
onRef n f tx = tx {referenceInputs = [if i == n then r {txInInfoResolved = f (txInInfoResolved r)} else r | (i, r) <- zip [0 ..] tx.referenceInputs]}

onRefDatum :: Integer -> (Data -> Data) -> Tx -> Tx
onRefDatum n f = onRef n $ \o -> case txOutDatum o of
  OutputDatum (Datum d) -> o {txOutDatum = inline (f (builtinDataToData d))}
  _ -> o

mintCase :: String -> Expect -> Tx -> Case
mintCase name verdict tx = Case {name, params = fpParams, scriptContext = mintingContext tx certCs, expect = verdict}

small2, med5, med6, med8, big8, wide5, empty2 :: W
small2 = w 2 smallItems
med5 = w 5 mediumItems
med6 = w 6 mediumItems
med8 = w 8 mediumItems
big8 = w 8 bigItems
wide5 = w 5 wideItems
empty2 = w 2 []

-- | Exactly the aggregate cap, 32,768 bytes: twenty items, three tier-3 chunks.
capItems :: [ByteString]
capItems = [bs 1600 (fromIntegral i) | i <- [1 :: Int .. 19]] <> [bs 2307 0x77]

cap6, cap8 :: W
cap6 = w 6 capItems
cap8 = w 8 capItems

-- | Header `91` (seventeen items) over sixteen one-byte items.
short2 :: W
short2 = (w 2 [bs 1 (fromIntegral i) | i <- [1 :: Int .. 16]]) {raw = Just ("\x91" <> mconcat [encItem (bs 1 (fromIntegral i)) | i <- [1 :: Int .. 16]]), declaredAs = Just 17}

-- | 64 one-byte items: the header is `98 40`.
w64 :: W
w64 = w 5 [bs 1 (fromIntegral i) | i <- [1 :: Int .. 64]]

mintCases :: [Case]
mintCases = openAccept <> openOutput <> openDatum <> openWalk <> openDoor <> openCarriage <> openShape <> retireCases

openAccept :: [Case]
openAccept =
  [ mintCase "open: field 2, three items, complete" Accept (openTx Inline small2 16)
  , mintCase "open: field 2, a batch of three completes below the interval" Accept (openTx Inline small2 3)
  , mintCase "open: field 5, forty items, one interval" Accept (openTx Inline med5 16)
  , mintCase "open: field 6 raw carriage, batch 20, two waypoints" Accept (openTx Raw med6 20)
  , mintCase "open: field 8, forty items in one batch" Accept (openTx Inline med8 40)
  , mintCase "open: field 8, a batch past the end" Accept (openTx Inline med8 1_000)
  , mintCase "open: field 8 tier 3, one interval" Accept (openTx Chunked big8 16)
  , mintCase "open: field 8 tier 3 complete, chunks among other inputs" Accept shuffled
  , mintCase "open: an empty field, batch 0" Accept (openTx Inline empty2 0)
  , mintCase "open: 256 items, three-byte header" Accept (openTx Inline wide5 256)
  , mintCase "open: forced source, field 6" Accept (openTx Inline med6 {kind = 1} 16)
  , mintCase "open: certificate second output, beside another token" Accept $
      (openTx Inline med5 16)
        { inputs = [walletIn (TxOutRef (tid 0x51) 0), TxInInfo (TxOutRef (tid 0x52) 0) (TxOut wallet (value 2_000_000 [(otherCs, otherName, 1)]) NoOutputDatum Nothing)]
        , outputs = [walletOut, TxOut certAddr (value 2_000_000 [(certCs, certName, 1), (otherCs, otherName, 1)]) (inline (datumAt med5 16)) Nothing]
        , redeemers = [(Minting certCs, openR Inline med5 16 1)]
        }
  , mintCase "open: field 6 at the aggregate cap, one interval" Accept (openTx Inline cap6 16)
  , mintCase "open: field 8 tier 3, three chunks at the aggregate cap" Accept (openTx Chunked cap8 16)
  , mintCase "open: an unrelated owner" Accept (openTx Inline med5 {owner = healerKey} 16)
  , -- Fields below 6 read no witness-set hash.
    mintCase "open: field 2 under a witness set that is not the hashed one" Accept $
      openTx Inline small2 16 & onMintRedeemer (setField 2 (B ("\x83" <> mconcat (replicate 3 (h32 (bs 32 0x01))))))
  , -- The compiled script decodes the witness set for every field.
    mintCase "open: field 2 under a witness set that does not decode" Reject $
      openTx Inline small2 16 & onMintRedeemer (setField 2 (B "\x00"))
  ]
  where
    -- Chunks at reference inputs 3 and 1, the certificate at 2, others at 0 and 4.
    c = big8
    (c0, c1) = case split (preimage c) of
      [a, b] -> (a, b)
      _ -> error "the tier-3 field is two chunks"
    shuffled =
      (openTx Chunked c 20)
        { referenceInputs =
            [ rawIn (TxOutRef (tid 0x40) 0) (B "unrelated")
            , rawIn (TxOutRef (tid 0x41) 0) (B c1)
            , fpIn (TxOutRef (tid 0x42) 0) (fpDatum c)
            , rawIn (TxOutRef (tid 0x43) 0) (B c0)
            , fpIn (TxOutRef (tid 0x44) 0) (fpDatum c {fi = 6})
            ]
        , redeemers = [(Minting certCs, setField 3 (Constr 2 [I 2, List [I 3, I 1]]) (openR Chunked c 20 0))]
        }

-- | The token and the output: everything but the content.
openOutput :: [Case]
openOutput =
  [ mintCase "open: quantity two" Reject $
      (openTx Inline med5 16) {mint = [(certCs, certName, 2)], outputs = [certOutput (datumAt med5 16), TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing]}
  , mintCase "open: a second name of the policy minted" Reject $
      (openTx Inline med5 16)
        { mint = [(certCs, certName, 1), (certCs, otherName, 1)]
        , outputs = [certOutput (datumAt med5 16), TxOut wallet (value 2_000_000 [(certCs, otherName, 1)]) NoOutputDatum Nothing]
        }
  , mintCase "open: another name than the constant" Reject $
      (openTx Inline med5 16) {mint = [(certCs, otherName, 1)], outputs = [TxOut certAddr (value 2_000_000 [(certCs, otherName, 1)]) (inline (datumAt med5 16)) Nothing]}
  , mintCase "open: negative output index" Reject $ onMintRedeemer (setField 5 (I (-1))) (openTx Inline med5 16)
  , mintCase "open: output index past the end" Reject $ onMintRedeemer (setField 5 (I 1)) (openTx Inline med5 16)
  , mintCase "open: output at another script" Reject $ onOutput 0 (\o -> o {txOutAddress = scriptAddr otherH}) (openTx Inline med5 16)
  , mintCase "open: output with a stake credential" Reject $ onOutput 0 (\o -> o {txOutAddress = stakedCertAddr}) (openTx Inline med5 16)
  , mintCase "open: output with a reference script" Reject $
      onOutput 0 (\o -> o {txOutReferenceScript = Just (ScriptHash (toBuiltin otherH))}) (openTx Inline med5 16)
  , mintCase "open: datum by hash" Reject $
      onOutput 0 (\o -> o {txOutDatum = OutputDatumHash (DatumHash (toBuiltin (bs 32 0x0d)))}) (openTx Inline med5 16)
  , mintCase "open: the token goes to another output" Reject $
      (openTx Inline med5 16)
        { outputs =
            [ TxOut certAddr (adaValue 2_000_000) (inline (datumAt med5 16)) Nothing
            , TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing
            ]
        }
  , mintCase "open: output carries two tokens" Reject $
      (openTx Inline med5 16)
        { inputs = [walletIn (TxOutRef (tid 0x51) 0), TxInInfo (TxOutRef (tid 0x52) 0) (TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing)]
        , outputs = [TxOut certAddr (value 2_000_000 [(certCs, certName, 2)]) (inline (datumAt med5 16)) Nothing]
        }
  ]

-- | The written datum against the computed one.
openDatum :: [Case]
openDatum =
  [ mintCase "open: owner of 27 bytes" Reject (openTx Inline med5 {owner = bs 27 0x66} 16)
  , mintCase "open: datum of two fields" Reject $ onDatum 0 (takeFields 2) (openTx Inline med5 16)
  , mintCase "open: datum with an eighth field" Reject $ onDatum 0 extraField (openTx Inline med5 16)
  , mintCase "open: datum without its waypoints" Reject $ onDatum 0 (takeFields 6) (openTx Inline med5 16)
  , mintCase "open: complete walk written as in progress" Reject $ onDatum 0 (retag 0) (openTx Inline small2 16)
  , mintCase "open: walk under way written as complete" Reject $ onDatum 0 (retag 1) (openTx Inline med5 16)
  , mintCase "open: tx id of another transaction" Reject $ onDatum 0 (setField 1 (B (bs 32 0x99))) (openTx Inline med5 16)
  , mintCase "open: tx id not bytes" Reject $ onDatum 0 (setField 1 (I 5)) (openTx Inline med5 16)
  , mintCase "open: owner not bytes" Reject $ onDatum 0 (setField 0 (I 5)) (openTx Inline med5 16)
  , mintCase "open: another field hash" Reject $ onDatum 0 (setField 3 (B (bs 32 0x99))) (openTx Inline med5 16)
  , mintCase "open: total length one more" Reject $ onDatum 0 (setField 4 (I (total med5 + 1))) (openTx Inline med5 16)
  , mintCase "open: total length as bytes" Reject $ onDatum 0 (setField 4 (B "")) (openTx Inline med5 16)
  , mintCase "open: item count one less" Reject $ onDatum 0 (setField 5 (I 2)) (openTx Inline small2 16)
  , mintCase "open: checkpoint hash of the next item" Reject $
      onDatum 0 (setField 5 (B (hashCheckpoint (checkpointAt med5 17)))) (openTx Inline med5 16)
  , mintCase "open: waypoints with one more entry" Reject $
      onDatum 0 (setField 6 (B (waypointsTo med5 17))) (openTx Inline med5 16)
  , mintCase "open: a wrong waypoint" Reject $ onDatum 0 (setField 6 (B "\x00\x03")) (openTx Inline med5 16)
  , mintCase "open: field index of another field" Reject $ onDatum 0 (setField 2 (I 8)) (openTx Inline med5 16)
  ]

-- | The walk over the envelope.
openWalk :: [Case]
openWalk =
  [ mintCase "walk: a batch of 15 stops short of the interval" Reject (openTx Inline med5 15)
  , mintCase "walk: batch 0 on a field with items" Reject (openTx Inline med5 0)
  , mintCase "walk: negative batch" Reject (openTx Inline med5 (-3))
  , mintCase "walk: a header of more items than the field" Reject (openTx Inline (rawField 2 ("\x84" <> BS.drop 1 (fieldOf smallItems))) 16)
  , mintCase "walk: a header of fewer items than the field" Reject (openTx Inline (rawField 2 ("\x82" <> BS.drop 1 (fieldOf smallItems))) 16)
  , -- The batch's last item ends the bytes with one item still declared.
    mintCase "walk: a batch ending at the last byte short of the count" Reject (openTx Inline short2 16)
  , mintCase "walk: empty header and a trailing byte" Reject (openTx Inline (rawField 2 "\x80\x40") 16)
  , mintCase "walk: header 98 05" Reject (openTx Inline (rawField 2 ("\x98\x05" <> mconcat (encItem <$> replicate 5 "a"))) 16)
  , mintCase "walk: header 99 00 ff" Reject (openTx Inline (rawField 2 ("\x99\x00\xff" <> mconcat (encItem <$> replicate 255 "a"))) 300)
  , mintCase "walk: header 9a" Reject (openTx Inline (rawField 2 ("\x9a\x00\x00\x00\x01" <> encItem "a")) 16)
  , mintCase "walk: a map header" Reject (openTx Inline (rawField 2 ("\xa1" <> encItem "a")) 16)
  , mintCase "walk: item head 58 05" Reject (openTx Inline (rawField 2 ("\x81\x58\x05" <> bs 5 1)) 16)
  , mintCase "walk: item head 59 00 ff" Reject (openTx Inline (rawField 2 ("\x81\x59\x00\xff" <> bs 255 1)) 16)
  , mintCase "walk: item head 5a" Reject (openTx Inline (rawField 2 ("\x81\x5a\x00\x00\x00\x01" <> bs 1 1)) 16)
  , mintCase "walk: item head 3f" Reject (openTx Inline (rawField 2 ("\x81\x3f")) 16)
  , mintCase "walk: the last item runs past the end" Reject (openTx Inline (rawField 2 ("\x82\x41\x01\x45\x01\x02")) 16)
  , mintCase "walk: an item head cut at the end" Reject (openTx Inline (rawField 2 ("\x82\x41\x01\x58")) 16)
  , mintCase "walk: a preimage above the aggregate cap" Reject (openTx Inline (w 2 [bs 1000 (fromIntegral i) | i <- [1 :: Int .. 33]]) 16)
  ]
  where
    rawField f b = (w f []) {raw = Just b}

-- | The field index and the commitment it selects.
openDoor :: [Case]
openDoor =
  [ mintCase "door: field 0 (fixed stride)" Reject (openTx Inline (w 0 smallItems) 16)
  , mintCase "door: field 3 (fixed stride)" Reject (openTx Inline (w 3 smallItems) 16)
  , mintCase "door: field 7 (fixed stride)" Reject (openTx Inline (w 7 smallItems) 16)
  , mintCase "door: field 9" Reject (openTx Inline (w 9 smallItems) 16)
  , mintCase "door: field -1" Reject (openTx Inline (w (-1) smallItems) 16)
  , mintCase "door: preimage of other bytes" Reject $ onMintRedeemer (setField 3 (Constr 0 [B (fieldOf mediumItems)])) (openTx Inline med5 {items = take 39 mediumItems} 16)
  , mintCase "door: field 6 under a witness set that is not the hashed one" Reject $
      openTx Inline med6 16 & onMintRedeemer (setField 2 (B ("\x83" <> mconcat (replicate 3 (h32 (bs 32 0x01))))))
  , mintCase "door: field 8 commitment under field 6's position" Reject $
      openTx Inline med8 {witness = Just ("\x83" <> h32 zero32 <> h32 (commitment med8) <> h32 zero32)} 16
  , mintCase "door: field 2 under a forced kind" Reject $ onMintRedeemer (setField 0 (I 1)) (openTx Inline small2 16)
  , mintCase "door: source kind 2" Reject $ onMintRedeemer (setField 0 (I 2)) (openTx Inline small2 16)
  ]

-- | Raw and certified carriage.
openCarriage :: [Case]
openCarriage =
  [ mintCase "carriage: raw index -1" Reject $ onMintRedeemer (setField 3 (Constr 1 [I (-1)])) (openTx Raw med6 16)
  , mintCase "carriage: raw index past the end" Reject $ onMintRedeemer (setField 3 (Constr 1 [I 1])) (openTx Raw med6 16)
  , mintCase "carriage: raw datum not bytes" Reject $ onRefDatum 0 (\d -> List [d]) (openTx Raw med6 16)
  , mintCase "carriage: raw datum by hash" Reject $
      onRef 0 (\o -> o {txOutDatum = OutputDatumHash (DatumHash (toBuiltin (bs 32 0x0d)))}) (openTx Raw med6 16)
  , mintCase "carriage: tier 3 certificate without its token" Reject $
      onRef 0 (\o -> o {txOutValue = adaValue 2_000_000}) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 certificate of another policy" Reject $
      onRef 0 (\o -> o {txOutValue = value 2_000_000 [(otherCs, fpName, 1)]}) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 certificate index -1" Reject $
      onMintRedeemer (setField 3 (Constr 2 [I (-1), List [I 1, I 2]])) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 certificate of another transaction" Reject $ onRefDatum 0 (setField 1 (B (bs 32 0x99))) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 certificate of another field" Reject $ onRefDatum 0 (setField 2 (I 6)) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 certificate of another hash" Reject $ onRefDatum 0 (setField 3 (B (bs 32 0x99))) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 total length K" Reject $ onRefDatum 0 (setField 4 (I (toInteger k))) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 total length one less" Reject $ onRefDatum 0 (setField 4 (I (total big8 - 1))) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 one digest short" Reject $ onRefDatum 0 (setField 5 (List [B zero32])) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 one digest more" Reject $ onRefDatum 0 (setField 5 (List [B zero32, B zero32, B zero32])) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 one chunk index short" Reject $ onMintRedeemer (setField 3 (Constr 2 [I 0, List [I 1]])) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 one chunk index more" Reject $ onMintRedeemer (setField 3 (Constr 2 [I 0, List [I 1, I 2, I 2]])) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 chunks in reverse order" Reject $ onMintRedeemer (setField 3 (Constr 2 [I 0, List [I 2, I 1]])) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 a chunk of other bytes" Reject $
      onRefDatum 2 (onBytes (\b -> BS.init b <> "\xff")) (openTx Chunked big8 16)
  , -- The materialised door hashes the concatenation; the digests are only counted.
    mintCase "carriage: tier 3 digests that are not the chunks'" Accept $
      onRefDatum 0 (setField 5 (List [B zero32, B zero32])) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 certificate owner not bytes" (ShapeOnly certificateOwnerWhy) $
      onRefDatum 0 (setField 0 (I 5)) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 a digest not bytes" (ShapeOnly certificateDigestWhy) $
      onRefDatum 0 (setField 5 (List [B zero32, I 5])) (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 certificate with a seventh field" (ShapeOnly certificateExtraWhy) $
      onRefDatum 0 extraField (openTx Chunked big8 16)
  , mintCase "carriage: tier 3 certificate of constructor 1" (ShapeOnly certificateExtraWhy) $
      onRefDatum 0 (retag 1) (openTx Chunked big8 16)
  ]

certificateOwnerWhy, certificateDigestWhy, certificateExtraWhy :: String
certificateOwnerWhy =
  "a referenced field-preimage certificate, authenticated by its token: the port reads its tx id, field index, field hash, total length and the number of digests; the owner decides nothing here and reaches no output"
certificateDigestWhy =
  "a referenced field-preimage certificate: the digests are only counted, as in the Aiken door, because the concatenated chunks are hashed against the field commitment; a digest's kind decides nothing and reaches no output"
certificateExtraWhy =
  "a referenced field-preimage certificate, read by position: its five read fields are checked by use against the transaction and the field; its constructor and anything after the sixth field decide nothing and reach no output"

-- | Redeemer shape.
openShape :: [Case]
openShape =
  [ mintCase "open: redeemer of constructor 2" Reject $ onMintRedeemer (retag 2) (openTx Inline med5 16)
  , mintCase "open: redeemer with a seventh field" (ShapeOnly openExtraWhy) $ onMintRedeemer extraField (openTx Inline med5 16)
  , mintCase "open: inline carriage with a second field" (ShapeOnly carriageExtraWhy) $
      onMintRedeemer (setField 3 (Constr 0 [B (preimage med5), I 7])) (openTx Inline med5 16)
  , mintCase "open: tier 3 carriage with a third field" (ShapeOnly carriageExtraWhy) $
      onMintRedeemer (setField 3 (Constr 2 [I 0, List [I 1, I 2], I 7])) (openTx Chunked big8 16)
  ]

openExtraWhy, carriageExtraWhy :: String
openExtraWhy =
  "the port reads the six Open fields by position, each checked by its use; a seventh is read by no script, reaches no output, and no off-chain component decodes this redeemer"
carriageExtraWhy =
  "the port reads the carriage's constructor and the fields it names, each checked by its use; a trailing field selects no bytes, reaches no output, and nothing off chain decodes the redeemer"

-- * Mint: Retire

certRef, certRef2 :: TxOutRef
certRef = TxOutRef (tid 0x33) 0
certRef2 = TxOutRef (tid 0x34) 0

certIn :: TxOutRef -> Data -> TxInInfo
certIn ref d = TxInInfo ref (TxOut certAddr (value 2_000_000 [(certCs, certName, 1)]) (inline d) Nothing)

reclaimR, retireR :: Data
reclaimR = Constr 1 []
retireR = Constr 1 []

burnTx :: Tx
burnTx =
  emptyTx
    { inputs = [certIn certRef (datumAt med5 16), walletIn (TxOutRef (tid 0x51) 0)]
    , outputs = [walletOut]
    , mint = [(certCs, certName, -1)]
    , signatories = pkh <$> [publisherKey]
    , redeemers = [(Spending certRef, reclaimR), (Minting certCs, retireR)]
    }

burnTwoTx :: Tx
burnTwoTx =
  burnTx
    { inputs = [certIn certRef (datumAt med5 16), certIn certRef2 (datumAt small2 {owner = healerKey} 3), walletIn (TxOutRef (tid 0x51) 0)]
    , mint = [(certCs, certName, -2)]
    , signatories = pkh <$> [walletKey, publisherKey, healerKey]
    , redeemers = [(Spending certRef, reclaimR), (Spending certRef2, reclaimR), (Minting certCs, retireR)]
    }

retireCases :: [Case]
retireCases =
  [ mintCase "retire: burns one" Accept burnTx
  , mintCase "retire: burns two" Accept burnTwoTx
  , mintCase "retire: mints one" Reject $ (openTx Inline med5 16) {redeemers = [(Minting certCs, retireR)]}
  , mintCase "retire: burns one name and mints another" Reject $
      burnTx {mint = [(certCs, certName, -1), (certCs, otherName, 1)], outputs = [TxOut wallet (value 2_000_000 [(certCs, otherName, 1)]) NoOutputDatum Nothing]}
  , mintCase "retire: redeemer with a field" (ShapeOnly retireExtraWhy) $ onMintRedeemer (const (Constr 1 [I 7])) burnTx
  ]

retireExtraWhy :: String
retireExtraWhy =
  "the port reads only Retire's constructor index; a field is read by no script, the arm still requires every quantity of the policy negative, and nothing off chain decodes the redeemer"

-- * Spend: Advance

advanceR :: Carry -> W -> Integer -> Integer -> Integer -> Data
advanceR carry c from batch out =
  Constr 0 [I c.kind, B (compactOf c), B (witnessOf c), B (checkpointAt c from), carriageOf carry c, I batch, I out]

advanceTx :: Carry -> W -> Integer -> Integer -> Tx
advanceTx carry c from batch =
  emptyTx
    { inputs = [certIn certRef (datumAt c from), walletIn (TxOutRef (tid 0x51) 0)]
    , referenceInputs = refsOf carry c
    , outputs = [certOutput (datumAt c (reach c from batch))]
    , redeemers = [(Spending certRef, advanceR carry c from batch 0)]
    }

spendCase :: String -> Expect -> TxOutRef -> Tx -> Case
spendCase name verdict ref tx = Case {name, params = fpParams, scriptContext = spendingContext tx ref, expect = verdict}

onInput :: TxOutRef -> (TxOut -> TxOut) -> Tx -> Tx
onInput ref f tx =
  tx {inputs = [if txInInfoOutRef i == ref then i {txInInfoResolved = f (txInInfoResolved i)} else i | i <- tx.inputs]}

onSpentDatum :: (Data -> Data) -> Tx -> Tx
onSpentDatum f = onInput certRef $ \o -> case txOutDatum o of
  OutputDatum (Datum d) -> o {txOutDatum = inline (f (builtinDataToData d))}
  _ -> o

onSpendRedeemer :: (Data -> Data) -> Tx -> Tx
onSpendRedeemer f tx = tx {redeemers = [(p, if p == Spending certRef then f r else r) | (p, r) <- tx.redeemers]}

adv :: String -> Expect -> Tx -> Case
adv name verdict = spendCase name verdict certRef

-- | A spent datum whose checkpoint is the given bytes, under a hash of them.
committedTo :: ByteString -> Tx -> Tx
committedTo enc tx = tx & onSpentDatum (setField 5 (B (hashCheckpoint enc))) & onSpendRedeemer (setField 3 (B enc))

spendCases :: [Case]
spendCases = advanceAccept <> advanceReject <> advanceShape <> reclaimCases

advanceAccept :: [Case]
advanceAccept =
  [ adv "advance: field 5 from 16 to the end" Accept (advanceTx Inline med5 16 24)
  , adv "advance: field 5 from 16 by one interval" Accept (advanceTx Inline med5 16 16)
  , adv "advance: field 6 raw from 20, off the grid" Accept (advanceTx Raw med6 20 16)
  , adv "advance: field 8 tier 3 to the end" Accept (advanceTx Chunked big8 16 16)
  , adv "advance: 256 items from 32 by 200" Accept (advanceTx Inline wide5 32 200)
  , adv "advance: field 6 raw at the aggregate cap, to the end" Accept (advanceTx Raw cap6 16 16)
  , -- The written total is the spent datum's, compared with nothing.
    adv "advance: total length copied from the spent datum" Accept $
      advanceTx Inline med5 16 16 & onSpentDatum (setField 4 (I 1)) & onDatum 0 (setField 4 (I 1))
  , adv "advance: forced source, field 8" Accept (advanceTx Inline med8 {kind = 1} 16 16)
  , adv "advance: continuing second output, more lovelace, beside other inputs" Accept $
      (advanceTx Inline med5 16 1_000)
        { inputs = [certIn certRef (datumAt med5 16), walletIn (TxOutRef (tid 0x51) 0), TxInInfo (TxOutRef (tid 0x52) 0) (TxOut wallet (value 2_000_000 [(otherCs, otherName, 1)]) NoOutputDatum Nothing)]
        , outputs = [walletOut, TxOut certAddr (value 3_000_000 [(certCs, certName, 1), (otherCs, otherName, 1)]) (inline (datumAt med5 40)) Nothing]
        , redeemers = [(Spending certRef, advanceR Inline med5 16 1_000 1)]
        }
  , adv "advance: field 5 under a witness set that is not the hashed one" Accept $
      advanceTx Inline med5 16 16 & onSpendRedeemer (setField 2 (B ("\x83" <> mconcat (replicate 3 (h32 (bs 32 0x01))))))
  , adv "advance: field 5 under a witness set that does not decode" Reject $
      advanceTx Inline med5 16 16 & onSpendRedeemer (setField 2 (B "\x00"))
  , -- The spent datum is read by position; the token stands for its shape.
    adv "advance: spent datum with an eighth field" Accept $ advanceTx Inline med5 16 16 & onSpentDatum extraField
  ]

advanceReject :: [Case]
advanceReject =
  [ adv "advance: a complete certificate" Reject $
      (advanceTx Inline small2 3 16) {inputs = [certIn certRef (datumAt small2 3), walletIn (TxOutRef (tid 0x51) 0)]}
  , adv "advance: the spent input holds no token" Reject $ onInput certRef (\o -> o {txOutValue = adaValue 2_000_000}) (advanceTx Inline med5 16 16)
  , adv "advance: a token of this policy minted" Reject $
      (advanceTx Inline med5 16 16) {mint = [(certCs, otherName, 1)], outputs = [certOutput (datumAt med5 32), TxOut wallet (value 2_000_000 [(certCs, otherName, 1)]) NoOutputDatum Nothing]}
  , adv "advance: a second certificate's token in another output" Reject $
      (advanceTx Inline med5 16 16)
        { inputs = [certIn certRef (datumAt med5 16), certIn certRef2 (datumAt small2 3), walletIn (TxOutRef (tid 0x51) 0)]
        , outputs = [certOutput (datumAt med5 32), TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing]
        , redeemers = [(Spending certRef, advanceR Inline med5 16 16 0), (Spending certRef2, reclaimR)]
        }
  , adv "advance: checkpoint of another position" Reject $ onSpendRedeemer (setField 3 (B (checkpointAt med5 17))) (advanceTx Inline med5 16 16)
  , adv "advance: checkpoint of 86 bytes" Reject $ committedTo (BS.init (checkpointAt med5 16)) (advanceTx Inline med5 16 16)
  , adv "advance: checkpoint with a byte after it" (ProvenRedundant (s3 "the walk writes 87 bytes")) $
      committedTo (checkpointAt med5 16 <> "\x00") (advanceTx Inline med5 16 16)
  , adv "advance: checkpoint head 88" (ProvenRedundant (s3 "the walk writes the head 87")) $ forged (BS.cons 0x88 . BS.drop 1)
  , adv "advance: checkpoint head 44 on the next index" (ProvenRedundant (s3 "the walk writes the head 43")) $ forged (byteAt 79 0x44)
  , adv "advance: checkpoint head 44 on the offset" (ProvenRedundant (s3 "the walk writes the head 43")) $
      committedTo (byteAt 83 0x44 (checkpointAt med5 16)) (advanceTx Inline med5 16 16)
  , adv "advance: checkpoint of another field" (ProvenRedundant (s3 "the walk writes the datum's field index")) $ forged (byteAt 36 6)
  , adv "advance: checkpoint of another tx id" (ProvenRedundant (s3 "the walk writes the datum's tx id")) $
      forged (\x -> BS.take 3 x <> bs 32 0x99 <> BS.drop 35 x)
  , adv "advance: checkpoint of another declared count" (ProvenRedundant (s3 "the walk writes the count of the committed bytes")) $ forged (byteAt 78 41)
  , adv "advance: checkpoint offset inside the header" Reject $ committedTo (encCheckpoint med5 16 1) (advanceTx Inline med5 16 16)
  , -- Count 64 is `98 40`, and `40` reads as an empty item: from offset 1
    -- the walk would take the header's last byte for item 16 and run on.
    adv "advance: checkpoint offset on the header's count byte" (ProvenRedundant (s3 "the walk starts after the header and only moves on")) $
      committedTo (encCheckpoint w64 16 1) (advanceTx Inline w64 16 16)
        & onDatum 0 (setField 6 (B (waypointsTo w64 16 <> be 2 1)) . setField 5 (B (hashCheckpoint (encCheckpoint w64 32 (offsets w64 !! 15)))))
  , adv "advance: checkpoint offset one byte early" Reject $ committedTo (encCheckpoint med5 16 (offsets med5 !! 16 - 1)) (advanceTx Inline med5 16 16)
  , adv "advance: checkpoint at the last byte short of the count" Reject $ committedTo (encCheckpoint med5 16 (total med5)) (advanceTx Inline med5 16 16)
  , adv "advance: checkpoint index past the count" Reject $ committedTo (encCheckpoint med5 41 (total med5)) (advanceTx Inline med5 16 16)
  , adv "advance: checkpoint offset past the end" Reject $ committedTo (encCheckpoint med5 40 (total med5 + 1)) (advanceTx Inline med5 16 16)
  , adv "advance: datum of another field hash" Reject $ onSpentDatum (setField 3 (B (bs 32 0x99))) (advanceTx Inline med5 16 16)
  , adv "advance: datum of another tx id" Reject $ onSpentDatum (setField 1 (B (bs 32 0x99))) (advanceTx Inline med5 16 16)
  , adv "advance: datum of another field index" Reject $ onSpentDatum (setField 2 (I 6)) (advanceTx Inline med5 16 16)
  , adv "advance: datum waypoints one entry short" (ProvenRedundant (s3 "the walk writes one waypoint per interval it has begun")) $
      advanceTx Inline med5 16 16 & onSpentDatum (setField 6 (B "")) & onDatum 0 (setField 6 (B (be 2 (offsets med5 !! 16))))
  , adv "advance: a batch of 15" Reject (advanceTx Inline med5 16 15)
  , adv "advance: batch 0" Reject (advanceTx Inline med5 16 0)
  , adv "advance: less lovelace" Reject $ onOutput 0 (\o -> o {txOutValue = value 1_999_999 [(certCs, certName, 1)]}) (advanceTx Inline med5 16 16)
  , adv "advance: continuing output at another script" Reject $ onOutput 0 (\o -> o {txOutAddress = scriptAddr otherH}) (advanceTx Inline med5 16 16)
  , adv "advance: continuing output with a stake credential" Reject $ onOutput 0 (\o -> o {txOutAddress = stakedCertAddr}) (advanceTx Inline med5 16 16)
  , adv "advance: output index past the end" Reject $ onSpendRedeemer (setField 6 (I 1)) (advanceTx Inline med5 16 16)
  , adv "advance: output index -1" Reject $ onSpendRedeemer (setField 6 (I (-1))) (advanceTx Inline med5 16 16)
  , adv "advance: written owner changed" Reject $ onDatum 0 (setField 0 (B healerKey)) (advanceTx Inline med5 16 16)
  , adv "advance: written tx id changed" Reject $ onDatum 0 (setField 1 (B (bs 32 0x99))) (advanceTx Inline med5 16 16)
  , adv "advance: written field index changed" Reject $ onDatum 0 (setField 2 (I 6)) (advanceTx Inline med5 16 16)
  , adv "advance: written total changed" Reject $ onDatum 0 (setField 4 (I 1)) (advanceTx Inline med5 16 16)
  , adv "advance: written checkpoint of the spent position" Reject $ onDatum 0 (setField 5 (B (hashCheckpoint (checkpointAt med5 16)))) (advanceTx Inline med5 16 16)
  , adv "advance: written waypoints without the new one" Reject $ onDatum 0 (setField 6 (B (waypointsTo med5 16))) (advanceTx Inline med5 16 16)
  , adv "advance: written with an eighth field" Reject $ onDatum 0 extraField (advanceTx Inline med5 16 16)
  , adv "advance: written as complete" Reject $ onDatum 0 (retag 1) (advanceTx Inline med5 16 16)
  , adv "advance: preimage of other bytes" Reject $
      onSpendRedeemer (setField 4 (Constr 0 [B (fieldOf (take 39 mediumItems))])) (advanceTx Inline med5 16 16)
  , adv "advance: compact of another transaction" Reject $
      onSpendRedeemer (setField 1 (B (compactOf med5 {fi = 2}))) (advanceTx Inline med5 16 16)
  ]
  where
    byteAt i b x = BS.take i x <> BS.singleton b <> BS.drop (i + 1) x
    -- A checkpoint bent the same way at 16 (spent, under its own digest) and
    -- at 32 (written): the port carries the spent prefix into the next one.
    forged f =
      committedTo (f (checkpointAt med5 16)) (advanceTx Inline med5 16 16)
        & onDatum 0 (setField 5 (B (hashCheckpoint (f (checkpointAt med5 32)))))

-- | A spent certificate whose committed checkpoint the walk could not have written.
s3 :: String -> String
s3 why =
  "S3: a field-grammar certificate token always sits over an inline datum this validator computed, so its committed checkpoint is one the walk wrote; "
    <> why

advanceShape :: [Case]
advanceShape =
  [ adv "advance: redeemer with an eighth field" (ShapeOnly advanceExtraWhy) $ onSpendRedeemer extraField (advanceTx Inline med5 16 16)
  , adv "advance: redeemer of constructor 2" Reject $ onSpendRedeemer (retag 2) (advanceTx Inline med5 16 16)
  ]

advanceExtraWhy :: String
advanceExtraWhy =
  "the port reads the seven Advance fields by position, each checked by its use; an eighth is read by no script, reaches no output, and no off-chain component decodes this redeemer"

-- * Spend: Reclaim

reclaimCases :: [Case]
reclaimCases =
  [ spendCase "reclaim: the owner burns an open certificate" Accept certRef burnTx
  , spendCase "reclaim: two burned together, the second complete" Accept certRef2 burnTwoTx
  , spendCase "reclaim: datum of another constructor" Accept certRef $ onSpentDatum (retag 3) burnTx
  , spendCase "reclaim: datum of the owner alone" Accept certRef $ onSpentDatum (takeFields 1) burnTx
  , spendCase "reclaim: no owner signature" Reject certRef burnTx {signatories = pkh <$> [walletKey]}
  , spendCase "reclaim: the token survives" Reject certRef $
      burnTx {mint = [], outputs = [TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing], redeemers = [(Spending certRef, reclaimR)]}
  , spendCase "reclaim: the token onto a fresh certificate" Reject certRef $
      burnTx {mint = [], outputs = [certOutput (datumAt med5 16)], redeemers = [(Spending certRef, reclaimR)]}
  , spendCase "reclaim: no datum" Reject certRef $ onInput certRef (\o -> o {txOutDatum = NoOutputDatum}) burnTx
  , spendCase "reclaim: datum not a constructor" Reject certRef $ onInput certRef (\o -> o {txOutDatum = inline (I 5)}) burnTx
  , spendCase "reclaim: owner not bytes" Reject certRef $ onSpentDatum (setField 0 (I 5)) burnTx
  , spendCase "reclaim: redeemer with a field" (ShapeOnly reclaimExtraWhy) certRef $ onSpendRedeemer (const (Constr 1 [I 7])) burnTx
  ]

reclaimExtraWhy :: String
reclaimExtraWhy =
  "the port reads only Reclaim's constructor index; a field is read by no script, the arm still requires the owner's signature and no output holding the token, and nothing off chain decodes the redeemer"

-- * Other purposes

purposeCases :: [Case]
purposeCases =
  [ Case
      { name = "rewarding purpose"
      , params = fpParams
      , scriptContext = rewardingContext burnTx {withdrawals = [(certCred, 0)], redeemers = (Rewarding certCred, I 0) : burnTx.redeemers} certCred
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = fpParams
      , scriptContext =
          let cert = TxCertRegStaking certCred Nothing
           in certifyingContext (burnTx {certs = [cert], redeemers = (Certifying 0 cert, I 0) : burnTx.redeemers}) 0
      , expect = Reject
      }
  ]
  where
    certCred = ScriptCredential (ScriptHash (toBuiltin certH))
