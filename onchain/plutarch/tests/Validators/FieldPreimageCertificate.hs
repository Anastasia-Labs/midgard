module Validators.FieldPreimageCertificate (tests) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Midgard.Scripts (compiled)
import Midgard.Validators.FieldPreimageCertificate (fieldPreimageCertificate)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, units)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "field_preimage_certificate"
    [ differentialPort ledger "field_preimage_certificate.field_preimage_certificate.mint" mintCases
    , differentialPort ledger "field_preimage_certificate.field_preimage_certificate.spend" spendCases
    , differentialPort ledger "field_preimage_certificate.field_preimage_certificate.else" purposeCases
    , oversizedCertTests
    ]

-- * Bytes, hashes and names

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

len :: ByteString -> Integer
len = toInteger . BS.length

-- | Bytes repeating a pattern, @n@ long.
filler :: [Word8] -> Int -> ByteString
filler pattern n = BS.pack (take n (cycle pattern))

certH, otherH, publisherKey, healerKey, walletKey :: ByteString
certH = bs 28 0x22
otherH = bs 28 0x44
publisherKey = bs 28 0x66
healerKey = bs 28 0x77
walletKey = bs 28 0x88

certCs, otherCs :: CurrencySymbol
certCs = CurrencySymbol (toBuiltin certH)
otherCs = CurrencySymbol (toBuiltin otherH)

certName, otherName :: TokenName
certName = TokenName "MIDGARD_FIELD_PREIMAGE_CERT"
otherName = TokenName "MIDGARD_FIELD_PREIMAGE_CERU"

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

-- | Replaces field @n@ of a constructor.
setField :: Int -> Data -> Data -> Data
setField n x (Constr i fs) = Constr i [if k == n then x else f | (k, f) <- zip [0 ..] fs]
setField _ _ d = d

retag :: Integer -> Data -> Data
retag i (Constr _ fs) = Constr i fs
retag _ d = d

takeFields :: Int -> Data -> Data
takeFields n (Constr i fs) = Constr i (take n fs)
takeFields _ d = d

extraField :: Data -> Data
extraField (Constr i fs) = Constr i (fs <> [I 7])
extraField d = d

-- * Compact CBOR (fraud_proofs/native_tx/compact)

zero32 :: ByteString
zero32 = bs 32 0

-- | Big-endian, @w@ bytes.
be :: Int -> Integer -> ByteString
be w n = BS.pack [fromInteger ((n `shiftR` (8 * i)) `mod` 256) | i <- [w - 1, w - 2 .. 0]]

-- | A canonical CBOR unsigned integer.
uint :: Integer -> ByteString
uint n
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [24, fromInteger n]
  | n < 65_536 = BS.cons 25 (be 2 n)
  | n < 4_294_967_296 = BS.cons 26 (be 4 n)
  | otherwise = BS.cons 27 (be 8 n)

k :: Int
k = 15_148

-- | §8.4's split.
split :: ByteString -> [ByteString]
split b
  | BS.length b <= k = [b]
  | otherwise = BS.take k b : split (BS.drop k b)

{- | A certification: which source, field and preimage, and the encodings of
the scalars of the disputed body, so a case can break one of them.
-}
data Cert = Cert
  { cKind :: Integer
  -- ^ the envelope: 0 normal, 1 forced
  , cField :: Integer
  , cPreimage :: ByteString
  , cPieces :: Maybe [ByteString]
  -- ^ the chunks published, when not §8.4's split
  , cFee :: ByteString
  , cStart :: ByteString
  , cEnd :: ByteString
  , cNetwork :: ByteString
  , cCode :: ByteString
  -- ^ the validity code and anything after it (normal envelope)
  , cBadHead :: Maybe Int
  -- ^ a hash item whose head is @58 1f@: body hashes 0 to 7, then 8 the witness-set hash
  , cWitness :: Maybe ByteString
  -- ^ the witness-set bytes, when not the honest encoding
  , cOwner :: ByteString
  }

smallest, corner, atCap :: ByteString
smallest = filler [0xa5, 0xc3, 0x0f] (k + 1)
corner = filler [0xb7, 0xe2, 0x14] 32_763
atCap = filler [0x3c, 0x9d] 32_768

honest :: Cert
honest =
  Cert
    { cKind = 0
    , cField = 0
    , cPreimage = smallest
    , cPieces = Nothing
    , cFee = uint 0
    , cStart = uint 0
    , cEnd = uint 0
    , cNetwork = uint 255
    , cCode = "\x00"
    , cBadHead = Nothing
    , cWitness = Nothing
    , cOwner = publisherKey
    }

commitment :: Cert -> ByteString
commitment c = blake c.cPreimage

-- | Field @i@'s commitment: the preimage's for the certified field, zero otherwise.
slot :: Cert -> Int -> ByteString
slot c i = if toInteger i == c.cField then commitment c else zero32

item :: Cert -> Int -> ByteString -> ByteString
item c i h = (if Just i == c.cBadHead then "\x58\x1f" else "\x58\x20") <> h

-- | Body hashes 0 to 5 are fields 0 to 5, then script integrity and auxiliary data.
bodyOf :: Cert -> ByteString
bodyOf c =
  "\x8c"
    <> mconcat [item c i (slot c i) | i <- [0 .. 2]]
    <> c.cFee
    <> c.cStart
    <> c.cEnd
    <> mconcat [item c i (slot c i) | i <- [3 .. 5]]
    <> item c 6 zero32
    <> item c 7 zero32
    <> c.cNetwork

-- | Address (field 7), script (field 6) and redeemer (field 8) witnesses.
witnessOf :: Cert -> ByteString
witnessOf c = fromMaybe ("\x83" <> hash32 (slot c 7) <> hash32 (slot c 6) <> hash32 (slot c 8)) c.cWitness
  where
    hash32 h = "\x58\x20" <> h

compactOf :: Cert -> ByteString
compactOf c
  | c.cKind == 1 = "\x83\x01" <> bodyOf c <> item c 8 (blake (witnessOf c))
  | otherwise = "\x84\x01" <> bodyOf c <> item c 8 (blake (witnessOf c)) <> c.cCode

txIdOf :: Cert -> ByteString
txIdOf c = blake ("MidgardNativeTxBodyV1\x01" <> bodyOf c)

chunksOf :: Cert -> [ByteString]
chunksOf c = fromMaybe (split c.cPreimage) c.cPieces

datumOf :: Cert -> Data
datumOf c =
  Constr
    0
    [B c.cOwner, B (txIdOf c), I c.cField, B (commitment c), I (len c.cPreimage), List (B . blake <$> chunksOf c)]

certify :: Cert -> [Integer] -> Integer -> Data
certify c indices out = Constr 0 [I c.cKind, B (compactOf c), B (witnessOf c), List (I <$> indices), I out]

retire :: Data
retire = Constr 1 []

carriageId :: TxId
carriageId = tid 0x44

chunkIn :: TxId -> Integer -> ByteString -> TxInInfo
chunkIn i n chunk = TxInInfo (TxOutRef i n) (TxOut (keyAddr publisherKey) (adaValue 2_000_000) (inline (B chunk)) Nothing)

certOutput :: Data -> TxOut
certOutput d = TxOut certAddr (value 2_000_000 [(certCs, certName, 1)]) (inline d) Nothing

-- | The certification of @c@: chunks as the only reference inputs, in order.
certTx :: Cert -> Tx
certTx c =
  emptyTx
    { inputs = [walletIn (TxOutRef (tid 0x51) 0)]
    , referenceInputs = [chunkIn carriageId n chunk | (n, chunk) <- zip [0 ..] (chunksOf c)]
    , outputs = [certOutput (datumOf c)]
    , mint = [(certCs, certName, 1)]
    , redeemers = [(Minting certCs, certify c [0 .. toInteger (length (chunksOf c)) - 1] 0)]
    }

onMintRedeemer :: (Data -> Data) -> Tx -> Tx
onMintRedeemer f tx = tx {redeemers = [(p, if p == Minting certCs then f r else r) | (p, r) <- tx.redeemers]}

onOutput :: Int -> (TxOut -> TxOut) -> Tx -> Tx
onOutput n f tx = tx {outputs = [if i == n then f o else o | (i, o) <- zip [0 ..] tx.outputs]}

onDatum :: (Data -> Data) -> Tx -> Tx
onDatum f = onOutput 0 $ \o -> case txOutDatum o of
  OutputDatum (Datum d) -> o {txOutDatum = inline (f (builtinDataToData d))}
  _ -> o

mintCase :: String -> Expect -> Tx -> Case
mintCase name verdict tx = Case {name, params = [], scriptContext = mintingContext tx certCs, expect = verdict}

certCase :: String -> Expect -> Cert -> Case
certCase name verdict c = mintCase name verdict (certTx c)

-- * Mint: Certify

mintCases :: [Case]
mintCases = acceptCases <> shapeCases <> contentCases <> compactCases <> witnessCases <> carriageCases <> retireCases

acceptCases :: [Case]
acceptCases =
  [ certCase "certify: two chunks, smallest tier 3, field 0" Accept honest
  , mintCase "certify: three chunks at the corner, shuffled among others" Accept shuffled
  , certCase "certify: three chunks at the aggregate cap, field 2" Accept honest {cPreimage = atCap, cField = 2}
  , certCase "certify: two full chunks, field 3" Accept honest {cPreimage = twoFull, cField = 3}
  , mintCase "certify: one reference input for two equal chunks" Accept $
      (certTx honest {cPreimage = twoFull}) {referenceInputs = [chunkIn carriageId 0 (BS.take k twoFull)]}
        & onMintRedeemer (setField 3 (List [I 0, I 0]))
  , certCase "certify: field 1" Accept honest {cField = 1}
  , certCase "certify: field 4, wide fee and start" Accept honest {cField = 4, cFee = uint 300, cStart = uint 70_000, cEnd = "\x20"}
  , certCase "certify: field 5, widest fee and end" Accept honest {cField = 5, cFee = uint 4_294_967_296, cStart = "\x20", cEnd = uint 1_099_511_627_776}
  , certCase "certify: field 3, fee 24" Accept honest {cField = 3, cFee = uint 24}
  , certCase "certify: field 6 (script witnesses)" Accept honest {cField = 6}
  , certCase "certify: field 7 (address witnesses)" Accept honest {cField = 7}
  , certCase "certify: field 8 (redeemers)" Accept honest {cField = 8}
  , -- The tx-id covers the body only, so the witness-set hash the compact
    -- structure carries is the minter's choice: this certifies other bytes as
    -- field 6 under the same tx-id as the case above. Readers compare
    -- `field_hash` with a commitment they authenticated themselves.
    certCase "certify: field 6, other bytes under the same tx id" Accept honest {cField = 6, cPreimage = atCap}
  , certCase "certify: forced source, field 0" Accept honest {cKind = 1}
  , certCase "certify: forced source, field 6, corner" Accept honest {cKind = 1, cField = 6, cPreimage = corner}
  , certCase "certify: network id 0" Accept honest {cNetwork = uint 0}
  , certCase "certify: network id 1, validity code 1" Accept honest {cNetwork = uint 1, cCode = "\x01"}
  , certCase "certify: an unrelated owner heals" Accept honest {cOwner = healerKey}
  ]
  where
    -- Chunk 0 at reference input 3, chunk 1 at 1 and chunk 2 at 2, an
    -- unrelated reference input at 0; the certificate is the second output,
    -- beside a token of another policy.
    c = honest {cPreimage = corner, cField = 1}
    shuffled =
      (certTx c)
        { referenceInputs =
            [ TxInInfo (TxOutRef (tid 0x40) 0) (TxOut wallet (adaValue 2_000_000) (inline (B "unrelated")) Nothing)
            , chunkIn (tid 0x45) 0 (chunksOf c !! 1)
            , chunkIn (tid 0x46) 0 (chunksOf c !! 2)
            , chunkIn (tid 0x47) 0 (head (chunksOf c))
            ]
        , inputs = [walletIn (TxOutRef (tid 0x51) 0), TxInInfo (TxOutRef (tid 0x52) 0) (TxOut wallet (value 2_000_000 [(otherCs, otherName, 1)]) NoOutputDatum Nothing)]
        , outputs = [walletOut, TxOut certAddr (value 2_000_000 [(certCs, certName, 1), (otherCs, otherName, 1)]) (inline (datumOf c)) Nothing]
        , redeemers = [(Minting certCs, certify c [3, 1, 2] 1)]
        }

(&) :: a -> (a -> b) -> b
x & f = f x

infixl 1 &

twoFull :: ByteString
twoFull = let half = filler [0x5a, 0x01, 0xfe] k in half <> half

-- | The output and the token: everything but the content.
shapeCases :: [Case]
shapeCases =
  [ mintCase "certify: negative output index" Reject $ onMintRedeemer (setField 4 (I (-1))) (certTx honest)
  , mintCase "certify: output index past the end" Reject $ onMintRedeemer (setField 4 (I 1)) (certTx honest)
  , mintCase "certify: output at another script" Reject $ onOutput 0 (\o -> o {txOutAddress = scriptAddr otherH}) (certTx honest)
  , mintCase "certify: output with a stake credential" Reject $ onOutput 0 (\o -> o {txOutAddress = stakedCertAddr}) (certTx honest)
  , mintCase "certify: output at a key address" Reject $ onOutput 0 (\o -> o {txOutAddress = wallet}) (certTx honest)
  , mintCase "certify: output with a reference script" Reject $
      onOutput 0 (\o -> o {txOutReferenceScript = Just (ScriptHash (toBuiltin otherH))}) (certTx honest)
  , mintCase "certify: datum by hash" Reject $
      onOutput 0 (\o -> o {txOutDatum = OutputDatumHash (DatumHash (toBuiltin (bs 32 0x0d)))}) (certTx honest)
  , mintCase "certify: no datum" Reject $ onOutput 0 (\o -> o {txOutDatum = NoOutputDatum}) (certTx honest)
  , mintCase "certify: datum constructor 1" Reject $ onDatum (retag 1) (certTx honest)
  , mintCase "certify: datum with a seventh field" Reject $ onDatum extraField (certTx honest)
  , mintCase "certify: datum without its digests" Reject $ onDatum (takeFields 5) (certTx honest)
  , mintCase "certify: quantity two" Reject $
      (certTx honest) {mint = [(certCs, certName, 2)], outputs = [certOutput (datumOf honest), TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing]}
  , mintCase "certify: a second name of the policy minted" Reject $
      (certTx honest)
        { mint = [(certCs, certName, 1), (certCs, otherName, 1)]
        , outputs = [certOutput (datumOf honest), TxOut wallet (value 2_000_000 [(certCs, otherName, 1)]) NoOutputDatum Nothing]
        }
  , mintCase "certify: another name than the constant" Reject $
      (certTx honest) {mint = [(certCs, otherName, 1)], outputs = [TxOut certAddr (value 2_000_000 [(certCs, otherName, 1)]) (inline (datumOf honest)) Nothing]}
  , mintCase "certify: output carries a second name of the policy" Reject $
      (certTx honest)
        { inputs = [walletIn (TxOutRef (tid 0x51) 0), TxInInfo (TxOutRef (tid 0x52) 0) (TxOut wallet (value 2_000_000 [(certCs, otherName, 1)]) NoOutputDatum Nothing)]
        , outputs = [TxOut certAddr (value 2_000_000 [(certCs, certName, 1), (certCs, otherName, 1)]) (inline (datumOf honest)) Nothing]
        }
  , mintCase "certify: output carries two tokens" Reject $
      (certTx honest)
        { inputs = [walletIn (TxOutRef (tid 0x51) 0), TxInInfo (TxOutRef (tid 0x52) 0) (TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing)]
        , outputs = [TxOut certAddr (value 2_000_000 [(certCs, certName, 2)]) (inline (datumOf honest)) Nothing]
        }
  , mintCase "certify: the token goes to another output" Reject $
      (certTx honest)
        { outputs =
            [ TxOut certAddr (adaValue 2_000_000) (inline (datumOf honest)) Nothing
            , TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing
            ]
        }
  , mintCase "certify: redeemer of constructor 2" Reject $ onMintRedeemer (retag 2) (certTx honest)
  , mintCase "certify: redeemer with a sixth field" (ShapeOnly certifyExtraWhy) $ onMintRedeemer extraField (certTx honest)
  ]

certifyExtraWhy :: String
certifyExtraWhy =
  "the port reads the five Certify fields by position, each checked by its use; a sixth is read by no script and reaches no output"

-- | The datum against the proved content.
contentCases :: [Case]
contentCases =
  [ certCase "certify: owner of 27 bytes" Reject honest {cOwner = bs 27 0x66}
  , mintCase "certify: owner not bytes" Reject $ onDatum (setField 0 (I 5)) (certTx honest)
  , mintCase "certify: tx id not bytes" Reject $ onDatum (setField 1 (I 5)) (certTx honest)
  , mintCase "certify: field index not an integer" Reject $ onDatum (setField 2 (B "")) (certTx honest)
  , mintCase "certify: field hash not bytes" Reject $ onDatum (setField 3 (I 5)) (certTx honest)
  , mintCase "certify: total length not an integer" Reject $ onDatum (setField 4 (B "")) (certTx honest)
  , mintCase "certify: digests not a list" Reject $ onDatum (setField 5 (I 5)) (certTx honest)
  , mintCase "certify: a digest not bytes" Reject $
      onDatum (setField 5 (List [B (blake (head (split smallest))), I 5])) (certTx honest)
  , mintCase "certify: one digest short" Reject $
      onDatum (setField 5 (List [B (blake (head (split smallest)))])) (certTx honest)
  , mintCase "certify: tx id of another transaction" Reject $ onDatum (setField 1 (B (bs 32 0x99))) (certTx honest)
  , mintCase "certify: field index of a zero field" Reject $ onDatum (setField 2 (I 1)) (certTx honest)
  , mintCase "certify: field index 9" Reject $ onDatum (setField 2 (I 9)) (certTx honest)
  , mintCase "certify: field index -1" Reject $ onDatum (setField 2 (I (-1))) (certTx honest)
  , mintCase "certify: another field hash" Reject $ onDatum (setField 3 (B (bs 32 0x99))) (certTx honest)
  , mintCase "certify: total length one too long" Reject $ onDatum (setField 4 (I (toInteger k + 2))) (certTx honest)
  , certCase "certify: a preimage of K bytes" Reject honest {cPreimage = BS.take k smallest}
  , mintCase "certify: an extra digest" Reject $
      onDatum (setField 5 (List (B . blake <$> split smallest <> [zero32]))) (certTx honest)
  , mintCase "certify: a tampered digest" Reject $
      onDatum (setField 5 (List [B (blake (head (split smallest))), B zero32])) (certTx honest)
  , mintCase "certify: chunks in reverse order" Reject $ onMintRedeemer (setField 3 (List [I 1, I 0])) (certTx honest)
  , certCase "certify: a lopsided split" Reject honest {cPieces = Just [BS.take (k - 1) smallest, BS.drop (k - 1) smallest]}
  , certCase "certify: an empty last chunk" Reject honest {cPreimage = twoFull, cPieces = Just (split twoFull <> [""])}
  , certCase "certify: chunks of other bytes" Reject honest {cPieces = Just (split (filler [0x11] (k + 1)))}
  , mintCase "certify: a tampered tail chunk at the corner" Reject $
      let c = honest {cPreimage = corner}
          tampered = case split corner of
            [c0, c1, c2] -> [c0, c1, BS.take (BS.length c2 - 1) c2 <> "\xff"]
            _ -> error "the corner is three chunks"
       in (certTx c) {referenceInputs = [chunkIn carriageId n ch | (n, ch) <- zip [0 ..] tampered]}
  ]

-- | The compact structure the tx-id is re-derived from.
compactCases :: [Case]
compactCases =
  [ mintCase "compact: envelope head 85" Reject $ onMintRedeemer (setField 1 (B (BS.cons 0x85 (BS.drop 1 (compactOf honest))))) (certTx honest)
  , mintCase "compact: version 2" Reject $ onMintRedeemer (setField 1 (B (BS.take 1 (compactOf honest) <> "\x02" <> BS.drop 2 (compactOf honest)))) (certTx honest)
  , mintCase "compact: body head 8b" Reject $ onMintRedeemer (setField 1 (B (BS.take 2 (compactOf honest) <> "\x8b" <> BS.drop 3 (compactOf honest)))) (certTx honest)
  , certCase "compact: head 58 1f on the spend inputs hash" Reject honest {cBadHead = Just 0}
  , certCase "compact: head 58 1f on the reference inputs hash" Reject honest {cBadHead = Just 1}
  , certCase "compact: head 58 1f on the outputs hash" Reject honest {cBadHead = Just 2}
  , certCase "compact: head 58 1f on the observers hash" Reject honest {cBadHead = Just 3}
  , certCase "compact: head 58 1f on the signers hash" Reject honest {cBadHead = Just 4, cField = 4}
  , certCase "compact: head 58 1f on the mint hash" Reject honest {cBadHead = Just 5}
  , certCase "compact: head 58 1f on the script integrity hash" Reject honest {cBadHead = Just 6}
  , certCase "compact: head 58 1f on the auxiliary data hash" Reject honest {cBadHead = Just 7}
  , certCase "compact: head 58 1f on the witness-set hash" Reject honest {cBadHead = Just 8}
  , certCase "compact: fee 18 05" Reject honest {cFee = "\x18\x05"}
  , certCase "compact: fee 19 00 ff" Reject honest {cFee = "\x19\x00\xff"}
  , certCase "compact: fee 1a 00 00 ff ff" Reject honest {cFee = "\x1a\x00\x00\xff\xff"}
  , certCase "compact: fee 1b 00 00 00 00 ff ff ff ff" Reject honest {cFee = "\x1b\x00\x00\x00\x00\xff\xff\xff\xff"}
  , certCase "compact: fee -1" Reject honest {cFee = "\x20"}
  , certCase "compact: fee head 1c" Reject honest {cFee = "\x1c"}
  , certCase "compact: fee as a bignum" Reject honest {cFee = "\xc2\x41\x05"}
  , certCase "compact: start bound 19 00 05" Reject honest {cStart = "\x19\x00\x05"}
  , certCase "compact: start bound 1a 00 00 01 00" Reject honest {cStart = "\x1a\x00\x00\x01\x00"}
  , certCase "compact: start bound 1b 00 00 00 00 00 01 00 00" Reject honest {cStart = "\x1b\x00\x00\x00\x00\x00\x01\x00\x00"}
  , certCase "compact: start bound -2" Reject honest {cStart = "\x21"}
  , certCase "compact: end bound -25" Reject honest {cEnd = "\x38\x18"}
  , certCase "compact: end bound 18 05" Reject honest {cEnd = "\x18\x05"}
  , certCase "compact: network id 2" Reject honest {cNetwork = uint 2}
  , certCase "compact: network id 24" Reject honest {cNetwork = uint 24}
  , certCase "compact: network id 19 00 ff" Reject honest {cNetwork = "\x19\x00\xff"}
  , certCase "compact: validity code 2" Reject honest {cCode = "\x02"}
  , certCase "compact: validity code 24" Reject honest {cCode = uint 24}
  , certCase "compact: a byte after the validity code" Reject honest {cCode = "\x00\x00"}
  , certCase "compact: no validity code" Reject honest {cCode = ""}
  , mintCase "compact: forced kind on a normal envelope" Reject $ onMintRedeemer (setField 0 (I 1)) (certTx honest)
  , mintCase "compact: normal kind on a forced envelope" Reject $ onMintRedeemer (setField 0 (I 0)) (certTx honest {cKind = 1})
  , mintCase "compact: source kind 2" Reject $ onMintRedeemer (setField 0 (I 2)) (certTx honest)
  , mintCase "compact: source kind -1" Reject $ onMintRedeemer (setField 0 (I (-1))) (certTx honest)
  , mintCase "compact: forced envelope with a byte after it" Reject $
      onMintRedeemer (setField 1 (B (compactOf honest {cKind = 1} <> "\x00"))) (certTx honest {cKind = 1})
  ]

-- | The witness set, checked against the compact structure's hash.
witnessCases :: [Case]
witnessCases =
  [ mintCase "witness set: not the hashed one" Reject $
      onMintRedeemer (setField 2 (B ("\x83" <> mconcat (replicate 3 ("\x58\x20" <> bs 32 0x01))))) (certTx honest)
  , certCase "witness set: head 84, field 6" Reject honest {cField = 6, cWitness = Just (BS.cons 0x84 (BS.drop 1 (witnessOf honest {cField = 6})))}
  , certCase "witness set: head 58 1f at offset 1, field 6" Reject (withWitnessByte 2 0x1f)
  , certCase "witness set: head 58 1f at offset 35, field 6" Reject (withWitnessByte 36 0x1f)
  , certCase "witness set: head 58 1f at offset 69, field 6" Reject (withWitnessByte 70 0x1f)
  , certCase "witness set: 102 bytes, field 6" Reject honest {cField = 6, cWitness = Just (BS.init (witnessOf honest {cField = 6}))}
  , certCase "witness set: a byte after it, field 7" Reject honest {cField = 7, cWitness = Just (witnessOf honest {cField = 7} <> "\x00")}
  , certCase "witness set: the address hash under field 6" Reject $
      honest {cField = 6, cWitness = Just ("\x83" <> "\x58\x20" <> commitment honest <> "\x58\x20" <> zero32 <> "\x58\x20" <> zero32)}
  , certCase "witness set: the script hash under field 7" Reject $
      honest {cField = 7, cWitness = Just ("\x83" <> "\x58\x20" <> zero32 <> "\x58\x20" <> commitment honest <> "\x58\x20" <> zero32)}
  , -- `field_commitment_at` reads the witness set only for fields 6 to 8, but
    -- the compiled script decodes it for every field.
    certCase "witness set: not decodable, field 0" Reject honest {cWitness = Just "\x00"}
  ]

-- | The field-6 witness set with the byte at an offset replaced.
withWitnessByte :: Int -> Word8 -> Cert
withWitnessByte at byte =
  let w = witnessOf honest {cField = 6}
   in honest {cField = 6, cWitness = Just (BS.take at w <> BS.singleton byte <> BS.drop (at + 1) w)}

-- | The raw carriage the chunk indices name.
carriageCases :: [Case]
carriageCases =
  [ mintCase "carriage: one chunk index short" Reject $ onMintRedeemer (setField 3 (List [I 0])) (certTx honest)
  , mintCase "carriage: one chunk index more" Reject $ onMintRedeemer (setField 3 (List [I 0, I 1, I 1])) (certTx honest)
  , mintCase "carriage: negative chunk index" Reject $ onMintRedeemer (setField 3 (List [I (-1), I 1])) (certTx honest)
  , mintCase "carriage: chunk index past the end" Reject $ onMintRedeemer (setField 3 (List [I 0, I 2])) (certTx honest)
  , mintCase "carriage: chunk by datum hash" Reject $
      (certTx honest)
        { referenceInputs =
            [ chunkIn carriageId 0 (head (split smallest))
            , TxInInfo (TxOutRef carriageId 1) (TxOut (keyAddr publisherKey) (adaValue 2_000_000) (OutputDatumHash (DatumHash (toBuiltin (blake "x")))) Nothing)
            ]
        }
  , mintCase "carriage: chunk with no datum" Reject $
      (certTx honest)
        { referenceInputs =
            [ chunkIn carriageId 0 (head (split smallest))
            , TxInInfo (TxOutRef carriageId 1) (TxOut (keyAddr publisherKey) (adaValue 2_000_000) NoOutputDatum Nothing)
            ]
        }
  , mintCase "carriage: chunk datum not bytes" Reject $
      (certTx honest)
        { referenceInputs =
            [ chunkIn carriageId 0 (head (split smallest))
            , TxInInfo (TxOutRef carriageId 1) (TxOut (keyAddr publisherKey) (adaValue 2_000_000) (inline (List [B (split smallest !! 1)])) Nothing)
            ]
        }
  ]

-- * Mint: Retire

certRef, certRef2 :: TxOutRef
certRef = TxOutRef (tid 0x33) 0
certRef2 = TxOutRef (tid 0x34) 0

certIn :: TxOutRef -> Data -> TxInInfo
certIn ref d = TxInInfo ref (TxOut certAddr (value 2_000_000 [(certCs, certName, 1)]) (inline d) Nothing)

honestDatum :: Data
honestDatum = datumOf honest

burnTx :: Tx
burnTx =
  emptyTx
    { inputs = [certIn certRef honestDatum, walletIn (TxOutRef (tid 0x51) 0)]
    , outputs = [walletOut]
    , mint = [(certCs, certName, -1)]
    , signatories = pkh <$> [publisherKey]
    , redeemers = [(Spending certRef, I 0), (Minting certCs, retire)]
    }

burnTwoTx :: Tx
burnTwoTx =
  burnTx
    { inputs = [certIn certRef honestDatum, certIn certRef2 (datumOf honest {cOwner = healerKey}), walletIn (TxOutRef (tid 0x51) 0)]
    , mint = [(certCs, certName, -2)]
    , signatories = pkh <$> [walletKey, publisherKey, healerKey]
    , redeemers = [(Spending certRef, I 0), (Spending certRef2, I 0), (Minting certCs, retire)]
    }

retireCases :: [Case]
retireCases =
  [ mintCase "retire: burns one" Accept burnTx
  , mintCase "retire: burns two" Accept burnTwoTx
  , mintCase "retire: mints one" Reject $
      (certTx honest) {redeemers = [(Minting certCs, retire)]}
  , mintCase "retire: burns one name and mints another" Reject $
      burnTx {mint = [(certCs, certName, -1), (certCs, otherName, 1)], outputs = [TxOut wallet (value 2_000_000 [(certCs, otherName, 1)]) NoOutputDatum Nothing]}
  , mintCase "retire: redeemer with a field" (ShapeOnly retireExtraWhy) $ onMintRedeemer (const (Constr 1 [I 7])) burnTx
  ]

retireExtraWhy :: String
retireExtraWhy =
  "the port reads only Retire's constructor index; a field is read by no script and the arm still requires every quantity of the policy negative"

-- * Spend

spendCase :: String -> Expect -> TxOutRef -> Tx -> Case
spendCase name verdict ref tx = Case {name, params = [], scriptContext = spendingContext tx ref, expect = verdict}

onInput :: TxOutRef -> (TxOut -> TxOut) -> Tx -> Tx
onInput ref f tx =
  tx {inputs = [if txInInfoOutRef i == ref then i {txInInfoResolved = f (txInInfoResolved i)} else i | i <- tx.inputs]}

spendCases :: [Case]
spendCases =
  [ spendCase "spend: the owner burns" Accept certRef burnTx
  , spendCase "spend: two burned together, the second" Accept certRef2 burnTwoTx
  , spendCase "spend: a datum UTxO with no token, by its owner" Accept certRef $
      burnTx
        { inputs = [TxInInfo certRef (TxOut certAddr (adaValue 2_000_000) (inline honestDatum) Nothing), walletIn (TxOutRef (tid 0x51) 0)]
        , mint = []
        , redeemers = [(Spending certRef, I 0)]
        }
  , spendCase "spend: datum of the owner field alone" Accept certRef $
      onInput certRef (\o -> o {txOutDatum = inline (Constr 0 [B publisherKey])}) burnTx
  , spendCase "spend: datum of another constructor" Accept certRef $
      onInput certRef (\o -> o {txOutDatum = inline (Constr 3 [B publisherKey, I 1])}) burnTx
  , spendCase "spend: no owner signature" Reject certRef burnTx {signatories = pkh <$> [walletKey]}
  , spendCase "spend: no signature" Reject certRef burnTx {signatories = []}
  , spendCase "spend: the token survives" Reject certRef $
      burnTx
        { mint = []
        , outputs = [TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing]
        , redeemers = [(Spending certRef, I 0)]
        }
  , spendCase "spend: the token onto a fresh datum" Reject certRef $
      burnTx
        { mint = []
        , outputs = [certOutput (datumOf honest {cOwner = healerKey})]
        , redeemers = [(Spending certRef, I 0)]
        }
  , spendCase "spend: two spent, one burned" Reject certRef $
      burnTwoTx {mint = [(certCs, certName, -1)], outputs = [TxOut wallet (value 2_000_000 [(certCs, certName, 1)]) NoOutputDatum Nothing]}
  , spendCase "spend: no datum" Reject certRef $
      onInput certRef (\o -> o {txOutDatum = NoOutputDatum}) burnTx
  , spendCase "spend: datum not a constructor" Reject certRef $
      onInput certRef (\o -> o {txOutDatum = inline (I 5)}) burnTx
  , spendCase "spend: owner not bytes" Reject certRef $
      onInput certRef (\o -> o {txOutDatum = inline (setField 0 (I 5) honestDatum)}) burnTx
  ]

-- * Other purposes

purposeCases :: [Case]
purposeCases =
  [ Case
      { name = "rewarding purpose"
      , params = []
      , scriptContext =
          rewardingContext
            burnTx {withdrawals = [(certCred, 0)], redeemers = (Rewarding certCred, I 0) : burnTx.redeemers}
            certCred
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = []
      , scriptContext =
          let cert = TxCertRegStaking certCred Nothing
           in certifyingContext (burnTx {certs = [cert], redeemers = (Certifying 0 cert, I 0) : burnTx.redeemers}) 0
      , expect = Reject
      }
  ]
  where
    certCred = ScriptCredential (ScriptHash (toBuiltin certH))

-- * Phase 6 Item 5b: > 32,768 B certification (Plutarch-only)

oversizedCertTests :: TestTree
oversizedCertTests =
  testGroup
    "Phase 6 Item 5b: > 32,768 B certification"
    [ testCase "certify: 32,769 B (3 chunks) accepted under L1 caps" $
        assertMintAccept (certTx honest {cPreimage = aboveCap})
    , testCase "certify: 45,444 B (3 full chunks, body field 2) accepted under L1 caps" $
        assertMintAccept (certTx honest {cField = 2, cPreimage = threeFull})
    , testCase "certify: 45,444 B (3 full chunks, witness field 6, forced source) accepted under L1 caps" $
        assertMintAccept (certTx honest {cKind = 1, cField = 6, cPreimage = threeFull})
    , testCase "certify: 32,769 B with tampered third chunk rejected" $ do
        let c = honest {cPreimage = aboveCap}
            tampered = case split aboveCap of
              [c0, c1, c2] -> [c0, c1, BS.take (BS.length c2 - 1) c2 <> "\xff"]
              _ -> error "32,769 B splits into three chunks"
            tx = (certTx c) {referenceInputs = [chunkIn carriageId n ch | (n, ch) <- zip [0 ..] tampered]}
        assertMintReject tx
    ]
  where
    script = compiled fieldPreimageCertificate
    aboveCap = filler [0x3c, 0x9d] 32_769
    threeFull = filler [0x71, 0x2a, 0x9f] (3 * k)
    assertMintAccept tx =
      case evaluated script [toData (mintingContext tx certCs)] of
        (Just _, ExBudget cpu mem) -> do
          assertBool ("CPU " <> show (units cpu) <> " exceeds L1 10B cap") (units cpu < 10_000_000_000)
          assertBool ("MEM " <> show (units mem) <> " exceeds L1 14M cap") (units mem < 14_000_000)
        (Nothing, _) -> assertFailure "expected field_preimage_certificate to accept > 32,768 B preimage"
    assertMintReject tx =
      case evaluated script [toData (mintingContext tx certCs)] of
        (Nothing, _) -> pure ()
        (Just _, _) -> assertFailure "expected field_preimage_certificate to reject tampered > 32,768 B preimage"
