module Validators.ScriptDecode.Data (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Plutarch.Evaluate (applyArguments, evalScript')
import PlutusCore qualified as PLC
import UntypedPlutusCore qualified as UPLC
import Midgard.Lib.ScriptDecode.DataStep (psummaryOf)
import Midgard.Scripts (compiled)
import Midgard.Validators.ScriptDecode (scriptDecodeData)
import Plutarch.Prelude (plam, (#))
import Plutarch.Script (Script (Script), serialiseScript)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Validators.ScriptDecode.DataFixtures
import Validators.ScriptDecode.DataGolden qualified as G
import Validators.ScriptDecode.StakeFixtures

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script_decode_data_v1"
    [ differentialPort ledger "script_decode_v1.script_decode_data_v1.withdraw" withdrawCases
    , differentialPort ledger "script_decode_v1.script_decode_data_v1.else" purposeCases
    , differentialPort ledger "script_decode_v1.script_decode_v1.spend" coordinatorCases
    , classCheck
    , testCase "a map of 65,536 entries: the five-byte header" (mapHeader 65_536)
    , testCase "a map of 65,535 entries: the three-byte header" (mapHeader 65_535)
    ]

prover :: Stepper
prover = dataProver

withdrawCases :: [Case]
withdrawCases =
  integerCases
    <> bignumCases
    <> bytesCases
    <> listCases
    <> mapCases
    <> constrCases
    <> nestingCases
    <> cutCases
    <> limitCases
    <> flatCases
    <> controlCases
    <> guardCases prover dataSample
    <> provenCases
    <> transcribedCases
    <> goldenCases
    <> marginalCases
    <> [Case "walk: the coordinator's walk of a nested constant, as the staker sees it" [] (snd (coordinatorWalk walkRun walkSegs)) Accept]

-- * Constants

-- | A constant in these pieces, walked from its first item in segments of @fuel@ ticks to the control @wanted@.
walkTo :: String -> Integer -> [ByteString] -> (Run -> Data) -> Case
walkTo name fuel pieces wanted =
  let r = dataRun pieces
   in stakeCase name Accept (stakeTx r (ending name (wanted r) (walkData r fuel dataStart [rootFrame])))

-- | The CBOR of a value, as the Flat writer cuts it, must decode to the model's summary of the value.
value :: String -> Integer -> ByteString -> Data -> Case
value name fuel cbor d = walkTo name fuel (splitAt255 cbor) (const (valueReturn d))

-- | Its canonical CBOR.
canonical :: String -> Integer -> Data -> Case
canonical name fuel d = value name fuel (serialise d) d

-- | CBOR the Data class refuses: InvalidData at the bit after the zero chunk byte.
invalid :: String -> ByteString -> Case
invalid name cbor = let pieces = splitAt255 cbor in walkTo name 3 pieces (\r -> refusedAt r 16 (8 * zeroAt pieces + 8))

-- | A run of @n@ bytes, none zero.
pattern' :: Int -> Int -> ByteString
pattern' n seed = BS.pack [fromIntegral ((i * 7 + seed) `mod` 251 + 1) | i <- [0 .. n - 1]]

integerCases :: [Case]
integerCases =
  [canonical ("integer " <> show n) 1 (I n) | n <- edges <> fmap (\x -> -1 - x) edges]
    <> [ value ("integer 1 with a head of " <> show w <> " bytes") 1 (headW 0 w 1) (I 1) | w <- [1, 2, 4, 8]]
    <> [ value ("integer -1000 with a head of " <> show w <> " bytes") 1 (headW 1 w 999) (I (-1000)) | w <- [2, 4, 8]]
    <> [ value "integer 2^64 - 1 in eight bytes" 1 (headW 0 8 (2 ^ (64 :: Int) - 1)) (I (2 ^ (64 :: Int) - 1))
       , value "integer -2^64 in eight bytes" 1 (headW 1 8 (2 ^ (64 :: Int) - 1)) (I (-(2 ^ (64 :: Int))))
       , invalid "an integer with additional information 28" "\x1c"
       , invalid "an integer with additional information 30" "\x3e"
       , -- Bytes enough for a 16, 32 or 64-byte argument follow: only the
         -- refusal of additional information 28 to 30 makes these invalid.
         invalid "an integer with additional information 28 and 16 bytes after it" ("\x1c" <> BS.replicate 16 1)
       , invalid "an integer with additional information 29 and 32 bytes after it" ("\x1d" <> BS.replicate 32 1)
       , invalid "a negative integer with additional information 30 and 64 bytes after it" ("\x3e" <> BS.replicate 64 1)
       , invalid "an indefinite integer" "\x1f"
       , invalid "an indefinite negative integer" "\x3f"
       , invalid "a text string" "\x61\x61"
       , invalid "a simple value" "\xf6"
       , invalid "a float" "\xf9\x00\x00"
       ]
  where
    edges = [0, 1, 23, 24, 255, 256, 65535, 65536, 2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1]

-- | A bignum: tag 2 or 3, then the magnitude's CBOR.
bignum :: Bool -> ByteString -> ByteString
bignum negative magnitude = BS.singleton (if negative then 0xc3 else 0xc2) <> magnitude

-- | The integer a bignum's magnitude bytes stand for.
ofMagnitude :: Bool -> ByteString -> Integer
ofMagnitude negative b = let m = BS.foldl' (\acc w -> acc * 256 + toInteger w) 0 b in if negative then -1 - m else m

definite :: ByteString -> ByteString
definite b = cborHead 2 (toInteger (BS.length b)) <> b

-- | An indefinite byte string of these chunks.
chunksOf :: [ByteString] -> ByteString
chunksOf cs = indefinite 2 <> BS.concat (definite <$> cs) <> cborBreak

-- | Pieces of at most @n@ bytes.
piecesOf :: Int -> ByteString -> [ByteString]
piecesOf n b
  | BS.null b = []
  | otherwise = let (h, t) = BS.splitAt n b in h : piecesOf n t

bignumCases :: [Case]
bignumCases =
  [ canonical ("a bignum " <> sign <> "of " <> show k <> " bytes") 2 (I (s (2 ^ (8 * k - 1) + 12345)))
  | k <- [9 :: Int, 32, 63, 64, 65, 66, 128, 129, 300, 520]
  , (sign, s) <- [("", id), ("negative ", \x -> -1 - x)]
  ]
    <> [ value "a bignum of 9 bytes with a leading zero" 1 (bignum False (definite ("\x00" <> mag 9))) (I (ofMagnitude False (mag 9)))
       , value "a bignum that fits 64 bits" 1 (bignum False (definite (mag 8))) (I (ofMagnitude False (mag 8)))
       , value "a negative bignum that fits 64 bits" 1 (bignum True (definite (mag 8))) (I (ofMagnitude True (mag 8)))
       , value "a bignum of one byte" 1 (bignum False "\x41\x01") (I 1)
       , value "a bignum of no bytes is 0" 1 (bignum False "\x40") (I 0)
       , value "a negative bignum of no bytes is -1" 1 (bignum True "\x40") (I (-1))
       , value "a bignum of 64 zero bytes is 0" 1 (bignum False (definite (BS.replicate 64 0))) (I 0)
       , value "a bignum in chunks: a zero chunk, then one byte" 1 (bignum False (chunksOf ["", "\x00", "\x01"])) (I 1)
       , value "an indefinite bignum with no chunk" 1 (bignum False (chunksOf [])) (I 0)
       , value "a bignum of 70 bytes in chunks of 10" 2 (bignum False (chunksOf (piecesOf 10 (mag 70)))) (I (ofMagnitude False (mag 70)))
       , value "a bignum of 300 bytes in chunks of 64 with zero bytes first" 2 (bignum False (chunksOf (piecesOf 64 (BS.replicate 40 0 <> mag 300)))) (I (ofMagnitude False (mag 300)))
       , value "a negative bignum of 65 one-bytes: the magnitude's carry" 2 (bignum True (chunksOf [BS.replicate 64 0xff, "\xff"])) (I (ofMagnitude True (BS.replicate 65 0xff)))
       , value "a negative bignum of 64 one-bytes" 2 (bignum True (definite (BS.replicate 64 0xff))) (I (ofMagnitude True (BS.replicate 64 0xff)))
       , value "a bignum whose magnitude reaches 65 bytes in its last chunk" 2 (bignum False (chunksOf [mag 64, "\x07"])) (I (ofMagnitude False (mag 64 <> "\x07")))
       , value "a bignum of 4,200 bytes: the sink flushes a blob chunk" 30 (bignum False (chunksOf (piecesOf 64 (mag 4200)))) (I (ofMagnitude False (mag 4200)))
       , invalid "a bignum of 65 bytes in one string" (bignum False (definite (mag 65)))
       , invalid "a bignum chunk of 65 bytes" (bignum False (indefinite 2 <> definite (mag 65) <> cborBreak))
       , invalid "a bignum over an integer" "\xc2\x01"
       , invalid "a bignum over a constructor" "\xc2\xd8\x79\x80"
       , invalid "a bignum chunk of another major type" (bignum False (indefinite 2 <> "\x01" <> cborBreak))
       , invalid "a bignum chunk that is itself indefinite" (bignum False (indefinite 2 <> indefinite 2 <> cborBreak <> cborBreak))
       , invalid "tag 2 in a one-byte head" "\xd8\x02\x41\x01"
       , invalid "tag 3 in a one-byte head" "\xd8\x03\x41\x01"
       , invalid "an indefinite tag" "\xdf"
       ]
  where
    mag n = pattern' n 3

bytesCases :: [Case]
bytesCases =
  [canonical ("bytes of " <> show n) (if n > 1000 then 20 else 2) (B (pattern' n 5)) | n <- [0, 1, 23, 24, 63, 64, 65, 127, 128, 129, 255, 256, 4095, 4096, 8900]]
    <> [ value "bytes of 1 behind a two-byte length" 1 ("\x59\x00\x01" <> "\xab") (B "\xab")
       , value "bytes of 64 behind an eight-byte length" 1 (headW 2 8 64 <> pattern' 64 1) (B (pattern' 64 1))
       , value "bytes in no chunk" 1 (chunksOf []) (B "")
       , value "bytes in one empty chunk" 1 (chunksOf [""]) (B "")
       , value "bytes in chunks of 1 and 1" 1 (chunksOf ["\x01", "\x02"]) (B "\x01\x02")
       , value "bytes of 64 in one chunk" 1 (chunksOf [pattern' 64 2]) (B (pattern' 64 2))
       , value "bytes of 128 in chunks of 64" 1 (chunksOf (piecesOf 64 (pattern' 128 2))) (B (pattern' 128 2))
       , value "bytes of 300 in uneven chunks: 10, then 64s" 2 (chunksOf (BS.take 10 (pattern' 300 4) : piecesOf 64 (BS.drop 10 (pattern' 300 4)))) (B (pattern' 300 4))
       , value "bytes of 4,095 in chunks of 63" 20 (chunksOf (piecesOf 63 (pattern' 4095 6))) (B (pattern' 4095 6))
       , value "bytes of 8,900 in uneven chunks" 30 (chunksOf (BS.take 10 (pattern' 8900 7) : piecesOf 64 (BS.drop 10 (pattern' 8900 7)))) (B (pattern' 8900 7))
       , invalid "bytes of 65 in one string" (definite (pattern' 65 1))
       , invalid "a chunk of 65 bytes" (indefinite 2 <> definite (pattern' 65 1) <> cborBreak)
       , invalid "a chunk that is itself indefinite" (indefinite 2 <> indefinite 2 <> definite "\x01" <> cborBreak <> cborBreak)
       , invalid "a chunk of another major type" (indefinite 2 <> "\x01" <> cborBreak)
       , invalid "a text chunk" (indefinite 2 <> "\x61\x61" <> cborBreak)
       , invalid "a chunk head with additional information 28" (indefinite 2 <> "\x5c" <> cborBreak)
       , invalid "a chunk head with additional information 28 over a 16-byte length of 1" (indefinite 2 <> "\x5c" <> BS.replicate 15 0 <> "\x01\xaa" <> cborBreak)
       , invalid "indefinite bytes with no break" (indefinite 2 <> definite "\x01")
       , invalid "definite bytes cut short" "\x45\x01\x02"
       ]

listCases :: [Case]
listCases =
  [ canonical "the empty list" 1 (List [])
  , canonical "a list of one integer" 1 (List [I 1])
  , canonical "a list of 300 integers" 40 (List (I <$> [1 .. 300]))
  , canonical "a list of every kind" 4 (List [I 7, B "ab", List [], Map [(I 1, I 2)], Constr 3 [I 4]])
  , value "an indefinite empty list" 1 (indefinite 4 <> cborBreak) (List [])
  , value "a definite list of two" 1 "\x82\x01\x02" (List [I 1, I 2])
  , value "a definite list behind a one-byte length" 1 (headW 4 1 2 <> "\x01\x02") (List [I 1, I 2])
  , value "a definite list behind an eight-byte length" 1 (headW 4 8 1 <> "\x01") (List [I 1])
  , value "a definite list of 30 in an indefinite one" 5 (indefinite 4 <> cborHead 4 30 <> BS.replicate 30 0x05 <> cborBreak) (List [List (replicate 30 (I 5))])
  , invalid "a definite list cut short" "\x83\x01"
  , invalid "an indefinite list with no break" "\x9f\x01"
  , invalid "a definite list with a break inside" "\x82\x01\xff"
  , invalid "a break at the top" "\xff"
  ]

mapCases :: [Case]
mapCases =
  [ canonical "the empty map" 1 (Map [])
  , canonical "a map of one entry" 1 (Map [(I 1, B "")])
  , canonical "a map with a repeated key, unsorted" 2 (Map [(I 3, I 1), (I 1, I 2), (I 3, List [])])
  , canonical "a map of 40 entries" 20 (Map [(I k, B "\xaa") | k <- [1 .. 40]])
  , canonical "a map of 300 entries" 40 (Map [(I k, I (k * 3)) | k <- [1 .. 300]])
  , value "an indefinite empty map" 1 (indefinite 5 <> cborBreak) (Map [])
  , value "an indefinite map of one entry" 1 (indefinite 5 <> "\x01\x02" <> cborBreak) (Map [(I 1, I 2)])
  , value "a map behind a two-byte length" 1 (headW 5 2 1 <> "\x01\x02") (Map [(I 1, I 2)])
  , invalid "an indefinite map with a break after a key" (indefinite 5 <> "\x01" <> cborBreak)
  , invalid "a map with no value" "\xa1\x01"
  , invalid "a definite map with a break" "\xa1\xff"
  , invalid "an indefinite map with no break" (indefinite 5 <> "\x01\x02")
  ]

-- | A constructor of tag @tag@ (in the head given) over a definite list of fields.
tagged :: ByteString -> [Data] -> ByteString
tagged tagHead fields = tagHead <> cborHead 4 (toInteger (length fields)) <> BS.concat (serialise <$> fields)

constrCases :: [Case]
constrCases =
  [canonical ("constructor " <> show c) 1 (Constr c [I 1, B "\x02"]) | c <- [0, 6, 7, 100, 127, 128, 255, 256, 65535, 65536, 2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1]]
    <> [canonical ("constructor " <> show c <> " of no field") 1 (Constr c []) | c <- [0, 6, 7, 127, 128, 2 ^ (64 :: Int) - 1]]
    <> [ value "constructor 0 under tag 121 in a two-byte head" 1 (tagged (headW 6 2 121) [I 1]) (Constr 0 [I 1])
       , value "constructor 7 under tag 1280 in a four-byte head" 1 (tagged (headW 6 4 1280) []) (Constr 7 [])
       , value "constructor 127 under tag 1400" 1 (tagged (headW 6 2 1400) [I 9]) (Constr 127 [I 9])
       , value "constructor 0 over an indefinite list" 1 ("\xd8\x79" <> indefinite 4 <> "\x01" <> cborBreak) (Constr 0 [I 1])
       , value "tag 102 over a definite pair: constructor 0" 1 "\xd8\x66\x82\x00\x80" (Constr 0 [])
       , value "tag 102 over an indefinite pair" 1 ("\xd8\x66" <> indefinite 4 <> "\x00\x80" <> cborBreak) (Constr 0 [])
       , value "tag 102 over an indefinite pair of indefinite fields" 1 ("\xd8\x66" <> indefinite 4 <> "\x00" <> indefinite 4 <> "\x01" <> cborBreak <> cborBreak) (Constr 0 [I 1])
       , value "tag 102: constructor 200" 1 "\xd8\x66\x82\x18\xc8\x80" (Constr 200 [])
       , value "tag 102: constructor 5 under a one-byte head" 1 "\xd8\x66\x82\x18\x05\x81\x01" (Constr 5 [I 1])
       , value "tag 102: constructor 2^64 - 1, the largest index" 1 ("\xd8\x66\x82" <> headW 0 8 (2 ^ (64 :: Int) - 1) <> "\x81\x01") (Constr (2 ^ (64 :: Int) - 1) [I 1])
       , value "tag 102 in a two-byte head" 1 (headW 6 2 102 <> "\x82\x18\xc8\x80") (Constr 200 [])
       , invalid "tag 102: an index of 2^64 as a bignum" ("\xd8\x66\x82\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00\x80")
       , invalid "tag 102: a negative index" "\xd8\x66\x82\x20\x80"
       , invalid "tag 102: an indefinite index" "\xd8\x66\x82\x1f\x80"
       , invalid "tag 102 over a triple" "\xd8\x66\x83\x00\x80\x00"
       , invalid "tag 102 over a single" "\xd8\x66\x81\x00"
       , invalid "tag 102 over a map" "\xd8\x66\xa1\x00\x80"
       , invalid "tag 102: fields that are bytes" "\xd8\x66\x82\x01\x40"
       , invalid "tag 102: fields that are a map" "\xd8\x66\x82\x00\xa0"
       , invalid "tag 102 indefinite: no break after the fields" "\xd8\x66\x9f\x00\x80\x01"
       , invalid "tag 102 indefinite: the fields cut short" "\xd8\x66\x9f\x00\x80"
       , invalid "tag 102 indefinite: a break after the index" "\xd8\x66\x9f\x00\xff"
       , invalid "tag 120" "\xd8\x78\x80"
       , invalid "tag 128" "\xd8\x80\x80"
       , invalid "tag 1279" "\xd9\x04\xff\x80"
       , invalid "tag 1401" "\xd9\x05\x79\x80"
       , invalid "tag 121 over an integer" "\xd8\x79\x01"
       , invalid "tag 127 over a map" "\xd8\x7f\xa0"
       , invalid "tag 121 with no fields" "\xd8\x79"
       ]

nestingCases :: [Case]
nestingCases =
  [ canonical "constructors nested 20 deep with lists beside them" 8 nested
  , canonical "lists nested 200 deep" 40 (iterate (List . pure) (I 0) !! 200)
  , canonical "maps nested 6 deep in keys and values" 20 (iterate (\d -> Map [(d, d)]) (I 1) !! 6)
  , value "a list nested 600 deep: the class keeps no depth limit" 60 (BS.replicate 600 0x81 <> "\x00") (iterate (List . pure) (I 0) !! 600)
  ]
  where
    nested = foldl (\inner i -> Constr i [inner, List [I i]]) (I 0) [1 .. 20]

-- | One value of every form, nested, for the cuts.
everyForm :: ByteString
everyForm =
  "\xd8\x79\x9f"
    <> "\x82\x01\x20"
    <> "\xa1\x41\xaa\x40"
    <> bignum False (definite (pattern' 10 1))
    <> bignum True (chunksOf ["\x01", "\x02"])
    <> chunksOf ["\x01", "\x02\x03"]
    <> "\xbf\x01\x02\xff"
    <> "\xd8\x66\x82\x18\xc8\x80"
    <> "\xd8\x66\x9f\x00\x80\xff"
    <> headW 0 8 7
    <> "\xff"

everyFormValue :: Data
everyFormValue =
  Constr
    0
    [ List [I 1, I (-1)]
    , Map [(B "\xaa", B "")]
    , I (ofMagnitude False (pattern' 10 1))
    , I (-1 - 0x0102)
    , B "\x01\x02\x03"
    , Map [(I 1, I 2)]
    , Constr 200 []
    , Constr 0 []
    , I 7
    ]

cutCases :: [Case]
cutCases =
  value "every form, whole" 3 everyForm everyFormValue
    : walkTo "every form in pieces of one byte" 5 (piecesOf 1 everyForm) (const (valueReturn everyFormValue))
    : walkTo "every form in pieces of seven bytes" 5 (piecesOf 7 everyForm) (const (valueReturn everyFormValue))
    : [invalid ("every form cut at byte " <> show n) (BS.take n everyForm) | n <- [0 .. BS.length everyForm - 1]]

-- | The Flat bytes of a constant whose item is followed by @n@ chunks of one byte.
trailing :: Int -> ByteString -> [ByteString]
trailing n cbor = cbor : replicate n "\x07"

limitCases :: [Case]
limitCases =
  [ walkTo "an item then 31 chunks: the trail ends in the delivering tick" 1 (trailing 31 "\x00") (const (valueReturn (I 0)))
  , walkTo "an item then 32 chunks: the trail pauses" 1 (trailing 32 "\x00") (const (valueReturn (I 0)))
  , walkTo "an item then 33 chunks" 1 (trailing 33 "\x00") (const (valueReturn (I 0)))
  , walkTo "an item then 100 chunks" 1 (trailing 100 "\x00") (const (valueReturn (I 0)))
  , let pieces = trailing 32 "\xf6" in walkTo "invalid CBOR then 32 chunks: the skim pauses" 1 pieces (\r -> refusedAt r 16 (8 * zeroAt pieces + 8))
  , let pieces = trailing 31 "\xf6" in walkTo "invalid CBOR then 31 chunks" 1 pieces (\r -> refusedAt r 16 (8 * zeroAt pieces + 8))
  , let pieces = trailing 70 "\xf6" in walkTo "invalid CBOR then 70 chunks" 1 pieces (\r -> refusedAt r 16 (8 * zeroAt pieces + 8))
  , walkTo "a head straddling two chunks" 1 (cutAt [3] (headW 0 8 (2 ^ (32 :: Int)))) (const (valueReturn (I (2 ^ (32 :: Int)))))
  , walkTo "a byte string straddling three chunks" 1 (cutAt [5, 12] (definite (pattern' 20 9))) (const (valueReturn (B (pattern' 20 9))))
  , walkTo "a constant ending a chunk, the trail in the next" 1 ["\x82\x01\x02", "\x07"] (const (valueReturn (List [I 1, I 2])))
  ]
  where
    cutAt cuts b = let bounds = zip (0 : cuts) (cuts <> [BS.length b]) in [BS.take (e - st) (BS.drop st b) | (st, e) <- bounds, e > st]

{- | Flat framing around the CBOR: from @script_decode_data_trailing_chunks_are_still_framed@,
@script_decode_data_truncation_beats_invalid_data@ and
@script_decode_data_constant_is_its_first_item@ of @script-decode-v1.test.ak@.
-}
flatCases :: [Case]
flatCases =
  [ raw "a chunk after the item runs past the Flat bytes" [1, 0, 5, 1] (\r -> refusedAt r 3 (8 * 3))
  , raw "the first chunk runs past the Flat bytes" [5, 1, 1] (\r -> refusedAt r 3 8)
  , raw "invalid CBOR, then a chunk past the Flat bytes" [1, 96, 9, 1] (\r -> refusedAt r 3 (8 * 3))
  , raw "no terminating chunk" [1, 1] (\r -> refusedAt r 3 (8 * 3))
  , raw "no chunk at all" [] (\r -> refusedAt r 3 8)
  , raw "an empty byte string" [0] (\r -> refusedAt r 16 16)
  , -- The trail pauses after 32 chunks (DTrail) and meets the bad chunk at byte 83.
    raw "an item, 40 chunks, then a chunk past the Flat bytes: the trail's own refusal" ([1, 0] <> concat (replicate 40 [1, 7]) <> [5, 1]) (\r -> refusedAt r 3 (8 * 83))
  , walkTo "bytes after the first item are not decoded: 00 00" 1 ["\x00\x00"] (const (valueReturn (I 0)))
  , walkTo "bytes after the first item are not decoded: 00 ff" 1 ["\x00\xff"] (const (valueReturn (I 0)))
  , walkTo "two constructors: the first is the constant" 1 ["\xd8\x79\x80\xd8\x79\x80"] (const (valueReturn (Constr 0 [])))
  , walkTo "an item then 600 bytes of ff" 1 (splitAt255 ("\x00" <> BS.replicate 600 0xff)) (const (valueReturn (I 0)))
  , walkTo "an item cut by the end of the Flat bytes inside a chunk" 1 ["\x82\x01"] (\r -> refusedAt r 16 (8 * zeroAt ["\x82\x01"] + 8))
  ]
  where
    -- Flat bytes: the filler byte, then these bytes and no final pad.
    raw name bytes wanted =
      let r = runOf (BS.pack (0x01 : bytes))
       in stakeCase name Accept (stakeTx r (ending name (wanted r) (walkData r 2 dataStart [rootFrame])))

-- * Every mode: a tick (the link's checks are 'guardCases', once)

-- | One tick from a machine over frames.
tickCase :: String -> Run -> Data -> [Data] -> Case
tickCase name r m frames = let seg = Seg m frames emptyRoot 1 in stakeCase (name <> ": a tick") Accept (stakeTx r [(seg, fst (step prover r seg))])

controlCases :: [Case]
controlCases =
  [ tickCase "DItem: an integer delivered to the root" (dataRun ["\x01"]) dataStart [rootFrame]
    , tickCase "DItem: a list opened" (dataRun ["\x82\x01\x02"]) dataStart [rootFrame]
    , tickCase "DItem: an item delivered into a list" (dataRun ["\x82\x01\x02"]) (dataMachine [listFrame 2 0, rootFrame] (itemSource 3 2 item)) [listFrame 2 0, rootFrame]
    , tickCase "DItem: the last item of a list starts its fold" (dataRun ["\x82\x01\x02"]) (dataMachine [listFrame 2 1, itemFrame (I 1), rootFrame] (itemSource 4 1 item)) [listFrame 2 1, itemFrame (I 1), rootFrame]
    , tickCase "DItem: a key delivered into a map" (dataRun ["\xa1\x01\x02"]) (dataMachine [mapFrame 1 0 none, rootFrame] (itemSource 3 2 item)) [mapFrame 1 0 none, rootFrame]
    , tickCase "DItem: a value delivered into a map" (dataRun ["\xa2\x01\x02\x03\x04"]) (dataMachine [mapFrame 2 0 (some (summaryD (I 1))), rootFrame] (itemSource 4 3 item)) [mapFrame 2 0 (some (summaryD (I 1))), rootFrame]
    , tickCase "DItem: a break closes an indefinite list" (dataRun ["\x9f\x01\xff"]) (dataMachine [listFrame (-1) 1, itemFrame (I 1), rootFrame] (itemSource 4 1 item)) [listFrame (-1) 1, itemFrame (I 1), rootFrame]
    , tickCase "DItem: a constructor tag" (dataRun ["\xd8\x79\x80"]) dataStart [rootFrame]
    , tickCase "DItem: a bignum's head" (dataRun ["\xc2\x41\x01"]) dataStart [rootFrame]
    , tickCase "DItem: invalid CBOR starts a skim" (dataRun ["\xf6"]) dataStart [rootFrame]
    , tickCase "DBytes: a slice" (dataRun ["\x43\x01\x02\x03"]) (dataMachine [rootFrame] (itemSource 3 3 (Constr 1 [emptySink, I 3, false]))) [rootFrame]
    , tickCase "DBytes: the end, delivered" (dataRun ["\x43\x01\x02\x03"]) (dataMachine [rootFrame] (itemSource 6 0 (Constr 1 [sinkOf "\x01\x02\x03", I 0, false]))) [rootFrame]
    , tickCase "DBytes: the next chunk's head" (dataRun ["\x5f\x41\x01\x41\x02\xff"]) (dataMachine [rootFrame] (itemSource 5 3 (Constr 1 [sinkOf "\x01", I 0, true]))) [rootFrame]
    , tickCase "DBignum: a slice" (dataRun ["\xc2\x42\x01\x02"]) (dataMachine [rootFrame] (itemSource 4 2 (Constr 2 [magNew False, I 2, false]))) [rootFrame]
    , tickCase "DBignum: the end, delivered" (dataRun ["\xc2\x42\x01\x02"]) (dataMachine [rootFrame] (itemSource 6 0 (Constr 2 [Constr 0 [false, B "\x01\x02"], I 0, false]))) [rootFrame]
    , tickCase "DFold: an item folded" (dataRun ["\x82\x01\x02"]) (dataMachine [itemFrame (I 2), itemFrame (I 1), rootFrame] (itemSource 5 0 (listFold 2 emptyListSeq))) [itemFrame (I 2), itemFrame (I 1), rootFrame]
    , tickCase "DFold: a pair folded" (dataRun ["\xa1\x01\x02"]) (dataMachine [pairFrame (I 1) (I 2), rootFrame] (itemSource 5 0 (mapFold 1))) [pairFrame (I 1) (I 2), rootFrame]
    , tickCase "DFold: a list closed" (dataRun ["\x9f\xff"]) (dataMachine [rootFrame] (itemSource 4 0 (listFold 0 emptyListSeq))) [rootFrame]
    , tickCase "DFold: a map closed" (dataRun ["\xbf\xff"]) (dataMachine [rootFrame] (itemSource 4 0 (mapFold 0))) [rootFrame]
    , tickCase "DSkim: chunks skimmed to the end" (dataRun ["\xf6", "\x01"]) (dataMachine [rootFrame] (itemSource 1 0 (Constr 4 []))) [rootFrame]
    , tickCase "DSkim: 32 chunks skimmed" (dataRun (replicate 40 "\x01")) (dataMachine [rootFrame] (itemSource 1 0 (Constr 4 []))) [rootFrame]
    , tickCase "DTrail: the end, the constant's value" (dataRun ["\x00", "\x01"]) (dataMachine [] (itemSource 3 0 (Constr 5 [summaryD (I 0)]))) []
    , tickCase "DTrail: 32 chunks stepped over" (dataRun (replicate 40 "\x01")) (dataMachine [] (itemSource 1 0 (Constr 5 [summaryD (I 0)]))) []
    ]
    <> [ waits "an item whose frame is hidden waits" (dataRun ["\x01"]) (dataMachine [rootFrame] (itemSource 1 0 item)) [rootFrame]
       , waits "a fold whose entry is hidden waits" (dataRun ["\x81\x01"]) (dataMachine [itemFrame (I 1), rootFrame] (itemSource 4 0 (listFold 1 emptyListSeq))) [itemFrame (I 1), rootFrame]
       , waits "a break whose frame is hidden waits" (dataRun ["\x9f\xff"]) (dataMachine [listFrame (-1) 0, rootFrame] (itemSource 3 1 item)) [listFrame (-1) 0, rootFrame]
       ]
  where
    item = Constr 0 []
    -- Aiken's `pop` gives None: the segment ends where it began.
    waits name r m frames =
      let seg = Seg m [] (stackRoot frames emptyRoot) 1
          m' = expectControl name (controlOf m) (seg, fst (step prover r seg))
       in stakeCase name Accept (stakeTx r [m'])

listFrame :: Integer -> Integer -> Data
listFrame remaining count = frame 18 [I remaining, I count, I (-1), false]

mapFrame :: Integer -> Integer -> Data -> Data
mapFrame remaining count key = frame 19 [I remaining, I count, key]

itemFrame :: Data -> Data
itemFrame d = frame 11 [summaryD d]

pairFrame :: Data -> Data -> Data
pairFrame k v = frame 16 [summaryD k, summaryD v]

emptySink :: Data
emptySink = Constr 0 [Constr 0 [I 0, I 0, List []], B ""]

sinkOf :: ByteString -> Data
sinkOf b = Constr 0 [Constr 0 [I 0, I 0, List []], B b]

magNew :: Bool -> Data
magNew negative = Constr 0 [bool negative, B ""]

emptyListSeq :: Data
emptyListSeq = Constr 0 [B (blake256 ("MidgardCekDataListNodeV1" <> "\x80")), I 0, I 0, I 0]

emptyPairSeq :: Data
emptyPairSeq = Constr 0 [B (blake256 ("MidgardCekDataPairNodeV1" <> "\x80")), I 0, I 0, I 0]

listFold :: Integer -> Data -> Data
listFold remaining sq = Constr 3 [Constr 0 [false, I remaining, sq], Constr 0 [I (-1), false]]

mapFold :: Integer -> Data
mapFold remaining = Constr 3 [Constr 0 [true, I remaining, emptyPairSeq], Constr 1 []]

{- | The stake-level guards on the Data staker: the honest segment is a slice
of a byte string over no frame; the tick that pops nothing opens a list over
its revealed root frame; the machine of another class is a term.
-}
dataSample :: Sample
dataSample =
  Sample
    { sampleRun = dataRun ["\x43\x01\x02\x03"]
    , honest = let r = dataRun ["\x43\x01\x02\x03"]; seg = Seg (dataMachine [] (itemSource 3 3 (Constr 1 [emptySink, I 3, false]))) [] emptyRoot 1 in (seg, fst (step prover r seg))
    , popless = let r = dataRun ["\x82\x01\x02"]; seg = Seg dataStart [rootFrame] emptyRoot 1 in (r, (seg, fst (step prover r seg)))
    , otherClass = machineAt 0 12 0 0 False [] (ctl 2 [])
    }

-- * Checks dropped on C4

provenCases :: [Case]
provenCases =
  [ stakeCase
      "a list fold popping a pair entry"
      (ProvenRedundant "C4: a fold pops only entries its container pushed (items under a list, pair entries under a map), so Aiken's expect on the frame's constructor never fails on a reachable machine")
      (one (dataRun ["\x81\x01"]) (dataMachine [pairFrame (I 1) (I 2), rootFrame] (itemSource 4 0 (listFold 1 emptyListSeq))) [pairFrame (I 1) (I 2), rootFrame])
  , -- The port reads a pair's two fields and an item has one.
    stakeCase "a map fold popping an item" Reject $
      let m = dataMachine [itemFrame (I 1), rootFrame] (itemSource 5 0 (mapFold 1)) in stakeTx (dataRun ["\xa1\x01\x02"]) [(Seg m [itemFrame (I 1), rootFrame] emptyRoot 1, m)]
  , stakeCase
      "a pair entry whose key root is 31 bytes folded into a map"
      (ProvenRedundant "C4: every summary a reachable machine holds is one a step computed, so its root is a blake2b_256 hash and the expect_hash of prepend_data_pair_summary_v1 never fails")
      (one (dataRun ["\xa1\x01\x02"]) (dataMachine [frame 16 [short, summaryD (I 2)], rootFrame] (itemSource 5 0 (mapFold 1))) [frame 16 [short, summaryD (I 2)], rootFrame])
  , stakeCase
      "a list closed over a sequence whose root is 31 bytes"
      (ProvenRedundant "C4: a fold's sequence is one the steps built from the empty one, so its root is a blake2b_256 hash and the expect_hash of list_data_summary_v1 never fails")
      (one (dataRun ["\x9f\xff"]) (dataMachine [rootFrame] (itemSource 4 0 (listFold 0 (Constr 0 [B (bs 31 1), I 0, I 0, I 0])))) [rootFrame])
  , -- Aiken's list prepend (`bulk.prepend_v1`) checks nothing either.
    stakeCase
      "an item whose summary root is 31 bytes folded into a list"
      Accept
      (one (dataRun ["\x81\x01"]) (dataMachine [frame 11 [short], rootFrame] (itemSource 4 0 (listFold 1 emptyListSeq))) [frame 11 [short], rootFrame])
  , -- The Aiken staker reads its redeemer as untyped Data too, so both
    -- builds read the frame by position.
    stakeCase
      "a list frame with a fifth field"
      Accept
      (one (dataRun ["\x82\x01\x02"]) (dataMachine [extra (listFrame 2 0), rootFrame] (itemSource 3 2 (Constr 0 []))) [extra (listFrame 2 0), rootFrame])
  , stakeCase
      "a byte string whose indefinite flag is not a Bool"
      Accept
      (one (dataRun ["\x41\x01"]) (dataMachine [rootFrame] (itemSource 4 0 (Constr 1 [sinkOf "\x01", I 0, Constr 7 []]))) [rootFrame])
  , stakeCase
      "a byte string whose sink frontier is not well formed"
      (ProvenRedundant "C4: a sink starts empty and grows only by its own appends, so Aiken's frontier_is_well_formed never fails there")
      (one (dataRun ["\x41\x01"]) (dataMachine [rootFrame] (itemSource 4 0 (Constr 1 [Constr 0 [Constr 0 [I 0, I 5, List []], B "\x01"], I 0, false]))) [rootFrame])
  , -- `deliver` fails on a frame of another class, in both builds.
    stakeCase "a finished item under a frame of another class" Reject $
      let fs = [frame 10 [Constr 0 [], false, I 0, I 0], rootFrame]
          m = dataMachine fs (itemSource 1 0 (Constr 0 []))
       in stakeTx (dataRun ["\x01"]) [(Seg m fs emptyRoot 1, m)]
  ]
  where
    one r m frames = let seg = Seg m frames emptyRoot 1 in stakeTx r [(seg, fst (step prover r seg))]
    short = Constr 0 [B (bs 31 1), I 1, I 5]
    extra = \case
      Constr i fs -> Constr i (fs <> [I 9])
      d -> d

-- * Vectors of @onchain/aiken/lib/midgard/script-decode-v1.test.ak@

transcribedCases :: [Case]
transcribedCases =
  [canonical ("canonical items: " <> show k) 3 d | (k, d) <- zip [0 :: Int ..] canonicalItems]
    <> [value ("non-canonical: " <> show (hexOf cbor)) 1 cbor d | (cbor, d) <- nonCanonical]
    <> [invalid ("refusals: " <> show (hexOf cbor)) cbor | cbor <- refusals]
    <> [canonical ("constant root agreement: " <> show k) 8 d | (k, d) <- zip [0 :: Int ..] agreement]
    <> [canonical "past the bound: a map of 400 entries" 60 (Map [(I i, B (BS.replicate 20 (fromInteger (i `mod` 256)))) | i <- [1 .. 400]])]
    <> [value ("byte string spellings, " <> show n <> ": " <> how) (if n > 1000 then 30 else 3) spelled (B b) | n <- leafLengths, let b = pattern' n 13, (how, spelled) <- spellings b]
    <> [ stakeCase ("program: " <> name) Accept (stakeTx r (ending name wanted (replayProgram r)))
       | (name, flat, wanted) <- programs
       , let r = runOf flat
       ]
  where
    hexOf = BS.unpack
    canonicalItems =
      [ I 1
      , I (-1000)
      , I (2 ^ (64 :: Int))
      , I (-(2 ^ (300 :: Int)))
      , B ""
      , B (BS.replicate 64 7)
      , B (BS.replicate 300 9)
      , List []
      , Map []
      , Map [(I 1, B ""), (I 1, List [])]
      , Constr 0 []
      , Constr 6 [I 1]
      , Constr 7 [I 1, B "\xab"]
      , Constr 127 []
      , Constr 128 []
      , Constr (2 ^ (64 :: Int) - 1) [List [I 2]]
      , List [Constr 1 [Map [(B "\xaa", Constr 0 [])]], List [List [I 3]]]
      ]
    nonCanonical =
      [ ("\x18\x01", I 1)
      , ("\x1b\x00\x00\x00\x00\x00\x00\x00\x01", I 1)
      , ("\xc2\x41\x01", I 1)
      , ("\xc2\x40", I 0)
      , ("\xc3\x40", I (-1))
      , ("\xc2\x5f\x41\x01\xff", I 1)
      , ("\xc2\x5f\x40\x41\x00\x41\x01\xff", I 1)
      , ("\x9f\x01\xff", List [I 1])
      , ("\x9f\xff", List [])
      , ("\xbf\x01\x02\xff", Map [(I 1, I 2)])
      , ("\x5f\x41\x01\x41\x02\xff", B "\x01\x02")
      , ("\x5f\xff", B "")
      , ("\xd8\x66\x82\x00\x80", Constr 0 [])
      , ("\xd8\x66\x9f\x00\x80\xff", Constr 0 [])
      , ("\xd8\x66\x9f\x00\x9f\x01\xff\xff", Constr 0 [I 1])
      , ("\xd8\x66\x82\x18\xc8\x80", Constr 200 [])
      , ("\xd8\x79\x9f\x01\xff", Constr 0 [I 1])
      , ("\xd9\x05\x00\x80", Constr 7 [])
      , ("\x59\x00\x01\xab", B "\xab")
      ]
    refusals =
      [ ""
      , "\x61\x61"
      , "\xff"
      , "\xf6"
      , "\x1c"
      , "\x1f"
      , "\x3f"
      , "\xd8\x7a\x9f"
      , "\xd8\x02\x41\x01"
      , "\xc2\x01"
      , "\xc2\xd8\x79\x80"
      , "\xdf"
      , "\xd8\x66\x83\x00\x80\x00"
      , "\xd8\x66\x9f\x00\x80\x01"
      , "\xd8\x66\x82\x01\x40"
      , "\xd8\x66\x82\x20\x80"
      , "\xd8\x66\x82\x00\xa0"
      , "\xd8\x78\x01"
      , "\xd8\x7f\x01"
      , "\xd9\x05\x79\x80"
      , "\xbf\x01\xff"
      , "\x82\x01\xff"
      , "\xa1\x01"
      , "\x5f\x01\xff"
      , "\x5f\x5f\x41\x01\xff\xff"
      , "\x58\x41" <> BS.replicate 65 0
      , "\xc2\x58\x41" <> BS.replicate 65 1
      , "\x83\x01"
      , "\xd8\x02\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00"
      , "\xd8\x03\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00"
      , "\xd8\x66\x82\xc2\x41\x01\x80"
      , "\x41"
      , "\x81\x41"
      ]
    agreement =
      [ I 0
      , I (-1000)
      , I (2 ^ (64 :: Int))
      , I (-(2 ^ (300 :: Int)))
      , I (2 ^ (512 :: Int) - 1)
      , B ""
      , B (BS.replicate 64 7)
      , B (BS.replicate 1000 9)
      , List []
      , List (I <$> [1 .. 300])
      , Map []
      , Map [(I i, B "\xaa") | i <- [1 .. 40]]
      , Constr 0 []
      , Constr 6 [I 1]
      , Constr 7 [I 1, B "\xab"]
      , Constr 127 []
      , Constr 128 []
      , Constr 200 [Map []]
      , Constr (2 ^ (64 :: Int) - 1) [List []]
      , foldl (\inner i -> Constr i [inner, List [I i]]) (I 0) [1 .. 20]
      ]
    leafLengths = [0, 1, 23, 24, 64, 65, 255, 256, 4095, 4096, 8900]
    spellings b =
      [("canonical", serialise (B b))]
        <> [("a two-byte length", "\x59" <> BS.pack [fromIntegral (BS.length b `div` 256), fromIntegral (BS.length b `mod` 256)] <> b) | BS.length b <= 64]
        <> [("uneven chunks", chunksOf (BS.take 10 b : piecesOf 64 (BS.drop 10 b)))]
    -- Whole programs of `script_decode_data_constant_is_its_first_item` and
    -- `cardano_accepted`: walked through the term, value and bytes classes to
    -- the constant, then through it.
    programs =
      [ ("a constant 00 followed by 00", hexBytes "0101004c01020000000001", valueReturn (I 0))
      , ("a constant 00 followed by ff", hexBytes "0101004c010200ff0001", valueReturn (I 0))
      , ("Data bytes split into chunks of 1 and 2", hexBytes "0101003766980102c24101010001", valueReturn (I 1))
      , ("Data bytes split into chunks of 1, 1 and 1", hexBytes "0101003766980101c2014101010001", valueReturn (I 1))
      , ("a Data filler with an extra zero byte", hexBytes "010100376698000103c241010001", valueReturn (I 1))
      , ("a final pad of 0001", hexBytes "0101003766980103c24101000001", valueReturn (I 1))
      ]

hexBytes :: String -> ByteString
hexBytes = BS.pack . go
  where
    go (a : b : rest) = fromIntegral (digit a * 16 + digit b) : go rest
    go _ = []
    digit c
      | c >= '0' && c <= '9' = fromEnum c - fromEnum '0'
      | otherwise = fromEnum c - fromEnum 'a' + 10

-- * Golden rows of @script-decode-v1-golden.test.ak@

{- | Every row replays exactly the Walks pinned here: a Data tick that
diverged from Aiken would stop the replay earlier (or, inside a Walk of the
ported classes alone, fail it), and the case with it. Row 23 is
"Validators.ScriptDecode.ListGolden"'s, which keeps its first 40 Walks.
-}
goldenCases :: [Case]
goldenCases =
  -- The name holds the pinned count only: the replay, and its failure, belong to the case.
  [ stakeCase ("golden " <> g.label <> ": " <> show want <> " Walks") Accept (stakeTx r (pinned g want (replayGolden g r)))
  | g <- G.goldenRows
  , let r = runOfScript g.language g.script
        want = maybe (error ("golden " <> g.label <> ": no pinned count")) id (lookup (take 6 g.label) reached)
  ]
  where
    pinned g want (segs, n)
      | want == n && not (null segs) = segs
      | otherwise = error ("golden " <> g.label <> ": " <> show n <> " Walks replayed, " <> show want <> " pinned")
    reached =
      [ ("row_03", 101)
      , ("row_05", 8)
      , ("row_06", 8)
      , ("row_23", 40)
      , ("row_24", 17)
      , ("row_25", 250)
      , ("row_26", 155)
      , ("row_27", 250)
      , ("row_28", 144)
      , ("row_29", 250)
      , ("row_30", 250)
      , ("row_31", 192)
      , ("row_32", 64)
      , ("row_33", 33)
      , ("row_34", 11)
      , ("row_37", 9)
      , ("row_38", 3)
      , ("row_86", 9)
      ]

-- * The cost of a tick

{- | A whole constant in one segment, and one segment with no fuel: the
difference over the ticks is the cost of a tick without a segment's own
(the reveal is the root frame alone, and the constant leaves no frame).
-}
marginalCases :: [Case]
marginalCases = concatMap one constants
  where
    -- The tick counts are those a walk a tick a segment takes.
    one (name, cbor) =
      let r = dataRun (splitAt255 cbor)
          seg = Seg dataStart [rootFrame] emptyRoot 1_000_000
       in [stakeCase ("one segment: " <> name) Accept (stakeTx r [(seg, fst (step prover r seg))])]
          -- The fixed cost of a segment, to subtract.
          <> [stakeCase "one segment, no fuel: every form" Accept (stakeTx r [(seg {fuel = 0}, dataStart)]) | name == "every form, 50 ticks"]
    constants =
      [ ("300 small integers, 603 ticks", serialise (List (I <$> [1 .. 300])))
      , ("100 integers of 5 bytes, 203 ticks", serialise (List (I <$> [2 ^ (32 :: Int) .. 2 ^ (32 :: Int) + 99])))
      , ("a map of 100 entries, 502 ticks", serialise (Map [(I k, B "\xaa") | k <- [1 .. 100]]))
      , ("100 constructors of 2 fields, 903 ticks", serialise (List [Constr k [I k, B ""] | k <- [0 .. 99]]))
      , ("bytes of 4,096, 145 ticks", serialise (B (pattern' 4096 3)))
      , ("a bignum of 520 bytes, 22 ticks", serialise (I (2 ^ (8 * 520 - 1 :: Int) + 7)))
      , ("lists nested 100 deep, 401 ticks", serialise (iterate (List . pure) (I 0) !! 100))
      , ("every form, 50 ticks", everyForm)
      ]

-- * The same Walk through the coordinator

walkRun :: Run
walkRun = dataRun (splitAt255 everyForm)

walkSegs :: [(Seg, Data)]
walkSegs = walkData walkRun 4 dataStart [rootFrame]

coordinatorCases :: [Case]
coordinatorCases =
  [ Case "walk: the Data staker's whole walk of a nested constant" [List (B <$> stakerHashes)] (fst (coordinatorWalk walkRun walkSegs)) Accept
  ]

-- * The class compiled in

-- | The script holds the Data-node domain and no domain of the term class.
classCheck :: TestTree
classCheck = testCase "only the Data class is compiled in" $ do
  let b = SBS.fromShort (serialiseScript (compiled scriptDecodeData))
  assertBool "the data-node domain is missing" ("MidgardCekDataNodeV1" `BS.isInfixOf` b)
  assertBool "a term-node domain is present" (not ("MidgardCekTermNodeV1" `BS.isInfixOf` b))
  assertBool "a sequence-node domain is present" (not ("MidgardCekSequenceNodeV1" `BS.isInfixOf` b))

-- | 'psummaryOf' of a map of @n@ entries against the model, evaluated directly.
mapHeader :: Integer -> IO ()
mapHeader n = do
  let entries = [(I k, I 0) | k <- [1 .. n]]
      port = compiled (plam $ \sq -> psummaryOf # (-2) # sq)
  case evalScript' (ExBudget (ExCPU 1_000_000_000) (ExMemory 1_000_000_000)) (applyArguments port [mapSequence entries]) of
    (Right (Script (UPLC.Program _ _ (UPLC.Constant _ (PLC.Some (PLC.ValueOf PLC.DefaultUniData d))))), _, _) ->
      assertBool ("the summary differs: " <> show d) (d == summaryD (Map entries))
    (other, _, _) -> assertBool ("the port failed: " <> either show (const "") other) False
