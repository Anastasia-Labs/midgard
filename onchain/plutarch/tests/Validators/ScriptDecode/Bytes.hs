module Validators.ScriptDecode.Bytes (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.ScriptDecode.BytesStep (pbytesTick)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Validators.ScriptDecode.StakeFixtures

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script_decode_bytes_v1"
    [ differentialPort ledger "script_decode_v1.script_decode_bytes_v1.withdraw" withdrawCases
    , differentialPort ledger "script_decode_v1.script_decode_bytes_v1.else" purposeCases
    ]

prover :: Stepper
prover = stepper pbytesTick

-- * Flat byte strings

-- | Flat chunks of a byte string: each a length byte and its bytes, then a zero byte.
chunks :: [ByteString] -> ByteString
chunks cs = BS.concat [BS.cons (fromIntegral (BS.length c)) c | c <- cs] <> BS.singleton 0

-- | A run whose Flat bytes are a filler byte @00000001@, the chunks and a final pad.
stringRun :: [ByteString] -> Run
stringRun cs = runOf (BS.singleton 0x01 <> chunks cs <> BS.singleton 0x01)

-- | Purposes, @BytesPurpose@.
plain, string, currency, token, dataP :: Data
plain = Constr 0 []
string = Constr 1 []
currency = Constr 2 []
token = Constr 3 []
dataP = Constr 4 []

filler :: Data -> Data
filler purpose = ctl 13 [purpose]

emptySink :: Data
emptySink = Constr 0 [Constr 0 [I 0, I 0, List []], B ""]

blob :: Data -> Data
blob purpose = ctl 14 [purpose, Constr 0 [emptySink, I 0]]

-- | A machine at bit @cursor@ of the Flat bytes over the given frames.
at :: Integer -> [Data] -> Data -> Data
at cursor = machineAt cursor 12 0 0 False

-- | A segment of up to @fuel@ ticks from a machine whose stack is @frames@, all revealed.
ticks :: Integer -> Run -> Data -> [Data] -> (Seg, Data)
ticks fuel run m frames = let seg = Seg m frames emptyRoot fuel in (seg, fst (step prover run seg))

assetOuter :: Data -> Data
assetOuter previous = frame 14 [I 1, previous, false, I 0]

assetInner :: Data -> Data
assetInner previous = frame 15 [B (bs 28 0x0c), I 2, previous, false]

-- | A byte string of the given chunks walked from its filler to its end.
string1 :: String -> Data -> [ByteString] -> Integer -> Case
string1 name purpose cs fuel =
  let r = stringRun cs in stakeCase name Accept (stakeTx r [ticks fuel r (at 0 [] (filler purpose)) []])

-- | A Value key walked from its filler, the asset frame above it revealed.
key1 :: String -> Data -> Data -> [ByteString] -> Case
key1 name purpose above cs =
  let r = stringRun cs in stakeCase name Accept (stakeTx r [ticks 10 r (at 0 [above] (filler purpose)) [above]])

craftedCases :: [Case]
craftedCases =
  [ one "CFiller: a plain byte string" (stringRun ["abc"]) (at 3 [] (filler plain)) []
  , one "CFiller: a string" (stringRun ["abc"]) (at 0 [] (filler string)) []
  , one "CFiller: a currency" (stringRun ["abc"]) (at 0 [] (filler currency)) []
  , one "CFiller: a token" (stringRun ["abc"]) (at 0 [] (filler token)) []
  , one "CFiller: a Data constant" (stringRun ["abc"]) (at 0 [] (filler dataP)) []
  , one "CFiller: a filler of a whole byte" (runOf (BS.pack [0x00, 0x01, 0x00, 0x01])) (at 8 [] (filler plain)) []
  , one "CFiller: a filler over two zero bytes" (runOf (BS.pack [0x00, 0x00, 0x01, 0x00, 0x01])) (at 0 [] (filler plain)) []
  , one "CFiller: a set bit before the cursor is passed over" (runOf (BS.pack [0x81, 0x00, 0x01])) (at 1 [] (filler plain)) []
  , one "CFiller: the set bit in the next byte" (runOf (BS.pack [0x80, 0x01, 0x00, 0x01])) (at 1 [] (filler plain)) []
  , one "CFiller: a pad ending inside a byte is refused" (runOf (BS.pack [0x20, 0x00, 0x01])) (at 0 [] (filler plain)) []
  , one "CFiller: no set bit is refused" (runOf (BS.pack [0x00, 0x00])) (at 0 [] (filler plain)) []
  , one "CBytes: a chunk into the sink" (stringRun ["hello"]) (at 8 [] (blob plain)) []
  , one "CBytes: the end of a plain byte string" (stringRun []) (at 8 [] (blob plain)) []
  , one "CBytes: a chunk past the Flat bytes is refused" (runOf (BS.pack [0x01, 0x09, 0x41, 0x42])) (at 8 [] (blob plain)) []
  , one "CBytes: a length byte past the Flat bytes is refused" (runOf (BS.pack [0x01])) (at 8 [] (blob plain)) []
  , string1 "CBytes: an ASCII string" string ["plain ascii"] 3
  , string1 "CBytes: a string with two- and four-byte characters" string ["\xc3\xa9", "\xf0\x9f\x98\x80"] 4
  , string1 "CBytes: a character split across chunks" string ["a\xe2\x82", "\xac"] 4
  , string1 "CBytes: an invalid UTF-8 string is refused" string ["ok\xff"] 3
  , string1 "CBytes: an overlong encoding is refused" string ["\xc0\xaf"] 3
  , string1 "CBytes: a string ending inside a character is refused" string ["\xe2\x82"] 3
  , string1 "CBytes: a surrogate is refused" string ["\xed\xa0\x80"] 3
  , string1 "CBytes: invalid bytes in a plain byte string are kept" plain ["\xff\xfe"] 3
  , string1 "CBytes: a byte string of 4,335 bytes flushes a chunk" plain (replicate 17 (bs 255 0x61)) 20
  , string1 "CBytes: a string of 4,335 bytes" string (replicate 17 (bs 255 0x62)) 20
  , string1 "CBytes: a byte string of 8,415 bytes folds two peaks" plain (replicate 33 (bs 255 0x63)) 40
  , string1 "CBytes: exactly 4,095 bytes: the root of the peaks as they are" plain (replicate 16 (bs 255 0x64) <> [bs 15 0x64]) 20
  , string1 "CBytes: 49 chunks of 255 bytes" plain (replicate 49 (bs 255 0x65)) 55
  , string1 "CBytes: six full blob chunks and one byte: three peaks" plain (replicate 96 (bs 255 0x66) <> [bs 91 0x66]) 100
  , key1 "CBytes: a currency after none" currency (assetOuter none) [bs 28 0x11]
  , key1 "CBytes: a currency after a smaller one" currency (assetOuter (some (B (bs 28 0x01)))) [bs 28 0x11]
  , key1 "CBytes: a currency not after the previous is marked" currency (assetOuter (some (B (bs 28 0x22)))) [bs 28 0x11]
  , key1 "CBytes: a token after none" token (assetInner none) ["tok"]
  , key1 "CBytes: an empty token" token (assetInner none) []
  , key1 "CBytes: a token equal to the previous is marked" token (assetInner (some (B "tok"))) ["to", "k"]
  , key1 "CBytes: a key of 33 bytes is refused" token (assetInner none) [bs 20 1, bs 13 2]
  , key1 "CBytes: a key of 40 bytes is refused" currency (assetOuter none) [bs 30 1, bs 10 2]
  , let r = stringRun ["tok"]
        m = at 40 [assetInner none] (ctl 14 [token, Constr 1 [B "tok", I 3]])
        seg = Seg m [] (stackRoot [assetInner none] emptyRoot) 1
     in stakeCase "CBytes: a key whose frame is hidden waits" Accept (stakeTx r [(seg, fst (step prover r seg))])
  , -- The refusal does not hold the sink, so a well-formed one gives the
    -- machine a reader that skipped the sink would reach.
    let r = stringRun []
        m = at 8 [] (ctl 14 [string, Constr 0 [I 0, I 5]])
        refusedM = snd (ticks 1 r (at 8 [] (ctl 14 [string, Constr 0 [emptySink, I 5]])) [])
     in stakeCase "CBytes: a string refused mid-character still reads its sink" Reject (stakeTx r [(Seg m [] emptyRoot 1, refusedM)])
  ]
  where
    one name run m frames = stakeCase name Accept (stakeTx run [ticks 1 run m frames])

-- * The withdrawal's own checks

{- | The stake-level guards on the bytes staker: the honest segment is a filler,
a chunk and the end of "abc"; the tick that pops nothing is a token's filler
over its revealed asset frame; the machine of another class is a term.
-}
bytesSample :: Sample
bytesSample =
  Sample
    { sampleRun = stringRun ["abc"]
    , honest = ticks 3 (stringRun ["abc"]) (at 0 [] (filler plain)) []
    , popless = let r = stringRun ["tok"] in (r, ticks 1 r (at 0 [assetInner none] (filler token)) [assetInner none])
    , otherClass = at 0 [] (ctl 2 [])
    }

extraCases :: [Case]
extraCases =
  [ stakeCase "two segments, filler then chunks" Accept $
      let r = stringRun ["abc"]
          s1 = ticks 1 r (at 0 [] (filler plain)) []
       in stakeTx r [s1, ticks 5 r (snd s1) []]
  , stakeCase
      "a sink whose frontier is not well formed"
      (ProvenRedundant "C4: every machine a staker steps in a Walk is reachable; its sinks start empty and grow only by their own appends, so Aiken's frontier_is_well_formed never fails there")
      ( let r = stringRun []
            m = at 8 [] (ctl 14 [plain, Constr 0 [Constr 0 [Constr 0 [I 0, I 5, List []], B "abc"], I 0]])
         in stakeTx r [ticks 1 r m []]
      )
  ]

withdrawCases :: [Case]
withdrawCases = craftedCases <> guardCases prover bytesSample <> extraCases
