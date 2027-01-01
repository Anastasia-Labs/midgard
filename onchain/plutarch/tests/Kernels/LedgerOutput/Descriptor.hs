{- | @assemble@ against @midgard/ledger_output_descriptor_v1@, and the two
encoders of @fraud_proofs/native_tx/components@ it calls, through their probes.

The port is @assemble@ for an output whose value is empty, so every probe case
holds such an output. Fixed expectations are the pinned descriptors of
@ledger-output-descriptor-v1.test.ak@ whose output has an empty value (six of
the seven): each output is read by a strict reader of Midgard's wire written
here, and assembling it with the pinned descriptor's own summaries must give
that descriptor. The model assembles all seven.
-}
module Kernels.LedgerOutput.Descriptor (tests) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromJust)
import Kernels.Cbor.Batch (probes)
import Kernels.Cbor.Model (headAt)
import Kernels.LedgerOutput.Commitment (drawnSummary)
import Kernels.LedgerOutput.Goldens (outputDescriptors)
import Kernels.LedgerOutput.Model
import Kernels.LedgerOutput.Support
import Midgard.Lib.Data (pat, pconstrFields)
import Midgard.Lib.LedgerOutput.Descriptor
import Midgard.Lib.ScriptProof (planguageTag)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Probe (ProbeCase (..), Want (..))

-- A reader of the wire ------------------------------------------------------------

{- | An output from Midgard's wire, read strictly: a map of two to four
entries under keys 0 to 3 in order, shortest heads throughout.
-}
parseOutput :: ByteString -> Maybe Output
parseOutput b = do
  (o0, n) <- headAt b 0 5
  o1 <- byte o0 0
  (o2, addressBytes) <- str o1
  a <- decodeAddr addressBytes
  o3 <- byte o2 1 >>= (`byte` 0x82)
  (o4, coin) <- headAt b o3 0
  (o5, policyCount) <- headAt b o4 5
  (o6, assets) <- policies o5 policyCount
  (o7, datum) <- case byte o6 2 of
    Just o -> (\(o', d) -> (o', Just d)) <$> str o
    Nothing -> Just (o6, Nothing)
  (o8, script) <- case byte o7 3 of
    Just o -> do
      (o', tag) <- byte o 0x82 >>= \x -> headAt b x 0
      language <- lookup tag [(0, 0), (3, 1), (128, 2)]
      (o'', scriptBytes) <- str o'
      Just (o'', Just (language, scriptBytes))
    Nothing -> Just (o7, Nothing)
  guard (o8 == toInteger (BS.length b) && n == 2 + toInteger (length datum) + toInteger (length script))
  Just (Output a coin assets datum script)
  where
    byte o x = (o + 1) <$ guard (0 <= o && o < toInteger (BS.length b) && BS.index b (fromInteger o) == x)
    str o = do
      (start, n) <- headAt b o 2
      guard (start + n <= toInteger (BS.length b))
      Just (start + n, BS.take (fromInteger n) (BS.drop (fromInteger start) b))
    policies o 0 = Just (o, [])
    policies o k = do
      (o1, p) <- str o
      (o2, nameCount) <- headAt b o1 5
      (o3, mine) <- names p o2 nameCount
      (o4, rest) <- policies o3 (k - 1 :: Integer)
      Just (o4, mine <> rest)
    names _ o 0 = Just (o, [])
    names p o k = do
      (o1, name) <- str o
      (o2, q) <- headAt b o1 0
      (o3, rest) <- names p o2 (k - 1 :: Integer)
      Just (o3, (p <> name, q) : rest)

-- Cases ---------------------------------------------------------------------------

assembleCase :: String -> Integer -> Output -> ByteString -> (Summary, Summary, Summary) -> ProbeCase
assembleCase l index out cbor (s1, s2, s3) =
  ProbeCase l [I index, outputD out, B cbor, summaryD s1, summaryD s2, summaryD s3] (expecting (optionData . fmap descD) (assembleM index out cbor s1 s2 s3))

-- | The pinned vectors: the output read from its bytes, the descriptor read from its own.
pinned :: [(String, Output, ByteString, Desc)]
pinned = [(name, fromJust (parseOutput (hx cbor)), hx cbor, fromJust (decodeDesc (hx descriptor))) | (name, cbor, descriptor) <- outputDescriptors]

pinnedCases :: [ProbeCase]
pinnedCases =
  [ ProbeCase ("cost: " <> name) [I (dIndex d), outputD out, B cbor, summaryD (dS1 d), summaryD (dS2 d), summaryD (dS3 d)] (Returns (optionData (Just (descD d))))
  | (name, out, cbor, d) <- pinned
  , emptyValued out
  ]

emptyValued :: Output -> Bool
emptyValued out = oCoin out == 0 && null (oAssets out)

hash28 :: ByteString
hash28 = BS.replicate 28 0xaa

plain :: Output
plain = Output (Addr False 0 (False, hash28) Nothing) 0 [] Nothing Nothing

plainCbor :: ByteString
plainCbor = encodeOutput plain

summaries :: (Summary, Summary, Summary)
summaries = (Summary (BS.replicate 32 1) 10 20, Summary (BS.replicate 32 2) 30 40, Summary (BS.replicate 32 3) 50 60)

script :: Integer -> Int -> Maybe (Integer, ByteString)
script language n = Just (language, BS.replicate n 0x6b)

boundCases :: [ProbeCase]
boundCases =
  [on ("index " <> show i) i plain | i <- [-1, 0, 23, 24, 65_535, 65_536]]
    <> [on ("network " <> show n) 0 plain {oAddress = (oAddress plain) {aNetwork = n}} | n <- [-1, 0, 7, 8]]
    <> [on ("a payment hash of " <> show n <> " bytes") 0 plain {oAddress = (oAddress plain) {aPayment = (s, BS.replicate n 1)}} | n <- [27, 28, 29], s <- [False, True]]
    <> [on ("a stake hash of " <> show n <> " bytes") 0 plain {oAddress = (oAddress plain) {aStake = Just (s, BS.replicate n 1)}} | n <- [27, 28, 29], s <- [False, True]]
    <> [ on "index -1 and network 8" (-1) plain {oAddress = (oAddress plain) {aNetwork = 8}}
       , on "index 65,536 and a payment hash of 27 bytes" 65_536 plain {oAddress = (oAddress plain) {aPayment = (False, BS.replicate 27 1)}}
       ]
    <> [ on ("a " <> name <> " script whose item is " <> show (n + 5) <> " bytes") 0 plain {oScript = script language n}
       | (language, name) <- [(0, "native"), (1, "Plutus"), (2, "Midgard")]
       , n <- [16_379, 16_380]
       ]
    <> [on ("a script of " <> show n <> " bytes") 0 plain {oScript = script 1 n} | n <- [0, 23, 24, 255, 256]]
    <> [assembleCase ("the " <> which <> " summary with " <> l) 0 plain plainCbor ss | (which, l, ss) <- badSummaries]
    <> [ assembleCase "cost: no asset, an output of 3,413 bytes" 0 plain (BS.replicate 3_413 0xab) summaries
       , assembleCase "cost: an output of 16,384 bytes with a native script of 16,384" 9 plain {oScript = script 0 16_379} (BS.replicate 16_384 0xab) summaries
       , assembleCase "an output of no bytes" 0 plain "" summaries
       ]
  where
    on l i out = assembleCase l i out plainCbor summaries
    (g1, g2, g3) = summaries
    badSummaries =
      [ (which, l, place bad)
      | (l, f) <- [("a root of 31 bytes", \s -> s {sRoot = BS.replicate 31 1}), ("length -1", \s -> s {sLength = -1}), ("memory 2^64", \s -> s {sMemory = 18_446_744_073_709_551_616})]
      , (which, bad, place) <- [("first", f g1, (,g2,g3)), ("second", f g2, (g1,,g3)), ("third", f g3, (g1,g2,))]
      ]

-- | Outputs drawn deterministically, each with an index and summaries.
drawn :: Gen (Integer, Output, (Summary, Summary, Summary))
drawn = do
  index <- pick [0, 1, 255, 256, 65_535]
  protected <- pick [False, True]
  network <- below 8
  payment <- (,) <$> pick [False, True] <*> bytesOf 28
  stake <- pick [False, True] >>= \present -> if present then Just <$> ((,) <$> pick [False, True] <*> bytesOf 28) else pure Nothing
  datum <- pick [False, True] >>= \present -> if present then Just <$> (below 100 >>= bytesOf . fromInteger) else pure Nothing
  reference <- pick [False, True] >>= \present -> if present then Just <$> ((,) <$> below 3 <*> (below 300 >>= bytesOf . fromInteger)) else pure Nothing
  s1 <- drawnSummary
  s2 <- drawnSummary
  s3 <- drawnSummary
  pure (index, Output (Addr protected network payment stake) 0 [] datum reference, (s1, s2, s3))
sweep :: [ProbeCase]
sweep =
  concat
    [ assembleCase (name "") index out cbor ss
        : [ assembleCase (name (", " <> l)) i changed cbor (if l == "a first summary root cut" then cutFirst ss else ss)
          | seed <= 40
          , (l, i, changed) <-
              [ ("index 65,536", 65_536, out)
              , ("network 8", index, out {oAddress = (oAddress out) {aNetwork = 8}})
              , ("a payment hash cut", index, out {oAddress = (oAddress out) {aPayment = BS.take 27 <$> aPayment (oAddress out)}})
              , ("index -1", -1, out)
              , ("a stake hash cut, if any", index, out {oAddress = (oAddress out) {aStake = fmap (BS.take 27) <$> aStake (oAddress out)}})
              , ("a first summary root cut", index, out)
              ]
          ]
    | seed <- [1 .. 160]
    , let (index, out, ss) = runGen seed drawn
          cbor = encodeOutput out
          name what = "output " <> show seed <> what
    ]

cutFirst :: (Summary, Summary, Summary) -> (Summary, Summary, Summary)
cutFirst (s1, s2, s3) = (s1 {sRoot = BS.take 31 (sRoot s1)}, s2, s3)

addressCases :: [ProbeCase]
addressCases =
  [ ProbeCase (show a) [addrD a] (expecting B (encodeAddr a))
  | protected <- [False, True]
  , network <- [-1, 0, 1, 7, 8]
  , payment <- [(s, BS.replicate n 0x11) | s <- [False, True], n <- [28, 27, 29, 0]]
  , stake <- Nothing : [Just (s, BS.replicate n 0x22) | s <- [False, True], n <- [28, 27, 29]]
  , let a = Addr protected network payment stake
  ]

{- | The machine's @appendByteString@ refuses an argument over 65,536 bytes
("ByteString overflow"). The encoder appends the script's bytes under their
head to the two or three bytes before them, so it fails, in both builds, from
script bytes of 65,534: the four-byte length head is never written. Between
65,531 and 65,533 it gives an item the probe's own comparison cannot take
(@equalsByteString@ has the same bound), so those lengths are not cases.
-}
scriptCases :: [ProbeCase]
scriptCases =
  [ ProbeCase (name <> ", " <> show n <> " bytes") [Constr 0 [Constr language [], B bytes]] (if BS.length (bytesC bytes) <= 65_536 then Returns (B ("\x82" <> intC tag <> bytesC bytes)) else Fails)
  | (language, tag, name) <- [(0, 0, "native"), (1, 3, "Plutus"), (2, 128, "Midgard")]
  , n <- [0, 23, 24, 255, 256, 65_530, 65_534, 65_536, 65_537]
  , let bytes = BS.replicate n 0x6b
  ]

-- The ports -----------------------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "ledger_output_descriptor_v1"
    [ testCase "the model writes each pinned output and assembles its pinned descriptor" $
        mapM_
          ( \(name, out, cbor, d) -> do
              (name, encodeOutput out) @?= (name, cbor)
              (name, assembleM (dIndex d) out cbor (dS1 d) (dS2 d) (dS3 d)) @?= (name, Just (Just d))
          )
          pinned
    , probes
        "ledger_output_descriptor_v1.assemble.mint"
        ( plam $ \a ->
            plet (pconstrFields (pat 1 a)) $ \out ->
              maybeD commitmentD (passemble # int 0 a # pat 0 out # pat 3 out # str 2 a # pat 3 a # pat 4 a # pat 5 a)
        )
        [("the pinned descriptors", pinnedCases), ("each bound", boundCases), ("drawn outputs and changes to them", sweep)]
    , probes "native_tx_components_encode.encode_midgard_address.mint" (plam $ \a -> bytesD (pencodeMidgardAddress # pat 0 a)) [("every header and hash length", addressCases)]
    , probes
        "native_tx_components_encode.encode_midgard_versioned_script.mint"
        (plam $ \a -> plet (pconstrFields (pat 0 a)) $ \fs -> bytesD (pencodeMidgardVersionedScript # planguageTag (pat 0 fs) # str 1 fs))
        [("each language and head width", scriptCases)]
    ]
