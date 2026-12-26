{- | The value fold against @midgard/ledger_output_value_v1@, through its probes.

Fixed expectations are the cross-language controls of
@ledger-output-value-v1.test.ak@ and @ledger-output-value.max-cardano.test.ak@
(the 5,000-byte value of 1,592 assets); every other one is the model's.
-}
module Kernels.LedgerOutput.Value (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (isPrefixOf, nub, sort)
import Data.Maybe (fromJust)
import Kernels.Cbor.Batch (Family, probes)
import Kernels.Cbor.Model (decode)
import Kernels.LedgerOutput.Model
import Kernels.LedgerOutput.Support hiding (controlD)
import Kernels.LedgerOutput.Support qualified as Port
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrFields, (#||))
import Midgard.Lib.LedgerOutput.Value
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Prelude hiding ((#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Probe (ProbeCase (..), Want (..))

-- Goldens -------------------------------------------------------------------------

-- | @terminal_control@ of @ledger-output-value-v1.test.ak@: three assets and 8 Ada, folded.
terminalControl :: ByteString
terminalControl = hx "8701020040845820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba2000000845820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba2000000d8799f835820df41255aaa09dd3fb8afcd43d7a4c207d45cca0d806297cd985c1c2e2331c3e31859184dff"

-- | The controls of @ledger-output-value.max-cardano.test.ak@, written by the TypeScript producer.
maxPreTerminal, maxTerminal, transitionPre, transitionPost :: ByteString
maxPreTerminal = hx "87010100581c1111111111111111111111111111111111111111111111111111111184582018a9e6706a9c0f115695a7d384af88baa135d31fa409e78ee3ab09ca6fe4cf8f18e41902ab1908e8845820b2ccb22904f13353b7fd9d21b42f971fe61eda32228b552b5a39d9901dd061b5061910b6193590d87a80"
maxTerminal = hx "8701020040845820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba2000000845820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba2000000d8799f83582098f2dd618837f4c61150ee34ed36bfe3e9503f75601c0efdb8c4212914ec5fb619138a193e9bff"
transitionPre = hx "87010018e4581c1212121212121212121212121212121212121212121212121212121284582018a9e6706a9c0f115695a7d384af88baa135d31fa409e78ee3ab09ca6fe4cf8f18e41902ab1908e88458209d4dd0fc0efeead1e7d205d4db614cd9a96620341f191433dd58a4beb93e196605190deb192c9cd87a80"
transitionPost = hx "87010018e3581c11111111111111111111111111111111111111111111111111111111845820f3a575175904810deba1e2e614bb689c08dfd8797bfb1913783c8dd98ed55af501030a845820b2ccb22904f13353b7fd9d21b42f971fe61eda32228b552b5a39d9901dd061b5061910b6193590d87a80"

maxCount, maxCoin :: Integer
maxCount = 1_592
maxCoin = 30_000_000

maxPeaks :: [(Integer, ByteString)]
maxPeaks =
  [ (3, hx "d7186f5f4ba03f35771f5fe9a2bb1d98c1b6647fdb307a3a990674bdef9f44eb")
  , (4, hx "3b64e0dee5d4fb8dea89b2e43cec29e9d042e70855235cdf5ee5dfba032370c8")
  , (5, hx "99005b0619518750da865e276edd6ded5162e42e975b84ca5a0b39e2106d0c04")
  , (9, hx "e140a7bcc4ae85c668a78b45e94afac7712d80519d9d4e1ad42c1e09afd56c71")
  , (10, hx "d0f89d5bf0b4028db4ba39470ca2ff296bc5733936ddfef6beb77278f1003833")
  ]

transitionWitness :: Integer -> Witness
transitionWitness quantity =
  Asset (BS.replicate 28 0x11) "\xe2" quantity $
    hx
      <$> [ "c8ff3191003d91361e84195924aba18210e02790385d36debdcbd8f70bbe30ce"
          , "e57595be0911f47b6ad9a4fc577e4dd80633ab1708ea007f1e10f2c046023271"
          , "9bab8e0b298f6ba239d749199354e3b5077454fdc4c46e9be6ee181b57620a36"
          , "ad95bca1382117e5c4150798dd59d0e50cb61f0ce24ae2cead5bb278d129863b"
          , "b741a1bc87ac41225567abf47022d28aff8bef9010b3f555dd95cc37606f19cc"
          , "4326fd84d7f7c1cb1c22a7d9be5cd7dd1e4e0cac784c895fe34a22252757e90f"
          , "e3aac35704e9bbab8073bd8db99057348328982a5d454a7af9be0891419510ef"
          , "16233275d44a0986f77f8f15153b441404e7248a0c844166968868f7d7bd996e"
          , "9f1efec8e1306f877d11aa735c34e3ff4491ee38d5b428bc5d3b03c0bd33b490"
          , "4ebf5ad0166b0ae660e33b8b4037a666ea07a55c72ffd3ec3b51e9cff53bdd1c"
          ]

-- | A written control, read structurally.
written :: ByteString -> Control
written = fromJust . (\b -> decode Nothing b >>= controlFields)

-- Folds ---------------------------------------------------------------------------

type Leaf = (ByteString, ByteString, Integer)

policy :: Integer -> ByteString
policy = BS.replicate 28 . fromInteger

peaksD :: [(Integer, ByteString)] -> Data
peaksD peaks = List [Constr 0 [I h, B hash] | (h, hash) <- peaks]

-- | A value's leaves, its frontier and the witness of each leaf.
data Folded = Folded {count :: Integer, peaks :: [(Integer, ByteString)], witness :: Int -> Witness}

folded :: [Leaf] -> Folded
folded leaves = Folded (toInteger (length leaves)) (peaksOf hashes) (\i -> let (p, n, q) = leaves !! i in Asset p n q (pathOf hashes i))
  where
    hashes = [fromJust (assetLeaf p n q) | (p, n, q) <- leaves]

-- | Every step of the fold by the model: the control before, the witness, the control after.
steps :: [Leaf] -> Integer -> [(Control, Witness, Control)]
steps leaves coin = go (fromJust (initialControl f.count)) ([f.witness i | i <- reverse [0 .. length leaves - 1]] <> [NoWitness, NoWitness])
  where
    f = folded leaves
    go _ [] = []
    go c (w : more) = case stepM c f.count f.peaks coin w of
      Just (Just c') -> (c, w, c') : go c' more
      other -> error ("the model does not fold: " <> show other)

stepCase :: String -> Control -> Integer -> [(Integer, ByteString)] -> Integer -> Witness -> ProbeCase
stepCase label c n ps coin w =
  ProbeCase label [controlD c, I n, peaksD ps, I coin, witnessD w] (expecting (optionData . fmap controlD) (stepM c n ps coin w))

-- | The three assets and 8 Ada of @folds_the_exact_plutus_value_from_reverse_memberships@.
exampleLeaves :: [Leaf]
exampleLeaves = [(policy 17, "", 1), (policy 17, "\xaa", 42), (policy 34, "\xbb\xcc", 18_446_744_073_709_551_615)]

example :: [(Control, Witness, Control)]
example = steps exampleLeaves 8_000_000

exampleFold :: Folded
exampleFold = folded exampleLeaves

-- | The controls the example passes through: initial, one and three assets in, finalize, terminal.
bases :: [(String, Control)]
bases = [("initial", c 0), ("one asset in", c 1), ("all assets in", c 3), ("finalize", c 4), ("terminal", after 4)]
  where
    c i = let (x, _, _) = example !! i in x
    after i = let (_, _, x) = example !! i in x

-- The domain ----------------------------------------------------------------------

seqTweaks :: [(String, Seq -> Seq)]
seqTweaks =
  [ ("root of 31 bytes", \q -> q {qRoot = BS.take 31 (qRoot q)})
  , ("root of 33 bytes", \q -> q {qRoot = qRoot q <> "\x00"})
  , ("count -1", \q -> q {qCount = -1})
  , ("count 2^32-1", \q -> q {qCount = 4_294_967_295})
  , ("count 2^32", \q -> q {qCount = 4_294_967_296})
  , ("payload -1", \q -> q {qPayload = -1})
  , ("payload 2^64-1", \q -> q {qPayload = 18_446_744_073_709_551_615})
  , ("payload 2^64", \q -> q {qPayload = 18_446_744_073_709_551_616})
  , ("memory -1", \q -> q {qMemory = -1})
  , ("memory 2^64-1", \q -> q {qMemory = 18_446_744_073_709_551_615})
  , ("memory 2^64", \q -> q {qMemory = 18_446_744_073_709_551_616})
  , ("empty", const emptyPairs)
  , ("empty but for its root", \q -> emptyPairs {qRoot = qRoot q})
  , ("empty but for its memory", const emptyPairs {qMemory = 1})
  ]

-- | One field of a control moved to each side of each bound of the domain.
tweaks :: [(String, Control -> Control)]
tweaks =
  [("unchanged", id)]
    <> [("version " <> show v, \c -> c {cVersion = v}) | v <- [0, 2]]
    <> [("stage " <> show s, \c -> c {cStage = s}) | s <- [-1, 0, 1, 2, 3]]
    <> [("remaining " <> show r, \c -> c {cRemaining = r}) | r <- [-1, 0, 1, 4_294_967_295, 4_294_967_296]]
    <> [("policy of " <> show n <> " bytes", \c -> c {cPolicy = BS.replicate n 0x22}) | n <- [0, 1, 27, 28, 29]]
    <> [("assets: " <> l, \c -> c {cAssets = f (cAssets c)}) | (l, f) <- seqTweaks]
    <> [("entries: " <> l, \c -> c {cEntries = f (cEntries c)}) | (l, f) <- seqTweaks]
    <> [ ("no result", \c -> c {cResult = Nothing})
       , ("a result", \c -> c {cResult = Just good})
       , ("a result with a root of 31 bytes", \c -> c {cResult = Just good {sRoot = BS.replicate 31 1}})
       , ("a result of length -1", \c -> c {cResult = Just good {sLength = -1}})
       , ("a result of length 2^64-1", \c -> c {cResult = Just good {sLength = 18_446_744_073_709_551_615}})
       , ("a result of length 2^64", \c -> c {cResult = Just good {sLength = 18_446_744_073_709_551_616}})
       , ("a result of memory -1", \c -> c {cResult = Just good {sMemory = -1}})
       , ("a result of memory 2^64", \c -> c {cResult = Just good {sMemory = 18_446_744_073_709_551_616}})
       ]
  where
    good = Summary (BS.replicate 32 7) 10 20

variants :: [(String, Control)]
variants = [(base <> ", " <> label, f c) | (base, c) <- bases, (label, f) <- tweaks]

wellFormedCases, encodeCases, fromDataCases, finalizeCases :: [ProbeCase]
wellFormedCases = [ProbeCase l [controlD c] (Returns (boolData (controlWf c))) | (l, c) <- variants]
encodeCases = [ProbeCase l [controlD c] (expecting B (encodeControl c)) | (l, c) <- variants]
fromDataCases = [ProbeCase l [controlWire c] (expecting controlD (c <$ (if controlWf c then Just () else Nothing))) | (l, c) <- variants]
finalizeCases = [ProbeCase l [controlD c] (Returns (optionData (summaryD <$> finalizeM c))) | (l, c) <- variants]

-- | @Data@ that is not the list @control_fields_v1@ reads.
misshapen :: [ProbeCase]
misshapen =
  [ ProbeCase l [d] (expecting controlD (controlFields d >>= \c -> if controlWf c then Just c else Nothing))
  | (l, d) <-
      [ ("six items", List (take 6 fields))
      , ("eight items", List (fields <> [I 0]))
      , ("a constructor", Constr 0 fields)
      , ("an integer", I 1)
      ]
        <> [("item " <> show i <> " of another kind", List (replace i (other (fields !! i)) fields)) | i <- [0 .. 6]]
        <> [ ("assets of three items", List (replace 4 (List (take 3 sequenceItems)) fields))
           , ("assets of five items", List (replace 4 (List (sequenceItems <> [I 0])) fields))
           , ("entries with bytes for a memory", List (replace 5 (List (replace 3 (B "") sequenceItems)) fields))
           , ("entries with an integer for a root", List (replace 5 (List (replace 0 (I 0) sequenceItems)) fields))
           , ("a result of constructor 2", List (replace 6 (Constr 2 []) fields))
           , ("None with a field", List (replace 6 (Constr 1 [I 0]) fields))
           , ("Some with no field", List (replace 6 (Constr 0 []) fields))
           , ("Some with two fields", List (replace 6 (Constr 0 [summary, summary]) fields))
           , ("Some of two items", List (replace 6 (Constr 0 [List [B root32, I 1]]) fields))
           , ("Some of four items", List (replace 6 (Constr 0 [List [B root32, I 1, I 1, I 1]]) fields))
           , ("Some of a constructor", List (replace 6 (Constr 0 [Constr 0 [B root32, I 1, I 1]]) fields))
           , ("Some with bytes for a memory", List (replace 6 (Constr 0 [List [B root32, I 1, B ""]]) fields))
           ]
  ]
  where
    fields = case controlWire (snd (head bases)) of List xs -> xs; _ -> error "wire"
    sequenceItems = case fields !! 4 of List xs -> xs; _ -> error "sequence"
    root32 = BS.replicate 32 7
    summary = List [B root32, I 1, I 1]
    replace i x xs = take i xs <> [x] <> drop (i + 1) xs
    other = \case I _ -> B ""; _ -> I 0

-- The wire ------------------------------------------------------------------------

{- | What @decode_written_control_v1@ makes of bytes. The compiled function
checks shapes and no kind, so bytes whose shape holds and whose kinds do not
decode to a control no probe result can spell: those are left to 'fieldCases'.
-}
writtenCase :: (String, ByteString) -> [ProbeCase]
writtenCase (l, b) = case decode Nothing b >>= controlShape of
  Nothing -> [ProbeCase l [B b] Fails]
  Just _ -> [ProbeCase l [B b] (Returns (controlD c)) | Just c <- [decode Nothing b >>= controlFields]]

-- | Reading one field of the control the bytes decode to; field -1 reads none.
fieldCases :: [Integer] -> (String, ByteString) -> [ProbeCase]
fieldCases fields (l, b) =
  [ ProbeCase (l <> ", field " <> show i) [B b, I i] (expecting I (decode Nothing b >>= controlShape >>= (`readField` i)))
  | i <- fields
  ]

-- | Whether the bytes decode to a control with an item of the wrong kind.
illKinded :: ByteString -> Bool
illKinded b = case decode Nothing b of
  Just d -> controlShape d /= Nothing && controlFields d == Nothing
  Nothing -> False

encodings :: [(String, ByteString)]
encodings =
  [(l, fromJust (encodeControl c)) | (l, c) <- bases]
    <> [("the terminal golden", terminalControl), ("the maximum value before its last step", maxPreTerminal), ("the maximum value, terminal", maxTerminal), ("the maximum value at a policy change", transitionPre)]

changed :: [(String, ByteString)]
changed = concatMap (mutations 60 [0x01, 0x20, 0x40, 0x80, 0xff] . snd) encodings

writtenFamilies :: [Family]
writtenFamilies =
  [ ("written controls", concat [writtenCase (if i < 2 then ("cost: " <> l, b) else (l, b)) | (i, (l, b)) <- zip [0 :: Int ..] (reverse encodings)])
  , ("cut at every byte", concatMap writtenCase (truncations terminalControl))
  , ("one byte changed", concatMap writtenCase changed)
  , ("a byte appended", concat [writtenCase ("with " <> show x <> " after", b <> BS.singleton x) | (_, b) <- take 2 encodings, x <- [0x00, 0xff]])
  ]

{- | @finalize_v1@ of the control the bytes decode to: where the domain check
reads an item of the wrong kind the script fails, and where an earlier
conjunct is already false it does not.
-}
thenFinalize :: (String, ByteString) -> ProbeCase
thenFinalize (l, b) = ProbeCase l [B b] (expecting (optionData . fmap summaryD) (decode Nothing b >>= controlShape >>= finalizeRaw))

-- | The bytes with their version made 2, which decides the domain check at its first conjunct.
otherVersion :: (String, ByteString) -> (String, ByteString)
otherVersion (l, b) = (l <> ", version 2", BS.take 1 b <> "\x02" <> BS.drop 2 b)

finalizeFamilies :: [Family]
finalizeFamilies =
  [ ("written controls", thenFinalize <$> encodings)
  , ("one byte changed", thenFinalize <$> changed)
  , ("an item of another kind after a version that is not 1", [thenFinalize (otherVersion c) | c@(_, b) <- changed, illKinded b])
  ]

fieldFamilies :: [Family]
fieldFamilies =
  [ ("each field of written controls", concatMap (fieldCases [-1 .. 16]) encodings)
  , ("one byte changed, no field read", concatMap (fieldCases [-1]) changed)
  , ("an item of another kind, each field read", concatMap (fieldCases [0 .. 15]) [c | c@(_, b) <- changed, illKinded b])
  ]

fails :: [Family] -> [ProbeCase]
fails families = [c | (_, cases) <- families, c <- cases, isFailure c.want]
  where
    isFailure = \case Fails -> True; _ -> False

-- Steps ---------------------------------------------------------------------------

goldenSteps :: [ProbeCase]
goldenSteps =
  [ ProbeCase "cost: the last step of the maximum value" (stepArgs (written maxPreTerminal) NoWitness) (Returns (optionData (Just (controlD (written maxTerminal)))))
  , ProbeCase "cost: a policy change in the maximum value" (stepArgs (written transitionPre) (transitionWitness 1)) (Returns (optionData (Just (controlD (written transitionPost)))))
  , ProbeCase "the maximum value with another quantity" (stepArgs (written transitionPre) (transitionWitness 2)) (Returns (optionData Nothing))
  , stepCase "the maximum value with one more lovelace" (written maxPreTerminal) maxCount maxPeaks (maxCoin + 1) NoWitness
  ]
    <> [ProbeCase ("the example, step " <> show i) [controlD c, I 3, peaksD exampleFold.peaks, I 8_000_000, witnessD w] (Returns (optionData (Just (controlD c')))) | (i, (c, w, c')) <- zip [0 :: Int ..] example]
  where
    stepArgs c w = [controlD c, I maxCount, peaksD maxPeaks, I maxCoin, witnessD w]

-- | Each guard of a step, refused on each side.
guardSteps :: [ProbeCase]
guardSteps =
  [stepCase ("a control outside the domain: " <> l) c 3 ps coin (if cStage c == 0 && cRemaining c > 0 then w1 else NoWitness) | (l, c) <- variants, any (`isPrefixOf` l) ["one asset in", "finalize"]]
    <> [stepCase ("count " <> show n) c1 n ps coin w1 | n <- [-1, 0, 2, 3, 4, 4_294_967_295, 4_294_967_296]]
    <> [stepCase ("coin " <> show x <> " at an asset") c1 3 ps x w1 | x <- coins]
    <> [stepCase ("coin " <> show x <> " at the last step") c4 3 ps x NoWitness | x <- coins]
    <> [ stepCase "peaks of another count" c1 3 (take 1 ps) coin w1
       , stepCase "peaks with a height changed" c1 3 [(h + 1, x) | (h, x) <- ps] coin w1
       , stepCase "peaks with a hash of 31 bytes" c1 3 [(h, BS.take 31 x) | (h, x) <- ps] coin w1
       , stepCase "no witness while assets remain" c1 3 ps coin NoWitness
       , stepCase "an asset when none remains" c3 3 ps coin w1
       , stepCase "no witness when none remains" c3 3 ps coin NoWitness
       , stepCase "an asset at the last step" c4 3 ps coin w1
       , stepCase "a terminal control" terminal 3 ps coin NoWitness
       , stepCase "a terminal control with an asset" terminal 3 ps coin w1
       ]
    <> [stepCase ("an asset with " <> l) c1 3 ps coin w | (l, w) <- assetTweaks]
    <> [ stepCase ("a leaf the frontier holds, of quantity " <> l) (fromJust (initialControl 1)) 1 big.peaks coin (big.witness 0)
       | (l, big) <- [("2^64", folded [(policy 17, "a", 18_446_744_073_709_551_616)]), ("2^64-1", folded [(policy 17, "a", 18_446_744_073_709_551_615)])]
       ]
    <> overflows
  where
    f = exampleFold
    ps = f.peaks
    coin = 8_000_000
    coins = [-1, 0, 1, 18_446_744_073_709_551_615, 18_446_744_073_709_551_616]
    at i = let (c, _, _) = example !! i in c
    (c1, c3, c4) = (at 1, at 3, at 4)
    terminal = let (_, _, c) = example !! 4 in c
    w1 = f.witness 1
    (p1, n1, q1, s1) = case w1 of Asset p n q s -> (p, n, q, s); NoWitness -> error "witness"
    assetTweaks =
      [ ("a policy of 27 bytes", Asset (BS.take 27 p1) n1 q1 s1)
      , ("a policy of 29 bytes", Asset (p1 <> "\x00") n1 q1 s1)
      , ("another policy", Asset (policy 18) n1 q1 s1)
      , ("a name of 33 bytes", Asset p1 (BS.replicate 33 1) q1 s1)
      , ("another name", Asset p1 "\xab" q1 s1)
      , ("quantity 0", Asset p1 n1 0 s1)
      , ("quantity -1", Asset p1 n1 (-1) s1)
      , ("quantity 2^64", Asset p1 n1 18_446_744_073_709_551_616 s1)
      , ("another quantity", Asset p1 n1 (q1 + 1) s1)
      , ("no sibling", Asset p1 n1 q1 [])
      , ("one sibling more", Asset p1 n1 q1 (s1 <> [BS.replicate 32 0]))
      , ("another sibling", Asset p1 n1 q1 [BS.replicate 32 0])
      , ("a sibling of 31 bytes", Asset p1 n1 q1 [BS.take 31 (head s1)])
      , ("a sibling of 33 bytes", Asset p1 n1 q1 [head s1 <> "\x00"])
      , ("two siblings of 31 bytes", Asset p1 n1 q1 [BS.take 31 (head s1), BS.take 31 (head s1)])
      , ("a policy of 27 bytes and a sibling of 31", Asset (BS.take 27 p1) n1 q1 [BS.take 31 (head s1)])
      , ("the leaf of another index", f.witness 0)
      ]
    -- A control in the domain whose next summary does not fit: the step fails.
    overflows =
      [ stepCase ("overflow: " <> l) c 3 ps x w
      | (l, c, x, w) <-
          [ ("the open policy's payload, on a policy change", c1 {cAssets = (cAssets c1) {qPayload = top64}}, coin, w1)
          , ("the open policy's memory, on a policy change", c1 {cAssets = (cAssets c1) {qMemory = top64}}, coin, w1)
          , ("the open policy's count, on a policy change", c1 {cAssets = (cAssets c1) {qCount = 4_294_967_295}}, coin, w1)
          , ("the entries' payload, on a policy change", c1 {cEntries = (cEntries c1) {qPayload = top64}}, coin, w1)
          , ("the entries' count, on a policy change", c1 {cEntries = (cEntries c1) {qCount = 4_294_967_295}}, coin, w1)
          , ("the open policy's payload, within a policy", c2 {cAssets = (cAssets c2) {qPayload = top64}}, coin, f.witness 0)
          , ("the open policy's count, within a policy", c2 {cAssets = (cAssets c2) {qCount = 4_294_967_295}}, coin, f.witness 0)
          , ("the entries' payload, within a policy", c2 {cEntries = (cEntries c2) {qPayload = top64}}, coin, f.witness 0)
          , ("the open policy's memory, within a policy", c2 {cAssets = (cAssets c2) {qMemory = top64}}, coin, f.witness 0)
          , ("the entries' count, at the last step with a coin", c4 {cEntries = (cEntries c4) {qCount = 4_294_967_295}}, coin, NoWitness)
          , ("the entries' count, at the last step without coin", c4 {cEntries = (cEntries c4) {qCount = 4_294_967_295}}, 0, NoWitness)
          , ("the entries' memory, at the last step", c4 {cEntries = (cEntries c4) {qMemory = top64}}, coin, NoWitness)
          , ("the entries' memory, at the last step without coin", c4 {cEntries = (cEntries c4) {qMemory = top64}}, 0, NoWitness)
          , ("the entries' payload, at the last step of an empty value", empty1 {cEntries = (cEntries empty1) {qPayload = top64}}, 0, NoWitness)
          ]
      ]
    c2 = at 2
    top64 = 18_446_744_073_709_551_615
    empty1 = (fromJust (initialControl 0)) {cStage = 1}

-- | Values drawn deterministically: up to three policies of up to four assets.
drawnValue :: Gen ([Leaf], Integer)
drawnValue = do
  policies <- below 4
  groups <- mapM (const group) [1 .. policies]
  coin <- pick [0, 1, 23, 24, 2_000_000, 4_294_967_296, 18_446_744_073_709_551_615]
  pure (concat (zipWith (\p g -> [(policy p, n, q) | (n, q) <- g]) [17, 34, 51] groups), coin)
  where
    group = do
      assets <- (+ 1) <$> below 4
      names <- mapM (const (below 33 >>= bytesOf . fromInteger)) [1 .. assets]
      mapM (\n -> (n,) <$> pick [1, 23, 24, 255, 256, 65_536, 4_294_967_296, 18_446_744_073_709_551_615]) (nub (sort names))

sweep :: [ProbeCase]
sweep = concat (zipWith valueCases [0 :: Int ..] [runGen seed drawnValue | seed <- [1 .. 48]])
  where
    valueCases v (leaves, coin) =
      let f = folded leaves
          run = steps leaves coin
          name i what = "value " <> show v <> ", step " <> show i <> what
       in [stepCase (name i "") c f.count f.peaks coin w | (i, (c, w, _)) <- zip [0 :: Int ..] run]
            <> concat
              [ [ stepCase (name i ", quantity + 1") c f.count f.peaks coin (Asset p n (q + 1) s)
                , stepCase (name i ", a name one byte longer") c f.count f.peaks coin (Asset p (n <> "\x00") q s)
                , stepCase (name i ", a policy byte changed") c f.count f.peaks coin (Asset (BS.init p <> "\xfe") n q s)
                , stepCase (name i ", the siblings reversed and one cut") c f.count f.peaks coin (Asset p n q (BS.take 31 <$> reverse s))
                , stepCase (name i ", one sibling fewer") c f.count f.peaks coin (Asset p n q (drop 1 s))
                , stepCase (name i ", no witness") c f.count f.peaks coin NoWitness
                , stepCase (name i ", one asset more counted") c (f.count + 1) f.peaks coin w
                ]
              | v < 16
              , (i, (c, w@(Asset p n q s), _)) <- zip [0 :: Int ..] run
              ]

-- The ports -----------------------------------------------------------------------

control :: Integer -> Term s (PBuiltinList PData) -> Term s PValueControl
control n a = controlOf (pat n a)

tests :: TestTree
tests =
  testGroup
    "ledger_output_value_v1"
    [ testCase "the model folds the example to the Aiken golden" $
        encodeControl (let (_, _, c) = last example in c) @?= Just terminalControl
    , testCase "the model steps the maximum value as the TypeScript producer does" $ do
        stepM (written maxPreTerminal) maxCount maxPeaks maxCoin NoWitness @?= Just (Just (written maxTerminal))
        stepM (written transitionPre) maxCount maxPeaks maxCoin (transitionWitness 1) @?= Just (Just (written transitionPost))
        finalizeM (written maxTerminal) @?= Just (Summary (hx "98f2dd618837f4c61150ee34ed36bfe3e9503f75601c0efdb8c4212914ec5fb6") 5_002 16_027)
        (encodeControl . written <$> [maxPreTerminal, maxTerminal, transitionPre, transitionPost]) @?= (Just <$> [maxPreTerminal, maxTerminal, transitionPre, transitionPost])
    , probes
        "ledger_output_value_v1.control_is_well_formed.mint"
        (plam $ \a -> boolD (pcontrolIsWellFormed # control 0 a))
        [("each bound of the domain", wellFormedCases), ("goldens", [ProbeCase ("cost: " <> l) [controlD (written b)] (Returns (boolData True)) | (l, b) <- drop 5 encodings])]
    , probes
        "ledger_output_value_v1.initial_control.mint"
        (plam $ \a -> Port.controlD (pinitialControl # int 0 a))
        [("counts", [ProbeCase (show n) [I n] (expecting controlD (initialControl n)) | n <- [-1, 0, 1, 1_592, 4_294_967_295, 4_294_967_296]])]
    , probes
        "ledger_output_value_v1.encode_control.mint"
        (plam $ \a -> bytesD (pencodeControl # control 0 a))
        [ ("each bound of the domain", encodeCases)
        , ("goldens", [ProbeCase ("cost: " <> l) [controlD (written b)] (Returns (B b)) | (l, b) <- drop 5 encodings])
        ]
    , probes
        "ledger_output_value_v1.control_from_data.mint"
        (plam $ \a -> Port.controlD (pcontrolFromData # pat 0 a))
        [("each bound of the domain", fromDataCases), ("other shapes", misshapen)]
    , probes
        "ledger_output_value_v1.control_from_data.mint"
        (plam $ \a -> pmatch (pcontrolFromData # pat 0 a) $ \c -> c.controlVersion)
        [("refused, the port read for its version alone", fails [("", fromDataCases <> misshapen)])]
    , probes "ledger_output_value_v1.decode_written_control.mint" (plam $ \a -> Port.controlD (pdecodeWrittenControl # str 0 a)) writtenFamilies
    , probes
        "ledger_output_value_v1.decode_written_control.mint"
        (plam $ \a -> pmatch (pdecodeWrittenControl # str 0 a) $ \c -> c.controlVersion)
        [("refused, the port read for its version alone", fails writtenFamilies)]
    , testCase "some changed byte gives an item of another kind in each scalar field" $
        length [() | (_, b) <- changed, illKinded b] > 12 @?= True
    , probes
        "ledger_output_value_v1.decode_written_control_field.mint"
        ( plam $ \a ->
            pmatch (pdecodeWrittenControl # str 0 a) $ \c ->
              let sizeOf d = plengthBS # (pasByteStr # d)
                  next d = pasInt # d + 1
                  part i s = pat i (pconstrFields s)
                  ofResult f = pconstr c.result (\tag fields -> pif (tag #== 1) 0 (f (pconstrFields (pat 0 fields))))
               in plet (int 1 a) $ \field ->
                    pI $
                      pif
                        (field #< 0 #|| 15 #< field)
                        0
                        ( pcaseInt
                            field
                            [ next c.controlVersion
                            , next c.stage
                            , next c.assetRemaining
                            , sizeOf c.currentPolicy
                            , sizeOf (part 0 c.currentAssets)
                            , next (part 1 c.currentAssets)
                            , next (part 2 c.currentAssets)
                            , next (part 3 c.currentAssets)
                            , sizeOf (part 0 c.valueEntries)
                            , next (part 1 c.valueEntries)
                            , next (part 2 c.valueEntries)
                            , next (part 3 c.valueEntries)
                            , ofResult (const 1)
                            , ofResult (sizeOf . pat 0)
                            , ofResult (next . pat 1)
                            , ofResult (next . pat 2)
                            ]
                        )
        )
        fieldFamilies
    , probes "ledger_output_value_v1.decode_written_then_finalize.mint" (plam $ \a -> pfinalize # (pdecodeWrittenControl # str 0 a)) finalizeFamilies
    , probes
        "ledger_output_value_v1.step.mint"
        (plam $ \a -> maybeD Port.controlD (pstep # control 0 a # int 1 a # items 2 a # int 3 a # pat 4 a))
        [("goldens", goldenSteps), ("each guard", guardSteps), ("drawn values and changes to their witnesses", sweep)]
    , probes
        "ledger_output_value_v1.finalize.mint"
        (plam $ \a -> pfinalize # control 0 a)
        [ ("each bound of the domain", finalizeCases)
        , ("goldens", [ProbeCase "cost: the maximum value" [controlD (written maxTerminal)] (Returns (optionData (Just (summaryD (Summary (hx "98f2dd618837f4c61150ee34ed36bfe3e9503f75601c0efdb8c4212914ec5fb6") 5_002 16_027)))))])
        ]
    ]
