{-# LANGUAGE DuplicateRecordFields #-}

{- | 'Midgard.FaultProof.Common', and the landed library functions that stand
for the other small helpers the fraud-proof steps reach, against the Aiken
functions themselves through the probes of
@tests/fixtures/aiken-kernel-probes@ (@common_utils@, @fraud_proof@,
@ledger_state@, @operator_directory@, @state_queue@).

Expected values come from the models below, which share nothing with the port
or the Aiken code, from the Aiken unit tests (@common/utils.test.ak@) and, for
the hashes, from digests computed outside both builds.

Three probes read parts of their own transaction (a redeemer type cannot hold
a @Value@ or a @ScriptPurpose@), so their cases carry a transaction and run
through 'Testing.Probe.probeWith' with 'Testing.Probe.ofTransaction'.
-}
module Kernels.FaultProofCommon (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.List (nub)
import Data.Text (Text)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.Common
import Midgard.Lib.Context (txOutputs, txRedeemers, txReferenceInputs, txValidRange)
import Midgard.Lib.Data (pat)
import Midgard.Lib.Interval (pclosedBounds, plowerBound)
import Midgard.Lib.LinkedList (pnodeKey, pnotMember)
import Midgard.Lib.OperatorDirectory (activePrefix, activeRoot, retiredPrefix, retiredRoot)
import Midgard.Scripts (compiled)
import Plutarch.Builtin.Crypto (pblake2b_224)
import Plutarch.Prelude
import Plutarch.Script (serialiseScript)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCaseInfo)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), emptyTx, value)
import Text.Printf (printf)

-- Probes that read the transaction ---------------------------------------------

-- | A case of a probe whose function reads the probe's own transaction.
data TxCase = TxCase
  { name :: String
  , tx :: Tx
  , args :: [Data]
  , result :: Maybe Data
  -- ^ What the function returns, fixed by a model; nothing when the call fails.
  }

-- | Its cases as 'Testing.Probe.probeWith' runs them: the case's transaction in place of the empty one.
txCases :: [TxCase] -> [(ProbeCase, Tx -> Tx)]
txCases cases = [(ProbeCase c.name c.args (maybe Fails Returns c.result), const c.tx) | c <- cases]

-- | The compiled size of a port alone, as a row beside the probes' cost tables.
sizeOf :: String -> (forall s. Term s (PBuiltinList PData :--> PData)) -> TestTree
sizeOf label port =
  testCaseInfo (label <> ", size") $
    pure (printf "port alone: %d bytes" (SBS.length (serialiseScript (compiled port))))

-- Values ------------------------------------------------------------------------

bytes28, bytes32 :: Integer -> BuiltinByteString
bytes28 = Builtins.toBuiltin . BS.replicate 28 . fromInteger
bytes32 = Builtins.toBuiltin . BS.replicate 32 . fromInteger

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

blake224, blake256 :: ByteString -> ByteString
blake224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

hex :: String -> ByteString
hex = BS.pack . go
  where
    go (a : b : rest) = fromIntegral (digit a * 16 + digit b) : go rest
    go _ = []
    digit c = length (takeWhile (/= c) "0123456789abcdef")

-- Ports as the probes see them ----------------------------------------------------

bytesOut :: Term s PByteString -> Term s PData
bytesOut = pforgetData . pdata

intOut :: Term s PInteger -> Term s PData
intOut = pforgetData . pdata

boolOut :: Term s PBool -> Term s PData
boolOut b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pairOut :: Term s PInteger -> Term s PInteger -> Term s PData
pairOut a b = plistData # (pconsBuiltin # intOut a # (pconsBuiltin # intOut b # pcon PNil))

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int n xs = pasInt # pat n xs

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n xs = pasByteStr # pat n xs

-- Validity ranges ---------------------------------------------------------------

data End = MinusInf | At Integer | PlusInf
  deriving stock (Eq, Show)

-- | A bound and whether it is inclusive, lower then upper.
type Range = ((End, Bool), (End, Bool))

extended :: End -> Extended POSIXTime
extended = \case
  MinusInf -> NegInf
  At t -> Finite (POSIXTime t)
  PlusInf -> PosInf

rangeOf :: Range -> POSIXTimeRange
rangeOf ((lo, loInclusive), (hi, hiInclusive)) =
  Interval (LowerBound (extended lo) loInclusive) (UpperBound (extended hi) hiInclusive)

rangeD :: Range -> Data
rangeD = toData . rangeOf

showRange :: Range -> String
showRange ((lo, loInclusive), (hi, hiInclusive)) =
  (if loInclusive then "[" else "(") <> end lo <> ", " <> end hi <> (if hiInclusive then "]" else ")")
  where
    end = \case
      MinusInf -> "-inf"
      At t -> show t
      PlusInf -> "+inf"

-- | The model: both bounds finite, the inclusive ones in order and not too far apart.
closedModel :: Integer -> Range -> Maybe (Integer, Integer)
closedModel maxLength = \case
  ((At lo, loInclusive), (At hi, hiInclusive))
    | lower < upper && upper - lower <= maxLength -> Just (lower, upper)
    where
      lower = if loInclusive then lo else lo + 1
      upper = if hiInclusive then hi else hi - 1
  _ -> Nothing

-- | The model: a finite lower bound, under an upper bound that is past it or infinite.
lowerModel :: Range -> Maybe Integer
lowerModel = \case
  ((At lo, loInclusive), (hi, hiInclusive)) ->
    let lower = if loInclusive then lo else lo + 1
     in case hi of
          PlusInf -> Just lower
          At t | lower < (if hiInclusive then t else t - 1) -> Just lower
          _ -> Nothing
  _ -> Nothing

{- | Ranges around every boundary for a maximum length: each kind of bound on
each side, each closure, and lengths at, under and over the maximum and zero.
-}
ranges :: Integer -> [Range]
ranges maxLength =
  nub $
    [((lo, loInclusive), (hi, hiInclusive)) | lo <- ends, hi <- ends, loInclusive <- [True, False], hiInclusive <- [True, False]]
      <> [ ((At lo, loInclusive), (At (lo + d), hiInclusive))
         | lo <- [1_000, -5_000_000, 0]
         , d <- [-1, 0, 1, 2, 3, maxLength - 1, maxLength, maxLength + 1, maxLength + 2, maxLength + 3]
         , loInclusive <- [True, False]
         , hiInclusive <- [True, False]
         ]
  where
    ends = [MinusInf, At 1_000, PlusInf]

boundsWant :: Maybe (Integer, Integer) -> Want
boundsWant = maybe Fails (\(lower, upper) -> Returns (List [I lower, I upper]))

boundedCases :: [ProbeCase]
boundedCases =
  [ ProbeCase "the Aiken test: the maximum length" [rangeD ((At 1_000, True), (At 601_000, True)), I 600_000] (Returns (List [I 1_000, I 601_000]))
  , ProbeCase "the Aiken test: one millisecond over" [rangeD ((At 1_000, True), (At 601_001, True)), I 600_000] Fails
  , ProbeCase "the Aiken test: an open lower bound" [rangeD ((MinusInf, True), (At 601_000, True)), I 600_000] Fails
  , ProbeCase "the Aiken test: an open upper bound" [rangeD ((At 1_000, True), (PlusInf, True)), I 600_000] Fails
  , ProbeCase "the Aiken test: an unbounded range" [rangeD ((MinusInf, True), (PlusInf, True)), I 600_000] Fails
  ]
    <> [ ProbeCase (showRange r <> " within " <> show m) [rangeD r, I m] (boundsWant (closedModel m r))
       | m <- boundedLengths
       , r <- ranges m
       ]

-- | The lengths the bounded-range port is built for; the probe takes the length as an argument.
boundedLengths :: [Integer]
boundedLengths = [600_000, 1, 0]

shortCases :: [ProbeCase]
shortCases =
  [ProbeCase (showRange r) [rangeD r] (boundsWant (closedModel 480_000 r)) | r <- ranges 480_000]

lowerCases :: [ProbeCase]
lowerCases =
  [ProbeCase (showRange r) [rangeD r] (maybe Fails (Returns . I) (lowerModel r)) | r <- ranges 480_000]

-- Hashes ------------------------------------------------------------------------

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

-- | Data of every kind, with the lengths at which the serialisation changes form.
someData :: [(String, Data)]
someData =
  [ ("the integer 2^64", I (2 ^ (64 :: Int)))
  , ("a negative integer", I (-25))
  , ("64 bytes", B (BS.replicate 64 0xab))
  , ("65 bytes, serialised in chunks", B (BS.replicate 65 0xab))
  , ("a constructor of index 7 with fields", Constr 7 [I 1, B "x"])
  , ("a constructor of index 1500", Constr 1500 [])
  , ("a map", Map [(I 1, B "a"), (B "k", List [])])
  , ("a nested list", List [List [I 0], Constr 0 [List []]])
  ]

-- | Digests of the one-item serialisations, computed apart from both builds.
golden28, golden32 :: [(String, Data, ByteString)]
golden28 =
  [ ("the integer 0", I 0, hex "0d94e174732ef9aae73f395ab44507bfa983d65023c11a951f0c32e4")
  , ("the empty bytes", B "", hex "4cffcdfc16faeb0814f7cceb3cb1fbf361773afaa175d9f117074289")
  , ("the constructor 0 without fields", Constr 0 [], hex "72878e9d8f39ff2089afd8994567cc020591bbbe749c167abd7e166c")
  , ("the empty list", List [], hex "bd05b0c661d031f0b4c11cad8609a9a80b029dd08d3513f2f5084864")
  ]
golden32 =
  [ ("the integer 0", I 0, hex "03170a2e7597b7b7e3d84c05391d139a62b157e78786d8c082f29dcf4c111314")
  , ("the empty bytes", B "", hex "39df024ac52722fe8ae4c1a8740e4c5624a38c3820e504a059aae8728421f8bd")
  , ("the constructor 0 without fields", Constr 0 [], hex "923918e403bf43c34b4ef6b48eb2ee04babed17320d8d1b9ff9ad086e86f44ec")
  , ("the empty list", List [], hex "45b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0")
  ]

hashCases :: [(String, Data, ByteString)] -> (ByteString -> ByteString) -> [ProbeCase]
hashCases golden hash =
  [ProbeCase what [d] (Returns (B digest)) | (what, d, digest) <- golden]
    <> [ProbeCase what [d] (Returns (B (hash (serialised d)))) | (what, d) <- someData]

verifyCases :: [ProbeCase]
verifyCases =
  [ProbeCase (what <> ", its hash") [d, B digest] (Returns (boolD True)) | (what, d, digest) <- golden28]
    <> [ProbeCase (what <> ", its hash") [d, B (blake224 (serialised d))] (Returns (boolD True)) | (what, d) <- someData]
    <> [ ProbeCase "another value's hash" [I 0, B (blake224 (serialised (I 1)))] (Returns (boolD False))
       , ProbeCase "the 32-byte hash" [I 0, B (blake256 (serialised (I 0)))] (Returns (boolD False))
       , ProbeCase "the hash less its last byte" [I 0, B (BS.init (blake224 (serialised (I 0))))] (Returns (boolD False))
       , ProbeCase "an empty hash" [I 0, B ""] (Returns (boolD False))
       ]

keyHashCases :: [ProbeCase]
keyHashCases =
  [ ProbeCase "the empty key" [B ""] (Returns (B (hex "836cc68931c2e4e3e838602eca1902591d216837bafddfe6f0c8cb07")))
  , ProbeCase "a key of 32 bytes" [B (BS.replicate 32 0xaa)] (Returns (B (hex "45468fe6267091fd12af1f636487feba09d31c0f7da2660e3c19ac53")))
  ]
    <> [ProbeCase ("a key of " <> show n <> " bytes") [B k] (Returns (B (blake224 k))) | n <- [1, 31, 33, 64], let k = BS.replicate n 0x5c]

-- fraud_proof -------------------------------------------------------------------

headerHashCases :: [ProbeCase]
headerHashCases =
  [ ProbeCase ("a name of " <> show n <> " bytes") [B asset] (Returns (B (BS.drop 4 asset)))
  | n <- [0 :: Int, 1, 3, 4, 5, 31, 32, 33, 64]
  , let asset = BS.pack (fromIntegral <$> [1 .. n])
  ]

-- ledger_state ------------------------------------------------------------------

-- | A @TransitionStep@ of the given schema version.
stepD :: Integer -> Data
stepD version =
  Constr 0 [I version, I 3, Constr 2 [B (BS.replicate 32 1)], Constr 2 [], B (BS.replicate 32 2), B (BS.replicate 32 3), I 10, I 12]

stepCases :: [ProbeCase]
stepCases =
  [ProbeCase ("schema version " <> show v) [stepD v] (Returns (boolD (v == 1))) | v <- [1, 0, 2, -1, 2 ^ (64 :: Int) + 1]]

-- Linked-list elements ------------------------------------------------------------

listPolicy, otherPolicy :: CurrencySymbol
listPolicy = CurrencySymbol (bytes28 0x11)
otherPolicy = CurrencySymbol (bytes28 0x12)

-- | An element as the models see it: its tokens apart from Ada, and its datum if it has an inline one.
data Element = Element
  { tokens :: [(CurrencySymbol, ByteString, Integer)]
  , datum :: Maybe ElementDatum
  }

-- | Root or node, the payload, the link.
data ElementDatum = ElementDatum {isRoot :: Bool, payload :: Data, link :: Maybe ByteString}

elementOut :: Element -> TxOut
elementOut e =
  TxOut
    (Address (ScriptCredential (ScriptHash (bytes28 0x77))) Nothing)
    (value 3_000_000 [(cs, TokenName (Builtins.toBuiltin tn), q) | (cs, tn, q) <- e.tokens])
    (maybe NoOutputDatum (OutputDatum . Datum . dataToBuiltinData . elementDatumD) e.datum)
    Nothing

elementDatumD :: ElementDatum -> Data
elementDatumD d = Constr 0 [Constr (if d.isRoot then 0 else 1) [d.payload], maybe (Constr 1 []) (\k -> Constr 0 [B k]) d.link]

refInput :: Integer -> TxOut -> TxInInfo
refInput n = TxInInfo (TxOutRef (TxId (bytes32 0x22)) n)

{- | The model of an authenticated element: exactly one token besides Ada, of
the list policy, in quantity one, with an inline datum; a root is named by the
root key and a node by the prefix. Gives the key (none for a root), the
payload and the link.
-}
elementModel :: CurrencySymbol -> ByteString -> ByteString -> Element -> Maybe (Maybe ByteString, Data, Maybe ByteString)
elementModel policy root prefix e = case (e.tokens, e.datum) of
  ([(cs, tn, 1)], Just d)
    | cs == policy && d.isRoot && tn == root -> Just (Nothing, d.payload, d.link)
    | cs == policy && not d.isRoot && BS.take (BS.length prefix) tn == prefix -> Just (Just (BS.drop (BS.length prefix) tn), d.payload, d.link)
  _ -> Nothing

at :: [a] -> Integer -> Maybe a
at xs i
  | i < 0 || i >= toInteger (length xs) = Nothing
  | otherwise = Just (xs !! fromInteger i)

-- operator_directory --------------------------------------------------------------

notMemberModel :: ByteString -> ByteString -> ByteString -> [Element] -> Integer -> Maybe Bool
notMemberModel root prefix operator elements index = do
  element <- at elements index
  (key, _, next) <- elementModel listPolicy root prefix element
  pure (maybe True (< operator) key && maybe True (operator <) next)

operator :: ByteString
operator = BS.replicate 28 0x50

keyOf :: Integer -> ByteString
keyOf = BS.replicate 28 . fromInteger

notMemberCases :: ByteString -> ByteString -> ByteString -> [TxCase]
notMemberCases root prefix foreignPrefix =
  [ TxCase what emptyTx {referenceInputs = zipWith refInput [0 ..] (elementOut <$> elements)} [B who, I index, B (bytesOf listPolicy)] (boolD <$> notMemberModel root prefix who elements index)
  | (what, who, elements, index) <-
      [ ("a node below and a link above", operator, [node 0x40 (Just 0x60)], 0)
      , ("a last node below", operator, [node 0x40 Nothing], 0)
      , ("the root with a link above", operator, [rootElement (Just 0x60)], 0)
      , ("the root of an empty list", operator, [rootElement Nothing], 0)
      , ("the second reference input", operator, [node 0x10 (Just 0x20), node 0x40 (Just 0x60)], 1)
      , ("the first of two, which does not bracket the key", operator, [node 0x10 (Just 0x20), node 0x40 (Just 0x60)], 0)
      , ("the operator's own node", operator, [node 0x50 (Just 0x60)], 0)
      , ("a node whose link is the operator", operator, [node 0x40 (Just 0x50)], 0)
      , ("a node above", operator, [node 0x51 (Just 0x60)], 0)
      , ("a link below", operator, [node 0x40 (Just 0x4f)], 0)
      , ("the root with a link to the operator", operator, [rootElement (Just 0x50)], 0)
      , ("a key that is a prefix of the operator's", operator <> "\x00", [node 0x50 Nothing], 0)
      , ("an operator that is a prefix of the link", operator, [Element [(listPolicy, prefix <> keyOf 0x40, 1)] (Just (ElementDatum False (I 7) (Just (operator <> "\x00"))))], 0)
      , ("an index past the reference inputs", operator, [node 0x40 (Just 0x60)], 1)
      , ("a negative index", operator, [node 0x40 (Just 0x60)], -1)
      , ("no reference input", operator, [], 0)
      , ("a node of another policy", operator, [Element [(otherPolicy, prefix <> keyOf 0x40, 1)] (nodeDatum (Just 0x60))], 0)
      , ("a node of the other directory's prefix", operator, [Element [(listPolicy, foreignPrefix <> keyOf 0x40, 1)] (nodeDatum (Just 0x60))], 0)
      , ("a node datum under the root's name", operator, [Element [(listPolicy, root, 1)] (nodeDatum (Just 0x60))], 0)
      , ("a root datum under a node's name", operator, [Element [(listPolicy, prefix <> keyOf 0x40, 1)] (Just (ElementDatum True (I 7) (Just (keyOf 0x60))))], 0)
      , ("a root datum under another name", operator, [Element [(listPolicy, root <> "X", 1)] (Just (ElementDatum True (I 7) Nothing))], 0)
      , ("two tokens of the list", operator, [Element [(listPolicy, prefix <> keyOf 0x40, 1), (listPolicy, prefix <> keyOf 0x41, 1)] (nodeDatum (Just 0x60))], 0)
      , ("a token of another policy beside the node's", operator, [Element [(listPolicy, prefix <> keyOf 0x40, 1), (otherPolicy, "x", 1)] (nodeDatum (Just 0x60))], 0)
      , ("two of the node's token", operator, [Element [(listPolicy, prefix <> keyOf 0x40, 2)] (nodeDatum (Just 0x60))], 0)
      , ("no token", operator, [Element [] (nodeDatum (Just 0x60))], 0)
      , ("no datum", operator, [Element [(listPolicy, prefix <> keyOf 0x40, 1)] Nothing], 0)
      ]
  ]
  where
    nodeDatum next = Just (ElementDatum False (I 7) (keyOf <$> next))
    node key next = Element [(listPolicy, prefix <> keyOf key, 1)] (nodeDatum next)
    rootElement next = Element [(listPolicy, root, 1)] (Just (ElementDatum True (I 7) (keyOf <$> next)))

bytesOf :: CurrencySymbol -> ByteString
bytesOf (CurrencySymbol b) = Builtins.fromBuiltin b

-- plutarch_pexcludes_raw ------------------------------------------------------------

pexcludesHash, otherScript :: ByteString
pexcludesHash = preprodTesting.pexcludesValidatorHash
otherScript = BS.replicate 28 0x01

-- | The model: the redeemer of the first withdrawal by the pexcludes script starts with the root, the key and the proof.
pexcludesModel :: ByteString -> ByteString -> Data -> [(ScriptPurpose, Data)] -> Maybe Bool
pexcludesModel root key proof rs =
  case [r | (Rewarding (ScriptCredential (ScriptHash h)), r) <- rs, Builtins.fromBuiltin h == pexcludesHash] of
    List (a : b : c : _) : _ | a == B root && b == B key && c == proof -> Just True
    _ -> Nothing

pexcludesCases :: [TxCase]
pexcludesCases =
  [ TxCase what (withRedeemers rs) [B root, B key, proof] (boolD <$> pexcludesModel root key proof rs)
  | (what, rs) <-
      [ ("the claim", [(pexcludes, claim)])
      , ("the claim with a fourth element", [(pexcludes, List [B root, B key, proof, I 0])])
      , ("the claim after another script's withdrawal", [(rewarding otherScript, List [B root, B key, I 0]), (pexcludes, claim)])
      , ("another root", [(pexcludes, List [B (BS.replicate 32 0x0f), B key, proof])])
      , ("another key", [(pexcludes, List [B root, B (key <> "x"), proof])])
      , ("another proof", [(pexcludes, List [B root, B key, List []])])
      , ("the root as an integer", [(pexcludes, List [I 5, B key, proof])])
      , ("no proof element", [(pexcludes, List [B root, B key])])
      , ("an empty redeemer list", [(pexcludes, List [])])
      , ("a redeemer that is no list", [(pexcludes, Constr 0 [B root, B key, proof])])
      , ("no withdrawal", [])
      , ("the claim under another script's withdrawal", [(rewarding otherScript, claim)])
      , ("the claim under a mint of the script's hash", [(Minting (CurrencySymbol (Builtins.toBuiltin pexcludesHash)), claim)])
      ]
  ]
  where
    root = BS.replicate 32 0x0e
    key = "key"
    proof = List [Constr 0 [I 0, B (BS.replicate 128 0x33)], Constr 2 [I 1, B (BS.replicate 32 0x44), B (BS.replicate 32 0x55)]]
    claim = List [B root, B key, proof]
    rewarding = Rewarding . ScriptCredential . ScriptHash . Builtins.toBuiltin
    pexcludes = rewarding pexcludesHash
    withRedeemers rs =
      emptyTx
        { withdrawals = [(c, 0) | (Rewarding c, _) <- rs]
        , mint = [(cs, TokenName "m", 1) | (Minting cs, _) <- rs]
        , redeemers = rs
        }

-- require_completed_fraud_witness -----------------------------------------------------

queuePolicy :: CurrencySymbol
queuePolicy = listPolicy

-- | A @StateQueueNode@ with the given commit time and completed proof.
nodeD :: Integer -> Maybe ByteString -> Data
nodeD blockTime proven =
  Constr
    0
    [ Constr 0 (replicate 9 (B (BS.replicate 32 0)) <> replicate 14 (I 0) <> [B (BS.replicate 28 0), B (BS.replicate 28 0), I 1])
    , I blockTime
    , B "commitment"
    , Constr 1 []
    , maybe (Constr 1 []) (\name -> Constr 0 [B name]) proven
    ]

data Witness = RecordedOutput Integer | PreviouslyRecorded Integer

{- | The model. The node is read first and must record a proof; then the range
must be closed and short; the rest is the verdict. Aiken also asks for a
recorded name of 32 bytes, which the terminal name's length and the two
comparisons with the header hash already give; the model leaves it out so that
the cases show it.
-}
witnessModel :: ByteString -> Witness -> [Element] -> [Element] -> Range -> Maybe Bool
witnessModel terminal witness outs refs range = do
  (element, newlyRecorded) <- case witness of
    RecordedOutput i -> (\e -> (e, True)) <$> at outs i
    PreviouslyRecorded i -> (\e -> (e, False)) <$> at refs i
  (Just headerHash, node, _) <- elementModel queuePolicy "MIDGARD_CONFIRMED_STATE" "MBLC" element
  (blockTime, Just recorded) <- case node of
    Constr 0 [_, I t, _, _, Constr 0 [B name]] -> Just (t, Just name)
    Constr 0 [_, I t, _, _, _] -> Just (t, Nothing)
    _ -> Nothing
  (lower, upper) <- closedModel 480_000 range
  pure $
    BS.length terminal == 32
      && BS.drop 4 terminal == headerHash
      && BS.drop 4 recorded == headerHash
      && (not newlyRecorded || recorded == terminal)
      && blockTime < lower
      && upper < blockTime + 900_000

witnessCases :: [TxCase]
witnessCases =
  [ TxCase
    what
    emptyTx {outputs = elementOut <$> outs, referenceInputs = zipWith refInput [0 ..] (elementOut <$> refs), validRange = rangeOf range}
    [B (bytesOf queuePolicy), B terminal, witnessD witness]
    (boolD <$> witnessModel terminal witness outs refs range)
  | (what, terminal, witness, outs, refs, range) <-
      [ ("recorded by this transaction", proofA, RecordedOutput 0, [block (Just proofA)], [], good)
      , ("recorded in the second output", proofA, RecordedOutput 1, [block' 0x0a Nothing, block (Just proofA)], [], good)
      , ("recorded before, by the same proof", proofA, PreviouslyRecorded 0, [], [block (Just proofA)], good)
      , ("recorded before, by a proof of another category", proofA, PreviouslyRecorded 0, [], [block (Just proofB)], good)
      , ("recorded before, in the second reference input", proofA, PreviouslyRecorded 1, [], [block' 0x0a Nothing, block (Just proofB)], good)
      , ("this transaction records a proof of another category", proofA, RecordedOutput 0, [block (Just proofB)], [], good)
      , ("the terminal proof names another header", "\x00\x00\x00\x01" <> BS.replicate 28 0x0c, PreviouslyRecorded 0, [], [block (Just proofA)], good)
      , ("the recorded proof names another header", proofA, PreviouslyRecorded 0, [], [block (Just ("\x00\x00\x00\x01" <> BS.replicate 28 0x0c))], good)
      , ("a terminal proof name of 31 bytes over a 27-byte header", short, PreviouslyRecorded 0, [], [shortBlock (Just short)], good)
      , ("a terminal proof name of 33 bytes over a 29-byte header", long, RecordedOutput 0, [longBlock (Just long)], [], good)
      , ("a recorded proof name of 3 bytes", proofA, PreviouslyRecorded 0, [], [block (Just "abc")], good)
      , ("an empty terminal proof name", "", PreviouslyRecorded 0, [], [block (Just proofA)], good)
      , ("the range starts one millisecond after the commit", proofA, RecordedOutput 0, [block (Just proofA)], [], closed (t + 1) (t + 2))
      , ("the range starts at the commit", proofA, RecordedOutput 0, [block (Just proofA)], [], closed t (t + 2))
      , ("the range starts after the commit by an exclusive bound at it", proofA, RecordedOutput 0, [block (Just proofA)], [], ((At t, False), (At (t + 2), True)))
      , ("the range ends one millisecond before maturity", proofA, RecordedOutput 0, [block (Just proofA)], [], closed (t + 800_000) (t + 899_999))
      , ("the range ends at maturity", proofA, RecordedOutput 0, [block (Just proofA)], [], closed (t + 800_000) (t + 900_000))
      , ("the range ends before maturity by an exclusive bound at it", proofA, RecordedOutput 0, [block (Just proofA)], [], ((At (t + 800_000), True), (At (t + 900_000), False)))
      , ("the range is before the commit", proofA, PreviouslyRecorded 0, [], [block (Just proofA)], closed (t - 10) (t - 1))
      , ("a range of the maximum length", proofA, PreviouslyRecorded 0, [], [block (Just proofA)], closed (t + 1) (t + 480_001))
      , ("a range one millisecond too long", proofA, PreviouslyRecorded 0, [], [block (Just proofA)], closed (t + 1) (t + 480_002))
      , ("no upper bound", proofA, PreviouslyRecorded 0, [], [block (Just proofA)], ((At (t + 1), True), (PlusInf, True)))
      , ("no lower bound", proofA, PreviouslyRecorded 0, [], [block (Just proofA)], ((MinusInf, True), (At (t + 2), True)))
      , ("an empty range", proofA, PreviouslyRecorded 0, [], [block (Just proofA)], closed (t + 2) (t + 2))
      , ("no upper bound, under a terminal proof of another header", "\x00\x00\x00\x01" <> BS.replicate 28 0x0c, PreviouslyRecorded 0, [], [block (Just proofA)], ((At (t + 1), True), (PlusInf, True)))
      , ("no lower bound, under a recorded proof of another category", proofA, RecordedOutput 0, [block (Just proofB)], [], ((MinusInf, True), (At (t + 2), True)))
      , ("a node without a recorded proof", proofA, RecordedOutput 0, [block Nothing], [], good)
      , ("a node without a recorded proof, referenced", proofA, PreviouslyRecorded 0, [], [block Nothing], good)
      , ("the confirmed state", proofA, PreviouslyRecorded 0, [], [Element [(queuePolicy, "MIDGARD_CONFIRMED_STATE", 1)] (Just (ElementDatum True (I 0) (Just header)))], good)
      , ("a node of another policy", proofA, PreviouslyRecorded 0, [], [Element [(otherPolicy, "MBLC" <> header, 1)] (Just (ElementDatum False (nodeD t (Just proofA)) Nothing))], good)
      , ("a node under another prefix", proofA, RecordedOutput 0, [Element [(queuePolicy, "MBLK" <> header, 1)] (Just (ElementDatum False (nodeD t (Just proofA)) Nothing))], [], good)
      , ("a node without a datum", proofA, RecordedOutput 0, [Element [(queuePolicy, "MBLC" <> header, 1)] Nothing], [], good)
      , ("two of the node's token", proofA, RecordedOutput 0, [Element [(queuePolicy, "MBLC" <> header, 2)] (Just (ElementDatum False (nodeD t (Just proofA)) Nothing))], [], good)
      , ("an output index past the outputs", proofA, RecordedOutput 1, [block (Just proofA)], [], good)
      , ("a negative output index", proofA, RecordedOutput (-1), [block (Just proofA)], [], good)
      , ("a negative reference input index", proofA, PreviouslyRecorded (-1), [], [block (Just proofA)], good)
      , ("a reference input index past the reference inputs", proofA, PreviouslyRecorded 1, [], [block (Just proofA)], good)
      , ("an output witness for a node that is only referenced", proofA, RecordedOutput 0, [], [block (Just proofA)], good)
      , ("a reference witness for a node that is only an output", proofA, PreviouslyRecorded 0, [block (Just proofA)], [], good)
      ]
  ]
  where
    t = 1_000_000
    header = BS.replicate 28 0x0b
    proofA = "\x00\x00\x00\x01" <> header
    proofB = "\x00\x00\x00\x02" <> header
    short = "\x00\x00\x00\x01" <> BS.replicate 27 0x0b
    long = "\x00\x00\x00\x01" <> BS.replicate 29 0x0b
    closed lo hi = ((At lo, True), (At hi, True))
    good = closed (t + 1) (t + 100)
    blockNamed name proven = Element [(queuePolicy, name, 1)] (Just (ElementDatum False (nodeD t proven) Nothing))
    block = blockNamed ("MBLC" <> header)
    block' key = blockNamed ("MBLC" <> BS.replicate 28 key)
    shortBlock = blockNamed ("MBLC" <> BS.replicate 27 0x0b)
    -- An asset name holds at most 32 bytes; the ledger cannot make this one, the model and both builds can read it.
    longBlock = blockNamed ("MBLC" <> BS.replicate 29 0x0b)
    witnessD = \case
      RecordedOutput i -> Constr 0 [I i]
      PreviouslyRecorded i -> Constr 1 [I i]

-- The suite ---------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fraud-proof helpers"
    [ testGroup
        "ported: Midgard.FaultProof.Common"
        [ run "common_utils.serialise_and_hash_28" (plam $ \a -> bytesOut (phash28 (pat 0 a))) (hashCases golden28 blake224)
        , run "common_utils.serialise_and_hash_32" (plam $ \a -> bytesOut (phash32 (pat 0 a))) (hashCases golden32 blake256)
        , run "common_utils.verify_hash_28" (plam $ \a -> boolOut (pverifyHash28 (pat 0 a) (str 1 a))) verifyCases
        , probeWith
            ledger
            "common_utils.plutarch_pexcludes_raw.mint"
            (ofTransaction $ \info a -> boolOut (pexcludesNonMembership preprodTesting (str 0 a) (str 1 a) (pat 2 a) (pasMap # pat txRedeemers info)))
            (txCases pexcludesCases)
        , run "ledger_state.protocol_version_v1" (plam $ \_ -> intOut (pconstant protocolVersionV1)) [ProbeCase "the constant" [] (Returns (I 1))]
        , run "ledger_state.transition_step_schema_version_v1" (plam $ \_ -> intOut (pconstant transitionStepSchemaVersionV1)) [ProbeCase "the constant" [] (Returns (I 1))]
        , run "ledger_state.transition_step_v1_is_valid" (plam $ \a -> boolOut (ptransitionStepIsValid (pat 0 a))) stepCases
        , probeWith
            ledger
            "state_queue.require_completed_fraud_witness.mint"
            ( ofTransaction $ \info a ->
                boolOut $
                  plet (str 1 a) $ \terminal ->
                    prequireCompletedFraudWitness
                      preprodTesting
                      (str 0 a)
                      terminal
                      (pat 2 a)
                      (pasList # pat txOutputs info)
                      (pasList # pat txReferenceInputs info)
                      (pat txValidRange info)
            )
            (txCases witnessCases)
        ]
    , testGroup
        "already in the library, under another name"
        [ run
            "common_utils.bounded_validity_range"
            ( plam $ \a ->
                plet (int 1 a) $ \m ->
                  foldr
                    (\known rest -> pif (m #== pconstant known) (pclosedBounds known (pat 0 a) pairOut) rest)
                    perror
                    boundedLengths
            )
            boundedCases
        , run "common_utils.short_validity_range" (plam $ \a -> pclosedBounds preprodTesting.maxValidityRangeLength (pat 0 a) pairOut) shortCases
        , run "common_utils.lower_bound_of_interval" (plam $ \a -> intOut (plowerBound (pat 0 a))) lowerCases
        , run "common_utils.verification_key_hash" (plam $ \a -> bytesOut (pblake2b_224 # str 0 a)) keyHashCases
        , run "fraud_proof.asset_name_to_header_hash" (plam $ \a -> bytesOut (pnodeKey 4 (str 0 a))) headerHashCases
        , run
            "ledger_state.block_maturity_duration_v1"
            (plam $ \_ -> intOut (pconstant preprodTesting.blockMaturityDurationV1))
            [ProbeCase "the constant of env/testnet.ak" [] (Returns (I 900_000))]
        , probeWith
            ledger
            "operator_directory.not_a_member_of_active.mint"
            (ofTransaction $ \info a -> boolOut (pnotMember 4 # str 2 a # activeRoot # activePrefix # str 0 a # (pasList # pat txReferenceInputs info) # int 1 a))
            (txCases (notMemberCases "MIDGARD_ACTIVE_OPERATORS" "MACT" "MRET"))
        , probeWith
            ledger
            "operator_directory.not_a_member_of_retired.mint"
            (ofTransaction $ \info a -> boolOut (pnotMember 4 # str 2 a # retiredRoot # retiredPrefix # str 0 a # (pasList # pat txReferenceInputs info) # int 1 a))
            (txCases (notMemberCases "MIDGARD_RETIRED_OPERATORS" "MRET" "MACT"))
        ]
    , testGroup
        "sizes"
        [ sizeOf "pexcludesNonMembership" (plam $ \a -> boolOut (pexcludesNonMembership preprodTesting (str 0 a) (str 1 a) (pat 2 a) (pasMap # pat 3 a)))
        , sizeOf
            "prequireCompletedFraudWitness"
            ( plam $ \a ->
                boolOut $
                  plet (str 1 a) $ \terminal ->
                    prequireCompletedFraudWitness preprodTesting (str 0 a) terminal (pat 2 a) (pasList # pat 3 a) (pasList # pat 4 a) (pat 5 a)
            )
        , sizeOf "pnotMember, active" (plam $ \a -> boolOut (pnotMember 4 # str 2 a # activeRoot # activePrefix # str 0 a # (pasList # pat 3 a) # int 1 a))
        ]
    ]
  where
    run :: Text -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [ProbeCase] -> TestTree
    run function = probe ledger (function <> ".mint")
