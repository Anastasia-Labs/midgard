module Validators.FaultProofs.L2TxMistag (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Data.Word (Word8)
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum, withThread)

-- Bytes -----------------------------------------------------------------------

hash28 :: Word8 -> BS.ByteString
hash28 = bytes 28

blake :: BS.ByteString -> BS.ByteString
blake = fromBuiltin . Builtins.blake2b_256 . toBuiltin

serialise :: Data -> BS.ByteString
serialise = fromBuiltin . Builtins.serialiseData . dataToBuiltinData

-- Parameters and scripts ------------------------------------------------------

step02Hash, hubHash, sqHash, otherSqHash, ownScript, otherScript :: BS.ByteString
step02Hash = hash28 0x52
hubHash = hash28 0x11
sqHash = hash28 0x22
otherSqHash = hash28 0x23
ownScript = hash28 0x5c
otherScript = hash28 0x5d

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

-- | Blueprint order: step 2's script hash, the thread policy, the hub oracle.
stepParams :: CurrencySymbol -> [Data]
stepParams (CurrencySymbol thread) = [B step02Hash, B (fromBuiltin thread), B hubHash]

cs :: BS.ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tn :: BS.ByteString -> TokenName
tn = TokenName . toBuiltin

scriptCredential :: BS.ByteString -> Credential
scriptCredential = ScriptCredential . ScriptHash . toBuiltin

scriptAddress :: BS.ByteString -> Address
scriptAddress h = Address (scriptCredential h) Nothing

phasCredential, chunkCredential, otherCredential :: Credential
phasCredential = scriptCredential preprodTesting.phasValidatorHash
chunkCredential = scriptCredential preprodTesting.mpfChunkedVerifyValidatorHash
otherCredential = scriptCredential (hash28 0x01)

-- The native transaction ------------------------------------------------------

h32 :: BS.ByteString -> BS.ByteString
h32 b = "\x58\x20" <> b

-- | A compact body: three hashes, the fee, two validity bounds, five hashes, network 0.
bodyWith :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
bodyWith fee start end =
  "\x8c" <> foldMap (h32 . bytes 32) [0x31, 0x32, 0x33] <> fee <> start <> end <> foldMap (h32 . bytes 32) [0x34 .. 0x38] <> "\x00"

defaultBody :: BS.ByteString
defaultBody = bodyWith "\x18\xc8" "\x20" "\x20"

witness :: BS.ByteString
witness = "\x83" <> foldMap (h32 . bytes 32) [0x41, 0x42, 0x43]

lengths0 :: BS.ByteString
lengths0 = "\x89" <> BS.replicate 9 0

-- | A proof source and the tx-id the leaf is keyed by.
data Leaf = Leaf {leafId :: BS.ByteString, compact :: BS.ByteString, witnessSet :: BS.ByteString, lengths :: BS.ByteString}

txIdOf :: BS.ByteString -> BS.ByteString
txIdOf body = blake ("MidgardNativeTxBodyV1\x01" <> body)

-- | A normal source with the given body, committed witness set and validity code.
leafWith :: BS.ByteString -> BS.ByteString -> Word8 -> Leaf
leafWith body committedWitness code =
  Leaf (txIdOf body) ("\x84\x01" <> body <> h32 (blake committedWitness) <> BS.singleton code) committedWitness lengths0

mistagged, honest :: Leaf
mistagged = leafWith defaultBody witness 1
honest = leafWith defaultBody witness 0

-- | The leaf value: the canonical CBOR of `L2TransactionSourceV1`.
sourceOf :: Leaf -> BS.ByteString
sourceOf l = serialise (Constr 0 [B l.leafId, Constr 0 [B l.compact, B l.witnessSet, B l.lengths]])

-- The block ---------------------------------------------------------------------

emptyRoot :: BS.ByteString
emptyRoot = blake ""

countedRoot :: BS.ByteString -> Integer -> BS.ByteString
countedRoot r n
  | n == 0 && r == emptyRoot = emptyRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialise (Constr 2 []) <> r <> serialise (I n))

headerHash :: BS.ByteString
headerHash = bytes 28 0x5a

-- | A thread token's name: a category id, then the disputed header's hash.
threadName :: BS.ByteString
threadName = BS.pack [0, 0, 0, 7] <> headerHash

t0 :: Integer
t0 = 1_700_000_000_000

-- | A HeaderV1 with the given transactions root and count.
headerWith :: BS.ByteString -> Integer -> [Data]
headerWith committed count =
  replicate 4 r31
    <> [B committed]
    <> replicate 4 r31
    <> fmap I [1, 0, count, 0, 1, 2, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
    <> [B (hash28 0x0a), B (hash28 0x0c), I 1]
  where
    r31 = B (bytes 32 0x31)

-- | A state-queue element: node (1) or root (0), with the node's data.
element :: Integer -> [Data] -> Data
element tag header = Constr 0 [Constr tag [Constr 0 [Constr 0 header, I t0, B (bytes 32 0xdc), none, none]], none]

hubRef, blockRef :: TxOutRef
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0

hubFields :: BS.ByteString -> [Data]
hubFields sq =
  fmap B [misc, misc, misc, misc, sq, misc, misc, misc, misc, misc]
    <> replicate 11 (toData (scriptAddress misc))
    <> [B misc, B misc, toData (scriptAddress misc)]
  where
    misc = hash28 0x58

hubOut :: BS.ByteString -> [(CurrencySymbol, TokenName, Integer)] -> Data -> TxOut
hubOut at assets d = TxOut (scriptAddress at) (value 2_000_000 assets) (inline d) Nothing

hubIn :: TxInInfo
hubIn = TxInInfo hubRef (hubOut hubHash [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)] (Constr 0 (hubFields sqHash)))

blockOut :: BS.ByteString -> BS.ByteString -> Data -> TxOut
blockOut policy name d = TxOut (scriptAddress policy) (value 2_000_000 [(cs policy, tn name, 1)]) (inline d) Nothing

blockIn :: Data -> TxInInfo
blockIn = TxInInfo blockRef . blockOut sqHash ("MBLC" <> headerHash)

-- The thread --------------------------------------------------------------------

-- | Step 2's state.
stateOf :: BS.ByteString -> Integer -> Data
stateOf txId code = Constr 0 [B txId, I code]

threadLovelace :: Integer
threadLovelace = 5_000_000

threadOut :: BS.ByteString -> Integer -> [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxOut
threadOut at lovelace assets d = TxOut (scriptAddress at) (value lovelace assets) d Nothing

token :: [(CurrencySymbol, TokenName, Integer)]
token = [(threadCs, tn threadName, 1)]

threadIn :: Data -> TxInInfo
threadIn d = TxInInfo ownRef (threadOut ownScript threadLovelace token (inline d))

-- | The continued thread at step 2 with the given datum.
nextOut :: Data -> TxOut
nextOut d = threadOut step02Hash threadLovelace token (inline d)

-- Scenarios -------------------------------------------------------------------

proof :: Data
proof = List [Constr 0 [I 0, B (bytes 128 0x0b)]]

chunks :: Data
chunks = List [I 0, I 1]

-- | What a Continue transaction is built from.
data Scenario = Scenario
  { leaf :: Leaf
  , source :: BS.ByteString
  , root :: BS.ByteString
  , header :: [Data]
  , written :: Data
  }

scenarioOf :: Leaf -> Scenario
scenarioOf l = Scenario l (sourceOf l) phasRoot (headerWith (countedRoot phasRoot 3) 3) (stepDatum (some (stateOf l.leafId 1)))

phasRoot :: BS.ByteString
phasRoot = bytes 32 0x7a

base :: Scenario
base = scenarioOf mistagged

-- | The phas withdrawal's redeemer: root, key and value bytes, proof.
phasRedeemer :: Scenario -> Data
phasRedeemer sc = List [B sc.root, B sc.leaf.leafId, B sc.source, proof]

-- | The chunked verifier's redeemer.
claimOf :: Scenario -> Data
claimOf sc = Constr 0 [Constr 0 [], B sc.root, B sc.leaf.leafId, B (blake sc.source), chunks]

txOf :: Scenario -> Tx
txOf sc =
  emptyTx
    { inputs = [threadIn (stepDatum none)]
    , referenceInputs = [hubIn, blockIn (element 1 sc.header)]
    , outputs = [nextOut sc.written]
    , signatories = [prover]
    , withdrawals = [(phasCredential, 0)]
    , redeemers = [(Rewarding phasCredential, phasRedeemer sc)]
    }

-- | The membership through the chunked verifier instead of phas.
publishedTx :: Scenario -> Tx -> Tx
publishedTx sc tx =
  tx
    { withdrawals = [(chunkCredential, 0)]
    , redeemers = (Rewarding chunkCredential, claimOf sc) : [r | r@(p, _) <- tx.redeemers, p /= Rewarding phasCredential]
    }

-- | The step's Continue arguments.
data Args = Args
  { route :: Integer
  , inputIndex :: Integer
  , outputIndex :: Integer
  , hubIndex :: Integer
  , nodeIndex :: Integer
  , nativeTxId :: BS.ByteString
  , leafValue :: BS.ByteString
  , rawRoot :: BS.ByteString
  , opening :: Data
  , more :: [Data]
  }

position :: Eq a => a -> [a] -> Integer
position x xs = maybe 0 toInteger (elemIndex x xs)

argsOf :: Scenario -> Tx -> Args
argsOf sc tx =
  Args
    { route = 0
    , inputIndex = position ownRef (txInInfoOutRef <$> txInfoInputs info)
    , outputIndex = maybe 0 toInteger (findIndex (\o -> txOutAddress o == scriptAddress step02Hash) tx.outputs)
    , hubIndex = position hubRef (txInInfoOutRef <$> txInfoReferenceInputs info)
    , nodeIndex = position blockRef (txInInfoOutRef <$> txInfoReferenceInputs info)
    , nativeTxId = sc.leaf.leafId
    , leafValue = sc.source
    , rawRoot = sc.root
    , opening = proof
    , more = []
    }
  where
    info = txInfo tx

argsData :: Args -> Data
argsData a =
  Constr
    1
    [ Constr
        a.route
        [ Constr 0 $
            [I a.inputIndex, I a.outputIndex, I a.hubIndex, I a.nodeIndex, B a.nativeTxId, B a.leafValue, B a.rawRoot, a.opening] <> a.more
        ]
    ]

published :: Args -> Args
published a = a {route = 1, opening = chunks}

-- | A Continue case: the scenario's transaction, edited, and its arguments, edited.
caseWith :: String -> Expect -> Scenario -> (Tx -> Tx) -> (Args -> Args) -> Case
caseWith label expect sc editTx editArgs = raw label expect tx (argsData (editArgs (argsOf sc tx)))
  where
    tx = editTx (txOf sc)

raw :: String -> Expect -> Tx -> Data -> Case
raw label expect tx redeemer =
  Case
    { name = label
    , params = stepParams threadCs
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
    , expect
    }

continue :: String -> Expect -> (Tx -> Tx) -> Case
continue label expect editTx = caseWith label expect base editTx id

continueArgs :: String -> Expect -> (Args -> Args) -> Case
continueArgs label expect = caseWith label expect base id

-- | A scenario whose leaf, source, root and header the case changes together.
scenario :: String -> Expect -> Scenario -> Case
scenario label expect sc = caseWith label expect sc id id

viaChunks :: String -> Expect -> Scenario -> (Tx -> Tx) -> (Args -> Args) -> Case
viaChunks label expect sc editTx editArgs = caseWith label expect sc (editTx . publishedTx sc) (editArgs . published)

withRedeemer :: ScriptPurpose -> Data -> Tx -> Tx
withRedeemer purpose d tx = tx {redeemers = (purpose, d) : [r | r@(p, _) <- tx.redeemers, p /= purpose]}

withOutput :: TxOut -> Tx -> Tx
withOutput o tx = tx {outputs = [o]}

withNode :: TxInInfo -> Tx -> Tx
withNode b tx = tx {referenceInputs = hubIn : [b]}

withHub :: TxInInfo -> Tx -> Tx
withHub h tx = tx {referenceInputs = [h, blockIn (element 1 base.header)]}

-- | The leaf of the scenario replaced, everything else rebuilt to match.
withLeaf :: Leaf -> Scenario
withLeaf = scenarioOf

-- | A source of given bytes for the base leaf.
withSource :: BS.ByteString -> Scenario
withSource s = base {source = s}

-- Cases -----------------------------------------------------------------------

accepting :: [Case]
accepting =
  [ continue "continue: a committed code-1 leaf" Accept id
  , viaChunks "continue: published chunk carriage" Accept base id id
  , scenario "continue: a compact of exactly five chunks" Accept (withLeaf fiveChunks)
  , scenario "continue: an eight-byte fee and small bounds" Accept (withLeaf (leafWith (bodyWith "\x1b\x00\x00\x00\x01\x00\x00\x00\x00" "\x00" "\x17") witness 1))
  , scenario
      "continue: wide field preimage lengths"
      Accept
      (withLeaf mistagged {lengths = "\x89\x18\x40\x19\x01\x00\x1a\x00\x01\x00\x00\x1b\x00\x00\x00\x01\x00\x00\x00\x00" <> BS.replicate 5 0})
  , -- 64 bytes, the longest string `serialiseData` writes definite (`58 40`).
    scenario "continue: field preimage lengths of 64 bytes" Accept (withLeaf lengths64)
  , scenario "continue: an empty block's sentinel root" Accept base {root = emptyRoot, header = headerWith emptyRoot 0}
  , scenario "continue: a block of 30 transactions" Accept base {header = headerWith (countedRoot phasRoot 30) 30}
  , scenario "continue: a block of 300 transactions" Accept base {header = headerWith (countedRoot phasRoot 300) 300}
  , scenario "continue: a block of 70,000 transactions" Accept base {header = headerWith (countedRoot phasRoot 70_000) 70_000}
  , continue "continue: the spent state is None with a field" Accept (withThread (threadOut ownScript threadLovelace token (inline (stepDatum (Constr 1 [I 5])))))
  , continue "continue: phas redeemer with a fifth element" Accept (withRedeemer (Rewarding phasCredential) (List [B base.root, B mistagged.leafId, B base.source, proof, I 9]))
  ]

-- | Each side of the widths `cbor.serialise` gives the transaction count.
countWidths :: [Case]
countWidths =
  [ scenario ("continue: a block of " <> show n <> " transactions") Accept base {header = headerWith (countedRoot phasRoot n) n}
  | n <- [23, 24, 255, 256, 65_535, 65_536]
  ]

-- | The continued thread, the value rule, the mover and the spent thread.
skeleton :: [Case]
skeleton =
  continueCases "continue" (stepParams threadCs) threadCs threadName (txOf base) $ \edit tx ->
    let a = argsOf base tx
        (i, o) = edit (a.inputIndex, a.outputIndex)
     in argsData a {inputIndex = i, outputIndex = o}

-- | The step's own predicate and the state it writes.
predicate :: [Case]
predicate =
  [ scenario "continue: an honest code-0 leaf" Reject (scenarioOf honest) {written = stepDatum (some (stateOf honest.leafId 0))}
  , continue "continue: the forwarded code is 0" Reject (withOutput (nextOut (stepDatum (some (stateOf mistagged.leafId 0)))))
  , continue "continue: the forwarded code is 2" Reject (withOutput (nextOut (stepDatum (some (stateOf mistagged.leafId 2)))))
  , continue "continue: the forwarded id is another" Reject (withOutput (nextOut (stepDatum (some (stateOf (bytes 32 0xee) 1)))))
  , continue "continue: the state has a third field" Reject (withOutput (nextOut (stepDatum (some (Constr 0 [B mistagged.leafId, I 1, I 9])))))
  , continue "continue: the state without the code" Reject (withOutput (nextOut (stepDatum (some (Constr 0 [B mistagged.leafId])))))
  , continue "continue: the state under constructor 1" Reject (withOutput (nextOut (stepDatum (some (Constr 1 [B mistagged.leafId, I 1])))))
  , continue "continue: the forwarded code is bytes" Reject (withOutput (nextOut (stepDatum (some (Constr 0 [B mistagged.leafId, B "\x01"])))))
  , continue "continue: the spent thread already has a state" Reject (withThread (threadOut ownScript threadLovelace token (inline (stepDatum (some (I 0))))))
  ]

-- | The leaf: its source, its compact and the proof source around it.
leafCases :: [Case]
leafCases =
  [ scenario "continue: a validity code of 2" Reject (withLeaf (leafWith defaultBody witness 2))
  , scenario "continue: a forced envelope" Reject (withLeaf mistagged {compact = "\x83\x01" <> defaultBody <> h32 (blake witness)})
  , scenario "continue: the compact has a trailing byte" Reject (withLeaf mistagged {compact = mistagged.compact <> "\x00"})
  , scenario "continue: the source names another tx-id" Reject base {source = sourceOf mistagged {leafId = bytes 32 0xee}}
  , caseWith "continue: the argument names another tx-id" Reject (withLeaf mistagged {leafId = bytes 32 0xee}) id id
  , scenario "continue: the witness set is not the committed one" Reject (withLeaf mistagged {witnessSet = "\x83" <> foldMap (h32 . bytes 32) [0x41, 0x42, 0x44]})
  , -- Its hash is committed, so only the decoder refuses it.
    scenario "continue: a committed witness set of two hashes" Reject (withLeaf (leafWith defaultBody (BS.take 69 witness) 1))
  , scenario "continue: eight field preimage lengths" Reject (withLeaf mistagged {lengths = BS.take 9 lengths0})
  , scenario "continue: a non-minimal field preimage length" Reject (withLeaf mistagged {lengths = "\x89\x18\x05" <> BS.replicate 8 0})
  , scenario "continue: a two-byte field preimage length below 256" Reject (withLeaf mistagged {lengths = "\x89\x19\x00\x05" <> BS.replicate 8 0})
  , scenario "continue: a four-byte field preimage length below 65,536" Reject (withLeaf mistagged {lengths = "\x89\x1a\x00\x00\x01\x00" <> BS.replicate 8 0})
  , scenario "continue: an eight-byte field preimage length below 2^32" Reject (withLeaf mistagged {lengths = "\x89\x1b\x00\x00\x00\x00\x00\x01\x00\x00" <> BS.replicate 8 0})
  , scenario "continue: a field preimage length under head 1c" Reject (withLeaf mistagged {lengths = "\x89\x1c" <> BS.replicate 8 0})
  , scenario "continue: a negative field preimage length" Reject (withLeaf mistagged {lengths = "\x89\x20" <> BS.replicate 8 0})
  , scenario "continue: a field preimage length that is a byte string" Reject (withLeaf mistagged {lengths = "\x89\x40" <> BS.replicate 8 0})
  , scenario "continue: field preimage lengths under another head" Reject (withLeaf mistagged {lengths = "\x8a" <> BS.replicate 10 0})
  , scenario "continue: field preimage lengths with a trailing byte" Reject (withLeaf mistagged {lengths = lengths0 <> "\x00"})
  , scenario "continue: the source has a trailing byte" Reject (withSource (sourceOf mistagged <> "\x00"))
  , scenario "continue: the source's compact is definite" Reject (withSource (spelled (definite mistagged.compact)))
  , scenario "continue: the source's compact in 32-byte chunks" Reject (withSource (spelled (chunked 32 mistagged.compact)))
  , scenario "continue: the source's compact with an empty last chunk" Reject (withSource (spelled ("\x5f" <> foldMap (\c -> serialise (B c)) (splitEvery 64 mistagged.compact) <> "\x40\xff")))
  , -- Five full chunks, so only the empty one is wrong.
    scenario
      "continue: an empty chunk after the compact's five"
      Reject
      (withLeaf fiveChunks) {source = spelledSource fiveChunks ("\x5f" <> foldMap (serialise . B) (splitEvery 64 fiveChunks.compact) <> "\x40\xff") (serialise (B witness)) (serialise (B lengths0))}
  , scenario
      "continue: 64 bytes of field preimage lengths as one chunk"
      Reject
      (withLeaf lengths64) {source = spelledSource lengths64 (serialise (B lengths64.compact)) (serialise (B witness)) ("\x5f\x58\x40" <> lengths64.lengths <> "\xff")}
  , scenario
      "continue: the source's field preimage lengths under a two-byte head"
      Reject
      (withSource (spelledSource mistagged (serialise (B mistagged.compact)) (serialise (B witness)) ("\x58\x0a" <> lengths0)))
  , scenario "continue: the source's lists are definite" Reject (withSource definiteLists)
  , scenario "continue: the source's record has a fourth field" Reject (withSource (serialise (Constr 0 [B mistagged.leafId, Constr 0 [B mistagged.compact, B mistagged.witnessSet, B mistagged.lengths, I 0]])))
  , scenario "continue: the source under constructor 1" Reject (withSource (serialise (Constr 1 [B mistagged.leafId, Constr 0 [B mistagged.compact, B mistagged.witnessSet, B mistagged.lengths]])))
  ]
  where
    -- The source with the compact spelled as given, the rest as serialiseData writes it.
    spelled compactBytes = spelledSource mistagged compactBytes (serialise (B mistagged.witnessSet)) (serialise (B mistagged.lengths))
    definite b = "\x59" <> BS.pack [fromIntegral (BS.length b `div` 256), fromIntegral (BS.length b `mod` 256)] <> b
    chunked n b = "\x5f" <> foldMap (\c -> serialise (B c)) (splitEvery n b) <> "\xff"
    definiteLists =
      "\xd8\x79\x82" <> serialise (B mistagged.leafId) <> "\xd8\x79\x83" <> serialise (B mistagged.compact) <> serialise (B mistagged.witnessSet) <> serialise (B mistagged.lengths)

-- | A leaf's source with its three byte strings spelled as given, the rest as serialiseData writes it.
spelledSource :: Leaf -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
spelledSource l compactBytes witnessBytes lengthBytes =
  "\xd8\x79\x9f" <> serialise (B l.leafId) <> "\xd8\x79\x9f" <> compactBytes <> witnessBytes <> lengthBytes <> "\xff\xff"

-- | A compact of 320 bytes: five full chunks.
fiveChunks :: Leaf
fiveChunks = leafWith (bodyWith "\x1a\x00\x01\x00\x00" "\x19\x01\x00" "\x20") witness 1

-- | Field preimage lengths of 64 bytes: six eight-byte values and three two-byte ones.
lengths64 :: Leaf
lengths64 = mistagged {lengths = "\x89" <> mconcat (replicate 6 "\x1b\x00\x00\x00\x01\x00\x00\x00\x00") <> mconcat (replicate 3 "\x19\x01\x00")}

splitEvery :: Int -> BS.ByteString -> [BS.ByteString]
splitEvery n b
  | BS.null b = []
  | otherwise = BS.take n b : splitEvery n (BS.drop n b)

-- | The block: the hub, the node and the counted root.
blockCases :: [Case]
blockCases =
  [ scenario "continue: a forged raw root" Reject base {root = bytes 32 0x40}
  , scenario "continue: the header counts another number" Reject base {header = headerWith (countedRoot phasRoot 3) 4}
  , scenario "continue: the sentinel root with a count" Reject base {root = emptyRoot, header = headerWith emptyRoot 1}
  , continue "continue: the node is of another block" Reject (withNode (TxInInfo blockRef (blockOut sqHash ("MBLC" <> bytes 28 0x5b) (element 1 base.header))))
  , continue "continue: the node's name has another prefix" Reject (withNode (TxInInfo blockRef (blockOut sqHash ("XXXX" <> headerHash) (element 1 base.header))))
  , continue "continue: the node is under another policy" Reject (withNode (TxInInfo blockRef (blockOut otherSqHash ("MBLC" <> headerHash) (element 1 base.header))))
  , continue "continue: the node is a root" Reject (withNode (TxInInfo blockRef (blockOut sqHash ("MBLC" <> headerHash) (element 0 base.header))))
  , continue "continue: the hub names another state queue" Reject (withHub (TxInInfo hubRef (hubOut hubHash [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)] (Constr 0 (hubFields otherSqHash)))))
  , continue "continue: the hub is at another script" Reject (withHub (TxInInfo hubRef (hubOut otherScript [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)] (Constr 0 (hubFields sqHash)))))
  , continue "continue: the hub holds another token" Reject (withHub (TxInInfo hubRef (hubOut hubHash [(cs hubHash, tn "MIDGARD_HUB", 1)] (Constr 0 (hubFields sqHash)))))
  , continueArgs "continue: hub index names the node" Reject (\a -> a {hubIndex = 1})
  , continueArgs "continue: hub index negative" Reject (\a -> a {hubIndex = -1})
  , continueArgs "continue: node index names the hub" Reject (\a -> a {nodeIndex = 0})
  , continueArgs "continue: node index past the end" Reject (\a -> a {nodeIndex = 2})
  , continueArgs "continue: node index negative" Reject (\a -> a {nodeIndex = -1})
  ]

-- | The membership withdrawal, by either route.
membershipCases :: [Case]
membershipCases =
  [ continue "continue: no phas withdrawal" Reject (\tx -> tx {withdrawals = [], redeemers = []})
  , continue
      "continue: the phas redeemer under another withdrawal"
      Reject
      (\tx -> tx {withdrawals = [(otherCredential, 0)], redeemers = [(Rewarding otherCredential, phasRedeemer base)]})
  , continue "continue: phas over another root" Reject (phas [B (bytes 32 0x40), B mistagged.leafId, B base.source, proof])
  , continue "continue: phas of another key" Reject (phas [B base.root, B (bytes 32 0xee), B base.source, proof])
  , continue "continue: phas of the key's CBOR" Reject (phas [B base.root, B (serialise (B mistagged.leafId)), B base.source, proof])
  , continue "continue: phas of another value" Reject (phas [B base.root, B mistagged.leafId, B (base.source <> "\x00"), proof])
  , continue "continue: phas with another proof" Reject (phas [B base.root, B mistagged.leafId, B base.source, List []])
  , continue "continue: phas redeemer of three elements" Reject (phas [B base.root, B mistagged.leafId, B base.source])
  , viaChunks "continue: chunks without the verifier" Reject base (\tx -> tx {withdrawals = [(phasCredential, 0)], redeemers = [(Rewarding phasCredential, phasRedeemer base)]}) id
  , caseWith "continue: carried proof with only the verifier" Reject base (publishedTx base) id
  , viaChunks "continue: a non-membership claim" Reject base (claim [Constr 1 [], B base.root, B mistagged.leafId, B (blake base.source), chunks]) id
  , viaChunks "continue: the claim's mode has a field" Reject base (claim [Constr 0 [I 0], B base.root, B mistagged.leafId, B (blake base.source), chunks]) id
  , viaChunks "continue: a claim over another root" Reject base (claim [Constr 0 [], B (bytes 32 0x40), B mistagged.leafId, B (blake base.source), chunks]) id
  , viaChunks "continue: a claim of another key" Reject base (claim [Constr 0 [], B base.root, B (bytes 32 0xee), B (blake base.source), chunks]) id
  , viaChunks "continue: a claim of the value unhashed" Reject base (claim [Constr 0 [], B base.root, B mistagged.leafId, B base.source, chunks]) id
  , viaChunks "continue: a claim naming other chunks" Reject base (claim [Constr 0 [], B base.root, B mistagged.leafId, B (blake base.source), List [I 1, I 0]]) id
  , viaChunks "continue: a claim with a sixth field" Reject base (claim [Constr 0 [], B base.root, B mistagged.leafId, B (blake base.source), chunks, I 0]) id
  , viaChunks "continue: a claim under constructor 1" Reject base (\tx -> withRedeemer (Rewarding chunkCredential) (Constr 1 [Constr 0 [], B base.root, B mistagged.leafId, B (blake base.source), chunks]) tx) id
  , continueArgs "continue: a third carriage" Reject (\a -> a {route = 2})
  ]
  where
    phas = withRedeemer (Rewarding phasCredential) . List
    claim fields = withRedeemer (Rewarding chunkCredential) (Constr 0 fields)

-- | Redeemer and referenced-datum shapes Aiken refuses and the port does not read.
shapes :: [Case]
shapes =
  [ continueArgs
      "continue: the arguments have a ninth field"
      (ShapeOnly "the eight fields are read and checked as before; the further one is not read and reaches no output")
      (\a -> a {more = [I 9]})
  , raw
      "continue: the arguments under constructor 1"
      (ShapeOnly "a one-constructor record has no arm to select; its eight fields are read and checked as before")
      tx
      (Constr 1 [Constr 0 [relabel 1 (argsData' tx)]])
  , raw
      "continue: the carriage has a second field"
      (ShapeOnly "the carriage's constructor selects the route and its first field is read as before; the second is not read")
      tx
      (Constr 1 [Constr 0 [argsData' tx, I 9]])
  , raw
      "continue: Continue has a second field"
      (ShapeOnly "the carriage is the first field and is read as before; the second is not read and reaches no output")
      tx
      (Constr 1 [Constr 0 [argsData' tx], I 9])
  , caseWith
      "continue: a proof that is not a list"
      (ShapeOnly "the proof is read only to be equal, as Data, to the phas withdrawal's; this script draws nothing else from it")
      base
      (withRedeemer (Rewarding phasCredential) (List [B base.root, B mistagged.leafId, B base.source, I 5]))
      (\a -> a {opening = I 5})
  , viaChunks
      "continue: chunk indices that are bytes"
      (ShapeOnly "the indices are read only to be equal, as Data, to the verifier's claim, whose mode, root, key and value hash are checked exactly; this script draws nothing else from them")
      base
      (withRedeemer (Rewarding chunkCredential) (Constr 0 [Constr 0 [], B base.root, B mistagged.leafId, B (blake base.source), List [B ""]]))
      (\a -> a {opening = List [B ""]})
  , continue
      "continue: the hub datum has a 25th field"
      (ShapeOnly "a referenced datum read by position: its state queue (field 4) is read and checked as before")
      (withHub (TxInInfo hubRef (hubOut hubHash [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)] (Constr 0 (hubFields sqHash <> [I 0])))))
  , scenario
      "continue: the header has a 27th field"
      (ShapeOnly "a referenced datum read by position, written by the commit with its shape checked: the transactions root and count are read and checked as before")
      base {header = base.header <> [I 0]}
  ]
  where
    tx = txOf base
    argsData' t = case argsData (argsOf base t) of
      Constr 1 [Constr 0 [a]] -> a
      _ -> error "the Continue arguments"
    relabel n = \case
      Constr _ fs -> Constr n fs
      d -> d

-- | The Cancel arm of a first step: the thread has no state yet.
cancels :: [Case]
cancels = cancelCases stepParams threadName none

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "l2-tx-mistag step 1"
    [ differentialPort ledger "fraud_proofs/l2_tx_mistag/step_01.main.spend" (cancels <> accepting <> countWidths <> skeleton <> predicate <> leafCases <> blockCases <> membershipCases <> shapes)
    , differentialPort ledger "fraud_proofs/l2_tx_mistag/step_01.main.else" (purposeCases (stepParams threadCs))
    ]
