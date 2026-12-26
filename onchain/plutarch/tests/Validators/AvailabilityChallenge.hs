module Validators.AvailabilityChallenge (tests) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.Maybe (maybeToList)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "availability_challenge"
    [ differentialPort ledger "availability_challenge.availability_challenge.mint" mintCases
    , differentialPort ledger "availability_challenge.availability_challenge.spend" spendCases
    , differentialPort ledger "availability_challenge.availability_challenge.else" purposeCases
    ]

-- * Bytes, hashes and names

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

hex :: ByteString -> ByteString
hex = either error id . Base16.decode

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

-- | @hash_domain_and_data@.
hashData :: ByteString -> Data -> ByteString
hashData domain d = blake (domain <> serialised d)

len :: ByteString -> Integer
len = toInteger . BS.length

availabilityH, authH, hubH, sqH, otherH, challengerKey, walletKey :: ByteString
availabilityH = bs 28 0xa1
authH = bs 28 0xa2
hubH = bs 28 0x11
sqH = bs 28 0x22
otherH = bs 28 0x44
challengerKey = bs 28 0x66
walletKey = bs 28 0x77

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tok :: ByteString -> TokenName
tok = TokenName . toBuiltin

availCs, authCs, hubCs, sqCs, otherCs :: CurrencySymbol
availCs = cs availabilityH
authCs = cs authH
hubCs = cs hubH
sqCs = cs sqH
otherCs = cs otherH

scriptAddr :: ByteString -> Address
scriptAddr h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

availAddr, stakedAvail, wallet :: Address
availAddr = scriptAddr availabilityH
stakedAvail = Address (ScriptCredential (ScriptHash (toBuiltin availabilityH))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin walletKey)))))
wallet = Address (PubKeyCredential (PubKeyHash (toBuiltin walletKey))) Nothing

txIdOf :: Word8 -> TxId
txIdOf = TxId . toBuiltin . bs 32

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

none :: Data
none = Constr 1 []

some :: Data -> Data
some x = Constr 0 [x]

false, true :: Data
false = Constr 0 []
true = Constr 1 []

headerHash, challengeName :: ByteString
headerHash = bs 28 0x5c
challengeName = "DACH" <> bs 28 0xc4

trancheName :: Integer -> ByteString
trancheName i = "DT" <> BS.drop 4 challengeName <> BS.pack [fromIntegral i, 0]

terminalName :: ByteString
terminalName = "DACT" <> BS.drop 4 challengeName

closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi = Interval (LowerBound (Finite (POSIXTime lo)) True) (UpperBound (Finite (POSIXTime hi)) False)

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

onInput :: TxOutRef -> (TxOut -> TxOut) -> Tx -> Tx
onInput ref f tx =
  tx {inputs = [if txInInfoOutRef i == ref then i {txInInfoResolved = f (txInInfoResolved i)} else i | i <- tx.inputs]}

onOutput :: Int -> (TxOut -> TxOut) -> Tx -> Tx
onOutput n f tx = tx {outputs = [if k == n then f o else o | (k, o) <- zip [0 ..] tx.outputs]}

withDatum :: Data -> TxOut -> TxOut
withDatum d o = o {txOutDatum = inline d}

withValue :: Value -> TxOut -> TxOut
withValue v o = o {txOutValue = v}

withAddress :: Address -> TxOut -> TxOut
withAddress a o = o {txOutAddress = a}

withScript :: TxOut -> TxOut
withScript o = o {txOutReferenceScript = Just (ScriptHash (toBuiltin otherH))}

byHash :: TxOut -> TxOut
byHash o = o {txOutDatum = OutputDatumHash (DatumHash (toBuiltin (bs 32 0x0d)))}

-- | Appends a field to a constructor.
extraField :: Data -> Data
extraField (Constr i fs) = Constr i (fs <> [I 7])
extraField d = d

-- | Replaces field @n@ of a constructor.
setField :: Int -> Data -> Data -> Data
setField n x (Constr i fs) = Constr i [if k == n then x else f | (k, f) <- zip [0 ..] fs]
setField _ _ d = d

retag :: Integer -> Data -> Data
retag i (Constr _ fs) = Constr i fs
retag _ d = d

-- * Parameters

maxPublicationFee :: Integer
maxPublicationFee = 500_000

-- | ParametersV1 with the given chunk length; the arms read the chunk length
-- and the maximum publication fee.
parametersWith :: Integer -> Data
parametersWith chunk =
  Constr 0 $
    [Constr 0 [I chunk, I 16, I 4]]
      <> fmap I [100_000_000, 50_000_000, 400_000, maxPublicationFee, 300_000, 300_000, 300_000, 1_000_000, 1_000_000, 5_000_000, 3_000_000]

defaultParams :: [Data]
defaultParams = [B authH, parametersWith 4]

-- * Accumulators and the chunk Merkle frontier (validation-merkle-v1)

version :: Data
version = I 1

startAcc :: Integer -> Integer -> Integer -> ByteString
startAcc ti start l =
  hashData "MidgardDaAvailabilityTrancheStartV1" (Constr 0 [version, B hubH, B headerHash, I ti, I start, I l])

-- | The step accumulator over a chunk, with the length its publication states.
stepAcc :: Integer -> Integer -> Integer -> ByteString -> ByteString -> ByteString
stepAcc ti offset l chunk previous =
  hashData
    "MidgardDaAvailabilityTrancheStepV1"
    (Constr 0 [version, B hubH, B headerHash, I ti, I offset, I l, B (blake chunk), B previous])

-- | The chunk leaf, with the length its publication states.
leafHash :: Integer -> Integer -> Integer -> Integer -> ByteString -> ByteString
leafHash ti index offset l chunk =
  hashData "MidgardDaAvailabilityChunkLeafV1" (Constr 0 [version, I ti, I index, I offset, I l, B (blake chunk)])

branch :: ByteString -> ByteString -> ByteString
branch l r = blake ("MidgardValidationMerkleBranchV1" <> l <> r)

-- | @fold_membership_path@.
foldPath :: Integer -> ByteString -> [ByteString] -> ByteString
foldPath _ current [] = current
foldPath local current (sibling : rest) =
  foldPath (local `div` 2) (if even local then branch current sibling else branch sibling current) rest

pairUp :: [ByteString] -> [ByteString]
pairUp (a : b : rest) = branch a b : pairUp rest
pairUp _ = []

treeRoot :: [ByteString] -> ByteString
treeRoot [x] = x
treeRoot xs = treeRoot (pairUp xs)

log2Floor :: Int -> Int
log2Floor n = length (takeWhile (<= n) (iterate (* 2) 1)) - 1

-- | The peaks over the leaves, highest first: height, first leaf, leaves.
peakRuns :: [ByteString] -> [(Int, Int, [ByteString])]
peakRuns = go 0
  where
    go _ [] = []
    go first ls =
      let h = log2Floor (length ls)
          (now, rest) = splitAt (2 ^ h) ls
       in (h, first, now) : go (first + 2 ^ h) rest

-- | The frontier, ascending by height.
frontierOf :: [ByteString] -> [(Integer, ByteString)]
frontierOf leaves = reverse [(toInteger h, treeRoot ls) | (h, _, ls) <- peakRuns leaves]

siblingsOf :: [ByteString] -> Int -> [ByteString]
siblingsOf leaves index =
  case [(h, index - first, ls) | (h, first, ls) <- peakRuns leaves, first <= index, index < first + 2 ^ h] of
    [(h, local, ls)] -> path local ls h
    _ -> error "siblingsOf: no peak holds the leaf"
  where
    path :: Int -> [ByteString] -> Int -> [ByteString]
    path _ _ 0 = []
    path local level n = level !! (local `xor` 1) : path (local `div` 2) (pairUp level) (n - 1)

frontierCommitment :: Integer -> [(Integer, ByteString)] -> ByteString
frontierCommitment count peaks =
  blake $
    "MidgardValidationMerkleFrontierV1"
      <> serialised (I count)
      <> header (length peaks)
      <> mconcat [BS.pack [0x82] <> serialised (I h) <> BS.pack [0x58, 0x20] <> x | (h, x) <- peaks]
  where
    header n
      | n <= 23 = BS.pack [0x80 + fromIntegral n]
      | otherwise = BS.pack [0x98, fromIntegral n]

-- * Tranches

-- | One publication step: the thread's descriptor and position, and the chunk
-- it publishes with its frontier and siblings.
data Step = Step
  { stIndex :: Integer
  , stStart :: Integer
  , stLength :: Integer
  , stCount :: Integer
  , stCommitment :: ByteString
  , stTerminal :: ByteString
  , stOffset :: Integer
  , stAcc :: ByteString
  , stChunk :: ByteString
  , stLengthField :: Integer
  -- ^ The chunk length the publication states; the chunk's own length when honest.
  , stChunkIndex :: Integer
  , stFrontier :: [(Integer, ByteString)]
  , stSiblings :: [ByteString]
  }

-- | A tranche published in chunks of 4 bytes, the parameters' chunk length.
data Tranche = Tranche Integer Integer [ByteString]

stepOf :: Tranche -> Int -> Step
stepOf (Tranche ti start chunks) k =
  Step
    { stIndex = ti
    , stStart = start
    , stLength = sum (len <$> chunks)
    , stCount = toInteger (length chunks)
    , stCommitment = frontierCommitment (toInteger (length chunks)) frontier
    , stTerminal = last accs
    , stOffset = offsets !! k
    , stAcc = accs !! k
    , stChunk = chunks !! k
    , stLengthField = len (chunks !! k)
    , stChunkIndex = toInteger k
    , stFrontier = frontier
    , stSiblings = siblingsOf leaves k
    }
  where
    offsets = scanl (+) start (len <$> chunks)
    leaves = leavesOf (Tranche ti start chunks)
    frontier = frontierOf leaves
    accs = scanl (\acc (o, c) -> stepAcc ti o (len c) c acc) (startAcc ti start (sum (len <$> chunks))) (zip offsets chunks)

leavesOf :: Tranche -> [ByteString]
leavesOf (Tranche ti start chunks) =
  [leafHash ti i o (len c) c | (i, o, c) <- zip3 [0 ..] (scanl (+) start (len <$> chunks)) chunks]

-- | Tranche 0: ten bytes, three chunks, a frontier of two peaks.
trancheA :: Tranche
trancheA = Tranche 0 0 ["abcd", "efgh", "ij"]

-- | Tranche 1: sixteen bytes from offset 16, four chunks, one peak of height 2.
trancheB :: Tranche
trancheB = Tranche 1 16 ["0123", "4567", "89ab", "cdef"]

-- | The first chunk of the Aiken suite's maximum publication
-- (validators/availability-challenge.test.ak:1187-1344): 300 chunks of 14,020
-- bytes, its frontier, siblings and chunk commitment.
vectorStep :: Step
vectorStep =
  Step
    { stIndex = 0
    , stStart = 0
    , stLength = 4 * 1024 * 1024
    , stCount = 300
    , stCommitment = hex "406476e3fcfcc50f07f11bb09b9d59bf4101c258327cb8b7ab116757338edba5"
    , stTerminal = bs 32 0x7e
    , stOffset = 0
    , stAcc = startAcc 0 0 (4 * 1024 * 1024)
    , stChunk = BS.replicate 14_020 42
    , stLengthField = 14_020
    , stChunkIndex = 0
    , stFrontier =
        [ (2, hex "1a916a0649ad791a11e9e723fea7da14b128fee860cd129d772f09272465e9ad")
        , (3, hex "02cf6052bcd6b453f2b27afa65bd4545cc81fb73d3b452ef4c21fa3400fa58e5")
        , (5, hex "e0c5aceb218e4482322bc4e2d2164261295f65cfd31d61469cf1f08fc3ae66b7")
        , (8, hex "90019f795c3b49fb01f60fd89a3b82c54aa1f939d442bbd3c3ea8b425019fefa")
        ]
    , stSiblings =
        hex
          <$> [ "cd89e524959690a742777d6fcfee00b67f49680d7db88f11f0b50d544685e8c3"
              , "b13af5471d8dd476547a5db0d45e60e9d7adfb8e3d92129b3b7173173480f5a2"
              , "356b52f863d490ab79e3f11c9c09f2945dc137b25ee3b1098c78ebd48181753d"
              , "6561a840018eec9cfb52705a20982d5f501ef5531c883ba21c9ba1f625a7ed81"
              , "0337d34252a47edf2ff04623473692a90255a79662d460de9f8be66524249450"
              , "b08429687e352fa2c76576b98d1a27fe8c4e6e28ed8eec75fe284dc5e843a054"
              , "88a59d200f5edb186dd53d8d60cdbcb170f8a99774dfb2a198f48d5ede33dd35"
              , "a6adec45f394267b46affeb0180a47a33ca2b7618304d98d61c7d71eaaf0b732"
              ]
    }

{- | The last chunk of a tranche of 2^25 - 1 chunks: a frontier of 25 peaks
(the CBOR array header takes two bytes) whose top height, 24, takes two bytes
too. The leaf is the height-0 peak, so there are no siblings; the other peaks
are arbitrary hashes.
-}
bigStep :: Step
bigStep =
  Step
    { stIndex = 0
    , stStart = 0
    , stLength = offset + 2
    , stCount = count
    , stCommitment = frontierCommitment count frontier
    , stTerminal = stepAcc 0 offset 2 chunk acc
    , stOffset = offset
    , stAcc = acc
    , stChunk = chunk
    , stLengthField = 2
    , stChunkIndex = index
    , stFrontier = frontier
    , stSiblings = []
    }
  where
    count = 2 ^ (25 :: Int) - 1
    index = count - 1
    offset = index * 4
    chunk = "zz"
    acc = bs 32 0x0a
    frontier = (0, leafHash 0 index offset 2 chunk) : [(h, bs 32 (fromIntegral h)) | h <- [1 .. 24]]

{- | The first chunk under a chunk count of 2^32, one past the most a frontier
may count: a single peak of height 32 over 32 siblings, with its commitment.
Everything else is consistent, so only the count bound refuses it.
-}
hugeStep :: Step
hugeStep =
  Step
    { stIndex = 0
    , stStart = 0
    , stLength = 100
    , stCount = count
    , stCommitment = frontierCommitment count frontier
    , stTerminal = bs 32 0x7e
    , stOffset = 0
    , stAcc = startAcc 0 0 100
    , stChunk = "abcd"
    , stLengthField = 4
    , stChunkIndex = 0
    , stFrontier = frontier
    , stSiblings = siblings
    }
  where
    count = 2 ^ (32 :: Int)
    siblings = [bs 32 (fromIntegral k) | k <- [1 .. 32 :: Int]]
    frontier = [(32, foldPath 0 (leafHash 0 0 0 4 "abcd") siblings)]

-- | Tranche B's leaves with the leaf at the index replaced.
leavesWith :: Int -> ByteString -> [ByteString]
leavesWith k leaf = [if i == k then leaf else l | (i, l) <- zip [0 ..] (leavesOf trancheB)]

-- | A step whose frontier, siblings and commitment are rebuilt over the leaves.
overLeaves :: Int -> [ByteString] -> Step -> Step
overLeaves k leaves s =
  s
    { stFrontier = frontierOf leaves
    , stSiblings = siblingsOf leaves k
    , stCommitment = frontierCommitment (toInteger (length leaves)) (frontierOf leaves)
    }

nextAcc :: Step -> ByteString
nextAcc s = stepAcc (stIndex s) (stOffset s) (stLengthField s) (stChunk s) (stAcc s)

isFinal :: Step -> Bool
isFinal s = stOffset s + len (stChunk s) == stStart s + stLength s

deadline :: Integer
deadline = 1_000_000

descriptorOf :: Step -> Data
descriptorOf s = Constr 0 [I (stIndex s), I (stStart s), I (stLength s), I (stCount s), B (stCommitment s), B (stTerminal s)]

activeOf :: Step -> Integer -> ByteString -> Data -> Data
activeOf s offset acc latest =
  Constr 0 [B hubH, B headerHash, B challengeName, descriptorOf s, I offset, B acc, latest, I deadline, B challengerKey]

receiptOf :: Step -> ByteString -> Integer -> Data
receiptOf s acc carrier =
  Constr 1 [B hubH, B headerHash, B challengeName, descriptorOf s, B acc, I carrier, B challengerKey]

publicationOf :: Step -> Data
publicationOf s =
  Constr
    0
    [ B hubH
    , B headerHash
    , B challengeName
    , I (stIndex s)
    , I (stChunkIndex s)
    , I (stOffset s)
    , I (stLengthField s)
    , B (blake (stChunk s))
    , List [Constr 0 [I h, B x] | (h, x) <- stFrontier s]
    , List (B <$> stSiblings s)
    , B (stAcc s)
    , B (nextAcc s)
    , B (stChunk s)
    ]

{- | The carrier a thread's previous advance wrote: a publication of four bytes
ending at the thread's offset, with the thread's accumulator. The advance reads
only those fields of it.
-}
carrierBefore :: Step -> Data
carrierBefore s =
  Constr
    0
    [ B hubH
    , B headerHash
    , B challengeName
    , I (stIndex s)
    , I (stChunkIndex s - 1)
    , I (stOffset s - 4)
    , I 4
    , B (bs 32 0xe1)
    , List []
    , List []
    , B (bs 32 0xe2)
    , B (stAcc s)
    , B "wxyz"
    ]

-- * AdvanceTranche transactions

data Adv = Adv
  { advParams :: [Data]
  , advStep :: Step
  , advOutAt :: Integer
  -- ^ The thread output's index; the carrier is the other.
  , advPrev :: Maybe (Integer, Data)
  -- ^ The previous carrier's output index in the transaction that wrote it
  -- (also its input index here) and datum.
  , advThreadIn :: Data
  , advPublication :: Data
  , advThreadOut :: Data
  }

honest :: Step -> Integer -> Maybe Integer -> Adv
honest s outAt prevIndex =
  Adv
    { advParams = defaultParams
    , advStep = s
    , advOutAt = outAt
    , advPrev = (\i -> (i, carrierBefore s)) <$> prevIndex
    , advThreadIn = activeOf s (stOffset s) (stAcc s) (maybe none (some . I) prevIndex)
    , advPublication = publicationOf s
    , advThreadOut =
        if isFinal s
          then receiptOf s (nextAcc s) (1 - outAt)
          else activeOf s (stOffset s + len (stChunk s)) (nextAcc s) (some (I (1 - outAt)))
    }

t1 :: TxId
t1 = txIdOf 0x31

threadRefOf :: Adv -> TxOutRef
threadRefOf a = TxOutRef t1 (maybe 0 (\(i, _) -> 1 - i) (advPrev a))

carrierRefOf :: Integer -> TxOutRef
carrierRefOf = TxOutRef t1

threadLovelace, prevLovelace, carrierLovelace, advFee :: Integer
threadLovelace = 20_000_000
prevLovelace = 2_000_000
carrierLovelace = 2_000_000
advFee = 200_000

trancheToken :: Adv -> (CurrencySymbol, TokenName, Integer)
trancheToken a = (availCs, tok (trancheName (stIndex (advStep a))), 1)

threadOutputOf :: Adv -> TxOut
threadOutputOf a =
  TxOut
    availAddr
    (value (threadLovelace + maybe 0 (const prevLovelace) (advPrev a) - carrierLovelace - advFee) [trancheToken a])
    (inline (advThreadOut a))
    Nothing

carrierOutputOf :: Adv -> TxOut
carrierOutputOf a = TxOut availAddr (adaValue carrierLovelace) (inline (advPublication a)) Nothing

advRedeemer :: Adv -> Data
advRedeemer a = Constr 0 [I (advOutAt a), I (1 - advOutAt a), maybe none (\(i, _) -> some (I i)) (advPrev a)]

advTx :: Adv -> Tx
advTx a =
  emptyTx
    { inputs =
        TxInInfo (threadRefOf a) (TxOut availAddr (value threadLovelace [trancheToken a]) (inline (advThreadIn a)) Nothing)
          : [TxInInfo (carrierRefOf i) (TxOut availAddr (adaValue prevLovelace) (inline d) Nothing) | (i, d) <- maybeToList (advPrev a)]
    , outputs = if advOutAt a == 0 then [threadOut, carrierOut] else [carrierOut, threadOut]
    , fee = advFee
    , validRange = closedRange 0 1_000
    , redeemers = [(Spending (threadRefOf a), advRedeemer a)]
    }
  where
    threadOut = threadOutputOf a
    carrierOut = carrierOutputOf a

advCaseTx :: String -> Expect -> Adv -> (Tx -> Tx) -> Case
advCaseTx label verdict a f =
  Case {name = label, params = advParams a, scriptContext = spendingContext (f (advTx a)) (threadRefOf a), expect = verdict}

advCase :: String -> Expect -> Adv -> Case
advCase label verdict a = advCaseTx label verdict a id

-- | The honest advances: first chunk, middle chunk after a carrier with the
-- outputs swapped, and last chunk with the carrier listed first.
firstA, middleB, lastA :: Adv
firstA = honest (stepOf trancheA 0) 0 Nothing
middleB = honest (stepOf trancheB 2) 1 (Just 1)
lastA = honest (stepOf trancheA 2) 0 (Just 0)

-- | Output index of the thread and of the carrier in an advance.
threadOutIx, carrierOutIx :: Adv -> Int
threadOutIx a = fromInteger (advOutAt a)
carrierOutIx a = 1 - threadOutIx a

-- | The advance with its step changed, every datum rebuilt from it.
restep :: (Step -> Step) -> Adv -> Adv
restep f a =
  (honest (f (advStep a)) (advOutAt a) (fst <$> advPrev a)) {advParams = advParams a}

-- | An honest advance with the thread's datum changed on both sides.
bothThreads :: (Data -> Data) -> Adv -> Adv
bothThreads f a = a {advThreadIn = f (advThreadIn a), advThreadOut = f (advThreadOut a)}

advanceCases :: [Case]
advanceCases =
  [ advCase "AdvanceTranche first chunk, thread output first" Accept firstA
  , advCase "AdvanceTranche middle chunk after a carrier, thread output second" Accept middleB
  , advCase "AdvanceTranche last chunk to a receipt, carrier listed first" Accept lastA
  , advCase
      "AdvanceTranche first chunk of the Aiken maximum publication vector"
      Accept
      (honest vectorStep 0 Nothing) {advParams = [B authH, parametersWith 14_020]}
  , advCase "AdvanceTranche last chunk under a frontier of 25 peaks" Accept (honest bigStep 0 (Just 1))
  , advCaseTx
      "AdvanceTranche inclusive upper bound at the deadline"
      Accept
      firstA
      (\tx -> tx {validRange = closedRange (deadline - 100) (deadline + 1)})
  , -- The thread input.
    advCaseTx
      "AdvanceTranche thread input without its tranche token"
      Reject
      middleB
      (onInput (threadRefOf middleB) (withValue (adaValue threadLovelace)))
  , advCaseTx
      "AdvanceTranche thread input with a second token"
      Reject
      middleB
      (onInput (threadRefOf middleB) (withValue (value threadLovelace [trancheToken middleB, (otherCs, tok "x", 1)])))
  , advCase "AdvanceTranche spent thread is a receipt" Reject middleB {advThreadIn = receiptOf (advStep middleB) (bs 32 1) 1}
  , advCaseTx
      "AdvanceTranche spent thread has no datum"
      Reject
      firstA
      (onInput (threadRefOf firstA) (\o -> o {txOutDatum = NoOutputDatum}))
  , advCase
      "AdvanceTranche challenge name of 31 bytes"
      Reject
      (bothThreads (setField 2 (B (BS.drop 1 challengeName))) firstA)
  , -- The outputs.
    advCaseTx "AdvanceTranche a third output" Reject middleB (\tx -> tx {outputs = tx.outputs <> [walletOut]})
  , advCaseTx
      "AdvanceTranche both indices name output 0"
      Reject
      firstA
      (\tx -> tx {redeemers = [(Spending (threadRefOf firstA), Constr 0 [I 0, I 0, none])]})
  , advCaseTx
      "AdvanceTranche thread output index 2"
      Reject
      firstA
      (\tx -> tx {redeemers = [(Spending (threadRefOf firstA), Constr 0 [I 2, I (-1), none])]})
  , advCaseTx
      "AdvanceTranche thread output at another script"
      Reject
      middleB
      (onOutput (threadOutIx middleB) (withAddress (scriptAddr otherH)))
  , advCaseTx
      "AdvanceTranche thread output with a stake credential"
      Reject
      middleB
      (onOutput (threadOutIx middleB) (withAddress (Address (ScriptCredential (ScriptHash (toBuiltin availabilityH))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin walletKey))))))))
  , advCaseTx "AdvanceTranche thread output with a reference script" Reject middleB (onOutput (threadOutIx middleB) withScript)
  , advCaseTx
      "AdvanceTranche thread output without its tranche token"
      Reject
      middleB
      (onOutput (threadOutIx middleB) (withValue (adaValue 19_800_000)))
  , advCaseTx
      "AdvanceTranche thread output with an extra token"
      Reject
      middleB
      (onOutput (threadOutIx middleB) (withValue (value 19_800_000 [trancheToken middleB, (otherCs, tok "x", 1)])))
  , advCaseTx
      "AdvanceTranche thread output datum by hash"
      Reject
      middleB
      (onOutput (threadOutIx middleB) byHash)
  , advCaseTx
      "AdvanceTranche carrier output holds a token"
      Reject
      middleB
      (onOutput (carrierOutIx middleB) (withValue (value carrierLovelace [(otherCs, tok "x", 1)])))
  , advCaseTx "AdvanceTranche carrier output at a key address" Reject middleB (onOutput (carrierOutIx middleB) (withAddress wallet))
  , advCaseTx "AdvanceTranche carrier output with a reference script" Reject middleB (onOutput (carrierOutIx middleB) withScript)
  , advCaseTx "AdvanceTranche carrier output with a stake credential" Reject middleB (onOutput (carrierOutIx middleB) (withAddress stakedAvail))
  , advCaseTx "AdvanceTranche carrier datum by hash" Reject middleB (onOutput (carrierOutIx middleB) byHash)
  , advCase "AdvanceTranche carrier publication with an extra field" Reject middleB {advPublication = extraField (publicationOf (advStep middleB))}
  , advCase "AdvanceTranche carrier publication under constructor 1" Reject middleB {advPublication = retag 1 (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche carrier frontier peak with an extra field"
      Reject
      middleB {advPublication = setField 8 (List [Constr 0 [I h, B x, I 0] | (h, x) <- stFrontier (advStep middleB)]) (publicationOf (advStep middleB))}
  , -- The transaction.
    advCaseTx
      "AdvanceTranche mints a token"
      Reject
      middleB
      (\tx -> tx {mint = [(otherCs, tok "x", 1)], outputs = tx.outputs <> [TxOut wallet (value 2_000_000 [(otherCs, tok "x", 1)]) NoOutputDatum Nothing]})
  , advCaseTx
      "AdvanceTranche zero fee"
      Reject
      firstA
      (\tx -> onOutput (threadOutIx firstA) (withValue (value (threadLovelace - carrierLovelace) [trancheToken firstA])) tx {fee = 0})
  , advCaseTx
      "AdvanceTranche fee one above the maximum"
      Reject
      firstA
      ( \tx ->
          onOutput
            (threadOutIx firstA)
            (withValue (value (threadLovelace - carrierLovelace - maxPublicationFee - 1) [trancheToken firstA]))
            tx {fee = maxPublicationFee + 1}
      )
  , advCaseTx
      "AdvanceTranche fee at the maximum"
      Accept
      firstA
      ( \tx ->
          onOutput
            (threadOutIx firstA)
            (withValue (value (threadLovelace - carrierLovelace - maxPublicationFee) [trancheToken firstA]))
            tx {fee = maxPublicationFee}
      )
  , advCaseTx
      "AdvanceTranche inclusive upper bound past the deadline"
      Reject
      firstA
      (\tx -> tx {validRange = closedRange (deadline - 100) (deadline + 2)})
  , advCaseTx
      "AdvanceTranche range to infinity"
      Reject
      firstA
      (\tx -> tx {validRange = Interval (LowerBound (Finite (POSIXTime 0)) True) (UpperBound PosInf True)})
  , advCaseTx "AdvanceTranche range longer than the maximum" Reject firstA (\tx -> tx {validRange = closedRange 0 480_002})
  , advCaseTx
      "AdvanceTranche thread output one lovelace over"
      Reject
      middleB
      (onOutput (threadOutIx middleB) (withValue (value 19_800_001 [trancheToken middleB])))
  , -- First chunk.
    advCase "AdvanceTranche first chunk but the thread has a carrier" Reject firstA {advThreadIn = setField 6 (some (I 1)) (advThreadIn firstA)}
  , advCaseTx "AdvanceTranche first chunk with a second input" Reject firstA (\tx -> tx {inputs = tx.inputs <> [walletIn (TxOutRef (txIdOf 0xf0) 0)]})
  , advCase
      "AdvanceTranche first chunk from an accumulator other than the start"
      Reject
      (restep (\s -> s {stAcc = bs 32 1}) firstA)
  , advCase
      "AdvanceTranche first chunk past the start offset"
      Reject
      (honest ((stepOf trancheA 1) {stAcc = startAcc 0 0 10}) 0 Nothing)
  , -- After a carrier.
    advCase "AdvanceTranche middle chunk but the thread has no carrier" Reject middleB {advThreadIn = setField 6 none (advThreadIn middleB)}
  , advCaseTx
      "AdvanceTranche previous carrier from another transaction"
      Reject
      middleB
      (\tx -> tx {inputs = [if txInInfoOutRef i == carrierRefOf 1 then i {txInInfoOutRef = TxOutRef (txIdOf 0x32) 1} else i | i <- tx.inputs]})
  , advCaseTx
      "AdvanceTranche previous carrier at another output index"
      Reject
      middleB
      (\tx -> tx {inputs = [if txInInfoOutRef i == carrierRefOf 1 then i {txInInfoOutRef = TxOutRef t1 2} else i | i <- tx.inputs]})
  , advCaseTx
      "AdvanceTranche previous carrier holds a token"
      Reject
      middleB
      (onInput (carrierRefOf 1) (withValue (value prevLovelace [(otherCs, tok "x", 1)])))
  , advCaseTx "AdvanceTranche previous carrier at another script" Reject middleB (onInput (carrierRefOf 1) (withAddress (scriptAddr otherH)))
  , advCaseTx "AdvanceTranche previous carrier with a reference script" Reject middleB (onInput (carrierRefOf 1) withScript)
  , advCaseTx "AdvanceTranche previous carrier with a stake credential" Reject middleB (onInput (carrierRefOf 1) (withAddress stakedAvail))
  , advCase
      "AdvanceTranche previous carrier of another deployment"
      Reject
      middleB {advPrev = Just (1, setField 0 (B otherH) (carrierBefore (advStep middleB)))}
  , advCase
      "AdvanceTranche previous carrier of another header"
      Reject
      middleB {advPrev = Just (1, setField 1 (B (bs 28 0x5d)) (carrierBefore (advStep middleB)))}
  , advCase
      "AdvanceTranche previous carrier of another challenge"
      Reject
      middleB {advPrev = Just (1, setField 2 (B ("DACH" <> bs 28 0xc5)) (carrierBefore (advStep middleB)))}
  , advCase
      "AdvanceTranche previous carrier of another tranche"
      Reject
      middleB {advPrev = Just (1, setField 3 (I 0) (carrierBefore (advStep middleB)))}
  , advCase
      "AdvanceTranche previous carrier ends before the thread"
      Reject
      middleB {advPrev = Just (1, setField 6 (I 3) (carrierBefore (advStep middleB)))}
  , advCase
      "AdvanceTranche previous carrier's accumulator is not the thread's"
      Reject
      middleB {advPrev = Just (1, setField 11 (B (bs 32 1)) (carrierBefore (advStep middleB)))}
  , advCaseTx
      "AdvanceTranche previous carrier index -1"
      Reject
      middleB
      (\tx -> tx {redeemers = [(Spending (threadRefOf middleB), Constr 0 [I 1, I 0, some (I (-1))])]})
  , advCaseTx "AdvanceTranche a third input" Reject middleB (\tx -> tx {inputs = tx.inputs <> [walletIn (TxOutRef (txIdOf 0xf0) 0)]})
  , -- The publication.
    advCase
      "AdvanceTranche chunk hash of another chunk"
      Reject
      middleB {advPublication = setField 7 (B (blake "zzzz")) (publicationOf (advStep middleB))}
  , -- Only the chunk is a byte short; its stated length, hash, leaf and
    -- accumulator are those of the short chunk under the stated length 4.
    advCase
      "AdvanceTranche chunk one byte short"
      Reject
      ( let a = restep (\s -> overLeaves 2 (leavesWith 2 (leafHash 1 2 24 4 "89a")) s {stChunk = "89a"}) middleB
         in a {advThreadOut = setField 4 (I 28) (advThreadOut a)}
      )
  , advCase
      "AdvanceTranche stated chunk length one short"
      Reject
      (restep (\s -> overLeaves 2 (leavesWith 2 (leafHash 1 2 24 3 "89ab")) s {stLengthField = 3}) middleB)
  , advCase
      "AdvanceTranche chunk length 0 at the tranche's end"
      Reject
      ( let leaves = take 2 (leavesOf trancheA) <> [leafHash 0 2 10 0 ""]
            s0 = overLeaves 2 leaves (stepOf trancheA 2) {stOffset = 10, stChunk = "", stLengthField = 0}
         in honest s0 {stTerminal = nextAcc s0} 0 (Just 0)
      )
  , advCase "AdvanceTranche tranche index 64" Reject (honest (stepOf (Tranche 64 0 ["abcd", "efgh", "ij"]) 0) 0 Nothing)
  , advCase "AdvanceTranche tranche index -1" Reject (honest (stepOf (Tranche (-1) 0 ["abcd", "efgh", "ij"]) 0) 0 Nothing)
  , -- The commitment encodes the walk's height 2; the peak states 3.
    advCase
      "AdvanceTranche frontier peak of another stated height"
      Reject
      (restep (\s -> s {stFrontier = [(3, x) | (_, x) <- stFrontier s]}) middleB)
  , advCase
      "AdvanceTranche frontier peak of constructor 1"
      Reject
      middleB {advPublication = setField 8 (List [Constr 1 [I h, B x] | (h, x) <- stFrontier (advStep middleB)]) (publicationOf (advStep middleB))}
  , -- The short peak does not hold the leaf, and the commitment covers it.
    advCase
      "AdvanceTranche frontier peak hash of 31 bytes"
      Reject
      ( restep
          ( \s ->
              let frontier = [(h, if h == 0 then BS.take 31 x else x) | (h, x) <- stFrontier s]
               in s {stFrontier = frontier, stCommitment = frontierCommitment 3 frontier}
          )
          firstA
      )
  , -- The peak and commitment are those the short sibling folds to.
    advCase
      "AdvanceTranche sibling of 31 bytes"
      Reject
      ( restep
          ( \s ->
              let siblings = BS.take 31 (head (stSiblings s)) : drop 1 (stSiblings s)
                  frontier = [(2, foldPath 2 (leafHash 1 2 24 4 "89ab") siblings)]
               in s {stSiblings = siblings, stFrontier = frontier, stCommitment = frontierCommitment 4 frontier}
          )
          middleB
      )
  , advCase
      "AdvanceTranche chunk count 0"
      Reject
      (restep (\s -> s {stCount = 0, stFrontier = [], stCommitment = frontierCommitment 0 []}) firstA)
  , -- Offset 12 is before the tranche's start 16, so the expected index is -1;
    -- the frontier is tranche B's and no peak holds index -1.
    advCase
      "AdvanceTranche chunk index -1"
      Reject
      (honest (stepOf trancheB 0) {stOffset = 12, stChunkIndex = -1, stChunk = "wxyz", stAcc = bs 32 3, stSiblings = []} 0 (Just 1))
  , -- A count of 2 with a frontier of one height-1 peak, which does not hold
    -- index 2.
    advCase
      "AdvanceTranche chunk index equal to the count"
      Reject
      (restep (\s -> s {stCount = 2, stFrontier = [(1, bs 32 9)], stCommitment = frontierCommitment 2 [(1, bs 32 9)]}) middleB)
  , advCase "AdvanceTranche chunk count 2^32" Reject (honest hugeStep 0 Nothing)
  , advCase
      "AdvanceTranche publication of another chunk index"
      Reject
      middleB {advPublication = setField 4 (I 1) (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche publication at another offset"
      Reject
      middleB {advPublication = setField 5 (I 25) (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche publication of another tranche index"
      Reject
      middleB {advPublication = setField 3 (I 0) (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche publication of another header"
      Reject
      middleB {advPublication = setField 1 (B (bs 28 0x5d)) (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche publication of another deployment"
      Reject
      middleB {advPublication = setField 0 (B otherH) (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche publication of another challenge"
      Reject
      middleB {advPublication = setField 2 (B ("DACH" <> bs 28 0xc5)) (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche previous accumulator differs"
      Reject
      middleB {advPublication = setField 10 (B (bs 32 1)) (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche next accumulator differs"
      Reject
      middleB {advPublication = setField 11 (B (bs 32 1)) (publicationOf (advStep middleB))}
  , advCase
      "AdvanceTranche a wrong sibling"
      Reject
      (restep (\s -> s {stSiblings = bs 32 1 : drop 1 (stSiblings s)}) middleB)
  , advCase
      "AdvanceTranche one sibling too many"
      Reject
      (restep (\s -> s {stSiblings = stSiblings s <> [bs 32 1]}) middleB)
  , advCase
      "AdvanceTranche one sibling too few"
      Reject
      (restep (\s -> s {stSiblings = take 1 (stSiblings s)}) middleB)
  , advCase
      "AdvanceTranche frontier peak of another hash"
      Reject
      (restep (\s -> s {stFrontier = [(h, bs 32 1) | (h, _) <- stFrontier s]}) middleB)
  , advCase
      "AdvanceTranche frontier of the right commitment for another count"
      Reject
      (restep (\s -> s {stCommitment = frontierCommitment 5 (stFrontier s)}) middleB)
  , advCase
      "AdvanceTranche last chunk whose accumulator is not the terminal"
      Reject
      (restep (\s -> s {stTerminal = bs 32 1}) lastA)
  , -- The continued thread.
    advCase
      "AdvanceTranche continued thread at the old offset"
      Reject
      middleB {advThreadOut = setField 4 (I (stOffset (advStep middleB))) (advThreadOut middleB)}
  , advCase "AdvanceTranche continued thread without its carrier" Reject middleB {advThreadOut = setField 6 none (advThreadOut middleB)}
  , advCase
      "AdvanceTranche continued thread naming the thread output as carrier"
      Reject
      middleB {advThreadOut = setField 6 (some (I 1)) (advThreadOut middleB)}
  , advCase "AdvanceTranche continued thread with an extra field" Reject middleB {advThreadOut = extraField (advThreadOut middleB)}
  , advCase
      "AdvanceTranche continued descriptor with an extra field"
      Reject
      middleB {advThreadOut = setField 3 (extraField (descriptorOf (advStep middleB))) (advThreadOut middleB)}
  , advCase
      "AdvanceTranche continued thread with another challenger"
      Reject
      middleB {advThreadOut = setField 8 (B otherH) (advThreadOut middleB)}
  , advCase
      "AdvanceTranche continued thread with another deadline"
      Reject
      middleB {advThreadOut = setField 7 (I (deadline + 1)) (advThreadOut middleB)}
  , advCase
      "AdvanceTranche receipt where an active thread is due"
      Reject
      middleB {advThreadOut = receiptOf (advStep middleB) (nextAcc (advStep middleB)) 0}
  , advCase
      "AdvanceTranche active thread where a receipt is due"
      Reject
      lastA {advThreadOut = activeOf (advStep lastA) 10 (nextAcc (advStep lastA)) (some (I 1))}
  , advCase "AdvanceTranche receipt naming the thread output as carrier" Reject lastA {advThreadOut = setField 5 (I 0) (advThreadOut lastA)}
  , advCase "AdvanceTranche continued thread of another deployment" Reject middleB {advThreadOut = setField 0 (B otherH) (advThreadOut middleB)}
  , advCase "AdvanceTranche continued thread of another header" Reject middleB {advThreadOut = setField 1 (B (bs 28 0x5d)) (advThreadOut middleB)}
  , advCase
      "AdvanceTranche continued thread of another challenge"
      Reject
      middleB {advThreadOut = setField 2 (B ("DACH" <> bs 28 0xc5)) (advThreadOut middleB)}
  , advCase "AdvanceTranche continued thread with another accumulator" Reject middleB {advThreadOut = setField 5 (B (bs 32 1)) (advThreadOut middleB)}
  , advCase "AdvanceTranche receipt of another deployment" Reject lastA {advThreadOut = setField 0 (B otherH) (advThreadOut lastA)}
  , advCase "AdvanceTranche receipt of another header" Reject lastA {advThreadOut = setField 1 (B (bs 28 0x5d)) (advThreadOut lastA)}
  , advCase "AdvanceTranche receipt of another challenge" Reject lastA {advThreadOut = setField 2 (B ("DACH" <> bs 28 0xc5)) (advThreadOut lastA)}
  , advCase
      "AdvanceTranche receipt with another descriptor"
      Reject
      lastA {advThreadOut = setField 3 (setField 3 (I 9) (descriptorOf (advStep lastA))) (advThreadOut lastA)}
  , advCase "AdvanceTranche receipt with another terminal accumulator" Reject lastA {advThreadOut = setField 4 (B (bs 32 1)) (advThreadOut lastA)}
  , advCase "AdvanceTranche receipt with another challenger" Reject lastA {advThreadOut = setField 6 (B otherH) (advThreadOut lastA)}
  , advCase "AdvanceTranche receipt with an extra field" Reject lastA {advThreadOut = extraField (advThreadOut lastA)}
  , -- Shapes the port does not check.
    advCaseTx
      "AdvanceTranche with an extra field"
      (ShapeOnly "the arm reads the redeemer's three fields and checks each; the extra field is read by nothing in this arm and decides nothing")
      firstA
      (\tx -> tx {redeemers = [(Spending (threadRefOf firstA), Constr 0 [I 0, I 1, none, I 9])]})
  , advCaseTx
      "AdvanceTranche previous carrier None with a field"
      (ShapeOnly "the option's constructor selects the first-chunk branch, which requires one input and a thread with no carrier; the field could name nothing")
      firstA
      (\tx -> tx {redeemers = [(Spending (threadRefOf firstA), Constr 0 [I 0, I 1, Constr 1 [I 4]])]})
  , advCase
      "AdvanceTranche spent thread with an extra field"
      (ShapeOnly "the spent thread is read by position and the continued thread is written field by field from the fields read, so the extra field reaches no output")
      middleB {advThreadIn = extraField (advThreadIn middleB)}
  , advCase
      "AdvanceTranche spent descriptor with an extra field"
      (ShapeOnly "the spent descriptor is read by position and the continued one is written with exactly its six fields, so the extra field reaches no output")
      middleB {advThreadIn = setField 3 (extraField (descriptorOf (advStep middleB))) (advThreadIn middleB)}
  , advCase
      "AdvanceTranche spent thread's carrier None with a field"
      (ShapeOnly "only the option's constructor is read, None as required; the continued thread is written with its own Some(carrier), so the field reaches no output")
      firstA {advThreadIn = setField 6 (Constr 1 [I 0]) (advThreadIn firstA)}
  , advCase
      "AdvanceTranche previous carrier with an extra field"
      (ShapeOnly "the fields read are compared with the thread's; the carrier is consumed and nothing of it is written, so the extra field reaches no output")
      middleB {advPrev = Just (1, extraField (carrierBefore (advStep middleB)))}
  ]

-- * ConsumeCarrier

-- | The advance with the previous carrier's own spend redeemer added.
consumeTx :: Adv -> Tx
consumeTx a =
  let tx = advTx a
      i = maybe (error "consumeTx: no carrier") fst (advPrev a)
   in tx {redeemers = tx.redeemers <> [(Spending (carrierRefOf i), consume (1 - i) (1 - i))]}

consume :: Integer -> Integer -> Data
consume threadIndex redeemerIndex = Constr 1 [I threadIndex, I redeemerIndex]

consumeCaseTx :: String -> Expect -> Adv -> (Tx -> Tx) -> Case
consumeCaseTx label verdict a f =
  let i = maybe (error "consumeCase: no carrier") fst (advPrev a)
   in Case {name = label, params = defaultParams, scriptContext = spendingContext (f (consumeTx a)) (carrierRefOf i), expect = verdict}

-- | Replaces the carrier's ConsumeCarrier redeemer in 'middleB'.
withConsume :: Data -> Tx -> Tx
withConsume r tx = tx {redeemers = [(p, if p == Spending (carrierRefOf 1) then r else d) | (p, d) <- tx.redeemers]}

consumeDefect :: Expect
consumeDefect =
  AikenDefect
    "ConsumeCarrier never checks where the named thread input sits (lib/midgard/availability-challenge-validation.ak:1099-1119, validators/availability-challenge.ak:70-79): any UTxO at this script is released beside an input at another script whose redeemer has the AdvanceTranche shape naming it; PORT-STATE, Aiken defects"

{- | An input at another script, spent with an @AdvanceTranche@-shaped
redeemer whose previous carrier is the own input, beside the own input at
this script spent with ConsumeCarrier naming it. Nothing else.
-}
stealCase :: String -> TxOut -> Case
stealCase label own =
  Case
    { name = label
    , params = defaultParams
    , scriptContext =
        spendingContext
          emptyTx
            { inputs = [TxInInfo foreignRef (TxOut (scriptAddr otherH) (adaValue 2_000_000) (inline (Constr 0 [])) Nothing), TxInInfo ownRef own]
            , outputs = [TxOut wallet (adaValue 10_000_000) NoOutputDatum Nothing]
            , redeemers = [(Spending foreignRef, Constr 0 [I 0, I 1, some (I 1)]), (Spending ownRef, consume 0 0)]
            }
          ownRef
    , expect = consumeDefect
    }
  where
    foreignRef = TxOutRef (txIdOf 0x50) 0
    ownRef = TxOutRef (txIdOf 0x51) 0

withThreadRedeemer :: Adv -> Data -> Tx -> Tx
withThreadRedeemer a r tx = tx {redeemers = [(p, if p == Spending (threadRefOf a) then r else d) | (p, d) <- tx.redeemers]}

consumeCases :: [Case]
consumeCases =
  [ consumeCaseTx "ConsumeCarrier releases the carrier to its thread" Accept middleB id
  , consumeCaseTx "ConsumeCarrier releases the carrier listed first" Accept lastA id
  , consumeCaseTx
      "ConsumeCarrier thread input at this script with a stake credential"
      Accept
      middleB
      (onInput (threadRefOf middleB) (withAddress stakedAvail))
  , consumeCaseTx
      "ConsumeCarrier thread input at another script"
      consumeDefect
      middleB
      (onInput (threadRefOf middleB) (withAddress (scriptAddr otherH)))
  , stealCase
      "ConsumeCarrier releases a carrier to a foreign input"
      (TxOut availAddr (adaValue carrierLovelace) (inline (publicationOf (advStep middleB))) Nothing)
  , stealCase
      "ConsumeCarrier releases the terminal accumulator to a foreign input"
      (TxOut availAddr terminalValue (inline (terminalDatum false)) Nothing)
  , stealCase
      "ConsumeCarrier releases the challenge record to a foreign input"
      (TxOut availAddr (value 3_000_000 [(availCs, tok challengeName, 1)]) (inline (Constr 0 [B challengerKey])) Nothing)
  , stealCase
      "ConsumeCarrier releases a tranche thread to a foreign input"
      (TxOut availAddr (value threadLovelace [trancheToken firstA]) (inline (advThreadIn firstA)) Nothing)
  , consumeCaseTx
      "ConsumeCarrier thread redeemer is a ConsumeCarrier"
      Reject
      middleB
      (withThreadRedeemer middleB (consume 1 1))
  , consumeCaseTx
      "ConsumeCarrier thread redeemer names no previous carrier"
      Reject
      middleB
      (withThreadRedeemer middleB (Constr 0 [I 1, I 0, none]))
  , consumeCaseTx
      "ConsumeCarrier thread redeemer names another input"
      Reject
      middleB
      (withThreadRedeemer middleB (Constr 0 [I 1, I 0, some (I 0)]))
  , consumeCaseTx
      "ConsumeCarrier redeemer index names the carrier's own redeemer"
      Reject
      middleB
      (withConsume (consume 0 1))
  , consumeCaseTx
      "ConsumeCarrier redeemer index names another thread's advance"
      Reject
      middleB
      ( \tx ->
          withConsume
            (consume 0 2)
            tx
              { inputs = tx.inputs <> [TxInInfo strayRef (TxOut availAddr (value threadLovelace [trancheToken middleB]) (inline (advThreadIn middleB)) Nothing)]
              , redeemers = tx.redeemers <> [(Spending strayRef, advRedeemer middleB)]
              }
      )
  , consumeCaseTx "ConsumeCarrier thread input index -1" Reject middleB (withConsume (consume (-1) 0))
  , consumeCaseTx "ConsumeCarrier redeemer index past the end" Reject middleB (withConsume (consume 0 2))
  , -- The thread's redeemer is the first, so a read from the start would find it.
    consumeCaseTx "ConsumeCarrier thread redeemer index -1" Reject middleB (withConsume (consume 0 (-1)))
  , -- The carrier is input 0, so a read from the start would find it.
    consumeCaseTx
      "ConsumeCarrier thread redeemer names previous carrier -1"
      Reject
      lastA
      (withThreadRedeemer lastA (Constr 0 [I 0, I 1, some (I (-1))]))
  , consumeCaseTx
      "ConsumeCarrier with an extra field"
      (ShapeOnly "the arm reads both indices and checks what they name; the extra field is read by nothing and decides nothing")
      middleB
      (withConsume (Constr 1 [I 0, I 0, I 9]))
  , consumeCaseTx
      "ConsumeCarrier thread's AdvanceTranche with an extra field"
      (ShapeOnly "the thread input is at this script, so this validator runs on it with this redeemer as AdvanceTranche, reading and checking its three fields by position; the extra field is read by neither run")
      middleB
      (withThreadRedeemer middleB (Constr 0 [I 1, I 0, some (I 1), I 9]))
  ]
  where
    strayRef = TxOutRef (txIdOf 0xf0) 0

-- * Coordinate

t3 :: TxId
t3 = txIdOf 0x33

refAt :: Integer -> TxOutRef
refAt = TxOutRef t3

coordinate :: Integer -> Data
coordinate i = Constr 2 [I i]

settleR :: Integer -> Integer -> Data -> Data
settleR terminal tranche carrier = Constr 1 [I 0, I 0, I terminal, I 0, I tranche, carrier]

closeR, timeoutR :: Integer -> Integer -> Data
closeR record terminal = Constr 2 [I 0, I 0, I record, I terminal, I (-1), I (-1), I 0]
timeoutR record terminal = Constr 3 [I 0, I 0, I record, I terminal, I 0, I 2, I 0, I 0]

-- | Three inputs at the availability address, each spent with Coordinate
-- naming the mint redeemer, which comes after the three spend redeemers.
coordinateTx :: Data -> Tx
coordinateTx mintRedeemer =
  emptyTx
    { inputs =
        [ TxInInfo (refAt 0) (TxOut availAddr (value 12_000_000 [(availCs, tok terminalName, 1)]) (inline (Constr 0 [])) Nothing)
        , TxInInfo (refAt 1) (TxOut availAddr (value 5_000_000 [(availCs, tok (trancheName 0), 1)]) (inline (Constr 1 [])) Nothing)
        , TxInInfo (refAt 2) (TxOut availAddr (adaValue 2_000_000) (inline (Constr 0 [])) Nothing)
        ]
    , outputs = [walletOut]
    , mint = [(availCs, tok (trancheName 0), -1)]
    , redeemers = [(Spending (refAt i), coordinate 3) | i <- [0, 1, 2]] <> [(Minting availCs, mintRedeemer)]
    }

coordinateCase :: String -> Expect -> Integer -> Tx -> Case
coordinateCase label verdict own tx =
  Case {name = label, params = defaultParams, scriptContext = spendingContext tx (refAt own), expect = verdict}

coordinateCases :: [Case]
coordinateCases =
  [ coordinateCase "Coordinate SettleTranche releases the terminal accumulator" Accept 0 settleAll
  , coordinateCase "Coordinate SettleTranche releases the tranche" Accept 1 settleAll
  , coordinateCase "Coordinate SettleTranche releases the carrier" Accept 2 settleAll
  , -- Aiken's `or` is lazy: once the terminal accumulator is this input, the
    -- tranche index is never read.
    coordinateCase
      "Coordinate SettleTranche terminal first, tranche index past the end"
      Accept
      0
      (coordinateTx (settleR 0 9 none))
  , coordinateCase "Coordinate CloseChallenge releases the record" Accept 0 (coordinateTx (closeR 0 1))
  , coordinateCase "Coordinate CloseChallenge releases the terminal accumulator" Accept 1 (coordinateTx (closeR 0 1))
  , coordinateCase "Coordinate TimeoutChallenge releases the record" Accept 0 (coordinateTx (timeoutR 0 1))
  , coordinateCase "Coordinate TimeoutChallenge releases the terminal accumulator" Accept 1 (coordinateTx (timeoutR 0 1))
  , coordinateCase
      "Coordinate under OpenChallenge"
      Reject
      0
      (coordinateTx (Constr 0 [I 0, I 0, I 0, I 0, I 0, I 0, I 1, I 2, B challengerKey]))
  , coordinateCase "Coordinate SettleTranche names other inputs" Reject 2 (coordinateTx (settleR 0 1 none))
  , coordinateCase
      "Coordinate SettleTranche not naming this input, a later index past the end"
      Reject
      2
      (coordinateTx (settleR 0 9 (some (I 2))))
  , coordinateCase "Coordinate CloseChallenge names other inputs" Reject 2 (coordinateTx (closeR 0 1))
  , coordinateCase "Coordinate TimeoutChallenge names other inputs" Reject 2 (coordinateTx (timeoutR 0 1))
  , coordinateCase
      "Coordinate mint redeemer index names a spend redeemer"
      Reject
      0
      (withCoordinate 0 settleAll)
  , coordinateCase
      "Coordinate mint redeemer index names another policy's SettleTranche"
      Reject
      0
      ( withCoordinate
          3
          (coordinateTx (settleR 0 1 (some (I 2))))
            { mint = [(availCs, tok (trancheName 0), -1), (otherCs, tok "x", 1)]
            , outputs = [TxOut wallet (value 3_000_000 [(otherCs, tok "x", 1)]) NoOutputDatum Nothing]
            , redeemers =
                [(Spending (refAt i), coordinate 3) | i <- [0, 1, 2]]
                  <> [(Minting availCs, settleR 2 2 none), (Minting otherCs, settleR 0 1 (some (I 2)))]
            }
      )
  , coordinateCase "Coordinate mint redeemer index -1" Reject 0 (withCoordinate (-1) settleAll)
  , -- This input is input 0, so a read from the start would find it.
    coordinateCase "Coordinate SettleTranche terminal index -1" Reject 0 (coordinateTx (settleR (-1) 1 none))
  , coordinateCase "Coordinate mint redeemer index past the end" Reject 0 (withCoordinate 4 settleAll)
  , coordinateCase
      "Coordinate with an extra field"
      (ShapeOnly "the arm reads the mint redeemer index and checks the redeemer it names; the extra field is read by nothing and decides nothing")
      0
      (settleAll {redeemers = [(Spending (refAt i), Constr 2 [I 3, I 9]) | i <- [0, 1, 2]] <> [(Minting availCs, settleR 0 1 (some (I 2)))]})
  , coordinateCase
      "Coordinate SettleTranche with an extra field"
      (ShapeOnly "the arm reads the constructor and the input indices it names and checks them; the redeemer sits at Mint(own policy), so this policy's mint handler must run, and this arm adds no other condition")
      1
      (coordinateTx (extraField (settleR 0 1 (some (I 2)))))
  , coordinateCase
      "Coordinate CloseChallenge with only the fields read"
      (ShapeOnly "the arm reads the constructor and the input indices it names and checks them; the redeemer sits at Mint(own policy), so this policy's mint handler must run, and this arm adds no other condition")
      0
      (coordinateTx (Constr 2 [I 0, I 0, I 0, I 1]))
  , coordinateCase
      "Coordinate TimeoutChallenge unread field of the wrong kind"
      (ShapeOnly "the arm reads the constructor and the input indices it names and checks them; the redeemer sits at Mint(own policy), so this policy's mint handler must run, and this arm adds no other condition")
      1
      (coordinateTx (setField 7 (B "x") (timeoutR 0 1)))
  ]
  where
    settleAll = coordinateTx (settleR 0 1 (some (I 2)))
    withCoordinate i tx = tx {redeemers = [(p, if p == Spending (refAt 0) then coordinate i else d) | (p, d) <- tx.redeemers]}

-- * DetachTerminal

terminalDatum :: Data -> Data
terminalDatum detached =
  Constr
    0
    [ B hubH
    , B headerHash
    , B challengeName
    , I 1
    , B (bs 32 0x0f)
    , false
    , I deadline
    , B challengerKey
    , I 9_000_000
    , detached
    ]

hubDatum :: Data
hubDatum =
  Constr 0 $
    (B <$> [bs 28 0x41, bs 28 0x42, bs 28 0x43, otherH, sqH, otherH, otherH, otherH, otherH, otherH])
      <> replicate 10 (toData (scriptAddr otherH))
      <> [toData (scriptAddr otherH), B otherH, B (bs 28 0x54), toData (scriptAddr otherH)]

hubRefIn :: TxOutRef -> Data -> TxInInfo
hubRefIn ref d = TxInInfo ref (TxOut (scriptAddr hubH) (value 2_000_000 [(hubCs, tok "MIDGARD_HUB_ORACLE", 1)]) (inline d) Nothing)

terminalRef, nodeRef, hubRef :: TxOutRef
terminalRef = TxOutRef (txIdOf 0x34) 0
nodeRef = TxOutRef (txIdOf 0x34) 1
hubRef = TxOutRef (txIdOf 0x35) 0

terminalValue :: Value
terminalValue = value 12_000_000 [(availCs, tok terminalName, 1)]

blockToken :: (CurrencySymbol, TokenName, Integer)
blockToken = (sqCs, tok ("MBLC" <> headerHash), -1)

detachTx :: Tx
detachTx =
  emptyTx
    { inputs =
        [ TxInInfo terminalRef (TxOut availAddr terminalValue (inline (terminalDatum false)) Nothing)
        , TxInInfo nodeRef (TxOut (scriptAddr sqH) (value 3_000_000 [(sqCs, tok ("MBLC" <> headerHash), 1)]) (inline (Constr 0 [])) Nothing)
        ]
    , referenceInputs = [hubRefIn hubRef hubDatum]
    , outputs = [TxOut availAddr terminalValue (inline (terminalDatum true)) Nothing]
    , mint = [blockToken]
    , redeemers =
        [ (Spending terminalRef, detach 0 0)
        , (Spending nodeRef, Constr 0 [])
        , (Minting sqCs, Constr 3 [I 0])
        ]
    }

detach :: Integer -> Integer -> Data
detach hubIndex outputIndex = Constr 3 [I hubIndex, I outputIndex]

detachCase :: String -> Expect -> Tx -> Case
detachCase label verdict tx = Case {name = label, params = defaultParams, scriptContext = spendingContext tx terminalRef, expect = verdict}

withDetach :: Data -> Tx -> Tx
withDetach r tx = tx {redeemers = [(p, if p == Spending terminalRef then r else d) | (p, d) <- tx.redeemers]}

-- | The terminal's datum changed on both sides.
withTerminal :: (Data -> Data) -> Tx -> Tx
withTerminal f = onInput terminalRef (withDatum (f (terminalDatum false))) . onOutput 0 (withDatum (f (terminalDatum true)))

withWritten :: Data -> Tx -> Tx
withWritten d = onOutput 0 (withDatum d)

detachCases :: [Case]
detachCases =
  [ detachCase "DetachTerminal detaches the terminal of a removed header" Accept detachTx
  , detachCase
      "DetachTerminal terminal output second, hub reference among others, other burns"
      Accept
      ( withDetach
          (detach 1 1)
          detachTx
            { referenceInputs = [walletIn (TxOutRef (txIdOf 0x20) 0), hubRefIn hubRef hubDatum, walletIn (TxOutRef (txIdOf 0xf0) 0)]
            , outputs = [walletOut, TxOut availAddr terminalValue (inline (terminalDatum true)) Nothing]
            , mint = [blockToken, (sqCs, tok "MBLCzz", -1)]
            , inputs = detachTx.inputs <> [TxInInfo (TxOutRef (txIdOf 0x36) 0) (TxOut (scriptAddr sqH) (value 3_000_000 [(sqCs, tok "MBLCzz", 1)]) (inline (Constr 0 [])) Nothing)]
            , redeemers = [(Spending (TxOutRef (txIdOf 0x36) 0), Constr 0 [])] <> detachTx.redeemers
            }
      )
  , detachCase "DetachTerminal already detached" Reject (onInput terminalRef (withDatum (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal header not burned" Reject detachTx {mint = [(sqCs, tok "MBLCzz", -1)]}
  , detachCase "DetachTerminal header minted" Reject detachTx {mint = [(sqCs, tok ("MBLC" <> headerHash), 1)]}
  , detachCase
      "DetachTerminal header burned under another policy"
      Reject
      detachTx
        { mint = [(sqCs, tok "MBLCzz", -1), (otherCs, tok ("MBLC" <> headerHash), -1)]
        , redeemers = (Minting otherCs, Constr 0 []) : detachTx.redeemers
        }
  , detachCase
      "DetachTerminal hub reference without the hub token"
      Reject
      detachTx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr hubH) (adaValue 2_000_000) (inline hubDatum) Nothing)]}
  , detachCase
      "DetachTerminal hub reference with a second token"
      Reject
      detachTx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr hubH) (value 2_000_000 [(hubCs, tok "MIDGARD_HUB_ORACLE", 1), (otherCs, tok "x", 1)]) (inline hubDatum) Nothing)]}
  , detachCase
      "DetachTerminal hub token at another script"
      Reject
      detachTx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr otherH) (value 2_000_000 [(hubCs, tok "MIDGARD_HUB_ORACLE", 1)]) (inline hubDatum) Nothing)]}
  , detachCase "DetachTerminal hub reference index past the end" Reject (withDetach (detach 1 0) detachTx)
  , detachCase "DetachTerminal hub reference index -1" Reject (withDetach (detach (-1) 0) detachTx)
  , detachCase "DetachTerminal terminal of another deployment" Reject (withTerminal (setField 0 (B otherH)) detachTx)
  , detachCase
      "DetachTerminal terminal input without its token"
      Reject
      (onOutput 0 (withValue (adaValue 12_000_000)) (onInput terminalRef (withValue (adaValue 12_000_000)) detachTx))
  , detachCase "DetachTerminal challenge name of 31 bytes" Reject (withTerminal (setField 2 (B (BS.drop 1 challengeName))) detachTx)
  , detachCase "DetachTerminal output at another script" Reject (onOutput 0 (withAddress (scriptAddr otherH)) detachTx)
  , detachCase "DetachTerminal output one lovelace short" Reject (onOutput 0 (withValue (value 11_999_999 [(availCs, tok terminalName, 1)])) detachTx)
  , detachCase "DetachTerminal output with a reference script" Reject (onOutput 0 withScript detachTx)
  , detachCase "DetachTerminal output datum by hash" Reject (onOutput 0 byHash detachTx)
  , detachCase "DetachTerminal output not marked detached" Reject (withWritten (terminalDatum false) detachTx)
  , detachCase "DetachTerminal output with a detached flag carrying a field" Reject (withWritten (terminalDatum (Constr 1 [I 0])) detachTx)
  , detachCase "DetachTerminal output with another remaining lovelace" Reject (withWritten (setField 8 (I 1) (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output with another folded accumulator" Reject (withWritten (setField 4 (B (bs 32 1)) (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output with the timed-out flag flipped" Reject (withWritten (setField 5 true (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output with an extra field" Reject (withWritten (extraField (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output index past the end" Reject (withDetach (detach 0 1) detachTx)
  , -- The terminal output is output 0, so a read from the start would find it.
    detachCase "DetachTerminal output index -1" Reject (withDetach (detach 0 (-1)) detachTx)
  , detachCase "DetachTerminal output of another deployment" Reject (withWritten (setField 0 (B otherH) (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output of another header" Reject (withWritten (setField 1 (B (bs 28 0x5d)) (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output of another challenge" Reject (withWritten (setField 2 (B ("DACH" <> bs 28 0xc5)) (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output with another next tranche" Reject (withWritten (setField 3 (I 2) (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output with another deadline" Reject (withWritten (setField 6 (I (deadline + 1)) (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal output with another challenger" Reject (withWritten (setField 7 (B otherH) (terminalDatum true)) detachTx)
  , detachCase "DetachTerminal spent timed-out flag of constructor 2" Reject (withTerminal (setField 5 (Constr 2 [])) detachTx)
  , detachCase
      "DetachTerminal spent terminal with an extra field"
      (ShapeOnly "the spent terminal is read by position and the written one must equal it field by field in exactly ten fields, so the extra field reaches no output")
      (onInput terminalRef (withDatum (extraField (terminalDatum false))) detachTx)
  , detachCase
      "DetachTerminal spent terminal under constructor 1"
      (ShapeOnly "the spent constructor index is not read; the written terminal is constructor 0 with exactly ten fields equal to those read, so the index reaches no output")
      (onInput terminalRef (withDatum (retag 1 (terminalDatum false))) detachTx)
  , detachCase
      "DetachTerminal spent detached flag False with a field"
      (ShapeOnly "the flag's constructor is read, False as required; the written flag is exactly True, so the field reaches no output")
      (onInput terminalRef (withDatum (terminalDatum (Constr 0 [I 0]))) detachTx)
  , detachCase
      "DetachTerminal hub datum with an extra field"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token and its field 4, the state-queue policy, is read and used; a trailing field changes no field read")
      detachTx {referenceInputs = [hubRefIn hubRef (extraField hubDatum)]}
  , detachCase
      "DetachTerminal with an extra field"
      (ShapeOnly "the arm reads both indices and checks what they name; the extra field is read by nothing and decides nothing")
      (withDetach (Constr 3 [I 0, I 0, I 9]) detachTx)
  ]

-- * Mint

yieldHash :: Integer -> ByteString
yieldHash arm = bs 28 (0xb0 + fromInteger arm)

roleOf :: Integer -> ByteString
roleOf = \case
  0 -> "AvailabilityChallengeOpenYield"
  1 -> "AvailabilityChallengeSettleYield"
  2 -> "AvailabilityChallengeCloseYield"
  _ -> "AvailabilityChallengeExpiryYield"

-- | A redeemer of the arm, well-formed for Aiken's cast, naming the yield
-- reference input at the index.
mintR :: Integer -> Integer -> Data
mintR arm i = case arm of
  0 -> Constr 0 [I i, I 0, I 0, I 0, I 0, I 0, I 1, I 2, B challengerKey]
  1 -> Constr 1 [I i, I 0, I 0, I 0, I 0, none]
  2 -> Constr 2 [I i, I 0, I 0, I 0, I 0, I 0, I 0]
  _ -> Constr 3 [I i, I 0, I 0, I 0, I 0, I 0, I 0, I 0]

yieldRef :: TxOutRef
yieldRef = TxOutRef (txIdOf 0x40) 0

yieldRefIn :: ByteString -> [(CurrencySymbol, TokenName, Integer)] -> Maybe ByteString -> TxInInfo
yieldRefIn h assets script = TxInInfo yieldRef (TxOut (scriptAddr h) (value 20_000_000 assets) NoOutputDatum (ScriptHash . toBuiltin <$> script))

yieldCredential :: ByteString -> Credential
yieldCredential = ScriptCredential . ScriptHash . toBuiltin

-- | A mint under the arm whose yield script is the given hash, carrying the
-- given role.
yieldTx :: Integer -> ByteString -> ByteString -> Tx
yieldTx arm h role =
  emptyTx
    { inputs = [walletIn (TxOutRef (txIdOf 0x21) 0)]
    , referenceInputs = [yieldRefIn h [(authCs, tok role, 1)] (Just h)]
    , outputs = [TxOut availAddr (value 3_000_000 [(availCs, tok challengeName, 1)]) (inline (Constr 0 [])) Nothing]
    , mint = [(availCs, tok challengeName, 1)]
    , withdrawals = [(yieldCredential h, 0)]
    , redeemers = [(Minting availCs, mintR arm 0), (Rewarding (yieldCredential h), Constr 0 [])]
    }

honestYield :: Integer -> Tx
honestYield arm = yieldTx arm (yieldHash arm) (roleOf arm)

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx = Case {name = label, params = defaultParams, scriptContext = mintingContext tx availCs, expect = verdict}

withMintRedeemer :: Data -> Tx -> Tx
withMintRedeemer r tx = tx {redeemers = [(p, if p == Minting availCs then r else d) | (p, d) <- tx.redeemers]}

openTx :: Tx
openTx = honestYield 0

mintCases :: [Case]
mintCases =
  [ mintCase "OpenChallenge" Accept openTx
  , mintCase "SettleTranche" Accept (honestYield 1)
  , mintCase "CloseChallenge" Accept (honestYield 2)
  , mintCase "TimeoutChallenge" Accept (honestYield 3)
  , mintCase
      "OpenChallenge, yield reference second among other withdrawals and redeemers"
      Accept
      ( withMintRedeemer
          (mintR 0 1)
          openTx
            { referenceInputs = [walletIn (TxOutRef (txIdOf 0x20) 0), yieldRefIn (yieldHash 0) [(authCs, tok (roleOf 0), 1)] (Just (yieldHash 0)), walletIn (TxOutRef (txIdOf 0xf0) 0)]
            , withdrawals = [(yieldCredential otherH, 0), (yieldCredential (yieldHash 0), 0), (PubKeyCredential (PubKeyHash (toBuiltin walletKey)), 5)]
            , redeemers =
                [ (Minting availCs, mintR 0 1)
                , (Rewarding (yieldCredential otherH), Constr 0 [])
                , (Rewarding (yieldCredential (yieldHash 0)), Constr 0 [])
                ]
            }
      )
  , mintCase "OpenChallenge names the settle yield" Reject (withMintRedeemer (mintR 0 0) (honestYield 1))
  , mintCase "SettleTranche names the close yield" Reject (withMintRedeemer (mintR 1 0) (honestYield 2))
  , mintCase "CloseChallenge names the timeout yield" Reject (withMintRedeemer (mintR 2 0) (honestYield 3))
  , mintCase "TimeoutChallenge names the open yield" Reject (withMintRedeemer (mintR 3 0) openTx)
  , mintCase "OpenChallenge yield index -1" Reject (withMintRedeemer (mintR 0 (-1)) openTx)
  , mintCase "OpenChallenge yield index past the end" Reject (withMintRedeemer (mintR 0 1) openTx)
  , mintCase
      "OpenChallenge yield reference without a reference script"
      Reject
      openTx {referenceInputs = [yieldRefIn (yieldHash 0) [(authCs, tok (roleOf 0), 1)] Nothing]}
  , mintCase
      "OpenChallenge yield role in quantity two"
      Reject
      openTx {referenceInputs = [yieldRefIn (yieldHash 0) [(authCs, tok (roleOf 0), 2)] (Just (yieldHash 0))]}
  , mintCase
      "OpenChallenge yield reference with a second role"
      Reject
      openTx {referenceInputs = [yieldRefIn (yieldHash 0) [(authCs, tok (roleOf 0), 1), (authCs, tok (roleOf 1), 1)] (Just (yieldHash 0))]}
  , mintCase
      "OpenChallenge yield role under another policy"
      Reject
      openTx {referenceInputs = [yieldRefIn (yieldHash 0) [(otherCs, tok (roleOf 0), 1)] (Just (yieldHash 0))]}
  , mintCase
      "OpenChallenge yield reference with an unrelated token too"
      Accept
      openTx {referenceInputs = [yieldRefIn (yieldHash 0) [(authCs, tok (roleOf 0), 1), (otherCs, tok "x", 1)] (Just (yieldHash 0))]}
  , mintCase
      "OpenChallenge no withdrawal of the yield"
      Reject
      openTx {withdrawals = [], redeemers = [(Minting availCs, mintR 0 0)]}
  , mintCase "OpenChallenge yield withdraws one lovelace" Reject openTx {withdrawals = [(yieldCredential (yieldHash 0), 1)]}
  , mintCase
      "OpenChallenge withdraws by another script"
      Reject
      openTx
        { withdrawals = [(yieldCredential otherH, 0)]
        , redeemers = [(Minting availCs, mintR 0 0), (Rewarding (yieldCredential otherH), Constr 0 [])]
        }
  , mintCase
      "OpenChallenge yield withdrawal without its redeemer"
      (ProvenRedundant "L17: a withdrawal from a Plutus script has a redeemer")
      openTx {redeemers = [(Minting availCs, mintR 0 0)]}
  , mintCase "unknown constructor 4" Reject (withMintRedeemer (Constr 4 [I 0]) openTx)
  , mintCase
      "OpenChallenge with an extra field"
      (ShapeOnly "the handler reads the constructor, which selects the role, and the yield index, and checks the role's yield: its acceptance requires that yield script to run and adds no other condition; the fields at issue are not read")
      (withMintRedeemer (extraField (mintR 0 0)) openTx)
  , mintCase
      "OpenChallenge challenger of the wrong kind"
      (ShapeOnly "the handler reads the constructor, which selects the role, and the yield index, and checks the role's yield: its acceptance requires that yield script to run and adds no other condition; the fields at issue are not read")
      (withMintRedeemer (setField 8 (I 6) (mintR 0 0)) openTx)
  , mintCase
      "SettleTranche with only the yield index"
      (ShapeOnly "the handler reads the constructor, which selects the role, and the yield index, and checks the role's yield: its acceptance requires that yield script to run and adds no other condition; the fields at issue are not read")
      (withMintRedeemer (Constr 1 [I 0]) (honestYield 1))
  ]

-- * Spend dispatch and purposes

spendCases :: [Case]
spendCases =
  advanceCases
    <> consumeCases
    <> coordinateCases
    <> detachCases
    <> [ detachCase "spend unknown constructor 4" Reject (withDetach (Constr 4 [I 0, I 0]) detachTx)
       ]

purposeCases :: [Case]
purposeCases =
  [ Case
      { name = "rewarding purpose"
      , params = defaultParams
      , scriptContext =
          rewardingContext
            openTx
              { withdrawals = [(yieldCredential (yieldHash 0), 0), (yieldCredential availabilityH, 0)]
              , redeemers = (Rewarding (yieldCredential availabilityH), mintR 0 0) : openTx.redeemers
              }
            (yieldCredential availabilityH)
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = defaultParams
      , scriptContext =
          let cert = TxCertRegStaking (yieldCredential availabilityH) Nothing
           in certifyingContext (openTx {certs = [cert], redeemers = (Certifying 0 cert, mintR 0 0) : openTx.redeemers}) 0
      , expect = Reject
      }
  ]
