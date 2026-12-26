module Validators.AvailabilityChallengeYields.Open (
  tests,

  -- * Fixtures shared with the settle tests
  P (..),
  Desc (..),
  defaultP,
  paramsData,
  canonical,
  descData,
  commitmentData,
  initialLovelaces,
  reserveOf,
  bs,
  blake,
  hashData,
  availabilityH,
  hubH,
  otherH,
  challengerKey,
  walletKey,
  availCs,
  otherCs,
  cs,
  tok,
  scriptAddr,
  availAddr,
  stakedAvail,
  wallet,
  txIdOf,
  inline,
  none,
  some,
  false,
  true,
  headerHash,
  challengeName,
  challengerRef,
  trancheName,
  terminalName,
  startAcc,
  terminalStart,
  closedRange,
  walletIn,
  walletOut,
  onInput,
  onOutput,
  withDatum,
  withValue,
  withAddress,
  withScript,
  byHash,
  extraField,
  setField,
  retag,
  onField,
  onDatum,
  datumOf,
  yieldCredential,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "availability_challenge_yields.open"
    [ differentialPort ledger "availability_challenge_yields.open.withdraw" openCases
    , differentialPort ledger "availability_challenge_yields.open.else" purposeCases
    ]

-- * Bytes, hashes and names

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

blake224 :: ByteString -> ByteString
blake224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

-- | @hash_domain_and_data@.
hashData :: ByteString -> Data -> ByteString
hashData domain d = blake (domain <> serialised d)

availabilityH, hubH, sqH, otherH, challengerKey, walletKey, openYieldH :: ByteString
availabilityH = bs 28 0xa1
hubH = bs 28 0x11
sqH = bs 28 0x22
otherH = bs 28 0x44
challengerKey = bs 28 0x66
walletKey = bs 28 0x77
openYieldH = bs 28 0xb0

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tok :: ByteString -> TokenName
tok = TokenName . toBuiltin

availCs, hubCs, sqCs, otherCs :: CurrencySymbol
availCs = cs availabilityH
hubCs = cs hubH
sqCs = cs sqH
otherCs = cs otherH

scriptAddr :: ByteString -> Address
scriptAddr h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

keyAddr :: ByteString -> Address
keyAddr k = Address (PubKeyCredential (PubKeyHash (toBuiltin k))) Nothing

availAddr, stakedAvail, wallet :: Address
availAddr = scriptAddr availabilityH
stakedAvail = Address (ScriptCredential (ScriptHash (toBuiltin availabilityH))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin walletKey)))))
wallet = keyAddr walletKey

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

yieldCredential :: ByteString -> Credential
yieldCredential = ScriptCredential . ScriptHash . toBuiltin

headerHash :: ByteString
headerHash = bs 28 0x5c

challengerRef :: TxOutRef
challengerRef = TxOutRef (txIdOf 0x32) 0

-- | @challenge_asset_name_v1@ of an outref.
challengeNameOf :: TxOutRef -> ByteString
challengeNameOf ref = "DACH" <> blake224 (serialised (toData ref))

challengeName :: ByteString
challengeName = challengeNameOf challengerRef

trancheNameOf :: ByteString -> Integer -> ByteString
trancheNameOf n i = "DT" <> BS.drop 4 n <> BS.pack [fromIntegral i, 0]

trancheName :: Integer -> ByteString
trancheName = trancheNameOf challengeName

terminalNameOf :: ByteString -> ByteString
terminalNameOf n = "DACT" <> BS.drop 4 n

terminalName :: ByteString
terminalName = terminalNameOf challengeName

-- | Inclusive bounds from @lo@ to @hi - 1@.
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

datumOf :: TxOut -> Data
datumOf o = case txOutDatum o of
  OutputDatum (Datum d) -> builtinDataToData d
  _ -> error "datumOf: no inline datum"

-- | Changes an output's inline datum.
onDatum :: (Data -> Data) -> TxOut -> TxOut
onDatum f o = withDatum (f (datumOf o)) o

-- | Appends a field to a constructor.
extraField :: Data -> Data
extraField (Constr i fs) = Constr i (fs <> [I 7])
extraField d = d

-- | Replaces field @n@ of a constructor.
setField :: Int -> Data -> Data -> Data
setField n x (Constr i fs) = Constr i [if k == n then x else f | (k, f) <- zip [0 ..] fs]
setField _ _ d = d

-- | Changes field @n@ of a constructor.
onField :: Int -> (Data -> Data) -> Data -> Data
onField n f (Constr i fs) = Constr i [if k == n then f x else x | (k, x) <- zip [0 ..] fs]
onField _ _ d = d

-- | Changes the first element of a list.
onFirst :: (Data -> Data) -> Data -> Data
onFirst f (List (x : xs)) = List (f x : xs)
onFirst _ d = d

retag :: Integer -> Data -> Data
retag i (Constr _ fs) = Constr i fs
retag _ d = d

-- * Parameters

data P = P
  { pChunk, pTranche, pMaxCount, pBond, pMaxOpen, pMaxPub, pMaxSettle, pMaxClose, pMaxTimeout, pRecord :: Integer
  }

defaultP :: P
defaultP =
  P
    { pChunk = 4
    , pTranche = 8
    , pMaxCount = 16
    , pBond = 100_000_001
    , pMaxOpen = 500_000
    , pMaxPub = 500_000
    , pMaxSettle = 300_000
    , pMaxClose = 1_000_000
    , pMaxTimeout = 1_200_000
    , pRecord = 27_000_000
    }

paramsData :: P -> Data
paramsData p =
  Constr 0 $
    [Constr 0 [I (pChunk p), I (pTranche p), I (pMaxCount p)]]
      <> fmap I [500_000_000, pBond p, pMaxOpen p, pMaxPub p, pMaxSettle p, pMaxClose p, pMaxTimeout p, 100_000_000, 5_000_000, 5_000_000, pRecord p]

reserveOf :: P -> Integer
reserveOf p = if pMaxClose p > pMaxTimeout p then pMaxClose p else pMaxTimeout p

ceilDiv :: Integer -> Integer -> Integer
ceilDiv a b = (a + b - 1) `div` b

-- * Commitments

data Desc = Desc
  { dsIndex, dsStart, dsLength, dsCount :: Integer
  , dsCommitment, dsTerminal :: ByteString
  }

descData :: Desc -> Data
descData d = Constr 0 [I (dsIndex d), I (dsStart d), I (dsLength d), I (dsCount d), B (dsCommitment d), B (dsTerminal d)]

-- | The canonical descriptors of a payload.
canonical :: P -> Integer -> [Desc]
canonical p payload = go 0 0
  where
    go i o
      | o >= payload = []
      | otherwise =
          let l = min (payload - o) (pTranche p)
           in Desc i o l (ceilDiv l (pChunk p)) (bs 32 (0x40 + fromIntegral i)) (bs 32 (0x80 + fromIntegral i)) : go (i + 1) (o + l)

geometryData :: P -> Data
geometryData p = Constr 0 [I (pChunk p), I (pTranche p), I (pMaxCount p)]

commitmentData :: P -> Integer -> [Desc] -> Data
commitmentData p payload ds = Constr 0 [I 1, B hubH, B headerHash, I payload, geometryData p, List (descData <$> ds)]

-- | @tranche_initial_lovelaces_v1@, as Aiken computes it: two walks, floor division.
initialLovelaces :: P -> [Desc] -> [Integer]
initialLovelaces p ds =
  let n = toInteger (length ds)
      publications = sum [ceilDiv (dsLength d) (pChunk p) * pMaxPub p | d <- ds]
      distributable = pBond p - publications - n * pMaxSettle p - reserveOf p
      (base, remainder) = distributable `divMod` n
   in [ceilDiv (dsLength d) (pChunk p) * pMaxPub p + pMaxSettle p + base + (if i < remainder then 1 else 0) | (i, d) <- zip [0 ..] ds]

startAcc :: Desc -> ByteString
startAcc d =
  hashData "MidgardDaAvailabilityTrancheStartV1" (Constr 0 [I 1, B hubH, B headerHash, I (dsIndex d), I (dsStart d), I (dsLength d)])

terminalStart :: ByteString -> ByteString
terminalStart n = hashData "MidgardDaAvailabilityTerminalStartV1" (Constr 0 [I 1, B hubH, B headerHash, B n])

-- * The state queue

hubDatum :: Data
hubDatum =
  Constr 0 $
    (B <$> [bs 28 0x41, bs 28 0x42, bs 28 0x43, otherH, sqH, otherH, otherH, otherH, otherH, otherH])
      <> replicate 10 (toData (scriptAddr otherH))
      <> [toData (scriptAddr otherH), B otherH, B (bs 28 0x54), toData (scriptAddr otherH)]

hubRef :: TxOutRef
hubRef = TxOutRef (txIdOf 0x35) 0

hubRefIn :: Data -> TxInInfo
hubRefIn d = TxInInfo hubRef (TxOut (scriptAddr hubH) (value 2_000_000 [(hubCs, tok "MIDGARD_HUB_ORACLE", 1)]) (inline d) Nothing)

-- | A well-formed HeaderV1: nine roots, fourteen counts and times, two hashes, the version.
header :: Data
header =
  Constr 0 $
    replicate 9 (B (bs 32 0x0e))
      <> fmap I [1, 0, 1, 0, 1, 2, 0, 9_000, 10_000, 7, 0, 44, 155_381, 0]
      <> [B (bs 28 0x0a), B (bs 28 0x0c), I 1]

nodeDatum :: Data -> Integer -> ByteString -> Data -> Data -> Data -> Data
nodeDatum h blockTime da challenge fraud link = Constr 0 [Constr 1 [Constr 0 [h, I blockTime, B da, challenge, fraud]], link]

nodeRef :: TxOutRef
nodeRef = TxOutRef (txIdOf 0x31) 0

blockToken :: (CurrencySymbol, TokenName, Integer)
blockToken = (sqCs, tok ("MBLC" <> headerHash), 1)

-- * OpenChallenge transactions

data Open = Open
  { oP :: P
  , oPayload :: Integer
  , oDescs :: [Desc]
  -- ^ The commitment's descriptors; the outputs and the mint follow them.
  , oCommitment :: Data
  -- ^ The record's commitment, which the node attests.
  , oUpper :: Integer
  -- ^ The inclusive upper validity bound.
  , oBlockTime :: Integer
  , oFraud :: Data
  , oLink :: Data
  }

openOf :: P -> Integer -> Open
openOf p payload =
  Open
    { oP = p
    , oPayload = payload
    , oDescs = canonical p payload
    , oCommitment = commitmentData p payload (canonical p payload)
    , oUpper = 20_000
    , oBlockTime = 10_000
    , oFraud = none
    , oLink = none
    }

-- | The open with its descriptors changed, the commitment rebuilt from them.
withDescs :: [Desc] -> Open -> Open
withDescs ds o = o {oDescs = ds, oCommitment = commitmentData (oP o) (oPayload o) ds}

-- | The open with its commitment changed; the node attests the new one.
withCommitment :: (Data -> Data) -> Open -> Open
withCommitment f o = o {oCommitment = f (oCommitment o)}

deadlineOf :: Open -> Integer
deadlineOf o = oUpper o + 880_000

recordDatum :: Open -> Data
recordDatum o = Constr 0 [oCommitment o, B challengeName, B challengerKey, I (oUpper o), I (deadlineOf o)]

activeDatum :: Open -> Desc -> Data
activeDatum o d =
  Constr 0 [B hubH, B headerHash, B challengeName, descData d, I (dsStart d), B (startAcc d), none, I (deadlineOf o), B challengerKey]

terminalDatum :: Open -> Data
terminalDatum o =
  Constr 0 [B hubH, B headerHash, B challengeName, I 0, B (terminalStart challengeName), false, I (deadlineOf o), B challengerKey, I (reserveOf (oP o)), false]

daHash :: Open -> ByteString
daHash o = blake (serialised (oCommitment o))

nodeIn :: Open -> TxOut
nodeIn o = TxOut (scriptAddr sqH) (value 3_000_000 [blockToken]) (inline (nodeDatum header (oBlockTime o) (daHash o) none (oFraud o) (oLink o))) Nothing

nodeOut :: Open -> TxOut
nodeOut o =
  TxOut
    (scriptAddr sqH)
    (value 3_500_000 [blockToken])
    (inline (nodeDatum header (oBlockTime o) (daHash o) (some (Constr 0 [B challengeName])) (oFraud o) (oLink o)))
    Nothing

recordOut :: Open -> TxOut
recordOut o = TxOut availAddr (value (pRecord (oP o)) [(availCs, tok challengeName, 1)]) (inline (recordDatum o)) Nothing

trancheOuts :: Open -> [TxOut]
trancheOuts o =
  [ TxOut availAddr (value l [(availCs, tok (trancheName (dsIndex d)), 1)]) (inline (activeDatum o d)) Nothing
  | (d, l) <- zip (oDescs o) (initialLovelaces (oP o) (oDescs o))
  ]

terminalOut :: Open -> TxOut
terminalOut o = TxOut availAddr (value (reserveOf (oP o)) [(availCs, tok terminalName, 1)]) (inline (terminalDatum o)) Nothing

challengerUtxo :: TxOut
challengerUtxo = TxOut (keyAddr challengerKey) (adaValue 150_000_000) NoOutputDatum Nothing

openMint :: Open -> [(CurrencySymbol, TokenName, Integer)]
openMint o =
  [(availCs, tok challengeName, 1), (availCs, tok terminalName, 1)] <> [(availCs, tok (trancheName (dsIndex d)), 1) | d <- oDescs o]

-- | OpenChallenge with the given output indices: record, node, first tranche,
-- terminal. The node is input 0, the challenger input 1, the hub reference 0.
openR :: Integer -> Integer -> Integer -> Integer -> Data
openR record node first terminal = Constr 0 [I 0, I 0, I record, I 1, I 0, I node, I first, I terminal, B challengerKey]

openCred :: Credential
openCred = yieldCredential openYieldH

-- | Outputs: record, node, the tranches, the terminal.
openTx :: Open -> Tx
openTx o =
  emptyTx
    { inputs = [TxInInfo nodeRef (nodeIn o), TxInInfo challengerRef challengerUtxo]
    , referenceInputs = [hubRefIn hubDatum]
    , outputs = [recordOut o, nodeOut o] <> trancheOuts o <> [terminalOut o]
    , fee = 200_000
    , mint = openMint o
    , withdrawals = [(openCred, 0)]
    , validRange = closedRange (oUpper o - 1_000) (oUpper o + 1)
    , signatories = [PubKeyHash (toBuiltin challengerKey)]
    , redeemers =
        [ (Minting availCs, openR 0 1 2 (2 + toInteger (length (oDescs o))))
        , (Rewarding openCred, Constr 0 [])
        , (Spending nodeRef, Constr 1 [I 0, I 1, I 1])
        ]
    }

yieldParams :: P -> [Data]
yieldParams p = [B availabilityH, B hubH, paramsData p]

openCaseTx :: String -> Expect -> Open -> (Tx -> Tx) -> Case
openCaseTx label verdict o f =
  Case {name = label, params = yieldParams (oP o), scriptContext = rewardingContext (f (openTx o)) openCred, expect = verdict}

openCase :: String -> Expect -> Open -> Case
openCase label verdict o = openCaseTx label verdict o id

withMintRedeemer :: Data -> Tx -> Tx
withMintRedeemer r tx = tx {redeemers = [(p, if p == Minting availCs then r else d) | (p, d) <- tx.redeemers]}

-- | The default open: ten bytes in tranches of eight, chunks of four: two
-- tranches of two and one chunks, the bond's remainder going to tranche 0.
two :: Open
two = openOf defaultP 10

-- | Twenty bytes: three tranches of 8, 8 and 4 bytes.
three :: Open
three = (openOf defaultP {pBond = 100_000_002} 20) {oFraud = some (B "fraud"), oLink = some (B (bs 28 0x99))}

-- | Output indices of 'two': record 0, node 1, tranches 2 and 3, terminal 4.
recordIx, nodeIx, terminalIx :: Int
recordIx = 0
nodeIx = 1
terminalIx = 4

trancheIx :: Int -> Int
trancheIx i = 2 + i

-- | One tranche, every list reordered: outputs change, tranche, node, terminal,
-- record; another input first and the hub reference second.
reordered :: Tx
reordered =
  let o = openOf defaultP 3
      tx = openTx o
   in withMintRedeemer
        (Constr 0 [I 0, I 1, I 4, I 2, I 1, I 2, I 1, I 3, B challengerKey])
        tx
          { inputs = walletIn (TxOutRef (txIdOf 0x30) 0) : tx.inputs
          , referenceInputs = [walletIn (TxOutRef (txIdOf 0x20) 0), hubRefIn hubDatum]
          , outputs = [walletOut] <> trancheOuts o <> [nodeOut o, terminalOut o, recordOut o]
          , redeemers = [(p, if p == Spending nodeRef then Constr 1 [I 1, I 2, I 1] else d) | (p, d) <- tx.redeemers]
          }

-- | 64 tranches of one byte, the most a commitment may have.
sixtyFour :: Open
sixtyFour = openOf defaultP {pTranche = 1, pChunk = 1, pBond = 1_000_000_000} 64

-- | The 65th tranche has no tranche name.
sixtyFive :: Open
sixtyFive = openOf defaultP {pTranche = 1, pChunk = 1, pBond = 1_000_000_000} 65

-- | More than 64 KiB: the full response window, in one tranche of five chunks.
large :: Open
large = openOf defaultP {pTranche = 1_048_576, pChunk = 14_020} 65_537

-- | A bond below the reserves: the split's base is -1 with a remainder of 1
-- under floor division, 0 with a remainder of -1 under truncation.
shortBond :: Open
shortBond = openOf defaultP {pBond = 3_300_000 - 1} 10

-- | Descriptor @i@ of 'two' changed, the commitment rebuilt and attested.
descTwo :: Int -> (Desc -> Desc) -> Open
descTwo i f = withDescs [if k == i then f d else d | (k, d) <- zip [0 ..] (oDescs two)] two

-- | The written record's datum changed.
recordWith :: (Data -> Data) -> Tx -> Tx
recordWith f = onOutput recordIx (onDatum f)

-- | The continued node's StateQueueNode changed.
nodeWith :: (Data -> Data) -> Tx -> Tx
nodeWith f = onOutput nodeIx (onDatum (onField 0 (onField 0 f)))

-- | The spent node's StateQueueNode changed.
spentNodeWith :: (Data -> Data) -> Tx -> Tx
spentNodeWith f = onInput nodeRef (onDatum (onField 0 (onField 0 f)))

trancheWith :: Int -> (Data -> Data) -> Tx -> Tx
trancheWith i f = onOutput (trancheIx i) (onDatum f)

terminalWith :: (Data -> Data) -> Tx -> Tx
terminalWith f = onOutput terminalIx (onDatum f)

atUpper :: Integer -> Open
atUpper u = two {oUpper = u}

openCases :: [Case]
openCases =
  [ openCase "OpenChallenge two tranches, the last shorter" Accept two
  , openCase "OpenChallenge three tranches, a linked node with a fraud marker" Accept three
  , Case {name = "OpenChallenge one tranche, every list reordered", params = yieldParams defaultP, scriptContext = rewardingContext reordered openCred, expect = Accept}
  , openCase "OpenChallenge 64 tranches" Accept sixtyFour
  , openCase "OpenChallenge payload above 64 KiB" Accept large
  , openCase "OpenChallenge bond below the reserves, split by floor division" Accept shortBond
  , openCase "OpenChallenge last millisecond of the challenge window" Accept (atUpper (10_000 + 720_000 - 1))
  , openCaseTx "OpenChallenge fee at the maximum" Accept two (\tx -> tx {fee = 500_000})
  , openCaseTx "OpenChallenge node output with more lovelace" Accept two (onOutput nodeIx (withValue (value 9_000_000 [blockToken])))
  , -- The redeemer.
    openCaseTx
      "OpenChallenge mint redeemer is SettleTranche, OpenChallenge under another policy"
      Reject
      two
      ( \tx ->
          withMintRedeemer
            (Constr 1 [I 0, I 0, I 0, I 0, I 0, none])
            tx
              { mint = tx.mint <> [(otherCs, tok "x", 1)]
              , outputs = tx.outputs <> [TxOut wallet (value 2_000_000 [(otherCs, tok "x", 1)]) NoOutputDatum Nothing]
              , redeemers = tx.redeemers <> [(Minting otherCs, openR 0 1 2 4)]
              }
      )
  , openCaseTx "OpenChallenge challenger index -1" Reject two (withMintRedeemer (setField 3 (I (-1)) (openR 0 1 2 4)))
  , openCaseTx "OpenChallenge node index -1" Reject two (withMintRedeemer (setField 4 (I (-1)) (openR 0 1 2 4)))
  , openCaseTx "OpenChallenge record index -1" Reject two (withMintRedeemer (openR (-1) 1 2 4))
  , openCaseTx "OpenChallenge node output index -1" Reject two (withMintRedeemer (openR 0 (-1) 2 4))
  , openCaseTx "OpenChallenge first tranche index -1" Reject two (withMintRedeemer (openR 0 1 (-1) 4))
  , openCaseTx "OpenChallenge terminal index -1" Reject two (withMintRedeemer (openR 0 1 2 (-1)))
  , openCaseTx "OpenChallenge terminal index past the end" Reject two (withMintRedeemer (openR 0 1 2 5))
  , -- The hub oracle.
    openCaseTx "OpenChallenge hub reference index -1" Reject two (withMintRedeemer (setField 1 (I (-1)) (openR 0 1 2 4)))
  , openCaseTx "OpenChallenge hub reference index past the end" Reject two (withMintRedeemer (setField 1 (I 1) (openR 0 1 2 4)))
  , openCaseTx
      "OpenChallenge hub reference without the hub token"
      Reject
      two
      (\tx -> tx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr hubH) (adaValue 2_000_000) (inline hubDatum) Nothing)]})
  , openCaseTx
      "OpenChallenge hub token at another script"
      Reject
      two
      (\tx -> tx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr otherH) (value 2_000_000 [(hubCs, tok "MIDGARD_HUB_ORACLE", 1)]) (inline hubDatum) Nothing)]})
  , openCaseTx
      "OpenChallenge hub names another state queue"
      Reject
      two
      (\tx -> tx {referenceInputs = [hubRefIn (setField 4 (B otherH) hubDatum)]})
  , -- The challenger.
    openCaseTx "OpenChallenge challenger did not sign" Reject two (\tx -> tx {signatories = [PubKeyHash (toBuiltin walletKey)]})
  , openCaseTx "OpenChallenge challenger input at another key" Reject two (onInput challengerRef (withAddress wallet))
  , openCaseTx "OpenChallenge challenger input at a script" Reject two (onInput challengerRef (withAddress (scriptAddr challengerKey)))
  , openCaseTx "OpenChallenge challenger index names the node" Reject two (withMintRedeemer (setField 3 (I 0) (openR 0 1 2 4)))
  , openCaseTx
      "OpenChallenge names a challenge after another input"
      Reject
      two
      (\tx -> tx {inputs = [TxInInfo nodeRef (nodeIn two), TxInInfo (TxOutRef (txIdOf 0x32) 1) challengerUtxo]})
  , -- The fee and the validity range.
    openCaseTx "OpenChallenge zero fee" Reject two (\tx -> tx {fee = 0})
  , openCaseTx "OpenChallenge fee one above the maximum" Reject two (\tx -> tx {fee = 500_001})
  , openCase "OpenChallenge upper bound at the end of the challenge window" Reject (atUpper (10_000 + 720_000))
  , openCaseTx
      "OpenChallenge range to infinity"
      Reject
      two
      (\tx -> tx {validRange = Interval (LowerBound (Finite (POSIXTime 19_000)) True) (UpperBound PosInf True)})
  , openCaseTx "OpenChallenge range longer than the maximum" Reject two (\tx -> tx {validRange = closedRange (20_000 - 480_001) 20_001})
  , openCase "OpenChallenge opened before time zero" Reject ((atUpper (-1)) {oBlockTime = -100})
  , openCaseTx "OpenChallenge record opened at the lower bound" Reject two (recordWith (setField 3 (I 19_000)))
  , -- The record.
    openCaseTx "OpenChallenge record at another script" Reject two (onOutput recordIx (withAddress (scriptAddr otherH)))
  , openCaseTx "OpenChallenge record with a stake credential" Reject two (onOutput recordIx (withAddress stakedAvail))
  , openCaseTx "OpenChallenge record one lovelace over" Reject two (onOutput recordIx (withValue (value 27_000_001 [(availCs, tok challengeName, 1)])))
  , openCaseTx
      "OpenChallenge record with an extra token"
      Reject
      two
      ( \tx ->
          onOutput
            recordIx
            (withValue (value 27_000_000 [(availCs, tok challengeName, 1), (otherCs, tok "x", 1)]))
            tx {mint = tx.mint <> [(otherCs, tok "x", 1)], redeemers = tx.redeemers <> [(Minting otherCs, Constr 0 [])]}
      )
  , openCaseTx "OpenChallenge record with a reference script" Reject two (onOutput recordIx withScript)
  , openCaseTx "OpenChallenge record datum by hash" Reject two (onOutput recordIx byHash)
  , openCaseTx "OpenChallenge record with an extra field" Reject two (recordWith extraField)
  , openCaseTx "OpenChallenge record under constructor 1" Reject two (recordWith (retag 1))
  , openCaseTx "OpenChallenge record of another challenger" Reject two (recordWith (setField 2 (B walletKey)))
  , openCaseTx "OpenChallenge record of another challenge" Reject two (recordWith (setField 1 (B ("DACH" <> bs 28 0xc5))))
  , openCaseTx "OpenChallenge record deadline one later" Reject two (recordWith (setField 4 (I (deadlineOf two + 1))))
  , openCaseTx "OpenChallenge record commitment not attested by the node" Reject two (recordWith (setField 0 (commitmentData defaultP 10 (take 1 (oDescs two)))))
  , -- The commitment, attested by the node in each case.
    openCase "OpenChallenge commitment with an extra field" Reject (withCommitment extraField two)
  , openCase "OpenChallenge commitment under constructor 1" Reject (withCommitment (retag 1) two)
  , openCase "OpenChallenge commitment version 2" Reject (withCommitment (setField 0 (I 2)) two)
  , openCase "OpenChallenge commitment of another deployment" Reject (withCommitment (setField 1 (B otherH)) two)
  , openCase "OpenChallenge commitment header hash of 29 bytes" Reject (withCommitment (setField 2 (B (headerHash <> "x"))) two)
  , openCase "OpenChallenge commitment payload 0" Reject ((withDescs [] two) {oPayload = 0, oCommitment = commitmentData defaultP 0 []})
  , openCase "OpenChallenge commitment payload above 64 MiB" Reject (openOf defaultP {pTranche = 64 * 1024 * 1024 + 1, pChunk = 64 * 1024 * 1024 + 1} (64 * 1024 * 1024 + 1))
  , openCase "OpenChallenge commitment geometry of another chunk length" Reject (withCommitment (setField 4 (Constr 0 [I 5, I 8, I 16])) two)
  , openCase "OpenChallenge commitment geometry of another tranche count" Reject (withCommitment (setField 4 (Constr 0 [I 4, I 8, I 17])) two)
  , openCase "OpenChallenge commitment geometry with an extra field" Reject (withCommitment (setField 4 (Constr 0 [I 4, I 8, I 16, I 0])) two)
  , openCase "OpenChallenge descriptor with an extra field" Reject (withCommitment (onField 5 (onFirst extraField)) two)
  , openCase "OpenChallenge descriptor under constructor 1" Reject (withCommitment (onField 5 (onFirst (retag 1))) two)
  , openCase "OpenChallenge descriptor of another index" Reject (descTwo 1 (\d -> d {dsIndex = 2}))
  , openCase "OpenChallenge descriptor at another offset" Reject (descTwo 1 (\d -> d {dsStart = 9}))
  , openCase "OpenChallenge descriptor one byte short" Reject (descTwo 0 (\d -> d {dsLength = 7}))
  , openCase "OpenChallenge descriptor with another chunk count" Reject (descTwo 0 (\d -> d {dsCount = 3}))
  , openCase "OpenChallenge descriptor chunk commitment of 31 bytes" Reject (descTwo 0 (\d -> d {dsCommitment = bs 31 1}))
  , openCase "OpenChallenge descriptor terminal accumulator of 31 bytes" Reject (descTwo 1 (\d -> d {dsTerminal = bs 31 1}))
  , openCase "OpenChallenge descriptors short of the payload" Reject (withDescs (take 1 (oDescs two)) two)
  , openCase
      "OpenChallenge a descriptor past the payload"
      Reject
      (withDescs (oDescs two <> [Desc 2 10 0 0 (bs 32 1) (bs 32 2)]) two)
  , openCase "OpenChallenge 65 tranches" Reject sixtyFive
  , -- The node.
    openCaseTx
      "OpenChallenge node input without its token"
      Reject
      two
      (onInput nodeRef (withValue (adaValue 3_000_000)))
  , openCaseTx
      "OpenChallenge node token of another policy"
      Reject
      two
      ( onInput nodeRef (withValue (value 3_000_000 [(otherCs, tok ("MBLC" <> headerHash), 1)]))
          . onOutput nodeIx (withValue (value 3_000_000 [(otherCs, tok ("MBLC" <> headerHash), 1)]))
      )
  , openCaseTx "OpenChallenge node already challenged" Reject two (spentNodeWith (setField 3 (some (Constr 0 [B ("DACH" <> bs 28 0x01)]))))
  , openCaseTx "OpenChallenge node published" Reject two (spentNodeWith (setField 3 (some (Constr 1 [B (bs 32 1)]))))
  , openCaseTx "OpenChallenge node attests another commitment" Reject two (spentNodeWith (setField 2 (B (bs 32 0x01))) . nodeWith (setField 2 (B (bs 32 0x01))))
  , openCaseTx
      "OpenChallenge node of another header"
      Reject
      two
      ( onInput nodeRef (withValue (value 3_000_000 [(sqCs, tok ("MBLC" <> bs 28 0x5d), 1)]))
          . onOutput nodeIx (withValue (value 3_000_000 [(sqCs, tok ("MBLC" <> bs 28 0x5d), 1)]))
      )
  , openCaseTx
      "OpenChallenge node is the queue's root"
      Reject
      two
      (onInput nodeRef (onDatum (setField 0 (Constr 0 [I 0]))))
  , openCaseTx "OpenChallenge continued node at another address" Reject two (onOutput nodeIx (withAddress (scriptAddr otherH)))
  , openCaseTx "OpenChallenge continued node with a reference script" Reject two (onOutput nodeIx withScript)
  , openCaseTx
      "OpenChallenge continued node with another token"
      Reject
      two
      (onOutput nodeIx (withValue (value 3_000_000 [(sqCs, tok ("MBLC" <> bs 28 0x5d), 1)])))
  , openCaseTx "OpenChallenge continued node not challenged" Reject two (nodeWith (setField 3 none))
  , openCaseTx "OpenChallenge continued node challenged by another name" Reject two (nodeWith (setField 3 (some (Constr 0 [B ("DACH" <> bs 28 0x01)]))))
  , openCaseTx "OpenChallenge continued node challenged with an extra field" Reject two (nodeWith (setField 3 (some (Constr 0 [B challengeName, I 0]))))
  , openCaseTx "OpenChallenge continued node published" Reject two (nodeWith (setField 3 (some (Constr 1 [B challengeName]))))
  , openCaseTx "OpenChallenge continued node with another header" Reject two (nodeWith (setField 0 (setField 9 (I 2) header)))
  , openCaseTx "OpenChallenge continued node with another block time" Reject two (nodeWith (setField 1 (I 10_001)))
  , openCaseTx "OpenChallenge continued node with another commitment" Reject two (nodeWith (setField 2 (B (bs 32 0x01))))
  , openCaseTx "OpenChallenge continued node with a fraud marker" Reject two (nodeWith (setField 4 (some (B "fraud"))))
  , openCaseTx "OpenChallenge continued node loses its fraud marker" Reject three (onOutput 1 (onDatum (onField 0 (onField 0 (setField 4 none)))))
  , openCaseTx "OpenChallenge continued node with another link" Reject three (onOutput 1 (onDatum (setField 1 (some (B (bs 28 0x98))))))
  , openCaseTx "OpenChallenge continued node with a link" Reject two (onOutput nodeIx (onDatum (setField 1 (some (B (bs 28 0x98))))))
  , openCaseTx "OpenChallenge continued node with an extra field" Reject two (nodeWith extraField)
  , openCaseTx "OpenChallenge continued element with an extra field" Reject two (onOutput nodeIx (onDatum extraField))
  , openCaseTx "OpenChallenge continued node is a root" Reject two (onOutput nodeIx (onDatum (onField 0 (retag 0))))
  , -- The mint.
    openCaseTx
      "OpenChallenge mints another own token"
      Reject
      two
      (\tx -> tx {mint = tx.mint <> [(availCs, tok "zz", 1)], outputs = tx.outputs <> [TxOut wallet (value 2_000_000 [(availCs, tok "zz", 1)]) NoOutputDatum Nothing]})
  , openCaseTx
      "OpenChallenge mints the challenge token twice"
      Reject
      two
      ( \tx ->
          tx
            { mint = [m | m@(_, t, _) <- tx.mint, t /= tok challengeName] <> [(availCs, tok challengeName, 2)]
            , outputs = tx.outputs <> [TxOut wallet (value 2_000_000 [(availCs, tok challengeName, 1)]) NoOutputDatum Nothing]
            }
      )
  , openCaseTx
      "OpenChallenge mint without the last tranche"
      Reject
      two
      (\tx -> tx {mint = [m | m@(_, t, _) <- tx.mint, t /= tok (trancheName 1)], outputs = take 3 tx.outputs <> [walletOut, terminalOut two]})
  , -- The tranche threads.
    openCaseTx "OpenChallenge tranche one lovelace over" Reject two (onOutput (trancheIx 0) (withValue (value (head (initialLovelaces defaultP (oDescs two)) + 1) [(availCs, tok (trancheName 0), 1)])))
  , openCaseTx "OpenChallenge tranche bond split without the remainder" Reject two (onOutput (trancheIx 0) (withValue (value (head (initialLovelaces defaultP (oDescs two)) - 1) [(availCs, tok (trancheName 0), 1)])))
  , openCaseTx "OpenChallenge tranche at another script" Reject two (onOutput (trancheIx 1) (withAddress (scriptAddr otherH)))
  , openCaseTx "OpenChallenge tranche with a stake credential" Reject two (onOutput (trancheIx 1) (withAddress stakedAvail))
  , openCaseTx "OpenChallenge tranche with a reference script" Reject two (onOutput (trancheIx 1) withScript)
  , openCaseTx "OpenChallenge tranche datum by hash" Reject two (onOutput (trancheIx 1) byHash)
  , openCaseTx
      "OpenChallenge tranches out of order"
      Reject
      two
      (\tx -> tx {outputs = [recordOut two, nodeOut two] <> reverse (trancheOuts two) <> [terminalOut two]})
  , openCaseTx "OpenChallenge tranche with an extra field" Reject two (trancheWith 1 extraField)
  , openCaseTx "OpenChallenge tranche under constructor 1" Reject two (trancheWith 1 (retag 1))
  , openCaseTx "OpenChallenge tranche of another deployment" Reject two (trancheWith 1 (setField 0 (B otherH)))
  , openCaseTx "OpenChallenge tranche of another header" Reject two (trancheWith 1 (setField 1 (B (bs 28 0x5d))))
  , openCaseTx "OpenChallenge tranche of another challenge" Reject two (trancheWith 1 (setField 2 (B ("DACH" <> bs 28 0xc5))))
  , openCaseTx "OpenChallenge tranche with another descriptor" Reject two (trancheWith 1 (onField 3 (setField 3 (I 2))))
  , openCaseTx "OpenChallenge tranche descriptor with an extra field" Reject two (trancheWith 1 (onField 3 extraField))
  , openCaseTx "OpenChallenge tranche past its start" Reject two (trancheWith 1 (setField 4 (I 9)))
  , openCaseTx "OpenChallenge tranche with another accumulator" Reject two (trancheWith 1 (setField 5 (B (bs 32 1))))
  , openCaseTx "OpenChallenge tranche with a carrier" Reject two (trancheWith 1 (setField 6 (some (I 0))))
  , openCaseTx "OpenChallenge tranche no carrier with a field" Reject two (trancheWith 1 (setField 6 (Constr 1 [I 0])))
  , openCaseTx "OpenChallenge tranche with another deadline" Reject two (trancheWith 1 (setField 7 (I (deadlineOf two + 1))))
  , openCaseTx "OpenChallenge tranche with another challenger" Reject two (trancheWith 1 (setField 8 (B walletKey)))
  , -- The terminal accumulator.
    openCaseTx "OpenChallenge terminal one lovelace over" Reject two (onOutput terminalIx (withValue (value 1_200_001 [(availCs, tok terminalName, 1)])))
  , openCaseTx "OpenChallenge terminal at another script" Reject two (onOutput terminalIx (withAddress (scriptAddr otherH)))
  , openCaseTx "OpenChallenge terminal with a reference script" Reject two (onOutput terminalIx withScript)
  , openCaseTx "OpenChallenge terminal with an extra field" Reject two (terminalWith extraField)
  , openCaseTx "OpenChallenge terminal of another deployment" Reject two (terminalWith (setField 0 (B otherH)))
  , openCaseTx "OpenChallenge terminal of another header" Reject two (terminalWith (setField 1 (B (bs 28 0x5d))))
  , openCaseTx "OpenChallenge terminal of another challenge" Reject two (terminalWith (setField 2 (B ("DACH" <> bs 28 0xc5))))
  , openCaseTx "OpenChallenge terminal at tranche 1" Reject two (terminalWith (setField 3 (I 1)))
  , openCaseTx "OpenChallenge terminal with another start" Reject two (terminalWith (setField 4 (B (bs 32 1))))
  , openCaseTx "OpenChallenge terminal already timed out" Reject two (terminalWith (setField 5 true))
  , openCaseTx "OpenChallenge terminal timed-out flag with a field" Reject two (terminalWith (setField 5 (Constr 0 [I 0])))
  , openCaseTx "OpenChallenge terminal with another deadline" Reject two (terminalWith (setField 6 (I (deadlineOf two + 1))))
  , openCaseTx "OpenChallenge terminal with another challenger" Reject two (terminalWith (setField 7 (B walletKey)))
  , openCaseTx "OpenChallenge terminal with another remaining lovelace" Reject two (terminalWith (setField 8 (I 1_200_001)))
  , openCaseTx "OpenChallenge terminal detached" Reject two (terminalWith (setField 9 true))
  , -- Conditions reached only through one field.
    openCaseTx
      "OpenChallenge node token without the MBLC prefix"
      Reject
      two
      ( onInput nodeRef (withValue (value 3_000_000 [(sqCs, tok ("XBLC" <> headerHash), 1)]))
          . onOutput nodeIx (withValue (value 3_000_000 [(sqCs, tok ("XBLC" <> headerHash), 1)]))
      )
  , openCaseTx "OpenChallenge continued element under constructor 1" Reject two (onOutput nodeIx (onDatum (retag 1)))
  , openCaseTx "OpenChallenge continued node under constructor 1" Reject two (nodeWith (retag 1))
  , openCaseTx "OpenChallenge spent node datum by hash" Reject two (onInput nodeRef byHash)
  , openCaseTx "OpenChallenge continued node datum by hash" Reject two (onOutput nodeIx byHash)
  , openCaseTx "OpenChallenge mint without the terminal token" Reject two (\tx -> tx {mint = [m | m@(_, t, _) <- tx.mint, t /= tok terminalName]})
  , openCaseTx
      "OpenChallenge mints the terminal token twice"
      Reject
      two
      (\tx -> tx {mint = [if t == tok terminalName then (c, t, 2) else m | m@(c, t, _) <- tx.mint]})
  , openCaseTx
      "OpenChallenge tranche with an extra token"
      Reject
      two
      (onOutput (trancheIx 1) (withValue (value (initialLovelaces defaultP (oDescs two) !! 1) [(availCs, tok (trancheName 1), 1), (otherCs, tok "x", 1)])))
  , openCaseTx
      "OpenChallenge terminal with an extra token"
      Reject
      two
      (onOutput terminalIx (withValue (value 1_200_000 [(availCs, tok terminalName, 1), (otherCs, tok "x", 1)])))
  , openCaseTx "OpenChallenge terminal with a stake credential" Reject two (onOutput terminalIx (withAddress stakedAvail))
  , openCaseTx "OpenChallenge terminal datum by hash" Reject two (onOutput terminalIx byHash)
  , openCaseTx "OpenChallenge terminal under constructor 1" Reject two (terminalWith (retag 1))
  , openCaseTx "OpenChallenge tranche descriptor under constructor 1" Reject two (trancheWith 1 (onField 3 (retag 1)))
  , openCaseTx "OpenChallenge terminal detached flag with a field" Reject two (terminalWith (setField 9 (Constr 0 [I 0])))
  , openCase "OpenChallenge commitment geometry under constructor 1" Reject (withCommitment (setField 4 (Constr 1 [I 4, I 8, I 16])) two)
  , openCase "OpenChallenge commitment geometry of another tranche length" Reject (withCommitment (setField 4 (Constr 0 [I 4, I 9, I 16])) two)
  , -- `normalize_time_range` gives `FromNegInf`, not a closed range.
    openCaseTx
      "OpenChallenge range from negative infinity"
      Reject
      two
      (\tx -> tx {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime 20_001)) False)})
  , -- Outputs named twice.
    openCaseTx "OpenChallenge record index names the node output" Reject two (withMintRedeemer (openR 1 1 2 4))
  , openCaseTx "OpenChallenge terminal index names the record" Reject two (withMintRedeemer (openR 0 1 2 0))
  , openCaseTx "OpenChallenge terminal index names a tranche" Reject two (withMintRedeemer (openR 0 1 2 3))
  , openCaseTx "OpenChallenge first tranche index names the node" Reject two (withMintRedeemer (openR 0 1 1 4))
  , -- Shapes the port does not check.
    openCaseTx
      "OpenChallenge yield redeemer with a field"
      (ShapeOnly "this yield's own redeemer is read by no script; the open is decided by the availability redeemer and the transaction alone")
      two
      (\tx -> tx {redeemers = [(p, if p == Rewarding openCred then Constr 0 [I 0] else d) | (p, d) <- tx.redeemers]})
  , openCaseTx
      "OpenChallenge yield redeemer of another constructor"
      (ShapeOnly "this yield's own redeemer is read by no script; the open is decided by the availability redeemer and the transaction alone")
      two
      (\tx -> tx {redeemers = [(p, if p == Rewarding openCred then B "x" else d) | (p, d) <- tx.redeemers]})
  , openCaseTx
      "OpenChallenge mint redeemer with an extra field"
      (ShapeOnly "fields 1 to 8 are read and checked here, field 0 by the mint handler, fields 4 and 5 by the state queue; a tenth field is read by no script and reaches no output")
      two
      (withMintRedeemer (extraField (openR 0 1 2 4)))
  , openCaseTx
      "OpenChallenge hub datum with an extra field"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token, and only its state-queue field is read and used; a trailing field changes nothing read and reaches no output")
      two
      (\tx -> tx {referenceInputs = [hubRefIn (extraField hubDatum)]})
  , openCaseTx
      "OpenChallenge hub datum address of the wrong kind"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token, and only its state-queue field is read and used; the scheduler address is not read and reaches no output")
      two
      (\tx -> tx {referenceInputs = [hubRefIn (setField 13 (I 0) hubDatum)]})
  , openCaseTx
      "OpenChallenge spent node with an extra field"
      (ShapeOnly "the spent node is read by position and the continued node must have exactly its five fields, so the extra field decides nothing and reaches no output")
      two
      (spentNodeWith extraField)
  , openCaseTx
      "OpenChallenge spent node unchallenged with a field"
      (ShapeOnly "only the spent challenge status's constructor is read, None as required; the continued status is written exactly, so the field reaches no output")
      two
      (spentNodeWith (setField 3 (Constr 1 [I 0])))
  ]

-- * Purposes

purposeCases :: [Case]
purposeCases =
  [ Case
      { name = "minting purpose"
      , params = yieldParams defaultP
      , scriptContext = mintingContext (openTx two) availCs
      , expect = Reject
      }
  , Case
      { name = "spending purpose"
      , params = yieldParams defaultP
      , scriptContext = spendingContext (openTx two) nodeRef
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = yieldParams defaultP
      , scriptContext =
          let cert = TxCertRegStaking openCred Nothing
              tx = openTx two
           in certifyingContext tx {certs = [cert], redeemers = (Certifying 0 cert, Constr 0 []) : tx.redeemers} 0
      , expect = Reject
      }
  ]
