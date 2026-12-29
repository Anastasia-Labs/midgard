{- | Script contexts of transactions captured from the emulator suites
(@tools/capture@), built the way the Conway ledger builds a Plutus V3 context.

A fixture @tests/fixtures/captured/<test file>.json@ holds, per transaction,
the original body bytes, the witness datums and the slot configuration, and
per redeemer its data, its recorded ex-units and the blueprint title and
parameters its script was applied from; per file, the resolved outputs, the
protocol version and the V3 cost model. The body is decoded with @cborg@.

Every ordering and closure rule follows @toPlutusTxInfo@ for PlutusV3 in
cardano-ledger 0b65b8f2a, @eras/conway/impl/src/Cardano/Ledger/Conway/TxInfo.hs:501-547@
("TxInfo.hs" below); L ids are @docs/ledger-invariants.md@. A body key, a
purpose or an address kind the reader does not translate is an error, never
skipped.
-}
module Testing.Capture (
  Captured (..),
  captures,
  capturedCases,
  evaluator,
  mutants,
) where

import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm)
import Codec.Serialise (deserialiseOrFail)
import Control.Monad.Except (runExcept)
import Control.Monad.Writer.Strict (runWriterT)
import Data.Aeson (FromJSON (parseJSON), eitherDecodeFileStrict, withObject, (.:), (.:?))
import Data.Bits (shiftR, testBit, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.List (sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Midgard.Env (Env (..), preprodTesting)
import Plutarch.Evaluate (applyArguments)
import Plutarch.Script (Script, serialiseScript)
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.Common (MajorProtocolVersion (MajorProtocolVersion), VerboseMode (Quiet))
import PlutusLedgerApi.V3 (
  Address (..),
  BuiltinByteString,
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  DatumHash (..),
  EvaluationContext,
  Extended (..),
  Interval (..),
  Lovelace (..),
  LowerBound (..),
  OutputDatum (..),
  POSIXTime (..),
  POSIXTimeRange,
  PubKeyHash (..),
  Redeemer (..),
  ScriptContext (..),
  ScriptHash (..),
  ScriptInfo (..),
  ScriptPurpose (..),
  StakingCredential (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxInfo (..),
  TxOut (..),
  TxOutRef (..),
  UpperBound (..),
  Value (..),
  adaSymbol,
  adaToken,
  builtinDataToData,
  dataToBuiltinData,
  toData,
 )
import PlutusLedgerApi.V3 qualified as V3
import PlutusLedgerApi.V3.MintValue (MintValue (UnsafeMintValue))
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import System.Directory (listDirectory)
import System.FilePath (dropExtension, (</>))
import System.IO.Unsafe (unsafePerformIO)
import Testing.Differential qualified as D

-- | One captured redeemer: the context its script ran on, and what ran.
data Captured = Captured
  { label :: String
  -- ^ @<test file>/<sequence>-<tx hash prefix> <purpose>[<index>]@
  , title :: Maybe Text
  -- ^ The blueprint title, or Nothing for a stub or an unmapped script.
  , stub :: Maybe Text
  -- ^ The blueprint of a stub (@always-succeeds@).
  , params :: [Data]
  -- ^ The applied parameters, in blueprint order.
  , context :: ScriptContext
  , recorded :: ExBudget
  -- ^ The ex-units the transaction declares for this redeemer.
  , siblings :: [ScriptPurpose]
  -- ^ Every purpose of this transaction that runs the same script, this one included.
  , evaluation :: EvaluationContext
  , protocol :: MajorProtocolVersion
  , txLimit :: ExBudget
  , slotLength :: Integer
  }

-- * The fixture files

data Fixture = Fixture
  { fProtocol :: Integer
  , fCostModel :: [Int64]
  , fLimit :: ExUnitsJ
  , fApplications :: [Application]
  , fUtxos :: Map.Map Text Resolved
  , fTransactions :: [Transaction]
  }

data ExUnitsJ = ExUnitsJ Integer Integer

data Application = Application Text [Text]

data Resolved = Resolved
  { rAddress :: Text
  , rLovelace :: Text
  , rAssets :: [(Text, Text, Text)]
  , rDatumHash :: Maybe Text
  , rInlineDatum :: Maybe Text
  , rReferenceScript :: Maybe Text
  }

data Transaction = Transaction
  { tSequence :: Int
  , tTxHash :: Text
  , tZeroTime :: Integer
  , tZeroSlot :: Integer
  , tSlotLength :: Integer
  , tBody :: Text
  , tDatums :: [Text]
  , tRedeemers :: [RedeemerJ]
  }

data RedeemerJ = RedeemerJ
  { jPurpose :: Text
  , jIndex :: Integer
  , jData :: Text
  , jExUnits :: ExUnitsJ
  , jScript :: Maybe Text
  , jApplication :: Maybe Int
  , jStub :: Maybe Text
  }

instance FromJSON Fixture where
  parseJSON = withObject "fixture" $ \o -> do
    schema <- o .: "schema"
    if schema /= ("midgard-captured/v1" :: Text)
      then fail ("unknown fixture schema " <> Text.unpack schema)
      else
        Fixture
          <$> o .: "protocolMajorVersion"
          <*> o .: "plutusV3CostModel"
          <*> o .: "maxTxExUnits"
          <*> o .: "applications"
          <*> o .: "utxos"
          <*> o .: "transactions"

instance FromJSON ExUnitsJ where
  parseJSON = withObject "ex-units" $ \o -> ExUnitsJ <$> o .: "mem" <*> o .: "steps"

instance FromJSON Application where
  parseJSON = withObject "application" $ \o -> Application <$> o .: "title" <*> o .: "parameters"

instance FromJSON Resolved where
  parseJSON = withObject "output" $ \o ->
    Resolved
      <$> o .: "address"
      <*> o .: "lovelace"
      <*> o .: "assets"
      <*> o .:? "datumHash"
      <*> o .:? "inlineDatum"
      <*> o .:? "referenceScript"

instance FromJSON Transaction where
  parseJSON = withObject "transaction" $ \o ->
    Transaction
      <$> o .: "sequence"
      <*> o .: "txHash"
      <*> o .: "zeroTimeMs"
      <*> o .: "zeroSlot"
      <*> o .: "slotLengthMs"
      <*> o .: "body"
      <*> o .: "datums"
      <*> o .: "redeemers"

instance FromJSON RedeemerJ where
  parseJSON = withObject "redeemer" $ \o ->
    RedeemerJ
      <$> o .: "purpose"
      <*> o .: "index"
      <*> o .: "data"
      <*> o .: "exUnits"
      <*> o .:? "script"
      <*> o .:? "application"
      <*> o .:? "stub"

fixtureDirectory :: FilePath
fixtureDirectory = "tests/fixtures/captured"

-- | Every captured redeemer of every fixture, read once.
captures :: [Captured]
captures = unsafePerformIO $ do
  files <- sort <$> listDirectory fixtureDirectory
  concat
    <$> mapM
      ( \file ->
          eitherDecodeFileStrict (fixtureDirectory </> file) >>= \case
            Left err -> fail $ "cannot read the captured fixture " <> file <> ": " <> err
            Right fixture -> pure (fromFixture (dropExtension file) fixture)
      )
      files
{-# NOINLINE captures #-}

{- | The captured redeemers of a title as accepting cases for
'Testing.Differential.differential'.
-}
capturedCases :: Text -> [D.Case]
capturedCases t =
  [ D.Case {D.name = c.label, D.params = c.params, D.scriptContext = c.context, D.expect = D.Accept}
  | c <- captures
  , c.title == Just t
  ]

fromFixture :: String -> Fixture -> [Captured]
fromFixture file f = concatMap transaction f.fTransactions
  where
    pv = MajorProtocolVersion (fromInteger f.fProtocol)
    ExUnitsJ limitMem limitSteps = f.fLimit
    ectx = case runExcept (runWriterT (V3.mkEvaluationContext f.fCostModel)) of
      Left err -> error $ file <> ": the recorded cost model does not apply: " <> show err
      Right (e, _warnings) -> e
    utxos = Map.fromList [(outRefKey k, resolvedOut v) | (k, v) <- Map.toList f.fUtxos]
    outRefKey k = case Text.splitOn "#" k of
      [h, i] -> TxOutRef (TxId (Builtins.toBuiltin (fromHex h))) (read (Text.unpack i))
      _ -> error $ "an output reference is not <id>#<index>: " <> Text.unpack k
    transaction t =
      let info = txInfo utxos t
          tag = file <> "/" <> pad (show t.tSequence) <> "-" <> Text.unpack (Text.take 12 t.tTxHash)
          purposeOf r = redeemerPurpose info r
          byScript = [(r.jScript, purposeOf r) | r <- t.tRedeemers]
       in [ Captured
              { label = tag <> " " <> Text.unpack r.jPurpose <> "[" <> show r.jIndex <> "]"
              , title = (\i -> let Application ti _ = f.fApplications !! i in ti) <$> r.jApplication
              , stub = r.jStub
              , params = maybe [] (\i -> let Application _ ps = f.fApplications !! i in dataFromHex <$> ps) r.jApplication
              , context = scriptContext info (purposeOf r) (dataFromHex r.jData)
              , recorded = budget r.jExUnits
              , siblings = [p | (s, p) <- byScript, s == r.jScript]
              , evaluation = ectx
              , protocol = pv
              , txLimit = budget (ExUnitsJ limitMem limitSteps)
              , slotLength = t.tSlotLength
              }
          | r <- t.tRedeemers
          ]
    pad s = replicate (4 - length s) '0' <> s

budget :: ExUnitsJ -> ExBudget
budget (ExUnitsJ mem steps) = ExBudget (fromInteger steps) (fromInteger mem)

-- * Evaluation

{- | The verdict of a script, applied to a captured redeemer's parameters, on
a context, as the ledger evaluates it: the record's protocol version and cost
model, the transaction's ex-unit limit, acceptance only on the unit result
(L16). Partially applied to a script, the applied script is decoded once.
-}
evaluator :: Captured -> Script -> ScriptContext -> Either String ExBudget
evaluator c script =
  let applied = case V3.deserialiseScript c.protocol (serialiseScript (applyArguments script c.params)) of
        Left err -> error $ "an applied script does not decode: " <> show err
        Right s -> s
   in \ctx -> case snd (V3.evaluateScriptRestricting c.protocol Quiet c.evaluation c.txLimit applied (toData ctx)) of
        Left err -> Left (show err)
        Right spent -> Right spent

-- * The context

-- | TxInfo.hs:510-511: inputs and reference inputs as @Set.toList@ of @Set TxIn@ (L1, L2).
txInfo :: Map.Map TxOutRef TxOut -> Transaction -> TxInfo
txInfo utxos t =
  let body = decodeBody t.tBody
      txId = Builtins.toBuiltin (fromBuiltinHash Builtins.blake2b_256 (fromHex t.tBody))
      resolve ref =
        TxInInfo ref $
          fromMaybe (error $ "the fixture has no output " <> show ref) (Map.lookup ref utxos)
      ins = sortOn refKey body.inputs
      refIns = sortOn refKey body.referenceInputs
      overlap = [r | r <- refIns, r `elem` ins]
      datums = Map.fromList [(DatumHash (Builtins.toBuiltin (fromBuiltinHash Builtins.blake2b_256 (fromHex d))), Datum (dataToBuiltinData (dataFromHex d))) | d <- t.tDatums]
      time slot = POSIXTime (t.tZeroTime + (slot - t.tZeroSlot) * t.tSlotLength)
      info =
        TxInfo
          { txInfoInputs = resolve <$> ins
          , txInfoReferenceInputs = resolve <$> refIns
          , txInfoOutputs = body.outputs
          , txInfoFee = Lovelace body.fee
          , txInfoMint = UnsafeMintValue (assetMap body.mint)
          , txInfoTxCerts = []
          , txInfoWdrl = AssocMap.unsafeFromList [(c, Lovelace q) | (_, c, q) <- sortOn (\(k, _, _) -> k) body.withdrawals]
          , txInfoValidRange = validRange (time <$> body.validFrom) (time <$> body.validTo)
          , txInfoSignatories = PubKeyHash . Builtins.toBuiltin <$> sort body.signers
          , txInfoRedeemers = AssocMap.empty
          , txInfoData = AssocMap.unsafeFromList (Map.toAscList datums)
          , txInfoId = TxId txId
          , txInfoVotes = AssocMap.empty
          , txInfoProposalProcedures = []
          , txInfoCurrentTreasuryAmount = Lovelace <$> body.treasury
          , txInfoTreasuryDonation = Lovelace <$> body.donation
          }
      redeemers =
        -- TxInfo.hs:520 via Babbage/TxInfo.hs:225-229: @Map.toList@ of the
        -- redeemers keyed by @PlutusPurpose AsIx@, whose derived Ord
        -- (Conway/Scripts.hs:202-213) is the purpose tag, then the index (L10).
        [ (redeemerPurpose info r, Redeemer (dataToBuiltinData (dataFromHex r.jData)))
        | r <- sortOn (\r -> (tagOrder r.jPurpose, r.jIndex)) t.tRedeemers
        ]
   in if TxId txId /= TxId (Builtins.toBuiltin (fromHex t.tTxHash))
        then error $ "the body of " <> Text.unpack t.tTxHash <> " does not hash to its id"
        else
          if not (null overlap)
            then error "a reference input is also spent (TxInfo.hs:512, L2)"
            else info {txInfoRedeemers = AssocMap.unsafeFromList redeemers}
  where
    refKey (TxOutRef (TxId h) i) = (h, i)
    fromBuiltinHash h = Builtins.fromBuiltin . h . Builtins.toBuiltin

tagOrder :: Text -> Int
tagOrder = \case
  "spend" -> 0
  "mint" -> 1
  "reward" -> 3
  other -> error $ "redeemer purpose not translated: " <> Text.unpack other

{- | Babbage/TxInfo.hs:207-208 (@redeemerPointerInverse@): a spending index
counts sorted inputs, a minting index sorted policies, a rewarding index the
sorted withdrawals.
-}
redeemerPurpose :: TxInfo -> RedeemerJ -> ScriptPurpose
redeemerPurpose info r = case r.jPurpose of
  "spend" -> Spending (txInInfoOutRef (pick (txInfoInputs info)))
  "mint" -> let UnsafeMintValue m = txInfoMint info in Minting (pick (AssocMap.keys m))
  "reward" -> Rewarding (pick (AssocMap.keys (txInfoWdrl info)))
  other -> error $ "redeemer purpose not translated: " <> Text.unpack other
  where
    pick :: [a] -> a
    pick xs = case drop (fromInteger r.jIndex) xs of
      x : _ -> x
      [] -> error $ "a " <> Text.unpack r.jPurpose <> " redeemer points past the transaction"

{- | TxInfo.hs:752-767 and Babbage/UTxO.hs:95-102: a spending script gets the
spent output's inline datum, else the witness datum of its datum hash.
-}
scriptContext :: TxInfo -> ScriptPurpose -> Data -> ScriptContext
scriptContext info purpose redeemer =
  ScriptContext info (Redeemer (dataToBuiltinData redeemer)) $ case purpose of
    Spending ref -> SpendingScript ref $ case [txInInfoResolved i | i <- txInfoInputs info, txInInfoOutRef i == ref] of
      [out] -> case txOutDatum out of
        OutputDatum d -> Just d
        OutputDatumHash h -> AssocMap.lookup h (txInfoData info)
        NoOutputDatum -> Nothing
      _ -> error "the spent input is not in the transaction"
    Minting cs -> MintingScript cs
    Rewarding cred -> RewardingScript cred
    _ -> error "script purpose not translated"

{- | Conway/TxInfo.hs:799-811: an absent bound is infinite and closed, a lower
bound is closed, an upper bound is open (also when only the upper bound is
given, unlike the Alonzo rule at Alonzo/Plutus/TxInfo.hs:330).
-}
validRange :: Maybe POSIXTime -> Maybe POSIXTime -> POSIXTimeRange
validRange from to =
  Interval
    (maybe (LowerBound NegInf True) (\t -> LowerBound (Finite t) True) from)
    (maybe (UpperBound PosInf True) (\t -> UpperBound (Finite t) False) to)

-- * The body

data Body = Body
  { inputs :: [TxOutRef]
  , referenceInputs :: [TxOutRef]
  , outputs :: [TxOut]
  , fee :: Integer
  , validFrom :: Maybe Integer
  , validTo :: Maybe Integer
  , withdrawals :: [((Int, ByteString), Credential, Integer)]
  , mint :: [(ByteString, ByteString, Integer)]
  , signers :: [ByteString]
  , treasury :: Maybe Integer
  , donation :: Maybe Integer
  }

decodeBody :: Text -> Body
decodeBody hex =
  let fields = [(int "body key" k, v) | (k, v) <- pairs "transaction body" (decodeCbor (fromHex hex))]
      field k = lookup k fields
      keys = fst <$> fields
   in if keys /= Map.keys (Map.fromList fields)
        then error "a transaction body key is repeated or out of order"
        else case filter (`notElem` known) keys of
          bad : _ -> error $ "transaction body key " <> show bad <> " is not translated"
          [] ->
            Body
              { inputs = maybe [] (set "inputs" outRef) (field 0)
              , referenceInputs = maybe [] (set "reference inputs" outRef) (field 18)
              , outputs = maybe [] (fmap txOut . list "outputs") (field 1)
              , fee = maybe (error "the body has no fee") (int "fee") (field 2)
              , validFrom = int "validity start" <$> field 8
              , validTo = int "time to live" <$> field 3
              , withdrawals = maybe [] (fmap withdrawal . pairs "withdrawals") (field 5)
              , mint = maybe [] (multiAsset True) (field 9)
              , signers = maybe [] (set "required signers" (bytes "signer")) (field 14)
              , treasury = int "treasury value" <$> field 21
              , donation = case int "donation" <$> field 22 of
                  Just 0 -> Nothing
                  d -> d
              }
  where
    -- 7 auxiliary data hash, 11 script data hash, 13 collateral, 15 network
    -- id, 16 collateral return and 17 total collateral are not part of a V3
    -- context. 4 certificates, 19 votes and 20 proposals are not translated.
    known = [0, 1, 2, 3, 5, 7, 8, 9, 11, 13, 14, 15, 16, 17, 18, 21, 22]

outRef :: Term -> TxOutRef
outRef t = case list "input" t of
  [h, i] -> TxOutRef (TxId (Builtins.toBuiltin (bytes "input id" h))) (int "input index" i)
  _ -> error "an input is not a pair"

{- | Temporary bridge for captured emulator fixtures recorded before an MPF
@phas@ validator hash update: rewrites earlier @phas@ withdrawal script hashes
(legacy Aiken and pre-optimization Plutarch) to the current
'preprodTesting.phasValidatorHash'.
-}
legacyPhasHashes :: [ByteString]
legacyPhasHashes =
  [ fromHex "e36568649e8f53381836961561781c1fa250eb4939791b65922827eb"
  , fromHex "a029987312daca167e07e00757d3d0fcce4eec9fd2749688c0873167"
  ]

{- | Account address ordering, TxInfo.hs:528 via @transMap@ over
@Map AccountAddress Coin@: network, then the credential, a script before a
key (Credential.hs:98-101), then the hash (L8).
-}
withdrawal :: (Term, Term) -> ((Int, ByteString), Credential, Integer)
withdrawal (k, v) =
  let account = bytes "reward account" k
      header = BS.head account
      rawHash = BS.drop 1 account
      hash = if rawHash `elem` legacyPhasHashes then preprodTesting.phasValidatorHash else rawHash
   in case header `shiftR` 4 of
        0xE -> ((fromIntegral (header .&. 0x0F) * 2 + 1, hash), PubKeyCredential (PubKeyHash (Builtins.toBuiltin hash)), int "withdrawal" v)
        0xF -> ((fromIntegral (header .&. 0x0F) * 2, hash), ScriptCredential (ScriptHash (Builtins.toBuiltin hash)), int "withdrawal" v)
        _ -> error "a withdrawal key is not a reward account"

{- | Babbage/TxInfo.hs:141-158: address, value with the Ada entry first (L3),
the datum option, the hash of a reference script.
-}
txOut :: Term -> TxOut
txOut = \case
  TList (a : v : rest) -> TxOut (address (bytes "address" a)) (value v) (legacyDatum rest) Nothing
  TListI (a : v : rest) -> TxOut (address (bytes "address" a)) (value v) (legacyDatum rest) Nothing
  t ->
    let fields = [(int "output key" k, x) | (k, x) <- pairs "output" t]
        field k = lookup k fields
     in case filter (`notElem` [0, 1, 2, 3]) (fst <$> fields) of
          bad : _ -> error $ "output key " <> show bad <> " is not translated"
          [] ->
            TxOut
              (address (bytes "address" (fromMaybe (error "an output has no address") (field 0))))
              (value (fromMaybe (error "an output has no value") (field 1)))
              (maybe NoOutputDatum datumOption (field 2))
              (referenceScriptHash . embedded <$> field 3)
  where
    legacyDatum = \case
      [] -> NoOutputDatum
      [h] -> OutputDatumHash (DatumHash (Builtins.toBuiltin (bytes "datum hash" h)))
      _ -> error "a legacy output has too many fields"
    datumOption t = case list "datum option" t of
      [k, h] | int "datum option" k == 0 -> OutputDatumHash (DatumHash (Builtins.toBuiltin (bytes "datum hash" h)))
      [k, d] | int "datum option" k == 1 -> OutputDatum (Datum (dataToBuiltinData (dataFromBytes (embedded d))))
      _ -> error "a datum option is malformed"

-- | The bytes of a tag-24 embedded CBOR item.
embedded :: Term -> ByteString
embedded = \case
  TTagged 24 t -> bytes "embedded CBOR" t
  _ -> error "an embedded CBOR item has no tag 24"

{- | Babbage/TxInfo.hs:107-108: the hash of the script, blake2b-224 of its
language tag and its bytes (a Plutus script's bytes, a native script's CBOR).
-}
referenceScriptHash :: ByteString -> ScriptHash
referenceScriptHash ref =
  let lang = BS.index ref 1
      script = case decodeCbor ref of
        TList [_, s] | lang /= 0 -> bytes "plutus script" s
        TList [_, _] -> BS.drop 2 ref
        _ -> error "a reference script is malformed"
   in if BS.index ref 0 /= 0x82 || lang > 3
        then error "a reference script is malformed"
        else ScriptHash (Builtins.blake2b_224 (Builtins.toBuiltin (BS.cons lang script)))

{- | Shelley address bytes to a Plutus address. A pointer or Byron address is
an error (TxInfo.hs translates a Byron address to a context error).
-}
address :: ByteString -> Address
address bs =
  let header = BS.head bs
      cred isScript h = if isScript then ScriptCredential (ScriptHash (Builtins.toBuiltin h)) else PubKeyCredential (PubKeyHash (Builtins.toBuiltin h))
      payment = cred (testBit header 4) (BS.take 28 (BS.drop 1 bs))
      staking = cred (testBit header 5) (BS.take 28 (BS.drop 29 bs))
   in case header `shiftR` 4 of
        n | n <= 3 && BS.length bs == 57 -> Address payment (Just (StakingHash staking))
        n | (n == 6 || n == 7) && BS.length bs == 29 -> Address payment Nothing
        n -> error $ "address kind " <> show n <> " is not translated"

value :: Term -> Value
value t =
  let (coin, assets) = case t of
        TList [c, m] -> (int "coin" c, multiAsset False m)
        TListI [c, m] -> (int "coin" c, multiAsset False m)
        c -> (int "coin" c, [])
   in Value . AssocMap.unsafeFromList $ (adaSymbol, AssocMap.singleton adaToken coin) : AssocMap.toList (assetMap assets)

{- | Alonzo/Plutus/TxInfo.hs:399-406: policies, then names, in key order (L4,
L7); the Conway decoder refuses a zero quantity and an empty policy
(Mary/Value.hs:343-352), so that is an error here. Mint quantities may be
negative, output quantities may not.
-}
multiAsset :: Bool -> Term -> [(ByteString, ByteString, Integer)]
multiAsset signed t =
  [ if q == 0 || (q < 0 && not signed) || null names then error "a multi-asset quantity is zero or negative, or a policy is empty" else (bytes "policy" p, bytes "asset name" n, q)
  | (p, m) <- pairs "multi-asset" t
  , let names = pairs "assets" m
  , (n, qt) <- names
  , let q = int "quantity" qt
  ]

assetMap :: [(ByteString, ByteString, Integer)] -> AssocMap.Map CurrencySymbol (AssocMap.Map TokenName Integer)
assetMap assets =
  AssocMap.unsafeFromList
    [ (CurrencySymbol (Builtins.toBuiltin p), AssocMap.unsafeFromList [(TokenName (Builtins.toBuiltin n), q) | (n, q) <- Map.toAscList names])
    | (p, names) <- Map.toAscList (Map.fromListWith (Map.unionWith dup) [(p, Map.singleton n q) | (p, n, q) <- assets])
    ]
  where
    dup = error "an asset is listed twice"

resolvedOut :: Resolved -> TxOut
resolvedOut r =
  TxOut
    (address (fromHex r.rAddress))
    ( Value . AssocMap.unsafeFromList $
        (adaSymbol, AssocMap.singleton adaToken (read (Text.unpack r.rLovelace)))
          : AssocMap.toList (assetMap [(fromHex p, fromHex n, read (Text.unpack q)) | (p, n, q) <- r.rAssets])
    )
    ( case (r.rInlineDatum, r.rDatumHash) of
        (Just d, _) -> OutputDatum (Datum (dataToBuiltinData (dataFromHex d)))
        (Nothing, Just h) -> OutputDatumHash (DatumHash (Builtins.toBuiltin (fromHex h)))
        (Nothing, Nothing) -> NoOutputDatum
    )
    (ScriptHash . Builtins.toBuiltin . fromHex <$> r.rReferenceScript)

-- * CBOR

decodeCbor :: ByteString -> Term
decodeCbor bs = case deserialiseFromBytes decodeTerm (LBS.fromStrict bs) of
  Right (rest, t) | LBS.null rest -> t
  Right _ -> error "trailing bytes after a CBOR item"
  Left err -> error $ "malformed CBOR: " <> show err

list :: String -> Term -> [Term]
list what = \case
  TList xs -> xs
  TListI xs -> xs
  _ -> error $ what <> " is not an array"

-- | A Conway set: an array, optionally behind tag 258, without duplicates.
set :: Ord a => String -> (Term -> a) -> Term -> [a]
set what item t =
  let xs = item <$> list what (case t of TTagged 258 x -> x; x -> x)
   in if length xs /= Map.size (Map.fromList ((,()) <$> xs)) then error (what <> " repeat an element") else xs

pairs :: String -> Term -> [(Term, Term)]
pairs what = \case
  TMap kvs -> kvs
  TMapI kvs -> kvs
  _ -> error $ what <> " is not a map"

int :: String -> Term -> Integer
int what = \case
  TInt i -> toInteger i
  TInteger i -> i
  _ -> error $ what <> " is not an integer"

bytes :: String -> Term -> ByteString
bytes what = \case
  TBytes b -> b
  TBytesI b -> LBS.toStrict b
  _ -> error $ what <> " is not a byte string"

fromHex :: Text -> ByteString
fromHex t = either (error . ("not hex: " <>)) id (Base16.decode (Text.encodeUtf8 t))

dataFromHex :: Text -> Data
dataFromHex = dataFromBytes . fromHex

dataFromBytes :: ByteString -> Data
dataFromBytes bs = either (error . ("malformed plutus data: " <>) . show) id (deserialiseOrFail (LBS.fromStrict bs))

-- * Mutations

{- | Structure-preserving mutants of a captured context, at most 40, taken in
turn from each kind so the cap drops no kind: drop each output; change each
output's datum in one place; change each redeemer of the script under test in
one place; remove each required signer; shift the validity interval by one
slot either way, or one bound by one slot.
-}
mutants :: Captured -> [(String, ScriptContext)]
mutants c = take 40 (interleave [dropped, datums, redeemers, signers, shifted])
  where
    ctx = c.context
    info = scriptContextTxInfo ctx
    outs = txInfoOutputs info
    with i = ctx {scriptContextTxInfo = i}
    dropped =
      [ ("drop output " <> show n, with info {txInfoOutputs = take n outs <> drop (n + 1) outs})
      | n <- [0 .. length outs - 1]
      ]
    datums =
      [ ("change the datum of output " <> show n, with info {txInfoOutputs = take n outs <> [o {txOutDatum = d}] <> drop (n + 1) outs})
      | (n, o) <- zip [0 :: Int ..] outs
      , d <- case txOutDatum o of
          OutputDatum (Datum b) -> [OutputDatum (Datum (dataToBuiltinData (changeAt 0 (builtinDataToData b))))]
          OutputDatumHash (DatumHash h) -> [OutputDatumHash (DatumHash (changeBytes h))]
          NoOutputDatum -> []
      ]
    redeemers =
      [ ("change redeemer " <> purposeName p <> " at leaf " <> show k, setRedeemer p r')
      | (p, Redeemer r) <- AssocMap.toList (txInfoRedeemers info)
      , p `elem` c.siblings
      , let d = builtinDataToData r
      , k <- [0 .. min 7 (leaves d - 1)]
      , let r' = changeAt k d
      ]
    setRedeemer p r' =
      let rs = [(q, if q == p then Redeemer (dataToBuiltinData r') else x) | (q, x) <- AssocMap.toList (txInfoRedeemers info)]
          own = if p == ownPurpose then Redeemer (dataToBuiltinData r') else scriptContextRedeemer ctx
       in ctx {scriptContextTxInfo = info {txInfoRedeemers = AssocMap.unsafeFromList rs}, scriptContextRedeemer = own}
    ownPurpose = case scriptContextScriptInfo ctx of
      SpendingScript ref _ -> Spending ref
      MintingScript cs -> Minting cs
      RewardingScript cred -> Rewarding cred
      _ -> error "script info not translated"
    sigs = txInfoSignatories info
    signers =
      [ ("remove signer " <> show n, with info {txInfoSignatories = take n sigs <> drop (n + 1) sigs})
      | n <- [0 .. length sigs - 1]
      ]
    Interval (LowerBound lo loC) (UpperBound hi hiC) = txInfoValidRange info
    move d = \case
      Finite (POSIXTime t) -> Finite (POSIXTime (t + d * c.slotLength))
      e -> e
    range l h = with info {txInfoValidRange = Interval (LowerBound l loC) (UpperBound h hiC)}
    shifted =
      [ (n, range l h)
      | (n, l, h) <-
          [ ("shift the validity interval one slot earlier", move (-1) lo, move (-1) hi)
          , ("shift the validity interval one slot later", move 1 lo, move 1 hi)
          , ("start the validity interval one slot later", move 1 lo, hi)
          , ("end the validity interval one slot later", lo, move 1 hi)
          ]
      , (l, h) /= (lo, hi)
      ]

interleave :: [[a]] -> [a]
interleave xss = case filter (not . null) xss of
  [] -> []
  ys -> fmap head ys <> interleave (fmap (drop 1) ys)

purposeName :: ScriptPurpose -> String
purposeName = \case
  Spending (TxOutRef (TxId h) i) -> "spend " <> take 8 (show h) <> "#" <> show i
  Minting (CurrencySymbol cs) -> "mint " <> take 8 (show cs)
  Rewarding _ -> "reward"
  _ -> "other"

-- | Leaves of a datum, depth first: integers, byte strings, empty constructors, lists and maps.
leaves :: Data -> Int
leaves = \case
  Constr _ [] -> 1
  Constr _ fs -> sum (leaves <$> fs)
  List [] -> 1
  List xs -> sum (leaves <$> xs)
  Map [] -> 1
  Map kvs -> sum [leaves v | (_, v) <- kvs]
  _ -> 1

-- | Changes leaf @k@ (depth first; map values only): an integer by one, a
-- byte string's last byte, an empty constructor's index, an empty list or map
-- gains an element.
changeAt :: Int -> Data -> Data
changeAt k0 d0 = snd (go k0 d0)
  where
    go :: Int -> Data -> (Int, Data)
    go k d = case d of
      Constr i [] -> leaf k (Constr (i + 1) [])
      Constr i fs -> Constr i <$> many k fs
      List [] -> leaf k (List [I 0])
      List xs -> List <$> many k xs
      Map [] -> leaf k (Map [(I 0, I 0)])
      Map kvs -> let (k', vs) = many k (snd <$> kvs) in (k', Map (zip (fst <$> kvs) vs))
      I n -> leaf k (I (n + 1))
      B b -> leaf k (B (if BS.null b then "\0" else BS.init b <> BS.singleton (BS.last b `xor` 1)))
      where
        leaf 0 changed = (-1, changed)
        leaf n _ = (n - 1, d)
    many k = \case
      [] -> (k, [])
      x : xs ->
        let (k', x') = go k x
            (k'', xs') = many k' xs
         in (k'', x' : xs')

changeBytes :: BuiltinByteString -> BuiltinByteString
changeBytes h =
  let b = Builtins.fromBuiltin h
   in Builtins.toBuiltin (BS.init b <> BS.singleton (BS.last b `xor` 1))
