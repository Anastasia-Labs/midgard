{- | Canonical CBOR deserialiser and head-reader golden vectors, loaded from
@tests/fixtures/cbor-goldens.json@.
-}
module Kernels.Cbor.Goldens (
  Row (..),
  rows,
  refusedMutatedRows,
  headReads,
  headDeserialises,
  refusedByBothEntries,
  decodesToInputs,
) where

import Data.Aeson (FromJSON (parseJSON), eitherDecodeFileStrict, withObject, (.:))
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as Base16
import Data.Text (Text)
import Data.Text.Encoding qualified as Text
import System.IO.Unsafe (unsafePerformIO)

data Row = Row {input :: ByteString, dataEntry :: Maybe ByteString, envelopeEntry :: Maybe ByteString}

data RowJ = RowJ Text (Maybe Text) (Maybe Text)

instance FromJSON RowJ where
  parseJSON = withObject "row" $ \o ->
    RowJ <$> o .: "input" <*> o .: "data" <*> o .: "envelope"

data GoldensFile = GoldensFile
  { gRows :: [RowJ]
  , gRefusedMutated :: [Text]
  , gHeadReads :: [(Text, Integer, Maybe (Integer, Integer, Integer))]
  , gHeadDeserialises :: [(Text, Maybe Text)]
  , gRefusedBoth :: [Text]
  , gDecodesTo :: [Text]
  }

instance FromJSON GoldensFile where
  parseJSON = withObject "cbor-goldens" $ \o ->
    GoldensFile
      <$> o .: "rows"
      <*> o .: "refusedMutatedRows"
      <*> o .: "headReads"
      <*> o .: "headDeserialises"
      <*> o .: "refusedByBothEntries"
      <*> o .: "decodesToInputs"

fromHex :: Text -> ByteString
fromHex t = either (error . ("invalid hex in cbor-goldens.json: " <>)) id (Base16.decode (Text.encodeUtf8 t))

goldens :: GoldensFile
goldens = unsafePerformIO $ do
  eitherDecodeFileStrict "tests/fixtures/cbor-goldens.json" >>= \case
    Left err -> fail ("cannot read tests/fixtures/cbor-goldens.json: " <> err)
    Right g -> pure g
{-# NOINLINE goldens #-}

rows :: [Row]
rows = [Row (fromHex i) (fromHex <$> d) (fromHex <$> e) | RowJ i d e <- goldens.gRows]

refusedMutatedRows :: [ByteString]
refusedMutatedRows = fromHex <$> goldens.gRefusedMutated

headReads :: [(ByteString, Integer, Maybe (Integer, Integer, Integer))]
headReads = [(fromHex b, off, expected) | (b, off, expected) <- goldens.gHeadReads]

headDeserialises :: [(ByteString, Maybe ByteString)]
headDeserialises = [(fromHex b, fromHex <$> expected) | (b, expected) <- goldens.gHeadDeserialises]

refusedByBothEntries :: [ByteString]
refusedByBothEntries = fromHex <$> goldens.gRefusedBoth

decodesToInputs :: [ByteString]
decodesToInputs = fromHex <$> goldens.gDecodesTo
