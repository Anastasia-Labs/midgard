{- | Writes the Midgard Plutarch validators as a CIP-57 blueprint JSON file.

Default invocation @midgard-export <output.json>@ exports the
@preprod-testing@ profile with pure-Plutarch verifier hashes and witness
prefix, merging CIP-57 ABI metadata from @blueprint-schema.json@ (or
@onchain/plutarch/blueprint-schema.json@), and keeps the @size@ field on
each validator entry for size-gate tooling.

@midgard-export --print-pins@ prints the pure-Plutarch verifier script hashes
and user-events witness script prefix as JSON on stdout.
-}
module Main (main) where

import Data.Aeson (FromJSON (parseJSON), Value, eitherDecodeFileStrict, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Short qualified as SBS
import Data.List (intercalate, isPrefixOf, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Midgard.Env (Env (..), allProfileNames, defaultProfile, profileByName)
import Midgard.Scripts (scriptHashOfBytes, scripts)
import Plutarch.Script (serialiseScript)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs)
import System.Exit (die, exitSuccess)
import System.FilePath (takeDirectory)

data Options = Options
  { optProfile :: String
  , optSchema :: Maybe FilePath
  , optOutput :: Maybe FilePath
  , optPrintPins :: Bool
  , optHelp :: Bool
  }

defaultOptions :: Options
defaultOptions =
  Options
    { optProfile = "preprod-testing"
    , optSchema = Nothing
    , optOutput = Nothing
    , optPrintPins = False
    , optHelp = False
    }

data ValidatorMeta = ValidatorMeta
  { metaTitle :: Text
  , metaDatum :: Maybe Value
  , metaRedeemer :: Maybe Value
  , metaParameters :: Maybe Value
  }

instance FromJSON ValidatorMeta where
  parseJSON = withObject "validator" $ \o ->
    ValidatorMeta
      <$> o .: "title"
      <*> o .:? "datum"
      <*> o .:? "redeemer"
      <*> o .:? "parameters"

data SchemaBlueprint = SchemaBlueprint [ValidatorMeta] (Maybe Value)

instance FromJSON SchemaBlueprint where
  parseJSON = withObject "blueprint" $ \o ->
    SchemaBlueprint
      <$> o .: "validators"
      <*> o .:? "definitions"

usageText :: String
usageText =
  unlines
    [ "usage: midgard-export [--profile <name>] [--schema <path>] <output.json>"
    , "       midgard-export --print-pins"
    , ""
    , "  --profile <name>   Deployment profile (default: preprod-testing)"
    , "                     Valid profiles: " <> intercalate ", " allProfileNames
    , "  --schema <path>    CIP-57 ABI metadata JSON for definitions/parameters/datum/redeemer"
    , "                     (default: blueprint-schema.json or onchain/plutarch/blueprint-schema.json)"
    , "  --print-pins       Print pure-Plutarch verifier hashes and witness prefix as JSON"
    ]

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "-h" || arg == "--help" = Right opts {optHelp = True}
      | arg == "--print-pins" = go opts {optPrintPins = True} rest
      | arg == "--profile" = case rest of
          (p : more) -> go opts {optProfile = p} more
          [] -> Left "--profile requires a profile name"
      | Just p <- stripPrefix "--profile=" arg = go opts {optProfile = p} rest
      | arg == "--schema" = case rest of
          (p : more) -> go opts {optSchema = Just p} more
          [] -> Left "--schema requires a file path"
      | Just p <- stripPrefix "--schema=" arg = go opts {optSchema = Just p} rest
      | "-" `isPrefixOf` arg = Left ("unknown option: " <> arg)
      | otherwise = case optOutput opts of
          Nothing -> go opts {optOutput = Just arg} rest
          Just _ -> Left ("unexpected extra positional argument: " <> arg)

loadSchema :: Maybe FilePath -> IO (Map Text ValidatorMeta, Maybe Value)
loadSchema (Just path) = do
  exists <- doesFileExist path
  if not exists
    then die ("schema file not found: " <> path)
    else readSchema path
loadSchema Nothing = findDefault ["blueprint-schema.json", "onchain/plutarch/blueprint-schema.json"]
  where
    findDefault [] =
      die "CIP-57 schema not found (expected blueprint-schema.json or onchain/plutarch/blueprint-schema.json; pass --schema <path>)"
    findDefault (candidate : more) = do
      exists <- doesFileExist candidate
      if exists
        then readSchema candidate
        else findDefault more

readSchema :: FilePath -> IO (Map Text ValidatorMeta, Maybe Value)
readSchema path =
  eitherDecodeFileStrict path >>= \case
    Left err -> die ("cannot parse CIP-57 schema at " <> path <> ": " <> err)
    Right (SchemaBlueprint entries defs) ->
      pure (Map.fromList [(metaTitle e, e) | e <- entries], defs)

preambleValue :: Value
preambleValue =
  object
    [ "title" .= ("midgard/plutarch" :: Text)
    , "description" .= ("Midgard on-chain contracts (Plutarch)" :: Text)
    , "version" .= ("0.2.0" :: Text)
    , "plutusVersion" .= ("v3" :: Text)
    , "compiler"
        .= object
          [ "name" .= ("Plutarch" :: Text)
          , "version" .= ("1.14.0" :: Text)
          ]
    , "license" .= ("BUSL-1.1" :: Text)
    ]

hexText :: BS.ByteString -> Text
hexText = Text.decodeUtf8 . Base16.encode

pinsValue :: Value
pinsValue =
  object
    [ "user_events_witness_script_prefix" .= hexText defaultProfile.userEventsWitnessScriptPrefix
    , "plutarch_phas_validator_hash" .= hexText defaultProfile.phasValidatorHash
    , "plutarch_pexcludes_validator_hash" .= hexText defaultProfile.pexcludesValidatorHash
    , "mpf_chunked_verify_validator_hash" .= hexText defaultProfile.mpfChunkedVerifyValidatorHash
    ]

main :: IO ()
main = do
  args <- getArgs
  opts <- case parseArgs args of
    Left err -> die (err <> "\n\n" <> usageText)
    Right o -> pure o
  if optHelp opts
    then putStr usageText >> exitSuccess
    else pure ()
  if optPrintPins opts
    then LBS.putStr (encodePretty pinsValue <> "\n") >> exitSuccess
    else pure ()
  out <- case optOutput opts of
    Just path -> pure path
    Nothing -> die ("missing <output.json>\n\n" <> usageText)
  env <- case profileByName (optProfile opts) of
    Just e -> pure e
    Nothing ->
      die $
        "unknown profile: "
          <> optProfile opts
          <> "\nvalid profiles: "
          <> intercalate ", " allProfileNames
  (metaByTitle, defs) <- loadSchema (optSchema opts)
  let compiledScripts = scripts env
      missingMeta = [title | (title, _) <- compiledScripts, not (Map.member title metaByTitle)]
  if not (null missingMeta)
    then die ("blueprint-schema.json is missing validator metadata for: " <> intercalate ", " (Text.unpack <$> missingMeta))
    else pure ()
  let renderValidator (title, s) =
        let bytes = SBS.fromShort (serialiseScript s)
            hashHex = hexText (scriptHashOfBytes bytes)
            meta = metaByTitle Map.! title
            metaFields =
              maybe [] (\d -> ["datum" .= d]) (metaDatum meta)
                <> maybe [] (\r -> ["redeemer" .= r]) (metaRedeemer meta)
                <> maybe [] (\ps -> ["parameters" .= ps]) (metaParameters meta)
         in object $
              ["title" .= title]
                <> metaFields
                <> [ "compiledCode" .= hexText bytes
                   , "hash" .= hashHex
                   , "size" .= BS.length bytes
                   ]
  createDirectoryIfMissing True (takeDirectory out)
  LBS.writeFile out . encodePretty . object $
    [ "preamble" .= preambleValue
    , "validators" .= fmap renderValidator compiledScripts
    ]
      <> maybe [] (\d -> ["definitions" .= d]) defs
