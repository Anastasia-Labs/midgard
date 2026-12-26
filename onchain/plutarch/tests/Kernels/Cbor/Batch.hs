{- | Batch kernel probe runner: one test per family of inputs, running every
input through the Plutarch kernel and failing naming any input whose verdict
fails. Costs are measured for cases whose name starts with @cost: @.
-}
module Kernels.Cbor.Batch (Family, probes, withCost) where

import Data.Aeson (ToJSON (toJSON), Value (Number))
import Data.ByteString.Short qualified as SBS
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Midgard.Lib.Data (pat, pcaseInt, pcheck, pconstr, pconstrFields, pevaluated, pnonEmpty)
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Prelude
import Plutarch.Script (Script (Script), serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusCore.Evaluation.Machine.ExMemory (ExCPU (ExCPU), ExMemory (ExMemory))
import PlutusLedgerApi.Common (MajorProtocolVersion (MajorProtocolVersion), PlutusLedgerLanguage (PlutusV3), deserialiseScript)
import PlutusLedgerApi.V3 (CurrencySymbol (CurrencySymbol), Data (Constr, List), ScriptPurpose (Minting), TokenName (TokenName), toData)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, testCaseInfo)
import Testing.Probe (ProbeCase (..), Want (..))
import Testing.Tx (emptyTx, mint, mintingContext, redeemers)
import Text.Printf (printf)
import UntypedPlutusCore qualified as UPLC

-- | A named family of cases.
type Family = (String, [ProbeCase])

-- | The first cases, measured: their names take the @cost: @ prefix.
withCost :: Int -> [ProbeCase] -> [ProbeCase]
withCost n cases = [c {name = "cost: " <> c.name} | c <- take n cases] <> drop n cases

-- | The result as a constant, or nothing for a failure, and the budget spent.
run :: Script -> [Data] -> (Maybe (PLC.Some (PLC.ValueOf PLC.DefaultUni)), ExBudget)
run script arguments =
  case evalScript' limit (applyArguments script arguments) of
    (Right (Script (UPLC.Program _ _ (UPLC.Constant _ value))), spent, _) -> (Just value, spent)
    (_, spent, _) -> (Nothing, spent)
  where
    limit = ExBudget (ExCPU 1_000_000_000_000) (ExMemory 1_000_000_000_000)

accepts :: Maybe (PLC.Some (PLC.ValueOf PLC.DefaultUni)) -> Bool
accepts = \case
  Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
  _ -> False

policy :: CurrencySymbol
policy = CurrencySymbol "\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa"

is :: Data -> Data
is v = Constr 0 [v]

runs, skip :: Data
runs = Constr 1 []
skip = Constr 2 []

context :: Data -> [Data] -> Data
context expected args =
  toData $
    mintingContext
      emptyTx
        { mint = [(policy, TokenName "t", 1)]
        , redeemers = [(Minting policy, Constr 0 (expected : args))]
        }
      policy

-- | Evaluates every family of cases on @port@, one test per family.
probes :: Text -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [Family] -> TestTree
probes title port families =
  testGroup
    (Text.unpack title)
    ( testCase "decodes as Plutus V3 at protocol version 11" decodes
        : testCaseInfo "cost of the call alone" cost
        : [testCaseInfo family (batch cases) | (family, cases) <- families]
    )
  where
    wrapped = compiled $ plam $ \ctx ->
      pnonEmpty (pconstrFields (pat 1 (pconstrFields ctx))) $ \expected arguments ->
        pconstr expected $ \mode fields ->
          pcaseInt
            mode
            [ pcheck (port # arguments #== pat 0 fields)
            , pevaluated (port # arguments) (pconstant ())
            , pconstant ()
            ]
    alone = compiled $ plam $ \arguments -> port # (pasList # arguments)
    portResult :: ProbeCase -> Maybe Data
    portResult c = case run alone [List c.args] of
      (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData value)), _) -> Just value
      _ -> Nothing
    verdict expected c = accepts (fst (run wrapped [context expected c.args]))

    decodes =
      case deserialiseScript PlutusV3 (MajorProtocolVersion 11) (serialiseScript wrapped) of
        Left err -> assertFailure ("the Plutarch script does not decode: " <> show err)
        Right _ -> pure ()

    check :: ProbeCase -> Maybe String
    check c = case c.want of
      Returns v
        | verdict (is v) c -> Nothing
        | otherwise -> Just (describe ("returns " <> show v) [("port accepts Is(value)", verdict (is v) c)])
      Succeeds
        | verdict runs c -> Nothing
        | otherwise -> Just (describe "succeeds" [("port accepts Runs", verdict runs c)])
      Fails
        | not (verdict runs c) && verdict skip c -> Nothing
        | otherwise ->
            Just
              ( describe
                  "fails"
                  [ ("port accepts Runs", verdict runs c)
                  , ("port accepts Skip", verdict skip c)
                  ]
              )
      where
        describe wantedOutcome facts =
          c.name
            <> ": expected the call to "
            <> wantedOutcome
            <> "; port gives "
            <> maybe "a failure" show (portResult c)
            <> concat ["; " <> what <> ": " <> show b | (what, b) <- facts]

    batch cases = case [m | Just m <- check <$> cases] of
      [] -> pure (show (length cases) <> " inputs")
      mismatches -> assertFailure (show (length mismatches) <> " of " <> show (length cases) <> " inputs failed:\n" <> unlines mismatches)

    cost = do
      rows <- mapM costOf [c | (_, cases) <- families, c <- cases, "cost: " `isPrefixOf` c.name, returns c.want]
      pure . unlines $
        printf "port alone: %d bytes" (SBS.length (serialiseScript alone))
          : "case, CPU Plutarch, memory Plutarch"
          : rows
    returns = \case
      Fails -> False
      _ -> True
    costOf c = do
      let (ranResult, ExBudget ranCpu ranMem) = run wrapped [context runs c.args]
          (skippedResult, ExBudget skippedCpu skippedMem) = run wrapped [context skip c.args]
      if accepts ranResult && accepts skippedResult
        then
          pure $
            printf
              "%-44s %12d %10d"
              (drop 6 c.name)
              (units ranCpu - units skippedCpu)
              (units ranMem - units skippedMem)
        else assertFailure (c.name <> ": a Runs or Skip evaluation fails")

-- | The integer inside a budget component, which exposes it only as JSON.
units :: ToJSON a => a -> Integer
units x = case toJSON x of
  Number n -> truncate n
  other -> error ("a budget component is not a number: " <> show other)
