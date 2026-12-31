{- | Batch kernel probe runner: one test per family of inputs, running every
input directly through the compiled Plutarch kernel (no @ScriptContext@
wrapper) and failing naming any input whose verdict fails.
-}
module Kernels.Cbor.Batch (Family, fails, probes, withCost) where

import Control.Exception (evaluate)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Prelude
import Plutarch.Script (Script (Script), serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusCore.Evaluation.Machine.ExMemory (ExCPU (ExCPU), ExMemory (ExMemory))
import PlutusLedgerApi.Common (MajorProtocolVersion (MajorProtocolVersion), PlutusLedgerLanguage (PlutusV3), deserialiseScript)
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, testCaseInfo)
import Testing.Probe (ProbeCase (..), Want (..))
import UntypedPlutusCore qualified as UPLC

-- | A named family of cases.
type Family = (String, [ProbeCase])

-- | The cases of these families that are refused.
fails :: [Family] -> [ProbeCase]
fails families = [c | (_, cases) <- families, c@ProbeCase {want = Fails} <- cases]

-- | Compatibility no-op kept for callers that previously marked cost rows.
withCost :: Int -> [ProbeCase] -> [ProbeCase]
withCost _ = id

forceData :: Data -> ()
forceData = \case
  Constr i ds -> i `seq` foldr (\d acc -> forceData d `seq` acc) () ds
  Map ps -> foldr (\(k, v) acc -> forceData k `seq` forceData v `seq` acc) () ps
  List ds -> foldr (\d acc -> forceData d `seq` acc) () ds
  I i -> i `seq` ()
  B b -> b `seq` ()

-- | Evaluates @script@ directly on @arguments@, returning its @Data@ result or @Nothing@ on failure.
evalAlone :: Script -> [Data] -> Maybe Data
evalAlone script arguments =
  case evalScript' limit (applyArguments script [List arguments]) of
    (Right (Script (UPLC.Program _ _ (UPLC.Constant _ (PLC.Some (PLC.ValueOf PLC.DefaultUniData value))))), _, _) -> Just value
    _ -> Nothing
  where
    limit = ExBudget (ExCPU 1_000_000_000_000) (ExMemory 1_000_000_000_000)

-- | Evaluates every family of cases directly on @port@, one test per family.
probes :: Text -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [Family] -> TestTree
probes title port families =
  testGroup
    (Text.unpack title)
    ( testCase "decodes as Plutus V3 at protocol version 11" decodes
        : [testCaseInfo family (batch cases) | (family, cases) <- families]
    )
  where
    alone = compiled $ plam $ \arguments -> port # (pasList # arguments)

    decodes =
      case deserialiseScript PlutusV3 (MajorProtocolVersion 11) (serialiseScript alone) of
        Left err -> assertFailure ("the Plutarch script does not decode: " <> show err)
        Right _ -> pure ()

    check :: ProbeCase -> IO (Maybe String)
    check c = do
      evaluate (forceData (List c.args))
      pure $ case (c.want, evalAlone alone c.args) of
        (Returns v, Just actual) | actual == v -> Nothing
        (Returns v, actual) -> Just (describe ("returns " <> show v) actual)
        (Succeeds, Just _) -> Nothing
        (Succeeds, Nothing) -> Just (describe "succeeds" Nothing)
        (Fails, Nothing) -> Nothing
        (Fails, actual) -> Just (describe "fails" actual)
      where
        describe wantedOutcome actual =
          c.name
            <> ": expected the call to "
            <> wantedOutcome
            <> "; port gives "
            <> maybe "a failure" show actual

    batch cases = do
      mismatches <- catMaybes <$> mapM check cases
      case mismatches of
        [] -> pure (show (length cases) <> " inputs")
        ms -> assertFailure (show (length ms) <> " of " <> show (length cases) <> " inputs failed:\n" <> unlines ms)
