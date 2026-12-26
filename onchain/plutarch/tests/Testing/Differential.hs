{- | Evaluates script contexts on Midgard's Plutarch validators and checks that
each validator produces the expected verdict, decodes as Plutus V3 at protocol
version 11, and records sizes and execution budgets in a 'Ledger'.

A script accepts when it evaluates to the unit constant (the Plutus V3 ledger
rule). Each case carries an 'Expect':

* 'Accept', 'ShapeOnly', and 'ProvenRedundant' require the Plutarch script to
  accept.
* 'Reject' and 'AikenDefect' require the Plutarch script to reject.
-}
module Testing.Differential (
  Expect (..),
  Case (..),
  Ledger,
  newLedger,
  renderLedger,
  differential,
  differentialPort,
  preprodScripts,

  -- * Evaluation
  evaluated,
  units,
) where

import Control.Exception (evaluate)
import Data.Aeson (ToJSON (toJSON), Value (Number))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Midgard.Env (preprodTesting)
import Midgard.Scripts (scripts)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Script (Script (Script), serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusCore.Evaluation.Machine.ExMemory (ExCPU (ExCPU), ExMemory (ExMemory))
import PlutusLedgerApi.Common (
  MajorProtocolVersion (MajorProtocolVersion),
  PlutusLedgerLanguage (PlutusV3),
  deserialiseScript,
 )
import PlutusLedgerApi.V3 (Data (B, Constr, I, List), ScriptContext, toData)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Text.Printf (printf)
import UntypedPlutusCore qualified as UPLC

data Expect
  = -- | The validator accepts.
    Accept
  | -- | The validator rejects.
    Reject
  | -- | Accepted because only used redeemer fields are read (D1); text
    -- documents why accepting is harmless.
    ShapeOnly String
  | -- | Accepted because a redundant check is guaranteed by a ledger or
    -- cross-validator invariant; text cites the proof.
    ProvenRedundant String
  | -- | Rejected by Plutarch (closing a historical bug); text documents the
    -- invariant enforced.
    AikenDefect String
  deriving stock (Eq, Show)

data Verdict = Accepts | Rejects
  deriving stock (Eq, Show)

-- | What the Plutarch script must do.
wanted :: Expect -> Verdict
wanted = \case
  Accept -> Accepts
  Reject -> Rejects
  ShapeOnly _ -> Accepts
  ProvenRedundant _ -> Accepts
  AikenDefect _ -> Rejects

data Case = Case
  { name :: String
  , params :: [Data]
  -- ^ The validator parameters, in blueprint order.
  , scriptContext :: ScriptContext
  , expect :: Expect
  }

data Measurement = Measurement
  { validator :: !Text
  , label :: !String
  , verdict :: !Expect
  , plutarch :: !ExBudget
  }

data Sizes = Sizes !Text !Int

data Ledger = Ledger (IORef [Measurement]) (IORef [Sizes])

newLedger :: IO Ledger
newLedger = Ledger <$> newIORef [] <*> newIORef []

-- | Far above any transaction's limit, so a verdict is never a budget overrun.
budgetLimit :: ExBudget
budgetLimit = ExBudget (ExCPU 1_000_000_000_000) (ExMemory 1_000_000_000_000)

-- | The constant a script evaluates to on the arguments, none for a failure, and the budget spent.
evaluated :: Script -> [Data] -> (Maybe (PLC.Some (PLC.ValueOf PLC.DefaultUni)), ExBudget)
evaluated script args =
  case evalScript' budgetLimit (applyArguments script args) of
    (Right (Script (UPLC.Program _ _ (UPLC.Constant _ value))), spent, _) -> (Just value, spent)
    (_, spent, _) -> (Nothing, spent)

runData :: Script -> [Data] -> Data -> (Verdict, ExBudget)
runData script args ctxData =
  case evaluated script (args <> [ctxData]) of
    (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), spent) -> (Accepts, spent)
    (_, spent) -> (Rejects, spent)

-- | Non-dispute-thread validation-trace validators whose datums stay 2-field or
-- do not carry a @StepDatum@ dispute thread.
nonDisputeThreadVtNames :: [Text]
nonDisputeThreadVtNames =
  [ "dispute_v1"
  , "source_v1"
  , "case_config_v1"
  , "case_v1"
  , "dispute_bond_v1"
  , "proof_item_v1"
  , "thread_expiry_v1"
  ]

vtDisputeBaseName :: Text -> Maybe Text
vtDisputeBaseName title = do
  rest <- Text.stripPrefix "fraud_proofs/validation_trace/" title
  if Text.isSuffixOf ".spend" rest || Text.isSuffixOf ".else" rest
    then
      let base = Text.takeWhile (/= '.') rest
       in if base `elem` nonDisputeThreadVtNames then Nothing else Just base
    else Nothing

-- | True for validation-trace dispute-thread @.spend@ and @.else@ titles whose
-- validators carry a 3-field @StepDatum@ with @ThreadExpiryHeaderV1@ in field 2.
isVtDisputeThreadTitle :: Text -> Bool
isVtDisputeThreadTitle = maybe False (const True) . vtDisputeBaseName

-- | Distinct 28-byte fallback expiry hash (avoiding @0xee@ used in test fixtures).
defaultVtExpiryHash :: ByteString
defaultVtExpiryHash =
  BS.pack [0xfe, 0xed, 0xfa, 0xce, 0x7e, 0x57, 0x00, 0x01] <> BS.replicate 20 0xe9

expiryHashForVtTitle :: Text -> [Data] -> ByteString
expiryHashForVtTitle title params =
  case vtDisputeBaseName title of
    Just base
      | base `elem` ["game_v1", "boundary_v1", "timeout_v1", "award_v1"] ->
          case [bs | B bs <- reverse params, BS.length bs == 28] of
            bs : _ -> bs
            [] -> defaultVtExpiryHash
    _ -> defaultVtExpiryHash

-- | Idempotently upgrade a well-formed 2-field @StepDatum@
-- (@Constr 0 [B prover28, Some _ | None]@) to 3-field @StepDatum@ carrying
-- @ThreadExpiryHeaderV1@. Malformed datums and 3-field datums pass through
-- untouched.
upgradeStepDatum :: Data -> Data -> Data
upgradeStepDatum expiryHeader = \case
  Constr 0 [B prover, stateOpt@(Constr 0 [_])]
    | BS.length prover == 28 ->
        Constr 0 [B prover, stateOpt, expiryHeader]
  Constr 0 [B prover, stateOpt@(Constr 1 [])]
    | BS.length prover == 28 ->
        Constr 0 [B prover, stateOpt, expiryHeader]
  other -> other

upgradeTxOutDatum :: Data -> Data -> Data
upgradeTxOutDatum expiryHeader = \case
  Constr 0 [addr, val, Constr 2 [d], refScr] ->
    Constr 0 [addr, val, Constr 2 [upgradeStepDatum expiryHeader d], refScr]
  other -> other

-- | Upgrade well-formed 2-field @StepDatum@ values in @ScriptInfo.SpendingScript@
-- and @tx.outputs@ inline datums for VT dispute-thread fixtures that construct
-- 2-field step datums.
upgradeVtStepDatums :: Text -> [Data] -> Data -> Data
upgradeVtStepDatums title params ctxData =
  case ctxData of
    Constr 0 [Constr 0 (ins : refIns : List outs : txRest), red, scriptInfo] ->
      let expiryHeader = Constr 0 [I 1000, B (BS.replicate 28 0xde), B (expiryHashForVtTitle title params)]
          outs' = fmap (upgradeTxOutDatum expiryHeader) outs
          scriptInfo' = case scriptInfo of
            Constr 1 [outRef, Constr 0 [d]] ->
              Constr 1 [outRef, Constr 0 [upgradeStepDatum expiryHeader d]]
            other -> other
       in Constr 0 [Constr 0 (ins : refIns : List outs' : txRest), red, scriptInfo']
    other -> other

serialisedSize :: Script -> Int
serialisedSize = SBS.length . serialiseScript

{- | Evaluates every case on @ported@ under @title@, asserting PV11 Plutus V3
deserialisation and the expected verdict for each case.
-}
differential :: Ledger -> Text -> Script -> [Case] -> TestTree
differential (Ledger measurements sizes) title ported cases =
  testGroup (Text.unpack title) $
    testCase "decodes as Plutus V3 at protocol version 11" decodes
      : fmap one cases
  where
    decodes = do
      let !pSize = serialisedSize ported
      atomicModifyIORef' sizes $ \s ->
        (Sizes title pSize : s, ())
      case deserialiseScript PlutusV3 (MajorProtocolVersion 11) (serialiseScript ported) of
        Left err -> assertFailure ("Plutarch script does not decode: " <> show err)
        Right _ -> pure ()
    one c = testCase c.name $ do
      -- A description 'Testing.Tx' refuses is an 'error' inside the context.
      -- Left lazy it would surface inside evaluation and read as a rejection,
      -- so a rejecting case would pass having tested nothing.
      let ctxData = toData c.scriptContext
      _ <- evaluate (length (show (c.params, ctxData)))
      let portedCtxData =
            if isVtDisputeThreadTitle title
              then upgradeVtStepDatums title c.params ctxData
              else ctxData
          (portedVerdict, portedBudget@(ExBudget !_ !_)) = runData ported c.params portedCtxData
      atomicModifyIORef' measurements $ \m ->
        (Measurement title c.name c.expect portedBudget : m, ())
      let portedWanted = wanted c.expect
      assertBool
        ("the Plutarch script " <> show portedVerdict <> ", expected " <> show portedWanted)
        (portedVerdict == portedWanted)

-- | Compiled scripts for 'preprodTesting', shared across all 'differentialPort'
-- groups so each validator is compiled once instead of once per handler title.
preprodScripts :: Map Text Script
preprodScripts = Map.fromList (scripts preprodTesting)
{-# NOINLINE preprodScripts #-}

-- | Evaluates cases on the script 'Midgard.Scripts' registers under @title@.
differentialPort :: Ledger -> Text -> [Case] -> TestTree
differentialPort ledger title =
  case Map.lookup title preprodScripts of
    Just s -> differential ledger title s
    Nothing -> error $ "no script is titled " <> Text.unpack title

-- | The integer inside a budget component, which exposes it only as JSON.
units :: ToJSON a => a -> Integer
units x = case toJSON x of
  Number n -> truncate n
  other -> error $ "a budget component is not a number: " <> show other

-- | Sizes in bytes, then CPU and memory units of every accepting case.
renderLedger :: Ledger -> IO String
renderLedger (Ledger measurements sizes) = do
  ms <- readIORef measurements
  ss <- readIORef sizes
  let sizeLine (Sizes t p) =
        printf "%-52s %8d" (Text.unpack t) p
      caseLine m =
        let ExBudget pc pm = m.plutarch
         in printf
              "%-40s %-44s %12d %10d"
              (Text.unpack m.validator)
              m.label
              (units pc)
              (units pm)
  pure . unlines $
    [ "script size in bytes: validator, Plutarch"
    ]
      <> fmap sizeLine (sortOn (\(Sizes t _) -> t) ss)
      <> [ ""
         , "accepting cases: validator, case, CPU Plutarch, memory Plutarch"
         ]
      <> fmap caseLine (sortOn (\m -> (m.validator, m.label)) [m | m <- ms, m.verdict == Accept])
      <> [ ""
         , "D1 shape-relaxed cases accepted by Plutarch: validator, case, why it is harmless"
         ]
      <> [ printf "%-40s %-44s %s" (Text.unpack m.validator) m.label why
         | m <- sortOn (\m -> (m.validator, m.label)) ms
         , ShapeOnly why <- [m.verdict]
         ]
      <> [ ""
         , "proven-redundant cases accepted by Plutarch: validator, case, proof"
         ]
      <> [ printf "%-40s %-44s %s" (Text.unpack m.validator) m.label why
         | m <- sortOn (\m -> (m.validator, m.label)) ms
         , ProvenRedundant why <- [m.verdict]
         ]
      <> [ ""
         , "hardened cases rejected by Plutarch: validator, case, invariant"
         ]
      <> [ printf "%-40s %-44s %s" (Text.unpack m.validator) m.label why
         | m <- sortOn (\m -> (m.validator, m.label)) ms
         , AikenDefect why <- [m.verdict]
         ]
