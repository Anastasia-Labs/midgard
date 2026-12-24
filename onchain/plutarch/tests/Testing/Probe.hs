{- | Evaluates Plutarch library kernels standalone inside a minting-script
wrapper and records execution cost per call.

A probe's redeemer is @Constr 0 (expected : arguments)@, where @expected@ is:

* @Is(value)@ (@Constr 0 [value]@): the result must equal @value@;
* @Runs@ (@Constr 1 []@): the call must succeed without failing;
* @Skip@ (@Constr 2 []@): the function is not called (used to confirm that
  argument decoding succeeds and to subtract wrapper overhead from cost).

The cost of a call is @Runs - Skip@ CPU and memory units.
-}
module Testing.Probe (
  Want (..),
  ProbeCase (..),
  probe,

  -- * Ports that read the transaction
  Port (..),
  ofArguments,
  ofTransaction,
  probeWith,
) where

import Data.ByteString.Short qualified as SBS
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Midgard.Lib.Data (pat, pcaseInt, pcheck, pconstr, pconstrFields, pevaluated, pnonEmpty)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script, serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (CurrencySymbol (CurrencySymbol), Data (Constr), ScriptPurpose (Minting), TokenName (TokenName), toData)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCaseInfo)
import Testing.Differential (Case (..), Expect (Accept, Reject), Ledger, differential, evaluated, units)
import Testing.Tx (Tx (..), emptyTx, mintingContext)
import Text.Printf (printf)

data Want
  = -- | The function returns this exact value.
    Returns Data
  | -- | The call succeeds without failing.
    Succeeds
  | -- | The call fails (refuses @Runs@, accepts @Skip@).
    Fails

data ProbeCase = ProbeCase
  { name :: String
  , args :: [Data]
  -- ^ The function's arguments in order, as the probe's redeemer holds them.
  , want :: Want
  }

policy :: CurrencySymbol
policy = CurrencySymbol "\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa"

is :: Data -> Data
is value = Constr 0 [value]

runs, skip :: Data
runs = Constr 1 []
skip = Constr 2 []

{- | How the probe script reaches the kernel under test. 'opening' takes the
script context, binds what the kernel reads of the transaction, and hands on
the redeemer's fields and the kernel as a function of the arguments; 'alone' is
the kernel compiled on its own, whose size heads the cost rows.
-}
data Port = Port
  { opening :: forall s r. Term s PData -> (Term s (PBuiltinList PData) -> (Term s (PBuiltinList PData) -> Term s PData) -> Term s r) -> Term s r
  , alone :: Maybe Script
  }

-- | A kernel of the arguments alone.
ofArguments :: (forall s. Term s (PBuiltinList PData :--> PData)) -> Port
ofArguments port =
  Port
    { opening = \ctx k -> k (pconstrFields (pat 1 (pconstrFields ctx))) (port #)
    , alone = Just (compiled $ plam $ \arguments -> port # (pasList # arguments))
    }

-- | A kernel that takes the fields of the probe's transaction, then the arguments.
ofTransaction :: (forall s. Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PData) -> Port
ofTransaction port =
  Port
    { opening = \ctx k -> pnonEmpty (pconstrFields ctx) $ \info afterInfo -> k (pconstrFields (pat 0 afterInfo)) (port (pconstrFields info))
    , alone = Nothing
    }

{- | The cases of one kernel probe. @title@ labels the probe group; @port@ takes
the arguments and returns the result as @Data@.
-}
probe :: Ledger -> Text -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [ProbeCase] -> TestTree
probe ledger title port cases = probeWith ledger title (ofArguments port) [(c, id) | c <- cases]

{- | 'probe' for any 'Port', each case with a change to the probe's
transaction. Cost rows are printed for the cases named @cost: ...@, or for
every returning case when none is marked.
-}
probeWith :: Ledger -> Text -> Port -> [(ProbeCase, Tx -> Tx)] -> TestTree
probeWith ledger title (Port opening alone) cases =
  testGroup
    (Text.unpack title <> ", probed")
    [ differential ledger title wrapped (concatMap verdicts cases)
    , testCaseInfo "cost of the call alone" cost
    ]
  where
    wrapped = compiled $ plam $ \ctx ->
      opening ctx $ \fields portOn ->
        pnonEmpty fields $ \expected arguments ->
          pconstr expected $ \mode fs ->
            pcaseInt
              mode
              [ pcheck (portOn arguments #== pat 0 fs)
              , pevaluated (portOn arguments) (pconstant ())
              , pconstant ()
              ]

    context expected (c, change) =
      let tx = change emptyTx
       in mintingContext
            tx
              { mint = (policy, TokenName "t", 1) : tx.mint
              , redeemers = (Minting policy, Constr 0 (expected : c.args)) : tx.redeemers
              }
            policy

    verdicts cc@(c, _) = case c.want of
      Returns value -> [verdict c.name (is value) Accept]
      Succeeds -> [verdict c.name runs Accept]
      Fails -> [verdict c.name runs Reject, verdict (c.name <> ": the arguments are read") skip Accept]
      where
        verdict label expected outcome =
          Case {name = label, params = [], scriptContext = context expected cc, expect = outcome}

    cost = do
      let returning = [cc | cc@(c, _) <- cases, returns c.want]
          marked = [cc | cc@(c, _) <- returning, "cost: " `isPrefixOf` c.name]
      rows <- mapM costOf (if null marked then returning else marked)
      pure . unlines $
        [printf "port alone: %d bytes" (SBS.length (serialiseScript script)) | Just script <- [alone]]
          <> ["case, CPU Plutarch, memory Plutarch"]
          <> rows
    returns = \case
      Fails -> False
      _ -> True
    costOf cc@(c, _) = do
      let spent expected = evaluated wrapped [toData (context expected cc)]
          (ranResult, ExBudget ranCpu ranMem) = spent runs
          (skippedResult, ExBudget skippedCpu skippedMem) = spent skip
      assertBool (c.name <> ": a Runs or Skip evaluation fails") (accepted ranResult && accepted skippedResult)
      pure $
        printf
          "%-44s %12d %10d"
          c.name
          (units ranCpu - units skippedCpu)
          (units ranMem - units skippedMem)
    accepted = \case
      Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
      _ -> False
