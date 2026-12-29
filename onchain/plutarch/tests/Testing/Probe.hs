{- | Evaluates Plutarch library kernels standalone, either directly (for pure
argument probes via 'probe') or inside a minimal minting-script wrapper (for
transaction-reading probes via 'probeWith').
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

import Control.Exception (evaluate)
import Data.Text (Text)
import Data.Text qualified as Text
import Midgard.Lib.Data (pat, pcaseInt, pcheck, pconstr, pconstrFields, pevaluated, pnonEmpty)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script, serialiseScript)
import PlutusCore qualified as PLC
import PlutusLedgerApi.Common (MajorProtocolVersion (MajorProtocolVersion), PlutusLedgerLanguage (PlutusV3), deserialiseScript)
import PlutusLedgerApi.V3 (CurrencySymbol (CurrencySymbol), Data (B, Constr, I, List, Map), ScriptPurpose (Minting), TokenName (TokenName))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (Accept, Reject), Ledger, differential, evaluated)
import Testing.Tx (Tx (..), emptyTx, mintingContext)

data Want
  = -- | The function returns this exact value.
    Returns Data
  | -- | The call succeeds without failing.
    Succeeds
  | -- | The call fails.
    Fails

data ProbeCase = ProbeCase
  { name :: String
  , args :: [Data]
  -- ^ The function's arguments in order.
  , want :: Want
  }

policy :: CurrencySymbol
policy = CurrencySymbol "\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa"

is :: Data -> Data
is value = Constr 0 [value]

runs :: Data
runs = Constr 1 []

{- | How a transaction-reading probe script reaches the kernel under test.
'opening' takes the script context, binds what the kernel reads of the
transaction, and hands on the redeemer's fields and the kernel as a function
of the arguments.
-}
newtype Port = Port
  { opening :: forall s r. Term s PData -> (Term s (PBuiltinList PData) -> (Term s (PBuiltinList PData) -> Term s PData) -> Term s r) -> Term s r
  }

-- | A kernel of the arguments alone.
ofArguments :: (forall s. Term s (PBuiltinList PData :--> PData)) -> Port
ofArguments port =
  Port
    { opening = \ctx k -> k (pconstrFields (pat 1 (pconstrFields ctx))) (port #)
    }

-- | A kernel that takes the fields of the probe's transaction, then the arguments.
ofTransaction :: (forall s. Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PData) -> Port
ofTransaction port =
  Port
    { opening = \ctx k -> pnonEmpty (pconstrFields ctx) $ \info afterInfo -> k (pconstrFields (pat 0 afterInfo)) (port (pconstrFields info))
    }

forceData :: Data -> ()
forceData = \case
  Constr i ds -> i `seq` foldr (\d acc -> forceData d `seq` acc) () ds
  Map ps -> foldr (\(k, v) acc -> forceData k `seq` forceData v `seq` acc) () ps
  List ds -> foldr (\d acc -> forceData d `seq` acc) () ds
  I i -> i `seq` ()
  B b -> b `seq` ()

evalAlone :: Script -> [Data] -> Maybe Data
evalAlone script arguments = case evaluated script [List arguments] of
  (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData value)), _) -> Just value
  _ -> Nothing

{- | The cases of one pure kernel probe, evaluated directly on the compiled
kernel without a minting-script @ScriptContext@ wrapper.
-}
probe :: Ledger -> Text -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [ProbeCase] -> TestTree
probe _ledger title port cases =
  testGroup
    (Text.unpack title <> ", probed")
    ( testCase "decodes as Plutus V3 at protocol version 11" decodes
        : fmap one cases
    )
  where
    alone = compiled $ plam $ \arguments -> port # (pasList # arguments)
    decodes =
      case deserialiseScript PlutusV3 (MajorProtocolVersion 11) (serialiseScript alone) of
        Left err -> assertFailure ("Plutarch script does not decode: " <> show err)
        Right _ -> pure ()
    one c = testCase c.name $ do
      evaluate (forceData (List c.args))
      case (c.want, evalAlone alone c.args) of
        (Returns expected, Just actual) ->
          assertBool ("expected " <> show expected <> ", got " <> show actual) (actual == expected)
        (Returns expected, Nothing) ->
          assertFailure ("expected " <> show expected <> ", but script failed")
        (Succeeds, Just _) -> pure ()
        (Succeeds, Nothing) -> assertFailure "expected success, but script failed"
        (Fails, Nothing) -> pure ()
        (Fails, Just actual) -> assertFailure ("expected failure, got " <> show actual)

{- | 'probe' for any transaction-reading 'Port', each case with a change to the
probe's transaction.
-}
probeWith :: Ledger -> Text -> Port -> [(ProbeCase, Tx -> Tx)] -> TestTree
probeWith ledger title (Port opening) cases =
  testGroup
    (Text.unpack title <> ", probed")
    [ differential ledger title wrapped (fmap verdict cases)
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
              ]

    context expected (c, change) =
      let tx = change emptyTx
       in mintingContext
            tx
              { mint = (policy, TokenName "t", 1) : tx.mint
              , redeemers = (Minting policy, Constr 0 (expected : c.args)) : tx.redeemers
              }
            policy

    verdict cc@(c, _) = case c.want of
      Returns value -> mkCase (is value) Accept
      Succeeds -> mkCase runs Accept
      Fails -> mkCase runs Reject
      where
        mkCase expected outcome =
          Case {name = c.name, params = [], scriptContext = context expected cc, expect = outcome}
