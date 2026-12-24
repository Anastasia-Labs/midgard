{- | 'Testing.Probe.probe' for a function that also reads reference inputs.

A probe redeemer cannot carry a @List<Input>@ (Aiken refuses the opaque
@Value@ in it), so these probes read @self.reference_inputs@: each case lists
the reference inputs of its probe transaction, and the port is given them after
the arguments. 'Returns', 'Succeeds' and 'Fails' mean what they mean for
'Testing.Probe.probe'.
-}
module Kernels.ProbeInputs (
  RefCase (..),
  probeWithInputs,
) where

import Data.Text (Text)
import Midgard.Lib.Data (pat, pconstrFields)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data, TxInInfo)
import Test.Tasty (TestTree)
import Testing.Differential (Ledger)
import Testing.Probe (Port (..), ProbeCase (ProbeCase), Want, probeWith)
import Testing.Tx (Tx (..))

data RefCase = RefCase
  { name :: String
  , args :: [Data]
  , refs :: [TxInInfo]
  -- ^ in ledger order, which the indices of the arguments count
  , want :: Want
  }

-- | The cases of one probe; @port@ takes the arguments, then the reference inputs.
probeWithInputs :: Ledger -> Text -> (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData)) -> [RefCase] -> TestTree
probeWithInputs ledger title port cases =
  probeWith
    ledger
    title
    Port
      { opening = \ctx k ->
          plet (pconstrFields ctx) $ \parts ->
            plet (pasList # pat 1 (pconstrFields (pat 0 parts))) $ \references ->
              k (pconstrFields (pat 1 parts)) (\arguments -> port # arguments # references)
      , alone = Just (compiled $ plam $ \arguments references -> port # (pasList # arguments) # (pasList # references))
      }
    [(ProbeCase c.name c.args c.want, \tx -> tx {referenceInputs = c.refs}) | c <- cases]
