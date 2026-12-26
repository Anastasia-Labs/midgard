module Midgard.Scripts (MidgardScripts (..), MidgardRefScripts (..), readPlutarchScripts) where

import Cardano.Api qualified as C
import Convex.PlutusLedger.V1 (transScriptHash)
import PlutusLedgerApi.Data.V3 (BuiltinData)
import PlutusLedgerApi.V1 (scriptHashAddress)
import PlutusTx.Builtins qualified as PlutusTx
import Ply

import Midgard.Constants (hubOracleMintingPolicyId, lostDefenseReceiptPolicyId)
import Midgard.ScriptUtils (mintingPolicyId, policyIdBytes, validatorHash)
import Midgard.Types.ActiveOperators qualified as ActiveOperators
import Midgard.Types.RegisteredOperators qualified as RegisteredOperators
import Midgard.Types.RetiredOperators qualified as RetiredOperators
import Midgard.Types.Scheduler qualified as Scheduler

data MidgardScripts = MidgardScripts
  { registeredOperatorsValidator ::
      TypedScript
        PlutusV3
        '[ AsDatum BuiltinData
         , AsRedeemer BuiltinData
         ]
  , registeredOperatorsPolicy ::
      TypedScript
        PlutusV3
        '[ AsRedeemer RegisteredOperators.MintRedeemer
         ]
  , activeOperatorsValidator ::
      TypedScript
        PlutusV3
        '[ AsDatum ActiveOperators.Datum
         , AsRedeemer ActiveOperators.SpendRedeemer
         ]
  , activeOperatorsPolicy ::
      TypedScript
        PlutusV3
        '[ AsRedeemer ActiveOperators.MintRedeemer
         ]
  , retiredOperatorsValidator ::
      TypedScript
        PlutusV3
        '[ AsDatum BuiltinData
         , AsRedeemer BuiltinData
         ]
  , retiredOperatorsPolicy ::
      TypedScript
        PlutusV3
        '[ AsRedeemer RetiredOperators.MintRedeemer
         ]
  , schedulerPolicy ::
      TypedScript
        PlutusV3
        '[ AsRedeemer Scheduler.MintRedeemer
         ]
  , schedulerValidator ::
      TypedScript
        PlutusV3
        '[ AsDatum Scheduler.Datum
         , AsRedeemer Scheduler.SpendRedeemer
         ]
  }

-- | Structure to track the published reference scripts.
data MidgardRefScripts = MidgardRefScripts
  { registeredOperatorsPolicyRef :: C.TxIn
  , activeOperatorsPolicyRef :: C.TxIn
  , retiredOperatorsPolicyRef :: C.TxIn
  }
  deriving stock (Show)

readPlutarchScripts :: IO MidgardScripts
readPlutarchScripts = do
  bp <- readBlueprint "../onchain/plutarch/plutus.json"
  registeredOperatorsValidator' <- getTypedScript bp "operator_directory/registered_operators.spend.spend"
  registeredOperatorsPolicy' <- getTypedScript bp "operator_directory/registered_operators.mint.mint"
  activeOperatorsValidator' <- getTypedScript bp "operator_directory/active_operators.spend.spend"
  activeOperatorsPolicy' <- getTypedScript bp "operator_directory/active_operators.mint.mint"
  retiredOperatorsValidator' <- getTypedScript bp "operator_directory/retired_operators.spend.spend"
  retiredOperatorsPolicy' <- getTypedScript bp "operator_directory/retired_operators.mint.mint"
  schedulerPolicy' <- getTypedScript bp "scheduler.mint.mint"
  schedulerValidator' <- getTypedScript bp "scheduler.spend.spend"
  let retiredOperatorsPolicy =
        retiredOperatorsPolicy'
          #! PlutusTx.toBuiltin (policyIdBytes hubOracleMintingPolicyId)
          #! PlutusTx.toBuiltin (policyIdBytes lostDefenseReceiptPolicyId)
  let registeredOperatorsPolicy =
        registeredOperatorsPolicy'
          #! PlutusTx.toBuiltin (policyIdBytes $ mintingPolicyId retiredOperatorsPolicy)
          #! PlutusTx.toBuiltin (policyIdBytes hubOracleMintingPolicyId)
  let activeOperatorsPolicy =
        activeOperatorsPolicy'
          #! PlutusTx.toBuiltin (policyIdBytes hubOracleMintingPolicyId)
          #! PlutusTx.toBuiltin (policyIdBytes $ mintingPolicyId registeredOperatorsPolicy)
          #! PlutusTx.toBuiltin (policyIdBytes $ mintingPolicyId retiredOperatorsPolicy)
          #! PlutusTx.toBuiltin (policyIdBytes lostDefenseReceiptPolicyId)
  let registeredOperatorsValidator =
        registeredOperatorsValidator'
          #$! PlutusTx.toBuiltin
          . policyIdBytes
          $ mintingPolicyId registeredOperatorsPolicy
  let activeOperatorsValidator =
        activeOperatorsValidator'
          #! ( PlutusTx.toBuiltin
                 . policyIdBytes
                 $ mintingPolicyId activeOperatorsPolicy
             )
          #! PlutusTx.toBuiltin (policyIdBytes hubOracleMintingPolicyId)
  let retiredOperatorsValidator =
        retiredOperatorsValidator'
          #$! PlutusTx.toBuiltin
          . policyIdBytes
          $ mintingPolicyId retiredOperatorsPolicy
  let schedulerPolicy =
        schedulerPolicy'
          #$! PlutusTx.toBuiltin (policyIdBytes hubOracleMintingPolicyId)
  let schedulerValidator =
        schedulerValidator'
          #! PlutusTx.toBuiltin (policyIdBytes $ mintingPolicyId registeredOperatorsPolicy)
          #! scriptHashAddress (transScriptHash $ validatorHash activeOperatorsValidator)
          #! PlutusTx.toBuiltin (policyIdBytes $ mintingPolicyId activeOperatorsPolicy)
          #! PlutusTx.toBuiltin (policyIdBytes $ mintingPolicyId schedulerPolicy)
          #! PlutusTx.toBuiltin (policyIdBytes hubOracleMintingPolicyId)
  pure
    MidgardScripts
      { registeredOperatorsValidator
      , registeredOperatorsPolicy
      , activeOperatorsValidator
      , activeOperatorsPolicy
      , retiredOperatorsValidator
      , retiredOperatorsPolicy
      , schedulerPolicy
      , schedulerValidator
      }
