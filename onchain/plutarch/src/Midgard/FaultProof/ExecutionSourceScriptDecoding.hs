{- | Terminal validator for @execution_source_script_decoding@ (P014):
ports @onchain/aiken/validators/fraud-proofs/execution-source-script-decoding/terminal.ak@
and @onchain/aiken/lib/midgard/fraud-proofs/execution-source-script-decoding/terminal.ak@.

A leaf convicts exactly when it force-rejects its transaction with one of the
three execution native-script decoding arms (@35 ExecutionNativeScriptMalformed@,
@36 ExecutionNativeScriptNodeLimit@, @37 ExecutionNativeScriptDepthLimit@).
-}
module Midgard.FaultProof.ExecutionSourceScriptDecoding (
  executionSourceScriptDecodingTerminal,
) where

import Midgard.FaultProof.Step (finalizer)
import Midgard.FaultProof.Substrate.Proof (pterminalContradictionV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Data (pat, pconstr, pconstrFields, pguard, (#||))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @execution_source_script_decoding/terminal@. Parameters, in blueprint order:
@fraud_policy@, @fraud_address@, @thread_policy@.
-}
executionSourceScriptDecodingTerminal :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
executionSourceScriptDecodingTerminal = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) $
      plet (pat 0 (pconstrFields (pat 0 optFields))) $ \subject ->
        pconstr (pat 5 (pconstrFields subject)) $ \rOptTag rOptFields ->
          pif
            (rOptTag #== 0)
            ( pconstr (pat 0 rOptFields) $ \reasonTag _ ->
                pif
                  (reasonTag #== 35 #|| reasonTag #== 36 #|| reasonTag #== 37)
                  (pterminalContradictionV1 # subject # pconstant False)
                  (pconstant False)
            )
            (pconstant False)
