{- | The terminal step of the direct purpose families: a port of
@onchain/aiken/validators/fraud-proofs/direct-script-derivation/claim-terminal.ak@.
It closes the thread into a fraud proof when the final state the claim steps
wrote convicts the committed leaf
("Midgard.FaultProof.DirectScriptDerivation.ClaimAdjudicate").

Parameters, in blueprint order: @fraud_policy@, @fraud_address@,
@thread_policy@.
-}
module Midgard.Validators.FaultProofs.DirectScriptDerivation.ClaimTerminal (
  claimTerminal,
) where

import Midgard.FaultProof.DirectScriptDerivation.ClaimAdjudicate (pconvicts)
import Midgard.FaultProof.Step (finalizer)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Data (pat, pcaseInt, pconstr)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proofs/direct_script_derivation/claim_terminal.main@:
@finalize@, then @expect Some(state) = input_state@ and @convicts_v1(state)@.
-}
claimTerminal :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
claimTerminal = finalizer $ \thread ->
  pconstr thread.state $ \option fields -> pcaseInt option [pconvicts (pat 0 fields)]
