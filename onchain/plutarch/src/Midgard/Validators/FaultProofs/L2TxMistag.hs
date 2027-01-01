{- | The first step of the l2-tx-mistag fault proof: port of
@onchain/aiken/validators/fraud-proofs/l2-tx-mistag/step-01.ak@. Its last
step is 'Midgard.Validators.FaultProofs.Finalizers.l2TxMistagStep02'.

The step binds a normal leaf of the disputed block's @transactions_root@
('nativeTxStep') and forwards the validity code its committed compact
embeds: @State { bad_tx_id, committed_validity_code }@ of step 2.
-}
module Midgard.Validators.FaultProofs.L2TxMistag (l2TxMistagStep01) where

import Midgard.Env (Env)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxStep)
import Midgard.FaultProof.Step (Move (..))
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Data (pconstr, pisEmpty, pnonEmpty, (#&&), (#/=))
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proofs/l2_tx_mistag/step_01.main@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@.
-}
l2TxMistagStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
l2TxMistagStep01 env = plam $ \step02 threadPolicy hub ctx ->
  nativeTxStep env threadPolicy hub [] (transition (pasByteStr # step02)) ctx

{- | The spent thread has no state yet (`expect None` reads the constructor
index only); the leaf's code is not 0 (the codec
allows 0 and 1); the thread moves to step 2 with exactly @State { bad_tx_id,
committed_validity_code }@, compared by parts as Aiken compares it as @Data@.
-}
transition :: Term s PByteString -> NativeTxMove s -> Term s PBool
transition step02 m =
  pconstr m.move.thread.state (\tag _ -> tag #== 1)
    #&& pmatch m.view.validityCode (\case
      PJust code ->
        plet code $ \code ->
          code #/= 0
            #&& m.move.nextHash #== step02
            #&& pconstr m.move.nextState (\tag fields ->
              tag #== 0
                #&& pnonEmpty fields (\txIdData afterTxId ->
                  pnonEmpty afterTxId (\codeData more ->
                    pisEmpty more
                      #&& pasByteStr # txIdData #== m.txId
                      #&& pasInt # codeData #== code)))
      PNothing -> pconstant False)
