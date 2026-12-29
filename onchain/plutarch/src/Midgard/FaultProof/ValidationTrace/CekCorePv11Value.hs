{- | Validation-trace CEK core staged PV11 @Value@ loop validators (Wave 5 #3,
2 focused validators / 4 handlers, each well under Cardano's 15,872 B cap):

* @fraud_proofs/validation_trace/cek_core_staged_pv11_value_coin_loop.main@
  ('vtCekCoreStagedPv11ValueCoinLoop', slot 15): single-Value builtins (@94@
  @insertCoin@, @95@ @lookupCoin@, @100@ @scaleValue@);
* @fraud_proofs/validation_trace/cek_core_staged_pv11_value_map_loop.main@
  ('vtCekCoreStagedPv11ValueMapLoop', slot 17): two-Value and @Data@-map
  builtins (@96@ @unionValue@, @97@ @valueContains@, @99@ @unValueData@).

Both support arm 31 (group 5, progress 3, success) and arm 36 (group 7,
progress 1, failure) over arbitrarily large @SemanticConstantValue@s and
preserve D2 same-name sibling-thread uniqueness via
'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'.
-}
module Midgard.FaultProof.ValidationTrace.CekCorePv11Value (
  vtCekCoreStagedPv11ValueCoinLoop,
  vtCekCoreStagedPv11ValueMapLoop,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (spendDualModeLoop)
import Midgard.Lib.Cek.Staged.Pv11Value (
  padvancePv11ValueCoin,
  padvancePv11ValueMap,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

mkPv11ValueLoop ::
  ( forall s'.
    Term
      s'
      ( PBool
          :--> PData
          :--> PData
          :--> PData
          :--> PData
          :--> PMaybe (PPair PInteger PData)
          :--> PInteger
          :--> PMaybe PData
      )
  ) ->
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
-- Bind the large advancer outside the spend context. Inlining it under
-- the loop increases the encoded size of references to hoisted terms.
mkPv11ValueLoop advancer env =
  plam
    ( \step -> spendDualModeLoop env $ \isSuccess bound inner witness hop from end ->
        step # isSuccess # bound # inner # witness # hop # from # end
    )
    # advancer

{- | @fraud_proofs/validation_trace/cek_core_staged_pv11_value_coin_loop.main@
(2 script parameters: @settle_script_hash@, @computation_thread_policy_id@;
tags @94, 95, 100@, slot 15).
-}
vtCekCoreStagedPv11ValueCoinLoop :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedPv11ValueCoinLoop = mkPv11ValueLoop padvancePv11ValueCoin

{- | @fraud_proofs/validation_trace/cek_core_staged_pv11_value_map_loop.main@
(2 script parameters: @settle_script_hash@, @computation_thread_policy_id@;
tags @96, 97, 99@, slot 17).
-}
vtCekCoreStagedPv11ValueMapLoop :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedPv11ValueMapLoop = mkPv11ValueLoop padvancePv11ValueMap
