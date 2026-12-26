{-# LANGUAGE DuplicateRecordFields #-}

{- | The two steps of the @double_withdraw@ fault proof (catalogue row
@DOUBLE-WITHDRAW@): a block's counted @withdrawals_root@ commits two distinct
payable (@WithdrawalIsValid@) withdrawal leaves draining the same L2 UTxO.
Ports of @onchain/aiken/validators/fraud-proofs/double-withdraw/step-0{1,2}.ak@
with @onchain/aiken/lib/midgard/fraud-proofs/double-withdraw/step-0{1,2}.ak@.

1. 'doubleWithdrawStep01' authenticates the challenged block header from the
   state-queue node named by the thread token's 28-byte suffix, verifies a
   counted-root membership opening under 'withdrawalsRootDomain', requires
   @WithdrawalIsValid@, and writes @State { challenged_header_hash,
   first_withdrawal_id, first_l2_outref }@.
2. 'doubleWithdrawStep02' re-authenticates the challenged header against both
   the thread token and @state.challenged_header_hash@, verifies a second
   counted-root withdrawal membership opening, requires distinct withdrawal
   identities, the same drained @l2_outref@, and @WithdrawalIsValid@, and
   finalizes the thread into a fraud-proof token.
-}
module Midgard.FaultProof.DoubleWithdraw (
  doubleWithdrawStep01,
  doubleWithdrawStep02,
) where

import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep)
import Midgard.FaultProof.StructuredDataCarriage (presolve)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (pindexFrom0, pinput, txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pguard, pinvert, pisEmpty, pnonEmpty, (#&&))
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Midgard.Lib.TransitionTrace (pverifyRootMembershipWithBytesOf, withdrawalsRootDomain)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

{- | Step 1. Parameters, in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.

@Continue(Args { input_index, output_index, hub_ref_input_index,
state_queue_node_ref_input_index, committed_withdrawal })@ over @None@.
-}
doubleWithdrawStep01 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
doubleWithdrawStep01 = plam $ \next threadPolicy hub ->
  classicStep threadPolicy [txReferenceInputs] $ \args continue ->
    pats [0, 1, 2, 3, 4] (pconstrFields args) $ \case
      [inputIndex, outputIndex, hubIndex, nodeIndex, membership] ->
        continue (pasInt # inputIndex) (pasInt # outputIndex) $ \move ->
          move.thread.state #== pconstant (Constr 1 [])
            #&& plet (pasList # move.field txReferenceInputs)
              ( \refs ->
                  pchallengedHeader
                    move.thread.name
                    (pasByteStr # hub)
                    (pasInt # hubIndex)
                    (pasInt # nodeIndex)
                    refs
                    ( \header headerHash ->
                        plet (presolveMembership membership refs) $ \mem ->
                          pwithdrawalLeaf mem $ \keyData valueData l2OutrefData validityData ->
                            pverifyCommittedWithdrawal header mem keyData valueData
                              #&& validityData #== pconstant (Constr 0 [])
                              #&& move.nextHash #== pasByteStr # next
                              #&& move.nextState #== pconstrOf 0 [pforgetData (pdata headerHash), keyData, l2OutrefData]
                    )
              )
      _ -> perror

{- | Step 2, the finalizer. Parameters, in blueprint order:
@fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@computation_thread_token_policy_id@, @hub_oracle@.

@Continue(Args { input_index, output_index, fraud_proof_mint_redeemer_index,
hub_ref_input_index, state_queue_node_ref_input_index, committed_withdrawal })@
over @Some(State { challenged_header_hash, first_withdrawal_id,
first_l2_outref })@.
-}
doubleWithdrawStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
doubleWithdrawStep02 = plam $ \proofPolicy proofAddress threadPolicy hub ->
  finalStep Final {proofPolicy, proofAddress, threadPolicy} [txReferenceInputs] $ \finish ->
    pats [0, 1, 2, 3, 4] finish.arguments $ \case
      [outputIndex, proofIndex, hubIndex, nodeIndex, membership] ->
        finish.closes (pasInt # outputIndex) (pasInt # proofIndex)
          #&& pconstr
            finish.thread.state
            ( \optTag optFields ->
                pcaseInt
                  optTag
                  [ pats [0, 1, 2] (pconstrFields (pat 0 optFields)) $ \case
                      [challengedHeaderHash, firstWithdrawalId, firstL2Outref] ->
                        plet (pasList # finish.field txReferenceInputs) $ \refs ->
                          pchallengedHeader
                            finish.thread.name
                            (pasByteStr # hub)
                            (pasInt # hubIndex)
                            (pasInt # nodeIndex)
                            refs
                            $ \header headerHash ->
                              pasByteStr # challengedHeaderHash #== headerHash
                                #&& plet (presolveMembership membership refs)
                                  ( \mem ->
                                      pwithdrawalLeaf
                                        mem
                                        ( \keyData valueData l2OutrefData validityData ->
                                            pverifyCommittedWithdrawal header mem keyData valueData
                                              #&& pinvert (keyData #== firstWithdrawalId)
                                              #&& l2OutrefData #== firstL2Outref
                                              #&& validityData #== pconstant (Constr 0 [])
                                        )
                                  )
                      _ -> perror
                  ]
            )
      _ -> perror

-- Helpers ---------------------------------------------------------------------

{- | Resolves either a raw 7-field @RootMembershipProof@ (@Constr 0 [...]@)
directly or a @StructuredDataCarriage@ (@Constr 0 [payload]@ inline or
@Constr 1 [tree]@ structured) against @txReferenceInputs@.
-}
presolveMembership :: Term s PData -> Term s (PBuiltinList PData) -> Term s PData
presolveMembership d refs =
  pconstr d $ \tag fields ->
    pif
      (tag #== 0 #&& pnonEmpty fields (\_ rest -> pinvert (pisEmpty rest)))
      d
      (presolve # d # refs)

{- | @verify_challenged_header_v1@: checks the thread token name is a 4-byte
category id plus 28-byte header hash, authenticates the hub oracle and
state-queue block node, and verifies the node's key matches the thread token's
28-byte suffix.
-}
pchallengedHeader ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  (Term s (PBuiltinList PData) -> Term s PByteString -> Term s PBool) ->
  Term s PBool
pchallengedHeader threadName hub hubIndex nodeIndex refs k =
  pguard (plengthBS # threadName #== 32) $
    plet (phubStateQueue hub refs hubIndex) $ \stateQueue ->
      pinput (pindexFrom0 nodeIndex refs) $ \_ node ->
        pnodeInfo stateQueue (pconstant "MBLC") 4 node $ \_ _ blockName payload _ _ ->
          plet (pnodeKey 4 blockName) $ \headerHash ->
            headerHash #== pnodeKey 4 threadName
              #&& k (pconstrFields (pat 0 (pconstrFields payload))) headerHash

{- | Extracts @(key, value, value.body.l2_outref, value.validity)@ from a
@RootMembershipProof<WithdrawalId, WithdrawalInfo>@.
-}
pwithdrawalLeaf ::
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool) ->
  Term s PBool
pwithdrawalLeaf membership k =
  pats [4, 5] (pconstrFields membership) $ \case
    [keyData, valueData] ->
      pats [0, 2] (pconstrFields valueData) $ \case
        [bodyData, validityData] ->
          k keyData valueData (pat 0 (pconstrFields bodyData)) validityData
        _ -> perror
    _ -> perror

{- | @verify_committed_withdrawal_membership_v1@ against @header.withdrawals_root@
(field 2) and @header.withdrawal_count@ (field 9).
-}
pverifyCommittedWithdrawal :: Term s (PBuiltinList PData) -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pverifyCommittedWithdrawal header membership keyData valueData =
  pats [2, 9] header $ \case
    [withdrawalsRoot, withdrawalCount] ->
      pverifyRootMembershipWithBytesOf withdrawalsRootDomain
        # membership
        # (pasByteStr # withdrawalsRoot)
        # (pasInt # withdrawalCount)
        # (pserialiseData # keyData)
        # (pserialiseData # valueData)
    _ -> perror
