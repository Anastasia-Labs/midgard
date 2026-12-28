{- | Port of the @mint@ validator of
@onchain/aiken/validators/operator-directory/retired-operators.ak@, with
@lib/midgard/operator-directory.ak@ and
@lib/midgard/operator-directory/retired-operators.ak@. The spend validator is
'Midgard.Validators.OperatorDirectory.RegisteredOperators.operatorDirectorySpend'.

The retired operators are a linked list ascending by operator key: the root
holds the NFT @MIDGARD_RETIRED_OPERATORS@ and the data @B ""@; each node holds
@MRET ++ operator@ and @NodeData { bond_unlock_time }@ (@Constr 0 [I t]@).

Spent and referenced datums (list elements, the hub oracle, a lost-defense
receipt) and other scripts' redeemers are read by position (PORT-STATE, D1). A
new node's data is written exactly: the bond recovery reads it by position,
and the state-queue removal yields read this list's elements so too.
-}
module Midgard.Validators.OperatorDirectory.RetiredOperators (retiredOperatorsMint) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (pindexFrom0, pmintPurpose, pscriptContext, psignedBy)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcheck, pconstr, pconstrFields, pdropStatic, pguard, pnonEmpty, punpair, pwrapsInt, (#&&))
import Midgard.Lib.Hub (phubFieldsShared)
import Midgard.Lib.Interval (pentirelyAfter)
import Midgard.Lib.LinkedList (Order (..), pdeinitByHub, pinsert, premove)
import Midgard.Lib.OperatorDirectory (directoryPrefixLength, pbadState, peconomics, pinitArm, plostDefense, retiredPrefix, retiredRoot)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Mint ------------------------------------------------------------------------

{- | @retired_operators.mint@. Every purpose but minting fails.

Parameters, in blueprint order: @hub_oracle_script_hash@,
@lost_defense_receipt_policy_id@, @protocol_params_policy_id@.
-}
retiredOperatorsMint :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
retiredOperatorsMint env = plam $ \hubD receiptD protocolParamsD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ plet (pasByteStr # pat 0 purposeFields) $ \ownPolicy ->
          pconstr redeemer $ \arm fields ->
            -- One removal, shared by the two removing arms.
            plet (plam $ premoving env (pasByteStr # hubD) (pasByteStr # receiptD) (pasByteStr # protocolParamsD) ownPolicy tx fields) $ \removing ->
              pcaseInt
                arm
                [ pinitArm (pasByteStr # hubD) ownPolicy retiredRoot tx fields
                , pdeinitByHub (pasByteStr # hubD) ownPolicy retiredRoot tx
                , pretire env (pasByteStr # hubD) ownPolicy tx fields
                , removing # 0 -- RecoverOperatorBond
                , removing # 1 -- SlashOperator
                ]
      ]

{- | @RetireOperator { new_retired_operator_key, bond_unlock_time,
hub_oracle_ref_input_index, retired_operator_anchor_element_output_index,
retired_operator_inserted_node_output_index, active_operators_redeemer_index
}@: the active set's @RetireOperator@ removes this operator, whose node is
inserted in ascending order with the bond (less the inactivity penalty when
the active policy penalises) and the given unlock time.

The active-operators policy reads @new_retired_operator_key@ and
@bond_unlock_time@ (fields 0 and 1) of this redeemer by position, with the
meaning they have here.
-}
pretire :: Env -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pretire env hub ownPolicy tx fields =
  pats [0, 1, 2, 4, 9] tx $ \case
    [inputsD, refsD, outputsD, mintD, redeemersD] ->
      pats [0, 1, 2, 3, 4, 5] fields $ \case
        [keyD, unlockD, hubIndexD, anchorOutD, insertedOutD, activeIndexD] ->
          plet (pasByteStr # keyD) $ \key ->
            -- 1-2. `get_redeemer_at(Mint(hub.active_operators))`, then
            -- `expect active_operators.RetireOperator { active_operator_key,
            -- penalize_for_inactivity, .. }`: constructor 3, fields 0 and 5,
            -- read by position. The active policy runs (its redeemer exists:
            -- L10, L17) and reads the rest.
            punpair (pindexFrom0 (pasInt # activeIndexD) (pasMap # redeemersD)) $ \purpose activeRedeemer ->
              pconstr activeRedeemer $ \activeArm activeFields ->
                pguard (activeArm #== 3 #&& pmintPurpose (pasByteStr # pat 1 (phubFieldsShared # hub # (pasList # refsD) # (pasInt # hubIndexD))) purpose) $
                  pats [0, 5] activeFields $ \case
                    [activeKeyD, penalize] ->
                      pguard (pasByteStr # activeKeyD #== key) $
                        plet (pasList # outputsD) $ \outputs ->
                          -- `list.at` refuses a negative index.
                          pinsert
                            Ascending
                            ownPolicy
                            retiredRoot
                            retiredPrefix
                            directoryPrefixLength
                            (pindexFrom0 (pasInt # anchorOutD) outputs)
                            (pindexFrom0 (pasInt # insertedOutD) outputs)
                            (pasList # inputsD)
                            (pasMap # mintD)
                            $ \_ change newLovelace newKey newPayload _ ->
                              pcheck
                                ( 0 #<= change
                                    -- `transferred_operator_bond_tranche_is_exact_v1`.
                                    -- The flag is a Bool read by its
                                    -- constructor, as the active policy reads
                                    -- it; any other constructor fails.
                                    #&& newLovelace
                                    #== pconstr
                                      penalize
                                      (\flag _ -> pcaseInt flag [pconstant env.requiredBond, pconstant (env.requiredBond - env.inactivitySlashingPenalty)])
                                    #&& newKey #== key
                                    -- 3. Written exactly: read by position by
                                    -- the bond recovery.
                                    #&& pwrapsInt # (pasInt # unlockD) # newPayload
                                )
                    _ -> perror
        _ -> perror
    _ -> perror

{- | The two removing arms, by a removal index: @RecoverOperatorBond {
retired_operator_key, retired_operator_anchor_element_input_outref,
retired_operator_anchor_element_output_index }@ (0) and @SlashOperator {
slashing_arguments: { slashed_operator, hub_oracle_ref_input_index,
slashed_operator_anchor_element_input_outref,
slashed_operator_anchor_element_output_index, slashing_reason } }@ (1). One
removal serves both: the operator's retired node is removed after the anchor,
whose lovelace is kept. Each arm's own checks follow; all are conjunctions, so
their order decides no verdict.

The state-queue removal yield reads @slashed_operator@ and the reason's
constructor by position, as here.
-}
premoving ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PUnit
premoving env hub receiptPolicy protocolParams ownPolicy tx fields removing =
  pats [0, 1, 2, 3, 4, 7, 8, 9] tx $ \case
    [inputsD, refsD, outputsD, feeD, mintD, rangeD, signatoriesD, redeemersD] ->
      -- From field 0 of the redeemer, or field 1 of the slashing arguments
      -- (the hub index), the anchor reference and index come second and
      -- third.
      pnonEmpty (pcaseInt removing [fields, pdropStatic 1 (pconstrFields (pat 0 fields))]) $ \first afterFirst ->
        pnonEmpty afterFirst $ \anchorRef afterAnchor ->
          pnonEmpty afterAnchor $ \anchorOutD afterAnchorOut ->
            -- The conversions are repeated where used: a binding costs the
            -- arms that read them once more than it saves.
            let inputs = pasList # inputsD
                outputs = pasList # outputsD
                mint = pasMap # mintD
             in -- `list.at` refuses a negative index.
                premove ownPolicy retiredRoot retiredPrefix directoryPrefixLength anchorRef (pindexFrom0 (pasInt # anchorOutD) outputs) inputs mint $
                    \_ _ change removedLovelace removedKey removedPayload _ ->
                      pcheck
                        ( 0 #<= change
                            #&& pcaseInt
                              removing
                              [ -- RecoverOperatorBond: 5, 1, then 6: `expect NodeData {
                                -- bond_unlock_time } = retired_operator_node_data`,
                                -- read by position (D1).
                                plet (pasByteStr # first) $ \key ->
                                  removedKey #== key
                                    #&& psignedBy # key # (pasList # signatoriesD)
                                    #&& pentirelyAfter rangeD (pasInt # pat 0 (pconstrFields removedPayload))
                              , -- SlashOperator: 5, then the rest.
                                plet (pasByteStr # pat 0 (pconstrFields (pat 0 fields))) $ \slashed ->
                                  removedKey #== slashed
                                    #&& pslashed env hub receiptPolicy protocolParams refsD (pasInt # feeD) (pasMap # redeemersD) inputs outputs mint slashed removedLovelace first (pat 0 afterAnchorOut)
                              ]
                        )
    _ -> perror

{- | @slash_fraudulent_operator_and_get_info@ for the retired directory, after
the removal: the fee is the slash penalty of what the node holds, and the state
queue's fraud removal or a burned lost-defense receipt names the operator.
-}
pslashed ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pslashed env hub receiptPolicy protocolParams refsD fee redeemers inputs outputs mint slashed removedLovelace hubIndexD reason =
  -- 1. Read on both reasons, as the Aiken build reads it: the hub datum is an
  -- argument of `further_validations`, which is evaluated though the retired
  -- directory's ignores it.
  plet (phubFieldsShared # hub # (pasList # refsD) # (pasInt # hubIndexD)) $ \hubFields ->
    -- 6.
    peconomics env removedLovelace fee
      -- 8.
      #&& pconstr
        reason
        ( \reasonTag reasonFields ->
            plet (pasInt # pat 0 reasonFields) $ \index ->
              pcaseInt
                reasonTag
                [ pbadState 1 (pasByteStr # pat 4 hubFields) redeemers index slashed
                , plostDefense env receiptPolicy protocolParams (pasList # refsD) inputs outputs mint index slashed
                ]
        )
