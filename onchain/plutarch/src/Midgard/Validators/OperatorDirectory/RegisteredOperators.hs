{- | Port of the @spend@ and @mint@ validators of
@onchain/aiken/validators/operator-directory/registered-operators.ak@, with
@lib/midgard/operator-directory.ak@ and
@lib/midgard/operator-directory/registered-operators.ak@. 'operatorDirectorySpend'
is also the retired-operators spend: the two Aiken scripts are the same code.

The registered operators are a linked list descending by node key: the root
holds the NFT @MIDGARD_REGISTERED_OPERATORS@ and the data @B ""@; each node
holds @MREG ++ key@, the key being the big-endian activation time, and
@NodeData { operator }@ (@Constr 0 [B operator]@).

A spent or referenced datum (elements of the three directories, the hub
oracle) and another script's redeemer are read by position (PORT-STATE, D1).
An element output the transaction creates is checked to the shape Aiken's
casts and comparisons fix: an @Element@ of two fields whose data has one field,
its link exactly @Some(bytes)@ or @None@, a new node's data exactly @NodeData@.
The scheduler reads the registered list's last element and the activation time
in a node's key, the duplicate slash reads a node's operator, and this policy
reads its own spent elements, all by position.
-}
module Midgard.Validators.OperatorDirectory.RegisteredOperators (
  operatorDirectorySpend,
  registeredOperatorsMint,
) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (phasPolicy, pindexFrom0, pinput, pmintPurpose, pscriptContext, psignedBy)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcheck, pconstr, pconstrFields, pguard, pinvert, pnonEmpty, punpair, pwrapsBytes, (#&&), (#||))
import Midgard.Lib.Hub (phubFieldsShared)
import Midgard.Lib.Interval (pbound, pentirelyAfter)
import Midgard.Lib.LinkedList (Order (..), pdeinitByHub, pinsert, pisNoLink, pnodeInfo, pnodeKey, pnotMember, premove)
import Midgard.Lib.OperatorDirectory (activePrefix, activeRoot, directoryPrefixLength, pbounty, pinitArm, registeredPrefix, registeredRoot, retiredPrefix, retiredRoot)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pintegerToByteString, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Spend -----------------------------------------------------------------------

{- | @registered_operators.spend@ and @retired_operators.spend@
(@spend_for_adding_or_removing_an_element@): some token of the list policy is
minted or burned, so the list's mint policy runs and checks the change. L7:
the mint field has no empty policy map, so the policy's presence is
@!dict.is_empty(tokens)@ (docs/ledger-invariants.md). The datum and the
redeemer are not read. Every purpose but spending fails.

Parameter: the list's mint policy.
-}
operatorDirectorySpend :: Term s (PData :--> PData :--> PUnit)
operatorDirectorySpend = plam $ \policyD ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt purpose [perror, pcheck (phasPolicy # (pasByteStr # policyD) # (pasMap # pat 4 tx))]

-- Mint ------------------------------------------------------------------------

{- | @registered_operators.mint@. Every purpose but minting fails.

Parameters, in blueprint order: @retired_operators_mint_script_hash@,
@hub_oracle_script_hash@.
-}
registeredOperatorsMint :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
registeredOperatorsMint env = plam $ \retiredD hubD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ plet (pasByteStr # pat 0 purposeFields) $ \ownPolicy ->
          pconstr redeemer $ \arm fields ->
            -- One removal, shared by the three removing arms.
            plet (plam $ premoving env (pasByteStr # hubD) (pasByteStr # retiredD) ownPolicy tx fields) $ \removing ->
              pcaseInt
                arm
                [ pinitArm (pasByteStr # hubD) ownPolicy registeredRoot tx fields
                , pdeinitByHub (pasByteStr # hubD) ownPolicy registeredRoot tx
                , pregister env (pasByteStr # hubD) (pasByteStr # retiredD) ownPolicy tx fields
                , removing # 0 -- ActivateOperator
                , removing # 1 -- DeregisterOperator
                , removing # 2 -- SlashDuplicateOperator
                ]
      ]

{- | @RegisterOperator { registering_operator, root_output_index,
registered_node_output_index, hub_oracle_ref_input_index,
active_operators_element_ref_input_index,
retired_operators_element_ref_input_index }@: the operator signs, is admitted,
is in neither the active nor the retired set, and its node is inserted in
descending order with the bond, keyed by its activation time.
-}
pregister :: Env -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pregister env hub retired ownPolicy tx fields =
  pats [0, 1, 2, 4, 7, 8] tx $ \case
    [inputsD, refsD, outputsD, mintD, rangeD, signatoriesD] ->
      pats [0, 1, 2, 3, 4, 5] fields $ \case
        [operatorD, rootOutD, nodeOutD, hubIndexD, activeIndexD, retiredIndexD] ->
          plet (pasByteStr # operatorD) $ \operator ->
            plet (pasList # refsD) $ \refs ->
              plet (pasList # outputsD) $ \outputs ->
                padmitted env operator $
                  pguard
                    ( -- 1.
                      psignedBy # operator # (pasList # signatoriesD)
                        -- 2-3. The active set's policy is hub field 1.
                        #&& pnotMember directoryPrefixLength # (pasByteStr # pat 1 (phubFieldsShared # hub # refs # (pasInt # hubIndexD))) # activeRoot # activePrefix # operator # refs # (pasInt # activeIndexD)
                        -- 10.
                        #&& pnotMember directoryPrefixLength # retired # retiredRoot # retiredPrefix # operator # refs # (pasInt # retiredIndexD)
                    )
                    -- 4-5. `list.at` refuses a negative index.
                    $ pinsert
                      Descending
                      ownPolicy
                      registeredRoot
                      registeredPrefix
                      directoryPrefixLength
                      (pindexFrom0 (pasInt # rootOutD) outputs)
                      (pindexFrom0 (pasInt # nodeOutD) outputs)
                      (pasList # inputsD)
                      (pasMap # mintD)
                    $ \_ change newLovelace newKey newPayload _ ->
                      pcheck
                        ( -- 6.
                          0 #<= change
                            -- 7.
                            #&& newLovelace #== pconstant env.requiredBond
                            -- 8-9. The scheduler reads the activation time
                            -- back from this key.
                            #&& newKey #== pintegerToByteString # pmostSignificantFirst # 0 # (pconstant env.registrationDuration + pinclusiveUpper rangeD)
                            -- 11. Written exactly: the duplicate slash reads it
                            -- by position.
                            #&& pwrapsBytes # operator # newPayload
                        )
        _ -> perror
    _ -> perror

{- | The three removing arms, by a removal index: @ActivateOperator@ (0),
@DeregisterOperator@ (1) and @SlashDuplicateOperator@ (2). Each names the
operator, the anchor reference and the anchor output index in its fields 0
to 2, so one removal serves the three (@remove_operator_and_get_node_info@):
the operator's registered node is removed after the anchor, whose lovelace is
kept. Each arm's own checks follow; all are conjunctions, so their order
decides no verdict.
-}
premoving ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PUnit
premoving env hub retired ownPolicy tx fields removing =
  pats [0, 1, 2, 3, 4, 7, 8, 9] tx $ \case
    [inputsD, refsD, outputsD, feeD, mintD, rangeD, signatoriesD, redeemersD] ->
      pnonEmpty fields $ \operatorD afterOperator ->
        pnonEmpty afterOperator $ \anchorRef afterAnchor ->
          pnonEmpty afterAnchor $ \anchorOutD rest ->
            plet (pasByteStr # operatorD) $ \operator ->
              -- The conversions are repeated where used: a binding costs the
              -- arms that read them once more than it saves.
              let outputs = pasList # outputsD
                  mint = pasMap # mintD
               in -- 1. `list.at` refuses a negative index.
                  premove ownPolicy registeredRoot registeredPrefix directoryPrefixLength anchorRef (pindexFrom0 (pasInt # anchorOutD) outputs) (pasList # inputsD) mint $
                    \_ _ change _ removedKey removedPayload removedLink ->
                      pcheck
                        ( -- 3.
                          0 #<= change
                            -- 4. `expect NodeData { operator } = removed_node_data`,
                            -- read by position (D1).
                            #&& poperatorOf removedPayload #== operator
                            #&& pcaseInt
                              removing
                              [ pactivated hub retired (pasList # refsD) rangeD (pasMap # redeemersD) operator removedKey removedLink rest
                              , -- DeregisterOperator: 1.
                                psignedBy # operator # (pasList # signatoriesD)
                              , pduplicate env hub retired ownPolicy (pasList # refsD) (pasInt # feeD) (pasList # signatoriesD) outputs mint operator rest
                              ]
                        )
    _ -> perror

{- | @ActivateOperator { activating_operator, anchor_element_input_outref,
anchor_element_output_index, hub_oracle_ref_input_index,
retired_operators_element_ref_input_index, active_operators_redeemer_index }@,
after the removal: the active set's @ActivateOperator@ inserts this operator,
who has not retired, and the removed node's activation time has passed, or, as
the earliest node, the active set was empty.

The active-operators policy reads @activating_operator@ (field 0) of this
redeemer by position, with the meaning it has here.
-}
pactivated ::
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pactivated hub retired refsT rangeD redeemers operator removedKey removedLink rest =
  pats [0, 1, 2] rest $ \case
    [hubIndexD, retiredIndexD, activeIndexD] -> plet refsT $ \refs ->
      -- 1-2. `get_redeemer_at(Mint(hub.active_operators))`, then
      -- `expect active_operators.ActivateOperator { new_active_operator_key,
      -- active_operators_set_was_empty, .. }`: constructor 2, fields 0 and 4,
      -- read by position. The active policy runs (its redeemer exists: L10,
      -- L17) and reads the rest.
      punpair (pindexFrom0 (pasInt # activeIndexD) redeemers) $ \purpose activeRedeemer ->
        pconstr activeRedeemer $ \activeArm activeFields ->
          activeArm #== 2
            #&& pmintPurpose (pasByteStr # pat 1 (phubFieldsShared # hub # refs # (pasInt # hubIndexD))) purpose
            #&& pats
              [0, 4]
              activeFields
              ( \case
                  [newKeyD, wasEmpty] ->
                    pasByteStr # newKeyD #== operator
                      -- 3.
                      #&& pnotMember directoryPrefixLength # retired # retiredRoot # retiredPrefix # operator # refs # (pasInt # retiredIndexD)
                      -- 5. The flag is read by its constructor, True being 1,
                      -- as the active policy writes and reads it.
                      #&& ( pentirelyAfter rangeD (pbyteStringToInteger # pmostSignificantFirst # removedKey)
                              #|| (pisNoLink removedLink #&& pconstr wasEmpty (\flag _ -> flag #== 1))
                          )
                  _ -> perror
              )
    _ -> perror

{- | @SlashDuplicateOperator { duplicate_operator, anchor_element_input_outref,
anchor_element_output_index, duplicate_node_ref_input_index,
duplicate_operator_status, bounty_claimant }@, after the removal: the fee is
the penalty, the claimant signs and is paid exactly the reward, the retired
policy neither mints nor burns, and a referenced element of the registered,
active or retired set holds the same operator.
-}
pduplicate ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pduplicate env hub retired ownPolicy refsT fee signatories outputs mint duplicate rest =
  pats [0, 1, 2] rest $ \case
    [proofIndexD, status, claimantD] -> plet refsT $ \refs ->
      plet (pasByteStr # claimantD) $ \claimant ->
        -- 1. L13: the fee is a lovelace integer.
        fee #== pconstant env.slashingPenalty
          -- 1a.
          #&& psignedBy # claimant # signatories
          -- 1b. `bounty_address_v1`: the claimant's key, unstaked.
          #&& pbounty env # 0 # claimant # outputs
          -- 1c. `other_directory_is_untouched_v1`.
          #&& pinvert (phasPolicy # retired # mint)
          -- 3. `list.at` refuses a negative index.
          #&& pinput
            (pindexFrom0 (pasInt # proofIndexD) refs)
            ( \_ proof ->
                pconstr status $ \statusTag statusFields ->
                  pcaseInt
                    statusTag
                    [ -- DuplicateIsRegistered: `expect NodeData { operator } =
                      -- node_data`, read by position (D1). A root fails: its
                      -- data is `B ""` (written by `Init`, kept by every
                      -- insertion and removal), which the cast refuses.
                      pnodeInfo ownPolicy registeredPrefix directoryPrefixLength proof (\_ _ _ payload _ _ -> poperatorOf payload #== duplicate)
                    , -- DuplicateIsActive { hub_oracle_ref_input_index }: the
                      -- active set's policy is hub field 1.
                      pnodeIs # (pasByteStr # pat 1 (phubFieldsShared # hub # refs # (pasInt # pat 0 statusFields))) # activePrefix # proof # duplicate
                    , -- DuplicateIsRetired
                      pnodeIs # retired # retiredPrefix # proof # duplicate
                    ]
            )
    _ -> perror

-- | The @operator@ of a @NodeData@ read by position.
poperatorOf :: Term s PData -> Term s PByteString
poperatorOf payload = pasByteStr # pat 0 (pconstrFields payload)

{- | @get_element_info@ of a directory element followed by @expect Some(key) =
m_key@ and @key == operator@: the element is an authentic node of the policy
whose key is the operator. A root fails.
-}
pnodeIs :: Term s (PByteString :--> PByteString :--> PData :--> PByteString :--> PBool)
pnodeIs = phoistAcyclic $ plam $ \policy prefix element operator ->
  pnodeInfo policy prefix directoryPrefixLength element (\_ _ name _ _ _ -> pnodeKey directoryPrefixLength name #== operator)

{- | @allow_list.admits(env.operator_allow_list, key)@, built from the profile:
no check for @None@, membership for @Some(keys)@.
-}
padmitted :: Env -> Term s PByteString -> Term s a -> Term s a
padmitted env key rest = case env.operatorAllowList of
  Nothing -> rest
  Just keys -> pguard (foldr (\k more -> key #== pconstant k #|| more) (pconstant False) keys) rest

-- Validity range ------------------------------------------------------------------

{- | @utils.get_inclusive_upper_bound_of_interval@: the upper bound is finite,
moved one inward when exclusive; a finite lower bound, moved one inward when
exclusive, is below it; a lower bound at positive infinity fails.
-}
pinclusiveUpper :: Term s PData -> Term s PInteger
pinclusiveUpper range =
  pnonEmpty (pconstrFields range) $ \lowerBound afterLower ->
    pbound (pat 0 afterLower) $ \upperTag upperFields upperInclusive ->
      pguard (upperTag #== 1) $
        plet (pasInt # pat 0 upperFields - pif upperInclusive 0 1) $ \upper ->
          pbound lowerBound $ \lowerTag lowerFields lowerInclusive ->
            pcaseInt
              lowerTag
              [ upper
              , pguard (pasInt # pat 0 lowerFields + pif lowerInclusive 0 1 #< upper) upper
              ]
