{- | Port of the @spend@ and @mint@ validators of
@onchain/aiken/validators/operator-directory/active-operators.ak@, with
@onchain/aiken/lib/midgard/operator-directory.ak@ and
@lib/midgard/operator-directory/active-operators.ak@.

The active operators are a linked list ascending by operator key: the root
holds the NFT @MIDGARD_ACTIVE_OPERATORS@ and the data @B ""@; each node holds
@MACT ++ operator@ and @NodeData { inactivity_strikes }@ (@Constr 0 [I n]@).

A spent or referenced datum (list elements, the hub oracle, the scheduler, a
lost-defense receipt) and another script's redeemer are read by position
(PORT-STATE, D1). An element output the transaction creates is checked to be an
@Element@ of two fields whose data has one field, its link exactly
@Some(bytes)@ or @None@, and its node data exactly @NodeData@ with one integer,
as Aiken's casts and comparisons fix them: the scheduler, the state-queue
commit yield and the removal yields read these elements by position, and this
policy reads its own spent elements so.
-}
module Midgard.Validators.OperatorDirectory.ActiveOperators (activeOperatorsSpend, activeOperatorsMint) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  pcredentialEq,
  phasPolicy,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pmintPurpose,
  poutRefEq,
  poutput,
  pscriptContext,
  psignedBy,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pguard,
  pguardNot,
  pinvert,
  pnonEmpty,
  punpair,
  pwrapsInt,
  (#&&),
  (#||),
 )
import Midgard.Lib.Hub (phubFields)
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.LinkedList (
  Order (..),
  PDual (..),
  pauthenticateElement,
  pcreatedElement,
  pcreatedLinkEq,
  pdeinitByHub,
  pdualInputs,
  pelement,
  pinNamespace,
  pinsert,
  pisNoLink,
  pisOnlyMintUnderPolicy,
  plinkIs,
  pnodeKey,
 )
import Midgard.Lib.OperatorDirectory (activePrefix, activeRoot, directoryPrefixLength, pbadState, peconomics, pinitArm, plostDefense)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Names -----------------------------------------------------------------------

schedulerName :: Term s PByteString
schedulerName = pconstant "MIDGARD_SCHEDULER"

-- Spend -----------------------------------------------------------------------

{- | @active_operators.spend@. Every purpose but spending fails.

Parameters, in blueprint order: @active_operators_mint_script_hash@,
@hub_oracle_script_hash@.
-}
activeOperatorsSpend :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
activeOperatorsSpend env = plam $ \listPolicyD hubD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , plet (pasByteStr # listPolicyD) $ \listPolicy ->
          pconstr redeemer $ \arm fields ->
            pcaseInt
              arm
              [ -- ListStateTransition: some token of the list policy is minted
                -- or burned, so the mint policy checks the list change. L7: the
                -- mint field has no empty policy map, so the policy's presence
                -- is `!dict.is_empty(tokens)` (docs/ledger-invariants.md).
                pcheck (phasPolicy # listPolicy # (pasMap # pat 4 tx))
              , pstrike env listPolicy (pasByteStr # hubD) (pat 0 purposeFields) tx fields
              ]
      ]

{- | @StrikeForInactivity { active_node_input_index, active_node_output_index,
operator, active_node_link, scheduler_input_index, scheduler_redeemer_index,
hub_oracle_ref_input_index }@: the scheduler skips this node's operator, and
the node continues with one more strike, at most @max_inactivity_strikes@.

The scheduler reads this redeemer by position (fields 2, 3 and 4) and relies
on the checks here: the operator is the node's key and the link is the node's
link.
-}
pstrike :: Env -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pstrike env listPolicy hub ownRef tx fields =
  pats [0, 1, 2, 4, 9] tx $ \case
    [inputsD, refsD, outputsD, mintD, redeemersD] ->
      pats [0, 1, 2, 3, 4, 5, 6] fields $ \case
        [nodeInD, nodeOutD, operatorD, linkD, schedulerInD, schedulerRedeemerD, hubIndexD] ->
          plet (pasList # inputsD) $ \inputs ->
            plet (pasInt # nodeInD) $ \nodeIndex ->
              -- 1-2. The scheduler input pays to the hub's `scheduler_addr`
              --      (field 13) credential, and its spend redeemer's approach
              --      (field 2) skips the operator at this node's input index:
              --      `GoToNextDueToSkippedOperator` or
              --      `RewindDueToSkippedOperator`, field 1 of both, as the
              --      scheduler port reads it.
              pspentAt
                (pat 0 (pconstrFields (pat 13 (phubFields hub (pasList # refsD) (pasInt # hubIndexD)))))
                inputs
                (pasMap # redeemersD)
                (pasInt # schedulerInD)
                (pasInt # schedulerRedeemerD)
                $ \_ schedulerRedeemer ->
                  pguard
                    ( pconstr (pat 2 (pconstrFields schedulerRedeemer)) $ \approach approachFields ->
                        (approach #== 2 #|| approach #== 3) #&& pasInt # pat 1 approachFields #== nodeIndex
                    )
                    -- 3. `spend_for_updating_elements_data`: no token of the
                    --    list policy is minted or burned (L7, as above), and the
                    --    indexed input is this one; `list.at` refuses a negative
                    --    index.
                    $ pguardNot (phasPolicy # listPolicy # (pasMap # mintD))
                    $ pinput (pindexFrom0 nodeIndex inputs)
                    $ \ref spent ->
                      pguard (poutRefEq # ref # ownRef) $
                        pauthenticateElement listPolicy spent $ \address lovelace name datum _ ->
                          pauthenticateElement listPolicy (pindexFrom0 (pasInt # nodeOutD) (pasList # outputsD)) $ \continuedAddress continuedLovelace continuedName continuedDatum _ ->
                            pelement datum $ \tag payload link ->
                              pcreatedElement continuedDatum $ \_ continuedTag continuedPayload continuedLink ->
                                -- 7. `expect NodeData { inactivity_strikes } = input_data`,
                                --    read by position (D1).
                                plet (pasInt # pat 0 (pconstrFields payload) + 1) $ \strikes ->
                                  pcheck
                                    ( -- Both addresses are built by the ledger;
                                      -- one `equalsData` costs less than parts.
                                      address #== continuedAddress
                                        #&& name #== continuedName
                                        #&& pcreatedLinkEq # continuedLink # link
                                        -- A node, kept a node. 5: its key is the
                                        -- operator (`Some(operator) == m_key`), so
                                        -- its name is the prefix and the operator.
                                        #&& tag #== 1
                                        #&& continuedTag #== 1
                                        #&& name #== activePrefix <> pasByteStr # operatorD
                                        -- 4.
                                        #&& 0 #<= continuedLovelace - lovelace
                                        -- 6. The redeemer's link is the node's.
                                        #&& plinkEq # linkD # link
                                        -- 7. Written exactly: read by position
                                        --    by the scheduler and the yields.
                                        #&& pwrapsInt # strikes # continuedPayload
                                        -- 8.
                                        #&& strikes #<= pconstant env.maxInactivityStrikes
                                    )
        _ -> perror
    _ -> perror

-- Mint ------------------------------------------------------------------------

{- | @active_operators.mint@. Every purpose but minting fails.

Parameters, in blueprint order: @hub_oracle_script_hash@,
@registered_operators_policy_id@, @retired_operators_policy_id@,
@lost_defense_receipt_policy_id@, @protocol_params_policy_id@.
-}
activeOperatorsMint :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
activeOperatorsMint env = plam $ \hubD registeredD retiredD receiptD protocolParamsD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ plet (pasByteStr # pat 0 purposeFields) $ \ownPolicy ->
          pconstr redeemer $ \arm fields ->
            pcaseInt
              arm
              [ pinitArm (pasByteStr # hubD) ownPolicy activeRoot tx fields
              , pdeinitByHub (pasByteStr # hubD) ownPolicy activeRoot tx
              , pactivate env (pasByteStr # registeredD) ownPolicy tx fields
              , pretire env (pasByteStr # hubD) (pasByteStr # retiredD) ownPolicy tx fields
              , pslash env (pasByteStr # hubD) (pasByteStr # registeredD) (pasByteStr # retiredD) (pasByteStr # receiptD) (pasByteStr # protocolParamsD) ownPolicy tx fields
              ]
      ]

{- | @ActivateOperator { new_active_operator_key,
active_operator_anchor_element_output_index,
active_operator_inserted_node_output_index,
registered_operators_redeemer_index, active_operators_set_was_empty }@: the
registered list's @ActivateOperator@ moves this operator, whose node is
inserted with the full bond and no strikes; the flag says whether the set was
empty.
-}
pactivate :: Env -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pactivate env registered ownPolicy tx fields =
  pats [0, 2, 4, 9] tx $ \case
    [inputsD, outputsD, mintD, redeemersD] ->
      pats [0, 1, 2, 3, 4] fields $ \case
        [keyD, anchorOutD, insertedOutD, registeredIndexD, wasEmpty] ->
          plet (pasByteStr # keyD) $ \key ->
            -- `get_redeemer_at(Mint(registered))`, then
            -- `expect registered_operators.ActivateOperator { activating_operator, .. }`:
            -- constructor 3, field 0, read by position. The registered policy
            -- runs (its redeemer exists: L10, L17) and reads the rest.
            pguard
              ( punpair (pindexFrom0 (pasInt # registeredIndexD) (pasMap # redeemersD)) $ \purpose registeredRedeemer ->
                  pmintPurpose registered purpose
                    #&& pconstr registeredRedeemer (\tag rFields -> tag #== 3 #&& pasByteStr # pat 0 rFields #== key)
              )
              $ plet (pasList # outputsD)
              $ \outputs ->
                pinsert
                  AscendingShared
                  ownPolicy
                  activeRoot
                  activePrefix
                  directoryPrefixLength
                  -- `list.at` refuses a negative index.
                  (pindexFrom0 (pasInt # anchorOutD) outputs)
                  (pindexFrom0 (pasInt # insertedOutD) outputs)
                  (pasList # inputsD)
                  (pasMap # mintD)
                  $ \anchorTag change newLovelace newKey newPayload newLink ->
                    pcheck
                      ( 0 #<= change
                          -- `transferred_operator_bond_tranche_is_exact_v1`, no penalty.
                          #&& newLovelace #== pconstant env.requiredBond
                          #&& newKey #== key
                          -- Written exactly: read by position by the scheduler
                          -- and the yields, and struck from here.
                          #&& pwrapsInt # 0 # newPayload
                          -- The flag, which the registered policy reads, is
                          -- exactly the Bool of a root anchor and no link.
                          #&& pconstr wasEmpty (\flag _ -> pif (anchorTag #== 0 #&& pisNoLink newLink) (flag #== 1) (flag #== 0))
                      )
        _ -> perror
    _ -> perror

{- | @RetireOperator { active_operator_key, hub_oracle_ref_input_index,
active_operator_anchor_element_input_outref,
active_operator_anchor_element_output_index, retired_operators_redeemer_index,
penalize_for_inactivity, operator_removal_scheduler_sync }@: the operator's
node is removed and the retired list's @RetireOperator@ inserts it with the
bond unlock time computed from the short validity range; the scheduler follows
or is shown to be elsewhere; the operator signs, or with enough strikes anyone
retires it and the fee is the inactivity penalty.

The retired policy reads @active_operator_key@ and the penalty flag by
position; the flag is read here exactly as a Bool (other constructors fail).
-}
pretire :: Env -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pretire env hub retired ownPolicy tx fields =
  pats [0, 1, 2, 3, 4, 7, 8, 9] tx $ \case
    [inputsD, refsD, outputsD, feeD, mintD, rangeD, signatoriesD, redeemersD] ->
      pats [0, 1, 2, 3, 4, 5, 6] fields $ \case
        [keyD, hubIndexD, anchorRef, anchorOutD, retiredIndexD, penalize, sync] ->
          plet (pasByteStr # keyD) $ \key ->
            plet (pasMap # redeemersD) $ \redeemers ->
              -- 1. `get_inclusive_bounds_of_a_short_validity_range`.
              pclosedBounds env.maxValidityRangeLength rangeD $ \_ upper ->
                -- 2. `expect retired_operators.RetireOperator { new_retired_operator_key,
                --    bond_unlock_time, .. }` at `Mint(retired)`: constructor 2,
                --    fields 0 and 1, read by position; the retired policy runs
                --    (L10, L17) and reads the rest.
                pguard
                  ( punpair (pindexFrom0 (pasInt # retiredIndexD) redeemers) $ \purpose retiredRedeemer ->
                      pmintPurpose retired purpose
                        #&& pconstr
                          retiredRedeemer
                          ( \tag rFields ->
                              tag #== 2
                                #&& pnonEmpty
                                  rFields
                                  ( \retiredKey afterKey ->
                                      pasByteStr # retiredKey #== key
                                        #&& pasInt # pat 0 afterKey #== upper + pconstant (env.blockMaturityDurationV1 + env.maxValidityRangeLength)
                                  )
                          )
                  )
                  $ plet (pasList # inputsD)
                  $ \inputs ->
                    plet (pasList # refsD) $ \refs ->
                      -- 3.
                      plet (phubFields hub refs (pasInt # hubIndexD)) $ \hubFields ->
                        -- 4-5. `list.at` refuses a negative index.
                        premove # ownPolicy # anchorRef # pindexFrom0 (pasInt # anchorOutD) (pasList # outputsD) # inputs # (pasMap # mintD) #$ plam $
                          \anchorTag anchorName change _ removedKey removedPayload removedLink ->
                            pcheck
                              ( 0 #<= change
                                  #&& removedKey #== key
                                  #&& psync # hubFields # inputs # refs # redeemers # key # anchorTag # anchorName # removedLink # sync
                                  -- `expect NodeData { inactivity_strikes } = removed_data`,
                                  -- read by position (D1).
                                  #&& plet
                                    (pasInt # pat 0 (pconstrFields removedPayload))
                                    ( \strikes ->
                                        pconstr penalize $ \flag _ ->
                                          pcaseInt
                                            flag
                                            [ strikes #< pconstant env.maxInactivityStrikes
                                                #&& psignedBy # key # (pasList # signatoriesD)
                                            , pconstant env.maxInactivityStrikes #<= strikes
                                                -- L13: the fee is a lovelace integer.
                                                #&& pasInt # feeD #== pconstant env.inactivitySlashingPenalty
                                            ]
                                    )
                              )
        _ -> perror
    _ -> perror

{- | @SlashOperator { slashing_arguments: { slashed_operator,
hub_oracle_ref_input_index, slashed_operator_anchor_element_input_outref,
slashed_operator_anchor_element_output_index, slashing_reason },
operator_removal_scheduler_sync }@: no other directory mints or burns, the
operator's node is removed, the fee is the slash penalty of what it holds, the
scheduler follows or is elsewhere, and the state queue's fraud removal or a
burned lost-defense receipt names the operator.

The state-queue removal yield reads @slashed_operator@ and the reason's
constructor by position, as here.
-}
pslash ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pslash env hub registered retired receiptPolicy protocolParams ownPolicy tx fields =
  pats [0, 1, 2, 3, 4, 9] tx $ \case
    [inputsD, refsD, outputsD, feeD, mintD, redeemersD] ->
      plet (pasMap # mintD) $ \mint ->
        -- 0. `other_directory_is_untouched_v1` for both other directories.
        pguard (puntouched # registered # retired # mint) $
          pnonEmpty fields $ \arguments afterArguments ->
            pats [0, 1, 2, 3, 4] (pconstrFields arguments) $ \case
              [slashedD, hubIndexD, anchorRef, anchorOutD, reason] ->
                plet (pasByteStr # slashedD) $ \slashed ->
                  plet (pasList # inputsD) $ \inputs ->
                    plet (pasList # refsD) $ \refs ->
                      plet (pasList # outputsD) $ \outputs ->
                        plet (pasMap # redeemersD) $ \redeemers ->
                          -- 1.
                          plet (phubFields hub refs (pasInt # hubIndexD)) $ \hubFields ->
                            -- 2-3. `list.at` refuses a negative index.
                            premove # ownPolicy # anchorRef # pindexFrom0 (pasInt # anchorOutD) outputs # inputs # mint #$ plam $
                              \anchorTag anchorName change removedLovelace removedKey _ removedLink ->
                                pcheck
                                  ( -- 4.
                                    0 #<= change
                                      -- 5.
                                      #&& removedKey #== slashed
                                      -- 6. L13: the fee is a lovelace integer.
                                      #&& peconomics env removedLovelace (pasInt # feeD)
                                      -- 7.
                                      #&& psync # hubFields # inputs # refs # redeemers # slashed # anchorTag # anchorName # removedLink # pat 0 afterArguments
                                      -- 8.
                                      #&& pconstr
                                        reason
                                        ( \reasonTag reasonFields ->
                                            plet (pasInt # pat 0 reasonFields) $ \index ->
                                              pcaseInt
                                                reasonTag
                                                [ pbadState 0 (pasByteStr # pat 4 hubFields) redeemers index slashed
                                                , plostDefense env receiptPolicy protocolParams refs inputs outputs mint index slashed
                                                ]
                                        )
                                  )
              _ -> perror
    _ -> perror

-- | No policy of the mint field is either of the two.
puntouched :: Term s (PByteString :--> PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
puntouched = phoistAcyclic $ pfix $ \self -> plam $ \a b mint ->
  pcaseList mint (pconstant True) $ \entry rest ->
    punpair entry $ \policy _ ->
      plet (pasByteStr # policy) $ \policy' ->
        pinvert (policy' #== a #|| policy' #== b) #&& self # a # b # rest

-- Scheduler sync --------------------------------------------------------------

{- | @validate_scheduler_syncs_with_operator_removal@ for the removed operator,
whose anchor's constructor index and NFT name and whose node link are given.

@ShowOperatorIsInactive { scheduler_ref_input_index }@: the reference input at
the index holds Ada and exactly the scheduler token (hub field 3), and its
datum is @NoActiveOperators@ or another operator's @ActiveOperator@.

@ShowSchedulerIsAdvancing { scheduler_input_index, scheduler_redeemer_index,
removing_operators_anchor_element_key, removing_operator_is_the_last_member }@:
the anchor key is the removed node's anchor's, the input at the index pays to
the hub's @scheduler_addr@ (field 13) credential with the operator's
@ActiveOperator@ datum, its spend redeemer's approach (field 2) is
@GoToNextDueToOperatorRemoval@ or @RewindDueToOperatorRemoval@, and the flag is
exactly the Bool of the removed node having no link.

The scheduler reads the anchor key and the flag of this redeemer by position:
the option's constructor and key, the Bool's constructor. Its datum and
redeemer are read by position here as the scheduler port reads them.
-}
psync ::
  Term
    s
    ( PBuiltinList PData
        :--> PBuiltinList PData
        :--> PBuiltinList PData
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PData
        :--> PData
        :--> PBool
    )
psync = phoistAcyclic $ plam $ \hubFields inputs refs redeemers subject anchorTag anchorName removedLink sync ->
  pconstr sync $ \tag fields ->
    pcaseInt
      tag
      [ pinput (pindexFrom0 (pasInt # pat 0 fields) refs) $ \_ scheduler ->
          poutput scheduler $ \_ value datum _ ->
            -- L3: the Ada entry is first.
            pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # (pasByteStr # pat 3 hubFields) # schedulerName # rest)
              #&& pconstr
                (pinlineDatum datum)
                (\datumTag datumFields -> pcaseInt datumTag [pconstant True, pinvert (pasByteStr # pat 0 datumFields #== subject)])
      , pats [0, 1, 2, 3] fields $ \case
          [inputIndex, redeemerIndex, anchor, isLast] ->
            panchorIs anchorTag anchorName anchor
              #&& pspentAt
                (pat 0 (pconstrFields (pat 13 hubFields)))
                inputs
                redeemers
                (pasInt # inputIndex)
                (pasInt # redeemerIndex)
                ( \datum redeemer ->
                    pconstr (pinlineDatum datum) (\datumTag datumFields -> datumTag #== 1 #&& pasByteStr # pat 0 datumFields #== subject)
                      #&& pconstr (pat 2 (pconstrFields redeemer)) (\approach _ -> approach #== 4 #|| approach #== 5)
                      -- None (1) is True (1), Some (0) is False (0).
                      #&& pconstr isLast (\flag _ -> flag #== pconstr removedLink (\linkTag _ -> linkTag))
                )
          _ -> perror
      ]

{- | Whether an option read from a redeemer is the removed node's anchor key:
@None@ for a root anchor (constructor index 0), @Some(key)@ for a node anchor.
Read by constructor and key.
-}
panchorIs :: Term s PInteger -> Term s PByteString -> Term s PData -> Term s PBool
panchorIs anchorTag anchorName option =
  pconstr option $ \tag fields ->
    pcaseInt
      anchorTag
      [ tag #== 1
      , tag #== 0 #&& pasByteStr # pat 0 fields #== pnodeKey directoryPrefixLength anchorName
      ]

-- Context readers ---------------------------------------------------------------

{- | @utils.get_spending_redeemer_data_at@: the input at the index (never a
negative one) pays to the given payment credential (by its parts: the ledger
builds one, the hub oracle holds the other), and the redeemer at the index
(never a negative one) is the one spending it. Passes its datum field and the
redeemer on.
-}
pspentAt ::
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PData -> Term s PData -> Term s b) ->
  Term s b
pspentAt credential inputs redeemers inputIndex redeemerIndex k =
  pinput (pindexFrom0 inputIndex inputs) $ \ref output ->
    poutput output $ \address _ datum _ ->
      pguard (pcredentialEq # pat 0 (pconstrFields address) # credential) $
        punpair (pindexFrom0 redeemerIndex redeemers) $ \purpose redeemer ->
          -- `== Spend(ref)` by its parts; the ledger builds the purpose.
          pguard (pconstr purpose (\tag fields -> tag #== 1 #&& poutRefEq # pat 0 fields # ref)) $
            k datum redeemer

{- | @a == b@ for a link read from a redeemer and the link of a spent element,
by constructor and key. The spent link was written exactly by this policy.
-}
plinkEq :: Term s (PData :--> PData :--> PBool)
plinkEq = phoistAcyclic $ plam $ \a b ->
  pconstr a $ \tagA fieldsA ->
    pconstr b $ \tagB fieldsB ->
      tagA #== tagB #&& pcaseInt tagA [pasByteStr # pat 0 fieldsA #== pasByteStr # pat 0 fieldsB, pconstant True]

-- Linked list -----------------------------------------------------------------
--
-- The removal is `Midgard.Lib.LinkedList.premove` run with this list's names,
-- kept here as one hoisted function because two arms call it, with a function
-- for its continuation.

{- | @remove@: the two authentic list inputs ('pdualInputs') are the anchor,
named by its output reference, and the removed node; the continued anchor
keeps its address, NFT and data and links to the removed node's successor; the
removed node is a @Node@ in the namespace whose NFT is the only asset the
policy burns, once; the anchor linked to it; a root anchor's NFT is the root
key and a node anchor's is in the namespace. The continuation gets the
anchor's constructor index and NFT name, its lovelace change, and the removed
node's lovelace, key, payload and link. Both spent datums are read by
position.
-}
premove ::
  Term
    s
    ( PByteString
        :--> PData
        :--> PData
        :--> PBuiltinList PData
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> (PInteger :--> PByteString :--> PInteger :--> PInteger :--> PByteString :--> PData :--> PData :--> PUnit)
        :--> PUnit
    )
premove = phoistAcyclic $ plam $ \policy anchorRef continuedAnchor inputs mint k ->
  pmatch (pdualInputs # policy # anchorRef # inputs) $ \case
    PDTwo _ anchorAddress anchorLovelace anchorName anchorDatum removedLovelace removedName removedDatum ->
      pauthenticateElement policy continuedAnchor $ \continuedAddress continuedLovelace continuedName continuedDatum _ ->
        pcreatedElement continuedDatum $ \continuedData continuedTag _ continuedLink ->
          pnonEmpty (pconstrFields anchorDatum) $ \anchorData afterAnchorData ->
            pnonEmpty (pconstrFields removedDatum) $ \removedData afterRemovedData ->
              pconstr removedData $ \removedTag removedPayloadFields ->
                plet (pnodeKey directoryPrefixLength removedName) $ \removedKey ->
                  plet (pat 0 afterRemovedData) $ \removedLink ->
                    pguard
                      ( pinNamespace activePrefix directoryPrefixLength removedName
                          #&& continuedAddress #== anchorAddress
                          #&& continuedName #== anchorName
                          #&& anchorData #== continuedData
                          #&& removedTag #== 1
                          #&& pisOnlyMintUnderPolicy policy removedName (-1) mint
                          #&& plinkIs # removedKey # pat 0 afterAnchorData
                          #&& pcreatedLinkEq # continuedLink # removedLink
                          #&& pcaseInt continuedTag [anchorName #== activeRoot, pinNamespace activePrefix directoryPrefixLength anchorName]
                      )
                      $ k # continuedTag # anchorName # (continuedLovelace - anchorLovelace) # removedLovelace # removedKey # pat 0 removedPayloadFields # removedLink
    _ -> perror
