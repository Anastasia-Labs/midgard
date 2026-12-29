-- | Port of @validator spend(...)@ of @onchain/aiken/validators/scheduler.ak@.
module Midgard.Validators.SchedulerSpend (schedulerSpend) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisSingleToken,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  psameCredential,
  pscriptContext,
  ptokens,
  txInputs,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txValidRange,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pcheck, pconstr, pconstrFields, pdropStatic, pevaluated, pguard, pisEmpty, pnoMore, pnonEmpty, punpair, (#&&))
import Midgard.Lib.Hub (phubFields)
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.LinkedList (pisNoLink, plinkIs, pnftOf, pnodeKey)
import Midgard.Lib.OperatorDirectory (activePrefix, activeRoot, registeredPrefix, registeredRoot)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Library constants -----------------------------------------------------------

-- | @ordering.max_protection_time@ (@lib/midgard/event-history/ordering.ak@).
maxProtectionTime :: Integer
maxProtectionTime = 9_223_372_036_854_775_807

stateQueueRootName, stateQueuePrefix :: Term s PByteString
stateQueueRootName = pconstant "MIDGARD_CONFIRMED_STATE"
stateQueuePrefix = pconstant "MBLC"

-- | Every node prefix here (@MACT@, @MREG@, @MBLC@) is four bytes.
prefixLength :: Integer
prefixLength = 4

-- The validator -----------------------------------------------------------------

{- | @scheduler.spend@: advances the scheduler UTxO to the next shift, rewinds
it, appoints the first operator, or follows a strike or an operator removal.
Every purpose but spending fails.

Parameters, in blueprint order: @registered_operators_policy_id@,
@active_operators_address@, @active_operators_policy_id@,
@scheduler_policy_id@, @hub_oracle_script_hash@.
-}
schedulerSpend :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
schedulerSpend env = plam $ \registeredPolicyD activeAddress activePolicyD schedulerPolicyD hubPolicyD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pnonEmpty purposeFields $ \ownRef afterRef ->
          -- `expect Some(datum) = m_datum`: a missing datum has no field.
          plet (pat 0 (pconstrFields (pat 0 afterRef))) $ \datum ->
            pats [txInputs, txReferenceInputs, txOutputs, txValidRange, txRedeemers] tx $ \case
              [inputsD, refsD, outputsD, range, redeemersD] ->
                plet (pasList # inputsD) $ \inputs ->
                  plet (pasList # refsD) $ \refs ->
                    -- The redeemer is read by position (D1).
                    pnonEmpty (pconstrFields redeemer) $ \inIndexD afterIn ->
                      pnonEmpty afterIn $ \outIndexD afterOut ->
                        plet (pasInt # inIndexD) $ \schedulerInputIndex ->
                          -- `singular_utxo_indexer.one_to_one`: `list.at` refuses a
                          -- negative index.
                          pinput (pindexFrom0 schedulerInputIndex inputs) $ \inRef inOutput ->
                            pguard (poutRefEq # ownRef # inRef) $
                              poutput inOutput $ \inAddress inValue _ _ ->
                                poutput (plet (pasInt # outIndexD) $ \outIndex -> pindexFrom0 outIndex (pasList # outputsD)) $ \outAddress outValue outDatum outReferenceScript ->
                                  -- `authenticate_input_output_and_get_output_datum_data`.
                                  -- Both addresses are built by the ledger; one `equalsData` costs less
                                  -- than comparing their parts.
                                  pguard (pnoReferenceScript outReferenceScript #&& inAddress #== outAddress) $
                                    plet (pasByteStr # schedulerPolicyD) $ \schedulerPolicy ->
                                      pguard (pnftName # schedulerPolicy # outValue #== pnftName # schedulerPolicy # inValue) $
                                        plet (pinlineDatum outDatum) $ \outDatumData ->
                                              plet (pasByteStr # activePolicyD) $ \activePolicy ->
                                                pconstr (pat 0 afterOut) $ \approach fields ->
                                                  advance
                                                    env
                                                    (pasByteStr # registeredPolicyD)
                                                    activeAddress
                                                    activePolicy
                                                    (pasByteStr # hubPolicyD)
                                                    datum
                                                    outDatumData
                                                    schedulerInputIndex
                                                    inputs
                                                    refs
                                                    range
                                                    -- Each path reads the redeemers at most once.
                                                    (pasMap # redeemersD)
                                                    approach
                                                    fields
              _ -> perror
      ]

-- | Shared result of @endOfShift@: @(prevOp, newOp, upper)@.
data PEndOfShift (s :: S)
  = PEndOfShift (Term s PByteString) (Term s PByteString) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PEndOfShift instance PlutusType PEndOfShift

-- | Shared result of @newActive@ with closed bounds and @newStart == upper@: @(newOp, lower, upper)@.
data PShiftBounds (s :: S)
  = PShiftBounds (Term s PByteString) (Term s PInteger) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PShiftBounds instance PlutusType PShiftBounds

-- | The seven advancing approaches, by constructor index.
advance ::
  forall s.
  Env ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
advance env registeredPolicy activeAddress activePolicy hubPolicy datum outDatum schedulerInputIndex inputs refs range redeemers approach fields =
  plet (pdelay $ pclosedBounds env.maxValidityRangeLength range (\lower upper -> pcon (PPair lower upper))) $ \closedD ->
    plet (pdelay $ pactiveOperator datum (\op afterOp -> pcon (PPair op afterOp))) $ \activeInD ->
      plet (pdelay $ pnewActive outDatum (\newOp newStart -> pcon (PPair newOp newStart))) $ \newActiveD ->
        plet
          ( pdelay $
              pmatch (pforce activeInD) $ \(PPair prevOp afterPrevOp) ->
                pmatch (pforce newActiveD) $ \(PPair newOp newStart) ->
                  pmatch (pforce closedD) $ \(PPair lower upper) ->
                    pguard (pasInt # pat 0 afterPrevOp + pconstant env.shiftDuration #<= lower #&& newStart #== lower) $
                      pcon (PEndOfShift prevOp newOp upper)
          )
          $ \endOfShiftD ->
            plet
              ( pdelay $
                  pmatch (pforce newActiveD) $ \(PPair newOp newStart) ->
                    pmatch (pforce closedD) $ \(PPair lower upper) ->
                      pguard (newStart #== upper) $ pcon (PShiftBounds newOp lower upper)
              )
              $ \newActiveAtUpperD ->
                plet
                  ( plam $ \skippedIndex redeemerIndex stateQueueIndex hubIndex neglected prevOp prevStart lower ->
                      pinactivity env
                        # activeAddress
                        # hubPolicy
                        # schedulerInputIndex
                        # (pasInt # skippedIndex)
                        # (pasInt # redeemerIndex)
                        # (pasInt # stateQueueIndex)
                        # (pasInt # hubIndex)
                        # neglected
                        # prevOp
                        # prevStart
                        # lower
                        # inputs
                        # refs
                        # redeemers
                  )
                  $ \inactivity ->
                    plet
                      ( plam $ \redeemerIndex reason prevOp k ->
                          premoval # activePolicy # redeemers # (pasInt # redeemerIndex) # schedulerInputIndex # reason # prevOp # k
                      )
                      $ \removal ->
                        plet
                          ( plam $ \regIndex upper ->
                              pnoRegistered # registeredPolicy # refs # (pasInt # regIndex) # plam (\activation -> upper #< activation)
                          )
                          $ \noRegisteredBefore ->
                            pcaseInt
                              approach
                              [ -- GoToNextDueToEndOfShift { new_shifts_operator_node_ref_input_index }
                                pmatch (pforce endOfShiftD) $ \(PEndOfShift prevOp newOp _) ->
                                  pcheck (pnodeIsNext # activePolicy # refs # (pasInt # pat 0 fields) # prevOp # newOp)
                              , -- RewindDueToEndOfShift { active_operators_root_ref_input_index,
                                --   active_operators_last_node_ref_input_index,
                                --   registered_element_ref_input_index }
                                pats [0, 1, 2] fields $ \case
                                  [rootIndex, lastIndex, regIndex] ->
                                    pmatch (pforce endOfShiftD) $ \(PEndOfShift prevOp newOp upper) ->
                                      pcheck
                                        ( prootReached # activePolicy # refs # (pasInt # rootIndex) # prevOp
                                            #&& noRegisteredBefore # regIndex # upper
                                            #&& plastNode # activePolicy # refs # (pasInt # lastIndex) # newOp
                                        )
                                  _ -> perror
                              , -- GoToNextDueToSkippedOperator { new_shifts_operator_node_ref_input_index,
                                --   skipped_operator_node_input_index, active_operators_spend_redeemer_index,
                                --   state_queue_ref_input_index, hub_oracle_ref_input_index,
                                --   neglected_user_event }
                                pats [0, 1, 2, 3, 4, 5] fields $ \case
                                  [nodeIndex, skippedIndex, redeemerIndex, stateQueueIndex, hubIndex, neglected] ->
                                    pmatch (pforce activeInD) $ \(PPair prevOp afterPrevOp) ->
                                      pmatch (pforce newActiveAtUpperD) $ \(PShiftBounds newOp lower _) ->
                                        -- The strike's link is not used here, but its checks are.
                                        pevaluated (inactivity # skippedIndex # redeemerIndex # stateQueueIndex # hubIndex # neglected # prevOp # (pasInt # pat 0 afterPrevOp) # lower) $
                                          pcheck (pnodeIsNext # activePolicy # refs # (pasInt # nodeIndex) # prevOp # newOp)
                                  _ -> perror
                              , -- RewindDueToSkippedOperator { active_operators_root_ref_input_index,
                                --   skipped_operator_node_input_index, active_operators_spend_redeemer_index,
                                --   state_queue_ref_input_index, hub_oracle_ref_input_index,
                                --   m_active_operators_last_node_ref_input_index,
                                --   registered_element_ref_input_index, neglected_user_event }
                                pats [0, 1, 2, 3, 4, 5, 6, 7] fields $ \case
                                  [rootIndex, skippedIndex, redeemerIndex, stateQueueIndex, hubIndex, mLastIndex, regIndex, neglected] ->
                                    pmatch (pforce activeInD) $ \(PPair prevOp afterPrevOp) ->
                                      pmatch (pforce newActiveAtUpperD) $ \(PShiftBounds newOp lower upper) ->
                                        pguard
                                          ( prootReached # activePolicy # refs # (pasInt # rootIndex) # prevOp
                                              #&& noRegisteredBefore # regIndex # upper
                                          )
                                          -- Step 7d: the strike for inactivity is validated whatever
                                          -- the last-node option is. The Aiken build skips it when a
                                          -- last node is given, because its `let` is lazy and the
                                          -- link is read only on the None branch; the port does not
                                          -- copy that (PORT-STATE.md, "Aiken defects the port does
                                          -- not copy").
                                          $ plet (inactivity # skippedIndex # redeemerIndex # stateQueueIndex # hubIndex # neglected # prevOp # (pasInt # pat 0 afterPrevOp) # lower)
                                          $ \struckLink ->
                                            pconstr mLastIndex $ \optionTag optionFields ->
                                              pcaseInt
                                                optionTag
                                                [ -- Some(index): the struck operator is the first node;
                                                  -- its link is whatever the list holds.
                                                  pcheck (plastNode # activePolicy # refs # (pasInt # pat 0 optionFields) # newOp)
                                                , -- None: the struck operator is the only member.
                                                  pcheck (prevOp #== newOp #&& pisNoLink struckLink)
                                                ]
                                  _ -> perror
                              , -- GoToNextDueToOperatorRemoval { active_operators_mint_redeemer_index,
                                --   removal_reason }
                                pnonEmpty fields $ \redeemerIndex afterIndex ->
                                  pmatch (pforce activeInD) $ \(PPair prevOp _) ->
                                    pmatch (pforce newActiveAtUpperD) $ \(PShiftBounds newOp _ _) ->
                                      pcheck (removal # redeemerIndex # pat 0 afterIndex # prevOp # plam (\anchor _ -> plinkIs # newOp # anchor))
                              , -- RewindDueToOperatorRemoval { active_operators_mint_redeemer_index,
                                --   m_active_operators_last_node_ref_input_index, removal_reason,
                                --   registered_element_ref_input_index }
                                pats [0, 1, 2, 3] fields $ \case
                                  [redeemerIndex, mLastIndex, reason, regIndex] ->
                                    pmatch (pforce activeInD) $ \(PPair prevOp _) ->
                                      pcheck $
                                        removal # redeemerIndex # reason # prevOp
                                          # plam
                                            ( \anchor isLast ->
                                                pisNoLink anchor
                                                  -- Here the range need not be closed, so the
                                                  -- registered node is compared with the raw range.
                                                  #&& pnoRegistered # registeredPolicy # refs # (pasInt # regIndex) # (pentirelyBefore # range)
                                                  #&& pconstr
                                                    mLastIndex
                                                    ( \optionTag optionFields ->
                                                        pcaseInt
                                                          optionTag
                                                          [ -- Some(index): the removed node had a link.
                                                            pconstr isLast (\boolTag _ -> boolTag #== 0)
                                                              #&& pmatch
                                                                (pforce newActiveAtUpperD)
                                                                ( \(PShiftBounds newOp _ _) ->
                                                                    plastNode # activePolicy # refs # (pasInt # pat 0 optionFields) # newOp
                                                                )
                                                          , -- None: the set is left empty.
                                                            pconstr isLast (\boolTag _ -> boolTag #== 1)
                                                              #&& pisNoActiveOperators outDatum
                                                          ]
                                                    )
                                            )
                                  _ -> perror
                              , -- AppointFirstOperator { new_shifts_operator_node_ref_input_index,
                                --   registered_element_ref_input_index }
                                pnonEmpty fields $ \nodeIndex afterNode ->
                                  -- The spent datum is read by its constructor: NoActiveOperators.
                                  pconstr datum $ \datumTag _ ->
                                    pguard (datumTag #== 0) $
                                      pmatch (pforce newActiveAtUpperD) $ \(PShiftBounds newOp _ upper) ->
                                        pcheck
                                          ( plastNode # activePolicy # refs # (pasInt # nodeIndex) # newOp
                                              #&& noRegisteredBefore # pat 0 afterNode # upper
                                          )
                              ]

-- Scheduler datums --------------------------------------------------------------

{- | The spent datum is @ActiveOperator { operator, start_time }@, read by
position: its constructor index selects the case, the operator is decoded, and
the remaining fields (starting at @start_time@) are returned so arms that do
not read @start_time@ never unpack it.
-}
pactiveOperator :: Term s PData -> (Term s PByteString -> Term s (PBuiltinList PData) -> Term s b) -> Term s b
pactiveOperator datum k =
  pconstr datum $ \tag fields ->
    pguard (tag #== 1) $
      pnonEmpty fields $ \operator afterOperator ->
        k (pasByteStr # operator) afterOperator

{- | The scheduler datum this transaction writes is exactly
@ActiveOperator { operator: <bytes>, start_time: <int> }@. Other validators
read it by position and trust this one: the commit yield reads the constructor
and the operator, and the active-operators set reads the operator; a datum of
another shape would leave the scheduler unreadable for them and stop every
commit and every operator removal.
-}
pnewActive :: Term s PData -> (Term s PByteString -> Term s PInteger -> Term s b) -> Term s b
pnewActive datum k =
  pconstr datum $ \tag fields ->
    pnonEmpty fields $ \operator afterOperator ->
      pnonEmpty afterOperator $ \startTime afterStart ->
        pnoMore afterStart $
          pguard (tag #== 1) $
            plet (pasByteStr # operator) $ \operator' ->
              plet (pasInt # startTime) $ \startTime' -> k operator' startTime'

{- | The written datum is exactly @NoActiveOperators@ (@Constr 0 []@), for the
same readers as 'pnewActive'.
-}
pisNoActiveOperators :: Term s PData -> Term s PBool
pisNoActiveOperators datum = pconstr datum $ \tag fields -> tag #== 0 #&& pisEmpty fields

-- Comparisons -------------------------------------------------------------------

{- | @interval.is_entirely_before(validity_range, point)@ on the raw range:
its upper bound is below the point.
-}
pentirelyBefore :: Term s (PData :--> PInteger :--> PBool)
pentirelyBefore = phoistAcyclic $ plam $ \range point ->
  pnonEmpty (pconstrFields (pat 1 (pconstrFields range))) $ \extended afterExtended ->
    pconstr extended $ \tag fields ->
      pcaseInt
        tag
        [ pconstant True
        , plet (pasInt # pat 0 fields) $ \hi ->
            pconstr (pat 0 afterExtended) $ \closure _ ->
              pif (closure #== 1) (hi #< point) (hi #<= point)
        , pconstant False
        ]

-- Linked list -------------------------------------------------------------------
-- Hoisted readers shared across all call sites in this validator.

-- | The single NFT name of a value holding Ada and one token of the policy (L3).
pnftName :: Term s (PByteString :--> PData :--> PByteString)
pnftName = phoistAcyclic $ plam $ \policy value ->
  pnftOf policy value (\_ name -> name)

-- | An authenticated linked-list element's @(name, elementTag, payloadFields, link)@.
data PAuthElem (s :: S)
  = PAuthElem (Term s PByteString) (Term s PInteger) (Term s (PBuiltinList PData)) (Term s PData)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PAuthElem instance PlutusType PAuthElem

pauthElem :: Term s (PByteString :--> PData :--> PAuthElem)
pauthElem = phoistAcyclic $ plam $ \policy output ->
  poutput output $ \_ value datum _ ->
    plet (pnftName # policy # value) $ \name ->
      pnonEmpty (pconstrFields (pinlineDatum datum)) $ \elementData afterData ->
        pconstr elementData $ \tag payloadFields ->
          pcon (PAuthElem name tag payloadFields (pat 0 afterData))

{- | @get_element_info@ for a caller that accepts only a root: the root's link.
A node fails (Aiken's `None == m_key` does). The datum is read by position.
-}
prootLink :: Term s PByteString -> Term s PByteString -> Term s PData -> Term s PData
prootLink policy rootKey output =
  pmatch (pauthElem # policy # output) $ \(PAuthElem name tag _ link) ->
    pguard (tag #== 0 #&& name #== rootKey) link

-- Active and registered operator elements ---------------------------------------

-- | The resolved output of the reference input at an index (`list.at`).
prefAt :: Term s (PBuiltinList PData :--> PInteger :--> PData)
prefAt = phoistAcyclic $ plam $ \refs index -> pinput (pindexFrom0 index refs) $ \_ output -> output

{- | The link of the active operator's node at the index. Aiken requires a node
(a root's key is @None@, never @Some(operator)@) whose name starts with the
prefix and whose rest is the operator; that is the name @"MACT" <> operator@,
compared without slicing it.
-}
pactiveNodeLink :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PByteString :--> PData)
pactiveNodeLink = phoistAcyclic $ plam $ \activePolicy refs index operator ->
  pmatch (pauthElem # activePolicy # (prefAt # refs # index)) $ \(PAuthElem name tag _ link) ->
    pguard (tag #== 1 #&& name #== activePrefix <> operator) link

{- | @validate_new_shifts_node_is_next@: the active node at the index is the new
operator's and links to the previous operator.
-}
pnodeIsNext :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PByteString :--> PByteString :--> PBool)
pnodeIsNext = phoistAcyclic $ plam $ \activePolicy refs index prevOp newOp ->
  plinkIs # prevOp # (pactiveNodeLink # activePolicy # refs # index # newOp)

{- | @validate_operator_is_the_last_active_node@: the active node at the index
is the operator's and has no link.
-}
plastNode :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PByteString :--> PBool)
plastNode = phoistAcyclic $ plam $ \activePolicy refs index operator ->
  pisNoLink (pactiveNodeLink # activePolicy # refs # index # operator)

{- | @validate_root_is_reached@: the element at the index is the active set's
root and links to the operator.
-}
prootReached :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PByteString :--> PBool)
prootReached = phoistAcyclic $ plam $ \activePolicy refs index operator ->
  plinkIs # operator # prootLink activePolicy activeRoot (prefAt # refs # index)

{- | @validate_no_registered_operators_can_activate@: the registered element at
the index is the last of its list, and if it is a node, the validity range is
entirely before its activation time (the predicate given).
-}
pnoRegistered :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> (PInteger :--> PBool) :--> PBool)
pnoRegistered = phoistAcyclic $ plam $ \registeredPolicy refs index before ->
  pmatch (pauthElem # registeredPolicy # (prefAt # refs # index)) $ \(PAuthElem name tag _ link) ->
    pcaseInt
      tag
      [ pguard (name #== registeredRoot) (pisNoLink link)
      , pguard (psliceBS # 0 # pconstant prefixLength # name #== registeredPrefix) $
          before # (pbyteStringToInteger # pmostSignificantFirst # pnodeKey prefixLength name)
            #&& pisNoLink link
      ]

-- Operator removal -----------------------------------------------------------------

{- | @validate_active_operator_removal@: the redeemer at the index is the
active-operators mint redeemer, @RetireOperator@ for a retirement and
@SlashOperator@ for a slashing, of the previous shift's operator, with
@ShowSchedulerIsAdvancing@ naming this scheduler input. Passes the removed
node's anchor key and the last-member flag on, as @Data@.

The mint redeemer is read by position; the active-operators mint, which must
run (L15), reads the same fields.
-}
premoval ::
  Term
    s
    ( PByteString
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PByteString
        :--> (PData :--> PData :--> PBool)
        :--> PBool
    )
premoval = phoistAcyclic $ plam $ \activePolicy redeemers redeemerIndex schedulerInputIndex reason prevOp k ->
  punpair (pindexFrom0 redeemerIndex redeemers) $ \redeemerPurpose mintRedeemer ->
    -- `Mint(policy)` compared by its parts; the ledger builds the purpose.
    pguard (pconstr redeemerPurpose $ \tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== activePolicy) $
      pconstr mintRedeemer $ \mintTag mintFields ->
        let sync s =
              pconstr s $ \syncTag syncFields ->
                pguard (syncTag #== 1) $
                  pats [0, 2, 3] syncFields $ \case
                    [syncIndex, anchor, isLast] ->
                      pguard (pasInt # syncIndex #== schedulerInputIndex) (k # anchor # isLast)
                    _ -> perror
         in pconstr reason $ \reasonTag _ ->
              pcaseInt
                reasonTag
                [ -- OperatorRetirement: RetireOperator { active_operator_key, ..,
                  --   operator_removal_scheduler_sync (field 6) }
                  pguard (mintTag #== 3) $
                    pnonEmpty mintFields $ \key afterKey ->
                      pguard (pasByteStr # key #== prevOp) (sync (pat 5 afterKey))
                , -- OperatorSlashing: SlashOperator { slashing_arguments: {
                  --   slashed_operator, .. }, operator_removal_scheduler_sync }
                  pguard (mintTag #== 4) $
                    pnonEmpty mintFields $ \arguments afterArguments ->
                      pguard (pasByteStr # pat 0 (pconstrFields arguments) #== prevOp) (sync (pat 0 afterArguments))
                ]

-- Strike for inactivity ------------------------------------------------------------

{- | @validate_operator_inactivity_and_get_its_link@. The previous shift's
operator is struck by the active-operators spend at the given input, the cited
user event is not covered by the last state-queue element, and the whole
validity range (from the inclusive lower bound given) is past the inactivity
threshold, which falls inside the struck shift. Returns the struck node's link
as the strike redeemer gives it.
-}
pinactivity ::
  Env ->
  Term
    s
    ( PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PBuiltinList PData
        :--> PBuiltinList PData
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PData
    )
pinactivity env = phoistAcyclic $ plam $
  \activeAddress hubPolicy schedulerInputIndex skippedIndex redeemerIndex stateQueueIndex hubIndex neglected prevOp prevStart lower inputs refs redeemers ->
    -- 1. `utils.get_spending_redeemer_data_at`: the input at the index pays to
    --    the active operators' payment credential, and the redeemer at the
    --    index spends it.
    pinput (pindexFrom0 skippedIndex inputs) $ \skippedRef skippedOutput ->
      poutput skippedOutput $ \skippedAddress _ _ _ ->
        pguard (psameCredential (pat 0 (pconstrFields skippedAddress)) (pat 0 (pconstrFields activeAddress))) $
          punpair (pindexFrom0 redeemerIndex redeemers) $ \strikePurpose strikeRedeemer ->
            pguard (pconstr strikePurpose $ \tag fields -> tag #== 1 #&& poutRefEq # pat 0 fields # skippedRef) $
              -- StrikeForInactivity { .., operator (2), active_node_link (3),
              --   scheduler_input_index (4), .. }, read by position; the
              --   active-operators spend reads the same fields.
              pconstr strikeRedeemer $ \strikeTag strikeFields ->
                pguard (strikeTag #== 1) $
                  pats [2, 3, 4] strikeFields $ \case
                    [operator, link, strikeSchedulerIndex] ->
                      pguard (pasByteStr # operator #== prevOp #&& pasInt # strikeSchedulerIndex #== schedulerInputIndex) $
                        -- 2. The authentic hub oracle, its datum read by position.
                        pnonEmpty (pdropStatic 4 (phubFields hubPolicy refs hubIndex)) $ \stateQueuePolicy afterStateQueue ->
                          -- 3-6. The last state-queue element and the end
                          --      of the interval it covers.
                          plet (plastEnd (pasByteStr # stateQueuePolicy) (prefAt # refs # stateQueueIndex)) $ \lastEnd ->
                            -- 7. The cited event's inclusion time. From the
                            --    state queue (hub field 4) the fields are
                            --    deposit 7, withdrawal 8, tx order 9,
                            --    deposit address 17, withdrawal address 18.
                            plet
                              ( pconstr neglected $ \eventTag eventFields ->
                                  plet (pasInt # pat 0 eventFields) $ \eventIndex ->
                                    pcaseInt
                                      eventTag
                                      [ pats [2, 12] afterStateQueue $ \case
                                          [policy, address] -> porderInclusionTime # refs # eventIndex # (pasByteStr # policy) # address
                                          _ -> perror
                                      , pats [3, 13] afterStateQueue $ \case
                                          [policy, address] -> porderInclusionTime # refs # eventIndex # (pasByteStr # policy) # address
                                          _ -> perror
                                      , ptxOrderInclusionTime (pasByteStr # pat 4 afterStateQueue) (prefAt # refs # eventIndex)
                                      ]
                              )
                                    $ \inclusionTime ->
                                      plet (prevStart + pconstant env.newShiftInactivityGracePeriod) $ \graceEnd ->
                                        plet (inclusionTime + pconstant env.userEventsNegligenceTimeout) $ \negligenceEnd ->
                                          plet (pif (graceEnd #< negligenceEnd) negligenceEnd graceEnd) $ \threshold ->
                                            pguard
                                              ( -- 8. Undelivered.
                                                lastEnd #< inclusionTime
                                                  -- 10. Inside the struck shift.
                                                  #&& threshold #< prevStart + pconstant env.shiftDuration
                                                  -- 11. `interval.is_entirely_after(threshold)`: the
                                                  --     range is closed here, so this is its
                                                  --     inclusive lower bound.
                                                  #&& threshold #< lower
                                              )
                                              link
                    _ -> perror

{- | The end time of the state-queue element, which must be the queue's last
(@None@ link): the confirmed state's @end_time@ for the root, the header's
@end_time@ for a block. Both datums are read by position.
-}
plastEnd :: Term s PByteString -> Term s PData -> Term s PInteger
plastEnd stateQueuePolicy output =
  pmatch (pauthElem # stateQueuePolicy # output) $ \(PAuthElem name tag payloadFields link) ->
    pcaseInt
      tag
      [ -- ConfirmedState { .., end_time (4), .. }
        pguard (name #== stateQueueRootName #&& pisNoLink link) (pasInt # pat 4 (pconstrFields (pat 0 payloadFields)))
      , -- StateQueueNode { header (0), .. }, HeaderV1 { .., end_time (13), .. }
        pguard (psliceBS # 0 # pconstant prefixLength # name #== stateQueuePrefix #&& pisNoLink link) $
          pasInt # pat 13 (pconstrFields (pat 0 (pconstrFields (pat 0 payloadFields))))
      ]

{- | @order_facts.referenced(...).inclusion_time@: the reference input at the
index is a current Order node of the event-history list with this policy and
address (@ordering.authenticate@, @order_facts.from_node@). The node's datum is
read by position; @valid_link@ and the nonce binding are kept.
-}
porderInclusionTime :: Term s (PBuiltinList PData :--> PInteger :--> PByteString :--> PData :--> PInteger)
porderInclusionTime = phoistAcyclic $ plam $ \refs index policy listAddress ->
  poutput (prefAt # refs # index) $ \address value datum referenceScript ->
    -- The list address is a hub oracle field, not built by the ledger, so the
    -- addresses are compared as `Data`.
    pguard (address #== listAddress #&& pnoReferenceScript referenceScript) $
      -- Link { position, next, protected_until, payload }
      pats [0, 1, 2, 3] (pconstrFields (pinlineDatum datum)) $ \case
        [position, next, protectedUntilD, payload] ->
          -- `from_node` takes only `Key(key)`.
          pconstr position $ \positionTag positionFields ->
            pguard (positionTag #== 1) $
              plet (pasByteStr # pat 0 positionFields) $ \key ->
                plet (pasInt # protectedUntilD) $ \protectedUntil ->
                  pguard
                    ( -- `valid_link`
                      0 #<= protectedUntil
                        #&& protectedUntil #<= pconstant maxProtectionTime
                        -- `valid_key(key)` is implied: below, the key must equal
                        -- a blake2b-256 hash, which is 32 bytes.
                        #&& pconstr
                          next
                          ( \nextTag nextFields ->
                              pcaseInt
                                nextTag
                                [ plet (pasByteStr # pat 0 nextFields) $ \successor ->
                                    plengthBS # successor #== 32 #&& key #< successor
                                , pconstant True
                                ]
                          )
                        -- The policy's tokens are exactly [(key, 1)]. L3: the Ada
                        -- entry is first, and its one name is "", never a key.
                        #&& pnonEmpty (pasMap # value) (\_ rest -> pisSingleToken # key # 1 # (ptokens # policy # rest))
                    )
                    -- Order { facts } (2); Facts { event_id, inclusion_time, .. }
                    $ pconstr payload
                    $ \payloadTag payloadFields ->
                      pguard (payloadTag #== 2) $
                        pnonEmpty (pconstrFields (pat 0 payloadFields)) $ \eventId afterEventId ->
                          pguard (pblake2b_256 # (pserialiseData # eventId) #== key) $
                            pasInt # pat 0 afterEventId
        _ -> perror

{- | @tx_order.get_datum(...).inclusion_time@: the output holds Ada and one
token of the tx-order policy (@get_authentic_input_with_policy_at@); its datum
is read by position, @inclusion_time@ being field 1.
-}
ptxOrderInclusionTime :: Term s PByteString -> Term s PData -> Term s PInteger
ptxOrderInclusionTime policy output =
  poutput output $ \_ value datum _ ->
    pevaluated (pnftName # policy # value) $
      pasInt # pat 1 (pconstrFields (pinlineDatum datum))
