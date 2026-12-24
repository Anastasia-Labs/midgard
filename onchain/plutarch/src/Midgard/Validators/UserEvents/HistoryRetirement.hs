{- | Port of @retirement_observer@ in
@onchain/aiken/validators/user-events/history-retirement.ak@, with
@lib/midgard/event-history/retirement.ak@ and the batch removal of
@lib/midgard/event-history/mutation.ak@ (@remove_batch_data@).

A withdraw-zero observer, one script per event kind, that retires a batch of
Order nodes from that kind's history list and settles their money:

* @AbsorbDeposits@ (deposit list only): every retired deposit's assets, less
  its structural lovelace, go to one reserve output; the structural lovelace
  is refunded to the deposit's refund key.
* @SettleWithdrawals@ (withdrawal list only): every retired withdrawal is
  proved in a confirmed block (MMR membership of the block, then MPF
  membership of the withdrawal), then either paid out directly from the
  order's lovelace and the reserve, or refunded as invalid. The exact reserve
  deficit is bound to the reserve observer's @DirectWithdrawal@ redeemer.

Redeemers, and the datums of the inputs and reference inputs the observer
reads, are read by position (PORT-STATE, D1). What the observer writes, the
continued predecessor nodes and the reserve output, is checked exactly.
-}
module Midgard.Validators.UserEvents.HistoryRetirement (
  historyRetirementObserver,

  -- * Shared with the retention validator
  maxProtectionTime,
  phubFields,
  phasZeroWithdrawal,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Env (Env (maxValidityRangeLength))
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pisSingleToken,
  pnoReferenceScript,
  poutput,
  prewardingRedeemer,
  pscriptContext,
  pscriptHashOf,
  ptokensPresent,
  pzeroWithdrawalOf,
 )
import Midgard.Lib.Data (
  (#&&),
  (#/=),
  (#||),
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconsByte,
  pconstr,
  pconstrFields,
  pdropStatic,
  pguard,
  pguardNot,
  pisEmpty,
  pmapData,
  pnilPairs,
  pnoMore,
  pnonEmpty,
  punpair,
 )
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.Mpf qualified as Mpf
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Builtin.Value (PBuiltinValue, pinsertCoin, punValueData, punionValue, pvalueData)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data (Data (B))
import PlutusCore.Value qualified as Value

-- | A value's or mint field's entries, or a policy's asset names and quantities.
type Entries = PBuiltinList (PBuiltinPair PData PData)

-- | @ordering.max_protection_time@.
maxProtectionTime :: Integer
maxProtectionTime = 9_223_372_036_854_775_807

{- | @user_events/history_retirement.retirement_observer@. Parameters, in
blueprint order: @hub_oracle@, @kind@ (@Deposit@ or @Withdrawal@),
@retention_address@, @protection_duration@, and three the validator does not
read. Only the @withdraw@ purpose is handled; every other purpose fails.
-}
historyRetirementObserver ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
historyRetirementObserver env = plam $ \hubOracle kind retentionAddress protectionDuration _ _ _ ctx ->
  pscriptContext ctx $ \tx redeemer purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , pobserve env (pasByteStr # hubOracle) kind retentionAddress (pasInt # protectionDuration) tx redeemer
      ]

pobserve ::
  Env ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PUnit
pobserve env hubOracle kind retentionAddress duration tx redeemer =
  pnonEmpty tx $ \inputsD afterInputs ->
    pnonEmpty afterInputs $ \refsD afterRefs ->
      pnonEmpty afterRefs $ \outputsD afterOutputs ->
        -- afterOutputs: fee, mint, certificates, withdrawals, validity range,
        -- signatories, redeemers, ...
        pnonEmpty (pdropStatic 1 afterOutputs) $ \mintD afterMint ->
          pnonEmpty (pdropStatic 1 afterMint) $ \withdrawalsD afterWithdrawals ->
            pnonEmpty afterWithdrawals $ \rangeD afterRange ->
              plet (pasList # inputsD) $ \inputs ->
                plet (pasList # refsD) $ \refs ->
                  plet (pforce (punsafeBuiltin PLC.ListToArray) # (pasList # outputsD)) $ \outputsArr ->
                    plet (pasMap # withdrawalsD) $ \withdrawals ->
                      -- `Args { hub_reference_index, action }`, constructor 0.
                      -- Kept shape (D1 exception): the L1 follower decodes this
                      -- redeemer from chain history with a strict schema
                      -- (demo/midgard-l1-follower/src/events/derive-retirement.ts:96-99)
                      -- and on a failed decode records no retirement reason for
                      -- the orders of the transaction (:124-131), so anyone
                      -- settling a withdrawal or absorbing a deposit with a
                      -- deviant redeemer leaves its status wrong for good. Every
                      -- shape check the Aiken build makes on it is kept.
                      precord 0 redeemer $ \hubIndexD afterHubIndex ->
                        plet (pasInt # hubIndexD) $ \hubIndex ->
                          -- Hub oracle fields 4 (state_queue), 7 (deposit), 8
                          -- (withdrawal), 17 (deposit_addr), 18 (withdrawal_addr);
                          -- 20 (reserve_addr) and 21 (reserve_observer) are read
                          -- in the arm that uses them.
                          pnonEmpty (pdropStatic 4 (phubFields # hubOracle # refs # hubIndex)) $ \stateQueue after4 ->
                            pnonEmpty (pdropStatic 2 after4) $ \depositPolicy after7 ->
                              pnonEmpty after7 $ \withdrawalPolicy after8 ->
                                pnonEmpty (pdropStatic 8 after8) $ \depositAddress after17 ->
                                  pnonEmpty after17 $ \withdrawalAddress after18 ->
                                    -- `kind`: Deposit is constructor 0, Withdrawal 1.
                                    plet (pconstr kind (\tag _ -> tag)) $ \kindTag ->
                                      plet (pasByteStr # pif (kindTag #== 0) depositPolicy withdrawalPolicy) $ \policy ->
                                        plet (pif (kindTag #== 0) depositAddress withdrawalAddress) $ \listAddress ->
                                          -- The list's own observer (`history.withdraw`) runs.
                                          pguard (pzeroWithdrawalOf # policy # withdrawals) $
                                            pconstr (pat 0 afterHubIndex) $ \actionTag action ->
                                              pats [0, 1, 2, 3] action $ \case
                                                [confirmedIndex, segments, items, lastField] ->
                                                  premove env inputs outputsArr policy listAddress rangeD duration (pasMap # mintD) segments $ \removed ->
                                                    pcaseInt
                                                      actionTag
                                                      [ -- AbsorbDeposits { confirmed_reference_index, segments,
                                                        --   structural_refund_output_indices,
                                                        --   consolidated_reserve_output_index }
                                                        pguard (kindTag #== 0) $
                                                          pdeposits
                                                            # outputsArr
                                                            # policy
                                                            # (pasInt # pat 4 (pconfirmedState # refs # (pasByteStr # stateQueue) # (pasInt # confirmedIndex)))
                                                            # removed
                                                            # (pasList # items)
                                                            # 0
                                                            # pconstant False
                                                            # pconstant Value.empty
                                                            # plam
                                                              ( \totalAda hasTokens totalTokens ->
                                                                  plet (pasInt # lastField) $ \reserveIndex ->
                                                                    -- The consolidated reserve output, read by the
                                                                    -- reserve validators: hub field 20's address,
                                                                    -- exactly the absorbed value, no datum and no
                                                                    -- reference script.
                                                                    poutput (pforce (punsafeBuiltin PLC.IndexArray) # outputsArr # reserveIndex) $ \address value datum referenceScript ->
                                                                      pcheck
                                                                        ( address #== pat 1 after18
                                                                            #&& value #== pbuildValue # totalAda # hasTokens # totalTokens
                                                                            -- `NoDatum` is constructor 0.
                                                                            #&& pconstr datum (\tag _ -> tag #== 0)
                                                                            #&& pnoReferenceScript referenceScript
                                                                        )
                                                              )
                                                      , -- SettleWithdrawals { confirmed_reference_index, segments,
                                                        --   items, block_proofs }
                                                        pguard (kindTag #== 1) $
                                                          -- ConfirmedState field 4 (end_time) and 7 (mmr_root).
                                                          pats [4, 7] (pconfirmedState # refs # (pasByteStr # stateQueue) # (pasInt # confirmedIndex)) $ \case
                                                            [endTime, mmrRoot] ->
                                                              pwithdrawals
                                                                # outputsArr
                                                                # refs
                                                                # retentionAddress
                                                                # policy
                                                                # (pforce (punsafeBuiltin PLC.ListToArray) # (pverifyBlocks # (pasByteStr # mmrRoot) # (pasList # lastField)))
                                                                # (pasInt # endTime)
                                                                # removed
                                                                # (pasList # items)
                                                                # 0
                                                                # pconstant False
                                                                # pconstant Value.empty
                                                                # plam
                                                                  ( \totalAda hasTokens totalTokens ->
                                                                      plet (pasByteStr # pat 2 after18) $ \reserveObserver ->
                                                                        pif
                                                                          (totalAda #== 0 #&& pif hasTokens (pconstant False) (pconstant True))
                                                                          -- Nothing is owed: the reserve observer must not
                                                                          -- withdraw zero, which is what spending a
                                                                          -- reserve input requires.
                                                                          (pguardNot (phasZeroWithdrawal # reserveObserver # withdrawals) (pconstant ()))
                                                                          ( pguard (pzeroWithdrawalOf # reserveObserver # withdrawals) $
                                                                              -- `DirectWithdrawal { hub_ref_input_index,
                                                                              --   authorized_deficit, .. }` (constructor 0).
                                                                              pconstr (prewardingRedeemer # reserveObserver # (pasMap # pat 1 afterRange)) $ \tag fields ->
                                                                                pguard (tag #== 0) $
                                                                                  pnonEmpty fields $ \reserveHubIndex afterReserveHubIndex ->
                                                                                    -- The reserve observer trusts this deficit:
                                                                                    -- it must be the canonical value of the
                                                                                    -- total, compared as `Data`.
                                                                                    pcheck
                                                                                      ( pasInt # reserveHubIndex #== hubIndex
                                                                                          #&& pat 0 afterReserveHubIndex #== pbuildValue # totalAda # hasTokens # totalTokens
                                                                                      )
                                                                          )
                                                                  )
                                                            _ -> perror
                                                      ]
                                                _ -> perror

-- Batch removal (mutation.remove_batch_data) ----------------------------------------

{- | The removed nodes, in walk order: each node's value, key and payload
(@RemovedNodeData@).
-}
data PRemoved (s :: S)
  = PRCons (Term s PData) (Term s PByteString) (Term s PData) (Term s PRemoved)
  | PRNil
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PRemoved instance PlutusType PRemoved

{- | @mutation.remove_batch_data@. Walks the segments: each predecessor and
every node it loses are inputs at the list address, the removed chain follows
the links from the predecessor, every removed key's burn is consumed from the
policy's mint, and the predecessor is continued with the chain's last link and
the new protection. Then the burns are exhausted, the spent inputs are
distinct and they are all the inputs at the list's payment credential. Passes
the removed nodes on in walk order.

Spent node datums are read by position (D1): neither a link's constructor
index nor a successor's field count is checked.
-}
premove ::
  forall s.
  Env ->
  Term s (PBuiltinList PData) ->
  Term s (PArray PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s Entries ->
  Term s PData ->
  (Term s PRemoved -> Term s PUnit) ->
  Term s PUnit
premove env inputs outputsArr policy listAddress range duration mint segmentsD k =
  -- No segment is refused at the end of the walk: the policy's burns, present
  -- by `ptokensPresent` and not empty by L7, are left unconsumed.
  plet (pasList # segmentsD) $ \segments ->
    plet (pforce (punsafeBuiltin PLC.ListToArray) # inputs) $ \inputsArr ->
      pclosedBounds env.maxValidityRangeLength range $ \lower upper ->
        plet (upper + duration) $ \protectedUntil ->
          pguard (protectedUntil #<= pconstant maxProtectionTime) $
            plet (piData # protectedUntil) $ \protectedData ->
              let chain ::
                    Term
                      s
                      ( PBuiltinList PData
                          :--> PData
                          :--> PBuiltinList PInteger
                          :--> PInteger
                          :--> Entries
                          :--> (PRemoved :--> PRemoved)
                          :--> (PData :--> PBuiltinList PInteger :--> PInteger :--> Entries :--> (PRemoved :--> PRemoved) :--> PUnit)
                          :--> PUnit
                      )
                  chain = pfix $ \self -> plam $ \indices expectedNext spent count burns removed done ->
                    pcaseList indices (done # expectedNext # spent # count # burns # removed) $ \indexD rest ->
                      plet (pasInt # indexD) $ \index ->
                        pinput (pforce (punsafeBuiltin PLC.IndexArray) # inputsArr # index) $ \_ output ->
                          poutput output $ \address value datum referenceScript ->
                            pguard (address #== listAddress #&& pnoReferenceScript referenceScript) $
                              -- Link { position, next, protected_until, payload }
                              pnonEmpty (pconstrFields (pinlineDatum datum)) $ \position afterPosition ->
                                pconstr position $ \positionTag positionFields ->
                                  -- `Key(key)`, constructor 1.
                                  pguard (positionTag #== 1) $
                                    plet (pasByteStr # pat 0 positionFields) $ \key ->
                                      -- The previous link is `Some(key)`.
                                      pguard (pconstr expectedNext (\tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== key)) $
                                        pnonEmpty afterPosition $ \next afterNext ->
                                          pnonEmpty afterNext $ \protectedD afterProtected ->
                                            pguard (pasInt # protectedD #<= lower) $
                                              self
                                                # rest
                                                # next
                                                # (pconsBuiltin # index # spent)
                                                # (count + 1)
                                                # (premoveBurn # key # burns)
                                                # plam (\later -> removed # pcon (PRCons value key (pat 0 afterProtected) later))
                                                # done
                  walk ::
                    Term
                      s
                      ( PBuiltinList PData
                          :--> PBuiltinList PInteger
                          :--> PInteger
                          :--> Entries
                          :--> (PRemoved :--> PRemoved)
                          :--> PUnit
                      )
                  walk = pfix $ \self -> plam $ \remaining spent count burns removed ->
                    pcaseList
                      remaining
                      ( pguard (pisEmpty burns) $
                          pcountInputs
                            # policy
                            # inputs
                            # 0
                            # 0
                            # plam
                              ( \total matching ->
                                  pguard
                                    ( matching #== count
                                        -- The spent indices are distinct: setting them in a
                                        -- zero mask of at least one bit per input sets
                                        -- `count` bits.
                                        #&& pcountSetBits # (pwriteBits # pmask total # spent # pconstant True) #== count
                                    )
                                    $ k (removed # pcon PRNil)
                              )
                      )
                      $ \segment rest ->
                        -- RemovalSegment { predecessor_input_index,
                        --   predecessor_output_index, removed_input_indices },
                        -- constructor 0: kept shape, the follower's (see `Args`).
                        pats [0, 1, 2] (pfieldsOf 0 segment) $ \case
                          [predInD, predOutD, removedD] ->
                            plet (pasList # removedD) $ \removedIndices ->
                              pnonEmpty removedIndices $ \_ _ ->
                                plet (pasInt # predInD) $ \predIn ->
                                  pinput (pforce (punsafeBuiltin PLC.IndexArray) # inputsArr # predIn) $ \_ predOutput ->
                                    poutput predOutput $ \address value datum referenceScript ->
                                      pguard (address #== listAddress #&& pnoReferenceScript referenceScript) $
                                        pats [0, 1, 2, 3] (pconstrFields (pinlineDatum datum)) $ \case
                                          [position, next, protectedD, payload] ->
                                            pguard
                                              ( pasInt # protectedD #<= lower
                                                  #&& phasPolicySingleton # policy # ptokenName position # (pasMap # value)
                                              )
                                              $ chain
                                                # removedIndices
                                                # next
                                                # (pconsBuiltin # predIn # spent)
                                                # (count + 1)
                                                # burns
                                                # removed
                                                # plam
                                                  ( \finalNext spent' count' burns' removed' ->
                                                      poutput (pforce (punsafeBuiltin PLC.IndexArray) # outputsArr # (pasInt # predOutD)) $ \contAddress contValue contDatum contReference ->
                                                        -- The continued predecessor, read by every later
                                                        -- mutation of the list: the same address and value,
                                                        -- and exactly the spent link with the chain's last
                                                        -- `next` and the new protection.
                                                        pguard
                                                          ( contAddress #== listAddress
                                                              #&& contValue #== value
                                                              #&& pnoReferenceScript contReference
                                                              #&& contDatum
                                                                #== pconstrData
                                                                  # 2
                                                                  # pdataList
                                                                    [ pconstrData
                                                                        # 0
                                                                        # pdataList [position, finalNext, protectedData, payload]
                                                                    ]
                                                          )
                                                          $ self # rest # spent' # count' # burns' # removed'
                                                  )
                                          _ -> perror
                          _ -> perror
               in walk # segments # pconstant [] # 0 # (ptokensPresent # policy # mint) # plam id

-- Redeemer shape ----------------------------------------------------------------------

-- | The fields of a @Constr@ with this index; any other index fails.
pfieldsOf :: Integer -> Term s PData -> Term s (PBuiltinList PData)
pfieldsOf index d = pconstr d $ \tag fields -> pguard (tag #== pconstant index) fields

-- | The first field and the rest of a @Constr@ with this index.
precord :: Integer -> Term s PData -> (Term s PData -> Term s (PBuiltinList PData) -> Term s b) -> Term s b
precord index d = pnonEmpty (pfieldsOf index d)

-- | The fields of a @Constr@ with this index and exactly this many fields.
precordExactly :: Integer -> Int -> Term s PData -> ([Term s PData] -> Term s b) -> Term s b
precordExactly index count d k = go count (pfieldsOf index d) []
  where
    go 0 rest acc = pnoMore rest (k (reverse acc))
    go n rest acc = pnonEmpty rest $ \x xs -> go (n - 1) xs (x : acc)

-- | The NFT name of a list position: @""@ for the root, the key for a node.
ptokenName :: Term s PData -> Term s PByteString
ptokenName position =
  pconstr position $ \tag fields -> pcaseInt tag [pconstant BS.empty, pasByteStr # pat 0 fields]

{- | Removes the burn of one key from the policy's remaining mint, which must
be exactly @-1@. A key with no burn left fails.
-}
premoveBurn :: Term s (PByteString :--> Entries :--> Entries)
premoveBurn = phoistAcyclic $ pfix $ \self -> plam $ \key burns ->
  pnonEmpty burns $ \entry rest ->
    punpair entry $ \name quantity ->
      pif
        (pasByteStr # name #== key)
        (pguard (pasInt # quantity #== -1) rest)
        (pconsBuiltin # entry # (self # key # rest))

{- | @value_data.has_policy_singleton@: the policy's entry in the value, from
its first entry, is exactly one token of this name in quantity one.
-}
phasPolicySingleton :: Term s (PByteString :--> PByteString :--> Entries :--> PBool)
phasPolicySingleton = phoistAcyclic $ pfix $ \self -> plam $ \policy name entries ->
  pcaseList entries (pconstant False) $ \entry rest ->
    punpair entry $ \entryPolicy tokens ->
      pif
        (pasByteStr # entryPolicy #== policy)
        (pisSingleToken # name # 1 # (pasMap # tokens))
        (self # policy # name # rest)

{- | The number of inputs and of those whose payment credential is
@Script(policy)@ (@count_tx_inputs_data@).
-}
pcountInputs :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PInteger :--> (PInteger :--> PInteger :--> PUnit) :--> PUnit)
pcountInputs = phoistAcyclic $ pfix $ \self -> plam $ \policy inputs total matching k ->
  pcaseList inputs (k # total # matching) $ \input rest ->
    pinput input $ \_ output ->
      pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields output)))) $ \tag fields ->
        self
          # policy
          # rest
          # (total + 1)
          # pif (pasByteStr # pat 0 fields #== policy #&& tag #== 1) (matching + 1) matching
          # k

-- | The zero mask of @remove_batch_data@: 40 bytes, or a bit per input.
pmask :: Term s PInteger -> Term s PByteString
pmask total =
  pif (total #<= 320) (pconstant (BS.replicate 40 0)) (preplicateByte # (pdiv # (total + 7) # 8) # 0)

-- Order facts --------------------------------------------------------------------

{- | The fields of the facts of an @Order { facts }@ payload (constructor 2):
@Facts { event_id, inclusion_time, location, structural_lovelace,
structural_refund_key }@, read by position.
-}
pfacts :: Term s PData -> (Term s (PBuiltinList PData) -> Term s b) -> Term s b
pfacts payload k =
  pconstr payload $ \tag fields -> pguard (tag #== 2) (k (pconstrFields (pat 0 fields)))

-- Deposits (fold_deposit_items_data) ---------------------------------------------

{- | @fold_deposit_items_data@, one refund index per node. Each node is an
Order included by the confirmed end time; its value holds the order NFT, which
is stripped, and at least its structural lovelace, which is refunded (index
@-1@ when it is zero). Passes the summed lovelace and tokens on.

Aiken has a fast path for a value of Ada and the NFT alone and a general path
for other values; both accept the same nodes and sum the same totals, so one
path serves here. L3: a ledger value's Ada entry is first.
-}
pdeposits ::
  Term
    s
    ( PArray PData
        :--> PByteString
        :--> PInteger
        :--> PRemoved
        :--> PBuiltinList PData
        :--> PInteger
        :--> PBool
        :--> PBuiltinValue
        :--> (PInteger :--> PBool :--> PBuiltinValue :--> PUnit)
        :--> PUnit
    )
pdeposits = phoistAcyclic $ plam $ \outputsArr policy endTime ->
  pfix $ \self -> plam $ \removed refunds accAda hasTokens accTokens k ->
    pmatch removed $ \case
      PRNil -> pguard (pisEmpty refunds) (k # accAda # hasTokens # accTokens)
      PRCons value key payload rest ->
        pnonEmpty refunds $ \refund refundsRest ->
          pfacts payload $ \facts ->
            pnonEmpty (pdropStatic 1 facts) $ \inclusionD afterInclusion ->
              pnonEmpty (pdropStatic 1 afterInclusion) $ \structuralD afterStructural ->
                plet (pasInt # inclusionD) $ \inclusion ->
                  plet (pasInt # structuralD) $ \structural ->
                    pnonEmpty (pasMap # value) $ \ada tokens ->
                      plet (padaOf ada) $ \lovelace ->
                        pguard
                          ( 0 #< inclusion
                              #&& inclusion #<= endTime
                              #&& 0 #<= structural
                              #&& structural #<= lovelace
                              #&& pif
                                (structural #== 0)
                                (pasInt # refund #== -1)
                                -- The refund key is read only here, as in Aiken.
                                (prefundPaid # outputsArr # structural # pat 0 afterStructural # refund)
                          )
                          $ plet (pstripNft # policy # key # tokens)
                          $ \deposited ->
                            paddTokens deposited hasTokens accTokens $ \hasTokens' accTokens' ->
                              self # rest # refundsRest # (accAda + lovelace - structural) # hasTokens' # accTokens' # k

{- | @check_structural_refund_nonzero_data@: the output at the index pays at
least the structural lovelace, and nothing else, to the refund key's address
with no staking part, no datum and no reference script. The address is the
ledger's, so comparing it by its parts is comparing the @Data@.
-}
prefundPaid :: Term s (PArray PData :--> PInteger :--> PData :--> PData :--> PBool)
prefundPaid = phoistAcyclic $ plam $ \outputsArr structural refundKey indexD ->
  poutput (pforce (punsafeBuiltin PLC.IndexArray) # outputsArr # (pasInt # indexD)) $ \address value datum referenceScript ->
    pnonEmpty
      (pconstrFields address)
      ( \credential afterCredential ->
          pconstr credential (\tag fields -> pasByteStr # pat 0 fields #== pasByteStr # refundKey #&& tag #== 0)
            #&& pconstr (pat 0 afterCredential) (\tag _ -> tag #== 1)
      )
      -- L3: the Ada entry is first.
      #&& pnonEmpty (pasMap # value) (\ada tokens -> pisEmpty tokens #&& structural #<= padaOf ada)
      #&& pconstr datum (\tag _ -> tag #== 0)
      #&& pnoReferenceScript referenceScript

{- | @strip_policy_singleton_go@: the policy's entry is exactly @[(key, 1)]@
and is removed; the other entries keep their order. A value without the
policy fails.
-}
pstripNft :: Term s (PByteString :--> PByteString :--> Entries :--> Entries)
pstripNft = phoistAcyclic $ pfix $ \self -> plam $ \policy key tokens ->
  pnonEmpty tokens $ \entry rest ->
    punpair entry $ \entryPolicy names ->
      pif
        (pasByteStr # entryPolicy #== policy)
        (pguard (pisSingleToken # key # 1 # (pasMap # names)) rest)
        (pconsBuiltin # entry # (self # policy # key # rest))

-- Withdrawals (fold_withdrawal_items_data) ------------------------------------------

{- | @fold_withdrawal_items_data@, one item per node. Each node is an Order
included by the confirmed end time, holding exactly its lovelace and the order
NFT. Its payload, inline or retained, is a @WithdrawalPayload@ whose event is
proved in the item's verified block. A @DirectPayout@ pays the withdrawal's
L1 address, datum and value at least the locked lovelace and adds the
difference to the reserve deficit; a @RefundInvalid@ refunds the locked
lovelace alone and proves the withdrawal's invalid classification. Passes the
deficit's lovelace and tokens on.
-}
pwithdrawals ::
  Term
    s
    ( PArray PData
        :--> PBuiltinList PData
        :--> PData
        :--> PByteString
        :--> PArray PByteString
        :--> PInteger
        :--> PRemoved
        :--> PBuiltinList PData
        :--> PInteger
        :--> PBool
        :--> PBuiltinValue
        :--> (PInteger :--> PBool :--> PBuiltinValue :--> PUnit)
        :--> PUnit
    )
pwithdrawals = phoistAcyclic $ plam $ \outputsArr refs retentionAddress policy rootsArr endTime ->
  pfix $ \self -> plam $ \removed items accAda hasTokens accTokens k ->
    pmatch removed $ \case
      PRNil -> pguard (pisEmpty items) (k # accAda # hasTokens # accTokens)
      PRCons value key payloadRole rest ->
        pnonEmpty items $ \item itemsRest ->
          pfacts payloadRole $ \facts ->
            pnonEmpty (pdropStatic 1 facts) $ \inclusionD afterInclusion ->
              plet (pasInt # inclusionD) $ \inclusion ->
                pguard (0 #< inclusion #&& inclusion #<= endTime) $
                  -- WithdrawalRetirementItem { funds_output_index, block_index,
                  --   external_reference_index, proof, purpose }: constructor 0
                  -- with exactly five fields, kept shape (see `Args`).
                  precordExactly 0 5 item $ \case
                    [fundsD, blockD, external, proofD, purpose] ->
                      pconstr (pat 0 afterInclusion) $ \locationTag locationFields ->
                        plet
                          ( pcaseInt
                              locationTag
                              [ -- Inline { payload }: the external index is exactly
                                -- `None`, kept shape (see `Args`).
                                pguard (pconstr external (\tag fields -> tag #== 1 #&& pisEmpty fields)) (pat 0 locationFields)
                              , -- External { storage_datum_hash }
                                pexternalPayload # refs # retentionAddress # key # (pasByteStr # pat 0 locationFields) # external
                              ]
                          )
                          $ \payload ->
                            -- WithdrawalPayload { event, refund_address, refund_datum }
                            pconstr payload $ \payloadTag payloadFields ->
                              pguard (payloadTag #== 1) $
                                pnonEmpty payloadFields $ \event afterEvent ->
                                  -- WithdrawalEvent { id, info }
                                  pnonEmpty (pconstrFields event) $ \idD afterId ->
                                    plet (pat 0 afterId) $ \info ->
                                      -- The order holds exactly its lovelace and the
                                      -- NFT. L3: the Ada entry is first.
                                      pnonEmpty (pasMap # value) $ \ada afterAda ->
                                        pnonEmpty afterAda $ \nft afterNft ->
                                          pnoMore afterNft $
                                            pguard (punpair nft (\nftPolicy names -> pasByteStr # nftPolicy #== policy #&& pisSingleToken # key # 1 # (pasMap # names))) $
                                              plet (padaOf ada) $ \locked ->
                                                poutput (pforce (punsafeBuiltin PLC.IndexArray) # outputsArr # (pasInt # fundsD)) $ \address outValue datum referenceScript ->
                                                  pguard (pnoReferenceScript referenceScript) $
                                                    plet (pforce (punsafeBuiltin PLC.IndexArray) # rootsArr # (pasInt # blockD)) $ \root ->
                                                      plet (pasList # proofD) $ \steps ->
                                                        plet (pserialiseData # idD) $ \idBytes ->
                                                          pconstr purpose $ \purposeTag purposeFields ->
                                                            pcaseInt
                                                              purposeTag
                                                              [ -- DirectPayout, exactly `Constr 0 []`: kept
                                                                -- shape (see `Args`). WithdrawalInfo { body, .. },
                                                                -- WithdrawalBody { l2_outref, l2_owner,
                                                                --   l2_value, l1_address, l1_datum }
                                                                pnoMore purposeFields $
                                                                pats [2, 3, 4] (pconstrFields (pat 0 (pconstrFields info))) $ \case
                                                                  [l2Value, l1Address, l1Datum] ->
                                                                    pguard
                                                                      ( address #== l1Address
                                                                          #&& datum #== l1Datum
                                                                          #&& (outValue #== l2Value #|| outValue #== pcanonical # l2Value)
                                                                          #&& pmpfHas # root # idBytes # (pserialiseData # info) # steps
                                                                      )
                                                                      -- L3: the Ada entry is first.
                                                                      $ pnonEmpty (pasMap # outValue)
                                                                      $ \outAda targetTokens ->
                                                                        plet (padaOf outAda) $ \target ->
                                                                          pguard (locked #<= target) $
                                                                            paddTokens targetTokens hasTokens accTokens $ \hasTokens' accTokens' ->
                                                                              self
                                                                                # rest
                                                                                # itemsRest
                                                                                # (accAda + target - locked)
                                                                                # hasTokens'
                                                                                # accTokens'
                                                                                # k
                                                                  _ -> perror
                                                              , -- RefundInvalid { validity }
                                                                pnonEmpty purposeFields $ \validity _ ->
                                                                  pats [0, 1] afterEvent $ \case
                                                                    [refundAddress, refundDatum] ->
                                                                      pnonEmpty (pconstrFields info) $ \body afterBody ->
                                                                        pnonEmpty afterBody $ \signature _ ->
                                                                          pguard
                                                                            ( -- Not `WithdrawalIsValid` (constructor 0).
                                                                              pconstr validity (\tag _ -> tag #/= 0)
                                                                                #&& address #== refundAddress
                                                                                #&& datum #== refundDatum
                                                                                -- `build_value_data(locked, [])`, compared by
                                                                                -- its parts: L3, the Ada entry is first; L6,
                                                                                -- an output's lovelace is positive.
                                                                                #&& pnonEmpty (pasMap # outValue) (\outAda more -> pisEmpty more #&& padaOf outAda #== locked)
                                                                                #&& pmpfHas
                                                                                  # root
                                                                                  # idBytes
                                                                                  # (pserialiseData # (pconstrData # 0 # pdataList [body, signature, validity]))
                                                                                  # steps
                                                                            )
                                                                            $ self # rest # itemsRest # accAda # hasTokens # accTokens # k
                                                                    _ -> perror
                                                              ]
                    _ -> perror

{- | @open_external_payload_data@: the reference input named by
@Some(index)@ sits at the retention address with no reference script, and its
inline datum names the node's key and hashes to the facts' storage hash.
Passes the retained payload on.

L2: a reference input is never also spent, which is what
@any_input_outref_equals@ refuses. The datum is pinned by its whole hash, so
it is read by position.
-}
pexternalPayload :: Term s (PBuiltinList PData :--> PData :--> PByteString :--> PByteString :--> PData :--> PData)
pexternalPayload = phoistAcyclic $ plam $ \refs retentionAddress key expectedHash external ->
  pconstr external $ \tag fields ->
    pguard (tag #== 0) $
      plet (pasInt # pat 0 fields) $ \index ->
        pinput (pindexFrom0 index refs) $ \_ output ->
          poutput output $ \address _ datum referenceScript ->
            pguard (address #== retentionAddress #&& pnoReferenceScript referenceScript) $
              plet (pinlineDatum datum) $ \raw ->
                -- EventData { event_key, event_payload, reclaim_auth }
                pnonEmpty (pconstrFields raw) $ \eventKey afterKey ->
                  pguard (pasByteStr # eventKey #== key #&& pblake2b_256 # (pserialiseData # raw) #== expectedHash) $
                    pat 0 afterKey

{- | @canonical_target@ of a @DirectPayout@: @assets.from_asset_list@ of the
withdrawal's L2 value, as @Data@. The policies are inserted in order, a
repeated policy failing, as @dict.insert_with@ with @expect_no_duplicate@
does. Each policy's assets are kept as they are: @from_ascending_pairs_with@
refuses assets out of order, zero or empty, and the result is only ever
compared with a ledger output's value, whose assets are none of those (L4,
L5), so either way the payout is refused.
-}
pcanonical :: Term s (PData :--> PData)
pcanonical = phoistAcyclic $ plam $ \value ->
  pmapData
    # ( ( pfix $ \self -> plam $ \entries ->
            pcaseList entries pnilPairs $ \entry rest -> pinsertPolicy # entry # (self # rest)
        )
          # (pasMap # value)
      )

pinsertPolicy :: Term s (PBuiltinPair PData PData :--> Entries :--> Entries)
pinsertPolicy = phoistAcyclic $ pfix $ \self -> plam $ \entry sorted ->
  pcaseList sorted (pconsBuiltin # entry # pnilPairs) $ \first rest ->
    punpair entry $ \keyD _ ->
      punpair first $ \firstKeyD _ ->
        plet (pasByteStr # keyD) $ \key ->
          plet (pasByteStr # firstKeyD) $ \firstKey ->
            pif
              (key #< firstKey)
              (pconsBuiltin # entry # sorted)
              (pguardNot (key #== firstKey) (pconsBuiltin # first # (self # entry # rest)))

-- Block proofs (verify_block_proofs_data, mmr.verify_withdrawals_block_proof_data) ---

{- | @verify_block_proofs_data@: every witness's block is a leaf of the
confirmed MMR, and its withdrawals root is the counted root of its PHAS root
and count. Returns the PHAS roots in order. The witness and the block proof
are read by position.
-}
pverifyBlocks :: Term s (PByteString :--> PBuiltinList PData :--> PBuiltinList PByteString)
pverifyBlocks = phoistAcyclic $ plam $ \mmrRoot ->
  pfix $ \self -> plam $ \witnesses ->
    pcaseList witnesses (pconstant []) $ \witness rest ->
      -- WithdrawalBlockWitness { block_proof, phas_root, count }: constructor
      -- 0 with exactly three fields, kept shape (see `Args`).
      precordExactly 0 3 witness $ \case
        [blockProof, phasD, countD] ->
          -- EventBlockProof { withdrawals_root, forced_transactions_root,
          --   path_bits, siblings, prefix_peaks, tail_bag }: constructor 0 with
          --   exactly six fields, kept shape (see `Args`).
          precordExactly 0 6 blockProof $ \case
            [withdrawalsD, forcedD, bitsD, siblingsD, prefixD, tailD] ->
              plet (pasByteStr # withdrawalsD) $ \withdrawalsRoot ->
                plet (pasByteStr # phasD) $ \phasRoot ->
                  pguard
                    ( plengthBS # withdrawalsRoot #== 32
                        #&& pfoldPeaks
                          # (pasList # prefixD)
                          # pbagStep (pclimb # pleafHash withdrawalsRoot (pasByteStr # forcedD) # (pasInt # bitsD) # (pasList # siblingsD)) (pasByteStr # tailD)
                          #== mmrRoot
                        #&& plengthBS # phasRoot #== 32
                        #&& 0 #< pasInt # countD
                        #&& withdrawalsRoot #== pblake2b_256 # (pconstant withdrawalsDomainPrefix #<> (phasRoot #<> (pserialiseData # countD)))
                    )
                    $ pconsBuiltin # phasRoot # (self # rest)
            _ -> perror
        _ -> perror

-- | @counted_root_tag <> cbor.serialise(WithdrawalsRootDomain)@.
withdrawalsDomainPrefix :: ByteString
withdrawalsDomainPrefix = "MidgardRootCountV1\xd8\x79\x80"

pleafHash :: Term s PByteString -> Term s PByteString -> Term s PByteString
pleafHash withdrawals forced = pblake2b_256 # (pconsByte # 0 # (withdrawals #<> forced))

pnodeHash :: Term s PByteString -> Term s PByteString -> Term s PByteString
pnodeHash left right = pblake2b_256 # (pconsByte # 1 # (left #<> right))

pbagStep :: Term s PByteString -> Term s PByteString -> Term s PByteString
pbagStep peak tailBag = pblake2b_256 # (pconsByte # 2 # (peak #<> tailBag))

{- | @climb_merkle_data@. @/@ is floor division, so a negative path never
reaches zero.
-}
pclimb :: Term s (PByteString :--> PInteger :--> PBuiltinList PData :--> PByteString)
pclimb = phoistAcyclic $ pfix $ \self -> plam $ \node bits siblings ->
  pcaseList siblings (pguard (bits #== 0) node) $ \siblingD rest ->
    plet (pdiv # bits # 2) $ \half ->
      plet (pasByteStr # siblingD) $ \sibling ->
        self # pif (half + half #== bits) (pnodeHash node sibling) (pnodeHash sibling node) # half # rest

-- | @fold_prefix_peaks_data@.
pfoldPeaks :: Term s (PBuiltinList PData :--> PByteString :--> PByteString)
pfoldPeaks = phoistAcyclic $ pfix $ \self -> plam $ \peaks acc ->
  pcaseList peaks acc $ \peak rest -> pbagStep (pasByteStr # peak) (self # rest # acc)

-- Merkle Patricia Forestry inclusion (lib/midgard/common/mpf-fast.ak) -------------
--
-- Shares the bit-exact merkle_16, sparse_merkle_16, suffix and nibble primitives
-- of "Midgard.Lib.Mpf" while keeping the exact shape checks (Neighbor constructor
-- 0) and out-of-range fork nibble parity semantics of @mpf-fast.ak@.

-- | @has_data_checked_root@.
pmpfHas :: Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pmpfHas = phoistAcyclic $ plam $ \root key value steps ->
  plet (pblake2b_256 # key) $ \path ->
    plet (pblake2b_256 # value) $ \valueHash ->
      pmpfWalk # path # valueHash # pconstant False # 0 # steps #== root

-- | @do_including_step@ over @(odd, byteIndex)@ cursor using "Midgard.Lib.Mpf".
pmpfWalk :: Term s (PByteString :--> PByteString :--> PBool :--> PInteger :--> PBuiltinList PData :--> PByteString)
pmpfWalk = phoistAcyclic $ pfix $ \self -> plam $ \path valueHash odd q steps ->
  pcaseList steps (Mpf.pcombine (Mpf.psuffix path odd q) valueHash) $ \step rest ->
    pconstr step $ \tag fields ->
      pnonEmpty fields $ \skipD afterSkip ->
        plet (pasInt # skipD) $ \skip ->
          plet
            ( plam $ \prefix bodd bq ->
                plet (pif bodd (self # path # valueHash # pconstant False # (bq + 1) # rest) (self # path # valueHash # pconstant True # bq # rest)) $ \childRoot ->
                  plet (Mpf.pnibbleAt path bodd bq) $ \branch ->
                    Mpf.pcombine prefix $
                      pcaseInt
                        tag
                        [ -- Branch
                          plet (pasByteStr # pat 0 afterSkip) $ \neighbors ->
                            Mpf.pmerkle16Bits
                              # (Mpf.pbits # branch)
                              # childRoot
                              # (psliceBS # 0 # 32 # neighbors)
                              # (psliceBS # 32 # 32 # neighbors)
                              # (psliceBS # 64 # 32 # neighbors)
                              # (psliceBS # 96 # 32 # neighbors)
                        , -- Fork
                          -- Neighbor, constructor 0: kept shape (see `Args`).
                          pats [0, 1, 2] (pfieldsOf 0 (pat 0 afterSkip)) $ \case
                            [nibbleD, prefixD, rootD] ->
                              plet (pasInt # nibbleD) $ \neighborNibble ->
                                -- Out-of-range fork nibbles diverge at level 3 (me3 /= nb3)
                                -- with lower 3 bits equal to `neighborNibble mod 8`; mapping
                                -- them onto the opposite half preserves `mpf-fast.ak` bit-for-bit.
                                plet
                                  ( pif
                                      (0 #<= neighborNibble #&& neighborNibble #< 16)
                                      neighborNibble
                                      (pmod # neighborNibble # 8 + pif (branch #< 8) 8 0)
                                  )
                                  $ \effNibble ->
                                    Mpf.psparse16
                                      # branch
                                      # childRoot
                                      # effNibble
                                      # Mpf.pcombine (pasByteStr # prefixD) (pasByteStr # rootD)
                            _ -> perror
                        , -- Leaf
                          pats [0, 1] afterSkip $ \case
                            [neighborKeyD, neighborValueD] ->
                              plet (pasByteStr # neighborKeyD) $ \neighborKey ->
                                Mpf.psparse16
                                  # branch
                                  # childRoot
                                  # Mpf.pnibbleAt neighborKey bodd bq
                                  # Mpf.pcombine
                                    (pif bodd (Mpf.psuffixEven neighborKey (bq + 1)) (Mpf.psuffixOdd neighborKey bq))
                                    (pasByteStr # neighborValueD)
                            _ -> perror
                        ]
            )
            $ \at ->
              pif
                (skip #== 0)
                (at # mempty # odd # q)
                ( pguard (0 #< skip) $
                    plet (pif odd (q + q + 1) (q + q) + skip) $ \nextCursor ->
                      at # (Mpf.pnibbles # path # odd # q # skip) # (pmod # nextCursor # 2 #== 1) # (pquot # nextCursor # 2)
                )

-- Referenced state ------------------------------------------------------------------

{- | The fields of the hub oracle datum in the reference input at the index
(@value_data.hub_oracle_fields@): the input sits at @Script(hub_oracle)@, its
value apart from Ada is the one hub oracle token, and its datum is inline with
constructor 0. A negative index fails, as @at_8x@ does. The same as the
reserve observer's.
-}
phubFields :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PData)
phubFields = phoistAcyclic $ plam $ \hubOracle refs index ->
  pinput (pindexFrom0 index refs) $ \_ hub ->
    poutput hub $ \address value datum _ ->
      pguard
        ( pscriptHashOf address #== hubOracle
            -- L3: the Ada entry is first; L4, L5: the rest compared by entries.
            #&& pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # hubOracle # pconstant "MIDGARD_HUB_ORACLE" # rest)
        )
        $ pconstr (pinlineDatum datum)
        $ \tag hubFields -> pguard (tag #== 0) hubFields

{- | The fields of the confirmed state in the reference input at the index
(@confirmed_state_fields_from_4@ without the drop): its value apart from Ada
is the one confirmed-state token of the state queue, and its inline datum is a
list root. The element and the state are read by position; the root's
constructor is required. A negative index fails.
-}
pconfirmedState :: Term s (PBuiltinList PData :--> PByteString :--> PInteger :--> PBuiltinList PData)
pconfirmedState = phoistAcyclic $ plam $ \refs stateQueue index ->
  pinput (pindexFrom0 index refs) $ \_ output ->
    poutput output $ \_ value datum _ ->
      pguard (pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # stateQueue # pconstant "MIDGARD_CONFIRMED_STATE" # rest)) $
        -- Element { data: Root { data } (constructor 0), link }
        pconstr (pat 0 (pconstrFields (pinlineDatum datum))) $ \tag fields ->
          pguard (tag #== 0) (pconstrFields (pat 0 fields))

{- | @value_data.has_zero_withdrawal@ as a test: the script credential
withdraws exactly zero. L8: script credentials come first, so the walk stops
at the first key.
-}
phasZeroWithdrawal :: Term s (PByteString :--> Entries :--> PBool)
phasZeroWithdrawal = phoistAcyclic $ pfix $ \self -> plam $ \wanted withdrawals ->
  pcaseList withdrawals (pconstant False) $ \entry rest ->
    punpair entry $ \credential amount ->
      pconstr credential $ \tag fields ->
        pcaseInt
          tag
          [ pconstant False
          , pif (pasByteStr # pat 0 fields #== wanted) (pasInt # amount #== 0) (self # wanted # rest)
          ]

-- Value arithmetic (PV11 BuiltinValue) ------------------------------------------

-- | @build_value_data@: the Ada entry, when not zero, then the tokens.
pbuildValue :: Term s (PInteger :--> PBool :--> PBuiltinValue :--> PData)
pbuildValue = phoistAcyclic $ plam $ \ada hasTokens tokens ->
  pif
    hasTokens
    (pvalueData # pif (ada #== 0) tokens (pinsertCoin # pconstant BS.empty # pconstant BS.empty # ada # tokens))
    ( pmapData
        # pif
          (ada #== 0)
          pnilPairs
          (pconsBuiltin # (pmkPairData # pconstant (B BS.empty) # (pmapData # (pconsBuiltin # (pmkPairData # pconstant (B BS.empty) # (piData # ada)) # pnilPairs))) # pnilPairs)
    )

-- | Merge a canonical ledger token tail into the accumulated 'PBuiltinValue'.
-- Skips @unValueData@ / @unionValue@ completely when the item carries Ada only.
paddTokens ::
  Term s Entries ->
  Term s PBool ->
  Term s PBuiltinValue ->
  (Term s PBool -> Term s PBuiltinValue -> Term s r) ->
  Term s r
paddTokens tokens hasTokens acc k =
  pcaseList
    tokens
    (k hasTokens acc)
    ( \_ _ ->
        plet (punValueData # (pmapData # tokens)) $ \bv ->
          k (pconstant True) (pif hasTokens (punionValue # acc # bv) bv)
    )

-- Builtins without a wrapper -------------------------------------------------------
-- Candidates for the shared library (Reserve and StateQueueYields.Merge have
-- some of the same).

pdataList :: [Term s PData] -> Term s (PBuiltinList PData)
pdataList = foldr (\x xs -> pconsBuiltin # x # xs) (punsafeBuiltin PLC.MkNilData # pconstant @PUnit ())

pconstrData :: Term s (PInteger :--> PBuiltinList PData :--> PData)
pconstrData = punsafeBuiltin PLC.ConstrData

pmkPairData :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPairData = punsafeBuiltin PLC.MkPairData

piData :: Term s (PInteger :--> PData)
piData = punsafeBuiltin PLC.IData

pwriteBits :: Term s (PByteString :--> PBuiltinList PInteger :--> PBool :--> PByteString)
pwriteBits = punsafeBuiltin PLC.WriteBits

pcountSetBits :: Term s (PByteString :--> PInteger)
pcountSetBits = punsafeBuiltin PLC.CountSetBits

preplicateByte :: Term s (PInteger :--> PInteger :--> PByteString)
preplicateByte = punsafeBuiltin PLC.ReplicateByte
