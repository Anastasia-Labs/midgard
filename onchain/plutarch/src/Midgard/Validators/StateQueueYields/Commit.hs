{- | Port of the @commit@ validator of
@onchain/aiken/validators/state-queue-yields.ak@: the block-commit yield.

The state queue's minting policy requires this script's zero withdrawal under
@CommitBlockHeader@; this script reads that redeemer and validates the commit
(@validate_commit_block_header_v1@ in @onchain/aiken/validators/state-queue.ak@).
-}
module Midgard.Validators.StateQueueYields.Commit (stateQueueYieldsCommit) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pnoReferenceScript,
  poutput,
  pquantityIn,
  prewardingRedeemer,
  pscriptContext,
  psignedBy,
  ptokens,
  pzeroWithdrawalOf,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pdropList,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  pnoMore,
  pnonEmpty,
  punpair,
  pwrapsBytes,
  (#&&),
 )
import Midgard.Lib.Hub (preferencesIdle)
import Midgard.Lib.Interval (pclosedUpperBound)
import Plutarch.Builtin.Crypto (pblake2b_224)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Profile constants -----------------------------------------------------------

-- | @env.empty_merkle_tree_root@ (@onchain/aiken/env/preprod-testing.ak@).
emptyMerkleTreeRoot :: Term s PByteString
emptyMerkleTreeRoot = phexByteStr "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8"

-- Library constants -----------------------------------------------------------

-- | @state_queue.max_commit_blocks@
maxCommitBlocks :: Term s PInteger
maxCommitBlocks = 20

-- | @commit_header_int_exclusive_bound_v1@, 2^64.
headerIntBound :: Term s PInteger
headerIntBound = pconstant 18_446_744_073_709_551_616

blockPrefix :: Term s PByteString
blockPrefix = pconstant "MBLC"

{- | @state_queue_yields.commit.withdraw@. Any other purpose fails.

Parameters, in blueprint order: @state_queue_policy_id@,
@hub_oracle_script_hash@, @correction_lock_script_hash@,
@active_operators_policy_id@, @scheduler_script_hash@,
@da_verifier_script_hash@, @l1_slot_config@ (@L1SlotConfigV1@, read by
position).

The handler's own redeemer (@YieldRedeemerV1@, no fields) is not read (D1).
-}
stateQueueYieldsCommit ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
stateQueueYieldsCommit env = plam $ \sqD hubD lockD aoD schedD dvD slotD ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , pcommit
          env
          (pasByteStr # sqD)
          (pasByteStr # hubD)
          (pasByteStr # lockD)
          (pasByteStr # aoD)
          (pasByteStr # schedD)
          (pasByteStr # dvD)
          slotD
          tx
      ]

pcommit ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pcommit env sqPolicy hubPolicy lockScript aoPolicy schedPolicy dvScript slotConfig tx =
  pats [0, 1, 2, 4, 6, 7, 8, 9] tx $ \case
    [inputsD, refsD, outputsD, mintD, withdrawalsD, rangeD, signatoriesD, redeemersD] ->
      plet sqPolicy $ \own ->
        -- `get_unique_mint_redeemer`: the first redeemer of `Mint(own)`.
        pnonEmpty (pfromMintRedeemer # own # (pasMap # redeemersD)) $ \mintEntry afterMint ->
          punpair mintEntry $ \_ commitRedeemer ->
            pconstr commitRedeemer $ \arm fields ->
              -- CommitBlockHeader is constructor 2 of `state_queue.MintRedeemer`.
              -- Its fields are read by position; `yield_to_ref_input_index`
              -- (field 0) is the minting policy's and is not read here (C3).
              pguard (arm #== 2) $
                pfieldsN 6 fields $ \case
                  [_, newIndexD, continuedIndexD, operatorD, schedIndexD, aoIndexD] -> \afterFields ->
                   -- Exactly six fields, their kinds fixed by the reads: the
                   -- replica decodes this redeemer strictly, and a commit it
                   -- cannot decode leaves its queue view unhealthy (PORT-STATE,
                   -- Shape checks kept).
                   pnoMore afterFields $
                    plet (pasByteStr # operatorD) $ \operator ->
                      plet (pasList # refsD) $ \refs ->
                        pguard (psignedBy # operator # (pasList # signatoriesD)) $
                          -- `commit_block_header_operator_is_legitimate_v1`'s
                          -- `scheduled == operator`, made once here rather than
                          -- for the first new block: an accepted commit has one.
                          pguard (pscheduledOperator schedPolicy refs (pasInt # schedIndexD) #== operator) $
                            pguard (pactiveOperator aoPolicy refs (pasInt # aoIndexD) operator) $
                              pguard (preferencesIdle # hubPolicy # lockScript # refs) $
                                pguard (pzeroWithdrawalOf # dvScript # (pasMap # withdrawalsD)) $
                                  -- L10: rewarding redeemers come after every minting
                                  -- redeemer, so the search goes on from the mint entry.
                                  plet (pasList # (prewardingRedeemer # dvScript # afterMint)) $ \proofs ->
                                    -- The first block's commit time; an accepted commit
                                    -- has one, so the range is read here.
                                    plet (pclosedUpperBound env.maxValidityRangeLength rangeD) $ \upper ->
                                      pats [0, 1, 2] (pconstrFields slotConfig) $ \case
                                        [zeroTimeD, zeroSlotD, slotLengthD] ->
                                          plet (pasInt # zeroTimeD) $ \zeroTime ->
                                            plet (pasInt # zeroSlotD) $ \zeroSlot ->
                                              plet (pasInt # slotLengthD) $ \slotLength ->
                                                pappend
                                                  Commit
                                                    { own
                                                    , operator
                                                    , upper
                                                    , zeroTime
                                                    , zeroSlot
                                                    , slotLength
                                                    , minted = ptokens # own # (pasMap # mintD)
                                                    , expectedNetworkId = env.expectedNetworkId
                                                    }
                                                  (pasList # inputsD)
                                                  (pasList # outputsD)
                                                  (pasInt # newIndexD)
                                                  (pasInt # continuedIndexD)
                                                  proofs
                                        _ -> perror
                  _ -> const perror
    _ -> perror

-- | What every appended block is checked against.
data Commit s = Commit
  { own :: Term s PByteString
  , operator :: Term s PByteString
  , upper :: Term s PInteger
  , zeroTime :: Term s PInteger
  , zeroSlot :: Term s PInteger
  , slotLength :: Term s PInteger
  , minted :: Term s (PBuiltinList (PBuiltinPair PData PData))
  , expectedNetworkId :: Integer
  }

{- | The anchor, its continuation and the chain of new blocks
(@validate_singular_authentic_input@ through @validate_appended_nodes@).
-}
pappend ::
  Commit s ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pappend c inputs outputs newIndex continuedIndex proofs =
  -- `validate_singular_authentic_input`: exactly one input whose value apart
  -- from Ada is exactly one policy, the own one.
  pnonEmpty (pfindElementInput # c.own # inputs) $ \anchorInput afterAnchor ->
    pguard (pnoElementInput # c.own # afterAnchor) $
      panchor anchorInput $ \anchorAddress anchorName anchorData ->
        pelement c.own (pindexFrom0 continuedIndex outputs) $ \address name elementData firstLink ->
          -- Both addresses are built by the ledger (an output and the spent
          -- anchor): compared whole, as Aiken does, which costs less than
          -- by parts (PORT-STATE, cost consequence 5).
          pguard (address #== anchorAddress) $
            pguard (name #== anchorName) $
              -- `data == anchor_data`: the whole element data, compared as Data.
              pguard (elementData #== anchorData) $
                pguard (0 #<= newIndex) $
                  pnonEmpty (pconstrFields address) $ \credential _ ->
                    pconstr credential $ \credentialTag credentialFields ->
                      plet (pasByteStr # pat 0 credentialFields) $ \credentialHash ->
                        plet (pblocks c credentialTag credentialHash) $ \blocks ->
                          pcarried name elementData $ \prevHash prevUtxos prevEnd ->
                            blocks
                              # (pdropList # newIndex # outputs)
                              # firstLink
                              # proofs
                              # pnil
                              # 0
                              # prevHash
                              # prevUtxos
                              # prevEnd
                              # 0

{- | What the first new block must carry over from the anchor's data: the
header hash, ledger root and end time of the confirmed state (a root anchor)
or of the previous block (a node anchor).

Only those are read, by position. Aiken casts the whole payload
(@expect confirmed: ConfirmedState = raw@, @expect previous: StateQueueNode =
raw@); no such check is made here. The anchor holds the queue's token, so its
datum was written under the queue's policy, and each arm that writes an
element checks what it writes: 'pblocks' below for a new block, and the
continuation of an anchor must equal the anchor it continues.
-}
pcarried ::
  Term s PByteString ->
  Term s PData ->
  (Term s PByteString -> Term s PByteString -> Term s PInteger -> Term s PUnit) ->
  Term s PUnit
pcarried name elementData k =
  pconstr elementData $ \tag fields ->
    plet (pconstrFields (pat 0 fields)) $ \payload ->
      pcaseInt
        tag
        [ -- Root: `ConfirmedState` fields 0 (header_hash), 2 (utxo_root) and
          -- 4 (end_time).
          pguard (name #== pconstant "MIDGARD_CONFIRMED_STATE") $
            pats [0, 2, 4] payload $ \case
              [headerHashD, utxoRootD, endD] ->
                k (pasByteStr # headerHashD) (pasByteStr # utxoRootD) (pasInt # endD)
              _ -> perror
        , -- Node: the previous block's header is field 0 of the node; its
          -- fields 1 (utxos_root) and 17 (end_time).
          pguard (psliceBS # 0 # 4 # name #== blockPrefix) $
            pats [1, 17] (pconstrFields (pat 0 payload)) $ \case
              [utxosRootD, endD] ->
                k (psliceBS # 4 # (plengthBS # name - 4) # name) (pasByteStr # utxosRootD) (pasInt # endD)
              _ -> perror
        ]

{- | The new blocks, from the output at @new_block_output_index@ on, one per
DA proof (@validate_appended_nodes@). Arguments: the remaining outputs, the
link that must name the next block, the remaining proofs, the asset names of
the blocks so far, their count, and the previous block's header hash, ledger
root, end time and slot.
-}
pblocks ::
  Commit s ->
  Term s PInteger ->
  Term s PByteString ->
  Term
    s
    ( PBuiltinList PData
        :--> PData
        :--> PBuiltinList PData
        :--> PBuiltinList PByteString
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PUnit
    )
pblocks c credentialTag credentialHash =
  pfix $ \self -> plam $ \outputs next proofs names count prevHash prevUtxos prevEnd prevSlot ->
    pcaseList
      proofs
      ( pguard (0 #< count) $
          pguard (pisNone # next) $
            pcheck (pmintIsExactly # names # count # c.minted)
      )
      $ \proof rest ->
        pguard (count #< maxCommitBlocks) $
          pnonEmpty outputs $ \output remaining ->
            pelement c.own output $ \address name elementData link ->
              -- `addr.payment_credential == credential`, by its parts.
              pguard
                ( pconstr (pat 0 (pconstrFields address)) $ \tag fields ->
                    tag #== credentialTag #&& pasByteStr # pat 0 fields #== credentialHash
                )
                $ pconstr elementData
                $ \dataTag dataFields ->
                  -- `Node { data: raw }`
                  pguard (dataTag #== 1) $
                    pnonEmpty dataFields $ \raw afterRaw ->
                      pnoMore afterRaw $
                        -- `expect node: StateQueueNode = raw`. This datum is
                        -- written here and every later reader of the queue
                        -- casts it in full (`get_node_info`,
                        -- lib/midgard/state-queue.ak:340), so a block of another
                        -- shape could be neither merged, removed nor proven
                        -- fraudulent: one commit would halt the queue.
                        pconstr raw $ \nodeTag nodeFields ->
                          pguard (nodeTag #== 0) $
                            pfieldsN 5 nodeFields $ \case
                              [headerD, blockTimeD, commitmentD, challengeD, fraudD] -> \afterNode ->
                                pnoMore afterNode $
                                  pguard (pisNone # fraudD) $
                                    pguard (pisNone # challengeD) $
                                      -- The header is hashed as received.
                                      plet (pblake2b_224 # (pserialiseData # headerD)) $ \hash ->
                                        pguard (pwrapsBytes # hash # next) $
                                          plet (blockPrefix <> hash) $ \blockName ->
                                            pguard (name #== blockName) $
                                              pnonEmpty (pconstrFields proof) $ \proofHash afterProofHash ->
                                                pguard (pasByteStr # proofHash #== hash) $
                                                  plet (pasByteStr # commitmentD) $ \commitment ->
                                                    pguard (pasByteStr # pat 0 afterProofHash #== commitment) $
                                                      pheader headerD $ \h ->
                                                        plet (pasInt # blockTimeD) $ \blockTime ->
                                                          pguard (pheaderIsValid c.expectedNetworkId h) $
                                                            pguard (h.prevHeaderHash #== prevHash) $
                                                              pguard (h.prevUtxosRoot #== prevUtxos) $
                                                                pguard (h.startTime #== prevEnd) $
                                                                  -- A continuation's operator equals its
                                                                  -- parent's, so every block's equals the
                                                                  -- first's, which is the redeemer's.
                                                                  pguard (h.operatorVkey #== c.operator) $
                                                                    -- Every block's time is the first's,
                                                                    -- which is the commit's upper bound.
                                                                    pguard (blockTime #== c.upper) $
                                                                      pguard
                                                                        ( pif
                                                                            (count #== 0)
                                                                            (pfirstBlockTime c h blockTime)
                                                                            (pcontinuationTime h blockTime prevSlot)
                                                                        )
                                                                        $ self
                                                                          # remaining
                                                                          # link
                                                                          # rest
                                                                          # (pcons # blockName # names)
                                                                          # (count + 1)
                                                                          # hash
                                                                          # h.utxosRoot
                                                                          # h.endTime
                                                                          # h.blockSlot
                              _ -> const perror

{- | @commit_bound_header_time_is_valid@ of the first block, less
@block_time == upper@, which the caller checks.
-}
pfirstBlockTime :: Commit s -> Header s -> Term s PInteger -> Term s PBool
pfirstBlockTime c h blockTime =
  h.startTime #< h.endTime
    #&& h.endTime #<= blockTime
    #&& pif (h.l2Count #== 0) (pconstant True) (h.endTime #== blockTime)
    #&& c.zeroTime + (h.blockSlot - c.zeroSlot) * c.slotLength + c.slotLength - 1 #== blockTime

{- | A continuation covers @(T, T]@ at the first block's slot and carries only
normal L2 transactions.
-}
pcontinuationTime :: Header s -> Term s PInteger -> Term s PInteger -> Term s PBool
pcontinuationTime h blockTime prevSlot =
  h.blockSlot #== prevSlot
    #&& h.startTime #== blockTime
    #&& h.endTime #== blockTime
    #&& h.totalEventCount #== h.l2Count

{- | @header_v1_is_valid@, @total_event_count > 0@ and
@commit_block_header_width_is_bounded_v1@.
-}
pheaderIsValid :: Integer -> Header s -> Term s PBool
pheaderIsValid expectedNetId h =
  plet (h.withdrawalCount + h.forcedCount + h.l2Count + h.depositCount) $ \events ->
    h.protocolVersion #== 1
      #&& h.networkId #== pconstant expectedNetId
      #&& pinWord # h.minFeeA
      #&& pinWord # h.minFeeB
      #&& pinWord # h.totalFees
      #&& pif (h.totalFees #== 0) (pconstant True) (pif (0 #< h.l2Count) (pconstant True) (0 #< h.forcedCount))
      #&& prootMatchesCount # h.withdrawalsRoot # h.withdrawalCount
      #&& prootMatchesCount # h.transactionsRoot # h.l2Count
      #&& prootMatchesCount # h.depositsRoot # h.depositCount
      #&& prootMatchesCount # h.forcedRoot # h.forcedCount
      #&& h.withdrawalCount #<= 10_000
      #&& h.forcedCount #<= 10_000
      #&& h.l2Count #<= 150_000
      #&& h.depositCount #<= 10_000
      #&& h.totalEventCount #== events
      #&& h.stepCount #== events
      #&& 0 #< events
      -- With a positive count, `root_matches_count_v1` is a non-empty 32-byte root.
      #&& pcountedRoot # h.traceRoot
      #&& pcountedRoot # h.eventToStepRoot
      #&& h.validationTracesRoot #== emptyMerkleTreeRoot
      #&& h.validationTraceCount #== 0
      #&& plengthBS # h.utxosRoot #== 32

-- | @0 <= x < 2^64@.
pinWord :: Term s (PInteger :--> PBool)
pinWord = phoistAcyclic $ plam $ \x -> 0 #<= x #&& x #< headerIntBound

-- | @root_matches_count_v1@
prootMatchesCount :: Term s (PByteString :--> PInteger :--> PBool)
prootMatchesCount = phoistAcyclic $ plam $ \root count ->
  pif
    (count #== 0)
    (root #== emptyMerkleTreeRoot)
    (0 #< count #&& pcountedRoot # root)

pcountedRoot :: Term s (PByteString :--> PBool)
pcountedRoot = phoistAcyclic $ plam $ \root ->
  pinvert (root #== emptyMerkleTreeRoot) #&& plengthBS # root #== 32

{- | The block names minted under the own policy are exactly the new blocks':
each minted name has quantity one and is a new block's, and there are as many
as blocks. L7: minted names are distinct (docs/ledger-invariants.md), so this
is a one-to-one match, which is what Aiken's @dict.pop@ of each block's name
followed by @dict.is_empty@ checks.
-}
pmintIsExactly :: Term s (PBuiltinList PByteString :--> PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pmintIsExactly = phoistAcyclic $ plam $ \names count minted ->
  ( pfix $ \self -> plam $ \remaining seen ->
      pcaseList remaining (seen #== count) $ \entry rest ->
        punpair entry $ \name quantity ->
          pif
            (pasInt # quantity #== 1 #&& pmember # (pasByteStr # name) # names)
            (self # rest # (seen + 1))
            (pconstant False)
  )
    # minted
    # 0

pmember :: Term s (PByteString :--> PBuiltinList PByteString :--> PBool)
pmember = phoistAcyclic $ pfix $ \self -> plam $ \x xs ->
  pcaseList xs (pconstant False) $ \y ys -> pif (y #== x) (pconstant True) (self # x # ys)

-- Reference inputs ------------------------------------------------------------

{- | @scheduler.get_datum@ then @ActiveOperator { operator, .. }@: the
scheduler reference input at the index holds Ada and the scheduler NFT only,
and its inline datum is @ActiveOperator@ (constructor 1). The operator is
returned.
-}
pscheduledOperator :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PInteger -> Term s PByteString
pscheduledOperator schedPolicy refs index =
  pinput (pindexFrom0 index refs) $ \_ scheduler ->
    poutput scheduler $ \_ value datum _ ->
      -- L3: the Ada entry is first, so the rest is the value without it.
      pguard (pnonEmpty (pasMap # value) $ \_ rest -> pisOnlyAsset # schedPolicy # pconstant "MIDGARD_SCHEDULER" # rest) $
        -- Only the constructor and the operator are read; `start_time` and
        -- the field count are the scheduler's to keep.
        pconstr (pinlineDatum datum) $ \tag fields ->
          pguard (tag #== 1) (pasByteStr # pat 0 fields)

{- | The reference input at the index holds exactly one of the operator's
active-operators node NFT (@"MACT" ++ operator@).
-}
pactiveOperator :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PInteger -> Term s PByteString -> Term s PBool
pactiveOperator aoPolicy refs index operator =
  pinput (pindexFrom0 index refs) $ \_ active ->
    pquantityIn # aoPolicy # (pconstant "MACT" <> operator) # pat 1 (pconstrFields active) #== 1

-- Withdrawals and redeemers ---------------------------------------------------

-- | The redeemers from the first of @Mint(policy)@. None fails the script.
pfromMintRedeemer ::
  Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList (PBuiltinPair PData PData))
pfromMintRedeemer = phoistAcyclic $ pfix $ \self -> plam $ \policy redeemers ->
  pnonEmpty redeemers $ \entry rest ->
    punpair entry $ \purpose _ ->
      pconstr purpose $ \tag fields ->
        pif (tag #== 0 #&& pasByteStr # pat 0 fields #== policy) redeemers (self # policy # rest)

-- Linked-list elements --------------------------------------------------------
--
-- The helpers of aiken-design-patterns v1.7.0 `linked_list` and
-- `linked_list/internal` this validator needs, written for its two uses.

{- | Whether an input's value apart from Ada is exactly one policy, the given
one: the candidate shape of @validate_singular_authentic_input_helper@. L3:
the Ada entry is first.
-}
pisElementInput :: Term s (PByteString :--> PData :--> PBool)
pisElementInput = phoistAcyclic $ plam $ \policy input ->
  pnonEmpty (pasMap # pat 1 (pconstrFields (pat 1 (pconstrFields input)))) $ \_ afterAda ->
    pcaseList afterAda (pconstant False) $ \entry more ->
      pif (pisEmpty more) (punpair entry $ \entryPolicy _ -> pasByteStr # entryPolicy #== policy) (pconstant False)

-- | The inputs from the first of the candidate shape. None fails the script.
pfindElementInput :: Term s (PByteString :--> PBuiltinList PData :--> PBuiltinList PData)
pfindElementInput = phoistAcyclic $ pfix $ \self -> plam $ \policy inputs ->
  pnonEmpty inputs $ \input rest -> pif (pisElementInput # policy # input) inputs (self # policy # rest)

pnoElementInput :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoElementInput = phoistAcyclic $ pfix $ \self -> plam $ \policy inputs ->
  pcaseList inputs (pconstant True) $ \input rest ->
    pif (pisElementInput # policy # input) (pconstant False) (self # policy # rest)

{- | The authentic anchor input, whose value the caller found to be Ada and one
policy, the own one: that policy holds one asset of quantity one, the datum is
an inline @Element { data, link }@ and the link is @None@ (the anchor is the
terminal element). Passes its address, asset name and element data on; the
shape of the element data is checked on the continued output, which must
equal it.
-}
panchor :: Term s PData -> (Term s PData -> Term s PByteString -> Term s PData -> Term s PUnit) -> Term s PUnit
panchor input k =
  pinput input $ \_ anchor ->
    poutput anchor $ \address value datum _ ->
      pnonEmpty (pasMap # value) $ \_ afterAda ->
        pnonEmpty afterAda $ \entry _ ->
          punpair entry $ \_ tokens ->
            pnonEmpty (pasMap # tokens) $ \token afterToken ->
              pnoMore afterToken $
                punpair token $ \name quantity ->
                  pguard (pasInt # quantity #== 1) $
                    pconstr (pinlineDatum datum) $ \tag fields ->
                      pguard (tag #== 0) $
                        pnonEmpty fields $ \elementData afterData ->
                          pnonEmpty afterData $ \link afterLink ->
                            pnoMore afterLink $
                              pguard (pisNone # link) $
                                k address (pasByteStr # name) elementData

{- | @authenticate_element_utxo_and_get_info@ of an output, with the
@reference_script == None@ both callers require: the value is Ada and one
asset of the policy with quantity one, and the datum is an inline
@Element { data, link }@. Passes the address, asset name, element data and
link on.

The element's constructor index and field count are checked: the output is a
queue element this transaction writes, and every later reader casts it.
-}
pelement ::
  Term s PByteString ->
  Term s PData ->
  (Term s PData -> Term s PByteString -> Term s PData -> Term s PData -> Term s PUnit) ->
  Term s PUnit
pelement policy output k =
  poutput output $ \address value datum referenceScript ->
    pguard (pnoReferenceScript referenceScript) $
      -- L3: the Ada entry is first.
      pnonEmpty (pasMap # value) $ \_ afterAda ->
        pnonEmpty afterAda $ \entry afterEntry ->
          pnoMore afterEntry $
            punpair entry $ \entryPolicy tokens ->
              pguard (pasByteStr # entryPolicy #== policy) $
                pnonEmpty (pasMap # tokens) $ \token afterToken ->
                  pnoMore afterToken $
                    punpair token $ \name quantity ->
                      pguard (pasInt # quantity #== 1) $
                        pconstr (pinlineDatum datum) $ \tag fields ->
                          pguard (tag #== 0) $
                            pnonEmpty fields $ \elementData afterData ->
                              pnonEmpty afterData $ \link afterLink ->
                                pnoMore afterLink $
                                  k address (pasByteStr # name) elementData link

-- Headers ---------------------------------------------------------------------

-- | The fields of a @HeaderV1@.
data Header s = Header
  { prevUtxosRoot :: Term s PByteString
  , utxosRoot :: Term s PByteString
  , withdrawalsRoot :: Term s PByteString
  , forcedRoot :: Term s PByteString
  , transactionsRoot :: Term s PByteString
  , depositsRoot :: Term s PByteString
  , traceRoot :: Term s PByteString
  , eventToStepRoot :: Term s PByteString
  , validationTracesRoot :: Term s PByteString
  , withdrawalCount :: Term s PInteger
  , forcedCount :: Term s PInteger
  , l2Count :: Term s PInteger
  , depositCount :: Term s PInteger
  , totalEventCount :: Term s PInteger
  , stepCount :: Term s PInteger
  , validationTraceCount :: Term s PInteger
  , startTime :: Term s PInteger
  , endTime :: Term s PInteger
  , blockSlot :: Term s PInteger
  , networkId :: Term s PInteger
  , minFeeA :: Term s PInteger
  , minFeeB :: Term s PInteger
  , totalFees :: Term s PInteger
  , prevHeaderHash :: Term s PByteString
  , operatorVkey :: Term s PByteString
  , protocolVersion :: Term s PInteger
  }

{- | Aiken's cast of a @HeaderV1@: constructor 0, exactly 26 fields, each of
its kind. Every field is converted once, which is what checks its kind.
-}
pheader :: Term s PData -> (Header s -> Term s b) -> Term s b
pheader d k =
  pconstr d $ \tag fields ->
    pguard (tag #== 0) $
      pfieldsN 26 fields $ \fs afterHeader ->
        pnoMore afterHeader $
          pletAll [pasByteStr # (fs !! i) | i <- [0 .. 8] <> [23, 24]] $ \case
            [r0, r1, r2, r3, r4, r5, r6, r7, r8, prevHash, vkey] ->
              pletAll [pasInt # (fs !! i) | i <- [9 .. 22] <> [25]] $ \case
                [c9, c10, c11, c12, c13, c14, c15, start, end, slot, network, feeA, feeB, fees, version] ->
                  k
                    Header
                      { prevUtxosRoot = r0
                      , utxosRoot = r1
                      , withdrawalsRoot = r2
                      , forcedRoot = r3
                      , transactionsRoot = r4
                      , depositsRoot = r5
                      , traceRoot = r6
                      , eventToStepRoot = r7
                      , validationTracesRoot = r8
                      , withdrawalCount = c9
                      , forcedCount = c10
                      , l2Count = c11
                      , depositCount = c12
                      , totalEventCount = c13
                      , stepCount = c14
                      , validationTraceCount = c15
                      , startTime = start
                      , endTime = end
                      , blockSlot = slot
                      , networkId = network
                      , minFeeA = feeA
                      , minFeeB = feeB
                      , totalFees = fees
                      , prevHeaderHash = prevHash
                      , operatorVkey = vkey
                      , protocolVersion = version
                      }
                _ -> perror
            _ -> perror

-- | Binds each term once, in order.
pletAll :: [Term s a] -> ([Term s a] -> Term s b) -> Term s b
pletAll [] k = k []
pletAll (x : xs) k = plet x $ \x' -> pletAll xs (\xs' -> k (x' : xs'))
