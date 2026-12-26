{- | Port of the @merge@ validator of
@onchain/aiken/validators/state-queue-yields.ak@: the withdraw-zero yield of
the state queue's @MergeToConfirmedStateV1@ arm
(@validate_merge_v1@ and @merge_to_confirmed_state@ in
@onchain/aiken/validators/state-queue.ak@).
-}
module Midgard.Validators.StateQueueYields.Merge (stateQueueYieldsMerge) where

import Data.ByteString qualified as BS
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  phasPolicy,
  pindex,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pisSingleToken,
  pmintRedeemer,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  pquantityIn,
  pscriptContext,
  psignedBy,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconsPair,
  pconstr,
  pconstrFields,
  pdropStatic,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  pmapData,
  pnilPairs,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#||),
 )
import Midgard.Lib.Hub (preferencesIdle)
import Midgard.Lib.Interval (plowerBound)
import Midgard.Lib.LinkedList (pexactLinkEq)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Builtin.Value (PBuiltinValue, plookupCoin, punValueData)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- | @env.empty_merkle_tree_root@, the same in every profile.
emptyMerkleTreeRoot :: Term s PByteString
emptyMerkleTreeRoot = phexByteStr "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8"

-- Protocol constants -----------------------------------------------------------

-- | @state_queue.producer_merge_priority_duration_v1@.
producerMergePriorityDurationV1 :: Integer
producerMergePriorityDurationV1 = 300_000

-- | @ledger_state.protocol_version_v1@.
protocolVersionV1 :: Integer
protocolVersionV1 = 1

-- | @MergeToConfirmedStateV1@ in @state_queue.MintRedeemer@.
mergeArm :: Integer
mergeArm = 5

confirmedStateName, blockPrefix, feeNodePrefix :: Term s PByteString
confirmedStateName = pconstant "MIDGARD_CONFIRMED_STATE"
blockPrefix = pconstant "MBLC"
feeNodePrefix = pconstant "MFEE"

{- | @state_queue_yields.merge@, a withdraw handler. Every other purpose fails.

Parameters, in blueprint order: @state_queue_policy_id@,
@hub_oracle_script_hash@, @correction_lock_script_hash@,
@fee_accounts_policy_id@.

The handler's own redeemer (@YieldRedeemerV1@) is not read (D1): the work is
bound to the state queue's mint redeemer, which the state-queue mint policy
also reads.
-}
stateQueueYieldsMerge :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
stateQueueYieldsMerge env = plam $ \sqPolicy hubPolicy lockScript feePolicy ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , pmerge env (pasByteStr # sqPolicy) (pasByteStr # hubPolicy) (pasByteStr # lockScript) (pasByteStr # feePolicy) tx
      ]

pmerge ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pmerge env sqPolicy hubPolicy lockScript feePolicyBytes tx =
  plet sqPolicy $ \sq ->
   plet feePolicyBytes $ \feePolicy ->
    pnonEmpty tx $ \inputsData afterInputs ->
      pnonEmpty afterInputs $ \refsData afterRefs ->
        pnonEmpty afterRefs $ \outputsData afterOutputs ->
          -- afterOutputs: fee, mint, certificates, withdrawals, validity
          -- range, signatories, redeemers, ...
          pnonEmpty (pdropStatic 1 afterOutputs) $ \mintData afterMint ->
            pnonEmpty (pdropStatic 2 afterMint) $ \rangeData afterRange ->
              pnonEmpty afterRange $ \signatoriesData afterSignatories ->
                pnonEmpty afterSignatories $ \redeemersData _ ->
                  plet (pasList # inputsData) $ \inputs ->
                    plet (pasMap # redeemersData) $ \redeemers ->
                      -- `get_unique_mint_redeemer`: the first redeemer of
                      -- Mint(state queue). The mint policy reads its
                      -- constructor and field 0 (C3); this yield the rest.
                      pconstr (pmintRedeemer # sq # redeemers) $ \arm fields ->
                        pguard (arm #== pconstant mergeArm) $
                          pfieldsN 6 fields $ \case
                            [_, indicesData, rootInData, rootOutData, witness, credits] -> \afterFields ->
                             -- Exactly six fields, here and in the witness and
                             -- the credits, their kinds fixed by the reads: the
                             -- replica decodes this redeemer strictly, and a merge
                             -- it cannot decode ends its released-header walk
                             -- (PORT-STATE, Shape checks kept).
                             pnoMore afterFields $
                              pguard (preferencesIdle # hubPolicy # lockScript # (pasList # refsData)) $
                                pmergeToConfirmedState
                                  env
                                  sq
                                  feePolicy
                                  inputs
                                  (pasList # outputsData)
                                  (pasMap # mintData)
                                  redeemers
                                  (pasList # signatoriesData)
                                  rangeData
                                  (pasByteStr # indicesData)
                                  (pasInt # rootInData)
                                  (pasInt # rootOutData)
                                  witness
                                  (pasList # credits)
                            _ -> const perror

pmergeToConfirmedState ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pmergeToConfirmedState env sq feePolicy inputs outputs mint redeemers signatoriesList range indicesBytes rootIndex outIndex witness credits =
  plet indicesBytes $ \indices ->
    plet (plengthBS # indices) $ \size ->
      plet signatoriesList $ \signatories ->
        -- `assets.tokens(mint, own_policy_id)`. The policy is in the mint
        -- field: its mint redeemer was found above, and L10 refuses a
        -- redeemer that points at nothing. So an absent policy is never
        -- reached.
        plet (pmintEntry # sq # mint) $ \mintedEntry ->
          punpair mintedEntry $ \_ mintedTokens ->
            pguard (plengthOf # (pasMap # mintedTokens) #== size) $
              -- Every input holding a queue token is covered: the merged
              -- nodes and the root.
              pguard (pcountHolding # sq # 0 # inputs #== size + 1) $
                -- `builtin.un_value_data` of the minted entry alone, as Aiken
                -- builds it: `[Pair(B(own_policy_id), minted)]`.
                plet (punValueData # (pmapData # (pconsPair # mintedEntry # pnilPairs))) $ \burns ->
                  plet (pforce (punsafeBuiltin PLC.ListToArray) # inputs) $ \inputsArr ->
                    -- `confirmed_state_input_index >= 0`, then the input at it.
                    pinput (pforce (punsafeBuiltin PLC.IndexArray) # inputsArr # rootIndex) $ \_ root ->
                    poutput root $ \rootAddress rootValue rootDatum _ ->
                      pguard (pquantityIn # sq # confirmedStateName # rootValue #== 1) $
                        -- The spent root, read by position: Aiken casts it to
                        -- `Element<ConfirmedState, Data>`; here only its `Root`
                        -- constructor and the fields used are read. The root's
                        -- data is written by `InitV1` and by this arm, which
                        -- fix it exactly, and copied by a commit that appends
                        -- to the root.
                        pnonEmpty (pconstrFields (pinlineDatum rootDatum)) $ \elementData afterData ->
                          plet (pat 0 afterData) $ \rootLink ->
                            pconstr elementData $ \dataTag dataFields ->
                              pguard (dataTag #== 0) $
                                pats [0, 3, 6, 7] (pconstrFields (pat 0 dataFields)) $ \case
                                  [stateHeaderHash, stateStart, stateCount, stateMmr] ->
                                          id
                                            $ pcontinuedRoot sq outputs outIndex rootAddress
                                            $ \continued outLink ->
                                              pconstr witness $ \witnessTag witnessFields ->
                                                plet
                                                  ( pcaseInt
                                                      witnessTag
                                                      [ -- Exactly `Some(MmrAppendWitness { carry_peaks, tail_bag })`.
                                                        pnonEmpty witnessFields $ \appendWitness afterWitness ->
                                                          pnoMore afterWitness $
                                                            pconstr appendWitness $ \appendTag appendFields ->
                                                              pguard (appendTag #== 0) $
                                                                pnonEmpty appendFields $ \peaksData afterPeaks ->
                                                                  pnonEmpty afterPeaks $ \_ afterTailBag ->
                                                                    pnoMore afterTailBag (pasList # peaksData)
                                                      , -- Exactly `None`.
                                                        pnoMore witnessFields pnilData
                                                      ]
                                                  )
                                                  $ \startPeaks ->
                                                    plet (pasInt # stateCount) $ \startCount ->
                                                      plet (plowerBound range) $ \lower ->
                                                        let finish key previous utxos endTime link count peaks totals =
                                                              -- The continued root links to what the
                                                              -- last merged node linked to.
                                                              pguard (pexactLinkEq # outLink # link) $
                                                                plet
                                                                  ( pif
                                                                      (count #== startCount)
                                                                      (pguard (witnessTag #== 1) (pasByteStr # stateMmr))
                                                                      ( pguard (witnessTag #== 0) $
                                                                          pnonEmpty (pdropStatic 1 (pconstrFields (pat 0 witnessFields))) $ \tailBagData _ ->
                                                                            plet (pasByteStr # tailBagData) $ \tailBag ->
                                                                              pguard
                                                                                ( plengthBS # tailBag #== 32
                                                                                    #&& pfoldPeaks # startPeaks # tailBag #== pasByteStr # stateMmr
                                                                                )
                                                                                (pfoldPeaks # peaks # tailBag)
                                                                      )
                                                                  )
                                                                  $ \mmrRoot ->
                                                                    -- `continued == ConfirmedState { .. }` by
                                                                    -- its parts: the same as `==` on the Data,
                                                                    -- which must be Constr 0 with exactly these
                                                                    -- eight fields.
                                                                    pconstr continued $ \continuedTag continuedFields ->
                                                                      pguard (continuedTag #== 0) $
                                                                        pfieldsN 8 continuedFields $ \case
                                                                          [c0, c1, c2, c3, c4, c5, c6, c7] -> \continuedRest ->
                                                                            pguard
                                                                              ( pisEmpty continuedRest
                                                                                  #&& pasByteStr # c0 #== key
                                                                                  #&& pasByteStr # c1 #== previous
                                                                                  #&& pasByteStr # c2 #== utxos
                                                                                  #&& pasInt # c3 #== pasInt # stateStart
                                                                                  #&& pasInt # c4 #== endTime
                                                                                  #&& pasInt # c5 #== pconstant protocolVersionV1
                                                                                  #&& pasInt # c6 #== count
                                                                                  #&& pasByteStr # c7 #== mmrRoot
                                                                              )
                                                                              $ pcheck (pvalidateCredits feePolicy inputs redeemers # totals # credits)
                                                                          _ -> const perror
                                                         in pmergePrefix env sq inputsArr burns indices size lower signatories finish
                                                              # 0
                                                              # rootLink
                                                              # (pasByteStr # stateHeaderHash)
                                                              # startCount
                                                              # startPeaks
                                                              # pcon PTNil
                                  _ -> perror

{- | The output at the index (never a negative one), authenticated as the
continued root: @linked_list.authenticate_element_utxo_and_get_info@ under the
queue policy, then name, address, reference script and @Root@. Passes the
continued state's @Data@ and the output's link on.
-}
pcontinuedRoot ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PUnit) ->
  Term s PUnit
pcontinuedRoot sq outputs outIndex rootAddress k =
  poutput (pindexFrom0 outIndex outputs) $ \address value datum referenceScript ->
    -- `address == root.output.address`: both are built by the ledger (an
    -- output and the spent root), so they are compared whole, as Aiken does
    -- (PORT-STATE, cost consequence 5).
    pguard (pnoReferenceScript referenceScript #&& address #== rootAddress) $
      -- L3: the Ada entry is first. The rest is exactly one token of the
      -- queue policy, named the confirmed-state name.
      pnonEmpty (pasMap # value) $ \_ assets ->
        pguard (pisOnlyAsset # sq # confirmedStateName # assets) $
          pconstr (pinlineDatum datum) $ \elementTag elementFields ->
            pnonEmpty elementFields $ \elementData afterData ->
              pnonEmpty afterData $ \link afterLink ->
                pconstr elementData $ \dataTag dataFields ->
                  pnonEmpty dataFields $ \continued afterContinued ->
                    -- The cast of the created root to `Element<Data, Data>`
                    -- and `Root`: exactly two fields, `Root` with exactly one.
                    -- Kept: every later reader of the root casts it, so a
                    -- root of another shape would stop the queue. The link's
                    -- shape is checked where it is compared (`plinkEq`).
                    pguard
                      ( elementTag #== 0
                          #&& pisEmpty afterLink
                          #&& dataTag #== 0
                          #&& pisEmpty afterContinued
                      )
                      (k continued link)

{- | @merge_prefix@: walks the merged nodes in queue order, from the root's
link, taking each node's input at the next byte of @header_input_indices@.
Arguments of the loop: offset, link to follow, previous key, MMR count,
MMR peaks, fee totals.
-}
pmergePrefix ::
  Env ->
  Term s PByteString ->
  Term s (PArray PData) ->
  Term s PBuiltinValue ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  ( Term s PByteString ->
    Term s PByteString ->
    Term s PByteString ->
    Term s PInteger ->
    Term s PData ->
    Term s PInteger ->
    Term s (PBuiltinList PData) ->
    Term s PTotals ->
    Term s PUnit
  ) ->
  Term s (PInteger :--> PData :--> PByteString :--> PInteger :--> PBuiltinList PData :--> PTotals :--> PUnit)
pmergePrefix env sq inputsArr burns indices size lower signatories finish =
  pfix $ \self -> plam $ \offset next previous count peaks totals ->
    -- Only Some has a field; a None link fails here.
    plet (pasByteStr # pnonEmpty (pconstrFields next) const) $ \key ->
      pinput (pforce (punsafeBuiltin PLC.IndexArray) # inputsArr # (pindexByte # indices # offset)) $ \_ out ->
        poutput out $ \_ value datum _ ->
          plet (blockPrefix #<> key) $ \name ->
            -- L3: the Ada entry is first, so the token is the second entry,
            -- as Aiken reads it (`tail_list` of the value map).
            pnonEmpty (pasMap # value) $ \_ afterAda ->
              pnonEmpty afterAda $ \token _ ->
                punpair token $ \policy tokens ->
                  pguard
                    ( pasByteStr # policy #== sq
                        #&& pisSingleToken # name # 1 # (pasMap # tokens)
                        #&& plookupCoin # sq # name # burns #== -1
                    )
                    $ pnonEmpty (pconstrFields (pinlineDatum datum))
                    $ \elementData afterData ->
                      pnonEmpty (pconstrFields (pnonEmpty (pconstrFields elementData) const)) $ \header afterHeader ->
                        pnonEmpty afterHeader $ \blockTime afterBlockTime ->
                          pnonEmpty (pdropStatic 1 afterBlockTime) $ \challenge afterChallenge ->
                            pnonEmpty afterChallenge $ \provenFraud _ ->
                              pguard (pisNone # provenFraud #&& pchallengeAllowsMerge # challenge) $
                                pnonEmpty (pconstrFields header) $ \_ h1 ->
                                  pnonEmpty h1 $ \utxosData h2 ->
                                    pnonEmpty h2 $ \withdrawalsData h3 ->
                                      pnonEmpty h3 $ \forcedData h4 ->
                                        -- Header fields 17 (end_time), 22 (total_fees)
                                        -- and 24 (operator_vkey).
                                        pnonEmpty (pdropStatic 13 h4) $ \endTimeData h18 ->
                                          pnonEmpty (pdropStatic 4 h18) $ \feesData h23 ->
                                            plet (pasInt # feesData) $ \fees ->
                                              plet (pasByteStr # pat 1 h23) $ \producer ->
                                                plet (pasInt # blockTime + pconstant env.blockMaturityDurationV1) $ \maturity ->
                                                  pguard
                                                    ( maturity + pconstant producerMergePriorityDurationV1 #<= lower
                                                        #|| (maturity #<= lower #&& psignedBy # producer # signatories)
                                                    )
                                                    $ plet (pasByteStr # withdrawalsData)
                                                    $ \withdrawals ->
                                                      plet (pasByteStr # forcedData) $ \forced ->
                                                        plet
                                                          ( pinvert (withdrawals #== emptyMerkleTreeRoot)
                                                              #|| pinvert (forced #== emptyMerkleTreeRoot)
                                                          )
                                                          $ \needsEntry ->
                                                            plet (pif needsEntry (count + 1) count) $ \count' ->
                                                              plet
                                                                (pif needsEntry (pappendPeak # count # peaks # pleafHash withdrawals forced) peaks)
                                                                $ \peaks' ->
                                                                  plet (pif (fees #== 0) totals (pinsertTotal # producer # fees # totals)) $ \totals' ->
                                                                    plet (pat 0 afterData) $ \link ->
                                                                        pif
                                                                          (offset + 1 #== size)
                                                                          ( finish
                                                                              key
                                                                              previous
                                                                              (pasByteStr # utxosData)
                                                                              (pasInt # endTimeData)
                                                                              link
                                                                              count'
                                                                              peaks'
                                                                              totals'
                                                                          )
                                                                          (self # (offset + 1) # link # key # count' # peaks' # totals')

{- | @challenge == None || expect Some(Published { .. }): Option<ChallengeStatus>
= challenge@.
-}
pchallengeAllowsMerge :: Term s (PData :--> PBool)
pchallengeAllowsMerge = phoistAcyclic $ plam $ \challenge ->
  pconstr challenge $ \tag fields ->
    pcaseInt
      tag
      [ pnonEmpty fields $ \status afterStatus ->
          pconstr status $ \statusTag _ ->
            -- `Published`, not `Challenged`. The rest of the status is the
            -- availability policy's to keep and is not read.
            pguard (pisEmpty afterStatus) (statusTag #== 1)
      , pisEmpty fields
      ]

-- MMR (lib/midgard/common/mmr.ak) ----------------------------------------------

pleafHash :: Term s PByteString -> Term s PByteString -> Term s PByteString
pleafHash withdrawals forced =
  pblake2b_256 # (pconstant (BS.singleton 0) #<> (withdrawals #<> forced))

pnodeHash :: Term s PByteString -> Term s PByteString -> Term s PByteString
pnodeHash left right =
  pblake2b_256 # (pconstant (BS.singleton 1) #<> (left #<> right))

pbagStep :: Term s PByteString -> Term s PByteString -> Term s PByteString
pbagStep peak tailBag =
  pblake2b_256 # (pconstant (BS.singleton 2) #<> (peak #<> tailBag))

-- | @mmr.append_peak@. Peaks are bytes @Data@, as the redeemer carries them.
pappendPeak :: Term s (PInteger :--> PBuiltinList PData :--> PByteString :--> PBuiltinList PData)
pappendPeak = phoistAcyclic $ pfix $ \self -> plam $ \count peaks node ->
  pif
    (pmod # count # 2 #== 0)
    (pmkConsData # (pbData # node) # peaks)
    ( pnonEmpty peaks $ \left rest ->
        self # (pdiv # count # 2) # rest # pnodeHash (pasByteStr # left) node
    )

-- | @mmr.fold_prefix_peaks@.
pfoldPeaks :: Term s (PBuiltinList PData :--> PByteString :--> PByteString)
pfoldPeaks = phoistAcyclic $ pfix $ \self -> plam $ \peaks acc ->
  pcaseList peaks acc $ \peak rest -> pbagStep (pasByteStr # peak) (self # rest # acc)

-- Fee totals and credits ---------------------------------------------------------

{- | The fee totals per producer, ascending by producer key: the pairs of
Aiken's @dict.Dict<ByteArray, Int>@.
-}
data PTotals (s :: S)
  = PTCons (Term s PByteString) (Term s PInteger) (Term s PTotals)
  | PTNil
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PTotals instance PlutusType PTotals

{- | @dict.insert_with(totals, producer, fees, fn(_, old, added, keep, _) {
keep(old + added) })@.
-}
pinsertTotal :: Term s (PByteString :--> PInteger :--> PTotals :--> PTotals)
pinsertTotal = phoistAcyclic $ pfix $ \self -> plam $ \key amount totals ->
  pmatch totals $ \case
    PTNil -> pcon (PTCons key amount totals)
    PTCons other otherAmount rest ->
      pif
        (key #<= other)
        ( pif
            (key #== other)
            (pcon (PTCons key (otherAmount + amount) rest))
            (pcon (PTCons key amount totals))
        )
        (pcon (PTCons other otherAmount (self # key # amount # rest)))

{- | @validate_credits@: one credit per producer with a total, in the totals'
order, and no credit left over.
-}
pvalidateCredits ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s (PTotals :--> PBuiltinList PData :--> PBool)
pvalidateCredits feePolicy inputs redeemers =
  pfix $ \self -> plam $ \totals credits ->
    pmatch totals $ \case
      PTNil -> pisEmpty credits
      PTCons producer fees rest ->
        pnonEmpty credits $ \credit remaining ->
          pconstr credit $ \approach approachFields ->
            pguard
              ( pcaseInt
                  approach
                  [ -- CreditExistingFeeAccount { fee_account_input_index,
                    --   fee_account_redeemer_index }
                    pnonEmpty approachFields $ \inputIndex afterInputIndex ->
                     pnonEmpty afterInputIndex $ \redeemerIndex afterRedeemerIndex ->
                      pnoMore afterRedeemerIndex $
                      -- `head_list(drop_list(index, inputs))`: the builtin,
                      -- so a negative index reads the first input, as in Aiken.
                      pinput (pindex # (pasInt # inputIndex) # inputs) $ \feeRef feeOut ->
                        pquantityIn # feePolicy # (feeNodePrefix #<> producer) # pat 1 (pconstrFields feeOut) #== 1
                          #&& punpair
                            (pindexFrom0 (pasInt # redeemerIndex) redeemers)
                            ( \purpose redeemer ->
                                -- `Spend(fee_in.output_reference)` by its parts;
                                -- the ledger builds the purpose.
                                pconstr purpose (\purposeTag purposeFields -> purposeTag #== 1 #&& poutRefEq # pat 0 purposeFields # feeRef)
                                  -- `fee_accounts.CreditFees { credited_amount, .. }`,
                                  -- read by position (D1).
                                  #&& pconstr redeemer (\tag fields -> tag #== 1 #&& pasInt # pat 0 fields #== fees)
                            )
                  , -- CreateAndCreditFeeAccount { fee_accounts_mint_redeemer_index }
                    pnonEmpty approachFields $ \mintIndex afterMintIndex ->
                     pnoMore afterMintIndex $
                      punpair (pindexFrom0 (pasInt # mintIndex) redeemers) $ \purpose redeemer ->
                      -- `Mint(fee_accounts_policy_id)` by its parts.
                      pconstr purpose (\purposeTag purposeFields -> purposeTag #== 0 #&& pasByteStr # pat 0 purposeFields #== feePolicy)
                        -- `fee_accounts.CreateAndCredit { operator, credited_amount, .. }`,
                        -- read by position (D1).
                        #&& pconstr
                          redeemer
                          ( \tag fields ->
                              tag #== 2
                                #&& pnonEmpty fields (\operator afterOperator -> pasByteStr # operator #== producer #&& pasInt # pat 0 afterOperator #== fees)
                          )
                  ]
              )
              (self # rest # remaining)

-- Context helpers --------------------------------------------------------------

{- | The mint entry @(policy, tokens)@ of a policy. The script fails when the
policy is absent.
-}
pmintEntry :: Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinPair PData PData)
pmintEntry = phoistAcyclic $ pfix $ \self -> plam $ \wanted entries ->
  pnonEmpty entries $ \entry rest ->
    punpair entry $ \policy _ ->
      pif (pasByteStr # policy #== wanted) entry (self # wanted # rest)

{- | The number of inputs whose value holds any token of the policy, added to
the count given: @list.count(inputs, has_any_policy_token(value, policy))@.
L3: the Ada entry is first and its policy is empty; the queue policy is a
key of the mint field (its mint redeemer exists, L10), which holds no Ada
entry (L7), so the Ada entry is never the policy and is skipped.
-}
pcountHolding :: Term s (PByteString :--> PInteger :--> PBuiltinList PData :--> PInteger)
pcountHolding = phoistAcyclic $ pfix $ \self -> plam $ \policy counted inputs ->
  pcaseList inputs counted $ \input rest ->
    pnonEmpty (pasMap # pat 1 (pconstrFields (pat 1 (pconstrFields input)))) $ \_ assets ->
      self # policy # pif (phasPolicy # policy # assets) (counted + 1) counted # rest

plengthOf :: Term s (PBuiltinList a :--> PInteger)
plengthOf = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs 0 $ \_ rest -> 1 + self # rest

-- Builtins without a wrapper ------------------------------------------------------

pindexByte :: Term s (PByteString :--> PInteger :--> PInteger)
pindexByte = punsafeBuiltin PLC.IndexByteString

pbData :: Term s (PByteString :--> PData)
pbData = punsafeBuiltin PLC.BData

pmkConsData :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pmkConsData = pforce $ punsafeBuiltin PLC.MkCons

pnilData :: Term s (PBuiltinList PData)
pnilData = punsafeBuiltin PLC.MkNilData # pconstant @PUnit ()
