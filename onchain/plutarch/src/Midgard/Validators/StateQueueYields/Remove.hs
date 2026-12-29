{- | Port of the @remove_fraudulent@ and @remove_unavailable@ validators of
@onchain/aiken/validators/state-queue-yields.ak@: the withdraw-zero yields of
the state queue's @RemoveFraudulentBlockHeader@ and
@RemoveUnavailableBlockAfterTimeout@ arms (@validate_remove_fraudulent_v1@,
@validate_remove_unavailable_v1@ and the removal helpers in
@onchain/aiken/validators/state-queue.ak@).

Each yield reads the state queue's mint redeemer, which @state_queue.mint@
also reads (constructor index and @yield_to_ref_input_index@ only). Its own
redeemer (@YieldRedeemerV1@, no fields) is not read (D1).
-}
module Midgard.Validators.StateQueueYields.Remove (
  stateQueueYieldsRemoveFraudulent,
  stateQueueYieldsRemoveUnavailable,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pmintRedeemer,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  pquantity,
  pquantityIn,
  pscriptContext,
  pscriptUnstaked,
  ptokens,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pfieldsN, pguard, pguardNot, pinvert, pisEmpty, pnoMore, pnonEmpty, punpair, (#&&), (#||))
import Midgard.Lib.Hub (lockName, puniqueLockInput)
import Midgard.Lib.LinkedList (pexactLinkEq, pisNoLink, pisOnlyMintUnderPolicy, pnftOf, pnodeKey, pnotMember)
import Midgard.Lib.OperatorDirectory (activePrefix, activeRoot, directoryPrefixLength, retiredPrefix, retiredRoot)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Names -----------------------------------------------------------------------

confirmedStateName, blockPrefix, terminalPrefix, validationTraceCategory :: Term s PByteString
confirmedStateName = pconstant "MIDGARD_CONFIRMED_STATE"
blockPrefix = pconstant "MBLC"
-- | @availability.terminal_accumulator_asset_name_prefix_v1@
terminalPrefix = pconstant "DACT"
-- | @fraud_proof_catalogue.validation_trace_dispute_category_id@
validationTraceCategory = phexByteStr "00000006"

-- remove_fraudulent -------------------------------------------------------------

{- | @state_queue_yields.remove_fraudulent.withdraw@. Any other purpose fails.

Parameters, in blueprint order: @state_queue_policy_id@,
@hub_oracle_script_hash@, @correction_lock_script_hash@,
@active_operators_script_hash@, @retired_operators_script_hash@,
@fraud_proof_script_hash@, @m_availability_policy_id@ (an
@Option<PolicyId>@).
-}
stateQueueYieldsRemoveFraudulent ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
stateQueueYieldsRemoveFraudulent env = plam $ \sqD hubD lockD activeD retiredD fraudD mAvailability ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , pfraudulent env sqD hubD lockD activeD retiredD fraudD mAvailability tx
      ]

pfraudulent ::
  Env ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pfraudulent env sqD hubD lockD activeD retiredD fraudD mAvailability tx =
  plet (pasByteStr # sqD) $ \sq ->
    pats [0, 1, 2, 4, 9] tx $ \case
      [inputsD, refsD, outputsD, mintD, redeemersD] ->
        plet (pasMap # redeemersD) $ \redeemers ->
          -- `get_unique_mint_redeemer`: the first redeemer of Mint(state
          -- queue). `RemoveFraudulentBlockHeader` is constructor 3;
          -- `yield_to_ref_input_index` (field 0) is the mint policy's (C3).
          pconstr (pmintRedeemer # sq # redeemers) $ \arm fields ->
            pguard (arm #== 3) $
              pfieldsN 6 fields $ \case
                [_, operatorD, targetD, slashingD, proofIndexD, removalD] -> \afterFields ->
                 -- Exactly six fields, here and in the two approaches, their
                 -- kinds fixed by the reads: the replica decodes this redeemer
                 -- strictly (PORT-STATE, Shape checks kept).
                 pnoMore afterFields $
                  plet (pasByteStr # operatorD) $ \operator ->
                    plet (pasByteStr # targetD) $ \target ->
                      plet (pasList # refsD) $ \refs ->
                        plet (pasList # outputsD) $ \outputs ->
                          pproof (pasByteStr # fraudD) refs (pasInt # proofIndexD) $ \proofName prover ->
                            -- `asset_name_to_header_hash`: the name after its
                            -- four-byte category id.
                            pguard (pnodeKey 4 proofName #== target) $
                              pconstr removalD $ \removalTag removalFields ->
                                pconstr slashingD $ \slashingTag slashingFields ->
                                  -- `slashing_approach_admits_removal_v1`: a link
                                  -- removal under a validation-trace conviction.
                                  plet (removalTag #== 1 #&& psliceBS # 0 # 4 # proofName #== validationTraceCategory) $ \exempt ->
                                    pguard
                                      ( pcaseInt
                                          slashingTag
                                          [ -- SlashActiveOperator { active_operators_redeemer_index }
                                            pinvert exempt
                                              #&& pslashedForBadState # (pasByteStr # activeD) # ponlyIndex slashingFields # redeemers # operator
                                              #&& pbountyPaid env # prover # outputs
                                          , -- SlashRetiredOperator { retired_operators_redeemer_index }
                                            pinvert exempt
                                              #&& pslashedForBadState # (pasByteStr # retiredD) # ponlyIndex slashingFields # redeemers # operator
                                              #&& pbountyPaid env # prover # outputs
                                          , -- OperatorAlreadySlashed { active_operators_element_ref_input_index,
                                            --   retired_operators_element_ref_input_index }
                                            pnoBounty env # prover # outputs
                                              #&& pfieldsN
                                                2
                                                slashingFields
                                                ( \case
                                                    [activeIndex, retiredIndex] -> \afterIndices ->
                                                      pnoMore afterIndices $
                                                        pnotMember directoryPrefixLength # (pasByteStr # activeD) # activeRoot # activePrefix # operator # refs # (pasInt # activeIndex)
                                                          #&& pnotMember directoryPrefixLength # (pasByteStr # retiredD) # retiredRoot # retiredPrefix # operator # refs # (pasInt # retiredIndex)
                                                    _ -> const perror
                                                )
                                          , -- DescendantOfValidationTraceConviction
                                            exempt #&& pisEmpty slashingFields #&& pnoBounty env # prover # outputs
                                          ]
                                      )
                                      $ plet (pasList # inputsD)
                                      $ \inputs ->
                                        -- `correction_lock.unique_input`; its datum is not read.
                                        pwithLock (pasByteStr # hubD) (pasByteStr # lockD) inputs $ \_ ->
                                          papproach removalFields $ \anchorRef outputIndex ->
                                              premove sq anchorRef (pindexFrom0 (pasInt # outputIndex) outputs) inputs (pasMap # mintD) $
                                                \anchorTag anchorName _ removedKey removedNode removedLink ->
                                                  pcheck $
                                                    -- `removed.header.operator_vkey`, header field 16.
                                                    pasByteStr # pat 16 (pconstrFields (pat 0 (pconstrFields removedNode))) #== operator
                                                      #&& ppreservesChallenge # mAvailability # outputs # removedNode
                                                      #&& pcaseInt
                                                        removalTag
                                                        [ -- RemoveLastFraudulentBlock: the removed node is the
                                                          -- proved block and the last of the queue.
                                                          removedKey #== target #&& pisNoLink removedLink
                                                        , -- RemoveFraudulentBlocksLink: the anchor is the
                                                          -- proved block (a node, `Some(key)`).
                                                          anchorTag #== 1 #&& pnodeKey 4 anchorName #== target
                                                        ]
                _ -> const perror
      _ -> perror

{- | The single index of a slash approach, exactly one field; its kind is
fixed by the read.
-}
ponlyIndex :: Term s (PBuiltinList PData) -> Term s PInteger
ponlyIndex fields = pnonEmpty fields $ \index rest -> pnoMore rest (pasInt # index)

{- | The fields of a removal approach, exactly @[OutputReference, Int]@ with the
reference exactly @Constr 0 [transaction_id, output_index]@. The kinds are
fixed by the reads: the output index as an integer, the reference compared by
its parts against the input that matches it.
-}
papproach :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s PUnit) -> Term s PUnit
papproach fields k =
  pnonEmpty fields $ \ref afterRef ->
    pnonEmpty afterRef $ \outputIndex afterIndex ->
      pnoMore afterIndex $
        pconstr ref $ \refTag refFields ->
          pguard (refTag #== 0) $
            pnonEmpty refFields $ \_ afterId ->
              pnonEmpty afterId $ \_ afterRefIndex ->
                pnoMore afterRefIndex (k ref outputIndex)

{- | @fraud_proof.get_proven_fraud_record_with_identity@: the reference input at
the index (never a negative one) holds Ada and exactly one token, of the
fraud-proof policy, in quantity one, and an inline datum. Passes the token's
name and the datum's @fraud_prover@ on. The datum is read by position: Aiken
casts it to @Datum { fraud_prover }@.
-}
pproof ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  (Term s PByteString -> Term s PByteString -> Term s PUnit) ->
  Term s PUnit
pproof policy refs index k =
  pinput (pindexFrom0 index refs) $ \_ proof ->
    poutput proof $ \_ value datum _ ->
      pnftOf policy value $ \_ name ->
        plet (pasByteStr # pat 0 (pconstrFields (pinlineDatum datum))) $ \prover -> k name prover

{- | @operator_directory.cross_validate_slashing_reason@ then
@SlashOperatorForBadState@: the redeemer at the index is the directory
policy's minting redeemer, a @SlashOperator@ (constructor 4 of both
directories' @MintRedeemer@) whose arguments slash the operator for bad state.

The directory redeemer is read by position: its own policy runs (the redeemer
exists, so L10 puts the policy in the mint field and L17 runs it) and casts it.
-}
pslashedForBadState :: Term s (PByteString :--> PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PByteString :--> PBool)
pslashedForBadState = phoistAcyclic $ plam $ \policy index redeemers operator ->
  -- `get_redeemer_at`: `list.at` refuses a negative index.
  punpair (pindexFrom0 index redeemers) $ \purpose redeemer ->
    -- `== Mint(policy)` by its parts; the ledger builds the purpose.
    pconstr purpose (\tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== policy)
      #&& pconstr
        redeemer
        ( \tag fields ->
            tag #== 4
              -- `SlashingArguments { slashed_operator, .., slashing_reason }`
              #&& pats
                [0, 4]
                (pconstrFields (pat 0 fields))
                ( \case
                    [slashed, reason] -> pasByteStr # slashed #== operator #&& pconstr reason (\reasonTag _ -> reasonTag #== 0)
                    _ -> perror
                )
        )

-- Bounty ------------------------------------------------------------------------

-- | Whether an address is @bounty_address_v1(prover)@: the prover's key, unstaked.
ppaysProver :: Term s (PByteString :--> PData :--> PBool)
ppaysProver = phoistAcyclic $ plam $ \prover address ->
  pnonEmpty (pconstrFields address) $ \credential afterCredential ->
    pconstr credential (\tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== prover)
      #&& pconstr (pat 0 afterCredential) (\tag _ -> tag #== 1)

{- | @bounty_payload_is_exact@: exactly the reward in lovelace and nothing
else (L3: the Ada entry is first), no datum and no reference script.
-}
pexactBounty :: Env -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pexactBounty env value datum referenceScript =
  pnonEmpty (pasMap # value) (\ada rest -> pisEmpty rest #&& padaOf ada #== pconstant env.fraudProverReward)
    #&& pconstr datum (\tag _ -> tag #== 0)
    #&& pnoReferenceScript referenceScript

{- | @bounty_routing_is_exact_v1@: exactly one output pays the prover, and it is
an exact bounty. No such output is accepted only for a zero reward.
-}
pbountyPaid :: Env -> Term s (PByteString :--> PBuiltinList PData :--> PBool)
pbountyPaid env = phoistAcyclic $ pfix $ \self -> plam $ \prover outputs ->
  pcaseList outputs (pconstant (env.fraudProverReward == 0)) $ \output rest ->
    poutput output $ \address value datum referenceScript ->
      pif
        (ppaysProver # prover # address)
        (pnoOutputTo # prover # rest #&& pexactBounty env value datum referenceScript)
        (self # prover # rest)

pnoOutputTo :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoOutputTo = phoistAcyclic $ pfix $ \self -> plam $ \prover outputs ->
  pcaseList outputs (pconstant True) $ \output rest ->
    pif (ppaysProver # prover # pat 0 (pconstrFields output)) (pconstant False) (self # prover # rest)

-- | @no_output_pays_fraud_prover_reward_v1@: no output is an exact bounty to the prover.
pnoBounty :: Env -> Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoBounty env = phoistAcyclic $ pfix $ \self -> plam $ \prover outputs ->
  pcaseList outputs (pconstant True) $ \output rest ->
    poutput output $ \address value datum referenceScript ->
      pif
        (ppaysProver # prover # address #&& pexactBounty env value datum referenceScript)
        (pconstant False)
        (self # prover # rest)

-- remove_unavailable ------------------------------------------------------------

{- | @state_queue_yields.remove_unavailable.withdraw@. Any other purpose fails.

Parameters, in blueprint order: @state_queue_policy_id@,
@hub_oracle_script_hash@, @correction_lock_script_hash@,
@m_availability_policy_id@ (an @Option<PolicyId>@).
-}
stateQueueYieldsRemoveUnavailable :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
stateQueueYieldsRemoveUnavailable = plam $ \sqD hubD lockD mAvailability ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , punavailable sqD hubD lockD mAvailability tx
      ]

punavailable ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
punavailable sqD hubD lockD mAvailability tx =
  plet (pasByteStr # sqD) $ \sq ->
    pats [0, 2, 4, 9] tx $ \case
      [inputsD, outputsD, mintD, redeemersD] ->
        -- `RemoveUnavailableBlockAfterTimeout` is constructor 4, read as in
        -- `pfraudulent`.
        pconstr (pmintRedeemer # sq # (pasMap # redeemersD)) $ \arm fields ->
          pguard (arm #== 4) $
            pfieldsN 4 fields $ \case
              [_, targetD, challengeD, approachD] -> \afterFields ->
               -- Exactly four fields, here and in the approach, their kinds
               -- fixed by the reads: the replica decodes this redeemer
               -- strictly (PORT-STATE, Shape checks kept).
               pnoMore afterFields $
                -- `expect Some(availability_policy_id)`: None (constructor 1) fails.
                pconstr mAvailability $ \optionTag optionFields ->
                  pcaseInt
                    optionTag
                    [ plet (pasByteStr # targetD) $ \target ->
                        plet (pasByteStr # challengeD) $ \challenge ->
                          plet (pasList # inputsD) $ \inputs ->
                            plet (pasMap # mintD) $ \mint ->
                              plet (pquantity # challenge # (ptokens # (pasByteStr # pat 0 optionFields) # mint)) $ \burned ->
                                pwithLock (pasByteStr # hubD) (pasByteStr # lockD) inputs $ \lockDatum ->
                                  -- `decode_datum` read by position: `Idle` by its
                                  -- constructor, `Locked` compared exactly.
                                  pguard
                                    ( pconstr lockDatum $ \lockTag lockFields ->
                                        pcaseInt
                                          lockTag
                                          [ burned #== -1
                                          , burned #== 0 #&& plockedOn target challenge lockFields
                                          ]
                                    )
                                    $ pconstr approachD
                                    $ \approachTag approachFields ->
                                      papproach approachFields $ \anchorRef outputIndex ->
                                          plet (pasList # outputsD) $ \outputs ->
                                            premove sq anchorRef (pindexFrom0 (pasInt # outputIndex) outputs) inputs mint $
                                              \anchorTag anchorName anchorNode removedKey removedNode removedLink ->
                                                pcheck $
                                                  pcaseInt
                                                    approachTag
                                                    [ -- PruneUnavailableBlockDescendant: the anchor is the
                                                      -- challenged node (`Some(key)`).
                                                      anchorTag #== 1
                                                        #&& pnodeKey 4 anchorName #== target
                                                        #&& pisChallengedBy # challenge # anchorNode
                                                        #&& ppreservesChallenge # mAvailability # outputs # removedNode
                                                    , -- RemoveLastUnavailableBlock: the removed node is the
                                                      -- challenged node and the last of the queue.
                                                      removedKey #== target
                                                        #&& pisChallengedBy # challenge # removedNode
                                                        #&& pisNoLink removedLink
                                                    ]
                    , perror
                    ]
              _ -> const perror
      _ -> perror

{- | The fields of @Locked@ are exactly @[target, AvailabilityChallenge
{ challenge }]@: @current == expected_lock@ on the @Data@.
-}
plockedOn :: Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s PBool
plockedOn target challenge fields =
  pnonEmpty fields $ \targetD afterTarget ->
    pnonEmpty afterTarget $ \identity afterIdentity ->
      pisEmpty afterIdentity
        #&& pasByteStr # targetD #== target
        #&& pconstr identity (\tag identityFields -> tag #== 1 #&& pnonEmpty identityFields (\name rest -> pisEmpty rest #&& pasByteStr # name #== challenge))

-- Challenges ----------------------------------------------------------------------

{- | @node.availability_challenge == Some(Challenged { challenge })@ of a
state-queue node (field 3), compared exactly.
-}
pisChallengedBy :: Term s (PByteString :--> PData :--> PBool)
pisChallengedBy = phoistAcyclic $ plam $ \challenge node ->
  pconstr (pat 3 (pconstrFields node)) $ \tag fields ->
    tag #== 0
      #&& pnonEmpty
        fields
        ( \status afterStatus ->
            pisEmpty afterStatus
              #&& pconstr status (\statusTag statusFields -> statusTag #== 0 #&& pnonEmpty statusFields (\name rest -> pisEmpty rest #&& pasByteStr # name #== challenge))
        )

{- | @preserves_open_challenge@: a removed node under a live challenge
(@Some(Challenged { name })@, read by position) leaves an output holding its
terminal accumulator token, whose datum says it is detached.
-}
ppreservesChallenge :: Term s (PData :--> PBuiltinList PData :--> PData :--> PBool)
ppreservesChallenge = phoistAcyclic $ plam $ \mAvailability outputs node ->
  pconstr (pat 3 (pconstrFields node)) $ \tag fields ->
    pif
      (tag #== 0)
      ( pconstr (pat 0 fields) $ \statusTag statusFields ->
          pif
            (statusTag #== 0)
            ( -- `expect Some(policy) = m_availability_policy_id`
              pconstr mAvailability $ \optionTag optionFields ->
                pcaseInt
                  optionTag
                  [ plet (pasByteStr # pat 0 statusFields) $ \name ->
                      -- `terminal_accumulator_asset_name_v1`
                      pguard (plengthBS # name #== 32) $
                        pdetached # (pasByteStr # pat 0 optionFields) # (terminalPrefix <> pnodeKey 4 name) # outputs
                  , perror
                  ]
            )
            (pconstant True)
      )
      (pconstant True)

{- | @list.any@ over the outputs: one that holds exactly one terminal token
has an inline @TerminalAccumulatorDatumV1@ with @detached@ (field 9) true.

The datum is read by position (D1): every @DACT@ terminal accumulator output
is written only by @availability_challenge_yields.{open,settle}@ or
@availability_challenge.spend@ (@DetachTerminal@), each enforcing the exact
10-field @TerminalAccumulatorDatumV1@ shape.
-}
pdetached :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pdetached = phoistAcyclic $ pfix $ \self -> plam $ \policy unit outputs ->
  pcaseList outputs (pconstant False) $ \output rest ->
    poutput output $ \_ value datum _ ->
      pif
        (pquantityIn # policy # unit # value #== 1)
        ( pif
            (pconstr (pat 9 (pconstrFields (pinlineDatum datum))) (\detached _ -> detached #== 1))
            (pconstant True)
            (self # policy # unit # rest)
        )
        (self # policy # unit # rest)

-- Correction lock ---------------------------------------------------------------

{- | @correction_lock.unique_input@: exactly one input holds one lock token, and
it sits at @Script(lock)@ with no stake credential, holds Ada and the lock
token only (L3: the Ada entry is first) and has no reference script. Passes
its datum, which must be inline, to the continuation.
-}
pwithLock :: Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> (Term s PData -> Term s PUnit) -> Term s PUnit
pwithLock hubBytes lock inputs k =
  plet hubBytes $ \hub ->
    poutput (puniqueLockInput # hub # inputs) $ \address value datum referenceScript ->
      pguard
        ( pscriptUnstaked # lock # address
            #&& pnoReferenceScript referenceScript
            #&& pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # hub # lockName # rest)
        )
        (k (pinlineDatum datum))

-- Linked-list removal -------------------------------------------------------------
--
-- `linked_list.remove` of aiken-design-patterns v1.7.0 run with the state
-- queue's policy, root name and block prefix, with the
-- `element_output_has_no_reference_script` check every caller makes.

{- | The two authentic list inputs found by
@validate_dual_authentic_inputs_helper@, which folds from the last input:
none found yet, one found (input, its tokens under the policy, and its payment
credential's kind and hash), or two found (the first found, then the second).
-}
data PDual (s :: S)
  = PNoElement
  | POneElement (Term s PData) (Term s PData) (Term s PInteger) (Term s PByteString)
  | PTwoElements (Term s PData) (Term s PData) (Term s PData) (Term s PData) (Term s PInteger) (Term s PByteString)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PDual instance PlutusType PDual

{- | From the last input back: the first input whose value after Ada (L3) is
exactly one policy, the list's, is the first element. Then the next input at
its payment credential must be an element too, and no earlier input may be at
that credential. Inputs at other credentials are passed over.
-}
pdualInputs :: Term s (PByteString :--> PBuiltinList PData :--> PDual)
pdualInputs = phoistAcyclic $ pfix $ \self -> plam $ \policy inputs ->
  pcaseList inputs (pcon PNoElement) $ \input rest ->
    plet (self # policy # rest) $ \found ->
      pinput input $ \_ output ->
        poutput output $ \address value _ _ ->
          pmatch found $ \case
            PNoElement ->
              pnonEmpty (pasMap # value) $ \_ afterAda ->
                pcaseList afterAda (pcon PNoElement) $ \entry more ->
                  punpair entry $ \entryPolicy tokens ->
                    pif
                      (pisEmpty more #&& pasByteStr # entryPolicy #== policy)
                      (pcredential address $ \tag hash -> pcon (POneElement input tokens tag hash))
                      (pcon PNoElement)
            POneElement first firstTokens tag hash ->
              pif
                (pcredential address $ \inputTag inputHash -> inputTag #== tag #&& inputHash #== hash)
                ( pnonEmpty (pasMap # value) $ \_ afterAda ->
                    pnonEmpty afterAda $ \entry more ->
                      pnoMore more $
                        punpair entry $ \entryPolicy tokens ->
                          pguard (pasByteStr # entryPolicy #== policy) $
                            pcon (PTwoElements first firstTokens input tokens tag hash)
                )
                found
            PTwoElements _ _ _ _ tag hash ->
              pguardNot (pcredential address (\inputTag inputHash -> inputTag #== tag #&& inputHash #== hash)) found

-- | The kind and hash of an address's payment credential.
pcredential :: Term s PData -> (Term s PInteger -> Term s PByteString -> Term s b) -> Term s b
pcredential address k =
  pconstr (pat 0 (pconstrFields address)) $ \tag fields -> k tag (pasByteStr # pat 0 fields)

data PElementInput (s :: S)
  = PElementInput (Term s PData) (Term s PByteString) (Term s PData) (Term s PData)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PElementInput instance PlutusType PElementInput

{- | An element input the walk found, with its tokens under the policy: exactly
one, in quantity one, and an inline datum. Returns the address, the token's
name, the element's data and its link; the datum is read by position.
-}
pelementInput :: Term s (PData :--> PData :--> PElementInput)
pelementInput = phoistAcyclic $ plam $ \input tokens ->
  pinput input $ \_ output ->
    poutput output $ \address _ datum _ ->
      pnonEmpty (pasMap # tokens) $ \token more ->
        pnoMore more $
          punpair token $ \name quantity ->
            pguard (pasInt # quantity #== 1) $
              plet (pasByteStr # name) $ \name' ->
                pnonEmpty (pconstrFields (pinlineDatum datum)) $ \elementData afterData ->
                  pcon (PElementInput address name' elementData (pat 0 afterData))

{- | @linked_list.remove@: the two authentic list inputs are the anchor, named
by its output reference, and the node it links to, which is burned, and the
continued anchor output keeps the anchor's address, NFT and data and links
where the removed node linked. Passes the anchor's element constructor (0
root, 1 node), its NFT name and payload, and the removed node's key, payload
and link to the caller's checks.

The continued anchor is a datum this transaction writes under the queue's
token, so its shape is checked: an @Element@ of exactly two fields, data of
exactly one field (equal to the spent anchor's) and a link of an exact
@Option<ByteArray>@ shape. Every later reader of the queue reads it by
position. The spent inputs' datums are read by position.
-}
premove ::
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PInteger -> Term s PByteString -> Term s PData -> Term s PByteString -> Term s PData -> Term s PData -> Term s PUnit) ->
  Term s PUnit
premove sq anchorRef continued inputs mint k =
  pmatch (pdualInputs # sq # inputs) $ \case
    PTwoElements first firstTokens second secondTokens _ _ ->
      plet (poutRefEq # pat 0 (pconstrFields first) # anchorRef) $ \firstIsAnchor ->
        pguard (firstIsAnchor #|| poutRefEq # pat 0 (pconstrFields second) # anchorRef) $
          plet (pelementInput # first # firstTokens) $ \firstElem ->
            plet (pelementInput # second # secondTokens) $ \secondElem ->
              pmatch (pif firstIsAnchor firstElem secondElem) $ \(PElementInput anchorAddress anchorName anchorData anchorLink) ->
                pmatch (pif firstIsAnchor secondElem firstElem) $ \(PElementInput _ removedName removedData removedLink) ->
                  poutput continued $ \address value datum referenceScript ->
                    pnftOf sq value $ \_ name ->
                      pconstr (pinlineDatum datum) $ \elementTag elementFields ->
                        pnonEmpty elementFields $ \elementData afterData ->
                          pnonEmpty afterData $ \link afterLink ->
                            plet (pnodeKey 4 removedName) $ \removedKey ->
                              pconstr anchorData $ \anchorTag anchorFields ->
                                pconstr removedData $ \removedTag removedFields ->
                                  pguard
                                    ( pnoReferenceScript referenceScript
                                        #&& elementTag #== 0
                                        #&& pisEmpty afterLink
                                        #&& pconstr elementData (\_ dataFields -> pnonEmpty dataFields (\_ rest -> pisEmpty rest))
                                        #&& psliceBS # 0 # 4 # removedName #== blockPrefix
                                        -- Both addresses are built by the ledger; compared
                                        -- whole, as Aiken does, which costs less than by parts.
                                        #&& address #== anchorAddress
                                        #&& name #== anchorName
                                        -- `cont_anchor_element_data == anchor_element_data`,
                                        -- compared as Data.
                                        #&& elementData #== anchorData
                                        #&& removedTag #== 1
                                        #&& pisOnlyMintUnderPolicy sq removedName (-1) mint
                                        -- `anchor_link == Some(removing_node_key)`
                                        #&& pconstr anchorLink (\linkTag linkFields -> linkTag #== 0 #&& pasByteStr # pat 0 linkFields #== removedKey)
                                        #&& pexactLinkEq # link # removedLink
                                        #&& pcaseInt
                                          anchorTag
                                          [ anchorName #== confirmedStateName
                                          , psliceBS # 0 # 4 # anchorName #== blockPrefix
                                          ]
                                    )
                                    $ plet (pat 0 removedFields)
                                    $ \removedNode -> k anchorTag anchorName (pat 0 anchorFields) removedKey removedNode removedLink
    _ -> perror
