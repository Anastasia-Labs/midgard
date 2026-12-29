{- | Port of the @mint@ and @spend@ validators of
@onchain/aiken/validators/state-queue.ak@, with
@lib/midgard/state-queue.ak@ and @lib/midgard/state-queue-yield.ak@.

The state queue is the linked list of committed block headers. Its root holds
the confirmed state under the NFT @MIDGARD_CONFIRMED_STATE@; each node holds a
block under @MBLC ++ header hash@.
-}
module Midgard.Validators.StateQueue (stateQueueMint, stateQueueSpend) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  phasPolicy,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  pquantity,
  prequireYield,
  pscriptContext,
  pscriptUnstaked,
  ptokens,
 )
import Midgard.Lib.Hub (hubName, lockName, phasLock, puniqueLockInput)
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconstr, pguard, pinvert, pisEmpty, pnoMore, pnonEmpty, psameOptionShared, punpair, (#&&))
import Midgard.Lib.LinkedList (pauthenticateElement, pdeinit, pinit, pnodeInfoShared, pnodeKey)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Names -----------------------------------------------------------------------

confirmedStateName, blockPrefix :: Term s PByteString
confirmedStateName = pconstant "MIDGARD_CONFIRMED_STATE"
blockPrefix = pconstant "MBLC"

blockPrefixLength :: Integer
blockPrefixLength = 4

-- Mint ------------------------------------------------------------------------

{- | @state_queue.mint@. Every purpose but minting fails.

Parameters, in blueprint order: @hub_oracle_script_hash@,
@correction_lock_script_hash@, @reference_script_auth_policy_id@.

The redeemer is a @MintRedeemer@. The yield scripts read the same redeemer;
this policy reads only the constructor index and, per arm, the field it uses.
-}
stateQueueMint :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
stateQueueMint env = plam $ \hubData lockHashData authPolicyData ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ pconstr redeemer $ \arm fields ->
          let yield role = prequireYield # (pasByteStr # authPolicyData) # pconstant role # (pasInt # pat 0 fields) # tx
           in pcaseInt
                arm
                [ -- InitV1 { output_index }
                  pinitV1 env (pasByteStr # hubData) (pasByteStr # lockHashData) (pasByteStr # pat 0 purposeFields) tx fields
                , -- Deinit
                  pdeinitArm (pasByteStr # hubData) (pasByteStr # lockHashData) (pasByteStr # pat 0 purposeFields) tx
                , -- CommitBlockHeader { yield_to_ref_input_index, .. }
                  yield "StateQueueCommitYield"
                , -- RemoveFraudulentBlockHeader { yield_to_ref_input_index, .. }
                  yield "StateQueueFraudRemovalYield"
                , -- RemoveUnavailableBlockAfterTimeout { yield_to_ref_input_index, .. }
                  yield "StateQueueUnavailableYield"
                , -- MergeToConfirmedStateV1 { yield_to_ref_input_index, .. }
                  yield "StateQueueMergeYield"
                ]
      ]

{- | @InitV1@: the genesis root goes to the output at the redeemer's index,
with the unique Idle correction lock, both hub-oracle tokens minted once, and
a short validity range whose inclusive upper bound is the genesis time.
-}
pinitV1 ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pinitV1 env hub lockHash ownPolicy tx fields =
  pats [2, 4, 7] tx $ \case
    [outputsData, mintData, range] ->
      plet (pasList # outputsData) $ \outputs ->
        plet (pasMap # mintData) $ \mint ->
          plet (ptokens # hub # mint) $ \hubTokens ->
            -- No check that one lock token is minted: C1, the hub oracle
            -- policy mints as many lock tokens as hub tokens, and one hub
            -- token is required below (docs/cross-validator-facts.md).
              pguard (pisIdleLock # hub # lockHash # (puniqueLock # hub # outputs)) $
                pclosedBounds env.maxValidityRangeLength range $ \_ upper ->
                  -- `genesis_confirmed_state_v1` is None for a negative time.
                  pguard (0 #<= upper) $
                    -- `list.at` refuses a negative index.
                    pinit
                      (pquantity # hubName # hubTokens #== 1)
                      ownPolicy
                      confirmedStateName
                      (pindexFrom0 (pasInt # pat 0 fields) outputs)
                      mint
                      ( \_ _ rootData referenceScript ->
                          -- The root address is not checked: the Aiken root
                          -- validator ignores it.
                          pcheck (pnoReferenceScript referenceScript #&& pisGenesis # upper # rootData)
                      )
    _ -> perror

{- | The root data is exactly the genesis @ConfirmedState@ at the given time:
@Constr 0@ with the genesis header hash twice, the empty Merkle root, the time
twice, protocol version 0, no event blocks and the empty MMR root. Compared
field by field, which for a field of the expected kind is @==@ on the @Data@.
-}
pisGenesis :: Term s (PInteger :--> PData :--> PBool)
pisGenesis = phoistAcyclic $ plam $ \time rootData ->
  pconstr rootData $ \tag fields ->
    pguard (tag #== 0) $
      pnonEmpty fields $ \headerHash f1 ->
        pnonEmpty f1 $ \prevHeaderHash f2 ->
          pnonEmpty f2 $ \utxoRoot f3 ->
            pnonEmpty f3 $ \startTime f4 ->
              pnonEmpty f4 $ \endTime f5 ->
                pnonEmpty f5 $ \protocolVersion f6 ->
                  pnonEmpty f6 $ \eventBlocks f7 ->
                    pnonEmpty f7 $ \mmrRoot f8 ->
                      pisEmpty f8
                        #&& pasByteStr # headerHash #== genesisHeaderHash
                        #&& pasByteStr # prevHeaderHash #== genesisHeaderHash
                        #&& pasByteStr # utxoRoot #== emptyMerkleTreeRoot
                        #&& pasInt # startTime #== time
                        #&& pasInt # endTime #== time
                        #&& pasInt # protocolVersion #== 0
                        #&& pasInt # eventBlocks #== 0
                        #&& pasByteStr # mmrRoot #== mmrEmptyRoot

genesisHeaderHash, emptyMerkleTreeRoot, mmrEmptyRoot :: Term s PByteString
genesisHeaderHash = phexByteStr "00000000000000000000000000000000000000000000000000000000"
-- `env.empty_merkle_tree_root`, the same in every profile.
emptyMerkleTreeRoot = phexByteStr "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8"
mmrEmptyRoot = phexByteStr "0000000000000000000000000000000000000000000000000000000000000000"

{- | @Deinit@: both hub-oracle tokens are burned once, the unique Idle lock is
spent and not re-created, and the empty list's root is burned.
-}
pdeinitArm ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pdeinitArm hub lockHash ownPolicy tx =
  pats [0, 2, 4] tx $ \case
    [inputsData, outputsData, mintData] ->
      plet (pasList # inputsData) $ \inputs ->
        plet (pasMap # mintData) $ \mint ->
          plet (ptokens # hub # mint) $ \hubTokens ->
            pguard
              ( pquantity # hubName # hubTokens #== -1
                  -- No check that one lock token is burned: C1, as in InitV1.
                  #&& pisIdleLock # hub # lockHash # (puniqueLockInput # hub # inputs)
                  #&& pnoLockOutput # hub # (pasList # outputsData)
              )
              $ pdeinit ownPolicy confirmedStateName inputs mint (\_ _ _ -> pconstant ())
    _ -> perror

{- | @correction_lock.unique_output@ without its dedicated-output check: the one
output holding exactly one lock token. None, or more than one, fails.
-}
puniqueLock :: Term s (PByteString :--> PBuiltinList PData :--> PData)
puniqueLock = phoistAcyclic $ pfix $ \self -> plam $ \hub outputs ->
  pnonEmpty outputs $ \output rest ->
    pif (phasLock # hub # output) (pguard (pnoLockOutput # hub # rest) output) (self # hub # rest)

-- | @correction_lock.has_no_output@: no output holds exactly one lock token.
pnoLockOutput :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoLockOutput = phoistAcyclic $ pfix $ \self -> plam $ \hub outputs ->
  pcaseList outputs (pconstant True) $ \output rest ->
    pif (phasLock # hub # output) (pconstant False) (self # hub # rest)

{- | @output_is_dedicated@ and @decode_datum(lock) == Idle@: the lock sits at
@Script(lock hash)@ with no stake credential, holds Ada and the lock token
only, has no reference script, and its inline datum is @Idle@
(@Constr 0 []@). L3 to L5: the Ada entry is first and the rest of a ledger
value compares by its entries ('pisOnlyAsset'). The address is built by the
ledger, so comparing its parts is @==@ on the address.
-}
pisIdleLock :: Term s (PByteString :--> PByteString :--> PData :--> PBool)
pisIdleLock = phoistAcyclic $ plam $ \hub lockHash lock ->
  poutput lock $ \address value datum referenceScript ->
    pscriptUnstaked # lockHash # address
      #&& pnoReferenceScript referenceScript
      #&& pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # hub # lockName # rest)
      #&& pconstr (pinlineDatum datum) (\tag fields -> tag #== 0 #&& pisEmpty fields)

-- Spend -----------------------------------------------------------------------

{- | @state_queue.spend@. Every purpose but spending fails. The spent datum is
not read.

Parameters, in blueprint order: @state_queue_mint_script_hash@,
@m_availability_policy_id@ (an @Option<PolicyId>@), @fraud_proof_policy_id@.
-}
stateQueueSpend :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
stateQueueSpend env = plam $ \sqPolicyData mAvailability fraudPolicyData ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , plet (pat 0 purposeFields) $ \ownRef ->
          pconstr redeemer $ \arm fields ->
            pcaseInt
              arm
              [ -- LinkedListMutation: some state-queue token is minted or
                -- burned, so the state-queue policy runs.
                pcheck (phasPolicy # (pasByteStr # sqPolicyData) # (pasMap # pat 4 tx))
              , pavailabilityStatusUpdate mAvailability ownRef tx fields
              , precordCompletedFraud env (pasByteStr # sqPolicyData) (pasByteStr # fraudPolicyData) ownRef tx fields
              ]
      ]

{- | @AvailabilityStatusUpdate { state_queue_input_index,
state_queue_output_index, availability_mint_redeemer_index }@: the input at
the index is the one spent here, and the redeemer at the index is the
availability policy's, an @OpenChallenge@ or @CloseChallenge@ bound to the
same input and output indices.

The availability redeemer is read by position (fields 4 and 5 of
constructors 0 and 2), as the availability policy, which runs because the
transaction carries its redeemer, reads it (D1).
-}
pavailabilityStatusUpdate ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pavailabilityStatusUpdate mAvailability ownRef tx fields =
  pnonEmpty fields $ \inputIndexData afterInput ->
    pnonEmpty afterInput $ \outputIndexData afterOutput ->
      -- `expect Some(availability_policy_id)`: `None` (constructor 1) fails.
      pconstr mAvailability $ \optionTag optionFields ->
        pcaseInt
          optionTag
          [ pats [0, 9] tx $ \case
              [inputsData, redeemersData] ->
                plet (pasInt # inputIndexData) $ \inputIndex ->
                  -- `list.at` refuses a negative index, here and below.
                  pinput (pindexFrom0 inputIndex (pasList # inputsData)) $ \inputRef _ ->
                    pguard (poutRefEq # inputRef # ownRef) $
                      punpair (pindexFrom0 (pasInt # pat 0 afterOutput) (pasMap # redeemersData)) $ \redeemerPurpose availabilityRedeemer ->
                        -- `== Mint(availability_policy_id)` by its parts; the
                        -- ledger builds the purpose.
                        pguard
                          ( pconstr redeemerPurpose $ \purposeTag purposeFields ->
                              purposeTag #== 0 #&& pasByteStr # pat 0 purposeFields #== pasByteStr # pat 0 optionFields
                          )
                          $ pconstr availabilityRedeemer
                          $ \availabilityArm availabilityFields ->
                            let bound =
                                  pats [4, 5] availabilityFields $ \case
                                    [boundInput, boundOutput] ->
                                      pcheck
                                        ( pasInt # boundInput #== inputIndex
                                            #&& pasInt # boundOutput #== pasInt # outputIndexData
                                        )
                                    _ -> perror
                             in -- OpenChallenge, SettleTranche, CloseChallenge,
                                -- TimeoutChallenge.
                                pcaseInt availabilityArm [bound, perror, bound, perror]
              _ -> perror
          ]

{- | @RecordCompletedFraud { state_queue_input_index, state_queue_output_index,
fraud_proof_asset_name, m_fraud_proof_ref_input_index }@ with
@validate_completed_fraud_record@: the block node spent here is continued
unchanged but for @proven_fraud@, which becomes the completed proof's name,
inside the node's challenge window, with the proof token minted here or held
by a reference input, and no state-queue token minted or burned.
-}
precordCompletedFraud ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
precordCompletedFraud env sqPolicy fraudPolicy ownRef tx fields =
  pats [0, 1, 2, 4, 7] tx $ \case
    [inputsData, refsData, outputsData, mintData, range] ->
      pats [0, 1, 2, 3] fields $ \case
        [inputIndex, outputIndex, proofData, mRefIndex] ->
          plet (pasByteStr # proofData) $ \proof ->
            plet (pasMap # mintData) $ \mint ->
              -- `list.at` refuses a negative index, here and below.
              pinput (pindexFrom0 (pasInt # inputIndex) (pasList # inputsData)) $ \inputRef spent ->
                pguard (poutRefEq # inputRef # ownRef) $
                  -- The spent node, read by position (D1).
                  pnodeInfoShared sqPolicy blockPrefix blockPrefixLength spent $ \inAddress _ inName inNode inLink inScript ->
                    pauthenticateElement sqPolicy (pindexFrom0 (pasInt # outputIndex) (pasList # outputsData)) $
                      \outAddress _ outName outDatum outScript ->
                        pconstr inNode $ \_ inFields ->
                          pats [0, 1, 2, 3, 4] inFields $ \case
                            [header, blockTimeData, daCommitment, challenge, provenFraud] ->
                              plet (pasInt # blockTimeData) $ \blockTime ->
                                pguard
                                  ( -- `after_hash == header_hash`: the NFT names are
                                    -- equal, so the continued name has the block
                                    -- prefix the spent one was checked for.
                                    outName #== inName
                                      #&& plengthBS # proof #== 32
                                      -- `asset_name_to_header_hash`: the proof name
                                      -- after its four-byte category id.
                                      #&& psliceBS # 4 # 28 # proof #== pnodeKey blockPrefixLength inName
                                      #&& pconstr provenFraud (\tag _ -> tag #== 1)
                                      #&& pnoReferenceScript inScript
                                      #&& pnoReferenceScript outScript
                                      #&& inAddress #== outAddress
                                      #&& pinvert (phasPolicy # sqPolicy # mint)
                                  )
                                  $ pguard
                                    ( pclosedBounds env.maxValidityRangeLength range $ \lower upper ->
                                        blockTime #< lower #&& upper #< blockTime + pconstant env.blockMaturityDurationV1
                                    )
                                  $ pguard
                                    ( pconstr mRefIndex $ \optionTag optionFields ->
                                        pcaseInt
                                          optionTag
                                          [ -- Some(i): `get_proven_fraud_record_with_identity`.
                                            -- The proof UTxO's datum is not used, so it is
                                            -- not read (D1). L3: the Ada entry is first.
                                            pinput (pindexFrom0 (pasInt # pat 0 optionFields) (pasList # refsData)) $ \_ proofUtxo ->
                                              poutput proofUtxo $ \_ value _ _ ->
                                                pnonEmpty (pasMap # value) $ \_ rest -> pisOnlyAsset # fraudPolicy # proof # rest
                                          , -- None: the proof token is minted here.
                                            pquantity # proof # (ptokens # fraudPolicy # mint) #== 1
                                          ]
                                    )
                                  $ pcheck (pisMarked header blockTime daCommitment challenge proof inLink outDatum)
                            _ -> perror
        _ -> perror
    _ -> perror

{- | The continued element's datum is exactly
@Element { data: Node { ..spent node, proven_fraud: Some(proof) }, link }@ with
the spent node's fields and link. This is an output the transaction creates,
so its shape is checked in full: the header and challenge status are compared
with @equalsData@, the rest by their parts, which for a field of the expected
kind is @==@ on the @Data@.
-}
pisMarked ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pisMarked header blockTime daCommitment challenge proof inLink outDatum =
  pconstr outDatum $ \elementTag elementFields ->
    pnonEmpty elementFields $ \elementData afterData ->
      pnonEmpty afterData $ \outLink afterLink ->
        pconstr elementData $ \dataTag dataFields ->
          pnonEmpty dataFields $ \outNode afterNode ->
            pconstr outNode $ \nodeTag nodeFields ->
              pnonEmpty nodeFields $ \outHeader f1 ->
                pnonEmpty f1 $ \outBlockTime f2 ->
                  pnonEmpty f2 $ \outCommitment f3 ->
                    pnonEmpty f3 $ \outChallenge f4 ->
                      pnonEmpty f4 $ \outFraud f5 ->
                        pnoMore f5 $
                          pnoMore afterNode $
                            pnoMore afterLink $
                              elementTag #== 0
                                #&& dataTag #== 1
                                #&& nodeTag #== 0
                                #&& pasInt # outBlockTime #== blockTime
                                #&& pasByteStr # outCommitment #== pasByteStr # daCommitment
                                #&& pconstr outFraud (\tag fraudFields -> tag #== 0 #&& pnonEmpty fraudFields (\name more -> pisEmpty more #&& pasByteStr # name #== proof))
                                #&& psameOptionShared # inLink # outLink
                                #&& outHeader #== header
                                #&& outChallenge #== challenge
