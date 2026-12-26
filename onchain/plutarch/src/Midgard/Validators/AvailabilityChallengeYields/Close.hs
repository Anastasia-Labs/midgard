{- | Port of the @close@ validator of
@onchain/aiken/validators/availability-challenge-yields.ak@, with
@validate_close_challenge@ (@lib/midgard/availability-challenge-validation.ak@)
and the parts of @availability-challenge.ak@, @state-queue.ak@,
@hub-oracle.ak@ and @common/utils.ak@ it reaches.

The withdraw-zero yield of the availability policy's @CloseChallenge@ arm:
the record and terminal accumulator of a challenge whose every tranche was
published are spent and their tokens burned, the challenged state-queue node
is marked @Published@, and the challenger gets the rest of the bond and the
record's lovelace back in one output. When a correction has already removed
the header (the terminal is detached), there is no node to mark.

The parts the timeout yield shares are in "Midgard.Lib.AvailabilityClosing".
-}
module Midgard.Validators.AvailabilityChallengeYields.Close (availabilityYieldClose) where

import Midgard.Lib.AvailabilityClosing (Challenge (..), pchallenge, pchallenged, prefund)
import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, pisOnlyAsset, pmintRedeemer, pnoReferenceScript, poutput, pscriptContext)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcheck, pconstr, pconstrFields, pguard, pisEmpty, pnonEmpty, psameOption, (#&&), (#/=))
import Midgard.Lib.Hub (phubFields)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @availability_challenge_yields.close@. Every purpose but rewarding fails.
The yield redeemer (@Yield@) is not read (D1).

Parameters, in blueprint order: @availability_policy_id@,
@hub_oracle_policy_id@ and @parameters@ (an @availability.ParametersV1@
record, read by position).
-}
availabilityYieldClose :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
availabilityYieldClose = plam $ \availabilityD hubD parameters ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , plet (pasByteStr # availabilityD) $ \own ->
          plet (pasByteStr # hubD) $ \hub -> pclose own hub parameters tx
      ]

{- | @CloseChallenge { hub_oracle_ref_input_index, record_input_index,
terminal_accumulator_input_index, state_queue_input_index,
state_queue_output_index, challenger_refund_output_index }@, the availability
policy's mint redeemer, read by position (D1): the policy's mint handler and
its @Coordinate@ spends read the same fields with the same meaning.
-}
pclose :: Term s PByteString -> Term s PByteString -> Term s PData -> Term s (PBuiltinList PData) -> Term s PUnit
pclose own hub parameters tx =
  pats [0, 1, 2, 3, 4, 9] tx $ \case
    [inputsD, refsD, outputsD, feeD, mintD, redeemersD] ->
      pconstr (pmintRedeemer # own # (pasMap # redeemersD)) $ \arm fields ->
        pguard (arm #== 2) $
          pats [1, 2, 3, 4, 5, 6] fields $ \case
            [hubIndexD, recordIndexD, terminalIndexD, sqInD, sqOutD, refundD] ->
              -- ParametersV1: response_geometry, max_close_fee_lovelace,
              -- challenge_record_lovelace.
              pats [0, 6, 11] (pconstrFields parameters) $ \case
                [geometry, maxFeeD, recordLovelaceD] ->
                  plet (pasInt # feeD) $ \fee ->
                    plet (pasInt # recordLovelaceD) $ \recordLovelace ->
                      plet (pasInt # recordIndexD) $ \recordIndex ->
                        plet (pasInt # terminalIndexD) $ \terminalIndex ->
                          plet (pasList # inputsD) $ \inputs ->
                            plet (pasList # outputsD) $ \outputs ->
                              pchallenge own hub geometry recordLovelace inputs recordIndex terminalIndex (pasMap # mintD) fee $ \c ->
                                pnonEmpty (chTerminalRest c) $ \detachedD _ ->
                                  pconstr detachedD $ \detached _ ->
                                    pcheck
                                      ( fee #<= pasInt # maxFeeD
                                          #&& fee #< chRemaining c
                                          #&& pcaseInt
                                            detached
                                            [ -- The header is still queued: mark its node Published.
                                              plet (pasInt # sqInD) $ \sqIn ->
                                                plet (pasInt # sqOutD) $ \sqOut ->
                                                  -- `!has_timed_out_tranche`: False is constructor 0.
                                                  pconstr (chTimedOut c) (\timedOut _ -> timedOut #== 0)
                                                    #&& pcount 3 inputs
                                                    #&& pcount 2 outputs
                                                    #&& recordIndex #/= sqIn
                                                    #&& sqIn #/= terminalIndex
                                                    #&& pasInt # refundD #/= sqOut
                                                    -- `hub_datum` is bound by a `let` used only here, so the
                                                    -- Aiken build reads the hub reference on this branch alone.
                                                    #&& ppublish
                                                      (pasByteStr # pat 4 (phubFields hub (pasList # refsD) (pasInt # hubIndexD)))
                                                      inputs
                                                      outputs
                                                      sqIn
                                                      sqOut
                                                      c
                                            , -- Detached: every tranche has settled and a correction removed
                                              -- the header, so there is no node to mark and no second pool debit.
                                              pcount 2 inputs #&& pcount 1 outputs
                                            ]
                                          -- The challenger recovers the unspent bond and the record's lovelace.
                                          #&& prefund outputs (pasInt # refundD) (chChallenger c) (chRemaining c - fee + recordLovelace)
                                      )
                _ -> perror
            _ -> perror
    _ -> perror

-- | Whether a list has exactly the given number of elements.
pcount :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
pcount n xs
  | n <= 0 = pisEmpty xs
  | otherwise = pnonEmpty xs $ \_ rest -> pcount (n - 1) rest

-- The state-queue node ----------------------------------------------------------

{- | @state_queue.validate_da_availability_status_transition@ from
@Some(Challenged { challenge })@ to @Some(Published { terminal_commitment })@
with @terminal_commitment = published_terminal_commitment_v1(commitment)@.

The node input at the index holds Ada and exactly its block token
(@"MBLC" ++ header hash@, the node key being the header hash), and its
datum, read by position (D1), carries the commitment's hash and the
challenge. The output at the index is that node at the same address with no
reference script, Ada and the same token, and a datum written exactly:
@Element { Node { node }, link }@ with the spent link, and the node with the
spent header (compared as @Data@), commit time, commitment hash and fraud
marker and the new status. The state queue reads the node by position and
trusts this write (its @AvailabilityStatusUpdate@ arm checks only the
indices); merges and removals read the status and the rest.
-}
ppublish ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Challenge s ->
  Term s PBool
ppublish sq inputs outputs sqIn sqOut c =
  plet (pconstant "MBLC" <> chHeaderHash c) $ \nodeName ->
    plet (pserialiseData # chCommitment c) $ \serialised ->
      plet (pblake2b_256 # serialised) $ \commitmentHash ->
        pinput (pindexFrom0 sqIn inputs) $ \_ nodeIn ->
          poutput nodeIn $ \inAddress inValue inDatum _ ->
            poutput (pindexFrom0 sqOut outputs) $ \outAddress outValue outDatum outScript ->
              pnonEmpty (pconstrFields (pinlineDatum inDatum)) $ \inData afterInData ->
                pconstr inData $ \inDataTag inDataFields ->
                  pats [0, 1, 2, 3, 4] (pconstrFields (pnonEmpty inDataFields const)) $ \case
                    [header, blockTime, daCommitment, status, provenFraud] ->
                      -- `expect Some(header_hash)`: a node, not the root.
                      inDataTag #== 1
                        #&& inAddress #== outAddress
                        #&& pnoReferenceScript outScript
                        -- L3: the Ada entry is first.
                        #&& pnonEmpty (pasMap # inValue) (\_ rest -> pisOnlyAsset # sq # nodeName # rest)
                        #&& pnonEmpty (pasMap # outValue) (\_ rest -> pisOnlyAsset # sq # nodeName # rest)
                        #&& pasByteStr # daCommitment #== commitmentHash
                        #&& pchallenged # 0 # chName c # status
                        #&& pconstr
                          (pinlineDatum outDatum)
                          ( \elementTag elementFields ->
                              elementTag #== 0
                                #&& pnonEmpty elementFields (\outData afterOutData ->
                                  pnonEmpty afterOutData (\outLink more ->
                                    pisEmpty more
                                      #&& psameOption (pnonEmpty afterInData const) outLink
                                      #&& pconstr outData (\outDataTag outDataFields ->
                                        outDataTag #== 1
                                          #&& pnonEmpty outDataFields (\outNode moreData ->
                                            pisEmpty moreData
                                              #&& pconstr outNode (\nodeTag nodeFields ->
                                                nodeTag #== 0
                                                  #&& pnonEmpty nodeFields (\header' r0 ->
                                                    header' #== header
                                                      #&& pnonEmpty r0 (\blockTime' r1 ->
                                                        pasInt # blockTime' #== pasInt # blockTime
                                                          #&& pnonEmpty r1 (\daCommitment' r2 ->
                                                            pasByteStr # daCommitment' #== commitmentHash
                                                              #&& pnonEmpty r2 (\status' r3 ->
                                                                pchallenged # 1 # (pblake2b_256 # (pconstant "MidgardDaAvailabilityPublishedV1" <> serialised)) # status'
                                                                  #&& pnonEmpty r3 (\provenFraud' r4 -> pisEmpty r4 #&& psameOption provenFraud provenFraud'))))))))))
                          )
                    _ -> perror
