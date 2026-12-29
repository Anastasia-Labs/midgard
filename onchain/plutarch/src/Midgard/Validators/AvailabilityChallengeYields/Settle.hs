{- | Port of the @settle@ validator of
@onchain/aiken/validators/availability-challenge-yields.ak@: the withdraw-zero
yield of the availability policy's @SettleTranche@ arm, with
@validate_settle_tranche@, @validate_settlement_status@ and
@timeout_carrier_lovelace@ (@lib/midgard/availability-challenge-validation.ak@).

A settlement folds the next tranche into the terminal accumulator: a receipt
(published) with its terminal carrier, or a thread still active at the
response deadline (timed out) with its latest carrier if it has one. It burns
the tranche token, consumes the thread and the carrier, and writes the terminal
back, the one output.

The availability mint redeemer is read by position (D1), as the mint handler
reads it. The challenge record, the spent terminal, the spent thread and the
carrier are read by position too: the open, the advance and this yield wrote
them and checked their shape. The terminal this yield writes is checked field
by field. This yield's own redeemer is not read.
-}
module Midgard.Validators.AvailabilityChallengeYields.Settle (availabilityYieldSettle) where

import Midgard.Lib.Availability (
  Descriptor (..),
  paramMaxSettlementFee,
  pchallengeSuffix,
  pdescriptor,
  phashData,
  pisBytes,
  pisInt,
  pisRecord,
  pisUnit,
  psameBool,
  ptrancheStart,
  pversion,
 )
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pisSingleToken,
  pmintRedeemer,
  pnoReferenceScript,
  poutput,
  pscriptContext,
  pscriptUnstaked,
  ptokens,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconsByte, pconstr, pconstrFields, pconstrOf, pguard, pisEmpty, pnoMore, pnonEmpty, (#&&))
import Midgard.Lib.Interval (plowerBound)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @availability_challenge_yields.settle@. Any purpose but withdrawing fails.

Parameters, in blueprint order: @availability_policy_id@,
@hub_oracle_policy_id@ and @parameters@ (an @availability.ParametersV1@
record, read by position). No profile constant is read: the response windows
enter only as @response_window_ms_v1(..) != None@, which depends on the
payload length alone.
-}
availabilityYieldSettle :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
availabilityYieldSettle = plam $ \ownD _hubD parameters ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt purpose [perror, perror, psettle ownD parameters tx]

{- | @SettleTranche { yield_to_ref_input_index, record_ref_input_index,
terminal_accumulator_input_index, terminal_accumulator_output_index,
tranche_input_index, carrier_input_index }@ with @validate_settle_tranche@.
-}
psettle :: Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s PUnit
psettle ownD parameters tx =
  pats [0, 1, 2, 3, 4, 7, 9] tx $ \case
    [inputsD, refsD, outputsD, feeD, mintD, range, redeemersD] ->
      plet (pasByteStr # ownD) $ \own ->
        -- `get_unique_mint_redeemer`: the first redeemer of Mint(own policy).
        -- L10: there is at most one.
        pconstr (pmintRedeemer # own # (pasMap # redeemersD)) $ \arm fields ->
          pguard (arm #== 1) $
            pats [1, 2, 3, 4, 5] fields $ \case
              [recordIndexD, terminalInD, terminalOutD, trancheInD, carrierD] ->
                plet (pasList # inputsD) $ \inputs ->
                  plet (pconstrFields parameters) $ \params ->
                    plet (pasInt # terminalInD) $ \terminalIn ->
                      plet (pasInt # trancheInD) $ \trancheIn ->
                        pinput (pindexFrom0 (pasInt # recordIndexD) (pasList # refsD)) $ \_ recordUtxo ->
                          poutput recordUtxo $ \_ recordValue recordDatum _ ->
                            plet (pasByteStr # pat 1 (pconstrFields (pinlineDatum recordDatum))) $ \name ->
                              -- S6: DACH token authentication alone establishes script
                              -- address, 32-byte name, exact record lovelace, and
                              -- canonical commitment. L3: the Ada entry is first.
                              pguard (pnonEmpty (pasMap # recordValue) (\_ recordRest -> pisOnlyAsset # own # name # recordRest)) $
                                pconstr carrierD $ \carrierTag carrierFields ->
                                  pguard
                                    -- Two inputs without a carrier, three with one. No
                                    -- distinctness of the terminal, tranche and carrier
                                    -- indices: the terminal holds exactly its DACT token, the
                                    -- thread exactly its DT token, the carrier Ada only.
                                    (pcaseInt carrierTag [plengthIs 3 inputs, plengthIs 2 inputs])
                                    $ pterminalIn own inputs terminalIn name
                                    $ \terminal ->
                                      pinput (pindexFrom0 trancheIn inputs) $ \trancheRef trancheUtxo ->
                                        poutput trancheUtxo $ \_ trancheValue trancheDatum _ ->
                                          pnonEmpty (pasMap # trancheValue) $ \trancheAda trancheRest ->
                                            -- S6: DT token authentication establishes script
                                            -- address, no reference script, and matching
                                            -- challenge fields & canonical descriptor.
                                            -- L3: the Ada entry is first.
                                            pguard (pisOnlyAsset # own # tTrancheName terminal # trancheRest) $
                                              plet
                                                ( plam $ \status timedOut carrierLovelace ->
                                                    pwrite
                                                      own
                                                      params
                                                      (pasList # outputsD)
                                                      (pasInt # terminalOutD)
                                                      (pasInt # feeD)
                                                      (pasMap # mintD)
                                                      terminal
                                                      name
                                                      (padaOf trancheAda + carrierLovelace)
                                                      status
                                                      timedOut
                                                )
                                                $ \k ->
                                                  psettlement
                                                    own
                                                    inputs
                                                    range
                                                    carrierTag
                                                    carrierFields
                                                    terminal
                                                    name
                                                    trancheRef
                                                    (pinlineDatum trancheDatum)
                                                    k
              _ -> perror
    _ -> perror

-- | Whether a list has exactly this many elements.
plengthIs :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
plengthIs n xs
  | n <= 0 = pisEmpty xs
  | otherwise = pcaseList xs (pconstant False) (\_ rest -> plengthIs (n - 1) rest)

-- | The spent terminal accumulator's fields this yield uses.
data Terminal s = Terminal
  { tDiD, tHhD, tNextD, tFoldedD, tTimedOutD, tDetachedD :: Term s PData
  , tDi, tHh, tChallenger :: Term s PByteString
  , tNext, tDeadline, tRemaining :: Term s PInteger
  , tTrancheName, tName :: Term s PByteString
  }

{- | The terminal accumulator input at the index, authenticated by its @DACT@
token. Under S6 (@docs/cross-validator-facts.md@), holding the sole
@DACT@ token guarantees script address, no reference script, @Ada == remaining@,
32-byte folded accumulator, and matching @di@, @hh@, @name@, @deadline@, and
@challenger@ written by @OpenChallenge@ and preserved by @SettleTranche@ and
@DetachTerminal@.
-}
pterminalIn ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString ->
  (Terminal s -> Term s PUnit) ->
  Term s PUnit
pterminalIn own inputs terminalIn name k =
  pinput (pindexFrom0 terminalIn inputs) $ \_ terminalUtxo ->
    poutput terminalUtxo $ \_ value datum _ ->
      pats [0, 1, 3, 4, 5, 6, 7, 8, 9] (pconstrFields (pinlineDatum datum)) $ \case
        [diD, hhD, nextD, foldedD, timedOutD, deadlineD, challengerD, remainingD, detachedD] ->
          plet (pasInt # nextD) $ \next ->
            -- `tranche_asset_name_v1` and `terminal_accumulator_asset_name_v1`:
            -- S6 guarantees `name` is 32 bytes; `pconsByte` refuses negative `next`.
            plet (pchallengeSuffix name) $ \suffix ->
              plet (pconstant "DACT" <> suffix) $ \terminalName ->
                -- L3: the Ada entry is first.
                pguard (pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # own # terminalName # rest)) $
                  plet (pconstant "DT" <> suffix <> pconsByte # next # pconstant "\x00") $ \trancheName ->
                    plet (pasByteStr # diD) $ \di ->
                      plet (pasByteStr # hhD) $ \hh ->
                        plet (pasInt # deadlineD) $ \deadline ->
                          plet (pasByteStr # challengerD) $ \challenger ->
                            plet (pasInt # remainingD) $ \remaining ->
                              k
                                Terminal
                                  { tDiD = diD
                                  , tHhD = hhD
                                  , tNextD = nextD
                                  , tFoldedD = foldedD
                                  , tTimedOutD = timedOutD
                                  , tDetachedD = detachedD
                                  , tDi = di
                                  , tHh = hh
                                  , tChallenger = challenger
                                  , tNext = next
                                  , tDeadline = deadline
                                  , tRemaining = remaining
                                  , tTrancheName = trancheName
                                  , tName = terminalName
                                  }
        _ -> perror

{- | @validate_settlement_status@: the thread (authenticated by its @DT@ token,
S6) carries its canonical descriptor directly and is either a receipt whose
terminal carrier is the carrier input, or active at or past the response
deadline, with its latest carrier as the carrier input or with none, standing
at the tranche's start. Calls the continuation with the terminal status (as
@Data@), whether the tranche timed out, and the carrier's lovelace.
-}
psettlement ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Terminal s ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s (PData :--> PBool :--> PInteger :--> PUnit) ->
  Term s PUnit
psettlement own inputs range carrierTag carrierFields terminal name threadRef thread k =
  pconstr thread $ \threadTag fields ->
    -- The carrier at `carrier_input_index`, created by the transaction that
    -- created the thread, at the given output index.
    plet
      ( plam $ \outputIndex ->
          pinput (pindexFrom0 (pasInt # pat 0 carrierFields) inputs) $ \carrierRef carrierUtxo ->
            pnonEmpty (pconstrFields carrierRef) $ \carrierTxId afterTxId ->
              pguard
                ( pasByteStr # carrierTxId #== pasByteStr # pat 0 (pconstrFields threadRef)
                    #&& pasInt # pat 0 afterTxId #== outputIndex
                )
                carrierUtxo
      )
      $ \carrierAt ->
        pcaseInt
          threadTag
          [ -- Active { _, _, _, descriptor, next_offset, accumulator,
            -- latest_carrier_output_index, _, _ }
            -- S6: DT token authentication guarantees matching di/hh/name/
            -- challenger/deadline and canonical descriptor.
            pats [3, 4, 5, 6] fields $ \case
              [descriptorF, offsetD, accD, latestD] ->
                pdescriptor False descriptorF $ \d ->
                  plet (pasInt # offsetD) $ \offset ->
                    plet (pasByteStr # accD) $ \acc ->
                      pconstr latestD $ \latestTag latestFields ->
                        pguard (tDeadline terminal #<= plowerBound range) $
                          k
                            # pconstrOf 1 [offsetD, accD]
                            # pconstant True
                            # pcaseInt
                              carrierTag
                              [ -- Some(i): the latest carrier, which must be recorded.
                                pguard (latestTag #== 0) $
                                  pcarrier own (carrierAt # (pasInt # pat 0 latestFields)) (tDi terminal) (tHh terminal) name d acc offset
                              , -- None: no carrier recorded, the thread at its start.
                                pguard
                                  ( latestTag #== 1
                                      #&& offset #== dStart d
                                      #&& acc #== ptrancheStart (tDiD terminal) (tHhD terminal) d
                                  )
                                  0
                              ]
              _ -> perror
          , -- Receipt { _, _, _, descriptor, terminal_accumulator,
            -- terminal_carrier_output_index, _ }
            pats [3, 4, 5] fields $ \case
              [descriptorF, terminalD, carrierIndexD] ->
                pdescriptor False descriptorF $ \d ->
                  plet (pasByteStr # terminalD) $ \terminalAcc ->
                    -- `expect Some(carrier_index)`
                    pguard (carrierTag #== 0 #&& terminalAcc #== dTerminal d) $
                      k
                        # pconstrOf 0 [terminalD]
                        # pconstant False
                        # pcarrier own (carrierAt # (pasInt # carrierIndexD)) (tDi terminal) (tHh terminal) name d terminalAcc (dStart d + dLength d)
              _ -> perror
          ]

{- | @timeout_carrier_lovelace@ for @Some(carrier)@: the carrier sits at
@from_script(own)@ with lovelace only and no reference script, and its
publication is this challenge's, of this tranche, ends at the expected offset
with the expected accumulator. Its lovelace.

The publication is read by position (D1): the advance that wrote it checked
its shape, and the carrier is consumed with nothing of it written.
-}
pcarrier ::
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Descriptor s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger
pcarrier own carrier di hh name d acc offset =
  poutput carrier $ \address value datum referenceScript ->
    pnonEmpty (pasMap # value) $ \ada rest ->
      pats [0, 1, 2, 3, 5, 6, 11] (pconstrFields (pinlineDatum datum)) $ \case
        [diP, hhP, nameP, indexP, offsetP, lengthP, nextP] ->
          pguard
            ( pscriptUnstaked # own # address
                #&& pnoReferenceScript referenceScript
                -- L3: the Ada entry is first; nothing follows it.
                #&& pisEmpty rest
                #&& pasByteStr # diP #== di
                #&& pasByteStr # hhP #== hh
                #&& pasByteStr # nameP #== name
                #&& pasInt # indexP #== dIndex d
                #&& pasByteStr # nextP #== acc
                #&& pasInt # offsetP + pasInt # lengthP #== offset
            )
            (padaOf ada)
        _ -> perror

{- | The burn, the fee and the one output: the terminal accumulator written
back at @from_script(own)@ with no reference script, holding its token and
@remaining + thread lovelace + carrier lovelace - fee@, a positive amount, with
the datum exactly the spent one advanced past this tranche:
@TerminalAccumulatorDatumV1 { ..spent, next_tranche_index: index + 1,
folded_terminal_accumulator: fold(spent, index, status),
has_timed_out_tranche: spent || timed out, remaining_challenger_lovelace }@,
constructor 0 and ten fields of their kinds. A write: the next settle, the
close, the timeout, the detach and the state queue's removal yields read it by
position.
-}
pwrite ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Terminal s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool ->
  Term s PUnit
pwrite own params outputs terminalOut feeT mint terminal name released status timedOut =
  plet feeT $ \fee ->
    plet (tRemaining terminal + released - fee) $ \lovelace ->
      -- `list.length(tx.outputs) == 1`, and `output_at` of index 0.
      pnonEmpty outputs $ \output more ->
        pnoMore more $
          poutput output $ \address value datum referenceScript ->
            pnonEmpty (pasMap # value) $ \ada rest ->
              pcheck
                ( terminalOut #== 0
                    -- L13: the fee is a plain integer.
                    #&& 0 #< fee
                    #&& fee #<= pasInt # pat paramMaxSettlementFee params
                    -- No `0 < lovelace`: L6, the output's lovelace, which must
                    -- equal it, is positive.
                    -- `mint_pairs(tx.mint, own) == [Pair(tranche, -1)]`
                    #&& pisSingleToken # tTrancheName terminal # (-1) # (ptokens # own # mint)
                    #&& pscriptUnstaked # own # address
                    #&& pnoReferenceScript referenceScript
                    -- L3: the Ada entry is first.
                    #&& padaOf ada #== lovelace
                    #&& pisOnlyAsset # own # tName terminal # rest
                    #&& pisRecord
                      0
                      [ pisBytes (tDi terminal)
                      , pisBytes (tHh terminal)
                      , pisBytes name
                      , pisInt (tNext terminal + 1)
                      , -- `fold_terminal_accumulator_v1`: the spent fields are read
                        -- as their kinds, so their Data is what Aiken serialises.
                        pisBytes
                          ( phashData
                              (pconstant "MidgardDaAvailabilityTerminalStepV1")
                              (pconstrOf 0 [pversion, tFoldedD terminal, tNextD terminal, status])
                          )
                      , -- `has_timed_out_tranche || timed_out`: the spent flag is
                        -- False or True.
                        pisUnit (pif (pconstr (tTimedOutD terminal) (\tag _ -> pcaseInt tag [timedOut, pconstant True])) 1 0)
                      , pisInt (tDeadline terminal)
                      , pisBytes (tChallenger terminal)
                      , pisInt lovelace
                      , psameBool (tDetachedD terminal)
                      ]
                      (pinlineDatum datum)
                )
