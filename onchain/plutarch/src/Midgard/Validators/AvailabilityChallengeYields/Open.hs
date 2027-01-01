{- | Port of the @open@ validator of
@onchain/aiken/validators/availability-challenge-yields.ak@: the withdraw-zero
yield of the availability policy's @OpenChallenge@ arm, with
@validate_open_challenge@ (@lib/midgard/availability-challenge-validation.ak@),
the parts of @lib/midgard/availability-challenge.ak@ it reaches and
@state_queue.validate_da_challenge_open_transition_v1@.

The availability mint handler only requires this script to withdraw zero, so
everything an open must satisfy is checked here. The open writes four kinds of
datum that later scripts read by position and trust: the challenge record, the
first tranche threads, the terminal accumulator and the challenged state-queue
node. Each is checked to be exactly the datum Aiken expects, constructor
indexes and field counts included.

The availability mint redeemer is read by position (D1): the mint handler
reads its constructor and field 0, the state queue's @AvailabilityStatusUpdate@
fields 4 and 5, and this yield fields 1 to 8, all with the same meaning. This
yield's own redeemer (@YieldRedeemerV1@, no fields) is not read.
-}
module Midgard.Validators.AvailabilityChallengeYields.Open (availabilityYieldOpen) where

import Midgard.Env (Env (..))
import Midgard.Lib.Availability (
  Descriptor (..),
  fullPayloadMaxBytes,
  paramChallengeRecordLovelace,
  paramGeometry,
  paramMaxPublicationFee,
  paramMaxSettlementFee,
  pcanonicalDescriptor,
  pchallengeSuffix,
  pdescriptor,
  pgeometryIs,
  phashData,
  pisBytes,
  pisInt,
  pisRecord,
  pisUnit,
  ptrancheStart,
  pversion,
 )
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pmintRedeemer,
  pnoReferenceScript,
  poutput,
  pscriptContext,
  pscriptUnstaked,
  psignedBy,
  ptokens,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropList,
  pguard,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  psameOptionShared,
  punpair,
  (#&&),
 )
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.LinkedList (pauthenticateElement, pnodeInfoShared, pnodeKey)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants of availability-challenge.ak ----------------------------------------

smallPayloadMaxBytes :: Integer
smallPayloadMaxBytes = 64 * 1024

-- ParametersV1 field positions; the others are in "Midgard.Lib.Availability".
paramChallengerBond, paramMaxOpenFee, paramMaxCloseFee, paramMaxTimeoutFee :: Integer
paramChallengerBond = 2
paramMaxOpenFee = 3
paramMaxCloseFee = 6
paramMaxTimeoutFee = 7

{- | @availability_challenge_yields.open@. Any purpose but withdrawing fails.

Parameters, in blueprint order: @availability_policy_id@,
@hub_oracle_policy_id@ and @parameters@ (an @availability.ParametersV1@
record, read by position).
-}
availabilityYieldOpen :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
availabilityYieldOpen env = plam $ \ownD hubD parameters ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt purpose [perror, perror, popen env ownD hubD parameters tx]

-- Values ----------------------------------------------------------------------

-- | A token entry of a value or mint map with this name and quantity.
ptokenIs :: Term s PByteString -> Term s PInteger -> Term s (PBuiltinPair PData PData) -> Term s PBool
ptokenIs name quantity entry = punpair entry $ \k v -> pasByteStr # k #== name #&& pasInt # v #== quantity

-- OpenChallenge ---------------------------------------------------------------

{- | @OpenChallenge { yield_to_ref_input_index, hub_oracle_ref_input_index,
record_output_index, challenger_input_index, state_queue_input_index,
state_queue_output_index, first_tranche_output_index,
terminal_accumulator_output_index, challenger }@ with
@validate_open_challenge@.
-}
popen :: Env -> Term s PData -> Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s PUnit
popen env ownD hubD parameters tx =
  pats [0, 1, 2, 3, 4, 7, 8, 9] tx $ \case
    [inputsD, refsD, outputsD, feeD, mintD, range, signersD, redeemersD] ->
      plet (pasByteStr # ownD) $ \own ->
        -- `get_unique_mint_redeemer`: the first redeemer of Mint(own policy).
        -- L10: there is at most one.
        pconstr (pmintRedeemer # own # (pasMap # redeemersD)) $ \arm fields ->
          pguard (arm #== 0) $
            pats [1, 2, 3, 4, 5, 6, 7, 8] fields $ \case
              [hubIndexD, recordOutD, challengerInD, sqInD, sqOutD, firstD, terminalOutD, challengerD] ->
                plet (pasList # inputsD) $ \inputs ->
                  plet (pasList # outputsD) $ \outputs ->
                    plet (pconstrFields parameters) $ \params ->
                      plet (pasInt # challengerInD) $ \challengerIn ->
                        plet (pasInt # sqOutD) $ \sqOut ->
                          plet (pasInt # recordOutD) $ \recordOut ->
                            plet (pasInt # terminalOutD) $ \terminalOut ->
                              plet (pasInt # feeD) $ \fee ->
                                plet (pasByteStr # challengerD) $ \challenger ->
                                  pinput (pindexFrom0 challengerIn inputs) $ \challengerRef challengerOut ->
                                    -- `challenge_asset_name_v1`: the outref as the
                                    -- ledger builds it is the Data Aiken serialises.
                                    plet (pconstant "DACH" <> pblake2b_224 # (pserialiseData # challengerRef)) $ \name ->
                                      pclosedBounds env.maxValidityRangeLength range $ \_ upper ->
                                        plet (pasInt # sqInD) $ \sqIn ->
                                          pguard
                                            ( -- L13: the fee is a plain integer.
                                              0 #< fee
                                                #&& fee #<= pasInt # pat paramMaxOpenFee params
                                                #&& pinvert (challengerIn #== sqIn)
                                                -- No `record != node`, `terminal != record`,
                                                -- `terminal != node` output check: each holds exactly
                                                -- one token and the names differ (DACH, DACT, MBLC).
                                                #&& psignedBy # challenger # (pasList # signersD)
                                                -- `payment_credential == VerificationKey(challenger)`
                                                #&& pconstr
                                                  (pat 0 (pconstrFields (pat 0 (pconstrFields challengerOut))))
                                                  (\tag credential -> tag #== 0 #&& pasByteStr # pat 0 credential #== challenger)
                                            )
                                            $ poutput (pindexFrom0 recordOut outputs)
                                            $ \recordAddress recordValue recordDatum recordScript ->
                                              pnonEmpty (pasMap # recordValue) $ \recordAda recordRest ->
                                                pguard
                                                  ( pscriptUnstaked # own # recordAddress
                                                      -- L3: the Ada entry is first.
                                                      #&& padaOf recordAda #== pasInt # pat paramChallengeRecordLovelace params
                                                      #&& pisOnlyAsset # own # name # recordRest
                                                      #&& pnoReferenceScript recordScript
                                                  )
                                                  $ plet (pasByteStr # hubD)
                                                  $ \hub ->
                                                    precord
                                                      env
                                                      own
                                                      hub
                                                      params
                                                      inputs
                                                      outputs
                                                      (pasList # refsD)
                                                      (pasInt # hubIndexD)
                                                      sqIn
                                                      sqOut
                                                      (pasInt # firstD)
                                                      terminalOut
                                                      (ptokens # own # (pasMap # mintD))
                                                      name
                                                      challenger
                                                      upper
                                                      (pinlineDatum recordDatum)
              _ -> perror
    _ -> perror

{- | The record's datum, which this open writes, and everything that depends on
its commitment.

The record is exactly @ChallengeRecordV1 { commitment, challenge_asset_name,
challenger, opened_at, response_deadline }@: constructor 0, five fields, the
commitment exactly a @CommitmentV1@ of its kinds (constructor 0, six fields,
the geometry the parameters', every descriptor constructor 0 with six fields).
The settle, close and timeout yields read it by position and the correction
lock reads its name, the commitment's header hash and the deadline by
position, trusting this write.
-}
precord ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PUnit
precord env own hub params inputs outputs refs hubIndex sqIn sqOut firstT terminalOut mint name challenger upper record =
  pconstr record $ \recordTag recordFields ->
    pnonEmpty recordFields $ \commitmentD r0 ->
      pnonEmpty r0 $ \nameF r1 ->
        pnonEmpty r1 $ \challengerF r2 ->
          pnonEmpty r2 $ \openedF r3 ->
            pnonEmpty r3 $ \deadlineF r4 ->
              pnoMore r4 $
                pconstr commitmentD $ \commitmentTag commitmentFields ->
                  pnonEmpty commitmentFields $ \versionD c0 ->
                    pnonEmpty c0 $ \diD c1 ->
                      pnonEmpty c1 $ \hhD c2 ->
                        pnonEmpty c2 $ \payloadD c3 ->
                          pnonEmpty c3 $ \geometryD c4 ->
                            pnonEmpty c4 $ \descriptorsD c5 ->
                              pnoMore c5 $
                                plet (pasByteStr # diD) $ \di ->
                                  plet (pasByteStr # hhD) $ \hh ->
                                    plet (pasInt # payloadD) $ \payload ->
                                      plet firstT $ \first ->
                                        pats [0, 1, 2] (pconstrFields (pat paramGeometry params)) $ \case
                                          [chunkP, trancheP, maxCountP] ->
                                            plet (pasInt # chunkP) $ \chunkLength ->
                                              plet (pasInt # trancheP) $ \trancheLength ->
                                                -- `response_deadline_v1`: `None` for a
                                                -- negative opening time; the payload
                                                -- class is checked below.
                                                plet (upper + presponseWindow env payload) $ \deadline ->
                                                  pguard
                                                    ( recordTag #== 0
                                                        #&& commitmentTag #== 0
                                                        #&& pasByteStr # nameF #== name
                                                        #&& pasByteStr # challengerF #== challenger
                                                        #&& pasInt # openedF #== upper
                                                        #&& pasInt # deadlineF #== deadline
                                                        #&& 0 #<= upper
                                                        -- `commitment_is_canonical_v1`, but for the
                                                        -- descriptors, which the walk checks.
                                                        #&& pasInt # versionD #== 1
                                                        -- No 28-byte length of the identity: it must equal
                                                        -- a parameter (docs/cross-validator-facts.md,
                                                        -- "Trusted parameters").
                                                        #&& plengthBS # hh #== 28
                                                        -- `response_window_ms_v1(payload) != None`
                                                        #&& 0 #< payload
                                                        #&& payload #<= pconstant fullPayloadMaxBytes
                                                        #&& pgeometryIs chunkLength trancheLength (pasInt # maxCountP) geometryD
                                                        #&& di #== hub
                                                    )
                                                    $ pchallengeNode
                                                      (phubStateQueue hub refs hubIndex)
                                                      inputs
                                                      outputs
                                                      sqIn
                                                      sqOut
                                                      hh
                                                      (pblake2b_256 # (pserialiseData # commitmentD))
                                                      name
                                                    $ \blockTime ->
                                                      pguard (upper #< blockTime + pconstant env.daChallengeWindowMsV1) $
                                                        pthreads
                                                          own
                                                          params
                                                          outputs
                                                          first
                                                          terminalOut
                                                          mint
                                                          name
                                                          challenger
                                                          deadline
                                                          diD
                                                          hhD
                                                          di
                                                          hh
                                                          payload
                                                          trancheLength
                                                          chunkLength
                                                          (pasList # descriptorsD)
                                          _ -> perror

{- | @response_window_ms_v1@ for a payload of 1 to @full_payload_max_bytes_v1@
bytes (the caller refuses any other). The profile's two windows are compared
here, in Haskell: a profile where they are equal compiles no branch on the
payload length, one where they differ compiles it.
-}
presponseWindow :: Env -> Term s PInteger -> Term s PInteger
presponseWindow env payload
  | env.smallResponseWindowMsV1 == env.fullResponseWindowMsV1 = pconstant env.smallResponseWindowMsV1
  | otherwise =
      pif
        (payload #<= pconstant smallPayloadMaxBytes)
        (pconstant env.smallResponseWindowMsV1)
        (pconstant env.fullResponseWindowMsV1)

{- | The mint, the tranche threads and the terminal accumulator.

The challenger's bond is split as @tranche_initial_lovelaces_v1@ splits it.
That needs the descriptor count and the total chunk count before the first
tranche, which Aiken takes from two walks of the descriptors. Here they come
from the payload length: the canonical descriptors (checked by the walk, which
fails otherwise) are @n = ceil(payload / tranche length)@ tranches, all of the
tranche length but the last, of @payload - (n - 1) * tranche length@ bytes,
and each publishes @ceil(length / chunk length)@ chunks, its @chunk_count@. So
the walk checks the descriptors, the mint and the outputs together, once.
-}
pthreads ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pthreads own params outputs first terminalOut mint name challenger deadline diD hhD di hh payload trancheLength chunkLength descriptors =
  pats [paramChallengerBond, paramMaxPublicationFee, paramMaxSettlementFee, paramMaxCloseFee, paramMaxTimeoutFee] params $ \case
    [bondP, maxPublicationP, maxSettlementP, maxCloseP, maxTimeoutP] ->
      plet (pasInt # maxPublicationP) $ \maxPublication ->
        plet (pasInt # maxSettlementP) $ \maxSettlement ->
          plet (pdiv # (payload + trancheLength - 1) # trancheLength) $ \count ->
            -- `terminal_accumulator_reserve_lovelace_v1`
            plet (plet (pasInt # maxCloseP) $ \close -> plet (pasInt # maxTimeoutP) $ \timeout -> pif (timeout #< close) close timeout) $ \reserve ->
              plet
                ( pasInt # bondP
                    - maxPublication
                      * ( (count - 1) * (pdiv # (trancheLength + chunkLength - 1) # chunkLength)
                            + pdiv # (payload - (count - 1) * trancheLength + chunkLength - 1) # chunkLength
                        )
                    - count * maxSettlement
                    - reserve
                )
                $ \distributable ->
                  plet (maxSettlement + pdiv # distributable # count) $ \perTranche ->
                    plet (pmod # distributable # count) $ \remainder ->
                      plet (pconstant "DT" <> pchallengeSuffix name) $ \tranchePrefix ->
                        plet (pconstant "DACT" <> pchallengeSuffix name) $ \terminalName ->
                          -- `mint_pairs(tx.mint, own) == [challenge, terminal, tranche 0, ..]`.
                          -- L7: the mint field is sorted by name, and "DACH" <
                          -- "DACT" < "DT", the tranche names ascending by index.
                          pnonEmpty mint $ \challengeEntry m0 ->
                            pnonEmpty m0 $ \terminalEntry m1 ->
                              pguard
                                ( ptokenIs name 1 challengeEntry
                                    #&& ptokenIs terminalName 1 terminalEntry
                                    -- No `index_outside_contiguous_range` for the record,
                                    -- node and terminal: each tranche output holds exactly
                                    -- its DT token, which none of them holds.
                                    -- `output_at(outputs, first + 0)` refuses a
                                    -- negative index.
                                    #&& 0 #<= first
                                    #&& pterminal own outputs terminalOut terminalName name challenger deadline reserve diD hhD di hh
                                )
                                $ pcheck
                                $ ( pfix $ \self -> plam $ \remaining outs rest index offset ->
                                      pcaseList
                                        remaining
                                        (offset #== payload #&& pisEmpty rest)
                                        ( \descriptorD more ->
                                            pdescriptor True descriptorD $ \d ->
                                              pnonEmpty outs $ \output moreOuts ->
                                                pnonEmpty rest $ \entry moreRest ->
                                                  -- `tranche_asset_name_v1`: the index is
                                                  -- from 0 and below 64; its two
                                                  -- little-endian bytes are it and zero.
                                                  plet (tranchePrefix <> pconsBS # (pintegerToByte # index) # pconstant "\x00") $ \trancheName ->
                                                    pguard
                                                      ( index #< 64
                                                          #&& pcanonicalDescriptor payload trancheLength chunkLength index offset d
                                                          #&& ptokenIs trancheName 1 entry
                                                          #&& pthread
                                                            own
                                                            trancheName
                                                            (dCount d * maxPublication + perTranche + pif (index #< remainder) 1 0)
                                                            name
                                                            challenger
                                                            deadline
                                                            diD
                                                            hhD
                                                            di
                                                            hh
                                                            d
                                                            output
                                                      )
                                                      (self # more # moreOuts # moreRest # (index + 1) # (offset + dLength d))
                                        )
                                  )
                                  # descriptors
                                  # (pdropList # first # outputs)
                                  # m1
                                  # 0
                                  # 0
    _ -> perror

{- | An initial tranche thread: an @exact_script_output@ at @from_script(own)@
holding its lovelace and tranche token, with the datum exactly
@Active { deployment_identity, header_hash, challenge_asset_name, descriptor,
next_offset: start_offset, accumulator: tranche start, latest_carrier_output_index:
None, response_deadline, challenger }@: constructor 0, nine fields, the
descriptor constructor 0 with its six. The advance reads the thread by
position and writes the next one from what it reads; the settle and timeout
yields read it by position.
-}
pthread ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Descriptor s ->
  Term s PData ->
  Term s PBool
pthread own trancheName lovelace name challenger deadline diD hhD di hh d output =
  poutput output $ \address value datum referenceScript ->
    pnonEmpty (pasMap # value) $ \ada rest ->
      pscriptUnstaked # own # address
        -- L3: the Ada entry is first.
        #&& padaOf ada #== lovelace
        #&& pisOnlyAsset # own # trancheName # rest
        #&& pnoReferenceScript referenceScript
        #&& pisRecord
          0
          [ pisBytes di
          , pisBytes hh
          , pisBytes name
          , pisRecord
              0
              [ pisInt (dIndex d)
              , pisInt (dStart d)
              , pisInt (dLength d)
              , pisInt (dCount d)
              , pisBytes (dCommitment d)
              , pisBytes (dTerminal d)
              ]
          , pisInt (dStart d)
          , pisBytes (ptrancheStart diD hhD d)
          , pisUnit 1
          , pisInt deadline
          , pisBytes challenger
          ]
          (pinlineDatum datum)

{- | The initial terminal accumulator: an @exact_script_output@ at
@from_script(own)@ holding the reserve and its token, with the datum exactly
@TerminalAccumulatorDatumV1 { deployment_identity, header_hash,
challenge_asset_name, next_tranche_index: 0, folded_terminal_accumulator:
terminal start, has_timed_out_tranche: False, response_deadline, challenger,
remaining_challenger_lovelace: reserve, detached: False }@: constructor 0, ten
fields, both flags exactly @Constr 0 []@. The settle, close, timeout and detach
arms and the state queue's removal yields read it by position.
-}
pterminal ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
pterminal own outputs terminalOut terminalName name challenger deadline reserve diD hhD di hh =
  poutput (pindexFrom0 terminalOut outputs) $ \address value datum referenceScript ->
    pnonEmpty (pasMap # value) $ \ada rest ->
      pscriptUnstaked # own # address
        -- L3: the Ada entry is first.
        #&& padaOf ada #== reserve
        #&& pisOnlyAsset # own # terminalName # rest
        #&& pnoReferenceScript referenceScript
        #&& pisRecord
          0
          [ pisBytes di
          , pisBytes hh
          , pisBytes name
          , pisInt 0
          , -- `terminal_accumulator_start_v1`
            pisBytes
              ( phashData
                  (pconstant "MidgardDaAvailabilityTerminalStartV1")
                  (pconstrOf 0 [pversion, diD, hhD, pforgetData (pdata name)])
              )
          , pisUnit 0
          , pisInt deadline
          , pisBytes challenger
          , pisInt reserve
          , pisUnit 0
          ]
          (pinlineDatum datum)

-- The challenged node -----------------------------------------------------------

{- | @validate_da_challenge_open_transition_v1@: the queue input at the index
is an authentic block node (Ada and one state-queue NFT, @MBLC@ and the
header hash) attesting this commitment and not challenged; the output at the
index sits at the same address with no reference script and is the same
node, also authentic, now @Challenged { challenge_asset_name }@. Passes the
node's block time on.

The spent node is read by position (D1): its header is copied as a whole, its
block time and commitment are read, its challenge status by constructor
alone. The continued node is checked in full ('pisChallenged').
-}
pchallengeNode ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  (Term s PInteger -> Term s PUnit) ->
  Term s PUnit
pchallengeNode sq inputs outputs sqIn sqOut hh commitmentHashT name k =
  plet sq $ \sqPolicy ->
   plet commitmentHashT $ \commitmentHash ->
    pinput (pindexFrom0 sqIn inputs) $ \_ spent ->
      pnodeInfoShared sqPolicy (pconstant "MBLC") 4 spent $ \inAddress _ inName inNode inLink _ ->
        pauthenticateElement sqPolicy (pindexFrom0 sqOut outputs) $ \outAddress _ outName outDatum outScript ->
          pats [0, 1, 2, 3, 4] (pconstrFields inNode) $ \case
            [header, blockTimeD, daD, challengeD, fraudD] ->
              plet (pasInt # blockTimeD) $ \blockTime ->
                pguard
                  ( -- Two ledger-built addresses, compared as Data (PORT-STATE,
                    -- consequence 5).
                    inAddress #== outAddress
                      #&& pnoReferenceScript outScript
                      #&& pnodeKey 4 inName #== hh
                      -- The continued NFT is the spent one, so it names the
                      -- same header.
                      #&& outName #== inName
                      #&& pasByteStr # daD #== commitmentHash
                      -- `availability_challenge == None`
                      #&& pconstr challengeD (\tag _ -> tag #== 1)
                      #&& pisChallenged header blockTime commitmentHash name fraudD inLink outDatum
                  )
                  (k blockTime)
            _ -> perror

{- | The continued element's datum is exactly @Element { data: Node {
StateQueueNode { header, block_time, da_commitment, availability_challenge:
Some(Challenged { name }), proven_fraud } }, link }@ with the spent node's
header, block time, commitment, fraud marker and link. A write under the
queue's token: the merge, the removal yields, the close, the timeout and the
queue's own arms read the node by position. The header is compared with
@equalsData@, the rest by their parts.
-}
pisChallenged ::
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pisChallenged header blockTime commitmentHash name inFraud inLink outDatum =
  pconstr outDatum $ \elementTag elementFields ->
    pnonEmpty elementFields $ \elementData afterData ->
      pnonEmpty afterData $ \outLink afterLink ->
        pnoMore afterLink $
          pconstr elementData $ \dataTag dataFields ->
            pnonEmpty dataFields $ \outNode afterNode ->
              pnoMore afterNode $
                pconstr outNode $ \nodeTag nodeFields ->
                  pnonEmpty nodeFields $ \outHeader f1 ->
                    pnonEmpty f1 $ \outBlockTime f2 ->
                      pnonEmpty f2 $ \outCommitment f3 ->
                        pnonEmpty f3 $ \outChallenge f4 ->
                          pnonEmpty f4 $ \outFraud f5 ->
                            pnoMore f5 $
                              elementTag #== 0
                                #&& dataTag #== 1
                                #&& nodeTag #== 0
                                #&& pasInt # outBlockTime #== blockTime
                                #&& pasByteStr # outCommitment #== commitmentHash
                                -- Some(Challenged { challenge_asset_name })
                                #&& pisRecord 0 [pisRecord 0 [pisBytes name]] outChallenge
                                #&& psameOptionShared # inFraud # outFraud
                                #&& psameOptionShared # inLink # outLink
                                #&& outHeader #== header
