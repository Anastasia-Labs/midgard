{- | Port of @onchain/aiken/validators/availability-challenge.ak@, with the
parts of @lib/midgard/availability-challenge.ak@,
@availability-challenge-validation.ak@, @state-queue-yield.ak@ and
@validation-merkle-v1.ak@ it reaches.

One script for the @mint@ and @spend@ handlers; every other purpose fails.
The four mint arms delegate to their yield scripts. The spend handler moves a
tranche thread one published chunk on (@AdvanceTranche@), releases the
previous carrier to that move (@ConsumeCarrier@), releases an input to a mint
of this policy (@Coordinate@) and marks a terminal accumulator detached when a
correction removes its header (@DetachTerminal@).
-}
module Midgard.Validators.AvailabilityChallenge (availabilityChallenge) where

import Midgard.Env (Env (..))
import Midgard.Lib.Availability (paramMaxPublicationFee, pchallengeSuffix, phashData, pisBytes, pisInt, pisRecord, psameBool, pversion)
import Midgard.Lib.Context (
  padaOf,
  pfindInput,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  pquantity,
  pquantityIn,
  prequireYield,
  pscriptContext,
  pscriptHashOf,
  pscriptUnstaked,
  ptokens,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconsByte, pconstr, pconstrFields, pconstrOf, pguard, pinvert, pisEmpty, pnoMore, pnonEmpty, punpair, (#&&), (#||))
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.Interval (pclosedBounds)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @availability_challenge@.

Parameters, in blueprint order: @reference_script_auth_policy_id@ and
@parameters@ (an @availability.ParametersV1@ record, read by position).
-}
availabilityChallenge :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
availabilityChallenge env = plam $ \authPolicy parameters ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ -- mint: every constructor carries `yield_to_ref_input_index` first.
        pconstr redeemer $ \arm fields ->
          prequireYield
            # (pasByteStr # authPolicy)
            # pcaseInt
              arm
              [ pconstant "AvailabilityChallengeOpenYield"
              , pconstant "AvailabilityChallengeSettleYield"
              , pconstant "AvailabilityChallengeCloseYield"
              , pconstant "AvailabilityChallengeExpiryYield"
              ]
            # (pasInt # pat 0 fields)
            # tx
      , pnonEmpty purposeFields $ \ownRef afterRef ->
          pconstr redeemer $ \arm fields ->
            pcaseInt
              arm
              [ padvanceTranche env parameters ownRef (pat 0 afterRef) tx fields
              , pconsumeCarrier ownRef tx fields
              , pcoordinate ownRef tx fields
              , pdetachTerminal ownRef (pat 0 afterRef) tx fields
              ]
      ]

-- AdvanceTranche --------------------------------------------------------------

-- | The spent thread's fields the advance uses, each bound once.
data Thread s = Thread
  { thDiD, thHhD, thIndexD, thStartD, thLengthD, thCountD, thOffsetD, thAccD, thLatestD, thDeadlineD :: Term s PData
  , thDi, thHh, thName, thCommitment, thTerminal, thAcc, thChallenger :: Term s PByteString
  , thIndex, thStart, thLength, thCount, thOffset :: Term s PInteger
  }

{- | @expect Some(datum)@ and @expect Active { .. }@: the spent thread, read by
position (D1). The open yield or this arm wrote it.
-}
pthread :: Term s PData -> (Thread s -> Term s b) -> Term s b
pthread datumOption k =
  pconstr datumOption $ \optionTag optionFields ->
    pguard (optionTag #== 0) $
      pconstr (pat 0 optionFields) $ \stateTag state ->
        pguard (stateTag #== 0) $
          pats [0 .. 8] state $ \case
            [diD, hhD, nameD, descriptorD, offsetD, accD, latestD, deadlineD, challengerD] ->
              pats [0 .. 5] (pconstrFields descriptorD) $ \case
                [indexD, startD, lengthD, countD, commitmentD, terminalD] ->
                  plet (pasByteStr # diD) $ \di ->
                    plet (pasByteStr # hhD) $ \hh ->
                      plet (pasByteStr # nameD) $ \name ->
                        plet (pasByteStr # commitmentD) $ \commitment ->
                          plet (pasByteStr # terminalD) $ \terminal ->
                            plet (pasByteStr # accD) $ \acc ->
                              plet (pasByteStr # challengerD) $ \challenger ->
                                plet (pasInt # indexD) $ \index ->
                                  plet (pasInt # startD) $ \start ->
                                    plet (pasInt # lengthD) $ \len ->
                                      plet (pasInt # countD) $ \count ->
                                        plet (pasInt # offsetD) $ \offset ->
                                          k
                                            Thread
                                              { thDiD = diD
                                              , thHhD = hhD
                                              , thIndexD = indexD
                                              , thStartD = startD
                                              , thLengthD = lengthD
                                              , thCountD = countD
                                              , thOffsetD = offsetD
                                              , thAccD = accD
                                              , thLatestD = latestD
                                              , thDeadlineD = deadlineD
                                              , thDi = di
                                              , thHh = hh
                                              , thName = name
                                              , thCommitment = commitment
                                              , thTerminal = terminal
                                              , thAcc = acc
                                              , thChallenger = challenger
                                              , thIndex = index
                                              , thStart = start
                                              , thLength = len
                                              , thCount = count
                                              , thOffset = offset
                                              }
                _ -> perror
            _ -> perror

{- | @AdvanceTranche { thread_output_index, carrier_output_index,
m_previous_carrier_input_index }@ with @validate_advance_tranche@ and
@publication_advances_active_tranche_v1@.

The two outputs it writes are checked in full: the continued thread field by
field against the expected datum ('pnextThread'), the carrier's publication
for its whole shape ('ppublication').
-}
padvanceTranche ::
  Env ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
padvanceTranche env parameters ownRef datumOption tx fields =
  pats [0, 1, 2] fields $ \case
    [threadIndexD, carrierIndexD, mPreviousD] ->
      pats [0, 2, 3, 4, 7] tx $ \case
        [inputsD, outputsD, feeD, mintD, range] ->
          pthread datumOption $ \th ->
            plet (pasList # inputsD) $ \inputs ->
              pats [0, paramMaxPublicationFee] (pconstrFields parameters) $ \case
                [geometryP, maxFeeP] ->
                  ptrancheName th $ \trancheName ->
                    poutput (pfindInput # ownRef # inputs) $ \ownAddress ownValue _ _ ->
                      plet (pscriptHashOf ownAddress) $ \ownPolicy ->
                        pnonEmpty (pasMap # ownValue) $ \ownAda ownRest ->
                          -- L3: the Ada entry is first, so the rest is the
                          -- value without lovelace.
                          pguard (pisOnlyAsset # ownPolicy # trancheName # ownRest) $
                            poutputs ownPolicy trancheName (pasList # outputsD) (pasInt # threadIndexD) (pasInt # carrierIndexD) $
                              \carrierIndex threadDatum carrierDatum outLovelace ->
                                plet (pasInt # feeD) $ \fee ->
                                  pguard
                                    ( -- L7: an empty mint field is `assets.zero`.
                                      pisEmpty (pasMap # mintD)
                                        -- L13: the fee is a plain integer.
                                        #&& 0 #< fee
                                        #&& fee #<= pasInt # maxFeeP
                                        #&& pclosedBounds env.maxValidityRangeLength range (\_ upper -> upper #<= pasInt # thDeadlineD th)
                                        #&& outLovelace + fee #== padaOf ownAda + pprevious ownRef ownPolicy inputs mPreviousD th
                                    )
                                    $ ppublication (pinlineDatum carrierDatum)
                                    $ padvanced (pasInt # pat 0 (pconstrFields geometryP)) th carrierIndex (pinlineDatum threadDatum)
                _ -> perror
        _ -> perror
    _ -> perror

{- | @tranche_asset_name_v1(challenge_asset_name, tranche_index)@:
@"DT" ++ drop(name, 4) ++ integer_to_bytearray(False, 2, index)@ for a
32-byte name and an index from 0 to 63. The little-endian two bytes of such an
index are the index and a zero byte.
-}
ptrancheName :: Thread s -> (Term s PByteString -> Term s b) -> Term s b
ptrancheName th k =
  pguard (plengthBS # thName th #== 32 #&& 0 #<= thIndex th #&& thIndex th #< 64) $
    plet (pconstant "DT" <> pchallengeSuffix (thName th) <> pconsBS # (pintegerToByte # thIndex th) # pconstant "\x00") k

{- | The two outputs: the thread at its index, the carrier at the other
(@list.length(tx.outputs) == 2@, so the indices are 0 and 1 in some order;
@expect_at@ refuses any other). Each is an @exact_script_output@ at
@from_script(own policy)@ with no reference script, the thread's value its
lovelace and tranche token, the carrier's its lovelace alone. Passes on the
carrier index, both datums and the sum of both lovelace amounts.
-}
poutputs ::
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PInteger -> Term s PData -> Term s PData -> Term s PInteger -> Term s b) ->
  Term s b
poutputs ownPolicy trancheName outputs threadIndexT carrierIndexT k =
  pnonEmpty outputs $ \output0 afterOutput0 ->
    pnonEmpty afterOutput0 $ \output1 afterOutput1 ->
      pnoMore afterOutput1 $
        plet threadIndexT $ \threadIndex ->
          plet carrierIndexT $ \carrierIndex ->
            pguard (carrierIndex #== 1 - threadIndex) $
              poutput (pcaseInt threadIndex [output0, output1]) $ \threadAddress threadValue threadDatum threadScript ->
                poutput (pcaseInt threadIndex [output1, output0]) $ \carrierAddress carrierValue carrierDatum carrierScript ->
                  pnonEmpty (pasMap # threadValue) $ \threadAda threadRest ->
                    pnonEmpty (pasMap # carrierValue) $ \carrierAda carrierRest ->
                      pguard
                        ( pscriptUnstaked # ownPolicy # threadAddress
                            #&& pnoReferenceScript threadScript
                            #&& pisOnlyAsset # ownPolicy # trancheName # threadRest
                            #&& pscriptUnstaked # ownPolicy # carrierAddress
                            #&& pnoReferenceScript carrierScript
                            #&& pisEmpty carrierRest
                        )
                        $ k carrierIndex threadDatum carrierDatum (padaOf threadAda + padaOf carrierAda)

{- | @publication_advances_active_tranche_v1@ and the continued thread: the
publication is the thread's next chunk, committed under the descriptor's
frontier, and the thread output is exactly the advanced thread.
-}
padvanced ::
  Term s PInteger ->
  Thread s ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PUnit
padvanced chunkLength th carrierIndex next pDi pHh pName pIndex pChunkIndexD pOffsetD pLengthD pHashD pFrontier pSiblings pPrevious pNext pChunk =
  plet (thStart th + thLength th) $ \end ->
    plet (end - thOffset th) $ \remaining ->
      plet (pif (remaining #< chunkLength) remaining chunkLength) $ \chunkLen ->
        plet (pasInt # pChunkIndexD) $ \chunkIndex ->
          plet
            ( phashData
                (pconstant "MidgardDaAvailabilityTrancheStepV1")
                (pconstrOf 0 [pversion, thDiD th, thHhD th, thIndexD th, thOffsetD th, pLengthD, pHashD, thAccD th])
            )
            $ \nextAccumulator ->
              pguard
                ( 0 #< chunkLen
                    #&& pDi #== thDi th
                    #&& pHh #== thHh th
                    #&& pName #== thName th
                    #&& pIndex #== thIndex th
                    #&& chunkIndex #== pdiv # (thOffset th - thStart th) # chunkLength
                    #&& pasInt # pOffsetD #== thOffset th
                    #&& pasInt # pLengthD #== chunkLen
                    #&& plengthBS # pChunk #== chunkLen
                    #&& pPrevious #== thAcc th
                    #&& pNext #== nextAccumulator
                    #&& pasByteStr # pHashD #== pblake2b_256 # pChunk
                    -- `publication_chunk_is_committed_v1`.
                    #&& 0 #< thCount th
                    #&& 0 #<= chunkIndex
                    #&& chunkIndex #< thCount th
                    #&& thCount th #<= 4_294_967_295
                    #&& pblake2b_256
                      # ( frontierDomain
                            <> pserialiseData # thCountD th
                            <> ( pfrontier
                                  # chunkIndex
                                  # phashData
                                    (pconstant "MidgardDaAvailabilityChunkLeafV1")
                                    (pconstrOf 0 [pversion, thIndexD th, pChunkIndexD, pOffsetD, pLengthD, pHashD])
                                  # pSiblings
                                  # thCount th
                                  # pFrontier
                               )
                        )
                      #== thCommitment th
                )
                $ pcheck (pnextThread th carrierIndex (thOffset th + chunkLen #== end) (thOffset th + chunkLen) nextAccumulator next)

{- | The continued thread, which the next advance and the settle and timeout
yields read by position: field by field the spent thread advanced to the
offset with the new accumulator and the carrier's index, or, at the end of
the tranche, the receipt of the terminal accumulator, which must be the
descriptor's. Each field is of its kind and there is no other.
-}
pnextThread :: Thread s -> Term s PInteger -> Term s PBool -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s PBool
pnextThread th carrierIndex complete advanced nextAccumulator next =
  plet
    ( plam $
        pisRecord
          0
          [ pisInt (thIndex th)
          , pisInt (thStart th)
          , pisInt (thLength th)
          , pisInt (thCount th)
          , pisBytes (thCommitment th)
          , pisBytes (thTerminal th)
          ]
    )
    $ \isDescriptor ->
      pif
        complete
        ( nextAccumulator #== thTerminal th
            #&& pisRecord
              1
              [ pisBytes (thDi th)
              , pisBytes (thHh th)
              , pisBytes (thName th)
              , (isDescriptor #)
              , pisBytes nextAccumulator
              , pisInt carrierIndex
              , pisBytes (thChallenger th)
              ]
              next
        )
        ( pisRecord
            0
            [ pisBytes (thDi th)
            , pisBytes (thHh th)
            , pisBytes (thName th)
            , (isDescriptor #)
            , pisInt advanced
            , pisBytes nextAccumulator
            , pisRecord 0 [pisInt carrierIndex]
            , pisInt (pasInt # thDeadlineD th)
            , pisBytes (thChallenger th)
            ]
            next
        )

{- | The previous carrier's lovelace, with the input count. For
@m_previous_carrier_input_index = None@ the thread is the one input, has no
carrier yet and stands at its start with the start accumulator. For @Some(i)@
input @i@ is the carrier the thread's last advance wrote (the same
transaction, the recorded output index), at @from_script(own policy)@ with
lovelace only and no reference script, and its publication ends where the
thread stands with the thread's accumulator; there are two inputs.

The carrier's datum is read by position (D1): the advance that wrote it
checked its shape ('ppublication').
-}
pprevious :: Term s PData -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s PData -> Thread s -> Term s PInteger
pprevious ownRef ownPolicy inputs mPreviousD th =
  pconstr mPreviousD $ \previousTag previousFields ->
    pconstr (thLatestD th) $ \latestTag latestFields ->
      pcaseInt
        previousTag
        [ -- Some(previous_carrier_input_index)
          pguard (latestTag #== 0 #&& pnonEmpty inputs (\_ more -> pnonEmpty more (\_ rest -> pisEmpty rest))) $
            -- `list.at` refuses a negative index.
            pinput (pindexFrom0 (pasInt # pat 0 previousFields) inputs) $ \carrierRef carrier ->
              pnonEmpty (pconstrFields carrierRef) $ \carrierTxId afterTxId ->
                poutput carrier $ \carrierAddress carrierValue carrierDatum carrierScript ->
                  pnonEmpty (pasMap # carrierValue) $ \carrierAda carrierRest ->
                    pats [0, 1, 2, 3, 5, 6, 11] (pconstrFields (pinlineDatum carrierDatum)) $ \case
                      [pDi, pHh, pName, pIndex, pOffset, pLength, pNext] ->
                        pguard
                          ( pasByteStr # carrierTxId #== pasByteStr # pat 0 (pconstrFields ownRef)
                              #&& pasInt # pat 0 afterTxId #== pasInt # pat 0 latestFields
                              #&& pscriptUnstaked # ownPolicy # carrierAddress
                              -- L3: the Ada entry is first.
                              #&& pisEmpty carrierRest
                              #&& pnoReferenceScript carrierScript
                              #&& pasByteStr # pDi #== thDi th
                              #&& pasByteStr # pHh #== thHh th
                              #&& pasByteStr # pName #== thName th
                              #&& pasInt # pIndex #== thIndex th
                              #&& pasByteStr # pNext #== thAcc th
                              #&& pasInt # pOffset + pasInt # pLength #== thOffset th
                          )
                          (padaOf carrierAda)
                      _ -> perror
        , -- None
          pguard
            ( latestTag #== 1
                #&& pnonEmpty inputs (\_ rest -> pisEmpty rest)
                #&& thOffset th #== thStart th
                -- `tranche_start_accumulator_v1`.
                #&& thAcc th
                  #== phashData
                    (pconstant "MidgardDaAvailabilityTrancheStartV1")
                    (pconstrOf 0 [pversion, thDiD th, thHhD th, thIndexD th, thStartD th, thLengthD th])
            )
            0
        ]

{- | The carrier output's @PublicationDatumV1@, its thirteen fields in order:
deployment identity, header hash, challenge name, tranche index (bytes and
integers unwrapped), chunk index, offset, length and hash (as @Data@), the
frontier and siblings (lists), previous and next accumulators and the chunk.

This is an output the transaction creates, so its shape is checked: constructor
0, exactly thirteen fields, and here or where each field is used, its kind
(every frontier peak is constructor 0 with exactly two fields, 'pfrontier').
The next advance and the settle yield read it by position (the Aiken builds
cast it in full). Anyone may advance a thread, so without the check a third
party could publish a correct chunk under a carrier the settle yield cannot
read, and the tranche, though published, would time out and slash the bond.
-}
ppublication ::
  Term s PData ->
  ( Term s PByteString ->
    Term s PByteString ->
    Term s PByteString ->
    Term s PInteger ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s (PBuiltinList PData) ->
    Term s (PBuiltinList PData) ->
    Term s PByteString ->
    Term s PByteString ->
    Term s PByteString ->
    Term s b
  ) ->
  Term s b
ppublication d k =
  pconstr d $ \tag fields ->
    pguard (tag #== 0) $
      pnonEmpty fields $ \f0 r0 ->
        pnonEmpty r0 $ \f1 r1 ->
          pnonEmpty r1 $ \f2 r2 ->
            pnonEmpty r2 $ \f3 r3 ->
              pnonEmpty r3 $ \f4 r4 ->
                pnonEmpty r4 $ \f5 r5 ->
                  pnonEmpty r5 $ \f6 r6 ->
                    pnonEmpty r6 $ \f7 r7 ->
                      pnonEmpty r7 $ \f8 r8 ->
                        pnonEmpty r8 $ \f9 r9 ->
                          pnonEmpty r9 $ \f10 r10 ->
                            pnonEmpty r10 $ \f11 r11 ->
                              pnonEmpty r11 $ \f12 r12 ->
                                pnoMore r12 $
                                  plet (pasByteStr # f0) $ \di ->
                                    plet (pasByteStr # f1) $ \hh ->
                                      plet (pasByteStr # f2) $ \name ->
                                        plet (pasInt # f3) $ \trancheIndex ->
                                          plet (pasByteStr # f10) $ \previous ->
                                            plet (pasByteStr # f11) $ \next ->
                                              plet (pasByteStr # f12) $ \chunk ->
                                                k di hh name trancheIndex f4 f5 f6 f7 (pasList # f8) (pasList # f9) previous next chunk

-- Merkle frontier (validation-merkle-v1.ak) -----------------------------------

frontierDomain, branchDomain :: Term s PByteString
frontierDomain = pconstant "MidgardValidationMerkleFrontierV1"
branchDomain = pconstant "MidgardValidationMerkleBranchV1"

{- | @encode_frontier(peaks)@ of a frontier that @frontier_is_well_formed@ for
the count, whose peak holding the leaf at the index is the root its siblings
fold the leaf hash to (@verify_membership@). Any other frontier fails.

One walk up the heights does all three. At height @h@ with @r = count >> h@
and @size = 2^h@ there is a peak exactly when @r@ is odd, and it holds the
leaves from @(r - 1) * size@, those of every higher peak coming first: the
peak @locate_from_top@ and @locate_peak@ find. The encoding is a definite
CBOR array of @[height, bytes(hash)]@ pairs; every height is below 32 and
every hash 32 bytes, so a height is one byte, or @0x18@ and a byte, and a
hash is @0x5820@ and its bytes. At most 32 peaks: the array header is one
byte, or @0x98@ and a byte.
-}
pfrontier :: Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PData :--> PByteString)
pfrontier = phoistAcyclic $ plam $ \leafIndex leafHash siblings count peaks ->
  ( pfix $ \self -> plam $ \remaining height size rest n acc ->
      pif
        (remaining #== 0)
        ( pnoMore rest $
            pif
              (n #< 24)
              (pconsByte # (128 + n) # acc)
              (pconsByte # 0x98 # (pconsByte # n # pconstant "") <> acc)
        )
        ( pif
            (pmod # remaining # 2 #== 1)
            ( pnonEmpty rest $ \peak more ->
                pconstr peak $ \peakTag peakFields ->
                  pnonEmpty peakFields $ \heightD afterHeight ->
                    pnonEmpty afterHeight $ \hashD afterHash ->
                      plet (pasByteStr # hashD) $ \hash ->
                        plet ((remaining - 1) * size) $ \first ->
                          pguard
                            ( peakTag #== 0
                                #&& pisEmpty afterHash
                                #&& pasInt # heightD #== height
                                #&& plengthBS # hash #== 32
                                #&& ( pinvert (first #<= leafIndex #&& leafIndex #< first + size)
                                        #|| pfold # (leafIndex - first) # leafHash # siblings # height #== hash
                                    )
                            )
                            $ self
                              # (pdiv # remaining # 2)
                              # (height + 1)
                              # (size * 2)
                              # more
                              # (n + 1)
                              # ( acc
                                    <> ( pconsByte
                                           # 0x82
                                           # pif
                                             (height #< 24)
                                             (pconsByte # height # pconstant "\x58\x20")
                                             (pconsByte # 0x18 # (pconsByte # height # pconstant "\x58\x20"))
                                           <> hash
                                       )
                                )
            )
            (self # (pdiv # remaining # 2) # (height + 1) # (size * 2) # rest # n # acc)
        )
  )
    # count
    # 0
    # 1
    # peaks
    # 0
    # pconstant ""

{- | @fold_membership_path@ of exactly @height@ siblings, each of 32 bytes
(@list.length(siblings) == location.height@). Any other list fails.
-}
pfold :: Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PInteger :--> PByteString)
pfold = phoistAcyclic $ pfix $ \self -> plam $ \local current siblings height ->
  pcaseList siblings (pguard (height #== 0) current) $ \siblingD rest ->
    plet (pasByteStr # siblingD) $ \sibling ->
      pguard (0 #< height #&& plengthBS # sibling #== 32) $
        self
          # (pdiv # local # 2)
          # (pblake2b_256 # (branchDomain <> pif (pmod # local # 2 #== 0) (current <> sibling) (sibling <> current)))
          # rest
          # (height - 1)

-- ConsumeCarrier --------------------------------------------------------------

{- | @ConsumeCarrier { thread_input_index, thread_spend_redeemer_index }@: the
redeemer at the index is the spend redeemer of the input at the index, an
@AdvanceTranche@ whose previous carrier is the input spent here, and that
input sits at this script.

That redeemer is read by position (D1). The input it belongs to is at this
script, so this validator runs on it with the same redeemer as
@AdvanceTranche@ and reads it there as well.
-}
pconsumeCarrier :: Term s PData -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pconsumeCarrier ownRef tx fields =
  pnonEmpty fields $ \threadIndexD afterThread ->
    pats [0, 9] tx $ \case
      [inputsD, redeemersD] ->
        plet (pasList # inputsD) $ \inputs ->
          -- `list.at` refuses a negative index, here and below.
          pinput (pindexFrom0 (pasInt # threadIndexD) inputs) $ \threadRef thread ->
            punpair (pindexFrom0 (pasInt # pat 0 afterThread) (pasMap # redeemersD)) $ \redeemerPurpose threadRedeemer ->
              -- `== Spend(thread ref)` by its parts; the ledger builds the purpose.
              pguard (pconstr redeemerPurpose (\tag purposeFields -> tag #== 1 #&& poutRefEq # pat 0 purposeFields # threadRef)) $
                pconstr threadRedeemer $ \arm armFields ->
                  pguard (arm #== 0) $
                    -- `m_previous_carrier_input_index: Some(i)`
                    pconstr (pat 2 armFields) $ \optionTag optionFields ->
                      pguard (optionTag #== 0) $
                        pinput (pindexFrom0 (pasInt # pat 0 optionFields) inputs) $ \carrierRef carrier ->
                          pguard (poutRefEq # carrierRef # ownRef) $
                            -- The thread input pays to this script: its payment
                            -- credential is `Script(h)` with `h` the hash of the
                            -- own input's, compared by parts. This validator then
                            -- runs on it as `AdvanceTranche`, which requires the
                            -- tranche token and that the input released here is
                            -- that thread's recorded carrier. The Aiken build lacks
                            -- this check, so any UTxO here can be spent beside an
                            -- input at any script with this redeemer shape
                            -- (PORT-STATE, "Aiken defects the port does not copy").
                            pconstr (ppaymentCredential thread) $ \tag threadCredential ->
                              pcheck
                                ( tag #== 1
                                    #&& pasByteStr # pat 0 threadCredential
                                      #== pasByteStr # pat 0 (pconstrFields (ppaymentCredential carrier))
                                )
      _ -> perror

-- | The payment credential of an output's address.
ppaymentCredential :: Term s PData -> Term s PData
ppaymentCredential output = pat 0 (pconstrFields (pat 0 (pconstrFields output)))

-- Coordinate ------------------------------------------------------------------

{- | @Coordinate { mint_redeemer_index }@: the redeemer at the index is this
policy's mint redeemer, and the input spent here is one of the inputs it names:
for @SettleTranche@ the terminal accumulator, the tranche or the carrier, for
@CloseChallenge@ and @TimeoutChallenge@ the record or the terminal
accumulator. @OpenChallenge@ spends nothing here.

The names are tried in order and the first that is this input ends the walk,
as Aiken's lazy @or@ does: a later index is not read, so it may be past the
end. The mint redeemer is read by position (D1): this policy's mint handler,
which runs because the redeemer exists, and the arm's yield read it too.
-}
pcoordinate :: Term s PData -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pcoordinate ownRef tx fields =
  pats [0, 9] tx $ \case
    [inputsD, redeemersD] ->
      plet (pasList # inputsD) $ \inputs ->
        poutput (pfindInput # ownRef # inputs) $ \ownAddress _ _ _ ->
          -- `list.at` refuses a negative index, here and in `isOwn`.
          punpair (pindexFrom0 (pasInt # pat 0 fields) (pasMap # redeemersD)) $ \redeemerPurpose mintRedeemer ->
            -- `== Mint(own policy)` by its parts; the ledger builds the purpose.
            pguard
              ( pconstr redeemerPurpose $ \tag purposeFields ->
                  tag #== 0 #&& pasByteStr # pat 0 purposeFields #== pscriptHashOf ownAddress
              )
              $ plet (plam $ \index -> pinput (pindexFrom0 (pasInt # index) inputs) (\ref _ -> poutRefEq # ref # ownRef))
              $ \isOwn ->
                pconstr mintRedeemer $ \arm armFields ->
                  let recordOrTerminal =
                        pats [2, 3] armFields $ \case
                          [recordIndex, terminalIndex] -> isOwn # recordIndex #|| isOwn # terminalIndex
                          _ -> perror
                   in pcheck $
                        pcaseInt
                          arm
                          [ -- OpenChallenge
                            perror
                          , -- SettleTranche
                            pats [2, 4, 5] armFields $ \case
                              [terminalIndex, trancheIndex, carrierIndex] ->
                                isOwn # terminalIndex
                                  #|| isOwn # trancheIndex
                                  #|| pconstr carrierIndex (\tag option -> pcaseInt tag [isOwn # pat 0 option, pconstant False])
                              _ -> perror
                          , -- CloseChallenge
                            recordOrTerminal
                          , -- TimeoutChallenge
                            recordOrTerminal
                          ]
    _ -> perror

-- DetachTerminal --------------------------------------------------------------

{- | @DetachTerminal { hub_oracle_ref_input_index, terminal_output_index }@
with @validate_detach_terminal@: the spent terminal accumulator holds its NFT
and is not detached, the header it names is burned under the state-queue
policy of the deployment's hub oracle, and the output at the index is the same
UTxO (address, value, no reference script) with the same datum but
@detached: True@.

The spent datum is read by position (D1); the hub oracle's datum too. The
written terminal is read by position by the close, settle and timeout yields
and by the state queue's removal yields, so it is checked field by field: each
field the spent one's, of its kind, and nothing more.
-}
pdetachTerminal :: Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pdetachTerminal ownRef datumOption tx fields =
  pnonEmpty fields $ \hubIndexD afterHub ->
    pats [0, 1, 2, 4] tx $ \case
      [inputsD, refsD, outputsD, mintD] ->
        -- `expect Some(raw)`.
        pconstr datumOption $ \optionTag optionFields ->
          pguard (optionTag #== 0) $
            pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9] (pconstrFields (pat 0 optionFields)) $ \case
              [diD, hhD, nameD, nextTrancheD, foldedD, timedOutD, deadlineD, challengerD, remainingD, detachedD] ->
                plet (pasByteStr # diD) $ \di ->
                  plet (pasByteStr # hhD) $ \hh ->
                    plet (pasByteStr # nameD) $ \name ->
                      poutput (pfindInput # ownRef # (pasList # inputsD)) $ \ownAddress ownValue _ _ ->
                        pguard
                          ( plengthBS # name #== 32
                              #&& pquantityIn # pscriptHashOf ownAddress # (pconstant "DACT" <> pchallengeSuffix name) # ownValue #== 1
                              -- `!terminal.detached`: False is constructor 0.
                              #&& pconstr detachedD (\tag _ -> tag #== 0)
                              #&& pquantity # (pconstant "MBLC" <> hh) # (ptokens # phubStateQueue di (pasList # refsD) (pasInt # hubIndexD) # (pasMap # mintD)) #== -1
                          )
                          $ poutput (pindexFrom0 (pasInt # pat 0 afterHub) (pasList # outputsD))
                          $ \address value datum referenceScript ->
                            pcheck
                              ( address #== ownAddress
                                  #&& value #== ownValue
                                  #&& pnoReferenceScript referenceScript
                                  #&& pisRecord
                                    0
                                    [ pisBytes di
                                    , pisBytes hh
                                    , pisBytes name
                                    , pisInt (pasInt # nextTrancheD)
                                    , pisBytes (pasByteStr # foldedD)
                                    , psameBool timedOutD
                                    , pisInt (pasInt # deadlineD)
                                    , pisBytes (pasByteStr # challengerD)
                                    , pisInt (pasInt # remainingD)
                                    , -- detached: True
                                      \d -> pconstr d (\tag more -> tag #== 1 #&& pisEmpty more)
                                    ]
                                    (pinlineDatum datum)
                              )
              _ -> perror
      _ -> perror
