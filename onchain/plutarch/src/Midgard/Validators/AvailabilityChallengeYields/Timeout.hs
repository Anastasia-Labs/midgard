{- | Port of the @timeout@ validator of
@onchain/aiken/validators/availability-challenge-yields.ak@, with
@validate_timeout_challenge@ (@lib/midgard/availability-challenge-validation.ak@)
and the parts of @availability-challenge.ak@, @state-queue.ak@,
@da-bond-pool.ak@, @hub-oracle.ak@ and @common/utils.ak@ it reaches.

The withdraw-zero yield of the availability policy's @TimeoutChallenge@ arm:
after the response deadline, a challenge some tranche of which timed out
burns its record and terminal accumulator, the state queue starts removing
the unavailable block in the same transaction, and the pooled committee bond
is slashed: @taken = min(da_bond, backing)@ leaves the pool,
@fee_part = min(penalty, taken)@ of it is burned as fee and the rest is paid
to the challenger together with the unspent bond and the record's lovelace.
-}
module Midgard.Validators.AvailabilityChallengeYields.Timeout (availabilityYieldTimeout) where

import Midgard.Lib.AvailabilityClosing (Challenge (..), pchallenge, pchallenged, prefund)
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pmintRedeemer,
  pnoReferenceScript,
  poutput,
  pquantityIn,
  pscriptContext,
 )
import Midgard.Lib.Data (pats, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pguard, pinvert, pisEmpty, pnonEmpty, punpair, (#&&), (#||))
import Midgard.Lib.Hub (phubFields)
import Midgard.Lib.Interval (plowerBound)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @availability_challenge_yields.timeout@. Every purpose but rewarding
fails. The yield redeemer (@Yield@) is not read (D1).

Parameters, in blueprint order: @availability_policy_id@,
@hub_oracle_policy_id@, @da_bond_pool_policy_id@ and @parameters@ (an
@availability.ParametersV1@ record, read by position).
-}
availabilityYieldTimeout :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
availabilityYieldTimeout = plam $ \availabilityD hubD poolD parameters ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , plet (pasByteStr # availabilityD) $ \own ->
          plet (pasByteStr # hubD) $ \hub -> ptimeout own hub (pasByteStr # poolD) parameters tx
      ]

{- | @TimeoutChallenge { hub_oracle_ref_input_index, record_input_index,
terminal_accumulator_input_index, state_queue_mint_redeemer_index,
pool_input_index, pool_output_index, challenger_refund_output_index }@, the
availability policy's mint redeemer, read by position (D1): the policy's mint
handler and its @Coordinate@ spends read the same fields with the same
meaning.
-}
ptimeout :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s (PBuiltinList PData) -> Term s PUnit
ptimeout own hub pool parameters tx =
  pats [0, 1, 2, 3, 4, 7, 9] tx $ \case
    [inputsD, refsD, outputsD, feeD, mintD, rangeD, redeemersD] ->
      plet (pasMap # redeemersD) $ \redeemers ->
        pconstr (pmintRedeemer # own # redeemers) $ \arm fields ->
          pguard (arm #== 3) $
            pats [1, 2, 3, 4, 5, 6, 7] fields $ \case
              [hubIndexD, recordIndexD, terminalIndexD, sqRedeemerIndexD, poolInD, poolOutD, refundD] ->
                -- ParametersV1: response_geometry, da_bond_lovelace,
                -- max_timeout_fee_lovelace, da_slash_penalty_lovelace,
                -- da_bond_pool_floor_lovelace, challenge_record_lovelace.
                pats [0, 1, 7, 8, 10, 11] (pconstrFields parameters) $ \case
                  [geometry, daBondD, maxFeeD, penaltyD, floorD, recordLovelaceD] ->
                    plet (pasInt # feeD) $ \fee ->
                      plet (pasInt # recordLovelaceD) $ \recordLovelace ->
                        plet (pasInt # recordIndexD) $ \recordIndex ->
                          plet (pasInt # terminalIndexD) $ \terminalIndex ->
                            plet (pasInt # poolInD) $ \poolIn ->
                              plet (pasList # inputsD) $ \inputs ->
                                plet (pasList # outputsD) $ \outputs ->
                                  plet (pasMap # mintD) $ \mint ->
                                    pchallenge own hub geometry recordLovelace inputs recordIndex terminalIndex mint fee $ \c ->
                                      plet (pasInt # pnonEmpty (pdrop1 (chRecordRest c)) const) $ \deadline ->
                                        pats [0, 1, 2, 4] (phubFields hub (pasList # refsD) (pasInt # hubIndexD)) $ \case
                                          [registeredD, activeD, retiredD, sqD] ->
                                            plet (pasByteStr # sqD) $ \sq ->
                                              pcheck $ ppool pool (pasInt # daBondD) (pasInt # penaltyD) (pasInt # floorD) inputs outputs poolIn (pasInt # poolOutD) $ \feePart payout ->
                                                plet (fee - feePart) $ \challengerFee ->
                                                  ( 0 #<= challengerFee
                                                      #&& challengerFee #<= pasInt # maxFeeD
                                                      #&& challengerFee #<= chRemaining c
                                                      #&& deadline #<= plowerBound rangeD
                                                      #&& pinvert (poolIn #== recordIndex)
                                                      #&& pinvert (poolIn #== terminalIndex)
                                                      #&& pinvert (pasInt # poolOutD #== pasInt # refundD)
                                                      -- `has_timed_out_tranche`: True is constructor 1.
                                                      #&& pconstr (chTimedOut c) (\timedOut _ -> timedOut #== 1)
                                                      #&& pasInt # chTerminalDeadline c #== deadline
                                                      -- Nothing mints or burns under the operator directories.
                                                      #&& pnoDirectoryMint # (pasByteStr # registeredD) # (pasByteStr # activeD) # (pasByteStr # retiredD) # mint
                                                      #&& pboundRemoval sq (chHeaderHash c) (chName c) redeemers (pasInt # sqRedeemerIndexD)
                                                      #&& pnodeChallenged sq inputs c
                                                      -- One challenger output carries the refund and the payout.
                                                      #&& prefund outputs (pasInt # refundD) (chChallenger c) (chRemaining c - challengerFee + recordLovelace + payout)
                                                      #&& pkeyOutputs # chChallenger c # outputs #== 1
                                                  )
                                          _ -> perror
                  _ -> perror
              _ -> perror
    _ -> perror
  where
    pdrop1 xs = pnonEmpty xs (\_ rest -> rest)

{- | @get_authentic_pool_input@ and the continued pool: the input at the index
(never a negative one) holds the pool NFT once; the output at its index sits
at the same address with the same datum and no reference script, and holds
exactly @taken@ lovelace fewer and the NFT. Passes @fee_part@ and @payout@ on.

S2 (docs/cross-validator-facts.md): the pool NFT only ever sits at
@Script(pool)@ with an inline datum, @Bonded@ or @Withdrawing { unlock_at }@,
so the input's payment credential is not checked again; the inline datum is
still required, as reading it needs it.

The continued pool is this yield's write of the slash (the pool's own @Slash@
arm, which runs on it, computes the same @taken@): its address and datum stay
what the pool validator wrote, its lovelace drops by exactly what this
transaction pays out.
-}
ppool ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PInteger -> Term s PInteger -> Term s PBool) ->
  Term s PBool
ppool pool daBond penalty floor' inputs outputs poolIn poolOut k =
  pinput (pindexFrom0 poolIn inputs) $ \_ poolInput ->
    poutput poolInput $ \address value datum _ ->
      pnonEmpty (pasMap # value) $ \ada _ ->
        plet (padaOf ada) $ \lovelace ->
          plet (lovelace - floor') $ \above ->
            -- `taken = min(da_bond, max(0, lovelace - floor))`
            plet (pminimum daBond (pif (above #< 0) 0 above)) $ \taken ->
              plet (pminimum penalty taken) $ \feePart ->
                poutput (pindexFrom0 poolOut outputs) $ \outAddress outValue outDatum outScript ->
                  pquantityIn # pool # poolName # value #== 1
                    #&& outAddress #== address
                    #&& psamePoolDatum (pinlineDatum datum) outDatum
                    #&& pnoReferenceScript outScript
                    -- L3: the Ada entry is first.
                    #&& pnonEmpty (pasMap # outValue) (\outAda outRest -> padaOf outAda #== lovelace - taken #&& pisOnlyAsset # pool # poolName # outRest)
                    #&& k feePart (taken - feePart)

poolName :: Term s PByteString
poolName = pconstant "MIDGARD_DA_BOND_POOL"

-- | @math.min@.
pminimum :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminimum a b = plet a $ \a' -> plet b $ \b' -> pif (a' #<= b') a' b'

{- | @pool_output.datum == pool_input.datum@: the output's datum is inline
(constructor 2) and its data is the spent pool datum. S2 fixes the spent
datum to @Bonded@ (@Constr 0 []@) or @Withdrawing { unlock_at }@
(@Constr 1 [Int]@), so comparing the parts is @==@ on the @Data@.
-}
psamePoolDatum :: Term s PData -> Term s PData -> Term s PBool
psamePoolDatum spent written =
  pconstr written $ \outputDatumTag outputDatumFields ->
    outputDatumTag #== 2
      #&& pconstr spent (\spentTag spentFields ->
        pconstr (pnonEmpty outputDatumFields const) (\tag fields ->
          pcaseInt
            spentTag
            [ tag #== 0 #&& pisEmpty fields
            , tag #== 1 #&& pnonEmpty fields (\unlockAt rest -> pisEmpty rest #&& pasInt # unlockAt #== pasInt # pnonEmpty spentFields const)
            ]))

{- | @list.all@ over the mint field: no policy is the registered, active or
retired operators' policy of the hub datum.
-}
pnoDirectoryMint :: Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pnoDirectoryMint = phoistAcyclic $ plam $ \registered active retired ->
  pfix $ \self -> plam $ \mint ->
    pcaseList mint (pconstant True) $ \entry rest ->
      punpair entry $ \policyD _ ->
        plet (pasByteStr # policyD) $ \policy ->
          pif
            (policy #== registered #|| policy #== active #|| policy #== retired)
            (pconstant False)
            (self # rest)

{- | @validate_state_queue_timeout_binding@: the redeemer at the index (never a
negative one) is the state-queue policy's mint redeemer, a
@RemoveUnavailableBlockAfterTimeout@ (constructor 4) naming the record's
header and challenge. It is read by position (D1): the state-queue policy and
its removal yield read it as well.
-}
pboundRemoval ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PInteger ->
  Term s PBool
pboundRemoval sq headerHash name redeemers index =
  punpair (pindexFrom0 index redeemers) $ \purpose redeemer ->
    -- `== Mint(state queue)` by its parts; the ledger builds the purpose.
    pconstr purpose (\tag fields -> tag #== 0 #&& pasByteStr # pnonEmpty fields const #== sq)
      #&& pconstr
        redeemer
        ( \arm fields ->
            arm #== 4
              #&& pats [1, 2] fields (\case
                [headerD, nameD] -> pasByteStr # headerD #== headerHash #&& pasByteStr # nameD #== name
                _ -> perror)
        )

{- | @timeout_node_status_matches@: exactly one input holds the block token
@"MBLC" ++ header hash@ under the state-queue policy in quantity one, and its
node, read by position (D1), carries the commitment's hash and is exactly
@Some(Challenged { challenge })@. The removal spends that node.
-}
pnodeChallenged :: Term s PByteString -> Term s (PBuiltinList PData) -> Challenge s -> Term s PBool
pnodeChallenged sq inputs c =
  plet (pconstant "MBLC" <> chHeaderHash c) $ \nodeName ->
    pnonEmpty (pconstrFields (pinlineDatum (ponlyHolder # sq # nodeName # inputs))) $ \nodeData _ ->
      pconstr nodeData $ \dataTag dataFields ->
        -- `expect Node { data: node }`
        dataTag #== 1
          #&& pats [2, 3] (pconstrFields (pnonEmpty dataFields const)) (\case
            [daCommitment, status] ->
              pasByteStr # daCommitment #== pblake2b_256 # (pserialiseData # chCommitment c)
                #&& pchallenged # 0 # chName c # status
            _ -> perror)

{- | The datum of the one input holding the token in quantity one; the script
fails when no input or more than one holds it.
-}
ponlyHolder :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PData)
ponlyHolder = phoistAcyclic $ plam $ \policy name ->
  pfix $ \self -> plam $ \inputs ->
    pnonEmpty inputs $ \input rest ->
      pinput input $ \_ output ->
        poutput output $ \_ value datum _ ->
          pif (pquantityIn # policy # name # value #== 1) (pguard (pnoHolder # policy # name # rest) datum) (self # rest)

pnoHolder :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pnoHolder = phoistAcyclic $ plam $ \policy name ->
  pfix $ \self -> plam $ \inputs ->
    pcaseList inputs (pconstant True) $ \input rest ->
      pinput input $ \_ output ->
        poutput output $ \_ value _ _ ->
          pif (pquantityIn # policy # name # value #== 1) (pconstant False) (self # rest)

{- | The number of outputs at @from_verification_key(owner)@: the owner's key
with no stake credential.
-}
pkeyOutputs :: Term s (PByteString :--> PBuiltinList PData :--> PInteger)
pkeyOutputs = phoistAcyclic $ plam $ \owner ->
  pfix $ \self -> plam $ \outputs ->
    pcaseList outputs 0 $ \output rest ->
      poutput output $ \address _ _ _ ->
        pnonEmpty (pconstrFields address) $ \credential afterCredential ->
          pif
            ( pconstr credential (\tag fields -> tag #== 0 #&& pasByteStr # pnonEmpty fields const #== owner)
                #&& pconstr (pnonEmpty afterCredential const) (\stakeTag _ -> stakeTag #== 1)
            )
            (1 + self # rest)
            (self # rest)
