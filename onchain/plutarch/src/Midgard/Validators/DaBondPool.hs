-- | Port of @onchain/aiken/validators/da-bond-pool.ak@.
module Midgard.Validators.DaBondPool (daBondPool) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  padaOf,
  pfindInput,
  pindex,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pnoReferenceScript,
  poutput,
  pquantity,
  pquantityIn,
  pscriptContext,
  pscriptHashOf,
  pscriptUnstaked,
  pspendsRef,
  ptokens,
  ptokensPresent,
 )
import Midgard.Lib.DaParams (pdaParams, pquorum)
import Midgard.Lib.Data (pat, pcaseInt, pcheck, pconstr, pconstrFields, pdropStatic, pguard, pisBare, pisEmpty, pnonEmpty, punpair, (#&&))
import Midgard.Lib.Interval (pclosedUpperBound, plowerBound)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @da_bond_pool@: the pooled DA committee bond, one script for the @mint@
and @spend@ handlers. Every other purpose fails.

Parameters, in blueprint order: @init_ref@, @hub_oracle_policy_id@,
@da_params_policy_id@, @parameters@ (an @availability.ParametersV1@ record,
read by position).
-}
daBondPool :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
daBondPool env = plam $ \initRef hubPolicy paramsPolicy parameters ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ mintPool initRef parameters tx redeemer (pasByteStr # pat 0 purposeFields)
      , spendPool env (pasByteStr # hubPolicy) (pasByteStr # paramsPolicy) parameters tx redeemer (pat 0 purposeFields)
      ]

poolName :: Term s PByteString
poolName = pconstant "MIDGARD_DA_BOND_POOL"

-- ParametersV1 field positions.
paramDaBond, paramMinTopUp, paramPoolFloor :: Integer
paramDaBond = 1
paramMinTopUp = 9
paramPoolFloor = 10

pparameter :: Integer -> Term s PData -> Term s PInteger
pparameter i parameters = pasInt # pat i (pconstrFields parameters)

{- | One-shot: spends @init_ref@ and mints the one NFT to a @Bonded@ pool at
@Script(own policy)@ with no stake credential. There is no burn arm.
-}
mintPool :: Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s PData -> Term s PByteString -> Term s PUnit
mintPool initRef parameters tx redeemer policy =
  pnonEmpty tx $ \inputs afterInputs ->
    pnonEmpty (pdropStatic 1 afterInputs) $ \outputs afterOutputs ->
      -- L15: the own policy is in the mint field. Its tokens are exactly one
      -- pool NFT.
      pnonEmpty (ptokensPresent # policy # (pasMap # pat 1 afterOutputs)) $ \token others ->
        punpair token $ \name quantity ->
          pguard (pisEmpty others #&& pasByteStr # name #== poolName #&& pasInt # quantity #== 1) $
            pguard (pspendsRef # initRef # (pasList # inputs)) $
              -- The redeemer's one field is read by position (D1).
              plet (pasInt # pat 0 (pconstrFields redeemer)) $ \outputIndex ->
                -- `list.at` refuses a negative index.
                  poutput (pindexFrom0 outputIndex (pasList # outputs)) $ \address value datum referenceScript ->
                    pguard
                      ( pnoReferenceScript referenceScript
                          #&& pisBonded # pinlineDatum datum
                          #&& pscriptUnstaked # policy # address
                      )
                      $ pnonEmpty (pasMap # value)
                      $ \ada rest ->
                        -- L3: the Ada entry is first, so the rest is the value
                        -- without lovelace (docs/ledger-invariants.md).
                        pcheck
                          ( pisOnlyAsset # policy # poolName # rest
                              #&& pparameter paramPoolFloor parameters #<= padaOf ada
                          )

spendPool ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PData ->
  Term s PUnit
spendPool env hubPolicy paramsPolicy parameters tx redeemer ownRef =
  pnonEmpty tx $ \inputsData afterInputs ->
    pnonEmpty afterInputs $ \refsData afterRefs ->
      pnonEmpty afterRefs $ \outputsData afterOutputs ->
        plet (pasList # inputsData) $ \inputs ->
        plet (pasList # outputsData) $ \outputs ->
        -- afterOutputs: fee, mint, certificates, withdrawals, validity range,
        -- signatories, redeemers, ...
        poutput (pfindInput # ownRef # inputs) $ \poolAddress poolValue poolDatum _ ->
          plet (pscriptHashOf poolAddress) $ \ownPolicy ->
            -- L3: the Ada entry is first; unpack the value map once.
            pnonEmpty (pasMap # poolValue) $ \poolAda poolRest ->
              pguard (pquantity # poolName # (ptokens # ownPolicy # poolRest) #== 1) $
                -- S2 (docs/cross-validator-facts.md): one pool NFT exists, so
                -- no second input at this script can pass the check above, and
                -- Aiken's count of the inputs at the pool credential is not
                -- repeated. S2 also fixes the spent datum to Bonded or
                -- Withdrawing{Int}, so it is read without Aiken's cast.
                pconstr (pinlineDatum poolDatum) (\inTag inFields ->
                  plet (padaOf poolAda) $ \inLovelace ->
                      pconstr redeemer $ \arm fields ->
                        let continue = pcontinuing # outputs
                         in pcaseInt
                              arm
                              [ -- TopUp { output_index }
                                continue # (pasInt # pat 0 fields) # ownPolicy
                                  # plam
                                    ( \outDatum outLovelace ->
                                        pcheck
                                          ( psameDatum inTag inFields outDatum
                                              #&& pparameter paramMinTopUp parameters #<= outLovelace - inLovelace
                                          )
                                    )
                              , -- Slash { hub_oracle_ref_input_index,
                                --   state_queue_mint_redeemer_index,
                                --   correction_lock_input_index, output_index }
                                pnonEmpty fields $ \hubIndex afterHub ->
                                  pnonEmpty afterHub $ \redeemerIndex afterRedeemer ->
                                    pnonEmpty afterRedeemer $ \lockIndex afterLock ->
                                      pguard
                                        ( pslashBound
                                            # hubPolicy
                                            # (pasList # refsData)
                                            # (pasInt # hubIndex)
                                            # (pasMap # pat 6 afterOutputs)
                                            # (pasInt # redeemerIndex)
                                        )
                                        $ pguard (pidleLock # hubPolicy # inputs # (pasInt # lockIndex))
                                        $ pconstr parameters
                                        $ \_ params ->
                                          plet
                                            ( pminimum
                                                (pasInt # pat paramDaBond params)
                                                (pbacking inLovelace (pasInt # pat paramPoolFloor params))
                                            )
                                            $ \taken ->
                                              continue # (pasInt # pat 0 afterLock) # ownPolicy
                                                # plam
                                                  ( \outDatum outLovelace ->
                                                      pcheck
                                                        ( psameDatum inTag inFields outDatum
                                                            #&& outLovelace #== inLovelace - taken
                                                        )
                                                  )
                              , -- BeginWithdraw { da_params_ref_input_index, output_index }
                                pnonEmpty fields $ \paramsIndex afterParams ->
                                  pnonEmpty (pdropStatic 4 afterOutputs) $ \range afterRange ->
                                    pguard (pownerQuorum paramsPolicy refsData paramsIndex (pat 0 afterRange)) $
                                      pguard (inTag #== 0) $
                                        -- Anchored at the inclusive upper bound.
                                        plet (pclosedUpperBound env.maxValidityRangeLength range) $ \upper ->
                                          continue # (pasInt # pat 0 afterParams) # ownPolicy
                                            # plam
                                              ( \outDatum outLovelace ->
                                                  pcheck
                                                    ( pisWithdrawingAt # (upper + pconstant env.daBondWithdrawDelayMs) # outDatum
                                                        #&& outLovelace #== inLovelace
                                                    )
                                              )
                              , -- CancelWithdraw { da_params_ref_input_index, output_index }
                                pnonEmpty fields $ \paramsIndex afterParams ->
                                  pguard (pownerQuorum paramsPolicy refsData paramsIndex (pat 5 afterOutputs)) $
                                    pguard (inTag #== 1) $
                                      continue # (pasInt # pat 0 afterParams) # ownPolicy
                                        # plam
                                          ( \outDatum outLovelace ->
                                              pcheck (pisBonded # outDatum #&& outLovelace #== inLovelace)
                                          )
                              , -- CompleteWithdraw { amount, da_params_ref_input_index, output_index }
                                pnonEmpty fields $ \amountData afterAmount ->
                                  pnonEmpty afterAmount $ \paramsIndex afterParams ->
                                    pnonEmpty (pdropStatic 4 afterOutputs) $ \range afterRange ->
                                      pguard (pownerQuorum paramsPolicy refsData paramsIndex (pat 0 afterRange)) $
                                                                                pguard (inTag #== 1) $
                                          pguard (pnonEmpty inFields (\unlockAt _ -> pasInt # unlockAt) #<= plowerBound range) $
                                            plet (pasInt # amountData) $ \amount ->
                                              pguard
                                                ( 0 #< amount
                                                    #&& amount #<= pbacking inLovelace (pparameter paramPoolFloor parameters)
                                                )
                                                $ continue # (pasInt # pat 0 afterParams) # ownPolicy
                                                  # plam
                                                    ( \outDatum outLovelace ->
                                                        pcheck (pisBonded # outDatum #&& outLovelace #== inLovelace - amount)
                                                    )
                              ]
                  )

pminimum :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminimum a b = plet a $ \a' -> plet b $ \b' -> pif (b' #< a') b' a'

-- | @lovelace_backing@: lovelace above the floor, never below zero.
pbacking :: Term s PInteger -> Term s PInteger -> Term s PInteger
pbacking lovelace floor' = plet (lovelace - floor') $ \above -> pif (above #< 0) 0 above

pisBonded :: Term s (PData :--> PBool)
pisBonded = pisBare 0

pisWithdrawingAt :: Term s (PInteger :--> PData :--> PBool)
pisWithdrawingAt = phoistAcyclic $ plam $ \unlockAt d ->
  pconstr d $ \tag fields ->
    tag #== 1 #&& pnonEmpty fields (\x rest -> pasInt # x #== unlockAt #&& pisEmpty rest)

{- | An output datum equal to the spent pool datum, whose shape S2 fixes:
@Bonded@ has no field and @Withdrawing@ one integer. Comparing the parts is
the same as @==@ on the @Data@ for every output datum.
-}
psameDatum :: Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PBool
psameDatum inTag inFields outDatum =
  pif
    (inTag #== 0)
    (pisBonded # outDatum)
    (pisWithdrawingAt # pnonEmpty inFields (\x _ -> pasInt # x) # outDatum)

{- | @continuing_pool_output@: the output at the index (never a negative
one) sits at the pool address, carries an inline datum and no reference
script, and holds lovelace and the pool NFT only. Passes its datum and
lovelace on.
-}
pcontinuing ::
  Term
    s
    ( PBuiltinList PData
        :--> PInteger
        :--> PByteString
        :--> (PData :--> PInteger :--> PUnit)
        :--> PUnit
    )
pcontinuing = phoistAcyclic $ plam $ \outputs outputIndex ownPolicy k ->
  poutput (pindexFrom0 outputIndex outputs) $ \address value datum referenceScript ->
      -- S2: the pool address is Script(own policy) with no stake credential,
      -- so `address == pool_address` is a test for exactly that address.
      pguard (pnoReferenceScript referenceScript #&& pscriptUnstaked # ownPolicy # address) $
        pnonEmpty (pasMap # value) $ \ada rest ->
          -- L3: the Ada entry is first.
          pguard (pisOnlyAsset # ownPolicy # poolName # rest) $
            k # pinlineDatum datum # padaOf ada

{- | The Slash binding to the first step of an unavailable-block removal: the
state-queue policy is field 4 of the authentic hub oracle's datum, and the
redeemer at the given index is that policy's mint redeemer with constructor
@RemoveUnavailableBlockAfterTimeout@ (4).
-}
pslashBound ::
  Term
    s
    ( PByteString
        :--> PBuiltinList PData
        :--> PInteger
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PInteger
        :--> PBool
    )
pslashBound = phoistAcyclic $ plam $ \hubPolicy refs hubIndex redeemers redeemerIndex ->
  -- `list.at` refuses a negative index.
  pguard (0 #<= redeemerIndex) $
    pinput (pindexFrom0 hubIndex refs) $ \_ hub ->
      poutput hub $ \address value datum _ ->
        -- `utils.get_authentic_input_of`: at `Script(hub policy)`, and the
        -- value apart from Ada is the one hub oracle token. L3: Ada is first.
        pguard
          ( pscriptHashOf address #== hubPolicy
              #&& pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # hubPolicy # pconstant "MIDGARD_HUB_ORACLE" # rest)
          )
          $ pconstr (pinlineDatum datum)
          $ \hubTag hubFields ->
            pguard (hubTag #== 0) $
              plet (pasByteStr # pat 4 hubFields) $ \stateQueuePolicy ->
                punpair (pindex # redeemerIndex # redeemers) $ \redeemerPurpose stateQueueRedeemer ->
                  -- `Mint(policy)` compared by its parts; the ledger builds
                  -- the purpose.
                  pconstr redeemerPurpose (\tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== stateQueuePolicy)
                    #&& pconstr stateQueueRedeemer (\tag _ -> tag #== 4)

{- | The input at the index carries the correction-lock token once and its
inline datum is @Idle@ (@Constr 0 []@): @decode_datum(lock) == Idle@.
-}
pidleLock :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PBool)
pidleLock = phoistAcyclic $ plam $ \hubPolicy inputs lockIndex ->
    pinput (pindexFrom0 lockIndex inputs) $ \_ lock ->
      poutput lock $ \_ value datum _ ->
        pquantityIn # hubPolicy # pconstant "MIDGARD_CORRECTION_LOCK" # value #== 1
          #&& pisBonded # pinlineDatum datum

{- | @owner_quorum_signed@: the owners of the DA params in the reference input
at the redeemer's index have signed, to their threshold.
-}
pownerQuorum :: Term s PByteString -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pownerQuorum paramsPolicy referenceInputs index signatories =
  pnonEmpty (pdropStatic 3 (pdaParams # paramsPolicy # (pasList # referenceInputs) # (pasInt # index))) $ \owners afterOwners ->
    pquorum # (pasList # owners) # (pasList # signatories) # (pasInt # pat 0 afterOwners)
