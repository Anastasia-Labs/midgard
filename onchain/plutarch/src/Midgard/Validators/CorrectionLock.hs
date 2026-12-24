{- | Port of the @spend@ validator of
@onchain/aiken/validators/correction-lock.ak@, with
@lib/midgard/correction-lock.ak@.

The correction lock is the singleton UTxO holding the hub oracle policy's
@MIDGARD_CORRECTION_LOCK@ token. A block removal acquires it (Idle to Locked),
resumes it (Locked to the same Locked) or, on its terminal step, clears it
(back to Idle); @Deinit@ burns it with the hub oracle token.
-}
module Midgard.Validators.CorrectionLock (correctionLockSpend) where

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
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pdropStatic,
  pguard,
  pguardNot,
  pisBare,
  pisEmpty,
  pnonEmpty,
  punpair,
  (#&&),
  (#||),
 )
import Midgard.Lib.Hub (lockName, phubFieldsOf)
import Midgard.Lib.Interval (plowerBound)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Correction identity constructors of the lock datum.
fraudIdentity, availabilityIdentity :: Term s PInteger
fraudIdentity = 0
availabilityIdentity = 1

{- | @correction_lock.spend@. Every purpose but spending fails.

Parameters, in blueprint order: @hub_oracle_policy_id@ and
@m_availability_policy_id@ (an @Option@, read only by the availability arm).
-}
correctionLockSpend :: Term s (PData :--> PData :--> PData :--> PUnit)
correctionLockSpend = plam $ \hubData availabilityData ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pnonEmpty purposeFields $ \ownRef afterRef ->
          -- `expect Some(current_datum) = datum`: `None` has no field.
          plet (pat 0 (pconstrFields (pat 0 afterRef))) $ \current ->
            pspend (pasByteStr # hubData) availabilityData tx redeemer ownRef current
      ]

pspend ::
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PUnit
pspend hub availabilityData tx redeemer ownRef current =
  pats [0, 1, 2, 4, 7, 9] tx $ \case
    [inputsData, refsData, outputsData, mintData, range, redeemersData] ->
      plet (pasList # inputsData) $ \inputs ->
        plet (pasList # outputsData) $ \outputs ->
          plet (ptokens # hub # (pasMap # mintData)) $ \hubMint ->
            -- `unique_input` and `output_is_dedicated` for the own input: no
            -- other input holds exactly one lock token, and the own input
            -- holds Ada and the lock token only, with no reference script.
            -- Its address is its own, so that part of the check is moot.
            poutput (pownLock # hub # ownRef # inputs) $ \ownAddress ownValue _ ownScript ->
              pnonEmpty (pasMap # ownValue) $ \ownAda ownAssets ->
                pguard (pnoReferenceScript ownScript #&& pisOnlyAsset # hub # lockName # ownAssets) $
                  -- The redeemer's one field is read by position (D1).
                  pconstr redeemer $ \arm fields ->
                    plet (pasInt # pat 0 fields) $ \index ->
                      pcaseInt
                        arm
                        [ -- Correct { hub_oracle_ref_input_index }
                          pcorrect
                            hub
                            availabilityData
                            inputs
                            (pasList # refsData)
                            outputs
                            hubMint
                            range
                            (pasMap # redeemersData)
                            ownAddress
                            (padaOf ownAda)
                            current
                            (phubFields # hub # pindexFrom0 index (pasList # refsData))
                        , -- Deinit { hub_oracle_input_index }
                          plet (phubFields # hub # pindexFrom0 index inputs) $ \hubFields ->
                            pcheck
                              ( pisDeinit # (pmintRedeemer # (pasByteStr # pat 4 hubFields) # (pasMap # redeemersData))
                                  #&& pisIdle # current
                                  #&& pquantity # lockName # hubMint #== -1
                                  #&& pnoHolderOut # hub # lockName # outputs
                              )
                        ]
    _ -> perror

pcorrect ::
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pcorrect hub availabilityData inputs refs outputs hubMint range redeemers ownAddress ownLovelace current hubFieldsAll =
  -- The hub datum is read by position: field 4 is `state_queue`, field 6
  -- `fraud_proof`.
  plet (pdropStatic 4 hubFieldsAll) $ \hubFields ->
    plet
      ( plam $ \currentOk target identity identityName terminal ->
          pcheck
            ( currentOk
                #&& pquantity # lockName # hubMint #== 0
                #&& poutput (puniqueHolderOut # hub # lockName # outputs) (\address value datum referenceScript ->
                  pnoReferenceScript referenceScript
                    -- Both addresses are built by the ledger.
                    #&& address #== ownAddress
                    #&& pnonEmpty (pasMap # value) (\ada assets ->
                      pisOnlyAsset # hub # lockName # assets
                        -- The corrector may add Ada but never remove it.
                        #&& ownLovelace #<= padaOf ada)
                    -- `datum_transition_is_valid`: the written datum is
                    -- exactly Idle after the terminal step and exactly the
                    -- expected lock otherwise.
                    #&& plet (pinlineDatum datum) (\next ->
                      pif terminal (pisIdle # next) (pisLocked # target # identity # identityName # next)))
            )
      )
      $ \finish ->
        pconstr (pmintRedeemer # (pasByteStr # pat 0 hubFields) # redeemers) $ \sqArm sqFields ->
          pcaseInt
            sqArm
            [ perror
            , perror
            , perror
            , -- RemoveFraudulentBlockHeader
              pats [2, 4, 5] sqFields $ \case
                [headerData, proofIndex, approach] ->
                  plet (pasByteStr # headerData) $ \target ->
                    pproofName (pasByteStr # pat 2 hubFields) (pindexFrom0 (pasInt # proofIndex) refs) $ \proofName ->
                      -- `asset_name_to_header_hash`: the name after its
                      -- four-byte category id.
                      pguard (psliceBS # 4 # (plengthBS # proofName - 4) # proofName #== target) $
                        finish
                          # (pisIdle # current #|| pisLocked # target # fraudIdentity # proofName # current)
                          # target
                          # fraudIdentity
                          # proofName
                          -- RemoveLastFraudulentBlock is terminal,
                          -- RemoveFraudulentBlocksLink is not.
                          # pconstr approach (\tag _ -> pcaseInt tag [pconstant True, pconstant False])
                _ -> perror
            , -- RemoveUnavailableBlockAfterTimeout
              pats [1, 2, 3] sqFields $ \case
                [headerData, challengeData, approach] ->
                  plet (pasByteStr # headerData) $ \target ->
                    plet (pasByteStr # challengeData) $ \challengeName ->
                      -- `expect Some(availability_policy_id)`.
                      pconstr availabilityData $ \someTag someFields ->
                        pcaseInt
                          someTag
                          [ pguard (plengthBS # challengeName #== 32) $
                              finish
                                # pif
                                  (pisIdle # current)
                                  (pchallengeExpired (pasByteStr # pat 0 someFields) challengeName target inputs range)
                                  (pisLocked # target # availabilityIdentity # challengeName # current)
                                # target
                                # availabilityIdentity
                                # challengeName
                                -- PruneUnavailableBlockDescendant is not
                                -- terminal, RemoveLastUnavailableBlock is.
                                # pconstr approach (\tag _ -> pcaseInt tag [pconstant False, pconstant True])
                          ]
                _ -> perror
            ]

{- | The fields of the hub oracle datum of an input or reference input
(@utils.get_authentic_input_of@): its payment credential is
@Script(hub policy)@ and its value is Ada and one hub oracle token. The datum
is inline and read by position.
-}
phubFields :: Term s (PByteString :--> PData :--> PBuiltinList PData)
phubFields = phoistAcyclic $ plam phubFieldsOf

{- | @fraud_proof.get_proven_fraud_record_with_identity@ without the datum: the
reference input's value is Ada and one token of the fraud-proof policy, whose
asset name is passed on. The datum (the fraud prover) is not used here.
-}
pproofName :: Term s PByteString -> Term s PData -> (Term s PByteString -> Term s PUnit) -> Term s PUnit
pproofName fraudPolicy input k =
  pinput input $ \_ output ->
    poutput output $ \_ value _ _ ->
      pnonEmpty (pasMap # value) $ \_ assets ->
        pnonEmpty assets $ \entry moreAssets ->
          punpair entry $ \policy tokens ->
            pnonEmpty (pasMap # tokens) $ \token moreTokens ->
              punpair token $ \name quantity ->
                pguard
                  ( pisEmpty moreAssets
                      #&& pisEmpty moreTokens
                      #&& pasByteStr # policy #== fraudPolicy
                      #&& pasInt # quantity #== 1
                  )
                  (k (pasByteStr # name))

{- | The Idle acquire of an availability correction: the one input holding
exactly one challenge token sits at @Script(availability policy)@ with no
stake credential, and its record names this challenge and this header, and
its response deadline is at or before the validity range's inclusive lower
bound. The record is read by position.
-}
pchallengeExpired ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
pchallengeExpired availabilityPolicy challengeName target inputs range =
  poutput (puniqueHolderIn # availabilityPolicy # challengeName # inputs) $ \address _ datum _ ->
    pscriptUnstaked # availabilityPolicy # address
      #&& pats [0, 1, 4] (pconstrFields (pinlineDatum datum)) (\case
        [commitment, recordName, deadline] ->
          pasByteStr # recordName #== challengeName
            #&& pasByteStr # pat 2 (pconstrFields commitment) #== target
            #&& pasInt # deadline #<= plowerBound range
        _ -> perror)

-- | @Idle@: exactly @Constr 0 []@.
pisIdle :: Term s (PData :--> PBool)
pisIdle = pisBare 0

-- | The state queue's @Deinit@: exactly @Constr 1 []@.
pisDeinit :: Term s (PData :--> PBool)
pisDeinit = pisBare 1

{- | Exactly @Locked { target, identity { name } }@: @Constr 1@ with the target
bytes and the identity, which is @Constr identity@ with the name bytes. Only a
datum that is not this one fails the script instead of giving @False@, and
every caller rejects on @False@ as well.
-}
pisLocked :: Term s (PByteString :--> PInteger :--> PByteString :--> PData :--> PBool)
pisLocked = phoistAcyclic $ plam $ \target identity name d ->
  pconstr d $ \tag fields ->
    tag #== 1
      #&& pnonEmpty fields (\targetData afterTarget ->
        pnonEmpty afterTarget $ \identityData afterIdentity ->
          pisEmpty afterIdentity
            #&& pasByteStr # targetData #== target
            #&& pconstr identityData (\identityTag identityFields ->
              identityTag #== identity
                #&& pnonEmpty identityFields (\nameData afterName ->
                  pisEmpty afterName #&& pasByteStr # nameData #== name)))

-- Walks over inputs and outputs ----------------------------------------------

{- | Whether an output's value holds exactly one token of the policy and name
(@quantity_of(value, policy, name) == 1@).
-}
pholds :: Term s (PByteString :--> PByteString :--> PData :--> PBool)
pholds = phoistAcyclic $ plam $ \policy name output ->
  poutput output $ \_ value _ _ -> pquantityIn # policy # name # value #== 1

presolved :: Term s PData -> Term s PData
presolved input = pinput input (\_ output -> output)

{- | The own input's resolved output (@unique_input@ and the own reference):
no other input holds exactly one lock token. An input list without the own
reference fails.
-}
pownLock :: Term s (PByteString :--> PData :--> PBuiltinList PData :--> PData)
pownLock = phoistAcyclic $ plam $ \hub ownRef ->
  pfix
    ( \self -> plam $ \inputs ->
        pnonEmpty inputs $ \input rest ->
          pinput input $ \ref output ->
            pif
              (poutRefEq # ref # ownRef)
              (pguard (pnoHolderIn # hub # lockName # rest) output)
              (pguardNot (pholds # hub # lockName # output) (self # rest))
    )

-- | The resolved output of the one input holding exactly one such token.
puniqueHolderIn :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PData)
puniqueHolderIn = phoistAcyclic $ pfix $ \self -> plam $ \policy name inputs ->
  pnonEmpty inputs $ \input rest ->
    plet (presolved input) $ \output ->
      pif
        (pholds # policy # name # output)
        (pguard (pnoHolderIn # policy # name # rest) output)
        (self # policy # name # rest)

pnoHolderIn :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pnoHolderIn = phoistAcyclic $ pfix $ \self -> plam $ \policy name inputs ->
  pcaseList inputs (pconstant True) $ \input rest ->
    pif (pholds # policy # name # presolved input) (pconstant False) (self # policy # name # rest)

-- | @correction_lock.unique_output@ without its dedicated-output check.
puniqueHolderOut :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PData)
puniqueHolderOut = phoistAcyclic $ pfix $ \self -> plam $ \policy name outputs ->
  pnonEmpty outputs $ \output rest ->
    pif
      (pholds # policy # name # output)
      (pguard (pnoHolderOut # policy # name # rest) output)
      (self # policy # name # rest)

-- | @correction_lock.has_no_output@ for the lock.
pnoHolderOut :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pnoHolderOut = phoistAcyclic $ pfix $ \self -> plam $ \policy name outputs ->
  pcaseList outputs (pconstant True) $ \output rest ->
    pif (pholds # policy # name # output) (pconstant False) (self # policy # name # rest)
