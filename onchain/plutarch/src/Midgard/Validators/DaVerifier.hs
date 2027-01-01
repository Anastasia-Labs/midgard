-- | Port of @onchain/aiken/validators/da-verifier.ak@.
module Midgard.Validators.DaVerifier (daVerifierCommittee, daVerifierCelestia) where

import Data.ByteString qualified as BS
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  poutput,
  pquantity,
  pscriptContext,
  psignedBy,
  ptokens,
  txReferenceInputs,
  txSignatories,
  txValidRange,
 )
import Midgard.Lib.Interval (pbound)
import Midgard.Lib.DaParams (pdaParams)
import Midgard.Lib.Data (pat, pcaseInt, pcaseList, pconstr, pconstrFields, pguard, pnoMore, pnonEmpty)
import Plutarch.Builtin.Crypto (pblake2b_256, pverifyEd25519Signature)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @response_window_ms_v1(payload) != None@: the payload is in the small or
the full window, @0 < payload <= 64 MiB@.
-}
pwindowed :: Term s PInteger -> Term s PBool
pwindowed payload = pif (0 #< payload) (payload #<= 67_108_864) (pconstant False)

{- | @descriptors_are_canonical_v1@ from index 0 and offset 0: True, or the
script fails.

Each descriptor's constructor index and field count are checked although
Aiken's only check of them is its redeemer cast. The descriptors are part of
the signed commitment, whose hash the state queue stores; the challenge open
reads the commitment back with a typed cast
(@lib/midgard/availability-challenge-validation.ak:235@) and requires its
hash to match the node (@:266@). A descriptor of another shape would let the
committee attest to a block no challenge can ever open, so its bond could
never be slashed.
-}
pdescriptorsCanonical :: Term s (PInteger :--> PInteger :--> PInteger :--> PBuiltinList PData :--> PBool)
pdescriptorsCanonical = phoistAcyclic $ plam $ \chunk tranche payload descriptors ->
  plet (chunk - 1) $ \chunkLess1 ->
    ( pfix $ \self -> plam $ \index offset ds ->
        pcaseList ds (offset #== payload) $ \d rest ->
          plet (payload - offset) $ \remaining ->
            plet (pif (remaining #< tranche) remaining tranche) $ \len ->
              pconstr d $ \tag fields ->
                pguard (tag #== 0) $
                  pnonEmpty fields $ \trancheIndex f1 ->
                    pnonEmpty f1 $ \startOffset f2 ->
                      pnonEmpty f2 $ \byteLength f3 ->
                        pnonEmpty f3 $ \chunkCount f4 ->
                          pnonEmpty f4 $ \chunkCommitment f5 ->
                            pnonEmpty f5 $ \terminal f6 ->
                              pnoMore f6
                                $ pguard (0 #< len)
                                $ pguard (pasInt # trancheIndex #== index)
                                $ pguard (pasInt # startOffset #== offset)
                                $ pguard (pasInt # byteLength #== len)
                                $ pguard (pasInt # chunkCount #== pdiv # (len + chunkLess1) # chunk)
                                $ pguard (plengthBS # (pasByteStr # chunkCommitment) #== 32)
                                $ pguard (plengthBS # (pasByteStr # terminal) #== 32)
                                $ self # (index + 1) # (offset + len) # rest
    )
      # 0
      # 0
      # descriptors

{- | @verify_attestation@ without the canonical-form check, which the callers
make: the commitment hashes to the expected bytes, the witnesses are at least
@need@ bytes (@da_threshold * 65@), and every witness is a valid signature of
the attestation message by a committee key, in strictly ascending key order.
True, or the script fails.

The commitment is serialised once for both hashes.
-}
pattest :: Term s (PByteString :--> PByteString :--> PInteger :--> PData :--> PByteString :--> PByteString :--> PBool)
pattest = phoistAcyclic $ plam $ \timeBytes committee need commitment expected witnesses ->
  plet (pserialiseData # commitment) $ \bytes ->
    pguard (pblake2b_256 # bytes #== expected) $
      plet (plengthBS # witnesses) $ \size ->
        pguard (need #<= size) $
          plet (pblake2b_256 # (pconstant "MidgardDaAvailabilityAttestationV1" <> bytes <> timeBytes)) $ \message ->
            -- A witness is one signer index byte and a 64-byte signature. An
            -- index past the committee slices a key shorter than 32 bytes, and
            -- a trailing partial witness a signature shorter than 64 bytes;
            -- the builtin refuses both.
            ( pfix $ \self -> plam $ \cursor minimum ->
                pif (cursor #== size) (pconstant True) $
                  plet (pbyteToInteger # (pindexBS # witnesses # cursor)) $ \signer ->
                    pguard (minimum #<= signer) $
                      pguard
                        ( pverifyEd25519Signature
                            # (psliceBS # (signer * 32) # 32 # committee)
                            # message
                            # (psliceBS # (cursor + 1) # 64 # witnesses)
                        )
                        $ self # (cursor + 65) # (signer + 1)
            )
              # 0
              # 0

{- | @da_verifier.committee.withdraw@.

Parameters, in blueprint order: @da_params_policy_id@,
@hub_oracle_policy_id@, @da_bond_pool_policy_id@, @availability_parameters@.
-}
daVerifierCommittee :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
daVerifierCommittee = plam $ \daParamsPolicyD hubPolicyD poolPolicyD parameters ctx ->
  pscriptContext ctx $ \txFields redeemer purpose _ ->
    -- Only the withdraw purpose (index 2) is handled; every other one fails.
    pcaseInt
      purpose
      [ perror
      , perror
      , pnonEmpty (pasList # redeemer) $ \first rest ->
          pentry first $ \firstHeaderD firstCommitmentHashD proofD ->
            -- `CommitteeDaProof`, kept exactly for the reason at 'pentry'.
            -- Its four fields are of their kinds by the reads below.
            pconstr proofD $ \proofTag proofFields ->
              pcaseInt proofTag
                [ pnonEmpty proofFields $ \commitmentD p1 ->
                    pnonEmpty p1 $ \paramsIndexD p2 ->
                      pnonEmpty p2 $ \poolIndexD p3 ->
                        pnonEmpty p3 $ \witnessesD p4 ->
                          pnoMore p4 $
                            plet (pasList # pat txReferenceInputs txFields) $ \refs ->
                              -- ParametersV1 fields 0 (response_geometry), 1
                              -- (da_bond_lovelace) and 10 (da_bond_pool_floor_lovelace).
                              pnonEmpty (pconstrFields parameters) $ \geometryP afterGeometryP ->
                                pnonEmpty afterGeometryP $ \bondP afterBondP ->
                                  pnonEmpty (pconstrFields geometryP) $ \chunkP g1 ->
                                    pnonEmpty g1 $ \trancheP g2 ->
                                      -- Commit already checks both bounds. A signature must expire
                                      -- at this upper bound even for an event-only catch-up slice.
                                      pbound (pat 1 (pconstrFields (pat txValidRange txFields))) $ \_ fields inclusive ->
                                        plet (pserialiseData # (pforgetData (pdata (pasInt # pat 0 fields - pif inclusive 0 1)))) $ \timeBytes ->
                                          pcommittee
                                            timeBytes
                                            (pasByteStr # daParamsPolicyD)
                                            (pasByteStr # hubPolicyD)
                                            (pasByteStr # poolPolicyD)
                                            (pasInt # chunkP)
                                            (pasInt # trancheP)
                                            (pasInt # pat 0 g2)
                                            (pasInt # bondP)
                                            (pasInt # pat 8 afterBondP)
                                            refs
                                            firstHeaderD
                                            firstCommitmentHashD
                                            commitmentD
                                            (pasInt # paramsIndexD)
                                            (pasInt # poolIndexD)
                                            witnessesD
                                            rest
                ]
      ]

pcommittee ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pcommittee
  timeBytes
  daParamsPolicy
  hubPolicy
  poolPolicy
  chunkP
  trancheP
  maxTranchesP
  bond
  floorLovelace
  refs
  firstHeaderD
  firstCommitmentHashD
  commitmentD
  paramsIndex
  poolIndex
  witnessesD
  rest =
    -- The committee (field 0) and its threshold (field 2) of the DA params.
    pnonEmpty (pdaParams # daParamsPolicy # refs # paramsIndex) $ \committeeD afterCommittee ->
      plet (pasByteStr # committeeD) $ \committee ->
        plet (pasInt # pat 1 afterCommittee * 65) $ \need ->
          pguard (ppoolBonded poolPolicy bond floorLovelace (pindexFrom0 poolIndex refs)) $
            pbase committee need $ \versionD depD geometryD chunk tranche ->
              pcontinuations timeBytes committee need versionD depD geometryD chunk tranche # rest
  where
    -- The first proof: a full CommitmentV1.
    pbase committee need k =
      pconstr commitmentD $ \commitmentTag commitmentFields ->
        -- Constructor index and field count of the commitment and of its
        -- geometry are checked for the reason given at
        -- 'pdescriptorsCanonical': they are hashed into the attested commitment.
        pguard (commitmentTag #== 0) $
          pnonEmpty commitmentFields $ \versionD c1 ->
            pnonEmpty c1 $ \depD c2 ->
              pnonEmpty c2 $ \headerD c3 ->
                pnonEmpty c3 $ \payloadD c4 ->
                  pnonEmpty c4 $ \geometryD c5 ->
                    pnonEmpty c5 $ \descriptorsD c6 ->
                      pnoMore c6
                        $ plet (pasByteStr # depD)
                        $ \dep ->
                          plet (pasByteStr # headerD) $ \header ->
                            plet (pasInt # payloadD) $ \payload ->
                              pguard (dep #== hubPolicy)
                                $ pguard (header #== pasByteStr # firstHeaderD)
                                $ pguard (pasInt # versionD #== 1)
                                -- Aiken also requires 28 bytes of the deployment
                                -- identity. It equals a parameter, checked above,
                                -- and a parameter's width is not checked on chain.
                                $ pguard (plengthBS # header #== 28)
                                $ pguard (pwindowed payload)
                                $ pconstr geometryD
                                $ \geometryTag geometryFields ->
                                  pguard (geometryTag #== 0) $
                                    pnonEmpty geometryFields $ \chunkD e1 ->
                                      pnonEmpty e1 $ \trancheD e2 ->
                                        pnonEmpty e2 $ \maxTranchesD e3 ->
                                          pnoMore e3 $
                                            plet (pasInt # chunkD) $ \chunk ->
                                              plet (pasInt # trancheD) $ \tranche ->
                                                -- `commitment.response_geometry ==
                                                -- parameters.response_geometry`, by part: the
                                                -- commitment side is constructor 0 with exactly
                                                -- three integers, checked above.
                                                pguard (chunk #== chunkP)
                                                  $ pguard (tranche #== trancheP)
                                                  $ pguard (pasInt # maxTranchesD #== maxTranchesP)
                                                  $ pguard (pdescriptorsCanonical # chunk # tranche # payload # (pasList # descriptorsD))
                                                  $ pguard
                                                    ( pattest
                                                        # timeBytes
                                                        # committee
                                                        # need
                                                        # commitmentD
                                                        # (pasByteStr # firstCommitmentHashD)
                                                        # (pasByteStr # witnessesD)
                                                    )
                                                  $ k versionD depD geometryD chunk tranche

{- | Every later proof: the first proof's commitment with its own header,
payload length and descriptors. Version, deployment identity and geometry are
the first commitment's, already checked, so only the parts that change are
checked again.
-}
pcontinuations ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData :--> PUnit)
pcontinuations timeBytes committee need versionD depD geometryD chunk tranche =
  pfix $ \self -> plam $ \entries ->
    pcaseList entries (pconstant ()) $ \entry more ->
      pentry entry $ \headerD commitmentHashD proofD ->
        -- `CommitteeContinuation`, kept exactly for the reason at 'pentry'.
        -- Its three fields are of their kinds by the reads below.
        pconstr proofD $ \proofTag proofFields ->
          pcaseInt
            proofTag
            [ pnonEmpty proofFields $ \payloadD c1 ->
                pnonEmpty c1 $ \descriptorsD c2 ->
                  pnonEmpty c2 $ \witnessesD c3 ->
                    pnoMore c3 $
                      plet (pasInt # payloadD) $ \payload ->
                        pguard (plengthBS # (pasByteStr # headerD) #== 28)
                          $ pguard (pwindowed payload)
                          $ pguard (pdescriptorsCanonical # chunk # tranche # payload # (pasList # descriptorsD))
                          $ pguard
                            ( pattest
                                # timeBytes
                                # committee
                                # need
                                # pforgetData
                                  ( pconstrBuiltin
                                      # 0
                                      # foldr
                                        (\x xs -> pconsBuiltin # x # xs)
                                        (pcon PNil)
                                        [versionD, depD, headerD, payloadD, geometryD, descriptorsD]
                                  )
                                # (pasByteStr # commitmentHashD)
                                # (pasByteStr # witnessesD)
                            )
                          $ self # more
            ]

{- | A @DaVerifierRedeemer@ entry, exactly @Constr 0 [header_hash,
da_commitment, proof]@: the continuation gets the header hash, the
commitment hash and the proof.

D1 exception (PORT-STATE, "Shape checks kept" and "Off-chain decoders are a
reason to keep a shape"). The watchers recover a block's full commitment from
this redeemer alone, in the block's CommitBlockHeader transaction, decoding
the entries, the first proof and a continuation with strict schemas
(@demo/midgard-sdk/src/availability-challenge-transactions.recover-da-availability-commitment-from-apply-tx.ts:107-127@);
a failed decode leaves the commitment unrecoverable. The entry and the proof
wrappers are not signed, so the committing operator alone could add a field
or change a constructor index: while that header is a candidate the watchers'
availability pass aborts (no open, settle, close or timeout for any header),
and the header itself can never be challenged, so a committee quorum
colluding with the operator could withhold its data unslashed.

The kinds of the three fields are fixed by the reads: both byte strings are
read on every accepting path, and the proof by its caller's 'pconstr'.
-}
pentry :: Term s PData -> (Term s PData -> Term s PData -> Term s PData -> Term s b) -> Term s b
pentry d k =
  pconstr d $ \tag fields ->
    pcaseInt
      tag
      [ pnonEmpty fields $ \headerD f1 ->
          pnonEmpty f1 $ \commitmentHashD f2 ->
            pnonEmpty f2 $ \proofD f3 ->
              pnoMore f3 $ k headerD commitmentHashD proofD
      ]

{- | @validate_bonded_da_pool_reference@: the reference input holds the pool
NFT, its datum is @Bonded@, and its lovelace above the floor is at least the
bond.

S2 (docs/cross-validator-facts.md): the pool NFT only ever sits at the pool
script with an inline datum that is exactly @Bonded@ or @Withdrawing{Int}@. So
the address is not checked, and constructor 0 is @Bonded@.
-}
ppoolBonded :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s PBool
ppoolBonded poolPolicy bond floorLovelace input =
  pinput input $ \_ output ->
    poutput output $ \_ value datum _ ->
      -- L3: the Ada entry is first; unpack the value map once.
      pnonEmpty (pasMap # value) $ \ada rest ->
        pguard (pquantity # pconstant "MIDGARD_DA_BOND_POOL" # (ptokens # poolPolicy # rest) #== 1) $
          pconstr (pinlineDatum datum) $ \tag _ ->
            pguard (tag #== 0) $
              -- max(0, lovelace - floor) >= bond
              plet bond $ \bond' ->
                pif (bond' #<= padaOf ada - floorLovelace) (pconstant True) (bond' #<= 0)

{- | @da_verifier.celestia.withdraw@.

Parameter: @celestia_authority@.
-}
daVerifierCelestia :: Term s (PData :--> PData :--> PUnit)
daVerifierCelestia = plam $ \authority ctx ->
  pscriptContext ctx $ \txFields redeemer purpose _ ->
    -- Only the withdraw purpose (index 2) is handled; every other one fails.
    pcaseInt
      purpose
      [ perror
      , perror
      , pnonEmpty (pasList # redeemer) $ \first rest ->
          pguard (psignedBy # (pasByteStr # authority) # (pasList # pat txSignatories txFields)) $
            pcelestiaProofs # first # rest
      ]

{- | Unit when every proof has a 28-byte header hash and a 40-byte commitment
whose first 8 bytes, read big-endian, are positive.

With the length fixed at 40, the height is positive exactly when some of the
first 8 bytes is not zero, which is exactly when the commitment sorts above
eight zero bytes followed by 32 bytes of 0xff. One comparison replaces the
slice and @byteStringToInteger@.
-}
pcelestiaProofs :: Term s (PData :--> PBuiltinList PData :--> PUnit)
pcelestiaProofs = phoistAcyclic $ pfix $ \self -> plam $ \proof rest ->
  pnonEmpty (pconstrFields proof) $ \headerD afterHeader ->
    plet (pasByteStr # pat 0 afterHeader) $ \commitment ->
      pguard (plengthBS # (pasByteStr # headerD) #== 28)
        $ pguard (plengthBS # commitment #== 40)
        $ pguard (pconstant zeroHeightCeiling #< commitment)
        $ pcaseList rest (pconstant ()) (\next more -> self # next # more)
  where
    zeroHeightCeiling = BS.replicate 8 0 <> BS.replicate 32 0xff
