-- | Port of @onchain/aiken/validators/da-params-governor.ak@.
module Midgard.Validators.DaParamsGovernor (daParamsGovernor) where

import Midgard.Lib.Context (
  padaOf,
  pfindInput,
  pinlineDatum,
  pnoReferenceScript,
  poutput,
  pquantityIn,
  pscriptContext,
  pscriptHashOf,
  pspendsRef,
  ptokensPresent,
 )
import Midgard.Lib.DaParams (pquorum)
import Midgard.Lib.Data (pat, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pdropStatic, pguard, pisEmpty, pmapData, pnonEmpty, punpair, (#&&))
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @da_params_governor@: the governed DA params UTxO, one script for the
@mint@ and @spend@ handlers. Every other purpose fails. Both redeemers are
@Data@ and never read.

Parameters, in blueprint order: @init_ref@, @max_committee_size@,
@max_owner_count@.
-}
daParamsGovernor :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
daParamsGovernor = plam $ \initRef maxCommitteeSize maxOwnerCount ctx ->
  pscriptContext ctx $ \tx _ purpose purposeFields ->
    pcaseInt
      purpose
      [ mintParams initRef maxCommitteeSize maxOwnerCount tx (pasByteStr # pat 0 purposeFields)
      , spendParams maxCommitteeSize maxOwnerCount tx (pat 0 purposeFields)
      ]

paramsName :: Term s PByteString
paramsName = pconstant "MIDGARD_DA_PARAMS"

{- | Mints the one params NFT by spending @init_ref@, to the only output that
holds it, at @Script(own policy)@ with a valid datum.
-}
mintParams :: Term s PData -> Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PUnit
mintParams initRef maxCommitteeSize maxOwnerCount tx policy =
  pnonEmpty tx $ \inputs afterInputs ->
    pnonEmpty (pdropStatic 1 afterInputs) $ \outputs afterOutputs ->
      -- L15: the own policy is in the mint field.
      pnonEmpty (ptokensPresent # policy # (pasMap # pat 1 afterOutputs)) $ \token others ->
        punpair token $ \name quantity ->
          pguard (pisEmpty others #&& pasByteStr # name #== paramsName #&& pasInt # quantity #== 1) $
            pguard (pspendsRef # initRef # (pasList # inputs)) $
              poutput (ponlyOutputWithNft # policy # (pasList # outputs)) $ \address _ datum referenceScript ->
                pguard (pvalidParamsOutput # maxCommitteeSize # maxOwnerCount # datum # referenceScript) $
                  pcheck (pscriptHashOf address #== policy)

spendParams :: Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s PData -> Term s PUnit
spendParams maxCommitteeSize maxOwnerCount tx ownRef =
  pnonEmpty tx $ \inputs afterInputs ->
    pnonEmpty (pdropStatic 1 afterInputs) $ \outputs afterOutputs ->
      poutput (pfindInput # ownRef # (pasList # inputs)) $ \inputAddress inputValue inputDatum inputReferenceScript ->
        -- L14: the datum the handler receives is this inline datum, so
        -- Aiken's `expect Some(input_datum) = datum` holds once it is inline.
        -- Its fields are read by position, uncast, as Aiken reads them.
        plet (pconstrFields (pinlineDatum inputDatum)) $ \datumFields ->
          pguard (pnoReferenceScript inputReferenceScript) $
            plet (pscriptHashOf inputAddress) $ \policy ->
              pguard (pquantityIn # policy # paramsName # inputValue #== 1) $
                pguard
                  ( pnonEmpty (pdropStatic 3 datumFields) $ \owners afterOwners ->
                      pquorum # (pasList # owners) # (pasList # pat 5 afterOutputs) # (pasInt # pat 0 afterOwners)
                  )
                  $ poutput (ponlyOutputWithNft # policy # (pasList # outputs))
                  $ \address value datum referenceScript ->
                    pcheck
                      ( pvalidParamsOutput # maxCommitteeSize # maxOwnerCount # datum # referenceScript
                          -- `output.address == input.address`: both built by
                          -- the ledger, compared whole (PORT-STATE, cost
                          -- consequence 5).
                          #&& address #== inputAddress
                          #&& pvalueNotDrained # inputValue # value
                      )

{- | @only_output_with_nft@: the one output that holds the params NFT, once.
An output holding any other nonzero quantity of it, or a second output holding
it, fails; so does no such output.
-}
ponlyOutputWithNft :: Term s (PByteString :--> PBuiltinList PData :--> PData)
ponlyOutputWithNft = phoistAcyclic $ plam $ \policy outputs ->
  plet (plam $ \output -> poutput output $ \_ value _ _ -> pquantityIn # policy # paramsName # value) $ \quantityOf ->
    plet
      ( pfix $ \self -> plam $ \remaining ->
          pcaseList remaining (pconstant True) $ \output rest ->
            pif (quantityOf # output #== 0) (self # rest) (pconstant False)
      )
      $ \noneAfter ->
        ( pfix $ \self -> plam $ \remaining ->
            pnonEmpty remaining $ \output rest ->
              plet (quantityOf # output) $ \quantity ->
                pif
                  (quantity #== 0)
                  (self # rest)
                  (pguard (quantity #== 1 #&& noneAfter # rest) output)
        )
          # outputs

{- | @valid_params_output@ on an output's datum and reference script: an inline
datum, no reference script, and a datum that casts to @DaParamsDatum@ and
passes @valid_datum@.

Every field is read by @valid_datum@, and reading it checks its kind (each
owner's length is taken). The constructor index and the field count are not
read, and are kept: this is the one place the stored datum is checked, and
every reader of the params NFT takes its shape from here without checking it
again (S1, docs/cross-validator-facts.md). The Aiken readers and the
off-chain decoders cast it in full, so a params UTxO stored with another
index or an extra field would refuse every attestation and every owner-quorum
action of the pool until the owners replaced it.
-}
pvalidParamsOutput :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pvalidParamsOutput = phoistAcyclic $ plam $ \maxCommitteeSize maxOwnerCount datum referenceScript ->
  pguard (pnoReferenceScript referenceScript) $
    pconstr (pinlineDatum datum) $ \tag fields ->
      pguard (tag #== 0) $
        pnonEmpty fields $ \committeeData afterCommittee ->
          pnonEmpty afterCommittee $ \hashData afterHash ->
            pnonEmpty afterHash $ \daThresholdData afterDaThreshold ->
              pnonEmpty afterDaThreshold $ \ownersData afterOwners ->
                pnonEmpty afterOwners $ \updateThresholdData afterUpdateThreshold ->
                  pguard (pisEmpty afterUpdateThreshold) $
                    plet (pasByteStr # committeeData) $ \committee ->
                      plet (psortedPackedLen # committee # (pasInt # maxCommitteeSize)) $ \committeeLen ->
                        pguard (pasByteStr # hashData #== pblake2b_256 # committee) $
                          plet (pasInt # daThresholdData) $ \daThreshold ->
                            pguard (pfloorOf committeeLen #<= daThreshold #&& daThreshold #<= committeeLen) $
                              plet (psortedKeysLen # (pasList # ownersData) # (pasInt # maxOwnerCount)) $ \ownerLen ->
                                plet (pasInt # updateThresholdData) $ \updateThreshold ->
                                  pfloorOf ownerLen #<= updateThreshold #&& updateThreshold #<= ownerLen

-- | @governed_threshold_floor@: @(2 * set_len + 2) / 3@.
pfloorOf :: Term s PInteger -> Term s PInteger
pfloorOf len = pdiv # (2 * len + 2) # 3

{- | @sorted_unique_packed_len_at_most(keys, max, 32)@: the bytes are one or
more 32-byte keys, strictly ascending, and the count of keys. As in Aiken, the
count is held to @max@ only from the second key on, so a single key passes any
@max@.
-}
psortedPackedLen :: Term s (PByteString :--> PInteger :--> PInteger)
psortedPackedLen = phoistAcyclic $ plam $ \keys maxLen ->
  plet (plengthBS # keys) $ \keysLen ->
    pguard (32 #<= keysLen) $
      ( pfix $ \self -> plam $ \offset prev len ->
          pif
            (offset #== keysLen)
            len
            ( pguard (offset + 32 #<= keysLen) $
                plet (psliceBS # offset # 32 # keys) $ \key ->
                  plet (len + 1) $ \nextLen ->
                    pguard (prev #< key #&& nextLen #<= maxLen) $
                      self # (offset + 32) # key # nextLen
            )
      )
        # 32
        # (psliceBS # 0 # 32 # keys)
        # 1

{- | @sorted_unique_len_at_most(keys, max, 28)@: a nonempty list of 28-byte
key hashes, strictly ascending, and its length. As above, the length is held
to @max@ only from the second key on.
-}
psortedKeysLen :: Term s (PBuiltinList PData :--> PInteger :--> PInteger)
psortedKeysLen = phoistAcyclic $ plam $ \keys maxLen ->
  pnonEmpty keys $ \firstData rest ->
    plet (pasByteStr # firstData) $ \first ->
      pguard (plengthBS # first #== 28) $
        ( pfix $ \self -> plam $ \prev remaining len ->
            pcaseList remaining len $ \keyData more ->
              plet (pasByteStr # keyData) $ \key ->
                plet (len + 1) $ \nextLen ->
                  pguard (plengthBS # key #== 28 #&& prev #< key #&& nextLen #<= maxLen) $
                    self # key # more # nextLen
        )
          # first
          # rest
          # 1

{- | @value_not_drained@ through @assets.expect_match@: the output keeps at
least the input's lovelace and exactly its other assets. L3: both values start
with their Ada entry. L4 and L5: the rest of each is a canonical ledger map,
so @equalsData@ on the re-wrapped tail matches Aiken's entry-by-entry check.
-}
pvalueNotDrained :: Term s (PData :--> PData :--> PBool)
pvalueNotDrained = phoistAcyclic $ plam $ \inputValue outputValue ->
  pnonEmpty (pasMap # inputValue) $ \inputAda inputRest ->
    pnonEmpty (pasMap # outputValue) $ \outputAda outputRest ->
      padaOf inputAda #<= padaOf outputAda #&& pmapData # inputRest #== pmapData # outputRest
