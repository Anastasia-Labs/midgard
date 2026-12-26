{- | Port of @onchain/aiken/validators/reserve.ak@: the reserve's spending
validator, which forwards to the observer, and the withdraw-zero observer,
which accounts for every reserve input and output of the transaction in one
pass.
-}
module Midgard.Validators.Reserve (reserveSpend, reserveObserver) where

import Data.ByteString qualified as BS
import Midgard.Lib.Context (
  padaOf,
  phasPolicy,
  pindex,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  prewardingRedeemer,
  pscriptContext,
  pscriptHashOf,
  pzeroWithdrawalOf,
 )
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pdropStatic,
  pguard,
  pisEmpty,
  pmapData,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
 )
import Plutarch.Builtin.Value (PBuiltinValue, pinsertCoin, plookupCoin, punValueData, punionValue, pvalueContains)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Value qualified as Value

{- | @reserve.spend@. Parameter: @reserve_observer@. A reserve UTxO carries no
datum and is spent only when the observer withdraws zero in the same
transaction; the observer accounts for every reserve input. Every other
purpose fails.
-}
reserveSpend :: Term s (PData :--> PData :--> PUnit)
reserveSpend = plam $ \observer ctx ->
  pscriptContext ctx $ \tx _ purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , -- Spending: [own reference, datum]. `datum == None`.
        pguard (pconstr (pat 1 purposeFields) (\tag _ -> tag #== 1)) $
          -- L8: one entry per credential, script credentials first, so the
          -- walk stops at the observer or at the first key credential.
          pcheck (pzeroWithdrawalOf # (pasByteStr # observer) # (pasMap # pat 6 tx))
      ]

{- | @reserve.withdraw@, one script for the @withdraw@ and @publish@ handlers.
Parameters, in blueprint order: @hub_oracle@, @withdrawal_retirement_observer@.
Minting, spending and every other purpose fail.
-}
reserveObserver :: Term s (PData :--> PData :--> PData :--> PUnit)
reserveObserver = plam $ \hubOracle retireObserver ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , perror
      , pobserve (pasByteStr # hubOracle) (pasByteStr # retireObserver) tx redeemer
      , -- Publish: [index, certificate]. Only a registration
        -- (`RegisterCredential`, constructor 0); deregistration stays forbidden.
        pcheck (pconstr (pat 1 purposeFields) (\tag _ -> tag #== 0))
      ]

-- | The observer's three arms.
pobserve :: Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s PData -> Term s PUnit
pobserve hubOracle retireObserver tx redeemer =
  pnonEmpty tx $ \inputsD afterInputs ->
    pnonEmpty afterInputs $ \refsD afterRefs ->
      pnonEmpty afterRefs $ \outputsD afterOutputs ->
        pnonEmpty (pdropStatic 1 afterOutputs) $ \mintD afterMint ->
          -- afterMint: certificates, withdrawals, validity range, signatories,
          -- redeemers, ...
          pconstr redeemer $ \arm fields ->
            pcaseInt
              arm
              [ -- DirectWithdrawal { hub_ref_input_index, authorized_deficit,
                --   reserve_output_indices }
                pnonEmpty fields $ \hubIndexD afterHubIndex ->
                  pnonEmpty afterHubIndex $ \deficit afterDeficit ->
                    plet (pasInt # hubIndexD) $ \hubIndex ->
                      -- Hub oracle fields 8 (withdrawal) and 20 (reserve_addr).
                      pnonEmpty (pdropStatic 8 (phubFields # hubOracle # (pasList # refsD) # hubIndex)) $ \withdrawalPolicy afterWithdrawal ->
                        -- Only the withdrawal list policy appears in the mint field.
                        pguard
                          ( pnonEmpty (pasMap # mintD) $ \entry more ->
                              pisEmpty more #&& punpair entry (\policy _ -> pasByteStr # policy #== pasByteStr # withdrawalPolicy)
                          )
                          $ pguard (pzeroWithdrawalOf # retireObserver # (pasMap # pat 1 afterMint))
                          $ pconstr (prewardingRedeemer # retireObserver # (pasMap # pat 4 afterMint))
                          $ \argsTag args ->
                            -- `retirement.Args { hub_reference_index, action }`
                            pguard (argsTag #== 0) $
                              pnonEmpty args $ \argsHubIndex afterArgsHubIndex ->
                                pguard (pasInt # argsHubIndex #== hubIndex) $
                                  pconstr (pat 0 afterArgsHubIndex) $ \actionTag action ->
                                    -- `SettleWithdrawals { confirmed_reference_index,
                                    --   segments, items, block_proofs }`
                                    pguard (actionTag #== 1) $
                                      ppayoutIndices
                                        # (pasList # pat 2 action)
                                        # pconstant []
                                        # 0
                                        # plam
                                          ( \payouts payoutCount ->
                                              pcollect
                                                # (pasList # inputsD)
                                                # (pasList # outputsD)
                                                # pat 11 afterWithdrawal
                                                # (pasList # pat 0 afterDeficit)
                                                # payouts
                                                # payoutCount
                                                # plam
                                                  ( \inCount inAda inTokens outCount outAda outTokens ->
                                                      pguard (outCount #<= inCount) $
                                                        plet
                                                          ( pdelay $
                                                              plet (punValueData # deficit) $ \defVal ->
                                                                plet
                                                                  ( pmatch inTokens $ \case
                                                                      PNothing -> pinsertCoin # pconstant "" # pconstant "" # inAda # pconstant Value.empty
                                                                      PJust inBv -> pinsertCoin # pconstant "" # pconstant "" # inAda # inBv
                                                                  )
                                                                  $ \inFull ->
                                                                    plet
                                                                      ( pmatch outTokens $ \case
                                                                          PJust outBv -> punionValue # (pinsertCoin # pconstant "" # pconstant "" # outAda # outBv) # defVal
                                                                          PNothing ->
                                                                            pif
                                                                              (outCount #== 0)
                                                                              defVal
                                                                              ( pinsertCoin
                                                                                  # pconstant ""
                                                                                  # pconstant ""
                                                                                  # (outAda + plookupCoin # pconstant "" # pconstant "" # defVal)
                                                                                  # defVal
                                                                              )
                                                                      )
                                                                      $ \rhs -> pvalueContains # rhs # inFull
                                                          )
                                                          $ \fullCheck ->
                                                            pcheck $
                                                              pmatch inTokens $ \case
                                                                PJust _ -> pforce fullCheck
                                                                PNothing ->
                                                                  pmatch outTokens $ \case
                                                                    PJust _ -> pforce fullCheck
                                                                    PNothing ->
                                                                      pcaseList (pasMap # deficit) (pforce fullCheck) $ \defPolEntry defRest ->
                                                                        pcaseList
                                                                          defRest
                                                                          ( punpair defPolEntry $ \defPol defToksD ->
                                                                              pif
                                                                                (pasByteStr # defPol #== pconstant "")
                                                                                ( pcaseList (pasMap # defToksD) (pforce fullCheck) $ \defTokEntry defTokRest ->
                                                                                    pcaseList
                                                                                      defTokRest
                                                                                      ( punpair defTokEntry $ \defTok defQtyD ->
                                                                                          plet (pasInt # defQtyD) $ \defAda ->
                                                                                            pguard (pasByteStr # defTok #== pconstant "" #&& defAda #/= 0) $
                                                                                              inAda #<= outAda + defAda
                                                                                      )
                                                                                      (\_ _ -> pforce fullCheck)
                                                                                )
                                                                                (pforce fullCheck)
                                                                          )
                                                                          (\_ _ -> pforce fullCheck)
                                                  )
                                          )
              , -- ConsolidateReserve { hub_ref_input_index, reserve_output_indices }
                pnonEmpty fields $ \hubIndexD afterHubIndex ->
                  pguard (pisEmpty (pasMap # mintD)) $
                    plet (pasList # inputsD) $ \inputs ->
                      plet (pasList # outputsD) $ \outputs ->
                        plet (pasList # pat 0 afterHubIndex) $ \indices ->
                          -- Hub oracle field 20: reserve_addr.
                          plet (pat 20 (phubFields # hubOracle # (pasList # refsD) # (pasInt # hubIndexD))) $ \reserveAddress ->
                            pcollect
                              # inputs
                              # outputs
                              # reserveAddress
                              # indices
                              # pconstant []
                              # 0
                              # plam
                                ( \inCount inAda inTokens outCount outAda outTokens ->
                                    pcheck
                                      ( pif
                                          (1 #<= outCount #&& outCount #< inCount)
                                          (pconstant True)
                                          ( pif
                                              (inCount #== 1 #&& outCount #== 2)
                                              (psplitShrinks # reserveAddress # inputs # outputs # indices)
                                              (pconstant False)
                                          )
                                          #&& inAda #<= outAda
                                          #&& ptokensCovered inTokens outTokens
                                      )
                                )
              , -- ClaimL2Fees { hub_ref_input_index, fee_account_input_index,
                --   fee_account_redeemer_index, authorized_fee_lovelace,
                --   reserve_output_indices }
                pnonEmpty fields $ \hubIndexD afterHubIndex ->
                  pnonEmpty afterHubIndex $ \feeInputIndex afterFeeInputIndex ->
                    pnonEmpty afterFeeInputIndex $ \feeRedeemerIndex afterFeeRedeemerIndex ->
                      pnonEmpty afterFeeRedeemerIndex $ \authorizedFee afterAuthorizedFee ->
                        pguard (pisEmpty (pasMap # mintD)) $
                          plet (pasList # inputsD) $ \inputs ->
                            -- Hub oracle fields 20 (reserve_addr) and 22 (fee_accounts).
                            pnonEmpty (pdropStatic 20 (phubFields # hubOracle # (pasList # refsD) # (pasInt # hubIndexD))) $ \reserveAddress afterReserve ->
                              -- `list.at` semantics: a negative index fails.
                              pinput (pindexFrom0 (pasInt # feeInputIndex) inputs) $ \feeRef feeOutput ->
                                pguard
                                  -- L3: the Ada entry is first; the search starts after it.
                                  ( pnonEmpty (pasMap # pat 1 (pconstrFields feeOutput)) $ \_ feeTokens ->
                                      phasPolicy # (pasByteStr # pat 1 afterReserve) # feeTokens
                                  )
                                  $ punpair (pindexFrom0 (pasInt # feeRedeemerIndex) (pasMap # pat 4 afterMint))
                                  $ \feePurpose feeRedeemer ->
                                    -- `Spend(fee outref)` compared by its parts; the
                                    -- ledger builds the purpose. The fee account's
                                    -- redeemer is `fee_accounts.ClaimFees` (index 2).
                                    pguard
                                      ( pconstr feePurpose (\tag purposeRef -> tag #== 1 #&& poutRefEq # pat 0 purposeRef # feeRef)
                                          #&& pconstr feeRedeemer (\tag _ -> tag #== 2)
                                      )
                                      $ pcollect
                                        # inputs
                                        # (pasList # outputsD)
                                        # reserveAddress
                                        # (pasList # pat 0 afterAuthorizedFee)
                                        # pconstant []
                                        # 0
                                        # plam
                                          ( \inCount inAda inTokens outCount outAda outTokens ->
                                              pguard (outCount #<= inCount) $
                                                pcheck
                                                  ( inAda #<= outAda + pasInt # authorizedFee
                                                      #&& ptokensCovered inTokens outTokens
                                                  )
                                          )
              ]

{- | The fields of the hub oracle datum in the reference input at the index
(@value_data.hub_oracle_fields@): the input sits at @Script(hub_oracle)@, its
value apart from Ada is the one hub oracle token, and its datum is inline with
constructor 0. A negative index fails, as @at_8x@ does.
-}
phubFields :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PData)
phubFields = phoistAcyclic $ plam $ \hubOracle refs index ->
  pinput (pindexFrom0 index refs) $ \_ hub ->
    poutput hub $ \address value datum _ ->
      pguard
        ( pscriptHashOf address #== hubOracle
            -- L3: the Ada entry is first; L4, L5: the rest compared by entries.
            #&& pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # hubOracle # pconstant "MIDGARD_HUB_ORACLE" # rest)
        )
        $ pconstr (pinlineDatum datum)
        $ \tag hubFields -> pguard (tag #== 0) hubFields

{- | @extract_withdrawal_funds_indices_data@: field 0 of every retirement
item, prepended to the list, with the count of items.
-}
ppayoutIndices ::
  Term s (PBuiltinList PData :--> PBuiltinList PInteger :--> PInteger :--> (PBuiltinList PInteger :--> PInteger :--> PUnit) :--> PUnit)
ppayoutIndices = phoistAcyclic $ pfix $ \self -> plam $ \items acc count k ->
  pcaseList items (k # acc # count) $ \item rest ->
    self # rest # (pconsBuiltin # (pasInt # pat 0 (pconstrFields item)) # acc) # (count + 1) # k

{- | @collect_reserve_io@. Walks every input once, summing the values of those
whose payment credential is the reserve address's (at least one) as a
'PBuiltinValue', and the outputs at the given indices, each of which must sit
at the reserve address with no datum and no reference script. The output
indices and the already marked indices must be distinct and below 320
(@write_bits@ on the 40-byte zero mask, then @count_set_bits@). Passes on the
input count and total value, then the output count and total value.
-}
pcollect ::
  Term
    s
    ( PBuiltinList PData
        :--> PBuiltinList PData
        :--> PData
        :--> PBuiltinList PData
        :--> PBuiltinList PInteger
        :--> PInteger
        :--> (PInteger :--> PInteger :--> PMaybe PBuiltinValue :--> PInteger :--> PInteger :--> PMaybe PBuiltinValue :--> PUnit)
        :--> PUnit
    )
pcollect = phoistAcyclic $ plam $ \inputs outputs reserveAddress indices marked markedCount k ->
  -- The hub datum is under the hub oracle token and is read by position: the
  -- address's credential, its hash and tag, then its staking part.
  pnonEmpty (pconstrFields reserveAddress) $ \credential afterCredential ->
    pconstr credential $ \credentialTag credentialFields ->
      plet (pasByteStr # pat 0 credentialFields) $ \hash ->
        let isReserveCredential = pisCredential hash credentialTag
            -- The output walk, entered only when there is an index.
            walkOutputs inCount inAda inTokens =
              pnonEmpty afterCredential $ \stake _ ->
                plet (pconstr stake (\tag _ -> tag #== 1)) $ \unstaked ->
                  ( pfix $ \self -> plam $ \remaining ints outCount outAda outTokens ->
                      pcaseList
                        remaining
                        ( pguard (pmaskOk ints (markedCount + outCount)) $
                            k # inCount # inAda # inTokens # outCount # outAda # outTokens
                        )
                        $ \indexD rest ->
                          plet (pasInt # indexD) $ \index ->
                            -- A negative index reads output 0 here; `pmaskOk`
                            -- refuses it, by the bounds when it is the one
                            -- marked index and by `write_bits` otherwise.
                            poutput (pindex # index # outputs) $ \address value datum referenceScript ->
                              pguard
                                ( pnonEmpty
                                    (pconstrFields address)
                                    ( \outCredential afterOutCredential ->
                                        isReserveCredential outCredential
                                          #&& pnonEmpty
                                            afterOutCredential
                                            ( \outStake _ ->
                                                -- A ledger staking part of
                                                -- constructor 1 is `None`.
                                                pif unstaked (pconstr outStake (\tag _ -> tag #== 1)) (outStake #== stake)
                                            )
                                    )
                                    -- `NoDatum` is constructor 0.
                                    #&& pconstr datum (\tag _ -> tag #== 0)
                                    #&& pnoReferenceScript referenceScript
                                )
                                $ pnonEmpty (pasMap # value)
                                $ \adaEntry tokens ->
                                  -- L3: the Ada entry is first.
                                  self
                                    # rest
                                    # (pconsBuiltin # index # ints)
                                    # (outCount + 1)
                                    # (outAda + padaOf adaEntry)
                                    # paddTokens outTokens tokens
                  )
                    # indices
                    # marked
                    # 0
                    # 0
                    # pcon PNothing
         in ( pfix $ \self -> plam $ \remaining inCount inAda inTokens ->
                pcaseList
                  remaining
                  ( pguard (1 #<= inCount) $
                      pcaseList
                        indices
                        ( pguard (pmaskOk marked markedCount) $
                            k # inCount # inAda # inTokens # 0 # 0 # pcon PNothing
                        )
                        (\_ _ -> walkOutputs inCount inAda inTokens)
                  )
                  $ \input rest ->
                    pnonEmpty (pconstrFields input) $ \_ afterRef ->
                      pnonEmpty (pconstrFields (pat 0 afterRef)) $ \address afterAddress ->
                        pif
                          (isReserveCredential (pat 0 (pconstrFields address)))
                          ( pnonEmpty afterAddress $ \value afterValue ->
                              -- `reserve.spend` checks the datum of every
                              -- reserve input; the reference script is
                              -- checked here.
                              pguard (pnoReferenceScript (pat 1 afterValue)) $
                                pnonEmpty (pasMap # value) $ \adaEntry tokens ->
                                  -- L3: the Ada entry is first, so the
                                  -- rest are the tokens.
                                  self # rest # (inCount + 1) # (inAda + padaOf adaEntry) # paddTokens inTokens tokens
                          )
                          (self # rest # inCount # inAda # inTokens)
            )
              # inputs
              # 0
              # 0
              # pcon PNothing

-- | Merge non-Ada policies into a 'PMaybe PBuiltinValue', doing zero BuiltinValue
-- work on ADA-only UTxOs (the common case).
paddTokens :: Term s (PMaybe PBuiltinValue) -> Term s (PBuiltinList (PBuiltinPair PData PData)) -> Term s (PMaybe PBuiltinValue)
paddTokens acc tokens =
  pcaseList tokens acc $ \_ _ ->
    plet (punValueData # (pmapData # tokens)) $ \bv ->
      pcon $ PJust $ pmatch acc $ \case
        PNothing -> bv
        PJust existing -> punionValue # existing # bv

ptokensCovered :: Term s (PMaybe PBuiltinValue) -> Term s (PMaybe PBuiltinValue) -> Term s PBool
ptokensCovered inTokens outTokens =
  pmatch inTokens $ \case
    PNothing -> pconstant True
    PJust inBv ->
      pmatch outTokens $ \case
        PNothing -> pconstant False
        PJust outBv -> pvalueContains # outBv # inBv

{- | The marked indices, @count@ of them, are distinct and each in [0, 320):
setting them in the 40-byte zero mask sets @count@ bits. @write_bits@ fails on
an index out of range, a negative one included. One index is only compared
with the bounds, which is cheaper than the two builtins.
-}
pmaskOk :: Term s (PBuiltinList PInteger) -> Term s PInteger -> Term s PBool
pmaskOk ints count =
  pcaseList ints (pconstant True) $ \only rest ->
    pcaseList
      rest
      (0 #<= only #&& only #< 320)
      (\_ _ -> pcountSetBits # (pwriteBits # pconstant (BS.replicate 40 0) # ints # pconstant True) #== count)

{- | The over-packed split of @ConsolidateReserve@: the one reserve input's
value serialises to more than 2,400 bytes and each of the two outputs' values
to fewer bytes than it.
-}
psplitShrinks :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList PData :--> PBool)
psplitShrinks = phoistAcyclic $ plam $ \reserveAddress inputs outputs indices ->
  pconstr (pat 0 (pconstrFields reserveAddress)) $ \credentialTag credentialFields ->
    plet (pasByteStr # pat 0 credentialFields) $ \hash ->
      plet
        ( plengthBS
            # ( pserialiseData
                  # ( pfix
                        ( \self -> plam $ \remaining ->
                            pnonEmpty remaining $ \input rest ->
                              poutput (pat 0 (pnonEmpty (pconstrFields input) (\_ afterRef -> afterRef))) $ \address value _ _ ->
                                pif (pisCredential hash credentialTag (pat 0 (pconstrFields address))) value (self # rest)
                        )
                        # inputs
                    )
              )
        )
        $ \inBytes ->
          pnonEmpty indices $ \first afterFirst ->
            pnonEmpty afterFirst $ \second _ ->
              let outBytes indexD = poutput (pindex # (pasInt # indexD) # outputs) $ \_ value _ _ -> plengthBS # (pserialiseData # value)
               in pconstant 2_400 #< inBytes
                    #&& outBytes first #< inBytes
                    #&& outBytes second #< inBytes

-- | Whether a ledger credential is the one with this hash and constructor index.
pisCredential :: Term s PByteString -> Term s PInteger -> Term s PData -> Term s PBool
pisCredential hash credentialTag credential =
  pconstr credential $ \tag fields ->
    -- Bytes first: they almost always differ.
    pasByteStr # pat 0 fields #== hash #&& tag #== credentialTag

-- Builtins without a wrapper -------------------------------------------------------

pwriteBits :: Term s (PByteString :--> PBuiltinList PInteger :--> PBool :--> PByteString)
pwriteBits = punsafeBuiltin PLC.WriteBits

pcountSetBits :: Term s (PByteString :--> PInteger)
pcountSetBits = punsafeBuiltin PLC.CountSetBits
