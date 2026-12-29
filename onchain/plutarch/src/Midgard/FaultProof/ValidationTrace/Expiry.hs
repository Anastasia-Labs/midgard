{- | Validation-trace thread expiry (K079-vt-core): ports
@onchain/aiken/lib/midgard/validation-thread-expiry-v1.ak@ (100% —
'pthreadHeaderOf', 'pholderReleasesToExpiry', 'pexpires', and the
withdraw-zero validator builder 'threadExpiryValidator').

Ledger invariants relied on:

* L3: the Ada entry is first in an input/output value.
* L5: no empty policy maps appear in a ledger value, so policy presence is
  equivalent to @!dict.is_empty(assets.tokens(value, policy))@.
* L8: script credentials precede key credentials in withdrawals.
-}
module Midgard.FaultProof.ValidationTrace.Expiry (
  pthreadHeaderOf,
  pholderReleasesToExpiry,
  pholderReleasesToExpiryFromDatum,
  pholderReleasesToExpiryUnpacked,
  pexpires,
  threadExpiryValidator,
) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  padaOf,
  pfindInput,
  phasPolicy,
  pinlineDatum,
  pinput,
  plovelace,
  poutRefEq,
  poutput,
  pquantity,
  pscriptContext,
  ptokens,
  pwithdrawalOf,
  txFee,
  txInputs,
  txMint,
  txOutputs,
  txValidRange,
  txWithdrawals,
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
  pfieldsN,
  pguard,
  pguardNot,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
 )
import Midgard.Lib.Interval (plowerBound)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

{- | Extract the @ThreadExpiryHeaderV1@ (field 2) from a 3-field
validation-trace @StepDatum@:
@Constr 0 [B fraud_prover, Option<a> data, Constr 0 [I started_at, B defender_vkh, B thread_expiry_v1]]@.
-}
pthreadHeaderOf :: Term s (PData :--> PData)
pthreadHeaderOf = phoistAcyclic $ plam $ \datum ->
  pfieldsN 3 (pconstrFields datum) $ \case
    [_, _, header] -> \more -> pnoMore more header
    _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | Release an expired validation-trace thread held at any resolution, staging,
or CEK spend validator by reading @thread_expiry_v1@ (field 2) from the
3-field @StepDatum@'s @ThreadExpiryHeaderV1@ (field 2) and delegating to
'pholderReleasesToExpiry'.
-}
pholderReleasesToExpiryFromDatum ::
  Term s (PByteString :--> PData :--> PData :--> PBuiltinList PData :--> PBool)
pholderReleasesToExpiryFromDatum = phoistAcyclic $ plam $ \threadPolicy stepDatum ownOutRef txFields ->
  pfieldsN 3 (pconstrFields stepDatum) $ \case
    [_, _, header] -> \more ->
      pnoMore more $
        pholderReleasesToExpiry
          # threadPolicy
          # (pasByteStr # pat 2 (pconstrFields header))
          # ownOutRef
          # txFields
    _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | Fast expiry release check taking the already-unpacked @ThreadExpiryHeaderV1@
(field 2 of the 3-field @StepDatum@) directly from 'pwithVtSpendUnpacked'.
Uses 'pfindInput' (L4: @ownOutRef@ is always present in @tx.inputs@ on a
spending tx) to avoid re-unpacking @stepDatum@ or emitting a custom input walk.
-}
pholderReleasesToExpiryUnpacked ::
  Term s (PByteString :--> PData :--> PData :--> PBuiltinList PData :--> PBool)
pholderReleasesToExpiryUnpacked = phoistAcyclic $ plam $ \threadPolicy expiryHeaderD ownOutRef txFields ->
  pats [txInputs, txWithdrawals] txFields $ \case
    [inputsD, withdrawalsD] ->
      pwithdrawalOf # (pasByteStr # pat 2 (pconstrFields expiryHeaderD)) # (pasMap # withdrawalsD)
        #&& pnonEmpty (pasMap # pat 1 (pconstrFields (pfindInput # ownOutRef # (pasList # inputsD)))) (\_ assets -> phasPolicy # threadPolicy # assets)
    _ -> perror

{- | @validation_thread_expiry_v1.holder_releases_to_expiry@.
Returns @False@ (rather than failing) if @ownOutRef@ is absent from @tx.inputs@
or holds no token of @threadPolicy@, matching Aiken's @find_input@ clause.
-}
pholderReleasesToExpiry ::
  Term s (PByteString :--> PByteString :--> PData :--> PBuiltinList PData :--> PBool)
pholderReleasesToExpiry = phoistAcyclic $ plam $ \threadPolicy expiryScriptHash ownOutRef txFields ->
  pats [txInputs, txWithdrawals] txFields $ \case
    [inputsD, withdrawalsD] ->
      pwithdrawalOf # expiryScriptHash # (pasMap # withdrawalsD)
        #&& ( pfix $ \self -> plam $ \xs ->
                pcaseList xs (pconstant False) $ \inp rest ->
                  pinput inp $ \ref resolved ->
                    pif
                      (poutRefEq # ref # ownOutRef)
                      -- L3 & L5: Ada is first; non-empty policy map iff policy present.
                      (pnonEmpty (pasMap # pat 1 (pconstrFields resolved)) (\_ assets -> phasPolicy # threadPolicy # assets))
                      (self # rest)
            )
          # (pasList # inputsD)
    _ -> perror

{- | @validation_thread_expiry_v1.expires@.
Walks @tx.inputs@ once, rejecting any input at @Script(threadPolicy)@ (even
after finding the thread input) and requiring exactly one input carrying a token
under @threadPolicy@ (specifically one token in quantity 1), then checks the
validity lower bound, thread-token burn, and defender refund output (comparing
whole inline datum and address @Data@ so unrelated outputs with arbitrary inline
datums are safely skipped).
-}
pexpires ::
  Env ->
  Term s (PByteString :--> PInteger :--> PBuiltinList PData :--> PBool)
pexpires env = phoistAcyclic $ plam $ \threadPolicy caseDurationMs txFields ->
  pats [txInputs, txOutputs, txFee, txMint, txValidRange] txFields $ \case
    [inputsD, outputsD, feeD, mintD, validRangeD] ->
      plet (pasList # inputsD) $ \inputs ->
        let isCaseAddr addr =
              pconstr (pat 0 (pconstrFields addr)) $ \cTag cFs ->
                cTag #== 1 #&& pasByteStr # pat 0 cFs #== threadPolicy
            checkRest = pfix $ \self -> plam $ \xs ->
              pcaseList xs (pconstant True) $ \inp rest ->
                pinput inp $ \_ resolved ->
                  pnonEmpty (pconstrFields resolved) $ \addr afterAddr ->
                    pguardNot (isCaseAddr addr) $
                      pnonEmpty (pasMap # pat 0 afterAddr) $ \_ assets ->
                        pguardNot (phasPolicy # threadPolicy # assets) (self # rest)
            findThread = pfix $ \self -> plam $ \xs ->
              pnonEmpty xs $ \inp rest ->
                pinput inp $ \ref resolved ->
                  pnonEmpty (pconstrFields resolved) $ \addr afterAddr ->
                    pguardNot (isCaseAddr addr) $
                      pnonEmpty afterAddr $ \valD afterVal ->
                        pnonEmpty (pasMap # valD) $ \ada assets ->
                          plet (ptokens # threadPolicy # assets) $ \policyTokens ->
                            pcaseList
                              policyTokens
                              (self # rest)
                              ( \tokEntry moreToks ->
                                  pguard (checkRest # rest) $
                                    pnoMore moreToks $
                                      punpair tokEntry $ \nameD qtyD ->
                                        pguard (pasInt # qtyD #== 1) $
                                          plet (pasByteStr # nameD) $ \tokenName ->
                                            plet (pthreadHeaderOf # pinlineDatum (pat 0 afterVal)) $ \header ->
                                              pfieldsN 2 (pconstrFields header) $ \case
                                                [startedAtD, defenderVkhD] -> \_ ->
                                                  plet
                                                    ( pif
                                                        (pnonEmpty inputs (\_ rest -> pisEmpty rest))
                                                        ( plet (pasInt # feeD) $ \f ->
                                                            pif (f #<= pconstant env.maxDisputeMoveFeeLovelace) f (pconstant env.maxDisputeMoveFeeLovelace)
                                                        )
                                                        0
                                                    )
                                                    $ \feeAllowance ->
                                                      plet (padaOf ada - feeAllowance) $ \minRefund ->
                                                        plet (pconstrOf 0 [pconstrOf 0 [defenderVkhD], pconstant (Constr 1 [])]) $ \defenderAddr ->
                                                          plet (pconstrOf 2 [ref]) $ \expectedDatum ->
                                                            pasInt # startedAtD + caseDurationMs #< plowerBound validRangeD
                                                              #&& pquantity # tokenName # (ptokens # threadPolicy # (pasMap # mintD)) #== -1
                                                              #&& ( pfix $ \scanOut -> plam $ \outs ->
                                                                      pcaseList outs (pconstant False) $ \out moreOuts ->
                                                                        poutput out $ \oAddr oVal oDatum _ ->
                                                                          pif
                                                                            (oAddr #== defenderAddr #&& oDatum #== expectedDatum #&& minRefund #<= plovelace oVal)
                                                                            (pconstant True)
                                                                            (scanOut # moreOuts)
                                                                  )
                                                                # (pasList # outputsD)
                                                _ -> \_ -> error "pfieldsN 2 binds two fields"
                              )
         in findThread # inputs
    _ -> perror

{- | Validator builder for @fraud_proofs/validation_trace/thread_expiry_v1.main@.
Parameters in blueprint order: @computation_thread_token_policy_id@,
@case_duration_milliseconds@.
-}
threadExpiryValidator :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
threadExpiryValidator env = plam $ \threadPolicyData caseDurationData ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , pcheck $ pexpires env # (pasByteStr # threadPolicyData) # (pasInt # caseDurationData) # tx
      ]
