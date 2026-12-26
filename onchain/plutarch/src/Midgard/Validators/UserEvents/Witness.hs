-- | Port of @onchain/aiken/validators/user-events/witness.ak@.
module Midgard.Validators.UserEvents.Witness (witnessPublish) where

import Midgard.Lib.Context (pcredentialEq, pquantity, pscriptContext, ptokens, txCerts, txMint)
import Midgard.Lib.Data (pat, pcaseInt, pcheck, pconstr, pdropList, pnonEmpty, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @user_events/witness.main@, the @publish@ handler: the staking script of
one user event, parameterised by the event's @nonce@. Any other purpose fails.

The redeemer's constructor selects the arm. @MintOrBurn@ ties the
registration (or deregistration) certificate to the mint (or burn) of one
token named by the nonce. The other two arms prove, by a registration
immediately followed by its deregistration, that a credential was not
registered.

Certificates are @TxCert@ data: constructor 0 registers a staking credential
and 1 deregisters it, each with the credential and an optional deposit.
-}
witnessPublish :: Term s (PData :--> PData :--> PUnit)
witnessPublish = plam $ \nonce ctx ->
  pscriptContext ctx $ \txFields redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , perror
      , perror
      , pconstr redeemer $ \arm armFields ->
          plet (pat 1 purposeFields) $ \certificate ->
            pcheck $
              pcaseInt
                arm
                [ pmintOrBurn nonce txFields armFields certificate
                , pregister txFields armFields certificate
                , punregister txFields armFields certificate
                ]
      ]

-- | The quantity of the nonce token under the target policy is +1 for a
-- registration and -1 for a deregistration; any other certificate fails.
pmintOrBurn ::
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
pmintOrBurn nonce txFields armFields certificate =
  pconstr certificate $ \certificateTag _ ->
    pquantity
      # (pasByteStr # nonce)
      # (ptokens # (pasByteStr # pat 0 armFields) # (pasMap # pat txMint txFields))
      #== pcaseInt certificateTag [1, -1]

{- | The certificate at the redeemer's index is the published one, and the next
one deregisters the same credential. The published certificate is compared as
a whole with @equalsData@: it covers the credential and the optional deposit
in one builtin, which is cheaper than comparing their parts.
-}
pregister :: Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PData -> Term s PBool
pregister txFields armFields certificate =
  pnonEmpty (pdropFrom # (pasInt # pat 0 armFields) # (pasList # pat txCerts txFields)) $ \registration afterRegistration ->
    pnonEmpty afterRegistration $ \deregistration _ ->
      pconstr registration $ \registrationTag registrationFields ->
        pconstr deregistration $ \deregistrationTag deregistrationFields ->
          registrationTag #== 0
            #&& deregistrationTag #== 1
            #&& pcredentialEq # pat 0 registrationFields # pat 0 deregistrationFields
            #&& certificate #== registration

{- | The current certificate deregisters a credential, and the certificate at
the redeemer's index registers the same one.
-}
punregister :: Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PData -> Term s PBool
punregister txFields armFields certificate =
  pconstr certificate $ \certificateTag certificateFields ->
    pnonEmpty (pdropFrom # (pasInt # pat 0 armFields) # (pasList # pat txCerts txFields)) $ \registration _ ->
      pconstr registration $ \registrationTag registrationFields ->
        certificateTag #== 1
          #&& registrationTag #== 0
          #&& pcredentialEq # pat 0 registrationFields # pat 0 certificateFields

{- | Drops a number of elements. Aiken's @list.drop@ drops nothing for a count
below one; @dropList@ does too, but its cost is linear in the count and
overflows for a count far below zero, so such a count is cut off first. A count
past the end leaves the empty list in both.
-}
pdropFrom :: Term s (PInteger :--> PBuiltinList a :--> PBuiltinList a)
pdropFrom = phoistAcyclic $ plam $ \count xs ->
  pif (count #<= 0) xs (pdropList # count # xs)
