{- | Reading the Plutus V3 script context as raw @Data@.

Nothing here checks the context's shape: the ledger builds it, so fields are
read by position. The facts relied on are cited by their id in
@docs/ledger-invariants.md@.
-}
module Midgard.Lib.Context (
  -- * The context
  pscriptContext,
  ptxInfoOf,
  purposeRewarding,

  -- * Transaction fields, by index
  txInputs,
  txReferenceInputs,
  txOutputs,
  txFee,
  txMint,
  txCerts,
  txWithdrawals,
  txValidRange,
  txSignatories,
  txRedeemers,

  -- * Inputs and outputs
  pinput,
  poutput,
  poutRefEq,
  pfindInput,
  pspendsRef,
  pscriptHashOf,
  pscriptUnstaked,
  psameCredential,
  pcredentialEq,
  pinlineDatum,
  pnoReferenceScript,
  pindex,
  pindexFrom0,

  -- * Values
  plovelace,
  padaOf,
  ptokens,
  ptokensPresent,
  pquantity,
  pquantityIn,
  pisSingleToken,
  pisOnlyAsset,

  -- * Redeemers, withdrawals, signatories
  pmintRedeemer,
  pfindSpendRedeemer,
  pmintPurpose,
  prewardingRedeemer,
  pwithdrawalOf,
  pzeroWithdrawalOf,
  phasPolicy,
  psignedBy,

  -- * Yield scripts
  prequireYield,
) where

import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pdropList, pguard, pisEmpty, pnonEmpty, punpair, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | The fields of the transaction, the redeemer, and the index and fields of
the script info: 0 minting @[policy]@, 1 spending @[output reference, optional
datum]@, 2 rewarding @[credential]@, 3 certifying @[index, certificate]@.
-}
pscriptContext ::
  Term s PData ->
  (Term s (PBuiltinList PData) -> Term s PData -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s b) ->
  Term s b
pscriptContext ctx k =
  pnonEmpty (pconstrFields ctx) $ \txInfo afterTxInfo ->
    pnonEmpty afterTxInfo $ \redeemer afterRedeemer ->
      pconstr (pat 0 afterRedeemer) $ \purpose purposeFields ->
        k (pconstrFields txInfo) redeemer purpose purposeFields

-- | The fields of the transaction alone.
ptxInfoOf :: Term s PData -> Term s (PBuiltinList PData)
ptxInfoOf ctx = pconstrFields (pat 0 (pconstrFields ctx))

purposeMinting, purposeRewarding :: Integer
purposeMinting = 0
purposeRewarding = 2

txInputs, txReferenceInputs, txOutputs, txFee, txMint, txCerts, txWithdrawals :: Integer
txInputs = 0
txReferenceInputs = 1
txOutputs = 2
txFee = 3
txMint = 4
txCerts = 5
txWithdrawals = 6

txValidRange, txSignatories, txRedeemers :: Integer
txValidRange = 7
txSignatories = 8
txRedeemers = 9

-- | An input's output reference and resolved output.
pinput :: Term s PData -> (Term s PData -> Term s PData -> Term s b) -> Term s b
pinput input k =
  pnonEmpty (pconstrFields input) $ \ref afterRef -> k ref (pat 0 afterRef)

-- | An output's address, value, datum and optional reference script.
poutput ::
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s b) ->
  Term s b
poutput output k =
  pnonEmpty (pconstrFields output) $ \address afterAddress ->
    pnonEmpty afterAddress $ \value afterValue ->
      pnonEmpty afterValue $ \datum afterDatum ->
        k address value datum (pat 0 afterDatum)

{- | Whether two output references are the same, by transaction id and index.
@equalsData@ on the pair costs about three times as much.
-}
poutRefEq :: Term s (PData :--> PData :--> PBool)
poutRefEq = phoistAcyclic $ plam $ \a b ->
  pnonEmpty (pconstrFields a) $ \aId afterAId ->
    pnonEmpty (pconstrFields b) $ \bId afterBId ->
      pasByteStr # aId #== pasByteStr # bId
        #&& pasInt # pat 0 afterAId #== pasInt # pat 0 afterBId

{- | The resolved output of the input with the given reference. The script
fails when no input has it.
-}
pfindInput :: Term s (PData :--> PBuiltinList PData :--> PData)
pfindInput = phoistAcyclic $ plam $ \ref ->
  pfix $ \self -> plam $ \inputs ->
    pnonEmpty inputs $ \input rest ->
      pinput input $ \inputRef resolved ->
        pif (poutRefEq # inputRef # ref) resolved (self # rest)

-- | Whether some input spends the given output reference.
pspendsRef :: Term s (PData :--> PBuiltinList PData :--> PBool)
pspendsRef = phoistAcyclic $ plam $ \ref inputs ->
  pnonEmpty (pconstrFields ref) $ \refId afterRefId ->
    plet (pasByteStr # refId) $ \wantedId ->
      plet (pasInt # pat 0 afterRefId) $ \wantedIndex ->
        ( pfix $ \self -> plam $ \remaining ->
            pcaseList remaining (pconstant False) $ \input rest ->
              pnonEmpty (pconstrFields (pat 0 (pconstrFields input))) $ \inputId afterInputId ->
                pif
                  (pasByteStr # inputId #== wantedId #&& pasInt # pat 0 afterInputId #== wantedIndex)
                  (pconstant True)
                  (self # rest)
        )
          # inputs

-- | Whether an address is @Script(hash)@ with no stake credential.
pscriptUnstaked :: Term s (PByteString :--> PData :--> PBool)
pscriptUnstaked = phoistAcyclic $ plam $ \hash address ->
  pnonEmpty (pconstrFields address) $ \credential afterCredential ->
    pconstr credential (\tag fields -> tag #== 1 #&& pasByteStr # pat 0 fields #== hash)
      #&& pconstr (pat 0 afterCredential) (\tag _ -> tag #== 1)

{- | The script hash an address pays to. An address of a key fails the script.
The staking part is not looked at.
-}
pscriptHashOf :: Term s PData -> Term s PByteString
pscriptHashOf address =
  pconstr (pat 0 (pconstrFields address)) $ \tag fields ->
    pcaseInt tag [perror, pasByteStr # pat 0 fields]

{- | @==@ on two one-level credentials, by kind and hash: each is built by the
ledger, or is a parameter or a hub-oracle field, whose encoding is trusted.
Cheaper than @equalsData@ (PORT-STATE, cost consequence 5).
-}
psameCredential :: Term s PData -> Term s PData -> Term s PBool
psameCredential a b =
  pconstr a $ \tagA fieldsA ->
    pconstr b $ \tagB fieldsB ->
      tagA #== tagB #&& pasByteStr # pat 0 fieldsA #== pasByteStr # pat 0 fieldsB

-- | 'psameCredential' as one shared function, for a script that uses it more than once.
pcredentialEq :: Term s (PData :--> PData :--> PBool)
pcredentialEq = phoistAcyclic $ plam psameCredential

-- | The data of an inline datum. No datum, or a datum hash, fails the script.
pinlineDatum :: Term s PData -> Term s PData
pinlineDatum datum =
  pconstr datum $ \tag fields -> pcaseInt tag [perror, perror, pat 0 fields]

-- | Whether an output's optional reference script is absent.
pnoReferenceScript :: Term s PData -> Term s PBool
pnoReferenceScript referenceScript =
  pconstr referenceScript $ \tag _ -> tag #== 1

{- | The element at an index computed on chain. An index past the end fails the
script. A negative index reads the first element (@dropList@ of a negative
count drops nothing, and is charged by the count's size, so a count far below
zero exhausts the budget). A caller that takes the index from a redeemer and
must refuse a negative one, as Aiken's @list.at@ does, uses 'pindexFrom0'.
-}
pindex :: Term s (PInteger :--> PBuiltinList a :--> a)
pindex = phoistAcyclic $ plam $ \index xs -> pnonEmpty (pdropList # index # xs) const

pindex0 :: Term s (PInteger :--> PBuiltinList a :--> a)
pindex0 = phoistAcyclic $ plam $ \index xs -> pguard (0 #<= index) (pnonEmpty (pdropList # index # xs) const)

-- | The element at an index, refusing a negative index as @list.at@ does.
pindexFrom0 :: Term s PInteger -> Term s (PBuiltinList a) -> Term s a
pindexFrom0 index xs = pindex0 # index # xs

{- | The lovelace of an input's, reference input's or output's value. L3: the
Ada entry is first in each of them, present even with no other asset.
-}
plovelace :: Term s PData -> Term s PInteger
plovelace value =
  pnonEmpty (pasMap # value) $ \ada _ ->
    punpair ada $ \_ coins ->
      pnonEmpty (pasMap # coins) $ \coin _ -> punpair coin $ \_ quantity -> pasInt # quantity

-- | The quantity of an Ada entry @("", [("", q)])@, the head of a value (L3).
padaOf :: Term s (PBuiltinPair PData PData) -> Term s PInteger
padaOf ada =
  punpair ada $ \_ coins ->
    pnonEmpty (pasMap # coins) $ \coin _ -> punpair coin $ \_ quantity -> pasInt # quantity

{- | The asset names and quantities under a policy in a value or mint map, or
the empty list when the policy is absent.
-}
ptokens ::
  Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList (PBuiltinPair PData PData))
ptokens = phoistAcyclic $ pfix $ \self -> plam $ \wanted policies ->
  pcaseList policies (pcon PNil) $ \entry rest ->
    punpair entry $ \policy tokens ->
      pif (pasByteStr # policy #== wanted) (pasMap # tokens) (self # wanted # rest)

{- | As 'ptokens', for a policy the caller knows is present; the script fails
when it is absent. L15: a minting script's own policy is in the mint field.
-}
ptokensPresent ::
  Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList (PBuiltinPair PData PData))
ptokensPresent = phoistAcyclic $ pfix $ \self -> plam $ \wanted policies ->
  pnonEmpty policies $ \entry rest ->
    punpair entry $ \policy tokens ->
      pif (pasByteStr # policy #== wanted) (pasMap # tokens) (self # wanted # rest)

-- | The quantity of an asset name among a policy's tokens, 0 when absent.
pquantity :: Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PInteger)
pquantity = phoistAcyclic $ pfix $ \self -> plam $ \wanted tokens ->
  pcaseList tokens 0 $ \entry rest ->
    punpair entry $ \name quantity ->
      pif (pasByteStr # name #== wanted) (pasInt # quantity) (self # wanted # rest)

{- | @assets.quantity_of@ of a non-Ada asset in an input's or output's value.
L3: the first entry is Ada, so the walk starts after it.
-}
pquantityIn :: Term s (PByteString :--> PByteString :--> PData :--> PInteger)
pquantityIn = phoistAcyclic $ plam $ \policy name value ->
  pnonEmpty (pasMap # value) $ \_ rest -> pquantity # name # (ptokens # policy # rest)

-- | Whether a policy's tokens are exactly one asset, with this name and quantity.
pisSingleToken :: Term s (PByteString :--> PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pisSingleToken = phoistAcyclic $ plam $ \name quantity tokens ->
  pcaseList tokens (pconstant False) $ \entry rest ->
    punpair entry $ \tokenName tokenQuantity ->
      pisEmpty rest #&& pasByteStr # tokenName #== name #&& pasInt # tokenQuantity #== quantity

{- | Whether the rest of a value after its Ada entry is exactly one token of
the given policy and name: @assets.without_lovelace(value) ==
assets.from_asset(policy, name, 1)@. L4 and L5: a ledger value has no empty
policy map and no repeated key, so comparing the entries is the same as
comparing the @Data@.
-}
pisOnlyAsset :: Term s (PByteString :--> PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pisOnlyAsset = phoistAcyclic $ plam $ \policy name rest ->
  pcaseList rest (pconstant False) $ \entry more ->
    pisEmpty more
      #&& punpair entry (\entryPolicy tokens -> pasByteStr # entryPolicy #== policy #&& pisSingleToken # name # 1 # (pasMap # tokens))

{- | The redeemer of the first purpose with the given constructor index whose
first field is the given bytes: a minting policy (index 0), or with
'predeemerOf' any purpose keyed by one bytestring. The script fails when there
is none. L10: a purpose appears at most once.
-}
predeemerOf :: Integer -> Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PData)
predeemerOf purpose = phoistAcyclic $ pfix $ \self -> plam $ \wanted redeemers ->
  pnonEmpty redeemers $ \entry rest ->
    punpair entry $ \key redeemer ->
      pconstr key $ \tag fields ->
        pif
          (tag #== pconstant purpose #&& pasByteStr # pat 0 fields #== wanted)
          redeemer
          (self # wanted # rest)

-- | The redeemer the given minting policy runs with.
pmintRedeemer :: Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PData)
pmintRedeemer = predeemerOf purposeMinting

{- | Look up the @Spend(ownRef)@ redeemer in @tx.redeemers@. L10: each
@ScriptPurpose@ appears at most once, so the first match is unique.
-}
pfindSpendRedeemer :: Term s (PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PData)
pfindSpendRedeemer = phoistAcyclic $ plam $ \ownRef ->
  pfix $ \self -> plam $ \redeemers ->
    pnonEmpty redeemers $ \entry rest ->
      punpair entry $ \purpose redeemer ->
        pconstr purpose $ \tag fields ->
          pif (tag #== 1 #&& poutRefEq # pat 0 fields # ownRef) redeemer (self # rest)

-- | A ledger-built purpose is @Mint(policy)@.
pmintPurpose :: Term s PByteString -> Term s PData -> Term s PBool
pmintPurpose policy purpose = pconstr purpose $ \tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== policy

{- | @get_unique_withdraw_redeemer@ (@value_data.lookup_withdraw_redeemer_data@):
the redeemer of the first @Withdraw(Script(hash))@ purpose. None fails. The
purpose is compared by its parts; the ledger builds it. L10: a purpose appears
at most once. L17: only a withdrawal from a Plutus script has a redeemer, so a
rewarding purpose's credential is always a script and its tag is not read.
-}
prewardingRedeemer :: Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PData)
prewardingRedeemer = phoistAcyclic $ pfix $ \self -> plam $ \wanted redeemers ->
  pnonEmpty redeemers $ \entry rest ->
    punpair entry $ \purpose redeemer ->
      pconstr purpose $ \tag fields ->
        pif
          (tag #== 2 #&& pasByteStr # pat 0 (pconstrFields (pat 0 fields)) #== wanted)
          redeemer
          (self # wanted # rest)

{- | Whether the withdrawals hold an entry for the given script hash. L8: script
credentials come before key credentials, so the walk stops at the first key.
-}
pwithdrawalOf :: Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pwithdrawalOf = phoistAcyclic $ pfix $ \self -> plam $ \wanted withdrawals ->
  pcaseList withdrawals (pconstant False) $ \entry rest ->
    punpair entry $ \credential _ ->
      pconstr credential $ \tag fields ->
        pcaseInt
          tag
          [ pconstant False
          , pif (pasByteStr # pat 0 fields #== wanted) (pconstant True) (self # wanted # rest)
          ]

{- | Whether the script credential's withdrawal is exactly zero; a transaction
that does not withdraw from it fails the script. L8: one entry per credential,
and script credentials come first, so the walk fails at the first key.
-}
pzeroWithdrawalOf :: Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
pzeroWithdrawalOf = phoistAcyclic $ pfix $ \self -> plam $ \wanted withdrawals ->
  pnonEmpty withdrawals $ \entry rest ->
    punpair entry $ \credential amount ->
      pconstr credential $ \tag fields ->
        pcaseInt
          tag
          [ perror
          , pif (pasByteStr # pat 0 fields #== wanted) (pasInt # amount #== 0) (self # wanted # rest)
          ]

{- | Whether a mint field, or a value after its Ada entry, holds any token of
the policy (@value_data.has_any_policy_token@).
-}
phasPolicy :: Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
phasPolicy = phoistAcyclic $ pfix $ \self -> plam $ \policy entries ->
  pcaseList entries (pconstant False) $ \entry rest ->
    punpair entry $ \entryPolicy _ ->
      pif (pasByteStr # entryPolicy #== policy) (pconstant True) (self # policy # rest)

-- | Whether a key hash is among the transaction's signatories.
psignedBy :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
psignedBy = phoistAcyclic $ pfix $ \self -> plam $ \wanted signatories ->
  pcaseList signatories (pconstant False) $ \signatory rest ->
    pif (pasByteStr # signatory #== wanted) (pconstant True) (self # wanted # rest)

{- | @require_operational_yield_v1@ (@require_authenticated_zero_yield@): the
reference input at the index (never a negative one) carries a reference
script and, under the auth policy, exactly one token, the arm's role, in
quantity one; and that script withdraws exactly zero. Takes the auth policy,
the role, the index and the transaction's fields.
-}
prequireYield :: Term s (PByteString :--> PByteString :--> PInteger :--> PBuiltinList PData :--> PUnit)
prequireYield = phoistAcyclic $ plam $ \authPolicy role index tx ->
  pats [1, 6] tx $ \case
    [refs, withdrawals] ->
      pinput (pindexFrom0 index (pasList # refs)) $ \_ yieldRef ->
        poutput yieldRef $ \_ value _ referenceScript ->
          -- `Some(script_hash)`; `None` (constructor 1) fails.
          pconstr referenceScript $ \scriptTag scriptFields ->
            pcaseInt
              scriptTag
              [ plet (pasByteStr # pat 0 scriptFields) $ \scriptHash ->
                  -- L3: the Ada entry is first. The auth policy is a script
                  -- hash, never Ada's empty policy.
                  pcheck
                    ( pnonEmpty (pasMap # value) (\_ rest -> pisSingleToken # role # 1 # (ptokens # authPolicy # rest))
                        #&& pzeroWithdrawalOf # scriptHash # (pasMap # withdrawals)
                        -- No `get_unique_withdraw_redeemer`: L17, a withdrawal
                        -- from a Plutus script has a redeemer
                        -- (docs/cross-validator-facts.md, "The yield's redeemer").
                    )
              ]
    _ -> perror
