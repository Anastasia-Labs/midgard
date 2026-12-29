{- | @protocol_params@: the upgradable @midgard_protocol_params@ singleton UTxO,
one multivalidator for the @mint@ and @spend@ handlers. Every other purpose
fails. Both redeemers are @Data@ and never read.

* @mint@: one-shot mint of strictly one @"MIDGARD_PROTOCOL_PARAMS"@ NFT by
  spending @init_ref@, sent to the unique output holding it at
  @Script(own policy)@ with Ada and the NFT only, no reference script, and a
  valid inline @MidgardProtocolParams@ datum. There is no burn arm.
* @spend@: pure withdraw-zero delegation. Verifies that the spent input holds
  the @"MIDGARD_PROTOCOL_PARAMS"@ NFT in quantity 1 and has an inline datum,
  reads @updater_script_hash@ from field 0, and requires a withdrawal of
  @Script(updater_script_hash)@ in @tx.withdrawals@. All authorization,
  continuing custody, datum validation, timelocks, updater upgrades, and
  optional @FullUpgrade@ migrations live in the active rewarding validator.

Using 'pwithdrawalOf' (presence in @tx.withdrawals@) rather than requiring a
zero amount ensures standard withdraw-zero operation when rewards are zero
while preventing permanent bricking if any staking or treasury reward ever
accrues on the rewarding script's credential.

Parameter, in blueprint order: @init_ref@ (@OutputReference@).
-}
module Midgard.Validators.ProtocolParams (protocolParams) where

import Midgard.Lib.Context (
  pfindInput,
  pinlineDatum,
  pisOnlyAsset,
  pnoReferenceScript,
  poutput,
  pquantityIn,
  pscriptContext,
  pscriptHashOf,
  pspendsRef,
  ptokensPresent,
  pwithdrawalOf,
  txInputs,
  txMint,
  txOutputs,
  txWithdrawals,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcheck,
  pconstrFields,
  pguard,
  pisEmpty,
  pnonEmpty,
  punpair,
  (#&&),
 )
import Midgard.Lib.ProtocolParams (
  pcheckProtocolParamsDatum,
  ponlyOutputWithProtocolParamsNft,
  protocolParamsName,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @protocol_params.protocol_params@ multivalidator (@mint@ and @spend@).

Parameter: @init_ref@ (@OutputReference@).
-}
protocolParams :: Term s (PData :--> PData :--> PUnit)
protocolParams = plam $ \initRef ctx ->
  pscriptContext ctx $ \tx _ purpose purposeFields ->
    pcaseInt
      purpose
      [ mintParams initRef tx (pasByteStr # pat 0 purposeFields)
      , spendParams tx (pat 0 purposeFields)
      ]

{- | Mints the singleton @"MIDGARD_PROTOCOL_PARAMS"@ NFT by spending @init_ref@
to the sole output holding it at @Script(own policy)@ with Ada + the NFT only,
no reference script, and a valid inline @MidgardProtocolParams@ datum.
-}
mintParams :: Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PUnit
mintParams initRef tx policy =
  pats [txInputs, txOutputs, txMint] tx $ \case
    [inputsD, outputsD, mintD] ->
      -- L15: the own policy is in the mint field.
      pnonEmpty (ptokensPresent # policy # (pasMap # mintD)) $ \token others ->
        punpair token $ \name quantity ->
          pguard (pisEmpty others #&& pasByteStr # name #== protocolParamsName #&& pasInt # quantity #== 1) $
            pguard (pspendsRef # initRef # (pasList # inputsD)) $
              poutput (ponlyOutputWithProtocolParamsNft # policy # (pasList # outputsD)) $ \address value datum referenceScript ->
                pcheck
                  ( pscriptHashOf address #== policy
                      #&& pnoReferenceScript referenceScript
                      -- L3: the Ada entry is first.
                      #&& pnonEmpty (pasMap # value) (\_ assets -> pisOnlyAsset # policy # protocolParamsName # assets)
                      #&& pcheckProtocolParamsDatum (pinlineDatum datum) (\_ _ _ _ _ -> pconstant True)
                  )
    _ -> perror

{- | Pure withdraw-zero yield: requires the spent input to hold the singleton
@"MIDGARD_PROTOCOL_PARAMS"@ NFT under its own script hash (L15: the spending
script's hash is the spent input's payment credential) and requires
@Script(updater_script_hash)@ (field 0 of the inline datum) in
@tx.withdrawals@ (L8, L17).
-}
spendParams :: Term s (PBuiltinList PData) -> Term s PData -> Term s PUnit
spendParams tx ownRef =
  pats [txInputs, txWithdrawals] tx $ \case
    [inputsD, withdrawalsD] ->
      poutput (pfindInput # ownRef # (pasList # inputsD)) $ \inputAddress inputValue inputDatum _ ->
        pguard (pquantityIn # pscriptHashOf inputAddress # protocolParamsName # inputValue #== 1) $
          pcheck
            ( pwithdrawalOf
                # (pasByteStr # pat 0 (pconstrFields (pinlineDatum inputDatum)))
                # (pasMap # withdrawalsD)
            )
    _ -> perror
