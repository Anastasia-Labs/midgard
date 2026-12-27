{- | @protocol_params_updater.multisig@: initial security-council @m@-of-@n@
multisig rewarding validator for @midgard_protocol_params@.

Only the @withdraw@ purpose (purpose 2) is accepted; every other purpose
(including @Certifying@, preventing stake deregistration or delegation DoS)
fails.

Parameters, in blueprint order:

1. @protocol_params_policy_id@: 28-byte policy ID / script hash of
   @protocol_params.protocol_params@.
2. @min_fee_update_delay_ms@: minimum milliseconds between a transaction's
   inclusive upper bound and @pending_fee_update.activates_at@ when scheduling
   a fee change (@0@ enables immediate fee updates for dev/testing profiles).

Redeemer (@ProtocolParamsUpdaterRedeemer@):

* @UpdateParameters@ (@Constr 0 []@): authorized by @threshold@-of-@owners@
  from @updater_data = MultisigConfig { owners, threshold }@. Enforces NFT
  custody at @output.address == input.address@, Ada + NFT only, no reference
  script, full canonical 7-field @MidgardProtocolParams@ datum, valid
  @MultisigConfig@ when staying on this updater, and timelocked fee rules.
  Upgrading @updater_script_hash@ to a new 28-byte script hash (e.g., future
  on-chain governance) requires no co-withdrawal and permits arbitrary
  @updater_data@ for the target validator.
* @ActivatePendingFeeUpdate@ (@Constr 1 []@): permissionless crank once
  @activates_at <= lower_bound@. Promotes the scheduled @(min_fee_a, min_fee_b)@,
  clears @pending_fee_update@ to @None@, keeps every other datum field
  unchanged, and preserves the address, NFT-only assets, no reference script,
  and at least the input's lovelace.
* @FullUpgrade@ (@Constr 2 []@): authorized by the same multisig quorum;
  permits migrating the @"MIDGARD_PROTOCOL_PARAMS"@ NFT to a new spending
  validator without pinning the continuing output's address or datum.
-}
module Midgard.Validators.ProtocolParamsUpdater (protocolParamsMultisigUpdater) where

import Midgard.Lib.Context (
  padaOf,
  pinlineDatum,
  pisOnlyAsset,
  pnoReferenceScript,
  poutput,
  pscriptContext,
  txInputs,
  txOutputs,
  txSignatories,
  txValidRange,
 )
import Midgard.Lib.DaParams (pquorum)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcheck,
  pconstr,
  pconstrFields,
  pfieldsN,
  pguard,
  pisEmpty,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.Interval (plowerBound, pupperBound)
import Midgard.Lib.ProtocolParams (
  pcheckProtocolParamsDatum,
  pfindInputWithProtocolParamsNft,
  ponlyOutputWithProtocolParamsNft,
  protocolParamsName,
  psortedKeys28Len,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @protocol_params_updater.multisig.withdraw@.

Parameters, in blueprint order: @protocol_params_policy_id@,
@min_fee_update_delay_ms@.
-}
protocolParamsMultisigUpdater :: Term s (PData :--> PData :--> PData :--> PUnit)
protocolParamsMultisigUpdater = plam $ \paramsPolicyD delayD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , perror
      , -- L15/L17: rewarding purposeFields is [ScriptCredential(ownHash)].
        pwithdraw
          (pasByteStr # paramsPolicyD)
          (pasInt # delayD)
          (pasByteStr # pat 0 (pconstrFields (pat 0 purposeFields)))
          tx
          redeemer
      ]

pwithdraw ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PUnit
pwithdraw paramsPolicy delay ownHash tx redeemer =
  pats [txInputs, txOutputs, txValidRange, txSignatories] tx $ \case
    [inputsD, outputsD, rangeD, signatoriesD] ->
      poutput (pfindInputWithProtocolParamsNft # paramsPolicy # (pasList # inputsD)) $ \inAddress inValue inDatum _ ->
        pnonEmpty (pconstrFields (pinlineDatum inDatum)) $ \inUpdaterD afterUpdater ->
          pguard (pasByteStr # inUpdaterD #== ownHash) $
            pnonEmpty afterUpdater $ \inUpdaterData afterUpdaterData ->
              plet
                ( plam $ \checkOut ->
                    poutput (ponlyOutputWithProtocolParamsNft # paramsPolicy # (pasList # outputsD)) $ \outAddress outValue outDatum outRefScript ->
                      -- L3: the Ada entry is first.
                      pnonEmpty (pasMap # outValue) $ \outAda outAssets ->
                        pcheck
                          ( outAddress #== inAddress
                              #&& pnoReferenceScript outRefScript
                              #&& pisOnlyAsset # paramsPolicy # protocolParamsName # outAssets
                              #&& checkOut # outAda # pinlineDatum outDatum
                          )
                )
                $ \continuing ->
                  pconstr redeemer $ \arm _ ->
                    pcaseInt
                      arm
                      [ -- 0: UpdateParameters
                        pguard (pcheckMultisigQuorum # inUpdaterData # (pasList # signatoriesD)) $
                          pfieldsN 5 afterUpdaterData $ \case
                            [inFeeAD, inFeeBD, inPendingD, _, _] -> \_ ->
                              continuing
                                #$ plam
                                $ \_ outInline ->
                                  pcheckProtocolParamsDatum
                                    outInline
                                    ( \outUpdaterHash outUpdaterData outFeeA outFeeB outPendingD ->
                                        pif
                                          (outUpdaterHash #== ownHash)
                                          (pvalidMultisigConfig # outUpdaterData)
                                          (pconstant True)
                                          #&& pfeeTransitionValid
                                            # delay
                                            # rangeD
                                            # (pasInt # inFeeAD)
                                            # (pasInt # inFeeBD)
                                            # inPendingD
                                            # outFeeA
                                            # outFeeB
                                            # outPendingD
                                    )
                            _ -> const perror
                      , -- 1: ActivatePendingFeeUpdate (permissionless once matured)
                        pfieldsN 5 afterUpdaterData $ \case
                          [_, _, inPendingD, inTreasuryD, inAllowListD] -> \_ ->
                            pconstr inPendingD $ \optTag optFields ->
                              pcaseInt
                                optTag
                                [ pfieldsN 3 (pconstrFields (pat 0 optFields)) $ \case
                                    [paD, pbD, actD] -> \_ ->
                                      pguard (pasInt # actD #<= plowerBound rangeD) $
                                        continuing
                                          #$ plam
                                          $ \outAda outInline ->
                                            -- L3: the Ada entry is first.
                                            pnonEmpty (pasMap # inValue) $ \inAda _ ->
                                              padaOf inAda #<= padaOf outAda
                                                #&& pconstr
                                                  outInline
                                                  ( \outTag outFields ->
                                                      outTag #== 0
                                                        #&& pfieldsN
                                                          7
                                                          outFields
                                                          ( \case
                                                              [oUpdaterD, oUpdaterData, oFeeAD, oFeeBD, oPendingD, oTreasuryD, oAllowListD] -> \more ->
                                                                pisEmpty more
                                                                  #&& pasByteStr # oUpdaterD #== ownHash
                                                                  #&& oUpdaterData #== inUpdaterData
                                                                  #&& pasInt # oFeeAD #== pasInt # paD
                                                                  #&& pasInt # oFeeBD #== pasInt # pbD
                                                                  #&& pconstr oPendingD (\pTag pFs -> pTag #== 1 #&& pisEmpty pFs)
                                                                  #&& oTreasuryD #== inTreasuryD
                                                                  #&& oAllowListD #== inAllowListD
                                                              _ -> const (pconstant False)
                                                          )
                                                  )
                                    _ -> const perror
                                ]
                          _ -> const perror
                      , -- 2: FullUpgrade (multisig-authorized migration to a new spending validator)
                        pcheck (pcheckMultisigQuorum # inUpdaterData # (pasList # signatoriesD))
                      ]
    _ -> perror

{- | Destructures @MultisigConfig { owners, threshold }@ (constructor 0,
exact 2 fields) and passes @(owners, threshold)@ to @k@.
-}
pmultisigConfig :: Term s PData -> (Term s (PBuiltinList PData) -> Term s PInteger -> Term s PBool) -> Term s PBool
pmultisigConfig config k =
  pconstr config $ \tag fields ->
    tag #== 0
      #&& pnonEmpty
        fields
        ( \ownersD afterOwners ->
            pnonEmpty afterOwners $ \thresholdD more ->
              pisEmpty more #&& k (pasList # ownersD) (pasInt # thresholdD)
        )

{- | Validates @MultisigConfig { owners, threshold }@ written to @updater_data@:
non-empty strictly ascending unique 28-byte owner PKHs, and
@1 <= threshold <= len(owners)@ (empty @owners@ gives @len == 0@, failing
@1 <= threshold <= 0@).
-}
pvalidMultisigConfig :: Term s (PData :--> PBool)
pvalidMultisigConfig = phoistAcyclic $ plam $ \config ->
  pmultisigConfig config $ \owners threshold ->
    plet (psortedKeys28Len # owners) $ \ownerLen ->
      1 #<= threshold #&& threshold #<= ownerLen

{- | Checks that @signatories@ meets @threshold@-of-@owners@ from
@MultisigConfig { owners, threshold }@, requiring @threshold > 0@ fail-closed.
-}
pcheckMultisigQuorum :: Term s (PData :--> PBuiltinList PData :--> PBool)
pcheckMultisigQuorum = phoistAcyclic $ plam $ \updaterData signatories ->
  pmultisigConfig updaterData $ \owners threshold ->
    0 #< threshold #&& pquorum # owners # signatories # threshold

{- | Checks whether @(inFeeA, inFeeB, inPendingD) -> (outFeeA, outFeeB, outPendingD)@
obeys @min_fee_update_delay_ms@ under validity range @range@.
Precondition: @outPendingD@ has already passed 'pvalidPendingFee'.
-}
pfeeTransitionValid ::
  Term s (PInteger :--> PData :--> PInteger :--> PInteger :--> PData :--> PInteger :--> PInteger :--> PData :--> PBool)
pfeeTransitionValid = phoistAcyclic $ plam $ \delay range inFeeA inFeeB inPendingD outFeeA outFeeB outPendingD ->
  plet
    ( plam $ \allowKeep ->
        pconstr outPendingD $ \outTag outFields ->
          pcaseInt
            outTag
            [ pfieldsN 3 (pconstrFields (pat 0 outFields)) $ \case
                [outPaD, outPbD, outActD] -> \_ ->
                  plet (pasInt # outActD) $ \outAct ->
                    pif
                      ( allowKeep
                          #&& pconstr
                            inPendingD
                            ( \inTag inFields ->
                                inTag #== 0
                                  #&& pfieldsN
                                    3
                                    (pconstrFields (pat 0 inFields))
                                    ( \case
                                        [inPaD, inPbD, inActD] -> \_ ->
                                          pasInt # outPaD #== pasInt # inPaD
                                            #&& pasInt # outPbD #== pasInt # inPbD
                                            #&& outAct #== pasInt # inActD
                                        _ -> const (pconstant False)
                                    )
                            )
                      )
                      (pconstant True)
                      (pupperBound range + delay #<= outAct)
                _ -> const (pconstant False)
            , pconstant True
            ]
    )
    $ \checkOutPending ->
      pif
        (outFeeA #== inFeeA #&& outFeeB #== inFeeB)
        (checkOutPending # pconstant True)
        ( pif
            (delay #== 0)
            (checkOutPending # pconstant False)
            ( pconstr inPendingD $ \inTag inFields ->
                inTag #== 0
                  #&& pfieldsN
                    3
                    (pconstrFields (pat 0 inFields))
                    ( \case
                        [inPaD, inPbD, inActD] -> \_ ->
                          outFeeA #== pasInt # inPaD
                            #&& outFeeB #== pasInt # inPbD
                            #&& pasInt # inActD #<= plowerBound range
                            #&& checkOutPending # pconstant False
                        _ -> const (pconstant False)
                    )
            )
        )
