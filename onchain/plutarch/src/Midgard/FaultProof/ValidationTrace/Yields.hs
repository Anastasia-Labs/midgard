{- | Validation-trace yield dispatchers and authenticators (K079-vt-core): ports

* @onchain/aiken/lib/midgard/validation-semantic-yield-v1.ak@ (100%);
* @onchain/aiken/lib/midgard/validation-script-sources-yield-v1.ak@ (100%);
* @onchain/aiken/lib/midgard/fraud-proofs/validation-trace/phase-a-native-item-yield-v1.ak@ (100%);
* @onchain/aiken/lib/midgard/validation-asset-fold.ak@ (100%).

Ledger invariants relied on:

* L3: the Ada entry is first in a value; the auth policy is a script hash.
* L8: script credentials precede key credentials in withdrawals.
* L10: a transaction's redeemers map carries at most one entry per @ScriptPurpose@.
* L17: a withdrawal from a Plutus script always has a withdraw redeemer
  (@docs/cross-validator-facts.md@, "The yield's redeemer"), so
  'prequireSemanticYieldV1' drops @get_unique_withdraw_redeemer@.
-}
module Midgard.FaultProof.ValidationTrace.Yields (
  -- * Role constants
  observerItemRole,
  observerBoundRole,
  phaseANativeRole,
  phaseAForeignRole,
  assetFoldRole,

  -- * Semantic yields (@validation_semantic_yield_v1@)
  prequireSemanticYieldV1,
  prequireSemanticYieldsV1,
  puniqueSemanticDispatchV1,
  pfindSpendRedeemer,

  -- * Script-sources yields (@validation_script_sources_yield_v1@)
  pmiddleRole,
  pmiddleStage,
  pmiddleDispatch,

  -- * Phase-A native item yield (@phase_a_native_item_yield_v1@)
  puniquePhaseADispatch,

  -- * Value-and-mint asset fold yield (@validation_asset_fold@)
  puniqueAssetFoldDispatch,

  -- * Role-list helpers
  pbytesListToData,
  pdescriptorRolesData,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Context (
  pfindSpendRedeemer,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisSingleToken,
  poutput,
  ptokens,
  pzeroWithdrawalOf,
  txInputs,
  txRedeemers,
  txReferenceInputs,
  txWithdrawals,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pevaluated,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Proof.Raw qualified as LopRaw
import Plutarch.Prelude hiding ((#&&), (#||))

-- Role-list helpers -----------------------------------------------------------

-- | Convert a @PBuiltinList PByteString@ to @PBuiltinList PData@ of @B@ items.
pbytesListToData :: Term s (PBuiltinList PByteString :--> PBuiltinList PData)
pbytesListToData = phoistAcyclic $
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pcon PNil) $ \bs rest ->
      pconsBuiltin # pforgetData (pdata bs) # (self # rest)

-- | Map @LopRaw.pdescriptorRole@ over @attach_roles : List<Int>@ into @List<Data>@ of @B@ role names.
pdescriptorRolesData :: Term s (PBuiltinList PData :--> PBuiltinList PData)
pdescriptorRolesData = phoistAcyclic $
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pcon PNil) $ \rD rest ->
      pconsBuiltin # pforgetData (pdata (LopRaw.pdescriptorRole # (pasInt # rD))) # (self # rest)

-- Role constants --------------------------------------------------------------

observerItemRole :: ByteString
observerItemRole = "V1VtSsS07ObserverItemYield"

observerBoundRole :: ByteString
observerBoundRole = "V1VtSsS07ObserverBoundYield"

phaseANativeRole :: ByteString
phaseANativeRole = "V1VtPhaseANativeItemNativeYield"

phaseAForeignRole :: ByteString
phaseAForeignRole = "V1VtPhaseANativeItemForeignYield"

assetFoldRole :: ByteString
assetFoldRole = "V1VtVamAssetFoldYield"

-- Shared helpers --------------------------------------------------------------

pmemberBytes :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pmemberBytes = phoistAcyclic $ plam $ \needle ->
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pconstant False) $ \x rest ->
      pasByteStr # x #== needle #|| self # rest

paddrInScripts :: Term s (PBuiltinList PData :--> PData :--> PBool)
paddrInScripts = phoistAcyclic $ plam $ \hashes addr ->
  pconstr (pat 0 (pconstrFields addr)) $ \cTag cFs ->
    cTag #== 1 #&& pmemberBytes # (pasByteStr # pat 0 cFs) # hashes

-- Semantic yields (@validation_semantic_yield_v1@) ----------------------------

prequireYieldIn ::
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString
prequireYieldIn refs withdrawals authPolicy role idx =
  pinput (pindexFrom0 idx refs) $ \_ resolved ->
    poutput resolved $ \_ value _ refScript ->
      pconstr refScript $ \sTag sFs ->
        pcaseInt
          sTag
          [ plet (pasByteStr # pat 0 sFs) $ \scriptHash ->
              -- L3: Ada entry is first; authPolicy is a script hash.
              -- L8 & L17: zero withdrawal authenticates the Plutus yield script;
              -- no `get_unique_withdraw_redeemer` walk needed.
              pguard
                ( pnonEmpty (pasMap # value) (\_ rest -> pisSingleToken # role # 1 # (ptokens # authPolicy # rest))
                    #&& pzeroWithdrawalOf # scriptHash # withdrawals
                )
                scriptHash
          ]

-- | @validation_semantic_yield_v1.require_semantic_yield_v1@.
prequireSemanticYieldV1 ::
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString
prequireSemanticYieldV1 txFields authPolicy role idx =
  pats [txReferenceInputs, txWithdrawals] txFields $ \case
    [refsD, wdrlD] -> prequireYieldIn (pasList # refsD) (pasMap # wdrlD) authPolicy role idx
    _ -> perror

{- | @validation_semantic_yield_v1.require_semantic_yields_v1@.
Extracts @reference_inputs@ and @withdrawals@ once outside the role loop.
Matches Aiken's exact behavior: fewer indices than roles fails; extra indices
return @False@ at the empty-roles base case.
-}
prequireSemanticYieldsV1 ::
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PBool
prequireSemanticYieldsV1 txFields authPolicy roles indices =
  pats [txReferenceInputs, txWithdrawals] txFields $ \case
    [refsD, wdrlD] ->
      plet (pasList # refsD) $ \refs ->
        plet (pasMap # wdrlD) $ \withdrawals ->
          plet authPolicy $ \policy ->
            ( pfix $ \self -> plam $ \rs is ->
                pcaseList rs (pisEmpty is) $ \roleD restRoles ->
                  pnonEmpty is $ \idxD restIndices ->
                    pevaluated
                      (prequireYieldIn refs withdrawals policy (pasByteStr # roleD) (pasInt # idxD))
                      (self # restRoles # restIndices)
            )
              # roles
              # indices
    _ -> perror

{- | @validation_semantic_yield_v1.unique_semantic_dispatch_v1@.
Finds the unique spent input at any script hash in @dispatcherHashes@, looks up
its @Spend(ownRef)@ redeemer (L10), unpacks @Some(state)@ from the inline datum
and @Continue(Constr 0 [_, _, transition, ..extra])@ from the redeemer, and
hands @(state, transition, extra)@ to @k@.
-}
puniqueSemanticDispatchV1 ::
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
puniqueSemanticDispatchV1 dispatcherHashes txFields k =
  pats [txInputs, txRedeemers] txFields $ \case
    [inputsD, redeemersD] ->
      plet dispatcherHashes $ \hashes ->
        let noneLeft = pfix $ \self -> plam $ \xs ->
              pcaseList xs (pconstant True) $ \inp rest ->
                pinput inp $ \_ resolved ->
                  pinvert (paddrInScripts # hashes # pat 0 (pconstrFields resolved)) #&& self # rest
            findOne = pfix $ \self -> plam $ \xs ->
              pnonEmpty xs $ \inp rest ->
                pinput inp $ \ref resolved ->
                  pnonEmpty (pconstrFields resolved) $ \addr afterAddr ->
                    pif
                      (paddrInScripts # hashes # addr)
                      ( pguard (noneLeft # rest) $
                          pconstr (pat 1 (pconstrFields (pinlineDatum (pat 1 afterAddr)))) $ \oTag oFs ->
                            pguard (oTag #== 0) $
                              pconstr (pfindSpendRedeemer # ref # (pasMap # redeemersD)) $ \rTag rFs ->
                                pguard (rTag #== 1) $
                                  pnonEmpty rFs $ \action moreR ->
                                    pnoMore moreR $
                                      pconstr action $ \aTag aFs ->
                                        pguard (aTag #== 0) $
                                          pfieldsN 3 aFs $ \case
                                            [_, _, transition] -> \extra -> k (pat 0 oFs) transition extra
                                            _ -> \_ -> error "pfieldsN 3 binds three fields"
                      )
                      (self # rest)
         in findOne # (pasList # inputsD)
    _ -> perror

-- Script-sources yields (@validation_script_sources_yield_v1@) ----------------

-- | @validation_script_sources_yield_v1.middle_role@.
pmiddleRole :: Term s (PInteger :--> PByteString)
pmiddleRole = phoistAcyclic $ plam $ \idx ->
  pcaseInt
    idx
    [ pconstant "V1VtSsStage2AdvanceYield"
    , pconstant "V1VtSsStage3ReplayYield"
    , pconstant "V1VtSsStage3FinishYield"
    , pconstant "V1VtSsStage4BeginYield"
    , pconstant "V1VtSsStage4FinishYield"
    , pconstant "V1VtSsStage6BeginPolicyYield"
    , pconstant "V1VtSsStage6FoldAssetYield"
    , pconstant "V1VtSsStage6FinishYield"
    ]

-- | @validation_script_sources_yield_v1.middle_stage@.
pmiddleStage :: Term s (PInteger :--> PInteger)
pmiddleStage = phoistAcyclic $ plam $ \idx ->
  pcaseInt idx [2, 3, 3, 4, 4, 6, 6, 6]

-- | @validation_script_sources_yield_v1.middle_dispatch@.
pmiddleDispatch ::
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pmiddleDispatch hashes txFields role auxiliaryTag k =
  puniqueSemanticDispatchV1 hashes txFields $ \prepared transition extra ->
    pfieldsN 3 extra $ \case
      [auxiliary, roleD, _] -> \more ->
        pnoMore more $
          pguard (pasInt # roleD #== role) $
            pconstr auxiliary $ \tag fields ->
              pguard (tag #== auxiliaryTag) $
                k (pat 1 (pconstrFields (pat 1 (pconstrFields prepared)))) transition fields
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- Phase-A native item yield (@phase_a_native_item_yield_v1@) ------------------

{- | @phase_a_native_item_yield_v1.unique_dispatch@.
Returns @(datum, redeemer, output_reference)@ for the unique spent input at
@Script(dispatcherHash)@.
-}
puniquePhaseADispatch ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
puniquePhaseADispatch dispatcherHash inputs redeemers k =
  plet dispatcherHash $ \dh ->
    let matches addr =
          pconstr (pat 0 (pconstrFields addr)) $ \cTag cFs ->
            cTag #== 1 #&& pasByteStr # pat 0 cFs #== dh
        noneLeft = pfix $ \self -> plam $ \xs ->
          pcaseList xs (pconstant True) $ \inp rest ->
            pinput inp $ \_ resolved ->
              pinvert (matches (pat 0 (pconstrFields resolved))) #&& self # rest
        findOne = pfix $ \self -> plam $ \xs ->
          pnonEmpty xs $ \inp rest ->
            pinput inp $ \ref resolved ->
              pnonEmpty (pconstrFields resolved) $ \addr afterAddr ->
                pif
                  (matches addr)
                  ( pguard (noneLeft # rest) $
                      plet (pinlineDatum (pat 1 afterAddr)) $ \datumData ->
                        plet (pfindSpendRedeemer # ref # redeemers) $ \redeemerData ->
                          k datumData redeemerData ref
                  )
                  (self # rest)
     in findOne # inputs

-- Value-and-mint asset fold yield (@validation_asset_fold@) -------------------

{- | @validation_asset_fold.unique_asset_fold_dispatch@.
Finds the unique spent input at one of @replayHash@, @outputHash@, or @mintHash@,
reads its @Continue(Constr 0 [claim, ..])@ spend redeemer (L10), and hands
@(matchedHash, claim)@ to @k@.
-}
puniqueAssetFoldDispatch ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PByteString -> Term s PData -> Term s r) ->
  Term s r
puniqueAssetFoldDispatch replayHash outputHash mintHash inputs redeemers k =
  plet replayHash $ \rh ->
    plet outputHash $ \oh ->
      plet mintHash $ \mh ->
        let isMatch h = h #== rh #|| h #== oh #|| h #== mh
            addrMatches addr =
              pconstr (pat 0 (pconstrFields addr)) $ \cTag cFs ->
                cTag #== 1 #&& isMatch (pasByteStr # pat 0 cFs)
            noneLeft = pfix $ \self -> plam $ \xs ->
              pcaseList xs (pconstant True) $ \inp rest ->
                pinput inp $ \_ resolved ->
                  pinvert (addrMatches (pat 0 (pconstrFields resolved))) #&& self # rest
            findOne = pfix $ \self -> plam $ \xs ->
              pnonEmpty xs $ \inp rest ->
                pinput inp $ \ref resolved ->
                  pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields resolved)))) $ \cTag cFs ->
                    pif
                      (cTag #== 1)
                      ( plet (pasByteStr # pat 0 cFs) $ \h ->
                          pif
                            (isMatch h)
                            ( pguard (noneLeft # rest) $
                                pconstr (pfindSpendRedeemer # ref # redeemers) $ \rTag rFs ->
                                  pguard (rTag #== 1) $
                                    pnonEmpty rFs $ \action moreR ->
                                      pnoMore moreR $
                                        pconstr action $ \aTag aFs ->
                                          pguard (aTag #== 0) $
                                            pnonEmpty aFs $ \claim _ -> k h claim
                            )
                            (self # rest)
                      )
                      (self # rest)
         in findOne # inputs
