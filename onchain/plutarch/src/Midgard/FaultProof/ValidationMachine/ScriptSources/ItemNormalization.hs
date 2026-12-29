{-# LANGUAGE OverloadedStrings #-}

{- | Script-sources item normalization helpers of
@onchain/aiken/lib/midgard/script-sources-item-normalization.ak@
(@midgard/script_sources_item_normalization@).

Provides the shared execution output builder/matcher, auxiliary item unpacking,
checked optional traversal CBOR encoder, raw data hasher, and deployment roster
@executor_index@ dispatch shared by the 21 stage-one redeemer executors and the
stage-one normalizers.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSources.ItemNormalization (
  pauxiliaryItemFields,
  pcheckedOptionalTraversalCbor,
  prawDataHash,
  pexecutionOutput,
  pexecutionOutputIsExact,
  pexecutorIndex,
) where

import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerNorm (
  executionAttestedDomain,
  pauxiliaryItemFields,
  pbaseProvenanceIdentityV1,
  version,
 )
import Midgard.Lib.CekData.Traverse qualified as Traverse
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, I))

-- | @script_sources_item_normalization.checked_optional_traversal_cbor@.
pcheckedOptionalTraversalCbor :: Term s (PData :--> PByteString)
pcheckedOptionalTraversalCbor = phoistAcyclic $ plam $ \ctrlD ->
  pconstr (pat 15 (pconstrFields ctrlD)) $ \optTag optFields ->
    pif
      (optTag #== 1)
      (pconstant "\xd8\x7a\x80")
      ( pnonEmpty optFields $ \innerD more ->
          pnoMore more $
            pconstant "\xd8\x79\x9f"
              <> (Traverse.pencodeControl # Traverse.pfromTraverseData innerD)
              <> pconstant "\xff"
      )

-- | @script_sources_item_normalization.raw_data_hash@.
prawDataHash :: Term s PData -> Term s PByteString
prawDataHash d = pblake2b_256 # (pserialiseData # d)

-- | @script_sources_item_normalization.execution_output@.
pexecutionOutput :: Term s (PData :--> PByteString :--> PData)
pexecutionOutput = phoistAcyclic $ plam $ \envD witnessHash ->
  pfieldsN 20 (pconstrFields envD) $ \case
    [ _verD
      , _domD
      , depIdD
      , _carD
      , _baseD
      , _carIdD
      , _expNextDataHD
      , actFamD
      , _auxHD
      , actHD
      , curPendHD
      , expNextHD
      , redCntD
      , redTotCntD
      , bindHD
      , travHD
      , outHD
      , execHD
      , setHD
      , _envCommD
      ] -> \_ ->
        let attestation =
              pconstrOf
                0
                [ pconstant (I version)
                , pconstant (B executionAttestedDomain)
                , depIdD
                , pB (pbaseProvenanceIdentityV1 # envD)
                , bindHD
                , travHD
                , outHD
                , execHD
                , setHD
                , actFamD
                , actHD
                , pB witnessHash
                , curPendHD
                , expNextHD
                , expNextHD
                , redCntD
                , redTotCntD
                ]
         in pconstrOf 0 [depIdD, actFamD, execHD, setHD, attestation]
    _ -> \_ -> perror

-- | @script_sources_item_normalization.execution_output_is_exact@.
pexecutionOutputIsExact ::
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PBool
pexecutionOutputIsExact outputD deploymentId family inputScriptHash outputScriptHash outputState =
  pfieldsN 5 (pconstrFields outputD) $ \case
    [oDepD, oFamD, oExecD, oSettleD, oAttD] -> \_ ->
      pasByteStr # oDepD #== deploymentId
        #&& pasInt # oFamD #== family
        #&& pasByteStr # oExecD #== inputScriptHash
        #&& pasByteStr # oSettleD #== outputScriptHash
        #&& oAttD #== outputState
    _ -> \_ -> perror

-- | The traversal stage of an item control carrying @Some(traversal)@.
ptraversalStage :: Term s (PData :--> PInteger)
ptraversalStage = phoistAcyclic $ plam $ \currentD ->
  pconstr currentD $ \cTag cFields ->
    pguard (cTag #== 0) $
      pconstr (pat 15 cFields) $ \oTag oFields ->
        pguard (oTag #== 0) $
          pnonEmpty oFields $ \innerD moreO ->
            pnoMore moreO $
              pconstr innerD $ \iTag iFields ->
                pguard (iTag #== 0) $
                  pasInt # pat 1 iFields

-- | @script_sources_item_normalization.executor_index@.
pexecutorIndex :: Term s (PData :--> PData :--> PInteger :--> PInteger)
pexecutorIndex = phoistAcyclic $ plam $ \currentD witnessD family ->
  pconstr witnessD $ \wTag wFields ->
    pguard (wTag #== 0) $
      pfieldsN 3 wFields $ \case
        [actionD, _, _] -> \moreW ->
          pnoMore moreW $
            pconstr actionD $ \actTag actFields ->
              plet
                ( pdelay $
                    pguard (actTag #== 2) $
                      pnonEmpty actFields $ \travActD moreA ->
                        pnoMore moreA $
                          pconstr travActD $ \tTag _ -> tTag
                )
                $ \traversalTag ->
                  pcaseInt
                    family
                    [ 0 -- fold map
                    , 1 -- finalize frame
                    , 2 -- open header
                    , 3 -- open tail
                    , plet (pforce traversalTag) $ \tTag ->
                        pguard (1 #<= tTag #&& tTag #<= 4) (tTag + 3)
                    , pevaluated (pforce traversalTag) $
                        plet (ptraversalStage # currentD) $ \st ->
                          pguard (st #== 1 #|| st #== 2) (st + 7)
                    , pevaluated (pforce traversalTag) 10
                    , pevaluated (pforce traversalTag) $
                        plet (ptraversalStage # currentD) $ \st ->
                          pguard (1 #<= st #&& st #<= 5) (st + 10)
                    , 16 -- finish data
                    , pcaseInt
                        actTag
                        [ 17
                        , 18
                        , plet (ptraversalStage # currentD) $ \st ->
                            pif (1 #<= st #&& st #<= 3) 20 19
                        ]
                    ]
        _ -> \_ -> perror
