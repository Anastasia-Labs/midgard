{-# LANGUAGE OverloadedStrings #-}

{- | Script-sources stage-one redeemer item semantics of
@onchain/aiken/lib/midgard/script-sources-item-semantics.ak@
(@midgard/script_sources_item_semantics@): all 21 semantic executors (14
@TraversalExecution@ and 7 @OuterExecution@).

Each semantic predicate is exposed both in its unpacked 4-field form
(@*Fields@, taking @[current, next, action, source_bytes]@ directly so the 21
blueprint validators unpack @state@ only once alongside @state.output@) and in
its 1-argument @PData -> PBool@ form matching the Aiken signatures verbatim.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSources.ItemSemantics (
  -- * Head transitions (family 4)
  pheadScalarFields,
  pheadScalar,
  pheadSequenceFields,
  pheadSequence,
  pheadMapFields,
  pheadMap,
  pheadLargeConstructorFields,
  pheadLargeConstructor,

  -- * Scalar attach & advance (families 5, 7)
  pattachIntegerFields,
  pattachInteger,
  padvanceIntegerFields,
  padvanceInteger,
  pattachBytesFields,
  pattachBytes,
  padvanceBytesFields,
  padvanceBytes,

  -- * Large constructor, large fields & close (family 7)
  padvanceLargeConstructorFields,
  padvanceLargeConstructor,
  padvanceLargeFieldsFields,
  padvanceLargeFields,
  pcloseFields,
  pclose,

  -- * Frame fold & finalize (families 0, 1, 6)
  pfoldListFields,
  pfoldList,
  pfoldMapFields,
  pfoldMap,
  pfinalizeFrameFields,
  pfinalizeFrame,

  -- * Outer item transitions (families 2, 3, 8)
  popenHeaderFields,
  popenTailFields,
  pfinishDataFields,

  -- * Invalid item transitions (family 9)
  pinvalidHeaderFields,
  pinvalidTailFields,
  pinvalidDataFields,
  pinvalidScalarDataFields,
) where

import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem (
  modeData,
  modeDescriptor,
  pprevalidatedOpenHeader,
  pprevalidatedOpenTail,
  stageData,
  stageHeader,
  stageTail,
  stageTerminal,
 )
import Midgard.Lib.CekData.Bytes qualified as DB
import Midgard.Lib.CekData.Frame qualified as DF
import Midgard.Lib.CekData.Integer qualified as DI
import Midgard.Lib.CekData.Traverse qualified as Traverse
import Midgard.Lib.Data (
  pat,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Shared unpacking helpers ----------------------------------------------------

onState ::
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool) ->
  Term s PData ->
  Term s PBool
onState f stateD =
  pfieldsN 5 (pconstrFields stateD) $ \case
    [_, curD, nextD, actD, srcOptD] -> \_ -> f curD nextD actD srcOptD
    _ -> \_ -> perror

pexpectNone :: Term s PData -> Term s r -> Term s r
pexpectNone optD k =
  pconstr optD $ \tag fs -> pguard (tag #== 1 #&& pisEmpty fs) k

pexpectSomeBytes :: Term s PData -> (Term s PByteString -> Term s r) -> Term s r
pexpectSomeBytes optD k =
  pconstr optD $ \tag fs ->
    pguard (tag #== 0) $
      pnonEmpty fs $ \bsD more ->
        pnoMore more $ k (pasByteStr # bsD)

pexpectNullaryConstr :: Integer -> Term s PData -> Term s r -> Term s r
pexpectNullaryConstr expectedTag d k =
  pconstr d $ \tag fs -> pguard (tag #== pconstant expectedTag #&& pisEmpty fs) k

ptrapUnlessTraverseEq :: Term s (PMaybe Traverse.PTraverseControl) -> Term s PData -> Term s PBool
ptrapUnlessTraverseEq m nextD =
  pmatch m $ \case
    PNothing -> pconstant False
    PJust got -> Traverse.ptoTraverseData got #== nextD

-- | @at_head_window@: requires @stage_head@ or @stage_close@ and @Some(bytes)@.
patHeadWindow :: Term s PData -> Term s PData -> (Term s PByteString -> Term s r) -> Term s r
patHeadWindow curD srcOptD k =
  plet (pasInt # pat 1 (pconstrFields curD)) $ \st ->
    pguard (st #== pconstant Traverse.stageHead #|| st #== pconstant Traverse.stageClose) $
      pexpectSomeBytes srcOptD k

-- Head transitions (family 4) -------------------------------------------------

-- | @script_sources_item_semantics.head_scalar@ on unpacked fields.
pheadScalarFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pheadScalarFields curD nextD actD srcOptD =
  pexpectNullaryConstr 1 actD $
    patHeadWindow curD srcOptD $ \bs ->
      ptrapUnlessTraverseEq (Traverse.pprevalidatedHeadScalar # Traverse.pfromTraverseData curD # bs) nextD

-- | @script_sources_item_semantics.head_scalar@.
pheadScalar :: Term s (PData :--> PBool)
pheadScalar = phoistAcyclic $ plam $ onState pheadScalarFields

-- | @script_sources_item_semantics.head_sequence@ on unpacked fields.
pheadSequenceFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pheadSequenceFields curD nextD actD srcOptD =
  pexpectNullaryConstr 2 actD $
    patHeadWindow curD srcOptD $ \bs ->
      ptrapUnlessTraverseEq (Traverse.pprevalidatedHeadSequence # Traverse.pfromTraverseData curD # bs) nextD

-- | @script_sources_item_semantics.head_sequence@.
pheadSequence :: Term s (PData :--> PBool)
pheadSequence = phoistAcyclic $ plam $ onState pheadSequenceFields

-- | @script_sources_item_semantics.head_map@ on unpacked fields.
pheadMapFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pheadMapFields curD nextD actD srcOptD =
  pexpectNullaryConstr 3 actD $
    patHeadWindow curD srcOptD $ \bs ->
      ptrapUnlessTraverseEq (Traverse.pprevalidatedHeadMap # Traverse.pfromTraverseData curD # bs) nextD

-- | @script_sources_item_semantics.head_map@.
pheadMap :: Term s (PData :--> PBool)
pheadMap = phoistAcyclic $ plam $ onState pheadMapFields

-- | @script_sources_item_semantics.head_large_constructor@ on unpacked fields.
pheadLargeConstructorFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pheadLargeConstructorFields curD nextD actD srcOptD =
  pexpectNullaryConstr 4 actD $
    patHeadWindow curD srcOptD $ \bs ->
      ptrapUnlessTraverseEq (Traverse.pprevalidatedHeadLargeConstructor # Traverse.pfromTraverseData curD # bs) nextD

-- | @script_sources_item_semantics.head_large_constructor@.
pheadLargeConstructor :: Term s (PData :--> PBool)
pheadLargeConstructor = phoistAcyclic $ plam $ onState pheadLargeConstructorFields

-- Scalar attach & advance (families 5, 7) -------------------------------------

-- | @script_sources_item_semantics.attach_integer@ on unpacked fields.
pattachIntegerFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pattachIntegerFields curD nextD actD srcOptD =
  pguard (pasInt # pat 1 (pconstrFields curD) #== pconstant Traverse.stageInteger) $
    pconstr actD $ \aTag aFs ->
      pguard (aTag #== 5) $
        pnonEmpty aFs $ \parentD moreA ->
          pnoMore moreA $
            pexpectNone srcOptD $
              ptrapUnlessTraverseEq (Traverse.pprevalidatedAttachInteger # Traverse.pfromTraverseData curD # parentD) nextD

-- | @script_sources_item_semantics.attach_integer@.
pattachInteger :: Term s (PData :--> PBool)
pattachInteger = phoistAcyclic $ plam $ onState pattachIntegerFields

-- | @script_sources_item_semantics.advance_integer@ on unpacked fields.
padvanceIntegerFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
padvanceIntegerFields curD nextD actD srcOptD =
  plet (pconstrFields curD) $ \cFs ->
    pguard (pasInt # pat 1 cFs #== pconstant Traverse.stageInteger) $
      pexpectNullaryConstr 0 actD $
        pconstr (pat 6 cFs) $ \iOptTag iOptFs ->
          pguard (iOptTag #== 0) $
            pnonEmpty iOptFs $ \scalarD moreI ->
              pnoMore moreI $
                pguard (pasInt # pat 1 (pconstrFields scalarD) #/= pconstant DI.stageTerminal) $
                  ptrapUnlessTraverseEq (Traverse.pprevalidatedAdvanceInteger # pcon (Traverse.PTraverseControl cFs) # srcOptD) nextD

-- | @script_sources_item_semantics.advance_integer@.
padvanceInteger :: Term s (PData :--> PBool)
padvanceInteger = phoistAcyclic $ plam $ onState padvanceIntegerFields

-- | @script_sources_item_semantics.attach_bytes@ on unpacked fields.
pattachBytesFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pattachBytesFields curD nextD actD srcOptD =
  pguard (pasInt # pat 1 (pconstrFields curD) #== pconstant Traverse.stageBytes) $
    pconstr actD $ \aTag aFs ->
      pguard (aTag #== 5) $
        pnonEmpty aFs $ \parentD moreA ->
          pnoMore moreA $
            pexpectNone srcOptD $
              ptrapUnlessTraverseEq (Traverse.pprevalidatedAttachBytes # Traverse.pfromTraverseData curD # parentD) nextD

-- | @script_sources_item_semantics.attach_bytes@.
pattachBytes :: Term s (PData :--> PBool)
pattachBytes = phoistAcyclic $ plam $ onState pattachBytesFields

-- | @script_sources_item_semantics.advance_bytes@ on unpacked fields.
padvanceBytesFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
padvanceBytesFields curD nextD actD srcOptD =
  plet (pconstrFields curD) $ \cFs ->
    pguard (pasInt # pat 1 cFs #== pconstant Traverse.stageBytes) $
      pexpectNullaryConstr 0 actD $
        pconstr (pat 7 cFs) $ \bOptTag bOptFs ->
          pguard (bOptTag #== 0) $
            pnonEmpty bOptFs $ \scalarD moreB ->
              pnoMore moreB $
                pguard (pasInt # pat 1 (pconstrFields scalarD) #/= pconstant DB.stageTerminal) $
                  ptrapUnlessTraverseEq (Traverse.pprevalidatedAdvanceBytes # pcon (Traverse.PTraverseControl cFs) # srcOptD) nextD

-- | @script_sources_item_semantics.advance_bytes@.
padvanceBytes :: Term s (PData :--> PBool)
padvanceBytes = phoistAcyclic $ plam $ onState padvanceBytesFields

-- Large constructor, large fields & close (family 7) --------------------------

-- | @script_sources_item_semantics.advance_large_constructor@ on unpacked fields.
padvanceLargeConstructorFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
padvanceLargeConstructorFields curD nextD actD srcOptD =
  plet (pconstrFields curD) $ \cFs ->
    pguard (pasInt # pat 1 cFs #== pconstant Traverse.stageLargeConstructor) $
      pexpectNullaryConstr 0 actD $
        ptrapUnlessTraverseEq
          (Traverse.pprevalidatedAdvanceLargeConstructor # pcon (Traverse.PTraverseControl cFs) # srcOptD # pconstant (Constr 0 []))
          nextD

-- | @script_sources_item_semantics.advance_large_constructor@.
padvanceLargeConstructor :: Term s (PData :--> PBool)
padvanceLargeConstructor = phoistAcyclic $ plam $ onState padvanceLargeConstructorFields

-- | @script_sources_item_semantics.advance_large_fields@ on unpacked fields.
padvanceLargeFieldsFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
padvanceLargeFieldsFields curD nextD actD srcOptD =
  plet (pconstrFields curD) $ \cFs ->
    pguard (pasInt # pat 1 cFs #== pconstant Traverse.stageLargeFields) $
      pexpectNullaryConstr 0 actD $
        ptrapUnlessTraverseEq
          (Traverse.pprevalidatedAdvanceLargeFields # pcon (Traverse.PTraverseControl cFs) # srcOptD # pconstant (Constr 0 []))
          nextD

-- | @script_sources_item_semantics.advance_large_fields@.
padvanceLargeFields :: Term s (PData :--> PBool)
padvanceLargeFields = phoistAcyclic $ plam $ onState padvanceLargeFieldsFields

-- | @script_sources_item_semantics.close@ on unpacked fields.
pcloseFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pcloseFields curD nextD actD srcOptD =
  plet (pconstrFields curD) $ \cFs ->
    pguard (pasInt # pat 1 cFs #== pconstant Traverse.stageClose) $
      pexpectNullaryConstr 0 actD $
        ptrapUnlessTraverseEq
          (Traverse.pprevalidatedClose # pcon (Traverse.PTraverseControl cFs) # srcOptD # pconstant (Constr 0 []))
          nextD

-- | @script_sources_item_semantics.close@.
pclose :: Term s (PData :--> PBool)
pclose = phoistAcyclic $ plam $ onState pcloseFields

-- Frame fold & finalize (families 0, 1, 6) ------------------------------------

-- | @script_sources_item_semantics.fold_list@ on unpacked fields.
pfoldListFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pfoldListFields curD nextD actD srcOptD =
  pfieldsN 9 (pconstrFields curD) $ \case
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] -> \_ ->
      pguard (pasInt # stD #== pconstant Traverse.stageFold) $
        pconstr actD $ \aTag aFs ->
          pguard (aTag #== 6) $
            pfieldsN 4 aFs $ \case
              [frameD, childIdxD, childD, sibsD] -> \moreA ->
                pnoMore moreA $
                  pexpectNone srcOptD $
                    pmatch
                      ( Traverse.pprevalidatedFoldListNextFrameRoot
                          # (pasByteStr # fRootD)
                          # DF.pfromFrameData frameD
                          # (pasInt # childIdxD)
                          # childD
                          # (pasList # sibsD)
                      )
                      $ \case
                        PNothing -> perror
                        PJust root ->
                          nextD #== pconstrOf 0 [vD, stD, startD, lenD, offD, pB root, intD, bytesD, resD]
              _ -> \_ -> perror
    _ -> \_ -> perror

-- | @script_sources_item_semantics.fold_list@.
pfoldList :: Term s (PData :--> PBool)
pfoldList = phoistAcyclic $ plam $ onState pfoldListFields

-- | @script_sources_item_semantics.fold_map@ on unpacked fields.
pfoldMapFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pfoldMapFields curD nextD actD srcOptD =
  pfieldsN 9 (pconstrFields curD) $ \case
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] -> \_ ->
      pguard (pasInt # stD #== pconstant Traverse.stageFold) $
        pconstr actD $ \aTag aFs ->
          pguard (aTag #== 7) $
            pfieldsN 6 aFs $ \case
              [frameD, pairIdxD, keyD, valD, kSibsD, vSibsD] -> \moreA ->
                pnoMore moreA $
                  pexpectNone srcOptD $
                    pmatch
                      ( Traverse.pprevalidatedFoldMapNextFrameRoot
                          # (pasByteStr # fRootD)
                          # DF.pfromFrameData frameD
                          # (pasInt # pairIdxD)
                          # keyD
                          # valD
                          # (pasList # kSibsD)
                          # (pasList # vSibsD)
                      )
                      $ \case
                        PNothing -> perror
                        PJust root ->
                          nextD #== pconstrOf 0 [vD, stD, startD, lenD, offD, pB root, intD, bytesD, resD]
              _ -> \_ -> perror
    _ -> \_ -> perror

-- | @script_sources_item_semantics.fold_map@.
pfoldMap :: Term s (PData :--> PBool)
pfoldMap = phoistAcyclic $ plam $ onState pfoldMapFields

-- | @script_sources_item_semantics.finalize_frame@ on unpacked fields.
pfinalizeFrameFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pfinalizeFrameFields curD nextD actD srcOptD =
  pfieldsN 6 (pconstrFields curD) $ \case
    [vD, stD, startD, lenD, offD, fRootD] -> \_ ->
      pguard (pasInt # stD #== pconstant Traverse.stageFold) $
        pconstr actD $ \aTag aFs ->
          pguard (aTag #== 8) $
            pfieldsN 2 aFs $ \case
              [frameD, parentOptD] -> \moreA ->
                pnoMore moreA $
                  pexpectNone srcOptD $
                    pmatch
                      ( Traverse.pprevalidatedFinalizeFrameTransition
                          # (pasByteStr # fRootD)
                          # (pasInt # offD)
                          # (pasInt # lenD)
                          # DF.pfromFrameData frameD
                          # parentOptD
                      )
                      $ \case
                        PNothing -> perror
                        PJust transD ->
                          pfieldsN 3 (pconstrFields transD) $ \case
                            [nextStD, nextRootD, nextResD] -> \_ ->
                              nextD
                                #== pconstrOf
                                  0
                                  [ vD
                                  , nextStD
                                  , startD
                                  , lenD
                                  , offD
                                  , nextRootD
                                  , pconstant (Constr 1 [])
                                  , pconstant (Constr 1 [])
                                  , nextResD
                                  ]
                            _ -> \_ -> perror
              _ -> \_ -> perror
    _ -> \_ -> perror

-- | @script_sources_item_semantics.finalize_frame@.
pfinalizeFrame :: Term s (PData :--> PBool)
pfinalizeFrame = phoistAcyclic $ plam $ onState pfinalizeFrameFields

-- Outer item transitions (families 2, 3, 8) -----------------------------------

-- | @script_sources_item_semantics.open_header@ on unpacked fields.
popenHeaderFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
popenHeaderFields curD nextD actD srcOptD =
  pfieldsN 3 (pconstrFields curD) $ \case
    [_, modeD, stD] -> \_ ->
      plet (pasInt # modeD) $ \mode ->
        pguard (pasInt # stD #== pconstant stageHeader #&& (mode #== pconstant modeDescriptor #|| mode #== pconstant modeData)) $
          pexpectNullaryConstr 0 actD $
            pexpectSomeBytes srcOptD $ \bs ->
              pprevalidatedOpenHeader # curD # bs #== pconstrOf 0 [nextD]
    _ -> \_ -> perror

-- | @script_sources_item_semantics.open_tail@ on unpacked fields.
popenTailFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
popenTailFields curD nextD actD srcOptD =
  pfieldsN 3 (pconstrFields curD) $ \case
    [_, modeD, stD] -> \_ ->
      plet (pasInt # modeD) $ \mode ->
        pguard (pasInt # stD #== pconstant stageTail #&& (mode #== pconstant modeDescriptor #|| mode #== pconstant modeData)) $
          pexpectNullaryConstr 1 actD $
            pexpectSomeBytes srcOptD $ \bs ->
              pprevalidatedOpenTail # curD # bs #== pconstrOf 0 [nextD]
    _ -> \_ -> perror

-- | @script_sources_item_semantics.finish_data@ on unpacked fields.
pfinishDataFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pfinishDataFields curD nextD actD srcOptD =
  pfieldsN 16 (pconstrFields curD) $ \case
    [v, m, st, ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es, tr] -> \_ ->
      pguard (pasInt # st #== pconstant stageData #&& pasInt # m #== pconstant modeData) $
        pexpectNullaryConstr 3 actD $
          pexpectNone srcOptD $
            pconstr tr $ \tTag tFs ->
              pguard (tTag #== 0) $
                pnonEmpty tFs $ \travD moreT ->
                  pnoMore moreT $
                    pguard (pasInt # pat 1 (pconstrFields travD) #== pconstant Traverse.stageTerminal) $
                      nextD #== pconstrOf 0 [v, m, pconstant (I stageTerminal), ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es, tr]
    _ -> \_ -> perror

-- Invalid item transitions (family 9) -----------------------------------------

-- | @script_sources_item_semantics.invalid_header@ on unpacked fields.
pinvalidHeaderFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pinvalidHeaderFields curD nextD actD srcOptD =
  pfieldsN 3 (pconstrFields curD) $ \case
    [_, modeD, stD] -> \_ ->
      pguard (pasInt # modeD #== pconstant modeData #&& pasInt # stD #== pconstant stageHeader) $
        pexpectNullaryConstr 0 actD $
          pguard (nextD #== curD) $
            pexpectSomeBytes srcOptD $ \bs ->
              pprevalidatedOpenHeader # curD # bs #== pconstant (Constr 1 [])
    _ -> \_ -> perror

-- | @script_sources_item_semantics.invalid_tail@ on unpacked fields.
pinvalidTailFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pinvalidTailFields curD nextD actD srcOptD =
  pfieldsN 3 (pconstrFields curD) $ \case
    [_, modeD, stD] -> \_ ->
      pguard (pasInt # modeD #== pconstant modeData #&& pasInt # stD #== pconstant stageTail) $
        pexpectNullaryConstr 1 actD $
          pguard (nextD #== curD) $
            pexpectSomeBytes srcOptD $ \bs ->
              pprevalidatedOpenTail # curD # bs #== pconstant (Constr 1 [])
    _ -> \_ -> perror

-- | Shared @invalid_data_control@ helper for @invalid_data@ & @invalid_scalar_data@.
pinvalidDataControl ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (Term s Traverse.PTraverseControl -> Term s r) ->
  Term s r
pinvalidDataControl curD nextD actD k =
  pfieldsN 16 (pconstrFields curD) $ \case
    [_, m, st, _, _, _, _, _, _, _, _, _, _, _, _, tr] -> \_ ->
      pguard (pasInt # m #== pconstant modeData #&& pasInt # st #== pconstant stageData) $
        pconstr actD $ \aTag aFs ->
          pguard (aTag #== 2) $
            pnonEmpty aFs $ \travActD moreA ->
              pnoMore moreA $
                pexpectNullaryConstr 0 travActD $
                  pguard (nextD #== curD) $
                    pconstr tr $ \tTag tFs ->
                      pguard (tTag #== 0) $
                        pnonEmpty tFs $ \travD moreT ->
                          pnoMore moreT $
                            k (Traverse.pfromTraverseData travD)
    _ -> \_ -> perror

-- | @script_sources_item_semantics.invalid_data@ on unpacked fields.
pinvalidDataFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pinvalidDataFields curD nextD actD srcOptD =
  pinvalidDataControl curD nextD actD $ \trav ->
    Traverse.punreadableFrameRead # trav # srcOptD

-- | @script_sources_item_semantics.invalid_scalar_data@ on unpacked fields.
pinvalidScalarDataFields :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pinvalidScalarDataFields curD nextD actD srcOptD =
  pinvalidDataControl curD nextD actD $ \trav ->
    Traverse.punreadableScalarRead # trav # srcOptD
