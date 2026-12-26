{- | Semantic constant accessors, shared semantic-material helpers, value
compaction, and protocol version 11 @case@-on-constant selection of
@onchain/aiken/lib/midgard/cek-builtin-v1.ak@ (part of slice 4 of 5, K144,
paired with "Midgard.Lib.Cek.Builtin.Failure"):

* semantic constant accessors: @semantic_constant_parts_v1@ (:534),
  @semantic_constant_type_v1@ (:562), @semantic_constant_payload_v1@ (:568),
  @semantic_constant_memory_v1@ (:574), @compact_semantic_value@ (:5074);
* semantic constant and node helpers: @result_is_semantic_constant_v1@ (:600),
  @data_constant_summary_v1@ (:614), @data_sequence_from_list_node_v1@ (:621),
  @list_constant_sequence_v1@ (:639), @exact_list_summary_for_node_v1@ (:673),
  @exact_pair_summary_for_node_v1@ (:692), @empty_semantic_material_v1@
  (:1426), @constant_memory_from_payload_node_v1@ (:1813),
  @list_item_summary_memory_is_bound_v1@ (:1889),
  @semantic_pair_components_v1@ (:1914), @semantic_list_source_v1@ (:2396),
  @semantic_list_head_and_tail_v1@ (:2420), @outside_constr_index_v1@ (:3386);
* PV11 @case@-on-constant selection: @direct_case_constant_v1@ (:2024),
  @semantic_case_list_head_and_tail_v1@ (:2166),
  @semantic_case_pair_components_v1@ (:2225), @semantic_case_constant_v1@
  (:2282), @case_constant_selection_v1@ (:2347).

@summary_from_node_v1@, @top_node_matches_v1@, @canonical_integer_leaf_v1@,
@case_constant_root_v1@, @case_constant_tag_v1@, @case_constant_values_v1@ and
@constant_semantic_projection@ are already in "Midgard.Lib.Cek.Builtin.Scalar"
(K142) and are reused without duplication.

Every function takes values a fraud-proof script read from a redeemer or datum,
so each keeps every check of its Aiken function on values of the Aiken types.
On @Data@ of another shape the port reads the fields it uses by position and
ignores the rest.

'psemanticConstantType', 'psemanticConstantPayload' and
'psemanticConstantMemory' avoid computing the unused projection on inline
@ConstantValue@ witnesses while keeping every check on @SemanticConstantValue@.
'pdirectCaseConstant' and 'psemanticCaseConstant' hash the scrutinee @type_cbor@
once, slice list element type CBOR directly from @9f 05 <elem> ff@ without
re-encoding, and avoid decoding @type_cbor@ twice on semantic lists and pairs.
'pconstantMemoryFromPayloadNode' and 'plistItemSummaryMemoryIsBound' match
@ConstantTypeV1@ constructors directly without @equalsData@.

Where this slice (K144, together with "Midgard.Lib.Cek.Builtin.Failure") ends
and K145 (final slice 5 of 5 of @cek-builtin-v1.ak@) starts:

* Direct builtin execution, BLS expressions, budgets, failure predicates,
  semantic-constant core helpers, and @case@-on-constant selection: COMPLETE.
* Exact remaining 19 functions in @cek-builtin-v1.ak@ for K145 (~929 lines):
  @verify_semantic_choose_data_v1@ (:709),
  @verify_semantic_unconstr_data_v1@ (:1435),
  @verify_semantic_unlist_data_v1@ (:1543),
  @verify_semantic_data_leaf_v1@ (:1567),
  @verify_semantic_mklist_data_v1@ (:1614),
  @verify_semantic_mkconstr_data_v1@ (:1637),
  @verify_semantic_data_v1@ (:1691),
  @verify_semantic_pair_v1@ (:2370),
  @verify_semantic_list_v1@ (:2476),
  @verify_semantic_builtin_v1@ (:3349),
  @verify_semantic_builtin_failure_v1@ (:3373),
  @constr_data_index_fails_v1@ (:3395),
  @verify_single_source_semantic_failure_v1@ (:3421),
  @verify_semantic_data_construct@ (:4749),
  @verify_semantic_data_scalar@ (:4766),
  @verify_semantic_data_misc@ (:4819),
  @verify_semantic_list_construct@ (:4893),
  @verify_semantic_list_select@ (:4952),
  @verify_semantic_failure_material@ (:5022).
-}
module Midgard.Lib.Cek.Builtin.Semantic.Core (
  -- * Semantic constant accessors and compaction
  psemanticConstantPartsWithCborWith,
  psemanticConstantPartsWithCbor,
  psemanticConstantType,
  psemanticConstantPayload,
  psemanticConstantMemory,
  pcompactSemanticValue,

  -- * Semantic constant and node helpers
  psameSummary,
  presultIsSemanticConstantCborWith,
  presultIsSemanticConstantCbor,
  presultIsSemanticConstantWith,
  presultIsSemanticConstant,
  pdataConstantSummaryWith,
  pdataConstantSummary,
  pdataSequenceFromListNode,
  plistConstantSequence,
  plistDataConstantSequenceCompacted,
  pexactListSummaryForNode,
  pexactPairSummaryForNode,
  pemptySemanticMaterial,
  pconstantMemoryFromPayloadNode,
  plistItemSummaryMemoryIsBound,
  psemanticPairComponentsWith,
  psemanticPairComponents,
  psemanticListSourceWith,
  psemanticListSource,
  psemanticListHeadAndTailWith,
  psemanticListHeadAndTail,
  poutsideConstrIndex,

  -- * PV11 case-on-constant selection
  pdirectCaseConstant,
  pcaseConstantSelection,
) where

import Midgard.Lib.Cek.Builtin.Scalar (
  pcaseConstantRoot,
  pcaseConstantTag,
  pcaseConstantValues,
  pconstantSemanticProjection,
  pencodeConstantType,
  psummaryFromNode,
  ptopNodeMatches,
 )
import Midgard.Lib.Cek.Constant (
  dataType,
  pconstantMemorySize,
  pconstantPayloadMemorySize,
  pconstantType,
  pdecodeConstantType,
  pdecodeConstantWitness,
  psemanticMemorySize,
 )
import Midgard.Lib.Cek.Proof (phashConstantValueOf)
import Midgard.Lib.CekData (
  pcommitDataList,
  pdataNodeMemory,
  pemptyDataListSummary,
  phashBlobChunkChecked,
  phashDataNode,
  plistDataSummary,
  pprependDataListSummary,
  psameSummary,
  psemanticDataSummary,
  psmallConstrDataSummary,
  pverifyConstrSmallDataNode,
  pverifyDataListLink,
  pverifyListDataNode,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pguard,
  pisEmpty,
  pnonEmpty,
  pnoMore,
  (#&&),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Local helpers -----------------------------------------------------------------

pnone :: Term s PData
pnone = pconstant (PD.Constr 1 [])

psome :: Term s PData -> Term s PData
psome x = pconstrOf 0 [x]

pstrict :: Term s a -> (Term s a -> Term s b) -> Term s b
pstrict x f = plam f # x

-- | Validates @SemanticConstantValue@'s summary and memory bounds.
pcheckSemanticBounds :: Term s PData -> Term s PInteger -> Term s r -> Term s r
pcheckSemanticBounds summary mem rest =
  pats [0, 1, 2] (pconstrFields summary) $ \case
    [rootD, cborLenD, sumMemD] ->
      pguard
        ( plengthBS # (pasByteStr # rootD) #== 32
            #&& 0 #<= pasInt # cborLenD
            #&& 0 #<= pasInt # sumMemD
            #&& 0 #<= mem
        )
        rest
    _ -> perror

-- | Slices canonical element @type_cbor@ from canonical @ListConstant@ @type_cbor@ (@9f 05 <elem> ff@).
plistElementTypeCbor :: Term s PByteString -> Term s PByteString
plistElementTypeCbor typeCbor = pconsByte # 0x9f # (psliceBS # 2 # (plengthBS # typeCbor - 2) # typeCbor)

-- | @hash_constant_value_v1@ from a pre-hashed @typeRoot@ and a @DataSummaryV1@.
pconstantRootWithTypeRoot :: Bool -> Term s PByteString -> Term s PData -> Term s PInteger -> Term s PByteString
pconstantRootWithTypeRoot checked typeRoot summary memory =
  pats [0, 1] (pconstrFields summary) $ \case
    [r, cl] -> phashConstantValueOf checked typeRoot (pasByteStr # r) (pasInt # cl) memory
    _ -> perror

-- Semantic constant accessors and compaction ------------------------------------

{- | @semantic_constant_parts_v1(value)@ handed on with its canonical @type_cbor@
as @(type_cbor, constant_type, payload_summary, memory)@. When @compactedOnly@
is @True@, omits the inline @ConstantValue@ arm (for semantic validator facts
already compacted by @compact_semantic_value@ in @cek_core_arm_semantic@).
-}
psemanticConstantPartsWithCborWith ::
  Bool -> Term s (PData :--> (PByteString :--> PData :--> PData :--> PInteger :--> r) :--> r)
psemanticConstantPartsWithCborWith compactedOnly = phoistAcyclic $ plam $ \value k ->
  pconstr value $ \i fs ->
    let semanticArm =
          pats [0, 1, 2] fs $ \case
            [typeCborD, summary, memD] ->
              plet (pasByteStr # typeCborD) $ \typeCbor ->
                plet (pasInt # memD) $ \mem ->
                  pcheckSemanticBounds summary mem $
                    k # typeCbor # (pdecodeConstantType # typeCbor) # summary # mem
            _ -> perror
     in if compactedOnly
          then pguard (i #== 1) semanticArm
          else
            pcaseInt
              i
              [ plet (pat 0 fs) $ \w ->
                  pdecodeConstantWitness w $ \t payload ->
                    k # (pasByteStr # pat 0 (pconstrFields w)) # t # (psemanticDataSummary # payload) # (psemanticMemorySize # t # payload)
              , semanticArm
              ]

psemanticConstantPartsWithCbor ::
  Term s (PData :--> (PByteString :--> PData :--> PData :--> PInteger :--> r) :--> r)
psemanticConstantPartsWithCbor = psemanticConstantPartsWithCborWith False

-- | @semantic_constant_type_v1(value)@.
psemanticConstantType :: Term s (PData :--> PData)
psemanticConstantType = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ pconstantType # pat 0 fs
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memD] ->
            pcheckSemanticBounds summary (pasInt # memD) $
              pdecodeConstantType # (pasByteStr # typeCborD)
          _ -> perror
      ]

-- | @semantic_constant_payload_v1(value)@.
psemanticConstantPayload :: Term s (PData :--> PData)
psemanticConstantPayload = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ pdecodeConstantWitness (pat 0 fs) $ \_ payload -> psemanticDataSummary # payload
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memD] ->
            pcheckSemanticBounds summary (pasInt # memD) $
              pevaluated (pdecodeConstantType # (pasByteStr # typeCborD)) summary
          _ -> perror
      ]

-- | @semantic_constant_memory_v1(value)@.
psemanticConstantMemory :: Term s (PData :--> PInteger)
psemanticConstantMemory = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pcaseInt
      i
      [ pconstantMemorySize # pat 0 fs
      , pats [0, 1, 2] fs $ \case
          [typeCborD, summary, memD] ->
            plet (pasInt # memD) $ \mem ->
              pcheckSemanticBounds summary mem $
                pevaluated (pdecodeConstantType # (pasByteStr # typeCborD)) mem
          _ -> perror
      ]

-- | @compact_semantic_value(value)@.
pcompactSemanticValue :: Term s (PData :--> PData)
pcompactSemanticValue = phoistAcyclic $ plam $ \value ->
  pconstr value $ \i fs ->
    pif
      (i #== 0)
      ( plet (pat 0 fs) $ \w ->
          pconstantSemanticProjection # w # plam
            ( \summary mem ->
                pconstrOf 1 [pat 0 (pconstrFields w), summary, pI mem]
            )
      )
      value

-- Semantic constant and node helpers --------------------------------------------

-- | @result_is_semantic_constant_v1@ against a pre-encoded canonical @type_cbor@.
presultIsSemanticConstantCborWith :: Bool -> Term s (PData :--> PByteString :--> PData :--> PInteger :--> PBool)
presultIsSemanticConstantCborWith compactedOnly = phoistAcyclic $ plam $ \result expectedTypeCbor expectedPayload expectedMem ->
  if compactedOnly
    then
      pconstr result $ \i fs ->
        pguard (i #== 1) $
          pats [0, 1, 2] fs $ \case
            [typeCborD, summary, memD] ->
              plet (pasInt # memD) $ \mem ->
                0 #<= mem
                  #&& pasByteStr # typeCborD #== expectedTypeCbor
                  #&& psameSummary # summary # expectedPayload
                  #&& mem #== expectedMem
            _ -> perror
    else
      psemanticConstantPartsWithCbor # result # plam
        ( \typeCbor _ payload mem ->
            typeCbor #== expectedTypeCbor
              #&& psameSummary # payload # expectedPayload
              #&& mem #== expectedMem
        )

presultIsSemanticConstantCbor :: Term s (PData :--> PByteString :--> PData :--> PInteger :--> PBool)
presultIsSemanticConstantCbor = presultIsSemanticConstantCborWith False

-- | @result_is_semantic_constant_v1(result, expected_type, expected_payload, expected_memory)@.
presultIsSemanticConstantWith :: Bool -> Term s (PData :--> PData :--> PData :--> PInteger :--> PBool)
presultIsSemanticConstantWith compactedOnly = phoistAcyclic $ plam $ \result expectedType expectedPayload expectedMem ->
  presultIsSemanticConstantCborWith compactedOnly # result # (pencodeConstantType # expectedType) # expectedPayload # expectedMem

presultIsSemanticConstant :: Term s (PData :--> PData :--> PData :--> PInteger :--> PBool)
presultIsSemanticConstant = presultIsSemanticConstantWith False

-- | @data_constant_summary_v1(value)@.
pdataConstantSummaryWith :: Bool -> Term s (PData :--> PData)
pdataConstantSummaryWith compactedOnly = phoistAcyclic $ plam $ \value ->
  if compactedOnly
    then
      pconstr value $ \i fs ->
        pguard (i #== 1) $
          pats [0, 1, 2] fs $ \case
            [typeCborD, payload, memD] ->
              plet (pasInt # memD) $ \mem ->
                pcheckSemanticBounds payload mem $
                  pguard
                    ( pasByteStr # typeCborD #== pconstant dataType
                        #&& mem #== pasInt # pat 2 (pconstrFields payload)
                    )
                    payload
            _ -> perror
    else
      psemanticConstantPartsWithCbor # value # plam
        ( \typeCbor _ payload mem ->
            pguard (typeCbor #== pconstant dataType #&& mem #== pasInt # pat 2 (pconstrFields payload)) payload
        )

pdataConstantSummary :: Term s (PData :--> PData)
pdataConstantSummary = pdataConstantSummaryWith False

-- | @data_sequence_from_list_node_v1(node)@.
pdataSequenceFromListNode :: Term s (PData :--> PData)
pdataSequenceFromListNode = phoistAcyclic $ plam $ \node ->
  pconstr node $ \tag fs ->
    pguard (tag #== 3) $
      pats [0, 1, 2, 3] fs $ \case
        [itemsCountD, itemsRootD, cborLenD, memD] ->
          plet (pasInt # itemsCountD) $ \itemsCount ->
            pconstrOf
              0
              [ itemsRootD
              , itemsCountD
              , pI (pasInt # cborLenD - pif (itemsCount #== 0) 1 2)
              , pI (pasInt # memD - 4)
              ]
        _ -> perror

-- | @list_constant_sequence_v1(value, expected_element, node, first)@.
plistConstantSequence :: Term s (PData :--> PData :--> PData :--> PData :--> PData)
plistConstantSequence = phoistAcyclic $ plam $ \value expectedElement node firstOpt ->
  psemanticConstantPartsWithCbor # value # plam
    ( \typeCbor _ payload mem ->
        plet (pencodeConstantType # expectedElement) $ \elemCbor ->
          pguard
            ( typeCbor #== pconstant "\x9f\x05" <> psliceBS # 1 # (plengthBS # elemCbor - 1) # elemCbor
                #&& ptopNodeMatches # payload # node # firstOpt # pnone
            )
            $ plet (pdataSequenceFromListNode # node)
            $ \seqSum ->
              pguard (mem #== pasInt # pat 3 (pconstrFields seqSum)) seqSum
    )

-- | Compacted @List<Data>@ specialization of 'plistConstantSequence' (canonical @type_cbor = 9f 05 08 ff@).
plistDataConstantSequenceCompacted :: Term s (PData :--> PData :--> PData :--> PData)
plistDataConstantSequenceCompacted = phoistAcyclic $ plam $ \value node firstOpt ->
  pconstr value $ \i fs ->
    pguard (i #== 1) $
      pats [0, 1, 2] fs $ \case
        [typeCborD, payload, memD] ->
          plet (pasInt # memD) $ \mem ->
            pcheckSemanticBounds payload mem $
              pguard
                ( pasByteStr # typeCborD #== pconstant "\x9f\x05\x08\xff"
                    #&& ptopNodeMatches # payload # node # firstOpt # pnone
                )
                $ plet (pdataSequenceFromListNode # node)
                $ \seqSum ->
                  pguard (mem #== pasInt # pat 3 (pconstrFields seqSum)) seqSum
        _ -> perror

-- | @exact_list_summary_for_node_v1(node, candidates)@.
pexactListSummaryForNode :: Term s (PData :--> PBuiltinList PData :--> PData)
pexactListSummaryForNode = phoistAcyclic $ plam $ \node candidates ->
  plet
    ( pconstr node $ \tag fs ->
        pcaseInt
          tag
          [ pasInt # pat 1 fs
          , pasInt # pat 3 fs
          , 0
          , pasInt # pat 0 fs
          , 0
          , 0
          ]
    )
    $ \count ->
      pif
        (count #== 0)
        (pnoMore candidates pnone)
        (pnonEmpty candidates $ \s rest -> pnoMore rest (psome s))

-- | @exact_pair_summary_for_node_v1(node, candidates)@.
pexactPairSummaryForNode :: Term s (PData :--> PBuiltinList PData :--> PData)
pexactPairSummaryForNode = phoistAcyclic $ plam $ \node candidates ->
  plet (pconstr node $ \tag fs -> pif (tag #== 2) (pasInt # pat 0 fs) 0) $ \count ->
    pif
      (count #== 0)
      (pnoMore candidates pnone)
      (pnonEmpty candidates $ \s rest -> pnoMore rest (psome s))

-- | @empty_semantic_material_v1(witness)@.
pemptySemanticMaterial :: Term s (PData :--> PBool)
pemptySemanticMaterial = phoistAcyclic $ plam $ \witness ->
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dn, ln, pn, sp] ->
      pisEmpty (pasList # dn)
        #&& pisEmpty (pasList # ln)
        #&& pisEmpty (pasList # pn)
        #&& pisEmpty (pasList # sp)
    _ -> perror

-- | Whether a @ConstantTypeV1@ is @DataConstant@ (tag 7).
pisDataType :: Term s PData -> Term s PBool
pisDataType t = pconstr t (\i _ -> i #== 7)

-- | @constant_memory_from_payload_node_v1(constant_type, node)@.
pconstantMemoryFromPayloadNode :: Term s (PData :--> PData :--> PInteger)
pconstantMemoryFromPayloadNode = phoistAcyclic $ plam $ \constType node ->
  pconstr constType $ \ti tfs ->
    pcaseInt
      ti
      [ pdataNodeMemory # node - 4 -- 0: IntegerConstant
      , pdataNodeMemory # node - 4 -- 1: ByteStringConstant
      , pconstr node $ \nt nfs -> pguard (nt #== 5) (pdiv # (pasInt # pat 1 nfs) # 4) -- 2: StringConstant
      , 1 -- 3: UnitConstant
      , 1 -- 4: BooleanConstant
      , pconstr node $ \nt nfs ->
          pguard (nt #== 3) $
            pats [0, 3] nfs $ \case
              [cntD, memD] ->
                plet (pasInt # cntD) $ \cnt ->
                  plet (pasInt # memD) $ \mem ->
                    pconstr (pat 0 tfs) $ \et efs ->
                      pcaseInt
                        et
                        [ mem - 4 - cnt * 4 -- Integer
                        , mem - 4 - cnt * 4 -- ByteString
                        , perror -- String
                        , cnt -- Unit
                        , cnt -- Boolean
                        , perror -- List
                        , pats [0, 1] efs $ \case
                            [a, b] -> pguard (pisDataType a #&& pisDataType b) (mem - 4 - cnt * 4)
                            _ -> perror
                        , mem - 4 -- Data
                        ]
              _ -> perror
      , pats [0, 1] tfs $ \case -- 6: PairConstant
          [a, b] ->
            pdataNodeMemory # node
              - pconstr
                a
                ( \ai _ ->
                    pif
                      (ai #== 7)
                      (pguard (pisDataType b) 4)
                      ( pguard (ai #== 0) $
                          pconstr b $ \bi bfs ->
                            pguard (bi #== 5 #&& pisDataType (pat 0 bfs)) 12
                      )
                )
          _ -> perror
      , pdataNodeMemory # node -- 7: DataConstant
      , 18 -- 8: BlsG1Constant
      , 36 -- 9: BlsG2Constant
      , 72 -- 10: BlsMillerLoopResultConstant
      , pconstr node $ \nt nfs -> pguard (nt #== 3) (pasInt # pat 0 nfs) -- 11: ArrayConstant
      ]

-- | @list_item_summary_memory_is_bound_v1(item, element, parts)@, taking @parts.payload@ and @parts.memory@.
plistItemSummaryMemoryIsBound :: Term s (PData :--> PData :--> PData :--> PInteger :--> PBool)
plistItemSummaryMemoryIsBound = phoistAcyclic $ plam $ \item element partsPayload partsMem ->
  pconstr item $ \ii _ ->
    pif
      (ii #== 0)
      (pconstant True)
      $ plet (pasInt # pat 2 (pconstrFields partsPayload))
      $ \sumMem ->
        pconstr element $ \et efs ->
          pcaseInt
            et
            [ sumMem #== partsMem + 4 -- 0: Integer
            , sumMem #== partsMem + 4 -- 1: ByteString
            , pconstant False -- 2: String
            , sumMem #== partsMem + 3 -- 3: Unit
            , sumMem #== partsMem + 3 -- 4: Boolean
            , pconstant False -- 5: List
            , pats [0, 1] efs $ \case -- 6: Pair
                [a, b] -> pisDataType a #&& pisDataType b #&& sumMem #== partsMem + 4
                _ -> perror
            , sumMem #== partsMem -- 7: Data
            , pconstant False -- 8: BlsG1
            , pconstant False -- 9: BlsG2
            , pconstant False -- 10: BlsML
            , pconstant False -- 11: Array
            , pconstant False -- 12: Value
            ]

-- | @outside_constr_index_v1(index)@.
poutsideConstrIndex :: Term s (PInteger :--> PBool)
poutsideConstrIndex = phoistAcyclic $ plam $ \idx ->
  idx #< 0 #|| pconstant (18446744073709551615 :: Integer) #< idx

-- | Destructures a @DataListNodeV1@'s tail into a @DataSequenceSummaryV1@.
ptailSequenceFromLink :: Term s PData -> Term s PData
ptailSequenceFromLink link =
  pats [1, 2, 3, 4, 5, 6] (pconstrFields link) $ \case
    [hclD, hmD, tailRootD, lenD, pclD, mD] ->
      pconstrOf
        0
        [ tailRootD
        , pI (pasInt # lenD - 1)
        , pI (pasInt # pclD - pasInt # hclD)
        , pI (pasInt # mD - pasInt # hmD)
        ]
    _ -> perror

-- | Checks @summary == summary_from_node_v1(node)@ when @node@'s @cbor_length@ and @memory@ are already unpacked.
psummaryMatchesNode :: Term s PData -> Term s PData -> Term s PInteger -> Term s PInteger -> Term s PBool
psummaryMatchesNode summary node cborLen mem =
  pats [0, 1, 2] (pconstrFields summary) $ \case
    [r, cl, m] ->
      pasByteStr # r #== phashDataNode # node
        #&& pasInt # cl #== cborLen
        #&& pasInt # m #== mem
    _ -> perror

{- | @semantic_pair_components_v1(source, witness)@, handed on as
@(first_type, second_type, first_summary, first_memory, second_summary, second_memory)@.
-}
psemanticPairComponentsWith ::
  Bool ->
  Term
    s
    ( PData
        :--> PData
        :--> (PData :--> PData :--> PData :--> PInteger :--> PData :--> PInteger :--> r)
        :--> r
    )
psemanticPairComponentsWith compactedOnly = phoistAcyclic $ plam $ \source witness k ->
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnonEmpty (pasList # dnD) $ \payloadNode rdn1 ->
        pnonEmpty rdn1 $ \firstNode rdn2 ->
          pnonEmpty rdn2 $ \secondNode rdn3 ->
            pnoMore rdn3 $
              pnonEmpty (pasList # lnD) $ \firstLink rln1 ->
                pnonEmpty rln1 $ \secondLink rln2 ->
                  pnoMore rln2 $
                    pnoMore (pasList # pnD) $
                      pnoMore (pasList # spD) $
                        let finish first second partsPayload partsMem mkMems =
                              pguard (ptopNodeMatches # partsPayload # payloadNode # psome firstLink # pnone) $
                                pconstr payloadNode $ \pnt pnfs ->
                                  pguard (pnt #== 0) $
                                    pats [0, 1] pnfs $ \case
                                      [cD, fcD] ->
                                        pguard
                                          ( pasInt # cD #== 0
                                              #&& pasInt # fcD #== 2
                                              #&& pverifyDataListLink # firstLink # firstNode # psome secondLink
                                              #&& pverifyDataListLink # secondLink # secondNode # pnone
                                          )
                                          $ plet (psummaryFromNode # firstNode)
                                          $ \firstSum ->
                                            plet (psummaryFromNode # secondNode) $ \secondSum ->
                                              mkMems firstSum secondSum $ \firstMem secondMem ->
                                                pguard (partsMem #== firstMem + secondMem) $
                                                  k # first # second # firstSum # firstMem # secondSum # secondMem
                                      _ -> perror
                         in pconstr source $ \si sfs ->
                              let semanticArm =
                                    pats [0, 1, 2] sfs $ \case
                                      [typeCborD, summary, memD] ->
                                        plet (pasInt # memD) $ \mem ->
                                          pcheckSemanticBounds summary mem $
                                            pconstr (pdecodeConstantType # (pasByteStr # typeCborD)) $ \ti tfs ->
                                              pguard (ti #== 6) $
                                                pats [0, 1] tfs $ \case
                                                  [first, second] ->
                                                    finish first second summary mem $ \_ _ cont ->
                                                      cont
                                                        (pconstantMemoryFromPayloadNode # first # firstNode)
                                                        (pconstantMemoryFromPayloadNode # second # secondNode)
                                                  _ -> perror
                                      _ -> perror
                               in if compactedOnly
                                    then pguard (si #== 1) semanticArm
                                    else
                                      pcaseInt
                                        si
                                        [ pdecodeConstantWitness (pat 0 sfs) $ \t payload ->
                                            pconstr t $ \ti tfs ->
                                              pguard (ti #== 6) $
                                                pats [0, 1] tfs $ \case
                                                  [first, second] ->
                                                    finish first second (psemanticDataSummary # payload) (psemanticMemorySize # t # payload) $
                                                      \firstSum secondSum cont ->
                                                        pconstr payload $ \pt pfs ->
                                                          pguard (pt #== 0) $
                                                            pnonEmpty pfs $ \fp r1 ->
                                                              pnonEmpty r1 $ \sp r2 ->
                                                                pnoMore r2 $
                                                                  pguard
                                                                    ( psameSummary # (psemanticDataSummary # fp) # firstSum
                                                                        #&& psameSummary # (psemanticDataSummary # sp) # secondSum
                                                                    )
                                                                    $ cont
                                                                      (pconstantPayloadMemorySize # first # fp)
                                                                      (pconstantPayloadMemorySize # second # sp)
                                                  _ -> perror
                                        , semanticArm
                                        ]
    _ -> perror

psemanticPairComponents ::
  Term
    s
    ( PData
        :--> PData
        :--> (PData :--> PData :--> PData :--> PInteger :--> PData :--> PInteger :--> r)
        :--> r
    )
psemanticPairComponents = psemanticPairComponentsWith False

{- | @semantic_list_source_v1(source, node, first)@, handed on as
@(element_type, sequence_summary, memory)@.
-}
psemanticListSourceWith ::
  Bool -> Term s (PData :--> PData :--> PData :--> (PData :--> PData :--> PInteger :--> r) :--> r)
psemanticListSourceWith compactedOnly = phoistAcyclic $ plam $ \source node firstOpt k ->
  psemanticConstantPartsWithCborWith compactedOnly # source # plam
    ( \_ t payload mem ->
        pconstr t $ \ti tfs ->
          pguard (ti #== 5 #&& ptopNodeMatches # payload # node # firstOpt # pnone) $
            plet (pdataSequenceFromListNode # node) $ \seqSum ->
              pguard
                ( if compactedOnly
                    then mem #== pconstantMemoryFromPayloadNode # t # node
                    else
                      pconstr source (\si _ -> si #== 0)
                        #|| mem #== pconstantMemoryFromPayloadNode # t # node
                )
                $ k # pat 0 tfs # seqSum # mem
    )

psemanticListSource :: Term s (PData :--> PData :--> PData :--> (PData :--> PData :--> PInteger :--> r) :--> r)
psemanticListSource = psemanticListSourceWith False

{- | @semantic_list_head_and_tail_v1(source, witness)@, handed on as
@(element_type, head_summary, head_memory, tail_sequence, tail_memory)@.
-}
psemanticListHeadAndTailWith ::
  Bool ->
  Term s (PData :--> PData :--> (PData :--> PData :--> PInteger :--> PData :--> PInteger :--> r) :--> r)
psemanticListHeadAndTailWith compactedOnly = phoistAcyclic $ plam $ \source witness k ->
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnonEmpty (pasList # dnD) $ \sourceNode rdn1 ->
        pnonEmpty rdn1 $ \headNode rdn2 ->
          pnoMore rdn2 $
            pnonEmpty (pasList # lnD) $ \firstLink remLinks ->
              pnoMore (pasList # pnD) $
                pnoMore (pasList # spD) $
                  plet (pasInt # pat 4 (pconstrFields firstLink)) $ \firstLen ->
                    plet
                      ( pif
                          (firstLen #== 1)
                          (pnoMore remLinks pnone)
                          (pnonEmpty remLinks $ \link r -> pnoMore r (psome link))
                      )
                      $ \tailLink ->
                        let finish element mem seqLen mkHeadMem =
                              pguard
                                ( firstLen #== seqLen
                                    #&& pverifyDataListLink # firstLink # headNode # tailLink
                                )
                                $ plet (psummaryFromNode # headNode)
                                $ \headSum ->
                                  plet (mkHeadMem headSum) $ \headMem ->
                                    pguard (headMem #<= mem) $
                                      k # element # headSum # headMem # ptailSequenceFromLink firstLink # (mem - headMem)
                         in pconstr source $ \si sfs ->
                              let semanticArm =
                                    pats [0, 1, 2] sfs $ \case
                                      [typeCborD, summary, memD] ->
                                        plet (pasInt # memD) $ \mem ->
                                          pcheckSemanticBounds summary mem $
                                            plet (pdecodeConstantType # (pasByteStr # typeCborD)) $ \t ->
                                              pconstr t $ \ti tfs ->
                                                pguard
                                                  ( ti #== 5
                                                      #&& ptopNodeMatches # summary # sourceNode # psome firstLink # pnone
                                                      #&& mem #== pconstantMemoryFromPayloadNode # t # sourceNode
                                                  )
                                                  $ plet (pdataSequenceFromListNode # sourceNode)
                                                  $ \seqSum ->
                                                    finish (pat 0 tfs) mem (pasInt # pat 1 (pconstrFields seqSum)) $ \_ ->
                                                      pconstantMemoryFromPayloadNode # pat 0 tfs # headNode
                                      _ -> perror
                               in if compactedOnly
                                    then pguard (si #== 1) semanticArm
                                    else
                                      pcaseInt
                                        si
                                        [ pdecodeConstantWitness (pat 0 sfs) $ \t payload ->
                                            pconstr t $ \ti tfs ->
                                              pguard (ti #== 5) $
                                                plet (pat 0 tfs) $ \element ->
                                                  plet (psemanticDataSummary # payload) $ \summary ->
                                                    pguard (ptopNodeMatches # summary # sourceNode # psome firstLink # pnone) $
                                                      plet (pdataSequenceFromListNode # sourceNode) $ \seqSum ->
                                                        finish element (psemanticMemorySize # t # payload) (pasInt # pat 1 (pconstrFields seqSum)) $
                                                          \headSum ->
                                                            pnonEmpty (pasList # payload) $ \hd _ ->
                                                              pguard (psameSummary # (psemanticDataSummary # hd) # headSum) $
                                                                pconstantPayloadMemorySize # element # hd
                                        , semanticArm
                                        ]
    _ -> perror

psemanticListHeadAndTail ::
  Term s (PData :--> PData :--> (PData :--> PData :--> PInteger :--> PData :--> PInteger :--> r) :--> r)
psemanticListHeadAndTail = psemanticListHeadAndTailWith False

-- PV11 case-on-constant selection -----------------------------------------------

-- | @direct_case_constant_v1(witness, branches_count)@, handed on as @(root, selection)@.
pdirectCaseConstant :: Term s (PData :--> PInteger :--> (PByteString :--> PData :--> r) :--> r)
pdirectCaseConstant = phoistAcyclic $ plam $ \witness branchesCount k ->
  plet (pasByteStr # pat 0 (pconstrFields witness)) $ \typeCbor ->
    pdecodeConstantWitness witness $ \t payload ->
      plet (psemanticMemorySize # t # payload) $ \mem ->
        plet (phashBlobChunkChecked # typeCbor) $ \typeRoot ->
          plet (plam $ \summary -> pconstantRootWithTypeRoot False typeRoot summary mem) $ \rootOf ->
            plet (plam $ \sel -> k # (rootOf # (psemanticDataSummary # payload)) # sel) $ \whole ->
              plet (pdelay (whole # pconstant (PD.Constr 2 []))) $ \onUnsupported ->
                let missing = pconstant (PD.Constr 1 [])
                    unsup = pforce onUnsupported
                 in pconstr t $ \ti tfs ->
                      pcaseInt
                        ti
                        [ plet (pasInt # payload) $ \v -> -- 0: Integer
                            whole # pif (0 #<= v #&& v #< branchesCount) (pcaseConstantTag # v) missing
                        , unsup -- 1: ByteString
                        , unsup -- 2: String
                        , whole # pif (branchesCount #== 1) (pcaseConstantTag # 0) missing -- 3: Unit
                        , whole # -- 4: Boolean
                            pconstr payload
                              ( \bt _ ->
                                  pif
                                    (bt #== 1)
                                    (pif (branchesCount #== 2) (pcaseConstantTag # 1) missing)
                                    (pif (branchesCount #== 1 #|| branchesCount #== 2) (pcaseConstantTag # 0) missing)
                              )
                        , pcaseList -- 5: List
                            (pasList # payload)
                            (whole # pif (branchesCount #== 2) (pcaseConstantTag # 1) missing)
                            $ \hd tl ->
                              pif
                                (branchesCount #== 1 #|| branchesCount #== 2)
                                ( plet (psemanticDataSummary # hd) $ \headSum ->
                                    plet (pcommitDataList # tl) $ \tailItems ->
                                      plet (psemanticMemorySize # pat 0 tfs # hd) $ \headMem ->
                                        k
                                          # (rootOf # (plistDataSummary # (pprependDataListSummary # headSum # tailItems)))
                                          # ( pcaseConstantValues
                                                # (pcaseConstantRoot # plistElementTypeCbor typeCbor # headSum # headMem)
                                                # pconstantRootWithTypeRoot False typeRoot (plistDataSummary # tailItems) (mem - headMem)
                                            )
                                )
                                (whole # missing)
                        , pif -- 6: Pair
                            (branchesCount #== 1)
                            ( pats [0, 1] tfs $ \case
                                [first, second] ->
                                  pnonEmpty (pconstrFields payload) $ \fp r1 ->
                                    pnonEmpty r1 $ \sp r2 ->
                                      pnoMore r2 $
                                        plet (psemanticDataSummary # fp) $ \firstSum ->
                                          plet (psemanticDataSummary # sp) $ \secondSum ->
                                            plet (psemanticMemorySize # first # fp) $ \firstMem ->
                                              k
                                                # ( rootOf
                                                      # ( psmallConstrDataSummary
                                                            # 0
                                                            # ( pprependDataListSummary
                                                                  # firstSum
                                                                  # (pprependDataListSummary # secondSum # pemptyDataListSummary)
                                                              )
                                                        )
                                                  )
                                                # ( pcaseConstantValues
                                                      # (pcaseConstantRoot # (pencodeConstantType # first) # firstSum # firstMem)
                                                      # (pcaseConstantRoot # (pencodeConstantType # second) # secondSum # (mem - firstMem))
                                                  )
                                _ -> perror
                            )
                            (whole # missing)
                        , unsup -- 7: Data
                        , unsup -- 8: BlsG1
                        , unsup -- 9: BlsG2
                        , unsup -- 10: BlsML
                        , unsup -- 11: Array
                        , unsup -- 12: Value
                        ]

-- | Core of @semantic_case_list_head_and_tail_v1@ once @t@, @payload@, @mem@ are already unpacked.
psemanticCaseListCore ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  (Term s PData -> Term s PInteger -> Term s PData -> Term s PInteger -> Term s r) ->
  Term s r
psemanticCaseListCore listType element payload mem witness k =
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnonEmpty (pasList # dnD) $ \sourceNode rdn1 ->
        pnonEmpty rdn1 $ \headNode rdn2 ->
          pnoMore rdn2 $
            pnonEmpty (pasList # lnD) $ \firstLink remLinks ->
              pnoMore (pasList # pnD) $
                pnoMore (pasList # spD) $
                  plet (pasInt # pat 4 (pconstrFields firstLink)) $ \firstLen ->
                    plet
                      ( pif
                          (firstLen #== 1)
                          (pnoMore remLinks pnone)
                          (pnonEmpty remLinks $ \link r -> pnoMore r (psome link))
                      )
                      $ \tailLink ->
                        pconstr sourceNode $ \snt snfs ->
                          pguard (snt #== 3) $
                            pats [0, 1, 2, 3] snfs $ \case
                              [itemsCountD, itemsRootD, cborLenD, nodeMemD] ->
                                plet (pasInt # cborLenD) $ \cborLen ->
                                  plet (pasInt # nodeMemD) $ \nodeMem ->
                                    pguard
                                      ( psummaryMatchesNode payload sourceNode cborLen nodeMem
                                          #&& pverifyListDataNode # (pasInt # itemsCountD) # (pasByteStr # itemsRootD) # cborLen # nodeMem # psome firstLink # pnone
                                          #&& mem #== pconstantMemoryFromPayloadNode # listType # sourceNode
                                          #&& pverifyDataListLink # firstLink # headNode # tailLink
                                      )
                                      $ plet (psummaryFromNode # headNode)
                                      $ \headSum ->
                                        plet (pconstantMemoryFromPayloadNode # element # headNode) $ \headMem ->
                                          pguard (headMem #<= mem) $
                                            k headSum headMem (ptailSequenceFromLink firstLink) (mem - headMem)
                              _ -> perror
    _ -> perror

-- | Core of @semantic_case_pair_components_v1@ once @first@, @second@, @payload@, @mem@ are already unpacked.
psemanticCasePairCore ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  (Term s PData -> Term s PInteger -> Term s PData -> Term s PInteger -> Term s r) ->
  Term s r
psemanticCasePairCore first second payload mem witness k =
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnonEmpty (pasList # dnD) $ \payloadNode rdn1 ->
        pnonEmpty rdn1 $ \firstNode rdn2 ->
          pnonEmpty rdn2 $ \secondNode rdn3 ->
            pnoMore rdn3 $
              pnonEmpty (pasList # lnD) $ \firstLink rln1 ->
                pnonEmpty rln1 $ \secondLink rln2 ->
                  pnoMore rln2 $
                    pnoMore (pasList # pnD) $
                      pnoMore (pasList # spD) $
                        pconstr payloadNode $ \pnt pnfs ->
                          pguard (pnt #== 0) $
                            pats [0, 1, 2, 3, 4] pnfs $ \case
                              [cD, fcD, frD, clD, mD] ->
                                plet (pasInt # cD) $ \c ->
                                  plet (pasInt # clD) $ \cl ->
                                    plet (pasInt # mD) $ \m ->
                                      pguard
                                        ( psummaryMatchesNode payload payloadNode cl m
                                            #&& pverifyConstrSmallDataNode # c # (pasInt # fcD) # (pasByteStr # frD) # cl # m # psome firstLink # pnone
                                            #&& c #== 0
                                            #&& pverifyDataListLink # firstLink # firstNode # psome secondLink
                                            #&& pverifyDataListLink # secondLink # secondNode # pnone
                                        )
                                        $ plet (psummaryFromNode # firstNode)
                                        $ \firstSum ->
                                          plet (psummaryFromNode # secondNode) $ \secondSum ->
                                            plet (pconstantMemoryFromPayloadNode # first # firstNode) $ \firstMem ->
                                              plet (pconstantMemoryFromPayloadNode # second # secondNode) $ \secondMem ->
                                                pguard (mem #== firstMem + secondMem) $
                                                  k firstSum firstMem secondSum secondMem
                              _ -> perror
    _ -> perror

-- | @semantic_case_constant_v1@ driven by an already-unpacked @SemanticConstantValue@ and its @typeRoot@.
psemanticCaseConstantWith ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PInteger ->
  Term s PData
psemanticCaseConstantWith typeCbor typeRoot payload mem material branchesCount =
  plet (pdecodeConstantType # typeCbor) $ \t ->
    let missing = pconstant (PD.Constr 1 [])
        unsupported = pconstant (PD.Constr 2 [])
     in pconstr t $ \ti tfs ->
          pcaseInt
            ti
            [ pguard (2 #<= mem) missing -- 0: Integer
            , unsupported -- 1: ByteString
            , unsupported -- 2: String
            , perror -- 3: Unit
            , perror -- 4: Boolean
            , pif -- 5: List
                (branchesCount #== 1 #|| branchesCount #== 2)
                ( pcheckSemanticBounds payload mem $
                    psemanticCaseListCore t (pat 0 tfs) payload mem material $ \headSum headMem tailSeq tailMem ->
                      pcaseConstantValues
                        # (pcaseConstantRoot # plistElementTypeCbor typeCbor # headSum # headMem)
                        # pconstantRootWithTypeRoot False typeRoot (plistDataSummary # tailSeq) tailMem
                )
                missing
            , pif -- 6: Pair
                (branchesCount #== 1)
                ( pats [0, 1] tfs $ \case
                    [first, second] ->
                      pcheckSemanticBounds payload mem $
                        psemanticCasePairCore first second payload mem material $ \firstSum firstMem secondSum secondMem ->
                          pcaseConstantValues
                            # (pcaseConstantRoot # (pencodeConstantType # first) # firstSum # firstMem)
                            # (pcaseConstantRoot # (pencodeConstantType # second) # secondSum # secondMem)
                    _ -> perror
                )
                missing
            , unsupported -- 7: Data
            , unsupported -- 8: BlsG1
            , unsupported -- 9: BlsG2
            , unsupported -- 10: BlsML
            , unsupported -- 11: Array
            , unsupported -- 12: Value
            ]

-- | @case_constant_selection_v1(scrutinee, material, branches_count)@, handed on as @(root, selection)@.
pcaseConstantSelection :: Term s (PData :--> PData :--> PInteger :--> (PByteString :--> PData :--> r) :--> r)
pcaseConstantSelection = phoistAcyclic $ plam $ \scrutinee material branchesCount k ->
  pconstr scrutinee $ \si sfs ->
    pcaseInt
      si
      [ pdirectCaseConstant # pat 0 sfs # branchesCount # k
      , pats [0, 1, 2] sfs $ \case
          [typeCborD, payload, memD] ->
            plet (pasByteStr # typeCborD) $ \typeCbor ->
              plet (pasInt # memD) $ \mem ->
                plet (phashBlobChunkChecked # typeCbor) $ \typeRoot ->
                  pstrict (pconstantRootWithTypeRoot True typeRoot payload mem) $ \root ->
                    k # root # psemanticCaseConstantWith typeCbor typeRoot payload mem material branchesCount
          _ -> perror
      ]
