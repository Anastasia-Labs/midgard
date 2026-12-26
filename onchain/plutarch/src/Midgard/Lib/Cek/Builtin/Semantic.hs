{- | Semantic builtin verification for Data, pair, list, and semantic failure
arms of @onchain/aiken/lib/midgard/cek-builtin-v1.ak@ (final slice 5 of 5,
K145 — completes 100% of @cek-builtin-v1.ak@):

* semantic chooseData and pair verifiers: @verify_semantic_choose_data_v1@
  (:709), @verify_semantic_pair_v1@ (:2370);
* semantic Data verifiers: @verify_semantic_unconstr_data_v1@ (:1435),
  @verify_semantic_unlist_data_v1@ (:1543), @verify_semantic_data_leaf_v1@
  (:1567), @verify_semantic_mklist_data_v1@ (:1614),
  @verify_semantic_mkconstr_data_v1@ (:1637), @verify_semantic_data_v1@ (:1691),
  @verify_semantic_data_construct@ (:4749), @verify_semantic_data_scalar@
  (:4766), @verify_semantic_data_misc@ (:4819);
* semantic list verifiers: @verify_semantic_list_v1@ (:2476),
  @verify_semantic_list_construct@ (:4893), @verify_semantic_list_select@
  (:4952);
* semantic failure and top-level verifiers: @verify_semantic_builtin_v1@
  (:3349), @verify_semantic_builtin_failure_v1@ (:3373),
  @constr_data_index_fails_v1@ (:3395),
  @verify_single_source_semantic_failure_v1@ (:3421),
  @verify_semantic_failure_material@ (:5022).

Reuses K141–K144 ("Midgard.Lib.Cek.Builtin", "Midgard.Lib.Cek.Builtin.Scalar",
"Midgard.Lib.Cek.Builtin.Semantic.Core", "Midgard.Lib.CekData") without
duplicating any earlier helper.

Every function takes values a fraud-proof script read from a redeemer or datum,
so each keeps every check of its Aiken function on values of the Aiken types.
On @Data@ of another shape the port reads the fields it uses by position and
ignores the rest.

Static result types compare canonical type CBOR bytes directly via
'presultIsSemanticConstantCbor', avoiding @pencodeConstantType@ and
@equalsData@. List element type CBOR in @mkCons@, @headList@ and @tailList@ is
sliced directly from the validated @9f 05 <elem> ff@ source type CBOR. Boolean
and empty-list @DataSummaryV1@ records (@falseDataSummary@, @trueDataSummary@,
@emptyListDataSummary@) are precomputed at compile time.
@verify_semantic_failure_material@ shares the exact hoisted implementation of
@verify_single_source_semantic_failure_v1@, and @verify_semantic_data_v1@ /
@verify_semantic_list_v1@ delegate to the split verifiers without duplicating
their bodies.
-}
module Midgard.Lib.Cek.Builtin.Semantic (
  -- * Precomputed summary constants
  falseDataSummary,
  trueDataSummary,
  emptyListDataSummary,

  -- * Semantic Data helpers and verifiers
  pverifySemanticChooseData,
  pverifySemanticChooseOrTraceCompacted,
  pverifySemanticUnconstrData,
  pverifySemanticMkConstrData,
  pverifySemanticDataConstruct,
  pverifySemanticDataScalar,
  pverifySemanticDataScalarOrValueCompacted,
  pverifySemanticDataMisc,
  pverifySemanticData,

  -- * Semantic pair and list verifiers
  pverifySemanticPair,
  pverifySemanticPairCompacted,
  pverifySemanticListConstruct,
  pverifySemanticListConstructCompacted,
  pverifySemanticListSelect,
  pverifySemanticListSelectOrArrayCompacted,
  pverifySemanticList,

  -- * Semantic failure and top-level verifiers
  pconstrDataIndexFails,
  pverifySingleSourceSemanticFailure,
  pverifySemanticFailureMaterial,
  pverifySemanticFailureMaterialV2,
  pverifySemanticBuiltin,
  pverifySemanticBuiltinFailure,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Midgard.Lib.Cek.Builtin (pinteger, punit)
import Midgard.Lib.Cek.Builtin.Scalar (
  pcanonicalIntegerLeaf,
  poutsideSignedBound,
  ppowerOf256,
  pproofBoundedBlobRoot,
  presultIsSelected,
  ptopNodeMatches,
 )
import Midgard.Lib.Cek.Builtin.Semantic.Core (
  pdataConstantSummary,
  pdataConstantSummaryWith,
  pdataSequenceFromListNode,
  pemptySemanticMaterial,
  pexactListSummaryForNode,
  pexactPairSummaryForNode,
  plistConstantSequence,
  plistDataConstantSequenceCompacted,
  plistItemSummaryMemoryIsBound,
  poutsideConstrIndex,
  presultIsSemanticConstantWith,
  presultIsSemanticConstantCbor,
  presultIsSemanticConstantCborWith,
  psameSummary,
  psemanticConstantPartsWithCbor,
  psemanticConstantPartsWithCborWith,
  psemanticListHeadAndTailWith,
  psemanticListSourceWith,
  psemanticPairComponentsWith,
 )
import Midgard.Lib.Cek.Constant (
  booleanType,
  byteStringType,
  dataType,
  integerType,
  pdecodeConstantPayload,
  pdecodeConstantType,
  stringType,
 )
import Midgard.Lib.CekData (
  emptyDataListRoot,
  pboundedBlobRoot,
  pemptyDataListSummary,
  phashDataNode,
  pintegerDataSummary,
  pintegerMemory,
  plargeConstrDataSummary,
  plistDataSummary,
  pprependDataListSummary,
  psmallConstrDataSummary,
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
  pinvert,
  pnonEmpty,
  pnoMore,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- Compile-time constants and local helpers --------------------------------------

listDataType, pairDataDataType, pairIntListDataType, listPairDataDataType :: ByteString
listDataType = "\x9f\x05\x08\xff"
pairDataDataType = "\x9f\x06\x08\x08\xff"
pairIntListDataType = "\x9f\x06\x00\x05\x08\xff"
listPairDataDataType = "\x9f\x05\x06\x08\x08\xff"

valueType, blsG1Type, blsG2Type :: ByteString
valueType = "\x9f\x0d\xff"
blsG1Type = "\x9f\x09\xff"
blsG2Type = "\x9f\x0a\xff"

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

boolSummaryData :: Word8 -> PD.Data
boolSummaryData tag =
  PD.Constr
    0
    [ PD.B (blake ("MidgardCekDataNodeV1\x86\x00" <> BS.singleton tag <> "\x00\x58\x20" <> emptyDataListRoot <> "\x03\x04"))
    , PD.I 3
    , PD.I 4
    ]

falseDataSummary, trueDataSummary, emptyListDataSummary :: PD.Data
falseDataSummary = boolSummaryData 0
trueDataSummary = boolSummaryData 1
emptyListDataSummary =
  PD.Constr
    0
    [ PD.B (blake ("MidgardCekDataNodeV1\x85\x03\x00\x58\x20" <> emptyDataListRoot <> "\x01\x04"))
    , PD.I 1
    , PD.I 4
    ]

pnone :: Term s PData
pnone = pconstant (PD.Constr 1 [])

pstrict :: Term s a -> (Term s a -> Term s b) -> Term s b
pstrict x f = plam f # x

pargs1 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s r) -> Term s r
pargs1 xs k = pnonEmpty xs $ \a r -> pnoMore r (k a)

pargs2 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s r) -> Term s r
pargs2 xs k = pnonEmpty xs $ \a r1 -> pnonEmpty r1 $ \b r2 -> pnoMore r2 (k a b)

pargs3 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s PData -> Term s r) -> Term s r
pargs3 xs k = pnonEmpty xs $ \a r1 -> pnonEmpty r1 $ \b r2 -> pnonEmpty r2 $ \c r3 -> pnoMore r3 (k a b c)

-- | Inline empty-material check using 'pnoMore' (zero new builtins or top-level hoists).
withEmptyMat :: Term s PData -> Term s r -> Term s r
withEmptyMat witness rest =
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dn, ln, pn, sp] ->
      pnoMore (pasList # dn) $
        pnoMore (pasList # ln) $
          pnoMore (pasList # pn) $
            pnoMore (pasList # sp) rest
    _ -> perror

-- | Canonical @type_cbor@ of an already-validated @ConstantValue@ or @SemanticConstantValue@.
pvalueTypeCborWith :: Bool -> Term s PData -> Term s PByteString
pvalueTypeCborWith compactedOnly v =
  if compactedOnly
    then pasByteStr # pat 0 (pconstrFields v)
    else
      pconstr v $ \i fs ->
        pif (i #== 0) (pasByteStr # pat 0 (pconstrFields (pat 0 fs))) (pasByteStr # pat 0 fs)

-- | Slices canonical element @type_cbor@ from canonical @ListConstant@ @type_cbor@ (@9f 05 <elem> ff@).
plistElemCbor :: Term s PByteString -> Term s PByteString
plistElemCbor typeCbor = pconsByte # 0x9f # (psliceBS # 2 # (plengthBS # typeCbor - 2) # typeCbor)

-- | Extracts @(payload_cbor_length, memory)@ from @Option<DataListNodeV1>@, or @(0, 0)@ for @None@.
plistSummaryTotals :: Term s PData -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
plistSummaryTotals opt k =
  pconstr opt $ \tag fs ->
    pcaseInt
      tag
      [ pats [5, 6] (pconstrFields (pat 0 fs)) $ \case
          [pclD, mD] -> k (pasInt # pclD) (pasInt # mD)
          _ -> perror
      , k 0 0
      ]

-- Semantic chooseData -----------------------------------------------------------

-- | @verify_semantic_choose_data_v1(arguments, result, witness)@.
pverifySemanticChooseDataWith :: Bool -> Term s (PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticChooseDataWith compactedOnly = phoistAcyclic $ plam $ \args result witness ->
  pnonEmpty args $ \source r1 ->
    pnonEmpty r1 $ \whenConstr r2 ->
      pnonEmpty r2 $ \whenMap r3 ->
        pnonEmpty r3 $ \whenList r4 ->
          pnonEmpty r4 $ \whenInteger r5 ->
            pnonEmpty r5 $ \whenBytes r6 ->
              pnoMore r6 $
                pats [0, 1, 2, 3] (pconstrFields witness) $ \case
                  [dnD, lnD, pnD, spD] ->
                    pnonEmpty (pasList # dnD) $ \node rdn ->
                      pnoMore rdn $
                        pnoMore (pasList # spD) $
                          plet (pexactListSummaryForNode # node # (pasList # lnD)) $ \listSum ->
                            plet (pexactPairSummaryForNode # node # (pasList # pnD)) $ \pairSum ->
                              pguard (ptopNodeMatches # (pdataConstantSummaryWith compactedOnly # source) # node # listSum # pairSum) $
                                plet
                                  ( pconstr node $ \nt _ ->
                                      pcaseInt
                                        nt
                                        [ whenConstr -- 0: ConstrSmallData
                                        , whenConstr -- 1: ConstrLargeData
                                        , whenMap -- 2: MapData
                                        , whenList -- 3: ListData
                                        , whenInteger -- 4: IntegerData
                                        , whenBytes -- 5: BytesData
                                        ]
                                  )
                                  (\selected -> presultIsSelected # result # selected)
                  _ -> perror

pverifySemanticChooseData :: Term s (PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticChooseData = pverifySemanticChooseDataWith False

{- | Validator verifier for @cek_core_semantic_choose.main@: @chooseData@
(tag 36, unpacking @node@ once rather than three times) and O(1) semantic
@trace@ (tag 28, accepting arbitrarily large compacted @StringConstant@
messages with empty material).
-}
pverifySemanticChooseOrTraceCompacted :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticChooseOrTraceCompacted = phoistAcyclic $ plam $ \tag args result witness ->
  pif
    (tag #== 36)
    ( pnonEmpty args $ \source r1 ->
        pnonEmpty r1 $ \whenConstr r2 ->
          pnonEmpty r2 $ \whenMap r3 ->
            pnonEmpty r3 $ \whenList r4 ->
              pnonEmpty r4 $ \whenInteger r5 ->
                pnonEmpty r5 $ \whenBytes r6 ->
                  pnoMore r6 $
                    pats [0, 1, 2, 3] (pconstrFields witness) $ \case
                      [dnD, lnD, pnD, spD] ->
                        pnonEmpty (pasList # dnD) $ \node rdn ->
                          pnoMore rdn $
                            pnoMore (pasList # spD) $
                              plet (pasList # lnD) $ \ln ->
                                plet (pasList # pnD) $ \pn ->
                                  plet
                                    ( plam $ \cnt xs ->
                                        pif (cnt #== 0) (pnoMore xs pnone) (pnonEmpty xs $ \s r -> pnoMore r (pconstrOf 0 [s]))
                                    )
                                    $ \exactOpt ->
                                      plet
                                        ( plam $ \listSum pairSum selected ->
                                            pguard (ptopNodeMatches # (pdataConstantSummaryWith True # source) # node # listSum # pairSum) $
                                              presultIsSelected # result # selected
                                        )
                                        $ \finish ->
                                          pconstr node $ \nt nfs ->
                                            pcaseInt
                                              nt
                                              [ finish # (exactOpt # (pasInt # pat 1 nfs) # ln) # (pnoMore pn pnone) # whenConstr
                                              , finish # (exactOpt # (pasInt # pat 3 nfs) # ln) # (pnoMore pn pnone) # whenConstr
                                              , finish # (pnoMore ln pnone) # (exactOpt # (pasInt # pat 0 nfs) # pn) # whenMap
                                              , finish # (exactOpt # (pasInt # pat 0 nfs) # ln) # (pnoMore pn pnone) # whenList
                                              , finish # (pnoMore ln pnone) # (pnoMore pn pnone) # whenInteger
                                              , finish # (pnoMore ln pnone) # (pnoMore pn pnone) # whenBytes
                                              ]
                      _ -> perror
    )
    $ pguard (tag #== 28)
    $ pargs2 args
    $ \msg selected ->
      withEmptyMat witness $
        pconstr msg $ \mi mfs ->
          pguard (mi #== 1) $
            pats [0, 1, 2] mfs $ \case
              [tcD, payload, mD] ->
                pats [0, 1, 2] (pconstrFields payload) $ \case
                  [rD, clD, smD] ->
                    plengthBS # (pasByteStr # rD) #== 32
                      #&& 0 #<= pasInt # clD
                      #&& 0 #<= pasInt # smD
                      #&& 0 #<= pasInt # mD
                      #&& pasByteStr # tcD #== pconstant stringType
                      #&& presultIsSelected # result # selected
                  _ -> perror
              _ -> perror

-- Semantic Data verifiers -------------------------------------------------------

-- | @verify_semantic_unconstr_data_v1(source, result, witness)@.
pverifySemanticUnconstrData :: Term s (PData :--> PData :--> PData :--> PBool)
pverifySemanticUnconstrData = phoistAcyclic $ plam $ \source result witness ->
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnonEmpty (pasList # dnD) $ \node rdn ->
        pnoMore rdn $
          pnoMore (pasList # pnD) $
            plet (pdataConstantSummary # source) $ \sourceSum ->
              plet (pexactListSummaryForNode # node # (pasList # lnD)) $ \listSum ->
                pguard (ptopNodeMatches # sourceSum # node # listSum # pnone) $
                  plet
                    ( plam $ \ctor ctorRoot fieldsCountD fieldsRootD ->
                        plistSummaryTotals listSum $ \pcl fieldsMem ->
                          plet (pconstrOf 0 [fieldsRootD, fieldsCountD, pI pcl, pI fieldsMem]) $ \fieldsSeq ->
                            plet (pintegerDataSummary # ctor # ctorRoot) $ \ctorSum ->
                              plet (plistDataSummary # fieldsSeq) $ \fieldsSum ->
                                plet
                                  ( psmallConstrDataSummary
                                      # 0
                                      # (pprependDataListSummary # ctorSum # (pprependDataListSummary # fieldsSum # pemptyDataListSummary))
                                  )
                                  $ \pairPayload ->
                                    presultIsSemanticConstantCbor
                                      # result
                                      # pconstant pairIntListDataType
                                      # pairPayload
                                      # (pasInt # pat 2 (pconstrFields ctorSum) - 4 + fieldsMem)
                    )
                    $ \finish ->
                      pconstr node $ \nt nfs ->
                        pcaseInt
                          nt
                          [ pnoMore (pasList # spD) $ -- 0: ConstrSmallData
                              pats [0, 1, 2] nfs $ \case
                                [ctorD, fcD, frD] ->
                                  plet (pasInt # ctorD) $ \ctor ->
                                    finish # ctor # (pboundedBlobRoot # (pserialiseData # pI ctor)) # fcD # frD
                                _ -> perror
                          , pnonEmpty (pasList # spD) $ \rawCtorD rsp -> -- 1: ConstrLargeData
                              pnoMore rsp $
                                pats [0, 1, 2, 3, 4] nfs $ \case
                                  [cRootD, cLenD, cMemD, fcD, frD] ->
                                    plet (pasByteStr # rawCtorD) $ \rawCtor ->
                                      plet (pasByteStr # cRootD) $ \cRoot ->
                                        pguard
                                          ( cRoot #== pproofBoundedBlobRoot # rawCtor
                                              #&& pasInt # cLenD #== plengthBS # rawCtor
                                          )
                                          $ plet (pasInt # (pdecodeConstantPayload # rawCtor))
                                          $ \ctor ->
                                            pguard
                                              ( 127 #< ctor
                                                  #&& pasInt # cMemD #== 4 + pintegerMemory # ctor
                                              )
                                              $ finish # ctor # cRoot # fcD # frD
                                  _ -> perror
                          ]
    _ -> perror

-- | @verify_semantic_unlist_data_v1(source, result, witness)@.
pverifySemanticUnlistDataWith :: Bool -> Term s (PData :--> PData :--> PData :--> PBool)
pverifySemanticUnlistDataWith compactedOnly = phoistAcyclic $ plam $ \source result witness ->
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnonEmpty (pasList # dnD) $ \node rdn ->
        pnoMore rdn $
          pnoMore (pasList # pnD) $
            pnoMore (pasList # spD) $
              plet (pexactListSummaryForNode # node # (pasList # lnD)) $ \firstOpt ->
                plet (pdataConstantSummaryWith compactedOnly # source) $ \summary ->
                  pguard (ptopNodeMatches # summary # node # firstOpt # pnone) $
                    plet (pdataSequenceFromListNode # node) $ \seqSum ->
                      presultIsSemanticConstantCborWith compactedOnly
                        # result
                        # pconstant listDataType
                        # summary
                        # (pasInt # pat 3 (pconstrFields seqSum))
    _ -> perror

{- | @verify_semantic_data_leaf_v1(value, scalar_type, into_data, result, witness)@,
specialised to canonical scalar @type_cbor@ (@integerType@ or @byteStringType@)
and expected @DataNodeV1@ constructor tag (@4@ for @IntegerData@, @5@ for @BytesData@).
-}
pverifySemanticDataLeafWith :: Bool -> Term s (PData :--> PByteString :--> PInteger :--> PBool :--> PData :--> PData :--> PBool)
pverifySemanticDataLeafWith compactedOnly = phoistAcyclic $ plam $ \value scalarTypeCbor expectedNodeTag intoData result witness ->
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnonEmpty (pasList # dnD) $ \node rdn ->
        pnoMore rdn $
          pnoMore (pasList # lnD) $
            pnoMore (pasList # pnD) $
              pnoMore (pasList # spD) $
                let body typeCbor payload mem =
                      pguard
                        ( ptopNodeMatches # payload # node # pnone # pnone
                            #&& pconstr node (\nt _ -> nt #== expectedNodeTag)
                        )
                        $ plet (pasInt # pat 2 (pconstrFields payload))
                        $ \payloadMem ->
                          pif
                            intoData
                            ( typeCbor #== scalarTypeCbor
                                #&& mem #== payloadMem - 4
                                #&& presultIsSemanticConstantCborWith compactedOnly # result # pconstant dataType # payload # payloadMem
                            )
                            ( typeCbor #== pconstant dataType
                                #&& mem #== payloadMem
                                #&& presultIsSemanticConstantCborWith compactedOnly # result # scalarTypeCbor # payload # (payloadMem - 4)
                            )
                 in if compactedOnly
                      then
                        pconstr value $ \vi vfs ->
                          pguard (vi #== 1) $
                            pats [0, 1, 2] vfs $ \case
                              [tcD, payload, mD] ->
                                plet (pasInt # mD) $ \mem ->
                                  pats [0, 1, 2] (pconstrFields payload) $ \case
                                    [rD, clD, smD] ->
                                      pguard (plengthBS # (pasByteStr # rD) #== 32 #&& 0 #<= pasInt # clD #&& 0 #<= pasInt # smD #&& 0 #<= mem) $
                                        body (pasByteStr # tcD) payload mem
                                    _ -> perror
                              _ -> perror
                      else
                        psemanticConstantPartsWithCbor # value # plam (\typeCbor _ payload mem -> body typeCbor payload mem)
    _ -> perror

-- | @verify_semantic_mklist_data_v1(items, result, witness)@.
pverifySemanticMkListDataWith :: Bool -> Term s (PData :--> PData :--> PData :--> PBool)
pverifySemanticMkListDataWith compactedOnly = phoistAcyclic $ plam $ \items result witness ->
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnonEmpty (pasList # dnD) $ \node rdn ->
        pnoMore rdn $
          pnoMore (pasList # pnD) $
            pnoMore (pasList # spD) $
              plet (pexactListSummaryForNode # node # (pasList # lnD)) $ \firstOpt ->
                plet
                  ( if compactedOnly
                      then plistDataConstantSequenceCompacted # items # node # firstOpt
                      else plistConstantSequence # items # pconstant (PD.Constr 7 []) # node # firstOpt
                  )
                  $ \seqSum ->
                    presultIsSemanticConstantCborWith compactedOnly
                      # result
                      # pconstant dataType
                      # (plistDataSummary # seqSum)
                      # (4 + pasInt # pat 3 (pconstrFields seqSum))
    _ -> perror

-- | @verify_semantic_mkconstr_data_v1(index, fields_value, result, witness)@.
pverifySemanticMkConstrData :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifySemanticMkConstrData = phoistAcyclic $ plam $ \index fieldsValue result witness ->
  pats [0, 1, 2, 3] (pconstrFields witness) $ \case
    [dnD, lnD, pnD, spD] ->
      pnoMore (pasList # pnD) $
        plet
          ( plam $ \ctor fieldsNode ->
              pguard (pinvert (poutsideConstrIndex # ctor)) $
                plet (pexactListSummaryForNode # fieldsNode # (pasList # lnD)) $ \firstOpt ->
                  plet (plistConstantSequence # fieldsValue # pconstant (PD.Constr 7 []) # fieldsNode # firstOpt) $ \fields ->
                    plet
                      ( pif
                          (ctor #<= 127)
                          (psmallConstrDataSummary # ctor # fields)
                          (plargeConstrDataSummary # ctor # (pboundedBlobRoot # (pserialiseData # pI ctor)) # fields)
                      )
                      $ \summary ->
                        presultIsSemanticConstantCbor
                          # result
                          # pconstant dataType
                          # summary
                          # (pasInt # pat 2 (pconstrFields summary))
          )
          $ \finish ->
            pconstr index $ \ii _ ->
              pcaseInt
                ii
                [ pnonEmpty (pasList # dnD) $ \fieldsNode rdn -> -- 0: ConstantValue
                    pnoMore rdn $
                      pnoMore (pasList # spD) $
                        finish # (pinteger # index) # fieldsNode
                , pnonEmpty (pasList # dnD) $ \indexNode rdn1 -> -- 1: SemanticConstantValue
                    pnonEmpty rdn1 $ \fieldsNode rdn2 ->
                      pnoMore rdn2 $
                        pnonEmpty (pasList # spD) $ \rawIdxD rsp ->
                          pnoMore rsp $
                            psemanticConstantPartsWithCbor # index # plam
                              ( \typeCbor _ payload mem ->
                                  pguard (typeCbor #== pconstant integerType) $
                                    plet (pcanonicalIntegerLeaf # payload # indexNode # (pasByteStr # rawIdxD)) $ \ctor ->
                                      pguard (mem #== pasInt # pat 2 (pconstrFields payload) - 4) $
                                        finish # ctor # fieldsNode
                              )
                ]
    _ -> perror

-- | @verify_semantic_data_construct(tag, arguments, result, witness)@ (tags 37, 42).
pverifySemanticDataConstruct :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticDataConstruct = phoistAcyclic $ plam $ \tag args result witness ->
  pif
    (tag #== 37)
    (pargs2 args $ \index fields -> pverifySemanticMkConstrData # index # fields # result # witness)
    $ pif
      (tag #== 42)
      (pargs1 args $ \source -> pverifySemanticUnconstrData # source # result # witness)
      (pconstant False)

-- | @verify_semantic_data_scalar(tag, arguments, result, witness)@ (tags 39, 40, 41, 44, 45, 46).
pverifySemanticDataScalarWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticDataScalarWith compactedOnly = phoistAcyclic $ plam $ \tag args result witness ->
  let mkList = pverifySemanticMkListDataWith compactedOnly
      dataLeaf = pverifySemanticDataLeafWith compactedOnly
      unlistData = pverifySemanticUnlistDataWith compactedOnly
   in pif
        (tag #== 39)
        (pargs1 args $ \items -> mkList # items # result # witness)
        $ pif
          (tag #== 40)
          (pargs1 args $ \intV -> dataLeaf # intV # pconstant integerType # 4 # pconstant True # result # witness)
          $ pif
            (tag #== 41)
            (pargs1 args $ \bytesV -> dataLeaf # bytesV # pconstant byteStringType # 5 # pconstant True # result # witness)
            $ pif
              (tag #== 44)
              (pargs1 args $ \source -> unlistData # source # result # witness)
              $ pif
                (tag #== 45)
                (pargs1 args $ \source -> dataLeaf # source # pconstant integerType # 4 # pconstant False # result # witness)
                $ pif
                  (tag #== 46)
                  (pargs1 args $ \source -> dataLeaf # source # pconstant byteStringType # 5 # pconstant False # result # witness)
                  (pconstant False)

pverifySemanticDataScalar :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticDataScalar = pverifySemanticDataScalarWith False

{- | Validator verifier for @cek_core_semantic_data_scalar.main@: tags
@39, 40, 41, 44, 45, 46@ plus O(1) semantic @valueData@ (tag 98, casting a
compacted @ValueConstant@ to @DataConstant@ with identical @DataSummaryV1@ and
@result.memory == payload.memory@).
-}
pverifySemanticDataScalarOrValueCompacted :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticDataScalarOrValueCompacted = phoistAcyclic $ plam $ \tag args result witness ->
  let mkList = pverifySemanticMkListDataWith True
      dataLeaf = pverifySemanticDataLeafWith True
      unlistData = pverifySemanticUnlistDataWith True
   in pif
        (tag #== 39)
        (pargs1 args $ \items -> mkList # items # result # witness)
        $ pif
          (tag #== 40)
          (pargs1 args $ \intV -> dataLeaf # intV # pconstant integerType # 4 # pconstant True # result # witness)
          $ pif
            (tag #== 41)
            (pargs1 args $ \bytesV -> dataLeaf # bytesV # pconstant byteStringType # 5 # pconstant True # result # witness)
            $ pif
              (tag #== 44)
              (pargs1 args $ \source -> unlistData # source # result # witness)
              $ pif
                (tag #== 45)
                (pargs1 args $ \source -> dataLeaf # source # pconstant integerType # 4 # pconstant False # result # witness)
                $ pif
                  (tag #== 46)
                  (pargs1 args $ \source -> dataLeaf # source # pconstant byteStringType # 5 # pconstant False # result # witness)
                  $ pif
                    (tag #== 98)
                    ( pargs1 args $ \source ->
                        withEmptyMat witness $
                          pconstr source $ \vi vfs ->
                            pguard (vi #== 1) $
                              pats [0, 1, 2] vfs $ \case
                                [tcD, payload, mD] ->
                                  pats [0, 1, 2] (pconstrFields payload) $ \case
                                    [rD, clD, smD] ->
                                      plet (pasInt # smD) $ \payloadMem ->
                                        plengthBS # (pasByteStr # rD) #== 32
                                          #&& 0 #<= pasInt # clD
                                          #&& 0 #<= payloadMem
                                          #&& 0 #<= pasInt # mD
                                          #&& pasByteStr # tcD #== pconstant valueType
                                          #&& presultIsSemanticConstantCborWith True # result # pconstant dataType # payload # payloadMem
                                    _ -> perror
                                _ -> perror
                    )
                    (pconstant False)

-- | @verify_semantic_data_misc(tag, arguments, result, witness)@ (tags 47..50).
pverifySemanticDataMisc :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticDataMisc = phoistAcyclic $ plam $ \tag args result witness ->
  pif
    (tag #== 47)
    ( pargs2 args $ \left right ->
        pguard (pemptySemanticMaterial # witness) $
          presultIsSemanticConstantCbor
            # result
            # pconstant booleanType
            # pif
              (psameSummary # (pdataConstantSummary # left) # (pdataConstantSummary # right))
              (pconstant trueDataSummary)
              (pconstant falseDataSummary)
            # 1
    )
    $ pif
      (tag #== 48)
      ( pargs2 args $ \first second ->
          pguard (pemptySemanticMaterial # witness) $
            plet (pdataConstantSummary # first) $ \firstSum ->
              plet (pdataConstantSummary # second) $ \secondSum ->
                presultIsSemanticConstantCbor
                  # result
                  # pconstant pairDataDataType
                  # ( psmallConstrDataSummary
                        # 0
                        # (pprependDataListSummary # firstSum # (pprependDataListSummary # secondSum # pemptyDataListSummary))
                    )
                  # (pasInt # pat 2 (pconstrFields firstSum) + pasInt # pat 2 (pconstrFields secondSum))
      )
      $ pif
        (tag #== 49 #|| tag #== 50)
        ( pargs1 args $ \unitVal ->
            pguard (pemptySemanticMaterial # witness) $
              pevaluated (punit # unitVal) $
                presultIsSemanticConstantCbor
                  # result
                  # pif (tag #== 49) (pconstant listDataType) (pconstant listPairDataDataType)
                  # pconstant emptyListDataSummary
                  # 0
        )
        (pconstant False)

-- | @verify_semantic_data_v1(tag, arguments, result, witness)@ (tags 37, 39..42, 44..50).
pverifySemanticData :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticData = phoistAcyclic $ plam $ \tag args result witness ->
  pif
    (tag #== 37 #|| tag #== 42)
    (pverifySemanticDataConstruct # tag # args # result # witness)
    $ pif
      (47 #<= tag)
      (pverifySemanticDataMisc # tag # args # result # witness)
      (pverifySemanticDataScalar # tag # args # result # witness)

-- Semantic pair and list verifiers ----------------------------------------------

-- | @verify_semantic_pair_v1(tag, arguments, result, witness)@ (tags 29, 30).
pverifySemanticPairWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticPairWith compactedOnly = phoistAcyclic $ plam $ \tag args result witness ->
  pargs1 args $ \source ->
    psemanticPairComponentsWith compactedOnly # source # witness # plam
      ( \firstType secondType firstSum firstMem secondSum secondMem ->
          pif
            (tag #== 29)
            (presultIsSemanticConstantWith compactedOnly # result # firstType # firstSum # firstMem)
            $ pguard (tag #== 30)
            $ presultIsSemanticConstantWith compactedOnly # result # secondType # secondSum # secondMem
      )

pverifySemanticPair :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticPair = pverifySemanticPairWith False

pverifySemanticPairCompacted :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticPairCompacted = pverifySemanticPairWith True

-- | @verify_semantic_list_construct(tag, arguments, result, witness)@ (tags 31, 32, 35).
-- When @compactedOnly@ is @True@ (live validator @cek_core_semantic_list_construct@),
-- @source@ and @item@ are already Blake2b-256 bound @SemanticConstantValue@s from
-- @cek_core_builtin_roots@, so @chooseList@ (31), @mkCons@ (32), and @nullList@ (35)
-- all run in O(1) over arbitrary nested element types (@List<String>@, @List<List<T>>@,
-- @List<BlsG1|BlsG2|BlsML>@, @List<Array<T>>@, @List<Value>@, @List<Pair<A, B>>@)
-- without invoking 'pconstantMemoryFromPayloadNode'.
pverifySemanticListConstructWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticListConstructWith compactedOnly = phoistAcyclic $ plam $ \tag args result witness ->
  let withCompactedList source node firstOpt k =
        pconstr source $ \si sfs ->
          pguard (si #== 1) $
            pats [0, 1, 2] sfs $ \case
              [tcD, payload, mD] ->
                plet (pasByteStr # tcD) $ \srcTc ->
                  plet (pasInt # mD) $ \srcMem ->
                    pconstr node $ \nt nfs ->
                      pguard
                        ( nt #== 3
                            #&& pbyteAt srcTc 1 #== 5
                            #&& 0 #<= srcMem
                            #&& ptopNodeMatches # payload # node # firstOpt # pnone
                        )
                        $ plet (pasInt # pat 0 nfs)
                        $ \itemsCount ->
                          pguard (itemsCount #/= 0 #|| srcMem #== 0) $
                            k srcTc itemsCount srcMem
              _ -> perror
   in pif
        (tag #== 31 #|| tag #== 35)
        ( pnonEmpty args $ \source branches ->
            pats [0, 1, 2, 3] (pconstrFields witness) $ \case
              [dnD, lnD, pnD, spD] ->
                pnonEmpty (pasList # dnD) $ \node rdn ->
                  pnoMore rdn $
                    pnoMore (pasList # pnD) $
                      pnoMore (pasList # spD) $
                        plet (pexactListSummaryForNode # node # (pasList # lnD)) $ \firstOpt ->
                          let finish isNil =
                                pif
                                  (tag #== 31)
                                  ( pargs2 branches $ \whenEmpty whenNonEmpty ->
                                      presultIsSelected # result # pif isNil whenEmpty whenNonEmpty
                                  )
                                  ( pnoMore branches $
                                      presultIsSemanticConstantCborWith compactedOnly
                                        # result
                                        # pconstant booleanType
                                        # pif isNil (pconstant trueDataSummary) (pconstant falseDataSummary)
                                        # 1
                                  )
                           in if compactedOnly
                                then withCompactedList source node firstOpt $ \_ itemsCount _ -> finish (itemsCount #== 0)
                                else
                                  psemanticListSourceWith False # source # node # firstOpt # plam
                                    (\_ seqSum _ -> finish (pasInt # pat 1 (pconstrFields seqSum) #== 0))
              _ -> perror
        )
        $ pif
          (tag #== 32)
          ( pargs2 args $ \item source ->
              pats [0, 1, 2, 3] (pconstrFields witness) $ \case
                [dnD, lnD, pnD, spD] ->
                  pnonEmpty (pasList # dnD) $ \node rdn ->
                    pnoMore rdn $
                      pnoMore (pasList # pnD) $
                        pnoMore (pasList # spD) $
                          plet (pexactListSummaryForNode # node # (pasList # lnD)) $ \firstOpt ->
                            if compactedOnly
                              then
                                withCompactedList source node firstOpt $ \sourceTypeCbor _ srcMem ->
                                  pconstr item $ \ii ifs ->
                                    pguard (ii #== 1) $
                                      pats [0, 1, 2] ifs $ \case
                                        [itemTcD, itemPayload, itemMemD] ->
                                          plet (pasInt # itemMemD) $ \itemMem ->
                                            pguard (pasByteStr # itemTcD #== plistElemCbor sourceTypeCbor #&& 0 #<= itemMem) $
                                              plet (pprependDataListSummary # itemPayload # (pdataSequenceFromListNode # node)) $ \newSeq ->
                                                presultIsSemanticConstantCborWith True
                                                  # result
                                                  # sourceTypeCbor
                                                  # (plistDataSummary # newSeq)
                                                  # (itemMem + srcMem)
                                        _ -> perror
                              else
                                psemanticListSourceWith False # source # node # firstOpt # plam
                                  ( \element seqSum srcMem ->
                                      plet (pvalueTypeCborWith False source) $ \sourceTypeCbor ->
                                        psemanticConstantPartsWithCborWith False # item # plam
                                          ( \itemTypeCbor _ itemPayload itemMem ->
                                              pguard (itemTypeCbor #== plistElemCbor sourceTypeCbor) $
                                                plet (pprependDataListSummary # itemPayload # seqSum) $ \newSeq ->
                                                  plistItemSummaryMemoryIsBound # item # element # itemPayload # itemMem
                                                    #&& presultIsSemanticConstantCborWith False
                                                      # result
                                                      # sourceTypeCbor
                                                      # (plistDataSummary # newSeq)
                                                      # (itemMem + srcMem)
                                          )
                                  )
                _ -> perror
          )
          (pconstant False)

pverifySemanticListConstruct :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticListConstruct = pverifySemanticListConstructWith False

pverifySemanticListConstructCompacted :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticListConstructCompacted = pverifySemanticListConstructWith True

-- | @verify_semantic_list_select(tag, arguments, result, witness)@ (tags 33, 34).
pverifySemanticListSelectWith :: Bool -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticListSelectWith compactedOnly = phoistAcyclic $ plam $ \tag args result witness ->
  pif
    (tag #== 33 #|| tag #== 34)
    ( pargs1 args $ \source ->
        psemanticListHeadAndTailWith compactedOnly # source # witness # plam
          ( \_ headSum headMem tailSeq tailMem ->
              plet (pvalueTypeCborWith compactedOnly source) $ \sourceTypeCbor ->
                pif
                  (tag #== 33)
                  (presultIsSemanticConstantCborWith compactedOnly # result # plistElemCbor sourceTypeCbor # headSum # headMem)
                  (presultIsSemanticConstantCborWith compactedOnly # result # sourceTypeCbor # (plistDataSummary # tailSeq) # tailMem)
          )
    )
    (pconstant False)

pverifySemanticListSelect :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticListSelect = pverifySemanticListSelectWith False

{- | Validator verifier for @cek_core_semantic_list_select.main@: @headList@
(33) and @tailList@ (34) first (zero extra cost on existing tags), plus O(1)
semantic @lengthOfArray@ (89) and @listToArray@ (90) on arbitrarily large
compacted arrays and lists of any element type.
-}
pverifySemanticListSelectOrArrayCompacted :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticListSelectOrArrayCompacted = phoistAcyclic $ plam $ \tag args result witness ->
  pif
    (tag #== 33 #|| tag #== 34)
    ( pargs1 args $ \source ->
        psemanticListHeadAndTailWith True # source # witness # plam
          ( \_ headSum headMem tailSeq tailMem ->
              plet (pvalueTypeCborWith True source) $ \sourceTypeCbor ->
                pif
                  (tag #== 33)
                  (presultIsSemanticConstantCborWith True # result # plistElemCbor sourceTypeCbor # headSum # headMem)
                  (presultIsSemanticConstantCborWith True # result # sourceTypeCbor # (plistDataSummary # tailSeq) # tailMem)
          )
    )
    $ pif
      (tag #== 89 #|| tag #== 90)
      ( pargs1 args $ \source ->
          pats [0, 1, 2, 3] (pconstrFields witness) $ \case
            [dnD, lnD, pnD, spD] ->
              pnonEmpty (pasList # dnD) $ \node rdn ->
                pnoMore rdn $
                  pnoMore (pasList # pnD) $
                    pnoMore (pasList # spD) $
                      pconstr node $ \nt nfs ->
                        pguard (nt #== 3) $
                          plet (pasInt # pat 0 nfs) $ \itemsCount ->
                            plet
                              ( pif
                                  (itemsCount #== 0)
                                  (pnoMore (pasList # lnD) pnone)
                                  (pnonEmpty (pasList # lnD) $ \s r -> pnoMore r (pconstrOf 0 [s]))
                              )
                              $ \firstOpt ->
                                pconstr source $ \si sfs ->
                                  pguard (si #== 1) $
                                    pats [0, 1, 2] sfs $ \case
                                      [tcD, payload, mD] ->
                                        plet (pasInt # mD) $ \mem ->
                                          pats [0, 1, 2] (pconstrFields payload) $ \case
                                            [rD, clD, smD] ->
                                              pguard
                                                ( plengthBS # (pasByteStr # rD) #== 32
                                                    #&& 0 #<= pasInt # clD
                                                    #&& 0 #<= pasInt # smD
                                                    #&& 0 #<= mem
                                                    #&& ptopNodeMatches # payload # node # firstOpt # pnone
                                                )
                                                $ plet (pasByteStr # tcD)
                                                $ \typeCbor ->
                                                  pconstr (pdecodeConstantType # typeCbor) $ \ti _ ->
                                                    pif
                                                      (tag #== 89)
                                                      ( ti #== 11
                                                          #&& mem #== itemsCount
                                                          #&& plet
                                                            (pserialiseData # pI itemsCount)
                                                            ( \enc ->
                                                                plet (plengthBS # enc) $ \encLen ->
                                                                  plet (pblake2b_256 # (pconstant "MidgardCekBlobChunkV1" <> pconsByte # (64 + encLen) # enc)) $ \cborRoot ->
                                                                    plet
                                                                      ( pblake2b_256
                                                                          # (pconstant "MidgardCekDataNodeV1\x84\x04\x58\x20" <> cborRoot <> pconsByte # encLen # pconstant "\x05")
                                                                      )
                                                                      $ \nodeHash ->
                                                                        pconstr result $ \ri rfs ->
                                                                          pguard (ri #== 1) $
                                                                            pats [0, 1, 2] rfs $ \case
                                                                              [rtcD, rSum, rmD] ->
                                                                                pats [0, 1, 2] (pconstrFields rSum) $ \case
                                                                                  [rrD, rclD, rsmD] ->
                                                                                    pasByteStr # rtcD #== pconstant integerType
                                                                                      #&& pasByteStr # rrD #== nodeHash
                                                                                      #&& pasInt # rclD #== encLen
                                                                                      #&& pasInt # rsmD #== 5
                                                                                      #&& pasInt # rmD #== 1
                                                                                  _ -> perror
                                                                              _ -> perror
                                                            )
                                                      )
                                                      ( ti #== 5
                                                          #&& presultIsSemanticConstantCborWith True
                                                            # result
                                                            # (pconsByte # 0x9f # (pconsByte # 12 # (psliceBS # 2 # (plengthBS # typeCbor - 2) # typeCbor)))
                                                            # payload
                                                            # itemsCount
                                                      )
                                            _ -> perror
                                      _ -> perror
            _ -> perror
      )
      (pconstant False)

-- | @verify_semantic_list_v1(tag, arguments, result, witness)@ (tags 31..35).
pverifySemanticList :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticList = phoistAcyclic $ plam $ \tag args result witness ->
  pif
    (tag #== 33 #|| tag #== 34)
    (pverifySemanticListSelect # tag # args # result # witness)
    (pverifySemanticListConstruct # tag # args # result # witness)

-- Semantic failure and top-level verifiers --------------------------------------

-- | @constr_data_index_fails_v1(arguments, witness)@.
pconstrDataIndexFails :: Term s (PBuiltinList PData :--> PData :--> PBool)
pconstrDataIndexFails = phoistAcyclic $ plam $ \args witness ->
  pargs2 args $ \index _ ->
    pats [0, 1, 2, 3] (pconstrFields witness) $ \case
      [dnD, lnD, pnD, spD] ->
        pnonEmpty (pasList # dnD) $ \node rdn ->
          pnoMore rdn $
            pnoMore (pasList # lnD) $
              pnoMore (pasList # pnD) $
                psemanticConstantPartsWithCbor # index # plam
                  ( \typeCbor _ payload _ ->
                      pguard (typeCbor #== pconstant integerType) $
                        pcaseList
                          (pasList # spD)
                          ( pconstr node $ \nt _ ->
                              pguard (nt #== 4) $
                                ptopNodeMatches # payload # node # pnone # pnone
                                  #&& 6 #<= pasInt # pat 2 (pconstrFields payload)
                          )
                          $ \rawD rest ->
                            pcaseList
                              rest
                              (poutsideConstrIndex # (pcanonicalIntegerLeaf # payload # node # (pasByteStr # rawD)))
                              (\_ _ -> pconstant False)
                  )
      _ -> perror

-- | @verify_single_source_semantic_failure_v1(tag, arguments, witness)@.
pverifySingleSourceSemanticFailure :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifySingleSourceSemanticFailure = phoistAcyclic $ plam $ \tag args witness ->
  pargs1 args $ \source ->
    pats [0, 1, 2, 3] (pconstrFields witness) $ \case
      [dnD, lnD, pnD, spD] ->
        pnonEmpty (pasList # dnD) $ \node rdn ->
          pnoMore rdn $
            pnoMore (pasList # spD) $
              pstrict (pexactListSummaryForNode # node # (pasList # lnD)) $ \listSum ->
                pstrict (pexactPairSummaryForNode # node # (pasList # pnD)) $ \pairSum ->
                  pif
                    (tag #== 33 #|| tag #== 34)
                    ( psemanticListSourceWith False # source # node # listSum # plam
                        (\_ seqSum _ -> pasInt # pat 1 (pconstrFields seqSum) #== 0)
                    )
                    $ pif
                      (42 #<= tag #&& tag #<= 46)
                      ( pguard (ptopNodeMatches # (pdataConstantSummary # source) # node # listSum # pairSum) $
                          pconstr node $ \nt _ ->
                            pif (tag #== 42) (1 #< nt) (nt #/= (tag - 41))
                      )
                      (pconstant False)
      _ -> perror

-- | @verify_semantic_failure_material(tag, arguments, witness)@.
pverifySemanticFailureMaterial :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifySemanticFailureMaterial = pverifySingleSourceSemanticFailure

{- | Validator verifier for @cek_core_semantic_failure_material.main@: covers
@constrData@ (37, out-of-range index via 'pconstrDataIndexFails'), single-source
Data/List failures (@33, 34, 42..46@), and adds O(1) semantic failure
verification for:

* @G1/G2_uncompress@ (59, 66): @len(src) /= 48@ (G1) or @/= 96@ (G2) from @src@'s
  @BytesData@ node without revealing @src@ bytes (strictly rejecting 48/96 so
  charged curve-invalid failures remain on @cek_core_failure_bls_uncompress@);
* @G1/G2_hashToGroup@ (60, 67): @len(dst) > 255@ from @dst@'s @BytesData@ node
  without revealing @msg@ or @dst@ bytes;
* @G1/G2_scalarMul@ (56, 63): @|s| >= 2^4096@ directly from @IntegerData.memory >= 69@
  with empty @spD@, or exact @[-2^4095, 2^4095 - 1]@ boundary via @spD = [raw]@,
  without revealing or uncompressing the G1/G2 point;
* @expModInteger@ (87): @m <= 0@ or @|m| >= 2^8191@ from @modulus@ alone (1 node,
  never revealing @base@/@exp@), or @m > 1@ with out-of-bound @base@/@exp@ (2 nodes,
  O(1) for @memory >= 133@ or exact @[-2^8191, 2^8191 - 1]@ boundary via @spD@).
-}
pverifySemanticFailureMaterialV2 :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifySemanticFailureMaterialV2 = phoistAcyclic $ plam $ \tag args witness ->
  pif
    (tag #== 37)
    (pconstrDataIndexFails # args # witness)
    $ pats [0, 1, 2, 3] (pconstrFields witness)
    $ \case
      [dnD, lnD, pnD, spD] ->
        pif
          (tag #< 56)
          ( pargs1 args $ \source ->
              pnonEmpty (pasList # dnD) $ \node rdn ->
                pnoMore rdn $
                  pnoMore (pasList # spD) $
                    pstrict (pexactListSummaryForNode # node # (pasList # lnD)) $ \listSum ->
                      pstrict (pexactPairSummaryForNode # node # (pasList # pnD)) $ \pairSum ->
                        pif
                          (tag #== 33 #|| tag #== 34)
                          ( psemanticListSourceWith False # source # node # listSum # plam
                              (\_ seqSum _ -> pasInt # pat 1 (pconstrFields seqSum) #== 0)
                          )
                          $ pif
                            (42 #<= tag #&& tag #<= 46)
                            ( pguard (ptopNodeMatches # (pdataConstantSummary # source) # node # listSum # pairSum) $
                                pconstr node $ \nt _ ->
                                  pif (tag #== 42) (1 #< nt) (nt #/= (tag - 41))
                            )
                            (pconstant False)
          )
          $ pnoMore (pasList # lnD)
          $ pnoMore (pasList # pnD)
          $ pif
            (tag #== 59 #|| tag #== 66)
            ( pargs1 args $ \src ->
                pnonEmpty (pasList # dnD) $ \srcNode rdn ->
                  pnoMore rdn $
                    pnoMore (pasList # spD) $
                      psemanticConstantPartsWithCbor # src # plam
                        ( \srcTc _ srcPayload srcMem ->
                            srcTc #== pconstant byteStringType
                              #&& srcMem #== pasInt # pat 2 (pconstrFields srcPayload) - 4
                              #&& ptopNodeMatches # srcPayload # srcNode # pnone # pnone
                              #&& pconstr srcNode (\nt nfs -> nt #== 5 #&& pasInt # pat 1 nfs #/= pif (tag #== 59) 48 96)
                        )
            )
            $ plet
              ( plam $ \payload node spList memThreshold boundBytes ->
                  pcaseList
                    spList
                    ( pconstr node $ \nt _ ->
                        pguard (nt #== 4) $
                          ptopNodeMatches # payload # node # pnone # pnone
                            #&& memThreshold #<= pasInt # pat 2 (pconstrFields payload)
                    )
                    $ \rawD rest ->
                      pcaseList
                        rest
                        (poutsideSignedBound # (pcanonicalIntegerLeaf # payload # node # (pasByteStr # rawD)) # (ppowerOf256 # boundBytes))
                        (\_ _ -> pconstant False)
              )
              $ \intOutOfBound ->
                pif
                  (tag #== 60 #|| tag #== 67)
                  ( pargs2 args $ \msg dst ->
                      pnonEmpty (pasList # dnD) $ \dstNode rdn ->
                        pnoMore rdn $
                          pnoMore (pasList # spD) $
                            psemanticConstantPartsWithCbor # msg # plam
                              ( \msgTc _ msgPayload msgMem ->
                                  pguard (msgTc #== pconstant byteStringType #&& msgMem #== pasInt # pat 2 (pconstrFields msgPayload) - 4 #&& msgMem #<= 8192) $
                                    psemanticConstantPartsWithCbor # dst # plam
                                      ( \dstTc _ dstPayload dstMem ->
                                          dstTc #== pconstant byteStringType
                                            #&& dstMem #== pasInt # pat 2 (pconstrFields dstPayload) - 4
                                            #&& ptopNodeMatches # dstPayload # dstNode # pnone # pnone
                                            #&& pconstr dstNode (\nt nfs -> nt #== 5 #&& 255 #< pasInt # pat 1 nfs)
                                      )
                              )
                  )
                  $ pif
                    (tag #== 56 #|| tag #== 63)
                    ( pargs2 args $ \scalar point ->
                        pnonEmpty (pasList # dnD) $ \scalarNode rdn ->
                          pnoMore rdn $
                            psemanticConstantPartsWithCbor # point # plam
                              ( \ptTc _ _ ptMem ->
                                  pguard
                                    ( ptTc #== pif (tag #== 56) (pconstant blsG1Type) (pconstant blsG2Type)
                                        #&& ptMem #== pif (tag #== 56) 18 36
                                    )
                                    $ psemanticConstantPartsWithCbor # scalar # plam
                                      ( \sTc _ sPayload sMem ->
                                          sTc #== pconstant integerType
                                            #&& sMem #== pasInt # pat 2 (pconstrFields sPayload) - 4
                                            #&& intOutOfBound # sPayload # scalarNode # (pasList # spD) # 69 # 512
                                      )
                              )
                    )
                    $ pif
                      (tag #== 87)
                      ( pargs3 args $ \baseV expV modV ->
                          psemanticConstantPartsWithCbor # baseV # plam
                            ( \bTc _ bPayload bMem ->
                                pguard (bTc #== pconstant integerType #&& bMem #== pasInt # pat 2 (pconstrFields bPayload) - 4) $
                                  psemanticConstantPartsWithCbor # expV # plam
                                    ( \eTc _ ePayload eMem ->
                                        pguard (eTc #== pconstant integerType #&& eMem #== pasInt # pat 2 (pconstrFields ePayload) - 4) $
                                          psemanticConstantPartsWithCbor # modV # plam
                                            ( \mTc _ mPayload mMem ->
                                                pguard (mTc #== pconstant integerType #&& mMem #== pasInt # pat 2 (pconstrFields mPayload) - 4) $
                                                  pnonEmpty (pasList # dnD) $ \modNode rdn1 ->
                                                    pcaseList
                                                      rdn1
                                                      ( pcaseList
                                                          (pasList # spD)
                                                          ( pconstr modNode $ \nt _ ->
                                                              pguard (nt #== 4) $
                                                                ptopNodeMatches # mPayload # modNode # pnone # pnone
                                                                  #&& 129 #<= mMem
                                                          )
                                                          $ \rawModD restSp ->
                                                            pcaseList
                                                              restSp
                                                              ( plet (pcanonicalIntegerLeaf # mPayload # modNode # (pasByteStr # rawModD)) $ \m ->
                                                                  m #<= 0 #|| poutsideSignedBound # m # (ppowerOf256 # 1024)
                                                              )
                                                              (\_ _ -> pconstant False)
                                                      )
                                                      $ \argNode rdn2 ->
                                                        pnoMore rdn2 $
                                                          pnonEmpty (pasList # spD) $ \rawModD restSp ->
                                                            plet (pcanonicalIntegerLeaf # mPayload # modNode # (pasByteStr # rawModD)) $ \m ->
                                                              pguard (1 #< m) $
                                                                plet
                                                                  ( pif
                                                                      (pasByteStr # pat 0 (pconstrFields bPayload) #== phashDataNode # argNode)
                                                                      bPayload
                                                                      ePayload
                                                                  )
                                                                  $ \targetPayload ->
                                                                    intOutOfBound # targetPayload # argNode # restSp # 133 # 1024
                                            )
                                    )
                            )
                      )
                      (pconstant False)
      _ -> perror

-- | @verify_semantic_builtin_v1(tag, arguments, result, witness)@.
pverifySemanticBuiltin :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PBool)
pverifySemanticBuiltin = phoistAcyclic $ plam $ \tag args result witness ->
  pif
    (tag #< 36)
    ( pif
        (tag #== 29 #|| tag #== 30)
        (pverifySemanticPair # tag # args # result # witness)
        $ pif
          (31 #<= tag)
          (pverifySemanticList # tag # args # result # witness)
          (pconstant False)
    )
    $ pif
      (tag #== 36)
      (pverifySemanticChooseData # args # result # witness)
      $ pif
        (tag #<= 51)
        (pverifySemanticData # tag # args # result # witness)
        (pconstant False)

-- | @verify_semantic_builtin_failure_v1(tag, arguments, witness)@.
pverifySemanticBuiltinFailure :: Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBool)
pverifySemanticBuiltinFailure = phoistAcyclic $ plam $ \tag args witness ->
  pif
    (tag #== 37)
    (pconstrDataIndexFails # args # witness)
    (pverifySingleSourceSemanticFailure # tag # args # witness)
