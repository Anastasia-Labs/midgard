{- | Resumable multi-hop loop advancers for protocol version 11 sequence builtins
@dropList@ (tag 88) and @indexArray@ (tag 91) (@cek_core_staged_pv11_seq_loop@):

* 'padvancePv11Seq': arm 31 \/ group 5 \/ progress 3 success loop for @dropList@
  (O(1) short-circuits for @count <= 0@ and @count >= items_count@, multi-hop
  link peeling @<= 32@ links\/hop for @0 < count < items_count@) and @indexArray@
  (multi-hop link peeling @<= 32@ links\/hop for @0 <= idx < items_count@),
  supporting both O(1) element types and arbitrary nested element types via the
  embedded 6c fold engine in "Midgard.Lib.Cek.Staged.SemanticMemory".
* 'padvancePv11SeqFailure': arm 36 \/ group 7 \/ progress 1 O(1) failure verifier
  for @indexArray@ out-of-bounds (@idx < 0 || idx >= items_count@), charging
  @(0, 0)@ when @idx@ lies outside signed 64-bit bounds and @(232010, 32)@
  otherwise, including O(1) huge-integer rejection (@IntegerData.memory >= 6@).

Both advancers plug directly into 'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'
and verify @bound.post@ field-by-field through 'ppostReturnBuiltin' \/
'ppostHaltBuiltinFailure' with exact PV11 cost-model formulas matching
"Midgard.Lib.Cek.Budget".

== Wire Formats

* @SeqWalkState@ (loop state persisted in @LoopFacts@):
  @Constr 0 [B curRoot, I curLen, I curCborLen, I curMem, I remSteps, I droppedMemAcc, I costSize, B elemTypeCbor, subMemOpt]@
  where @subMemOpt@ is @None@ (@Constr 1 []@) in link-peeling mode or
  @Some(Constr 0 [targetSumOpt, B subStackRoot, I subStackDepth, I subAccMem])@
  while folding a nested element's @ExMemory@ via 'pfoldMemSteps'.
* @SeqHopV1@ (arm 31 success, action field 4):
  @Constr 0 [startOpt, stepBody]@ where:

    * @startOpt@ is @Some(Constr 0 [srcNode, firstLinkOpt, intNode, B rawIntCbor])@
      on hop 0 and @None@ on continuation hops;
    * @stepBody@ is @Constr 0 [List links, List headNodes]@ (peel links: empty
      for O(1) short-circuits, else @1..32@ links) or @Constr 1 [List memOps]@
      (advance embedded 6c memory fold by @1..16@ steps).

* @SeqFailureHopV1@ (arm 36 failure, action field 4):
  @Constr 0 [arrNode, firstLinkOpt, idxNodeOpt, B rawIdxCbor]@.
-}
module Midgard.Lib.Cek.Staged.Pv11Seq (
  maxSeqLinksPerHop,
  padvancePv11Seq,
  padvancePv11SeqFailure,
) where

import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  ppostHaltBuiltinFailure,
  ppostReturnBuiltin,
 )
import Midgard.Lib.Cek.Budget (psaturated)
import Midgard.Lib.Cek.Builtin (pinteger, pliteralCostSize)
import Midgard.Lib.Cek.Builtin.Scalar (pcanonicalIntegerLeaf, poutsideInt64, ptopNodeMatches)
import Midgard.Lib.Cek.Builtin.Semantic (emptyListDataSummary)
import Midgard.Lib.Cek.Constant (integerType, pdecodeConstantType)
import Midgard.Lib.Cek.Staged.Arm (pisSemanticConstant, pwithSemanticConstant)
import Midgard.Lib.Cek.Staged.SemanticMemory (
  emptyMemStackRoot,
  pdirectNodeMem,
  pfoldMemSteps,
  phashMemStackNode,
  plistElemTypeCbor,
  ptrySummaryMemFromLink,
 )
import Midgard.Lib.CekData (
  phashDataListNode,
  phashDataNode,
  plistDataSummary,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (phashBlobBranch, phashBlobChunk)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants --------------------------------------------------------------------

-- | Maximum @DataListNodeV1@ links peeled in a single loop hop.
maxSeqLinksPerHop :: Integer
maxSeqLinksPerHop = 32

-- | PV11 @indexArray@ (tag 91) constant execution budget.
indexArrayCpu, indexArrayMem :: Integer
indexArrayCpu = 232010
indexArrayMem = 32

-- | PV11 @dropList@ (tag 88) linear CPU parameters and constant memory.
dropListCpuIntercept, dropListCpuSlope, dropListMem :: Integer
dropListCpuIntercept = 116711
dropListCpuSlope = 1957
dropListMem = 4

pnone :: Term s PData
pnone = pconstant (Constr 1 [])

psome :: Term s PData -> Term s PData
psome x = pconstrOf 0 [x]

-- | Compute exact PV11 @dropList@ CPU cost from @pliteralCostSize count@.
dropListCpu :: Term s PInteger -> Term s PInteger
dropListCpu costSize = psaturated # (pconstant dropListCpuIntercept + costSize * pconstant dropListCpuSlope)

-- | Check @SemanticConstantValue@ summary & memory bounds and validate @type_cbor@.
checkSemBounds :: Term s PByteString -> Term s PData -> Term s PInteger -> Term s r -> Term s r
checkSemBounds tc summary mem rest =
  pats [0, 1, 2] (pconstrFields summary) $ \case
    [rD, clD, smD] ->
      pguard
        ( plengthBS # (pasByteStr # rD) #== 32
            #&& 0 #<= pasInt # clD
            #&& 0 #<= pasInt # smD
            #&& 0 #<= mem
        )
        (pevaluated (pdecodeConstantType # tc) rest)
    _ -> perror

-- | Build @SeqWalkState@ Data constructor.
mkWalkState ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s PData
mkWalkState curRoot curLen curCborLen curMem remSteps droppedMem costSize elemTc subOpt =
  pconstrOf
    0
    [ pB curRoot
    , pI curLen
    , pI curCborLen
    , pI curMem
    , pI remSteps
    , pI droppedMem
    , pI costSize
    , pB elemTc
    , subOpt
    ]

-- | Build @Some(SubMemState { targetSumOpt, subStackRoot, subStackDepth, subAccMem })@.
mkSubMemOpt :: Term s PData -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PData
mkSubMemOpt targetSumOpt sRoot sDepth sAcc =
  psome (pconstrOf 0 [targetSumOpt, pB sRoot, pI sDepth, pI sAcc])

-- Link-peeling kernels ---------------------------------------------------------

-- | Peel a single authenticated @DataListNodeV1@ link and hand on its fields + updated cursor.
peelOneLink ::
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  ( Term s PByteString ->
    Term s PInteger ->
    Term s PInteger ->
    Term s PByteString ->
    Term s PInteger ->
    Term s PInteger ->
    Term s PInteger ->
    Term s r
  ) ->
  Term s r
peelOneLink link curRoot curLen curCborLen curMem k =
  pguard (phashDataListNode # link #== curRoot) $
    pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields link) $ \case
      [hhD, hclD, hmD, trD, lenD, pclD, mD] ->
        pguard (pasInt # lenD #== curLen #&& pasInt # pclD #== curCborLen #&& pasInt # mD #== curMem) $
          plet (pasInt # hclD) $ \hcl ->
            plet (pasInt # hmD) $ \hm ->
              k
                (pasByteStr # hhD)
                hcl
                hm
                (pasByteStr # trD)
                (curLen - 1)
                (curCborLen - hcl)
                (curMem - hm)
      _ -> perror

-- | Peel @1..32@ @dropList@ links for zero-node-open element types (using @ptrySummaryMemFromLink@).
ppeelDropFast ::
  Term
    s
    ( PByteString
        :--> PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> (PInteger :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> r)
        :--> r
    )
ppeelDropFast = phoistAcyclic $ plam $ \elemTc links0 r0 l0 cl0 m0 rem0 acc0 k ->
  ( pfix $ \self -> plam $ \ls cnt curRoot curLen curCbor curMem remSteps acc ->
      pcaseList
        ls
        (pguard (0 #< cnt #&& cnt #<= pconstant maxSeqLinksPerHop) (k # cnt # curRoot # curLen # curCbor # curMem # remSteps # acc))
        ( \link rest ->
            pguard (0 #< remSteps) $
              peelOneLink link curRoot curLen curCbor curMem $ \_ _ hm nextRoot nextLen nextCbor nextMem ->
                plet (ptrySummaryMemFromLink # elemTc # hm) $ \em ->
                  pguard (0 #<= em) $
                    self # rest # (cnt + 1) # nextRoot # nextLen # nextCbor # nextMem # (remSteps - 1) # (acc + em)
        )
  )
    # links0
    # 0
    # r0
    # l0
    # cl0
    # m0
    # rem0
    # acc0

-- | Peel @1..32@ @dropList@ links paired with O(1) @headNodes@ (e.g. @String@, @Array@, flat @List@).
ppeelDropNodes ::
  Term
    s
    ( PByteString
        :--> PBuiltinList PData
        :--> PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> (PInteger :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> r)
        :--> r
    )
ppeelDropNodes = phoistAcyclic $ plam $ \elemTc links0 nodes0 r0 l0 cl0 m0 rem0 acc0 k ->
  ( pfix $ \self -> plam $ \ls ns cnt curRoot curLen curCbor curMem remSteps acc ->
      pcaseList
        ls
        (pnoMore ns $ pguard (0 #< cnt #&& cnt #<= pconstant maxSeqLinksPerHop) (k # cnt # curRoot # curLen # curCbor # curMem # remSteps # acc))
        ( \link lRest ->
            pnonEmpty ns $ \headNode nRest ->
              pguard (0 #< remSteps) $
                peelOneLink link curRoot curLen curCbor curMem $ \hh _ _ nextRoot nextLen nextCbor nextMem ->
                  pguard (phashDataNode # headNode #== hh) $
                    plet (pdirectNodeMem # elemTc # headNode) $ \em ->
                      pguard (0 #<= em) $
                        self # lRest # nRest # (cnt + 1) # nextRoot # nextLen # nextCbor # nextMem # (remSteps - 1) # (acc + em)
        )
  )
    # links0
    # nodes0
    # 0
    # r0
    # l0
    # cl0
    # m0
    # rem0
    # acc0

-- | Peel @1..32@ @indexArray@ links without opening skipped elements, tracking the last head.
ppeelIndexLinks ::
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> (PInteger :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> r)
        :--> r
    )
ppeelIndexLinks = phoistAcyclic $ plam $ \links0 r0 l0 cl0 m0 rem0 k ->
  ( pfix $ \self -> plam $ \ls cnt curRoot curLen curCbor curMem remSteps lastH lastCl lastM ->
      pcaseList
        ls
        ( pguard
            (0 #< cnt #&& cnt #<= pconstant maxSeqLinksPerHop)
            (k # cnt # curRoot # curLen # curCbor # curMem # remSteps # lastH # lastCl # lastM)
        )
        ( \link rest ->
            pguard (0 #< remSteps) $
              peelOneLink link curRoot curLen curCbor curMem $ \hh hcl hm nextRoot nextLen nextCbor nextMem ->
                self # rest # (cnt + 1) # nextRoot # nextLen # nextCbor # nextMem # (remSteps - 1) # hh # hcl # hm
        )
  )
    # links0
    # 0
    # r0
    # l0
    # cl0
    # m0
    # rem0
    # pconstant ""
    # 0
    # 0

-- Hop unpackers ----------------------------------------------------------------

withSeqHop :: Term s PData -> (Term s PData -> Term s PData -> Term s r) -> Term s r
withSeqHop hop k =
  pconstr hop $ \hCtor hFs ->
    pguard (hCtor #== 0) $
      pfieldsN 2 hFs $ \case
        [startOpt, stepBody] -> \hMore -> pnoMore hMore (k startOpt stepBody)
        _ -> \_ -> perror

-- | Authenticate chunk 0 of a huge @IntegerData@ (@memory >= 6@, @|n| >= 2^64@)
-- via its left-spine flat-tree proof and return @True@ iff @n < 0@ (CBOR tag @0xc3@;
-- @False@ for CBOR tag @0xc2@ positive bignum).
pverifyHugeIntSign :: Term s (PData :--> PData :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyHugeIntSign = phoistAcyclic $ plam $ \intPayload intNode chunk0 rightSibs ->
  pconstr intNode $ \nt nfs ->
    pguard (nt #== 4 #&& ptopNodeMatches # intPayload # intNode # pnone # pnone) $
      pats [0, 1, 2] nfs $ \case
        [cborRootD, cborLenD, memD] ->
          plet (pasInt # cborLenD) $ \cborLen ->
            pguard (6 #<= pasInt # memD #&& 0 #< cborLen) $
              plet (pif (cborLen #<= 4095) cborLen 4095) $ \expChunk0Len ->
                pguard (plengthBS # chunk0 #== expChunk0Len) $
                  plet
                    ( ( pfix $ \self -> plam $ \sibs cur width ->
                          pif
                            (cborLen #<= width)
                            (pnoMore sibs cur)
                            ( pnonEmpty sibs $ \sibD rest ->
                                plet (pasByteStr # sibD) $ \sib ->
                                  pguard (plengthBS # sib #== 32) $
                                    plet (width + width) $ \nextW ->
                                      plet (pif (nextW #< cborLen) nextW cborLen) $ \spanLen ->
                                        self # rest # (phashBlobBranch # cur # sib # spanLen) # nextW
                            )
                      )
                        # rightSibs
                        # (phashBlobChunk # chunk0)
                        # 4095
                    )
                    $ \computedRoot ->
                      pguard (computedRoot #== pasByteStr # cborRootD) $
                        plet (pbyteAt chunk0 0) $ \b0 ->
                          pguard (b0 #== 0xc2 #|| b0 #== 0xc3) (b0 #== 0xc3)
        _ -> perror

withSeqStart ::
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PByteString -> Term s r) ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
withSeqStart startOpt onInline onHuge =
  pconstr startOpt $ \oCtor oFs ->
    pguard (oCtor #== 0) $
      pfieldsN 1 oFs $ \case
        [st] -> \oMore ->
          pnoMore oMore $
            pconstr st $ \sCtor sFs ->
              pcaseInt
                sCtor
                [ pfieldsN 4 sFs $ \case
                    [srcNode, firstLinkOpt, intNode, rawIntD] -> \sMore ->
                      pnoMore sMore (onInline srcNode firstLinkOpt intNode (pasByteStr # rawIntD))
                    _ -> \_ -> perror
                , pfieldsN 5 sFs $ \case
                    [srcNode, firstLinkOpt, intNode, chunk0D, sibsD] -> \sMore ->
                      pnoMore sMore (onHuge srcNode firstLinkOpt intNode (pasByteStr # chunk0D) (pasList # sibsD))
                    _ -> \_ -> perror
                ]
        _ -> \_ -> perror

requireNoStart :: Term s PData -> Term s r -> Term s r
requireNoStart startOpt rest =
  pconstr startOpt $ \oCtor oFs -> pguard (oCtor #== 1) (pnoMore oFs rest)

-- | Extract @(itemsCount, itemsRoot)@ from a verified @ListData@ node.
withVerifiedListNode ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
withVerifiedListNode payload srcNode firstLinkOpt k =
  pconstr srcNode $ \nt nfs ->
    pguard (nt #== 3 #&& ptopNodeMatches # payload # srcNode # firstLinkOpt # pnone) $
      pats [0, 1] nfs $ \case
        [cntD, rootD] ->
          plet (pasInt # cntD) $ \cnt ->
            pguard (0 #<= cnt) (k cnt (pasByteStr # rootD))
        _ -> perror

-- | Extract @(payloadCborLen, mem)@ from @Some(firstLink)@.
withSomeFirstLinkTotals :: Term s PData -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
withSomeFirstLinkTotals firstLinkOpt k =
  pconstr firstLinkOpt $ \oTag oFs ->
    pguard (oTag #== 0) $
      pnonEmpty oFs $ \fl oMore ->
        pnoMore oMore $
          pats [5, 6] (pconstrFields fl) $ \case
            [pclD, mD] -> k (pasInt # pclD) (pasInt # mD)
            _ -> perror

-- Arm 31 success advancer (@dropList@ 88 & @indexArray@ 91) --------------------

{- | @advance_pv11_seq_v1(bound, inner, witness, hop, from, end)@.
Success loop advancer for @dropList@ (tag 88) and @indexArray@ (tag 91),
plugging directly into 'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'.
-}
padvancePv11Seq ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvancePv11Seq = phoistAcyclic $ plam $ \bound inner witness hop fromOpt end ->
  pconstr inner $ \fCtor fFs ->
    pguard (fCtor #== 0) $
      pfieldsN 3 fFs $ \case
        [roots, argsD, resVal] -> \fMore ->
          pnoMore fMore $
            pfieldsN 2 (pasList # argsD) $ \case
              [arg0, arg1] -> \aMore ->
                pnoMore aMore $
                  plet (pasInt # pat 0 (pconstrFields witness)) $ \tag ->
                    pguard (tag #== 88 #|| tag #== 91) $
                      plet (tag #== 88) $ \isDrop ->
                        pats [1, 2] (pconstrFields bound) $ \case
                          [pre, post] ->
                            plet (pasByteStr # pat 2 (pconstrFields roots)) $ \resRoot ->
                              plet
                                ( plam $ \srcTc srcMem curRoot curLen curCbor curMem droppedMem costSize ->
                                    plet (plistDataSummary # pconstrOf 0 [pB curRoot, pI curLen, pI curCbor, pI curMem]) $ \remSum ->
                                      pguard
                                        ( droppedMem #<= srcMem
                                            #&& pisSemanticConstant # resVal # srcTc # remSum # (srcMem - droppedMem)
                                            #&& ppostReturnBuiltin # pre # post # resRoot # dropListCpu costSize # pconstant dropListMem
                                        )
                                        (pcon PNothing)
                                )
                                $ \finishDrop ->
                                  plet
                                    ( plam $ \elemTc elemSum elemMem ->
                                        pguard
                                          ( pisSemanticConstant # resVal # elemTc # elemSum # elemMem
                                              #&& ppostReturnBuiltin # pre # post # resRoot # pconstant indexArrayCpu # pconstant indexArrayMem
                                          )
                                          (pcon PNothing)
                                    )
                                    $ \finishIndex ->
                                      withSeqHop hop $ \startOpt stepBody ->
                                        plet
                                          ( plam $ \srcTc srcMem fromCur curRoot curLen curCbor curMem remSteps droppedMem costSize elemTc subOpt ->
                                              pconstr stepBody $ \bCtor bFs ->
                                                pcaseInt
                                                  bCtor
                                                  [ -- 0: link-peeling step [List links, List headNodes]
                                                    pconstr subOpt $ \soTag soFs ->
                                                      pguard (soTag #== 1) $
                                                        pnoMore soFs $
                                                          pfieldsN 2 bFs $ \case
                                                            [linksD, headNodesD] -> \bMore ->
                                                              pnoMore bMore $
                                                                plet (pasList # linksD) $ \links ->
                                                                  plet (pasList # headNodesD) $ \headNodes ->
                                                                    pif
                                                                      isDrop
                                                                      ( plet
                                                                          ( plam $ \peeled nextRoot nextLen nextCbor nextMem nextRem nextDropped ->
                                                                              pguard (end #== fromCur + peeled) $
                                                                                pif
                                                                                  (nextRem #== 0)
                                                                                  (finishDrop # srcTc # srcMem # nextRoot # nextLen # nextCbor # nextMem # nextDropped # costSize)
                                                                                  (pcon (PJust (mkWalkState nextRoot nextLen nextCbor nextMem nextRem nextDropped costSize elemTc pnone)))
                                                                          )
                                                                          $ \afterDrop ->
                                                                            pcaseList
                                                                              headNodes
                                                                              ( pnonEmpty links $ \firstLink restLinks ->
                                                                                  plet (ptrySummaryMemFromLink # elemTc # (pasInt # pat 2 (pconstrFields firstLink))) $ \probeMem ->
                                                                                    pif
                                                                                      (0 #<= probeMem)
                                                                                      ( ppeelDropFast # elemTc # links # curRoot # curLen # curCbor # curMem # remSteps # droppedMem # afterDrop
                                                                                      )
                                                                                      ( -- Nested non-O(1) element: peel 1 link and start 6c sub-fold
                                                                                        pnoMore restLinks $
                                                                                          pguard (0 #< remSteps #&& end #== fromCur + 1) $
                                                                                            peelOneLink firstLink curRoot curLen curCbor curMem $ \hh _ _ nextRoot nextLen nextCbor nextMem ->
                                                                                              plet (phashMemStackNode # 0 # elemTc # hh # 0 # pconstant emptyMemStackRoot) $ \subRoot0 ->
                                                                                                pcon
                                                                                                  ( PJust
                                                                                                      ( mkWalkState
                                                                                                          nextRoot
                                                                                                          nextLen
                                                                                                          nextCbor
                                                                                                          nextMem
                                                                                                          (remSteps - 1)
                                                                                                          droppedMem
                                                                                                          costSize
                                                                                                          elemTc
                                                                                                          (mkSubMemOpt pnone subRoot0 1 0)
                                                                                                      )
                                                                                                  )
                                                                                      )
                                                                              )
                                                                              ( \_ _ ->
                                                                                  ppeelDropNodes # elemTc # links # headNodes # curRoot # curLen # curCbor # curMem # remSteps # droppedMem # afterDrop
                                                                              )
                                                                      )
                                                                      ( -- indexArray (tag 91) link peeling
                                                                        ppeelIndexLinks # links # curRoot # curLen # curCbor # curMem # remSteps # plam
                                                                          ( \peeled nextRoot nextLen nextCbor nextMem nextRem lastH lastCl lastM ->
                                                                              pguard (end #== fromCur + peeled) $
                                                                                pif
                                                                                  (0 #< nextRem)
                                                                                  ( pnoMore headNodes $
                                                                                      pcon (PJust (mkWalkState nextRoot nextLen nextCbor nextMem nextRem 0 0 elemTc pnone))
                                                                                  )
                                                                                  ( plet (pconstrOf 0 [pB lastH, pI lastCl, pI lastM]) $ \elemSum ->
                                                                                      plet (ptrySummaryMemFromLink # elemTc # lastM) $ \fastMem ->
                                                                                        pif
                                                                                          (0 #<= fastMem)
                                                                                          (pnoMore headNodes (finishIndex # elemTc # elemSum # fastMem))
                                                                                          ( pcaseList
                                                                                              headNodes
                                                                                              ( -- Nested non-O(1) target element: start 6c sub-fold
                                                                                                plet (phashMemStackNode # 0 # elemTc # lastH # 0 # pconstant emptyMemStackRoot) $ \subRoot0 ->
                                                                                                  pcon
                                                                                                    ( PJust
                                                                                                        ( mkWalkState
                                                                                                            nextRoot
                                                                                                            nextLen
                                                                                                            nextCbor
                                                                                                            nextMem
                                                                                                            0
                                                                                                            0
                                                                                                            0
                                                                                                            elemTc
                                                                                                            (mkSubMemOpt (psome elemSum) subRoot0 1 0)
                                                                                                        )
                                                                                                    )
                                                                                              )
                                                                                              ( \targetNode nMore ->
                                                                                                  pnoMore nMore $
                                                                                                    pguard (phashDataNode # targetNode #== lastH) $
                                                                                                      plet (pdirectNodeMem # elemTc # targetNode) $ \dm ->
                                                                                                        pguard (0 #<= dm) (finishIndex # elemTc # elemSum # dm)
                                                                                              )
                                                                                          )
                                                                                  )
                                                                          )
                                                                      )
                                                            _ -> \_ -> perror
                                                  , -- 1: embedded 6c memory-fold step [List memOps]
                                                    pfieldsN 1 bFs $ \case
                                                      [opsD] -> \bMore ->
                                                        pnoMore bMore $
                                                          pconstr subOpt $ \soTag soFs ->
                                                            pguard (soTag #== 0) $
                                                              pnonEmpty soFs $ \subD soMore ->
                                                                pnoMore soMore $
                                                                  pconstr subD $ \stTag stFs ->
                                                                    pguard (stTag #== 0) $
                                                                      pfieldsN 4 stFs $ \case
                                                                        [targetSumOpt, srD, sdD, saD] -> \stMore ->
                                                                          pnoMore stMore $
                                                                            pfoldMemSteps # (pasList # opsD) # (pasByteStr # srD) # (pasInt # sdD) # (pasInt # saD) # plam
                                                                              ( \steps nextSRoot nextSDepth nextSAcc ->
                                                                                  pguard (end #== fromCur + steps) $
                                                                                    pif
                                                                                      (0 #< nextSDepth)
                                                                                      ( pcon
                                                                                          ( PJust
                                                                                              ( mkWalkState
                                                                                                  curRoot
                                                                                                  curLen
                                                                                                  curCbor
                                                                                                  curMem
                                                                                                  remSteps
                                                                                                  droppedMem
                                                                                                  costSize
                                                                                                  elemTc
                                                                                                  (mkSubMemOpt targetSumOpt nextSRoot nextSDepth nextSAcc)
                                                                                              )
                                                                                          )
                                                                                      )
                                                                                      ( pguard (nextSRoot #== pconstant emptyMemStackRoot) $
                                                                                          pif
                                                                                            isDrop
                                                                                            ( plet (droppedMem + nextSAcc) $ \dropped' ->
                                                                                                pif
                                                                                                  (remSteps #== 0)
                                                                                                  (finishDrop # srcTc # srcMem # curRoot # curLen # curCbor # curMem # dropped' # costSize)
                                                                                                  (pcon (PJust (mkWalkState curRoot curLen curCbor curMem remSteps dropped' costSize elemTc pnone)))
                                                                                            )
                                                                                            ( pconstr targetSumOpt $ \tsTag tsFs ->
                                                                                                pguard (tsTag #== 0) $
                                                                                                  pnonEmpty tsFs $ \elemSum tsMore ->
                                                                                                    pnoMore tsMore (finishIndex # elemTc # elemSum # nextSAcc)
                                                                                            )
                                                                                      )
                                                                              )
                                                                        _ -> \_ -> perror
                                                      _ -> \_ -> perror
                                                  ]
                                          )
                                          $ \runWalk ->
                                            pwithSemanticConstant # pif isDrop arg1 arg0 # plam
                                              ( \srcTc srcPayload srcMem ->
                                                  pmatch fromOpt $ \case
                                                    PNothing ->
                                                      pwithSemanticConstant # pif isDrop arg0 arg1 # plam
                                                        ( \intTc intPayload intMem ->
                                                            pguard (intTc #== pconstant integerType #&& intMem #== pasInt # pat 2 (pconstrFields intPayload) - 4) $
                                                              plet
                                                                ( plam $ \keepSrc cs ->
                                                                    pconstr stepBody $ \bCtor bFs ->
                                                                      pguard (bCtor #== 0 #&& end #== 1) $
                                                                        pfieldsN 2 bFs $ \case
                                                                          [linksD, nodesD] -> \bMore ->
                                                                            pnoMore bMore $
                                                                              pnoMore (pasList # linksD) $
                                                                                pnoMore (pasList # nodesD) $
                                                                                  pguard
                                                                                    ( pif
                                                                                        keepSrc
                                                                                        (pisSemanticConstant # resVal # srcTc # srcPayload # srcMem)
                                                                                        (pisSemanticConstant # resVal # srcTc # pconstant emptyListDataSummary # 0)
                                                                                        #&& ppostReturnBuiltin # pre # post # resRoot # dropListCpu cs # pconstant dropListMem
                                                                                    )
                                                                                    (pcon PNothing)
                                                                          _ -> \_ -> perror
                                                                )
                                                                $ \finishDropShort ->
                                                                  withSeqStart
                                                                    startOpt
                                                                    ( \srcNode firstLinkOpt intNode rawIntCbor ->
                                                                        plet (pcanonicalIntegerLeaf # intPayload # intNode # rawIntCbor) $ \n ->
                                                                          withVerifiedListNode srcPayload srcNode firstLinkOpt $ \itemsCount itemsRoot ->
                                                                            pif
                                                                              isDrop
                                                                              ( pguard (pbyteAt srcTc 1 #== 5) $
                                                                                  plet (pliteralCostSize # n) $ \cs ->
                                                                                    pif
                                                                                      (n #<= 0 #|| itemsCount #<= n)
                                                                                      (finishDropShort # (n #<= 0) # cs)
                                                                                      ( withSomeFirstLinkTotals firstLinkOpt $ \initCbor initMem ->
                                                                                          runWalk # srcTc # srcMem # 0 # itemsRoot # itemsCount # initCbor # initMem # n # 0 # cs # plistElemTypeCbor srcTc # pnone
                                                                                      )
                                                                              )
                                                                              ( -- indexArray (tag 91): require ArrayConstant, srcMem == itemsCount, 0 <= n < itemsCount
                                                                                pguard (pbyteAt srcTc 1 #== 12 #&& srcMem #== itemsCount #&& 0 #<= n #&& n #< itemsCount) $
                                                                                  withSomeFirstLinkTotals firstLinkOpt $ \initCbor initMem ->
                                                                                    runWalk # srcTc # srcMem # 0 # itemsRoot # itemsCount # initCbor # initMem # (n + 1) # 0 # 0 # plistElemTypeCbor srcTc # pnone
                                                                              )
                                                                    )
                                                                    ( \srcNode firstLinkOpt intNode chunk0 rightSibs ->
                                                                        -- O(1) huge-count (|n| >= 2^64, > 9,215 B CBOR) dropList short-circuit
                                                                        pguard (isDrop #&& pbyteAt srcTc 1 #== 5) $
                                                                          withVerifiedListNode srcPayload srcNode firstLinkOpt $ \_ _ ->
                                                                            plet (pverifyHugeIntSign # intPayload # intNode # chunk0 # rightSibs) $ \isNeg ->
                                                                              finishDropShort # isNeg # 9223372036854775807
                                                                    )
                                                        )
                                                    PJust pair ->
                                                      requireNoStart startOpt $
                                                        pmatch pair $ \case
                                                          PPair fromCur stData ->
                                                            pconstr stData $ \sCtor sFs ->
                                                              pguard (sCtor #== 0) $
                                                                pfieldsN 9 sFs $ \case
                                                                  [rD, lD, clD, mD, remD, drD, csD, etD, subOpt] -> \sMore ->
                                                                    pnoMore sMore $
                                                                      runWalk
                                                                        # srcTc
                                                                        # srcMem
                                                                        # fromCur
                                                                        # (pasByteStr # rD)
                                                                        # (pasInt # lD)
                                                                        # (pasInt # clD)
                                                                        # (pasInt # mD)
                                                                        # (pasInt # remD)
                                                                        # (pasInt # drD)
                                                                        # (pasInt # csD)
                                                                        # (pasByteStr # etD)
                                                                        # subOpt
                                                                  _ -> \_ -> perror
                                              )
                          _ -> perror
              _ -> \_ -> perror
        _ -> \_ -> perror

-- Arm 36 failure advancer (@indexArray@ 91 OOB, 1-hop O(1)) --------------------

{- | @advance_pv11_seq_failure_v1(bound, witness, hop, from, end)@.
O(1) 1-hop failure verifier for @indexArray@ (tag 91, arm 36, group 7, progress 1).
Supports both inline @ConstantValue@ and compacted @SemanticConstantValue@
index arguments, including O(1) huge-integer rejection (@IntegerData.memory >= 6@
with empty @rawIdxCbor@).
-}
padvancePv11SeqFailure ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvancePv11SeqFailure = phoistAcyclic $ plam $ \bound witness hop fromOpt end ->
  pmatch fromOpt $ \case
    PJust _ -> perror
    PNothing ->
      pguard (end #== 1) $
        pconstr witness $ \wTag wFs ->
          pguard (wTag #== 36) $
            pfieldsN 3 wFs $ \case
              [tagD, argsD, _] -> \wMore ->
                pnoMore wMore $
                  pguard (pasInt # tagD #== 91) $
                    pfieldsN 2 (pasList # argsD) $ \case
                      [arrVal, idxVal] -> \aMore ->
                        pnoMore aMore $
                          pconstr hop $ \hCtor hFs ->
                            pguard (hCtor #== 0) $
                              pfieldsN 4 hFs $ \case
                                [arrNode, firstLinkOpt, idxNodeOpt, rawIdxD] -> \hMore ->
                                  pnoMore hMore $
                                    pwithSemanticConstant # arrVal # plam
                                      ( \arrTc arrPayload arrMem ->
                                          checkSemBounds arrTc arrPayload arrMem $
                                            pguard (pbyteAt arrTc 1 #== 12) $
                                              withVerifiedListNode arrPayload arrNode firstLinkOpt $ \itemsCount _ ->
                                                pguard (arrMem #== itemsCount) $
                                                  plet
                                                    ( plam $ \charged ->
                                                        pats [1, 2] (pconstrFields bound) $ \case
                                                          [pre, post] ->
                                                            pguard
                                                              ( pif
                                                                  charged
                                                                  (ppostHaltBuiltinFailure # pre # post # pconstant indexArrayCpu # pconstant indexArrayMem)
                                                                  (ppostHaltBuiltinFailure # pre # post # 0 # 0)
                                                              )
                                                              (pcon PNothing)
                                                          _ -> perror
                                                    )
                                                    $ \finishFail ->
                                                      pconstr idxVal $ \iTag iFs ->
                                                        pcaseInt
                                                          iTag
                                                          [ -- 0: inline ConstantValue integer
                                                            pconstr idxNodeOpt $ \ioTag ioFs ->
                                                              pguard (ioTag #== 1) $
                                                                pnoMore ioFs $
                                                                  pguard (plengthBS # (pasByteStr # rawIdxD) #== 0) $
                                                                    plet (pinteger # idxVal) $ \idx ->
                                                                      pguard (idx #< 0 #|| itemsCount #<= idx) $
                                                                        finishFail # pinvert (poutsideInt64 # idx)
                                                          , -- 1: compacted SemanticConstantValue integer
                                                            pfieldsN 3 iFs $ \case
                                                              [idxTcD, idxPayload, idxMemD] -> \iMore ->
                                                                pnoMore iMore $
                                                                  pguard
                                                                    ( pasByteStr # idxTcD #== pconstant integerType
                                                                        #&& pasInt # idxMemD #== pasInt # pat 2 (pconstrFields idxPayload) - 4
                                                                    )
                                                                    $ pconstr idxNodeOpt $ \ioTag ioFs ->
                                                                      pguard (ioTag #== 0) $
                                                                        pnonEmpty ioFs $ \idxNode ioMore ->
                                                                          pnoMore ioMore $
                                                                            plet (pasByteStr # rawIdxD) $ \rawIdx ->
                                                                              pif
                                                                                (plengthBS # rawIdx #== 0)
                                                                                ( -- O(1) huge integer (|idx| >= 2^64): outsideInt64 & OOB, uncharged (0, 0)
                                                                                  pconstr idxNode $ \nt _ ->
                                                                                    pguard
                                                                                      ( nt #== 4
                                                                                          #&& ptopNodeMatches # idxPayload # idxNode # pnone # pnone
                                                                                          #&& 6 #<= pasInt # pat 2 (pconstrFields idxPayload)
                                                                                      )
                                                                                      (finishFail # pconstant False)
                                                                                )
                                                                                ( plet (pcanonicalIntegerLeaf # idxPayload # idxNode # rawIdx) $ \idx ->
                                                                                    pguard (idx #< 0 #|| itemsCount #<= idx) $
                                                                                      finishFail # pinvert (poutsideInt64 # idx)
                                                                                )
                                                              _ -> \_ -> perror
                                                          ]
                                      )
                                _ -> \_ -> perror
                      _ -> \_ -> perror
              _ -> \_ -> perror
