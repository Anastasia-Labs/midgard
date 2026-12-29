{- | Resumable multi-hop recursive Plutus V3 @ExMemory@ fold over @DataNodeV1@
commitments (@cek_core_semantic_memory_loop@, 6c).

Certifies @SemanticConstantValue(type_cbor, payload_summary, memory)@ for ANY
arbitrary nested Plutus V3 constant type (@List<String>@, @List<List<T>>@,
@List<Array<T>>@, @List<Value>@, @Value@, arbitrary @Pair<A, B>@,
@List<BlsG1|BlsG2|BlsML>@) across bounded-work hops (@<= 16@ stack/link steps
per hop), plugging directly into 'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'.

Also exports the shared Merkle-stack hashing and O(1)/recursive fold engine
('emptyMemStackRoot', 'phashMemStackNode', 'plistElemTypeCbor',
'ptrySummaryMemFromLink', 'pdirectNodeMem', 'pfoldMemSteps') reused by
"Midgard.Lib.Cek.Staged.Pv11Seq" for nested-element @dropList@ and @indexArray@.

== Wire Formats

* @MemStackNodeV1@ (domain @\"MidgardCekMemStackV1\"@, CBOR 5-array @\\x85@):
  @Constr 0 [I frameKind, B typeCbor, B nodeOrSeqRoot, I remLen, B tailRoot]@
  with @frameKind@:

    * @0@ (@NodeFrame@): fold @DataNodeV1@ committed by @nodeOrSeqRoot@ under
      @typeCbor@ (@remLen == 0@);
    * @1@ (@ListSpineFrame@): peel @remLen > 0@ @DataListNodeV1@ links starting
      at @nodeOrSeqRoot@ with element type @typeCbor@;
    * @2@ (@ValueSpineFrame@): peel @remLen > 0@ outer @DataPairNodeV1@ policy
      links starting at @nodeOrSeqRoot@ summing inner @MapData.entries_count@.

* @MemFoldState@ (loop state persisted in @LoopFacts@):

    * @Constr 0 [B targetTypeCbor, targetSummary, B stackRoot, I stackDepth, I accMem]@
      (used by semantic list\/pair builtins arm 31);
    * @Constr 1 [B firstTypeCbor, firstSummary, B stackRoot, I stackDepth, I accMem, B secondTypeCbor, secondSummary]@
      (used by PV11 @CaseConstant@ arm 41).

* @MemHopV1@ (action field 4):
  @Constr 0 [startOpt, List ops]@ where @startOpt@ is @Some(Constr 0 [srcNode, List links])@
  on hop 0 of arm 31 \/ arm 41 and @None@ otherwise, and each @MemOpV1@ in @ops@ is:

    * @Constr 0 [topFrame, nodeData, List extraLinks]@ (@NodeFrame@, 1 step;
      @extraLinks@ is @[firstLink, secondLink]@ for non-direct @Pair@ and @[]@ otherwise);
    * @Constr 1 [topFrame, List links, List headNodes]@ (@ListSpineFrame@, @k@ steps;
      @headNodes@ has length @k@ for inline O(1) elements or @[]@ to push @NodeFrame@s);
    * @Constr 2 [topFrame, List pairLinks, List innerMapNodes]@ (@ValueSpineFrame@, @k@ steps).
-}
module Midgard.Lib.Cek.Staged.SemanticMemory (
  -- * Merkle stack domain & hashing
  memStackDomain,
  emptyMemStackRoot,
  maxMemStepsPerHop,
  phashMemStackNode,

  -- * Type CBOR & O(1) memory helpers (reused by Pv11Seq)
  plistElemTypeCbor,
  ppairSplitTypeCbor,
  ptrySummaryMemFromLink,
  pdirectNodeMem,

  -- * Shared recursive fold engine & loop advancer
  pfoldMemSteps,
  padvanceSemanticMemory,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cek.Builtin.Scalar (ptopNodeMatches)
import Midgard.Lib.Cek.Constant (pdecodeConstantType, psemanticConstantRoot)
import Midgard.Lib.Cek.Machine.Core (modeCaseSelect, modeReturn, ppostIs)
import Midgard.Lib.Cek.Proof (emptySequenceRoot, psequenceNode)
import Midgard.Lib.Cek.Proof.Machine (
  emptyEnvironmentRoot,
  phashCaseContinuation,
  phashCaseSelectContinuation,
 )
import Midgard.Lib.Cek.Staged.Arm (pwithSemanticConstant)
import Midgard.Lib.CekData (
  emptyDataListRoot,
  emptyDataPairRoot,
  pdataNodeMemory,
  phashDataListNode,
  phashDataNode,
  phashDataPairNode,
  plistDataSummary,
  psameSummary,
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
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (pcborUint)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))
import PlutusTx.Builtins qualified as Builtins

-- Constants & Merkle stack hashing ---------------------------------------------

-- | Domain separator for @MemStackNodeV1@ Merkle stack commitments.
memStackDomain :: ByteString
memStackDomain = "MidgardCekMemStackV1"

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | Empty Merkle stack commitment: @blake2b_256(\"MidgardCekMemStackV1\\x80\")@.
emptyMemStackRoot :: ByteString
emptyMemStackRoot = blake (memStackDomain <> "\x80")

-- | Maximum work units (node/link steps) permitted in a single loop hop.
maxMemStepsPerHop :: Integer
maxMemStepsPerHop = 16

pairDataDataTypeCbor, pairIntListDataTypeCbor, listPairDataDataTypeCbor, valueTypeCbor :: ByteString
pairDataDataTypeCbor = "\x9f\x06\x08\x08\xff"
pairIntListDataTypeCbor = "\x9f\x06\x00\x05\x08\xff"
listPairDataDataTypeCbor = "\x9f\x05\x06\x08\x08\xff"
valueTypeCbor = "\x9f\x0d\xff"

pnone :: Term s PData
pnone = pconstant (Constr 1 [])

psome :: Term s PData -> Term s PData
psome x = pconstrOf 0 [x]

-- | Definite-length CBOR byte-string header for @type_cbor@ (@len <= 64@).
pcborShortBytes :: Term s PByteString -> Term s PByteString
pcborShortBytes bs =
  plet (plengthBS # bs) $ \len ->
    pguard (len #<= 64) $
      pif
        (len #< 24)
        (pconsByte # (0x40 + len) # bs)
        (pconsByte # 0x58 # (pconsByte # len # bs))

-- | @hash_mem_stack_node_v1(frameKind, typeCbor, nodeOrSeqRoot, remLen, tailRoot)@.
phashMemStackNode ::
  Term s (PInteger :--> PByteString :--> PByteString :--> PInteger :--> PByteString :--> PByteString)
phashMemStackNode = phoistAcyclic $ plam $ \frameKind typeCbor nodeOrSeqRoot remLen tailRoot ->
  pguard (plengthBS # nodeOrSeqRoot #== 32 #&& plengthBS # tailRoot #== 32) $
    pblake2b_256
      # ( pconstant (memStackDomain <> "\x85")
            <> pcborUint # frameKind
            <> pcborShortBytes typeCbor
            <> pconstant "\x58\x20"
            <> nodeOrSeqRoot
            <> pcborUint # remLen
            <> pconstant "\x58\x20"
            <> tailRoot
        )

-- Canonical type-CBOR & O(1) ExMemory helpers ----------------------------------

{- | Slice canonical element @type_cbor@ from canonical @List<E>@ (@9f 05 <E> ff@)
or @Array<E>@ (@9f 0c <E> ff@) type CBOR.
-}
plistElemTypeCbor :: Term s PByteString -> Term s PByteString
plistElemTypeCbor tc = pconsByte # 0x9f # (psliceBS # 2 # (plengthBS # tc - 2) # tc)

{- | Split canonical @Pair<A, B>@ type CBOR (@9f 06 <A> <B> ff@) into
@(9f <A> ff, 9f <B> ff)@ without allocating @ConstantTypeV1@ constructors.
-}
ppairSplitTypeCbor :: Term s (PByteString :--> (PByteString :--> PByteString :--> r) :--> r)
ppairSplitTypeCbor = phoistAcyclic $ plam $ \tc k ->
  plet (plengthBS # tc) $ \len ->
    ( pfix $ \self -> plam $ \i need ->
        pif
          (need #== 0)
          ( k
              # (pconsByte # 0x9f # (psliceBS # 2 # (i - 2) # tc <> pconstant "\xff"))
              # (pconsByte # 0x9f # (psliceBS # i # (len - i) # tc))
          )
          ( pguard (i #< len - 1) $
              plet (pbyteAt tc i) $ \b ->
                plet (pif (b #== 6) (need + 1) (pif (b #== 5 #|| b #== 12) need (need - 1))) $ \nextNeed ->
                  self # (i + 1) # nextNeed
          )
    )
      # 2
      # pconstant @PInteger 1

{- | O(1) element @ExMemory@ computed directly from an authenticated
@DataListNodeV1.head_memory@ without opening the child @DataNodeV1@.
Returns @-1@ when the element type requires opening its @DataNodeV1@
(@String@, @List@, @Array@, @Value@, or general @Pair<A, B>@).
-}
ptrySummaryMemFromLink :: Term s (PByteString :--> PInteger :--> PInteger)
ptrySummaryMemFromLink = phoistAcyclic $ plam $ \tc headMem ->
  pcaseInt
    (pbyteAt tc 1)
    [ pguard (5 #<= headMem) (headMem - 4) -- 0: Integer
    , pguard (5 #<= headMem) (headMem - 4) -- 1: ByteString
    , -1 -- 2: String (needs BytesData.len)
    , 1 -- 3: Unit
    , 1 -- 4: Boolean
    , -1 -- 5: List (needs ListData node)
    , pif -- 6: Pair
        (tc #== pconstant pairDataDataTypeCbor)
        (pguard (12 #<= headMem) (headMem - 4))
        ( pif
            (tc #== pconstant pairIntListDataTypeCbor)
            (pguard (13 #<= headMem) (headMem - 12))
            (-1)
        )
    , perror -- 7: invalid tag byte
    , pguard (4 #<= headMem) headMem -- 8: Data
    , 18 -- 9: BlsG1
    , 36 -- 10: BlsG2
    , 72 -- 11: BlsML
    , -1 -- 12: Array (needs ListData.items_count)
    , -1 -- 13: Value (needs MapData)
    ]

{- | O(1) @ExMemory@ computed from a validated canonical @type_cbor@ and an
already-authenticated @DataNodeV1@. Returns @-1@ when recursive expansion is
required (non-flat non-empty @List@, general @Pair<A, B>@, non-empty @Value@).
-}
pdirectNodeMem :: Term s (PByteString :--> PData :--> PInteger)
pdirectNodeMem = phoistAcyclic $ plam $ \tc node ->
  pcaseInt
    (pbyteAt tc 1)
    [ -- 0: Integer (IntegerData = tag 4, [cborRoot, cborLen, mem])
      pconstr node $ \nt nfs ->
        pguard (nt #== 4) $
          plet (pasInt # pat 2 nfs) $ \m -> pguard (5 #<= m) (m - 4)
    , -- 1: ByteString (BytesData = tag 5, [root, len, cborLen, mem])
      pconstr node $ \nt nfs ->
        pguard (nt #== 5) $
          plet (pasInt # pat 3 nfs) $ \m -> pguard (5 #<= m) (m - 4)
    , -- 2: String (BytesData = tag 5, [root, len, cborLen, mem]) -> len / 4
      pconstr node $ \nt nfs ->
        pguard (nt #== 5) $
          plet (pasInt # pat 1 nfs) $ \len -> pguard (0 #<= len) (pdiv # len # 4)
    , -- 3: Unit (ConstrSmallData = tag 0)
      pconstr node $ \nt _ -> pguard (nt #== 0) 1
    , -- 4: Boolean (ConstrSmallData = tag 0)
      pconstr node $ \nt _ -> pguard (nt #== 0) 1
    , -- 5: List<E> (ListData = tag 3, [cnt, root, cborLen, mem])
      pconstr node $ \nt nfs ->
        pguard (nt #== 3) $
          pats [0, 1, 3] nfs $ \case
            [cntD, rootD, memD] ->
              plet (pasInt # cntD) $ \cnt ->
                pguard (0 #<= cnt) $
                  pif
                    (cnt #== 0)
                    (pguard (pasByteStr # rootD #== pconstant emptyDataListRoot) 0)
                    ( plet (pasInt # memD) $ \mem ->
                        pcaseInt
                          (pbyteAt tc 2)
                          [ plet (mem - 4 - cnt * 4) (\r -> pguard (0 #<= r) r) -- 0: List<Integer>
                          , plet (mem - 4 - cnt * 4) (\r -> pguard (0 #<= r) r) -- 1: List<ByteString>
                          , -1 -- 2: List<String>
                          , cnt -- 3: List<Unit>
                          , cnt -- 4: List<Boolean>
                          , -1 -- 5: List<List<...>>
                          , pif -- 6: List<Pair<...>>
                              (tc #== pconstant listPairDataDataTypeCbor)
                              (plet (mem - 4 - cnt * 4) (\r -> pguard (0 #<= r) r))
                              (-1)
                          , perror -- 7: invalid
                          , plet (mem - 4) (\r -> pguard (0 #<= r) r) -- 8: List<Data>
                          , cnt * 18 -- 9: List<BlsG1>
                          , cnt * 36 -- 10: List<BlsG2>
                          , cnt * 72 -- 11: List<BlsML>
                          , -1 -- 12: List<Array<...>>
                          , -1 -- 13: List<Value>
                          ]
                    )
            _ -> perror
    , -- 6: Pair<A, B> (ConstrSmallData = tag 0, ctor == 0, fieldsCount == 2)
      pconstr node $ \nt nfs ->
        pguard (nt #== 0) $
          pats [0, 1, 4] nfs $ \case
            [cD, fcD, memD] ->
              pguard (pasInt # cD #== 0 #&& pasInt # fcD #== 2) $
                plet (pasInt # memD) $ \mem ->
                  pif
                    (tc #== pconstant pairDataDataTypeCbor)
                    (pguard (12 #<= mem) (mem - 4))
                    ( pif
                        (tc #== pconstant pairIntListDataTypeCbor)
                        (pguard (13 #<= mem) (mem - 12))
                        (-1)
                    )
            _ -> perror
    , perror -- 7: invalid
    , -- 8: Data
      plet (pdataNodeMemory # node) $ \m -> pguard (4 #<= m) m
    , -- 9: BlsG1 (BytesData = tag 5, len == 48)
      pconstr node $ \nt nfs -> pguard (nt #== 5 #&& pasInt # pat 1 nfs #== 48) 18
    , -- 10: BlsG2 (BytesData = tag 5, len == 96)
      pconstr node $ \nt nfs -> pguard (nt #== 5 #&& pasInt # pat 1 nfs #== 96) 36
    , -- 11: BlsML
      72
    , -- 12: Array<E> (ListData = tag 3, [cnt, ...]) -> cnt
      pconstr node $ \nt nfs ->
        pguard (nt #== 3) $
          plet (pasInt # pat 0 nfs) $ \cnt -> pguard (0 #<= cnt) cnt
    , -- 13: Value (MapData = tag 2, [polCnt, pairRoot, ...])
      pconstr node $ \nt nfs ->
        pguard (nt #== 2) $
          pats [0, 1] nfs $ \case
            [cntD, rootD] ->
              plet (pasInt # cntD) $ \cnt ->
                pguard (0 #<= cnt) $
                  pif (cnt #== 0) (pguard (pasByteStr # rootD #== pconstant emptyDataPairRoot) 0) (-1)
            _ -> perror
    ]

-- Shared stack-step engine -----------------------------------------------------

-- | Unpack a @MemStackNodeV1@ and verify its hash matches @expectedRoot@ (and @depth > 0@).
withTopFrame ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
withTopFrame expectedRoot depth frameD k =
  pguard (0 #< depth) $
    pconstr frameD $ \fCtor fFs ->
      pguard (fCtor #== 0) $
        pfieldsN 5 fFs $ \case
          [kindD, tcD, rootD, remD, tailD] -> \fMore ->
            pnoMore fMore $
              plet (pasInt # kindD) $ \fk ->
                plet (pasByteStr # tcD) $ \tc ->
                  plet (pasByteStr # rootD) $ \nr ->
                    plet (pasInt # remD) $ \rl ->
                      plet (pasByteStr # tailD) $ \tr ->
                        pguard (phashMemStackNode # fk # tc # nr # rl # tr #== expectedRoot) $
                          k fk tc nr rl tr
          _ -> \_ -> perror

-- | Verify the terminal second link of a 2-link @DataListNodeV1@ spine under
-- @tailRoot@ (the first link's tail hash) and hand on its head hash.
verifySecond ::
  Term s PByteString ->
  Term s PData ->
  (Term s PByteString -> Term s r) ->
  Term s r
verifySecond tailRoot secondLink k =
  pguard (tailRoot #== phashDataListNode # secondLink) $
    pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields secondLink) $ \case
      [h2D, hcl2D, hm2D, t2D, len2D, pcl2D, m2D] ->
        pguard
          ( pasInt # len2D #== 1
              #&& pasByteStr # t2D #== pconstant emptyDataListRoot
              #&& pasInt # pcl2D #== pasInt # hcl2D
              #&& pasInt # m2D #== pasInt # hm2D
          )
          (k (pasByteStr # h2D))
      _ -> perror

-- | Verify a 2-link @DataListNodeV1@ spine under @firstLinkRoot@ and hand on both links.
-- Retained in full for recursive @Pair@ folding where @firstLink@ has not been
-- authenticated by 'ptopNodeMatches'.
verifyPairLinks ::
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  (Term s PByteString -> Term s PByteString -> Term s r) ->
  Term s r
verifyPairLinks firstLinkRoot firstLink secondLink k =
  pguard (phashDataListNode # firstLink #== firstLinkRoot) $
    pats [0, 3, 4] (pconstrFields firstLink) $ \case
      [h1D, t1D, len1D] ->
        pguard (pasInt # len1D #== 2) $
          verifySecond (pasByteStr # t1D) secondLink (k (pasByteStr # h1D))
      _ -> perror

-- | Peel a batch of @DataListNodeV1@ links paired with inline O(1) @headNodes@.
ppeelListInline ::
  Term
    s
    ( PByteString
        :--> PBuiltinList PData
        :--> PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> (PInteger :--> PByteString :--> PInteger :--> PInteger :--> r)
        :--> r
    )
ppeelListInline = phoistAcyclic $ plam $ \elemTc links0 nodes0 root0 rem0 acc0 k ->
  ( pfix $ \self -> plam $ \ls ns cnt curRoot curRem acc ->
      pcaseList
        ls
        (pnoMore ns $ pguard (0 #< cnt) (k # cnt # curRoot # curRem # acc))
        ( \link lRest ->
            pnonEmpty ns $ \headNode nRest ->
              pguard (0 #< curRem #&& phashDataListNode # link #== curRoot) $
                pats [0, 3, 4] (pconstrFields link) $ \case
                  [hhD, trD, lenD] ->
                    pguard (pasInt # lenD #== curRem #&& phashDataNode # headNode #== pasByteStr # hhD) $
                      plet (pdirectNodeMem # elemTc # headNode) $ \em ->
                        pguard (0 #<= em) $
                          self # lRest # nRest # (cnt + 1) # (pasByteStr # trD) # (curRem - 1) # (acc + em)
                  _ -> perror
        )
  )
    # links0
    # nodes0
    # 0
    # root0
    # rem0
    # acc0

-- | Peel a batch of @DataListNodeV1@ links, pushing remaining spine + @NodeFrame@s in DFS order.
ppeelListPush ::
  Term
    s
    ( PByteString
        :--> PByteString
        :--> PInteger
        :--> PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> (PInteger :--> PByteString :--> PInteger :--> r)
        :--> r
    )
ppeelListPush = phoistAcyclic $ plam $ \elemTc tailRoot tailDepth links0 root0 rem0 k ->
  pnonEmpty links0 $ \_ _ ->
    ( pfix $ \self -> plam $ \ls curRoot curRem kont ->
        pcaseList
          ls
          ( pif
              (curRem #== 0)
              (pguard (curRoot #== pconstant emptyDataListRoot) (kont # 0 # tailRoot # tailDepth))
              ( kont
                  # 0
                  # (phashMemStackNode # 1 # elemTc # curRoot # curRem # tailRoot)
                  # (tailDepth + 1)
              )
          )
          ( \link lRest ->
              pguard (0 #< curRem #&& phashDataListNode # link #== curRoot) $
                pats [0, 3, 4] (pconstrFields link) $ \case
                  [hhD, trD, lenD] ->
                    pguard (pasInt # lenD #== curRem) $
                      self # lRest # (pasByteStr # trD) # (curRem - 1) # plam
                        ( \cnt belowRoot belowDepth ->
                            kont
                              # (cnt + 1)
                              # (phashMemStackNode # 0 # elemTc # (pasByteStr # hhD) # 0 # belowRoot)
                              # (belowDepth + 1)
                        )
                  _ -> perror
          )
    )
      # links0
      # root0
      # rem0
      # k

-- | Peel a batch of @Value@ outer @DataPairNodeV1@ links, summing inner @MapData.entries_count@.
ppeelValuePolicies ::
  Term
    s
    ( PBuiltinList PData
        :--> PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> (PInteger :--> PByteString :--> PInteger :--> PInteger :--> r)
        :--> r
    )
ppeelValuePolicies = phoistAcyclic $ plam $ \links0 maps0 root0 rem0 acc0 k ->
  ( pfix $ \self -> plam $ \ls ms cnt curRoot curRem acc ->
      pcaseList
        ls
        (pnoMore ms $ pguard (0 #< cnt) (k # cnt # curRoot # curRem # acc))
        ( \pairLink lRest ->
            pnonEmpty ms $ \innerMap mRest ->
              pguard (0 #< curRem #&& phashDataPairNode # pairLink #== curRoot) $
                pats [3, 6, 7] (pconstrFields pairLink) $ \case
                  [vhD, trD, lenD] ->
                    pguard (pasInt # lenD #== curRem #&& phashDataNode # innerMap #== pasByteStr # vhD) $
                      pconstr innerMap $ \mt mfs ->
                        pguard (mt #== 2) $
                          plet (pasInt # pat 0 mfs) $ \tokCnt ->
                            pguard (0 #<= tokCnt) $
                              self # lRest # mRest # (cnt + 1) # (pasByteStr # trD) # (curRem - 1) # (acc + tokCnt)
                  _ -> perror
        )
  )
    # links0
    # maps0
    # 0
    # root0
    # rem0
    # acc0

{- | Execute a batch of @MemOpV1@ operations on @(stackRoot, stackDepth, accMem)@,
enforcing @1 <= steps <= maxMemStepsPerHop@ (16) and handing on
@(steps, nextStackRoot, nextStackDepth, nextAccMem)@.
-}
pfoldMemSteps ::
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> (PInteger :--> PByteString :--> PInteger :--> PInteger :--> r)
        :--> r
    )
pfoldMemSteps = phoistAcyclic $ plam $ \ops initRoot initDepth initAcc k ->
  ( pfix $ \self -> plam $ \xs steps sRoot sDepth acc ->
      pcaseList
        xs
        (pguard (0 #< steps #&& steps #<= pconstant maxMemStepsPerHop) (k # steps # sRoot # sDepth # acc))
        ( \op rest ->
            pconstr op $ \oCtor oFs ->
              pfieldsN 3 oFs $ \case
                [frameD, arg1D, arg2D] -> \oMore ->
                  pnoMore oMore $
                    withTopFrame sRoot sDepth frameD $ \fk tc nr rl tr ->
                      pcaseInt
                        oCtor
                        [ -- 0: NodeFrame op [topFrame, nodeData, extraLinks]
                          pguard (fk #== 0 #&& rl #== 0 #&& phashDataNode # arg1D #== nr) $
                            plet (pdirectNodeMem # tc # arg1D) $ \dm ->
                              pif
                                (0 #<= dm)
                                ( pnoMore (pasList # arg2D) $
                                    self # rest # (steps + 1) # tr # (sDepth - 1) # (acc + dm)
                                )
                                ( plet (pbyteAt tc 1) $ \b1 ->
                                    pif
                                      (b1 #== 5)
                                      ( pnoMore (pasList # arg2D) $
                                          pats [0, 1] (pconstrFields arg1D) $ \case
                                            [cntD, listRootD] ->
                                              plet (pasInt # cntD) $ \cnt ->
                                                pguard (0 #< cnt) $
                                                  plet
                                                    (phashMemStackNode # 1 # plistElemTypeCbor tc # (pasByteStr # listRootD) # cnt # tr)
                                                    (\pushed -> self # rest # (steps + 1) # pushed # sDepth # acc)
                                            _ -> perror
                                      )
                                      ( pif
                                          (b1 #== 6)
                                          ( pfieldsN 2 (pasList # arg2D) $ \case
                                              [link1, link2] -> \eMore ->
                                                pnoMore eMore $
                                                  verifyPairLinks (pasByteStr # pat 2 (pconstrFields arg1D)) link1 link2 $ \h1 h2 ->
                                                    ppairSplitTypeCbor # tc # plam
                                                      ( \tc1 tc2 ->
                                                          plet (phashMemStackNode # 0 # tc2 # h2 # 0 # tr) $ \s1 ->
                                                            plet (phashMemStackNode # 0 # tc1 # h1 # 0 # s1) $ \s2 ->
                                                              self # rest # (steps + 1) # s2 # (sDepth + 1) # acc
                                                      )
                                              _ -> \_ -> perror
                                          )
                                          ( pguard (b1 #== 13) $
                                              pnoMore (pasList # arg2D) $
                                                pats [0, 1] (pconstrFields arg1D) $ \case
                                                  [polCntD, pairRootD] ->
                                                    plet (pasInt # polCntD) $ \polCnt ->
                                                      pguard (0 #< polCnt) $
                                                        plet
                                                          (phashMemStackNode # 2 # pconstant valueTypeCbor # (pasByteStr # pairRootD) # polCnt # tr)
                                                          (\pushed -> self # rest # (steps + 1) # pushed # sDepth # acc)
                                                  _ -> perror
                                          )
                                      )
                                )
                        , -- 1: ListSpineFrame op [topFrame, links, headNodes]
                          pguard (fk #== 1 #&& 0 #< rl) $
                            plet (pasList # arg1D) $ \links ->
                              plet (pasList # arg2D) $ \headNodes ->
                                pcaseList
                                  headNodes
                                  ( ppeelListPush # tc # tr # (sDepth - 1) # links # nr # rl # plam
                                      (\cnt nextRoot nextDepth -> self # rest # (steps + cnt) # nextRoot # nextDepth # acc)
                                  )
                                  ( \_ _ ->
                                      ppeelListInline # tc # links # headNodes # nr # rl # acc # plam
                                        ( \cnt remRoot remLen acc' ->
                                            pif
                                              (remLen #== 0)
                                              ( pguard (remRoot #== pconstant emptyDataListRoot) $
                                                  self # rest # (steps + cnt) # tr # (sDepth - 1) # acc'
                                              )
                                              ( plet
                                                  (phashMemStackNode # 1 # tc # remRoot # remLen # tr)
                                                  (\pushed -> self # rest # (steps + cnt) # pushed # sDepth # acc')
                                              )
                                        )
                                  )
                        , -- 2: ValueSpineFrame op [topFrame, pairLinks, innerMapNodes]
                          pguard (fk #== 2 #&& 0 #< rl) $
                            ppeelValuePolicies # (pasList # arg1D) # (pasList # arg2D) # nr # rl # acc # plam
                              ( \cnt remRoot remLen acc' ->
                                  pif
                                    (remLen #== 0)
                                    ( pguard (remRoot #== pconstant emptyDataPairRoot) $
                                        self # rest # (steps + cnt) # tr # (sDepth - 1) # acc'
                                    )
                                    ( plet
                                        (phashMemStackNode # 2 # pconstant valueTypeCbor # remRoot # remLen # tr)
                                        (\pushed -> self # rest # (steps + cnt) # pushed # sDepth # acc')
                                    )
                              )
                        ]
                _ -> \_ -> perror
        )
  )
    # ops
    # 0
    # initRoot
    # initDepth
    # initAcc

-- Loop advancer (@cek_core_semantic_memory_loop@) ------------------------------

-- | Unpack @MemHopV1 = Constr 0 [startOpt, List ops]@.
withMemHop :: Term s PData -> (Term s PData -> Term s (PBuiltinList PData) -> Term s r) -> Term s r
withMemHop hop k =
  pconstr hop $ \hCtor hFs ->
    pguard (hCtor #== 0) $
      pfieldsN 2 hFs $ \case
        [startOpt, opsD] -> \hMore -> pnoMore hMore (k startOpt (pasList # opsD))
        _ -> \_ -> perror

-- | Unpack @Some(MemStartV1 { srcNode, links })@.
withMemStart :: Term s PData -> (Term s PData -> Term s (PBuiltinList PData) -> Term s r) -> Term s r
withMemStart startOpt k =
  pconstr startOpt $ \oCtor oFs ->
    pguard (oCtor #== 0) $
      pfieldsN 1 oFs $ \case
        [st] -> \oMore ->
          pnoMore oMore $
            pconstr st $ \sCtor sFs ->
              pguard (sCtor #== 0) $
                pfieldsN 2 sFs $ \case
                  [srcNode, linksD] -> \sMore -> pnoMore sMore (k srcNode (pasList # linksD))
                  _ -> \_ -> perror
        _ -> \_ -> perror

-- | Require @startOpt == None@.
requireNoStart :: Term s PData -> Term s r -> Term s r
requireNoStart startOpt rest =
  pconstr startOpt $ \oCtor oFs -> pguard (oCtor #== 1) (pnoMore oFs rest)

-- | Check @SemanticConstantValue@ summary & memory bounds and validate @type_cbor@.
checkSemanticValid :: Term s PByteString -> Term s PData -> Term s PInteger -> Term s r -> Term s r
checkSemanticValid tc summary mem rest =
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

-- | Build @DataSummaryV1@ for the head element of a @DataListNodeV1@.
headSummaryOf :: Term s PData -> Term s PData
headSummaryOf link =
  pats [0, 1, 2] (pconstrFields link) $ \case
    [hD, clD, mD] -> pconstrOf 0 [hD, clD, mD]
    _ -> perror

-- | Build tail @DataSequenceSummaryV1@ from a @DataListNodeV1@.
tailSeqOf :: Term s PData -> Term s PData
tailSeqOf link =
  pats [1, 2, 3, 4, 5, 6] (pconstrFields link) $ \case
    [hclD, hmD, trD, lenD, pclD, mD] ->
      pconstrOf 0 [trD, pI (pasInt # lenD - 1), pI (pasInt # pclD - pasInt # hclD), pI (pasInt # mD - pasInt # hmD)]
    _ -> perror

-- | Verify @ListData@ node and extract its first link (requiring @cnt > 0@).
openNonEmptyList ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s r) ->
  Term s r
openNonEmptyList payload srcNode links k =
  pnonEmpty links $ \firstLink lRest ->
    pnoMore lRest $
      pconstr srcNode $ \nt nfs ->
        pguard (nt #== 3 #&& 0 #< pasInt # pat 0 nfs #&& ptopNodeMatches # payload # srcNode # psome firstLink # pnone) $
          k firstLink

{- | Verify @Pair@ @ConstrSmallData(0, 2)@ node and its two @DataListNodeV1@ links.
Once 'ptopNodeMatches' succeeds on @ConstrSmallData(0, 2)@, the authentication
chain @ptopNodeMatches -> pverifyDataNode -> pverifyConstrSmallDataNode -> plistMatches@
has already verified @phashDataListNode # firstLink == flr@ and @len1 == 2@,
so only the second link needs to be authenticated via 'verifySecond'.
-}
openPairNode ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
openPairNode payload srcNode links k =
  pfieldsN 2 links $ \case
    [firstLink, secondLink] -> \lRest ->
      pnoMore lRest $
        pconstr srcNode $ \nt nfs ->
          pguard (nt #== 0) $
            pats [0, 1] nfs $ \case
              [cD, fcD] ->
                pguard
                  ( pasInt # cD #== 0
                      #&& pasInt # fcD #== 2
                      #&& ptopNodeMatches # payload # srcNode # psome firstLink # pnone
                  )
                  $ verifySecond (pasByteStr # pat 3 (pconstrFields firstLink)) secondLink (\_ -> k firstLink secondLink)
              _ -> perror
    _ -> \_ -> perror

-- | Initial stack root for folding a single @NodeFrame@ of @(tc, summary)@.
seedNodeStack :: Term s PByteString -> Term s PData -> Term s PByteString
seedNodeStack tc summary =
  phashMemStackNode # 0 # tc # (pasByteStr # pat 0 (pconstrFields summary)) # 0 # pconstant emptyMemStackRoot

-- | Expected certified memory for Mode A (semantic list/pair builtin arm 31:
-- tags @29, 30, 33, 34@; @mkCons@ 32 is O(1) in @cek_core_semantic_list_construct@).
expectedBuiltinMem :: Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PInteger
expectedBuiltinMem tag args resVal =
  pfieldsN 1 args $ \case
    [srcVal] -> \m ->
      pnoMore m $
        plet (pasInt # pat 2 (pconstrFields srcVal)) $ \srcMem ->
          plet (pasInt # pat 2 (pconstrFields resVal)) $ \resMem ->
            pguard (0 #<= resMem #&& resMem #<= srcMem) $
              pif (tag #== 34) (srcMem - resMem) resMem
    _ -> \_ -> perror

{- | @advance_semantic_memory_v1(bound, arm, inner, witness, hop, from, end)@.
Plugs directly into 'Midgard.Lib.Cek.SemanticChain.pcontinueLoop' for:

* Arm @31@ \/ Group @5@ \/ Progress @3@ (reached via @cek_core_builtin_budget@
  slot @18@ with @mat = Constr 1 []@): semantic @fstPair@ (29), @sndPair@ (30),
  @headList@ (33), @tailList@ (34) on arbitrary nested types;
* Arm @41@ \/ Group @15@ \/ Progress @0@ (reached via @cek_core_step_semantic_v1@
  with @material = Constr 1 []@): PV11 @CaseConstant@ on arbitrary nested
  non-empty @List<T>@ and @Pair<A, B>@.
-}
padvanceSemanticMemory ::
  Term
    s
    ( PData
        :--> PInteger
        :--> PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvanceSemanticMemory = phoistAcyclic $ plam $ \bound arm inner witness hop fromOpt end ->
  withMemHop hop $ \startOpt ops ->
    pif
      (arm #== 31)
      -- Mode A: Semantic list/pair builtins (arm 31, group 5, prog 3, mat = Constr 1 [])
      ( pconstr witness $ \wCtor wFs ->
          pguard (wCtor #== 31) $
            pfieldsN 4 wFs $ \case
              [tagD, _, _, matD] -> \wMore ->
                pnoMore wMore $
                  pconstr matD $ \mTag mFs ->
                    pguard (mTag #== 1) $
                      pnoMore mFs $
                        pconstr inner $ \fCtor fFs ->
                          pguard (fCtor #== 0) $
                            pfieldsN 3 fFs $ \case
                              [_, argsD, resVal] -> \fMore ->
                                pnoMore fMore $
                                  plet (pasInt # tagD) $ \tag ->
                                    plet (pasList # argsD) $ \args ->
                                      plet (expectedBuiltinMem tag args resVal) $ \expMem ->
                                        plet
                                          ( plam $ \fromCur targetTc targetSum sRoot sDepth acc expectedMem ->
                                              pfoldMemSteps # ops # sRoot # sDepth # acc # plam
                                                ( \steps nextRoot nextDepth nextAcc ->
                                                    pguard (end #== fromCur + steps) $
                                                      pif
                                                        (nextDepth #== 0)
                                                        (pguard (nextRoot #== pconstant emptyMemStackRoot #&& nextAcc #== expectedMem) (pcon PNothing))
                                                        (pcon (PJust (pconstrOf 0 [pB targetTc, targetSum, pB nextRoot, pI nextDepth, pI nextAcc])))
                                                )
                                          )
                                          $ \runStandard ->
                                            pmatch fromOpt $ \case
                                              PNothing ->
                                                withMemStart startOpt $ \srcNode links ->
                                                  pwithSemanticConstant # resVal # plam
                                                    ( \resTc resSum _ ->
                                                        pfieldsN 1 args $ \case
                                                          [srcVal] -> \aMore ->
                                                            pnoMore aMore $
                                                              pwithSemanticConstant # srcVal # plam
                                                                ( \srcTc srcSum _ ->
                                                                    pif
                                                                      (tag #== 33 #|| tag #== 34)
                                                                      ( pguard (pbyteAt srcTc 1 #== 5) $
                                                                          openNonEmptyList srcSum srcNode links $ \firstLink ->
                                                                            plet (plistElemTypeCbor srcTc) $ \elemTc ->
                                                                              plet (headSummaryOf firstLink) $ \headSum ->
                                                                                pif
                                                                                  (tag #== 33)
                                                                                  ( pguard (resTc #== elemTc #&& psameSummary # resSum # headSum) $
                                                                                      runStandard # 0 # elemTc # headSum # seedNodeStack elemTc headSum # 1 # 0 # expMem
                                                                                  )
                                                                                  ( pguard (resTc #== srcTc #&& psameSummary # resSum # (plistDataSummary # tailSeqOf firstLink)) $
                                                                                      runStandard # 0 # elemTc # headSum # seedNodeStack elemTc headSum # 1 # 0 # expMem
                                                                                  )
                                                                      )
                                                                      ( pguard (tag #== 29 #|| tag #== 30) $
                                                                          pguard (pbyteAt srcTc 1 #== 6) $
                                                                            openPairNode srcSum srcNode links $ \link1 link2 ->
                                                                              ppairSplitTypeCbor # srcTc # plam
                                                                                ( \tc1 tc2 ->
                                                                                    plet (pif (tag #== 29) tc1 tc2) $ \compTc ->
                                                                                      plet (headSummaryOf (pif (tag #== 29) link1 link2)) $ \compSum ->
                                                                                        pguard (resTc #== compTc #&& psameSummary # resSum # compSum) $
                                                                                          runStandard # 0 # compTc # compSum # seedNodeStack compTc compSum # 1 # 0 # expMem
                                                                                )
                                                                      )
                                                                )
                                                          _ -> \_ -> perror
                                                    )
                                              PJust pair ->
                                                requireNoStart startOpt $
                                                  pmatch pair $ \case
                                                    PPair fromCur stData ->
                                                      pconstr stData $ \sCtor sFs ->
                                                        pguard (sCtor #== 0) $
                                                          pfieldsN 5 sFs $ \case
                                                            [tcD, sumD, srD, sdD, accD] -> \sMore ->
                                                              pnoMore sMore $
                                                                runStandard
                                                                  # fromCur
                                                                  # (pasByteStr # tcD)
                                                                  # sumD
                                                                  # (pasByteStr # srD)
                                                                  # (pasInt # sdD)
                                                                  # (pasInt # accD)
                                                                  # expMem
                                                            _ -> \_ -> perror
                              _ -> \_ -> perror
              _ -> \_ -> perror
      )
      -- Mode B: PV11 CaseConstant on nested List<T> / Pair<A, B> (arm 41, group 15, prog 0, mat = Constr 1 [])
      ( pguard (arm #== 41) $
          pats [1, 2] (pconstrFields bound) $ \case
            [pre, post] ->
              pconstr witness $ \wCtor wFs ->
                pguard (wCtor #== 41) $
                  pfieldsN 6 wFs $ \case
                    [scrutinee, matD, brCountD, brRootD, envRootD, tailContD] -> \wMore ->
                      pnoMore wMore $
                        pconstr matD $ \mTag mFs ->
                          pguard (mTag #== 1) $
                            pnoMore mFs $
                              plet (pasInt # brCountD) $ \brCount ->
                                plet (pasByteStr # brRootD) $ \brRoot ->
                                  plet (pasByteStr # envRootD) $ \envRoot ->
                                    plet (pasByteStr # tailContD) $ \tailCont ->
                                      pwithSemanticConstant # scrutinee # plam
                                        ( \srcTc srcSum srcMem ->
                                            plet
                                              ( plam $ \fromCur tc1 sum1 sRoot sDepth acc tc2 sum2 ->
                                                  pfoldMemSteps # ops # sRoot # sDepth # acc # plam
                                                    ( \steps nextRoot nextDepth nextAcc ->
                                                        pguard (end #== fromCur + steps) $
                                                          pif
                                                            (nextDepth #== 0)
                                                            ( pguard (nextRoot #== pconstant emptyMemStackRoot #&& nextAcc #<= srcMem) $
                                                                plet (psemanticConstantRoot # tc1 # sum1 # nextAcc) $ \r1 ->
                                                                  plet (psemanticConstantRoot # tc2 # sum2 # (srcMem - nextAcc)) $ \r2 ->
                                                                    plet (psequenceNode # r2 # (psequenceNode # r1 # pconstant emptySequenceRoot # 1) # 2) $ \valRoot ->
                                                                      pats [1, 6, 7] (pconstrFields pre) $ \case
                                                                        [preIdxD, preCpuD, preMemD] ->
                                                                          pguard
                                                                            ( ppostIs
                                                                                # post
                                                                                # pconstant modeCaseSelect
                                                                                # (pasInt # preIdxD)
                                                                                # brRoot
                                                                                # valRoot
                                                                                # (phashCaseSelectContinuation # envRoot # tailCont # 2)
                                                                                # 0
                                                                                # (pasInt # preCpuD)
                                                                                # (pasInt # preMemD)
                                                                            )
                                                                            (pcon PNothing)
                                                                        _ -> perror
                                                            )
                                                            ( pcon
                                                                ( PJust
                                                                    (pconstrOf 1 [pB tc1, sum1, pB nextRoot, pI nextDepth, pI nextAcc, pB tc2, sum2])
                                                                )
                                                            )
                                                    )
                                              )
                                              $ \runCase ->
                                                pmatch fromOpt $ \case
                                                  PNothing ->
                                                    withMemStart startOpt $ \srcNode links ->
                                                      checkSemanticValid srcTc srcSum srcMem $
                                                        pats [0, 2, 3, 4, 5] (pconstrFields pre) $ \case
                                                          [modeD, focusD, preEnvD, preContD, auxD] ->
                                                            pguard
                                                              ( pasInt # modeD #== pconstant modeReturn
                                                                  #&& pasByteStr # preEnvD #== pconstant emptyEnvironmentRoot
                                                                  #&& pasInt # auxD #== 0
                                                                  #&& pasByteStr # focusD #== psemanticConstantRoot # srcTc # srcSum # srcMem
                                                                  #&& pasByteStr # preContD #== phashCaseContinuation # brCount # brRoot # envRoot # tailCont
                                                              )
                                                              $ plet (pbyteAt srcTc 1)
                                                              $ \b1 ->
                                                                pif
                                                                  (b1 #== 5)
                                                                  ( pguard (brCount #== 1 #|| brCount #== 2) $
                                                                      openNonEmptyList srcSum srcNode links $ \firstLink ->
                                                                        plet (plistElemTypeCbor srcTc) $ \elemTc ->
                                                                          plet (headSummaryOf firstLink) $ \headSum ->
                                                                            plet (plistDataSummary # tailSeqOf firstLink) $ \tailSum ->
                                                                              runCase # 0 # elemTc # headSum # seedNodeStack elemTc headSum # 1 # 0 # srcTc # tailSum
                                                                  )
                                                                  ( pguard (b1 #== 6 #&& brCount #== 1) $
                                                                      openPairNode srcSum srcNode links $ \link1 link2 ->
                                                                        ppairSplitTypeCbor # srcTc # plam
                                                                          ( \tc1 tc2 ->
                                                                              plet (headSummaryOf link1) $ \sum1 ->
                                                                                plet (headSummaryOf link2) $ \sum2 ->
                                                                                  runCase # 0 # tc1 # sum1 # seedNodeStack tc1 sum1 # 1 # 0 # tc2 # sum2
                                                                          )
                                                                  )
                                                          _ -> perror
                                                  PJust pair ->
                                                    requireNoStart startOpt $
                                                      pmatch pair $ \case
                                                        PPair fromCur stData ->
                                                          pconstr stData $ \sCtor sFs ->
                                                            pguard (sCtor #== 1) $
                                                              pfieldsN 7 sFs $ \case
                                                                [tc1D, sum1, srD, sdD, accD, tc2D, sum2] -> \sMore ->
                                                                  pnoMore sMore $
                                                                    runCase
                                                                      # fromCur
                                                                      # (pasByteStr # tc1D)
                                                                      # sum1
                                                                      # (pasByteStr # srD)
                                                                      # (pasInt # sdD)
                                                                      # (pasInt # accD)
                                                                      # (pasByteStr # tc2D)
                                                                      # sum2
                                                                _ -> \_ -> perror
                                        )
                    _ -> \_ -> perror
            _ -> perror
      )
