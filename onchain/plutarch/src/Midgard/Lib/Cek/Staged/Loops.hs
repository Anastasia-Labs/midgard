{- | Resumable loop steps for @serialiseData@ and @writeBits@ from
@onchain/aiken/lib/midgard/cek-serialise-loop-v1.ak@ and
@onchain/aiken/lib/midgard/cek-write-bits-loop-v1.ak@ (K159 — completing 100%
of every @cek-*@ kernel module in Midgard):

* @cek-serialise-loop-v1.ak@ (100%): 'initialSerialiseState',
  'padvanceSerialise';
* @cek-write-bits-loop-v1.ak@ (100%): 'padvanceWriteBits',
  'padvanceWriteBitsFailure'.

All three loop advancers take @PMaybe (PPair PInteger PData)@ and return
@PMaybe PData@ so they plug directly into
'Midgard.Lib.Cek.SemanticChain.pcontinueLoop' (which enforces D2 sibling-thread
uniqueness via 'Midgard.FaultProof.Thread.pthreadInput').

Key optimisations over Aiken:

* 'padvanceSerialise' appends unboxed @PByteString@ chunks directly via
  'pappendChunk' (avoiding @B@-data boxing) and reuses 'poperandChunks' for
  @fresh_chunks@.
* 'padvanceWriteBits' and 'padvanceWriteBitsFailure' hash integer list items
  directly through 'pintegerNode' (avoiding intermediate @IntegerData@ Data
  constructors) and verify @bound.post@ field-by-field through 'ppostIs'
  (avoiding intermediate @MachineStateV1@ Data allocation and @equalsData@).
* All shared step continuations are @plet@-bound lambdas to avoid UPLC code
  duplication across first-hop vs continuation-hop branches.
-}
module Midgard.Lib.Cek.Staged.Loops (
  -- * @cek_serialise_loop_v1@
  padvanceSerialise,

  -- * @cek_write_bits_loop_v1@
  padvanceWriteBits,
  padvanceWriteBitsFailure,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cek.Budget (pwriteBitsBudget)
import Midgard.Lib.Cek.Machine.Core (
  errorBuiltinFailure,
  modeHaltError,
  modeReturn,
  ppostIs,
 )
import Midgard.Lib.Cek.Proof.Machine (
  emptyContinuationRoot,
  emptyEnvironmentRoot,
  errorTermRoot,
 )
import Midgard.Lib.Cek.Staged.Arm (
  bytesTypeCbor,
  falseResultData,
  pisSemanticConstant,
  psameSummary,
  pwithSemanticConstant,
  trueResultData,
 )
import Midgard.Lib.Cek.Staged.Blob (
  pcollectRuns,
  pconcatBalancedBS,
  pflatRoot,
  poperandChunks,
 )
import Midgard.Lib.CekData (
  emptyDataListRoot,
  pbytesDataCborLength,
  pbytesDataSummary,
  pbytesMemory,
  phashDataNode,
  pintegerMemory,
  pprependDataListSummary,
 )
import Midgard.Lib.Context (pindexFrom0, poutRefEq)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.DataWalk.Serialise (
  emptyFrontier,
  pappendChunk,
  pbytesLeaf,
  pfrontierRoot,
  prun,
 )
import Midgard.Lib.DataWalk.Summary (emptyStackRoot, pchain, rootFrame)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (pintegerNode)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants --------------------------------------------------------------------

dataTypeCbor, indicesTypeCbor :: ByteString
dataTypeCbor = "\x9f\x08\xff"
indicesTypeCbor = "\x9f\x05\x00\xff"

pwriteBits :: Term s (PByteString :--> PBuiltinList PInteger :--> PBool :--> PByteString)
pwriteBits = punsafeBuiltin PLC.WriteBits

-- Serialise loop (@cek_serialise_loop_v1@) -------------------------------------

ptailOf :: Term s (PBuiltinList PByteString :--> PInteger :--> PBuiltinList PByteString)
ptailOf = phoistAcyclic $ pfix $ \self -> plam $ \chunks off ->
  pnonEmpty chunks $ \chunk rest ->
    plet (plengthBS # chunk) $ \sz ->
      pif
        (sz #<= off)
        (self # rest # (off - sz))
        (pconsBuiltin # (psliceBS # off # (sz - off) # chunk) # rest)

pappendChunksBS :: Term s (PData :--> PBuiltinList PByteString :--> PData)
pappendChunksBS = phoistAcyclic $ pfix $ \self -> plam $ \frontier chunks ->
  pcaseList chunks frontier $ \c rest -> self # (pappendChunk # frontier # c) # rest

pappendBS :: Term s (PBuiltinList PByteString :--> PBuiltinList PByteString :--> PBuiltinList PByteString)
pappendBS = phoistAcyclic $ pfix $ \self -> plam $ \xs ys ->
  pcaseList xs ys (\h t -> pconsBuiltin # h # (self # t # ys))

pchunksLength :: Term s (PBuiltinList PByteString :--> PInteger)
pchunksLength = phoistAcyclic $ plam $ \xs ->
  (pfix $ \self -> plam $ \ys acc -> pcaseList ys acc (\c rest -> self # rest # (acc + plengthBS # c))) # xs # 0

-- | Last element of a non-empty list, or @PNothing@.
plastData :: Term s (PBuiltinList PData :--> PMaybe PData)
plastData = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNothing) $ \h t ->
    pcaseList t (pcon (PJust h)) (\_ _ -> self # t)

{- | @cek_serialise_loop_v1.advance_serialise_v1(inner, hop, reference_inputs,
from, end)@.
-}
padvanceSerialise ::
  Term
    s
    ( PData
        :--> PData
        :--> PBuiltinList PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvanceSerialise = phoistAcyclic $ plam $ \inner hop refInputs fromOpt end ->
  pconstr inner $ \fCtor fFs ->
    pguard (fCtor #== 0) $
      pfieldsN 3 fFs $ \case
        [_, argsD, resVal] -> \fMore ->
          pnoMore fMore $
            pwithSemanticConstant # resVal # plam
              ( \resType resPayload resMem ->
                  plet
                    ( plam $ \cursor frame stackRoot frontier carryOpt ->
                        pguard (cursor #< end #&& end #<= 16 * resMem) $
                          pconstr hop $ \hCtor hFs ->
                            pguard (hCtor #== 0) $
                              pfieldsN 4 hFs $ \case
                                [refsD, orderD, restoreD, baseD] -> \hMore ->
                                  pnoMore hMore $
                                    plet (pasList # refsD) $ \refs ->
                                      plet (pcollectRuns # refInputs # refs) $ \runs ->
                                        plet (pasList # orderD) $ \order ->
                                          plet
                                            ( plam $ \tailPieces fresh ->
                                                plet (poperandChunks # runs # fresh) $ \freshChunks ->
                                                  plet (pappendChunksBS # frontier # freshChunks) $ \frontier' ->
                                                    plet (pconcatBalancedBS # (pappendBS # tailPieces # freshChunks)) $ \window ->
                                                      plet (plengthBS # window) $ \sz ->
                                                        plet (pasList # restoreD) $ \restore ->
                                                          plet (pasByteStr # baseD) $ \base ->
                                                            pguard (pchain # restore # base #== stackRoot) $
                                                              prun
                                                                window
                                                                0
                                                                frame
                                                                restore
                                                                sz
                                                                (end - cursor)
                                                                ( \at nextFrame nextStack ->
                                                                    plet
                                                                      ( pif
                                                                          (at #== sz)
                                                                          (pconstant (Constr 1 []))
                                                                          ( pmatch (plastData # fresh) $ \case
                                                                              PNothing ->
                                                                                pconstr carryOpt $ \cCtor cFs ->
                                                                                  pguard (cCtor #== 0) $
                                                                                    pfieldsN 1 cFs $ \case
                                                                                      [cVal] -> \cMore ->
                                                                                        pnoMore cMore $
                                                                                          pconstr cVal $ \vCtor vFs ->
                                                                                            pguard (vCtor #== 0) $
                                                                                              pfieldsN 2 vFs $ \case
                                                                                                [carriedRef, offD] -> \vMore ->
                                                                                                  pnoMore vMore $
                                                                                                    pconstrOf 0 [pconstrOf 0 [carriedRef, pI (pasInt # offD + at)]]
                                                                                                _ -> \_ -> perror
                                                                                      _ -> \_ -> perror
                                                                              PJust lastD ->
                                                                                plet (pasInt # lastD) $ \lastIdx ->
                                                                                  plet (sz - pchunksLength # pindexFrom0 lastIdx runs) $ \start ->
                                                                                    pguard (start #<= at) $
                                                                                      pconstrOf 0 [pconstrOf 0 [pindexFrom0 lastIdx refs, pI (at - start)]]
                                                                          )
                                                                      )
                                                                      $ \nextCarry ->
                                                                        pcon
                                                                          ( PJust
                                                                              ( pconstrOf
                                                                                  0
                                                                                  [ nextFrame
                                                                                  , pB (pchain # nextStack # base)
                                                                                  , frontier'
                                                                                  , nextCarry
                                                                                  ]
                                                                              )
                                                                          )
                                                                )
                                                                ( \summary ->
                                                                    pnonEmpty (pasList # argsD) $ \arg0 argRest ->
                                                                      pnoMore argRest $
                                                                        pwithSemanticConstant # arg0 # plam
                                                                          ( \argType argPayload argMem ->
                                                                              plet (pasInt # pat 1 (pconstrFields frontier')) $ \len ->
                                                                                pguard
                                                                                  ( argType #== pconstant dataTypeCbor
                                                                                      #&& psameSummary # argPayload # summary
                                                                                      #&& argMem #== pasInt # pat 2 (pconstrFields summary)
                                                                                      #&& resType #== pconstant bytesTypeCbor
                                                                                      #&& psameSummary # resPayload # (pbytesLeaf # (pfrontierRoot # frontier') # len # (pbytesDataCborLength # len))
                                                                                      #&& resMem #== pbytesMemory # len
                                                                                  )
                                                                                  (pcon PNothing)
                                                                          )
                                                                )
                                                                perror
                                            )
                                            $ \withTailFresh ->
                                              pconstr carryOpt $ \cCtor cFs ->
                                                pcaseInt
                                                  cCtor
                                                  [ pfieldsN 1 cFs $ \case
                                                      [cVal] -> \cMore ->
                                                        pnoMore cMore $
                                                          pconstr cVal $ \vCtor vFs ->
                                                            pguard (vCtor #== 0) $
                                                              pfieldsN 2 vFs $ \case
                                                                [carriedRef, offD] -> \vMore ->
                                                                  pnoMore vMore $
                                                                    pnonEmpty order $ \firstD restOrder ->
                                                                      plet (pasInt # firstD) $ \firstIdx ->
                                                                        pguard (poutRefEq # pindexFrom0 firstIdx refs # carriedRef) $
                                                                          withTailFresh # (ptailOf # pindexFrom0 firstIdx runs # (pasInt # offD)) # restOrder
                                                                _ -> \_ -> perror
                                                      _ -> \_ -> perror
                                                  , pnoMore cFs (withTailFresh # pcon PNil # order)
                                                  ]
                                _ -> \_ -> perror
                    )
                    $ \withState ->
                      pmatch fromOpt $ \case
                        PNothing ->
                          withState # 0 # rootFrame # pconstant emptyStackRoot # emptyFrontier # pconstant (Constr 1 [])
                        PJust pair ->
                          pmatch pair $ \case
                            PPair fromCursor fromStateData ->
                              pconstr fromStateData $ \sCtor sFs ->
                                pguard (sCtor #== 0) $
                                  pfieldsN 4 sFs $ \case
                                    [frame, stackRootD, frontier, carryOpt] -> \sMore ->
                                      pnoMore sMore $
                                        withState # fromCursor # frame # (pasByteStr # stackRootD) # frontier # carryOpt
                                    _ -> \_ -> perror
              )
        _ -> \_ -> perror

-- Write-bits loop (@cek_write_bits_loop_v1@) -----------------------------------

-- | @integer_item_v1(value)@ directly via 'pintegerNode' (no intermediate @IntegerData@ wrapper).
pintegerItem :: Term s (PData :--> PInteger :--> PData)
pintegerItem = phoistAcyclic $ plam $ \itemD val ->
  plet (pserialiseData # itemD) $ \intCbor ->
    pintegerNode # (pflatRoot # intCbor) # (plengthBS # intCbor) # (4 + pintegerMemory # val)

{- | Walk @items@ (Data @I@ list) once: return @(openedCount, unboxedInts,
openedRoot)@ by folding right onto @tailSummary@ while unboxing and counting.
-}
popenItems ::
  Term s (PBuiltinList PData :--> PData :--> (PInteger :--> PBuiltinList PInteger :--> PByteString :--> r) :--> r)
popenItems = phoistAcyclic $ plam $ \items tailSummary k ->
  let go = pfix $ \self -> plam $ \xs kont ->
        pcaseList
          xs
          (kont # 0 # pcon PNil # tailSummary)
          ( \itemD rest ->
              plet (pasInt # itemD) $ \val ->
                self # rest # plam (\cnt ints restSum -> kont # (cnt + 1) # (pconsBuiltin # val # ints) # (pprependDataListSummary # (pintegerItem # itemD # val) # restSum))
          )
   in go # items # plam (\cnt ints seqSum -> k # cnt # ints # (pasByteStr # pat 0 (pconstrFields seqSum)))

-- | Check @input@'s payload matches @bytes_data_summary_v1(length bytes, flat_root bytes)@.
pinputMatches :: Term s (PData :--> PByteString :--> PBool)
pinputMatches = phoistAcyclic $ plam $ \payload bytes ->
  psameSummary # payload # (pbytesDataSummary # (plengthBS # bytes) # (pflatRoot # bytes))

-- | Check @indices@' payload root matches @hash_data_node_v1(ListData { ... })@.
pindicesOpen :: Term s (PData :--> PInteger :--> PByteString :--> PBool)
pindicesOpen = phoistAcyclic $ plam $ \payload itemsCount itemsRoot ->
  pats [0, 1, 2] (pconstrFields payload) $ \case
    [rootD, cborLenD, memD] ->
      pasByteStr # rootD
        #== (phashDataNode # pconstrOf 3 [pI itemsCount, pB itemsRoot, cborLenD, memD])
    _ -> perror

-- | Unpack @WriteBitsHopV1 { start, items, tail }@.
withWriteBitsHop ::
  Term s PData ->
  (Term s PData -> Term s (PBuiltinList PData) -> Term s PData -> Term s r) ->
  Term s r
withWriteBitsHop hop k =
  pconstr hop $ \ctor fs ->
    pguard (ctor #== 0) $
      pfieldsN 3 fs $ \case
        [startOpt, itemsD, tailSum] -> \more ->
          pnoMore more (k startOpt (pasList # itemsD) tailSum)
        _ -> \_ -> perror

-- | Unpack @Some(WriteBitsStartV1 { input, items_count, items_root })@.
withWriteBitsStart ::
  Term s PData ->
  (Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
withWriteBitsStart startOpt k =
  pconstr startOpt $ \oCtor oFs ->
    pguard (oCtor #== 0) $
      pfieldsN 1 oFs $ \case
        [start] -> \oMore ->
          pnoMore oMore $
            pconstr start $ \sCtor sFs ->
              pguard (sCtor #== 0) $
                pfieldsN 3 sFs $ \case
                  [inpD, cntD, rootD] -> \sMore ->
                    pnoMore sMore (k (pasByteStr # inpD) (pasInt # cntD) (pasByteStr # rootD))
                  _ -> \_ -> perror
        _ -> \_ -> perror

panyOutside :: Term s (PInteger :--> PBuiltinList PInteger :--> PBool)
panyOutside = phoistAcyclic $ plam $ \bits ->
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pconstant False) (\idx rest -> idx #< 0 #|| bits #<= idx #|| self # rest)

{- | @cek_write_bits_loop_v1.advance_write_bits_v1(bound, inner, hop, from, end)@.
Success loop hop for @writeBits@ (tag 80).
-}
padvanceWriteBits ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvanceWriteBits = phoistAcyclic $ plam $ \bound inner hop fromOpt end ->
  pconstr inner $ \fCtor fFs ->
    pguard (fCtor #== 0) $
      pfieldsN 3 fFs $ \case
        [roots, argsD, resVal] -> \fMore ->
          pnoMore fMore $
            pfieldsN 3 (pasList # argsD) $ \case
              [inpVal, idxVal, bitVal] -> \aMore ->
                pnoMore aMore $
                  withWriteBitsHop hop $ \startOpt items tailSum ->
                    plet
                      ( plam $ \cursor out root count ->
                          popenItems # items # tailSum # plam
                            ( \opened itemsInts openedRoot ->
                                pguard ((0 #< opened #|| (cursor #== 0 #&& count #== 0)) #&& end #== cursor + opened #&& openedRoot #== root) $
                                  plet (bitVal #== pconstant trueResultData) $ \setBit ->
                                    pguard (setBit #|| bitVal #== pconstant falseResultData) $
                                      plet (pwriteBits # out # itemsInts # setBit) $ \out' ->
                                        plet (pasByteStr # pat 0 (pconstrFields tailSum)) $ \tailRoot ->
                                          pif
                                            (tailRoot #== pconstant emptyDataListRoot)
                                            ( pguard (end #== count) $
                                                plet (plengthBS # out') $ \len ->
                                                  plet (pbytesMemory # len) $ \mem ->
                                                    pguard
                                                      ( pisSemanticConstant
                                                          # resVal
                                                          # pconstant bytesTypeCbor
                                                          # (pbytesDataSummary # len # (pflatRoot # out'))
                                                          # mem
                                                      )
                                                      $ pwriteBitsBudget
                                                        # (pconsBuiltin # mem # (pconsBuiltin # count # (pconsBuiltin # 1 # pcon PNil)))
                                                        # plam
                                                          ( \bCpu bMem ->
                                                              pats [1, 2] (pconstrFields bound) $ \case
                                                                [pre, post] ->
                                                                  pats [1, 4, 6, 7] (pconstrFields pre) $ \case
                                                                    [preIdxD, preContD, preCpuD, preMemD] ->
                                                                      pguard
                                                                        ( ppostIs
                                                                            # post
                                                                            # pconstant modeReturn
                                                                            # (pasInt # preIdxD)
                                                                            # (pasByteStr # pat 2 (pconstrFields roots))
                                                                            # pconstant emptyEnvironmentRoot
                                                                            # (pasByteStr # preContD)
                                                                            # 0
                                                                            # (pasInt # preCpuD + bCpu)
                                                                            # (pasInt # preMemD + bMem)
                                                                        )
                                                                        (pcon PNothing)
                                                                    _ -> perror
                                                                _ -> perror
                                                          )
                                            )
                                            (pcon (PJust (pconstrOf 0 [pB out', pB tailRoot, pI count])))
                            )
                      )
                      $ \runStep ->
                        pmatch fromOpt $ \case
                          PNothing ->
                            withWriteBitsStart startOpt $ \startInput itemsCount itemsRoot ->
                              pwithSemanticConstant # inpVal # plam
                                ( \inpType inpPayload _ ->
                                    pwithSemanticConstant # idxVal # plam
                                      ( \idxType idxPayload _ ->
                                          pguard
                                            ( inpType #== pconstant bytesTypeCbor
                                                #&& pinputMatches # inpPayload # startInput
                                                #&& idxType #== pconstant indicesTypeCbor
                                                #&& pindicesOpen # idxPayload # itemsCount # itemsRoot
                                            )
                                            (runStep # 0 # startInput # itemsRoot # itemsCount)
                                      )
                                )
                          PJust pair ->
                            pmatch pair $ \case
                              PPair fromCursor fromStateData ->
                                pconstr fromStateData $ \sCtor sFs ->
                                  pguard (sCtor #== 0) $
                                    pfieldsN 3 sFs $ \case
                                      [outD, rootD, cntD] -> \sMore ->
                                        pnoMore sMore $
                                          runStep # fromCursor # (pasByteStr # outD) # (pasByteStr # rootD) # (pasInt # cntD)
                                      _ -> \_ -> perror
              _ -> \_ -> perror
        _ -> \_ -> perror

{- | @cek_write_bits_loop_v1.advance_write_bits_failure_v1(bound, witness, hop,
from, end)@. Failure loop hop for @writeBits@ (tag 80, arm 36).

Supports two @hop@ constructors:

* @Constr 0 [startOpt, items, tailSum]@: reveal 1+ integer indices and check
  whether any lies outside @[0, 8 * len)@.
* @Constr 1 [startOpt, badNode, tailSum]@: O(1) huge-integer bad-index witness
  where @badNode = Constr 4 [B cborRoot, I cborLen, I mem]@ with @mem >= 6@
  (proving @|idx| >= 2^64 >> 32,768@ max bits) prepended onto @tailSum@.
-}
padvanceWriteBitsFailure ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvanceWriteBitsFailure = phoistAcyclic $ plam $ \bound witness hop fromOpt end ->
  pconstr hop $ \hCtor hFs ->
    pfieldsN 3 hFs $ \case
      [startOpt, payloadD, tailSum] -> \hMore ->
        pnoMore hMore $
          plet
            ( pdelay $
                pats [1, 2] (pconstrFields bound) $ \case
                  [pre, post] ->
                    pats [1, 6, 7] (pconstrFields pre) $ \case
                      [preIdxD, preCpuD, preMemD] ->
                        pguard
                          ( ppostIs
                              # post
                              # pconstant modeHaltError
                              # (pasInt # preIdxD)
                              # pconstant errorTermRoot
                              # pconstant emptyEnvironmentRoot
                              # pconstant emptyContinuationRoot
                              # pconstant errorBuiltinFailure
                              # (pasInt # preCpuD)
                              # (pasInt # preMemD)
                          )
                          (pcon PNothing)
                      _ -> perror
                  _ -> perror
            )
            $ \haltFailure ->
              plet
                ( plam $ \cursor len root ->
                    pcaseInt
                      hCtor
                      [ -- 0: Constr 0 [startOpt, items, tailSum]
                        popenItems # (pasList # payloadD) # tailSum # plam
                          ( \opened itemsInts openedRoot ->
                              pguard (0 #< opened #&& end #== cursor + opened #&& openedRoot #== root) $
                                pif
                                  (panyOutside # (8 * len) # itemsInts)
                                  (pforce haltFailure)
                                  ( plet (pasByteStr # pat 0 (pconstrFields tailSum)) $ \tailRoot ->
                                      pguard (pinvert (tailRoot #== pconstant emptyDataListRoot)) $
                                        pcon (PJust (pconstrOf 0 [pI len, pB tailRoot]))
                                  )
                          )
                      , -- 1: Constr 1 [startOpt, badNode, tailSum] (O(1) huge-int mem >= 6)
                        pconstr payloadD $ \nTag nFs ->
                          pguard (nTag #== 4) $
                            pfieldsN 3 nFs $ \case
                              [_, cborLenD, memD] -> \nMore ->
                                pnoMore nMore $
                                  pguard (0 #< pasInt # cborLenD #&& 6 #<= pasInt # memD) $
                                    plet (pconstrOf 0 [pB (phashDataNode # payloadD), cborLenD, memD]) $ \headSum ->
                                      plet (pprependDataListSummary # headSum # tailSum) $ \openedSum ->
                                        pguard (end #== cursor + 1 #&& pasByteStr # pat 0 (pconstrFields openedSum) #== root) $
                                          pforce haltFailure
                              _ -> \_ -> perror
                      ]
                )
                $ \runStep ->
                  pmatch fromOpt $ \case
                    PNothing ->
                      pfieldsN 3 (pconstrFields witness) $ \case
                        [_, argsD, _] -> \wMore ->
                          pnoMore wMore $
                            pfieldsN 3 (pasList # argsD) $ \case
                              [inpVal, idxVal, _] -> \aMore ->
                                pnoMore aMore $
                                  withWriteBitsStart startOpt $ \startInput itemsCount itemsRoot ->
                                    pwithSemanticConstant # inpVal # plam
                                      ( \_ inpPayload _ ->
                                          pwithSemanticConstant # idxVal # plam
                                            ( \_ idxPayload _ ->
                                                pguard
                                                  ( pinputMatches # inpPayload # startInput
                                                      #&& pindicesOpen # idxPayload # itemsCount # itemsRoot
                                                  )
                                                  (runStep # 0 # (plengthBS # startInput) # itemsRoot)
                                            )
                                      )
                              _ -> \_ -> perror
                        _ -> \_ -> perror
                    PJust pair ->
                      pmatch pair $ \case
                        PPair fromCursor fromStateData ->
                          pconstr fromStateData $ \wCtor wFs ->
                            pguard (wCtor #== 0) $
                              pfieldsN 2 wFs $ \case
                                [lenD, rootD] -> \wMore ->
                                  pnoMore wMore (runStep # fromCursor # (pasInt # lenD) # (pasByteStr # rootD))
                                _ -> \_ -> perror
      _ -> \_ -> perror
