{- | Resumable multi-hop loop for PV11 @bls12_381_G1_multiScalarMul@ (tag 92) and
@bls12_381_G2_multiScalarMul@ (tag 93) over compacted @SemanticConstantValue@
lists of arbitrary length (including lists exceeding 9,215 B CBOR or equal-length
lists whose inline execution would exceed L1 ExUnits):

* 'padvanceMsm': arm 31 (group 5, progress 3) success loop. Peels a batch of
  @B@ scalars (verifying each lies in @[-2^4095, 2^4095 - 1]@) and
  @min(B, pointsRem)@ compressed points per hop, accumulating
  @acc := acc + s * pt@ without ever uncompressing trailing points beyond
  @scalars@, while still bound-checking any trailing scalars past @points@ per
  Plutus V3 semantics. On the final hop (@scalarsRem == 0@), verifies the
  compressed result against @bound.facts.result@ and enforces the exact PV11
  linear budget (@321837444 + 25087669 * totalScalars@, mem @18@ for G1;
  @617887431 + 67302824 * totalScalars@, mem @36@ for G2) on @bound.post@.
* 'padvanceMsmFailure': arm 36 (group 7, progress 1) failure loop. Skips
  arbitrary prefixes of @DataListNodeV1@ links in O(1) per link without opening
  skipped scalars, then halts on the witnessing out-of-bound scalar — either
  in O(1) when @IntegerData.memory >= 69@ (@|s| >= 2^4096@, zero scalar bytes
  revealed) or via 'pcanonicalIntegerLeaf' + 'poutsideSignedBound' for exact
  boundary scalars (@2^4095 <= |s| < 2^4096@) — enforcing the exact PV11 MSM
  failure budget on @bound.post@.

Both functions take @PMaybe (PPair PInteger PData)@ and return @PMaybe PData@
so they plug directly into 'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'.
-}
module Midgard.Lib.Cek.Staged.Pv11Msm (
  padvanceMsm,
  padvanceMsmFailure,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  ppostBoundHalt,
  ppostBoundReturn,
 )
import Midgard.Lib.Cek.Budget (psaturated)
import Midgard.Lib.Cek.Builtin.Bls (
  pg1Add,
  pg1Compress,
  pg1ScalarMul,
  pg1Uncompress,
  pg2Add,
  pg2Compress,
  pg2ScalarMul,
  pg2Uncompress,
  presultIsBlsG1With,
  presultIsBlsG2With,
 )
import Midgard.Lib.Cek.Builtin.Scalar (
  pcanonicalIntegerLeaf,
  poutsideSignedBound,
  ppowerOf256,
  ptopNodeMatches,
 )
import Midgard.Lib.Cek.Constant (pdecodeConstantWitness)
import Midgard.Lib.Cek.Cost (pminI)
import Midgard.Lib.CekData (
  emptyDataListRoot,
  phashDataListNode,
  phashDataNode,
  pintegerMemory,
  pprependDataListSummary,
 )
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
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (phashBlobChunk, pintegerNode)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants --------------------------------------------------------------------

listIntType, listG1Type, listG2Type :: ByteString
listIntType = "\x9f\x05\x00\xff"
listG1Type = "\x9f\x05\x09\xff"
listG2Type = "\x9f\x05\x0a\xff"

g1Infinity, g2Infinity :: ByteString
g1Infinity = BS.cons 0xc0 (BS.replicate 47 0)
g2Infinity = BS.cons 0xc0 (BS.replicate 95 0)

pnone :: Term s PData
pnone = pconstant (PD.Constr 1 [])

-- Shared MSM budget, post-state & list-opening helpers -------------------------

-- | Exact PV11 budget for @G1_multiScalarMul@ (92) and @G2_multiScalarMul@ (93).
pmsmBudget :: Term s (PBool :--> PInteger :--> (PInteger :--> PInteger :--> r) :--> r)
pmsmBudget = phoistAcyclic $ plam $ \isG1 totalScalars k ->
  pif
    isG1
    (k # (psaturated # (321837444 + totalScalars * 25087669)) # 18)
    (k # (psaturated # (617887431 + totalScalars * 67302824)) # 36)

-- | Empty-list root consistency: @count == 0@ iff @root == emptyDataListRoot@.
pemptyRootMatches :: Term s PInteger -> Term s PByteString -> Term s PBool
pemptyRootMatches cnt root =
  pif (cnt #== 0) (root #== pconstant emptyDataListRoot) (pinvert (root #== pconstant emptyDataListRoot))

-- | Verify a @ListData@ @DataSummaryV1@ opens to @(itemsCount, itemsRoot)@.
plistPayloadOpen :: Term s (PData :--> PInteger :--> PByteString :--> PBool)
plistPayloadOpen = phoistAcyclic $ plam $ \payload itemsCount itemsRoot ->
  pats [0, 1, 2] (pconstrFields payload) $ \case
    [rootD, cborLenD, memD] ->
      pemptyRootMatches itemsCount itemsRoot
        #&& pasByteStr # rootD
        #== (phashDataNode # pconstrOf 3 [pI itemsCount, pB itemsRoot, cborLenD, memD])
    _ -> perror

-- | Fast arm-31 unpacker for S5-authenticated @SemanticConstantValue@ lists
-- already bounds-checked by @cek_core_builtin_roots@.
pwithTypedSemanticListFast :: Term s (PData :--> PByteString :--> (PData :--> r) :--> r)
pwithTypedSemanticListFast = phoistAcyclic $ plam $ \val expectedType k ->
  pconstr val $ \ctor fs ->
    pguard (ctor #== 1) $
      pfieldsN 3 fs $ \case
        [tcD, payload, _] -> \more ->
          pnoMore more $
            pguard (pasByteStr # tcD #== expectedType) (k # payload)
        _ -> \_ -> perror

-- | Validate an untrusted @SemanticConstantValue@ has @expectedType@ and valid
-- summary/memory bounds, passing its @DataSummaryV1@ payload to @k@ (arm 36).
pwithTypedSemanticList :: Term s (PData :--> PByteString :--> (PData :--> r) :--> r)
pwithTypedSemanticList = phoistAcyclic $ plam $ \val expectedType k ->
  pconstr val $ \ctor fs ->
    pguard (ctor #== 1) $
      pfieldsN 3 fs $ \case
        [tcD, payload, memD] -> \more ->
          pnoMore more $
            pats [0, 1, 2] (pconstrFields payload) $ \case
              [rD, clD, smD] ->
                pguard
                  ( pasByteStr # tcD #== expectedType
                      #&& plengthBS # (pasByteStr # rD) #== 32
                      #&& 0 #<= pasInt # clD
                      #&& 0 #<= pasInt # smD
                      #&& 0 #<= pasInt # memD
                  )
                  (k # payload)
              _ -> perror
        _ -> \_ -> perror

-- | Check a @ConstantValue@ or @SemanticConstantValue@ has canonical @expectedType@.
pcheckConstantType :: Term s (PData :--> PByteString :--> PBool)
pcheckConstantType = phoistAcyclic $ plam $ \val expectedType ->
  pconstr val $ \ctor fs ->
    pcaseInt
      ctor
      [ plet (pat 0 fs) $ \w ->
          pdecodeConstantWitness w $ \_ _ ->
            pasByteStr # pat 0 (pconstrFields w) #== expectedType
      , pfieldsN 3 fs $ \case
          [tcD, payload, memD] -> \more ->
            pnoMore more $
              pats [0, 1, 2] (pconstrFields payload) $ \case
                [rD, clD, smD] ->
                  pasByteStr # tcD #== expectedType
                    #&& plengthBS # (pasByteStr # rD) #== 32
                    #&& 0 #<= pasInt # clD
                    #&& 0 #<= pasInt # smD
                    #&& 0 #<= pasInt # memD
                _ -> perror
          _ -> \_ -> perror
      ]

-- Success-mode batch openers & EC accumulators ---------------------------------

-- | Walk @items@ (Data @I@ list): enforce every scalar lies in
-- @[-2^4095, 2^4095 - 1]@ before serialising, fold right onto @tailSummary@
-- to authenticate the @DataListNodeV1@ spine, and pass
-- @(openedCount, unboxedScalars, openedRoot)@ to @k@.
popenScalars ::
  Term
    s
    ( PInteger
        :--> PBuiltinList PData
        :--> PData
        :--> (PInteger :--> PBuiltinList PInteger :--> PByteString :--> r)
        :--> r
    )
popenScalars = phoistAcyclic $ plam $ \bound512 items tailSummary k ->
  let go = pfix $ \self -> plam $ \xs kont ->
        pcaseList
          xs
          (kont # 0 # pcon PNil # tailSummary)
          ( \itemD rest ->
              plet (pasInt # itemD) $ \val ->
                pguard (pinvert (poutsideSignedBound # val # bound512)) $
                  plet (pserialiseData # itemD) $ \intCbor ->
                    plet (pintegerNode # (phashBlobChunk # intCbor) # (plengthBS # intCbor) # (4 + pintegerMemory # val)) $ \itemSum ->
                      self # rest # plam (\cnt ints restSum -> kont # (cnt + 1) # (pconsBuiltin # val # ints) # (pprependDataListSummary # itemSum # restSum))
          )
   in go # items # plam (\cnt ints seqSum -> k # cnt # ints # (pasByteStr # pat 0 (pconstrFields seqSum)))

-- | Fixed-header @BytesData@ @DataSummaryV1@ of a 48-byte G1 or 96-byte G2 point.
ppointSummary :: Term s (PBool :--> PByteString :--> PData)
ppointSummary = phoistAcyclic $ plam $ \isG1 bs ->
  pif
    isG1
    ( pguard (plengthBS # bs #== 48) $
        plet (pblake2b_256 # (pconstant "MidgardCekBlobChunkV1\x58\x30" <> bs)) $ \chunkRoot ->
          plet (pblake2b_256 # (pconstant "MidgardCekDataNodeV1\x85\x05\x58\x20" <> chunkRoot <> pconstant "\x18\x30\x18\x32\x0a")) $ \nodeHash ->
            pconstrOf 0 [pB nodeHash, pI 50, pI 10]
    )
    ( pguard (plengthBS # bs #== 96) $
        plet (pblake2b_256 # (pconstant "MidgardCekBlobChunkV1\x58\x60" <> bs)) $ \chunkRoot ->
          plet (pblake2b_256 # (pconstant "MidgardCekDataNodeV1\x85\x05\x58\x20" <> chunkRoot <> pconstant "\x18\x60\x18\x66\x10")) $ \nodeHash ->
            pconstrOf 0 [pB nodeHash, pI 102, pI 16]
    )

-- | Walk @items@ (Data @B@ list of compressed G1/G2 points) right-to-left onto
-- @tailSummary@, passing @(openedCount, unboxedPoints, openedRoot)@ to @k@.
popenPoints ::
  Term
    s
    ( PBool
        :--> PBuiltinList PData
        :--> PData
        :--> (PInteger :--> PBuiltinList PByteString :--> PByteString :--> r)
        :--> r
    )
popenPoints = phoistAcyclic $ plam $ \isG1 items tailSummary k ->
  let go = pfix $ \self -> plam $ \xs kont ->
        pcaseList
          xs
          (kont # 0 # pcon PNil # tailSummary)
          ( \itemD rest ->
              plet (pasByteStr # itemD) $ \bs ->
                plet (ppointSummary # isG1 # bs) $ \ptSum ->
                  self # rest # plam (\cnt pts restSum -> kont # (cnt + 1) # (pconsBuiltin # bs # pts) # (pprependDataListSummary # ptSum # restSum))
          )
   in go # items # plam (\cnt pts seqSum -> k # cnt # pts # (pasByteStr # pat 0 (pconstrFields seqSum)))

-- | Accumulate @acc := acc + sum_i (s_i * uncompress(pt_i))@ on G1.
paccG1 :: Term s (PByteString :--> PBuiltinList PInteger :--> PBuiltinList PByteString :--> PByteString)
paccG1 = phoistAcyclic $ plam $ \accBytes scalars pts ->
  pcaseList
    pts
    accBytes
    ( \_ _ ->
        pg1Compress
          # ( ( pfix $ \self -> plam $ \acc scs ps ->
                  pcaseList
                    ps
                    acc
                    ( \pt ptRest ->
                        pnonEmpty scs $ \s scRest ->
                          self # (pg1Add # acc # (pg1ScalarMul # s # (pg1Uncompress # pt))) # scRest # ptRest
                    )
              )
                # (pg1Uncompress # accBytes)
                # scalars
                # pts
            )
    )

-- | Accumulate @acc := acc + sum_i (s_i * uncompress(pt_i))@ on G2.
paccG2 :: Term s (PByteString :--> PBuiltinList PInteger :--> PBuiltinList PByteString :--> PByteString)
paccG2 = phoistAcyclic $ plam $ \accBytes scalars pts ->
  pcaseList
    pts
    accBytes
    ( \_ _ ->
        pg2Compress
          # ( ( pfix $ \self -> plam $ \acc scs ps ->
                  pcaseList
                    ps
                    acc
                    ( \pt ptRest ->
                        pnonEmpty scs $ \s scRest ->
                          self # (pg2Add # acc # (pg2ScalarMul # s # (pg2Uncompress # pt))) # scRest # ptRest
                    )
              )
                # (pg2Uncompress # accBytes)
                # scalars
                # pts
            )
    )

-- | Unpack @MsmSuccessHop { start, scalars_items, scalars_tail, points_items, points_tail }@.
withMsmSuccessHop ::
  Term s PData ->
  ( Term s PData ->
    Term s (PBuiltinList PData) ->
    Term s PData ->
    Term s (PBuiltinList PData) ->
    Term s PData ->
    Term s r
  ) ->
  Term s r
withMsmSuccessHop hop k =
  pconstr hop $ \ctor fs ->
    pguard (ctor #== 0) $
      pfieldsN 5 fs $ \case
        [startOpt, scItemsD, scTailSum, ptItemsD, ptTailSum] -> \more ->
          pnoMore more (k startOpt (pasList # scItemsD) scTailSum (pasList # ptItemsD) ptTailSum)
        _ -> \_ -> perror

-- | Unpack @Some(MsmStart { scalars_count, scalars_root, points_count, points_root })@.
withMsmStart ::
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
withMsmStart startOpt k =
  pconstr startOpt $ \oCtor oFs ->
    pguard (oCtor #== 0) $
      pfieldsN 1 oFs $ \case
        [start] -> \oMore ->
          pnoMore oMore $
            pconstr start $ \sCtor sFs ->
              pguard (sCtor #== 0) $
                pfieldsN 4 sFs $ \case
                  [scCntD, scRootD, ptCntD, ptRootD] -> \sMore ->
                    pnoMore sMore (k (pasInt # scCntD) (pasByteStr # scRootD) (pasInt # ptCntD) (pasByteStr # ptRootD))
                  _ -> \_ -> perror
        _ -> \_ -> perror

-- | Success loop advancer for @G1_multiScalarMul@ (92) and @G2_multiScalarMul@ (93)
-- (arm 31, group 5, progress 3).
padvanceMsm ::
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
padvanceMsm = phoistAcyclic $ plam $ \bound inner witness hop fromOpt end ->
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 31) $
      pfieldsN 4 wFs $ \case
        [tagD, _, _, _] -> \wMore ->
          pnoMore wMore $
            plet (pasInt # tagD) $ \tag ->
              plet (tag #== 92) $ \isG1 ->
                pguard (isG1 #|| tag #== 93) $
                  pconstr inner $ \fCtor fFs ->
                    pguard (fCtor #== 0) $
                      pfieldsN 3 fFs $ \case
                        [roots, argsD, resVal] -> \fMore ->
                          pnoMore fMore $
                            withMsmSuccessHop hop $ \startOpt scItems scTailSum ptItems ptTailSum ->
                              plet
                                ( plam $ \totalScalars finalAcc ->
                                    pguard
                                      ( end #== totalScalars
                                          #&& pif
                                            isG1
                                            (presultIsBlsG1With False # resVal # finalAcc)
                                            (presultIsBlsG2With False # resVal # finalAcc)
                                      )
                                      $ pmsmBudget
                                        # isG1
                                        # totalScalars
                                        # plam
                                          ( \bCpu bMem ->
                                              pguard
                                                (ppostBoundReturn # bound # (pasByteStr # pat 2 (pconstrFields roots)) # bCpu # bMem)
                                                (pcon PNothing)
                                          )
                                )
                                $ \finish ->
                                  plet
                                    ( plam $ \cursor scRoot scRem ptRoot ptRem accBytes totalScalars ->
                                        pif
                                          (pisEmpty scItems)
                                          ( pguard (scRem #== 0 #&& end #== cursor #&& pisEmpty ptItems) $
                                              finish # totalScalars # accBytes
                                          )
                                          ( pguard (0 #< scRem) $
                                              popenScalars # (ppowerOf256 # 512) # scItems # scTailSum # plam
                                                ( \openedSc scInts openedScRoot ->
                                                    pguard (0 #< openedSc #&& openedSc #<= scRem #&& end #== cursor + openedSc #&& openedScRoot #== scRoot) $
                                                      plet (scRem - openedSc) $ \scRem' ->
                                                        pats [0, 1] (pconstrFields scTailSum) $ \case
                                                          [scTailRootD, scTailLenD] ->
                                                            plet (pasByteStr # scTailRootD) $ \scTailRoot ->
                                                              pguard (pasInt # scTailLenD #== scRem' #&& pemptyRootMatches scRem' scTailRoot) $
                                                                plet
                                                                  ( plam $ \nextPtRoot ptRem' accBytes' ->
                                                                      pif
                                                                        (scRem' #== 0)
                                                                        (finish # totalScalars # accBytes')
                                                                        ( pcon
                                                                            ( PJust
                                                                                ( pconstrOf
                                                                                    0
                                                                                    [pB scTailRoot, pI scRem', pB nextPtRoot, pI ptRem', pB accBytes', pI totalScalars]
                                                                                )
                                                                            )
                                                                        )
                                                                  )
                                                                  $ \stepDone ->
                                                                    plet (pminI openedSc ptRem) $ \expectedPts ->
                                                                      pif
                                                                        (expectedPts #== 0)
                                                                        (pguard (pisEmpty ptItems) (stepDone # ptRoot # ptRem # accBytes))
                                                                        ( popenPoints # isG1 # ptItems # ptTailSum # plam
                                                                            ( \openedPts ptBS openedPtsRoot ->
                                                                                pguard (openedPts #== expectedPts #&& openedPtsRoot #== ptRoot) $
                                                                                  plet (ptRem - expectedPts) $ \ptRem' ->
                                                                                    pats [0, 1] (pconstrFields ptTailSum) $ \case
                                                                                      [ptTailRootD, ptTailLenD] ->
                                                                                        plet (pasByteStr # ptTailRootD) $ \ptTailRoot ->
                                                                                          pguard (pasInt # ptTailLenD #== ptRem' #&& pemptyRootMatches ptRem' ptTailRoot) $
                                                                                            plet
                                                                                              (pif isG1 (paccG1 # accBytes # scInts # ptBS) (paccG2 # accBytes # scInts # ptBS))
                                                                                              (\accBytes' -> stepDone # ptTailRoot # ptRem' # accBytes')
                                                                                      _ -> perror
                                                                            )
                                                                        )
                                                          _ -> perror
                                                )
                                          )
                                    )
                                    $ \runStep ->
                                      pmatch fromOpt $ \case
                                        PNothing ->
                                          pfieldsN 2 (pasList # argsD) $ \case
                                            [scVal, ptVal] -> \aMore ->
                                              pnoMore aMore $
                                                withMsmStart startOpt $ \scCount scRoot ptCount ptRoot ->
                                                  pwithTypedSemanticListFast # scVal # pconstant listIntType # plam
                                                    ( \scPayload ->
                                                        pwithTypedSemanticListFast # ptVal # pif isG1 (pconstant listG1Type) (pconstant listG2Type) # plam
                                                          ( \ptPayload ->
                                                              pguard
                                                                ( plistPayloadOpen # scPayload # scCount # scRoot
                                                                    #&& plistPayloadOpen # ptPayload # ptCount # ptRoot
                                                                )
                                                                ( runStep
                                                                    # 0
                                                                    # scRoot
                                                                    # scCount
                                                                    # ptRoot
                                                                    # ptCount
                                                                    # pif isG1 (pconstant g1Infinity) (pconstant g2Infinity)
                                                                    # scCount
                                                                )
                                                          )
                                                    )
                                            _ -> \_ -> perror
                                        PJust pair ->
                                          pmatch pair $ \case
                                            PPair fromCursor fromStateData ->
                                              pconstr fromStateData $ \sCtor sFs ->
                                                pguard (sCtor #== 0) $
                                                  pfieldsN 6 sFs $ \case
                                                    [scRootD, scRemD, ptRootD, ptRemD, accD, totD] -> \sMore ->
                                                      pnoMore sMore $
                                                        runStep
                                                          # fromCursor
                                                          # (pasByteStr # scRootD)
                                                          # (pasInt # scRemD)
                                                          # (pasByteStr # ptRootD)
                                                          # (pasInt # ptRemD)
                                                          # (pasByteStr # accD)
                                                          # (pasInt # totD)
                                                    _ -> \_ -> perror
                        _ -> \_ -> perror
        _ -> \_ -> perror

-- Failure-mode link skipper & out-of-bound scalar witness (arm 36) -------------

-- | Advance along @DataListNodeV1@ links without opening skipped scalar leaves.
pwalkSkipLinks ::
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> (PByteString :--> PInteger :--> PInteger :--> r)
        :--> r
    )
pwalkSkipLinks = phoistAcyclic $ pfix $ \self -> plam $ \links curRoot curRem stepped k ->
  pcaseList
    links
    (k # curRoot # curRem # stepped)
    ( \link rest ->
        pguard (0 #< curRem #&& phashDataListNode # link #== curRoot) $
          pats [3, 4] (pconstrFields link) $ \case
            [tailRootD, lenD] ->
              pguard (pasInt # lenD #== curRem) $
                self # rest # (pasByteStr # tailRootD) # (curRem - 1) # (stepped + 1) # k
            _ -> perror
    )

-- | Unpack @MsmFailureHop { start, skip_links, target }@.
withMsmFailureHop ::
  Term s PData ->
  (Term s PData -> Term s (PBuiltinList PData) -> Term s PData -> Term s r) ->
  Term s r
withMsmFailureHop hop k =
  pconstr hop $ \ctor fs ->
    pguard (ctor #== 0) $
      pfieldsN 3 fs $ \case
        [startOpt, skipLinksD, targetOpt] -> \more ->
          pnoMore more (k startOpt (pasList # skipLinksD) targetOpt)
        _ -> \_ -> perror

-- | Unpack @Some(MsmFailureStart { scalars_count, scalars_root })@.
withMsmFailureStart ::
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
withMsmFailureStart startOpt k =
  pconstr startOpt $ \oCtor oFs ->
    pguard (oCtor #== 0) $
      pfieldsN 1 oFs $ \case
        [start] -> \oMore ->
          pnoMore oMore $
            pconstr start $ \sCtor sFs ->
              pguard (sCtor #== 0) $
                pfieldsN 2 sFs $ \case
                  [cntD, rootD] -> \sMore ->
                    pnoMore sMore (k (pasInt # cntD) (pasByteStr # rootD))
                  _ -> \_ -> perror
        _ -> \_ -> perror

-- | Failure loop advancer for @G1_multiScalarMul@ (92) and @G2_multiScalarMul@ (93)
-- (arm 36, group 7, progress 1): proves at least one scalar in @scalars@ lies
-- outside @[-2^4095, 2^4095 - 1]@ and checks exact PV11 failure budget.
padvanceMsmFailure ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvanceMsmFailure = phoistAcyclic $ plam $ \bound witness hop fromOpt end ->
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 36) $
      pfieldsN 3 wFs $ \case
        [tagD, argsD, _] -> \wMore ->
          pnoMore wMore $
            plet (pasInt # tagD) $ \tag ->
              plet (tag #== 92) $ \isG1 ->
                pguard (isG1 #|| tag #== 93) $
                  withMsmFailureHop hop $ \startOpt skipLinks targetOpt ->
                    plet
                      ( plam $ \cursor curRoot curRem totalScalars ->
                          pwalkSkipLinks # skipLinks # curRoot # curRem # 0 # plam
                            ( \curRoot' curRem' stepped ->
                                pconstr targetOpt $ \tCtor tFs ->
                                  pcaseInt
                                    tCtor
                                    [ -- 0: Some(MsmBadScalar { link, node, raw_cbor })
                                      pfieldsN 1 tFs $ \case
                                        [target] -> \tMore ->
                                          pnoMore tMore $
                                            pconstr target $ \bCtor bFs ->
                                              pguard (bCtor #== 0) $
                                                pfieldsN 3 bFs $ \case
                                                  [targetLink, targetNode, rawOpt] -> \bMore ->
                                                    pnoMore bMore $
                                                      pguard
                                                        ( end #== cursor + stepped + 1
                                                            #&& 0 #< curRem'
                                                            #&& phashDataListNode # targetLink #== curRoot'
                                                        )
                                                        $ pats [0, 1, 2, 4] (pconstrFields targetLink)
                                                        $ \case
                                                          [hRootD, hLenD, hMemD, lenD] ->
                                                            pguard (pasInt # lenD #== curRem') $
                                                              plet (pconstrOf 0 [hRootD, hLenD, hMemD]) $ \headSummary ->
                                                                plet
                                                                  ( pconstr rawOpt $ \rCtor rFs ->
                                                                      pcaseInt
                                                                        rCtor
                                                                        [ -- Some(rawCbor): exact boundary check
                                                                          pfieldsN 1 rFs $ \case
                                                                            [rawD] -> \rMore ->
                                                                              pnoMore rMore $
                                                                                plet (pcanonicalIntegerLeaf # headSummary # targetNode # (pasByteStr # rawD)) $ \s ->
                                                                                  poutsideSignedBound # s # (ppowerOf256 # 512)
                                                                            _ -> \_ -> perror
                                                                        , -- None: O(1) memory >= 69 (|s| >= 2^4096)
                                                                          pnoMore rFs $
                                                                            pconstr targetNode $ \nt _ ->
                                                                              nt #== 4
                                                                                #&& ptopNodeMatches # headSummary # targetNode # pnone # pnone
                                                                                #&& 69 #<= pasInt # hMemD
                                                                        ]
                                                                  )
                                                                  $ \isOutOfBound ->
                                                                    pguard isOutOfBound $
                                                                      pmsmBudget # isG1 # totalScalars # plam
                                                                        ( \bCpu bMem ->
                                                                            pguard (ppostBoundHalt # bound # bCpu # bMem) (pcon PNothing)
                                                                        )
                                                          _ -> perror
                                                  _ -> \_ -> perror
                                        _ -> \_ -> perror
                                    , -- 1: None (continue scanning scalars spine)
                                      pnoMore tFs $
                                        pguard
                                          ( 0 #< stepped
                                              #&& end #== cursor + stepped
                                              #&& 0 #< curRem'
                                              #&& pinvert (curRoot' #== pconstant emptyDataListRoot)
                                          )
                                          (pcon (PJust (pconstrOf 0 [pB curRoot', pI curRem', pI totalScalars])))
                                    ]
                            )
                      )
                      $ \runStep ->
                        pmatch fromOpt $ \case
                          PNothing ->
                            pfieldsN 2 (pasList # argsD) $ \case
                              [scVal, ptVal] -> \aMore ->
                                pnoMore aMore $
                                  withMsmFailureStart startOpt $ \scCount scRoot ->
                                    pguard (pcheckConstantType # ptVal # pif isG1 (pconstant listG1Type) (pconstant listG2Type)) $
                                      pwithTypedSemanticList # scVal # pconstant listIntType # plam
                                        ( \scPayload ->
                                            pguard (plistPayloadOpen # scPayload # scCount # scRoot) $
                                              runStep # 0 # scRoot # scCount # scCount
                                        )
                              _ -> \_ -> perror
                          PJust pair ->
                            pmatch pair $ \case
                              PPair fromCursor fromStateData ->
                                pconstr fromStateData $ \sCtor sFs ->
                                  pguard (sCtor #== 0) $
                                    pfieldsN 3 sFs $ \case
                                      [rootD, remD, totD] -> \sMore ->
                                        pnoMore sMore (runStep # fromCursor # (pasByteStr # rootD) # (pasInt # remD) # (pasInt # totD))
                                      _ -> \_ -> perror
        _ -> \_ -> perror
