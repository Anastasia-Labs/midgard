{- | Resumable multi-step semantic loop for protocol version 11 @Value@ builtins
(tags @94@ @insertCoin@, @95@ @lookupCoin@, @96@ @unionValue@, @97@
@valueContains@, @99@ @unValueData@, @100@ @scaleValue@) on arbitrarily large
@> 9,215 B@ @SemanticConstantValue@s.

Uses single-pass prover-seeded suffix peeling over @DataPairNodeV1@ outer
(policy) and inner (token) spines: the prover seeds the claimed output cursor
from @result@ on hop 0 and peels input and output spines simultaneously from
front to back, eliminating stack reversal while keeping loop state @O(1)@.

Both arm 31 (group 5, progress 3, success) and arm 36 (group 7, progress 1,
failure) plug into 'Midgard.Lib.Cek.SemanticChain.pcontinueLoop' via two
focused loop advancers so each compiled validator stays comfortably under
Cardano's 15,872 B cap:

* 'padvancePv11ValueCoin': single-Value builtins (@94@ @insertCoin@, @95@
  @lookupCoin@, @100@ @scaleValue@);
* 'padvancePv11ValueMap': two-Value and @Data@-map builtins (@96@ @unionValue@,
  @97@ @valueContains@, @99@ @unValueData@).
-}
module Midgard.Lib.Cek.Staged.Pv11Value (
  -- * Constants
  valueTypeCbor,
  emptyValCountStack,

  -- * Dual-mode loop advancers
  padvancePv11ValueCoin,
  padvancePv11ValueMap,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  ppostBoundHalt,
  ppostBoundReturn,
 )
import Midgard.Lib.Cek.Budget (pbitLength, psaturated)
import Midgard.Lib.Cek.Builtin.Scalar (ptopNodeMatches)
import Midgard.Lib.Cek.Builtin.Semantic (falseDataSummary, trueDataSummary)
import Midgard.Lib.Cek.Constant (
  booleanType,
  byteStringType,
  dataType,
  integerType,
  maxValueKeyBytes,
  maxValueQuantity,
  minValueQuantity,
 )
import Midgard.Lib.CekData (
  emptyDataListRoot,
  emptyDataPairRoot,
  phashDataListNode,
  phashDataNode,
  phashDataPairNode,
  psameSummary,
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
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (pintegerSummary, pshortBytesSummary)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- Compile-time constants --------------------------------------------------------

valueTypeCbor :: ByteString
valueTypeCbor = "\x9f\x0d\xff"

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

emptyValCountStack :: ByteString
emptyValCountStack = blake "MidgardCekValCountV1\x80"

emptyMapSummaryData :: PD.Data
emptyMapSummaryData =
  PD.Constr
    0
    [ PD.B (blake ("MidgardCekDataNodeV1\x85\x02\x00\x58\x20" <> emptyDataPairRoot <> "\x01\x04"))
    , PD.I 1
    , PD.I 4
    ]

pnone :: Term s PData
pnone = pconstant (PD.Constr 1 [])

psome :: Term s PData -> Term s PData
psome x = pconstrOf 0 [x]

pemptyCursor :: Term s PData
pemptyCursor = pconstant (PD.Constr 0 [PD.B emptyDataPairRoot, PD.I 0, PD.I 0, PD.I 0])

-- Shared scalar & summary helpers -----------------------------------------------

psat :: Term s (PInteger :--> PInteger)
psat = psaturated

pheaderLen :: Term s PInteger -> Term s PInteger
pheaderLen n = pif (n #< 24) 1 (pif (n #<= 255) 2 (pif (n #<= 65535) 3 5))

pinQtyBound :: Term s (PInteger :--> PBool)
pinQtyBound = phoistAcyclic $ plam $ \q ->
  pconstant minValueQuantity #<= q #&& q #<= pconstant maxValueQuantity

pmaxInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pmaxInt a b = pif (a #< b) b a

-- | Validate a compacted @SemanticConstantValue@ with exact expected @type_cbor@.
pwithTypedSem ::
  Term s (PByteString :--> PData :--> (PData :--> PInteger :--> r) :--> r)
pwithTypedSem = phoistAcyclic $ plam $ \expectedTc val k ->
  pconstr val $ \vi vfs ->
    pguard (vi #== 1) $
      pats [0, 1, 2] vfs $ \case
        [tcD, payload, memD] ->
          plet (pasInt # memD) $ \mem ->
            pats [0, 1, 2] (pconstrFields payload) $ \case
              [rD, clD, smD] ->
                pguard
                  ( pasByteStr # tcD #== expectedTc
                      #&& plengthBS # (pasByteStr # rD) #== 32
                      #&& 0 #<= pasInt # clD
                      #&& 0 #<= pasInt # smD
                      #&& 0 #<= mem
                  )
                  (k # payload # mem)
              _ -> perror
        _ -> perror

pcheckLeafMem :: Term s PData -> Term s PInteger -> Term s PBool
pcheckLeafMem payload mem = mem #== pasInt # pat 2 (pconstrFields payload) - 4

pcheckDataMem :: Term s PData -> Term s PInteger -> Term s PBool
pcheckDataMem payload mem = mem #== pasInt # pat 2 (pconstrFields payload)

pcheckKey :: Term s (PData :--> PByteString :--> PBool)
pcheckKey = phoistAcyclic $ plam $ \kSum key ->
  plengthBS # key #<= pconstant maxValueKeyBytes
    #&& psameSummary # kSum # (pshortBytesSummary # key)

pcheckInt :: Term s (PData :--> PInteger :--> PBool)
pcheckInt = phoistAcyclic $ plam $ \vSum qty ->
  psameSummary # vSum # (pintegerSummary # qty)

-- | @MapData@ summary for a single-entry token map @Map [(B tok, I qty)]@.
psingleTokenMap :: Term s (PByteString :--> PInteger :--> PData)
psingleTokenMap = phoistAcyclic $ plam $ \tok qty ->
  plet (pshortBytesSummary # tok) $ \tkSum ->
    plet (pintegerSummary # qty) $ \qSum ->
      pats [0, 1, 2] (pconstrFields tkSum) $ \case
        [tkR, tkCL, tkM] ->
          pats [0, 1, 2] (pconstrFields qSum) $ \case
            [qR, qCL, qM] ->
              plet (pasInt # tkCL + pasInt # qCL) $ \pcl ->
                plet (pasInt # tkM + pasInt # qM) $ \pm ->
                  plet (pconstrOf 0 [tkR, tkCL, tkM, qR, qCL, qM, pB (pconstant emptyDataPairRoot), pI 1, pI pcl, pI pm]) $ \pairNode ->
                    plet (phashDataPairNode # pairNode) $ \pairRoot ->
                      plet (1 + pcl) $ \cl ->
                        plet (4 + pm) $ \m ->
                          pconstrOf 0 [pB (phashDataNode # pconstrOf 2 [pI 1, pB pairRoot, pI cl, pI m]), pI cl, pI m]
            _ -> perror
        _ -> perror

-- | Check a @DataSummaryV1@ is a @BytesData@ leaf with @byte_length > 32@.
pbytesLongerThan32 :: Term s (PData :--> PData :--> PBool)
pbytesLongerThan32 = phoistAcyclic $ plam $ \summary node ->
  ptopNodeMatches # summary # node # pnone # pnone
    #&& pconstr node (\nt nfs -> nt #== 5 #&& pconstant maxValueKeyBytes #< pasInt # pat 1 nfs)

-- PairCursor & ListCursor primitives --------------------------------------------

-- | Open a @MapData@ @DataSummaryV1@ into @PairCursor { root, len, pcl, mem }@.
popenMap :: Term s (PData :--> PInteger :--> PByteString :--> PData)
popenMap = phoistAcyclic $ plam $ \summary count pairRoot ->
  pats [0, 1, 2] (pconstrFields summary) $ \case
    [rD, clD, mD] ->
      plet (pasInt # clD - pheaderLen count) $ \pcl ->
        plet (pasInt # mD - 4) $ \pm ->
          pguard
            ( 0 #<= count
                #&& 0 #<= pcl
                #&& 0 #<= pm
                #&& pif (count #== 0) (pairRoot #== pconstant emptyDataPairRoot #&& pcl #== 0 #&& pm #== 0) (pconstant True)
                #&& pasByteStr # rD #== phashDataNode # pconstrOf 2 [pI count, pB pairRoot, clD, mD]
            )
            (pconstrOf 0 [pB pairRoot, pI count, pI pcl, pI pm])
    _ -> perror

pisEmptyCursor :: Term s (PData :--> PBool)
pisEmptyCursor = phoistAcyclic $ plam $ \cur ->
  pats [0, 1, 2, 3] (pconstrFields cur) $ \case
    [rD, lD, pclD, mD] ->
      pasInt # lD #== 0
        #&& pasByteStr # rD #== pconstant emptyDataPairRoot
        #&& pasInt # pclD #== 0
        #&& pasInt # mD #== 0
    _ -> perror

-- | Peel one authenticated @DataPairNodeV1@ off a @PairCursor@.
ppeelPair ::
  Term s (PData :--> PData :--> (PData :--> PData :--> PData :--> r) :--> r)
ppeelPair = phoistAcyclic $ plam $ \cur pairNode k ->
  pats [0, 1, 2, 3] (pconstrFields cur) $ \case
    [cRootD, cLenD, cPclD, cMemD] ->
      plet (pasInt # cLenD) $ \cLen ->
        plet (pasInt # cPclD) $ \cPcl ->
          plet (pasInt # cMemD) $ \cMem ->
            pguard (0 #< cLen #&& pasByteStr # cRootD #== phashDataPairNode # pairNode) $
              pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9] (pconstrFields pairNode) $ \case
                [kR, kCL, kM, vR, vCL, vM, tR, pLen, pPcl, pMem] ->
                  pguard (pasInt # pLen #== cLen #&& pasInt # pPcl #== cPcl #&& pasInt # pMem #== cMem) $
                    plet (cLen - 1) $ \nLen ->
                      plet (cPcl - pasInt # kCL - pasInt # vCL) $ \nPcl ->
                        plet (cMem - pasInt # kM - pasInt # vM) $ \nMem ->
                          pguard
                            ( pif
                                (nLen #== 0)
                                (pasByteStr # tR #== pconstant emptyDataPairRoot #&& nPcl #== 0 #&& nMem #== 0)
                                (0 #<= nPcl #&& 0 #<= nMem)
                            )
                            (k # pconstrOf 0 [kR, kCL, kM] # pconstrOf 0 [vR, vCL, vM] # pconstrOf 0 [tR, pI nLen, pI nPcl, pI nMem])
                _ -> perror
    _ -> perror

-- | Authenticate the head key of a non-empty @PairCursor@ without popping it.
ppeekKey :: Term s (PData :--> PData :--> PByteString :--> PBool)
ppeekKey = phoistAcyclic $ plam $ \cur pairNode key ->
  pats [0, 1] (pconstrFields cur) $ \case
    [cRootD, cLenD] ->
      0 #< pasInt # cLenD
        #&& pasByteStr # cRootD #== phashDataPairNode # pairNode
        #&& pats [0, 1, 2] (pconstrFields pairNode) (\case
          [kR, kCL, kM] -> pcheckKey # pconstrOf 0 [kR, kCL, kM] # key
          _ -> perror)
    _ -> perror

-- | Peel one authenticated @DataListNodeV1@ off a @ListCursor { root, len, pcl, mem }@.
ppeelList :: Term s (PData :--> PData :--> (PData :--> PData :--> r) :--> r)
ppeelList = phoistAcyclic $ plam $ \cur linkNode k ->
  pats [0, 1, 2, 3] (pconstrFields cur) $ \case
    [cRootD, cLenD, cPclD, cMemD] ->
      plet (pasInt # cLenD) $ \cLen ->
        plet (pasInt # cPclD) $ \cPcl ->
          plet (pasInt # cMemD) $ \cMem ->
            pguard (0 #< cLen #&& pasByteStr # cRootD #== phashDataListNode # linkNode) $
              pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields linkNode) $ \case
                [hR, hCL, hM, tR, lLen, lPcl, lMem] ->
                  pguard (pasInt # lLen #== cLen #&& pasInt # lPcl #== cPcl #&& pasInt # lMem #== cMem) $
                    plet (cLen - 1) $ \nLen ->
                      plet (cPcl - pasInt # hCL) $ \nPcl ->
                        plet (cMem - pasInt # hM) $ \nMem ->
                          pguard
                            ( pif
                                (nLen #== 0)
                                (pasByteStr # tR #== pconstant emptyDataListRoot #&& nPcl #== 0 #&& nMem #== 0)
                                (0 #<= nPcl #&& 0 #<= nMem)
                            )
                            (k # pconstrOf 0 [hR, hCL, hM] # pconstrOf 0 [tR, pI nLen, pI nPcl, pI nMem])
                _ -> perror
    _ -> perror

-- Final post-state checks -------------------------------------------------------

pfinalReturn :: Term s (PData :--> PByteString :--> PInteger :--> PInteger :--> PMaybe PData)
pfinalReturn = phoistAcyclic $ plam $ \bound resRoot cpuDelta memDelta ->
  pguard (ppostBoundReturn # bound # resRoot # cpuDelta # memDelta) (pcon PNothing)

pfinalHalt :: Term s (PData :--> PInteger :--> PInteger :--> PMaybe PData)
pfinalHalt = phoistAcyclic $ plam $ \bound cpuDelta memDelta ->
  pguard (ppostBoundHalt # bound # cpuDelta # memDelta) (pcon PNothing)

-- Option unpack helpers ---------------------------------------------------------

withOpt :: Term s PData -> Term s r -> (Term s PData -> Term s r) -> Term s r
withOpt opt onNone onSome =
  pconstr opt $ \tag fs ->
    pcaseInt tag [pnonEmpty fs (\x r -> pnoMore r (onSome x)), pnoMore fs onNone]

expectSome :: Term s PData -> (Term s PData -> Term s r) -> Term s r
expectSome opt k = withOpt opt perror k

expectNone :: Term s PData -> Term s r -> Term s r
expectNone opt k = withOpt opt k (const perror)

-- | Extract @Option(Some x)@ or @None@ from a 3-field @Pv11ValueHop { start, steps, finalOpt }@.
withValueHop ::
  Term s PData ->
  (Term s PData -> Term s (PBuiltinList PData) -> Term s PData -> Term s r) ->
  Term s r
withValueHop hop k =
  pconstr hop $ \ctor fs ->
    pguard (ctor #== 0) $
      pfieldsN 3 fs $ \case
        [startOpt, stepsD, finalOpt] -> \more ->
          pnoMore more (k startOpt (pasList # stepsD) finalOpt)
        _ -> \_ -> perror

-- | Enforce step monotonicity for loop continuation vs 1-hop O(1) completion.
pfinishOrContinue ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool ->
  Term s (PMaybe PData) ->
  Term s PData ->
  Term s (PMaybe PData)
pfinishOrContinue fromCursor end stepsCount isDone onDone nextState =
  pif
    isDone
    ( pguard (pif (stepsCount #== 0) (end #== fromCursor + 1) (end #== fromCursor + stepsCount)) onDone
    )
    ( pguard (0 #< stepsCount #&& end #== fromCursor + stepsCount) $
        pcon (PJust nextState)
    )

-- Mode 1: insertCoin (94) & lookupCoin (95) -------------------------------------

-- | State layout: @Constr 0 [inOuter, outOuter, I inPolCount, I maxTok, I doneTarget, I auxInt, targetParams, activeInnerOpt]@.
-- @targetParams = Constr 0 [B curr, B tok, I qty, I valMem, I modeFlag]@
-- where @modeFlag@: 0 = 94 normal, 1 = 94 qty==0 long-key noop, 2 = 94 fail, 3 = 95 normal, 4 = 95 long-key absent.
pkeyedStep :: Term s (PData :--> PData :--> PData)
pkeyedStep = phoistAcyclic $ plam $ \st step ->
  pats [0, 1, 2, 3, 4, 5, 6, 7] (pconstrFields st) $ \case
    [inOuter, outOuter, inPolD, maxTokD, doneTgtD, auxD, tgtParams, activeOpt] ->
      pats [0, 1, 2, 3, 4] (pconstrFields tgtParams) $ \case
        [currD, tokD, qtyD, _, modeD] ->
          plet (pasByteStr # currD) $ \curr ->
            plet (pasByteStr # tokD) $ \tok ->
              plet (pasInt # qtyD) $ \qty ->
                plet (pasInt # modeD) $ \mode ->
                  plet (pasInt # maxTokD) $ \maxTok ->
                    plet (pasInt # doneTgtD) $ \doneTgt ->
                      plet (pasInt # auxD) $ \aux ->
                        let mkSt io oo mt dt ax act =
                              pconstrOf 0 [io, oo, inPolD, pI mt, pI dt, pI ax, tgtParams, act]
                         in pconstr step $ \sTag sFs ->
                              pcaseInt
                                sTag
                                [ -- 0: pass outer policy (pol /= curr)
                                  expectNone activeOpt $
                                    pfieldsN 6 sFs $ \case
                                      [inPair, tokCntD, tokRootD, polD, outPairOpt, insPairOpt] -> \more ->
                                        pnoMore more $
                                          ppeelPair # inOuter # inPair # plam
                                            ( \kSum vSum inOuter' ->
                                                plet (pasInt # tokCntD) $ \tokCnt ->
                                                  plet (popenMap # vSum # tokCnt # (pasByteStr # tokRootD)) $ \_ ->
                                                    plet (pmaxInt maxTok tokCnt) $ \maxTok' ->
                                                      pif
                                                        (mode #== 1 #|| mode #== 2 #|| mode #== 4)
                                                        (mkSt inOuter' outOuter maxTok' doneTgt aux pnone)
                                                        ( plet (pasByteStr # polD) $ \pol ->
                                                            pguard (pcheckKey # kSum # pol #&& pinvert (pol #== curr)) $
                                                              pif
                                                                (mode #== 3)
                                                                (mkSt inOuter' outOuter maxTok' (pif (curr #< pol) 1 doneTgt) aux pnone)
                                                                ( pguard (mode #== 0) $
                                                                    let peelIdent oo dt ax =
                                                                          expectSome outPairOpt $ \outPair ->
                                                                            ppeelPair # oo # outPair # plam
                                                                              ( \ok ov oo' ->
                                                                                  pguard (psameSummary # ok # kSum #&& psameSummary # ov # vSum) $
                                                                                    mkSt inOuter' oo' maxTok' dt ax pnone
                                                                              )
                                                                     in pif
                                                                          (doneTgt #== 0 #&& curr #< pol)
                                                                          ( pif
                                                                              (qty #/= 0)
                                                                              ( expectSome insPairOpt $ \insPair ->
                                                                                  ppeelPair # outOuter # insPair # plam
                                                                                    ( \ik iv oo1 ->
                                                                                        pguard
                                                                                          ( pcheckKey # ik # curr
                                                                                              #&& psameSummary # iv # (psingleTokenMap # tok # qty)
                                                                                          )
                                                                                          (peelIdent oo1 1 1)
                                                                                    )
                                                                              )
                                                                              (peelIdent outOuter 1 aux)
                                                                          )
                                                                          (peelIdent outOuter doneTgt aux)
                                                                )
                                                        )
                                            )
                                      _ -> \_ -> perror
                                , -- 1: enter matching policy (pol == curr)
                                  expectNone activeOpt $
                                    pguard (doneTgt #== 0 #&& (mode #== 0 #|| mode #== 3)) $
                                      pfieldsN 7 sFs $ \case
                                        [inPair, tokCntD, tokRootD, outPairOpt, outTokCntD, outTokRootD, delTokOpt] -> \more ->
                                          pnoMore more $
                                            ppeelPair # inOuter # inPair # plam
                                              ( \kSum vSum inOuter' ->
                                                  plet (pasInt # tokCntD) $ \tokCnt ->
                                                    pguard (pcheckKey # kSum # curr #&& 0 #< tokCnt) $
                                                      plet (popenMap # vSum # tokCnt # (pasByteStr # tokRootD)) $ \inInner ->
                                                        plet (pmaxInt maxTok tokCnt) $ \maxTok' ->
                                                          pif
                                                            (mode #== 3)
                                                            (mkSt inOuter' outOuter maxTok' 0 aux (psome (pconstrOf 0 [inInner, pemptyCursor, pI 0])))
                                                            ( withOpt
                                                                outPairOpt
                                                                ( pguard (qty #== 0 #&& tokCnt #== 1) $
                                                                    expectSome delTokOpt $ \delPair ->
                                                                      ppeelPair # inInner # delPair # plam
                                                                        ( \tkSum _ inInner' ->
                                                                            pguard (pcheckKey # tkSum # tok #&& pisEmptyCursor # inInner') $
                                                                              mkSt inOuter' outOuter maxTok' 1 (-1) pnone
                                                                        )
                                                                )
                                                                ( \outPair ->
                                                                    ppeelPair # outOuter # outPair # plam
                                                                      ( \ok ov outOuter' ->
                                                                          plet (pasInt # outTokCntD) $ \outTokCnt ->
                                                                            pguard (psameSummary # ok # kSum #&& 0 #< outTokCnt) $
                                                                              plet (popenMap # ov # outTokCnt # (pasByteStr # outTokRootD)) $ \outInner ->
                                                                                mkSt inOuter' outOuter' maxTok' 0 aux (psome (pconstrOf 0 [inInner, outInner, pI 0]))
                                                                      )
                                                                )
                                                            )
                                              )
                                        _ -> \_ -> perror
                                , -- 2: step inner token
                                  expectSome activeOpt $ \act ->
                                    pats [0, 1, 2] (pconstrFields act) $ \case
                                      [inInner, outInner, doneTokD] ->
                                        plet (pasInt # doneTokD) $ \doneTok ->
                                          pfieldsN 5 sFs $ \case
                                            [inTokPair, tkD, qValD, outTokOpt, insTokOpt] -> \more ->
                                              pnoMore more $
                                                ppeelPair # inInner # inTokPair # plam
                                                  ( \tkSum qSum inInner' ->
                                                      plet (pasByteStr # tkD) $ \tk ->
                                                        pguard (pcheckKey # tkSum # tk) $
                                                          pif
                                                            (mode #== 3)
                                                            ( plet
                                                                ( pif
                                                                    (tk #== tok)
                                                                    ( plet (pasInt # qValD) $ \qv ->
                                                                        pguard (pcheckInt # qSum # qv) qv
                                                                    )
                                                                    aux
                                                                )
                                                                $ \aux' ->
                                                                  plet (pif (tk #== tok #|| tok #< tk) 1 doneTok) $ \dt' ->
                                                                    pif
                                                                      (pisEmptyCursor # inInner')
                                                                      (mkSt inOuter outOuter maxTok 1 aux' pnone)
                                                                      (mkSt inOuter outOuter maxTok 0 aux' (psome (pconstrOf 0 [inInner', outInner, pI dt'])))
                                                            )
                                                            ( pguard (mode #== 0) $
                                                                let finishTok oi' dt' ax' =
                                                                      pif
                                                                        (pisEmptyCursor # inInner')
                                                                        ( pif
                                                                            (dt' #== 0 #&& qty #/= 0)
                                                                            ( expectSome insTokOpt $ \insP ->
                                                                                ppeelPair # oi' # insP # plam
                                                                                  ( \ik iq oi'' ->
                                                                                      pguard
                                                                                        ( pcheckKey # ik # tok
                                                                                            #&& pcheckInt # iq # qty
                                                                                            #&& pisEmptyCursor # oi''
                                                                                        )
                                                                                        (mkSt inOuter outOuter maxTok 1 1 pnone)
                                                                                  )
                                                                            )
                                                                            ( pguard (pisEmptyCursor # oi') $
                                                                                mkSt inOuter outOuter maxTok 1 ax' pnone
                                                                            )
                                                                        )
                                                                        (mkSt inOuter outOuter maxTok 0 ax' (psome (pconstrOf 0 [inInner', oi', pI dt'])))
                                                                    peelSame oi dt' ax' =
                                                                      expectSome outTokOpt $ \outP ->
                                                                        ppeelPair # oi # outP # plam
                                                                          ( \otk oq oi' ->
                                                                              pguard (psameSummary # otk # tkSum #&& psameSummary # oq # qSum) $
                                                                                finishTok oi' dt' ax'
                                                                          )
                                                                 in pif
                                                                      (tk #< tok)
                                                                      (pguard (doneTok #== 0) (peelSame outInner 0 aux))
                                                                      ( pif
                                                                          (tk #== tok)
                                                                          ( pguard (doneTok #== 0) $
                                                                              pif
                                                                                (qty #== 0)
                                                                                (finishTok outInner 1 (-1))
                                                                                ( expectSome outTokOpt $ \outP ->
                                                                                    ppeelPair # outInner # outP # plam
                                                                                      ( \otk oq oi' ->
                                                                                          pguard (psameSummary # otk # tkSum #&& pcheckInt # oq # qty) $
                                                                                            finishTok oi' 1 0
                                                                                      )
                                                                                )
                                                                          )
                                                                          ( pif
                                                                              (doneTok #== 0 #&& qty #/= 0)
                                                                              ( expectSome insTokOpt $ \insP ->
                                                                                  ppeelPair # outInner # insP # plam
                                                                                    ( \ik iq oi1 ->
                                                                                        pguard (pcheckKey # ik # tok #&& pcheckInt # iq # qty) $
                                                                                          peelSame oi1 1 1
                                                                                    )
                                                                              )
                                                                              (peelSame outInner 1 aux)
                                                                          )
                                                                      )
                                                            )
                                                  )
                                            _ -> \_ -> perror
                                      _ -> perror
                                ]
        _ -> perror
    _ -> perror

pfoldSteps ::
  Term
    s
    ( (PData :--> PData :--> PData)
        :--> PData
        :--> PBuiltinList PData
        :--> (PData :--> PInteger :--> r)
        :--> r
    )
pfoldSteps = phoistAcyclic $ plam $ \stepFn initSt steps k ->
  ( pfix $ \self -> plam $ \st xs cnt ->
      pcaseList xs (k # st # cnt) $ \s rest ->
        self # (stepFn # st # s) # rest # (cnt + 1)
  )
    # initSt
    # steps
    # 0

-- | Mode 1 runner for @insertCoin@ (94) & @lookupCoin@ (95).
prunKeyed ::
  Term s PBool ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s (PMaybe (PPair PInteger PData)) ->
  Term s PInteger ->
  Term s (PMaybe PData)
prunKeyed isSuccess tag bound args resRoot resVal hop fromOpt end =
  withValueHop hop $ \startOpt steps finalOpt ->
    plet
      ( plam $ \fromCursor initSt ->
          pfoldSteps # pkeyedStep # initSt # steps # plam
            ( \st' cnt ->
                pats [0, 1, 2, 3, 4, 5, 6, 7] (pconstrFields st') $ \case
                  [inOuter, outOuter, inPolD, maxTokD, doneTgtD, auxD, tgtParams, activeOpt] ->
                    pats [0, 1, 2, 3, 4] (pconstrFields tgtParams) $ \case
                      [currD, tokD, qtyD, valMemD, modeD] ->
                        plet (pisEmptyCursor # inOuter #&& pconstr activeOpt (\t _ -> t #== 1)) $ \isDone ->
                          pfinishOrContinue
                            fromCursor
                            end
                            cnt
                            isDone
                            ( plet (pbitLength # (pasInt # inPolD) + pbitLength # (pasInt # maxTokD)) $ \depth ->
                                plet (pasInt # modeD) $ \mode ->
                                  pif
                                    (tag #== 94)
                                    ( plet (psat # (356924 + depth * 18413)) $ \bCpu ->
                                        plet (psat # (45 + depth * 21)) $ \bMem ->
                                          pif
                                            (mode #== 2)
                                            (pfinalHalt # bound # bCpu # bMem)
                                            ( pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                                ( \_ resMem ->
                                                    pif
                                                      (mode #== 1)
                                                      (pfinalReturn # bound # resRoot # bCpu # bMem)
                                                      ( plet (pasInt # qtyD) $ \qty ->
                                                          pif
                                                            (pasInt # doneTgtD #== 0 #&& qty #/= 0)
                                                            ( expectSome finalOpt $ \insP ->
                                                                ppeelPair # outOuter # insP # plam
                                                                  ( \ik iv oo' ->
                                                                      pguard
                                                                        ( pcheckKey # ik # (pasByteStr # currD)
                                                                            #&& psameSummary # iv # (psingleTokenMap # (pasByteStr # tokD) # qty)
                                                                            #&& pisEmptyCursor # oo'
                                                                            #&& resMem #== pasInt # valMemD + 1
                                                                        )
                                                                        (pfinalReturn # bound # resRoot # bCpu # bMem)
                                                                  )
                                                            )
                                                            ( pguard (pisEmptyCursor # outOuter #&& resMem #== pasInt # valMemD + pasInt # auxD) $
                                                                pfinalReturn # bound # resRoot # bCpu # bMem
                                                            )
                                                      )
                                                )
                                            )
                                    )
                                    ( plet (pasInt # auxD) $ \foundQty ->
                                        pwithTypedSem # pconstant integerType # resVal # plam
                                          ( \resPay resMem ->
                                              pguard (pcheckLeafMem resPay resMem #&& pcheckInt # resPay # foundQty) $
                                                pfinalReturn # bound # resRoot # (psat # (219951 + depth * 9444)) # 1
                                          )
                                    )
                            )
                            st'
                      _ -> perror
                  _ -> perror
            )
      )
      $ \runFrom ->
        pmatch fromOpt $ \case
          PNothing ->
            expectSome startOpt $ \startD ->
              pfieldsN 5 (pconstrFields startD) $ \case
                [inPolD, inPairRootD, outPolD, outPairRootD, extraD] -> \sMore ->
                  pnoMore sMore $
                    let initWith currV tokV qtyOpt valV =
                          pwithTypedSem # pconstant byteStringType # currV # plam
                            ( \currPay currMem ->
                                pguard (pcheckLeafMem currPay currMem) $
                                  pwithTypedSem # pconstant byteStringType # tokV # plam
                                    ( \tokPay tokMem ->
                                        pguard (pcheckLeafMem tokPay tokMem) $
                                          pwithTypedSem # pconstant valueTypeCbor # valV # plam
                                            ( \valPay valMem ->
                                                plet (pasInt # inPolD) $ \inPol ->
                                                  plet (popenMap # valPay # inPol # (pasByteStr # inPairRootD)) $ \inOuter ->
                                                    pconstr extraD $ \eTag eFs ->
                                                      pcaseInt
                                                        eTag
                                                        [ -- 0: normal (curr, tok <= 32B)
                                                          pguard isSuccess $
                                                            pfieldsN 3 eFs $ \case
                                                              [cD, tD, qD] -> \eMore ->
                                                                pnoMore eMore $
                                                                  plet (pasByteStr # cD) $ \cBs ->
                                                                    plet (pasByteStr # tD) $ \tBs ->
                                                                      plet (pasInt # qD) $ \q ->
                                                                        pguard (pcheckKey # currPay # cBs #&& pcheckKey # tokPay # tBs) $
                                                                          withOpt
                                                                            qtyOpt
                                                                            ( runFrom
                                                                                # 0
                                                                                # pconstrOf 0 [inOuter, pemptyCursor, pI inPol, pI 0, pI 0, pI 0, pconstrOf 0 [cD, tD, pI 0, pI valMem, pI 3], pnone]
                                                                            )
                                                                            ( \qtyV ->
                                                                                pwithTypedSem # pconstant integerType # qtyV # plam
                                                                                  ( \qtyPay qtyMem ->
                                                                                      pguard (pcheckLeafMem qtyPay qtyMem #&& pcheckInt # qtyPay # q #&& pinQtyBound # q) $
                                                                                        pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                                                                          ( \resPay _ ->
                                                                                              plet (popenMap # resPay # (pasInt # outPolD) # (pasByteStr # outPairRootD)) $ \outOuter ->
                                                                                                runFrom
                                                                                                  # 0
                                                                                                  # pconstrOf 0 [inOuter, outOuter, pI inPol, pI 0, pI 0, pI 0, pconstrOf 0 [cD, tD, pI q, pI valMem, pI 0], pnone]
                                                                                          )
                                                                                  )
                                                                            )
                                                              _ -> \_ -> perror
                                                        , -- 1: long key (> 32B) no-op (94 qty==0 or 95 -> 0)
                                                          pguard isSuccess $
                                                            pfieldsN 2 eFs $ \case
                                                              [currNodeOpt, tokNodeOpt] -> \eMore ->
                                                                pnoMore eMore $
                                                                  pguard
                                                                    ( withOpt currNodeOpt (pconstant False) (\n -> pbytesLongerThan32 # currPay # n)
                                                                        #|| withOpt tokNodeOpt (pconstant False) (\n -> pbytesLongerThan32 # tokPay # n)
                                                                    )
                                                                    $ withOpt
                                                                      qtyOpt
                                                                      ( runFrom
                                                                          # 0
                                                                          # pconstrOf 0 [inOuter, pemptyCursor, pI inPol, pI 0, pI 1, pI 0, pconstrOf 0 [pB (pconstant ""), pB (pconstant ""), pI 0, pI valMem, pI 4], pnone]
                                                                      )
                                                                      ( \qtyV ->
                                                                          pwithTypedSem # pconstant integerType # qtyV # plam
                                                                            ( \qtyPay qtyMem ->
                                                                                pguard (pcheckLeafMem qtyPay qtyMem #&& pcheckInt # qtyPay # 0) $
                                                                                  pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                                                                    ( \resPay resMem ->
                                                                                        pguard (psameSummary # resPay # valPay #&& resMem #== valMem) $
                                                                                          runFrom
                                                                                            # 0
                                                                                            # pconstrOf 0 [inOuter, pemptyCursor, pI inPol, pI 0, pI 1, pI 0, pconstrOf 0 [pB (pconstant ""), pB (pconstant ""), pI 0, pI valMem, pI 1], pnone]
                                                                                    )
                                                                            )
                                                                      )
                                                              _ -> \_ -> perror
                                                        , -- 2: arm 36 failure for 94 (qty /= 0 && (len curr > 32 || len tok > 32 || qty OOB))
                                                          pguard (pinvert isSuccess #&& tag #== 94) $
                                                            expectSome qtyOpt $ \qtyV ->
                                                              pwithTypedSem # pconstant integerType # qtyV # plam
                                                                ( \qtyPay qtyMem ->
                                                                    pguard (pcheckLeafMem qtyPay qtyMem) $
                                                                      pfieldsN 3 eFs $ \case
                                                                        [badKindD, badNodeD, qtyWitnessOpt] -> \eMore ->
                                                                          pnoMore eMore $
                                                                            plet (pasInt # badKindD) $ \badKind ->
                                                                              plet
                                                                                ( withOpt
                                                                                    qtyWitnessOpt
                                                                                    (7 #<= pasInt # pat 2 (pconstrFields qtyPay))
                                                                                    ( \qD ->
                                                                                        plet (pasInt # qD) $ \q ->
                                                                                          pcheckInt # qtyPay # q
                                                                                            #&& q #/= 0
                                                                                            #&& pif (badKind #== 2) (pinvert (pinQtyBound # q)) (pconstant True)
                                                                                    )
                                                                                )
                                                                                $ \qtyOk ->
                                                                                  pguard
                                                                                    ( qtyOk
                                                                                        #&& pcaseInt
                                                                                          badKind
                                                                                          [ pbytesLongerThan32 # currPay # badNodeD
                                                                                          , pbytesLongerThan32 # tokPay # badNodeD
                                                                                          , withOpt
                                                                                              qtyWitnessOpt
                                                                                              ( ptopNodeMatches # qtyPay # badNodeD # pnone # pnone
                                                                                                  #&& pconstr badNodeD (\nt _ -> nt #== 4)
                                                                                              )
                                                                                              (const (pconstant True))
                                                                                          ]
                                                                                    )
                                                                                    $ runFrom
                                                                                      # 0
                                                                                      # pconstrOf 0 [inOuter, pemptyCursor, pI inPol, pI 0, pI 1, pI 0, pconstrOf 0 [pB (pconstant ""), pB (pconstant ""), pI 0, pI valMem, pI 2], pnone]
                                                                        _ -> \_ -> perror
                                                                )
                                                        ]
                                            )
                                    )
                            )
                     in pif
                          (tag #== 94)
                          ( pfieldsN 4 args $ \case
                              [currV, tokV, qtyV, valV] -> \aMore -> pnoMore aMore (initWith currV tokV (psome qtyV) valV)
                              _ -> \_ -> perror
                          )
                          ( pguard (isSuccess #&& tag #== 95) $
                              pfieldsN 3 args $ \case
                                [currV, tokV, valV] -> \aMore -> pnoMore aMore (initWith currV tokV pnone valV)
                                _ -> \_ -> perror
                          )
                _ -> \_ -> perror
          PJust pair ->
            pmatch pair $ \case
              PPair fromCursor st -> runFrom # fromCursor # st

-- Mode 2: unionValue (96) & valueContains (97) ----------------------------------

-- | Shared merge-order check: when @checkOrder@ is True and @otherCur@ is
-- non-empty, authenticate @kThis@ against @kSumThis@ and @kOther@ against the
-- head of @otherCur@, requiring @kThis < kOther@.
pcheckMergeOrder :: Term s (PBool :--> PData :--> PData :--> PData :--> PByteString :--> PByteString :--> PBool)
pcheckMergeOrder = phoistAcyclic $ plam $ \checkOrder otherCur kSumThis peekOtherOpt kThis kOther ->
  pif
    checkOrder
    ( pif
        (pisEmptyCursor # otherCur)
        (pconstant True)
        ( expectSome peekOtherOpt $ \peekNode ->
            pcheckKey # kSumThis # kThis #&& ppeekKey # otherCur # peekNode # kOther #&& kThis #< kOther
        )
    )
    (pconstant True)

-- | State layout: @Constr 0 [outA, outB, outR, I accInt, I haltedFail, memPair, activeInnerOpt]@
-- where @memPair = Constr 0 [I memA, I memB, I modeFlag]@
-- @modeFlag@: 0 = 96 success, 1 = 96 overflow fail, 2 = 97 success, 3 = 97 neg-qty fail.
pmergeStep :: Term s (PData :--> PData :--> PData)
pmergeStep = phoistAcyclic $ plam $ \st step ->
  pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields st) $ \case
    [outA, outB, outR, accD, haltedD, memPair, activeOpt] ->
      plet (pasInt # pat 2 (pconstrFields memPair)) $ \mode ->
        plet (pasInt # accD) $ \acc ->
          pguard (pasInt # haltedD #== 0) $
            let mkSt oA oB oR ax hf act = pconstrOf 0 [oA, oB, oR, pI ax, pI hf, memPair, act]
                isUnion = mode #== 0
                isUnionFail = mode #== 1
                isContains = mode #== 2
                isContainsFail = mode #== 3
                checkOrd = isUnion #|| isContains
                closeIfDone oA oB oR ax hf iA iB iR =
                  pif
                    (pisEmptyCursor # iA #&& pisEmptyCursor # iB)
                    (pguard (pinvert isUnion #|| pisEmptyCursor # iR) (mkSt oA oB oR ax hf pnone))
                    (mkSt oA oB oR ax hf (psome (pconstrOf 0 [iA, iB, iR])))
             in pconstr step $ \sTag sFs ->
                  pcaseInt
                    sTag
                    [ -- 0: left-only outer policy (kA < kB or outB empty)
                      expectNone activeOpt $
                        pfieldsN 7 sFs $ \case
                          [pairA, cntAD, rootAD, peekBOpt, kAD, kBD, pairROpt] -> \more ->
                            pnoMore more $
                              ppeelPair # outA # pairA # plam
                                ( \kSumA vSumA outA' ->
                                    pguard (pcheckMergeOrder # checkOrd # outB # kSumA # peekBOpt # (pasByteStr # kAD) # (pasByteStr # kBD)) $
                                      pif
                                        isUnion
                                        ( plet (pasInt # cntAD) $ \cntA ->
                                            plet (popenMap # vSumA # cntA # (pasByteStr # rootAD)) $ \_ ->
                                              expectSome pairROpt $ \pairR ->
                                                ppeelPair # outR # pairR # plam
                                                  ( \kR vR outR' ->
                                                      pguard (psameSummary # kR # kSumA #&& psameSummary # vR # vSumA) $
                                                        mkSt outA' outB outR' (acc + cntA) 0 pnone
                                                  )
                                        )
                                        ( pif
                                            isContains
                                            ( plet (popenMap # vSumA # (pasInt # cntAD) # (pasByteStr # rootAD)) $ \inA ->
                                                mkSt outA' outB outR acc 0 (psome (pconstrOf 0 [inA, pemptyCursor, pemptyCursor]))
                                            )
                                            (mkSt outA' outB outR acc 0 pnone)
                                        )
                                )
                          _ -> \_ -> perror
                    , -- 1: right-only outer policy (kB < kA or outA empty)
                      expectNone activeOpt $
                        pfieldsN 7 sFs $ \case
                          [pairB, cntBD, rootBD, peekAOpt, kAD, kBD, pairROpt] -> \more ->
                            pnoMore more $
                              ppeelPair # outB # pairB # plam
                                ( \kSumB vSumB outB' ->
                                    pguard (pcheckMergeOrder # checkOrd # outA # kSumB # peekAOpt # (pasByteStr # kBD) # (pasByteStr # kAD)) $
                                      pif
                                        isUnion
                                        ( plet (pasInt # cntBD) $ \cntB ->
                                            plet (popenMap # vSumB # cntB # (pasByteStr # rootBD)) $ \_ ->
                                              expectSome pairROpt $ \pairR ->
                                                ppeelPair # outR # pairR # plam
                                                  ( \kR vR outR' ->
                                                      pguard (psameSummary # kR # kSumB #&& psameSummary # vR # vSumB) $
                                                        mkSt outA outB' outR' (acc + cntB) 0 pnone
                                                  )
                                        )
                                        ( pif
                                            isContains
                                            ( plet (popenMap # vSumB # (pasInt # cntBD) # (pasByteStr # rootBD)) $ \inB ->
                                                mkSt outA outB' outR 0 0 (psome (pconstrOf 0 [pemptyCursor, inB, pemptyCursor]))
                                            )
                                            (mkSt outA outB' outR acc 0 pnone)
                                        )
                                )
                          _ -> \_ -> perror
                    , -- 2: shared outer policy (kSumA == kSumB)
                      expectNone activeOpt $
                        pguard (pinvert isContainsFail) $
                          pfieldsN 9 sFs $ \case
                            [pairA, cntAD, rootAD, pairB, cntBD, rootBD, pairROpt, cntRD, rootRD] -> \more ->
                              pnoMore more $
                                ppeelPair # outA # pairA # plam
                                  ( \kSumA vSumA outA' ->
                                      ppeelPair # outB # pairB # plam
                                        ( \kSumB vSumB outB' ->
                                            pguard (psameSummary # kSumA # kSumB) $
                                              plet (popenMap # vSumA # (pasInt # cntAD) # (pasByteStr # rootAD)) $ \inA ->
                                                plet (popenMap # vSumB # (pasInt # cntBD) # (pasByteStr # rootBD)) $ \inB ->
                                                  pif
                                                    isUnion
                                                    ( withOpt
                                                        pairROpt
                                                        (mkSt outA' outB' outR acc 0 (psome (pconstrOf 0 [inA, inB, pemptyCursor])))
                                                        ( \pairR ->
                                                            ppeelPair # outR # pairR # plam
                                                              ( \kR vR outR' ->
                                                                  plet (pasInt # cntRD) $ \cntR ->
                                                                    pguard (psameSummary # kR # kSumA #&& 0 #< cntR) $
                                                                      plet (popenMap # vR # cntR # (pasByteStr # rootRD)) $ \inR ->
                                                                        mkSt outA' outB' outR' acc 0 (psome (pconstrOf 0 [inA, inB, inR]))
                                                              )
                                                        )
                                                    )
                                                    (mkSt outA' outB' outR acc 0 (psome (pconstrOf 0 [inA, inB, pemptyCursor])))
                                        )
                                  )
                            _ -> \_ -> perror
                    , -- 3: left-only inner token
                      expectSome activeOpt $ \act ->
                        pats [0, 1, 2] (pconstrFields act) $ \case
                          [inA, inB, inR] ->
                            pfieldsN 6 sFs $ \case
                              [pairA, peekBOpt, tkAD, tkBD, qAD, pairROpt] -> \more ->
                                pnoMore more $
                                  ppeelPair # inA # pairA # plam
                                    ( \tkSumA qSumA inA' ->
                                        pguard (pcheckMergeOrder # checkOrd # inB # tkSumA # peekBOpt # (pasByteStr # tkAD) # (pasByteStr # tkBD)) $
                                          pif
                                            isUnion
                                            ( expectSome pairROpt $ \pairR ->
                                                ppeelPair # inR # pairR # plam
                                                  ( \tkR qR inR' ->
                                                      pguard (psameSummary # tkR # tkSumA #&& psameSummary # qR # qSumA) $
                                                        closeIfDone outA outB outR (acc + 1) 0 inA' inB inR'
                                                  )
                                            )
                                            ( pif
                                                isContains
                                                ( plet (pasInt # qAD) $ \qA ->
                                                    pguard (pcheckInt # qSumA # qA #&& 0 #< qA) $
                                                      closeIfDone outA outB outR acc 0 inA' inB inR
                                                )
                                                ( pif
                                                    isContainsFail
                                                    ( plet (pasInt # qAD) $ \qA ->
                                                        pif
                                                          (qA #< 0)
                                                          (pguard (pcheckInt # qSumA # qA) (mkSt outA outB outR acc 1 pnone))
                                                          (closeIfDone outA outB outR acc 0 inA' inB inR)
                                                    )
                                                    (closeIfDone outA outB outR acc 0 inA' inB inR)
                                                )
                                            )
                                    )
                              _ -> \_ -> perror
                          _ -> perror
                    , -- 4: right-only inner token
                      expectSome activeOpt $ \act ->
                        pats [0, 1, 2] (pconstrFields act) $ \case
                          [inA, inB, inR] ->
                            pfieldsN 6 sFs $ \case
                              [pairB, peekAOpt, tkAD, tkBD, qBD, pairROpt] -> \more ->
                                pnoMore more $
                                  ppeelPair # inB # pairB # plam
                                    ( \tkSumB qSumB inB' ->
                                        pguard (pcheckMergeOrder # checkOrd # inA # tkSumB # peekAOpt # (pasByteStr # tkBD) # (pasByteStr # tkAD)) $
                                          pif
                                            isUnion
                                            ( expectSome pairROpt $ \pairR ->
                                                ppeelPair # inR # pairR # plam
                                                  ( \tkR qR inR' ->
                                                      pguard (psameSummary # tkR # tkSumB #&& psameSummary # qR # qSumB) $
                                                        closeIfDone outA outB outR (acc + 1) 0 inA inB' inR'
                                                  )
                                            )
                                            ( pif
                                                isContains
                                                ( plet (pasInt # qBD) $ \qB ->
                                                    pguard (pcheckInt # qSumB # qB #&& 0 #< qB) $
                                                      closeIfDone outA outB outR 0 0 inA inB' inR
                                                )
                                                (closeIfDone outA outB outR acc 0 inA inB' inR)
                                            )
                                    )
                              _ -> \_ -> perror
                          _ -> perror
                    , -- 5: shared inner token (tkSumA == tkSumB)
                      expectSome activeOpt $ \act ->
                        pats [0, 1, 2] (pconstrFields act) $ \case
                          [inA, inB, inR] ->
                            pfieldsN 5 sFs $ \case
                              [pairA, pairB, qAD, qBD, pairROpt] -> \more ->
                                pnoMore more $
                                  ppeelPair # inA # pairA # plam
                                    ( \tkSumA qSumA inA' ->
                                        ppeelPair # inB # pairB # plam
                                          ( \tkSumB qSumB inB' ->
                                              plet (pasInt # qAD) $ \qA ->
                                                plet (pasInt # qBD) $ \qB ->
                                                  pguard
                                                    ( psameSummary # tkSumA # tkSumB
                                                        #&& pcheckInt # qSumA # qA
                                                        #&& pcheckInt # qSumB # qB
                                                    )
                                                    $ pif
                                                      isUnion
                                                      ( plet (qA + qB) $ \qS ->
                                                          pguard (pinQtyBound # qS) $
                                                            pif
                                                              (qS #== 0)
                                                              (closeIfDone outA outB outR acc 0 inA' inB' inR)
                                                              ( expectSome pairROpt $ \pairR ->
                                                                  ppeelPair # inR # pairR # plam
                                                                    ( \tkR qR inR' ->
                                                                        pguard (psameSummary # tkR # tkSumA #&& pcheckInt # qR # qS) $
                                                                          closeIfDone outA outB outR (acc + 1) 0 inA' inB' inR'
                                                                    )
                                                              )
                                                      )
                                                      ( pif
                                                          isUnionFail
                                                          ( pguard (pinvert (pinQtyBound # (qA + qB))) $
                                                              mkSt outA outB outR acc 1 pnone
                                                          )
                                                          ( pguard (isContains #&& 0 #< qA #&& 0 #< qB) $
                                                              closeIfDone outA outB outR (pif (qA #< qB) 0 acc) 0 inA' inB' inR
                                                          )
                                                      )
                                          )
                                    )
                              _ -> \_ -> perror
                          _ -> perror
                    , -- 6: 97 arm 36 fail ONLY — open offending policy from A or B
                      expectNone activeOpt $
                        pguard isContainsFail $
                          pfieldsN 4 sFs $ \case
                            [isRightD, pairP, cntD, rootD] -> \more ->
                              pnoMore more $
                                plet (pasInt # isRightD #== 1) $ \isR ->
                                  ppeelPair # pif isR outB outA # pairP # plam
                                    ( \_ vSum remOut ->
                                        plet (popenMap # vSum # (pasInt # cntD) # (pasByteStr # rootD)) $ \inCur ->
                                          mkSt
                                            (pif isR outA remOut)
                                            (pif isR remOut outB)
                                            outR
                                            acc
                                            0
                                            (psome (pconstrOf 0 [inCur, pemptyCursor, pemptyCursor]))
                                    )
                            _ -> \_ -> perror
                    ]
    _ -> perror

-- | Mode 2 runner for @unionValue@ (96) & @valueContains@ (97).
prunMerge ::
  Term s PBool ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s (PMaybe (PPair PInteger PData)) ->
  Term s PInteger ->
  Term s (PMaybe PData)
prunMerge isSuccess tag bound args resRoot resVal hop fromOpt end =
  withValueHop hop $ \startOpt steps _ ->
    plet
      ( plam $ \fromCursor initSt ->
          pfoldSteps # pmergeStep # initSt # steps # plam
            ( \st' cnt ->
                pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields st') $ \case
                  [outA, outB, outR, accD, haltedD, memPair, activeOpt] ->
                    pats [0, 1, 2] (pconstrFields memPair) $ \case
                      [mAD, mBD, modeD] ->
                        plet (pasInt # mAD) $ \mA ->
                          plet (pasInt # mBD) $ \mB ->
                            plet (pasInt # modeD) $ \mode ->
                              plet (pasInt # haltedD #== 1) $ \halted ->
                                plet
                                  ( pif
                                      isSuccess
                                      (pisEmptyCursor # outA #&& pisEmptyCursor # outB #&& pconstr activeOpt (\t _ -> t #== 1))
                                      halted
                                  )
                                  $ \isDone ->
                                    pfinishOrContinue
                                      fromCursor
                                      end
                                      cnt
                                      isDone
                                      ( pif
                                          (tag #== 96)
                                          ( plet (psat # (1000 + 172116 * mA + 183150 * mB + 6 * mA * mB)) $ \bCpu ->
                                              plet (psat # (24 + (mA + mB) * 21)) $ \bMem ->
                                                pif
                                                  (mode #== 1)
                                                  (pfinalHalt # bound # bCpu # bMem)
                                                  ( pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                                      ( \_ resMem ->
                                                          pguard (pisEmptyCursor # outR #&& resMem #== pasInt # accD) $
                                                            pfinalReturn # bound # resRoot # bCpu # bMem
                                                      )
                                                  )
                                          )
                                          ( plet (psat # pif (mA #< mB) 213283 (618401 + 1998 * mA + 28258 * mB)) $ \bCpu ->
                                              pif
                                                (mode #== 3)
                                                (pfinalHalt # bound # bCpu # 1)
                                                ( pwithTypedSem # pconstant booleanType # resVal # plam
                                                    ( \resPay resMem ->
                                                        pguard
                                                          ( resMem #== 1
                                                              #&& psameSummary
                                                                # resPay
                                                                # pif (pasInt # accD #== 1) (pconstant trueDataSummary) (pconstant falseDataSummary)
                                                          )
                                                          (pfinalReturn # bound # resRoot # bCpu # 1)
                                                    )
                                                )
                                          )
                                      )
                                      st'
                      _ -> perror
                  _ -> perror
            )
      )
      $ \runFrom ->
        pmatch fromOpt $ \case
          PNothing ->
            pfieldsN 2 args $ \case
              [valA, valB] -> \aMore ->
                pnoMore aMore $
                  expectSome startOpt $ \startD ->
                    pfieldsN 6 (pconstrFields startD) $ \case
                      [polAD, rootAD, polBD, rootBD, polRD, rootRD] -> \sMore ->
                        pnoMore sMore $
                          pwithTypedSem # pconstant valueTypeCbor # valA # plam
                            ( \payA memA ->
                                pwithTypedSem # pconstant valueTypeCbor # valB # plam
                                  ( \payB memB ->
                                      plet (popenMap # payA # (pasInt # polAD) # (pasByteStr # rootAD)) $ \outA ->
                                        plet (popenMap # payB # (pasInt # polBD) # (pasByteStr # rootBD)) $ \outB ->
                                          plet (pif (tag #== 96) (pif isSuccess 0 1) (pif isSuccess 2 3)) $ \mode ->
                                            plet (pconstrOf 0 [pI memA, pI memB, pI mode]) $ \memPair ->
                                              pif
                                                (mode #== 0)
                                                ( pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                                    ( \payR _ ->
                                                        plet (popenMap # payR # (pasInt # polRD) # (pasByteStr # rootRD)) $ \outR ->
                                                          runFrom # 0 # pconstrOf 0 [outA, outB, outR, pI 0, pI 0, memPair, pnone]
                                                    )
                                                )
                                                (runFrom # 0 # pconstrOf 0 [outA, outB, pemptyCursor, pI (pif (mode #== 2) 1 0), pI 0, memPair, pnone])
                                  )
                            )
                      _ -> \_ -> perror
              _ -> \_ -> perror
          PJust pair ->
            pmatch pair $ \case
              PPair fromCursor st -> runFrom # fromCursor # st

-- Mode 3: unValueData (99) ------------------------------------------------------

ppushCountFrame :: Term s (PData :--> PByteString :--> PByteString)
ppushCountFrame = phoistAcyclic $ plam $ \frame tailRoot ->
  pblake2b_256 # (pconstant "MidgardCekValCountV1" <> pserialiseData # frame <> tailRoot)

-- | Extract exact list/pair option from a node + push its children onto the
-- non-canonical node-count worklist stack.
ppushNodeChildren :: Term s (PData :--> PData :--> PData :--> PByteString :--> PByteString)
ppushNodeChildren = phoistAcyclic $ plam $ \node listOpt pairOpt stackRoot ->
  pconstr node $ \nt nfs ->
    let pushList cnt =
          pif
            (cnt #== 0)
            stackRoot
            ( expectSome listOpt $ \lnk ->
                pats [5, 6] (pconstrFields lnk) $ \case
                  [pclD, mD] ->
                    ppushCountFrame
                      # pconstrOf 2 [pconstrOf 0 [pB (phashDataListNode # lnk), pI cnt, pclD, mD]]
                      # stackRoot
                  _ -> perror
            )
     in pcaseInt
          nt
          [ pushList (pasInt # pat 1 nfs) -- 0: ConstrSmall
          , pushList (pasInt # pat 3 nfs) -- 1: ConstrLarge
          , plet (pasInt # pat 0 nfs) $ \cnt -> -- 2: Map
              pif
                (cnt #== 0)
                stackRoot
                ( expectSome pairOpt $ \pr ->
                    pats [8, 9] (pconstrFields pr) $ \case
                      [pclD, mD] ->
                        ppushCountFrame
                          # pconstrOf 1 [pconstrOf 0 [pB (phashDataPairNode # pr), pI cnt, pclD, mD]]
                          # stackRoot
                      _ -> perror
                )
          , pushList (pasInt # pat 0 nfs) -- 3: List
          , stackRoot -- 4: Integer
          , stackRoot -- 5: Bytes
          ]

-- | Arm 31 @unValueData@ step.
-- State: @Constr 0 [outCur, I firstPol, B prevPol, I polCount, I entryCount, activeInnerOpt]@.
punValOkStep :: Term s (PData :--> PData :--> PData)
punValOkStep = phoistAcyclic $ plam $ \st step ->
  pats [0, 1, 2, 3, 4, 5] (pconstrFields st) $ \case
    [outCur, firstPolD, prevPolD, polCntD, entCntD, activeOpt] ->
      pconstr step $ \sTag sFs ->
        pcaseInt
          sTag
          [ -- 0: open outer policy
            expectNone activeOpt $
              pfieldsN 4 sFs $ \case
                [outPair, polD, tokCntD, tokRootD] -> \more ->
                  pnoMore more $
                    ppeelPair # outCur # outPair # plam
                      ( \kSum vSum outCur' ->
                          plet (pasByteStr # polD) $ \pol ->
                            plet (pasInt # tokCntD) $ \tokCnt ->
                              pguard
                                ( pcheckKey # kSum # pol
                                    #&& (pasInt # firstPolD #== 1 #|| pasByteStr # prevPolD #< pol)
                                    #&& 0 #< tokCnt
                                )
                                $ plet (popenMap # vSum # tokCnt # (pasByteStr # tokRootD))
                                $ \inCur ->
                                  pconstrOf 0 [outCur', pI 0, polD, polCntD, entCntD, psome (pconstrOf 0 [inCur, pI 1, pB (pconstant "")])]
                      )
                _ -> \_ -> perror
          , -- 1: validate inner token
            expectSome activeOpt $ \act ->
              pats [0, 1, 2] (pconstrFields act) $ \case
                [inCur, firstTokD, prevTokD] ->
                  pfieldsN 3 sFs $ \case
                    [inPair, tokD, qtyD] -> \more ->
                      pnoMore more $
                        ppeelPair # inCur # inPair # plam
                          ( \tkSum qSum inCur' ->
                              plet (pasByteStr # tokD) $ \tok ->
                                plet (pasInt # qtyD) $ \qty ->
                                  pguard
                                    ( pcheckKey # tkSum # tok
                                        #&& (pasInt # firstTokD #== 1 #|| pasByteStr # prevTokD #< tok)
                                        #&& pcheckInt # qSum # qty
                                        #&& qty #/= 0
                                        #&& pinQtyBound # qty
                                    )
                                    $ plet (pasInt # entCntD + 1)
                                    $ \ent' ->
                                      pconstrOf
                                        0
                                        [ outCur
                                        , firstPolD
                                        , prevPolD
                                        , polCntD
                                        , pI ent'
                                        , pif (pisEmptyCursor # inCur') pnone (psome (pconstrOf 0 [inCur', pI 0, tokD]))
                                        ]
                          )
                    _ -> \_ -> perror
                _ -> perror
          ]
    _ -> perror

-- | Shared key inspection for arm 36 @unValueData@ failure (outer policy or inner token key).
pcheckFailKey ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PByteString
        :--> PData
    )
pcheckFailKey = phoistAcyclic $ plam $ \kSum kNode kListOpt kPairOpt kBytesOpt firstD prevD bad stk ->
  pconstr kNode $ \knt knfs ->
    pif
      (knt #== 5 #&& pasInt # pat 1 knfs #<= pconstant maxValueKeyBytes)
      ( expectSome kBytesOpt $ \kbD ->
          plet (pasByteStr # kbD) $ \kb ->
            pguard (pcheckKey # kSum # kb) $
              pconstrOf
                0
                [ pI 0
                , kbD
                , pI (pif (pasInt # firstD #== 1 #|| pasByteStr # prevD #< kb) bad 1)
                , pB stk
                ]
      )
      ( pconstrOf
          0
          [ firstD
          , prevD
          , pI 1
          , pB (ppushNodeChildren # kNode # kListOpt # kPairOpt # stk)
          ]
      )

-- | Arm 36 @unValueData@ failure step (canonicality violation + exact node counting).
-- State: @Constr 0 [outCur, I firstPol, B prevPol, I nodeCount, I badSeen, activeInnerOpt, B stackRoot]@.
punValFailStep :: Term s (PData :--> PData :--> PData)
punValFailStep = phoistAcyclic $ plam $ \st step ->
  pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields st) $ \case
    [outCur, firstPolD, prevPolD, nodeCntD, badD, activeOpt, stackD] ->
      plet (pasInt # nodeCntD) $ \nc ->
        plet (pasInt # badD) $ \bad ->
          plet (pasByteStr # stackD) $ \stk ->
            pconstr step $ \sTag sFs ->
              pcaseInt
                sTag
                [ -- 0: inspect outer pair
                  expectNone activeOpt $
                    pfieldsN 8 sFs $ \case
                      [outPair, kNode, kListOpt, kPairOpt, kBytesOpt, vNode, vListOpt, vPairOpt] -> \more ->
                        pnoMore more $
                          ppeelPair # outCur # outPair # plam
                            ( \kSum vSum outCur' ->
                                pguard
                                  ( ptopNodeMatches # kSum # kNode # kListOpt # kPairOpt
                                      #&& ptopNodeMatches # vSum # vNode # vListOpt # vPairOpt
                                  )
                                  $ plet (pcheckFailKey # kSum # kNode # kListOpt # kPairOpt # kBytesOpt # firstPolD # prevPolD # bad # stk)
                                  $ \kRes ->
                                    pats [0, 1, 2, 3] (pconstrFields kRes) $ \case
                                      [fp', pp', bad1D, stk1D] ->
                                        plet (pasInt # bad1D) $ \bad1 ->
                                          plet (pasByteStr # stk1D) $ \stk1 ->
                                            pconstr vNode $ \vnt vnfs ->
                                              pif
                                                (vnt #== 2)
                                                ( plet (pasInt # pat 0 vnfs) $ \tokCnt ->
                                                    pif
                                                      (tokCnt #== 0)
                                                      (pconstrOf 0 [outCur', fp', pp', pI (nc + 2), pI 1, pnone, pB stk1])
                                                      ( plet (popenMap # vSum # tokCnt # (pasByteStr # pat 1 vnfs)) $ \inCur ->
                                                          pconstrOf 0 [outCur', fp', pp', pI (nc + 2), pI bad1, psome (pconstrOf 0 [inCur, pI 1, pB (pconstant "")]), pB stk1]
                                                      )
                                                )
                                                ( pconstrOf
                                                    0
                                                    [ outCur'
                                                    , fp'
                                                    , pp'
                                                    , pI (nc + 2)
                                                    , pI 1
                                                    , pnone
                                                    , pB (ppushNodeChildren # vNode # vListOpt # vPairOpt # stk1)
                                                    ]
                                                )
                                      _ -> perror
                            )
                      _ -> \_ -> perror
                , -- 1: inspect inner token pair
                  expectSome activeOpt $ \act ->
                    pats [0, 1, 2] (pconstrFields act) $ \case
                      [inCur, firstTokD, prevTokD] ->
                        pfieldsN 9 sFs $ \case
                          [inPair, tkNode, tkListOpt, tkPairOpt, tkBytesOpt, qNode, qListOpt, qPairOpt, qIntOpt] -> \more ->
                            pnoMore more $
                              ppeelPair # inCur # inPair # plam
                                ( \tkSum qSum inCur' ->
                                    pguard
                                      ( ptopNodeMatches # tkSum # tkNode # tkListOpt # tkPairOpt
                                          #&& ptopNodeMatches # qSum # qNode # qListOpt # qPairOpt
                                      )
                                      $ plet (pcheckFailKey # tkSum # tkNode # tkListOpt # tkPairOpt # tkBytesOpt # firstTokD # prevTokD # bad # stk)
                                      $ \tRes ->
                                        pats [0, 1, 2, 3] (pconstrFields tRes) $ \case
                                          [ft', pt', bad1D, stk1D] ->
                                            plet (pasInt # bad1D) $ \bad1 ->
                                              plet (pasByteStr # stk1D) $ \stk1 ->
                                                plet
                                                  ( pconstr qNode $ \qnt _ ->
                                                      pif
                                                        (qnt #== 4)
                                                        ( pif
                                                            (7 #<= pasInt # pat 2 (pconstrFields qSum))
                                                            (pconstrOf 0 [pI 1, pB stk1])
                                                            ( expectSome qIntOpt $ \qD ->
                                                                plet (pasInt # qD) $ \q ->
                                                                  pguard (pcheckInt # qSum # q) $
                                                                    pconstrOf 0 [pI (pif (q #== 0 #|| pinvert (pinQtyBound # q)) 1 bad1), pB stk1]
                                                            )
                                                        )
                                                        (pconstrOf 0 [pI 1, pB (ppushNodeChildren # qNode # qListOpt # qPairOpt # stk1)])
                                                  )
                                                  $ \qRes ->
                                                    pats [0, 1] (pconstrFields qRes) $ \case
                                                      [bad2D, stk2D] ->
                                                        pconstrOf
                                                          0
                                                          [ outCur
                                                          , firstPolD
                                                          , prevPolD
                                                          , pI (nc + 2)
                                                          , bad2D
                                                          , pif (pisEmptyCursor # inCur') pnone (psome (pconstrOf 0 [inCur', ft', pt']))
                                                          , stk2D
                                                          ]
                                                      _ -> perror
                                          _ -> perror
                                )
                          _ -> \_ -> perror
                      _ -> perror
                , -- 2: drain one frame from node-count worklist stack
                  pfieldsN 5 sFs $ \case
                    [frame, tailRootD, witnessNode, listOpt, pairOpt] -> \more ->
                      pnoMore more $
                        plet (pasByteStr # tailRootD) $ \tailR ->
                          pguard (stk #== ppushCountFrame # frame # tailR) $
                            pconstr frame $ \fTag fFs ->
                              pcaseInt
                                fTag
                                [ -- 0: NodeFrame(sum)
                                  pfieldsN 1 fFs $ \case
                                    [sumD] -> \fm ->
                                      pnoMore fm $
                                        pguard (ptopNodeMatches # sumD # witnessNode # listOpt # pairOpt) $
                                          pconstrOf 0 [outCur, firstPolD, prevPolD, pI (nc + 1), badD, activeOpt, pB (ppushNodeChildren # witnessNode # listOpt # pairOpt # tailR)]
                                    _ -> \_ -> perror
                                , -- 1: PairFrame(pairCur)
                                  pfieldsN 1 fFs $ \case
                                    [pCur] -> \fm ->
                                      pnoMore fm $
                                        ppeelPair # pCur # witnessNode # plam
                                          ( \kSum vSum pCur' ->
                                              plet (pif (pisEmptyCursor # pCur') tailR (ppushCountFrame # pconstrOf 1 [pCur'] # tailR)) $ \s1 ->
                                                plet (ppushCountFrame # pconstrOf 0 [vSum] # s1) $ \s2 ->
                                                  plet (ppushCountFrame # pconstrOf 0 [kSum] # s2) $ \s3 ->
                                                    pconstrOf 0 [outCur, firstPolD, prevPolD, nodeCntD, badD, activeOpt, pB s3]
                                          )
                                    _ -> \_ -> perror
                                , -- 2: ListFrame(listCur)
                                  pfieldsN 1 fFs $ \case
                                    [lCur] -> \fm ->
                                      pnoMore fm $
                                        ppeelList # lCur # witnessNode # plam
                                          ( \hSum lCur' ->
                                              plet (pif (pasInt # pat 1 (pconstrFields lCur') #== 0) tailR (ppushCountFrame # pconstrOf 2 [lCur'] # tailR)) $ \s1 ->
                                                plet (ppushCountFrame # pconstrOf 0 [hSum] # s1) $ \s2 ->
                                                  pconstrOf 0 [outCur, firstPolD, prevPolD, nodeCntD, badD, activeOpt, pB s2]
                                          )
                                    _ -> \_ -> perror
                                ]
                    _ -> \_ -> perror
                ]
    _ -> perror

-- | Mode 3 runner for @unValueData@ (99).
prunUnValueData ::
  Term s PBool ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s (PMaybe (PPair PInteger PData)) ->
  Term s PInteger ->
  Term s (PMaybe PData)
prunUnValueData isSuccess bound args resRoot resVal hop fromOpt end =
  withValueHop hop $ \startOpt steps _ ->
    pif
      isSuccess
      ( plet
          ( plam $ \fromCursor initSt ->
              pfoldSteps # punValOkStep # initSt # steps # plam
                ( \st' cnt ->
                    pats [0, 3, 4, 5] (pconstrFields st') $ \case
                      [outCur, polCntD, entCntD, activeOpt] ->
                        plet (pisEmptyCursor # outCur #&& pconstr activeOpt (\t _ -> t #== 1)) $ \isDone ->
                          pfinishOrContinue
                            fromCursor
                            end
                            cnt
                            isDone
                            ( pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                ( \_ resMem ->
                                    plet (pasInt # entCntD) $ \ent ->
                                      pguard (resMem #== ent) $
                                        plet (1 + 2 * pasInt # polCntD + 2 * ent) $ \s ->
                                          pfinalReturn # bound # resRoot # (psat # (1000 + s * (95933 + s))) # (psat # (1 + s * 11))
                                )
                            )
                            st'
                      _ -> perror
                )
          )
          $ \runOk ->
            pmatch fromOpt $ \case
              PNothing ->
                pfieldsN 1 args $ \case
                  [srcV] -> \aMore ->
                    pnoMore aMore $
                      expectSome startOpt $ \startD ->
                        pfieldsN 2 (pconstrFields startD) $ \case
                          [polCntD, pairRootD] -> \sMore ->
                            pnoMore sMore $
                              pwithTypedSem # pconstant dataType # srcV # plam
                                ( \srcPay srcMem ->
                                    pguard (pcheckDataMem srcPay srcMem) $
                                      pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                        ( \resPay _ ->
                                            pguard (psameSummary # resPay # srcPay) $
                                              plet (pasInt # polCntD) $ \polCnt ->
                                                plet (popenMap # srcPay # polCnt # (pasByteStr # pairRootD)) $ \outCur ->
                                                  runOk # 0 # pconstrOf 0 [outCur, pI 1, pB (pconstant ""), pI polCnt, pI 0, pnone]
                                        )
                                )
                          _ -> \_ -> perror
                  _ -> \_ -> perror
              PJust pair ->
                pmatch pair $ \case
                  PPair fromCursor st -> runOk # fromCursor # st
      )
      ( plet
          ( plam $ \fromCursor initSt ->
              pfoldSteps # punValFailStep # initSt # steps # plam
                ( \st' cnt ->
                    pats [0, 3, 4, 5, 6] (pconstrFields st') $ \case
                      [outCur, ncD, badD, activeOpt, stkD] ->
                        plet
                          ( pisEmptyCursor # outCur
                              #&& pconstr activeOpt (\t _ -> t #== 1)
                              #&& pasByteStr # stkD #== pconstant emptyValCountStack
                          )
                          $ \isDone ->
                            pfinishOrContinue
                              fromCursor
                              end
                              cnt
                              isDone
                              ( pguard (pasInt # badD #== 1) $
                                  plet (pasInt # ncD) $ \s ->
                                    pfinalHalt # bound # (psat # (1000 + s * (95933 + s))) # (psat # (1 + s * 11))
                              )
                              st'
                      _ -> perror
                )
          )
          $ \runFail ->
            pmatch fromOpt $ \case
              PNothing ->
                pfieldsN 1 args $ \case
                  [srcV] -> \aMore ->
                    pnoMore aMore $
                      expectSome startOpt $ \startD ->
                        pfieldsN 3 (pconstrFields startD) $ \case
                          [rootNode, listOpt, pairOpt] -> \sMore ->
                            pnoMore sMore $
                              pwithTypedSem # pconstant dataType # srcV # plam
                                ( \srcPay srcMem ->
                                    pguard (pcheckDataMem srcPay srcMem #&& ptopNodeMatches # srcPay # rootNode # listOpt # pairOpt) $
                                      pconstr rootNode $ \rnt rnfs ->
                                        pif
                                          (rnt #== 2)
                                          ( plet (popenMap # srcPay # (pasInt # pat 0 rnfs) # (pasByteStr # pat 1 rnfs)) $ \outCur ->
                                              runFail # 0 # pconstrOf 0 [outCur, pI 1, pB (pconstant ""), pI 1, pI 0, pnone, pB (pconstant emptyValCountStack)]
                                          )
                                          ( plet (ppushNodeChildren # rootNode # listOpt # pairOpt # pconstant emptyValCountStack) $ \stk0 ->
                                              runFail # 0 # pconstrOf 0 [pemptyCursor, pI 1, pB (pconstant ""), pI 1, pI 1, pnone, pB stk0]
                                          )
                                )
                          _ -> \_ -> perror
                  _ -> \_ -> perror
              PJust pair ->
                pmatch pair $ \case
                  PPair fromCursor st -> runFail # fromCursor # st
      )

-- Mode 4: scaleValue (100) ------------------------------------------------------

-- | State layout: @Constr 0 [outIn, outRes, I scalar, I valMem, I modeFlag, I haltedFail, activeInnerOpt]@
-- @modeFlag@: 0 = arm 31 non-zero scale, 1 = arm 36 overflow fail (@scalar == 0@ sentinel means huge @|scalar| >= 2^128@).
pscaleStep :: Term s (PData :--> PData :--> PData)
pscaleStep = phoistAcyclic $ plam $ \st step ->
  pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields st) $ \case
    [outIn, outRes, scalarD, valMemD, modeD, haltedD, activeOpt] ->
      plet (pasInt # scalarD) $ \sc ->
        plet (pasInt # modeD #== 0) $ \isOk ->
          pguard (pasInt # haltedD #== 0) $
            let mkSt oi oR hf act = pconstrOf 0 [oi, oR, scalarD, valMemD, modeD, pI hf, act]
             in pconstr step $ \sTag sFs ->
                  pcaseInt
                    sTag
                    [ -- 0: open/skip policy
                      expectNone activeOpt $
                        pfieldsN 5 sFs $ \case
                          [inPair, cntD, inRootD, resPairOpt, resRootD] -> \more ->
                            pnoMore more $
                              ppeelPair # outIn # inPair # plam
                                ( \kIn vIn outIn' ->
                                    plet (pasInt # cntD) $ \cnt ->
                                      pif
                                        isOk
                                        ( expectSome resPairOpt $ \resPair ->
                                            ppeelPair # outRes # resPair # plam
                                              ( \kRes vRes outRes' ->
                                                  pguard (psameSummary # kIn # kRes #&& 0 #< cnt) $
                                                    plet (popenMap # vIn # cnt # (pasByteStr # inRootD)) $ \inCur ->
                                                      plet (popenMap # vRes # cnt # (pasByteStr # resRootD)) $ \resCur ->
                                                        mkSt outIn' outRes' 0 (psome (pconstrOf 0 [inCur, resCur]))
                                              )
                                        )
                                        ( pif
                                            (cnt #== 0)
                                            (mkSt outIn' outRes 0 pnone)
                                            ( plet (popenMap # vIn # cnt # (pasByteStr # inRootD)) $ \inCur ->
                                                mkSt outIn' outRes 0 (psome (pconstrOf 0 [inCur, pemptyCursor]))
                                            )
                                        )
                                )
                          _ -> \_ -> perror
                    , -- 1: scale or witness overflow token
                      expectSome activeOpt $ \act ->
                        pats [0, 1] (pconstrFields act) $ \case
                          [inCur, resCur] ->
                            pfieldsN 3 sFs $ \case
                              [inPair, qD, resPairOpt] -> \more ->
                                pnoMore more $
                                  ppeelPair # inCur # inPair # plam
                                    ( \tkIn qSumIn inCur' ->
                                        plet (pasInt # qD) $ \q ->
                                          pif
                                            isOk
                                            ( expectSome resPairOpt $ \resPair ->
                                                ppeelPair # resCur # resPair # plam
                                                  ( \tkRes qSumRes resCur' ->
                                                      plet (sc * q) $ \q' ->
                                                        pguard
                                                          ( psameSummary # tkIn # tkRes
                                                              #&& pcheckInt # qSumIn # q
                                                              #&& pinQtyBound # q'
                                                              #&& pcheckInt # qSumRes # q'
                                                          )
                                                          $ pif
                                                            (pisEmptyCursor # inCur')
                                                            (pguard (pisEmptyCursor # resCur') (mkSt outIn outRes 0 pnone))
                                                            (mkSt outIn outRes 0 (psome (pconstrOf 0 [inCur', resCur'])))
                                                  )
                                            )
                                            ( withOpt
                                                resPairOpt
                                                ( pguard
                                                    ( pcheckInt # qSumIn # q
                                                        #&& q #/= 0
                                                        #&& (sc #== 0 #|| pinvert (pinQtyBound # (sc * q)))
                                                    )
                                                    (mkSt outIn outRes 1 pnone)
                                                )
                                                ( \_ ->
                                                    pif
                                                      (pisEmptyCursor # inCur')
                                                      (mkSt outIn outRes 0 pnone)
                                                      (mkSt outIn outRes 0 (psome (pconstrOf 0 [inCur', resCur])))
                                                )
                                            )
                                    )
                              _ -> \_ -> perror
                          _ -> perror
                    ]
    _ -> perror

-- | Mode 4 runner for @scaleValue@ (100).
prunScale ::
  Term s PBool ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s (PMaybe (PPair PInteger PData)) ->
  Term s PInteger ->
  Term s (PMaybe PData)
prunScale isSuccess bound args resRoot resVal hop fromOpt end =
  withValueHop hop $ \startOpt steps _ ->
    let finishScale m =
          plet (psat # (1000 + m * 277577)) $ \bCpu ->
            plet (psat # (12 + m * 21)) $ \bMem ->
              pif isSuccess (pfinalReturn # bound # resRoot # bCpu # bMem) (pfinalHalt # bound # bCpu # bMem)
     in plet
          ( plam $ \fromCursor initSt ->
              pfoldSteps # pscaleStep # initSt # steps # plam
                ( \st' cnt ->
                    pats [0, 1, 3, 5, 6] (pconstrFields st') $ \case
                      [outIn, outRes, valMemD, haltedD, activeOpt] ->
                        plet
                          ( pif
                              isSuccess
                              (pisEmptyCursor # outIn #&& pisEmptyCursor # outRes #&& pconstr activeOpt (\t _ -> t #== 1))
                              (pasInt # haltedD #== 1)
                          )
                          $ \isDone ->
                            pfinishOrContinue
                              fromCursor
                              end
                              cnt
                              isDone
                              (finishScale (pasInt # valMemD))
                              st'
                      _ -> perror
                )
          )
          $ \runFrom ->
            pmatch fromOpt $ \case
              PNothing ->
                pfieldsN 2 args $ \case
                  [scV, valV] -> \aMore ->
                    pnoMore aMore $
                      pwithTypedSem # pconstant integerType # scV # plam
                        ( \scPay scMem ->
                            pguard (pcheckLeafMem scPay scMem) $
                              pwithTypedSem # pconstant valueTypeCbor # valV # plam
                                ( \valPay valMem ->
                                    expectSome startOpt $ \startD ->
                                      pconstr startD $ \stTag stFs ->
                                        pcaseInt
                                          stTag
                                          [ -- 0: O(1) arm 31 fast path (valMem == 0 OR scalar == 0 -> empty Value)
                                            pguard (isSuccess #&& end #== 1) $
                                              pnoMore steps $
                                                pnoMore stFs $
                                                  pguard
                                                    ( (valMem #== 0 #&& psameSummary # valPay # pconstant emptyMapSummaryData)
                                                        #|| pcheckInt # scPay # 0
                                                    )
                                                    $ pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                                      ( \resPay resMem ->
                                                          pguard (resMem #== 0 #&& psameSummary # resPay # pconstant emptyMapSummaryData) $
                                                            finishScale valMem
                                                      )
                                          , -- 1: arm 31 non-zero scale over non-empty Value
                                            pguard isSuccess $
                                              pfieldsN 4 stFs $ \case
                                                [scD, polCntD, inRootD, resRootD] -> \sMore ->
                                                  pnoMore sMore $
                                                    plet (pasInt # scD) $ \sc ->
                                                      pguard (sc #/= 0 #&& pcheckInt # scPay # sc) $
                                                        pwithTypedSem # pconstant valueTypeCbor # resVal # plam
                                                          ( \resPay resMem ->
                                                              plet (pasInt # polCntD) $ \polCnt ->
                                                                pguard (resMem #== valMem) $
                                                                  plet (popenMap # valPay # polCnt # (pasByteStr # inRootD)) $ \outIn ->
                                                                    plet (popenMap # resPay # polCnt # (pasByteStr # resRootD)) $ \outRes ->
                                                                      runFrom # 0 # pconstrOf 0 [outIn, outRes, pI sc, pI valMem, pI 0, pI 0, pnone]
                                                          )
                                                _ -> \_ -> perror
                                          , -- 2: arm 36 overflow failure
                                            pguard (pinvert isSuccess) $
                                              pfieldsN 4 stFs $ \case
                                                [scOpt, scNodeOpt, polCntD, inRootD] -> \sMore ->
                                                  pnoMore sMore $
                                                    plet
                                                      ( withOpt
                                                          scOpt
                                                          ( expectSome scNodeOpt $ \scNode ->
                                                              pguard
                                                                ( ptopNodeMatches # scPay # scNode # pnone # pnone
                                                                    #&& pconstr scNode (\nt _ -> nt #== 4)
                                                                    #&& 7 #<= pasInt # pat 2 (pconstrFields scPay)
                                                                )
                                                                0
                                                          )
                                                          ( \scD ->
                                                              plet (pasInt # scD) $ \sc ->
                                                                pguard (sc #/= 0 #&& pcheckInt # scPay # sc) sc
                                                          )
                                                      )
                                                      $ \scVal ->
                                                        plet (pasInt # polCntD) $ \polCnt ->
                                                          pguard (0 #< polCnt) $
                                                            plet (popenMap # valPay # polCnt # (pasByteStr # inRootD)) $ \outIn ->
                                                              runFrom # 0 # pconstrOf 0 [outIn, pemptyCursor, pI scVal, pI valMem, pI 1, pI 0, pnone]
                                                _ -> \_ -> perror
                                          ]
                                )
                        )
                  _ -> \_ -> perror
              PJust pair ->
                pmatch pair $ \case
                  PPair fromCursor st -> runFrom # fromCursor # st

-- | Shared arm 31 / arm 36 witness unpacker for PV11 Value loop advancers.
withArmWitness ::
  Term s PBool ->
  Term s PData ->
  Term s PData ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PData -> Term s (PMaybe PData)) ->
  Term s (PMaybe PData)
withArmWitness isSuccess inner witness dispatch =
  plet (plam $ \tag args resRoot resVal -> dispatch tag args resRoot resVal) $ \go ->
    pif
      isSuccess
      ( pconstr inner $ \fCtor fFs ->
          pguard (fCtor #== 0) $
            pfieldsN 3 fFs $ \case
              [roots, argsD, resVal] -> \fMore ->
                pnoMore fMore $
                  pfieldsN 4 (pconstrFields witness) $ \case
                    [tagD, _, _, _] -> \wMore ->
                      pnoMore wMore $
                        go # (pasInt # tagD) # (pasList # argsD) # (pasByteStr # pat 2 (pconstrFields roots)) # resVal
                    _ -> \_ -> perror
              _ -> \_ -> perror
      )
      ( pconstr witness $ \wTag wFs ->
          pguard (wTag #== 36) $
            pfieldsN 3 wFs $ \case
              [tagD, argsD, _] -> \wMore ->
                pnoMore wMore $
                  go # (pasInt # tagD) # (pasList # argsD) # pconstant "" # pnone
              _ -> \_ -> perror
      )

{- | Dual-mode loop advancer for single-Value PV11 builtins (@94@ @insertCoin@,
@95@ @lookupCoin@, @100@ @scaleValue@), compiled into
@cek_core_staged_pv11_value_coin_loop.main@ (slot 15).
-}
padvancePv11ValueCoin ::
  Term
    s
    ( PBool
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvancePv11ValueCoin = phoistAcyclic $ plam $ \isSuccess bound inner witness hop fromOpt end ->
  withArmWitness isSuccess inner witness $ \tag args resRoot resVal ->
    pif
      (tag #== 94 #|| tag #== 95)
      (prunKeyed isSuccess tag bound args resRoot resVal hop fromOpt end)
      $ pguard (tag #== 100)
      $ prunScale isSuccess bound args resRoot resVal hop fromOpt end

{- | Dual-mode loop advancer for two-Value and @Data@-map PV11 builtins (@96@
@unionValue@, @97@ @valueContains@, @99@ @unValueData@), compiled into
@cek_core_staged_pv11_value_map_loop.main@ (slot 17).
-}
padvancePv11ValueMap ::
  Term
    s
    ( PBool
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvancePv11ValueMap = phoistAcyclic $ plam $ \isSuccess bound inner witness hop fromOpt end ->
  withArmWitness isSuccess inner witness $ \tag args resRoot resVal ->
    pif
      (tag #== 96 #|| tag #== 97)
      (prunMerge isSuccess tag bound args resRoot resVal hop fromOpt end)
      $ pguard (tag #== 99)
      $ prunUnValueData isSuccess bound args resRoot resVal hop fromOpt end
