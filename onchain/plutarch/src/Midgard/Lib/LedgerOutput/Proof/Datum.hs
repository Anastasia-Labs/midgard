{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Narrow ledger-output-proof datum traversal stage transitions and scalar
attestations of @onchain/aiken/lib/midgard/ledger-output-proof-datum.ak@
(100%, K128):

* Fold / frame steps: 'pfoldMap', 'pfoldList', 'pfinalizeFrame'.
* Head steps: 'pheadScalar', 'pheadSequence', 'pheadMap', 'pheadLargeConstructor'.
* Scalar attestations: 'pintegerScalarClaimIsExact', 'pbytesScalarClaimIsExact'.
* Frame reader & span selector: 'pframeDatumControl', 'pnextSourceSpan'.
* Scalar attach / advance steps: 'pattachInteger', 'pattachBytes',
  'padvanceInteger', 'padvanceBytes'.
* Large-constructor, close & terminal steps: 'padvanceLargeConstructor',
  'padvanceLargeFields', 'pclose', 'pfinish'.

Optimisations over the Aiken source:

* Direct wire-form construction ('psummaryOptToWire', direct 9-element
  traverse list splicing) removes every @encode_control_v1@ /
  @encode_optional_summary_v1 |> cbor_deserialise.expect_deserialise@
  roundtrip across all 17 stage transitions.
* 'pheadScalar', 'pheadSequence', 'pheadMap', 'pheadLargeConstructor',
  'pattachInteger', 'pattachBytes', and 'pclose' enforce the exact successor
  invariants locally instead of calling @Traverse.pcheckedControl@, preventing
  cross-family linking between integer, bytes, source-blob, and Blake2b codecs.
* 'pattachInteger', 'pattachBytes', 'padvanceInteger', and 'padvanceBytes'
  consume the attested @claimed_scalar@ directly via zero-copy
  'DI.pfromIntegerData' / 'DB.pfromBytesData' (whose representation is the
  identical @PBuiltinList PData@ of constructor fields), eliminating Aiken's
  @claimed_*@ re-decoding layer.
* 'pboundFrameWindowBytes' reads item 12 via 'Raw.pspanWindow' without
  intermediate @Option<LedgerOutputSpanWindowV1>@ boxing.
-}
module Midgard.Lib.LedgerOutput.Proof.Datum (
  -- * Fold & frame transitions
  pfoldMap,
  pfoldList,
  pfinalizeFrame,

  -- * Head transitions
  pheadScalar,
  pheadSequence,
  pheadMap,
  pheadLargeConstructor,

  -- * Scalar attestations
  pintegerScalarClaimIsExact,
  pbytesScalarClaimIsExact,

  -- * Frame reader & span selection
  pframeDatumControl,
  pnextSourceSpan,

  -- * Scalar attach & advance transitions
  pattachInteger,
  pattachBytes,
  padvanceInteger,
  padvanceBytes,

  -- * Large-constructor, close & terminal hand-off transitions
  padvanceLargeConstructor,
  padvanceLargeFields,
  pclose,
  pfinish,
) where

import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.CekData.BlobFrontier qualified as BF
import Midgard.Lib.CekData.Bytes qualified as DB
import Midgard.Lib.CekData.Frame qualified as DF
import Midgard.Lib.CekData.Integer qualified as DI
import Midgard.Lib.CekData.SourceBlob qualified as SB
import Midgard.Lib.CekData.Traverse qualified as Traverse
import Midgard.Lib.Data (
  pcaseInt,
  pat,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pisBare,
  pisNone,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Proof.Control (
  stageDatumTraversal,
  stageReferenceScriptCommitment,
  stageTerminal,
 )
import Midgard.Lib.LedgerOutput.Proof.Raw (
  PFrame,
  pinteger,
  pitem,
  preplace,
  pspanWindow,
 )
import Midgard.Lib.LedgerOutput.Proof.Stages (PStepResult (..), pfactsEmpty)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants & shared small helpers ---------------------------------------------

uint32Max, halfUint32Max, cardanoChunk, scanRefScriptLangIndex :: Integer
uint32Max = 4_294_967_295
halfUint32Max = 2_147_483_647
cardanoChunk = 64
scanRefScriptLangIndex = 19

noneD :: Term s PData
noneD = pconstant (PD.Constr 1 [])

consAll :: [Term s PData] -> Term s (PBuiltinList PData)
consAll = foldr (\x acc -> pconsBuiltin # x # acc) (pcon PNil)

isU32 :: Term s PInteger -> Term s PBool
isU32 x = 0 #<= x #&& x #<= pconstant uint32Max

-- | Unpack @Some(inner)@ (@Constr 0 [inner]@); anything else fails.
pexpectSome :: Term s PData -> Term s PData
pexpectSome d =
  pconstr d $ \tag fs ->
    pguard (tag #== 0) $
      pnonEmpty fs $ \v more -> pnoMore more v

-- | Convert @Option<DataSummaryV1>@ (Constr form) directly to wire @Data@.
psummaryOptToWire :: Term s PData -> Term s PData
psummaryOptToWire optD =
  pconstr optD $ \tag fs ->
    pif
      (tag #== 1)
      noneD
      (pconstrOf 0 [plistData # pconstrFields (pat 0 fs)])

-- | Replace frame item 7 with @Some(List items)@ and wrap in @Just (PAdvanced ...)@.
padvancedDatumItems :: Term s PFrame -> [Term s PData] -> Term s (PMaybe PStepResult)
padvancedDatumItems frame items =
  pcon . PJust . pcon . PAdvanced $
    preplace # frame # 7 # pconstrOf 0 [plistData # consAll items]

-- | Replace element at runtime index @target@ in a @PBuiltinList PData@.
preplaceListAt :: Term s (PBuiltinList PData :--> PInteger :--> PData :--> PBuiltinList PData)
preplaceListAt = phoistAcyclic $ plam $ \xs target val -> go # 0 # xs # target # val
  where
    go = pfix $ \self -> plam $ \i ys t v ->
      pcaseList ys (pcon PNil) $ \h rest ->
        pif
          (i #== t)
          (pconsBuiltin # v # rest)
          (pconsBuiltin # h # (self # (i + 1) # rest # t # v))

-- | Replace item @idx@ of frame item 7's traverse list with @Some(next)@.
preplaceScalar :: Term s PFrame -> Integer -> Term s PData -> Term s (PMaybe PStepResult)
preplaceScalar frame idx nextVal =
  plet (pexpectSome (pitem # frame # 7)) $ \d ->
    pcon . PJust . pcon . PAdvanced $
      preplace # frame # 7 # pconstrOf 0 [plistData # (preplaceListAt # (pasList # d) # pconstant idx # pconstrOf 0 [nextVal])]

-- | Shared datum-stage header check: LOP stage == 2, facts empty, item 7 is @Some(List [9 items])@.
pdatumControl9 ::
  Term s PFrame ->
  ([Term s PData] -> Term s r) ->
  Term s r
pdatumControl9 frame k =
  pguard (pinteger # frame # 1 #== pconstant stageDatumTraversal #&& pfactsEmpty # frame) $
    pfieldsN 9 (pasList # pexpectSome (pitem # frame # 7)) $ \fs more ->
      pnoMore more (k fs)

-- | Shared witness unpacker for non-window datum actions (@Constr 3 [Constr expected fields, None]@).
pactionFields ::
  Term s PData ->
  Integer ->
  (Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pactionFields witness expectedTag k =
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 3) $
      pfieldsN 2 wFs $ \case
        [actionD, winD] -> \wMore ->
          pnoMore wMore $
            pguard (pisNone # winD) $
              pconstr actionD $ \aTag aFs ->
                pguard (aTag #== pconstant expectedTag) (k aFs)
        _ -> \_ -> perror

-- | Direct span-window slice against frame item 12 without intermediate boxing.
pboundFrameWindowBytes ::
  Term s (PFrame :--> PInteger :--> PInteger :--> PByteString :--> PMaybe PByteString)
pboundFrameWindowBytes = phoistAcyclic $ plam $ \frame absStart len bs ->
  pspanWindow frame (pcon PNothing) $ \ws wl wd ->
    pif
      (0 #< len #&& ws #<= absStart #&& absStart + len #<= ws + wl #&& pblake2b_256 # bs #== wd)
      (pcon (PJust (psliceBS # (absStart - ws) # len # bs)))
      (pcon PNothing)

{- | Authenticate the span a datum step demands from @witness = Constr 3 [action, window]@:
* @PNothing@ -> requires @window == None@, hands @None@ bytes.
* @PJust (Constr 0 [absStart, 0])@ -> requires @window == None@, hands @Some ""@.
* @PJust (Constr 0 [absStart, len > 0])@ -> requires @window == Some(bytes)@,
  verifies digest and range against frame item 12, hands @Some(slice)@.
-}
psource ::
  Term s PFrame ->
  Term s (PMaybe PData) ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
psource frame reqSpan witness k =
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 3) $
      pfieldsN 2 wFs $ \case
        [actionD, winD] -> \wMore ->
          pnoMore wMore $
            pmatch reqSpan $ \case
              PNothing -> pguard (pisNone # winD) (k actionD noneD)
              PJust spanD ->
                pfieldsN 2 (pconstrFields spanD) $ \case
                  [sD, lD] -> \_ ->
                    plet (pasInt # lD) $ \len ->
                      pif
                        (len #== 0)
                        (pguard (pisNone # winD) (k actionD (pconstant (PD.Constr 0 [PD.B ""]))))
                        ( plet (pasByteStr # pexpectSome winD) $ \winBs ->
                            pmatch (pboundFrameWindowBytes # frame # (pasInt # sD) # len # winBs) $ \case
                              PNothing -> perror
                              PJust bs -> k actionD (pconstrOf 0 [pB bs])
                        )
                  _ -> \_ -> perror
        _ -> \_ -> perror

-- | Non-empty head-window source read (@len > 0@ guaranteed by @off < srcLen@).
pheadSource ::
  Term s PFrame ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Integer ->
  (Term s PByteString -> Term s r) ->
  Term s r
pheadSource frame srcStart srcLen off witness expectedActionTag k =
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 3) $
      pfieldsN 2 wFs $ \case
        [actionD, winD] -> \wMore ->
          pnoMore wMore $
            plet (srcLen - off) $ \remBytes ->
              plet (pif (remBytes #< pconstant Traverse.headBytes) remBytes (pconstant Traverse.headBytes)) $ \spanLen ->
                plet (pasByteStr # pexpectSome winD) $ \winBs ->
                  pmatch (pboundFrameWindowBytes # frame # (srcStart + off) # spanLen # winBs) $ \case
                    PNothing -> perror
                    PJust bs ->
                      pconstr actionD $ \aTag aFs ->
                        pguard (aTag #== pconstant expectedActionTag) $
                          pnoMore aFs (k bs)
        _ -> \_ -> perror

-- Fold & frame transitions -----------------------------------------------------

pfoldControl ::
  Term s PFrame ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
pfoldControl frame k =
  pdatumControl9 frame $ \case
    [vD, stD, startD, lenD, offD, rootD, intD, byteD, resD] ->
      plet (pasInt # lenD) $ \srcLen ->
        plet (pasInt # offD) $ \off ->
          plet (pasByteStr # rootD) $ \root ->
            pguard
              ( pasInt # vD #== 1
                  #&& pasInt # stD #== pconstant Traverse.stageFold
                  #&& isU32 (pasInt # startD)
                  #&& 0 #< srcLen
                  #&& srcLen #<= pconstant uint32Max
                  #&& 0 #<= off
                  #&& off #<= srcLen
                  #&& plengthBS # root #== 32
                  #&& pisNone # intD
                  #&& pisNone # byteD
                  #&& pisNone # resD
              )
              (k startD lenD offD srcLen off root)
    _ -> perror

-- | @ledger_output_proof_datum.fold_map(control, witness)@.
pfoldMap :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pfoldMap = phoistAcyclic $ plam $ \frame witness ->
  pfoldControl frame $ \startD lenD offD _ _ root ->
    pactionFields witness 7 $ \aFs ->
      pfieldsN 6 aFs $ \case
        [frameD, idxD, keyD, valD, kPathD, vPathD] -> \more ->
          pnoMore more $
            pmatch
              ( Traverse.pprevalidatedFoldMapNextFrameRoot
                  # root
                  # DF.pfromFrameData frameD
                  # (pasInt # idxD)
                  # keyD
                  # valD
                  # (pasList # kPathD)
                  # (pasList # vPathD)
              )
              $ \case
                PNothing -> pcon PNothing
                PJust nextRoot ->
                  padvancedDatumItems
                    frame
                    [pconstant (PD.I 1), pconstant (PD.I Traverse.stageFold), startD, lenD, offD, pB nextRoot, noneD, noneD, noneD]
        _ -> \_ -> perror

-- | @ledger_output_proof_datum.fold_list(control, witness)@.
pfoldList :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pfoldList = phoistAcyclic $ plam $ \frame witness ->
  pfoldControl frame $ \startD lenD offD _ _ root ->
    pactionFields witness 6 $ \aFs ->
      pfieldsN 4 aFs $ \case
        [frameD, idxD, childD, pathD] -> \more ->
          pnoMore more $
            pmatch
              ( Traverse.pprevalidatedFoldListNextFrameRoot
                  # root
                  # DF.pfromFrameData frameD
                  # (pasInt # idxD)
                  # childD
                  # (pasList # pathD)
              )
              $ \case
                PNothing -> pcon PNothing
                PJust nextRoot ->
                  padvancedDatumItems
                    frame
                    [pconstant (PD.I 1), pconstant (PD.I Traverse.stageFold), startD, lenD, offD, pB nextRoot, noneD, noneD, noneD]
        _ -> \_ -> perror

-- | @ledger_output_proof_datum.finalize_frame(control, witness)@.
pfinalizeFrame :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pfinalizeFrame = phoistAcyclic $ plam $ \frame witness ->
  pfoldControl frame $ \startD lenD offD srcLen off root ->
    pactionFields witness 8 $ \aFs ->
      pfieldsN 2 aFs $ \case
        [frameD, parentD] -> \more ->
          pnoMore more $
            pmatch
              ( Traverse.pprevalidatedFinalizeFrameTransition
                  # root
                  # off
                  # srcLen
                  # DF.pfromFrameData frameD
                  # parentD
              )
              $ \case
                PNothing -> pcon PNothing
                PJust transD ->
                  pfieldsN 3 (pconstrFields transD) $ \case
                    [nextStD, nextRootD, nextResD] -> \_ ->
                      padvancedDatumItems
                        frame
                        [pconstant (PD.I 1), nextStD, startD, lenD, offD, nextRootD, noneD, noneD, psummaryOptToWire nextResD]
                    _ -> \_ -> perror
        _ -> \_ -> perror

-- Head transitions -------------------------------------------------------------

pheadControl ::
  Term s PFrame ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
pheadControl frame k =
  pdatumControl9 frame $ \case
    [vD, stD, startD, lenD, offD, rootD, intD, byteD, resD] ->
      plet (pasInt # stD) $ \st ->
        plet (pasInt # startD) $ \srcStart ->
          plet (pasInt # lenD) $ \srcLen ->
            plet (pasInt # offD) $ \off ->
              plet (pasByteStr # rootD) $ \root ->
                pguard
                  ( pasInt # vD #== 1
                      #&& isU32 srcStart
                      #&& 0 #< srcLen
                      #&& srcLen #<= pconstant uint32Max
                      #&& 0 #<= off
                      #&& off #< srcLen
                      #&& pif
                        (st #== pconstant Traverse.stageHead)
                        (plengthBS # root #== 32 #|| (root #== pconstant "" #&& off #== 0))
                        (st #== pconstant Traverse.stageClose #&& plengthBS # root #== 32)
                      #&& pisNone # intD
                      #&& pisNone # byteD
                      #&& pisNone # resD
                  )
                  (k startD lenD offD rootD srcStart srcLen off root)
    _ -> perror

pseqHdrStage :: Term s PInteger -> Term s (PMaybe PInteger)
pseqHdrStage hdr =
  pif (hdr #== 128) (pcon (PJust (pconstant Traverse.stageFold))) $
    pif (hdr #== 159) (pcon (PJust (pconstant Traverse.stageHead))) (pcon PNothing)

pintegerItemLen :: Term s PByteString -> Term s (PMaybe PInteger)
pintegerItemLen bs =
  plet (pbyteAt bs 0) $ \first ->
    pif
      (first #< 32)
      ( pmatch (pheadAtMajor 0 bs 0) $ \case
          PCborHeadV1 nextOff _ -> pcon (PJust nextOff)
          PNoCborHeadV1 -> pcon PNothing
      )
      ( pif
          (first #< 64)
          ( pmatch (pheadAtMajor 1 bs 0) $ \case
              PCborHeadV1 nextOff _ -> pcon (PJust nextOff)
              PNoCborHeadV1 -> pcon PNothing
          )
          ( pif
              (first #== 194 #|| first #== 195)
              ( pmatch (pheadAtMajor 2 bs 1) $ \case
                  PCborHeadV1 nextOff val ->
                    pif (val #<= pconstant cardanoChunk) (pcon (PJust (nextOff + val))) (pcon PNothing)
                  PNoCborHeadV1 -> pcon PNothing
              )
              (pcon PNothing)
          )
      )

-- | @ledger_output_proof_datum.head_scalar(control, witness)@.
pheadScalar :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pheadScalar = phoistAcyclic $ plam $ \frame witness ->
  pheadControl frame $ \startD lenD offD rootD srcStart srcLen off _ ->
    pheadSource frame srcStart srcLen off witness 1 $ \bs ->
      plet (pbyteAt bs 0) $ \first ->
        plet (srcStart + off) $ \itemStart ->
          let mkWire st sStart sLen sFifth =
                plistData # consAll [pconstant (PD.I 1), pI st, pI sStart, pI sLen, pI sFifth, noneD]
              outBytes bWire =
                padvancedDatumItems frame [pconstant (PD.I 1), pconstant (PD.I Traverse.stageBytes), startD, lenD, offD, rootD, noneD, pconstrOf 0 [bWire], noneD]
              outInt iWire =
                padvancedDatumItems frame [pconstant (PD.I 1), pconstant (PD.I Traverse.stageInteger), startD, lenD, offD, rootD, pconstrOf 0 [iWire], noneD, noneD]
           in pif
                (first #== 95)
                (outBytes (mkWire (pconstant DB.stageMeasure) itemStart 1 0))
                ( pif
                    (64 #<= first #&& first #< 96)
                    ( pmatch (pheadAtMajor 2 bs 0) $ \case
                        PCborHeadV1 nextOff val ->
                          plet (nextOff + val) $ \itemLen ->
                            pif
                              (val #<= pconstant cardanoChunk #&& off + itemLen #<= srcLen)
                              (outBytes (mkWire (pconstant DB.stageSyntax) itemStart itemLen 0))
                              (pcon PNothing)
                        PNoCborHeadV1 -> pcon PNothing
                    )
                    ( pif
                        (2 #<= plengthBS # bs #&& (first #== 194 #|| first #== 195) #&& pbyteAt bs 1 #== 95)
                        (outInt (mkWire (pconstant DI.stageMeasure) itemStart 2 (pif (first #== 195) 1 0)))
                        ( pmatch (pintegerItemLen bs) $ \case
                            PNothing -> pcon PNothing
                            PJust itemLen ->
                              pif
                                (off + itemLen #<= srcLen)
                                (outInt (mkWire (pconstant DI.stageSyntax) itemStart itemLen 0))
                                (pcon PNothing)
                        )
                    )
                )

-- | @ledger_output_proof_datum.head_sequence(control, witness)@.
pheadSequence :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pheadSequence = phoistAcyclic $ plam $ \frame witness ->
  pheadControl frame $ \startD lenD _ _ srcStart srcLen off root ->
    pheadSource frame srcStart srcLen off witness 2 $ \bs ->
      plet (plengthBS # bs) $ \bLen ->
        let finishOpen opened headLen nextSt =
              plet (off + headLen) $ \nextOff ->
                pif
                  (pif (nextSt #== pconstant Traverse.stageHead) (nextOff #< srcLen) (nextOff #<= srcLen))
                  ( padvancedDatumItems
                      frame
                      [pconstant (PD.I 1), pI nextSt, startD, lenD, pI nextOff, pB (DF.phashFrameChecked # opened), noneD, noneD, noneD]
                  )
                  (pcon PNothing)
            openSmall ctor prefLen =
              pif
                (prefLen #< bLen)
                ( pmatch (pseqHdrStage (pbyteAt bs prefLen)) $ \case
                    PNothing -> pcon PNothing
                    PJust st -> finishOpen (DF.pinitialSmallConstrFrame # ctor # root) (prefLen + 1) st
                )
                (pcon PNothing)
            openList =
              pmatch (pseqHdrStage (pbyteAt bs 0)) $ \case
                PNothing -> pcon PNothing
                PJust st -> finishOpen (DF.pinitialListFrame # root) 1 st
         in pif
              (2 #<= bLen #&& pbyteAt bs 0 #== 216 #&& plet (pbyteAt bs 1) (\b1 -> 121 #<= b1 #&& b1 #<= 127))
              (openSmall (pbyteAt bs 1 - 121) 2)
              ( pif
                  (3 #<= bLen #&& pbyteAt bs 0 #== 217)
                  ( plet (pbyteAt bs 1 * 256 + pbyteAt bs 2) $ \tag ->
                      pif (1280 #<= tag #&& tag #<= 1400) (openSmall (tag - 1273) 3) openList
                  )
                  openList
              )

-- | @ledger_output_proof_datum.head_map(control, witness)@.
pheadMap :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pheadMap = phoistAcyclic $ plam $ \frame witness ->
  pheadControl frame $ \startD lenD _ _ srcStart srcLen off root ->
    pheadSource frame srcStart srcLen off witness 3 $ \bs ->
      pmatch (pheadAtMajor 5 bs 0) $ \case
        PCborHeadV1 nextOff val ->
          pif
            (val #<= pconstant halfUint32Max)
            ( plet (off + nextOff) $ \cursor' ->
                plet (pif (val #== 0) (pconstant Traverse.stageFold) (pconstant Traverse.stageHead)) $ \nextSt ->
                  pif
                    (pif (nextSt #== pconstant Traverse.stageHead) (cursor' #< srcLen) (cursor' #<= srcLen))
                    ( padvancedDatumItems
                        frame
                        [ pconstant (PD.I 1)
                        , pI nextSt
                        , startD
                        , lenD
                        , pI cursor'
                        , pB (DF.phashFrameChecked # (DF.pinitialMapFrame # root # (val + val)))
                        , noneD
                        , noneD
                        , noneD
                        ]
                    )
                    (pcon PNothing)
            )
            (pcon PNothing)
        PNoCborHeadV1 -> pcon PNothing

-- | @ledger_output_proof_datum.head_large_constructor(control, witness)@.
pheadLargeConstructor :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pheadLargeConstructor = phoistAcyclic $ plam $ \frame witness ->
  pheadControl frame $ \startD lenD _ rootD srcStart srcLen off _ ->
    pheadSource frame srcStart srcLen off witness 4 $ \bs ->
      pif
        (3 #<= plengthBS # bs #&& psliceBS # 0 # 3 # bs #== pconstant "\xd8\x66\x82")
        ( pmatch (pheadAtMajor 0 bs 3) $ \case
            PCborHeadV1 nextOff val ->
              plet (off + 3) $ \off' ->
                plet (nextOff - 3) $ \ctorLen ->
                  pif
                    (128 #<= val #&& off' + ctorLen #< srcLen)
                    ( plet
                        (plistData # consAll [pconstant (PD.I 1), pconstant (PD.I DI.stageSyntax), pI (srcStart + off'), pI ctorLen, pconstant (PD.I 0), noneD])
                        $ \intWire ->
                          padvancedDatumItems
                            frame
                            [pconstant (PD.I 1), pconstant (PD.I Traverse.stageLargeConstructor), startD, lenD, pI off', rootD, pconstrOf 0 [intWire], noneD, noneD]
                    )
                    (pcon PNothing)
            PNoCborHeadV1 -> pcon PNothing
        )
        (pcon PNothing)

-- Scalar attestations ----------------------------------------------------------

pscalarPrefix ::
  Term s PFrame ->
  Integer ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s r) ->
  Term s r
pscalarPrefix frame kind k =
  pdatumControl9 frame $ \case
    [vD, stD, startD, lenD, offD, rootD, intD, byteD, resD] ->
      plet (pasInt # startD) $ \srcStart ->
        plet (pasInt # lenD) $ \srcLen ->
          plet (pasInt # offD) $ \off ->
            plet (pasByteStr # rootD) $ \root ->
              pguard
                ( pasInt # vD #== 1
                    #&& pasInt # stD #== pconstant kind
                    #&& isU32 srcStart
                    #&& 0 #< srcLen
                    #&& srcLen #<= pconstant uint32Max
                    #&& 0 #<= off
                    #&& off #<= srcLen
                    #&& (root #== pconstant "" #|| plengthBS # root #== 32)
                    #&& pisNone # resD
                )
                $ if kind == Traverse.stageInteger
                  then pguard (pisNone # byteD) (k startD lenD offD rootD srcStart srcLen off (pexpectSome intD))
                  else pguard (pisNone # intD) (k startD lenD offD rootD srcStart srcLen off (pexpectSome byteD))
    _ -> perror

-- | @ledger_output_proof_datum.integer_scalar_claim_is_exact(control, claimed)@.
pintegerScalarClaimIsExact :: Term s (PFrame :--> PData :--> PBool)
pintegerScalarClaimIsExact = phoistAcyclic $ plam $ \frame claimed ->
  pscalarPrefix frame Traverse.stageInteger $ \startD lenD offD rootD srcStart srcLen off inner ->
    plet (DI.pcontrolFromData # inner) $ \ic ->
      pfieldsN 4 (pto ic) $ \case
        [_, _, iStartD, iLenD] -> \_ ->
          plet (pasInt # iStartD) $ \iStart ->
            pguard
              ( iStart #== srcStart + off
                  #&& iStart + pasInt # iLenD #<= srcStart + srcLen
              )
              (claimed #== pconstrOf 0 [startD, lenD, offD, rootD, DI.ptoIntegerData ic])
        _ -> \_ -> perror

-- | @ledger_output_proof_datum.bytes_scalar_claim_is_exact(control, claimed)@.
pbytesScalarClaimIsExact :: Term s (PFrame :--> PData :--> PBool)
pbytesScalarClaimIsExact = phoistAcyclic $ plam $ \frame claimed ->
  pscalarPrefix frame Traverse.stageBytes $ \startD lenD offD rootD srcStart srcLen off inner ->
    plet (DB.pcontrolFromData # inner) $ \bc ->
      pfieldsN 4 (pto bc) $ \case
        [_, _, bStartD, bLenD] -> \_ ->
          plet (pasInt # bStartD) $ \bStart ->
            pguard
              ( bStart #== srcStart + off
                  #&& bStart + pasInt # bLenD #<= srcStart + srcLen
              )
              (claimed #== pconstrOf 0 [startD, lenD, offD, rootD, DB.ptoBytesData bc])
        _ -> \_ -> perror

-- Frame-form readers & span selection ------------------------------------------

pframeOptional :: (Term s PData -> Term s PData) -> Term s PData -> Term s PData
pframeOptional decode optD =
  pconstr optD $ \tag fs ->
    pcaseList
      fs
      (pguard (tag #== 1) noneD)
      (\inner more -> pnoMore more $ pguard (tag #== 0) (pconstrOf 0 [decode inner]))

pframeBlake256 :: Term s (PData :--> PData)
pframeBlake256 = phoistAcyclic $ plam $ \d ->
  pfieldsN 9 (pasList # d) $ \case
    [v, st, cur, tot, cv, ab, abl, wv, rnd] -> \more ->
      pnoMore more $
        pconstrOf
          0
          [ pI (pasInt # v)
          , pI (pasInt # st)
          , pI (pasInt # cur)
          , pI (pasInt # tot)
          , pB (pasByteStr # cv)
          , pB (pasByteStr # ab)
          , pI (pasInt # abl)
          , pB (pasByteStr # wv)
          , pI (pasInt # rnd)
          ]
    _ -> \_ -> perror

pframePeaks :: Term s (PBuiltinList PData :--> PBuiltinList PData)
pframePeaks = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) $ \h rest ->
    pfieldsN 3 (pasList # h) $ \case
      [ht, r, bl] -> \more ->
        pnoMore more $
          pconsBuiltin # pconstrOf 0 [pI (pasInt # ht), pB (pasByteStr # r), pI (pasInt # bl)] # (self # rest)
      _ -> \_ -> perror

pframeFrontier :: Term s (PData :--> PData)
pframeFrontier = phoistAcyclic $ plam $ \d ->
  pfieldsN 4 (pasList # d) $ \case
    [v, cnt, bl, pks] -> \more ->
      pnoMore more $
        pguard (pasInt # v #== pconstant BF.version) $
          pconstrOf 0 [pI (pasInt # cnt), pI (pasInt # bl), plistData # (pframePeaks # (pasList # pks))]
    _ -> \_ -> perror

pframeBlob :: Term s (PData :--> PData)
pframeBlob = phoistAcyclic $ plam $ \d ->
  pfieldsN 6 (pasList # d) $ \case
    [v, st, sStart, sLen, fD, hD] -> \more ->
      pnoMore more $
        pconstrOf
          0
          [ pI (pasInt # v)
          , pI (pasInt # st)
          , pI (pasInt # sStart)
          , pI (pasInt # sLen)
          , pframeFrontier # fD
          , pframeOptional (pframeBlake256 #) hD
          ]
    _ -> \_ -> perror

-- | Shared frame-form reader for both integer and bytes scalar controls (identical 6-field wire shape).
pframeScalar :: Term s (PData :--> PData)
pframeScalar = phoistAcyclic $ plam $ \d ->
  pfieldsN 6 (pasList # d) $ \case
    [v, st, sStart, sLen, fifth, blobD] -> \more ->
      pnoMore more $
        pconstrOf
          0
          [ pI (pasInt # v)
          , pI (pasInt # st)
          , pI (pasInt # sStart)
          , pI (pasInt # sLen)
          , pI (pasInt # fifth)
          , pframeOptional (pframeBlob #) blobD
          ]
    _ -> \_ -> perror

-- | @ledger_output_proof_datum.frame_datum_control(control)@.
pframeDatumControl :: Term s (PFrame :--> Traverse.PTraverseControl)
pframeDatumControl = phoistAcyclic $ plam $ \frame ->
  pfieldsN 9 (pasList # pexpectSome (pitem # frame # 7)) $ \case
    [v, st, start, len, off, root, intD, byteD, _res] -> \more ->
      pnoMore more $
        pcon . Traverse.PTraverseControl $
          consAll
            [ pI (pasInt # v)
            , pI (pasInt # st)
            , pI (pasInt # start)
            , pI (pasInt # len)
            , pI (pasInt # off)
            , pB (pasByteStr # root)
            , pframeOptional (pframeScalar #) intD
            , pframeOptional (pframeScalar #) byteD
            , noneD
            ]
    _ -> \_ -> perror

-- | @ledger_output_proof_datum.next_source_span(control)@.
pnextSourceSpan :: Term s (PFrame :--> PMaybe (PPair PInteger PInteger))
pnextSourceSpan = phoistAcyclic $ plam $ \frame ->
  pmatch (Traverse.pprevalidatedNextSourceSpan # (pframeDatumControl # frame)) $ \case
    PNothing -> pcon PNothing
    PJust spanD ->
      pfieldsN 2 (pconstrFields spanD) $ \case
        [sD, lD] -> \_ -> pcon (PJust (pcon (PPair (pasInt # sD) (pasInt # lD))))
        _ -> \_ -> perror

-- Scalar attach & advance transitions ------------------------------------------

pclaimedScalarFields ::
  Term s PData ->
  (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s r) ->
  Term s r
pclaimedScalarFields claimed k =
  pconstr claimed $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 5 fs $ \case
        [sD, lD, oD, rD, scD] -> \more ->
          pnoMore more $
            k (pasInt # sD) (pasInt # lD) (pasInt # oD) (pasByteStr # rD) scD
        _ -> \_ -> perror

-- | Attach a finalized scalar summary directly into the wire traverse frame.
pattachScalarSummary ::
  Term s PFrame ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s (PMaybe PStepResult)
pattachScalarSummary frame srcStart srcLen nextOff curRoot summary parentOpt =
  pif
    (isU32 srcStart #&& 0 #< srcLen #&& srcLen #<= pconstant uint32Max #&& 0 #<= nextOff #&& nextOff #<= srcLen)
    ( pif
        (curRoot #== pconstant "")
        ( pconstr parentOpt $ \pt pfs ->
            pif
              (pt #== 1)
              ( pnoMore pfs $
                  pif
                    (nextOff #== srcLen)
                    ( padvancedDatumItems
                        frame
                        [ pconstant (PD.I 1)
                        , pconstant (PD.I Traverse.stageTerminal)
                        , pI srcStart
                        , pI srcLen
                        , pI nextOff
                        , pconstant (PD.B "")
                        , noneD
                        , noneD
                        , pconstrOf 0 [plistData # pconstrFields summary]
                        ]
                    )
                    (pcon PNothing)
              )
              (pguard (pt #== 0) $ pnonEmpty pfs $ \_ more -> pnoMore more (pcon PNothing))
        )
        ( pconstr parentOpt $ \pt pfs ->
            pcaseInt
              pt
              [ pnonEmpty pfs $ \pfD more ->
                  pnoMore more $
                    plet (DF.pfromFrameData pfD) $ \pf ->
                      pif
                        (DF.pframeIsWellFormed # pf #&& DF.phashFrameChecked # pf #== curRoot)
                        ( pmatch (DF.pappendChildChecked # pf # summary) $ \case
                            PNothing -> pcon PNothing
                            PJust nextParent ->
                              pfieldsN 8 (pto nextParent) $ \case
                                [kindD, _, _, _, _, _, expD, cntD] -> \_ ->
                                  plet
                                    ( pif
                                        (pasInt # kindD #== pconstant DF.mapFrame)
                                        (pif (pasInt # cntD #< pasInt # expD) (pconstant Traverse.stageHead) (pconstant Traverse.stageFold))
                                        (pconstant Traverse.stageClose)
                                    )
                                    $ \nextSt ->
                                      pif
                                        (pif (nextSt #== pconstant Traverse.stageHead #|| nextSt #== pconstant Traverse.stageClose) (nextOff #< srcLen) (pconstant True))
                                        ( padvancedDatumItems
                                            frame
                                            [pconstant (PD.I 1), pI nextSt, pI srcStart, pI srcLen, pI nextOff, pB (DF.phashFrameChecked # nextParent), noneD, noneD, noneD]
                                        )
                                        (pcon PNothing)
                                _ -> \_ -> perror
                        )
                        (pcon PNothing)
              , pnoMore pfs (pcon PNothing)
              ]
        )
    )
    (pcon PNothing)

-- | @ledger_output_proof_datum.attach_integer(control, witness, claimed_scalar)@.
pattachInteger :: Term s (PFrame :--> PData :--> PData :--> PMaybe PStepResult)
pattachInteger = phoistAcyclic $ plam $ \frame witness claimedScalar ->
  pguard (pinteger # frame # 1 #== pconstant stageDatumTraversal #&& pfactsEmpty # frame) $
    pclaimedScalarFields claimedScalar $ \srcStart srcLen off curRoot scalarD ->
      pactionFields witness 5 $ \aFs ->
        pnonEmpty aFs $ \parentD more ->
          pnoMore more $
            plet (DI.pfromIntegerData scalarD) $ \ic ->
              pmatch (DI.pfinalize # ic) $ \case
                PNothing -> pcon PNothing
                PJust summary ->
                  pattachScalarSummary frame srcStart srcLen (off + pasInt # pat 3 (pto ic)) curRoot summary parentD

-- | @ledger_output_proof_datum.attach_bytes(control, witness, claimed_scalar)@.
pattachBytes :: Term s (PFrame :--> PData :--> PData :--> PMaybe PStepResult)
pattachBytes = phoistAcyclic $ plam $ \frame witness claimedScalar ->
  pguard (pinteger # frame # 1 #== pconstant stageDatumTraversal #&& pfactsEmpty # frame) $
    pclaimedScalarFields claimedScalar $ \srcStart srcLen off curRoot scalarD ->
      pactionFields witness 5 $ \aFs ->
        pnonEmpty aFs $ \parentD more ->
          pnoMore more $
            plet (DB.pfromBytesData scalarD) $ \bc ->
              pmatch (DB.pfinalize # bc) $ \case
                PNothing -> pcon PNothing
                PJust summary ->
                  pattachScalarSummary frame srcStart srcLen (off + pasInt # pat 3 (pto bc)) curRoot summary parentD

-- | @ledger_output_proof_datum.advance_integer(control, witness, claimed_scalar)@.
padvanceInteger :: Term s (PFrame :--> PData :--> PData :--> PMaybe PStepResult)
padvanceInteger = phoistAcyclic $ plam $ \frame witness claimedScalar ->
  pguard (pinteger # frame # 1 #== pconstant stageDatumTraversal #&& pfactsEmpty # frame) $
    pclaimedScalarFields claimedScalar $ \srcStart srcLen off root scalarD ->
      pevaluated off $
        pevaluated root $
          plet (DI.pfromIntegerData scalarD) $ \ic ->
            pguard (pasInt # pat 1 (pto ic) #/= pconstant DI.stageTerminal) $
              plet (srcStart + srcLen) $ \sourceEnd ->
                psource frame (DI.pprevalidatedNextSourceSpan # ic # sourceEnd) witness $ \actionD bytesOpt ->
                  pconstr actionD $ \aTag aFs ->
                    pguard (aTag #== 0) $
                      pnoMore aFs $
                        pmatch (DI.pprevalidatedStep # ic # sourceEnd # bytesOpt) $ \case
                          PNothing -> pcon PNothing
                          PJust nextIc ->
                            pguard (pasInt # pat 2 (pto nextIc) #== pasInt # pat 2 (pto ic)) $
                              preplaceScalar frame 6 (DI.pcontrolData # nextIc)

-- | @ledger_output_proof_datum.advance_bytes(control, witness, claimed_scalar)@.
padvanceBytes :: Term s (PFrame :--> PData :--> PData :--> PMaybe PStepResult)
padvanceBytes = phoistAcyclic $ plam $ \frame witness claimedScalar ->
  pguard (pinteger # frame # 1 #== pconstant stageDatumTraversal #&& pfactsEmpty # frame) $
    pclaimedScalarFields claimedScalar $ \srcStart srcLen off root scalarD ->
      pevaluated off $
        pevaluated root $
          plet (DB.pfromBytesData scalarD) $ \bc ->
            pguard (pasInt # pat 1 (pto bc) #/= pconstant DB.stageTerminal) $
              plet (srcStart + srcLen) $ \sourceEnd ->
                psource frame (DB.pprevalidatedNextSourceSpan # bc # sourceEnd) witness $ \actionD bytesOpt ->
                  pconstr actionD $ \aTag aFs ->
                    pguard (aTag #== 0) $
                      pnoMore aFs $
                        pmatch (DB.pprevalidatedStep # bc # sourceEnd # bytesOpt) $ \case
                          PNothing -> pcon PNothing
                          PJust nextBc ->
                            pguard (pasInt # pat 2 (pto nextBc) #== pasInt # pat 2 (pto bc)) $
                              preplaceScalar frame 7 (DB.pcontrolData # nextBc)

-- Large constructor, large fields, close & finish ------------------------------

plargeStageControl ::
  Term s PFrame ->
  Integer ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s DI.PIntegerControl -> Term s r) ->
  Term s r
plargeStageControl frame kind k =
  pdatumControl9 frame $ \case
    [vD, stD, startD, lenD, offD, rootD, intD, byteD, resD] ->
      plet (pasInt # startD) $ \srcStart ->
        plet (pasInt # lenD) $ \srcLen ->
          plet (pasInt # offD) $ \off ->
            plet (pasByteStr # rootD) $ \root ->
              pguard
                ( pasInt # vD #== 1
                    #&& pasInt # stD #== pconstant kind
                    #&& isU32 srcStart
                    #&& 0 #< srcLen
                    #&& srcLen #<= pconstant uint32Max
                    #&& 0 #<= off
                    #&& off #<= srcLen
                    #&& (root #== pconstant "" #|| plengthBS # root #== 32)
                    #&& pisNone # byteD
                    #&& pisNone # resD
                )
                $ plet (DI.pcontrolFromData # pexpectSome intD)
                $ \ic ->
                  pfieldsN 4 (pto ic) $ \case
                    [_, iStD, iStartD, iLenD] -> \_ ->
                      plet (pasInt # iStartD) $ \iStart ->
                        plet (pasInt # iLenD) $ \iLen ->
                          pguard
                            ( ( if kind == Traverse.stageLargeConstructor
                                  then iStart #== srcStart + off #&& off + iLen #< srcLen
                                  else pasInt # iStD #== pconstant DI.stageTerminal #&& iStart + iLen #== srcStart + off #&& off #< srcLen
                              )
                                #&& srcStart #<= iStart
                                #&& iStart + iLen #<= srcStart + srcLen
                            )
                            (k startD lenD intD srcStart srcLen off root ic)
                    _ -> \_ -> perror
    _ -> perror

-- | @ledger_output_proof_datum.advance_large_constructor(control, witness)@.
padvanceLargeConstructor :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
padvanceLargeConstructor = phoistAcyclic $ plam $ \frame witness ->
  plargeStageControl frame Traverse.stageLargeConstructor $ \startD lenD intD srcStart srcLen off root ic ->
    pfieldsN 4 (pto ic) $ \case
      [_, iStD, iStartD, iLenD] -> \_ ->
        plet (pasInt # iStD) $ \iSt ->
          pif
            (iSt #== pconstant DI.stageTerminal)
            ( psource frame (pcon PNothing) witness $ \actionD _ ->
                pconstr actionD $ \aTag aFs ->
                  pguard (aTag #== 0) $
                    pnoMore aFs $
                      padvancedDatumItems
                        frame
                        [ pconstant (PD.I 1)
                        , pconstant (PD.I Traverse.stageLargeFields)
                        , startD
                        , lenD
                        , pI (off + pasInt # iLenD)
                        , pB root
                        , intD
                        , noneD
                        , noneD
                        ]
            )
            ( psource frame (DI.pprevalidatedNextSourceSpan # ic # (srcStart + srcLen)) witness $ \actionD bytesOpt ->
                pconstr actionD $ \aTag aFs ->
                  pguard (aTag #== 0) $
                    pnoMore aFs $
                      plet
                        ( pif
                            (iSt #== pconstant DI.stageSyntax)
                            ( pconstr bytesOpt $ \bTag bFs ->
                                bTag #== 0
                                  #&& pnonEmpty
                                    bFs
                                    ( \bsD _ ->
                                        pmatch (DI.pparseLargeConstructorSyntax # (pasByteStr # bsD) # (pasInt # iLenD)) $ \case
                                          PNothing -> pconstant False
                                          PJust _ -> pconstant True
                                    )
                            )
                            (pconstant True)
                        )
                        $ \syntaxOk ->
                          pif
                            syntaxOk
                            ( pmatch (DI.pprevalidatedDefiniteStep # ic # bytesOpt) $ \case
                                PNothing -> pcon PNothing
                                PJust nextIc ->
                                  pguard (pasInt # pat 2 (pto nextIc) #== pasInt # iStartD) $
                                    pif
                                      (off + pasInt # pat 3 (pto nextIc) #< srcLen)
                                      (preplaceScalar frame 6 (DI.pcontrolData # nextIc))
                                      (pcon PNothing)
                            )
                            (pcon PNothing)
            )
      _ -> \_ -> perror

-- | @ledger_output_proof_datum.advance_large_fields(control, witness)@.
padvanceLargeFields :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
padvanceLargeFields = phoistAcyclic $ plam $ \frame witness ->
  plargeStageControl frame Traverse.stageLargeFields $ \startD lenD _ srcStart srcLen off root ic ->
    pfieldsN 6 (pto ic) $ \case
      [_, _, _, iLenD, iMemD, iBlobD] -> \_ ->
        plet (SB.pfromSourceBlobData (pexpectSome iBlobD)) $ \activeBlob ->
          psource frame (pcon (PJust (pconstrOf 0 [pI (srcStart + off), pconstant (PD.I 1)]))) witness $ \actionD bytesOpt ->
            pconstr actionD $ \aTag aFs ->
              pguard (aTag #== 0) $
                pnoMore aFs $
                  pmatch (BF.pfinalizeChecked # pat 4 (pto activeBlob)) $ \case
                    PNothing -> pcon PNothing
                    PJust ctorRoot ->
                      plet (pbyteAt (pasByteStr # pexpectSome bytesOpt) 0) $ \hdr ->
                        pif
                          (hdr #== 128 #|| hdr #== 159)
                          ( plet (pif (hdr #== 128) (pconstant Traverse.stageFold) (pconstant Traverse.stageHead)) $ \nextSt ->
                              pif
                                (nextSt #== pconstant Traverse.stageHead #&& srcLen #<= off + 1)
                                (pcon PNothing)
                                ( plet (DF.pinitialLargeConstrFrame # ctorRoot # (pasInt # iLenD) # (pasInt # iMemD) # root) $ \opened ->
                                    padvancedDatumItems
                                      frame
                                      [pconstant (PD.I 1), pI nextSt, startD, lenD, pI (off + 1), pB (DF.phashFrameChecked # opened), noneD, noneD, noneD]
                                )
                          )
                          (pcon PNothing)
      _ -> \_ -> perror

-- | @ledger_output_proof_datum.close(control, witness)@.
pclose :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pclose = phoistAcyclic $ plam $ \frame witness ->
  pdatumControl9 frame $ \case
    [vD, stD, startD, lenD, offD, rootD, intD, byteD, resD] ->
      plet (pasInt # startD) $ \srcStart ->
        plet (pasInt # lenD) $ \srcLen ->
          plet (pasInt # offD) $ \off ->
            plet (pasByteStr # rootD) $ \root ->
              pguard
                ( pasInt # vD #== 1
                    #&& pasInt # stD #== pconstant Traverse.stageClose
                    #&& isU32 srcStart
                    #&& 0 #< srcLen
                    #&& srcLen #<= pconstant uint32Max
                    #&& 0 #<= off
                    #&& off #< srcLen
                    #&& plengthBS # root #== 32
                    #&& pisNone # intD
                    #&& pisNone # byteD
                    #&& pisNone # resD
                )
                $ pheadSource frame srcStart srcLen off witness 0
                $ \bs ->
                  pif
                    (pbyteAt bs 0 #== 255)
                    ( padvancedDatumItems
                        frame
                        [pconstant (PD.I 1), pconstant (PD.I Traverse.stageFold), startD, lenD, pI (off + 1), rootD, noneD, noneD, noneD]
                    )
                    (pcon PNothing)
    _ -> perror

-- | @ledger_output_proof_datum.finish(control, witness)@.
pfinish :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pfinish = phoistAcyclic $ plam $ \frame witness ->
  pguard
    ( pinteger # frame # 1 #== pconstant stageDatumTraversal
        #&& pfactsEmpty # frame
        #&& pasInt # pat 1 (pasList # pexpectSome (pitem # frame # 7)) #== pconstant Traverse.stageTerminal
        #&& pisBare 0 # witness
    )
    $ plet (pasInt # pat scanRefScriptLangIndex (pasList # (pitem # frame # 5)))
    $ \refLang ->
      plet
        (pif (refLang #== -1) (pconstant stageTerminal) (pconstant stageReferenceScriptCommitment))
        $ \nextStage ->
          pcon . PJust . pcon . PAdvanced $ preplace # frame # 1 # pI nextStage
