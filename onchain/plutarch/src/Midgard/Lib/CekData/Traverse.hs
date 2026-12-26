{- | Resumable authenticated Plutus @Data@ CBOR traversal machine of
@onchain/aiken/lib/midgard/cek-data-traverse-v1.ak@
(@midgard/cek_data_traverse_v1@).

A control is 'PTraverseControl': the 9-element @PBuiltinList PData@ of
@[version, stage, source_start, source_length, offset, frame_root, integer,
bytes, result]@, giving O(1) conversion from/to @Constr 0 [9 items]@ and
completing slice 3 of 3 of the @cek-data@ kernel alongside
"Midgard.Lib.CekData.BlobFrontier", "Midgard.Lib.CekData.SourceBlob",
"Midgard.Lib.CekData.Frame", "Midgard.Lib.CekData.Bytes", and
"Midgard.Lib.CekData.Integer".

Optimisations over the Aiken source:

* 'pdecodeControl' exploits the disjoint-option invariant (at most one of
  @integer@, @bytes@, or @result@ is @Some@ in any well-formed stage) to slice
  the exact canonical wire bytes directly into 'DI.pdecodeControl' or
  'DB.pdecodeControl' without linking @cbor_deserialise@ or round-tripping
  'pencodeControl'.
* 'pstep' validates 'pcontrolIsWellFormed' once on entry and avoids redundant
  nested scalar/blob/Blake2b re-validation on scalar advance steps.
* 'punreadableScalarRead' and 'punreadableFrameRead' keep their call graphs
  strictly separated so split refusal validators link no unused code.
-}
module Midgard.Lib.CekData.Traverse (
  version,
  headBytes,
  maxSourceSpan,
  stageHead,
  stageInteger,
  stageBytes,
  stageLargeConstructor,
  stageLargeFields,
  stageClose,
  stageFold,
  stageTerminal,
  PTraverseControl (..),
  pfromTraverseData,
  ptoTraverseData,
  pcontrolIsWellFormed,
  pinitialControl,
  pencodeOptionalSummary,
  pencodeControl,
  pcontrolFromData,
  pdecodeControl,
  pnextSourceSpan,
  pprevalidatedNextSourceSpan,
  pprevalidatedHeadScalar,
  pprevalidatedHeadSequence,
  pprevalidatedHeadMap,
  pprevalidatedHeadLargeConstructor,
  pprevalidatedAttachInteger,
  pprevalidatedAttachBytes,
  pprevalidatedAdvanceInteger,
  pprevalidatedAdvanceBytes,
  pprevalidatedAdvanceLargeConstructor,
  pprevalidatedAdvanceLargeFields,
  pprevalidatedClose,
  pprevalidatedFinalizeFrameTransition,
  pprevalidatedFoldMapNextFrameRoot,
  pprevalidatedFoldListNextFrameRoot,
  pstep,
  punreadableRead,
  punreadableScalarRead,
  punreadableFrameRead,
  punreadable,
  pfinalize,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.CekData.BlobFrontier qualified as BF
import Midgard.Lib.CekData.Bytes qualified as DB
import Midgard.Lib.CekData.Frame qualified as DF
import Midgard.Lib.CekData.Integer qualified as DI
import Midgard.Lib.CekData.SourceBlob qualified as SB
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pconsByte,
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
import Midgard.Lib.NativeTx.Codec (pbyteAt, pcborUint)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -----------------------------------------------------------------------

version, headBytes, maxSourceSpan :: Integer
version = 1
headBytes = 14
maxSourceSpan = 132

stageHead, stageInteger, stageBytes, stageLargeConstructor :: Integer
stageLargeFields, stageClose, stageFold, stageTerminal :: Integer
stageHead = 0
stageInteger = 1
stageBytes = 2
stageLargeConstructor = 3
stageLargeFields = 4
stageClose = 5
stageFold = 6
stageTerminal = 7

uint32Max, uint64Max, halfUint32Max, cardanoChunk :: Integer
uint32Max = 4_294_967_295
uint64Max = 18_446_744_073_709_551_615
halfUint32Max = 2_147_483_647
cardanoChunk = 64

-- Control type --------------------------------------------------------------------

newtype PTraverseControl (s :: S) = PTraverseControl (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PTraverseControl)

pfromTraverseData :: Term s PData -> Term s PTraverseControl
pfromTraverseData d = pcon (PTraverseControl (pconstrFields d))

ptoTraverseData :: Term s PTraverseControl -> Term s PData
ptoTraverseData c = pforgetData (pconstrBuiltin # 0 # pto c)

pconsD :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pconsD = phoistAcyclic pconsBuiltin

consAll :: [Term s PData] -> Term s (PBuiltinList PData)
consAll = foldr (\x acc -> pconsD # x # acc) (pcon PNil)

pminInt :: Term s (PInteger :--> PInteger :--> PInteger)
pminInt = phoistAcyclic $ plam $ \a b -> pif (a #< b) a b

isU32 :: Term s PInteger -> Term s PBool
isU32 v = 0 #<= v #&& v #<= pconstant uint32Max

isOptHash :: Term s PByteString -> Term s PBool
isOptHash bs = bs #== pconstant "" #|| plengthBS # bs #== 32

encodeOptHash :: Term s PByteString -> Term s PByteString
encodeOptHash bs = pif (bs #== pconstant "") (pconstant "\x40") (pconstant "\x58\x20" <> bs)

isNoneOpt :: Term s PData -> Term s PBool
isNoneOpt d = pconstr d (\t _ -> t #== 1)

psummaryWf :: Term s (PData :--> PBool)
psummaryWf = phoistAcyclic $ plam $ \s ->
  pfieldsN 3 (pconstrFields s) $ \fs _ -> case fs of
    [rD, clD, memD] ->
      plengthBS # (pasByteStr # rD) #== 32
        #&& plet (pasInt # clD) (\cl -> 0 #< cl #&& cl #<= pconstant uint64Max)
        #&& plet (pasInt # memD) (\m -> 4 #<= m #&& m #<= pconstant uint64Max)
    _ -> perror

poptSummaryWf :: Term s (PData :--> PBool)
poptSummaryWf = phoistAcyclic $ plam $ \optD ->
  pconstr optD $ \t fs ->
    pif (t #== 1) (pconstant True) (pnonEmpty fs $ \s _ -> psummaryWf # s)

-- 1. control_is_well_formed -------------------------------------------------------

pnestedIntegerFits :: Term s (PInteger :--> PInteger :--> PInteger :--> DI.PIntegerControl :--> PBool :--> PBool)
pnestedIntegerFits = phoistAcyclic $ plam $ \srcStart srcLen off ic startsAtCursor ->
  DI.pcontrolIsWellFormed # ic
    #&& pfieldsN 4 (pto ic)
      ( \ifs _ -> case ifs of
          [_, _, iStartD, iLenD] ->
            plet (pasInt # iStartD) $ \iStart ->
              plet (pasInt # iLenD) $ \iLen ->
                plet (srcStart + off) $ \absCur ->
                  pif startsAtCursor (iStart #== absCur) (iStart + iLen #== absCur)
                    #&& srcStart #<= iStart
                    #&& iStart + iLen #<= srcStart + srcLen
          _ -> perror
      )

-- | @control_is_well_formed(control)@.
pcontrolIsWellFormed :: Term s (PTraverseControl :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \control ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
      pasInt # vD #== pconstant version
        #&& plet (pasInt # stD)
          ( \st ->
              0 #<= st
                #&& st #<= pconstant stageTerminal
                #&& plet (pasInt # startD)
                  ( \srcStart ->
                      isU32 srcStart
                        #&& plet (pasInt # lenD)
                          ( \srcLen ->
                              1 #<= srcLen
                                #&& srcLen #<= pconstant uint32Max
                                #&& plet (pasInt # offD)
                                  ( \off ->
                                      0 #<= off
                                        #&& off #<= srcLen
                                        #&& plet (pasByteStr # fRootD)
                                          ( \fRoot ->
                                              isOptHash fRoot
                                                #&& poptSummaryWf # resD
                                                #&& pcaseInt
                                                  st
                                                  [ -- 0: stage_head
                                                    off #< srcLen
                                                      #&& (plengthBS # fRoot #== 32 #|| off #== 0)
                                                      #&& isNoneOpt intD
                                                      #&& isNoneOpt bytesD
                                                      #&& isNoneOpt resD
                                                  , -- 1: stage_integer
                                                    pconstr intD $ \it ifs ->
                                                      it #== 0
                                                        #&& isNoneOpt bytesD
                                                        #&& isNoneOpt resD
                                                        #&& pnonEmpty ifs (\iD _ -> pnestedIntegerFits # srcStart # srcLen # off # DI.pfromIntegerData iD # pconstant True)
                                                  , -- 2: stage_bytes
                                                    pconstr bytesD $ \bt bfs ->
                                                      bt #== 0
                                                        #&& isNoneOpt intD
                                                        #&& isNoneOpt resD
                                                        #&& pnonEmpty bfs
                                                          ( \bD _ ->
                                                              plet (DB.pfromBytesData bD) $ \bc ->
                                                                DB.pcontrolIsWellFormed # bc
                                                                  #&& pfieldsN 4 (pto bc)
                                                                    ( \bcfs _ -> case bcfs of
                                                                        [_, _, bStartD, bLenD] ->
                                                                          pasInt # bStartD #== srcStart + off
                                                                            #&& off + pasInt # bLenD #<= srcLen
                                                                        _ -> perror
                                                                    )
                                                          )
                                                  , -- 3: stage_large_constructor
                                                    pconstr intD $ \it ifs ->
                                                      it #== 0
                                                        #&& isNoneOpt bytesD
                                                        #&& isNoneOpt resD
                                                        #&& pnonEmpty ifs
                                                          ( \iD _ ->
                                                              plet (DI.pfromIntegerData iD) $ \ic ->
                                                                pnestedIntegerFits # srcStart # srcLen # off # ic # pconstant True
                                                                  #&& off + pasInt # pat 3 (pto ic) #< srcLen
                                                          )
                                                  , -- 4: stage_large_fields
                                                    pconstr intD $ \it ifs ->
                                                      it #== 0
                                                        #&& isNoneOpt bytesD
                                                        #&& isNoneOpt resD
                                                        #&& pnonEmpty ifs
                                                          ( \iD _ ->
                                                              plet (DI.pfromIntegerData iD) $ \ic ->
                                                                pasInt # pat 1 (pto ic) #== pconstant DI.stageTerminal
                                                                  #&& pnestedIntegerFits # srcStart # srcLen # off # ic # pconstant False
                                                                  #&& off #< srcLen
                                                          )
                                                  , -- 5: stage_close
                                                    plengthBS # fRoot #== 32
                                                      #&& isNoneOpt intD
                                                      #&& isNoneOpt bytesD
                                                      #&& isNoneOpt resD
                                                      #&& off #< srcLen
                                                  , -- 6: stage_fold
                                                    plengthBS # fRoot #== 32
                                                      #&& isNoneOpt intD
                                                      #&& isNoneOpt bytesD
                                                      #&& isNoneOpt resD
                                                  , -- 7: stage_terminal
                                                    off #== srcLen
                                                      #&& fRoot #== pconstant ""
                                                      #&& isNoneOpt intD
                                                      #&& isNoneOpt bytesD
                                                      #&& pconstr resD (\rt _ -> rt #== 0)
                                                  ]
                                          )
                                  )
                          )
                  )
          )
    _ -> perror

pcheckedControl :: Term s (PTraverseControl :--> PMaybe PTraverseControl)
pcheckedControl = phoistAcyclic $ plam $ \c ->
  pif (pcontrolIsWellFormed # c) (pcon (PJust c)) (pcon PNothing)

-- 2. initial_control_v1 -----------------------------------------------------------

-- | @initial_control_v1(source_start, source_length)@.
pinitialControl :: Term s (PInteger :--> PInteger :--> PTraverseControl)
pinitialControl = phoistAcyclic $ plam $ \sourceStart sourceLen ->
  pguard (isU32 sourceStart #&& 1 #<= sourceLen #&& sourceLen #<= pconstant uint32Max) $
    pcon . PTraverseControl $
      consAll
        [ pconstant (PD.I version)
        , pconstant (PD.I stageHead)
        , pI sourceStart
        , pI sourceLen
        , pconstant (PD.I 0)
        , pconstant (PD.B "")
        , pconstant (PD.Constr 1 [])
        , pconstant (PD.Constr 1 [])
        , pconstant (PD.Constr 1 [])
        ]

-- 3–4. Wire encoding --------------------------------------------------------------

pencodeOptSummaryChecked :: Term s (PData :--> PByteString)
pencodeOptSummaryChecked = phoistAcyclic $ plam $ \optD ->
  pconstr optD $ \t fs ->
    pif
      (t #== 1)
      (pconstant "\xd8\x7a\x80")
      ( pnonEmpty fs $ \s _ ->
          pfieldsN 3 (pconstrFields s) $ \sfs _ -> case sfs of
            [rD, clD, memD] ->
              pconstant "\xd8\x79\x9f\x83\x58\x20"
                <> pasByteStr # rD
                <> pcborUint # (pasInt # clD)
                <> pcborUint # (pasInt # memD)
                <> pconstant "\xff"
            _ -> perror
      )

-- | @encode_optional_summary_v1(value)@.
pencodeOptionalSummary :: Term s (PData :--> PByteString)
pencodeOptionalSummary = phoistAcyclic $ plam $ \optD ->
  pconstr optD $ \t fs ->
    pif
      (t #== 1)
      (pconstant "\xd8\x7a\x80")
      ( pnonEmpty fs $ \s _ ->
          pfieldsN 3 (pconstrFields s) $ \sfs _ -> case sfs of
            [rD, clD, memD] ->
              plet (pasByteStr # rD) $ \r ->
                plet (pasInt # clD) $ \cl ->
                  plet (pasInt # memD) $ \m ->
                    pguard
                      (plengthBS # r #== 32 #&& 0 #< cl #&& cl #<= pconstant uint64Max #&& 4 #<= m #&& m #<= pconstant uint64Max)
                      (pconstant "\xd8\x79\x9f\x83\x58\x20" <> r <> pcborUint # cl <> pcborUint # m <> pconstant "\xff")
            _ -> perror
      )

-- | @encode_control_v1(control)@.
pencodeControl :: Term s (PTraverseControl :--> PByteString)
pencodeControl = phoistAcyclic $ plam $ \control ->
  pguard (pcontrolIsWellFormed # control) $
    pfieldsN 9 (pto control) $ \fs _ -> case fs of
      [_, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
        pconstant "\x89\x01"
          <> ( pconsByte
                 # (pasInt # stD)
                 # ( pcborUint # (pasInt # startD)
                       <> pcborUint # (pasInt # lenD)
                       <> pcborUint # (pasInt # offD)
                       <> encodeOptHash (pasByteStr # fRootD)
                       <> pconstr
                         intD
                         ( \it ifs ->
                             pif
                               (it #== 1)
                               (pconstant "\xd8\x7a\x80")
                               (pnonEmpty ifs $ \iD _ -> pconstant "\xd8\x79\x9f" <> (DI.pencodeControl # DI.pfromIntegerData iD) <> pconstant "\xff")
                         )
                       <> pconstr
                         bytesD
                         ( \bt bfs ->
                             pif
                               (bt #== 1)
                               (pconstant "\xd8\x7a\x80")
                               (pnonEmpty bfs $ \bD _ -> pconstant "\xd8\x79\x9f" <> (DB.pencodeControl # DB.pfromBytesData bD) <> pconstant "\xff")
                         )
                       <> pencodeOptSummaryChecked # resD
                   )
             )
      _ -> perror

-- 5. control_from_data_v1 ---------------------------------------------------------

poptFromData :: (Term s PData -> Term s PData) -> Term s PData -> Term s PData
poptFromData decodeInner d =
  pconstr d $ \t fs ->
    pcaseInt
      t
      [ pnonEmpty fs $ \v remFs -> pnoMore remFs (pconstrOf 0 [decodeInner v])
      , pnoMore fs (pconstant (PD.Constr 1 []))
      ]

psummaryFromData :: Term s (PData :--> PData)
psummaryFromData = phoistAcyclic $ plam $ \d ->
  pfieldsN 3 (pasList # d) $ \fs remFs ->
    pnoMore remFs $ case fs of
      [rD, clD, memD] -> pconstrOf 0 [rD, clD, memD]
      _ -> perror

-- | @control_from_data_v1(data)@.
pcontrolFromData :: Term s (PData :--> PTraverseControl)
pcontrolFromData = phoistAcyclic $ plam $ \d ->
  pfieldsN 9 (pasList # d) $ \fs remFs ->
    pnoMore remFs $ case fs of
      [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
        plet
          ( pcon . PTraverseControl $
              consAll
                [ vD
                , stD
                , startD
                , lenD
                , offD
                , fRootD
                , poptFromData (\v -> DI.ptoIntegerData (DI.pcontrolFromData # v)) intD
                , poptFromData (\v -> DB.ptoBytesData (DB.pcontrolFromData # v)) bytesD
                , poptFromData (\v -> psummaryFromData # v) resD
                ]
          )
          $ \control ->
            pguard (pcontrolIsWellFormed # control) control
      _ -> perror

-- 6. decode_control_v1 ------------------------------------------------------------

data POptHashRead (s :: S) = POptHashRead (Term s PInteger) (Term s PByteString)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct POptHashRead instance PlutusType POptHashRead

preadOptHash :: Term s (PByteString :--> PInteger :--> PInteger :--> POptHashRead)
preadOptHash = phoistAcyclic $ plam $ \bs len off ->
  pguard (off #< len) $
    pif
      (pbyteAt bs off #== 0x40)
      (pcon (POptHashRead (off + 1) (pconstant "")))
      ( pguard (off + 34 #<= len #&& psliceBS # off # 2 # bs #== pconstant "\x58\x20") $
          pcon (POptHashRead (off + 34) (psliceBS # (off + 2) # 32 # bs))
      )

-- | @decode_control_v1(control_cbor)@.
pdecodeControl :: Term s (PByteString :--> PTraverseControl)
pdecodeControl = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    pguard (16 #<= len #&& psliceBS # 0 # 2 # bs #== pconstant "\x89\x01") $
      plet (pbyteAt bs 2) $ \st ->
        pguard (st #<= pconstant stageTerminal) $
          pmatch (pheadAtMajor 0 bs 3) $ \case
            PCborHeadV1 afterStart srcStart ->
              pmatch (pheadAtMajor 0 bs afterStart) $ \case
                PCborHeadV1 afterLen srcLen ->
                  pmatch (pheadAtMajor 0 bs afterLen) $ \case
                    PCborHeadV1 afterOff off ->
                      pmatch (preadOptHash # bs # len # afterOff) $ \(POptHashRead tailOff fRoot) ->
                        let mkControl intD bytesD resD =
                              plet
                                (pcon . PTraverseControl $ consAll [pconstant (PD.I version), pI st, pI srcStart, pI srcLen, pI off, pB fRoot, intD, bytesD, resD])
                                $ \control -> pguard (pcontrolIsWellFormed # control) control
                            noneD = pconstant (PD.Constr 1 [])
                            decodeNoneAll =
                              pguard (tailOff + 9 #== len #&& psliceBS # tailOff # 9 # bs #== pconstant "\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80") $
                                mkControl noneD noneD noneD
                            decodeIntOnly =
                              pguard
                                ( tailOff + 10 #< len
                                    #&& psliceBS # tailOff # 3 # bs #== pconstant "\xd8\x79\x9f"
                                    #&& psliceBS # (len - 7) # 7 # bs #== pconstant "\xff\xd8\x7a\x80\xd8\x7a\x80"
                                )
                                $ plet (psliceBS # (tailOff + 3) # (len - tailOff - 10) # bs)
                                $ \inner ->
                                  mkControl (pconstrOf 0 [DI.ptoIntegerData (DI.pdecodeControl # inner)]) noneD noneD
                            decodeBytesOnly =
                              pguard
                                ( tailOff + 10 #< len
                                    #&& psliceBS # tailOff # 6 # bs #== pconstant "\xd8\x7a\x80\xd8\x79\x9f"
                                    #&& psliceBS # (len - 4) # 4 # bs #== pconstant "\xff\xd8\x7a\x80"
                                )
                                $ plet (psliceBS # (tailOff + 6) # (len - tailOff - 10) # bs)
                                $ \inner ->
                                  mkControl noneD (pconstrOf 0 [DB.ptoBytesData (DB.pdecodeControl # inner)]) noneD
                            decodeResultOnly =
                              pguard (tailOff + 46 #<= len #&& psliceBS # tailOff # 12 # bs #== pconstant "\xd8\x7a\x80\xd8\x7a\x80\xd8\x79\x9f\x83\x58\x20") $
                                plet (psliceBS # (tailOff + 12) # 32 # bs) $ \sRoot ->
                                  pmatch (pheadAtMajor 0 bs (tailOff + 44)) $ \case
                                    PCborHeadV1 afterCl cl ->
                                      pmatch (pheadAtMajor 0 bs afterCl) $ \case
                                        PCborHeadV1 afterMem mem ->
                                          pguard (afterMem + 1 #== len #&& pbyteAt bs afterMem #== 0xff) $
                                            mkControl noneD noneD (pconstrOf 0 [pconstrOf 0 [pB sRoot, pI cl, pI mem]])
                                        PNoCborHeadV1 -> perror
                                    PNoCborHeadV1 -> perror
                         in pcaseInt
                              st
                              [ decodeNoneAll -- 0: head
                              , decodeIntOnly -- 1: integer
                              , decodeBytesOnly -- 2: bytes
                              , decodeIntOnly -- 3: large_constructor
                              , decodeIntOnly -- 4: large_fields
                              , decodeNoneAll -- 5: close
                              , decodeNoneAll -- 6: fold
                              , decodeResultOnly -- 7: terminal
                              ]
                    PNoCborHeadV1 -> perror
                PNoCborHeadV1 -> perror
            PNoCborHeadV1 -> perror

-- 7–8. Source span selection ------------------------------------------------------

-- | @prevalidated_next_source_span(control)@.
pprevalidatedNextSourceSpan :: Term s (PTraverseControl :--> PMaybe PData)
pprevalidatedNextSourceSpan = phoistAcyclic $ plam $ \control ->
  pfieldsN 8 (pto control) $ \fs _ -> case fs of
    [_, stD, startD, lenD, offD, _, intD, bytesD] ->
      plet (pasInt # stD) $ \st ->
        pif
          (st #== pconstant stageHead #|| st #== pconstant stageClose)
          ( plet (pasInt # offD) $ \off ->
              pcon (PJust (pconstrOf 0 [pI (pasInt # startD + off), pI (pminInt # pconstant headBytes # (pasInt # lenD - off))]))
          )
          ( pif
              (st #== pconstant stageInteger #|| st #== pconstant stageLargeConstructor)
              ( pconstr intD $ \it ifs ->
                  pguard (it #== 0) $
                    pnonEmpty ifs $ \iD _ ->
                      DI.pprevalidatedNextSourceSpan # DI.pfromIntegerData iD # (pasInt # startD + pasInt # lenD)
              )
              ( pif
                  (st #== pconstant stageBytes)
                  ( pconstr bytesD $ \bt bfs ->
                      pguard (bt #== 0) $
                        pnonEmpty bfs $ \bD _ ->
                          DB.pprevalidatedNextSourceSpan # DB.pfromBytesData bD # (pasInt # startD + pasInt # lenD)
                  )
                  ( pif
                      (st #== pconstant stageLargeFields)
                      (pcon (PJust (pconstrOf 0 [pI (pasInt # startD + pasInt # offD), pconstant (PD.I 1)])))
                      (pcon PNothing)
                  )
              )
          )
    _ -> perror

-- | @next_source_span_v1(control)@.
pnextSourceSpan :: Term s (PTraverseControl :--> PMaybe PData)
pnextSourceSpan = phoistAcyclic $ plam $ \control ->
  pif (pcontrolIsWellFormed # control) (pprevalidatedNextSourceSpan # control) (pcon PNothing)

pexactSourceBytes :: Term s (PTraverseControl :--> PData :--> PMaybe PByteString)
pexactSourceBytes = phoistAcyclic $ plam $ \control srcOpt ->
  pconstr srcOpt $ \srcTag srcFields ->
    pif
      (srcTag #== 0)
      ( pnonEmpty srcFields $ \bsD _ ->
          pmatch (pnextSourceSpan # control) $ \case
            PNothing -> pcon PNothing
            PJust spanD ->
              plet (pasByteStr # bsD) $ \bs ->
                pif (plengthBS # bs #== pasInt # pat 1 (pconstrFields spanD)) (pcon (PJust bs)) (pcon PNothing)
      )
      (pcon PNothing)

-- Head & sequence helpers ---------------------------------------------------------

psequenceHeaderStage :: Term s PInteger -> Term s (PMaybe PInteger)
psequenceHeaderStage hdr =
  pif (hdr #== 128) (pcon (PJust (pconstant stageFold))) $
    pif (hdr #== 159) (pcon (PJust (pconstant stageHead))) (pcon PNothing)

pnextParentStage :: Term s (DF.PDataFrame :--> PInteger)
pnextParentStage = phoistAcyclic $ plam $ \frame ->
  pfieldsN 8 (pto frame) $ \fs _ -> case fs of
    [kindD, _, _, _, _, _, expD, cntD] ->
      pif
        (pasInt # kindD #== pconstant DF.mapFrame)
        (pif (pasInt # cntD #< pasInt # expD) (pconstant stageHead) (pconstant stageFold))
        (pconstant stageClose)
    _ -> perror

pattachSummaryTransition :: Term s (PByteString :--> PData :--> PData :--> PInteger :--> PInteger :--> PMaybe PData)
pattachSummaryTransition = phoistAcyclic $ plam $ \curRoot summary parentOpt off srcLen ->
  pif
    (psummaryWf # summary)
    ( pif
        (curRoot #== pconstant "")
        ( pif
            (isNoneOpt parentOpt #&& off #== srcLen)
            (pcon (PJust (pconstrOf 0 [pconstant (PD.I stageTerminal), pconstant (PD.B ""), pconstrOf 0 [summary]])))
            (pcon PNothing)
        )
        ( pconstr parentOpt $ \pt pfs ->
            pif
              (pt #== 0)
              ( pnonEmpty pfs $ \pfD _ ->
                  plet (DF.pfromFrameData pfD) $ \pf ->
                    pif
                      (DF.pframeIsWellFormed # pf #&& DF.phashFrameChecked # pf #== curRoot)
                      ( pmatch (DF.pappendChildChecked # pf # summary) $ \case
                          PNothing -> pcon PNothing
                          PJust nextParent ->
                            plet (pnextParentStage # nextParent) $ \nextSt ->
                              pif
                                (pif (nextSt #== pconstant stageHead #|| nextSt #== pconstant stageClose) (off #< srcLen) (pconstant True))
                                (pcon (PJust (pconstrOf 0 [pI nextSt, pB (DF.phashFrameChecked # nextParent), pconstant (PD.Constr 1 [])])))
                                (pcon PNothing)
                      )
                      (pcon PNothing)
              )
              (pcon PNothing)
        )
    )
    (pcon PNothing)

pattachSummary :: Term s (PTraverseControl :--> PData :--> PData :--> PInteger :--> PMaybe PTraverseControl)
pattachSummary = phoistAcyclic $ plam $ \control summary parentOpt off ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [vD, _, startD, lenD, _, fRootD] ->
      pmatch (pattachSummaryTransition # (pasByteStr # fRootD) # summary # parentOpt # off # (pasInt # lenD)) $ \case
        PNothing -> pcon PNothing
        PJust transD ->
          pfieldsN 3 (pconstrFields transD) $ \tfs _ -> case tfs of
            [nextStD, nextRootD, nextResD] ->
              pcheckedControl
                # ( pcon . PTraverseControl $
                      consAll
                        [ vD
                        , nextStD
                        , startD
                        , lenD
                        , pI off
                        , nextRootD
                        , pconstant (PD.Constr 1 [])
                        , pconstant (PD.Constr 1 [])
                        , nextResD
                        ]
                  )
            _ -> perror
    _ -> perror

-- 9–12. Head transitions ----------------------------------------------------------

pintegerItemLength :: Term s (PByteString :--> PMaybe PInteger)
pintegerItemLength = phoistAcyclic $ plam $ \bs ->
  pif
    (plengthBS # bs #== 0)
    (pcon PNothing)
    ( plet (pbyteAt bs 0) $ \first ->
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
    )

-- | @prevalidated_head_scalar(control, bytes)@.
pprevalidatedHeadScalar :: Term s (PTraverseControl :--> PByteString :--> PMaybe PTraverseControl)
pprevalidatedHeadScalar = phoistAcyclic $ plam $ \control bs ->
  plet (pbyteAt bs 0) $ \first ->
    pfieldsN 9 (pto control) $ \fs _ -> case fs of
      [vD, _, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
        plet (pasInt # offD) $ \off ->
          plet (pasInt # startD + off) $ \itemStart ->
            plet (pasInt # lenD) $ \srcLen ->
              let setBytes bCtrl =
                    pcheckedControl
                      # (pcon . PTraverseControl $ consAll [vD, pconstant (PD.I stageBytes), startD, lenD, offD, fRootD, intD, pconstrOf 0 [DB.ptoBytesData bCtrl], resD])
                  setInt iCtrl =
                    pcheckedControl
                      # (pcon . PTraverseControl $ consAll [vD, pconstant (PD.I stageInteger), startD, lenD, offD, fRootD, pconstrOf 0 [DI.ptoIntegerData iCtrl], bytesD, resD])
               in pif
                    (first #== 95)
                    (setBytes (DB.pinitialMeasureControl # itemStart))
                    ( pif
                        (64 #<= first #&& first #< 96)
                        ( pmatch (pheadAtMajor 2 bs 0) $ \case
                            PCborHeadV1 nextOff val ->
                              plet (nextOff + val) $ \itemLen ->
                                pif
                                  (val #<= pconstant cardanoChunk #&& off + itemLen #<= srcLen)
                                  (setBytes (DB.pinitialControl # itemStart # itemLen))
                                  (pcon PNothing)
                            PNoCborHeadV1 -> pcon PNothing
                        )
                        ( pif
                            (2 #<= plengthBS # bs #&& (first #== 194 #|| first #== 195) #&& pbyteAt bs 1 #== 95)
                            (setInt (DI.pinitialMeasureControl # itemStart # (first #== 195)))
                            ( pmatch (pintegerItemLength # bs) $ \case
                                PNothing -> pcon PNothing
                                PJust itemLen ->
                                  pif
                                    (off + itemLen #<= srcLen)
                                    (setInt (DI.pinitialControl # itemStart # itemLen))
                                    (pcon PNothing)
                            )
                        )
                    )
      _ -> perror

popenedFrameControl :: Term s (PTraverseControl :--> DF.PDataFrame :--> PInteger :--> PInteger :--> PMaybe PTraverseControl)
popenedFrameControl = phoistAcyclic $ plam $ \control frame headLen nextSt ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, _, startD, lenD, offD, _, intD, bytesD, resD] ->
      pcheckedControl
        # ( pcon . PTraverseControl $
              consAll [vD, pI nextSt, startD, lenD, pI (pasInt # offD + headLen), pB (DF.phashFrameChecked # frame), intD, bytesD, resD]
          )
    _ -> perror

-- | @prevalidated_head_sequence(control, bytes)@.
pprevalidatedHeadSequence :: Term s (PTraverseControl :--> PByteString :--> PMaybe PTraverseControl)
pprevalidatedHeadSequence = phoistAcyclic $ plam $ \control bs ->
  plet (plengthBS # bs) $ \bLen ->
    plet (pasByteStr # pat 5 (pto control)) $ \fRoot ->
      let openSmall ctor prefLen =
            pif
              (prefLen #< bLen)
              ( pmatch (psequenceHeaderStage (pbyteAt bs prefLen)) $ \case
                  PNothing -> pcon PNothing
                  PJust st -> popenedFrameControl # control # (DF.pinitialSmallConstrFrame # ctor # fRoot) # (prefLen + 1) # st
              )
              (pcon PNothing)
          openList =
            pmatch (psequenceHeaderStage (pbyteAt bs 0)) $ \case
              PNothing -> pcon PNothing
              PJust st -> popenedFrameControl # control # (DF.pinitialListFrame # fRoot) # 1 # st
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

-- | @prevalidated_head_map(control, bytes)@.
pprevalidatedHeadMap :: Term s (PTraverseControl :--> PByteString :--> PMaybe PTraverseControl)
pprevalidatedHeadMap = phoistAcyclic $ plam $ \control bs ->
  pmatch (pheadAtMajor 5 bs 0) $ \case
    PCborHeadV1 nextOff val ->
      pif
        (val #<= pconstant halfUint32Max)
        ( plet (DF.pinitialMapFrame # (pasByteStr # pat 5 (pto control)) # (val + val)) $ \frame ->
            popenedFrameControl # control # frame # nextOff # pif (val #== 0) (pconstant stageFold) (pconstant stageHead)
        )
        (pcon PNothing)
    PNoCborHeadV1 -> pcon PNothing

-- | @prevalidated_head_large_constructor(control, bytes)@.
pprevalidatedHeadLargeConstructor :: Term s (PTraverseControl :--> PByteString :--> PMaybe PTraverseControl)
pprevalidatedHeadLargeConstructor = phoistAcyclic $ plam $ \control bs ->
  pif
    (3 #<= plengthBS # bs #&& psliceBS # 0 # 3 # bs #== pconstant "\xd8\x66\x82")
    ( pmatch (pheadAtMajor 0 bs 3) $ \case
        PCborHeadV1 nextOff val ->
          pfieldsN 9 (pto control) $ \fs _ -> case fs of
            [vD, _, startD, lenD, offD, fRootD, _, bytesD, resD] ->
              plet (pasInt # offD + 3) $ \off' ->
                plet (nextOff - 3) $ \ctorLen ->
                  pif
                    (128 #<= val #&& off' + ctorLen #< pasInt # lenD)
                    ( pcheckedControl
                        # ( pcon . PTraverseControl $
                              consAll
                                [ vD
                                , pconstant (PD.I stageLargeConstructor)
                                , startD
                                , lenD
                                , pI off'
                                , fRootD
                                , pconstrOf 0 [DI.ptoIntegerData (DI.pinitialControl # (pasInt # startD + off') # ctorLen)]
                                , bytesD
                                , resD
                                ]
                          )
                    )
                    (pcon PNothing)
            _ -> perror
        PNoCborHeadV1 -> pcon PNothing
    )
    (pcon PNothing)

-- 13–16. Scalar attach & advance --------------------------------------------------

-- | @prevalidated_attach_integer(control, parent)@.
pprevalidatedAttachInteger :: Term s (PTraverseControl :--> PData :--> PMaybe PTraverseControl)
pprevalidatedAttachInteger = phoistAcyclic $ plam $ \control parentOpt ->
  pconstr (pat 6 (pto control)) $ \it ifs ->
    pguard (it #== 0) $
      pnonEmpty ifs $ \iD _ ->
        plet (DI.pfromIntegerData iD) $ \ic ->
          pmatch (DI.pfinalize # ic) $ \case
            PNothing -> pcon PNothing
            PJust summary ->
              pattachSummary # control # summary # parentOpt # (pasInt # pat 4 (pto control) + pasInt # pat 3 (pto ic))

-- | @prevalidated_attach_bytes(control, parent)@.
pprevalidatedAttachBytes :: Term s (PTraverseControl :--> PData :--> PMaybe PTraverseControl)
pprevalidatedAttachBytes = phoistAcyclic $ plam $ \control parentOpt ->
  pconstr (pat 7 (pto control)) $ \bt bfs ->
    pguard (bt #== 0) $
      pnonEmpty bfs $ \bD _ ->
        plet (DB.pfromBytesData bD) $ \bc ->
          pmatch (DB.pfinalize # bc) $ \case
            PNothing -> pcon PNothing
            PJust summary ->
              pattachSummary # control # summary # parentOpt # (pasInt # pat 4 (pto control) + pasInt # pat 3 (pto bc))

-- | @prevalidated_advance_integer(control, source_bytes)@.
pprevalidatedAdvanceInteger :: Term s (PTraverseControl :--> PData :--> PMaybe PTraverseControl)
pprevalidatedAdvanceInteger = phoistAcyclic $ plam $ \control srcOpt ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
      pconstr intD $ \it ifs ->
        pguard (it #== 0) $
          pnonEmpty ifs $ \iD _ ->
            pmatch (DI.pstep # DI.pfromIntegerData iD # (pasInt # startD + pasInt # lenD) # srcOpt) $ \case
              PNothing -> pcon PNothing
              PJust nextIc ->
                pcon . PJust . pcon . PTraverseControl $
                  consAll [vD, stD, startD, lenD, offD, fRootD, pconstrOf 0 [DI.ptoIntegerData nextIc], bytesD, resD]
    _ -> perror

-- | @prevalidated_advance_bytes(control, source_bytes)@.
pprevalidatedAdvanceBytes :: Term s (PTraverseControl :--> PData :--> PMaybe PTraverseControl)
pprevalidatedAdvanceBytes = phoistAcyclic $ plam $ \control srcOpt ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
      pconstr bytesD $ \bt bfs ->
        pguard (bt #== 0) $
          pnonEmpty bfs $ \bD _ ->
            pmatch (DB.pstep # DB.pfromBytesData bD # (pasInt # startD + pasInt # lenD) # srcOpt) $ \case
              PNothing -> pcon PNothing
              PJust nextBc ->
                pcon . PJust . pcon . PTraverseControl $
                  consAll [vD, stD, startD, lenD, offD, fRootD, intD, pconstrOf 0 [DB.ptoBytesData nextBc], resD]
    _ -> perror

-- 17–19. Large constructor, large fields & close ----------------------------------

-- | @prevalidated_advance_large_constructor(control, source_bytes, action)@.
pprevalidatedAdvanceLargeConstructor :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pprevalidatedAdvanceLargeConstructor = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
      pconstr intD $ \it ifs ->
        pguard (it #== 0) $
          pnonEmpty ifs $ \iD _ ->
            plet (DI.pfromIntegerData iD) $ \ic ->
              pconstr actionD $ \actTag _ ->
                pif
                  (actTag #/= 0)
                  (pcon PNothing)
                  ( plet (pasInt # pat 1 (pto ic)) $ \iSt ->
                      pif
                        (iSt #== pconstant DI.stageTerminal)
                        ( pif
                            (isNoneOpt srcOpt)
                            ( pcheckedControl
                                # ( pcon . PTraverseControl $
                                      consAll [vD, pconstant (PD.I stageLargeFields), startD, lenD, pI (pasInt # offD + pasInt # pat 3 (pto ic)), fRootD, intD, bytesD, resD]
                                  )
                            )
                            (pcon PNothing)
                        )
                        ( plet
                            ( pif
                                (iSt #== pconstant DI.stageSyntax)
                                ( pconstr srcOpt $ \sTag sFs ->
                                    sTag #== 0
                                      #&& pnonEmpty sFs
                                        ( \bsD _ ->
                                            pmatch (DI.pparseLargeConstructorSyntax # (pasByteStr # bsD) # (pasInt # pat 3 (pto ic))) $ \case
                                              PNothing -> pconstant False
                                              PJust _ -> pconstant True
                                        )
                                )
                                (pconstant True)
                            )
                            $ \syntaxOk ->
                              pif
                                syntaxOk
                                ( pmatch (DI.pstep # ic # (pasInt # startD + pasInt # lenD) # srcOpt) $ \case
                                    PNothing -> pcon PNothing
                                    PJust nextIc ->
                                      pcheckedControl
                                        # (pcon . PTraverseControl $ consAll [vD, stD, startD, lenD, offD, fRootD, pconstrOf 0 [DI.ptoIntegerData nextIc], bytesD, resD])
                                )
                                (pcon PNothing)
                        )
                  )
    _ -> perror

-- | @prevalidated_advance_large_fields(control, source_bytes, action)@.
pprevalidatedAdvanceLargeFields :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pprevalidatedAdvanceLargeFields = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pconstr actionD $ \actTag _ ->
    pif
      (actTag #/= 0)
      (pcon PNothing)
      ( pfieldsN 9 (pto control) $ \fs _ -> case fs of
          [vD, _, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
            pconstr intD $ \it ifs ->
              pguard (it #== 0) $
                pnonEmpty ifs $ \iD _ ->
                  plet (DI.pfromIntegerData iD) $ \ic ->
                    pconstr (pat 5 (pto ic)) $ \bt bfs ->
                      pguard (bt #== 0) $
                        pnonEmpty bfs $ \bD _ ->
                          pmatch (pexactSourceBytes # control # srcOpt) $ \case
                            PNothing -> pcon PNothing
                            PJust bs ->
                              pmatch (SB.pfinalize # SB.pfromSourceBlobData bD) $ \case
                                PNothing -> pcon PNothing
                                PJust ctorRoot ->
                                  pmatch (psequenceHeaderStage (pbyteAt bs 0)) $ \case
                                    PNothing -> pcon PNothing
                                    PJust nextSt ->
                                      plet (DF.pinitialLargeConstrFrame # ctorRoot # (pasInt # pat 3 (pto ic)) # (pasInt # pat 4 (pto ic)) # (pasByteStr # fRootD)) $ \frame ->
                                        pcheckedControl
                                          # ( pcon . PTraverseControl $
                                                consAll
                                                  [ vD
                                                  , pI nextSt
                                                  , startD
                                                  , lenD
                                                  , pI (pasInt # offD + 1)
                                                  , pB (DF.phashFrameChecked # frame)
                                                  , pconstant (PD.Constr 1 [])
                                                  , bytesD
                                                  , resD
                                                  ]
                                            )
          _ -> perror
      )

-- | @prevalidated_close(control, source_bytes, action)@.
pprevalidatedClose :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pprevalidatedClose = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pconstr actionD $ \actTag _ ->
    pif
      (actTag #/= 0)
      (pcon PNothing)
      ( pmatch (pexactSourceBytes # control # srcOpt) $ \case
          PNothing -> pcon PNothing
          PJust bs ->
            pif
              (pbyteAt bs 0 #== 255)
              ( pfieldsN 9 (pto control) $ \fs _ -> case fs of
                  [vD, _, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
                    pcheckedControl
                      # (pcon . PTraverseControl $ consAll [vD, pconstant (PD.I stageFold), startD, lenD, pI (pasInt # offD + 1), fRootD, intD, bytesD, resD])
                  _ -> perror
              )
              (pcon PNothing)
      )

-- 20–22. Fold & finalize-frame helpers --------------------------------------------

-- | @prevalidated_finalize_frame_transition_v1(current_frame_root, current_offset, source_length, frame, parent)@.
pprevalidatedFinalizeFrameTransition :: Term s (PByteString :--> PInteger :--> PInteger :--> DF.PDataFrame :--> PData :--> PMaybe PData)
pprevalidatedFinalizeFrameTransition = phoistAcyclic $ plam $ \curRoot curOff srcLen frame parentOpt ->
  pif
    (DF.pframeIsWellFormed # frame #&& DF.phashFrameChecked # frame #== curRoot)
    ( pmatch (DF.pfinalizedSummaryChecked # frame) $ \case
        PNothing -> pcon PNothing
        PJust summary ->
          pattachSummaryTransition # (pasByteStr # pat 5 (pto frame)) # summary # parentOpt # curOff # srcLen
    )
    (pcon PNothing)

-- | @prevalidated_fold_map_next_frame_root_v1(current_frame_root, frame, pair_index, key, value, key_siblings, value_siblings)@.
pprevalidatedFoldMapNextFrameRoot :: Term s (PByteString :--> DF.PDataFrame :--> PInteger :--> PData :--> PData :--> PBuiltinList PData :--> PBuiltinList PData :--> PMaybe PByteString)
pprevalidatedFoldMapNextFrameRoot = phoistAcyclic $ plam $ \curRoot frame pairIdx key val kSibs vSibs ->
  pif
    (DF.pframeIsWellFormed # frame #&& DF.phashFrameChecked # frame #== curRoot)
    ( pmatch (DF.pfoldMapPairChecked # frame # pairIdx # key # val # kSibs # vSibs) $ \case
        PNothing -> pcon PNothing
        PJust nextFrame -> pcon (PJust (DF.phashFrameChecked # nextFrame))
    )
    (pcon PNothing)

-- | @prevalidated_fold_list_next_frame_root(current_frame_root, frame, child_index, child, siblings)@.
pprevalidatedFoldListNextFrameRoot :: Term s (PByteString :--> DF.PDataFrame :--> PInteger :--> PData :--> PBuiltinList PData :--> PMaybe PByteString)
pprevalidatedFoldListNextFrameRoot = phoistAcyclic $ plam $ \curRoot frame childIdx child sibs ->
  pif
    (DF.pframeIsWellFormed # frame #&& DF.phashFrameChecked # frame #== curRoot)
    ( pmatch (DF.pfoldListChildChecked # frame # childIdx # child # sibs) $ \case
        PNothing -> pcon PNothing
        PJust nextFrame -> pcon (PJust (DF.phashFrameChecked # nextFrame))
    )
    (pcon PNothing)

-- 23. step_v1 ---------------------------------------------------------------------

pstepHeadChecked :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pstepHeadChecked = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pconstr srcOpt $ \srcTag srcFields ->
    pif
      (srcTag #== 0)
      ( pnonEmpty srcFields $ \bsD _ ->
          pfieldsN 5 (pto control) $ \fs _ -> case fs of
            [_, _, _, lenD, offD] ->
              plet (pasByteStr # bsD) $ \bs ->
                pif
                  (plengthBS # bs #== pminInt # pconstant headBytes # (pasInt # lenD - pasInt # offD))
                  ( pconstr actionD $ \actTag _ ->
                      pif
                        (actTag #== 1)
                        (pprevalidatedHeadScalar # control # bs)
                        ( pif
                            (actTag #== 2)
                            (pprevalidatedHeadSequence # control # bs)
                            ( pif
                                (actTag #== 3)
                                (pprevalidatedHeadMap # control # bs)
                                (pif (actTag #== 4) (pprevalidatedHeadLargeConstructor # control # bs) (pcon PNothing))
                            )
                        )
                  )
                  (pcon PNothing)
            _ -> perror
      )
      (pcon PNothing)

pstepIntegerChecked :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pstepIntegerChecked = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
      pnonEmpty (pconstrFields intD) $ \iD _ ->
        plet (DI.pfromIntegerData iD) $ \ic ->
          pconstr actionD $ \actTag actFs ->
            pif
              (pasInt # pat 1 (pto ic) #== pconstant DI.stageTerminal)
              ( pif
                  (isNoneOpt srcOpt #&& actTag #== 5)
                  (pnonEmpty actFs $ \parentOpt _ -> pprevalidatedAttachInteger # control # parentOpt)
                  (pcon PNothing)
              )
              ( pif
                  (actTag #== 0)
                  ( pmatch (DI.pprevalidatedStep # ic # (pasInt # startD + pasInt # lenD) # srcOpt) $ \case
                      PNothing -> pcon PNothing
                      PJust nextIc ->
                        pif
                          (pasInt # offD + pasInt # pat 3 (pto nextIc) #<= pasInt # lenD)
                          (pcon . PJust . pcon . PTraverseControl $ consAll [vD, stD, startD, lenD, offD, fRootD, pconstrOf 0 [DI.ptoIntegerData nextIc], bytesD, resD])
                          (pcon PNothing)
                  )
                  (pcon PNothing)
              )
    _ -> perror

pstepBytesChecked :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pstepBytesChecked = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
      pnonEmpty (pconstrFields bytesD) $ \bD _ ->
        plet (DB.pfromBytesData bD) $ \bc ->
          pconstr actionD $ \actTag actFs ->
            pif
              (pasInt # pat 1 (pto bc) #== pconstant DB.stageTerminal)
              ( pif
                  (isNoneOpt srcOpt #&& actTag #== 5)
                  (pnonEmpty actFs $ \parentOpt _ -> pprevalidatedAttachBytes # control # parentOpt)
                  (pcon PNothing)
              )
              ( pif
                  (actTag #== 0)
                  ( pmatch (DB.pprevalidatedStep # bc # (pasInt # startD + pasInt # lenD) # srcOpt) $ \case
                      PNothing -> pcon PNothing
                      PJust nextBc ->
                        pif
                          (pasInt # offD + pasInt # pat 3 (pto nextBc) #<= pasInt # lenD)
                          (pcon . PJust . pcon . PTraverseControl $ consAll [vD, stD, startD, lenD, offD, fRootD, intD, pconstrOf 0 [DB.ptoBytesData nextBc], resD])
                          (pcon PNothing)
                  )
                  (pcon PNothing)
              )
    _ -> perror

pstepLargeCtorChecked :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pstepLargeCtorChecked = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pconstr actionD $ \actTag _ ->
    pif
      (actTag #/= 0)
      (pcon PNothing)
      ( pfieldsN 9 (pto control) $ \fs _ -> case fs of
          [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
            pnonEmpty (pconstrFields intD) $ \iD _ ->
              plet (DI.pfromIntegerData iD) $ \ic ->
                plet (pasInt # pat 1 (pto ic)) $ \iSt ->
                  pif
                    (iSt #== pconstant DI.stageTerminal)
                    ( pif
                        (isNoneOpt srcOpt)
                        (pcon . PJust . pcon . PTraverseControl $ consAll [vD, pconstant (PD.I stageLargeFields), startD, lenD, pI (pasInt # offD + pasInt # pat 3 (pto ic)), fRootD, intD, bytesD, resD])
                        (pcon PNothing)
                    )
                    ( plet
                        ( pif
                            (iSt #== pconstant DI.stageSyntax)
                            ( pconstr srcOpt $ \sTag sFs ->
                                sTag #== 0
                                  #&& pnonEmpty sFs
                                    ( \bsD _ ->
                                        pmatch (DI.pparseLargeConstructorSyntax # (pasByteStr # bsD) # (pasInt # pat 3 (pto ic))) $ \case
                                          PNothing -> pconstant False
                                          PJust _ -> pconstant True
                                    )
                            )
                            (pconstant True)
                        )
                        $ \syntaxOk ->
                          pif
                            syntaxOk
                            ( pmatch (DI.pprevalidatedStep # ic # (pasInt # startD + pasInt # lenD) # srcOpt) $ \case
                                PNothing -> pcon PNothing
                                PJust nextIc ->
                                  pif
                                    (pasInt # offD + pasInt # pat 3 (pto nextIc) #< pasInt # lenD)
                                    (pcon . PJust . pcon . PTraverseControl $ consAll [vD, stD, startD, lenD, offD, fRootD, pconstrOf 0 [DI.ptoIntegerData nextIc], bytesD, resD])
                                    (pcon PNothing)
                            )
                            (pcon PNothing)
                    )
          _ -> perror
      )

pstepLargeFieldsChecked :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pstepLargeFieldsChecked = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pconstr actionD $ \actTag _ ->
    pif
      (actTag #/= 0)
      (pcon PNothing)
      ( pconstr srcOpt $ \srcTag srcFs ->
          pif
            (srcTag #== 0)
            ( pnonEmpty srcFs $ \bsD _ ->
                plet (pasByteStr # bsD) $ \bs ->
                  pif
                    (plengthBS # bs #== 1)
                    ( pfieldsN 9 (pto control) $ \fs _ -> case fs of
                        [vD, _, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
                          pnonEmpty (pconstrFields intD) $ \iD _ ->
                            plet (DI.pfromIntegerData iD) $ \ic ->
                              pnonEmpty (pconstrFields (pat 5 (pto ic))) $ \bD _ ->
                                pmatch (BF.pfinalizeChecked # pat 4 (pto (SB.pfromSourceBlobData bD))) $ \case
                                  PNothing -> pcon PNothing
                                  PJust ctorRoot ->
                                    pmatch (psequenceHeaderStage (pbyteAt bs 0)) $ \case
                                      PNothing -> pcon PNothing
                                      PJust nextSt ->
                                        plet (pasInt # offD + 1) $ \nextOff ->
                                          pif
                                            (pif (nextSt #== pconstant stageHead) (nextOff #< pasInt # lenD) (pconstant True))
                                            ( plet (DF.pinitialLargeConstrFrame # ctorRoot # (pasInt # pat 3 (pto ic)) # (pasInt # pat 4 (pto ic)) # (pasByteStr # fRootD)) $ \frame ->
                                                pcon . PJust . pcon . PTraverseControl $
                                                  consAll [vD, pI nextSt, startD, lenD, pI nextOff, pB (DF.phashFrameChecked # frame), pconstant (PD.Constr 1 []), bytesD, resD]
                                            )
                                            (pcon PNothing)
                        _ -> perror
                    )
                    (pcon PNothing)
            )
            (pcon PNothing)
      )

pstepFoldChecked :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pstepFoldChecked = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pif
    (isNoneOpt srcOpt)
    ( pfieldsN 9 (pto control) $ \fs _ -> case fs of
        [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
          plet (pasByteStr # fRootD) $ \curRoot ->
            pconstr actionD $ \actTag actFs ->
              pif
                (actTag #== 6)
                ( pfieldsN 4 actFs $ \afs _ -> case afs of
                    [frD, idxD, chD, sibsD] ->
                      pmatch (pprevalidatedFoldListNextFrameRoot # curRoot # DF.pfromFrameData frD # (pasInt # idxD) # chD # (pasList # sibsD)) $ \case
                        PNothing -> pcon PNothing
                        PJust nextRoot ->
                          pcon . PJust . pcon . PTraverseControl $ consAll [vD, stD, startD, lenD, offD, pB nextRoot, intD, bytesD, resD]
                    _ -> perror
                )
                ( pif
                    (actTag #== 7)
                    ( pfieldsN 6 actFs $ \afs _ -> case afs of
                        [frD, pIdxD, kD, vAD, kSibsD, vSibsD] ->
                          pmatch (pprevalidatedFoldMapNextFrameRoot # curRoot # DF.pfromFrameData frD # (pasInt # pIdxD) # kD # vAD # (pasList # kSibsD) # (pasList # vSibsD)) $ \case
                            PNothing -> pcon PNothing
                            PJust nextRoot ->
                              pcon . PJust . pcon . PTraverseControl $ consAll [vD, stD, startD, lenD, offD, pB nextRoot, intD, bytesD, resD]
                        _ -> perror
                    )
                    ( pif
                        (actTag #== 8)
                        ( pfieldsN 2 actFs $ \afs _ -> case afs of
                            [frD, parOptD] ->
                              pmatch (pprevalidatedFinalizeFrameTransition # curRoot # (pasInt # offD) # (pasInt # lenD) # DF.pfromFrameData frD # parOptD) $ \case
                                PNothing -> pcon PNothing
                                PJust transD ->
                                  pfieldsN 3 (pconstrFields transD) $ \tfs _ -> case tfs of
                                    [nextStD, nextRootD, nextResD] ->
                                      pcon . PJust . pcon . PTraverseControl $
                                        consAll [vD, nextStD, startD, lenD, offD, nextRootD, pconstant (PD.Constr 1 []), pconstant (PD.Constr 1 []), nextResD]
                                    _ -> perror
                            _ -> perror
                        )
                        (pcon PNothing)
                    )
                )
        _ -> perror
    )
    (pcon PNothing)

-- | @step_v1(control, source_bytes, action)@.
pstep :: Term s (PTraverseControl :--> PData :--> PData :--> PMaybe PTraverseControl)
pstep = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pif
    (pcontrolIsWellFormed # control)
    ( pcaseInt
        (pasInt # pat 1 (pto control))
        [ pstepHeadChecked # control # srcOpt # actionD -- 0: head
        , pstepIntegerChecked # control # srcOpt # actionD -- 1: integer
        , pstepBytesChecked # control # srcOpt # actionD -- 2: bytes
        , pstepLargeCtorChecked # control # srcOpt # actionD -- 3: large_constructor
        , pstepLargeFieldsChecked # control # srcOpt # actionD -- 4: large_fields
        , pconstr actionD $ \actTag _ ->
            pif
              (actTag #== 0)
              ( pconstr srcOpt $ \srcTag srcFs ->
                  pif
                    (srcTag #== 0)
                    ( pnonEmpty srcFs $ \bsD _ ->
                        pfieldsN 9 (pto control) $ \fs _ -> case fs of
                          [vD, _, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
                            plet (pasByteStr # bsD) $ \bs ->
                              pif
                                (plengthBS # bs #== pminInt # pconstant headBytes # (pasInt # lenD - pasInt # offD) #&& pbyteAt bs 0 #== 255)
                                (pcon . PJust . pcon . PTraverseControl $ consAll [vD, pconstant (PD.I stageFold), startD, lenD, pI (pasInt # offD + 1), fRootD, intD, bytesD, resD])
                                (pcon PNothing)
                          _ -> perror
                    )
                    (pcon PNothing)
              )
              (pstepHeadChecked # control # srcOpt # actionD) -- 5: close
        , pstepFoldChecked # control # srcOpt # actionD -- 6: fold
        , pcon PNothing -- 7: terminal
        ]
    )
    (pcon PNothing)

-- 24–27. Unreadable predicates ----------------------------------------------------

pwindowIsExact :: Term s (PTraverseControl :--> PData :--> PBool)
pwindowIsExact = phoistAcyclic $ plam $ \control srcOpt ->
  pmatch (pprevalidatedNextSourceSpan # control) $ \case
    PNothing -> isNoneOpt srcOpt
    PJust spanD ->
      pconstr srcOpt $ \srcTag srcFs ->
        srcTag #== 0
          #&& pnonEmpty srcFs (\bsD _ -> plengthBS # (pasByteStr # bsD) #== pasInt # pat 1 (pconstrFields spanD))

preadIsChecked :: Term s (PTraverseControl :--> PData :--> PBool)
preadIsChecked = phoistAcyclic $ plam $ \control srcOpt ->
  pcontrolIsWellFormed # control #&& pwindowIsExact # control # srcOpt

isScalarReadStage :: Term s PInteger -> Term s PBool
isScalarReadStage st =
  st #== pconstant stageInteger #|| st #== pconstant stageBytes #|| st #== pconstant stageLargeConstructor

pintegerGrammarRefuses :: Term s (PTraverseControl :--> DI.PIntegerControl :--> PData :--> PBool)
pintegerGrammarRefuses = phoistAcyclic $ plam $ \control ic srcOpt ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, offD, fRootD, _, bytesD, resD] ->
      pmatch (DI.pprevalidatedGrammarStep # ic # (pasInt # startD + pasInt # lenD) # srcOpt) $ \case
        PNothing -> pconstant True
        PJust nextIc ->
          pinvert
            ( pcontrolIsWellFormed
                # (pcon . PTraverseControl $ consAll [vD, stD, startD, lenD, offD, fRootD, pconstrOf 0 [DI.ptoIntegerData nextIc], bytesD, resD])
            )
    _ -> perror

pscalarReadRefuses :: Term s (PTraverseControl :--> PData :--> PBool)
pscalarReadRefuses = phoistAcyclic $ plam $ \control srcOpt ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, offD, fRootD, intD, bytesD, resD] ->
      plet (pasInt # stD) $ \st ->
        pif
          (st #== pconstant stageInteger)
          ( pnonEmpty (pconstrFields intD) $ \iD _ ->
              plet (DI.pfromIntegerData iD) $ \ic ->
                plet (pasInt # pat 1 (pto ic)) $ \iSt ->
                  (iSt #== pconstant DI.stageSyntax #|| iSt #== pconstant DI.stageMeasure)
                    #&& pintegerGrammarRefuses # control # ic # srcOpt
          )
          ( pif
              (st #== pconstant stageBytes)
              ( pnonEmpty (pconstrFields bytesD) $ \bD _ ->
                  plet (DB.pfromBytesData bD) $ \bc ->
                    plet (pasInt # pat 1 (pto bc)) $ \bSt ->
                      (bSt #== pconstant DB.stageSyntax #|| bSt #== pconstant DB.stageMeasure)
                        #&& pmatch
                          (DB.pprevalidatedGrammarStep # bc # (pasInt # startD + pasInt # lenD) # srcOpt)
                          ( \case
                              PNothing -> pconstant True
                              PJust nextBc ->
                                pinvert
                                  ( pcontrolIsWellFormed
                                      # (pcon . PTraverseControl $ consAll [vD, stD, startD, lenD, offD, fRootD, intD, pconstrOf 0 [DB.ptoBytesData nextBc], resD])
                                  )
                          )
              )
              ( pif
                  (st #== pconstant stageLargeConstructor)
                  ( pnonEmpty (pconstrFields intD) $ \iD _ ->
                      plet (DI.pfromIntegerData iD) $ \ic ->
                        pasInt # pat 1 (pto ic) #== pconstant DI.stageSyntax
                          #&& pconstr
                            srcOpt
                            ( \sTag sFs ->
                                sTag #== 0
                                  #&& pnonEmpty sFs
                                    ( \bsD _ ->
                                        pmatch (DI.pparseLargeConstructorSyntax # (pasByteStr # bsD) # (pasInt # pat 3 (pto ic))) $ \case
                                          PNothing -> pconstant True
                                          PJust _ -> pintegerGrammarRefuses # control # ic # srcOpt
                                    )
                            )
                  )
                  (pconstant False)
              )
          )
    _ -> perror

panyHeadAdvances :: Term s (PInteger :--> PInteger :--> PByteString :--> PBool)
panyHeadAdvances = phoistAcyclic $ plam $ \off srcLen bs ->
  plet (plengthBS # bs) $ \bLen ->
    plet (pbyteAt bs 0) $ \first ->
      let seqFits prefLen =
            prefLen #< bLen
              #&& plet (pbyteAt bs prefLen) (\h -> h #== 128 #|| (h #== 159 #&& off + prefLen + 1 #< srcLen))
          scalarOk =
            first #== 95
              #|| ( 64 #<= first
                      #&& first #< 96
                      #&& pmatch
                        (pheadAtMajor 2 bs 0)
                        ( \case
                            PCborHeadV1 nextOff val -> val #<= pconstant cardanoChunk #&& off + nextOff + val #<= srcLen
                            PNoCborHeadV1 -> pconstant False
                        )
                  )
              #|| (2 #<= bLen #&& (first #== 194 #|| first #== 195) #&& pbyteAt bs 1 #== 95)
              #|| pmatch
                (pintegerItemLength # bs)
                ( \case
                    PNothing -> pconstant False
                    PJust itemLen -> off + itemLen #<= srcLen
                )
          seqOk =
            pif
              (2 #<= bLen #&& first #== 216 #&& plet (pbyteAt bs 1) (\b1 -> 121 #<= b1 #&& b1 #<= 127))
              (seqFits 2)
              ( pif
                  (3 #<= bLen #&& first #== 217 #&& plet (pbyteAt bs 1 * 256 + pbyteAt bs 2) (\tag -> 1280 #<= tag #&& tag #<= 1400))
                  (seqFits 3)
                  (first #== 128 #|| (first #== 159 #&& off + 1 #< srcLen))
              )
          mapOk =
            pmatch (pheadAtMajor 5 bs 0) $ \case
              PCborHeadV1 nextOff val ->
                val #<= pconstant halfUint32Max
                  #&& pif (val #== 0) (pconstant True) (off + nextOff #< srcLen)
              PNoCborHeadV1 -> pconstant False
          largeCtorOk =
            3 #<= bLen
              #&& psliceBS # 0 # 3 # bs #== pconstant "\xd8\x66\x82"
              #&& pmatch
                (pheadAtMajor 0 bs 3)
                ( \case
                    PCborHeadV1 nextOff val -> 128 #<= val #&& off + nextOff #< srcLen
                    PNoCborHeadV1 -> pconstant False
                )
       in scalarOk #|| seqOk #|| mapOk #|| largeCtorOk

pframeReadRefuses :: Term s (PTraverseControl :--> PData :--> PBool)
pframeReadRefuses = phoistAcyclic $ plam $ \control srcOpt ->
  pfieldsN 5 (pto control) $ \fs _ -> case fs of
    [_, stD, _, lenD, offD] ->
      plet (pasInt # stD) $ \st ->
        pconstr srcOpt $ \sTag sFs ->
          sTag #== 0
            #&& pnonEmpty sFs
              ( \bsD _ ->
                  plet (pasByteStr # bsD) $ \bs ->
                    plet (pasInt # offD) $ \off ->
                      plet (pasInt # lenD) $ \srcLen ->
                        pif
                          (st #== pconstant stageLargeFields)
                          (plet (pbyteAt bs 0) $ \b0 -> pinvert (b0 #== 128 #|| (b0 #== 159 #&& off + 1 #< srcLen)))
                          ( pif
                              (st #== pconstant stageHead)
                              (pinvert (panyHeadAdvances # off # srcLen # bs))
                              ( pif
                                  (st #== pconstant stageClose)
                                  (pbyteAt bs 0 #/= 255 #&& pinvert (panyHeadAdvances # off # srcLen # bs))
                                  (pconstant False)
                              )
                          )
              )
    _ -> perror

-- | @unreadable_read_v1(control, source_bytes)@.
punreadableRead :: Term s (PTraverseControl :--> PData :--> PBool)
punreadableRead = phoistAcyclic $ plam $ \control srcOpt ->
  preadIsChecked # control # srcOpt
    #&& pif
      (isScalarReadStage (pasInt # pat 1 (pto control)))
      (pscalarReadRefuses # control # srcOpt)
      (pframeReadRefuses # control # srcOpt)

-- | @unreadable_scalar_read_v1(control, source_bytes)@.
punreadableScalarRead :: Term s (PTraverseControl :--> PData :--> PBool)
punreadableScalarRead = phoistAcyclic $ plam $ \control srcOpt ->
  isScalarReadStage (pasInt # pat 1 (pto control))
    #&& preadIsChecked # control # srcOpt
    #&& pscalarReadRefuses # control # srcOpt

-- | @unreadable_frame_read_v1(control, source_bytes)@.
punreadableFrameRead :: Term s (PTraverseControl :--> PData :--> PBool)
punreadableFrameRead = phoistAcyclic $ plam $ \control srcOpt ->
  pinvert (isScalarReadStage (pasInt # pat 1 (pto control)))
    #&& preadIsChecked # control # srcOpt
    #&& pframeReadRefuses # control # srcOpt

pattachExtentUnreadable :: Term s (PByteString :--> PData :--> PData :--> PInteger :--> PInteger :--> PBool)
pattachExtentUnreadable = phoistAcyclic $ plam $ \curRoot summary parentOpt off srcLen ->
  psummaryWf # summary
    #&& pif
      (curRoot #== pconstant "")
      (isNoneOpt parentOpt #&& off #< srcLen)
      ( pconstr parentOpt $ \pt pfs ->
          pt #== 0
            #&& pnonEmpty pfs
              ( \pfD _ ->
                  plet (DF.pfromFrameData pfD) $ \pf ->
                    DF.pframeIsWellFormed # pf
                      #&& DF.phashFrameChecked # pf #== curRoot
                      #&& pmatch
                        (DF.pappendChildChecked # pf # summary)
                        ( \case
                            PNothing -> pconstant False
                            PJust nextParent ->
                              plet (pnextParentStage # nextParent) $ \nextSt ->
                                (nextSt #== pconstant stageHead #|| nextSt #== pconstant stageClose)
                                  #&& srcLen #<= off
                        )
              )
      )

-- | @unreadable_v1(control, source_bytes, action)@.
punreadable :: Term s (PTraverseControl :--> PData :--> PData :--> PBool)
punreadable = phoistAcyclic $ plam $ \control srcOpt actionD ->
  pconstr actionD $ \actTag actFs ->
    pif
      (actTag #== 0)
      (punreadableRead # control # srcOpt)
      ( pif
          (actTag #== 8)
          ( isNoneOpt srcOpt
              #&& pcontrolIsWellFormed # control
              #&& pfieldsN 6 (pto control)
                ( \fs _ -> case fs of
                    [_, stD, _, lenD, offD, fRootD] ->
                      pasInt # stD #== pconstant stageFold
                        #&& pfieldsN 2 actFs
                          ( \afs _ -> case afs of
                              [frD, parOptD] ->
                                plet (DF.pfromFrameData frD) $ \fr ->
                                  DF.pframeIsWellFormed # fr
                                    #&& DF.phashFrameChecked # fr #== pasByteStr # fRootD
                                    #&& pmatch
                                      (DF.pfinalizedSummaryChecked # fr)
                                      ( \case
                                          PNothing -> pconstant False
                                          PJust summary ->
                                            pattachExtentUnreadable # (pasByteStr # pat 5 (pto fr)) # summary # parOptD # (pasInt # offD) # (pasInt # lenD)
                                      )
                              _ -> perror
                          )
                    _ -> perror
                )
          )
          ( pif
              (actTag #== 5)
              ( isNoneOpt srcOpt
                  #&& pcontrolIsWellFormed # control
                  #&& pnonEmpty actFs
                    ( \parOptD _ ->
                        pfieldsN 8 (pto control) $ \fs _ -> case fs of
                          [_, stD, _, lenD, offD, fRootD, intD, bytesD] ->
                            plet (pasInt # stD) $ \st ->
                              pif
                                (st #== pconstant stageInteger)
                                ( pnonEmpty (pconstrFields intD) $ \iD _ ->
                                    plet (DI.pfromIntegerData iD) $ \ic ->
                                      pasInt # pat 1 (pto ic) #== pconstant DI.stageTerminal
                                        #&& pmatch
                                          (DI.pfinalize # ic)
                                          ( \case
                                              PNothing -> pconstant False
                                              PJust summary ->
                                                pattachExtentUnreadable # (pasByteStr # fRootD) # summary # parOptD # (pasInt # offD + pasInt # pat 3 (pto ic)) # (pasInt # lenD)
                                          )
                                )
                                ( pif
                                    (st #== pconstant stageBytes)
                                    ( pnonEmpty (pconstrFields bytesD) $ \bD _ ->
                                        plet (DB.pfromBytesData bD) $ \bc ->
                                          pasInt # pat 1 (pto bc) #== pconstant DB.stageTerminal
                                            #&& pmatch
                                              (DB.pfinalize # bc)
                                              ( \case
                                                  PNothing -> pconstant False
                                                  PJust summary ->
                                                    pattachExtentUnreadable # (pasByteStr # fRootD) # summary # parOptD # (pasInt # offD + pasInt # pat 3 (pto bc)) # (pasInt # lenD)
                                              )
                                    )
                                    (pconstant False)
                                )
                          _ -> perror
                    )
              )
              (pconstant False)
          )
      )

-- 28. finalize_v1 -----------------------------------------------------------------

-- | @finalize_v1(control)@.
pfinalize :: Term s (PTraverseControl :--> PMaybe PData)
pfinalize = phoistAcyclic $ plam $ \control ->
  pif
    (pcontrolIsWellFormed # control #&& pasInt # pat 1 (pto control) #== pconstant stageTerminal)
    ( pconstr (pat 8 (pto control)) $ \t fs ->
        pif (t #== 0) (pnonEmpty fs $ \s _ -> pcon (PJust s)) (pcon PNothing)
    )
    (pcon PNothing)
