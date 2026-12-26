{- | Resumable authenticated @Data@ byte-string parser and hasher of
@onchain/aiken/lib/midgard/cek-data-bytes-v1.ak@ (@midgard/cek_data_bytes_v1@).

A control is 'PBytesControl': the 6-element @PBuiltinList PData@ of
@[version, stage, source_start, source_length, bytes_length, blob]@, giving
O(1) conversion from/to @Constr 0 [6 items]@ and reusing
"Midgard.Lib.CekData.SourceBlob" and "Midgard.Lib.CekData.BlobFrontier".

Optimisations over the Aiken source:

* 'pdecodeControl' parses the exact canonical wire grammar directly (handling
  arbitrary non-negative @source_start@ bignums and delegating @blob@ to
  'SB.pdecodeControl') without linking @cbor_deserialise@ or round-tripping
  @encode_control_v1@.
* 'pstepSyntax' and 'pstepBlob' omit Aiken's post-transition
  @control_is_well_formed(next)@ walk (every transition from a well-formed
  control preserves well-formedness by construction, as in
  @cek-data-integer-v1.ak@).
* 'pfinalize' reads the terminal frontier directly via 'BF.pfinalizeChecked'
  after 'pcontrolIsWellFormed' has verified the nested blob control.
* 'pprevalidatedGrammarStep' links only syntax and measure logic (no
  blob-streaming or Blake2b code).

K116 slice 2 of 3 for @cek-data@; K117 builds @cek-data-traverse-v1@ over
this module, "Midgard.Lib.CekData.Integer", and "Midgard.Lib.CekData.Frame".
-}
module Midgard.Lib.CekData.Bytes (
  version,
  syntaxBytes,
  maximumSourceSpan,
  stageSyntax,
  stageBlob,
  stageMeasure,
  stageTerminal,
  PBytesControl (..),
  pfromBytesData,
  ptoBytesData,
  pparseSyntax,
  pcontrolIsWellFormed,
  pinitialControl,
  pinitialMeasureControl,
  pencodeControl,
  pcontrolData,
  pcontrolFromData,
  pdecodeControl,
  pprevalidatedNextSourceSpan,
  pstep,
  pprevalidatedStep,
  pprevalidatedGrammarStep,
  pfinalize,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), PCborNonNeg (..), pheadAtMajor, preadCanonicalNonNeg)
import Midgard.Lib.CekData (pbytesDataCborLength, pbytesMemory)
import Midgard.Lib.CekData.BlobFrontier qualified as BF
import Midgard.Lib.CekData.SourceBlob qualified as SB
import Midgard.Lib.Data (
  pcaseInt,
  pat,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pcborUint)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Midgard.Lib.ScriptDecode.Summary (pdataNode)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -----------------------------------------------------------------------

version, syntaxBytes, maximumSourceSpan :: Integer
version = 1
syntaxBytes = 2
maximumSourceSpan = 132

stageSyntax, stageBlob, stageMeasure, stageTerminal :: Integer
stageSyntax = 0
stageBlob = 1
stageMeasure = 2
stageTerminal = 3

uint32Max, uint64Bound, cardanoChunk :: Integer
uint32Max = 4_294_967_295
uint64Bound = 18_446_744_073_709_551_616
cardanoChunk = 64

-- Control type --------------------------------------------------------------------

newtype PBytesControl (s :: S) = PBytesControl (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PBytesControl)

pfromBytesData :: Term s PData -> Term s PBytesControl
pfromBytesData d = pcon (PBytesControl (pconstrFields d))

ptoBytesData :: Term s PBytesControl -> Term s PData
ptoBytesData c = pforgetData (pconstrBuiltin # 0 # pto c)

pconsD :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pconsD = phoistAcyclic pconsBuiltin

consAll :: [Term s PData] -> Term s (PBuiltinList PData)
consAll = foldr (\x acc -> pconsD # x # acc) (pcon PNil)

pminInt :: Term s (PInteger :--> PInteger :--> PInteger)
pminInt = phoistAcyclic $ plam $ \a b -> pif (a #< b) a b

-- Canonical definite chunk headers (0..64) ----------------------------------------

definiteHeaderLen :: Term s PInteger -> Term s PInteger
definiteHeaderLen n =
  pguard (0 #<= n #&& n #<= pconstant cardanoChunk) $
    pif (n #< 24) 1 2

definiteBytesHeader :: Term s PInteger -> Term s PByteString
definiteBytesHeader n =
  pguard (0 #<= n #&& n #<= pconstant cardanoChunk) $
    pif (n #< 24) (pconsByte # (64 + n) # pconstant "") (pconsByte # 0x58 # (pconsByte # n # pconstant ""))

-- Canonical indefinite bytes length -----------------------------------------------

indefiniteBytesLength :: Term s PInteger -> Term s (PMaybe PInteger)
indefiniteBytesLength sourceLen =
  plet (sourceLen - 2) $ \framed ->
    plet (pdiv # framed # 66) $ \fullChunks ->
      plet (pmod # framed # 66) $ \encRem ->
        plet
          ( pif
              (encRem #== 0)
              0
              ( pif
                  (2 #<= encRem #&& encRem #<= 24)
                  (encRem - 1)
                  (pif (26 #<= encRem #&& encRem #<= 65) (encRem - 2) (-1))
              )
          )
          $ \remBytes ->
            plet (fullChunks * pconstant cardanoChunk + remBytes) $ \bytesLen ->
              pif
                ( 2 #<= sourceLen
                    #&& 0 #<= remBytes
                    #&& pconstant cardanoChunk #< bytesLen
                    #&& bytesLen #<= pconstant uint32Max
                    #&& pbytesDataCborLength # bytesLen #== sourceLen
                )
                (pcon (PJust bytesLen))
                (pcon PNothing)

-- 1. parse_syntax_v1 --------------------------------------------------------------

-- | @parse_syntax_v1(bytes, source_length)@.
pparseSyntax :: Term s (PByteString :--> PInteger :--> PMaybe PInteger)
pparseSyntax = phoistAcyclic $ plam $ \bs sourceLen ->
  plet (plengthBS # bs) $ \bLen ->
    pif
      (sourceLen #< 1 #|| pconstant uint32Max #< sourceLen #|| bLen #/= pminInt # sourceLen # pconstant syntaxBytes)
      (pcon PNothing)
      ( plet (pbyteAt bs 0) $ \first ->
          pif
            (64 #<= first #&& first #<= 87)
            ( plet (first - 64) $ \bytesLen ->
                pif (sourceLen #== 1 + bytesLen) (pcon (PJust bytesLen)) (pcon PNothing)
            )
            ( pif
                (first #== 88 #&& 2 #<= bLen)
                ( plet (pbyteAt bs 1) $ \bytesLen ->
                    pif
                      (24 #<= bytesLen #&& bytesLen #<= pconstant cardanoChunk #&& sourceLen #== 2 + bytesLen)
                      (pcon (PJust bytesLen))
                      (pcon PNothing)
                )
                (pcon PNothing)
            )
      )

-- 2. control_is_well_formed -------------------------------------------------------

-- | @control_is_well_formed(control)@.
pcontrolIsWellFormed :: Term s (PBytesControl :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \control ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, bytesLenD, blobD] ->
      pasInt # vD #== pconstant version
        #&& plet (pasInt # stD)
          ( \st ->
              0 #<= st
                #&& st #<= pconstant stageTerminal
                #&& 0 #<= pasInt # startD
                #&& plet (pasInt # lenD)
                  ( \srcLen ->
                      1 #<= srcLen
                        #&& srcLen #<= pconstant uint32Max
                        #&& plet (pasInt # bytesLenD)
                          ( \bytesLen ->
                              0 #<= bytesLen
                                #&& bytesLen #<= pconstant uint32Max
                                #&& pconstr blobD
                                  ( \optTag optFields ->
                                      pif
                                        (st #== pconstant stageSyntax #|| st #== pconstant stageMeasure)
                                        (bytesLen #== 0 #&& optTag #== 1)
                                        ( optTag #== 0
                                            #&& pnonEmpty optFields
                                              ( \bD _ ->
                                                  plet (SB.pfromSourceBlobData bD) $ \bc ->
                                                    pbytesDataCborLength # bytesLen #== srcLen
                                                      #&& SB.pcontrolIsWellFormed # bc
                                                      #&& pfieldsN 4 (pto bc)
                                                        ( \bfs _ -> case bfs of
                                                            [_, bStD, bStartD, bLenD] ->
                                                              pasInt # bStartD #== 0
                                                                #&& pasInt # bLenD #== bytesLen
                                                                #&& pif (st #== pconstant stageTerminal) (pasInt # bStD #== pconstant SB.stageTerminal) (pconstant True)
                                                            _ -> perror
                                                        )
                                              )
                                        )
                                  )
                          )
                  )
          )
    _ -> perror

-- 3–4. Initializers ---------------------------------------------------------------

-- | @initial_control_v1(source_start, source_length)@.
pinitialControl :: Term s (PInteger :--> PInteger :--> PBytesControl)
pinitialControl = phoistAcyclic $ plam $ \sourceStart sourceLen ->
  pguard (0 #<= sourceStart #&& 1 #<= sourceLen #&& sourceLen #<= pconstant uint32Max) $
    pcon . PBytesControl $
      consAll
        [ pconstant (PD.I version)
        , pconstant (PD.I stageSyntax)
        , pI sourceStart
        , pI sourceLen
        , pconstant (PD.I 0)
        , pconstant (PD.Constr 1 [])
        ]

-- | @initial_measure_control_v1(source_start)@.
pinitialMeasureControl :: Term s (PInteger :--> PBytesControl)
pinitialMeasureControl = phoistAcyclic $ plam $ \sourceStart ->
  pguard (0 #<= sourceStart) $
    pcon . PBytesControl $
      consAll
        [ pconstant (PD.I version)
        , pconstant (PD.I stageMeasure)
        , pI sourceStart
        , pconstant (PD.I 1)
        , pconstant (PD.I 0)
        , pconstant (PD.Constr 1 [])
        ]

-- 5. encode_control_v1 ------------------------------------------------------------

-- Twin of pnonNegField in Midgard.Lib.CekData.SourceBlob.
pnonNegField :: Term s (PData :--> PByteString)
pnonNegField = phoistAcyclic $ plam $ \d ->
  plet (pasInt # d) $ \n ->
    pif (n #< pconstant uint64Bound) (pcborUint # n) (pserialiseData # d)

-- | @encode_control_v1(control)@.
pencodeControl :: Term s (PBytesControl :--> PByteString)
pencodeControl = phoistAcyclic $ plam $ \control ->
  pguard (pcontrolIsWellFormed # control) $
    pfieldsN 6 (pto control) $ \fs _ -> case fs of
      [_, stD, startD, lenD, bytesLenD, blobD] ->
        pconstant "\x86\x01"
          <> (pconsByte # (pasInt # stD) # (pnonNegField # startD))
          <> pcborUint # (pasInt # lenD)
          <> pcborUint # (pasInt # bytesLenD)
          <> pconstr blobD
            ( \optTag optFields ->
                pif
                  (optTag #== 1)
                  (pconstant "\xd8\x7a\x80")
                  ( pnonEmpty optFields $ \bD _ ->
                      pconstant "\xd8\x79\x9f" <> (SB.pencodeControl # SB.pfromSourceBlobData bD) <> pconstant "\xff"
                  )
            )
      _ -> perror

-- 6. control_data_v1 --------------------------------------------------------------

-- | @control_data_v1(control)@.
pcontrolData :: Term s (PBytesControl :--> PData)
pcontrolData = phoistAcyclic $ plam $ \control ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [_, stD, startD, lenD, bytesLenD, blobD] ->
      plistData
        # consAll
          [ pconstant (PD.I version)
          , stD
          , startD
          , lenD
          , bytesLenD
          , pconstr blobD $ \optTag optFields ->
              pif
                (optTag #== 1)
                (pconstant (PD.Constr 1 []))
                (pnonEmpty optFields $ \bD _ -> pconstrOf 0 [SB.pcontrolData # SB.pfromSourceBlobData bD])
          ]
    _ -> perror

-- 7. control_from_data_v1 ---------------------------------------------------------

-- | @control_from_data_v1(data)@.
pcontrolFromData :: Term s (PData :--> PBytesControl)
pcontrolFromData = phoistAcyclic $ plam $ \d ->
  pfieldsN 6 (pasList # d) $ \fs remFs ->
    pnoMore remFs $ case fs of
      [vD, stD, startD, lenD, bytesLenD, blobD] ->
        plet
          ( pcon . PBytesControl $
              consAll
                [ vD
                , stD
                , startD
                , lenD
                , bytesLenD
                , pconstr blobD $ \optTag optFields ->
                    pcaseInt
                      optTag
                      [ pnonEmpty optFields $ \bD remOpt -> pnoMore remOpt (pconstrOf 0 [SB.ptoSourceBlobData (SB.pcontrolFromData # bD)])
                      , pnoMore optFields (pconstant (PD.Constr 1 []))
                      ]
                ]
          )
          $ \control ->
            pguard (pcontrolIsWellFormed # control) control
      _ -> perror

-- 8. decode_control_v1 ------------------------------------------------------------

-- | @decode_control_v1(control_cbor)@.
pdecodeControl :: Term s (PByteString :--> PBytesControl)
pdecodeControl = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    pguard (9 #<= len #&& psliceBS # 0 # 2 # bs #== pconstant "\x86\x01") $
      plet (pbyteAt bs 2) $ \st ->
        pguard (st #<= pconstant stageTerminal) $
          pmatch (preadCanonicalNonNeg # bs # len # 3) $ \(PCborNonNeg afterStart srcStart) ->
            pmatch (pheadAtMajor 0 bs afterStart) $ \case
              PCborHeadV1 afterLen srcLen ->
                pmatch (pheadAtMajor 0 bs afterLen) $ \case
                  PCborHeadV1 afterBytesLen bytesLen ->
                    plet
                      ( pif
                          (st #== pconstant stageSyntax #|| st #== pconstant stageMeasure)
                          ( pguard (afterBytesLen + 3 #== len #&& psliceBS # afterBytesLen # 3 # bs #== pconstant "\xd8\x7a\x80") $
                              pconstant (PD.Constr 1 [])
                          )
                          ( pguard
                              ( afterBytesLen + 4 #< len
                                  #&& psliceBS # afterBytesLen # 3 # bs #== pconstant "\xd8\x79\x9f"
                                  #&& pbyteAt bs (len - 1) #== 0xff
                              )
                              $ plet (psliceBS # (afterBytesLen + 3) # (len - afterBytesLen - 4) # bs)
                              $ \blobBytes ->
                                pconstrOf 0 [SB.ptoSourceBlobData (SB.pdecodeControl # blobBytes)]
                          )
                      )
                      $ \blobD ->
                        plet
                          (pcon . PBytesControl $ consAll [pconstant (PD.I version), pI st, pI srcStart, pI srcLen, pI bytesLen, blobD])
                          $ \control ->
                            pguard (pcontrolIsWellFormed # control) control
                  PNoCborHeadV1 -> perror
              PNoCborHeadV1 -> perror

-- 9. prevalidated_next_source_span & content planning -----------------------------

indefiniteRawStart :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
indefiniteRawStart srcLen bytesLen contentStart =
  pif
    (contentStart #== bytesLen)
    (srcLen - 1)
    ( plet (pdiv # contentStart # pconstant cardanoChunk) $ \chunkIdx ->
        plet (chunkIdx * pconstant cardanoChunk) $ \chunkStart ->
          plet (contentStart - chunkStart) $ \within ->
            plet (pminInt # pconstant cardanoChunk # (bytesLen - chunkStart)) $ \chunkLen ->
              plet (1 + chunkIdx * 66) $ \hdrStart ->
                pif (within #== 0) hdrStart (hdrStart + definiteHeaderLen chunkLen + within)
    )

pmappedRawLength :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger)
pmappedRawLength = phoistAcyclic $ pfix $ \self -> plam $ \bytesLen cursor remLen ->
  pif
    (remLen #== 0)
    0
    ( plet (pdiv # cursor # pconstant cardanoChunk * pconstant cardanoChunk) $ \chunkStart ->
        plet (cursor - chunkStart) $ \within ->
          plet (pminInt # pconstant cardanoChunk # (bytesLen - chunkStart)) $ \chunkLen ->
            plet (pminInt # remLen # (chunkLen - within)) $ \takeN ->
              plet (pif (within #== 0) (definiteHeaderLen chunkLen) 0) $ \hdrLen ->
                hdrLen + takeN + self # bytesLen # (cursor + takeN) # (remLen - takeN)
    )

data PContentPlan (s :: S)
  = PContentPlan (Term s PInteger) (Term s PInteger) (Term s PInteger) (Term s PInteger)
  | PNoContentPlan
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PContentPlan instance PlutusType PContentPlan

pprevalidatedContentPlan :: Term s (PBytesControl :--> PContentPlan)
pprevalidatedContentPlan = phoistAcyclic $ plam $ \control ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [_, stD, startD, lenD, bytesLenD, blobD] ->
      pif
        (pasInt # stD #/= pconstant stageBlob)
        (pcon PNoContentPlan)
        ( pconstr blobD $ \optTag optFields ->
            pguard (optTag #== 0) $
              pnonEmpty optFields $ \bD _ ->
                pmatch (SB.pprevalidatedNextSourceSpan # SB.pfromSourceBlobData bD) $ \case
                  PNothing -> pcon PNoContentPlan
                  PJust vsD ->
                    pfieldsN 2 (pconstrFields vsD) $ \vfs _ -> case vfs of
                      [vsStartD, vsLenD] ->
                        plet (pasInt # vsStartD) $ \cStart ->
                          plet (pasInt # vsLenD) $ \cLen ->
                            plet (pasInt # bytesLenD) $ \bytesLen ->
                              pif
                                (cStart #< 0 #|| bytesLen #< cStart + cLen)
                                (pcon PNoContentPlan)
                                ( pif
                                    (bytesLen #<= pconstant cardanoChunk)
                                    (pcon (PContentPlan (pasInt # startD + definiteHeaderLen bytesLen + cStart) cLen cStart cLen))
                                    ( plet (pmappedRawLength # bytesLen # cStart # cLen) $ \rawLen ->
                                        pif
                                          (pconstant maximumSourceSpan #< rawLen)
                                          (pcon PNoContentPlan)
                                          (pcon (PContentPlan (pasInt # startD + indefiniteRawStart (pasInt # lenD) bytesLen cStart) rawLen cStart cLen))
                                    )
                                )
                      _ -> perror
        )
    _ -> perror

-- | @prevalidated_next_source_span(control, source_end)@.
pprevalidatedNextSourceSpan :: Term s (PBytesControl :--> PInteger :--> PMaybe PData)
pprevalidatedNextSourceSpan = phoistAcyclic $ plam $ \control sourceEnd ->
  pfieldsN 4 (pto control) $ \fs _ -> case fs of
    [_, stD, startD, lenD] ->
      plet (pasInt # stD) $ \st ->
        pif
          (st #== pconstant stageSyntax)
          (pcon (PJust (pconstrOf 0 [startD, pI (pminInt # (pasInt # lenD) # pconstant syntaxBytes)])))
          ( pif
              (st #== pconstant stageMeasure)
              ( plet (pasInt # startD + pasInt # lenD) $ \absStart ->
                  pif
                    (absStart #< sourceEnd)
                    (pcon (PJust (pconstrOf 0 [pI absStart, pI (pminInt # pconstant syntaxBytes # (sourceEnd - absStart))])))
                    (pcon PNothing)
              )
              ( pmatch (pprevalidatedContentPlan # control) $ \case
                  PNoContentPlan -> pcon PNothing
                  PContentPlan sStart sLen _ _ -> pcon (PJust (pconstrOf 0 [pI sStart, pI sLen]))
              )
          )
    _ -> perror

-- 10–12. Stepping -----------------------------------------------------------------

pextractIndefinite :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString :--> PMaybe PByteString)
pextractIndefinite = phoistAcyclic $ pfix $ \self -> plam $ \src srcLen rawCur bytesLen contentCur remLen acc ->
  pif
    (remLen #== 0)
    (pif (rawCur #== srcLen) (pcon (PJust acc)) (pcon PNothing))
    ( plet (pdiv # contentCur # pconstant cardanoChunk * pconstant cardanoChunk) $ \chunkStart ->
        plet (contentCur - chunkStart) $ \within ->
          plet (pminInt # pconstant cardanoChunk # (bytesLen - chunkStart)) $ \chunkLen ->
            plet (pminInt # remLen # (chunkLen - within)) $ \takeN ->
              pif
                (takeN #<= 0)
                (pcon PNothing)
                ( pif
                    (within #== 0)
                    ( plet (definiteBytesHeader chunkLen) $ \hdr ->
                        plet (plengthBS # hdr) $ \hdrLen ->
                          plet (rawCur + hdrLen + takeN) $ \nextRaw ->
                            pif
                              (nextRaw #<= srcLen #&& psliceBS # rawCur # hdrLen # src #== hdr)
                              (self # src # srcLen # nextRaw # bytesLen # (contentCur + takeN) # (remLen - takeN) # (acc <> psliceBS # (rawCur + hdrLen) # takeN # src))
                              (pcon PNothing)
                    )
                    ( plet (rawCur + takeN) $ \nextRaw ->
                        pif
                          (nextRaw #<= srcLen)
                          (self # src # srcLen # nextRaw # bytesLen # (contentCur + takeN) # (remLen - takeN) # (acc <> psliceBS # rawCur # takeN # src))
                          (pcon PNothing)
                    )
                )
    )

pstepSyntax :: Term s (PBytesControl :--> PData :--> PMaybe PBytesControl)
pstepSyntax = phoistAcyclic $ plam $ \control srcOpt ->
  pconstr srcOpt $ \srcTag srcFields ->
    pif
      (srcTag #== 0)
      ( pnonEmpty srcFields $ \bsD _ ->
          pfieldsN 4 (pto control) $ \fs _ -> case fs of
            [vD, _, startD, lenD] ->
              pmatch (pparseSyntax # (pasByteStr # bsD) # (pasInt # lenD)) $ \case
                PNothing -> pcon PNothing
                PJust bytesLen ->
                  pcon . PJust . pcon . PBytesControl $
                    consAll
                      [ vD
                      , pconstant (PD.I stageBlob)
                      , startD
                      , lenD
                      , pI bytesLen
                      , pconstrOf 0 [SB.ptoSourceBlobData (SB.pinitialControl # 0 # bytesLen)]
                      ]
            _ -> perror
      )
      (pcon PNothing)

pstepMeasure :: Term s (PBytesControl :--> PInteger :--> PData :--> PMaybe PBytesControl)
pstepMeasure = phoistAcyclic $ plam $ \control sourceEnd srcOpt ->
  pconstr srcOpt $ \srcTag srcFields ->
    pif
      (srcTag #== 0)
      ( pnonEmpty srcFields $ \bsD _ ->
          pfieldsN 6 (pto control) $ \fs _ -> case fs of
            [vD, stD, startD, lenD, bytesLenD, blobD] ->
              plet (pasInt # lenD) $ \srcLen ->
                plet (pasInt # startD + srcLen) $ \absStart ->
                  pif
                    (absStart #< sourceEnd)
                    ( plet (pminInt # pconstant syntaxBytes # (sourceEnd - absStart)) $ \spanLen ->
                        plet (pasByteStr # bsD) $ \bs ->
                          pif
                            (plengthBS # bs #== spanLen)
                            ( plet (pbyteAt bs 0) $ \first ->
                                pif
                                  (first #== 255)
                                  ( plet (srcLen + 1) $ \nextSrcLen ->
                                      pmatch (indefiniteBytesLength nextSrcLen) $ \case
                                        PNothing -> pcon PNothing
                                        PJust bytesLen ->
                                          pcon . PJust . pcon . PBytesControl $
                                            consAll
                                              [ vD
                                              , pconstant (PD.I stageBlob)
                                              , startD
                                              , pI nextSrcLen
                                              , pI bytesLen
                                              , pconstrOf 0 [SB.ptoSourceBlobData (SB.pinitialControl # 0 # bytesLen)]
                                              ]
                                  )
                                  ( pif
                                      (pmod # (srcLen - 1) # 66 #/= 0)
                                      (pcon PNothing)
                                      ( plet
                                          ( pif
                                              (65 #<= first #&& first #<= 87)
                                              (first - 63)
                                              ( pif
                                                  (first #== 88 #&& spanLen #== 2)
                                                  ( plet (pbyteAt bs 1) $ \cl ->
                                                      pif (24 #<= cl #&& cl #<= pconstant cardanoChunk) (cl + 2) (-1)
                                                  )
                                                  (-1)
                                              )
                                          )
                                          $ \chunkLen ->
                                            pif
                                              (0 #< chunkLen #&& absStart + chunkLen #< sourceEnd)
                                              (pcon . PJust . pcon . PBytesControl $ consAll [vD, stD, startD, pI (srcLen + chunkLen), bytesLenD, blobD])
                                              (pcon PNothing)
                                      )
                                  )
                            )
                            (pcon PNothing)
                    )
                    (pcon PNothing)
            _ -> perror
      )
      (pcon PNothing)

pstepBlob :: Term s (PBytesControl :--> PData :--> PMaybe PBytesControl)
pstepBlob = phoistAcyclic $ plam $ \control srcOpt ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, bytesLenD, blobD] ->
      pconstr blobD $ \optTag optFields ->
        pguard (optTag #== 0) $
          pnonEmpty optFields $ \bD _ ->
            plet (SB.pfromSourceBlobData bD) $ \bc ->
              pconstr srcOpt $ \srcTag srcFields ->
                pif
                  (pasInt # pat 1 (pto bc) #== pconstant SB.stageTerminal)
                  ( pif
                      (srcTag #== 1)
                      (pcon . PJust . pcon . PBytesControl $ consAll [vD, pconstant (PD.I stageTerminal), startD, lenD, bytesLenD, blobD])
                      (pcon PNothing)
                  )
                  ( pmatch (pprevalidatedContentPlan # control) $ \case
                      PNoContentPlan ->
                        pif
                          (srcTag #== 1)
                          ( pmatch (SB.pstep # bc # pconstant (PD.Constr 1 [])) $ \case
                              PNothing -> pcon PNothing
                              PJust nextBc ->
                                pcon . PJust . pcon . PBytesControl $ consAll [vD, stD, startD, lenD, bytesLenD, pconstrOf 0 [SB.ptoSourceBlobData nextBc]]
                          )
                          (pcon PNothing)
                      PContentPlan _ spanLen cStart cLen ->
                        pif
                          (srcTag #== 0)
                          ( pnonEmpty srcFields $ \bsD _ ->
                              plet (pasByteStr # bsD) $ \bs ->
                                plet (plengthBS # bs) $ \bLen ->
                                  pif
                                    (bLen #== spanLen)
                                    ( plet (pasInt # bytesLenD) $ \bytesLen ->
                                        plet
                                          ( pif
                                              (bytesLen #<= pconstant cardanoChunk)
                                              (pcon (PJust bs))
                                              (pextractIndefinite # bs # bLen # 0 # bytesLen # cStart # cLen # pconstant "")
                                          )
                                          $ \mContent ->
                                            pmatch mContent $ \case
                                              PNothing -> pcon PNothing
                                              PJust content ->
                                                pmatch (SB.pstep # bc # pconstrOf 0 [pforgetData (pdata content)]) $ \case
                                                  PNothing -> pcon PNothing
                                                  PJust nextBc ->
                                                    pcon . PJust . pcon . PBytesControl $
                                                      consAll [vD, stD, startD, lenD, bytesLenD, pconstrOf 0 [SB.ptoSourceBlobData nextBc]]
                                    )
                                    (pcon PNothing)
                          )
                          (pcon PNothing)
                  )
    _ -> perror

-- | @prevalidated_step_v1(control, source_end, source_bytes)@.
pprevalidatedStep :: Term s (PBytesControl :--> PInteger :--> PData :--> PMaybe PBytesControl)
pprevalidatedStep = phoistAcyclic $ plam $ \control sourceEnd srcOpt ->
  plet (pasInt # pat 1 (pto control)) $ \st ->
    pif
      (st #== pconstant stageSyntax)
      (pstepSyntax # control # srcOpt)
      ( pif
          (st #== pconstant stageBlob)
          (pstepBlob # control # srcOpt)
          (pif (st #== pconstant stageMeasure) (pstepMeasure # control # sourceEnd # srcOpt) (pcon PNothing))
      )

-- | @step_v1(control, source_end, source_bytes)@.
pstep :: Term s (PBytesControl :--> PInteger :--> PData :--> PMaybe PBytesControl)
pstep = phoistAcyclic $ plam $ \control sourceEnd srcOpt ->
  pif (pcontrolIsWellFormed # control) (pprevalidatedStep # control # sourceEnd # srcOpt) (pcon PNothing)

-- | @prevalidated_grammar_step_v1(control, source_end, source_bytes)@.
pprevalidatedGrammarStep :: Term s (PBytesControl :--> PInteger :--> PData :--> PMaybe PBytesControl)
pprevalidatedGrammarStep = phoistAcyclic $ plam $ \control sourceEnd srcOpt ->
  plet (pasInt # pat 1 (pto control)) $ \st ->
    pif
      (st #== pconstant stageSyntax)
      (pstepSyntax # control # srcOpt)
      (pif (st #== pconstant stageMeasure) (pstepMeasure # control # sourceEnd # srcOpt) (pcon PNothing))

-- 13. finalize_v1 -----------------------------------------------------------------

-- | @finalize_v1(control)@.
pfinalize :: Term s (PBytesControl :--> PMaybe PData)
pfinalize = phoistAcyclic $ plam $ \control ->
  pif
    (pcontrolIsWellFormed # control)
    ( pfieldsN 6 (pto control) $ \fs _ -> case fs of
        [_, stD, _, lenD, bytesLenD, blobD] ->
          pif
            (pasInt # stD #== pconstant stageTerminal)
            ( pnonEmpty (pconstrFields blobD) $ \bD _ ->
                plet (SB.pfromSourceBlobData bD) $ \bc ->
                  pmatch (BF.pfinalizeChecked # pat 4 (pto bc)) $ \case
                    PNothing -> pcon PNothing
                    PJust bytesRoot ->
                      plet (pasInt # bytesLenD) $ \bytesLen ->
                        plet (pasInt # lenD) $ \srcLen ->
                          plet (4 + pbytesMemory # bytesLen) $ \mem ->
                            pcon . PJust $
                              pdataNode
                                (pconstant "\x85\x05\x58\x20" <> bytesRoot <> pcborUint # bytesLen <> pcborUint # srcLen <> pcborUint # mem)
                                srcLen
                                mem
            )
            (pcon PNothing)
        _ -> perror
    )
    (pcon PNothing)
