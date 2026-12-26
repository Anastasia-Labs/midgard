{- | Resumable authenticated @Data@ integer parser and hasher of
@onchain/aiken/lib/midgard/cek-data-integer-v1.ak@ (@midgard/cek_data_integer_v1@).

A control is 'PIntegerControl': the 6-element @PBuiltinList PData@ of
@[version, stage, source_start, source_length, memory, blob]@, giving O(1)
conversion from/to @Constr 0 [6 items]@ and reusing
"Midgard.Lib.CekData.SourceBlob" and "Midgard.Lib.CekData.BlobFrontier".

Optimisations over the Aiken source:

* 'pparseSyntax' computes CEK integer memory in O(1) for major 0/1 (5 words, or
  6 words only for @-2^64@) and via one slice comparison against 64 @0xff@ bytes
  for tag-3 bignums (zero @byteStringToInteger@ conversion and zero division
  loops).
* 'pdecodeControl' parses the exact canonical wire grammar directly (handling
  arbitrary non-negative @source_start@ bignums and delegating @blob@ to
  'SB.pdecodeControl') without linking @cbor_deserialise@ or round-tripping
  @encode_control_v1@.
* 'pfinalize' reads the terminal frontier directly via 'BF.pfinalizeChecked'
  and builds the @DataSummaryV1@ with 'pintegerNode'.
* 'pprevalidatedDefiniteStep' links no measure-stage code and
  'pprevalidatedGrammarStep' links no blob-streaming or Blake2b code.

K116 slice 2 of 3 for @cek-data@; K117 builds @cek-data-traverse-v1@ over
this module, "Midgard.Lib.CekData.Bytes", and "Midgard.Lib.CekData.Frame".
-}
module Midgard.Lib.CekData.Integer (
  version,
  syntaxBytes,
  stageSyntax,
  stageBlob,
  stageTerminal,
  stageMeasure,
  PIntegerControl (..),
  pfromIntegerData,
  ptoIntegerData,
  pparseSyntax,
  pparseLargeConstructorSyntax,
  pcontrolIsWellFormed,
  pinitialMeasureControl,
  pinitialControl,
  pencodeControl,
  pcontrolData,
  pcontrolFromData,
  pdecodeControl,
  pprevalidatedNextSourceSpan,
  pstep,
  pprevalidatedStep,
  pprevalidatedDefiniteStep,
  pprevalidatedGrammarStep,
  pfinalize,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), PCborNonNeg (..), pheadAtMajor, preadCanonicalNonNeg)
import Midgard.Lib.CekData (pbytesMemory)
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
import Midgard.Lib.ScriptDecode.Summary (pintegerNode)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -----------------------------------------------------------------------

version, syntaxBytes, measureBytes :: Integer
version = 1
syntaxBytes = 67
measureBytes = 66

stageSyntax, stageBlob, stageTerminal, stageMeasure :: Integer
stageSyntax = 0
stageBlob = 1
stageTerminal = 2
stageMeasure = 3

uint32Max, uint64Max, uint64Bound :: Integer
uint32Max = 4_294_967_295
uint64Max = 18_446_744_073_709_551_615
uint64Bound = 18_446_744_073_709_551_616

allOnesChunk :: ByteString
allOnesChunk = BS.replicate 64 0xff

-- Control type --------------------------------------------------------------------

newtype PIntegerControl (s :: S) = PIntegerControl (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PIntegerControl)

pfromIntegerData :: Term s PData -> Term s PIntegerControl
pfromIntegerData d = pcon (PIntegerControl (pconstrFields d))

ptoIntegerData :: Term s PIntegerControl -> Term s PData
ptoIntegerData c = pforgetData (pconstrBuiltin # 0 # pto c)

pconsD :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pconsD = phoistAcyclic pconsBuiltin

consAll :: [Term s PData] -> Term s (PBuiltinList PData)
consAll = foldr (\x acc -> pconsD # x # acc) (pcon PNil)

pminInt :: Term s (PInteger :--> PInteger :--> PInteger)
pminInt = phoistAcyclic $ plam $ \a b -> pif (a #< b) a b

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
            (first #< 32)
            ( pmatch (pheadAtMajor 0 bs 0) $ \case
                PCborHeadV1 nextOff _ -> pif (nextOff #== sourceLen) (pcon (PJust 5)) (pcon PNothing)
                PNoCborHeadV1 -> pcon PNothing
            )
            ( pif
                (first #< 64)
                ( pmatch (pheadAtMajor 1 bs 0) $ \case
                    PCborHeadV1 nextOff val ->
                      pif (nextOff #== sourceLen) (pcon (PJust (pif (val #== pconstant uint64Max) 6 5))) (pcon PNothing)
                    PNoCborHeadV1 -> pcon PNothing
                )
                ( pif
                    (first #== 194 #|| first #== 195)
                    ( -- Match Aiken's eager `bytearray.at(bytes, 1) == 95` (fails on 1-byte `0xc2`/`0xc3`).
                      pif
                        (pbyteAt bs 1 #== 95)
                        (pcon PNothing)
                        ( pmatch (pheadAtMajor 2 bs 1) $ \case
                            PCborHeadV1 magStart magLen ->
                              pif
                                ( 9 #<= magLen
                                    #&& magLen #<= 64
                                    #&& magStart + magLen #== sourceLen
                                    #&& magStart #< bLen
                                    #&& pbyteAt bs magStart #/= 0
                                )
                                ( plet (4 + pbytesMemory # magLen) $ \baseMem ->
                                    pif
                                      (first #== 194)
                                      (pcon (PJust baseMem))
                                      ( pif
                                          ( pmod # magLen # 8 #== 0
                                              #&& psliceBS # magStart # magLen # bs #== psliceBS # 0 # magLen # pconstant allOnesChunk
                                          )
                                          (pcon (PJust (baseMem + 1)))
                                          (pcon (PJust baseMem))
                                      )
                                )
                                (pcon PNothing)
                            PNoCborHeadV1 -> pcon PNothing
                        )
                    )
                    (pcon PNothing)
                )
            )
      )

-- 2. parse_large_constructor_syntax_v1 --------------------------------------------

-- | @parse_large_constructor_syntax_v1(bytes, source_length)@.
pparseLargeConstructorSyntax :: Term s (PByteString :--> PInteger :--> PMaybe PInteger)
pparseLargeConstructorSyntax = phoistAcyclic $ plam $ \bs sourceLen ->
  pmatch (pparseSyntax # bs # sourceLen) $ \case
    PNothing -> pcon PNothing
    PJust mem ->
      plet (pbyteAt bs 0) $ \first ->
        pif
          ((25 #<= first #&& first #<= 27) #|| (first #== 24 #&& 128 #<= pbyteAt bs 1))
          (pcon (PJust mem))
          (pcon PNothing)

-- 3. control_is_well_formed -------------------------------------------------------

measuredMagLength :: Term s PInteger -> Term s (PMaybe PInteger)
measuredMagLength srcLen =
  pif
    (srcLen #< 68)
    (pcon PNothing)
    ( plet (srcLen - 2) $ \enc ->
        plet (pdiv # enc # 66) $ \full ->
          plet (pmod # enc # 66) $ \remB ->
            pif
              (remB #== 0)
              (pcon (PJust (full * 64)))
              ( pif
                  (2 #<= remB #&& remB #<= 24)
                  (pcon (PJust (full * 64 + remB - 1)))
                  ( pif
                      (26 #<= remB #&& remB #<= 65)
                      (pcon (PJust (full * 64 + remB - 2)))
                      (pcon PNothing)
                  )
              )
    )

measuredMemoryWf :: Term s PInteger -> Term s PInteger -> Term s PBool
measuredMemoryWf srcLen mem =
  pif
    (srcLen #== 2)
    (mem #== 0 #|| mem #== 1)
    ( pmatch (measuredMagLength srcLen) $ \case
        PNothing -> pconstant False
        PJust mLen -> mem #== 4 + mLen #|| mem #== 5 + mLen
    )

-- | @control_is_well_formed(control)@.
pcontrolIsWellFormed :: Term s (PIntegerControl :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \control ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, memD, blobD] ->
      pasInt # vD #== pconstant version
        #&& plet (pasInt # stD)
          ( \st ->
              0 #<= st
                #&& st #<= pconstant stageMeasure
                #&& plet (pasInt # startD)
                  ( \srcStart ->
                      0 #<= srcStart
                        #&& plet (pasInt # lenD)
                          ( \srcLen ->
                              1 #<= srcLen
                                #&& srcLen #<= pconstant uint32Max
                                #&& plet (pasInt # memD)
                                  ( \mem ->
                                      0 #<= mem
                                        #&& mem #<= pconstant uint64Max
                                        #&& pconstr blobD
                                          ( \optTag optFields ->
                                              pif
                                                (st #== pconstant stageSyntax)
                                                (mem #== 0 #&& optTag #== 1)
                                                ( pif
                                                    (st #== pconstant stageMeasure)
                                                    (optTag #== 1 #&& measuredMemoryWf srcLen mem)
                                                    ( optTag #== 0
                                                        #&& 5 #<= mem
                                                        #&& pnonEmpty optFields
                                                          ( \bD _ ->
                                                              plet (SB.pfromSourceBlobData bD) $ \bc ->
                                                                SB.pcontrolIsWellFormed # bc
                                                                  #&& pfieldsN 4 (pto bc)
                                                                    ( \bfs _ -> case bfs of
                                                                        [_, bStD, bStartD, bLenD] ->
                                                                          pasInt # bStartD #== srcStart
                                                                            #&& pasInt # bLenD #== srcLen
                                                                            #&& pif (st #== pconstant stageTerminal) (pasInt # bStD #== pconstant SB.stageTerminal) (pconstant True)
                                                                        _ -> perror
                                                                    )
                                                          )
                                                    )
                                                )
                                          )
                                  )
                          )
                  )
          )
    _ -> perror

-- 4–5. Initializers ---------------------------------------------------------------

-- | @initial_measure_control_v1(source_start, negative)@.
pinitialMeasureControl :: Term s (PInteger :--> PBool :--> PIntegerControl)
pinitialMeasureControl = phoistAcyclic $ plam $ \sourceStart negative ->
  pguard (0 #<= sourceStart) $
    pcon . PIntegerControl $
      consAll
        [ pconstant (PD.I version)
        , pconstant (PD.I stageMeasure)
        , pI sourceStart
        , pconstant (PD.I 2)
        , pif negative (pconstant (PD.I 1)) (pconstant (PD.I 0))
        , pconstant (PD.Constr 1 [])
        ]

-- | @initial_control_v1(source_start, source_length)@.
pinitialControl :: Term s (PInteger :--> PInteger :--> PIntegerControl)
pinitialControl = phoistAcyclic $ plam $ \sourceStart sourceLen ->
  pguard (0 #<= sourceStart #&& 1 #<= sourceLen #&& sourceLen #<= pconstant uint32Max) $
    pcon . PIntegerControl $
      consAll
        [ pconstant (PD.I version)
        , pconstant (PD.I stageSyntax)
        , pI sourceStart
        , pI sourceLen
        , pconstant (PD.I 0)
        , pconstant (PD.Constr 1 [])
        ]

-- 6. encode_control_v1 ------------------------------------------------------------

-- Twin of pnonNegField in Midgard.Lib.CekData.SourceBlob.
pnonNegField :: Term s (PData :--> PByteString)
pnonNegField = phoistAcyclic $ plam $ \d ->
  plet (pasInt # d) $ \n ->
    pif (n #< pconstant uint64Bound) (pcborUint # n) (pserialiseData # d)

-- | @encode_control_v1(control)@.
pencodeControl :: Term s (PIntegerControl :--> PByteString)
pencodeControl = phoistAcyclic $ plam $ \control ->
  pguard (pcontrolIsWellFormed # control) $
    pfieldsN 6 (pto control) $ \fs _ -> case fs of
      [_, stD, startD, lenD, memD, blobD] ->
        pconstant "\x86\x01"
          <> (pconsByte # (pasInt # stD) # (pnonNegField # startD))
          <> pcborUint # (pasInt # lenD)
          <> pcborUint # (pasInt # memD)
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

-- 7. control_data_v1 --------------------------------------------------------------

-- | @control_data_v1(control)@.
pcontrolData :: Term s (PIntegerControl :--> PData)
pcontrolData = phoistAcyclic $ plam $ \control ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [_, stD, startD, lenD, memD, blobD] ->
      plistData
        # consAll
          [ pconstant (PD.I version)
          , stD
          , startD
          , lenD
          , memD
          , pconstr blobD $ \optTag optFields ->
              pif
                (optTag #== 1)
                (pconstant (PD.Constr 1 []))
                (pnonEmpty optFields $ \bD _ -> pconstrOf 0 [SB.pcontrolData # SB.pfromSourceBlobData bD])
          ]
    _ -> perror

-- 8. control_from_data_v1 ---------------------------------------------------------

-- | @control_from_data_v1(data)@.
pcontrolFromData :: Term s (PData :--> PIntegerControl)
pcontrolFromData = phoistAcyclic $ plam $ \d ->
  pfieldsN 6 (pasList # d) $ \fs remFs ->
    pnoMore remFs $ case fs of
      [vD, stD, startD, lenD, memD, blobD] ->
        plet
          ( pcon . PIntegerControl $
              consAll
                [ vD
                , stD
                , startD
                , lenD
                , memD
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

-- 9. decode_control_v1 ------------------------------------------------------------

-- | @decode_control_v1(control_cbor)@.
pdecodeControl :: Term s (PByteString :--> PIntegerControl)
pdecodeControl = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    pguard (9 #<= len #&& psliceBS # 0 # 2 # bs #== pconstant "\x86\x01") $
      plet (pbyteAt bs 2) $ \st ->
        pguard (st #<= pconstant stageMeasure) $
          pmatch (preadCanonicalNonNeg # bs # len # 3) $ \(PCborNonNeg afterStart srcStart) ->
            pmatch (pheadAtMajor 0 bs afterStart) $ \case
              PCborHeadV1 afterLen srcLen ->
                pmatch (pheadAtMajor 0 bs afterLen) $ \case
                  PCborHeadV1 afterMem mem ->
                    plet
                      ( pif
                          (st #== pconstant stageSyntax #|| st #== pconstant stageMeasure)
                          ( pguard (afterMem + 3 #== len #&& psliceBS # afterMem # 3 # bs #== pconstant "\xd8\x7a\x80") $
                              pconstant (PD.Constr 1 [])
                          )
                          ( pguard
                              ( afterMem + 4 #< len
                                  #&& psliceBS # afterMem # 3 # bs #== pconstant "\xd8\x79\x9f"
                                  #&& pbyteAt bs (len - 1) #== 0xff
                              )
                              $ plet (psliceBS # (afterMem + 3) # (len - afterMem - 4) # bs)
                              $ \blobBytes ->
                                pconstrOf 0 [SB.ptoSourceBlobData (SB.pdecodeControl # blobBytes)]
                          )
                      )
                      $ \blobD ->
                        plet
                          (pcon . PIntegerControl $ consAll [pconstant (PD.I version), pI st, pI srcStart, pI srcLen, pI mem, blobD])
                          $ \control ->
                            pguard (pcontrolIsWellFormed # control) control
                  PNoCborHeadV1 -> perror
              PNoCborHeadV1 -> perror

-- 10. prevalidated_next_source_span -----------------------------------------------

-- | @prevalidated_next_source_span(control, source_end)@.
pprevalidatedNextSourceSpan :: Term s (PIntegerControl :--> PInteger :--> PMaybe PData)
pprevalidatedNextSourceSpan = phoistAcyclic $ plam $ \control sourceEnd ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [_, stD, startD, lenD, _, blobD] ->
      plet (pasInt # stD) $ \st ->
        pif
          (st #== pconstant stageMeasure)
          ( plet (pasInt # startD + pasInt # lenD) $ \absStart ->
              pif
                (absStart #< sourceEnd)
                (pcon (PJust (pconstrOf 0 [pI absStart, pI (pminInt # pconstant measureBytes # (sourceEnd - absStart))])))
                (pcon PNothing)
          )
          ( pif
              (st #== pconstant stageSyntax)
              (pcon (PJust (pconstrOf 0 [startD, pI (pminInt # (pasInt # lenD) # pconstant syntaxBytes)])))
              ( pif
                  (st #== pconstant stageBlob)
                  ( pconstr blobD $ \optTag optFields ->
                      pguard (optTag #== 0) $
                        pnonEmpty optFields $ \bD _ ->
                          SB.pprevalidatedNextSourceSpan # SB.pfromSourceBlobData bD
                  )
                  (pcon PNothing)
              )
          )
    _ -> perror

-- 11–14. Stepping -----------------------------------------------------------------

pstepSyntax :: Term s (PIntegerControl :--> PData :--> PMaybe PIntegerControl)
pstepSyntax = phoistAcyclic $ plam $ \control srcOpt ->
  pconstr srcOpt $ \srcTag srcFields ->
    pif
      (srcTag #== 0)
      ( pnonEmpty srcFields $ \bsD _ ->
          plet (pasByteStr # bsD) $ \bs ->
            pfieldsN 4 (pto control) $ \fs _ -> case fs of
              [vD, _, startD, lenD] ->
                plet (pasInt # lenD) $ \srcLen ->
                  plet (plengthBS # bs) $ \bLen ->
                    pif
                      (bLen #== pminInt # srcLen # pconstant syntaxBytes)
                      ( pif
                          (2 #<= bLen #&& (pbyteAt bs 0 #== 194 #|| pbyteAt bs 0 #== 195) #&& pbyteAt bs 1 #== 95)
                          (pcon (PJust (pinitialMeasureControl # (pasInt # startD) # (pbyteAt bs 0 #== 195))))
                          ( pmatch (pparseSyntax # bs # srcLen) $ \case
                              PNothing -> pcon PNothing
                              PJust mem ->
                                pcon . PJust . pcon . PIntegerControl $
                                  consAll
                                    [ vD
                                    , pconstant (PD.I stageBlob)
                                    , startD
                                    , lenD
                                    , pI mem
                                    , pconstrOf 0 [SB.ptoSourceBlobData (SB.pinitialControl # (pasInt # startD) # srcLen)]
                                    ]
                          )
                      )
                      (pcon PNothing)
              _ -> perror
      )
      (pcon PNothing)

pstepMeasure :: Term s (PIntegerControl :--> PInteger :--> PData :--> PMaybe PIntegerControl)
pstepMeasure = phoistAcyclic $ plam $ \control sourceEnd srcOpt ->
  pconstr srcOpt $ \srcTag srcFields ->
    pif
      (srcTag #== 0)
      ( pnonEmpty srcFields $ \bsD _ ->
          pfieldsN 6 (pto control) $ \fs _ -> case fs of
            [vD, stD, startD, lenD, memD, blobD] ->
              plet (pasInt # startD) $ \srcStart ->
                plet (pasInt # lenD) $ \srcLen ->
                  plet (srcStart + srcLen) $ \absStart ->
                    pif
                      (absStart #< sourceEnd)
                      ( plet (pminInt # pconstant measureBytes # (sourceEnd - absStart)) $ \spanLen ->
                          plet (pasByteStr # bsD) $ \bs ->
                            pif
                              (plengthBS # bs #== spanLen)
                              ( plet (pbyteAt bs 0) $ \first ->
                                  pif
                                    (first #== 255)
                                    ( pmatch (measuredMagLength srcLen) $ \case
                                        PNothing -> pcon PNothing
                                        PJust mLen ->
                                          pif
                                            (64 #< mLen)
                                            ( plet (srcLen + 1) $ \nextSrcLen ->
                                                plet (pasInt # memD - 4 - mLen) $ \carry ->
                                                  plet
                                                    (4 + pbytesMemory # mLen + pif (carry #== 1 #&& pmod # mLen # 8 #== 0) 1 0)
                                                    $ \finalMem ->
                                                      pcon . PJust . pcon . PIntegerControl $
                                                        consAll
                                                          [ vD
                                                          , pconstant (PD.I stageBlob)
                                                          , startD
                                                          , pI nextSrcLen
                                                          , pI finalMem
                                                          , pconstrOf 0 [SB.ptoSourceBlobData (SB.pinitialControl # srcStart # nextSrcLen)]
                                                          ]
                                            )
                                            (pcon PNothing)
                                    )
                                    ( pif
                                        (pmod # (srcLen - 2) # 66 #/= 0)
                                        (pcon PNothing)
                                        ( plet (pif (65 #<= first #&& first #<= 87) 1 2) $ \hdrLen ->
                                            plet
                                              ( pif
                                                  (hdrLen #== 1)
                                                  (first - 64)
                                                  ( pif
                                                      (first #== 88 #&& 2 #<= spanLen)
                                                      ( plet (pbyteAt bs 1) $ \val ->
                                                          pif (24 #<= val #&& val #<= 64) val (-1)
                                                      )
                                                      (-1)
                                                  )
                                              )
                                              $ \chunkLen ->
                                                plet (srcLen #== 2) $ \isFirst ->
                                                  pif
                                                    ( chunkLen #< 1
                                                        #|| sourceEnd #<= absStart + hdrLen + chunkLen
                                                        #|| (isFirst #&& (chunkLen #/= 64 #|| spanLen #< 3 #|| pbyteAt bs 2 #== 0))
                                                    )
                                                    (pcon PNothing)
                                                    ( plet (pdiv # (srcLen - 2) # 66 * 64) $ \prevBytes ->
                                                        plet (pif isFirst (pasInt # memD) (pasInt # memD - 4 - prevBytes)) $ \carry ->
                                                          plet
                                                            ( carry #== 1
                                                                #&& psliceBS # hdrLen # chunkLen # bs #== psliceBS # 0 # chunkLen # pconstant allOnesChunk
                                                            )
                                                            $ \stillOnes ->
                                                              plet (4 + prevBytes + chunkLen + pif stillOnes 1 0) $ \nextMem ->
                                                                pcon . PJust . pcon . PIntegerControl $
                                                                  consAll [vD, stD, startD, pI (srcLen + hdrLen + chunkLen), pI nextMem, blobD]
                                                    )
                                        )
                                    )
                              )
                              (pcon PNothing)
                      )
                      (pcon PNothing)
            _ -> perror
      )
      (pcon PNothing)

pstepBlob :: Term s (PIntegerControl :--> PData :--> PMaybe PIntegerControl)
pstepBlob = phoistAcyclic $ plam $ \control srcOpt ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, memD, blobD] ->
      pconstr blobD $ \optTag optFields ->
        pguard (optTag #== 0) $
          pnonEmpty optFields $ \bD _ ->
            plet (SB.pfromSourceBlobData bD) $ \bc ->
              pif
                (pasInt # pat 1 (pto bc) #== pconstant SB.stageTerminal)
                ( pconstr srcOpt $ \srcTag _ ->
                    pif
                      (srcTag #== 1)
                      (pcon . PJust . pcon . PIntegerControl $ consAll [vD, pconstant (PD.I stageTerminal), startD, lenD, memD, blobD])
                      (pcon PNothing)
                )
                ( pmatch (SB.pstep # bc # srcOpt) $ \case
                    PNothing -> pcon PNothing
                    PJust nextBc ->
                      pcon . PJust . pcon . PIntegerControl $
                        consAll [vD, stD, startD, lenD, memD, pconstrOf 0 [SB.ptoSourceBlobData nextBc]]
                )
    _ -> perror

-- | @prevalidated_step_v1(control, source_end, source_bytes)@.
pprevalidatedStep :: Term s (PIntegerControl :--> PInteger :--> PData :--> PMaybe PIntegerControl)
pprevalidatedStep = phoistAcyclic $ plam $ \control sourceEnd srcOpt ->
  plet (pasInt # pat 1 (pto control)) $ \st ->
    pif
      (st #== pconstant stageSyntax)
      (pstepSyntax # control # srcOpt)
      ( pif
          (st #== pconstant stageMeasure)
          (pstepMeasure # control # sourceEnd # srcOpt)
          (pif (st #== pconstant stageBlob) (pstepBlob # control # srcOpt) (pcon PNothing))
      )

-- | @step_v1(control, source_end, source_bytes)@.
pstep :: Term s (PIntegerControl :--> PInteger :--> PData :--> PMaybe PIntegerControl)
pstep = phoistAcyclic $ plam $ \control sourceEnd srcOpt ->
  pif (pcontrolIsWellFormed # control) (pprevalidatedStep # control # sourceEnd # srcOpt) (pcon PNothing)

-- | @prevalidated_definite_step_v1(control, source_bytes)@.
pprevalidatedDefiniteStep :: Term s (PIntegerControl :--> PData :--> PMaybe PIntegerControl)
pprevalidatedDefiniteStep = phoistAcyclic $ plam $ \control srcOpt ->
  plet (pasInt # pat 1 (pto control)) $ \st ->
    pif
      (st #== pconstant stageSyntax)
      (pstepSyntax # control # srcOpt)
      (pif (st #== pconstant stageBlob) (pstepBlob # control # srcOpt) (pcon PNothing))

-- | @prevalidated_grammar_step_v1(control, source_end, source_bytes)@.
pprevalidatedGrammarStep :: Term s (PIntegerControl :--> PInteger :--> PData :--> PMaybe PIntegerControl)
pprevalidatedGrammarStep = phoistAcyclic $ plam $ \control sourceEnd srcOpt ->
  plet (pasInt # pat 1 (pto control)) $ \st ->
    pif
      (st #== pconstant stageSyntax)
      (pstepSyntax # control # srcOpt)
      (pif (st #== pconstant stageMeasure) (pstepMeasure # control # sourceEnd # srcOpt) (pcon PNothing))

-- 15. finalize_v1 -----------------------------------------------------------------

-- | @finalize_v1(control)@.
pfinalize :: Term s (PIntegerControl :--> PMaybe PData)
pfinalize = phoistAcyclic $ plam $ \control ->
  pif
    (pcontrolIsWellFormed # control)
    ( pfieldsN 6 (pto control) $ \fs _ -> case fs of
        [_, stD, _, lenD, memD, blobD] ->
          pif
            (pasInt # stD #== pconstant stageTerminal)
            ( pnonEmpty (pconstrFields blobD) $ \bD _ ->
                plet (SB.pfromSourceBlobData bD) $ \bc ->
                  pmatch (BF.pfinalizeChecked # pat 4 (pto bc)) $ \case
                    PNothing -> pcon PNothing
                    PJust cborRoot ->
                      pcon (PJust (pintegerNode # cborRoot # (pasInt # lenD) # (pasInt # memD)))
            )
            (pcon PNothing)
        _ -> perror
    )
    (pcon PNothing)
