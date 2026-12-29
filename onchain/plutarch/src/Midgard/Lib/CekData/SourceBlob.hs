{- | Resumable authenticated source-span blob hasher of
@onchain/aiken/lib/midgard/cek-source-blob-v1.ak@ (@midgard/cek_source_blob_v1@).

A control is 'PSourceBlobControl': the 6-element @PBuiltinList PData@ of
@[version, stage, source_start, source_length, frontier, active_hash]@, giving
O(1) conversion from/to @Constr 0 [6 items]@ and reusing 'Midgard.Lib.Blake2bTrace'
and 'Midgard.Lib.CekData.BlobFrontier'.

Optimisations over the Aiken source:

* 'pdecodeControl' parses the exact canonical wire grammar directly (supporting
  arbitrary non-negative @source_start@ bignums, canonical frontier peaks, and
  delegating @active_hash@ directly to 'p256DecodeControl') without linking
  @cbor_deserialise@ or round-tripping @encode_control_v1@.
* 'pcontrolIsWellFormed' computes the 22/23/24-byte chunk prefix length in
  arithmetic instead of allocating the prefix string.
* 'pstep' validates 'pcontrolIsWellFormed' once on entry and skips Aiken's
  post-transition re-validation and redundant nested frontier checks (every
  transition preserves well-formedness by construction).

K115 slice 1 of 3 for @cek-data@; K116 (@cek-data-bytes-v1@,
@cek-data-integer-v1@) consumes 'PSourceBlobControl' and its functions directly,
and K117 completes @cek-data-traverse-v1@.
-}
module Midgard.Lib.CekData.SourceBlob (
  version,
  stageActive,
  stageTerminal,
  PSourceBlobControl (..),
  pfromSourceBlobData,
  ptoSourceBlobData,
  pcontrolIsWellFormed,
  pinitialControl,
  pencodeControl,
  pcontrolData,
  pcontrolFromData,
  pdecodeControl,
  pprevalidatedNextSourceSpan,
  pstep,
  pfinalize,
  encodeScalarFields,
  scalarFieldsData,
  scalarFieldsFromData,
  decodeScalarFields,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Blake2bTrace (
  blockBytes,
  p256ControlFromData,
  p256ControlIsWellFormed,
  p256DecodeControl,
  p256EncodeControl,
  p256InitialControl,
  p256Step,
  pfromControlData,
  ptoControlData,
 )
import Midgard.Lib.Blake2bTrace qualified as Blake
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), PCborNonNeg (..), pheadAtMajor, preadCanonicalNonNeg)
import Midgard.Lib.CekData.BlobFrontier qualified as BF
import Midgard.Lib.Data (
  pcaseInt,
  pat,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pcborUint)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (maximumLeafCount)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -----------------------------------------------------------------------

version, stageActive, stageTerminal :: Integer
version = 1
stageActive = 0
stageTerminal = 1

blobChunkDomain :: ByteString
blobChunkDomain = "MidgardCekBlobChunkV1"

-- | Largest @source_length@ whose chunk count fits @maximum_leaf_count = 2^32 - 1@.
maxSourceLength :: Integer
maxSourceLength = maximumLeafCount * BF.maxBlobChunkBytes

uint64Bound :: Integer
uint64Bound = 18_446_744_073_709_551_616

-- Control type --------------------------------------------------------------------

newtype PSourceBlobControl (s :: S) = PSourceBlobControl (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PSourceBlobControl)

pfromSourceBlobData :: Term s PData -> Term s PSourceBlobControl
pfromSourceBlobData d = pcon (PSourceBlobControl (pconstrFields d))

ptoSourceBlobData :: Term s PSourceBlobControl -> Term s PData
ptoSourceBlobData c = pforgetData (pconstrBuiltin # 0 # pto c)

pconsD :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pconsD = phoistAcyclic pconsBuiltin

consAll :: [Term s PData] -> Term s (PBuiltinList PData)
consAll = foldr (\x acc -> pconsD # x # acc) (pcon PNil)

-- Chunk & prefix arithmetic -------------------------------------------------------

pminInt :: Term s (PInteger :--> PInteger :--> PInteger)
pminInt = phoistAcyclic $ plam $ \a b -> pif (a #< b) a b

expectedChunkCount :: Term s PInteger -> Term s PInteger
expectedChunkCount sourceLen =
  pif (sourceLen #== 0) 1 (pdiv # (sourceLen + pconstant (BF.maxBlobChunkBytes - 1)) # pconstant BF.maxBlobChunkBytes)

expectedFrontierByteLen :: Term s PInteger -> Term s PInteger -> Term s PInteger
expectedFrontierByteLen sourceLen count = pminInt # sourceLen # (count * pconstant BF.maxBlobChunkBytes)

chunkPrefixLen :: Term s PInteger -> Term s PInteger
chunkPrefixLen chunkLen =
  pguard (0 #<= chunkLen #&& chunkLen #<= pconstant BF.maxBlobChunkBytes) $
    pif (chunkLen #< 24) 22 (pif (chunkLen #<= 255) 23 24)

chunkPrefix :: Term s PInteger -> Term s PByteString
chunkPrefix chunkLen =
  pguard (0 #<= chunkLen #&& chunkLen #<= pconstant BF.maxBlobChunkBytes) $
    pconstant blobChunkDomain
      <> pif
        (chunkLen #< 24)
        (pconsByte # (64 + chunkLen) # pconstant "")
        ( pif
            (chunkLen #<= 255)
            (pconsByte # 0x58 # (pconsByte # chunkLen # pconstant ""))
            (pconsByte # 0x59 # (pconsByte # (pdiv # chunkLen # 256) # (pconsByte # (pmod # chunkLen # 256) # pconstant "")))
        )

activeChunkLen :: Term s PInteger -> Term s PInteger -> Term s PInteger
activeChunkLen sourceLen frontierByteLen =
  pif (sourceLen #== 0) 0 (pminInt # pconstant BF.maxBlobChunkBytes # (sourceLen - frontierByteLen))

initialActiveHashData :: Term s PInteger -> Term s PData
initialActiveHashData chunkLen =
  ptoControlData (p256InitialControl # (chunkPrefixLen chunkLen + chunkLen))

-- 1. control_is_well_formed -------------------------------------------------------

-- | @control_is_well_formed(control)@.
pcontrolIsWellFormed :: Term s (PSourceBlobControl :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \control ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [vD, stD, startD, lenD, frontierD, activeHashD] ->
      pasInt # vD #== pconstant version
        #&& plet (pasInt # stD)
          ( \st ->
              0 #<= st
                #&& st #<= pconstant stageTerminal
                #&& 0 #<= pasInt # startD
                #&& plet (pasInt # lenD)
                  ( \sourceLen ->
                      0 #<= sourceLen
                        #&& plet (expectedChunkCount sourceLen)
                          ( \chunkCount ->
                              chunkCount #<= pconstant maximumLeafCount
                                #&& BF.pfrontierIsWellFormed # frontierD
                                #&& pfieldsN 3 (pconstrFields frontierD)
                                  ( \ffs _ -> case ffs of
                                      [fCountD, fBlD, _] ->
                                        plet (pasInt # fCountD) $ \fCount ->
                                          plet (pasInt # fBlD) $ \fBl ->
                                            fCount #<= chunkCount
                                              #&& fBl #== expectedFrontierByteLen sourceLen fCount
                                              #&& pconstr activeHashD
                                                ( \optTag optFields ->
                                                    pif
                                                      (st #== pconstant stageTerminal)
                                                      (fCount #== chunkCount #&& optTag #== 1)
                                                      ( optTag #== 0
                                                          #&& fCount #< chunkCount
                                                          #&& pnonEmpty optFields
                                                            ( \hD _ ->
                                                                plet (activeChunkLen sourceLen fBl) $ \chunkLen ->
                                                                  plet (pfromControlData hD) $ \hc ->
                                                                    0 #<= chunkLen
                                                                      #&& p256ControlIsWellFormed # hc
                                                                      #&& pasInt # pat 3 (pto hc) #== chunkPrefixLen chunkLen + chunkLen
                                                            )
                                                      )
                                                )
                                      _ -> perror
                                  )
                          )
                  )
          )
    _ -> perror

-- 2. initial_control_v1 -----------------------------------------------------------

-- | @initial_control_v1(source_start, source_length)@.
pinitialControl :: Term s (PInteger :--> PInteger :--> PSourceBlobControl)
pinitialControl = phoistAcyclic $ plam $ \sourceStart sourceLen ->
  pguard (0 #<= sourceStart #&& 0 #<= sourceLen #&& sourceLen #<= pconstant maxSourceLength) $
    plet (pminInt # sourceLen # pconstant BF.maxBlobChunkBytes) $ \firstChunk ->
      pcon . PSourceBlobControl $
        consAll
          [ pI (pconstant version)
          , pI (pconstant stageActive)
          , pI sourceStart
          , pI sourceLen
          , BF.pemptyFrontier
          , pconstrOf 0 [initialActiveHashData firstChunk]
          ]

-- 3. encode_control_v1 ------------------------------------------------------------

pnonNegField :: Term s (PData :--> PByteString)
pnonNegField = phoistAcyclic $ plam $ \d ->
  plet (pasInt # d) $ \n ->
    pif (n #< pconstant uint64Bound) (pcborUint # n) (pserialiseData # d)

-- | @encode_control_v1(control)@.
pencodeControl :: Term s (PSourceBlobControl :--> PByteString)
pencodeControl = phoistAcyclic $ plam $ \control ->
  pguard (pcontrolIsWellFormed # control) $
    pfieldsN 6 (pto control) $ \fs _ -> case fs of
      [_, stD, startD, lenD, frontierD, activeHashD] ->
        pconstant "\x86\x01"
          <> (pconsByte # (pasInt # stD) # (pnonNegField # startD))
          <> pcborUint # (pasInt # lenD)
          <> BF.pencodeFrontierChecked # frontierD
          <> pconstr
            activeHashD
            ( \optTag optFields ->
                pif
                  (optTag #== 1)
                  (pconstant "\xd8\x7a\x80")
                  ( pnonEmpty optFields $ \hD _ ->
                      pconstant "\xd8\x79\x9f" <> (p256EncodeControl # pfromControlData hD) <> pconstant "\xff"
                  )
            )
      _ -> perror

-- 4. control_data_v1 --------------------------------------------------------------

-- | @control_data_v1(control)@.
pcontrolData :: Term s (PSourceBlobControl :--> PData)
pcontrolData = phoistAcyclic $ plam $ \control ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [_, stD, startD, lenD, frontierD, activeHashD] ->
      plistData
        # consAll
          [ pI (pconstant version)
          , stD
          , startD
          , lenD
          , BF.pfrontierData # frontierD
          , pconstr activeHashD $ \optTag optFields ->
              pif
                (optTag #== 1)
                (pconstant (PD.Constr 1 []))
                (pnonEmpty optFields $ \hD _ -> pconstrOf 0 [Blake.pcontrolData # pfromControlData hD])
          ]
    _ -> perror

-- 5. control_from_data_v1 ---------------------------------------------------------

ppeaksFromData :: Term s (PBuiltinList PData :--> PBuiltinList PData)
ppeaksFromData = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) $ \pD rest ->
    pfieldsN 3 (pasList # pD) $ \fs remFs ->
      pnoMore remFs $ case fs of
        [hD, rD, blD] ->
          pconsD # pconstrOf 0 [hD, rD, blD] # (self # rest)
        _ -> perror

pfrontierFromData :: Term s (PData :--> PData)
pfrontierFromData = phoistAcyclic $ plam $ \d ->
  pfieldsN 4 (pasList # d) $ \fs remFs ->
    pnoMore remFs $ case fs of
      [vD, countD, blD, peaksD] ->
        pguard (pasInt # vD #== pconstant BF.version) $
          pconstrOf 0 [countD, blD, plistData # (ppeaksFromData # (pasList # peaksD))]
      _ -> perror

-- | @control_from_data_v1(data)@.
pcontrolFromData :: Term s (PData :--> PSourceBlobControl)
pcontrolFromData = phoistAcyclic $ plam $ \d ->
  pfieldsN 6 (pasList # d) $ \fs remFs ->
    pnoMore remFs $ case fs of
      [vD, stD, startD, lenD, frontierD, activeHashD] ->
        plet
          ( pcon . PSourceBlobControl $
              consAll
                [ vD
                , stD
                , startD
                , lenD
                , pfrontierFromData # frontierD
                , pconstr activeHashD $ \optTag optFields ->
                    pcaseInt
                      optTag
                      [ pnonEmpty optFields $ \hD remOpt -> pnoMore remOpt (pconstrOf 0 [ptoControlData (p256ControlFromData # hD)])
                      , pnoMore optFields (pconstant (PD.Constr 1 []))
                      ]
                ]
          )
          $ \control ->
            pguard (pcontrolIsWellFormed # control) control
      _ -> perror

-- 6. decode_control_v1 ------------------------------------------------------------

data PPeaksRead (s :: S) = PPeaksRead (Term s PInteger) (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PPeaksRead instance PlutusType PPeaksRead

preadCanonicalPeaks :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PPeaksRead)
preadCanonicalPeaks = phoistAcyclic $ pfix $ \self -> plam $ \bs len off remCount ->
  pif
    (remCount #== 0)
    (pcon (PPeaksRead off (pcon PNil)))
    ( pguard (off + 36 #<= len #&& pbyteAt bs off #== 0x83) $
        pmatch (pheadAtMajor 0 bs (off + 1)) $ \case
          PCborHeadV1 afterH h ->
            pguard (h #<= 31 #&& afterH + 34 #<= len #&& psliceBS # afterH # 2 # bs #== pconstant "\x58\x20") $
              plet (psliceBS # (afterH + 2) # 32 # bs) $ \root ->
                pmatch (pheadAtMajor 0 bs (afterH + 34)) $ \case
                  PCborHeadV1 afterBl bl ->
                    pmatch (self # bs # len # afterBl # (remCount - 1)) $ \(PPeaksRead endOff restPeaks) ->
                      pcon (PPeaksRead endOff (pconsD # pconstrOf 0 [pI h, pB root, pI bl] # restPeaks))
                  PNoCborHeadV1 -> perror
          PNoCborHeadV1 -> perror
    )

-- | @decode_control_v1(control_cbor)@.
pdecodeControl :: Term s (PByteString :--> PSourceBlobControl)
pdecodeControl = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    pguard (13 #<= len #&& psliceBS # 0 # 2 # bs #== pconstant "\x86\x01") $
      plet (pbyteAt bs 2) $ \st ->
        pguard (st #<= pconstant stageTerminal) $
          pmatch (preadCanonicalNonNeg # bs # len # 3) $ \(PCborNonNeg afterStart sourceStart) ->
            pmatch (pheadAtMajor 0 bs afterStart) $ \case
              PCborHeadV1 afterLen sourceLen ->
                pguard (afterLen + 5 #<= len #&& psliceBS # afterLen # 2 # bs #== pconstant "\x84\x01") $
                  pmatch (pheadAtMajor 0 bs (afterLen + 2)) $ \case
                    PCborHeadV1 afterCount fCount ->
                      pmatch (pheadAtMajor 0 bs afterCount) $ \case
                        PCborHeadV1 afterBl fBl ->
                          pmatch (pheadAtMajor 4 bs afterBl) $ \case
                            PCborHeadV1 peaksStart peakCount ->
                              pmatch (preadCanonicalPeaks # bs # len # peaksStart # peakCount) $ \(PPeaksRead afterFrontier peaks) ->
                                plet (pconstrOf 0 [pI fCount, pI fBl, plistData # peaks]) $ \frontier ->
                                  plet
                                    ( pif
                                        (st #== pconstant stageTerminal)
                                        ( pguard (afterFrontier + 3 #== len #&& psliceBS # afterFrontier # 3 # bs #== pconstant "\xd8\x7a\x80") $
                                            pconstant (PD.Constr 1 [])
                                        )
                                        ( pguard
                                            ( afterFrontier + 4 #< len
                                                #&& psliceBS # afterFrontier # 3 # bs #== pconstant "\xd8\x79\x9f"
                                                #&& pbyteAt bs (len - 1) #== 0xff
                                            )
                                            $ plet (psliceBS # (afterFrontier + 3) # (len - afterFrontier - 4) # bs)
                                            $ \hashBytes ->
                                              pconstrOf 0 [ptoControlData (p256DecodeControl # hashBytes)]
                                        )
                                    )
                                    $ \activeHash ->
                                      plet
                                        (pcon . PSourceBlobControl $ consAll [pI (pconstant version), pI st, pI sourceStart, pI sourceLen, frontier, activeHash])
                                        $ \control ->
                                          pguard (pcontrolIsWellFormed # control) control
                            PNoCborHeadV1 -> perror
                        PNoCborHeadV1 -> perror
                    PNoCborHeadV1 -> perror
              PNoCborHeadV1 -> perror

-- 7. prevalidated_next_source_span ------------------------------------------------

-- | @prevalidated_next_source_span(control)@.
pprevalidatedNextSourceSpan :: Term s (PSourceBlobControl :--> PMaybe PData)
pprevalidatedNextSourceSpan = phoistAcyclic $ plam $ \control ->
  pfieldsN 6 (pto control) $ \fs _ -> case fs of
    [_, stD, startD, lenD, frontierD, activeHashD] ->
      pconstr activeHashD $ \optTag optFields ->
        pif
          (optTag #== 0 #&& pasInt # stD #== pconstant stageActive)
          ( pnonEmpty optFields $ \hD _ ->
              pfieldsN 4 (pconstrFields hD) $ \hfs _ -> case hfs of
                [_, hStD, hCuD, hTotD] ->
                  pif
                    (pasInt # hStD #== pconstant Blake.stageReady)
                    ( plet (pasInt # pat 1 (pconstrFields frontierD)) $ \fBl ->
                        plet (activeChunkLen (pasInt # lenD) fBl) $ \chunkLen ->
                          plet (chunkPrefixLen chunkLen) $ \prefLen ->
                            plet (pasInt # hCuD) $ \hCu ->
                              plet (pminInt # pconstant blockBytes # (pasInt # hTotD - hCu)) $ \blkLen ->
                                plet (pminInt # hCu # prefLen) $ \prefStart ->
                                  plet (pminInt # (hCu + blkLen) # prefLen) $ \prefEnd ->
                                    plet (pasInt # startD + fBl + pif (prefLen #< hCu) (hCu - prefLen) 0) $ \absStart ->
                                      pcon (PJust (pconstrOf 0 [pI absStart, pI (blkLen - (prefEnd - prefStart))]))
                    )
                    (pcon PNothing)
                _ -> perror
          )
          (pcon PNothing)
    _ -> perror

-- 8. step_v1 ----------------------------------------------------------------------

-- | @step_v1(control, source_bytes)@: @source_bytes@ is the @Data@ of @Option<ByteArray>@.
pstep :: Term s (PSourceBlobControl :--> PData :--> PMaybe PSourceBlobControl)
pstep = phoistAcyclic $ plam $ \control srcBytesOpt ->
  pif
    (pcontrolIsWellFormed # control)
    ( pfieldsN 6 (pto control) $ \fs _ -> case fs of
        [vD, stD, startD, lenD, frontierD, activeHashD] ->
          pif
            (pasInt # stD #== pconstant stageActive)
            ( pnonEmpty (pconstrFields activeHashD) $ \hD _ ->
                plet (pfromControlData hD) $ \hc ->
                  pfieldsN 5 (pto hc) $ \hfs _ -> case hfs of
                    [_, hStD, hCuD, hTotD, hCvD] ->
                      plet (pasInt # hStD) $ \hSt ->
                        pconstr srcBytesOpt $ \srcTag srcFields ->
                          pif
                            (hSt #== pconstant Blake.stageTerminal)
                            ( pif
                                (srcTag #== 1)
                                ( plet (pasInt # lenD) $ \sourceLen ->
                                    plet (pasInt # pat 1 (pconstrFields frontierD)) $ \fBl ->
                                      plet (activeChunkLen sourceLen fBl) $ \chunkLen ->
                                        plet (psliceBS # 0 # 32 # (pasByteStr # hCvD)) $ \chunkRoot ->
                                          pmatch (BF.pappendChunkRootChecked # frontierD # chunkRoot # chunkLen) $ \case
                                            PNothing -> pcon PNothing
                                            PJust nextFrontier ->
                                              pfieldsN 2 (pconstrFields nextFrontier) $ \nffs _ -> case nffs of
                                                [nfCountD, nfBlD] ->
                                                  plet (pasInt # nfCountD #== expectedChunkCount sourceLen) $ \isTerm ->
                                                    pcon . PJust . pcon . PSourceBlobControl $
                                                      consAll
                                                        [ vD
                                                        , pif isTerm (pI (pconstant stageTerminal)) (pI (pconstant stageActive))
                                                        , startD
                                                        , lenD
                                                        , nextFrontier
                                                        , pif
                                                            isTerm
                                                            (pconstant (PD.Constr 1 []))
                                                            (pconstrOf 0 [initialActiveHashData (pminInt # pconstant BF.maxBlobChunkBytes # (sourceLen - pasInt # nfBlD))])
                                                        ]
                                                _ -> perror
                                )
                                (pcon PNothing)
                            )
                            ( pif
                                (hSt #== pconstant Blake.stageReady)
                                ( pif
                                    (srcTag #== 0)
                                    ( pnonEmpty srcFields $ \sbD _ ->
                                        plet (pasByteStr # sbD) $ \srcBytes ->
                                          plet (pasInt # pat 1 (pconstrFields frontierD)) $ \fBl ->
                                            plet (activeChunkLen (pasInt # lenD) fBl) $ \chunkLen ->
                                              plet (chunkPrefixLen chunkLen) $ \prefLen ->
                                                plet (pasInt # hCuD) $ \hCu ->
                                                  plet (pminInt # pconstant blockBytes # (pasInt # hTotD - hCu)) $ \blkLen ->
                                                    plet (pminInt # hCu # prefLen) $ \prefStart ->
                                                      plet (pminInt # (hCu + blkLen) # prefLen) $ \prefEnd ->
                                                        plet (prefEnd - prefStart) $ \prefTake ->
                                                          pif
                                                            (plengthBS # srcBytes #== blkLen - prefTake)
                                                            ( plet
                                                                ( pif
                                                                    (prefTake #== 0)
                                                                    srcBytes
                                                                    (psliceBS # prefStart # prefTake # chunkPrefix chunkLen <> srcBytes)
                                                                )
                                                                $ \msgBlk ->
                                                                  pmatch (p256Step # hc # pconstrOf 0 [pB msgBlk]) $ \case
                                                                    PNothing -> pcon PNothing
                                                                    PJust nextHc ->
                                                                      pcon . PJust . pcon . PSourceBlobControl $
                                                                        consAll [vD, stD, startD, lenD, frontierD, pconstrOf 0 [ptoControlData nextHc]]
                                                            )
                                                            (pcon PNothing)
                                    )
                                    (pcon PNothing)
                                )
                                ( pif
                                    (srcTag #== 1)
                                    ( pmatch (p256Step # hc # pconstant (PD.Constr 1 [])) $ \case
                                        PNothing -> pcon PNothing
                                        PJust nextHc ->
                                          pcon . PJust . pcon . PSourceBlobControl $
                                            consAll [vD, stD, startD, lenD, frontierD, pconstrOf 0 [ptoControlData nextHc]]
                                    )
                                    (pcon PNothing)
                                )
                            )
                    _ -> perror
            )
            (pcon PNothing)
        _ -> perror
    )
    (pcon PNothing)

-- 9. finalize_v1 ------------------------------------------------------------------

-- | @finalize_v1(control)@.
pfinalize :: Term s (PSourceBlobControl :--> PMaybe PByteString)
pfinalize = phoistAcyclic $ plam $ \control ->
  pif
    (pcontrolIsWellFormed # control)
    ( pfieldsN 5 (pto control) $ \fs _ -> case fs of
        [_, stD, _, _, frontierD] ->
          pif (pasInt # stD #== pconstant stageTerminal) (BF.pfinalizeChecked # frontierD) (pcon PNothing)
        _ -> perror
    )
    (pcon PNothing)

-- 10. Shared scalar-control codecs (Bytes / Integer) ------------------------------

-- | Shared canonical CBOR encoder for 6-field scalar controls
-- (@[version, stage, source_start, source_length, metric, blob]@).
encodeScalarFields :: Term s (PBuiltinList PData) -> Term s PByteString
encodeScalarFields fields =
  pfieldsN 6 fields $ \fs _ -> case fs of
    [_, stD, startD, lenD, metricD, blobD] ->
      pconstant "\x86\x01"
        <> (pconsByte # (pasInt # stD) # (pnonNegField # startD))
        <> pcborUint # (pasInt # lenD)
        <> pcborUint # (pasInt # metricD)
        <> pconstr blobD
          ( \optTag optFields ->
              pif
                (optTag #== 1)
                (pconstant "\xd8\x7a\x80")
                ( pnonEmpty optFields $ \bD _ ->
                    pconstant "\xd8\x79\x9f" <> (pencodeControl # pfromSourceBlobData bD) <> pconstant "\xff"
                )
          )
    _ -> perror

-- | Shared unchecked @control_data_v1@ conversion for 6-field scalar controls.
scalarFieldsData :: Term s (PBuiltinList PData) -> Term s PData
scalarFieldsData fields =
  pfieldsN 6 fields $ \fs _ -> case fs of
    [_, stD, startD, lenD, metricD, blobD] ->
      plistData
        # consAll
          [ pconstant (PD.I version)
          , stD
          , startD
          , lenD
          , metricD
          , pconstr blobD $ \optTag optFields ->
              pif
                (optTag #== 1)
                (pconstant (PD.Constr 1 []))
                (pnonEmpty optFields $ \bD _ -> pconstrOf 0 [pcontrolData # pfromSourceBlobData bD])
          ]
    _ -> perror

-- | Shared @control_from_data_v1@ decoder for 6-field scalar controls.
scalarFieldsFromData :: (Term s (PBuiltinList PData) -> Term s a) -> Term s PData -> Term s a
scalarFieldsFromData finish d =
  pfieldsN 6 (pasList # d) $ \fs remFs ->
    pnoMore remFs $ case fs of
      [vD, stD, startD, lenD, metricD, blobD] ->
        finish $
          consAll
            [ vD
            , stD
            , startD
            , lenD
            , metricD
            , pconstr blobD $ \optTag optFields ->
                pcaseInt
                  optTag
                  [ pnonEmpty optFields $ \bD remOpt -> pnoMore remOpt (pconstrOf 0 [ptoSourceBlobData (pcontrolFromData # bD)])
                  , pnoMore optFields (pconstant (PD.Constr 1 []))
                  ]
            ]
      _ -> perror

{- | Shared canonical CBOR decoder for 6-field scalar controls.
Both @Bytes@ and @Integer@ use stages @0..3@ with @stageSyntax = 0@ and no blob
on @{0, measureStage}@ (@2@ for @Bytes@, @3@ for @Integer@).
-}
decodeScalarFields :: Integer -> (Term s (PBuiltinList PData) -> Term s a) -> Term s PByteString -> Term s a
decodeScalarFields measureStage finish bs =
  plet (plengthBS # bs) $ \len ->
    pguard (9 #<= len #&& psliceBS # 0 # 2 # bs #== pconstant "\x86\x01") $
      plet (pbyteAt bs 2) $ \st ->
        pguard (st #<= 3) $
          pmatch (preadCanonicalNonNeg # bs # len # 3) $ \(PCborNonNeg afterStart srcStart) ->
            pmatch (pheadAtMajor 0 bs afterStart) $ \case
              PCborHeadV1 afterLen srcLen ->
                pmatch (pheadAtMajor 0 bs afterLen) $ \case
                  PCborHeadV1 afterMetric metric ->
                    plet
                      ( pif
                          (st #== 0 #|| st #== pconstant measureStage)
                          ( pguard (afterMetric + 3 #== len #&& psliceBS # afterMetric # 3 # bs #== pconstant "\xd8\x7a\x80") $
                              pconstant (PD.Constr 1 [])
                          )
                          ( pguard
                              ( afterMetric + 4 #< len
                                  #&& psliceBS # afterMetric # 3 # bs #== pconstant "\xd8\x79\x9f"
                                  #&& pbyteAt bs (len - 1) #== 0xff
                              )
                              $ plet (psliceBS # (afterMetric + 3) # (len - afterMetric - 4) # bs)
                              $ \blobBytes ->
                                pconstrOf 0 [ptoSourceBlobData (pdecodeControl # blobBytes)]
                          )
                      )
                      $ \blobD ->
                        finish $
                          consAll [pconstant (PD.I version), pI st, pI srcStart, pI srcLen, pI metric, blobD]
                  PNoCborHeadV1 -> perror
              PNoCborHeadV1 -> perror
