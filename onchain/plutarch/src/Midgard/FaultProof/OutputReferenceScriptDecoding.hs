{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Port of the @output_reference_script_decoding@ fault-proof family (P072:
@lib/midgard/fraud-proofs/output-reference-script-decoding/rule.ak@ and all six
validators under @validators/fraud-proofs/output-reference-script-decoding/@):

* @fraud_proofs/output_reference_script_decoding/step_01.main@ ('outputReferenceScriptDecodingStep01')
* @fraud_proofs/output_reference_script_decoding/step_02.main@ ('outputReferenceScriptDecodingStep02')
* @fraud_proofs/output_reference_script_decoding/step_03.main@ ('outputReferenceScriptDecodingStep03')
* @fraud_proofs/output_reference_script_decoding/step_04.main@ ('outputReferenceScriptDecodingStep04')
* @fraud_proofs/output_reference_script_decoding/step_05.main@ ('outputReferenceScriptDecodingStep05')
* @fraud_proofs/output_reference_script_decoding/step_06.main@ ('outputReferenceScriptDecodingStep06')

Off-chain decoder audit: @demo/midgard-fault-proofs/src/output-reference-script-decoding/@
decodes only step datums, never spend redeemers. All six validators enforce D2
same-name sibling-thread uniqueness via 'Midgard.FaultProof.Step' /
'Midgard.FaultProof.Thread.pthreadInput'.
-}
module Midgard.FaultProof.OutputReferenceScriptDecoding (
  -- * Rule constants & helpers
  outputsFieldIdx,
  maxOutputBytes,
  outputScanning,
  outputCanonical,
  outputNonCanonical,
  resultPending,
  resultNoFault,
  resultMalformed,
  resultNodeLimit,
  resultDepthLimit,
  resultPlutusRefusedBase,
  itemKind,
  resultUnreachableClass,
  outputChunkBytes,
  absentOutputCommitment,
  pbindOutputV1,
  pcheckpointV1,
  pscanStateIsAuthenticV1,

  -- * Validators
  outputReferenceScriptDecodingStep01,
  outputReferenceScriptDecodingStep02,
  outputReferenceScriptDecodingStep03,
  outputReferenceScriptDecodingStep04,
  outputReferenceScriptDecodingStep05,
  outputReferenceScriptDecodingStep06,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (..),
  outputsFieldIndex,
  popenedCertifiedFieldItem,
  popenedCertifiedFieldItemCount,
 )
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase)
import Midgard.FaultProof.NativeScriptDecoding.Engine (
  PScanOutcomeV1 (..),
  pauthenticatedItemWindowV1,
  pbudgetedScanV1,
  pencodeDefiniteBytes,
  pserialiseInt,
  refusalClassDepthLimit,
  refusalClassMalformed,
  refusalClassNodeLimit,
 )
import Midgard.FaultProof.Step (Move (..), finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  pencodeVerdictSubjectV1,
  popenedRejectionReasonV1,
  pterminalContradictionV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Cbor.BoundedItem (pfromBytes)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pcaseInt,
  pat,
  pats,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Scan (
  PScanControl,
  pcontrolIsWellFormed,
  pfinishWellFormed,
  pfromControlData,
  pinitialControl,
  pstepWellFormed,
  pterminalIsExactWellFormed,
  ptoControlData,
  stageOptionalField,
 )
import Midgard.Lib.NativeScript.Scan (
  PStructureControlV1 (..),
  PVersionedScriptHeaderV1 (..),
  pdecodeStructureControlV1,
  pencodeStructureControlV1,
  pinitialStructureControlV1,
  pstructureTerminalIsExactV1,
  pversionedScriptHeaderV1,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Record (pitemRecordClass, precordAt)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants -------------------------------------------------------------------

outputsFieldIdx, maxOutputBytes, outputChunkBytes :: Integer
outputsFieldIdx = outputsFieldIndex
maxOutputBytes = 16_384
outputChunkBytes = 4_095

outputScanning, outputCanonical, outputNonCanonical :: Integer
outputScanning = 0
outputCanonical = 1
outputNonCanonical = 2

resultPending, resultNoFault :: Integer
resultPending = -1
resultNoFault = -2

resultMalformed, resultNodeLimit, resultDepthLimit :: Integer
resultMalformed = 0
resultNodeLimit = 1
resultDepthLimit = 2

resultPlutusRefusedBase, itemKind, resultUnreachableClass :: Integer
resultPlutusRefusedBase = 100
itemKind = 1
resultUnreachableClass = resultPlutusRefusedBase

checkpointDomain :: ByteString
checkpointDomain = "midgard/fraud-proofs/output-reference-script-decoding/checkpoint-v1"

-- | @bounded_item_v1.from_bytes(2, 0, #"")@, precomputed at compile time.
absentOutputCommitment :: ByteString
absentOutputCommitment =
  "\x6f\xa9\x59\x8e\x68\x43\x64\xb8\xd4\x5b\xac\x8a\x81\x2f\xdd\x84\x06\xd3\xe6\xb2\x99\x4c\x7a\x97\x73\xf9\xdf\x3e\xd5\xd4\x77\x40"

-- Rule helpers ----------------------------------------------------------------

pclassIsFault :: Term s PInteger -> Term s PBool
pclassIsFault cls =
  (pconstant resultMalformed #<= cls #&& cls #<= pconstant resultDepthLimit)
    #|| pconstant resultPlutusRefusedBase #< cls

pminInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminInt a b = plet a $ \x -> plet b $ \y -> pif (x #< y) x y

-- | @output_reference_script_decoding/rule.bind_output_v1@.
pbindOutputV1 :: Term s PData -> Term s PInteger -> Term s PData
pbindOutputV1 subject outIdx =
  plet
    ( pif
        (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
        ( pconstr (popenedRejectionReasonV1 # subject) $ \tag fs ->
            pif
              (26 #<= tag #&& tag #<= 28)
              (pguard (pasInt # pat 0 fs #== outIdx) (tag - 26))
              ( pif
                  (tag #== 48)
                  ( pfieldsN 3 fs $ \case
                      [kindD, actualD, clsD] -> \_ ->
                        plet (pasInt # clsD) $ \cls ->
                          pif
                            (pasInt # kindD #== pconstant itemKind)
                            ( pguard (pasInt # actualD #== outIdx) $
                                pif (1 #<= cls) (pconstant resultPlutusRefusedBase + cls) (pconstant resultUnreachableClass)
                            )
                            (pguard (0 #<= outIdx #&& pinvert (pleafAdmitsPhase subject (pconstant True) 8)) (pconstant resultPending))
                      _ -> \_ -> perror
                  )
                  (pguard (0 #<= outIdx #&& pinvert (pleafAdmitsPhase subject (pconstant True) 8)) (pconstant resultPending))
              )
        )
        (pguard (0 #<= outIdx) (pconstant resultPending))
    )
    $ \accusedClass ->
      pconstrOf 0 [subject, pI outIdx, pI accusedClass]

poutputChunkHashes :: Term s (PByteString :--> PInteger :--> PBuiltinList PData)
poutputChunkHashes = plam $ \item total ->
  ( pfix $ \self -> plam $ \off ->
      pif
        (total #<= off)
        (pcon PNil)
        ( plet (pminInt (pconstant outputChunkBytes) (total - off)) $ \len ->
            pconsBuiltin
              # pB (pblake2b_256 # (psliceBS # off # len # item))
              # (self # (off + len))
        )
  )
    # 0

-- | @output_reference_script_decoding/rule.initial_output_scan_v1@.
pinitialOutputScanV1 :: Term s PData -> Term s PByteString -> Term s PData
pinitialOutputScanV1 bound item =
  plet (plengthBS # item) $ \itemLen ->
    pguard (0 #< itemLen #&& itemLen #<= pconstant maxOutputBytes) $
      pconstrOf
        0
        [ bound
        , pI itemLen
        , pB (pblake2b_256 # item)
        , plistData # (poutputChunkHashes # item # itemLen)
        , ptoControlData pinitialControl
        , pI (pconstant outputScanning)
        ]

-- | Single-pass check that @hashes@ has exact length @expected@ and every element is 32 bytes.
pchunkHashesValid :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pchunkHashesValid = pfix $ \self -> plam $ \remCount xs ->
  pcaseList
    xs
    (remCount #== 0)
    ( \h rest ->
        0 #< remCount #&& plengthBS # (pasByteStr # h) #== 32 #&& self # (remCount - 1) # rest
    )

-- | @output_reference_script_decoding/rule.output_state_is_authentic_v1@ over unpacked fields.
poutputFieldsAuthentic ::
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PScanControl ->
  Term s PInteger ->
  Term s PBool
poutputFieldsAuthentic itemLen itemHash chunkHashes ctrl outcome =
  0 #< itemLen
    #&& itemLen #<= pconstant maxOutputBytes
    #&& plengthBS # itemHash #== 32
    #&& pchunkHashesValid # (pquot # (itemLen + pconstant (outputChunkBytes - 1)) # pconstant outputChunkBytes) # chunkHashes
    #&& pcontrolIsWellFormed # ctrl
    #&& pconstant outputScanning #<= outcome
    #&& outcome #<= pconstant outputNonCanonical

-- | @output_reference_script_decoding/rule.checkpoint_v1@.
pcheckpointV1 :: Term s (PData :--> PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString)
pcheckpointV1 = plam $ \bound totalLen itemComm ctrlCbor nextHash ->
  plet pserialiseInt $ \serInt ->
    plet pencodeDefiniteBytes $ \encBs ->
      pfieldsN 3 (pconstrFields bound) $ \case
        [subject, outIdxD, accusedD] -> \_ ->
          pblake2b_256
            # ( pconstant checkpointDomain
                  <> pencodeVerdictSubjectV1 # subject
                  <> serInt # (pasInt # outIdxD)
                  <> serInt # (pasInt # accusedD)
                  <> serInt # totalLen
                  <> encBs # itemComm
                  <> encBs # ctrlCbor
                  <> encBs # nextHash
              )
        _ -> \_ -> perror

pscanStateWith ::
  Term s (PData :--> PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString) ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData
pscanStateWith chkFn bound totalLen itemComm ctrlCbor nextHash resCls =
  pconstrOf
    0
    [ bound
    , pI totalLen
    , pB itemComm
    , pB ctrlCbor
    , pB nextHash
    , pB (chkFn # bound # totalLen # itemComm # ctrlCbor # nextHash)
    , pI resCls
    ]

-- | @output_reference_script_decoding/rule.scan_state_is_authentic_v1@.
pscanStateIsAuthenticV1 :: Term s (PData :--> PBool)
pscanStateIsAuthenticV1 = plam $ \st ->
  pfieldsN 7 (pconstrFields st) $ \case
    [bound, totalLenD, itemCommD, ctrlCborD, nextHashD, chkD, _] -> \_ ->
      plet (pasInt # totalLenD) $ \totalLen ->
        plet (pasByteStr # itemCommD) $ \itemComm ->
          plet (pasByteStr # nextHashD) $ \nextHash ->
            0 #<= totalLen
              #&& plengthBS # itemComm #== 32
              #&& plengthBS # nextHash #== 28
              #&& pasByteStr # chkD #== pcheckpointV1 # bound # totalLen # itemComm # (pasByteStr # ctrlCborD) # nextHash
    _ -> \_ -> perror

pmappedRefusalClassV1 :: Term s PInteger -> Term s PInteger
pmappedRefusalClassV1 scanCls =
  pif
    (scanCls #== pconstant refusalClassMalformed)
    (pconstant resultMalformed)
    ( pif
        (scanCls #== pconstant refusalClassNodeLimit)
        (pconstant resultNodeLimit)
        (pguard (scanCls #== pconstant refusalClassDepthLimit) (pconstant resultDepthLimit))
    )

-- | Drop @n@ elements from a list (for small @chunk_index <= 4@) and hand head & tail to @k@.
patTail :: Term s PInteger -> Term s (PBuiltinList PData) -> (Term s PData -> Term s (PBuiltinList PData) -> Term s r) -> Term s r
patTail idx xs k =
  ( pfix $ \self -> plam $ \n ys ->
      pcaseList ys perror $ \y rest ->
        pif (n #== 0) (k y rest) (self # (n - 1) # rest)
  )
    # idx
    # xs

-- | @output_reference_script_decoding/rule.terminal_contradiction_v1@.
porsdTerminalContradictionV1 :: Term s PData -> Term s PBool
porsdTerminalContradictionV1 st =
  pguard (pscanStateIsAuthenticV1 # st) $
    pats [0, 6] (pconstrFields st) $ \case
      [bound, resClsD] ->
        plet (pasInt # resClsD) $ \resCls ->
          pguard (resCls #/= pconstant resultPending) $
            pats [0, 2] (pconstrFields bound) $ \case
              [subject, accusedD] ->
                pif
                  (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
                  ( plet (pasInt # accusedD) $ \accused ->
                      pif
                        (accused #== pconstant resultPending)
                        (pclassIsFault resCls #&& pinvert (pleafAdmitsPhase subject (pconstant True) 8))
                        (resCls #/= accused)
                  )
                  (pterminalContradictionV1 # subject # pclassIsFault resCls)
              _ -> perror
      _ -> perror

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/output_reference_script_decoding/step_01.main@.

Parameters: @step_02_hash@, @computation_thread_policy@, @hub_oracle@.
-}
outputReferenceScriptDecodingStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
outputReferenceScriptDecodingStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  psubjectStep01
    env
    False
    step02Hash
    threadPolicy
    hub
    ( \ss ->
        plet (pasInt # pat 0 ss.ssExtraArgs) $ \outIdx ->
          pbindOutputV1 ss.ssSubject outIdx
    )
    ctx

{- | @fraud_proofs/output_reference_script_decoding/step_02.main@.

Parameters: @step_03_hash@, @step_06_hash@, @computation_thread_policy@,
@certificate_policy@, @grammar_certificate_policy@.
-}
outputReferenceScriptDecodingStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
outputReferenceScriptDecodingStep02 = plam $ \step03HashD step06HashD threadPolicy certPolD gramPolD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ argsAfter bound move ->
        pfieldsN 3 argsAfter $ \case
          [opening, coordAbsentD, grammarRefOptD] -> \_ ->
            pats [0, 1] (pconstrFields bound) $ \case
              [subject, outIdxD] ->
                pats [1, 2, 3] (pconstrFields subject) $ \case
                  [dirD, srcKindD, txIdD] ->
                    plet (pasInt # outIdxD) $ \outIdx ->
                      plet (pasList # move.field txReferenceInputs) $ \refs ->
                        plet (pasByteStr # certPolD) $ \certPol ->
                          plet (pasByteStr # gramPolD) $ \gramPol ->
                            plet
                              ( pdelay $
                                  plet (pasByteStr # step06HashD) $ \step06Hash ->
                                    move.nextHash #== step06Hash
                                      #&& move.nextState
                                        #== pscanStateWith pcheckpointV1 bound 0 (pconstant absentOutputCommitment) (pconstant "") step06Hash (pconstant resultNoFault)
                              )
                              $ \routeNoFault ->
                                let anchor = BodyAnchor (pasByteStr # txIdD) (pasInt # srcKindD)
                                 in pif
                                      (pfromBoolData # coordAbsentD)
                                      ( pguard
                                          ( outIdx #< 0
                                              #|| popenedCertifiedFieldItemCount opening anchor (pconstant outputsFieldIdx) grammarRefOptD refs certPol gramPol #<= outIdx
                                          )
                                          (pforce routeNoFault)
                                      )
                                      ( plet (popenedCertifiedFieldItem opening anchor (pconstant outputsFieldIdx) outIdx grammarRefOptD refs certPol gramPol) $ \item ->
                                          plet (plengthBS # item) $ \itemLen ->
                                            pif
                                              ( (itemLen #== 0 #|| pconstant maxOutputBytes #< itemLen)
                                                  #&& pasInt # dirD #== pconstant directionWrongfulRejection
                                              )
                                              (pforce routeNoFault)
                                              ( move.nextHash #== pasByteStr # step03HashD
                                                  #&& move.nextState #== pinitialOutputScanV1 bound item
                                              )
                                      )
                  _ -> perror
              _ -> perror
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/output_reference_script_decoding/step_03.main@.

Parameters: @step_04_hash@, @computation_thread_policy@.
-}
outputReferenceScriptDecodingStep03 :: Term s (PData :--> PData :--> PData :--> PUnit)
outputReferenceScriptDecodingStep03 = plam $ \step04HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ argsAfter st move ->
        plet (pasByteStr # step04HashD) $ \step04Hash ->
          pfieldsN 6 (pconstrFields st) $ \case
            [boundD, itemLenD, itemHashD, chunkHashesD, ctrlD, outcomeD] -> \_ ->
              plet (pasInt # itemLenD) $ \itemLen ->
                plet (pasByteStr # itemHashD) $ \itemHash ->
                  plet (pasList # chunkHashesD) $ \chunkHashes ->
                    plet (pfromControlData ctrlD) $ \ctrl ->
                      plet (pasInt # outcomeD) $ \outcome ->
                        pguard (outcome #== pconstant outputScanning #&& poutputFieldsAuthentic itemLen itemHash chunkHashes ctrl outcome) $
                          pats [1, 2] (pto ctrl) $ \case
                            [stageD, cursorD] ->
                              plet (pasInt # stageD) $ \stage ->
                                plet (pasInt # cursorD) $ \cursor ->
                                  plet
                                    ( pif
                                        (stage #== pconstant stageOptionalField #&& cursor #== itemLen)
                                        (pfinishWellFormed # ctrl # itemLen)
                                        ( pif
                                            (cursor #< itemLen)
                                            ( plet (pasByteStr # pat 0 argsAfter) $ \window ->
                                                plet (pquot # cursor # pconstant outputChunkBytes) $ \chunkIdx ->
                                                  plet (prem # cursor # pconstant outputChunkBytes) $ \chunkOff ->
                                                    plet (cursor - chunkOff) $ \chunkStart ->
                                                      plet (pminInt (pconstant outputChunkBytes) (itemLen - chunkStart)) $ \curLen ->
                                                        patTail chunkIdx chunkHashes $ \curHashD afterCur ->
                                                          pguard (pblake2b_256 # (psliceBS # 0 # curLen # window) #== pasByteStr # curHashD) $
                                                            plet (pminInt (pconstant outputChunkBytes) (itemLen - chunkStart - curLen)) $ \nextLen ->
                                                              plet (stage #<= pconstant stageOptionalField #&& 0 #< nextLen) $ \needNext ->
                                                                plet (pif needNext (curLen + nextLen) curLen) $ \winLen ->
                                                                  pguard
                                                                    ( plengthBS # window #== winLen
                                                                        #&& pif
                                                                          needNext
                                                                          ( pcaseList afterCur perror $ \nextHashD _ ->
                                                                              pblake2b_256 # (psliceBS # curLen # nextLen # window) #== pasByteStr # nextHashD
                                                                          )
                                                                          (pconstant True)
                                                                    )
                                                                    (pstepWellFormed # ctrl # itemLen # window # chunkOff)
                                            )
                                            (pcon PNothing)
                                        )
                                    )
                                    $ \mNext ->
                                      pmatch mNext $ \case
                                        PNothing ->
                                          pguard (pasInt # pat 1 (pconstrFields (pat 0 (pconstrFields boundD))) #== pconstant directionWrongfulRejection) $
                                            move.nextHash #== step04Hash
                                              #&& move.nextState
                                                #== pconstrOf 0 [boundD, itemLenD, itemHashD, chunkHashesD, ctrlD, pI (pconstant outputNonCanonical)]
                                        PJust nextCtrl ->
                                          plet (pterminalIsExactWellFormed # nextCtrl # itemLen) $ \isCanon ->
                                            plet (pif isCanon step04Hash move.thread.ownHash) $ \expectedHash ->
                                              plet (pif isCanon (pconstant outputCanonical) (pconstant outputScanning)) $ \nextOutcome ->
                                                move.nextHash #== expectedHash
                                                  #&& move.nextState
                                                    #== pconstrOf 0 [boundD, itemLenD, itemHashD, chunkHashesD, ptoControlData nextCtrl, pI nextOutcome]
                            _ -> perror
            _ -> \_ -> perror
      )
      ctx

{- | @fraud_proofs/output_reference_script_decoding/step_04.main@.

Parameters: @step_05_hash@, @computation_thread_policy@, @certificate_policy@,
@script_decode_policy@, @grammar_certificate_policy@.
-}
outputReferenceScriptDecodingStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
outputReferenceScriptDecodingStep04 = plam $ \step05HashD threadPolicy certPolD decodePolD gramPolD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ argsAfter st move ->
        plet (pasByteStr # step05HashD) $ \step05Hash ->
          plet pcheckpointV1 $ \chkFn ->
            pfieldsN 3 argsAfter $ \case
              [opening, recordRefIdxD, grammarRefOptD] -> \_ ->
                pfieldsN 6 (pconstrFields st) $ \case
                  [boundD, itemLenD, itemHashD, chunkHashesD, ctrlD, outcomeD] -> \_ ->
                    plet (pasInt # itemLenD) $ \itemLen ->
                      plet (pasByteStr # itemHashD) $ \itemHash ->
                        plet (pfromControlData ctrlD) $ \ctrl ->
                          plet (pasInt # outcomeD) $ \outcome ->
                            pguard (poutputFieldsAuthentic itemLen itemHash (pasList # chunkHashesD) ctrl outcome) $
                              pats [0, 1] (pconstrFields boundD) $ \case
                                [subject, outIdxD] ->
                                  pif
                                    (outcome #== pconstant outputNonCanonical)
                                    ( pguard (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection) $
                                        move.nextHash #== step05Hash
                                          #&& move.nextState
                                            #== pscanStateWith chkFn boundD 0 (pconstant absentOutputCommitment) (pconstant "") step05Hash (pconstant resultNoFault)
                                    )
                                    ( pguard (outcome #== pconstant outputCanonical) $
                                        pats [2, 3] (pconstrFields subject) $ \case
                                          [srcKindD, txIdD] ->
                                            plet (pasInt # outIdxD) $ \outIdx ->
                                              plet (pasList # move.field txReferenceInputs) $ \refs ->
                                                plet
                                                  ( popenedCertifiedFieldItem
                                                      opening
                                                      (BodyAnchor (pasByteStr # txIdD) (pasInt # srcKindD))
                                                      (pconstant outputsFieldIdx)
                                                      outIdx
                                                      grammarRefOptD
                                                      refs
                                                      (pasByteStr # certPolD)
                                                      (pasByteStr # gramPolD)
                                                  )
                                                  $ \outputItem ->
                                                    pguard (plengthBS # outputItem #== itemLen #&& pblake2b_256 # outputItem #== itemHash) $
                                                      plet (pasInt # recordRefIdxD) $ \recordRefIdx ->
                                                        pats [19, 20] (pto ctrl) $ \case
                                                          [refLangD, refItemOffD] ->
                                                            let expected =
                                                                  pif
                                                                    (pasInt # refLangD #== -1)
                                                                    ( pguard (recordRefIdx #< 0) $
                                                                        pscanStateWith
                                                                          chkFn
                                                                          boundD
                                                                          0
                                                                          (pfromBytes # pconstant outputsFieldIdx # outIdx # pconstant "")
                                                                          (pconstant "")
                                                                          step05Hash
                                                                          (pconstant resultNoFault)
                                                                    )
                                                                    ( plet (pasInt # refItemOffD) $ \refOff ->
                                                                        pguard (0 #<= refOff #&& refOff #< itemLen) $
                                                                          plet (itemLen - refOff) $ \totalLen ->
                                                                            plet (psliceBS # refOff # totalLen # outputItem) $ \item ->
                                                                              plet (pfromBytes # pconstant outputsFieldIdx # outIdx # item) $ \comm ->
                                                                                pmatch (pversionedScriptHeaderV1 # item # totalLen) $ \case
                                                                                  PNothing ->
                                                                                    pguard (recordRefIdx #< 0) $
                                                                                      pscanStateWith chkFn boundD totalLen comm (pconstant "") step05Hash (pconstant resultMalformed)
                                                                                  PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 lang payOff payLen) ->
                                                                                    pif
                                                                                      (lang #/= 0)
                                                                                      ( precordAt refs recordRefIdx (pasByteStr # decodePolD) perror $ \rec ->
                                                                                          plet (pitemRecordClass item payOff lang rec) $ \cls ->
                                                                                            pscanStateWith
                                                                                              chkFn
                                                                                              boundD
                                                                                              totalLen
                                                                                              comm
                                                                                              (pconstant "")
                                                                                              step05Hash
                                                                                              (pif (cls #== 0) (pconstant resultNoFault) (pconstant resultPlutusRefusedBase + cls))
                                                                                      )
                                                                                      ( pguard (recordRefIdx #< 0) $
                                                                                          pif
                                                                                            (payLen #== 0)
                                                                                            (pscanStateWith chkFn boundD totalLen comm (pconstant "") step05Hash (pconstant resultMalformed))
                                                                                            ( pscanStateWith
                                                                                                chkFn
                                                                                                boundD
                                                                                                totalLen
                                                                                                comm
                                                                                                (pencodeStructureControlV1 # (pinitialStructureControlV1 # payOff # payLen))
                                                                                                step05Hash
                                                                                                (pconstant resultPending)
                                                                                            )
                                                                                      )
                                                                    )
                                                             in move.nextHash #== step05Hash #&& move.nextState #== expected
                                                          _ -> perror
                                          _ -> perror
                                    )
                                _ -> perror
                  _ -> \_ -> perror
              _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/output_reference_script_decoding/step_05.main@.

Parameters: @step_06_hash@, @computation_thread_policy@.
-}
outputReferenceScriptDecodingStep05 :: Term s (PData :--> PData :--> PData :--> PUnit)
outputReferenceScriptDecodingStep05 = plam $ \step06HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ argsAfter st move ->
        plet (pasByteStr # step06HashD) $ \step06Hash ->
          plet pcheckpointV1 $ \chkFn ->
            pfieldsN 5 argsAfter $ \case
              [ctrlCborD, chunkProofOptD, nextChunkProofOptD, framesD, stepBudgetD] -> \_ ->
                pfieldsN 7 (pconstrFields st) $ \case
                  [bound, totalLenD, itemCommD, stCtrlCborD, nextExpHashD, stChkD, resClsD] -> \_ ->
                    plet (pasInt # totalLenD) $ \totalLen ->
                      plet (pasByteStr # itemCommD) $ \itemComm ->
                        plet (pasByteStr # stCtrlCborD) $ \stCtrlCbor ->
                          plet (pasByteStr # nextExpHashD) $ \nextExpHash ->
                            plet (pasByteStr # stChkD) $ \stChk ->
                              plet (pasInt # resClsD) $ \resCls ->
                                pguard
                                  ( 0 #<= totalLen
                                      #&& plengthBS # itemComm #== 32
                                      #&& plengthBS # nextExpHash #== 28
                                      #&& stChk #== chkFn # bound # totalLen # itemComm # stCtrlCbor # nextExpHash
                                      #&& nextExpHash #== move.thread.ownHash
                                  )
                                  $ let closeWith cls =
                                          pguard (cls #== pconstant resultNoFault #|| pclassIsFault cls) $
                                            pguard (move.nextHash #== step06Hash) $
                                              pscanStateWith chkFn bound totalLen itemComm stCtrlCbor step06Hash cls
                                        expected =
                                          pif
                                            (resCls #/= pconstant resultPending)
                                            ( pguard
                                                ( pasByteStr # ctrlCborD #== pconstant ""
                                                    #&& pisNone # chunkProofOptD
                                                    #&& pisNone # nextChunkProofOptD
                                                    #&& pisEmpty (pasList # framesD)
                                                    #&& pasInt # stepBudgetD #== 0
                                                )
                                                (closeWith resCls)
                                            )
                                            ( plet (pasInt # stepBudgetD) $ \budget ->
                                                plet (pasByteStr # ctrlCborD) $ \ctrlCbor ->
                                                  pguard (0 #< budget #&& ctrlCbor #== stCtrlCbor) $
                                                    plet (pdecodeStructureControlV1 # ctrlCbor) $ \ctrl ->
                                                      plet
                                                        ( pconstr chunkProofOptD $ \cTag cFs ->
                                                            pcaseInt
                                                              cTag
                                                              [ pmatch ctrl $ \(PStructureControlV1 _ _ _ cursor _ _ _ _) ->
                                                                  plet (pasInt # pat 1 (pconstrFields bound)) $ \outIdx ->
                                                                    pcon
                                                                      ( PJust
                                                                          ( pauthenticatedItemWindowV1
                                                                              # pconstant outputsFieldIdx
                                                                              # outIdx
                                                                              # totalLen
                                                                              # itemComm
                                                                              # cursor
                                                                              # pat 0 cFs
                                                                              # nextChunkProofOptD
                                                                          )
                                                                      )
                                                              , pguard (pisNone # nextChunkProofOptD) (pcon PNothing)
                                                              ]
                                                        )
                                                        $ \mWin ->
                                                          pmatch (pbudgetedScanV1 # ctrl # mWin # (pasList # framesD) # budget) $ \case
                                                            PScanRefused refCls -> closeWith (pmappedRefusalClassV1 refCls)
                                                            PScanAdvanced nextCtrl ->
                                                              pif
                                                                (pstructureTerminalIsExactV1 # nextCtrl)
                                                                (closeWith (pconstant resultNoFault))
                                                                ( pguard (move.nextHash #== move.thread.ownHash) $
                                                                    plet (pencodeStructureControlV1 # nextCtrl) $ \nextCtrlCbor ->
                                                                      plet (chkFn # bound # totalLen # itemComm # nextCtrlCbor # move.thread.ownHash) $ \advChk ->
                                                                        pguard (pinvert (advChk #== stChk)) $
                                                                          pconstrOf
                                                                            0
                                                                            [ bound
                                                                            , totalLenD
                                                                            , itemCommD
                                                                            , pB nextCtrlCbor
                                                                            , pB move.thread.ownHash
                                                                            , pB advChk
                                                                            , resClsD
                                                                            ]
                                                                )
                                            )
                                     in move.nextState #== expected
                  _ -> \_ -> perror
              _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/output_reference_script_decoding/step_06.main@.

Parameters in blueprint order: @fraud_proof_policy@, @fraud_proof_address@,
@computation_thread_policy@.
-}
outputReferenceScriptDecodingStep06 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
outputReferenceScriptDecodingStep06 =
  finalizer $ \thread ->
    pconstr thread.state (\opt optFs -> pguard (opt #== 0) (porsdTerminalContradictionV1 (pat 0 optFs)))
