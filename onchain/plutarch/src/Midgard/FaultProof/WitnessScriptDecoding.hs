{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Port of the @witness_script_decoding@ fault-proof family (P071:
@lib/midgard/fraud-proofs/witness-script-decoding/rule.ak@ and all four
validators under @validators/fraud-proofs/witness-script-decoding/@):

* @fraud_proofs/witness_script_decoding/step_01.main@ ('witnessScriptDecodingStep01')
* @fraud_proofs/witness_script_decoding/step_02.main@ ('witnessScriptDecodingStep02')
* @fraud_proofs/witness_script_decoding/step_03.main@ ('witnessScriptDecodingStep03')
* @fraud_proofs/witness_script_decoding/step_04.main@ ('witnessScriptDecodingStep04')

Off-chain decoder audit: @demo/midgard-fault-proofs/src/witness-script-decoding/@
decodes only step datums (@Step02..Step04DatumSchema@), never spend redeemers.
All four validators enforce D2 same-name sibling-thread uniqueness via
'Midgard.FaultProof.Step' / 'Midgard.FaultProof.Thread.pthreadInput'.
-}
module Midgard.FaultProof.WitnessScriptDecoding (
  -- * Rule constants & helpers
  fieldIndex,
  resultPending,
  resultNoFault,
  resultHeaderMalformed,
  resultNativeMalformed,
  resultNodeLimit,
  resultDepthLimit,
  resultPlutusRefusedBase,
  itemKind,
  resultUnreachableClass,
  absentItemCommitment,
  pbindSubjectV1,
  pcheckpointV1,
  pstateIsAuthenticV1,
  pterminalContradictionV1,

  -- * Validators
  witnessScriptDecodingStep01,
  witnessScriptDecodingStep02,
  witnessScriptDecodingStep03,
  witnessScriptDecodingStep04,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (..),
  popenedCertifiedFieldItem,
  popenedCertifiedFieldItemCount,
  scriptWitnessesFieldIndex,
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
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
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
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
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
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Record (pitemRecordClass, precordAt)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants -------------------------------------------------------------------

fieldIndex :: Integer
fieldIndex = scriptWitnessesFieldIndex

resultPending, resultNoFault :: Integer
resultPending = -1
resultNoFault = -2

resultHeaderMalformed, resultNativeMalformed, resultNodeLimit, resultDepthLimit :: Integer
resultHeaderMalformed = 0
resultNativeMalformed = 1
resultNodeLimit = 2
resultDepthLimit = 3

resultPlutusRefusedBase, itemKind, outputItemKind, resultUnreachableClass :: Integer
resultPlutusRefusedBase = 100
itemKind = 0
outputItemKind = 1
resultUnreachableClass = resultPlutusRefusedBase

checkpointDomain :: ByteString
checkpointDomain = "midgard/fraud-proofs/witness-script-decoding/checkpoint-v1"

-- | @bounded_item_v1.from_bytes(6, 0, #"")@, precomputed at compile time.
absentItemCommitment :: ByteString
absentItemCommitment =
  "\x02\x36\x3f\x0b\xfa\x14\xb1\x48\x78\x4c\x6b\xd6\xee\x83\xec\x40\x1a\x96\x45\xec\x8e\x02\x36\x2a\xc8\x51\x0f\x4e\x09\x33\x31\x6b"

-- Rule helpers ----------------------------------------------------------------

pclassIsFault :: Term s PInteger -> Term s PBool
pclassIsFault cls =
  (pconstant resultHeaderMalformed #<= cls #&& cls #<= pconstant resultDepthLimit)
    #|| pconstant resultPlutusRefusedBase #< cls

-- | @witness_script_decoding/rule.bind_subject_v1@.
pbindSubjectV1 :: Term s PData -> Term s PByteString -> Term s PInteger -> Term s PData
pbindSubjectV1 subject witnessSetHash scriptIdx =
  pguard (plengthBS # witnessSetHash #== 32) $
    plet
      ( pif
          (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
          ( pconstr (popenedRejectionReasonV1 # subject) $ \tag fs ->
              pif
                (9 #<= tag #&& tag #<= 12)
                (pguard (pasInt # pat 0 fs #== scriptIdx) (tag - 9))
                ( pif
                    (tag #== 48)
                    ( pfieldsN 3 fs $ \case
                        [kindD, actualD, clsD] -> \_ ->
                          plet (pasInt # kindD) $ \kind ->
                            pif
                              (kind #== pconstant outputItemKind)
                              (pguard (0 #<= scriptIdx) (pconstant resultPending))
                              ( plet (pasInt # clsD) $ \cls ->
                                  pguard (pasInt # actualD #== scriptIdx) $
                                    pif
                                      (kind #== pconstant itemKind #&& 1 #<= cls)
                                      (pconstant resultPlutusRefusedBase + cls)
                                      (pconstant resultUnreachableClass)
                              )
                        _ -> \_ -> perror
                    )
                    (pguard (0 #<= scriptIdx) (pconstant resultPending))
                )
          )
          (pguard (0 #<= scriptIdx) (pconstant resultPending))
      )
      $ \accusedClass ->
        pconstrOf 0 [subject, pB witnessSetHash, pI scriptIdx, pI accusedClass]

-- | @witness_script_decoding/rule.checkpoint_v1@.
pcheckpointV1 :: Term s (PData :--> PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString)
pcheckpointV1 = plam $ \bound totalLen itemComm ctrlCbor nextHash ->
  plet pserialiseInt $ \serInt ->
    plet pencodeDefiniteBytes $ \encBs ->
      pats [0, 2] (pconstrFields bound) $ \case
        [subject, scriptIdxD] ->
          pblake2b_256
            # ( pconstant checkpointDomain
                  <> pencodeVerdictSubjectV1 # subject
                  <> serInt # (pasInt # scriptIdxD)
                  <> serInt # totalLen
                  <> encBs # itemComm
                  <> encBs # ctrlCbor
                  <> encBs # nextHash
              )
        _ -> perror

pstateWith ::
  Term s (PData :--> PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString) ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData
pstateWith chkFn bound totalLen itemComm ctrlCbor nextHash resCls =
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

{- | @witness_script_decoding/rule.authenticate_item_v1@, calling
'pversionedScriptHeaderV1' once and checking @record_reference_input_index < 0@
directly on non-Plutus branches (equivalent to Aiken's @expect None = record@).
-}
pauthenticateItemV1 ::
  Term s (PData :--> PInteger :--> PByteString :--> PByteString :--> PByteString :--> PByteString) ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData
pauthenticateItemV1 chkFn bound scriptIdx item scanHash refs recordRefIdx decodePol =
  plet (plengthBS # item) $ \totalLen ->
    plet (pfromBytes # pconstant fieldIndex # scriptIdx # item) $ \itemComm ->
      pmatch (pversionedScriptHeaderV1 # item # totalLen) $ \case
        PNothing ->
          pguard (recordRefIdx #< 0) $
            pstateWith chkFn bound totalLen itemComm (pconstant "") scanHash (pconstant resultHeaderMalformed)
        PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 lang payOff payLen) ->
          pif
            (lang #/= 0)
            ( precordAt refs recordRefIdx decodePol perror $ \rec ->
                plet (pitemRecordClass item payOff lang rec) $ \cls ->
                  pstateWith
                    chkFn
                    bound
                    totalLen
                    itemComm
                    (pconstant "")
                    scanHash
                    (pif (cls #== 0) (pconstant resultNoFault) (pconstant resultPlutusRefusedBase + cls))
            )
            ( pguard (recordRefIdx #< 0) $
                pif
                  (payLen #== 0)
                  (pstateWith chkFn bound totalLen itemComm (pconstant "") scanHash (pconstant resultNativeMalformed))
                  ( pstateWith
                      chkFn
                      bound
                      totalLen
                      itemComm
                      (pencodeStructureControlV1 # (pinitialStructureControlV1 # payOff # payLen))
                      scanHash
                      (pconstant resultPending)
                  )
            )

-- | @witness_script_decoding/rule.state_is_authentic_v1@.
pstateIsAuthenticV1 :: Term s (PData :--> PBool)
pstateIsAuthenticV1 = plam $ \st ->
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
    (pconstant resultNativeMalformed)
    ( pif
        (scanCls #== pconstant refusalClassNodeLimit)
        (pconstant resultNodeLimit)
        (pguard (scanCls #== pconstant refusalClassDepthLimit) (pconstant resultDepthLimit))
    )

-- | @witness_script_decoding/rule.terminal_contradiction_v1@.
pwsTerminalContradictionV1 :: Term s PData -> Term s PBool
pwsTerminalContradictionV1 st =
  pguard (pstateIsAuthenticV1 # st) $
    pats [0, 6] (pconstrFields st) $ \case
      [bound, resClsD] ->
        plet (pasInt # resClsD) $ \resCls ->
          pguard (resCls #/= pconstant resultPending) $
            pats [0, 3] (pconstrFields bound) $ \case
              [subject, accusedD] ->
                pif
                  (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
                  ( plet (pasInt # accusedD) $ \accused ->
                      pif
                        (accused #== pconstant resultPending)
                        (pclassIsFault resCls #&& pinvert (pleafAdmitsPhase subject (pconstant True) 5))
                        (pguard (pconstant resultHeaderMalformed #<= accused) (resCls #/= accused))
                  )
                  (pterminalContradictionV1 # subject # pclassIsFault resCls)
              _ -> perror
      _ -> perror

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/witness_script_decoding/step_01.main@.

Parameters: @step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@.
-}
witnessScriptDecodingStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
witnessScriptDecodingStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  psubjectStep01
    env
    False
    step02Hash
    threadPolicy
    hub
    ( \ss ->
        plet (pasInt # pat 0 ss.ssExtraArgs) $ \scriptIdx ->
          pbindSubjectV1 ss.ssSubject ss.ssView.witnessSetHash scriptIdx
    )
    ctx

{- | @fraud_proofs/witness_script_decoding/step_02.main@.

Parameters: @step_03_validator_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @script_decode_policy_id@,
@field_grammar_certificate_policy_id@.
-}
witnessScriptDecodingStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
witnessScriptDecodingStep02 = plam $ \step03HashD threadPolicy certPolD decodePolD gramPolD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ argsAfter bound move ->
        plet (pasByteStr # step03HashD) $ \step03Hash ->
          plet pcheckpointV1 $ \chkFn ->
            pfieldsN 4 argsAfter $ \case
              [opening, recordRefIdxD, coordAbsentD, grammarRefOptD] -> \_ ->
                pats [0, 1, 2] (pconstrFields bound) $ \case
                  [subject, witnessSetHashD, scriptIdxD] ->
                    pats [2, 3] (pconstrFields subject) $ \case
                      [srcKindD, txIdD] ->
                        plet (pasInt # scriptIdxD) $ \scriptIdx ->
                          plet (pasList # move.field txReferenceInputs) $ \refs ->
                            plet (pasByteStr # certPolD) $ \certPol ->
                              plet (pasByteStr # gramPolD) $ \gramPol ->
                                let anchor = WitnessAnchor (pasByteStr # txIdD) (pasByteStr # witnessSetHashD) (pasInt # srcKindD)
                                    expected =
                                      pif
                                        (pfromBoolData # coordAbsentD)
                                        ( pguard
                                            ( scriptIdx #< 0
                                                #|| popenedCertifiedFieldItemCount opening anchor (pconstant fieldIndex) grammarRefOptD refs certPol gramPol #<= scriptIdx
                                            )
                                            $ pstateWith chkFn bound 0 (pconstant absentItemCommitment) (pconstant "") step03Hash (pconstant resultNoFault)
                                        )
                                        ( plet
                                            (popenedCertifiedFieldItem opening anchor (pconstant fieldIndex) scriptIdx grammarRefOptD refs certPol gramPol)
                                            $ \item ->
                                              pauthenticateItemV1 chkFn bound scriptIdx item step03Hash refs (pasInt # recordRefIdxD) (pasByteStr # decodePolD)
                                        )
                                 in move.nextHash #== step03Hash #&& move.nextState #== expected
                      _ -> perror
                  _ -> perror
              _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/witness_script_decoding/step_03.main@.

Parameters: @step_04_validator_script_hash@, @computation_thread_token_policy_id@.
-}
witnessScriptDecodingStep03 :: Term s (PData :--> PData :--> PData :--> PUnit)
witnessScriptDecodingStep03 = plam $ \step04HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ argsAfter st move ->
        plet (pasByteStr # step04HashD) $ \step04Hash ->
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
                                            pguard (move.nextHash #== step04Hash) $
                                              pstateWith chkFn bound totalLen itemComm stCtrlCbor step04Hash cls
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
                                                                  plet (pasInt # pat 2 (pconstrFields bound)) $ \scriptIdx ->
                                                                    pcon
                                                                      ( PJust
                                                                          ( pauthenticatedItemWindowV1
                                                                              # pconstant fieldIndex
                                                                              # scriptIdx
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

{- | @fraud_proofs/witness_script_decoding/step_04.main@.

Parameters in blueprint order: @computation_thread_token_policy_id@,
@fraud_proof_token_policy_id@, @fraud_proof_token_address@.
-}
witnessScriptDecodingStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
witnessScriptDecodingStep04 = plam $ \threadPolicy proofPolicy proofAddress ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \finish ->
        pnonEmpty finish.arguments (\outIdx afterOut -> finish.closes (pasInt # outIdx) (pasInt # pat 0 afterOut))
          #&& pconstr finish.thread.state (\opt optFs -> pguard (opt #== 0) (pwsTerminalContradictionV1 (pat 0 optFs)))
    )
    ctx
