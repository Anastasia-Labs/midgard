{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Port of the @native_script_invalid@ fault-proof family (P075+P076:
@lib/midgard/fraud-proofs/native-script-invalid/rule.ak@ and all five
validators under @validators/fraud-proofs/native-script-invalid/@), upgraded
to the @BoundedItem@ + shared "Midgard.FaultProof.NativeScriptEval" paged
evaluator (supporting 32,768 B scripts, 16,384 nodes, and 16,384 depth):

* @fraud_proofs/native_script_invalid/step_01.main@ ('nativeScriptInvalidStep01')
* @fraud_proofs/native_script_invalid/step_02.main@ ('nativeScriptInvalidStep02')
* @fraud_proofs/native_script_invalid/step_03.main@ ('nativeScriptInvalidStep03')
* @fraud_proofs/native_script_invalid/step_04.main@ ('nativeScriptInvalidStep04')
* @fraud_proofs/native_script_invalid/step_05.main@ ('nativeScriptInvalidStep05')

All five validators enforce D2 same-name sibling-thread uniqueness via
"Midgard.FaultProof.Step" / 'Midgard.FaultProof.Thread.pthreadInput'.
-}
module Midgard.FaultProof.NativeScriptInvalid (
  -- * Constants
  witnessNativeScriptFalseTag,
  directSignerLimit,
  directScriptBytesLimit,
  stagedSignerStartBatchLimit,
  stagedSignerResumeBatchLimit,
  stagedSignerFinalizeBatchLimit,

  -- * Validators
  nativeScriptInvalidStep01,
  nativeScriptInvalidStep02,
  nativeScriptInvalidStep03,
  nativeScriptInvalidStep04,
  nativeScriptInvalidStep05,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (..),
  addressWitnessesFieldIndex,
  pfoldOpenedField,
  popenedFieldWalk,
  presumeOpenedFieldWalk,
  scriptWitnessesFieldIndex,
 )
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase, pterminalPhaseContradictionByTagV1)
import Midgard.FaultProof.MintAuthorization.Engine (
  PNativeScriptVerdictV1 (..),
  pevaluateNativeScriptV1,
 )
import Midgard.FaultProof.NativeScriptEval (
  PWalkOut (..),
  pencodePending,
  pfoldrFramesV1,
  prunNativeScriptEval,
 )
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pboolData, pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenedRejectionReasonV1,
  psubjectIsCanonical,
 )
import Midgard.FaultProof.Thread (Mover (..), Thread (..), ValueRule (..))
import Midgard.Lib.Cbor.BoundedItem qualified as BoundedItem
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeScript.Scan (PVersionedScriptHeaderV1 (..), pversionedScriptHeaderV1)
import Midgard.Lib.NativeTx.Codec (pbytesAre)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..), pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.FieldAccess (pitemsEnd)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (..),
  FieldView (..),
  Half (..),
  Verified (..),
  pfieldItemAt,
  pfieldItemCount,
  pfieldItemHeaderAt,
  pfieldView,
  pwitnessSetFromData,
 )
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkFold, pwalkIsComplete, pwalkNext, pwalkSkip)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  checkpointDomain,
  pcertifyFieldGrammarBudget,
  pcheckpointIsBoundToView,
  pdecodeFieldGrammarCheckpoint,
  pdecodeFieldWalkCheckpoint,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  pwalkAtStartWithCount,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (psignerLeafHash)
import Midgard.Lib.ValidationMerkle (pappendLeaf, pemptyFrontier, pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

witnessNativeScriptFalseTag :: Integer
witnessNativeScriptFalseTag = 13

directSignerLimit, directScriptBytesLimit :: Integer
directSignerLimit = 28
directScriptBytesLimit = 1_024

stagedSignerStartBatchLimit, stagedSignerResumeBatchLimit, stagedSignerFinalizeBatchLimit :: Integer
stagedSignerStartBatchLimit = 16
stagedSignerResumeBatchLimit = 16
stagedSignerFinalizeBatchLimit = 16

-- Shared rule & accumulator helpers (plain non-hoisted lambdas) ---------------

pverifyEd25519 :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature

pexpectSome :: Term s PData -> (Term s PData -> Term s r) -> Term s r
pexpectSome optD k = pconstr optD $ \tag fs -> pguard (tag #== 0) (k (pat 0 fs))

{- | @rule.bind_script_index(subject, script_index)@. -}
pbindScriptIndex :: Term s PData -> Term s PInteger -> Term s PBool
pbindScriptIndex subject scriptIdx =
  pguard (psubjectIsCanonical # subject) $
    pif
      (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
      ( pconstr (popenedRejectionReasonV1 # subject) $ \rTag rFs ->
          pif
            (rTag #== pconstant witnessNativeScriptFalseTag)
            (scriptIdx #== pasInt # pat 0 rFs)
            (0 #<= scriptIdx #&& pinvert (pleafAdmitsPhase subject (pconstant True) 5))
      )
      (0 #<= scriptIdx)

{- | @rule.authenticated_signer(subject, item)@: validates the exact 101-byte
canonical @MidgardAddressWitness@ (@82 58 20 <32B vk> 58 40 <64B sig>@; the
101-byte item length is already enforced by field 7's stride-103 walk),
verifying Ed25519 on direction B (wrongful rejection) and running @onInvalid@
on an invalid signature there.
-}
pauthenticatedSigner ::
  Term s PBool ->
  Term s PByteString ->
  Term s PByteString ->
  Term s r ->
  (Term s PByteString -> Term s r) ->
  Term s r
pauthenticatedSigner verifySig txId item onInvalid onValid =
  pguard (pbytesAre item 0 "\x82\x58\x20" #&& pbytesAre item 35 "\x58\x40") $
    plet (psliceBS # 3 # 32 # item) $ \vk ->
      pif
        (verifySig #&& pinvert (pverifyEd25519 # vk # txId # (psliceBS # 37 # 64 # item)))
        onInvalid
        (onValid (pblake2b_224 # vk))

-- | Unboxed @SignerAccumulatorV1@ for staged signer scans (steps 03 & 04).
data PSignerAcc (s :: S)
  = PSignerAcc (Term s PByteString) (Term s PInteger) (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PSignerAcc instance PlutusType PSignerAcc

pappendSigner :: Term s PSignerAcc -> Term s PByteString -> Term s PSignerAcc
pappendSigner accT signerHashT =
  pmatch accT $ \(PSignerAcc prev cnt peaks) ->
    plet signerHashT $ \sh ->
      pguard (prev #== mempty #|| pinvert (sh #< prev)) $
        pif
          (prev #== sh)
          accT
          (pcon (PSignerAcc sh (cnt + 1) (pappendLeaf # cnt # peaks # psignerLeafHash sh)))

-- Step 01 ---------------------------------------------------------------------

{- | @fraud_proofs/native_script_invalid/step_01.main@.

Parameters: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
nativeScriptInvalidStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptInvalidStep01 env = plam $ \step02HashD threadPolicy hub ctx ->
  psubjectStep01
    env
    True
    step02HashD
    threadPolicy
    hub
    ( \ss ->
        pguard
          ( pasInt # pat 1 (pconstrFields ss.ssSubject) #== 0
              #|| pconstr (popenedRejectionReasonV1 # ss.ssSubject) (\rTag _ -> rTag #== pconstant witnessNativeScriptFalseTag)
              #|| pinvert (pleafAdmitsPhase ss.ssSubject (pconstant True) 5)
          )
          $ pconstrOf
            0
            [ ss.ssSubject
            , pB ss.ssTxId
            , pB ss.ssView.witnessSetHash
            , pI ss.ssView.body.validityIntervalStart
            , pI ss.ssView.body.validityIntervalEnd
            , pconstant (B "")
            , pconstant (Constr 0 [])
            , pconstant (B "")
            ]
    )
    ctx

-- Step 02 ---------------------------------------------------------------------

{- | @fraud_proofs/native_script_invalid/step_02.main@.

Parameters: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
nativeScriptInvalidStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptInvalidStep02 = plam $ \step03HashD threadPolicy certPolD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm args stateD move ->
        pfieldsN 8 (pconstrFields stateD) $ \case
          [subjD, txIdD, wsHashD, valStartD, valEndD, gramHashD, gramCompD, scriptChkD] -> \_ ->
            plet (plam (pbindScriptIndex subjD)) $ \bindIndex ->
              plet
                ( plam $ \itemCommD idxD payLenD ->
                    move.nextHash #== pasByteStr # step03HashD
                      #&& move.nextState #== pconstrOf 0 [subjD, txIdD, wsHashD, itemCommD, idxD, payLenD, valStartD, valEndD]
                )
                $ \toStep03 ->
                  plet (pdelay (toStep03 # pconstant (B "") # pconstant (I 0) # pconstant (I 0))) $ \absentOk ->
                    pnonEmpty args $ \arg0 after0 ->
                      pif
                        (arm #== 3 #&& pasInt # arg0 #< 0)
                        (bindIndex # (pasInt # arg0) #&& pforce absentOk)
                        ( pnonEmpty after0 $ \arg1 after1 ->
                            plet (pasByteStr # txIdD) $ \txId ->
                              plet (pasByteStr # wsHashD) $ \wsHash ->
                                plet (pasInt # pat 2 (pconstrFields subjD)) $ \srcKind ->
                                  plet (pasList # move.field txReferenceInputs) $ \refs ->
                                    plet (pasByteStr # certPolD) $ \certPol ->
                                      plet (pif (arm #== 1) arg0 arg1) $ \openingD ->
                                        pconstr openingD $ \oTag oFs ->
                                          pguard (oTag #== 1) $
                                            pfieldsN 3 oFs $ \case
                                              [compactD, wsDataD, carriage] -> \_ ->
                                                pverifyTxCompactCborV1 srcKind txId (pasByteStr # compactD) $ \cView ->
                                                  pguard (cView.witnessSetHash #== wsHash) $
                                                    pwitnessSetFromData wsDataD $ \ws ->
                                                      let f6 = pconstant scriptWitnessesFieldIndex
                                                       in pfieldView WitnessField Resumable (Verified txId cView) ws f6 carriage refs certPol $ \comm view ->
                                                            plet
                                                              ( plam $ \idx bs ->
                                                                  pmatch (pversionedScriptHeaderV1 # bs # (plengthBS # bs)) $ \case
                                                                    PNothing -> perror
                                                                    PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 lang _ payLen) ->
                                                                      pif
                                                                        (lang #== 0)
                                                                        ( toStep03
                                                                            # pB (BoundedItem.pfromBytes # f6 # idx # bs)
                                                                            # pI idx
                                                                            # pI payLen
                                                                        )
                                                                        ( pguard
                                                                            (pasInt # pat 1 (pconstrFields subjD) #== pconstant directionWrongfulRejection)
                                                                            (pforce absentOk)
                                                                        )
                                                              )
                                                              $ \selectedOk ->
                                                                plet (pfromBoolData # gramCompD) $ \gramComp ->
                                                                  plet (pasByteStr # gramHashD) $ \gramHash ->
                                                                      plet
                                                                        ( plam $ \chkBytes onGc ->
                                                                            pdecodeFieldGrammarCheckpoint chkBytes $ \gc ->
                                                                              pguard
                                                                                ( pblake2b_256 # (pconstant grammarCheckpointDomain <> chkBytes) #== gramHash
                                                                                    #&& gc.gcTxId #== txId
                                                                                    #&& gc.gcFieldIndex #== f6
                                                                                    #&& gc.gcCommitment #== comm
                                                                                    #&& gc.gcTotal #== view.fvTotal
                                                                                    #&& gc.gcDeclared #== view.fvDeclared
                                                                                    #&& view.fvHeaderLen #<= gc.gcOffset
                                                                                    #&& pif
                                                                                      (gc.gcNext #== gc.gcDeclared)
                                                                                      (gc.gcOffset #== gc.gcTotal)
                                                                                      (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
                                                                                )
                                                                                (onGc # gc.gcNext # gc.gcOffset)
                                                                        )
                                                                        $ \resumeGram ->
                                                                          plet
                                                                            ( plam $ \wcNext wcOff idx bud ->
                                                                                let prior = FieldWalkCheckpoint txId f6 view.fvTotal view.fvDeclared wcNext wcOff
                                                                                 in plet (idx - wcNext) $ \remIdx ->
                                                                                      pguard (0 #<= remIdx) $
                                                                                        plet (remIdx #< bud) $ \reaches ->
                                                                                          pwalkSkip view prior (pif reaches remIdx bud) $ \next ->
                                                                                            pif
                                                                                              reaches
                                                                                              (pwalkNext view next $ \sel _ -> selectedOk # idx # sel)
                                                                                              ( move.nextHash #== move.thread.ownHash
                                                                                                  #&& move.nextState
                                                                                                    #== pconstrOf
                                                                                                      0
                                                                                                      [ subjD
                                                                                                      , txIdD
                                                                                                      , wsHashD
                                                                                                      , valStartD
                                                                                                      , valEndD
                                                                                                      , gramHashD
                                                                                                      , gramCompD
                                                                                                      , pB (pfieldWalkCheckpointHash next)
                                                                                                      ]
                                                                                              )
                                                                            )
                                                                            $ \runWalk ->
                                                                              pif
                                                                                (arm #== 0 #|| (arm #== 3 #&& pinvert gramComp))
                                                                                ( plet (pasInt # arg0) $ \idx ->
                                                                                    pguard (bindIndex # idx) $
                                                                                      plet (pconstr carriage (\t _ -> t #== 2)) $ \isTier3 ->
                                                                                        let walkedOk = pitemsEnd # (view.fvRead # 0 # view.fvTotal) # view.fvHeaderLen # view.fvDeclared #== view.fvTotal
                                                                                         in pif
                                                                                              (arm #== 0)
                                                                                              ( gramHash #== mempty
                                                                                                  #&& (isTier3 #|| walkedOk)
                                                                                                  #&& selectedOk # idx # pfieldItemAt view idx
                                                                                              )
                                                                                              ( pinvert isTier3
                                                                                                  #&& walkedOk
                                                                                                  #&& pasByteStr # pat 0 after1 #== mempty
                                                                                                  #&& view.fvDeclared #<= idx
                                                                                                  #&& pforce absentOk
                                                                                              )
                                                                                )
                                                                                ( pif
                                                                                    (arm #== 1)
                                                                                    ( plet (pasInt # pat 0 after1) $ \bud ->
                                                                                        pguard
                                                                                          ( pinvert gramComp
                                                                                              #&& pasByteStr # scriptChkD #== mempty
                                                                                              #&& 0 #< bud
                                                                                              #&& bud #<= 32
                                                                                          )
                                                                                          $ plet
                                                                                            ( plam $ \gcNext gcOff ->
                                                                                                pcertifyFieldGrammarBudget view (FieldGrammarCheckpoint txId f6 comm view.fvTotal view.fvDeclared gcNext gcOff) bud $ \next ->
                                                                                                  move.nextHash #== move.thread.ownHash
                                                                                                    #&& move.nextState
                                                                                                      #== pconstrOf
                                                                                                        0
                                                                                                        [ subjD
                                                                                                        , txIdD
                                                                                                        , wsHashD
                                                                                                        , valStartD
                                                                                                        , valEndD
                                                                                                        , pB (pfieldGrammarCheckpointHash next)
                                                                                                        , pboolData (pfieldGrammarIsComplete next)
                                                                                                        , scriptChkD
                                                                                                        ]
                                                                                            )
                                                                                          $ \onGc ->
                                                                                            pif
                                                                                              (gramHash #== mempty)
                                                                                              (pguard (pasByteStr # arg1 #== mempty) (onGc # 0 # view.fvHeaderLen))
                                                                                              (resumeGram # (pasByteStr # arg1) # onGc)
                                                                                    )
                                                                                    ( pguard (arm #== 2 #|| arm #== 3) $
                                                                                        plet (pasInt # arg0) $ \idx ->
                                                                                          pguard (gramComp #&& bindIndex # idx) $
                                                                                            plet (pasByteStr # scriptChkD) $ \scriptChk ->
                                                                                              pnonEmpty after1 $ \gramChkD afterGram ->
                                                                                                pif
                                                                                                  (arm #== 3 #|| scriptChk #== mempty)
                                                                                                  ( pguard (arm #== 3 #|| pasByteStr # pat 0 afterGram #== mempty) $
                                                                                                      resumeGram
                                                                                                        # (pasByteStr # gramChkD)
                                                                                                        # plam
                                                                                                          ( \gcNext gcOff ->
                                                                                                              pguard (gcNext #== view.fvDeclared #&& gcOff #== view.fvTotal) $
                                                                                                                pif
                                                                                                                  (arm #== 3)
                                                                                                                  (view.fvDeclared #<= idx #&& pforce absentOk)
                                                                                                                  ( plet (pasInt # pat 1 afterGram) $ \bud ->
                                                                                                                      pguard (0 #< bud #&& bud #<= 32) $
                                                                                                                        let startWc = pwalkAtStartWithCount txId f6 view view.fvDeclared
                                                                                                                         in runWalk # startWc.wcNext # startWc.wcOffset # idx # bud
                                                                                                                  )
                                                                                                          )
                                                                                                  )
                                                                                                  ( pfieldsN 2 afterGram $ \case
                                                                                                      [walkChkBytesD, budD] -> \_ ->
                                                                                                        plet (pasInt # budD) $ \bud ->
                                                                                                          pguard (0 #< bud #&& bud #<= 32) $
                                                                                                            plet (pasByteStr # walkChkBytesD) $ \walkBytes ->
                                                                                                              pdecodeFieldWalkCheckpoint walkBytes $ \wc ->
                                                                                                                pguard
                                                                                                                  ( pblake2b_256 # (pconstant checkpointDomain <> walkBytes) #== scriptChk
                                                                                                                      #&& wc.wcTxId #== txId
                                                                                                                      #&& wc.wcFieldIndex #== f6
                                                                                                                      #&& pcheckpointIsBoundToView view wc
                                                                                                                  )
                                                                                                                  (runWalk # wc.wcNext # wc.wcOffset # idx # bud)
                                                                                                      _ -> \_ -> perror
                                                                                                  )
                                                                                    )
                                                                                )
                                              _ -> \_ -> perror
                        )
          _ -> \_ -> perror
    )
    ctx

-- Step 03 ---------------------------------------------------------------------

{- | @fraud_proofs/native_script_invalid/step_03.main@.

Parameters: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@, @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @field_preimage_certificate_policy_id@.
-}
nativeScriptInvalidStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptInvalidStep03 = plam $ \step04HashD threadPolicy proofPolicy proofAddress certPolD ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        plet (plam $ \outIdx fpIdx -> finish.closes outIdx fpIdx) $ \close ->
          pexpectSome finish.thread.state $ \stateD ->
          pfieldsN 4 (pconstrFields stateD) $ \case
            [subjD, txIdD, wsHashD, itemCommD] -> \afterItemComm ->
              pconstr finish.payload $ \arm _ ->
                pif
                  (arm #== 2)
                  ( pfieldsN 2 finish.arguments $ \case
                      [outIdxD, fpMintIdxD] -> \_ ->
                        close # (pasInt # outIdxD) # (pasInt # fpMintIdxD)
                          #&& pasByteStr # itemCommD #== mempty
                          #&& pterminalPhaseContradictionByTagV1 subjD witnessNativeScriptFalseTag 5 (pconstant False)
                      _ -> \_ -> perror
                  )
                  ( pfieldsN 4 afterItemComm $ \case
                      [scriptIdxD, _payLenD, valStartD, valEndD] -> \_ ->
                        plet (arm #== 0) $ \isDirect ->
                          pguard (isDirect #|| arm #== 1) $
                            pnonEmpty finish.arguments $ \outIdxD afterOut ->
                              plet (pasByteStr # txIdD) $ \txId ->
                                plet (pasInt # pat 1 (pconstrFields subjD) #== pconstant directionWrongfulRejection) $ \verifySig ->
                                  plet (pif isDirect (pat 2 afterOut) (pat 0 afterOut)) $ \openingD ->
                                    popenedFieldWalk
                                      openingD
                                      (WitnessAnchor txId (pasByteStr # wsHashD) (pasInt # pat 2 (pconstrFields subjD)))
                                      (pconstant addressWitnessesFieldIndex)
                                      (pasList # finish.field txReferenceInputs)
                                      (pasByteStr # certPolD)
                                      $ \view start ->
                                        pif
                                          isDirect
                                          ( pfieldsN 2 afterOut $ \case
                                              [fpMintIdxD, scriptCborD] -> \_ ->
                                                plet (pasByteStr # scriptCborD) $ \item ->
                                                  pguard
                                                    ( BoundedItem.pfromBytes # pconstant scriptWitnessesFieldIndex # (pasInt # scriptIdxD) # item
                                                        #== pasByteStr # itemCommD
                                                    )
                                                    $ pmatch (pversionedScriptHeaderV1 # item # (plengthBS # item))
                                                    $ \case
                                                      PNothing -> perror
                                                      PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 lang payOff payLen) ->
                                                        pguard (lang #== 0) $
                                                          close # (pasInt # outIdxD) # (pasInt # fpMintIdxD)
                                                            #&& payLen #<= pconstant directScriptBytesLimit
                                                            #&& pfieldItemCount view #<= pconstant directSignerLimit
                                                            #&& pfoldOpenedField
                                                              (view, start)
                                                              pnil
                                                              ( \acc _ wit ->
                                                                  pauthenticatedSigner verifySig txId wit acc (\sh -> pcons # sh # acc)
                                                              )
                                                              ( \signers ->
                                                                  pmatch
                                                                    (pevaluateNativeScriptV1 # (psliceBS # payOff # payLen # item) # signers # (pasInt # valStartD) # (pasInt # valEndD))
                                                                    $ \case
                                                                      PScriptEvaluated sat -> pterminalPhaseContradictionByTagV1 subjD witnessNativeScriptFalseTag 5 (pinvert sat)
                                                                      _ -> perror
                                                              )
                                              _ -> \_ -> perror
                                          )
                                          ( plet (pasInt # pat 1 afterOut) $ \bud ->
                                              pguard
                                                ( pinvert (pasByteStr # itemCommD #== mempty)
                                                    #&& 0 #< bud
                                                    #&& bud #<= pconstant stagedSignerStartBatchLimit
                                                )
                                                $ finish.moves ProverOnly Preserve (pasInt # outIdxD)
                                                $ \nextHash nextState ->
                                                  pwalkFold
                                                    view
                                                    start
                                                    bud
                                                    (pcon (PSignerAcc (pconstant "") 0 pemptyFrontier))
                                                    ( \acc _ wit ->
                                                        pauthenticatedSigner verifySig txId wit acc (pappendSigner acc)
                                                    )
                                                    ( \acc nextWc ->
                                                        pmatch acc $ \(PSignerAcc prev cnt peaks) ->
                                                          nextHash #== pasByteStr # step04HashD
                                                            #&& nextState
                                                              #== pconstrOf
                                                                0
                                                                [ subjD
                                                                , txIdD
                                                                , wsHashD
                                                                , itemCommD
                                                                , valStartD
                                                                , valEndD
                                                                , pB (pfieldWalkCheckpointHash nextWc)
                                                                , pB prev
                                                                , pI cnt
                                                                , plistData # peaks
                                                                ]
                                                    )
                                          )
                      _ -> \_ -> perror
                  )
            _ -> \_ -> perror
    )
    ctx

-- Step 04 ---------------------------------------------------------------------

{- | @fraud_proofs/native_script_invalid/step_04.main@.

Parameters: @step_05_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
nativeScriptInvalidStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptInvalidStep04 = plam $ \step05HashD threadPolicy certPolD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm args stateD move ->
        pfieldsN 3 args $ \case
          [openingD, chkBytesD, budD] -> \_ ->
            pfieldsN 10 (pconstrFields stateD) $ \case
              [subjD, txIdD, wsHashD, itemCommD, valStartD, valEndD, sigChkD, prevSigD, sigCntD, sigPeaksD] -> \_ ->
                plet (pasByteStr # txIdD) $ \txId ->
                  plet (pasInt # pat 1 (pconstrFields subjD)) $ \dir ->
                    plet (pasInt # budD) $ \bud ->
                      presumeOpenedFieldWalk
                        openingD
                        (WitnessAnchor txId (pasByteStr # wsHashD) (pasInt # pat 2 (pconstrFields subjD)))
                        (pconstant addressWitnessesFieldIndex)
                        (pasByteStr # sigChkD)
                        (pasByteStr # chkBytesD)
                        (pasList # move.field txReferenceInputs)
                        (pasByteStr # certPolD)
                        $ \view resumed ->
                          pwalkFold
                            view
                            resumed
                            bud
                            (pcon (PSignerAcc (pasByteStr # prevSigD) (pasInt # sigCntD) (pasList # sigPeaksD)))
                            ( \acc _ item ->
                                pauthenticatedSigner (dir #== pconstant directionWrongfulRejection) txId item acc (pappendSigner acc)
                            )
                            $ \acc nextWc ->
                              pmatch acc $ \(PSignerAcc prev cnt peaks) ->
                                pcaseInt
                                  arm
                                  [ -- 0: ResumeSignerScan
                                    0 #< bud
                                      #&& bud #<= pconstant stagedSignerResumeBatchLimit
                                      #&& pinvert (pwalkIsComplete nextWc)
                                      #&& move.nextHash #== move.thread.ownHash
                                      #&& move.nextState
                                        #== pconstrOf
                                          0
                                          [ subjD
                                          , txIdD
                                          , wsHashD
                                          , itemCommD
                                          , valStartD
                                          , valEndD
                                          , pB (pfieldWalkCheckpointHash nextWc)
                                          , pB prev
                                          , pI cnt
                                          , plistData # peaks
                                          ]
                                  , -- 1: FinalizeSignerScan
                                    0 #<= bud
                                      #&& bud #<= pconstant stagedSignerFinalizeBatchLimit
                                      #&& pwalkIsComplete nextWc
                                      #&& move.nextHash #== pasByteStr # step05HashD
                                      #&& move.nextState
                                        #== pconstrOf
                                          0
                                          [ subjD
                                          , txIdD
                                          , itemCommD
                                          , valStartD
                                          , valEndD
                                          , pI cnt
                                          , plistData # peaks
                                          , pconstant (I 0)
                                          , pconstant (I 0)
                                          , pconstant (B "")
                                          , pconstant (I 0)
                                          , pconstant (Constr 1 [])
                                          ]
                                  ]
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- Step 05 ---------------------------------------------------------------------

-- | Signer-set proof check over @step_04@'s trusted @psignerLeafHash@ frontier.
-- Because every proof verifies membership against @step_04@'s @sigPeaks@ directly,
-- re-checking the witness's @peaks@ copy against @sigPeaksD@ is redundant.
psignerHoldsStep05 ::
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PByteString :--> PBool)
psignerHoldsStep05 = phoistAcyclic $ plam $ \sigCnt sigPeaks proofD keyHash ->
  let memOk h idx sibsD =
        plengthBS # h #== 28
          #&& pverifyMembership # sigCnt # sigPeaks # idx # psignerLeafHash h # (pasList # sibsD)
   in pconstr proofD $ \pTag pFs ->
        pcaseInt
          pTag
          [ -- 0: NoSignerSetProof
            perror
          , -- 1: SignerMembershipProof { peaks, signer_index, siblings }
            pfieldsN 3 pFs $ \case
              [_, idxD, sibsD] -> \_ ->
                pguard
                  (pverifyMembership # sigCnt # sigPeaks # (pasInt # idxD) # psignerLeafHash keyHash # (pasList # sibsD))
                  (pconstant True)
              _ -> \_ -> perror
          , -- 2: EmptySignerSetProof { peaks }
            pnonEmpty pFs $ \_ _ ->
              pguard (sigCnt #== 0) (pconstant False)
          , -- 3: SignerBelowFirstProof { peaks, first_signer_hash, siblings }
            pfieldsN 3 pFs $ \case
              [_, firstHashD, sibsD] -> \_ ->
                plet (pasByteStr # firstHashD) $ \firstHash ->
                  pguard (keyHash #< firstHash #&& memOk firstHash 0 sibsD) (pconstant False)
              _ -> \_ -> perror
          , -- 4: SignerAboveLastProof { peaks, last_signer_hash, siblings }
            pfieldsN 3 pFs $ \case
              [_, lastHashD, sibsD] -> \_ ->
                plet (pasByteStr # lastHashD) $ \lastHash ->
                  pguard (0 #< sigCnt #&& lastHash #< keyHash #&& memOk lastHash (sigCnt - 1) sibsD) (pconstant False)
              _ -> \_ -> perror
          , -- 5: SignerBetweenProof { peaks, lower_index, lower_signer_hash, lower_siblings, upper_signer_hash, upper_siblings }
            pfieldsN 6 pFs $ \case
              [_, lowerIdxD, lowerHashD, lowerSibsD, upperHashD, upperSibsD] -> \_ ->
                plet (pasInt # lowerIdxD) $ \lowerIdx ->
                  plet (pasByteStr # lowerHashD) $ \lowerHash ->
                    plet (pasByteStr # upperHashD) $ \upperHash ->
                      pguard
                        ( 0 #<= lowerIdx
                            #&& lowerIdx + 1 #< sigCnt
                            #&& lowerHash #< keyHash
                            #&& keyHash #< upperHash
                            #&& memOk lowerHash lowerIdx lowerSibsD
                            #&& memOk upperHash (lowerIdx + 1) upperSibsD
                        )
                        (pconstant False)
              _ -> \_ -> perror
          ]

{- | @fraud_proofs/native_script_invalid/step_05.main@.

Parameters: @computation_thread_token_policy_id@,
@fraud_proof_token_policy_id@, @fraud_proof_token_address@ (thread policy first).
-}
nativeScriptInvalidStep05 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptInvalidStep05 = plam $ \threadPolicy proofPolicy proofAddress ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \finish ->
        pconstr finish.payload $ \arm _ ->
          pexpectSome finish.thread.state $ \stateD ->
            pfieldsN 12 (pconstrFields stateD) $ \case
              [subjD, txIdD, itemCommD, valStartD, valEndD, sigCntD, sigPeaksD, totLenD, curD, stRootD, stDepthD, pendD] -> \_ ->
                plet (arm #== 1) $ \isFin ->
                  pguard (arm #== 0 #|| isFin) $
                    pnonEmpty finish.arguments $ \outIdxD afterOut ->
                      plet (pif isFin (pnonEmpty afterOut (\_ rest -> rest)) afterOut) $ \evalArgs ->
                        pfieldsN 4 evalArgs $ \case
                          [chunksD, framesD, signersD, budgetD] -> \_ ->
                            plet (pasInt # budgetD) $ \budget ->
                              pguard (0 #< budget) $
                                prunNativeScriptEval
                                  ( \useSigner ->
                                      plet (pasInt # sigCntD) $ \sigCnt ->
                                        plet (pasList # sigPeaksD) $ \sigPeaks ->
                                          useSigner (\qD keyHash -> psignerHoldsStep05 # sigCnt # sigPeaks # qD # keyHash)
                                  )
                                  itemCommD
                                  valStartD
                                  valEndD
                                  totLenD
                                  curD
                                  stRootD
                                  stDepthD
                                  pendD
                                  chunksD
                                  framesD
                                  signersD
                                  budget
                                  $ \startedTotLen walkOut ->
                                    pmatch walkOut $ \(PWalkOut wCur wPend wLocal wLDepth wRoot wDepth) ->
                                      plet (wDepth + wLDepth) $ \newDepth ->
                                        plet (0 #<= wPend #&& newDepth #== 0) $ \done ->
                                          pif
                                            isFin
                                            ( done
                                                #&& wCur #== startedTotLen
                                                #&& finish.closes (pasInt # outIdxD) (pasInt # pat 0 afterOut)
                                                #&& pterminalPhaseContradictionByTagV1 subjD witnessNativeScriptFalseTag 5 (pinvert (wPend #== 1))
                                            )
                                            ( pinvert done
                                                #&& finish.moves
                                                  ProverOnly
                                                  Preserve
                                                  (pasInt # outIdxD)
                                                  ( \nextHash nextState ->
                                                      nextHash #== finish.thread.ownHash
                                                        #&& nextState
                                                          #== pconstrOf
                                                            0
                                                            [ subjD
                                                            , txIdD
                                                            , itemCommD
                                                            , valStartD
                                                            , valEndD
                                                            , sigCntD
                                                            , sigPeaksD
                                                            , pI startedTotLen
                                                            , pI wCur
                                                            , pB (pfoldrFramesV1 # wLocal # wRoot)
                                                            , pI newDepth
                                                            , pencodePending wPend
                                                            ]
                                                  )
                                            )
                          _ -> \_ -> perror
              _ -> \_ -> perror
    )
    ctx
