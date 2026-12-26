{-# LANGUAGE DuplicateRecordFields #-}

{- | Minimum-Ada fault-proof family (P063):
ports all four remaining validators of @onchain/aiken/validators/fraud-proofs/min-ada/@
(@step-04.ak@ is already landed in "Midgard.Validators.FaultProofs.Finalizers"):

* @step_01.main@: binds an accepted normal transaction (direct PHAS or
  published-chunk carriage) or a forced leaf (@ForcedTxValid@ or
  @ForcedTxInvalid { OutputBelowMinAda { output_index } }@) with no prior
  state into @step_02.State@.
* @step_02.main@: validates the thread continuation and authenticates the
  zero-valued withdrawal of @step_02_yields.tx@ via its role token
  (@V1FpMinAdaS02TxYield@); checks @step_02.State@ shape on self-loops so an
  exiting @MinAdaTxScan@/@MinAdaTxAbsent@ state cannot route back to @step_02@.
* @step_02_yields.tx@: uniquely resolves the @step_02@ input, short-circuits
  negative output indices to @MinAdaTxAbsent@, certifies field-2 grammar in
  32-item batches, skips to the claimed output in 32-item batches, and opens
  @MinAdaTxScan@ (reusing 'pinitialScanV1') or @MinAdaTxAbsent@.
* @step_03.main@: advances @MinAdaTxScan@ in batches of up to 4 steps per
  transaction while chunk index and token/payload stage remain unchanged
  (validating state well-formedness and window chunk digests once per batch),
  then checks @output_meets_min_ada_v1@ at @env.coinsPerUtxoByte@ on
  @MinAdaTxDescriptor@ or wrongful-rejection polarity on @MinAdaTxAbsent@.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/min-ada/@ and
@demo/midgard-sdk/src/fraud-proof/min-ada.ts@ decode only the step datums
(@MinAdaStep02DatumSchema@, @MinAdaStep03DatumSchema@, @MinAdaStep04DatumSchema@);
no off-chain code decodes any spend or yield redeemer. Every written output
datum matches the canonical constructor and field layout exactly, and every
redeemer is read by position (D1).
-}
module Midgard.FaultProof.MinAda (
  -- * Constants
  minAdaTxYieldRole,
  outputBelowMinAdaReasonTag,
  minAdaOutputOverheadBytes,

  -- * Validators
  minAdaStep01,
  minAdaStep02,
  minAdaStep02YieldTx,
  minAdaStep03,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env (..))
import Midgard.FaultProof.FieldOpening (outputsFieldIndex)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  popenForcedSubjectV1,
  sourceKindAccepted,
  sourceKindForced,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.FaultProof.TransactionOutputNonCanonical (
  outcomeScanning,
  pinitialScanV1,
  pstateIsWellFormedV1,
  scanChunkBytes,
 )
import Midgard.Lib.Cast (Shape (..), pcast, pthen, record)
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisSingleToken,
  poutput,
  poutRefEq,
  pscriptContext,
  pscriptHashOf,
  ptokens,
  pzeroWithdrawalOf,
  txInputs,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txWithdrawals,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropList,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Scan (
  pfinishWellFormed,
  pfromControlData,
  pstepWellFormed,
  pterminalIsExactWellFormed,
  ptoControlData,
  stageOptionalField,
 )
import Midgard.Lib.NativeTx.Compact (TxCompactView (..), pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (Resumable),
  FieldView (..),
  Half (BodyField),
  Verified (Verified),
  noWitnessSet,
  pfieldItemHeaderAt,
  pfieldView,
  pprovisionalFieldItemCount,
 )
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkNext, pwalkRemaining, pwalkSkip)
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
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

-- | @min_ada/yield.tx_role@.
minAdaTxYieldRole :: ByteString
minAdaTxYieldRole = "V1FpMinAdaS02TxYield"

-- | Constructor index of @RejectionReasonV1.OutputBelowMinAda { output_index }@.
outputBelowMinAdaReasonTag :: Integer
outputBelowMinAdaReasonTag = 45

-- | @validation_machine/shared.min_ada_output_overhead_bytes@.
minAdaOutputOverheadBytes :: Integer
minAdaOutputOverheadBytes = 160

-- | Steps per transaction in @min_ada/scan.advance@ (@advance_batch(..., 4)@).
minAdaScanBatchSteps :: Integer
minAdaScanBatchSteps = 4

-- | Items per transaction in @step_02_yields.tx@ grammar certification and walk skip.
minAdaFieldBatchItems :: Integer
minAdaFieldBatchItems = 32

-- | Exact Aiken shape of @min_ada/step_02.State@.
step02StateShape :: Shape
step02StateShape = record [SBytes, SBool, SBytes, SInt, SInt, SBytes, record [SInt]]

-- Helpers ---------------------------------------------------------------------

pminInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminInt a b = plet a $ \a' -> plet b $ \b' -> pif (a' #< b') a' b'

pverifyScanWindow ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PBool
pverifyScanWindow chunkHashes chunkIndex currentLength nextLength window =
  plet (currentLength + nextLength) $ \windowLength ->
    plengthBS # window #== windowLength
      #&& pguard (0 #<= chunkIndex) (
            pnonEmpty (pif (chunkIndex #== 0) chunkHashes (pdropList # chunkIndex # chunkHashes)) $ \currHashD afterCurr ->
              pif
                (nextLength #== 0)
                (pblake2b_256 # window #== pasByteStr # currHashD)
                ( pblake2b_256 # (psliceBS # 0 # currentLength # window) #== pasByteStr # currHashD
                    #&& pnonEmpty
                      afterCurr
                      (\nextHashD _ -> pblake2b_256 # (psliceBS # currentLength # nextLength # window) #== pasByteStr # nextHashD)
                )
          )

{- | Resolve the unique spent input whose payment credential is @Script(dispatcherHash)@,
returning its output reference and inline datum @Data@. Fails on 0 or >= 2 matches.
-}
puniqueDispatch ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
puniqueDispatch dispatcherHash inputs k =
  let matches addr =
        pconstr (pat 0 (pconstrFields addr)) $ \cTag cFs ->
          cTag #== 1 #&& pasByteStr # pat 0 cFs #== dispatcherHash
      noneLeft = pfix $ \self -> plam $ \xs ->
        pcaseList xs (pconstant True) $ \inp rest ->
          pinput inp $ \_ resolved ->
            pinvert (matches (pat 0 (pconstrFields resolved))) #&& self # rest
      findOne = pfix $ \self -> plam $ \xs ->
        pnonEmpty xs $ \inp rest ->
          pinput inp $ \ref resolved ->
            pnonEmpty (pconstrFields resolved) $ \addr afterAddr ->
              pif
                (matches addr)
                (pguard (noneLeft # rest) (k ref (pinlineDatum (pat 1 afterAddr))))
                (self # rest)
   in findOne # inputs

{- | Find the spend redeemer for @ownRef@. L10: a transaction's redeemers carry at
most one entry per @ScriptPurpose@, so the first @Spending(ownRef)@ match is unique.
-}
pfindSpendRedeemer :: Term s (PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PData)
pfindSpendRedeemer = phoistAcyclic $ plam $ \ownRef ->
  pfix $ \self -> plam $ \redeemers ->
    pnonEmpty redeemers $ \entry rest ->
      punpair entry $ \purpose redeemer ->
        pconstr purpose $ \tag fields ->
          pif (tag #== 1 #&& poutRefEq # pat 0 fields # ownRef) redeemer (self # rest)

-- Step 01 ---------------------------------------------------------------------

{- | @fraud_proofs/min_ada/step_01.main@.
Parameters, in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
minAdaStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
minAdaStep01 env = plam $ \step02HashData threadPolicy hub ctx ->
  plet (pasByteStr # step02HashData) $ \step02Hash ->
    classicStep
      threadPolicy
      [txReferenceInputs]
      ( \args continue ->
          pfieldsN 3 (pconstrFields args) $ \case
            [forcedSourceOpt, txInclusionOpt, faultD] -> \_ ->
              plet (pat 0 (pconstrFields faultD)) $ \claimedIndexD ->
                plet (pasInt # claimedIndexD) $ \claimedIndex ->
                  -- Reconstruct canonical `MinAdaTx { output_index }` so any deviant
                  -- redeemer wrapper cannot leak into the written `step_02.State`.
                  plet
                    ( plam $ \nextHash nextState dir sourceKindD txIdD ->
                        pguard (dir #== pconstant directionWrongfulRejection #|| 0 #<= claimedIndex) $
                          nextHash #== step02Hash
                            #&& nextState
                            #== pconstrOf
                              0
                              [ pconstant (B "")
                              , pconstant (Constr 0 [])
                              , pconstant (B "")
                              , pforgetData (pdata dir)
                              , sourceKindD
                              , txIdD
                              , pconstrOf 0 [claimedIndexD]
                              ]
                    )
                    $ \finish ->
                      pconstr forcedSourceOpt $ \fOptTag fOptFs ->
                        pcaseInt
                          fOptTag
                          [ -- 0: Some(ForcedSource { input_index, output_index, header, membership })
                            pguard (pisNone # txInclusionOpt) $
                              pfieldsN 4 (pconstrFields (pat 0 fOptFs)) $ \case
                                [inIdxD, outIdxD, header, membership] -> \_ ->
                                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                                    pguard (pisNone # move.thread.state) $
                                      popenForcedSubjectV1 move.thread.name header membership $ \subject _ ->
                                        pats [1, 3, 5] (pconstrFields subject) $ \case
                                          [dirD, txIdD, reasonOptD] ->
                                            plet (pasInt # dirD) $ \dir ->
                                              pconstr reasonOptD $ \rOptTag rOptFs ->
                                                pcaseInt
                                                  rOptTag
                                                  [ pconstr (pat 0 rOptFs) $ \rTag rFs ->
                                                      pif
                                                        (rTag #== pconstant outputBelowMinAdaReasonTag)
                                                        ( pnonEmpty rFs $ \idxD more ->
                                                            pnoMore more $
                                                              plet (pasInt # idxD) $ \reasonIdx ->
                                                                pif
                                                                  (reasonIdx #== claimedIndex)
                                                                  (finish # move.nextHash # move.nextState # dir # pconstant (I sourceKindForced) # txIdD)
                                                                  ( pguard (0 #<= claimedIndex #&& claimedIndex #< reasonIdx) $
                                                                      finish # move.nextHash # move.nextState # pconstant directionWrongfulAcceptance # pconstant (I sourceKindForced) # txIdD
                                                                  )
                                                        )
                                                        ( pguard
                                                            ( 0 #<= claimedIndex
                                                                #&& pif
                                                                  (rTag #== 43)
                                                                  ( pfieldsN 2 rFs $ \case
                                                                      [oD, aD] -> \more -> pnoMore more (claimedIndex #<= pasInt # oD #&& 0 #<= pasInt # aD)
                                                                      _ -> \_ -> error "pfieldsN 2 binds two fields"
                                                                  )
                                                                  ( pif
                                                                      (rTag #== 44)
                                                                      (pnonEmpty rFs $ \mD more -> pnoMore more (0 #<= pasInt # mD))
                                                                      (rTag #== 46 #&& pnoMore rFs (pconstant True))
                                                                  )
                                                            )
                                                            (finish # move.nextHash # move.nextState # pconstant directionWrongfulAcceptance # pconstant (I sourceKindForced) # txIdD)
                                                        )
                                                  , finish # move.nextHash # move.nextState # dir # pconstant (I sourceKindForced) # txIdD
                                                  ]
                                          _ -> perror
                                _ -> \_ -> error "pfieldsN 4 binds four fields"
                          , -- 1: None -> expect Some(inclusion) = tx_inclusion
                            pconstr txInclusionOpt $ \tOptTag tOptFs ->
                              pguard (tOptTag #== 0) $
                                nativeTxContinue env hub (pat 0 tOptFs) continue $ \ntx ->
                                  pguard
                                    ( pisNone # ntx.move.thread.state
                                        #&& pmatch ntx.view.validityCode (\case PJust c -> c #== 0; PNothing -> pconstant False)
                                    )
                                    $ finish
                                      # ntx.move.nextHash
                                      # ntx.move.nextState
                                      # pconstant directionWrongfulAcceptance
                                      # pconstant (I sourceKindAccepted)
                                      # pforgetData (pdata ntx.txId)
                          ]
            _ -> \_ -> error "pfieldsN 3 binds three fields"
      )
      ctx

-- Step 02 ---------------------------------------------------------------------

{- | @fraud_proofs/min_ada/step_02.main@.
Parameters, in blueprint order: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@, @reference_script_auth_policy_id@.
-}
minAdaStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
minAdaStep02 = plam $ \step03HashData threadPolicy authPolicyData ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs, txWithdrawals]
    ( \args continue ->
        pats [2, 3, 4] (pconstrFields args) $ \case
          [inIdxD, outIdxD, yieldRefIdxD] ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pconstr move.thread.state $ \optTag _ ->
                pguard (optTag #== 0) $
                  pguard
                    ( pif
                        (move.nextHash #== move.thread.ownHash)
                        -- Kept per D1: `step_02_yields.tx` checks `next_output.address == Script(dispatcher)`
                        -- only on looping transitions, not on `MinAdaTxScan` / `MinAdaTxAbsent` exits.
                        -- Without this `State` cast (7-field `Constr 0`), a prover could route an exiting
                        -- 2-field `MinAdaTxScan` or 1-field `MinAdaTxAbsent` back to `step_02` instead of `step_03`.
                        (pcast step02StateShape move.nextState `pthen` pconstant True)
                        (move.nextHash #== pasByteStr # step03HashData)
                    )
                    $ pinput (pindexFrom0 (pasInt # yieldRefIdxD) (pasList # move.field txReferenceInputs)) $ \_ yieldRef ->
                      poutput yieldRef $ \_ value _ refScript ->
                        pconstr refScript $ \sTag sFields ->
                          pcaseInt
                            sTag
                            [ plet (pasByteStr # pat 0 sFields) $ \scriptHash ->
                                -- L3: Ada entry is first; authPolicy is a script hash.
                                -- No `get_unique_withdraw_redeemer`: L17, a withdrawal from a Plutus
                                -- script has a redeemer (docs/cross-validator-facts.md, "The yield's redeemer").
                                pnonEmpty (pasMap # value) (\_ rest -> pisSingleToken # pconstant minAdaTxYieldRole # 1 # (ptokens # (pasByteStr # authPolicyData) # rest))
                                  #&& pzeroWithdrawalOf # scriptHash # (pasMap # move.field txWithdrawals)
                            ]
          _ -> perror
    )
    ctx

-- Step 02 yield (withdraw) ----------------------------------------------------

{- | @fraud_proofs/min_ada/step_02_yields.tx@.
Parameters, in blueprint order: @dispatcher_script_hash@,
@field_preimage_certificate_policy_id@.

The handler's own redeemer (@YieldMinAdaStep02V1@, fieldless) is not read (D1).
-}
minAdaStep02YieldTx :: Term s (PData :--> PData :--> PData :--> PUnit)
minAdaStep02YieldTx = plam $ \dispatcherHashData certPolicyData ctx ->
  pscriptContext ctx $ \tx _ purpose _ ->
    pcaseInt
      purpose
      [ perror
      , perror
      , plet (pasByteStr # dispatcherHashData) $ \dispatcherHash ->
          pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
            [inputsD, refsD, outputsD, redeemersD] ->
              puniqueDispatch dispatcherHash (pasList # inputsD) $ \ownRef stepDatumData ->
                pconstr (pfindSpendRedeemer # ownRef # (pasMap # redeemersD)) $ \rTag rFs ->
                  pguard (rTag #== 1) $
                    pfieldsN 6 (pconstrFields (pat 0 rFs)) $ \case
                      [gramCpBytesD, walkCpBytesD, _, outputIndexD, _, openingD] -> \_ ->
                        pconstr (pat 1 (pconstrFields stepDatumData)) $ \sOptTag sOptFs ->
                          pguard (sOptTag #== 0) $
                            pfieldsN 7 (pconstrFields (pat 0 sOptFs)) $ \case
                              [gramCpHashD, gramCompleteD, walkCpHashD, dirD, srcKindD, badTxIdD, faultD] -> \_ ->
                                plet (pat 0 (pconstrFields faultD)) $ \badOutputIndexD ->
                                  plet (pasInt # badOutputIndexD) $ \badOutputIndex ->
                                    poutput (pindexFrom0 (pasInt # outputIndexD) (pasList # outputsD)) $ \nextAddr _ nextDatum _ ->
                                      pconstr (pinlineDatum nextDatum) $ \ndTag ndFs ->
                                        pguard (ndTag #== 0) $
                                          pconstr (pat 1 ndFs) $ \noTag noFs ->
                                            pguard (noTag #== 0) $
                                              plet (pat 0 noFs) $ \outputState ->
                                                plet (pconstrOf 2 [dirD]) $ \absentState ->
                                                  pcheck $
                                                    pif
                                                      (badOutputIndex #< 0)
                                                      (outputState #== absentState)
                                                      ( plet (pasByteStr # badTxIdD) $ \badTxId ->
                                                          plet (pasList # refsD) $ \refs ->
                                                            plet (pasByteStr # certPolicyData) $ \certPolicy ->
                                                              plet (pasByteStr # gramCpHashD) $ \gramCpHash ->
                                                                plet (pasByteStr # walkCpHashD) $ \walkCpHash ->
                                                                  plet (pasInt # srcKindD) $ \srcKind ->
                                                                    let mkLoopState gHashD gDoneD wHashD =
                                                                          pconstrOf 0 [gHashD, gDoneD, wHashD, dirD, srcKindD, badTxIdD, pconstrOf 0 [badOutputIndexD]]
                                                                     in plet
                                                                          ( plam $ \fIdx onOpened ->
                                                                              pconstr openingD $ \oTag oFields ->
                                                                                pguard (oTag #== 0) $
                                                                                  pfieldsN 2 oFields $ \case
                                                                                    [compactD, carriageD] -> \_ ->
                                                                                      pverifyTxCompactCborV1 srcKind badTxId (pasByteStr # compactD) $ \compactView ->
                                                                                        pfieldView BodyField Resumable (Verified badTxId compactView) noWitnessSet fIdx carriageD refs certPolicy $ \commitment view ->
                                                                                          onOpened # commitment # view.fvStride # view.fvDeclared # view.fvHeaderLen # view.fvTotal # view.fvProvisional # view.fvRead # view.fvByteAt
                                                                                    _ -> \_ -> perror
                                                                          )
                                                                          $ \openBodyResumable ->
                                                                            plet
                                                                              ( plam $ \onGrammar ->
                                                                                  plet (pasByteStr # gramCpBytesD) $ \cpBytes ->
                                                                                    pdecodeFieldGrammarCheckpoint cpBytes $ \gc ->
                                                                                      pguard
                                                                                        ( pblake2b_256 # (pconstant grammarCheckpointDomain <> cpBytes) #== gramCpHash
                                                                                            #&& gc.gcTxId #== badTxId
                                                                                        )
                                                                                        $ openBodyResumable
                                                                                          # gc.gcFieldIndex
                                                                                          # plam
                                                                                            ( \commitment stride declared headerLen total provisional readRange byteAt ->
                                                                                                let view = FieldView stride declared headerLen total provisional readRange byteAt
                                                                                                 in pguard
                                                                                                      ( pprovisionalFieldItemCount view #== gc.gcDeclared
                                                                                                          #&& gc.gcCommitment #== commitment
                                                                                                          #&& gc.gcTotal #== total
                                                                                                          #&& headerLen #<= gc.gcOffset
                                                                                                          #&& pif
                                                                                                            (gc.gcNext #== gc.gcDeclared)
                                                                                                            (gc.gcOffset #== gc.gcTotal)
                                                                                                            (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
                                                                                                      )
                                                                                                      (onGrammar # stride # headerLen # readRange # byteAt # gc.gcFieldIndex # commitment # total # gc.gcDeclared # gc.gcNext # gc.gcOffset)
                                                                                            )
                                                                              )
                                                                              $ \resumeGrammar ->
                                                                                pif
                                                                                  (pinvert (pfromBoolData # gramCompleteD))
                                                                                  ( pguard (walkCpHash #== mempty) $
                                                                                      plet
                                                                                        ( plam $ \stride _ readRange byteAt fIdx comm total decl next off ->
                                                                                            let view = FieldView stride decl 0 total (pconstant True) readRange byteAt
                                                                                                prior = FieldGrammarCheckpoint badTxId fIdx comm total decl next off
                                                                                             in pcertifyFieldGrammarBudget view prior (pconstant minAdaFieldBatchItems) $ \nextGc ->
                                                                                                  pscriptHashOf nextAddr #== dispatcherHash
                                                                                                    #&& outputState
                                                                                                    #== mkLoopState
                                                                                                      (pforgetData (pdata (pfieldGrammarCheckpointHash nextGc)))
                                                                                                      (pboolData (pfieldGrammarIsComplete nextGc))
                                                                                                      walkCpHashD
                                                                                        )
                                                                                        $ \runGrammar ->
                                                                                          pif
                                                                                            (gramCpHash #== mempty)
                                                                                            ( pguard (pasByteStr # gramCpBytesD #== mempty) $
                                                                                                openBodyResumable
                                                                                                  # pconstant outputsFieldIndex
                                                                                                  # plam
                                                                                                    ( \commitment stride declared headerLen total provisional readRange byteAt ->
                                                                                                        let view = FieldView stride declared headerLen total provisional readRange byteAt
                                                                                                         in plet (pprovisionalFieldItemCount view) $ \decl ->
                                                                                                              runGrammar # stride # headerLen # readRange # byteAt # pconstant outputsFieldIndex # commitment # total # decl # 0 # headerLen
                                                                                                    )
                                                                                            )
                                                                                            (resumeGrammar # runGrammar)
                                                                                  )
                                                                                  ( plet
                                                                                      ( plam $ \stride headerLen readRange byteAt fIdx total count next off ->
                                                                                          let view = FieldView stride count headerLen total (pconstant False) readRange byteAt
                                                                                              prior = FieldWalkCheckpoint badTxId fIdx total count next off
                                                                                           in plet (badOutputIndex - next) $ \remaining ->
                                                                                                pguard (0 #<= remaining) $
                                                                                                  pif
                                                                                                    (pwalkRemaining prior #<= remaining)
                                                                                                    (outputState #== absentState)
                                                                                                    ( pif
                                                                                                        (pconstant minAdaFieldBatchItems #<= remaining)
                                                                                                        ( pwalkSkip view prior (pconstant minAdaFieldBatchItems) $ \nextWc ->
                                                                                                            pscriptHashOf nextAddr #== dispatcherHash
                                                                                                              #&& outputState
                                                                                                              #== mkLoopState
                                                                                                                gramCpHashD
                                                                                                                (pconstant (Constr 1 []))
                                                                                                                (pforgetData (pdata (pfieldWalkCheckpointHash nextWc)))
                                                                                                        )
                                                                                                        ( pwalkSkip view prior remaining $ \atTarget ->
                                                                                                            pwalkNext view atTarget $ \outputCbor _ ->
                                                                                                              let neutralSubject =
                                                                                                                    pforgetData $
                                                                                                                      pconstrBuiltin
                                                                                                                        # 0
                                                                                                                        # ( pconsBuiltin
                                                                                                                              # pconstant (I 1)
                                                                                                                              # ( pconsBuiltin
                                                                                                                                    # pconstant (I 0)
                                                                                                                                    # ( pconsBuiltin
                                                                                                                                          # pconstant (I 0)
                                                                                                                                          # (pconsBuiltin # badTxIdD # pconstant @(PBuiltinList PData) [B "", Constr 1 []])
                                                                                                                                      )
                                                                                                                                )
                                                                                                                          )
                                                                                                               in outputState #== pconstrOf 0 [dirD, pinitialScanV1 # neutralSubject # badOutputIndexD # outputCbor]
                                                                                                        )
                                                                                                    )
                                                                                      )
                                                                                      $ \runWalk ->
                                                                                        pif
                                                                                          (walkCpHash #== mempty)
                                                                                          ( pguard (pasByteStr # walkCpBytesD #== mempty) $
                                                                                              resumeGrammar
                                                                                                # plam
                                                                                                  ( \stride headerLen readRange byteAt fIdx _ total decl next off ->
                                                                                                      pguard (next #== decl #&& off #== total) $
                                                                                                        runWalk # stride # headerLen # readRange # byteAt # fIdx # total # decl # 0 # headerLen
                                                                                                  )
                                                                                          )
                                                                                          ( plet (pasByteStr # walkCpBytesD) $ \cpBytes ->
                                                                                              pdecodeFieldWalkCheckpoint cpBytes $ \wc ->
                                                                                                pguard
                                                                                                  ( pblake2b_256 # (pconstant checkpointDomain <> cpBytes) #== walkCpHash
                                                                                                      #&& wc.wcTxId #== badTxId
                                                                                                  )
                                                                                                  $ openBodyResumable
                                                                                                    # wc.wcFieldIndex
                                                                                                    # plam
                                                                                                      ( \_ stride declared headerLen total provisional readRange byteAt ->
                                                                                                          let view = FieldView stride declared headerLen total provisional readRange byteAt
                                                                                                           in pguard (pcheckpointIsBoundToView view wc) $
                                                                                                                runWalk # stride # headerLen # readRange # byteAt # wc.wcFieldIndex # wc.wcTotal # wc.wcItemCount # wc.wcNext # wc.wcOffset
                                                                                                      )
                                                                                          )
                                                                                  )
                                                      )
                              _ -> \_ -> error "pfieldsN 7 binds seven fields"
                      _ -> \_ -> error "pfieldsN 6 binds six fields"
            _ -> perror
      ]

-- Step 03 ---------------------------------------------------------------------

{- | @fraud_proofs/min_ada/step_03.main@.
Parameters, in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@.

In @MinAdaTxScan@, advances up to 4 envelope-scan steps while chunk index and
token/payload stage stay constant. Step 1 validates @state_is_well_formed_v1@
and authenticates @window@ against @chunk_hashes@; steps 2..4 reuse that proof
(since well-formedness is preserved by 'pstepWellFormed' and the same
@(chunkIndex, tokenStage)@ authenticates the exact same window slices).
-}
minAdaStep03 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
minAdaStep03 env = plam $ \step04HashData threadPolicy ctx ->
  classicStep
    threadPolicy
    []
    ( \args continue ->
        pfieldsN 3 (pconstrFields args) $ \case
          [windowD, inIdxD, outIdxD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pconstr move.thread.state $ \optTag optFs ->
                pguard (optTag #== 0) $
                  pconstr (pat 0 optFs) $ \stTag stFs ->
                    pcaseInt
                      stTag
                      [ -- 0: MinAdaTxScan { direction, scan }
                        pats [0, 1] stFs $ \case
                          [dirD, scanD] ->
                            pfieldsN 7 (pconstrFields scanD) $ \case
                              [subjectD, outputIndexD, itemLengthD, itemHashD, chunkHashesD, controlD, outcomeD] -> \_ ->
                                pguard (pasInt # outcomeD #== pconstant outcomeScanning #&& pstateIsWellFormedV1 # scanD) $
                                  plet (pasInt # itemLengthD) $ \itemLength ->
                                    plet (pfromControlData controlD) $ \control0 ->
                                      plet
                                        ( plam $ \ctrl ->
                                            move.nextHash #== move.thread.ownHash
                                              #&& move.nextState #== pconstrOf 1 [dirD, itemLengthD, pat 6 (pto ctrl)]
                                        )
                                        $ \emitDescriptor ->
                                          plet
                                            ( plam $ \ctrl ->
                                                move.nextHash #== move.thread.ownHash
                                                  #&& move.nextState
                                                  #== pconstrOf
                                                    0
                                                    [ dirD
                                                    , pconstrOf 0 [subjectD, outputIndexD, itemLengthD, itemHashD, chunkHashesD, ptoControlData ctrl, pconstant (I outcomeScanning)]
                                                    ]
                                            )
                                            $ \emitScan ->
                                              plet
                                                ( plam $ \d ->
                                                    pasInt # d #== pconstant directionWrongfulRejection
                                                      #&& move.nextHash #== pasByteStr # step04HashData
                                                      #&& move.nextState #== pconstant (Constr 0 [])
                                                )
                                                $ \exitNonCanon ->
                                                  pnonEmpty (pto control0) $ \_ after0 ->
                                                    pnonEmpty after0 $ \stage0D after1 ->
                                                      pnonEmpty after1 $ \cursor0D _ ->
                                                        plet (pasInt # stage0D) $ \stage0 ->
                                                          plet (pasInt # cursor0D) $ \cursor0 ->
                                                            pif
                                                              (stage0 #== pconstant stageOptionalField #&& cursor0 #== itemLength)
                                                              -- Finish step: window unread; stage moves 4 -> 7, so batch stops after step 1.
                                                              ( pmatch (pfinishWellFormed # control0 # itemLength) $ \case
                                                                  PNothing -> exitNonCanon # dirD
                                                                  PJust nextCtrl ->
                                                                    pif
                                                                      (pterminalIsExactWellFormed # nextCtrl # itemLength)
                                                                      (emitDescriptor # nextCtrl)
                                                                      (emitScan # nextCtrl)
                                                              )
                                                              ( pif
                                                                  (cursor0 #< itemLength)
                                                                  ( plet (pdiv # cursor0 # pconstant scanChunkBytes) $ \chunkIndex0 ->
                                                                      plet (chunkIndex0 * pconstant scanChunkBytes) $ \chunkStart0 ->
                                                                        plet (itemLength - chunkStart0) $ \remAfterStart ->
                                                                          plet (pminInt (pconstant scanChunkBytes) remAfterStart) $ \currentLength ->
                                                                            plet (remAfterStart - currentLength) $ \remAfterCurr ->
                                                                              plet (stage0 #<= pconstant stageOptionalField) $ \tokenStage0 ->
                                                                                plet
                                                                                  ( pif
                                                                                      (tokenStage0 #&& 0 #< remAfterCurr)
                                                                                      (pminInt (pconstant scanChunkBytes) remAfterCurr)
                                                                                      0
                                                                                  )
                                                                                  $ \nextLength ->
                                                                                    plet (pasByteStr # windowD) $ \window ->
                                                                                      pguard (pverifyScanWindow (pasList # chunkHashesD) chunkIndex0 currentLength nextLength window) $
                                                                                        let batchLoop = pfix $ \self -> plam $ \rem ctrl ->
                                                                                              pnonEmpty (pto ctrl) $ \_ r0 ->
                                                                                                pnonEmpty r0 $ \stD r1 ->
                                                                                                  pnonEmpty r1 $ \cuD _ ->
                                                                                                    plet (pasInt # stD) $ \st ->
                                                                                                      plet (pasInt # cuD) $ \cu ->
                                                                                                        pif
                                                                                                          ( 0 #< rem
                                                                                                              #&& pdiv # cu # pconstant scanChunkBytes #== chunkIndex0
                                                                                                              #&& (st #<= pconstant stageOptionalField) #== tokenStage0
                                                                                                          )
                                                                                                          ( pmatch
                                                                                                              ( pif
                                                                                                                  (st #== pconstant stageOptionalField #&& cu #== itemLength)
                                                                                                                  (pfinishWellFormed # ctrl # itemLength)
                                                                                                                  ( pif
                                                                                                                      (cu #< itemLength)
                                                                                                                      (pstepWellFormed # ctrl # itemLength # window # (cu - chunkStart0))
                                                                                                                      (pcon PNothing)
                                                                                                                  )
                                                                                                              )
                                                                                                              $ \case
                                                                                                                PNothing -> exitNonCanon # dirD
                                                                                                                PJust ctrl' ->
                                                                                                                  pif
                                                                                                                    (pterminalIsExactWellFormed # ctrl' # itemLength)
                                                                                                                    (emitDescriptor # ctrl')
                                                                                                                    (self # (rem - 1) # ctrl')
                                                                                                          )
                                                                                                          (emitScan # ctrl)
                                                                                         in pmatch (pstepWellFormed # control0 # itemLength # window # (cursor0 - chunkStart0)) $ \case
                                                                                              PNothing -> exitNonCanon # dirD
                                                                                              PJust ctrl1 ->
                                                                                                pif
                                                                                                  (pterminalIsExactWellFormed # ctrl1 # itemLength)
                                                                                                  (emitDescriptor # ctrl1)
                                                                                                  (batchLoop # pconstant @PInteger (minAdaScanBatchSteps - 1) # ctrl1)
                                                                  )
                                                                  (exitNonCanon # dirD)
                                                              )
                              _ -> \_ -> error "pfieldsN 7 binds seven fields"
                          _ -> perror
                      , -- 1: MinAdaTxDescriptor { direction, total_length, lovelace }
                        pats [0, 1, 2] stFs $ \case
                          [dirD, totalLenD, lovelaceD] ->
                            move.nextHash #== pasByteStr # step04HashData
                              #&& move.nextState #== pconstant (Constr 0 [])
                              #&& plet (pconstant env.coinsPerUtxoByte * (pconstant minAdaOutputOverheadBytes + pasInt # totalLenD) #<= pasInt # lovelaceD)
                                ( \meets ->
                                    plet (pasInt # dirD) $ \dir ->
                                      pif (dir #== 1) meets (dir #== 0 #&& pinvert meets)
                                )
                          _ -> perror
                      , -- 2: MinAdaTxAbsent { direction }
                        move.nextHash #== pasByteStr # step04HashData
                          #&& move.nextState #== pconstant (Constr 0 [])
                          #&& pasInt # pat 0 stFs #== pconstant directionWrongfulRejection
                      ]
          _ -> \_ -> error "pfieldsN 3 binds three fields"
    )
    ctx
