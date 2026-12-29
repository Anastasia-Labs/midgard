{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The thirteen union validators of the @value_not_preserved@ fault-proof
family (P068+P069):

* @union_accepted_source.main@ ('valueNotPreservedUnionAcceptedSource', takes 'Env')
* @union_forced_source.main@ ('valueNotPreservedUnionForcedSource')
* @union_event.main@ ('valueNotPreservedUnionEvent')
* @union_pre_state.main@ ('valueNotPreservedUnionPreState')
* @union_inputs.main@ ('valueNotPreservedUnionInputs')
* @union_input_value.main@ ('valueNotPreservedUnionInputValue')
* @union_assets.main@ ('valueNotPreservedUnionAssets')
* @union_field_grammar.main@ ('valueNotPreservedUnionFieldGrammar')
* @union_outputs.main@ ('valueNotPreservedUnionOutputs')
* @union_output_scan.main@ ('valueNotPreservedUnionOutputScan')
* @union_mint.main@ ('valueNotPreservedUnionMint')
* @union_update.main@ ('valueNotPreservedUnionUpdate')
* @union_terminal.main@ ('valueNotPreservedUnionTerminal')

Off-chain decoder audit: @demo/midgard-fault-proofs/src/value-not-preserved/@
decodes no spend redeemers. All validators enforce D2 same-name sibling-thread
uniqueness via "Midgard.FaultProof.Step" / 'Midgard.FaultProof.Thread.pthreadInput'.
-}
module Midgard.FaultProof.ValueNotPreserved.Union (
  valueNotPreservedUnionAcceptedSource,
  valueNotPreservedUnionForcedSource,
  valueNotPreservedUnionEvent,
  valueNotPreservedUnionPreState,
  valueNotPreservedUnionInputs,
  valueNotPreservedUnionInputValue,
  valueNotPreservedUnionAssets,
  valueNotPreservedUnionFieldGrammar,
  valueNotPreservedUnionOutputs,
  valueNotPreservedUnionOutputScan,
  valueNotPreservedUnionMint,
  valueNotPreservedUnionUpdate,
  valueNotPreservedUnionTerminal,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Common (transitionStepSchemaVersionV1)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  mintFieldIndex,
  outputsFieldIndex,
  popenedFieldGrammarCertification,
  popenedFieldView,
  presumeOpenedFieldGrammarCertification,
  presumeOpenedFieldWalk,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxStep)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep)
import Midgard.FaultProof.Substrate.Proof (popenForcedSubjectV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.FaultProof.ValueNotPreserved (
  papplyContribution,
  pclaimedAssetIsWellFormed,
  pfraudCategoryIsValueNotPreserved,
  pterminalClaimHolds,
  valueNotPreservedReasonTag,
 )
import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, poutput, txReferenceInputs)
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
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), passetLeafHash, pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Scan (
  PScanControl,
  pfinishWellFormed,
  pfromControlData,
  pinitialControl,
  pstepWellFormed,
  pterminalIsExactWellFormed,
  ptoControlData,
 )
import Midgard.Lib.Mpf (pnullHash)
import Midgard.Lib.Mpf.Proof qualified as MpfProof
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Codec.Heads (
  pdecodeCanonicalBytesAt,
  pdecodeCanonicalIntAt,
  pdecodeCanonicalMapHeaderAt,
 )
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.FieldAccess (chunkBytesK, prawCarriageBytes)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..), preadChunkedRange)
import Midgard.Lib.NativeTx.MachineWalk.Advance (
  pspendInputAt,
  pspendInputCount,
  pwalkIsComplete,
  pwalkNextExtent,
 )
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  pcertifyFieldGrammarBudget,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  pwalkAtStartWithCount,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Midgard.Lib.TransitionTrace (
  peventCount,
  eventToStepRootDomain,
  pverifyRootMembershipWithBytesOf,
  transitionTraceRootDomain,
 )
import Midgard.Lib.ValidationMerkle (pfrontierCommitment, pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Shared helpers --------------------------------------------------------------

-- | Unpack @Some(state)@ from a step datum's @data@ field.
pexpectState :: Term s PData -> (Term s PData -> Term s r) -> Term s r
pexpectState optD k =
  pconstr optD $ \tag fs -> pguard (tag #== 0) (k (pat 0 fs))

-- | Unpack @FoldState { balance, continuation }@.
pfoldState :: Term s PData -> (Term s PData -> Term s PData -> Term s r) -> Term s r
pfoldState stD k =
  pfieldsN 2 (pconstrFields stD) $ \case
    [balD, contD] -> \_ -> k balD contD
    _ -> \_ -> perror

-- | @BodyAnchor@ for a @BalanceState@: forced claims (tags 1, 2) -> kind 1, else 0.
pbalanceAnchor :: Term s PData -> (Anchor s -> Term s r) -> Term s r
pbalanceAnchor balD k =
  pats [0, 1] (pconstrFields balD) $ \case
    [txIdD, claimD] ->
      k (BodyAnchor (pasByteStr # txIdD) (pif (pconstr claimD (\t _ -> t #== 1 #|| t #== 2)) 1 0))
    _ -> perror

-- | Check an @Option<ByteArray>@ ordering predecessor: @None@ or @before < current@.
porderedAfterOpt :: Term s PData -> Term s PByteString -> Term s PBool
porderedAfterOpt prevOptD cur =
  pconstr prevOptD $ \tag fs ->
    pcaseInt tag [pasByteStr # pat 0 fs #< cur, pconstant True]

-- | Minimum of two integers.
pminInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminInt a b = pif (a #< b) a b

-- =============================================================================
-- 1. union_accepted_source.main
--    params: event_hash, thread_policy, hub_oracle (Env-parameterized)

valueNotPreservedUnionAcceptedSource ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionAcceptedSource env = plam $ \eventHashD threadPolicy hubOracle ctx ->
  nativeTxStep
    env
    threadPolicy
    hubOracle
    []
    ( \ntx ->
        pexpectState ntx.move.thread.state $ \claimD ->
          pconstr claimD $ \cTag cFs ->
            pguard (cTag #== 0) $
              pguard (pclaimedAssetIsWellFormed (pat 0 cFs)) $
                pmatch ntx.view.validityCode $ \case
                  PNothing -> pconstant False
                  PJust code ->
                    code #== 0
                      #&& pats
                        [6, 7, 8, 9, 10, 11]
                        ntx.header
                        ( \case
                            [traceRootD, eventRootD, wd, fc, l2, dep] ->
                              let txIdD = pB ntx.txId
                                  eventKeyD = pconstrOf 2 [txIdD]
                               in ntx.move.nextHash #== pasByteStr # eventHashD
                                    #&& ntx.move.nextState
                                      #== pconstrOf
                                        0
                                        [ txIdD
                                        , claimD
                                        , pI ntx.view.body.fee
                                        , eventKeyD
                                        , eventRootD
                                        , pI (peventCount wd fc l2 dep)
                                        , traceRootD
                                        ]
                            _ -> perror
                        )
    )
    ctx

-- =============================================================================
-- 2. union_forced_source.main
--    params: event_hash, thread_policy

valueNotPreservedUnionForcedSource ::
  Term s (PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionForcedSource = plam $ \eventHashD threadPolicy ctx ->
  classicStep
    threadPolicy
    []
    ( \action continue ->
        pfieldsN 4 (pconstrFields action) $ \case
          [inIdxD, outIdxD, headerD, membershipD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \claimD ->
                pconstr claimD $ \cTag cFs ->
                  plet (cTag #== 2) $ \isImbalance ->
                    pguard
                      ( pif
                          isImbalance
                          ( -- 2: ForcedAcceptedImbalance { asset, direction }
                            pfieldsN 2 cFs $ \case
                              [assetD, dirD] -> \rest ->
                                pnoMore rest $
                                  pclaimedAssetIsWellFormed assetD
                                    #&& pconstr dirD (\dTag dFs -> pnoMore dFs (dTag #== 0 #|| dTag #== 1))
                              _ -> \_ -> perror
                          )
                          -- 1: ForcedConservation
                          (cTag #== 1 #&& pisEmpty cFs)
                      )
                      $ popenForcedSubjectV1 move.thread.name headerD membershipD
                      $ \subjectD view ->
                        -- Freshly opened subject is canonical:
                        -- * ForcedConservation (1): require Some(ValueNotPreserved) (arm 46, Direction B).
                        -- * ForcedAcceptedImbalance (2): require None (ForcedTxValid, Direction A).
                        pconstr (pat 5 (pconstrFields subjectD)) $ \rOptTag rOptFs ->
                          pguard
                            ( pif
                                isImbalance
                                (rOptTag #== 1)
                                ( rOptTag #== 0
                                    #&& pconstr (pat 0 rOptFs) (\rTag rFs -> rTag #== pconstant valueNotPreservedReasonTag #&& pisEmpty rFs)
                                )
                            )
                            $ pats [6, 7, 8, 9, 10, 11] (pconstrFields headerD)
                            $ \case
                              [traceRootD, eventRootD, wd, fc, l2, dep] ->
                                let eventKeyD = pconstrOf 1 [pat 1 (pconstrFields membershipD)]
                                 in move.nextHash #== pasByteStr # eventHashD
                                      #&& move.nextState
                                        #== pconstrOf
                                          0
                                          [ pat 3 (pconstrFields subjectD)
                                          , claimD
                                          , pI view.body.fee
                                          , eventKeyD
                                          , eventRootD
                                          , pI (peventCount wd fc l2 dep)
                                          , traceRootD
                                          ]
                              _ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 3. union_event.main
--    params: pre_state_hash, thread_policy

valueNotPreservedUnionEvent ::
  Term s (PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionEvent = plam $ \preStateHashD threadPolicy ctx ->
  classicStep
    threadPolicy
    []
    ( \action continue ->
        pfieldsN 3 (pconstrFields action) $ \case
          [inIdxD, outIdxD, membershipD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfieldsN 7 (pconstrFields stateD) $ \case
                  [txIdD, claimD, feeD, eventKeyD, eventRootD, eventCntD, traceRootD] -> \_ ->
                    pconstr eventKeyD $ \ekTag _ ->
                      -- Only ForcedTransactionEventKey (1) and L2TransactionEventKey (2),
                      -- whose constructor tags equal TransitionPhase (1 and 2).
                      pguard (ekTag #== 1 #|| ekTag #== 2) $
                        pats [4, 5] (pconstrFields membershipD) $ \case
                          [mKeyD, mValD] ->
                            plet (pasInt # eventCntD) $ \eventCnt ->
                              pverifyRootMembershipWithBytesOf eventToStepRootDomain
                                # membershipD
                                # (pasByteStr # eventRootD)
                                # eventCnt
                                # (pserialiseData # mKeyD)
                                # (pserialiseData # mValD)
                                #&& mKeyD #== eventKeyD
                                #&& pfieldsN
                                  2
                                  (pconstrFields mValD)
                                  ( \case
                                      [stepIdxD, phaseD] -> \_ ->
                                        plet (pasInt # stepIdxD) $ \stepIdx ->
                                          pconstr phaseD (\pTag pFs -> pTag #== ekTag #&& pisEmpty pFs)
                                            #&& 0 #<= stepIdx
                                            #&& stepIdx #< eventCnt
                                            #&& move.nextHash #== pasByteStr # preStateHashD
                                            #&& move.nextState
                                              #== pconstrOf
                                                0
                                                [ txIdD
                                                , claimD
                                                , feeD
                                                , eventKeyD
                                                , traceRootD
                                                , eventCntD
                                                , stepIdxD
                                                ]
                                      _ -> \_ -> perror
                                  )
                          _ -> perror
                  _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 4. union_pre_state.main
--    params: inputs_hash, thread_policy

valueNotPreservedUnionPreState ::
  Term s (PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionPreState = plam $ \inputsHashD threadPolicy ctx ->
  classicStep
    threadPolicy
    []
    ( \action continue ->
        pfieldsN 3 (pconstrFields action) $ \case
          [inIdxD, outIdxD, membershipD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfieldsN 7 (pconstrFields stateD) $ \case
                  [txIdD, claimD, feeD, eventKeyD, traceRootD, traceCntD, stepIdxD] -> \_ ->
                    pconstr eventKeyD $ \ekTag _ ->
                      pguard (ekTag #== 1 #|| ekTag #== 2) $
                        pats [4, 5] (pconstrFields membershipD) $ \case
                          [mKeyD, transD] ->
                            plet (pasInt # stepIdxD) $ \stepIdx ->
                              pverifyRootMembershipWithBytesOf transitionTraceRootDomain
                                # membershipD
                                # (pasByteStr # traceRootD)
                                # (pasInt # traceCntD)
                                # (pserialiseData # mKeyD)
                                # (pserialiseData # transD)
                                #&& pasInt # mKeyD #== stepIdx
                                #&& pats
                                  [0, 1, 2, 3, 4]
                                  (pconstrFields transD)
                                  ( \case
                                      [schemaVerD, tStepIdxD, tEventKeyD, tPhaseD, preUtxosRootD] ->
                                        pasInt # tStepIdxD #== stepIdx
                                          #&& pasInt # schemaVerD #== pconstant transitionStepSchemaVersionV1
                                          #&& tEventKeyD #== eventKeyD
                                          #&& pconstr tPhaseD (\pTag pFs -> pTag #== ekTag #&& pisEmpty pFs)
                                          #&& move.nextHash #== pasByteStr # inputsHashD
                                          #&& move.nextState
                                            #== pconstrOf
                                              0
                                              [ pconstrOf
                                                  0
                                                  [ txIdD
                                                  , claimD
                                                  , preUtxosRootD
                                                  , pI (0 - pasInt # feeD)
                                                  , pB pnullHash
                                                  ]
                                              , pconstrOf 0 [pconstant (I 0)]
                                              ]
                                      _ -> perror
                                  )
                          _ -> perror
                  _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 5. union_inputs.main
--    params: input_value_hash, field_grammar_hash, field_cert_policy, thread_policy

valueNotPreservedUnionInputs ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionInputs = plam $ \inputValueHashD fieldGrammarHashD certPolicyD threadPolicy ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pfieldsN 3 (pconstrFields action) $ \case
          [inIdxD, outIdxD, openingD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfoldState stateD $ \balD contD ->
                  pbalanceAnchor balD $ \anchor ->
                    popenedFieldView openingD anchor (pconstant spendInputsFieldIndex) (pasList # move.field txReferenceInputs) (pasByteStr # certPolicyD) $ \view ->
                      plet (pasInt # pat 0 (pconstrFields contD)) $ \cursor ->
                        plet (pspendInputCount view) $ \count ->
                          pguard (0 #<= cursor #&& cursor #<= count) $
                            pif
                              (cursor #< count)
                              ( pspendInputAt view cursor $ \inp ->
                                  let selectedD =
                                        pconstrOf
                                          0
                                          [ pconstrOf 0 [pB inp.inputTxId, pI inp.inputOutputIndex]
                                          , pI cursor
                                          , pB move.thread.ownHash
                                          ]
                                   in move.nextHash #== pasByteStr # inputValueHashD
                                        #&& move.nextState #== pconstrOf 0 [balD, selectedD]
                              )
                              ( move.nextHash #== pasByteStr # fieldGrammarHashD
                                  #&& move.nextState
                                    #== pconstrOf
                                      0
                                      [ balD
                                      , pconstrOf 0 [pconstant (I outputsFieldIndex), pconstant (Constr 1 [])]
                                      ]
                              )
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 6. union_input_value.main
--    params: union_assets_hash, thread_policy

valueNotPreservedUnionInputValue ::
  Term s (PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionInputValue = plam $ \unionAssetsHashD threadPolicy ctx ->
  classicStep
    threadPolicy
    []
    ( \action continue ->
        pfieldsN 4 (pconstrFields action) $ \case
          [inIdxD, outIdxD, descCborD, proofD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfoldState stateD $ \balD contD ->
                  pfieldsN 5 (pconstrFields balD) $ \case
                    [txIdD, claimD, preRootD, lovelaceD, assetRootD] -> \_ ->
                      pfieldsN 3 (pconstrFields contD) $ \case
                        [inpD, cursorD, selHashD] -> \_ ->
                          pfieldsN 2 (pconstrFields inpD) $ \case
                            [iTxIdD, iOutIdxD] -> \_ ->
                              plet (pasByteStr # descCborD) $ \descCbor ->
                                pguard
                                  ( MpfProof.phas
                                      # (pasByteStr # preRootD)
                                      # pencodeMidgardTxInput (pasByteStr # iTxIdD) (pasInt # iOutIdxD)
                                      # descCbor
                                      # (pasList # proofD)
                                  )
                                  $ pmatch (pdecodeCommitment # descCbor)
                                  $ \desc ->
                                    let nextBalD =
                                          pconstrOf
                                            0
                                            [ txIdD
                                            , claimD
                                            , preRootD
                                            , pI (pasInt # lovelaceD + desc.lovelace)
                                            , assetRootD
                                            ]
                                        cursorOutD =
                                          pconstrOf
                                            0
                                            [ pI desc.assetCount
                                            , pB desc.assetFrontierCommitment
                                            , pconstant (I 0)
                                            , pconstant (I 1)
                                            , selHashD
                                            , pconstrOf 0 [pI (pasInt # cursorD + 1)]
                                            ]
                                     in move.nextHash #== pasByteStr # unionAssetsHashD
                                          #&& move.nextState #== pconstrOf 0 [nextBalD, cursorOutD]
                            _ -> \_ -> perror
                        _ -> \_ -> perror
                    _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 7. union_assets.main
--    params: union_update_hash, thread_policy

valueNotPreservedUnionAssets ::
  Term s (PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionAssets = plam $ \unionUpdateHashD threadPolicy ctx ->
  classicStep
    threadPolicy
    []
    ( \action continue ->
        pfieldsN 3 (pconstrFields action) $ \case
          [inIdxD, outIdxD, actD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfoldState stateD $ \balD contD ->
                  pfieldsN 6 (pconstrFields contD) $ \case
                    [countD, frontierCommD, cursorD, qtySignD, nextHashD, nextContD] -> \_ ->
                      plet (pasInt # countD) $ \count ->
                        plet (pasInt # cursorD) $ \cursor ->
                          pconstr actD $ \aTag aFs ->
                            pcaseInt
                              aTag
                              [ -- 0: Select { policy_id, asset_name, quantity, peaks, siblings }
                                pfieldsN 5 aFs $ \case
                                  [polD, nmD, qtyD, peaksD, sibsD] -> \_ ->
                                    plet (pasByteStr # polD) $ \pol ->
                                      plet (pasByteStr # nmD) $ \nm ->
                                        plet (pasInt # qtyD) $ \qty ->
                                          plet (pasList # peaksD) $ \peaks ->
                                            cursor #< count
                                              #&& pfrontierCommitment # count # peaks #== pasByteStr # frontierCommD
                                              #&& pverifyMembership # count # peaks # cursor # (passetLeafHash # pol # nm # qty) # (pasList # sibsD)
                                              #&& move.nextHash #== pasByteStr # unionUpdateHashD
                                              #&& move.nextState
                                                #== pconstrOf
                                                  0
                                                  [ balD
                                                  , pconstrOf
                                                      0
                                                      [ pB (pol <> nm)
                                                      , pI (pasInt # qtySignD * qty)
                                                      , pB move.thread.ownHash
                                                      , pconstrOf 0 [countD, frontierCommD, pI (cursor + 1), qtySignD, nextHashD, nextContD]
                                                      ]
                                                  ]
                                  _ -> \_ -> perror
                              , -- 1: Finish
                                cursor #== count
                                  #&& move.nextHash #== pasByteStr # nextHashD
                                  #&& move.nextState #== pconstrOf 0 [balD, nextContD]
                              ]
                    _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 8. union_field_grammar.main
--    params: outputs_hash, mint_hash, field_cert_policy, thread_policy

valueNotPreservedUnionFieldGrammar ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionFieldGrammar = plam $ \outputsHashD mintHashD certPolicyD threadPolicy ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pfieldsN 4 (pconstrFields action) $ \case
          [inIdxD, outIdxD, openingD, cpBytesD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfoldState stateD $ \balD contD ->
                  pfieldsN 2 (pconstrFields contD) $ \case
                    [fieldIdxD, cpHashOptD] -> \_ ->
                      plet (pasInt # fieldIdxD) $ \fieldIdx ->
                        pguard (fieldIdx #== pconstant outputsFieldIndex #|| fieldIdx #== pconstant mintFieldIndex) $
                          pbalanceAnchor balD $ \anchor ->
                            plet (pasList # move.field txReferenceInputs) $ \refs ->
                              plet (pasByteStr # certPolicyD) $ \certPolicy ->
                                plet
                                  ( plam $ \readRange byteAt headerLen txId fi comm tot dec next off ->
                                      let view = FieldView 0 dec headerLen tot (pconstant True) readRange byteAt
                                          checkpoint = FieldGrammarCheckpoint txId fi comm tot dec next off
                                       in pcertifyFieldGrammarBudget view checkpoint 16 $ \advanced ->
                                            pif
                                              (pfieldGrammarIsComplete advanced)
                                              ( -- Equivalent to Aiken's opened_certified_field_walk_from_grammar on the
                                                -- just-certified view & complete checkpoint without re-opening the door.
                                                let start = pwalkAtStartWithCount advanced.gcTxId advanced.gcFieldIndex view advanced.gcDeclared
                                                    cursorD = pconstrOf 0 [fieldIdxD, pB (pfieldWalkCheckpointHash start), pB move.thread.ownHash]
                                                 in pif
                                                      (fieldIdx #== pconstant outputsFieldIndex)
                                                      ( move.nextHash #== pasByteStr # outputsHashD
                                                          #&& move.nextState #== pconstrOf 0 [balD, cursorD]
                                                      )
                                                      ( move.nextHash #== pasByteStr # mintHashD
                                                          #&& move.nextState
                                                            #== pconstrOf
                                                              0
                                                              [ balD
                                                              , pconstrOf 0 [cursorD, pconstant (Constr 1 []), pconstant (Constr 1 [])]
                                                              ]
                                                      )
                                              )
                                              ( move.nextHash #== move.thread.ownHash
                                                  #&& move.nextState
                                                    #== pconstrOf
                                                      0
                                                      [ balD
                                                      , pconstrOf 0 [fieldIdxD, pconstrOf 0 [pB (pfieldGrammarCheckpointHash advanced)]]
                                                      ]
                                              )
                                  )
                                  $ \afterOpen ->
                                    let finishWith view checkpoint =
                                          afterOpen
                                            # view.fvRead
                                            # view.fvByteAt
                                            # view.fvHeaderLen
                                            # checkpoint.gcTxId
                                            # checkpoint.gcFieldIndex
                                            # checkpoint.gcCommitment
                                            # checkpoint.gcTotal
                                            # checkpoint.gcDeclared
                                            # checkpoint.gcNext
                                            # checkpoint.gcOffset
                                     in pconstr cpHashOptD $ \optTag optFs ->
                                          pcaseInt
                                            optTag
                                            [ -- 0: Some(hash) -> resume
                                              presumeOpenedFieldGrammarCertification openingD anchor fieldIdx (pasByteStr # pat 0 optFs) (pasByteStr # cpBytesD) refs certPolicy finishWith
                                            , -- 1: None -> open fresh
                                              pguard (pasByteStr # cpBytesD #== pconstant "") $
                                                popenedFieldGrammarCertification openingD anchor fieldIdx refs certPolicy finishWith
                                            ]
                    _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 9. union_outputs.main
--    params: output_scan_hash, field_cert_policy, thread_policy

-- | @union_field_chunks.hashes(bytes, offset)@ returning @List<Data>@ (@B digest@).
phashChunks :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PData)
phashChunks = phoistAcyclic $ pfix $ \self -> plam $ \bs total off ->
  pif
    (off #== total)
    (pcon PNil)
    ( plet (total - off) $ \rem' ->
        plet (pminInt rem' (pconstant chunkBytesK)) $ \sz ->
          pconsBuiltin
            # pB (pblake2b_256 # (psliceBS # off # sz # bs))
            # (self # bs # total # (off + sz))
    )

-- | @authenticated_chunk_hashes(view)@ from the authenticated opening's carriage.
pcarriageChunkHashes ::
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData
pcarriageChunkHashes openingD refs =
  let carriageD = pat 1 (pconstrFields openingD)
   in pconstr carriageD $ \tier fs ->
        pcaseInt
          tier
          [ -- 0: Inline { preimage }
            plet (pasByteStr # pat 0 fs) $ \bs ->
              plistData # (phashChunks # bs # (plengthBS # bs) # 0)
          , -- 1: RawReference { reference_index }
            plet (prawCarriageBytes refs (pasInt # pat 0 fs)) $ \bs ->
              plistData # (phashChunks # bs # (plengthBS # bs) # 0)
          , -- 2: Certified { certificate_reference_index, chunk_reference_indices }
            -- Certificate datum already authenticated by presumeOpenedFieldWalk; field 5 is chunk_digests.
            pinput (pindexFrom0 (pasInt # pat 0 fs) refs) $ \_ out ->
              poutput out $ \_ _ datum _ ->
                pat 5 (pconstrFields (pinlineDatum datum))
          ]

valueNotPreservedUnionOutputs ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionOutputs = plam $ \outputScanHashD certPolicyD threadPolicy ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pfieldsN 4 (pconstrFields action) $ \case
          [inIdxD, outIdxD, openingD, cpBytesD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfoldState stateD $ \balD contD ->
                  pfieldsN 3 (pconstrFields contD) $ \case
                    [fieldIdxD, cpHashD, gramHashD] -> \_ ->
                      pguard (pasInt # fieldIdxD #== pconstant outputsFieldIndex) $
                        pbalanceAnchor balD $ \anchor ->
                          plet (pasList # move.field txReferenceInputs) $ \refs ->
                            presumeOpenedFieldWalk openingD anchor (pconstant outputsFieldIndex) (pasByteStr # cpHashD) (pasByteStr # cpBytesD) refs (pasByteStr # certPolicyD) $ \view cp ->
                              pif
                                (pwalkIsComplete cp)
                                ( move.nextHash #== pasByteStr # gramHashD
                                    #&& move.nextState
                                      #== pconstrOf
                                        0
                                        [ balD
                                        , pconstrOf 0 [pconstant (I mintFieldIndex), pconstant (Constr 1 [])]
                                        ]
                                )
                                ( pwalkNextExtent view cp $ \offset len advanced ->
                                    let itemD =
                                          pconstrOf
                                            0
                                            [ pI view.fvTotal
                                            , pcarriageChunkHashes openingD refs
                                            , pI cp.wcNext
                                            , pI offset
                                            , pI len
                                            , cpHashD
                                            , pB (pfieldWalkCheckpointHash advanced)
                                            , pB move.thread.ownHash
                                            , gramHashD
                                            ]
                                     in move.nextHash #== pasByteStr # outputScanHashD
                                          #&& move.nextState
                                            #== pconstrOf 0 [balD, pconstrOf 0 [itemD, ptoControlData pinitialControl]]
                                )
                    _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 10. union_output_scan.main
--     params: union_assets_hash, thread_policy

-- | Validate inline chunks against digest count and exact chunk lengths in one pass.
pcheckInlineChunks :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PBool)
pcheckInlineChunks = phoistAcyclic $ pfix $ \self -> plam $ \chunks digests rem' ->
  pcaseList
    chunks
    (pisEmpty digests #&& rem' #== 0)
    $ \cD cRest ->
      pnonEmpty digests $ \_ dRest ->
        plet (pminInt rem' (pconstant chunkBytesK)) $ \sz ->
          0 #< rem' #&& plengthBS # (pasByteStr # cD) #== sz #&& self # cRest # dRest # (rem' - sz)

-- | Resolve referenced chunk indices into @B chunk@ while validating digest count and chunk lengths.
presolveRefChunks ::
  Term s (PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PData)
presolveRefChunks = phoistAcyclic $ pfix $ \self -> plam $ \refs idxs digests rem' ->
  pcaseList
    idxs
    (pguard (pisEmpty digests #&& rem' #== 0) (pcon PNil))
    $ \iD iRest ->
      pnonEmpty digests $ \_ dRest ->
        plet (prawCarriageBytes refs (pasInt # iD)) $ \chunk ->
          plet (pminInt rem' (pconstant chunkBytesK)) $ \sz ->
            pguard (0 #< rem' #&& plengthBS # chunk #== sz) $
              pconsBuiltin # pB chunk # (self # refs # iRest # dRest # (rem' - sz))

-- | @union_output_scan.advance(view, item_offset, item_length, control, budget)@.
padvanceOutputScan ::
  Term
    s
    ( PBuiltinList PData
        :--> PBuiltinList PData
        :--> PInteger
        :--> PInteger
        :--> PScanControl
        :--> PInteger
        :--> PScanControl
    )
padvanceOutputScan = phoistAcyclic $ plam $ \chunks digests itemOff itemLen ->
  pfix $ \self -> plam $ \ctrl remB ->
    pif
      (remB #== 0 #|| pterminalIsExactWellFormed # ctrl # itemLen)
      ctrl
      ( pmatch (pfinishWellFormed # ctrl # itemLen) $ \case
          PJust complete -> complete
          PNothing ->
            plet (pasInt # pat 2 (pto ctrl)) $ \cur ->
              plet (itemLen - cur) $ \remBytes ->
                pguard (0 #< remBytes) $
                  plet (preadChunkedRange # chunks # digests # (itemOff + cur) # pminInt remBytes 132) $ \win ->
                    pmatch (pstepWellFormed # ctrl # itemLen # win # 0) $ \case
                      PNothing -> perror
                      PJust next -> self # next # (remB - 1)
      )

valueNotPreservedUnionOutputScan ::
  Term s (PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionOutputScan = plam $ \unionAssetsHashD threadPolicy ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pfieldsN 4 (pconstrFields action) $ \case
          [inIdxD, outIdxD, carriageD, budgetD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfoldState stateD $ \balD contD ->
                  plet (pasInt # budgetD) $ \budget ->
                    pguard (0 #< budget #&& budget #<= 4) $
                      pfieldsN 2 (pconstrFields contD) $ \case
                        [itemD, ctrlD] -> \_ ->
                          pats [0, 1, 3, 4, 6, 7, 8] (pconstrFields itemD) $ \case
                            [totLenD, digestsD, itemOffD, itemLenD, nextCpHashD, selHashD, gramHashD] ->
                              plet (pasList # digestsD) $ \digests ->
                                plet (pasInt # totLenD) $ \totLen ->
                                  plet
                                    ( pconstr carriageD $ \cTag cFs ->
                                        pcaseInt
                                          cTag
                                          [ -- 0: InlineChunks { chunks }
                                            plet (pasList # pat 0 cFs) $ \cs ->
                                              pguard (pcheckInlineChunks # cs # digests # totLen) cs
                                          , -- 1: ReferencedChunks { reference_indices }
                                            presolveRefChunks # (pasList # move.field txReferenceInputs) # (pasList # pat 0 cFs) # digests # totLen
                                          ]
                                    )
                                    $ \chunks ->
                                      plet (pasInt # itemLenD) $ \itemLen ->
                                        plet (padvanceOutputScan # chunks # digests # (pasInt # itemOffD) # itemLen # pfromControlData ctrlD # budget) $ \finalCtrl ->
                                          pif
                                            (pterminalIsExactWellFormed # finalCtrl # itemLen)
                                            ( pats [6, 14, 15] (pto finalCtrl) $ \case
                                                [coinD, assetCntD, assetPeaksD] ->
                                                  pfieldsN 5 (pconstrFields balD) $ \case
                                                    [txIdD, claimD, preRootD, loveDeltaD, assetRootD] -> \_ ->
                                                      plet (pasInt # assetCntD) $ \aCnt ->
                                                        let nextBalD =
                                                              pconstrOf
                                                                0
                                                                [ txIdD
                                                                , claimD
                                                                , preRootD
                                                                , pI (pasInt # loveDeltaD - pasInt # coinD)
                                                                , assetRootD
                                                                ]
                                                            nextFieldCursorD =
                                                              pconstrOf 0 [pconstant (I outputsFieldIndex), nextCpHashD, gramHashD]
                                                            assetCursorD =
                                                              pconstrOf
                                                                0
                                                                [ assetCntD
                                                                , pB (pfrontierCommitment # aCnt # (pasList # assetPeaksD))
                                                                , pconstant (I 0)
                                                                , pconstant (I (-1))
                                                                , selHashD
                                                                , nextFieldCursorD
                                                                ]
                                                         in move.nextHash #== pasByteStr # unionAssetsHashD
                                                              #&& move.nextState #== pconstrOf 0 [nextBalD, assetCursorD]
                                                    _ -> \_ -> perror
                                                _ -> perror
                                            )
                                            ( move.nextHash #== move.thread.ownHash
                                                #&& move.nextState #== pconstrOf 0 [balD, pconstrOf 0 [itemD, ptoControlData finalCtrl]]
                                            )
                            _ -> perror
                        _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 11. union_mint.main
--     params: union_update_hash, terminal_hash, field_cert_policy, thread_policy

valueNotPreservedUnionMint ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionMint = plam $ \unionUpdateHashD terminalHashD certPolicyD threadPolicy ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pfieldsN 4 (pconstrFields action) $ \case
          [inIdxD, outIdxD, openingD, cpBytesD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfoldState stateD $ \balD contD ->
                  pfieldsN 3 (pconstrFields contD) $ \case
                    [fcD, prevPolOptD, activeOptD] -> \_ ->
                      pfieldsN 3 (pconstrFields fcD) $ \case
                        [fieldIdxD, cpHashD, gramHashD] -> \_ ->
                          pguard (pasInt # fieldIdxD #== pconstant mintFieldIndex) $
                            pbalanceAnchor balD $ \anchor ->
                              presumeOpenedFieldWalk openingD anchor (pconstant mintFieldIndex) (pasByteStr # cpHashD) (pasByteStr # cpBytesD) (pasList # move.field txReferenceInputs) (pasByteStr # certPolicyD) $ \view cp ->
                                pconstr activeOptD $ \actTag actFs ->
                                  pcaseInt
                                    actTag
                                    [ -- 0: Some(policy)
                                      pfieldsN 7 (pconstrFields (pat 0 actFs)) $ \case
                                        [pOffD, pLenD, pNextCpD, pPolD, pCurD, pRemD, pPrevAssetOptD] -> \_ ->
                                          plet (pasInt # pRemD) $ \pRem ->
                                            plet (pasInt # pCurD) $ \pCur ->
                                              plet (pasInt # pLenD) $ \pLen ->
                                                pif
                                                  (pRem #== 0)
                                                  ( pCur #== pLen
                                                      #&& move.nextHash #== move.thread.ownHash
                                                      #&& move.nextState
                                                        #== pconstrOf
                                                          0
                                                          [ balD
                                                          , pconstrOf
                                                              0
                                                              [ pconstrOf 0 [fieldIdxD, pNextCpD, gramHashD]
                                                              , pconstrOf 0 [pPolD]
                                                              , pconstant (Constr 1 [])
                                                              ]
                                                          ]
                                                  )
                                                  ( plet (pLen - pCur) $ \remBytes ->
                                                      pguard (0 #< pRem #&& 0 #< remBytes) $
                                                        plet (view.fvRead # (pasInt # pOffD + pCur) # pminInt remBytes 132) $ \win ->
                                                          pdecodeCanonicalBytesAt win 0 $ \afterNm nm ->
                                                            plet nm $ \assetNm ->
                                                              pguard (plengthBS # assetNm #<= 32 #&& porderedAfterOpt pPrevAssetOptD assetNm) $
                                                                pdecodeCanonicalIntAt win afterNm $ \consumed qty ->
                                                                  pguard (qty #/= 0 #&& pCur + consumed #<= pLen) $
                                                                    let advPolD =
                                                                          pconstrOf
                                                                            0
                                                                            [ pOffD
                                                                            , pLenD
                                                                            , pNextCpD
                                                                            , pPolD
                                                                            , pI (pCur + consumed)
                                                                            , pI (pRem - 1)
                                                                            , pconstrOf 0 [pB assetNm]
                                                                            ]
                                                                        nextContD = pconstrOf 0 [fcD, prevPolOptD, pconstrOf 0 [advPolD]]
                                                                        pendingD =
                                                                          pconstrOf
                                                                            0
                                                                            [ pB (pasByteStr # pPolD <> assetNm)
                                                                            , pI qty
                                                                            , pB move.thread.ownHash
                                                                            , nextContD
                                                                            ]
                                                                     in move.nextHash #== pasByteStr # unionUpdateHashD
                                                                          #&& move.nextState #== pconstrOf 0 [balD, pendingD]
                                                  )
                                        _ -> \_ -> perror
                                    , -- 1: None
                                      pif
                                        (pwalkIsComplete cp)
                                        ( move.nextHash #== pasByteStr # terminalHashD
                                            #&& move.nextState #== pconstrOf 0 [balD, pconstant (Constr 0 [])]
                                        )
                                        ( pwalkNextExtent view cp $ \offset len advanced ->
                                            plet (view.fvRead # offset # pminInt len 132) $ \win ->
                                              pguard (pbyteAt win 0 #== 130) $
                                                pdecodeCanonicalBytesAt win 1 $ \afterPol pol ->
                                                  plet pol $ \polId ->
                                                    pguard (plengthBS # polId #== 28 #&& porderedAfterOpt prevPolOptD polId) $
                                                      pdecodeCanonicalMapHeaderAt win afterPol $ \consumed count ->
                                                        pguard (0 #< count #&& consumed #<= len) $
                                                          let activeD =
                                                                pconstrOf
                                                                  0
                                                                  [ pI offset
                                                                  , pI len
                                                                  , pB (pfieldWalkCheckpointHash advanced)
                                                                  , pB polId
                                                                  , pI consumed
                                                                  , pI count
                                                                  , pconstant (Constr 1 [])
                                                                  ]
                                                           in move.nextHash #== move.thread.ownHash
                                                                #&& move.nextState
                                                                  #== pconstrOf 0 [balD, pconstrOf 0 [fcD, prevPolOptD, pconstrOf 0 [activeD]]]
                                        )
                                    ]
                        _ -> \_ -> perror
                    _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 12. union_update.main
--     params: thread_policy

valueNotPreservedUnionUpdate ::
  Term s (PData :--> PData :--> PUnit)
valueNotPreservedUnionUpdate = plam $ \threadPolicy ctx ->
  classicStep
    threadPolicy
    []
    ( \action continue ->
        pfieldsN 5 (pconstrFields action) $ \case
          [inIdxD, outIdxD, oldDeltaD, proofD, openingD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pexpectState move.thread.state $ \stateD ->
                pfoldState stateD $ \balD contD ->
                  pfieldsN 5 (pconstrFields balD) $ \case
                    [txIdD, claimD, preRootD, loveDeltaD, assetRootD] -> \_ ->
                      pfieldsN 4 (pconstrFields contD) $ \case
                        [unitD, qtyD, retHashD, nextContD] -> \_ ->
                          plet
                            ( papplyContribution
                                (pasByteStr # assetRootD)
                                (pasByteStr # unitD)
                                (pasInt # qtyD)
                                (pasInt # oldDeltaD)
                                (pasList # proofD)
                                (pasByteStr # openingD)
                            )
                            $ \newRoot ->
                              let nextBalD = pconstrOf 0 [txIdD, claimD, preRootD, loveDeltaD, pB newRoot]
                               in move.nextHash #== pasByteStr # retHashD
                                    #&& move.nextState #== pconstrOf 0 [nextBalD, nextContD]
                        _ -> \_ -> perror
                    _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- =============================================================================
-- 13. union_terminal.main
--     params: fraud_proof_policy, fraud_proof_address, thread_policy

valueNotPreservedUnionTerminal ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedUnionTerminal = plam $ \proofPolicy proofAddress threadPolicy ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \fin ->
        pfieldsN 3 fin.arguments $ \case
          [outIdxD, proofIdxD, witnessOptD] -> \_ ->
            fin.closes (pasInt # outIdxD) (pasInt # proofIdxD)
              #&& pexpectState
                fin.thread.state
                ( \stateD ->
                    pfoldState stateD $ \balD contD ->
                      pconstr contD (\cTag cFs -> cTag #== 0 #&& pisEmpty cFs)
                        #&& pfraudCategoryIsValueNotPreserved fin.thread.name
                        #&& pterminalClaimHolds balD witnessOptD
                )
          _ -> \_ -> perror
    )
    ctx
