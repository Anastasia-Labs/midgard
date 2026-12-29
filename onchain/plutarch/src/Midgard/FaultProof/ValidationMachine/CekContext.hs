{-# LANGUAGE OverloadedStrings #-}

{- | Full CEK context step, chain, finalization, observer, redeemer, and item
library porting all six Aiken modules:

* @onchain/aiken/lib/midgard/cek-context-step.ak@ (390 lines):
  'pnativeFacts', 'pexecutionFrontier', 'pnextResolved', 'pnextOutput',
  'pnextSigner', 'pnextMintInit', 'pnextAssemble', 'pnextTxInfo',
  'pseedHash', 'pnextMintItem';
* @onchain/aiken/lib/midgard/cek-context-chain.ak@ (64 lines):
  'pauxiliaryIsBound', 'pcontinueContextVerified', 'pstartExecutionVerified';
* @onchain/aiken/lib/midgard/cek-context-finalization.ak@ (34 lines):
  'pfinalized';
* @onchain/aiken/lib/midgard/cek-context-observer.ak@ (66 lines):
  'pnextObserver';
* @onchain/aiken/lib/midgard/cek-context-redeemer.ak@ (62 lines):
  'pcontextSuccessor';
* @onchain/aiken/lib/midgard/cek-context-item.ak@ (27 lines):
  wire constructors for @ItemHashResult@ and @ItemValueResult@.

Optimizations over the Aiken source:

* 'pseedHash' hashes the compile-time @Data@ type root (@dataTypeRoot@) directly
  via 'phashConstantValueOf' and hashes the initial CEK state directly through
  'phashMachineState' without linking @pdecodeConstantType@ or constructing an
  intermediate @MachineStateV1@.
* 'pfinalized' and 'pcontextSuccessor' update @CekContextControlV1@ in place via
  'pupdateContextStageAndHash' \/ 'pupdateContextHash' instead of unpacking and
  re-boxing all 24 fields.
* 'pnextMintItem' builds the policy-key @DataSummaryV1@ directly via
  'pbytesDataSummary' and 'pboundedBlobRoot' without linking recursive
  'psemanticDataSummary'.
-}
module Midgard.FaultProof.ValidationMachine.CekContext (
  -- * Chain helpers (@cek-context-chain.ak@)
  pauxiliaryIsBound,
  pcontinueContextVerified,
  pstartExecutionVerified,

  -- * Step transitions (@cek-context-step.ak@)
  pnativeFacts,
  pexecutionFrontier,
  pnextResolved,
  pnextOutput,
  pnextSigner,
  pnextMintInit,
  pnextAssemble,
  pnextTxInfo,
  pseedHash,
  pnextMintItem,

  -- * Finalization (@cek-context-finalization.ak@)
  pfinalized,

  -- * Observer fold (@cek-context-observer.ak@)
  pnextObserver,

  -- * Redeemer successor (@cek-context-redeemer.ak@)
  pcontextSuccessor,

  -- * Item result builders (@cek-context-item.ak@)
  pitemHashResult,
  pitemValueResult,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxTxSizeDerivedCollectionItemCount,
  pfinalizeCekObserverItemsV1,
  pmintAssetLeafHash,
  pprependCekObserverItemV1,
  pprependMintAssetSummary,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCekContext (
  pcekRedeemerContextControlIsWellFormed,
  phashCekContextPartsControlV1,
  phashCekContextPartsFields,
  phashCekFinalContextControlV1,
  phashCekRedeemerContextControlV1,
  phashCekTxInfoAssemblyControlV1,
  pobserverContextIsPristine,
  pupdateContextHash,
  pupdateContextStage,
  pupdateContextStageAndHash,
 )
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag)
import Midgard.Lib.Cek.Constant (dataType)
import Midgard.Lib.Cek.Machine.Core (startupCpu, startupMemory)
import Midgard.Lib.Cek.Proof (phashConstantValueOf)
import Midgard.Lib.Cek.Proof.Machine (
  emptyContinuationRoot,
  emptyEnvironmentRoot,
  phashApplicationTerm,
  phashContextConstantTerm,
  phashMachineState,
 )
import Midgard.Lib.CekData (
  pboundedBlobRoot,
  pbytesDataSummary,
  pemptyDataPairSummary,
  pmapDataSummary,
  pprependDataPairSummary,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropStatic,
  pfieldsN,
  pguard,
  pisBare,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (pdecodeTxCompactViewV1)
import Midgard.Lib.ScriptContext (
  pprependOutputDescriptor,
  pprependResolvedDescriptorTxInInfo,
  pprependSigner,
  pscriptContextSummary,
  ptxInfoFromTailSummary,
  ptxInfoTailFieldsSummary,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins

-- Compile-time constants ------------------------------------------------------

-- | @hash_blob_chunk_v1(#"9f08ff")@ (@Data@ constant type root).
dataTypeRoot :: ByteString
dataTypeRoot =
  Builtins.fromBuiltin
    (Builtins.blake2b_256 (Builtins.toBuiltin ("MidgardCekBlobChunkV1" <> "\x43" <> dataType)))

-- | @map_data_summary_v1(empty_data_pair_summary_v1())@.
pemptyMapSummary :: Term s PData
pemptyMapSummary = phoistAcyclic $ pmapDataSummary # pemptyDataPairSummary

-- Chain helpers (@cek-context-chain.ak@) --------------------------------------

-- | @cek_context_chain.auxiliary_is_bound(bound, auxiliary)@.
pauxiliaryIsBound :: Term s (PData :--> PData :--> PBool)
pauxiliaryIsBound = phoistAcyclic $ plam $ \boundD auxD ->
  pblake2b_256 # (pserialiseData # auxD) #== (pasByteStr # pat 2 (pconstrFields boundD))

-- | Build @ContextVerified { staged, successor: ContinueContext { next } }@.
pcontinueContextVerified :: Term s PData -> Term s PData -> Term s PData
pcontinueContextVerified stagedD nextCtxD =
  pconstrOf 0 [stagedD, pconstrOf 0 [nextCtxD]]

-- | Build @ContextVerified { staged, successor: StartExecution { ... } }@.
pstartExecutionVerified ::
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData
pstartExecutionVerified stagedD initStateHash cpuLim memLim purpKind purpIdx =
  pconstrOf
    0
    [ stagedD
    , pconstrOf 1 [pB initStateHash, pI cpuLim, pI memLim, pI purpKind, pI purpIdx]
    ]

-- Internal helpers ------------------------------------------------------------

pnoAux :: Term s PData -> Term s PBool
pnoAux auxD = pisBare 0 # auxD

pseqLen :: Term s PData -> Term s PInteger
pseqLen s = pasInt # pat 1 (pconstrFields s)

-- | Replace a single static field @idx@ in a @Constr 0@ record.
psetField :: Int -> Term s PData -> Term s PData -> Term s PData
psetField idx recD newVal =
  pforgetData (pconstrBuiltin # 0 # go idx (pconstrFields recD))
  where
    go 0 xs = pnonEmpty xs $ \_ rest -> pconsBuiltin # newVal # rest
    go n xs = pnonEmpty xs $ \h rest -> pconsBuiltin # h # go (n - 1) rest

-- Step transitions (@cek-context-step.ak@) ------------------------------------

-- | @cek_context_step.native_facts(native_control)@.
pnativeFacts :: Term s (PData :--> PData)
pnativeFacts = phoistAcyclic $ plam $ \nativeCtrlD ->
  pats [0, 1, 2, 4, 5, 6, 7, 8, 11, 12, 13, 14, 15, 17, 18, 19] (pconstrFields nativeCtrlD) $ \fs ->
    pconstrOf 0 fs

-- | @cek_context_step.execution_frontier(control)@: extracts @(execution_count,
-- execution_peaks)@ from @CekWitnessControlV1@.
pexecutionFrontier ::
  Term s PData ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pexecutionFrontier controlD k =
  let nativeFields = pconstrFields (pat 0 (pconstrFields controlD))
      after20 = pdropStatic 20 nativeFields
   in pfieldsN 2 after20 $ \case
        [cntD, peaksD] -> \_ -> k (pasInt # cntD) (pasList # peaksD)
        _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @cek_context_step.next_resolved(context, native, auxiliary, source_kind)@.
pnextResolved :: Term s (PData :--> PData :--> PData :--> PInteger :--> PData)
pnextResolved = phoistAcyclic $ plam $ \contextD nativeD auxD sourceKind ->
  pats [3, 4, 5] (pconstrFields nativeD) $ \case
    [resCntD, spendCntD, resPeaksD] ->
      pats [1, 11, 12] (pconstrFields contextD) $ \case
        [langD, refItemsD, spendItemsD] ->
          plet (pasInt # resCntD) $ \resCnt ->
            plet (pasInt # spendCntD) $ \spendCnt ->
              plet (sourceKind #== 1) $ \isRef ->
                plet (pif isRef (resCnt - spendCnt) spendCnt) $ \cnt ->
                  plet (pif isRef refItemsD spendItemsD) $ \current ->
                    pif
                      (pseqLen current #== cnt)
                      (pguard (pnoAux auxD) (pupdateContextStage # contextD # pif isRef 2 3))
                      ( pconstr auxD $ \aTag aFs ->
                          pguard (aTag #== 13) $
                            pfieldsN 5 aFs $ \case
                              [kindD, idxD, keyD, descD, sibsD] -> \more ->
                                pnoMore more $
                                  plet (pasInt # kindD) $ \kind ->
                                    pguard (kind #== sourceKind) $
                                      pmatch
                                        ( pprependResolvedDescriptorTxInInfo
                                            # resCnt
                                            # (pasList # resPeaksD)
                                            # spendCnt
                                            # kind
                                            # (pasInt # idxD)
                                            # (pasByteStr # keyD)
                                            # (pasByteStr # descD)
                                            # (pasList # sibsD)
                                            # (pasInt # langD #== 128)
                                            # current
                                        )
                                        ( \case
                                            PNothing -> perror
                                            PJust items ->
                                              pif isRef (psetField 11 contextD items) (psetField 12 contextD items)
                                        )
                              _ -> \_ -> error "pfieldsN 5 binds five fields"
                      )
        _ -> perror
    _ -> perror

-- | @cek_context_step.next_output(context, native, auxiliary)@.
pnextOutput :: Term s (PData :--> PData :--> PData :--> PData)
pnextOutput = phoistAcyclic $ plam $ \contextD nativeD auxD ->
  pats [12, 13] (pconstrFields nativeD) $ \case
    [outCntD, outDescPeaksD] ->
      pats [1, 13] (pconstrFields contextD) $ \case
        [langD, outItemsD] ->
          plet (pasInt # outCntD) $ \outCnt ->
            pif
              (pseqLen outItemsD #== outCnt)
              (pguard (pnoAux auxD) (pupdateContextStage # contextD # 4))
              ( pconstr auxD $ \aTag aFs ->
                  pguard (aTag #== 14) $
                    pfieldsN 3 aFs $ \case
                      [idxD, descD, sibsD] -> \more ->
                        pnoMore more $
                          pmatch
                            ( pprependOutputDescriptor
                                # outCnt
                                # (pasList # outDescPeaksD)
                                # (pasInt # idxD)
                                # (pasByteStr # descD)
                                # (pasList # sibsD)
                                # (pasInt # langD #== 128)
                                # outItemsD
                            )
                            ( \case
                                PNothing -> perror
                                PJust items -> psetField 13 contextD items
                            )
                      _ -> \_ -> error "pfieldsN 3 binds three fields"
              )
        _ -> perror
    _ -> perror

-- | @cek_context_step.next_signer(context, native, auxiliary)@.
pnextSigner :: Term s (PData :--> PData :--> PData :--> PData)
pnextSigner = phoistAcyclic $ plam $ \contextD nativeD auxD ->
  pats [6, 7] (pconstrFields nativeD) $ \case
    [sigCntD, sigCommD] ->
      plet (pat 14 (pconstrFields contextD)) $ \sigItemsD ->
        plet (pasInt # sigCntD) $ \sigCnt ->
          pif
            (pseqLen sigItemsD #== sigCnt)
            (pguard (pnoAux auxD) (pupdateContextStage # contextD # 5))
            ( pconstr auxD $ \aTag aFs ->
                pguard (aTag #== 15) $
                  pfieldsN 4 aFs $ \case
                    [peaksD, idxD, hashD, sibsD] -> \more ->
                      pnoMore more $
                        pmatch
                          ( pprependSigner
                              # sigCnt
                              # (pasByteStr # sigCommD)
                              # (pasList # peaksD)
                              # (pasInt # idxD)
                              # (pasByteStr # hashD)
                              # (pasList # sibsD)
                              # sigItemsD
                          )
                          ( \case
                              PNothing -> perror
                              PJust items -> psetField 14 contextD items
                          )
                    _ -> \_ -> error "pfieldsN 4 binds four fields"
            )
    _ -> perror

-- | @cek_context_step.next_mint_init(context, native, auxiliary)@.
pnextMintInit :: Term s (PData :--> PData :--> PData :--> PData)
pnextMintInit = phoistAcyclic $ plam $ \contextD nativeD auxD ->
  pguard (pnoAux auxD) $
    pif
      (pasInt # pat 14 (pconstrFields nativeD) #== 0)
      (psetField 23 (pupdateContextStage # contextD # 9) pemptyMapSummary)
      (pupdateContextStage # contextD # 8)

-- | @cek_context_step.next_assemble(context, transaction_id, auxiliary)@.
pnextAssemble :: Term s (PData :--> PByteString :--> PData :--> PData)
pnextAssemble = phoistAcyclic $ plam $ \contextD txId auxD ->
  pconstr auxD $ \aTag aFs ->
    pguard (aTag #== 21) $
      pnonEmpty aFs $ \ctrlD more ->
        pnoMore more $
          pats [1, 8, 14, 18, 23] (pconstrFields contextD) $ \case
            [langD, redCtxHashD, sigItemsD, obsSumD, mintSumD] ->
              pguard (phashCekContextPartsControlV1 # ctrlD #== (pasByteStr # redCtxHashD)) $
                pfieldsN 3 (pconstrFields ctrlD) $ \case
                  [redItemsD, redD, infoD] -> \_ ->
                    plet
                      ( ptxInfoTailFieldsSummary
                          # (pasInt # langD #== 128)
                          # obsSumD
                          # sigItemsD
                          # mintSumD
                          # redItemsD
                          # txId
                      )
                      $ \tailFields ->
                        pupdateContextStageAndHash
                          # contextD
                          # 12
                          # (phashCekTxInfoAssemblyControlV1 # pconstrOf 0 [tailFields, redD, infoD])
                  _ -> \_ -> error "pfieldsN 3 binds three fields"
            _ -> perror

-- | @cek_context_step.next_tx_info(slot_config, source_kind, context, native, auxiliary)@.
pnextTxInfo :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData)
pnextTxInfo = phoistAcyclic $ plam $ \slotCfgD srcKindD contextD nativeD auxD ->
  pconstr auxD $ \aTag aFs ->
    pguard (aTag #== 22) $
      pnonEmpty aFs $ \ctrlD more ->
        pnoMore more $
          pats [1, 8, 11, 12, 13, 18, 23] (pconstrFields contextD) $ \case
            [langD, redCtxHashD, refItemsD, spendItemsD, outItemsD, obsSumD, mintSumD] ->
              pguard (phashCekTxInfoAssemblyControlV1 # ctrlD #== (pasByteStr # redCtxHashD)) $
                pfieldsN 3 (pconstrFields ctrlD) $ \case
                  [tailFieldsD, redD, infoD] -> \_ ->
                    pdecodeTxCompactViewV1 (pconstrTag srcKindD) (pasByteStr # pat 0 (pconstrFields nativeD)) $ \view ->
                      plet
                        ( ptxInfoFromTailSummary
                            # slotCfgD
                            # (pasInt # langD #== 128)
                            # spendItemsD
                            # refItemsD
                            # outItemsD
                            # view.body.fee
                            # view.body.validityIntervalStart
                            # view.body.validityIntervalEnd
                            # obsSumD
                            # mintSumD
                            # tailFieldsD
                        )
                        $ \txInfo ->
                          pupdateContextStageAndHash
                            # contextD
                            # 13
                            # (phashCekFinalContextControlV1 # pconstrOf 0 [txInfo, redD, infoD])
                  _ -> \_ -> error "pfieldsN 3 binds three fields"
            _ -> perror

-- | @cek_context_step.seed_hash(context, execution_cursor, auxiliary)@.
pseedHash :: Term s (PData :--> PInteger :--> PData :--> PByteString)
pseedHash = phoistAcyclic $ plam $ \contextD execCursor auxD ->
  pconstr auxD $ \aTag aFs ->
    pguard (aTag #== 23) $
      pnonEmpty aFs $ \ctrlD more ->
        pnoMore more $
          pats [2, 8] (pconstrFields contextD) $ \case
            [progRootD, redCtxHashD] ->
              pguard (phashCekFinalContextControlV1 # ctrlD #== (pasByteStr # redCtxHashD)) $
                pfieldsN 3 (pconstrFields ctrlD) $ \case
                  [txInfoD, redD, infoD] -> \_ ->
                    plet (pscriptContextSummary # txInfoD # redD # infoD) $ \summaryD ->
                      pfieldsN 3 (pconstrFields summaryD) $ \case
                        [rootD, cborLenD, memD] -> \_ ->
                          plet (pasInt # memD) $ \mem ->
                            pguard (0 #<= mem) $
                              plet (phashConstantValueOf True (pconstant dataTypeRoot) (pasByteStr # rootD) (pasInt # cborLenD) mem) $ \ctxVal ->
                                plet (phashContextConstantTerm # ctxVal) $ \ctxTerm ->
                                  plet (phashApplicationTerm # (pasByteStr # progRootD) # ctxTerm) $ \appTerm ->
                                    phashMachineState
                                      # 0
                                      # execCursor
                                      # appTerm
                                      # pconstant emptyEnvironmentRoot
                                      # pconstant emptyContinuationRoot
                                      # 0
                                      # pconstant startupCpu
                                      # pconstant startupMemory
                        _ -> \_ -> error "pfieldsN 3 binds three fields"
                  _ -> \_ -> error "pfieldsN 3 binds three fields"
            _ -> perror

pfinalizeMintPolicy :: Term s PByteString -> Term s PData -> Term s PData -> Term s PData
pfinalizeMintPolicy curPol curAssets mintPolicies =
  pguard (plengthBS # curPol #== 28) $
    pprependDataPairSummary
      # (pbytesDataSummary # 28 # (pboundedBlobRoot # curPol))
      # (pmapDataSummary # curAssets)
      # mintPolicies

-- | @cek_context_step.next_mint_item(context, native, auxiliary)@.
pnextMintItem :: Term s (PData :--> PData :--> PData :--> PData)
pnextMintItem = phoistAcyclic $ plam $ \contextD nativeD auxD ->
  pats [14, 15] (pconstrFields nativeD) $ \case
    [mintCntD, mintPeaksD] ->
      plet (pasInt # mintCntD) $ \mintCnt ->
        pfieldsN 24 (pconstrFields contextD) $ \case
          [stageD, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, mintCurD, curPolD, curAssetsD, mintPolsD, mintSumD] -> \_ ->
            plet (pasInt # mintCurD) $ \mintCur ->
              plet (pasByteStr # curPolD) $ \curPol ->
                plet
                  ( plam $ \sD mcD cpD caD mpD msD ->
                      pconstrOf
                        0
                        [sD, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, mcD, cpD, caD, mpD, msD]
                  )
                  $ \rebuild ->
                    pif
                      (mintCur #== mintCnt)
                      ( pguard (pnoAux auxD) $
                          plet (pfinalizeMintPolicy curPol curAssetsD mintPolsD) $ \pols ->
                            rebuild
                              # (pconstant (I 9))
                              # mintCurD
                              # (pconstant (B ""))
                              # pemptyDataPairSummary
                              # pols
                              # (pmapDataSummary # pols)
                      )
                      ( pconstr auxD $ \aTag aFs ->
                          pguard (aTag #== 16) $
                            pfieldsN 4 aFs $ \case
                              [polD, nameD, qtyD, sibsD] -> \more ->
                                pnoMore more $
                                  plet (pasByteStr # polD) $ \pol ->
                                    plet (pasByteStr # nameD) $ \name ->
                                      plet (pasInt # qtyD) $ \qty ->
                                        pguard
                                          ( pverifyMembership
                                              # mintCnt
                                              # (pasList # mintPeaksD)
                                              # (mintCnt - 1 - mintCur)
                                              # (pmintAssetLeafHash # pol # name # qty)
                                              # (pasList # sibsD)
                                          )
                                          $ pif
                                            (curPol #== pconstant "" #|| pol #== curPol)
                                            ( rebuild
                                                # stageD
                                                # (pI (mintCur + 1))
                                                # polD
                                                # (pprependMintAssetSummary # name # qty # curAssetsD)
                                                # mintPolsD
                                                # mintSumD
                                            )
                                            ( plet (pfinalizeMintPolicy curPol curAssetsD mintPolsD) $ \pols ->
                                                rebuild
                                                  # stageD
                                                  # (pI (mintCur + 1))
                                                  # polD
                                                  # (pprependMintAssetSummary # name # qty # pemptyDataPairSummary)
                                                  # pols
                                                  # mintSumD
                                            )
                              _ -> \_ -> error "pfieldsN 4 binds four fields"
                      )
          _ -> \_ -> error "pfieldsN 24 binds twenty-four fields"
    _ -> perror

-- Finalization (@cek-context-finalization.ak@) --------------------------------

-- | @cek_context_finalization.finalized(pending, staged, script_info)@.
pfinalized :: Term s (PData :--> PData :--> PData :--> PData)
pfinalized = phoistAcyclic $ plam $ \pendingD stagedD scriptInfoD ->
  pfieldsN 3 (pconstrFields pendingD) $ \case
    [stagedRawD, redItemsD, redD] -> \_ ->
      plet (pat 1 (pconstrFields stagedD)) $ \contextD ->
        plet (phashCekContextPartsFields # redItemsD # redD # scriptInfoD) $ \partsHash ->
          pcontinueContextVerified stagedRawD (pupdateContextStageAndHash # contextD # 11 # partsHash)
    _ -> \_ -> error "pfieldsN 3 binds three fields"

-- Observer fold (@cek-context-observer.ak@) -----------------------------------

-- | @cek_context_observer.next_observer(staged, opening)@.
pnextObserver :: Term s (PData :--> PData :--> PData)
pnextObserver = phoistAcyclic $ plam $ \stagedD openingD ->
  plet (pat 1 (pconstrFields stagedD)) $ \contextD ->
    pfieldsN 24 (pconstrFields contextD) $ \case
      [stageD, langD, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, obsCntD, obsItemsD, prevObsD, obsSumD, f19, f20, f21, f22, f23] -> \_ ->
        plet (pasInt # langD #== 128) $ \midgard ->
          plet
            ( plam $ \sD ocD oiD poD osD ->
                pconstrOf
                  0
                  [ pconstrOf
                      0
                      [sD, langD, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, ocD, oiD, poD, osD, f19, f20, f21, f22, f23]
                  ]
            )
            $ \rebuild ->
              pconstr openingD $ \oTag oFs ->
                pif
                  (oTag #== 2)
                  ( pfieldsN 2 oFs $ \case
                      [cntD, hashD] -> \more ->
                        pnoMore more $
                          plet (pasInt # cntD) $ \cnt ->
                            plet (pasByteStr # hashD) $ \h ->
                              pguard
                                ( 0
                                    #< cnt
                                    #&& cnt
                                    #<= pconstant maxTxSizeDerivedCollectionItemCount
                                    #&& plengthBS
                                    # h
                                    #== 28
                                    #&& pif
                                      (pseqLen obsItemsD #== 0)
                                      (pasByteStr # prevObsD #== pconstant "")
                                      (h #< (pasByteStr # prevObsD))
                                )
                                $ rebuild
                                  # stageD
                                  # cntD
                                  # (pprependCekObserverItemV1 # h # midgard # obsItemsD)
                                  # hashD
                                  # obsSumD
                      _ -> \_ -> error "pfieldsN 2 binds two fields"
                  )
                  ( pnoMore oFs
                      $ pguard
                        ( pcaseInt
                            oTag
                            [ pobserverContextIsPristine # contextD
                            , plet (pasInt # obsCntD) $ \obsCnt ->
                                0 #< obsCnt #&& pseqLen obsItemsD #== obsCnt
                            ]
                        )
                      $ rebuild
                        # (pconstant (I 6))
                        # obsCntD
                        # obsItemsD
                        # prevObsD
                        # (pfinalizeCekObserverItemsV1 # obsItemsD # midgard)
                  )
      _ -> \_ -> error "pfieldsN 24 binds twenty-four fields"

-- Redeemer successor (@cek-context-redeemer.ak@) ------------------------------

-- | @cek_context_redeemer.context_successor(staged, next_redeemers)@.
pcontextSuccessor :: Term s (PData :--> PData :--> PData)
pcontextSuccessor = phoistAcyclic $ plam $ \stagedD nextRedeemersD ->
  pats [1, 2] (pconstrFields stagedD) $ \case
    [contextD, nativeD] ->
      plet (pasInt # pat 8 (pconstrFields nativeD)) $ \redCnt ->
        pguard (pcekRedeemerContextControlIsWellFormed # redCnt # nextRedeemersD) $
          plet (phashCekRedeemerContextControlV1 # nextRedeemersD) $ \nextHash ->
            pats [0, 2, 5] (pconstrFields nextRedeemersD) $ \case
              [cursorD, scanHashD, curRedD] ->
                pif
                  (pasInt # cursorD #== redCnt)
                  ( pguard
                      ( pasByteStr # scanHashD #== pconstant ""
                          #&& plengthBS # (pasByteStr # pat 0 (pconstrFields curRedD)) #== 32
                      )
                      (pupdateContextStageAndHash # contextD # 10 # nextHash)
                  )
                  (pupdateContextHash # contextD # nextHash)
              _ -> perror
    _ -> perror

-- Item result builders (@cek-context-item.ak@) --------------------------------

-- | @ItemHashResult { verified, next_hash }@.
pitemHashResult :: Term s PData -> Term s PByteString -> Term s PData
pitemHashResult verifiedD nextHash = pconstrOf 0 [verifiedD, pB nextHash]

-- | @ItemValueResult { verified, summary }@.
pitemValueResult :: Term s PData -> Term s PData -> Term s PData
pitemValueResult verifiedD summaryD = pconstrOf 0 [verifiedD, summaryD]
