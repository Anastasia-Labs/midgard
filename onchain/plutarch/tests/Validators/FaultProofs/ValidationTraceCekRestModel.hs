{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent pure-Haskell models, fixtures, and validation-trace
transaction builders for @Validators.FaultProofs.ValidationTraceCekRest@
(P098 + P153 — final 7 CEK blueprint validators / 14 handlers).
Does not import any module under test.
-}
module Validators.FaultProofs.ValidationTraceCekRestModel (
  -- * Identities & refs
  scriptDecodePolicy,
  authYieldH,
  succYieldH,
  armHash0,
  armHash11,
  armHash13,
  authYieldRef,
  succYieldRef,
  recordRef,

  -- * Variable-budget ValidationMachineStateV1 model
  CekStateSpec (..),
  cekStateD,
  hashCekState,
  mkCekState,
  mkCekRejectPost,

  -- * CEK MachineStateV1 & CoreBound models
  MachineStateSpec (..),
  machineStateD,
  hashMachineStateModel,
  emptyEnvRootModel,
  emptyContRootModel,
  CoreBoundSpec (..),
  coreBoundD,

  -- * ScriptDecodeRecordV1 & reference input helpers
  decodedRecordD,
  refusedRecordD,
  mkRecordRefIn,
  mkNamedYieldRefIn,

  -- * Execution selection & initial CekContext models
  referenceSourceLeafHashModel,
  encodeInitialCekContextModel,
  selAuxD,
  verifySelectionActionD,
  verifyFinishActionD,
  settleActionD,
  verifyCoreStepActionD,

  -- * Transaction builders
  mkSelSpendTx,
  mkSelYieldTx,
  mkCoreSpendTx,
  mkE2eCekFrame,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.VmWitness1Model (
  blake2b256,
  cborInt,
  defBytes,
  h28,
  h32,
  hashWorkWitness,
 )
import Kernels.VmWitness1Model qualified as VmW
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseCek,
  phaseTerminal,
  verdictPending,
  verdictRejected,
 )
import PlutusLedgerApi.V3 (
  Credential (..),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  toBuiltin,
 )
import Testing.Tx (Tx (..), emptyTx)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTraceCekContextBatch1Model (
  CekContextSpec (..),
  defaultCekContextSpec,
  emptyDataListSummaryM,
  emptyDataPairSummaryM,
  emptyDataSummaryM,
  encodeCekContextCbor,
 )
import Validators.FaultProofs.ValidationTraceNativeScriptsModel (
  NtTx (..),
  awardH,
  ctxHash,
  encodeTerminalRejW,
  hashRejectionCode,
  mkOut,
  mkSpendTx,
  ownH,
  ownRef,
  priorRoot,
  proverVkh,
  stepDatumD,
  winningStateD,
  yieldH,
 )
import Validators.FaultProofs.ValidationTraceNativeScriptsModel qualified as NsM

-- Identities & refs -----------------------------------------------------------

scriptDecodePolicy, authYieldH, succYieldH :: ByteString
scriptDecodePolicy = h28 0xc5
authYieldH = h28 0xd2
succYieldH = h28 0xd3

armHash0, armHash11, armHash13 :: ByteString
armHash0 = h28 0xe0
armHash11 = h28 0xeb
armHash13 = h28 0xed

authYieldRef, succYieldRef, recordRef :: TxOutRef
authYieldRef = TxOutRef (TxId (toBuiltin (h32 0x05))) 0
succYieldRef = TxOutRef (TxId (toBuiltin (h32 0x06))) 0
recordRef = TxOutRef (TxId (toBuiltin (h32 0x07))) 0

-- Variable-budget ValidationMachineStateV1 model ------------------------------

data CekStateSpec = CekStateSpec
  { csTxId :: ByteString
  , csTxComm :: ByteString
  , csCtxHash :: ByteString
  , csSourceKind :: Integer
  , csPriorRoot :: ByteString
  , csPhase :: Integer
  , csPc :: Integer
  , csWorkRoot :: ByteString
  , csExecCpu :: Integer
  , csExecMem :: Integer
  , csVerdict :: Integer
  , csRejHash :: ByteString
  }

cekStateD :: CekStateSpec -> Data
cekStateD s =
  Constr
    0
    [ I 1
    , B (h32 0x11)
    , B s.csTxId
    , B s.csTxComm
    , B s.csCtxHash
    , Constr s.csSourceKind []
    , B s.csPriorRoot
    , Constr s.csPhase []
    , I s.csPc
    , B s.csWorkRoot
    , I s.csExecCpu
    , I s.csExecMem
    , Constr s.csVerdict []
    , B s.csRejHash
    ]

hashCekState :: CekStateSpec -> ByteString
hashCekState s =
  blake2b256 $
    "MidgardValidationMachineStateV1\x8e\x01"
      <> defBytes (h32 0x11)
      <> defBytes s.csTxId
      <> defBytes s.csTxComm
      <> defBytes s.csCtxHash
      <> cborInt s.csSourceKind
      <> defBytes s.csPriorRoot
      <> cborInt s.csPhase
      <> cborInt s.csPc
      <> defBytes s.csWorkRoot
      <> cborInt s.csExecCpu
      <> cborInt s.csExecMem
      <> cborInt s.csVerdict
      <> defBytes s.csRejHash

mkCekState :: NtTx -> Integer -> Integer -> ByteString -> Integer -> Integer -> CekStateSpec
mkCekState pt phase pc w cpu mem =
  CekStateSpec
    { csTxId = pt.ntTxId
    , csTxComm = pt.ntTxComm
    , csCtxHash = ctxHash
    , csSourceKind = pt.ntSourceKind
    , csPriorRoot = priorRoot
    , csPhase = phase
    , csPc = pc
    , csWorkRoot = hashWorkWitness phase pc w
    , csExecCpu = cpu
    , csExecMem = mem
    , csVerdict = verdictPending
    , csRejHash = noRejectionCodeHash
    }

mkCekRejectPost :: CekStateSpec -> Data -> Integer -> Integer -> CekStateSpec
mkCekRejectPost pre reason cpu mem =
  let pc' = pre.csPc + 1
      w' = encodeTerminalRejW reason priorRoot
   in pre
        { csPhase = phaseTerminal
        , csPc = pc'
        , csWorkRoot = hashWorkWitness phaseTerminal pc' w'
        , csExecCpu = cpu
        , csExecMem = mem
        , csVerdict = verdictRejected
        , csRejHash = hashRejectionCode reason
        }

-- CEK MachineStateV1 & CoreBound models ---------------------------------------

emptyEnvRootModel, emptyContRootModel :: ByteString
emptyEnvRootModel = blake2b256 "MidgardCekEnvironmentNodeV1\x81\x00"
emptyContRootModel = blake2b256 "MidgardCekContinuationNodeV1\x81\x00"

data MachineStateSpec = MachineStateSpec
  { msMode :: Integer
  , msExecIdx :: Integer
  , msFocus :: ByteString
  , msEnv :: ByteString
  , msCont :: ByteString
  , msAux :: Integer
  , msCpu :: Integer
  , msMem :: Integer
  }

machineStateD :: MachineStateSpec -> Data
machineStateD m =
  Constr
    0
    [ I m.msMode
    , I m.msExecIdx
    , B m.msFocus
    , B m.msEnv
    , B m.msCont
    , I m.msAux
    , I m.msCpu
    , I m.msMem
    ]

hashMachineStateModel :: MachineStateSpec -> ByteString
hashMachineStateModel m =
  blake2b256 $
    "MidgardCekMachineStateV1\x89\x01"
      <> cborInt m.msMode
      <> cborInt m.msExecIdx
      <> defBytes m.msFocus
      <> defBytes m.msEnv
      <> defBytes m.msCont
      <> cborInt m.msAux
      <> cborInt m.msCpu
      <> cborInt m.msMem

data CoreBoundSpec = CoreBoundSpec
  { cbPrepared :: Data
  , cbPre :: Data
  , cbPost :: Data
  , cbWitnessHash :: ByteString
  , cbArm :: Integer
  , cbGroup :: Integer
  , cbProgress :: Integer
  , cbFacts :: Data
  }

coreBoundD :: CoreBoundSpec -> Data
coreBoundD b =
  Constr
    0
    [ b.cbPrepared
    , b.cbPre
    , b.cbPost
    , B b.cbWitnessHash
    , I b.cbArm
    , I b.cbGroup
    , I b.cbProgress
    , b.cbFacts
    ]

-- ScriptDecodeRecordV1 & reference input helpers ------------------------------

decodedRecordD :: ByteString -> Integer -> Integer -> ByteString -> Integer -> Data
decodedRecordD sh lang progVer termRoot p2Class =
  Constr 0 [B sh, I lang, I progVer, B termRoot, I p2Class]

refusedRecordD :: ByteString -> Integer -> Integer -> Integer -> Data
refusedRecordD sh lang cls bitOff =
  Constr 1 [B sh, I lang, I cls, I bitOff]

mkRecordRefIn :: TxOutRef -> [(ByteString, ByteString, Integer)] -> Maybe Data -> TxInInfo
mkRecordRefIn ref toks mDat = TxInInfo ref (mkOut ownH 2_000_000 toks mDat)

mkNamedYieldRefIn :: TxOutRef -> ByteString -> ByteString -> Maybe ByteString -> TxInInfo
mkNamedYieldRefIn ref pol role mScriptH =
  let baseOut = mkOut ownH 2_000_000 [(pol, role, 1)] Nothing
   in TxInInfo ref baseOut {txOutReferenceScript = ScriptHash . toBuiltin <$> mScriptH}

-- Execution selection & initial CekContext models -----------------------------

referenceSourceLeafHashModel :: ByteString -> Integer -> ByteString -> Integer -> ByteString -> ByteString
referenceSourceLeafHashModel sourceKey langTag scriptHash totalLen itemComm =
  blake2b256
    ( "MidgardScriptSourceLeafV1\x01"
        <> defBytes sourceKey
        <> cborInt langTag
        <> defBytes scriptHash
        <> cborInt totalLen
        <> defBytes itemComm
    )

encodeInitialCekContextModel ::
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString
encodeInitialCekContextModel langTag termRoot purpKind purpIdx scriptHash subject redLeaf =
  encodeCekContextCbor
    defaultCekContextSpec
      { ccStage = 0
      , ccLangTag = langTag
      , ccProgTermRoot = termRoot
      , ccPurpKind = purpKind
      , ccPurpIdx = purpIdx
      , ccScriptHash = scriptHash
      , ccSubject = subject
      , ccRedeemerLeaf = redLeaf
      , ccRedCtxCtrlHash = ""
      , ccExecMemLimit = 0
      , ccExecCpuLimit = 0
      , ccRefItems = emptyDataListSummaryM
      , ccSpendItems = emptyDataListSummaryM
      , ccOutputItems = emptyDataListSummaryM
      , ccSignerItems = emptyDataListSummaryM
      , ccObsCount = 0
      , ccObsItems = if langTag == 128 then emptyDataListSummaryM else emptyDataPairSummaryM
      , ccPrevObs = ""
      , ccObsSummary = emptyDataSummaryM
      , ccMintCursor = 0
      , ccCurMintPolicy = ""
      , ccCurMintAssets = emptyDataPairSummaryM
      , ccMintPolicies = emptyDataPairSummaryM
      , ccMintSummary = emptyDataSummaryM
      }

selAuxD ::
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  [ByteString] ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  [ByteString] ->
  ByteString ->
  [ByteString] ->
  Data ->
  Data
selAuxD execIdx langTag purpKind purpIdx sh sub pSibs srcIdx origKind srcKey totLen itemComm sSibs redLeaf eSibs chunkProof =
  Constr
    11
    [ I execIdx
    , I langTag
    , I purpKind
    , I purpIdx
    , B sh
    , B sub
    , List (B <$> pSibs)
    , I srcIdx
    , I origKind
    , B srcKey
    , I totLen
    , B itemComm
    , List (B <$> sSibs)
    , B redLeaf
    , List (B <$> eSibs)
    , chunkProof
    ]

verifySelectionActionD :: Integer -> Integer -> Data -> Data -> [Integer] -> Integer -> Data
verifySelectionActionD inIdx outIdx trans aux yIdxs recRefIdx =
  Constr 0 [I inIdx, I outIdx, trans, aux, List (I <$> yIdxs), I recRefIdx]

verifyFinishActionD :: Integer -> Integer -> Data -> Data
verifyFinishActionD inIdx outIdx trans = Constr 0 [I inIdx, I outIdx, trans]

settleActionD :: Integer -> Integer -> Data -> Data -> Data
settleActionD inIdx outIdx trans wit = Constr 0 [I inIdx, I outIdx, trans, wit]

verifyCoreStepActionD :: Integer -> Integer -> Data -> Data -> Data
verifyCoreStepActionD inIdx outIdx trans stepD = Constr 0 [I inIdx, I outIdx, trans, stepD]

-- Transaction builders --------------------------------------------------------

mkSelSpendTx ::
  Maybe Data ->
  Data ->
  [TxInInfo] ->
  [TxInInfo] ->
  [(Credential, Integer)] ->
  [(ScriptPurpose, Data)] ->
  Tx
mkSelSpendTx inDat red extraIns refs wdrls extraReds =
  let base = mkSpendTx inDat awardH (Just (stepDatumD proverVkh (Just winningStateD))) red 5_000_000 5_000_000 200_000 [] extraIns refs
   in base
        { withdrawals = wdrls
        , redeemers = (Spending ownRef, red) : extraReds
        }

mkSelYieldTx ::
  [(TxOutRef, ByteString, Maybe Data, Data)] ->
  [TxInInfo] ->
  Tx
mkSelYieldTx dispInputs refs =
  let yCred = ScriptCredential (ScriptHash (toBuiltin yieldH))
      ins = [TxInInfo ref (mkOut sh 2_000_000 [] mDat) | (ref, sh, mDat, _) <- dispInputs]
      spendReds = [(Spending ref, red) | (ref, _, _, red) <- dispInputs]
   in emptyTx
        { inputs = ins
        , referenceInputs = refs
        , withdrawals = [(yCred, 0)]
        , redeemers = spendReds <> [(Rewarding yCred, Constr 0 [])]
        }

mkCoreSpendTx ::
  Maybe Data ->
  ByteString ->
  Maybe Data ->
  Data ->
  [ByteString] ->
  [TxInInfo] ->
  Tx
mkCoreSpendTx inDat outSh outDat red sigs extraIns =
  mkSpendTx inDat outSh outDat red 5_000_000 5_000_000 200_000 sigs extraIns []

mkE2eCekFrame ::
  MachineStateSpec ->
  MachineStateSpec ->
  Data ->
  Bool ->
  (Data, Data, Data, Data)
mkE2eCekFrame mPre mPost armWit isHaltError =
  let nt = NsM.mkNtTx 0 SF.baseBody
      shPlutusV3 = BS.replicate 28 0x32
      dummyLeaf = h32 0x71
      baseNc =
        (NsM.mkBaseNativeCtrl nt [BS.replicate 28 0x11])
          { VmW.ncPurposeCount = 2
          , VmW.ncPurposePeaks = VmW.buildPeaks [dummyLeaf, dummyLeaf]
          , VmW.ncExecutionCount = 2
          , VmW.ncExecutionPeaks = VmW.buildPeaks [dummyLeaf, dummyLeaf]
          , VmW.ncExecutionCursor = 2
          , VmW.ncLanguageBitmap = 3
          }
      coreSpec =
        VmW.CekWitnessSpec
          { VmW.ckNatCtrl = baseNc
          , VmW.ckCtxCtrl = ""
          , VmW.ckExecCur = 0
          , VmW.ckCompCpu = 1_000
          , VmW.ckCompMem = 500
          , VmW.ckActiveHash = hashMachineStateModel mPre
          , VmW.ckProgHash = shPlutusV3
          , VmW.ckCpuLim = 10_000_000_000
          , VmW.ckMemLim = 14_000_000
          , VmW.ckPurpKind = 0
          , VmW.ckPurpIdx = 1
          }
      coreW = VmW.encodeCekWitnessModel coreSpec
      preS = mkCekState nt phaseCek 30 coreW (1_000 + mPre.msCpu) (500 + mPre.msMem)
      postS =
        if isHaltError
          then mkCekRejectPost preS (Constr 41 [I 0, I 1]) (1_000 + mPost.msCpu) (500 + mPost.msMem)
          else
            let nextW = VmW.encodeCekWitnessModel (coreSpec {VmW.ckActiveHash = hashMachineStateModel mPost})
             in mkCekState nt phaseCek 31 nextW (1_000 + mPost.msCpu) (500 + mPost.msMem)
      preMD = machineStateD mPre
      postMD = machineStateD mPost
      stepD = Constr 0 [preMD, postMD, armWit]
      aux = Constr 12 [stepD]
      trans = VmW.transitionD coreW (cekStateD postS)
      resS = NsM.resolutionStateD (cekStateD preS) NsM.opHighOther (hashCekState postS)
      prepS = NsM.preparedStateD resS (NsM.hashOneStepEvidence trans aux)
   in (prepS, preMD, postMD, trans)
