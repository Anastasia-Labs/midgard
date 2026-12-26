{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell oracle, fixtures, and transaction builders for
@Validators.FaultProofs.ValidationTraceSsLate@ (all 19 real ScriptSources
late-stage semantic & yield validators / 38 handlers + monolithic stages 7–12
direct checks). Does not import any module under test.
-}
module Validators.FaultProofs.ValidationTraceSsLateModel (
  -- * Transaction & ScriptSources late-stage fixtures
  LateTx (..),
  mkLateTx,
  mkStage7Spec,
  mkDiscoverySpec,
  mkLateState,
  mkLateTransition,
  mkLateRejectTransition,
  mkNativeHandoffTransition,

  -- * Leaf hash oracles
  purposeLeafHashM,
  sourceDescriptorLeafHashM,
  executionLeafHashM,
  encodeNativeFromSs,

  -- * Yield & spend L1 transaction builders
  refAuthPolicy,
  obsItemYieldH,
  obsBoundYieldH,
  redStepYieldH,
  sem3Params,
  mkYieldRefIn,
  mkLateSpendTx,
  mkLateYieldSpendTx,
  mkLateYieldWithdrawTx,
  purposeAuxD,
  sourceAuxD,
  redeemerBeginAuxD,
  descStepAuxD,
) where

import Data.ByteString (ByteString)
import Kernels.NativeTxSupport (fieldOf)
import Kernels.VmSsRedeemerModel (
  RedeemerItemSpec (..),
  cborInt,
  defBytes,
  itemCtrlD,
  itemWitnessD,
 )
import Kernels.VmWitness1Model (
  NativeControlSpec (..),
  StateSpec (..),
  blake2b256,
  defaultCtxCbor,
  emptySchedHashModel,
  encodeNativeControlModel,
  h28,
  h32,
  hashWorkWitness,
  stateD,
  transitionD,
 )
import Kernels.VmWitness2Model (
  DiscoverySpec (..),
  MintFoldSpec (..),
  ReceiveSpec (..),
  SsSpec (..),
  emptyDiscoverySpec,
  emptyMintFoldSpec,
  emptyObserverSpec,
  emptyReceiveSpec,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseNativeScripts,
  phaseScriptSources,
  phaseTerminal,
  verdictPending,
  verdictRejected,
 )
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import Testing.Tx (Tx (..), adaValue, emptyTx, value)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  awardH,
  ctxHash,
  encodeTerminalRejW,
  hashOneStepEvidence,
  hashRejectionCode,
  hashState,
  mkSpendTx,
  opHighOther,
  ownH,
  preparedStateD,
  priorRoot,
  proverVkh,
  resolutionStateD,
  stepDatumD,
  threadPolicy,
  winningStateD,
 )
import Validators.FaultProofs.ValidationTraceSsEarlyModel (
  txProofCommitmentFor,
 )

-- Shared yield identities ------------------------------------------------------

refAuthPolicy, obsItemYieldH, obsBoundYieldH, redStepYieldH :: ByteString
refAuthPolicy = h28 0xc4
obsItemYieldH = h28 0xd1
obsBoundYieldH = h28 0xd2
redStepYieldH = h28 0xd3

sem3Params :: [Data]
sem3Params = [B awardH, B threadPolicy, B refAuthPolicy]

-- Transaction fixtures ---------------------------------------------------------

data LateTx = LateTx
  { ltFixture :: SF.TxFixture
  , ltSourceKind :: Integer
  , ltCompact :: ByteString
  , ltWs :: ByteString
  , ltLengths :: ByteString
  , ltTxComm :: ByteString
  , ltObserversField :: ByteString
  }

mkLateTx :: Integer -> [ByteString] -> [ByteString] -> LateTx
mkLateTx sourceKind observers redeemers =
  let spec =
        SF.baseBody
          { SF.bObservers = observers
          , SF.bRedeemers = redeemers
          }
      tf = SF.mkTxFixture spec
      compact = if sourceKind == 0 then tf.tfCompactNormal else tf.tfCompactForced
      ws = tf.tfWitnessSetCbor
      lengths = tf.tfLengthsCbor
   in LateTx
        { ltFixture = tf
        , ltSourceKind = sourceKind
        , ltCompact = compact
        , ltWs = ws
        , ltLengths = lengths
        , ltTxComm = txProofCommitmentFor sourceKind compact ws lengths
        , ltObserversField = fieldOf observers
        }

-- Leaf hash oracles ------------------------------------------------------------

purposeLeafHashM :: Integer -> Integer -> ByteString -> ByteString -> ByteString
purposeLeafHashM pk pi' sh sub =
  blake2b256
    ( "MidgardScriptPurposeLeafV1"
        <> cborInt pk
        <> cborInt pi'
        <> "\x58\x1c"
        <> sh
        <> defBytes sub
    )

sourceDescriptorLeafHashM ::
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  ByteString
sourceDescriptorLeafHashM originKind srcKey lang sh totLen comm
  | originKind == 0 =
      -- srcKey is cborInt srcIdx
      blake2b256
        ( "MidgardInlineScriptSourceLeafV1"
            <> srcKey
            <> cborInt lang
            <> "\x58\x1c"
            <> sh
            <> cborInt totLen
            <> "\x58\x20"
            <> comm
        )
  | originKind == 1 =
      blake2b256
        ( "MidgardScriptSourceLeafV1\x01\x58\x26"
            <> srcKey
            <> cborInt lang
            <> "\x58\x1c"
            <> sh
            <> cborInt totLen
            <> "\x58\x20"
            <> comm
        )
  | otherwise = error "sourceDescriptorLeafHashM: bad originKind"

executionLeafHashM :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
executionLeafHashM lang purpLeaf srcLeaf redLeaf =
  blake2b256
    ( "MidgardScriptExecutionLeafV1"
        <> cborInt lang
        <> "\x58\x20"
        <> purpLeaf
        <> "\x58\x20"
        <> srcLeaf
        <> (if redLeaf == "" then "\x40" else "\x58\x20" <> redLeaf)
    )

-- ScriptSources control fixtures -----------------------------------------------

mkStage7Spec :: LateTx -> SsSpec
mkStage7Spec lt =
  SsSpec
    { ssCompact = lt.ltCompact
    , ssWs = lt.ltWs
    , ssLengths = lt.ltLengths
    , ssCtx = defaultCtxCbor
    , ssResInCnt = 1
    , ssSigCnt = 0
    , ssSigComm = h32 0xaa
    , ssResPeaks = []
    , ssStage = 7
    , ssSrcCnt = 0
    , ssSrcPeaks = []
    , ssRedCnt = 0
    , ssRedPeaks = []
    , ssReplayCur = 0
    , ssReplayRem = emptySchedHashModel
    , ssSpendIdx = 0
    , ssPurpCnt = 0
    , ssPurpPeaks = []
    , ssOutCur = 0
    , ssOutCnt = 0
    , ssOutPeaks = []
    , ssOutTot = 0
    , ssRecvScan = emptyReceiveSpec
    , ssInlCnt = 0
    , ssRedTot = 0
    , ssObsScan = emptyObserverSpec
    , ssDiscovery = emptyDiscoverySpec
    , ssOutProof = Nothing
    , ssPending = ""
    , ssMintFold = emptyMintFoldSpec {mfPolCnt = 0, mfPolCur = 0}
    , ssResSched = h32 0xdd
    }

mkDiscoverySpec :: LateTx -> Integer -> DiscoverySpec -> SsSpec
mkDiscoverySpec lt st disc =
  (mkStage7Spec lt)
    { ssStage = st
    , ssDiscovery = disc
    }

encodeNativeFromSs :: SsSpec -> ByteString
encodeNativeFromSs ss =
  encodeNativeControlModel
    NativeControlSpec
      { ncCompactCbor = ss.ssCompact
      , ncWitnessSetCbor = ss.ssWs
      , ncLengthsCbor = ss.ssLengths
      , ncContextCbor = ss.ssCtx
      , ncResolvedInputCount = ss.ssResInCnt
      , ncSpendInputCount = ss.ssSpendIdx
      , ncResolvedItemPeaks = ss.ssResPeaks
      , ncSignerCount = ss.ssSigCnt
      , ncSignerFrontierCommitment = ss.ssSigComm
      , ncSourceCount = ss.ssSrcCnt
      , ncSourcePeaks = ss.ssSrcPeaks
      , ncRedeemerCount = ss.ssRedCnt
      , ncRedeemerPeaks = ss.ssRedPeaks
      , ncPurposeCount = ss.ssPurpCnt
      , ncPurposePeaks = ss.ssPurpPeaks
      , ncOutputCount = ss.ssOutCnt
      , ncOutputPeaks = ss.ssOutPeaks
      , ncOutputDescriptorPeaks = ss.ssRecvScan.rcvDescPeaks
      , ncMintCount = ss.ssMintFold.mfAssetCnt
      , ncMintPeaks = ss.ssMintFold.mfAssetPeaks
      , ncExecutionCount = ss.ssDiscovery.dsExecCnt
      , ncExecutionPeaks = ss.ssDiscovery.dsExecPeaks
      , ncExecutionCursor = 0
      , ncLanguageBitmap = 0
      , ncResolutionScheduleHash = ss.ssResSched
      }

mkLateState :: LateTx -> Integer -> ByteString -> StateSpec
mkLateState lt pc workCbor =
  StateSpec
    { stTxId = lt.ltFixture.tfTxId
    , stTxComm = lt.ltTxComm
    , stCtxHash = ctxHash
    , stSourceKind = lt.ltSourceKind
    , stPriorRoot = priorRoot
    , stPhase = phaseScriptSources
    , stPc = pc
    , stWorkRoot = hashWorkWitness phaseScriptSources pc workCbor
    , stVerdict = verdictPending
    , stRejHash = noRejectionCodeHash
    }

mkLateTransition :: LateTx -> Integer -> ByteString -> ByteString -> (StateSpec, StateSpec, Data)
mkLateTransition lt pc preWork postWork =
  let pre = mkLateState lt pc preWork
      post = mkLateState lt (pc + 1) postWork
   in (pre, post, transitionD preWork (stateD post))

mkLateRejectTransition :: LateTx -> Integer -> ByteString -> Data -> (StateSpec, StateSpec, Data)
mkLateRejectTransition lt pc preWork reason =
  let pre = mkLateState lt pc preWork
      rejW = encodeTerminalRejW reason priorRoot
      post =
        StateSpec
          { stTxId = lt.ltFixture.tfTxId
          , stTxComm = lt.ltTxComm
          , stCtxHash = ctxHash
          , stSourceKind = lt.ltSourceKind
          , stPriorRoot = priorRoot
          , stPhase = phaseTerminal
          , stPc = pc + 1
          , stWorkRoot = hashWorkWitness phaseTerminal (pc + 1) rejW
          , stVerdict = verdictRejected
          , stRejHash = hashRejectionCode reason
          }
   in (pre, post, transitionD preWork (stateD post))

mkNativeHandoffTransition :: LateTx -> Integer -> ByteString -> ByteString -> (StateSpec, StateSpec, Data)
mkNativeHandoffTransition lt pc preWork nativeWork =
  let pre = mkLateState lt pc preWork
      post =
        StateSpec
          { stTxId = lt.ltFixture.tfTxId
          , stTxComm = lt.ltTxComm
          , stCtxHash = ctxHash
          , stSourceKind = lt.ltSourceKind
          , stPriorRoot = priorRoot
          , stPhase = phaseNativeScripts
          , stPc = pc + 1
          , stWorkRoot = hashWorkWitness phaseNativeScripts (pc + 1) nativeWork
          , stVerdict = verdictPending
          , stRejHash = noRejectionCodeHash
          }
   in (pre, post, transitionD preWork (stateD post))

-- Auxiliary witness builders ---------------------------------------------------

purposeAuxD :: Integer -> Integer -> ByteString -> ByteString -> [ByteString] -> Data
purposeAuxD pk pi' sh sub sibs =
  Constr 8 [I pk, I pi', B sh, B sub, List (B <$> sibs)]

sourceAuxD ::
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  [ByteString] ->
  Data
sourceAuxD si ok sk lt sh tl ic sibs =
  Constr 9 [I si, I ok, B sk, I lt, B sh, I tl, B ic, List (B <$> sibs)]

redeemerBeginAuxD :: Integer -> Integer -> Integer -> ByteString -> [ByteString] -> Data
redeemerBeginAuxD ii ic tl comm sibs =
  Constr 10 [I ii, I ic, I tl, B comm, List (B <$> sibs)]

descStepAuxD :: RedeemerItemSpec -> Bool -> Data -> Maybe Data -> Data
descStepAuxD cur openTail cp ncp =
  let act = Constr (if openTail then 1 else 0) []
   in Constr 18 [Constr 1 [], itemCtrlD cur, itemWitnessD act (Just cp) ncp]

-- L1 tx builders ---------------------------------------------------------------

mkYieldRefIn :: Integer -> ByteString -> ByteString -> TxInInfo
mkYieldRefIn idx roleName yieldSh =
  let ref = TxOutRef (TxId (toBuiltin (h32 0x50))) idx
   in TxInInfo
        ref
        TxOut
          { txOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin ownH))) Nothing
          , txOutValue = value 2_000_000 [(CurrencySymbol (toBuiltin refAuthPolicy), TokenName (toBuiltin roleName), 1)]
          , txOutDatum = NoOutputDatum
          , txOutReferenceScript = Just (ScriptHash (toBuiltin yieldSh))
          }

mkLateSpendTx ::
  (StateSpec, StateSpec, Data) ->
  Data ->
  Data ->
  [TxInInfo] ->
  [TxInInfo] ->
  Tx
mkLateSpendTx (pre, post, trans) aux red extraIns refs =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
   in mkSpendTx
        (Just (stepDatumD proverVkh (Just prep)))
        awardH
        (Just (stepDatumD proverVkh (Just winningStateD)))
        red
        inLov
        outLov
        preprodTesting.maxDisputeMoveFeeLovelace
        []
        extraIns
        refs

-- | Spend tx that also attaches yield reference inputs and zero withdrawals (+ withdraw redeemers for Aiken).
mkLateYieldSpendTx ::
  (StateSpec, StateSpec, Data) ->
  Data ->
  Data ->
  [TxInInfo] ->
  [TxInInfo] ->
  [ByteString] ->
  Tx
mkLateYieldSpendTx tr aux red extraIns refs yieldShs =
  let base = mkLateSpendTx tr aux red extraIns refs
      wCreds = [ScriptCredential (ScriptHash (toBuiltin sh)) | sh <- yieldShs]
   in base
        { withdrawals = [(c, 0) | c <- wCreds]
        , redeemers = base.redeemers <> [(Rewarding c, Constr 0 []) | c <- wCreds]
        }

-- | Rewarding tx for withdraw yield validators (@unique_semantic_dispatch_v1@).
mkLateYieldWithdrawTx ::
  ByteString ->
  [(TxOutRef, ByteString, StateSpec, Data)] ->
  [TxInInfo] ->
  Tx
mkLateYieldWithdrawTx yieldSh dispSpecs refs =
  let yCred = ScriptCredential (ScriptHash (toBuiltin yieldSh))
      mkIn (r, sh, pre, _) =
        let res = resolutionStateD (stateD pre) opHighOther (h32 0x77)
            prep = preparedStateD res (h32 0x88)
            dat = stepDatumD proverVkh (Just prep)
         in TxInInfo
              r
              TxOut
                { txOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin sh))) Nothing
                , txOutValue = adaValue 2_000_000
                , txOutDatum = OutputDatum (Datum (dataToBuiltinData dat))
                , txOutReferenceScript = Nothing
                }
      ins = mkIn <$> dispSpecs
      reds = [(Spending r, rd) | (r, _, _, rd) <- dispSpecs] <> [(Rewarding yCred, Constr 0 [])]
   in emptyTx
        { inputs = ins
        , referenceInputs = refs
        , withdrawals = [(yCred, 0)]
        , redeemers = reds
        }
