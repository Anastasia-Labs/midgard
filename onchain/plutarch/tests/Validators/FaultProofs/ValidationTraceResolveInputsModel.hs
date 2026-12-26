{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell oracle, CBOR/MPF/LOP builders, and L1 transaction
fixtures for @Validators.FaultProofs.ValidationTraceResolveInputs@ (P133: all
7 real @resolve_inputs_*@ validators / 14 handlers). Does not import any
module under test.
-}
module Validators.FaultProofs.ValidationTraceResolveInputsModel (
  -- * Identities, params & expect helpers
  authPolicy,
  yieldH0,
  yieldH1,
  yieldRef0,
  yieldRef1,
  lopStageRoleName,
  lopDescRoleName,
  lopScalarIntAttestRole,
  l17Redundant,
  sem2Params,
  auth3Params,
  prep2Params,

  -- * Native transaction & ResolveInputs state fixtures
  RiTx (..),
  mkRiTx,
  mkRiTxBounds,
  ctxWithSlot,
  mkRiState,
  mkRiStateWithRoot,
  mkRiTransition,
  mkRiTransitionWithRoot,
  mkRiRejectPost,
  mkPendingRawCbor,
  mkControlRawCbor,
  encodeInitialLopCtrlM,
  withFactsM,

  -- * Auxiliary witnesses & L1 transaction builders
  memBeginAuxD,
  nonMemAuxD,
  lopStepAuxD,
  lopFinalizeAuxD,
  mkYieldRefIn,
  mkRiSpendTx,
  mkAuthSpendTx,
  mkPrepareSpendTx,
) where

import Data.ByteString (ByteString)
import Kernels.LoProof1Model (
  encodeRawFrameM,
  initialScanCtrl,
  mkProofCtrl,
  optD,
 )
import Kernels.VmWitness1Model (
  StateSpec (..),
  blake2b256,
  cborInt,
  defBytes,
  h28,
  h32,
  hashValidationContext,
  hashWorkWitness,
  serialiseDataBS,
  stateD,
  transitionD,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseResolveInputs,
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
import Testing.Differential (Expect (..))
import Testing.Tx (Tx (..))
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  awardH,
  encodeTerminalRejW,
  hashOneStepEvidence,
  hashRejectionCode,
  hashState,
  mkOut,
  mkSpendTx,
  opHighOther,
  ownH,
  preparedStateD,
  priorRoot,
  proverVkh,
  res0H,
  res1H,
  resolutionStateD,
  stepDatumD,
  threadPolicy,
  winningStateD,
 )

-- Identities, params & expect helpers -----------------------------------------

authPolicy, yieldH0, yieldH1 :: ByteString
authPolicy = h28 0xc3
yieldH0 = h28 0xe1
yieldH1 = h28 0xe2

yieldRef0, yieldRef1 :: TxOutRef
yieldRef0 = TxOutRef (TxId (toBuiltin (h32 0x10))) 0
yieldRef1 = TxOutRef (TxId (toBuiltin (h32 0x11))) 0

lopStageRoleName :: Integer -> ByteString
lopStageRoleName = \case
  0 -> "V1VtLopStructureYield"
  5 -> "V1VtLopDatumAttachIntegerYield"
  _ -> error "lopStageRoleName: unused role"

lopDescRoleName :: Integer -> ByteString
lopDescRoleName = \case
  0 -> "V1VtLopDescScanFactsYield"
  1 -> "V1VtLopDescRefScriptYield"
  2 -> "V1VtLopDescDatumSummaryYield"
  3 -> "V1VtLopDescValueSummaryYield"
  _ -> error "lopDescRoleName: out of range"

lopScalarIntAttestRole :: ByteString
lopScalarIntAttestRole = "V1VtLopScalarIntegerYield"

l17Redundant :: Expect
l17Redundant =
  ProvenRedundant
    "L17: a Plutus withdrawal always carries a withdraw redeemer (docs/cross-validator-facts.md, The yield's redeemer)"

sem2Params, auth3Params, prep2Params :: [Data]
sem2Params = [B awardH, B threadPolicy]
auth3Params = [B awardH, B threadPolicy, B authPolicy]
prep2Params = [List [B res0H, B res1H], B threadPolicy]

-- Native transaction & ResolveInputs state fixtures ---------------------------

data RiTx = RiTx
  { rtFixture :: SF.TxFixture
  , rtSourceKind :: Integer
  , rtCompact :: ByteString
  , rtWs :: ByteString
  , rtLengths :: ByteString
  , rtTxComm :: ByteString
  }

txProofCommM :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
txProofCommM kind compact ws lengths =
  let dom =
        if kind == 0
          then "MidgardNativeTxProofSourceV1\x01\x83"
          else "MidgardForcedTxProofSourceV1\x01\x83"
   in blake2b256 (dom <> defBytes compact <> defBytes ws <> defBytes lengths)

mkRiTxBounds :: Integer -> Integer -> Integer -> RiTx
mkRiTxBounds srcKind startB endB =
  let spec = SF.baseBody {SF.bStart = startB, SF.bEnd = endB}
      tf = SF.mkTxFixture spec
      compact = if srcKind == 0 then tf.tfCompactNormal else tf.tfCompactForced
      ws = tf.tfWitnessSetCbor
      lengths = tf.tfLengthsCbor
   in RiTx
        { rtFixture = tf
        , rtSourceKind = srcKind
        , rtCompact = compact
        , rtWs = ws
        , rtLengths = lengths
        , rtTxComm = txProofCommM srcKind compact ws lengths
        }

mkRiTx :: Integer -> RiTx
mkRiTx srcKind = mkRiTxBounds srcKind (-1) (-1)

ctxWithSlot :: Integer -> ByteString
ctxWithSlot slot =
  serialiseDataBS $ List [I 1, B "midgard-consensus-v1", I 1_700_000_020_000, I 0, I 44, I 155_381, I slot]

mkRiStateWithRoot :: RiTx -> ByteString -> ByteString -> Integer -> Integer -> ByteString -> StateSpec
mkRiStateWithRoot rt ctxCbor pr phase pc workCbor =
  StateSpec
    { stTxId = rt.rtFixture.tfTxId
    , stTxComm = rt.rtTxComm
    , stCtxHash = hashValidationContext ctxCbor
    , stSourceKind = rt.rtSourceKind
    , stPriorRoot = pr
    , stPhase = phase
    , stPc = pc
    , stWorkRoot = hashWorkWitness phase pc workCbor
    , stVerdict = verdictPending
    , stRejHash = noRejectionCodeHash
    }

mkRiState :: RiTx -> ByteString -> Integer -> ByteString -> StateSpec
mkRiState rt ctxCbor pc workCbor = mkRiStateWithRoot rt ctxCbor priorRoot phaseResolveInputs pc workCbor

mkRiTransitionWithRoot ::
  RiTx ->
  ByteString ->
  ByteString ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  (StateSpec, StateSpec, Data)
mkRiTransitionWithRoot rt ctxCbor pr pc preWork postPhase postWork =
  let pre = mkRiStateWithRoot rt ctxCbor pr phaseResolveInputs pc preWork
      post = mkRiStateWithRoot rt ctxCbor pr postPhase (pc + 1) postWork
   in (pre, post, transitionD preWork (stateD post))

mkRiTransition :: RiTx -> ByteString -> Integer -> ByteString -> ByteString -> (StateSpec, StateSpec, Data)
mkRiTransition rt ctxCbor pc preWork postWork =
  mkRiTransitionWithRoot rt ctxCbor priorRoot pc preWork phaseResolveInputs postWork

mkRiRejectPost :: RiTx -> ByteString -> ByteString -> Integer -> Data -> StateSpec
mkRiRejectPost rt ctxCbor pr pc reason =
  let rejW = encodeTerminalRejW reason pr
   in StateSpec
        { stTxId = rt.rtFixture.tfTxId
        , stTxComm = rt.rtTxComm
        , stCtxHash = hashValidationContext ctxCbor
        , stSourceKind = rt.rtSourceKind
        , stPriorRoot = pr
        , stPhase = phaseTerminal
        , stPc = pc + 1
        , stWorkRoot = hashWorkWitness phaseTerminal (pc + 1) rejW
        , stVerdict = verdictRejected
        , stRejHash = hashRejectionCode reason
        }

mkPendingRawCbor :: Integer -> Integer -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
mkPendingRawCbor srcKind itemIdx key nextSched descCbor outProofCbor =
  "\x86"
    <> cborInt srcKind
    <> cborInt itemIdx
    <> defBytes key
    <> defBytes nextSched
    <> defBytes descCbor
    <> defBytes outProofCbor

mkControlRawCbor ::
  RiTx ->
  ByteString ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString
mkControlRawCbor rt ctxCbor cursor remSched sigCnt sigComm pendingCbor resSched =
  "\x8a"
    <> defBytes rt.rtCompact
    <> defBytes rt.rtWs
    <> defBytes rt.rtLengths
    <> defBytes ctxCbor
    <> cborInt cursor
    <> defBytes remSched
    <> cborInt sigCnt
    <> defBytes sigComm
    <> defBytes pendingCbor
    <> defBytes resSched

encodeInitialLopCtrlM :: Integer -> Integer -> ByteString -> ByteString
encodeInitialLopCtrlM outIdx totLen itemComm =
  let (_, _, cbor) =
        mkProofCtrl 0 outIdx totLen itemComm initialScanCtrl Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
   in cbor

withFactsM :: [Data] -> Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> ByteString
withFactsM wF mf0 mf1 mf2 mf3 =
  encodeRawFrameM (take 13 wF <> fmap (optD . fmap B) [mf0, mf1, mf2, mf3])

-- Auxiliary witnesses & L1 transaction builders -------------------------------

memBeginAuxD :: Integer -> Integer -> ByteString -> ByteString -> ByteString -> [Data] -> Data -> Data
memBeginAuxD sk ii key nextSched descCbor proof sigProof =
  Constr 5 [I sk, I ii, B key, B nextSched, B descCbor, List proof, sigProof]

nonMemAuxD :: Integer -> Integer -> ByteString -> ByteString -> [Data] -> Data
nonMemAuxD sk ii key nextSched proof =
  Constr 6 [I sk, I ii, B key, B nextSched, List proof]

lopStepAuxD :: Data -> Data
lopStepAuxD proofWit = Constr 30 [proofWit]

lopFinalizeAuxD :: Data -> Data
lopFinalizeAuxD signerProof = Constr 31 [signerProof]

mkYieldRefIn :: TxOutRef -> ByteString -> ByteString -> TxInInfo
mkYieldRefIn ref roleName yieldScriptHash =
  let out0 = mkOut ownH 2_000_000 [(authPolicy, roleName, 1)] Nothing
   in TxInInfo ref out0 {txOutReferenceScript = Just (ScriptHash (toBuiltin yieldScriptHash))}

mkAuthSpendTx ::
  (StateSpec, StateSpec, Data) ->
  Data ->
  Data ->
  [TxInInfo] ->
  [TxInInfo] ->
  [(ByteString, Bool)] ->
  Tx
mkAuthSpendTx (pre, post, trans) aux spendRed extraIns refs yieldWdrls =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      baseTx =
        mkSpendTx
          (Just (stepDatumD proverVkh (Just prep)))
          awardH
          (Just (stepDatumD proverVkh (Just winningStateD)))
          spendRed
          inLov
          outLov
          preprodTesting.maxDisputeMoveFeeLovelace
          []
          extraIns
          refs
      wEntries = [(ScriptCredential (ScriptHash (toBuiltin h)), 0) | (h, _) <- yieldWdrls]
      rEntries = [(Rewarding (ScriptCredential (ScriptHash (toBuiltin h))), I 0) | (h, inc) <- yieldWdrls, inc]
   in baseTx
        { withdrawals = wEntries
        , redeemers = baseTx.redeemers <> rEntries
        }

mkRiSpendTx ::
  (StateSpec, StateSpec, Data) ->
  Data ->
  Data ->
  [TxInInfo] ->
  Tx
mkRiSpendTx tr aux spendRed extraIns = mkAuthSpendTx tr aux spendRed extraIns [] []

mkPrepareSpendTx ::
  StateSpec ->
  StateSpec ->
  Data ->
  Data ->
  Integer ->
  ByteString ->
  [ByteString] ->
  [TxInInfo] ->
  Tx
mkPrepareSpendTx pre post trans aux resolverIdx targetResolverHash sigs extraIns =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      spendRed = Constr 1 [Constr 0 [I 0, I 0, I resolverIdx, trans, aux]]
   in mkSpendTx
        (Just (stepDatumD proverVkh (Just res)))
        targetResolverHash
        (Just (stepDatumD proverVkh (Just prep)))
        spendRed
        inLov
        outLov
        preprodTesting.maxDisputeMoveFeeLovelace
        sigs
        extraIns
        []
