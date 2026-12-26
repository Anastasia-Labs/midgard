{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell oracle, CBOR/leaf builders, yield/spend transaction
fixtures, and LOP control helpers for
@Validators.FaultProofs.ValidationTraceSsMiddle@ (all 14 ScriptSources
middle/output-proof/main validators / 28 handlers + monolithic library exports).
Does not import any module under test.
-}
module Validators.FaultProofs.ValidationTraceSsMiddleModel (
  -- * Yield identities, refs & expect helpers
  authPolicy,
  yieldH0,
  yieldH1,
  yieldH2,
  yieldRef0,
  yieldRef1,
  yieldRef2,
  middleRoleName,
  lopStageRoleName,
  lopDescRoleName,
  lopScalarIntAttestRole,
  l17Redundant,
  yieldElseCases,
  rewardCase,

  -- * Native transaction & ScriptSources fixtures
  ctx0Cbor,
  MiddleTx (..),
  mkMiddleTx,
  mkMiddleTxWith,
  mkMintPolicyItem,
  mkMidStageSpec,
  mkMidState,
  mkMidStateWithCtx,
  mkMidStateWithRoot,
  mkMidTransition,
  mkMidTransitionWithCtx,
  mkMidTransitionWithRoot,
  mkMidRejectPost,
  mkMidRejectPostWithCtx,
  mkMidGrammarCertRef,

  -- * Independent leaf hashes & Merkle membership helpers
  purposeLeafHashM,
  referenceSourceLeafHashM,
  resolvedContextItemLeafHashM,
  outputItemLeafHashM,
  outputDescriptorLeafHashM,
  mintAssetLeafHashM,
  frontierMembershipSiblings,
  encodeInitialLopCtrlM,
  mkCustomAddrTerminalFixture,
  withFactsM,

  -- * Auxiliary witnesses & L1 transaction builders
  replayAuxD,
  lopBeginAuxD,
  lopStepAuxD,
  lopFinalizeAuxD,
  mintAssetAuxD,
  mkYieldRefIn,
  mkMiddleYieldTx,
  mkMidSpendTx,
  mkAuthSpendTx,
  mkPrepareSpendTx,
  midYield1Params,
  midYield3Params,
  auth3Params,
  prep2Params,
) where

import Data.Bits (shiftR, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.LoProof1Model (
  boundedItemCommitmentM,
  cborBytes,
  cborUint,
  emptyPairSeqM,
  encodeRawFrameM,
  frontierCommitmentM,
  initialScanCtrl,
  mapSumM,
  minimalHead,
  mkProofCtrl,
  mkScanCtrl,
  mkValueCtrl,
  optD,
  sumD,
  withAllFacts,
 )
import Kernels.NativeTxSupport (fieldOf)
import Kernels.VmWitness1Model (
  StateSpec (..),
  blake2b256,
  cborInt,
  defBytes,
  defaultCtxCbor,
  emptySchedHashModel,
  h28,
  h32,
  hashValidationContext,
  hashWorkWitness,
  serialiseDataBS,
  stateD,
  transitionD,
 )
import Kernels.VmWitness2Model (
  SsSpec (..),
  emptyDiscoverySpec,
  emptyMintFoldSpec,
  emptyObserverSpec,
  emptyReceiveSpec,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseScriptSources,
  phaseTerminal,
  verdictPending,
  verdictRejected,
 )
import PlutusLedgerApi.V3 (
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  toBuiltin,
 )
import Testing.Differential (Case (..), Expect (..))
import Testing.Tx (
  Tx (..),
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
 )
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  awardH,
  certPolicy,
  ctxHash,
  encodeTerminalRejW,
  hashOneStepEvidence,
  hashRejectionCode,
  hashState,
  mkOut,
  mkSpendTx,
  opHighOther,
  ownH,
  ownRef,
  preparedStateD,
  priorRoot,
  proverVkh,
  res0H,
  res1H,
  resolutionStateD,
  stepDatumD,
  threadPolicy,
  threadTokenName,
  winningStateD,
 )
import Validators.FaultProofs.ValidationTraceSsEarlyModel (
  grammarRef0,
  txProofCommitmentFor,
 )

-- Yield identities, refs & expect helpers -------------------------------------

authPolicy, yieldH0, yieldH1, yieldH2 :: ByteString
authPolicy = h28 0xc3
yieldH0 = h28 0xe1
yieldH1 = h28 0xe2
yieldH2 = h28 0xe3

yieldRef0, yieldRef1, yieldRef2 :: TxOutRef
yieldRef0 = TxOutRef (TxId (toBuiltin (h32 0x10))) 0
yieldRef1 = TxOutRef (TxId (toBuiltin (h32 0x11))) 0
yieldRef2 = TxOutRef (TxId (toBuiltin (h32 0x12))) 0

middleRoleName :: Integer -> ByteString
middleRoleName = \case
  0 -> "V1VtSsStage2AdvanceYield"
  1 -> "V1VtSsStage3ReplayYield"
  2 -> "V1VtSsStage3FinishYield"
  3 -> "V1VtSsStage4BeginYield"
  4 -> "V1VtSsStage4FinishYield"
  5 -> "V1VtSsStage6BeginPolicyYield"
  6 -> "V1VtSsStage6FoldAssetYield"
  7 -> "V1VtSsStage6FinishYield"
  _ -> error "middleRoleName: out of range"

lopStageRoleName :: Integer -> ByteString
lopStageRoleName = \case
  0 -> "V1VtLopStructureYield"
  5 -> "V1VtLopDatumAttachIntegerYield"
  17 -> "V1VtLopDatumAttachBytesYield"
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

yieldElseCases :: [Data] -> [Case]
yieldElseCases ps =
  let mCs = CurrencySymbol (toBuiltin threadPolicy)
      spendTx =
        emptyTx
          { inputs = [TxInInfo ownRef (mkOut ownH 2_000_000 [] Nothing)]
          , redeemers = [(Spending ownRef, I 0)]
          }
   in [ Case "else: minting rejected" ps (mintingContext emptyTx {redeemers = [(Minting mCs, I 0)]} mCs) Reject
      , Case "else: spending rejected" ps (spendingContext spendTx ownRef) Reject
      ]

rewardCase :: [Data] -> String -> Expect -> Tx -> Case
rewardCase ps label expect tx =
  Case
    { name = label
    , params = ps
    , scriptContext = rewardingContext tx (ScriptCredential (ScriptHash (toBuiltin yieldH0)))
    , expect
    }

-- Native transaction & ScriptSources fixtures ---------------------------------

-- | Validation context CBOR with @expected_network_id = 0@ (matching @LoProof1Model@ addresses).
ctx0Cbor :: ByteString
ctx0Cbor =
  serialiseDataBS $ List [I 1, B "midgard-consensus-v1", I 1_700_000_020_000, I 0, I 44, I 155_381, I 86_400]

data MiddleTx = MiddleTx
  { mtFixture :: SF.TxFixture
  , mtSourceKind :: Integer
  , mtCompact :: ByteString
  , mtWs :: ByteString
  , mtLengths :: ByteString
  , mtTxComm :: ByteString
  , mtOutputsField :: ByteString
  , mtMintField :: ByteString
  }

mkMiddleTxWith :: Integer -> SF.BodySpec -> MiddleTx
mkMiddleTxWith sourceKind spec =
  let tf = SF.mkTxFixture spec
      compact = if sourceKind == 0 then tf.tfCompactNormal else tf.tfCompactForced
      ws = tf.tfWitnessSetCbor
      lengths = tf.tfLengthsCbor
   in MiddleTx
        { mtFixture = tf
        , mtSourceKind = sourceKind
        , mtCompact = compact
        , mtWs = ws
        , mtLengths = lengths
        , mtTxComm = txProofCommitmentFor sourceKind compact ws lengths
        , mtOutputsField = fieldOf spec.bOutputs
        , mtMintField = fieldOf spec.bMint
        }

mkMiddleTx :: Integer -> [ByteString] -> [ByteString] -> MiddleTx
mkMiddleTx sourceKind outs mints =
  mkMiddleTxWith sourceKind SF.baseBody {SF.bOutputs = outs, SF.bMint = mints}

-- | Canonical CBOR @[policy_id_bytes, {asset_name_bytes: qty_int, ...}]@ item for field 5.
mkMintPolicyItem :: ByteString -> [(ByteString, Integer)] -> ByteString
mkMintPolicyItem polId assets =
  "\x82"
    <> defBytes polId
    <> minimalHead 5 (toInteger (length assets))
    <> mconcat [defBytes name <> cborInt qty | (name, qty) <- assets]

mkMidStageSpec :: MiddleTx -> Integer -> SsSpec
mkMidStageSpec mt st =
  SsSpec
    { ssCompact = mt.mtCompact
    , ssWs = mt.mtWs
    , ssLengths = mt.mtLengths
    , ssCtx = defaultCtxCbor
    , ssResInCnt = 1
    , ssSigCnt = 0
    , ssSigComm = h32 0xaa
    , ssResPeaks = []
    , ssStage = st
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
    , ssMintFold = emptyMintFoldSpec
    , ssResSched = h32 0xdd
    }

mkMidStateWithCtx :: MiddleTx -> ByteString -> ByteString -> Integer -> ByteString -> StateSpec
mkMidStateWithCtx mt cCbor pr pc workCbor =
  StateSpec
    { stTxId = mt.mtFixture.tfTxId
    , stTxComm = mt.mtTxComm
    , stCtxHash = hashValidationContext cCbor
    , stSourceKind = mt.mtSourceKind
    , stPriorRoot = pr
    , stPhase = phaseScriptSources
    , stPc = pc
    , stWorkRoot = hashWorkWitness phaseScriptSources pc workCbor
    , stVerdict = verdictPending
    , stRejHash = noRejectionCodeHash
    }

mkMidStateWithRoot :: MiddleTx -> ByteString -> Integer -> ByteString -> StateSpec
mkMidStateWithRoot mt pr pc workCbor =
  StateSpec
    { stTxId = mt.mtFixture.tfTxId
    , stTxComm = mt.mtTxComm
    , stCtxHash = ctxHash
    , stSourceKind = mt.mtSourceKind
    , stPriorRoot = pr
    , stPhase = phaseScriptSources
    , stPc = pc
    , stWorkRoot = hashWorkWitness phaseScriptSources pc workCbor
    , stVerdict = verdictPending
    , stRejHash = noRejectionCodeHash
    }

mkMidState :: MiddleTx -> Integer -> ByteString -> StateSpec
mkMidState mt = mkMidStateWithRoot mt priorRoot

mkMidTransitionWithCtx :: MiddleTx -> ByteString -> Integer -> ByteString -> ByteString -> (StateSpec, StateSpec, Data)
mkMidTransitionWithCtx mt cCbor pc preWork postWork =
  let pre = mkMidStateWithCtx mt cCbor priorRoot pc preWork
      post = mkMidStateWithCtx mt cCbor priorRoot (pc + 1) postWork
   in (pre, post, transitionD preWork (stateD post))

mkMidTransitionWithRoot :: MiddleTx -> ByteString -> Integer -> ByteString -> ByteString -> (StateSpec, StateSpec, Data)
mkMidTransitionWithRoot mt pr pc preWork postWork =
  let pre = mkMidStateWithRoot mt pr pc preWork
      post = mkMidStateWithRoot mt pr (pc + 1) postWork
   in (pre, post, transitionD preWork (stateD post))

mkMidTransition :: MiddleTx -> Integer -> ByteString -> ByteString -> (StateSpec, StateSpec, Data)
mkMidTransition mt = mkMidTransitionWithRoot mt priorRoot

mkMidRejectPostWithCtx :: MiddleTx -> ByteString -> ByteString -> Integer -> Data -> StateSpec
mkMidRejectPostWithCtx mt cCbor pr pc reason =
  let rejW = encodeTerminalRejW reason pr
   in StateSpec
        { stTxId = mt.mtFixture.tfTxId
        , stTxComm = mt.mtTxComm
        , stCtxHash = hashValidationContext cCbor
        , stSourceKind = mt.mtSourceKind
        , stPriorRoot = pr
        , stPhase = phaseTerminal
        , stPc = pc + 1
        , stWorkRoot = hashWorkWitness phaseTerminal (pc + 1) rejW
        , stVerdict = verdictRejected
        , stRejHash = hashRejectionCode reason
        }

mkMidRejectPost :: MiddleTx -> ByteString -> Integer -> Data -> StateSpec
mkMidRejectPost mt pr pc reason = mkMidRejectPostWithCtx mt defaultCtxCbor pr pc reason

mkMidGrammarCertRef :: MiddleTx -> Integer -> [ByteString] -> TxInInfo
mkMidGrammarCertRef mt fieldIdx items =
  TxInInfo grammarRef0 (SF.grammarCertOut mt.mtFixture.tfTxId fieldIdx items)

-- Independent leaf hashes & Merkle membership helpers -------------------------

purposeLeafHashM :: Integer -> Integer -> ByteString -> ByteString -> ByteString
purposeLeafHashM kind idx sh subj =
  blake2b256 ("MidgardScriptPurposeLeafV1" <> cborInt kind <> cborInt idx <> "\x58\x1c" <> sh <> defBytes subj)

referenceSourceLeafHashM :: ByteString -> Integer -> ByteString -> Integer -> ByteString -> ByteString
referenceSourceLeafHashM key lang sh len comm =
  blake2b256
    ( "MidgardScriptSourceLeafV1\x01\x58\x26"
        <> key
        <> cborInt lang
        <> "\x58\x1c"
        <> sh
        <> cborInt len
        <> "\x58\x20"
        <> comm
    )

resolvedContextItemLeafHashM :: Integer -> Integer -> ByteString -> ByteString -> ByteString
resolvedContextItemLeafHashM kind idx key val =
  blake2b256 ("MidgardResolvedContextItemLeafV1" <> cborInt kind <> cborInt idx <> defBytes key <> defBytes val)

outputItemLeafHashM :: Integer -> Integer -> ByteString -> ByteString
outputItemLeafHashM idx len comm =
  blake2b256 ("MidgardOutputItemLeafV1" <> cborInt idx <> cborInt len <> "\x58\x20" <> comm)

outputDescriptorLeafHashM :: Integer -> ByteString -> ByteString
outputDescriptorLeafHashM idx descCbor =
  blake2b256 ("MidgardOutputDescriptorLeafV1" <> cborInt idx <> defBytes descCbor)

mintAssetLeafHashM :: ByteString -> ByteString -> Integer -> ByteString
mintAssetLeafHashM polId assetName qty =
  blake2b256 ("MidgardMintAssetLeafV1\x58\x1c" <> polId <> defBytes assetName <> cborInt qty)

merkleBranchM :: ByteString -> ByteString -> ByteString
merkleBranchM l r = blake2b256 ("MidgardValidationMerkleBranchV1" <> l <> r)

-- | Sibling hashes for @leafIdx@ in a frontier built from @leaves@.
frontierMembershipSiblings :: [ByteString] -> Int -> [ByteString]
frontierMembershipSiblings leaves leafIdx =
  let n = length leaves
      findPeakRange offset bit
        | bit < 0 = error "frontierMembershipSiblings: index out of range"
        | testBit n bit =
            let size = 1 * (2 ^ bit)
             in if leafIdx < offset + size
                  then (offset, size)
                  else findPeakRange (offset + size) (bit - 1)
        | otherwise = findPeakRange offset (bit - 1)
      maxBit = length (takeWhile (> 0) (iterate (`shiftR` 1) n))
      (peakStart, peakSize) = findPeakRange 0 maxBit
      slice = take peakSize (drop peakStart leaves)
      relIdx = leafIdx - peakStart
      go [_] _ = []
      go level idx =
        let sibIdx = if even idx then idx + 1 else idx - 1
            sib = level !! sibIdx
         in sib : go (pairUp level) (idx `div` 2)
      pairUp (a : b : rest) = merkleBranchM a b : pairUp rest
      pairUp [] = []
      pairUp _ = error "pairUp: odd level"
   in go slice relIdx

-- | Canonical CBOR of @ledger_output_proof_v1.initial_control_v1(outIdx, totLen, itemComm)@.
encodeInitialLopCtrlM :: Integer -> Integer -> ByteString -> ByteString
encodeInitialLopCtrlM outIdx totLen itemComm =
  let (_, _, cbor) =
        mkProofCtrl 0 outIdx totLen itemComm initialScanCtrl Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
   in cbor

-- | Build a terminal LOP control (all 4 facts exact) + 16-item descriptor CBOR for any 29-byte address.
mkCustomAddrTerminalFixture :: Integer -> ByteString -> (ByteString, ByteString, Data, Data)
mkCustomAddrTerminalFixture outIdx addrBs =
  let outBytes = "\xa2\x00\x58\x1d" <> addrBs <> "\x01\x82\x00\xa0"
      outLen = toInteger (BS.length outBytes)
      (comm, _, _) = boundedItemCommitmentM 2 outIdx outBytes
      scanT = mkScanCtrl 7 outLen 2 0 addrBs 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      valSum = mapSumM emptyPairSeqM
      valT = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just valSum)
      dummySumCbor = "\x83\x58\x20" <> h32 0x44 <> "\x01\x01"
      dummySumD = Constr 0 [B (h32 0x44), I 1, I 1]
      descCbor =
        "\x90\x01"
          <> cborUint outIdx
          <> cborUint outLen
          <> cborBytes comm
          <> cborBytes addrBs
          <> cborUint 0
          <> cborUint 0
          <> cborBytes (frontierCommitmentM 0 [])
          <> cborUint 1
          <> cborInt (-1)
          <> cborBytes ""
          <> cborUint 0
          <> cborBytes ""
          <> dummySumCbor
          <> dummySumCbor
          <> dummySumCbor
      descD =
        Constr
          0
          [ I 1
          , I outIdx
          , I outLen
          , B comm
          , B addrBs
          , I 0
          , I 0
          , B (frontierCommitmentM 0 [])
          , I 1
          , I (-1)
          , B ""
          , I 0
          , B ""
          , dummySumD
          , dummySumD
          , dummySumD
          ]
      (cD, wF, _) = mkProofCtrl 6 outIdx outLen comm scanT (Just valT) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, ctrlWithFacts, _, _, _, _) = withAllFacts wF descCbor descD cD valSum Nothing
   in (ctrlWithFacts, descCbor, sumD valSum, optD Nothing)

-- | Replace the 4 fact slots (indices 13..16) of a 17-item LOP wire frame and encode.
withFactsM :: [Data] -> Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> ByteString
withFactsM wF mf0 mf1 mf2 mf3 =
  encodeRawFrameM (take 13 wF <> fmap (optD . fmap B) [mf0, mf1, mf2, mf3])

-- Auxiliary witnesses & L1 transaction builders -------------------------------

replayAuxD :: Integer -> Integer -> ByteString -> ByteString -> ByteString -> [Data] -> [Data] -> Data
replayAuxD kind ii key nextSched val proof sibs =
  Constr 7 [I kind, I ii, B key, B nextSched, B val, List proof, List sibs]

lopBeginAuxD :: Integer -> Integer -> ByteString -> [ByteString] -> Data
lopBeginAuxD outIdx totLen itemComm sibs =
  Constr 29 [I outIdx, I totLen, B itemComm, List (B <$> sibs)]

lopStepAuxD :: Data -> Data
lopStepAuxD proofWit = Constr 30 [proofWit]

lopFinalizeAuxD :: Data -> Data
lopFinalizeAuxD signerProof = Constr 31 [signerProof]

mintAssetAuxD :: Data -> Maybe Data -> Data
mintAssetAuxD cp mNext = Constr 35 [cp, maybe (Constr 1 []) (\n -> Constr 0 [n]) mNext]

mkYieldRefIn :: TxOutRef -> ByteString -> ByteString -> TxInInfo
mkYieldRefIn ref roleName yieldScriptHash =
  let out0 = mkOut ownH 2_000_000 [(authPolicy, roleName, 1)] Nothing
   in TxInInfo ref out0 {txOutReferenceScript = Just (ScriptHash (toBuiltin yieldScriptHash))}

-- | Transaction invoking a middle-stage withdraw yield at @yieldH0@.
mkMiddleYieldTx ::
  ByteString ->
  (StateSpec, StateSpec, Data) ->
  Data ->
  Integer ->
  Data ->
  [TxInInfo] ->
  Tx
mkMiddleYieldTx dispHash (pre, post, trans) aux roleIdx wdrlRed refs =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      dispIn = TxInInfo ownRef (mkOut dispHash 2_000_000 [(threadPolicy, threadTokenName, 1)] (Just (stepDatumD proverVkh (Just prep))))
      spendRed = Constr 1 [Constr 0 [I 0, I 0, trans, aux, I roleIdx, I 0]]
      yCred = ScriptCredential (ScriptHash (toBuiltin yieldH0))
   in emptyTx
        { inputs = [dispIn]
        , referenceInputs = refs
        , outputs = [mkOut awardH 1_500_000 [(threadPolicy, threadTokenName, 1)] (Just (stepDatumD proverVkh (Just winningStateD)))]
        , fee = preprodTesting.maxDisputeMoveFeeLovelace
        , withdrawals = [(yCred, 0)]
        , redeemers = [(Spending ownRef, spendRed), (Rewarding yCred, wdrlRed)]
        }

-- | Semantic winning spend tx without yield withdrawals (2-param spend validators).
mkMidSpendTx ::
  (StateSpec, StateSpec, Data) ->
  Data ->
  Data ->
  [TxInInfo] ->
  [TxInInfo] ->
  Tx
mkMidSpendTx tr aux spendRed extraIns refs = mkAuthSpendTx tr aux spendRed extraIns refs []

-- | Semantic winning spend tx with authenticated yield reference inputs & withdrawals.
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

-- | Prepare-selected spend tx for @script_sources_v1.main@.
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

-- Standard parameter lists ----------------------------------------------------

midYield1Params, midYield3Params, auth3Params, prep2Params :: [Data]
midYield1Params = [List [B ownH]]
midYield3Params = [List [B ownH], B certPolicy, B SF.grammarPolicy]
auth3Params = [B awardH, B threadPolicy, B authPolicy]
prep2Params = [List [B res0H, B res1H], B threadPolicy]
