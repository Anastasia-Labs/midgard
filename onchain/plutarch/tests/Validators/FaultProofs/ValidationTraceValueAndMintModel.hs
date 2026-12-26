{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell fixtures, descriptor / Merkle / MPF models, and
validation-trace transaction helpers for
@Validators.FaultProofs.ValidationTraceValueAndMint@ (P100 + P101).
Does not import any module under test.
-}
module Validators.FaultProofs.ValidationTraceValueAndMintModel (
  -- * Identities & refs
  threadPolicy,
  authPolicy,
  proverVkh,
  awardH,
  ownH,
  yieldH,
  replayDispH,
  outputDispH,
  mintDispH,
  res0H,
  res1H,
  polA,
  polB,
  threadTokenName,
  priorRoot,
  opHighOther,
  ownRef,
  otherRef,
  yieldRef,

  -- * Validation-trace datums, hashes & L1 txs
  hashState,
  hashOneStepEvidence,
  hashRejectionCode,
  encodeTerminalRejW,
  terminalAccW,
  stepDatumD,
  resolutionStateD,
  preparedStateD,
  winningStateD,
  mkOut,
  mkSpendTx,
  mkYieldRefIn,
  mkAssetFoldSpendTx,
  mkAssetFoldYieldTx,
  spendCase,
  rewardCase,
  elseCases,
  yieldElseCases,
  siblingIn,
  d2Defect,
  shapeOnlyAction,
  l17Redundant,

  -- * ValueAndMint state & work-witness builders
  baseTxFixture,
  ctxHash,
  mkVamState,
  mkRejectPost,
  mkAcceptPost,
  mkVamControl,
  mkVamTransition,

  -- * Descriptors & Merkle frontiers
  encodeDescriptorModel,
  assetLeafHashModel,
  mintLeafHashModel,
  resolvedItemLeafHashModel,
  outputDescLeafHashModel,
  merkleSiblings,

  -- * MPF proofs & asset-fold claim Data builders
  mpfEmptyRoot,
  mpfSingleRoot,
  mpfTwoLeafInsertProof,
  mutationD,
  updatedD,
  limitExceededD,
  mutationInvalidD,
  descClaimD,
  foldClaimD,

  -- * Auxiliary witnesses
  noAuxD,
  replayInputAuxD,
  outputDescAuxD,
  replayAssetAuxD,
  outputAssetAuxD,
  mintAssetAuxD,
) where

import Data.Bits (shiftR, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.VmWitness1Model (
  NativeControlSpec (..),
  StateSpec (..),
  TxFixture (..),
  ValueAccSpec (..),
  ValueAndMintSpec (..),
  blake2b256,
  buildPeaks,
  cborInt,
  defBytes,
  defaultCtxCbor,
  emptySchedHashModel,
  encodeValueAndMintControlModel,
  frontierCommitment,
  h28,
  h32,
  hashValidationContext,
  hashWorkWitness,
  initValueAccSpec,
  mkDefaultNativeControl,
  mkTxFixture,
  optionD,
  peaksD,
  serialiseDataBS,
  stateD,
  transitionD,
  valueAccD,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseTerminal,
  phaseValueAndMint,
  verdictAccepted,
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
  PubKeyHash (..),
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
import Testing.Differential (Case (..), Expect (..))
import Testing.Tx (
  Tx (..),
  adaValue,
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
  value,
 )

-- Shared identities & refs ----------------------------------------------------

threadPolicy, authPolicy, proverVkh, awardH, ownH, yieldH :: ByteString
replayDispH, outputDispH, mintDispH, res0H, res1H, polA, polB :: ByteString
threadPolicy = h28 0xc1
authPolicy = h28 0xc3
proverVkh = h28 0xa1
awardH = h28 0xb7
ownH = h28 0xbf
yieldH = h28 0xd1
replayDispH = h28 0xe1
outputDispH = h28 0xe2
mintDispH = h28 0xe3
res0H = h28 0xb1
res1H = h28 0xb2
polA = h28 0x41
polB = h28 0x42

threadTokenName, priorRoot, opHighOther :: ByteString
threadTokenName = h32 0x77
priorRoot = h32 0xbb
opHighOther = h32 0x99

ownRef, otherRef, yieldRef :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (h32 0x01))) 0
otherRef = TxOutRef (TxId (toBuiltin (h32 0x02))) 0
yieldRef = TxOutRef (TxId (toBuiltin (h32 0x03))) 0

-- Validation-trace datums, hashes & L1 txs ------------------------------------

hashState :: StateSpec -> ByteString
hashState s =
  blake2b256 $
    "MidgardValidationMachineStateV1\x8e\x01"
      <> defBytes (h32 0x11)
      <> defBytes s.stTxId
      <> defBytes s.stTxComm
      <> defBytes s.stCtxHash
      <> cborInt s.stSourceKind
      <> defBytes s.stPriorRoot
      <> cborInt s.stPhase
      <> cborInt s.stPc
      <> defBytes s.stWorkRoot
      <> cborInt 1_000_000_000
      <> cborInt 10_000_000
      <> cborInt s.stVerdict
      <> defBytes s.stRejHash

hashOneStepEvidence :: Data -> Data -> ByteString
hashOneStepEvidence trans aux =
  blake2b256 ("MidgardValidationOneStepEvidenceV1" <> serialiseDataBS (List [trans, aux]))

hashRejectionCode :: Data -> ByteString
hashRejectionCode reason =
  blake2b256 ("MidgardValidationRejectCodeV1" <> serialiseDataBS reason)

encodeTerminalRejW :: Data -> ByteString -> ByteString
encodeTerminalRejW reason pr =
  "\x84\x02" <> serialiseDataBS reason <> defBytes pr <> "\x41\x80"

terminalAccW :: ByteString
terminalAccW = "\x82\x01\x40"

stepDatumD :: ByteString -> Maybe Data -> Data
stepDatumD prover mState = Constr 0 [B prover, maybe (Constr 1 []) (\s -> Constr 0 [s]) mState]

resolutionStateD :: Data -> ByteString -> ByteString -> Data
resolutionStateD pre opHigh chalHigh = Constr 0 [I 1, pre, B opHigh, B chalHigh]

preparedStateD :: Data -> ByteString -> Data
preparedStateD res evHash = Constr 0 [I 1, res, B evHash]

winningStateD :: Data
winningStateD = Constr 0 [I 1]

mkOut :: ByteString -> Integer -> [(ByteString, ByteString, Integer)] -> Maybe Data -> TxOut
mkOut sh lov toks mDatum =
  TxOut
    { txOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin sh))) Nothing
    , txOutValue =
        if null toks
          then adaValue lov
          else value lov [(CurrencySymbol (toBuiltin p), TokenName (toBuiltin n), q) | (p, n, q) <- toks]
    , txOutDatum = maybe NoOutputDatum (OutputDatum . Datum . dataToBuiltinData) mDatum
    , txOutReferenceScript = Nothing
    }

mkSpendTx ::
  Maybe Data ->
  ByteString ->
  Maybe Data ->
  Data ->
  Integer ->
  Integer ->
  Integer ->
  [ByteString] ->
  [TxInInfo] ->
  [TxInInfo] ->
  Tx
mkSpendTx inDat outSh outDat red inLov outLov feeVal sigs extraIns refs =
  let ownIn = TxInInfo ownRef (mkOut ownH inLov [(threadPolicy, threadTokenName, 1)] inDat)
      contOut = mkOut outSh outLov [(threadPolicy, threadTokenName, 1)] outDat
   in emptyTx
        { inputs = ownIn : extraIns
        , referenceInputs = refs
        , outputs = [contOut]
        , fee = feeVal
        , signatories = PubKeyHash . toBuiltin <$> sigs
        , redeemers = [(Spending ownRef, red)]
        }

mkYieldRefIn :: ByteString -> ByteString -> Maybe ByteString -> TxInInfo
mkYieldRefIn pol role mScriptH =
  let baseOut = mkOut ownH 2_000_000 [(pol, role, 1)] Nothing
   in TxInInfo
        yieldRef
        baseOut {txOutReferenceScript = ScriptHash . toBuiltin <$> mScriptH}

mkAssetFoldSpendTx ::
  Maybe Data ->
  Data ->
  Integer ->
  Integer ->
  Integer ->
  [TxInInfo] ->
  [TxInInfo] ->
  [(Credential, Integer)] ->
  [(ScriptPurpose, Data)] ->
  Tx
mkAssetFoldSpendTx inDat red inLov outLov feeVal extraIns refs wdrls extraReds =
  let base = mkSpendTx inDat awardH (Just (stepDatumD proverVkh (Just winningStateD))) red inLov outLov feeVal [] extraIns refs
   in base
        { withdrawals = wdrls
        , redeemers = (Spending ownRef, red) : extraReds
        }

mkAssetFoldYieldTx ::
  [(TxOutRef, ByteString, Data)] ->
  Tx
mkAssetFoldYieldTx dispInputs =
  let yCred = ScriptCredential (ScriptHash (toBuiltin yieldH))
      ins = [TxInInfo ref (mkOut sh 2_000_000 [] Nothing) | (ref, sh, _) <- dispInputs]
      spendReds = [(Spending ref, red) | (ref, _, red) <- dispInputs]
   in emptyTx
        { inputs = ins
        , withdrawals = [(yCred, 0)]
        , redeemers = spendReds <> [(Rewarding yCred, I 0)]
        }

spendCase :: [Data] -> String -> Expect -> Tx -> Case
spendCase ps label expect tx =
  Case
    { name = label
    , params = ps
    , scriptContext = spendingContext tx ownRef
    , expect
    }

rewardCase :: [Data] -> String -> Expect -> Tx -> Case
rewardCase ps label expect tx =
  let yCred = ScriptCredential (ScriptHash (toBuiltin yieldH))
   in Case
        { name = label
        , params = ps
        , scriptContext = rewardingContext tx yCred
        , expect
        }

elseCases :: [Data] -> [Case]
elseCases ps =
  let mCs = CurrencySymbol (toBuiltin threadPolicy)
      rCred = ScriptCredential (ScriptHash (toBuiltin ownH))
   in [ Case
          "else: minting rejected"
          ps
          (mintingContext emptyTx {mint = [(mCs, TokenName "", 1)], redeemers = [(Minting mCs, I 0)]} mCs)
          Reject
      , Case
          "else: rewarding rejected"
          ps
          (rewardingContext emptyTx {withdrawals = [(rCred, 0)], redeemers = [(Rewarding rCred, I 0)]} rCred)
          Reject
      ]

yieldElseCases :: [Data] -> [Case]
yieldElseCases ps =
  let mCs = CurrencySymbol (toBuiltin threadPolicy)
      sIn = TxInInfo ownRef (mkOut yieldH 2_000_000 [] Nothing)
   in [ Case
          "else: minting rejected"
          ps
          (mintingContext emptyTx {mint = [(mCs, TokenName "", 1)], redeemers = [(Minting mCs, I 0)]} mCs)
          Reject
      , Case
          "else: spending rejected"
          ps
          (spendingContext emptyTx {inputs = [sIn], redeemers = [(Spending ownRef, I 0)]} ownRef)
          Reject
      ]

siblingIn :: TxInInfo
siblingIn = TxInInfo otherRef (mkOut ownH 2_000_000 [(threadPolicy, threadTokenName, 1)] Nothing)

d2Defect :: Expect
d2Defect =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

shapeOnlyAction :: Expect
shapeOnlyAction =
  ShapeOnly
    "D1: unread trailing field on single-constructor action changes no decision and reaches no output"

l17Redundant :: Expect
l17Redundant =
  ProvenRedundant
    "L17: a withdrawal from a Plutus script always carries a withdraw redeemer (docs/cross-validator-facts.md, The yield's redeemer)"

-- ValueAndMint state & work-witness builders ----------------------------------

baseTxFixture :: TxFixture
baseTxFixture = mkTxFixture 0 []

ctxHash :: ByteString
ctxHash = hashValidationContext defaultCtxCbor

mkVamState :: Integer -> ByteString -> StateSpec
mkVamState pc w =
  StateSpec
    { stTxId = baseTxFixture.fxTxId
    , stTxComm = baseTxFixture.fxTxComm
    , stCtxHash = ctxHash
    , stSourceKind = 0
    , stPriorRoot = priorRoot
    , stPhase = phaseValueAndMint
    , stPc = pc
    , stWorkRoot = hashWorkWitness phaseValueAndMint pc w
    , stVerdict = verdictPending
    , stRejHash = noRejectionCodeHash
    }

mkRejectPost :: StateSpec -> Data -> StateSpec
mkRejectPost pre reason =
  let pc' = pre.stPc + 1
      w' = encodeTerminalRejW reason priorRoot
   in pre
        { stPhase = phaseTerminal
        , stPc = pc'
        , stWorkRoot = hashWorkWitness phaseTerminal pc' w'
        , stVerdict = verdictRejected
        , stRejHash = hashRejectionCode reason
        }

mkAcceptPost :: StateSpec -> StateSpec
mkAcceptPost pre =
  let pc' = pre.stPc + 1
   in pre
        { stPhase = phaseTerminal
        , stPc = pc'
        , stWorkRoot = hashWorkWitness phaseTerminal pc' terminalAccW
        , stVerdict = verdictAccepted
        , stRejHash = noRejectionCodeHash
        }

mkVamControl :: (NativeControlSpec -> NativeControlSpec) -> (ValueAndMintSpec -> ValueAndMintSpec) -> ValueAndMintSpec
mkVamControl fNat fVam =
  let nc = fNat (mkDefaultNativeControl baseTxFixture)
      baseVam =
        ValueAndMintSpec
          { vmNatCtrl = nc
          , vmStage = 0
          , vmReplaySched = emptySchedHashModel
          , vmReplayCur = 0
          , vmReplayAssetCur = 0
          , vmReplayValHash = noRejectionCodeHash
          , vmReplayRemSched = emptySchedHashModel
          , vmOutCur = 0
          , vmOutAssetCur = 0
          , vmMintCur = 0
          , vmAcc = initValueAccSpec
          }
   in fVam baseVam

mkVamTransition :: Integer -> ValueAndMintSpec -> ValueAndMintSpec -> (StateSpec, StateSpec, Data)
mkVamTransition pc preCtrl postCtrl =
  let preW = encodeValueAndMintControlModel preCtrl
      postW = encodeValueAndMintControlModel postCtrl
      pre = mkVamState pc preW
      post = mkVamState (pc + 1) postW
   in (pre, post, transitionD preW (stateD post))

-- Descriptors & Merkle frontiers ----------------------------------------------

merkleBranchHash :: ByteString -> ByteString -> ByteString
merkleBranchHash l r = blake2b256 ("MidgardValidationMerkleBranchV1" <> l <> r)

merkleSiblings :: [ByteString] -> Int -> [ByteString]
merkleSiblings leaves leafIdx =
  let n = length leaves
      findPeakRange offset bit
        | bit < 0 = error "merkleSiblings: index out of range"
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
      pairUp (a : b : rest) = merkleBranchHash a b : pairUp rest
      pairUp [] = []
      pairUp _ = error "merkleSiblings: odd level"
   in go slice relIdx

assetLeafHashModel :: ByteString -> ByteString -> Integer -> ByteString
assetLeafHashModel pol name qty =
  blake2b256 ("MidgardLedgerOutputAssetLeafV1\x83" <> defBytes pol <> defBytes name <> cborInt qty)

mintLeafHashModel :: ByteString -> ByteString -> Integer -> ByteString
mintLeafHashModel pol name qty =
  blake2b256 ("MidgardMintAssetLeafV1" <> defBytes pol <> defBytes name <> cborInt qty)

resolvedItemLeafHashModel :: Integer -> Integer -> ByteString -> ByteString -> ByteString
resolvedItemLeafHashModel srcKind idx key valBytes =
  blake2b256 ("MidgardResolvedContextItemLeafV1" <> cborInt srcKind <> cborInt idx <> defBytes key <> defBytes valBytes)

outputDescLeafHashModel :: Integer -> ByteString -> ByteString
outputDescLeafHashModel outIdx descCbor =
  blake2b256 ("MidgardOutputDescriptorLeafV1" <> cborInt outIdx <> defBytes descCbor)

{- | Canonical 16-item @LedgerOutputCommitmentV1@ CBOR with no reference script
and valid enterprise payment address @0x60 || 0x11^28@.
-}
encodeDescriptorModel ::
  Integer ->
  Integer ->
  Integer ->
  [(ByteString, ByteString, Integer)] ->
  (ByteString, [(Integer, ByteString)], [ByteString])
encodeDescriptorModel idx totalLen lovelace assets =
  let leaves = [assetLeafHashModel p n q | (p, n, q) <- assets]
      cnt = toInteger (length leaves)
      peaks = buildPeaks leaves
      frontier = frontierCommitment cnt peaks
      addr29 = BS.cons 0x60 (h28 0x11)
      sumEnc = "\x83\x58\x20" <> h32 0x55 <> "\x01\x04"
      cbor =
        "\x90\x01"
          <> cborInt idx
          <> cborInt totalLen
          <> defBytes (h32 0x22)
          <> defBytes addr29
          <> cborInt lovelace
          <> cborInt cnt
          <> defBytes frontier
          <> cborInt 32
          <> "\x20\x40\x00\x40"
          <> sumEnc
          <> sumEnc
          <> sumEnc
   in (cbor, peaks, leaves)

-- MPF proofs & asset-fold claim Data builders ---------------------------------

mpfEmptyRoot :: ByteString
mpfEmptyRoot = noRejectionCodeHash

mpfCombine :: ByteString -> ByteString -> ByteString
mpfCombine a b = blake2b256 (a <> b)

mpfNibble :: ByteString -> Int -> Int
mpfNibble b i =
  let w = fromIntegral (BS.index b (i `div` 2)) :: Int
   in if even i then w `div` 16 else w `mod` 16

mpfNibbles :: ByteString -> Int -> Int -> ByteString
mpfNibbles b from to
  | from >= to = BS.empty
  | otherwise = BS.pack [fromIntegral (mpfNibble b i) | i <- [from .. to - 1]]

mpfSuffix :: ByteString -> Int -> ByteString
mpfSuffix path cur
  | even cur = BS.cons 0xff (BS.drop (cur `div` 2) path)
  | otherwise = BS.cons 0x10 (BS.cons (fromIntegral (mpfNibble path cur)) (BS.drop ((cur + 1) `div` 2) path))

mpfMerkleTree :: [ByteString] -> ByteString
mpfMerkleTree [h] = h
mpfMerkleTree hs = mpfMerkleTree (pairUp hs)
  where
    pairUp (x : y : rest) = mpfCombine x y : pairUp rest
    pairUp _ = []

mpfSparse16 :: Int -> ByteString -> Int -> ByteString -> ByteString
mpfSparse16 me meH oth othH =
  mpfMerkleTree [if i == me then meH else if i == oth then othH else noRejectionCodeHash | i <- [0 .. 15]]

mpfSingleRoot :: ByteString -> Integer -> ByteString
mpfSingleRoot unit delta =
  mpfCombine (BS.cons 0xff (blake2b256 unit)) (blake2b256 (cborInt delta))

{- | Given an existing single-entry trie @(unit1, v1)@, compute @(oldRoot, newRoot, proof)@
for inserting a distinct second unit @(unit2, v2)@ via one @Leaf@ step.
-}
mpfTwoLeafInsertProof :: ByteString -> Integer -> ByteString -> Integer -> (ByteString, ByteString, [Data])
mpfTwoLeafInsertProof unit1 v1 unit2 v2 =
  let p1 = blake2b256 unit1
      p2 = blake2b256 unit2
      vh1 = blake2b256 (cborInt v1)
      vh2 = blake2b256 (cborInt v2)
      skip = length (takeWhile (\i -> mpfNibble p1 i == mpfNibble p2 i) [0 .. 63])
      nc = skip + 1
      step = Constr 2 [I (toInteger skip), B p1, B vh1]
      oldRoot = mpfSingleRoot unit1 v1
      below1 = mpfCombine (mpfSuffix p1 nc) vh1
      below2 = mpfCombine (mpfSuffix p2 nc) vh2
      branch = mpfSparse16 (mpfNibble p2 skip) below2 (mpfNibble p1 skip) below1
      newRoot = mpfCombine (mpfNibbles p2 0 skip) branch
   in (oldRoot, newRoot, [step])

mutationD :: Bool -> Integer -> [Data] -> Data
mutationD wasPres oldDelta proof =
  Constr 0 [Constr (if wasPres then 1 else 0) [], I oldDelta, List proof]

updatedD :: ValueAccSpec -> Data
updatedD acc = Constr 0 [valueAccD acc]

limitExceededD :: Data
limitExceededD = Constr 1 []

mutationInvalidD :: Data
mutationInvalidD = Constr 2 []

descClaimD :: ByteString -> Integer -> [(Integer, ByteString)] -> [ByteString] -> Integer -> Data
descClaimD descCbor assetIdx peaks sibs assetCnt =
  Constr 0 [B descCbor, I assetIdx, peaksD peaks, List (B <$> sibs), I assetCnt]

foldClaimD :: ByteString -> ByteString -> Integer -> Data -> ValueAccSpec -> Data -> Maybe Data -> Data
foldClaimD pol name qty mut preAcc outcome mDesc =
  Constr 0 [B pol, B name, I qty, mut, valueAccD preAcc, outcome, optionD mDesc]

-- Auxiliary witnesses ---------------------------------------------------------

noAuxD :: Data
noAuxD = Constr 0 []

replayInputAuxD :: Integer -> Integer -> ByteString -> ByteString -> ByteString -> [ByteString] -> Data
replayInputAuxD sk ii key ns val sibs =
  Constr 7 [I sk, I ii, B key, B ns, B val, List [], List (B <$> sibs)]

outputDescAuxD :: Integer -> ByteString -> [ByteString] -> Data
outputDescAuxD outIdx descCbor sibs =
  Constr 34 [I outIdx, B descCbor, List (B <$> sibs)]

replayAssetAuxD ::
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  [(Integer, ByteString)] ->
  [ByteString] ->
  Data ->
  Data
replayAssetAuxD sk ii key ns descCbor assetIdx pol name qty peaks sibs mut =
  Constr 24 [I sk, I ii, B key, B ns, B descCbor, I assetIdx, B pol, B name, I qty, peaksD peaks, List (B <$> sibs), mut]

outputAssetAuxD ::
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  [(Integer, ByteString)] ->
  [ByteString] ->
  Data ->
  Data
outputAssetAuxD outIdx descCbor assetIdx pol name qty peaks sibs mut =
  Constr 25 [I outIdx, B descCbor, I assetIdx, B pol, B name, I qty, peaksD peaks, List (B <$> sibs), mut]

mintAssetAuxD :: Integer -> ByteString -> ByteString -> Integer -> [ByteString] -> Data -> Data
mintAssetAuxD mintIdx pol name qty sibs mut =
  Constr 26 [I mintIdx, B pol, B name, I qty, List (B <$> sibs), mut]
