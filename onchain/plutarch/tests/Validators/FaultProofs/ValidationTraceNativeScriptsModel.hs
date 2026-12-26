{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell fixtures, BoundedItem chunk-proof / script-proof /
native-script frame models, and validation-trace transaction builders for
@Validators.FaultProofs.ValidationTraceNativeScripts@ (P104 + P105 + P106).
Does not import any module under test.
-}
module Validators.FaultProofs.ValidationTraceNativeScriptsModel (
  -- * Identities & refs
  threadPolicy,
  authPolicy,
  preimageCertPolicy,
  proverVkh,
  awardH,
  ownH,
  yieldH,
  dispH,
  res0H,
  res1H,
  threadTokenName,
  priorRoot,
  opHighOther,
  ownRef,
  otherRef,
  yieldRef,
  certRef,

  -- * Validation-trace datums, hashes & L1 txs
  hashState,
  hashOneStepEvidence,
  hashRejectionCode,
  encodeTerminalRejW,
  stepDatumD,
  resolutionStateD,
  preparedStateD,
  winningStateD,
  mkOut,
  mkSpendTx,
  mkYieldRefIn,
  mkItemSpendTx,
  mkItemYieldTx,
  spendCase,
  rewardCase,
  elseCases,
  yieldElseCases,
  siblingIn,
  d2Defect,
  shapeOnlyAction,
  shapeOnlyFrame,
  l17Redundant,

  -- * Native transaction fixtures & states
  NtTx (..),
  mkNtTx,
  ctxHash,
  mkState,
  mkRejectPost,

  -- * Merkle siblings, signer proofs & script-proof leaves
  merkleSiblings,
  signerLeafHash,
  signerFrontierPeaks,
  signerFrontierCommitment,
  signerSiblings,
  noSignerProofD,
  membershipProofD,
  emptySignerProofD,
  belowFirstProofD,
  aboveLastProofD,
  betweenProofD,
  purposeLeafHashModel,
  inlineSourceLeafHashModel,
  executionLeafHashModel,
  encodeScriptIntegrityW,

  -- * BoundedItem chunk proofs & native-script CBOR / frame hashing
  itemCommitmentModel,
  chunkProofD,
  versionedScriptCbor,
  hashFrameModel,
  frameD,
  mkBaseNativeCtrl,
  mkBasePhaseACtrl,

  -- * Auxiliary witnesses & routes
  noAuxD,
  fieldChunkAuxD,
  tokenAuxD,
  frameAuxD,
  nativeExecDescAuxD,
  inlineCarriageD,
  walkRouteD,
  certRouteD,
) where

import Data.Bits (shiftR, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.VmWitness1Model (
  NativeControlSpec (..),
  PhaseANativeSpec (..),
  StateSpec (..),
  blake2b256,
  buildPeaks,
  cborInt,
  defBytes,
  defaultCtxCbor,
  encodeNativeControlModel,
  frontierCommitment,
  h28,
  h32,
  hashValidationContext,
  hashWorkWitness,
  optionD,
  peaksD,
  serialiseDataBS,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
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
import Validators.FaultProofs.SubjectFixture qualified as SF

-- Shared identities & refs ----------------------------------------------------

threadPolicy, authPolicy, preimageCertPolicy :: ByteString
proverVkh, awardH, ownH, yieldH, dispH, res0H, res1H :: ByteString
threadPolicy = h28 0xc1
authPolicy = h28 0xc3
preimageCertPolicy = h28 0xc4
proverVkh = h28 0xa1
awardH = h28 0xb7
ownH = h28 0xbf
yieldH = h28 0xd1
dispH = h28 0xe1
res0H = h28 0xb1
res1H = h28 0xb2

threadTokenName, priorRoot, opHighOther :: ByteString
threadTokenName = h32 0x77
priorRoot = h32 0xbb
opHighOther = h32 0x99

ownRef, otherRef, yieldRef, certRef :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (h32 0x01))) 0
otherRef = TxOutRef (TxId (toBuiltin (h32 0x02))) 0
yieldRef = TxOutRef (TxId (toBuiltin (h32 0x03))) 0
certRef = TxOutRef (TxId (toBuiltin (h32 0x04))) 0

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

mkItemSpendTx ::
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
mkItemSpendTx inDat red inLov outLov feeVal extraIns refs wdrls extraReds =
  let base = mkSpendTx inDat awardH (Just (stepDatumD proverVkh (Just winningStateD))) red inLov outLov feeVal [] extraIns refs
   in base
        { withdrawals = wdrls
        , redeemers = (Spending ownRef, red) : extraReds
        }

mkItemYieldTx ::
  [(TxOutRef, ByteString, Maybe Data, Data)] ->
  [TxInInfo] ->
  [TxOut] ->
  Data ->
  Tx
mkItemYieldTx dispInputs refs outs routeRed =
  let yCred = ScriptCredential (ScriptHash (toBuiltin yieldH))
      ins = [TxInInfo ref (mkOut sh 2_000_000 [] mDat) | (ref, sh, mDat, _) <- dispInputs]
      spendReds = [(Spending ref, red) | (ref, _, _, red) <- dispInputs]
   in emptyTx
        { inputs = ins
        , referenceInputs = refs
        , outputs = outs
        , withdrawals = [(yCred, 0)]
        , redeemers = spendReds <> [(Rewarding yCred, routeRed)]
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

shapeOnlyFrame :: Expect
shapeOnlyFrame =
  ShapeOnly
    "D1: trailing field on NativeScriptFrameV1 is unread and hash_frame_v1 canonically re-encodes only the 6 fields"

l17Redundant :: Expect
l17Redundant =
  ProvenRedundant
    "L17: a withdrawal from a Plutus script always carries a withdraw redeemer (docs/cross-validator-facts.md, The yield's redeemer)"

-- Native transaction fixtures & states ----------------------------------------

data NtTx = NtTx
  { ntSourceKind :: Integer
  , ntTxId :: ByteString
  , ntTxComm :: ByteString
  , ntCompact :: ByteString
  , ntWs :: ByteString
  , ntLengths :: ByteString
  , ntFields :: [ByteString]
  }

mkNtTx :: Integer -> SF.BodySpec -> NtTx
mkNtTx srcKind spec =
  let tf = SF.mkTxFixture spec
      compact = if srcKind == 0 then tf.tfCompactNormal else tf.tfCompactForced
      domain =
        if srcKind == 0
          then "MidgardNativeTxProofSourceV1\x01\x83"
          else "MidgardForcedTxProofSourceV1\x01\x83"
      txComm = blake2b256 (domain <> defBytes compact <> defBytes tf.tfWitnessSetCbor <> defBytes tf.tfLengthsCbor)
   in NtTx
        { ntSourceKind = srcKind
        , ntTxId = tf.tfTxId
        , ntTxComm = txComm
        , ntCompact = compact
        , ntWs = tf.tfWitnessSetCbor
        , ntLengths = tf.tfLengthsCbor
        , ntFields = tf.tfFields
        }

ctxHash :: ByteString
ctxHash = hashValidationContext defaultCtxCbor

mkState :: NtTx -> Integer -> Integer -> ByteString -> StateSpec
mkState pt phase pc w =
  StateSpec
    { stTxId = pt.ntTxId
    , stTxComm = pt.ntTxComm
    , stCtxHash = ctxHash
    , stSourceKind = pt.ntSourceKind
    , stPriorRoot = priorRoot
    , stPhase = phase
    , stPc = pc
    , stWorkRoot = hashWorkWitness phase pc w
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

-- Merkle siblings, signer proofs & script-proof leaves ------------------------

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
      pairUp _ = error "pairUp: odd level"
   in go slice relIdx

signerLeafHash :: ByteString -> ByteString
signerLeafHash h = blake2b256 ("MidgardSignerLeafV1\x58\x1c" <> h)

signerFrontierPeaks :: [ByteString] -> [(Integer, ByteString)]
signerFrontierPeaks hs = buildPeaks (map signerLeafHash hs)

signerFrontierCommitment :: [ByteString] -> ByteString
signerFrontierCommitment hs = frontierCommitment (toInteger (length hs)) (signerFrontierPeaks hs)

signerSiblings :: [ByteString] -> Int -> [ByteString]
signerSiblings hs = merkleSiblings (map signerLeafHash hs)

noSignerProofD :: Data
noSignerProofD = Constr 0 []

membershipProofD :: [ByteString] -> Int -> Data
membershipProofD hs idx =
  Constr 1 [peaksD (signerFrontierPeaks hs), I (toInteger idx), List (B <$> signerSiblings hs idx)]

emptySignerProofD :: Data
emptySignerProofD = Constr 2 [List []]

belowFirstProofD :: [ByteString] -> Data
belowFirstProofD hs =
  Constr 3 [peaksD (signerFrontierPeaks hs), B (head hs), List (B <$> signerSiblings hs 0)]

aboveLastProofD :: [ByteString] -> Data
aboveLastProofD hs =
  let lastIdx = length hs - 1
   in Constr 4 [peaksD (signerFrontierPeaks hs), B (hs !! lastIdx), List (B <$> signerSiblings hs lastIdx)]

betweenProofD :: [ByteString] -> Int -> Data
betweenProofD hs lo =
  Constr
    5
    [ peaksD (signerFrontierPeaks hs)
    , I (toInteger lo)
    , B (hs !! lo)
    , List (B <$> signerSiblings hs lo)
    , B (hs !! (lo + 1))
    , List (B <$> signerSiblings hs (lo + 1))
    ]

purposeLeafHashModel :: Integer -> Integer -> ByteString -> ByteString -> ByteString
purposeLeafHashModel pKind pIdx scriptHash subject =
  blake2b256 ("MidgardScriptPurposeLeafV1" <> cborInt pKind <> cborInt pIdx <> defBytes scriptHash <> defBytes subject)

inlineSourceLeafHashModel :: Integer -> Integer -> ByteString -> Integer -> ByteString -> ByteString
inlineSourceLeafHashModel srcIdx langTag scriptHash totalLen itemComm =
  blake2b256 ("MidgardInlineScriptSourceLeafV1" <> cborInt srcIdx <> cborInt langTag <> defBytes scriptHash <> cborInt totalLen <> defBytes itemComm)

executionLeafHashModel :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
executionLeafHashModel langTag purpLeaf srcLeaf redLeaf =
  blake2b256 ("MidgardScriptExecutionLeafV1" <> cborInt langTag <> defBytes purpLeaf <> defBytes srcLeaf <> defBytes redLeaf)

encodeScriptIntegrityW :: NativeControlSpec -> ByteString
encodeScriptIntegrityW nc = "\x82" <> defBytes (encodeNativeControlModel nc) <> "\x00"

-- BoundedItem chunk proofs & native-script CBOR / frame hashing ---------------

chunkBytes :: Int
chunkBytes = 4_095

splitChunks :: ByteString -> [ByteString]
splitChunks b
  | BS.null b = [""]
  | otherwise = go b
  where
    go s
      | BS.null s = []
      | otherwise = BS.take chunkBytes s : go (BS.drop chunkBytes s)

chunkHashModel :: Integer -> Integer -> Integer -> ByteString -> ByteString
chunkHashModel field item idx chunk =
  blake2b256 ("MidgardBoundedItemChunkV1\x85\x01" <> cborInt field <> cborInt item <> cborInt idx <> defBytes chunk)

itemCommitmentModel :: Integer -> Integer -> ByteString -> (ByteString, [(Integer, ByteString)], [ByteString], [ByteString])
itemCommitmentModel field item bytes =
  let chunks = splitChunks bytes
      leaves = [chunkHashModel field item i c | (i, c) <- zip [0 ..] chunks]
      peaks = buildPeaks leaves
      root = frontierCommitment (toInteger (length leaves)) peaks
      comm = blake2b256 ("MidgardBoundedItemCommitmentV1\x85\x01" <> cborInt field <> cborInt item <> cborInt (toInteger (BS.length bytes)) <> defBytes root)
   in (comm, peaks, leaves, chunks)

chunkProofD :: Integer -> Integer -> ByteString -> Int -> Data
chunkProofD field item bytes idx =
  let (_, peaks, leaves, chunks) = itemCommitmentModel field item bytes
      sibs = merkleSiblings leaves idx
   in Constr
        0
        [ I 1
        , I field
        , I item
        , I (toInteger (BS.length bytes))
        , I (toInteger idx)
        , B (chunks !! idx)
        , peaksD peaks
        , List (B <$> sibs)
        ]

versionedScriptCbor :: Integer -> ByteString -> ByteString
versionedScriptCbor langTag payload = "\x82" <> cborInt langTag <> defBytes payload

hashFrameModel :: ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
hashFrameModel tailRoot kind count remCnt validCnt reqCnt =
  blake2b256
    ( "MidgardNativeScriptScanFrameV1\x86"
        <> defBytes tailRoot
        <> cborInt kind
        <> cborInt count
        <> cborInt remCnt
        <> cborInt validCnt
        <> cborInt reqCnt
    )

frameD :: ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> Data
frameD tailRoot kind count remCnt validCnt reqCnt =
  Constr 0 [B tailRoot, I kind, I count, I remCnt, I validCnt, I reqCnt]

mkBaseNativeCtrl :: NtTx -> [ByteString] -> NativeControlSpec
mkBaseNativeCtrl tx signers =
  NativeControlSpec
    { ncCompactCbor = tx.ntCompact
    , ncWitnessSetCbor = tx.ntWs
    , ncLengthsCbor = tx.ntLengths
    , ncContextCbor = defaultCtxCbor
    , ncResolvedInputCount = 1
    , ncSpendInputCount = 1
    , ncResolvedItemPeaks = buildPeaks [h32 0x11]
    , ncSignerCount = toInteger (length signers)
    , ncSignerFrontierCommitment = signerFrontierCommitment signers
    , ncSourceCount = 1
    , ncSourcePeaks = buildPeaks [h32 0x21]
    , ncRedeemerCount = 1
    , ncRedeemerPeaks = buildPeaks [h32 0x31]
    , ncPurposeCount = 1
    , ncPurposePeaks = buildPeaks [h32 0x41]
    , ncOutputCount = 1
    , ncOutputPeaks = buildPeaks [h32 0x51]
    , ncOutputDescriptorPeaks = buildPeaks [h32 0x52]
    , ncMintCount = 0
    , ncMintPeaks = []
    , ncExecutionCount = 1
    , ncExecutionPeaks = buildPeaks [h32 0x71]
    , ncExecutionCursor = 0
    , ncLanguageBitmap = 0
    , ncResolutionScheduleHash = h32 0x77
    }

mkBasePhaseACtrl :: NtTx -> [ByteString] -> PhaseANativeSpec
mkBasePhaseACtrl tx signers =
  PhaseANativeSpec
    { pnCompact = tx.ntCompact
    , pnWs = tx.ntWs
    , pnLengths = tx.ntLengths
    , pnCtx = defaultCtxCbor
    , pnResSched = h32 0x77
    , pnStage = 0
    , pnScriptCnt = 0
    , pnScriptSeen = 0
    , pnContainsNonNat = 0
    , pnItemLen = 0
    , pnItemComm = ""
    , pnCursor = 0
    , pnStackRoot = ""
    , pnStackDepth = 0
    , pnNodeCnt = 0
    , pnResult = -1
    , pnSignerCnt = toInteger (length signers)
    , pnSignerPeaks = signerFrontierPeaks signers
    , pnContCbor = ""
    , pnPurpKind = -1
    , pnPurpIdx = -1
    }

-- Auxiliary witnesses & routes ------------------------------------------------

noAuxD :: Data
noAuxD = Constr 0 []

fieldChunkAuxD :: Integer -> Integer -> Data -> Data
fieldChunkAuxD fi ii carriage = Constr 1 [I fi, I ii, carriage]

tokenAuxD :: Data -> Maybe Data -> Data -> Data
tokenAuxD cp mNextCp sigPrf = Constr 3 [cp, optionD mNextCp, sigPrf]

frameAuxD :: Data -> Data
frameAuxD f = Constr 4 [f]

nativeExecDescAuxD ::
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
  Maybe Data ->
  [(Integer, ByteString)] ->
  Data
nativeExecDescAuxD execIdx langTag pKind pIdx scriptH subj pSibs srcIdx origKind srcKey sLen sComm sSibs redLeaf eSibs mCp sigPeaks =
  Constr
    33
    [ I execIdx
    , I langTag
    , I pKind
    , I pIdx
    , B scriptH
    , B subj
    , List (B <$> pSibs)
    , I srcIdx
    , I origKind
    , B srcKey
    , I sLen
    , B sComm
    , List (B <$> sSibs)
    , B redLeaf
    , List (B <$> eSibs)
    , optionD mCp
    , peaksD sigPeaks
    ]

inlineCarriageD :: ByteString -> Data
inlineCarriageD bs = Constr 0 [B bs]

walkRouteD :: Data
walkRouteD = Constr 0 []

certRouteD :: Integer -> Data
certRouteD refIdx = Constr 1 [I refIdx]
