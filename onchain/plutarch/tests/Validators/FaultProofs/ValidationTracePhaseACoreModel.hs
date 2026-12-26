{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell fixtures, Merkle frontier & signer-proof builders, and
validation-trace transaction helpers for
@Validators.FaultProofs.ValidationTracePhaseACore@ (P096, P094, P091).
Does not import any module under test.
-}
module Validators.FaultProofs.ValidationTracePhaseACoreModel (
  -- * Identities & refs
  threadPolicy,
  certPolicy,
  proverVkh,
  awardH,
  ownH,
  res0H,
  res1H,
  res2H,
  res3H,
  threadTokenName,
  priorRoot,
  opHighOther,
  ownRef,
  otherRef,
  rawRef0,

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
  mkRawRefIn,
  spendCase,
  elseCases,
  siblingIn,
  d2Defect,
  shapeOnlyAction,

  -- * Native transaction fixtures (built on SubjectFixture.BodySpec)
  PhaseATx (..),
  mkPhaseATx,
  ctxHash,
  mkState,
  mkRejectPost,

  -- * Signer Merkle frontier & membership / non-membership proofs
  signerLeafHash,
  signerFrontierPeaks,
  signerFrontierCommitment,
  signerMembershipSiblings,
  noSignerProofD,
  membershipProofD,
  emptySignerProofD,
  belowFirstProofD,
  aboveLastProofD,
  betweenProofD,

  -- * Auxiliary witnesses
  noAuxD,
  fieldItemAuxD,
  reqSignerAuxD,
  fieldChunkAuxD,
  inlineCarriageD,
  rawCarriageD,
) where

import Data.Bits (shiftR, testBit)
import Data.ByteString (ByteString)
import Kernels.VmWitness1Model (
  StateSpec (..),
  blake2b256,
  buildPeaks,
  cborInt,
  defBytes,
  defaultCtxCbor,
  frontierCommitment,
  h28,
  h32,
  hashValidationContext,
  hashWorkWitness,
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

threadPolicy, certPolicy, proverVkh, awardH, ownH, res0H, res1H, res2H, res3H :: ByteString
threadPolicy = h28 0xc1
certPolicy = h28 0xc2
proverVkh = h28 0xa1
awardH = h28 0xb7
ownH = h28 0xbf
res0H = h28 0xb1
res1H = h28 0xb2
res2H = h28 0xb3
res3H = h28 0xb4

threadTokenName, priorRoot, opHighOther :: ByteString
threadTokenName = h32 0x77
priorRoot = h32 0xbb
opHighOther = h32 0x99

ownRef, otherRef, rawRef0 :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (h32 0x01))) 0
otherRef = TxOutRef (TxId (toBuiltin (h32 0x02))) 0
rawRef0 = TxOutRef (TxId (toBuiltin (h32 0x03))) 0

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

mkRawRefIn :: ByteString -> TxInInfo
mkRawRefIn preimage =
  TxInInfo rawRef0 (mkOut ownH 2_000_000 [] (Just (B preimage)))

spendCase :: [Data] -> String -> Expect -> Tx -> Case
spendCase ps label expect tx =
  Case
    { name = label
    , params = ps
    , scriptContext = spendingContext tx ownRef
    , expect
    }

elseCases :: [Data] -> [Case]
elseCases ps =
  let mCs = CurrencySymbol (toBuiltin threadPolicy)
      rCred = ScriptCredential (ScriptHash (toBuiltin ownH))
   in [ Case "else: minting rejected" ps (mintingContext emptyTx {redeemers = [(Minting mCs, I 0)]} mCs) Reject
      , Case "else: rewarding rejected" ps (rewardingContext emptyTx {redeemers = [(Rewarding rCred, I 0)]} rCred) Reject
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

-- Native transaction fixtures -------------------------------------------------

data PhaseATx = PhaseATx
  { ptSourceKind :: Integer
  , ptTxId :: ByteString
  , ptTxComm :: ByteString
  , ptCompact :: ByteString
  , ptWs :: ByteString
  , ptLengths :: ByteString
  , ptFields :: [ByteString]
  }

mkPhaseATx :: Integer -> SF.BodySpec -> PhaseATx
mkPhaseATx srcKind spec =
  let tf = SF.mkTxFixture spec
      compact = if srcKind == 0 then tf.tfCompactNormal else tf.tfCompactForced
      domain =
        if srcKind == 0
          then "MidgardNativeTxProofSourceV1\x01\x83"
          else "MidgardForcedTxProofSourceV1\x01\x83"
      txComm = blake2b256 (domain <> defBytes compact <> defBytes tf.tfWitnessSetCbor <> defBytes tf.tfLengthsCbor)
   in PhaseATx
        { ptSourceKind = srcKind
        , ptTxId = tf.tfTxId
        , ptTxComm = txComm
        , ptCompact = compact
        , ptWs = tf.tfWitnessSetCbor
        , ptLengths = tf.tfLengthsCbor
        , ptFields = tf.tfFields
        }

ctxHash :: ByteString
ctxHash = hashValidationContext defaultCtxCbor

mkState :: PhaseATx -> Integer -> Integer -> ByteString -> StateSpec
mkState pt phase pc w =
  StateSpec
    { stTxId = pt.ptTxId
    , stTxComm = pt.ptTxComm
    , stCtxHash = ctxHash
    , stSourceKind = pt.ptSourceKind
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

-- Signer Merkle frontier & proofs ---------------------------------------------

signerLeafHash :: ByteString -> ByteString
signerLeafHash h = blake2b256 ("MidgardSignerLeafV1\x58\x1c" <> h)

merkleBranchHash :: ByteString -> ByteString -> ByteString
merkleBranchHash l r = blake2b256 ("MidgardValidationMerkleBranchV1" <> l <> r)

signerFrontierPeaks :: [ByteString] -> [(Integer, ByteString)]
signerFrontierPeaks hashes = buildPeaks (map signerLeafHash hashes)

signerFrontierCommitment :: [ByteString] -> ByteString
signerFrontierCommitment hashes =
  frontierCommitment (toInteger (length hashes)) (signerFrontierPeaks hashes)

{- | Compute exact sibling hashes for @leafIdx@ in a frontier built from
@leaves@ (matching @validation_merkle_v1.verify_membership@).
-}
signerMembershipSiblings :: [ByteString] -> Int -> [ByteString]
signerMembershipSiblings hashes leafIdx =
  let leaves = map signerLeafHash hashes
      n = length leaves
      -- Find which peak covers leafIdx: peaks are disjoint power-of-2 ranges from high bit to low bit.
      findPeakRange offset bit
        | bit < 0 = error "signerMembershipSiblings: index out of range"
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
            nextLevel = pairUp level
         in sib : go nextLevel (idx `div` 2)
      pairUp (a : b : rest) = merkleBranchHash a b : pairUp rest
      pairUp [] = []
      pairUp _ = error "pairUp: odd level"
   in go slice relIdx

noSignerProofD :: Data
noSignerProofD = Constr 0 []

membershipProofD :: [ByteString] -> Int -> Data
membershipProofD hashes idx =
  Constr
    1
    [ peaksD (signerFrontierPeaks hashes)
    , I (toInteger idx)
    , List (B <$> signerMembershipSiblings hashes idx)
    ]

emptySignerProofD :: Data
emptySignerProofD = Constr 2 [List []]

belowFirstProofD :: [ByteString] -> Data
belowFirstProofD hashes =
  Constr
    3
    [ peaksD (signerFrontierPeaks hashes)
    , B (head hashes)
    , List (B <$> signerMembershipSiblings hashes 0)
    ]

aboveLastProofD :: [ByteString] -> Data
aboveLastProofD hashes =
  let lastIdx = length hashes - 1
   in Constr
        4
        [ peaksD (signerFrontierPeaks hashes)
        , B (hashes !! lastIdx)
        , List (B <$> signerMembershipSiblings hashes lastIdx)
        ]

betweenProofD :: [ByteString] -> Int -> Data
betweenProofD hashes lowerIdx =
  Constr
    5
    [ peaksD (signerFrontierPeaks hashes)
    , I (toInteger lowerIdx)
    , B (hashes !! lowerIdx)
    , List (B <$> signerMembershipSiblings hashes lowerIdx)
    , B (hashes !! (lowerIdx + 1))
    , List (B <$> signerMembershipSiblings hashes (lowerIdx + 1))
    ]

-- Auxiliary witnesses & carriages ---------------------------------------------

noAuxD :: Data
noAuxD = Constr 0 []

fieldItemAuxD :: Data -> Data
fieldItemAuxD carriage = Constr 28 [carriage]

reqSignerAuxD :: Data -> Data -> Data
reqSignerAuxD carriage proof = Constr 2 [carriage, proof]

fieldChunkAuxD :: Integer -> Integer -> Data -> Data
fieldChunkAuxD fi ii carriage = Constr 1 [I fi, I ii, carriage]

inlineCarriageD :: ByteString -> Data
inlineCarriageD bs = Constr 0 [B bs]

rawCarriageD :: Integer -> Data
rawCarriageD refIdx = Constr 1 [I refIdx]
