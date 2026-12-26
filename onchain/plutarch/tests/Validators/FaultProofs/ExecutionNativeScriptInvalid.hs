{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P074 (@execution_native_script_invalid@, all 7
validators / 14 handlers `.spend` + `.else`):

* @fraud_proofs/execution_native_script_invalid/family_entry.main@
* @fraud_proofs/execution_native_script_invalid/lookup.main@
* @fraud_proofs/execution_native_script_invalid/signers.main@
* @fraud_proofs/execution_native_script_invalid/evaluate.main@
* @fraud_proofs/execution_native_script_invalid/spend_key.main@
* @fraud_proofs/execution_native_script_invalid/spend_rank.main@
* @fraud_proofs/execution_native_script_invalid/terminal.main@
-}
module Validators.FaultProofs.ExecutionNativeScriptInvalid (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.LoProof1Model (boundedItemCommitmentM, chunkProofAt)
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  blake,
  encItem,
  fieldOf,
  inlineC,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3 (
  Credential (..),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxInInfo (..),
  dataToBuiltinData,
  fromBuiltin,
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..), emptyTx)
import Validators.FaultProofs.ScriptDecodingModel (
  FrameM (..),
  cborBytesM,
  cborUintM,
  frameDataExtraM,
  frameDataM,
  hashFrameM,
 )
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  none,
  prover,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture (
  BodySpec (..),
  TxFixture (..),
  acceptedSubject,
  baseBody,
  bodyOpening,
  emptyRoot,
  finalizeBaseTx,
  finalizeChecks,
  forcedSubject,
  fpPolicy,
  hash28,
  inputAt,
  mkTxFixture,
  nextOut,
  otherVkey,
  otherVkeyHash,
  outputAtAddr,
  ownScript,
  redeemerAt,
  scriptAddress,
  singleLeafRoot,
  spend,
  symbolBytes,
  threadCs,
  threadIn,
  validSig,
  validVkey,
  validVkeyHash,
  witnessOpening,
 )

-- Shared identities & expectations --------------------------------------------

cat4 :: [Word8]
cat4 = [0x00, 0x00, 0x00, 0x38]

purposeSelHash, spendKeyHash, spendRankHash, signersHash, evalHash, terminalHash, otherHash :: ByteString
purposeSelHash = hash28 0x71
spendKeyHash = hash28 0x72
spendRankHash = hash28 0x73
signersHash = hash28 0x74
evalHash = hash28 0x75
terminalHash = hash28 0x76
otherHash = hash28 0x77

d1Trailing :: Expect
d1Trailing =
  ShapeOnly
    "D1: unread trailing field on spend redeemer action changes no decision and reaches no output"

d1FrameExtra :: Expect
d1FrameExtra =
  ShapeOnly
    "D1: extra field on NativeScriptFrameV1 is unread; hash_frame_v1 commits only the six canonical fields"

d2Sibling :: Expect
d2Sibling =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

serialiseD :: Data -> ByteString
serialiseD = fromBuiltin . Builtins.serialiseData . dataToBuiltinData

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

peakData :: (Integer, ByteString) -> Data
peakData (h, digest) = Constr 0 [I h, B digest]

addTrailing :: Data -> Data
addTrailing = \case
  Constr 1 [Constr tag fs] -> Constr 1 [Constr tag (fs <> [I 999])]
  other -> other

mkSiblingTx :: ByteString -> Tx -> Tx
mkSiblingTx tName tx =
  let sib = (threadIn tName (stepDatum none)) {txInInfoOutRef = refAt 0x5e 9}
   in tx {inputs = tx.inputs <> [sib]}

stepTx :: ByteString -> [TxInInfo] -> Data -> ByteString -> Data -> Tx
stepTx tName refs inSt destHash outSt =
  emptyTx
    { inputs = [threadIn tName (stepDatum (some inSt))]
    , referenceInputs = refs
    , outputs = [nextOut destHash tName (stepDatum (some outSt))]
    , signatories = [prover]
    }

reIndex :: ByteString -> Integer -> [Data] -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
reIndex dest tag tailFs tweak tx =
  let (i, o) = tweak (inputAt tx, outputAtAddr (scriptAddress dest) tx)
   in Constr 1 [Constr tag (I i : I o : tailFs)]

-- Independent wire builders & models ------------------------------------------

reasonExecNativeFalse :: Integer -> Integer -> Data
reasonExecNativeFalse k i = Constr 38 [I k, I i]

reasonScriptIntegrity :: Data
reasonScriptIntegrity = Constr 39 []

reasonNativeScriptFalseWit :: Integer -> Data
reasonNativeScriptFalseWit idx = Constr 13 [I idx]

boundV1D :: Data -> ByteString -> Bool -> ByteString -> Data
boundV1D subj compact netMismatch preRoot =
  Constr 0 [subj, B compact, Constr 0 [boolD netMismatch], B preRoot]

sourceIndexD :: ByteString -> Integer -> Data
sourceIndexD r n = Constr 0 [B r, I n]

boundIndexD :: Data -> Data -> Data
boundIndexD b idx = Constr 0 [b, idx]

coordD :: Integer -> Integer -> Data
coordD k i = Constr 0 [I k, I i]

purposeV1D :: Data -> ByteString -> ByteString -> Data
purposeV1D c sh subj = Constr 0 [c, B sh, B subj]

selectionV1D :: Data -> Data -> Data -> Data -> Data
selectionV1D b idx c pOpt = Constr 0 [b, idx, c, pOpt]

sourceV1D :: Integer -> Integer -> ByteString -> Integer -> ByteString -> Integer -> ByteString -> Data
sourceV1D fIdx iIdx srcKey langTag sh totLen comm =
  Constr 0 [I fIdx, I iIdx, B srcKey, I langTag, B sh, I totLen, B comm]

finalNoExecD :: Data -> Data -> Data
finalNoExecD b c = Constr 0 [b, Constr 0 [c]]

finalEvalD :: Data -> Data -> Bool -> Data
finalEvalD b c sat = Constr 0 [b, Constr 1 [c, boolD sat]]

evalV1D ::
  Data ->
  Data ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  [(Integer, ByteString)] ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Maybe Bool ->
  Data
evalV1D b c comm vStart vEnd sCnt sPeaks totLen cur stRoot stDepth pendOpt =
  Constr
    0
    [ b
    , c
    , B comm
    , I vStart
    , I vEnd
    , I sCnt
    , List (peakData <$> sPeaks)
    , I totLen
    , I cur
    , B stRoot
    , I stDepth
    , case pendOpt of
        Nothing -> none
        Just p -> some (boolD p)
    ]

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD b fi phaseTag cpDigest = Constr 0 [b, I fi, Constr phaseTag [], B cpDigest]

spendRankV1D :: Data -> ByteString -> Integer -> Bool -> Data
spendRankV1D cur subj rank comp = Constr 0 [cur, B subj, I rank, boolD comp]

-- Native script & witness item models -----------------------------------------

wrapNativeItem :: ByteString -> ByteString
wrapNativeItem pay = "\x82\x00" <> cborBytesM pay

sigPayload :: ByteString -> ByteString
sigPayload kh = "\x82\x00\x58\x1c" <> kh

afterPayload :: Integer -> ByteString
afterPayload s = "\x82\x04" <> cborUintM s

beforePayload :: Integer -> ByteString
beforePayload s = "\x82\x05" <> cborUintM s

allPayload :: [ByteString] -> ByteString
allPayload xs = "\x82\x01" <> arrayHeader (length xs) <> mconcat xs

anyPayload :: [ByteString] -> ByteString
anyPayload xs = "\x82\x02" <> arrayHeader (length xs) <> mconcat xs

atLeastPayload :: Integer -> [ByteString] -> ByteString
atLeastPayload m xs = "\x83\x03" <> cborUintM m <> arrayHeader (length xs) <> mconcat xs

-- | Address-witness item `[vkey(32), sig(64)]`: 101 bytes (`82 58 20 <32> 58 40 <64>`).
addrWitnessItem :: ByteString -> ByteString -> ByteString
addrWitnessItem vk sig = "\x82\x58\x20" <> vk <> "\x58\x40" <> sig

-- | Independent MMR peak append matching `validation_merkle_v1.append_leaf`.
appendPeakM :: Integer -> [(Integer, ByteString)] -> ByteString -> [(Integer, ByteString)]
appendPeakM _cnt peaks leaf = go 0 leaf peaks
  where
    hashBr l r = blake ("MidgardValidationMerkleBranchV1" <> l <> r)
    go h node [] = [(h, node)]
    go h node ((ph, phash) : rest)
      | ph == h = go (h + 1) (hashBr phash node) rest
      | otherwise = (h, node) : (ph, phash) : rest

buildPeaksM :: [ByteString] -> [(Integer, ByteString)]
buildPeaksM = snd . foldl (\(c, ps) l -> (c + 1, appendPeakM c ps l)) (0, [])

-- | Input item `[tx_id(32), output_index(2)]` (38 bytes).
inputItemM :: ByteString -> Integer -> ByteString
inputItemM tid ix = "\x82\x58\x20" <> tid <> "\x19" <> be 2 ix

-- | Canonical `LedgerOutputCommitmentV1` descriptor for `address`.
outputDescriptorM :: Integer -> ByteString -> ByteString
outputDescriptorM outIdx addr =
  let rA = bytes 32 0x44
      summary = "\x83\x58\x20" <> rA <> "\x01\x01"
   in "\x90\x01"
        <> cborUintM outIdx
        <> cborUintM 50
        <> "\x58\x20"
        <> rA
        <> cborBytesM addr
        <> cborUintM 5_000_000
        <> "\x00\x58\x20"
        <> rA
        <> "\x05\x20\x40\x00\x40"
        <> summary
        <> summary
        <> summary

walkCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
walkCpAt tid fi items idx =
  let raw = fieldOf items
      hdrLen = toInteger (BS.length (arrayHeader (length items)))
      offs = scanl (\acc it -> acc + toInteger (BS.length (encItem it))) hdrLen items
   in walkCheckpoint tid fi (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

phasCred :: Credential
phasCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash))

phasPurpose :: ScriptPurpose
phasPurpose = Rewarding phasCred

-- =============================================================================
-- 1. family_entry.main
--    params: purpose_select_hash, spend_key_hash, terminal_hash, thread_policy, cert_policy

familyEntryTests :: Ledger -> TestTree
familyEntryTests ledger =
  testGroup
    "execution_native_script_invalid/family_entry.main"
    [ differentialPort ledger "fraud_proofs/execution_native_script_invalid/family_entry.main.spend" cases
    , differentialPort ledger "fraud_proofs/execution_native_script_invalid/family_entry.main.else" (purposeCases params)
    ]
  where
    psFor t = [B purposeSelHash, B spendKeyHash, B terminalHash, B (symbolBytes t), B fpPolicy]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x01

    obsItem0 = hash28 0x21
    inp0 = inputItemM (bytes 32 0x11) 0
    tf = mkTxFixture baseBody {bInputs = [inp0], bObservers = [obsItem0]}
    idx0 = sourceIndexD emptyRoot 0

    bAcc = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False (bytes 32 0xaa)
    bIdxAcc = boundIndexD bAcc idx0

    mkForB rsn =
      let b = boundV1D (forcedSubject tf.tfTxId (bytes 32 0x55) (Just rsn)) tf.tfCompactForced False (bytes 32 0xaa)
       in (b, boundIndexD b idx0)

    (bBadKind, bIdxBadKind) = mkForB (reasonExecNativeFalse 4 0)
    (bBadNeg, bIdxBadNeg) = mkForB (reasonExecNativeFalse 0 (-1))
    (bObsOob, bIdxObsOob) = mkForB (reasonExecNativeFalse 2 1)
    (bObsIn, bIdxObsIn) = mkForB (reasonExecNativeFalse 2 0)
    (bSpdOob, bIdxSpdOob) = mkForB (reasonExecNativeFalse 0 1)
    (bSpdIn, bIdxSpdIn) = mkForB (reasonExecNativeFalse 0 0)
    (bOtherRsn, bIdxOtherRsn) = mkForB reasonScriptIntegrity

    opObs = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 3))
    opSpd = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))

    txObs = stepTx tName [] bIdxAcc purposeSelHash bIdxAcc
    redObs = Constr 1 [Constr 0 [I 0, I 0]]

    txContraKind = stepTx tName [] bIdxBadKind terminalHash (finalNoExecD bBadKind (coordD 4 0))
    txContraNeg = stepTx tName [] bIdxBadNeg terminalHash (finalNoExecD bBadNeg (coordD 0 (-1)))
    txContraValid = stepTx tName [] bIdxSpdIn terminalHash (finalNoExecD bSpdIn (coordD 0 0))
    txContraOtherRsn = stepTx tName [] bIdxOtherRsn terminalHash (finalNoExecD bOtherRsn (coordD 0 0))
    redContra = Constr 1 [Constr 1 [I 0, I 0]]

    txObsAbs = stepTx tName [] bIdxObsOob terminalHash (finalNoExecD bObsOob (coordD 2 1))
    txObsPresent = stepTx tName [] bIdxObsIn terminalHash (finalNoExecD bObsIn (coordD 2 0))
    txObsWrongKind = stepTx tName [] bIdxSpdOob terminalHash (finalNoExecD bSpdOob (coordD 0 1))
    redObsAbs = Constr 1 [Constr 2 [I 0, I 0, opObs]]

    txSpdAbs = stepTx tName [] bIdxSpdOob terminalHash (finalNoExecD bSpdOob (coordD 0 1))
    txSpdPresent = stepTx tName [] bIdxSpdIn terminalHash (finalNoExecD bSpdIn (coordD 0 0))
    redSpdAbs = Constr 1 [Constr 3 [I 0, I 0, opSpd]]

    txSpdKey = stepTx tName [] bIdxSpdIn spendKeyHash bIdxSpdIn
    redSpdKey = Constr 1 [Constr 4 [I 0, I 0]]

    txBadDest = stepTx tName [] bIdxAcc otherHash bIdxAcc

    cases =
      [ spend params "Observe: forwards BoundIndexV1 -> purpose_select" Accept txObs redObs
      , spend params "Contradict: invalid purpose_kind 4 -> terminal" Accept txContraKind redContra
      , spend params "Contradict: negative purpose_index -> terminal" Accept txContraNeg redContra
      , spend params "Contradict: rejects valid coordinate (0, 0)" Reject txContraValid redContra
      , spend params "Contradict: rejects non-ExecutionNativeScriptFalse reason" Reject txContraOtherRsn redContra
      , spend params "ObserveAbsent: observer ordinal >= count -> terminal" Accept txObsAbs redObsAbs
      , spend params "ObserveAbsent: rejects in-bounds observer ordinal 0" Reject txObsPresent redObsAbs
      , spend params "ObserveAbsent: rejects spend coordinate kind" Reject txObsWrongKind redObsAbs
      , spend params "SpendAbsent: spend ordinal >= count -> terminal" Accept txSpdAbs redSpdAbs
      , spend params "SpendAbsent: rejects in-bounds spend ordinal 0" Reject txSpdPresent redSpdAbs
      , spend params "SpendKey: forwards BoundIndexV1 -> spend_key" Accept txSpdKey redSpdKey
      , spend params "Observe: rejects wrong destination hash" Reject txBadDest redObs
      , spend params "D1: trailing field on Observe" d1Trailing txObs (addTrailing redObs)
      , spend params "D1: trailing field on ObserveAbsent" d1Trailing txObsAbs (addTrailing redObsAbs)
      , spend params "D1: trailing field on SpendAbsent" d1Trailing txSpdAbs (addTrailing redSpdAbs)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txObs) redObs
      ]
        <> cancelCases psFor tName (some bIdxAcc)
        <> continueCases "Observe" params threadCs tName txObs (reIndex purposeSelHash 0 [])

-- =============================================================================
-- 2. lookup.main
--    params: signers_hash, terminal_hash, thread_policy

lookupTests :: Ledger -> TestTree
lookupTests ledger =
  testGroup
    "execution_native_script_invalid/lookup.main"
    [ differentialPort ledger "fraud_proofs/execution_native_script_invalid/lookup.main.spend" cases
    , differentialPort ledger "fraud_proofs/execution_native_script_invalid/lookup.main.else" (purposeCases params)
    ]
  where
    psFor t = [B signersHash, B terminalHash, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x02

    tf = mkTxFixture baseBody {bStart = 100, bEnd = 500}
    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False (bytes 32 0xaa)
    sh = hash28 0x31
    comm = bytes 32 0x91
    c0 = coordD 2 0
    p0 = purposeV1D c0 sh sh

    srcNative = sourceV1D 6 0 (bytes 32 0x10) 0 sh 36 comm
    srcPlutus = sourceV1D 6 0 (bytes 32 0x10) 3 sh 36 comm
    rootNat = singleLeafRoot sh (serialiseD srcNative)
    rootPlu = singleLeafRoot sh (serialiseD srcPlutus)

    selNone = selectionV1D b (sourceIndexD emptyRoot 0) c0 none
    selAbs = selectionV1D b (sourceIndexD emptyRoot 0) c0 (some p0)
    selNat = selectionV1D b (sourceIndexD rootNat 1) c0 (some p0)
    selPlu = selectionV1D b (sourceIndexD rootPlu 1) c0 (some p0)

    outEval = evalV1D b c0 comm 100 500 0 [] 0 0 "" 0 Nothing
    outNoEx = finalNoExecD b c0

    txResolve = stepTx tName [] selNone terminalHash outNoEx
    txResolveHasPurp = stepTx tName [] selNat terminalHash outNoEx
    redResolve = Constr 1 [Constr 0 [I 0, I 0]]

    txNat = stepTx tName [] selNat signersHash outEval
    redNat = Constr 1 [Constr 1 [I 0, I 0, some srcNative, List []]]
    txNatBadBounds = stepTx tName [] selNat signersHash (evalV1D b c0 comm 100 501 0 [] 0 0 "" 0 Nothing)

    txPlu = stepTx tName [] selPlu terminalHash outNoEx
    redPlu = Constr 1 [Constr 1 [I 0, I 0, some srcPlutus, List []]]

    txAbs = stepTx tName [] selAbs terminalHash outNoEx
    redAbs = Constr 1 [Constr 1 [I 0, I 0, none, List []]]

    redScan = Constr 1 [Constr 2 [I 0, I 0, some srcNative, List [], bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))]]

    cases =
      [ spend params "Resolve: absent purpose -> terminal NoExecution" Accept txResolve redResolve
      , spend params "Resolve: rejects Some purpose" Reject txResolveHasPurp redResolve
      , spend params "Lookup: native source (lang 0) -> signers with validity bounds" Accept txNat redNat
      , spend params "Lookup: PlutusV3 source (lang 3) -> terminal NoExecution" Accept txPlu redPlu
      , spend params "Lookup: absent source -> terminal NoExecution" Accept txAbs redAbs
      , spend params "Lookup: rejects tampered validity_interval_end" Reject txNatBadBounds redNat
      , spend params "Lookup: rejects wrong MPF proof (claiming absent on present root)" Reject txNat redAbs
      , spend params "LookupScan: always rejected" Reject txNat redScan
      , spend params "D1: trailing field on Resolve" d1Trailing txResolve (addTrailing redResolve)
      , spend params "D1: trailing field on Lookup" d1Trailing txNat (addTrailing redNat)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txNat) redNat
      ]
        <> cancelCases psFor tName (some selNat)
        <> continueCases "Lookup" params threadCs tName txNat (reIndex signersHash 1 [some srcNative, List []])

-- =============================================================================
-- 3. signers.main
--    params: evaluate_hash, thread_policy, certificate_policy

signersTests :: Ledger -> TestTree
signersTests ledger =
  testGroup
    "execution_native_script_invalid/signers.main"
    [ differentialPort ledger "fraud_proofs/execution_native_script_invalid/signers.main.spend" cases
    , differentialPort ledger "fraud_proofs/execution_native_script_invalid/signers.main.else" (purposeCases params)
    ]
  where
    psFor t = [B evalHash, B (symbolBytes t), B fpPolicy]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x03

    w1 = addrWitnessItem validVkey validSig
    w2 = addrWitnessItem otherVkey validSig
    tf2 = mkTxFixture baseBody {bAddrWits = [w1, w2]}
    tf0 = mkTxFixture baseBody {bAddrWits = []}

    b2 = boundV1D (acceptedSubject tf2.tfTxId) tf2.tfCompactNormal False (bytes 32 0xaa)
    b0 = boundV1D (acceptedSubject tf0.tfTxId) tf0.tfCompactNormal False (bytes 32 0xaa)
    c0 = coordD 2 0
    comm = bytes 32 0x92

    leaf1 = blake validVkeyHash
    leaf2 = blake otherVkeyHash
    peaks1 = buildPeaksM [leaf1]
    peaks2 = buildPeaksM [leaf1, leaf2]

    st2_0 = evalV1D b2 c0 comm 10 20 0 [] 0 0 "" 0 Nothing
    st2_1 = evalV1D b2 c0 comm 10 20 1 peaks1 0 0 "" 0 Nothing
    st2_2 = evalV1D b2 c0 comm 10 20 2 peaks2 0 0 "" 0 Nothing
    st0_0 = evalV1D b0 c0 comm 10 20 0 [] 0 0 "" 0 Nothing

    op2 = witnessOpening tf2.tfCompactNormal tf2.tfWitnessSetData (inlineC (tf2.tfFields !! 7))
    op0 = witnessOpening tf0.tfCompactNormal tf0.tfWitnessSetData (inlineC (tf0.tfFields !! 7))

    txPage1 = stepTx tName [] st2_0 ownScript st2_1
    redPage1 = Constr 1 [Constr 0 [I 0, I 0, op2, I 1]]

    txPage2 = stepTx tName [] st2_1 evalHash st2_2
    redPage2 = Constr 1 [Constr 0 [I 0, I 0, op2, I 2]]

    txAllOne = stepTx tName [] st2_0 evalHash st2_2
    redAllOne = Constr 1 [Constr 0 [I 0, I 0, op2, I 4]]

    txEmpty = stepTx tName [] st0_0 evalHash st0_0
    redEmpty = Constr 1 [Constr 0 [I 0, I 0, op0, I 1]]

    txBadZeroBudget = stepTx tName [] st2_0 ownScript st2_0
    redZeroBudget = Constr 1 [Constr 0 [I 0, I 0, op2, I 0]]

    txBadDestEarly = stepTx tName [] st2_0 evalHash st2_1
    txBadPeaks = stepTx tName [] st2_0 evalHash (evalV1D b2 c0 comm 10 20 2 peaks1 0 0 "" 0 Nothing)

    cases =
      [ spend params "partial page (budget 1 of 2) stays on signers" Accept txPage1 redPage1
      , spend params "final page (2 of 2) advances to evaluate" Accept txPage2 redPage2
      , spend params "single page (budget 4 >= 2) advances to evaluate" Accept txAllOne redAllOne
      , spend params "empty address_witnesses (0 signers) completes to evaluate" Accept txEmpty redEmpty
      , spend params "rejects budget <= 0" Reject txBadZeroBudget redZeroBudget
      , spend params "rejects forwarding to evaluate before complete" Reject txBadDestEarly redPage1
      , spend params "rejects tampered signer frontier peaks" Reject txBadPeaks redAllOne
      , spend params "D1: trailing field on PageV1" d1Trailing txAllOne (addTrailing redAllOne)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txAllOne) redAllOne
      ]
        <> cancelCases psFor tName (some st2_0)
        <> continueCases "PageV1" params threadCs tName txAllOne (reIndex evalHash 0 [op2, I 4])

-- =============================================================================
-- 4. evaluate.main
--    params: terminal_hash, thread_policy

evaluateTests :: Ledger -> TestTree
evaluateTests ledger =
  testGroup
    "execution_native_script_invalid/evaluate.main"
    [ differentialPort ledger "fraud_proofs/execution_native_script_invalid/evaluate.main.spend" cases
    , differentialPort ledger "fraud_proofs/execution_native_script_invalid/evaluate.main.else" (purposeCases params)
    ]
  where
    psFor t = [B terminalHash, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x04

    tf = mkTxFixture baseBody {bStart = 100, bEnd = 200}
    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False (bytes 32 0xaa)
    c0 = coordD 2 0

    -- Sorted signers: loKey < midKey < hiKey
    loKey = bytes 28 0x10
    midKey = bytes 28 0x50
    hiKey = bytes 28 0x90
    loLeaf = blake loKey
    hiLeaf = blake hiKey
    peaks2 = buildPeaksM [loLeaf, hiLeaf]

    mkItemCase pay =
      let item = wrapNativeItem pay
          (comm, _, _) = boundedItemCommitmentM 6 0 item
          cp0 = chunkProofAt 6 0 item 0
       in (item, comm, cp0, toInteger (BS.length item))

    -- 1. Single-page `all([sig(loKey), after(50), before(250)])` -> True
    paySat = allPayload [sigPayload loKey, afterPayload 50, beforePayload 250]
    (_, commSat, cpSat, _) = mkItemCase paySat
    stSat0 = evalV1D b c0 commSat 100 200 2 peaks2 0 0 "" 0 Nothing
    qLoPresent = Constr 0 [I 0, List [B hiLeaf]]
    txSat = stepTx tName [] stSat0 terminalHash (finalEvalD b c0 True)
    redSat = Constr 1 [Constr 0 [I 0, I 0, List [cpSat], List [], List [qLoPresent], I 10]]

    -- 2. Single-page `sig(midKey)` absent between loKey(0) and hiKey(1) -> False
    payAbs = sigPayload midKey
    (_, commAbs, cpAbs, _) = mkItemCase payAbs
    stAbs0 = evalV1D b c0 commAbs 100 200 2 peaks2 0 0 "" 0 Nothing
    qMidAbsent = Constr 1 [I 1, some (Constr 0 [B loKey, List [B hiLeaf]]), some (Constr 0 [B hiKey, List [B loLeaf]])]
    txAbs = stepTx tName [] stAbs0 terminalHash (finalEvalD b c0 False)
    redAbs = Constr 1 [Constr 0 [I 0, I 0, List [cpAbs], List [], List [qMidAbsent], I 4]]

    -- 3. Multi-page `at_least(2, [after(150), before(150)])` across 2 pages (tests frame carry & D1 frame extra)
    -- `after(150)` is False (100 < 150), `before(150)` is False (200 > 150) -> False
    payMulti = atLeastPayload 2 [afterPayload 150, beforePayload 150]
    (itemMulti, commMulti, cpMulti, lenMulti) = mkItemCase payMulti
    -- Payload offset = 4 (`82 00 4b` = 3 bytes; wait: length of payMulti is 11 < 24 so `82 00 4b` -> payload starts at 3!)
    payOffMulti = toInteger (BS.length itemMulti - BS.length payMulti)
    -- Page 1 (budget 2): reads `at_least(2, 2 children)` pushing frame onto local, then reads `after(150)` -> pending = Some False
    -- Open frame left on stack: FrameM "" 3 2 2 0 2
    frOpen = FrameM "" 3 2 2 0 2
    frRoot = hashFrameM frOpen
    curAfterFirstChild = payOffMulti + 4 + toInteger (BS.length (afterPayload 150))
    stM0 = evalV1D b c0 commMulti 100 200 0 [] 0 0 "" 0 Nothing
    stM1 = evalV1D b c0 commMulti 100 200 0 [] lenMulti curAfterFirstChild frRoot 1 (Just False)
    txM1 = stepTx tName [] stM0 ownScript stM1
    redM1 = Constr 1 [Constr 0 [I 0, I 0, List [cpMulti], List [], List [], I 2]]
    -- Page 2 (budget 5): pops carried frame `frOpen` from `frames`!
    txM2 = stepTx tName [] stM1 terminalHash (finalEvalD b c0 False)
    redM2 = Constr 1 [Constr 0 [I 0, I 0, List [cpMulti], List [frameDataM frOpen], List [], I 5]]
    redM2ExtraFrame = Constr 1 [Constr 0 [I 0, I 0, List [cpMulti], List [frameDataExtraM frOpen], List [], I 5]]
    redM2ForgedFrame = Constr 1 [Constr 0 [I 0, I 0, List [cpMulti], List [frameDataM frOpen {fmRequired = 1}], List [], I 5]]

    -- 4. Empty `any([])` -> False (empty container shortcut)
    payEmptyAny = anyPayload []
    (_, commEA, cpEA, _) = mkItemCase payEmptyAny
    stEA0 = evalV1D b c0 commEA 100 200 0 [] 0 0 "" 0 Nothing
    txEA = stepTx tName [] stEA0 terminalHash (finalEvalD b c0 False)
    redEA = Constr 1 [Constr 0 [I 0, I 0, List [cpEA], List [], List [], I 4]]

    -- Rejections: budget = 0, wrong signer query, tampered chunk proof
    redZeroB = Constr 1 [Constr 0 [I 0, I 0, List [cpEA], List [], List [], I 0]]
    qWrongAbs = Constr 1 [I 0, none, some (Constr 0 [B loKey, List [B hiLeaf]])] -- loKey < midKey, NOT midKey < loKey!
    redWrongAbs = Constr 1 [Constr 0 [I 0, I 0, List [cpAbs], List [], List [qWrongAbs], I 4]]

    cases =
      [ spend params "single-page all([sig, after, before]) -> Finished True" Accept txSat redSat
      , spend params "single-page absent sig with neighbours -> Finished False" Accept txAbs redAbs
      , spend params "multi-page page 1 pushes frame to stack_root -> Paged" Accept txM1 redM1
      , spend params "multi-page page 2 pops carried frame -> Finished False" Accept txM2 redM2
      , spend params "empty any([]) -> Finished False" Accept txEA redEA
      , spend params "rejects budget <= 0" Reject txEA redZeroB
      , spend params "rejects forged carried frame hash" Reject txM2 redM2ForgedFrame
      , spend params "rejects SignerAbsent with wrong neighbour order" Reject txAbs redWrongAbs
      , spend params "D1: extra field on NativeScriptFrameV1" d1FrameExtra txM2 redM2ExtraFrame
      , spend params "D1: trailing field on PageV1" d1Trailing txSat (addTrailing redSat)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txSat) redSat
      ]
        <> cancelCases psFor tName (some stSat0)
        <> continueCases "PageV1" params threadCs tName txSat (reIndex terminalHash 0 [List [cpSat], List [], List [qLoPresent], I 10])

-- =============================================================================
-- 5. spend_key.main
--    params: spend_rank_hash, thread_policy, certificate_policy (Env-parameterized)

spendKeyTests :: Ledger -> TestTree
spendKeyTests ledger =
  testGroup
    "execution_native_script_invalid/spend_key.main"
    [ differentialPort ledger "fraud_proofs/execution_native_script_invalid/spend_key.main.spend" cases
    , differentialPort ledger "fraud_proofs/execution_native_script_invalid/spend_key.main.else" (purposeCases params)
    ]
  where
    psFor t = [B spendRankHash, B (symbolBytes t), B fpPolicy]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x05

    inp0 = inputItemM (bytes 32 0x11) 0
    inp1 = inputItemM (bytes 32 0x22) 1
    inps = [inp0, inp1]
    tf = mkTxFixture baseBody {bInputs = inps}

    descKey = outputDescriptorM 1 ("\x60" <> hash28 0x44) -- enterprise pubkey (nibble 6 -> key-locked)
    descScr = outputDescriptorM 1 ("\x78" <> hash28 0x44) -- enterprise script (nibble 7 -> script-locked)
    rootKey = singleLeafRoot inp1 descKey
    rootScr = singleLeafRoot inp1 descScr

    bKey = boundV1D (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonExecNativeFalse 0 1))) tf.tfCompactForced False rootKey
    bScr = boundV1D (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonExecNativeFalse 0 1))) tf.tfCompactForced False rootScr
    bIdxKey = boundIndexD bKey (sourceIndexD emptyRoot 0)
    bIdxScr = boundIndexD bScr (sourceIndexD emptyRoot 0)

    opInl = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))
    memDir = Constr 0 [List []]

    -- Budget 1: walks inp0 (< inp1) -> rank = 1, complete = False
    cp1 = walkCpAt tf.tfTxId 0 inps 1
    outRank1 = spendRankV1D (cursorD bKey 0 1 (walkDigest cp1)) inp1 1 False
    -- Budget 2: walks inp0, inp1 -> rank = 1, complete = True
    cp2 = walkCpAt tf.tfTxId 0 inps 2
    outRankDone = spendRankV1D (cursorD bKey 0 1 (walkDigest cp2)) inp1 1 True

    withPhas r inp desc tx =
      tx
        { withdrawals = [(phasCred, 0)]
        , redeemers = [(phasPurpose, List [B r, B inp, B desc, List []])]
        }

    txB1 = withPhas rootKey inp1 descKey (stepTx tName [] bIdxKey spendRankHash outRank1)
    redB1 = Constr 1 [Constr 0 [I 0, I 0, I 1, opInl, B descKey, memDir, I 1]]

    txB2 = withPhas rootKey inp1 descKey (stepTx tName [] bIdxKey spendRankHash outRankDone)
    redB2 = Constr 1 [Constr 0 [I 0, I 0, I 1, opInl, B descKey, memDir, I 2]]

    txScrRej = withPhas rootScr inp1 descScr (stepTx tName [] bIdxScr spendRankHash (spendRankV1D (cursorD bScr 0 1 (walkDigest cp2)) inp1 1 True))
    redScrRej = Constr 1 [Constr 0 [I 0, I 0, I 1, opInl, B descScr, memDir, I 2]]

    redBudget0 = Constr 1 [Constr 0 [I 0, I 0, I 1, opInl, B descKey, memDir, I 0]]
    redBudget17 = Constr 1 [Constr 0 [I 0, I 0, I 1, opInl, B descKey, memDir, I 17]]
    txNoPhas = stepTx tName [] bIdxKey spendRankHash outRankDone

    cases =
      [ spend params "opens key-locked spend, budget 1 (incomplete) -> spend_rank" Accept txB1 redB1
      , spend params "opens key-locked spend, budget 2 (complete) -> spend_rank" Accept txB2 redB2
      , spend params "rejects script-locked spend input" Reject txScrRej redScrRej
      , spend params "rejects budget <= 0" Reject txB2 redBudget0
      , spend params "rejects budget > scan_batch (17)" Reject txB2 redBudget17
      , spend params "rejects missing phas withdrawal" Reject txNoPhas redB2
      , spend params "D1: trailing field on OpenActionV1" d1Trailing txB2 (addTrailing redB2)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txB2) redB2
      ]
        <> cancelCases psFor tName (some bIdxKey)
        <> continueCases "OpenActionV1" params threadCs tName txB2 (reIndex spendRankHash 0 [I 1, opInl, B descKey, memDir, I 2])

-- =============================================================================
-- 6. spend_rank.main
--    params: terminal_hash, thread_policy, certificate_policy

spendRankTests :: Ledger -> TestTree
spendRankTests ledger =
  testGroup
    "execution_native_script_invalid/spend_rank.main"
    [ differentialPort ledger "fraud_proofs/execution_native_script_invalid/spend_rank.main.spend" cases
    , differentialPort ledger "fraud_proofs/execution_native_script_invalid/spend_rank.main.else" (purposeCases params)
    ]
  where
    psFor t = [B terminalHash, B (symbolBytes t), B fpPolicy]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x06

    inp0 = inputItemM (bytes 32 0x11) 0
    inp1 = inputItemM (bytes 32 0x22) 1
    inps = [inp0, inp1]
    tf = mkTxFixture baseBody {bInputs = inps}

    bSpd1 = boundV1D (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonExecNativeFalse 0 1))) tf.tfCompactForced False (bytes 32 0xaa)
    bSpd0 = boundV1D (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonExecNativeFalse 0 0))) tf.tfCompactForced False (bytes 32 0xaa)
    bObs1 = boundV1D (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonExecNativeFalse 2 1))) tf.tfCompactForced False (bytes 32 0xaa)

    opInl = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))
    cp1 = walkCpAt tf.tfTxId 0 inps 1
    cp2 = walkCpAt tf.tfTxId 0 inps 2

    stMid = spendRankV1D (cursorD bSpd1 0 1 (walkDigest cp1)) inp1 1 False
    stDone = spendRankV1D (cursorD bSpd1 0 1 (walkDigest cp2)) inp1 1 True
    stDoneWrongIdx = spendRankV1D (cursorD bSpd0 0 1 (walkDigest cp2)) inp1 1 True
    stDoneWrongKind = spendRankV1D (cursorD bObs1 0 1 (walkDigest cp2)) inp1 1 True

    txScan = stepTx tName [] stMid ownScript stDone
    redScan = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opInl, B cp1, I 2]]]
    txScanAlreadyDone = stepTx tName [] stDone ownScript stDone
    redScanZeroB = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opInl, B cp1, I 0]]]

    txFin = stepTx tName [] stDone terminalHash (finalNoExecD bSpd1 (coordD 0 1))
    redFin = Constr 1 [Constr 1 [I 0, I 0]]
    txFinIncomplete = stepTx tName [] stMid terminalHash (finalNoExecD bSpd1 (coordD 0 1))
    txFinRankMismatch = stepTx tName [] stDoneWrongIdx terminalHash (finalNoExecD bSpd0 (coordD 0 0))
    txFinKindMismatch = stepTx tName [] stDoneWrongKind terminalHash (finalNoExecD bObs1 (coordD 2 1))

    cases =
      [ spend params "Scan: advances walk to completion -> spend_rank" Accept txScan redScan
      , spend params "Scan: rejects when already complete" Reject txScanAlreadyDone redScan
      , spend params "Scan: rejects budget <= 0" Reject txScan redScanZeroB
      , spend params "Finish: complete rank == recorded spend ordinal -> terminal" Accept txFin redFin
      , spend params "Finish: rejects incomplete walk" Reject txFinIncomplete redFin
      , spend params "Finish: rejects rank /= recorded index" Reject txFinRankMismatch redFin
      , spend params "Finish: rejects non-spend coordinate kind" Reject txFinKindMismatch redFin
      , spend params "D1: trailing field on Finish" d1Trailing txFin (addTrailing redFin)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txFin) redFin
      ]
        <> cancelCases psFor tName (some stDone)
        <> continueCases "Finish" params threadCs tName txFin (reIndex terminalHash 1 [])

-- =============================================================================
-- 7. terminal.main
--    params: fraud_policy, fraud_address, thread_policy

terminalTests :: Ledger -> TestTree
terminalTests ledger =
  testGroup
    "execution_native_script_invalid/terminal.main"
    [ differentialPort ledger "fraud_proofs/execution_native_script_invalid/terminal.main.spend" cases
    , differentialPort ledger "fraud_proofs/execution_native_script_invalid/terminal.main.else" (purposeCases params)
    ]
  where
    r = roles
    psFor t = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes t)]
    params = psFor r.threadPolicy
    tName = BS.pack cat4 <> bytes 28 0x07

    tf = mkTxFixture baseBody
    mkB subj = boundV1D subj tf.tfCompactNormal False (bytes 32 0xaa)

    bAcc = mkB (acceptedSubject tf.tfTxId)
    bForSame = mkB (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonExecNativeFalse 2 0)))
    bForLaterCoord = mkB (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonExecNativeFalse 2 1)))
    bForEarlierCoord = mkB (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonExecNativeFalse 0 0)))
    bForEarlierPhase = mkB (forcedSubject tf.tfTxId (bytes 32 0x55) (Just (reasonNativeScriptFalseWit 0)))
    bForLaterPhase = mkB (forcedSubject tf.tfTxId (bytes 32 0x55) (Just reasonScriptIntegrity))

    c20 = coordD 2 0

    stAccFalse = finalEvalD bAcc c20 False
    stAccTrue = finalEvalD bAcc c20 True
    stAccNoEx = finalNoExecD bAcc c20
    stForSameTrue = finalEvalD bForSame c20 True
    stForSameNoEx = finalNoExecD bForSame c20
    stForSameFalse = finalEvalD bForSame c20 False
    stEarlierCoordFalse = finalEvalD bForEarlierCoord c20 False
    stLaterCoordFalse = finalEvalD bForLaterCoord c20 False
    stEarlierPhaseFalse = finalEvalD bForEarlierPhase c20 False
    stLaterPhaseFalse = finalEvalD bForLaterPhase c20 False

    finTx st = finalizeBaseTx tName (some st) []
    finRed tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr r.proofAddress tx), I (redeemerAt tx (Minting r.proofPolicy))]]

    cases =
      [ spend params "accepted leaf + Evaluated False -> convicts" Accept (finTx stAccFalse) (finRed (finTx stAccFalse))
      , spend params "accepted leaf + Evaluated True -> rejects" Reject (finTx stAccTrue) (finRed (finTx stAccTrue))
      , spend params "accepted leaf + NoExecution -> rejects" Reject (finTx stAccNoEx) (finRed (finTx stAccNoEx))
      , spend params "same coordinate rejected + Evaluated True -> convicts" Accept (finTx stForSameTrue) (finRed (finTx stForSameTrue))
      , spend params "same coordinate rejected + NoExecution -> convicts" Accept (finTx stForSameNoEx) (finRed (finTx stForSameNoEx))
      , spend params "same coordinate rejected + Evaluated False -> rejects (honest)" Reject (finTx stForSameFalse) (finRed (finTx stForSameFalse))
      , spend params "later coordinate rejected + earlier Evaluated False -> convicts" Accept (finTx stLaterCoordFalse) (finRed (finTx stLaterCoordFalse))
      , spend params "earlier coordinate rejected + later Evaluated False -> rejects" Reject (finTx stEarlierCoordFalse) (finRed (finTx stEarlierCoordFalse))
      , spend params "later phase rejected (ScriptIntegrity) + Evaluated False -> convicts" Accept (finTx stLaterPhaseFalse) (finRed (finTx stLaterPhaseFalse))
      , spend params "earlier phase rejected (WitnessNativeScriptFalse) + Evaluated False -> rejects" Reject (finTx stEarlierPhaseFalse) (finRed (finTx stEarlierPhaseFalse))
      , spend params "D1: trailing field on Args" d1Trailing (finTx stAccFalse) (addTrailing (finRed (finTx stAccFalse)))
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName (finTx stAccFalse)) (finRed (finTx stAccFalse))
      ]
        <> cancelCases psFor tName (some stAccFalse)
        <> finalizeChecks params tName (some stAccFalse) [] (\i o m -> Constr 1 [Constr 0 [I i, I o, I m]])

-- =============================================================================
-- Top-level suite

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "execution_native_script_invalid (P074: 7 validators / 14 handlers)"
    [ familyEntryTests ledger
    , lookupTests ledger
    , signersTests ledger
    , evaluateTests ledger
    , spendKeyTests ledger
    , spendRankTests ledger
    , terminalTests ledger
    ]
