{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Wave-1.5 single-party adversarial worst-case ExUnits & L1 tx-size matrix
for Slice-2 fault-proof families (15–27):

15. @native_script_invalid@
16. @native_script_decoding@
17. @missing_signature@
18. @invalid_signature@
19. @signer_witness_scan@
20. @spend_input_signer_missing@
21. @protected_output_signer_missing@
22. @input_set_uniqueness@
23. @double_spend@
24. @input_no_idx@
25. @reference_input_no_idx@
26. @no_input@
27. @no_reference_input@
-}
module AdversarialMatrix.Slice2 (tests) where

import AdversarialMatrix.Common (
  ScriptRun (..),
  blake256,
  mkBranch64Neighbors,
  mkBranch64Root,
  mkBranch64StepChunks,
  runMatrixCase,
  serialise,
 )
import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex, sortOn)
import Data.Text (Text)
import Data.Word (Word8)
import Kernels.LoProof1Model (boundedItemCommitmentM, hashChunkM)
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  certifiedC,
  split,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.InputExistence (inputNotFoundReasonTag)
import Midgard.FaultProof.InputSetUniqueness (checkpointDomain, duplicateInputReasonTag)
import Midgard.FaultProof.MissingSignature (requiredSignerUnsignedReasonTag)
import Midgard.FaultProof.NativeScriptDecoding.Engine (
  classPending,
  languageUnbound,
  machineControlDomain,
  outpointSourceSpend,
  refusalClassDepthLimit,
  refusalClassMalformed,
  refusalClassNodeLimit,
 )
import Midgard.FaultProof.NativeScriptInvalid (witnessNativeScriptFalseTag)
import Midgard.Lib.NativeScript.Scan (stageToken)
import Midgard.Lib.TransitionTrace (eventToStepRootDomain, transitionTraceRootDomain)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Tx (
  Tx (..),
  adaValue,
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
  value,
 )
import Validators.FaultProofs.ScriptDecodingModel (
  FrameM (..),
  StructCtrlM (..),
  cborBytesM,
  cborUintM,
  encodeStructCtrlM,
  frameDataM,
  hashFrameM,
 )
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  inline,
  none,
  ownRef,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture hiding (serialise)

-- Shared L1 co-execution & MPF/Tier-3 builders --------------------------------

catalogueHash :: ByteString
catalogueHash = hash28 0x79

forcedStepHash :: ByteString
forcedStepHash = hash28 0x56

chunkCred :: Credential
chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

chunkPurpose :: ScriptPurpose
chunkPurpose = Rewarding chunkCred

nibbleAt :: ByteString -> Int -> Int
nibbleAt bs idx =
  let b = fromIntegral (BS.index bs (idx `div` 2))
   in if even idx then b `div` 16 else b `mod` 16

-- | Depth-64 all-Branch MPF NonMembership root (empty leaf = 32 zero bytes).
mkBranch64AbsentRoot :: ByteString -> [ByteString] -> ByteString
mkBranch64AbsentRoot keyBytes neighs =
  let path = blake256 keyBytes
      nullH = BS.replicate 32 0
      stepAt cur (idx, n128) =
        let nib = nibbleAt path idx
            s8 = BS.take 32 n128
            s4 = BS.take 32 (BS.drop 32 n128)
            s2 = BS.take 32 (BS.drop 64 n128)
            s1 = BS.take 32 (BS.drop 96 n128)
            side b n s = if b then blake256 (s <> n) else blake256 (n <> s)
            pair = side (testBit nib 0) cur s1
            four = side (testBit nib 1) pair s2
            eight = side (testBit nib 2) four s4
         in blake256 (side (testBit nib 3) eight s8)
   in foldl stepAt nullH (reverse (zip [0 .. 63] neighs))

-- | Four 16-step @MpfProofChunk@ reference inputs + sorted index getter.
mpfChunkRefIns :: Word8 -> [ByteString] -> ([TxInInfo], Tx -> [Data])
mpfChunkRefIns tag neighs =
  let datums = mkBranch64StepChunks neighs
      refs = [refAt tag (toInteger i) | i <- [0 .. length datums - 1]]
      ins =
        [ TxInInfo r (TxOut (scriptAddress (hash28 0x67)) (adaValue 2_000_000) (inline d) Nothing)
        | (r, d) <- zip refs datums
        ]
   in (ins, \tx -> I . refAtIdx tx <$> refs)

-- | Depth-64 all-Branch inline forced-leaf membership.
forcedMembership64 :: Int -> Data -> Data -> (ByteString, Data)
forcedMembership64 seed keyD leafD =
  let neighs = mkBranch64Neighbors seed
      root = mkBranch64Root (serialise keyD) (serialise leafD) neighs
      steps = [Constr 0 [I 0, B n] | n <- neighs]
   in (root, Constr 0 [B root, keyD, leafD, List steps])

-- | Tier-3 @FieldPreimageCertificate@ + chunk ref-inputs + sorted @Certified@ carriage getter.
tier3FieldRefs :: Word8 -> Word8 -> ByteString -> ByteString -> Integer -> ByteString -> ([TxInInfo], Tx -> Data)
tier3FieldRefs certTag chunkTag pol txId fieldIdx preimage =
  let parts = split preimage
      cRef = refAt certTag fieldIdx
      chRefs = [refAt chunkTag (toInteger i) | i <- [0 .. length parts - 1]]
      certDat =
        Constr
          0
          [ B (hash28 0x66)
          , B txId
          , I fieldIdx
          , B (blake256 preimage)
          , I (toInteger (BS.length preimage))
          , List (B . blake256 <$> parts)
          ]
      certIn =
        TxInInfo
          cRef
          ( TxOut
              (scriptAddress pol)
              (value 2_000_000 [(cs pol, tn "MIDGARD_FIELD_PREIMAGE_CERT", 1)])
              (inline certDat)
              Nothing
          )
      chIns =
        [ TxInInfo r (TxOut (scriptAddress (hash28 0x66)) (adaValue 2_000_000) (inline (B c)) Nothing)
        | (r, c) <- zip chRefs parts
        ]
   in (certIn : chIns, \tx -> certifiedC (refAtIdx tx cRef) (refAtIdx tx <$> chRefs))

-- | Single-script continuing spend run.
mkSpendRun :: Text -> [Data] -> Tx -> (Tx -> Data) -> (Tx, [ScriptRun])
mkSpendRun spTitle spParams baseTx mkRed =
  let spRed = mkRed baseTx
      fullTx = baseTx {redeemers = (Spending ownRef, spRed) : baseTx.redeemers}
   in (fullTx, [ScriptRun spTitle spParams (spendingContext fullTx ownRef)])

-- | Continuing spend co-executing with @mpf_chunked_verify.verify.withdraw@.
mkChunkedStepRuns :: Text -> [Data] -> Tx -> Data -> (Tx -> Data) -> (Tx, [ScriptRun])
mkChunkedStepRuns spTitle spParams baseTx claim mkRed =
  let txW =
        baseTx
          { withdrawals = [(chunkCred, 0)]
          , redeemers = [(chunkPurpose, claim)]
          }
      spRed = mkRed txW
      fullTx = txW {redeemers = (Spending ownRef, spRed) : txW.redeemers}
   in ( fullTx
      , [ ScriptRun spTitle spParams (spendingContext fullTx ownRef)
        , ScriptRun "mpf_chunked_verify.verify.withdraw" [] (rewardingContext fullTx chunkCred)
        ]
      )

-- | Finalizing spend co-executing with @fraud_proof.mint.mint@,
-- @computation_thread.mint.mint@, and optional @mpf_chunked_verify.verify.withdraw@.
mkFinalRuns :: Text -> [Data] -> ByteString -> Data -> [TxInInfo] -> Maybe Data -> (Tx -> Data) -> (Tx, [ScriptRun])
mkFinalRuns spTitle spParams name inState refs mChunkClaim mkRed =
  let base = finalizeBaseTx name (some inState) refs
      txW = case mChunkClaim of
        Nothing -> base
        Just claim ->
          base
            { withdrawals = [(chunkCred, 0)]
            , redeemers = (chunkPurpose, claim) : base.redeemers
            }
      spRed = mkRed txW
      fullTx = txW {redeemers = (Spending ownRef, spRed) : txW.redeemers}
      runs =
        [ ScriptRun spTitle spParams (spendingContext fullTx ownRef)
        , ScriptRun "fraud_proof.mint.mint" [B (symbolBytes roles.threadPolicy)] (mintingContext fullTx roles.proofPolicy)
        , ScriptRun "computation_thread.mint.mint" [B catalogueHash, B hubHash] (mintingContext fullTx roles.threadPolicy)
        ]
          <> [ ScriptRun "mpf_chunked_verify.verify.withdraw" [] (rewardingContext fullTx chunkCred)
             | Just _ <- [mChunkClaim]
             ]
   in (fullTx, runs)

-- | Accepted L2 tx step-01 via 64-depth Branch MPF + co-executing @mpf_chunked_verify@.
mkAccepted64StepRuns ::
  Text ->
  [Data] ->
  [Word8] ->
  Int ->
  TxFixture ->
  Data ->
  (Data -> Data) ->
  (Data -> Data) ->
  (Tx, [ScriptRun])
mkAccepted64StepRuns spTitle spParams cat4 seed tf inState mkOutState wrapInclusion =
  let neighs = mkBranch64Neighbors seed
      txPhasRoot = mkBranch64Root tf.tfTxId tf.tfNormalSource neighs
      hdr = headerDataFor txPhasRoot 64 emptyRoot 0 1_500 44 155_381
      name = threadNameFor cat4 hdr
      outSt = mkOutState hdr
      (mpfRefs, mkIdxs) = mpfChunkRefIns 0x70 neighs
      baseTx =
        emptyTx
          { inputs = [threadIn name (stepDatum inState)]
          , referenceInputs = [hubRefIn, blockRefIn hdr] <> mpfRefs
          , outputs = [nextOut nextHash name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      idxs = mkIdxs baseTx
      claim = Constr 0 [Constr 0 [], B txPhasRoot, B tf.tfTxId, B (blake256 tf.tfNormalSource), List idxs]
      mkRed txW =
        let incl =
              Constr
                1
                [ Constr
                    0
                    [ I (inputAt txW)
                    , I (outputAtAddr (scriptAddress nextHash) txW)
                    , I (refAtIdx txW hubRef)
                    , I (refAtIdx txW blockRef)
                    , B tf.tfTxId
                    , B tf.tfNormalSource
                    , B txPhasRoot
                    , List idxs
                    ]
                ]
         in wrapInclusion incl
   in mkChunkedStepRuns spTitle spParams baseTx claim mkRed

-- | 26-field @HeaderV1@ with custom forced, event-to-step, and transition-trace roots.
mkTraceHeader64 :: ByteString -> Integer -> ByteString -> ByteString -> Data
mkTraceHeader64 forcedCounted forcedCnt evPhas stepPhas =
  Constr
    0
    [ B emptyRoot
    , B emptyRoot
    , B emptyRoot
    , B forcedCounted
    , B emptyRoot
    , B emptyRoot
    , B (countedRoot transitionTraceRootDomain stepPhas 100)
    , B (countedRoot eventToStepRootDomain evPhas 100)
    , B emptyRoot
    , I 0
    , I forcedCnt
    , I 0
    , I 0
    , I 100
    , I 100
    , I 0
    , I 1_000
    , I 2_000
    , I 1_500
    , I 0
    , I 44
    , I 155_381
    , I 0
    , B (hash28 0x00)
    , B (hash28 0x01)
    , I 1
    ]

-- | Canonical @LedgerOutputCommitmentV1@ CBOR for a pubkey address output,
-- optionally carrying a native reference script item (<= 16,384 B).
descriptorCborFor :: Integer -> ByteString -> Maybe ByteString -> (ByteString, ByteString)
descriptorCborFor outIdx payHash mRefNative =
  let addr = BS.cons 0x60 payHash
      (outComm, _, _) = boundedItemCommitmentM 2 outIdx "\xa2\x00\x40\x01\x00"
      emptyFront = blake256 "MidgardValidationMerkleFrontierV1\x00\x80"
      zeroRoot = bytes 32 0x00
      summary = "\x83\x58\x20" <> zeroRoot <> "\x01\x01"
      (langEnc, refHash, refTot, refComm) = case mRefNative of
        Nothing -> ("\x20", "", 0, "")
        Just refItem ->
          let (comm, _, _) = boundedItemCommitmentM 2 outIdx refItem
              h = blake224 (BS.cons 0 (BS.drop 5 refItem))
           in (cborUintM 0, h, toInteger (BS.length refItem), comm)
      desc =
        "\x90\x01"
          <> cborUintM outIdx
          <> cborUintM 16_384
          <> "\x58\x20"
          <> outComm
          <> cborBytesM addr
          <> cborUintM 2_000_000
          <> cborUintM 0
          <> "\x58\x20"
          <> emptyFront
          <> cborUintM 5
          <> langEnc
          <> cborBytesM refHash
          <> cborUintM refTot
          <> cborBytesM refComm
          <> summary
          <> summary
          <> summary
   in (desc, refComm)

-- MMR, BoundedItem & NativeScriptEval helpers ---------------------------------

branchM :: ByteString -> ByteString -> ByteString
branchM l r = blake256 ("MidgardValidationMerkleBranchV1" <> l <> r)

mmrSiblingsM :: [ByteString] -> Int -> [ByteString]
mmrSiblingsM = go
  where
    go level ix
      | odd (length level) && ix == length level - 1 = []
      | otherwise =
          let sibIx = if even ix then ix + 1 else ix - 1
           in (level !! sibIx) : go (pairUp level) (ix `div` 2)
    pairUp (l : r : rest) = branchM l r : pairUp rest
    pairUp _ = []

peaksDataM :: [(Integer, ByteString)] -> Data
peaksDataM ps = List [Constr 0 [I h, B r] | (h, r) <- ps]

chunkProofAny :: Integer -> Integer -> ByteString -> Int -> Data
chunkProofAny fieldIdx itemIdx item chunkIdx =
  let (_, peaks, chunks) = boundedItemCommitmentM fieldIdx itemIdx item
      leaves = [hashChunkM fieldIdx itemIdx (toInteger i) c | (i, c) <- zip [0 :: Int ..] chunks]
      sibs = mmrSiblingsM leaves chunkIdx
   in Constr
        0
        [ I 1
        , I fieldIdx
        , I itemIdx
        , I (toInteger (BS.length item))
        , I (toInteger chunkIdx)
        , B (chunks !! chunkIdx)
        , peaksDataM peaks
        , List (B <$> sibs)
        ]

signerLeafM :: ByteString -> ByteString
signerLeafM kh = blake256 ("MidgardSignerLeafV1\x58\x1c" <> kh)

buildSignerPeaksM :: [ByteString] -> [(Integer, ByteString)]
buildSignerPeaksM = foldl add []
  where
    add ps kh = merge (0, signerLeafM kh) ps
    merge (h, r) ((h', l) : rest) | h == h' = merge (h + 1, branchM l r) rest
    merge p ps = p : ps

signerProofM :: [ByteString] -> ByteString -> Data
signerProofM signers kh =
  let leaves = signerLeafM <$> signers
      peaks = peaksDataM (buildSignerPeaksM signers)
   in case elemIndex kh signers of
        Just ix ->
          Constr 1 [peaks, I (toInteger ix), List (B <$> mmrSiblingsM leaves ix)]
        Nothing -> case signers of
          [] -> Constr 2 [peaks]
          (s0 : _)
            | kh < s0 -> Constr 3 [peaks, B s0, List (B <$> mmrSiblingsM leaves 0)]
          _ ->
            let lastIx = length signers - 1
                sLast = signers !! lastIx
             in if sLast < kh
                  then Constr 4 [peaks, B sLast, List (B <$> mmrSiblingsM leaves lastIx)]
                  else
                    let loIx = length (takeWhile (< kh) signers) - 1
                        hiIx = loIx + 1
                     in Constr
                          5
                          [ peaks
                          , I (toInteger loIx)
                          , B (signers !! loIx)
                          , List (B <$> mmrSiblingsM leaves loIx)
                          , B (signers !! hiIx)
                          , List (B <$> mmrSiblingsM leaves hiIx)
                          ]

sigPayload :: ByteString -> ByteString
sigPayload kh = "\x82\x00\x58\x1c" <> kh

allPayload :: [ByteString] -> ByteString
allPayload xs =
  let n = toInteger (length xs)
      arrHd
        | n < 24 = BS.singleton (fromInteger (0x80 + n))
        | n < 256 = BS.pack [0x98, fromInteger n]
        | otherwise = "\x99" <> be 2 n
   in "\x82\x01" <> arrHd <> BS.concat xs

wrapNative :: ByteString -> ByteString
wrapNative pay = "\x82\x00" <> cborBytesM pay

data EvalSnap = EvalSnap
  { esTotLen :: Integer
  , esCur :: Integer
  , esStack :: [FrameM]
  , esPend :: Maybe Bool
  }

data HopPlan = HopPlan
  { hpIn :: EvalSnap
  , hpOut :: EvalSnap
  , hpChunks :: [Data]
  , hpFrames :: [Data]
  , hpSigners :: [Data]
  , hpBudget :: Integer
  }

snapRoot :: EvalSnap -> ByteString
snapRoot s = case s.esStack of
  [] -> ""
  (f : _) -> hashFrameM f

relinkFrames :: [FrameM] -> [FrameM] -> [FrameM]
relinkFrames [] carried = carried
relinkFrames (f : rest) carried =
  let below = relinkFrames rest carried
      belowRoot = case below of
        [] -> ""
        (b : _) -> hashFrameM b
   in f {fmTail = belowRoot} : below

simSigHop :: Integer -> ByteString -> [ByteString] -> EvalSnap -> Integer -> HopPlan
simSigHop itemIdx item signers snap0 budget =
  let (endCur, endPend, endStack, usedCarried, usedKeys, mLo, mHi) =
        go budget snap0.esCur snap0.esPend [] snap0.esStack [] [] Nothing Nothing
      chunkIdxs = case (mLo, mHi) of
        (Just lo, Just hi) -> [fromInteger (lo `div` 4095) .. fromInteger ((hi - 1) `div` 4095)]
        _ -> []
   in HopPlan
        { hpIn = snap0
        , hpOut = EvalSnap snap0.esTotLen endCur endStack endPend
        , hpChunks = chunkProofAny 6 itemIdx item <$> chunkIdxs
        , hpFrames = frameDataM <$> usedCarried
        , hpSigners = signerProofM signers <$> usedKeys
        , hpBudget = budget
        }
  where
    go 0 cur pend local carried usedF usedK mLo mHi =
      (cur, pend, relinkFrames local carried, reverse usedF, reverse usedK, mLo, mHi)
    go remB cur (Just v) local carried usedF usedK mLo mHi =
      case (local, carried) of
        ([], []) -> (cur, Just v, [], reverse usedF, reverse usedK, mLo, mHi)
        (fr : restL, _) ->
          let valid' = if v then fr.fmValid + 1 else fr.fmValid
           in if fr.fmRemaining == 1
                then go (remB - 1) cur (Just (valid' == fr.fmCount)) restL carried usedF usedK mLo mHi
                else go (remB - 1) cur Nothing (fr {fmRemaining = fr.fmRemaining - 1, fmValid = valid'} : restL) carried usedF usedK mLo mHi
        ([], fr : restC) ->
          let valid' = if v then fr.fmValid + 1 else fr.fmValid
           in if fr.fmRemaining == 1
                then go (remB - 1) cur (Just (valid' == fr.fmCount)) [] restC (fr : usedF) usedK mLo mHi
                else go (remB - 1) cur Nothing [fr {fmRemaining = fr.fmRemaining - 1, fmValid = valid'}] restC (fr : usedF) usedK mLo mHi
    go remB cur Nothing local carried usedF usedK mLo mHi =
      let off = fromInteger cur
          kh = BS.take 28 (BS.drop (off + 4) item)
          nextOff = cur + 32
          lo' = Just (maybe cur (min cur) mLo)
          hi' = Just (maybe nextOff (max nextOff) mHi)
       in go (remB - 1) nextOff (Just (kh `elem` signers)) local carried usedF (kh : usedK) lo' hi'

-- Shared worst-case fixtures (CAFs, built once per test run) ------------------

-- 819 spend inputs + 819 ref inputs = 32,763 B each (max fitting in 32,768 B).
inputs819, refs819 :: [ByteString]
inputs819 = [inputItem (bytes 32 0x11) (2 * i) | i <- [0 :: Integer .. 818]]
refs819 = [inputItem (bytes 32 0x11) (2 * i + 1) | i <- [0 :: Integer .. 818]]

tx819Interleaved :: TxFixture
tx819Interleaved = mkTxFixture baseBody {bInputs = inputs819, bRefInputs = refs819}

tx819Overlap :: TxFixture
tx819Overlap =
  let ovRefs = take 818 refs819 <> [inputs819 !! 818]
   in mkTxFixture baseBody {bInputs = inputs819, bRefInputs = ovRefs}

sharedDsTxId :: ByteString
sharedDsTxId = bytes 32 0x81

txDS1, txDS2 :: TxFixture
txDS1 =
  let ins1 = take 818 inputs819 <> [inputItem sharedDsTxId 3]
   in mkTxFixture baseBody {bInputs = ins1, bFee = 200_001}
txDS2 =
  let ins2 = [inputItem (bytes 32 0x12) i | i <- [0 :: Integer .. 817]] <> [inputItem sharedDsTxId 3]
   in mkTxFixture baseBody {bInputs = ins2, bFee = 200_002}

-- Protected pubkey 16,366 B / 1,200-asset canonical output (2x = 32,739 B Tier-3).
payKeyHashProt :: ByteString
payKeyHashProt = hash28 0x30

output16kMultiAsset :: ByteString
output16kMultiAsset =
  let assets1200 = BS.concat ["\x42" <> be 2 i <> "\x01" | i <- [0 :: Integer .. 1199]]
      valCbor = "\x82\x1a\x00\x1e\x84\x80\xa1\x58\x1c" <> bytes 28 0x51 <> "\xb9\x04\xb0" <> assets1200
      datumCbor = "\x82\x01\x59" <> be 2 11486 <> BS.replicate 11486 0xaa
   in "\xa3\x00\x58\x1d\x68" <> payKeyHashProt <> "\x01" <> valCbor <> "\x02" <> datumCbor

txOut2x16k :: TxFixture
txOut2x16k = mkTxFixture baseBody {bOutputs = [output16kMultiAsset, output16kMultiAsset]}

txNoIdxSpend, txNoIdxRef :: TxFixture
txNoIdxSpend =
  let ins = take 818 inputs819 <> [inputItem txOut2x16k.tfTxId 7]
   in mkTxFixture baseBody {bInputs = ins}
txNoIdxRef =
  let rfs = take 818 refs819 <> [inputItem txOut2x16k.tfTxId 7]
   in mkTxFixture baseBody {bRefInputs = rfs}

-- 1,092 required signers = 32,763 B (max fitting in 32,768 B).
signers1092 :: [ByteString]
signers1092 = [if i == 1091 then validVkeyHash else blake224 ("req-" <> be 4 i) | i <- [0 :: Integer .. 1091]]

txSigners1092 :: TxFixture
txSigners1092 = mkTxFixture baseBody {bSigners = signers1092}

-- 318 address witnesses = 32,757 B (max fitting in 32,768 B); all share baseTxIdExpected!
wits318Sorted :: [(ByteString, ByteString)]
wits318Sorted =
  sortOn
    fst
    [ let vk = be 32 (1000 + i)
       in (blake224 vk, witnessItem vk badSig)
    | i <- [0 :: Integer .. 317]
    ]

signers318 :: [ByteString]
signers318 = fst <$> wits318Sorted

kPresent318 :: ByteString
kPresent318 = signers318 !! 159

kMissing318 :: ByteString
kMissing318 =
  case [ cand
       | (lo, hi) <- zip signers318 (drop 1 signers318)
       , BS.last lo < 255
       , let cand = BS.init lo <> BS.singleton (BS.last lo + 1)
       , cand < hi
       ] of
    (k : _) -> k
    [] -> error "kMissing318: no gap found"

txWits318Asc, txWits318AllValid, txWits318Decoys, txWits318ValidAt317 :: TxFixture
txWits318Asc = mkTxFixture baseBody {bAddrWits = snd <$> wits318Sorted}
txWits318AllValid = mkTxFixture baseBody {bAddrWits = replicate 318 (witnessItem validVkey validSig)}
txWits318Decoys = mkTxFixture baseBody {bAddrWits = replicate 318 (witnessItem validVkey badSig)}
txWits318ValidAt317 =
  mkTxFixture baseBody {bAddrWits = replicate 317 (witnessItem validVkey badSig) <> [witnessItem validVkey validSig]}

-- 32,746 B native script (1,023 Sig children, 8 x 4,095 B chunks) & 16,362 B reference script (511 Sig children, 4 chunks).
script32kSigsA, script32kSigsB, script16kSigs :: ByteString
script32kSigsA = wrapNative (allPayload (replicate 1023 (sigPayload kMissing318)))
script32kSigsB = wrapNative (allPayload (replicate 1023 (sigPayload kPresent318)))
script16kSigs = wrapNative (allPayload (replicate 511 (sigPayload kPresent318)))

txScript32k :: TxFixture
txScript32k = mkTxFixture baseBody {bScriptWits = [script32kSigsA], bAddrWits = snd <$> wits318Sorted}

-- Family 15: native_script_invalid --------------------------------------------

family15NativeScriptInvalid :: TestTree
family15NativeScriptInvalid =
  let cat4 = [0x00, 0x00, 0x00, 0x16]
      fam = "15.native_script_invalid"
      fKey = Constr 0 [B (bytes 32 0x19), I 0]
      fKeyBytes = serialise fKey
      step02StateD subj tid wsHash = Constr 0 [subj, B tid, B wsHash, I (-1), I (-1), B "", boolD False, B ""]
      step03StateD subj tid wsHash ic idx pLen = Constr 0 [subj, B tid, B wsHash, B ic, I idx, I pLen, I (-1), I (-1)]
      step04StateD subj tid wsHash ic sigChk prevSig cnt pks =
        Constr 0 [subj, B tid, B wsHash, B ic, I (-1), I (-1), B sigChk, B prevSig, I cnt, pks]
      step05StateD subj tid ic cnt pks snap =
        Constr
          0
          [ subj
          , B tid
          , B ic
          , I (-1)
          , I (-1)
          , I cnt
          , pks
          , I snap.esTotLen
          , I snap.esCur
          , B (snapRoot snap)
          , I (toInteger (length snap.esStack))
          , maybe none (some . boolD) snap.esPend
          ]

      -- step_01 Dir A Accepted (64-depth Branch MPF + mpf_chunked_verify)
      (txS1Acc, runsS1Acc) =
        mkAccepted64StepRuns
          "fraud_proofs/native_script_invalid/step_01.main.spend"
          (step1Params threadCs)
          cat4
          150
          txScript32k
          none
          (const (step02StateD (acceptedSubject txScript32k.tfTxId) txScript32k.tfTxId txScript32k.tfWitnessSetHash))
          (\incl -> Constr 1 [Constr 0 [acceptedSourceArg incl]])

      -- step_01 Dir A ForcedTxValid (64-depth Branch MPF inline)
      (fRootVA, fMemVA) = forcedMembership64 151 fKey (forcedLeaf txScript32k Nothing)
      hdrFVA = headerDataFor emptyRoot 0 fRootVA 64 1_500 44 155_381
      nameFVA = threadNameFor cat4 hdrFVA
      subjFVA = forcedSubject txScript32k.tfTxId fKeyBytes Nothing
      txS1FVABase =
        emptyTx
          { inputs = [threadIn nameFVA (stepDatum none)]
          , outputs = [nextOut nextHash nameFVA (stepDatum (some (step02StateD subjFVA txScript32k.tfTxId txScript32k.tfWitnessSetHash)))]
          , signatories = [prover]
          }
      (txS1FVA, runsS1FVA) =
        mkSpendRun
          "fraud_proofs/native_script_invalid/step_01.main.spend"
          (step1Params threadCs)
          txS1FVABase
          (\_ -> Constr 1 [Constr 0 [forcedSourceArg 0 0 hdrFVA fMemVA]])

      -- step_01 Dir B ForcedTxInvalid (64-depth Branch MPF inline)
      r13 = Constr witnessNativeScriptFalseTag [I 0]
      (fRootB, fMemB) = forcedMembership64 152 fKey (forcedLeaf txScript32k (Just r13))
      hdrFB = headerDataFor emptyRoot 0 fRootB 64 1_500 44 155_381
      nameFB = threadNameFor cat4 hdrFB
      subjFB = forcedSubject txScript32k.tfTxId fKeyBytes (Just r13)
      txS1BBase =
        emptyTx
          { inputs = [threadIn nameFB (stepDatum none)]
          , outputs = [nextOut nextHash nameFB (stepDatum (some (step02StateD subjFB txScript32k.tfTxId txScript32k.tfWitnessSetHash)))]
          , signatories = [prover]
          }
      (txS1B, runsS1B) =
        mkSpendRun
          "fraud_proofs/native_script_invalid/step_01.main.spend"
          (step1Params threadCs)
          txS1BBase
          (\_ -> Constr 1 [Constr 0 [forcedSourceArg 0 0 hdrFB fMemB]])

      -- step_02 Dir A: 32,746 B script witness via Tier-3 FieldPreimageCertificate
      name = threadNameFor cat4 (headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0)
      accSubj = acceptedSubject txScript32k.tfTxId
      (comm32kA, _, _) = boundedItemCommitmentM 6 0 script32kSigsA
      (comm32kB, _, _) = boundedItemCommitmentM 6 0 script32kSigsB
      (f6Refs, mkF6Carr) = tier3FieldRefs 0x40 0x41 fpPolicy txScript32k.tfTxId 6 (txScript32k.tfFields !! 6)
      txS2Base =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (step02StateD accSubj txScript32k.tfTxId txScript32k.tfWitnessSetHash)))]
          , referenceInputs = f6Refs
          , outputs = [nextOut scanHash name (stepDatum (some (step03StateD accSubj txScript32k.tfTxId txScript32k.tfWitnessSetHash comm32kA 0 (toInteger (BS.length script32kSigsA) - 5))))]
          , signatories = [prover]
          }
      (txS2, runsS2) =
        mkSpendRun
          "fraud_proofs/native_script_invalid/step_02.main.spend"
          [B scanHash, B (symbolBytes threadCs), B fpPolicy]
          txS2Base
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, I 0, witnessOpening txScript32k.tfCompactNormal txScript32k.tfWitnessSetData (mkF6Carr tx)]])

      -- step_04 Dir A: 318 ascending witnesses Tier-3, ResumeSignerScan budget=16 (286 -> 302)
      f7Asc = txWits318Asc.tfFields !! 7
      f7AscLen = toInteger (BS.length f7Asc)
      hdr318 = toInteger (BS.length (arrayHeader 318))
      wc286 = walkCheckpoint txWits318Asc.tfTxId 7 f7AscLen 318 286 (hdr318 + 286 * 103)
      wc302 = walkCheckpoint txWits318Asc.tfTxId 7 f7AscLen 318 302 (hdr318 + 302 * 103)
      pks286 = peaksDataM (buildSignerPeaksM (take 286 signers318))
      pks302 = peaksDataM (buildSignerPeaksM (take 302 signers318))
      (f7AscRefs, mkF7AscCarr) = tier3FieldRefs 0x40 0x41 fpPolicy txWits318Asc.tfTxId 7 f7Asc
      st4AIn = step04StateD (acceptedSubject txWits318Asc.tfTxId) txWits318Asc.tfTxId txWits318Asc.tfWitnessSetHash comm32kA (walkDigest wc286) (signers318 !! 285) 286 pks286
      st4AOut = step04StateD (acceptedSubject txWits318Asc.tfTxId) txWits318Asc.tfTxId txWits318Asc.tfWitnessSetHash comm32kA (walkDigest wc302) (signers318 !! 301) 302 pks302
      txS4ABase =
        emptyTx
          { inputs = [threadIn name (stepDatum (some st4AIn))]
          , referenceInputs = f7AscRefs
          , outputs = [nextOut ownScript name (stepDatum (some st4AOut))]
          , signatories = [prover]
          }
      (txS4A, runsS4A) =
        mkSpendRun
          "fraud_proofs/native_script_invalid/step_04.main.spend"
          [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
          txS4ABase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, witnessOpening txWits318Asc.tfCompactNormal txWits318Asc.tfWitnessSetData (mkF7AscCarr tx), B wc286, I 16]])

      -- step_04 Dir B: 318 valid Ed25519 witnesses Tier-3, ResumeSignerScan budget=16 (16 real Ed25519 verifications!)
      f7Val = txWits318AllValid.tfFields !! 7
      f7ValLen = toInteger (BS.length f7Val)
      wcVal16 = walkCheckpoint txWits318AllValid.tfTxId 7 f7ValLen 318 16 (hdr318 + 16 * 103)
      wcVal32 = walkCheckpoint txWits318AllValid.tfTxId 7 f7ValLen 318 32 (hdr318 + 32 * 103)
      pksVal1 = peaksDataM (buildSignerPeaksM [validVkeyHash])
      (f7ValRefs, mkF7ValCarr) = tier3FieldRefs 0x40 0x41 fpPolicy txWits318AllValid.tfTxId 7 f7Val
      subjS4B = forcedSubject txWits318AllValid.tfTxId fKeyBytes (Just r13)
      st4BIn = step04StateD subjS4B txWits318AllValid.tfTxId txWits318AllValid.tfWitnessSetHash comm32kB (walkDigest wcVal16) validVkeyHash 1 pksVal1
      st4BOut = step04StateD subjS4B txWits318AllValid.tfTxId txWits318AllValid.tfWitnessSetHash comm32kB (walkDigest wcVal32) validVkeyHash 1 pksVal1
      txS4BBase =
        emptyTx
          { inputs = [threadIn name (stepDatum (some st4BIn))]
          , referenceInputs = f7ValRefs
          , outputs = [nextOut ownScript name (stepDatum (some st4BOut))]
          , signatories = [prover]
          }
      (txS4B, runsS4B) =
        mkSpendRun
          "fraud_proofs/native_script_invalid/step_04.main.spend"
          [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
          txS4BBase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, witnessOpening txWits318AllValid.tfCompactForced txWits318AllValid.tfWitnessSetData (mkF7ValCarr tx), B wcVal16, I 16]])

      -- step_05 Dir A Continue: 32,746 B script straddling chunk 0+1 boundary (2 x 4,095 B chunks) + 4x 18-sibling SignerBetweenProof
      pks318 = peaksDataM (buildSignerPeaksM signers318)
      snapCross = EvalSnap 32746 4074 [FrameM "" 1 1023 896 0 0] Nothing
      hopCross = simSigHop 0 script32kSigsA signers318 snapCross 8
      txS5ContBase =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (step05StateD accSubj txScript32k.tfTxId comm32kA 318 pks318 hopCross.hpIn)))]
          , outputs = [nextOut ownScript name (stepDatum (some (step05StateD accSubj txScript32k.tfTxId comm32kA 318 pks318 hopCross.hpOut)))]
          , signatories = [prover]
          }
      step05Params = [B (symbolBytes roles.threadPolicy), B (symbolBytes roles.proofPolicy), toData roles.proofAddress]
      (txS5Cont, runsS5Cont) =
        mkSpendRun
          "fraud_proofs/native_script_invalid/step_05.main.spend"
          step05Params
          txS5ContBase
          (\_ -> Constr 1 [Constr 0 [I 0, I 0, List hopCross.hpChunks, List hopCross.hpFrames, List hopCross.hpSigners, I hopCross.hpBudget]])

      -- step_05 Dir A Finalize (32,746 B chunk 7 + 318-signer SignerBetweenProof + co-executing fraud_proof.mint & computation_thread.mint)
      snapTailA = EvalSnap 32746 32682 [FrameM "" 1 1023 2 0 0] Nothing
      hopFinA = simSigHop 0 script32kSigsA signers318 snapTailA 6
      (txS5FinA, runsS5FinA) =
        mkFinalRuns
          "fraud_proofs/native_script_invalid/step_05.main.spend"
          step05Params
          name
          (step05StateD accSubj txScript32k.tfTxId comm32kA 318 pks318 hopFinA.hpIn)
          []
          Nothing
          (\tx -> Constr 1 [Constr 1 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), List hopFinA.hpChunks, List hopFinA.hpFrames, List hopFinA.hpSigners, I hopFinA.hpBudget]])

      -- step_05 Dir B Finalize (32,746 B chunk 7 + 318-signer SignerMembershipProof -> True convicts)
      snapTailB = EvalSnap 32746 32682 [FrameM "" 1 1023 2 1021 0] Nothing
      hopFinB = simSigHop 0 script32kSigsB signers318 snapTailB 6
      (txS5FinB, runsS5FinB) =
        mkFinalRuns
          "fraud_proofs/native_script_invalid/step_05.main.spend"
          step05Params
          name
          (step05StateD subjFB txScript32k.tfTxId comm32kB 318 pks318 hopFinB.hpIn)
          []
          Nothing
          (\tx -> Constr 1 [Constr 1 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), List hopFinB.hpChunks, List hopFinB.hpFrames, List hopFinB.hpSigners, I hopFinB.hpBudget]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 Accepted 64-depth Branch MPF + mpf_chunked_verify" txS1Acc runsS1Acc
        , runMatrixCase fam "DirA" "step_01 ForcedTxValid 64-depth Branch MPF inline" txS1FVA runsS1FVA
        , runMatrixCase fam "DirB" "step_01 ForcedTxInvalid 64-depth Branch MPF inline" txS1B runsS1B
        , runMatrixCase fam "DirA" "step_02 32,746 B script Tier-3 BoundedItem commit" txS2 runsS2
        , runMatrixCase fam "DirA" "step_04 318 witnesses Tier-3 batch-16 MMR append" txS4A runsS4A
        , runMatrixCase fam "DirB" "step_04 318 witnesses Tier-3 batch-16 Ed25519 checks" txS4B runsS4B
        , runMatrixCase fam "DirA" "step_05 32,746 B script 2-chunk cross + 318-signer MMR" txS5Cont runsS5Cont
        , runMatrixCase fam "DirA" "step_05 Finalize 32,746 B + SignerBetweenProof + mints" txS5FinA runsS5FinA
        , runMatrixCase fam "DirB" "step_05 Finalize 32,746 B + SignerMembershipProof + mints" txS5FinB runsS5FinB
        ]

-- Family 16: native_script_decoding -------------------------------------------

family16NativeScriptDecoding :: TestTree
family16NativeScriptDecoding =
  let cat4 = [0x00, 0x00, 0x00, 0x15]
      fam = "16.native_script_decoding"
      fKey = Constr 0 [B (bytes 32 0x19), I 0]
      fKeyBytes = serialise fKey
      priorRoot = bytes 32 0x55
      scanStateD dir src tid oid rcls prior opSrc opCur opKH rLang outIdx totLen comm mach refCls =
        Constr 0 [I dir, I src, B tid, B oid, I rcls, B prior, I opSrc, I opCur, B opKH, I rLang, I outIdx, I totLen, B comm, B mach, I refCls]
      preBindD dir src tid oid rcls prior opSrc opCur =
        scanStateD dir src tid oid rcls prior opSrc opCur "" languageUnbound (-1) (-1) "" "" classPending
      compoundWith (Constr 0 fs) subj mm = Constr 0 (fs <> [subj, boolD mm])
      compoundWith x _ _ = x
      hashCtrl c = blake256 (machineControlDomain <> c)

      -- step_01 Accepted (64-depth Branch MPF + mpf_chunked_verify)
      (txS1Acc, runsS1Acc) =
        mkAccepted64StepRuns
          "fraud_proofs/native_script_decoding/step_01.main.spend"
          (step1Params threadCs)
          cat4
          160
          tx819Interleaved
          none
          (const (Constr 0 [acceptedSubject tx819Interleaved.tfTxId]))
          (\incl -> Constr 1 [Constr 0 [incl]])

      -- step_02 Arm 1 OpenForced (64-depth Branch MPF inline, Dir B compound Phase 12 OutputBelowMinAda)
      reason45 = Constr 45 [I 0]
      leaf45 = forcedLeaf tx819Interleaved (Just reason45)
      (fPhas45, fMem45) = forcedMembership64 161 fKey leaf45
      evKeyF = Constr 1 [fKey]
      evValF = Constr 0 [I 19, Constr 1 []]
      stepValF = Constr 0 [I 1, I 19, evKeyF, Constr 1 [], B priorRoot, B (bytes 32 0xbb), I 0, I 0]
      evNeighs = mkBranch64Neighbors 162
      stNeighs = mkBranch64Neighbors 163
      evPhas = mkBranch64Root (serialise evKeyF) (serialise evValF) evNeighs
      stPhas = mkBranch64Root (serialise (I 19)) (serialise stepValF) stNeighs
      hdrF45 = mkTraceHeader64 (countedRoot 1 fPhas45 64) 64 evPhas stPhas
      nameF45 = threadNameFor cat4 hdrF45
      subjF45 = forcedSubject tx819Interleaved.tfTxId fKeyBytes (Just reason45)
      opened45 = Constr 2 [subjF45, boolD False]
      staged45 = Constr 3 [subjF45, I 19, boolD False]
      outF45 = compoundWith (preBindD 1 1 tx819Interleaved.tfTxId fKeyBytes classPending priorRoot outpointSourceSpend 818) subjF45 False
      step02Params = [B scanHash, B (symbolBytes threadCs)]

      txS2OpenBase =
        emptyTx
          { inputs = [threadIn nameF45 (stepDatum (some (Constr 1 [])))]
          , outputs = [nextOut ownScript nameF45 (stepDatum (some opened45))]
          , signatories = [prover]
          }
      (txS2Open, runsS2Open) =
        mkSpendRun
          "fraud_proofs/native_script_decoding/step_02.main.spend"
          step02Params
          txS2OpenBase
          (\_ -> Constr 1 [Constr 1 [I 0, I 0, hdrF45, fMem45]])

      -- step_02 Arm 2 StageEvent (64-depth Branch MPF + mpf_chunked_verify)
      (evRefs, mkEvIdxs) = mpfChunkRefIns 0x71 evNeighs
      txS2StageBase =
        emptyTx
          { inputs = [threadIn nameF45 (stepDatum (some opened45))]
          , referenceInputs = evRefs
          , outputs = [nextOut ownScript nameF45 (stepDatum (some staged45))]
          , signatories = [prover]
          }
      evIdxs = mkEvIdxs txS2StageBase
      evClaim = Constr 0 [Constr 0 [], B evPhas, B (serialise evKeyF), B (blake256 (serialise evValF)), List evIdxs]
      (txS2Stage, runsS2Stage) =
        mkChunkedStepRuns
          "fraud_proofs/native_script_decoding/step_02.main.spend"
          step02Params
          txS2StageBase
          evClaim
          (\_ -> Constr 1 [Constr 2 [I 0, I 0, hdrF45, Constr 0 [B evPhas, evKeyF, evValF, Constr 1 [Constr 0 [List evIdxs]]]]])

      -- step_02 Arm 3 FinishStep (64-depth Branch MPF + mpf_chunked_verify -> 17-field compound state)
      (stRefs, mkStIdxs) = mpfChunkRefIns 0x72 stNeighs
      txS2FinBase =
        emptyTx
          { inputs = [threadIn nameF45 (stepDatum (some staged45))]
          , referenceInputs = stRefs
          , outputs = [nextOut scanHash nameF45 (stepDatum (some outF45))]
          , signatories = [prover]
          }
      stIdxs = mkStIdxs txS2FinBase
      stClaim = Constr 0 [Constr 0 [], B stPhas, B (serialise (I 19)), B (blake256 (serialise stepValF)), List stIdxs]
      (txS2Fin, runsS2Fin) =
        mkChunkedStepRuns
          "fraud_proofs/native_script_decoding/step_02.main.spend"
          step02Params
          txS2FinBase
          stClaim
          (\_ -> Constr 1 [Constr 3 [I 0, I 0, hdrF45, Constr 0 [B stPhas, I 19, stepValF, Constr 1 [Constr 0 [List stIdxs]]], I outpointSourceSpend, I 818]])

      -- step_03_open_subject: 819 spend inputs Tier-3 (index 818)
      (f0Refs, mkF0Carr) = tier3FieldRefs 0x40 0x41 fpPolicy tx819Interleaved.tfTxId 0 (tx819Interleaved.tfFields !! 0)
      opKey818 = inputs819 !! 818
      openedStA = scanStateD 0 0 tx819Interleaved.tfTxId "" classPending priorRoot outpointSourceSpend 818 (blake256 opKey818) languageUnbound 1636 (-1) "" "" classPending
      txS3OpenBase =
        emptyTx
          { inputs = [threadIn nameF45 (stepDatum (some (preBindD 0 0 tx819Interleaved.tfTxId "" classPending priorRoot outpointSourceSpend 818)))]
          , referenceInputs = f0Refs
          , outputs = [nextOut nextHash nameF45 (stepDatum (some openedStA))]
          , signatories = [prover]
          }
      (txS3Open, runsS3Open) =
        mkSpendRun
          "fraud_proofs/native_script_decoding/step_03_open_subject.main.spend"
          [B nextHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy]
          txS3OpenBase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, some (bodyOpening tx819Interleaved.tfCompactNormal (mkF0Carr tx))]])

      -- step_03_bind_descriptor: 64-depth Branch MPF inline + 4,095 B chunk 0 of 16,362 B native ref script!
      (desc16k, refComm16k) = descriptorCborFor 1636 payKeyHashProt (Just script16kSigs)
      descNeighs = mkBranch64Neighbors 164
      descRoot64 = mkBranch64Root opKey818 desc16k descNeighs
      descProof64 = List [Constr 0 [I 0, B n] | n <- descNeighs]
      fp16k0 = chunkProofAny 2 1636 script16kSigs 0
      ctrl16k0 = encodeStructCtrlM (StructCtrlM stageToken 5 5 16362 "" 0 0)
      bindInSt = scanStateD 0 0 tx819Interleaved.tfTxId "" classPending descRoot64 outpointSourceSpend 818 (blake256 opKey818) languageUnbound 1636 (-1) "" "" classPending
      bindOutSt = scanStateD 0 0 tx819Interleaved.tfTxId "" classPending descRoot64 outpointSourceSpend 818 (blake256 opKey818) 0 1636 16362 refComm16k (hashCtrl ctrl16k0) classPending
      txS3BindBase =
        emptyTx
          { inputs = [threadIn nameF45 (stepDatum (some bindInSt))]
          , outputs = [nextOut scanHash nameF45 (stepDatum (some bindOutSt))]
          , signatories = [prover]
          }
      (txS3Bind, runsS3Bind) =
        mkSpendRun
          "fraud_proofs/native_script_decoding/step_03_bind_descriptor.main.spend"
          [B scanHash, B terminalHash, B (symbolBytes threadCs)]
          txS3BindBase
          (\_ -> Constr 1 [Constr 0 [I 0, I 0, B opKey818, B desc16k, descProof64, some fp16k0]])

      -- step_03_advance_or_close (Dir A): 32,746 B script, 2-chunk window (chunk 0 + chunk 1 = 8,190 B), 32-step batch straddling 4,095!
      (refComm32k, _, _) = boundedItemCommitmentM 2 1636 script32kSigsA
      fp32k0 = chunkProofAny 2 1636 script32kSigsA 0
      fp32k1 = chunkProofAny 2 1636 script32kSigsA 1
      frStart = FrameM "" 1 1023 896 0 0
      frEnd = FrameM "" 1 1023 880 0 0
      ctrl32kIn = encodeStructCtrlM (StructCtrlM stageToken 5 4074 32746 (hashFrameM frStart) 1 128)
      ctrl32kOut = encodeStructCtrlM (StructCtrlM stageToken 5 4586 32746 (hashFrameM frEnd) 1 144)
      advFrames16 = [frameDataM (FrameM "" 1 1023 (896 - k) 0 0) | k <- [0 :: Integer .. 15]]
      advInA = scanStateD 0 0 tx819Interleaved.tfTxId "" classPending priorRoot outpointSourceSpend 818 (blake256 opKey818) 0 1636 32746 refComm32k (hashCtrl ctrl32kIn) classPending
      advOutA = scanStateD 0 0 tx819Interleaved.tfTxId "" classPending priorRoot outpointSourceSpend 818 (blake256 opKey818) 0 1636 32746 refComm32k (hashCtrl ctrl32kOut) classPending
      txS3AdvBase =
        emptyTx
          { inputs = [threadIn nameF45 (stepDatum (some advInA))]
          , outputs = [nextOut ownScript nameF45 (stepDatum (some advOutA))]
          , signatories = [prover]
          }
      (txS3Adv, runsS3Adv) =
        mkSpendRun
          "fraud_proofs/native_script_decoding/step_03_advance_or_close.main.spend"
          [B terminalHash, B (symbolBytes threadCs)]
          txS3AdvBase
          (\_ -> Constr 1 [Constr 0 [I 0, I 0, B ctrl32kIn, some fp32k0, some fp32k1, List advFrames16, I 32]])

      -- step_03_advance_or_close (Dir B wrong refusal class: NodeLimit vs claimed Malformed on 32,746 B script)
      ctrlNodeLim = encodeStructCtrlM (StructCtrlM stageToken 5 4074 32746 (hashFrameM frStart) 1 16_384)
      advInB = scanStateD 1 1 tx819Interleaved.tfTxId fKeyBytes refusalClassMalformed priorRoot outpointSourceSpend 818 (blake256 opKey818) 0 1636 32746 refComm32k (hashCtrl ctrlNodeLim) classPending
      advOutB = scanStateD 1 1 tx819Interleaved.tfTxId fKeyBytes refusalClassMalformed priorRoot outpointSourceSpend 818 (blake256 opKey818) 0 1636 32746 refComm32k (hashCtrl ctrlNodeLim) refusalClassNodeLimit
      txS3AdvBBase =
        emptyTx
          { inputs = [threadIn nameF45 (stepDatum (some advInB))]
          , outputs = [nextOut terminalHash nameF45 (stepDatum (some advOutB))]
          , signatories = [prover]
          }
      (txS3AdvB, runsS3AdvB) =
        mkSpendRun
          "fraud_proofs/native_script_decoding/step_03_advance_or_close.main.spend"
          [B terminalHash, B (symbolBytes threadCs)]
          txS3AdvBBase
          (\_ -> Constr 1 [Constr 0 [I 0, I 0, B ctrlNodeLim, some fp32k0, some fp32k1, List [], I 1]])

      -- step_04 Finalize (Dir B compound Phase-7 + wrong refusal class + co-executing mints)
      step04Params = [B (symbolBytes roles.threadPolicy), B (symbolBytes roles.proofPolicy), toData roles.proofAddress]
      st4Comp = compoundWith (scanStateD 1 1 tx819Interleaved.tfTxId fKeyBytes classPending priorRoot outpointSourceSpend 818 (blake256 opKey818) 0 1636 32746 refComm32k (hashCtrl ctrlNodeLim) refusalClassDepthLimit) subjF45 False
      (txS4Comp, runsS4Comp) =
        mkFinalRuns
          "fraud_proofs/native_script_decoding/step_04.main.spend"
          step04Params
          nameF45
          st4Comp
          []
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]])
      (txS4WrongCls, runsS4WrongCls) =
        mkFinalRuns
          "fraud_proofs/native_script_decoding/step_04.main.spend"
          step04Params
          nameF45
          advOutB
          []
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 Accepted 64-depth Branch MPF + mpf_chunked_verify" txS1Acc runsS1Acc
        , runMatrixCase fam "DirB" "step_02 Arm 1 OpenForced 64-depth Branch MPF inline" txS2Open runsS2Open
        , runMatrixCase fam "DirB" "step_02 Arm 2 StageEvent 64-depth MPF + mpf_chunked_verify" txS2Stage runsS2Stage
        , runMatrixCase fam "DirB" "step_02 Arm 3 FinishStep compound Phase-7 + mpf_chunked_verify" txS2Fin runsS2Fin
        , runMatrixCase fam "DirA" "step_03_open_subject 819 spend inputs Tier-3" txS3Open runsS3Open
        , runMatrixCase fam "DirA" "step_03_bind_descriptor 64-depth MPF + 16,362 B chunk 0" txS3Bind runsS3Bind
        , runMatrixCase fam "DirA" "step_03_advance_or_close 32,746 B 2-chunk window 32 steps" txS3Adv runsS3Adv
        , runMatrixCase fam "DirB" "step_03_advance_or_close wrong refusal class (NodeLimit vs 0)" txS3AdvB runsS3AdvB
        , runMatrixCase fam "DirB" "step_04 Finalize compound Phase-7 + mints" txS4Comp runsS4Comp
        , runMatrixCase fam "DirB" "step_04 Finalize wrong refusal class + mints" txS4WrongCls runsS4WrongCls
        ]

-- Family 17: missing_signature ------------------------------------------------

family17MissingSignature :: TestTree
family17MissingSignature =
  let cat4 = [0x00, 0x00, 0x00, 0x2c]
      fam = "17.missing_signature"
      fKey = Constr 0 [B (bytes 32 0x74), I 15]
      fKeyBytes = serialise fKey
      s1Params = [B nextHash, B forcedStepHash, B (symbolBytes threadCs), B hubHash]
      s2Params = [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
      s4Params = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy), B fpPolicy]

      -- step_01 Arm 1 Continue (Accepted 64-depth Branch MPF + mpf_chunked_verify)
      (txS1Acc, runsS1Acc) =
        mkAccepted64StepRuns
          "fraud_proofs/missing_signature/step_01.main.spend"
          s1Params
          cat4
          170
          txSigners1092
          none
          (const (Constr 0 [B txSigners1092.tfTxId, B txSigners1092.tfWitnessSetHash]))
          (\incl -> Constr 1 [incl])

      -- step_01 Arm 3 ForcedAcceptedContinue (ForcedTxValid Dir A, 64-depth Branch MPF inline)
      (fRootV, fMemV) = forcedMembership64 171 fKey (forcedLeaf txSigners1092 Nothing)
      hdrFV = headerDataFor emptyRoot 0 fRootV 64 1_500 44 155_381
      nameFV = threadNameFor cat4 hdrFV
      txS1FVBase =
        emptyTx
          { inputs = [threadIn nameFV (stepDatum none)]
          , outputs = [nextOut nextHash nameFV (stepDatum (some (Constr 0 [B txSigners1092.tfTxId, B txSigners1092.tfWitnessSetHash, I 1])))]
          , signatories = [prover]
          }
      (txS1FV, runsS1FV) =
        mkSpendRun
          "fraud_proofs/missing_signature/step_01.main.spend"
          s1Params
          txS1FVBase
          (\_ -> Constr 3 [I 0, I 0, hdrFV, fMemV])

      -- step_02 Dir A (ForcedTxValid srcKind=1): 1,092 required signers Tier-3 (index 1091)
      (f4Refs, mkF4Carr) = tier3FieldRefs 0x40 0x41 fpPolicy txSigners1092.tfTxId 4 (txSigners1092.tfFields !! 4)
      txS2Base =
        emptyTx
          { inputs = [threadIn nameFV (stepDatum (some (Constr 0 [B txSigners1092.tfTxId, B txSigners1092.tfWitnessSetHash, I 1])))]
          , referenceInputs = f4Refs
          , outputs = [nextOut terminalHash nameFV (stepDatum (some (Constr 0 [B validVkeyHash, B txSigners1092.tfTxId, B txSigners1092.tfWitnessSetHash, B "", I 1])))]
          , signatories = [prover]
          }
      (txS2, runsS2) =
        mkSpendRun
          "fraud_proofs/missing_signature/step_02.main.spend"
          s2Params
          txS2Base
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, bodyOpening txSigners1092.tfCompactForced (mkF4Carr tx), I 1091]])

      -- step_04 Dir A (Accepted & ForcedTxValid): 318 address witnesses Tier-3, 32-item worst-case batch with 32 forged-sig Ed25519 checks!
      f7Dec = txWits318Decoys.tfFields !! 7
      f7DecLen = toInteger (BS.length f7Dec)
      hdr318 = toInteger (BS.length (arrayHeader 318))
      cp254 = walkCheckpoint txWits318Decoys.tfTxId 7 f7DecLen 318 254 (hdr318 + 254 * 103)
      cp286 = walkCheckpoint txWits318Decoys.tfTxId 7 f7DecLen 318 286 (hdr318 + 286 * 103)
      (f7DecRefs, mkF7DecCarr) = tier3FieldRefs 0x40 0x41 fpPolicy txWits318Decoys.tfTxId 7 f7Dec
      -- Scan self-loop (254 -> 286 = 32 Ed25519 checks on Tier-3 318 witnesses)
      txS4ScanBase =
        emptyTx
          { inputs = [threadIn nameFV (stepDatum (some (Constr 0 [B validVkeyHash, B txWits318Decoys.tfTxId, B txWits318Decoys.tfWitnessSetHash, B (walkDigest cp254), I 1])))]
          , referenceInputs = f7DecRefs
          , outputs = [nextOut ownScript nameFV (stepDatum (some (Constr 0 [B validVkeyHash, B txWits318Decoys.tfTxId, B txWits318Decoys.tfWitnessSetHash, B (walkDigest cp286), I 1])))]
          , signatories = [prover]
          }
      (txS4Scan, runsS4Scan) =
        mkSpendRun
          "fraud_proofs/missing_signature/step_04.main.spend"
          s4Params
          txS4ScanBase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, witnessOpening txWits318Decoys.tfCompactForced txWits318Decoys.tfWitnessSetData (mkF7DecCarr tx), some (B cp254)]])
      -- Finalize (286 -> 318 = 32 Ed25519 checks + co-executing fraud_proof.mint & computation_thread.mint!)
      (txS4Fin, runsS4Fin) =
        mkFinalRuns
          "fraud_proofs/missing_signature/step_04.main.spend"
          s4Params
          nameFV
          (Constr 0 [B validVkeyHash, B txWits318Decoys.tfTxId, B txWits318Decoys.tfWitnessSetHash, B (walkDigest cp286)])
          f7DecRefs
          Nothing
          (\tx -> Constr 1 [Constr 1 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), witnessOpening txWits318Decoys.tfCompactNormal txWits318Decoys.tfWitnessSetData (mkF7DecCarr tx), some (B cp286)]])

      -- Dir B forced_step (64-depth Branch MPF inline) + forced_signer (1,092 signers Tier-3) + forced_witness (318 witnesses Tier-3 + valid Ed25519 + mints)
      rReq = Constr requiredSignerUnsignedReasonTag [I 1091]
      (fRootB, fMemB) = forcedMembership64 172 fKey (forcedLeaf txSigners1092 (Just rReq))
      hdrFB = headerDataFor emptyRoot 0 fRootB 64 1_500 44 155_381
      nameFB = threadNameFor cat4 hdrFB
      txFSBase =
        emptyTx
          { inputs = [threadIn nameFB (stepDatum (some (I 1)))]
          , outputs = [nextOut nextHash nameFB (stepDatum (some (Constr 0 [B txSigners1092.tfTxId, B txSigners1092.tfWitnessSetHash, B fKeyBytes, I 1091])))]
          , signatories = [prover]
          }
      (txFS, runsFS) =
        mkSpendRun
          "fraud_proofs/missing_signature/forced_step.main.spend"
          [B nextHash, B (symbolBytes threadCs)]
          txFSBase
          (\_ -> Constr 1 [Constr 0 [I 0, I 0, hdrFB, fMemB]])

      txFSignBase =
        emptyTx
          { inputs = [threadIn nameFB (stepDatum (some (Constr 0 [B txSigners1092.tfTxId, B txSigners1092.tfWitnessSetHash, B fKeyBytes, I 1091])))]
          , referenceInputs = f4Refs
          , outputs = [nextOut nextHash nameFB (stepDatum (some (Constr 0 [B txSigners1092.tfTxId, B txSigners1092.tfWitnessSetHash, B fKeyBytes, I 1091, some (B validVkeyHash)])))]
          , signatories = [prover]
          }
      (txFSign, runsFSign) =
        mkSpendRun
          "fraud_proofs/missing_signature/forced_signer.main.spend"
          [B nextHash, B (symbolBytes threadCs), B fpPolicy]
          txFSignBase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, bodyOpening txSigners1092.tfCompactForced (mkF4Carr tx)]])

      (f7V317Refs, mkF7V317Carr) = tier3FieldRefs 0x40 0x41 fpPolicy txWits318ValidAt317.tfTxId 7 (txWits318ValidAt317.tfFields !! 7)
      fwParams = [B (symbolBytes roles.threadPolicy), B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B fpPolicy]
      (txFWit, runsFWit) =
        mkFinalRuns
          "fraud_proofs/missing_signature/forced_witness.main.spend"
          fwParams
          nameFB
          (Constr 0 [B txWits318ValidAt317.tfTxId, B txWits318ValidAt317.tfWitnessSetHash, B fKeyBytes, I 1091, some (B validVkeyHash)])
          f7V317Refs
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), some (witnessOpening txWits318ValidAt317.tfCompactForced txWits318ValidAt317.tfWitnessSetData (mkF7V317Carr tx)), I 317]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 Accepted 64-depth Branch MPF + mpf_chunked_verify" txS1Acc runsS1Acc
        , runMatrixCase fam "DirA" "step_01 Arm 3 ForcedTxValid 64-depth Branch MPF inline" txS1FV runsS1FV
        , runMatrixCase fam "DirA" "step_02 ForcedTxValid 1,092 required signers Tier-3" txS2 runsS2
        , runMatrixCase fam "DirA" "step_04 Scan 318 wits Tier-3 + 32 forged-sig Ed25519" txS4Scan runsS4Scan
        , runMatrixCase fam "DirA" "step_04 Finalize 318 wits Tier-3 + 32 Ed25519 + mints" txS4Fin runsS4Fin
        , runMatrixCase fam "DirB" "forced_step 64-depth Branch MPF inline" txFS runsFS
        , runMatrixCase fam "DirB" "forced_signer 1,092 required signers Tier-3" txFSign runsFSign
        , runMatrixCase fam "DirB" "forced_witness 318 wits Tier-3 + valid Ed25519 + mints" txFWit runsFWit
        ]

-- Family 18: invalid_signature ------------------------------------------------

family18InvalidSignature :: TestTree
family18InvalidSignature =
  let cat4 = [0, 0, 0, 7]
      fam = "18.invalid_signature"
      fKey = Constr 0 [B (bytes 32 0x73), I 13]
      fKeyBytes = serialise fKey
      state2 subj wsHash = Constr 0 [subj, B wsHash]
      s2Params = [B (symbolBytes roles.threadPolicy), B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B fpPolicy]
      (f7Refs, mkF7Carr) = tier3FieldRefs 0x40 0x41 fpPolicy txWits318ValidAt317.tfTxId 7 (txWits318ValidAt317.tfFields !! 7)

      (txS1Acc, runsS1Acc) =
        mkAccepted64StepRuns
          "fraud_proofs/invalid_signature/step_01.main.spend"
          (step1Params threadCs)
          cat4
          180
          txWits318ValidAt317
          none
          (const (state2 (acceptedSubject txWits318ValidAt317.tfTxId) txWits318ValidAt317.tfWitnessSetHash))
          (\incl -> Constr 1 [Constr 0 [acceptedSourceArg incl]])

      rSig = Constr 7 [I 317]
      (fRootB, fMemB) = forcedMembership64 181 fKey (forcedLeaf txWits318ValidAt317 (Just rSig))
      hdrFB = headerDataFor emptyRoot 0 fRootB 64 1_500 44 155_381
      nameFB = threadNameFor cat4 hdrFB
      subjB = forcedSubject txWits318ValidAt317.tfTxId fKeyBytes (Just rSig)
      txS1BBase =
        emptyTx
          { inputs = [threadIn nameFB (stepDatum none)]
          , outputs = [nextOut nextHash nameFB (stepDatum (some (state2 subjB txWits318ValidAt317.tfWitnessSetHash)))]
          , signatories = [prover]
          }
      (txS1B, runsS1B) =
        mkSpendRun
          "fraud_proofs/invalid_signature/step_01.main.spend"
          (step1Params threadCs)
          txS1BBase
          (\_ -> Constr 1 [Constr 0 [forcedSourceArg 0 0 hdrFB fMemB]])

      (txS2A, runsS2A) =
        mkFinalRuns
          "fraud_proofs/invalid_signature/step_02.main.spend"
          s2Params
          nameFB
          (state2 (acceptedSubject txWits318ValidAt317.tfTxId) txWits318ValidAt317.tfWitnessSetHash)
          f7Refs
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), witnessOpening txWits318ValidAt317.tfCompactNormal txWits318ValidAt317.tfWitnessSetData (mkF7Carr tx), I 316]])

      (txS2B, runsS2B) =
        mkFinalRuns
          "fraud_proofs/invalid_signature/step_02.main.spend"
          s2Params
          nameFB
          (state2 subjB txWits318ValidAt317.tfWitnessSetHash)
          f7Refs
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), witnessOpening txWits318ValidAt317.tfCompactForced txWits318ValidAt317.tfWitnessSetData (mkF7Carr tx), I 317]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 Accepted 64-depth Branch MPF + mpf_chunked_verify" txS1Acc runsS1Acc
        , runMatrixCase fam "DirB" "step_01 Forced 64-depth Branch MPF inline" txS1B runsS1B
        , runMatrixCase fam "DirA" "step_02 318 wits Tier-3 bad Ed25519 + mints" txS2A runsS2A
        , runMatrixCase fam "DirB" "step_02 318 wits Tier-3 valid Ed25519 + mints" txS2B runsS2B
        ]

-- Family 19: signer_witness_scan ----------------------------------------------

family19SignerWitnessScan :: TestTree
family19SignerWitnessScan =
  let fam = "19.signer_witness_scan"
      name = BS.pack [0, 0, 0, 29] <> hash28 0x5a
      scanParams = [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
      termParams = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy)]
      scanSt subj wsHash cred cpH = Constr 0 [subj, B wsHash, B cred, B cpH]
      verdSt subj req pres = Constr 0 [subj, boolD req, boolD pres]
      hdr318 = toInteger (BS.length (arrayHeader 318))

      -- (1) Non-matching keyhash fast path (318 ascending witnesses Tier-3, 32-item batch 254 -> 286)
      f7Asc = txWits318Asc.tfFields !! 7
      f7AscLen = toInteger (BS.length f7Asc)
      cpAsc254 = walkCheckpoint txWits318Asc.tfTxId 7 f7AscLen 318 254 (hdr318 + 254 * 103)
      cpAsc286 = walkCheckpoint txWits318Asc.tfTxId 7 f7AscLen 318 286 (hdr318 + 286 * 103)
      (f7AscRefs, mkF7AscCarr) = tier3FieldRefs 0x40 0x41 fpPolicy txWits318Asc.tfTxId 7 f7Asc
      accAsc = acceptedSubject txWits318Asc.tfTxId
      txFastBase =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (scanSt accAsc txWits318Asc.tfWitnessSetHash kMissing318 (walkDigest cpAsc254))))]
          , referenceInputs = f7AscRefs
          , outputs = [nextOut ownScript name (stepDatum (some (scanSt accAsc txWits318Asc.tfWitnessSetHash kMissing318 (walkDigest cpAsc286))))]
          , signatories = [prover]
          }
      (txFast, runsFast) =
        mkSpendRun
          "fraud_proofs/signer_witness_scan/scan.main.spend"
          scanParams
          txFastBase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, witnessOpening txWits318Asc.tfCompactNormal txWits318Asc.tfWitnessSetData (mkF7AscCarr tx), some (B cpAsc254)]])

      -- (2) Matching-keyhash forged-sig worst case (32 Ed25519 verifications in 1 batch!)
      f7Dec = txWits318Decoys.tfFields !! 7
      f7DecLen = toInteger (BS.length f7Dec)
      cpDec254 = walkCheckpoint txWits318Decoys.tfTxId 7 f7DecLen 318 254 (hdr318 + 254 * 103)
      cpDec286 = walkCheckpoint txWits318Decoys.tfTxId 7 f7DecLen 318 286 (hdr318 + 286 * 103)
      (f7DecRefs, mkF7DecCarr) = tier3FieldRefs 0x40 0x41 fpPolicy txWits318Decoys.tfTxId 7 f7Dec
      accDec = acceptedSubject txWits318Decoys.tfTxId
      txEdBase =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (scanSt accDec txWits318Decoys.tfWitnessSetHash validVkeyHash (walkDigest cpDec254))))]
          , referenceInputs = f7DecRefs
          , outputs = [nextOut ownScript name (stepDatum (some (scanSt accDec txWits318Decoys.tfWitnessSetHash validVkeyHash (walkDigest cpDec286))))]
          , signatories = [prover]
          }
      (txEd, runsEd) =
        mkSpendRun
          "fraud_proofs/signer_witness_scan/scan.main.spend"
          scanParams
          txEdBase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, witnessOpening txWits318Decoys.tfCompactNormal txWits318Decoys.tfWitnessSetData (mkF7DecCarr tx), some (B cpDec254)]])

      -- (3) Dir B: 31 matching-keyhash bad-sig decoys + 32nd valid Ed25519 at index 317 -> terminal (present=True)
      f7V317 = txWits318ValidAt317.tfFields !! 7
      f7V317Len = toInteger (BS.length f7V317)
      cpV286 = walkCheckpoint txWits318ValidAt317.tfTxId 7 f7V317Len 318 286 (hdr318 + 286 * 103)
      (f7VRefs, mkF7VCarr) = tier3FieldRefs 0x40 0x41 fpPolicy txWits318ValidAt317.tfTxId 7 f7V317
      forSubB = forcedSubject txWits318ValidAt317.tfTxId "\x81" (Just (Constr 29 [I 0]))
      txDirBBase =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (scanSt forSubB txWits318ValidAt317.tfWitnessSetHash validVkeyHash (walkDigest cpV286))))]
          , referenceInputs = f7VRefs
          , outputs = [nextOut terminalHash name (stepDatum (some (verdSt forSubB True True)))]
          , signatories = [prover]
          }
      (txDirB, runsDirB) =
        mkSpendRun
          "fraud_proofs/signer_witness_scan/scan.main.spend"
          scanParams
          txDirBBase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, witnessOpening txWits318ValidAt317.tfCompactForced txWits318ValidAt317.tfWitnessSetData (mkF7VCarr tx), some (B cpV286)]])

      -- (4) terminal (Dir A & Dir B + co-executing mints)
      (txTermA, runsTermA) =
        mkFinalRuns
          "fraud_proofs/signer_witness_scan/terminal.main.spend"
          termParams
          name
          (verdSt accDec True False)
          []
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]])
      (txTermB, runsTermB) =
        mkFinalRuns
          "fraud_proofs/signer_witness_scan/terminal.main.spend"
          termParams
          name
          (verdSt forSubB True True)
          []
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "scan 318 wits Tier-3 batch-32 non-matching keyhash" txFast runsFast
        , runMatrixCase fam "DirA" "scan 318 wits Tier-3 batch-32 matching-keyhash 32 Ed25519" txEd runsEd
        , runMatrixCase fam "DirB" "scan 318 wits Tier-3 batch-32 31 decoys + 32nd valid Ed25519" txDirB runsDirB
        , runMatrixCase fam "DirA" "terminal Finalize + mints" txTermA runsTermA
        , runMatrixCase fam "DirB" "terminal Finalize + mints" txTermB runsTermB
        ]

-- Family 20: spend_input_signer_missing ---------------------------------------

family20SpendInputSignerMissing :: TestTree
family20SpendInputSignerMissing =
  let cat4 = [0, 0, 0, 23]
      fam = "20.spend_input_signer_missing"
      fKey = Constr 0 [B (bytes 32 0x74), I 18]
      fKeyBytes = serialise fKey
      pendingSt subj idx ws = Constr 0 [subj, I idx, B ws]
      stagedSt subj idx ws sIdx = Constr 1 [subj, I idx, B ws, I sIdx]
      boundSt subj idx prior ws = Constr 0 [subj, I idx, B prior, B ws]
      preParams = [B nextHash, B (symbolBytes threadCs)]
      s2Params = [B scanHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy]
      accSub = acceptedSubject tx819Interleaved.tfTxId
      r23 = Constr 23 [I 818]
      forSub = forcedSubject tx819Interleaved.tfTxId fKeyBytes (Just r23)

      -- step_01 Accepted (64-depth Branch MPF + mpf_chunked_verify)
      (txS1Acc, runsS1Acc) =
        mkAccepted64StepRuns
          "fraud_proofs/spend_input_signer_missing/step_01.main.spend"
          (step1Params threadCs)
          cat4
          200
          tx819Interleaved
          none
          (const (pendingSt accSub 818 tx819Interleaved.tfWitnessSetHash))
          (\incl -> Constr 1 [Constr 0 [acceptedSourceArg incl, I 818]])

      -- step_01_pre_state Arms 1 & 2 (64-depth Branch MPF + mpf_chunked_verify, Dir A & Dir B)
      (descBytes, _) = descriptorCborFor 1636 payKeyHashProt Nothing
      inpKey818 = inputs819 !! 818
      utxoNeighs = mkBranch64Neighbors 201
      priorRoot64 = mkBranch64Root inpKey818 descBytes utxoNeighs
      evKeyA = Constr 2 [B tx819Interleaved.tfTxId]
      evValA = Constr 0 [I 42, Constr 2 []]
      stepValA = Constr 0 [I 1, I 42, evKeyA, Constr 2 [], B priorRoot64, B (bytes 32 0xbb), I 0, I 0]
      evNeighsA = mkBranch64Neighbors 202
      stNeighsA = mkBranch64Neighbors 203
      evPhasA = mkBranch64Root (serialise evKeyA) (serialise evValA) evNeighsA
      stPhasA = mkBranch64Root (serialise (I 42)) (serialise stepValA) stNeighsA
      hdrA64 = mkTraceHeader64 emptyRoot 0 evPhasA stPhasA
      nameA64 = threadNameFor cat4 hdrA64

      (evRefsA, mkEvIdxsA) = mpfChunkRefIns 0x71 evNeighsA
      txPreStageBase =
        emptyTx
          { inputs = [threadIn nameA64 (stepDatum (some (pendingSt accSub 818 tx819Interleaved.tfWitnessSetHash)))]
          , referenceInputs = evRefsA
          , outputs = [nextOut ownScript nameA64 (stepDatum (some (stagedSt accSub 818 tx819Interleaved.tfWitnessSetHash 42)))]
          , signatories = [prover]
          }
      evIdxsA = mkEvIdxsA txPreStageBase
      evClaimA = Constr 0 [Constr 0 [], B evPhasA, B (serialise evKeyA), B (blake256 (serialise evValA)), List evIdxsA]
      (txPreStage, runsPreStage) =
        mkChunkedStepRuns
          "fraud_proofs/spend_input_signer_missing/step_01_pre_state.main.spend"
          preParams
          txPreStageBase
          evClaimA
          (\_ -> Constr 1 [Constr 1 [I 0, I 0, hdrA64, Constr 0 [B evPhasA, evKeyA, evValA, Constr 1 [Constr 0 [List evIdxsA]]]]])

      (stRefsA, mkStIdxsA) = mpfChunkRefIns 0x72 stNeighsA
      txPreFinBase =
        emptyTx
          { inputs = [threadIn nameA64 (stepDatum (some (stagedSt accSub 818 tx819Interleaved.tfWitnessSetHash 42)))]
          , referenceInputs = stRefsA
          , outputs = [nextOut nextHash nameA64 (stepDatum (some (boundSt accSub 818 priorRoot64 tx819Interleaved.tfWitnessSetHash)))]
          , signatories = [prover]
          }
      stIdxsA = mkStIdxsA txPreFinBase
      stClaimA = Constr 0 [Constr 0 [], B stPhasA, B (serialise (I 42)), B (blake256 (serialise stepValA)), List stIdxsA]
      (txPreFin, runsPreFin) =
        mkChunkedStepRuns
          "fraud_proofs/spend_input_signer_missing/step_01_pre_state.main.spend"
          preParams
          txPreFinBase
          stClaimA
          (\_ -> Constr 1 [Constr 2 [I 0, I 0, hdrA64, Constr 0 [B stPhasA, I 42, stepValA, Constr 1 [Constr 0 [List stIdxsA]]]]])

      -- step_02 Dir A & Dir B: 819 spend inputs Tier-3 + 64-depth Branch MPF via mpf_chunked_verify -> signer_witness_scan
      (f0Refs, mkF0Carr) = tier3FieldRefs 0x40 0x41 fpPolicy tx819Interleaved.tfTxId 0 (tx819Interleaved.tfFields !! 0)
      (utxoRefs, mkUtxoIdxs) = mpfChunkRefIns 0x73 utxoNeighs
      mkStep02 subj compact =
        let baseTx =
              emptyTx
                { inputs = [threadIn nameA64 (stepDatum (some (boundSt subj 818 priorRoot64 tx819Interleaved.tfWitnessSetHash)))]
                , referenceInputs = f0Refs <> utxoRefs
                , outputs = [nextOut scanHash nameA64 (stepDatum (some (Constr 0 [subj, B tx819Interleaved.tfWitnessSetHash, B payKeyHashProt, B ""])))]
                , signatories = [prover]
                }
            uIdxs = mkUtxoIdxs baseTx
            uClaim = Constr 0 [Constr 0 [], B priorRoot64, B inpKey818, B (blake256 descBytes), List uIdxs]
         in mkChunkedStepRuns
              "fraud_proofs/spend_input_signer_missing/step_02.main.spend"
              s2Params
              baseTx
              uClaim
              (\tx -> Constr 1 [Constr 0 [I 0, I 0, bodyOpening compact (mkF0Carr tx), B descBytes, Constr 1 [Constr 0 [List uIdxs]]]])
      (txS2A, runsS2A) = mkStep02 accSub tx819Interleaved.tfCompactNormal
      (txS2B, runsS2B) = mkStep02 forSub tx819Interleaved.tfCompactForced
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 Accepted 64-depth Branch MPF + mpf_chunked_verify" txS1Acc runsS1Acc
        , runMatrixCase fam "DirA" "step_01_pre_state Arm 1 StageEvent 64-depth + mpf_chunked_verify" txPreStage runsPreStage
        , runMatrixCase fam "DirA" "step_01_pre_state Arm 2 FinishStep 64-depth + mpf_chunked_verify" txPreFin runsPreFin
        , runMatrixCase fam "DirA" "step_02 819 spend inputs Tier-3 + 64-depth MPF + mpf_chunked_verify" txS2A runsS2A
        , runMatrixCase fam "DirB" "step_02 819 spend inputs Tier-3 + 64-depth MPF + mpf_chunked_verify" txS2B runsS2B
        ]

-- Family 21: protected_output_signer_missing ----------------------------------

family21ProtectedOutputSignerMissing :: TestTree
family21ProtectedOutputSignerMissing =
  let cat4 = [0, 0, 0, 29]
      fam = "21.protected_output_signer_missing"
      fKey = Constr 0 [B (bytes 32 0x74), I 17]
      fKeyBytes = serialise fKey
      s2State subj idx ws = Constr 0 [Constr 0 [subj, I idx], B ws]
      scanOut subj ws = Constr 0 [subj, B ws, B payKeyHashProt, B ""]
      s2Params = [B scanHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy, B grammarPolicy]
      accSub = acceptedSubject txOut2x16k.tfTxId
      r29 = Constr 29 [I 1]
      forSub = forcedSubject txOut2x16k.tfTxId fKeyBytes (Just r29)

      -- step_01 Accepted (64-depth Branch MPF + mpf_chunked_verify)
      (txS1Acc, runsS1Acc) =
        mkAccepted64StepRuns
          "fraud_proofs/protected_output_signer_missing/step_01.main.spend"
          (step1Params threadCs)
          cat4
          210
          txOut2x16k
          none
          (const (s2State accSub 1 txOut2x16k.tfWitnessSetHash))
          (\incl -> Constr 1 [Constr 0 [acceptedSourceArg incl, I 1]])

      -- step_01 Forced Dir B (64-depth Branch MPF inline)
      (fRootB, fMemB) = forcedMembership64 211 fKey (forcedLeaf txOut2x16k (Just r29))
      hdrFB = headerDataFor emptyRoot 0 fRootB 64 1_500 44 155_381
      nameFB = threadNameFor cat4 hdrFB
      txS1BBase =
        emptyTx
          { inputs = [threadIn nameFB (stepDatum none)]
          , outputs = [nextOut nextHash nameFB (stepDatum (some (s2State forSub 1 txOut2x16k.tfWitnessSetHash)))]
          , signatories = [prover]
          }
      (txS1B, runsS1B) =
        mkSpendRun
          "fraud_proofs/protected_output_signer_missing/step_01.main.spend"
          (step1Params threadCs)
          txS1BBase
          (\_ -> Constr 1 [Constr 0 [forcedSourceArg 0 0 hdrFB fMemB, I 1]])

      -- step_02 Dir A & Dir B: 16,366 B / 1,200-asset output at index 1 in 32,739 B Tier-3 field 2 + FieldGrammarCertificate!
      (f2Refs, mkF2Carr) = tier3FieldRefs 0x40 0x41 fpPolicy txOut2x16k.tfTxId 2 (txOut2x16k.tfFields !! 2)
      gramIn = TxInInfo grammarRef (grammarCertOut txOut2x16k.tfTxId 2 [output16kMultiAsset, output16kMultiAsset])
      mkStep02 subj compact =
        let baseTx =
              emptyTx
                { inputs = [threadIn nameFB (stepDatum (some (s2State subj 1 txOut2x16k.tfWitnessSetHash)))]
                , referenceInputs = f2Refs <> [gramIn]
                , outputs = [nextOut scanHash nameFB (stepDatum (some (scanOut subj txOut2x16k.tfWitnessSetHash)))]
                , signatories = [prover]
                }
         in mkSpendRun
              "fraud_proofs/protected_output_signer_missing/step_02.main.spend"
              s2Params
              baseTx
              (\tx -> Constr 1 [Constr 0 [I 0, I 0, bodyOpening compact (mkF2Carr tx), boolD False, some (I (refAtIdx tx grammarRef))]])
      (txS2A, runsS2A) = mkStep02 accSub txOut2x16k.tfCompactNormal
      (txS2B, runsS2B) = mkStep02 forSub txOut2x16k.tfCompactForced
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 Accepted 64-depth Branch MPF + mpf_chunked_verify" txS1Acc runsS1Acc
        , runMatrixCase fam "DirB" "step_01 Forced 64-depth Branch MPF inline" txS1B runsS1B
        , runMatrixCase fam "DirA" "step_02 16,366 B / 1,200-asset output Tier-3 + grammar cert" txS2A runsS2A
        , runMatrixCase fam "DirB" "step_02 16,366 B / 1,200-asset output Tier-3 + grammar cert" txS2B runsS2B
        ]

-- Family 22: input_set_uniqueness ---------------------------------------------

family22InputSetUniqueness :: TestTree
family22InputSetUniqueness =
  let cat4 = [0, 0, 0, 0x2d]
      fam = "22.input_set_uniqueness"
      fKey = Constr 0 [B (bytes 32 0x74), I 12]
      fKeyBytes = serialise fKey
      s1Params = [B nextHash, B scanHash, B (symbolBytes threadCs), B hubHash]
      s2Params = step2FinalParams roles
      s3Params = [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
      dupR f1 i1 f2 i2 = Constr duplicateInputReasonTag [I f1, I i1, I f2, I i2]
      boundD subj f1 i1 f2 i2 = Constr 0 [subj, I f1, I i1, I f2, I i2]
      encDefBytes bs = cborBytesM bs
      encForcedSubj tid srcKey r = "\x86\x01\x01\x01\x58\x20" <> tid <> encDefBytes srcKey <> "\x81" <> serialise r
      cpHash tid srcKey f1 i1 f2 i2 sc rc scur rcur prev nxt =
        blake256 $
          checkpointDomain
            <> encForcedSubj tid srcKey (dupR f1 i1 f2 i2)
            <> serialise (I f1)
            <> serialise (I i1)
            <> serialise (I f2)
            <> serialise (I i2)
            <> serialise (I sc)
            <> serialise (I rc)
            <> serialise (I scur)
            <> serialise (I rcur)
            <> encDefBytes prev
            <> encDefBytes nxt
      scanSt subj tid srcKey f1 i1 f2 i2 sc rc scur rcur prev nxt =
        Constr 0 [boundD subj f1 i1 f2 i2, I sc, I rc, I scur, I rcur, B prev, B nxt, B (cpHash tid srcKey f1 i1 f2 i2 sc rc scur rcur prev nxt)]

      -- step_01 Accepted (64-depth Branch MPF + mpf_chunked_verify)
      (txS1Acc, runsS1Acc) =
        mkAccepted64StepRuns
          "fraud_proofs/input_set_uniqueness/step_01.main.spend"
          s1Params
          cat4
          220
          tx819Overlap
          none
          (const (Constr 0 [B tx819Overlap.tfTxId]))
          (\incl -> Constr 1 [Constr 0 [acceptedSourceArg incl]])

      -- step_01 ForcedTxValid Dir A (64-depth Branch MPF inline -> step_02 [txId, 1])
      (fRootV, fMemV) = forcedMembership64 221 fKey (forcedLeaf tx819Overlap Nothing)
      hdrFV = headerDataFor emptyRoot 0 fRootV 64 1_500 44 155_381
      nameFV = threadNameFor cat4 hdrFV
      txS1FVBase =
        emptyTx
          { inputs = [threadIn nameFV (stepDatum none)]
          , outputs = [nextOut nextHash nameFV (stepDatum (some (Constr 0 [B tx819Overlap.tfTxId, I 1])))]
          , signatories = [prover]
          }
      (txS1FV, runsS1FV) =
        mkSpendRun
          "fraud_proofs/input_set_uniqueness/step_01.main.spend"
          s1Params
          txS1FVBase
          (\_ -> Constr 1 [Constr 0 [forcedSourceArg 0 0 hdrFV fMemV]])

      -- step_02 Dir A ForcedTxValid: SpendReferenceOverlap opening BOTH 819 spend + 819 ref Tier-3 simultaneously + mints!
      (ovF0Refs, mkOvF0Carr) = tier3FieldRefs 0x40 0x41 fpPolicy tx819Overlap.tfTxId 0 (tx819Overlap.tfFields !! 0)
      (ovF1Refs, mkOvF1Carr) = tier3FieldRefs 0x42 0x43 fpPolicy tx819Overlap.tfTxId 1 (tx819Overlap.tfFields !! 1)
      (txS2FVA, runsS2FVA) =
        mkFinalRuns
          "fraud_proofs/input_set_uniqueness/step_02.main.spend"
          s2Params
          nameFV
          (Constr 0 [B tx819Overlap.tfTxId, I 1])
          (ovF0Refs <> ovF1Refs)
          Nothing
          (\tx -> Constr 1 [Constr 2 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), I 818, I 818, B tx819Overlap.tfCompactForced, mkOvF0Carr tx, mkOvF1Carr tx]])

      -- step_03 Dir B: count authentication on BOTH 819 spend + 819 ref Tier-3 simultaneously
      (inF0Refs, mkInF0Carr) = tier3FieldRefs 0x40 0x41 fpPolicy tx819Interleaved.tfTxId 0 (tx819Interleaved.tfFields !! 0)
      (inF1Refs, mkInF1Carr) = tier3FieldRefs 0x42 0x43 fpPolicy tx819Interleaved.tfTxId 1 (tx819Interleaved.tfFields !! 1)
      subjB = forcedSubject tx819Interleaved.tfTxId fKeyBytes (Just (dupR 0 818 1 818))
      txS3Base =
        emptyTx
          { inputs = [threadIn nameFV (stepDatum (some (Constr 0 [boundD subjB 0 818 1 818])))]
          , referenceInputs = inF0Refs <> inF1Refs
          , outputs = [nextOut terminalHash nameFV (stepDatum (some (scanSt subjB tx819Interleaved.tfTxId fKeyBytes 0 818 1 818 819 819 0 0 "" terminalHash)))]
          , signatories = [prover]
          }
      (txS3, runsS3) =
        mkSpendRun
          "fraud_proofs/input_set_uniqueness/step_03.main.spend"
          s3Params
          txS3Base
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, B tx819Interleaved.tfCompactForced, mkInF0Carr tx, mkInF1Carr tx]])

      -- step_04 Dir B Arm 0 Advance: 32-item merge batch straddling Tier-3 chunk boundary (370 -> 386) on BOTH 819-input fields!
      st4AdvIn = scanSt subjB tx819Interleaved.tfTxId fKeyBytes 0 818 1 818 819 819 370 370 (inputItem (bytes 32 0x11) 739) ownScript
      st4AdvOut = scanSt subjB tx819Interleaved.tfTxId fKeyBytes 0 818 1 818 819 819 386 386 (inputItem (bytes 32 0x11) 771) ownScript
      txS4AdvBase =
        emptyTx
          { inputs = [threadIn nameFV (stepDatum (some st4AdvIn))]
          , referenceInputs = inF0Refs <> inF1Refs
          , outputs = [nextOut ownScript nameFV (stepDatum (some st4AdvOut))]
          , signatories = [prover]
          }
      (txS4Adv, runsS4Adv) =
        mkSpendRun
          "fraud_proofs/input_set_uniqueness/step_04.main.spend"
          s2Params
          txS4AdvBase
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, B tx819Interleaved.tfCompactForced, mkInF0Carr tx, mkInF1Carr tx]])

      -- step_04 Dir B Arm 2 ItemDistinct: O(1) distinct proof on BOTH 819-input Tier-3 fields + mints!
      st4DistIn = scanSt subjB tx819Interleaved.tfTxId fKeyBytes 0 818 1 818 819 819 0 0 "" ownScript
      (txS4Dist, runsS4Dist) =
        mkFinalRuns
          "fraud_proofs/input_set_uniqueness/step_04.main.spend"
          s2Params
          nameFV
          st4DistIn
          (inF0Refs <> inF1Refs)
          Nothing
          (\tx -> Constr 1 [Constr 2 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), B tx819Interleaved.tfCompactForced, mkInF0Carr tx, mkInF1Carr tx]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 Accepted 64-depth Branch MPF + mpf_chunked_verify" txS1Acc runsS1Acc
        , runMatrixCase fam "DirA" "step_01 ForcedTxValid 64-depth Branch MPF inline" txS1FV runsS1FV
        , runMatrixCase fam "DirA" "step_02 ForcedTxValid Overlap 819+819 Tier-3 + mints" txS2FVA runsS2FVA
        , runMatrixCase fam "DirB" "step_03 819 spend + 819 ref Tier-3 count auth" txS3 runsS3
        , runMatrixCase fam "DirB" "step_04 Arm 0 Advance 32-item merge straddling 819+819 Tier-3" txS4Adv runsS4Adv
        , runMatrixCase fam "DirB" "step_04 Arm 2 ItemDistinct O(1) 819+819 Tier-3 + mints" txS4Dist runsS4Dist
        ]

-- Family 23: double_spend -----------------------------------------------------

family23DoubleSpend :: TestTree
family23DoubleSpend =
  let cat4 = [0, 0, 0, 1]
      fam = "23.double_spend"
      natParams = [B nextHash, B (symbolBytes threadCs), B hubHash]
      s3Params = [B nextHash, B (symbolBytes threadCs), B fpPolicy]
      s4Params = [B (symbolBytes roles.threadPolicy), B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B fpPolicy]

      -- step_01 & step_02 (64-depth Branch MPF + mpf_chunked_verify)
      (txS1, runsS1) =
        mkAccepted64StepRuns
          "fraud_proofs/double_spend/step_01.main.spend"
          natParams
          cat4
          230
          txDS1
          none
          (const (Constr 0 [B txDS1.tfTxId]))
          (\incl -> Constr 1 [incl])
      (txS2, runsS2) =
        mkAccepted64StepRuns
          "fraud_proofs/double_spend/step_02.main.spend"
          natParams
          cat4
          231
          txDS2
          (some (Constr 0 [B txDS1.tfTxId]))
          (const (Constr 0 [B txDS1.tfTxId, B txDS2.tfTxId]))
          (\incl -> Constr 1 [incl])

      -- step_03 (819 spend inputs Tier-3, index 818)
      name = BS.pack cat4 <> hash28 0x5a
      (ds1Refs, mkDs1Carr) = tier3FieldRefs 0x40 0x41 fpPolicy txDS1.tfTxId 0 (txDS1.tfFields !! 0)
      txS3Base =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (Constr 0 [B txDS1.tfTxId, B txDS2.tfTxId])))]
          , referenceInputs = ds1Refs
          , outputs = [nextOut nextHash name (stepDatum (some (Constr 0 [B txDS2.tfTxId, Constr 0 [B sharedDsTxId, I 3]])))]
          , signatories = [prover]
          }
      (txS3, runsS3) =
        mkSpendRun
          "fraud_proofs/double_spend/step_03.main.spend"
          s3Params
          txS3Base
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, bodyOpening txDS1.tfCompactNormal (mkDs1Carr tx), I 818]])

      -- step_04 (819 spend inputs Tier-3, index 818 + co-executing mints)
      (ds2Refs, mkDs2Carr) = tier3FieldRefs 0x40 0x41 fpPolicy txDS2.tfTxId 0 (txDS2.tfFields !! 0)
      (txS4, runsS4) =
        mkFinalRuns
          "fraud_proofs/double_spend/step_04.main.spend"
          s4Params
          name
          (Constr 0 [B txDS2.tfTxId, Constr 0 [B sharedDsTxId, I 3]])
          ds2Refs
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), bodyOpening txDS2.tfCompactNormal (mkDs2Carr tx), I 818]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 64-depth Branch MPF + mpf_chunked_verify" txS1 runsS1
        , runMatrixCase fam "DirA" "step_02 64-depth Branch MPF + mpf_chunked_verify" txS2 runsS2
        , runMatrixCase fam "DirA" "step_03 819 spend inputs Tier-3 index 818" txS3 runsS3
        , runMatrixCase fam "DirA" "step_04 819 spend inputs Tier-3 index 818 + mints" txS4 runsS4
        ]

-- Families 24 & 25: input_no_idx & reference_input_no_idx ---------------------

mkInputNoIdxFamily :: String -> Text -> Int -> Integer -> TxFixture -> TestTree
mkInputNoIdxFamily fam prefix seed fieldIdx txDisp =
  let cat4 = [0, 0, 0, if fieldIdx == 0 then 2 else 3]
      natParams = [B nextHash, B (symbolBytes threadCs), B hubHash]
      s2Params = [B nextHash, B (symbolBytes threadCs), B fpPolicy]
      s4Params = [B (symbolBytes roles.threadPolicy), B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B fpPolicy, B grammarPolicy]
      name = BS.pack cat4 <> hash28 0x5a

      (txS1, runsS1) =
        mkAccepted64StepRuns
          (prefix <> "/step_01.main.spend")
          natParams
          cat4
          seed
          txDisp
          none
          (const (Constr 0 [B txDisp.tfTxId]))
          (\incl -> Constr 1 [incl])

      (fRefs, mkFCarr) = tier3FieldRefs 0x40 0x41 fpPolicy txDisp.tfTxId fieldIdx (txDisp.tfFields !! fromInteger fieldIdx)
      txS2Base =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (Constr 0 [B txDisp.tfTxId])))]
          , referenceInputs = fRefs
          , outputs = [nextOut nextHash name (stepDatum (some (Constr 0 [B txOut2x16k.tfTxId, I 7])))]
          , signatories = [prover]
          }
      (txS2, runsS2) =
        mkSpendRun
          (prefix <> "/step_02.main.spend")
          s2Params
          txS2Base
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, bodyOpening txDisp.tfCompactNormal (mkFCarr tx), I 818]])

      (txS3, runsS3) =
        mkAccepted64StepRuns
          (prefix <> "/step_03.main.spend")
          natParams
          cat4
          (seed + 1)
          txOut2x16k
          (some (Constr 0 [B txOut2x16k.tfTxId, I 7]))
          (const (Constr 0 [B txOut2x16k.tfTxId, I 7]))
          (\incl -> Constr 1 [incl])

      (outRefs, mkOutCarr) = tier3FieldRefs 0x40 0x41 fpPolicy txOut2x16k.tfTxId 2 (txOut2x16k.tfFields !! 2)
      gramIn = TxInInfo grammarRef (grammarCertOut txOut2x16k.tfTxId 2 [output16kMultiAsset, output16kMultiAsset])
      (txS4, runsS4) =
        mkFinalRuns
          (prefix <> "/step_04.main.spend")
          s4Params
          name
          (Constr 0 [B txOut2x16k.tfTxId, I 7])
          (outRefs <> [gramIn])
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), bodyOpening txOut2x16k.tfCompactNormal (mkOutCarr tx), some (I (refAtIdx tx grammarRef))]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 64-depth Branch MPF + mpf_chunked_verify" txS1 runsS1
        , runMatrixCase fam "DirA" "step_02 819 inputs Tier-3 index 818" txS2 runsS2
        , runMatrixCase fam "DirA" "step_03 64-depth Branch MPF + mpf_chunked_verify" txS3 runsS3
        , runMatrixCase fam "DirA" "step_04 32,739 B outputs Tier-3 + grammar cert + mints" txS4 runsS4
        ]

family24InputNoIdx :: TestTree
family24InputNoIdx = mkInputNoIdxFamily "24.input_no_idx" "fraud_proofs/input_no_idx" 240 0 txNoIdxSpend

family25ReferenceInputNoIdx :: TestTree
family25ReferenceInputNoIdx = mkInputNoIdxFamily "25.reference_input_no_idx" "fraud_proofs/reference_input_no_idx" 250 1 txNoIdxRef

-- Families 26 & 27: no_input & no_reference_input -----------------------------

mkInputExistenceFamily :: String -> Text -> Int -> Integer -> TestTree
mkInputExistenceFamily fam prefix seed fieldIdx =
  let cat4 = [0, 0, 0, if fieldIdx == 0 then 0x28 else 0x29]
      otherField = 1 - fieldIdx
      fKey = Constr 0 [B (bytes 32 0x74), I 9]
      fKeyBytes = serialise fKey
      compactViewD tf mVal = Constr 0 [tf.tfBodyData, B tf.tfWitnessSetHash, maybe none (some . I) mVal]
      srcStateD subj hdr tf mVal = Constr 0 [subj, hdr, compactViewD tf mVal]
      selStateD subj hdr tf mVal sk idx selOpt clmOpt sIdx =
        Constr 0 [subj, hdr, compactViewD tf mVal, I sk, I idx, selOpt, clmOpt, I sIdx]
      ledStateD subj tf mVal mm sk idx selOpt clmOpt preR =
        Constr 0 [subj, compactViewD tf mVal, Constr 0 [boolD mm], I sk, I idx, selOpt, clmOpt, B preR]
      obsOutIdx = if fieldIdx == 0 then 1636 else 1637
      othOutIdx = if fieldIdx == 0 then 1637 else 1636
      obsInpData = Constr 0 [B (bytes 32 0x11), I obsOutIdx]
      othInpData = Constr 0 [B (bytes 32 0x11), I othOutIdx]
      obsKeyBytes = inputItem (bytes 32 0x11) obsOutIdx
      accSub = acceptedSubject tx819Interleaved.tfTxId
      rNotFound = Constr inputNotFoundReasonTag [I fieldIdx, I 818]
      rCrossNotFound = Constr inputNotFoundReasonTag [I otherField, I 818]
      forSubSame = forcedSubject tx819Interleaved.tfTxId fKeyBytes (Just rNotFound)
      forSubCross = forcedSubject tx819Interleaved.tfTxId fKeyBytes (Just rCrossNotFound)
      s2Params = [B nextHash, B (symbolBytes threadCs), B fpPolicy]
      s3Params = [B nextHash, B (symbolBytes threadCs)]
      s4Params = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy)]

      -- step_01 Accepted (64-depth Branch MPF + mpf_chunked_verify)
      (txS1Acc, runsS1Acc) =
        mkAccepted64StepRuns
          (prefix <> "/step_01.main.spend")
          (step1Params threadCs)
          cat4
          seed
          tx819Interleaved
          none
          (\hdr -> srcStateD accSub hdr tx819Interleaved (Just 0))
          (\incl -> Constr 1 [Constr 0 [acceptedSourceArg incl]])

      -- step_02 Dir B cross-field: BOTH 819 spend + 819 ref Tier-3 + 64-depth event MPF via mpf_chunked_verify!
      evKeyF = Constr 1 [fKey]
      evValF = Constr 0 [I 27, Constr 1 []]
      evNeighs = mkBranch64Neighbors (seed + 1)
      evPhas = mkBranch64Root (serialise evKeyF) (serialise evValF) evNeighs
      absNeighs = mkBranch64Neighbors (seed + 2)
      absRoot64 = mkBranch64AbsentRoot obsKeyBytes absNeighs
      presNeighs = mkBranch64Neighbors (seed + 3)
      presVal = "\xd8\x79\x80"
      presRoot64 = mkBranch64Root obsKeyBytes presVal presNeighs
      stepValF = Constr 0 [I 1, I 27, evKeyF, Constr 1 [], B absRoot64, B (bytes 32 0xbb), I 0, I 0]
      stNeighs = mkBranch64Neighbors (seed + 4)
      stPhas = mkBranch64Root (serialise (I 27)) (serialise stepValF) stNeighs
      hdrF = mkTraceHeader64 (countedRoot 1 (bytes 32 0x70) 64) 64 evPhas stPhas
      nameF = threadNameFor cat4 hdrF

      (f0Refs, mkF0Carr) = tier3FieldRefs 0x40 0x41 fpPolicy tx819Interleaved.tfTxId 0 (tx819Interleaved.tfFields !! 0)
      (f1Refs, mkF1Carr) = tier3FieldRefs 0x42 0x43 fpPolicy tx819Interleaved.tfTxId 1 (tx819Interleaved.tfFields !! 1)
      (evRefs, mkEvIdxs) = mpfChunkRefIns 0x71 evNeighs
      mkObsCarr tx = if fieldIdx == 0 then mkF0Carr tx else mkF1Carr tx
      mkOthCarr tx = if fieldIdx == 0 then mkF1Carr tx else mkF0Carr tx
      txS2CrossBase =
        emptyTx
          { inputs = [threadIn nameF (stepDatum (some (srcStateD forSubCross hdrF tx819Interleaved Nothing)))]
          , referenceInputs = f0Refs <> f1Refs <> evRefs
          , outputs = [nextOut nextHash nameF (stepDatum (some (selStateD forSubCross hdrF tx819Interleaved Nothing fieldIdx 818 (some obsInpData) (some othInpData) 27)))]
          , signatories = [prover]
          }
      evIdxs = mkEvIdxs txS2CrossBase
      evClaim = Constr 0 [Constr 0 [], B evPhas, B (serialise evKeyF), B (blake256 (serialise evValF)), List evIdxs]
      (txS2Cross, runsS2Cross) =
        mkChunkedStepRuns
          (prefix <> "/step_02.main.spend")
          s2Params
          txS2CrossBase
          evClaim
          (\tx -> Constr 1 [Constr 0 [I 0, I 0, bodyOpening tx819Interleaved.tfCompactForced (mkObsCarr tx), I 818, some (bodyOpening tx819Interleaved.tfCompactForced (mkOthCarr tx)), Constr 0 [B evPhas, evKeyF, evValF, Constr 1 [Constr 0 [List evIdxs]]]]])

      -- step_03 (64-depth Branch MPF + mpf_chunked_verify)
      (stRefs, mkStIdxs) = mpfChunkRefIns 0x72 stNeighs
      txS3Base =
        emptyTx
          { inputs = [threadIn nameF (stepDatum (some (selStateD forSubCross hdrF tx819Interleaved Nothing fieldIdx 818 (some obsInpData) (some othInpData) 27)))]
          , referenceInputs = stRefs
          , outputs = [nextOut nextHash nameF (stepDatum (some (ledStateD forSubCross tx819Interleaved Nothing False fieldIdx 818 (some obsInpData) (some othInpData) absRoot64)))]
          , signatories = [prover]
          }
      stIdxs = mkStIdxs txS3Base
      stClaim = Constr 0 [Constr 0 [], B stPhas, B (serialise (I 27)), B (blake256 (serialise stepValF)), List stIdxs]
      (txS3, runsS3) =
        mkChunkedStepRuns
          (prefix <> "/step_03.main.spend")
          s3Params
          txS3Base
          stClaim
          (\_ -> Constr 1 [Constr 0 [I 0, I 0, Constr 0 [B stPhas, I 27, stepValF, Constr 1 [Constr 0 [List stIdxs]]]]])

      -- step_04 Dir A Arm 2 Absent: 64-depth Branch MPF NonMembership + mpf_chunked_verify + mints!
      (absRefs, mkAbsIdxs) = mpfChunkRefIns 0x73 absNeighs
      st4AbsA = ledStateD accSub tx819Interleaved (Just 0) False fieldIdx 818 (some obsInpData) none absRoot64
      dummyAbsTx = finalizeBaseTx nameF (some st4AbsA) absRefs
      absIdxs = mkAbsIdxs dummyAbsTx
      absClaim = Constr 0 [Constr 1 [], B absRoot64, B obsKeyBytes, B (bytes 32 0), List absIdxs]
      (txS4Abs, runsS4Abs) =
        mkFinalRuns
          (prefix <> "/step_04.main.spend")
          s4Params
          nameF
          st4AbsA
          absRefs
          (Just absClaim)
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), Constr 2 [Constr 1 [Constr 0 [List absIdxs]]]]])

      -- step_04 Dir B Arm 1 Present: 64-depth Branch MPF inline (phasValueHash) + mints!
      st4PresB = ledStateD forSubSame tx819Interleaved Nothing False fieldIdx 818 (some obsInpData) (some obsInpData) presRoot64
      presProof64 = List [Constr 0 [I 0, B n] | n <- presNeighs]
      (txS4Pres, runsS4Pres) =
        mkFinalRuns
          (prefix <> "/step_04.main.spend")
          s4Params
          nameF
          st4PresB
          []
          Nothing
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), Constr 1 [B (blake256 presVal), presProof64]]])
   in testGroup
        fam
        [ runMatrixCase fam "DirA" "step_01 Accepted 64-depth Branch MPF + mpf_chunked_verify" txS1Acc runsS1Acc
        , runMatrixCase fam "DirB" "step_02 cross-field 819+819 Tier-3 + 64-depth MPF + mpf_chunked_verify" txS2Cross runsS2Cross
        , runMatrixCase fam "DirB" "step_03 64-depth transition-step MPF + mpf_chunked_verify" txS3 runsS3
        , runMatrixCase fam "DirA" "step_04 Arm 2 Absent 64-depth NonMembership + mpf_chunked_verify + mints" txS4Abs runsS4Abs
        , runMatrixCase fam "DirB" "step_04 Arm 1 Present 64-depth inline MPF + mints" txS4Pres runsS4Pres
        ]

family26NoInput :: TestTree
family26NoInput = mkInputExistenceFamily "26.no_input" "fraud_proofs/no_input" 260 0

family27NoReferenceInput :: TestTree
family27NoReferenceInput = mkInputExistenceFamily "27.no_reference_input" "fraud_proofs/no_reference_input" 270 1

-- Exported Slice-2 matrix suite -----------------------------------------------

tests :: TestTree
tests =
  testGroup
    "AdversarialMatrix.Slice2 (families 15-27)"
    [ family15NativeScriptInvalid
    , family16NativeScriptDecoding
    , family17MissingSignature
    , family18InvalidSignature
    , family19SignerWitnessScan
    , family20SpendInputSignerMissing
    , family21ProtectedOutputSignerMissing
    , family22InputSetUniqueness
    , family23DoubleSpend
    , family24InputNoIdx
    , family25ReferenceInputNoIdx
    , family26NoInput
    , family27NoReferenceInput
    ]
