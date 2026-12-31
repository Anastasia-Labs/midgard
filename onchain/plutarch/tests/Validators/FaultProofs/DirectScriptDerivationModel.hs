{-# LANGUAGE DuplicateRecordFields #-}

{- | Independent models, wire constructors and thread transactions shared by the
@direct_script_derivation@ suites.
-}
module Validators.FaultProofs.DirectScriptDerivationModel (
  rootA,
  phasPurposeL,
  chunkPurposeL,
  phasCred,
  chunkCred,
  outputDescriptorForAddr,
  mintPolicyItem,
  chunkedMintPolicyItem,
  chunkedOutputItem,
  grammarCpAt,
  walkCpAt,
  fixtureChunkedRefs,
  nibbleAt,
  twoLeafMpf,
  boundV1D,
  sourceIndexD,
  boundIndexD,
  cursorD,
  coordD,
  purposeV1D,
  selectionV1D,
  mintScanStateD,
  mintStateD,
  outputStateD,
  declStateD,
  declaredCredD,
  receivePurposeD,
  noCredW,
  firstCredW,
  repCredW,
  stepTx,
  idxSample,
) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  blake,
  bs,
  certIn,
  certifiedC,
  encItem,
  fieldOf,
  grammarCheckpoint,
  split,
  walkCheckpoint,
 )
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import Testing.Tx
import Validators.FaultProofs.ScriptDecodingModel (cborUintM)
import Validators.FaultProofs.StepCases (bytes, refAt, some, stepDatum)
import Validators.FaultProofs.SubjectFixture (TxFixture (..), boolD, h32, nextOut, prover, threadIn)

rootA :: ByteString
rootA = bytes 32 0x44

phasPurposeL, chunkPurposeL :: ScriptPurpose
phasPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)))
chunkPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)))

phasCred, chunkCred :: Credential
phasCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash))
chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

-- | Canonical @LedgerOutputCommitmentV1@ descriptor with an arbitrary address.
outputDescriptorForAddr :: Integer -> ByteString -> ByteString
outputDescriptorForAddr outIdx addr =
  let summary = "\x83" <> h32 rootA <> "\x01\x01"
   in "\x90\x01"
        <> cborUintM outIdx
        <> cborUintM 50
        <> h32 rootA
        <> encItem addr
        <> cborUintM 5_000_000
        <> cborUintM 0
        <> h32 rootA
        <> cborUintM 5
        <> "\x20"
        <> "\x40"
        <> "\x00"
        <> "\x40"
        <> summary
        <> summary
        <> summary

-- | Canonical mint policy item: @[policy_id, {h'61': 1}]@.
mintPolicyItem :: ByteString -> ByteString
mintPolicyItem pol = "\x82\x58\x1c" <> pol <> "\xa1\x41\x61\x01"

-- | Oversized (>15,148B) mint item for tier-3 chunked carriage on field 5.
chunkedMintPolicyItem :: ByteString -> ByteString
chunkedMintPolicyItem pol =
  let entries = mconcat [encItem ("a" <> be 2 i) <> "\x01" | i <- [0 .. 3199 :: Integer]]
   in "\x82\x58\x1c" <> pol <> "\xb9" <> be 2 3200 <> entries

-- | Oversized (>15,148B) output item for tier-3 chunked carriage on field 2.
chunkedOutputItem :: ByteString -> ByteString
chunkedOutputItem payHash =
  "\xa3\x00\x58\x1d\x78" <> payHash <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0\x02\x59" <> be 2 15_500 <> bs 15_500 0xcd

-- Checkpoints and chunked carriage --------------------------------------------

-- | Independent checkpoint builders matching §10.3.
fieldOffsets :: [ByteString] -> [Integer]
fieldOffsets items =
  let hdrLen = toInteger (BS.length (arrayHeader (length items)))
   in scanl (\acc item -> acc + toInteger (BS.length (encItem item))) hdrLen items

grammarCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
grammarCpAt tid fi items idx =
  let raw = fieldOf items
      offs = fieldOffsets items
   in grammarCheckpoint tid fi (blake raw) (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

walkCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
walkCpAt tid fi items idx =
  let raw = fieldOf items
      offs = fieldOffsets items
   in walkCheckpoint tid fi (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

{- | Tier-3 certificate datum & reference inputs for a 'TxFixture' field.
Uses @refAt 0x45 n@ for chunk UTxOs so they never collide with 'ownRef' (@0x44 #1@).
-}
fixtureChunkedRefs :: TxFixture -> Integer -> ([TxInInfo], Data)
fixtureChunkedRefs tf fi =
  let preimage = tf.tfFields !! fromInteger fi
      parts = split preimage
      chunkOut c = TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (bytes 28 0x66)))) Nothing) (adaValue 2_000_000) (inline (B c)) Nothing
      chunks = [TxInInfo (refAt 0x45 n) (chunkOut c) | (n, c) <- zip [0 ..] parts]
      datum =
        Constr
          0
          [ B (bytes 28 0x66)
          , B tf.tfTxId
          , I fi
          , B (blake preimage)
          , I (toInteger (BS.length preimage))
          , List (B . blake <$> parts)
          ]
   in (certIn 1 datum : chunks, certifiedC 0 [1 .. toInteger (length chunks)])

nibbleAt :: ByteString -> Int -> Word8
nibbleAt b idx =
  let byte = BS.index b (idx `div` 2)
   in if even idx then byte `shiftR` 4 else byte .&. 0x0f

-- | Independent MPF 2-leaf root & proof builder for distinct keys.
twoLeafMpf :: (ByteString, ByteString) -> (ByteString, ByteString) -> (ByteString, Data, Data)
twoLeafMpf (k1, v1) (k2, v2) =
  let p1 = blake k1
      p2 = blake k2
      vh1 = blake v1
      vh2 = blake v2
      common = length (takeWhile id [nibbleAt p1 i == nibbleAt p2 i | i <- [0 .. 63]])
      n1 = fromIntegral (nibbleAt p1 common) :: Int
      n2 = fromIntegral (nibbleAt p2 common) :: Int
      nibblesSlice p start len = BS.pack [nibbleAt p (start + j) | j <- [0 .. len - 1]]
      suffixAt p at
        | even at = BS.cons 0xff (BS.drop (at `div` 2) p)
        | otherwise = BS.pack [0x10, nibbleAt p at] <> BS.drop ((at `div` 2) + 1) p
      l1 = blake (suffixAt p1 (common + 1) <> vh1)
      l2 = blake (suffixAt p2 (common + 1) <> vh2)
      nullH = bs 32 0
      slot i
        | i == n1 = l1
        | i == n2 = l2
        | otherwise = nullH
      merkle xs = case xs of
        [x] -> x
        _ -> merkle [blake (a <> b) | (a, b) <- pairs xs]
      pairs (a : b : rs) = (a, b) : pairs rs
      pairs _ = []
      root = blake (nibblesSlice p1 0 common <> merkle [slot i | i <- [0 .. 15]])
      proofFor pOther vhOther = List [Constr 2 [I (toInteger common), B pOther, B vhOther]]
   in (root, proofFor p2 vh2, proofFor p1 vh1)

-- Wire constructors matching Aiken types --------------------------------------

boundV1D :: Data -> ByteString -> Bool -> ByteString -> Data
boundV1D subj compact netMismatch preRoot =
  Constr 0 [subj, B compact, Constr 0 [boolD netMismatch], B preRoot]

sourceIndexD :: ByteString -> Integer -> Data
sourceIndexD r n = Constr 0 [B r, I n]

boundIndexD :: Data -> Data -> Data
boundIndexD b idx = Constr 0 [b, idx]

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD bound fi phaseTag cpDigest =
  Constr 0 [bound, I fi, Constr phaseTag [], B cpDigest]

coordD :: Integer -> Integer -> Data
coordD k i = Constr 0 [I k, I i]

purposeV1D :: Data -> ByteString -> ByteString -> Data
purposeV1D coord sh subj = Constr 0 [coord, B sh, B subj]

selectionV1D :: Data -> Data -> Data -> Data -> Data
selectionV1D b idx coord purpOpt = Constr 0 [b, idx, coord, purpOpt]

mintScanStateD :: Data -> Integer -> ByteString -> Data -> Bool -> Data
mintScanStateD cur targetOrd prevPol selOpt complete =
  Constr 0 [cur, I targetOrd, B prevPol, selOpt, boolD complete]

mintStateD :: Data -> Data -> Data
mintStateD idx scan = Constr 0 [idx, scan]

outputStateD :: Data -> Data -> ByteString -> Integer -> Bool -> Data
outputStateD cur idx root cnt complete =
  Constr 0 [cur, idx, B root, I cnt, boolD complete]

declStateD :: Data -> Data -> ByteString -> Integer -> ByteString -> Integer -> ByteString -> Data -> Data -> Data
declStateD b idx outRoot expCnt dRoot dCnt prevCred targOpt selOpt =
  Constr 0 [b, idx, B outRoot, I expCnt, B dRoot, I dCnt, B prevCred, targOpt, selOpt]

declaredCredD :: ByteString -> Integer -> Data -> Data
declaredCredD sh firstIdx prf = Constr 0 [B sh, I firstIdx, prf]

receivePurposeD :: Data -> Integer -> Data
receivePurposeD purp firstIdx = Constr 0 [purp, I firstIdx]

noCredW :: Data
noCredW = Constr 0 []

firstCredW :: Data -> Data
firstCredW prf = Constr 1 [prf]

repCredW :: Integer -> Data -> Data
repCredW firstIdx prf = Constr 2 [I firstIdx, prf]

-- Thread transactions ---------------------------------------------------------

-- | Build a single-input, single-output continuing thread transaction.
stepTx :: ByteString -> [TxInInfo] -> Data -> ByteString -> Data -> Tx
stepTx tName refs inSt target outSt =
  emptyTx
    { inputs = [threadIn tName (stepDatum (some inSt))]
    , referenceInputs = refs
    , outputs = [nextOut target tName (stepDatum (some outSt))]
    , signatories = [prover]
    }

idxSample :: Data
idxSample = sourceIndexD (bytes 32 0x77) 3
