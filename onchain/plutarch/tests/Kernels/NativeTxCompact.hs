{- | "Midgard.Lib.NativeTx.Compact.Source" against
@midgard/fraud_proofs/native_tx/compact@, through the probes of
@tests/fixtures/aiken-kernel-probes/validators/native_tx_compact.ak@.

Expected values come from the independent Haskell model below (which uses
@Builtins.serialiseData@ and @Builtins.blake2b_256@ directly and shares no
code with the port). The model is checked against literal CBOR vectors first.
-}
module Kernels.NativeTxCompact (tests) where

import Control.Monad (guard)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.Cbor.Batch (probes)
import Midgard.Lib.Data (pat, pconstr, pconstrFields, pconstrOf, pfieldsN)
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
  ValidationSourceKind (..),
 )
import Midgard.Lib.NativeTx.Compact.Source
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Prelude
import Plutarch.Script (Script (Script))
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusCore.Evaluation.Machine.ExMemory (ExCPU (ExCPU), ExMemory (ExMemory))
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))
import UntypedPlutusCore qualified as UPLC

-- Model primitives --------------------------------------------------------------

type Bytes = ByteString

blake :: Bytes -> Bytes
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

cborInt :: Integer -> Bytes
cborInt = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.mkI

be :: Int -> Integer -> Bytes
be w n = BS.pack [fromInteger ((n `shiftR` (8 * i)) `mod` 256) | i <- [w - 1, w - 2 .. 0]]

fromBe :: Bytes -> Integer
fromBe = BS.foldl' (\acc b -> (acc `shiftL` 8) .|. toInteger b) 0

bs :: Int -> Word8 -> Bytes
bs = BS.replicate

defBytes :: Bytes -> Bytes
defBytes b
  | n <= 23 = BS.cons (fromIntegral (64 + n)) b
  | n <= 255 = BS.pack [0x58, fromIntegral n] <> b
  | n <= 65_535 = BS.cons 0x59 (be 2 (toInteger n)) <> b
  | otherwise = BS.cons 0x5a (be 4 (toInteger n)) <> b
  where
    n = BS.length b

defBytesEncodedSizeM :: Integer -> Maybe Integer
defBytesEncodedSizeM n
  | n < 0 = Nothing
  | n < 24 = Just (1 + n)
  | n <= 255 = Just (2 + n)
  | n <= 65_535 = Just (3 + n)
  | otherwise = Just (5 + n)

-- Model records -----------------------------------------------------------------

data BodyM = BodyM
  { bSpend :: Bytes
  , bRef :: Bytes
  , bOut :: Bytes
  , bFee :: Integer
  , bStart :: Integer
  , bEnd :: Integer
  , bObs :: Bytes
  , bSig :: Bytes
  , bMint :: Bytes
  , bScriptInt :: Bytes
  , bAux :: Bytes
  , bNet :: Integer
  }
  deriving stock (Eq, Show)

data LengthsM = LengthsM
  { lSpend :: Integer
  , lRef :: Integer
  , lOut :: Integer
  , lObs :: Integer
  , lSig :: Integer
  , lMint :: Integer
  , lAddr :: Integer
  , lScript :: Integer
  , lRed :: Integer
  }
  deriving stock (Eq, Show)

bodyD :: BodyM -> Data
bodyD b =
  Constr
    0
    [ B b.bSpend
    , B b.bRef
    , B b.bOut
    , I b.bFee
    , I b.bStart
    , I b.bEnd
    , B b.bObs
    , B b.bSig
    , B b.bMint
    , B b.bScriptInt
    , B b.bAux
    , I b.bNet
    ]

compactD :: BodyM -> Bytes -> Integer -> Data
compactD b wh vc = Constr 0 [bodyD b, B wh, I vc]

forcedD :: BodyM -> Bytes -> Data
forcedD b wh = Constr 0 [bodyD b, B wh]

viewD :: BodyM -> Bytes -> Maybe Integer -> Data
viewD b wh vc = Constr 0 [bodyD b, B wh, maybe (Constr 1 []) (\v -> Constr 0 [I v]) vc]

verifiedD :: Bytes -> BodyM -> Bytes -> Maybe Integer -> Data
verifiedD txId b wh vc = Constr 0 [B txId, I 1, viewD b wh vc]

witnessD :: Bytes -> Bytes -> Bytes -> Data
witnessD a s r = Constr 0 [B a, B s, B r]

-- Record field order in Aiken: address_witnesses (6) before script_witnesses (7).
lengthsD :: LengthsM -> Data
lengthsD l =
  Constr
    0
    [ I l.lSpend
    , I l.lRef
    , I l.lOut
    , I l.lObs
    , I l.lSig
    , I l.lMint
    , I l.lAddr
    , I l.lScript
    , I l.lRed
    ]

kindD :: Integer -> Data
kindD 0 = Constr 0 []
kindD 1 = Constr 1 []
kindD k = error ("invalid ValidationSourceKind: " <> show k)

-- Model functions ---------------------------------------------------------------

txIdM :: Integer -> Bytes -> Maybe Bytes
txIdM version bodyCbor = do
  guard (version == 1)
  pure (blake ("MidgardNativeTxBodyV1\x01" <> bodyCbor))

encodeBodyM :: BodyM -> Maybe Bytes
encodeBodyM b = do
  mapM_ (\h -> guard (BS.length h == 32)) [b.bSpend, b.bRef, b.bOut, b.bObs, b.bSig, b.bMint, b.bScriptInt, b.bAux]
  guard (b.bFee >= 0)
  guard (b.bStart >= -1)
  guard (b.bEnd >= -1)
  guard (b.bNet == 0 || b.bNet == 1 || b.bNet == 255)
  pure $
    "\x8c"
      <> defBytes b.bSpend
      <> defBytes b.bRef
      <> defBytes b.bOut
      <> cborInt b.bFee
      <> cborInt b.bStart
      <> cborInt b.bEnd
      <> defBytes b.bObs
      <> defBytes b.bSig
      <> defBytes b.bMint
      <> defBytes b.bScriptInt
      <> defBytes b.bAux
      <> cborInt b.bNet

encodeCompactV1M :: BodyM -> Bytes -> Integer -> Maybe Bytes
encodeCompactV1M b wh vc = do
  guard (BS.length wh == 32)
  guard (vc == 0 || vc == 1)
  bodyCbor <- encodeBodyM b
  pure ("\x84\x01" <> bodyCbor <> defBytes wh <> cborInt vc)

encodeForcedV1M :: BodyM -> Bytes -> Maybe Bytes
encodeForcedV1M b wh = do
  guard (BS.length wh == 32)
  bodyCbor <- encodeBodyM b
  pure ("\x83\x01" <> bodyCbor <> defBytes wh)

encodeWitnessSetM :: Bytes -> Bytes -> Bytes -> Maybe Bytes
encodeWitnessSetM a s r = do
  mapM_ (\h -> guard (BS.length h == 32)) [a, s, r]
  pure ("\x83" <> defBytes a <> defBytes s <> defBytes r)

-- Wire order in Aiken: script_witnesses before address_witnesses.
encodeLengthsM :: LengthsM -> Maybe Bytes
encodeLengthsM l = do
  let vals = [l.lSpend, l.lRef, l.lOut, l.lObs, l.lSig, l.lMint, l.lScript, l.lAddr, l.lRed]
  mapM_ (\v -> guard (v >= 0)) vals
  pure ("\x89" <> mconcat (cborInt <$> vals))

encodeProofSourceM :: Bytes -> Bytes -> Bytes -> Bytes
encodeProofSourceM c w l = "\x83" <> defBytes c <> defBytes w <> defBytes l

proofCommitmentM :: Integer -> Bytes -> Bytes -> Bytes -> Maybe Bytes
proofCommitmentM kind c w l = do
  domain <- case kind of
    0 -> Just "MidgardNativeTxProofSourceV1"
    1 -> Just "MidgardForcedTxProofSourceV1"
    _ -> Nothing
  pure (blake (domain <> "\x01" <> encodeProofSourceM c w l))

ledgerTxSizeM :: BodyM -> LengthsM -> Maybe Integer
ledgerTxSizeM b l = do
  s0 <- defBytesEncodedSizeM l.lSpend
  s1 <- defBytesEncodedSizeM l.lRef
  s2 <- defBytesEncodedSizeM l.lOut
  s3 <- defBytesEncodedSizeM l.lObs
  s4 <- defBytesEncodedSizeM l.lSig
  s5 <- defBytesEncodedSizeM l.lMint
  s6 <- defBytesEncodedSizeM l.lAddr
  s7 <- defBytesEncodedSizeM l.lScript
  s8 <- defBytesEncodedSizeM l.lRed
  let cborLen = toInteger . BS.length . cborInt
      bodySize = 1 + s0 + s1 + s2 + cborLen b.bFee + cborLen b.bStart + cborLen b.bEnd + s3 + s4 + s5 + 34 + 34 + cborLen b.bNet
      witSize = 1 + s6 + s7 + s8
  pure (1 + 1 + bodySize + witSize + 1)

minFeeM :: Integer -> Integer -> Integer -> Integer
minFeeM a b sz = a * sz + b

byteAtM :: Bytes -> Int -> Maybe Word8
byteAtM b i = if i >= 0 && i < BS.length b then Just (BS.index b i) else Nothing

expectByteM :: Bytes -> Int -> Word8 -> Maybe Int
expectByteM b i e = do
  actual <- byteAtM b i
  guard (actual == e)
  pure (i + 1)

decodeHash32AtM :: Bytes -> Int -> Maybe (Int, Bytes)
decodeHash32AtM b i0 = do
  i1 <- expectByteM b i0 0x58
  i2 <- expectByteM b i1 0x20
  -- Clamping slice as in Aiken; caller checks exact exhaustion.
  pure (i2 + 32, BS.take 32 (BS.drop i2 b))

decodeCanonUintAtM :: Bytes -> Int -> Maybe (Int, Integer)
decodeCanonUintAtM b i = do
  tag <- byteAtM b i
  if tag <= 23
    then pure (i + 1, toInteger tag)
    else case tag of
      24 -> do
        v <- toInteger <$> byteAtM b (i + 1)
        guard (v >= 24)
        pure (i + 2, v)
      25 -> do
        guard (i + 3 <= BS.length b)
        let v = fromBe (BS.take 2 (BS.drop (i + 1) b))
        guard (v > 0xff)
        pure (i + 3, v)
      26 -> do
        guard (i + 5 <= BS.length b)
        let v = fromBe (BS.take 4 (BS.drop (i + 1) b))
        guard (v > 0xffff)
        pure (i + 5, v)
      27 -> do
        guard (i + 9 <= BS.length b)
        let v = fromBe (BS.take 8 (BS.drop (i + 1) b))
        guard (v > 0xffff_ffff)
        pure (i + 9, v)
      _ -> Nothing

decodeCanonIntAtM :: Bytes -> Int -> Maybe (Int, Integer)
decodeCanonIntAtM b i = do
  tag <- byteAtM b i
  if tag <= 27
    then decodeCanonUintAtM b i
    else
      if tag >= 32 && tag <= 55
        then pure (i + 1, -1 - toInteger (tag - 32))
        else case tag of
          56 -> do
            v <- toInteger <$> byteAtM b (i + 1)
            guard (v >= 24)
            pure (i + 2, -1 - v)
          57 -> do
            guard (i + 3 <= BS.length b)
            let v = fromBe (BS.take 2 (BS.drop (i + 1) b))
            guard (v > 0xff)
            pure (i + 3, -1 - v)
          58 -> do
            guard (i + 5 <= BS.length b)
            let v = fromBe (BS.take 4 (BS.drop (i + 1) b))
            guard (v > 0xffff)
            pure (i + 5, -1 - v)
          59 -> do
            guard (i + 9 <= BS.length b)
            let v = fromBe (BS.take 8 (BS.drop (i + 1) b))
            guard (v > 0xffff_ffff)
            pure (i + 9, -1 - v)
          _ -> Nothing

decodeLengthsM :: Bytes -> Maybe LengthsM
decodeLengthsM b = do
  o0 <- expectByteM b 0 0x89
  (o1, lSpend) <- decodeCanonUintAtM b o0
  (o2, lRef) <- decodeCanonUintAtM b o1
  (o3, lOut) <- decodeCanonUintAtM b o2
  (o4, lObs) <- decodeCanonUintAtM b o3
  (o5, lSig) <- decodeCanonUintAtM b o4
  (o6, lMint) <- decodeCanonUintAtM b o5
  (o7, lScript) <- decodeCanonUintAtM b o6
  (o8, lAddr) <- decodeCanonUintAtM b o7
  (o9, lRed) <- decodeCanonUintAtM b o8
  guard (o9 == BS.length b)
  pure LengthsM {lSpend, lRef, lOut, lObs, lSig, lMint, lAddr, lScript, lRed}

decodeWitnessSetM :: Bytes -> Maybe (Bytes, Bytes, Bytes)
decodeWitnessSetM b = do
  o0 <- expectByteM b 0 0x83
  (o1, a) <- decodeHash32AtM b o0
  (o2, s) <- decodeHash32AtM b o1
  (o3, r) <- decodeHash32AtM b o2
  guard (o3 == BS.length b)
  pure (a, s, r)

decodeBodyAtM :: Bytes -> Int -> Maybe (Int, BodyM)
decodeBodyAtM b o0 = do
  o1 <- expectByteM b o0 0x8c
  (o2, bSpend) <- decodeHash32AtM b o1
  (o3, bRef) <- decodeHash32AtM b o2
  (o4, bOut) <- decodeHash32AtM b o3
  (o5, bFee) <- decodeCanonUintAtM b o4
  (o6, bStart) <- decodeCanonIntAtM b o5
  (o7, bEnd) <- decodeCanonIntAtM b o6
  (o8, bObs) <- decodeHash32AtM b o7
  (o9, bSig) <- decodeHash32AtM b o8
  (o10, bMint) <- decodeHash32AtM b o9
  (o11, bScriptInt) <- decodeHash32AtM b o10
  (o12, bAux) <- decodeHash32AtM b o11
  (o13, bNet) <- decodeCanonUintAtM b o12
  guard (bStart >= -1)
  guard (bEnd >= -1)
  guard (bNet == 0 || bNet == 1 || bNet == 255)
  pure (o13, BodyM {bSpend, bRef, bOut, bFee, bStart, bEnd, bObs, bSig, bMint, bScriptInt, bAux, bNet})

decodeNativeCompactM :: Bytes -> Maybe (BodyM, Bytes, Integer)
decodeNativeCompactM b = do
  o0 <- expectByteM b 0 0x84
  o1 <- expectByteM b o0 0x01
  (o2, body) <- decodeBodyAtM b o1
  (o3, wh) <- decodeHash32AtM b o2
  (o4, vc) <- decodeCanonUintAtM b o3
  guard (o4 == BS.length b)
  guard (vc == 0 || vc == 1)
  pure (body, wh, vc)

decodeForcedCompactM :: Bytes -> Maybe (BodyM, Bytes)
decodeForcedCompactM b = do
  o0 <- expectByteM b 0 0x83
  o1 <- expectByteM b o0 0x01
  (o2, body) <- decodeBodyAtM b o1
  (o3, wh) <- decodeHash32AtM b o2
  guard (o3 == BS.length b)
  pure (body, wh)

decodeViewM :: Integer -> Bytes -> Maybe Data
decodeViewM 0 b = (\(body, wh, vc) -> viewD body wh (Just vc)) <$> decodeNativeCompactM b
decodeViewM 1 b = (\(body, wh) -> viewD body wh Nothing) <$> decodeForcedCompactM b
decodeViewM _ _ = Nothing

verifyProofSourceM :: Integer -> Bytes -> Bytes -> Bytes -> Bytes -> Maybe Data
verifyProofSourceM kind txId compactCbor witCbor lenCbor = do
  (body, wh, vc) <- case kind of
    0 -> do
      (b, w, c) <- decodeNativeCompactM compactCbor
      let bodyEnd = BS.length compactCbor - 35
      expectedId <- txIdM 1 (BS.take (bodyEnd - 2) (BS.drop 2 compactCbor))
      guard (expectedId == txId)
      pure (b, w, Just c)
    1 -> do
      (b, w) <- decodeForcedCompactM compactCbor
      expectedId <- txIdM 1 (BS.take (BS.length compactCbor - 36) (BS.drop 2 compactCbor))
      guard (expectedId == txId)
      pure (b, w, Nothing)
    _ -> Nothing
  (wa, ws, wr) <- decodeWitnessSetM witCbor
  guard (blake witCbor == wh)
  _ <- decodeLengthsM lenCbor
  pure (Constr 0 [verifiedD txId body wh vc, witnessD wa ws wr])

-- Fixtures ----------------------------------------------------------------------

h :: Word8 -> Bytes
h = bs 32

baseBody :: BodyM
baseBody =
  BodyM
    { bSpend = h 0x01
    , bRef = h 0x02
    , bOut = h 0x03
    , bFee = 200_000
    , bStart = -1
    , bEnd = 1_000_000
    , bObs = h 0x04
    , bSig = h 0x05
    , bMint = h 0x06
    , bScriptInt = h 0x07
    , bAux = h 0x08
    , bNet = 0
    }

baseLengths :: LengthsM
baseLengths =
  LengthsM
    { lSpend = 41
    , lRef = 1
    , lOut = 320
    , lObs = 1
    , lSig = 31
    , lMint = 1
    , lAddr = 104
    , lScript = 256
    , lRed = 12
    }

witA, witS, witR :: Bytes
witA = h 0x11
witS = h 0x12
witR = h 0x13

baseWitCbor :: Bytes
baseWitCbor = must (encodeWitnessSetM witA witS witR)

baseWitHash :: Bytes
baseWitHash = blake baseWitCbor

baseLengthsCbor :: Bytes
baseLengthsCbor = must (encodeLengthsM baseLengths)

baseBodyCbor :: Bytes
baseBodyCbor = must (encodeBodyM baseBody)

baseTxId :: Bytes
baseTxId = must (txIdM 1 baseBodyCbor)

baseNormalCbor :: Bytes
baseNormalCbor = must (encodeCompactV1M baseBody baseWitHash 0)

baseForcedCbor :: Bytes
baseForcedCbor = must (encodeForcedV1M baseBody baseWitHash)

must :: Maybe a -> a
must = maybe (error "fixture failed model") id

setByte :: Int -> Word8 -> Bytes -> Bytes
setByte i w b = BS.take i b <> BS.singleton w <> BS.drop (i + 1) b

-- Build raw compact bytes from arbitrary CBOR encodings of body parts, for testing
-- non-canonical encodings that the model's encoder would not emit.
rawBody :: Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes
rawBody s r o fee start end obs sig m si aux net =
  "\x8c" <> s <> r <> o <> fee <> start <> end <> obs <> sig <> m <> si <> aux <> net

rawNormal :: Bytes -> Bytes -> Bytes -> Bytes
rawNormal bodyCbor whField vcCbor = "\x84\x01" <> bodyCbor <> whField <> vcCbor

rawForced :: Bytes -> Bytes -> Bytes
rawForced bodyCbor whField = "\x83\x01" <> bodyCbor <> whField

h32 :: Word8 -> Bytes
h32 w = "\x58\x20" <> h w

rawBaseBodyWith :: (Bytes -> Bytes) -> (Bytes -> Bytes) -> (Bytes -> Bytes) -> (Bytes -> Bytes) -> Bytes
rawBaseBodyWith fFee fStart fEnd fNet =
  rawBody
    (h32 0x01)
    (h32 0x02)
    (h32 0x03)
    (fFee (cborInt 200_000))
    (fStart (cborInt (-1)))
    (fEnd (cborInt 1_000_000))
    (h32 0x04)
    (h32 0x05)
    (h32 0x06)
    (h32 0x07)
    (h32 0x08)
    (fNet (cborInt 0))

-- Adapters between Data and the port's Haskell records --------------------------

pbodyFrom :: Term s PData -> (NativeTxBodyCompact s -> Term s r) -> Term s r
pbodyFrom d k =
  pfieldsN 12 (pconstrFields d) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11] -> \_ ->
      k
        NativeTxBodyCompact
          { spendInputsHash = pasByteStr # f0
          , referenceInputsHash = pasByteStr # f1
          , outputsHash = pasByteStr # f2
          , fee = pasInt # f3
          , validityIntervalStart = pasInt # f4
          , validityIntervalEnd = pasInt # f5
          , requiredObserversHash = pasByteStr # f6
          , requiredSignersHash = pasByteStr # f7
          , mintHash = pasByteStr # f8
          , scriptIntegrityHash = pasByteStr # f9
          , auxiliaryDataHash = pasByteStr # f10
          , networkId = pasInt # f11
          }
    _ -> const perror

pbodyTo :: NativeTxBodyCompact s -> Term s PData
pbodyTo b =
  pconstrOf
    0
    [ pB b.spendInputsHash
    , pB b.referenceInputsHash
    , pB b.outputsHash
    , pI b.fee
    , pI b.validityIntervalStart
    , pI b.validityIntervalEnd
    , pB b.requiredObserversHash
    , pB b.requiredSignersHash
    , pB b.mintHash
    , pB b.scriptIntegrityHash
    , pB b.auxiliaryDataHash
    , pI b.networkId
    ]

plengthsFrom :: Term s PData -> (NativeTxFieldPreimageLengthsV1 s -> Term s r) -> Term s r
plengthsFrom d k =
  pfieldsN 9 (pconstrFields d) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8] -> \_ ->
      k
        NativeTxFieldPreimageLengthsV1
          { spendInputs = pasInt # f0
          , referenceInputs = pasInt # f1
          , outputs = pasInt # f2
          , requiredObservers = pasInt # f3
          , requiredSigners = pasInt # f4
          , mint = pasInt # f5
          , addressWitnesses = pasInt # f6
          , scriptWitnesses = pasInt # f7
          , redeemers = pasInt # f8
          }
    _ -> const perror

plengthsTo :: NativeTxFieldPreimageLengthsV1 s -> Term s PData
plengthsTo l =
  pconstrOf
    0
    [ pI l.spendInputs
    , pI l.referenceInputs
    , pI l.outputs
    , pI l.requiredObservers
    , pI l.requiredSigners
    , pI l.mint
    , pI l.addressWitnesses
    , pI l.scriptWitnesses
    , pI l.redeemers
    ]

pwitnessFrom :: Term s PData -> (NativeTxWitnessSetCompact s -> Term s r) -> Term s r
pwitnessFrom d k =
  pfieldsN 3 (pconstrFields d) $ \case
    [f0, f1, f2] -> \_ ->
      k
        NativeTxWitnessSetCompact
          { addrTxWitsHash = pasByteStr # f0
          , scriptTxWitsHash = pasByteStr # f1
          , redeemerTxWitsHash = pasByteStr # f2
          }
    _ -> const perror

pwitnessTo :: NativeTxWitnessSetCompact s -> Term s PData
pwitnessTo w = pconstrOf 0 [pB w.addrTxWitsHash, pB w.scriptTxWitsHash, pB w.redeemerTxWitsHash]

pviewTo :: TxCompactView s -> Term s PData
pviewTo v =
  pconstrOf
    0
    [ pbodyTo v.body
    , pB v.witnessSetHash
    , pmatch v.validityCode $ \case
        PJust c -> pconstrOf 0 [pI c]
        PNothing -> pconstrOf 1 []
    ]

pverifiedTo :: Term s PByteString -> TxCompactView s -> Term s PData
pverifiedTo txId v = pconstrOf 0 [pB txId, pI 1, pviewTo v]

pproofSourceTo :: Term s PByteString -> TxCompactView s -> NativeTxWitnessSetCompact s -> Term s PData
pproofSourceTo txId v w = pconstrOf 0 [pverifiedTo txId v, pwitnessTo w]

pkindTag :: Term s PData -> Term s PInteger
pkindTag d = pconstr d (\tag _ -> tag)

-- Helper to turn a Maybe Data into Want
wantM :: Maybe Data -> Want
wantM = maybe Fails Returns

wantB :: Maybe Bytes -> Want
wantB = wantM . fmap B

wantI :: Maybe Integer -> Want
wantI = wantM . fmap I

-- Probe suites ------------------------------------------------------------------

txIdProbes :: TestTree
txIdProbes =
  probes
    "native_tx_compact.native_tx_id_for_version.mint"
    (plam $ \a -> pB (pnativeTxIdForVersion (pasInt # pat 0 a) (pasByteStr # pat 1 a)))
    [
      ( "version 1"
      , [ ProbeCase "cost: typical body" [I 1, B baseBodyCbor] (wantB (txIdM 1 baseBodyCbor))
        , ProbeCase "empty body" [I 1, B ""] (wantB (txIdM 1 ""))
        , ProbeCase "one byte" [I 1, B "\x8c"] (wantB (txIdM 1 "\x8c"))
        ]
      )
    ,
      ( "other versions"
      , [ ProbeCase ("version " <> show v) [I v, B baseBodyCbor] Fails
        | v <- [-1, 0, 2, 255]
        ]
      )
    ]

encodeBodyProbes :: TestTree
encodeBodyProbes =
  probes
    "native_tx_compact.encode_native_tx_body_compact.mint"
    (plam $ \a -> pbodyFrom (pat 0 a) (pB . pencodeNativeTxBodyCompact))
    [
      ( "valid bodies"
      , [ ProbeCase "cost: typical body" [bodyD baseBody] (wantB (encodeBodyM baseBody))
        , ProbeCase "cost: bignum fee and bounds" [bodyD bigBody] (wantB (encodeBodyM bigBody))
        ]
          <> [ ProbeCase ("network id " <> show n) [bodyD b] (wantB (encodeBodyM b))
             | n <- [0, 1, 255]
             , let b = baseBody {bNet = n}
             ]
          <> [ ProbeCase ("fee " <> show f) [bodyD b] (wantB (encodeBodyM b))
             | f <- uintBoundaries
             , let b = baseBody {bFee = f}
             ]
          <> [ ProbeCase ("bounds (" <> show s <> ", " <> show e <> ")") [bodyD b] (wantB (encodeBodyM b))
             | (s, e) <- [(-1, -1), (-1, 0), (0, -1), (0, 23), (24, 255), (256, 65_535), (65_536, 2 ^ (32 :: Int) - 1), (2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1), (2 ^ (64 :: Int), 2 ^ (128 :: Int))]
             , let b = baseBody {bStart = s, bEnd = e}
             ]
      )
    ,
      ( "bad hash lengths"
      , [ ProbeCase (lbl <> " len " <> show n) [bodyD (upd (bs n 0xaa) baseBody)] Fails
        | (lbl, upd) <-
            [ ("spend", \x b -> b {bSpend = x})
            , ("ref", \x b -> b {bRef = x})
            , ("out", \x b -> b {bOut = x})
            , ("obs", \x b -> b {bObs = x})
            , ("sig", \x b -> b {bSig = x})
            , ("mint", \x b -> b {bMint = x})
            , ("scriptInt", \x b -> b {bScriptInt = x})
            , ("aux", \x b -> b {bAux = x})
            ]
        , n <- [0, 31, 33]
        ]
      )
    ,
      ( "bad scalars"
      , [ ProbeCase ("fee " <> show f) [bodyD (baseBody {bFee = f})] Fails | f <- [-1, -100] ]
          <> [ ProbeCase ("start " <> show v) [bodyD (baseBody {bStart = v})] Fails | v <- [-2, -100] ]
          <> [ ProbeCase ("end " <> show v) [bodyD (baseBody {bEnd = v})] Fails | v <- [-2, -100] ]
          <> [ ProbeCase ("network " <> show n) [bodyD (baseBody {bNet = n})] Fails | n <- [-1, 2, 24, 254, 256] ]
      )
    ]
  where
    bigBody = baseBody {bFee = 2 ^ (64 :: Int), bStart = 2 ^ (64 :: Int) - 1, bEnd = 2 ^ (80 :: Int), bNet = 255}
    uintBoundaries = [0, 1, 23, 24, 255, 256, 65_535, 65_536, 2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1, 2 ^ (64 :: Int), 2 ^ (128 :: Int)]

encodeCompactProbes :: TestTree
encodeCompactProbes =
  probes
    "native_tx_compact.encode_native_tx_compact_v1.mint"
    ( plam $ \a ->
        pfieldsN 3 (pconstrFields (pat 0 a)) $ \case
          [f0, f1, f2] -> \_ ->
            pbodyFrom f0 $ \body ->
              pB $
                pencodeNativeTxCompactV1
                  NativeTxCompact
                    { body
                    , witnessSetHash = pasByteStr # f1
                    , validityCode = pasInt # f2
                    }
          _ -> const perror
    )
    [
      ( "valid compact transactions"
      , [ ProbeCase "cost: valid tx code 0" [compactD baseBody baseWitHash 0] (wantB (encodeCompactV1M baseBody baseWitHash 0))
        , ProbeCase "cost: valid tx code 1 net 255" [compactD (baseBody {bNet = 255}) baseWitHash 1] (wantB (encodeCompactV1M (baseBody {bNet = 255}) baseWitHash 1))
        , ProbeCase "bignum fee" [compactD (baseBody {bFee = 2 ^ (64 :: Int)}) baseWitHash 0] (wantB (encodeCompactV1M (baseBody {bFee = 2 ^ (64 :: Int)}) baseWitHash 0))
        ]
      )
    ,
      ( "invalid envelope or body"
      , [ ProbeCase ("witness hash len " <> show n) [compactD baseBody (bs n 0x22) 0] Fails | n <- [0, 31, 33] ]
          <> [ ProbeCase ("validity code " <> show c) [compactD baseBody baseWitHash c] Fails | c <- [-1, 2, 255] ]
          <> [ ProbeCase "bad spend hash" [compactD (baseBody {bSpend = bs 31 1}) baseWitHash 0] Fails
             , ProbeCase "bad aux hash" [compactD (baseBody {bAux = bs 33 1}) baseWitHash 0] Fails
             , ProbeCase "negative fee" [compactD (baseBody {bFee = -1}) baseWitHash 0] Fails
             , ProbeCase "start -2" [compactD (baseBody {bStart = -2}) baseWitHash 0] Fails
             , ProbeCase "end -2" [compactD (baseBody {bEnd = -2}) baseWitHash 0] Fails
             , ProbeCase "network 2" [compactD (baseBody {bNet = 2}) baseWitHash 0] Fails
             ]
      )
    ]

encodeWitnessSetProbes :: TestTree
encodeWitnessSetProbes =
  probes
    "native_tx_compact.encode_native_tx_witness_set_compact.mint"
    (plam $ \a -> pwitnessFrom (pat 0 a) (pB . pencodeNativeTxWitnessSetCompact))
    [
      ( "valid"
      , [ ProbeCase "cost: distinct hashes" [witnessD witA witS witR] (wantB (encodeWitnessSetM witA witS witR))
        , ProbeCase "zero hashes" [witnessD (h 0) (h 0) (h 0)] (wantB (encodeWitnessSetM (h 0) (h 0) (h 0)))
        ]
      )
    ,
      ( "bad hash lengths"
      , [ ProbeCase ("addr len " <> show n) [witnessD (bs n 1) witS witR] Fails | n <- [0, 31, 33] ]
          <> [ ProbeCase ("script len " <> show n) [witnessD witA (bs n 2) witR] Fails | n <- [0, 31, 33] ]
          <> [ ProbeCase ("redeemer len " <> show n) [witnessD witA witS (bs n 3)] Fails | n <- [0, 31, 33] ]
      )
    ]

encodeLengthsProbes :: TestTree
encodeLengthsProbes =
  probes
    "native_tx_compact.encode_native_tx_field_preimage_lengths_v1.mint"
    (plam $ \a -> plengthsFrom (pat 0 a) (pB . pencodeNativeTxFieldPreimageLengthsV1))
    [
      ( "valid lengths"
      , [ ProbeCase "cost: typical lengths" [lengthsD baseLengths] (wantB (encodeLengthsM baseLengths))
        , ProbeCase "all zero" [lengthsD z] (wantB (encodeLengthsM z))
        , ProbeCase "cost: wide widths and bignum" [lengthsD wide] (wantB (encodeLengthsM wide))
        ]
          <> [ ProbeCase ("boundary " <> show v) [lengthsD (z {lSpend = v, lAddr = v + 1, lScript = v + 2})] (wantB (encodeLengthsM (z {lSpend = v, lAddr = v + 1, lScript = v + 2})))
             | v <- [0, 23, 24, 255, 256, 65_535, 65_536, 2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1, 2 ^ (64 :: Int)]
             ]
      )
    ,
      ( "negative length per field"
      , [ ProbeCase (lbl <> " " <> show v) [lengthsD (upd v baseLengths)] Fails
        | (lbl, upd) <- lengthSetters
        , v <- [-1, -100]
        ]
      )
    ]
  where
    z = LengthsM 0 0 0 0 0 0 0 0 0
    wide = LengthsM 23 24 255 256 65_535 65_536 (2 ^ (32 :: Int)) (2 ^ (64 :: Int) - 1) (2 ^ (64 :: Int))

lengthSetters :: [(String, Integer -> LengthsM -> LengthsM)]
lengthSetters =
  [ ("spend", \v l -> l {lSpend = v})
  , ("ref", \v l -> l {lRef = v})
  , ("out", \v l -> l {lOut = v})
  , ("obs", \v l -> l {lObs = v})
  , ("sig", \v l -> l {lSig = v})
  , ("mint", \v l -> l {lMint = v})
  , ("addr", \v l -> l {lAddr = v})
  , ("script", \v l -> l {lScript = v})
  , ("red", \v l -> l {lRed = v})
  ]

decodeLengthsProbes :: TestTree
decodeLengthsProbes =
  probes
    "native_tx_compact.decode_native_tx_field_preimage_lengths_v1.mint"
    (plam $ \a -> pdecodeNativeTxFieldPreimageLengthsV1 (pasByteStr # pat 0 a) plengthsTo)
    [
      ( "valid canonical lengths"
      , [ ProbeCase "cost: typical lengths" [B baseLengthsCbor] (wantM (lengthsD <$> decodeLengthsM baseLengthsCbor))
        , ProbeCase "cost: all widths up to uint64" [B maxWidthsCbor] (wantM (lengthsD <$> decodeLengthsM maxWidthsCbor))
        , ProbeCase "all zero" [B allZero] (wantM (lengthsD <$> decodeLengthsM allZero))
        ]
          <> [ ProbeCase ("width boundary " <> show v) [B cbor] (wantM (lengthsD <$> decodeLengthsM cbor))
             | v <- [0, 23, 24, 255, 256, 65_535, 65_536, 2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1]
             , let cbor = must (encodeLengthsM (LengthsM v 0 0 0 0 0 1 2 v))
             ]
      )
    ,
      ( "bad header, trailing or truncation"
      , [ ProbeCase "empty" [B ""] Fails
        , ProbeCase "head 88" [B (setByte 0 0x88 baseLengthsCbor)] Fails
        , ProbeCase "head 8a" [B (setByte 0 0x8a baseLengthsCbor)] Fails
        , ProbeCase "non-minimal array head 98 09" [B ("\x98\x09" <> BS.drop 1 baseLengthsCbor)] Fails
        , ProbeCase "trailing zero" [B (baseLengthsCbor <> "\x00")] Fails
        , ProbeCase "eight items" [B ("\x89" <> BS.replicate 8 0)] Fails
        , ProbeCase "ten items" [B ("\x89" <> BS.replicate 10 0)] Fails
        ]
          <> [ ProbeCase ("truncated len " <> show k) [B (BS.take k maxWidthsCbor)] Fails
             | k <- [1, 2, 4, 8, 12, 20, BS.length maxWidthsCbor - 1]
             ]
          <> [ ProbeCase ("truncated last " <> lbl) [B ("\x89" <> BS.replicate 8 0 <> bad)] Fails
             | (lbl, bad) <-
                 [ ("18 no byte", "\x18")
                 , ("19 1 byte", "\x19\x01")
                 , ("1a 2 bytes", "\x1a\x00\x01")
                 , ("1a 3 bytes", "\x1a\x00\x01\x00")
                 , ("1b 4 bytes", "\x1b\x00\x00\x00\x01")
                 , ("1b 7 bytes", "\x1b\x00\x00\x00\x01\x00\x00\x00")
                 ]
             ]
      )
    ,
      ( "non-minimal widths and non-uint tags"
      , [ ProbeCase ("pos " <> show pos <> " " <> lbl) [B (replaceItem pos bad)] Fails
        | (lbl, bad) <- badUints
        , pos <- [0, 8]
        ]
          <> [ ProbeCase ("pos " <> show pos <> " non-minimal 18 17") [B (replaceItem pos "\x18\x17")] Fails
             | pos <- [1 .. 7]
             ]
      )
    ]
  where
    allZero = "\x89" <> BS.replicate 9 0
    maxWidthsCbor = must (encodeLengthsM (LengthsM 0 23 24 255 256 65_535 65_536 (2 ^ (32 :: Int)) (2 ^ (64 :: Int) - 1)))
    replaceItem pos bad = "\x89" <> BS.replicate pos 0 <> bad <> BS.replicate (8 - pos) 0

badUints :: [(String, Bytes)]
badUints =
  [ ("18 00", "\x18\x00")
  , ("18 17", "\x18\x17")
  , ("19 00 00", "\x19\x00\x00")
  , ("19 00 18", "\x19\x00\x18")
  , ("19 00 ff", "\x19\x00\xff")
  , ("1a 00 00 00 00", "\x1a\x00\x00\x00\x00")
  , ("1a 00 00 ff ff", "\x1a\x00\x00\xff\xff")
  , ("1b 00000000 00000000", "\x1b\x00\x00\x00\x00\x00\x00\x00\x00")
  , ("1b 00000000 ffffffff", "\x1b\x00\x00\x00\x00\xff\xff\xff\xff")
  , ("tag 1c", "\x1c")
  , ("tag 1f", "\x1f")
  , ("negative -1", "\x20")
  , ("bytes", "\x40")
  , ("bignum 2^64", cborInt (2 ^ (64 :: Int)))
  ]

ledgerTxSizeProbes :: TestTree
ledgerTxSizeProbes =
  probes
    "native_tx_compact.ledger_tx_size_v1.mint"
    (plam $ \a -> pbodyFrom (pat 0 a) $ \b -> plengthsFrom (pat 1 a) $ \l -> pI (pledgerTxSizeV1 b l))
    [
      ( "definite_bytes_encoded_size boundaries"
      , [ ProbeCase "cost: typical tx" [bodyD baseBody, lengthsD baseLengths] (wantI (ledgerTxSizeM baseBody baseLengths))
        , ProbeCase "cost: large lengths and bignum scalars" [bodyD bigScalars, lengthsD bigLens] (wantI (ledgerTxSizeM bigScalars bigLens))
        , ProbeCase "non-32-byte hashes ignored" [bodyD (baseBody {bSpend = "", bAux = bs 5 9}), lengthsD baseLengths] (wantI (ledgerTxSizeM baseBody baseLengths))
        ]
          <> [ ProbeCase ("length boundary " <> show n) [bodyD baseBody, lengthsD l] (wantI (ledgerTxSizeM baseBody l))
             | n <- [0, 23, 24, 255, 256, 65_535, 65_536, 2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int), 2 ^ (64 :: Int)]
             , let l = LengthsM n n n n n n n n n
             ]
      )
    ,
      ( "cbor.serialise integer length boundaries"
      , [ ProbeCase ("fee " <> show n) [bodyD b, lengthsD baseLengths] (wantI (ledgerTxSizeM b baseLengths))
        | n <- intLengthBoundaries
        , let b = baseBody {bFee = n}
        ]
          <> [ ProbeCase ("start " <> show n) [bodyD b, lengthsD baseLengths] (wantI (ledgerTxSizeM b baseLengths))
             | n <- [-1, -24, -25, -256, -257, -65_536, -65_537, -(2 ^ (32 :: Int)), -(2 ^ (32 :: Int) + 1), -(2 ^ (64 :: Int)), -(2 ^ (64 :: Int) + 1)]
             , let b = baseBody {bStart = n}
             ]
          <> [ ProbeCase ("end and net " <> show n) [bodyD b, lengthsD baseLengths] (wantI (ledgerTxSizeM b baseLengths))
             | n <- [0, 23, 24, 255, 256, -(2 ^ (64 :: Int) + 1), 2 ^ (64 :: Int)]
             , let b = baseBody {bEnd = n, bNet = n}
             ]
      )
    ,
      ( "negative length per field"
      , [ ProbeCase (lbl <> " " <> show v) [bodyD baseBody, lengthsD (upd v baseLengths)] Fails
        | (lbl, upd) <- lengthSetters
        , v <- [-1, -100]
        ]
      )
    ]
  where
    bigLens = LengthsM 23 24 255 256 65_535 65_536 100_000 0 23
    bigScalars = baseBody {bFee = 2 ^ (64 :: Int), bStart = -(2 ^ (64 :: Int) + 1), bEnd = 2 ^ (32 :: Int), bNet = 255}
    intLengthBoundaries =
      [ 0
      , 23
      , 24
      , 255
      , 256
      , 65_535
      , 65_536
      , 2 ^ (32 :: Int) - 1
      , 2 ^ (32 :: Int)
      , 2 ^ (64 :: Int) - 1
      , 2 ^ (64 :: Int)
      , 2 ^ (128 :: Int)
      , -1
      , -24
      , -25
      ]

minFeeProbes :: TestTree
minFeeProbes =
  probes
    "native_tx_compact.min_fee_lovelace_v1.mint"
    (plam $ \a -> pI (pminFeeLovelaceV1 (pasInt # pat 0 a) (pasInt # pat 1 a) (pasInt # pat 2 a)))
    [
      ( "fee schedule"
      , [ ProbeCase "cost: mainnet schedule" [I 44, I 155_381, I 512] (Returns (I (minFeeM 44 155_381 512)))
        , ProbeCase "zeros" [I 0, I 0, I 0] (Returns (I 0))
        , ProbeCase "large values" [I 1000, I 500_000, I 16_384] (Returns (I (minFeeM 1000 500_000 16_384)))
        , ProbeCase "negative inputs" [I (-44), I 10, I 3] (Returns (I (minFeeM (-44) 10 3)))
        ]
      )
    ]

decodeNativeCompactProbes :: TestTree
decodeNativeCompactProbes =
  probes
    "native_tx_compact.decode_native_tx_compact_v1.mint"
    ( plam $ \a ->
        pdecodeNativeTxCompactV1 (pasByteStr # pat 0 a) $ \tx ->
          pconstrOf 0 [pbodyTo tx.body, pB tx.witnessSetHash, pI tx.validityCode]
    )
    [
      ( "valid normal envelopes"
      , [ ProbeCase "cost: typical normal tx" [B baseNormalCbor] (wantM ((\(b, w, c) -> compactD b w c) <$> decodeNativeCompactM baseNormalCbor))
        , ProbeCase "cost: wide uints net 255 code 1" [B wideNormal] (wantM ((\(b, w, c) -> compactD b w c) <$> decodeNativeCompactM wideNormal))
        ]
          <> [ ProbeCase ("net " <> show n <> " code " <> show c) [B cbor] (wantM ((\(b, w, vc) -> compactD b w vc) <$> decodeNativeCompactM cbor))
             | n <- [0, 1, 255]
             , c <- [0, 1]
             , let cbor = must (encodeCompactV1M (baseBody {bNet = n}) baseWitHash c)
             ]
          <> [ ProbeCase ("uint width " <> show v) [B cbor] (wantM ((\(b, w, vc) -> compactD b w vc) <$> decodeNativeCompactM cbor))
             | v <- [0, 23, 24, 255, 256, 65_535, 65_536, 2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1]
             , let cbor = must (encodeCompactV1M (baseBody {bFee = v, bStart = v, bEnd = v}) baseWitHash 0)
             ]
      )
    ,
      ( "envelope, version, body head, hash heads"
      , [ ProbeCase "empty" [B ""] Fails
        , ProbeCase "forced envelope" [B baseForcedCbor] Fails
        , ProbeCase "outer head 83" [B (setByte 0 0x83 baseNormalCbor)] Fails
        , ProbeCase "outer head 85" [B (setByte 0 0x85 baseNormalCbor)] Fails
        , ProbeCase "version 0" [B (setByte 1 0x00 baseNormalCbor)] Fails
        , ProbeCase "version 2" [B (setByte 1 0x02 baseNormalCbor)] Fails
        , ProbeCase "body head 8b" [B (setByte 2 0x8b baseNormalCbor)] Fails
        , ProbeCase "body head 8d" [B (setByte 2 0x8d baseNormalCbor)] Fails
        , ProbeCase "trailing byte" [B (baseNormalCbor <> "\x00")] Fails
        , ProbeCase "truncated 1 byte" [B (BS.init baseNormalCbor)] Fails
        , ProbeCase "truncated mid witness hash" [B (BS.take (BS.length baseNormalCbor - 10) baseNormalCbor)] Fails
        , ProbeCase "truncated short prefix" [B (BS.take 10 baseNormalCbor)] Fails
        ]
          <> [ ProbeCase ("hash head tag at " <> show off) [B (setByte off 0x57 baseNormalCbor)] Fails
             | off <- hashHeadOffsets baseNormalCbor
             ]
          <> [ ProbeCase ("hash head len 31 at " <> show off) [B (setByte (off + 1) 0x1f baseNormalCbor)] Fails
             | off <- hashHeadOffsets baseNormalCbor
             ]
      )
    ,
      ( "scalar boundaries and minimality"
      , [ ProbeCase ("fee " <> lbl) [B (rawNormal (rawBaseBodyWith (const bad) id id id) (h32 0x11) "\x00")] Fails
        | (lbl, bad) <- badUints
        ]
          <> [ ProbeCase ("start " <> lbl) [B (rawNormal (rawBaseBodyWith id (const bad) id id) (h32 0x11) "\x00")] Fails
             | (lbl, bad) <- badBounds
             ]
          <> [ ProbeCase ("end " <> lbl) [B (rawNormal (rawBaseBodyWith id id (const bad) id) (h32 0x11) "\x00")] Fails
             | (lbl, bad) <- badBounds
             ]
          <> [ ProbeCase ("network " <> lbl) [B (rawNormal (rawBaseBodyWith id id id (const bad)) (h32 0x11) "\x00")] Fails
             | (lbl, bad) <- badNetworks
             ]
          <> [ ProbeCase ("validity code " <> lbl) [B (rawNormal baseBodyCbor (h32 0x11) bad)] Fails
             | (lbl, bad) <- badValidityCodes
             ]
      )
    ]
  where
    wideBody = baseBody {bFee = 2 ^ (64 :: Int) - 1, bStart = 65_536, bEnd = 2 ^ (32 :: Int), bNet = 255}
    wideNormal = must (encodeCompactV1M wideBody baseWitHash 1)

-- Offsets of the 9 hash32 heads in baseNormalCbor (3 before fee, 5 after bounds, 1 witness_set_hash).
hashHeadOffsets :: Bytes -> [Int]
hashHeadOffsets cbor =
  let afterBounds = BS.length cbor - 1 - 34 - 1 - 170
   in [3, 37, 71, afterBounds, afterBounds + 34, afterBounds + 68, afterBounds + 102, afterBounds + 136, BS.length cbor - 35]

badBounds :: [(String, Bytes)]
badBounds =
  [ ("-2", "\x21")
  , ("-24", "\x37")
  , ("-25", "\x38\x18")
  , ("non-minimal -1 (38 00)", "\x38\x00")
  , ("non-minimal -1 (39 00 00)", "\x39\x00\x00")
  , ("18 17", "\x18\x17")
  , ("19 00 ff", "\x19\x00\xff")
  , ("1a 00 00 ff ff", "\x1a\x00\x00\xff\xff")
  , ("1b 00000000 ffffffff", "\x1b\x00\x00\x00\x00\xff\xff\xff\xff")
  , ("bignum 2^64", cborInt (2 ^ (64 :: Int)))
  , ("tag 1c", "\x1c")
  ]

badNetworks :: [(String, Bytes)]
badNetworks =
  [ ("2", "\x02")
  , ("24", "\x18\x18")
  , ("254", "\x18\xfe")
  , ("256", "\x19\x01\x00")
  , ("non-minimal 0", "\x18\x00")
  , ("non-minimal 1", "\x18\x01")
  , ("non-minimal 255", "\x19\x00\xff")
  , ("negative -1", "\x20")
  ]

badValidityCodes :: [(String, Bytes)]
badValidityCodes =
  [ ("2", "\x02")
  , ("255", "\x18\xff")
  , ("non-minimal 0", "\x18\x00")
  , ("non-minimal 1", "\x18\x01")
  , ("negative -1", "\x20")
  ]

decodeForcedCompactProbes :: TestTree
decodeForcedCompactProbes =
  probes
    "native_tx_compact.decode_forced_tx_compact_v1.mint"
    ( plam $ \a ->
        pdecodeForcedTxCompactV1 (pasByteStr # pat 0 a) $ \v ->
          pconstrOf 0 [pbodyTo v.body, pB v.witnessSetHash]
    )
    [
      ( "valid forced envelopes"
      , [ ProbeCase "cost: typical forced tx" [B baseForcedCbor] (wantM (uncurry forcedD <$> decodeForcedCompactM baseForcedCbor))
        , ProbeCase "cost: wide uints net 255" [B wideForced] (wantM (uncurry forcedD <$> decodeForcedCompactM wideForced))
        ]
          <> [ ProbeCase ("network " <> show n) [B cbor] (wantM (uncurry forcedD <$> decodeForcedCompactM cbor))
             | n <- [0, 1, 255]
             , let cbor = must (encodeForcedV1M (baseBody {bNet = n}) baseWitHash)
             ]
      )
    ,
      ( "rejected envelopes and boundaries"
      , [ ProbeCase "empty" [B ""] Fails
        , ProbeCase "normal envelope" [B baseNormalCbor] Fails
        , ProbeCase "outer head 84 without code" [B (setByte 0 0x84 baseForcedCbor)] Fails
        , ProbeCase "outer head 82" [B (setByte 0 0x82 baseForcedCbor)] Fails
        , ProbeCase "version 0" [B (setByte 1 0x00 baseForcedCbor)] Fails
        , ProbeCase "version 2" [B (setByte 1 0x02 baseForcedCbor)] Fails
        , ProbeCase "body head 8b" [B (setByte 2 0x8b baseForcedCbor)] Fails
        , ProbeCase "witness hash bad head" [B (setByte (BS.length baseForcedCbor - 34) 0x57 baseForcedCbor)] Fails
        , ProbeCase "trailing validity byte" [B (baseForcedCbor <> "\x00")] Fails
        , ProbeCase "truncated 1 byte" [B (BS.init baseForcedCbor)] Fails
        , ProbeCase "fee non-minimal 19 00 ff" [B (rawForced (rawBaseBodyWith (const "\x19\x00\xff") id id id) (h32 0x11))] Fails
        , ProbeCase "start -2" [B (rawForced (rawBaseBodyWith id (const "\x21") id id) (h32 0x11))] Fails
        , ProbeCase "end non-minimal 1a" [B (rawForced (rawBaseBodyWith id id (const "\x1a\x00\x00\xff\xff") id) (h32 0x11))] Fails
        , ProbeCase "network 254" [B (rawForced (rawBaseBodyWith id id id (const "\x18\xfe")) (h32 0x11))] Fails
        , ProbeCase "network 256" [B (rawForced (rawBaseBodyWith id id id (const "\x19\x01\x00")) (h32 0x11))] Fails
        ]
      )
    ]
  where
    wideForced = must (encodeForcedV1M (baseBody {bFee = 2 ^ (64 :: Int) - 1, bStart = 256, bEnd = 2 ^ (32 :: Int), bNet = 255}) baseWitHash)

decodeTxCompactViewProbes :: TestTree
decodeTxCompactViewProbes =
  probes
    "native_tx_compact.decode_tx_compact_view_v1.mint"
    (plam $ \a -> pdecodeTxCompactViewV1 (pkindTag (pat 0 a)) (pasByteStr # pat 1 a) pviewTo)
    [
      ( "normal and forced views"
      , [ ProbeCase "cost: normal view" [kindD 0, B baseNormalCbor] (wantM (decodeViewM 0 baseNormalCbor))
        , ProbeCase "cost: forced view" [kindD 1, B baseForcedCbor] (wantM (decodeViewM 1 baseForcedCbor))
        , ProbeCase "normal validity 1" [kindD 0, B normalV1] (wantM (decodeViewM 0 normalV1))
        ]
      )
    ,
      ( "cross-kind and malformed"
      , [ ProbeCase "normal kind on forced bytes" [kindD 0, B baseForcedCbor] Fails
        , ProbeCase "forced kind on normal bytes" [kindD 1, B baseNormalCbor] Fails
        , ProbeCase "normal trailing byte" [kindD 0, B (baseNormalCbor <> "\x00")] Fails
        , ProbeCase "forced trailing byte" [kindD 1, B (baseForcedCbor <> "\x00")] Fails
        , ProbeCase "normal code 2" [kindD 0, B (setByte (BS.length baseNormalCbor - 1) 2 baseNormalCbor)] Fails
        , ProbeCase "forced bad version" [kindD 1, B (setByte 1 2 baseForcedCbor)] Fails
        ]
      )
    ]
  where
    normalV1 = must (encodeCompactV1M baseBody baseWitHash 1)

-- Proof source verification probes ----------------------------------------------

-- Malformed witness set whose blake2b_256 hash IS placed into the compact envelope,
-- so only decode_native_tx_witness_set_compact can reject it.
badWitCases :: Integer -> [ProbeCase]
badWitCases kind =
  [ ProbeCase ("malformed witness set (" <> lbl <> ") with matching hash") args Fails
  | (lbl, badWit) <-
      [ ("wrong array head 82", setByte 0 0x82 baseWitCbor)
      , ("bad first hash head", setByte 1 0x57 baseWitCbor)
      , ("bad second hash head", setByte 35 0x57 baseWitCbor)
      , ("bad third hash head", setByte 69 0x57 baseWitCbor)
      , ("truncated 102 bytes", BS.init baseWitCbor)
      , ("trailing 104 bytes", baseWitCbor <> "\x00")
      ]
  , let hBad = blake badWit
        cbor = case kind of
          0 -> must (encodeCompactV1M baseBody hBad 0)
          _ -> must (encodeForcedV1M baseBody hBad)
        args = [B baseTxId, B cbor, B badWit, B baseLengthsCbor]
  ]

badLengthProofCases :: Bytes -> [ProbeCase]
badLengthProofCases cbor =
  [ ProbeCase ("bad lengths: " <> lbl) [B baseTxId, B cbor, B baseWitCbor, B badLen] Fails
  | (lbl, badLen) <-
      [ ("empty", "")
      , ("head 88", setByte 0 0x88 baseLengthsCbor)
      , ("eight items", "\x89" <> BS.replicate 8 0)
      , ("trailing byte", baseLengthsCbor <> "\x00")
      , ("non-minimal pos 0", "\x89\x18\x17" <> BS.replicate 8 0)
      , ("non-minimal pos 8", "\x89" <> BS.replicate 8 0 <> "\x19\x00\xff")
      , ("negative -1 pos 0", "\x89\x20" <> BS.replicate 8 0)
      , ("truncated 19", "\x89" <> BS.replicate 8 0 <> "\x19\x01")
      , ("truncated 1a", "\x89" <> BS.replicate 8 0 <> "\x1a\x00\x01")
      , ("truncated 1b", "\x89" <> BS.replicate 8 0 <> "\x1b\x00\x00\x00\x01")
      ]
  ]

verifyNativeProofProbes :: TestTree
verifyNativeProofProbes =
  probes
    "native_tx_compact.verify_native_tx_proof_source_v1.mint"
    ( plam $ \a ->
        plet (pasByteStr # pat 0 a) $ \txId ->
          pverifyNativeTxProofSourceV1 txId (pasByteStr # pat 1 a) (pasByteStr # pat 2 a) (pasByteStr # pat 3 a) $ \v w ->
            pproofSourceTo txId v w
    )
    [
      ( "valid normal proof sources"
      , [ ProbeCase "cost: typical normal source" [B baseTxId, B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] (wantM (verifyProofSourceM 0 baseTxId baseNormalCbor baseWitCbor baseLengthsCbor))
        , ProbeCase "validity code 1" [B baseTxId, B normalV1, B baseWitCbor, B baseLengthsCbor] (wantM (verifyProofSourceM 0 baseTxId normalV1 baseWitCbor baseLengthsCbor))
        ]
      )
    ,
      ( "rejected tx-id, envelope, witness set, lengths"
      , [ ProbeCase "wrong tx-id" [B (setByte 0 0xff baseTxId), B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "short tx-id" [B (BS.init baseTxId), B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "forced envelope" [B baseTxId, B baseForcedCbor, B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "bad validity code 2" [B baseTxId, B (setByte (BS.length baseNormalCbor - 1) 2 baseNormalCbor), B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "trailing byte in compact" [B baseTxId, B (baseNormalCbor <> "\x00"), B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "witness set hash mismatch" [B baseTxId, B baseNormalCbor, B otherWitCbor, B baseLengthsCbor] Fails
        ]
          <> badWitCases 0
          <> badLengthProofCases baseNormalCbor
      )
    ]
  where
    normalV1 = must (encodeCompactV1M baseBody baseWitHash 1)
    otherWitCbor = must (encodeWitnessSetM (h 0x99) witS witR)

verifyForcedProofProbes :: TestTree
verifyForcedProofProbes =
  probes
    "native_tx_compact.verify_forced_tx_proof_source_v1.mint"
    ( plam $ \a ->
        plet (pasByteStr # pat 0 a) $ \txId ->
          pverifyForcedTxProofSourceV1 txId (pasByteStr # pat 1 a) (pasByteStr # pat 2 a) (pasByteStr # pat 3 a) $ \v w ->
            pproofSourceTo txId v w
    )
    [
      ( "valid forced proof sources"
      , [ ProbeCase "cost: typical forced source" [B baseTxId, B baseForcedCbor, B baseWitCbor, B baseLengthsCbor] (wantM (verifyProofSourceM 1 baseTxId baseForcedCbor baseWitCbor baseLengthsCbor))
        ]
      )
    ,
      ( "rejected tx-id, envelope, witness set, lengths"
      , [ ProbeCase "wrong tx-id" [B (setByte 0 0xff baseTxId), B baseForcedCbor, B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "normal envelope" [B baseTxId, B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "trailing byte in compact" [B baseTxId, B (baseForcedCbor <> "\x00"), B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "witness set hash mismatch" [B baseTxId, B baseForcedCbor, B otherWitCbor, B baseLengthsCbor] Fails
        ]
          <> badWitCases 1
          <> badLengthProofCases baseForcedCbor
      )
    ]
  where
    otherWitCbor = must (encodeWitnessSetM (h 0x99) witS witR)

verifyTxProofSourceProbes :: TestTree
verifyTxProofSourceProbes =
  probes
    "native_tx_compact.verify_tx_proof_source_v1.mint"
    ( plam $ \a ->
        plet (pasByteStr # pat 1 a) $ \txId ->
          pverifyTxProofSourceV1 (pkindTag (pat 0 a)) txId (pasByteStr # pat 2 a) (pasByteStr # pat 3 a) (pasByteStr # pat 4 a) $ \v w ->
            pproofSourceTo txId v w
    )
    [
      ( "valid normal and forced"
      , [ ProbeCase "cost: normal source" [kindD 0, B baseTxId, B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] (wantM (verifyProofSourceM 0 baseTxId baseNormalCbor baseWitCbor baseLengthsCbor))
        , ProbeCase "cost: forced source" [kindD 1, B baseTxId, B baseForcedCbor, B baseWitCbor, B baseLengthsCbor] (wantM (verifyProofSourceM 1 baseTxId baseForcedCbor baseWitCbor baseLengthsCbor))
        ]
      )
    ,
      ( "cross-kind and broken parts"
      , [ ProbeCase "normal kind with forced bytes" [kindD 0, B baseTxId, B baseForcedCbor, B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "forced kind with normal bytes" [kindD 1, B baseTxId, B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "normal wrong tx-id" [kindD 0, B (h 0), B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] Fails
        , ProbeCase "forced wrong witness hash" [kindD 1, B baseTxId, B baseForcedCbor, B (must (encodeWitnessSetM (h 0) witS witR)), B baseLengthsCbor] Fails
        , ProbeCase "normal malformed lengths" [kindD 0, B baseTxId, B baseNormalCbor, B baseWitCbor, B (baseLengthsCbor <> "\x00")] Fails
        , ProbeCase "forced malformed lengths" [kindD 1, B baseTxId, B baseForcedCbor, B baseWitCbor, B (setByte 0 0x88 baseLengthsCbor)] Fails
        ]
          <> [c {args = kindD 0 : c.args} | c <- take 2 (badWitCases 0)]
          <> [c {args = kindD 1 : c.args} | c <- take 2 (badWitCases 1)]
      )
    ]

-- Proof source encoding & commitment probes -------------------------------------

encodeProofSourceProbes :: TestTree
encodeProofSourceProbes =
  probes
    "native_tx_compact.encode_native_tx_proof_source_v1.mint"
    (plam $ \a -> pB (pencodeNativeTxProofSourceV1 (pasByteStr # pat 0 a) (pasByteStr # pat 1 a) (pasByteStr # pat 2 a)))
    [
      ( "length boundaries"
      , [ ProbeCase "cost: typical proof source" [B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] (Returns (B (encodeProofSourceM baseNormalCbor baseWitCbor baseLengthsCbor)))
        , ProbeCase "all empty" [B "", B "", B ""] (Returns (B (encodeProofSourceM "" "" "")))
        ]
          <> [ ProbeCase ("lengths " <> show n) [B b1, B b2, B b3] (Returns (B (encodeProofSourceM b1 b2 b3)))
             | n <- [0, 1, 23, 24, 255, 256, 300]
             , let b1 = bs n 0x01
                   b2 = bs (if n == 0 then 0 else n - 1) 0x02
                   b3 = bs (n + 1) 0x03
             ]
      )
    ]

nativeCommitmentProbes :: TestTree
nativeCommitmentProbes =
  probes
    "native_tx_compact.native_tx_proof_commitment_v1.mint"
    (plam $ \a -> pB (pnativeTxProofCommitmentV1 (pasByteStr # pat 0 a) (pasByteStr # pat 1 a) (pasByteStr # pat 2 a)))
    [
      ( "commitments"
      , [ ProbeCase "cost: typical normal source" [B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] (wantB (proofCommitmentM 0 baseNormalCbor baseWitCbor baseLengthsCbor))
        , ProbeCase "all empty" [B "", B "", B ""] (wantB (proofCommitmentM 0 "" "" ""))
        , ProbeCase "boundary 23/24/256" [B (bs 23 1), B (bs 24 2), B (bs 256 3)] (wantB (proofCommitmentM 0 (bs 23 1) (bs 24 2) (bs 256 3)))
        ]
      )
    ]

forcedCommitmentProbes :: TestTree
forcedCommitmentProbes =
  probes
    "native_tx_compact.forced_tx_proof_commitment_v1.mint"
    (plam $ \a -> pB (pforcedTxProofCommitmentV1 (pasByteStr # pat 0 a) (pasByteStr # pat 1 a) (pasByteStr # pat 2 a)))
    [
      ( "commitments"
      , [ ProbeCase "cost: typical forced source" [B baseForcedCbor, B baseWitCbor, B baseLengthsCbor] (wantB (proofCommitmentM 1 baseForcedCbor baseWitCbor baseLengthsCbor))
        , ProbeCase "all empty" [B "", B "", B ""] (wantB (proofCommitmentM 1 "" "" ""))
        , ProbeCase "boundary 255/256/23" [B (bs 255 1), B (bs 256 2), B (bs 23 3)] (wantB (proofCommitmentM 1 (bs 255 1) (bs 256 2) (bs 23 3)))
        ]
      )
    ]

txCommitmentProbes :: TestTree
txCommitmentProbes =
  probes
    "native_tx_compact.tx_proof_commitment_v1.mint"
    (plam $ \a -> pB (ptxProofCommitmentV1 (pkindTag (pat 0 a)) (pasByteStr # pat 1 a) (pasByteStr # pat 2 a) (pasByteStr # pat 3 a)))
    [
      ( "normal and forced"
      , [ ProbeCase "cost: normal commitment" [kindD 0, B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] (wantB (proofCommitmentM 0 baseNormalCbor baseWitCbor baseLengthsCbor))
        , ProbeCase "cost: forced commitment" [kindD 1, B baseForcedCbor, B baseWitCbor, B baseLengthsCbor] (wantB (proofCommitmentM 1 baseForcedCbor baseWitCbor baseLengthsCbor))
        , ProbeCase "normal empty" [kindD 0, B "", B "", B ""] (wantB (proofCommitmentM 0 "" "" ""))
        , ProbeCase "forced empty" [kindD 1, B "", B "", B ""] (wantB (proofCommitmentM 1 "" "" ""))
        ]
      )
    ]

validationSourceKindProbes :: TestTree
validationSourceKindProbes =
  probes
    "native_tx_compact.validation_source_kind_v1.mint"
    (plam $ \a -> pvalidationSourceKindV1 (pasInt # pat 0 a) (\case Normal -> pconstrOf 0 []; Forced -> pconstrOf 1 []))
    [
      ( "valid kinds"
      , [ ProbeCase "cost: normal (0)" [I 0] (Returns (Constr 0 []))
        , ProbeCase "cost: forced (1)" [I 1] (Returns (Constr 1 []))
        ]
      )
    ,
      ( "unknown kinds"
      , [ ProbeCase ("kind " <> show k) [I k] Fails | k <- [-100, -1, 2, 255] ]
      )
    ]

-- Model sanity and runtime-Int rejection checks ---------------------------------

evalPort :: Script -> [Data] -> Maybe Data
evalPort script args =
  case evalScript' limit (applyArguments script args) of
    (Right (Script (UPLC.Program _ _ (UPLC.Constant _ (PLC.Some (PLC.ValueOf PLC.DefaultUniData v))))), _, _) -> Just v
    _ -> Nothing
  where
    limit = ExBudget (ExCPU 1_000_000_000_000) (ExMemory 1_000_000_000_000)

directChecks :: TestTree
directChecks =
  testGroup
    "model vectors and runtime-kind guards"
    [ testCase "literal CBOR vectors match the model" $ do
        encodeWitnessSetM (h 1) (h 2) (h 3) @?= Just ("\x83\x58\x20" <> h 1 <> "\x58\x20" <> h 2 <> "\x58\x20" <> h 3)
        encodeLengthsM (LengthsM 0 1 2 3 4 5 7 6 8) @?= Just "\x89\x00\x01\x02\x03\x04\x05\x06\x07\x08"
        encodeProofSourceM "" "\xaa" "\xbb\xcc" @?= "\x83\x40\x41\xaa\x42\xbb\xcc"
        assertBool "normal and forced commitments differ on equal bytes" (proofCommitmentM 0 "" "" "" /= proofCommitmentM 1 "" "" "")
    , testCase "pnativeTxIdV1 and pdefiniteBytesEncodedSize match the model" $ do
        let txIdS = compiled $ plam $ \b -> pB (pnativeTxIdV1 (pasByteStr # b))
            sizeS = compiled $ plam $ \n -> pI (pdefiniteBytesEncodedSize # (pasInt # n))
        evalPort txIdS [B baseBodyCbor] @?= fmap B (txIdM 1 baseBodyCbor)
        mapM_ (\n -> evalPort sizeS [I n] @?= fmap I (defBytesEncodedSizeM n)) [-1, 0, 23, 24, 255, 256, 65_535, 65_536, 2 ^ (32 :: Int)]
    , testCase "pdecodeTxCompactViewV1Of Normal matches the model" $ do
        let s = compiled $ plam $ \c -> pdecodeTxCompactViewV1Of Normal (pasByteStr # c) pviewTo
        evalPort s [B baseNormalCbor] @?= decodeViewM 0 baseNormalCbor
        evalPort s [B baseForcedCbor] @?= Nothing
    , testCase "runtime-kind variants reject kinds outside 0 and 1" $ do
        let dec = compiled $ plam $ \k c -> pdecodeTxCompactViewV1 (pasInt # k) (pasByteStr # c) pviewTo
            ver = compiled $ plam $ \k tid c w l -> pverifyTxProofSourceV1 (pasInt # k) (pasByteStr # tid) (pasByteStr # c) (pasByteStr # w) (pasByteStr # l) (\v ws -> pproofSourceTo (pasByteStr # tid) v ws)
            com = compiled $ plam $ \k c w l -> pB (ptxProofCommitmentV1 (pasInt # k) (pasByteStr # c) (pasByteStr # w) (pasByteStr # l))
        mapM_
          ( \bad -> do
              evalPort dec [I bad, B baseNormalCbor] @?= Nothing
              evalPort ver [I bad, B baseTxId, B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] @?= Nothing
              evalPort com [I bad, B baseNormalCbor, B baseWitCbor, B baseLengthsCbor] @?= Nothing
          )
          [-1, 2, 255]
    ]

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "native-tx compact sources"
    [ directChecks
    , txIdProbes
    , encodeBodyProbes
    , encodeCompactProbes
    , encodeWitnessSetProbes
    , encodeLengthsProbes
    , decodeLengthsProbes
    , ledgerTxSizeProbes
    , minFeeProbes
    , decodeNativeCompactProbes
    , decodeForcedCompactProbes
    , decodeTxCompactViewProbes
    , verifyNativeProofProbes
    , verifyForcedProofProbes
    , verifyTxProofSourceProbes
    , encodeProofSourceProbes
    , nativeCommitmentProbes
    , forcedCommitmentProbes
    , txCommitmentProbes
    , validationSourceKindProbes
    ]
