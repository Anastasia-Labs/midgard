{- | The first step of the @da_hash_preimage@ fault proof against the Aiken
build (together with the landed finalizer @da_hash_preimage/step_02@ in
"Validators.FaultProofs.Finalizers", the whole family).

Covers all five @VerdictV1@ outcomes (@MalformedSource@, @KeyMismatch@,
@MalformedProofSource@, @DerivedIdMismatch@, @NoViolation@), every boundary
selector from @da-hash-preimage/step-01.ak@ (including the @-1@ / @0@ /
@2^64-1@ / @2^64@ bounds, definite-list non-canonical source, 1-chunk 64-byte
indefinite byte string, forged witness-set hash, and the exact
@maximum_cardano_*@ golden), plus @cancelCases@, @continueCases@ and
@purposeCases@.
-}
module Validators.FaultProofs.DaHashPreimage (tests) where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.List (elemIndex, findIndex)
import Data.Word (Word64, Word8)
import Kernels.NativeTxSupport (be, blake, split)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.DaHashPreimage (daHashPreimageStep01, maxValidSourceLeafBytes)
import Midgard.Lib.Blake2bTrace (initialChaining256)
import Midgard.Lib.ScriptLanguageViews (emptyScriptIntegrityHash)
import Midgard.Scripts (compiled)
import Midgard.Validators.FaultProofs.Finalizers (daHashPreimageStep02)
import Plutarch.Script (Script, serialiseScript)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum, wallet)

-- Helpers ---------------------------------------------------------------------

hex :: String -> ByteString
hex = BS.pack . go
  where
    go (a : b : rest) = fromIntegral (digit a * 16 + digit b) : go rest
    go _ = []
    digit c = length (takeWhile (/= c) "0123456789abcdef")

hash28 :: Word8 -> ByteString
hash28 = bytes 28

serialise :: Data -> ByteString
serialise = fromBuiltin . Builtins.serialiseData . dataToBuiltinData

h32 :: ByteString -> ByteString
h32 b = "\x58\x20" <> b

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tn :: ByteString -> TokenName
tn = TokenName . toBuiltin

symbolBytes :: CurrencySymbol -> ByteString
symbolBytes (CurrencySymbol c) = fromBuiltin c

scriptAddress :: ByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

emptyRoot :: ByteString
emptyRoot = blake ""

countedRootFor :: Integer -> ByteString -> Integer -> ByteString
countedRootFor dom r n
  | n == 0 && r == emptyRoot = emptyRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialise (Constr dom []) <> r <> serialise (I n))

countedTxRoot :: ByteString -> Integer -> ByteString
countedTxRoot = countedRootFor 2

defBytes :: ByteString -> ByteString
defBytes b
  | n < 24 = BS.singleton (0x40 + fromIntegral n) <> b
  | n < 256 = BS.pack [0x58, fromIntegral n] <> b
  | otherwise = "\x59" <> be 2 (toInteger n) <> b
  where
    n = BS.length b

-- Canonical source fixtures ---------------------------------------------------

witnessSet0 :: ByteString
witnessSet0 = "\x83" <> foldMap (h32 . bytes 32) [0x41, 0x42, 0x43]

forgedWitnessSet :: ByteString
forgedWitnessSet = "\x83" <> foldMap (h32 . bytes 32) [0x99, 0x99, 0x99]

lengths0 :: ByteString
lengths0 = "\x89" <> BS.replicate 9 0

lengthsStartingWith :: Integer -> ByteString
lengthsStartingWith x = "\x89" <> serialise (I x) <> BS.replicate 8 0

mkCompactWithAux :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> Word8 -> (ByteString, ByteString)
mkCompactWithAux auxHash feeCbor startCbor endCbor netCbor code =
  let body =
        "\x8c"
          <> foldMap (h32 . bytes 32) [0x11, 0x12, 0x13]
          <> feeCbor
          <> startCbor
          <> endCbor
          <> foldMap (h32 . bytes 32) [0x14 .. 0x17]
          <> h32 auxHash
          <> netCbor
      tid = blake ("MidgardNativeTxBodyV1\x01" <> body)
      compact = "\x84\x01" <> body <> h32 (blake witnessSet0) <> BS.singleton code
   in (tid, compact)

mkCompact :: ByteString -> ByteString -> ByteString -> ByteString -> Word8 -> (ByteString, ByteString)
mkCompact = mkCompactWithAux emptyScriptIntegrityHash

baseTxId, baseCompact :: ByteString
(baseTxId, baseCompact) = mkCompact "\x18\xc8" "\x20" "\x20" "\x00" 0

sourceLeaf :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString
sourceLeaf tid compact ws lens = serialise (Constr 0 [B tid, Constr 0 [B compact, B ws, B lens]])

noncanonicalDefListSource :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString
noncanonicalDefListSource tid compact ws lens =
  "\xd8\x79\x82" <> defBytes tid <> "\xd8\x79\x83" <> defBytes compact <> defBytes ws <> defBytes lens

foreignKey :: ByteString
foreignKey = bytes 32 0x99

maxU64 :: Integer
maxU64 = 18_446_744_073_709_551_615

-- Exact signed-cardano maximum fixture from da-hash-preimage/step-01.ak:490-500.
maxCardanoTxId, maxCardanoCompact, maxCardanoWitness, maxCardanoLengths :: ByteString
maxCardanoTxId = hex "f5f996b9433cd5b58e08f0f6a65de8ab93b93c7d71a9d965166871deb0f72605"
maxCardanoCompact = hex "84018c5820d2de13bbfffe80e6db054d1577456ea75b28dea66b6aaed899d3dd4c54faecab582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c05820a7774afe7dd2957973cf90d95c0f9d3a56bb72356a4d2e3cd57e11654505c3801a000de2ec2020582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c0582045b0cfc220ceec5b7c1c62c4d4193d38e4eba48e8815729ce75f9c0ab0e4c1c05820e650a24c14c0e6a48877805b4185f8ff2ee711e964e6aa63ce05c29ddeb1bd26582001f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab5318ff5820fe9cbd2aa7dde86cac94b8047c6ba073e1ea7ffbcbf6a939f83b6eb8466c922600"
maxCardanoWitness = hex "835820e09b6f4823d7127b1759a6ee84e54f18ca19c061ed6fbeea403e5a3040bba98d582065fddcafe70161066b6a2a5cb713ec4fb52a1e2d94c729ac7b9c8e26e5b0c0d7582048c9573caee7147b9cb991e575dd5e203cf09c52dda6dc6701976f1f72e81918"
maxCardanoLengths = hex "89192e6b0118300101011718681914e5"

-- Parameters & L1 context -----------------------------------------------------

nextHash, hubHash, sqHash, ownScript :: ByteString
nextHash = hash28 0x53
hubHash = hash28 0x11
sqHash = hash28 0x22
ownScript = hash28 0x5c

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

step1Params :: CurrencySymbol -> [Data]
step1Params thread = [B nextHash, B (symbolBytes thread), B hubHash]

headerHash, threadTokenName :: ByteString
headerHash = hash28 0x5a
threadTokenName = BS.pack [0, 0, 0, 3] <> headerHash

threadLovelace :: Integer
threadLovelace = 5_000_000

threadOut :: ByteString -> Data -> TxOut
threadOut at d = TxOut (scriptAddress at) (value threadLovelace [(threadCs, tn threadTokenName, 1)]) (inline d) Nothing

threadIn :: Data -> TxInInfo
threadIn = TxInInfo ownRef . threadOut ownScript

nextOut :: Data -> TxOut
nextOut = threadOut nextHash

hubRef, blockRef :: TxOutRef
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0

position :: Eq a => a -> [a] -> Integer
position x xs = maybe (error "not in the list") toInteger (elemIndex x xs)

inputAt :: Tx -> Integer
inputAt tx = position ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx))

outputAtAddr :: Address -> Tx -> Integer
outputAtAddr at tx = maybe 0 toInteger (findIndex (\o -> txOutAddress o == at) tx.outputs)

refAtIdx :: Tx -> TxOutRef -> Integer
refAtIdx tx r = position r (txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx))

spend :: [Data] -> String -> Expect -> Tx -> Data -> Case
spend parameters label expect tx redeemer =
  Case
    { name = label
    , params = parameters
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
    , expect
    }

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7a

header1 :: ByteString -> [Data]
header1 root =
  replicate 4 r31
    <> [B (countedTxRoot root 1)]
    <> replicate 4 r31
    <> fmap I [0, 0, 1, 0, 1, 1, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
    <> [B (hash28 0x0a), B (hash28 0x0c), I 1]
  where
    r31 = B (bytes 32 0x31)
    t0 = 1_700_000_000_000 :: Integer

hubIn :: ByteString -> TxInInfo
hubIn sq =
  TxInInfo hubRef $
    TxOut (scriptAddress hubHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)]) (inline (Constr 0 hubFields)) Nothing
  where
    misc = hash28 0x58
    hubFields = fmap B [misc, misc, misc, misc, sq, misc, misc, misc, misc, misc] <> replicate 11 (toData (scriptAddress misc)) <> [B misc, B misc, toData (scriptAddress misc)]

blockIn :: [Data] -> TxInInfo
blockIn header =
  TxInInfo blockRef $
    TxOut
      (scriptAddress sqHash)
      (value 2_000_000 [(cs sqHash, tn ("MBLC" <> headerHash), 1)])
      (inline (Constr 0 [Constr 1 [Constr 0 [Constr 0 header, I 1_700_000_000_000, B (bytes 32 0xdc), none, none]], none]))
      Nothing

phasCred :: Credential
phasCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash))

sampleProof :: Data
sampleProof = List [Constr 0 [I 0, B (bytes 128 0x0b)]]

verdictState :: Integer -> Data
verdictState tag = stepDatum (some (Constr 0 [Constr tag []]))

leafTx :: ByteString -> ByteString -> ByteString -> Data -> Tx
leafTx root key val outState =
  emptyTx
    { inputs = [threadIn (stepDatum none)]
    , referenceInputs = [hubIn sqHash, blockIn (header1 root)]
    , outputs = [nextOut outState]
    , signatories = [prover]
    , withdrawals = [(phasCred, 0)]
    , redeemers = [(Rewarding phasCred, List [B root, B key, B val, sampleProof])]
    }

leafRed :: ByteString -> ByteString -> ByteString -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
leafRed root key val edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
   in Constr 1 [Constr 0 [I i, I o, I (refAtIdx tx hubRef), I (refAtIdx tx blockRef), B key, B val, B root, sampleProof]]

-- Cases -----------------------------------------------------------------------

step1Cases :: [Case]
step1Cases =
  cancelCases step1Params threadTokenName none
    <> continueCases "continue" (step1Params threadCs) threadCs threadTokenName validTx (leafRed txPhasRoot baseTxId validLeaf)
    <> [ -- Verdict 0: MalformedSource
         verdictCase "MalformedSource: raw garbage bytes" Accept foreignKey "\xde\xad\xbe\xef" 0
       , verdictCase "MalformedSource: definite-list non-canonical source" Accept baseTxId (noncanonicalDefListSource baseTxId baseCompact witnessSet0 lengths0) 0
       , verdictCase "MalformedSource: 31-byte embedded tx_id" Accept baseTxId (sourceLeaf (bytes 31 0xaa) baseCompact witnessSet0 lengths0) 0
       , verdictCase "MalformedSource: 1-chunk 64-byte indefinite byte string" Accept baseTxId ("\xd8\x79\x9f\x58\x20" <> baseTxId <> "\xd8\x79\x9f\x5f\x58\x40" <> bytes 64 0x11 <> "\xff" <> serialise (B witnessSet0) <> serialise (B lengths0) <> "\xff\xff") 0
       , verdictCase "MalformedSource: 128-byte chunked + empty trailing chunk" Accept baseTxId ("\xd8\x79\x9f\x58\x20" <> baseTxId <> "\xd8\x79\x9f\x5f\x58\x40" <> bytes 64 0x11 <> "\x58\x40" <> bytes 64 0x22 <> "\x40\xff" <> serialise (B witnessSet0) <> serialise (B lengths0) <> "\xff\xff") 0
       , verdictCase "MalformedSource: trailing byte after break" Accept baseTxId (validLeaf <> "\x00") 0
       , -- Verdict 1: KeyMismatch
         verdictCase "KeyMismatch: foreign committed key" Accept foreignKey validLeaf 1
       , -- Verdict 2: MalformedProofSource
         verdictCase "MalformedProofSource: garbage witness set" Accept baseTxId (sourceLeaf baseTxId baseCompact "\xde\xad\xbe\xef" lengths0) 2
       , verdictCase "MalformedProofSource: forged witness set hash" Accept baseTxId (sourceLeaf baseTxId baseCompact forgedWitnessSet lengths0) 2
       , verdictCase "MalformedProofSource: garbage field lengths" Accept baseTxId (sourceLeaf baseTxId baseCompact witnessSet0 "\xde\xad\xbe\xef") 2
       , verdictCase "MalformedProofSource: 64-bit+1 field length" Accept baseTxId (sourceLeaf baseTxId baseCompact witnessSet0 (lengthsStartingWith (maxU64 + 1))) 2
       , compactCase "MalformedProofSource: validity start -5" (mkCompact "\x18\xc8" (serialise (I (-5))) "\x20" "\x00" 0) 2
       , compactCase "MalformedProofSource: validity end -2" (mkCompact "\x18\xc8" "\x20" (serialise (I (-2))) "\x00" 0) 2
       , compactCase "MalformedProofSource: fee 2^64" (mkCompact (serialise (I (maxU64 + 1))) "\x20" "\x20" "\x00" 0) 2
       , compactCase "MalformedProofSource: validity start 2^64" (mkCompact "\x18\xc8" (serialise (I (maxU64 + 1))) "\x20" "\x00" 0) 2
       , compactCase "MalformedProofSource: validity end 2^64" (mkCompact "\x18\xc8" "\x00" (serialise (I (maxU64 + 1))) "\x00" 0) 2
       , compactCase "MalformedProofSource: invalid network_id 2" (mkCompact "\x18\xc8" "\x20" "\x20" "\x02" 0) 2
       , compactCase "MalformedProofSource: invalid validity_code 2" (mkCompact "\x18\xc8" "\x20" "\x20" "\x00" 2) 2
       , compactCase "MalformedProofSource: non-minimal fee 0x18 0x00" (mkCompact "\x18\x00" "\x20" "\x20" "\x00" 0) 2
       , compactCase "MalformedProofSource: non-null auxiliary_data_hash (NIFP-05)" (mkCompactWithAux (bytes 32 0x18) "\x18\xc8" "\x20" "\x20" "\x00" 0) 2
       , let (tidAux, cAux) = mkCompactWithAux (bytes 32 0x18) "\x18\xc8" "\x20" "\x20" "\x00" 0
          in verdictCase "NIFP-05: non-null auxiliary_data_hash cannot claim NoViolation" Reject tidAux (sourceLeaf tidAux cAux witnessSet0 lengths0) 4
       , -- Verdict 3: DerivedIdMismatch
         verdictCase "DerivedIdMismatch: key == embedded /= derived body hash" Accept foreignKey (sourceLeaf foreignKey baseCompact witnessSet0 lengths0) 3
       , -- Verdict 4: NoViolation (boundaries + Aiken maximum_cardano golden)
         compactCase "NoViolation: validity bounds (0, -1)" (mkCompact "\x18\xc8" "\x00" "\x20" "\x00" 0) 4
       , compactCase "NoViolation: validity bounds (0, 2^64-1)" (mkCompact "\x18\xc8" "\x00" (serialise (I maxU64)) "\x00" 0) 4
       , compactCase "NoViolation: fee 2^64-1" (mkCompact (serialise (I maxU64)) "\x20" "\x20" "\x00" 0) 4
       , compactCase "NoViolation: validity start 2^64-1, network 255, code 1" (mkCompact "\x00" (serialise (I maxU64)) "\x20" "\x18\xff" 1) 4
       , verdictCase
           "NoViolation: 64-bit field length 2^64-1"
           (AikenDefect "Item 5a: declared field length > 32,768 rejected as MalformedProofSource (Verdict 2); Aiken accepted up to 2^64-1")
           baseTxId
           (sourceLeaf baseTxId baseCompact witnessSet0 (lengthsStartingWith maxU64))
           4
       , verdictCase "NoViolation: max valid field length 32,768" Accept baseTxId (sourceLeaf baseTxId baseCompact witnessSet0 (lengthsStartingWith 32_768)) 4
       , verdictCase "NoViolation: Aiken maximum_cardano golden" Accept maxCardanoTxId (sourceLeaf maxCardanoTxId maxCardanoCompact maxCardanoWitness maxCardanoLengths) 4
       , -- Rejecting cases
         verdictCase "fabricated verdict (KeyMismatch on valid leaf) rejected" Reject baseTxId validLeaf 1
       , spend (step1Params threadCs) "forged transactions_root rejected" Reject forgedRootTx (leafRed txPhasRoot baseTxId validLeaf id forgedRootTx)
       , spend (step1Params threadCs) "output state extra field rejected" Reject (validTx {outputs = [nextOut (stepDatum (some (Constr 0 [Constr 4 [], I 9])))]}) (leafRed txPhasRoot baseTxId validLeaf id validTx)
       , spend (step1Params threadCs) "wrong phas claim rejected" Reject (validTx {redeemers = [(Rewarding phasCred, List [B txPhasRoot, B baseTxId, B "wrong", sampleProof])]}) (leafRed txPhasRoot baseTxId validLeaf id validTx)
       ]
  where
    validLeaf = sourceLeaf baseTxId baseCompact witnessSet0 lengths0
    validTx = leafTx txPhasRoot baseTxId validLeaf (verdictState 4)
    forgedRootTx = leafTx (bytes 32 0xee) baseTxId validLeaf (verdictState 4)
    verdictCase label expect key val tag =
      let tx = leafTx txPhasRoot key val (verdictState tag)
       in spend (step1Params threadCs) label expect tx (leafRed txPhasRoot key val id tx)
    compactCase label (tid, c) tag =
      verdictCase label Accept tid (sourceLeaf tid c witnessSet0 lengths0) tag

-- Phase 6 Items 4 & 5a (direct Plutarch L1-completability tests) --------------

blake2bIv :: [Word64]
blake2bIv =
  [ 0x6a09e667f3bcc908
  , 0xbb67ae8584caa73b
  , 0x3c6ef372fe94f82b
  , 0xa54ff53a5f1d36f1
  , 0x510e527fade682d1
  , 0x9b05688c2b3e6c1f
  , 0x1f83d9abfb41bd6b
  , 0x5be0cd19137e2179
  ]

blake2bSigma :: [[Int]]
blake2bSigma =
  [ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]
  , [14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3]
  , [11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4]
  , [7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8]
  , [9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13]
  , [2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9]
  , [12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11]
  , [13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10]
  , [6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5]
  , [10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0]
  ]

getW64LE :: ByteString -> Int -> Word64
getW64LE bs off = foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index bs (off + i))) 0 [0 .. 7]

putW64LE :: Word64 -> ByteString
putW64LE w = BS.pack [fromIntegral (w `shiftR` (8 * i)) | i <- [0 .. 7]]

gMix :: Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> (Word64, Word64, Word64, Word64)
gMix a b c d x y =
  let a1 = a + b + x
      d1 = rotateR (d `xor` a1) 32
      c1 = c + d1
      b1 = rotateR (b `xor` c1) 24
      a2 = a1 + b1 + y
      d2 = rotateR (d1 `xor` a2) 16
      c2 = c1 + d2
      b2 = rotateR (b1 `xor` c2) 63
   in (a2, b2, c2, d2)

compressBlock :: ByteString -> ByteString -> Integer -> Bool -> ByteString
compressBlock cv block compressed isFinal =
  let h = [getW64LE cv (8 * i) | i <- [0 .. 7]]
      m = [getW64LE block (8 * i) | i <- [0 .. 15]]
      tLo = fromIntegral compressed :: Word64
      tHi = fromIntegral (compressed `shiftR` 64) :: Word64
      vInit =
        ( h !! 0, h !! 1, h !! 2, h !! 3
        , h !! 4, h !! 5, h !! 6, h !! 7
        , blake2bIv !! 0, blake2bIv !! 1, blake2bIv !! 2, blake2bIv !! 3
        , (blake2bIv !! 4) `xor` tLo
        , (blake2bIv !! 5) `xor` tHi
        , if isFinal then complement (blake2bIv !! 6) else blake2bIv !! 6
        , blake2bIv !! 7
        )
      stepRound (v0, v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15) r =
        let s = blake2bSigma !! (r `mod` 10)
            mi i = m !! (s !! i)
            (a0, b0, c0, d0) = gMix v0 v4 v8 v12 (mi 0) (mi 1)
            (a1, b1, c1, d1) = gMix v1 v5 v9 v13 (mi 2) (mi 3)
            (a2, b2, c2, d2) = gMix v2 v6 v10 v14 (mi 4) (mi 5)
            (a3, b3, c3, d3) = gMix v3 v7 v11 v15 (mi 6) (mi 7)
            (e0, f5, g10, h15) = gMix a0 b1 c2 d3 (mi 8) (mi 9)
            (e1, f6, g11, h12) = gMix a1 b2 c3 d0 (mi 10) (mi 11)
            (e2, f7, g8, h13) = gMix a2 b3 c0 d1 (mi 12) (mi 13)
            (e3, f4, g9, h14) = gMix a3 b0 c1 d2 (mi 14) (mi 15)
         in (e0, e1, e2, e3, f4, f5, f6, f7, g8, g9, g10, g11, h12, h13, h14, h15)
      (w0, w1, w2, w3, w4, w5, w6, w7, w8, w9, w10, w11, w12, w13, w14, w15) =
        foldl stepRound vInit [0 .. 11]
      ws = [w0, w1, w2, w3, w4, w5, w6, w7]
      wsHi = [w8, w9, w10, w11, w12, w13, w14, w15]
   in mconcat [putW64LE (hi `xor` lo `xor` hiW) | (hi, lo, hiW) <- zip3 h ws wsHi]

advanceBlake2b256 :: ByteString -> Integer -> Integer -> ByteString -> (ByteString, Integer)
advanceBlake2b256 cv0 cur0 totalLen batch = go 0 cur0 cv0
  where
    batchLen = BS.length batch
    go off cur cv
      | off == batchLen = (cv, cur)
      | cur + 128 < totalLen =
          let blk = BS.take 128 (BS.drop off batch)
              cv' = compressBlock cv blk (cur + 128) False
           in go (off + 128) (cur + 128) cv'
      | otherwise =
          let remBs = BS.drop off batch
              padded = remBs <> BS.replicate (128 - BS.length remBs) 0
              cv' = compressBlock cv padded totalLen True
           in (cv', totalLen)

singleLeafRoot :: ByteString -> ByteString -> ByteString
singleLeafRoot k v = blake (BS.cons 0xff (blake k) <> blake v)

chunkedVerifyCred :: Credential
chunkedVerifyCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

rawChunkIn :: TxOutRef -> ByteString -> TxInInfo
rawChunkIn ref bs = TxInInfo ref (TxOut wallet (adaValue 2_000_000) (inline (B bs)) Nothing)

redeemerAt :: Tx -> ScriptPurpose -> Integer
redeemerAt tx p = position p (fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx {redeemers = (Spending ownRef, I 0) : tx.redeemers})))

assertBudgetAccept :: Script -> [Data] -> Tx -> Data -> IO ()
assertBudgetAccept script params tx redeemer = do
  let ctx = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
  case evaluated script (params <> [toData ctx]) of
    (Just _, ExBudget cpu mem) -> do
      assertBool ("CPU " <> show (units cpu) <> " exceeds L1 10B cap") (units cpu < 10_000_000_000)
      assertBool ("MEM " <> show (units mem) <> " exceeds L1 14M cap") (units mem < 14_000_000)
      let payloadBytes = BS.length (serialise redeemer)
      assertBool ("redeemer " <> show payloadBytes <> " B exceeds realistic L1 tx size cap") (payloadBytes < 14_000)
    (Nothing, _) -> assertFailure "expected Plutarch script to accept"

assertBudgetReject :: Script -> [Data] -> Tx -> Data -> IO ()
assertBudgetReject script params tx redeemer = do
  let ctx = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
  case evaluated script (params <> [toData ctx]) of
    (Nothing, _) -> pure ()
    (Just _, _) -> assertFailure "expected Plutarch script to reject"

phase6Tests :: TestTree
phase6Tests =
  testGroup
    "Phase 6 Items 4 & 5a (oversized leaves & declared-length bound)"
    [ testCase "compiled step_01 size stays well under Cardano 15,872 B cap" $ do
        let sz = SBS.length (serialiseScript step1Script)
        assertBool ("da_hash_preimage/step_01 compiled size " <> show sz <> " >= 15,872 B") (sz < 15_872)
    , testCase "Item 5a: declared field length 32,769 -> Verdict 2 (MalformedProofSource) & step_02 finalizes" $ do
        let leaf32769 = sourceLeaf baseTxId baseCompact witnessSet0 (lengthsStartingWith 32_769)
            tx1 = leafTx txPhasRoot baseTxId leaf32769 (verdictState 2)
        assertBudgetAccept step1Script params1 tx1 (leafRed txPhasRoot baseTxId leaf32769 id tx1)
        let txBad = leafTx txPhasRoot baseTxId leaf32769 (verdictState 4)
        assertBudgetReject step1Script params1 txBad (leafRed txPhasRoot baseTxId leaf32769 id txBad)
        -- Step 02 finalizer accepts Verdict 2
        let proofOut = TxOut roles.proofAddress (value threadLovelace [(roles.proofPolicy, tn threadTokenName, 1)]) (inline (Constr 0 [B (fromBuiltin (getPubKeyHash prover))])) Nothing
            base2 =
              emptyTx
                { inputs = [threadIn (verdictState 2)]
                , outputs = [proofOut]
                , mint = [(roles.threadPolicy, tn threadTokenName, -1), (roles.proofPolicy, tn threadTokenName, 1)]
                , redeemers =
                    [ (Minting roles.threadPolicy, Constr 1 [B threadTokenName])
                    , (Minting roles.proofPolicy, I 0)
                    ]
                }
            proofRed = Constr 0 [B threadTokenName, I (redeemerAt base2 (Minting roles.threadPolicy))]
            tx2 = base2 {redeemers = (Minting roles.proofPolicy, proofRed) : [x | x <- base2.redeemers, fst x /= Minting roles.proofPolicy]}
            red2 = Constr 1 [Constr 0 [I (inputAt tx2), I (outputAtAddr roles.proofAddress tx2), I (redeemerAt tx2 (Minting roles.proofPolicy))]]
        assertBudgetAccept step2Script params2 tx2 red2
    , testCase "Item 5a: declared field length 2^64-1 -> Verdict 2 (MalformedProofSource)" $ do
        let leafMax = sourceLeaf baseTxId baseCompact witnessSet0 (lengthsStartingWith maxU64)
            tx1 = leafTx txPhasRoot baseTxId leafMax (verdictState 2)
        assertBudgetAccept step1Script params1 tx1 (leafRed txPhasRoot baseTxId leafMax id tx1)
    , testCase "Item 4 Arm 1: 16,500 B garbage leaf (2 ref-input chunks, InlineProof) -> Verdict 0" $ do
        let leaf = BS.pack (take 16_500 (cycle [0xde, 0xad, 0xbe, 0xef, 0x42]))
            (tx, red) = arm1InlineTx foreignKey leaf 0
        assertBudgetAccept step1Script params1 tx red
    , testCase "Item 4 Arm 1: 45,444 B garbage leaf (3 full ref-input chunks, InlineProof) -> Verdict 0" $ do
        let leaf = BS.pack (take 45_444 (cycle [0x13, 0x37, 0xc0, 0xde, 0x99]))
            (tx, red) = arm1InlineTx foreignKey leaf 0
        assertBudgetAccept step1Script params1 tx red
    , testCase "Item 4 Arm 1: 45,444 B garbage leaf (3 chunks, delegated PublishedChunkProof) -> Verdict 0" $ do
        let leaf = BS.pack (take 45_444 (cycle [0x51, 0xa2, 0x73]))
            valHash = blake leaf
            root = singleLeafRoot foreignKey leaf
            chunks = split leaf
            cRefs = [refAt 0x48 n | (n, _) <- zip [0 ..] chunks]
            proofIndices = List [I 99]
            claim = Constr 0 [Constr 0 [], B root, B foreignKey, B valHash, proofIndices]
            tx =
              emptyTx
                { inputs = [threadIn (stepDatum none)]
                , referenceInputs = [hubIn sqHash, blockIn (header1 root)] <> zipWith rawChunkIn cRefs chunks
                , outputs = [nextOut (verdictState 0)]
                , signatories = [prover]
                , withdrawals = [(chunkedVerifyCred, 0)]
                , redeemers = [(Rewarding chunkedVerifyCred, claim)]
                }
            red =
              Constr
                1
                [ Constr
                    1
                    [ I (inputAt tx)
                    , I (outputAtAddr (scriptAddress nextHash) tx)
                    , I (refAtIdx tx hubRef)
                    , I (refAtIdx tx blockRef)
                    , B foreignKey
                    , B valHash
                    , B root
                    , Constr 1 [Constr 0 [proofIndices]]
                    , List (I . refAtIdx tx <$> cRefs)
                    ]
                ]
        assertBudgetAccept step1Script params1 tx red
    , testCase "Item 4 Arm 1: <= 592 B valid leaf runs full adjudication (Verdict 4, rejects Verdict 0)" $ do
        let validLeaf = sourceLeaf baseTxId baseCompact witnessSet0 lengths0
        assertBool "validLeaf <= maxValidSourceLeafBytes" (toInteger (BS.length validLeaf) <= maxValidSourceLeafBytes)
        let (tx4, red4) = arm1InlineTx baseTxId validLeaf 4
        assertBudgetAccept step1Script params1 tx4 red4
        let (tx0, red0) = arm1InlineTx baseTxId validLeaf 0
        assertBudgetReject step1Script params1 tx0 red0
    , testCase "Item 4 Arm 1 negatives: wrong valHash, forged root, empty chunks, non-None state" $ do
        let leaf = BS.replicate 16_500 0xab
            valHash = blake leaf
            root = singleLeafRoot foreignKey leaf
            chunks = split leaf
            cRefs = [refAt 0x48 n | (n, _) <- zip [0 ..] chunks]
            baseT =
              emptyTx
                { inputs = [threadIn (stepDatum none)]
                , referenceInputs = [hubIn sqHash, blockIn (header1 root)] <> zipWith rawChunkIn cRefs chunks
                , outputs = [nextOut (verdictState 0)]
                , signatories = [prover]
                }
            mkR vh rt idxs =
              Constr
                1
                [ Constr
                    1
                    [ I (inputAt baseT)
                    , I (outputAtAddr (scriptAddress nextHash) baseT)
                    , I (refAtIdx baseT hubRef)
                    , I (refAtIdx baseT blockRef)
                    , B foreignKey
                    , B vh
                    , B rt
                    , Constr 0 [List []]
                    , List (I <$> idxs)
                    ]
                ]
            goodIdxs = refAtIdx baseT <$> cRefs
        -- Wrong valHash (chunks don't match)
        assertBudgetReject step1Script params1 baseT (mkR (bytes 32 0xee) root goodIdxs)
        -- Forged root
        let badRootTx = baseT {referenceInputs = [hubIn sqHash, blockIn (header1 (bytes 32 0xdd))] <> zipWith rawChunkIn cRefs chunks}
        assertBudgetReject step1Script params1 badRootTx (mkR valHash (bytes 32 0xdd) goodIdxs)
        -- Empty chunk list
        assertBudgetReject step1Script params1 baseT (mkR valHash root [])
        -- Non-None prior state
        let nonNoneTx = baseT {inputs = [threadIn (stepDatum (some (Constr 1 [B valHash, B initialChaining256, I 128, I 16_500])))]}
        assertBudgetReject step1Script params1 nonNoneTx (mkR valHash root goodIdxs)
    , testCase "Item 4 Arm 2: 600 B non-128-aligned leaf full 3-hop Blake2b-256 trace -> Verdict 0" $ do
        let leaf600 = BS.pack (take 600 (cycle [0x31, 0x41, 0x59, 0x26, 0x53, 0x58, 0x97]))
            valHash = blake leaf600
            root = singleLeafRoot foreignKey leaf600
            (cv1, cur1) = advanceBlake2b256 initialChaining256 0 600 (BS.take 128 leaf600)
            (cv2, cur2) = advanceBlake2b256 cv1 cur1 600 (BS.take 256 (BS.drop 128 leaf600))
            (cv3, cur3) = advanceBlake2b256 cv2 cur2 600 (BS.drop 384 leaf600)
        assertEqual "ref Blake2b-256 matches Builtins.blake2b_256 on 600 B" valHash (BS.take 32 cv3)
        assertEqual "final cursor" 600 cur3
        -- Hop 1: Start (0 -> 128)
        let st1 = Constr 1 [B valHash, B cv1, I cur1, I 600]
            tx1 =
              emptyTx
                { inputs = [threadIn (stepDatum none)]
                , referenceInputs = [hubIn sqHash, blockIn (header1 root)]
                , outputs = [threadOut ownScript (stepDatum (some st1))]
                , signatories = [prover]
                }
            red1 =
              Constr
                1
                [ Constr
                    2
                    [ I (inputAt tx1)
                    , I (outputAtAddr (scriptAddress ownScript) tx1)
                    , I (refAtIdx tx1 hubRef)
                    , I (refAtIdx tx1 blockRef)
                    , B foreignKey
                    , B valHash
                    , B root
                    , Constr 0 [List []]
                    , I 600
                    , B (BS.take 128 leaf600)
                    ]
                ]
        assertBudgetAccept step1Script params1 tx1 red1
        -- Hop 2: Step (128 -> 384, 2 blocks = 256 B)
        let st2 = Constr 1 [B valHash, B cv2, I cur2, I 600]
            tx2 =
              emptyTx
                { inputs = [threadIn (stepDatum (some st1))]
                , outputs = [threadOut ownScript (stepDatum (some st2))]
                , signatories = [prover]
                }
            red2 = Constr 1 [Constr 2 [I 0, I 0, B (BS.take 256 (BS.drop 128 leaf600))]]
        assertBudgetAccept step1Script params1 tx2 red2
        -- Hop 3: Final Step (384 -> 600, 1 full block + 88 B zero-padded final block -> Verdict 0 at nextHash)
        let tx3 =
              emptyTx
                { inputs = [threadIn (stepDatum (some st2))]
                , outputs = [nextOut (verdictState 0)]
                , signatories = [prover]
                }
            red3 = Constr 1 [Constr 2 [I 0, I 0, B (BS.drop 384 leaf600)]]
        assertBudgetAccept step1Script params1 tx3 red3
    , testCase "Item 4 Arm 2: 65,536 B (> 60 KB) 128-aligned leaf Start + mid Step + final Step -> Verdict 0" $ do
        let leaf64k = BS.pack (take 65_536 (cycle [0xaa, 0x55, 0x0f, 0xf0, 0x12, 0x34, 0x56]))
            valHash = blake leaf64k
            root = singleLeafRoot foreignKey leaf64k
            (cv1, cur1) = advanceBlake2b256 initialChaining256 0 65_536 (BS.take 128 leaf64k)
            (cvMid0, curMid0) = advanceBlake2b256 initialChaining256 0 65_536 (BS.take 32_768 leaf64k)
            (cvMid1, curMid1) = advanceBlake2b256 cvMid0 curMid0 65_536 (BS.take 256 (BS.drop 32_768 leaf64k))
            (cvPreFinal, curPreFinal) = advanceBlake2b256 cvMid1 curMid1 65_536 (BS.take (65_408 - 33_024) (BS.drop 33_024 leaf64k))
            (cvFinal, curFinal) = advanceBlake2b256 cvPreFinal curPreFinal 65_536 (BS.drop 65_408 leaf64k)
        assertEqual "ref Blake2b-256 matches Builtins.blake2b_256 on 65,536 B" valHash (BS.take 32 cvFinal)
        assertEqual "final cursor 65,536" 65_536 curFinal
        -- Start with delegated PublishedChunkProof
        let proofIndices = List [I 7]
            claim = Constr 0 [Constr 0 [], B root, B foreignKey, B valHash, proofIndices]
            st1 = Constr 1 [B valHash, B cv1, I cur1, I 65_536]
            txStart =
              emptyTx
                { inputs = [threadIn (stepDatum none)]
                , referenceInputs = [hubIn sqHash, blockIn (header1 root)]
                , outputs = [threadOut ownScript (stepDatum (some st1))]
                , signatories = [prover]
                , withdrawals = [(chunkedVerifyCred, 0)]
                , redeemers = [(Rewarding chunkedVerifyCred, claim)]
                }
            redStart =
              Constr
                1
                [ Constr
                    2
                    [ I (inputAt txStart)
                    , I (outputAtAddr (scriptAddress ownScript) txStart)
                    , I (refAtIdx txStart hubRef)
                    , I (refAtIdx txStart blockRef)
                    , B foreignKey
                    , B valHash
                    , B root
                    , Constr 1 [Constr 0 [proofIndices]]
                    , I 65_536
                    , B (BS.take 128 leaf64k)
                    ]
                ]
        assertBudgetAccept step1Script params1 txStart redStart
        -- Mid Step (32,768 -> 33,024, 2 blocks = 256 B)
        let txMid =
              emptyTx
                { inputs = [threadIn (stepDatum (some (Constr 1 [B valHash, B cvMid0, I curMid0, I 65_536])))]
                , outputs = [threadOut ownScript (stepDatum (some (Constr 1 [B valHash, B cvMid1, I curMid1, I 65_536])))]
                , signatories = [prover]
                }
        assertBudgetAccept step1Script params1 txMid (Constr 1 [Constr 2 [I 0, I 0, B (BS.take 256 (BS.drop 32_768 leaf64k))]])
        -- Final Step (65,408 -> 65,536 -> Verdict 0 at nextHash)
        let txEnd =
              emptyTx
                { inputs = [threadIn (stepDatum (some (Constr 1 [B valHash, B cvPreFinal, I curPreFinal, I 65_536])))]
                , outputs = [nextOut (verdictState 0)]
                , signatories = [prover]
                }
        assertBudgetAccept step1Script params1 txEnd (Constr 1 [Constr 2 [I 0, I 0, B (BS.drop 65_408 leaf64k)]])
    , testCase "Item 4 Arm 2 negatives: <= 592 B, wrong digest, unaligned batch, truncated final, empty batch, wrong script" $ do
        let leaf592 = BS.replicate 592 0x77
            vh592 = blake leaf592
            rt592 = singleLeafRoot foreignKey leaf592
            (cv592, cur592) = advanceBlake2b256 initialChaining256 0 592 (BS.take 128 leaf592)
            txTooShort =
              emptyTx
                { inputs = [threadIn (stepDatum none)]
                , referenceInputs = [hubIn sqHash, blockIn (header1 rt592)]
                , outputs = [threadOut ownScript (stepDatum (some (Constr 1 [B vh592, B cv592, I cur592, I 592])))]
                , signatories = [prover]
                }
            redTooShort =
              Constr 1 [Constr 2 [I 0, I 0, I (refAtIdx txTooShort hubRef), I (refAtIdx txTooShort blockRef), B foreignKey, B vh592, B rt592, Constr 0 [List []], I 592, B (BS.take 128 leaf592)]]
        assertBudgetReject step1Script params1 txTooShort redTooShort
        -- Wrong digest on final block
        let leaf600 = BS.replicate 600 0x44
            vh600 = blake leaf600
            (cvPre, curPre) = advanceBlake2b256 initialChaining256 0 600 (BS.take 512 leaf600)
            stPre = Constr 1 [B vh600, B cvPre, I curPre, I 600]
            txFinal = emptyTx {inputs = [threadIn (stepDatum (some stPre))], outputs = [nextOut (verdictState 0)], signatories = [prover]}
        -- Tampered final byte -> digest mismatch
        assertBudgetReject step1Script params1 txFinal (Constr 1 [Constr 2 [I 0, I 0, B (BS.replicate 88 0x45)]])
        -- Truncated final block (50 B instead of 88 B)
        assertBudgetReject step1Script params1 txFinal (Constr 1 [Constr 2 [I 0, I 0, B (BS.replicate 50 0x44)]])
        -- Empty batch
        assertBudgetReject step1Script params1 txFinal (Constr 1 [Constr 2 [I 0, I 0, B ""]])
        -- Final hop sent to ownScript instead of nextHash
        let txWrongFinalScript = txFinal {outputs = [threadOut ownScript (verdictState 0)]}
        assertBudgetReject step1Script params1 txWrongFinalScript (Constr 1 [Constr 2 [I 0, I 0, B (BS.drop 512 leaf600)]])
        -- Non-128B non-final batch (150 B from cur = 0 on total = 600)
        let st0 = Constr 1 [B vh600, B initialChaining256, I 0, I 600]
            txUnaligned = emptyTx {inputs = [threadIn (stepDatum (some st0))], outputs = [threadOut ownScript (stepDatum (some st0))], signatories = [prover]}
        assertBudgetReject step1Script params1 txUnaligned (Constr 1 [Constr 2 [I 0, I 0, B (BS.take 150 leaf600)]])
        -- Intermediate hop sent to nextHash instead of ownScript
        let (cv1, cur1) = advanceBlake2b256 initialChaining256 0 600 (BS.take 128 leaf600)
            txWrongMidScript =
              emptyTx
                { inputs = [threadIn (stepDatum (some st0))]
                , outputs = [nextOut (stepDatum (some (Constr 1 [B vh600, B cv1, I cur1, I 600])))]
                , signatories = [prover]
                }
        assertBudgetReject step1Script params1 txWrongMidScript (Constr 1 [Constr 2 [I 0, I 0, B (BS.take 128 leaf600)]])
    , testCase "Arm 3 NIFP-08: malformed OperatorVerdictV1 in forced_transactions_root -> Verdict 0" $ do
        let src = Constr 0 [B baseCompact, B witnessSet0, B lengths0]
            badValidWithField = serialise (Constr 0 [B baseTxId, src, Constr 0 [I 0]])
            badReasonTag49 = serialise (Constr 0 [B baseTxId, src, Constr 1 [Constr 49 []]])
            badPlutusKind2 = serialise (Constr 0 [B baseTxId, src, Constr 1 [Constr 48 [I 2, I 0, I 1]]])
            goodValid = serialise (Constr 0 [B baseTxId, src, Constr 0 []])
            goodInvalid = serialise (Constr 0 [B baseTxId, src, Constr 1 [Constr 6 []]])
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 2 1 foreignKey badValidWithField)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 2 1 foreignKey badReasonTag49)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 2 1 foreignKey badPlutusKind2)
        uncurry (assertBudgetReject step1Script params1) (arm3Sub0Tx 2 1 foreignKey goodValid)
        uncurry (assertBudgetReject step1Script params1) (arm3Sub0Tx 2 1 foreignKey goodInvalid)
    , testCase "Arm 3 NIFP-08: non-Data 0xff & schema checks in transition_trace_root -> Verdict 0" $ do
        let goodStep = serialise (Constr 0 [I 1, I 0, Constr 2 [B baseTxId], Constr 2 [], B (bytes 32 0xaa), B (bytes 32 0xbb), I 0, I 0])
            badPhaseStep = serialise (Constr 0 [I 1, I 0, Constr 2 [B baseTxId], Constr 1 [], B (bytes 32 0xaa), B (bytes 32 0xbb), I 0, I 0])
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 3 4 (serialise (I 0)) "\xff")
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 3 4 (serialise (I 0)) badPhaseStep)
        uncurry (assertBudgetReject step1Script params1) (arm3Sub0Tx 3 4 (serialise (I 0)) goodStep)
    , testCase "Arm 3 NIFP-08: oversized 16,385 B deposits_root leaf (subArm 0 chunks + subArm 1 streaming) & 15,000 B subArm 2 RefInlineData" $ do
        let leafOver = BS.pack (take 16_385 (cycle [0xab, 0xcd, 0xef, 0x01, 0x23]))
            valHash = blake leafOver
            root = singleLeafRoot foreignKey leafOver
            goodDeposit = serialise (Constr 0 [Constr 0 [Constr 0 [B (hash28 0x11)], Constr 1 []], I 0, Constr 1 []])
            goodBigDeposit = Constr 0 [Constr 0 [Constr 0 [B (hash28 0x11)], Constr 1 []], I 0, Constr 0 [List (B (BS.replicate 14_000 0xbb) : replicate 512 (I 3))]]
            badBigDeposit = Constr 0 [Constr 0 [Constr 0 [B (hash28 0x11)], Constr 1 []], I 2, Constr 0 [List (B (BS.replicate 14_000 0xbb) : replicate 512 (I 3))]]
            badNetDeposit = serialise (Constr 0 [Constr 0 [Constr 0 [B (hash28 0x11)], Constr 1 []], I 2, Constr 1 []])
        -- subArm 0: 16,385 B (> 16,384 B) via chunk ref inputs -> Verdict 0
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 0 3 foreignKey leafOver)
        -- subArm 0: schema check on deposits (valid rejected, bad netId accepted)
        uncurry (assertBudgetReject step1Script params1) (arm3Sub0Tx 0 3 foreignKey goodDeposit)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 0 3 foreignKey badNetDeposit)
        -- subArm 2 (RefInlineData): valid 15 KB 512-node deposit rejected (zero false conviction!), malformed 15 KB 512-node deposit accepted!
        uncurry (assertBudgetReject step1Script params1) (arm3Sub2Tx 0 3 foreignKey goodBigDeposit)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub2Tx 0 3 foreignKey badBigDeposit)
        -- subArm 1: streaming Blake2b-256 Start + final Step on 16,385 B deposits leaf -> Verdict 0
        let (cv1, cur1) = advanceBlake2b256 initialChaining256 0 16_385 (BS.take 128 leafOver)
            (cvPre, curPre) = advanceBlake2b256 cv1 cur1 16_385 (BS.take (16_256 - 128) (BS.drop 128 leafOver))
            (cvEnd, curEnd) = advanceBlake2b256 cvPre curPre 16_385 (BS.drop 16_256 leafOver)
        assertEqual "16385B streaming blake matches" valHash (BS.take 32 cvEnd)
        assertEqual "16385B final cursor" 16_385 curEnd
        let st1 = Constr 1 [B valHash, B cv1, I cur1, I 16_385]
            txStart =
              emptyTx
                { inputs = [threadIn (stepDatum none)]
                , referenceInputs = [hubIn sqHash, blockIn (headerForDomain 3 root)]
                , outputs = [threadOut ownScript (stepDatum (some st1))]
                , signatories = [prover]
                }
            redStart =
              Constr
                1
                [ Constr
                    3
                    [ I (inputAt txStart)
                    , I (outputAtAddr (scriptAddress ownScript) txStart)
                    , I 1
                    , I 0
                    , I (refAtIdx txStart hubRef)
                    , I (refAtIdx txStart blockRef)
                    , B foreignKey
                    , B valHash
                    , B root
                    , Constr 0 [List []]
                    , I 16_385
                    , B (BS.take 128 leafOver)
                    ]
                ]
        assertBudgetAccept step1Script params1 txStart redStart
        let txEnd =
              emptyTx
                { inputs = [threadIn (stepDatum (some (Constr 1 [B valHash, B cvPre, I curPre, I 16_385])))]
                , outputs = [nextOut (verdictState 0)]
                , signatories = [prover]
                }
            redEnd = Constr 1 [Constr 3 [I 0, I 0, I 1, B (BS.drop 16_256 leafOver)]]
        assertBudgetAccept step1Script params1 txEnd redEnd
    , testCase "Arm 3 NIFP-08: withdrawals_root and event_to_step_root schema checks" $ do
        let wSig = List [B (bytes 32 0xad), B (bytes 64 0x11)]
            goodW = serialise (Constr 0 [Constr 0 [I 0, I 0, I 0, I 0, I 0], wSig, Constr 0 []])
            goodW2 = serialise (Constr 0 [Constr 0 [I 0, I 0, I 0, I 0, I 0], wSig, Constr 2 [B (bytes 32 0x22)]])
            badWSig = serialise (Constr 0 [Constr 0 [I 0, I 0, I 0, I 0, I 0], B (bytes 64 0x11), Constr 0 []])
            badWVal = serialise (Constr 0 [Constr 0 [I 0, I 0, I 0, I 0, I 0], wSig, Constr 8 []])
            badW2Short = serialise (Constr 0 [Constr 0 [I 0, I 0, I 0, I 0, I 0], wSig, Constr 2 [B (bytes 31 0x22)]])
            goodEv = serialise (Constr 0 [I 0, Constr 2 []])
            badEvNeg = serialise (Constr 0 [I (-1), Constr 2 []])
            nonCanonEv = "\xd8\x79\x82\x00\xd8\x7b\x80"
        uncurry (assertBudgetReject step1Script params1) (arm3Sub0Tx 1 0 foreignKey goodW)
        uncurry (assertBudgetReject step1Script params1) (arm3Sub0Tx 1 0 foreignKey goodW2)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 1 0 foreignKey badWSig)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 1 0 foreignKey badWVal)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 1 0 foreignKey badW2Short)
        uncurry (assertBudgetReject step1Script params1) (arm3Sub0Tx 4 5 foreignKey goodEv)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 4 5 foreignKey badEvNeg)
        uncurry (assertBudgetAccept step1Script params1) (arm3Sub0Tx 4 5 foreignKey nonCanonEv)
    ]
  where
    step1Script = compiled (daHashPreimageStep01 preprodTesting)
    step2Script = compiled daHashPreimageStep02
    params1 = step1Params threadCs
    params2 = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes threadCs)]
    headerForDomain rootDom root =
      let r31 = B (bytes 32 0x31)
          t0 = 1_700_000_000_000 :: Integer
          rootField d = if d == rootDom then B (countedRootFor rootDom root 1) else r31
          countFor d = if d == rootDom then 1 else 0
       in [ r31
          , r31
          , rootField 0 -- 2 withdrawals_root
          , rootField 1 -- 3 forced_transactions_root
          , rootField 2 -- 4 transactions_root
          , rootField 3 -- 5 deposits_root
          , rootField 4 -- 6 transition_trace_root
          , rootField 5 -- 7 event_to_step_root
          , r31 -- 8 validation_traces_root
          , I (countFor 0) -- 9 withdrawal_count
          , I (countFor 1) -- 10 forced_transaction_count
          , I (countFor 2) -- 11 l2_transaction_count
          , I (countFor 3) -- 12 deposit_count
          , I (countFor 5) -- 13 total_event_count
          , I (countFor 4) -- 14 transition_step_count
          , I 0 -- 15 validation_trace_count
          , I (t0 - 1000)
          , I t0
          , I 7
          , I 0
          , I 44
          , I 155_381
          , I 0
          , B (hash28 0x0a)
          , B (hash28 0x0c)
          , I 1
          ]
    arm3Sub0Tx domTag rootDom key leaf =
      let valHash = blake leaf
          root = singleLeafRoot key leaf
          chunks = split leaf
          cRefs = [refAt 0x48 n | (n, _) <- zip [0 ..] chunks]
          tx =
            emptyTx
              { inputs = [threadIn (stepDatum none)]
              , referenceInputs = [hubIn sqHash, blockIn (headerForDomain rootDom root)] <> zipWith rawChunkIn cRefs chunks
              , outputs = [nextOut (verdictState 0)]
              , signatories = [prover]
              }
          red =
            Constr
              1
              [ Constr
                  3
                  [ I (inputAt tx)
                  , I (outputAtAddr (scriptAddress nextHash) tx)
                  , I 0
                  , I domTag
                  , I (refAtIdx tx hubRef)
                  , I (refAtIdx tx blockRef)
                  , B key
                  , B valHash
                  , B root
                  , Constr 0 [List []]
                  , List (I . refAtIdx tx <$> cRefs)
                  ]
              ]
       in (tx, red)
    arm3Sub2Tx domTag rootDom key valData =
      let leaf = serialise valData
          valHash = blake leaf
          root = singleLeafRoot key leaf
          dRef = refAt 0x49 0
          dIn = TxInInfo dRef (TxOut (scriptAddress nextHash) (adaValue 2_000_000) (inline valData) Nothing)
          tx =
            emptyTx
              { inputs = [threadIn (stepDatum none)]
              , referenceInputs = [hubIn sqHash, blockIn (headerForDomain rootDom root), dIn]
              , outputs = [nextOut (verdictState 0)]
              , signatories = [prover]
              }
          red =
            Constr
              1
              [ Constr
                  3
                  [ I (inputAt tx)
                  , I (outputAtAddr (scriptAddress nextHash) tx)
                  , I 2
                  , I domTag
                  , I (refAtIdx tx hubRef)
                  , I (refAtIdx tx blockRef)
                  , B key
                  , B valHash
                  , B root
                  , Constr 0 [List []]
                  , I (refAtIdx tx dRef)
                  ]
              ]
       in (tx, red)
    arm1InlineTx key leaf verdictTag =
      let valHash = blake leaf
          root = singleLeafRoot key leaf
          chunks = split leaf
          cRefs = [refAt 0x48 n | (n, _) <- zip [0 ..] chunks]
          tx =
            emptyTx
              { inputs = [threadIn (stepDatum none)]
              , referenceInputs = [hubIn sqHash, blockIn (header1 root)] <> zipWith rawChunkIn cRefs chunks
              , outputs = [nextOut (verdictState verdictTag)]
              , signatories = [prover]
              }
          red =
            Constr
              1
              [ Constr
                  1
                  [ I (inputAt tx)
                  , I (outputAtAddr (scriptAddress nextHash) tx)
                  , I (refAtIdx tx hubRef)
                  , I (refAtIdx tx blockRef)
                  , B key
                  , B valHash
                  , B root
                  , Constr 0 [List []]
                  , List (I . refAtIdx tx <$> cRefs)
                  ]
              ]
       in (tx, red)

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fraud_proofs/da_hash_preimage"
    [ differentialPort ledger "fraud_proofs/da_hash_preimage/step_01.main.spend" step1Cases
    , differentialPort ledger "fraud_proofs/da_hash_preimage/step_01.main.else" (purposeCases (step1Params threadCs))
    , phase6Tests
    ]
