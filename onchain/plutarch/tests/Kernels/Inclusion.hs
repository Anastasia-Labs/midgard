{-# LANGUAGE DuplicateRecordFields #-}

{- | Probe suite for "Midgard.FaultProof.Inclusion" and
"Midgard.FaultProof.StructuredDataCarriage" against the eleven probes of
@tests/fixtures/aiken-kernel-probes/validators/inclusion_carriage_v1.ak@.

Expected results come from independent Haskell models (claim lookup, counted
root hashing, CBOR Data decoding, recursive tree resolution, and full L1
context verification) with zero logic shared with the ports.
-}
module Kernels.Inclusion (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Kernels.NativeTxSupport (blake, bs, encItem, zero32)
import Kernels.ProbeInputs (RefCase (..), probeWithInputs)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.Inclusion
import Midgard.FaultProof.NativeTx (NativeTxMove (..))
import Midgard.FaultProof.Step (Move (..))
import Midgard.FaultProof.StructuredDataCarriage (presolve)
import Midgard.Lib.Context (txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (pat, pconstrOf, pevaluated, (#&&))
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.TransitionTrace (pdomainTag)
import Midgard.Scripts (compiled)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Script (serialiseScript)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, testCaseInfo)
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), adaValue, emptyTx, value)
import Text.Printf (printf)

-- Independent helpers ---------------------------------------------------------

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

domainD :: Integer -> Data
domainD d = Constr d []

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

commitModel :: Integer -> ByteString -> Integer -> ByteString
commitModel dom phasRoot count
  | count == 0 && phasRoot == emptyMerkleTreeRoot = emptyMerkleTreeRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialised (domainD dom) <> phasRoot <> serialised (I count))

bytesOut :: Term s PByteString -> Term s PData
bytesOut = pforgetData . pdata

boolOut :: Term s PBool -> Term s PData
boolOut b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int n xs = pasInt # pat n xs

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n xs = pasByteStr # pat n xs

data TxCase = TxCase
  { tcName :: String
  , tcTx :: Tx
  , tcArgs :: [Data]
  , tcWant :: Want
  }

txCases :: [TxCase] -> [(ProbeCase, Tx -> Tx)]
txCases cs = [(ProbeCase c.tcName c.tcArgs c.tcWant, const c.tcTx) | c <- cs]

sizeOf :: String -> (forall s. Term s (PBuiltinList PData :--> PData)) -> TestTree
sizeOf label port =
  testCaseInfo (label <> ", size") $
    pure (printf "port alone: %d bytes" (SBS.length (serialiseScript (compiled port))))

rewarding :: ByteString -> ScriptPurpose
rewarding = Rewarding . ScriptCredential . ScriptHash . Builtins.toBuiltin

withRedeemers :: [(ScriptPurpose, Data)] -> Tx
withRedeemers rs =
  emptyTx
    { withdrawals = [(c, 0) | (Rewarding c, _) <- rs]
    , mint = [(cs, TokenName "m", 1) | (Minting cs, _) <- rs]
    , redeemers = rs
    }

-- chunked_inclusion_v1 --------------------------------------------------------

verifierHash, otherHash :: ByteString
verifierHash = preprodTesting.mpfChunkedVerifyValidatorHash
otherHash = bs 28 0x99

chunkRoot, chunkKey, chunkVal :: ByteString
chunkRoot = bs 32 0x1a
chunkKey = "chunk-key"
chunkVal = "chunk-value-payload"

claimD :: Integer -> ByteString -> ByteString -> ByteString -> [Integer] -> Data
claimD mode root key valHash indices =
  Constr 0 [Constr mode [], B root, B key, B valHash, List (I <$> indices)]

publishedCarriageD :: [Integer] -> Data
publishedCarriageD indices = Constr 0 [List (I <$> indices)]

delegatedMembershipCases :: [TxCase]
delegatedMembershipCases =
  [ TxCase "cost: exact membership claim (2 chunks)" (withRedeemers [(rewarding verifierHash, goodClaim)]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD True))
  , TxCase "exact claim after another withdrawal" (withRedeemers [(rewarding otherHash, I 0), (rewarding verifierHash, goodClaim)]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD True))
  , TxCase "empty chunk index list" (withRedeemers [(rewarding verifierHash, claimD 0 chunkRoot chunkKey (blake chunkVal) [])]) [B verifierHash, publishedCarriageD [], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD True))
  , TxCase "wrong mode (NonMembership)" (withRedeemers [(rewarding verifierHash, claimD 1 chunkRoot chunkKey (blake chunkVal) [0, 2])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "wrong root" (withRedeemers [(rewarding verifierHash, claimD 0 (bs 32 0x1b) chunkKey (blake chunkVal) [0, 2])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "wrong key" (withRedeemers [(rewarding verifierHash, claimD 0 chunkRoot "other" (blake chunkVal) [0, 2])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "wrong value hash (absentValueHash)" (withRedeemers [(rewarding verifierHash, claimD 0 chunkRoot chunkKey absentValueHash [0, 2])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "wrong chunk indices" (withRedeemers [(rewarding verifierHash, claimD 0 chunkRoot chunkKey (blake chunkVal) [0, 1])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "no withdrawal fails" (withRedeemers []) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] Fails
  , TxCase "wrong verifier hash fails" (withRedeemers [(rewarding otherHash, goodClaim)]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] Fails
  , TxCase "mint instead of withdraw fails" (withRedeemers [(Minting (CurrencySymbol (Builtins.toBuiltin verifierHash)), goodClaim)]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] Fails
  , TxCase "malformed claim tag 1 fails" (withRedeemers [(rewarding verifierHash, Constr 1 [Constr 0 [], B chunkRoot, B chunkKey, B (blake chunkVal), List [I 0, I 2]])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] Fails
  , TxCase "malformed claim 4 fields fails" (withRedeemers [(rewarding verifierHash, Constr 0 [Constr 0 [], B chunkRoot, B chunkKey, B (blake chunkVal)])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] Fails
  , TxCase "malformed claim 6 fields fails" (withRedeemers [(rewarding verifierHash, Constr 0 [Constr 0 [], B chunkRoot, B chunkKey, B (blake chunkVal), List [I 0, I 2], I 9])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] Fails
  , TxCase "malformed mode Constr 2 fails" (withRedeemers [(rewarding verifierHash, Constr 0 [Constr 2 [], B chunkRoot, B chunkKey, B (blake chunkVal), List [I 0, I 2]])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] Fails
  , TxCase "malformed mode with payload fails" (withRedeemers [(rewarding verifierHash, Constr 0 [Constr 0 [I 0], B chunkRoot, B chunkKey, B (blake chunkVal), List [I 0, I 2]])]) [B verifierHash, publishedCarriageD [0, 2], B chunkRoot, B chunkKey, B chunkVal] Fails
  ]
  where
    goodClaim = claimD 0 chunkRoot chunkKey (blake chunkVal) [0, 2]

delegatedNonMembershipCases :: [TxCase]
delegatedNonMembershipCases =
  [ TxCase "cost: exact non-membership claim" (withRedeemers [(rewarding verifierHash, goodClaim)]) [B verifierHash, publishedCarriageD [1, 3], B chunkRoot, B chunkKey] (Returns (boolD True))
  , TxCase "wrong mode (Membership)" (withRedeemers [(rewarding verifierHash, claimD 0 chunkRoot chunkKey absentValueHash [1, 3])]) [B verifierHash, publishedCarriageD [1, 3], B chunkRoot, B chunkKey] (Returns (boolD False))
  , TxCase "wrong value_hash (blake empty instead of zero32)" (withRedeemers [(rewarding verifierHash, claimD 1 chunkRoot chunkKey (blake "") [1, 3])]) [B verifierHash, publishedCarriageD [1, 3], B chunkRoot, B chunkKey] (Returns (boolD False))
  , TxCase "wrong root" (withRedeemers [(rewarding verifierHash, claimD 1 (bs 32 0x1c) chunkKey absentValueHash [1, 3])]) [B verifierHash, publishedCarriageD [1, 3], B chunkRoot, B chunkKey] (Returns (boolD False))
  , TxCase "wrong key" (withRedeemers [(rewarding verifierHash, claimD 1 chunkRoot "other" absentValueHash [1, 3])]) [B verifierHash, publishedCarriageD [1, 3], B chunkRoot, B chunkKey] (Returns (boolD False))
  , TxCase "wrong indices" (withRedeemers [(rewarding verifierHash, claimD 1 chunkRoot chunkKey absentValueHash [1])]) [B verifierHash, publishedCarriageD [1, 3], B chunkRoot, B chunkKey] (Returns (boolD False))
  , TxCase "no withdrawal fails" (withRedeemers []) [B verifierHash, publishedCarriageD [1, 3], B chunkRoot, B chunkKey] Fails
  , TxCase "malformed mode Constr 2 fails" (withRedeemers [(rewarding verifierHash, Constr 0 [Constr 2 [], B chunkRoot, B chunkKey, B absentValueHash, List [I 1, I 3]])]) [B verifierHash, publishedCarriageD [1, 3], B chunkRoot, B chunkKey] Fails
  ]
  where
    goodClaim = claimD 1 chunkRoot chunkKey absentValueHash [1, 3]

-- plutarch_phas_raw & carried membership / non-membership ---------------------

phasHash, pexcludesHash :: ByteString
phasHash = preprodTesting.phasValidatorHash
pexcludesHash = preprodTesting.pexcludesValidatorHash

sampleProof :: Data
sampleProof = List [Constr 0 [I 0, B (bs 128 0x33)], Constr 2 [I 1, B (bs 32 0x44), B (bs 32 0x55)]]

phasRawCases :: [TxCase]
phasRawCases =
  [ TxCase "cost: exact phas claim" (withRedeemers [(rewarding phasHash, good)]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] (Returns (boolD True))
  , TxCase "claim with extra 5th element" (withRedeemers [(rewarding phasHash, List [B chunkRoot, B chunkKey, B chunkVal, sampleProof, I 42])]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] (Returns (boolD True))
  , TxCase "claim after another withdrawal" (withRedeemers [(rewarding otherHash, List []), (rewarding phasHash, good)]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] (Returns (boolD True))
  , TxCase "wrong root fails" (withRedeemers [(rewarding phasHash, List [B (bs 32 0xee), B chunkKey, B chunkVal, sampleProof])]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] Fails
  , TxCase "wrong key fails" (withRedeemers [(rewarding phasHash, List [B chunkRoot, B "x", B chunkVal, sampleProof])]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] Fails
  , TxCase "wrong value fails" (withRedeemers [(rewarding phasHash, List [B chunkRoot, B chunkKey, B "x", sampleProof])]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] Fails
  , TxCase "wrong proof fails" (withRedeemers [(rewarding phasHash, List [B chunkRoot, B chunkKey, B chunkVal, List []])]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] Fails
  , TxCase "only 3 elements fails" (withRedeemers [(rewarding phasHash, List [B chunkRoot, B chunkKey, B chunkVal])]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] Fails
  , TxCase "non-list redeemer fails" (withRedeemers [(rewarding phasHash, Constr 0 [B chunkRoot, B chunkKey, B chunkVal, sampleProof])]) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] Fails
  , TxCase "missing withdrawal fails" (withRedeemers []) [B chunkRoot, B chunkKey, B chunkVal, sampleProof] Fails
  ]
  where
    good = List [B chunkRoot, B chunkKey, B chunkVal, sampleProof]

membershipCarriedCases :: [TxCase]
membershipCarriedCases =
  [ TxCase "cost: RedeemerCarriedMembership match" (withRedeemers [(rewarding phasHash, List [B chunkRoot, B chunkKey, B chunkVal, sampleProof])]) [Constr 0 [sampleProof], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD True))
  , TxCase "cost: PublishedChunkMembership match" (withRedeemers [(rewarding verifierHash, claimD 0 chunkRoot chunkKey (blake chunkVal) [0, 1])]) [Constr 1 [publishedCarriageD [0, 1]], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD True))
  , TxCase "RedeemerCarriedMembership mismatch fails" (withRedeemers [(rewarding phasHash, List [B chunkRoot, B chunkKey, B "wrong", sampleProof])]) [Constr 0 [sampleProof], B chunkRoot, B chunkKey, B chunkVal] Fails
  , TxCase "PublishedChunkMembership mismatch returns False" (withRedeemers [(rewarding verifierHash, claimD 0 chunkRoot chunkKey (blake "wrong") [0, 1])]) [Constr 1 [publishedCarriageD [0, 1]], B chunkRoot, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "PublishedChunkMembership missing redeemer fails" (withRedeemers []) [Constr 1 [publishedCarriageD [0, 1]], B chunkRoot, B chunkKey, B chunkVal] Fails
  ]

nonMembershipCarriedCases :: [TxCase]
nonMembershipCarriedCases =
  [ TxCase "cost: RedeemerCarriedNonMembership match" (withRedeemers [(rewarding pexcludesHash, List [B chunkRoot, B chunkKey, sampleProof])]) [Constr 0 [sampleProof], B chunkRoot, B chunkKey] (Returns (boolD True))
  , TxCase "cost: PublishedChunkNonMembership match" (withRedeemers [(rewarding verifierHash, claimD 1 chunkRoot chunkKey absentValueHash [0])]) [Constr 1 [publishedCarriageD [0]], B chunkRoot, B chunkKey] (Returns (boolD True))
  , TxCase "RedeemerCarriedNonMembership mismatch fails" (withRedeemers [(rewarding pexcludesHash, List [B chunkRoot, B "wrong", sampleProof])]) [Constr 0 [sampleProof], B chunkRoot, B chunkKey] Fails
  , TxCase "PublishedChunkNonMembership mismatch returns False" (withRedeemers [(rewarding verifierHash, claimD 1 chunkRoot "wrong" absentValueHash [0])]) [Constr 1 [publishedCarriageD [0]], B chunkRoot, B chunkKey] (Returns (boolD False))
  , TxCase "PublishedChunkNonMembership missing redeemer fails" (withRedeemers []) [Constr 1 [publishedCarriageD [0]], B chunkRoot, B chunkKey] Fails
  ]

-- counted_membership_carriage_v1 ----------------------------------------------

carriedCountedCases :: [TxCase]
carriedCountedCases =
  [ TxCase "cost: RedeemerCarried counted membership (domain 5, count 1)" (withRedeemers [(rewarding phasHash, phasClaim)]) [witDirect, domainD 5, B counted5, I 1, B chunkKey, B chunkVal] (Returns (boolD True))
  , TxCase "cost: PublishedChunk counted membership (domain 4, count 500)" (withRedeemers [(rewarding verifierHash, chunkClaim)]) [witChunk, domainD 4, B counted4, I 500, B chunkKey, B chunkVal] (Returns (boolD True))
  , -- Short-circuiting checks: empty redeemers MUST return False, NOT fail!
    TxCase "count 0 short-circuits to False (no redeemers)" (withRedeemers []) [witDirect, domainD 5, B emptyMerkleTreeRoot, I 0, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "count -1 short-circuits to False (no redeemers)" (withRedeemers []) [witDirect, domainD 5, B emptyMerkleTreeRoot, I (-1), B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "empty phas_root short-circuits to False (no redeemers)" (withRedeemers []) [Constr 0 [B emptyMerkleTreeRoot, I 0, I 0, Constr 0 [sampleProof]], domainD 5, B (commitModel 5 emptyMerkleTreeRoot 1), I 1, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "wrong expected_root short-circuits to False (no redeemers)" (withRedeemers []) [witDirect, domainD 5, B (bs 32 0xff), I 1, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "wrong expected_domain short-circuits to False (no redeemers)" (withRedeemers []) [witDirect, domainD 2, B counted5, I 1, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "consistent root + wrong PublishedChunk claim returns False" (withRedeemers [(rewarding verifierHash, claimD 0 chunkRoot "other" (blake chunkVal) [0, 1])]) [witChunk, domainD 4, B counted4, I 500, B chunkKey, B chunkVal] (Returns (boolD False))
  , TxCase "consistent root + missing RedeemerCarried claim fails" (withRedeemers []) [witDirect, domainD 5, B counted5, I 1, B chunkKey, B chunkVal] Fails
  ]
  where
    counted5 = commitModel 5 chunkRoot 1
    counted4 = commitModel 4 chunkRoot 500
    witDirect = Constr 0 [B chunkRoot, I 1, B "v", Constr 0 [sampleProof]]
    witChunk = Constr 0 [B chunkRoot, I 1, B "v", Constr 1 [publishedCarriageD [0, 1]]]
    phasClaim = List [B chunkRoot, B chunkKey, B chunkVal, sampleProof]
    chunkClaim = claimD 0 chunkRoot chunkKey (blake chunkVal) [0, 1]

-- source_carriage_v1 & genuine native-tx fixture ------------------------------

-- | A genuine canonical native-V1 compact tx + witness set + lengths + source leaf.
data NativeFixture = NativeFixture
  { nfTxId :: ByteString
  , nfCompact :: ByteString
  , nfWitnessSet :: ByteString
  , nfWitnessHash :: ByteString
  , nfLengths :: ByteString
  , nfSourceCbor :: ByteString
  }

mkNativeFixture :: Integer -> NativeFixture
mkNativeFixture validityCode =
  let h n = "\x58\x20" <> bs 32 n
      bodyCbor =
        "\x8c"
          <> h 0x01
          <> h 0x02
          <> h 0x03
          <> "\x1a\x00\x03\x0d\x40" -- fee = 200_000
          <> "\x20" -- validity_interval_start = -1
          <> "\x20" -- validity_interval_end = -1
          <> h 0x04
          <> h 0x05
          <> h 0x06
          <> h 0x07
          <> h 0x08
          <> "\x00" -- network_id = 0
      witnessSetCbor = "\x83" <> h 0x11 <> h 0x12 <> h 0x13
      wsh = blake witnessSetCbor
      compactCbor = "\x84\x01" <> bodyCbor <> "\x58\x20" <> wsh <> BS.singleton (fromIntegral validityCode)
      txId = blake ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
      lengthsCbor = "\x89\x01\x01\x01\x01\x01\x01\x01\x01\x01"
      sourceData = Constr 0 [B txId, Constr 0 [B compactCbor, B witnessSetCbor, B lengthsCbor]]
      sourceCbor = serialised sourceData
   in NativeFixture txId compactCbor witnessSetCbor wsh lengthsCbor sourceCbor

fixtureCode0, fixtureCode1 :: NativeFixture
fixtureCode0 = mkNativeFixture 0
fixtureCode1 = mkNativeFixture 1

-- | Alternate definite-list CBOR spelling of @L2TransactionSourceV1@.
nonCanonicalSourceCbor :: NativeFixture -> ByteString
nonCanonicalSourceCbor nf =
  "\xd8\x79\x82"
    <> encItem nf.nfTxId
    <> "\xd8\x79\x83"
    <> encodeChunked64 nf.nfCompact
    <> encodeChunked64 nf.nfWitnessSet
    <> encItem nf.nfLengths
  where
    -- Plutus Data CBOR byte strings have <= 64B per definite string / chunk.
    encodeChunked64 b
      | BS.length b <= 64 = encItem b
      | otherwise = "\x5f" <> mconcat (encItem <$> chunks64 b) <> "\xff"
    chunks64 b
      | BS.null b = []
      | otherwise = BS.take 64 b : chunks64 (BS.drop 64 b)

mkInclusionArgs :: Integer -> Integer -> Integer -> Integer -> ByteString -> ByteString -> ByteString -> Data -> Data
mkInclusionArgs inIdx outIdx hubIdx nodeIdx txId srcCbor phasRoot opening =
  Constr 0 [I inIdx, I outIdx, I hubIdx, I nodeIdx, B txId, B srcCbor, B phasRoot, opening]

carriageCompactCases :: [ProbeCase]
carriageCompactCases =
  [ ProbeCase "cost: RedeemerCarriedInclusion canonical (317B chunked)" [Constr 0 [argsCanon]] (Returns (B fixtureCode0.nfCompact))
  , ProbeCase "cost: PublishedChunkInclusion canonical (317B chunked)" [Constr 1 [argsChunk]] (Returns (B fixtureCode0.nfCompact))
  , ProbeCase "short compact_cbor (< 64B)" [Constr 0 [argsShort]] (Returns (B "short-compact"))
  , ProbeCase "non-canonical definite-list source CBOR" [Constr 0 [argsDefinite]] (Returns (B fixtureCode0.nfCompact))
  , ProbeCase "malformed CBOR fails" [Constr 0 [argsBad "\xff"]] Fails
  , ProbeCase "trailing bytes fail" [Constr 0 [argsBad (fixtureCode0.nfSourceCbor <> "\x00")]] Fails
  , ProbeCase "non-Constr outer data fails" [Constr 0 [argsBad (serialised (I 7))]] Fails
  , ProbeCase "outer Constr with 1 field fails" [Constr 0 [argsBad (serialised (Constr 0 [B "x"]))]] Fails
  , ProbeCase "inner compact_cbor is Int fails" [Constr 0 [argsBad (serialised (Constr 0 [B "tx", Constr 0 [I 5]]))]] Fails
  ]
  where
    argsCanon = mkInclusionArgs 0 0 0 1 fixtureCode0.nfTxId fixtureCode0.nfSourceCbor chunkRoot (List [])
    argsChunk = mkInclusionArgs 0 0 0 1 fixtureCode0.nfTxId fixtureCode0.nfSourceCbor chunkRoot (List [I 0])
    shortSrc = serialised (Constr 0 [B "any", Constr 0 [B "short-compact", B "w", B "l"]])
    argsShort = mkInclusionArgs 0 0 0 1 "any" shortSrc chunkRoot (List [])
    argsDefinite = mkInclusionArgs 0 0 0 1 fixtureCode0.nfTxId (nonCanonicalSourceCbor fixtureCode0) chunkRoot (List [])
    argsBad bad = mkInclusionArgs 0 0 0 1 "any" bad chunkRoot (List [])

-- structured_data_carriage ----------------------------------------------------

refIn :: Integer -> OutputDatum -> TxInInfo
refIn idx od =
  TxInInfo
    (TxOutRef (TxId (Builtins.toBuiltin (bs 32 0x55))) idx)
    (TxOut (Address (PubKeyCredential (PubKeyHash (Builtins.toBuiltin (bs 28 0x66)))) Nothing) (adaValue 2_000_000) od Nothing)

inlineRef :: Integer -> Data -> TxInInfo
inlineRef idx d = refIn idx (OutputDatum (Datum (dataToBuiltinData d)))

-- | Independent Haskell model of @structured_data_carriage.resolve@.
resolveModel :: Data -> [TxInInfo] -> Maybe Data
resolveModel ev refs = case ev of
  Constr 0 [v] -> Just v
  Constr 1 [tree] -> go tree
  _ -> Nothing
  where
    go = \case
      Constr 0 [I idx]
        | idx >= 0 && fromInteger idx < length refs ->
            case txOutDatum (txInInfoResolved (refs !! fromInteger idx)) of
              OutputDatum (Datum d) -> Just (builtinDataToData d)
              _ -> Nothing
        | otherwise -> Nothing
      Constr 1 [I tag, fieldsTree] -> do
        List fs <- go fieldsTree
        pure (Constr tag fs)
      Constr 2 [List items] -> List <$> mapM go items
      Constr 3 [Map pairs] -> Map <$> mapM (\(k, v) -> (,) <$> go k <*> go v) pairs
      Constr 4 [List parts] -> do
        bsList <- mapM (\p -> go p >>= \case B b -> Just b; _ -> Nothing) parts
        pure (B (mconcat bsList))
      Constr 5 [List parts] -> do
        lsList <- mapM (\p -> go p >>= \case List xs -> Just xs; _ -> Nothing) parts
        pure (List (concat lsList))
      Constr 6 [List parts] -> do
        msList <- mapM (\p -> go p >>= \case Map xs -> Just xs; _ -> Nothing) parts
        pure (Map (concat msList))
      _ -> Nothing

tRef :: Integer -> Data
tRef i = Constr 0 [I i]

tCtor :: Integer -> Data -> Data
tCtor t f = Constr 1 [I t, f]

tList :: [Data] -> Data
tList xs = Constr 2 [List xs]

tMap :: [(Data, Data)] -> Data
tMap ps = Constr 3 [Map ps]

tBytesParts, tListParts, tMapParts :: [Data] -> Data
tBytesParts xs = Constr 4 [List xs]
tListParts xs = Constr 5 [List xs]
tMapParts xs = Constr 6 [List xs]

structuredCases :: [RefCase]
structuredCases =
  [ mk "cost: InlineEvidence Constr" (Constr 0 [Constr 3 [I 9, B "hi"]]) []
  , mk "InlineEvidence Int" (Constr 0 [I (-42)]) []
  , mk "InlineEvidence Map" (Constr 0 [Map [(I 1, B "a")]]) []
  , mk "cost: Reference index 0" (Constr 1 [tRef 0]) baseRefs
  , mk "Reference index 2" (Constr 1 [tRef 2]) baseRefs
  , mk "Reference negative index fails" (Constr 1 [tRef (-1)]) baseRefs
  , mk "Reference out of bounds fails" (Constr 1 [tRef 99]) baseRefs
  , mk "Reference NoOutputDatum fails" (Constr 1 [tRef 0]) [refIn 0 NoOutputDatum]
  , mk "Reference OutputDatumHash fails" (Constr 1 [tRef 0]) [refIn 0 (OutputDatumHash (DatumHash (Builtins.toBuiltin zero32)))]
  , mk "Constructor tag 0 empty fields" (Constr 1 [tCtor 0 (tList [])]) baseRefs
  , mk "Constructor tag 1500 from ref list" (Constr 1 [tCtor 1500 (tRef 3)]) baseRefs
  , mk "Constructor with non-List fields fails" (Constr 1 [tCtor 0 (tRef 0)]) baseRefs
  , mk "ListItems empty" (Constr 1 [tList []]) baseRefs
  , mk "ListItems nested" (Constr 1 [tList [tRef 0, tRef 1, tCtor 2 (tList [tRef 2])]]) baseRefs
  , mk "MapItems empty" (Constr 1 [tMap []]) baseRefs
  , mk "MapItems multi-entry with nested trees" (Constr 1 [tMap [(tRef 0, tBytesParts [tRef 1, tRef 2]), (tCtor 1 (tList []), tRef 3)]]) baseRefs
  , mk "BytesParts empty" (Constr 1 [tBytesParts []]) baseRefs
  , mk "BytesParts single part" (Constr 1 [tBytesParts [tRef 1]]) baseRefs
  , mk "cost: BytesParts 3 parts (order-preserving)" (Constr 1 [tBytesParts [tRef 1, tRef 2, tRef 6]]) baseRefs
  , mk "BytesParts non-B part fails" (Constr 1 [tBytesParts [tRef 1, tRef 0]]) baseRefs
  , mk "ListParts empty" (Constr 1 [tListParts []]) baseRefs
  , mk "ListParts single part" (Constr 1 [tListParts [tRef 3]]) baseRefs
  , mk "cost: ListParts 3 parts with empty middle" (Constr 1 [tListParts [tRef 3, tList [], tRef 4]]) baseRefs
  , mk "ListParts non-List part fails" (Constr 1 [tListParts [tRef 3, tRef 1]]) baseRefs
  , mk "MapParts empty" (Constr 1 [tMapParts []]) baseRefs
  , mk "MapParts single part" (Constr 1 [tMapParts [tRef 5]]) baseRefs
  , mk "cost: MapParts 3 parts with empty middle" (Constr 1 [tMapParts [tRef 5, tMap [], tRef 7]]) baseRefs
  , mk "MapParts non-Map part fails" (Constr 1 [tMapParts [tRef 5, tRef 3]]) baseRefs
  , mk "cost: deep composite tree (all 7 constructors)" (Constr 1 [deepTree]) baseRefs
  ]
  where
    baseRefs =
      [ inlineRef 0 (I 100)
      , inlineRef 1 (B "alpha-")
      , inlineRef 2 (B "beta-")
      , inlineRef 3 (List [I 1, I 2])
      , inlineRef 4 (List [I 3, B "four"])
      , inlineRef 5 (Map [(I 1, B "one"), (I 2, B "two")])
      , inlineRef 6 (B "gamma")
      , inlineRef 7 (Map [(B "k", List [I 9])])
      ]
    deepTree =
      tCtor
        4
        ( tListParts
            [ tList [tBytesParts [tRef 1, tRef 2, tRef 6], tMapParts [tRef 5, tMap [(tRef 0, tRef 3)], tRef 7]]
            , tRef 4
            ]
        )
    mk label ev refs =
      RefCase label [ev] refs (maybe Fails Returns (resolveModel ev refs))

-- common: verify_native_tx_in_state_queue_node, pass_native_tx_to_next_step,
--         pass_committed_transactions_leaf_to_next_step -----------------------

hubHash, queuePolicy, threadPolicy, stepScriptHash, nextStepHash, proverKey :: ByteString
hubHash = bs 28 0x21
queuePolicy = bs 28 0x22
threadPolicy = bs 28 0x23
stepScriptHash = bs 28 0x24
nextStepHash = bs 28 0x25
proverKey = bs 28 0x26

blockHeaderHash :: ByteString
blockHeaderHash = bs 28 0x7a

threadTokenName :: ByteString
threadTokenName = "\x00\x00\x00\x05" <> blockHeaderHash

scriptAddr :: ByteString -> Address
scriptAddr h = Address (ScriptCredential (ScriptHash (Builtins.toBuiltin h))) Nothing

hubDatumD :: ByteString -> Data
hubDatumD sqPolicy =
  let dummyPolicy = B (bs 28 0x01)
      dummyAddr = toData (scriptAddr (bs 28 0x02))
   in Constr
        0
        [ dummyPolicy
        , dummyPolicy
        , dummyPolicy
        , dummyPolicy
        , B sqPolicy
        , dummyPolicy
        , dummyPolicy
        , dummyPolicy
        , dummyPolicy
        , dummyPolicy
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyAddr
        , dummyPolicy
        , dummyPolicy
        , dummyAddr
        ]

headerV1D :: ByteString -> Integer -> Data
headerV1D txsRoot txCount =
  Constr
    0
    [ B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B txsRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , I 0
    , I 0
    , I txCount
    , I 0
    , I txCount
    , I txCount
    , I 0
    , I 1_000
    , I 2_000
    , I 10
    , I 0
    , I 44
    , I 155_381
    , I 200_000
    , B (bs 28 0x00)
    , B proverKey
    , I 1
    ]

stateQueueBlockDatumD :: ByteString -> Integer -> Data
stateQueueBlockDatumD txsRoot txCount =
  let nodePayload = Constr 0 [headerV1D txsRoot txCount, I 2_000, B zero32, Constr 1 [], Constr 1 []]
   in Constr 0 [Constr 1 [nodePayload], Constr 1 []]

hubRefInput :: Integer -> ByteString -> ByteString -> TxInInfo
hubRefInput idx hHash sqPolicy =
  TxInInfo
    (TxOutRef (TxId (Builtins.toBuiltin (bs 32 0x80))) idx)
    ( TxOut
        (scriptAddr hHash)
        (value 2_000_000 [(CurrencySymbol (Builtins.toBuiltin hHash), TokenName "MIDGARD_HUB_ORACLE", 1)])
        (OutputDatum (Datum (dataToBuiltinData (hubDatumD sqPolicy))))
        Nothing
    )

blockRefInput :: Integer -> ByteString -> ByteString -> ByteString -> Integer -> TxInInfo
blockRefInput idx sqPolicy nodeTokenName txsRoot txCount =
  TxInInfo
    (TxOutRef (TxId (Builtins.toBuiltin (bs 32 0x81))) idx)
    ( TxOut
        (scriptAddr sqPolicy)
        (value 2_000_000 [(CurrencySymbol (Builtins.toBuiltin sqPolicy), TokenName (Builtins.toBuiltin nodeTokenName), 1)])
        (OutputDatum (Datum (dataToBuiltinData (stateQueueBlockDatumD txsRoot txCount))))
        Nothing
    )

ownOutRef :: TxOutRef
ownOutRef = TxOutRef (TxId (Builtins.toBuiltin (bs 32 0x90))) 0

threadInput :: TxOutRef -> Integer -> TxInInfo
threadInput oref lovelace =
  TxInInfo
    oref
    ( TxOut
        (scriptAddr stepScriptHash)
        (value lovelace [(CurrencySymbol (Builtins.toBuiltin threadPolicy), TokenName (Builtins.toBuiltin threadTokenName), 1)])
        (OutputDatum (Datum (dataToBuiltinData (Constr 0 [B proverKey, Constr 1 []]))))
        Nothing
    )

threadOutput :: ByteString -> Integer -> Data -> TxOut
threadOutput destHash lovelace stateD =
  TxOut
    (scriptAddr destHash)
    (value lovelace [(CurrencySymbol (Builtins.toBuiltin threadPolicy), TokenName (Builtins.toBuiltin threadTokenName), 1)])
    (OutputDatum (Datum (dataToBuiltinData (Constr 0 [B proverKey, Constr 0 [stateD]]))))
    Nothing

nodePhasRoot :: ByteString
nodePhasRoot = bs 32 0xab

verifyNodeCases :: [TxCase]
verifyNodeCases =
  [ TxCase "cost: valid normal tx (validity_code 0)" (mkTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot 3) (mkArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot 0 1) (Returns (summaryD 3 fixtureCode0.nfWitnessHash 0))
  , TxCase "valid normal tx (validity_code 1)" (mkTx fixtureCode1.nfTxId fixtureCode1.nfSourceCbor nodePhasRoot 3) (mkArgs fixtureCode1.nfTxId fixtureCode1.nfSourceCbor nodePhasRoot 0 1) (Returns (summaryD 3 fixtureCode1.nfWitnessHash 1))
  , TxCase "non-zero ref indices (hub 1, node 2)" (mkTxShifted fixtureCode0) (mkArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot 1 2) (Returns (summaryD 3 fixtureCode0.nfWitnessHash 0))
  , TxCase "non-canonical definite source fails" (mkTx fixtureCode0.nfTxId (nonCanonicalSourceCbor fixtureCode0) nodePhasRoot 3) (mkArgs fixtureCode0.nfTxId (nonCanonicalSourceCbor fixtureCode0) nodePhasRoot 0 1) Fails
  , TxCase "trailing byte on source fails" (mkTx fixtureCode0.nfTxId (fixtureCode0.nfSourceCbor <> "\x00") nodePhasRoot 3) (mkArgs fixtureCode0.nfTxId (fixtureCode0.nfSourceCbor <> "\x00") nodePhasRoot 0 1) Fails
  , TxCase "wrong tx_id fails" (mkTx (bs 32 0xee) fixtureCode0.nfSourceCbor nodePhasRoot 3) (mkArgs (bs 32 0xee) fixtureCode0.nfSourceCbor nodePhasRoot 0 1) Fails
  , TxCase "wrong counted root (wrong phas_root) fails" (mkTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot 3) (mkArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor (bs 32 0xac) 0 1) Fails
  , TxCase "wrong state_queue node header hash fails" (mkTxWrongHeader fixtureCode0) (mkArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot 0 1) Fails
  , TxCase "missing phas redeemer fails" ((mkTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot 3) {withdrawals = [], redeemers = []}) (mkArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot 0 1) Fails
  , TxCase "negative hub ref index fails" (mkTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot 3) (mkArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor nodePhasRoot (-1) 1) Fails
  ]
  where
    summaryD cnt wsh vc = Constr 0 [I cnt, B wsh, Constr 0 [I vc]]
    mkArgs txId src phas hIdx nIdx =
      [B txId, B src, B phas, sampleProof, B threadTokenName, B hubHash, I hIdx, I nIdx]
    mkTx txId src phas cnt =
      let counted = commitModel 2 phas cnt
       in emptyTx
            { referenceInputs =
                [ hubRefInput 0 hubHash queuePolicy
                , blockRefInput 0 queuePolicy ("MBLC" <> blockHeaderHash) counted cnt
                ]
            , withdrawals = [(ScriptCredential (ScriptHash (Builtins.toBuiltin phasHash)), 0)]
            , redeemers = [(rewarding phasHash, List [B phas, B txId, B src, sampleProof])]
            }
    mkTxShifted nf =
      let base = mkTx nf.nfTxId nf.nfSourceCbor nodePhasRoot 3
          filler = TxInInfo (TxOutRef (TxId (Builtins.toBuiltin (bs 32 0x10))) 0) (TxOut (scriptAddr otherHash) (adaValue 2_000_000) NoOutputDatum Nothing)
       in base {referenceInputs = filler : base.referenceInputs}
    mkTxWrongHeader nf =
      let counted = commitModel 2 nodePhasRoot 3
       in (mkTx nf.nfTxId nf.nfSourceCbor nodePhasRoot 3)
            { referenceInputs =
                [ hubRefInput 0 hubHash queuePolicy
                , blockRefInput 0 queuePolicy ("MBLC" <> bs 28 0x7b) counted 3
                ]
            }

passNativeTxCases :: [TxCase]
passNativeTxCases =
  [ TxCase "cost: valid direct native-tx step" (mkStepTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor 3_000_000 3_000_000 nextStepHash goodState True) (mkPassArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor (Constr 0 [Constr 0 [B proverKey, Constr 1 []]])) (Returns (boolD True))
  , TxCase "lovelace top-up accepted" (mkStepTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor 3_000_000 3_500_000 nextStepHash goodState True) (mkPassArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor (Constr 0 [Constr 0 [B proverKey, Constr 1 []]])) (Returns (boolD True))
  , TxCase "lovelace drop fails" (mkStepTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor 3_000_000 2_999_999 nextStepHash goodState True) (mkPassArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor (Constr 0 [Constr 0 [B proverKey, Constr 1 []]])) Fails
  , TxCase "missing prover signature fails" (mkStepTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor 3_000_000 3_000_000 nextStepHash goodState False) (mkPassArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor (Constr 0 [Constr 0 [B proverKey, Constr 1 []]])) Fails
  , TxCase "wrong next_step_hash fails" (mkStepTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor 3_000_000 3_000_000 otherHash goodState True) (mkPassArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor (Constr 0 [Constr 0 [B proverKey, Constr 1 []]])) Fails
  , TxCase "wrong output_state fails" (mkStepTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor 3_000_000 3_000_000 nextStepHash (Constr 0 [I 99, B fixtureCode0.nfTxId, B fixtureCode0.nfWitnessHash]) True) (mkPassArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor (Constr 0 [Constr 0 [B proverKey, Constr 1 []]])) Fails
  , TxCase "None datum fails" (mkStepTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor 3_000_000 3_000_000 nextStepHash goodState True) (mkPassArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor (Constr 1 [])) Fails
  , TxCase "malformed raw leaf fails codec precondition" (mkStepTx (bs 32 0x99) "\xde\xad\xbe\xef" 3_000_000 3_000_000 nextStepHash goodState True) (mkPassArgs (bs 32 0x99) "\xde\xad\xbe\xef" (Constr 0 [Constr 0 [B proverKey, Constr 1 []]])) Fails
  ]
  where
    goodState = Constr 0 [I 3, B fixtureCode0.nfTxId, B fixtureCode0.nfWitnessHash]

passCommittedLeafCases :: [TxCase]
passCommittedLeafCases =
  [ TxCase "cost: valid raw malformed leaf accepted (skips codec)" (mkStepTx badKey "\xde\xad\xbe\xef" 3_000_000 3_000_000 nextStepHash (leafState badKey "\xde\xad\xbe\xef") True) (mkPassArgs badKey "\xde\xad\xbe\xef" someDatum) (Returns (boolD True))
  , TxCase "cost: valid canonical leaf accepted" (mkStepTx fixtureCode0.nfTxId fixtureCode0.nfSourceCbor 3_000_000 3_000_000 nextStepHash (leafState fixtureCode0.nfTxId fixtureCode0.nfSourceCbor) True) (mkPassArgs fixtureCode0.nfTxId fixtureCode0.nfSourceCbor someDatum) (Returns (boolD True))
  , TxCase "miskeyed canonical leaf accepted" (mkStepTx badKey fixtureCode0.nfSourceCbor 3_000_000 3_000_000 nextStepHash (leafState badKey fixtureCode0.nfSourceCbor) True) (mkPassArgs badKey fixtureCode0.nfSourceCbor someDatum) (Returns (boolD True))
  , TxCase "wrong output_state fails" (mkStepTx badKey "\xde\xad\xbe\xef" 3_000_000 3_000_000 nextStepHash (leafState badKey "\xca\xfe") True) (mkPassArgs badKey "\xde\xad\xbe\xef" someDatum) Fails
  , TxCase "missing prover signature fails" (mkStepTx badKey "\xde\xad\xbe\xef" 3_000_000 3_000_000 nextStepHash (leafState badKey "\xde\xad\xbe\xef") False) (mkPassArgs badKey "\xde\xad\xbe\xef" someDatum) Fails
  , TxCase "wrong phas claim fails" ((mkStepTx badKey "\xde\xad\xbe\xef" 3_000_000 3_000_000 nextStepHash (leafState badKey "\xde\xad\xbe\xef") True) {redeemers = [(rewarding phasHash, List [B nodePhasRoot, B badKey, B "\x00", sampleProof])]}) (mkPassArgs badKey "\xde\xad\xbe\xef" someDatum) Fails
  ]
  where
    badKey = bs 32 0x99
    someDatum = Constr 0 [Constr 0 [B proverKey, Constr 1 []]]
    leafState k v = Constr 0 [I 3, B k, B v]

mkStepTx :: ByteString -> ByteString -> Integer -> Integer -> ByteString -> Data -> Bool -> Tx
mkStepTx txId leafVal inAda outAda destHash outState signed =
  let counted = commitModel 2 nodePhasRoot 3
   in emptyTx
        { inputs = [threadInput ownOutRef inAda]
        , referenceInputs =
            [ hubRefInput 0 hubHash queuePolicy
            , blockRefInput 0 queuePolicy ("MBLC" <> blockHeaderHash) counted 3
            ]
        , outputs = [threadOutput destHash outAda outState]
        , signatories = [PubKeyHash (Builtins.toBuiltin proverKey) | signed]
        , withdrawals = [(ScriptCredential (ScriptHash (Builtins.toBuiltin phasHash)), 0)]
        , redeemers = [(rewarding phasHash, List [B nodePhasRoot, B txId, B leafVal, sampleProof])]
        }

mkPassArgs :: ByteString -> ByteString -> Data -> [Data]
mkPassArgs txId leafVal datumD =
  [ B threadPolicy
  , B hubHash
  , B nextStepHash
  , datumD
  , mkInclusionArgs 0 0 0 1 txId leafVal nodePhasRoot sampleProof
  , toData ownOutRef
  ]

-- Fast verified-source projection check ---------------------------------------

verifiedProjectionTest :: TestTree
verifiedProjectionTest =
  testCase "pverifiedSourceCompactCbor matches canonical L2TransactionSourceV1" $ do
    let port = compiled (plam $ \src -> bytesOut (pverifiedSourceCompactCbor # (pasByteStr # src)))
        evalOne nf = fst (evaluated port [B nf.nfSourceCbor])
    assertEqual "absentValueHash is 32 zero bytes" (BS.replicate 32 0) absentValueHash
    assertEqual "code 0 canonical source projection" (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData (B fixtureCode0.nfCompact)))) (evalOne fixtureCode0)
    assertEqual "code 1 canonical source projection" (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData (B fixtureCode1.nfCompact)))) (evalOne fixtureCode1)

-- Suite -----------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "Midgard.FaultProof.Inclusion & StructuredDataCarriage"
    [ verifiedProjectionTest
    , probeWith
        ledger
        "inclusion_carriage_v1.delegated_chunk_membership.mint"
        (ofTransaction $ \info a -> boolOut (pdelegatedChunkMembership (str 0 a) (pasMap # pat txRedeemers info) (pat 1 a) (str 2 a) (str 3 a) (str 4 a)))
        (txCases delegatedMembershipCases)
    , probeWith
        ledger
        "inclusion_carriage_v1.delegated_chunk_non_membership.mint"
        (ofTransaction $ \info a -> boolOut (pdelegatedChunkNonMembership (str 0 a) (pasMap # pat txRedeemers info) (pat 1 a) (str 2 a) (str 3 a)))
        (txCases delegatedNonMembershipCases)
    , probeWith
        ledger
        "inclusion_carriage_v1.plutarch_phas_raw.mint"
        (ofTransaction $ \info a -> boolOut (pphasMembershipRaw preprodTesting (str 0 a) (str 1 a) (str 2 a) (pat 3 a) (pasMap # pat txRedeemers info)))
        (txCases phasRawCases)
    , probeWith
        ledger
        "inclusion_carriage_v1.verify_membership_carried.mint"
        (ofTransaction $ \info a -> boolOut (pverifyMembershipCarried preprodTesting (pat 0 a) (str 1 a) (str 2 a) (str 3 a) (pasMap # pat txRedeemers info)))
        (txCases membershipCarriedCases)
    , probeWith
        ledger
        "inclusion_carriage_v1.verify_non_membership_carried.mint"
        (ofTransaction $ \info a -> boolOut (pverifyNonMembershipCarried preprodTesting (pat 0 a) (str 1 a) (str 2 a) (pasMap # pat txRedeemers info)))
        (txCases nonMembershipCarriedCases)
    , probeWith
        ledger
        "inclusion_carriage_v1.verify_carried_counted_membership_v1.mint"
        (ofTransaction $ \info a -> boolOut (pverifyCarriedCountedMembershipV1 preprodTesting (pat 0 a) (pdomainTag (pat 1 a)) (str 2 a) (int 3 a) (str 4 a) (str 5 a) (pasMap # pat txRedeemers info)))
        (txCases carriedCountedCases)
    , probe
        ledger
        "inclusion_carriage_v1.carriage_compact_cbor_v1.mint"
        (plam $ \a -> bytesOut (pcarriageCompactCborV1 # pat 0 a))
        carriageCompactCases
    , probeWithInputs
        ledger
        "inclusion_carriage_v1.structured_resolve.mint"
        (plam $ \a refs -> presolve # pat 0 a # refs)
        structuredCases
    , probeWith
        ledger
        "inclusion_carriage_v1.verify_native_tx_in_state_queue_node.mint"
        ( ofTransaction $ \info a ->
            pverifyNativeTxInStateQueueNode
              (str 0 a)
              (str 1 a)
              (str 2 a)
              (str 4 a)
              (str 5 a)
              (int 6 a)
              (int 7 a)
              (pasList # pat txReferenceInputs info)
              (\r k v -> pphasMembershipRaw preprodTesting r k v (pat 3 a) (pasMap # pat txRedeemers info))
              ( \header view ->
                  pconstrOf
                    0
                    [ pat 11 header
                    , bytesOut view.witnessSetHash
                    , pmatch view.validityCode $ \case
                        PJust c -> pconstrOf 0 [pforgetData (pdata c)]
                        PNothing -> pconstrOf 1 []
                    ]
              )
        )
        (txCases verifyNodeCases)
    , probeWith
        ledger
        "inclusion_carriage_v1.pass_native_tx_to_next_step.mint"
        ( ofTransaction $ \info a ->
            let txInfoD = pforgetData (pconstrBuiltin # 0 # info)
                realSpendCtx = pconstrOf 0 [txInfoD, pconstrOf 1 [pat 4 a], pconstrOf 1 [pat 5 a, pat 3 a]]
             in pevaluated
                  ( pdirectNativeTxStep
                      preprodTesting
                      (pat 0 a)
                      (pat 1 a)
                      []
                      ( \ntx ->
                          ntx.move.nextHash #== str 2 a
                            #&& ntx.move.nextState #== pconstrOf 0 [pat 11 ntx.header, bytesOut ntx.txId, bytesOut ntx.view.witnessSetHash]
                      )
                      realSpendCtx
                  )
                  (pconstant (Constr 1 []))
        )
        (txCases passNativeTxCases)
    , probeWith
        ledger
        "inclusion_carriage_v1.pass_committed_transactions_leaf_to_next_step.mint"
        ( ofTransaction $ \info a ->
            let txInfoD = pforgetData (pconstrBuiltin # 0 # info)
                realSpendCtx = pconstrOf 0 [txInfoD, pconstrOf 1 [pat 4 a], pconstrOf 1 [pat 5 a, pat 3 a]]
             in pevaluated
                  ( pcommittedLeafStep
                      preprodTesting
                      (pat 0 a)
                      (pat 1 a)
                      []
                      ( \leaf ->
                          leaf.move.nextHash #== str 2 a
                            #&& leaf.move.nextState #== pconstrOf 0 [pat 11 leaf.header, bytesOut leaf.committedTxId, bytesOut leaf.committedLeafValue]
                      )
                      realSpendCtx
                  )
                  (pconstant (Constr 1 []))
        )
        (txCases passCommittedLeafCases)
    , testGroup
        "sizes"
        [ sizeOf "pdelegatedChunkMembership" (plam $ \a -> boolOut (pdelegatedChunkMembership (str 0 a) (pasMap # pat 5 a) (pat 1 a) (str 2 a) (str 3 a) (str 4 a)))
        , sizeOf "pdelegatedChunkNonMembership" (plam $ \a -> boolOut (pdelegatedChunkNonMembership (str 0 a) (pasMap # pat 4 a) (pat 1 a) (str 2 a) (str 3 a)))
        , sizeOf "pverifyMembershipCarried" (plam $ \a -> boolOut (pverifyMembershipCarried preprodTesting (pat 0 a) (str 1 a) (str 2 a) (str 3 a) (pasMap # pat 4 a)))
        , sizeOf "pverifyCarriedCountedMembershipV1" (plam $ \a -> boolOut (pverifyCarriedCountedMembershipV1 preprodTesting (pat 0 a) (pdomainTag (pat 1 a)) (str 2 a) (int 3 a) (str 4 a) (str 5 a) (pasMap # pat 6 a)))
        , sizeOf "pverifiedSourceCompactCbor" (plam $ \a -> bytesOut (pverifiedSourceCompactCbor # str 0 a))
        ]
    ]
