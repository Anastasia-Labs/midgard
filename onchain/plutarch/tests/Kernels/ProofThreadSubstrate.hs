{-# LANGUAGE DuplicateRecordFields #-}

{- | Probe suite for "Midgard.FaultProof.Substrate.Proof" against the 15 probes
of @tests/fixtures/aiken-kernel-probes/validators/proof_thread_substrate_v1_ext.ak@.

Expected values come from independent Haskell models (single-leaf MPF root
construction, counted-root hashing, CBOR ABI encoding, and direct rule checks)
plus the three exact ABI vectors of @proof-thread-substrate-v1.test.ak@.
-}
module Kernels.ProofThreadSubstrate (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Text (Text)
import Kernels.NativeTxSupport (blake, bs, encItem)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.Inclusion (absentValueHash)
import Midgard.FaultProof.Substrate.Proof
import Midgard.Lib.Context (txRedeemers)
import Midgard.Lib.Data (pat, pconstr, pconstrOf)
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..), ValidationSourceKind (Normal), pverifyTxCompactCborV1Of)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (serialiseScript)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, testCaseInfo)
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), emptyTx)
import Text.Printf (printf)

-- Independent helpers ---------------------------------------------------------

hex :: String -> ByteString
hex = BS.pack . go
  where
    go (a : b : rest) = fromIntegral (digit a * 16 + digit b) : go rest
    go _ = []
    digit c = length (takeWhile (/= c) "0123456789abcdef")

blake224 :: ByteString -> ByteString
blake224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

domainD :: Integer -> Data
domainD d = Constr d []

-- | Single-leaf MPF root (empty proof @[]@): @blake2b_256((0xff <> blake2b_256(k)) <> blake2b_256(v))@.
singleLeafRoot :: ByteString -> ByteString -> ByteString
singleLeafRoot k v = blake (BS.cons 0xff (blake k) <> blake v)

commitModel :: Integer -> ByteString -> Integer -> ByteString
commitModel dom phasRoot count
  | count == 0 && phasRoot == emptyMerkleTreeRoot = emptyMerkleTreeRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialised (domainD dom) <> phasRoot <> serialised (I count))

bytesOut :: Term s PByteString -> Term s PData
bytesOut = pforgetData . pdata

intOut :: Term s PInteger -> Term s PData
intOut = pforgetData . pdata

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
    , redeemers = rs
    }

-- Canonical transaction, header & membership fixtures -------------------------

bodyCborFixture :: ByteString
bodyCborFixture =
  let h n = "\x58\x20" <> bs 32 n
   in "\x8c"
        <> h 0x01
        <> h 0x02
        <> h 0x03
        <> "\x1a\x00\x03\x0d\x40"
        <> "\x20"
        <> "\x20"
        <> h 0x04
        <> h 0x05
        <> h 0x06
        <> h 0x07
        <> h 0x08
        <> "\x00"

witnessSetCborFixture :: ByteString
witnessSetCborFixture =
  let h n = "\x58\x20" <> bs 32 n
   in "\x83" <> h 0x11 <> h 0x12 <> h 0x13

witnessHashFixture :: ByteString
witnessHashFixture = blake witnessSetCborFixture

txIdFixture :: ByteString
txIdFixture = blake ("MidgardNativeTxBodyV1\x01" <> bodyCborFixture)

lengthsCborFixture :: ByteString
lengthsCborFixture = "\x89\x01\x01\x01\x01\x01\x01\x01\x01\x01"

-- | 3-element forced compact CBOR (@83 01 body wsh@) and 4-element normal compact CBOR (@84 01 body wsh 00@).
forcedCompactCborFixture, normalCompactCborFixture :: ByteString
forcedCompactCborFixture = "\x83\x01" <> bodyCborFixture <> "\x58\x20" <> witnessHashFixture
normalCompactCborFixture = "\x84\x01" <> bodyCborFixture <> "\x58\x20" <> witnessHashFixture <> "\x00"

-- | VerifiedTxSourceView Data with configurable @(txId, version, validityCode)@.
verifiedViewD :: ByteString -> Integer -> Maybe Integer -> Data
verifiedViewD tid ver mCode =
  let bodyD =
        Constr
          0
          [ B (bs 32 0x01)
          , B (bs 32 0x02)
          , B (bs 32 0x03)
          , I 200_000
          , I (-1)
          , I (-1)
          , B (bs 32 0x04)
          , B (bs 32 0x05)
          , B (bs 32 0x06)
          , B (bs 32 0x07)
          , B (bs 32 0x08)
          , I 0
          ]
      optCode = maybe (Constr 1 []) (\c -> Constr 0 [I c]) mCode
   in Constr 0 [B tid, I ver, Constr 0 [bodyD, B witnessHashFixture, optCode]]

orderKeyD, otherOrderKeyD :: Data
orderKeyD = Constr 0 [B (bs 32 0x77), I 0]
otherOrderKeyD = Constr 0 [B (bs 32 0x55), I 0]

orderKeyBytes :: ByteString
orderKeyBytes = serialised orderKeyD

-- | Wire-normative @RejectionReasonV1@ constructors (tags verified against @rejection-reason-v1.ak@).
reasonEmptyInputs, reasonInputNotFound, reasonInputNotFoundMut, reasonOutputMinAda, reasonUndecodable :: Data
reasonEmptyInputs = Constr 2 []
reasonInputNotFound = Constr 18 [I 1, I 2]
reasonInputNotFoundMut = Constr 18 [I 1, I 3]
reasonOutputMinAda = Constr 45 [I 2]
reasonUndecodable = Constr 48 [I 0, I 1, I 7]

forcedLeafD :: ByteString -> ByteString -> ByteString -> ByteString -> Data -> Data
forcedLeafD tid compact ws lens verdict =
  Constr 0 [B tid, Constr 0 [B compact, B ws, B lens], verdict]

verdictValidD :: Data
verdictValidD = Constr 0 []

verdictInvalidD :: Data -> Data
verdictInvalidD r = Constr 1 [r]

subjectD :: Integer -> Integer -> Integer -> ByteString -> ByteString -> Maybe Data -> Data
subjectD ver dir kind tid srcKey mReason =
  Constr 0 [I ver, I dir, I kind, B tid, B srcKey, maybe (Constr 1 []) (\r -> Constr 0 [r]) mReason]

acceptedSubject, forcedAcceptedSubject, forcedRejectedSubject :: Data
acceptedSubject = subjectD 1 0 0 txIdFixture "" Nothing
forcedAcceptedSubject = subjectD 1 0 1 txIdFixture orderKeyBytes Nothing
forcedRejectedSubject = subjectD 1 1 1 txIdFixture orderKeyBytes (Just reasonInputNotFound)

data HeaderRoots = HeaderRoots
  { hrPrevUtxos :: ByteString
  , hrForcedRoot :: ByteString
  , hrForcedCount :: Integer
  , hrTraceRoot :: ByteString
  , hrEventRoot :: ByteString
  , hrTotalEvents :: Integer
  , hrStepCount :: Integer
  }

defaultHeaderRoots :: HeaderRoots
defaultHeaderRoots =
  HeaderRoots
    { hrPrevUtxos = bs 32 0x10
    , hrForcedRoot = emptyMerkleTreeRoot
    , hrForcedCount = 0
    , hrTraceRoot = emptyMerkleTreeRoot
    , hrEventRoot = emptyMerkleTreeRoot
    , hrTotalEvents = 0
    , hrStepCount = 0
    }

headerD :: HeaderRoots -> Data
headerD hr =
  Constr
    0
    [ B hr.hrPrevUtxos
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B hr.hrForcedRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B hr.hrTraceRoot
    , B hr.hrEventRoot
    , B emptyMerkleTreeRoot
    , I 0
    , I hr.hrForcedCount
    , I 0
    , I 0
    , I hr.hrTotalEvents
    , I hr.hrStepCount
    , I 0
    , I 1_000
    , I 2_000
    , I 10
    , I 0
    , I 44
    , I 155_381
    , I 0
    , B (bs 28 0x00)
    , B (bs 28 0x26)
    , I 1
    ]

threadNameFor :: Data -> ByteString
threadNameFor hdr = "\x00\x00\x00\x07" <> blake224 (serialised hdr)

-- | Build a forced leaf membership + matching header + thread name.
mkForcedBundle :: Data -> Data -> Integer -> (ByteString, Data, Data, ByteString)
mkForcedBundle keyD leafD fCount =
  let phas = singleLeafRoot (serialised keyD) (serialised leafD)
      counted = commitModel 1 phas fCount
      hdr = headerD defaultHeaderRoots {hrForcedRoot = counted, hrForcedCount = fCount}
      mem = Constr 0 [B phas, keyD, leafD, List []]
   in (threadNameFor hdr, hdr, mem, phas)

-- | Build an event + transition step bundle (inline and carried memberships).
data PreStateBundle = PreStateBundle
  { pbThreadName :: ByteString
  , pbHeader :: Data
  , pbEventKey :: Data
  , pbEventVal :: Data
  , pbEventPhas :: ByteString
  , pbEventMembership :: Data
  , pbStepVal :: Data
  , pbStepPhas :: ByteString
  , pbStepMembership :: Data
  }

eventPreRootFixture, eventPostRootFixture :: ByteString
eventPreRootFixture = bs 32 0x77
eventPostRootFixture = bs 32 0x88

mkPreStateBundle :: Data -> Integer -> Integer -> Integer -> Integer -> Integer -> PreStateBundle
mkPreStateBundle evKey phaseTag stepIdx evStepIdx stepSchemaVer totalCnt =
  let evVal = Constr 0 [I evStepIdx, Constr phaseTag []]
      stepVal =
        Constr
          0
          [ I stepSchemaVer
          , I stepIdx
          , evKey
          , Constr phaseTag []
          , B eventPreRootFixture
          , B eventPostRootFixture
          , I 0
          , I 0
          ]
      evPhas = singleLeafRoot (serialised evKey) (serialised evVal)
      stPhas = singleLeafRoot (serialised (I stepIdx)) (serialised stepVal)
      evRoot = commitModel 5 evPhas totalCnt
      stRoot = commitModel 4 stPhas totalCnt
      hdr =
        headerD
          defaultHeaderRoots
            { hrTraceRoot = stRoot
            , hrEventRoot = evRoot
            , hrTotalEvents = totalCnt
            , hrStepCount = totalCnt
            }
      evMem = Constr 0 [domainD 5, B evRoot, B evPhas, I totalCnt, evKey, evVal, List []]
      stMem = Constr 0 [domainD 4, B stRoot, B stPhas, I totalCnt, I stepIdx, stepVal, List []]
   in PreStateBundle (threadNameFor hdr) hdr evKey evVal evPhas evMem stepVal stPhas stMem

-- Independent CBOR subject encoder model --------------------------------------

encodeSubjectModel :: Data -> Maybe ByteString
encodeSubjectModel = \case
  Constr 0 [I 1, I dir, I kind, B tid, B sk, reasonOpt]
    | BS.length tid == 32 -> case kind of
        0 | dir == 0 && BS.null sk && reasonOpt == Constr 1 [] -> Just ("\x86\x01\x00\x00\x58\x20" <> tid <> "\x40\x80")
        1 | not (BS.null sk) -> case (dir, reasonOpt) of
            (0, Constr 1 []) -> Just ("\x86\x01\x00\x01\x58\x20" <> tid <> encItem sk <> "\x80")
            (1, Constr 0 [r]) -> Just ("\x86\x01\x01\x01\x58\x20" <> tid <> encItem sk <> "\x81" <> serialised r)
            _ -> Nothing
        _ -> Nothing
  _ -> Nothing

-- Probe case sets -------------------------------------------------------------

openAcceptedCases :: [ProbeCase]
openAcceptedCases =
  [ ProbeCase "cost: valid accepted view (Some 0)" [verifiedViewD txIdFixture 1 (Just 0)] (Returns acceptedSubject)
  , ProbeCase "validity_code Some 1 fails" [verifiedViewD txIdFixture 1 (Just 1)] Fails
  , ProbeCase "validity_code None fails" [verifiedViewD txIdFixture 1 Nothing] Fails
  , ProbeCase "short tx_id (31B) fails" [verifiedViewD (BS.drop 1 txIdFixture) 1 (Just 0)] Fails
  , ProbeCase "wrong version 2 fails" [verifiedViewD txIdFixture 2 (Just 0)] Fails
  ]

openForcedCases :: [ProbeCase]
openForcedCases =
  [ ProbeCase "cost: ForcedTxValid leaf" [B tnValid, hdrValid, memValid] (Returns (Constr 0 [forcedAcceptedSubject, B witnessHashFixture]))
  , ProbeCase "cost: ForcedTxInvalid leaf (InputNotFound)" [B tnInvalid, hdrInvalid, memInvalid] (Returns (Constr 0 [forcedRejectedSubject, B witnessHashFixture]))
  , ProbeCase "wrong thread header hash fails" [B ("\x00\x00\x00\x07" <> bs 28 0xff), hdrValid, memValid] Fails
  , ProbeCase "substituted forced_transactions_root fails" [B tnBadRoot, hdrBadRoot, memValid] Fails
  , ProbeCase "substituted forced key fails" [B tnValid, hdrValid, Constr 0 [B phasValid, otherOrderKeyD, validLeaf, List []]] Fails
  , ProbeCase "4-field native compact rejected on forced valid" [B tnNative, hdrNative, memNative] Fails
  , ProbeCase "committed foreign tx_id fails body hash check" [B tnForeign, hdrForeign, memForeign] Fails
  , ProbeCase "trailing byte on compact_cbor fails" [B tnTrailing, hdrTrailing, memTrailing] Fails
  , ProbeCase "wrong witness_set_compact_cbor fails" [B tnBadWs, hdrBadWs, memBadWs] Fails
  , ProbeCase "forced_transaction_count 0 fails" [B tnZero, hdrZero, memValid] Fails
  ]
  where
    validLeaf = forcedLeafD txIdFixture forcedCompactCborFixture witnessSetCborFixture lengthsCborFixture verdictValidD
    invalidLeaf = forcedLeafD txIdFixture forcedCompactCborFixture witnessSetCborFixture lengthsCborFixture (verdictInvalidD reasonInputNotFound)
    nativeLeaf = forcedLeafD txIdFixture normalCompactCborFixture witnessSetCborFixture lengthsCborFixture verdictValidD
    foreignLeaf = forcedLeafD (bs 32 0x55) forcedCompactCborFixture witnessSetCborFixture lengthsCborFixture verdictValidD
    trailingLeaf = forcedLeafD txIdFixture (forcedCompactCborFixture <> "\x00") witnessSetCborFixture lengthsCborFixture verdictValidD
    badWsLeaf = forcedLeafD txIdFixture forcedCompactCborFixture ("\x83" <> "\x58\x20" <> bs 32 0x99 <> "\x58\x20" <> bs 32 0x99 <> "\x58\x20" <> bs 32 0x99) lengthsCborFixture verdictValidD
    (tnValid, hdrValid, memValid, phasValid) = mkForcedBundle orderKeyD validLeaf 1
    (tnInvalid, hdrInvalid, memInvalid, _) = mkForcedBundle orderKeyD invalidLeaf 1
    (tnNative, hdrNative, memNative, _) = mkForcedBundle orderKeyD nativeLeaf 1
    (tnForeign, hdrForeign, memForeign, _) = mkForcedBundle orderKeyD foreignLeaf 1
    (tnTrailing, hdrTrailing, memTrailing, _) = mkForcedBundle orderKeyD trailingLeaf 1
    (tnBadWs, hdrBadWs, memBadWs, _) = mkForcedBundle orderKeyD badWsLeaf 1
    hdrBadRoot = headerD defaultHeaderRoots {hrForcedRoot = bs 32 0x55, hrForcedCount = 1}
    tnBadRoot = threadNameFor hdrBadRoot
    hdrZero = headerD defaultHeaderRoots
    tnZero = threadNameFor hdrZero

openSubjectCases :: [ProbeCase]
openSubjectCases =
  [ ProbeCase "cost: AcceptedSource" [B tnValid, Constr 0 [hdrValid, verifiedViewD txIdFixture 1 (Just 0)]] (Returns acceptedSubject)
  , ProbeCase "cost: ForcedSource valid" [B tnValid, Constr 1 [hdrValid, memValid]] (Returns forcedAcceptedSubject)
  , ProbeCase "cost: ForcedSource invalid" [B tnInvalid, Constr 1 [hdrInvalid, memInvalid]] (Returns forcedRejectedSubject)
  , ProbeCase "AcceptedSource with validity_code Some 1 fails" [B tnValid, Constr 0 [hdrValid, verifiedViewD txIdFixture 1 (Just 1)]] Fails
  , ProbeCase "ForcedSource with substituted thread header fails" [B tnValid, Constr 1 [hdrOther, memValid]] Fails
  ]
  where
    validLeaf = forcedLeafD txIdFixture forcedCompactCborFixture witnessSetCborFixture lengthsCborFixture verdictValidD
    invalidLeaf = forcedLeafD txIdFixture forcedCompactCborFixture witnessSetCborFixture lengthsCborFixture (verdictInvalidD reasonInputNotFound)
    (tnValid, hdrValid, memValid, phasValid) = mkForcedBundle orderKeyD validLeaf 1
    (tnInvalid, hdrInvalid, memInvalid, _) = mkForcedBundle orderKeyD invalidLeaf 1
    hdrOther = headerD defaultHeaderRoots {hrPrevUtxos = bs 32 0xee, hrForcedRoot = commitModel 1 phasValid 1, hrForcedCount = 1}

openForcedLeafRawCases :: [ProbeCase]
openForcedLeafRawCases =
  [ ProbeCase "cost: valid raw forced leaf (typed CBOR)" [hdrValid, B orderKeyBytes, B rawLeaf, B phasValid, List []] (Returns (B rawLeaf))
  , ProbeCase "valid raw malformed leaf bytes" [hdrMal, B "raw-k", B "\xde\xad\xbe\xef", B phasMal, List []] (Returns (B "\xde\xad\xbe\xef"))
  , ProbeCase "one byte appended to leaf fails" [hdrValid, B orderKeyBytes, B (rawLeaf <> "\x00"), B phasValid, List []] Fails
  , ProbeCase "wrong raw_key fails" [hdrValid, B "wrong-key", B rawLeaf, B phasValid, List []] Fails
  , ProbeCase "wrong phas_root fails" [hdrValid, B orderKeyBytes, B rawLeaf, B (bs 32 0xaa), List []] Fails
  , ProbeCase "count 0 header fails" [headerD defaultHeaderRoots, B orderKeyBytes, B rawLeaf, B emptyMerkleTreeRoot, List []] Fails
  ]
  where
    validLeaf = forcedLeafD txIdFixture forcedCompactCborFixture witnessSetCborFixture lengthsCborFixture verdictValidD
    rawLeaf = serialised validLeaf
    (_, hdrValid, _, phasValid) = mkForcedBundle orderKeyD validLeaf 1
    phasMal = singleLeafRoot "raw-k" "\xde\xad\xbe\xef"
    hdrMal = headerD defaultHeaderRoots {hrForcedRoot = commitModel 1 phasMal 2, hrForcedCount = 2}

encodeSubjectCases :: [ProbeCase]
encodeSubjectCases =
  [ -- Exact ABI golden vectors from proof-thread-substrate-v1.test.ak:422-442!
    ProbeCase
      "cost: Aiken ABI vector accepted"
      [subjectD 1 0 0 abiTxId "" Nothing]
      (Returns (B (hex "860100005820d4eafc0f14a743a05c3e5cc1aa36f26b420ec12a8a3c4473c5a458cd04c11f234080")))
  , ProbeCase
      "cost: Aiken ABI vector forced accepted"
      [subjectD 1 0 1 abiTxId orderKeyBytes Nothing]
      (Returns (B (hex "860100015820d4eafc0f14a743a05c3e5cc1aa36f26b420ec12a8a3c4473c5a458cd04c11f235827d8799f5820777777777777777777777777777777777777777777777777777777777777777700ff80")))
  , ProbeCase
      "cost: Aiken ABI vector forced rejected InputNotFound"
      [subjectD 1 1 1 abiTxId orderKeyBytes (Just reasonInputNotFound)]
      (Returns (B (hex "860101015820d4eafc0f14a743a05c3e5cc1aa36f26b420ec12a8a3c4473c5a458cd04c11f235827d8799f5820777777777777777777777777777777777777777777777777777777777777777700ff81d9050b9f0102ff")))
  , mk "forced rejected 0-field EmptyInputs with short source_key (5B)" (subjectD 1 1 1 txIdFixture "short" (Just reasonEmptyInputs))
  , mk "forced rejected 3-field PlutusScriptUndecodable with 260B source_key" (subjectD 1 1 1 txIdFixture (bs 260 0xab) (Just reasonUndecodable))
  , mk "non-canonical version 2 fails" (subjectD 2 0 0 txIdFixture "" Nothing)
  , mk "non-canonical 31B tx_id fails" (subjectD 1 0 0 (bs 31 0x01) "" Nothing)
  , mk "non-canonical accepted direction 1 fails" (subjectD 1 1 0 txIdFixture "" (Just reasonInputNotFound))
  , mk "non-canonical accepted non-empty source_key fails" (subjectD 1 0 0 txIdFixture "x" Nothing)
  , mk "non-canonical accepted with Some reason fails" (subjectD 1 0 0 txIdFixture "" (Just reasonEmptyInputs))
  , mk "non-canonical forced empty source_key fails" (subjectD 1 0 1 txIdFixture "" Nothing)
  , mk "non-canonical forced direction 0 with Some reason fails" (subjectD 1 0 1 txIdFixture orderKeyBytes (Just reasonEmptyInputs))
  , mk "non-canonical forced direction 1 with None reason fails" (subjectD 1 1 1 txIdFixture orderKeyBytes Nothing)
  , mk "non-canonical direction 2 fails" (subjectD 1 2 1 txIdFixture orderKeyBytes Nothing)
  , mk "non-canonical source_kind 2 fails" (subjectD 1 0 2 txIdFixture "" Nothing)
  ]
  where
    abiTxId = hex "d4eafc0f14a743a05c3e5cc1aa36f26b420ec12a8a3c4473c5a458cd04c11f23"
    mk label s = ProbeCase label [s] (maybe Fails (Returns . B) (encodeSubjectModel s))

eventKeyMatchesCases :: [ProbeCase]
eventKeyMatchesCases =
  [ ProbeCase "cost: L2 key matches accepted subject" [l2Key, acceptedSubject] (Returns (boolD True))
  , ProbeCase "cost: Forced key matches forced accepted subject" [forcedKey, forcedAcceptedSubject] (Returns (boolD True))
  , ProbeCase "Forced key matches forced rejected subject" [forcedKey, forcedRejectedSubject] (Returns (boolD True))
  , ProbeCase "Forced key mismatches accepted subject" [forcedKey, acceptedSubject] (Returns (boolD False))
  , ProbeCase "L2 key mismatches forced subject" [l2Key, forcedAcceptedSubject] (Returns (boolD False))
  , ProbeCase "L2 key wrong tx_id mismatches accepted subject" [Constr 2 [B (bs 32 0x55)], acceptedSubject] (Returns (boolD False))
  , ProbeCase "Forced key wrong order id mismatches forced subject" [Constr 1 [otherOrderKeyD], forcedAcceptedSubject] (Returns (boolD False))
  , ProbeCase "WithdrawalEventKey returns False" [Constr 0 [orderKeyD], acceptedSubject] (Returns (boolD False))
  , ProbeCase "DepositEventKey returns False" [Constr 3 [orderKeyD], forcedAcceptedSubject] (Returns (boolD False))
  , ProbeCase "non-canonical subject fails even on WithdrawalEventKey" [Constr 0 [orderKeyD], subjectD 2 0 0 txIdFixture "" Nothing] Fails
  ]
  where
    l2Key = Constr 2 [B txIdFixture]
    forcedKey = Constr 1 [orderKeyD]

eventPreStateCases :: [ProbeCase]
eventPreStateCases =
  [ ProbeCase "cost: valid L2Transaction pre-state (step 0 of 1)" [bL2.pbHeader, bL2.pbEventKey, bL2.pbEventMembership, bL2.pbStepMembership] (Returns (preD 0))
  , ProbeCase "cost: valid ForcedTransaction pre-state (step 2 of 5)" [bForced.pbHeader, bForced.pbEventKey, bForced.pbEventMembership, bForced.pbStepMembership] (Returns (preD 2))
  , ProbeCase "valid Withdrawal pre-state (tag 0)" [bWd.pbHeader, bWd.pbEventKey, bWd.pbEventMembership, bWd.pbStepMembership] (Returns (preD 0))
  , ProbeCase "valid Deposit pre-state (tag 3)" [bDep.pbHeader, bDep.pbEventKey, bDep.pbEventMembership, bDep.pbStepMembership] (Returns (preD 1))
  , ProbeCase "mismatched event_key argument fails" [bL2.pbHeader, Constr 2 [B (bs 32 0xee)], bL2.pbEventMembership, bL2.pbStepMembership] Fails
  , ProbeCase "step_index /= event.step_index fails" [bBadEvIdx.pbHeader, bBadEvIdx.pbEventKey, bBadEvIdx.pbEventMembership, bBadEvIdx.pbStepMembership] Fails
  , ProbeCase "step schema_version 0 fails" [bBadVer.pbHeader, bBadVer.pbEventKey, bBadVer.pbEventMembership, bBadVer.pbStepMembership] Fails
  , ProbeCase "step_index >= count fails" [bOutRange.pbHeader, bOutRange.pbEventKey, bOutRange.pbEventMembership, bOutRange.pbStepMembership] Fails
  , ProbeCase "wrong phase for event_key fails" [bBadPhase.pbHeader, bBadPhase.pbEventKey, bBadPhase.pbEventMembership, bBadPhase.pbStepMembership] Fails
  , ProbeCase "step.event_key /= event_key fails" [bL2.pbHeader, bL2.pbEventKey, bL2.pbEventMembership, bOtherStep.pbStepMembership] Fails
  ]
  where
    preD idx = Constr 0 [I idx, B eventPreRootFixture, B eventPostRootFixture]
    bL2 = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 0 0 1 1
    bForced = mkPreStateBundle (Constr 1 [orderKeyD]) 1 2 2 1 5
    bWd = mkPreStateBundle (Constr 0 [orderKeyD]) 0 0 0 1 2
    bDep = mkPreStateBundle (Constr 3 [orderKeyD]) 3 1 1 1 3
    bBadEvIdx = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 0 1 1 2
    bBadVer = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 0 0 0 1
    bOutRange = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 1 1 1 1
    bBadPhase = mkPreStateBundle (Constr 2 [B txIdFixture]) 1 0 0 1 1
    bOtherStep = mkPreStateBundle (Constr 2 [B (bs 32 0xee)]) 2 0 0 1 1

subjectPreRootCases :: [ProbeCase]
subjectPreRootCases =
  [ ProbeCase "cost: accepted subject returns event pre_root" [B bL2.pbThreadName, acceptedSubject, bL2.pbHeader, bL2.pbEventMembership, bL2.pbStepMembership] (Returns (B eventPreRootFixture))
  , ProbeCase "cost: forced subject returns event pre_root" [B bForced.pbThreadName, forcedAcceptedSubject, bForced.pbHeader, bForced.pbEventMembership, bForced.pbStepMembership] (Returns (B eventPreRootFixture))
  , ProbeCase "wrong thread header fails" [B ("\x00\x00\x00\x07" <> bs 28 0xee), acceptedSubject, bL2.pbHeader, bL2.pbEventMembership, bL2.pbStepMembership] Fails
  , ProbeCase "another transaction's subject fails" [B bL2.pbThreadName, subjectD 1 0 0 (bs 32 0x99) "" Nothing, bL2.pbHeader, bL2.pbEventMembership, bL2.pbStepMembership] Fails
  , ProbeCase "forced subject on L2 event fails" [B bL2.pbThreadName, forcedAcceptedSubject, bL2.pbHeader, bL2.pbEventMembership, bL2.pbStepMembership] Fails
  ]
  where
    bL2 = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 0 0 1 1
    bForced = mkPreStateBundle (Constr 1 [orderKeyD]) 1 2 2 1 5

-- Carried counted membership doors (tx redeemers) -----------------------------

phasHash, chunkHash :: ByteString
phasHash = preprodTesting.phasValidatorHash
chunkHash = preprodTesting.mpfChunkedVerifyValidatorHash

carriedMemDirect :: ByteString -> Data -> Data -> Data
carriedMemDirect phas key val = Constr 0 [B phas, key, val, Constr 0 [List []]]

carriedMemChunk :: ByteString -> Data -> Data -> [Integer] -> Data
carriedMemChunk phas key val idxs = Constr 0 [B phas, key, val, Constr 1 [Constr 0 [List (I <$> idxs)]]]

phasTx :: ByteString -> Data -> Data -> Tx
phasTx phas key val = withRedeemers [(rewarding phasHash, List [B phas, B (serialised key), B (serialised val), List []])]

chunkTx :: ByteString -> Data -> Data -> [Integer] -> Tx
chunkTx phas key val idxs =
  withRedeemers [(rewarding chunkHash, Constr 0 [Constr 0 [], B phas, B (serialised key), B (blake (serialised val)), List (I <$> idxs)])]

eventStepIndexCases :: [TxCase]
eventStepIndexCases =
  [ TxCase "cost: L2 direct carried event door (step 0 of 1)" (phasTx b0.pbEventPhas b0.pbEventKey b0.pbEventVal) [b0.pbHeader, acceptedSubject, carriedMemDirect b0.pbEventPhas b0.pbEventKey b0.pbEventVal] (Returns (I 0))
  , TxCase "cost: Forced published-chunk event door (step 4 of 5)" (chunkTx bF.pbEventPhas bF.pbEventKey bF.pbEventVal [0, 1]) [bF.pbHeader, forcedRejectedSubject, carriedMemChunk bF.pbEventPhas bF.pbEventKey bF.pbEventVal [0, 1]] (Returns (I 4))
  , TxCase "step_index == transition_step_count fails" (phasTx bPast.pbEventPhas bPast.pbEventKey bPast.pbEventVal) [bPast.pbHeader, acceptedSubject, carriedMemDirect bPast.pbEventPhas bPast.pbEventKey bPast.pbEventVal] Fails
  , TxCase "negative step_index -1 fails" (phasTx bNeg.pbEventPhas bNeg.pbEventKey bNeg.pbEventVal) [bNeg.pbHeader, acceptedSubject, carriedMemDirect bNeg.pbEventPhas bNeg.pbEventKey bNeg.pbEventVal] Fails
  , TxCase "wrong header event_to_step_root fails" (phasTx b0.pbEventPhas b0.pbEventKey b0.pbEventVal) [hdrBadRoot, acceptedSubject, carriedMemDirect b0.pbEventPhas b0.pbEventKey b0.pbEventVal] Fails
  , TxCase "wrong phase fails" (phasTx bBadPh.pbEventPhas bBadPh.pbEventKey bBadPh.pbEventVal) [bBadPh.pbHeader, acceptedSubject, carriedMemDirect bBadPh.pbEventPhas bBadPh.pbEventKey bBadPh.pbEventVal] Fails
  , TxCase "non-canonical accepted subject (direction 1) fails" (phasTx b0.pbEventPhas b0.pbEventKey b0.pbEventVal) [b0.pbHeader, subjectD 1 1 0 txIdFixture "" Nothing, carriedMemDirect b0.pbEventPhas b0.pbEventKey b0.pbEventVal] Fails
  , TxCase "missing redeemer fails" (withRedeemers []) [b0.pbHeader, acceptedSubject, carriedMemDirect b0.pbEventPhas b0.pbEventKey b0.pbEventVal] Fails
  ]
  where
    b0 = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 0 0 1 1
    bF = mkPreStateBundle (Constr 1 [orderKeyD]) 1 4 4 1 5
    bPast = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 1 1 1 1
    bNeg = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 (-1) (-1) 1 1
    bBadPh = mkPreStateBundle (Constr 2 [B txIdFixture]) 1 0 0 1 1
    hdrBadRoot = headerD defaultHeaderRoots {hrEventRoot = commitModel 5 (bs 32 0xaa) 1, hrTotalEvents = 1, hrStepCount = 1}

selectedPreStateCases :: [TxCase]
selectedPreStateCases =
  [ TxCase "cost: L2 direct carried transition door (step 0)" (phasTx b0.pbStepPhas (I 0) b0.pbStepVal) [b0.pbHeader, acceptedSubject, I 0, carriedMemDirect b0.pbStepPhas (I 0) b0.pbStepVal] (Returns (preD 0))
  , TxCase "cost: Forced published-chunk transition door (step 4)" (chunkTx bF.pbStepPhas (I 4) bF.pbStepVal [0]) [bF.pbHeader, forcedRejectedSubject, I 4, carriedMemChunk bF.pbStepPhas (I 4) bF.pbStepVal [0]] (Returns (preD 4))
  , TxCase "wrong selected_step_index fails" (phasTx bF.pbStepPhas (I 4) bF.pbStepVal) [bF.pbHeader, forcedRejectedSubject, I 3, carriedMemDirect bF.pbStepPhas (I 4) bF.pbStepVal] Fails
  , TxCase "schema_version 0 fails" (phasTx bBadVer.pbStepPhas (I 0) bBadVer.pbStepVal) [bBadVer.pbHeader, acceptedSubject, I 0, carriedMemDirect bBadVer.pbStepPhas (I 0) bBadVer.pbStepVal] Fails
  , TxCase "mismatched subject fails" (phasTx b0.pbStepPhas (I 0) b0.pbStepVal) [b0.pbHeader, forcedAcceptedSubject, I 0, carriedMemDirect b0.pbStepPhas (I 0) b0.pbStepVal] Fails
  , TxCase "wrong step.phase fails" (phasTx bBadPh.pbStepPhas (I 0) bBadPh.pbStepVal) [bBadPh.pbHeader, acceptedSubject, I 0, carriedMemDirect bBadPh.pbStepPhas (I 0) bBadPh.pbStepVal] Fails
  , TxCase "wrong chunk claim fails" (withRedeemers [(rewarding chunkHash, Constr 0 [Constr 0 [], B bF.pbStepPhas, B (serialised (I 4)), B absentValueHash, List [I 0]])]) [bF.pbHeader, forcedRejectedSubject, I 4, carriedMemChunk bF.pbStepPhas (I 4) bF.pbStepVal [0]] Fails
  ]
  where
    preD idx = Constr 0 [I idx, B eventPreRootFixture, B eventPostRootFixture]
    b0 = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 0 0 1 1
    bF = mkPreStateBundle (Constr 1 [orderKeyD]) 1 4 4 1 5
    bBadVer = mkPreStateBundle (Constr 2 [B txIdFixture]) 2 0 0 0 1
    bBadPh = mkPreStateBundle (Constr 2 [B txIdFixture]) 1 0 0 1 1

-- Rejection-reason & terminal polarity cases ----------------------------------

rejectionReasonCases :: [ProbeCase]
rejectionReasonCases =
  [ ProbeCase "cost: canonical forced rejection (InputNotFound)" [forcedRejectedSubject] (Returns reasonInputNotFound)
  , ProbeCase "canonical forced rejection (EmptyInputs)" [subjectD 1 1 1 txIdFixture orderKeyBytes (Just reasonEmptyInputs)] (Returns reasonEmptyInputs)
  , ProbeCase "canonical forced rejection (PlutusScriptUndecodable)" [subjectD 1 1 1 txIdFixture orderKeyBytes (Just reasonUndecodable)] (Returns reasonUndecodable)
  , ProbeCase "forced acceptance (None) fails" [forcedAcceptedSubject] Fails
  , ProbeCase "accepted subject (None) fails" [acceptedSubject] Fails
  , ProbeCase "non-canonical accepted with Some reason fails" [subjectD 1 0 0 txIdFixture "" (Just reasonEmptyInputs)] Fails
  , ProbeCase "non-canonical version 2 with Some reason fails" [subjectD 2 1 1 txIdFixture orderKeyBytes (Just reasonInputNotFound)] Fails
  ]

bindExactReasonCases :: [ProbeCase]
bindExactReasonCases =
  [ ProbeCase "cost: exact match (InputNotFound)" [forcedRejectedSubject, reasonInputNotFound] (Returns reasonInputNotFound)
  , ProbeCase "coordinate mutation (input_index 3 vs 2) fails" [forcedRejectedSubject, reasonInputNotFoundMut] Fails
  , ProbeCase "constructor mutation (OutputBelowMinAda) fails" [forcedRejectedSubject, reasonOutputMinAda] Fails
  , ProbeCase "non-canonical subject fails" [subjectD 2 1 1 txIdFixture orderKeyBytes (Just reasonInputNotFound), reasonInputNotFound] Fails
  ]

openedReasonCases :: [ProbeCase]
openedReasonCases =
  [ ProbeCase "cost: opened forced rejection" [forcedRejectedSubject] (Returns reasonInputNotFound)
  , ProbeCase "skips canonicity check on Some reason (matches Aiken)" [subjectD 2 1 1 txIdFixture orderKeyBytes (Just reasonEmptyInputs)] (Returns reasonEmptyInputs)
  , ProbeCase "None fails" [forcedAcceptedSubject] Fails
  ]

bindOpenedReasonCases :: [ProbeCase]
bindOpenedReasonCases =
  [ ProbeCase "cost: exact match on opened subject" [forcedRejectedSubject, reasonInputNotFound] (Returns reasonInputNotFound)
  , ProbeCase "skips canonicity when matching reason (matches Aiken)" [subjectD 2 1 1 txIdFixture orderKeyBytes (Just reasonInputNotFound), reasonInputNotFound] (Returns reasonInputNotFound)
  , ProbeCase "coordinate mutation fails" [forcedRejectedSubject, reasonInputNotFoundMut] Fails
  , ProbeCase "constructor mutation fails" [forcedRejectedSubject, reasonOutputMinAda] Fails
  , ProbeCase "None fails" [forcedAcceptedSubject, reasonInputNotFound] Fails
  ]

terminalCases :: [ProbeCase]
terminalCases =
  [ ProbeCase "cost: accepted + True -> True" [acceptedSubject, boolD True] (Returns (boolD True))
  , ProbeCase "accepted + False -> False" [acceptedSubject, boolD False] (Returns (boolD False))
  , ProbeCase "forced accepted + True -> True" [forcedAcceptedSubject, boolD True] (Returns (boolD True))
  , ProbeCase "forced accepted + False -> False" [forcedAcceptedSubject, boolD False] (Returns (boolD False))
  , ProbeCase "cost: forced rejected + False -> True" [forcedRejectedSubject, boolD False] (Returns (boolD True))
  , ProbeCase "forced rejected + True -> False" [forcedRejectedSubject, boolD True] (Returns (boolD False))
  , ProbeCase "non-canonical reasonless rejection fails" [subjectD 1 1 1 txIdFixture orderKeyBytes Nothing, boolD False] Fails
  , ProbeCase "non-canonical version 2 fails" [subjectD 2 0 0 txIdFixture "" Nothing, boolD True] Fails
  ]

-- Direct unit check of popenAcceptedSubjectV1Of -------------------------------

openAcceptedOfTest :: TestTree
openAcceptedOfTest =
  testCase "popenAcceptedSubjectV1Of agrees with open_accepted_subject_v1" $ do
    let script =
          compiled $ plam $ \txIdD compactD ->
            plet (pasByteStr # txIdD) $ \tid ->
              pverifyTxCompactCborV1Of Normal tid (pasByteStr # compactD) $ \view ->
                popenAcceptedSubjectV1Of tid view
        evalOne tid c = fst (evaluated script [B tid, B c])
        badCodeCompact = "\x84\x01" <> bodyCborFixture <> "\x58\x20" <> witnessHashFixture <> "\x01"
    assertEqual
      "valid normal compact (code 0)"
      (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData acceptedSubject)))
      (evalOne txIdFixture normalCompactCborFixture)
    assertEqual "normal compact with code 1 fails" Nothing (evalOne txIdFixture badCodeCompact)

-- Suite -----------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "Midgard.FaultProof.Substrate.Proof"
    [ openAcceptedOfTest
    , run "proof_thread_substrate_v1_ext.open_subject_v1" (plam $ \a -> popenSubjectV1 # str 0 a # pat 1 a) openSubjectCases
    , run "proof_thread_substrate_v1_ext.open_accepted_subject_v1" (plam $ \a -> popenAcceptedSubjectV1Data # pat 0 a) openAcceptedCases
    , run
        "proof_thread_substrate_v1_ext.open_forced_subject_v1"
        (plam $ \a -> popenForcedSubjectV1 (str 0 a) (pat 1 a) (pat 2 a) (\sub view -> pconstrOf 0 [sub, bytesOut view.witnessSetHash]))
        openForcedCases
    , run
        "proof_thread_substrate_v1_ext.open_forced_leaf_raw_v1"
        (plam $ \a -> bytesOut (popenForcedLeafRawV1 # pat 0 a # str 1 a # str 2 a # str 3 a # (pasList # pat 4 a)))
        openForcedLeafRawCases
    , run "proof_thread_substrate_v1_ext.encode_verdict_subject_v1" (plam $ \a -> bytesOut (pencodeVerdictSubjectV1 # pat 0 a)) encodeSubjectCases
    , run "proof_thread_substrate_v1_ext.event_key_matches_subject_v1" (plam $ \a -> boolOut (peventKeyMatchesSubjectV1 # pat 0 a # pat 1 a)) eventKeyMatchesCases
    , run
        "proof_thread_substrate_v1_ext.event_pre_state_v1"
        (plam $ \a -> peventPreStateV1 (pat 0 a) (pat 1 a) (pat 2 a) (pat 3 a) peventPreStateData)
        eventPreStateCases
    , run
        "proof_thread_substrate_v1_ext.subject_event_pre_root_v1"
        (plam $ \a -> bytesOut (psubjectEventPreRootV1 # str 0 a # pat 1 a # pat 2 a # pat 3 a # pat 4 a))
        subjectPreRootCases
    , probeWith
        ledger
        "proof_thread_substrate_v1_ext.subject_event_step_index_v1.mint"
        (ofTransaction $ \info a -> intOut (psubjectEventStepIndexV1 preprodTesting (pat 0 a) (pat 1 a) (pat 2 a) (pasMap # pat txRedeemers info)))
        (txCases eventStepIndexCases)
    , probeWith
        ledger
        "proof_thread_substrate_v1_ext.subject_selected_event_pre_state_v1.mint"
        ( ofTransaction $ \info a ->
            psubjectSelectedEventPreStateV1
              preprodTesting
              (pat 0 a)
              (pat 1 a)
              (int 2 a)
              (pat 3 a)
              (pasMap # pat txRedeemers info)
              peventPreStateData
        )
        (txCases selectedPreStateCases)
    , run "proof_thread_substrate_v1_ext.rejection_reason_of_v1" (plam $ \a -> prejectionReasonOfV1 # pat 0 a) rejectionReasonCases
    , run "proof_thread_substrate_v1_ext.bind_exact_rejection_reason_v1" (plam $ \a -> pbindExactRejectionReasonV1 # pat 0 a # pat 1 a) bindExactReasonCases
    , run "proof_thread_substrate_v1_ext.opened_rejection_reason_v1" (plam $ \a -> popenedRejectionReasonV1 # pat 0 a) openedReasonCases
    , run "proof_thread_substrate_v1_ext.bind_opened_rejection_reason_v1" (plam $ \a -> pbindOpenedRejectionReasonV1 # pat 0 a # pat 1 a) bindOpenedReasonCases
    , run "proof_thread_substrate_v1_ext.terminal_contradiction_v1" (plam $ \a -> boolOut (pterminalContradictionV1 # pat 0 a # pconstr (pat 1 a) (\t _ -> t #== 1))) terminalCases
    , testGroup
        "sizes"
        [ sizeOf "psubjectEventStepIndexV1" (plam $ \a -> intOut (psubjectEventStepIndexV1 preprodTesting (pat 0 a) (pat 1 a) (pat 2 a) (pasMap # pat 3 a)))
        , sizeOf "psubjectSelectedEventPreStateV1" (plam $ \a -> psubjectSelectedEventPreStateV1 preprodTesting (pat 0 a) (pat 1 a) (int 2 a) (pat 3 a) (pasMap # pat 4 a) peventPreStateData)
        ]
    ]
  where
    run :: Text -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [ProbeCase] -> TestTree
    run fn = probe ledger (fn <> ".mint")
