{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for all twelve remaining non-claim
@direct_script_derivation/*.main@ validators (P059 + P060) against the Aiken
build:

* @bind_event.main@
* @bind_pre_state.main@
* @purpose_select.main@
* @spend_select.main@
* @spend_scan.main@
* @mint_grammar.main@
* @mint_scan.main@
* @receive_start.main@
* @receive_grammar.main@
* @receive_outputs.main@
* @receive_finish.main@
* @receive_declaration.main@
-}
module Validators.FaultProofs.DirectScriptDerivationMain (tests) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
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
  grammarDigest,
  inlineC,
  rawC,
  rawIn,
  split,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  purposeCases,
  refAt,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

-- Protocol identities & independent Haskell models ----------------------------

mainCat4 :: [Word8]
mainCat4 = [0, 0, 0, 0x3f]

lookupHash, spendSelHash, spendScanHash, mintGramHash, mintScanHash, recStartHash, recGramHash, recOutHash, recFinHash, recDeclHash, otherHash :: ByteString
lookupHash = hash28 0x71
spendSelHash = hash28 0x72
spendScanHash = hash28 0x73
mintGramHash = hash28 0x74
mintScanHash = hash28 0x75
recStartHash = hash28 0x76
recGramHash = hash28 0x77
recOutHash = hash28 0x78
recFinHash = hash28 0x79
recDeclHash = hash28 0x7a
otherHash = hash28 0x7b

hashA, hashB, hashKey, hashStake :: ByteString
hashA = bytes 28 0x22
hashB = bytes 28 0x33
hashKey = bytes 28 0x44
hashStake = bytes 28 0x55

txIdLow, txIdMid, txIdHigh, rootA, preRootA, postRootA :: ByteString
txIdLow = bytes 32 0x11
txIdMid = bytes 32 0x22
txIdHigh = bytes 32 0x33
rootA = bytes 32 0x44
preRootA = bytes 32 0xaa
postRootA = bytes 32 0xbb

phasPurposeL, chunkPurposeL :: ScriptPurpose
phasPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)))
chunkPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)))

phasCred, chunkCred :: Credential
phasCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash))
chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

cborUint :: Integer -> ByteString
cborUint n
  | n < 0 = error "cborUint negative"
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = "\x19" <> be 2 n
  | n < 4_294_967_296 = "\x1a" <> be 4 n
  | otherwise = "\x1b" <> be 8 n

cborBytes :: ByteString -> ByteString
cborBytes b =
  let n = toInteger (BS.length b)
   in (if n < 24 then BS.singleton (fromInteger (64 + n)) else if n < 256 then BS.pack [0x58, fromInteger n] else "\x59" <> be 2 n) <> b

-- | Block header with configurable event_to_step_root and transition_trace_root.
mkTraceHeader :: ByteString -> Integer -> ByteString -> Integer -> ByteString -> ByteString -> Integer -> Data
mkTraceHeader txRoot txCnt forcedRoot forcedCnt tracePhas eventPhas stepCnt =
  Constr
    0
    [ B (bytes 32 0x90) -- 0 prev_utxos_root (distinct from preRootA)
    , B emptyRoot -- 1 utxos_root
    , B emptyRoot -- 2 withdrawals_root
    , B (countedRoot 1 forcedRoot forcedCnt) -- 3 forced_transactions_root
    , B (countedRoot 2 txRoot txCnt) -- 4 transactions_root
    , B emptyRoot -- 5 deposits_root
    , B (countedRoot 4 tracePhas stepCnt) -- 6 transition_trace_root
    , B (countedRoot 5 eventPhas stepCnt) -- 7 event_to_step_root
    , B emptyRoot -- 8 validation_traces_root
    , I 0 -- 9 withdrawal_count
    , I forcedCnt -- 10 forced_transaction_count
    , I txCnt -- 11 l2_transaction_count
    , I 0 -- 12 deposit_count
    , I stepCnt -- 13 total_event_count
    , I stepCnt -- 14 transition_step_count
    , I 0 -- 15 validation_trace_count
    , I 1_000 -- 16 start_time
    , I 2_000 -- 17 end_time
    , I 10 -- 18 block_slot
    , I 0 -- 19 expected_network_id
    , I 44 -- 20 min_fee_a
    , I 155_381 -- 21 min_fee_b
    , I 0 -- 22 total_fees
    , B (hash28 0x00) -- 23 prev_header_hash
    , B (hash28 0x01) -- 24 operator_vkey
    , I 1 -- 25 protocol_version
    ]

-- | Canonical @LedgerOutputCommitmentV1@ descriptor with an arbitrary address.
outputDescriptorForAddr :: Integer -> ByteString -> ByteString
outputDescriptorForAddr outIdx addr =
  let summary = "\x83" <> h32 rootA <> "\x01\x01"
   in "\x90\x01"
        <> cborUint outIdx
        <> cborUint 50
        <> h32 rootA
        <> cborBytes addr
        <> cborUint 5_000_000
        <> cborUint 0
        <> h32 rootA
        <> cborUint 5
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
  let entries = mconcat [cborBytes ("a" <> be 2 i) <> "\x01" | i <- [0 .. 3199 :: Integer]]
   in "\x82\x58\x1c" <> pol <> "\xb9" <> be 2 3200 <> entries

-- | Oversized (>15,148B) output item for tier-3 chunked carriage on field 2.
chunkedOutputItem :: ByteString -> ByteString
chunkedOutputItem payHash =
  "\xa3\x00\x58\x1d\x78" <> payHash <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0\x02\x59" <> be 2 15_500 <> bs 15_500 0xcd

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

-- | Tier-3 certificate datum & reference inputs (using @refAt 0x45@ to avoid 'ownRef').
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

sourceBoundD :: Data -> Data -> ByteString -> Data
sourceBoundD subj hdr compact = Constr 0 [subj, hdr, B compact]

eventSelectedD :: Data -> Data -> ByteString -> Integer -> Data
eventSelectedD subj hdr compact stepIdx = Constr 0 [subj, hdr, B compact, I stepIdx]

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

spendCandD :: ByteString -> ByteString -> Data
spendCandD sh subj = Constr 0 [B sh, B subj]

spendStateD :: Data -> Data -> Integer -> Data -> Integer -> Bool -> Data
spendStateD idx cur rawIdx target rank complete =
  Constr 0 [idx, cur, I rawIdx, target, I rank, boolD complete]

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

stepTx :: ByteString -> [TxInInfo] -> Data -> ByteString -> Data -> Tx
stepTx tName refs inState outHash outState =
  emptyTx
    { inputs = [threadIn tName (stepDatum (some inState))]
    , referenceInputs = refs
    , outputs = [nextOut outHash tName (stepDatum (some outState))]
    , signatories = [prover]
    }

idxSample :: Data
idxSample = sourceIndexD (bytes 32 0x77) 3

-- =============================================================================
-- Top-level suite
-- =============================================================================

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "DirectScriptDerivation.Main (P059 + P060)"
    [ diff "fraud_proofs/direct_script_derivation/bind_event.main" bindEventCases (purposeCases (bindEventParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/bind_pre_state.main" bindPreStateCases (purposeCases (bindPreStateParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/purpose_select.main" purposeSelectCases (purposeCases (purposeSelectParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/spend_select.main" spendSelectCases (purposeCases (spendSelectParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/spend_scan.main" spendScanCases (purposeCases (spendScanParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/mint_grammar.main" mintGrammarCases (purposeCases (mintGrammarParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/mint_scan.main" mintScanCases (purposeCases (mintScanParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/receive_start.main" receiveStartCases (purposeCases (receiveStartParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/receive_grammar.main" receiveGrammarCases (purposeCases (receiveGrammarParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/receive_outputs.main" receiveOutputsCases (purposeCases (receiveOutputsParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/receive_finish.main" receiveFinishCases (purposeCases (receiveFinishParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/receive_declaration.main" receiveDeclarationCases (purposeCases (receiveDeclarationParams threadCs))
    ]
  where
    diff :: Text -> [Case] -> [Case] -> TestTree
    diff title spendCases elseCases =
      testGroup
        (show title)
        [ differentialPort ledger (title <> ".spend") spendCases
        , differentialPort ledger (title <> ".else") elseCases
        ]

-- =============================================================================
-- 1. bind_event.main
-- =============================================================================

bindEventParams :: CurrencySymbol -> [Data]
bindEventParams thread = [B nextHash, B (symbolBytes thread)]

bindEventCases :: [Case]
bindEventCases =
  [ spend params "valid: AcceptedSource direct phas counted membership" Accept txAccDir (red 0 0 memAccDir)
  , spend params "valid: AcceptedSource chunked counted membership" Accept txAccChk (red 0 0 memAccChk)
  , spend params "valid: ForcedSource direct phas counted membership" Accept txFrcDir (red 0 0 memFrcDir)
  , spend params "wrong event_to_step phas_root refused" Reject txAccDir (red 0 0 (Constr 0 [B rootA, evKeyAcc, evVal0, Constr 0 [List []]]))
  , spend params "wrong event key (other txId) refused" Reject txAccDir (red 0 0 (Constr 0 [B evPhasAcc, Constr 2 [B txIdHigh], evVal0, Constr 0 [List []]]))
  , spend params "wrong output step_index refused" Reject txBadStep (red 0 0 memAccDir)
  , spend params "wrong next_step_script_hash refused" Reject txBadHash (red 0 0 memAccDir)
  , spend params "missing phas withdrawal redeemer refused" Reject txNoWithd (red 0 0 memAccDir)
  , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only input_index, output_index and event_opening are read; trailing field is unread") txAccDir (Constr 1 [Constr 0 [I 0, I 0, memAccDir, I 9]])
  , spend params "ShapeOnly: Args wrong constructor tag" (ShapeOnly "one-constructor Args record has no arm to select; all three fields are checked as before") txAccDir (Constr 1 [Constr 1 [I 0, I 0, memAccDir]])
  ]
    <> continueCases "bind_event" params threadCs tNameAcc txAccDir (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in red i o memAccDir)
    <> cancelCases bindEventParams tNameAcc (some stAccIn)
  where
    params = bindEventParams threadCs
    red i o m = Constr 1 [Constr 0 [I i, I o, m]]

    tf = mkTxFixture baseBody
    subjAcc = acceptedSubject tf.tfTxId
    evKeyAcc = Constr 2 [B tf.tfTxId]
    evVal0 = Constr 0 [I 0, Constr 2 []]
    evPhasAcc = singleLeafRoot (serialise evKeyAcc) (serialise evVal0)
    hdrAcc = mkTraceHeader rootA 1 emptyRoot 0 emptyRoot evPhasAcc 1
    tNameAcc = threadNameFor mainCat4 hdrAcc

    stAccIn = sourceBoundD subjAcc hdrAcc tf.tfCompactNormal
    stAccOut = eventSelectedD subjAcc hdrAcc tf.tfCompactNormal 0
    memAccDir = Constr 0 [B evPhasAcc, evKeyAcc, evVal0, Constr 0 [List []]]
    memAccChk = Constr 0 [B evPhasAcc, evKeyAcc, evVal0, Constr 1 [Constr 0 [List [I 0]]]]

    txAccDir =
      (stepTx tNameAcc [] stAccIn nextHash stAccOut)
        { withdrawals = [(phasCred, 0)]
        , redeemers = [(phasPurposeL, List [B evPhasAcc, B (serialise evKeyAcc), B (serialise evVal0), List []])]
        }
    chunkClaimAcc = Constr 0 [Constr 0 [], B evPhasAcc, B (serialise evKeyAcc), B (blake (serialise evVal0)), List [I 0]]
    txAccChk =
      (stepTx tNameAcc [] stAccIn nextHash stAccOut)
        { withdrawals = [(chunkCred, 0)]
        , redeemers = [(chunkPurposeL, chunkClaimAcc)]
        }

    forcedKeyD = Constr 0 [B (bytes 32 0x74), I 9]
    forcedKeyB = serialise forcedKeyD
    subjFrc = forcedSubject tf.tfTxId forcedKeyB Nothing
    evKeyFrc = Constr 1 [forcedKeyD]
    evVal2 = Constr 0 [I 2, Constr 1 []]
    evPhasFrc = singleLeafRoot (serialise evKeyFrc) (serialise evVal2)
    hdrFrc = mkTraceHeader emptyRoot 0 rootA 1 emptyRoot evPhasFrc 3
    tNameFrc = threadNameFor mainCat4 hdrFrc
    stFrcIn = sourceBoundD subjFrc hdrFrc tf.tfCompactForced
    stFrcOut = eventSelectedD subjFrc hdrFrc tf.tfCompactForced 2
    memFrcDir = Constr 0 [B evPhasFrc, evKeyFrc, evVal2, Constr 0 [List []]]
    txFrcDir =
      (stepTx tNameFrc [] stFrcIn nextHash stFrcOut)
        { withdrawals = [(phasCred, 0)]
        , redeemers = [(phasPurposeL, List [B evPhasFrc, B (serialise evKeyFrc), B (serialise evVal2), List []])]
        }

    txBadStep = txAccDir {outputs = [nextOut nextHash tNameAcc (stepDatum (some (eventSelectedD subjAcc hdrAcc tf.tfCompactNormal 1)))]}
    txBadHash = txAccDir {outputs = [nextOut otherHash tNameAcc (stepDatum (some stAccOut))]}
    txNoWithd = stepTx tNameAcc [] stAccIn nextHash stAccOut

-- =============================================================================
-- 2. bind_pre_state.main
-- =============================================================================

bindPreStateParams :: CurrencySymbol -> [Data]
bindPreStateParams thread = [B nextHash, B (symbolBytes thread)]

bindPreStateCases :: [Case]
bindPreStateCases =
  [ spend params "valid: normal tx expected network_id 0 -> mismatch False" Accept txNet0 (red 0 0 mem0)
  , spend params "valid: normal tx foreign network_id 1 -> mismatch True" Accept txNet1 (red 0 0 mem1)
  , spend params "valid: normal tx untagged network_id 255 -> mismatch False" Accept txNet255 (red 0 0 mem255)
  , spend params "valid: forced tx (source_kind=1) -> mismatch False" Accept txForced (red 0 0 memForced)
  , spend params "valid: chunked transition-step membership" Accept txChunk (red 0 0 memChunk)
  , spend params "tampered network_order_context refused" Reject txBadNet (red 0 0 mem1)
  , spend params "header prev_utxos_root instead of pre.pre_root refused" Reject txPrevRoot (red 0 0 mem0)
  , spend params "malformed compact_cbor refused" Reject txBadCompact (red 0 0 mem0)
  , spend params "wrong next_step_script_hash refused" Reject txBadHash (red 0 0 mem0)
  , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only input_index, output_index and transition_opening are read; trailing field is unread") txNet0 (Constr 1 [Constr 0 [I 0, I 0, mem0, I 9]])
  , spend params "ShapeOnly: Args wrong constructor tag" (ShapeOnly "one-constructor Args record has no arm to select; all three fields are checked as before") txNet0 (Constr 1 [Constr 1 [I 0, I 0, mem0]])
  ]
    <> continueCases "bind_pre_state" params threadCs tName0 txNet0 (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in red i o mem0)
    <> cancelCases bindPreStateParams tName0 (some stIn0)
  where
    params = bindPreStateParams threadCs
    red i o m = Constr 1 [Constr 0 [I i, I o, m]]

    tf0 = mkTxFixture baseBody {bNetworkId = 0}
    tf1 = mkTxFixture baseBody {bNetworkId = 1}
    tf255 = mkTxFixture baseBody {bNetworkId = 255}

    mkCase tf isForced mismatch =
      let forcedKeyD = Constr 0 [B (bytes 32 0x74), I 9]
          subj = if isForced then forcedSubject tf.tfTxId (serialise forcedKeyD) Nothing else acceptedSubject tf.tfTxId
          evKey = if isForced then Constr 1 [forcedKeyD] else Constr 2 [B tf.tfTxId]
          evKind = if isForced then Constr 1 [] else Constr 2 []
          compact = if isForced then tf.tfCompactForced else tf.tfCompactNormal
          stepVal = Constr 0 [I 1, I 0, evKey, evKind, B preRootA, B postRootA, I 0, I 0]
          tracePhas = singleLeafRoot (serialise (I 0)) (serialise stepVal)
          hdr = mkTraceHeader rootA 1 emptyRoot 0 tracePhas emptyRoot 1
          tName = threadNameFor mainCat4 hdr
          inSt = eventSelectedD subj hdr compact 0
          outSt = boundV1D subj compact mismatch preRootA
          mem = Constr 0 [B tracePhas, I 0, stepVal, Constr 0 [List []]]
          tx =
            (stepTx tName [] inSt nextHash outSt)
              { withdrawals = [(phasCred, 0)]
              , redeemers = [(phasPurposeL, List [B tracePhas, B (serialise (I 0)), B (serialise stepVal), List []])]
              }
       in (tName, inSt, outSt, mem, tx, tracePhas, stepVal, subj, hdr)

    (tName0, stIn0, stOut0, mem0, txNet0, tracePhas0, stepVal0, subj0, hdr0) = mkCase tf0 False False
    (_, _, _, mem1, txNet1, _, _, _, _) = mkCase tf1 False True
    (_, _, _, mem255, txNet255, _, _, _, _) = mkCase tf255 False False
    (_, _, _, memForced, txForced, _, _, _, _) = mkCase tf0 True False
    (_, _, _, _, txBadNet, _, _, _, _) = mkCase tf1 False False

    memChunk = Constr 0 [B tracePhas0, I 0, stepVal0, Constr 1 [Constr 0 [List [I 0]]]]
    chunkClaim = Constr 0 [Constr 0 [], B tracePhas0, B (serialise (I 0)), B (blake (serialise stepVal0)), List [I 0]]
    txChunk =
      (stepTx tName0 [] stIn0 nextHash stOut0)
        { withdrawals = [(chunkCred, 0)]
        , redeemers = [(chunkPurposeL, chunkClaim)]
        }

    txPrevRoot = txNet0 {outputs = [nextOut nextHash tName0 (stepDatum (some (boundV1D subj0 tf0.tfCompactNormal False (bytes 32 0x90))))]}
    txBadCompact =
      txNet0
        { inputs = [threadIn tName0 (stepDatum (some (eventSelectedD subj0 hdr0 "\x00" 0)))]
        , outputs = [nextOut nextHash tName0 (stepDatum (some (boundV1D subj0 "\x00" False preRootA)))]
        }
    txBadHash = txNet0 {outputs = [nextOut otherHash tName0 (stepDatum (some stOut0))]}

-- =============================================================================
-- 3. purpose_select.main
-- =============================================================================

purposeSelectParams :: CurrencySymbol -> [Data]
purposeSelectParams thread =
  [B lookupHash, B spendSelHash, B mintGramHash, B recStartHash, B (symbolBytes thread), B fpPolicy]

purposeSelectCases :: [Case]
purposeSelectCases =
  [ spend params "valid Spend: forwards BoundIndexV1 unchanged -> spend_select" Accept spendTx (spendRed 0 0)
  , spend params "valid Observe: index 0 (inline) -> SelectionV1 at source_lookup" Accept obs0Tx (obsRed 0 0 0 opObsInl)
  , spend params "valid Observe: index 1 (tier-2 RawUtxo) -> SelectionV1 at source_lookup" Accept obs1RawTx (obsRed 0 0 1 opObsRaw)
  , spend params "valid Mint: opens field 5 (ordinal 1) -> MintStateV1 at mint_grammar" Accept mintTx (mintRed 0 0 1 opMintInl)
  , spend params "valid Mint: tier-3 chunked (>15,148 B) mint field" Accept mintChunkTx (mintRed 0 0 0 opMintChunk)
  , spend params "valid Receive: forwards BoundIndexV1 unchanged -> receive_start" Accept receiveTx (recRed 0 0)
  , spend params "Spend: wrong target hash (receive_start) refused" Reject spendBadHashTx (spendRed 0 0)
  , spend params "Spend: tampered forwarded state refused" Reject spendBadStateTx (spendRed 0 0)
  , spend params "Observe: negative purpose_index refused" Reject obsNegTx (obsRed 0 0 (-1) opObsInl)
  , spend params "Observe: out-of-range purpose_index (== count) refused" Reject obsOobTx (obsRed 0 0 2 opObsInl)
  , spend params "Observe: wrong target hash refused" Reject obsBadHashTx (obsRed 0 0 0 opObsInl)
  , spend params "Mint: negative purpose_index refused" Reject mintNegTx (mintRed 0 0 (-1) opMintInl)
  , spend params "Mint: wrong target hash refused" Reject mintBadHashTx (mintRed 0 0 1 opMintInl)
  , spend params "Receive: wrong target hash refused" Reject recBadHashTx (recRed 0 0)
  , spend params "unknown SelectionActionV1 tag 4 refused" Reject spendTx (Constr 1 [Constr 4 [I 0, I 0]])
  , spend params "ShapeOnly: Spend arm extra trailing field" (ShapeOnly "only input_index and output_index are read on Spend; trailing field is unread") spendTx (Constr 1 [Constr 0 [I 0, I 0, I 9]])
  , spend params "ShapeOnly: Observe arm extra trailing field" (ShapeOnly "only input_index, output_index, purpose_index and opening are read on Observe; trailing field is unread") obs0Tx (Constr 1 [Constr 1 [I 0, I 0, I 0, opObsInl, I 9]])
  ]
    <> continueCases "purpose_select" params threadCs tName obs0Tx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress lookupHash) tx) in obsRed i o 0 opObsInl)
    <> cancelCases purposeSelectParams tName (some bIdx)
  where
    params = purposeSelectParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x03
    spendRed i o = Constr 1 [Constr 0 [I i, I o]]
    obsRed i o idx op = Constr 1 [Constr 1 [I i, I o, I idx, op]]
    mintRed i o idx op = Constr 1 [Constr 2 [I i, I o, I idx, op]]
    recRed i o = Constr 1 [Constr 3 [I i, I o]]

    obsItems = [hashA, hashB]
    mintItems = [mintPolicyItem hashA, mintPolicyItem hashB]
    mintChunkItems = [chunkedMintPolicyItem hashA]

    tf = mkTxFixture baseBody {bObservers = obsItems, bMint = mintItems}
    tfChunk = mkTxFixture baseBody {bMint = mintChunkItems}

    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False preRootA
    bIdx = boundIndexD b idxSample
    bIdxChunk = boundIndexD bChunk idxSample

    opObsInl = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 3))
    opObsRaw = bodyOpening tf.tfCompactNormal (rawC 0)
    obsRawRefs = [rawIn 0 (B (tf.tfFields !! 3))]
    opMintInl = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 5))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 5
    opMintChunk = bodyOpening tfChunk.tfCompactNormal chunkCarriage

    gcMint0 = grammarCpAt tf.tfTxId 5 mintItems 0
    gcChunk0 = grammarCpAt tfChunk.tfTxId 5 mintChunkItems 0

    selObs0 = selectionV1D b idxSample (coordD 2 0) (some (purposeV1D (coordD 2 0) hashA hashA))
    selObs1 = selectionV1D b idxSample (coordD 2 1) (some (purposeV1D (coordD 2 1) hashB hashB))
    mintOut = mintStateD idxSample (mintScanStateD (cursorD b 5 0 (grammarDigest gcMint0)) 1 "" none False)
    mintChunkOut = mintStateD idxSample (mintScanStateD (cursorD bChunk 5 0 (grammarDigest gcChunk0)) 0 "" none False)

    spendTx = stepTx tName [] bIdx spendSelHash bIdx
    obs0Tx = stepTx tName [] bIdx lookupHash selObs0
    obs1RawTx = stepTx tName obsRawRefs bIdx lookupHash selObs1
    mintTx = stepTx tName [] bIdx mintGramHash mintOut
    mintChunkTx = stepTx tName chunkRefs bIdxChunk mintGramHash mintChunkOut
    receiveTx = stepTx tName [] bIdx recStartHash bIdx

    spendBadHashTx = stepTx tName [] bIdx recStartHash bIdx
    spendBadStateTx = stepTx tName [] bIdx spendSelHash (boundIndexD b (sourceIndexD emptyRoot 0))
    obsNegTx = stepTx tName [] bIdx lookupHash (selectionV1D b idxSample (coordD 2 (-1)) (some (purposeV1D (coordD 2 (-1)) hashA hashA)))
    obsOobTx = stepTx tName [] bIdx lookupHash selObs0
    obsBadHashTx = stepTx tName [] bIdx otherHash selObs0
    mintNegTx = stepTx tName [] bIdx mintGramHash (mintStateD idxSample (mintScanStateD (cursorD b 5 0 (grammarDigest gcMint0)) (-1) "" none False))
    mintBadHashTx = stepTx tName [] bIdx otherHash mintOut
    recBadHashTx = stepTx tName [] bIdx spendSelHash bIdx

-- =============================================================================
-- 4. spend_select.main
-- =============================================================================

spendSelectParams :: CurrencySymbol -> [Data]
spendSelectParams thread = [B spendScanHash, B (symbolBytes thread), B fpPolicy]

spendSelectCases :: [Case]
spendSelectCases =
  [ spend params "valid: raw input 0 enterprise script (direct phas)" Accept tx0Dir (red 0 0 0 opInl desc0 memDir)
  , spend params "valid: raw input 1 base script (chunked membership + tier-2 RawUtxo)" Accept tx1Chk (red 0 0 1 opRaw desc1 memChk)
  , spend params "key-locked spent input (0x60) refused" Reject txKey (red 0 0 2 opInl descKey memDir)
  , spend params "negative raw_item_index refused" Reject tx0Dir (red 0 0 (-1) opInl desc0 memDir)
  , spend params "out-of-range raw_item_index (== count) refused" Reject tx0Dir (red 0 0 3 opInl desc0 memDir)
  , spend params "descriptor output_index /= input output_index refused" Reject txBadOutIdx (red 0 0 0 opInl descBadIdx memDir)
  , spend params "wrong membership proof (missing phas withdrawal) refused" Reject txNoWithd (red 0 0 0 opInl desc0 memDir)
  , spend params "wrong spend_scan_script_hash refused" Reject txBadHash (red 0 0 0 opInl desc0 memDir)
  , spend params "tampered initial rank (/= 0) in SpendStateV1 refused" Reject txBadRank (red 0 0 0 opInl desc0 memDir)
  , spend params "ShapeOnly: SpendSelectionArgsV1 extra trailing field" (ShapeOnly "only the six SpendSelectionArgsV1 fields are read; trailing field is unread") tx0Dir (Constr 1 [Constr 0 [I 0, I 0, I 0, opInl, B desc0, memDir, I 9]])
  , spend params "ShapeOnly: SpendSelectionArgsV1 wrong constructor tag" (ShapeOnly "one-constructor SpendSelectionArgsV1 record has no arm to select; all six fields are checked as before") tx0Dir (Constr 1 [Constr 1 [I 0, I 0, I 0, opInl, B desc0, memDir]])
  ]
    <> continueCases "spend_select" params threadCs tName tx0Dir (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress spendScanHash) tx) in red i o 0 opInl desc0 memDir)
    <> cancelCases spendSelectParams tName (some bIdx0)
  where
    params = spendSelectParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x04
    red i o rawIdx op desc mem = Constr 1 [Constr 0 [I i, I o, I rawIdx, op, B desc, mem]]

    inp0 = inputItem txIdLow 7
    inp1 = inputItem txIdMid 2
    inp2 = inputItem txIdHigh 9
    inps = [inp0, inp1, inp2]
    tf = mkTxFixture baseBody {bInputs = inps}

    desc0 = outputDescriptorForAddr 7 ("\x78" <> hashA)
    desc1 = outputDescriptorForAddr 2 ("\x10" <> hashB <> hashStake)
    descKey = outputDescriptorForAddr 9 ("\x60" <> hashKey)
    descBadIdx = outputDescriptorForAddr 99 ("\x78" <> hashA)

    root0 = singleLeafRoot inp0 desc0
    root1 = singleLeafRoot inp1 desc1
    rootKey = singleLeafRoot inp2 descKey
    rootBadIdx = singleLeafRoot inp0 descBadIdx

    mkB r = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False r
    b0 = mkB root0
    b1 = mkB root1
    bKey = mkB rootKey
    bBadIdx = mkB rootBadIdx

    bIdx0 = boundIndexD b0 idxSample
    bIdx1 = boundIndexD b1 idxSample
    bIdxKey = boundIndexD bKey idxSample
    bIdxBadIdx = boundIndexD bBadIdx idxSample

    opInl = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
    opRaw = bodyOpening tf.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tf.tfFields !! 0))]

    cp0 = walkCpAt tf.tfTxId 0 inps 0
    memDir = Constr 0 [List []]
    memChk = Constr 1 [Constr 0 [List [I 0]]]

    stOut0 = spendStateD idxSample (cursorD b0 0 1 (walkDigest cp0)) 0 (spendCandD hashA inp0) 0 False
    stOut1 = spendStateD idxSample (cursorD b1 0 1 (walkDigest cp0)) 1 (spendCandD hashB inp1) 0 False
    stOutKey = spendStateD idxSample (cursorD bKey 0 1 (walkDigest cp0)) 2 (spendCandD hashKey inp2) 0 False
    stOutBadIdx = spendStateD idxSample (cursorD bBadIdx 0 1 (walkDigest cp0)) 0 (spendCandD hashA inp0) 0 False

    tx0Dir =
      (stepTx tName [] bIdx0 spendScanHash stOut0)
        { withdrawals = [(phasCred, 0)]
        , redeemers = [(phasPurposeL, List [B root0, B inp0, B desc0, List []])]
        }
    chunkClaim1 = Constr 0 [Constr 0 [], B root1, B inp1, B (blake desc1), List [I 0]]
    tx1Chk =
      (stepTx tName rawRefs bIdx1 spendScanHash stOut1)
        { withdrawals = [(chunkCred, 0)]
        , redeemers = [(chunkPurposeL, chunkClaim1)]
        }
    txKey =
      (stepTx tName [] bIdxKey spendScanHash stOutKey)
        { withdrawals = [(phasCred, 0)]
        , redeemers = [(phasPurposeL, List [B rootKey, B inp2, B descKey, List []])]
        }
    txBadOutIdx =
      (stepTx tName [] bIdxBadIdx spendScanHash stOutBadIdx)
        { withdrawals = [(phasCred, 0)]
        , redeemers = [(phasPurposeL, List [B rootBadIdx, B inp0, B descBadIdx, List []])]
        }
    txNoWithd = stepTx tName [] bIdx0 spendScanHash stOut0
    txBadHash = tx0Dir {outputs = [nextOut otherHash tName (stepDatum (some stOut0))]}
    txBadRank = tx0Dir {outputs = [nextOut spendScanHash tName (stepDatum (some (spendStateD idxSample (cursorD b0 0 1 (walkDigest cp0)) 0 (spendCandD hashA inp0) 1 False)))]}

-- =============================================================================
-- 5. spend_scan.main
-- =============================================================================

spendScanParams :: CurrencySymbol -> [Data]
spendScanParams thread = [B lookupHash, B (symbolBytes thread), B fpPolicy]

spendScanCases :: [Case]
spendScanCases =
  [ spend params "valid Scan: batch 1 of 3 (raw [9,1,5], target 5 -> rank 0, incomplete)" Accept scanPart1Tx (scanRed 0 0 opInl cp0 1)
  , spend params "valid Scan: batch 2 of 3 completes (rank 1, complete)" Accept scanPart2Tx (scanRed 0 0 opInl cp1 2)
  , spend params "valid Scan: single batch at scan_batch=16 (tier-2 RawUtxo)" Accept scanAllRawTx (scanRed 0 0 opRaw cp0 16)
  , spend params "valid Finish: emits SelectionV1 with spends-only sorted rank 1 -> source_lookup" Accept finValidTx (finRed 0 0)
  , spend params "Scan: already complete refused" Reject scanCompleteTx (scanRed 0 0 opInl cp3 1)
  , spend params "Scan: budget = 0 refused" Reject scanBudget0EchoTx (scanRed 0 0 opInl cp0 0)
  , spend params "Scan: negative budget refused" Reject scanBudget0EchoTx (scanRed 0 0 opInl cp0 (-1))
  , spend params "Scan: budget = 17 (> scan_batch) refused" Reject scanAllTx (scanRed 0 0 opInl cp0 17)
  , spend params "Scan: wrong target hash (source_lookup instead of ownScript) refused" Reject scanBadHashTx (scanRed 0 0 opInl cp0 1)
  , spend params "Finish: incomplete spend rank refused" Reject finIncompTx (finRed 0 0)
  , spend params "Finish: negative rank refused" Reject finNegRankTx (finRed 0 0)
  , spend params "Finish: wrong target hash refused" Reject finBadHashTx (finRed 0 0)
  , spend params "unknown MintActionV1 tag 2 refused" Reject finValidTx (Constr 1 [Constr 2 [I 0, I 0]])
  , spend params "ShapeOnly: Finish arm extra trailing field" (ShapeOnly "only input_index and output_index are read on Finish; trailing field is unread") finValidTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  , spend params "ShapeOnly: ProgressArgsV1 extra trailing field inside Scan" (ShapeOnly "only the five ProgressArgsV1 fields are read; trailing field is unread") scanPart1Tx (Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opInl, B cp0, I 1, I 9]]])
  ]
    <> continueCases "spend_scan" params threadCs tName finValidTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress lookupHash) tx) in finRed i o)
    <> cancelCases spendScanParams tName (some st0)
  where
    params = spendScanParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x05
    scanRed i o op cp bgt = Constr 1 [Constr 0 [Constr 0 [I i, I o, op, B cp, I bgt]]]
    finRed i o = Constr 1 [Constr 1 [I i, I o]]

    -- Matching purpose-workers.test.ak:125: raw [9, 1, 5], target raw idx 2 (5) has sorted rank 1
    -- even with reference inputs [0, 3] straddling it!
    inp9 = inputItem rootA 9
    inp1 = inputItem rootA 1
    inp5 = inputItem rootA 5
    inps = [inp9, inp1, inp5]
    tf = mkTxFixture baseBody {bInputs = inps, bRefInputs = [inputItem rootA 0, inputItem rootA 3]}
    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA

    opInl = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
    opRaw = bodyOpening tf.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tf.tfFields !! 0))]

    cp0 = walkCpAt tf.tfTxId 0 inps 0
    cp1 = walkCpAt tf.tfTxId 0 inps 1
    cp3 = walkCpAt tf.tfTxId 0 inps 3

    targ = spendCandD hashA inp5
    st0 = spendStateD idxSample (cursorD b 0 1 (walkDigest cp0)) 2 targ 0 False
    st1 = spendStateD idxSample (cursorD b 0 1 (walkDigest cp1)) 2 targ 0 False
    st3 = spendStateD idxSample (cursorD b 0 1 (walkDigest cp3)) 2 targ 1 True

    selOut = selectionV1D b idxSample (coordD 0 1) (some (purposeV1D (coordD 0 1) hashA inp5))

    scanPart1Tx = stepTx tName [] st0 ownScript st1
    scanPart2Tx = stepTx tName [] st1 ownScript st3
    scanAllTx = stepTx tName [] st0 ownScript st3
    scanAllRawTx = stepTx tName rawRefs st0 ownScript st3
    scanCompleteTx = stepTx tName [] st3 ownScript st3
    scanBudget0EchoTx = stepTx tName [] st0 ownScript st0
    scanBadHashTx = stepTx tName [] st0 lookupHash st1

    finValidTx = stepTx tName [] st3 lookupHash selOut
    finIncompTx = stepTx tName [] st1 lookupHash (selectionV1D b idxSample (coordD 0 0) (some (purposeV1D (coordD 0 0) hashA inp5)))
    finNegRankTx = stepTx tName [] (spendStateD idxSample (cursorD b 0 1 (walkDigest cp3)) 2 targ (-1) True) lookupHash (selectionV1D b idxSample (coordD 0 (-1)) (some (purposeV1D (coordD 0 (-1)) hashA inp5)))
    finBadHashTx = stepTx tName [] st3 ownScript selOut

-- =============================================================================
-- 6. mint_grammar.main
-- =============================================================================

mintGrammarParams :: CurrencySymbol -> [Data]
mintGrammarParams thread = [B mintScanHash, B (symbolBytes thread), B fpPolicy]

mintGrammarCases :: [Case]
mintGrammarCases =
  [ spend params "valid: partial batch (1 of 2) loops to ownScript" Accept partTx (red 0 0 opM2 gc0 1)
  , spend params "valid: completes non-empty field 5 -> mint_scan" Accept doneNonEmptyTx (red 0 0 opM2 gc1 1)
  , spend params "valid: completes empty field 5 -> mint_scan (complete=True)" Accept doneEmptyTx (red 0 0 opM0 gcE0 1)
  , spend params "valid: tier-3 chunked (>15,148 B) mint field completion" Accept chunkTx (red 0 0 opChunk gcC0 1)
  , spend params "already complete scan refused" Reject badCompTx (red 0 0 opM2 gc0 1)
  , spend params "non-None selected refused" Reject badSelTx (red 0 0 opM2 gc0 1)
  , spend params "non-empty previous_policy refused" Reject badPrevTx (red 0 0 opM2 gc0 1)
  , spend params "budget = 0 refused" Reject budget0EchoTx (red 0 0 opM2 gc0 0)
  , spend params "budget = 17 (> scan_batch) refused" Reject doneNonEmptyTx (red 0 0 opM2 gc1 17)
  , spend params "wrong target hash (mint_scan while Certifying) refused" Reject badPartHashTx (red 0 0 opM2 gc0 1)
  , spend params "wrong target hash (ownScript when Walking) refused" Reject badDoneHashTx (red 0 0 opM2 gc1 1)
  , spend params "ShapeOnly: ProgressArgsV1 extra trailing field" (ShapeOnly "only the five ProgressArgsV1 fields are read; trailing field is unread") doneNonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, opM2, B gc1, I 1, I 9]])
  , spend params "ShapeOnly: ProgressArgsV1 wrong constructor tag" (ShapeOnly "one-constructor ProgressArgsV1 record has no arm to select; all five fields are checked as before") doneNonEmptyTx (Constr 1 [Constr 1 [I 0, I 0, opM2, B gc1, I 1]])
  ]
    <> continueCases "mint_grammar" params threadCs tName doneNonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress mintScanHash) tx) in red i o opM2 gc1 1)
    <> cancelCases mintGrammarParams tName (some stCert0)
  where
    params = mintGrammarParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x06
    red i o op cp bgt = Constr 1 [Constr 0 [I i, I o, op, B cp, I bgt]]

    m2Items = [mintPolicyItem hashA, mintPolicyItem hashB]
    mChunkItems = [chunkedMintPolicyItem hashA]
    tf2 = mkTxFixture baseBody {bMint = m2Items}
    tf0 = mkTxFixture baseBody {bMint = []}
    tfChunk = mkTxFixture baseBody {bMint = mChunkItems}

    b2 = boundV1D (acceptedSubject tf2.tfTxId) tf2.tfCompactNormal False preRootA
    b0 = boundV1D (acceptedSubject tf0.tfTxId) tf0.tfCompactNormal False preRootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False preRootA

    opM2 = bodyOpening tf2.tfCompactNormal (inlineC (tf2.tfFields !! 5))
    opM0 = bodyOpening tf0.tfCompactNormal (inlineC (tf0.tfFields !! 5))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 5
    opChunk = bodyOpening tfChunk.tfCompactNormal chunkCarriage

    gc0 = grammarCpAt tf2.tfTxId 5 m2Items 0
    gc1 = grammarCpAt tf2.tfTxId 5 m2Items 1
    wc0 = walkCpAt tf2.tfTxId 5 m2Items 0
    gcE0 = grammarCpAt tf0.tfTxId 5 [] 0
    wcE0 = walkCpAt tf0.tfTxId 5 [] 0
    gcC0 = grammarCpAt tfChunk.tfTxId 5 mChunkItems 0
    wcC0 = walkCpAt tfChunk.tfTxId 5 mChunkItems 0

    stCert0 = mintStateD idxSample (mintScanStateD (cursorD b2 5 0 (grammarDigest gc0)) 1 "" none False)
    stCert1 = mintStateD idxSample (mintScanStateD (cursorD b2 5 0 (grammarDigest gc1)) 1 "" none False)
    stWalk0 = mintStateD idxSample (mintScanStateD (cursorD b2 5 1 (walkDigest wc0)) 1 "" none False)
    stCertE0 = mintStateD idxSample (mintScanStateD (cursorD b0 5 0 (grammarDigest gcE0)) 0 "" none False)
    stWalkE0 = mintStateD idxSample (mintScanStateD (cursorD b0 5 1 (walkDigest wcE0)) 0 "" none True)
    stCertC0 = mintStateD idxSample (mintScanStateD (cursorD bChunk 5 0 (grammarDigest gcC0)) 0 "" none False)
    stWalkC0 = mintStateD idxSample (mintScanStateD (cursorD bChunk 5 1 (walkDigest wcC0)) 0 "" none False)

    partTx = stepTx tName [] stCert0 ownScript stCert1
    doneNonEmptyTx = stepTx tName [] stCert1 mintScanHash stWalk0
    doneEmptyTx = stepTx tName [] stCertE0 mintScanHash stWalkE0
    chunkTx = stepTx tName chunkRefs stCertC0 mintScanHash stWalkC0

    badCompTx = stepTx tName [] (mintStateD idxSample (mintScanStateD (cursorD b2 5 0 (grammarDigest gc0)) 1 "" none True)) ownScript stCert1
    badSelTx = stepTx tName [] (mintStateD idxSample (mintScanStateD (cursorD b2 5 0 (grammarDigest gc0)) 1 "" (some (purposeV1D (coordD 1 1) hashB hashB)) False)) ownScript (mintStateD idxSample (mintScanStateD (cursorD b2 5 0 (grammarDigest gc1)) 1 "" (some (purposeV1D (coordD 1 1) hashB hashB)) False))
    badPrevTx = stepTx tName [] (mintStateD idxSample (mintScanStateD (cursorD b2 5 0 (grammarDigest gc0)) 1 hashA none False)) ownScript (mintStateD idxSample (mintScanStateD (cursorD b2 5 0 (grammarDigest gc1)) 1 hashA none False))
    budget0EchoTx = stepTx tName [] stCert0 ownScript stCert0
    badPartHashTx = stepTx tName [] stCert0 mintScanHash stCert1
    badDoneHashTx = stepTx tName [] stCert1 ownScript stWalk0

-- =============================================================================
-- 7. mint_scan.main
-- =============================================================================

mintScanParams :: CurrencySymbol -> [Data]
mintScanParams thread = [B lookupHash, B (symbolBytes thread), B fpPolicy]

mintScanCases :: [Case]
mintScanCases =
  [ spend params "valid Scan: partial batch 1 of 2 (ordinal 1 -> prev=hashA, sel=None)" Accept scan1Tx (scanRed 0 0 opInl cp0 1)
  , spend params "valid Scan: completing batch 2 of 2 (ordinal 1 -> sel=Some(hashB))" Accept scan2Tx (scanRed 0 0 opInl cp1 1)
  , spend params "valid Scan: absent ordinal 2 completes with selected=None (tier-2 RawUtxo)" Accept scanAbsentTx (scanRed 0 0 opRaw cp0 2)
  , spend params "valid Scan: target ordinal 0 staged on partial scan" Accept scanStage0Tx (scanRed 0 0 opInl cp0 1)
  , spend params "valid Finish: present mint purpose -> SelectionV1 at source_lookup" Accept finPresentTx (finRed 0 0)
  , spend params "valid Finish: absent mint purpose (None) -> SelectionV1 at source_lookup" Accept finAbsentTx (finRed 0 0)
  , spend params "Scan: descending policy order [hashB, hashA] refused" Reject scanDescTx (scanRed 0 0 opDesc cpDesc0 2)
  , spend params "Scan: duplicate policy [hashA, hashA] refused" Reject scanDupTx (scanRed 0 0 opDup cpDup0 2)
  , spend params "Scan: already complete refused" Reject scanCompleteTx (scanRed 0 0 opInl cp2 1)
  , spend params "Scan: budget = 0 refused" Reject scanBudget0EchoTx (scanRed 0 0 opInl cp0 0)
  , spend params "Scan: budget = 17 (> scan_batch) refused" Reject scanAllTx (scanRed 0 0 opInl cp0 17)
  , spend params "Finish: incomplete partial scan (even with staged ordinal 0) refused" Reject finIncompTx (finRed 0 0)
  , spend params "Finish: negative target_ordinal refused" Reject finNegOrdTx (finRed 0 0)
  , spend params "Finish: relabeled selected coordinate refused" Reject finBadCoordTx (finRed 0 0)
  , spend params "Finish: wrong target hash refused" Reject finBadHashTx (finRed 0 0)
  , spend params "ShapeOnly: Finish arm extra trailing field" (ShapeOnly "only input_index and output_index are read on Finish; trailing field is unread") finPresentTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  , spend params "ShapeOnly: ProgressArgsV1 extra trailing field inside Scan" (ShapeOnly "only the five ProgressArgsV1 fields are read; trailing field is unread") scan1Tx (Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opInl, B cp0, I 1, I 9]]])
  ]
    <> continueCases "mint_scan" params threadCs tName finPresentTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress lookupHash) tx) in finRed i o)
    <> cancelCases mintScanParams tName (some st0)
  where
    params = mintScanParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x07
    scanRed i o op cp bgt = Constr 1 [Constr 0 [Constr 0 [I i, I o, op, B cp, I bgt]]]
    finRed i o = Constr 1 [Constr 1 [I i, I o]]

    items = [mintPolicyItem hashA, mintPolicyItem hashB]
    descItems = [mintPolicyItem hashB, mintPolicyItem hashA]
    dupItems = [mintPolicyItem hashA, mintPolicyItem hashA]

    tf = mkTxFixture baseBody {bMint = items}
    tfDesc = mkTxFixture baseBody {bMint = descItems}
    tfDup = mkTxFixture baseBody {bMint = dupItems}

    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA
    bDesc = boundV1D (acceptedSubject tfDesc.tfTxId) tfDesc.tfCompactNormal False preRootA
    bDup = boundV1D (acceptedSubject tfDup.tfTxId) tfDup.tfCompactNormal False preRootA

    opInl = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 5))
    opRaw = bodyOpening tf.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tf.tfFields !! 5))]
    opDesc = bodyOpening tfDesc.tfCompactNormal (inlineC (tfDesc.tfFields !! 5))
    opDup = bodyOpening tfDup.tfCompactNormal (inlineC (tfDup.tfFields !! 5))

    cp0 = walkCpAt tf.tfTxId 5 items 0
    cp1 = walkCpAt tf.tfTxId 5 items 1
    cp2 = walkCpAt tf.tfTxId 5 items 2
    cpDesc0 = walkCpAt tfDesc.tfTxId 5 descItems 0
    cpDesc2 = walkCpAt tfDesc.tfTxId 5 descItems 2
    cpDup0 = walkCpAt tfDup.tfTxId 5 dupItems 0
    cpDup2 = walkCpAt tfDup.tfTxId 5 dupItems 2

    purp0 = purposeV1D (coordD 1 0) hashA hashA
    purp1 = purposeV1D (coordD 1 1) hashB hashB

    st0 = mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp0)) 1 "" none False)
    st1 = mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp1)) 1 hashA none False)
    st2 = mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp2)) 1 hashB (some purp1) True)

    stAbs0 = mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp0)) 2 "" none False)
    stAbs2 = mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp2)) 2 hashB none True)

    stT0_0 = mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp0)) 0 "" none False)
    stT0_1 = mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp1)) 0 hashA (some purp0) False)

    scan1Tx = stepTx tName [] st0 ownScript st1
    scan2Tx = stepTx tName [] st1 ownScript st2
    scanAllTx = stepTx tName [] st0 ownScript st2
    scanAbsentTx = stepTx tName rawRefs stAbs0 ownScript stAbs2
    scanStage0Tx = stepTx tName [] stT0_0 ownScript stT0_1

    finPresentTx = stepTx tName [] st2 lookupHash (selectionV1D b idxSample (coordD 1 1) (some purp1))
    finAbsentTx = stepTx tName [] stAbs2 lookupHash (selectionV1D b idxSample (coordD 1 2) none)

    scanDescTx = stepTx tName [] (mintStateD idxSample (mintScanStateD (cursorD bDesc 5 1 (walkDigest cpDesc0)) 1 "" none False)) ownScript (mintStateD idxSample (mintScanStateD (cursorD bDesc 5 1 (walkDigest cpDesc2)) 1 hashA (some (purposeV1D (coordD 1 1) hashA hashA)) True))
    scanDupTx = stepTx tName [] (mintStateD idxSample (mintScanStateD (cursorD bDup 5 1 (walkDigest cpDup0)) 1 "" none False)) ownScript (mintStateD idxSample (mintScanStateD (cursorD bDup 5 1 (walkDigest cpDup2)) 1 hashA (some (purposeV1D (coordD 1 1) hashA hashA)) True))
    scanCompleteTx = stepTx tName [] st2 ownScript st2
    scanBudget0EchoTx = stepTx tName [] st0 ownScript st0
    finIncompTx = stepTx tName [] stT0_1 lookupHash (selectionV1D b idxSample (coordD 1 0) (some purp0))
    finNegOrdTx = stepTx tName [] (mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp2)) (-1) hashB none True)) lookupHash (selectionV1D b idxSample (coordD 1 (-1)) none)
    finBadCoordTx = stepTx tName [] (mintStateD idxSample (mintScanStateD (cursorD b 5 1 (walkDigest cp2)) 1 hashB (some purp0) True)) lookupHash (selectionV1D b idxSample (coordD 1 1) (some purp0))
    finBadHashTx = stepTx tName [] st2 ownScript (selectionV1D b idxSample (coordD 1 1) (some purp1))

-- =============================================================================
-- 8. receive_start.main
-- =============================================================================

receiveStartParams :: CurrencySymbol -> [Data]
receiveStartParams thread = [B recGramHash, B (symbolBytes thread), B fpPolicy]

receiveStartCases :: [Case]
receiveStartCases =
  [ spend params "valid: opens non-empty field 2 -> OutputStateV1 at receive_grammar" Accept startNonEmptyTx (red 0 0 opO2)
  , spend params "valid: opens empty field 2 -> OutputStateV1 at receive_grammar" Accept startEmptyTx (red 0 0 opO0)
  , spend params "valid: tier-3 chunked (>15,148 B) field 2" Accept startChunkTx (red 0 0 opChunk)
  , spend params "wrong receive_grammar_script_hash refused" Reject badHashTx (red 0 0 opO2)
  , spend params "tampered initial credential_root refused" Reject badRootTx (red 0 0 opO2)
  , spend params "tampered initial credential_count (/= 0) refused" Reject badCountTx (red 0 0 opO2)
  , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only input_index, output_index and outputs_opening are read; trailing field is unread") startNonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, opO2, I 9]])
  , spend params "ShapeOnly: Args wrong constructor tag" (ShapeOnly "one-constructor Args record has no arm to select; all three fields are checked as before") startNonEmptyTx (Constr 1 [Constr 1 [I 0, I 0, opO2]])
  ]
    <> continueCases "receive_start" params threadCs tName startNonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress recGramHash) tx) in red i o opO2)
    <> cancelCases receiveStartParams tName (some bIdx2)
  where
    params = receiveStartParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x08
    red i o op = Constr 1 [Constr 0 [I i, I o, op]]

    o2Items = [outputItem True True 0 hashA, outputItem False False 0 hashKey]
    oChunkItems = [chunkedOutputItem hashA]
    tf2 = mkTxFixture baseBody {bOutputs = o2Items}
    tf0 = mkTxFixture baseBody {bOutputs = []}
    tfChunk = mkTxFixture baseBody {bOutputs = oChunkItems}

    b2 = boundV1D (acceptedSubject tf2.tfTxId) tf2.tfCompactNormal False preRootA
    b0 = boundV1D (acceptedSubject tf0.tfTxId) tf0.tfCompactNormal False preRootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False preRootA
    bIdx2 = boundIndexD b2 idxSample
    bIdx0 = boundIndexD b0 idxSample
    bIdxChunk = boundIndexD bChunk idxSample

    opO2 = bodyOpening tf2.tfCompactNormal (inlineC (tf2.tfFields !! 2))
    opO0 = bodyOpening tf0.tfCompactNormal (inlineC (tf0.tfFields !! 2))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 2
    opChunk = bodyOpening tfChunk.tfCompactNormal chunkCarriage

    gc2 = grammarCpAt tf2.tfTxId 2 o2Items 0
    gc0 = grammarCpAt tf0.tfTxId 2 [] 0
    gcC = grammarCpAt tfChunk.tfTxId 2 oChunkItems 0

    out2 = outputStateD (cursorD b2 2 0 (grammarDigest gc2)) idxSample emptyRoot 0 False
    out0 = outputStateD (cursorD b0 2 0 (grammarDigest gc0)) idxSample emptyRoot 0 False
    outC = outputStateD (cursorD bChunk 2 0 (grammarDigest gcC)) idxSample emptyRoot 0 False

    startNonEmptyTx = stepTx tName [] bIdx2 recGramHash out2
    startEmptyTx = stepTx tName [] bIdx0 recGramHash out0
    startChunkTx = stepTx tName chunkRefs bIdxChunk recGramHash outC
    badHashTx = stepTx tName [] bIdx2 otherHash out2
    badRootTx = stepTx tName [] bIdx2 recGramHash (outputStateD (cursorD b2 2 0 (grammarDigest gc2)) idxSample rootA 0 False)
    badCountTx = stepTx tName [] bIdx2 recGramHash (outputStateD (cursorD b2 2 0 (grammarDigest gc2)) idxSample emptyRoot 1 False)

-- =============================================================================
-- 9. receive_grammar.main
-- =============================================================================

receiveGrammarParams :: CurrencySymbol -> [Data]
receiveGrammarParams thread = [B recOutHash, B (symbolBytes thread), B fpPolicy]

receiveGrammarCases :: [Case]
receiveGrammarCases =
  [ spend params "valid: partial batch (1 of 2) loops to ownScript" Accept partTx (red 0 0 opO2 gc0 1)
  , spend params "valid: completes non-empty field 2 (budget=20, uncapped) -> receive_outputs" Accept doneNonEmptyTx (red 0 0 opO2 gc1 20)
  , spend params "valid: completes empty field 2 -> receive_outputs (complete=True)" Accept doneEmptyTx (red 0 0 opO0 gcE0 1)
  , spend params "valid: tier-3 chunked (>15,148 B) field 2 completion" Accept chunkTx (red 0 0 opChunk gcC0 1)
  , spend params "already complete state refused" Reject badCompTx (red 0 0 opO2 gc0 1)
  , spend params "nonzero credential_count refused" Reject badCountTx (red 0 0 opO2 gc0 1)
  , spend params "non-empty credential_root refused" Reject badRootTx (red 0 0 opO2 gc0 1)
  , spend params "budget = 0 refused" Reject budget0EchoTx (red 0 0 opO2 gc0 0)
  , spend params "wrong target hash (receive_outputs while Certifying) refused" Reject badPartHashTx (red 0 0 opO2 gc0 1)
  , spend params "wrong target hash (ownScript when Walking) refused" Reject badDoneHashTx (red 0 0 opO2 gc1 1)
  , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only the five Args fields are read; trailing field is unread") doneNonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, opO2, B gc1, I 20, I 9]])
  , spend params "ShapeOnly: Args wrong constructor tag" (ShapeOnly "one-constructor Args record has no arm to select; all five fields are checked as before") doneNonEmptyTx (Constr 1 [Constr 1 [I 0, I 0, opO2, B gc1, I 20]])
  ]
    <> continueCases "receive_grammar" params threadCs tName doneNonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress recOutHash) tx) in red i o opO2 gc1 20)
    <> cancelCases receiveGrammarParams tName (some stCert0)
  where
    params = receiveGrammarParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x09
    red i o op cp bgt = Constr 1 [Constr 0 [I i, I o, op, B cp, I bgt]]

    o2Items = [outputItem True True 0 hashA, outputItem False False 0 hashKey]
    oChunkItems = [chunkedOutputItem hashA]
    tf2 = mkTxFixture baseBody {bOutputs = o2Items}
    tf0 = mkTxFixture baseBody {bOutputs = []}
    tfChunk = mkTxFixture baseBody {bOutputs = oChunkItems}

    b2 = boundV1D (acceptedSubject tf2.tfTxId) tf2.tfCompactNormal False preRootA
    b0 = boundV1D (acceptedSubject tf0.tfTxId) tf0.tfCompactNormal False preRootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False preRootA

    opO2 = bodyOpening tf2.tfCompactNormal (inlineC (tf2.tfFields !! 2))
    opO0 = bodyOpening tf0.tfCompactNormal (inlineC (tf0.tfFields !! 2))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 2
    opChunk = bodyOpening tfChunk.tfCompactNormal chunkCarriage

    gc0 = grammarCpAt tf2.tfTxId 2 o2Items 0
    gc1 = grammarCpAt tf2.tfTxId 2 o2Items 1
    wc0 = walkCpAt tf2.tfTxId 2 o2Items 0
    gcE0 = grammarCpAt tf0.tfTxId 2 [] 0
    wcE0 = walkCpAt tf0.tfTxId 2 [] 0
    gcC0 = grammarCpAt tfChunk.tfTxId 2 oChunkItems 0
    wcC0 = walkCpAt tfChunk.tfTxId 2 oChunkItems 0

    stCert0 = outputStateD (cursorD b2 2 0 (grammarDigest gc0)) idxSample emptyRoot 0 False
    stCert1 = outputStateD (cursorD b2 2 0 (grammarDigest gc1)) idxSample emptyRoot 0 False
    stWalk0 = outputStateD (cursorD b2 2 1 (walkDigest wc0)) idxSample emptyRoot 0 False
    stCertE0 = outputStateD (cursorD b0 2 0 (grammarDigest gcE0)) idxSample emptyRoot 0 False
    stWalkE0 = outputStateD (cursorD b0 2 1 (walkDigest wcE0)) idxSample emptyRoot 0 True
    stCertC0 = outputStateD (cursorD bChunk 2 0 (grammarDigest gcC0)) idxSample emptyRoot 0 False
    stWalkC0 = outputStateD (cursorD bChunk 2 1 (walkDigest wcC0)) idxSample emptyRoot 0 False

    partTx = stepTx tName [] stCert0 ownScript stCert1
    doneNonEmptyTx = stepTx tName [] stCert1 recOutHash stWalk0
    doneEmptyTx = stepTx tName [] stCertE0 recOutHash stWalkE0
    chunkTx = stepTx tName chunkRefs stCertC0 recOutHash stWalkC0

    badCompTx = stepTx tName [] (outputStateD (cursorD b2 2 0 (grammarDigest gc0)) idxSample emptyRoot 0 True) ownScript stCert1
    badCountTx = stepTx tName [] (outputStateD (cursorD b2 2 0 (grammarDigest gc0)) idxSample emptyRoot 1 False) ownScript (outputStateD (cursorD b2 2 0 (grammarDigest gc1)) idxSample emptyRoot 1 False)
    badRootTx = stepTx tName [] (outputStateD (cursorD b2 2 0 (grammarDigest gc0)) idxSample rootA 0 False) ownScript (outputStateD (cursorD b2 2 0 (grammarDigest gc1)) idxSample rootA 0 False)
    budget0EchoTx = stepTx tName [] stCert0 ownScript stCert0
    badPartHashTx = stepTx tName [] stCert0 recOutHash stCert1
    badDoneHashTx = stepTx tName [] stCert1 ownScript stWalk0

-- =============================================================================
-- 10. receive_outputs.main
-- =============================================================================

receiveOutputsParams :: CurrencySymbol -> [Data]
receiveOutputsParams thread = [B recFinHash, B (symbolBytes thread), B fpPolicy]

receiveOutputsCases :: [Case]
receiveOutputsCases =
  [ spend params "valid Scan: batch 1 [First(hashB@0), NoCred(key@1)] loops to ownScript" Accept scan1Tx (scanRed 0 0 opInl cp0 [firstCredW (List []), noCredW])
  , spend params "valid Scan: batch 2 [First(hashA@2), Repeated(hashB, first=0)] completes" Accept scan2Tx (scanRed 0 0 opInl cp2 [firstCredW prfA, repCredW 0 prfB])
  , spend params "valid Scan: all 4 outputs in one batch (tier-2 RawUtxo)" Accept scanAllRawTx (scanRed 0 0 opRaw cp0 [firstCredW (List []), noCredW, firstCredW prfA, repCredW 0 prfB])
  , spend params "valid Finish: forwards complete OutputStateV1 -> receive_finish" Accept finValidTx (finRed 0 0)
  , spend params "Scan: empty witnesses [] refused" Reject emptyWitsEchoTx (scanRed 0 0 opInl cp0 [])
  , spend params "Scan: already complete refused" Reject scanCompleteTx (scanRed 0 0 opInl cp4 [noCredW])
  , spend params "Scan: omitted actual credential (NoCred on protected script) refused" Reject omitCredTx (scanRed 0 0 opInl cp0 [noCredW])
  , spend params "Scan: invented credential (FirstCred on key output) refused" Reject inventCredTx (scanRed 0 0 opInl cp1 [firstCredW prfA])
  , spend params "Scan: RepeatedCredential with first_output_index >= current refused" Reject repBadGeTx (scanRed 0 0 opInl cp3 [repCredW 3 prfB])
  , spend params "Scan: RepeatedCredential with false earliest index (1 /= 0) refused" Reject repFalseFirstTx (scanRed 0 0 opInl cp3 [repCredW 1 prfB])
  , spend params "Scan: FirstCredential on already-present duplicate hashB refused" Reject dupFirstTx (scanRed 0 0 opInl cp3 [firstCredW prfB])
  , spend params "Scan: wrong target hash (receive_finish instead of ownScript) refused" Reject scanBadHashTx (scanRed 0 0 opInl cp0 [firstCredW (List []), noCredW])
  , spend params "Finish: incomplete state refused" Reject finIncompTx (finRed 0 0)
  , spend params "Finish: wrong target hash refused" Reject finBadHashTx (finRed 0 0)
  , spend params "ShapeOnly: Scan arm extra trailing field" (ShapeOnly "only the five Scan fields are read; trailing field is unread") scan1Tx (Constr 1 [Constr 0 [I 0, I 0, opInl, B cp0, List [firstCredW (List []), noCredW], I 9]])
  , spend params "ShapeOnly: Finish arm extra trailing field" (ShapeOnly "only input_index and output_index are read on Finish; trailing field is unread") finValidTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  ]
    <> continueCases "receive_outputs" params threadCs tName finValidTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress recFinHash) tx) in finRed i o)
    <> cancelCases receiveOutputsParams tName (some st0)
  where
    params = receiveOutputsParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x0a
    scanRed i o op cp ws = Constr 1 [Constr 0 [I i, I o, op, B cp, List ws]]
    finRed i o = Constr 1 [Constr 1 [I i, I o]]

    -- Unsorted protected script outputs + plain key + duplicate protected script:
    -- 0: hashB (first=0), 1: key (none), 2: hashA (first=2), 3: hashB (repeat of 0)
    outItems =
      [ outputItem True True 0 hashB
      , outputItem False False 0 hashKey
      , outputItem True True 0 hashA
      , outputItem True True 0 hashB
      ]
    tf = mkTxFixture baseBody {bOutputs = outItems}
    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA

    opInl = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 2))
    opRaw = bodyOpening tf.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tf.tfFields !! 2))]

    cp0 = walkCpAt tf.tfTxId 2 outItems 0
    cp1 = walkCpAt tf.tfTxId 2 outItems 1
    cp2 = walkCpAt tf.tfTxId 2 outItems 2
    cp3 = walkCpAt tf.tfTxId 2 outItems 3
    cp4 = walkCpAt tf.tfTxId 2 outItems 4

    rootB0 = singleLeafRoot hashB (serialise (I 0))
    (rootBA, prfB, prfA) = twoLeafMpf (hashB, serialise (I 0)) (hashA, serialise (I 2))

    st0 = outputStateD (cursorD b 2 1 (walkDigest cp0)) idxSample emptyRoot 0 False
    st1 = outputStateD (cursorD b 2 1 (walkDigest cp1)) idxSample rootB0 1 False
    st2 = outputStateD (cursorD b 2 1 (walkDigest cp2)) idxSample rootB0 1 False
    st3 = outputStateD (cursorD b 2 1 (walkDigest cp3)) idxSample rootBA 2 False
    st4 = outputStateD (cursorD b 2 1 (walkDigest cp4)) idxSample rootBA 2 True

    scan1Tx = stepTx tName [] st0 ownScript st2
    scan2Tx = stepTx tName [] st2 ownScript st4
    scanAllRawTx = stepTx tName rawRefs st0 ownScript st4
    finValidTx = stepTx tName [] st4 recFinHash st4

    emptyWitsEchoTx = stepTx tName [] st0 ownScript st0
    scanCompleteTx = stepTx tName [] st4 ownScript st4
    omitCredTx = stepTx tName [] st0 ownScript (outputStateD (cursorD b 2 1 (walkDigest cp1)) idxSample emptyRoot 0 False)
    inventCredTx = stepTx tName [] st1 ownScript (outputStateD (cursorD b 2 1 (walkDigest cp2)) idxSample rootBA 2 False)
    repBadGeTx = stepTx tName [] st3 ownScript st4
    repFalseFirstTx = stepTx tName [] st3 ownScript st4
    dupFirstTx = stepTx tName [] st3 ownScript (outputStateD (cursorD b 2 1 (walkDigest cp4)) idxSample rootBA 3 True)
    scanBadHashTx = stepTx tName [] st0 recFinHash st2
    finIncompTx = stepTx tName [] st2 recFinHash st2
    finBadHashTx = stepTx tName [] st4 ownScript st4

-- =============================================================================
-- 11. receive_finish.main
-- =============================================================================

receiveFinishParams :: CurrencySymbol -> [Data]
receiveFinishParams thread = [B recDeclHash, B (symbolBytes thread), B fpPolicy]

receiveFinishCases :: [Case]
receiveFinishCases =
  [ spend params "valid: exhausted non-empty field 2 -> DeclarationStateV1" Accept finNonEmptyTx (red 0 0 opO1 cp1_1 (some (I 1)))
  , spend params "valid: exhausted empty field 2 -> DeclarationStateV1" Accept finEmptyTx (red 0 0 opO0 cp0_0 (some (I 0)))
  , spend params "unexhausted field 2 (even with forged complete=True) refused" Reject finUnexForgedTx (red 0 0 opO1 cp1_0 (some (I 0)))
  , spend params "target_ordinal = None refused" Reject finNoneOrdTx (red 0 0 opO1 cp1_1 none)
  , spend params "target_ordinal = Some(-1) refused" Reject finNegOrdTx (red 0 0 opO1 cp1_1 (some (I (-1))))
  , spend params "substituted checkpoint bytes refused" Reject finNonEmptyTx (red 0 0 opO1 "\x00" (some (I 1)))
  , spend params "wrong receive_declaration_script_hash refused" Reject finBadHashTx (red 0 0 opO1 cp1_1 (some (I 1)))
  , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only the five Args fields are read; trailing field is unread") finNonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, opO1, B cp1_1, some (I 1), I 9]])
  , spend params "ShapeOnly: Args wrong constructor tag" (ShapeOnly "one-constructor Args record has no arm to select; all five fields are checked as before") finNonEmptyTx (Constr 1 [Constr 1 [I 0, I 0, opO1, B cp1_1, some (I 1)]])
  ]
    <> continueCases "receive_finish" params threadCs tName finNonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress recDeclHash) tx) in red i o opO1 cp1_1 (some (I 1)))
    <> cancelCases receiveFinishParams tName (some st1Done)
  where
    params = receiveFinishParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x0b
    red i o op cp tOrd = Constr 1 [Constr 0 [I i, I o, op, B cp, tOrd]]

    o1Items = [outputItem True True 0 hashA]
    tf1 = mkTxFixture baseBody {bOutputs = o1Items}
    tf0 = mkTxFixture baseBody {bOutputs = []}

    b1 = boundV1D (acceptedSubject tf1.tfTxId) tf1.tfCompactNormal False preRootA
    b0 = boundV1D (acceptedSubject tf0.tfTxId) tf0.tfCompactNormal False preRootA

    opO1 = bodyOpening tf1.tfCompactNormal (inlineC (tf1.tfFields !! 2))
    opO0 = bodyOpening tf0.tfCompactNormal (inlineC (tf0.tfFields !! 2))

    cp1_0 = walkCpAt tf1.tfTxId 2 o1Items 0
    cp1_1 = walkCpAt tf1.tfTxId 2 o1Items 1
    cp0_0 = walkCpAt tf0.tfTxId 2 [] 0

    root1 = singleLeafRoot hashA (serialise (I 0))
    st1Done = outputStateD (cursorD b1 2 1 (walkDigest cp1_1)) idxSample root1 1 True
    st1UnexForged = outputStateD (cursorD b1 2 1 (walkDigest cp1_0)) idxSample emptyRoot 0 True
    st0Done = outputStateD (cursorD b0 2 1 (walkDigest cp0_0)) idxSample emptyRoot 0 True

    decl1 = declStateD b1 idxSample root1 1 emptyRoot 0 "" (some (I 1)) none
    decl0 = declStateD b0 idxSample emptyRoot 0 emptyRoot 0 "" (some (I 0)) none

    finNonEmptyTx = stepTx tName [] st1Done recDeclHash decl1
    finEmptyTx = stepTx tName [] st0Done recDeclHash decl0
    finUnexForgedTx = stepTx tName [] st1UnexForged recDeclHash (declStateD b1 idxSample emptyRoot 0 emptyRoot 0 "" (some (I 0)) none)
    finNoneOrdTx = stepTx tName [] st1Done recDeclHash (declStateD b1 idxSample root1 1 emptyRoot 0 "" none none)
    finNegOrdTx = stepTx tName [] st1Done recDeclHash (declStateD b1 idxSample root1 1 emptyRoot 0 "" (some (I (-1))) none)
    finBadHashTx = stepTx tName [] st1Done otherHash decl1

-- =============================================================================
-- 12. receive_declaration.main
-- =============================================================================

receiveDeclarationParams :: CurrencySymbol -> [Data]
receiveDeclarationParams thread = [B nextHash, B (symbolBytes thread)]

receiveDeclarationCases :: [Case]
receiveDeclarationCases =
  [ spend params "valid Scan: batch 1 of 2 (hashA@first=2) loops to ownScript" Accept scan1Tx (scanRed 0 0 [eA])
  , spend params "valid Scan: batch 2 of 2 (hashB@first=0) selects target_ordinal=1" Accept scan2Tx (scanRed 0 0 [eB])
  , spend params "valid Scan: full 2-entry sorted declaration in one batch" Accept scanAllTx (scanRed 0 0 [eA, eB])
  , spend params "valid Finish: matching output_root -> SelectionV1 with Receive purpose" Accept finPresentTx (finRed 0 0)
  , spend params "valid Finish: absent target_ordinal (5) -> SelectionV1 with purpose=None" Accept finAbsentTx (finRed 0 0)
  , spend params "valid Finish: empty outputs (expected_count=0) -> SelectionV1 with purpose=None" Accept finEmptyTx (finRed 0 0)
  , spend params "Scan: empty entries [] refused" Reject emptyEntriesEchoTx (scanRed 0 0 [])
  , spend params "Scan: descending credential order [hashB, hashA] refused" Reject descTx (scanRed 0 0 [declaredCredD hashB 0 (List []), declaredCredD hashA 2 prfA])
  , spend params "Scan: duplicate credential [hashA, hashA] refused" Reject dupTx (scanRed 0 0 [eA, eA])
  , spend params "Scan: declared_count >= expected_count refused" Reject overCountTx (scanRed 0 0 [eB])
  , spend params "Scan: non-28-byte script_hash refused" Reject badHashLenTx (scanRed 0 0 [declaredCredD (bytes 27 0x22) 2 (List [])])
  , spend params "Scan: negative first_output_index refused" Reject negFirstTx (scanRed 0 0 [declaredCredD hashA (-1) (List [])])
  , spend params "Scan: wrong target hash (nextHash instead of ownScript) refused" Reject scanBadHashTx (scanRed 0 0 [eA])
  , spend params "Finish: missing declared credential (incomplete count) refused" Reject finIncompTx (finRed 0 0)
  , spend params "Finish: false earliest index (declared_root /= output_root) refused" Reject finBadRootTx (finRed 0 0)
  , spend params "Finish: target_ordinal = None refused" Reject finNoneOrdTx (finRed 0 0)
  , spend params "Finish: target_ordinal = Some(-1) refused" Reject finNegOrdTx (finRed 0 0)
  , spend params "Finish: wrong target hash refused" Reject finBadHashTx (finRed 0 0)
  , spend params "ShapeOnly: Scan arm extra trailing field" (ShapeOnly "only input_index, output_index and entries are read on Scan; trailing field is unread") scan1Tx (Constr 1 [Constr 0 [I 0, I 0, List [eA], I 9]])
  , spend params "ShapeOnly: Finish arm extra trailing field" (ShapeOnly "only input_index and output_index are read on Finish; trailing field is unread") finPresentTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  ]
    <> continueCases "receive_declaration" params threadCs tName finPresentTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in finRed i o)
    <> cancelCases receiveDeclarationParams tName (some st0)
  where
    params = receiveDeclarationParams threadCs
    tName = BS.pack mainCat4 <> bytes 28 0x0c
    scanRed i o es = Constr 1 [Constr 0 [I i, I o, List es]]
    finRed i o = Constr 1 [Constr 1 [I i, I o]]

    tf = mkTxFixture baseBody
    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA

    rootA2 = singleLeafRoot hashA (serialise (I 2))
    (rootAB, prfA, prfB) = twoLeafMpf (hashA, serialise (I 2)) (hashB, serialise (I 0))
    (rootWrongFirst, _, _) = twoLeafMpf (hashA, serialise (I 0)) (hashB, serialise (I 0))

    eA = declaredCredD hashA 2 (List [])
    eB = declaredCredD hashB 0 prfB

    purpB = purposeV1D (coordD 3 1) hashB hashB
    recPurpB = receivePurposeD purpB 0

    st0 = declStateD b idxSample rootAB 2 emptyRoot 0 "" (some (I 1)) none
    st1 = declStateD b idxSample rootAB 2 rootA2 1 hashA (some (I 1)) none
    st2 = declStateD b idxSample rootAB 2 rootAB 2 hashB (some (I 1)) (some recPurpB)

    stAbs2 = declStateD b idxSample rootAB 2 rootAB 2 hashB (some (I 5)) none
    stEmpty = declStateD b idxSample emptyRoot 0 emptyRoot 0 "" (some (I 0)) none

    scan1Tx = stepTx tName [] st0 ownScript st1
    scan2Tx = stepTx tName [] st1 ownScript st2
    scanAllTx = stepTx tName [] st0 ownScript st2
    finPresentTx = stepTx tName [] st2 nextHash (selectionV1D b idxSample (coordD 3 1) (some purpB))
    finAbsentTx = stepTx tName [] stAbs2 nextHash (selectionV1D b idxSample (coordD 3 5) none)
    finEmptyTx = stepTx tName [] stEmpty nextHash (selectionV1D b idxSample (coordD 3 0) none)

    emptyEntriesEchoTx = stepTx tName [] st0 ownScript st0
    descTx = stepTx tName [] st0 ownScript st2
    dupTx = stepTx tName [] st0 ownScript st2
    overCountTx = stepTx tName [] st2 ownScript st2
    badHashLenTx = stepTx tName [] st0 ownScript st1
    negFirstTx = stepTx tName [] st0 ownScript st1
    scanBadHashTx = stepTx tName [] st0 nextHash st1

    finIncompTx = stepTx tName [] st1 nextHash (selectionV1D b idxSample (coordD 3 1) none)
    finBadRootTx = stepTx tName [] (declStateD b idxSample rootAB 2 rootWrongFirst 2 hashB (some (I 1)) (some recPurpB)) nextHash (selectionV1D b idxSample (coordD 3 1) (some purpB))
    finNoneOrdTx = stepTx tName [] (declStateD b idxSample rootAB 2 rootAB 2 hashB none none) nextHash (selectionV1D b idxSample (coordD 3 0) none)
    finNegOrdTx = stepTx tName [] (declStateD b idxSample rootAB 2 rootAB 2 hashB (some (I (-1))) none) nextHash (selectionV1D b idxSample (coordD 3 (-1)) none)
    finBadHashTx = stepTx tName [] st2 ownScript (selectionV1D b idxSample (coordD 3 1) (some purpB))
