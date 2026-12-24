{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @fabricated_deposit@ (P056) and
@fabricated_withdrawal@ (P057) across all eight validators
(@step_01@–@step_04@ for each family).
-}
module Validators.FaultProofs.FabricatedEvents (tests) where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.FabricatedEvents (fabricatedDepositCategoryId, fabricatedWithdrawalCategoryId)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, preprodScripts, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  ownRef,
  prover,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
  walletOut,
 )
import Validators.FaultProofs.SubjectFixture (
  blake224,
  countedRoot,
  cs,
  emptyRoot,
  hash28,
  scriptAddress,
  serialise,
  singleLeafRoot,
  tn,
 )

-- Shared helpers --------------------------------------------------------------

blake256 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

symBytes :: CurrencySymbol -> ByteString
symBytes (CurrencySymbol s) = Builtins.fromBuiltin s

ownHash, nextHash, hubHash, sqHash, depPolicy, wdrPolicy, otherPolicy, retHash :: ByteString
ownHash = bytes 28 0x5c
nextHash = bytes 28 0x5e
hubHash = bytes 28 0x51
sqHash = bytes 28 0x52
depPolicy = bytes 28 0xd1
wdrPolicy = bytes 28 0xd2
otherPolicy = bytes 28 0x9e
retHash = bytes 28 0x42

retAddr, depAddr, wdrAddr :: Address
retAddr = scriptAddress retHash
depAddr = scriptAddress depPolicy
wdrAddr = scriptAddress wdrPolicy

hubRef, sqRef, histRef, extRef :: TxOutRef
hubRef = refAt 0x05 0
sqRef = refAt 0x06 0
histRef = refAt 0x07 0
extRef = refAt 0x08 0

inlineLimit, maxPayloadBytes :: Integer
inlineLimit = 512
maxPayloadBytes = 5000

-- | Inclusive closed validity range @[lo, hi]@.
closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi =
  Interval
    (LowerBound (Finite (POSIXTime lo)) True)
    (UpperBound (Finite (POSIXTime hi)) True)

-- | Distinct policies & addresses for @deposit@ (7/17) and @withdrawal@ (8/18).
hubRefIn :: TxInInfo
hubRefIn =
  TxInInfo hubRef $
    TxOut
      (scriptAddress hubHash)
      (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)])
      (inline (Constr 0 hubFields))
      Nothing
  where
    misc = hash28 0x58
    miscAddr = toData (scriptAddress misc)
    hubFields =
      [ B misc -- 0 registered_operators
      , B misc -- 1 active_operators
      , B misc -- 2 retired_operators
      , B misc -- 3 scheduler
      , B sqHash -- 4 state_queue
      , B misc -- 5 fraud_proof_catalogue
      , B misc -- 6 fraud_proof
      , B depPolicy -- 7 deposit
      , B wdrPolicy -- 8 withdrawal
      , B misc -- 9 tx_order
      , miscAddr -- 10 registered_operators_addr
      , miscAddr -- 11 active_operators_addr
      , miscAddr -- 12 retired_operators_addr
      , miscAddr -- 13 scheduler_addr
      , toData (scriptAddress sqHash) -- 14 state_queue_addr
      , miscAddr -- 15 fraud_proof_catalogue_addr
      , miscAddr -- 16 fraud_proof_addr
      , toData depAddr -- 17 deposit_addr
      , toData wdrAddr -- 18 withdrawal_addr
      , miscAddr -- 19 tx_order_addr
      , miscAddr -- 20 reserve_addr
      , B misc -- 21 reserve_observer
      , B misc -- 22 fee_accounts
      , miscAddr -- 23 fee_accounts_addr
      ]

position :: Eq a => a -> [a] -> Integer
position x xs = toInteger (fromMaybe 0 (elemIndex x xs))

inputAt :: Tx -> Integer
inputAt tx = position ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx))

refIdx :: Tx -> TxOutRef -> Integer
refIdx tx r = position r (txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx))

outIdx :: Address -> Tx -> Integer
outIdx addr tx = position addr (txOutAddress <$> tx.outputs)

redeemerAt :: Tx -> ScriptPurpose -> Integer
redeemerAt tx p =
  position p (fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx {redeemers = (Spending ownRef, I 0) : tx.redeemers})))

threadIn :: ByteString -> Data -> TxInInfo
threadIn name datum =
  TxInInfo
    ownRef
    (TxOut (scriptAddress ownHash) (value 5_000_000 [(roles.threadPolicy, tn name, 1)]) (inline datum) Nothing)

nextOut :: ByteString -> Data -> TxOut
nextOut name datum =
  TxOut (scriptAddress nextHash) (value 5_000_000 [(roles.threadPolicy, tn name, 1)]) (inline datum) Nothing

proofOut :: ByteString -> TxOut
proofOut name =
  TxOut roles.proofAddress (value 5_000_000 [(roles.proofPolicy, tn name, 1)]) (inline (Constr 0 [B (bytes 28 0xb0)])) Nothing

spendWith :: [Data] -> String -> Expect -> Tx -> (Tx -> Data) -> Case
spendWith ps label expect tx mkRed =
  Case
    { name = label
    , params = ps
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, mkRed tx) : tx.redeemers} ownRef
    , expect
    }

-- | Build a raw spending context whose reference inputs also include a spent input (L2 violation).
spendingContextWithSpentRef :: Tx -> TxInInfo -> Data -> ScriptContext
spendingContextWithSpentRef tx dupRef red =
  let base = txInfo tx {redeemers = (Spending ownRef, red) : tx.redeemers}
      tweaked = base {txInfoInputs = dupRef : txInfoInputs base}
   in ScriptContext
        tweaked
        (Redeemer (dataToBuiltinData red))
        (SpendingScript ownRef (Just (Datum (dataToBuiltinData (txDatum ownRef)))))
  where
    txDatum r = case [txOutDatum (txInInfoResolved i) | i <- tx.inputs, txInInfoOutRef i == r] of
      [OutputDatum (Datum d)] -> builtinDataToData d
      _ -> error "expected inline datum on ownRef"

-- Event fixtures --------------------------------------------------------------

hdrStart, hdrEnd, catchUpBlockTime, validInclTime, earlyInclTime, lateInclTime :: Integer
hdrStart = 1_000
hdrEnd = 2_000
catchUpBlockTime = hdrEnd + 1_000_000
validInclTime = 1_500
earlyInclTime = 1_000 -- == start_time (ineligible)
lateInclTime = 2_001 -- > end_time (ineligible)

vkAddr :: ByteString -> Data
vkAddr pkh = toData (Address (PubKeyCredential (PubKeyHash (Builtins.toBuiltin pkh))) Nothing)

depIdAuth, depIdFab, depIdForeign :: Data
depIdAuth = Constr 0 [B (bytes 32 0x7a), I 3]
depIdFab = Constr 0 [B (bytes 32 0x5c), I 0]
depIdForeign = Constr 0 [B (bytes 32 0x6b), I 1]

depInfoAuth, depInfoDiverted :: Data
depInfoAuth = Constr 0 [vkAddr (bytes 28 0x1c), I 0, none]
depInfoDiverted = Constr 0 [vkAddr (bytes 28 0x2d), I 0, none]

wdrIdAuth, wdrIdFab, wdrIdForeign :: Data
wdrIdAuth = Constr 0 [B (bytes 32 0x8b), I 2]
wdrIdFab = Constr 0 [B (bytes 32 0x3a), I 0]
wdrIdForeign = Constr 0 [B (bytes 32 0xc4), I 1]

wdrBodyAuth, wdrBodyDiverted :: Data
wdrBodyAuth =
  Constr
    0
    [ Constr 0 [B (bytes 32 0x7e), I 1] -- l2_outref
    , B (bytes 28 0x9c) -- l2_owner
    , Map [(B (bytes 28 0x4b), Map [(B "midgard-token", I 42)])] -- l2_value
    , vkAddr (bytes 28 0x2b) -- l1_address
    , Constr 0 [] -- NoDatum
    ]
wdrBodyDiverted =
  Constr
    0
    [ Constr 0 [B (bytes 32 0x7e), I 1]
    , B (bytes 28 0x9c)
    , Map [(B (bytes 28 0x4b), Map [(B "midgard-token", I 42)])]
    , vkAddr (bytes 28 0x5d)
    , Constr 0 []
    ]

wdrSigAuth, wdrSigForged :: Data
wdrSigAuth = List [B (bytes 32 0xad), B (bytes 64 0xbe)]
wdrSigForged = List [B (bytes 32 0xad), B (bytes 64 0xf0)]

wdrInfoAuth, wdrInfoDiverted, wdrInfoForgedSig, wdrInfoRevalidated :: Data
wdrInfoAuth = Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 0 []] -- WithdrawalIsValid
wdrInfoDiverted = Constr 0 [wdrBodyDiverted, wdrSigAuth, Constr 0 []]
wdrInfoForgedSig = Constr 0 [wdrBodyAuth, wdrSigForged, Constr 0 []]
wdrInfoRevalidated = Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 1 []] -- NonExistentWithdrawalUtxo

wdrContentHash :: Data -> ByteString
wdrContentHash (Constr 0 (b : s : _)) = blake256 (serialise (Constr 0 [b, s]))
wdrContentHash _ = error "expected WithdrawalInfo"

depInfoHash :: Data -> ByteString
depInfoHash = blake256 . serialise

-- | Build a HeaderV1 committing a single deposit or withdrawal leaf.
mkEventHeader :: Bool -> ByteString -> Integer -> Data
mkEventHeader isWithdrawal phasRoot cnt =
  Constr
    0
    [ B emptyRoot -- 0 prev_utxos_root
    , B emptyRoot -- 1 utxos_root
    , B (if isWithdrawal then countedRoot 0 phasRoot cnt else emptyRoot) -- 2 withdrawals_root
    , B emptyRoot -- 3 forced_transactions_root
    , B emptyRoot -- 4 transactions_root
    , B (if isWithdrawal then emptyRoot else countedRoot 3 phasRoot cnt) -- 5 deposits_root
    , B emptyRoot -- 6 transition_trace_root
    , B emptyRoot -- 7 event_to_step_root
    , B emptyRoot -- 8 validation_traces_root
    , I (if isWithdrawal then cnt else 0) -- 9 withdrawal_count
    , I 0 -- 10 forced_transaction_count
    , I 0 -- 11 l2_transaction_count
    , I (if isWithdrawal then 0 else cnt) -- 12 deposit_count
    , I cnt -- 13 total_event_count
    , I cnt -- 14 transition_step_count
    , I 0 -- 15 validation_trace_count
    , I hdrStart -- 16 start_time
    , I hdrEnd -- 17 end_time
    , I 10 -- 18 block_slot
    , I 0 -- 19 expected_network_id
    , I 44 -- 20 min_fee_a
    , I 155_381 -- 21 min_fee_b
    , I 0 -- 22 total_fees
    , B (hash28 0x00) -- 23 prev_header_hash
    , B (hash28 0x01) -- 24 operator_vkey
    , I 1 -- 25 protocol_version
    ]

sqNodeOut :: ByteString -> Data -> Integer -> Data -> TxOut
sqNodeOut policy header blockTime provenFraud =
  let hHash = blake224 (serialise header)
      node = Constr 0 [header, I blockTime, B (bytes 32 0xcc), none, provenFraud]
      elemDatum = Constr 0 [Constr 1 [node], none]
   in TxOut
        (scriptAddress policy)
        (value 5_000_000 [(cs policy, tn ("MBLC" <> hHash), 1)])
        (inline elemDatum)
        Nothing

-- | History list nodes & commitments.
origAssetsData :: Data
origAssetsData = Map [(B "", Map [(B "", I 3_000_000)])]

mkOrderPayload :: Bool -> Data -> Data -> Data
mkOrderPayload False evId info = Constr 0 [Constr 0 [evId, info]] -- DepositPayload
mkOrderPayload True evId info =
  Constr 1 [Constr 0 [evId, info], vkAddr (bytes 28 0x2b), Constr 0 []] -- WithdrawalPayload

mkOrderRefIn :: ByteString -> Address -> Data -> Integer -> Bool -> (TxInInfo, Maybe TxInInfo, Data)
mkOrderRefIn policy listAddr payload inclTime useExternal =
  let evId = case payload of
        Constr _ (Constr 0 (eid : _) : _) -> eid
        _ -> error "expected payload"
      key = blake256 (serialise evId)
      extDatum = Constr 0 [B key, payload, Constr 0 [B (bytes 28 0xb0)]]
      extHash = blake256 (serialise extDatum)
      location = if useExternal then Constr 1 [B extHash] else Constr 0 [payload]
      facts = Constr 0 [evId, I inclTime, location, I 0, B (bytes 28 0xb0)]
      content = Constr 2 [facts] -- Order
      link = Constr 0 [Constr 1 [B key], none, I 100_000, content]
      orderIn =
        TxInInfo histRef $
          TxOut listAddr (value 3_000_000 [(cs policy, tn key, 1)]) (inline link) Nothing
      mExtIn =
        if useExternal
          then Just (TxInInfo extRef (TxOut retAddr (adaValue 2_000_000) (inline extDatum) Nothing))
          else Nothing
      kindTag = if case payload of Constr 0 _ -> True; _ -> False then 0 else 1
      comm =
        Constr
          0
          [ B policy
          , Constr kindTag []
          , evId
          , I inclTime
          , B (blake256 (serialise payload))
          , B (blake256 (serialise origAssetsData))
          ]
   in (orderIn, mExtIn, comm)

mkFillerRefIn :: ByteString -> Address -> Data -> TxInInfo
mkFillerRefIn policy listAddr evId =
  let key = blake256 (serialise evId)
      content = Constr 1 [B (bytes 28 0xb0)] -- Filler
      link = Constr 0 [Constr 1 [B key], none, I 100_000, content]
   in TxInInfo histRef $
        TxOut listAddr (value 3_000_000 [(cs policy, tn key, 1)]) (inline link) Nothing

mkRootGapRefIn :: ByteString -> Address -> TxInInfo
mkRootGapRefIn policy listAddr =
  let content = Constr 0 [] -- Root
      link = Constr 0 [Constr 0 [], none, I 100_000, content]
   in TxInInfo histRef $
        TxOut listAddr (value 3_000_000 [(cs policy, tn "", 1)]) (inline link) Nothing

-- Per-family tests ------------------------------------------------------------

familyTests :: Ledger -> Bool -> TestTree
familyTests ledger isWithdrawal =
  let famLabel = if isWithdrawal then "fabricated_withdrawal" else "fabricated_deposit"
      titlePrefix :: Text
      titlePrefix = "fraud_proofs/" <> T.pack famLabel <> "/"
      catId = if isWithdrawal then fabricatedWithdrawalCategoryId else fabricatedDepositCategoryId
      otherCatId = if isWithdrawal then fabricatedDepositCategoryId else fabricatedWithdrawalCategoryId
      domain = if isWithdrawal then 0 else 3
      evPolicy = if isWithdrawal then wdrPolicy else depPolicy
      evAddr = if isWithdrawal then wdrAddr else depAddr
      wrongHubPolicy = if isWithdrawal then depPolicy else wdrPolicy
      wrongHubAddr = if isWithdrawal then depAddr else wdrAddr
      otherKindTag = if isWithdrawal then 0 else 1
      authId = if isWithdrawal then wdrIdAuth else depIdAuth
      fabId = if isWithdrawal then wdrIdFab else depIdFab
      foreignId = if isWithdrawal then wdrIdForeign else depIdForeign
      authInfo = if isWithdrawal then wdrInfoAuth else depInfoAuth
      divertedInfo = if isWithdrawal then wdrInfoDiverted else depInfoDiverted
      contentHash = if isWithdrawal then wdrContentHash else depInfoHash

      -- Block & membership builders
      mkBlock evId info =
        let phas = singleLeafRoot (serialise evId) (serialise info)
            hdr = mkEventHeader isWithdrawal phas 1
            hHash = blake224 (serialise hdr)
            cRoot = countedRoot domain phas 1
            mem = Constr 0 [Constr domain [], B cRoot, B phas, I 1, evId, info, List []]
         in (hdr, hHash, mem)

      (hdrAuth, hHashAuth, memAuth) = mkBlock authId authInfo
      (hdrFab, hHashFab, _memFab) = mkBlock fabId authInfo
      (hdrDiv, hHashDiv, _memDiv) = mkBlock authId divertedInfo
      (_, _, memForeign) = mkBlock foreignId authInfo

      threadName h = catId <> h

      s2State hHash blockTime evId info =
        Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, I blockTime, evId, B (contentHash info)]

      s3State hHash blockTime evId info verdict =
        Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, I blockTime, evId, B (contentHash info), verdict]

      s4State sqPol hHash evId fault =
        Constr 0 [B sqPol, B hHash, I hdrStart, I hdrEnd, evId, fault]

      -- ---- step_01 ----
      s01Params t = [B nextHash, B (symBytes t), B hubHash]
      s01Ps = s01Params roles.threadPolicy

      mkS01Tx hdr blockTime outState range name =
        emptyTx
          { inputs = [threadIn name (stepDatum none)]
          , referenceInputs = [hubRefIn, TxInInfo sqRef (sqNodeOut sqHash hdr blockTime none)]
          , outputs = [nextOut name (stepDatum (some outState))]
          , signatories = [prover]
          , validRange = range
          }

      mkS01Red mem tx =
        Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), I (refIdx tx hubRef), I (refIdx tx sqRef), mem]]

      s01BaseOut = s2State hHashAuth hdrEnd authId authInfo
      s01BaseTx = mkS01Tx hdrAuth hdrEnd s01BaseOut (closedRange (hdrEnd + 1) (hdrEnd + 2)) (threadName hHashAuth)

      s01CatchUpOut = s2State hHashAuth catchUpBlockTime authId authInfo
      s01CatchUpUpper = hdrEnd + preprodTesting.blockMaturityDurationV1
      s01CatchUpTx = mkS01Tx hdrAuth catchUpBlockTime s01CatchUpOut (closedRange (s01CatchUpUpper - 1) s01CatchUpUpper) (threadName hHashAuth)

      s01Cases =
        [ spendWith s01Ps "step01: committed leaf membership" Accept s01BaseTx (mkS01Red memAuth)
        , spendWith s01Ps "step01: catch-up block clocked from block_time" Accept s01CatchUpTx (mkS01Red memAuth)
        , spendWith
            s01Ps
            "step01: catch-up forwarding covered end fails"
            Reject
            (mkS01Tx hdrAuth catchUpBlockTime s01BaseOut (closedRange (hdrEnd + 1) (hdrEnd + 2)) (threadName hHashAuth))
            (mkS01Red memAuth)
        , spendWith
            s01Ps
            "step01: catch-up capture at maturity fails"
            Reject
            ( let u = catchUpBlockTime + preprodTesting.blockMaturityDurationV1
               in mkS01Tx hdrAuth catchUpBlockTime s01CatchUpOut (closedRange (u - 1) u) (threadName hHashAuth)
            )
            (mkS01Red memAuth)
        , spendWith
            s01Ps
            "step01: capture at header_end fails"
            Reject
            (mkS01Tx hdrAuth hdrEnd s01BaseOut (closedRange hdrEnd (hdrEnd + 1)) (threadName hHashAuth))
            (mkS01Red memAuth)
        , spendWith
            s01Ps
            "step01: unbounded validity range fails"
            Reject
            (mkS01Tx hdrAuth hdrEnd s01BaseOut always (threadName hHashAuth))
            (mkS01Red memAuth)
        , spendWith s01Ps "step01: forged root fails" Reject s01BaseTx (mkS01Red memForeign)
        , spendWith
            s01Ps
            "step01: wrong count in membership fails"
            Reject
            s01BaseTx
            ( let badMem = case memAuth of
                    Constr 0 [d, r, pr, I c, k, v, pf] -> Constr 0 [d, r, pr, I (c + 1), k, v, pf]
                    _ -> error "mem"
               in mkS01Red badMem
            )
        , spendWith
            s01Ps
            "step01: wrong domain in membership fails"
            Reject
            s01BaseTx
            ( let badMem = case memAuth of
                    Constr 0 [_, r, pr, c, k, v, pf] -> Constr 0 [Constr 2 [], r, pr, c, k, v, pf]
                    _ -> error "mem"
               in mkS01Red badMem
            )
        , spendWith
            s01Ps
            "step01: wrong category prefix fails"
            Reject
            (mkS01Tx hdrAuth hdrEnd s01BaseOut (closedRange (hdrEnd + 1) (hdrEnd + 2)) (otherCatId <> hHashAuth))
            (mkS01Red memAuth)
        , spendWith
            s01Ps
            "step01: header hash mismatch with thread token fails"
            Reject
            (mkS01Tx hdrAuth hdrEnd s01BaseOut (closedRange (hdrEnd + 1) (hdrEnd + 2)) (threadName hHashFab))
            (mkS01Red memAuth)
        , spendWith
            s01Ps
            "step01: wrong output state hash fails"
            Reject
            (mkS01Tx hdrAuth hdrEnd (s2State hHashAuth hdrEnd authId divertedInfo) (closedRange (hdrEnd + 1) (hdrEnd + 2)) (threadName hHashAuth))
            (mkS01Red memAuth)
        , spendWith
            s01Ps
            "step01: extra field in Args"
            (ShapeOnly "all five Args fields are read and checked; trailing extra field is unread and reaches no output")
            s01BaseTx
            (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), I (refIdx tx hubRef), I (refIdx tx sqRef), memAuth, I 99]])
        ]
          <> continueCases
            "step01"
            s01Ps
            roles.threadPolicy
            (threadName hHashAuth)
            s01BaseTx
            (\f tx -> let (i, o) = f (inputAt tx, outIdx (scriptAddress nextHash) tx) in Constr 1 [Constr 0 [I i, I o, I (refIdx tx hubRef), I (refIdx tx sqRef), memAuth]])
          <> cancelCases s01Params (threadName hHashAuth) none

      -- ---- step_02 ----
      s02Params t = [B nextHash, B (symBytes t), B hubHash, toData retAddr, I inlineLimit, I maxPayloadBytes]
      s02Ps = s02Params roles.threadPolicy

      s2AbsentIn = s2State hHashFab hdrEnd fabId authInfo
      s3AbsentOut = s3State hHashFab hdrEnd fabId authInfo (Constr 0 [])
      fillerIn = mkFillerRefIn evPolicy evAddr fabId
      rootGapIn = mkRootGapRefIn evPolicy evAddr

      s2PresentIn = s2State hHashDiv hdrEnd authId divertedInfo
      authPayload = mkOrderPayload isWithdrawal authId authInfo
      (inlineOrderIn, _, inlineComm) = mkOrderRefIn evPolicy evAddr authPayload validInclTime False
      (extOrderIn, mExtDataIn, extComm) = mkOrderRefIn evPolicy evAddr authPayload validInclTime True
      s3PresentInlineOut = s3State hHashDiv hdrEnd authId divertedInfo (Constr 1 [inlineComm])
      s3PresentExtOut = s3State hHashDiv hdrEnd authId divertedInfo (Constr 1 [extComm])

      mkS02Tx name inState outState refs range =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inState))]
          , referenceInputs = refs
          , outputs = [nextOut name (stepDatum (some outState))]
          , signatories = [prover]
          , validRange = range
          }

      s02AbsentTx = mkS02Tx (threadName hHashFab) s2AbsentIn s3AbsentOut [hubRefIn, fillerIn] (closedRange (hdrEnd + 1) (hdrEnd + 2))
      s02RootGapTx = mkS02Tx (threadName hHashFab) s2AbsentIn s3AbsentOut [hubRefIn, rootGapIn] (closedRange (hdrEnd + 1) (hdrEnd + 2))
      s02InlineTx = mkS02Tx (threadName hHashDiv) s2PresentIn s3PresentInlineOut [hubRefIn, inlineOrderIn] (closedRange (hdrEnd + 1) (hdrEnd + 2))
      s02ExtTx =
        mkS02Tx
          (threadName hHashDiv)
          s2PresentIn
          s3PresentExtOut
          ([hubRefIn, extOrderIn] <> maybe [] (: []) mExtDataIn)
          (closedRange (hdrEnd + 1) (hdrEnd + 2))

      mkAbsentRed tx =
        Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), Constr 0 [I (refIdx tx hubRef), I (refIdx tx histRef)]]]
      mkPresentRed mExt tx =
        Constr
          1
          [ Constr
              0
              [ I (inputAt tx)
              , I (outIdx (scriptAddress nextHash) tx)
              , Constr 1 [I (refIdx tx hubRef), I (refIdx tx histRef), maybe none (some . I . refIdx tx) mExt]
              ]
          ]

      s02CatchUpIn = s2State hHashFab catchUpBlockTime fabId authInfo
      s02CatchUpOut = s3State hHashFab catchUpBlockTime fabId authInfo (Constr 0 [])
      s02CatchUpTx = mkS02Tx (threadName hHashFab) s02CatchUpIn s02CatchUpOut [hubRefIn, fillerIn] (closedRange (s01CatchUpUpper - 1) s01CatchUpUpper)

      (wrongPolOrderIn, _, _) = mkOrderRefIn wrongHubPolicy wrongHubAddr authPayload validInclTime False
      (unregPolOrderIn, _, _) = mkOrderRefIn otherPolicy (scriptAddress otherPolicy) authPayload validInclTime False
      untrustedOrderIn =
        TxInInfo histRef $
          TxOut (Address (PubKeyCredential (PubKeyHash (Builtins.toBuiltin (bytes 28 0x3f)))) Nothing) (adaValue 3_000_000) (inline authPayload) Nothing

      s02Cases =
        [ spendWith s02Ps "step02: absent identity (equal-key filler)" Accept s02AbsentTx mkAbsentRed
        , spendWith s02Ps "step02: absent identity (root gap)" Accept s02RootGapTx mkAbsentRed
        , spendWith s02Ps "step02: present event (inline)" Accept s02InlineTx (mkPresentRed Nothing)
        , spendWith s02Ps "step02: present event (external retained data)" Accept s02ExtTx (mkPresentRed (Just extRef))
        , spendWith s02Ps "step02: catch-up block clocked from block_time" Accept s02CatchUpTx mkAbsentRed
        , spendWith
            s02Ps
            "step02: catch-up capture at maturity fails"
            Reject
            ( let u = catchUpBlockTime + preprodTesting.blockMaturityDurationV1
               in mkS02Tx (threadName hHashFab) s02CatchUpIn s02CatchUpOut [hubRefIn, fillerIn] (closedRange (u - 1) u)
            )
            mkAbsentRed
        , spendWith
            s02Ps
            "step02: wrong hub event policy (other event kind) fails"
            Reject
            (mkS02Tx (threadName hHashDiv) s2PresentIn s3PresentInlineOut [hubRefIn, wrongPolOrderIn] (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (mkPresentRed Nothing)
        , spendWith
            s02Ps
            "step02: unregistered event NFT policy fails"
            Reject
            (mkS02Tx (threadName hHashDiv) s2PresentIn s3PresentInlineOut [hubRefIn, unregPolOrderIn] (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (mkPresentRed Nothing)
        , spendWith
            s02Ps
            "step02: untrusted datum without NFT fails"
            Reject
            (mkS02Tx (threadName hHashDiv) s2PresentIn s3PresentInlineOut [hubRefIn, untrustedOrderIn] (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (mkPresentRed Nothing)
        , spendWith
            s02Ps
            "step02: filler after target key (not gap, not equal) fails"
            Reject
            ( let afterKey = bytes 32 0xff
                  content = Constr 1 [B (bytes 28 0xb0)]
                  link = Constr 0 [Constr 1 [B afterKey], none, I 100_000, content]
                  badFiller = TxInInfo histRef (TxOut evAddr (value 3_000_000 [(cs evPolicy, tn afterKey, 1)]) (inline link) Nothing)
               in mkS02Tx (threadName hHashFab) s2AbsentIn s3AbsentOut [hubRefIn, badFiller] (closedRange (hdrEnd + 1) (hdrEnd + 2))
            )
            mkAbsentRed
        , spendWith
            s02Ps
            "step02: state_queue_policy mismatch with hub fails"
            Reject
            ( let badIn = Constr 0 [B otherPolicy, B hHashFab, I hdrStart, I hdrEnd, I hdrEnd, fabId, B (contentHash authInfo)]
                  badOut = Constr 0 [B otherPolicy, B hHashFab, I hdrStart, I hdrEnd, I hdrEnd, fabId, B (contentHash authInfo), Constr 0 []]
               in mkS02Tx (threadName hHashFab) badIn badOut [hubRefIn, fillerIn] (closedRange (hdrEnd + 1) (hdrEnd + 2))
            )
            mkAbsentRed
        , spendWith
            s02Ps
            "step02: inline order given Some external index fails"
            Reject
            (mkS02Tx (threadName hHashDiv) s2PresentIn s3PresentInlineOut [hubRefIn, inlineOrderIn] (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), Constr 1 [I (refIdx tx hubRef), I (refIdx tx histRef), some (I 0)]]])
        , Case
            { name = "step02: absence reference input also spent (L2)"
            , params = s02Ps
            , scriptContext =
                let red = Constr 1 [Constr 0 [I 1, I 0, Constr 0 [I (refIdx s02AbsentTx hubRef), I (refIdx s02AbsentTx histRef)]]]
                 in spendingContextWithSpentRef s02AbsentTx fillerIn red
            , expect = ProvenRedundant "L2: no reference input is also a spent input"
            }
        , spendWith
            s02Ps
            "step02: extra field in Absent evidence"
            (ShapeOnly "both index fields are read and checked; trailing extra field is unread and reaches no output")
            s02AbsentTx
            (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), Constr 0 [I (refIdx tx hubRef), I (refIdx tx histRef), I 9]]])
        , spendWith
            s02Ps
            "step02: extra field in Present evidence"
            (ShapeOnly "all three Present fields are read and checked; trailing extra field is unread and reaches no output")
            s02InlineTx
            (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), Constr 1 [I (refIdx tx hubRef), I (refIdx tx histRef), none, I 9]]])
        ]
          <> continueCases
            "step02-absent"
            s02Ps
            roles.threadPolicy
            (threadName hHashFab)
            s02AbsentTx
            (\f tx -> let (i, o) = f (inputAt tx, outIdx (scriptAddress nextHash) tx) in Constr 1 [Constr 0 [I i, I o, Constr 0 [I (refIdx tx hubRef), I (refIdx tx histRef)]]])
          <> cancelCases s02Params (threadName hHashFab) (some s2AbsentIn)

      -- ---- step_03 ----
      s03Params t = [B nextHash, B (symBytes t)]
      s03Ps = s03Params roles.threadPolicy

      mkS03Tx name inState outState range =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inState))]
          , outputs = [nextOut name (stepDatum (some outState))]
          , signatories = [prover]
          , validRange = range
          }

      mkS03Red opening tx =
        Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), opening]]

      noOpening = Constr 0 []
      retainedOpening p oa = Constr 1 [p, oa]

      faultNonexistent = Constr 0 []
      faultMismatch cInfo aInfo incl = Constr 1 [B (contentHash cInfo), B (contentHash aInfo), I incl]
      faultIneligible incl = Constr 2 [I incl]

      s03AbsentTx =
        mkS03Tx
          (threadName hHashFab)
          s3AbsentOut
          (s4State sqHash hHashFab fabId faultNonexistent)
          (closedRange (hdrEnd + 1) (hdrEnd + 2))

      s03MismatchOut = s4State sqHash hHashDiv authId (faultMismatch divertedInfo authInfo validInclTime)
      s03MismatchTx =
        mkS03Tx
          (threadName hHashDiv)
          s3PresentInlineOut
          s03MismatchOut
          (closedRange (hdrEnd + 1) (hdrEnd + 2))

      (_, _, earlyComm) = mkOrderRefIn evPolicy evAddr authPayload earlyInclTime False
      (_, _, lateComm) = mkOrderRefIn evPolicy evAddr authPayload lateInclTime False
      s03EarlyInelTx =
        mkS03Tx
          (threadName hHashAuth)
          (s3State hHashAuth hdrEnd authId authInfo (Constr 1 [earlyComm]))
          (s4State sqHash hHashAuth authId (faultIneligible earlyInclTime))
          (closedRange (hdrEnd + 1) (hdrEnd + 2))
      s03LateInelTx =
        mkS03Tx
          (threadName hHashAuth)
          (s3State hHashAuth hdrEnd authId authInfo (Constr 1 [lateComm]))
          (s4State sqHash hHashAuth authId (faultIneligible lateInclTime))
          (closedRange (hdrEnd + 1) (hdrEnd + 2))

      s03ExtraWithdrawalCases =
        if isWithdrawal
          then
            let (_, hHashForged, _) = mkBlock authId wdrInfoForgedSig
                (_, hHashReval, _) = mkBlock authId wdrInfoRevalidated
             in [ spendWith
                    s03Ps
                    "step03: forged signature content mismatch"
                    Accept
                    ( mkS03Tx
                        (threadName hHashForged)
                        (s3State hHashForged hdrEnd authId wdrInfoForgedSig (Constr 1 [inlineComm]))
                        (s4State sqHash hHashForged authId (faultMismatch wdrInfoForgedSig authInfo validInclTime))
                        (closedRange (hdrEnd + 1) (hdrEnd + 2))
                    )
                    (mkS03Red (retainedOpening authPayload origAssetsData))
                , spendWith
                    s03Ps
                    "step03: validity-only difference rejected (decision 0007)"
                    Reject
                    ( mkS03Tx
                        (threadName hHashReval)
                        (s3State hHashReval hdrEnd authId wdrInfoRevalidated (Constr 1 [inlineComm]))
                        (s4State sqHash hHashReval authId (faultMismatch wdrInfoRevalidated authInfo validInclTime))
                        (closedRange (hdrEnd + 1) (hdrEnd + 2))
                    )
                    (mkS03Red (retainedOpening authPayload origAssetsData))
                ]
          else []

      s03Cases =
        [ spendWith s03Ps "step03: nonexistent identity" Accept s03AbsentTx (mkS03Red noOpening)
        , spendWith s03Ps "step03: content mismatch (diverted)" Accept s03MismatchTx (mkS03Red (retainedOpening authPayload origAssetsData))
        , spendWith s03Ps "step03: ineligible event (inclusion_time == start_time)" Accept s03EarlyInelTx (mkS03Red (retainedOpening authPayload origAssetsData))
        , spendWith s03Ps "step03: ineligible event (inclusion_time > end_time)" Accept s03LateInelTx (mkS03Red (retainedOpening authPayload origAssetsData))
        , spendWith
            s03Ps
            "step03: catch-up block clocked from block_time"
            Accept
            ( mkS03Tx
                (threadName hHashFab)
                (s3State hHashFab catchUpBlockTime fabId authInfo (Constr 0 []))
                (s4State sqHash hHashFab fabId faultNonexistent)
                (closedRange (s01CatchUpUpper - 1) s01CatchUpUpper)
            )
            (mkS03Red noOpening)
        , spendWith
            s03Ps
            "step03: catch-up capture at maturity fails"
            Reject
            ( let u = catchUpBlockTime + preprodTesting.blockMaturityDurationV1
               in mkS03Tx
                    (threadName hHashFab)
                    (s3State hHashFab catchUpBlockTime fabId authInfo (Constr 0 []))
                    (s4State sqHash hHashFab fabId faultNonexistent)
                    (closedRange (u - 1) u)
            )
            (mkS03Red noOpening)
        , spendWith
            s03Ps
            "step03: exact info match fails"
            Reject
            ( mkS03Tx
                (threadName hHashAuth)
                (s3State hHashAuth hdrEnd authId authInfo (Constr 1 [inlineComm]))
                (s4State sqHash hHashAuth authId (faultMismatch authInfo authInfo validInclTime))
                (closedRange (hdrEnd + 1) (hdrEnd + 2))
            )
            (mkS03Red (retainedOpening authPayload origAssetsData))
        , spendWith
            s03Ps
            "step03: tampered payload bytes fail"
            Reject
            s03MismatchTx
            (mkS03Red (retainedOpening (mkOrderPayload isWithdrawal authId divertedInfo) origAssetsData))
        , spendWith
            s03Ps
            "step03: tampered original_assets fail"
            Reject
            s03MismatchTx
            (mkS03Red (retainedOpening authPayload (Map [(B "", Map [(B "", I 2_000_000)])])))
        , spendWith
            s03Ps
            "step03: wrong commitment kind fails"
            Reject
            ( let badComm = case inlineComm of
                    Constr 0 [p, _, eid, t, ph, ah] -> Constr 0 [p, Constr otherKindTag [], eid, t, ph, ah]
                    _ -> error "comm"
               in mkS03Tx (threadName hHashDiv) (s3State hHashDiv hdrEnd authId divertedInfo (Constr 1 [badComm])) s03MismatchOut (closedRange (hdrEnd + 1) (hdrEnd + 2))
            )
            (mkS03Red (retainedOpening authPayload origAssetsData))
        , spendWith
            s03Ps
            "step03: forged handoff (Observed + NoAuthenticContent) fails"
            Reject
            (mkS03Tx (threadName hHashDiv) s3PresentInlineOut (s4State sqHash hHashDiv authId faultNonexistent) (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (mkS03Red noOpening)
        , spendWith
            s03Ps
            "step03: forged handoff (Absent + RetainedEventData) fails"
            Reject
            s03AbsentTx
            (mkS03Red (retainedOpening authPayload origAssetsData))
        , spendWith
            s03Ps
            "step03: extra field on NoAuthenticContent"
            (ShapeOnly "constructor index 0 selects NoAuthenticContent; extra unread field reaches no output")
            s03AbsentTx
            (mkS03Red (Constr 0 [I 7]))
        , spendWith
            s03Ps
            "step03: extra field on RetainedEventData"
            (ShapeOnly "payload and original_assets are read and checked against commitment; trailing field is unread")
            s03MismatchTx
            (mkS03Red (Constr 1 [authPayload, origAssetsData, I 7]))
        ]
          <> s03ExtraWithdrawalCases
          <> continueCases
            "step03-mismatch"
            s03Ps
            roles.threadPolicy
            (threadName hHashDiv)
            s03MismatchTx
            (\f tx -> let (i, o) = f (inputAt tx, outIdx (scriptAddress nextHash) tx) in Constr 1 [Constr 0 [I i, I o, retainedOpening authPayload origAssetsData]])
          <> cancelCases s03Params (threadName hHashDiv) (some s3PresentInlineOut)

      -- ---- step_04 ----
      s04Params t = [B (symBytes roles.proofPolicy), toData roles.proofAddress, B (symBytes t)]
      s04Ps = s04Params roles.threadPolicy

      mkS04Tx name state hdr blockTime atomicMarker range =
        let sqOut = sqNodeOut sqHash hdr blockTime (some (B name))
            baseTx =
              emptyTx
                { inputs = [threadIn name (stepDatum (some state))]
                , referenceInputs = if atomicMarker then [] else [TxInInfo sqRef sqOut]
                , outputs = proofOut name : [sqOut | atomicMarker]
                , mint = [(roles.threadPolicy, tn name, -1), (roles.proofPolicy, tn name, 1)]
                , validRange = range
                , redeemers =
                    [ (Minting roles.threadPolicy, Constr 1 [B name])
                    , (Minting roles.proofPolicy, I 0)
                    ]
                }
            threadRedIdx = redeemerAt baseTx (Minting roles.threadPolicy)
         in baseTx
              { redeemers =
                  (Minting roles.proofPolicy, Constr 0 [B name, I threadRedIdx])
                    : [r | r <- baseTx.redeemers, fst r /= Minting roles.proofPolicy]
              }

      mkS04Red witness tx =
        Constr
          1
          [ Constr
              0
              [ I (inputAt tx)
              , I (outIdx roles.proofAddress tx)
              , I (redeemerAt tx (Minting roles.proofPolicy))
              , witness
              ]
          ]

      prevWitness tx = Constr 1 [I (refIdx tx sqRef)]
      recOutWitness i = Constr 0 [I i]

      s4NonexState = s4State sqHash hHashFab fabId faultNonexistent
      s4MisState = s4State sqHash hHashDiv authId (faultMismatch divertedInfo authInfo validInclTime)
      s4InelState = s4State sqHash hHashAuth authId (faultIneligible lateInclTime)

      s04NonexTx = mkS04Tx (threadName hHashFab) s4NonexState hdrFab hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2))
      s04MisTx = mkS04Tx (threadName hHashDiv) s4MisState hdrDiv hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2))
      s04InelTx = mkS04Tx (threadName hHashAuth) s4InelState hdrAuth hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2))
      s04AtomicTx = mkS04Tx (threadName hHashFab) s4NonexState hdrFab hdrEnd True (closedRange (hdrEnd + 1) (hdrEnd + 2))

      s04Cases =
        [ spendWith s04Ps "step04: finalize NonexistentIdentity (PreviouslyRecorded)" Accept s04NonexTx (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith s04Ps "step04: finalize NonexistentIdentity (RecordedOutput atomic)" Accept s04AtomicTx (mkS04Red (recOutWitness 1))
        , spendWith s04Ps "step04: finalize MismatchedContent" Accept s04MisTx (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith s04Ps "step04: finalize IneligibleEvent" Accept s04InelTx (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: finalize MismatchedContent with equal hashes fails"
            Reject
            (mkS04Tx (threadName hHashAuth) (s4State sqHash hHashAuth authId (faultMismatch authInfo authInfo validInclTime)) hdrAuth hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: finalize MismatchedContent with stale inclusion_time fails"
            Reject
            (mkS04Tx (threadName hHashDiv) (s4State sqHash hHashDiv authId (faultMismatch divertedInfo authInfo lateInclTime)) hdrDiv hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: finalize IneligibleEvent with eligible inclusion_time fails"
            Reject
            (mkS04Tx (threadName hHashAuth) (s4State sqHash hHashAuth authId (faultIneligible validInclTime)) hdrAuth hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: finalize wrong category prefix fails"
            Reject
            (mkS04Tx (otherCatId <> hHashFab) s4NonexState hdrFab hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: finalize wrong challenged header hash fails"
            Reject
            (mkS04Tx (threadName hHashAuth) s4MisState hdrAuth hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: missing completed-fraud queue marker fails"
            Reject
            s04NonexTx {referenceInputs = []}
            (mkS04Red (Constr 1 [I 0]))
        , spendWith
            s04Ps
            "step04: after merge maturity fails"
            Reject
            ( let d = hdrEnd + preprodTesting.blockMaturityDurationV1
               in mkS04Tx (threadName hHashFab) s4NonexState hdrFab hdrEnd False (closedRange d (d + 1))
            )
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: unbounded validity fails"
            Reject
            (mkS04Tx (threadName hHashFab) s4NonexState hdrFab hdrEnd False always)
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: another state_queue_policy fails"
            Reject
            (mkS04Tx (threadName hHashFab) (s4State otherPolicy hHashFab fabId faultNonexistent) hdrFab hdrEnd False (closedRange (hdrEnd + 1) (hdrEnd + 2)))
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: fraud output used as queue marker fails"
            Reject
            s04NonexTx
            (mkS04Red (recOutWitness 0))
        , spendWith
            s04Ps
            "step04: sibling thread token kept (D2)"
            (AikenDefect "threads of one name spent together are all satisfied by one burn or one continued output, so a thread token leaves the step scripts and can mint a fraud proof (lib/midgard/fraud-proofs/common.ak:474-517, :717, :979; PORT-STATE, Aiken defects)")
            s04NonexTx
              { inputs =
                  TxInInfo (refAt 0x44 2) (TxOut (scriptAddress ownHash) (value 5_000_000 [(roles.threadPolicy, tn (threadName hHashFab), 1)]) (inline (stepDatum (some s4NonexState))) Nothing)
                    : s04NonexTx.inputs
              , outputs = s04NonexTx.outputs <> [walletOut {txOutValue = value 2_000_000 [(roles.threadPolicy, tn (threadName hHashFab), 1)]}]
              , redeemers = (Spending (refAt 0x44 2), I 0) : s04NonexTx.redeemers
              }
            (\tx -> mkS04Red (prevWitness tx) tx)
        , spendWith
            s04Ps
            "step04: extra field in Args"
            (ShapeOnly "all four Args fields are read and checked; trailing extra field is unread and reaches no output")
            s04NonexTx
            (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outIdx roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy)), prevWitness tx, I 9]])
        ]
          <> cancelCases s04Params (threadName hHashFab) (some s4NonexState)

   in testGroup
        famLabel
        [ differentialPort ledger (titlePrefix <> "step_01.main.spend") s01Cases
        , differentialPort ledger (titlePrefix <> "step_01.main.else") (purposeCases s01Ps)
        , differentialPort ledger (titlePrefix <> "step_02.main.spend") s02Cases
        , differentialPort ledger (titlePrefix <> "step_02.main.else") (purposeCases s02Ps)
        , differentialPort ledger (titlePrefix <> "step_03.main.spend") s03Cases
        , differentialPort ledger (titlePrefix <> "step_03.main.else") (purposeCases s03Ps)
        , differentialPort ledger (titlePrefix <> "step_04.main.spend") s04Cases
        , differentialPort ledger (titlePrefix <> "step_04.main.else") (purposeCases s04Ps)
        ]

-- | Split a ByteString into chunks of at most @k@ bytes.
splitBy :: Int -> ByteString -> [ByteString]
splitBy k bs
  | BS.null bs = []
  | otherwise = let (h, t) = BS.splitAt k bs in h : splitBy k t

-- | Deterministic 64-depth Branch MPF neighbors (each 128 B = 4 x 32 B non-null).
mkBranch64Neighbors :: Word8 -> [ByteString]
mkBranch64Neighbors seed =
  [ mconcat [BS.replicate 32 (fromIntegral ((fromIntegral seed + i * 7 + j * 13) `mod` 251 + 1)) | j <- [0 .. 3 :: Int]]
  | i <- [0 .. 63 :: Int]
  ]

-- | Fold 64 Branch steps (skip = 0) from bottom leaf hash up to the 32-byte MPF root.
foldBranch64 :: ByteString -> ByteString -> [ByteString] -> ByteString
foldBranch64 path bottomHash neighs64 =
  foldr step bottomHash (zip [0 .. 63 :: Int] neighs64)
  where
    comb a b = blake256 (a <> b)
    nibbleAt i =
      let b = fromIntegral (BS.index path (i `div` 2)) :: Int
       in if even i then b `div` 16 else b `mod` 16
    side bit x sib = if bit then comb sib x else comb x sib
    merkle16 nib node n128 =
      let s8 = BS.take 32 n128
          s4 = BS.take 32 (BS.drop 32 n128)
          s2 = BS.take 32 (BS.drop 64 n128)
          s1 = BS.drop 96 n128
          pair = side (testBit nib 0) node s1
          four = side (testBit nib 1) pair s2
          eight = side (testBit nib 2) four s4
       in side (testBit nib 3) eight s8
    step (i, n128) below = comb "" (merkle16 (nibbleAt i) below n128)

mkBranch64Root :: ByteString -> ByteString -> [ByteString] -> ByteString
mkBranch64Root keyBytes valBytes neighs64 =
  let path = blake256 keyBytes
      bottomHash = blake256 ("\xff" <> blake256 valBytes)
   in foldBranch64 path bottomHash neighs64

mkBranch64StepChunks :: [ByteString] -> [Data]
mkBranch64StepChunks neighs64 =
  let steps = [Constr 0 [I 0, B n] | n <- neighs64]
      groupsOf _ [] = []
      groupsOf k xs = let (h, t) = splitAt k xs in h : groupsOf k t
   in [Constr 0 [List g] | g <- groupsOf 16 steps]

chunkedVerifyCred :: Credential
chunkedVerifyCred = ScriptCredential (ScriptHash (Builtins.toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

rawRefIn :: TxOutRef -> Data -> TxInInfo
rawRefIn ref d = TxInInfo ref (TxOut retAddr (adaValue 2_000_000) (inline d) Nothing)

-- P0-3 & P0-4 security hardening tests ----------------------------------------

hardeningTests :: TestTree
hardeningTests =
  testGroup
    "P0-3 & P0-4: WithdrawalInfo canonical shape & Arm 1 oversized/64-depth MPF"
    [ testCase "P0-3 (i): Constr 1 [body, bad_sig, Constr 0 []] withdrawal forgery -> empty hash & step_03 convicts" $ do
        let forged = Constr 1 [wdrBodyAuth, wdrSigForged, Constr 0 []]
        assertWdrStep01Hash forged ""
        assertWdrStep01Rejects forged (wdrContentHash (Constr 0 [wdrBodyAuth, wdrSigForged, Constr 0 []]))
        assertWdrStep03ConvictsEmptyHash
    , testCase "P0-3 (ii): Constr 0 [body, sig, Constr 0 [I 0]] validity tampering -> empty hash & rejects normal hash" $ do
        let tampered = Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 0 [I 0]]
        assertWdrStep01Hash tampered ""
        assertWdrStep01Rejects tampered (wdrContentHash wdrInfoAuth)
    , testCase "P0-3 (ii-b): validity edge cases (tag 8, short SpentWithdrawalUtxo, arity 2/4, non-Constr validity, valid SpentWithdrawalUtxo)" $ do
        assertWdrStep01Hash (Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 8 []]) ""
        assertWdrStep01Hash (Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 2 []]) ""
        assertWdrStep01Hash (Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 2 [B (bytes 31 0xaa)]]) ""
        assertWdrStep01Hash (Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 2 [I 0]]) ""
        assertWdrStep01Hash (Constr 0 [wdrBodyAuth, wdrSigAuth, I 0]) ""
        assertWdrStep01Hash (Constr 0 [wdrBodyAuth, wdrSigAuth]) ""
        assertWdrStep01Hash (Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 0 [], I 0]) ""
        -- Valid SpentWithdrawalUtxo (Constr 2 [B 32B]) keeps decision 0007 content hash
        assertWdrStep01Hash (Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 2 [B (bytes 32 0xaa)]]) (wdrContentHash wdrInfoAuth)
    , testCase "P0-3 (iii): I 0 non-Constr withdrawal leaf -> empty hash (total, no crash) & step_03 convicts" $ do
        assertWdrStep01Hash (I 0) ""
        assertWdrStep03ConvictsEmptyHash
    , testCase "P0-4 (iv): 16,385 B oversized fabricated deposit + 64-depth Branch MPF via Arm 1 (mpf_chunked_verify + step_01)" $ do
        let bigDeposit = BS.pack (take 16_385 (cycle [0xde, 0xad, 0xbe, 0xef, 0x42]))
            keyD = depIdAuth
            keyBytes = serialise keyD
            valHash = blake256 bigDeposit
            neighs64 = mkBranch64Neighbors 0x21
            phasRoot = mkBranch64Root keyBytes bigDeposit neighs64
            hdr = mkEventHeader False phasRoot 1
            hHash = blake224 (serialise hdr)
            tName = fabricatedDepositCategoryId <> hHash
            valChunks = splitBy 4000 bigDeposit
            valChunkRefs = [(refAt 0x60 i, B c) | (i, c) <- zip [0 ..] valChunks]
            mpfChunks = mkBranch64StepChunks neighs64
            mpfChunkRefs = [(refAt 0x70 i, ch) | (i, ch) <- zip [0 ..] mpfChunks]
            baseRefs =
              [hubRefIn, TxInInfo sqRef (sqNodeOut sqHash hdr hdrEnd none)]
                <> [rawRefIn r d | (r, d) <- valChunkRefs <> mpfChunkRefs]
            outSt = Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, I hdrEnd, keyD, B ""]
            tx0 =
              emptyTx
                { inputs = [threadIn tName (stepDatum none)]
                , referenceInputs = baseRefs
                , outputs = [nextOut tName (stepDatum (some outSt))]
                , signatories = [prover]
                , validRange = closedRange (hdrEnd + 1) (hdrEnd + 2)
                , withdrawals = [(chunkedVerifyCred, 0)]
                }
            mpfIdxs = [I (refIdx tx0 r) | (r, _) <- mpfChunkRefs]
            valIdxs = [I (refIdx tx0 r) | (r, _) <- valChunkRefs]
            claim = Constr 0 [Constr 0 [], B phasRoot, B keyBytes, B valHash, List mpfIdxs]
            tx = tx0 {redeemers = [(Rewarding chunkedVerifyCred, claim)]}
            red =
              Constr
                1
                [ Constr
                    1
                    [ I (inputAt tx)
                    , I (outIdx (scriptAddress nextHash) tx)
                    , I (refIdx tx hubRef)
                    , I (refIdx tx sqRef)
                    , keyD
                    , Constr 1 [List valIdxs]
                    , Constr 0 [B phasRoot, Constr 1 [Constr 0 [List mpfIdxs]]]
                    ]
                ]
        assertBool ("Arm 1 redeemer " <> show (BS.length (serialise red)) <> " B < 2,000 B") (BS.length (serialise red) < 2000)
        assertAcceptBudget "mpf_chunked_verify.verify.withdraw" [] (rewardingContext tx chunkedVerifyCred)
        assertAcceptBudget
          "fraud_proofs/fabricated_deposit/step_01.main.spend"
          [B nextHash, B (symBytes roles.threadPolicy), B hubHash]
          (spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef)
    , testCase "P0-4 (v): fabricated_withdrawal Arm 1 (16,385 B oversized, 15,000 B RefInlineData + 512 nodes, invalid CBOR, non-canonical CBOR, canonical + 64-depth MPF, negatives)" $ do
        -- 16,385 B (> 16,384 B L1 cap) oversized withdrawal + 64-depth Branch MPF -> ""
        let bigWdr = BS.pack (take 16_385 (cycle [0xca, 0xfe, 0xba, 0xbe, 0x11]))
        runWdrArm1Chunked bigWdr "" True
        -- Valid 512-node / ~15 KB canonical WithdrawalInfo via RefInlineData (Constr 2 [I refIdx]) + 64-depth MPF -> normal content hash
        let bigDatumLeaf = Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 0 []]
            bigInlineBody =
              Constr
                0
                [ Constr 0 [B (bytes 32 0x33), I 0]
                , B (bytes 28 0x44)
                , Map [(B "", Map [(B "", I 2_000_000)])]
                , toData (scriptAddress (bytes 28 0x55))
                , Constr 2 [List (B (BS.replicate 14_000 0xaa) : replicate 512 (I 7))]
                ]
            bigInlineWdr = Constr 0 [bigInlineBody, wdrSigAuth, Constr 0 []]
        runWdrArm1RefInline bigInlineWdr (wdrContentHash bigInlineWdr) True
        runWdrArm1RefInline bigDatumLeaf (wdrContentHash bigDatumLeaf) True
        -- Valid canonical WithdrawalInfo + 64-depth Branch MPF -> normal content hash
        runWdrArm1Chunked (serialise wdrInfoAuth) (wdrContentHash wdrInfoAuth) True
        -- Invalid CBOR (InlineValueBytes + InlineProof) -> ""
        runWdrArm1Inline "\xff\xff" "" True
        -- Non-canonical definite-list CBOR of WithdrawalInfo (d8 79 83 ...) -> ""
        let nonCanonWdr = "\xd8\x79\x83" <> serialise wdrBodyAuth <> serialise wdrSigAuth <> serialise (Constr 0 [])
        runWdrArm1Inline nonCanonWdr "" True
        -- Canonical I 0 via Arm 1 InlineValueBytes -> ""
        runWdrArm1Inline (serialise (I 0)) "" True
        -- Negative: claiming normal hash on non-canonical CBOR -> rejected
        runWdrArm1Inline nonCanonWdr (wdrContentHash wdrInfoAuth) False
    ]
  where
    scriptOf title =
      case Map.lookup title preprodScripts of
        Just s -> s
        Nothing -> error ("missing script: " <> T.unpack title)

    assertAcceptBudget title ps ctx =
      case evaluated (scriptOf title) (ps <> [toData ctx]) of
        (Just _, ExBudget cpu mem) -> do
          assertBool (T.unpack title <> " CPU " <> show (units cpu) <> " >= 10B") (units cpu < 10_000_000_000)
          assertBool (T.unpack title <> " MEM " <> show (units mem) <> " >= 14M") (units mem < 14_000_000)
        (Nothing, _) -> assertFailure ("expected " <> T.unpack title <> " to accept")

    assertRejectScript title ps ctx =
      case evaluated (scriptOf title) (ps <> [toData ctx]) of
        (Nothing, _) -> pure ()
        (Just _, _) -> assertFailure ("expected " <> T.unpack title <> " to reject")

    wdrStep01Params = [B nextHash, B (symBytes roles.threadPolicy), B hubHash]

    mkWdrArm0Ctx leafD expectedHash =
      let phas = singleLeafRoot (serialise wdrIdAuth) (serialise leafD)
          hdr = mkEventHeader True phas 1
          hHash = blake224 (serialise hdr)
          cRoot = countedRoot 0 phas 1
          mem = Constr 0 [Constr 0 [], B cRoot, B phas, I 1, wdrIdAuth, leafD, List []]
          name = fabricatedWithdrawalCategoryId <> hHash
          outSt = Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, I hdrEnd, wdrIdAuth, B expectedHash]
          tx =
            emptyTx
              { inputs = [threadIn name (stepDatum none)]
              , referenceInputs = [hubRefIn, TxInInfo sqRef (sqNodeOut sqHash hdr hdrEnd none)]
              , outputs = [nextOut name (stepDatum (some outSt))]
              , signatories = [prover]
              , validRange = closedRange (hdrEnd + 1) (hdrEnd + 2)
              }
          red = Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), I (refIdx tx hubRef), I (refIdx tx sqRef), mem]]
       in spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef

    assertWdrStep01Hash leafD expectedHash =
      assertAcceptBudget "fraud_proofs/fabricated_withdrawal/step_01.main.spend" wdrStep01Params (mkWdrArm0Ctx leafD expectedHash)

    assertWdrStep01Rejects leafD wrongHash =
      assertRejectScript "fraud_proofs/fabricated_withdrawal/step_01.main.spend" wdrStep01Params (mkWdrArm0Ctx leafD wrongHash)

    assertWdrStep03ConvictsEmptyHash = do
      let authPayload = mkOrderPayload True wdrIdAuth wdrInfoAuth
          (_, _, inlineComm) = mkOrderRefIn wdrPolicy wdrAddr authPayload validInclTime False
          hHash = bytes 28 0xab
          name = fabricatedWithdrawalCategoryId <> hHash
          inSt = Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, I hdrEnd, wdrIdAuth, B "", Constr 1 [inlineComm]]
          fault = Constr 1 [B "", B (wdrContentHash wdrInfoAuth), I validInclTime]
          outSt = Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, wdrIdAuth, fault]
          tx =
            emptyTx
              { inputs = [threadIn name (stepDatum (some inSt))]
              , outputs = [nextOut name (stepDatum (some outSt))]
              , signatories = [prover]
              , validRange = closedRange (hdrEnd + 1) (hdrEnd + 2)
              }
          red = Constr 1 [Constr 0 [I (inputAt tx), I (outIdx (scriptAddress nextHash) tx), Constr 1 [authPayload, origAssetsData]]]
          ps = [B nextHash, B (symBytes roles.threadPolicy)]
      assertAcceptBudget
        "fraud_proofs/fabricated_withdrawal/step_03.main.spend"
        ps
        (spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef)

    runWdrArm1Chunked rawBytes expectedHash shouldAccept = do
      let keyD = wdrIdAuth
          keyBytes = serialise keyD
          valHash = blake256 rawBytes
          neighs64 = mkBranch64Neighbors 0x37
          phasRoot = mkBranch64Root keyBytes rawBytes neighs64
          hdr = mkEventHeader True phasRoot 1
          hHash = blake224 (serialise hdr)
          tName = fabricatedWithdrawalCategoryId <> hHash
          valChunks = splitBy 4000 rawBytes
          valChunkRefs = [(refAt 0x62 i, B c) | (i, c) <- zip [0 ..] valChunks]
          mpfChunks = mkBranch64StepChunks neighs64
          mpfChunkRefs = [(refAt 0x72 i, ch) | (i, ch) <- zip [0 ..] mpfChunks]
          baseRefs =
            [hubRefIn, TxInInfo sqRef (sqNodeOut sqHash hdr hdrEnd none)]
              <> [rawRefIn r d | (r, d) <- valChunkRefs <> mpfChunkRefs]
          outSt = Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, I hdrEnd, keyD, B expectedHash]
          tx0 =
            emptyTx
              { inputs = [threadIn tName (stepDatum none)]
              , referenceInputs = baseRefs
              , outputs = [nextOut tName (stepDatum (some outSt))]
              , signatories = [prover]
              , validRange = closedRange (hdrEnd + 1) (hdrEnd + 2)
              , withdrawals = [(chunkedVerifyCred, 0)]
              }
          mpfIdxs = [I (refIdx tx0 r) | (r, _) <- mpfChunkRefs]
          valIdxs = [I (refIdx tx0 r) | (r, _) <- valChunkRefs]
          claim = Constr 0 [Constr 0 [], B phasRoot, B keyBytes, B valHash, List mpfIdxs]
          tx = tx0 {redeemers = [(Rewarding chunkedVerifyCred, claim)]}
          red =
            Constr
              1
              [ Constr
                  1
                  [ I (inputAt tx)
                  , I (outIdx (scriptAddress nextHash) tx)
                  , I (refIdx tx hubRef)
                  , I (refIdx tx sqRef)
                  , keyD
                  , Constr 1 [List valIdxs]
                  , Constr 0 [B phasRoot, Constr 1 [Constr 0 [List mpfIdxs]]]
                  ]
              ]
          ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      assertAcceptBudget "mpf_chunked_verify.verify.withdraw" [] (rewardingContext tx chunkedVerifyCred)
      if shouldAccept
        then assertAcceptBudget "fraud_proofs/fabricated_withdrawal/step_01.main.spend" wdrStep01Params ctx
        else assertRejectScript "fraud_proofs/fabricated_withdrawal/step_01.main.spend" wdrStep01Params ctx

    runWdrArm1RefInline valData expectedHash shouldAccept = do
      let keyD = wdrIdAuth
          keyBytes = serialise keyD
          rawBytes = serialise valData
          valHash = blake256 rawBytes
          neighs64 = mkBranch64Neighbors 0x39
          phasRoot = mkBranch64Root keyBytes rawBytes neighs64
          hdr = mkEventHeader True phasRoot 1
          hHash = blake224 (serialise hdr)
          tName = fabricatedWithdrawalCategoryId <> hHash
          dataRef = refAt 0x65 0
          mpfChunks = mkBranch64StepChunks neighs64
          mpfChunkRefs = [(refAt 0x75 i, ch) | (i, ch) <- zip [0 ..] mpfChunks]
          baseRefs =
            [hubRefIn, TxInInfo sqRef (sqNodeOut sqHash hdr hdrEnd none), rawRefIn dataRef valData]
              <> [rawRefIn r d | (r, d) <- mpfChunkRefs]
          outSt = Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, I hdrEnd, keyD, B expectedHash]
          tx0 =
            emptyTx
              { inputs = [threadIn tName (stepDatum none)]
              , referenceInputs = baseRefs
              , outputs = [nextOut tName (stepDatum (some outSt))]
              , signatories = [prover]
              , validRange = closedRange (hdrEnd + 1) (hdrEnd + 2)
              , withdrawals = [(chunkedVerifyCred, 0)]
              }
          mpfIdxs = [I (refIdx tx0 r) | (r, _) <- mpfChunkRefs]
          claim = Constr 0 [Constr 0 [], B phasRoot, B keyBytes, B valHash, List mpfIdxs]
          tx = tx0 {redeemers = [(Rewarding chunkedVerifyCred, claim)]}
          red =
            Constr
              1
              [ Constr
                  1
                  [ I (inputAt tx)
                  , I (outIdx (scriptAddress nextHash) tx)
                  , I (refIdx tx hubRef)
                  , I (refIdx tx sqRef)
                  , keyD
                  , Constr 2 [I (refIdx tx0 dataRef)]
                  , Constr 0 [B phasRoot, Constr 1 [Constr 0 [List mpfIdxs]]]
                  ]
              ]
          ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      assertAcceptBudget "mpf_chunked_verify.verify.withdraw" [] (rewardingContext tx chunkedVerifyCred)
      if shouldAccept
        then assertAcceptBudget "fraud_proofs/fabricated_withdrawal/step_01.main.spend" wdrStep01Params ctx
        else assertRejectScript "fraud_proofs/fabricated_withdrawal/step_01.main.spend" wdrStep01Params ctx

    runWdrArm1Inline rawBytes expectedHash shouldAccept = do
      let keyD = wdrIdAuth
          keyBytes = serialise keyD
          phasRoot = singleLeafRoot keyBytes rawBytes
          hdr = mkEventHeader True phasRoot 1
          hHash = blake224 (serialise hdr)
          tName = fabricatedWithdrawalCategoryId <> hHash
          outSt = Constr 0 [B sqHash, B hHash, I hdrStart, I hdrEnd, I hdrEnd, keyD, B expectedHash]
          tx =
            emptyTx
              { inputs = [threadIn tName (stepDatum none)]
              , referenceInputs = [hubRefIn, TxInInfo sqRef (sqNodeOut sqHash hdr hdrEnd none)]
              , outputs = [nextOut tName (stepDatum (some outSt))]
              , signatories = [prover]
              , validRange = closedRange (hdrEnd + 1) (hdrEnd + 2)
              }
          red =
            Constr
              1
              [ Constr
                  1
                  [ I (inputAt tx)
                  , I (outIdx (scriptAddress nextHash) tx)
                  , I (refIdx tx hubRef)
                  , I (refIdx tx sqRef)
                  , keyD
                  , Constr 0 [B rawBytes]
                  , Constr 0 [B phasRoot, Constr 0 [List []]]
                  ]
              ]
          ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      if shouldAccept
        then assertAcceptBudget "fraud_proofs/fabricated_withdrawal/step_01.main.spend" wdrStep01Params ctx
        else assertRejectScript "fraud_proofs/fabricated_withdrawal/step_01.main.spend" wdrStep01Params ctx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fabricated deposit and withdrawal (P056, P057)"
    [ familyTests ledger False
    , familyTests ledger True
    , hardeningTests
    ]
