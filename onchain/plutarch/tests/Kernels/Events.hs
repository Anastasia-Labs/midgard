module Kernels.Events (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.Lib.Context (pinput, poutput, txReferenceInputs)
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pfieldsN, pnonEmpty)
import Midgard.Lib.EventHistory (
  maxProtectionTime,
  pauthenticateLinkWith,
  pauthenticatedAbsence,
  pcaptureRefs,
  pcaptureOpenWith,
  pcapturePayloadWith,
  pcapturePermitted,
  pcapturedAfterCoverage,
  peligible,
  pmatchesKind,
  popens,
  porderAssets,
  ppayloadId,
  pwithdrawalInfoMatches,
 )
import Midgard.Lib.MintOrder (pmintAssetIsValid, pmintPolicyIsValid)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptHash (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  Value,
  dataToBuiltinData,
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), adaValue, value)

-- Plutarch probe encoding helpers ---------------------------------------------

boolD :: Term s PBool -> Term s PData
boolD b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

asBool :: Term s PData -> Term s PBool
asBool d = pconstr d $ \tag _ -> pcaseInt tag [pconstant False, pconstant True]

firstRefOutput :: Term s (PBuiltinList PData) -> Term s PData
firstRefOutput txFields =
  pnonEmpty (pasList # pat txReferenceInputs txFields) $ \inp _ ->
    pinput inp $ \_ out -> out

firstRefValue :: Term s (PBuiltinList PData) -> Term s PData
firstRefValue txFields =
  poutput (firstRefOutput txFields) $ \_ val _ _ -> val

-- Independent Haskell models and fixtures -------------------------------------

env :: Env
env = preprodTesting

bytes :: Int -> Word8 -> ByteString
bytes = BS.replicate

policyBs, otherPolicyBs, retentionBs, ownerBs, strangerBs :: ByteString
policyBs = bytes 28 0x11
otherPolicyBs = bytes 28 0x22
retentionBs = bytes 28 0x25
ownerBs = bytes 28 0x33
strangerBs = bytes 28 0x34

policyCs, otherPolicyCs, lowPolicyCs, highPolicyCs :: CurrencySymbol
policyCs = CurrencySymbol (toBuiltin policyBs)
otherPolicyCs = CurrencySymbol (toBuiltin otherPolicyBs)
lowPolicyCs = CurrencySymbol (toBuiltin (bytes 28 0x05))
highPolicyCs = CurrencySymbol (toBuiltin (bytes 28 0x44))

keyZero, keyMid, keyMax, keyOther :: ByteString
keyZero = bytes 32 0x00
keyMid = bytes 32 0x80
keyMax = bytes 32 0xff
keyOther = bytes 32 0x55

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (toBuiltin (bytes 32 w)))

nonceRef, altNonceRef :: TxOutRef
nonceRef = refAt 0x44 0
altNonceRef = refAt 0x44 1

hCbor :: Data -> ByteString
hCbor = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

hBlake2b256 :: ByteString -> ByteString
hBlake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . toBuiltin

hOutRefToNonce :: TxOutRef -> ByteString
hOutRefToNonce = hBlake2b256 . hCbor . toData

nonceKey :: ByteString
nonceKey = hOutRefToNonce nonceRef

hBool :: Bool -> Data
hBool True = Constr 1 []
hBool False = Constr 0 []

hOption :: Maybe Data -> Data
hOption Nothing = Constr 1 []
hOption (Just d) = Constr 0 [d]

scriptAddr :: ByteString -> Address
scriptAddr h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

keyAddr :: ByteString -> Address
keyAddr h = Address (PubKeyCredential (PubKeyHash (toBuiltin h))) Nothing

listAddr, otherListAddr, retentionAddr, ownerAddr :: Address
listAddr = scriptAddr policyBs
otherListAddr = scriptAddr otherPolicyBs
retentionAddr = scriptAddr retentionBs
ownerAddr = keyAddr ownerBs

-- Data constructors for event-history types -----------------------------------

rootPosD :: Data
rootPosD = Constr 0 []

keyPosD :: ByteString -> Data
keyPosD k = Constr 1 [B k]

linkD :: Data -> Maybe ByteString -> Integer -> Data -> Data
linkD pos mNext prot payload = Constr 0 [pos, hOption (B <$> mNext), I prot, payload]

rootContentD :: Data
rootContentD = Constr 0 []

fillerContentD :: ByteString -> Data
fillerContentD rk = Constr 1 [B rk]

orderContentD :: Data -> Data
orderContentD facts = Constr 2 [facts]

depositKindD, withdrawalKindD :: Data
depositKindD = Constr 0 []
withdrawalKindD = Constr 1 []

inlineLocD :: Data -> Data
inlineLocD p = Constr 0 [p]

externalLocD :: ByteString -> Data
externalLocD h = Constr 1 [B h]

factsD :: TxOutRef -> Integer -> Data -> Integer -> ByteString -> Data
factsD evId incl loc structLove rk =
  Constr 0 [toData evId, I incl, loc, I structLove, B rk]

depositPayloadFor :: TxOutRef -> Integer -> Data
depositPayloadFor evId netId = Constr 0 [depositFor evId netId]

depositFor :: TxOutRef -> Integer -> Data
depositFor evId netId = Constr 0 [toData evId, Constr 0 [toData ownerAddr, I netId, Constr 1 []]]

depositPayloadD :: Data
depositPayloadD = depositPayloadFor nonceRef 0

altDepositPayloadD :: Data
altDepositPayloadD = depositPayloadFor nonceRef 1

withdrawalBodyFor :: TxOutRef -> Integer -> Data
withdrawalBodyFor l2Ref adaAmt =
  Constr
    0
    [ toData l2Ref
    , B ownerBs
    , Map [(B "", Map [(B "", I adaAmt)])]
    , toData ownerAddr
    , Constr 0 [] -- NoDatum
    ]

sigA, sigB :: Data
sigA = List [B (bytes 32 0x55), B (bytes 64 0x66)]
sigB = List [B (bytes 32 0x00), B (bytes 64 0x01)]

withdrawalInfoFor :: Data -> Data -> Integer -> Data
withdrawalInfoFor body sig validityTag = Constr 0 [body, sig, Constr validityTag []]

withdrawalPayloadFor :: TxOutRef -> Integer -> Data
withdrawalPayloadFor evId validityTag =
  Constr
    1
    [ Constr 0 [toData evId, withdrawalInfoFor (withdrawalBodyFor nonceRef 20_000_000) sigA validityTag]
    , toData ownerAddr
    , Constr 0 []
    ]

withdrawalPayloadD :: Data
withdrawalPayloadD = withdrawalPayloadFor nonceRef 0

classifiedWithdrawalPayloadD :: Data
classifiedWithdrawalPayloadD = withdrawalPayloadFor nonceRef 5

depositInclusionTime :: Integer
depositInclusionTime = 400 + env.eventWaitDuration

depositFactsInlineD :: Data
depositFactsInlineD =
  factsD nonceRef depositInclusionTime (inlineLocD depositPayloadD) 3_000_000 ownerBs

withdrawalFactsInlineD :: Data
withdrawalFactsInlineD =
  factsD nonceRef depositInclusionTime (inlineLocD withdrawalPayloadD) 0 ownerBs

eventDataFor :: ByteString -> Data -> Credential -> Data
eventDataFor k payload cred = Constr 0 [B k, payload, toData cred]

storedEventDataD :: Data
storedEventDataD = eventDataFor nonceKey depositPayloadD (PubKeyCredential (PubKeyHash (toBuiltin ownerBs)))

storedEventDataHash :: ByteString
storedEventDataHash = hBlake2b256 (hCbor storedEventDataD)

depositFactsExternalD :: Data
depositFactsExternalD =
  factsD nonceRef depositInclusionTime (externalLocD storedEventDataHash) 3_000_000 ownerBs

hCommitment :: ByteString -> Data -> Data -> Data -> Data -> Data
hCommitment pol kind facts payload origAssets =
  case facts of
    Constr 0 (evId : incl : _) ->
      Constr
        0
        [ B pol
        , kind
        , evId
        , incl
        , B (hBlake2b256 (hCbor payload))
        , B (hBlake2b256 (hCbor origAssets))
        ]
    _ -> error "hCommitment: bad facts"

-- Reference TxOut / TxInInfo builders -----------------------------------------

inlineOut :: Address -> Value -> Data -> TxOut
inlineOut addr val dat =
  TxOut
    { txOutAddress = addr
    , txOutValue = val
    , txOutDatum = OutputDatum (Datum (dataToBuiltinData dat))
    , txOutReferenceScript = Nothing
    }

nodeOutput :: Data -> Maybe ByteString -> Integer -> Data -> Value -> TxOut
nodeOutput pos mNext prot payload val =
  inlineOut listAddr val (linkD pos mNext prot payload)

authValue :: Integer -> ByteString -> [(CurrencySymbol, TokenName, Integer)] -> Value
authValue lovelace tokName extra =
  value lovelace ((policyCs, TokenName (toBuiltin tokName), 1) : extra)

orderNodeTxOut :: Data -> Maybe ByteString -> Integer -> Value -> TxOut
orderNodeTxOut facts mNext prot =
  nodeOutput (keyPosD nonceKey) mNext prot (orderContentD facts)

depositOrderOut :: TxOut
depositOrderOut =
  orderNodeTxOut depositFactsInlineD Nothing 600 (authValue 10_000_000 nonceKey [])

depositOrderWithAssetOut :: TxOut
depositOrderWithAssetOut =
  orderNodeTxOut
    depositFactsInlineD
    Nothing
    600
    (authValue 10_000_000 nonceKey [(otherPolicyCs, TokenName "\x01\x02\x03", 27)])

depositOrderExternalOut :: TxOut
depositOrderExternalOut =
  orderNodeTxOut depositFactsExternalD Nothing 600 (authValue 10_000_000 nonceKey [])

withdrawalOrderOut :: TxOut
withdrawalOrderOut =
  orderNodeTxOut withdrawalFactsInlineD Nothing 600 (authValue 10_000_000 nonceKey [])

retainedInput :: Integer -> Data -> TxInInfo
retainedInput idx evDat =
  TxInInfo (refAt 0x70 idx) (inlineOut retentionAddr (adaValue 5_000_000) evDat)

walletOutput :: TxOut
walletOutput =
  TxOut
    { txOutAddress = ownerAddr
    , txOutValue = adaValue 5_000_000
    , txOutDatum = NoOutputDatum
    , txOutReferenceScript = Nothing
    }

withRefOut :: TxOut -> Tx -> Tx
withRefOut out tx = tx {referenceInputs = [TxInInfo (refAt 0x10 0) out]}

withRefs :: [TxInInfo] -> Tx -> Tx
withRefs rs tx = tx {referenceInputs = rs}

-- Independent reference models for pure functions -----------------------------

hMintPolicyIsValid :: Bool -> ByteString -> ByteString -> Integer -> Bool
hMintPolicyIsValid first prev pol cnt =
  BS.length pol == 28 && cnt > 0 && (first || prev < pol)

hMintAssetIsValid :: Bool -> ByteString -> ByteString -> Integer -> Bool
hMintAssetIsValid first prev name qty =
  BS.length name <= 32 && qty /= 0 && (first || prev < name)

hEligible :: Integer -> Integer -> Integer -> Bool
hEligible incl start end = start >= 0 && start < end && start < incl && incl <= end

hCapturedAfterCoverage :: Integer -> Integer -> Integer -> Bool
hCapturedAfterCoverage hEnd lo hi = hEnd >= 0 && hEnd < lo && lo <= hi

hCapturePermitted :: Integer -> Integer -> Integer -> Integer -> Bool
hCapturePermitted hEnd bTime lo hi =
  hCapturedAfterCoverage hEnd lo hi && hi < bTime + env.blockMaturityDurationV1

-- Test suite ------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K055-events (event-history + mint-order)"
    [ mintOrderTests ledger
    , horizonTests ledger
    , orderingTests ledger
    , nodeRoleTests ledger
    , fundingTests ledger
    , orderFactsTests ledger
    ]

-- mint_order -----------------------------------------------------------------

mintOrderTests :: Ledger -> TestTree
mintOrderTests ledger =
  testGroup
    "mint_order"
    [ probe
        ledger
        "mint_order_v1.mint_policy_is_valid.mint"
        ( plam $ \args ->
            pfieldsN 4 args $ \case
              [firstD, prevD, polD, cntD] -> \_ ->
                boolD (pmintPolicyIsValid # asBool firstD # (pasByteStr # prevD) # (pasByteStr # polD) # (pasInt # cntD))
              _ -> \_ -> perror
        )
        [ mpCase "cost: first valid 28B policy" True (bytes 28 0xff) policyBs 1
        , mpCase "cost: ascending policy" False policyBs otherPolicyBs 3
        , mpCase "first ignores unsorted prev" True otherPolicyBs policyBs 2
        , mpCase "first ignores short prev" True "x" policyBs 1
        , mpCase "equal policy rejects when not first" False policyBs policyBs 1
        , mpCase "descending policy rejects" False otherPolicyBs policyBs 1
        , mpCase "short 27B policy rejects" True "" (bytes 27 0x11) 1
        , mpCase "long 29B policy rejects" True "" (bytes 29 0x11) 1
        , mpCase "zero asset count rejects" True "" policyBs 0
        , mpCase "negative asset count rejects" True "" policyBs (-1)
        ]
    , probe
        ledger
        "mint_order_v1.mint_asset_is_valid.mint"
        ( plam $ \args ->
            pfieldsN 4 args $ \case
              [firstD, prevD, nameD, qtyD] -> \_ ->
                boolD (pmintAssetIsValid # asBool firstD # (pasByteStr # prevD) # (pasByteStr # nameD) # (pasInt # qtyD))
              _ -> \_ -> perror
        )
        [ maCase "cost: first empty asset name" True "zzz" "" 1
        , maCase "cost: ascending 32B asset name" False "a" (bytes 32 0x62) (-5)
        , maCase "prefix precedes extension" False "abc" "abcd" 10
        , maCase "equal asset name rejects" False "abc" "abc" 1
        , maCase "descending asset name rejects" False "b" "a" 1
        , maCase "33B asset name rejects" True "" (bytes 33 0x61) 1
        , maCase "zero quantity rejects" True "" "tok" 0
        , maCase "negative burn quantity accepts" False "" "tok" (-1)
        ]
    ]
  where
    mpCase name first prev pol cnt =
      ProbeCase name [hBool first, B prev, B pol, I cnt] (Returns (hBool (hMintPolicyIsValid first prev pol cnt)))
    maCase name first prev asset qty =
      ProbeCase name [hBool first, B prev, B asset, I qty] (Returns (hBool (hMintAssetIsValid first prev asset qty)))

-- horizon --------------------------------------------------------------------

horizonTests :: Ledger -> TestTree
horizonTests ledger =
  testGroup
    "horizon"
    [ probe
        ledger
        "event_history_v1.horizon_eligible.mint"
        ( plam $ \args ->
            pfieldsN 3 args $ \case
              [iD, sD, eD] -> \_ -> boolD (peligible # (pasInt # iD) # (pasInt # sD) # (pasInt # eD))
              _ -> \_ -> perror
        )
        [ elCase "cost: strictly inside" 15 10 20
        , elCase "cost: exact end inclusive" 20 10 20
        , elCase "exact start excluded" 10 10 20
        , elCase "one after start" 11 10 20
        , elCase "one past end" 21 10 20
        , elCase "empty interval" 10 10 10
        , elCase "reversed interval" 15 20 10
        , elCase "negative start rejects" 0 (-1) 10
        , elCase "zero start accepts" 1 0 10
        ]
    , probe
        ledger
        "event_history_v1.horizon_captured_after_coverage.mint"
        ( plam $ \args ->
            pfieldsN 3 args $ \case
              [hD, lD, uD] -> \_ -> boolD (pcapturedAfterCoverage # (pasInt # hD) # (pasInt # lD) # (pasInt # uD))
              _ -> \_ -> perror
        )
        [ covCase "cost: after header end" 20 21 22
        , covCase "cost: zero header end" 0 1 1
        , covCase "before header end" 20 19 21
        , covCase "at header end" 20 20 21
        , covCase "reversed bounds" 20 22 21
        , covCase "negative header end" (-1) 21 22
        , covCase "past merge still allowed" 20 (20 + env.blockMaturityDurationV1) (21 + env.blockMaturityDurationV1)
        ]
    , probe
        ledger
        "event_history_v1.horizon_capture_permitted.mint"
        ( plam $ \args ->
            pfieldsN 4 args $ \case
              [hD, bD, lD, uD] -> \_ ->
                boolD (pcapturePermitted env # (pasInt # hD) # (pasInt # bD) # (pasInt # lD) # (pasInt # uD))
              _ -> \_ -> perror
        )
        [ cpCase "cost: normal window" 20 20 21 22
        , cpCase "cost: catch-up block before merge" 20 1000 (1000 + env.blockMaturityDurationV1 - 2) (1000 + env.blockMaturityDurationV1 - 1)
        , cpCase "at header end rejects" 20 20 20 21
        , cpCase "reversed bounds reject" 20 20 22 21
        , cpCase "exact merge boundary rejects" 20 20 (20 + env.blockMaturityDurationV1 - 1) (20 + env.blockMaturityDurationV1)
        , cpCase "one before merge accepts" 20 20 (20 + env.blockMaturityDurationV1 - 2) (20 + env.blockMaturityDurationV1 - 1)
        , cpCase "catch-up exact merge rejects" 20 1000 (1000 + env.blockMaturityDurationV1 - 1) (1000 + env.blockMaturityDurationV1)
        ]
    ]
  where
    elCase n i s e = ProbeCase n [I i, I s, I e] (Returns (hBool (hEligible i s e)))
    covCase n h l u = ProbeCase n [I h, I l, I u] (Returns (hBool (hCapturedAfterCoverage h l u)))
    cpCase n h b l u = ProbeCase n [I h, I b, I l, I u] (Returns (hBool (hCapturePermitted h b l u)))

-- ordering -------------------------------------------------------------------

orderingTests :: Ledger -> TestTree
orderingTests ledger =
  testGroup
    "ordering"
    [ probeWith
        ledger
        "event_history_v1.ordering_authenticate.mint"
        ( ofTransaction $ \txFields args ->
            pfieldsN 2 args $ \case
              [polD, addrD] -> \_ ->
                pauthenticateLinkWith (firstRefOutput txFields) (pasByteStr # polD) addrD (\link _ _ _ _ _ _ -> link)
              _ -> \_ -> perror
        )
        [ let l = linkD rootPosD (Just keyZero) 300 (I 42)
           in (ProbeCase "cost: authentic Root" [B policyBs, toData listAddr] (Returns l), withRefOut (inlineOut listAddr (authValue 3_000_000 "" []) l))
        , let l = linkD (keyPosD keyZero) (Just keyMax) 300 (I 42)
           in (ProbeCase "cost: authentic Key with extra deposit token" [B policyBs, toData listAddr] (Returns l), withRefOut (inlineOut listAddr (authValue 3_000_000 keyZero [(otherPolicyCs, TokenName "x", 5)]) l))
        , let l = linkD (keyPosD keyMax) Nothing 300 (I 42)
           in (ProbeCase "authentic tail Key" [B policyBs, toData listAddr] (Returns l), withRefOut (inlineOut listAddr (authValue 3_000_000 keyMax []) l))
        , (ProbeCase "wrong policy fails" [B otherPolicyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (authValue 3_000_000 "" []) (linkD rootPosD Nothing 300 (I 42))))
        , (ProbeCase "wrong address fails" [B policyBs, toData otherListAddr] Fails, withRefOut (inlineOut listAddr (authValue 3_000_000 "" []) (linkD rootPosD Nothing 300 (I 42))))
        , (ProbeCase "missing auth token fails" [B policyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (adaValue 3_000_000) (linkD rootPosD Nothing 300 (I 42))))
        , (ProbeCase "quantity 2 fails" [B policyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (value 3_000_000 [(policyCs, TokenName (toBuiltin keyMid), 2)]) (linkD (keyPosD keyMid) Nothing 300 (I 42))))
        , (ProbeCase "two tokens under policy fails" [B policyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (value 3_000_000 [(policyCs, TokenName "", 1), (policyCs, TokenName (toBuiltin keyMid), 1)]) (linkD rootPosD Nothing 300 (I 42))))
        , (ProbeCase "Root datum over Key token fails" [B policyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (authValue 3_000_000 keyMid []) (linkD rootPosD Nothing 300 (I 42))))
        , (ProbeCase "Key datum mismatching token fails" [B policyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (authValue 3_000_000 keyMid []) (linkD (keyPosD keyMax) Nothing 300 (I 42))))
        , (ProbeCase "reference script fails" [B policyBs, toData listAddr] Fails, withRefOut ((inlineOut listAddr (authValue 3_000_000 "" []) (linkD rootPosD Nothing 300 (I 42))) {txOutReferenceScript = Just (ScriptHash (toBuiltin otherPolicyBs))}))
        , (ProbeCase "NoDatum fails" [B policyBs, toData listAddr] Fails, withRefOut (TxOut listAddr (authValue 3_000_000 "" []) NoOutputDatum Nothing))
        , (ProbeCase "invalid protection time fails" [B policyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (authValue 3_000_000 "" []) (linkD rootPosD Nothing (maxProtectionTime + 1) (I 42))))
        , (ProbeCase "reversed next fails" [B policyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (authValue 3_000_000 keyMax []) (linkD (keyPosD keyMax) (Just keyZero) 300 (I 42))))
        , (ProbeCase "5-field non-Link datum fails" [B policyBs, toData listAddr] Fails, withRefOut (inlineOut listAddr (authValue 3_000_000 "" []) (Constr 0 [rootPosD, Constr 1 [], I 300, I 42, I 99])))
        ]
    ]

-- node_role ------------------------------------------------------------------

nodeRoleTests :: Ledger -> TestTree
nodeRoleTests ledger =
  probeWith
    ledger
    "event_history_v1.node_role_authenticated_absence.mint"
    ( ofTransaction $ \txFields args ->
        pfieldsN 3 args $ \case
          [polD, addrD, tgtD] -> \_ ->
            boolD (pauthenticatedAbsence # firstRefOutput txFields # (pasByteStr # polD) # addrD # (pasByteStr # tgtD))
          _ -> \_ -> perror
    )
    [ nrCase "cost: empty Root proves absence" rootPosD Nothing rootContentD "" keyMid (Returns (hBool True))
    , nrCase "cost: exact Filler proves absence" (keyPosD keyMid) (Just keyMax) (fillerContentD ownerBs) keyMid keyMid (Returns (hBool True))
    , nrCase "cost: Order predecessor proves gap absence" (keyPosD keyZero) (Just keyMax) (orderContentD (I 42)) keyZero keyMid (Returns (hBool True))
    , nrCase "exact Order returns False" (keyPosD keyMid) Nothing (orderContentD (I 42)) keyMid keyMid (Returns (hBool False))
    , nrCase "Filler in different gap returns False" (keyPosD keyMax) Nothing (fillerContentD ownerBs) keyMax keyMid (Returns (hBool False))
    , nrCase "Root pointing at target returns False" rootPosD (Just keyMid) rootContentD "" keyMid (Returns (hBool False))
    , nrCase "short target on Root returns False" rootPosD Nothing rootContentD "" "\x01" (Returns (hBool False))
    , -- Eager role-invariant checks MUST fail even on the gap branch!
      nrCase "Key claiming RootContent fails (equal)" (keyPosD keyMid) Nothing rootContentD keyMid keyMid Fails
    , nrCase "Key claiming RootContent fails (gap branch)" (keyPosD keyZero) (Just keyMax) rootContentD keyZero keyMid Fails
    , nrCase "Root claiming Order fails (gap branch)" rootPosD Nothing (orderContentD (I 42)) "" keyMid Fails
    , nrCase "Root claiming Filler fails (gap branch)" rootPosD Nothing (fillerContentD ownerBs) "" keyMid Fails
    , nrCase "malformed Content tag 3 fails" rootPosD Nothing (Constr 3 []) "" keyMid Fails
    , nrCase "Filler with Int refund_key fails" (keyPosD keyMid) Nothing (Constr 1 [I 9]) keyMid keyMid Fails
    ]
  where
    nrCase name pos mNext content tokName target want =
      ( ProbeCase name [B policyBs, toData listAddr, B target] want
      , withRefOut (nodeOutput pos mNext 300 content (authValue 3_000_000 tokName []))
      )

-- funding --------------------------------------------------------------------

fundingTests :: Ledger -> TestTree
fundingTests ledger =
  probeWith
    ledger
    "event_history_v1.funding_order_assets.mint"
    ( ofTransaction $ \txFields args ->
        pfieldsN 3 args $ \case
          [polD, keyD, structD] -> \_ ->
            porderAssets # firstRefValue txFields # (pasByteStr # polD) # (pasByteStr # keyD) # (pasInt # structD)
          _ -> \_ -> perror
    )
    [ ( ProbeCase "cost: deposit ADA + native asset minus structural" [B policyBs, B nonceKey, I 3_000_000] (Returns (toData (value 7_000_000 [(otherPolicyCs, TokenName "\x01\x02\x03", 27)])))
      , withRefOut (inlineOut listAddr (authValue 10_000_000 nonceKey [(otherPolicyCs, TokenName "\x01\x02\x03", 27)]) (I 0))
      )
    , ( ProbeCase "cost: withdrawal structural 0 preserves full ADA" [B policyBs, B nonceKey, I 0] (Returns (toData (adaValue 10_000_000)))
      , withRefOut (inlineOut listAddr (authValue 10_000_000 nonceKey []) (I 0))
      )
    , ( ProbeCase "cost: multi-policy before and after list policy" [B policyBs, B nonceKey, I 2_000_000] (Returns (toData (value 5_000_000 [(lowPolicyCs, TokenName "a", 3), (highPolicyCs, TokenName "z", 9)])))
      , withRefOut (inlineOut listAddr (authValue 7_000_000 nonceKey [(lowPolicyCs, TokenName "a", 3), (highPolicyCs, TokenName "z", 9)]) (I 0))
      )
    , ( ProbeCase "structural equals full ADA drops ADA entry (empty Value)" [B policyBs, B nonceKey, I 4_000_000] (Returns (Map []))
      , withRefOut (inlineOut listAddr (authValue 4_000_000 nonceKey []) (I 0))
      )
    , ( ProbeCase "structural equals full ADA keeps other native asset" [B policyBs, B nonceKey, I 4_000_000] (Returns (Map [(B otherPolicyBs, Map [(B "t", I 5)])]))
      , withRefOut (inlineOut listAddr (authValue 4_000_000 nonceKey [(otherPolicyCs, TokenName "t", 5)]) (I 0))
      )
    , ( ProbeCase "negative structural_lovelace fails" [B policyBs, B nonceKey, I (-1)] Fails
      , withRefOut (inlineOut listAddr (authValue 4_000_000 nonceKey []) (I 0))
      )
    , ( ProbeCase "structural_lovelace exceeds actual ADA fails" [B policyBs, B nonceKey, I 4_000_001] Fails
      , withRefOut (inlineOut listAddr (authValue 4_000_000 nonceKey []) (I 0))
      )
    , ( ProbeCase "missing structural token fails" [B policyBs, B nonceKey, I 3_000_000] Fails
      , withRefOut (inlineOut listAddr (adaValue 4_000_000) (I 0))
      )
    , ( ProbeCase "quantity 2 structural token fails" [B policyBs, B nonceKey, I 3_000_000] Fails
      , withRefOut (inlineOut listAddr (value 4_000_000 [(policyCs, TokenName (toBuiltin nonceKey), 2)]) (I 0))
      )
    , ( ProbeCase "two distinct tokens under policy fails" [B policyBs, B nonceKey, I 3_000_000] Fails
      , withRefOut (inlineOut listAddr (value 4_000_000 [(policyCs, TokenName (toBuiltin nonceKey), 1), (policyCs, TokenName (toBuiltin keyMax), 1)]) (I 0))
      )
    ]

-- order_facts ----------------------------------------------------------------

orderFactsTests :: Ledger -> TestTree
orderFactsTests ledger =
  testGroup
    "order_facts"
    [ probe
        ledger
        "event_history_v1.order_facts_payload_id.mint"
        (plam $ \args -> pnonEmpty args $ \p _ -> ppayloadId p)
        [ ProbeCase "cost: DepositPayload id" [depositPayloadD] (Returns (toData nonceRef))
        , ProbeCase "cost: WithdrawalPayload id" [withdrawalPayloadD] (Returns (toData nonceRef))
        ]
    , probe
        ledger
        "event_history_v1.order_facts_matches_kind.mint"
        ( plam $ \args ->
            pfieldsN 2 args $ \case
              [pD, kD] -> \_ -> boolD (pmatchesKind pD kD)
              _ -> \_ -> perror
        )
        [ ProbeCase "cost: DepositPayload matches Deposit" [depositPayloadD, depositKindD] (Returns (hBool True))
        , ProbeCase "cost: WithdrawalPayload matches Withdrawal" [withdrawalPayloadD, withdrawalKindD] (Returns (hBool True))
        , ProbeCase "DepositPayload mismatches Withdrawal" [depositPayloadD, withdrawalKindD] (Returns (hBool False))
        , ProbeCase "WithdrawalPayload mismatches Deposit" [withdrawalPayloadD, depositKindD] (Returns (hBool False))
        ]
    , probe
        ledger
        "event_history_v1.order_facts_withdrawal_info_matches.mint"
        ( plam $ \args ->
            pfieldsN 2 args $ \case
              [pD, cD] -> \_ -> boolD (pwithdrawalInfoMatches # pD # cD)
              _ -> \_ -> perror
        )
        [ ProbeCase "cost: exact match" [withdrawalPayloadD, withdrawalInfoFor (withdrawalBodyFor nonceRef 20_000_000) sigA 0] (Returns (hBool True))
        , ProbeCase "cost: different operator validity still matches" [withdrawalPayloadD, withdrawalInfoFor (withdrawalBodyFor nonceRef 20_000_000) sigA 5] (Returns (hBool True))
        , ProbeCase "different signature returns False" [withdrawalPayloadD, withdrawalInfoFor (withdrawalBodyFor nonceRef 20_000_000) sigB 0] (Returns (hBool False))
        , ProbeCase "different body returns False" [withdrawalPayloadD, withdrawalInfoFor (withdrawalBodyFor nonceRef 19_000_000) sigA 0] (Returns (hBool False))
        , ProbeCase "DepositPayload fails" [depositPayloadD, withdrawalInfoFor (withdrawalBodyFor nonceRef 20_000_000) sigA 0] Fails
        ]
    , probeWith
        ledger
        "event_history_v1.order_facts_capture_payload.mint"
        (ofTransaction (captureTriple pcapturePayloadWith))
        [ ( ProbeCase "cost: inline deposit capture_payload" (capArgs depositKindD nonceRef 1000 15_000 0 Nothing) (Returns (List [depositFactsInlineD, depositPayloadD, toData (txOutValue depositOrderWithAssetOut)]))
          , withRefs [TxInInfo (refAt 0x10 0) depositOrderWithAssetOut]
          )
        , ( ProbeCase "cost: external deposit capture_payload" (capArgs depositKindD nonceRef 1 15_000 0 (Just 1)) (Returns (List [depositFactsExternalD, depositPayloadD, toData (txOutValue depositOrderExternalOut)]))
          , withRefs [TxInInfo (refAt 0x10 0) depositOrderExternalOut, retainedInput 0 storedEventDataD]
          )
        , ( ProbeCase "inline withdrawal capture_payload" (capArgs withdrawalKindD nonceRef 1000 15_000 0 Nothing) (Returns (List [withdrawalFactsInlineD, withdrawalPayloadD, toData (txOutValue withdrawalOrderOut)]))
          , withRefs [TxInInfo (refAt 0x10 0) withdrawalOrderOut]
          )
        , ( ProbeCase "wrong target fails" (capArgs depositKindD altNonceRef 1000 15_000 0 Nothing) Fails
          , withRefs [TxInInfo (refAt 0x10 0) depositOrderOut]
          )
        , ( ProbeCase "wrong kind fails" (capArgs withdrawalKindD nonceRef 1000 15_000 0 Nothing) Fails
          , withRefs [TxInInfo (refAt 0x10 0) depositOrderOut]
          )
        , ( ProbeCase "negative node index fails" (capArgs depositKindD nonceRef 1000 15_000 (-1) Nothing) Fails
          , withRefs [TxInInfo (refAt 0x10 0) depositOrderOut]
          )
        , let twoRefs = withRefs [TxInInfo (refAt 0x10 0) walletOutput, TxInInfo (refAt 0x10 1) depositOrderOut]
           in (ProbeCase "inline payload at limit" (capArgs depositKindD nonceRef exact 15_000 1 Nothing) (Returns (List [depositFactsInlineD, depositPayloadD, toData (txOutValue depositOrderOut)])), twoRefs)
        , (ProbeCase "inline one byte over limit" (capArgs depositKindD nonceRef (exact - 1) 15_000 1 Nothing) Fails, withRefs [TxInInfo (refAt 0x10 0) walletOutput, TxInInfo (refAt 0x10 1) depositOrderOut])
        , (ProbeCase "mis-indexed wallet input" (capArgs depositKindD nonceRef exact 15_000 0 Nothing) Fails, withRefs [TxInInfo (refAt 0x10 0) walletOutput, TxInInfo (refAt 0x10 1) depositOrderOut])
        , (ProbeCase "root instead of order" inlineArgs Fails, withRefOut (nodeOutput rootPosD Nothing 600 rootContentD (authValue 3_000_000 "" [])))
        , (ProbeCase "inline over maximum payload size" (capArgs depositKindD nonceRef 1000 1 0 Nothing) Fails, withRefOut depositOrderOut)
        , (ProbeCase "inline with external index" (capArgs depositKindD nonceRef 1000 15_000 0 (Just 1)) Fails, withRefOut depositOrderOut)
        , (ProbeCase "external without index" (capArgs depositKindD nonceRef 1 15_000 0 Nothing) Fails, withRefOut depositOrderExternalOut)
        , (ProbeCase "external missing reference" externalArgs Fails, withRefOut depositOrderExternalOut)
        , (ProbeCase "external over maximum payload size" (capArgs depositKindD nonceRef 1 10 0 (Just 1)) Fails, externalRefs depositFactsExternalD (retainedInput 0 storedEventDataD))
        , (ProbeCase "mismatched inline payload id" inlineArgs Fails, withRefOut (orderOut (facts (inlineLocD (depositPayloadFor altNonceRef 0)))))
        , let out = nodeOutput (keyPosD keyOther) Nothing 600 (orderContentD depositFactsInlineD) (authValue 10_000_000 keyOther [])
           in (ProbeCase "event id does not match node key" inlineArgs Fails, withRefOut out)
        , (ProbeCase "non-Facts payload" inlineArgs Fails, withRefOut (orderOut (I 42)))
        , (ProbeCase "filler instead of order" inlineArgs Fails, withRefOut (nodeOutput (keyPosD nonceKey) Nothing 600 (fillerContentD ownerBs) (authValue 3_000_000 nonceKey [])))
        , let ev = eventDataFor nonceKey depositPayloadD (ScriptCredential (ScriptHash (toBuiltin ownerBs)))
              f = retainedFacts ev
           in ( ProbeCase "script reclaim credential" externalArgs (Returns (List [f, depositPayloadD, toData (txOutValue (orderOut f))]))
              , externalRefs f (retainedInput 0 ev)
              )
        , let out = inlineOut retentionAddr (adaValue 5_000_000) storedEventDataD
           in (ProbeCase "retained data with reference script" externalArgs Fails, externalRefs depositFactsExternalD (TxInInfo (refAt 0x70 0) (out {txOutReferenceScript = Just (ScriptHash (toBuiltin otherPolicyBs))})))
        , let out = inlineOut (scriptAddr strangerBs) (adaValue 5_000_000) storedEventDataD
           in (ProbeCase "wrong retention address" externalArgs Fails, externalRefs depositFactsExternalD (TxInInfo (refAt 0x70 0) out))
        , let ev = eventDataFor nonceKey depositPayloadD (PubKeyCredential (PubKeyHash (toBuiltin strangerBs)))
           in (ProbeCase "altered reclaim credential" externalArgs Fails, externalRefs depositFactsExternalD (retainedInput 0 ev))
        , invalidRetained "wrong event key with matching hash" (eventDataFor keyOther depositPayloadD owner)
        , invalidRetained "invalid reclaim credential tag" (Constr 0 [B nonceKey, depositPayloadD, Constr 2 [B ownerBs]])
        , let ev = eventDataFor nonceKey altDepositPayloadD owner
           in (ProbeCase "altered retained payload" externalArgs Fails, externalRefs depositFactsExternalD (retainedInput 0 ev))
        , invalidRetained "extra field on external payload" (eventDataFor nonceKey (Constr 0 [depositFor nonceRef 0, I 42]) owner)
        ]
    , probeWith
        ledger
        "event_history_v1.order_facts_capture_open.mint"
        (ofTransaction (captureTriple pcaptureOpenWith))
        [ let origVal = toData (value 7_000_000 [(otherPolicyCs, TokenName "\x01\x02\x03", 27)])
              comm = hCommitment policyBs depositKindD depositFactsInlineD depositPayloadD origVal
           in ( ProbeCase "cost: inline deposit capture_open" (capArgs depositKindD nonceRef 1000 15_000 0 Nothing) (Returns (List [comm, depositPayloadD, origVal]))
              , withRefs [TxInInfo (refAt 0x10 0) depositOrderWithAssetOut]
              )
        , let origVal = toData (adaValue 7_000_000)
              comm = hCommitment policyBs depositKindD depositFactsExternalD depositPayloadD origVal
           in ( ProbeCase "cost: external deposit capture_open" (capArgs depositKindD nonceRef 1 15_000 0 (Just 1)) (Returns (List [comm, depositPayloadD, origVal]))
              , withRefs [TxInInfo (refAt 0x10 0) depositOrderExternalOut, retainedInput 0 storedEventDataD]
              )
        , let origVal = toData (adaValue 10_000_000)
              comm = hCommitment policyBs withdrawalKindD withdrawalFactsInlineD withdrawalPayloadD origVal
           in ( ProbeCase "inline withdrawal capture_open" (capArgs withdrawalKindD nonceRef 1000 15_000 0 Nothing) (Returns (List [comm, withdrawalPayloadD, origVal]))
              , withRefs [TxInInfo (refAt 0x10 0) withdrawalOrderOut]
              )
        , ( ProbeCase "structural lovelace exceeds locked ADA fails" (capArgs depositKindD nonceRef 1000 15_000 0 Nothing) Fails
          , withRefs [TxInInfo (refAt 0x10 0) (orderNodeTxOut depositFactsInlineD Nothing 600 (authValue 2_000_000 nonceKey []))]
          )
        ]
    , probeWith
        ledger
        "event_history_v1.order_facts_capture.mint"
        ( ofTransaction $ \txFields args ->
            pfieldsN 9 args $ \case
              [polD, listAddrD, retAddrD, kindD, tgtD, inLimD, maxBD, nodeIdxD, extIdxD] -> \_ ->
                pcaptureRefs
                  # (pasList # pat txReferenceInputs txFields)
                  # (pasByteStr # polD)
                  # listAddrD
                  # retAddrD
                  # kindD
                  # tgtD
                  # (pasInt # inLimD)
                  # (pasInt # maxBD)
                  # (pasInt # nodeIdxD)
                  # extIdxD
              _ -> \_ -> perror
        )
        [ let expected = hCommitment policyBs depositKindD depositFactsInlineD depositPayloadD (toData (adaValue 7_000_000))
           in ( ProbeCase "cost: initial deposit capture" (capArgs depositKindD nonceRef 1000 15_000 0 Nothing) (Returns expected)
              , withRefs [TxInInfo (refAt 0x10 3) depositOrderOut]
              )
        , let expected = hCommitment policyBs depositKindD depositFactsInlineD depositPayloadD (toData (adaValue 7_000_000))
              continued = orderNodeTxOut depositFactsInlineD (Just keyMax) 60_700 (authValue 10_000_000 nonceKey [])
           in ( ProbeCase "cost: pointer continuation gives identical commitment" (capArgs depositKindD nonceRef 1000 15_000 0 Nothing) (Returns expected)
              , withRefs [TxInInfo (refAt 0x10 4) continued]
              )
        , ( ProbeCase "wrong kind fails" (capArgs withdrawalKindD nonceRef 1000 15_000 0 Nothing) Fails
          , withRefs [TxInInfo (refAt 0x10 3) depositOrderOut]
          )
        ]
    , probe
        ledger
        "event_history_v1.order_facts_opens.mint"
        ( plam $ \args ->
            pfieldsN 3 args $ \case
              [rD, pD, aD] -> \_ -> boolD (popens # rD # pD # aD)
              _ -> \_ -> perror
        )
        [ let orig = toData (adaValue 7_000_000)
              comm = hCommitment policyBs depositKindD depositFactsInlineD depositPayloadD orig
           in ProbeCase "cost: matching deposit opening" [comm, depositPayloadD, orig] (Returns (hBool True))
        , let orig = toData (adaValue 10_000_000)
              comm = hCommitment policyBs withdrawalKindD withdrawalFactsInlineD withdrawalPayloadD orig
           in ProbeCase "cost: matching withdrawal opening" [comm, withdrawalPayloadD, orig] (Returns (hBool True))
        , let orig = toData (adaValue 7_000_000)
              comm = hCommitment policyBs depositKindD depositFactsInlineD depositPayloadD orig
           in ProbeCase "modified original_assets returns False" [comm, depositPayloadD, toData (adaValue 7_000_001)] (Returns (hBool False))
        , let orig = toData (adaValue 7_000_000)
              comm = hCommitment policyBs depositKindD depositFactsInlineD depositPayloadD orig
           in ProbeCase "substituted deposit payload returns False" [comm, altDepositPayloadD, orig] (Returns (hBool False))
        , let orig = toData (adaValue 10_000_000)
              comm = hCommitment policyBs withdrawalKindD withdrawalFactsInlineD withdrawalPayloadD orig
           in ProbeCase "classified withdrawal payload returns False" [comm, classifiedWithdrawalPayloadD, orig] (Returns (hBool False))
        , let orig = toData (adaValue 7_000_000)
              comm = hCommitment policyBs withdrawalKindD depositFactsInlineD depositPayloadD orig
           in ProbeCase "mismatched kind returns False" [comm, depositPayloadD, orig] (Returns (hBool False))
        ]
    ]
  where
    captureTriple capture txFields args =
      pfieldsN 9 args $ \case
        [polD, listAddrD, retAddrD, kindD, tgtD, inLimD, maxBD, nodeIdxD, extIdxD] -> \_ ->
          capture
            txFields
            (pasByteStr # polD)
            listAddrD
            retAddrD
            kindD
            tgtD
            (pasInt # inLimD)
            (pasInt # maxBD)
            (pasInt # nodeIdxD)
            extIdxD
            (\a b c -> plistData # (pconsBuiltin # a # (pconsBuiltin # b # (pconsBuiltin # c # pcon PNil))))
        _ -> \_ -> perror

    owner = PubKeyCredential (PubKeyHash (toBuiltin ownerBs))
    exact = fromIntegral (BS.length (hCbor depositPayloadD))
    inlineArgs = capArgs depositKindD nonceRef 1000 15_000 0 Nothing
    externalArgs = capArgs depositKindD nonceRef 1 15_000 0 (Just 1)
    facts loc = factsD nonceRef depositInclusionTime loc 3_000_000 ownerBs
    retainedFacts ev = facts (externalLocD (hBlake2b256 (hCbor ev)))
    orderOut f = orderNodeTxOut f Nothing 600 (authValue 10_000_000 nonceKey [])
    externalRefs f ref = withRefs [TxInInfo (refAt 0x10 0) (orderOut f), ref]
    invalidRetained label ev = (ProbeCase label externalArgs Fails, externalRefs (retainedFacts ev) (retainedInput 0 ev))

    capArgs kind tgt inLim maxB nodeIdx mExt =
      [ B policyBs
      , toData listAddr
      , toData retentionAddr
      , kind
      , toData tgt
      , I inLim
      , I maxB
      , I nodeIdx
      , hOption (I <$> mExt)
      ]
