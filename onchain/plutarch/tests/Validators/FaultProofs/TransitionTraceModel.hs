{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Shared independent fixtures for the 25 @fraud_proofs/transition_trace@
validators (headers, single-leaf and two-leaf MPF roots/proofs, hub/state-queue/
event-history/tx-order references, proof-carriage chunks, yield states/args,
and canonical output scan/value/summary/descriptor fixtures).
-}
module Validators.FaultProofs.TransitionTraceModel (
  -- * Primitives & constants
  blake256,
  blake224,
  serialise,
  bytes,
  hash28,
  h32,
  cs,
  tn,
  scriptAddress,
  emptyRoot,
  nullRoot,
  singleLeafRoot,
  countedRoot,
  outrefKey,
  outrefD,
  vkAddrD,
  closedRange,

  -- * Roles & references
  ttRoles,
  ownHash,
  dispatcherHash,
  descVerHash,
  sumVerHash,
  authPolicy,
  hubHash,
  sqHash,
  depPolicy,
  wdrPolicy,
  txOrderPolicy,
  retHash,
  retAddr,
  depAddr,
  wdrAddr,
  finalHashes,
  hubRef,
  sqRef,
  histRef,
  txOrderRef,
  chunkRef,
  outChunkRef,
  yieldRef,
  yieldCred,
  hubRefIn,
  sqNodeOut,
  yieldRefIn,
  chunkRefIn,
  dataRefIn,
  mkOrderRefIn,
  txOrderRefIn,
  origAssetsData,

  -- * Header, step & MPF builders
  hdrStart,
  hdrEnd,
  catchUpBlockTime,
  HeaderCfg (..),
  defaultHdrCfg,
  mkHeader,
  mkStep,
  mkRootMem,
  mkRootNonMem,
  mkRootCount,
  mkSingleLeafPair,
  mkTwoLeafRoots,
  mkBranch64Neighbors,
  foldBranch64,
  mkBranch64Steps,
  mkBranch64Root,
  mkBranch64NonMemRoot,
  mkBranch64DeleteRoots,
  mkBranch64InsertRoots,
  mkTwoLeafBranch64Roots,
  threadNameForHdr,

  -- * StructuredDataCarriage builders
  sdcInline,
  sdcStruct,
  sdcRef,
  sdcConstr,
  sdcListItems,
  sdcListParts,

  -- * Domain values
  depIdAuth,
  depInfoAuth,
  wdrIdAuth,
  wdrBodyAuth,
  wdrSigAuth,
  wdrInfoValid,
  wdrInfoInvalid,
  txOrderIdAuth,
  txOrderAssetName,
  forcedLeafValid,
  forcedLeafInvalid,
  l2LeafValid,
  tfBase,
  baseOutCbor,
  baseOutDesc,
  baseOutFacts,
  baseOutSummaries,
  baseOutValWitnesses,
  baseOutScanCtrlCbor,
  baseOutValCtrlCbor,
  baseOutValSum,
  baseOutValStart,
  baseOutValEnd,

  -- * Yield state & args builders
  initialStateD,
  initialStateStructuredD,
  yieldStructCommitM,
  updateStateD,
  mkYieldArgsD,
  mkYieldArgsCarrierD,
  mkL1EventArgsD,
  mkL1EventCarriedArgsD,

  -- * Tx & case helpers
  position,
  inputAt,
  refIdx,
  outIdx,
  redeemerAt,
  threadInAt,
  threadOutAt,
  proofOut,
  spendWith,
  mkElseCases,
  withdrawCase,
) where

import Data.Bits (testBit, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Kernels.LoProof1Model (
  SeqM (..),
  SumM (..),
  boundedItemCommitmentM,
  cborBytes,
  cborUint,
  emptyListSeqM,
  emptyPairSeqM,
  encodeRawItemM,
  mapSumM,
  mkScanCtrl,
  mkValueCtrl,
  sumD,
 )
import Midgard.FaultProof.TransitionTrace.Proof (transitionTraceCategoryId)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Testing.Differential (Case (..), Expect (..))
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  inline,
  none,
  ownRef,
  refAt,
  roles,
 )
import Validators.FaultProofs.SubjectFixture (
  TxFixture (..),
  baseBody,
  blake224,
  countedRoot,
  cs,
  emptyRoot,
  hash28,
  mkTxFixture,
  scriptAddress,
  serialise,
  singleLeafRoot,
  tn,
 )

-- Primitives ------------------------------------------------------------------

h32 :: Word8 -> ByteString
h32 = bytes 32

blake256 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

nullRoot :: ByteString
nullRoot = BS.replicate 32 0

outrefKey :: ByteString -> Integer -> ByteString
outrefKey txId idx =
  "\x82\x58\x20" <> txId <> BS.pack [0x19, fromIntegral (idx `div` 256), fromIntegral (idx `mod` 256)]

outrefD :: ByteString -> Integer -> Data
outrefD txId idx = Constr 0 [B txId, I idx]

vkAddrD :: ByteString -> Data
vkAddrD pkh = toData (Address (PubKeyCredential (PubKeyHash (Builtins.toBuiltin pkh))) Nothing)

closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi =
  Interval
    (LowerBound (Finite (POSIXTime lo)) True)
    (UpperBound (Finite (POSIXTime hi)) True)

-- Roles & references ----------------------------------------------------------

ttRoles :: Roles
ttRoles = roles

ownHash, dispatcherHash, descVerHash, sumVerHash, authPolicy :: ByteString
ownHash = bytes 28 0x5c
dispatcherHash = bytes 28 0x5c
descVerHash = bytes 28 0x71
sumVerHash = bytes 28 0x72
authPolicy = bytes 28 0x73

hubHash, sqHash, depPolicy, wdrPolicy, txOrderPolicy, retHash :: ByteString
hubHash = bytes 28 0x51
sqHash = bytes 28 0x52
depPolicy = bytes 28 0xd1
wdrPolicy = bytes 28 0xd2
txOrderPolicy = bytes 28 0xd3
retHash = bytes 28 0x42

retAddr, depAddr, wdrAddr :: Address
retAddr = scriptAddress retHash
depAddr = scriptAddress depPolicy
wdrAddr = scriptAddress wdrPolicy

finalHashes :: [ByteString]
finalHashes = [bytes 28 (fromIntegral (0x60 + i)) | i <- [0 .. 7 :: Int]]

hubRef, sqRef, histRef, txOrderRef, chunkRef, outChunkRef, yieldRef :: TxOutRef
hubRef = refAt 0x05 0
sqRef = refAt 0x06 0
histRef = refAt 0x07 0
txOrderRef = refAt 0x08 0
chunkRef = refAt 0x09 0
outChunkRef = refAt 0x0a 0
yieldRef = refAt 0x0b 0

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash (Builtins.toBuiltin (bytes 28 0xb5)))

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
      , B txOrderPolicy -- 9 tx_order
      , miscAddr -- 10
      , miscAddr -- 11
      , miscAddr -- 12
      , miscAddr -- 13
      , toData (scriptAddress sqHash) -- 14 state_queue_addr
      , miscAddr -- 15
      , miscAddr -- 16
      , toData depAddr -- 17 deposit_addr
      , toData wdrAddr -- 18 withdrawal_addr
      , toData (scriptAddress txOrderPolicy) -- 19 tx_order_addr
      , miscAddr -- 20 reserve_addr
      , B misc -- 21 reserve_observer
      , B misc -- 22 fee_accounts
      , miscAddr -- 23 fee_accounts_addr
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

yieldRefIn :: ByteString -> ByteString -> TxInInfo
yieldRefIn roleName yieldScriptHash =
  TxInInfo yieldRef $
    TxOut
      (scriptAddress authPolicy)
      (value 2_000_000 [(cs authPolicy, tn roleName, 1)])
      NoOutputDatum
      (Just (ScriptHash (Builtins.toBuiltin yieldScriptHash)))

chunkRefIn :: TxOutRef -> ByteString -> TxInInfo
chunkRefIn ref bs =
  TxInInfo ref (TxOut (scriptAddress retHash) (adaValue 2_000_000) (inline (B bs)) Nothing)

dataRefIn :: TxOutRef -> Data -> TxInInfo
dataRefIn ref d =
  TxInInfo ref (TxOut (scriptAddress retHash) (adaValue 2_000_000) (inline d) Nothing)

origAssetsData :: Data
origAssetsData = Map [(B "", Map [(B "", I 2_000_000)])]

mkOrderRefIn :: ByteString -> Address -> Data -> Integer -> (TxInInfo, Data)
mkOrderRefIn policy listAddr payload inclTime =
  let evId = case payload of
        Constr _ (Constr 0 (eid : _) : _) -> eid
        _ -> error "expected payload"
      key = blake256 (serialise evId)
      location = Constr 0 [payload]
      facts = Constr 0 [evId, I inclTime, location, I 0, B (bytes 28 0xb0)]
      content = Constr 2 [facts]
      link = Constr 0 [Constr 1 [B key], none, I 100_000, content]
      orderIn =
        TxInInfo histRef $
          TxOut listAddr (value 2_000_000 [(cs policy, tn key, 1)]) (inline link) Nothing
      kindTag = case payload of Constr 0 _ -> 0; _ -> 1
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
   in (orderIn, comm)

txOrderAssetName :: ByteString
txOrderAssetName = blake256 (serialise txOrderIdAuth)

txOrderRefIn :: Integer -> TxInInfo
txOrderRefIn inclTime =
  let payload = Constr 0 [B tfBase.tfTxId, B (h32 0xaa), Constr 0 [B tfBase.tfCompactForced, B tfBase.tfWitnessSetCbor, B tfBase.tfLengthsCbor]]
      ev = Constr 0 [txOrderIdAuth, payload]
      datum = Constr 0 [ev, I inclTime, B (bytes 28 0xee), vkAddrD (bytes 28 0xb0), Constr 0 []]
   in TxInInfo txOrderRef $
        TxOut
          (scriptAddress txOrderPolicy)
          (value 2_000_000 [(cs txOrderPolicy, tn txOrderAssetName, 1)])
          (inline datum)
          Nothing

-- Header, step & MPF builders -------------------------------------------------

hdrStart, hdrEnd, catchUpBlockTime :: Integer
hdrStart = 1_000
hdrEnd = 2_000
catchUpBlockTime = hdrEnd + 1_000_000

data HeaderCfg = HeaderCfg
  { hcPrevUtxos :: ByteString
  , hcUtxos :: ByteString
  , hcWdRoot :: ByteString
  , hcForcedRoot :: ByteString
  , hcTxsRoot :: ByteString
  , hcDepRoot :: ByteString
  , hcTraceRoot :: ByteString
  , hcE2sRoot :: ByteString
  , hcWdCnt :: Integer
  , hcForcedCnt :: Integer
  , hcL2Cnt :: Integer
  , hcDepCnt :: Integer
  , hcTotalCnt :: Integer
  , hcStepCnt :: Integer
  , hcTotalFees :: Integer
  }

defaultHdrCfg :: HeaderCfg
defaultHdrCfg =
  HeaderCfg
    { hcPrevUtxos = emptyRoot
    , hcUtxos = emptyRoot
    , hcWdRoot = emptyRoot
    , hcForcedRoot = emptyRoot
    , hcTxsRoot = emptyRoot
    , hcDepRoot = emptyRoot
    , hcTraceRoot = emptyRoot
    , hcE2sRoot = emptyRoot
    , hcWdCnt = 0
    , hcForcedCnt = 0
    , hcL2Cnt = 0
    , hcDepCnt = 0
    , hcTotalCnt = 0
    , hcStepCnt = 0
    , hcTotalFees = 0
    }

mkHeader :: HeaderCfg -> Data
mkHeader c =
  Constr
    0
    [ B c.hcPrevUtxos -- 0
    , B c.hcUtxos -- 1
    , B c.hcWdRoot -- 2
    , B c.hcForcedRoot -- 3
    , B c.hcTxsRoot -- 4
    , B c.hcDepRoot -- 5
    , B c.hcTraceRoot -- 6
    , B c.hcE2sRoot -- 7
    , B emptyRoot -- 8 validation_traces_root
    , I c.hcWdCnt -- 9
    , I c.hcForcedCnt -- 10
    , I c.hcL2Cnt -- 11
    , I c.hcDepCnt -- 12
    , I c.hcTotalCnt -- 13
    , I c.hcStepCnt -- 14
    , I 0 -- 15 validation_trace_count
    , I hdrStart -- 16
    , I hdrEnd -- 17
    , I 10 -- 18 block_slot
    , I 0 -- 19 expected_network_id
    , I 44 -- 20 min_fee_a
    , I 155_381 -- 21 min_fee_b
    , I c.hcTotalFees -- 22 total_fees
    , B (hash28 0x00) -- 23 prev_header_hash
    , B (hash28 0x01) -- 24 operator_vkey
    , I 1 -- 25 protocol_version
    ]

mkStep :: Integer -> Data -> Integer -> ByteString -> ByteString -> Integer -> Integer -> Data
mkStep idx evKey phase preRoot postRoot preFee postFee =
  Constr 0 [I 1, I idx, evKey, Constr phase [], B preRoot, B postRoot, I preFee, I postFee]

mkRootMem :: Integer -> ByteString -> ByteString -> Integer -> Data -> Data -> [Data] -> Data
mkRootMem dom root phasRoot cnt key val proof =
  Constr 0 [Constr dom [], B root, B phasRoot, I cnt, key, val, List proof]

mkRootNonMem :: Integer -> ByteString -> ByteString -> Integer -> Data -> [Data] -> Data
mkRootNonMem dom root phasRoot cnt key proof =
  Constr 0 [Constr dom [], B root, B phasRoot, I cnt, key, List proof]

mkRootCount :: Integer -> ByteString -> ByteString -> Integer -> Data
mkRootCount dom root phasRoot cnt =
  Constr 0 [Constr dom [], B root, B phasRoot, I cnt]

mkSingleLeafPair :: ByteString -> ByteString -> ByteString
mkSingleLeafPair = singleLeafRoot

-- | Build a 2-leaf MPF root and Leaf-step proofs for two keys with distinct first nibbles.
-- Precondition: @blake256 k1@ and @blake256 k2@ differ at nibble 0 (holds for @I 0@ and @I 1@).
mkTwoLeafRoots :: ByteString -> ByteString -> ByteString -> ByteString -> (ByteString, [Data], [Data])
mkTwoLeafRoots k1 v1 k2 v2 =
  let p1 = blake256 k1
      p2 = blake256 k2
      vh1 = blake256 v1
      vh2 = blake256 v2
      nib0 bs = fromIntegral (BS.index bs 0) `div` 16 :: Int
      n1 = nib0 p1
      n2 = nib0 p2
      suf1 bs = BS.cons 0x10 (BS.cons (BS.index bs 0 `mod` 16) (BS.drop 1 bs))
      comb a b = blake256 (a <> b)
      h1 = comb (suf1 p1) vh1
      h2 = comb (suf1 p2) vh2
      slots = [if i == n1 then h1 else if i == n2 then h2 else nullRoot | i <- [0 .. 15]]
      merkle [r] = r
      merkle xs = merkle (pairs xs)
      pairs [] = []
      pairs (a : b : rs) = comb a b : pairs rs
      pairs _ = error "merkle"
      root = comb "" (merkle slots)
      proof1 = [Constr 2 [I 0, B p2, B vh2]]
      proof2 = [Constr 2 [I 0, B p1, B vh1]]
   in if n1 == n2 then error "mkTwoLeafRoots: colliding nibble 0" else (root, proof1, proof2)

-- | 64 non-null 128-byte neighbor blocks (@s8 <> s4 <> s2 <> s1@) for a
-- depth-64 all-@Branch@ MPF proof; guarantees 'pterminalBranchKeepsTwoChildren'
-- succeeds with empty @opening = ""@.
mkBranch64Neighbors :: Word8 -> [ByteString]
mkBranch64Neighbors seed =
  [ blake256 (BS.pack [seed, i, 8])
      <> blake256 (BS.pack [seed, i, 4])
      <> blake256 (BS.pack [seed, i, 2])
      <> blake256 (BS.pack [seed, i, 1])
  | i <- [0 .. 63 :: Word8]
  ]

-- | Fold a depth-64 all-@Branch@ proof bottom-up from @bottomHash@ to the MPF root.
foldBranch64 :: ByteString -> ByteString -> [ByteString] -> ByteString
foldBranch64 key bottomHash neighs =
  let path = blake256 key
      comb a b = blake256 (a <> b)
      side bit node sib = if bit then comb sib node else comb node sib
      stepAt (c, neigh) below =
        let byte = BS.index path (c `div` 2)
            nib :: Int
            nib = fromIntegral (if odd c then byte `mod` 16 else byte `div` 16)
            s8 = BS.take 32 neigh
            s4 = BS.take 32 (BS.drop 32 neigh)
            s2 = BS.take 32 (BS.drop 64 neigh)
            s1 = BS.take 32 (BS.drop 96 neigh)
            pair = side (testBit nib 0) below s1
            four = side (testBit nib 1) pair s2
            eight = side (testBit nib 2) four s4
            m16 = side (testBit nib 3) eight s8
         in comb "" m16
   in foldr stepAt bottomHash (zip [0 .. 63 :: Int] neighs)

mkBranch64Steps :: [ByteString] -> [Data]
mkBranch64Steps neighs = [Constr 0 [I 0, B n] | n <- neighs]

mkBranch64Root :: ByteString -> ByteString -> [ByteString] -> ByteString
mkBranch64Root key val = foldBranch64 key (blake256 ("\xff" <> blake256 val))

mkBranch64NonMemRoot :: ByteString -> [ByteString] -> ByteString
mkBranch64NonMemRoot key = foldBranch64 key nullRoot

mkBranch64DeleteRoots :: ByteString -> ByteString -> [ByteString] -> (ByteString, ByteString)
mkBranch64DeleteRoots key val neighs =
  (mkBranch64Root key val neighs, mkBranch64NonMemRoot key neighs)

mkBranch64InsertRoots :: ByteString -> ByteString -> [ByteString] -> (ByteString, ByteString)
mkBranch64InsertRoots key val neighs =
  (mkBranch64NonMemRoot key neighs, mkBranch64Root key val neighs)

-- | Build a shared MPF root and two depth-64 all-@Branch@ proofs for two keys
-- whose @blake256@ paths differ at nibble 0 (holds for @serialise (I 0)@ and @serialise (I 1)@).
mkTwoLeafBranch64Roots ::
  ByteString ->
  ByteString ->
  [ByteString] ->
  ByteString ->
  ByteString ->
  [ByteString] ->
  (ByteString, [Data], [Data])
mkTwoLeafBranch64Roots k1 v1 neighs1 k2 v2 neighs2 =
  let p1 = blake256 k1
      p2 = blake256 k2
      nib0 bs = fromIntegral (BS.index bs 0) `div` 16 :: Int
      n1 = nib0 p1
      n2 = nib0 p2
      comb a b = blake256 (a <> b)
      side bit node sib = if bit then comb sib node else comb node sib
      foldFrom1 path bottomHash ns =
        let stepAt (c, neigh) below =
              let byte = BS.index path (c `div` 2)
                  nib :: Int
                  nib = fromIntegral (if odd c then byte `mod` 16 else byte `div` 16)
                  s8 = BS.take 32 neigh
                  s4 = BS.take 32 (BS.drop 32 neigh)
                  s2 = BS.take 32 (BS.drop 64 neigh)
                  s1 = BS.take 32 (BS.drop 96 neigh)
                  pair = side (testBit nib 0) below s1
                  four = side (testBit nib 1) pair s2
                  eight = side (testBit nib 2) four s4
                  m16 = side (testBit nib 3) eight s8
               in comb "" m16
         in foldr stepAt bottomHash (zip [1 .. 63 :: Int] (drop 1 ns))
      sub1 = foldFrom1 p1 (blake256 ("\xff" <> blake256 v1)) neighs1
      sub2 = foldFrom1 p2 (blake256 ("\xff" <> blake256 v2)) neighs2
      slots = [if i == n1 then sub1 else if i == n2 then sub2 else nullRoot | i <- [0 .. 15]]
      pairs2 [] = []
      pairs2 (a : b : rs) = comb a b : pairs2 rs
      pairs2 _ = error "pairs2"
      pLvl = pairs2 slots
      fLvl = pairs2 pLvl
      eLvl = pairs2 fLvl
      root = comb "" (comb (eLvl !! 0) (eLvl !! 1))
      topNeigh nib =
        let s1 = slots !! (nib `xor` 1)
            s2 = pLvl !! ((nib `div` 2) `xor` 1)
            s4 = fLvl !! ((nib `div` 4) `xor` 1)
            s8 = eLvl !! ((nib `div` 8) `xor` 1)
         in s8 <> s4 <> s2 <> s1
      steps1 = mkBranch64Steps (topNeigh n1 : drop 1 neighs1)
      steps2 = mkBranch64Steps (topNeigh n2 : drop 1 neighs2)
   in if n1 == n2 then error "mkTwoLeafBranch64Roots: colliding nibble 0" else (root, steps1, steps2)

-- StructuredDataCarriage builders ---------------------------------------------

sdcInline :: Data -> Data
sdcInline d = Constr 0 [d]

sdcStruct :: Data -> Data
sdcStruct tree = Constr 1 [tree]

sdcRef :: Integer -> Data
sdcRef idx = Constr 0 [I idx]

sdcConstr :: Integer -> Data -> Data
sdcConstr tag fieldsTree = Constr 1 [I tag, fieldsTree]

sdcListItems :: [Data] -> Data
sdcListItems items = Constr 2 [List items]

sdcListParts :: [Data] -> Data
sdcListParts parts = Constr 5 [List parts]

threadNameForHdr :: Data -> ByteString
threadNameForHdr hdr = transitionTraceCategoryId <> blake224 (serialise hdr)

-- Domain values ---------------------------------------------------------------

depIdAuth, depInfoAuth, wdrIdAuth, wdrBodyAuth, wdrSigAuth, wdrInfoValid, wdrInfoInvalid :: Data
depIdAuth = outrefD (h32 0x7a) 3
depInfoAuth = Constr 0 [vkAddrD (bytes 28 0x1c), I 0, none]
wdrIdAuth = outrefD (h32 0x8b) 2
wdrBodyAuth =
  Constr
    0
    [ outrefD (h32 0x7e) 1
    , B (bytes 28 0x9c)
    , Map [(B (bytes 28 0x4b), Map [(B "tok", I 42)])]
    , vkAddrD (bytes 28 0x2b)
    , Constr 0 []
    ]
wdrSigAuth = List [B (h32 0xad), B (bytes 64 0xbe)]
wdrInfoValid = Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 0 []]
wdrInfoInvalid = Constr 0 [wdrBodyAuth, wdrSigAuth, Constr 1 []]

txOrderIdAuth :: Data
txOrderIdAuth = outrefD (h32 0x9a) 0

tfBase :: TxFixture
tfBase = mkTxFixture baseBody

forcedLeafValid, forcedLeafInvalid, l2LeafValid :: Data
forcedLeafValid =
  Constr
    0
    [ B tfBase.tfTxId
    , Constr 0 [B tfBase.tfCompactForced, B tfBase.tfWitnessSetCbor, B tfBase.tfLengthsCbor]
    , Constr 0 []
    ]
forcedLeafInvalid =
  Constr
    0
    [ B tfBase.tfTxId
    , Constr 0 [B tfBase.tfCompactForced, B tfBase.tfWitnessSetCbor, B tfBase.tfLengthsCbor]
    , Constr 1 [Constr 0 []]
    ]
l2LeafValid =
  Constr
    0
    [ B tfBase.tfTxId
    , Constr 0 [B tfBase.tfCompactNormal, B tfBase.tfWitnessSetCbor, B tfBase.tfLengthsCbor]
    ]

-- Canonical unprotected-address Ada-only output fixture (admitted by output_step_is_whole)
unprotAddr :: ByteString
unprotAddr = "\x60" <> bytes 28 0x1c

baseOutCbor :: ByteString
baseOutCbor = "\xa2\x00\x58\x1d" <> unprotAddr <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0" -- lovelace = 2_000_000

baseOutValStart, baseOutValEnd :: Integer
baseOutValStart = 33 -- after a2 00 58 1d <29B> = 1 + 1 + 2 + 29 = 33
baseOutValEnd = toInteger (BS.length baseOutCbor)

baseOutFacts :: Data
baseOutFacts =
  fst
    ( mkScanCtrl
        7
        (toInteger (BS.length baseOutCbor))
        2
        0
        unprotAddr
        2_000_000
        5
        0
        0
        0
        ""
        ""
        ""
        0
        []
        (-1)
        0
        0
        (-1)
        (-1)
        (-1)
        0
    )

baseOutScanCtrlCbor :: ByteString
baseOutScanCtrlCbor =
  encodeRawItemM . snd $
    mkScanCtrl
      7
      (toInteger (BS.length baseOutCbor))
      2
      0
      unprotAddr
      2_000_000
      5
      0
      0
      0
      ""
      ""
      ""
      0
      []
      (-1)
      0
      0
      (-1)
      (-1)
      (-1)
      0

baseOutValWitnesses :: [Data]
baseOutValWitnesses = [Constr 0 [], Constr 0 []] -- Two LedgerOutputValueNoWitness steps: stage 0->1 and 1->2

-- ValueSummary for { "": { "": 2_000_000 } }
shortBytesSumM :: ByteString -> SumM
shortBytesSumM bs =
  let n = toInteger (BS.length bs)
      cl = (if n < 24 then 1 else 2) + n
      m = 4 + if n == 0 then 1 else (n - 1) `div` 8 + 1
      chunkR = blake256 ("MidgardCekBlobChunkV1" <> cborBytes bs)
      r = blake256 ("MidgardCekDataNodeV1\x85\x05\x58\x20" <> chunkR <> cborUint n <> cborUint cl <> cborUint m)
   in SumM r cl m

uintSumM :: Integer -> SumM
uintSumM n =
  let cbor = cborUint n
      cl = toInteger (BS.length cbor)
      r = blake256 ("MidgardCekDataNodeV1\x84\x04\x58\x20" <> blake256 ("MidgardCekBlobChunkV1" <> cborBytes cbor) <> cborUint cl <> cborUint 5)
   in SumM r cl 5

prependPairM :: SumM -> SumM -> SeqM -> SeqM
prependPairM (SumM kr kcl km) (SumM vr vcl vm) (SeqM tr tc tcl tm) =
  let c = tc + 1
      cl = kcl + vcl + tcl
      m = km + vm + tm
      r =
        blake256
          ( "MidgardCekDataPairNodeV1\x8a\x58\x20"
              <> kr
              <> cborUint kcl
              <> cborUint km
              <> "\x58\x20"
              <> vr
              <> cborUint vcl
              <> cborUint vm
              <> "\x58\x20"
              <> tr
              <> cborUint c
              <> cborUint cl
              <> cborUint m
          )
   in SeqM r c cl m

baseOutValSumM :: SumM
baseOutValSumM =
  let adaTokens = mapSumM (prependPairM (shortBytesSumM "") (uintSumM 2_000_000) emptyPairSeqM)
   in mapSumM (prependPairM (shortBytesSumM "") adaTokens emptyPairSeqM)

baseOutValSum :: Data
baseOutValSum = sumD baseOutValSumM

baseOutValCtrlCbor :: ByteString
baseOutValCtrlCbor =
  let (_, wData) = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just baseOutValSumM)
   in encodeRawItemM wData

-- Summaries for baseOutCbor (enterprise unprotected pubkey addr 0x1c, 2_000_000 lovelace, no datum, no ref script)
constrSumM :: Integer -> [SumM] -> SumM
constrSumM tag fields =
  let SeqM lr lc lcl lm = foldr prependList emptyListSeqM fields
      prependList (SumM fr fcl fm) (SeqM tr tc tcl tm) =
        let c = tc + 1
            cl = fcl + tcl
            m = fm + tm
            r =
              blake256
                ( "MidgardCekDataListNodeV1\x87\x58\x20"
                    <> fr
                    <> cborUint fcl
                    <> cborUint fm
                    <> "\x58\x20"
                    <> tr
                    <> cborUint c
                    <> cborUint cl
                    <> cborUint m
                )
         in SeqM r c cl m
      tagBytes = if tag <= 6 then 2 else 3
      listOverhead = if lc == 0 then 1 else 2
      totalCl = tagBytes + listOverhead + lcl
      totalM = 4 + lm
      r = blake256 ("MidgardCekDataNodeV1\x86\x00" <> cborUint tag <> cborUint lc <> "\x58\x20" <> lr <> cborUint totalCl <> cborUint totalM)
   in SumM r totalCl totalM

baseOutSummariesM :: (SumM, SumM, SumM)
baseOutSummariesM =
  let payCred = constrSumM 0 [shortBytesSumM (bytes 28 0x1c)]
      noneSum = constrSumM 1 []
      addrSum = constrSumM 0 [payCred, noneSum]
      noDatSum = constrSumM 0 []
      txOutSum = constrSumM 0 [addrSum, baseOutValSumM, noDatSum, noneSum]
   in (txOutSum, txOutSum, noneSum)

baseOutSummaries :: Data
baseOutSummaries =
  let (s1, s2, s3) = baseOutSummariesM
   in List [sumD s1, sumD s2, sumD s3]

baseOutDesc :: ByteString
baseOutDesc =
  let (s1, s2, s3) = baseOutSummariesM
      encSum (SumM r cl m) = "\x83\x58\x20" <> r <> cborUint cl <> cborUint m
      emptyFront = blake256 "MidgardValidationMerkleFrontierV1\x00\x80"
      (ic, _, _) = boundedItemCommitmentM 2 0 baseOutCbor
   in "\x90\x01\x00"
        <> cborUint (toInteger (BS.length baseOutCbor))
        <> "\x58\x20"
        <> ic
        <> cborBytes unprotAddr
        <> cborUint 2_000_000
        <> "\x00"
        <> "\x58\x20"
        <> emptyFront
        <> "\x05"
        <> "\x20"
        <> "\x40\x00\x40"
        <> encSum s1
        <> encSum s2
        <> encSum s3

-- Yield state & args builders -------------------------------------------------

initialStateD :: Integer -> ByteString -> Data
initialStateD kind commitHash =
  Constr
    0
    [ I kind -- 0
    , I 6 -- 1 phase
    , Constr 0 [B commitHash] -- 2 proof_commitment
    , B "" -- 3 tx_id
    , B "" -- 4 inputs_walk
    , B "" -- 5 outputs_walk
    , I 0 -- 6 output_count
    , B "" -- 7 output_hash
    , I 0 -- 8 output_index
    , B "" -- 9 current_root
    , Constr 0 [List []] -- 10 summaries
    , B "" -- 11 scan_cbor
    , B "" -- 12 value_cbor
    , I 0 -- 13 value_start
    , I 0 -- 14 value_end
    , none -- 15 value_summary
    , B "" -- 16 descriptor_cbor
    , I 0 -- 17 deposit_index
    , B "" -- 18 deposit_source_cbor
    , I 0 -- 19 deposit_asset_count
    , none -- 20 datum_walk
    ]

initialStateStructuredD :: Integer -> ByteString -> Data
initialStateStructuredD kind structCommit =
  updateStateD (initialStateD kind structCommit) [(2, Constr 1 [B structCommit])]

-- | Off-chain mirror of 'Midgard.FaultProof.TransitionTrace.Proof.pyieldStructuredCommitment'.
yieldStructCommitM ::
  ByteString ->
  Data ->
  Integer ->
  Data ->
  Data ->
  ByteString ->
  Maybe (Data, ByteString) ->
  ByteString
yieldStructCommitM hdrHash hdr wTag tpStep srcKey srcVal mProj =
  let base = [B hdrHash, hdr, I wTag, tpStep, srcKey, B (blake256 srcVal)]
      fields = case mProj of
        Nothing -> base
        Just (projKey, projVal) -> base <> [projKey, B (blake256 projVal)]
   in blake256 (serialise (Constr 0 fields))

updateStateD :: Data -> [(Int, Data)] -> Data
updateStateD (Constr 0 fs) updates =
  Constr 0 [fromMaybe f (lookup i updates) | (i, f) <- zip [0 ..] fs]
updateStateD _ _ = error "expected State Constr 0"

mkYieldArgsD ::
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  [Integer] ->
  [Integer] ->
  [Integer] ->
  Integer ->
  Data ->
  Data ->
  Data ->
  Data
mkYieldArgsD inIdx outIdx hubIdx proofIdx yIdxs pIdxs oIdxs depEvIdx depExtOpt depOpenOpt compWitOpt =
  mkYieldArgsCarrierD inIdx outIdx hubIdx proofIdx yIdxs (List (I <$> pIdxs)) oIdxs depEvIdx depExtOpt depOpenOpt compWitOpt

mkYieldArgsCarrierD ::
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  [Integer] ->
  Data ->
  [Integer] ->
  Integer ->
  Data ->
  Data ->
  Data ->
  Data
mkYieldArgsCarrierD inIdx outIdx hubIdx proofIdx yIdxs proofCarrier oIdxs depEvIdx depExtOpt depOpenOpt compWitOpt =
  Constr
    0
    [ I inIdx
    , I outIdx
    , I hubIdx
    , I proofIdx
    , List (I <$> yIdxs)
    , proofCarrier
    , List (I <$> oIdxs)
    , I depEvIdx
    , depExtOpt
    , depOpenOpt
    , compWitOpt
    ]

mkL1EventArgsD :: Integer -> Integer -> Integer -> Integer -> Integer -> Data -> Data -> Integer -> Data
mkL1EventArgsD inIdx outIdx hubIdx proofIdx orderIdx extOpt compWit yieldIdx =
  Constr
    0
    [ I inIdx
    , I outIdx
    , I hubIdx
    , I proofIdx
    , Constr 0 [I orderIdx, extOpt]
    , compWit
    , I yieldIdx
    ]

mkL1EventCarriedArgsD :: Integer -> Integer -> Integer -> Integer -> Integer -> Data -> Data -> Integer -> Data -> Data
mkL1EventCarriedArgsD inIdx outIdx hubIdx proofIdx orderIdx extOpt compWit yieldIdx evidence =
  Constr
    0
    [ I inIdx
    , I outIdx
    , I hubIdx
    , I proofIdx
    , Constr 0 [I orderIdx, extOpt]
    , compWit
    , I yieldIdx
    , evidence
    ]

-- Tx & case helpers -----------------------------------------------------------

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

threadInAt :: ByteString -> ByteString -> Data -> TxInInfo
threadInAt scriptHash name datum =
  TxInInfo
    ownRef
    (TxOut (scriptAddress scriptHash) (value 5_000_000 [(ttRoles.threadPolicy, tn name, 1)]) (inline datum) Nothing)

threadOutAt :: ByteString -> ByteString -> Data -> TxOut
threadOutAt scriptHash name datum =
  TxOut (scriptAddress scriptHash) (value 5_000_000 [(ttRoles.threadPolicy, tn name, 1)]) (inline datum) Nothing

proofOut :: ByteString -> TxOut
proofOut name =
  TxOut ttRoles.proofAddress (value 5_000_000 [(ttRoles.proofPolicy, tn name, 1)]) (inline (Constr 0 [B (bytes 28 0xb0)])) Nothing

spendWith :: [Data] -> String -> Expect -> Tx -> (Tx -> Data) -> Case
spendWith ps label expect tx mkRed =
  Case
    { name = label
    , params = ps
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, mkRed tx) : tx.redeemers} ownRef
    , expect
    }

withdrawCase :: [Data] -> String -> Expect -> Tx -> Data -> Case
withdrawCase ps label expect tx red =
  let tx' =
        tx
          { withdrawals = (yieldCred, 0) : tx.withdrawals
          , redeemers = (Rewarding yieldCred, red) : tx.redeemers
          }
   in Case label ps (rewardingContext tx' yieldCred) expect

mkElseCases :: [Data] -> [Case]
mkElseCases ps =
  let mcs = CurrencySymbol (Builtins.toBuiltin (bytes 28 0xc1))
      spendTx =
        emptyTx
          { inputs = [TxInInfo ownRef (TxOut (scriptAddress ownHash) (adaValue 2_000_000) (inline (I 0)) Nothing)]
          , redeemers = [(Spending ownRef, I 0)]
          }
      mintTx =
        emptyTx
          { mint = [(mcs, tn "t", 1)]
          , redeemers = [(Minting mcs, I 0)]
          }
   in [ Case "else: spending rejected" ps (spendingContext spendTx ownRef) Reject
      , Case "else: minting rejected" ps (mintingContext mintTx mcs) Reject
      ]
