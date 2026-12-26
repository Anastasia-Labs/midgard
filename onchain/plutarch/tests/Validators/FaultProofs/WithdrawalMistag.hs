{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @withdrawal_mistag@ (P046: @step_01@ through
@step_05@) against the Aiken build.
-}
module Validators.FaultProofs.WithdrawalMistag (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.LedgerOutput.Model (
  Addr (..),
  Desc (..),
  Output (..),
  Summary (..),
  assembleM,
  encodeDesc,
  encodeOutput,
  frontierCommitment,
  l2Policy,
  peaksOf,
 )
import Kernels.NativeTxSupport (blake)
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 0x14]

-- Genuine Ed25519 keypair + signature over bodyData(1_500_000, NoDatum, enterprise)
wVk, wVkh, wSigGood, wSigBad :: ByteString
wVk = hex "2152f8d19b791d24453242e15f2eab6cb7cffa7b6a5ed30097960e069881db12"
wVkh = hex "93c191b1094746961f6f00fba27f3d8eff6a66490baf806d4e179fd8"
wSigGood = hex "4db337a2818283ce0729c4af33fc57fa9ae089887966ebe36b456b943fbdf5f91d47e26db43092ad07b0b9b04ab4da860d6defc82c2d834cca4a1b8b8898940e"
wSigBad = bytes 64 0x99

wOutRef :: Data
wOutRef = Constr 0 [B (bytes 32 0x01), I 0]

l1EnterpriseAddr :: Data
l1EnterpriseAddr = Constr 0 [Constr 0 [B wVkh], Constr 1 []]

l1StakedAddr :: Data
l1StakedAddr = Constr 0 [Constr 0 [B wVkh], Constr 0 [Constr 0 [Constr 0 [B (hash28 0x22)]]]]

l1PointerAddr :: Data
l1PointerAddr = Constr 0 [Constr 0 [B wVkh], Constr 0 [Constr 1 [I 127, I 128, I 16384]]]

adaPairs :: Integer -> Data
adaPairs love = Map [(B "", Map [(B "", I love)])]

mkBody :: Integer -> Data -> Data -> Data -> Data
mkBody _ l2Val addr dat = Constr 0 [wOutRef, B wVkh, l2Val, addr, dat]

bodyValid :: Data
bodyValid = mkBody 1_500_000 (adaPairs 1_500_000) l1EnterpriseAddr (Constr 0 [])

bodyDust :: Data
bodyDust = mkBody 1 (adaPairs 1) l1EnterpriseAddr (Constr 0 [])

mkInfo :: Data -> ByteString -> ByteString -> Integer -> Data
mkInfo body vk sig valTag = Constr 0 [body, List [B vk, B sig], Constr valTag []]

infoGood :: Data
infoGood = mkInfo bodyValid wVk wSigGood 0

infoBadTag :: Data
infoBadTag = mkInfo bodyValid wVk wSigGood 1

inlineEv :: Data -> Data
inlineEv d = Constr 0 [d]

structRefEv :: Integer -> Data
structRefEv idx = Constr 1 [Constr 0 [I idx]]

-- Exact cardano_value_size from assembleM
mkDescFull :: Bool -> ByteString -> Integer -> [(ByteString, Integer)] -> (ByteString, Integer, Integer, ByteString)
mkDescFull isScript owner love assets =
  let out = Output (Addr False 0 (isScript, owner) Nothing) love assets Nothing Nothing
      outCbor = encodeOutput out
      zeroSum = Summary (bytes 32 0x00) 0 0
      desc = case assembleM 0 out outCbor zeroSum zeroSum zeroSum of
        Just (Just d) -> d
        _ -> error "WithdrawalMistag: assembleM failed"
      cbor = maybe (error "WithdrawalMistag: encodeDesc failed") id (encodeDesc desc)
   in (cbor, desc.dValueSize, desc.dAssetCount, desc.dFrontier)

hubRefInLocal :: TxInInfo
hubRefInLocal =
  TxInInfo hubRef $
    TxOut
      (scriptAddress hubHash)
      (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)])
      (inline (Constr 0 hubFields))
      Nothing
  where
    misc = hash28 0x58
    hubFields =
      fmap B [misc, misc, misc, misc, sqHash, misc, misc, misc, misc, misc]
        <> replicate 11 (toData (scriptAddress misc))
        <> [B misc, B misc, toData (scriptAddress misc)]

blockRefInLocal :: Data -> TxInInfo
blockRefInLocal header =
  let hh = blake224 (serialise header)
   in TxInInfo blockRef $
        TxOut
          (scriptAddress sqHash)
          (value 2_000_000 [(cs sqHash, tn ("MBLC" <> hh), 1)])
          (inline (Constr 0 [Constr 1 [Constr 0 [header, I 1_700_000_000_000, B (bytes 32 0xdc), none, none]], none]))
          Nothing

s2Params :: CurrencySymbol -> [Data]
s2Params thread = [B nextHash, B (symbolBytes thread)]

-- Step 1 ----------------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let wPhas = singleLeafRoot (serialise wOutRef) (serialise infoGood)
      wRoot = countedRoot 0 wPhas 1
      evRoot = bytes 32 0x71
      trRoot = bytes 32 0x72
      hdr =
        Constr
          0
          [ B emptyRoot
          , B emptyRoot
          , B wRoot -- 2 withdrawals_root
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B trRoot -- 6 transition_trace_root
          , B evRoot -- 7 event_to_step_root
          , B emptyRoot
          , I 1 -- 9 withdrawal_count
          , I 0
          , I 0
          , I 0
          , I 1 -- 13 total_event_count
          , I 1 -- 14 transition_step_count
          , I 0
          , I 1_000
          , I 2_000
          , I 10
          , I 0
          , I 44
          , I 155_381
          , I 0
          , B (hash28 0x00)
          , B (hash28 0x01)
          , I 1
          ]
      hh = blake224 (serialise hdr)
      name = BS.pack cat4 <> hh
      badCatName = BS.pack [0, 0, 0, 0x04] <> hh
      wMem = Constr 0 [Constr 0 [], B wRoot, B wPhas, I 1, wOutRef, infoGood, List []]
      payloadD = Constr 0 [wMem]
      outSt = Constr 0 [B hh, wOutRef, B (blake (serialise infoGood)), boolD True, B evRoot, I 1, B trRoot, I 1]
      params = step1Params threadCs
      mkTx tName refs outS =
        emptyTx
          { inputs = [threadIn tName (stepDatum none)]
          , referenceInputs = refs
          , outputs = [nextOut nextHash tName (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed i o hi bi ev = Constr 1 [Constr 0 [I i, I o, I hi, I bi, ev]]
      baseRefs = [hubRefInLocal, blockRefInLocal hdr]
      goodTx = mkTx name baseRefs outSt
      structRef = refAt 0x60 0
      structRefIn = TxInInfo structRef (TxOut (scriptAddress nextHash) (adaValue 2_000_000) (inline payloadD) Nothing)
      structTx = mkTx name (baseRefs <> [structRefIn]) outSt
      badCatTx = mkTx badCatName baseRefs outSt
      wrongStateTx = mkTx name baseRefs (Constr 0 [B hh, wOutRef, B (blake (serialise infoGood)), boolD False, B evRoot, I 1, B trRoot, I 1])
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in mkRed i o (refAtIdx tx hubRef) (refAtIdx tx blockRef) (inlineEv payloadD))
   in [ spend params "InlineEvidence: valid committed withdrawal" Accept goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) (refAtIdx goodTx hubRef) (refAtIdx goodTx blockRef) (inlineEv payloadD))
      , spend params "StructuredEvidence: reference payload resolves" Accept structTx (mkRed (inputAt structTx) (outputAtAddr (scriptAddress nextHash) structTx) (refAtIdx structTx hubRef) (refAtIdx structTx blockRef) (structRefEv (refAtIdx structTx structRef)))
      , spend params "wrong category id rejected" Reject badCatTx (mkRed (inputAt badCatTx) (outputAtAddr (scriptAddress nextHash) badCatTx) (refAtIdx badCatTx hubRef) (refAtIdx badCatTx blockRef) (inlineEv payloadD))
      , spend params "wrong claimed_valid rejected" Reject wrongStateTx (mkRed (inputAt wrongStateTx) (outputAtAddr (scriptAddress nextHash) wrongStateTx) (refAtIdx wrongStateTx hubRef) (refAtIdx wrongStateTx blockRef) (inlineEv payloadD))
      ]
        <> cancelCases step1Params name none
        <> continueSkeleton

-- Step 2 ----------------------------------------------------------------------

step02Cases :: [Case]
step02Cases =
  let hh = hash28 0x14
      name = BS.pack cat4 <> hh
      preRoot = bytes 32 0x11
      postRoot = bytes 32 0x22
      evKey = Constr 0 [wOutRef] -- WithdrawalEventKey
      mkTrace phaseTag =
        let evVal = Constr 0 [I 0, Constr phaseTag []]
            trVal = Constr 0 [I 1, I 0, evKey, Constr phaseTag [], B preRoot, B postRoot, I 0, I 0]
            evPhas = singleLeafRoot (serialise evKey) (serialise evVal)
            trPhas = singleLeafRoot (serialise (I 0)) (serialise trVal)
            evRoot = countedRoot 5 evPhas 1
            trRoot = countedRoot 4 trPhas 1
            evMem = Constr 0 [Constr 5 [], B evRoot, B evPhas, I 1, evKey, evVal, List []]
            trMem = Constr 0 [Constr 4 [], B trRoot, B trPhas, I 1, I 0, trVal, List []]
            inSt = Constr 0 [B hh, wOutRef, B (blake (serialise infoGood)), boolD True, B evRoot, I 1, B trRoot, I 1]
         in (inSt, evMem, trMem)
      (inStGood, evMemGood, trMemGood) = mkTrace 0
      (inStDeposit, evMemDep, trMemDep) = mkTrace 3
      outSt = Constr 0 [B hh, wOutRef, B (blake (serialise infoGood)), boolD True, B preRoot]
      params = s2Params threadCs
      mkTx inSt outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut nextHash name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed i o payload = Constr 1 [Constr 0 [I i, I o, inlineEv payload]]
      goodPayload = Constr 0 [infoGood, evMemGood, trMemGood]
      goodTx = mkTx inStGood outSt
      depTx = mkTx inStDeposit outSt
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in mkRed i o goodPayload)
   in [ spend params "valid withdrawal trace coordinate" Accept goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) goodPayload)
      , spend params "non-withdrawal phase (Deposit) rejected" Reject depTx (mkRed (inputAt depTx) (outputAtAddr (scriptAddress nextHash) depTx) (Constr 0 [infoGood, evMemDep, trMemDep]))
      , spend params "substituted withdrawal_info rejected" Reject goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) (Constr 0 [infoBadTag, evMemGood, trMemGood]))
      , spend params "substituted pre_utxos_root rejected" Reject (mkTx inStGood (Constr 0 [B hh, wOutRef, B (blake (serialise infoGood)), boolD True, B postRoot])) (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) goodPayload)
      ]
        <> cancelCases s2Params name (some inStGood)
        <> continueSkeleton

-- Step 3 ----------------------------------------------------------------------

step03Cases :: [Case]
step03Cases =
  let hh = hash28 0x14
      name = BS.pack cat4 <> hh
      inKey = inputItem (bytes 32 0x01) 0
      (descCborGood, valSizeGood, cntGood, frontGood) = mkDescFull False wVkh 1_500_000 []
      (descCborScript, valSizeSc, cntSc, frontSc) = mkDescFull True wVkh 1_500_000 []
      rootGood = singleLeafRoot inKey descCborGood
      rootScript = singleLeafRoot inKey descCborScript
      bodyHash = blake (serialise bodyValid)
      mkInSt info root = Constr 0 [B hh, wOutRef, B (blake (serialise info)), boolD True, B root]
      mkOutSt pres sigOk vs love cnt front =
        Constr 0 [B hh, wOutRef, B bodyHash, boolD True, boolD pres, boolD sigOk, I vs, I love, I cnt, B front]
      params = s2Params threadCs
      mkTx inSt outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut nextHash name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed i o info ev = Constr 1 [Constr 0 [I i, I o, inlineEv (Constr 0 [info, ev])]]
      evPres d = Constr 0 [B d, List []]
      evAbs = Constr 1 [List []]
      inGood = mkInSt infoGood rootGood
      outGood = mkOutSt True True valSizeGood 1_500_000 cntGood frontGood
      goodTx = mkTx inGood outGood
      infoBadSig = mkInfo bodyValid wVk wSigBad 0
      inBadSig = mkInSt infoBadSig rootGood
      outBadSig = mkOutSt True False valSizeGood 1_500_000 cntGood frontGood
      badSigTx = mkTx inBadSig outBadSig
      inSc = mkInSt infoGood rootScript
      outSc = mkOutSt True False valSizeSc 1_500_000 cntSc frontSc
      scTx = mkTx inSc outSc
      inAbs = mkInSt infoGood emptyRoot
      outAbs = mkOutSt False False 0 0 0 ""
      absTx = mkTx inAbs outAbs
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in mkRed i o infoGood (evPres descCborGood))
   in [ spend params "PresentLedgerOutput: valid Ed25519 signature -> owner_signature_valid=True" Accept goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) infoGood (evPres descCborGood))
      , spend params "PresentLedgerOutput: bad Ed25519 signature -> owner_signature_valid=False" Accept badSigTx (mkRed (inputAt badSigTx) (outputAtAddr (scriptAddress nextHash) badSigTx) infoBadSig (evPres descCborGood))
      , spend params "PresentLedgerOutput: script-locked output -> owner_signature_valid=False" Accept scTx (mkRed (inputAt scTx) (outputAtAddr (scriptAddress nextHash) scTx) infoGood (evPres descCborScript))
      , spend params "AbsentLedgerOutput: empty ledger -> output_present=False" Accept absTx (mkRed (inputAt absTx) (outputAtAddr (scriptAddress nextHash) absTx) infoGood evAbs)
      , spend params "PresentLedgerOutput: false sig=True on bad sig rejected" Reject (mkTx inBadSig outGood) (mkRed (inputAt badSigTx) (outputAtAddr (scriptAddress nextHash) badSigTx) infoBadSig (evPres descCborGood))
      , spend params "AbsentLedgerOutput on present root rejected" Reject (mkTx inGood outAbs) (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) infoGood evAbs)
      , spend params "PresentLedgerOutput on empty root rejected" Reject (mkTx inAbs outGood) (mkRed (inputAt absTx) (outputAtAddr (scriptAddress nextHash) absTx) infoGood (evPres descCborGood))
      ]
        <> cancelCases s2Params name (some inGood)
        <> continueSkeleton

-- Step 4 ----------------------------------------------------------------------

step04Cases :: [Case]
step04Cases =
  let hh = hash28 0x14
      name = BS.pack cat4 <> hh
      rate = preprodTesting.coinsPerUtxoByte
      emptyFront = maybe (error "emptyFront") id (frontierCommitment 0 (peaksOf []))
      pol1 = hash28 0xaa
      bPol1 = maybe (error "l2Policy") id (l2Policy pol1)
      (_, valSizeMulti, cntMulti, frontMulti) = mkDescFull False wVkh 2_000_000 [(bPol1 <> "tokA", 7), (bPol1 <> "tokB", 9)]
      multiVal = Map [(B "", Map [(B "", I 2_000_000)]), (B pol1, Map [(B "tokA", I 7), (B "tokB", I 9)])]
      bodyMulti = mkBody 2_000_000 multiVal l1EnterpriseAddr (Constr 0 [])
      bodyStakedHash = mkBody 1_500_000 (adaPairs 1_500_000) l1StakedAddr (Constr 1 [B (bytes 32 0x33)])
      bodyPointerInline = mkBody 1_500_000 (adaPairs 1_500_000) l1PointerAddr (Constr 2 [I 42])
      mkInSt body claimed pres sigOk vs love cnt front =
        Constr 0 [B hh, wOutRef, B (blake (serialise body)), boolD claimed, boolD pres, boolD sigOk, I vs, I love, I cnt, B front]
      mkOutSt claimed actual exactBytes =
        Constr 0 [B hh, wOutRef, boolD claimed, boolD actual, I exactBytes, I (rate * (160 + exactBytes))]
      params = s2Params threadCs
      mkTx inSt outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut nextHash name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed i o body = Constr 1 [Constr 0 [I i, I o, inlineEv (Constr 0 [body])]]
      -- Enterprise(29) + head(2) + 3 + valSize(5) + NoDatum(0) = 39 bytes
      inValidMistag = mkInSt bodyValid False True True 5 1_500_000 0 emptyFront
      outValidMistag = mkOutSt False True 39
      goodTx = mkTx inValidMistag outValidMistag
      -- Dust (1 lovelace) claimed valid -> actual False
      inDustMistag = mkInSt bodyDust True True True 5 1 0 emptyFront
      outDustMistag = mkOutSt True False 39
      dustTx = mkTx inDustMistag outDustMistag
      -- Multi-asset bridged policy match, claimed invalid -> actual True
      inMulti = mkInSt bodyMulti False True True valSizeMulti 2_000_000 cntMulti frontMulti
      outMulti = mkOutSt False True (34 + valSizeMulti)
      multiTx = mkTx inMulti outMulti
      -- Staked + DatumHash: 3 + 2 + 57 + 5 + 37 = 104 bytes
      inStaked = mkInSt bodyStakedHash False True True 5 1_500_000 0 emptyFront
      outStaked = mkOutSt False True 104
      stakedTx = mkTx inStaked outStaked
      -- Pointer(127->1, 128->2, 16384->3 => 29+6=35) + head(2) + 3 + 5 + InlineDatum(I 42 -> 5+1+2=8) = 53 bytes
      inPtr = mkInSt bodyPointerInline False True True 5 1_500_000 0 emptyFront
      outPtr = mkOutSt False True 53
      ptrTx = mkTx inPtr outPtr
      -- Honest valid (claimed=True, actual=True) must reject
      inHonest = mkInSt bodyValid True True True 5 1_500_000 0 emptyFront
      honestTx = mkTx inHonest (mkOutSt True True 39)
      -- Absent output claimed valid -> actual False
      inAbsent = mkInSt bodyValid True False False 0 0 0 ""
      outAbsent = mkOutSt True False 34
      absTx = mkTx inAbsent outAbsent
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in mkRed i o bodyValid)
   in [ spend params "valid withdrawal marked invalid -> mistag established" Accept goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) bodyValid)
      , spend params "unpayable dust marked valid -> mistag established" Accept dustTx (mkRed (inputAt dustTx) (outputAtAddr (scriptAddress nextHash) dustTx) bodyDust)
      , spend params "bridged multi-asset withdrawal marked invalid -> actual True" Accept multiTx (mkRed (inputAt multiTx) (outputAtAddr (scriptAddress nextHash) multiTx) bodyMulti)
      , spend params "staked + DatumHash exact_output_bytes = 104" Accept stakedTx (mkRed (inputAt stakedTx) (outputAtAddr (scriptAddress nextHash) stakedTx) bodyStakedHash)
      , spend params "pointer + InlineDatum exact_output_bytes = 53" Accept ptrTx (mkRed (inputAt ptrTx) (outputAtAddr (scriptAddress nextHash) ptrTx) bodyPointerInline)
      , spend params "absent output marked valid -> mistag established" Accept absTx (mkRed (inputAt absTx) (outputAtAddr (scriptAddress nextHash) absTx) bodyValid)
      , spend params "honestly tagged valid withdrawal rejected" Reject honestTx (mkRed (inputAt honestTx) (outputAtAddr (scriptAddress nextHash) honestTx) bodyValid)
      , spend params "substituted withdrawal_body rejected" Reject goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) bodyDust)
      ]
        <> cancelCases s2Params name (some inValidMistag)
        <> continueSkeleton

-- Step 5 (Finalizer) ----------------------------------------------------------

step05Params :: CurrencySymbol -> [Data]
step05Params t = [B (symbolBytes t), B (symbolBytes roles.proofPolicy), toData roles.proofAddress]

step05Cases :: [Case]
step05Cases =
  let hh = hash28 0x14
      name = BS.pack cat4 <> hh
      badCatName = BS.pack [0, 0, 0, 0x04] <> hh
      stGood = Constr 0 [B hh, wOutRef, boolD True, boolD False, I 39, I 857_690]
      stSame = Constr 0 [B hh, wOutRef, boolD True, boolD True, I 39, I 857_690]
      stZeroBytes = Constr 0 [B hh, wOutRef, boolD False, boolD True, I 0, I 857_690]
      stBadHdr = Constr 0 [B (hash28 0xee), wOutRef, boolD True, boolD False, I 39, I 857_690]
      params = step05Params threadCs
      mkTx tName st = finalizeBaseTx tName (some st) []
      mkRed tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]]
      txGood = mkTx name stGood
      txSame = mkTx name stSame
      txZero = mkTx name stZeroBytes
      txBadHdr = mkTx name stBadHdr
      txBadCat = mkTx badCatName stGood
   in [ spend params "established mistag finalizes" Accept txGood (mkRed txGood)
      , spend params "claimed == actual rejected" Reject txSame (mkRed txSame)
      , spend params "exact_output_bytes == 0 rejected" Reject txZero (mkRed txZero)
      , spend params "header hash mismatch rejected" Reject txBadHdr (mkRed txBadHdr)
      , spend params "wrong category id rejected" Reject txBadCat (mkRed txBadCat)
      ]
        <> cancelCases step05Params name (some stGood)
        <> finalizeChecks params name (some stGood) [] (\i o r -> Constr 1 [Constr 0 [I i, I o, I r]])

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "withdrawal_mistag"
    [ differentialPort ledger "fraud_proofs/withdrawal_mistag/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_02.main.else" (purposeCases (s2Params threadCs))
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_03.main.spend" step03Cases
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_03.main.else" (purposeCases (s2Params threadCs))
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_04.main.spend" step04Cases
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_04.main.else" (purposeCases (s2Params threadCs))
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_05.main.spend" step05Cases
    , differentialPort ledger "fraud_proofs/withdrawal_mistag/step_05.main.else" (purposeCases (step05Params threadCs))
    ]
