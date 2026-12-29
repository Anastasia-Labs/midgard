{-# LANGUAGE OverloadedStrings #-}

{- | Kernel probe tests for K158 across all 7 Aiken modules:

* @cek_semantic_chain_v1@ (12 probes covering @cek-semantic-chain@,
  @cek-core-witness@, @cek-selection-witness@, @cek-selection-yield@, plus
  direct D2 same-name sibling-thread rejection tests for 'pcontinueCore' and
  'pcontinueLoop');
* @cek_staged_blob_v1.branch_root_v1@ + @cek_staged_blob_v1_ext@ (6 probes
  completing 100% of @cek-staged-blob-v1@);
* @cek_staged_integer_v1@ (25 probes covering 100% of @cek-staged-integer-v1@
  and @cek-staged-integer-cbor-v1@).

Expected slots use the independent V1 model and the V2 additions below.
-}
module Kernels.CekStaged1 (tests) where

import Control.Applicative ((<|>))
import Data.Bits (bit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.CekStaged1Model
import Midgard.Env (preprodTesting)
import Midgard.Lib.Cek.SemanticChain
import Midgard.Lib.Cek.Staged.Blob
import Midgard.Lib.Cek.Staged.Integer
import Midgard.Lib.Context (txInputs, txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (pat, pcaseList, pcheck, pconstr, pconstrFields, pconstrOf, pfieldsN, pguard, pnoMore, pnonEmpty)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Scripts (compiled)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  ScriptPurpose (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), adaValue, emptyTx, spendingContext, value)

-- Helpers ----------------------------------------------------------------------

c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

boolOut :: Term s PBool -> Term s PData
boolOut b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

intOut :: Term s PInteger -> Term s PData
intOut x = pI x

bsOut :: Term s PByteString -> Term s PData
bsOut x = pB x

bsAt :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
bsAt i a = pasByteStr # pat i a

intAt :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intAt i a = pasInt # pat i a

listAt :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
listAt i a = pasList # pat i a

unboxRuns :: Term s (PBuiltinList PData :--> PBuiltinList (PBuiltinList PByteString))
unboxRuns = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) (\h t -> pconsBuiltin # (punboxBSList # (pasList # h)) # (self # t))

boxRuns :: Term s (PBuiltinList (PBuiltinList PByteString) :--> PBuiltinList PData)
boxRuns = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) (\h t -> pconsBuiltin # (plistData # (pboxBSList # h)) # (self # t))

-- Test tree --------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K158 CEK semantic chain, staged blob & staged integer"
    [ semanticChainProbes ledger
    , d2SemanticChainTests
    , stagedBlobProbes ledger
    , stagedIntegerProbes ledger
    ]

-- 1. CEK semantic chain, core/selection witness & selection yield (12 probes) --

semanticChainProbes :: Ledger -> TestTree
semanticChainProbes ledger =
  let wit1 = Constr 6 []
      wit1H = blake (serialiseD wit1)
      wit2 = Constr 0 [I 7]
      bound0 = coreBoundD wit1H 6 0 0 (I 10)
      bound1 = coreBoundD wit1H 6 0 1 (I 20)
      expiryHeaderD = Constr 0 [I 1000, B (BS.replicate 28 0xde), B (BS.replicate 28 0xee)]
      altExpiryHeaderD = Constr 0 [I 1000, B (BS.replicate 28 0xdf), B (BS.replicate 28 0xee)]
      stepDatum3D :: ByteString -> Maybe Data -> Data
      stepDatum3D p m = Constr 0 [B p, case m of Just d -> Constr 0 [d]; Nothing -> Constr 1 [], expiryHeaderD]
      stepDatum3AltD :: ByteString -> Maybe Data -> Data
      stepDatum3AltD p m = Constr 0 [B p, case m of Just d -> Constr 0 [d]; Nothing -> Constr 1 [], altExpiryHeaderD]
      step0 = stepDatum3D proverBS (Just bound0)
      step1 = stepDatum3D proverBS (Just bound1)
      step1AltExp = stepDatum3AltD proverBS (Just bound1)
      step0Legacy2 = stepDatumD proverBS (Just bound0)
      step1Legacy2 = stepDatumD proverBS (Just bound1)
      stepNone = stepDatum3D proverBS Nothing
      act0 = armActionD 0 0 wit1
      actBadWit = armActionD 0 0 wit2

      -- ContinueLoop fixtures (target_end = 10)
      loopInner = Constr 0 [I 99]
      loopBound0 = coreBoundD wit1H 30 8 2 loopInner
      loopBoundMid = coreBoundD wit1H 30 8 2 (Constr 1 [loopInner, I 4, I 4])
      loopBoundMid2 = coreBoundD wit1H 30 8 2 (Constr 1 [loopInner, I 7, I 7])
      loopBoundDone = coreBoundD wit1H 30 8 3 loopInner
      loopStep0 = stepDatum3D proverBS (Just loopBound0)
      loopStepMid = stepDatum3D proverBS (Just loopBoundMid)
      loopStepMid2 = stepDatum3D proverBS (Just loopBoundMid2)
      loopStepDone = stepDatum3D proverBS (Just loopBoundDone)
      loopStepMidAltExp = stepDatum3AltD proverBS (Just loopBoundMid)

      -- Selection dispatch fixtures
      dispIn =
        TxInInfo
          ownRefV3
          TxOut
            { txOutAddress = Address (ScriptCredential dispScriptHash) Nothing
            , txOutValue = adaValue 2_000_000
            , txOutDatum = OutputDatum (Datum (Builtins.dataToBuiltinData sampleSemanticDatumD))
            , txOutReferenceScript = Nothing
            }
      dispInNoDat =
        TxInInfo
          ownRefV3
          TxOut
            { txOutAddress = Address (ScriptCredential dispScriptHash) Nothing
            , txOutValue = adaValue 2_000_000
            , txOutDatum = NoOutputDatum
            , txOutReferenceScript = Nothing
            }
      dispIn2 =
        TxInInfo
          (refOf 2)
          TxOut
            { txOutAddress = Address (ScriptCredential dispScriptHash) Nothing
            , txOutValue = adaValue 2_000_000
            , txOutDatum = OutputDatum (Datum (Builtins.dataToBuiltinData sampleSemanticDatumD))
            , txOutReferenceScript = Nothing
            }
      otherIn = otherInput 5
      otherInAfterOwn =
        TxInInfo
          (TxOutRef (TxId (toBuiltin (BS.replicate 32 0xee))) 0)
          TxOut
            { txOutAddress = Address (PubKeyCredential proverPkh) Nothing
            , txOutValue = adaValue 2_000_000
            , txOutDatum = NoOutputDatum
            , txOutReferenceScript = Nothing
            }
      dispRed = (Spending ownRefV3, Constr 1 [sampleSelectionActionD])
      cancelRed = (Spending ownRefV3, Constr 0 [I 0, I 0])

      -- Compute witness samples
      h1 = BS.replicate 32 0x01
      h2 = BS.replicate 32 0x02
      validComputes =
        [ ("tag 0 ComputeVariable", Constr 0 [I 3])
        , ("tag 1 ComputeConstant", Constr 1 [B h1])
        , ("tag 2 ComputeLambda", Constr 2 [B h1])
        , ("tag 3 ComputeDelay", Constr 3 [B h1])
        , ("tag 4 ComputeApplication", Constr 4 [B h1, B h2])
        , ("tag 5 ComputeForce", Constr 5 [B h1])
        , ("tag 6 ComputeError", Constr 6 [])
        , ("tag 7 ComputeBuiltin", Constr 7 [I 0])
        , ("tag 8 ComputeConstrEmpty", Constr 8 [I 2])
        , ("tag 9 ComputeConstrNonEmpty", Constr 9 [I 1, I 2, B h1, B h2])
        , ("tag 10 ComputeCase", Constr 10 [B h1, I 2, B h2])
        , ("tag 40 ComputeContextConstant", Constr 40 [B h1])
        ]

      -- BuiltinSuccess samples
      bsRaw30 = Constr 30 [I 0, List [head sampleValWitnesses], sampleValWitnesses !! 2]
      bsRaw31 = Constr 31 [I 45, List [sampleValWitnesses !! 1], head sampleValWitnesses, I 77]
      bsRaw32 = Constr 32 [I 38, List [sampleValWitnesses !! 1], sampleValWitnesses !! 1, Constr 0 []]
      bsExp30 = Constr 0 [I 0, List [head sampleValWitnesses], sampleValWitnesses !! 2, Constr 0 []]
      bsExp31 = Constr 0 [I 45, List [sampleValWitnesses !! 1], head sampleValWitnesses, I 77]
      bsExp32 = Constr 0 [I 38, List [sampleValWitnesses !! 1], sampleValWitnesses !! 1, Constr 0 []]

      -- Probe-side loop_advance matching cek_semantic_chain_v1.ak
      ploopAdvance :: Term s PInteger -> Term s PData -> Term s (PMaybe (PPair PInteger PData)) -> Term s PInteger -> Term s (PMaybe PData)
      ploopAdvance targetEnd _inner from end =
        plet
          ( pmatch from $ \case
              PNothing -> 0
              PJust p -> pmatch p $ \case
                PPair cursor st -> pguard (cursor #== (pasInt # st)) cursor
          )
          $ \prev ->
            pguard (prev #< end) $
              pif
                (end #< targetEnd)
                (pcon (PJust (pI end)))
                (pguard (end #== targetEnd) (pcon PNothing))
      unpackStepDatum :: Term s PData -> (Term s PData -> Term s PData -> Term s PData -> Term s r) -> Term s r
      unpackStepDatum stepD k =
        pfieldsN 3 (pconstrFields stepD) $ \case
          [proverD, stateOptD, expHdrD] -> \more ->
            pnoMore more $
              pconstr stateOptD $ \oTag oFs ->
                pguard (oTag #== 0) $
                  pnonEmpty oFs $ \bound moreO ->
                    pnoMore moreO (k proverD expHdrD bound)
          _ -> \_ -> perror
      continueCoreScript =
        compiled $ plam $ \args ctx ->
          let tx = pconstrFields (pat 0 (pconstrFields ctx))
              a = pasList # args
           in boolOut $
                unpackStepDatum (pat 2 a) $ \proverD expHdrD bound ->
                  pcontinueCoreUnpacked preprodTesting (bsAt 0 a) (bsAt 1 a) proverD expHdrD bound (pat 3 a) (intAt 4 a) (pat 5 a) (pat 6 a) tx
      continueLoopScript =
        compiled $ plam $ \args ctx ->
          let tx = pconstrFields (pat 0 (pconstrFields ctx))
              a = pasList # args
           in boolOut $
                unpackStepDatum (pat 2 a) $ \proverD expHdrD bound ->
                  pcontinueLoopUnpacked
                    preprodTesting
                    (bsAt 0 a)
                    (bsAt 1 a)
                    proverD
                    expHdrD
                    bound
                    (pat 3 a)
                    (intAt 4 a)
                    (pat 5 a)
                    tx
                    (ploopAdvance (intAt 6 a))
      -- A large tag must fail even if its low bits name a valid slot.
      semanticCases model =
        [ c ("tag " <> show t) [I t] (maybe Fails (Returns . I) (model t))
        | t <- [-1 .. 101] <> [negate (bit 128), bit 64 + 29, bit 128]
        ]
      v2Slots =
        [(28, 3), (60, 7), (67, 7)]
          <> zip [87 .. 100] [16, 14, 2, 2, 14, 13, 13, 15, 15, 17, 17, 5, 17, 15]
      semanticGroupV2Model t = lookup t v2Slots <|> semanticGroupModel t
      coreGroupV2Script =
        compiled $ plam $ \args ->
          let a = pasList # args
           in intOut (pcoreGroupV2 # intAt 0 a # pat 1 a)
      checkDirect script label args mTx want = testCase label $ do
        let evalArgs = case mTx of
              Nothing -> [List args]
              Just mkTx ->
                let t = (mkTx emptyTx) {redeemers = [(Spending ownRefV3, I 0)]}
                 in [List args, toData (spendingContext t ownRefV3)]
            got = case fst (evaluated script evalArgs) of
              Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData d)) -> Just d
              _ -> Nothing
        case want of
          Returns expected -> assertBool (label <> ": expected " <> show expected <> ", got " <> show got) (got == Just expected)
          Fails -> assertBool (label <> ": expected failure, got " <> show got) (got == Nothing)
          Succeeds -> assertBool (label <> ": unexpected Succeeds in direct test") False
   in testGroup
        "cek_semantic_chain_v1"
        [ probe
            ledger
            "cek_semantic_chain_v1.witness_is_bound.mint"
            (plam $ \a -> pnonEmpty a $ \b rest -> pnonEmpty rest $ \w _ -> boolOut (pwitnessIsBound # b # w))
            [ c "matching witness true" [bound0, wit1] (Returns (boolD True))
            , c "mismatched witness false" [bound0, wit2] (Returns (boolD False))
            , c "cost: witness_is_bound" [bound0, wit1] (Returns (boolD True))
            ]
        , testGroup
            "cek_semantic_chain_v1.continue_core (3-field StepDatum)"
            [ checkDirect continueCoreScript "sole input pays fee up to cap -> true" [B nextScriptBS, B threadPolicyBS, step0, act0, I 0, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 2_500_000 500_000 step0 step1 [proverPkh] [])) (Returns (boolD True))
            , checkDirect continueCoreScript "multi-input preserves lovelace -> true" [B nextScriptBS, B threadPolicyBS, step0, act0, I 0, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 500_000 step0 step1 [proverPkh] [otherInAfterOwn])) (Returns (boolD True))
            , checkDirect continueCoreScript "wrong output script hash -> false" [B nextScriptBS, B threadPolicyBS, step0, act0, I 0, I 20, ownRefD] (Just (mkContinueCoreTx inScriptHash 3_000_000 3_000_000 500_000 step0 step1 [proverPkh] [])) (Returns (boolD False))
            , checkDirect continueCoreScript "wrong output facts -> false" [B nextScriptBS, B threadPolicyBS, step0, act0, I 0, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 500_000 step0 step0 [proverPkh] [])) (Returns (boolD False))
            , checkDirect continueCoreScript "mutated expiry header fails" [B nextScriptBS, B threadPolicyBS, step0, act0, I 0, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 500_000 step0 step1AltExp [proverPkh] [])) Fails
            , checkDirect continueCoreScript "legacy 2-field StepDatum fails" [B nextScriptBS, B threadPolicyBS, step0Legacy2, act0, I 0, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 500_000 step0Legacy2 step1Legacy2 [proverPkh] [])) Fails
            , checkDirect continueCoreScript "missing prover signature fails" [B nextScriptBS, B threadPolicyBS, step0, act0, I 0, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 500_000 step0 step1 [] [])) Fails
            , checkDirect continueCoreScript "wrong expected_progress fails" [B nextScriptBS, B threadPolicyBS, step0, act0, I 1, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 500_000 step0 step1 [proverPkh] [])) Fails
            , checkDirect continueCoreScript "unbound witness fails" [B nextScriptBS, B threadPolicyBS, step0, actBadWit, I 0, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 500_000 step0 step1 [proverPkh] [])) Fails
            , checkDirect continueCoreScript "None step.data fails" [B nextScriptBS, B threadPolicyBS, stepNone, act0, I 0, I 20, ownRefD] (Just (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 500_000 stepNone step1 [proverPkh] [])) Fails
            ]
        , testGroup
            "cek_semantic_chain_v1.core_group_v2 (arm 41 staged memory route)"
            [ checkDirect coreGroupV2Script "mode 1 arm 41 empty fields -> 11" [I 1, Constr 41 []] Nothing (Returns (I 11))
            , checkDirect coreGroupV2Script "mode 1 arm 41 Constr 0 material -> 11" [I 1, Constr 41 [I 0, Constr 0 []]] Nothing (Returns (I 11))
            , checkDirect coreGroupV2Script "mode 1 arm 41 Constr 1 staged marker -> 15" [I 1, Constr 41 [I 0, Constr 1 []]] Nothing (Returns (I 15))
            , checkDirect coreGroupV2Script "mode 1 arm 41 Constr 2 invalid material fails" [I 1, Constr 41 [I 0, Constr 2 []]] Nothing Fails
            ]
        , probe
            ledger
            "cek_semantic_chain_v1.core_group.mint"
            (plam $ \a -> intOut (pcoreGroup # intAt 0 a # pat 1 a))
            [ c "mode 0 arm 0 -> 0" [I 0, Constr 0 [I 1]] (Returns (I (coreGroupModel 0 0 Nothing)))
            , c "mode 0 arm 40 -> 0" [I 0, Constr 40 [B h1]] (Returns (I (coreGroupModel 0 40 Nothing)))
            , c "mode 0 arm 11 fails" [I 0, Constr 11 []] Fails
            , c "mode 2 arm 12 -> 1" [I 2, Constr 12 []] (Returns (I (coreGroupModel 2 12 Nothing)))
            , c "mode 1 arm 13 -> 1" [I 1, Constr 13 [I 0]] (Returns (I (coreGroupModel 1 13 Nothing)))
            , c "mode 1 arm 41 -> 11" [I 1, Constr 41 []] (Returns (I (coreGroupModel 1 41 Nothing)))
            , c "mode 6 arm 28 -> 1" [I 6, Constr 28 []] (Returns (I (coreGroupModel 6 28 Nothing)))
            , c "mode 7 arm 29 -> 1" [I 7, Constr 29 []] (Returns (I (coreGroupModel 7 29 Nothing)))
            , c "mode 8 arm 34 -> 2" [I 8, Constr 34 []] (Returns (I (coreGroupModel 8 34 Nothing)))
            , c "mode 3 arm 30 tag 0 -> 3" [I 3, Constr 30 [I 0, List [], I 0]] (Returns (I (coreGroupModel 3 30 (Just 0))))
            , c "mode 3 arm 30 tag 29 -> 4" [I 3, Constr 30 [I 29, List [], I 0]] (Returns (I (coreGroupModel 3 30 (Just 29))))
            , c "mode 3 arm 30 tag 52 -> 3" [I 3, Constr 30 [I 52, List [], I 0]] (Returns (I (coreGroupModel 3 30 (Just 52))))
            , c "mode 3 arm 30 tag 53 -> 3" [I 3, Constr 30 [I 53, List [], I 0]] (Returns (I (coreGroupModel 3 30 (Just 53))))
            , c "mode 3 arm 30 tag 69 -> 4" [I 3, Constr 30 [I 69, List [], I 0]] (Returns (I (coreGroupModel 3 30 (Just 69))))
            , c "mode 3 arm 30 tag 86 -> 3" [I 3, Constr 30 [I 86, List [], I 0]] (Returns (I (coreGroupModel 3 30 (Just 86))))
            , c "mode 3 arm 30 tag 87 -> 13" [I 3, Constr 30 [I 87, List [], I 0]] (Returns (I (coreGroupModel 3 30 (Just 87))))
            , c "mode 3 arm 31 -> 5" [I 3, Constr 31 []] (Returns (I (coreGroupModel 3 31 Nothing)))
            , c "mode 3 arm 32 -> 6" [I 3, Constr 32 []] (Returns (I (coreGroupModel 3 32 Nothing)))
            , c "mode 3 arm 36 -> 7" [I 3, Constr 36 []] (Returns (I (coreGroupModel 3 36 Nothing)))
            , c "mode 3 arm 37 -> 8" [I 3, Constr 37 []] (Returns (I (coreGroupModel 3 37 Nothing)))
            , c "mode 3 arm 38 tag 3 -> 9" [I 3, Constr 38 [I 3, List []]] (Returns (I (coreGroupModel 3 38 (Just 3))))
            , c "mode 3 arm 38 tag 59 -> 12" [I 3, Constr 38 [I 59, List []]] (Returns (I (coreGroupModel 3 38 (Just 59))))
            , c "mode 3 arm 38 tag 66 -> 12" [I 3, Constr 38 [I 66, List []]] (Returns (I (coreGroupModel 3 38 (Just 66))))
            , c "mode 3 arm 38 tag 87 -> 14" [I 3, Constr 38 [I 87, List []]] (Returns (I (coreGroupModel 3 38 (Just 87))))
            , c "mode 3 arm 39 -> 10" [I 3, Constr 39 []] (Returns (I (coreGroupModel 3 39 Nothing)))
            , c "mode 4 fails" [I 4, Constr 0 []] Fails
            , c "mode 3 arm 33 fails" [I 3, Constr 33 []] Fails
            , c "cost: mode 3 arm 30 tag 29" [I 3, Constr 30 [I 29, List [], I 0]] (Returns (I 4))
            , c "cost: mode 3 arm 38 tag 87" [I 3, Constr 38 [I 87, List []]] (Returns (I 14))
            ]
        , probe
            ledger
            "cek_semantic_chain_v1.decode_builtin_success.mint"
            (plam $ \a -> pdecodeBuiltinSuccess # intAt 0 a # pat 1 a)
            [ c "arm 30 direct" [I 30, bsRaw30] (Returns bsExp30)
            , c "arm 31 semantic" [I 31, bsRaw31] (Returns bsExp31)
            , c "arm 32 map start" [I 32, bsRaw32] (Returns bsExp32)
            , c "arm 30 with material fails" [I 30, bsRaw31] Fails
            , c "arm 31 without material fails" [I 31, bsRaw30] Fails
            , c "bad ValueWitness tag 4 fails" [I 30, Constr 30 [I 0, List [Constr 4 []], head sampleValWitnesses]] Fails
            , c "cost: arm 31 semantic" [I 31, bsRaw31] (Returns bsExp31)
            ]
        , probe
            ledger
            "cek_semantic_chain_v1.semantic_group.mint"
            (plam $ \a -> intOut (psemanticGroup # intAt 0 a))
            ( semanticCases semanticGroupModel
                <> [ c "cost: tag 80 (writeBits)" [I 80] (Returns (I 12))
                   , c "cost: tag 73 (intToBs)" [I 73] (Returns (I 11))
                   ]
            )
        , probe
            ledger
            "cek_semantic_chain_v2.semantic_group.mint"
            (plam $ \a -> intOut (psemanticGroupV2 # intAt 0 a))
            (semanticCases semanticGroupV2Model)
        , probe
            ledger
            "cek_semantic_chain_v1.semantic_item.mint"
            (plam $ \a -> psemanticItem # pat 0 a # pat 1 a)
            [ c "valid arm 31 replaces args and result"
                [coreBoundD wit1H 31 5 1 sampleSemRootsD, bsRaw31]
                (Returns (Constr 0 [I 45, List [head sampleValWitnesses], sampleValWitnesses !! 2, I 77]))
            , c "wrong facts shape fails" [coreBoundD wit1H 31 5 1 (I 0), bsRaw31] Fails
            , c "cost: semantic_item"
                [coreBoundD wit1H 31 5 1 sampleSemRootsD, bsRaw31]
                (Returns (Constr 0 [I 45, List [head sampleValWitnesses], sampleValWitnesses !! 2, I 77]))
            ]
        , probe
            ledger
            "cek_semantic_chain_v1.map_item.mint"
            (plam $ \a -> pmapItem # pat 0 a # pat 1 a)
            [ c "valid arm 32 replaces args and result"
                [coreBoundD wit1H 32 6 1 sampleMapProjD, bsRaw32]
                (Returns (Constr 0 [I 38, List [sampleValWitnesses !! 1], sampleValWitnesses !! 3, Constr 0 []]))
            , c "wrong facts shape fails" [coreBoundD wit1H 32 6 1 (Constr 1 []), bsRaw32] Fails
            , c "cost: map_item"
                [coreBoundD wit1H 32 6 1 sampleMapProjD, bsRaw32]
                (Returns (Constr 0 [I 38, List [sampleValWitnesses !! 1], sampleValWitnesses !! 3, Constr 0 []]))
            ]
        , testGroup
            "cek_semantic_chain_v1.continue_loop (3-field StepDatum)"
            [ checkDirect continueLoopScript "first hop loops to self with LoopFacts -> true" [B nextScriptBS, B threadPolicyBS, loopStep0, loopActionD 0 0 wit1 4, I 2, ownRefD, I 10] (Just (mkContinueLoopTx inScriptHash 3_000_000 2_800_000 200_000 loopStep0 loopStepMid [proverPkh] [])) (Returns (boolD True))
            , checkDirect continueLoopScript "middle hop continues from LoopFacts to self -> true" [B nextScriptBS, B threadPolicyBS, loopStepMid, loopActionD 0 0 wit1 7, I 2, ownRefD, I 10] (Just (mkContinueLoopTx inScriptHash 3_000_000 3_000_000 200_000 loopStepMid loopStepMid2 [proverPkh] [])) (Returns (boolD True))
            , checkDirect continueLoopScript "final hop restores inner facts and moves to next_script_hash -> true" [B nextScriptBS, B threadPolicyBS, loopStepMid, loopActionD 0 0 wit1 10, I 2, ownRefD, I 10] (Just (mkContinueLoopTx nextScriptHash 3_000_000 2_800_000 200_000 loopStepMid loopStepDone [proverPkh] [])) (Returns (boolD True))
            , checkDirect continueLoopScript "first hop with wrong expected progress fails" [B nextScriptBS, B threadPolicyBS, loopStep0, loopActionD 0 0 wit1 4, I 3, ownRefD, I 10] (Just (mkContinueLoopTx inScriptHash 3_000_000 2_800_000 200_000 loopStep0 loopStepMid [proverPkh] [])) Fails
            , checkDirect continueLoopScript "final hop with an unbound witness fails" [B nextScriptBS, B threadPolicyBS, loopStepMid, loopActionD 0 0 wit2 10, I 2, ownRefD, I 10] (Just (mkContinueLoopTx nextScriptHash 3_000_000 2_800_000 200_000 loopStepMid loopStepDone [proverPkh] [])) Fails
            , checkDirect continueLoopScript "loop hop to next_script_hash instead of self -> false" [B nextScriptBS, B threadPolicyBS, loopStep0, loopActionD 0 0 wit1 4, I 2, ownRefD, I 10] (Just (mkContinueLoopTx nextScriptHash 3_000_000 2_800_000 200_000 loopStep0 loopStepMid [proverPkh] [])) (Returns (boolD False))
            , checkDirect continueLoopScript "final hop to self instead of next_script_hash -> false" [B nextScriptBS, B threadPolicyBS, loopStepMid, loopActionD 0 0 wit1 10, I 2, ownRefD, I 10] (Just (mkContinueLoopTx inScriptHash 3_000_000 2_800_000 200_000 loopStepMid loopStepDone [proverPkh] [])) (Returns (boolD False))
            , checkDirect continueLoopScript "mutated expiry header on loop hop fails" [B nextScriptBS, B threadPolicyBS, loopStep0, loopActionD 0 0 wit1 4, I 2, ownRefD, I 10] (Just (mkContinueLoopTx inScriptHash 3_000_000 2_800_000 200_000 loopStep0 loopStepMidAltExp [proverPkh] [])) Fails
            , checkDirect continueLoopScript "non-advancing end <= cursor fails" [B nextScriptBS, B threadPolicyBS, loopStepMid, loopActionD 0 0 wit1 4, I 2, ownRefD, I 10] (Just (mkContinueLoopTx inScriptHash 3_000_000 2_800_000 200_000 loopStepMid loopStepMid2 [proverPkh] [])) Fails
            ]
        , probe
            ledger
            "cek_semantic_chain_v1.decode_compute.mint"
            (plam $ \a -> pdecodeCompute # pat 0 a)
            ( [c nm [w] (Returns w) | (nm, w) <- validComputes]
                <> [ c "unknown tag 11 fails" [Constr 11 []] Fails
                   , c "tag 6 extra field fails" [Constr 6 [I 0]] Fails
                   , c "tag 4 extra field fails" [Constr 4 [B h1, B h2, B h1]] Fails
                   , c "cost: ComputeConstrNonEmpty" [Constr 9 [I 1, I 2, B h1, B h2]] (Returns (Constr 9 [I 1, I 2, B h1, B h2]))
                   ]
            )
        , probe
            ledger
            "cek_semantic_chain_v1.decode_selection_auxiliary.mint"
            (plam $ \a -> pdecodeSelectionAuxiliary # pat 0 a)
            [ c "valid 16-field NativeExecutionScanWitness" [validSelectionAuxD] (Returns validSelectionAuxD)
            , c "wrong tag 10 fails" [Constr 10 []] Fails
            , c "wrong ChunkProof tag fails"
                [ case validSelectionAuxD of
                    Constr 11 fs -> Constr 11 (init fs ++ [Constr 1 []])
                    x -> x
                ]
                Fails
            , c "cost: decode_selection_auxiliary" [validSelectionAuxD] (Returns validSelectionAuxD)
            ]
        , probeWith
            ledger
            "cek_semantic_chain_v1.unique_selection_dispatch.mint"
            ( ofTransaction $ \tx a ->
                puniqueSelectionDispatch (bsAt 0 a) (pasList # pat txInputs tx) (pasMap # pat txRedeemers tx) $ \dat act ref ->
                  pconstrOf 0 [dat, act, ref]
            )
            [ ( c "unique match with non-matching input"
                  [B dispScriptBS]
                  (Returns (Constr 0 [sampleSemanticDatumD, sampleSelectionActionD, ownRefD]))
              , mkSelectionDispatchTx [otherIn, dispIn] [dispRed]
              )
            , ( c "no matching input fails" [B dispScriptBS] Fails
              , mkSelectionDispatchTx [otherIn] [dispRed]
              )
            , ( c "two matching inputs fails" [B dispScriptBS] Fails
              , mkSelectionDispatchTx [dispIn, dispIn2] [dispRed]
              )
            , ( c "Cancel redeemer fails" [B dispScriptBS] Fails
              , mkSelectionDispatchTx [dispIn] [cancelRed]
              )
            , ( c "NoDatum fails" [B dispScriptBS] Fails
              , mkSelectionDispatchTx [dispInNoDat] [dispRed]
              )
            , ( c "cost: unique_selection_dispatch"
                  [B dispScriptBS]
                  (Returns (Constr 0 [sampleSemanticDatumD, sampleSelectionActionD, ownRefD]))
              , mkSelectionDispatchTx [otherIn, dispIn] [dispRed]
              )
            ]
        ]

-- D2 same-name sibling-thread uniqueness direct checks -------------------------

d2SemanticChainTests :: TestTree
d2SemanticChainTests =
  let wit1 = Constr 6 []
      wit1H = blake (serialiseD wit1)
      bound0 = coreBoundD wit1H 6 0 0 (I 10)
      bound1 = coreBoundD wit1H 6 0 1 (I 20)
      expHdr = Constr 0 [I 1000, B (BS.replicate 28 0xde), B (BS.replicate 28 0xee)]
      step3 p m = Constr 0 [B p, case m of Just d -> Constr 0 [d]; Nothing -> Constr 1 [], expHdr]
      step0 = step3 proverBS (Just bound0)
      step1 = step3 proverBS (Just bound1)
      siblingIn =
        TxInInfo
          (TxOutRef (TxId (toBuiltin (BS.replicate 32 0xff))) 0)
          TxOut
            { txOutAddress = Address (ScriptCredential inScriptHash) Nothing
            , txOutValue = value 2_000_000 [(threadPolicyCs, threadTokenName, 1)]
            , txOutDatum = NoOutputDatum
            , txOutReferenceScript = Nothing
            }
      coreScript =
        compiled $ plam $ \ctx ->
          let tx = pconstrFields (pat 0 (pconstrFields ctx))
           in pcheck $
                pcontinueCoreUnpacked
                  preprodTesting
                  (pconstant nextScriptBS)
                  (pconstant threadPolicyBS)
                  (pconstant (B proverBS))
                  (pconstant expHdr)
                  (pconstant bound0)
                  (pconstant (armActionD 0 0 wit1))
                  0
                  (pconstant (I 20))
                  (pconstant ownRefD)
                  tx
      loopBound0 = coreBoundD wit1H 30 8 2 (Constr 0 [I 99])
      loopBoundMid = coreBoundD wit1H 30 8 2 (Constr 1 [Constr 0 [I 99], I 4, I 4])
      loopStep0 = step3 proverBS (Just loopBound0)
      loopStepMid = step3 proverBS (Just loopBoundMid)
      loopScript =
        compiled $ plam $ \ctx ->
          let tx = pconstrFields (pat 0 (pconstrFields ctx))
           in pcheck $
                pcontinueLoopUnpacked
                  preprodTesting
                  (pconstant nextScriptBS)
                  (pconstant threadPolicyBS)
                  (pconstant (B proverBS))
                  (pconstant expHdr)
                  (pconstant loopBound0)
                  (pconstant (loopActionD 0 0 wit1 4))
                  2
                  (pconstant ownRefD)
                  tx
                  (\_ _ end -> pcon (PJust (pI end)))
      withSpendRed t = t {redeemers = [(Spending ownRefV3, I 0)]}
      okCoreTx = withSpendRed (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 200_000 step0 step1 [proverPkh] [] emptyTx)
      dupCoreTx = withSpendRed (mkContinueCoreTx nextScriptHash 3_000_000 3_000_000 200_000 step0 step1 [proverPkh] [siblingIn] emptyTx)
      okLoopTx = withSpendRed (mkContinueLoopTx inScriptHash 3_000_000 3_000_000 200_000 loopStep0 loopStepMid [proverPkh] [] emptyTx)
      dupLoopTx = withSpendRed (mkContinueLoopTx inScriptHash 3_000_000 3_000_000 200_000 loopStep0 loopStepMid [proverPkh] [siblingIn] emptyTx)
      accepts s t = case fst (evaluated s [toData (spendingContext t ownRefV3)]) of
        Just _ -> True
        Nothing -> False
   in testGroup
        "D2 same-name sibling thread uniqueness"
        [ testCase "pcontinueCore accepts single thread, rejects duplicate sibling" $ do
            assertBool "single thread must accept" (accepts coreScript okCoreTx)
            assertBool "duplicate sibling thread must reject" (not (accepts coreScript dupCoreTx))
        , testCase "pcontinueLoop accepts single thread, rejects duplicate sibling" $ do
            assertBool "single thread must accept" (accepts loopScript okLoopTx)
            assertBool "duplicate sibling thread must reject" (not (accepts loopScript dupLoopTx))
        ]

-- 2. Staged blob (branch_root_v1 + 5 remaining functions = 100%) ---------------

stagedBlobProbes :: Ledger -> TestTree
stagedBlobProbes ledger =
  let leftH = blake "\x01"
      rightH = blake "\x02"
      b20000 = patternBytes 20000 22
      cut20000 sizes = go 0 sizes
        where
          go _ [] = []
          go off (s : ss) = BS.take s (BS.drop off b20000) : go (off + s) ss
      runs9216 = runsOf (patternChunks 9216 2)
      (inps9216, refs9216) = stagedInputsAndRefs runs9216
      runsTwo = runsOf (patternChunks 8190 7) ++ runsOf (patternChunks 4096 8)
      (inpsTwo, refsTwo) = stagedInputsAndRefs runsTwo
      badRef = refOf 99
      badCtorIn =
        TxInInfo
          (refOf 10)
          TxOut
            { txOutAddress = Address (PubKeyCredential proverPkh) Nothing
            , txOutValue = adaValue 2_000_000
            , txOutDatum = OutputDatum (Datum (Builtins.dataToBuiltinData (Constr 1 [List [B "\x2a"]])))
            , txOutReferenceScript = Nothing
            }
      badExtraFieldIn =
        TxInInfo
          (refOf 10)
          TxOut
            { txOutAddress = Address (PubKeyCredential proverPkh) Nothing
            , txOutValue = adaValue 2_000_000
            , txOutDatum = OutputDatum (Datum (Builtins.dataToBuiltinData (Constr 0 [List [B "\x2a"], I 0])))
            , txOutReferenceScript = Nothing
            }
      runsData rs = List [List (map B r) | r <- rs]
   in testGroup
        "cek_staged_blob"
        [ probe
            ledger
            "cek_staged_blob_v1.branch_root_v1.mint"
            (plam $ \a -> bsOut (pbranchRoot # bsAt 0 a # bsAt 1 a # intAt 2 a))
            ( [ c ("len " <> show n) [B leftH, B rightH, I n] (Returns (B (branchRootModel leftH rightH n)))
              | n <- [0, 23, 24, 255, 256, 4096, 65535, 65536, 4294967295, 4294967296, 18446744073709551615]
              ]
                <> [c "cost: len 4096" [B leftH, B rightH, I 4096] (Returns (B (branchRootModel leftH rightH 4096)))]
            )
        , probe
            ledger
            "cek_staged_blob_v1_ext.flat_root_v1.mint"
            (plam $ \a -> bsOut (pflatRoot # bsAt 0 a))
            ( [ c ("len " <> show n) [B (patternBytes n 5)] (Returns (B (flatRootModel (patternBytes n 5))))
              | n <- [0, 1, 4094, 4095, 4096, 8190, 9215, 16384]
              ]
                <> [c "cost: 16384 bytes" [B (patternBytes 16384 5)] (Returns (B (flatRootModel (patternBytes 16384 5))))]
            )
        , probe
            ledger
            "cek_staged_blob_v1_ext.flat_root_of_pieces_v1.mint"
            (plam $ \a -> bsOut (pflatRootOfPieces # (punboxBSList # listAt 0 a)))
            [ c "empty pieces" [List []] (Returns (B (flatRootOfPiecesModel [])))
            , c "empty single piece" [List [B BS.empty]] (Returns (B (flatRootOfPiecesModel [BS.empty])))
            , c "split [0, 20000, 0]" [List (map B (cut20000 [0, 20000, 0]))] (Returns (B (flatRootModel b20000)))
            , c "split [1, 4094, 15905]" [List (map B (cut20000 [1, 4094, 15905]))] (Returns (B (flatRootModel b20000)))
            , c "split [4095, 4095, 11810]" [List (map B (cut20000 [4095, 4095, 11810]))] (Returns (B (flatRootModel b20000)))
            , c "split [3000, 3000, 3000, 3000, 8000]" [List (map B (cut20000 [3000, 3000, 3000, 3000, 8000]))] (Returns (B (flatRootModel b20000)))
            , c "over 65536 total [40000, 30000]"
                [List [B (patternBytes 40000 1), B (patternBytes 30000 2)]]
                (Returns (B (flatRootOfPiecesModel [patternBytes 40000 1, patternBytes 30000 2])))
            , c "cost: [3000, 3000, 3000, 3000, 8000]"
                [List (map B (cut20000 [3000, 3000, 3000, 3000, 8000]))]
                (Returns (B (flatRootModel b20000)))
            ]
        , probeWith
            ledger
            "cek_staged_blob_v1_ext.collect_runs_v1.mint"
            ( ofTransaction $ \tx a ->
                plistData # (boxRuns # (pcollectRuns # (pasList # pat txReferenceInputs tx) # listAt 0 a))
            )
            [ ( c "empty refs" [List []] (Returns (List []))
              , stagingTx inps9216
              )
            , ( c "single 3-chunk run among interleaved refs" [List (map toData refs9216)] (Returns (runsData runs9216))
              , stagingTx inps9216
              )
            , ( c "multi-run interleaved" [List (map toData refsTwo)] (Returns (runsData runsTwo))
              , stagingTx inpsTwo
              )
            , ( c "missing ref fails" [List [toData badRef]] Fails
              , stagingTx inps9216
              )
            , ( c "out-of-order refs fails" [List (map toData (reverse refsTwo))] Fails
              , stagingTx inpsTwo
              )
            , ( c "duplicate ref fails" [List [toData (head refs9216), toData (head refs9216)]] Fails
              , stagingTx inps9216
              )
            , ( c "extra field in run datum fails" [List [toData (refOf 10)]] Fails
              , stagingTx [badExtraFieldIn]
              )
            , ( c "wrong constructor tag 1 fails" [List [toData (refOf 10)]] Fails
              , stagingTx [badCtorIn]
              )
            , ( c "4 chunks in one run fails" [List [toData (refOf 10)]] Fails
              , stagingTx [stagingInput 10 [patternBytes 10 0, patternBytes 10 1, patternBytes 10 2, patternBytes 10 3]]
              )
            , ( c "0 chunks in one run fails" [List [toData (refOf 10)]] Fails
              , stagingTx [stagingInput 10 []]
              )
            , ( c "NoDatum fails" [List [toData (refOf 1)]] Fails
              , stagingTx [otherInput 1]
              )
            , ( c "cost: multi-run collect_runs" [List (map toData refsTwo)] (Returns (runsData runsTwo))
              , stagingTx inpsTwo
              )
            ]
        , probe
            ledger
            "cek_staged_blob_v1_ext.operand_chunks_v1.mint"
            (plam $ \a -> plistData # (pboxBSList # (poperandChunks # (unboxRuns # listAt 0 a) # listAt 1 a)))
            [ c "empty indices" [runsData runsTwo, List []] (Returns (List []))
            , c "gather two runs" [runsData runsTwo, List [I 0, I 1]] (Returns (List (map B (concat runsTwo))))
            , c "out-of-bounds index fails" [runsData runs9216, List [I 1]] Fails
            , c "cost: gather two runs" [runsData runsTwo, List [I 0, I 1]] (Returns (List (map B (concat runsTwo))))
            ]
        , probe
            ledger
            "cek_staged_blob_v1_ext.bind_operand_v1.mint"
            (plam $ \a -> pbindOperand # (unboxRuns # listAt 0 a) # listAt 1 a)
            [ c "single empty chunk"
                [runsData [[BS.empty]], List [I 0]]
                (Returns (Constr 0 [B (chunkRootModel BS.empty), I 0, List [B BS.empty]]))
            , c "single 100-byte chunk"
                [runsData [[patternBytes 100 1]], List [I 0]]
                (Returns (Constr 0 [B (flatRootModel (patternBytes 100 1)), I 100, List [B (patternBytes 100 1)]]))
            , c "3-chunk 9216-byte operand"
                [runsData runs9216, List [I 0]]
                (Returns (Constr 0 [B (flatRootModel (patternBytes 9216 2)), I 9216, List (map B (patternChunks 9216 2))]))
            , c "short non-final chunk fails"
                [runsData [[patternBytes 4094 0, patternBytes 10 1]], List [I 0]]
                Fails
            , c "trailing empty chunk fails"
                [runsData [[patternBytes 4095 0, BS.empty]], List [I 0]]
                Fails
            , c "empty indices fails" [runsData runs9216, List []] Fails
            , c "cost: 3-chunk 9216-byte bind_operand"
                [runsData runs9216, List [I 0]]
                (Returns (Constr 0 [B (flatRootModel (patternBytes 9216 2)), I 9216, List (map B (patternChunks 9216 2))]))
            ]
        ]

-- 3. Staged integer & bulk integer CBOR (25 probes) ----------------------------

stagedIntegerProbes :: Ledger -> TestTree
stagedIntegerProbes ledger =
  let cborOf n = encodeCanonicalIntModel (canonicalOfInt n)
      seg byte = "\x58\x40" <> BS.replicate 64 byte
      big1100 = magnitudeInt 1100
      big1130 = magnitudeInt 1130
      big4097 = magnitudeInt 4097
      big8200 = repeatedInt 8200 0xff
      cbor1100 = cborOf big1100
      cbor1130 = cborOf big1130
      cbor4097 = cborOf big4097
      parseRefusals =
        [ ("leading zero", "\xc2\x49\x00\x01\x00\x00\x00\x00\x00\x00\x00")
        , ("leading zero in first segment", withByteAt (cborOf (magnitudeInt 65)) 4 0)
        , ("8-byte bignum", "\xc2\x48\x01\x00\x00\x00\x00\x00\x00\x00")
        , ("1-byte bignum", "\xc2\x41\x05")
        , ("definite above 64B", "\xc2\x58\x41" <> BS.replicate 65 1)
        , ("non-minimal definite head", "\xc2\x58\x0a" <> BS.replicate 10 1)
        , ("63B middle segment", "\xc2\x5f\x58\x3f" <> BS.replicate 63 1 <> "\x42\xaa\xaa\xff")
        , ("empty final segment", "\xc2\x5f" <> seg 1 <> "\x40\xff")
        , ("missing break", "\xc2\x5f" <> seg 1 <> "\x41\x01")
        , ("full segment over break", "\xc2\x5f" <> seg 1 <> "\x58\x40" <> BS.replicate 63 1 <> "\xff")
        , ("indefinite 64B", "\xc2\x5f" <> seg 1 <> "\xff")
        , ("oversized final segment", "\xc2\x5f\x58\x41" <> BS.replicate 65 1 <> "\xff")
        , ("short segment before last", "\xc2\x5f\x41\x01" <> seg 1 <> "\xff")
        , ("non-minimal segment head", "\xc2\x5f" <> seg 1 <> "\x58\x02\xaa\xaa\xff")
        , ("non-minimal 23B last segment", "\xc2\x5f" <> seg 1 <> "\x58\x17" <> BS.replicate 23 1 <> "\xff")
        , ("non-minimal 1B head 23", "\x18\x17")
        , ("non-minimal neg 1B head", "\x38\x17")
        , ("non-minimal 2B head", "\x19\x00\xff")
        , ("non-minimal 4B head", "\x1a\x00\x00\xff\xff")
        , ("non-minimal 8B head", "\x1b\x00\x00\x00\x00\xff\xff\xff\xff")
        , ("reserved head 0x1c", "\x1c")
        , ("trailing bytes", "\x01\x00")
        , ("trailing bytes after bignum", cborOf (bytePower 8) <> "\x00")
        , ("wrong tag 0xc4", "\xc4\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00")
        , ("byte string", "\x41\x01")
        ]
      acceptedInts =
        [ 0
        , 1
        , -1
        , 23
        , -24
        , 24
        , 255
        , 256
        , 65535
        , 65536
        , bytePower 4 - 1
        , bytePower 4
        , bytePower 8 - 1
        , -(bytePower 8)
        , bytePower 8
        , -(bytePower 8) - 1
        , magnitudeInt 64
        , -(magnitudeInt 65)
        , magnitudeInt 128
        , -(magnitudeInt 536)
        , big1100
        , -big1130
        ]
      lA = toLimbsModel (intToBE (countingInt 1025))
      lB = toLimbsModel (intToBE (repeatedInt 1024 0xff))
      lCarry = toLimbsModel (intToBE (repeatedInt 1536 0xff))
      sPosA = signedOfInt (countingInt 1025)
      sNegB = signedOfInt (-(repeatedInt 1024 0xff))
      sNegPow = signedOfInt (-(bytePower 512))
   in testGroup
        "cek_staged_integer_v1"
        [ -- 1. parse_canonical_integer_cbor_v1
          probe
            ledger
            "cek_staged_integer_v1.parse_canonical_integer_cbor_v1.mint"
            (plam $ \a -> pcanonicalToData (pparseCanonicalIntegerCbor # bsAt 0 a))
            ( [c ("parse " <> show (BS.length (cborOf n)) <> "B") [B (cborOf n)] (Returns (canonicalD (canonicalOfInt n))) | n <- acceptedInts]
                <> [c ("refuse " <> nm) [B raw] Fails | (nm, raw) <- parseRefusals]
                <> [c "cost: parse 1100B" [B cbor1100] (Returns (canonicalD (canonicalOfInt big1100)))]
            )
        , -- 2. encode_canonical_integer_cbor_v1
          probe
            ledger
            "cek_staged_integer_v1.encode_canonical_integer_cbor_v1.mint"
            (plam $ \a -> pwithCanonicalData (pat 0 a) $ \ci -> bsOut (pencodeCanonicalIntegerCbor # ci))
            ( [c ("encode " <> show (BS.length (cborOf n)) <> "B") [canonicalD (canonicalOfInt n)] (Returns (B (cborOf n))) | n <- acceptedInts]
                <> [c "cost: encode 1100B" [canonicalD (canonicalOfInt big1100)] (Returns (B cbor1100))]
            )
        , -- 3. magnitude_words_v1
          probe
            ledger
            "cek_staged_integer_v1.magnitude_words_v1.mint"
            (plam $ \a -> pwithCanonicalData (pat 0 a) $ \ci -> intOut (pmagnitudeWords # ci))
            [ c "zero -> 1" [canonicalD (canonicalOfInt 0)] (Returns (I (magnitudeWordsModel (canonicalOfInt 0))))
            , c "-1 -> 1" [canonicalD (canonicalOfInt (-1))] (Returns (I (magnitudeWordsModel (canonicalOfInt (-1)))))
            , c "-2^64 (8B all 0xff) -> 2" [canonicalD (canonicalOfInt (-(bytePower 8)))] (Returns (I (magnitudeWordsModel (canonicalOfInt (-(bytePower 8))))))
            , c "-2^4096 (512B all 0xff) -> 65" [canonicalD (canonicalOfInt (-(bytePower 512)))] (Returns (I (magnitudeWordsModel (canonicalOfInt (-(bytePower 512))))))
            , c "-(2^4096 - 1) -> 64" [canonicalD (canonicalOfInt (-(bytePower 512 - 1)))] (Returns (I (magnitudeWordsModel (canonicalOfInt (-(bytePower 512 - 1))))))
            , c "negative >8192B all-0xff multi-window"
                [canonicalD (True, BS.replicate 8200 0xff)]
                (Returns (I (magnitudeWordsModel (True, BS.replicate 8200 0xff))))
            , c "positive >8192B all-0xff"
                [canonicalD (canonicalOfInt big8200)]
                (Returns (I (magnitudeWordsModel (canonicalOfInt big8200))))
            , c "cost: -8200B all-0xff"
                [canonicalD (True, BS.replicate 8200 0xff)]
                (Returns (I (magnitudeWordsModel (True, BS.replicate 8200 0xff))))
            ]
        , -- 4. integer_leaf_from_cbor_v1
          probe
            ledger
            "cek_staged_integer_v1.integer_leaf_from_cbor_v1.mint"
            (plam $ \a -> pintegerLeafFromCbor # bsAt 0 a # intAt 1 a # intAt 2 a)
            [ c "small leaf" [B (flatRootModel (cborOf 42)), I 2, I 1] (Returns (integerLeafModel (flatRootModel (cborOf 42)) 2 1))
            , c "large leaf" [B (flatRootModel cbor1100), I (toInteger (BS.length cbor1100)), I 138] (Returns (integerLeafModel (flatRootModel cbor1100) (toInteger (BS.length cbor1100)) 138))
            , c "cost: integer_leaf_from_cbor" [B (flatRootModel cbor1100), I (toInteger (BS.length cbor1100)), I 138] (Returns (integerLeafModel (flatRootModel cbor1100) (toInteger (BS.length cbor1100)) 138))
            ]
        , -- 5. to_limbs_v1
          probe
            ledger
            "cek_staged_integer_v1.to_limbs_v1.mint"
            (plam $ \a -> plistData # (pboxIntList # (ptoLimbs # bsAt 0 a)))
            ( [ c ("size " <> show sz) [B (if sz == 0 then BS.empty else intToBE (countingInt sz))] (Returns (List (map I (toLimbsModel (if sz == 0 then BS.empty else intToBE (countingInt sz))))))
              | sz <- [0, 1, 511, 512, 513, 1024, 1025]
              ]
                <> [c "cost: 1025B to_limbs" [B (intToBE (countingInt 1025))] (Returns (List (map I lA)))]
            )
        , -- 6. from_limbs_v1
          probe
            ledger
            "cek_staged_integer_v1.from_limbs_v1.mint"
            (plam $ \a -> bsOut (pfromLimbs # (punboxIntList # listAt 0 a)))
            [ c "empty" [List []] (Returns (B BS.empty))
            , c "zero top limbs dropped" [List [I 5, I 0, I 0]] (Returns (B "\x05"))
            , c "all zero limbs" [List [I 0, I 0]] (Returns (B BS.empty))
            , c "3-limb 1025B round-trip" [List (map I lA)] (Returns (B (fromLimbsModel lA)))
            , c "cost: 3-limb from_limbs" [List (map I lA)] (Returns (B (fromLimbsModel lA)))
            ]
        , -- 7. add_limbs_v1
          probe
            ledger
            "cek_staged_integer_v1.add_limbs_v1.mint"
            (plam $ \a -> plistData # (pboxIntList # (paddLimbs # (punboxIntList # listAt 0 a) # (punboxIntList # listAt 1 a))))
            [ c "empty + empty" [List [], List []] (Returns (List []))
            , c "carry chain across 3 limbs" [List (map I lCarry), List [I 1]] (Returns (List (map I (addLimbsModel lCarry [1]))))
            , c "3-limb + 2-limb" [List (map I lA), List (map I lB)] (Returns (List (map I (addLimbsModel lA lB))))
            , c "cost: 3-limb carry chain" [List (map I lCarry), List (map I lCarry)] (Returns (List (map I (addLimbsModel lCarry lCarry))))
            ]
        , -- 8. sub_limbs_v1
          probe
            ledger
            "cek_staged_integer_v1.sub_limbs_v1.mint"
            (plam $ \a -> plistData # (pboxIntList # (psubLimbs # (punboxIntList # listAt 0 a) # (punboxIntList # listAt 1 a))))
            [ c "equal cancels to empty" [List [I 7], List [I 7]] (Returns (List []))
            , c "borrow chain across 3 limbs" [List [I 0, I 0, I 0, I 1], List [I 1]] (Returns (List (map I (subLimbsModel [0, 0, 0, 1] [1]))))
            , c "larger subtrahend fails" [List [I 1], List [I 2]] Fails
            , c "cost: 3-limb borrow chain" [List [I 0, I 0, I 0, I 1], List [I 1]] (Returns (List (map I (subLimbsModel [0, 0, 0, 1] [1]))))
            ]
        , -- 9. cmp_magnitude_v1
          probe
            ledger
            "cek_staged_integer_v1.cmp_magnitude_v1.mint"
            (plam $ \a -> porderingToData (pcmpMagnitude # (punboxIntList # listAt 0 a) # (punboxIntList # listAt 1 a)))
            [ c "0 == 0" [List [], List []] (Returns (ordD EQ))
            , c "0 < 1" [List [], List [I 1]] (Returns (ordD LT))
            , c "1 > 0" [List [I 1], List []] (Returns (ordD GT))
            , c "3-limb > 2-limb" [List (map I lA), List (map I lB)] (Returns (ordD (cmpMagModel lA lB)))
            , c "equal 3-limb" [List (map I lA), List (map I lA)] (Returns (ordD EQ))
            , c "same length lower limb differs" [List [I 1, I 5], List [I 2, I 5]] (Returns (ordD LT))
            , c "cost: 3-limb cmp" [List (map I lA), List (map I lA)] (Returns (ordD EQ))
            ]
        , -- 10. signed_limbs_v1
          probe
            ledger
            "cek_staged_integer_v1.signed_limbs_v1.mint"
            (plam $ \a -> pwithCanonicalData (pat 0 a) $ \ci -> psignedToData (psignedLimbs # ci))
            [ c "0" [canonicalD (canonicalOfInt 0)] (Returns (signedD (signedOfInt 0)))
            , c "-1" [canonicalD (canonicalOfInt (-1))] (Returns (signedD (signedOfInt (-1))))
            , c "-2^4096" [canonicalD (canonicalOfInt (-(bytePower 512)))] (Returns (signedD sNegPow))
            , c "cost: -2^4096" [canonicalD (canonicalOfInt (-(bytePower 512)))] (Returns (signedD sNegPow))
            ]
        , -- 11. add_signed_v1
          probe
            ledger
            "cek_staged_integer_v1.add_signed_v1.mint"
            (plam $ \a -> pwithSignedData (pat 0 a) $ \l -> pwithSignedData (pat 1 a) $ \r -> psignedToData (paddSigned # l # r))
            [ c "same sign +" [signedD sPosA, signedD sPosA] (Returns (signedD (addSignedModel sPosA sPosA)))
            , c "opposite sign >" [signedD sPosA, signedD sNegB] (Returns (signedD (addSignedModel sPosA sNegB)))
            , c "opposite sign <" [signedD sNegB, signedD sPosA] (Returns (signedD (addSignedModel sNegB sPosA)))
            , c "cancel to zero" [signedD sPosA, signedD (True, snd sPosA)] (Returns (signedD (False, [])))
            , c "cost: add_signed opposite signs" [signedD sPosA, signedD sNegB] (Returns (signedD (addSignedModel sPosA sNegB)))
            ]
        , -- 12. subtract_signed_v1
          probe
            ledger
            "cek_staged_integer_v1.subtract_signed_v1.mint"
            (plam $ \a -> pwithSignedData (pat 0 a) $ \l -> pwithSignedData (pat 1 a) $ \r -> psignedToData (psubtractSigned # l # r))
            [ c "subtract zero" [signedD sNegB, signedD (False, [])] (Returns (signedD sNegB))
            , c "pos - neg" [signedD sPosA, signedD sNegB] (Returns (signedD (subSignedModel sPosA sNegB)))
            , c "self - self = 0" [signedD sNegPow, signedD sNegPow] (Returns (signedD (False, [])))
            , c "cost: subtract_signed" [signedD sPosA, signedD sNegB] (Returns (signedD (subSignedModel sPosA sNegB)))
            ]
        , -- 13. product_columns_v1
          probe
            ledger
            "cek_staged_integer_v1.product_columns_v1.mint"
            (plam $ \a -> plistData # (pboxIntList # (pproductColumns # (punboxIntList # listAt 0 a) # (punboxIntList # listAt 1 a))))
            [ c "empty left" [List [], List [I 3]] (Returns (List []))
            , c "non-empty left empty right fails" [List [I 3], List []] Fails
            , c "2x2 small" [List [I 2, I 3], List [I 5, I 7]] (Returns (List (map I (productColsModel [2, 3] [5, 7]))))
            , c "3x2 large limbs" [List (map I lA), List (map I lB)] (Returns (List (map I (productColsModel lA lB))))
            , c "cost: 3x2 product_columns" [List (map I lA), List (map I lB)] (Returns (List (map I (productColsModel lA lB))))
            ]
        , -- 14. carry_columns_v1
          probe
            ledger
            "cek_staged_integer_v1.carry_columns_v1.mint"
            (plam $ \a -> plistData # (pboxIntList # (pcarryColumns # (punboxIntList # listAt 0 a) # intAt 1 a)))
            [ c "empty carry 0" [List [], I 0] (Returns (List []))
            , c "empty multi-limb carry" [List [], I (limbBaseM + 5)] (Returns (List (map I (carryColsModel [] (limbBaseM + 5)))))
            , c "3x2 product cols" [List (map I (productColsModel lA lB)), I 0] (Returns (List (map I (carryColsModel (productColsModel lA lB) 0))))
            , c "cost: carry_columns 3x2" [List (map I (productColsModel lA lB)), I 0] (Returns (List (map I (carryColsModel (productColsModel lA lB) 0))))
            ]
        , -- 15. mul_limbs_v1
          probe
            ledger
            "cek_staged_integer_v1.mul_limbs_v1.mint"
            (plam $ \a -> plistData # (pboxIntList # (pmulLimbs # (punboxIntList # listAt 0 a) # (punboxIntList # listAt 1 a))))
            [ c "right empty -> []" [List [I 5], List []] (Returns (List []))
            , c "left empty -> []" [List [], List [I 5]] (Returns (List []))
            , c "3x2 large limbs" [List (map I lA), List (map I lB)] (Returns (List (map I (mulLimbsModel lA lB))))
            , c "cost: 3x2 mul_limbs" [List (map I lA), List (map I lB)] (Returns (List (map I (mulLimbsModel lA lB))))
            ]
        , -- 16. integer_cbor_from_magnitude_v1
          probe
            ledger
            "cek_staged_integer_v1.integer_cbor_from_magnitude_v1.mint"
            (plam $ \a -> pwithSignedData (pat 0 a) $ \sl -> bsOut (pintegerCborFromMagnitude # sl))
            [ c "zero" [signedD (False, [])] (Returns (B (cborOf 0)))
            , c "negative zero fails" [signedD (True, [])] Fails
            , c "positive 1025B" [signedD sPosA] (Returns (B (intCborFromMagModel sPosA)))
            , c "negative -2^4096" [signedD sNegPow] (Returns (B (intCborFromMagModel sNegPow)))
            , c "cost: 1025B cbor_from_magnitude" [signedD sPosA] (Returns (B (intCborFromMagModel sPosA)))
            ]
        , -- 17. full_heads_hold
          probe
            ledger
            "cek_staged_integer_v1.full_heads_hold.mint"
            (plam $ \a -> boolOut (pfullHeadsHold # bsAt 0 a # intAt 1 a))
            [ c "honest 17 full segments true" [B cbor1100, I 17] (Returns (boolD True))
            , c "corrupted 9th segment head false" [B (withByteAt cbor1100 (2 + 66 * 8) 0x59), I 17] (Returns (boolD False))
            , c "corrupted 17th segment size false" [B (withByteAt cbor1100 (3 + 66 * 16) 0x3f), I 17] (Returns (boolD False))
            , c "cost: 17 full segments" [B cbor1100, I 17] (Returns (boolD True))
            ]
        , -- 18. payloads
          probe
            ledger
            "cek_staged_integer_v1.payloads.mint"
            (plam $ \a -> plistData # (pboxBSList # (ppayloads # bsAt 0 a # intAt 1 a # intAt 2 a # (punboxBSList # listAt 3 a))))
            [ c "17 full segments (2x8 + 1) + tail"
                [B cbor1100, I 0, I 17, List [B "\xaa"]]
                ( Returns
                    ( List
                        [ B (BS.take 512 (intToBE big1100))
                        , B (BS.take 512 (BS.drop 512 (intToBE big1100)))
                        , B (BS.take 64 (BS.drop 1024 (intToBE big1100)))
                        , B "\xaa"
                        ]
                    )
                )
            , c "cost: 17 full segments"
                [B cbor1100, I 0, I 17, List [B "\xaa"]]
                ( Returns
                    ( List
                        [ B (BS.take 512 (intToBE big1100))
                        , B (BS.take 512 (BS.drop 512 (intToBE big1100)))
                        , B (BS.take 64 (BS.drop 1024 (intToBE big1100)))
                        , B "\xaa"
                        ]
                    )
                )
            ]
        , -- 19. parse_integer_cbor_bulk_v1
          probe
            ledger
            "cek_staged_integer_v1.parse_integer_cbor_bulk_v1.mint"
            (plam $ \a -> pcanonicalToData (pparseIntegerCborBulk # bsAt 0 a))
            ( [c ("bulk parse " <> show (BS.length (cborOf n)) <> "B") [B (cborOf n)] (Returns (canonicalD (canonicalOfInt n))) | n <- [0, -1, 24, -(bytePower 8), magnitudeInt 64, magnitudeInt 65, magnitudeInt 512, big1100, -big1130, big4097]]
                <> [c ("refuse " <> nm) [B raw] Fails | (nm, raw) <- parseRefusals]
                <> [ c "refuse wrong head in 9th full seg" [B (withByteAt cbor1100 (2 + 66 * 8) 0x59)] Fails
                   , c "refuse wrong size in 9th full seg" [B (withByteAt cbor1100 (3 + 66 * 8) 0x41)] Fails
                   , c "refuse wrong size in last full seg" [B (withByteAt cbor1100 (3 + 66 * 16) 0x3f)] Fails
                   , c "refuse last 1B head off by 1" [B (withByteAt cbor1100 (2 + 66 * 17) 0x4d)] Fails
                   , c "refuse last 2B head off by 1" [B (withByteAt cbor1130 (3 + 66 * 17) 0x2b)] Fails
                   , c "refuse wrong tag 0xc4 on indef" [B (withByteAt cbor1100 0 0xc4)] Fails
                   , c "refuse leading zero in 4097B" [B (withByteAt cbor4097 4 0)] Fails
                   , c "cost: bulk parse 4097B" [B cbor4097] (Returns (canonicalD (canonicalOfInt big4097)))
                   ]
            )
        , -- 20. encode_integer_cbor_pieces_v1
          probe
            ledger
            "cek_staged_integer_v1.encode_integer_cbor_pieces_v1.mint"
            (plam $ \a -> pwithCanonicalData (pat 0 a) $ \ci -> plistData # (pboxBSList # (pencodeIntegerCborPieces # ci)))
            [ c "small 42" [canonicalD (canonicalOfInt 42)] (Returns (List (map B (encodeIntPiecesModel (canonicalOfInt 42)))))
            , c "64B definite" [canonicalD (canonicalOfInt (magnitudeInt 64))] (Returns (List (map B (encodeIntPiecesModel (canonicalOfInt (magnitudeInt 64))))))
            , c "1100B bulk pieces" [canonicalD (canonicalOfInt big1100)] (Returns (List (map B (encodeIntPiecesModel (canonicalOfInt big1100)))))
            , c "-1130B bulk pieces" [canonicalD (canonicalOfInt (-big1130))] (Returns (List (map B (encodeIntPiecesModel (canonicalOfInt (-big1130))))))
            , c "cost: 4097B pieces" [canonicalD (canonicalOfInt big4097)] (Returns (List (map B (encodeIntPiecesModel (canonicalOfInt big4097)))))
            ]
        , -- 21. encode_integer_cbor_bulk_v1
          probe
            ledger
            "cek_staged_integer_v1.encode_integer_cbor_bulk_v1.mint"
            (plam $ \a -> pwithCanonicalData (pat 0 a) $ \ci -> bsOut (pencodeIntegerCborBulk # ci))
            [ c "small -1" [canonicalD (canonicalOfInt (-1))] (Returns (B (cborOf (-1))))
            , c "1100B bulk" [canonicalD (canonicalOfInt big1100)] (Returns (B cbor1100))
            , c "4097B bulk" [canonicalD (canonicalOfInt big4097)] (Returns (B cbor4097))
            , c "cost: 4097B bulk encode" [canonicalD (canonicalOfInt big4097)] (Returns (B cbor4097))
            ]
        , -- 22. integer_cbor_pieces_from_magnitude_v1
          probe
            ledger
            "cek_staged_integer_v1.integer_cbor_pieces_from_magnitude_v1.mint"
            (plam $ \a -> pwithSignedData (pat 0 a) $ \sl -> plistData # (pboxBSList # (pintegerCborPiecesFromMagnitude # sl)))
            [ c "positive 1025B" [signedD sPosA] (Returns (List (map B (encodeIntPiecesModel (canonicalOfInt (countingInt 1025))))))
            , c "negative -2^4096" [signedD sNegPow] (Returns (List (map B (encodeIntPiecesModel (canonicalOfInt (-(bytePower 512)))))))
            , c "negative zero fails" [signedD (True, [])] Fails
            , c "cost: 1025B pieces_from_mag" [signedD sPosA] (Returns (List (map B (encodeIntPiecesModel (canonicalOfInt (countingInt 1025))))))
            ]
        , -- 23. integer_cbor_from_magnitude_bulk_v1
          probe
            ledger
            "cek_staged_integer_v1.integer_cbor_from_magnitude_bulk_v1.mint"
            (plam $ \a -> pwithSignedData (pat 0 a) $ \sl -> bsOut (pintegerCborFromMagnitudeBulk # sl))
            [ c "positive 1025B" [signedD sPosA] (Returns (B (intCborFromMagModel sPosA)))
            , c "negative -2^4096" [signedD sNegPow] (Returns (B (intCborFromMagModel sNegPow)))
            , c "negative zero fails" [signedD (True, [])] Fails
            , c "cost: 1025B bulk_from_mag" [signedD sPosA] (Returns (B (intCborFromMagModel sPosA)))
            ]
        , -- 24. compare_canonical_integers_v1
          probe
            ledger
            "cek_staged_integer_v1.compare_canonical_integers_v1.mint"
            (plam $ \a -> pwithCanonicalData (pat 0 a) $ \l -> pwithCanonicalData (pat 1 a) $ \r -> porderingToData (pcompareCanonicalIntegers # l # r))
            [ c "-1 < 0" [canonicalD (canonicalOfInt (-1)), canonicalD (canonicalOfInt 0)] (Returns (ordD LT))
            , c "0 > -1" [canonicalD (canonicalOfInt 0), canonicalD (canonicalOfInt (-1))] (Returns (ordD GT))
            , c "0 == 0" [canonicalD (canonicalOfInt 0), canonicalD (canonicalOfInt 0)] (Returns (ordD EQ))
            , c "shorter pos < longer pos" [canonicalD (canonicalOfInt 255), canonicalD (canonicalOfInt 256)] (Returns (ordD LT))
            , c "shorter neg > longer neg" [canonicalD (canonicalOfInt (-256)), canonicalD (canonicalOfInt (-257))] (Returns (ordD GT))
            , c "equal-len pos byte order" [canonicalD (canonicalOfInt big1100), canonicalD (canonicalOfInt (big1100 + 1))] (Returns (ordD LT))
            , c "equal-len neg flips order" [canonicalD (canonicalOfInt (-big1100)), canonicalD (canonicalOfInt (-(big1100 + 1)))] (Returns (ordD GT))
            , c "equal large neg" [canonicalD (canonicalOfInt (-big4097)), canonicalD (canonicalOfInt (-big4097))] (Returns (ordD EQ))
            , c "cost: equal 4097B neg" [canonicalD (canonicalOfInt (-big4097)), canonicalD (canonicalOfInt (-big4097))] (Returns (ordD EQ))
            ]
        ]
