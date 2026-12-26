{-# LANGUAGE OverloadedStrings #-}

{- | Kernel probe tests for K159 across the final 4 CEK staged Aiken modules:

* @cek_staged_arm_v1@ (8 probes covering 100% of @cek-staged-arm-v1.ak@:
  @boolean_result_v1@, @small_integer_result_v1@, @bind_integer_v1@,
  @verify_staged_bytes_v1@, @verify_staged_conversion_v1@,
  @verify_staged_integer_v1@, @verify_staged_failure_v1@,
  @staged_failure_budget_v1@);
* @cek_staged_product_v1@ (1 probe covering 100% of @cek-staged-product-v1.ak@:
  @advance_product_v1@);
* @cek_staged_loops_v1@ (3 probes covering 100% of @cek-serialise-loop-v1.ak@
  and @cek-write-bits-loop-v1.ak@: @advance_serialise_v1@,
  @advance_write_bits_v1@, @advance_write_bits_failure_v1@);
* direct integration & D2 sibling-thread uniqueness tests wiring
  'padvanceProduct', 'padvanceSerialise', 'padvanceWriteBits', and
  'padvanceWriteBitsFailure' into 'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'.

Every fixed 'Returns' value comes from "Kernels.CekStaged2Model" or verbatim
from the TypeScript-twin Aiken golden suites — never from the Plutarch port.
-}
module Kernels.CekStaged2 (tests) where

import Control.Exception (evaluate)
import Data.Bits (complement, countTrailingZeros, popCount, shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.CekStaged2Model
import Midgard.Env (preprodTesting)
import Midgard.Lib.Cek.SemanticChain (pcontinueLoopUnpacked)
import Midgard.Lib.Cek.Staged.Arm
import Midgard.Lib.Cek.Staged.Loops
import Midgard.Lib.Cek.Staged.Product
import Midgard.Lib.Context (ptxInfoOf, txReferenceInputs)
import Midgard.Lib.Data (pat, pcheck, pconstr, pconstrOf, pfieldsN, pguard, pnoMore)
import Midgard.Scripts (compiled)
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
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  toBuiltin,
  toData,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), adaValue, emptyTx, spendingContext, value)

-- Probe helpers ----------------------------------------------------------------

c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

txCase :: String -> [Data] -> Want -> (Tx -> Tx) -> (ProbeCase, Tx -> Tx)
txCase name args want f = (ProbeCase {name, args, want}, f)

noTx :: String -> [Data] -> Want -> (ProbeCase, Tx -> Tx)
noTx name args want = (ProbeCase {name, args, want}, id)

boolOut :: Term s PBool -> Term s PData
boolOut b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pboolOf :: Term s PData -> Term s PBool
pboolOf d = pconstr d $ \tag _ -> pif (tag #== 1) (pconstant True) (pguard (tag #== 0) (pconstant False))

pfromLoopCursor :: Term s (PData :--> PMaybe (PPair PInteger PData))
pfromLoopCursor = phoistAcyclic $ plam $ \opt ->
  pconstr opt $ \tag fs ->
    pif
      (tag #== 1)
      (pnoMore fs (pcon PNothing))
      ( pguard (tag #== 0) $
          pfieldsN 1 fs $ \case
            [curD] -> \more ->
              pnoMore more $
                pconstr curD $ \cTag cFs ->
                  pguard (cTag #== 0) $
                    pfieldsN 2 cFs $ \case
                      [idxD, stD] -> \cMore ->
                        pnoMore cMore (pcon (PJust (pcon (PPair (pasInt # idxD) stD))))
                      _ -> \_ -> perror
            _ -> \_ -> perror
      )

pmaybeDataOut :: Term s (PMaybe PData :--> PData)
pmaybeDataOut = phoistAcyclic $ plam $ \m ->
  pmatch m $ \case
    PNothing -> pconstant (Constr 1 [])
    PJust d -> pconstrOf 0 [d]

-- Pure Haskell helpers for byte/bitwise/shift/product test expectations --------

andBytesModel :: Bool -> ByteString -> ByteString -> ByteString
andBytesModel pad a b = combineBytes pad (.&.) a b

orBytesModel :: Bool -> ByteString -> ByteString -> ByteString
orBytesModel pad a b = combineBytes pad (.|.) a b

xorBytesModel :: Bool -> ByteString -> ByteString -> ByteString
xorBytesModel pad a b = combineBytes pad (\x y -> (x .|. y) .&. complement (x .&. y)) a b

combineBytes :: Bool -> (Word8 -> Word8 -> Word8) -> ByteString -> ByteString -> ByteString
combineBytes pad op a b =
  let la = BS.length a
      lb = BS.length b
      n = if pad then max la lb else min la lb
      getByte bs l i = if i < l then BS.index bs i else 0
      padByte i
        | i < la && i < lb = op (BS.index a i) (BS.index b i)
        | i < la = BS.index a i
        | otherwise = BS.index b i
   in BS.pack [if pad then padByte i else op (getByte a la i) (getByte b lb i) | i <- [0 .. n - 1]]

readBitModel :: ByteString -> Int -> Bool
readBitModel bs idx =
  let len = BS.length bs
      byteIdx = len - 1 - (idx `div` 8)
      bitIdx = idx `mod` 8
   in testBit (BS.index bs byteIdx) bitIdx

countSetBitsModel :: ByteString -> Integer
countSetBitsModel = BS.foldl' (\acc b -> acc + toInteger (popCount b)) 0

findFirstSetBitModel :: ByteString -> Integer
findFirstSetBitModel bs = go 0
  where
    len = BS.length bs
    go i
      | i >= len = -1
      | otherwise =
          let b = BS.index bs (len - 1 - i)
           in if b == 0
                then go (i + 1)
                else toInteger (8 * i + countTrailingZeros b)

shiftBytesModel :: ByteString -> Integer -> ByteString
shiftBytesModel bs bits
  | BS.null bs = BS.empty
  | bits == 0 = bs
  | bits > 0 =
      let len = toInteger (BS.length bs)
          totalBits = 8 * len
       in if bits >= totalBits
            then BS.replicate (BS.length bs) 0
            else
              let byteShift = fromInteger (bits `div` 8)
                  bitShift = fromInteger (bits `mod` 8)
                  n = BS.length bs
                  shifted =
                    BS.pack
                      [ let cur = BS.index bs i
                            nxt = if i + 1 < n then BS.index bs (i + 1) else 0
                         in if bitShift == 0
                              then cur
                              else (cur `shiftL` bitShift) .|. (nxt `shiftR` (8 - bitShift))
                      | i <- [byteShift .. n - 1]
                      ]
               in shifted <> BS.replicate byteShift 0
  | otherwise =
      let right = -bits
          len = toInteger (BS.length bs)
          totalBits = 8 * len
       in if right >= totalBits
            then BS.replicate (BS.length bs) 0
            else
              let byteShift = fromInteger (right `div` 8)
                  bitShift = fromInteger (right `mod` 8)
                  keep = BS.length bs - byteShift
                  shifted =
                    BS.pack
                      [ let cur = BS.index bs i
                            prv = if i > 0 then BS.index bs (i - 1) else 0
                         in if bitShift == 0
                              then cur
                              else (prv `shiftL` (8 - bitShift)) .|. (cur `shiftR` bitShift)
                      | i <- [0 .. keep - 1]
                      ]
               in BS.replicate byteShift 0 <> shifted

rotateBytesModel :: ByteString -> Integer -> ByteString
rotateBytesModel bs bits
  | BS.null bs = BS.empty
  | otherwise =
      let n = BS.length bs
          totalBits = 8 * toInteger n
          turn = bits `mod` totalBits
          byteShift = fromInteger (turn `div` 8)
          bitShift = fromInteger (turn `mod` 8)
          rot = BS.drop byteShift bs <> BS.take byteShift bs
       in if bitShift == 0
            then rot
            else
              BS.pack
                [ let cur = BS.index rot i
                      nxt = BS.index rot ((i + 1) `mod` n)
                   in (cur `shiftL` bitShift) .|. (nxt `shiftR` (8 - bitShift))
                | i <- [0 .. n - 1]
                ]

intToBytesFixedModel :: Bool -> Int -> Integer -> ByteString
intToBytesFixedModel bigEndian width n =
  let raw = intToBE n
      needed = BS.length raw
      outBE
        | width == 0 = raw
        | needed <= width = BS.replicate (width - needed) 0 <> raw
        | otherwise = error "intToBytesFixedModel: too wide"
   in if bigEndian then outBE else BS.reverse outBE

-- Test tree --------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K159 CEK staged arms, product loop & serialise/writeBits loops"
    [ booleanAndSmallIntProbes ledger
    , bindIntegerProbes ledger
    , stagedBytesProbes ledger
    , stagedConversionProbes ledger
    , stagedIntegerProbes ledger
    , stagedFailureProbes ledger
    , stagedFailureBudgetProbes ledger
    , stagedProductProbes ledger
    , serialiseLoopProbes ledger
    , writeBitsLoopProbes ledger
    , writeBitsFailureLoopProbes ledger
    , continueLoopIntegrationTests
    ]

-- 1. boolean_result_v1 & small_integer_result_v1 -------------------------------

booleanAndSmallIntProbes :: Ledger -> TestTree
booleanAndSmallIntProbes ledger =
  testGroup
    "boolean_result_v1 & small_integer_result_v1"
    [ probe
        ledger
        "cek_staged_arm_v1.boolean_result_v1.mint"
        (plam $ \args -> pbooleanResult # pboolOf (pat 0 args))
        [ c "cost: True" [boolD True] (Returns (boolResultModel True))
        , c "cost: False" [boolD False] (Returns (boolResultModel False))
        ]
    , probe
        ledger
        "cek_staged_arm_v1.small_integer_result_v1.mint"
        (plam $ \args -> psmallIntegerResult # (pasInt # pat 0 args))
        [ c "cost: zero" [I 0] (Returns (smallIntResultModel 0))
        , c "one" [I 1] (Returns (smallIntResultModel 1))
        , c "minus one" [I (-1)] (Returns (smallIntResultModel (-1)))
        , c "23 (1-byte CBOR boundary)" [I 23] (Returns (smallIntResultModel 23))
        , c "24 (2-byte CBOR boundary)" [I 24] (Returns (smallIntResultModel 24))
        , c "-25 (2-byte negative boundary)" [I (-25)] (Returns (smallIntResultModel (-25)))
        , c "cost: int64Min" [I int64MinM] (Returns (smallIntResultModel int64MinM))
        , c "cost: int64Max" [I int64MaxM] (Returns (smallIntResultModel int64MaxM))
        , c "int64Min - 1 fails" [I (int64MinM - 1)] Fails
        , c "int64Max + 1 fails" [I (int64MaxM + 1)] Fails
        ]
    ]

-- 2. bind_integer_v1 -----------------------------------------------------------

bindIntegerProbes :: Ledger -> TestTree
bindIntegerProbes ledger =
  let bigVal = magnitudeInt 10000 3
      bigCbor = serialiseD (I bigVal)
      bigRuns = runsOf (chunksOf bigCbor)
      bigOperands = [[0 .. toInteger (length bigRuns) - 1]]
      bigInputs = armInputsD bigRuns bigOperands
      emptyInputs = armInputsD [] []

      leafRootOf valD = case valD of
        Constr 1 [_, Constr 0 [B r, _, _], _] -> r
        _ -> error "leafRootOf"
      boundOut valD mCanon = Constr 0 [B (leafRootOf valD), optD (fmap canonicalD mCanon)]

      topVal = semanticIntVal topInt
      botVal = semanticIntVal bottomInt
      pastTopVal = semanticIntCborVal pastTopCbor 4096
      pastBotVal = semanticIntCborVal pastBottomCbor 4096
      pastTopRuns = runsOf (chunksOf pastTopCbor)
      pastTopInputs = armInputsD pastTopRuns [[0 .. toInteger (length pastTopRuns) - 1]]
      pastBotRuns = runsOf (chunksOf pastBottomCbor)
      pastBotInputs = armInputsD pastBotRuns [[0 .. toInteger (length pastBotRuns) - 1]]
      topRuns = runsOf (chunksOf (serialiseD (I topInt)))
      topInputs = armInputsD topRuns [[0 .. toInteger (length topRuns) - 1]]
      botRuns = runsOf (chunksOf (serialiseD (I bottomInt)))
      botInputs = armInputsD botRuns [[0 .. toInteger (length botRuns) - 1]]

      v0 = semanticIntVal 0
      vNeg = semanticIntVal (-100000)
      vBig = semanticIntVal bigVal
      wrongMemBig = case vBig of
        Constr 1 [t, p, I m] -> Constr 1 [t, p, I (m + 1)]
        _ -> error "wrongMem"
   in probe
        ledger
        "cek_staged_arm_v1.bind_integer_v1.mint"
        (plam $ \args -> pbindInteger # pat 0 args # pat 1 args # pat 2 args # pboolOf (pat 3 args))
        [ c "cost: inline zero bounded" [emptyInputs, v0, inlineOp (serialiseD (I 0)), boolD True] (Returns (boundOut v0 (Just (canonicalOfInt 0))))
        , c "inline negative bounded" [emptyInputs, vNeg, inlineOp (serialiseD (I (-100000))), boolD True] (Returns (boundOut vNeg (Just (canonicalOfInt (-100000)))))
        , c "cost: staged 10KB integer bounded" [bigInputs, vBig, stagedOp 0, boolD True] (Returns (boundOut vBig (Just (canonicalOfInt bigVal))))
        , c "staged topInt (2^262143 - 1) bounded" [topInputs, topVal, stagedOp 0, boolD True] (Returns (boundOut topVal (Just (canonicalOfInt topInt))))
        , c "staged bottomInt (-2^262143) bounded" [botInputs, botVal, stagedOp 0, boolD True] (Returns (boundOut botVal (Just (canonicalOfInt bottomInt))))
        , c "cost: IntegerLeafOperand returns None even when bounded" [emptyInputs, vBig, intLeafOp bigVal, boolD True] (Returns (boundOut vBig Nothing))
        , c "pastTop (2^262143) unbounded succeeds" [pastTopInputs, pastTopVal, stagedOp 0, boolD False] (Returns (boundOut pastTopVal (Just (False, BS.cons 0x80 (BS.replicate 32767 0)))))
        , c "pastBottom (-2^262143 - 1) unbounded succeeds" [pastBotInputs, pastBotVal, stagedOp 0, boolD False] (Returns (boundOut pastBotVal (Just (True, BS.cons 0x80 (BS.replicate 32767 0)))))
        , c "pastTop bounded fails" [pastTopInputs, pastTopVal, stagedOp 0, boolD True] Fails
        , c "pastBottom bounded fails" [pastBotInputs, pastBotVal, stagedOp 0, boolD True] Fails
        , c "wrong type_cbor fails" [emptyInputs, semanticBytesVal "abc" False, inlineOp (serialiseD (I 0)), boolD False] Fails
        , c "wrong memory fails" [bigInputs, wrongMemBig, stagedOp 0, boolD True] Fails
        , c "tampered inline bytes fails" [emptyInputs, vNeg, inlineOp (serialiseD (I (-99999))), boolD True] Fails
        , c "BytesLeafOperand rejected" [emptyInputs, v0, bytesLeafOp "\x00", boolD False] Fails
        , c "SmallIntegerOperand rejected" [emptyInputs, v0, smallIntOp 0, boolD False] Fails
        , c "negative staged operand index fails" [bigInputs, vBig, stagedOp (-1), boolD True] Fails
        ]

-- 3. verify_staged_bytes_v1 ----------------------------------------------------

stagedBytesProbes :: Ledger -> TestTree
stagedBytesProbes ledger =
  let mkCase tag args res st srcs =
        let mat = stagedMaterialD st srcs
            wit = builtinSuccessWitD tag args res mat
            facts = semanticRootsD BS.empty args res
            (bound, wit') = armBoundWith wit facts
         in ([bound, wit'], stagingTx st)

      p100 = patternBytes 100 3
      p9216 = patternBytes 9216 5
      p9216a = patternBytes 9216 1
      p9216b = patternBytes 9216 9
      p65536_1 = patternBytes 65536 1
      p65536_2 = patternBytes 65536 2
      p65536_3 = patternBytes 65536 3
      pOver = p65536_1 <> "\x01"
      txt9216 = textBytes 9216
      txtOver = textBytes 65536 <> "!"

      -- Tag 10: appendByteString
      stAppend1 = stageOperands [p9216]
      (aAppend1, txAppend1) =
        mkCase
          10
          [semanticBytesVal p100 False, semanticBytesVal p9216 False]
          (semanticPiecesVal [p100, p9216] False)
          stAppend1
          [inlineOp p100, stagedOp 0]
      (aAppendWrong, _) =
        mkCase
          10
          [semanticBytesVal p100 False, semanticBytesVal p9216 False]
          (semanticPiecesVal [p100, flipLastByte p9216] False)
          stAppend1
          [inlineOp p100, stagedOp 0]
      stAppendBound = stageOperands [p65536_1, p65536_2]
      (aAppendBound, txAppendBound) =
        mkCase
          10
          [semanticBytesVal p65536_1 False, semanticBytesVal p65536_2 False]
          (semanticPiecesVal [p65536_1, p65536_2] False)
          stAppendBound
          [stagedOp 0, stagedOp 1]
      stOver = stagePieces [[p65536_1, "\x01"]]
      (aAppendOver, txAppendOver) =
        mkCase
          10
          [semanticPiecesVal [p65536_1, "\x01"] False, semanticBytesVal p100 False]
          (semanticPiecesVal [p65536_1, "\x01", p100] False)
          stOver
          [stagedOp 0, inlineOp p100]

      -- Tag 11: consByteString
      (aCons, txCons) =
        mkCase
          11
          [smallIntResultModel 0xfe, semanticBytesVal p9216 False]
          (semanticBytesVal (BS.cons 0xfe p9216) False)
          stAppend1
          [smallIntOp 0xfe, stagedOp 0]
      (aConsBadByte, _) =
        mkCase
          11
          [smallIntResultModel 256, semanticBytesVal p9216 False]
          (semanticBytesVal (BS.cons 0 p9216) False)
          stAppend1
          [smallIntOp 256, stagedOp 0]

      -- Tag 12: sliceByteString
      (aSlice, txSlice) =
        mkCase
          12
          [smallIntResultModel 500, smallIntResultModel 2000, semanticBytesVal p9216 False]
          (semanticBytesVal (BS.take 2000 (BS.drop 500 p9216)) False)
          stAppend1
          [smallIntOp 500, smallIntOp 2000, stagedOp 0]

      -- Tag 13: lengthOfByteString (unbounded, BytesLeafOperand)
      (aLenLeaf, _) =
        mkCase
          13
          [semanticPiecesVal [p65536_1, "\x01"] False]
          (smallIntResultModel 65537)
          noStaging
          [bytesLeafOp pOver]
      (aLenWrong, _) =
        mkCase
          13
          [semanticPiecesVal [p65536_1, "\x01"] False]
          (smallIntResultModel 65536)
          noStaging
          [bytesLeafOp pOver]

      -- Tag 14: indexByteString
      (aIdx, txIdx) =
        mkCase
          14
          [semanticBytesVal p9216 False, smallIntResultModel 4096]
          (smallIntResultModel (toInteger (BS.index p9216 4096)))
          stAppend1
          [stagedOp 0, smallIntOp 4096]
      (aIdxOob, _) =
        mkCase
          14
          [semanticBytesVal p9216 False, smallIntResultModel 9216]
          (smallIntResultModel 0)
          stAppend1
          [stagedOp 0, smallIntOp 9216]

      -- Tag 15: equalsByteString (BytesLeafOperand)
      (aEqTrue, _) =
        mkCase
          15
          [semanticBytesVal p9216 False, semanticBytesVal p9216 False]
          (boolResultModel True)
          noStaging
          [bytesLeafOp p9216, bytesLeafOp p9216]
      (aEqFalse, _) =
        mkCase
          15
          [semanticBytesVal p9216 False, semanticBytesVal p9216a False]
          (boolResultModel False)
          noStaging
          [bytesLeafOp p9216, bytesLeafOp p9216a]

      -- Tags 16 & 17: lessThan / lessThanEquals
      stCmp = stageOperands [p9216a, p9216]
      (aLtTrue, txCmp) =
        mkCase
          16
          [semanticBytesVal p9216a False, semanticBytesVal p9216 False]
          (boolResultModel (p9216a < p9216))
          stCmp
          [stagedOp 0, stagedOp 1]
      (aLeEq, _) =
        mkCase
          17
          [semanticBytesVal p9216 False, semanticBytesVal p9216 False]
          (boolResultModel True)
          stAppend1
          [stagedOp 0, stagedOp 0]

      -- Hashes: 18 (sha2), 19 (sha3), 20 (blake2b_256), 71 (keccak), 72 (blake2b_224), 86 (ripemd160)
      stHash = stageOperands [p9216b]
      mkHash tag h =
        mkCase
          tag
          [semanticBytesVal p9216b False]
          (semanticBytesVal (h p9216b) False)
          stHash
          [stagedOp 0]
      (aSha2, txHash) = mkHash 18 sha256
      (aSha3, _) = mkHash 19 sha3_256
      (aBlake256, _) = mkHash 20 blake
      (aKeccak, _) = mkHash 71 keccak256
      (aBlake224, _) = mkHash 72 blake2b224
      (aRipemd, _) = mkHash 86 ripemd160

      -- Signatures: 21 (Ed25519) & 53 (Schnorr secp256k1)
      stMsg9216 = stageOperands [p9216a]
      (aEdValid, txMsg9216) =
        mkCase
          21
          [semanticBytesVal ed25519Key False, semanticBytesVal p9216a False, semanticBytesVal ed25519Sig9216 False]
          (boolResultModel True)
          stMsg9216
          [inlineOp ed25519Key, stagedOp 0, inlineOp ed25519Sig9216]
      (aEdFalse, _) =
        mkCase
          21
          [semanticBytesVal ed25519Key False, semanticBytesVal p9216a False, semanticBytesVal (flipLastByte ed25519Sig9216) False]
          (boolResultModel False)
          stMsg9216
          [inlineOp ed25519Key, stagedOp 0, inlineOp (flipLastByte ed25519Sig9216)]
      (aEdBadKey, _) =
        mkCase
          21
          [semanticBytesVal (BS.take 31 ed25519Key) False, semanticBytesVal p9216a False, semanticBytesVal ed25519Sig9216 False]
          (boolResultModel False)
          stMsg9216
          [inlineOp (BS.take 31 ed25519Key), stagedOp 0, inlineOp ed25519Sig9216]
      stMsg65536 = stageOperands [p65536_3]
      (aSchnorrValid, txMsg65536) =
        mkCase
          53
          [semanticBytesVal schnorrKey False, semanticBytesVal p65536_3 False, semanticBytesVal schnorrSig65536 False]
          (boolResultModel True)
          stMsg65536
          [inlineOp schnorrKey, stagedOp 0, inlineOp schnorrSig65536]
      (aSchnorrOffCurve, _) =
        mkCase
          53
          [semanticBytesVal offCurveKey False, semanticBytesVal p9216a False, semanticBytesVal schnorrSig9216 False]
          (boolResultModel False)
          stMsg9216
          [inlineOp offCurveKey, stagedOp 0, inlineOp schnorrSig9216]

      -- Strings: 22 (appendString unbounded), 23 (equalsString leaf unbounded), 24 (encodeUtf8 leaf unbounded), 25 (decodeUtf8)
      stStr = stagePieces [[textBytes 65536, "!"]]
      (aAppendStr, txStr) =
        mkCase
          22
          [semanticPiecesVal [textBytes 65536, "!"] True, semanticBytesVal "ok" True]
          (semanticPiecesVal [textBytes 65536, "!", "ok"] True)
          stStr
          [stagedOp 0, inlineOp "ok"]
      (aEqStr, _) =
        mkCase
          23
          [semanticPiecesVal [textBytes 65536, "!"] True, semanticPiecesVal [textBytes 65536, "!"] True]
          (boolResultModel True)
          noStaging
          [bytesLeafOp txtOver, bytesLeafOp txtOver]
      (aEncodeUtf8, _) =
        mkCase
          24
          [semanticPiecesVal [textBytes 65536, "!"] True]
          (semanticPiecesVal [textBytes 65536, "!"] False)
          noStaging
          [bytesLeafOp txtOver]
      stUtf8 = stageOperands [txt9216]
      (aDecodeUtf8, txUtf8) =
        mkCase
          25
          [semanticBytesVal txt9216 False]
          (semanticBytesVal txt9216 True)
          stUtf8
          [stagedOp 0]
      badUtf8 = "abc\xff"
      (aDecodeUtf8Bad, _) =
        mkCase
          25
          [semanticBytesVal badUtf8 False]
          (semanticBytesVal badUtf8 True)
          noStaging
          [inlineOp badUtf8]

      -- Bitwise: 75..79, 84, 85
      bwL = patternBytes 300 7
      bwR = patternBytes 100 13
      (aAndPad, _) =
        mkCase
          75
          [boolResultModel True, semanticBytesVal bwL False, semanticBytesVal bwR False]
          (semanticBytesVal (andBytesModel True bwL bwR) False)
          noStaging
          [inlineOp bwL, inlineOp bwR]
      (aAndTrunc, _) =
        mkCase
          75
          [boolResultModel False, semanticBytesVal bwL False, semanticBytesVal bwR False]
          (semanticBytesVal (andBytesModel False bwL bwR) False)
          noStaging
          [inlineOp bwL, inlineOp bwR]
      (aOrPad, _) =
        mkCase
          76
          [boolResultModel True, semanticBytesVal bwL False, semanticBytesVal bwR False]
          (semanticBytesVal (orBytesModel True bwL bwR) False)
          noStaging
          [inlineOp bwL, inlineOp bwR]
      (aXorTrunc, _) =
        mkCase
          77
          [boolResultModel False, semanticBytesVal bwL False, semanticBytesVal bwR False]
          (semanticBytesVal (xorBytesModel False bwL bwR) False)
          noStaging
          [inlineOp bwL, inlineOp bwR]
      (aAndBadPad, _) =
        mkCase
          75
          [smallIntResultModel 1, semanticBytesVal bwL False, semanticBytesVal bwR False]
          (semanticBytesVal (andBytesModel True bwL bwR) False)
          noStaging
          [inlineOp bwL, inlineOp bwR]
      (aComp, txComp) =
        mkCase
          78
          [semanticBytesVal p9216 False]
          (semanticBytesVal (BS.map complement p9216) False)
          stAppend1
          [stagedOp 0]
      (aReadBit, _) =
        mkCase
          79
          [semanticBytesVal bwL False, smallIntResultModel 17]
          (boolResultModel (readBitModel bwL 17))
          noStaging
          [inlineOp bwL, smallIntOp 17]
      (aReadBitOob, _) =
        mkCase
          79
          [semanticBytesVal bwL False, smallIntResultModel (8 * 300)]
          (boolResultModel False)
          noStaging
          [inlineOp bwL, smallIntOp (8 * 300)]
      (aCountBits, _) =
        mkCase
          84
          [semanticBytesVal p9216 False]
          (smallIntResultModel (countSetBitsModel p9216))
          stAppend1
          [stagedOp 0]
      (aFindBit, _) =
        mkCase
          85
          [semanticBytesVal bwL False]
          (smallIntResultModel (findFirstSetBitModel bwL))
          noStaging
          [inlineOp bwL]
      (aFindBitZero, _) =
        mkCase
          85
          [semanticBytesVal (BS.replicate 16 0) False]
          (smallIntResultModel (-1))
          noStaging
          [inlineOp (BS.replicate 16 0)]
      -- Unsupported tag 80 in verify_staged_bytes_v1
      (aTag80, _) =
        mkCase
          80
          [semanticBytesVal bwL False]
          (smallIntResultModel 0)
          noStaging
          [inlineOp bwL]
   in probeWith
        ledger
        "cek_staged_arm_v1.verify_staged_bytes_v1.mint"
        ( ofTransaction $ \txFields args ->
            boolOut (pverifyStagedBytes # pat 0 args # pat 1 args # (pasList # pat txReferenceInputs txFields))
        )
        [ txCase "cost: appendByteString inline + staged 9KB" aAppend1 (Returns (boolD True)) (const txAppend1)
        , txCase "appendByteString wrong result returns False" aAppendWrong (Returns (boolD False)) (const txAppend1)
        , txCase "appendByteString two 64KB staged at bound" aAppendBound (Returns (boolD True)) (const txAppendBound)
        , txCase "appendByteString over 64KB fails" aAppendOver Fails (const txAppendOver)
        , txCase "consByteString staged + byte" aCons (Returns (boolD True)) (const txCons)
        , txCase "consByteString byte 256 fails" aConsBadByte Fails (const txCons)
        , txCase "sliceByteString staged" aSlice (Returns (boolD True)) (const txSlice)
        , noTx "cost: lengthOfByteString unbounded leaf" aLenLeaf (Returns (boolD True))
        , noTx "lengthOfByteString wrong length returns False" aLenWrong (Returns (boolD False))
        , txCase "indexByteString staged" aIdx (Returns (boolD True)) (const txIdx)
        , txCase "indexByteString out of bounds fails" aIdxOob Fails (const txIdx)
        , noTx "equalsByteString leaf equal" aEqTrue (Returns (boolD True))
        , noTx "equalsByteString leaf unequal" aEqFalse (Returns (boolD True))
        , txCase "lessThanByteString staged" aLtTrue (Returns (boolD True)) (const txCmp)
        , txCase "lessThanEqualsByteString staged eq" aLeEq (Returns (boolD True)) (const txAppend1)
        , txCase "cost: sha2_256 staged 9KB" aSha2 (Returns (boolD True)) (const txHash)
        , txCase "sha3_256 staged 9KB" aSha3 (Returns (boolD True)) (const txHash)
        , txCase "blake2b_256 staged 9KB" aBlake256 (Returns (boolD True)) (const txHash)
        , txCase "keccak_256 staged 9KB" aKeccak (Returns (boolD True)) (const txHash)
        , txCase "blake2b_224 staged 9KB" aBlake224 (Returns (boolD True)) (const txHash)
        , txCase "ripemd_160 staged 9KB" aRipemd (Returns (boolD True)) (const txHash)
        , txCase "cost: verifyEd25519Signature valid staged 9KB" aEdValid (Returns (boolD True)) (const txMsg9216)
        , txCase "verifyEd25519Signature bad sig claims False" aEdFalse (Returns (boolD True)) (const txMsg9216)
        , txCase "verifyEd25519Signature 31B key fails" aEdBadKey Fails (const txMsg9216)
        , txCase "cost: verifySchnorrSecp256k1Signature valid 64KB" aSchnorrValid (Returns (boolD True)) (const txMsg65536)
        , txCase "verifySchnorrSecp256k1Signature off-curve key fails" aSchnorrOffCurve Fails (const txMsg9216)
        , txCase "appendString unbounded > 64KB" aAppendStr (Returns (boolD True)) (const txStr)
        , noTx "equalsString unbounded leaf" aEqStr (Returns (boolD True))
        , noTx "encodeUtf8 unbounded leaf" aEncodeUtf8 (Returns (boolD True))
        , txCase "decodeUtf8 staged valid" aDecodeUtf8 (Returns (boolD True)) (const txUtf8)
        , noTx "decodeUtf8 invalid bytes fails" aDecodeUtf8Bad Fails
        , noTx "cost: andByteString pad=True" aAndPad (Returns (boolD True))
        , noTx "andByteString pad=False" aAndTrunc (Returns (boolD True))
        , noTx "orByteString pad=True" aOrPad (Returns (boolD True))
        , noTx "xorByteString pad=False" aXorTrunc (Returns (boolD True))
        , noTx "andByteString non-bool padding fails" aAndBadPad Fails
        , txCase "complementByteString staged 9KB" aComp (Returns (boolD True)) (const txComp)
        , noTx "readBit valid index" aReadBit (Returns (boolD True))
        , noTx "readBit out-of-range index fails" aReadBitOob Fails
        , txCase "countSetBits staged 9KB" aCountBits (Returns (boolD True)) (const txAppend1)
        , noTx "findFirstSetBit non-zero" aFindBit (Returns (boolD True))
        , noTx "findFirstSetBit all-zero returns -1" aFindBitZero (Returns (boolD True))
        , noTx "tag 80 rejected in verify_staged_bytes" aTag80 Fails
        ]

-- 4. verify_staged_conversion_v1 -----------------------------------------------

stagedConversionProbes :: Ledger -> TestTree
stagedConversionProbes ledger =
  let mkCase tag args res st srcs =
        let mat = stagedMaterialD st srcs
            wit = builtinSuccessWitD tag args res mat
            facts = semanticRootsD BS.empty args res
            (bound, wit') = armBoundWith wit facts
         in ([bound, wit'], stagingTx st)

      -- Tag 74: byteStringToInteger
      inp9216 = BS.cons 0x5a (patternBytes 9215 3)
      st9216 = stageOperands [inp9216]
      (aBtiBE, tx9216) =
        mkCase
          74
          [boolResultModel True, semanticBytesVal inp9216 False]
          (semanticIntVal (beToInt inp9216))
          st9216
          [stagedOp 0]
      (aBtiLE, _) =
        mkCase
          74
          [boolResultModel False, semanticBytesVal inp9216 False]
          (semanticIntVal (leToInt inp9216))
          st9216
          [stagedOp 0]
      inp513 = BS.cons 0x5a (patternBytes 512 2)
      (aBti513BE, _) =
        mkCase
          74
          [boolResultModel True, semanticBytesVal inp513 False]
          (semanticIntVal (beToInt inp513))
          noStaging
          [inlineOp inp513]
      (aBti513LE, _) =
        mkCase
          74
          [boolResultModel False, semanticBytesVal inp513 False]
          (semanticIntVal (leToInt inp513))
          noStaging
          [inlineOp inp513]
      (aBtiEmpty, _) =
        mkCase
          74
          [boolResultModel True, semanticBytesVal BS.empty False]
          (semanticIntVal 0)
          noStaging
          [inlineOp BS.empty]
      zeros600 = BS.replicate 600 0
      (aBtiZeros, _) =
        mkCase
          74
          [boolResultModel False, semanticBytesVal zeros600 False]
          (semanticIntVal 0)
          noStaging
          [inlineOp zeros600]
      (aBtiWrong, _) =
        mkCase
          74
          [boolResultModel True, semanticBytesVal inp513 False]
          (semanticIntVal (beToInt inp513 + 1))
          noStaging
          [inlineOp inp513]
      (aBtiLeaf, _) =
        mkCase
          74
          [boolResultModel True, semanticBytesVal inp513 False]
          (semanticIntVal (beToInt inp513))
          noStaging
          [bytesLeafOp inp513]

      -- Tag 73: integerToByteString
      n2000 = magnitudeInt 2000 3
      cborN2000 = serialiseD (I n2000)
      stN2000 = stageOperands [cborN2000]
      (aItbBE, txN2000) =
        mkCase
          73
          [boolResultModel True, smallIntResultModel 0, semanticIntVal n2000]
          (semanticBytesVal (intToBytesFixedModel True 0 n2000) False)
          stN2000
          [smallIntOp 0, stagedOp 0]
      (aItbLEPad, _) =
        mkCase
          73
          [boolResultModel False, smallIntResultModel 2048, semanticIntVal n2000]
          (semanticBytesVal (intToBytesFixedModel False 2048 n2000) False)
          stN2000
          [smallIntOp 2048, stagedOp 0]
      (aItbZero, _) =
        mkCase
          73
          [boolResultModel True, smallIntResultModel 4, semanticIntVal 0]
          (semanticBytesVal (BS.replicate 4 0) False)
          noStaging
          [smallIntOp 4, inlineOp (serialiseD (I 0))]
      (aItbNeg, _) =
        mkCase
          73
          [boolResultModel True, smallIntResultModel 0, semanticIntVal (-1)]
          (semanticBytesVal BS.empty False)
          noStaging
          [smallIntOp 0, inlineOp (serialiseD (I (-1)))]
      (aItbTooWide, _) =
        mkCase
          73
          [boolResultModel True, smallIntResultModel 8193, semanticIntVal 1]
          (semanticBytesVal BS.empty False)
          noStaging
          [smallIntOp 8193, inlineOp (serialiseD (I 1))]

      -- Tags 82 & 83: shiftByteString & rotateByteString
      (aShiftLeft, _) =
        mkCase
          82
          [semanticBytesVal inp9216 False, smallIntResultModel 4101]
          (semanticBytesVal (shiftBytesModel inp9216 4101) False)
          st9216
          [stagedOp 0, smallIntOp 4101]
      (aShiftRight, _) =
        mkCase
          82
          [semanticBytesVal inp9216 False, smallIntResultModel (-4101)]
          (semanticBytesVal (shiftBytesModel inp9216 (-4101)) False)
          st9216
          [stagedOp 0, smallIntOp (-4101)]
      (aShiftAll, _) =
        mkCase
          82
          [semanticBytesVal inp9216 False, smallIntResultModel (8 * 9216 + 5)]
          (semanticBytesVal (BS.replicate 9216 0) False)
          st9216
          [stagedOp 0, smallIntOp (8 * 9216 + 5)]
      (aShiftEmpty, _) =
        mkCase
          82
          [semanticBytesVal BS.empty False, smallIntResultModel 13]
          (semanticBytesVal BS.empty False)
          noStaging
          [inlineOp BS.empty, smallIntOp 13]
      (aRotPos, _) =
        mkCase
          83
          [semanticBytesVal inp9216 False, smallIntResultModel 4103]
          (semanticBytesVal (rotateBytesModel inp9216 4103) False)
          st9216
          [stagedOp 0, smallIntOp 4103]
      (aRotNeg, _) =
        mkCase
          83
          [semanticBytesVal inp9216 False, smallIntResultModel (-19)]
          (semanticBytesVal (rotateBytesModel inp9216 (-19)) False)
          st9216
          [stagedOp 0, smallIntOp (-19)]
      (aRotWrong, _) =
        mkCase
          83
          [semanticBytesVal inp9216 False, smallIntResultModel 19]
          (semanticBytesVal (rotateBytesModel inp9216 20) False)
          st9216
          [stagedOp 0, smallIntOp 19]
   in probeWith
        ledger
        "cek_staged_arm_v1.verify_staged_conversion_v1.mint"
        ( ofTransaction $ \txFields args ->
            boolOut (pverifyStagedConversion # pat 0 args # pat 1 args # (pasList # pat txReferenceInputs txFields))
        )
        [ txCase "cost: byteStringToInteger BE staged 9KB" aBtiBE (Returns (boolD True)) (const tx9216)
        , txCase "cost: byteStringToInteger LE staged 9KB" aBtiLE (Returns (boolD True)) (const tx9216)
        , noTx "byteStringToInteger BE 513B inline" aBti513BE (Returns (boolD True))
        , noTx "byteStringToInteger LE 513B inline" aBti513LE (Returns (boolD True))
        , noTx "byteStringToInteger empty -> 0" aBtiEmpty (Returns (boolD True))
        , noTx "byteStringToInteger all-zeros LE -> 0" aBtiZeros (Returns (boolD True))
        , noTx "byteStringToInteger wrong result returns False" aBtiWrong (Returns (boolD False))
        , noTx "byteStringToInteger leaf operand fails" aBtiLeaf Fails
        , txCase "cost: integerToByteString BE width 0 staged 2KB" aItbBE (Returns (boolD True)) (const txN2000)
        , txCase "integerToByteString LE padded to 2048" aItbLEPad (Returns (boolD True)) (const txN2000)
        , noTx "integerToByteString 0 width 4 inline" aItbZero (Returns (boolD True))
        , noTx "integerToByteString negative input fails" aItbNeg Fails
        , noTx "integerToByteString width 8193 fails" aItbTooWide Fails
        , txCase "cost: shiftByteString +4101 staged 9KB" aShiftLeft (Returns (boolD True)) (const tx9216)
        , txCase "shiftByteString -4101 staged 9KB" aShiftRight (Returns (boolD True)) (const tx9216)
        , txCase "shiftByteString shift >= 8*len -> all zeros" aShiftAll (Returns (boolD True)) (const tx9216)
        , noTx "shiftByteString empty input" aShiftEmpty (Returns (boolD True))
        , txCase "cost: rotateByteString +4103 staged 9KB" aRotPos (Returns (boolD True)) (const tx9216)
        , txCase "rotateByteString -19 staged 9KB" aRotNeg (Returns (boolD True)) (const tx9216)
        , txCase "rotateByteString wrong result returns False" aRotWrong (Returns (boolD False)) (const tx9216)
        ]

-- 5. verify_staged_integer_v1 --------------------------------------------------

stagedIntegerProbes :: Ledger -> TestTree
stagedIntegerProbes ledger =
  let mkCase tag args res st srcs =
        let mat = stagedMaterialD st srcs
            wit = builtinSuccessWitD tag args res mat
            facts = semanticRootsD BS.empty args res
            (bound, wit') = armBoundWith wit facts
         in ([bound, wit'], stagingTx st)

      a = magnitudeInt 9216 1
      b = magnitudeInt 5000 2
      stAB = stageOperands [serialiseD (I a), serialiseD (I b)]
      (aAddPP, txAB) =
        mkCase 0 [semanticIntVal a, semanticIntVal b] (semanticIntVal (a + b)) stAB [stagedOp 0, stagedOp 1]
      stPN = stageOperands [serialiseD (I a), serialiseD (I (-b))]
      (aAddPN, txPN) =
        mkCase 0 [semanticIntVal a, semanticIntVal (-b)] (semanticIntVal (a - b)) stPN [stagedOp 0, stagedOp 1]
      stNN = stageOperands [serialiseD (I (-a)), serialiseD (I (-b))]
      (aSubNN, txNN) =
        mkCase 1 [semanticIntVal (-a), semanticIntVal (-b)] (semanticIntVal ((-a) - (-b))) stNN [stagedOp 0, stagedOp 1]
      (aSubCancel, _) =
        mkCase 1 [semanticIntVal a, semanticIntVal a] (semanticIntVal 0) stAB [stagedOp 0, stagedOp 0]
      (aAddWrong, _) =
        mkCase 0 [semanticIntVal a, semanticIntVal b] (semanticIntVal (a + b + 1)) stAB [stagedOp 0, stagedOp 1]
      -- Result past argument bound is allowed (topInt + 1 = pastTopInt)
      stTop = stageOperands [serialiseD (I topInt)]
      (aAddPastBoundResult, txTop) =
        mkCase 0 [semanticIntVal topInt, semanticIntVal 1] (semanticIntVal (topInt + 1)) stTop [stagedOp 0, inlineOp (serialiseD (I 1))]
      -- Argument past bound is refused for addInteger
      stPastTop = stageOperands [pastTopCbor]
      (aAddPastBoundArg, txPastTop) =
        mkCase 0 [semanticIntCborVal pastTopCbor 4096, semanticIntVal 0] (semanticIntCborVal pastTopCbor 4096) stPastTop [stagedOp 0, inlineOp (serialiseD (I 0))]

      -- Tag 7: equalsInteger (unbounded leaf operands)
      (aEqLeafTrue, _) =
        mkCase 7 [semanticIntVal a, semanticIntVal a] (boolResultModel True) noStaging [intLeafOp a, intLeafOp a]
      (aEqLeafFalse, _) =
        mkCase 7 [semanticIntVal a, semanticIntVal b] (boolResultModel False) noStaging [intLeafOp a, intLeafOp b]
      (aEqOverBand, _) =
        let overLeaf = Constr 3 [B (flatRootModel overBandCbor), I (toInteger (BS.length overBandCbor)), I 4097]
            overVal = semanticIntCborVal overBandCbor 4097
         in mkCase 7 [overVal, overVal] (boolResultModel True) noStaging [overLeaf, overLeaf]

      -- Tags 8 & 9: lessThanInteger & lessThanEqualsInteger
      (aLtFalse, _) =
        mkCase 8 [semanticIntVal a, semanticIntVal b] (boolResultModel False) stAB [stagedOp 0, stagedOp 1]
      (aLtTrue, _) =
        mkCase 8 [semanticIntVal (-a), semanticIntVal (-b)] (boolResultModel True) stNN [stagedOp 0, stagedOp 1]
      (aLeEq, _) =
        mkCase 9 [semanticIntVal a, semanticIntVal a] (boolResultModel True) stAB [stagedOp 0, stagedOp 0]
      (aLtLeafFails, _) =
        mkCase 8 [semanticIntVal a, semanticIntVal b] (boolResultModel False) noStaging [intLeafOp a, intLeafOp b]
   in probeWith
        ledger
        "cek_staged_arm_v1.verify_staged_integer_v1.mint"
        ( ofTransaction $ \txFields args ->
            boolOut (pverifyStagedInteger # pat 0 args # pat 1 args # (pasList # pat txReferenceInputs txFields))
        )
        [ txCase "cost: addInteger staged 9KB + 5KB" aAddPP (Returns (boolD True)) (const txAB)
        , txCase "addInteger pos + neg" aAddPN (Returns (boolD True)) (const txPN)
        , txCase "cost: subtractInteger neg - neg" aSubNN (Returns (boolD True)) (const txNN)
        , txCase "subtractInteger self-cancel -> 0" aSubCancel (Returns (boolD True)) (const txAB)
        , txCase "addInteger wrong result returns False" aAddWrong (Returns (boolD False)) (const txAB)
        , txCase "addInteger result past 2^262143 - 1 succeeds" aAddPastBoundResult (Returns (boolD True)) (const txTop)
        , txCase "addInteger argument 2^262143 fails" aAddPastBoundArg Fails (const txPastTop)
        , noTx "cost: equalsInteger leaf equal" aEqLeafTrue (Returns (boolD True))
        , noTx "equalsInteger leaf unequal" aEqLeafFalse (Returns (boolD True))
        , noTx "equalsInteger unbounded 4097-word leaf" aEqOverBand (Returns (boolD True))
        , txCase "cost: lessThanInteger staged" aLtFalse (Returns (boolD True)) (const txAB)
        , txCase "lessThanInteger negative staged" aLtTrue (Returns (boolD True)) (const txNN)
        , txCase "lessThanEqualsInteger equal staged" aLeEq (Returns (boolD True)) (const txAB)
        , noTx "lessThanInteger leaf operand fails" aLtLeafFails Fails
        ]

-- 6. verify_staged_failure_v1 --------------------------------------------------

stagedFailureProbes :: Ledger -> TestTree
stagedFailureProbes ledger =
  let p65536 = patternBytes 65536 0
      pastBoundBytes = semanticPiecesVal [p65536, "\x01"] False
      atBoundBytes = semanticBytesVal p65536 False
      smallB = semanticBytesVal "\x01\x02" False
      overInt = semanticIntCborVal overBandCbor 4097
      pastTopVal = semanticIntCborVal pastTopCbor 4096
      pastBotVal = semanticIntCborVal pastBottomCbor 4096
      topVal = semanticIntVal topInt
      twoWordInt = semanticIntVal ((2 :: Integer) ^ (64 :: Int))
      oneWordPos = semanticIntVal ((2 :: Integer) ^ (64 :: Int) - 1)
      oneWordNeg = semanticIntVal (-((2 :: Integer) ^ (63 :: Int)) - 1)
      emptyMat = stagedMaterialD noStaging []

      stPastTop = stageOperands [pastTopCbor]
      stPastBot = stageOperands [pastBottomCbor]
      stTop = stageOperands [serialiseD (I topInt)]

      b20000 = patternBytes 20000 3
      badUtf8Prefix = "valid ascii prefix " <> "\xc3\x28" <> "tail"
      badUtf8Lead1 = "ok\x80"
      badUtf8Lead3 = "ok\xe0\x80\x80"
      badUtf8Lead4 = "ok\xf5\x80\x80\x80"
      stBadUtf8 = stageOperands [badUtf8Prefix]
      validUtf8 = "all valid utf8!"
      stValidUtf8 = stageOperands [validUtf8]
   in probeWith
        ledger
        "cek_staged_arm_v1.verify_staged_failure_v1.mint"
        ( ofTransaction $ \txFields args ->
            boolOut (pverifyStagedFailure # (pasInt # pat 0 args) # (pasList # pat 1 args) # pat 2 args # (pasList # pat txReferenceInputs txFields))
        )
        [ noTx "cost: addInteger > 4096 words -> True" [I 0, List [overInt, zeroIntModel], emptyMat] (Returns (boolD True))
        , noTx "equalsInteger > 4096 words -> False" [I 7, List [overInt, overInt], emptyMat] (Returns (boolD False))
        , txCase "cost: addInteger 4096 words pastTop -> True" [I 0, List [pastTopVal, zeroIntModel], stagedMaterialD stPastTop [stagedOp 0, intLeafOp 0]] (Returns (boolD True)) (const (stagingTx stPastTop))
        , txCase "subtractInteger 4096 words pastBottom -> True" [I 1, List [zeroIntModel, pastBotVal], stagedMaterialD stPastBot [intLeafOp 0, stagedOp 0]] (Returns (boolD True)) (const (stagingTx stPastBot))
        , txCase "addInteger 4096 words topInt in-range -> False" [I 0, List [topVal, zeroIntModel], stagedMaterialD stTop [stagedOp 0, intLeafOp 0]] (Returns (boolD False)) (const (stagingTx stTop))
        , noTx "addInteger 4096 words leaf-only -> False" [I 0, List [topVal, zeroIntModel], stagedMaterialD noStaging [intLeafOp topInt, intLeafOp 0]] (Returns (boolD False))
        , noTx "cost: appendByteString > 8192 words -> True" [I 10, List [pastBoundBytes, smallB], emptyMat] (Returns (boolD True))
        , noTx "appendByteString at 8192 words -> False" [I 10, List [atBoundBytes, smallB], emptyMat] (Returns (boolD False))
        , noTx "consByteString 2-word byte -> True" [I 11, List [twoWordInt, smallB], emptyMat] (Returns (boolD True))
        , noTx "sliceByteString 2-word start -> True" [I 12, List [twoWordInt, zeroIntModel, smallB], emptyMat] (Returns (boolD True))
        , noTx "lengthOfByteString unbounded -> False" [I 13, List [pastBoundBytes], emptyMat] (Returns (boolD False))
        , noTx "cost: indexByteString index == len -> True" [I 14, List [semanticBytesVal b20000 False, smallIntResultModel 20000], stagedMaterialD noStaging [bytesLeafOp b20000, smallIntOp 20000]] (Returns (boolD True))
        , noTx "indexByteString negative index -> True" [I 14, List [semanticBytesVal b20000 False, smallIntResultModel (-1)], stagedMaterialD noStaging [bytesLeafOp b20000, smallIntOp (-1)]] (Returns (boolD True))
        , noTx "indexByteString in-range index -> False" [I 14, List [semanticBytesVal b20000 False, smallIntResultModel 19999], stagedMaterialD noStaging [bytesLeafOp b20000, smallIntOp 19999]] (Returns (boolD False))
        , txCase "cost: decodeUtf8 invalid 2-byte seq -> True" [I 25, List [semanticBytesVal badUtf8Prefix False], stagedMaterialD stBadUtf8 [stagedOp 0, smallIntOp 19]] (Returns (boolD True)) (const (stagingTx stBadUtf8))
        , noTx "decodeUtf8 invalid 1-byte continuation -> True" [I 25, List [semanticBytesVal badUtf8Lead1 False], stagedMaterialD noStaging [inlineOp badUtf8Lead1, smallIntOp 2]] (Returns (boolD True))
        , noTx "decodeUtf8 overlong 3-byte seq -> True" [I 25, List [semanticBytesVal badUtf8Lead3 False], stagedMaterialD noStaging [inlineOp badUtf8Lead3, smallIntOp 2]] (Returns (boolD True))
        , noTx "decodeUtf8 invalid 4-byte lead -> True" [I 25, List [semanticBytesVal badUtf8Lead4 False], stagedMaterialD noStaging [inlineOp badUtf8Lead4, smallIntOp 2]] (Returns (boolD True))
        , txCase "decodeUtf8 valid UTF-8 -> False" [I 25, List [semanticBytesVal validUtf8 False], stagedMaterialD stValidUtf8 [stagedOp 0, smallIntOp 0]] (Returns (boolD False)) (const (stagingTx stValidUtf8))
        , noTx "decodeUtf8 invalid prefix fails" [I 25, List [semanticBytesVal badUtf8Prefix False], stagedMaterialD noStaging [inlineOp badUtf8Prefix, smallIntOp 20]] Fails
        , noTx "verifyEd25519 msg > 8192 words -> True" [I 21, List [smallB, pastBoundBytes, smallB], emptyMat] (Returns (boolD True))
        , noTx "verifyEd25519 key > 8192 words (msg ok) -> False" [I 21, List [pastBoundBytes, smallB, smallB], emptyMat] (Returns (boolD False))
        , noTx "byteStringToInteger input > 8192 words -> True" [I 74, List [boolResultModel True, pastBoundBytes], emptyMat] (Returns (boolD True))
        , noTx "andByteString operand > 8192 words -> True" [I 75, List [boolResultModel True, pastBoundBytes, smallB], emptyMat] (Returns (boolD True))
        , noTx "readBit bit index == 8*len -> True" [I 79, List [semanticBytesVal b20000 False, smallIntResultModel (8 * 20000)], stagedMaterialD noStaging [bytesLeafOp b20000, smallIntOp (8 * 20000)]] (Returns (boolD True))
        , noTx "readBit bit index in-range -> False" [I 79, List [semanticBytesVal b20000 False, smallIntResultModel (8 * 20000 - 1)], stagedMaterialD noStaging [bytesLeafOp b20000, smallIntOp (8 * 20000 - 1)]] (Returns (boolD False))
        , noTx "shiftByteString 1-word amount > int64Max -> True" [I 82, List [pastBoundBytes, oneWordPos], stagedMaterialD noStaging [bytesLeafOp "\x01", smallIntOp ((2 :: Integer) ^ (64 :: Int) - 1)]] (Returns (boolD True))
        , noTx "rotateByteString 1-word amount < int64Min -> True" [I 83, List [pastBoundBytes, oneWordNeg], stagedMaterialD noStaging [bytesLeafOp "\x01", smallIntOp (-((2 :: Integer) ^ (63 :: Int)) - 1)]] (Returns (boolD True))
        , noTx "shiftByteString in-range int64 amount -> False" [I 82, List [pastBoundBytes, smallIntResultModel int64MaxM], stagedMaterialD noStaging [bytesLeafOp "\x01", smallIntOp int64MaxM]] (Returns (boolD False))
        , noTx "integerToByteString width 8193 -> True" [I 73, List [boolResultModel True, smallIntResultModel 8193, zeroIntModel], stagedMaterialD noStaging [smallIntOp 8193]] (Returns (boolD True))
        , noTx "integerToByteString width -1 -> True" [I 73, List [boolResultModel True, smallIntResultModel (-1), zeroIntModel], stagedMaterialD noStaging [smallIntOp (-1)]] (Returns (boolD True))
        , noTx "integerToByteString width 8192 -> False" [I 73, List [boolResultModel True, smallIntResultModel 8192, zeroIntModel], stagedMaterialD noStaging [smallIntOp 8192]] (Returns (boolD False))
        , noTx "writeBits input > 512 words -> True" [I 80, List [semanticBytesVal (patternBytes 4097 0) False, indicesSemanticVal [], boolResultModel True], emptyMat] (Returns (boolD True))
        , noTx "writeBits input at 512 words -> False" [I 80, List [semanticBytesVal (patternBytes 4096 0) False, indicesSemanticVal [], boolResultModel True], emptyMat] (Returns (boolD False))
        , noTx "replicateByte 2-word count -> True" [I 81, List [twoWordInt, zeroIntModel], emptyMat] (Returns (boolD True))
        , noTx "unhandled tag 52 -> False" [I 52, List [smallB, smallB, smallB], emptyMat] (Returns (boolD False))
        ]

-- 7. staged_failure_budget_v1 --------------------------------------------------

stagedFailureBudgetProbes :: Ledger -> TestTree
stagedFailureBudgetProbes ledger =
  let topVal = semanticIntVal topInt
      pastTopVal = semanticIntCborVal pastTopCbor 4096
      stTop = stageOperands [serialiseD (I topInt)]
      stPastTop = stageOperands [pastTopCbor]
      p65536 = patternBytes 65536 3
      pastBoundBytes = semanticPiecesVal [p65536, "\x01"] False
      emptyMat = stagedMaterialD noStaging []
      big1025 = semanticIntVal (magnitudeInt 8193 1)
      ok1024 = semanticIntVal (magnitudeInt 8192 1)
      z31 = BS.replicate 31 0
      z32 = BS.replicate 32 0
      z33 = BS.replicate 33 0
      z64 = BS.replicate 64 0
      z65 = BS.replicate 65 0
   in probeWith
        ledger
        "cek_staged_arm_v1.staged_failure_budget_v1.mint"
        ( ofTransaction $ \txFields args ->
            pstagedFailureBudgetData # (pasInt # pat 0 args) # (pasList # pat 1 args) # pat 2 args # (pasList # pat txReferenceInputs txFields)
        )
        [ txCase "cost: divideInteger 4096w in-range / 0 charged" [I 3, List [topVal, zeroIntModel], stagedMaterialD stTop [stagedOp 0, intLeafOp 0]] (Returns (divisionBudgetModel 3 4096 1)) (const (stagingTx stTop))
        , txCase "modInteger 4096w in-range / 0 charged" [I 6, List [topVal, zeroIntModel], stagedMaterialD stTop [stagedOp 0, intLeafOp 0]] (Returns (divisionBudgetModel 6 4096 1)) (const (stagingTx stTop))
        , txCase "divideInteger 4096w pastTop / 0 uncharged" [I 3, List [pastTopVal, zeroIntModel], stagedMaterialD stPastTop [stagedOp 0, intLeafOp 0]] (Returns (budgetD 0 0)) (const (stagingTx stPastTop))
        , noTx "cost: uncharged over-bound bytes -> (0, 0)" [I 10, List [pastBoundBytes, semanticBytesVal "\x01" False], emptyMat] (Returns (budgetD 0 0))
        , noTx "cost: integerToByteString width 8192 input 1025w charged" [I 73, List [boolResultModel True, smallIntResultModel 8192, big1025], stagedMaterialD noStaging [smallIntOp 8192]] (Returns (integerToBytesBudgetModel 8192 1025))
        , noTx "integerToByteString width 0 input 1025w charged" [I 73, List [boolResultModel False, smallIntResultModel 0, big1025], stagedMaterialD noStaging [smallIntOp 0]] (Returns (integerToBytesBudgetModel 0 1025))
        , noTx "integerToByteString input 1024w (not past) fails" [I 73, List [boolResultModel True, smallIntResultModel 0, ok1024], stagedMaterialD noStaging [smallIntOp 0]] Fails
        , noTx "cost: Ed25519 bad key 31B charged" [I 21, List [semanticBytesVal z31 False, semanticBytesVal p65536 False, semanticBytesVal z64 False], stagedMaterialD noStaging [bytesLeafOp z31, bytesLeafOp p65536, bytesLeafOp z64]] (Returns (signatureBudgetModel 21 8192))
        , noTx "Ed25519 bad sig 65B charged" [I 21, List [semanticBytesVal z32 False, semanticBytesVal p65536 False, semanticBytesVal z65 False], stagedMaterialD noStaging [bytesLeafOp z32, bytesLeafOp p65536, bytesLeafOp z65]] (Returns (signatureBudgetModel 21 8192))
        , noTx "Ed25519 valid lengths fails" [I 21, List [semanticBytesVal z32 False, semanticBytesVal p65536 False, semanticBytesVal z64 False], stagedMaterialD noStaging [bytesLeafOp z32, bytesLeafOp p65536, bytesLeafOp z64]] Fails
        , noTx "cost: Schnorr off-curve inline key charged" [I 53, List [semanticBytesVal offCurveKey False, semanticBytesVal p65536 False, semanticBytesVal z64 False], stagedMaterialD noStaging [inlineOp offCurveKey, bytesLeafOp p65536, bytesLeafOp z64]] (Returns (signatureBudgetModel 53 8192))
        , noTx "Schnorr on-curve inline key fails" [I 53, List [semanticBytesVal onCurveKey False, semanticBytesVal p65536 False, semanticBytesVal z64 False], stagedMaterialD noStaging [inlineOp onCurveKey, bytesLeafOp p65536, bytesLeafOp z64]] Fails
        , noTx "Schnorr off-curve leaf-only key fails" [I 53, List [semanticBytesVal offCurveKey False, semanticBytesVal p65536 False, semanticBytesVal z64 False], stagedMaterialD noStaging [bytesLeafOp offCurveKey, bytesLeafOp p65536, bytesLeafOp z64]] Fails
        , noTx "cost: ECDSA wrong key 32B charged" [I 52, List [semanticBytesVal z32 False, semanticBytesVal z32 False, semanticBytesVal z64 False], stagedMaterialD noStaging [bytesLeafOp z32, bytesLeafOp z32, bytesLeafOp z64]] (Returns (signatureBudgetModel 52 4))
        , noTx "ECDSA wrong msg 31B charged" [I 52, List [semanticBytesVal z33 False, semanticBytesVal z31 False, semanticBytesVal z64 False], stagedMaterialD noStaging [bytesLeafOp z33, bytesLeafOp z31, bytesLeafOp z64]] (Returns (signatureBudgetModel 52 4))
        , noTx "ECDSA valid lengths (33,32,64) fails" [I 52, List [semanticBytesVal z33 False, semanticBytesVal z32 False, semanticBytesVal z64 False], stagedMaterialD noStaging [bytesLeafOp z33, bytesLeafOp z32, bytesLeafOp z64]] Fails
        , noTx "non-failing tag 13 fails" [I 13, List [pastBoundBytes], emptyMat] Fails
        ]

-- 8. advance_product_v1 --------------------------------------------------------

stagedProductProbes :: Ledger -> TestTree
stagedProductProbes ledger =
  let limbBase :: Integer
      limbBase = (2 :: Integer) ^ (4096 :: Int)

      toLimbsM :: Integer -> [Integer]
      toLimbsM 0 = []
      toLimbsM n = (n `mod` limbBase) : toLimbsM (n `div` limbBase)

      prodCount :: Integer -> Integer -> Integer -> Maybe Integer -> Integer
      prodCount tag a b mQ =
        let aMag = toLimbsM (abs a)
            bMag = toLimbsM (abs b)
            xMag = case mQ of Nothing -> aMag; Just q -> toLimbsM (abs q)
         in toInteger (max 1 (if tag == 2 then length aMag + length bMag else max (length aMag) (length xMag + length bMag)))

      -- Independent pure-Haskell column simulator for expected ProductStateV1
      simProduct :: Integer -> Integer -> Integer -> Maybe Integer -> Bool -> Integer -> Integer -> Maybe Data
      simProduct tag a b mQ hasClaimed startCol endCol =
        let aMag = toLimbsM (abs a)
            bMag = toLimbsM (abs b)
            xMag = case mQ of Nothing -> aMag; Just q -> toLimbsM (abs q)
            signsDiffer = (a < 0) /= (b < 0)
            reversed = (tag == 3 || tag == 6) && signsDiffer
            resVal
              | tag == 2 = a * b
              | tag == 5 = a `rem` b
              | tag == 6 = a `mod` b
              | otherwise = 0
            cNeg = hasClaimed && resVal < 0
            cLimbs = if hasClaimed then toLimbsM (if resVal < 0 then (-resVal) - 1 else resVal) else []
            count = prodCount tag a b mQ
            at0 xs i = if i < length xs then xs !! i else 0
            col k = sum [at0 xMag i * at0 bMag (k - i) | i <- [0 .. k], i < length xMag, k - i < length bMag]
            step (carry, borrow, ord, inc) k =
              let val = col k + carry
                  carry' = val `div` limbBase
                  low = val `mod` limbBase
                  aL = at0 aMag k
                  bL = at0 bMag k
                  (limb, borrow', ord')
                    | tag == 2 = (low, 0, 0)
                    | otherwise =
                        let diff = if reversed then low - aL - borrow else aL - low - borrow
                            br = if diff < 0 then 1 else 0
                            rm = diff + br * limbBase
                            o' = if rm > bL then 1 else if rm < bL then -1 else ord
                         in (rm, br, o')
                  inc'
                    | not hasClaimed = 0
                    | otherwise =
                        let sp = at0 cLimbs k + inc
                            i' = if sp == limbBase then 1 else 0
                         in if limb == sp - i' * limbBase then i' else error "simProduct mismatch"
               in (carry', borrow', ord', inc')
            initState = (0, 0, 0, if cNeg then 1 else 0)
            (c', b', o', i') = foldl step initState [0 .. fromInteger endCol - 1]
         in if startCol >= endCol || endCol > count
              then error "simProduct bounds"
              else
                if endCol == count
                  then
                    if i' == 0 && (tag == 2 || (b' == 0 && o' == -1))
                      then Nothing
                      else error "simProduct final invariant failed"
                  else Just (productStateD c' b' o' i')

      mkProdCase tag a b mQ mRes st srcs =
        let args = [semanticIntVal a, semanticIntVal b]
            res = case mRes of
              Just r -> semanticIntVal r
              Nothing -> case mQ of Just q -> semanticIntVal q; Nothing -> error "mkProdCase"
            mat = stagedMaterialD st srcs
            wit = builtinSuccessWitD tag args res mat
            facts = semanticRootsD BS.empty args res
         in (facts, wit, stagingTx st)

      -- Multi-limb operands: 2048B (4 limbs) x 1536B (3 limbs) -> 7 columns
      aPos = magnitudeInt 2048 1
      bPos = magnitudeInt 1536 2
      prodPP = aPos * bPos
      stMulPP = stageOperands [serialiseD (I aPos), serialiseD (I bPos), serialiseD (I prodPP)]
      (fMulPP, wMulPP, txMulPP) = mkProdCase 2 aPos bPos Nothing (Just prodPP) stMulPP [stagedOp 0, stagedOp 1, stagedOp 2]
      stMulPP_hop1 = simProduct 2 aPos bPos Nothing True 0 1
      stMulPP_hop4 = simProduct 2 aPos bPos Nothing True 0 4

      -- Negative product (-aPos * bPos) multi-hop (exercises negative increment carry!)
      prodNP = (-aPos) * bPos
      stMulNP = stageOperands [serialiseD (I (-aPos)), serialiseD (I bPos), serialiseD (I prodNP)]
      (fMulNP, wMulNP, txMulNP) = mkProdCase 2 (-aPos) bPos Nothing (Just prodNP) stMulNP [stagedOp 0, stagedOp 1, stagedOp 2]
      stMulNP_hop3 = simProduct 2 (-aPos) bPos Nothing True 0 3

      -- All-0xff carry propagation across limbs: (2^4096 - 1) * (-1) -> negative power-of-2 boundary (all-ones words!)
      pow4096 = (2 :: Integer) ^ (4096 :: Int)
      (fNegPow, wNegPow, txNegPow) =
        mkProdCase 2 (-pow4096) 1 Nothing (Just (-pow4096)) noStaging [inlineOp (serialiseD (I (-pow4096))), inlineOp (serialiseD (I 1)), inlineOp (serialiseD (I (-pow4096)))]

      -- Zero * negative -> canonical zero
      (fZeroNeg, wZeroNeg, txZeroNeg) =
        mkProdCase 2 0 (-aPos) Nothing (Just 0) (stageOperands [serialiseD (I (-aPos))]) [inlineOp (serialiseD (I 0)), stagedOp 0, inlineOp (serialiseD (I 0))]

      -- Off-by-one refusal
      (fMulBad, wMulBad, txMulBad) =
        mkProdCase 2 aPos bPos Nothing (Just (prodPP + 1)) (stageOperands [serialiseD (I aPos), serialiseD (I bPos), serialiseD (I (prodPP + 1))]) [stagedOp 0, stagedOp 1, stagedOp 2]

      -- Wrong sign refusal
      (fMulBadSign, wMulBadSign, txMulBadSign) =
        mkProdCase 2 (-aPos) bPos Nothing (Just prodPP) (stageOperands [serialiseD (I (-aPos)), serialiseD (I bPos), serialiseD (I prodPP)]) [stagedOp 0, stagedOp 1, stagedOp 2]

      -- Division family: dividend ~ 2560B (5 limbs), divisor ~ 1024B (2 limbs) -> q is 3 limbs -> count = 5
      dvnd = magnitudeInt 2560 5
      dvsr = magnitudeInt 1024 7
      -- Second pair where x_count + b_count = 4 + 2 = 6 > a_count = 5 (tests max(a_count, x_count + b_count))
      dvndHi = magnitudeInt 2560 9
      dvsrLo = magnitudeInt 1024 3
      qHi = (-dvndHi) `div` dvsrLo
      stDivHi = stageOperands [serialiseD (I (-dvndHi)), serialiseD (I dvsrLo), serialiseD (I qHi)]
      (fDivHi, wDivHi, txDivHi) = mkProdCase 3 (-dvndHi) dvsrLo (Just qHi) Nothing stDivHi [stagedOp 0, stagedOp 1, stagedOp 2]
      divHiCount = prodCount 3 (-dvndHi) dvsrLo (Just qHi)

      -- tag 3: divideInteger (-dvnd, dvsr) -> floor division, signs differ -> reversed = True!
      qDiv = (-dvnd) `div` dvsr
      stDiv = stageOperands [serialiseD (I (-dvnd)), serialiseD (I dvsr), serialiseD (I qDiv)]
      (fDiv, wDiv, txDiv) = mkProdCase 3 (-dvnd) dvsr (Just qDiv) Nothing stDiv [stagedOp 0, stagedOp 1, stagedOp 2]
      divCount = prodCount 3 (-dvnd) dvsr (Just qDiv)
      stDiv_hop2 = simProduct 3 (-dvnd) dvsr (Just qDiv) False 0 2

      -- tag 4: quotientInteger (-dvnd, dvsr) -> trunc division, reversed = False
      qQuot = (-dvnd) `quot` dvsr
      stQuot = stageOperands [serialiseD (I (-dvnd)), serialiseD (I dvsr), serialiseD (I qQuot)]
      (fQuot, wQuot, txQuot) = mkProdCase 4 (-dvnd) dvsr (Just qQuot) Nothing stQuot [stagedOp 0, stagedOp 1, stagedOp 2]
      quotCount = prodCount 4 (-dvnd) dvsr (Just qQuot)

      -- tag 5: remainderInteger (-dvnd, dvsr) -> result is negative remainder
      rRem = (-dvnd) `rem` dvsr
      stRem = stageOperands [serialiseD (I (-dvnd)), serialiseD (I dvsr), serialiseD (I qQuot), serialiseD (I rRem)]
      (fRem, wRem, txRem) = mkProdCase 5 (-dvnd) dvsr (Just qQuot) (Just rRem) stRem [stagedOp 0, stagedOp 1, stagedOp 2, stagedOp 3]
      remCount = prodCount 5 (-dvnd) dvsr (Just qQuot)
      stRem_hop3 = simProduct 5 (-dvnd) dvsr (Just qQuot) True 0 3

      -- tag 6: modInteger (-dvnd, dvsr) -> result is positive mod, reversed = True
      rMod = (-dvnd) `mod` dvsr
      stMod = stageOperands [serialiseD (I (-dvnd)), serialiseD (I dvsr), serialiseD (I qDiv), serialiseD (I rMod)]
      (fMod, wMod, txMod) = mkProdCase 6 (-dvnd) dvsr (Just qDiv) (Just rMod) stMod [stagedOp 0, stagedOp 1, stagedOp 2, stagedOp 3]
      modCount = prodCount 6 (-dvnd) dvsr (Just qDiv)

      -- Division by zero refusal (0 divisor)
      (fDivZero, wDivZero, txDivZero) =
        mkProdCase 4 100 0 (Just 0) Nothing noStaging [inlineOp (serialiseD (I 100)), inlineOp (serialiseD (I 0)), inlineOp (serialiseD (I 0))]

      -- Wrong quotient (off by 1) refusal
      qBad = dvnd `quot` dvsr + 1
      (fQuotBad, wQuotBad, txQuotBad) =
        mkProdCase 4 dvnd dvsr (Just qBad) Nothing (stageOperands [serialiseD (I dvnd), serialiseD (I dvsr), serialiseD (I qBad)]) [stagedOp 0, stagedOp 1, stagedOp 2]
      quotBadCount = prodCount 4 dvnd dvsr (Just qBad)

      -- Exact divisibility (remainder = 0, negative dividend)
      dvndExact = -(dvsr * 17)
      (fRemExact, wRemExact, txRemExact) =
        mkProdCase 5 dvndExact dvsr (Just (-17)) (Just 0) (stageOperands [serialiseD (I dvndExact), serialiseD (I dvsr)]) [stagedOp 0, stagedOp 1, inlineOp (serialiseD (I (-17))), inlineOp (serialiseD (I 0))]
   in probeWith
        ledger
        "cek_staged_product_v1.advance_product_v1.mint"
        ( ofTransaction $ \txFields args ->
            pmaybeDataOut
              # ( padvanceProduct
                    # (pasInt # pat 0 args)
                    # pat 1 args
                    # pat 2 args
                    # (pasList # pat txReferenceInputs txFields)
                    # (pfromLoopCursor # pat 3 args)
                    # (pasInt # pat 4 args)
                )
        )
        [ txCase "cost: multiplyInteger hop 0 [0,1)" [I 31, fMulPP, wMulPP, loopCursorD Nothing, I 1] (Returns (optD stMulPP_hop1)) (const txMulPP)
        , txCase "cost: multiplyInteger middle hop [1,4)" [I 31, fMulPP, wMulPP, loopCursorD (fmap (1,) stMulPP_hop1), I 4] (Returns (optD stMulPP_hop4)) (const txMulPP)
        , txCase "cost: multiplyInteger final hop [4,7)" [I 31, fMulPP, wMulPP, loopCursorD (fmap (4,) stMulPP_hop4), I 7] (Returns (optD (simProduct 2 aPos bPos Nothing True 4 7))) (const txMulPP)
        , txCase "multiplyInteger single-hop [0,7)" [I 31, fMulPP, wMulPP, loopCursorD Nothing, I 7] (Returns (optD (simProduct 2 aPos bPos Nothing True 0 7))) (const txMulPP)
        , txCase "multiplyInteger negative hop 0 [0,3)" [I 31, fMulNP, wMulNP, loopCursorD Nothing, I 3] (Returns (optD stMulNP_hop3)) (const txMulNP)
        , txCase "multiplyInteger negative final hop [3,7)" [I 31, fMulNP, wMulNP, loopCursorD (fmap (3,) stMulNP_hop3), I 7] (Returns (optD (simProduct 2 (-aPos) bPos Nothing True 3 7))) (const txMulNP)
        , txCase "multiplyInteger negative -2^4096 (all-ones words)" [I 31, fNegPow, wNegPow, loopCursorD Nothing, I 3] (Returns (optD (simProduct 2 (-pow4096) 1 Nothing True 0 3))) (const txNegPow)
        , txCase "multiplyInteger 0 * negative -> canonical zero" [I 31, fZeroNeg, wZeroNeg, loopCursorD Nothing, I 4] (Returns (optD (simProduct 2 0 (-aPos) Nothing True 0 4))) (const txZeroNeg)
        , txCase "multiplyInteger off-by-one fails" [I 31, fMulBad, wMulBad, loopCursorD Nothing, I 7] Fails (const txMulBad)
        , txCase "multiplyInteger wrong sign fails" [I 31, fMulBadSign, wMulBadSign, loopCursorD Nothing, I 7] Fails (const txMulBadSign)
        , txCase "multiplyInteger cursor >= end fails" [I 31, fMulPP, wMulPP, loopCursorD (fmap (1,) stMulPP_hop1), I 1] Fails (const txMulPP)
        , txCase "multiplyInteger end > count fails" [I 31, fMulPP, wMulPP, loopCursorD Nothing, I 8] Fails (const txMulPP)
        , txCase "cost: divideInteger (-a)/b hop 0 [0,2)" [I 31, fDiv, wDiv, loopCursorD Nothing, I 2] (Returns (optD stDiv_hop2)) (const txDiv)
        , txCase "divideInteger (-a)/b final hop [2,5)" [I 31, fDiv, wDiv, loopCursorD (fmap (2,) stDiv_hop2), I divCount] (Returns (optD (simProduct 3 (-dvnd) dvsr (Just qDiv) False 2 divCount))) (const txDiv)
        , txCase "divideInteger x_count+b_count > a_count [0,6)" [I 31, fDivHi, wDivHi, loopCursorD Nothing, I divHiCount] (Returns (optD (simProduct 3 (-dvndHi) dvsrLo (Just qHi) False 0 divHiCount))) (const txDivHi)
        , txCase "quotientInteger (-a)/b single-hop" [I 31, fQuot, wQuot, loopCursorD Nothing, I quotCount] (Returns (optD (simProduct 4 (-dvnd) dvsr (Just qQuot) False 0 quotCount))) (const txQuot)
        , txCase "cost: remainderInteger (-a)%b hop 0 [0,3)" [I 31, fRem, wRem, loopCursorD Nothing, I 3] (Returns (optD stRem_hop3)) (const txRem)
        , txCase "remainderInteger (-a)%b final hop [3,5)" [I 31, fRem, wRem, loopCursorD (fmap (3,) stRem_hop3), I remCount] (Returns (optD (simProduct 5 (-dvnd) dvsr (Just qQuot) True 3 remCount))) (const txRem)
        , txCase "cost: modInteger (-a) mod b single-hop" [I 31, fMod, wMod, loopCursorD Nothing, I modCount] (Returns (optD (simProduct 6 (-dvnd) dvsr (Just qDiv) True 0 modCount))) (const txMod)
        , txCase "remainderInteger exact divisibility -> 0" [I 31, fRemExact, wRemExact, loopCursorD Nothing, I 3] (Returns (optD (simProduct 5 dvndExact dvsr (Just (-17)) True 0 3))) (const txRemExact)
        , txCase "quotientInteger division by zero fails" [I 31, fDivZero, wDivZero, loopCursorD Nothing, I 1] Fails (const txDivZero)
        , txCase "quotientInteger wrong quotient fails" [I 31, fQuotBad, wQuotBad, loopCursorD Nothing, I quotBadCount] Fails (const txQuotBad)
        ]

-- 9. advance_serialise_v1 ------------------------------------------------------

serialiseLoopProbes :: Ledger -> TestTree
serialiseLoopProbes ledger =
  let -- Verbatim TypeScript-twin golden from cek-core-semantic-serialise-loop-golden.test.ak
      smallMixedBytes =
        hexBS
          "d87c9f1a000f42405f5840030a11181f262d343b424950575e656c737a81888f969da4abb2b9c0c7ced5dce3eaf1f8ff060d141b222930373e454c535a61686f767d848b9299a0a7aeb5bc5824c3cad1d8dfe6edf4fb020910171e252c333a41484f565d646b727980878e959ca3aab1b8ffa20145030a11181f43030a119f0203ffd8668218c89fc25f584001030a11181f262d343b424950575e656c737a81888f969da4abb2b9c0c7ced5dce3eaf1f8ff060d141b222930373e454c535a61686f767d848b9299a0a7aeb546bcc3cad1d8dfff80ffd905029fc35002030a11181f262d343b424950575e65ff9fd87980171818ffff"
      smallMixedSummary =
        Constr 0 [B (hexBS "54fec5157ae9e7ad804699aeb7a424870bc83947a8fc4cac44ab492037558f8f"), I 246, I 108]
      smallMixedArg = Constr 1 [B dataTypeCborM, smallMixedSummary, I 108]
      smallMixedRes = semanticBytesVal smallMixedBytes False
      smallMixedFacts = semanticRootsD BS.empty [smallMixedArg] smallMixedRes
      -- Golden uses reference(10) = TxOutRef (blake "\x0a") 10
      goldenRef10 = TxOutRef (TxId (toBuiltin (blake "\x0a"))) 10
      goldenTx =
        emptyTx
          { referenceInputs =
              [ TxInInfo
                  goldenRef10
                  ( TxOut
                      (Address (PubKeyCredential (PubKeyHash (toBuiltin (BS.replicate 28 7)))) Nothing)
                      (adaValue 2_000_000)
                      (OutputDatum (Datum (toBuiltin (runDatum [smallMixedBytes]))))
                      Nothing
                  )
              ]
          }

      gHop0 = hexData "d8799f9fd8799f58205b4b01a4a3892ea3751793da57f072ae08eec694ddcda872239fc8239e4bcd1b0affff9f00ff8040ff"
      gSt0 = hexData "d8799fd87b9f03ff5820ef8ad3b3615e5a257fa4bb895b4415fbe8d95314cf48c6541fa772e82e5004e1d8799f0118f69fd8799f0058208b17b1c94f8797baf53dbde9ec9df04fc4ee149c43530c96f3577076334ea1bf18f6ffffffd8799fd8799fd8799f58205b4b01a4a3892ea3751793da57f072ae08eec694ddcda872239fc8239e4bcd1b0aff03ffffff"
      gHop1 = hexData "d8799f9fd8799f58205b4b01a4a3892ea3751793da57f072ae08eec694ddcda872239fc8239e4bcd1b0affff9f00ff805820ef8ad3b3615e5a257fa4bb895b4415fbe8d95314cf48c6541fa772e82e5004e1ff"
      gSt1 = hexData "d8799fd87b9f03ff5820d406db6309d661fd14db918a274da510a0b8c934ff36cd96ebbb87434e2c3351d8799f0118f69fd8799f0058208b17b1c94f8797baf53dbde9ec9df04fc4ee149c43530c96f3577076334ea1bf18f6ffffffd8799fd8799fd8799f58205b4b01a4a3892ea3751793da57f072ae08eec694ddcda872239fc8239e4bcd1b0aff08ffffff"
      gSt44 = hexData "d8799fd87e9fd87b9f03ffd8799f58206306519fe199006ccb7c7ba4658e2e1d25ea8bc62cfc3320654575457abe9c540518ed1863ffff5820d406db6309d661fd14db918a274da510a0b8c934ff36cd96ebbb87434e2c3351d8799f0118f69fd8799f0058208b17b1c94f8797baf53dbde9ec9df04fc4ee149c43530c96f3577076334ea1bf18f6ffffffd87a80ff"
      gHop44 = hexData "d8799f80809fd8799fd8799f58205878baecdb6fa734f53d7efdc677b81e7e414f79e62e70f5f8180ece43d5300a0505ffffff5820ef8ad3b3615e5a257fa4bb895b4415fbe8d95314cf48c6541fa772e82e5004e1ff"
      gSt45 = hexData "d8799fd87e9fd87b9f03ffd8799f582035e8d0028216f7c48138c768ad40787dac8fbec1e8ede339fe93b1522a0d215f0618f21868ffff5820ef8ad3b3615e5a257fa4bb895b4415fbe8d95314cf48c6541fa772e82e5004e1d8799f0118f69fd8799f0058208b17b1c94f8797baf53dbde9ec9df04fc4ee149c43530c96f3577076334ea1bf18f6ffffffd87a80ff"
      gHop45 = hexData "d8799f80809fd87a9fd87980ffff40ff"
      gHop4_0 = hexData "d8799f9fd8799f58205b4b01a4a3892ea3751793da57f072ae08eec694ddcda872239fc8239e4bcd1b0affff9f00ff8040ff"
      gSt4_0 = hexData "d8799fd87d9f04ff5820390a79fc4525d23aefb585fcf8547ca37fb519fdcfcdfeae56512c2ba1842773d8799f0118f69fd8799f0058208b17b1c94f8797baf53dbde9ec9df04fc4ee149c43530c96f3577076334ea1bf18f6ffffffd8799fd8799fd8799f58205b4b01a4a3892ea3751793da57f072ae08eec694ddcda872239fc8239e4bcd1b0aff1873ffffff"

      -- Multi-run out-of-ledger-order test (2 runs for 15,000-byte B leaf)
      longContent = patternBytes 15000 1
      longCbor = serialiseD (B longContent)
      longRuns = runsOf (chunksOf longCbor)
      -- Stage run 1 at seed 10 and run 0 at seed 11 so order [1, 0] is byte order!
      ref10 = refOf 10
      ref11 = refOf 11
      outOfOrderTx =
        emptyTx
          { referenceInputs =
              [ otherInput 1
              , stagingInput 10 (longRuns !! 1)
              , stagingInput 11 (head longRuns)
              ]
          }
      longSummary = bytesDataSummaryModel 15000 (flatRootModel longContent)
      longSummaryMem = case longSummary of Constr 0 [_, _, I m] -> m; _ -> error "longSummary"
      longArg = Constr 1 [B dataTypeCborM, longSummary, I longSummaryMem]
      longRes = semanticBytesVal longCbor False
      longFacts = semanticRootsD BS.empty [longArg] longRes
      outOfOrderHop = serialiseHopD [ref10, ref11] [1, 0] [] BS.empty
      longMaxEnd = 16 * bytesMemoryModel (toInteger (BS.length longCbor))

      -- Single-hop small integer I 0
      zeroCbor = serialiseD (I 0)
      stZero = stageOperands [zeroCbor]
      zeroSummary = dataSummaryModel (I 0)
      zeroFacts = semanticRootsD BS.empty [Constr 1 [B dataTypeCborM, zeroSummary, I 5]] (semanticBytesVal zeroCbor False)
      zeroHop = serialiseHopD [refOf 10] [0] [] BS.empty

      -- Non-canonical CBOR refusal (#"1817" for 23)
      badCbor = "\x18\x17"
      stBad = stageOperands [badCbor]
      badFacts = semanticRootsD BS.empty [Constr 1 [B dataTypeCborM, dataSummaryModel (I 23), I 5]] (semanticBytesVal badCbor False)
      badHop = serialiseHopD [refOf 10] [0] [] BS.empty

      -- Wrong result summary at Finished
      wrongResFacts = semanticRootsD BS.empty [smallMixedArg] (semanticBytesVal (flipLastByte smallMixedBytes) False)
   in probeWith
        ledger
        "cek_staged_loops_v1.advance_serialise_v1.mint"
        ( ofTransaction $ \txFields args ->
            pmaybeDataOut
              # ( padvanceSerialise
                    # pat 0 args
                    # pat 1 args
                    # (pasList # pat txReferenceInputs txFields)
                    # (pfromLoopCursor # pat 2 args)
                    # (pasInt # pat 3 args)
                )
        )
        [ txCase "cost: golden small_mixed hop 0 (limit=1)" [smallMixedFacts, gHop0, loopCursorD Nothing, I 1] (Returns (optD (Just gSt0))) (const goldenTx)
        , txCase "golden small_mixed hop 1 (carried tail)" [smallMixedFacts, gHop1, loopCursorD (Just (1, gSt0)), I 2] (Returns (optD (Just gSt1))) (const goldenTx)
        , txCase "golden small_mixed hop 44 (stack pop, no carry)" [smallMixedFacts, gHop44, loopCursorD (Just (44, gSt44)), I 45] (Returns (optD (Just gSt45))) (const goldenTx)
        , txCase "cost: golden small_mixed hop 45 (Finished -> None)" [smallMixedFacts, gHop45, loopCursorD (Just (45, gSt45)), I 46] (Returns (optD Nothing)) (const goldenTx)
        , txCase "cost: golden small_mixed limit=4 hop 0" [smallMixedFacts, gHop4_0, loopCursorD Nothing, I 4] (Returns (optD (Just gSt4_0))) (const goldenTx)
        , txCase "cost: multi-run 15KB leaf out-of-ledger order [1,0]" [longFacts, outOfOrderHop, loopCursorD Nothing, I longMaxEnd] (Returns (optD Nothing)) (const outOfOrderTx)
        , txCase "small I 0 finishes in one hop" [zeroFacts, zeroHop, loopCursorD Nothing, I 16] (Returns (optD Nothing)) (const (stagingTx stZero))
        , txCase "non-canonical CBOR (1817) refused" [badFacts, badHop, loopCursorD Nothing, I 16] Fails (const (stagingTx stBad))
        , txCase "cursor >= end fails" [smallMixedFacts, gHop1, loopCursorD (Just (1, gSt0)), I 1] Fails (const goldenTx)
        , txCase "end > 16 * result_memory fails" [zeroFacts, zeroHop, loopCursorD Nothing, I 17] Fails (const (stagingTx stZero))
        , txCase "bad stack_root fails" [smallMixedFacts, gHop0, loopCursorD (Just (1, gSt0)), I 2] Fails (const goldenTx)
        , txCase "wrong result root at Finished fails" [wrongResFacts, gHop45, loopCursorD (Just (45, gSt45)), I 46] Fails (const goldenTx)
        ]

-- 10. advance_write_bits_v1 ----------------------------------------------------

writeBitsLoopProbes :: Ledger -> TestTree
writeBitsLoopProbes ledger =
  let -- Verbatim TypeScript-twin golden from cek-core-staged-write-bits-loop-golden.test.ak
      gWit =
        hexData
          "d905189f18509fd87a9f439f01ffd8799f5820940db4e283bcb5d5110e299c2139c7f072b11440a36d3b4673891cdd078a48140205ff01ffd87a9f449f0500ffd8799f5820c18ec216f3b274c4c530f663739a301fe09f02589443033e9fa6f71361f313880b1831ff09ffd87a9f439f04ffd8799f58209525e1ea4350de9f831fc817b64355d7c3e26427effb7f4ca9bd29541d5eda390304ff01ffffd87a9f439f01ffd8799f582017e370582d9c04c87dff89514ac316423363758a6c0413ee57bf30bdebbc634c0205ff01ffd8799fd8799f8080ff80ffff"
      (gArgs, gRes) = case gWit of
        Constr 31 [_, List as', r, _] -> (as', r)
        _ -> error "gWit"
      resRoot = BS.replicate 32 0x77
      gFacts = semanticRootsD resRoot gArgs gRes
      gPre = preMachineStateD
      -- Golden budget for 1-word input, 9 indices: cpu = 281145 + 18848 * 9 = 450777, mem = 1
      gPost = exactStateModel gPre 1 resRoot emptyEnvRootM (BS.replicate 32 0x22) 0 450777 1
      gBound = coreBoundD gPre gPost (blake (serialiseD gWit)) 5 31 3 gFacts
      gBoundBadCpu = coreBoundD gPre (exactStateModel gPre 1 resRoot emptyEnvRootM (BS.replicate 32 0x22) 0 450778 1) (blake (serialiseD gWit)) 5 31 3 gFacts

      gHop0 = hexData "d8799fd8799fd8799f4109095820346bab1682432a69769b0a21a9635051b7a84c466ff9dba700bbe47fa2540203ffff9f00ffd8799f58202abd5f40f493d9b51db26aa2e8f170b4bffcd5d002406cdd0fa58dffb7a9bbba08081828ffff"
      gSt0 = hexData "d8799f410958202abd5f40f493d9b51db26aa2e8f170b4bffcd5d002406cdd0fa58dffb7a9bbba09ff"
      gHop1 = hexData "d8799fd87a809f07ffd8799f5820acc9655bf0344937c6c74aa974c927235c3b633b96e72aa646e14c89681046ef07071823ffff"
      gSt1 = hexData "d8799f41895820acc9655bf0344937c6c74aa974c927235c3b633b96e72aa646e14c89681046ef09ff"
      gSt7 = hexData "d8799f41ef58208a9bccabac40fbaae6aaf8309c5ab48ec8cba3c14d597979f975c9194a1a04d909ff"
      gHop8 = hexData "d8799fd87a809f00ffd8799f58208c446a903f125939fd6e036b313c52340c9ac0539e6730f08e95eaec9052fa56000000ffff"
      gHopAll9 = hexData "d8799fd8799fd8799f4109095820346bab1682432a69769b0a21a9635051b7a84c466ff9dba700bbe47fa2540203ffff9f000703030106020500ffd8799f58208c446a903f125939fd6e036b313c52340c9ac0539e6730f08e95eaec9052fa56000000ffff"

      -- Clearing (set = False) single hop on 2-byte input "\xff\xff" clearing bits [0, 8, 15] -> "\x7e\xfe"
      clrIn = "\xff\xff"
      clrOut = "\x7e\xfe"
      clrIdxs = [0, 8, 15]
      clrTails = suffixesModel clrIdxs
      clrWholeRoot = case head clrTails of Constr 0 [B r, _, _, _] -> r; _ -> error "clrWholeRoot"
      clrArgs = [semanticBytesVal clrIn False, indicesSemanticVal clrIdxs, boolResultModel False]
      clrRes = semanticBytesVal clrOut False
      clrFacts = semanticRootsD resRoot clrArgs clrRes
      clrBudgetCpu = 281145 + 18848 * 3
      clrPost = exactStateModel gPre 1 resRoot emptyEnvRootM (BS.replicate 32 0x22) 0 clrBudgetCpu 1
      clrBound = coreBoundD gPre clrPost (BS.replicate 32 0x55) 5 31 3 clrFacts
      clrHop = writeBitsHopD (Just (writeBitsStartD clrIn 3 clrWholeRoot)) clrIdxs emptyDataListSummaryModel

      -- Refusal hops
      emptyItemsHop = writeBitsHopD (Just (writeBitsStartD clrIn 3 clrWholeRoot)) [] (head clrTails)
      noStartHop = writeBitsHopD Nothing clrIdxs emptyDataListSummaryModel
      badInputHop = writeBitsHopD (Just (writeBitsStartD "\xff\xfe" 3 clrWholeRoot)) clrIdxs emptyDataListSummaryModel
      badCountHop = writeBitsHopD (Just (writeBitsStartD clrIn 4 clrWholeRoot)) clrIdxs emptyDataListSummaryModel
      oobIdxHop = writeBitsHopD (Just (writeBitsStartD "\xff" 1 (case head (suffixesModel [8]) of Constr 0 [B r, _, _, _] -> r; _ -> error "oob"))) [8] emptyDataListSummaryModel
      oobFacts = semanticRootsD resRoot [semanticBytesVal "\xff" False, indicesSemanticVal [8], boolResultModel True] (semanticBytesVal "\xff" False)
   in probe
        ledger
        "cek_staged_loops_v1.advance_write_bits_v1.mint"
        ( plam $ \args ->
            pmaybeDataOut
              # ( padvanceWriteBits
                    # pat 0 args
                    # pat 1 args
                    # pat 2 args
                    # (pfromLoopCursor # pat 3 args)
                    # (pasInt # pat 4 args)
                )
        )
        [ c "cost: golden 9-of-1B hop 0 (limit=1)" [gBound, gFacts, gHop0, loopCursorD Nothing, I 1] (Returns (optD (Just gSt0)))
        , c "golden 9-of-1B hop 1 (middle)" [gBound, gFacts, gHop1, loopCursorD (Just (1, gSt0)), I 2] (Returns (optD (Just gSt1)))
        , c "cost: golden 9-of-1B hop 8 (final -> None)" [gBound, gFacts, gHop8, loopCursorD (Just (8, gSt7)), I 9] (Returns (optD Nothing))
        , c "cost: golden 9-of-1B all 9 in one hop" [gBound, gFacts, gHopAll9, loopCursorD Nothing, I 9] (Returns (optD Nothing))
        , c "clearing bits (set = False) in one hop" [clrBound, clrFacts, clrHop, loopCursorD Nothing, I 3] (Returns (optD Nothing))
        , c "wrong post CPU charge fails" [gBoundBadCpu, gFacts, gHop8, loopCursorD (Just (8, gSt7)), I 9] Fails
        , c "empty items list fails" [clrBound, clrFacts, emptyItemsHop, loopCursorD Nothing, I 0] Fails
        , c "end != cursor + opened fails" [clrBound, clrFacts, clrHop, loopCursorD Nothing, I 2] Fails
        , c "missing start on first hop fails" [clrBound, clrFacts, noStartHop, loopCursorD Nothing, I 3] Fails
        , c "wrong input bytes fails" [clrBound, clrFacts, badInputHop, loopCursorD Nothing, I 3] Fails
        , c "wrong items_count fails" [clrBound, clrFacts, badCountHop, loopCursorD Nothing, I 3] Fails
        , c "out-of-range bit index fails" [clrBound, oobFacts, oobIdxHop, loopCursorD Nothing, I 1] Fails
        ]

-- 11. advance_write_bits_failure_v1 --------------------------------------------

writeBitsFailureLoopProbes :: Ledger -> TestTree
writeBitsFailureLoopProbes ledger =
  let inp = patternBytes 4 1 -- 32 bits: valid 0..31
      idxsFail = [0, 15, 31, 32, 1] -- bad index 32 at position 3
      tailsFail = suffixesModel idxsFail
      rootOf (Constr 0 [B r, _, _, _]) = r
      rootOf _ = error "rootOf"
      argsFail = [semanticBytesVal inp False, indicesSemanticVal idxsFail, boolResultModel True]
      witFail = builtinFailureWitD 80 argsFail (stagedMaterialD noStaging [])
      pre = preMachineStateD
      postOk = exactStateModel pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 0 0
      postBadCpu = exactStateModel pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 1 0
      boundOk = coreBoundD pre postOk (blake (serialiseD witFail)) 7 36 1 (Constr 0 [])
      boundBadCpu = coreBoundD pre postBadCpu (blake (serialiseD witFail)) 7 36 1 (Constr 0 [])

      -- Hop 0 opens [0, 15] (all valid) -> continues with WriteBitsWalkV1(4, root(tailsFail !! 2))
      hop0 = writeBitsHopD (Just (writeBitsStartD inp 5 (rootOf (head tailsFail)))) [0, 15] (tailsFail !! 2)
      walkAfter0 = writeBitsWalkD 4 (rootOf (tailsFail !! 2))
      -- Hop 1 opens [31, 32] (32 >= 32!) -> finishes with None
      hop1 = writeBitsHopD Nothing [31, 32] (tailsFail !! 4)

      -- Negative index on first hop
      idxsNeg = [-1]
      tailsNeg = suffixesModel idxsNeg
      witNeg = builtinFailureWitD 80 [semanticBytesVal inp False, indicesSemanticVal idxsNeg, boolResultModel True] (stagedMaterialD noStaging [])
      hopNeg = writeBitsHopD (Just (writeBitsStartD inp 1 (rootOf (head tailsNeg)))) [-1] emptyDataListSummaryModel

      -- All valid indices reaching empty_data_list_root -> must FAIL!
      idxsAllValid = [0, 31]
      tailsValid = suffixesModel idxsAllValid
      witValid = builtinFailureWitD 80 [semanticBytesVal inp False, indicesSemanticVal idxsAllValid, boolResultModel True] (stagedMaterialD noStaging [])
      hopAllValid = writeBitsHopD (Just (writeBitsStartD inp 2 (rootOf (head tailsValid)))) [0, 31] emptyDataListSummaryModel
   in probe
        ledger
        "cek_staged_loops_v1.advance_write_bits_failure_v1.mint"
        ( plam $ \args ->
            pmaybeDataOut
              # ( padvanceWriteBitsFailure
                    # pat 0 args
                    # pat 1 args
                    # pat 2 args
                    # (pfromLoopCursor # pat 3 args)
                    # (pasInt # pat 4 args)
                )
        )
        [ c "cost: hop 0 valid indices -> Some(WriteBitsWalkV1)" [boundOk, witFail, hop0, loopCursorD Nothing, I 2] (Returns (optD (Just walkAfter0)))
        , c "cost: hop 1 finds index 32 -> None" [boundOk, witFail, hop1, loopCursorD (Just (2, walkAfter0)), I 4] (Returns (optD Nothing))
        , c "first-hop negative index -1 -> None" [boundOk, witNeg, hopNeg, loopCursorD Nothing, I 1] (Returns (optD Nothing))
        , c "non-zero CPU charge on halt fails" [boundBadCpu, witFail, hop1, loopCursorD (Just (2, walkAfter0)), I 4] Fails
        , c "all valid indices reaching empty list fails" [boundOk, witValid, hopAllValid, loopCursorD Nothing, I 2] Fails
        , c "wrong opened_root (tampered tail) fails" [boundOk, witFail, writeBitsHopD Nothing [31, 32] emptyDataListSummaryModel, loopCursorD (Just (2, walkAfter0)), I 4] Fails
        , c "missing start on first hop fails" [boundOk, witFail, writeBitsHopD Nothing [0, 15] (tailsFail !! 2), loopCursorD Nothing, I 2] Fails
        , c "wrong input bytes on first hop fails" [boundOk, witFail, writeBitsHopD (Just (writeBitsStartD (flipLastByte inp) 5 (rootOf (head tailsFail)))) [0, 15] (tailsFail !! 2), loopCursorD Nothing, I 2] Fails
        ]

-- 12. Direct pcontinueLoop integration & D2 sibling-thread rejection -----------

continueLoopIntegrationTests :: TestTree
continueLoopIntegrationTests =
  let threadPolicyBS = BS.replicate 28 0xaa
      threadPolicyCs = CurrencySymbol (toBuiltin threadPolicyBS)
      proverBS = BS.replicate 28 0xbb
      proverPkh = PubKeyHash (toBuiltin proverBS)
      inHashBS = BS.replicate 28 0xcc
      inHash = ScriptHash (toBuiltin inHashBS)
      nextHashBS = BS.replicate 28 0xdd
      nextHash = ScriptHash (toBuiltin nextHashBS)
      tokName = TokenName "cek-loop-tok"
      ownRefV3 = refOf 50
      ownRefD = toData ownRefV3
      threadVal = value 2_000_000 [(threadPolicyCs, tokName, 1)]

      expHdrD = Constr 0 [I 1000, B (BS.replicate 28 0xde), B (BS.replicate 28 0xee)]
      stepDatumOf bound =
        Constr 0 [B proverBS, Constr 0 [bound], expHdrD]

      -- Honest single-hop product loop (7 * 3 = 21) via pcontinueLoop + padvanceProduct
      argsP = [semanticIntVal 7, semanticIntVal 3]
      resP = semanticIntVal 21
      matP = stagedMaterialD noStaging [inlineOp (serialiseD (I 7)), inlineOp (serialiseD (I 3)), inlineOp (serialiseD (I 21))]
      witP = builtinSuccessWitD 2 argsP resP matP
      witPH = blake (serialiseD witP)
      factsP = semanticRootsD BS.empty argsP resP
      boundIn = coreBoundD preMachineStateD preMachineStateD witPH 5 31 3 factsP
      boundOut = coreBoundD preMachineStateD preMachineStateD witPH 5 31 4 factsP
      inOut =
        TxOut
          (Address (ScriptCredential inHash) Nothing)
          threadVal
          (OutputDatum (Datum (toBuiltin (stepDatumOf boundIn))))
          Nothing
      outNext =
        TxOut
          (Address (ScriptCredential nextHash) Nothing)
          threadVal
          (OutputDatum (Datum (toBuiltin (stepDatumOf boundOut))))
          Nothing
      actionD = Constr 0 [I 0, I 0, witP, I 2]
      goodTx =
        emptyTx
          { inputs = [TxInInfo ownRefV3 inOut]
          , outputs = [outNext]
          , fee = 100_000
          , signatories = [proverPkh]
          , redeemers = [(Spending ownRefV3, actionD)]
          }
      -- Control: second input holding a DIFFERENT token name under threadPolicyCs still succeeds
      otherTokOut =
        TxOut
          (Address (PubKeyCredential proverPkh) Nothing)
          (value 2_000_000 [(threadPolicyCs, TokenName "other-thread-tok", 1)])
          NoOutputDatum
          Nothing
      otherSiblingTx =
        goodTx
          { inputs =
              [ TxInInfo ownRefV3 inOut
              , TxInInfo (refOf 51) otherTokOut
              ]
          }
      -- D2 attack: second input holding the same thread token name!
      dupSiblingTx =
        goodTx
          { inputs =
              [ TxInInfo ownRefV3 inOut
              , TxInInfo (refOf 51) inOut
              ]
          }

      loopScript = compiled $ plam $ \ctx ->
        plet (ptxInfoOf ctx) $ \txFields ->
          pcheck $
            pcontinueLoopUnpacked
              preprodTesting
              (pconstant nextHashBS)
              (pconstant threadPolicyBS)
              (pconstant (B proverBS))
              (pconstant expHdrD)
              (pconstant boundIn)
              (pconstant actionD)
              3
              (pconstant ownRefD)
              txFields
              (\inner from end -> padvanceProduct # 31 # inner # pconstant witP # (pasList # pat txReferenceInputs txFields) # from # end)

      evalOn tx = do
        let ctxData = toData (spendingContext tx ownRefV3)
        _ <- evaluate (length (show ctxData))
        pure $ case evaluated loopScript [ctxData] of
          (Just _, _) -> True
          (Nothing, _) -> False
   in testGroup
        "pcontinueLoop + padvanceProduct integration & D2 uniqueness"
        [ testCase "honest single-hop product loop succeeds through pcontinueLoop" $ do
            ok <- evalOn goodTx
            assertBool "expected accept" ok
        , testCase "sibling input with distinct token name succeeds" $ do
            ok <- evalOn otherSiblingTx
            assertBool "expected accept with distinct sibling token" ok
        , testCase "D2 rejects same-name sibling thread input" $ do
            ok <- evalOn dupSiblingTx
            assertBool "expected reject on duplicate sibling thread" (not ok)
        ]
