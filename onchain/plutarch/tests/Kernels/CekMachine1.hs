{- | First slice of the CEK machine kernel (K146):

* "Midgard.Lib.Cek.Proof.Machine" (completing 100% of @cek-proof-v1.ak@) against
  all 23 probes of @cek_proof_machine_v1.ak@;
* "Midgard.Lib.Cek.Machine.Core" (lines 1–1023 of @cek-machine-v1.ak@) against
  all 10 probes of @cek_machine_core_v1.ak@ plus direct unit tests for the
  reusable internal helpers exported for K147.

Every fixed 'Returns' value comes from the independent Haskell model in
"Kernels.Cek1.Model" / this module or from the Aiken unit-test goldens in
@cek-proof-v1.test.ak@ and @cek-machine-v1.test.ak@ — never from the port.
-}
module Kernels.CekMachine1 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cek1.Model
import Midgard.Lib.Cek.Machine.Core
import Midgard.Lib.Cek.Machine.Return (pverifyReturnStep)
import Midgard.Lib.Cek.Proof.Machine
import Midgard.Lib.Data (pat, pevaluated)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), probe)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "cek machine kernel, first slice (K146)"
    [ testGroup "aiken golden vectors" goldenVectorTests
    , testGroup "cek_proof_machine_v1" (proofProbes ledger)
    , testGroup "cek_machine_core_v1" (machineCoreProbes ledger)
    , testGroup "machine core helpers" helperUnitTests
    ]

-- Port wrappers -----------------------------------------------------------------

bsAt :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
bsAt i xs = pasByteStr # pat i xs

intAt :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intAt i xs = pasInt # pat i xs

pbool :: Term s PBool -> Term s PData
pbool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pbytes :: Term s PByteString -> Term s PData
pbytes = pB

pint :: Term s PInteger -> Term s PData
pint = pI

c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

-- Independent Haskell models ----------------------------------------------------

uint32Max, uint64Max :: Integer
uint32Max = 4_294_967_295
uint64Max = 18_446_744_073_709_551_615

h :: Int -> ByteString
h n = BS.replicate 32 (fromIntegral n)

h01, h02, h03, h04, shortHash, longHash :: ByteString
h01 = h 1
h02 = h 2
h03 = h 3
h04 = h 4
shortHash = BS.replicate 31 0xab
longHash = BS.replicate 33 0xab

emptyEnv, emptyCont, errTerm :: ByteString
emptyEnv = blake "MidgardCekEnvironmentNodeV1\x81\x00"
emptyCont = blake "MidgardCekContinuationNodeV1\x81\x00"
errTerm = blake "MidgardCekTermNodeV1\x81\x06"

emptyDataListHash, emptyDataPairHash :: ByteString
emptyDataListHash = blake "MidgardCekDataListNodeV1\x80"
emptyDataPairHash = blake "MidgardCekDataPairNodeV1\x80"

termHash :: ByteString -> ByteString
termHash pre = blake ("MidgardCekTermNodeV1" <> pre)

contHash :: ByteString -> ByteString
contHash pre = blake ("MidgardCekContinuationNodeV1" <> pre)

varTermH :: Integer -> ByteString
varTermH i = termHash ("\x82\x00" <> uint i)

delayTermH, lambdaTermH, constTermH, ctxConstTermH, forceTermH :: ByteString -> ByteString
delayTermH b = termHash ("\x82\x01" <> item b)
lambdaTermH b = termHash ("\x82\x02" <> item b)
constTermH v = termHash ("\x82\x04" <> item v)
ctxConstTermH v = termHash ("\x82\x0a" <> item v)
forceTermH t = termHash ("\x82\x05" <> item t)

appTermH :: ByteString -> ByteString -> ByteString
appTermH f a = termHash ("\x83\x03" <> item f <> item a)

builtinTermH :: Integer -> ByteString
builtinTermH t = termHash ("\x82\x07" <> uint t)

constrTermH :: Integer -> Integer -> ByteString -> ByteString
constrTermH t cnt r = termHash ("\x84\x08" <> uint t <> uint cnt <> item r)

caseTermH :: ByteString -> Integer -> ByteString -> ByteString
caseTermH s cnt r = termHash ("\x84\x09" <> item s <> uint cnt <> item r)

envNodeH :: ByteString -> ByteString -> Integer -> ByteString
envNodeH v t len = blake ("MidgardCekEnvironmentNodeV1\x84\x01" <> item v <> item t <> uint len)

forceContH :: ByteString -> ByteString
forceContH t = contHash ("\x83\x01\x00" <> item t)

applyArgContH :: ByteString -> ByteString -> ByteString -> ByteString
applyArgContH a e t = contHash ("\x85\x01\x01" <> item a <> item e <> item t)

applyFnContH :: ByteString -> ByteString -> ByteString
applyFnContH f t = contHash ("\x84\x01\x02" <> item f <> item t)

constrContH :: Integer -> Integer -> ByteString -> Integer -> ByteString -> ByteString -> ByteString -> ByteString
constrContH tag rc rr vc vr e t =
  contHash ("\x89\x01\x03" <> uint tag <> uint rc <> item rr <> uint vc <> item vr <> item e <> item t)

caseContH :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
caseContH bc br e t = contHash ("\x86\x01\x04" <> uint bc <> item br <> item e <> item t)

applyValContH :: ByteString -> ByteString -> ByteString
applyValContH v t = contHash ("\x84\x01\x05" <> item v <> item t)

caseSelectContH :: ByteString -> ByteString -> Integer -> ByteString
caseSelectContH e t vc = contHash ("\x85\x01\x06" <> item e <> item t <> uint vc)

caseApplyContH :: ByteString -> ByteString -> ByteString
caseApplyContH e bc = contHash ("\x84\x01\x07" <> item e <> item bc)

blobBranchH :: ByteString -> ByteString -> Integer -> ByteString
blobBranchH l r len = blake ("MidgardCekBlobBranchV1\x83" <> item l <> item r <> uint len)

machineStateH :: Integer -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> ByteString
machineStateH m idx f e ct a cp mm =
  blake ("MidgardCekMachineStateV1\x89\x01" <> uint m <> uint idx <> item f <> item e <> item ct <> uint a <> uint cp <> uint mm)

lambdaValH, delayValH :: ByteString -> ByteString -> ByteString
lambdaValH b e = valueHash ("\x83\x01" <> item b <> item e)
delayValH b e = valueHash ("\x83\x02" <> item b <> item e)

constrValH :: Integer -> Integer -> ByteString -> ByteString
constrValH t cnt r = valueHash ("\x84\x03" <> uint t <> uint cnt <> item r)

builtinValH :: Integer -> Integer -> Integer -> ByteString -> ByteString
builtinValH t fc ac ar = valueHash ("\x85\x04" <> uint t <> uint fc <> uint ac <> item ar)

blsMlValH :: ByteString -> ByteString
blsMlValH e = valueHash ("\x82\x05" <> item e)

stateD :: Integer -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Data
stateD m idx f e ct a cp mm =
  Constr 0 [I m, I idx, B f, B e, B ct, I a, I cp, I mm]

controlD ::
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Data
controlD tag res src srem slen smem dst drem dlen dmem cp mm =
  Constr 0 [I tag, B res, B src, I srem, I slen, I smem, B dst, I drem, I dlen, I dmem, I cp, I mm]

encodeControlModel ::
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString
encodeControlModel tag res src srem slen smem dst drem dlen dmem cp mm =
  "\x8c"
    <> serialiseD (I tag)
    <> item res
    <> item src
    <> serialiseD (I srem)
    <> serialiseD (I slen)
    <> serialiseD (I smem)
    <> item dst
    <> serialiseD (I drem)
    <> serialiseD (I dlen)
    <> serialiseD (I dmem)
    <> serialiseD (I cp)
    <> serialiseD (I mm)

hashControlModel ::
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString
hashControlModel tag res src srem slen smem dst drem dlen dmem cp mm =
  blake ("MidgardCekMapConversionControlV1" <> encodeControlModel tag res src srem slen smem dst drem dlen dmem cp mm)

-- Aiken golden vector cross-checks ----------------------------------------------

goldenVectorTests :: [TestTree]
goldenVectorTests =
  [ testCase "cek-proof-v1.test.ak cross-language commitment vectors match Haskell model and constants" $ do
      assertEqual "emptyEnvironmentRoot" (hex "0b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a7") emptyEnvironmentRoot
      assertEqual "emptyContinuationRoot" (hex "53163c160dcec15695dabe0bccf6afc7f0e12db206392865db2feb0497ac838b") emptyContinuationRoot
      assertEqual "emptyEnv model" emptyEnvironmentRoot emptyEnv
      assertEqual "emptyCont model" emptyContinuationRoot emptyCont
      let term = appTermH h01 h02
          val = lambdaValH h03 emptyEnv
          seqN = seqHash term emptySeq 1
          envN = envNodeH val emptyEnv 1
          contN = applyArgContH h04 envN emptyCont
      assertEqual "application term" (hex "2a37aa5b923cf90c6f3c8849e8fe2b28adcda97ccd736af6bf35b8312035f431") term
      assertEqual "lambda value" (hex "a103975a15b084afa3e69e3f71ff66b57d3ce83f992df1325d0958245d337941") val
      assertEqual "sequence node" (hex "854e2610e77c03a89283632923ddb99af0f276bedae48865036e85c2ed1f23cb") seqN
      assertEqual "environment node" (hex "4c2bb324a912cff2fc99c9056faa7d8bb72ab5dd512362fbd6a7383fe9c71a5c") envN
      assertEqual "apply argument continuation" (hex "7082fd0df1eb9680517dd87620f9fa94e5ea4598a56676e224f20a833bea3513") contN
      assertEqual "machine state mode 0" (hex "8a475241923d49a38fa1d6376dd1c40ebb8d16adc87f51bc4a6dea7d954f88d1") (machineStateH 0 2 term envN contN 0 16000 100)
      assertEqual "apply value continuation" (hex "facc375c9390b9503ccb80c0500bb3b88dc62c5da62c05599e6035938535fe61") (applyValContH h01 h02)
      assertEqual "case select continuation" (hex "e71825335e324be2d099381365d5bc42c769bb334df509e5adae883842b9c1ea") (caseSelectContH h01 h02 3)
      assertEqual "case apply continuation" (hex "12aedf8df3ce9e44db4cc847cd52d0cff0b9b832ff4425954fa7c38c523e9888") (caseApplyContH h01 h02)
      assertEqual "machine state mode 7" (hex "31884c469ef240c7bad0a586ca242f45fa1728d13ab8385a97e5e0a18b806eb6") (machineStateH 7 0 h01 h02 emptyCont 3 4 5)
      assertEqual "machine state mode 8" (hex "9d83a7edc397becce073970978dff4d6bae2c0334f0dc7c3525e35d901f47a13") (machineStateH 8 0 h01 h02 emptyCont 3 4 5)
      assertEqual "unitTypeRoot" (chunkHash (hex "9f03ff")) unitTypeRoot
  ]

-- cek_proof_machine_v1 probes (23 probes) ---------------------------------------

proofProbes :: Ledger -> [TestTree]
proofProbes ledger =
  let goldenTerm = hex "2a37aa5b923cf90c6f3c8849e8fe2b28adcda97ccd736af6bf35b8312035f431"
      goldenVal = hex "a103975a15b084afa3e69e3f71ff66b57d3ce83f992df1325d0958245d337941"
      goldenEnv = hex "4c2bb324a912cff2fc99c9056faa7d8bb72ab5dd512362fbd6a7383fe9c71a5c"
      goldenCont = hex "7082fd0df1eb9680517dd87620f9fa94e5ea4598a56676e224f20a833bea3513"
   in [ probe
          ledger
          "cek_proof_machine_v1.hash_variable_term.mint"
          (plam $ \xs -> pbytes (phashVariableTerm # intAt 0 xs))
          [ c "index 0" [I 0] (Returns (B (varTermH 0)))
          , c "index 1" [I 1] (Returns (B (varTermH 1)))
          , c "index 24 (2-byte uint)" [I 24] (Returns (B (varTermH 24)))
          , c "index uint64Max" [I uint64Max] (Returns (B (varTermH uint64Max)))
          , c "index -1 fails" [I (-1)] Fails
          , c "index 2^64 fails" [I (uint64Max + 1)] Fails
          , c "cost: small index" [I 2] (Returns (B (varTermH 2)))
          , c "cost: uint64Max index" [I uint64Max] (Returns (B (varTermH uint64Max)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_delay_term.mint"
          (plam $ \xs -> pbytes (phashDelayTerm # bsAt 0 xs))
          [ c "32B body" [B h01] (Returns (B (delayTermH h01)))
          , c "31B fails" [B shortHash] Fails
          , c "33B fails" [B longHash] Fails
          , c "cost: delay term" [B h02] (Returns (B (delayTermH h02)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_lambda_term.mint"
          (plam $ \xs -> pbytes (phashLambdaTerm # bsAt 0 xs))
          [ c "32B body" [B h01] (Returns (B (lambdaTermH h01)))
          , c "31B fails" [B shortHash] Fails
          , c "33B fails" [B longHash] Fails
          , c "cost: lambda term" [B h02] (Returns (B (lambdaTermH h02)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_application_term.mint"
          (plam $ \xs -> pbytes (phashApplicationTerm # bsAt 0 xs # bsAt 1 xs))
          [ c "golden vector" [B h01, B h02] (Returns (B goldenTerm))
          , c "31B fn fails" [B shortHash, B h02] Fails
          , c "33B arg fails" [B h01, B longHash] Fails
          , c "cost: application term" [B h01, B h02] (Returns (B goldenTerm))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_constant_term.mint"
          (plam $ \xs -> pbytes (phashConstantTerm # bsAt 0 xs))
          [ c "32B value" [B h01] (Returns (B (constTermH h01)))
          , c "31B fails" [B shortHash] Fails
          , c "cost: constant term" [B h02] (Returns (B (constTermH h02)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_context_constant_term.mint"
          (plam $ \xs -> pbytes (phashContextConstantTerm # bsAt 0 xs))
          [ c "32B value" [B h01] (Returns (B (ctxConstTermH h01)))
          , c "31B fails" [B shortHash] Fails
          , c "cost: context constant term" [B h02] (Returns (B (ctxConstTermH h02)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_force_term.mint"
          (plam $ \xs -> pbytes (phashForceTerm # bsAt 0 xs))
          [ c "32B term" [B h01] (Returns (B (forceTermH h01)))
          , c "31B fails" [B shortHash] Fails
          , c "cost: force term" [B h02] (Returns (B (forceTermH h02)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_error_term.mint"
          (plam $ \_ -> pbytes phashErrorTerm)
          [ c "error term constant" [] (Returns (B errTerm))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_builtin_term.mint"
          (plam $ \xs -> pbytes (phashBuiltinTerm # intAt 0 xs))
          [ c "tag 0" [I 0] (Returns (B (builtinTermH 0)))
          , c "tag 23" [I 23] (Returns (B (builtinTermH 23)))
          , c "tag 24" [I 24] (Returns (B (builtinTermH 24)))
          , c "tag 86" [I 86] (Returns (B (builtinTermH 86)))
          , c "tag 87 (PV11)" [I 87] (Returns (B (builtinTermH 87)))
          , c "tag 100 (max)" [I 100] (Returns (B (builtinTermH 100)))
          , c "tag -1 fails" [I (-1)] Fails
          , c "tag 101 fails" [I 101] Fails
          , c "cost: tag 0" [I 0] (Returns (B (builtinTermH 0)))
          , c "cost: tag 100" [I 100] (Returns (B (builtinTermH 100)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_constr_term.mint"
          (plam $ \xs -> pbytes (phashConstrTerm # intAt 0 xs # intAt 1 xs # bsAt 2 xs))
          [ c "tag 0 empty" [I 0, I 0, B emptySeq] (Returns (B (constrTermH 0 0 emptySeq)))
          , c "max uint64 tag & uint32 count" [I uint64Max, I uint32Max, B h01] (Returns (B (constrTermH uint64Max uint32Max h01)))
          , c "tag -1 fails" [I (-1), I 0, B emptySeq] Fails
          , c "tag 2^64 fails" [I (uint64Max + 1), I 0, B emptySeq] Fails
          , c "count -1 fails" [I 0, I (-1), B emptySeq] Fails
          , c "count 2^32 fails" [I 0, I (uint32Max + 1), B emptySeq] Fails
          , c "31B root fails" [I 0, I 0, B shortHash] Fails
          , c "cost: constr term" [I 3, I 2, B h01] (Returns (B (constrTermH 3 2 h01)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_case_term.mint"
          (plam $ \xs -> pbytes (phashCaseTerm # bsAt 0 xs # intAt 1 xs # bsAt 2 xs))
          [ c "0 branches" [B h01, I 0, B emptySeq] (Returns (B (caseTermH h01 0 emptySeq)))
          , c "max uint32 branches" [B h01, I uint32Max, B h02] (Returns (B (caseTermH h01 uint32Max h02)))
          , c "31B scrutinee fails" [B shortHash, I 0, B emptySeq] Fails
          , c "count -1 fails" [B h01, I (-1), B emptySeq] Fails
          , c "count 2^32 fails" [B h01, I (uint32Max + 1), B emptySeq] Fails
          , c "31B branches root fails" [B h01, I 0, B shortHash] Fails
          , c "cost: case term" [B h01, I 4, B h02] (Returns (B (caseTermH h01 4 h02)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_sequence_node.mint"
          (plam $ \xs -> pbytes (phashSequenceNode # bsAt 0 xs # bsAt 1 xs # intAt 2 xs))
          [ c "golden vector" [B goldenTerm, B emptySeq, I 1] (Returns (B (hex "854e2610e77c03a89283632923ddb99af0f276bedae48865036e85c2ed1f23cb")))
          , c "max uint32 length" [B h01, B h02, I uint32Max] (Returns (B (seqHash h01 h02 uint32Max)))
          , c "length 0 fails" [B h01, B emptySeq, I 0] Fails
          , c "length -1 fails" [B h01, B emptySeq, I (-1)] Fails
          , c "length 2^32 fails" [B h01, B h02, I (uint32Max + 1)] Fails
          , c "31B head fails" [B shortHash, B emptySeq, I 1] Fails
          , c "31B tail fails" [B h01, B shortHash, I 1] Fails
          , c "cost: sequence node" [B goldenTerm, B emptySeq, I 1] (Returns (B (hex "854e2610e77c03a89283632923ddb99af0f276bedae48865036e85c2ed1f23cb")))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_environment_node.mint"
          (plam $ \xs -> pbytes (phashEnvironmentNode # bsAt 0 xs # bsAt 1 xs # intAt 2 xs))
          [ c "golden vector" [B goldenVal, B emptyEnv, I 1] (Returns (B goldenEnv))
          , c "max uint32 length" [B h01, B h02, I uint32Max] (Returns (B (envNodeH h01 h02 uint32Max)))
          , c "length 0 fails" [B h01, B emptyEnv, I 0] Fails
          , c "length -1 fails" [B h01, B emptyEnv, I (-1)] Fails
          , c "length 2^32 fails" [B h01, B h02, I (uint32Max + 1)] Fails
          , c "31B value fails" [B shortHash, B emptyEnv, I 1] Fails
          , c "31B tail fails" [B h01, B shortHash, I 1] Fails
          , c "cost: environment node" [B goldenVal, B emptyEnv, I 1] (Returns (B goldenEnv))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_force_continuation.mint"
          (plam $ \xs -> pbytes (phashForceContinuation # bsAt 0 xs))
          [ c "empty tail" [B emptyCont] (Returns (B (forceContH emptyCont)))
          , c "31B tail fails" [B shortHash] Fails
          , c "cost: force continuation" [B emptyCont] (Returns (B (forceContH emptyCont)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_apply_argument_continuation.mint"
          (plam $ \xs -> pbytes (phashApplyArgumentContinuation # bsAt 0 xs # bsAt 1 xs # bsAt 2 xs))
          [ c "golden vector" [B h04, B goldenEnv, B emptyCont] (Returns (B goldenCont))
          , c "31B arg fails" [B shortHash, B goldenEnv, B emptyCont] Fails
          , c "31B env fails" [B h04, B shortHash, B emptyCont] Fails
          , c "31B tail fails" [B h04, B goldenEnv, B shortHash] Fails
          , c "cost: apply argument continuation" [B h04, B goldenEnv, B emptyCont] (Returns (B goldenCont))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_apply_function_continuation.mint"
          (plam $ \xs -> pbytes (phashApplyFunctionContinuation # bsAt 0 xs # bsAt 1 xs))
          [ c "valid hashes" [B h01, B emptyCont] (Returns (B (applyFnContH h01 emptyCont)))
          , c "31B fn fails" [B shortHash, B emptyCont] Fails
          , c "31B tail fails" [B h01, B shortHash] Fails
          , c "cost: apply function continuation" [B h01, B emptyCont] (Returns (B (applyFnContH h01 emptyCont)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_constr_continuation.mint"
          (plam $ \xs -> pbytes (phashConstrContinuation # intAt 0 xs # intAt 1 xs # bsAt 2 xs # intAt 3 xs # bsAt 4 xs # bsAt 5 xs # bsAt 6 xs))
          [ c "zeros" [I 0, I 0, B emptySeq, I 0, B emptySeq, B emptyEnv, B emptyCont] (Returns (B (constrContH 0 0 emptySeq 0 emptySeq emptyEnv emptyCont)))
          , c "max uint64/uint32" [I uint64Max, I uint32Max, B h01, I uint32Max, B h02, B h03, B h04] (Returns (B (constrContH uint64Max uint32Max h01 uint32Max h02 h03 h04)))
          , c "tag -1 fails" [I (-1), I 0, B emptySeq, I 0, B emptySeq, B emptyEnv, B emptyCont] Fails
          , c "tag 2^64 fails" [I (uint64Max + 1), I 0, B emptySeq, I 0, B emptySeq, B emptyEnv, B emptyCont] Fails
          , c "rem count -1 fails" [I 0, I (-1), B emptySeq, I 0, B emptySeq, B emptyEnv, B emptyCont] Fails
          , c "rem count 2^32 fails" [I 0, I (uint32Max + 1), B emptySeq, I 0, B emptySeq, B emptyEnv, B emptyCont] Fails
          , c "val count 2^32 fails" [I 0, I 0, B emptySeq, I (uint32Max + 1), B emptySeq, B emptyEnv, B emptyCont] Fails
          , c "31B rem root fails" [I 0, I 0, B shortHash, I 0, B emptySeq, B emptyEnv, B emptyCont] Fails
          , c "31B val root fails" [I 0, I 0, B emptySeq, I 0, B shortHash, B emptyEnv, B emptyCont] Fails
          , c "31B env fails" [I 0, I 0, B emptySeq, I 0, B emptySeq, B shortHash, B emptyCont] Fails
          , c "31B tail fails" [I 0, I 0, B emptySeq, I 0, B emptySeq, B emptyEnv, B shortHash] Fails
          , c "cost: constr continuation" [I 2, I 1, B h01, I 3, B h02, B emptyEnv, B emptyCont] (Returns (B (constrContH 2 1 h01 3 h02 emptyEnv emptyCont)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_case_continuation.mint"
          (plam $ \xs -> pbytes (phashCaseContinuation # intAt 0 xs # bsAt 1 xs # bsAt 2 xs # bsAt 3 xs))
          [ c "0 branches" [I 0, B emptySeq, B emptyEnv, B emptyCont] (Returns (B (caseContH 0 emptySeq emptyEnv emptyCont)))
          , c "max uint32 branches" [I uint32Max, B h01, B h02, B h03] (Returns (B (caseContH uint32Max h01 h02 h03)))
          , c "count -1 fails" [I (-1), B emptySeq, B emptyEnv, B emptyCont] Fails
          , c "count 2^32 fails" [I (uint32Max + 1), B emptySeq, B emptyEnv, B emptyCont] Fails
          , c "31B branches fails" [I 0, B shortHash, B emptyEnv, B emptyCont] Fails
          , c "31B env fails" [I 0, B emptySeq, B shortHash, B emptyCont] Fails
          , c "31B tail fails" [I 0, B emptySeq, B emptyEnv, B shortHash] Fails
          , c "cost: case continuation" [I 3, B h01, B emptyEnv, B emptyCont] (Returns (B (caseContH 3 h01 emptyEnv emptyCont)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_apply_value_continuation.mint"
          (plam $ \xs -> pbytes (phashApplyValueContinuation # bsAt 0 xs # bsAt 1 xs))
          [ c "golden vector" [B h01, B h02] (Returns (B (hex "facc375c9390b9503ccb80c0500bb3b88dc62c5da62c05599e6035938535fe61")))
          , c "31B val fails" [B shortHash, B h02] Fails
          , c "31B tail fails" [B h01, B shortHash] Fails
          , c "cost: apply value continuation" [B h01, B h02] (Returns (B (hex "facc375c9390b9503ccb80c0500bb3b88dc62c5da62c05599e6035938535fe61")))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_case_select_continuation.mint"
          (plam $ \xs -> pbytes (phashCaseSelectContinuation # bsAt 0 xs # bsAt 1 xs # intAt 2 xs))
          [ c "golden vector" [B h01, B h02, I 3] (Returns (B (hex "e71825335e324be2d099381365d5bc42c769bb334df509e5adae883842b9c1ea")))
          , c "max uint32 values" [B h01, B h02, I uint32Max] (Returns (B (caseSelectContH h01 h02 uint32Max)))
          , c "count -1 fails" [B h01, B h02, I (-1)] Fails
          , c "count 2^32 fails" [B h01, B h02, I (uint32Max + 1)] Fails
          , c "31B env fails" [B shortHash, B h02, I 3] Fails
          , c "31B tail fails" [B h01, B shortHash, I 3] Fails
          , c "cost: case select continuation" [B h01, B h02, I 3] (Returns (B (hex "e71825335e324be2d099381365d5bc42c769bb334df509e5adae883842b9c1ea")))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_case_apply_continuation.mint"
          (plam $ \xs -> pbytes (phashCaseApplyContinuation # bsAt 0 xs # bsAt 1 xs))
          [ c "golden vector" [B h01, B h02] (Returns (B (hex "12aedf8df3ce9e44db4cc847cd52d0cff0b9b832ff4425954fa7c38c523e9888")))
          , c "31B env fails" [B shortHash, B h02] Fails
          , c "31B built fails" [B h01, B shortHash] Fails
          , c "cost: case apply continuation" [B h01, B h02] (Returns (B (hex "12aedf8df3ce9e44db4cc847cd52d0cff0b9b832ff4425954fa7c38c523e9888")))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_blob_branch.mint"
          (plam $ \xs -> pbytes (phashBlobBranchChecked # bsAt 0 xs # bsAt 1 xs # intAt 2 xs))
          [ c "4096B branch" [B h01, B h02, I 4096] (Returns (B (blobBranchH h01 h02 4096)))
          , c "uint64Max branch" [B h01, B h02, I uint64Max] (Returns (B (blobBranchH h01 h02 uint64Max)))
          , c "31B left fails" [B shortHash, B h02, I 4096] Fails
          , c "31B right fails" [B h01, B shortHash, I 4096] Fails
          , c "length -1 fails" [B h01, B h02, I (-1)] Fails
          , c "length 2^64 fails" [B h01, B h02, I (uint64Max + 1)] Fails
          , c "cost: blob branch" [B h01, B h02, I 8190] (Returns (B (blobBranchH h01 h02 8190)))
          ]
      , probe
          ledger
          "cek_proof_machine_v1.hash_machine_state.mint"
          (plam $ \xs -> pbytes (phashMachineState # intAt 0 xs # intAt 1 xs # bsAt 2 xs # bsAt 3 xs # bsAt 4 xs # intAt 5 xs # intAt 6 xs # intAt 7 xs))
          [ c "golden mode 0" [I 0, I 2, B goldenTerm, B goldenEnv, B goldenCont, I 0, I 16000, I 100] (Returns (B (hex "8a475241923d49a38fa1d6376dd1c40ebb8d16adc87f51bc4a6dea7d954f88d1")))
          , c "golden mode 7" [I 7, I 0, B h01, B h02, B emptyCont, I 3, I 4, I 5] (Returns (B (hex "31884c469ef240c7bad0a586ca242f45fa1728d13ab8385a97e5e0a18b806eb6")))
          , c "golden mode 8" [I 8, I 0, B h01, B h02, B emptyCont, I 3, I 4, I 5] (Returns (B (hex "9d83a7edc397becce073970978dff4d6bae2c0334f0dc7c3525e35d901f47a13")))
          , c "max uint32/uint64" [I 8, I uint32Max, B h01, B h02, B h03, I uint64Max, I uint64Max, I uint64Max] (Returns (B (machineStateH 8 uint32Max h01 h02 h03 uint64Max uint64Max uint64Max)))
          , c "mode -1 fails" [I (-1), I 0, B h01, B h02, B emptyCont, I 0, I 0, I 0] Fails
          , c "mode 9 fails" [I 9, I 0, B h01, B h02, B emptyCont, I 0, I 0, I 0] Fails
          , c "exec -1 fails" [I 0, I (-1), B h01, B h02, B emptyCont, I 0, I 0, I 0] Fails
          , c "exec 2^32 fails" [I 0, I (uint32Max + 1), B h01, B h02, B emptyCont, I 0, I 0, I 0] Fails
          , c "31B focus fails" [I 0, I 0, B shortHash, B h02, B emptyCont, I 0, I 0, I 0] Fails
          , c "31B env fails" [I 0, I 0, B h01, B shortHash, B emptyCont, I 0, I 0, I 0] Fails
          , c "31B cont fails" [I 0, I 0, B h01, B h02, B shortHash, I 0, I 0, I 0] Fails
          , c "aux -1 fails" [I 0, I 0, B h01, B h02, B emptyCont, I (-1), I 0, I 0] Fails
          , c "cpu 2^64 fails" [I 0, I 0, B h01, B h02, B emptyCont, I 0, I (uint64Max + 1), I 0] Fails
          , c "mem 2^64 fails" [I 0, I 0, B h01, B h02, B emptyCont, I 0, I 0, I (uint64Max + 1)] Fails
          , c "cost: machine state" [I 0, I 2, B goldenTerm, B goldenEnv, B goldenCont, I 0, I 16000, I 100] (Returns (B (hex "8a475241923d49a38fa1d6376dd1c40ebb8d16adc87f51bc4a6dea7d954f88d1")))
          ]
      ]

-- cek_machine_core_v1 probes (10 probes) ----------------------------------------

machineCoreProbes :: Ledger -> [TestTree]
machineCoreProbes ledger =
  let validSt = stateD 0 2 h01 emptyEnv emptyCont 0 100 100
      goldenTerm = hex "2a37aa5b923cf90c6f3c8849e8fe2b28adcda97ccd736af6bf35b8312035f431"
      goldenEnv = hex "4c2bb324a912cff2fc99c9056faa7d8bb72ab5dd512362fbd6a7383fe9c71a5c"
      goldenCont = hex "7082fd0df1eb9680517dd87620f9fa94e5ea4598a56676e224f20a833bea3513"
      goldenSt = stateD 0 2 goldenTerm goldenEnv goldenCont 0 16000 100
      goldenStHash = hex "8a475241923d49a38fa1d6376dd1c40ebb8d16adc87f51bc4a6dea7d954f88d1"

      -- MapConversionControl fixtures
      ctrl38NonEmpty = controlD 38 h03 h01 1 12 20 h02 1 10 18 111 222
      ctrl38Empty = controlD 38 h03 emptyDataListHash 0 0 0 emptyDataPairHash 0 0 0 111 222
      ctrl43NonEmpty = controlD 43 h03 h01 2 24 40 h02 2 20 36 333 444
      ctrl43Empty = controlD 43 h03 emptyDataPairHash 0 0 0 emptyDataListHash 0 0 0 333 444
      bigInt = uint64Max + 1
      longBytes = BS.replicate 70 0x55
      ctrlNegativeAndLong = controlD (-5) longBytes h01 (-1) 0 0 h02 bigInt 0 0 (-7) bigInt
      ctrlHugeBudget = controlD 38 h03 h01 1 12 20 h02 1 10 18 bigInt bigInt

      -- Compute step fixtures
      envTail1 = envNodeH h01 emptyEnv 1
      env2 = envNodeH h02 envTail1 2
      computePre focus env cont = stateD 0 0 focus env cont 0 100 100
      computePost mode focus env cont aux = stateD mode 0 focus env cont aux 16100 200
      errPost reason = stateD 5 0 errTerm emptyEnv emptyCont reason 100 100

      appFn = lambdaTermH h01
      appArg = constTermH h02
      appCont = applyArgContH appArg emptyEnv emptyCont

      constrTerms1 = seqHash h01 emptySeq 1
      constrTerms2 = seqHash h01 h02 2
      constrCont1 = constrContH 7 0 emptySeq 0 emptySeq emptyEnv emptyCont
      constrCont2 = constrContH 7 1 h02 0 emptySeq emptyEnv emptyCont

      caseCont0 = caseContH 0 emptySeq emptyEnv emptyCont
      caseCont2 = caseContH 2 h02 emptyEnv emptyCont

      -- Lookup step fixtures
      lookupPre2 aux = stateD 2 0 env2 env2 emptyCont aux 16100 200
      lookupPre1 aux = stateD 2 0 envTail1 envTail1 emptyCont aux 16100 200
      lookupPreEmpty = stateD 2 0 emptyEnv emptyEnv emptyCont 0 16100 200
   in [ probe
          ledger
          "cek_machine_core_v1.initial_state.mint"
          (plam $ \xs -> pinitialState # intAt 0 xs # bsAt 1 xs)
          [ c "index 0" [I 0, B h01] (Returns (stateD 0 0 h01 emptyEnv emptyCont 0 100 100))
          , c "index 42" [I 42, B h02] (Returns (stateD 0 42 h02 emptyEnv emptyCont 0 100 100))
          , c "unchecked negative index & empty root" [I (-1), B BS.empty] (Returns (stateD 0 (-1) BS.empty emptyEnv emptyCont 0 100 100))
          , c "cost: initial state" [I 1, B h01] (Returns (stateD 0 1 h01 emptyEnv emptyCont 0 100 100))
          ]
      , probe
          ledger
          "cek_machine_core_v1.state_is_well_formed.mint"
          (plam $ \xs -> pbool (pstateIsWellFormed # pat 0 xs))
          [ c "valid mode 0" [validSt] (Returns (boolD True))
          , c "valid mode 8 & max bounds" [stateD 8 uint32Max h01 h02 h03 uint64Max uint64Max uint64Max] (Returns (boolD True))
          , c "mode -1 false" [stateD (-1) 0 h01 h02 h03 0 0 0] (Returns (boolD False))
          , c "mode 9 false" [stateD 9 0 h01 h02 h03 0 0 0] (Returns (boolD False))
          , c "exec -1 false" [stateD 0 (-1) h01 h02 h03 0 0 0] (Returns (boolD False))
          , c "exec 2^32 false" [stateD 0 (uint32Max + 1) h01 h02 h03 0 0 0] (Returns (boolD False))
          , c "31B focus false" [stateD 0 0 shortHash h02 h03 0 0 0] (Returns (boolD False))
          , c "31B env false" [stateD 0 0 h01 shortHash h03 0 0 0] (Returns (boolD False))
          , c "31B cont false" [stateD 0 0 h01 h02 shortHash 0 0 0] (Returns (boolD False))
          , c "aux -1 false" [stateD 0 0 h01 h02 h03 (-1) 0 0] (Returns (boolD False))
          , c "aux 2^64 false" [stateD 0 0 h01 h02 h03 (uint64Max + 1) 0 0] (Returns (boolD False))
          , c "cpu -1 false" [stateD 0 0 h01 h02 h03 0 (-1) 0] (Returns (boolD False))
          , c "cpu 2^64 false" [stateD 0 0 h01 h02 h03 0 (uint64Max + 1) 0] (Returns (boolD False))
          , c "mem -1 false" [stateD 0 0 h01 h02 h03 0 0 (-1)] (Returns (boolD False))
          , c "mem 2^64 false" [stateD 0 0 h01 h02 h03 0 0 (uint64Max + 1)] (Returns (boolD False))
          , c "cost: well-formed state" [validSt] (Returns (boolD True))
          ]
      , probe
          ledger
          "cek_machine_core_v1.hash_state.mint"
          (plam $ \xs -> pbytes (phashState # pat 0 xs))
          [ c "golden state" [goldenSt] (Returns (B goldenStHash))
          , c "mode 8 max bounds" [stateD 8 uint32Max h01 h02 h03 uint64Max uint64Max uint64Max] (Returns (B (machineStateH 8 uint32Max h01 h02 h03 uint64Max uint64Max uint64Max)))
          , c "mode -1 fails" [stateD (-1) 0 h01 h02 h03 0 0 0] Fails
          , c "mode 9 fails" [stateD 9 0 h01 h02 h03 0 0 0] Fails
          , c "exec 2^32 fails" [stateD 0 (uint32Max + 1) h01 h02 h03 0 0 0] Fails
          , c "31B focus fails" [stateD 0 0 shortHash h02 h03 0 0 0] Fails
          , c "cpu -1 fails" [stateD 0 0 h01 h02 h03 0 (-1) 0] Fails
          , c "mem 2^64 fails" [stateD 0 0 h01 h02 h03 0 0 (uint64Max + 1)] Fails
          , c "cost: hash state" [goldenSt] (Returns (B goldenStHash))
          ]
      , probe
          ledger
          "cek_machine_core_v1.builtin_force_count.mint"
          (plam $ \xs -> pint (pbuiltinForceCount # intAt 0 xs))
          [ c "tag 0 -> 0" [I 0] (Returns (I 0))
          , c "tag 25 -> 0" [I 25] (Returns (I 0))
          , c "tag 26 (ifThenElse) -> 1" [I 26] (Returns (I 1))
          , c "tag 28 (trace) -> 1" [I 28] (Returns (I 1))
          , c "tag 29 (fstPair) -> 2" [I 29] (Returns (I 2))
          , c "tag 30 (sndPair) -> 2" [I 30] (Returns (I 2))
          , c "tag 31 (chooseList) -> 2" [I 31] (Returns (I 2))
          , c "tag 32 (mkCons) -> 1" [I 32] (Returns (I 1))
          , c "tag 36 (chooseData) -> 1" [I 36] (Returns (I 1))
          , c "tag 37 (constrData) -> 0" [I 37] (Returns (I 0))
          , c "tag 86 (ripemd_160) -> 0" [I 86] (Returns (I 0))
          , c "tag 87 (expModInteger) -> 0" [I 87] (Returns (I 0))
          , c "tag 88 (dropList) -> 1" [I 88] (Returns (I 1))
          , c "tag 91 (indexArray) -> 1" [I 91] (Returns (I 1))
          , c "tag 92 (G1_multiScalarMul) -> 0" [I 92] (Returns (I 0))
          , c "tag 100 (scaleValue) -> 0" [I 100] (Returns (I 0))
          , c "tag -1 fails" [I (-1)] Fails
          , c "tag 101 fails" [I 101] Fails
          , c "cost: tag 36" [I 36] (Returns (I 1))
          , c "cost: tag 91" [I 91] (Returns (I 1))
          ]
      , probe
          ledger
          "cek_machine_core_v1.builtin_argument_count.mint"
          (plam $ \xs -> pint (pbuiltinArgumentCount # intAt 0 xs))
          [ c "tag 0 -> 2" [I 0] (Returns (I 2))
          , c "tag 12 -> 3" [I 12] (Returns (I 3))
          , c "tag 13 -> 1" [I 13] (Returns (I 1))
          , c "tag 36 (chooseData) -> 6" [I 36] (Returns (I 6))
          , c "tag 86 -> 1" [I 86] (Returns (I 1))
          , c "tag 87 (expModInteger) -> 3" [I 87] (Returns (I 3))
          , c "tag 94 (insertCoin) -> 4" [I 94] (Returns (I 4))
          , c "tag 100 (scaleValue) -> 2" [I 100] (Returns (I 2))
          , c "tag -1 fails" [I (-1)] Fails
          , c "tag 101 fails" [I 101] Fails
          , c "cost: tag 36" [I 36] (Returns (I 6))
          , c "cost: tag 94" [I 94] (Returns (I 4))
          ]
      , probe
          ledger
          "cek_machine_core_v1.exact_state.mint"
          (plam $ \xs -> pexactState # pat 0 xs # intAt 1 xs # bsAt 2 xs # bsAt 3 xs # bsAt 4 xs # intAt 5 xs # intAt 6 xs # intAt 7 xs)
          [ c "compute step delta" [validSt, I 1, B h02, B emptyEnv, B h03, I 7, I 16000, I 100] (Returns (stateD 1 2 h02 emptyEnv h03 7 16100 200))
          , c "zero delta" [validSt, I 5, B errTerm, B emptyEnv, B emptyCont, I 1, I 0, I 0] (Returns (stateD 5 2 errTerm emptyEnv emptyCont 1 100 100))
          , c "cost: exact state" [validSt, I 1, B h02, B emptyEnv, B h03, I 7, I 16000, I 100] (Returns (stateD 1 2 h02 emptyEnv h03 7 16100 200))
          ]
      , probe
          ledger
          "cek_machine_core_v1.encode_map_conversion_control.mint"
          (plam $ \xs -> pbytes (pencodeMapConversionControl # pat 0 xs))
          [ c "tag 38 non-empty" [ctrl38NonEmpty] (Returns (B (encodeControlModel 38 h03 h01 1 12 20 h02 1 10 18 111 222)))
          , c "tag 43 empty" [ctrl43Empty] (Returns (B (encodeControlModel 43 h03 emptyDataPairHash 0 0 0 emptyDataListHash 0 0 0 333 444)))
          , c "negative ints, bignum > uint64 & 70B definite bytes" [ctrlNegativeAndLong] (Returns (B (encodeControlModel (-5) longBytes h01 (-1) 0 0 h02 bigInt 0 0 (-7) bigInt)))
          , c "cost: encode control" [ctrl38NonEmpty] (Returns (B (encodeControlModel 38 h03 h01 1 12 20 h02 1 10 18 111 222)))
          ]
      , probe
          ledger
          "cek_machine_core_v1.hash_map_conversion_control.mint"
          (plam $ \xs -> pbytes (phashMapConversionControl # pat 0 xs))
          [ c "tag 38 non-empty" [ctrl38NonEmpty] (Returns (B (hashControlModel 38 h03 h01 1 12 20 h02 1 10 18 111 222)))
          , c "tag 38 empty" [ctrl38Empty] (Returns (B (hashControlModel 38 h03 emptyDataListHash 0 0 0 emptyDataPairHash 0 0 0 111 222)))
          , c "tag 43 non-empty" [ctrl43NonEmpty] (Returns (B (hashControlModel 43 h03 h01 2 24 40 h02 2 20 36 333 444)))
          , c "tag 43 empty" [ctrl43Empty] (Returns (B (hashControlModel 43 h03 emptyDataPairHash 0 0 0 emptyDataListHash 0 0 0 333 444)))
          , c "bignum budget (> uint64)" [ctrlHugeBudget] (Returns (B (hashControlModel 38 h03 h01 1 12 20 h02 1 10 18 bigInt bigInt)))
          , c "invalid tag 39 fails" [controlD 39 h03 h01 1 12 20 h02 1 10 18 111 222] Fails
          , c "31B result_root fails" [controlD 38 shortHash h01 1 12 20 h02 1 10 18 111 222] Fails
          , c "31B source_root fails" [controlD 38 h03 shortHash 1 12 20 h02 1 10 18 111 222] Fails
          , c "31B dest_root fails" [controlD 38 h03 h01 1 12 20 shortHash 1 10 18 111 222] Fails
          , c "srcRem -1 fails" [controlD 38 h03 h01 (-1) 0 0 h02 (-1) 0 0 111 222] Fails
          , c "srcRem /= dstRem fails" [controlD 38 h03 h01 1 12 20 h02 2 10 18 111 222] Fails
          , c "negative srcLen fails" [controlD 38 h03 h01 1 (-1) 20 h02 1 10 18 111 222] Fails
          , c "negative srcMem fails" [controlD 38 h03 h01 1 12 (-1) h02 1 10 18 111 222] Fails
          , c "negative dstLen fails" [controlD 38 h03 h01 1 12 20 h02 1 (-1) 18 111 222] Fails
          , c "negative dstMem fails" [controlD 38 h03 h01 1 12 20 h02 1 10 (-1) 111 222] Fails
          , c "negative budget_cpu fails" [controlD 38 h03 h01 1 12 20 h02 1 10 18 (-1) 222] Fails
          , c "negative budget_mem fails" [controlD 38 h03 h01 1 12 20 h02 1 10 18 111 (-1)] Fails
          , c "empty rem with nonzero srcLen fails" [controlD 38 h03 emptyDataListHash 0 1 0 emptyDataPairHash 0 0 0 111 222] Fails
          , c "empty rem with nonzero dstMem fails" [controlD 38 h03 emptyDataListHash 0 0 0 emptyDataPairHash 0 0 1 111 222] Fails
          , c "empty tag 38 swapped roots fails" [controlD 38 h03 emptyDataPairHash 0 0 0 emptyDataListHash 0 0 0 111 222] Fails
          , c "empty tag 43 swapped roots fails" [controlD 43 h03 emptyDataListHash 0 0 0 emptyDataPairHash 0 0 0 111 222] Fails
          , c "cost: hash control non-empty" [ctrl38NonEmpty] (Returns (B (hashControlModel 38 h03 h01 1 12 20 h02 1 10 18 111 222)))
          , c "cost: hash control empty" [ctrl38Empty] (Returns (B (hashControlModel 38 h03 emptyDataListHash 0 0 0 emptyDataPairHash 0 0 0 111 222)))
          ]
      , probe
          ledger
          "cek_machine_core_v1.verify_compute_step.mint"
          (plam $ \xs -> pbool (pverifyComputeStep # pat 0 xs # pat 1 xs # pat 2 xs))
          [ -- 0: ComputeVariable
            c "ComputeVariable index 0 -> unbound error"
              [computePre (varTermH 0) env2 emptyCont, errPost 1, Constr 0 [I 0]]
              (Returns (boolD True))
          , c "ComputeVariable index 0 rejects lookup post"
              [computePre (varTermH 0) env2 emptyCont, computePost 2 env2 env2 emptyCont 0, Constr 0 [I 0]]
              (Returns (boolD False))
          , c "ComputeVariable index 1 -> lookup aux 0"
              [computePre (varTermH 1) env2 emptyCont, computePost 2 env2 env2 emptyCont 0, Constr 0 [I 1]]
              (Returns (boolD True))
          , c "ComputeVariable uint64Max -> lookup aux uint64Max-1"
              [computePre (varTermH uint64Max) env2 emptyCont, computePost 2 env2 env2 emptyCont (uint64Max - 1), Constr 0 [I uint64Max]]
              (Returns (boolD True))
          , c "ComputeVariable focus mismatch false"
              [computePre (varTermH 2) env2 emptyCont, computePost 2 env2 env2 emptyCont 0, Constr 0 [I 1]]
              (Returns (boolD False))
          , c "ComputeVariable negative index fails"
              [computePre h01 env2 emptyCont, errPost 1, Constr 0 [I (-1)]]
              Fails
          , -- 1: ComputeConstant
            c "ComputeConstant valid"
              [computePre (constTermH h02) env2 emptyCont, computePost 1 h02 emptyEnv emptyCont 0, Constr 1 [B h02]]
              (Returns (boolD True))
          , c "ComputeConstant wrong post env false"
              [computePre (constTermH h02) env2 emptyCont, computePost 1 h02 env2 emptyCont 0, Constr 1 [B h02]]
              (Returns (boolD False))
          , c "ComputeConstant 31B root fails"
              [computePre h01 env2 emptyCont, computePost 1 h02 emptyEnv emptyCont 0, Constr 1 [B shortHash]]
              Fails
          , -- 40: ComputeContextConstant
            c "ComputeContextConstant (tag 40) valid"
              [computePre (ctxConstTermH h02) env2 emptyCont, computePost 1 h02 emptyEnv emptyCont 0, Constr 40 [B h02]]
              (Returns (boolD True))
          , c "ComputeContextConstant rejects regular constant focus"
              [computePre (constTermH h02) env2 emptyCont, computePost 1 h02 emptyEnv emptyCont 0, Constr 40 [B h02]]
              (Returns (boolD False))
          , c "ComputeContextConstant 31B root fails"
              [computePre h01 env2 emptyCont, computePost 1 h02 emptyEnv emptyCont 0, Constr 40 [B shortHash]]
              Fails
          , -- 2: ComputeLambda
            c "ComputeLambda valid"
              [computePre (lambdaTermH h01) env2 emptyCont, computePost 1 (lambdaValH h01 env2) emptyEnv emptyCont 0, Constr 2 [B h01]]
              (Returns (boolD True))
          , c "ComputeLambda 31B body fails"
              [computePre h01 env2 emptyCont, computePost 1 h02 emptyEnv emptyCont 0, Constr 2 [B shortHash]]
              Fails
          , -- 3: ComputeDelay
            c "ComputeDelay valid"
              [computePre (delayTermH h01) env2 emptyCont, computePost 1 (delayValH h01 env2) emptyEnv emptyCont 0, Constr 3 [B h01]]
              (Returns (boolD True))
          , -- 4: ComputeApplication
            c "ComputeApplication valid"
              [computePre (appTermH appFn appArg) emptyEnv emptyCont, computePost 0 appFn emptyEnv appCont 0, Constr 4 [B appFn, B appArg]]
              (Returns (boolD True))
          , c "ComputeApplication wrong cpu delta false"
              [computePre (appTermH appFn appArg) emptyEnv emptyCont, stateD 0 0 appFn emptyEnv appCont 0 16099 200, Constr 4 [B appFn, B appArg]]
              (Returns (boolD False))
          , -- 5: ComputeForce
            c "ComputeForce valid"
              [computePre (forceTermH h01) emptyEnv emptyCont, computePost 0 h01 emptyEnv (forceContH emptyCont) 0, Constr 5 [B h01]]
              (Returns (boolD True))
          , -- 6: ComputeError
            c "ComputeError valid"
              [computePre errTerm env2 emptyCont, errPost 0, Constr 6 []]
              (Returns (boolD True))
          , c "ComputeError charges 0 (rejects compute delta)"
              [computePre errTerm env2 emptyCont, computePost 5 errTerm emptyEnv emptyCont 0, Constr 6 []]
              (Returns (boolD False))
          , -- 7: ComputeBuiltin
            c "ComputeBuiltin tag 0 (0 forces)"
              [computePre (builtinTermH 0) env2 emptyCont, computePost 1 (builtinValH 0 0 0 emptySeq) emptyEnv emptyCont 0, Constr 7 [I 0]]
              (Returns (boolD True))
          , c "ComputeBuiltin tag 29 (2 forces)"
              [computePre (builtinTermH 29) env2 emptyCont, computePost 1 (builtinValH 29 2 0 emptySeq) emptyEnv emptyCont 0, Constr 7 [I 29]]
              (Returns (boolD True))
          , c "ComputeBuiltin tag 88 (PV11 1 force)"
              [computePre (builtinTermH 88) env2 emptyCont, computePost 1 (builtinValH 88 1 0 emptySeq) emptyEnv emptyCont 0, Constr 7 [I 88]]
              (Returns (boolD True))
          , c "ComputeBuiltin tag 101 fails"
              [computePre h01 env2 emptyCont, errPost 0, Constr 7 [I 101]]
              Fails
          , -- 8: ComputeConstrEmpty
            c "ComputeConstrEmpty tag 7"
              [computePre (constrTermH 7 0 emptySeq) env2 emptyCont, computePost 1 (constrValH 7 0 emptySeq) emptyEnv emptyCont 0, Constr 8 [I 7]]
              (Returns (boolD True))
          , c "ComputeConstrEmpty tag -1 fails"
              [computePre h01 env2 emptyCont, errPost 0, Constr 8 [I (-1)]]
              Fails
          , -- 9: ComputeConstrNonEmpty
            c "ComputeConstrNonEmpty count 1 empty tail"
              [computePre (constrTermH 7 1 constrTerms1) emptyEnv emptyCont, computePost 0 h01 emptyEnv constrCont1 0, Constr 9 [I 7, I 1, B h01, B emptySeq]]
              (Returns (boolD True))
          , c "ComputeConstrNonEmpty count 2 non-empty tail"
              [computePre (constrTermH 7 2 constrTerms2) emptyEnv emptyCont, computePost 0 h01 emptyEnv constrCont2 0, Constr 9 [I 7, I 2, B h01, B h02]]
              (Returns (boolD True))
          , c "ComputeConstrNonEmpty count 1 non-empty tail false"
              [computePre (constrTermH 7 1 (seqHash h01 h02 1)) emptyEnv emptyCont, computePost 0 h01 emptyEnv (constrContH 7 0 h02 0 emptySeq emptyEnv emptyCont) 0, Constr 9 [I 7, I 1, B h01, B h02]]
              (Returns (boolD False))
          , c "ComputeConstrNonEmpty count 2 empty tail false"
              [computePre (constrTermH 7 2 (seqHash h01 emptySeq 2)) emptyEnv emptyCont, computePost 0 h01 emptyEnv (constrContH 7 1 emptySeq 0 emptySeq emptyEnv emptyCont) 0, Constr 9 [I 7, I 2, B h01, B emptySeq]]
              (Returns (boolD False))
          , c "ComputeConstrNonEmpty count 0 returns false"
              [computePre h01 emptyEnv emptyCont, errPost 0, Constr 9 [I 7, I 0, B h01, B emptySeq]]
              (Returns (boolD False))
          , c "ComputeConstrNonEmpty 31B first_term fails"
              [computePre h01 emptyEnv emptyCont, errPost 0, Constr 9 [I 7, I 1, B shortHash, B emptySeq]]
              Fails
          , -- 10: ComputeCase
            c "ComputeCase 0 branches empty root"
              [computePre (caseTermH h01 0 emptySeq) emptyEnv emptyCont, computePost 0 h01 emptyEnv caseCont0 0, Constr 10 [B h01, I 0, B emptySeq]]
              (Returns (boolD True))
          , c "ComputeCase 2 branches non-empty root"
              [computePre (caseTermH h01 2 h02) emptyEnv emptyCont, computePost 0 h01 emptyEnv caseCont2 0, Constr 10 [B h01, I 2, B h02]]
              (Returns (boolD True))
          , c "ComputeCase 0 branches non-empty root false"
              [computePre (caseTermH h01 0 h02) emptyEnv emptyCont, computePost 0 h01 emptyEnv (caseContH 0 h02 emptyEnv emptyCont) 0, Constr 10 [B h01, I 0, B h02]]
              (Returns (boolD False))
          , c "ComputeCase 1 branch empty root false"
              [computePre (caseTermH h01 1 emptySeq) emptyEnv emptyCont, computePost 0 h01 emptyEnv (caseContH 1 emptySeq emptyEnv emptyCont) 0, Constr 10 [B h01, I 1, B emptySeq]]
              (Returns (boolD False))
          , c "ComputeCase negative branches returns false"
              [computePre h01 emptyEnv emptyCont, errPost 0, Constr 10 [B h01, I (-1), B emptySeq]]
              (Returns (boolD False))
          , c "ComputeCase 31B scrutinee fails"
              [computePre h01 emptyEnv emptyCont, errPost 0, Constr 10 [B shortHash, I 0, B emptySeq]]
              Fails
          , -- Non-compute witness tags
            c "LookupEmptyEnvironment returns false"
              [computePre errTerm emptyEnv emptyCont, errPost 0, Constr 12 []]
              (Returns (boolD False))
          , -- Cost rows
            c "cost: ComputeApplication"
              [computePre (appTermH appFn appArg) emptyEnv emptyCont, computePost 0 appFn emptyEnv appCont 0, Constr 4 [B appFn, B appArg]]
              (Returns (boolD True))
          , c "cost: ComputeConstrNonEmpty"
              [computePre (constrTermH 7 2 constrTerms2) emptyEnv emptyCont, computePost 0 h01 emptyEnv constrCont2 0, Constr 9 [I 7, I 2, B h01, B h02]]
              (Returns (boolD True))
          , c "cost: ComputeContextConstant"
              [computePre (ctxConstTermH h02) env2 emptyCont, computePost 1 h02 emptyEnv emptyCont 0, Constr 40 [B h02]]
              (Returns (boolD True))
          ]
      , probe
          ledger
          "cek_machine_core_v1.verify_lookup_step.mint"
          (plam $ \xs -> pbool (pverifyLookupStep # pat 0 xs # pat 1 xs # pat 2 xs))
          [ -- 11: LookupEnvironment
            c "LookupEnvironment aux 1 len 2 -> advance to tail"
              [lookupPre2 1, stateD 2 0 envTail1 envTail1 emptyCont 0 16100 200, Constr 11 [B h02, B envTail1, I 2]]
              (Returns (boolD True))
          , c "LookupEnvironment aux 0 len 1 -> return value"
              [lookupPre1 0, stateD 1 0 h01 emptyEnv emptyCont 0 16100 200, Constr 11 [B h01, B emptyEnv, I 1]]
              (Returns (boolD True))
          , c "LookupEnvironment aux 0 len 2 -> return head"
              [lookupPre2 0, stateD 1 0 h02 emptyEnv emptyCont 0 16100 200, Constr 11 [B h02, B envTail1, I 2]]
              (Returns (boolD True))
          , c "LookupEnvironment aux 1 len 1 -> advance to emptyEnv"
              [lookupPre1 1, stateD 2 0 emptyEnv emptyEnv emptyCont 0 16100 200, Constr 11 [B h01, B emptyEnv, I 1]]
              (Returns (boolD True))
          , c "LookupEnvironment length 0 returns false (not error)"
              [lookupPre1 0, stateD 1 0 h01 emptyEnv emptyCont 0 16100 200, Constr 11 [B h01, B emptyEnv, I 0]]
              (Returns (boolD False))
          , c "LookupEnvironment length -1 returns false"
              [lookupPre1 0, stateD 1 0 h01 emptyEnv emptyCont 0 16100 200, Constr 11 [B h01, B emptyEnv, I (-1)]]
              (Returns (boolD False))
          , c "LookupEnvironment length 1 non-empty tail false"
              [stateD 2 0 (envNodeH h01 h03 1) (envNodeH h01 h03 1) emptyCont 0 16100 200, stateD 1 0 h01 emptyEnv emptyCont 0 16100 200, Constr 11 [B h01, B h03, I 1]]
              (Returns (boolD False))
          , c "LookupEnvironment length 2 empty tail false"
              [stateD 2 0 (envNodeH h01 emptyEnv 2) (envNodeH h01 emptyEnv 2) emptyCont 0 16100 200, stateD 1 0 h01 emptyEnv emptyCont 0 16100 200, Constr 11 [B h01, B emptyEnv, I 2]]
              (Returns (boolD False))
          , c "LookupEnvironment pre.env /= pre.focus false"
              [stateD 2 0 envTail1 env2 emptyCont 0 16100 200, stateD 1 0 h01 emptyEnv emptyCont 0 16100 200, Constr 11 [B h01, B emptyEnv, I 1]]
              (Returns (boolD False))
          , c "LookupEnvironment wrong post aux false"
              [lookupPre2 1, stateD 2 0 envTail1 envTail1 emptyCont 1 16100 200, Constr 11 [B h02, B envTail1, I 2]]
              (Returns (boolD False))
          , c "LookupEnvironment 31B value fails when length > 0"
              [lookupPre1 0, stateD 1 0 h01 emptyEnv emptyCont 0 16100 200, Constr 11 [B shortHash, B emptyEnv, I 1]]
              Fails
          , -- 12: LookupEmptyEnvironment
            c "LookupEmptyEnvironment valid -> unbound error"
              [lookupPreEmpty, stateD 5 0 errTerm emptyEnv emptyCont 1 16100 200, Constr 12 []]
              (Returns (boolD True))
          , c "LookupEmptyEnvironment non-empty focus false"
              [stateD 2 0 envTail1 emptyEnv emptyCont 0 16100 200, stateD 5 0 errTerm emptyEnv emptyCont 1 16100 200, Constr 12 []]
              (Returns (boolD False))
          , c "LookupEmptyEnvironment non-empty env false"
              [stateD 2 0 emptyEnv envTail1 emptyCont 0 16100 200, stateD 5 0 errTerm emptyEnv emptyCont 1 16100 200, Constr 12 []]
              (Returns (boolD False))
          , -- Non-lookup witness tags
            c "ComputeError returns false"
              [lookupPreEmpty, errPost 1, Constr 6 []]
              (Returns (boolD False))
          , c "ComputeContextConstant returns false"
              [lookupPreEmpty, errPost 1, Constr 40 [B h01]]
              (Returns (boolD False))
          , -- Cost rows
            c "cost: LookupEnvironment advance"
              [lookupPre2 1, stateD 2 0 envTail1 envTail1 emptyCont 0 16100 200, Constr 11 [B h02, B envTail1, I 2]]
              (Returns (boolD True))
          , c "cost: LookupEnvironment return"
              [lookupPre1 0, stateD 1 0 h01 emptyEnv emptyCont 0 16100 200, Constr 11 [B h01, B emptyEnv, I 1]]
              (Returns (boolD True))
          , c "cost: LookupEmptyEnvironment"
              [lookupPreEmpty, stateD 5 0 errTerm emptyEnv emptyCont 1 16100 200, Constr 12 []]
              (Returns (boolD True))
          ]
      ]

-- Direct unit tests for exported private helpers --------------------------------

assertTerm :: String -> (forall s. Term s PData) -> Data -> IO ()
assertTerm label term expected =
  case fst (evaluated (compiled (plam $ \_ -> pif (term #== pconstant expected) (pcon PUnit) perror)) [Constr 0 []]) of
    Just _ -> pure ()
    Nothing -> assertBool (label <> " did not match expected value") False

assertTermFails :: String -> (forall s. Term s PData) -> IO ()
assertTermFails label term =
  case fst (evaluated (compiled (plam $ \_ -> pevaluated term (pcon PUnit))) [Constr 0 []]) of
    Nothing -> pure ()
    Just _ -> assertBool (label <> " unexpectedly succeeded") False

helperUnitTests :: [TestTree]
helperUnitTests =
  let constW = Constr 0 [B h01, B h02, I 5, B h03, I 9]
      lamW = Constr 1 [B h01, B emptyEnv]
      delW = Constr 2 [B h01, B emptyEnv]
      constrW = Constr 3 [I 2, I 1, B h01]
      builtinW0 = Constr 4 [I 0, I 0, I 0, B emptySeq]
      builtinW1 = Constr 4 [I 26, I 1, I 0, B emptySeq]
      blsW = Constr 5 [B h01]
      env1 = envNodeH h01 emptyEnv 1
      env2 = envNodeH h02 env1 2
      emptyEnvSum = Constr 0 []
      envSum1 = Constr 1 [B h01, B emptyEnv, I 1]
      envSum2 = Constr 1 [B h02, B env1, I 2]
      envSumBadTail = Constr 1 [B h01, B h03, I 1]
      envSumBadLen2 = Constr 1 [B h02, B emptyEnv, I 2]
      mapNode n r cl m = Constr 2 [I n, B r, I cl, I m]
      seqSumD r n pl m = Constr 0 [B r, I n, I pl, I m]
   in [ testCase "pvalueWitnessHash matches all 6 MachineValueWitnessV1 constructors" $ do
          assertTerm "ConstantValue" (pbytes (pvalueWitnessHash # pconstant constW)) (B (constantHash h01 h02 5 h03 9))
          assertTerm "LambdaValue" (pbytes (pvalueWitnessHash # pconstant lamW)) (B (lambdaValH h01 emptyEnv))
          assertTerm "DelayValue" (pbytes (pvalueWitnessHash # pconstant delW)) (B (delayValH h01 emptyEnv))
          assertTerm "ConstrValue" (pbytes (pvalueWitnessHash # pconstant constrW)) (B (constrValH 2 1 h01))
          assertTerm "BuiltinValue" (pbytes (pvalueWitnessHash # pconstant builtinW1)) (B (builtinValH 26 1 0 emptySeq))
          assertTerm "BlsMillerLoopValue" (pbytes (pvalueWitnessHash # pconstant blsW)) (B (blsMlValH h01))
      , testCase "value predicates classify all 6 MachineValueWitnessV1 constructors" $ do
          assertTerm "lambdaOrBuiltin(const)" (pbool (pvalueIsLambdaOrBuiltin # pconstant constW)) (boolD False)
          assertTerm "lambdaOrBuiltin(lam)" (pbool (pvalueIsLambdaOrBuiltin # pconstant lamW)) (boolD True)
          assertTerm "lambdaOrBuiltin(del)" (pbool (pvalueIsLambdaOrBuiltin # pconstant delW)) (boolD False)
          assertTerm "lambdaOrBuiltin(constr)" (pbool (pvalueIsLambdaOrBuiltin # pconstant constrW)) (boolD False)
          assertTerm "lambdaOrBuiltin(builtin forces=0)" (pbool (pvalueIsLambdaOrBuiltin # pconstant builtinW0)) (boolD True)
          assertTerm "lambdaOrBuiltin(builtin forces=1)" (pbool (pvalueIsLambdaOrBuiltin # pconstant builtinW1)) (boolD False)
          assertTerm "lambdaOrBuiltin(bls)" (pbool (pvalueIsLambdaOrBuiltin # pconstant blsW)) (boolD False)

          assertTerm "delayOrForce(del)" (pbool (pvalueIsDelayOrForceableBuiltin # pconstant delW)) (boolD True)
          assertTerm "delayOrForce(builtin forces=1)" (pbool (pvalueIsDelayOrForceableBuiltin # pconstant builtinW1)) (boolD True)
          assertTerm "delayOrForce(builtin forces=0)" (pbool (pvalueIsDelayOrForceableBuiltin # pconstant builtinW0)) (boolD False)
          assertTerm "delayOrForce(lam)" (pbool (pvalueIsDelayOrForceableBuiltin # pconstant lamW)) (boolD False)

          assertTerm "caseScrutinee(const)" (pbool (pvalueIsCaseScrutinee # pconstant constW)) (boolD True)
          assertTerm "caseScrutinee(constr)" (pbool (pvalueIsCaseScrutinee # pconstant constrW)) (boolD True)
          assertTerm "caseScrutinee(lam)" (pbool (pvalueIsCaseScrutinee # pconstant lamW)) (boolD False)
          assertTerm "caseScrutinee(bls)" (pbool (pvalueIsCaseScrutinee # pconstant blsW)) (boolD False)
      , testCase "environment summary helpers match empty and non-empty summaries" $ do
          assertTerm "empty matches emptyEnv" (pbool (penvironmentSummaryMatches # pconstant emptyEnv # pconstant emptyEnvSum)) (boolD True)
          assertTerm "empty rejects h01" (pbool (penvironmentSummaryMatches # pconstant h01 # pconstant emptyEnvSum)) (boolD False)
          assertTerm "len 1 matches" (pbool (penvironmentSummaryMatches # pconstant env1 # pconstant envSum1)) (boolD True)
          assertTerm "len 2 matches" (pbool (penvironmentSummaryMatches # pconstant env2 # pconstant envSum2)) (boolD True)
          assertTerm "len 1 bad tail false" (pbool (penvironmentSummaryMatches # pconstant (envNodeH h01 h03 1) # pconstant envSumBadTail)) (boolD False)
          assertTerm "len 2 empty tail false" (pbool (penvironmentSummaryMatches # pconstant (envNodeH h02 emptyEnv 2) # pconstant envSumBadLen2)) (boolD False)
          assertTerm "length(empty)" (pint (penvironmentSummaryLength # pconstant emptyEnvSum)) (I 0)
          assertTerm "length(len 2)" (pint (penvironmentSummaryLength # pconstant envSum2)) (I 2)
      , testCase "pmapSequenceFromNode computes exact header lengths across 1/2/3/5-byte CBOR boundaries" $ do
          assertTerm "0 entries (hdr 1)" (pmapSequenceFromNode # pconstant (mapNode 0 emptyDataPairHash 1 4)) (seqSumD emptyDataPairHash 0 0 0)
          assertTerm "23 entries (hdr 1)" (pmapSequenceFromNode # pconstant (mapNode 23 h01 101 50)) (seqSumD h01 23 100 46)
          assertTerm "24 entries (hdr 2)" (pmapSequenceFromNode # pconstant (mapNode 24 h01 102 50)) (seqSumD h01 24 100 46)
          assertTerm "255 entries (hdr 2)" (pmapSequenceFromNode # pconstant (mapNode 255 h01 102 50)) (seqSumD h01 255 100 46)
          assertTerm "256 entries (hdr 3)" (pmapSequenceFromNode # pconstant (mapNode 256 h01 103 50)) (seqSumD h01 256 100 46)
          assertTerm "65535 entries (hdr 3)" (pmapSequenceFromNode # pconstant (mapNode 65535 h01 103 50)) (seqSumD h01 65535 100 46)
          assertTerm "65536 entries (hdr 5)" (pmapSequenceFromNode # pconstant (mapNode 65536 h01 105 50)) (seqSumD h01 65536 100 46)
          assertTermFails "non-MapData node fails" (pmapSequenceFromNode # pconstant (Constr 3 [I 0, B emptyDataListHash, I 1, I 4]))
      , testCase "pexactComputeSuccessor and perrorSuccessor construct exact states" $ do
          let pre = stateD 0 5 h01 emptyEnv emptyCont 0 100 100
          assertTerm "exactComputeSuccessor" (pexactComputeSuccessor # pconstant pre # 1 # pconstant h02 # pconstant emptyEnv # pconstant emptyCont # 0) (stateD 1 5 h02 emptyEnv emptyCont 0 16100 200)
          assertTerm "errorSuccessor" (perrorSuccessor # pconstant pre # 1) (stateD 5 5 errTerm emptyEnv emptyCont 1 100 100)
      , testCase "ReturnApplyInvalid & ReturnApplyValueInvalid accept unforced polymorphic builtin (forces=1)" $ do
          let builtin26R = builtinValH 26 1 0 emptySeq
              errPost = stateD 5 0 errTerm emptyEnv emptyCont 2 100 100
              -- Tag 17: ReturnApplyInvalid on unforced ifThenElse (forces_remaining = 1)
              pre17 = stateD 1 0 h03 emptyEnv (applyFnContH builtin26R emptyCont) 0 100 100
              wit17 = Constr 17 [builtinW1, B emptyCont]
              -- Tag 20: ReturnApplyValueInvalid on unforced ifThenElse (forces_remaining = 1)
              pre20 = stateD 1 0 builtin26R emptyEnv (applyValContH h03 emptyCont) 0 100 100
              wit20 = Constr 20 [B h03, builtinW1, B emptyCont]
          assertTerm "ReturnApplyInvalid(forces=1) accepted by Plutarch" (pbool (pverifyReturnStep # pconstant pre17 # pconstant errPost # pconstant wit17)) (boolD True)
          assertTerm "ReturnApplyValueInvalid(forces=1) accepted by Plutarch" (pbool (pverifyReturnStep # pconstant pre20 # pconstant errPost # pconstant wit20)) (boolD True)
      ]
