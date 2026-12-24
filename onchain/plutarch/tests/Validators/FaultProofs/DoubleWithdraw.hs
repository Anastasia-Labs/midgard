{- | The two steps of the @double_withdraw@ fault proof against the Aiken build.

Drives both validators against genuine two-leaf counted withdrawals MPF tries
(matching the Aiken selectors in
@onchain/aiken/validators/fraud-proofs/double-withdraw/step-0{1,2}.ak@), plus
the shared @continueCases@, @cancelCases@, @finalize@ skeleton and @purposeCases@.
-}
module Validators.FaultProofs.DoubleWithdraw (tests) where

import Control.Exception (evaluate)
import Data.Bits (testBit, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Data.Map.Strict qualified as Map
import Data.Word (Word8)
import Kernels.NativeTxSupport (be)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, preprodScripts, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, lateIn, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum, wallet, walletIn, walletOut, withThread)

-- Pure MPF & CBOR helpers -----------------------------------------------------

blake :: ByteString -> ByteString
blake = fromBuiltin . Builtins.blake2b_256 . toBuiltin

serialise :: Data -> ByteString
serialise = fromBuiltin . Builtins.serialiseData . dataToBuiltinData

hash28 :: Word8 -> ByteString
hash28 = bytes 28

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tn :: ByteString -> TokenName
tn = TokenName . toBuiltin

symbolBytes :: CurrencySymbol -> ByteString
symbolBytes (CurrencySymbol c) = fromBuiltin c

scriptAddress :: ByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

nullH :: ByteString
nullH = BS.replicate 32 0

emptyRoot :: ByteString
emptyRoot = blake ""

comb :: ByteString -> ByteString -> ByteString
comb a b = blake (a <> b)

nib :: ByteString -> Int -> Int
nib bs i =
  let b = fromIntegral (BS.index bs (i `div` 2))
   in if even i then b `div` 16 else b `mod` 16

nibs :: ByteString -> Int -> Int -> ByteString
nibs bs s e = BS.pack [fromIntegral (nib bs i) | i <- [s .. e - 1]]

suf :: ByteString -> Int -> ByteString
suf bs c
  | even c = BS.cons 0xff (BS.drop (c `div` 2) bs)
  | otherwise = BS.cons 0x10 (BS.cons (fromIntegral (nib bs c)) (BS.drop ((c + 1) `div` 2) bs))

merkle16 :: [ByteString] -> ByteString
merkle16 [r] = r
merkle16 xs = merkle16 (pairs xs)
  where
    pairs (a : b : rest) = comb a b : pairs rest
    pairs _ = []

sparse16 :: Int -> ByteString -> Int -> ByteString -> ByteString
sparse16 a ah b bh = merkle16 [if i == a then ah else if i == b then bh else nullH | i <- [0 .. 15]]

commonPrefix :: ByteString -> ByteString -> Int
commonPrefix a b = go 0
  where
    go i | nib a i == nib b i = go (i + 1) | otherwise = i

-- | Two-leaf MPF root and each leaf's single @Leaf@ neighbor proof.
twoLeafMpf :: (Data, Data) -> (Data, Data) -> (ByteString, Data, Data)
twoLeafMpf (k1, v1) (k2, v2) = (root, proof1, proof2)
  where
    p1 = blake (serialise k1)
    p2 = blake (serialise k2)
    vh1 = blake (serialise v1)
    vh2 = blake (serialise v2)
    sk = commonPrefix p1 p2
    pref = nibs p1 0 sk
    root = comb pref (sparse16 (nib p1 sk) (comb (suf p1 (sk + 1)) vh1) (nib p2 sk) (comb (suf p2 (sk + 1)) vh2))
    proof1 = List [Constr 2 [I (toInteger sk), B p2, B vh2]]
    proof2 = List [Constr 2 [I (toInteger sk), B p1, B vh1]]

merkle16Branch :: Int -> ByteString -> ByteString -> ByteString
merkle16Branch nibble node neighbors =
  let s8 = BS.take 32 neighbors
      s4 = BS.take 32 (BS.drop 32 neighbors)
      s2 = BS.take 32 (BS.drop 64 neighbors)
      s1 = BS.take 32 (BS.drop 96 neighbors)
      side b n s = if b then comb s n else comb n s
      pair = side (testBit nibble 0) node s1
      four = side (testBit nibble 1) pair s2
      eight = side (testBit nibble 2) four s4
   in side (testBit nibble 3) eight s8

merkle16Neighbors :: [ByteString] -> Int -> ByteString
merkle16Neighbors slots n =
  let s1 = slots !! (n `xor` 1)
      lvl2 = [comb (slots !! (2 * i)) (slots !! (2 * i + 1)) | i <- [0 .. 7]]
      s2 = lvl2 !! ((n `div` 2) `xor` 1)
      lvl4 = [comb (lvl2 !! (2 * i)) (lvl2 !! (2 * i + 1)) | i <- [0 .. 3]]
      s4 = lvl4 !! ((n `div` 4) `xor` 1)
      lvl8 = [comb (lvl4 !! (2 * i)) (lvl4 !! (2 * i + 1)) | i <- [0 .. 1]]
      s8 = lvl8 !! ((n `div` 8) `xor` 1)
   in s8 <> s4 <> s2 <> s1

-- | Two-leaf depth-64 Branch MPF root and 64-step Branch proofs sharing one root.
twoLeafDepth64Mpf :: (Data, Data) -> (Data, Data) -> (ByteString, [Data], [Data])
twoLeafDepth64Mpf (k1, v1) (k2, v2) = (root, steps1, steps2)
  where
    p1 = blake (serialise k1)
    p2 = blake (serialise k2)
    vh1 = blake (serialise v1)
    vh2 = blake (serialise v2)
    sk = commonPrefix p1 p2
    n1 = nib p1 sk
    n2 = nib p2 sk
    below1 = [bytes 128 (fromIntegral (0x10 + i)) | i <- [sk + 1 .. 63]]
    below2 = [bytes 128 (fromIntegral (0x60 + i)) | i <- [sk + 1 .. 63]]
    above = [bytes 128 (fromIntegral (0xb0 + i)) | i <- [0 .. sk - 1]]
    sub1 = foldr (\(i, ns) acc -> comb "" (merkle16Branch (nib p1 i) acc ns)) (comb "\xff" vh1) (zip [sk + 1 .. 63] below1)
    sub2 = foldr (\(i, ns) acc -> comb "" (merkle16Branch (nib p2 i) acc ns)) (comb "\xff" vh2) (zip [sk + 1 .. 63] below2)
    slots = [if j == n1 then sub1 else if j == n2 then sub2 else nullH | j <- [0 .. 15]]
    forkNode = comb "" (merkle16 slots)
    root = foldr (\(i, ns) acc -> comb "" (merkle16Branch (nib p1 i) acc ns)) forkNode (zip [0 .. sk - 1] above)
    forkNeigh1 = merkle16Neighbors slots n1
    forkNeigh2 = merkle16Neighbors slots n2
    steps1 = [Constr 0 [I 0, B ns] | ns <- above <> [forkNeigh1] <> below1]
    steps2 = [Constr 0 [I 0, B ns] | ns <- above <> [forkNeigh2] <> below2]

countedWithdrawalsRoot :: ByteString -> Integer -> ByteString
countedWithdrawalsRoot r n
  | n == 0 && r == emptyRoot = emptyRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialise (Constr 0 []) <> r <> serialise (I n))

-- Withdrawal fixtures ---------------------------------------------------------

outRefD :: Word8 -> Integer -> Data
outRefD w i = Constr 0 [B (bytes 32 w), I i]

sharedL2OutRef, otherL2OutRef, firstId, secondId :: Data
sharedL2OutRef = outRefD 0x7e 1
otherL2OutRef = outRefD 0x1f 0
firstId = outRefD 0x8b 2
secondId = outRefD 0xc4 1

validityValid, validityNonExistent, validitySpent :: Data
validityValid = Constr 0 []
validityNonExistent = Constr 1 []
validitySpent = Constr 2 [B (bytes 32 0x5a)]

withdrawalInfo :: Data -> Data -> Data
withdrawalInfo l2OutRef validity =
  Constr
    0
    [ Constr
        0
        [ l2OutRef
        , B (hash28 0x9c)
        , Map [(B (hash28 0x4b), Map [(B "midgard-token", I 42)])]
        , toData (Address (PubKeyCredential (PubKeyHash (toBuiltin (hash28 0x2b)))) Nothing)
        , Constr 0 [] -- NoDatum
        ]
    , List [B (bytes 32 0xad), B (bytes 64 0xbe)]
    , validity
    ]

-- | Oversized (~10 KB) payable WithdrawalInfo with 150 multi-asset policy entries.
oversizedWithdrawalInfo :: Data -> Word8 -> Data
oversizedWithdrawalInfo l2OutRef salt =
  Constr
    0
    [ Constr
        0
        [ l2OutRef
        , B (hash28 salt)
        , Map [(B (bytes 28 (fromIntegral i)), Map [(B ("asset-" <> be 2 (toInteger i)), I (toInteger (i + 1)))]) | i <- [0 :: Int .. 149]]
        , toData (Address (PubKeyCredential (PubKeyHash (toBuiltin (hash28 0x2b)))) Nothing)
        , Constr 0 []
        ]
    , List [B (bytes 32 0xad), B (bytes 64 0xbe)]
    , validityValid
    ]

dataRefIn :: Word8 -> Integer -> Data -> TxInInfo
dataRefIn tag idx dat =
  TxInInfo (refAt tag idx) $
    TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (hash28 0x67)))) Nothing) (adaValue 2_000_000) (inline dat) Nothing

structuredMembershipCarriage :: Integer -> Integer -> Integer -> Integer -> Data
structuredMembershipCarriage rMeta rVal rP1 rP2 =
  Constr
    1
    [ Constr
        1
        [ I 0
        , Constr
            5
            [ List
                [ Constr 0 [I rMeta]
                , Constr
                    2
                    [ List
                        [ Constr 0 [I rVal]
                        , Constr 5 [List [Constr 0 [I rP1], Constr 0 [I rP2]]]
                        ]
                    ]
                ]
            ]
        ]
    ]

data Depth64Block = Depth64Block
  { d64Header :: [Data]
  , d64HeaderHash :: ByteString
  , d64Refs1 :: [TxInInfo]
  , d64Refs1Bad :: [TxInInfo]
  , d64Refs2 :: [TxInInfo]
  , d64Refs2Bad :: [TxInInfo]
  }

depth64FraudBlock :: Depth64Block
depth64FraudBlock =
  let v1 = oversizedWithdrawalInfo sharedL2OutRef 0x9c
      v2 = oversizedWithdrawalInfo sharedL2OutRef 0x9d
      (phas, steps1, steps2) = twoLeafDepth64Mpf (firstId, v1) (secondId, v2)
      counted = countedWithdrawalsRoot phas 64
      t0 = 1_700_000_000_000 :: Integer
      r31 = B (bytes 32 0x31)
      header =
        [r31, r31, B counted]
          <> replicate 6 r31
          <> fmap I [64, 0, 1, 0, 65, 65, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
          <> [B (hash28 0x0a), B (hash28 0x0c), I 1]
      mkRefs tag wid val steps =
        let meta = List [Constr 0 [], B counted, B phas, I 64, wid]
            r0 = dataRefIn tag 0 meta
            r1 = dataRefIn tag 1 val
            r2 = dataRefIn tag 2 (List (take 32 steps))
            r3 = dataRefIn tag 3 (List (drop 32 steps))
            r3Bad = dataRefIn tag 3 (List (Constr 0 [I 0, B (bytes 128 0xff)] : drop 33 steps))
         in ([r0, r1, r2, r3], [r0, r1, r2, r3Bad])
      (refs1, refs1Bad) = mkRefs 0x71 firstId v1 steps1
      (refs2, refs2Bad) = mkRefs 0x72 secondId v2 steps2
   in Depth64Block header (hash28 0x5e) refs1 refs1Bad refs2 refs2Bad

data BlockFixture = BlockFixture
  { bfHeader :: [Data]
  , bfHeaderHash :: ByteString
  , bfFirst :: Data
  , bfSecond :: Data
  }

mkBlock :: Word8 -> (Data, Data) -> (Data, Data) -> BlockFixture
mkBlock hh (k1, v1) (k2, v2) = BlockFixture header (hash28 hh) m1 m2
  where
    (phas, p1, p2) = twoLeafMpf (k1, v1) (k2, v2)
    counted = countedWithdrawalsRoot phas 2
    t0 = 1_700_000_000_000 :: Integer
    r31 = B (bytes 32 0x31)
    header =
      [r31, r31, B counted]
        <> replicate 6 r31
        <> fmap I [2, 0, 1, 0, 3, 3, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
        <> [B (hash28 0x0a), B (hash28 0x0c), I 1]
    mkMem k v p = Constr 0 [Constr 0 [], B counted, B phas, I 2, k, v, p]
    m1 = mkMem k1 v1 p1
    m2 = mkMem k2 v2 p2

fraudBlock, honestDistinctBlock, honestSpentDupBlock, honestDrainedDupBlock :: BlockFixture
fraudBlock = mkBlock 0x5a (firstId, withdrawalInfo sharedL2OutRef validityValid) (secondId, withdrawalInfo sharedL2OutRef validityValid)
honestDistinctBlock = mkBlock 0x5b (firstId, withdrawalInfo sharedL2OutRef validityValid) (secondId, withdrawalInfo otherL2OutRef validityValid)
honestSpentDupBlock = mkBlock 0x5c (firstId, withdrawalInfo sharedL2OutRef validityValid) (secondId, withdrawalInfo sharedL2OutRef validitySpent)
honestDrainedDupBlock = mkBlock 0x5d (firstId, withdrawalInfo sharedL2OutRef validityValid) (secondId, withdrawalInfo sharedL2OutRef validityNonExistent)

step02State :: ByteString -> Data -> Data -> Data
step02State hh wid outref = Constr 0 [B hh, wid, outref]

-- Parameters & L1 context fixtures -------------------------------------------

nextHash, hubHash, sqHash, ownScript :: ByteString
nextHash = hash28 0x53
hubHash = hash28 0x11
sqHash = hash28 0x22
ownScript = hash28 0x5c

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

step1Params :: CurrencySymbol -> [Data]
step1Params thread = [B nextHash, B (symbolBytes thread), B hubHash]

step2Params :: Roles -> [Data]
step2Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy), B hubHash]

threadNameFor :: ByteString -> ByteString
threadNameFor hh = BS.pack [0, 0, 0, 3] <> hh

threadLovelace :: Integer
threadLovelace = 5_000_000

threadOut :: ByteString -> ByteString -> Data -> TxOut
threadOut at name d = TxOut (scriptAddress at) (value threadLovelace [(threadCs, tn name, 1)]) (inline d) Nothing

threadIn :: ByteString -> Data -> TxInInfo
threadIn name = TxInInfo ownRef . threadOut ownScript name

hubRef, blockRef :: TxOutRef
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0

hubIn :: ByteString -> TxInInfo
hubIn sq =
  TxInInfo hubRef $
    TxOut (scriptAddress hubHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)]) (inline (Constr 0 hubFields)) Nothing
  where
    misc = hash28 0x58
    hubFields = fmap B [misc, misc, misc, misc, sq, misc, misc, misc, misc, misc] <> replicate 11 (toData (scriptAddress misc)) <> [B misc, B misc, toData (scriptAddress misc)]

blockIn :: ByteString -> ByteString -> [Data] -> TxInInfo
blockIn policy name header =
  TxInInfo blockRef $
    TxOut
      (scriptAddress policy)
      (value 2_000_000 [(cs policy, tn name, 1)])
      (inline (Constr 0 [Constr 1 [Constr 0 [Constr 0 header, I 1_700_000_000_000, B (bytes 32 0xdc), none, none]], none]))
      Nothing

position :: Eq a => a -> [a] -> Integer
position x xs = maybe (error "not in the list") toInteger (elemIndex x xs)

inputAt :: Tx -> Integer
inputAt tx = position ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx))

outputAtAddr :: Address -> Tx -> Integer
outputAtAddr at tx = maybe 0 toInteger (findIndex (\o -> txOutAddress o == at) tx.outputs)

refAtIdx :: Tx -> TxOutRef -> Integer
refAtIdx tx r = position r (txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx))

redeemerAt :: Tx -> ScriptPurpose -> Integer
redeemerAt tx p = position p (fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx {redeemers = (Spending ownRef, I 0) : tx.redeemers})))

spend :: [Data] -> String -> Expect -> Tx -> Data -> Case
spend parameters label expect tx redeemer =
  Case
    { name = label
    , params = parameters
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
    , expect
    }

-- Step 01 cases ---------------------------------------------------------------

step1Tx :: BlockFixture -> ByteString -> Data -> Data -> Tx
step1Tx bf tname spent written =
  emptyTx
    { inputs = [threadIn tname spent]
    , referenceInputs = [hubIn sqHash, blockIn sqHash ("MBLC" <> bf.bfHeaderHash) bf.bfHeader]
    , outputs = [threadOut nextHash tname written]
    , signatories = [prover]
    }

step1Red :: Data -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
step1Red mem edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
   in Constr 1 [Constr 0 [I i, I o, I (refAtIdx tx hubRef), I (refAtIdx tx blockRef), mem]]

step1Cases :: [Case]
step1Cases =
  cancelCases step1Params fraudName none
    <> continueCases "continue" (step1Params threadCs) threadCs fraudName baseTx (step1Red fraudBlock.bfFirst)
    <> [ s1 "second payable leaf binds" Accept fraudBlock fraudName (stepDatum none) (stepDatum (some (step02State fraudBlock.bfHeaderHash secondId sharedL2OutRef))) fraudBlock.bfSecond
       , s1 "InlineEvidence carriage wraps first payable leaf" Accept fraudBlock fraudName (stepDatum none) (stepDatum (some st1)) (Constr 0 [fraudBlock.bfFirst])
       , spend (step1Params threadCs) "continue: StructuredEvidence oversized WithdrawalInfo + depth-64 Branch MPF" Accept tx64Step1Ok (step1Red carr64Step1 id tx64Step1Ok)
       , spend (step1Params threadCs) "continue: StructuredEvidence tampered depth-64 proof rejected" Reject tx64Step1Bad (step1Red carr64Step1 id tx64Step1Bad)
       , s1 "non-payable SpentWithdrawalUtxo rejected" Reject honestSpentDupBlock (threadNameFor honestSpentDupBlock.bfHeaderHash) (stepDatum none) (stepDatum (some (step02State honestSpentDupBlock.bfHeaderHash secondId sharedL2OutRef))) honestSpentDupBlock.bfSecond
       , s1 "non-payable NonExistentWithdrawalUtxo rejected" Reject honestDrainedDupBlock (threadNameFor honestDrainedDupBlock.bfHeaderHash) (stepDatum none) (stepDatum (some (step02State honestDrainedDupBlock.bfHeaderHash secondId sharedL2OutRef))) honestDrainedDupBlock.bfSecond
       , s1 "forged root from another block rejected" Reject fraudBlock fraudName (stepDatum none) (stepDatum (some st1)) honestDistinctBlock.bfFirst
       , s1 "wrong count in membership rejected" Reject fraudBlock fraudName (stepDatum none) (stepDatum (some st1)) (withCount 3 fraudBlock.bfFirst)
       , s1 "wrong domain in membership rejected" Reject fraudBlock fraudName (stepDatum none) (stepDatum (some st1)) (withDomain 1 fraudBlock.bfFirst)
       , s1 "wrong header identity in thread name rejected" Reject fraudBlock (threadNameFor honestDistinctBlock.bfHeaderHash) (stepDatum none) (stepDatum (some st1)) fraudBlock.bfFirst
       , s1 "short thread token name (< 32B) rejected" Reject fraudBlock (BS.take 28 fraudName) (stepDatum none) (stepDatum (some st1)) fraudBlock.bfFirst
       , s1 "spent thread already has Some state rejected" Reject fraudBlock fraudName (stepDatum (some st1)) (stepDatum (some st1)) fraudBlock.bfFirst
       , s1 "wrong output header hash rejected" Reject fraudBlock fraudName (stepDatum none) (stepDatum (some (step02State (hash28 0xee) firstId sharedL2OutRef))) fraudBlock.bfFirst
       , s1 "wrong output withdrawal id rejected" Reject fraudBlock fraudName (stepDatum none) (stepDatum (some (step02State fraudBlock.bfHeaderHash secondId sharedL2OutRef))) fraudBlock.bfFirst
       , s1 "wrong output l2_outref rejected" Reject fraudBlock fraudName (stepDatum none) (stepDatum (some (step02State fraudBlock.bfHeaderHash firstId otherL2OutRef))) fraudBlock.bfFirst
       , s1 "output state extra field rejected" Reject fraudBlock fraudName (stepDatum none) (stepDatum (some (Constr 0 [B fraudBlock.bfHeaderHash, firstId, sharedL2OutRef, I 9]))) fraudBlock.bfFirst
       , s1 "output state constructor 1 rejected" Reject fraudBlock fraudName (stepDatum none) (stepDatum (some (Constr 1 [B fraudBlock.bfHeaderHash, firstId, sharedL2OutRef]))) fraudBlock.bfFirst
       , spend (step1Params threadCs) "continue: args extra 6th field" (ShapeOnly "the five fields are read and checked as before; the extra field is unread and reaches no output") baseTx (Constr 1 [Constr 0 [I 0, I 0, I 0, I 1, fraudBlock.bfFirst, I 9]])
       ]
  where
    fraudName = threadNameFor fraudBlock.bfHeaderHash
    st1 = step02State fraudBlock.bfHeaderHash firstId sharedL2OutRef
    baseTx = step1Tx fraudBlock fraudName (stepDatum none) (stepDatum (some st1))
    d64Name = threadNameFor depth64FraudBlock.d64HeaderHash
    d64St1 = step02State depth64FraudBlock.d64HeaderHash firstId sharedL2OutRef
    mkD64Step1 refs =
      emptyTx
        { inputs = [threadIn d64Name (stepDatum none)]
        , referenceInputs = [hubIn sqHash, blockIn sqHash ("MBLC" <> depth64FraudBlock.d64HeaderHash) depth64FraudBlock.d64Header] <> refs
        , outputs = [threadOut nextHash d64Name (stepDatum (some d64St1))]
        , signatories = [prover]
        }
    tx64Step1Ok = mkD64Step1 depth64FraudBlock.d64Refs1
    tx64Step1Bad = mkD64Step1 depth64FraudBlock.d64Refs1Bad
    carr64Step1 =
      structuredMembershipCarriage
        (refAtIdx tx64Step1Ok (refAt 0x71 0))
        (refAtIdx tx64Step1Ok (refAt 0x71 1))
        (refAtIdx tx64Step1Ok (refAt 0x71 2))
        (refAtIdx tx64Step1Ok (refAt 0x71 3))
    s1 label expect bf tname spent written mem =
      let tx = step1Tx bf tname spent written
       in spend (step1Params threadCs) ("continue: " <> label) expect tx (step1Red mem id tx)

withCount :: Integer -> Data -> Data
withCount c (Constr 0 [d, r, p, _, k, v, pr]) = Constr 0 [d, r, p, I c, k, v, pr]
withCount _ x = x

withDomain :: Integer -> Data -> Data
withDomain d (Constr 0 [_, r, p, c, k, v, pr]) = Constr 0 [Constr d [], r, p, c, k, v, pr]
withDomain _ x = x

-- Step 02 cases ---------------------------------------------------------------

proofDatum :: Data
proofDatum = Constr 0 [B (hash28 0xb0)]

step2Tx :: Roles -> BlockFixture -> ByteString -> Data -> Tx
step2Tx r bf tname datum =
  let proofOut = TxOut r.proofAddress (value threadLovelace [(r.proofPolicy, tn tname, 1)]) (inline proofDatum) Nothing
      tx =
        emptyTx
          { inputs = [TxInInfo ownRef (TxOut (scriptAddress ownScript) (value threadLovelace [(r.threadPolicy, tn tname, 1)]) (inline datum) Nothing)]
          , referenceInputs = [hubIn sqHash, blockIn sqHash ("MBLC" <> bf.bfHeaderHash) bf.bfHeader]
          , outputs = [proofOut]
          , mint = [(r.threadPolicy, tn tname, -1), (r.proofPolicy, tn tname, 1)]
          , redeemers = [(Minting r.threadPolicy, Constr 1 [B tname]), (Minting r.proofPolicy, I 0)]
          }
      prRed = Constr 0 [B tname, I (redeemerAt tx (Minting r.threadPolicy))]
   in tx {redeemers = (Minting r.proofPolicy, prRed) : [x | x <- tx.redeemers, fst x /= Minting r.proofPolicy]}

step2Red :: Roles -> Data -> Tx -> Data
step2Red r mem tx =
  Constr
    1
    [ Constr
        0
        [ I (inputAt tx)
        , I (outputAtAddr r.proofAddress tx)
        , I (redeemerAt tx (Minting r.proofPolicy))
        , I (refAtIdx tx hubRef)
        , I (refAtIdx tx blockRef)
        , mem
        ]
    ]

siblingDefect :: String
siblingDefect =
  "threads of one name spent together are all satisfied by one burn or one continued output, so a thread token leaves the step scripts and can mint a fraud proof (lib/midgard/fraud-proofs/common.ak:474-517, :717, :979; PORT-STATE, Aiken defects)"

step2Cases :: [Case]
step2Cases =
  cancelCases (\t -> step2Params roles {threadPolicy = t}) fraudName (some st1)
    <> [ s2 "second leaf finalizes double-withdraw fault" Accept roles fraudBlock fraudName (stepDatum (some st1)) fraudBlock.bfSecond
       , s2 "InlineEvidence carriage wraps second leaf" Accept roles fraudBlock fraudName (stepDatum (some st1)) (Constr 0 [fraudBlock.bfSecond])
       , spend (step2Params roles) "finalize: StructuredEvidence oversized WithdrawalInfo + depth-64 Branch MPF" Accept tx64Step2Ok (step2Red roles carr64Step2 tx64Step2Ok)
       , spend (step2Params roles) "finalize: StructuredEvidence same withdrawal id rejected" Reject tx64Step2Dup (step2Red roles carr64Step2Dup tx64Step2Dup)
       , spend (step2Params roles) "finalize: StructuredEvidence tampered depth-64 proof rejected" Reject tx64Step2Bad (step2Red roles carr64Step2 tx64Step2Bad)
       , s2 "first leaf finalizes against second leaf state" Accept roles fraudBlock fraudName (stepDatum (some st2)) fraudBlock.bfFirst
       , spend
          (step2Params roles)
          "finalize: among other inputs, outputs and references"
          Accept
          baseTx
            { inputs = walletIn : lateIn : baseTx.inputs
            , referenceInputs = TxInInfo (refAt 0x01 0) walletOut : baseTx.referenceInputs
            , outputs = walletOut : baseTx.outputs <> [walletOut]
            , redeemers = (Spending (refAt 0x66 0), I 0) : baseTx.redeemers
            }
          ( step2Red
              roles
              fraudBlock.bfSecond
              baseTx
                { inputs = walletIn : lateIn : baseTx.inputs
                , referenceInputs = TxInInfo (refAt 0x01 0) walletOut : baseTx.referenceInputs
                , outputs = walletOut : baseTx.outputs <> [walletOut]
                , redeemers = (Spending (refAt 0x66 0), I 0) : baseTx.redeemers
                }
          )
       , s2 "proof policy sorts first" Accept swapped fraudBlock fraudName (stepDatum (some st1)) fraudBlock.bfSecond
       , s2 "same leaf presented twice rejected" Reject roles fraudBlock fraudName (stepDatum (some st1)) fraudBlock.bfFirst
       , s2 "distinct l2_outrefs (honest block) rejected" Reject roles honestDistinctBlock (threadNameFor honestDistinctBlock.bfHeaderHash) (stepDatum (some (step02State honestDistinctBlock.bfHeaderHash firstId sharedL2OutRef))) honestDistinctBlock.bfSecond
       , s2 "non-payable SpentWithdrawalUtxo second leaf rejected" Reject roles honestSpentDupBlock (threadNameFor honestSpentDupBlock.bfHeaderHash) (stepDatum (some (step02State honestSpentDupBlock.bfHeaderHash firstId sharedL2OutRef))) honestSpentDupBlock.bfSecond
       , s2 "non-payable NonExistentWithdrawalUtxo second leaf rejected" Reject roles honestDrainedDupBlock (threadNameFor honestDrainedDupBlock.bfHeaderHash) (stepDatum (some (step02State honestDrainedDupBlock.bfHeaderHash firstId sharedL2OutRef))) honestDrainedDupBlock.bfSecond
       , s2 "forged membership from another block rejected" Reject roles fraudBlock fraudName (stepDatum (some st1)) honestDistinctBlock.bfSecond
       , s2 "wrong count in membership rejected" Reject roles fraudBlock fraudName (stepDatum (some st1)) (withCount 3 fraudBlock.bfSecond)
       , s2 "wrong domain in membership rejected" Reject roles fraudBlock fraudName (stepDatum (some st1)) (withDomain 1 fraudBlock.bfSecond)
       , s2 "state challenged_header_hash mismatches thread/node rejected" Reject roles fraudBlock fraudName (stepDatum (some (step02State (hash28 0xee) firstId sharedL2OutRef))) fraudBlock.bfSecond
       , s2 "thread name mismatches state-queue node rejected" Reject roles fraudBlock (threadNameFor honestDistinctBlock.bfHeaderHash) (stepDatum (some st1)) fraudBlock.bfSecond
       , s2 "short thread token name (< 32B) rejected" Reject roles fraudBlock (BS.take 28 fraudName) (stepDatum (some st1)) fraudBlock.bfSecond
       , s2 "missing thread state (None) rejected" Reject roles fraudBlock fraudName (stepDatum none) fraudBlock.bfSecond
       , spend
          (step2Params roles)
          "finalize: a sibling thread's token is kept"
          (AikenDefect siblingDefect)
          siblingTx
          (step2Red roles fraudBlock.bfSecond siblingTx)
       , spend
          (step2Params roles)
          "finalize: lovelace leaves the thread"
          Reject
          lowAdaTx
          (step2Red roles fraudBlock.bfSecond lowAdaTx)
       , spend
          (step2Params roles)
          "finalize: the thread is at a key address"
          (ProvenRedundant "L15: the output a spending script runs for has that script's hash as its payment credential")
          keyAddrTx
          (step2Red roles fraudBlock.bfSecond keyAddrTx)
       , spend
          (step2Params roles)
          "finalize: args extra 7th field"
          (ShapeOnly "the six fields are read and checked as before; the extra field is unread and reaches no output")
          baseTx
          (Constr 1 [Constr 0 [I (inputAt baseTx), I (outputAtAddr roles.proofAddress baseTx), I (redeemerAt baseTx (Minting roles.proofPolicy)), I (refAtIdx baseTx hubRef), I (refAtIdx baseTx blockRef), fraudBlock.bfSecond, I 9]])
       ]
  where
    fraudName = threadNameFor fraudBlock.bfHeaderHash
    st1 = step02State fraudBlock.bfHeaderHash firstId sharedL2OutRef
    st2 = step02State fraudBlock.bfHeaderHash secondId sharedL2OutRef
    d64Name = threadNameFor depth64FraudBlock.d64HeaderHash
    d64St1 = step02State depth64FraudBlock.d64HeaderHash firstId sharedL2OutRef
    mkD64Step2 refs =
      let proofOut = TxOut roles.proofAddress (value threadLovelace [(roles.proofPolicy, tn d64Name, 1)]) (inline proofDatum) Nothing
          tx =
            emptyTx
              { inputs = [TxInInfo ownRef (TxOut (scriptAddress ownScript) (value threadLovelace [(roles.threadPolicy, tn d64Name, 1)]) (inline (stepDatum (some d64St1))) Nothing)]
              , referenceInputs = [hubIn sqHash, blockIn sqHash ("MBLC" <> depth64FraudBlock.d64HeaderHash) depth64FraudBlock.d64Header] <> refs
              , outputs = [proofOut]
              , mint = [(roles.threadPolicy, tn d64Name, -1), (roles.proofPolicy, tn d64Name, 1)]
              , redeemers = [(Minting roles.threadPolicy, Constr 1 [B d64Name]), (Minting roles.proofPolicy, I 0)]
              }
          prRed = Constr 0 [B d64Name, I (redeemerAt tx (Minting roles.threadPolicy))]
       in tx {redeemers = (Minting roles.proofPolicy, prRed) : [x | x <- tx.redeemers, fst x /= Minting roles.proofPolicy]}
    tx64Step2Ok = mkD64Step2 depth64FraudBlock.d64Refs2
    tx64Step2Bad = mkD64Step2 depth64FraudBlock.d64Refs2Bad
    tx64Step2Dup = mkD64Step2 depth64FraudBlock.d64Refs1
    carr64Step2 =
      structuredMembershipCarriage
        (refAtIdx tx64Step2Ok (refAt 0x72 0))
        (refAtIdx tx64Step2Ok (refAt 0x72 1))
        (refAtIdx tx64Step2Ok (refAt 0x72 2))
        (refAtIdx tx64Step2Ok (refAt 0x72 3))
    carr64Step2Dup =
      structuredMembershipCarriage
        (refAtIdx tx64Step2Dup (refAt 0x71 0))
        (refAtIdx tx64Step2Dup (refAt 0x71 1))
        (refAtIdx tx64Step2Dup (refAt 0x71 2))
        (refAtIdx tx64Step2Dup (refAt 0x71 3))
    swapped = roles {proofPolicy = CurrencySymbol (toBuiltin (hash28 0x05))}
    baseTx = step2Tx roles fraudBlock fraudName (stepDatum (some st1))
    siblingTx =
      baseTx
        { inputs = TxInInfo (refAt 0x44 2) (threadOut ownScript fraudName (stepDatum (some st1))) : baseTx.inputs
        , outputs = baseTx.outputs <> [TxOut wallet (value 2_000_000 [(threadCs, tn fraudName, 1)]) NoOutputDatum Nothing]
        , redeemers = (Spending (refAt 0x44 2), I 0) : baseTx.redeemers
        }
    lowAdaTx = baseTx {outputs = [TxOut roles.proofAddress (value (threadLovelace - 1) [(roles.proofPolicy, tn fraudName, 1)]) (inline proofDatum) Nothing]}
    keyAddrTx = withThread ((threadOut ownScript fraudName (stepDatum (some st1))) {txOutAddress = wallet}) baseTx
    s2 label expect r bf tname datum mem =
      let tx = step2Tx r bf tname datum
       in spend (step2Params r) ("finalize: " <> label) expect tx (step2Red r mem tx)

-- Test tree -------------------------------------------------------------------

depth64BudgetTests :: TestTree
depth64BudgetTests =
  testGroup
    "L1 ExUnits budget assertions (oversized WithdrawalInfo + depth-64 Branch MPF)"
    [ checkCase "fraud_proofs/double_withdraw/step_01.main.spend" (step1Params threadCs) tx64Step1 (step1Red carr1 id tx64Step1)
    , checkCase "fraud_proofs/double_withdraw/step_02.main.spend" (step2Params roles) tx64Step2 (step2Red roles carr2 tx64Step2)
    ]
  where
    d64Name = threadNameFor depth64FraudBlock.d64HeaderHash
    d64St1 = step02State depth64FraudBlock.d64HeaderHash firstId sharedL2OutRef
    tx64Step1 =
      emptyTx
        { inputs = [threadIn d64Name (stepDatum none)]
        , referenceInputs = [hubIn sqHash, blockIn sqHash ("MBLC" <> depth64FraudBlock.d64HeaderHash) depth64FraudBlock.d64Header] <> depth64FraudBlock.d64Refs1
        , outputs = [threadOut nextHash d64Name (stepDatum (some d64St1))]
        , signatories = [prover]
        }
    carr1 =
      structuredMembershipCarriage
        (refAtIdx tx64Step1 (refAt 0x71 0))
        (refAtIdx tx64Step1 (refAt 0x71 1))
        (refAtIdx tx64Step1 (refAt 0x71 2))
        (refAtIdx tx64Step1 (refAt 0x71 3))
    tx64Step2 =
      let proofOut = TxOut roles.proofAddress (value threadLovelace [(roles.proofPolicy, tn d64Name, 1)]) (inline proofDatum) Nothing
          tx =
            emptyTx
              { inputs = [TxInInfo ownRef (TxOut (scriptAddress ownScript) (value threadLovelace [(roles.threadPolicy, tn d64Name, 1)]) (inline (stepDatum (some d64St1))) Nothing)]
              , referenceInputs = [hubIn sqHash, blockIn sqHash ("MBLC" <> depth64FraudBlock.d64HeaderHash) depth64FraudBlock.d64Header] <> depth64FraudBlock.d64Refs2
              , outputs = [proofOut]
              , mint = [(roles.threadPolicy, tn d64Name, -1), (roles.proofPolicy, tn d64Name, 1)]
              , redeemers = [(Minting roles.threadPolicy, Constr 1 [B d64Name]), (Minting roles.proofPolicy, I 0)]
              }
          prRed = Constr 0 [B d64Name, I (redeemerAt tx (Minting roles.threadPolicy))]
       in tx {redeemers = (Minting roles.proofPolicy, prRed) : [x | x <- tx.redeemers, fst x /= Minting roles.proofPolicy]}
    carr2 =
      structuredMembershipCarriage
        (refAtIdx tx64Step2 (refAt 0x72 0))
        (refAtIdx tx64Step2 (refAt 0x72 1))
        (refAtIdx tx64Step2 (refAt 0x72 2))
        (refAtIdx tx64Step2 (refAt 0x72 3))
    checkCase title params tx red =
      testCase (show title <> " [within L1 10B CPU / 14M MEM]") $ do
        let ported = case Map.lookup title preprodScripts of
              Just s -> s
              Nothing -> error $ "no ported script is titled " <> show title
            ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
        _ <- evaluate (length (show (params, toData ctx)))
        case evaluated ported (params <> [toData ctx]) of
          (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), ExBudget cpu mem) -> do
            assertBool ("CPU " <> show (units cpu) <> " exceeds L1 10B cap") (units cpu < 10_000_000_000)
            assertBool ("MEM " <> show (units mem) <> " exceeds L1 14M cap") (units mem < 14_000_000)
          _ -> assertFailure ("expected " <> show title <> " to accept oversized depth-64 StructuredEvidence")

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fraud_proofs/double_withdraw"
    [ differentialPort ledger "fraud_proofs/double_withdraw/step_01.main.spend" step1Cases
    , differentialPort ledger "fraud_proofs/double_withdraw/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/double_withdraw/step_02.main.spend" step2Cases
    , differentialPort ledger "fraud_proofs/double_withdraw/step_02.main.else" (purposeCases (step2Params roles))
    , depth64BudgetTests
    ]
