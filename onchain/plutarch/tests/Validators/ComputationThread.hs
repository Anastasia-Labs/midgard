module Validators.ComputationThread (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

-- Hashes ----------------------------------------------------------------------

bytes :: Int -> Word8 -> BS.ByteString
bytes = BS.replicate

hash28 :: Word8 -> BS.ByteString
hash28 = bytes 28

ownHash, catalogueHash, hubHash, sqHash, otherSqHash, fraudHash, lowFraudHash, categoryHash, otherCategoryHash, otherPolicyHash, otherWithdrawHash :: BS.ByteString
ownHash = hash28 0xc7
catalogueHash = hash28 0xca
hubHash = hash28 0x11
sqHash = hash28 0x22
otherSqHash = hash28 0x23
fraudHash = hash28 0xfb
lowFraudHash = hash28 0x05
categoryHash = hash28 0x5c
otherCategoryHash = hash28 0x5d
otherPolicyHash = hash28 0x99
otherWithdrawHash = hash28 0x01

-- | @env.plutarch_phas_validator_hash@ of the active profile.
phasHash :: BS.ByteString
phasHash = preprodTesting.phasValidatorHash

cs :: BS.ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

ownCs, catalogueCs, hubCs, sqCs, otherSqCs, fraudCs, lowFraudCs, otherPolicyCs :: CurrencySymbol
ownCs = cs ownHash
catalogueCs = cs catalogueHash
hubCs = cs hubHash
sqCs = cs sqHash
otherSqCs = cs otherSqHash
fraudCs = cs fraudHash
lowFraudCs = cs lowFraudHash
otherPolicyCs = cs otherPolicyHash

scriptCredential :: BS.ByteString -> Credential
scriptCredential = ScriptCredential . ScriptHash . toBuiltin

phasCredential, otherWithdrawCredential :: Credential
phasCredential = scriptCredential phasHash
otherWithdrawCredential = scriptCredential otherWithdrawHash

pkh :: Word8 -> PubKeyHash
pkh = PubKeyHash . toBuiltin . hash28

prover, otherKey :: PubKeyHash
prover = pkh 0x66
otherKey = pkh 0x67

scriptAddress :: BS.ByteString -> Address
scriptAddress h = Address (scriptCredential h) Nothing

wallet :: Address
wallet = Address (PubKeyCredential (pkh 0x98)) Nothing

-- Names -----------------------------------------------------------------------

header, otherHeader :: BS.ByteString
header = bytes 28 0xaa
otherHeader = bytes 28 0xab

categoryId, otherCategoryId :: BS.ByteString
categoryId = BS.pack [0, 0, 0, 1]
otherCategoryId = BS.pack [0, 0, 0, 2]

tn :: BS.ByteString -> TokenName
tn = TokenName . toBuiltin

threadName, otherThreadName :: BS.ByteString
threadName = categoryId <> header
otherThreadName = otherCategoryId <> header

catalogueName, hubName, confirmedName :: TokenName
catalogueName = tn "MIDGARD_FRAUD_PROOF_CATALOGUE"
hubName = tn "MIDGARD_HUB_ORACLE"
confirmedName = tn "MIDGARD_CONFIRMED_STATE"

blockName :: BS.ByteString -> TokenName
blockName h = tn ("MBLC" <> h)

-- Datums ----------------------------------------------------------------------

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

someHash :: DatumHash
someHash = DatumHash (toBuiltin (bytes 32 0x5d))

none :: Data
none = Constr 1 []

root, otherRoot :: BS.ByteString
root = bytes 32 0x12
otherRoot = bytes 32 0x13

-- | The 24 hub oracle fields, with `state_queue` (4) set.
hubFields :: BS.ByteString -> [Data]
hubFields sq =
  fmap B [misc, misc, misc, misc, sq, misc, fraudHash, misc, misc, misc]
    <> replicate 11 (toData (scriptAddress misc))
    <> [B misc, B misc, toData (scriptAddress misc)]
  where
    misc = hash28 0x58

hubDatum :: BS.ByteString -> Data
hubDatum sq = Constr 0 (hubFields sq)

t0 :: Integer
t0 = 1_700_000_000_000

-- | A well-formed HeaderV1.
headerData :: Data
headerData =
  Constr 0 $
    replicate 9 (B (bytes 32 0x31))
      <> fmap I [1, 0, 1, 0, 1, 2, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
      <> [B (hash28 0x0a), B (hash28 0x0c), I 1]

-- | A StateQueueNode, without availability challenge or fraud marker.
nodeData :: Data
nodeData = Constr 0 [headerData, I t0, B (bytes 32 0xdc), none, none]

element :: Integer -> Data -> Data -> Data
element tag payload link = Constr 0 [Constr tag [payload], link]

-- | The first step's datum: the prover and no state.
stepDatum :: PubKeyHash -> Data
stepDatum (PubKeyHash p) = Constr 0 [B (fromBuiltin p), none]

-- Inputs and outputs ----------------------------------------------------------

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (toBuiltin (bytes 32 w)))

unrelatedRef, catalogueRef, hubRef, blockRef, lateHubRef, spentRef, otherSpentRef :: TxOutRef
unrelatedRef = refAt 0x00 0
catalogueRef = refAt 0x01 0
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0
lateHubRef = refAt 0xf0 1
spentRef = refAt 0x07 0
otherSpentRef = refAt 0x08 2

out :: Address -> [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxOut
out address assets d = TxOut address (value 2_000_000 assets) d Nothing

catalogueOut :: [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxOut
catalogueOut = out (scriptAddress (hash28 0x2c))

catalogueIn :: TxInInfo
catalogueIn = TxInInfo catalogueRef (catalogueOut [(catalogueCs, catalogueName, 1)] (inline (B root)))

hubOut :: Data -> TxOut
hubOut d = out (scriptAddress hubHash) [(hubCs, hubName, 1)] (inline d)

hubIn :: TxInInfo
hubIn = TxInInfo hubRef (hubOut (hubDatum sqHash))

blockOut :: [(CurrencySymbol, TokenName, Integer)] -> Data -> TxOut
blockOut assets d = out (scriptAddress sqHash) assets (inline d)

blockIn :: TxInInfo
blockIn = TxInInfo blockRef (blockOut [(sqCs, blockName header, 1)] (element 1 nodeData none))

unrelatedIn :: TxInInfo
unrelatedIn = TxInInfo unrelatedRef (out wallet [] NoOutputDatum)

walletOut :: TxOut
walletOut = out wallet [] NoOutputDatum

stepOutAt :: Address -> [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxOut
stepOutAt = out

stepOut :: TxOut
stepOut = stepOutAt (scriptAddress categoryHash) [(ownCs, tn threadName, 1)] (inline (stepDatum prover))

-- | A thread UTxO at a step script, holding a token of the policy.
threadIn :: TxOutRef -> BS.ByteString -> TxInInfo
threadIn ref n = TxInInfo ref (stepOutAt (scriptAddress categoryHash) [(ownCs, tn n, 1)] (inline (stepDatum prover)))

-- Redeemers -------------------------------------------------------------------

data Init = Init
  { outputIndex :: Integer
  , idBytes :: BS.ByteString
  , category :: BS.ByteString
  , proof :: Data
  , catalogueIndex :: Integer
  , hubIndex :: Integer
  , blockIndex :: Integer
  }

baseInit :: Init
baseInit = Init 0 categoryId categoryHash (List []) 0 1 2

initData :: Init -> Data
initData i =
  Constr 0 [I i.outputIndex, B i.idBytes, B i.category, i.proof, I i.catalogueIndex, I i.hubIndex, I i.blockIndex]

-- | A proof with one branch step.
branchProof :: Data
branchProof = List [Constr 0 [I 0, B (bytes 128 0x0b)]]

cbor :: BS.ByteString -> BS.ByteString
cbor b = fromBuiltin (Builtins.serialiseData (dataToBuiltinData (B b)))

-- | The phas withdrawal's redeemer: root, CBOR of key and value, proof.
membership :: BS.ByteString -> BS.ByteString -> BS.ByteString -> Data -> Data
membership r k v p = List [B r, B (cbor k), B (cbor v), p]

baseMembership :: Data
baseMembership = membership root categoryId categoryHash (List [])

success, cancellation :: BS.ByteString -> Data
success n = Constr 1 [B n]
cancellation n = Constr 2 [B n]

-- | A step script's `Cancel { input_index, computation_thread_mint_redeemer_index }`.
stepCancel :: Integer -> Integer -> Data
stepCancel i j = Constr 0 [I i, I j]

-- Transactions ----------------------------------------------------------------

type Minted = [(CurrencySymbol, TokenName, Integer)]

setRedeemer :: ScriptPurpose -> Data -> Tx -> Tx
setRedeemer purpose d tx = tx {redeemers = (purpose, d) : filter ((/= purpose) . fst) tx.redeemers}

dropRedeemer :: ScriptPurpose -> Tx -> Tx
dropRedeemer purpose tx = tx {redeemers = filter ((/= purpose) . fst) tx.redeemers}

withInit :: Init -> Tx -> Tx
withInit i = setRedeemer (Minting ownCs) (initData i)

withMembership :: Data -> Tx -> Tx
withMembership = setRedeemer (Rewarding phasCredential)

initTx :: Tx
initTx =
  emptyTx
    { referenceInputs = [catalogueIn, hubIn, blockIn]
    , outputs = [stepOut]
    , mint = [(ownCs, tn threadName, 1)]
    , signatories = [prover]
    , withdrawals = [(phasCredential, 0)]
    , redeemers = [(Minting ownCs, initData baseInit), (Rewarding phasCredential, baseMembership)]
    }

withRefs :: [TxInInfo] -> Tx -> Tx
withRefs refs tx = tx {referenceInputs = refs}

-- | The catalogue, the hub or the block replaced by another reference input.
withCatalogue, withHub, withBlock :: TxInInfo -> Tx
withCatalogue c = withRefs [c, hubIn, blockIn] initTx
withHub h = withRefs [catalogueIn, h, blockIn] initTx
withBlock b = withRefs [catalogueIn, hubIn, b] initTx

withStepOut :: TxOut -> Tx
withStepOut o = initTx {outputs = [o]}

withStepDatum :: Data -> Tx
withStepDatum d = withStepOut (stepOutAt (scriptAddress categoryHash) [(ownCs, tn threadName, 1)] (inline d))

-- | A transaction burning or minting under the policy, with its redeemer.
burnTx :: Data -> Minted -> Tx
burnTx r minted = emptyTx {mint = minted, redeemers = [(Minting ownCs, r)]}

-- | The thread token burned and the fraud proof token minted, with the fraud
-- proof policy's redeemer.
successTx :: CurrencySymbol -> Data -> Tx
successTx proofCs r =
  (burnTx r [(ownCs, tn threadName, -1), (proofCs, tn threadName, 1)])
    { redeemers = [(Minting ownCs, r), (Minting proofCs, Constr 0 [B threadName, I 0])]
    }

-- | Two thread UTxOs holding a token of the same name are spent as `Cancel`;
-- one token is burned and the other paid to a wallet.
twinThreadsTx :: Data -> Minted -> Tx
twinThreadsTx r minted =
  (burnTx r minted)
    { inputs = [threadIn spentRef threadName, threadIn otherSpentRef threadName]
    , outputs = [out wallet [(ownCs, tn threadName, 1)] NoOutputDatum]
    , signatories = [prover]
    , redeemers = [(Minting ownCs, r), (Spending spentRef, stepCancel 0 2), (Spending otherSpentRef, stepCancel 1 2)]
    }

-- | A category id over 64 bytes, and an Init for it whose phas key is given.
longId :: BS.ByteString
longId = bytes 65 0x07

longIdInit :: BS.ByteString -> Tx
longIdInit key =
  withMembership (List [B root, B key, B (cbor categoryHash), List []])
    . withInit baseInit {idBytes = longId}
    $ initTx
      { outputs = [stepOutAt (scriptAddress categoryHash) [(ownCs, tn (longId <> header), 1)] (inline (stepDatum prover))]
      , mint = [(ownCs, tn (longId <> header), 1)]
      }

-- Cases -----------------------------------------------------------------------

threadParams :: [Data]
threadParams = [B catalogueHash, B hubHash]

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx = Case label threadParams (mintingContext tx ownCs) verdict

initCases :: [Case]
initCases =
  [ mintCase "Init opens a thread" Accept initTx
  , mintCase
      "Init among unrelated inputs, outputs, signers and redeemers"
      Accept
      ( withMembership (membership root categoryId categoryHash branchProof)
          . withInit baseInit {outputIndex = 1, catalogueIndex = 1, hubIndex = 3, blockIndex = 2, proof = branchProof}
          $ initTx
            { inputs = [TxInInfo spentRef (out (scriptAddress otherPolicyHash) [] (inline (I 0)))]
            , referenceInputs = [unrelatedIn, catalogueIn, blockIn, TxInInfo lateHubRef (hubOut (hubDatum sqHash))]
            , outputs = [walletOut, stepOut, walletOut]
            , signatories = [otherKey, prover]
            , withdrawals = [(otherWithdrawCredential, 0), (phasCredential, 0)]
            , redeemers =
                [ (Spending spentRef, Constr 1 [I 0])
                , (Minting ownCs, initData baseInit)
                , (Rewarding otherWithdrawCredential, membership otherRoot otherCategoryId otherCategoryHash (List []))
                , (Rewarding phasCredential, baseMembership)
                ]
            }
      )
  , mintCase
      "Init with an empty category id"
      Accept
      ( withMembership (membership root "" categoryHash (List []))
          . withInit baseInit {idBytes = ""}
          $ initTx {outputs = [stepOutAt (scriptAddress categoryHash) [(ownCs, tn header, 1)] (inline (stepDatum prover))], mint = [(ownCs, tn header, 1)]}
      )
  , mintCase
      "Init by any key that signs as the prover"
      Accept
      (initTx {outputs = [stepOutAt (scriptAddress categoryHash) [(ownCs, tn threadName, 1)] (inline (stepDatum otherKey))], signatories = [otherKey]})
  , mintCase
      "Init with a fifth element in the phas redeemer"
      Accept
      (withMembership (List [B root, B (cbor categoryId), B (cbor categoryHash), List [], I 9]) initTx)
  , mintCase
      "Init with a staked first step address"
      Accept
      ( withStepOut
          ( stepOutAt
              (Address (scriptCredential categoryHash) (Just (StakingHash (PubKeyCredential otherKey))))
              [(ownCs, tn threadName, 1)]
              (inline (stepDatum prover))
          )
      )
  , -- The thread token is not unique: a second Init for the same block and
    -- category succeeds while a token of that name exists.
    mintCase
      "Init while a same-named token is referenced"
      Accept
      (withRefs [catalogueIn, hubIn, blockIn, TxInInfo lateHubRef (stepOutAt (scriptAddress categoryHash) [(ownCs, tn threadName, 1)] (inline (stepDatum prover)))] initTx)
  , mintCase
      "Init while a same-named token is spent and paid on"
      Accept
      ( initTx
          { inputs = [TxInInfo spentRef (out wallet [(ownCs, tn threadName, 1)] NoOutputDatum)]
          , outputs = [stepOut, out wallet [(ownCs, tn threadName, 1)] NoOutputDatum]
          }
      )
  , -- A key over 64 bytes takes the chunked CBOR encoding. Its id makes a
    -- 93-byte token name, which the ledger refuses and neither script checks;
    -- the pair of cases shows the port's encoding is the builtin's.
    mintCase "Init with a 65-byte category id (a token name the ledger refuses)" Accept (longIdInit (cbor longId))
  , mintCase "a 65-byte category id under a definite-length key" Reject (longIdInit (BS.pack [0x58, 65] <> longId))
  , -- 1. The catalogue.
    mintCase "the catalogue token is of another policy" Reject (withCatalogue (TxInInfo catalogueRef (catalogueOut [(otherPolicyCs, catalogueName, 1)] (inline (B root)))))
  , mintCase "the catalogue token has another name" Reject (withCatalogue (TxInInfo catalogueRef (catalogueOut [(catalogueCs, hubName, 1)] (inline (B root)))))
  , mintCase "the catalogue holds two tokens" Reject (withCatalogue (TxInInfo catalogueRef (catalogueOut [(catalogueCs, catalogueName, 2)] (inline (B root)))))
  , mintCase
      "the catalogue holds another asset too"
      Reject
      (withCatalogue (TxInInfo catalogueRef (catalogueOut [(catalogueCs, catalogueName, 1), (otherPolicyCs, tn "x", 1)] (inline (B root)))))
  , mintCase "the catalogue holds only Ada" Reject (withCatalogue (TxInInfo catalogueRef (catalogueOut [] (inline (B root)))))
  , mintCase "the catalogue datum is a hash" Reject (withCatalogue (TxInInfo catalogueRef (catalogueOut [(catalogueCs, catalogueName, 1)] (OutputDatumHash someHash))))
  , mintCase "the catalogue datum is not bytes" Reject (withCatalogue (TxInInfo catalogueRef (catalogueOut [(catalogueCs, catalogueName, 1)] (inline (List [B root])))))
  , mintCase "the catalogue index names the hub" Reject (withInit baseInit {catalogueIndex = 1} initTx)
  , mintCase "the catalogue index is negative" Reject (withInit baseInit {catalogueIndex = -1} initTx)
  , mintCase "the catalogue index is past the end" Reject (withInit baseInit {catalogueIndex = 3} initTx)
  , -- 2. The category's membership.
    mintCase "no phas withdrawal" Reject (dropRedeemer (Rewarding phasCredential) initTx {withdrawals = []})
  , mintCase
      "the membership is under another withdrawal script"
      Reject
      ( initTx
          { withdrawals = [(otherWithdrawCredential, 0)]
          , redeemers = [(Minting ownCs, initData baseInit), (Rewarding otherWithdrawCredential, baseMembership)]
          }
      )
  , mintCase
      "the membership is under a key credential of the phas hash"
      (ProvenRedundant "L17: a key credential's withdrawal has no redeemer")
      ( initTx
          { withdrawals = [(PubKeyCredential (PubKeyHash (toBuiltin phasHash)), 0)]
          , redeemers = [(Minting ownCs, initData baseInit), (Rewarding (PubKeyCredential (PubKeyHash (toBuiltin phasHash))), baseMembership)]
          }
      )
  , mintCase "the membership is under another root" Reject (withMembership (membership otherRoot categoryId categoryHash (List [])) initTx)
  , mintCase "the membership is of another category id" Reject (withMembership (membership root otherCategoryId categoryHash (List [])) initTx)
  , mintCase "the membership is of another category" Reject (withMembership (membership root categoryId otherCategoryHash (List [])) initTx)
  , mintCase
      "the membership key is not CBOR"
      Reject
      (withMembership (List [B root, B categoryId, B (cbor categoryHash), List []]) initTx)
  , mintCase
      "the membership value is not CBOR"
      Reject
      (withMembership (List [B root, B (cbor categoryId), B categoryHash, List []]) initTx)
  , mintCase "the membership has another proof" Reject (withMembership (membership root categoryId categoryHash branchProof) initTx)
  , mintCase
      "the membership has three elements"
      Reject
      (withMembership (List [B root, B (cbor categoryId), B (cbor categoryHash)]) initTx)
  , mintCase
      "the first step is not the proven category"
      Reject
      ( withMembership (membership root categoryId otherCategoryHash (List []))
          . withInit baseInit {category = otherCategoryHash}
          $ initTx
      )
  , -- 3. The hub oracle.
    mintCase "the hub is not at the hub script" Reject (withHub (TxInInfo hubRef (out (scriptAddress otherPolicyHash) [(hubCs, hubName, 1)] (inline (hubDatum sqHash)))))
  , mintCase "the hub is at a key" Reject (withHub (TxInInfo hubRef (out wallet [(hubCs, hubName, 1)] (inline (hubDatum sqHash)))))
  , mintCase "the hub token is of another policy" Reject (withHub (TxInInfo hubRef (out (scriptAddress hubHash) [(otherPolicyCs, hubName, 1)] (inline (hubDatum sqHash)))))
  , mintCase "the hub token has another name" Reject (withHub (TxInInfo hubRef (out (scriptAddress hubHash) [(hubCs, catalogueName, 1)] (inline (hubDatum sqHash)))))
  , mintCase "the hub datum is a hash" Reject (withHub (TxInInfo hubRef (out (scriptAddress hubHash) [(hubCs, hubName, 1)] (OutputDatumHash someHash))))
  , mintCase "the hub names another state queue" Reject (withHub (TxInInfo hubRef (hubOut (hubDatum otherSqHash))))
  , mintCase "the hub index is negative" Reject (withInit baseInit {hubIndex = -1} initTx)
  , mintCase "the hub index is past the end" Reject (withInit baseInit {hubIndex = 3} initTx)
  , mintCase "the hub holds two tokens" Reject (withHub (TxInInfo hubRef (out (scriptAddress hubHash) [(hubCs, hubName, 2)] (inline (hubDatum sqHash)))))
  , mintCase
      "the hub holds another asset too"
      Reject
      (withHub (TxInInfo hubRef (out (scriptAddress hubHash) [(hubCs, hubName, 1), (otherPolicyCs, tn "x", 1)] (inline (hubDatum sqHash)))))
  , -- 4. The disputed block.
    mintCase "the block token is of another policy" Reject (withBlock (TxInInfo blockRef (blockOut [(otherSqCs, blockName header, 1)] (element 1 nodeData none))))
  , mintCase "the block is the confirmed state" Reject (withBlock (TxInInfo blockRef (blockOut [(sqCs, confirmedName, 1)] (element 0 nodeData none))))
  , mintCase "the block name lacks the prefix" Reject (withBlock (TxInInfo blockRef (blockOut [(sqCs, tn ("MBLD" <> header), 1)] (element 1 nodeData none))))
  , mintCase "the block holds two tokens" Reject (withBlock (TxInInfo blockRef (blockOut [(sqCs, blockName header, 2)] (element 1 nodeData none))))
  , mintCase
      "the block holds another asset too"
      Reject
      (withBlock (TxInInfo blockRef (blockOut [(sqCs, blockName header, 1), (otherPolicyCs, tn "x", 1)] (element 1 nodeData none))))
  , mintCase "the block datum is a hash" Reject (withBlock (TxInInfo blockRef (out (scriptAddress sqHash) [(sqCs, blockName header, 1)] (OutputDatumHash someHash))))
  , mintCase "the block is another block" Reject (withBlock (TxInInfo blockRef (blockOut [(sqCs, blockName otherHeader, 1)] (element 1 nodeData none))))
  , mintCase "the block index is negative" Reject (withInit baseInit {blockIndex = -1} initTx)
  , mintCase "the block index is past the end" Reject (withInit baseInit {blockIndex = 3} initTx)
  , -- 5 to 8. The first step output.
    mintCase "the output index names another output" Reject (withInit baseInit {outputIndex = 1} initTx {outputs = [stepOut, walletOut]})
  , mintCase "the output index is negative" Reject (withInit baseInit {outputIndex = -1} initTx)
  , mintCase "the output index is past the end" Reject (withInit baseInit {outputIndex = 1} initTx)
  , mintCase "the first step is at a key" Reject (withStepOut (stepOutAt wallet [(ownCs, tn threadName, 1)] (inline (stepDatum prover))))
  , mintCase "the first step is at another script" Reject (withStepOut (stepOutAt (scriptAddress otherCategoryHash) [(ownCs, tn threadName, 1)] (inline (stepDatum prover))))
  , mintCase "the first step datum is a hash" Reject (withStepOut (stepOutAt (scriptAddress categoryHash) [(ownCs, tn threadName, 1)] (OutputDatumHash someHash)))
  , mintCase "the first step has no datum" Reject (withStepOut (stepOutAt (scriptAddress categoryHash) [(ownCs, tn threadName, 1)] NoOutputDatum))
  , mintCase
      "the first step has a reference script"
      Reject
      (withStepOut (TxOut (scriptAddress categoryHash) (value 2_000_000 [(ownCs, tn threadName, 1)]) (inline (stepDatum prover)) (Just (ScriptHash (toBuiltin otherPolicyHash)))))
  , mintCase
      "the first step holds another asset too"
      Reject
      (withStepOut (stepOutAt (scriptAddress categoryHash) [(ownCs, tn threadName, 1), (otherPolicyCs, tn "x", 1)] (inline (stepDatum prover))))
  , mintCase
      "the first step holds no thread token"
      Reject
      (withStepOut (stepOutAt (scriptAddress categoryHash) [] (inline (stepDatum prover))))
  , mintCase
      "two tokens of the name are minted into the first step"
      Reject
      ( initTx
          { outputs = [stepOutAt (scriptAddress categoryHash) [(ownCs, tn threadName, 2)] (inline (stepDatum prover))]
          , mint = [(ownCs, tn threadName, 2)]
          }
      )
  , mintCase
      "the thread token names another category"
      Reject
      ( initTx
          { outputs = [stepOutAt (scriptAddress categoryHash) [(ownCs, tn otherThreadName, 1)] (inline (stepDatum prover))]
          , mint = [(ownCs, tn otherThreadName, 1)]
          }
      )
  , mintCase
      "the thread token names another block"
      Reject
      ( initTx
          { outputs = [stepOutAt (scriptAddress categoryHash) [(ownCs, tn (categoryId <> otherHeader), 1)] (inline (stepDatum prover))]
          , mint = [(ownCs, tn (categoryId <> otherHeader), 1)]
          }
      )
  , mintCase
      "the first step holds a token of another policy"
      Reject
      ( initTx
          { inputs = [TxInInfo spentRef (out wallet [(otherPolicyCs, tn threadName, 1)] NoOutputDatum)]
          , outputs = [stepOutAt (scriptAddress categoryHash) [(otherPolicyCs, tn threadName, 1)] (inline (stepDatum prover)), out wallet [(ownCs, tn threadName, 1)] NoOutputDatum]
          }
      )
  , mintCase "the first step carries a state" Reject (withStepDatum (Constr 0 [B (fromBuiltin (getPubKeyHash prover)), Constr 0 [I 1]]))
  , mintCase "the first step state is None with a field" Reject (withStepDatum (Constr 0 [B (fromBuiltin (getPubKeyHash prover)), Constr 1 [I 1]]))
  , mintCase "the first step datum has another constructor" Reject (withStepDatum (Constr 1 [B (fromBuiltin (getPubKeyHash prover)), none]))
  , mintCase "the first step datum has a third field" Reject (withStepDatum (Constr 0 [B (fromBuiltin (getPubKeyHash prover)), none, I 0]))
  , mintCase "the first step datum lacks its state" Reject (withStepDatum (Constr 0 [B (fromBuiltin (getPubKeyHash prover))]))
  , mintCase "the first step prover is not bytes" Reject (withStepDatum (Constr 0 [I 6, none]))
  , -- 9. The prover's signature.
    mintCase "the prover does not sign" Reject initTx {signatories = []}
  , mintCase "another key signs" Reject initTx {signatories = [otherKey]}
  , -- 10. The mint.
    mintCase
      "a second token of the policy is minted"
      Reject
      initTx {mint = [(ownCs, tn threadName, 1), (ownCs, tn otherThreadName, 1)], outputs = [stepOut, out wallet [(ownCs, tn otherThreadName, 1)] NoOutputDatum]}
  , mintCase
      "another policy is minted too"
      Reject
      (initTx {mint = [(ownCs, tn threadName, 1), (otherPolicyCs, tn "x", 1)], redeemers = (Minting otherPolicyCs, I 0) : initTx.redeemers})
  , mintCase
      "the mint is of another name than the output"
      Reject
      initTx
        { inputs = [TxInInfo spentRef (out wallet [(ownCs, tn threadName, 1)] NoOutputDatum)]
        , mint = [(ownCs, tn otherThreadName, 1)]
        , outputs = [stepOut, out wallet [(ownCs, tn otherThreadName, 1)] NoOutputDatum]
        }
  , mintCase "the token is burned, not minted" Reject initTx {mint = [(ownCs, tn threadName, -1)]}
  , -- Shapes Aiken refuses and the port does not read.
    mintCase
      "Init with an eighth field"
      (ShapeOnly "the seven fields are read and checked; an eighth reaches no check and no output, and no other script reads Init")
      (setRedeemer (Minting ownCs) (Constr 0 [I 0, B categoryId, B categoryHash, List [], I 0, I 1, I 2, I 9]) initTx)
  , mintCase
      "Init whose proof is not a list"
      (ShapeOnly "the proof is read only to require it equal to the phas redeemer's, on which phas decides the membership; its kind reaches no other check and no output")
      ( withMembership (membership root categoryId categoryHash (I 7))
          . withInit baseInit {proof = I 7}
          $ initTx
      )
  , mintCase
      "the hub datum has five fields"
      (ShapeOnly "only field 4, the state queue policy, is read and the block is checked under it; the rest of the hub datum decides nothing here and reaches no output")
      (withHub (TxInInfo hubRef (hubOut (Constr 0 (take 5 (hubFields sqHash))))))
  , mintCase
      "the hub datum has a field of another kind"
      (ShapeOnly "only field 4, the state queue policy, is read and the block is checked under it; the rest of the hub datum decides nothing here and reaches no output")
      (withHub (TxInInfo hubRef (hubOut (Constr 0 (take 10 (hubFields sqHash) <> [I 0] <> drop 11 (hubFields sqHash))))))
  , mintCase
      "the hub datum has another constructor"
      (ShapeOnly "only field 4, the state queue policy, is read and the block is checked under it; the hub datum's constructor decides nothing here and reaches no output")
      (withHub (TxInInfo hubRef (hubOut (Constr 1 (hubFields sqHash)))))
  , mintCase
      "the block node is not a StateQueueNode"
      (ShapeOnly "only the element's constructor (a node) and its NFT name, which gives the header hash, are read; the node's content decides nothing here and reaches no output")
      (withBlock (TxInInfo blockRef (blockOut [(sqCs, blockName header, 1)] (element 1 (I 0) none))))
  , mintCase
      "the block element's link is not an option"
      (ShapeOnly "only the element's constructor (a node) and its NFT name, which gives the header hash, are read; the link decides nothing here and reaches no output")
      (withBlock (TxInInfo blockRef (blockOut [(sqCs, blockName header, 1)] (element 1 nodeData (I 0)))))
  ]

successCases :: [Case]
successCases =
  [ mintCase "Success beside the fraud proof mint" Accept (successTx fraudCs (success threadName))
  , mintCase "Success beside a fraud proof policy sorting first" Accept (successTx lowFraudCs (success threadName))
  , mintCase "Success alone" Accept (burnTx (success threadName) [(ownCs, tn threadName, -1)])
  , -- Two same-named thread UTxOs spent at once, one token burned.
    mintCase "Success while a same-named token is paid on" Accept (twinThreadsTx (success threadName) [(ownCs, tn threadName, -1)])
  , mintCase "Success mints the token" Reject (burnTx (success threadName) [(ownCs, tn threadName, 1)])
  , mintCase "Success burns two" Reject (burnTx (success threadName) [(ownCs, tn threadName, -2)])
  , mintCase "Success burns another name" Reject (burnTx (success threadName) [(ownCs, tn otherThreadName, -1)])
  , mintCase "Success burns a second name too" Reject (burnTx (success threadName) [(ownCs, tn threadName, -1), (ownCs, tn otherThreadName, -1)])
  , mintCase "Success mints a second name" Reject (burnTx (success threadName) [(ownCs, tn threadName, -1), (ownCs, tn "unregistered", 1)])
  , mintCase
      "Success with a second field"
      (ShapeOnly "the name is read and checked; a second field reaches no check, and the fraud proof policy reads only the constructor")
      (successTx fraudCs (Constr 1 [B threadName, I 9]))
  ]

cancellationCases :: [Case]
cancellationCases =
  [ mintCase "BurnForCancellation burns the thread token" Accept (burnTx (cancellation threadName) [(ownCs, tn threadName, -1)])
  , mintCase
      "BurnForCancellation beside the cancelled step"
      Accept
      ( (burnTx (cancellation threadName) [(ownCs, tn threadName, -1)])
          { inputs = [unrelatedIn, threadIn spentRef threadName]
          , outputs = [walletOut]
          , signatories = [prover]
          , redeemers = [(Spending spentRef, stepCancel 1 1), (Minting ownCs, cancellation threadName)]
          }
      )
  , -- Two same-named thread UTxOs cancelled at once: one token is burned and
    -- the other leaves the step scripts.
    mintCase "BurnForCancellation while a same-named token is paid on" Accept (twinThreadsTx (cancellation threadName) [(ownCs, tn threadName, -1)])
  , mintCase
      "BurnForCancellation beside another policy"
      Reject
      ((burnTx (cancellation threadName) [(ownCs, tn threadName, -1), (otherPolicyCs, tn "extra", 1)]) {redeemers = [(Minting ownCs, cancellation threadName), (Minting otherPolicyCs, I 0)]})
  , mintCase "BurnForCancellation burns a second name" Reject (burnTx (cancellation threadName) [(ownCs, tn threadName, -1), (ownCs, tn otherThreadName, -1)])
  , mintCase "BurnForCancellation burns two" Reject (burnTx (cancellation threadName) [(ownCs, tn threadName, -2)])
  , mintCase "BurnForCancellation mints" Reject (burnTx (cancellation threadName) [(ownCs, tn threadName, 1)])
  , mintCase "BurnForCancellation burns another name" Reject (burnTx (cancellation threadName) [(ownCs, tn otherThreadName, -1)])
  , mintCase
      "BurnForCancellation with a second field"
      (ShapeOnly "the name is read and checked; a second field reaches no check, and the step scripts read only the constructor and the name")
      (burnTx (Constr 2 [B threadName, I 9]) [(ownCs, tn threadName, -1)])
  , mintCase "a fourth redeemer constructor" Reject (burnTx (Constr 3 [B threadName]) [(ownCs, tn threadName, -1)])
  , mintCase "a redeemer that is not a constructor" Reject (burnTx (I 1) [(ownCs, tn threadName, -1)])
  ]

-- | Purposes the validator sends to `else`.
otherPurposes :: [Case]
otherPurposes =
  [ Case "spending purpose" threadParams (spendingContext spendTx spentRef) Reject
  , Case "rewarding purpose" threadParams (rewardingContext rewardTx ownCredential) Reject
  , Case "certifying purpose" threadParams (certifyingContext certTx 0) Reject
  ]
  where
    ownCredential = scriptCredential ownHash
    r = cancellation threadName
    spendTx = emptyTx {inputs = [TxInInfo spentRef (out (scriptAddress ownHash) [] (inline (I 0)))], redeemers = [(Spending spentRef, r)]}
    rewardTx = emptyTx {withdrawals = [(ownCredential, 0)], redeemers = [(Rewarding ownCredential, r)]}
    cert = TxCertRegStaking ownCredential Nothing
    certTx = emptyTx {certs = [cert], redeemers = [(Certifying 0 cert, r)]}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "computation_thread"
    [ differentialPort ledger "computation_thread.mint.mint" (initCases <> successCases <> cancellationCases)
    , differentialPort ledger "computation_thread.mint.else" otherPurposes
    ]
