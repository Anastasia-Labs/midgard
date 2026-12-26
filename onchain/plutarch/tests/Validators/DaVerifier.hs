module Validators.DaVerifier (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.Maybe (fromMaybe)
import PlutusCore.Data (Data (..))
import PlutusLedgerApi.V3 (
  Address (Address),
  Credential (PubKeyCredential, ScriptCredential),
  CurrencySymbol (CurrencySymbol),
  Datum (Datum),
  OutputDatum (NoOutputDatum, OutputDatum, OutputDatumHash),
  PubKeyHash (PubKeyHash),
  ScriptHash (ScriptHash),
  ScriptPurpose (Certifying, Minting, Rewarding, Spending),
  TokenName (TokenName),
  TxCert (TxCertRegStaking),
  TxId (TxId),
  TxInInfo (TxInInfo),
  TxOut (..),
  TxOutRef (TxOutRef),
  dataToBuiltinData,
 )
import PlutusLedgerApi.V3 qualified as V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "da_verifier"
    [ testCase "every embedded signature verifies over its commitment" signaturesVerify
    , differentialPort ledger "da_verifier.committee.withdraw"
        committeeCases
    , differentialPort ledger "da_verifier.celestia.withdraw"
        celestiaCases
    , differentialPort ledger "da_verifier.committee.else" $
        otherPurposes committeeParameters [signedFirst "base" [0, 1]] (withdrawTx standardRefs [signedFirst "base" [0, 1]])
    , let valid = celestiaEntry h0 celestiaCommitment
       in differentialPort ledger "da_verifier.celestia.else" $
            otherPurposes [B authority] [valid] ((withdrawTx [] [valid]) {signatories = [PubKeyHash (builtin authority)]})
    ]

-- * Bytes and hashes

bytes :: Int -> Integer -> ByteString
bytes n b = BS.replicate n (fromIntegral b)

builtin :: ByteString -> Builtins.BuiltinByteString
builtin = Builtins.toBuiltin

blake2b256 :: ByteString -> ByteString
blake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . builtin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

-- | @commitment_hash_v1@.
commitmentHash :: Data -> ByteString
commitmentHash = blake2b256 . serialised

-- | @attestation_message_v1@.
attestationMessage :: Data -> ByteString
attestationMessage c = blake2b256 ("MidgardDaAvailabilityAttestationV1" <> serialised c)

hex :: ByteString -> ByteString
hex = either error id . Base16.decode

-- * Policies, parameters and the committee

daParamsPolicy, hubPolicy, poolPolicy, verifierHash :: ByteString
daParamsPolicy = bytes 28 0xbb
hubPolicy = bytes 28 0xaa
poolPolicy = bytes 28 0x99
verifierHash = bytes 28 0xde

verifier :: Credential
verifier = ScriptCredential (ScriptHash (builtin verifierHash))

chunkLength, trancheLength :: Integer
chunkLength = 4_096
trancheLength = 4_194_304

geometry :: Integer -> Data
geometry maxTranches = Constr 0 [I chunkLength, I trancheLength, I maxTranches]

-- | @ParametersV1@: floor 5 ADA and bond 100 ADA, so a pool backs the bond from 105 ADA.
availabilityParameters :: Data
availabilityParameters =
  Constr
    0
    [ geometry 16
    , I 100_000_000
    , I 20_000_000_000
    , I 1
    , I 1
    , I 1
    , I 1
    , I 1
    , I 25_000_000
    , I 1_000_000
    , I 5_000_000
    , I 27_000_000
    ]

committeeParameters :: [Data]
committeeParameters = [B daParamsPolicy, B hubPolicy, B poolPolicy, availabilityParameters]

{- | Ed25519 keys whose 32-byte seeds are bytes 0x01, 0x02, 0x03 (the
committee, in this order) and 0x04 (a key outside the committee). Public keys
and every signature in 'signatureTable' were made with Python's
@cryptography@ package (@Ed25519PrivateKey.from_private_bytes(seed).sign@)
over 'attestationMessage' of the commitment of the same name, the CBOR of the
commitment written by a small encoder of Plutus Data that reproduces the
signatures of @validators/da-verifier.ak@'s own sample witnesses. The test
"every embedded signature verifies over its commitment" checks every one
against the commitment built here.
-}
publicKeys :: [ByteString]
publicKeys =
  hex
    <$> [ "8a88e3dd7409f195fd52db2d3cba5d72ca6709bf1d94121bf3748801b40f6f5c"
        , "8139770ea87d175f56a35466c34c7ecccb8d8a91b4ee37a25df60f5b8fc9b394"
        , "ed4928c628d1c2c6eae90338905995612959273a5c63f93636c14614ac8737d1"
        , "ca93ac1705187071d67b83c7ff0efe8108e8ec4530575d7726879333dbdabe7c"
        ]

committee :: ByteString
committee = mconcat (take 3 publicKeys)

-- * Commitments

h0, h1, h2, h9 :: ByteString
h0 = bytes 28 0x11
h1 = bytes 28 0x12
h2 = bytes 28 0x13
h9 = bytes 28 0x19

descriptorFields :: Integer -> Integer -> Integer -> Integer -> [Data]
descriptorFields index offset len chunks =
  [I index, I offset, I len, I chunks, B (bytes 32 0xac), B (bytes 32 0xab)]

descriptor :: Integer -> Integer -> Integer -> Integer -> Data
descriptor index offset len chunks = Constr 0 (descriptorFields index offset len chunks)

-- | The canonical descriptors of a payload.
canonical :: Integer -> [Data]
canonical payload = go 0 0
  where
    go index offset
      | offset >= payload = []
      | otherwise =
          let len = min (payload - offset) trancheLength
           in descriptor index offset len ((len + chunkLength - 1) `div` chunkLength)
                : go (index + 1) (offset + len)

data Spec = Spec
  { sVersion :: Integer
  , sDeployment :: ByteString
  , sHeader :: ByteString
  , sPayload :: Integer
  , sGeometry :: Data
  , sDescriptors :: Maybe [Data]
  }

standard :: Spec
standard = Spec 1 hubPolicy h0 1 (geometry 16) Nothing

commitmentFields :: Spec -> [Data]
commitmentFields s =
  [ I s.sVersion
  , B s.sDeployment
  , B s.sHeader
  , I s.sPayload
  , s.sGeometry
  , List (fromMaybe (canonical s.sPayload) s.sDescriptors)
  ]

build :: Spec -> Data
build = Constr 0 . commitmentFields

mib64 :: Integer
mib64 = 64 * 1024 * 1024

-- | Every signed commitment, by the name 'signatureTable' uses.
commitments :: [(String, Data)]
commitments =
  [ ("base", build standard)
  , ("multi", build standard {sPayload = trancheLength + 5_000})
  , ("cont1", build standard {sHeader = h1, sPayload = 12_288})
  , ("cont2", build standard {sHeader = h2, sPayload = 2 * trancheLength + 1})
  , ("max", build standard {sPayload = mib64})
  , ("wrongDep", build standard {sDeployment = daParamsPolicy})
  , ("hdrMismatch", build standard {sHeader = h9})
  , ("version2", build standard {sVersion = 2})
  , ("dep27", build standard {sDeployment = bytes 27 0xaa})
  , ("hdr32", build standard {sHeader = bytes 32 0x11})
  , ("payload0", build standard {sPayload = 0})
  , ("payloadOver", build standard {sPayload = mib64 + 1})
  , ("geom17", build standard {sGeometry = geometry 17})
  , ("descIndex", build standard {sDescriptors = Just [descriptor 1 0 1 1]})
  , ("descOffset", build standard {sDescriptors = Just [descriptor 0 1 1 1]})
  , ("descLength", build standard {sDescriptors = Just [descriptor 0 0 2 1]})
  , ("descChunks", build standard {sDescriptors = Just [descriptor 0 0 1 2]})
  , ("descCC31", build standard {sDescriptors = Just [Constr 0 (replaceAt 4 (B (bytes 31 0xac)) (descriptorFields 0 0 1 1))]})
  , ("descTA33", build standard {sDescriptors = Just [Constr 0 (replaceAt 5 (B (bytes 33 0xab)) (descriptorFields 0 0 1 1))]})
  , ("descExtra", build standard {sDescriptors = Just (canonical 1 <> [descriptor 1 1 0 0])})
  , ("descMissing", build standard {sPayload = trancheLength + 1, sDescriptors = Just [descriptor 0 0 trancheLength 1_024]})
  , ("descField7", build standard {sDescriptors = Just [Constr 0 (descriptorFields 0 0 1 1 <> [I 0])]})
  , ("descIdx1", build standard {sDescriptors = Just [Constr 1 (descriptorFields 0 0 1 1)]})
  , ("commField7", Constr 0 (commitmentFields standard <> [I 0]))
  , ("commIdx1", Constr 1 (commitmentFields standard))
  , ("geomField4", build standard {sGeometry = Constr 0 [I chunkLength, I trancheLength, I 16, I 0]})
  , ("geomIdx1", build standard {sGeometry = Constr 1 [I chunkLength, I trancheLength, I 16]})
  , ("contHdr27", build standard {sHeader = bytes 27 0x12, sPayload = 12_288})
  , ("contBad", build standard {sHeader = h1, sPayload = 12_288, sDescriptors = Just [descriptor 0 0 12_288 2]})
  , ("contDescField7", build standard {sHeader = h1, sPayload = 12_288, sDescriptors = Just [Constr 0 (descriptorFields 0 0 12_288 3 <> [I 0])]})
  ]

replaceAt :: Int -> a -> [a] -> [a]
replaceAt i x xs = take i xs <> [x] <> drop (i + 1) xs

commitment :: String -> Data
commitment name = fromMaybe (error ("no commitment named " <> name)) (lookup name commitments)

fieldsOf :: Data -> [Data]
fieldsOf = \case
  Constr _ fs -> fs
  _ -> error "not a Constr"

bytesOf :: Data -> ByteString
bytesOf = \case
  B b -> b
  _ -> error "not bytes"

headerOf :: Data -> ByteString
headerOf c = bytesOf (fieldsOf c !! 2)

-- | The signature of a commitment by key 0, 1, 2 (the committee) or 3 (outside it).
signature :: String -> Int -> ByteString
signature name key =
  hex (fromMaybe (error ("no signatures for " <> name)) (lookup name signatureTable) !! key)

-- | A packed witness: the signer index byte, then the 64-byte signature.
witness :: String -> Int -> ByteString
witness name key = BS.cons (fromIntegral key) (signature name key)

witnesses :: String -> [Int] -> ByteString
witnesses name = foldMap (witness name)

signaturesVerify :: IO ()
signaturesVerify =
  sequence_
    [ assertBool (name <> " signed by key " <> show key) $
        Builtins.verifyEd25519Signature
          (builtin (publicKeys !! key))
          (builtin (attestationMessage (commitment name)))
          (builtin (hex sig))
    | (name, sigs) <- signatureTable
    , (key, sig) <- zip [0 :: Int ..] sigs
    ]

-- * Redeemers

-- | @DaVerifierRedeemer@.
entry :: ByteString -> ByteString -> Data -> Data
entry header commitmentHash' proof = Constr 0 [B header, B commitmentHash', proof]

-- | @CommitteeDaProof@.
firstProof :: Data -> Integer -> Integer -> ByteString -> Data
firstProof c paramsIndex poolIndex ws = Constr 0 [c, I paramsIndex, I poolIndex, B ws]

-- | The first proof of a named commitment, with the standard reference input indices.
signedFirst :: String -> [Int] -> Data
signedFirst name keys = firstAt 0 1 name (witnesses name keys)

firstAt :: Integer -> Integer -> String -> ByteString -> Data
firstAt paramsIndex poolIndex name ws =
  let c = commitment name
   in entry (headerOf c) (commitmentHash c) (firstProof c paramsIndex poolIndex ws)

-- | @CommitteeContinuation@ of a named commitment.
continuation :: String -> ByteString -> Data
continuation name ws =
  let c = commitment name
      fs = fieldsOf c
   in entry (headerOf c) (commitmentHash c) (Constr 0 [fs !! 3, fs !! 5, B ws])

-- * Transactions

txIdOf :: Integer -> TxId
txIdOf b = TxId (builtin (bytes 32 b))

walletRef, lowRef, highRef, refA, refB :: TxOutRef
walletRef = TxOutRef (txIdOf 0x33) 0
lowRef = TxOutRef (txIdOf 0x05) 0
highRef = TxOutRef (txIdOf 0xf0) 0
refA = TxOutRef (txIdOf 0xa0) 0
refB = TxOutRef (txIdOf 0xa0) 1

wallet :: Address
wallet = Address (PubKeyCredential (PubKeyHash (builtin (bytes 28 0x77)))) Nothing

scriptAddress :: ByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash (builtin h))) Nothing

walletInput :: TxOutRef -> TxInInfo
walletInput ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

inline :: Data -> OutputDatum
inline = OutputDatum . Datum . dataToBuiltinData

-- | @DaParamsDatum@ with one owner.
paramsDatum :: ByteString -> Integer -> Data
paramsDatum keys threshold =
  Constr 0 [B keys, B (blake2b256 keys), I threshold, List [B (bytes 28 0x44)], I 1]

nft :: ByteString -> ByteString -> Integer -> [(CurrencySymbol, TokenName, Integer)]
nft policy name q = [(CurrencySymbol (builtin policy), TokenName (builtin name), q)]

paramsOutput :: Data -> TxOut
paramsOutput datum =
  TxOut
    (scriptAddress daParamsPolicy)
    (value 2_000_000 (nft daParamsPolicy "MIDGARD_DA_PARAMS" 1))
    (inline datum)
    Nothing

bonded :: Data
bonded = Constr 0 []

poolOutput :: Data -> Integer -> TxOut
poolOutput datum lovelace =
  TxOut
    (scriptAddress poolPolicy)
    (value lovelace (nft poolPolicy "MIDGARD_DA_BOND_POOL" 1))
    (inline datum)
    Nothing

-- | The DA params at reference index 0 and the pool at index 1.
standardRefs :: [TxInInfo]
standardRefs =
  [ TxInInfo refA (paramsOutput (paramsDatum committee 2))
  , TxInInfo refB (poolOutput bonded 105_000_000)
  ]

withParams :: TxOut -> [TxInInfo]
withParams out = [TxInInfo refA out, TxInInfo refB (poolOutput bonded 105_000_000)]

withPool :: TxOut -> [TxInInfo]
withPool out = [TxInInfo refA (paramsOutput (paramsDatum committee 2)), TxInInfo refB out]

withdrawTx :: [TxInInfo] -> [Data] -> Tx
withdrawTx refs entries =
  emptyTx
    { inputs = [walletInput walletRef]
    , referenceInputs = refs
    , withdrawals = [(verifier, 0)]
    , redeemers = [(Rewarding verifier, List entries)]
    }

-- * Committee cases

committeeCase :: String -> Expect -> [TxInInfo] -> [Data] -> Case
committeeCase = committeeCaseWith committeeParameters

committeeCaseWith :: [Data] -> String -> Expect -> [TxInInfo] -> [Data] -> Case
committeeCaseWith ps label verdict refs entries =
  Case
    { name = label
    , params = ps
    , scriptContext = rewardingContext (withdrawTx refs entries) verifier
    , expect = verdict
    }

-- | One proof of a named commitment signed by keys 0 and 1, threshold 2.
signedBy01 :: String -> Expect -> String -> Case
signedBy01 label verdict name = committeeCase label verdict standardRefs [signedFirst name [0, 1]]

base :: Data
base = commitment "base"

baseWith :: ByteString -> Data
baseWith ws = entry h0 (commitmentHash base) (firstProof base 0 1 ws)

committeeCases :: [Case]
committeeCases =
  [ signedBy01 "one proof signed by keys 0 and 1" Accept "base"
  , committeeCase
      "keys 0 and 2, pool and params among unrelated reference inputs"
      Accept
      [ walletRefInput lowRef
      , TxInInfo refA (poolOutput bonded 105_000_000)
      , TxInInfo refB (paramsOutput (paramsDatum committee 2))
      , walletRefInput highRef
      ]
      [firstAt 2 1 "base" (witnesses "base" [0, 2])]
  , committeeCase "all three keys sign a threshold of two" Accept standardRefs [signedFirst "base" [0, 1, 2]]
  , committeeCase
      "threshold zero accepts no witnesses"
      Accept
      (withParams (paramsOutput (paramsDatum committee 0)))
      [baseWith ""]
  , committeeCase
      "three proofs: two tranches first, then two continuations"
      Accept
      standardRefs
      [ signedFirst "multi" [0, 1]
      , continuation "cont1" (witnesses "cont1" [1, 2])
      , continuation "cont2" (witnesses "cont2" [0, 2])
      ]
  , signedBy01 "a 64 MiB payload in sixteen tranches" Accept "max"
  , committeeCase "a richer pool" Accept (withPool (poolOutput bonded 900_000_000)) [signedFirst "base" [0, 1]]
  , -- The proof list and the first proof.
    committeeCase "no proof" Reject standardRefs []
  , signedBy01 "deployment identity is not the hub oracle policy" Reject "wrongDep"
  , committeeCase
      "commitment header differs from the redeemer header"
      Reject
      standardRefs
      [ let c = commitment "hdrMismatch"
         in entry h0 (commitmentHash c) (firstProof c 0 1 (witnesses "hdrMismatch" [0, 1]))
      ]
  , signedBy01 "commitment version 2" Reject "version2"
  , committeeCaseWith
      [B daParamsPolicy, B (bytes 27 0xaa), B poolPolicy, availabilityParameters]
      "a 27-byte deployment identity equal to the hub parameter"
      (ProvenRedundant "the identity equals the hub_oracle_policy_id parameter, and a parameter's width is trusted (docs/cross-validator-facts.md, Trusted parameters)")
      standardRefs
      [signedFirst "dep27" [0, 1]]
  , signedBy01 "a 32-byte header hash" Reject "hdr32"
  , signedBy01 "an empty payload" Reject "payload0"
  , signedBy01 "a payload one byte over 64 MiB" Reject "payloadOver"
  , signedBy01 "geometry differs from the parameters" Reject "geom17"
  , signedBy01 "descriptor with tranche index 1" Reject "descIndex"
  , signedBy01 "descriptor starting at offset 1" Reject "descOffset"
  , signedBy01 "descriptor longer than the payload" Reject "descLength"
  , signedBy01 "descriptor with a wrong chunk count" Reject "descChunks"
  , signedBy01 "descriptor with a 31-byte chunk commitment" Reject "descCC31"
  , signedBy01 "descriptor with a 33-byte terminal accumulator" Reject "descTA33"
  , signedBy01 "an empty descriptor past the payload" Reject "descExtra"
  , signedBy01 "descriptors ending before the payload" Reject "descMissing"
  , signedBy01 "descriptor with a seventh field" Reject "descField7"
  , signedBy01 "descriptor with constructor index 1" Reject "descIdx1"
  , signedBy01 "commitment with a seventh field" Reject "commField7"
  , signedBy01 "commitment with constructor index 1" Reject "commIdx1"
  , signedBy01 "geometry with a fourth field" Reject "geomField4"
  , signedBy01 "geometry with constructor index 1" Reject "geomIdx1"
  , committeeCase
      "da_commitment is not the commitment hash"
      Reject
      standardRefs
      [entry h0 (bytes 32 0) (firstProof base 0 1 (witnesses "base" [0, 1]))]
  , -- Witnesses.
    committeeCase "one witness under a threshold of two" Reject standardRefs [baseWith (witnesses "base" [0])]
  , committeeCase "the same signer twice" Reject standardRefs [baseWith (witness "base" 0 <> witness "base" 0)]
  , committeeCase "signers in descending order" Reject standardRefs [baseWith (witnesses "base" [1, 0])]
  , committeeCase
      "a forged signature"
      Reject
      standardRefs
      [baseWith (witness "base" 0 <> BS.take 64 (witness "base" 1) <> "\x00")]
  , committeeCase
      "a signer index past the committee"
      Reject
      standardRefs
      [baseWith (witness "base" 0 <> BS.cons 3 (signature "base" 2))]
  , committeeCase
      "a key outside the committee signs as index 1"
      Reject
      standardRefs
      [baseWith (witness "base" 0 <> BS.cons 1 (signature "base" 3))]
  , committeeCase
      "witnesses over another commitment"
      Reject
      standardRefs
      [baseWith (witnesses "cont1" [0, 1])]
  , committeeCase
      "a second witness cut to 64 bytes"
      Reject
      (withParams (paramsOutput (paramsDatum committee 1)))
      [baseWith (witness "base" 0 <> BS.take 64 (witness "base" 1))]
  , committeeCase
      "a stray signer byte after two witnesses"
      Reject
      standardRefs
      [baseWith (witnesses "base" [0, 1] <> "\x02")]
  , committeeCase
      "a committee ending in a partial key"
      Reject
      (withParams (paramsOutput (paramsDatum (BS.take 69 committee) 2)))
      [baseWith (witnesses "base" [0, 2])]
  , -- The DA params reference input.
    committeeCase "params index -1" Reject standardRefs [firstAt (-1) 1 "base" (witnesses "base" [0, 1])]
  , committeeCase "params index names the pool" Reject standardRefs [firstAt 1 1 "base" (witnesses "base" [0, 1])]
  , committeeCase "params index past the end" Reject standardRefs [firstAt 2 1 "base" (witnesses "base" [0, 1])]
  , committeeCase
      "params at another script"
      (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
      (withParams (paramsOut {txOutAddress = scriptAddress poolPolicy}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params at a key address"
      (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
      (withParams (paramsOut {txOutAddress = wallet}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params holding two NFTs"
      Reject
      (withParams (paramsOut {txOutValue = value 2_000_000 (nft daParamsPolicy "MIDGARD_DA_PARAMS" 2)}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params without the NFT"
      Reject
      (withParams (paramsOut {txOutValue = adaValue 2_000_000}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params NFT under another name"
      Reject
      (withParams (paramsOut {txOutValue = value 2_000_000 (nft daParamsPolicy "MIDGARD_DA_PARAMT" 1)}))
      [signedFirst "base" [0, 1]]
  , Case
      { name = "params datum by hash"
      , params = committeeParameters
      , scriptContext =
          let d = paramsDatum committee 2
              h = V3.DatumHash (builtin (blake2b256 (serialised d)))
              refs = withParams (paramsOut {txOutDatum = OutputDatumHash h})
           in rewardingContext
                ((withdrawTx refs [signedFirst "base" [0, 1]]) {datums = [(h, Datum (dataToBuiltinData d))]})
                verifier
      , expect = Reject
      }
  , committeeCase
      "params carrying a reference script"
      (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
      (withParams (paramsOut {txOutReferenceScript = Just (ScriptHash (builtin (bytes 28 0x01)))}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params datum owner is an integer"
      (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
      (withParams (paramsOut {txOutDatum = inline (Constr 0 [B committee, B (blake2b256 committee), I 2, List [I 5], I 1])}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params datum signers hash is an integer"
      (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
      (withParams (paramsOut {txOutDatum = inline (Constr 0 [B committee, I 0, I 2, List [], I 1])}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params datum update threshold is bytes"
      (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
      (withParams (paramsOut {txOutDatum = inline (Constr 0 [B committee, B (blake2b256 committee), I 2, List [], B ""])}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params datum with a sixth field"
      (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
      (withParams (paramsOut {txOutDatum = inline (Constr 0 (fieldsOf (paramsDatum committee 2) <> [I 0]))}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "params datum with constructor index 1"
      (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
      (withParams (paramsOut {txOutDatum = inline (Constr 1 (fieldsOf (paramsDatum committee 2)))}))
      [signedFirst "base" [0, 1]]
  , -- The bond pool reference input.
    committeeCase
      "pool index -1 with the pool first"
      Reject
      [ TxInInfo refA (poolOutput bonded 105_000_000)
      , TxInInfo refB (paramsOutput (paramsDatum committee 2))
      ]
      [firstAt 1 (-1) "base" (witnesses "base" [0, 1])]
  , committeeCase
      "pool first, read at index 0"
      Accept
      [ TxInInfo refA (poolOutput bonded 105_000_000)
      , TxInInfo refB (paramsOutput (paramsDatum committee 2))
      ]
      [firstAt 1 0 "base" (witnesses "base" [0, 1])]
  , committeeCase
      "pool withdrawing"
      Reject
      (withPool (poolOutput (Constr 1 [I 999_999]) 105_000_000))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "pool one lovelace short of the bond"
      Reject
      (withPool (poolOutput bonded 104_999_999))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "pool Bonded with a field"
      (ProvenRedundant "S2: the pool NFT sits only at the pool script, with a datum that is exactly Bonded or Withdrawing{Int}")
      (withPool (poolOutput (Constr 0 [I 0]) 105_000_000))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "pool at another script"
      (ProvenRedundant "S2: the pool NFT sits only at the pool script, with a datum that is exactly Bonded or Withdrawing{Int}")
      (withPool ((poolOutput bonded 105_000_000) {txOutAddress = scriptAddress daParamsPolicy}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "pool without the NFT"
      Reject
      (withPool ((poolOutput bonded 105_000_000) {txOutValue = adaValue 105_000_000}))
      [signedFirst "base" [0, 1]]
  , committeeCase
      "pool without a datum"
      Reject
      (withPool ((poolOutput bonded 105_000_000) {txOutDatum = NoOutputDatum}))
      [signedFirst "base" [0, 1]]
  , -- Continuations.
    committeeCase
      "continuation da_commitment is not its hash"
      Reject
      standardRefs
      [ signedFirst "base" [0, 1]
      , let fs = fieldsOf (commitment "cont1")
         in entry h1 (bytes 32 0) (Constr 0 [fs !! 3, fs !! 5, B (witnesses "cont1" [0, 1])])
      ]
  , committeeCase
      "continuation with a 27-byte header"
      Reject
      standardRefs
      [signedFirst "base" [0, 1], continuation "contHdr27" (witnesses "contHdr27" [0, 1])]
  , committeeCase
      "continuation with a wrong chunk count"
      Reject
      standardRefs
      [signedFirst "base" [0, 1], continuation "contBad" (witnesses "contBad" [0, 1])]
  , committeeCase
      "continuation descriptor with a seventh field"
      Reject
      standardRefs
      [signedFirst "base" [0, 1], continuation "contDescField7" (witnesses "contDescField7" [0, 1])]
  , committeeCase
      "continuation with one witness"
      Reject
      standardRefs
      [signedFirst "base" [0, 1], continuation "cont1" (witnesses "cont1" [2])]
  , committeeCase
      "continuation carrying the first proof's witnesses"
      Reject
      standardRefs
      [signedFirst "base" [0, 1], continuation "cont1" (witnesses "base" [0, 1])]
  , committeeCase
      "an invalid continuation after a valid one"
      Reject
      standardRefs
      [ signedFirst "multi" [0, 1]
      , continuation "cont1" (witnesses "cont1" [0, 1])
      , continuation "contBad" (witnesses "contBad" [0])
      ]
  , -- Redeemer shape, kept exactly: the watchers decode it (PORT-STATE,
    -- "Shape checks kept").
    committeeCase
      "redeemer entry with a fourth field"
      Reject
      standardRefs
      [Constr 0 (fieldsOf (signedFirst "base" [0, 1]) <> [I 0])]
  , committeeCase
      "redeemer entry with two fields"
      Reject
      standardRefs
      [Constr 0 (take 2 (fieldsOf (signedFirst "base" [0, 1])))]
  , committeeCase
      "redeemer entry with constructor index 1"
      Reject
      standardRefs
      [Constr 1 (fieldsOf (signedFirst "base" [0, 1]))]
  , committeeCase
      "first proof with a fifth field"
      Reject
      standardRefs
      [entry h0 (commitmentHash base) (Constr 0 (fieldsOf (firstProof base 0 1 (witnesses "base" [0, 1])) <> [I 0]))]
  , committeeCase
      "first proof with three fields"
      Reject
      standardRefs
      [entry h0 (commitmentHash base) (Constr 0 (take 3 (fieldsOf (firstProof base 0 1 (witnesses "base" [0, 1])))))]
  , committeeCase
      "first proof with constructor index 1"
      Reject
      standardRefs
      [entry h0 (commitmentHash base) (Constr 1 (fieldsOf (firstProof base 0 1 (witnesses "base" [0, 1]))))]
  , committeeCase
      "continuation entry with a fourth field"
      Reject
      standardRefs
      [signedFirst "base" [0, 1], Constr 0 (fieldsOf (continuation "cont1" (witnesses "cont1" [0, 1])) <> [I 0])]
  , committeeCase
      "continuation entry with constructor index 1"
      Reject
      standardRefs
      [signedFirst "base" [0, 1], Constr 1 (fieldsOf (continuation "cont1" (witnesses "cont1" [0, 1])))]
  , committeeCase
      "continuation with a fourth field"
      Reject
      standardRefs
      [ signedFirst "base" [0, 1]
      , let fs = fieldsOf (commitment "cont1")
         in entry h1 (commitmentHash (commitment "cont1")) (Constr 0 [fs !! 3, fs !! 5, B (witnesses "cont1" [0, 1]), I 0])
      ]
  , committeeCase
      "continuation with two fields"
      Reject
      standardRefs
      [ signedFirst "base" [0, 1]
      , let fs = fieldsOf (commitment "cont1")
         in entry h1 (commitmentHash (commitment "cont1")) (Constr 0 [fs !! 3, fs !! 5])
      ]
  , committeeCase
      "continuation with constructor index 1"
      Reject
      standardRefs
      [ signedFirst "base" [0, 1]
      , let fs = fieldsOf (commitment "cont1")
         in entry h1 (commitmentHash (commitment "cont1")) (Constr 1 [fs !! 3, fs !! 5, B (witnesses "cont1" [0, 1])])
      ]
  ]
  where
    paramsOut = paramsOutput (paramsDatum committee 2)

walletRefInput :: TxOutRef -> TxInInfo
walletRefInput ref = TxInInfo ref (TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing)

-- * Purposes the validators do not handle

{- | An accepting withdrawal with, beside it, what another purpose needs of the
script (a mint under its hash, an input at its address, a certificate of its
credential) under the withdrawal's redeemer: the purpose alone differs.
-}
otherPurposes :: [Data] -> [Data] -> Tx -> [Case]
otherPurposes ps entries base' =
  [ Case
      { name = "minting purpose"
      , params = ps
      , scriptContext =
          mintingContext
            ( base'
                { mint = [(ownPolicy, TokenName "x", 1)]
                , redeemers = (Minting ownPolicy, List entries) : base'.redeemers
                }
            )
            ownPolicy
      , expect = Reject
      }
  , Case
      { name = "spending purpose"
      , params = ps
      , scriptContext =
          spendingContext
            ( base'
                { inputs = base'.inputs <> [TxInInfo spent (TxOut (scriptAddress verifierHash) (adaValue 2_000_000) (inline (I 0)) Nothing)]
                , redeemers = (Spending spent, List entries) : base'.redeemers
                }
            )
            spent
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = ps
      , scriptContext =
          let cert = TxCertRegStaking verifier Nothing
           in certifyingContext
                (base' {certs = [cert], redeemers = (Certifying 0 cert, List entries) : base'.redeemers})
                0
      , expect = Reject
      }
  ]
  where
    ownPolicy = CurrencySymbol (builtin verifierHash)
    spent = TxOutRef (txIdOf 0x66) 0

-- * Celestia cases

authority, otherSigner, lowSigner :: ByteString
authority = bytes 28 0xcc
otherSigner = bytes 28 0xdd
lowSigner = bytes 28 0x01

celestiaEntry :: ByteString -> ByteString -> Data
celestiaEntry header c = entry header c (I 0)

-- | Height 0x42, then a share commitment of 0xbb bytes.
celestiaCommitment :: ByteString
celestiaCommitment = bytes 7 0 <> "\x42" <> bytes 32 0xbb

celestiaCase :: String -> Expect -> [ByteString] -> [Data] -> Case
celestiaCase label verdict signers entries =
  Case
    { name = label
    , params = [B authority]
    , scriptContext =
        rewardingContext
          ((withdrawTx [] entries) {signatories = PubKeyHash . builtin <$> signers})
          verifier
    , expect = verdict
    }

celestiaCases :: [Case]
celestiaCases =
  [ celestiaCase "one proof signed by the authority" Accept [authority] [valid]
  , celestiaCase
      "three proofs, the authority among other signers"
      Accept
      [lowSigner, authority, otherSigner]
      [valid, celestiaEntry h1 celestiaCommitment, celestiaEntry h2 (bytes 7 0 <> "\x01" <> bytes 32 0)]
  , celestiaCase "height 1 with a zero share commitment" Accept [authority] [celestiaEntry h0 (bytes 7 0 <> "\x01" <> bytes 32 0)]
  , celestiaCase "height with only the top bit set" Accept [authority] [celestiaEntry h0 ("\x80" <> bytes 7 0 <> bytes 32 0xff)]
  , celestiaCase "no proof" Reject [authority] []
  , celestiaCase "the authority did not sign" Reject [] [valid]
  , celestiaCase "another key signed" Reject [otherSigner] [valid]
  , celestiaCase "a 27-byte header hash" Reject [authority] [celestiaEntry (bytes 27 0x11) celestiaCommitment]
  , celestiaCase "a 29-byte header hash" Reject [authority] [celestiaEntry (bytes 29 0x11) celestiaCommitment]
  , celestiaCase "a 39-byte commitment" Reject [authority] [celestiaEntry h0 (BS.take 39 celestiaCommitment)]
  , celestiaCase "a 41-byte commitment" Reject [authority] [celestiaEntry h0 (celestiaCommitment <> "\x00")]
  , celestiaCase "height zero" Reject [authority] [celestiaEntry h0 (bytes 8 0 <> bytes 32 0xbb)]
  , celestiaCase "height zero with a share commitment of 0xff bytes" Reject [authority] [celestiaEntry h0 (bytes 8 0 <> bytes 32 0xff)]
  , celestiaCase
      "the second proof has height zero"
      Reject
      [authority]
      [valid, celestiaEntry h1 (bytes 8 0 <> bytes 32 0xbb)]
  , celestiaCase
      "the last of three proofs has a 27-byte header"
      Reject
      [authority]
      [valid, valid, celestiaEntry (bytes 27 0x13) celestiaCommitment]
  , celestiaCase
      "entry with a fourth field"
      (ShapeOnly "an extra field is read by no script and reaches no output; the port reads the header hash and the commitment (fields 0 and 1) and checks both; the commit yield reads the same two by position; nothing decodes this redeemer from chain history under celestia-v1 (the watchers' commitment recovery is committee-v1 only)")
      [authority]
      [Constr 0 [B h0, B celestiaCommitment, I 0, I 0]]
  , celestiaCase
      "entry with constructor index 1"
      (ShapeOnly "the entry's constructor index is read by no script and reaches no output; the port reads the header hash and the commitment (fields 0 and 1) and checks both; the commit yield reads the same two by position; nothing decodes this redeemer from chain history under celestia-v1 (the watchers' commitment recovery is committee-v1 only)")
      [authority]
      [Constr 1 [B h0, B celestiaCommitment, I 0]]
  , celestiaCase
      "entry without its proof field"
      (ShapeOnly "the proof field is read by no script and reaches no output; the port reads the header hash and the commitment (fields 0 and 1) and checks both; the commit yield reads the same two by position; nothing decodes this redeemer from chain history under celestia-v1 (the watchers' commitment recovery is committee-v1 only)")
      [authority]
      [Constr 0 [B h0, B celestiaCommitment]]
  ]
  where
    valid = celestiaEntry h0 celestiaCommitment

-- * Signatures

-- | Signatures by keys 0, 1, 2 and 3 over 'attestationMessage' of each commitment; see 'publicKeys'.
signatureTable :: [(String, [ByteString])]
signatureTable =
  [ ( "base"
    , [ "3c2949cee06ffdc6e9559db83e8eba616ba92e41f8199b815557003e18fa90fea9d829e136ee3c362d110db06735c74adcaf9cb49cf2e79dd0d55d2c5968bb0c"
      , "67a6cf5b1d7389af4025b61a14f4349e65a450aa8115a709bfbbdb39fb0b279a45dd0a8b1e023bd85db81eff5620930b0bc6e6f6e73cf3cc66b12f1ca378db0c"
      , "6e93d1de73cfd0e3f70abe6f3d39acfd5e3b9d6ecf79bcb3ead5896d0eb2f7e26b2bab7299bb3b90128076dd63cde8d05503d7d35fa3e042c0f5c17635efb60f"
      , "55d89f0596b38e9811a4d26d65b0ed5e7142c223bce6eec8fea2f2d3c1954f15573431d424efc3f01546c3037605c9b26903cdde95e70ea7e769864a1d522f06"
      ]
    )
  , ( "multi"
    , [ "0a97b5eaade0a0b934fee6a2aa01b18664edeed6b487ea27224eff4a601ce63ec1c7eb7403fe5c21c37022d17965790bddf5028d13a916cf6b3c02684be6540e"
      , "06252f33ddb886ea25943c8177fd8b98592eba44658749a779f23648fc692aa2ac8a4eaa3ddc88d7dc2c5b6ca30f6627920e1678be8341c88b7940e86bcc5c07"
      , "acf29841a1dafb10d9b51205e8a6495e91c98cb3d703b702e70fc48d1542c85c894993afaf18c557e67f8a76437e3d3091ac982b6c61e8f97bb1a3bc8c070c0f"
      , "ae614bf57271596eb72fe09d26910f6b5d2ce07dbf3e9b582a47c0e0df350ceb74c4d7941e06fd61753629bfbb01ba56b5c7d3550083a934b78bb6f29f770f09"
      ]
    )
  , ( "cont1"
    , [ "3392cf4b8c0697aa539332f6d0f6dccddac232482fc41ef43d61e884e79b04a836aa5f322d4a404f63582b37e04f073b38b203396c6ee4ef611297dad13a7609"
      , "8a5d33ec54cb20cd60e9c6745658cbe55129097ed304823f7e4ab592f0899bd917b79ecd1026bb62c23d798bf1e1161d2efabbdd8e0eba0166aed9d54f28490c"
      , "ed77a21e31228c54b5f472f18f251daa0c4f8728de753b57b2d027b2b3c8af189b672e1d4c62714a182172238d06a4b3a0b0b3fe4f05267b23691c6cfeb9590f"
      , "fe1a94c927c22b766d2758f86a2dd8484483db7cb01a46a9d5b8b384a80f0190f8012e7a95abfc676b6af691e8aed053c829f37e81b059be60745101f642b30b"
      ]
    )
  , ( "cont2"
    , [ "3f6066f45fd6dcf5881b7e8d8eef0763539607525ce1ef3e711a89604cdbb1f5ef6e820dd51c34e885b77251d1784d43189fce6b8538f6bcc73d3973c226fd05"
      , "7528dff73306143f22f61458792dff5116861455647e4951d8080abda5d588d66520b0c5d6d7bd16f17ae1e0858c81336b02bb06530385a83614a3f2cef54900"
      , "af5436a96107117cf6c9fc6bb0729cd4b17c5db3aecf85605dfd8dc59e60a36812f7007fb7ffa29a8af1d42e68e6f6f1f32fac408875ada6db47a7493b12f70d"
      , "fcc458af38e859010f05fa5bacb2a05abdafc9e31d674487f93e7b4dbcfec53ad53ef46bd9b16a8a61ee96f58487ebd344d510a0e062a614ea24d1da0821cd05"
      ]
    )
  , ( "max"
    , [ "9918945b44495b1f021264ea8fab971d5e403baaa4037aeb5858fcee195b17e4de137749ee6b3afedbf8512acb053588b5ded16158123331cb6189fe5132140c"
      , "336c66f697d650e09b8d2b4e73d63beefe0f27b28e3fa7d2502aa63ad32d3b13b9c2a063205a9eb9bc6f728215075dea287ecaea20e8301919f681861f96e201"
      , "99e244367cccda0196758a43c3e5134c6c4819db42e53d797712692bfc46d57a43a54232450ce4052d7bb7260a2641264411bd44cb99ade9ca56890ff604ca04"
      , "ae93c2e2ac744f6f426868e28fe91425090de620db937e24ecf4fd236a3a4a15b3312ef03bbdbcd4f19c2625dfbcdb509f96afb9cabb1bb0c359167375615e0d"
      ]
    )
  , ( "wrongDep"
    , [ "27b926c33dfd436980cc4c500f4baf68977d170b2ff58152cd72f34f25106d175206097112416f970a8a4e12a6ba27809548e24b754bf087a4027f75568e7e0a"
      , "5ad66007ecd80edbc0ee69297f3c38691e6702a56a5c079d75ab97063fd796932d8b00f388ac2032fd93ba0a59691fb6d3a3c0966b669dbef5896898bbd61207"
      , "01a985aadfe748db2b542a24e1a0bb14bc570d6997f2db1cd4b47c43b09e21623ba0225abe79819a33c5a2a5254808c6d1c051b870691085c8ff0610c8925b00"
      , "01abd4e3f751c221d61b31b952255dfd2835c365cce0db3c6eac26f7183194a77668a3353386592384d2e2f4db29581b900bcd5a0e92001127af90818f025f0b"
      ]
    )
  , ( "hdrMismatch"
    , [ "a5535a70c793471b604e5ab46953728b4873686386512898b560ce48a88bee78df22ae0eed5c3f51a7b3800c7e3105353a0165048d5c5f6c9c0aaf6ef16d1103"
      , "491c1e31edc5bae202b4791d48092144fd6b3e01a8459aebfe5fc704ff11bf630c12b48529f01dc9d04bc79f0fbf7faf5e41a773b0d49bdc49b68304fc0b0d03"
      , "38f4266bc93d78304d8379823696ab501dd7d7c9fae2ace08e7ee7c84e4f40d20afcb66a3fff29cab4fef89d1afb26ff9d80ceba7ddfbb8b6c18734009168f02"
      , "60b1e35a04d3e984a47cb50027807cc261e4a8c3f219d2dc6fee1bdc7c9851dc7b4be1f994e3383ef73c2b7cb4ba6032c7dd6d2e2cc60cd05ce1c35e55536a02"
      ]
    )
  , ( "version2"
    , [ "0a75b764da8f0a3000291f9d2c404eb7aaff03fe7bf85bc4617b23e6b9b656d7e26de15bf7eb85ef39c45410d3f6dc349cd5c56da46d34e122e81794770cf409"
      , "b1bf0a8176988b053c3812e90c1255840b1ecb7885b303ff85591ae0ff6fd907db4b570a65e2bd72b684a029cdf13a1f4057be37c0064b6c1da7007526c20a0f"
      , "55e82379ccb93ed4abfc988e0cd1b5b3605f39727b7c6056d0e7fe6c77545463ca059610d19646f4947b1de28237d3166ac8ad3e163fda06746725da5dd46901"
      , "70ab57ad402498f015598f7fe53ac5fffbb254c1aa6295834e76d972aceed068e9186bbf15bada49c4fe37907ba45ed560dadabbb185a8538dd8a2f2d269a008"
      ]
    )
  , ( "dep27"
    , [ "074ebf5cca4762f76e4e4593640ee0025473fa49f4d9e943388cf9c155d93ca65debe4a41b33541e5e01134f8a573592b7628a199631765b4a9068fb09c6ad0a"
      , "7eb87e5d1ab7278d14f666414425885276fd8d0716c0b03141e9d597c1690a2a56c11e2fbb54030c81ad814b2e7e6463264fc75f91fdb791066de374f1aae900"
      , "0440e865045cb355d182f840d01f8cc4d79501ae3b6627b71dd435bb6dfbe50b1b70daf5d363bd6e92c3574f10bdbbe35946d6a5e2ac293d1639c9b65b582405"
      , "115cb5a14a808753deaf8ab23a921b1c41d81c3595b81e45ef7b58d12012047b9ac257d5ded3af8d324ed7ab7f81e681974873ea386cecf5f09de2f316edf00d"
      ]
    )
  , ( "hdr32"
    , [ "dfb8efe122f29d1bec01f2e26409dd0344124f7856f518d8a7d80a339e79fb27302526ca202ab7ac72e7e86afbc087429dfdfb7eb30347d1a352f3f185e3730e"
      , "6cc166db6db99a9e291dd27f05c02a5542728e6d26073dc47b61b302307c79fe32f870c7c4aa92362fe594e687bbb62c14b654a6c3605e2b8ed8e792110b7f0b"
      , "fa3169ae173833260780f764fac56bb359f77736fb7b119d234a5f6f37fee09d9afa7367f16c0e8a0cee7de2356b4ea0473e89355cc92ba6bd3f7ce9ec290407"
      , "0c2e1fc8fbef0ddfd5cc8e4621791dd35c95f96aa5909e39ea1af2d8ee02b6e2852fee1ac2bc4a11844dd97498678be75e17524b7f93211589b102f81a5bbd07"
      ]
    )
  , ( "payload0"
    , [ "d7be07c234e7131bfbc635554bb83b6aeccd3e3415cfff2e84512674f472d51c277c9504cb713e21d23502e037b0810ec5de410a84d3db8e2d490c0457b4b701"
      , "c2bb9511c004ce53a81fa836966ac91050784e0c2b9f342bf891756e2f3077ef98a579051587e4da04eb7d48e26773cac60746883a63ab9298b29af2975eee09"
      , "af0f084f01c26fa5ffc3a4c3d5dc313dbf66444298318134d48a1de83e461f7b807b3e27a55f35e471a2cdb7da9442131416a535598d7e2ba1700bcc38cffc0b"
      , "ba6be5af67b926a01c3a6c083573331177577b5de688bd489c1491e561e8625c3f22e285c6b2ca1fedf268a01bfe519b2b8dc6b2fddfa86554fdd91bab2bd70e"
      ]
    )
  , ( "payloadOver"
    , [ "f0a27ff35b2f964d3ed4143a223bea00ac1b7d377e6d3277be7248a100b05df243d8be3188f23afb66048b030c03b2f6701fb8e59c7eaca7151f109a19122500"
      , "c62a075fc4a7a6f4b89266e551bb3517663423f3eb4ed19411ec6c6f9fedda8c3da2a0485e3f99745d18649ed018c1bd40603c02a9444f48d943cef640574602"
      , "c208cdff5af2831605c05dce3dd6e01c164029d714c2ef49fe4e45ed15ccc11134bbb93e1442595994e98378413b0ba0a150b97192f79fdb2b8d44e6badf0d08"
      , "e8aa97486f6e67425d422ddb0d93d2b9a744981c499864a8b53458055a14a260ac25c6a9b6dec5b5c4321b41f52814e5f810fb75934f0ffc60e7d09d6605c408"
      ]
    )
  , ( "geom17"
    , [ "4eed1d7ff769a3114d402a28c39ffcd2bb9d9bf3be6e1caed50229231ccef0d12e720008943bfee056bb9760b7cbfd5a89cd208eb19b29593255a9dd3596df03"
      , "8b7a732a9dadf828af55f6dcc91d9b7c50aa74e7b3e0bda124b0a0ecbfbb67532bc05ecb0964ba720a5c9f199d4588d05da56328a7330131e2257b3e337adf03"
      , "a1f0a362ca9a2660d69e6bcf75485bcbdb2c4e92278fac521845027fcf38257b4c641d6ea6de2ef34fc806c286734853db6115c03e1a101df18041bde63af10d"
      , "31650a7313b1741c3fe2181d7e5b19d2485dcf385e545f508602fd0f3a2d2b9f298c12d1d7a8d982c2e63012a1342546c17e3591f9d466ef0cc0bb70d054560b"
      ]
    )
  , ( "descIndex"
    , [ "88fbdcf9b9776a4d074c8fcbdef50979f5aad2f93fa3a58ddf8ad5068f5bec940e04893e43b7fe1e13314446ebec698bff025e94a1dc64a662b6b0e2421bc40f"
      , "ed5e3b823605f1dfa48ff9ae93ea7ce0bea8011f42e602c8e047cd34b845ebbc8cd9dcf1857859570197bac55f7e9150fd62273ed64ff36febbe0ea5bb44ec0a"
      , "81f3e10f5c4ab3e5d66f08f7137f53f0525944eeb399110a3f8f7f6f313de6c4d76b64719a0894754201edfc1bf2aa7c3ce53072ef58f825a36cea999d5d3e03"
      , "22cd49d6d0350b68913cbb3acd76d35b552d6ed9fc66ac77308a104e92aa26d0a20356e584a56d26350d2118e91645943a4333451ab59b83f4acd1d6596e6500"
      ]
    )
  , ( "descOffset"
    , [ "4ce58b2405e28b989261afbd58e022decee82b0ec8082c3d7c1f3d8ab7557da86de8c0f250393b10fbc7eb4e74d3e267ef3f6a69da594b239839cd06cef13203"
      , "7a44db2c6745618cc6119a95e82e539f267ccc92ad2103113e4e4513ce68ec55e71e8a2fe0f129c381356ebe521b9bee0fc98596e0410a56fa5297cc33bd2a0a"
      , "259e7923e469bc80bcc7ea9c5a31c075c85be0747dea44c35baea899baf74743d271fb1b3957a473336bb3df7a683c372a577a79fef0597e65608121c97a6506"
      , "19ea973db60a5948a3e15e35aa09bec230c1e8f7181dd5a933266e1551febb13de7e673ad4eb783430401c8c0ceea369b3fd374052744bdf65228aca4f235d0e"
      ]
    )
  , ( "descLength"
    , [ "8bd83c53c7bdd286f3819fe72269056e14c92fbbdd4b97bf15ea070a83bfe7d90a714dbd588645cf748f14162b7d7cafd06e9b49d7921e336f4eb27b6a3b4304"
      , "88656c60f0401f514ec9fdc99be309c9d9c4dbd3eb6480a959309814a319cde5cfd7538b89153c8f07b2ac141e8c6d4ed0f78732573ce704531a0621b3006805"
      , "5474672d7886168488b11eb0022abde27b46f3ba456c83b83c0f136cc8d84d8eadc9129cb064169df7f275d064c4a00581e01c8cb7107f6ba7b19a41951d0a06"
      , "ed598b12067c0ae30d4a93b5524ffd69a35f0af258298327968cb2dbb09334620ed85f5ee6c29e3c4220c11d27022de1ac4d08de89309941fc29bf3d28623d0e"
      ]
    )
  , ( "descChunks"
    , [ "25896d481d2cc44d399f71120429f779ec551eb1dcce214e50aa60f6b657afccc2e23739442998b5c5dec28edcaef67d85e342b84640948cef5c9584ffb9fc0e"
      , "02fabc3f5d603d940336fabe595d6deb081397a272c2ae2c826af084630aa45ccf8cca78aa61be13f91c39d19b144d9235cfd3148159762486618b2cb117ca08"
      , "b3b89e405b13d957e6567e2525b0240c80b3ca5a73ec8548a9f372ab9864369a6c0592a8236502658ae0c04e17515ec036a1e48fc05040322b753ac202b32d00"
      , "6ad114683bd8ab52ace35526a546165b8b9f459894c5c0a7b35c4dae2dca5b3c5ff61b0cea03648bfff96fa073851e0cef82db32ea5b8a5dbda92542a6c25c07"
      ]
    )
  , ( "descCC31"
    , [ "9f105593dd48bbb59f3a2705dd6dae27af08e549cb87c94636acd63c291e14c3728bd8cfe1b9a38fe10df63ea9291ad7386e4e8e81182749d7e03c2bee22fe08"
      , "26db14643b441ac0c5427ef5e4cd68126cc34bd355b08873c2953e43bc177f8d1a108bea53fa82c83c228593acc562894977104d300b4cacd0a361549d50be06"
      , "52eac9e9c48e6e3c9d87444d36f2bf0ee948c9e4d7e925732cd745532e91a657f82d0daa49810218b37c4bafa5013c4ac0dfb7e72c02897d2e7297988529a90f"
      , "c6102d9fc1449114eeaef3a14c859caaba85732d70ae76a01d0f24dcd43fa4c4a6b14e1538454e053c4e15d3a711adbe6712c8335df3c205ce5c1422ba123e0b"
      ]
    )
  , ( "descTA33"
    , [ "7a2d9f45e57b7abf5244a3e0118e9a3d6bc1d37afeef3689c24d313c15835847c12ee9a3bcd0b7bac91c6e8691a70bbc6b5dca1cc318686b148f33722cc5e80a"
      , "fa859e526c3990bba6ed7d2e8b2a6f0d3b364b71830cc8fff3d43d76e1a07cf5c98dc82aadb9162225c3e1ef84cf93432412654b4a4c927f9524c1f6b53b1405"
      , "f4426515636ba7dec6eb8d0ea80c65791581fb192aba4ca15cffef20b4832ca70c1349a231b0fed4d6a5b4ea39c5c4989231fe5542af29fa7d6925632ec70e0b"
      , "969a85f54e2cba8e92db11f3b28d1c6030c9d0914b3f2a0e75faf9a1ffd220774fd8e05389dca0f1ecc85897feb2ef3b1c8a87a44b040372a4fac6a6d6de520f"
      ]
    )
  , ( "descExtra"
    , [ "4d68395700469c0bce156c8a6dd84df208aa88d346e39e2b0794a36f74c66fe29393564e94b10f729a7d08a7102e0f34b575550b53c1b5f420ee81c533ed1c0e"
      , "05223685ee57910e0e21bdff912481defaf224dc0cbf86453b43d033bdf678a9c44648b6551d07a0cb423b3ec1114a0bed1c8af984897bdf5fbc33b6bf6b300b"
      , "e2b01aa968c6dd57fc077ef640c098e60a461b631b62b0f39474a4b86314dd06af13bf331860ea9076c9e132d0b56233c28fe32b0bab5a715fe365e97596790d"
      , "3c56263d141f8783928389f2cdc3d49f255e2e1a98284505f49d0658b1915450260bf81b02b45784bfb7af13fd65d9c246af9f50439883723baef6d9ef6d950e"
      ]
    )
  , ( "descMissing"
    , [ "7a8c059654cea936a003d36b2557ed132bb234683df8800b2372152e61ac497c9765233919234dbb7bc6951c559d64a202b13cba83d168eba71119ca0cbd6e02"
      , "884f3c537aea6098c24d3aaa7dea9e8d2b93586351fe2dbb2fa099aba002c8be3c2640bef5a86120c0391d088c8c06cd539796b11a070d1917675402ea0f260c"
      , "5e9ea59459b655c08633f236cc263d51310847d4abf6b541d3950730ca3df6e61c84136803275e2eb699f7a4f34880e55df1201384730a39fe87d0d354381c00"
      , "224ebff9ddb6df69031a6e6d42735abdee83fd88a66523b1815821ee5861c47303b935659cc3bc3ee6491a352368ed396883ef498bceab87a611e2f436fadc0b"
      ]
    )
  , ( "descField7"
    , [ "80395a5bd9ad394ff321a54ebef7a70154d6bf56c7741a142d5422f611ddb6c064737bf240a614cba92c4395bc4bdb3610d7d543a2436d8e068013c70aae370d"
      , "0b4c7ff4d89f22e5526fda7373eba78e257de514739cda691bf3045e9e35a4593113acd922cc1049a085071bae1c478339bc46b68637480a832326f3ecea540c"
      , "f3fdafea52aa810d86dcc4ab548d54dfc5a2c2fea2ea96bc199ecd0bec2f226f75f1c1c2cb0bb7b73465d46f35261a0b97a31e1041656f406a4afc14634ffc09"
      , "b891af99ac61bf247960cb5b65a7ea3e4c8f4e83194a6408eaf8e6b7a177d3b58e8b2f7d9241f924c95ce2b3f5d767d0a1fb92d07fd78bbcd7e84bcf5a23230c"
      ]
    )
  , ( "descIdx1"
    , [ "becad6e6ae6d28eaf0e6100c418dba8008ad9c2ffac8f7424796f3a9c4d4f8c57e69276b72c68c5a353bf7248c19a68f336c39702698b3ad654c00f6bb1c0103"
      , "071ef198801397649bdb763f6a4c9a1832b6b5046254c67c4e02c005d56ca72d135b64c9b41bbc5d5b18d3f7d3e880aa0a09ca047fd5b84b035e477e40533603"
      , "651b758dfb3b3711035c68d60ec6de1a0e9fa9a94326319b84529d319892db7230584d6f6d081f0d14ae41abb5f6b094450a19528939928b98f6555388b25906"
      , "e5923962f553b243140fc573b365e44a2ad48c7f045793327e4ad28c8d1be8839be230a7a210d38a25e1ba512856df404c5891b143c14add7a2aecc9fa19b102"
      ]
    )
  , ( "commField7"
    , [ "1571dcb0cd989d6b496826f43d5513f43cf9b421592e5736f21092a2d53b64e3b926ae57188112a8cf51cd82efe1037cf9f43bf148a25d40508a2a5cf4161909"
      , "4fdda4275210a15d6ef4a2fe19bba4444defcb406f5e92e1b39858997d287ff527980ef0727223df384cab3e0035ab809bcc186c7d00e4ef3b2486911639c70c"
      , "5d7edcdd2159f23aca1bd6b0c88d009265b60b194dc2ef744d2a95311ca5721c94988fa974f82bc613a9c428a38c400d2c3bb4d8e1cbb178f95cd7d78c3afe06"
      , "0e62b09d73d41b94ec6f833567b300cce23a185a000d73720c222402f41fe8ea7ac23bd68b8ca2f46acaa4b2d356986dd02f71afd46cba794d60bd4b98022003"
      ]
    )
  , ( "commIdx1"
    , [ "adc52598112d835f4537e8af42ab5a7a94164db13093aabb53f6d7285d65f61cd8f6bd883b18ed305679245e69b3f89d1470e1337bb74e87be5bcc9b27683409"
      , "44a7b735afb774ca21ad555f9e71797825598f4d9c97e08322963d59437a3a71c67728789c21746b9aa52b5543a2106f2b0bbaa18c5f53fb0bbae755e45b210e"
      , "7d42df5d7dd5d68629f7c007b6f22a55c4b518c23a4bc51338a2a3d46d2aec42d032483edce44aa0bda174613039fc9339f091f8760d9596b0e0c7b4bc87610f"
      , "5a27c2cab337a7b312fa10127474e68e866cfe2181e5845ab31dca1c83303f1e55868819e1d7acad1076a41610ff2ee8df6fa8b6153a3272c62f06897a18ce0e"
      ]
    )
  , ( "geomField4"
    , [ "825427c24919bdf7660fdc673bd34e2d865b5a31140d5d3319f9c9c8110f2881504919e74a62012276e7b92fa32a922b71ded7405f68f521b95fdbe5628f8f02"
      , "b6c497a0d3a03b2a818fb13bc9266cc3638efd0a28797f0e538c7ebd63ed407a3a1f0d7a2e84436caccbc80f977b15a5b8858241ee3863d32791ea654113a908"
      , "1112a2d6d6b014a1253cf7004b750d77c5dc3b5162b263021fc18f650645282b2ef7d6420a60a1188a56d0692cc20aec40ce2bff7658b2281f1f97c986638904"
      , "f91f25453125944c49146ad4d014f4b2669cc5f62fffd58410abe997ce6d535754c1fc799e785e70eba5cddf54599fe00925174094b10835213591020e6e8504"
      ]
    )
  , ( "geomIdx1"
    , [ "b1b7f0c577e7ef98169c0d7ffceaf35d4a100339040eb1f6ca49810185de3260c80a9b8547ede57edc64a00da414d2474ae60cde35a2837938b93c37393f370f"
      , "a1c818fd7fb82fdab66f351d3dddf2962b2cbefab7b828469d3f1f5eff18190c0a8794999090e70b4b4a24a34342739940838125ef1698be40bf5ae1a8858b01"
      , "1234ff04ce3234e7e34e0e242a79de97813dde1e981b8478413082c023f9593a7839077d950fb29f17a4191d3caa8758f1e26c08434e642c78c3efac8a39fa0e"
      , "66fa771fc6f6286f38b39f6cba1c1b3a254945ab3c7325f15d44fc288728a64fc3902c41c051c234ef6b8905bf87f6e7b22de9bd202860541817e9ab4db25c0c"
      ]
    )
  , ( "contHdr27"
    , [ "6d879efb8c32df839c7821aa1e9aa0d750098f65fdd6e16132aac2074197683f276af60e4d718d79f0199d5017ac0abd523f35dc0223fd7075156cbaefe41609"
      , "0d6db978539777b335f0896286e6f07be75050f28ebe7ca03cc9469be9c0d9c318862d61d8bcc521d23b29510beba5aa5ff37d0e10ee3c67a98371f605b31c08"
      , "8023bd407f06db7a0e7035dab07c8d98550efa9f0ae6bcca03bd84c9a1aa413550d78ff9f37e641af80944e763aca469d9070e6264f636b342ccbe25464dce0e"
      , "be44f212746b7472557cfe85a40742416462562f0fc698d71b775117463da8034021b4e94858ee5c8e52a4f6f6819f97c7138818e736ad5c022dc850b1cbc107"
      ]
    )
  , ( "contBad"
    , [ "284a528741890d48d0c1796c859dfd5030775f636628c3c617f828bb4ee504da47abdb7086323acb8db9bcf31385541d853618efcd4e4b55973e9142532a2e00"
      , "5825f577b4d25e98032441c4303e43ae424dd0f01612d851a217e3ec4300053a339213f08c2f1391b8f16c0427c92c3ea75311e5e74b4b3f75f37016a2d12e0a"
      , "36ad214743a26389af839cdc311ade9c49eb537687f71ce6c8bd30aae4497a51341541ba237f7a47bfeba58bb9eefbd6bbacb0a2996cec538b924ac5e6746300"
      , "09c5c778013ef3ecf9a8fb655a05c4b41b1395cfa1254ea642d543527b7b43549a9faf4874f5c8bb9a46dc9a53c708263a6b550be89c3711ebeede7597833707"
      ]
    )
  , ( "contDescField7"
    , [ "35312a2fd86492a92606b8fc36bb762189a166fbf6150220d5943bcede59b86a829a431e9c6b214a7b7a9b6d37005e3c26014e377ee0d5650059205f4abe5602"
      , "92329cb4140b5d618f84b17497a6974c5c456e507a8f09958891c21602e721a524340b0ad8128c9eaa154bba1f053e3bb8de32e87e763d4c172fc336b7ea4f09"
      , "a84d7f91e136f1c76c06432e058e769ba76fe7aaf5505d02832b3fa6569b90192be8bce83892e5bbe7456afd637c99c195f1880804e7d601cf9922a5a19e0b0a"
      , "edc506fd3c0322832a953872651a54f7a8716b4ad276f2174a738cfcb7e90d8929aad8d5d64f8b1241fe90f104b72c3faa3d9c22250bee49be634797de90ee0f"
      ]
    )
  ]
