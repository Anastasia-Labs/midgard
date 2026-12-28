module Validators.DaVerifier (tests) where

import Crypto.Error (throwCryptoError)
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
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
attestationMessage c = blake2b256 ("MidgardDaAvailabilityAttestationV1" <> serialised c <> serialised (I 999))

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

-- The first three seeds form the committee. The last key is outside it.
keys :: [Ed25519.SecretKey]
keys = [throwCryptoError (Ed25519.secretKey (bytes 32 i)) | i <- [1 .. 4]]

publicKeys :: [ByteString]
publicKeys = convert . Ed25519.toPublic <$> keys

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

-- | Every signed commitment.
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
  let sk = keys !! key
   in convert (Ed25519.sign sk (Ed25519.toPublic sk) (attestationMessage (commitment name)))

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
          (builtin (signature name key))
    | (name, _) <- commitments
    , key <- [0 .. 3]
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
    , validRange = V3.Interval (V3.LowerBound (V3.Finite 0) True) (V3.UpperBound (V3.Finite 1000) False)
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
  [ let tx = withdrawTx standardRefs [signedFirst "base" [0, 1]]
        later = V3.Interval (V3.LowerBound (V3.Finite 0) True) (V3.UpperBound (V3.Finite 2000) False)
     in Case "attestation replay at a later commit time" committeeParameters (rewardingContext tx {validRange = later} verifier) Reject
  , let tx = withdrawTx standardRefs [signedFirst "base" [0, 1]]
        inclusive = V3.Interval (V3.LowerBound (V3.Finite 0) True) (V3.UpperBound (V3.Finite 999) True)
     in Case "inclusive upper bound matches exclusive upper bound + 1" committeeParameters (rewardingContext tx {validRange = inclusive} verifier) Accept
  , let tx = withdrawTx standardRefs [signedFirst "base" [0, 1]]
        unbounded = V3.Interval (V3.LowerBound (V3.Finite 0) True) (V3.UpperBound V3.PosInf True)
     in Case "unbounded upper validity range rejected" committeeParameters (rewardingContext tx {validRange = unbounded} verifier) Reject
  , signedBy01 "one proof signed by keys 0 and 1" Accept "base"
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
