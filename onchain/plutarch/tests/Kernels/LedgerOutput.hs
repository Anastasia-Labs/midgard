{- | The ledger-output kernel against its Aiken modules, through the probes of
@tests/fixtures/aiken-kernel-probes@: the value fold in
"Kernels.LedgerOutput.Value", the descriptor in "Kernels.LedgerOutput.Commitment",
its assembly in "Kernels.LedgerOutput.Descriptor"; here the canonical address
bytes of @ledger_output_v1@ and the policies of @bridged_asset_v1@.

Expectations come from "Kernels.LedgerOutput.Model" and the Aiken tests' own
vectors, never from the port.
-}
module Kernels.LedgerOutput (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cbor.Batch (probes)
import Kernels.LedgerOutput.Commitment qualified as Commitment
import Kernels.LedgerOutput.Descriptor qualified as Descriptor
import Kernels.LedgerOutput.Model (addrD, decodeAddr, l2Policy, project, sortUnique)
import Kernels.LedgerOutput.Support
import Kernels.LedgerOutput.Value qualified as Value
import Kernels.ProbeInputs (RefCase (..), probeWithInputs)
import Midgard.Lib.BridgedAsset
import Midgard.Lib.Data (pat, pconstrFields, pconstrOf, pmapData)
import Midgard.Lib.LedgerOutput
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))
import Testing.Tx (value)

-- ledger_output_v1 ----------------------------------------------------------------

-- | Every header byte at each length around the two an address may have.
addressCases :: [ProbeCase]
addressCases =
  [ ProbeCase
      ((if header == 0x60 && n == 29 then "cost: " else "") <> "header " <> show header <> ", " <> show n <> " bytes")
      [B b]
      (Returns (optionData (addrD <$> decodeAddr b)))
  | n <- [1, 28, 29, 30, 56, 57, 58]
  , header <- [0 .. 255]
  , let b = BS.cons header (BS.pack (take (n - 1) (cycle [1 .. 251])))
  ]
    <> [ProbeCase "no bytes" [B ""] (Returns (optionData Nothing))]

-- bridged_asset_v1 ----------------------------------------------------------------

type Policies = [(ByteString, Data)]

policiesD :: Policies -> Data
policiesD ps = Map [(B k, v) | (k, v) <- ps]

tokens :: Integer -> Data
tokens i = Map [(B "t", I i)]

sortCases :: [ProbeCase]
sortCases =
  [ ProbeCase l [policiesD xs] (expecting policiesD (sortUnique xs))
  | (l, ks) <-
      [(show n <> " ascending", key <$> [1 .. n]) | n <- [0 .. 9]]
        <> [(show n <> " descending", key <$> reverse [1 .. n]) | n <- [2 .. 9] <> [16, 17, 33]]
        <> [(show n <> " interleaved", key <$> ([1, 3 .. n] <> [2, 4 .. n])) | n <- [3 .. 9]]
        <> [("a key twice, at " <> show i <> " and " <> show j <> " of " <> show n, [key (if k == j then i else k) | k <- [1 .. n]]) | n <- [2, 3, 4, 5, 8, 9], i <- [1 .. n], j <- [i + 1 .. n]]
        <> [ ("one key three times", key <$> [1, 1, 1])
           , ("a key and its prefix", [BS.replicate 28 1, BS.replicate 27 1])
           , ("keys of other lengths", ["\x02", "", "\x01\x00", "\x01"])
           , ("cost: 257 descending", key <$> reverse [1 .. 257])
           ]
  , let xs = zip ks (tokens <$> [1 ..])
  ]
  where
    key :: Integer -> ByteString
    key i = BS.pack [fromInteger (i `div` 256), fromInteger (i `mod` 256)] <> BS.replicate 26 0x10

-- | A reference input holding lovelace and one token under each of some policies.
holding :: [Integer] -> TxInInfo
holding ps =
  TxInInfo (TxOutRef (TxId (Builtins.toBuiltin (BS.replicate 32 0x22))) 0) $
    TxOut
      (Address (PubKeyCredential (PubKeyHash (Builtins.toBuiltin (BS.replicate 28 0x33)))) Nothing)
      (value 2_000_000 [(CurrencySymbol (Builtins.toBuiltin (l1 p)), TokenName (Builtins.toBuiltin name), p) | p <- ps, name <- ["a", "b" :: ByteString]])
      NoOutputDatum
      Nothing

l1 :: Integer -> ByteString
l1 p = BS.pack [fromInteger (p `div` 256), fromInteger (p `mod` 256)] <> BS.replicate 26 0x44

projectCases :: [RefCase]
projectCases =
  [ RefCase l [] [input] (expecting policiesD (project [(k, v) | (B k, v) <- held]))
  | (l, ps) <- [("lovelace alone", []), ("one policy", [7]), ("cost: five policies", [1 .. 5]), ("forty policies", [1 .. 40])]
  , let input = holding ps
        held = case toData (txOutValue (txInInfoResolved input)) of Map es -> es; _ -> error "value"
  ]

-- The ports -----------------------------------------------------------------------

addressD :: CanonicalAddress s -> Term s PData
addressD a =
  pconstrOf
    0
    [ boolD a.protected
    , pI a.networkId
    , credential a.paymentIsScript a.paymentHash
    , pif a.hasStake (pconstrOf 0 [credential a.stakeIsScript a.stakeHash]) (pconstant (Constr 1 []))
    ]
  where
    credential isScript hash = pif isScript (pconstrOf 1 [pB hash]) (pconstrOf 0 [pB hash])

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "ledger-output kernel"
    [ Value.tests
    , Commitment.tests
    , Descriptor.tests
    , testGroup
        "ledger_output_v1"
        [ probes
            "ledger_output_v1.decode_canonical_address_bytes.mint"
            (plam $ \a -> pcanonicalAddress (str 0 a) (pconstant (Constr 1 [])) (\address -> pconstrOf 0 [addressD address]))
            [("every header at each length", addressCases)]
        ]
    , testGroup
        "bridged_asset_v1"
        [ testCase "the model's bridged policy is the hash of the domain and the L1 policy" $
            (BS.length <$> l2Policy (BS.replicate 28 1), l2Policy (BS.replicate 27 1), l2Policy (BS.replicate 28 1) == l2Policy (BS.replicate 28 2)) @?= (Just 28, Nothing, False)
        , probes
            "bridged_asset_v1.bridged_l2_policy_id.mint"
            (plam $ \a -> bytesD (pbridgedL2PolicyId # str 0 a))
            [("lengths", [ProbeCase ((if n == 28 && x == 1 then "cost: " else "") <> show n <> " bytes of " <> show x) [B p] (expecting B (l2Policy p)) | n <- [0, 27, 28, 29], x <- [0, 1, 0xff], let p = BS.replicate n x])]
        , probes
            "bridged_asset_v1.sort_unique_policies.mint"
            (plam $ \a -> pmapData # (psortUniquePolicies # entries 0 a))
            [("orders and repeated keys", sortCases)]
        , probeWithInputs
            ledger
            "bridged_asset_v1.project_l1_non_ada_policies.mint"
            (plam $ \_ references -> pmapData # (pprojectL1NonAdaPolicies # (pasMap # pat 1 (pconstrFields (pat 1 (pconstrFields (pat 0 references)))))))
            projectCases
        ]
    ]
