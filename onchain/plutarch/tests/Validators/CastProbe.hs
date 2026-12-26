{- | Exercises "Midgard.Lib.Cast" across every Plutus Data shape (constructors,
primitives, options, lists, tuples, pairs, nested records, opaque data, and
output inline datums).
-}
module Validators.CastProbe (tests) where

import Data.Text qualified as Text
import Midgard.Lib.Cast (Shape (..), option, pcast, pthen, record)
import Midgard.Lib.Data (pat, pcaseInt, pcheck, pconstr, pconstrFields, pnonEmpty)
import Plutarch.Internal.Term (Config (NoTracing), compile)
import Plutarch.Prelude
import Plutarch.Script (Script)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differential)
import Testing.Tx

inner :: Shape
inner = record [SInt, SBytes]

probe :: Shape
probe =
  SConstrs
    [ [SInt]
    , [SBytes]
    , [SBool]
    , [option SInt]
    , [SList SInt]
    , [STuple [SInt, SBytes]]
    , [SPairs SBytes SInt]
    , [inner]
    , [SData]
    , [SInt, SInt]
    , []
    ]

compiled :: (forall s. Term s a) -> Script
compiled term = either (error . Text.unpack) id (compile NoTracing term)

-- | The redeemer is cast and nothing else is checked.
castOnly :: Term s (PData :--> PUnit)
castOnly = plam $ \ctx -> pcast probe (pat 1 (pconstrFields ctx))

-- | After the cast, the two-field constructor (index 9) needs its first field to be 1.
castThenRead :: Term s (PData :--> PUnit)
castThenRead = plam $ \ctx ->
  plet (pat 1 (pconstrFields ctx)) $ \redeemer ->
    pcast probe redeemer `pthen` pconstr redeemer (\tag fields ->
      pif (tag #== 9) (pcheck (pasInt # pat 0 fields #== 1)) (pconstant ()))

-- | Casts the inline datum of the first output, then needs its first field to be 1.
outputDatumCast :: Term s (PData :--> PUnit)
outputDatumCast = plam $ \ctx ->
  pnonEmpty (pasList # pat 2 (pconstrFields (pat 0 (pconstrFields ctx)))) $ \output _ ->
    pconstr (pat 2 (pconstrFields output)) $ \tag fields ->
      pcaseInt
        tag
        [ perror
        , perror
        , plet (pat 0 fields) $ \datum ->
            pcast inner datum `pthen` pcheck (pasInt # pat 0 (pconstrFields datum) #== 1)
        ]

policy :: CurrencySymbol
policy = CurrencySymbol "\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa"

c :: Integer -> [Data] -> Data
c = Constr

-- | A redeemer, and whether the cast admits it.
redeemerProbes :: [(String, Data, Expect)]
redeemerProbes =
  [ ("Int", c 0 [I 5], Accept)
  , ("Int: bytes instead", c 0 [B "x"], Reject)
  , ("Int: extra field", c 0 [I 5, I 6], Reject)
  , ("Int: missing field", c 0 [], Reject)
  , ("ByteArray", c 1 [B "x"], Accept)
  , ("ByteArray: int instead", c 1 [I 1], Reject)
  , ("Bool False", c 2 [c 0 []], Accept)
  , ("Bool True", c 2 [c 1 []], Accept)
  , ("Bool: index 2", c 2 [c 2 []], Reject)
  , ("Bool: with a field", c 2 [c 1 [I 0]], Reject)
  , ("Bool: int instead", c 2 [I 1], Reject)
  , ("Option Some", c 3 [c 0 [I 1]], Accept)
  , ("Option None", c 3 [c 1 []], Accept)
  , ("Option: Some of bytes", c 3 [c 0 [B "x"]], Reject)
  , ("Option: Some with two fields", c 3 [c 0 [I 1, I 2]], Reject)
  , ("Option: None with a field", c 3 [c 1 [I 1]], Reject)
  , ("Option: index 2", c 3 [c 2 []], Reject)
  , ("List", c 4 [List [I 1, I 2]], Accept)
  , ("List: empty", c 4 [List []], Accept)
  , ("List: one bad element", c 4 [List [I 1, B "x"]], Reject)
  , ("List: map instead", c 4 [Map []], Reject)
  , ("Tuple", c 5 [List [I 1, B "x"]], Accept)
  , ("Tuple: three elements", c 5 [List [I 1, B "x", I 3]], Reject)
  , ("Tuple: one element", c 5 [List [I 1]], Reject)
  , ("Tuple: bad second element", c 5 [List [I 1, I 2]], Reject)
  , ("Tuple: a constructor instead", c 5 [c 0 [I 1, B "x"]], Reject)
  , ("Pairs", c 6 [Map [(B "k", I 1)]], Accept)
  , ("Pairs: empty", c 6 [Map []], Accept)
  , ("Pairs: bad key", c 6 [Map [(I 0, I 1)]], Reject)
  , ("Pairs: bad value", c 6 [Map [(B "k", B "v")]], Reject)
  , ("Pairs: duplicate keys", c 6 [Map [(B "k", I 1), (B "k", I 2)]], Accept)
  , ("Pairs: unsorted keys", c 6 [Map [(B "z", I 1), (B "a", I 2)]], Accept)
  , ("Pairs: list instead", c 6 [List []], Reject)
  , ("nested record", c 7 [c 0 [I 1, B "x"]], Accept)
  , ("nested record: index 1", c 7 [c 1 [I 1, B "x"]], Reject)
  , ("nested record: extra field", c 7 [c 0 [I 1, B "x", I 2]], Reject)
  , ("nested record: missing field", c 7 [c 0 [I 1]], Reject)
  , ("nested record: bad field", c 7 [c 0 [B "x", B "x"]], Reject)
  , ("Data", c 8 [Map [(I 0, List [])]], Accept)
  , ("Data: extra field", c 8 [I 0, I 1], Reject)
  , ("two fields", c 9 [I 1, I 2], Accept)
  , ("two fields: bad second field", c 9 [I 1, B "y"], Reject)
  , ("two fields: extra field", c 9 [I 1, I 2, I 3], Reject)
  , ("no fields", c 10 [], Accept)
  , ("no fields: a field", c 10 [I 0], Reject)
  , ("index past the last constructor", c 11 [], Reject)
  , ("an int, not a constructor", I 0, Reject)
  , ("a list, not a constructor", List [], Reject)
  ]

minting :: String -> Data -> [TxOut] -> Expect -> Case
minting label redeemer outs verdict =
  Case
    { name = label
    , params = []
    , scriptContext =
        mintingContext
          emptyTx
            { mint = [(policy, TokenName "t", 1)]
            , outputs = outs
            , redeemers = [(Minting policy, redeemer)]
            }
          policy
    , expect = verdict
    }

redeemerCases :: [Case]
redeemerCases = [minting label redeemer [] verdict | (label, redeemer, verdict) <- redeemerProbes]

scriptAddress :: Address
scriptAddress = Address (ScriptCredential (ScriptHash (unCurrencySymbol policy))) Nothing

inline :: Data -> OutputDatum
inline = OutputDatum . Datum . dataToBuiltinData

output :: OutputDatum -> TxOut
output datum = TxOut scriptAddress (adaValue 2_000_000) datum Nothing

outputCases :: [Case]
outputCases =
  [ minting "first field is 1" (I 0) [output (inline (c 0 [I 1, B "x"]))] Accept
  , minting "first field is 2" (I 0) [output (inline (c 0 [I 2, B "x"]))] Reject
  , minting "unread field of the wrong kind" (I 0) [output (inline (c 0 [I 1, I 2]))] Reject
  , minting "extra field" (I 0) [output (inline (c 0 [I 1, B "x", I 3]))] Reject
  , minting "unread field missing" (I 0) [output (inline (c 0 [I 1]))] Reject
  , minting "constructor index 1" (I 0) [output (inline (c 1 [I 1, B "x"]))] Reject
  , minting "an int, not a constructor" (I 0) [output (inline (I 1))] Reject
  , minting "no datum" (I 0) [output NoOutputDatum] Reject
  , minting
      "a datum hash"
      (I 0)
      [output (OutputDatumHash (DatumHash "\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33\x33"))]
      Reject
  , minting "no outputs" (I 0) [] Reject
  ]

tests :: Ledger -> TestTree
tests ledger =
  let run = differential ledger
   in testGroup
        "Midgard.Lib.Cast probes"
        [ testGroup "cast of Data to a type" [run "probe.cast.mint" (compiled castOnly) redeemerCases]
        , testGroup
            "a cast redeemer that is then read"
            [ run "probe.used.mint" (compiled castThenRead) $
                redeemerCases <> [minting "two fields: the read field is not 1" (c 9 [I 2, I 2]) [] Reject]
            ]
        , testGroup "expect of an output's inline datum" [run "probe.output_datum.mint" (compiled outputDatumCast) outputCases]
        ]
