module Validators.ScriptDecode (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.ScriptDecode.StakeFixtures (
  blake224,
  bs,
  emptyRoot,
  false,
  inline,
  link,
  mh,
  refData,
  runRef,
  scriptCred,
  true,
  txIdOf,
  walletIn,
  wrap,
 )

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script_decode_v1"
    [ differentialPort ledger "script_decode_v1.script_decode_v1.mint" mintCases
    , differentialPort ledger "script_decode_v1.script_decode_v1.spend" spendCases
    , differentialPort ledger "script_decode_v1.script_decode_v1.else" purposeCases
    ]

-- * Bytes, hashes and names

-- | @script_hash_v1@.
scriptHashOf :: Integer -> ByteString -> ByteString
scriptHashOf language bytes = blake224 (BS.cons (fromInteger language) bytes)

-- | @run_token_name@.
runName :: ByteString -> ByteString
runName = BS.cons 0x52

policyH, outsiderH, otherH, walletKey, stagerKey :: ByteString
policyH = bs 28 0x5c
outsiderH = bs 28 0xb0
otherH = bs 28 0x44
walletKey = bs 28 0x77
stagerKey = bs 28 0x11

-- | The class stakers: term, value, list, fold, bytes and Data.
stakerHs :: [ByteString]
stakerHs = [bs 28 w | w <- [0xa0 .. 0xa5]]

staker :: Int -> ByteString
staker = (stakerHs !!)

stakerParams :: [Data]
stakerParams = [List (B <$> stakerHs)]

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tok :: ByteString -> TokenName
tok = TokenName . toBuiltin

policyCs :: CurrencySymbol
policyCs = cs policyH

ownAddr, stakedOwn, otherAddr, wallet, stager :: Address
ownAddr = Address (scriptCred policyH) Nothing
stakedOwn = Address (scriptCred policyH) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin walletKey)))))
otherAddr = Address (scriptCred otherH) Nothing
wallet = Address (PubKeyCredential (PubKeyHash (toBuiltin walletKey))) Nothing
stager = Address (PubKeyCredential (PubKeyHash (toBuiltin stagerKey))) Nothing

byHash :: TxOut -> TxOut
byHash o = o {txOutDatum = OutputDatumHash (DatumHash (toBuiltin (bs 32 0x0d)))}

withAddress :: Address -> TxOut -> TxOut
withAddress a o = o {txOutAddress = a}

withValue :: Value -> TxOut -> TxOut
withValue v o = o {txOutValue = v}

withDatum :: Data -> TxOut -> TxOut
withDatum d o = o {txOutDatum = inline d}

withScript :: TxOut -> TxOut
withScript o = o {txOutReferenceScript = Just (ScriptHash (toBuiltin otherH))}

onOutput :: Int -> (TxOut -> TxOut) -> Tx -> Tx
onOutput n f tx = tx {outputs = [if k == n then f o else o | (k, o) <- zip [0 ..] tx.outputs]}

onInput :: TxOutRef -> (TxOut -> TxOut) -> Tx -> Tx
onInput ref f tx =
  tx {inputs = [if txInInfoOutRef i == ref then i {txInInfoResolved = f (txInInfoResolved i)} else i | i <- tx.inputs]}

setRedeemer :: ScriptPurpose -> Data -> Tx -> Tx
setRedeemer purpose d tx = tx {redeemers = [(p, if p == purpose then d else r) | (p, r) <- tx.redeemers]}

-- | Appends a field to a constructor.
extraField :: Data -> Data
extraField (Constr i fs) = Constr i (fs <> [I 7])
extraField d = d

-- | Replaces field @n@ of a constructor.
setField :: Int -> Data -> Data -> Data
setField n x (Constr i fs) = Constr i [if k == n then x else f | (k, f) <- zip [0 ..] fs]
setField _ _ d = d

retag :: Integer -> Data -> Data
retag i (Constr _ fs) = Constr i fs
retag _ d = d

feeRef, otherRef :: TxOutRef
feeRef = TxOutRef (txIdOf 0xfe) 0
otherRef = TxOutRef (txIdOf 0x33) 1

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

-- * Runs, machines and records

machine :: Integer -> Integer -> Bool -> Data -> Data
machine cursor version open control =
  Constr 0 [I cursor, I version, I 0, I 0, if open then true else false, B emptyRoot, control]

initialMachine, notBytesMachine :: Data
initialMachine = machine 0 0 False (Constr 0 [Constr 0 [I 0], I 0, I 0, I 0, I 1, false])
notBytesMachine = machine 0 0 False (Constr 19 [I 1, I 0])

-- | @parse_wrapper_v1@: the flat start and length of a definite CBOR byte string.
wrapper :: ByteString -> Maybe (Integer, Integer)
wrapper b
  | BS.null b = Nothing
  | initial < 64 || initial > 91 = Nothing
  | 1 + width > total = Nothing
  | 1 + width + flatLength > total = Nothing
  | otherwise = Just (1 + width, flatLength)
  where
    total = toInteger (BS.length b)
    initial = toInteger (BS.head b)
    additional = initial - 64
    width
      | additional < 24 = 0
      | additional == 24 = 1
      | additional == 25 = 2
      | additional == 26 = 4
      | otherwise = 8
    flatLength
      | width == 0 = additional
      | otherwise = BS.foldl' (\acc w -> acc * 256 + toInteger w) 0 (BS.take (fromInteger width) (BS.drop 1 b))

runDatum :: ByteString -> Integer -> Integer -> Integer -> Integer -> Data -> Data
runDatum h language flatStart flatLength byteLength m =
  Constr 0 [B h, I language, I flatStart, I flatLength, I byteLength, m]

-- | @initial_run_v1@.
initialRun :: ByteString -> Integer -> ByteString -> Data
initialRun h language bytes =
  case wrapper bytes of
    Just (start, flatLength) -> runDatum h language start flatLength total initialMachine
    Nothing -> runDatum h language 0 0 total notBytesMachine
  where
    total = toInteger (BS.length bytes)

flatOf :: Int -> ByteString
flatOf n = BS.pack (take n (cycle [0x01, 0x01, 0x00, 0x21, 0x21, 0x00, 0x11]))

decoded :: ByteString -> Integer -> Integer -> ByteString -> Integer -> Data
decoded h language version termRoot phase2 = Constr 0 [B h, I language, I version, B termRoot, I phase2]

refused :: ByteString -> Integer -> Integer -> Integer -> Data
refused h language cls offset = Constr 1 [B h, I language, I cls, I offset]

-- | The value of a UTxO at the script holding the given tokens of this policy.
ownValue :: [ByteString] -> Value
ownValue names = value 5_000_000 [(policyCs, tok n, 1) | n <- names]

ownOut :: ByteString -> Data -> TxOut
ownOut name d = TxOut ownAddr (ownValue [name]) (inline d) Nothing

-- * Mint: Bind

bindRedeemer :: Integer -> [Integer] -> Integer -> Data
bindRedeemer language staging runOutput = Constr 0 [I language, List (I <$> staging), I runOutput]

stagingIn :: Integer -> ByteString -> TxInInfo
stagingIn i chunk =
  TxInInfo (TxOutRef (txIdOf 0x51) i) (TxOut stager (adaValue 60_000_000) (inline (Constr 0 [B chunk])) Nothing)

-- | Splits bytes into pieces of the given size.
piecesOf :: Int -> ByteString -> [ByteString]
piecesOf size b
  | BS.length b <= size = [b]
  | otherwise = BS.take size b : piecesOf size (BS.drop size b)

-- | An honest bind of @script@ in @language@, staged in pieces of @size@.
bindTx :: Integer -> Int -> ByteString -> Tx
bindTx language size script =
  emptyTx
    { inputs = [walletIn]
    , referenceInputs = zipWith stagingIn [0 ..] pieces
    , outputs = [ownOut (runName h) (initialRun h language script)]
    , mint = [(policyCs, tok (runName h), 1)]
    , redeemers = [(Minting policyCs, bindRedeemer language [0 .. toInteger (length pieces) - 1] 0)]
    }
  where
    pieces = piecesOf size script
    h = scriptHashOf language script

smallScript :: ByteString
smallScript = wrap (flatOf 7)

bindHash :: ByteString
bindHash = scriptHashOf 3 smallScript

-- | The honest bind, staged in three pieces.
bind :: Tx
bind = bindTx 3 3 smallScript

mintCase :: String -> Expect -> Tx -> Case
mintCase name expect tx = Case name stakerParams (mintingContext tx policyCs) expect

bindRunDatum :: Data
bindRunDatum = initialRun bindHash 3 smallScript

-- | The bind with the datum of its second staged piece replaced.
bindStaged :: Data -> Tx
bindStaged d =
  bind {referenceInputs = [if k == (1 :: Int) then i {txInInfoResolved = withDatum d (txInInfoResolved i)} else i | (k, i) <- zip [0 ..] bind.referenceInputs]}

-- | The bind with its run datum changed.
bindWithDatum :: Data -> Tx
bindWithDatum d = onOutput 0 (withDatum d) bind

bindCases :: [Case]
bindCases =
  [ mintCase "bind: a wrapped script in three pieces" Accept bind
  , mintCase "bind: midgard_v1, staged out of order, run at output 1" Accept $
      let script = wrap (flatOf 40)
          h = scriptHashOf 128 script
          (a, b) = BS.splitAt 25 script
       in emptyTx
            { inputs = [walletIn]
            , referenceInputs = [stagingIn 0 b, TxInInfo (TxOutRef (txIdOf 0x51) 1) (TxOut stager (adaValue 9_000_000) NoOutputDatum Nothing), stagingIn 2 a]
            , outputs = [walletOut, ownOut (runName h) (initialRun h 128 script)]
            , mint = [(policyCs, tok (runName h), 1)]
            , redeemers = [(Minting policyCs, bindRedeemer 128 [2, 0] 1)]
            }
  , mintCase "bind: a one-byte length head" Accept $ bindTx 3 16 (wrap (flatOf 30))
  , mintCase "bind: a two-byte length head" Accept $ bindTx 3 128 (wrap (flatOf 300))
  , mintCase "bind: a non-minimal length head" Accept $ bindTx 3 4 (BS.pack [0x58, 5] <> flatOf 5)
  , mintCase "bind: trailing bytes after the byte string" Accept $ bindTx 3 8 (smallScript <> "\x00\x00")
  , mintCase "bind: bytes that are not a byte string" Accept $ bindTx 3 8 "\x01\x02\x03"
  , mintCase "bind: an indefinite byte string" Accept $ bindTx 3 8 ("\x5f" <> flatOf 4)
  , mintCase "bind: a length past the bytes" Accept $ bindTx 3 8 ("\x45" <> flatOf 2)
  , mintCase "bind: an eight-byte head cut short" Accept $ bindTx 3 8 ("\x5b" <> flatOf 3)
  , mintCase "bind: an eight-byte head whose length fits" Accept $ bindTx 3 8 (BS.pack [0x5b, 0, 0, 0, 0, 0, 0, 0, 5] <> flatOf 5)
  , mintCase "bind: a zero-length byte string" Accept $ bindTx 3 8 "\x58\x00"
  , mintCase "bind: initial byte 0x5c" Accept $ bindTx 3 8 (BS.cons 0x5c (flatOf 4))
  , mintCase "bind: initial byte 0x5d" Accept $ bindTx 3 8 (BS.cons 0x5d (flatOf 4))
  , mintCase "bind: initial byte 0x5e" Accept $ bindTx 3 8 (BS.cons 0x5e (flatOf 4))
  , mintCase "bind: initial byte 0x3f" Accept $ bindTx 3 8 (BS.cons 0x3f (flatOf 4))
  , mintCase "bind: initial byte 0x60" Accept $ bindTx 3 8 (BS.cons 0x60 (flatOf 4))
  , mintCase "bind: a four-byte head" Accept $ bindTx 3 8 (BS.pack [0x5a, 0, 0, 0, 3] <> flatOf 3)
  , mintCase "bind: an empty staging" Accept $
      let h = scriptHashOf 3 ""
       in emptyTx
            { inputs = [walletIn]
            , outputs = [ownOut (runName h) (initialRun h 3 "")]
            , mint = [(policyCs, tok (runName h), 1)]
            , redeemers = [(Minting policyCs, bindRedeemer 3 [] 0)]
            }
  , mintCase "bind: a staged datum of another constructor, with more fields" Accept $
      bind {referenceInputs = zipWith (\i chunk -> TxInInfo (TxOutRef (txIdOf 0x51) i) (TxOut stager (adaValue 60_000_000) (inline (Constr 3 [B chunk, I 9])) Nothing)) [0 ..] (piecesOf 3 smallScript)}
  , mintCase "bind: language 2" Reject $
      let script = smallScript
          h = scriptHashOf 2 script
       in (bindTx 3 3 script)
            { outputs = [ownOut (runName h) (initialRun h 2 script)]
            , mint = [(policyCs, tok (runName h), 1)]
            , redeemers = [(Minting policyCs, bindRedeemer 2 [0, 1, 2] 0)]
            }
  , mintCase "bind: an input spent at the script" Reject $
      bind
        { inputs = [walletIn, TxInInfo otherRef (TxOut ownAddr (adaValue 2_000_000) (inline (I 0)) Nothing)]
        , redeemers = bind.redeemers <> [(Spending otherRef, Constr 1 [])]
        }
  , mintCase "bind: an input spent at the script under a stake key" Reject $
      bind
        { inputs = [walletIn, TxInInfo otherRef (TxOut stakedOwn (adaValue 2_000_000) (inline (I 0)) Nothing)]
        , redeemers = bind.redeemers <> [(Spending otherRef, Constr 1 [])]
        }
  , mintCase "bind: a token named for the pieces in another order" Reject $
      setRedeemer (Minting policyCs) (bindRedeemer 3 [1, 0, 2] 0) bind
  , mintCase "bind: two tokens of this policy" Reject $
      bind {mint = bind.mint <> [(policyCs, tok "other", 1)]}
  , mintCase "bind: a quantity of two" Reject $
      onOutput 0 (withValue (value 5_000_000 [(policyCs, tok (runName bindHash), 2)])) bind {mint = [(policyCs, tok (runName bindHash), 2)]}
  , mintCase "bind: the run datum one tick on" Reject $ bindWithDatum (setField 5 (setField 0 (I 1) initialMachine) bindRunDatum)
  , mintCase "bind: the run datum with another script hash" Reject $ bindWithDatum (setField 0 (B (bs 28 1)) bindRunDatum)
  , mintCase "bind: the run datum with another language" Reject $ bindWithDatum (setField 1 (I 128) bindRunDatum)
  , mintCase "bind: the run datum with another flat start" Reject $ bindWithDatum (setField 2 (I 0) bindRunDatum)
  , mintCase "bind: the run datum with another flat length" Reject $ bindWithDatum (setField 3 (I 6) bindRunDatum)
  , mintCase "bind: the run datum with another byte length" Reject $ bindWithDatum (setField 4 (I 9) bindRunDatum)
  , mintCase "bind: the run datum with a seventh field" Reject $ bindWithDatum (extraField bindRunDatum)
  , mintCase "bind: the run datum of constructor 1" Reject $ bindWithDatum (retag 1 bindRunDatum)
  , mintCase "bind: the run datum by hash" Reject $ onOutput 0 byHash bind
  , mintCase "bind: the run at a staked address" Reject $ onOutput 0 (withAddress stakedOwn) bind
  , mintCase "bind: the run at another script" Reject $ onOutput 0 (withAddress otherAddr) bind
  , mintCase "bind: the run with a reference script" Reject $ onOutput 0 withScript bind
  , mintCase "bind: the token paid elsewhere" Reject $
      bind {outputs = [withValue (adaValue 5_000_000) (ownOut (runName bindHash) bindRunDatum), walletOut {txOutValue = value 3_000_000 [(policyCs, tok (runName bindHash), 1)]}]}
  , mintCase "bind: run_output naming another output" Reject $
      setRedeemer (Minting policyCs) (bindRedeemer 3 [0, 1, 2] 1) bind {outputs = bind.outputs <> [walletOut]}
  , mintCase "bind: run_output -1" Reject $ setRedeemer (Minting policyCs) (bindRedeemer 3 [0, 1, 2] (-1)) bind
  , mintCase "bind: run_output past the end" Reject $ setRedeemer (Minting policyCs) (bindRedeemer 3 [0, 1, 2] 1) bind
  , mintCase "bind: a staging index past the end" Reject $ setRedeemer (Minting policyCs) (bindRedeemer 3 [0, 1, 3] 0) bind
  , mintCase "bind: a negative staging index" Reject $ setRedeemer (Minting policyCs) (bindRedeemer 3 [0, 1, -1] 0) bind
  , mintCase "bind: a staged datum that is not a constructor" Reject $ bindStaged (I 5)
  , mintCase "bind: a staged datum with no field" Reject $ bindStaged (Constr 0 [])
  , mintCase "bind: a staged datum whose first field is not bytes" Reject $ bindStaged (Constr 0 [I 1])
  , mintCase "bind: a staged datum by hash" Reject $
      bind {referenceInputs = [if k == (1 :: Int) then i {txInInfoResolved = byHash (txInInfoResolved i)} else i | (k, i) <- zip [0 ..] bind.referenceInputs]}
  , mintCase
      "bind: a redeemer with a fourth field"
      (ShapeOnly "the port reads language, staging and run_output; a fourth field reaches no check and no output")
      $ setRedeemer (Minting policyCs) (extraField (bindRedeemer 3 [0, 1, 2] 0)) bind
  ]

-- * Mint: Finish, and the spend's Close

-- | H sorts before "R" ++ H, and after it.
hLow, hHigh :: ByteString
hLow = bs 28 0x10
hHigh = bs 28 0xe0

termRoot :: ByteString
termRoot = bs 32 0x7e

doneMachine :: Integer -> Bool -> Data
doneMachine version open = machine 160 version open (Constr 18 [B termRoot])

refusedMachine :: Data
refusedMachine = machine 77 9 False (Constr 19 [I 3, I 77])

runIn :: ByteString -> Data -> TxInInfo
runIn h d = TxInInfo runRef (ownOut (runName h) d)

finishTx :: ByteString -> Data -> Data -> Tx
finishTx h run record =
  emptyTx
    { inputs = [runIn h run, walletIn]
    , outputs = [ownOut h record]
    , mint = [(policyCs, tok h, 1), (policyCs, tok (runName h), -1)]
    , redeemers = [(Minting policyCs, Constr 1 [I 0]), (Spending runRef, Constr 1 [])]
    }

doneRun :: ByteString -> Integer -> Bool -> Data
doneRun h version open = runDatum h 3 3 20 25 (doneMachine version open)

-- | The honest finish of a 1.0.0 run, H sorting first.
finish :: Tx
finish = finishTx hLow (doneRun hLow 9 False) (decoded hLow 3 0 termRoot 0)

finishRecord :: Data -> Tx
finishRecord d = onOutput 0 (withDatum d) finish

finishRun :: Data -> Tx
finishRun d = onInput runRef (withDatum d) finish

{- | The mint of a finish whose record name H sorts before "R" ++ H, or after
it: each case breaks one entry of @{H: 1, "R" ++ H: -1}@. @other@ is a hash
whose run token is burnt instead, @stranger@ a record name minted instead,
sorting on the same side of "R" as H.
-}
finishMintCases :: (String, ByteString, ByteString, ByteString) -> [Case]
finishMintCases (order, h, other, stranger) =
  [ mintCase ("finish, " <> order <> ": the record token minted twice") Reject $
      base {mint = [(policyCs, tok h, 2), (policyCs, tok (runName h), -1)], outputs = base.outputs <> [holding h]}
  , mintCase ("finish, " <> order <> ": the run token burnt twice") Reject $
      base {mint = [(policyCs, tok h, 1), (policyCs, tok (runName h), -2)], inputs = base.inputs <> [heldIn (runName h)]}
  , mintCase ("finish, " <> order <> ": the burn of another run's token") Reject $
      base {mint = [(policyCs, tok h, 1), (policyCs, tok (runName other), -1)], inputs = base.inputs <> [heldIn (runName other)]}
  , mintCase ("finish, " <> order <> ": the record token under another name") Reject $
      base {mint = [(policyCs, tok stranger, 1), (policyCs, tok (runName h), -1)], outputs = base.outputs <> [holding stranger]}
  ]
  where
    base = finishTx h (doneRun h 9 False) (decoded h 3 0 termRoot 0)
    holding name = walletOut {txOutValue = value 3_000_000 [(policyCs, tok name, 1)]}
    heldIn name = TxInInfo (TxOutRef (txIdOf 0x05) 0) (TxOut wallet (value 4_000_000 [(policyCs, tok name, 1)]) NoOutputDatum Nothing)

finishCases :: [Case]
finishCases =
  concatMap finishMintCases [("H before R ++ H", hLow, bs 28 0x33, bs 28 0x11), ("H after R ++ H", hHigh, bs 28 0x33, bs 28 0xe1)]
    <> finishOtherCases

finishOtherCases :: [Case]
finishOtherCases =
  [ mintCase "finish: a decoded 1.0.0 run" Accept finish
  , mintCase "finish: a 1.1.0 open term, record at output 1, H after R ++ H" Accept $
      let tx = finishTx hHigh (doneRun hHigh 12 True) (decoded hHigh 3 1 termRoot 11)
       in setRedeemer (Minting policyCs) (Constr 1 [I 1]) tx {outputs = walletOut : tx.outputs, inputs = [walletIn {txInInfoOutRef = TxOutRef (txIdOf 0x01) 0}, runIn hHigh (doneRun hHigh 12 True)]}
  , mintCase "finish: a 1.1.0 closed term" Accept $ finishTx hLow (doneRun hLow 12 False) (decoded hLow 3 1 termRoot 0)
  , mintCase "finish: a 1.0.0 open term" Accept $ finishTx hLow (doneRun hLow 9 True) (decoded hLow 3 0 termRoot 11)
  , mintCase "finish: version 1.0.1 is unavailable" Accept $ finishTx hLow (doneRun hLow 10 True) (decoded hLow 3 (-1) termRoot 5)
  , mintCase "finish: version 1.2.0 is unavailable" Accept $ finishTx hLow (doneRun hLow 15 False) (decoded hLow 3 (-1) termRoot 5)
  , mintCase "finish: version 2.0.0 is unavailable" Accept $ finishTx hLow (doneRun hLow 18 False) (decoded hLow 3 (-1) termRoot 5)
  , mintCase "finish: version 0.0.0 is unavailable" Accept $ finishTx hLow (doneRun hLow 0 False) (decoded hLow 3 (-1) termRoot 5)
  , mintCase "finish: a refused run" Accept $ finishTx hHigh (runDatum hHigh 128 3 20 25 refusedMachine) (refused hHigh 128 3 77)
  , mintCase "finish: the run a bind of non-bytes opened" Accept $
      let h = scriptHashOf 3 "\x01\x02\x03" in finishTx h (initialRun h 3 "\x01\x02\x03") (refused h 3 1 0)
  , mintCase "finish: a run still decoding" Reject $ finishTx hLow (runDatum hLow 3 3 20 25 (machine 8 9 False (Constr 2 []))) (decoded hLow 3 0 termRoot 0)
  , mintCase "finish: a run in its final padding" Reject $ finishTx hLow (runDatum hLow 3 3 20 25 (machine 8 9 False (Constr 17 [B termRoot]))) (decoded hLow 3 0 termRoot 0)
  , mintCase "finish: no run spent" Reject $ finish {inputs = [walletIn], redeemers = [(Minting policyCs, Constr 1 [I 0])]}
  , mintCase "finish: two runs spent" Reject $
      finish
        { inputs = finish.inputs <> [TxInInfo otherRef (ownOut (runName hHigh) (doneRun hHigh 9 False))]
        , redeemers = finish.redeemers <> [(Spending otherRef, Constr 1 [])]
        }
  , mintCase "finish: a second input at the script under a stake key" Reject $
      finish
        { inputs = finish.inputs <> [TxInInfo otherRef (TxOut stakedOwn (adaValue 2_000_000) (inline (I 0)) Nothing)]
        , redeemers = finish.redeemers <> [(Spending otherRef, Constr 1 [])]
        }
  , mintCase "finish: a run without its token" Reject $ onInput runRef (withValue (adaValue 5_000_000)) finish
  , mintCase "finish: a run holding a second token of this policy" Reject $ onInput runRef (withValue (ownValue [runName hLow, hHigh])) finish
  , mintCase "finish: a run under the token of another hash" Reject $ onInput runRef (withValue (ownValue [runName hHigh])) finish
  , mintCase "finish: a run datum by hash" Reject $ onInput runRef byHash finish
  , mintCase "finish: no burn" Reject $ finish {mint = [(policyCs, tok hLow, 1)]}
  , mintCase "finish: no record token" Reject $ finish {mint = [(policyCs, tok (runName hLow), -1)]}
  , mintCase "finish: a third token" Reject $ finish {mint = finish.mint <> [(policyCs, tok "zz", 1)]}
  , mintCase "finish: the record of another phase-2 class" Reject $ finishRecord (decoded hLow 3 0 termRoot 11)
  , mintCase "finish: the record of another program version" Reject $ finishRecord (decoded hLow 3 1 termRoot 0)
  , mintCase "finish: the record of another term root" Reject $ finishRecord (decoded hLow 3 0 (bs 32 1) 0)
  , mintCase "finish: the record of another language" Reject $ finishRecord (decoded hLow 128 0 termRoot 0)
  , mintCase "finish: the record of another script hash" Reject $ finishRecord (decoded hHigh 3 0 termRoot 0)
  , mintCase "finish: the record with a sixth field" Reject $ finishRecord (extraField (decoded hLow 3 0 termRoot 0))
  , mintCase "finish: a refused record for a decoded run" Reject $ finishRecord (refused hLow 3 0 0)
  , mintCase "finish: a decoded record for a refused run" Reject $
      finishTx hHigh (runDatum hHigh 128 3 20 25 refusedMachine) (decoded hHigh 128 (-1) termRoot 3)
  , mintCase "finish: a refused record of another offset" Reject $
      finishTx hHigh (runDatum hHigh 128 3 20 25 refusedMachine) (refused hHigh 128 3 78)
  , mintCase "finish: a refused record of another class" Reject $
      finishTx hHigh (runDatum hHigh 128 3 20 25 refusedMachine) (refused hHigh 128 4 77)
  , mintCase "finish: a refused record with a fifth field" Reject $
      finishTx hHigh (runDatum hHigh 128 3 20 25 refusedMachine) (extraField (refused hHigh 128 3 77))
  , mintCase "finish: the record by hash" Reject $ onOutput 0 byHash finish
  , mintCase "finish: the record at a staked address" Reject $ onOutput 0 (withAddress stakedOwn) finish
  , mintCase "finish: the record at another script" Reject $ onOutput 0 (withAddress otherAddr) finish
  , mintCase "finish: the record with a reference script" Reject $ onOutput 0 withScript finish
  , mintCase "finish: the record token paid elsewhere" Reject $
      finish {outputs = [withValue (adaValue 5_000_000) (ownOut hLow (decoded hLow 3 0 termRoot 0)), walletOut {txOutValue = value 3_000_000 [(policyCs, tok hLow, 1)]}]}
  , mintCase "finish: record_output -1" Reject $ setRedeemer (Minting policyCs) (Constr 1 [I (-1)]) finish
  , mintCase "finish: record_output past the end" Reject $ setRedeemer (Minting policyCs) (Constr 1 [I 1]) finish
  , mintCase
      "finish: a redeemer with a second field"
      (ShapeOnly "the port reads record_output; a second field reaches no check and no output")
      $ setRedeemer (Minting policyCs) (Constr 1 [I 0, I 7]) finish
  , mintCase
      "finish: a spent run with a seventh field"
      (ShapeOnly "the port reads the run's hash, language and machine at positions 0, 1 and 5; a seventh field changes no decision and reaches no output")
      $ finishRun (extraField (doneRun hLow 9 False))
  , mintCase
      "finish: a spent run whose flat start is bytes"
      (ShapeOnly "the finish reads no flat start, flat length or byte length; the record holds none of them")
      $ finishRun (setField 2 (B "x") (doneRun hLow 9 False))
  , mintCase
      "finish: a spent machine whose stack root is an integer"
      (ShapeOnly "the finish reads the machine's version, open-term flag and control only; the record holds none of the other fields")
      $ finishRun (runDatum hLow 3 3 20 25 (setField 5 (I 0) (doneMachine 9 False)))
  , mintCase
      "finish: an unavailable run whose open-term flag is an integer"
      (ShapeOnly "an unavailable version records class 5 whatever the flag, so the port does not read it; Aiken's cast of the run refuses it")
      $ finishTx hLow (runDatum hLow 3 3 20 25 (setField 4 (I 5) (doneMachine 10 False))) (decoded hLow 3 (-1) termRoot 5)
  ]

-- * Spend: Walk

-- | The spent machine (Aiken casts it: it must be a machine) and three more
-- states; the coordinator reads the states the links reach only by hash.
m0, m1, m2, m3 :: Data
m0 = machine 0 0 False (Constr 2 [])
m1 = machine 8 0 False (Constr 3 [B (bs 32 0x31)])
m2 = I 2
m3 = Constr 9 [B "any state"]

stakeRedeemer :: Data -> [Data] -> Data
stakeRedeemer run links = Constr 0 [run, List links, List [I 0], List []]

walkRun :: Data
walkRun = runDatum hLow 3 3 20 25 m0

-- | A walk whose stakers pass these links, writing the successor at @end@.
walkTx :: [(ByteString, [Data])] -> Data -> Tx
walkTx chains end =
  emptyTx
    { inputs = [runIn hLow walkRun, walletIn]
    , outputs = [ownOut (runName hLow) (runDatum hLow 3 3 20 25 end)]
    , withdrawals = [(scriptCred s, 0) | (s, _) <- chains]
    , redeemers = (Spending runRef, Constr 0 [I 0]) : [(Rewarding (scriptCred s), stakeRedeemer (refData runRef) ls) | (s, ls) <- chains]
    }

-- | The honest walk: the term staker steps m0 to m1.
walk :: Tx
walk = walkTx [(staker 0, [link 0 m0 m1])] m1

spendCase :: String -> Expect -> Tx -> Case
spendCase name expect tx = Case name stakerParams (spendingContext tx runRef) expect

walkSuccessor :: Data -> Tx
walkSuccessor d = onOutput 0 (withDatum d) walk

walkCases :: [Case]
walkCases =
  [ spendCase "walk: one segment" Accept walk
  , spendCase "walk: three stakers interleaved, an empty one and an outsider, run at output 1" Accept $
      let tx = walkTx [(staker 0, [link 0 m0 m1, link 2 m2 m3]), (staker 2, [link 1 m1 m2]), (staker 5, [])] m3
       in tx
            { outputs = walletOut : tx.outputs
            , withdrawals = tx.withdrawals <> [(scriptCred outsiderH, 0)]
            , redeemers = setOutput 1 tx.redeemers <> [(Rewarding (scriptCred outsiderH), I 5)]
            }
  , spendCase "walk: a no-op link, then a step" Accept $ walkTx [(staker 1, [link 0 m0 m0, link 1 m0 m1])] m1
  , spendCase "walk: the last staker carries the first link" Accept $ walkTx [(staker 0, [link 1 m1 m2]), (staker 5, [link 0 m0 m1])] m2
  , spendCase "walk: a staker redeemer of another constructor" Accept $
      setRedeemer (Rewarding (scriptCred (staker 0))) (Constr 4 [refData runRef, List [link 0 m0 m1]]) walk
  , spendCase "walk: beside a mint of this policy (the spend does not read the mint)" Accept $
      walk {mint = [(policyCs, tok "zz", 1)], redeemers = walk.redeemers <> [(Minting policyCs, Constr 1 [I 0])]}
  , spendCase "walk: no staker, the machine unchanged" Reject $ walkTx [] m0
  , spendCase "walk: a staker with no links, the machine unchanged" Reject $ walkTx [(staker 3, [])] m0
  , spendCase "walk: a chain back to the spent machine" Reject $ walkTx [(staker 0, [link 0 m0 m1, link 1 m1 m0])] m0
  , spendCase "walk: a first link from another machine" Reject $ walkTx [(staker 0, [link 0 m1 m2])] m2
  , spendCase "walk: a broken chain" Reject $ walkTx [(staker 0, [link 0 m0 m1]), (staker 1, [link 1 m2 m3])] m3
  , spendCase "walk: a gap" Reject $ walkTx [(staker 0, [link 0 m0 m1, link 2 m1 m2])] m2
  , spendCase "walk: a chain from position 1" Reject $ walkTx [(staker 0, [link 1 m0 m1])] m1
  , spendCase "walk: one position in two stakers" Reject $ walkTx [(staker 0, [link 0 m0 m1]), (staker 1, [link 0 m0 m1])] m1
  , spendCase "walk: a staker's links out of order" Reject $ walkTx [(staker 0, [link 1 m1 m2, link 0 m0 m1])] m2
  , spendCase "walk: a link left after a gap" Reject $ walkTx [(staker 0, [link 0 m0 m1]), (staker 1, [link 5 m1 m2])] m1
  , spendCase "walk: links naming another input" Reject $
      setRedeemer (Rewarding (scriptCred (staker 0))) (stakeRedeemer (refData feeRef) [link 0 m0 m1]) walk
  , spendCase "walk: links naming another index of the run's transaction" Reject $
      setRedeemer (Rewarding (scriptCred (staker 0))) (stakeRedeemer (refData (TxOutRef (txIdOf 0x72) 1)) [link 0 m0 m1]) walk
  , spendCase "walk: links naming the run with a third field" Reject $
      setRedeemer (Rewarding (scriptCred (staker 0))) (stakeRedeemer (extraField (refData runRef)) [link 0 m0 m1]) walk
  , spendCase "walk: links naming the run under constructor 1" Reject $
      setRedeemer (Rewarding (scriptCred (staker 0))) (stakeRedeemer (retag 1 (refData runRef)) [link 0 m0 m1]) walk
  , spendCase "walk: a second staker naming another run" Reject $
      let tx = walkTx [(staker 0, [link 0 m0 m1]), (staker 1, [])] m1
       in setRedeemer (Rewarding (scriptCred (staker 1))) (stakeRedeemer (refData otherRef) []) tx
  , spendCase "walk: the links under an outsider's withdrawal" Reject $
      walk
        { withdrawals = [(scriptCred outsiderH, 0)]
        , redeemers = [(Spending runRef, Constr 0 [I 0]), (Rewarding (scriptCred outsiderH), stakeRedeemer (refData runRef) [link 0 m0 m1])]
        }
  , spendCase "walk: the links under a mint of a staker's hash" Reject $
      walk
        { withdrawals = []
        , mint = [(cs (staker 0), tok "x", 1)]
        , redeemers = [(Spending runRef, Constr 0 [I 0]), (Minting (cs (staker 0)), stakeRedeemer (refData runRef) [link 0 m0 m1])]
        }
  , spendCase "walk: a link whose position is bytes" Reject $
      walkTx [(staker 0, [Constr 0 [B "0", B (mh m0), B (mh m1)]])] m1
  , spendCase "walk: a link whose end is an integer" Reject $
      walkTx [(staker 0, [link 0 m0 m1, Constr 0 [I 1, B (mh m1), I 2]])] m1
  , spendCase "walk: a link whose from is not bytes" Reject $ walkTx [(staker 0, [Constr 0 [I 0, I 5, B (mh m1)]])] m1
  , spendCase "walk: a link with two fields" Reject $ walkTx [(staker 0, [Constr 0 [I 0, B (mh m0)]])] m1
  , spendCase "walk: a staker's links that are not a list" Reject $
      let tx = walkTx [(staker 0, [link 0 m0 m1]), (staker 4, [])] m1
       in setRedeemer (Rewarding (scriptCred (staker 4))) (Constr 0 [refData runRef, I 0]) tx
  , spendCase "walk: a staker redeemer with one field" Reject $
      let tx = walkTx [(staker 0, [link 0 m0 m1]), (staker 4, [])] m1
       in setRedeemer (Rewarding (scriptCred (staker 4))) (Constr 0 [refData runRef]) tx
  , spendCase "walk: a staker redeemer that is not a constructor" Reject $
      let tx = walkTx [(staker 0, [link 0 m0 m1]), (staker 4, [])] m1
       in setRedeemer (Rewarding (scriptCred (staker 4))) (I 0) tx
  , spendCase "walk: the successor short of the chain's end" Reject $ walkTx [(staker 0, [link 0 m0 m1, link 1 m1 m2])] m1
  , spendCase "walk: the successor with another script hash" Reject $ walkSuccessor (runDatum hHigh 3 3 20 25 m1)
  , spendCase "walk: the successor with another language" Reject $ walkSuccessor (runDatum hLow 128 3 20 25 m1)
  , spendCase "walk: the successor with another flat start" Reject $ walkSuccessor (runDatum hLow 3 4 20 25 m1)
  , spendCase "walk: the successor with another flat length" Reject $ walkSuccessor (runDatum hLow 3 3 21 25 m1)
  , spendCase "walk: the successor with another byte length" Reject $ walkSuccessor (runDatum hLow 3 3 20 26 m1)
  , spendCase "walk: the successor with a seventh field" Reject $ walkSuccessor (extraField (runDatum hLow 3 3 20 25 m1))
  , spendCase "walk: the successor of constructor 1" Reject $ walkSuccessor (retag 1 (runDatum hLow 3 3 20 25 m1))
  , spendCase "walk: the successor by hash" Reject $ onOutput 0 byHash walk
  , spendCase "walk: the successor at a staked address" Reject $ onOutput 0 (withAddress stakedOwn) walk
  , spendCase "walk: the successor at another script" Reject $ onOutput 0 (withAddress otherAddr) walk
  , spendCase "walk: the successor with a reference script" Reject $ onOutput 0 withScript walk
  , spendCase "walk: the successor without the token" Reject $ onOutput 0 (withValue (adaValue 5_000_000)) walk
  , spendCase "walk: the successor with a second token of this policy" Reject $ onOutput 0 (withValue (ownValue [runName hLow, hLow])) walk
  , spendCase "walk: run_output -1" Reject $ setRedeemer (Spending runRef) (Constr 0 [I (-1)]) walk
  , spendCase "walk: run_output past the end" Reject $ setRedeemer (Spending runRef) (Constr 0 [I 1]) walk
  , spendCase "walk: run_output naming another output" Reject $ setRedeemer (Spending runRef) (Constr 0 [I 1]) walk {outputs = walk.outputs <> [walletOut]}
  , spendCase "walk: a spent run without its token" Reject $ onInput runRef (withValue (adaValue 5_000_000)) walk
  , spendCase "walk: a spent run holding its token twice" Reject $ onInput runRef (withValue (value 5_000_000 [(policyCs, tok (runName hLow), 2)])) walk
  , spendCase "walk: a spent run under the token of another hash" Reject $ onInput runRef (withValue (ownValue [runName hHigh])) walk
  , spendCase "walk: a spent run datum by hash" Reject $ onInput runRef byHash walk
  , spendCase "walk: two runs spent" Reject $
      walk
        { inputs = walk.inputs <> [TxInInfo otherRef (ownOut (runName hHigh) (runDatum hHigh 3 3 20 25 m0))]
        , redeemers = walk.redeemers <> [(Spending otherRef, Constr 0 [I 0])]
        }
  , spendCase "walk: a second input at the script under a stake key" Reject $
      walk
        { inputs = walk.inputs <> [TxInInfo otherRef (TxOut stakedOwn (adaValue 2_000_000) (inline (I 0)) Nothing)]
        , redeemers = walk.redeemers <> [(Spending otherRef, Constr 1 [])]
        }
  , spendCase
      "walk: a redeemer with a second field"
      (ShapeOnly "the port reads run_output; a second field reaches no check and no output")
      $ setRedeemer (Spending runRef) (Constr 0 [I 0, I 7]) walk
  , spendCase
      "walk: a spent run with a seventh field"
      (ShapeOnly "the port reads the run's six fields by position and writes a successor of exactly six; a seventh reaches no output")
      $ onInput runRef (withDatum (extraField walkRun)) walk
  , spendCase
      "walk: a spent machine of another shape"
      (ShapeOnly "the walk reads the spent machine only as the preimage of the hash the first link must start from; no field of it is read or written")
      $ let odd = Constr 0 [B "not a machine"]
            tx = walkTx [(staker 0, [link 0 odd m1])] m1
         in onInput runRef (withDatum (runDatum hLow 3 3 20 25 odd)) tx
  , spendCase
      "walk: a link with a fourth field"
      (ShapeOnly "the port reads a link's position, from and to; no script reads a fourth field")
      $ walkTx [(staker 0, [extraField (link 0 m0 m1)])] m1
  ]
  where
    setOutput n rs = [(p, if p == Spending runRef then Constr 0 [I n] else r) | (p, r) <- rs]

-- | The finish transaction, run through the spend handler.
closeCases :: [Case]
closeCases =
  [ spendCase "close: a finished run beside its finish" Accept finish
  , spendCase "close: a refused run beside its finish, record at output 1" Accept $
      let tx = finishTx hHigh (runDatum hHigh 128 3 20 25 refusedMachine) (refused hHigh 128 3 77)
       in setRedeemer (Minting policyCs) (Constr 1 [I 1]) tx {outputs = walletOut : tx.outputs}
  , spendCase "close: no burn" Reject $ finish {mint = [], redeemers = [(Spending runRef, Constr 1 [])]}
  , spendCase "close: the burn of the run's name under another policy" Reject $
      finish {mint = [(cs otherH, tok (runName hLow), -1)], redeemers = [(Minting (cs otherH), Constr 1 [I 0]), (Spending runRef, Constr 1 [])]}
  , spendCase "close: the burn of another run's token" Reject $ finish {mint = [(policyCs, tok hLow, 1), (policyCs, tok (runName hHigh), -1)]}
  , spendCase "close: a burn of two" Reject $ finish {mint = [(policyCs, tok hLow, 1), (policyCs, tok (runName hLow), -2)]}
  , spendCase "close: a spent run without its token" Reject $ onInput runRef (withValue (adaValue 5_000_000)) finish
  , spendCase "close: a spent record" Reject $
      onInput runRef (\o -> (withDatum (decoded hLow 3 0 termRoot 0) o) {txOutValue = ownValue [hLow]}) finish
  , spendCase "close: a spent refused record" Reject $
      onInput runRef (\o -> (withDatum (refused hLow 3 3 77) o) {txOutValue = ownValue [hLow]}) finish
  , spendCase
      "close: a redeemer with a field"
      (ShapeOnly "Close has no field; the port reads none, so a field reaches no check and no output")
      $ setRedeemer (Spending runRef) (Constr 1 [I 7]) finish
  , spendCase
      "close: a spent run whose language is bytes"
      (ShapeOnly "the close reads the run's hash alone, for the token's name; no other field reaches a check or an output")
      $ finishRun (setField 1 (B "x") (doneRun hLow 9 False))
  ]

spendCases :: [Case]
spendCases = walkCases <> closeCases

mintCases :: [Case]
mintCases = bindCases <> finishCases

-- * Purposes the validator does not handle

purposeCases :: [Case]
purposeCases =
  [ Case
      "rewarding"
      stakerParams
      ( rewardingContext
          emptyTx
            { inputs = [walletIn]
            , withdrawals = [(scriptCred policyH, 0)]
            , redeemers = [(Rewarding (scriptCred policyH), Constr 0 [I 0])]
            }
          (scriptCred policyH)
      )
      Reject
  , Case
      "certifying"
      stakerParams
      ( certifyingContext
          emptyTx
            { inputs = [walletIn]
            , certs = [TxCertRegStaking (scriptCred policyH) Nothing]
            , redeemers = [(Certifying 0 (TxCertRegStaking (scriptCred policyH) Nothing), Constr 0 [I 0])]
            }
          0
      )
      Reject
  ]
