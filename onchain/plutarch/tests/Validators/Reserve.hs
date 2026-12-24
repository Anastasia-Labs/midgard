module Validators.Reserve (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, nub, sortOn)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins (serialiseData)
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

hash28 :: Word8 -> BuiltinByteString
hash28 = bytes 28

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

hubHash, reserveHash, observerHash, withdrawalHash, depositHash, retireHash, userHash, tokHash, feeHash, operatorHash, otherHash :: BuiltinByteString
hubHash = hash28 0x11
reserveHash = hash28 0x33
observerHash = hash28 0x34
withdrawalHash = hash28 0x52
depositHash = hash28 0x51
retireHash = hash28 0x55
userHash = hash28 0x66
tokHash = hash28 0xaa
feeHash = hash28 0x54
operatorHash = hash28 0x77
otherHash = hash28 0x99

hubCs, withdrawalCs, depositCs, tokCs, feeCs, observerCs :: CurrencySymbol
hubCs = CurrencySymbol hubHash
withdrawalCs = CurrencySymbol withdrawalHash
depositCs = CurrencySymbol depositHash
tokCs = CurrencySymbol tokHash
feeCs = CurrencySymbol feeHash
observerCs = CurrencySymbol observerHash

tokName, tok2Name, hubName :: TokenName
tokName = TokenName "tok"
tok2Name = TokenName "tol"
hubName = TokenName "MIDGARD_HUB_ORACLE"

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

reserveAddress, stakedReserveAddress, userAddress :: Address
reserveAddress = scriptAddress reserveHash
stakedReserveAddress = Address (ScriptCredential (ScriptHash reserveHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash userHash))))
userAddress = Address (PubKeyCredential (PubKeyHash userHash)) Nothing

observerCred, retireCred, reserveCred :: Credential
observerCred = ScriptCredential (ScriptHash observerHash)
retireCred = ScriptCredential (ScriptHash retireHash)
reserveCred = ScriptCredential (ScriptHash reserveHash)

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

reserveRef :: Integer -> TxOutRef
reserveRef = refAt 0x01

hubRef, otherRefInput, walletRef, lateWalletRef :: TxOutRef
hubRef = refAt 0x03 0
otherRefInput = refAt 0x02 0
walletRef = refAt 0x00 7
lateWalletRef = refAt 0xf0 0

-- | `hub.Datum`, 24 fields: withdrawal is field 8, reserve_addr 20, fee_accounts 22.
hubDatumWith :: Address -> Data
hubDatumWith = hubDatumNaming . toData

-- | A hub datum whose field 20, the reserve address, is the given data.
hubDatumNaming :: Data -> Data
hubDatumNaming reserve =
  Constr 0 $
    fmap bData [hash28 0x44, hash28 0x45, hash28 0x46, hash28 0x47, hash28 0x48, hash28 0x49, hash28 0x50, depositHash, withdrawalHash, hash28 0x53]
      <> fmap toData (replicate 7 reserveAddress)
      <> [toData (scriptAddress depositHash), toData (scriptAddress withdrawalHash), toData reserveAddress, reserve, bData observerHash, bData feeHash, toData (scriptAddress feeHash)]

hubOut :: Data -> TxOut
hubOut d = TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline d) Nothing

hubIn :: TxInInfo
hubIn = TxInInfo hubRef (hubOut (hubDatumWith reserveAddress))

withHub :: TxOut -> Tx -> Tx
withHub out tx = tx {referenceInputs = [TxInInfo hubRef out]}

reserveOut :: Value -> TxOut
reserveOut v = TxOut reserveAddress v NoOutputDatum Nothing

reserveIn :: Integer -> Value -> TxInInfo
reserveIn i v = TxInInfo (reserveRef i) (reserveOut v)

userOut :: Value -> TxOut
userOut v = TxOut userAddress v NoOutputDatum Nothing

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (userOut (adaValue 4_000_000))

ada :: Integer -> Value
ada = adaValue

adaTok :: Integer -> Integer -> Value
adaTok l q = value l [(tokCs, tokName, q)]

-- | `mk_packed_value`: names "token_" followed by the index as 4 bytes, 10 of each.
packed :: Integer -> Integer -> [(CurrencySymbol, TokenName, Integer)]
packed from to = [(tokCs, TokenName (toBuiltin ("token_" <> be4 i)), 10) | i <- [from .. to]]
  where
    be4 i = BS.pack [fromIntegral (i `div` 16_777_216), fromIntegral (i `div` 65_536 `mod` 256), fromIntegral (i `div` 256 `mod` 256), fromIntegral (i `mod` 256)]

{- | Adds the redeemers the ledger requires (L17) that the description leaves
out: one for every spent script input, minted policy and script withdrawal.
The reserve observer reads none of them, but walks past them.
-}
complete :: Tx -> Tx
complete tx = tx {redeemers = tx.redeemers <> [(p, Constr 0 []) | p <- needed, p `notElem` (fst <$> tx.redeemers)]}
  where
    needed =
      [Spending (txInInfoOutRef i) | i <- tx.inputs, ScriptCredential _ <- [addressCredential (txOutAddress (txInInfoResolved i))]]
        <> nub [Minting cs | (cs, _, _) <- tx.mint]
        <> [Rewarding c | (c@(ScriptCredential _), _) <- tx.withdrawals]

-- | The position of an input among the transaction's inputs, in ledger order.
inputIndex :: Tx -> TxOutRef -> Integer
inputIndex tx ref = toInteger . fromMaybe (error "no such input") $ elemIndex ref (txInInfoOutRef <$> sortOn txInInfoOutRef tx.inputs)

-- | The position of a purpose in the transaction's redeemer map, in ledger order.
redeemerIndex :: Tx -> ScriptPurpose -> Integer
redeemerIndex tx purpose =
  toInteger . fromMaybe (error "no such redeemer") $
    elemIndex purpose (fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx)))

{- | A voting or a proposing context. 'Testing.Tx' models neither, so the vote
or the proposal, and its redeemer (last, L10), are added to the transaction
here by hand.
-}
votingContext, proposingContext :: Tx -> Credential -> Data -> ScriptContext
votingContext tx cred r =
  let voter = DRepVoter (DRepCredential cred)
      base = txInfo (complete tx)
   in ScriptContext
        base
          { txInfoVotes = AssocMap.singleton voter (AssocMap.singleton (GovernanceActionId (TxId (bytes 32 0x0e)) 0) VoteYes)
          , txInfoRedeemers = AssocMap.unsafeFromList (AssocMap.toList (txInfoRedeemers base) <> [(Voting voter, Redeemer (dataToBuiltinData r))])
          }
        (Redeemer (dataToBuiltinData r))
        (VotingScript voter)
proposingContext tx cred r =
  let guardrail = case cred of
        ScriptCredential h -> h
        PubKeyCredential _ -> error "a guardrail is a script"
      proposal = ProposalProcedure (Lovelace 100_000_000_000) (PubKeyCredential (PubKeyHash userHash)) (TreasuryWithdrawals (AssocMap.singleton (PubKeyCredential (PubKeyHash userHash)) (Lovelace 1)) (Just guardrail))
      base = txInfo (complete tx)
   in ScriptContext
        base
          { txInfoProposalProcedures = [proposal]
          , txInfoRedeemers = AssocMap.unsafeFromList (AssocMap.toList (txInfoRedeemers base) <> [(Proposing 0 proposal, Redeemer (dataToBuiltinData r))])
          }
        (Redeemer (dataToBuiltinData r))
        (ProposingScript 0 proposal)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "reserve"
    [ differentialPort ledger "reserve.spend.spend" spendCases
    , differentialPort ledger "reserve.spend.else" spendElseCases
    , differentialPort ledger "reserve.withdraw.withdraw" observerCases
    , differentialPort ledger "reserve.withdraw.publish" publishCases
    , differentialPort ledger "reserve.withdraw.else" observerElseCases
    ]

-- Spend ------------------------------------------------------------------------

spendTx :: Tx
spendTx =
  emptyTx
    { inputs = [reserveIn 0 (ada 5_000_000), walletIn walletRef]
    , withdrawals = [(observerCred, 0)]
    }

spendParams :: [Data]
spendParams = [bData observerHash]

spendCase :: String -> Expect -> Tx -> Case
spendCase label verdict tx =
  Case {name = label, params = spendParams, scriptContext = spendingContext (complete tx) (reserveRef 0), expect = verdict}

spendCases :: [Case]
spendCases =
  [ spendCase "observer withdraws zero" Accept spendTx
  , spendCase
      "observer among other script and key withdrawals"
      Accept
      spendTx {withdrawals = [(PubKeyCredential (PubKeyHash userHash), 3), (ScriptCredential (ScriptHash (hash28 0x40)), 0), (observerCred, 0), (ScriptCredential (ScriptHash (hash28 0xf0)), 0)]}
  , spendCase
      "one of several reserve inputs"
      Accept
      spendTx {inputs = [reserveIn 2 (ada 5_000_000), reserveIn 0 (ada 5_000_000), reserveIn 1 (ada 5_000_000)]}
  , spendCase
      "reserve input at a staked reserve address"
      Accept
      spendTx {inputs = [TxInInfo (reserveRef 0) (TxOut stakedReserveAddress (ada 5_000_000) NoOutputDatum Nothing)]}
  , spendCase "any redeemer" Accept spendTx {redeemers = [(Spending (reserveRef 0), B "anything")]}
  , spendCase "no withdrawal" Reject spendTx {withdrawals = []}
  , spendCase "observer withdraws a non-zero amount" Reject spendTx {withdrawals = [(observerCred, 1)]}
  , spendCase
      "only other scripts and keys withdraw"
      Reject
      spendTx {withdrawals = [(ScriptCredential (ScriptHash (hash28 0x40)), 0), (PubKeyCredential (PubKeyHash observerHash), 0)]}
  , spendCase
      "reserve input with an inline datum"
      Reject
      spendTx {inputs = [TxInInfo (reserveRef 0) (TxOut reserveAddress (ada 5_000_000) (inline (I 1)) Nothing), walletIn walletRef]}
  , spendCase
      "reserve input with a datum hash"
      Reject
      spendTx
        { inputs = [TxInInfo (reserveRef 0) (TxOut reserveAddress (ada 5_000_000) (OutputDatumHash someHash) Nothing), walletIn walletRef]
        , datums = [(someHash, Datum (dataToBuiltinData (I 1)))]
        }
  ]
  where
    someHash = DatumHash (bytes 32 0x0d)

spendElseCases :: [Case]
spendElseCases =
  [ elseCase "minting purpose" $ mintingContext (complete spendTx {mint = [(reserveCs, TokenName "x", 1)]}) reserveCs
  , elseCase "rewarding purpose" $ rewardingContext (complete spendTx {withdrawals = [(reserveCred, 0), (observerCred, 0)]}) reserveCred
  , elseCase "certifying purpose" $ certifyingContext (complete spendTx {certs = [cert], redeemers = [(Certifying 0 cert, I 0)]}) 0
  , elseCase "voting purpose" $ votingContext spendTx reserveCred (I 0)
  , elseCase "proposing purpose" $ proposingContext spendTx reserveCred (I 0)
  ]
  where
    reserveCs = CurrencySymbol reserveHash
    cert = TxCertRegStaking reserveCred Nothing
    elseCase label ctx = Case {name = label, params = spendParams, scriptContext = ctx, expect = Reject}

-- Observer -----------------------------------------------------------------------

observerParams :: [Data]
observerParams = [bData hubHash, bData retireHash]

observerCase :: String -> Expect -> Data -> Tx -> Case
observerCase label verdict r tx =
  Case
    { name = label
    , params = observerParams
    , scriptContext = rewardingContext (complete (withObserverRedeemer r tx)) observerCred
    , expect = verdict
    }

withObserverRedeemer :: Data -> Tx -> Tx
withObserverRedeemer r tx = tx {redeemers = (Rewarding observerCred, r) : [p | p@(purpose, _) <- tx.redeemers, purpose /= Rewarding observerCred]}

-- | A value as a redeemer writes it: one asset per policy, the Ada entry first unless zero.
valueData :: Integer -> [(CurrencySymbol, TokenName, Integer)] -> Data
valueData lovelace assets =
  Map $
    [(B "", Map [(B "", I lovelace)]) | lovelace /= 0]
      <> [(bData cs, Map [(bData tn, I q)]) | (CurrencySymbol cs, TokenName tn, q) <- assets]

ints :: [Integer] -> Data
ints = List . fmap I

directR :: Integer -> Data -> [Integer] -> Data
directR hub deficit indices = Constr 0 [I hub, deficit, ints indices]

consolidateR :: Integer -> [Integer] -> Data
consolidateR hub indices = Constr 1 [I hub, ints indices]

claimR :: Integer -> Integer -> Integer -> Integer -> [Integer] -> Data
claimR hub feeIn feeRed fee indices = Constr 2 [I hub, I feeIn, I feeRed, I fee, ints indices]

withExtraField :: Data -> Data
withExtraField = \case
  Constr i fs -> Constr i (fs <> [I 9])
  d -> d

observerCases :: [Case]
observerCases = directCases <> consolidateCases <> claimCases

-- The hub oracle UTxO, for each arm.
hubCases :: String -> Data -> Tx -> [Case]
hubCases arm r tx =
  [ observerCase (arm <> ": hub token at another address") Reject r (withHub (hubOut hubDatum) {txOutAddress = scriptAddress otherHash} tx)
  , observerCase (arm <> ": hub UTxO holds another token") Reject r (withHub (hubOut hubDatum) {txOutValue = value 2_000_000 [(hubCs, hubName, 1), (tokCs, tokName, 1)]} tx)
  , observerCase (arm <> ": hub UTxO holds only lovelace") Reject r (withHub (hubOut hubDatum) {txOutValue = ada 2_000_000} tx)
  , observerCase (arm <> ": hub UTxO holds two hub tokens") Reject r (withHub (hubOut hubDatum) {txOutValue = value 2_000_000 [(hubCs, hubName, 2)]} tx)
  , observerCase (arm <> ": hub policy token of another name") Reject r (withHub (hubOut hubDatum) {txOutValue = value 2_000_000 [(hubCs, TokenName "MIDGARD_HUB_ORACLF", 1)]} tx)
  , observerCase (arm <> ": hub policy holds another name too") Reject r (withHub (hubOut hubDatum) {txOutValue = value 2_000_000 [(hubCs, hubName, 1), (hubCs, TokenName "A", 1)]} tx)
  , observerCase (arm <> ": hub datum of another constructor") Reject r (withHub (hubOut (Constr 1 hubFields)) tx)
  , observerCase
      (arm <> ": hub datum by hash")
      Reject
      r
      (withHub (hubOut hubDatum) {txOutDatum = OutputDatumHash hubHashD} tx) {datums = [(hubHashD, Datum (dataToBuiltinData hubDatum))]}
  ]
  where
    hubDatum = hubDatumWith reserveAddress
    hubFields = case hubDatum of
      Constr _ fs -> fs
      _ -> []
    hubHashD = DatumHash (bytes 32 0x0c)

-- Direct withdrawal ----------------------------------------------------------------

directPayout :: Data
directPayout = Constr 0 []

refundInvalid :: Data
refundInvalid = Constr 1 [Constr 0 []]

-- | `WithdrawalRetirementItem { funds_output_index, block_index, external_reference_index, proof, purpose }`
item :: Integer -> Data -> Data
item funds purpose = Constr 0 [I funds, I 0, Constr 1 [], List [], purpose]

-- | `retirement.Args { hub_reference_index, SettleWithdrawals { 1, segments, items, [] } }`
retireArgsWith :: Integer -> Integer -> Integer -> [Data] -> Data
retireArgsWith argsTag hub actionTag items =
  Constr argsTag [I hub, Constr actionTag [I 1, List [Constr 0 [I 0, I 0, List [I 1]]], List items, List []]]

retireArgs :: [Data] -> Data
retireArgs = retireArgsWith 0 0 1

directTx :: [TxInInfo] -> [TxOut] -> [Data] -> Tx
directTx ins outs items =
  emptyTx
    { inputs = ins
    , outputs = outs
    , referenceInputs = [hubIn]
    , mint = [(withdrawalCs, TokenName "\x01", -1)]
    , withdrawals = [(observerCred, 0), (retireCred, 0)]
    , redeemers = [(Rewarding retireCred, retireArgs items)]
    }

-- | The Aiken test `direct_withdrawal_accepts_multi_input_exact_and_unsorted_change_outputs`.
multiTx :: Tx
multiTx =
  directTx
    [reserveIn 0 (ada 20_000_000), reserveIn 1 (adaTok 15_000_000 50), reserveIn 2 (adaTok 15_000_000 50)]
    [reserveOut (adaTok 10_000_000 30), userOut (adaTok 30_000_000 40), reserveOut (adaTok 10_000_000 30)]
    [item 1 directPayout]

multiR :: Data
multiR = directR 0 (valueData 30_000_000 [(tokCs, tokName, 40)]) [2, 0]

simpleTx :: Tx
simpleTx =
  directTx
    [reserveIn 0 (ada 20_000_000)]
    [reserveOut (ada 10_000_000), userOut (ada 10_000_000)]
    [item 1 directPayout]

simpleR :: Data
simpleR = directR 0 (valueData 10_000_000 []) [0]

withRetire :: Data -> Tx -> Tx
withRetire args tx = tx {redeemers = (Rewarding retireCred, args) : [p | p@(purpose, _) <- tx.redeemers, purpose /= Rewarding retireCred]}

directCases :: [Case]
directCases =
  [ observerCase "direct: three inputs, unsorted change outputs" Accept multiR multiTx
  , observerCase
      "direct: zero change"
      Accept
      (directR 0 (valueData 10_000_000 []) [])
      (directTx [reserveIn 0 (ada 10_000_000)] [userOut (ada 10_000_000)] [item 0 directPayout])
  , observerCase
      "direct: dust top-up of the change"
      Accept
      (directR 0 (valueData 10_000_000 []) [0])
      (directTx [reserveIn 0 (ada 10_500_000)] [reserveOut (ada 1_500_000), userOut (ada 10_000_000)] [item 1 directPayout])
  , observerCase
      "direct: token-only deficit"
      Accept
      (directR 0 (valueData 0 [(tokCs, tokName, 60)]) [0])
      (directTx [reserveIn 0 (adaTok 5_000_000 100)] [reserveOut (adaTok 5_000_000 40), userOut (adaTok 5_000_000 60)] [item 1 directPayout])
  , observerCase
      "direct: reserve inputs among wallet inputs, hub second"
      Accept
      (directR 1 (valueData 12_000_000 []) [3, 1])
      ( withRetire
          (retireArgsWith 0 1 1 [item 0 directPayout, item 2 refundInvalid])
          (directTx
              [walletIn walletRef, reserveIn 4 (ada 10_000_000), reserveIn 6 (adaTok 10_000_000 7), walletIn lateWalletRef]
              [userOut (ada 7_000_000), reserveOut (ada 4_000_000), userOut (ada 5_000_000), reserveOut (adaTok 4_000_000 7)]
              [])
            { referenceInputs = [hubIn, walletIn otherRefInput]
            }
      )
  , observerCase
      "direct: two token policies across inputs, merged"
      Accept
      (directR 0 (valueData 1_000_000 [(tokCs, tok2Name, 5)]) [0])
      ( directTx
          [reserveIn 0 (value 5_000_000 [(tokCs, tokName, 3), (feeCs, TokenName "a", 2)]), reserveIn 1 (value 5_000_000 [(tokCs, tokName, 4), (tokCs, tok2Name, 5)])]
          [reserveOut (value 9_000_000 [(tokCs, tokName, 7), (feeCs, TokenName "a", 2)]), userOut (value 1_000_000 [(tokCs, tok2Name, 5)])]
          [item 1 directPayout]
      )
  , observerCase
      "direct: staked reserve address in the hub and the change"
      Accept
      simpleR
      simpleTx
        { referenceInputs = [TxInInfo hubRef (hubOut (hubDatumWith stakedReserveAddress))]
        , outputs = [TxOut stakedReserveAddress (ada 10_000_000) NoOutputDatum Nothing, userOut (ada 10_000_000)]
        }
  , observerCase "direct: one lovelace leaked" Reject simpleR (directTx [reserveIn 0 (ada 20_000_000)] [reserveOut (ada 9_999_999), userOut (ada 10_000_000)] [item 1 directPayout])
  , observerCase "direct: deficit lovelace too small" Reject (directR 0 (valueData 9_999_999 []) [0]) simpleTx
  , observerCase
      "direct: native token leaked"
      Reject
      (directR 0 (valueData 0 [(tokCs, tokName, 60)]) [0])
      (directTx [reserveIn 0 (adaTok 5_000_000 100)] [reserveOut (adaTok 5_000_000 39), userOut (adaTok 5_000_000 60)] [item 1 directPayout])
  , observerCase
      "direct: token policy missing from change and deficit"
      Reject
      (directR 0 (Map []) [0])
      (directTx [reserveIn 0 (adaTok 5_000_000 100)] [reserveOut (ada 5_000_000), userOut (ada 5_000_000)] [item 1 directPayout])
  , observerCase "direct: reserve output index repeated" Reject (directR 0 (valueData 10_000_000 []) [0, 0]) simpleTx {inputs = [reserveIn 0 (ada 15_000_000), reserveIn 1 (ada 15_000_000)]}
  , observerCase
      "direct: payout index is a reserve output"
      Reject
      simpleR
      (directTx [reserveIn 0 (ada 20_000_000)] [reserveOut (ada 10_000_000)] [item 0 directPayout])
  , observerCase
      "direct: refund index is a reserve output"
      Reject
      (directR 0 (valueData 10_000_000 []) [1])
      (directTx [reserveIn 0 (ada 20_000_000)] [userOut (ada 10_000_000), reserveOut (ada 10_000_000)] [item 0 directPayout, item 1 refundInvalid])
  , observerCase
      "direct: payout index repeated"
      Reject
      simpleR
      (directTx [reserveIn 0 (ada 20_000_000)] [reserveOut (ada 10_000_000), userOut (ada 10_000_000)] [item 1 directPayout, item 1 directPayout])
  , observerCase "direct: payout index 320" Reject simpleR (directTx [reserveIn 0 (ada 20_000_000)] [reserveOut (ada 10_000_000), userOut (ada 10_000_000)] [item 320 directPayout])
  , observerCase "direct: payout index -1" Reject simpleR (directTx [reserveIn 0 (ada 20_000_000)] [reserveOut (ada 10_000_000), userOut (ada 10_000_000)] [item (-1) directPayout])
  , observerCase "direct: reserve output index -1" Reject (directR 0 (valueData 10_000_000 []) [-1]) simpleTx
  , observerCase "direct: reserve output index past the end" Reject (directR 0 (valueData 10_000_000 []) [2]) simpleTx
  , observerCase
      "direct: more reserve outputs than inputs"
      Reject
      (directR 0 (valueData 10_000_000 []) [0, 1])
      (directTx [reserveIn 0 (ada 20_000_000)] [reserveOut (ada 5_000_000), reserveOut (ada 5_000_000), userOut (ada 10_000_000)] [item 2 directPayout])
  , observerCase "direct: reserve output with a datum" Reject simpleR simpleTx {outputs = [TxOut reserveAddress (ada 10_000_000) (inline (I 1)) Nothing, userOut (ada 10_000_000)]}
  , observerCase "direct: reserve output with a reference script" Reject simpleR simpleTx {outputs = [TxOut reserveAddress (ada 10_000_000) NoOutputDatum (Just (ScriptHash observerHash)), userOut (ada 10_000_000)]}
  , observerCase "direct: reserve output with a stake credential" Reject simpleR simpleTx {outputs = [TxOut stakedReserveAddress (ada 10_000_000) NoOutputDatum Nothing, userOut (ada 10_000_000)]}
  , observerCase "direct: reserve output at a key address" Reject simpleR simpleTx {outputs = [userOut (ada 10_000_000), userOut (ada 10_000_000)]}
  , observerCase
      "direct: reserve output at the key of the reserve hash"
      Reject
      simpleR
      simpleTx {outputs = [TxOut (Address (PubKeyCredential (PubKeyHash reserveHash)) Nothing) (ada 10_000_000) NoOutputDatum Nothing, userOut (ada 10_000_000)]}
  , observerCase
      "direct: reserve input with a reference script"
      Reject
      simpleR
      simpleTx {inputs = [TxInInfo (reserveRef 0) (TxOut reserveAddress (ada 20_000_000) NoOutputDatum (Just (ScriptHash observerHash)))]}
  , observerCase
      "direct: staked reserve input is counted"
      Reject
      (directR 0 (valueData 10_000_000 []) [])
      (directTx [reserveIn 0 (ada 10_000_000), TxInInfo (reserveRef 1) (TxOut stakedReserveAddress (ada 5_000_000) NoOutputDatum Nothing)] [userOut (ada 10_000_000)] [item 0 directPayout])
  , observerCase "direct: no reserve input" Reject (directR 0 (valueData 10_000_000 []) []) (directTx [walletIn walletRef] [userOut (ada 4_000_000)] [item 0 directPayout])
  , observerCase "direct: deposit list burns too" Reject simpleR simpleTx {mint = [(withdrawalCs, TokenName "\x01", -1), (depositCs, TokenName "\x02", -1)]}
  , observerCase "direct: another policy burns instead" Reject simpleR simpleTx {mint = [(depositCs, TokenName "\x02", -1)]}
  , observerCase "direct: nothing burns" Reject simpleR simpleTx {mint = []}
  , observerCase "direct: retirement observer does not withdraw" Reject simpleR simpleTx {withdrawals = [(observerCred, 0)], redeemers = []}
  , observerCase "direct: retirement observer withdraws a non-zero amount" Reject simpleR simpleTx {withdrawals = [(observerCred, 0), (retireCred, 5)]}
  , observerCase "direct: retirement names another hub index" Reject simpleR (withRetire (retireArgsWith 0 1 1 [item 1 directPayout]) simpleTx)
  , observerCase "direct: retirement args of another constructor" Reject simpleR (withRetire (retireArgsWith 1 0 1 [item 1 directPayout]) simpleTx)
  , observerCase "direct: retirement absorbs deposits" Reject simpleR (withRetire (retireArgsWith 0 0 0 [item 1 directPayout]) simpleTx)
  , observerCase "direct: hub index -1" Reject (directR (-1) (valueData 10_000_000 []) [0]) (withRetire (retireArgsWith 0 (-1) 1 [item 1 directPayout]) simpleTx)
  , observerCase "direct: hub index past the reference inputs" Reject (directR 1 (valueData 10_000_000 []) [0]) (withRetire (retireArgsWith 0 1 1 [item 1 directPayout]) simpleTx)
  , observerCase
      "direct: hub names a staked reserve address"
      Reject
      simpleR
      simpleTx {referenceInputs = [TxInInfo hubRef (hubOut (hubDatumWith stakedReserveAddress))]}
  , observerCase "direct: redeemer of constructor 3" Reject (Constr 3 [I 0, valueData 10_000_000 [], ints [0]]) simpleTx
  , observerCase
      "direct: extra redeemer field"
      (ShapeOnly "the extra field is never read; the retirement observer reads fields 0 and 1 by position, so both scripts read the same values")
      (withExtraField simpleR)
      simpleTx
  , -- `unValueData` enforces canonical Value maps on `authorized_deficit`,
    -- matching the canonical Value that co-executing `HistoryRetirement` builds.
    observerCase
      "direct: deficit entry the comparison never reaches"
      Reject
      (directR 0 (Map [(B "", Map [(B "", I 10_000_000)]), (bData (hash28 0xff), I 5)]) [0])
      simpleTx
  , observerCase
      "direct: deficit Ada entry named by an integer"
      Reject
      (directR 0 (Map [(B "", Map [(I 0, I 10_000_000)])]) [0])
      simpleTx
  , -- The deficit is merged and compared as `value_data` does it, whatever its order.
    observerCase
      "direct: deficit policies out of order"
      Reject
      (directR 0 (Map [(B "", Map [(B "", I 5_000_000)]), (bData tokHash, Map [(B "tok", I 60)]), (bData feeHash, Map [(B "a", I 6)])]) [0])
      (directTx [reserveIn 0 (value 10_000_000 [(feeCs, TokenName "a", 10), (tokCs, tokName, 100)])] [reserveOut (value 5_000_000 [(feeCs, TokenName "a", 4), (tokCs, tokName, 40)]), userOut (value 5_000_000 [(feeCs, TokenName "a", 6), (tokCs, tokName, 60)])] [item 1 directPayout])
  , observerCase
      "direct: deficit policy repeated"
      Reject
      (directR 0 (Map [(B "", Map [(B "", I 5_000_000)]), (bData tokHash, Map [(B "tok", I 30)]), (bData tokHash, Map [(B "tok", I 30)])]) [0])
      (directTx [reserveIn 0 (adaTok 10_000_000 70)] [reserveOut (adaTok 5_000_000 40), userOut (adaTok 5_000_000 30)] [item 1 directPayout])
  , observerCase
      "direct: deficit with a negative quantity"
      Accept
      (directR 0 (valueData 5_000_000 [(tokCs, tokName, -10)]) [0])
      (directTx [reserveIn 0 (adaTok 10_000_000 100), TxInInfo walletRef (userOut (adaTok 4_000_000 10))] [reserveOut (adaTok 5_000_000 110), userOut (ada 5_000_000)] [item 1 directPayout])
  , -- The hub datum is read by position.
    observerCase "direct: hub reserve address with an extra field" (ShapeOnly hubShape) simpleR (withHubReserve (Constr 0 [toData reserveCred, Constr 1 [], I 0]) simpleTx)
  , observerCase "direct: hub reserve credential with an extra field" (ShapeOnly hubShape) simpleR (withHubReserve (Constr 0 [Constr 1 [bData reserveHash, I 0], Constr 1 []]) simpleTx)
  , observerCase "direct: hub reserve staking part None with a field" (ShapeOnly hubShape) simpleR (withHubReserve (Constr 0 [toData reserveCred, Constr 1 [I 0]]) simpleTx)
  ]
    <> hubCases "direct" simpleR simpleTx
  where
    withHubReserve d = withHub (hubOut (hubDatumNaming d))
    hubShape = "the hub datum sits under the hub oracle token and is read by position; the change still pays to the credential the hub names, unstaked as it says, with no datum and no reference script"

-- Consolidation -------------------------------------------------------------------

consolidateTx :: [TxInInfo] -> [TxOut] -> Tx
consolidateTx ins outs =
  emptyTx
    { inputs = ins
    , outputs = outs
    , referenceInputs = [hubIn]
    , withdrawals = [(observerCred, 0)]
    }

-- | The halves serialise to fewer than 2,400 bytes each, the whole to more.
halfA, halfB, packedAll :: Value
halfA = value 10_000_000 (packed 1 100)
halfB = value 10_000_000 (packed 101 200)
packedAll = value 20_000_000 (packed 1 200)

-- | Bytes of a value as `serialise_data` writes it.
serialisedLength :: Value -> Int
serialisedLength v = BS.length (fromBuiltin (serialiseData (toBuiltinData v)))

{- | A reserve value that serialises to exactly the given number of bytes (20
ADA, packed tokens and one token whose name pads the length), and two halves
of it, each smaller.
-}
sizedSplit :: Int -> (Value, Value, Value)
sizedSplit target =
  case candidates of
    found : _ -> found
    [] -> error "sizedSplit: no value of that length"
  where
    candidates =
      [ (whole, value 10_000_000 left, value 10_000_000 (right <> [padding]))
      | count <- [150 .. 220]
      , pad <- [0 .. 23]
      , let tokens = packed 1 count
            padding = (tokCs, TokenName (toBuiltin (BS.replicate pad 0x7a)), 1)
            (left, right) = splitAt (fromInteger count `div` 2) tokens
            whole = value 20_000_000 (tokens <> [padding])
      , serialisedLength whole == target
      ]

twoToOne :: Tx
twoToOne = consolidateTx [reserveIn 0 (ada 10_000_000), reserveIn 1 (ada 10_000_000)] [reserveOut (ada 20_000_000)]

consolidateCases :: [Case]
consolidateCases =
  [ observerCase
      "consolidate: 35 to 1"
      Accept
      (consolidateR 0 [0])
      (consolidateTx [reserveIn i (ada 2_000_000) | i <- [1 .. 35]] [reserveOut (ada 70_000_000)])
  , observerCase "consolidate: 2 to 1" Accept (consolidateR 0 [0]) twoToOne
  , observerCase
      "consolidate: 3 to 2 with tokens, wallet inputs between"
      Accept
      (consolidateR 0 [2, 0])
      ( consolidateTx
          [reserveIn 0 (adaTok 10_000_000 5), walletIn (refAt 0x01 1), reserveIn 2 (ada 10_000_000), reserveIn 3 (value 3_000_000 [(feeCs, TokenName "a", 1), (tokCs, tokName, 2)]), walletIn lateWalletRef]
          [reserveOut (value 12_000_000 [(feeCs, TokenName "a", 1)]), userOut (ada 4_000_000), reserveOut (adaTok 11_000_000 7)]
      )
  , observerCase
      "consolidate: over-packed 1 to 2 split"
      Accept
      (consolidateR 0 [0, 1])
      (consolidateTx [reserveIn 0 packedAll] [reserveOut halfA, reserveOut halfB])
  , observerCase
      "consolidate: over-packed split, indices reversed, wallet input first"
      Accept
      (consolidateR 0 [2, 0])
      (consolidateTx [walletIn walletRef, reserveIn 0 packedAll] [reserveOut halfB, userOut (ada 4_000_000), reserveOut halfA])
  , observerCase
      "consolidate: split of an input at 2,401 bytes"
      Accept
      (consolidateR 0 [0, 1])
      (let (whole, a, b) = sizedSplit 2_401 in consolidateTx [reserveIn 0 whole] [reserveOut a, reserveOut b])
  , observerCase
      "consolidate: split of an input at 2,400 bytes"
      Reject
      (consolidateR 0 [0, 1])
      (let (whole, a, b) = sizedSplit 2_400 in consolidateTx [reserveIn 0 whole] [reserveOut a, reserveOut b])
  , observerCase
      "consolidate: split of a small multi-asset input into smaller outputs"
      Reject
      (consolidateR 0 [0, 1])
      (consolidateTx [reserveIn 0 (value 10_000_000 [(tokCs, TokenName "a", 1), (tokCs, TokenName "b", 1)])] [reserveOut (value 5_000_000 [(tokCs, TokenName "a", 1)]), reserveOut (value 5_000_000 [(tokCs, TokenName "b", 1)])])
  , observerCase
      "consolidate: 2 to 2, first input over-packed"
      Reject
      (consolidateR 0 [0, 1])
      (consolidateTx [reserveIn 0 packedAll, reserveIn 1 (ada 10_000_000)] [reserveOut (value 15_000_000 (packed 1 100)), reserveOut (value 15_000_000 (packed 101 200))])
  , observerCase
      "consolidate: split of a small UTxO"
      Reject
      (consolidateR 0 [0, 1])
      (consolidateTx [reserveIn 0 (ada 10_000_000)] [reserveOut (ada 5_000_000), reserveOut (ada 5_000_000)])
  , observerCase
      "consolidate: split keeping every token in one output"
      Reject
      (consolidateR 0 [0, 1])
      (consolidateTx [reserveIn 0 packedAll] [reserveOut packedAll, reserveOut (ada 5_000_000)])
  , observerCase
      "consolidate: split keeping every token in the second output"
      Reject
      (consolidateR 0 [0, 1])
      (consolidateTx [reserveIn 0 packedAll] [reserveOut (ada 5_000_000), reserveOut packedAll])
  , observerCase
      "consolidate: over-packed 1 to 3 split"
      Reject
      (consolidateR 0 [0, 1, 2])
      (consolidateTx [reserveIn 0 packedAll] [reserveOut halfA, reserveOut halfB, reserveOut (ada 2_000_000)])
  , observerCase
      "consolidate: 2 to 2 rebalance"
      Reject
      (consolidateR 0 [0, 1])
      (consolidateTx [reserveIn 0 (ada 10_000_000), reserveIn 1 (ada 10_000_000)] [reserveOut (ada 12_000_000), reserveOut (ada 8_000_000)])
  , observerCase "consolidate: 1 to 1" Reject (consolidateR 0 [0]) (consolidateTx [reserveIn 0 (ada 10_000_000)] [reserveOut (ada 10_000_000)])
  , observerCase "consolidate: no output" Reject (consolidateR 0 []) twoToOne {outputs = [userOut (ada 20_000_000)]}
  , observerCase "consolidate: a mint" Reject (consolidateR 0 [0]) twoToOne {mint = [(tokCs, tokName, 1)]}
  , observerCase "consolidate: lovelace leaked" Reject (consolidateR 0 [0]) twoToOne {outputs = [reserveOut (ada 19_999_999)]}
  , observerCase
      "consolidate: token leaked"
      Reject
      (consolidateR 0 [0])
      (consolidateTx [reserveIn 0 (adaTok 10_000_000 50), reserveIn 1 (adaTok 10_000_000 50)] [reserveOut (adaTok 20_000_000 99)])
  , observerCase "consolidate: output with a reference script" Reject (consolidateR 0 [0]) twoToOne {outputs = [TxOut reserveAddress (ada 20_000_000) NoOutputDatum (Just (ScriptHash observerHash))]}
  , observerCase "consolidate: output with a datum" Reject (consolidateR 0 [0]) twoToOne {outputs = [TxOut reserveAddress (ada 20_000_000) (inline (I 0)) Nothing]}
  , observerCase "consolidate: output with a stake credential" Reject (consolidateR 0 [0]) twoToOne {outputs = [TxOut stakedReserveAddress (ada 20_000_000) NoOutputDatum Nothing]}
  , observerCase
      "consolidate: output index repeated"
      Reject
      (consolidateR 0 [0, 0])
      (consolidateTx [reserveIn i (ada 10_000_000) | i <- [0 .. 2]] [reserveOut (ada 30_000_000)])
  , observerCase "consolidate: output index -1" Reject (consolidateR 0 [-1]) twoToOne
  , observerCase
      "consolidate: output index 320"
      Reject
      (consolidateR 0 [320])
      twoToOne {outputs = replicate 320 (userOut (ada 1_000_000)) <> [reserveOut (ada 20_000_000)]}
  , observerCase "consolidate: no reserve input" Reject (consolidateR 0 [0]) (consolidateTx [walletIn walletRef] [reserveOut (ada 4_000_000)])
  , observerCase "consolidate: hub index past the reference inputs" Reject (consolidateR 1 [0]) twoToOne
  , observerCase
      "consolidate: extra redeemer field"
      (ShapeOnly "the extra field is never read; the hub index and the output indices are still read and checked, and no other script reads this redeemer")
      (withExtraField (consolidateR 0 [0]))
      twoToOne
  ]
    <> hubCases "consolidate" (consolidateR 0 [0]) twoToOne

-- Fee claim -------------------------------------------------------------------------

feeRef :: TxOutRef
feeRef = reserveRef 1

feeIn :: TxInInfo
feeIn = TxInInfo feeRef (TxOut (scriptAddress feeHash) (value 2_000_000 [(feeCs, TokenName ("MFEE" <> operatorHash), 1)]) NoOutputDatum Nothing)

-- | `fee_accounts.ClaimFees { fee_account_output_index }`, constructor 2.
claimFees :: Data
claimFees = Constr 2 [I 0]

claimTx :: [TxInInfo] -> [TxOut] -> Tx
claimTx ins outs =
  emptyTx
    { inputs = ins
    , outputs = outs
    , referenceInputs = [hubIn]
    , withdrawals = [(observerCred, 0)]
    , redeemers = [(Spending feeRef, claimFees)]
    }

{- | The claim redeemer, with the fee input's and its redeemer's positions found
in the transaction, then changed by @f@.
-}
claimCaseWith :: String -> Expect -> (Tx -> Data -> Data) -> Integer -> [Integer] -> Tx -> Case
claimCaseWith label verdict f fee indices tx =
  let done = complete (withObserverRedeemer (I 0) tx)
   in observerCase label verdict (f done (claimR 0 (inputIndex done feeRef) (redeemerIndex done (Spending feeRef)) fee indices)) tx

claimCase :: String -> Expect -> Integer -> [Integer] -> Tx -> Case
claimCase label verdict = claimCaseWith label verdict (const id)

-- | Replaces a field of a redeemer.
setField :: Int -> Integer -> Data -> Data
setField i v = \case
  Constr c fs -> Constr c (take i fs <> [I v] <> drop (i + 1) fs)
  d -> d

partialTx :: Tx
partialTx = claimTx [reserveIn 0 (adaTok 20_000_000 50), feeIn] [userOut (ada 5_000_000), reserveOut (adaTok 15_000_000 50)]

simpleClaimTx :: Tx
simpleClaimTx = claimTx [reserveIn 0 (ada 20_000_000), feeIn] [userOut (ada 5_000_000), reserveOut (ada 15_000_000)]

claimCases :: [Case]
claimCases =
  [ claimCase "claim: partial drain keeping tokens" Accept 5_000_000 [1] partialTx
  , claimCase "claim: full drain, no reserve output" Accept 5_000_000 [] (claimTx [reserveIn 0 (ada 5_000_000), feeIn] [userOut (ada 5_000_000)])
  , claimCase
      "claim: several reserve inputs, wallet input first"
      Accept
      6_000_000
      [2, 0]
      (claimTx [reserveIn 0 (ada 10_000_000), feeIn, walletIn walletRef, reserveIn 5 (adaTok 10_000_000 3), reserveIn 7 (ada 2_000_000)] [reserveOut (adaTok 9_000_000 3), userOut (ada 6_000_000), reserveOut (ada 7_000_000)])
  , claimCase "claim: one lovelace leaked" Reject 5_000_000 [1] simpleClaimTx {outputs = [userOut (ada 5_000_001), reserveOut (ada 14_999_999)]}
  , claimCase "claim: token outflow" Reject 5_000_000 [1] partialTx {outputs = [userOut (ada 5_000_000), reserveOut (adaTok 15_000_000 49)]}
  , claimCase "claim: a mint" Reject 5_000_000 [1] simpleClaimTx {mint = [(tokCs, tokName, 1)]}
  , claimCase
      "claim: fee input without the fee accounts token"
      Reject
      5_000_000
      [1]
      simpleClaimTx {inputs = [reserveIn 0 (ada 20_000_000), TxInInfo feeRef (TxOut (scriptAddress feeHash) (adaTok 2_000_000 1) NoOutputDatum Nothing)]}
  , claimCase "claim: fee account spent with ListStateTransition" Reject 5_000_000 [1] simpleClaimTx {redeemers = [(Spending feeRef, Constr 0 [])]}
  , claimCaseWith
      "claim: redeemer index at another input's redeemer"
      Reject
      (\done -> setField 2 (redeemerIndex done (Spending (reserveRef 0))))
      5_000_000
      [1]
      simpleClaimTx {redeemers = [(Spending feeRef, claimFees), (Spending (reserveRef 0), claimFees)]}
  , claimCaseWith
      "claim: redeemer index at an input of another transaction"
      Reject
      (\done -> setField 2 (redeemerIndex done (Spending otherReserve)))
      5_000_000
      [1]
      simpleClaimTx {inputs = [TxInInfo otherReserve (reserveOut (ada 20_000_000)), feeIn], redeemers = [(Spending feeRef, claimFees), (Spending otherReserve, claimFees)]}
  , claimCaseWith
      "claim: redeemer index at the observer's own redeemer"
      Reject
      (\done -> setField 2 (redeemerIndex done (Rewarding observerCred)))
      5_000_000
      [1]
      simpleClaimTx
  , claimCaseWith "claim: fee redeemer index -1" Reject (\_ -> setField 2 (-1)) 5_000_000 [1] simpleClaimTx
  , claimCaseWith "claim: fee redeemer index past the end" Reject (\_ -> setField 2 3) 5_000_000 [1] simpleClaimTx
  , claimCaseWith "claim: fee input index at the reserve input" Reject (\_ -> setField 1 0) 5_000_000 [1] simpleClaimTx
  , claimCaseWith "claim: fee input index -1" Reject (\_ -> setField 1 (-1)) 5_000_000 [1] simpleClaimTx
  , claimCaseWith "claim: fee input index past the end" Reject (\_ -> setField 1 2) 5_000_000 [1] simpleClaimTx
  , claimCase
      "claim: reserve output index repeated"
      Reject
      5_000_000
      [1, 1]
      (claimTx [reserveIn 0 (ada 10_000_000), reserveIn 2 (ada 10_000_000), feeIn] [userOut (ada 12_000_000), reserveOut (ada 8_000_000)])
  , claimCase
      "claim: more reserve outputs than inputs"
      Reject
      5_000_000
      [1, 2]
      (claimTx [reserveIn 0 (ada 20_000_000), feeIn] [userOut (ada 5_000_000), reserveOut (ada 7_500_000), reserveOut (ada 7_500_000)])
  , claimCase "claim: no reserve input" Reject 5_000_000 [] (claimTx [feeIn] [])
  , claimCaseWith "claim: hub index past the reference inputs" Reject (\_ -> setField 0 1) 5_000_000 [1] simpleClaimTx
  , claimCaseWith
      "claim: extra redeemer field"
      (ShapeOnly "the extra field is never read; fee_accounts.spend, which must run, reads the fee input index and the fee from the same positions")
      (const withExtraField)
      5_000_000
      [1]
      simpleClaimTx
  ]
    <> hubCases "claim" simpleClaimR simpleClaimTx
  where
    otherReserve = refAt 0x00 1
    simpleClaimR =
      let done = complete (withObserverRedeemer (I 0) simpleClaimTx)
       in claimR 0 (inputIndex done feeRef) (redeemerIndex done (Spending feeRef)) 5_000_000 [1]

observerElseCases :: [Case]
observerElseCases =
  [ elseCase "minting purpose" $ mintingContext (complete twoToOne {mint = [(observerCs, tokName, 1)], redeemers = [(Minting observerCs, r)]}) observerCs
  , elseCase "spending purpose" $
      spendingContext
        ( complete
            twoToOne
              { inputs = TxInInfo otherRefInput (TxOut (scriptAddress observerHash) (ada 2_000_000) NoOutputDatum Nothing) : twoToOne.inputs
              , redeemers = [(Spending otherRefInput, r)]
              }
        )
        otherRefInput
  , elseCase "voting purpose" $ votingContext twoToOne observerCred r
  , elseCase "proposing purpose" $ proposingContext twoToOne observerCred r
  ]
  where
    r = consolidateR 0 [0]
    elseCase label ctx = Case {name = label, params = observerParams, scriptContext = ctx, expect = Reject}

-- Publish ---------------------------------------------------------------------------

publishCase :: String -> Expect -> [TxCert] -> Integer -> Case
publishCase label verdict certs ix =
  Case
    { name = label
    , params = observerParams
    , scriptContext = certifyingContext emptyTx {certs, redeemers = [(Certifying ix (certs !! fromInteger ix), I 0)]} ix
    , expect = verdict
    }

publishCases :: [Case]
publishCases =
  [ publishCase "registration" Accept [TxCertRegStaking observerCred Nothing] 0
  , publishCase "registration with a deposit" Accept [TxCertRegStaking observerCred (Just (Lovelace 2_000_000))] 0
  , publishCase "registration after another certificate" Accept [TxCertRegStaking (PubKeyCredential (PubKeyHash userHash)) Nothing, TxCertRegStaking observerCred Nothing] 1
  , publishCase "deregistration" Reject [TxCertUnRegStaking observerCred Nothing] 0
  , publishCase "delegation" Reject [TxCertDelegStaking observerCred (DelegStake (PubKeyHash userHash))] 0
  , publishCase "registration and delegation" Reject [TxCertRegDeleg observerCred (DelegStake (PubKeyHash userHash)) (Lovelace 2_000_000)] 0
  ]
