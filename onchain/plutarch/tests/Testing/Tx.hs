{- | A transaction description and its Plutus V3 script context, laid out the
way the ledger lays it out.

Every list and map is ordered as @transTxInfo@ orders it (see
@docs/ledger-invariants.md@), and a description the ledger could not have
produced is an 'error' rather than a context: the ported validators rely on
those orderings, so a test context that breaks one proves nothing.
-}
module Testing.Tx (
  Tx (..),
  emptyTx,
  value,
  adaValue,
  inline,
  txInfo,
  mintingContext,
  spendingContext,
  rewardingContext,
  certifyingContext,
) where

import Data.List (elemIndex, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import PlutusLedgerApi.V3
import PlutusLedgerApi.V3.MintValue (MintValue (UnsafeMintValue))
import PlutusTx.AssocMap qualified as AssocMap

data Tx = Tx
  { inputs :: [TxInInfo]
  , referenceInputs :: [TxInInfo]
  , outputs :: [TxOut]
  , fee :: Integer
  , mint :: [(CurrencySymbol, TokenName, Integer)]
  , certs :: [TxCert]
  , withdrawals :: [(Credential, Integer)]
  , validRange :: POSIXTimeRange
  , signatories :: [PubKeyHash]
  , redeemers :: [(ScriptPurpose, Data)]
  , datums :: [(DatumHash, Datum)]
  , txId :: TxId
  }

emptyTx :: Tx
emptyTx =
  Tx
    { inputs = []
    , referenceInputs = []
    , outputs = []
    , fee = 200_000
    , mint = []
    , certs = []
    , withdrawals = []
    , validRange = always
    , signatories = []
    , redeemers = []
    , datums = []
    , txId = TxId "\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11\x11"
    }

{- | The value of an input or output: the Ada entry first and positive, then
the other assets by policy and by name, each quantity positive.
-}
value :: Integer -> [(CurrencySymbol, TokenName, Integer)] -> Value
value lovelace assets
  | lovelace <= 0 = error "Testing.Tx.value: an output holds a positive lovelace amount"
  | any (\(cs, _, q) -> q <= 0 || cs == adaSymbol) assets =
      error "Testing.Tx.value: an output asset has a positive quantity and a non-Ada policy"
  | otherwise =
      Value . AssocMap.unsafeFromList $
        (adaSymbol, AssocMap.singleton adaToken lovelace) : nested assets

adaValue :: Integer -> Value
adaValue lovelace = value lovelace []

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

nested ::
  [(CurrencySymbol, TokenName, Integer)] ->
  [(CurrencySymbol, AssocMap.Map TokenName Integer)]
nested assets =
  fmap (fmap (AssocMap.unsafeFromList . Map.toAscList)) . Map.toAscList $
    Map.fromListWith
      (Map.unionWith (\_ _ -> error "Testing.Tx: an asset is listed twice"))
      [(cs, Map.singleton tn q) | (cs, tn, q) <- assets]

-- | The ledger's @Ord Credential@: script hashes sort before key hashes.
credentialKey :: Credential -> (Int, BuiltinByteString)
credentialKey = \case
  ScriptCredential (ScriptHash h) -> (0, h)
  PubKeyCredential (PubKeyHash h) -> (1, h)

sortedInputs :: [TxInInfo] -> [TxInInfo]
sortedInputs ins =
  let sorted = sortOn txInInfoOutRef ins
      refs = txInInfoOutRef <$> sorted
   in if and (zipWith (<) refs (drop 1 refs))
        then sorted
        else error "Testing.Tx: an input is listed twice"

sortedWithdrawals :: Tx -> [(Credential, Integer)]
sortedWithdrawals tx =
  let sorted = sortOn (credentialKey . fst) tx.withdrawals
      keys = credentialKey . fst <$> sorted
   in if and (zipWith (<) keys (drop 1 keys))
        then sorted
        else error "Testing.Tx: a withdrawal credential is listed twice"

sortedMint :: Tx -> [(CurrencySymbol, AssocMap.Map TokenName Integer)]
sortedMint tx
  | any (\(cs, _, q) -> q == 0 || cs == adaSymbol) tx.mint =
      error "Testing.Tx: the mint field holds no Ada and no zero quantity"
  | otherwise = nested tx.mint

{- | The ledger orders redeemers by purpose tag (spend, mint, certify, reward)
and then by the index of the item the redeemer points at.
-}
redeemerKey :: Tx -> ScriptPurpose -> (Int, Int)
redeemerKey tx = \case
  Spending ref -> (0, position "spent input" ref (txInInfoOutRef <$> sortedInputs tx.inputs))
  Minting cs -> (1, position "minted policy" cs (fst <$> sortedMint tx))
  Certifying ix _ -> (2, fromInteger ix)
  Rewarding cred -> (3, position "withdrawal" cred (fst <$> sortedWithdrawals tx))
  _ -> error "Testing.Tx: voting and proposing purposes are not modelled"
  where
    position :: Eq a => String -> a -> [a] -> Int
    position what x xs =
      fromMaybe (error $ "Testing.Tx: a redeemer names a " <> what <> " the transaction lacks") $
        elemIndex x xs

txInfo :: Tx -> TxInfo
txInfo tx =
  let ins = sortedInputs tx.inputs
      refIns = sortedInputs tx.referenceInputs
      overlap = [r | r <- txInInfoOutRef <$> refIns, r `elem` (txInInfoOutRef <$> ins)]
      signers = Map.keys . Map.fromList $ (,()) <$> tx.signatories
      redeemerList = sortOn (redeemerKey tx . fst) tx.redeemers
      redeemerKeys = redeemerKey tx . fst <$> redeemerList
   in if not (null overlap)
        then error "Testing.Tx: a reference input is also spent"
        else
          if not (and (zipWith (<) redeemerKeys (drop 1 redeemerKeys)))
            then error "Testing.Tx: two redeemers share a purpose"
            else
              TxInfo
                { txInfoInputs = ins
                , txInfoReferenceInputs = refIns
                , txInfoOutputs = tx.outputs
                , txInfoFee = Lovelace tx.fee
                , txInfoMint = UnsafeMintValue (AssocMap.unsafeFromList (sortedMint tx))
                , txInfoTxCerts = tx.certs
                , txInfoWdrl = AssocMap.unsafeFromList (fmap Lovelace <$> sortedWithdrawals tx)
                , txInfoValidRange = tx.validRange
                , txInfoSignatories = signers
                , txInfoRedeemers =
                    AssocMap.unsafeFromList
                      [(p, Redeemer (dataToBuiltinData d)) | (p, d) <- redeemerList]
                , txInfoData = AssocMap.unsafeFromList (Map.toAscList (Map.fromList tx.datums))
                , txInfoId = tx.txId
                , txInfoVotes = AssocMap.empty
                , txInfoProposalProcedures = []
                , txInfoCurrentTreasuryAmount = Nothing
                , txInfoTreasuryDonation = Nothing
                }

context :: Tx -> ScriptPurpose -> ScriptInfo -> ScriptContext
context tx purpose info =
  -- Forces the ledger-shape checks of 'redeemerKey' for the purpose under test.
  case lookup purpose tx.redeemers of
    Nothing -> error "Testing.Tx: the script under test has no redeemer"
    Just redeemer ->
      ScriptContext
        { scriptContextTxInfo = txInfo tx
        , scriptContextRedeemer = Redeemer (dataToBuiltinData redeemer)
        , scriptContextScriptInfo = info
        }

mintingContext :: Tx -> CurrencySymbol -> ScriptContext
mintingContext tx cs = context tx (Minting cs) (MintingScript cs)

-- | The spent output's inline datum is the datum the script receives.
spendingContext :: Tx -> TxOutRef -> ScriptContext
spendingContext tx ref =
  case [txInInfoResolved i | i <- tx.inputs, txInInfoOutRef i == ref] of
    [out] ->
      let datum = case txOutDatum out of
            OutputDatum d -> Just d
            OutputDatumHash h -> lookup h tx.datums
            NoOutputDatum -> Nothing
       in context tx (Spending ref) (SpendingScript ref datum)
    _ -> error "Testing.Tx: the spent input is not in the transaction"

rewardingContext :: Tx -> Credential -> ScriptContext
rewardingContext tx cred = context tx (Rewarding cred) (RewardingScript cred)

certifyingContext :: Tx -> Integer -> ScriptContext
certifyingContext tx ix =
  let cert = tx.certs !! fromInteger ix
   in context tx (Certifying ix cert) (CertifyingScript ix cert)
