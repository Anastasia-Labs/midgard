-- | Identities, data and transaction edits shared by the two removal suites.
module Validators.StateQueueYields.RemoveFixtures (
  -- * Bytes
  bytes,
  h28,
  bData,
  ascii,

  -- * Scripts and tokens
  sqHash,
  hubHash,
  lockHash,
  availHash,
  lowHash,
  sqCs,
  hubCs,
  availCs,
  lowCs,
  blockName,
  csName,
  lockName,

  -- * Keys and references
  parentKey,
  targetKey,
  childKey,
  grandKey,
  confirmedHash,
  stranger,
  refAt,
  rootRef,
  parentRef,
  targetRef,
  childRef,
  grandRef,
  lockRef,
  terminalRef,
  walletRef,
  lateWalletRef,

  -- * Addresses and outputs
  scriptAddress,
  sqAddress,
  lockAddress,
  availAddress,
  wallet,
  staked,
  inline,
  walletIn,

  -- * Queue elements
  none,
  some,
  linkData,
  headerData,
  nodeData,
  element,
  csData,
  nodeOut,
  rootOut,
  withToken,

  -- * Availability challenges
  challenged,
  dachName,
  terminalDatum,
  terminalOut,

  -- * Transaction edits
  withRedeemer,
  withMint,
  onMint,
  mintField,
  onMintField,
  onFields,
  otherKind,
  redeemerIx,
  rewardingCase,
) where

import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Testing.Differential (Case (..), Expect)
import Testing.Tx

-- Bytes ---------------------------------------------------------------------------

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

h28 :: Word8 -> BuiltinByteString
h28 = bytes 28

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

ascii :: BS.ByteString -> BuiltinByteString
ascii = toBuiltin

-- Scripts and tokens ----------------------------------------------------------------

sqHash, hubHash, lockHash, availHash, lowHash :: BuiltinByteString
sqHash = h28 0x33
hubHash = h28 0x44
lockHash = h28 0x55
availHash = h28 0x77
-- Sorts before every other policy.
lowHash = h28 0x11

sqCs, hubCs, availCs, lowCs :: CurrencySymbol
sqCs = CurrencySymbol sqHash
hubCs = CurrencySymbol hubHash
availCs = CurrencySymbol availHash
lowCs = CurrencySymbol lowHash

blockName :: BuiltinByteString -> TokenName
blockName k = TokenName (Builtins.appendByteString (ascii "MBLC") k)

csName, lockName :: TokenName
csName = TokenName (ascii "MIDGARD_CONFIRMED_STATE")
lockName = TokenName (ascii "MIDGARD_CORRECTION_LOCK")

-- Keys and references -----------------------------------------------------------------

parentKey, targetKey, childKey, grandKey, confirmedHash, stranger :: BuiltinByteString
parentKey = h28 0xa1
targetKey = h28 0xa2
childKey = h28 0xa3
grandKey = h28 0xa4
confirmedHash = h28 0x9f
stranger = h28 0xee

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

rootRef, parentRef, targetRef, childRef, grandRef, lockRef, terminalRef, walletRef, lateWalletRef :: TxOutRef
rootRef = refAt 0x1f 0
parentRef = refAt 0x20 0
targetRef = refAt 0x21 0
childRef = refAt 0x22 0
grandRef = refAt 0x23 0
lockRef = refAt 0x40 0
terminalRef = refAt 0x80 0
walletRef = refAt 0x05 0
lateWalletRef = refAt 0xf0 1

-- Addresses and outputs -----------------------------------------------------------------

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

sqAddress, lockAddress, availAddress, wallet :: Address
sqAddress = scriptAddress sqHash
lockAddress = scriptAddress lockHash
availAddress = scriptAddress availHash
wallet = Address (PubKeyCredential (PubKeyHash (h28 0x07))) Nothing

staked :: Address -> Address
staked a = a {addressStakingCredential = Just (StakingHash (PubKeyCredential (PubKeyHash stranger)))}

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

walletIn :: TxOutRef -> TxInInfo
walletIn r = TxInInfo r (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

-- Queue elements --------------------------------------------------------------------------

none :: Data
none = Constr 1 []

some :: Data -> Data
some x = Constr 0 [x]

linkData :: Maybe BuiltinByteString -> Data
linkData = maybe none (some . bData)

emptyRoot :: BuiltinByteString
emptyRoot =
  toBuiltin . either error id . Base16.decode $
    "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8"

-- | A `HeaderV1` of 26 fields of their kinds, with the given operator (field 24).
headerData :: BuiltinByteString -> Data
headerData op =
  Constr 0 $
    [bData (bytes 32 0xaa), bData (bytes 32 0xab), bData emptyRoot, bData emptyRoot]
      <> replicate 5 (bData emptyRoot)
      <> fmap I [0, 0, 1, 0, 1, 1, 1]
      <> [I 1_000, I 2_000, I 0, I 0, I 0, I 0, I 0, bData confirmedHash, bData op, I 1]

-- | A `StateQueueNode` with the given operator, challenge and fraud marker.
nodeData :: BuiltinByteString -> Data -> Data -> Data
nodeData op challenge proven = Constr 0 [headerData op, I 5_000, bData (bytes 32 0xc0), challenge, proven]

element :: Integer -> Data -> Maybe BuiltinByteString -> Data
element tag payload link = Constr 0 [Constr tag [payload], linkData link]

csData :: Data
csData = Constr 0 [bData confirmedHash, bData confirmedHash, bData (bytes 32 0xaa), I 0, I 1_000, I 1, I 0, bData (bytes 32 0)]

nodeOut :: BuiltinByteString -> Data -> TxOut
nodeOut key d = TxOut sqAddress (value 2_000_000 [(sqCs, blockName key, 1)]) (inline d) Nothing

rootOut :: Data -> TxOut
rootOut d = TxOut sqAddress (value 2_000_000 [(sqCs, csName, 1)]) (inline d) Nothing

-- | An output's value replaced by lovelace and the given assets.
withToken :: [(CurrencySymbol, TokenName, Integer)] -> TxOut -> TxOut
withToken assets o = o {txOutValue = value 2_000_000 assets}

-- Availability challenges -------------------------------------------------------------------

challenged :: BuiltinByteString -> Data
challenged n = some (Constr 0 [bData n])

-- | A challenge asset name: `DACH` and 28 bytes.
dachName :: Word8 -> BuiltinByteString
dachName w = Builtins.appendByteString (ascii "DACH") (h28 w)

-- | `TerminalAccumulatorDatumV1` of a challenge.
terminalDatum :: BuiltinByteString -> Bool -> Data
terminalDatum name detached =
  Constr 0 [bData (h28 0x01), bData childKey, bData name, I 0, bData (bytes 32 0), Constr 0 [], I 0, bData stranger, I 0, Constr (if detached then 1 else 0) []]

-- | The output holding a challenge's terminal accumulator token.
terminalOut :: BuiltinByteString -> Data -> TxOut
terminalOut name d =
  TxOut
    availAddress
    (value 2_000_000 [(availCs, TokenName (Builtins.appendByteString (ascii "DACT") (Builtins.sliceByteString 4 28 name)), 1)])
    (inline d)
    Nothing

-- Transaction edits ---------------------------------------------------------------------------

withRedeemer :: ScriptPurpose -> Data -> Tx -> Tx
withRedeemer purpose d tx = tx {redeemers = [(p, if p == purpose then d else x) | (p, x) <- tx.redeemers]}

withMint :: Data -> Tx -> Tx
withMint = withRedeemer (Minting sqCs)

onMint :: (Data -> Data) -> Tx -> Tx
onMint f tx = tx {redeemers = [(p, if p == Minting sqCs then f d else d) | (p, d) <- tx.redeemers]}

-- | Replaces a field of the state queue's mint redeemer.
mintField :: Int -> Data -> Tx -> Tx
mintField i d = onMint $ \case
  Constr t fs -> Constr t (take i fs <> [d] <> drop (i + 1) fs)
  other -> other

-- | Edits a field of the state queue's mint redeemer.
onMintField :: Int -> (Data -> Data) -> Tx -> Tx
onMintField i f = onMint (onFields (\fs -> [if j == i then f x else x | (j, x) <- zip [0 ..] fs]))

-- | Edits the fields of a constructor.
onFields :: ([Data] -> [Data]) -> Data -> Data
onFields f = \case
  Constr t fs -> Constr t (f fs)
  other -> other

-- | A value of another kind than the given one.
otherKind :: Data -> Data
otherKind = \case
  I _ -> B ""
  _ -> I 0

redeemerIx :: Tx -> ScriptPurpose -> Integer
redeemerIx tx p =
  toInteger . fromMaybe (error "no such redeemer") . elemIndex p . fmap fst . AssocMap.toList $
    txInfoRedeemers (txInfo tx)

-- | A case run as the yield's withdrawal.
rewardingCase :: Credential -> [Data] -> String -> Expect -> Tx -> Case
rewardingCase cred ps label verdict tx =
  Case {name = label, params = ps, scriptContext = rewardingContext tx cred, expect = verdict}
