{- | Differential cases every fault-proof step script shares: the @Cancel@ arm
of any step, the @Continue@ arm of a finalizer, the skeleton of a @Continue@
arm that moves the thread on, and the purposes a step does not handle. A step lane names its parameters, its thread token and its
family's states and gets the cases by one call.
-}
module Validators.FaultProofs.StepCases (
  Roles (..),
  roles,
  Closing (..),
  cancelCases,
  finalizeCases,
  finalizeCase,
  continueCases,
  continueSiblingCase,
  ownRef,
  purposeCases,
  some,
  none,
  bytes,
  refAt,
  prover,
  wallet,
  walletIn,
  walletOut,
  lateIn,
  inline,
  stepDatum,
  withThread,
) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Data.Word (Word8)
import PlutusLedgerApi.V1.Value (valueOf)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import Testing.Differential (Case (..), Expect (..))
import Testing.Tx

bytes :: Int -> Word8 -> BS.ByteString
bytes = BS.replicate

hash28 :: Word8 -> BuiltinByteString
hash28 = toBuiltin . bytes 28

policy :: Word8 -> CurrencySymbol
policy = CurrencySymbol . hash28

token :: BS.ByteString -> TokenName
token = TokenName . toBuiltin

-- | The scripts and policies a finalizer is parameterised by.
data Roles = Roles
  { proofPolicy :: CurrencySymbol
  , proofAddress :: Address
  , threadPolicy :: CurrencySymbol
  }

-- | The thread policy sorts below the proof policy: its redeemer comes first.
roles :: Roles
roles =
  Roles
    { proofPolicy = policy 0xaa
    , proofAddress = Address (ScriptCredential (ScriptHash (hash28 0xf9))) Nothing
    , threadPolicy = policy 0x10
    }

otherPolicy :: CurrencySymbol
otherPolicy = policy 0x77

ownHash, otherScript :: ScriptHash
ownHash = ScriptHash (hash28 0x5c)
otherScript = ScriptHash (hash28 0x5d)

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (toBuiltin (bytes 32 w)))

-- | The step's input; a wallet input before it; a second thread at the same
-- script and an input at another script after it.
ownRef, walletRef, siblingRef, thirdRef, lateRef :: TxOutRef
ownRef = refAt 0x44 1
walletRef = refAt 0x22 0
siblingRef = refAt 0x44 2
thirdRef = refAt 0x44 3
lateRef = refAt 0x66 0

-- | The prover, and keys that sort before and after it.
prover, earlyKey, lateKey :: PubKeyHash
prover = PubKeyHash (hash28 0xb0)
earlyKey = PubKeyHash (hash28 0xa0)
lateKey = PubKeyHash (hash28 0xc0)

proverBytes :: Data
proverBytes = B (bytes 28 0xb0)

wallet :: Address
wallet = Address (PubKeyCredential prover) Nothing

walletIn :: TxInInfo
walletIn = TxInInfo walletRef (TxOut wallet (adaValue 7_000_000) NoOutputDatum Nothing)

-- | A key input holding one token: one detached from its script, say.
keyHolding :: CurrencySymbol -> BS.ByteString -> TxInInfo
keyHolding symbol name = TxInInfo walletRef (TxOut wallet (value 7_000_000 [(symbol, token name, 1)]) NoOutputDatum Nothing)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

lateIn :: TxInInfo
lateIn = TxInInfo lateRef (TxOut (Address (ScriptCredential otherScript) Nothing) (adaValue 2_000_000) NoOutputDatum Nothing)

inline :: Data -> OutputDatum
inline = OutputDatum . Datum . dataToBuiltinData

some :: Data -> Data
some x = Constr 0 [x]

none :: Data
none = Constr 1 []

-- | @StepDatum { fraud_prover, data }@
stepDatum :: Data -> Data
stepDatum option = Constr 0 [proverBytes, option]

threadLovelace :: Integer
threadLovelace = 5_000_000

threadOut :: [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxOut
threadOut assets = flip (TxOut (Address (ScriptCredential ownHash) Nothing) (value threadLovelace assets)) Nothing

threadIn :: CurrencySymbol -> BS.ByteString -> Data -> TxInInfo
threadIn thread name datum = TxInInfo ownRef (threadOut [(thread, token name, 1)] (inline datum))

-- | Replaces the step's own input.
withThread :: TxOut -> Tx -> Tx
withThread out tx = tx {inputs = TxInInfo ownRef out : [i | i <- tx.inputs, txInInfoOutRef i /= ownRef]}

position :: Eq a => a -> [a] -> Integer
position x xs = maybe 0 toInteger (elemIndex x xs)

-- | Where the ledger puts the step's input.
inputAt :: Tx -> Integer
inputAt tx = position ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx))

-- | Where the ledger puts a purpose's redeemer once the step has its own.
redeemerAt :: Tx -> ScriptPurpose -> Integer
redeemerAt tx purpose =
  position purpose (fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx {redeemers = (Spending ownRef, I 0) : tx.redeemers})))

-- | The step spends its input with a redeemer built from the transaction.
spend :: [Data] -> String -> Expect -> Tx -> (Tx -> Data) -> Case
spend parameters label expect tx redeemer =
  Case
    { name = label
    , params = parameters
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer tx) : tx.redeemers} ownRef
    , expect
    }

{- | PORT-STATE, "Aiken defects the port does not copy": the skeleton counts no
thread inputs, and thread tokens of one name may coexist.
-}
siblingDefect :: String
siblingDefect =
  "threads of one name spent together are all satisfied by one burn or one continued output, so a thread token leaves the step scripts and can mint a fraud proof (lib/midgard/fraud-proofs/common.ak:474-517, :717, :979; PORT-STATE, Aiken defects)"

-- * Cancel

burnForCancellation, success :: BS.ByteString -> Data
burnForCancellation name = Constr 2 [B name]
success name = Constr 1 [B name]

cancelTx :: CurrencySymbol -> BS.ByteString -> Data -> Tx
cancelTx thread name datum =
  emptyTx
    { inputs = [threadIn thread name datum]
    , outputs = [walletOut]
    , mint = [(thread, token name, -1)]
    , signatories = [prover]
    , redeemers = [(Minting thread, burnForCancellation name)]
    }

{- | The @Cancel@ arm of a step. @parameters@ gives the script's parameters for
a thread policy; @state@ is the @data@ option of a step datum the thread may
hold at this step.
-}
cancelCases :: (CurrencySymbol -> [Data]) -> BS.ByteString -> Data -> [Case]
cancelCases parameters name state =
  [ cancel "cancel: the thread alone" Accept base
  , cancel
      "cancel: among other inputs and signers"
      Accept
      base
        { inputs = walletIn : lateIn : base.inputs
        , signatories = [earlyKey, prover, lateKey]
        , redeemers = (Spending lateRef, I 0) : base.redeemers
        }
  , cancel "cancel: a thread with no state" Accept (cancelTx thread name (stepDatum none))
  , -- The spent datum is read by position; Aiken does not cast it either.
    cancel "cancel: the step datum has a third field" Accept (cancelTx thread name (Constr 0 [proverBytes, state, I 9]))
  , -- Two threads opened for the same block and category hold tokens of the
    -- same name. Each `cancel` is satisfied by the one burn, and the second
    -- token leaves the step scripts: here to another script under a datum of
    -- the attacker's choosing.
    cancel
      "cancel: a sibling thread's token is kept"
      (AikenDefect siblingDefect)
      (withSiblings [siblingRef] base)
        { outputs = [TxOut (Address (ScriptCredential otherScript) Nothing) (value 2_000_000 [(thread, token name, 1)]) (inline (stepDatum (some (I 0)))) Nothing]
        }
  , cancel
      "cancel: two threads, one burn, a token to a key"
      (AikenDefect siblingDefect)
      (withSiblings [siblingRef] base) {outputs = [freed 1]}
  , cancel
      "cancel: three threads of one name"
      (AikenDefect siblingDefect)
      (withSiblings [siblingRef, thirdRef] base) {outputs = [freed 2]}
  , cancel
      "cancel: a sibling at another script"
      (AikenDefect siblingDefect)
      base
        { inputs = TxInInfo lateRef (TxOut (Address (ScriptCredential otherScript) Nothing) (value 2_000_000 [(thread, token name, 1)]) (inline datum) Nothing) : base.inputs
        , outputs = [freed 1]
        , redeemers = (Spending lateRef, I 0) : base.redeemers
        }
  , -- A token already detached comes back as a plain input.
    cancel
      "cancel: a detached token is spent beside it"
      (AikenDefect siblingDefect)
      base {inputs = keyHolding thread name : base.inputs, outputs = [freed 1]}
  , -- What the rule does not refuse: another name, another policy.
    cancel
      "cancel: beside a thread of another name"
      Accept
      base
        { inputs = TxInInfo siblingRef (threadOut [(thread, token otherName, 1)] (inline datum)) : base.inputs
        , redeemers = (Spending siblingRef, I 0) : base.redeemers
        }
  , cancel "cancel: beside the name under another policy" Accept base {inputs = keyHolding otherPolicy name : base.inputs}
  , -- The thread policy's redeemer.
    cancelWith "cancel: mint redeemer index past the end" Reject base (\tx -> Constr 0 [I (inputAt tx), I 2])
  , cancelWith "cancel: mint redeemer index negative" Reject base (\tx -> Constr 0 [I (inputAt tx), I (-1)])
  , cancelWith "cancel: the index names the spend redeemer" Reject base (\tx -> Constr 0 [I (inputAt tx), I 0])
  , cancelWith
      "cancel: the index names another policy's burn"
      Reject
      base
        { mint = (otherPolicy, token name, -1) : base.mint
        , redeemers = (Minting otherPolicy, burnForCancellation name) : base.redeemers
        }
      (\tx -> Constr 0 [I (inputAt tx), I (redeemerAt tx (Minting otherPolicy))])
  , cancel "cancel: the thread policy runs Success" Reject base {redeemers = [(Minting thread, success name)]}
  , cancel "cancel: the burn names another token" Reject base {redeemers = [(Minting thread, burnForCancellation otherName)]}
  , -- The spent thread.
    cancelWith
      "cancel: input index names another input"
      Reject
      base {inputs = walletIn : base.inputs}
      (\tx -> Constr 0 [I 0, I (redeemerAt tx (Minting thread))])
  , -- Only the output reference tells the step's input from another thread,
    -- whose token the burn names here.
    cancelWith
      "cancel: input index names another thread"
      Reject
      base
        { inputs = TxInInfo siblingRef (threadOut [(thread, token otherName, 1)] (inline datum)) : base.inputs
        , mint = [(thread, token otherName, -1)]
        , redeemers = [(Spending siblingRef, I 0), (Minting thread, burnForCancellation otherName)]
        }
      (\tx -> Constr 0 [I 1, I (redeemerAt tx (Minting thread))])
  , cancelWith "cancel: input index past the end" Reject base (\tx -> Constr 0 [I 1, I (redeemerAt tx (Minting thread))])
  , cancelWith "cancel: input index negative" Reject base (\tx -> Constr 0 [I (-1), I (redeemerAt tx (Minting thread))])
  , cancel
      "cancel: the thread holds a second policy"
      Reject
      (withThread (threadOut [(thread, token name, 1), (otherPolicy, token "x", 1)] (inline datum)) base)
  , cancel
      "cancel: the thread holds a second token name"
      Reject
      (withThread (threadOut [(thread, token name, 1), (thread, token otherName, 1)] (inline datum)) base)
  , cancel "cancel: the thread holds two tokens" Reject (withThread (threadOut [(thread, token name, 2)] (inline datum)) base)
  , cancel
      "cancel: the token is of another policy"
      Reject
      (withThread (threadOut [(otherPolicy, token name, 1)] (inline datum)) base)
  , cancel "cancel: the thread holds no token" Reject (withThread (threadOut [] (inline datum)) base)
  , cancel "cancel: the thread has no datum" Reject (withThread (threadOut [(thread, token name, 1)] NoOutputDatum) base)
  , -- The prover.
    cancel "cancel: another key signs" Reject base {signatories = [earlyKey, lateKey]}
  , cancel "cancel: nobody signs" Reject base {signatories = []}
  , -- Redeemer shapes Aiken refuses and the port does not read.
    cancelWith
      "cancel: a third redeemer field"
      (ShapeOnly "the two indexes are read and checked as before; the further field is not read and reaches no output")
      base
      (\tx -> Constr 0 [I (inputAt tx), I (redeemerAt tx (Minting thread)), I 9])
  , cancel
      "cancel: the burn redeemer has a second field"
      (ShapeOnly "its constructor and its name are read, and the name must be the spent token's; the further field is not read")
      base {redeemers = [(Minting thread, Constr 2 [B name, I 9])]}
  ]
  where
    thread = roles.threadPolicy
    datum = stepDatum state
    base = cancelTx thread name datum
    withSiblings refs tx =
      tx
        { inputs = [TxInInfo ref (threadOut [(thread, token name, 1)] (inline datum)) | ref <- refs] <> tx.inputs
        , redeemers = [(Spending ref, I 0) | ref <- refs] <> tx.redeemers
        }
    freed n = TxOut wallet (value 2_000_000 [(thread, token name, n)]) NoOutputDatum Nothing
    otherName = name <> "x"
    cancelWith = spend (parameters thread)
    cancel label expect tx = cancelWith label expect tx (\t -> Constr 0 [I (inputAt t), I (redeemerAt t (Minting thread))])

-- * Finalize

{- | A finalizer: its parameters for the given roles, the name of the thread
token it closes, and states of its family it accepts and refuses (the value
inside @Some@).
-}
data Closing = Closing
  { parameters :: Roles -> [Data]
  , threadName :: BS.ByteString
  , established :: [(String, Data)]
  , refused :: [(String, Data)]
  }

proofDatum :: Data
proofDatum = Constr 0 [proverBytes]

proofOut :: Roles -> [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxOut
proofOut r assets = flip (TxOut r.proofAddress (value threadLovelace assets)) Nothing

finalizeTx :: Roles -> BS.ByteString -> Data -> Tx
finalizeTx r name datum =
  let tx =
        emptyTx
          { inputs = [threadIn r.threadPolicy name datum]
          , outputs = [proofOut r [(r.proofPolicy, token name, 1)] (inline proofDatum)]
          , mint = [(r.threadPolicy, token name, -1), (r.proofPolicy, token name, 1)]
          , redeemers = [(Minting r.threadPolicy, success name), (Minting r.proofPolicy, I 0)]
          }
   in withProofRedeemer r (Constr 0 [B name, I (redeemerAt tx (Minting r.threadPolicy))]) tx

withProofRedeemer :: Roles -> Data -> Tx -> Tx
withProofRedeemer r redeemer tx =
  tx {redeemers = (Minting r.proofPolicy, redeemer) : [x | x <- tx.redeemers, fst x /= Minting r.proofPolicy]}

-- | The first output at the proof address, or the first output.
outputAt :: Roles -> Tx -> Integer
outputAt r tx = maybe 0 toInteger (findIndex (\o -> txOutAddress o == r.proofAddress) tx.outputs)

finalizeRedeemer :: Roles -> Tx -> Data
finalizeRedeemer r tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAt r tx), I (redeemerAt tx (Minting r.proofPolicy))]]

-- | One finalization of a thread whose step datum holds the given @data@ option.
finalizeCase :: Closing -> String -> Expect -> Data -> Case
finalizeCase closing label expect option =
  spend (closing.parameters roles) label expect (finalizeTx roles closing.threadName (stepDatum option)) (finalizeRedeemer roles)

-- | The @Continue@ arm of a finalizer.
finalizeCases :: Closing -> [Case]
finalizeCases closing =
  [finalizeCase closing ("finalize: " <> label) Accept (some state) | (label, state) <- closing.established]
    <> [finalizeCase closing ("finalize: " <> label) Reject (some state) | (label, state) <- closing.refused]
    <> [ finalize
          "finalize: among other inputs and outputs"
          Accept
          base
            { inputs = walletIn : lateIn : base.inputs
            , outputs = walletOut : base.outputs <> [walletOut]
            , signatories = [earlyKey]
            , redeemers = (Spending lateRef, I 0) : base.redeemers
            }
       , spend
          (closing.parameters swapped)
          "finalize: the proof policy sorts first"
          Accept
          (finalizeTx swapped name datum)
          (finalizeRedeemer swapped)
       , finalize "finalize: lovelace is added" Accept base {outputs = [(proof (inline proofDatum)) {txOutValue = value 9_000_000 [(roles.proofPolicy, token name, 1)]}]}
       , -- The spent datum is read by position; Aiken does not cast it either.
         finalize "finalize: the step datum has a third field" Accept (finalizeTx roles name (Constr 0 [proverBytes, some state, I 9]))
       , -- Two threads opened for the same block and category hold tokens of
         -- the same name. Each `finalize` is satisfied by the one output and
         -- the one burn, and the second token leaves the step scripts.
         finalize
          "finalize: a sibling thread's token is kept"
          (AikenDefect siblingDefect)
          base
            { inputs = TxInInfo siblingRef (threadOut [(thread, token name, 1)] (inline datum)) : base.inputs
            , outputs = base.outputs <> [freed]
            , redeemers = (Spending siblingRef, I 0) : base.redeemers
            }
       , finalize
          "finalize: a detached token is spent beside it"
          (AikenDefect siblingDefect)
          base {inputs = keyHolding thread name : base.inputs, outputs = base.outputs <> [freed]}
       , -- What the rule does not refuse: another name, another policy.
         finalize
          "finalize: beside a thread of another name"
          Accept
          base
            { inputs = TxInInfo siblingRef (threadOut [(thread, token otherName, 1)] (inline datum)) : base.inputs
            , redeemers = (Spending siblingRef, I 0) : base.redeemers
            }
       , finalize "finalize: beside the name under another policy" Accept base {inputs = keyHolding otherPolicy name : base.inputs}
       , -- The spent thread.
         finalizeWith
          "finalize: input index names another input"
          Reject
          base {inputs = walletIn : base.inputs}
          (\tx -> arguments 0 (outputAt roles tx) (proofAt tx))
       , -- Only the output reference tells the step's input from another
         -- thread, which the output and the proof redeemer name here.
         finalizeWith
          "finalize: input index names another thread"
          Reject
          ( withProofRedeemer
              roles
              (Constr 0 [B otherName, I 2])
              base
                { inputs = TxInInfo siblingRef (threadOut [(thread, token otherName, 1)] (inline datum)) : base.inputs
                , outputs = [proofOut roles [(roles.proofPolicy, token otherName, 1)] (inline proofDatum)]
                , redeemers = (Spending siblingRef, I 0) : base.redeemers
                }
          )
          (\tx -> arguments 1 (outputAt roles tx) (proofAt tx))
       , finalizeWith "finalize: input index past the end" Reject base (\tx -> arguments 1 (outputAt roles tx) (proofAt tx))
       , finalizeWith "finalize: input index negative" Reject base (\tx -> arguments (-1) (outputAt roles tx) (proofAt tx))
       , finalize
          "finalize: the thread holds a second policy"
          Reject
          (withThread (threadOut [(thread, token name, 1), (otherPolicy, token "x", 1)] (inline datum)) base)
       , finalize "finalize: the thread holds two tokens" Reject (withThread (threadOut [(thread, token name, 2)] (inline datum)) base)
       , finalize
          "finalize: the token is of another policy"
          Reject
          (withThread (threadOut [(otherPolicy, token name, 1)] (inline datum)) base)
       , finalize "finalize: the thread holds no token" Reject (withThread (threadOut [] (inline datum)) base)
       , finalize
          "finalize: the thread is at a key address"
          (ProvenRedundant "L15: the output a spending script runs for has that script's hash as its payment credential")
          (withThread ((threadOut [(thread, token name, 1)] (inline datum)) {txOutAddress = wallet}) base)
       , finalize "finalize: the thread has no datum" Reject (withThread (threadOut [(thread, token name, 1)] NoOutputDatum) base)
       , finalize "finalize: the thread has no state" Reject (finalizeTx roles name (stepDatum none))
       , -- Aiken builds the proof datum from the stored prover unread.
         finalize
          "finalize: the prover is not bytes"
          Accept
          (finalizeTx roles name (Constr 0 [I 5, some state])) {outputs = [proof (inline (Constr 0 [I 5]))]}
       , -- The output.
         finalizeWith
          "finalize: output index names another output"
          Reject
          base {outputs = walletOut : base.outputs}
          (\tx -> arguments (inputAt tx) 0 (proofAt tx))
       , finalizeWith "finalize: output index past the end" Reject base (\tx -> arguments (inputAt tx) 1 (proofAt tx))
       , finalizeWith "finalize: output index negative" Reject base (\tx -> arguments (inputAt tx) (-1) (proofAt tx))
       , finalize
          "finalize: lovelace leaves the thread"
          Reject
          base {outputs = [(proof (inline proofDatum)) {txOutValue = value (threadLovelace - 1) [(roles.proofPolicy, token name, 1)]}]}
       , finalize
          "finalize: the output is at another script"
          Reject
          base {outputs = [(proof (inline proofDatum)) {txOutAddress = Address (ScriptCredential otherScript) Nothing}]}
       , finalize
          "finalize: the proof address with a stake key"
          Reject
          base {outputs = [(proof (inline proofDatum)) {txOutAddress = roles.proofAddress {addressStakingCredential = Just (StakingHash (PubKeyCredential prover))}}]}
       , finalize "finalize: the proof token has another name" Reject base {outputs = [proofOut roles [(roles.proofPolicy, token otherName, 1)] (inline proofDatum)]}
       , finalize "finalize: the output holds two proof tokens" Reject base {outputs = [proofOut roles [(roles.proofPolicy, token name, 2)] (inline proofDatum)]}
       , finalize
          "finalize: the output holds a second asset"
          Reject
          base {outputs = [proofOut roles [(roles.proofPolicy, token name, 1), (otherPolicy, token "x", 1)] (inline proofDatum)]}
       , finalize "finalize: the output keeps the thread token" Reject base {outputs = [proofOut roles [(thread, token name, 1)] (inline proofDatum)]}
       , finalize "finalize: the output holds no token" Reject base {outputs = [proofOut roles [] (inline proofDatum)]}
       , finalize "finalize: the output has no datum" Reject base {outputs = [proof NoOutputDatum]}
       , finalize
          "finalize: the output's datum is a hash"
          Reject
          base {outputs = [proof (OutputDatumHash datumHash)], datums = [(datumHash, Datum (dataToBuiltinData proofDatum))]}
       , finalize "finalize: the proof names another prover" Reject base {outputs = [proof (inline (Constr 0 [B (bytes 28 0xb1)]))]}
       , finalize "finalize: the proof datum has a second field" Reject base {outputs = [proof (inline (Constr 0 [proverBytes, I 0]))]}
       , finalize "finalize: the proof datum under constructor 1" Reject base {outputs = [proof (inline (Constr 1 [proverBytes]))]}
       , finalize "finalize: the output has a reference script" Reject base {outputs = [(proof (inline proofDatum)) {txOutReferenceScript = Just otherScript}]}
       , -- The fraud proof policy's redeemer.
         finalizeWith "finalize: proof redeemer index past the end" Reject base (\tx -> arguments (inputAt tx) (outputAt roles tx) 3)
       , finalizeWith "finalize: proof redeemer index negative" Reject base (\tx -> arguments (inputAt tx) (outputAt roles tx) (-1))
       , finalizeWith "finalize: the index names the spend redeemer" Reject base (\tx -> arguments (inputAt tx) (outputAt roles tx) 0)
       , -- `Success { name }` has the name where the proof redeemer has it.
         finalizeWith
          "finalize: the index names the thread policy's"
          Reject
          base
          (\tx -> arguments (inputAt tx) (outputAt roles tx) (redeemerAt tx (Minting thread)))
       , finalize "finalize: the proof redeemer names another token" Reject (withProofRedeemer roles (Constr 0 [B otherName, I 1]) base)
       , -- Redeemer shapes Aiken refuses and the port does not read.
         finalizeWith
          "finalize: Continue with a second field"
          (ShapeOnly "the arguments are the first field and are read as before; the further field is not read and reaches no output")
          base
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAt roles tx), I (proofAt tx)], I 9])
       , finalizeWith
          "finalize: the arguments have a fourth field"
          (ShapeOnly "the three indexes are read and checked as before; the further field is not read and reaches no output")
          base
          (\tx -> Constr 1 [Constr 0 [I (inputAt tx), I (outputAt roles tx), I (proofAt tx), I 9]])
       , finalizeWith
          "finalize: the arguments under constructor 1"
          (ShapeOnly "a one-constructor record has no arm to select; its three indexes are read and checked as before")
          base
          (\tx -> Constr 1 [Constr 1 [I (inputAt tx), I (outputAt roles tx), I (proofAt tx)]])
       , finalize
          "finalize: the proof redeemer has a third field"
          (ShapeOnly "its name is read and must be the spent token's; this script reads nothing else of it")
          (withProofRedeemer roles (Constr 0 [B name, I 1, I 9]) base)
       , finalize
          "finalize: the proof redeemer's index is bytes"
          (ShapeOnly "its name is read and must be the spent token's; the index is the fraud proof policy's to read, not this script's")
          (withProofRedeemer roles (Constr 0 [B name, B ""]) base)
       , finalize
          "finalize: the proof redeemer under constructor 1"
          (ShapeOnly "a one-constructor record has no arm to select; its name is read and must be the spent token's")
          (withProofRedeemer roles (Constr 1 [B name, I 1]) base)
       ]
  where
    name = closing.threadName
    otherName = name <> "x"
    thread = roles.threadPolicy
    state = case closing.established of
      (_, s) : _ -> s
      [] -> error "a finalizer accepts some state"
    datum = stepDatum (some state)
    base = finalizeTx roles name datum
    proof = proofOut roles [(roles.proofPolicy, token name, 1)]
    freed = TxOut wallet (value 2_000_000 [(thread, token name, 1)]) NoOutputDatum Nothing
    datumHash = DatumHash (toBuiltin (bytes 32 0x99))
    swapped = roles {proofPolicy = policy 0x05}
    proofAt tx = redeemerAt tx (Minting roles.proofPolicy)
    arguments i o m = Constr 1 [Constr 0 [I i, I o, I m]]
    finalizeWith = spend (closing.parameters roles)
    finalize label expect tx = finalizeWith label expect tx (finalizeRedeemer roles)

-- * Continue, for a step that moves the thread on

{- | The skeleton of a @Continue@ arm through @common.continue@: the continued
thread, the value rule, the mover and the spent thread. @tx@ is a transaction
the step accepts: it spends 'ownRef', its one output is the continued thread
with a state, and 'prover' signs. @redeemer@ builds the step's redeemer for a
transaction, given a change to the input and output indexes it would name.
@route@ labels the cases, so that two arms of one script do not share a name.
-}
continueCases :: String -> [Data] -> CurrencySymbol -> BS.ByteString -> Tx -> (((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data) -> [Case]
continueCases route parameters thread name tx redeemer =
  [ on
      "among other inputs, outputs, signers and references"
      Accept
      tx
        { inputs = walletIn : lateIn : tx.inputs
        , referenceInputs = TxInInfo (refAt 0x01 0) walletOut : tx.referenceInputs
        , outputs = walletOut : tx.outputs <> [walletOut]
        , signatories = [earlyKey, prover, lateKey]
        , redeemers = (Spending lateRef, I 0) : tx.redeemers
        }
  , output "lovelace is added" Accept next {txOutValue = value 9_000_000 held}
  , output "the output is at another script" Reject next {txOutAddress = Address (ScriptCredential otherScript) Nothing}
  , output "the output is at this step's script" Reject next {txOutAddress = txOutAddress spent}
  , output "the output is at a key" Reject next {txOutAddress = wallet}
  , output
      "the next script is only the output's stake credential"
      Reject
      next {txOutAddress = Address (ScriptCredential otherScript) (Just (StakingHash (addressCredential (txOutAddress next))))}
  , output "lovelace leaves the thread" Reject next {txOutValue = value (lovelace next - 1) held}
  , output "the output holds no token" Reject next {txOutValue = value (lovelace next) []}
  , output "the output's token has another name" Reject next {txOutValue = value (lovelace next) [(thread, token (BS.take 31 name <> "x"), 1)]}
  , output "the output holds two tokens" Reject next {txOutValue = value (lovelace next) [(thread, token name, 2)]}
  , output "the output's token is of another policy" Reject next {txOutValue = value (lovelace next) [(otherPolicy, token name, 1)]}
  , output "the output holds a second asset" Reject next {txOutValue = value (lovelace next) (held <> [(otherPolicy, token "x", 1)])}
  , output "the output has no datum" Reject next {txOutDatum = NoOutputDatum}
  , on
      "the output's datum is a hash"
      Reject
      tx {outputs = [next {txOutDatum = OutputDatumHash datumHash}], datums = [(datumHash, Datum (dataToBuiltinData written))]}
  , output "the output has a reference script" Reject next {txOutReferenceScript = Just otherScript}
  , writing "the output names another prover" (Constr 0 [B (bytes 28 0xb1), writtenOption])
  , writing "the output's prover is not bytes" (Constr 0 [I 0, writtenOption])
  , writing "the output's step datum has a third field" (Constr 0 [proverBytes, writtenOption, I 9])
  , writing "the output's step datum under constructor 1" (Constr 1 [proverBytes, writtenOption])
  , writing "the output has no state" (stepDatum none)
  , writing "the output's Some has a second field" (stepDatum (Constr 0 [writtenState, I 9]))
  , on "the prover does not sign" Reject tx {signatories = [earlyKey, lateKey]}
  , on "nobody signs" Reject tx {signatories = []}
  , indexed "output index past the end" tx (\(i, _) -> (i, 1))
  , indexed "output index negative" tx (\(i, _) -> (i, -1))
  , indexed "output index names another output" tx {outputs = walletOut : tx.outputs} (\(i, _) -> (i, 0))
  , indexed "input index names another input" tx {inputs = walletIn : tx.inputs} (\(_, o) -> (0, o))
  , indexed "input index past the end" tx (\(_, o) -> (1, o))
  , indexed "input index negative" tx (\(_, o) -> (-1, o))
  , on "the thread holds a second asset" Reject (withThread spent {txOutValue = value (lovelace spent) (held <> [(otherPolicy, token "x", 1)])} tx)
  , on "the thread holds no token" Reject (withThread spent {txOutValue = value (lovelace spent) []} tx)
  , on "the spent prover is not bytes" Reject (withThread spent {txOutDatum = inline (Constr 0 [I 0, spentOption])} tx)
  , -- The spent datum is read by position; Aiken does not cast it either.
    on "the spent step datum has a third field" Accept (withThread spent {txOutDatum = inline (Constr 0 [proverBytes, spentOption, I 9])} tx)
  , -- Thread-token uniqueness (D2).
    continueSiblingCase route parameters thread name tx (redeemer id)
  , on
      "a detached token is spent beside it"
      (AikenDefect siblingDefect)
      tx
        { inputs = keyHolding thread name : tx.inputs
        , outputs = tx.outputs <> [TxOut wallet (value 2_000_000 held) NoOutputDatum Nothing]
        }
  ]
  where
    on label expect edited = spend parameters (route <> ": " <> label) expect edited (redeemer id)
    output label expect out = on label expect tx {outputs = [out]}
    writing label datum = output label Reject next {txOutDatum = inline datum}
    indexed label edited indexes = spend parameters (route <> ": " <> label) Reject edited (redeemer indexes)
    held = [(thread, token name, 1)]
    lovelace out = valueOf (txOutValue out) adaSymbol adaToken
    datumHash = DatumHash (toBuiltin (bytes 32 0x99))
    spent = case [txInInfoResolved i | i <- tx.inputs, txInInfoOutRef i == ownRef] of
      [out] -> out
      _ -> error "a move spends the step's input"
    next = case tx.outputs of
      [out] -> out
      _ -> error "a move has one output, the continued thread"
    stored out = case txOutDatum out of
      OutputDatum (Datum d) | Constr 0 [_, option] <- builtinDataToData d -> (builtinDataToData d, option)
      _ -> error "a thread holds an inline step datum"
    spentOption = snd (stored spent)
    (written, writtenOption) = stored next
    writtenState = case writtenOption of
      Constr 0 [state] -> state
      _ -> error "a move writes a state"

{- | The sibling of an accepted move: @tx@ is a transaction the step accepts
with the redeemer @redeemer@ builds, spending 'ownRef'. A second thread with
the same output is spent beside it and names the same continued output, and
its token is paid to a key.
-}
continueSiblingCase :: String -> [Data] -> CurrencySymbol -> BS.ByteString -> Tx -> (Tx -> Data) -> Case
continueSiblingCase route parameters thread name tx redeemer =
  spend
    parameters
    (route <> ": a sibling thread's token is kept")
    (AikenDefect siblingDefect)
    tx
      { inputs = [TxInInfo siblingRef (txInInfoResolved i) | i <- tx.inputs, txInInfoOutRef i == ownRef] <> tx.inputs
      , outputs = tx.outputs <> [TxOut wallet (value 2_000_000 [(thread, token name, 1)]) NoOutputDatum Nothing]
      , redeemers = (Spending siblingRef, redeemer tx) : tx.redeemers
      }
    redeemer

-- * Other purposes

{- | The purposes a step does not handle, for the @else@ title. The script
hash doubles as a policy and a staking credential.
-}
purposeCases :: [Data] -> [Case]
purposeCases parameters =
  [ Case "minting purpose" parameters (mintingContext mintTx own) Reject
  , Case "rewarding purpose" parameters (rewardingContext rewardTx credential) Reject
  , Case "certifying purpose" parameters (certifyingContext certTx 0) Reject
  ]
  where
    own = policy 0x5c
    credential = ScriptCredential ownHash
    redeemer = Constr 0 [I 0, I 0]
    mintTx = emptyTx {mint = [(own, token "t", 1)], redeemers = [(Minting own, redeemer)]}
    rewardTx = emptyTx {withdrawals = [(credential, 0)], redeemers = [(Rewarding credential, redeemer)]}
    cert = TxCertRegStaking credential Nothing
    certTx = emptyTx {certs = [cert], redeemers = [(Certifying 0 cert, redeemer)]}
