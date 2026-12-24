module Validators.StateQueueYields.RemoveFraudulent (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, sort)
import Data.Maybe (fromMaybe)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.StateQueueYields.RemoveFixtures

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "state_queue_yields.remove_fraudulent"
    [ differentialPort ledger "state_queue_yields.remove_fraudulent.withdraw" cases
    , differentialPort ledger "state_queue_yields.remove_fraudulent.else" purposes
    ]

-- Identities -------------------------------------------------------------------

activeHash, retiredHash, fraudHash, yieldHash :: BuiltinByteString
activeHash = h28 0x63
retiredHash = h28 0x64
fraudHash = h28 0x66
yieldHash = h28 0x88

activeCs, retiredCs, fraudCs :: CurrencySymbol
activeCs = CurrencySymbol activeHash
retiredCs = CurrencySymbol retiredHash
fraudCs = CurrencySymbol fraudHash

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash yieldHash)

paramsWith :: Data -> [Data]
paramsWith mAvail = [bData sqHash, bData hubHash, bData lockHash, bData activeHash, bData retiredHash, bData fraudHash, mAvail]

parameters :: [Data]
parameters = paramsWith (Constr 0 [bData availHash])

-- | The fraud-proved block.
faultyKey :: BuiltinByteString
faultyKey = targetKey

faultyRef, proofRef, activeElRef, retiredElRef :: TxOutRef
faultyRef = targetRef
proofRef = refAt 0x50 0
activeElRef = refAt 0x60 0
retiredElRef = refAt 0x61 0

anchorOp, faultyOp, childOp, belowOp, aboveOp, prover :: BuiltinByteString
anchorOp = h28 0xb5
faultyOp = h28 0xbb
childOp = h28 0xbc
belowOp = h28 0xb0
aboveOp = h28 0xc0
prover = h28 0xdd

badState, validationTrace :: BuiltinByteString
badState = toBuiltin (BS.pack [0, 0, 0, 1])
validationTrace = toBuiltin (BS.pack [0, 0, 0, 6])

proofNameOf :: BuiltinByteString -> BuiltinByteString -> BuiltinByteString
proofNameOf = Builtins.appendByteString

badProof, traceProof :: BuiltinByteString
badProof = proofNameOf badState faultyKey
traceProof = proofNameOf validationTrace faultyKey

-- | `env.fraud_prover_reward`
reward :: Integer
reward = 400_000_000

proverAddress :: Address
proverAddress = Address (PubKeyCredential (PubKeyHash prover)) Nothing

challengeName, otherChallenge :: BuiltinByteString
challengeName = dachName 0xe5
otherChallenge = dachName 0xe6

terminalIn :: TxInInfo
terminalIn = TxInInfo terminalRef (terminalOut challengeName (terminalDatum challengeName False))

lockIn :: TxInInfo
lockIn =
  TxInInfo lockRef (TxOut lockAddress (value 2_000_000 [(hubCs, lockName, 1)]) (inline (Constr 1 [bData faultyKey, Constr 0 [bData badProof]])) Nothing)

proofOut :: BuiltinByteString -> TxOut
proofOut name = TxOut (scriptAddress fraudHash) (value 2_000_000 [(fraudCs, TokenName name, 1)]) (inline (Constr 0 [bData prover])) Nothing

proofIn :: BuiltinByteString -> TxInInfo
proofIn name = TxInInfo proofRef (proofOut name)

rewardOut :: Integer -> TxOut
rewardOut amount = TxOut proverAddress (adaValue amount) NoOutputDatum Nothing

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

-- | A wallet output or input holding one token.
walletWith :: CurrencySymbol -> TokenName -> TxOut
walletWith cs tn = TxOut wallet (value 2_000_000 [(cs, tn, 1)]) NoOutputDatum Nothing

-- Operator directories -------------------------------------------------------------

activeRootName, retiredRootName :: TokenName
activeRootName = TokenName (ascii "MIDGARD_ACTIVE_OPERATORS")
retiredRootName = TokenName (ascii "MIDGARD_RETIRED_OPERATORS")

mact, mret :: BuiltinByteString -> TokenName
mact k = TokenName (Builtins.appendByteString (ascii "MACT") k)
mret k = TokenName (Builtins.appendByteString (ascii "MRET") k)

directoryEl :: TxOutRef -> BuiltinByteString -> CurrencySymbol -> TokenName -> Data -> TxInInfo
directoryEl r h cs tn d = TxInInfo r (TxOut (scriptAddress h) (value 2_000_000 [(cs, tn, 1)]) (inline d) Nothing)

-- | The active-operators root.
activeRootEl :: Maybe BuiltinByteString -> TxInInfo
activeRootEl link = directoryEl activeElRef activeHash activeCs activeRootName (element 0 (Constr 0 []) link)

-- | A retired-operators node with the given key.
retiredNodeEl :: BuiltinByteString -> Maybe BuiltinByteString -> TxInInfo
retiredNodeEl key link = directoryEl retiredElRef retiredHash retiredCs (mret key) (element 1 (Constr 0 [I 0]) link)

slashingArgs :: BuiltinByteString -> Data -> Data
slashingArgs op reason = Constr 0 [bData op, I 0, toData (refAt 0x70 0), I 1, reason]

badStateReason, lostDefenseReason :: Data
badStateReason = Constr 0 [I 1]
lostDefenseReason = Constr 1 [I 0]

activeSlash, retiredSlash :: BuiltinByteString -> Data
activeSlash op = Constr 4 [slashingArgs op badStateReason, Constr 0 [I 1]]
retiredSlash op = Constr 4 [slashingArgs op badStateReason]

-- A removal transaction --------------------------------------------------------------

data Slash
  = SlashActive
  | SlashRetired
  | AlreadySlashed TxInInfo TxInInfo
  | Descendant

data R = R
  { anchor :: TxInInfo
  , removed :: TxInInfo
  , continued :: TxOut
  , approach :: Integer
  -- ^ 0 `RemoveLastFraudulentBlock`, 1 `RemoveFraudulentBlocksLink`
  , slash :: Slash
  , proof :: TxInInfo
  , operator :: BuiltinByteString
  , target :: BuiltinByteString
  , burns :: [(CurrencySymbol, TokenName, Integer)]
  , others :: [TxOut]
  -- ^ outputs after the continued anchor
  , locks :: [TxInInfo]
  , extraInputs :: [TxInInfo]
  , extraRedeemers :: [(ScriptPurpose, Data)]
  }

parentNode, faultyNode, childNode :: Maybe BuiltinByteString -> Data
parentNode = element 1 (nodeData anchorOp none none)
faultyNode = element 1 (nodeData faultyOp none (some (bData badProof)))
childNode = element 1 (nodeData childOp none none)

parentIn :: TxInInfo
parentIn = TxInInfo parentRef (nodeOut parentKey (parentNode (Just faultyKey)))

-- | The fraud-proved block is the last of the queue, after a node; its
-- operator is active.
lastActive :: R
lastActive =
  R
    { anchor = parentIn
    , removed = TxInInfo faultyRef (nodeOut faultyKey (faultyNode Nothing))
    , continued = nodeOut parentKey (parentNode Nothing)
    , approach = 0
    , slash = SlashActive
    , proof = proofIn badProof
    , operator = faultyOp
    , target = faultyKey
    , burns = [(sqCs, blockName faultyKey, -1)]
    , others = [rewardOut reward]
    , locks = [lockIn]
    , extraInputs = []
    , extraRedeemers = []
    }

-- | The last block removed from the root; its operator is retired.
lastRootRetired :: R
lastRootRetired =
  lastActive
    { anchor = TxInInfo rootRef (rootOut (element 0 csData (Just faultyKey)))
    , continued = rootOut (element 0 csData Nothing)
    , slash = SlashRetired
    }

-- | The proved block's successor is pruned; its operator is in neither
-- directory.
linkAlready :: R
linkAlready =
  lastActive
    { anchor = TxInInfo faultyRef (nodeOut faultyKey (faultyNode (Just childKey)))
    , removed = TxInInfo childRef (nodeOut childKey (childNode (Just grandKey)))
    , continued = nodeOut faultyKey (faultyNode (Just grandKey))
    , approach = 1
    , slash = AlreadySlashed (activeRootEl (Just aboveOp)) (retiredNodeEl belowOp Nothing)
    , operator = childOp
    , burns = [(sqCs, blockName childKey, -1)]
    , others = [walletOut]
    }

-- | A descendant of a validation-trace conviction is pruned without a slash.
linkDescendant :: R
linkDescendant = linkAlready {slash = Descendant, proof = proofIn traceProof}

-- | A challenged successor is pruned beside its detached terminal.
challengedChild :: R
challengedChild =
  linkAlready
    { removed = TxInInfo childRef (nodeOut childKey (element 1 (nodeData childOp (challenged challengeName) none) Nothing))
    , continued = nodeOut faultyKey (faultyNode Nothing)
    , others = [terminalOut challengeName (terminalDatum challengeName True)]
    , extraInputs = [terminalIn]
    , extraRedeemers = [(Spending terminalRef, Constr 3 [I 0, I 0])]
    }

build :: R -> Tx
build r =
  let (slashMint, slashRedeemers, slashRefs) = case r.slash of
        SlashActive -> ([(activeCs, mact r.operator, -1)], [(Minting activeCs, activeSlash r.operator)], [])
        SlashRetired -> ([(retiredCs, mret r.operator, -1)], [(Minting retiredCs, retiredSlash r.operator)], [])
        AlreadySlashed a b -> ([], [], [a, b])
        Descendant -> ([], [], [])
      spends =
        [(Spending i.txInInfoOutRef, Constr 0 []) | i <- [r.anchor, r.removed]]
          <> [(Spending l.txInInfoOutRef, Constr 0 [I 0]) | l <- r.locks]
      tx0 =
        emptyTx
          { inputs = [r.anchor, r.removed] <> r.locks <> r.extraInputs
          , referenceInputs = r.proof : slashRefs
          , outputs = r.continued : r.others
          , mint = r.burns <> slashMint
          , withdrawals = [(yieldCred, 0)]
          , redeemers = (Rewarding yieldCred, Constr 0 []) : (Minting sqCs, I 0) : spends <> slashRedeemers <> r.extraRedeemers
          }
   in withMint (removalRedeemer r tx0) tx0

slashingData :: Slash -> Tx -> Data
slashingData s tx = case s of
  SlashActive -> Constr 0 [I (redeemerIx tx (Minting activeCs))]
  SlashRetired -> Constr 1 [I (redeemerIx tx (Minting retiredCs))]
  AlreadySlashed a b -> Constr 2 [I (refIx tx a.txInInfoOutRef), I (refIx tx b.txInInfoOutRef)]
  Descendant -> Constr 3 []

removalRedeemer :: R -> Tx -> Data
removalRedeemer r tx =
  Constr
    3
    [ I 0
    , bData r.operator
    , bData r.target
    , slashingData r.slash tx
    , I (refIx tx r.proof.txInInfoOutRef)
    , Constr r.approach [toData r.anchor.txInInfoOutRef, I 0]
    ]

refIx :: Tx -> TxOutRef -> Integer
refIx tx r =
  toInteger . fromMaybe (error "no such reference input") . elemIndex r . sort $ txInInfoOutRef <$> tx.referenceInputs

-- | The redeemer of a directory policy.
withDirectory :: CurrencySymbol -> Data -> Tx -> Tx
withDirectory cs = withRedeemer (Minting cs)

removal :: String -> Expect -> Tx -> Case
removal = rewardingCase yieldCred parameters

removalWith :: String -> Expect -> [Data] -> Tx -> Case
removalWith label verdict ps = rewardingCase yieldCred ps label verdict

withOutputs :: [TxOut] -> Tx -> Tx
withOutputs os tx = tx {outputs = os}

replaceRef :: TxOutRef -> TxOut -> Tx -> Tx
replaceRef r o tx = tx {referenceInputs = [if i.txInInfoOutRef == r then TxInInfo r o else i | i <- tx.referenceInputs]}

-- Cases ------------------------------------------------------------------------------

cases :: [Case]
cases =
  accepting
    <> redeemerCases
    <> proofCases
    <> admitCases
    <> lockCases
    <> slashCases
    <> bountyCases
    <> alreadySlashedCases
    <> removalCases
    <> burnCases
    <> armCases
    <> challengeCases
    <> shapeCases

accepting :: [Case]
accepting =
  [ removal "terminal block after a node, active slash pays the prover" Accept (build lastActive)
  , removal "terminal block after the root, retired slash pays the prover" Accept (build lastRootRetired)
  , removal "successor pruned, operator in neither directory" Accept (build linkAlready)
  , removal "successor of a validation-trace conviction pruned without a slash" Accept (build linkDescendant)
  , removal "validation-trace successor pruned under OperatorAlreadySlashed" Accept (build linkAlready {proof = proofIn traceProof})
  , removal "challenged successor pruned beside its detached terminal" Accept (build challengedChild)
  , removal
      "successor whose challenge is published needs no terminal"
      Accept
      (build linkAlready {removed = TxInInfo childRef (nodeOut childKey (element 1 (nodeData childOp (some (Constr 1 [bData (bytes 32 0xd0)])) none) (Just grandKey)))})
  , removal
      "anchor after the removed node among the inputs, wallets first and last"
      Accept
      ( build
          lastActive
            { anchor = TxInInfo (refAt 0x30 0) (nodeOut parentKey (parentNode (Just faultyKey)))
            , extraInputs = [walletIn walletRef, walletIn lateWalletRef]
            }
      )
  , removal
      "continued anchor second among the outputs"
      Accept
      ( mintField 5 (Constr 0 [toData parentRef, I 1]) $
          withOutputs [rewardOut reward, nodeOut parentKey (parentNode Nothing)] (build lastActive)
      )
  , removal
      "already slashed between two directory nodes"
      Accept
      ( build
          linkAlready
            { slash =
                AlreadySlashed
                  (directoryEl activeElRef activeHash activeCs (mact belowOp) (element 1 (Constr 0 [I 0]) (Just aboveOp)))
                  (retiredNodeEl belowOp (Just aboveOp))
            }
      )
  , removal
      "a staked prover output beside the reward is not a second claimant"
      Accept
      (build lastActive {others = [rewardOut reward, (rewardOut reward) {txOutAddress = staked proverAddress}]})
  , removal
      "continued anchor gains lovelace"
      Accept
      (build lastActive {continued = (nodeOut parentKey (parentNode Nothing)) {txOutValue = value 9_000_000 [(sqCs, blockName parentKey, 1)]}})
  , removal
      "the correction lock's datum is not read"
      Accept
      (build lastActive {locks = [TxInInfo lockRef ((lockIn.txInInfoResolved) {txOutDatum = inline (Constr 7 [])})]})
  , removal
      "an Ada-only input at the queue address after both elements"
      Accept
      (build lastActive {extraInputs = [TxInInfo grandRef (TxOut sqAddress (adaValue 2_000_000) NoOutputDatum Nothing)]})
  ]

purposes :: [Case]
purposes =
  let tx = build lastActive
      cert = TxCertRegStaking yieldCred Nothing
   in [ Case {name = "minting purpose", params = parameters, scriptContext = mintingContext tx sqCs, expect = Reject}
      , Case {name = "spending purpose", params = parameters, scriptContext = spendingContext tx parentRef, expect = Reject}
      , Case
          { name = "certifying purpose"
          , params = parameters
          , scriptContext = certifyingContext tx {certs = [cert], redeemers = (Certifying 0 cert, I 0) : tx.redeemers} 0
          , expect = Reject
          }
      ]

redeemerCases :: [Case]
redeemerCases =
  let tx = build lastActive
      unavailableArm = Constr 4 [I 0, bData faultyKey, bData challengeName, Constr 1 [toData parentRef, I 0]]
      -- A transaction that also mints under a lower policy, whose redeemer is
      -- a well-formed fraud removal; the queue's own is of another arm.
      lower =
        let t = build lastActive {burns = [(sqCs, blockName faultyKey, -1), (lowCs, TokenName "x", 1)], others = [rewardOut reward, walletWith lowCs (TokenName "x")]}
            valid = head [d | (p, d) <- t.redeemers, p == Minting sqCs]
         in withMint unavailableArm t {redeemers = (Minting lowCs, valid) : t.redeemers}
   in [ removal "no state-queue mint redeemer" Reject tx {redeemers = [(p, d) | (p, d) <- tx.redeemers, p /= Minting sqCs]}
      , removal "mint redeemer of the unavailable-removal arm" Reject (withMint unavailableArm tx)
      , removal "a fraud removal redeemer under another policy, the queue's of another arm" Reject lower
      , removal "removal approach of a third constructor" Reject (mintField 5 (Constr 2 [toData parentRef, I 0]) tx)
      , removal "slashing approach of a fifth constructor" Reject (mintField 3 (Constr 4 []) tx)
      ]
    <> mintShapeCases

-- | The queue's mint redeemer, exactly its type: every case breaks one part.
mintShapeCases :: [Case]
mintShapeCases =
  let tx = build lastActive
      retiredTx = build lastRootRetired
      already = build linkAlready
      ref = onMintField 5 . onFields . (\f fs -> onFields f (head fs) : drop 1 fs)
   in [ removal "mint redeemer with an extra field" Reject (onMint (onFields (<> [I 9])) tx)
      , removal "mint redeemer with a field too few" Reject (onMint (onFields (take 5)) tx)
      , removal "removal approach with an extra field" Reject (mintField 5 (Constr 0 [toData parentRef, I 0, I 0]) tx)
      , removal "removal approach with a field too few" Reject (mintField 5 (Constr 0 [toData parentRef]) tx)
      , removal "link approach with an extra field" Reject (onMintField 5 (onFields (<> [I 0])) already)
      , removal "removal approach output index of the wrong kind" Reject (onMintField 5 (onFields (\fs -> take 1 fs <> [B ""])) tx)
      , removal "anchor reference of constructor 1" Reject (onMintField 5 (onFields (\fs -> (case head fs of Constr _ rs -> Constr 1 rs; d -> d) : drop 1 fs)) tx)
      , removal "anchor reference with an extra field" Reject (ref (<> [I 0]) tx)
      , removal "anchor reference with a field too few" Reject (ref (take 1) tx)
      , removal "anchor reference id of the wrong kind" Reject (ref (\rs -> I 0 : drop 1 rs) tx)
      , removal "anchor reference index of the wrong kind" Reject (ref (\rs -> take 1 rs <> [B ""]) tx)
      , removal "active slash with an extra field" Reject (onMintField 3 (onFields (<> [I 0])) tx)
      , removal "active slash with no field" Reject (onMintField 3 (onFields (const [])) tx)
      , removal "active slash index of the wrong kind" Reject (onMintField 3 (onFields (fmap otherKind)) tx)
      , removal "retired slash with an extra field" Reject (onMintField 3 (onFields (<> [I 0])) retiredTx)
      , removal "retired slash index of the wrong kind" Reject (onMintField 3 (onFields (fmap otherKind)) retiredTx)
      , removal "already slashed with an extra field" Reject (onMintField 3 (onFields (<> [I 0])) already)
      , removal "already slashed with a field too few" Reject (onMintField 3 (onFields (take 1)) already)
      , removal "already slashed active index of the wrong kind" Reject (onMintField 3 (onFields (\fs -> otherKind (head fs) : drop 1 fs)) already)
      , removal "already slashed retired index of the wrong kind" Reject (onMintField 3 (onFields (\fs -> take 1 fs <> fmap otherKind (drop 1 fs))) already)
      , removal "descendant approach with a field" Reject (mintField 3 (Constr 3 [I 0]) (build linkDescendant))
      ]
        <> [ removal ("mint redeemer field " <> show i <> " of the wrong kind") Reject (onMintField i otherKind tx)
           | i <- [1 .. 5]
           ]

proofCases :: [Case]
proofCases =
  let tx = build lastActive
      out = proofOut badProof
   in [ removal "proof index past the end" Reject (mintField 4 (I 1) tx)
      , removal "proof index -1" Reject (mintField 4 (I (-1)) tx)
      , removal "proof token of another policy" Reject (replaceRef proofRef (withToken [(lowCs, TokenName badProof, 1)] out) tx)
      , removal "proof token held twice" Reject (replaceRef proofRef (withToken [(fraudCs, TokenName badProof, 2)] out) tx)
      , removal "proof beside another policy's token" Reject (replaceRef proofRef (withToken [(fraudCs, TokenName badProof, 1), (lowCs, TokenName "x", 1)] out) tx)
      , removal "proof beside a second name of its policy" Reject (replaceRef proofRef (withToken [(fraudCs, TokenName badProof, 1), (fraudCs, TokenName traceProof, 1)] out) tx)
      , removal "proof of another header" Reject (build lastActive {proof = proofIn (proofNameOf badState parentKey)})
      , removal
          "proof datum by hash"
          Reject
          ( (replaceRef proofRef out {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x0d))} tx)
              {datums = [(DatumHash (bytes 32 0x0d), Datum (dataToBuiltinData (Constr 0 [bData prover])))]}
          )
      , removal "proof without a datum" Reject (replaceRef proofRef out {txOutDatum = NoOutputDatum} tx)
      ]

admitCases :: [Case]
admitCases =
  [ removal
      "validation-trace successor pruned under an active slash"
      Reject
      (build linkAlready {slash = SlashActive, proof = proofIn traceProof, others = [rewardOut reward]})
  , removal
      "validation-trace successor pruned under a retired slash"
      Reject
      (build linkAlready {slash = SlashRetired, proof = proofIn traceProof, others = [rewardOut reward]})
  , removal
      "the exemption on the convicted block itself"
      Reject
      (build lastActive {slash = Descendant, proof = proofIn traceProof, others = []})
  , removal "the exemption under another category" Reject (build linkDescendant {proof = proofIn badProof})
  ]

lockCases :: [Case]
lockCases =
  let lockOut = lockIn.txInInfoResolved
      withLock o = build lastActive {locks = [TxInInfo lockRef o]}
   in [ removal "no correction lock" Reject (build lastActive {locks = []})
      , removal "two correction locks" Reject (build lastActive {locks = [lockIn, TxInInfo (refAt 0x41 0) lockOut]})
      , removal "correction lock at another script" Reject (withLock lockOut {txOutAddress = scriptAddress lowHash})
      , removal "correction lock with a stake credential" Reject (withLock lockOut {txOutAddress = staked lockAddress})
      , removal "correction lock holds another token" Reject (withLock (withToken [(hubCs, lockName, 1), (lowCs, TokenName "x", 1)] lockOut))
      , removal "correction lock with a reference script" Reject (withLock lockOut {txOutReferenceScript = Just (ScriptHash lowHash)})
      , removal "correction lock token held twice is no lock" Reject (withLock (withToken [(hubCs, lockName, 2)] lockOut))
      ]

slashCases :: [Case]
slashCases =
  let tx = build lastActive
      retiredTx = build lastRootRetired
      -- Both directories' slashes in one transaction.
      bothTx =
        build
          lastActive
            { burns = [(sqCs, blockName faultyKey, -1), (retiredCs, mret faultyOp, -1)]
            , extraRedeemers = [(Minting retiredCs, retiredSlash faultyOp)]
            }
   in [ removal "active slash index names the queue's redeemer" Reject (mintField 3 (Constr 0 [I (redeemerIx tx (Minting sqCs))]) tx)
      , removal "active slash index names the retired policy's slash" Reject (mintField 3 (Constr 0 [I (redeemerIx bothTx (Minting retiredCs))]) bothTx)
      , removal "active slash index -1" Reject (mintField 3 (Constr 0 [I (-1)]) tx)
      , removal "active slash index past the end" Reject (mintField 3 (Constr 0 [I 9]) tx)
      , removal "active slash of another operator" Reject (withDirectory activeCs (activeSlash stranger) tx)
      , removal "active slash for a lost defense" Reject (withDirectory activeCs (Constr 4 [slashingArgs faultyOp lostDefenseReason, Constr 0 [I 1]]) tx)
      , removal "active redeemer RetireOperator" Reject (withDirectory activeCs (Constr 3 [bData faultyOp, I 0, toData parentRef, I 0, I 0, Constr 0 [], Constr 0 [I 0]]) tx)
      , removal "retired slash index names the active policy's slash" Reject (mintField 3 (Constr 1 [I (redeemerIx tx (Minting activeCs))]) tx)
      , removal "retired slash index -1" Reject (mintField 3 (Constr 1 [I (-1)]) retiredTx)
      , removal "retired slash index past the end" Reject (mintField 3 (Constr 1 [I 9]) retiredTx)
      , removal "retired slash of another operator" Reject (withDirectory retiredCs (retiredSlash stranger) retiredTx)
      , removal "retired slash for a lost defense" Reject (withDirectory retiredCs (Constr 4 [slashingArgs faultyOp lostDefenseReason]) retiredTx)
      , removal "retired redeemer RecoverOperatorBond" Reject (withDirectory retiredCs (Constr 3 [bData faultyOp, toData parentRef, I 0]) retiredTx)
      ]

bountyCases :: [Case]
bountyCases =
  let with os = build lastActive {others = os}
      out = rewardOut reward
   in [ removal "no reward output" Reject (with [])
      , removal "reward one lovelace over" Reject (with [rewardOut (reward + 1)])
      , removal "reward one lovelace under" Reject (with [rewardOut (reward - 1)])
      , removal "reward carries a token" Reject (with [out {txOutValue = value reward [(lowCs, TokenName "x", 1)]}])
      , removal "reward with a datum" Reject (with [out {txOutDatum = inline (I 0)}])
      , removal "reward with a reference script" Reject (with [out {txOutReferenceScript = Just (ScriptHash lowHash)}])
      , removal "two reward outputs" Reject (with [out, out])
      , removal "reward to a staked prover address" Reject (with [out {txOutAddress = staked proverAddress}])
      , removal "reward to a script of the prover's hash" Reject (with [out {txOutAddress = scriptAddress prover}])
      , removal "reward on the retired arm missing" Reject (build lastRootRetired {others = []})
      ]

alreadySlashedCases :: [Case]
alreadySlashedCases =
  let withSlash a b = build linkAlready {slash = AlreadySlashed a b}
      retired = retiredNodeEl belowOp Nothing
      active = activeRootEl (Just aboveOp)
      tx = withSlash active retired
   in [ removal "already slashed with a reward output" Reject (build linkAlready {others = [rewardOut reward]})
      , removal "descendant exemption with a reward output" Reject (build linkDescendant {others = [rewardOut reward]})
      , removal "active root links to the operator" Reject (withSlash (activeRootEl (Just childOp)) retired)
      , removal "active root links below the operator" Reject (withSlash (activeRootEl (Just belowOp)) retired)
      , removal "retired node keyed by the operator" Reject (withSlash active (retiredNodeEl childOp Nothing))
      , removal "retired node keyed above the operator" Reject (withSlash active (retiredNodeEl aboveOp Nothing))
      , removal
          "active element under another policy"
          Reject
          (withSlash (directoryEl activeElRef activeHash lowCs activeRootName (element 0 (Constr 0 []) (Just aboveOp))) retired)
      , removal
          "active root under the retired root's name"
          Reject
          (withSlash (directoryEl activeElRef activeHash activeCs retiredRootName (element 0 (Constr 0 []) (Just aboveOp))) retired)
      , removal
          "retired node under the active prefix"
          Reject
          (withSlash active (directoryEl retiredElRef retiredHash retiredCs (mact belowOp) (element 1 (Constr 0 [I 0]) Nothing)))
      , removal "both indices name the retired node" Reject (mintField 3 (Constr 2 [I (refIx tx retiredElRef), I (refIx tx retiredElRef)]) tx)
      , removal "both indices name the active root" Reject (mintField 3 (Constr 2 [I (refIx tx activeElRef), I (refIx tx activeElRef)]) tx)
      , removal "active element index -1" Reject (mintField 3 (Constr 2 [I (-1), I (refIx tx retiredElRef)]) tx)
      , removal "retired element index -1" Reject (mintField 3 (Constr 2 [I (refIx tx activeElRef), I (-1)]) tx)
      , removal "retired element index past the end" Reject (mintField 3 (Constr 2 [I (refIx tx activeElRef), I 9]) tx)
      ]

removalCases :: [Case]
removalCases =
  let tx = build lastActive
      contOut = nodeOut parentKey (parentNode Nothing)
      withCont o = build lastActive {continued = o}
      faultyOut = nodeOut faultyKey (faultyNode Nothing)
      parentOut = nodeOut parentKey (parentNode (Just faultyKey))
   in [ removal "anchor reference names neither queue input" Reject (mintField 5 (Constr 0 [toData walletRef, I 0]) (build lastActive {extraInputs = [walletIn walletRef]}))
      , removal "continued output index -1" Reject (mintField 5 (Constr 0 [toData parentRef, I (-1)]) tx)
      , removal "continued output index past the end" Reject (mintField 5 (Constr 0 [toData parentRef, I 2]) tx)
      , removal "continued anchor with a reference script" Reject (withCont contOut {txOutReferenceScript = Just (ScriptHash lowHash)})
      , removal "continued anchor with a stake credential" Reject (withCont contOut {txOutAddress = staked sqAddress})
      , removal "continued anchor under another name" Reject (withCont (withToken [(sqCs, blockName grandKey, 1)] contOut))
      , removal "continued anchor without a datum" Reject (withCont contOut {txOutDatum = NoOutputDatum})
      , removal "continued anchor data changed" Reject (withCont (nodeOut parentKey (element 1 (nodeData stranger none none) Nothing)))
      , removal "continued anchor element of constructor 1" Reject (withCont (nodeOut parentKey (Constr 1 [Constr 1 [nodeData anchorOp none none], none])))
      , removal "continued anchor element with an extra field" Reject (withCont (nodeOut parentKey (Constr 0 [Constr 1 [nodeData anchorOp none none], none, I 0])))
      , removal "continued anchor data with an extra field" Reject (withCont (nodeOut parentKey (Constr 0 [Constr 1 [nodeData anchorOp none none, I 0], none])))
      , removal "continued anchor still links to the removed node" Reject (withCont (nodeOut parentKey (parentNode (Just faultyKey))))
      , removal "continued link None with a field" Reject (withCont (nodeOut parentKey (Constr 0 [Constr 1 [nodeData anchorOp none none], Constr 1 [I 0]])))
      , removal "continued link names a key other than the removed node's link" Reject (build linkAlready {continued = nodeOut faultyKey (faultyNode (Just parentKey))})
      , removal
          "continued Some link with an extra field"
          Reject
          (build linkAlready {continued = nodeOut faultyKey (Constr 0 [Constr 1 [nodeData faultyOp none (some (bData badProof))], Constr 0 [bData grandKey, I 0]])})
      , removal "a third queue input" Reject (build lastActive {extraInputs = [TxInInfo grandRef (nodeOut grandKey (childNode Nothing))]})
      , removal "an Ada-only input at the queue address before both elements" Reject (build lastActive {extraInputs = [TxInInfo (refAt 0x10 0) (TxOut sqAddress (adaValue 2_000_000) NoOutputDatum Nothing)]})
      , removal "an Ada-only input at the queue address between the elements" Reject (build lastActive {extraInputs = [TxInInfo (refAt 0x20 1) (TxOut sqAddress (adaValue 2_000_000) NoOutputDatum Nothing)]})
      , removal "the second list input holds a second policy" Reject (build lastActive {anchor = TxInInfo parentRef (withToken [(sqCs, blockName parentKey, 1), (lowCs, TokenName "x", 1)] parentOut)})
      , removal "removed node at another script" Reject (build lastActive {removed = TxInInfo faultyRef faultyOut {txOutAddress = scriptAddress lowHash}})
      , removal "removed node token held twice" Reject (build lastActive {removed = TxInInfo faultyRef (withToken [(sqCs, blockName faultyKey, 2)] faultyOut)})
      , removal "anchor token held twice" Reject (build lastActive {anchor = TxInInfo parentRef (withToken [(sqCs, blockName parentKey, 2)] parentOut)})
      , removal "anchor without an inline datum" Reject (build lastActive {anchor = TxInInfo parentRef parentOut {txOutDatum = NoOutputDatum}})
      , removal
          "removed node token outside the block namespace"
          Reject
          ( let xblc = TokenName (Builtins.appendByteString (ascii "XBLC") faultyKey)
             in build lastActive {removed = TxInInfo faultyRef (withToken [(sqCs, xblc, 1)] faultyOut), burns = [(sqCs, xblc, -1)]}
          )
      , removal
          "anchor node token outside the block namespace"
          Reject
          ( let xblc = TokenName (Builtins.appendByteString (ascii "XBLC") parentKey)
             in build lastActive {anchor = TxInInfo parentRef (withToken [(sqCs, xblc, 1)] parentOut), continued = withToken [(sqCs, xblc, 1)] contOut}
          )
      , removal
          "root anchor under another name"
          Reject
          ( let statf = TokenName (ascii "MIDGARD_CONFIRMED_STATF")
             in build
                  lastRootRetired
                    { anchor = TxInInfo rootRef (withToken [(sqCs, statf, 1)] (rootOut (element 0 csData (Just faultyKey))))
                    , continued = withToken [(sqCs, statf, 1)] (rootOut (element 0 csData Nothing))
                    }
          )
      , removal "removed element is a root" Reject (build lastActive {removed = TxInInfo faultyRef (nodeOut faultyKey (element 0 (nodeData faultyOp none none) Nothing))})
      , removal "anchor links past the removed node" Reject (build lastActive {anchor = TxInInfo parentRef (nodeOut parentKey (parentNode (Just grandKey)))})
      , removal
          "removed node datum by hash"
          Reject
          ( (build lastActive {removed = TxInInfo faultyRef faultyOut {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x0e))}})
              {datums = [(DatumHash (bytes 32 0x0e), Datum (dataToBuiltinData (faultyNode Nothing)))]}
          )
      ]

-- | The removed node's NFT is the only change under the queue policy, at -1.
-- The policy is always in the mint field: its redeemer exists (L10), so a
-- removal that changes nothing under it cannot be built.
burnCases :: [Case]
burnCases =
  let early = refAt 0x01 0
   in [ removal
          "removed node not burned, another queue token minted"
          Reject
          ( build
              lastActive
                { burns = [(sqCs, TokenName "extra", 1)]
                , others = [rewardOut reward, walletWith sqCs (TokenName "extra"), walletWith sqCs (blockName faultyKey)]
                }
          )
      , removal
          "removed node burned twice"
          Reject
          ( build
              lastActive
                { burns = [(sqCs, blockName faultyKey, -2)]
                , extraInputs = [TxInInfo early (walletWith sqCs (blockName faultyKey))]
                }
          )
      , removal
          "another name burned under the queue policy"
          Reject
          ( build
              lastActive
                { burns = [(sqCs, blockName grandKey, -1)]
                , extraInputs = [TxInInfo early (walletWith sqCs (blockName grandKey))]
                , others = [rewardOut reward, walletWith sqCs (blockName faultyKey)]
                }
          )
      , removal
          "an extra mint under the queue policy"
          Reject
          (build lastActive {burns = [(sqCs, blockName faultyKey, -1), (sqCs, TokenName "extra", 1)], others = [rewardOut reward, walletWith sqCs (TokenName "extra")]})
      ]

armCases :: [Case]
armCases =
  [ removal
      "terminal removal of a node that links on"
      Reject
      ( build
          lastActive
            { removed = TxInInfo faultyRef (nodeOut faultyKey (faultyNode (Just grandKey)))
            , continued = nodeOut parentKey (parentNode (Just grandKey))
            }
      )
  , removal
      "terminal removal names the anchor's header"
      Reject
      (build lastActive {target = parentKey, proof = proofIn (proofNameOf badState parentKey)})
  , removal "terminal removal names another operator" Reject (build lastActive {operator = anchorOp})
  , removal "successor pruned from the root" Reject (build lastRootRetired {approach = 1})
  , removal "successor pruned from another node" Reject (build lastActive {approach = 1})
  , removal
      "successor pruned under another operator"
      Reject
      (build linkAlready {operator = faultyOp, slash = AlreadySlashed (activeRootEl (Just aboveOp)) (retiredNodeEl belowOp Nothing)})
  ]

challengeCases :: [Case]
challengeCases =
  [ removal "challenged successor without its terminal" Reject (build challengedChild {others = []})
  , removal "terminal not detached" Reject (build challengedChild {others = [terminalOut challengeName (terminalDatum challengeName False)]})
  , removal
      "a terminal not detached before a detached one"
      Accept
      ( build
          challengedChild
            { others = [terminalOut challengeName (terminalDatum challengeName False), terminalOut challengeName (terminalDatum challengeName True)]
            , extraInputs = [terminalIn, TxInInfo (refAt 0x81 0) (terminalOut challengeName (terminalDatum challengeName False))]
            , extraRedeemers = [(Spending terminalRef, Constr 3 [I 0, I 0]), (Spending (refAt 0x81 0), Constr 3 [I 0, I 1])]
            }
      )
  , removalWith "challenged successor with no availability policy" Reject (paramsWith none) (build challengedChild)
  , removal
      "terminal of another challenge"
      Reject
      (build challengedChild {removed = TxInInfo childRef (nodeOut childKey (element 1 (nodeData childOp (challenged otherChallenge) none) Nothing))})
  , removal
      "challenge name of 31 bytes"
      Reject
      ( build
          challengedChild
            { removed = TxInInfo childRef (nodeOut childKey (element 1 (nodeData childOp (challenged (Builtins.appendByteString (ascii "DAC") (h28 0xe5))) none) Nothing))
            }
      )
  , removal
      "terminal datum of another shape"
      (ProvenRedundant "every DACT terminal accumulator output is written only by availability_challenge_yields.{open,settle} or availability_challenge.spend (DetachTerminal), each enforcing the exact 10-field TerminalAccumulatorDatumV1 shape")
      (build challengedChild {others = [terminalOut challengeName (Constr 0 [bData (h28 0x01), bData childKey, bData challengeName, I 0, bData (bytes 32 0), Constr 0 [], I 0, I 0, I 0, Constr 1 []])]})
  , removal
      "terminal datum by hash"
      Reject
      ( (build challengedChild {others = [(terminalOut challengeName (terminalDatum challengeName True)) {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x0f))}]})
          {datums = [(DatumHash (bytes 32 0x0f), Datum (dataToBuiltinData (terminalDatum challengeName True)))]}
      )
  , removalWith "unchallenged successor with no availability policy" Accept (paramsWith none) (build linkAlready)
  ]

shapeCases :: [Case]
shapeCases =
  let tx = build lastActive
      ownRedeemer = "the yield's own redeemer carries nothing and no script reads it"
      removedNode = "the removed node is burned and nothing is written from it; of it only the header's operator and the challenge are read, each as its kind"
   in [ removal "own redeemer with a field" (ShapeOnly ownRedeemer) (withRedeemer (Rewarding yieldCred) (Constr 0 [I 0]) tx)
      , removal "own redeemer an integer" (ShapeOnly ownRedeemer) (withRedeemer (Rewarding yieldCred) (I 0) tx)
      , removal
          "mint redeemer yield index of the wrong kind"
          (ProvenRedundant "C3: the state-queue mint policy runs beside this yield and reads field 0 as an integer")
          (mintField 0 (B "") tx)
      , removal
          "active redeemer with an extra field"
          (ShapeOnly "the directory redeemer's constructor, slashed operator and reason constructor are read; a field after the two SlashOperator has is not read here and changes no decision here")
          (withDirectory activeCs (Constr 4 [slashingArgs faultyOp badStateReason, Constr 0 [I 1], I 0]) tx)
      , removal
          "slashing arguments hub index of the wrong kind"
          (ShapeOnly "the hub index is not read here; the active-operators policy reads it to find the hub oracle, and that read refuses the transaction")
          (withDirectory activeCs (Constr 4 [Constr 0 [bData faultyOp, B "", toData (refAt 0x70 0), I 1, badStateReason], Constr 0 [I 1]]) tx)
      , removal
          "proof datum with an extra field"
          (ShapeOnly "the fraud-proof UTxO is referenced, not spent, and only its datum's field 0 is read, as bytes; nothing is written from it")
          (replaceRef proofRef (proofOut badProof) {txOutDatum = inline (Constr 0 [bData prover, I 0])} tx)
      , removal
          "removed node with an extra field"
          (ShapeOnly removedNode)
          (build lastActive {removed = TxInInfo faultyRef (nodeOut faultyKey (Constr 0 [Constr 1 [Constr 0 [headerData faultyOp, I 5_000, bData (bytes 32 0xc0), none, none, I 0]], none]))})
      , removal
          "removed node block time of the wrong kind"
          (ShapeOnly removedNode)
          (build lastActive {removed = TxInInfo faultyRef (nodeOut faultyKey (Constr 0 [Constr 1 [Constr 0 [headerData faultyOp, B "", bData (bytes 32 0xc0), none, none]], none]))})
      , removal
          "anchor element with an extra field"
          (ShapeOnly "of the spent anchor's element only its data and link are read; the continued anchor must have exactly two fields, so the extra one is not carried over")
          (build lastActive {anchor = TxInInfo parentRef (nodeOut parentKey (Constr 0 [Constr 1 [nodeData anchorOp none none], linkData (Just faultyKey), I 0]))})
      , removal
          "directory element with an extra field"
          (ShapeOnly "the directory element is referenced, not spent; only its NFT, data constructor and link are read, and nothing is written from it")
          (build linkAlready {slash = AlreadySlashed (directoryEl activeElRef activeHash activeCs activeRootName (Constr 0 [Constr 0 [Constr 0 []], linkData (Just aboveOp), I 0])) (retiredNodeEl belowOp Nothing)})
      ]
