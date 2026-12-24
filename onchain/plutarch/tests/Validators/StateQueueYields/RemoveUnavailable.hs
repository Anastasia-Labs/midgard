module Validators.StateQueueYields.RemoveUnavailable (tests) where

import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.StateQueueYields.RemoveFixtures

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "state_queue_yields.remove_unavailable"
    [ differentialPort ledger "state_queue_yields.remove_unavailable.withdraw" cases
    , differentialPort ledger "state_queue_yields.remove_unavailable.else" purposes
    ]

-- Identities -------------------------------------------------------------------

yieldHash :: BuiltinByteString
yieldHash = h28 0x89

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash yieldHash)

paramsWith :: Data -> [Data]
paramsWith mAvail = [bData sqHash, bData hubHash, bData lockHash, mAvail]

parameters :: [Data]
parameters = paramsWith (Constr 0 [bData availHash])

operatorKey :: BuiltinByteString
operatorKey = h28 0xbb

challengeName, childChallenge :: BuiltinByteString
challengeName = dachName 0xe5
childChallenge = dachName 0xe6

recordRef :: TxOutRef
recordRef = refAt 0x78 0

node :: Data -> Data
node challenge = nodeData operatorKey challenge none

published :: Data
published = some (Constr 1 [bData (bytes 32 0xd0)])

idle, lockedOnTarget :: Data
idle = Constr 0 []
lockedOnTarget = Constr 1 [bData targetKey, Constr 1 [bData challengeName]]

lockOut :: Data -> TxOut
lockOut d = TxOut lockAddress (value 2_000_000 [(hubCs, lockName, 1)]) (inline d) Nothing

-- | The challenge record the open left, holding the challenge token.
recordWith :: BuiltinByteString -> TxInInfo
recordWith n = TxInInfo recordRef (TxOut availAddress (value 5_000_000 [(availCs, TokenName n, 1)]) (inline (Constr 0 [])) Nothing)

-- A removal transaction --------------------------------------------------------------

data U = U
  { anchor :: TxInInfo
  , removed :: TxInInfo
  , continued :: TxOut
  , approach :: Integer
  -- ^ 0 `PruneUnavailableBlockDescendant`, 1 `RemoveLastUnavailableBlock`
  , target :: BuiltinByteString
  , challenge :: BuiltinByteString
  , lockDatum :: Data
  , burnsChallenge :: Bool
  , burns :: [(CurrencySymbol, TokenName, Integer)]
  , others :: [TxOut]
  , locks :: Maybe [TxInInfo]
  -- ^ the lock inputs, when not the one lock holding 'lockDatum'
  , extraInputs :: [TxInInfo]
  , extraRedeemers :: [(ScriptPurpose, Data)]
  }

targetNode :: Maybe BuiltinByteString -> Data
targetNode = element 1 (node (challenged challengeName))

-- | The challenged block is the last of the queue, after the root; the lock
-- is Idle and the challenge is burned here.
lastAfterRoot :: U
lastAfterRoot =
  U
    { anchor = TxInInfo rootRef (rootOut (element 0 csData (Just targetKey)))
    , removed = TxInInfo targetRef (nodeOut targetKey (targetNode Nothing))
    , continued = rootOut (element 0 csData Nothing)
    , approach = 1
    , target = targetKey
    , challenge = challengeName
    , lockDatum = idle
    , burnsChallenge = True
    , burns = [(sqCs, blockName targetKey, -1)]
    , others = []
    , locks = Nothing
    , extraInputs = []
    , extraRedeemers = []
    }

-- | The challenged block is the last of the queue, after a node; the lock
-- already holds this challenge.
lastAfterNode :: U
lastAfterNode =
  lastAfterRoot
    { anchor = TxInInfo parentRef (nodeOut parentKey (element 1 (node none) (Just targetKey)))
    , continued = nodeOut parentKey (element 1 (node none) Nothing)
    , lockDatum = lockedOnTarget
    , burnsChallenge = False
    }

-- | The challenged block's successor is pruned.
prune :: U
prune =
  lastAfterNode
    { anchor = TxInInfo targetRef (nodeOut targetKey (targetNode (Just childKey)))
    , removed = TxInInfo childRef (nodeOut childKey (element 1 (node none) (Just grandKey)))
    , continued = nodeOut targetKey (targetNode (Just grandKey))
    , approach = 0
    , burns = [(sqCs, blockName childKey, -1)]
    }

-- | A successor under its own challenge is pruned beside its detached terminal.
pruneChallenged :: U
pruneChallenged =
  prune
    { removed = TxInInfo childRef (nodeOut childKey (element 1 (node (challenged childChallenge)) Nothing))
    , continued = nodeOut targetKey (targetNode Nothing)
    , others = [terminalOut childChallenge (terminalDatum childChallenge True)]
    , extraInputs = [TxInInfo terminalRef (terminalOut childChallenge (terminalDatum childChallenge False))]
    , extraRedeemers = [(Spending terminalRef, Constr 3 [I 0, I 0])]
    }

build :: U -> Tx
build u =
  let lockInputs = maybe [TxInInfo lockRef (lockOut u.lockDatum)] id u.locks
      (challengeMint, challengeInputs, challengeRedeemers) =
        if u.burnsChallenge
          then
            ( [(availCs, TokenName u.challenge, -1)]
            , [recordWith u.challenge]
            , [(Minting availCs, Constr 3 [I 0, I 0, I 0, I 0, I 0, I 0, I 0, I 0]), (Spending recordRef, Constr 3 [I 0])]
            )
          else ([], [], [])
      spends =
        [(Spending i.txInInfoOutRef, Constr 0 []) | i <- [u.anchor, u.removed]]
          <> [(Spending l.txInInfoOutRef, Constr 0 [I 0]) | l <- lockInputs]
   in emptyTx
        { inputs = [u.anchor, u.removed] <> lockInputs <> challengeInputs <> u.extraInputs
        , outputs = u.continued : lockOut lockedOnTarget : u.others
        , mint = u.burns <> challengeMint
        , withdrawals = [(yieldCred, 0)]
        , redeemers =
            (Rewarding yieldCred, Constr 0 [])
              : (Minting sqCs, removalRedeemer u)
              : spends
              <> challengeRedeemers
              <> u.extraRedeemers
        }

removalRedeemer :: U -> Data
removalRedeemer u =
  Constr 4 [I 0, bData u.target, bData u.challenge, Constr u.approach [toData u.anchor.txInInfoOutRef, I 0]]

removal :: String -> Expect -> Tx -> Case
removal = rewardingCase yieldCred parameters

removalWith :: String -> Expect -> [Data] -> Tx -> Case
removalWith label verdict ps = rewardingCase yieldCred ps label verdict

-- Cases ------------------------------------------------------------------------------

cases :: [Case]
cases =
  accepting
    <> redeemerCases
    <> lockCases
    <> lastCases
    <> pruneCases
    <> removalCases
    <> shapeCases

accepting :: [Case]
accepting =
  [ removal "last block after the root, lock Idle, challenge burned" Accept (build lastAfterRoot)
  , removal "last block after a node, lock held for this challenge" Accept (build lastAfterNode)
  , removal "successor of the challenged block pruned, its link kept" Accept (build prune)
  , removal "successor pruned while the lock is Idle, challenge burned" Accept (build prune {lockDatum = idle, burnsChallenge = True})
  , removal "challenged successor pruned beside its detached terminal" Accept (build pruneChallenged)
  , removal
      "successor with a published challenge needs no terminal"
      Accept
      (build prune {removed = TxInInfo childRef (nodeOut childKey (element 1 (node published) (Just grandKey)))})
  , removal
      "anchor after the removed node among the inputs, wallets first and last"
      Accept
      ( build
          lastAfterNode
            { anchor = TxInInfo (refAt 0x30 0) (nodeOut parentKey (element 1 (node none) (Just targetKey)))
            , extraInputs = [walletIn walletRef, walletIn lateWalletRef]
            }
      )
  , removal
      "continued anchor last among the outputs"
      Accept
      (let tx = build lastAfterNode in mintField 3 (Constr 1 [toData parentRef, I 1]) tx {outputs = reverse tx.outputs})
  ]

purposes :: [Case]
purposes =
  let tx = build lastAfterNode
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
  let tx = build lastAfterNode
      fraudArm = Constr 3 [I 0, bData operatorKey, bData targetKey, Constr 3 [], I 0, Constr 0 [toData parentRef, I 0]]
      -- A transaction that also mints under a lower policy, whose redeemer is
      -- a well-formed unavailable removal; the queue's own is of another arm.
      lower =
        let t = build lastAfterNode {burns = [(sqCs, blockName targetKey, -1), (lowCs, TokenName "x", 1)], others = [TxOut wallet (value 2_000_000 [(lowCs, TokenName "x", 1)]) NoOutputDatum Nothing]}
         in withMint fraudArm t {redeemers = (Minting lowCs, removalRedeemer lastAfterNode) : t.redeemers}
   in [ removalWith "no availability policy" Reject (paramsWith none) tx
      , removal "no state-queue mint redeemer" Reject tx {redeemers = [(p, d) | (p, d) <- tx.redeemers, p /= Minting sqCs]}
      , removal "mint redeemer of the fraud-removal arm" Reject (withMint fraudArm tx)
      , removal "an unavailable removal redeemer under another policy, the queue's of another arm" Reject lower
      , removal "removal approach of a third constructor" Reject (mintField 3 (Constr 2 [toData parentRef, I 0]) tx)
      ]
    <> mintShapeCases

-- | The queue's mint redeemer, exactly its type: every case breaks one part.
mintShapeCases :: [Case]
mintShapeCases =
  let tx = build lastAfterNode
      ref = onMintField 3 . onFields . (\f fs -> onFields f (head fs) : drop 1 fs)
   in [ removal "mint redeemer with an extra field" Reject (onMint (onFields (<> [I 9])) tx)
      , removal "mint redeemer with a field too few" Reject (onMint (onFields (take 3)) tx)
      , removal "removal approach with an extra field" Reject (mintField 3 (Constr 1 [toData parentRef, I 0, I 0]) tx)
      , removal "removal approach with a field too few" Reject (mintField 3 (Constr 1 [toData parentRef]) tx)
      , removal "prune approach with an extra field" Reject (onMintField 3 (onFields (<> [I 0])) (build prune))
      , removal "removal approach output index of the wrong kind" Reject (onMintField 3 (onFields (\fs -> take 1 fs <> [B ""])) tx)
      , removal "anchor reference of constructor 1" Reject (onMintField 3 (onFields (\fs -> (case head fs of Constr _ rs -> Constr 1 rs; d -> d) : drop 1 fs)) tx)
      , removal "anchor reference with an extra field" Reject (ref (<> [I 0]) tx)
      , removal "anchor reference with a field too few" Reject (ref (take 1) tx)
      , removal "anchor reference id of the wrong kind" Reject (ref (\rs -> I 0 : drop 1 rs) tx)
      , removal "anchor reference index of the wrong kind" Reject (ref (\rs -> take 1 rs <> [B ""]) tx)
      ]
        <> [ removal ("mint redeemer field " <> show i <> " of the wrong kind") Reject (onMintField i otherKind tx)
           | i <- [1 .. 3]
           ]

lockCases :: [Case]
lockCases =
  let withLock o = build lastAfterNode {locks = Just [TxInInfo lockRef o]}
      plain = lockOut lockedOnTarget
      otherBurn =
        let t = build lastAfterRoot
         in t
              { mint = [if cs == availCs then (cs, TokenName childChallenge, q) else (cs, tn, q) | (cs, tn, q) <- t.mint]
              , inputs = [if i.txInInfoOutRef == recordRef then recordWith childChallenge else i | i <- t.inputs]
              }
   in [ removal "lock Idle and the challenge not burned" Reject (build lastAfterRoot {burnsChallenge = False})
      , removal "lock held and the challenge burned" Reject (build lastAfterNode {burnsChallenge = True})
      , removal "lock Idle and another challenge burned" Reject otherBurn
      , removal "lock held for another header" Reject (build lastAfterNode {lockDatum = Constr 1 [bData parentKey, Constr 1 [bData challengeName]]})
      , removal "lock held for another challenge" Reject (build lastAfterNode {lockDatum = Constr 1 [bData targetKey, Constr 1 [bData childChallenge]]})
      , removal "lock held under a fraud proof" Reject (build lastAfterNode {lockDatum = Constr 1 [bData targetKey, Constr 0 [bData challengeName]]})
      , removal "lock held with an extra field" Reject (build lastAfterNode {lockDatum = Constr 1 [bData targetKey, Constr 1 [bData challengeName], I 0]})
      , removal "lock identity with an extra field" Reject (build lastAfterNode {lockDatum = Constr 1 [bData targetKey, Constr 1 [bData challengeName, I 0]]})
      , removal "lock datum of a third constructor" Reject (build lastAfterNode {lockDatum = Constr 2 []})
      , removal "no correction lock" Reject (build lastAfterNode {locks = Just []})
      , removal "two correction locks" Reject (build lastAfterNode {locks = Just [TxInInfo lockRef plain, TxInInfo (refAt 0x41 0) plain]})
      , removal "correction lock at another script" Reject (withLock plain {txOutAddress = scriptAddress lowHash})
      , removal "correction lock with a stake credential" Reject (withLock plain {txOutAddress = staked lockAddress})
      , removal "correction lock holds another token" Reject (withLock (withToken [(hubCs, lockName, 1), (lowCs, TokenName "x", 1)] plain))
      , removal "correction lock with a reference script" Reject (withLock plain {txOutReferenceScript = Just (ScriptHash lowHash)})
      , removal
          "correction lock datum by hash"
          Reject
          ((withLock plain {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x0d))}) {datums = [(DatumHash (bytes 32 0x0d), Datum (dataToBuiltinData lockedOnTarget))]})
      ]

lastCases :: [Case]
lastCases =
  let withRemoved d = build lastAfterRoot {removed = TxInInfo targetRef (nodeOut targetKey d)}
   in [ removal "last block not challenged" Reject (withRemoved (element 1 (node none) Nothing))
      , removal "last block challenged under another name" Reject (withRemoved (element 1 (node (challenged childChallenge)) Nothing))
      , removal "last block's challenge published" Reject (withRemoved (element 1 (node published) Nothing))
      , removal "last block's challenge with an extra field" Reject (withRemoved (element 1 (node (some (Constr 0 [bData challengeName, I 0]))) Nothing))
      , removal "last block's challenge Some with an extra field" Reject (withRemoved (element 1 (node (Constr 0 [Constr 0 [bData challengeName], I 0])) Nothing))
      , removal
          "last block links on"
          Reject
          (build lastAfterRoot {removed = TxInInfo targetRef (nodeOut targetKey (targetNode (Just grandKey))), continued = rootOut (element 0 csData (Just grandKey))})
      , removal "redeemer names another header" Reject (build lastAfterRoot {target = parentKey})
      ]

pruneCases :: [Case]
pruneCases =
  [ removal
      "successor pruned from the root"
      Reject
      ( build
          prune
            { anchor = TxInInfo rootRef (rootOut (element 0 csData (Just childKey)))
            , continued = rootOut (element 0 csData (Just grandKey))
            }
      )
  , removal "successor pruned from another node" Reject (build prune {target = childKey, lockDatum = Constr 1 [bData childKey, Constr 1 [bData challengeName]]})
  , removal
      "successor pruned from an unchallenged node"
      Reject
      ( build
          prune
            { anchor = TxInInfo targetRef (nodeOut targetKey (element 1 (node none) (Just childKey)))
            , continued = nodeOut targetKey (element 1 (node none) (Just grandKey))
            }
      )
  , removal "challenged successor without its terminal" Reject (build pruneChallenged {others = []})
  , removal "terminal not detached" Reject (build pruneChallenged {others = [terminalOut childChallenge (terminalDatum childChallenge False)]})
  , removalWith "challenged successor with no availability policy" Reject (paramsWith none) (build pruneChallenged)
  ]

removalCases :: [Case]
removalCases =
  let tx = build lastAfterNode
      contOut = nodeOut parentKey (element 1 (node none) Nothing)
      withCont o = build lastAfterNode {continued = o}
   in [ removal "anchor reference names neither queue input" Reject (mintField 3 (Constr 1 [toData walletRef, I 0]) (build lastAfterNode {extraInputs = [walletIn walletRef]}))
      , removal "continued output index -1" Reject (mintField 3 (Constr 1 [toData parentRef, I (-1)]) tx)
      , removal "continued output index at the lock" Reject (mintField 3 (Constr 1 [toData parentRef, I 1]) tx)
      , removal "continued anchor with a reference script" Reject (withCont contOut {txOutReferenceScript = Just (ScriptHash lowHash)})
      , removal "continued anchor with a stake credential" Reject (withCont contOut {txOutAddress = staked sqAddress})
      , removal "continued anchor data changed" Reject (withCont (nodeOut parentKey (element 1 (node published) Nothing)))
      , removal "continued anchor still links to the removed node" Reject (withCont (nodeOut parentKey (element 1 (node none) (Just targetKey))))
      , removal "continued anchor element of constructor 1" Reject (withCont (nodeOut parentKey (Constr 1 [Constr 1 [node none], none])))
      , removal "continued anchor element with an extra field" Reject (withCont (nodeOut parentKey (Constr 0 [Constr 1 [node none], none, I 0])))
      , removal "continued link names a key other than the removed node's link" Reject (build prune {continued = nodeOut targetKey (targetNode (Just parentKey))})
      , removal "an extra mint under the queue policy" Reject (build lastAfterNode {burns = [(sqCs, blockName targetKey, -1), (sqCs, TokenName "extra", 1)], others = [TxOut wallet (value 2_000_000 [(sqCs, TokenName "extra", 1)]) NoOutputDatum Nothing]})
      , removal "a third queue input" Reject (build lastAfterNode {extraInputs = [TxInInfo grandRef (nodeOut grandKey (element 1 (node none) Nothing))]})
      , removal "removed element is a root" Reject (build lastAfterNode {removed = TxInInfo targetRef (nodeOut targetKey (element 0 (node (challenged challengeName)) Nothing))})
      ]

shapeCases :: [Case]
shapeCases =
  let tx = build lastAfterNode
      ownRedeemer = "the yield's own redeemer carries nothing and no script reads it"
   in [ removal "own redeemer with a field" (ShapeOnly ownRedeemer) (withRedeemer (Rewarding yieldCred) (Constr 0 [I 0]) tx)
      , removal "own redeemer an integer" (ShapeOnly ownRedeemer) (withRedeemer (Rewarding yieldCred) (I 0) tx)
      , removal
          "mint redeemer yield index of the wrong kind"
          (ProvenRedundant "C3: the state-queue mint policy runs beside this yield and reads field 0 as an integer")
          (mintField 0 (B "") tx)
      , removal
          "lock Idle with a field"
          (ShapeOnly "of the lock's datum only the constructor is read, so this takes the Idle path in full: the challenge must be burned here, which only its timeout allows")
          (build lastAfterRoot {lockDatum = Constr 0 [I 0]})
      , removal
          "removed node with an extra field"
          (ShapeOnly "the removed node is burned and nothing is written from it; of it only the challenge is read, compared exactly")
          (build lastAfterRoot {removed = TxInInfo targetRef (nodeOut targetKey (Constr 0 [Constr 1 [Constr 0 [headerData operatorKey, I 5_000, bData (bytes 32 0xc0), challenged challengeName, none, I 0]], none]))})
      , removal
          "anchor element with an extra field"
          (ShapeOnly "of the spent anchor's element only its data and link are read; the continued anchor must have exactly two fields, so the extra one is not carried over")
          (build lastAfterNode {anchor = TxInInfo parentRef (nodeOut parentKey (Constr 0 [Constr 1 [node none], linkData (Just targetKey), I 0]))})
      ]
