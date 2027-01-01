module Validators.FaultProofs.CanonicalDecodability (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Kernels.NativeTxSupport (Source (..), arrayHeader, blake, certDatum, certIn, encItem, fieldOf, fpH, split)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.Scripts (compiled)
import Midgard.Validators.FaultProofs.CanonicalDecodability (canonicalDecodabilityStep01)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), differentialPort, evaluated, units)
import Testing.Tx
import Validators.FaultProofs.FieldWalkFixture (Leaf (..), Walk (..), blockInOf, blockRef, certRef, firstBatch, headerHash, hubHash, hubIn, hubRef, itemsBatch, leafOf, ownScript, phasRoot, rawIn, rawRef, sourceOf, step02Hash, stoppedBase, successorNamed, t0, threadAtNamed, verdictState, walkState)
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum, wallet)
import Validators.FaultProofs.SubjectFixture (hash28, scriptAddress, serialise)

-- Parameters and scripts ------------------------------------------------------

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

-- | Blueprint order: step 2's script hash, the thread policy, the hub oracle, the field-preimage certificate policy.
stepParams :: CurrencySymbol -> [Data]
stepParams (CurrencySymbol thread) = [B step02Hash, B (fromBuiltin thread), B hubHash, B fpH]

scriptCredential :: BS.ByteString -> Credential
scriptCredential = ScriptCredential . ScriptHash . toBuiltin

phasCredential :: Credential
phasCredential = scriptCredential preprodTesting.phasValidatorHash

-- The block ---------------------------------------------------------------------

-- | A HeaderV1 committing three transactions under the raw root.
header :: [Data]
header =
  replicate 4 r31
    <> [B (blake ("MidgardRootCountV1" <> serialise (Constr 2 []) <> phasRoot <> serialise (I 3)))]
    <> replicate 3 r31
    <> fmap I [1, 0, 3, 0, t0 - 1000, t0, 0]
    <> [B (hash28 0x0a), B (hash28 0x0c)]
  where
    r31 = B (bytes 32 0x31)

-- The thread --------------------------------------------------------------------

-- | This family's category id, then the disputed header's hash.
threadName :: BS.ByteString
threadName = BS.pack [0, 0, 0, 0x11] <> headerHash

threadAt :: BS.ByteString -> Data -> TxOut
threadAt = threadAtNamed threadName

successor :: BS.ByteString -> Integer -> Walk -> TxOut
successor = successorNamed threadName

-- Scenarios -------------------------------------------------------------------

proof :: Data
proof = List [Constr 0 [I 0, B (bytes 128 0x0b)]]

-- | What a Continue transaction is built from.
data Setup = Setup
  { leaf :: Leaf
  , claim :: Tx -> Data
  -- ^ the claim, for a transaction whose reference inputs it may name
  , carriageRefs :: [TxInInfo]
  , spent :: Data
  -- ^ the spent thread's state option
  , next :: TxOut
  }

-- | The carriage tiers, by reference: inline bytes, a raw UTxO, a certificate and its chunks.
inlineC :: BS.ByteString -> Tx -> Data
inlineC b _ = Constr 0 [B b]

refPosition :: Tx -> TxOutRef -> Integer
refPosition tx ref = position ref (txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx))

rawC :: Tx -> Data
rawC tx = Constr 1 [I (refPosition tx rawRef)]

chunkRefs :: BS.ByteString -> [TxOutRef]
chunkRefs p = [refAt 0x45 n | (n, _) <- zip [1 ..] (split p)]

certifiedC :: BS.ByteString -> Tx -> Data
certifiedC p tx = Constr 2 [I (refPosition tx certRef), List (I . refPosition tx <$> chunkRefs p)]

-- | The certificate of a field's preimage and its chunks.
certifiedRefs :: Leaf -> Integer -> BS.ByteString -> [TxInInfo]
certifiedRefs l index p = certIn 1 (certDatum (Source [(index, p)] Nothing l.leafId) index) : zipWith (\ref c -> rawIn ref (B c)) (chunkRefs p) (split p)

-- | A claim of the half the index lies in.
claimOf :: Leaf -> Integer -> (Tx -> Data) -> Tx -> Data
claimOf l index carriage tx
  | index < 6 = Constr 0 [I index, carriage tx]
  | otherwise = Constr 1 [I index, witnessSetOf l, carriage tx]

-- | @NativeTxWitnessSetCompact { addr_tx_wits_hash, script_tx_wits_hash, redeemer_tx_wits_hash }@
witnessSetOf :: Leaf -> Data
witnessSetOf l = Constr 0 (B . l.commitments <$> [7, 6, 8])

{- | The first batch over a field of a code-0 leaf that commits to the
preimage, carried inline, with the successor the rule gives.
-}
setup :: Integer -> BS.ByteString -> Setup
setup index p =
  Setup
    { leaf = l
    , claim = claimOf l index (inlineC p)
    , carriageRefs = []
    , spent = none
    , next = successor l.leafId index (firstBatch p)
    }
  where
    l = leafOf [(index, p)] 0

-- | The batch that resumes the walk of the same field at a cursor.
resumed :: Integer -> BS.ByteString -> Integer -> Integer -> Setup
resumed index p remaining offset =
  (setup index p) {spent = some (walkState l.leafId index remaining offset), next = successor l.leafId index (itemsBatch p remaining offset)}
  where
    l = leafOf [(index, p)] 0

txOf :: Setup -> Tx
txOf s =
  emptyTx
    { inputs = [TxInInfo ownRef (threadAt ownScript (stepDatum s.spent))]
    , referenceInputs = [hubIn, blockInOf header] <> s.carriageRefs
    , outputs = [s.next]
    , signatories = [prover]
    , withdrawals = [(phasCredential, 0)]
    , redeemers = [(Rewarding phasCredential, List [B phasRoot, B s.leaf.leafId, B (sourceOf s.leaf), proof])]
    }

position :: Eq a => a -> [a] -> Integer
position x xs = maybe 0 toInteger (elemIndex x xs)

-- | @RedeemerCarriedInclusion(args)@ for the transaction, given a change to the input and output indexes.
inclusionOf :: Setup -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
inclusionOf s edit tx =
  Constr 0 [Constr 0 [I i, I o, I (refPosition tx hubRef), I (refPosition tx blockRef), B s.leaf.leafId, B (sourceOf s.leaf), B phasRoot, proof]]
  where
    (i, o) =
      edit
        ( position ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx))
        , maybe 0 toInteger (findIndex (\out -> case txOutAddress out of Address (ScriptCredential _) _ -> True; _ -> False) tx.outputs)
        )

-- | @Continue(Args { inclusion, claim })@
redeemerOf :: Setup -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
redeemerOf s edit tx = Constr 1 [Constr 0 [inclusionOf s edit tx, s.claim tx]]

raw :: String -> Expect -> Tx -> Data -> Case
raw label expect tx redeemer =
  Case
    { name = label
    , params = stepParams threadCs
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
    , expect
    }

-- | A Continue case: the setup's transaction and redeemer.
on :: String -> Expect -> Setup -> Case
on label expect s = raw ("continue: " <> label) expect tx (redeemerOf s id tx)
  where
    tx = txOf s

-- | The outputs field (2) and the script witnesses (6): variable-width fields of each half.
outputsField, scriptWitnessesField :: Integer
outputsField = 2
scriptWitnessesField = 6

-- Preimages ---------------------------------------------------------------------

empties :: Int -> BS.ByteString
empties n = BS.replicate n 0x40

item :: Int -> BS.ByteString
item n = encItem (bytes n 0x01)

-- | A header declaring a count over given bytes.
declared :: Int -> BS.ByteString -> BS.ByteString
declared n body = arrayHeader n <> body

miscounted, grammatical, thousandAndOne, twoThousandAndOne, certifiedTrailing :: BS.ByteString
miscounted = declared 1 (encItem "\xde\xad\xbe\xef" <> encItem "\xbe\xef")
grammatical = fieldOf ["\xde\xad\xbe\xef"]
thousandAndOne = declared 1001 (empties 1001)
twoThousandAndOne = declared 2001 (empties 2001)
-- Above K (15,148), so only tier 3 carries it: sixty items of 255 bytes and a trailing byte.
certifiedTrailing = fieldOf (replicate 60 (bytes 255 0x07)) <> "\x00"

-- | Every way the array head and an item head can be read, by name.
envelopes :: [(String, BS.ByteString)]
envelopes =
  [ ("no bytes", "")
  , ("a first byte of 00", "\x00")
  , ("a first byte of 7f", "\x7f\x40")
  , ("a first byte of 40", "\x40")
  , ("80", "\x80")
  , ("81 and an empty item", "\x81\x40")
  , ("97 and 23 items", declared 23 (empties 23))
  , ("98 alone", "\x98")
  , ("98 17 and 23 items", "\x98\x17" <> empties 23)
  , ("98 00", "\x98\x00")
  , ("98 18 and 24 items", declared 24 (empties 24))
  , ("98 ff and 255 items", declared 255 (empties 255))
  , ("99 alone", "\x99")
  , ("99 and one byte", "\x99\x01")
  , ("99 00ff and 255 items", "\x99\x00\xff" <> empties 255)
  , ("99 0000", "\x99\x00\x00")
  , ("99 0100 and 256 items", declared 256 (empties 256))
  , ("a four-byte array head", "\x9a\x00\x00\x00\x01\x40")
  , ("an indefinite array", "\x9f\x40\xff")
  , ("a map head", "\xa0")
  , ("a first byte of ff", "\xff")
  , ("an item of 23 bytes", declared 1 (item 23))
  , ("an item of 24 bytes", declared 1 (item 24))
  , ("an item of 255 bytes", declared 1 (item 255))
  , ("an item of 256 bytes", declared 1 (item 256))
  , ("an item of 300 bytes", declared 1 (item 300))
  , ("an item under 58 17", "\x81\x58\x17" <> bytes 23 1)
  , ("an item under 58 00", "\x81\x58\x00")
  , ("an item under 59 00ff", "\x81\x59\x00\xff" <> bytes 255 1)
  , ("an item under 59 0000", "\x81\x59\x00\x00")
  , ("59 and one byte at the end", "\x81\x59\x01")
  , ("59 in the last byte", "\x81\x59")
  , ("58 in the last byte", "\x81\x58")
  , ("an item under 5a", "\x81\x5a\x00\x00\x00\x01\x00")
  , ("5a in the last byte", "\x81\x5a")
  , ("an item head of 3f", "\x81\x3f\x00")
  , ("3f in the last byte", "\x81\x3f")
  , ("an item head of 00", "\x81\x00\x00")
  , ("an item head of ff", "\x81\xff\xff")
  , ("an item head of 80", "\x81\x80\x40")
  , ("a payload one byte short", "\x81\x42\xff")
  , ("a payload under 58 one byte short", "\x81\x58\x18" <> bytes 23 1)
  , ("a payload under 59 one byte short", "\x81\x59\x01\x00" <> bytes 255 1)
  , ("41 in the last byte", "\x82\x40\x41")
  , ("57 in the last byte", "\x81\x57")
  , ("one item declared, no bytes", "\x81")
  , ("two items declared, one present", "\x82\x40")
  , ("a trailing byte", "\x80\x00")
  , ("a trailing item", "\x81\x40\x40")
  , ("a miscounted field", miscounted)
  , ("items of every head width", fieldOf (bytes <$> [0, 1, 23, 24, 255, 256, 300] <*> [0x09]))
  , ("7 items", declared 7 (empties 7))
  , ("8 items", declared 8 (empties 8))
  , ("9 items", declared 9 (empties 9))
  , ("16 items", declared 16 (empties 16))
  , ("17 items", declared 17 (empties 17))
  , ("8 declared, the first overruns", "\x88\x42\xff")
  , ("8 declared, one present", "\x88\x40")
  , ("8 declared, the third is no item", "\x88\x40\x40\x00" <> empties 5)
  , ("8 declared, the third is non-minimal, bytes after", "\x88\x40\x40\x58\x00" <> empties 9)
  , ("8 declared, 9 present", declared 8 (empties 9))
  , ("9 declared, the ninth non-minimal", declared 9 (empties 8 <> "\x58\x00"))
  , ("16 declared, 8 present", declared 16 (empties 8))
  , ("12 declared, the eleventh overruns", declared 12 (empties 10 <> "\x45\x00"))
  , ("1000 items", declared 1000 (empties 1000))
  , ("1000 declared and a trailing item", declared 1000 (empties 1001))
  , ("1001 items", thousandAndOne)
  , ("1001 declared, 1000 present", declared 1001 (empties 1000))
  , ("1001 declared, 999 present", declared 1001 (empties 999))
  , ("1001 declared, item 500 non-minimal", declared 1001 (empties 499 <> "\x58\x00" <> empties 600))
  , ("1001 declared, item 1000 overruns", declared 1001 (empties 999 <> "\x45"))
  , ("1001 declared, item 1000 fills the rest", declared 1001 (empties 999 <> "\x42\x00\x00"))
  , ("2001 items", twoThousandAndOne)
  , ("65535 declared, 1001 present", "\x99\xff\xff" <> empties 1001)
  ]

-- | A cursor over a preimage, by name: what a later batch reads.
cursors :: [(String, BS.ByteString, Integer, Integer)]
cursors =
  [ ("the last item of 1001", thousandAndOne, 1, 1003)
  , ("the second thousand of 2001", twoThousandAndOne, 1001, 1003)
  , ("the last item of 2001", twoThousandAndOne, 1, 2003)
  , ("one item owed and two present", thousandAndOne <> "\x40", 1, 1003)
  , ("two items owed and one present", thousandAndOne, 2, 1003)
  , ("an owed item that is non-minimal", declared 1001 (empties 1000 <> "\x58\x00"), 1, 1003)
  , ("exactly 1000 owed", declared 2000 (empties 2000), 1000, 1003)
  , ("1001 owed and 1000 present", declared 2001 (empties 2000), 1001, 1003)
  , -- Cursors no batch writes; both builds read them alike.
    ("no item owed before the end", grammatical, 0, 1)
  , ("no item owed at the end", grammatical, 0, 6)
  , ("an item owed at the end", grammatical, 1, 6)
  , ("an item owed past the end", grammatical, 1, 7)
  , ("a negative count", "\x81\x40", -1, 1)
  , ("a negative count over items", declared 5 (empties 5), -3, 1)
  , ("a cursor at the stopped base", grammatical, 1, stoppedBase)
  , ("a cursor above the stopped base", grammatical, 9, stoppedBase + 200)
  , ("a cursor at the array head", grammatical, 1, 0)
  , ("a cursor of 2^63 - 1", grammatical, 1, 2 ^ (63 :: Int) - 1)
  ]

-- Cases -----------------------------------------------------------------------

-- | The rule: each envelope accepted with the successor `rule.ak` gives, and refused with the nearest other.
ruleCases :: [Case]
ruleCases =
  concat
    [ [ on (label <> ": " <> show walk) Accept s
      , on (label <> ": written as " <> show other) Reject s {next = successor s.leaf.leafId outputsField other}
      ]
    | (label, p) <- envelopes
    , let s = setup outputsField p
          walk = firstBatch p
          other = fabricated walk
    ]

-- | Another result than the walk's: the opposite verdict, or a verdict where items are owed.
fabricated :: Walk -> Walk
fabricated = \case
  Verdict 0 -> Verdict 10
  Verdict _ -> Verdict 0
  Items _ _ -> Verdict 5

resumeCases :: [Case]
resumeCases =
  concat
    [ [ on ("resumed at " <> label <> ": " <> show walk) Accept s
      , on ("resumed at " <> label <> ": written as " <> show (fabricated walk)) Reject s {next = successor s.leaf.leafId outputsField (fabricated walk)}
      ]
    | (label, p, remaining, offset) <- cursors
    , let s = resumed outputsField p remaining offset
          walk = itemsBatch p remaining offset
    ]
    <> [ on "resumed: the walk state names another transaction" Reject lastItem {spent = some (walkState (bytes 32 0xee) outputsField 1 1003)}
       , on "resumed: the walk state names another field" Reject lastItem {spent = some (walkState lastItem.leaf.leafId 5 1 1003)}
       , on "resumed: a walk state without its offset" Reject lastItem {spent = some (Constr 0 [B lastItem.leaf.leafId, I outputsField, I 1])}
       , on "resumed: a walk state whose count is bytes" Reject lastItem {spent = some (Constr 0 [B lastItem.leaf.leafId, I outputsField, B "", I 1003])}
       , on "resumed: a witness-set field" Accept witnessResumed
       , on "resumed: a certified field" Accept certifiedResumed
       ]
  where
    lastItem = resumed outputsField thousandAndOne 1 1003
    witnessResumed = resumed scriptWitnessesField thousandAndOne 1 1003
    certifiedResumed =
      let p = declared 1001 (empties 1000 <> item 16_000)
          s = resumed outputsField p 1 1003
       in s {claim = claimOf s.leaf outputsField (certifiedC p), carriageRefs = certifiedRefs s.leaf outputsField p}

base, walking :: Setup
base = setup outputsField miscounted
walking = setup outputsField thousandAndOne

-- | The continued thread, the value rule, the mover and the spent thread, on each successor.
skeleton :: [Case]
skeleton =
  continueCases "continue" (stepParams threadCs) threadCs threadName (txOf base) (redeemerOf base)
    <> [ c
       | c <- continueCases "walk" (stepParams threadCs) threadCs threadName (txOf walking) (redeemerOf walking)
       , -- Not a change there: a walk continues at this step's script.
       c.name /= "walk: the output is at this step's script"
       ]

-- | The successor: where it sits and exactly what it holds.
written :: [Case]
written =
  [ on "a verdict left at this script" Reject base {next = (successor id' outputsField (Verdict 10)) {txOutAddress = scriptAddress ownScript}}
  , on "a walk state sent to step 2" Reject walking {next = (successor walkingId outputsField (Items 1 1003)) {txOutAddress = scriptAddress step02Hash}}
  , writes "the verdict names another transaction" (verdictState (bytes 32 0xee) outputsField 10)
  , writes "the verdict names another field" (verdictState id' 1 10)
  , writes "the verdict state has a fourth field" (Constr 0 [B id', I outputsField, I 10, I 9])
  , writes "the verdict state without its verdict" (Constr 0 [B id', I outputsField])
  , writes "the verdict state under constructor 1" (Constr 1 [B id', I outputsField, I 10])
  , writes "the verdict is bytes" (Constr 0 [B id', I outputsField, B "\x0a"])
  , writes "the verdict state's field index is bytes" (Constr 0 [B id', B "\x02", I 10])
  , writes "the verdict state's id is an integer" (Constr 0 [I 0, I outputsField, I 10])
  , writes "a walk state where a verdict is due" (walkState id' outputsField 10 0)
  , walks "the walk state owes another count" (walkState walkingId outputsField 2 1003)
  , walks "the walk state names another offset" (walkState walkingId outputsField 1 1002)
  , walks "the walk state names another transaction" (walkState (bytes 32 0xee) outputsField 1 1003)
  , walks "the walk state names another field" (walkState walkingId 1 1 1003)
  , walks "the walk state has a fifth field" (Constr 0 [B walkingId, I outputsField, I 1, I 1003, I 9])
  , walks "the walk state without its offset" (Constr 0 [B walkingId, I outputsField, I 1])
  , walks "the walk state under constructor 1" (Constr 1 [B walkingId, I outputsField, I 1, I 1003])
  , walks "the walk state's offset is bytes" (Constr 0 [B walkingId, I outputsField, I 1, B ""])
  ]
  where
    id' = base.leaf.leafId
    walkingId = walking.leaf.leafId
    writes label state = on label Reject base {next = threadAt step02Hash (stepDatum (some state))}
    walks label state = on label Reject walking {next = threadAt ownScript (stepDatum (some state))}

-- | The claim: the half, the index, the witness set and the three carriages.
claims :: [Case]
claims =
  [ on ("body field " <> show i) Accept (setup i miscounted)
  | i <- [0, 1, 3, 4, 5]
  ]
    <> [ on ("witness-set field " <> show i) Accept (setup i miscounted)
       | i <- [6, 7, 8]
       ]
    <> [ on "a grammatical field, bound without convicting" Accept (setup outputsField grammatical)
       , on "the empty committed preimage" Accept (setup outputsField "")
       , on "a witness-set field declaring an item it lacks" Accept (setup scriptWitnessesField "\x81")
       , -- The id is the body's: the same id, bytes and successor as the base, under code 1.
         on "a leaf with validity code 1" Reject base {leaf = leafOf [(outputsField, miscounted)] 1}
       , on "bytes the block did not commit" Reject (setup outputsField grammatical) {claim = claimOf base.leaf outputsField (inlineC miscounted), next = successor (setup outputsField grammatical).leaf.leafId outputsField (Verdict 10)}
       , on "the field's bytes claimed under another body field" Reject base {claim = claimOf base.leaf 1 (inlineC miscounted), next = successor base.leaf.leafId 1 (Verdict 10)}
       , on "a body claim at a witness-set field" Reject witness {claim = \tx -> Constr 0 [I scriptWitnessesField, inlineC miscounted tx]}
       , -- The script witnesses commit to the 32 bytes of the address witnesses'
         -- commitment, so an inline carriage of three fields reads as that
         -- transaction's witness set: only the half check refuses it here.
         on "a body claim at field 6 whose carriage reads as the witness set" Reject doubled {claim = \_ -> Constr 0 [I scriptWitnessesField, witnessSetOf doubled.leaf]}
       , on "a body claim at field 9" Reject base {claim = \tx -> Constr 0 [I 9, inlineC miscounted tx], next = successor base.leaf.leafId 9 (Verdict 10)}
       , on "a body claim at field -1" Reject base {claim = \tx -> Constr 0 [I (-1), inlineC miscounted tx], next = successor base.leaf.leafId (-1) (Verdict 10)}
       , on "a witness claim at a body field" Reject base {claim = \tx -> Constr 1 [I outputsField, witnessSetOf base.leaf, inlineC miscounted tx]}
       , on "a witness claim at field 9" Reject witness {claim = \tx -> Constr 1 [I 9, witnessSetOf witness.leaf, inlineC miscounted tx], next = successor witness.leaf.leafId 9 (Verdict 10)}
       , on "a claim under constructor 2" Reject base {claim = \tx -> Constr 2 [I outputsField, inlineC miscounted tx]}
       , on "a witness set the compact did not commit" Reject witness {claim = \tx -> Constr 1 [I scriptWitnessesField, Constr 0 [B (bytes 32 0xee), B (witness.leaf.commitments 6), B (witness.leaf.commitments 8)], inlineC miscounted tx]}
       , on "a witness set with a 31-byte hash" Reject witness {claim = \tx -> Constr 1 [I scriptWitnessesField, Constr 0 [B (bytes 31 0x37), B (witness.leaf.commitments 6), B (witness.leaf.commitments 8)], inlineC miscounted tx]}
       , -- Fields 6 and 7 are the record's second and first hash: the script witnesses are not read from the first.
         on "the script witnesses' bytes claimed as the address witnesses" Reject witness {claim = \tx -> Constr 1 [I 7, witnessSetOf witness.leaf, inlineC miscounted tx], next = successor witness.leaf.leafId 7 (Verdict 10)}
       , on "a raw carriage UTxO" Accept rawCarried
       , on "a raw carriage among other reference inputs" Accept rawCarried {carriageRefs = [rawIn (refAt 0x01 0) (I 0), rawIn rawRef (B miscounted), rawIn (refAt 0x46 0) (B grammatical)]}
       , on "a raw carriage index naming the hub" Reject rawCarried {claim = claimOf base.leaf outputsField (const (Constr 1 [I 0]))}
       , on "a raw carriage of other bytes" Reject rawCarried {carriageRefs = [rawIn rawRef (B grammatical)]}
       , on "a raw carriage index past the end" Reject rawCarried {claim = claimOf base.leaf outputsField (const (Constr 1 [I 3]))}
       , on "a raw carriage index negative" Reject rawCarried {claim = claimOf base.leaf outputsField (const (Constr 1 [I (-1)]))}
       , on "a raw carriage with its bytes behind a datum hash" Reject rawCarried {carriageRefs = [TxInInfo rawRef (TxOut wallet (adaValue 2_000_000) (OutputDatumHash (DatumHash (toBuiltin (blake miscounted)))) Nothing)]}
       , on "a fourth carriage tier" Reject base {claim = claimOf base.leaf outputsField (const (Constr 3 [B miscounted]))}
       , on "a certified carriage" Accept certified
       , on "a certified carriage at a witness-set field" Accept (certifiedAt scriptWitnessesField)
       , on "a certified carriage with its chunks swapped" Reject certified {claim = claimOf certified.leaf outputsField (\tx -> case certifiedC certifiedTrailing tx of Constr 2 [c, List is] -> Constr 2 [c, List (reverse is)]; d -> d)}
       , on "a certificate without its token" Reject certified {carriageRefs = certIn 0 (certDatum certifiedSource outputsField) : drop 1 certified.carriageRefs}
       , on "a certificate of another transaction" Reject certified {carriageRefs = certIn 1 (certDatum (Source [(outputsField, certifiedTrailing)] Nothing (bytes 32 0xee)) outputsField) : drop 1 certified.carriageRefs}
       , on "a certificate of another field" Reject certified {carriageRefs = certIn 1 (certDatum (Source [(1, certifiedTrailing)] Nothing certified.leaf.leafId) 1) : drop 1 certified.carriageRefs}
       , on "a certified carriage naming one chunk" Reject certified {claim = claimOf certified.leaf outputsField (\tx -> Constr 2 [I (refPosition tx certRef), List [I (refPosition tx (refAt 0x45 1))]])}
       , on "a certificate index naming a chunk" Reject certified {claim = claimOf certified.leaf outputsField (\tx -> Constr 2 [I (refPosition tx (refAt 0x45 1)), List (I . refPosition tx <$> chunkRefs certifiedTrailing)])}
       , -- The certificate is looked up on tier 3 alone: these bytes fit no certificate.
         on "inline bytes beside a certificate of another field" Accept base {carriageRefs = [certIn 1 (certDatum (Source [(1, certifiedTrailing)] Nothing (bytes 32 0xee)) 1)]}
       ]
  where
    witness = setup scriptWitnessesField miscounted
    doubled =
      let addressWitnesses = blake "\x80"
          l = leafOf [(7, "\x80"), (scriptWitnessesField, addressWitnesses)] 0
       in (setup scriptWitnessesField addressWitnesses) {leaf = l, next = successor l.leafId scriptWitnessesField (firstBatch addressWitnesses)}
    rawCarried = base {claim = claimOf base.leaf outputsField rawC, carriageRefs = [rawIn rawRef (B miscounted)]}
    certified = certifiedAt outputsField
    certifiedAt i =
      let s = setup i certifiedTrailing
       in s {claim = claimOf s.leaf i (certifiedC certifiedTrailing), carriageRefs = certifiedRefs s.leaf i certifiedTrailing}
    certifiedSource = Source [(outputsField, certifiedTrailing)] Nothing certified.leaf.leafId

-- | The inclusion carriage, as this script hands it to the shared pass.
inclusion :: [Case]
inclusion =
  [ edited "a leaf the phas withdrawal does not prove" unproven (\tx -> tx {redeemers = [(Rewarding phasCredential, List [B phasRoot, B base.leaf.leafId, B (sourceOf base.leaf), proof])]})
  , edited "no phas withdrawal" base (\tx -> tx {withdrawals = [], redeemers = []})
  , edited "no block node" base (\tx -> tx {referenceInputs = [hubIn]})
  ]
  where
    -- The same field in a transaction of another id.
    unproven = setup outputsField miscounted `committing` [(5, "\x80")]
    committing s more = let l = leafOf ((outputsField, miscounted) : more) 0 in s {leaf = l, next = successor l.leafId outputsField (Verdict 10)}
    edited label s edit = let tx = edit (txOf s) in raw ("continue: " <> label) Reject tx (redeemerOf s id tx)

-- | The Cancel arm: a thread with no state yet, or between two batches.
cancels :: [Case]
cancels = cancelCases stepParams threadName (some (walkState (bytes 32 0x70) outputsField 1 1003))

{- | A cursor below zero, which no batch writes (S5: a step's spent state was
written under the thread token). Aiken's slice reads from byte 0 and its walk
goes on; the port's read by index fails. Pinned, not agreed.
-}
negativeCursor :: TestTree
negativeCursor =
  testCase "a resumed cursor below zero: the Plutarch validator refuses" $ do
    let s = resumed outputsField grammatical 1 (-1)
        tx = txOf s
        ctx = spendingContext tx {redeemers = (Spending ownRef, redeemerOf s id tx) : tx.redeemers} ownRef
        accepts script = fst (evaluated script (stepParams threadCs <> [toData ctx])) /= Nothing
    assertBool "the port refuses" (not (accepts (compiled (canonicalDecodabilityStep01 preprodTesting))))

oversizedCertifiedTests :: TestTree
oversizedCertifiedTests =
  testGroup
    "Phase 6 Item 5b: Tier-3 certified > 32,768 B malformed preimages"
    [ testCase "field 2 (outputs): 32,769 B certified trailing-byte preimage -> Verdict 10 under L1 caps" $
        assertStepAccept (certSetup outputsField trailing32769 10)
    , testCase "field 6 (script witnesses): 32,769 B certified non-array-header preimage -> Verdict 2 under L1 caps" $
        assertStepAccept (certSetup scriptWitnessesField badHead32769 2)
    , testCase "field 2 (outputs): 32,769 B certified (3 chunks, 32,766 1-byte items, 1,000-item batch) under L1 caps" $
        assertStepAccept (certWalkSetup outputsField items32766)
    , testCase "field 2 (outputs): 32,769 B certified (3 chunks, 32,765 1-byte items + trailing byte, final batch -> Verdict 10) under L1 caps" $
        assertStepAccept (certResumedSetup outputsField (items32765 <> "\x40") 765 32_003)
    , testCase "field 2: fabricated Verdict 0 on 32,769 B malformed certified preimage rejected" $
        assertStepReject (certSetup outputsField trailing32769 0)
    ]
  where
    script = compiled (canonicalDecodabilityStep01 preprodTesting)
    -- 1-element array containing one 32,764-byte item (1 + 3 + 32,764 = 32,768 B) + 1 trailing byte = 32,769 B
    trailing32769 = "\x81" <> encItem (bytes 32_764 0xbb) <> "\x40"
    badHead32769 = "\x00" <> bytes 32_768 0xcc
    items32765 = declared 32_765 (empties 32_765)
    items32766 = declared 32_766 (empties 32_766)
    certify idx p s = s {claim = claimOf s.leaf idx (certifiedC p), carriageRefs = certifiedRefs s.leaf idx p}
    certWalkSetup idx p = certify idx p (setup idx p)
    certResumedSetup idx p rem' off = certify idx p (resumed idx p rem' off)
    certSetup idx p verdict =
      let s = certWalkSetup idx p
       in s {next = successor s.leaf.leafId idx (Verdict verdict)}
    assertStepAccept s = do
      let tx = txOf s
          red = redeemerOf s id tx
          ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      case evaluated script (stepParams threadCs <> [toData ctx]) of
        (Just _, ExBudget cpu mem) -> do
          assertBool ("CPU " <> show (units cpu) <> " exceeds L1 10B cap") (units cpu < 10_000_000_000)
          assertBool ("MEM " <> show (units mem) <> " exceeds L1 14M cap") (units mem < 14_000_000)
          assertBool "redeemer fits well under 16 KB L1 tx cap" (BS.length (serialise red) < 4_000)
        (Nothing, _) -> assertFailure "expected canonical_decodability/step_01 to accept Tier-3 > 32,768 B preimage"
    assertStepReject s = do
      let tx = txOf s
          red = redeemerOf s id tx
          ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      case evaluated script (stepParams threadCs <> [toData ctx]) of
        (Nothing, _) -> pure ()
        (Just _, _) -> assertFailure "expected canonical_decodability/step_01 to reject fabricated verdict"

tests :: TestTree
tests =
  testGroup
    "canonical-decodability step 1"
    [ differentialPort
        "fraud_proofs/canonical_decodability/step_01.main.spend"
        (cancels <> ruleCases <> resumeCases <> skeleton <> written <> claims <> inclusion)
    , differentialPort "fraud_proofs/canonical_decodability/step_01.main.else" (purposeCases (stepParams threadCs))
    , negativeCursor
    , oversizedCertifiedTests
    ]
