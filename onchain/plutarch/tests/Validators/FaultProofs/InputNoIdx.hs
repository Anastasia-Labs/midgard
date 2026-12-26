{- | The four steps of the input-by-index fault proofs (@input_no_idx@ on
field 0 and @reference_input_no_idx@ on field 1) against the Aiken build.

One scenario runs through every step: the disputed transaction names output 7
of a producing transaction of the same block, which has one output. Steps 1
and 3 bind a committed leaf as @l2_tx_mistag/step_01@'s suite does (that
kernel's whole catalogue is there; here one case per check shows the step
uses it); steps 2 and 4 open a field of the transaction their thread state
names.
-}
module Validators.FaultProofs.InputNoIdx (tests) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.List (elemIndex, findIndex)
import Data.Word (Word8)
import Kernels.NativeTxSupport (arrayHeader, be, blake, encItem, fieldOf)
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Capture (capturedCases)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (Closing (..), Roles (..), bytes, cancelCases, continueCases, finalizeCase, finalizeCases, inline, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum, withThread)

-- Bytes -----------------------------------------------------------------------

type ByteString = BS.ByteString

hash28 :: Word8 -> ByteString
hash28 = bytes 28

serialise :: Data -> ByteString
serialise = fromBuiltin . Builtins.serialiseData . dataToBuiltinData

h32 :: ByteString -> ByteString
h32 b = "\x58\x20" <> b

-- | @encode_midgard_tx_input@: @82 58 20@, the tx-id, @19@, the index.
inputItem :: ByteString -> Integer -> ByteString
inputItem tid index = "\x82\x58\x20" <> tid <> "\x19" <> be 2 index

-- | An encoded output; the walk reads it as an opaque item.
outputItem :: Word8 -> ByteString
outputItem = bytes 41

-- Native transactions ---------------------------------------------------------

witness :: ByteString
witness = "\x83" <> foldMap (h32 . bytes 32) [0x41, 0x42, 0x43]

lengths0 :: ByteString
lengths0 = "\x89" <> BS.replicate 9 0

-- | A committed transaction: its body commits fields 0 to 2 by their preimages.
data NativeTx = NativeTx
  { fields :: [ByteString]
  , ident :: ByteString
  , body :: ByteString
  , compact :: ByteString
  }

-- | A normal source with the given preimages of fields 0, 1 and 2 and the validity code.
nativeTx :: [ByteString] -> Word8 -> NativeTx
nativeTx fs code = NativeTx fs (blake ("MidgardNativeTxBodyV1\x01" <> b)) b ("\x84\x01" <> b <> h32 (blake witness) <> BS.singleton code)
  where
    b = "\x8c" <> foldMap (h32 . blake) fs <> "\x18\xc8\x20\x20" <> foldMap (h32 . bytes 32) [0x34 .. 0x38] <> "\x00"

-- | The forced envelope of a transaction's body: @83 01@, no validity code.
forcedCompact :: NativeTx -> ByteString
forcedCompact t = "\x83\x01" <> t.body <> h32 (blake witness)

fieldAt :: Int -> NativeTx -> ByteString
fieldAt i t = t.fields !! i

field0, field2 :: NativeTx -> ByteString
field0 = fieldAt 0
field2 = fieldAt 2

-- | The producing transaction: one input of its own and the given outputs.
producingWith :: [ByteString] -> NativeTx
producingWith outs = nativeTx [fieldOf [inputItem (bytes 32 0x01) 0], fieldOf [], fieldOf outs] 0

producing :: NativeTx
producing = producingWith [outputItem 0xa1]

-- | A disputed transaction carrying these encoded inputs in field @fieldIdx@ (0 spend, 1 reference).
disputedIn :: Int -> [ByteString] -> NativeTx
disputedIn 0 ins = nativeTx [fieldOf ins, fieldOf [], fieldOf [outputItem 0xa2]] 0
disputedIn _ ins = nativeTx [fieldOf [inputItem (bytes 32 0x02) 0], fieldOf ins, fieldOf [outputItem 0xa2]] 0

disputedWith :: [ByteString] -> NativeTx
disputedWith = disputedIn 0

badIndex :: Integer
badIndex = 7

disputed :: NativeTx
disputed = disputedWith [inputItem producing.ident badIndex]

-- | Twenty inputs in @fieldIdx@, the challenged one at the given position.
twentyIn :: Int -> Int -> NativeTx
twentyIn fieldIdx at = disputedIn fieldIdx [if i == at then inputItem producing.ident badIndex else inputItem (bytes 32 (fromIntegral i)) (toInteger i) | i <- [0 .. 19]]

twentyWith :: Int -> NativeTx
twentyWith = twentyIn 0

-- | The leaf value: the canonical CBOR of @L2TransactionSourceV1@.
sourceOf :: NativeTx -> ByteString
sourceOf t = serialise (Constr 0 [B t.ident, Constr 0 [B t.compact, B witness, B lengths0]])

-- States ----------------------------------------------------------------------

-- | Step 2's state, @State { verified_tx_id }@.
verified :: ByteString -> Data
verified t = Constr 0 [B t]

-- | Steps 3 and 4's states: a tx-id and an output index.
pair :: ByteString -> Integer -> Data
pair t i = Constr 0 [B t, I i]

-- Parameters ------------------------------------------------------------------

nextHash, hubHash, sqHash, ownScript, fpPolicy, grammarPolicy :: ByteString
nextHash = hash28 0x53
hubHash = hash28 0x11
sqHash = hash28 0x22
ownScript = hash28 0x5c
fpPolicy = hash28 0x33
grammarPolicy = hash28 0x55

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

symbolBytes :: CurrencySymbol -> ByteString
symbolBytes (CurrencySymbol c) = fromBuiltin c

-- | Steps 1 and 3: the next step's hash, the thread policy, the hub oracle.
nativeParams :: CurrencySymbol -> [Data]
nativeParams thread = [B nextHash, B (symbolBytes thread), B hubHash]

-- | Step 2: the next step's hash, the thread policy, the field preimage certificate policy.
selectParams :: CurrencySymbol -> [Data]
selectParams thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

-- | Step 4: the thread policy, the proof policy and address, the two certificate policies.
finalParams :: Roles -> [Data]
finalParams r = [B (symbolBytes r.threadPolicy), B (symbolBytes r.proofPolicy), toData r.proofAddress, B fpPolicy, B grammarPolicy]

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tn :: ByteString -> TokenName
tn = TokenName . toBuiltin

scriptAddress :: ByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

position :: Eq a => a -> [a] -> Integer
position x xs = maybe (error "not in the list") toInteger (elemIndex x xs)

-- The thread ------------------------------------------------------------------

headerHash :: ByteString
headerHash = bytes 28 0x5a

-- | The thread token's name: a category id, then the disputed header's hash.
threadTokenName :: ByteString
threadTokenName = BS.pack [0, 0, 0, 2] <> headerHash

threadLovelace :: Integer
threadLovelace = 5_000_000

threadOut :: ByteString -> Data -> TxOut
threadOut at d = TxOut (scriptAddress at) (value threadLovelace [(threadCs, tn threadTokenName, 1)]) (inline d) Nothing

threadIn :: Data -> TxInInfo
threadIn = TxInInfo ownRef . threadOut ownScript

nextOut :: Data -> TxOut
nextOut = threadOut nextHash

inputIndexOf :: Tx -> Integer
inputIndexOf tx = position ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx))

outputIndexOf :: Address -> Tx -> Integer
outputIndexOf at tx = maybe 0 toInteger (findIndex (\o -> txOutAddress o == at) tx.outputs)

refIndex :: Tx -> TxOutRef -> Integer
refIndex tx r = position r (txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx))

spend :: [Data] -> String -> Expect -> Tx -> Data -> Case
spend parameters label expect tx redeemer =
  Case
    { name = label
    , params = parameters
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
    , expect
    }

-- * Steps 1 and 3: a committed leaf -------------------------------------------

-- The leaf, hub, block and node builders below are twins of those in
-- tests/Validators/FaultProofs/L2TxMistag.hs.

emptyRoot :: ByteString
emptyRoot = blake ""

countedRoot :: ByteString -> Integer -> ByteString
countedRoot r n
  | n == 0 && r == emptyRoot = emptyRoot
  | otherwise = blake ("MidgardRootCountV1" <> serialise (Constr 2 []) <> r <> serialise (I n))

phasRoot :: ByteString
phasRoot = bytes 32 0x7a

t0 :: Integer
t0 = 1_700_000_000_000

-- | A HeaderV1 with the given transactions root and count.
headerWith :: ByteString -> Integer -> [Data]
headerWith committed count =
  replicate 4 r31
    <> [B committed]
    <> replicate 4 r31
    <> fmap I [1, 0, count, 0, 1, 2, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
    <> [B (hash28 0x0a), B (hash28 0x0c), I 1]
  where
    r31 = B (bytes 32 0x31)

header3 :: [Data]
header3 = headerWith (countedRoot phasRoot 3) 3

-- | A state-queue element: node (1) or root (0), with the node's data.
element :: Integer -> [Data] -> Data
element tag header = Constr 0 [Constr tag [Constr 0 [Constr 0 header, I t0, B (bytes 32 0xdc), none, none]], none]

hubRef, blockRef :: TxOutRef
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0

hubIn :: ByteString -> TxInInfo
hubIn sq =
  TxInInfo hubRef $
    TxOut (scriptAddress hubHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)]) (inline (Constr 0 hubFields)) Nothing
  where
    misc = hash28 0x58
    hubFields = fmap B [misc, misc, misc, misc, sq, misc, misc, misc, misc, misc] <> replicate 11 (toData (scriptAddress misc)) <> [B misc, B misc, toData (scriptAddress misc)]

blockIn :: ByteString -> ByteString -> [Data] -> TxInInfo
blockIn policy name header = TxInInfo blockRef (TxOut (scriptAddress policy) (value 2_000_000 [(cs policy, tn name, 1)]) (inline (element 1 header)) Nothing)

phasCredential :: Credential
phasCredential = ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash))

proof :: Data
proof = List [Constr 0 [I 0, B (bytes 128 0x0b)]]

-- | A native step: the leaf it binds, the thread it spends and the state it writes.
data Native = Native
  { nLeaf :: NativeTx
  , nSource :: ByteString
  , nSpent :: Data
  , nWritten :: Data
  }

nativeOf :: NativeTx -> Data -> Data -> Native
nativeOf l = Native l (sourceOf l)

nativeTxOf :: Native -> Tx
nativeTxOf n =
  emptyTx
    { inputs = [threadIn n.nSpent]
    , referenceInputs = [hubIn sqHash, blockIn sqHash ("MBLC" <> headerHash) header3]
    , outputs = [nextOut n.nWritten]
    , signatories = [prover]
    , withdrawals = [(phasCredential, 0)]
    , redeemers = [(Rewarding phasCredential, List [B phasRoot, B n.nLeaf.ident, B n.nSource, proof])]
    }

-- | The carriage: route, input and output indexes, tx-id, opening, further fields.
data Carried = Carried
  { cRoute :: Integer
  , cIndexes :: (Integer, Integer)
  , cTxId :: ByteString
  , cOpening :: Data
  , cMore :: [Data]
  }

carriedOf :: Native -> Tx -> Carried
carriedOf n tx = Carried 0 (inputIndexOf tx, outputIndexOf (scriptAddress nextHash) tx) n.nLeaf.ident proof []

carriage :: Native -> Tx -> Carried -> Data
carriage n tx c =
  Constr
    1
    [ Constr
        c.cRoute
        [ Constr 0 $
            [I (fst c.cIndexes), I (snd c.cIndexes), I (refIndex tx hubRef), I (refIndex tx blockRef), B c.cTxId, B n.nSource, B phasRoot, c.cOpening] <> c.cMore
        ]
    ]

-- | A Continue case of a native step: its transaction, edited, and its carriage, edited.
native :: String -> Expect -> Native -> (Tx -> Tx) -> (Carried -> Carried) -> Case
native label expect n editTx editCarried = spend (nativeParams threadCs) ("continue: " <> label) expect tx (carriage n tx (editCarried (carriedOf n tx)))
  where
    tx = editTx (nativeTxOf n)

-- | The skeleton of a native step's Continue arm.
nativeSkeleton :: Native -> [Case]
nativeSkeleton n =
  continueCases "continue" (nativeParams threadCs) threadCs threadTokenName (nativeTxOf n) $ \edit tx ->
    let c = carriedOf n tx in carriage n tx c {cIndexes = edit c.cIndexes}

{- | Redeemer shapes Aiken refuses and the port does not read. The leaf, block
and membership checks run in the kernel before the family's transition, and
are compared through @l2_tx_mistag/step_01@'s suite.
-}
nativeShapes :: Native -> [Case]
nativeShapes n =
  [native "the carriage has a ninth field" (ShapeOnly "the eight fields are read and checked as before; the further one is not read and reaches no output") n id (\c -> c {cMore = [I 9]})]

-- | A Continue that writes the given state.
writing :: Native -> String -> Data -> Case
writing n label state = native label Reject n (\tx -> tx {outputs = [nextOut (stepDatum (some state))]}) id

-- ** Step 1

step1 :: Native
step1 = nativeOf disputed (stepDatum none) (stepDatum (some (verified disputed.ident)))

step1Cases :: [Case]
step1Cases =
  cancelCases nativeParams threadTokenName none
    <> nativeSkeleton step1
    <> nativeShapes step1
    <> [ leaf "a disputed transaction of twenty inputs" Accept (twentyWith 19)
       , -- Aiken binds the spent state as `_m_input_state_data` and reads nothing of it.
         native "the spent thread already has a state" Accept step1 (withThread (threadOut ownScript (stepDatum (some (I 0))))) id
       , leaf "the leaf's validity code is 1" Reject (nativeTx disputed.fields 1)
       , writes "the forwarded id is another" (verified (bytes 32 0xee))
       , writes "the state has a second field" (Constr 0 [B disputed.ident, I 0])
       , writes "the state is empty" (Constr 0 [])
       , writes "the state under constructor 1" (Constr 1 [B disputed.ident])
       , writes "the forwarded id is not bytes" (Constr 0 [I 0])
       ]
  where
    leaf label expect l = native label expect (nativeOf l (stepDatum none) (stepDatum (some (verified l.ident)))) id id
    writes = writing step1

-- ** Step 3

step3State :: Data
step3State = pair producing.ident badIndex

step3 :: Native
step3 = nativeOf producing (stepDatum (some step3State)) (stepDatum (some step3State))

step3Cases :: [Case]
step3Cases =
  cancelCases nativeParams threadTokenName (some step3State)
    <> nativeSkeleton step3
    <> nativeShapes step3
    <> [ spent "the spent state has a third field" Accept (Constr 0 [B producing.ident, I badIndex, I 9])
       , native "the spent Some has a second field" Accept step3 (spentOption (Constr 0 [step3State, I 9])) id
       , -- A committed, valid transaction that is not the input's producer.
         native "the leaf is another transaction" Reject (nativeOf disputed (stepDatum (some step3State)) (stepDatum (some (pair disputed.ident badIndex)))) id id
       , native "the producing leaf's validity code is 1" Reject step3 {nLeaf = invalid, nSource = sourceOf invalid} id id
       , writes "the forwarded index is another" (pair producing.ident 8)
       , writes "the forwarded id is another" (pair (bytes 32 0xee) badIndex)
       , writes "the state has a third field" (Constr 0 [B producing.ident, I badIndex, I 9])
       , writes "the state without the index" (verified producing.ident)
       , writes "the state under constructor 1" (Constr 1 [B producing.ident, I badIndex])
       , writes "the forwarded index is bytes" (Constr 0 [B producing.ident, B "\x07"])
       , native "the spent state is None" Reject step3 (spentOption none) id
       , native "the spent option under constructor 2" Reject step3 (spentOption (Constr 2 [step3State])) id
       , spent "the spent id is another" Reject (pair (bytes 32 0xee) badIndex)
       , spent "the spent index is bytes" Reject (Constr 0 [B producing.ident, B "\x07"])
       ]
  where
    invalid = nativeTx producing.fields 1
    spentOption option = withThread (threadOut ownScript (stepDatum option))
    -- Only the spent state changes: the written one stays the honest one.
    spent label expect state = native label expect step3 {nSpent = stepDatum (some state)} id id
    writes = writing step3

-- * Step 2: one input of the disputed transaction -----------------------------

-- | @BodyFieldOpening { compact, carriage }@.
opening :: ByteString -> Data -> Data
opening c carried = Constr 0 [B c, carried]

inlineC :: ByteString -> Data
inlineC p = Constr 0 [B p]

-- | A raw carriage UTxO: output @n@ of transaction @46..@, the preimage as its datum.
rawRef :: Integer -> TxOutRef
rawRef = refAt 0x46

rawIn :: Integer -> ByteString -> TxInInfo
rawIn n p = TxInInfo (rawRef n) (TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (hash28 0x66)))) Nothing) (adaValue 2_000_000) (inline (B p)) Nothing)

-- | A field preimage certificate of one field, its preimage in one chunk.
certificateRef :: TxOutRef
certificateRef = refAt 0x40 0

preimageCertificate :: ByteString -> Integer -> ByteString -> TxInInfo
preimageCertificate tid field p =
  TxInInfo certificateRef $
    TxOut
      (scriptAddress fpPolicy)
      (value 2_000_000 [(cs fpPolicy, tn "MIDGARD_FIELD_PREIMAGE_CERT", 1)])
      (inline (Constr 0 [B (hash28 0x66), B tid, I field, B (blake p), I (toInteger (BS.length p)), List (B . blake <$> chunksOf p)]))
      Nothing

-- | §8.4's split into chunks of @chunk_bytes_k@ bytes.
chunksOf :: ByteString -> [ByteString]
chunksOf p
  | BS.length p <= 15_148 = [p]
  | otherwise = BS.take 15_148 p : chunksOf (BS.drop 15_148 p)

-- | The tier-3 carriage of a transaction's field: its certificate and its chunks as raw UTxOs @0, 1, ..@.
certifiedOf :: NativeTx -> Integer -> ByteString -> (Tx -> Data, [TxInInfo])
certifiedOf t field p =
  ( \tx -> opening t.compact (Constr 2 [I (refIndex tx certificateRef), List [I (refIndex tx (rawRef n)) | n <- [0 .. toInteger (length pieces) - 1]]])
  , preimageCertificate t.ident field p : zipWith rawIn [0 ..] pieces
  )
  where
    pieces = chunksOf p

-- | A Continue of step 2: the spent state, the opening, the index, the written state.
data Select = Select
  { sState :: Data
  , sOpening :: Tx -> Data
  , sIndex :: Integer
  , sWritten :: Data
  , sRefs :: [TxInInfo]
  , sMore :: [Data]
  }

selectTx :: Select -> Tx
selectTx s =
  emptyTx
    { inputs = [threadIn (stepDatum (some s.sState))]
    , referenceInputs = s.sRefs
    , outputs = [nextOut (stepDatum (some s.sWritten))]
    , signatories = [prover]
    }

selectRedeemer :: Select -> (Integer, Integer) -> Tx -> Data
selectRedeemer s (i, o) tx = Constr 1 [Constr 0 ([I i, I o, s.sOpening tx, I s.sIndex] <> s.sMore)]

selectIndexes :: Tx -> (Integer, Integer)
selectIndexes tx = (inputIndexOf tx, outputIndexOf (scriptAddress nextHash) tx)

selecting :: String -> Expect -> Select -> Case
selecting label expect s = let tx = selectTx s in spend (selectParams threadCs) ("continue: " <> label) expect tx (selectRedeemer s (selectIndexes tx) tx)

step2Cases :: Int -> [Case]
step2Cases fieldIdx =
  cancelCases selectParams threadTokenName (some select0.sState)
    <> continueCases "continue" (selectParams threadCs) threadCs threadTokenName (selectTx select0) (\edit tx -> selectRedeemer select0 (edit (selectIndexes tx)) tx)
    <> [ selecting "the challenged input alone" Accept select0
       , selecting "the first of twenty inputs" Accept (twenty 0)
       , selecting "the tenth of twenty inputs" Accept (twenty 9)
       , selecting "the last of twenty inputs" Accept (twenty 19)
       , selecting "the field in a raw UTxO" Accept (raw 0 [rawIn 0 (targetField d)])
       , selecting "the field in a raw UTxO beside others" Accept (raw 1 [rawIn 0 "\x80", rawIn 1 (targetField d), rawIn 2 "\x80"])
       , selecting "the last of 400 inputs, in two certified chunks" Accept certified
       , -- Tier 3 is for a field longer than one chunk.
         selecting "one short certified chunk" Reject select0 {sOpening = fst short3, sRefs = snd short3}
       , selecting "the spent state has a second field" Accept select0 {sState = Constr 0 [B d.ident, I 9]}
       , -- The opening's bindings.
         selecting "a preimage the transaction does not commit" Reject select0 {sOpening = const (opening d.compact (inlineC (fieldOf [inputItem (bytes 32 0x36) badIndex])))}
       , selecting "the opening is of another transaction" Reject select0 {sOpening = const (opening producing.compact (inlineC (targetField d)))}
       , selecting "the spent state names another transaction" Reject select0 {sState = verified producing.ident}
       , selecting "a forced envelope of the same body" Reject select0 {sOpening = const (opening (forcedCompact d) (inlineC (targetField d)))}
       , selecting "the opening under the witness constructor" Reject select0 {sOpening = const (Constr 1 [B d.compact, B witness, inlineC (targetField d)])}
       , -- The field is this family's literal: the other input field's preimage does not open here.
         selecting otherFieldLabel Reject (selectOf twoFields 0) {sOpening = const (opening twoFields.compact (inlineC (fieldAt (1 - fieldIdx) twoFields)))}
       , selecting "a raw UTxO of another preimage" Reject (raw 0 [rawIn 0 "\x80"])
       , selecting "the raw index past the reference inputs" Reject select0 {sOpening = const (opening d.compact (Constr 1 [I 1])), sRefs = [rawIn 0 (targetField d)]}
       , -- The index.
         selecting "the index past the inputs" Reject select0 {sIndex = 1}
       , selecting "the index past twenty inputs" Reject (twenty 19) {sIndex = 20}
       , selecting "a negative index" Reject select0 {sIndex = -1}
       , selecting "the index names another input" Reject (twenty 3) {sIndex = 4}
       , -- The decoded item.
         selecting "items of 37 bytes" Reject (selectOf short 0)
       , selecting "an item under another head" Reject (selectOf (disputedIn fieldIdx ["\x83" <> BS.drop 1 (inputItem producing.ident badIndex)]) 0)
       , -- The state written.
         writes "the forwarded index is another" (pair producing.ident 8)
       , writes "the forwarded id is another" (pair (bytes 32 0xee) badIndex)
       , writes "the state has a third field" (Constr 0 [B producing.ident, I badIndex, I 9])
       , writes "the state without the index" (verified producing.ident)
       , writes "the state under constructor 1" (Constr 1 [B producing.ident, I badIndex])
       , writes "the forwarded index is bytes" (Constr 0 [B producing.ident, B "\x07"])
       , -- The spent state.
         spentOption "the spent state is None" none
       , spentOption "the spent option under constructor 2" (Constr 2 [select0.sState])
       , -- Redeemer shapes Aiken refuses and the port does not read.
         selecting "the arguments have a fifth field" (ShapeOnly "the four fields are read and checked as before; the further one is not read and reaches no output") select0 {sMore = [I 9]}
       , selecting
          "the opening has a third field"
          (ShapeOnly "the compact bytes and the carriage are read and bound as before; the further field is not read")
          select0 {sOpening = const (Constr 0 [B d.compact, inlineC (targetField d), I 9])}
       , selecting
          "the inline carriage has a second field"
          (ShapeOnly "the preimage is read and must hash to the committed field; the further field is not read")
          select0 {sOpening = const (opening d.compact (Constr 0 [B (targetField d), I 9]))}
       , let tx = selectTx select0
          in spend
              (selectParams threadCs)
              "continue: the arguments under constructor 1"
              (ShapeOnly "a one-constructor record has no arm to select; its four fields are read and checked as before")
              tx
              (Constr 1 [Constr 1 [I (fst (selectIndexes tx)), I (snd (selectIndexes tx)), select0.sOpening tx, I 0]])
       ]
  where
    targetField = fieldAt fieldIdx
    d = disputedIn fieldIdx [inputItem producing.ident badIndex]
    selectOf t i = Select (verified t.ident) (const (opening t.compact (inlineC (targetField t)))) i (pair producing.ident badIndex) [] []
    select0 = selectOf d 0
    twenty at = selectOf (twentyIn fieldIdx at) (toInteger at)
    raw n refs = select0 {sOpening = \tx -> opening d.compact (Constr 1 [I (refIndex tx (rawRef n))]), sRefs = refs}
    many = disputedIn fieldIdx [if i == 399 then inputItem producing.ident badIndex else inputItem (bytes 32 (fromIntegral (i `mod` 256))) i | i <- [0 .. 399]]
    certified = let (o, refs) = certifiedOf many (toInteger fieldIdx) (targetField many) in (selectOf many 399) {sOpening = o, sRefs = refs}
    short3 = certifiedOf d (toInteger fieldIdx) (targetField d)
    otherFieldLabel = if fieldIdx == 0 then "the reference inputs' preimage" else "the spend inputs' preimage"
    twoFields =
      let decoy = fieldOf [inputItem (bytes 32 0x37) 3]
          target = fieldOf [inputItem producing.ident badIndex]
       in nativeTx (if fieldIdx == 0 then [decoy, target, fieldOf [outputItem 0xa2]] else [target, decoy, fieldOf [outputItem 0xa2]]) 0
    short =
      let bad = arrayHeader 1 <> encItem (BS.take 37 (inputItem producing.ident badIndex))
       in nativeTx (if fieldIdx == 0 then [bad, fieldOf [], fieldOf []] else [fieldOf [inputItem (bytes 32 0x02) 0], bad, fieldOf []]) 0
    writes label w = selecting label Reject select0 {sWritten = w}
    spentOption label option =
      let tx = withThread (threadOut ownScript (stepDatum option)) (selectTx select0)
       in spend (selectParams threadCs) ("continue: " <> label) Reject tx (selectRedeemer select0 (selectIndexes tx) tx)

-- * Step 4: the output index against the producing transaction's count ---------

-- | The proof token's output, the thread's burn and the proof policy's mint.
finalTx :: Data -> [TxInInfo] -> Tx
finalTx state refs =
  emptyTx
    { inputs = [threadIn (stepDatum (some state))]
    , referenceInputs = refs
    , outputs = [TxOut roles.proofAddress (value threadLovelace [(roles.proofPolicy, tn threadTokenName, 1)]) (inline (Constr 0 [B (hash28 0xb0)])) Nothing]
    , mint = [(roles.threadPolicy, tn threadTokenName, -1), (roles.proofPolicy, tn threadTokenName, 1)]
    , redeemers = [(Minting roles.threadPolicy, Constr 1 [B threadTokenName]), (Minting roles.proofPolicy, Constr 0 [B threadTokenName, I 0])]
    }

-- | The finalize redeemer, with the fields after the three indexes.
finalRedeemer :: Tx -> [Data] -> Data
finalRedeemer tx trailing = Constr 1 [Constr 0 ([I (inputIndexOf tx), I 0, I proofAt] <> trailing)]
  where
    proofAt = position (Minting roles.proofPolicy) (fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx {redeemers = (Spending ownRef, I 0) : tx.redeemers})))

-- | A finalization: the spent state, the outputs opening, the grammar route.
data Closed = Closed
  { fState :: Data
  , fOpening :: Tx -> Data
  , fRoute :: Tx -> Data
  , fRefs :: [TxInInfo]
  }

closedOf :: NativeTx -> Integer -> Closed
closedOf t i = Closed (pair t.ident i) (const (opening t.compact (inlineC (field2 t)))) (const none) []

closed0 :: Closed
closed0 = closedOf producing badIndex

closing :: String -> Expect -> Closed -> Case
closing label expect c = spend (finalParams roles) ("finalize: " <> label) expect tx (finalRedeemer tx [c.fOpening tx, c.fRoute tx])
  where
    tx = finalTx c.fState c.fRefs

-- | A field grammar certificate of a transaction's field 2, @Complete@ (1) or @InProgress@ (0).
grammarRef :: TxOutRef
grammarRef = refAt 0x50 0

grammarCertificate :: Integer -> ByteString -> [ByteString] -> Integer -> TxInInfo
grammarCertificate = grammarCertificateFor 2

-- | The same, naming the given field.
grammarCertificateFor :: Integer -> Integer -> ByteString -> [ByteString] -> Integer -> TxInInfo
grammarCertificateFor field tag tid items count =
  TxInInfo grammarRef $
    TxOut
      (scriptAddress grammarPolicy)
      (value 2_000_000 [(cs grammarPolicy, tn "MIDGARD_FIELD_GRAMMAR_CERT", 1)])
      (inline (Constr tag ([B (hash28 0x66), B tid, I field, B (blake p), I (toInteger (BS.length p))] <> lastTwo)))
      Nothing
  where
    p = fieldOf items
    offsets = scanl (+) (toInteger (BS.length (arrayHeader (length items)))) (toInteger . BS.length . encItem <$> items)
    waypoints = mconcat [be 2 (offsets !! fromInteger i) | i <- [0, 16 .. toInteger (length items) - 1]]
    lastTwo = if tag == 1 then [I count, B waypoints] else [B (bytes 32 0), B waypoints]

step4Cases :: [Case]
step4Cases =
  cancelCases (const (finalParams roles)) threadTokenName (some closed0.fState)
    <> (withTrailing [closed0.fOpening emptyTx, none] <$> filter ((/= "finalize: the arguments have a fourth field") . (.name)) (finalizeCases generic))
    <> [ closing "the index one past the last output" Accept (closedOf producing 1)
       , closing "a producing transaction without outputs" Accept (closedOf (producingWith []) 0)
       , closing "the index past twenty outputs" Accept (closedOf (producingWith outs20) 20)
       , closing "the outputs in a raw UTxO" Accept closed0 {fOpening = \tx -> opening producing.compact (Constr 1 [I (refIndex tx (rawRef 0))]), fRefs = [rawIn 0 (field2 producing)]}
       , closing "the count from a grammar certificate" Accept (certified 1 producing.ident [outputItem 0xa1] 1 1)
       , closing "the state has a third field" Accept closed0 {fState = Constr 0 [B producing.ident, I badIndex, I 9]}
       , -- The comparison.
         closing "the index of the only output" Reject (closedOf producing 0)
       , closing "the index of the last of twenty outputs" Reject (closedOf (producingWith outs20) 19)
       , closing "a negative index" Reject (closedOf producing (-1))
       , closing "the certificate's count above the index" Reject (certified 1 producing.ident [outputItem 0xa1] 2 1)
       , -- The opening's bindings. The index would pass any count, so only the opening refuses.
         closing "a truncated preimage" Reject (closedOf producing 1000) {fOpening = const (opening producing.compact (inlineC (fieldOf [])))}
       , closing "the opening is of another transaction" Reject (closedOf producing 1000) {fOpening = const (opening disputed.compact (inlineC (field2 disputed)))}
       , closing "the state names another transaction" Reject (closedOf producing 1000) {fState = pair disputed.ident 1000}
       , closing "the spent inputs' preimage" Reject (closedOf producing 1000) {fOpening = const (opening producing.compact (inlineC (field0 producing)))}
       , closing "a forced envelope of the same body" Reject (closedOf producing 1000) {fOpening = const (opening (forcedCompact producing) (inlineC (field2 producing)))}
       , closing "the opening under the witness constructor" Reject closed0 {fOpening = const (Constr 1 [B producing.compact, B witness, inlineC (field2 producing)])}
       , -- The certified route.
         closing "an in-progress certificate" Reject (certified 0 producing.ident [outputItem 0xa1] 1 1)
       , closing "a certificate of another transaction" Reject (certified 1 disputed.ident [outputItem 0xa1] 1 1)
       , closing "a certificate of another preimage" Reject (certified 1 producing.ident [outputItem 0xa1, outputItem 0xa1] 1 1)
       , closing "the route names no reference input" Reject closed0 {fRoute = const (some (I 0))}
       , closing
          "the route names a raw UTxO"
          Reject
          (certified 1 producing.ident [outputItem 0xa1] 1 1) {fRefs = [grammarCertificate 1 producing.ident [outputItem 0xa1] 1, rawIn 0 "\x80"], fRoute = \tx -> some (I (refIndex tx (rawRef 0)))}
       , -- A field 2 of 400 outputs, longer than one chunk, carried in tier 3.
         closing "a chunked field 2 on the walked route" Reject chunkedClosed
       , closing "a chunked field 2 counted by its certificate" Accept (chunkedCertified 2)
       , closing "a chunked field 2 with a certificate of field 5" Reject (chunkedCertified 5)
       , closing
          "the route under constructor 2"
          (ShapeOnly "only constructor 0 selects the certificate route; any other is the walked route, whose door authenticates its own count")
          closed0 {fRoute = const (Constr 2 [])}
       , -- The certificate is read only on the route that names one.
         closing "a stray certificate on the walked route" Accept closed0 {fRefs = [grammarCertificate 0 disputed.ident [] 0]}
       , -- The state read.
         closing "the stored index is bytes" Reject closed0 {fState = Constr 0 [B producing.ident, B "\x07"]}
       , withTrailing [closed0.fOpening emptyTx, none] (finalizeCase generic "finalize: the spent option under constructor 2" Reject (Constr 2 [closed0.fState]))
       , -- Redeemer shapes Aiken refuses and the port does not read.
         shaped "the arguments have a sixth field" (ShapeOnly "the five fields are read and checked as before; the further one is not read and reaches no output") (\tx -> [closed0.fOpening tx, none, I 9])
       , shaped
          "the route's Some has a second field"
          (ShapeOnly "the route's constructor selects the certificate route and its index is read and checked as before; the further field is not read")
          (\tx -> [closed0.fOpening tx, Constr 0 [I (refIndex tx grammarRef), I 9]])
       ]
  where
    outs20 = [outputItem (fromIntegral i) | i <- [0 .. 19 :: Int]]
    outs400 = replicate 400 (outputItem 0xa1)
    chunkedTx = producingWith outs400
    chunkedClosed = let (o, refs) = certifiedOf chunkedTx 2 (field2 chunkedTx) in (closedOf chunkedTx 400) {fOpening = o, fRefs = refs}
    chunkedCertified field =
      chunkedClosed
        { fRoute = \tx -> some (I (refIndex tx grammarRef))
        , fRefs = chunkedClosed.fRefs <> [grammarCertificateFor field 1 chunkedTx.ident outs400 400]
        }
    generic =
      Closing
        { parameters = finalParams
        , threadName = threadTokenName
        , established = [("an index past the producing transaction's outputs", closed0.fState)]
        , refused = [("an index of an existing output", pair producing.ident 0)]
        }
    certified tag tid items count index =
      (closedOf producing index)
        { fRoute = \tx -> some (I (refIndex tx grammarRef))
        , fRefs = [grammarCertificate tag tid items count]
        }
    shaped label expect trailing =
      let tx = finalTx closed0.fState [grammarCertificate 1 producing.ident [outputItem 0xa1] 1]
       in spend (finalParams roles) ("finalize: " <> label) expect tx (finalRedeemer tx (trailing tx))

{- | A generic finalize case with the family's two further Continue fields
appended (twin of the @trailing@ field coming to 'Closing'). 'finalizeCases' builds Continue arguments of three indexes; this
step's arguments carry the opening and the route after them.
-}
withTrailing :: [Data] -> Case -> Case
withTrailing extra c =
  c {scriptContext = sc {scriptContextRedeemer = r, scriptContextTxInfo = info {txInfoRedeemers = AssocMap.unsafeFromList [(p, if p == Spending ownRef then r else x) | (p, x) <- AssocMap.toList (txInfoRedeemers info)]}}}
  where
    sc = c.scriptContext
    info = scriptContextTxInfo sc
    r = Redeemer (dataToBuiltinData (extend (builtinDataToData (getRedeemer (scriptContextRedeemer sc)))))
    extend = \case
      Constr 1 (Constr t fs : rest) -> Constr 1 (Constr t (fs <> extra) : rest)
      d -> d

-- Suite -----------------------------------------------------------------------

familyTests :: Ledger -> String -> Text -> Int -> TestTree
familyTests ledger label prefix fieldIdx =
  testGroup
    label
    [ differentialPort ledger (prefix <> "/step_01.main.spend") (step1Cases <> capturedCases (prefix <> "/step_01.main.spend"))
    , differentialPort ledger (prefix <> "/step_01.main.else") (purposeCases (nativeParams threadCs))
    , differentialPort ledger (prefix <> "/step_02.main.spend") (step2Cases fieldIdx <> capturedCases (prefix <> "/step_02.main.spend"))
    , differentialPort ledger (prefix <> "/step_02.main.else") (purposeCases (selectParams threadCs))
    , differentialPort ledger (prefix <> "/step_03.main.spend") (step3Cases <> capturedCases (prefix <> "/step_03.main.spend"))
    , differentialPort ledger (prefix <> "/step_03.main.else") (purposeCases (nativeParams threadCs))
    , differentialPort ledger (prefix <> "/step_04.main.spend") (step4Cases <> capturedCases (prefix <> "/step_04.main.spend"))
    , differentialPort ledger (prefix <> "/step_04.main.else") (purposeCases (finalParams roles))
    ]

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "input-by-index"
    [ familyTests ledger "input-no-idx" "fraud_proofs/input_no_idx" 0
    , familyTests ledger "reference-input-no-idx" "fraud_proofs/reference_input_no_idx" 1
    ]
