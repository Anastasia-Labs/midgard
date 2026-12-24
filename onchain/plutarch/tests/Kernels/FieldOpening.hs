{- | "Midgard.FaultProof.FieldOpening",
"Midgard.Lib.NativeTx.FieldAccess.Doors" and
"Midgard.Lib.NativeTx.FieldGrammarCertificateReader" against
@fraud_proofs/field_opening_v1@, @native_tx_field_access_v1@ and
@field_grammar_certificate_v1@, through the probes of @field_opening_v1.ak@,
@native_tx_field_access_v1_doors.ak@ and @field_grammar_certificate_v1.ak@.

Expected values come from a model in this file: a transaction is the §5.1
preimages of its fields, built by the encoder of "Kernels.NativeTxSupport";
its compact bytes, tx-id, commitments, item offsets, waypoints and checkpoint
wire forms follow from them, and each case says what the Aiken text gives for
them. The cases named like an Aiken test are that test of
@field-opening-v1.test.ak@ or @native-tx-field-access-v1.test.ak@.
-}
module Kernels.FieldOpening (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.List (nub)
import Data.Text (Text)
import Kernels.NativeTxSupport
import Kernels.ProbeInputs (RefCase (..), probeWithInputs)
import Midgard.FaultProof.FieldOpening
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrFields, pconstrOf, pguard)
import Midgard.Lib.NativeTx.FieldAccess.Doors hiding (Source)
import Midgard.Lib.NativeTx.FieldAccess.Doors qualified as Doors
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..), Half (AnyField), pfieldItemExtent)
import Midgard.Lib.NativeTx.FieldGrammarCertificateReader
import Midgard.Lib.NativeTx.MachineWalk.Opening (FieldGrammarCheckpoint (..), FieldWalkCheckpoint (..), pencodeFieldGrammarCheckpoint, pencodeFieldWalkCheckpoint)
import Midgard.Scripts (compiled)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude
import Plutarch.Evaluate (applyArguments, evalScript)
import Plutarch.Script (Script (Script), serialiseScript)
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (
  Address (Address),
  Credential (PubKeyCredential, ScriptCredential),
  CurrencySymbol (CurrencySymbol),
  Data (B, Constr, I, List),
  Datum (Datum),
  DatumHash (DatumHash),
  OutputDatum (NoOutputDatum, OutputDatum, OutputDatumHash),
  PubKeyHash (PubKeyHash),
  ScriptHash (ScriptHash),
  TokenName (TokenName),
  TxId (TxId),
  TxInInfo (TxInInfo),
  TxOut (TxOut),
  TxOutRef (TxOutRef),
  dataToBuiltinData,
  toData,
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, testCaseInfo, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)
import Testing.Tx (adaValue, value)
import UntypedPlutusCore qualified as UPLC
import Text.Printf (printf)

-- Fields ------------------------------------------------------------------------

-- | A field by its items, or by raw bytes with the items they are taken to hold.
data F = F {items :: [ByteString], bytes :: ByteString}

field :: [ByteString] -> F
field is = F is (fieldOf is)

size :: ByteString -> Integer
size = toInteger . BS.length

count, total, headerWidth :: F -> Integer
count f = toInteger (length f.items)
total f = size f.bytes
headerWidth f = size (arrayHeader (length f.items))

-- | The wrapper offset of every item, the total last.
offsets :: F -> [Integer]
offsets f = scanl (+) (headerWidth f) (size . encItem <$> f.items)

-- | The payload offset and length of an item.
extentOf :: F -> Integer -> (Integer, Integer)
extentOf f i = let item = f.items !! fromInteger i in (offsets f !! fromInteger i + size (encItem item) - size item, size item)

stride :: Integer -> Integer
stride i = [40, 40, 0, 30, 30, 0, 0, 103, 0] !! fromInteger i

inputItem :: Integer -> ByteString
inputItem n = "\x82\x58\x20" <> bs 32 (fromInteger n) <> "\x19" <> be 2 n

f0, f1, f2, f3, f4, f5, f6, f7, f8, many, big2, big3, big5, big6, big7, trailing :: F
f0 = field [inputItem n | n <- [0, 23, 65_535]]
f1 = field [inputItem 7, inputItem 9]
f2 = field [bs 5 0x01, bs 24 0x02, bs 300 0x03]
f3 = field [bs 28 (fromIntegral n) | n <- [1 .. 24 :: Int]]
f4 = field [bs 28 0x44]
f5 = field []
f6 = field [bs 3 0x06, "", bs 23 0x16]
f7 = field [bs 101 0x77, bs 101 0x78]
f8 = field [bs 40 0x08]
-- Forty variable-width items, with one- and two-byte and three-byte heads: waypoints at items 0, 16 and 32.
many = field [bs (n `mod` 37 + (if even n then 0 else 250)) (fromIntegral n) | n <- [0 .. 39 :: Int]]
big2 = field [bs 1000 (fromIntegral n) | n <- [1 .. 20 :: Int]]
big3 = field [bs 28 (fromIntegral (n `mod` 251)) | n <- [1 .. 600 :: Int]]
-- Three chunks.
big5 = field [bs 1000 (fromIntegral n) | n <- [1 .. 31 :: Int]]
big6 = field [bs 500 (fromIntegral n) | n <- [1 .. 40 :: Int]]
big7 = field [bs 101 (fromIntegral n) | n <- [1 .. 200 :: Int]]
-- A header of three items over four: the walk of three ends before the total.
trailing = F f2.items (f2.bytes <> "\x40")

-- Transactions ------------------------------------------------------------------

h32 :: ByteString -> ByteString
h32 x = "\x58\x20" <> x

-- | The compact body: the nine commitments' six, a zero fee, bounds at 0, two zero hashes and network 255.
bodyOf :: Source -> ByteString
bodyOf s =
  "\x8c"
    <> mconcat [h32 (commitmentOf s i) | i <- [0 .. 2]]
    <> "\x00\x00\x00"
    <> mconcat [h32 (commitmentOf s i) | i <- [3 .. 5]]
    <> h32 zero32
    <> h32 zero32
    <> "\x18\xff"

-- | A transaction of these fields, under the tx-id §3 derives from its body.
tx :: [(Integer, F)] -> Source
tx fs = let s = source [(i, f.bytes) | (i, f) <- fs] in s {txId = blake ("MidgardNativeTxBodyV1\x01" <> bodyOf s)}

-- | The compact bytes of a normal source with a validity code, or (kind 1) of a forced one.
compactOf :: Integer -> Integer -> Source -> ByteString
compactOf kind code s
  | kind == 1 = "\x83\x01" <> bodyOf s <> h32 (witnessHash s)
  | otherwise = "\x84\x01" <> bodyOf s <> h32 (witnessHash s) <> BS.singleton (fromInteger code)

smallFields, largeFields :: [(Integer, F)]
smallFields = [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, f8)]
largeFields = [(2, big2), (3, big3), (5, big5), (6, big6), (7, big7)]

small, large, wide, bad, junk, forged, short :: Source
small = tx smallFields
large = tx largeFields
wide = tx [(2, many), (8, many)]
bad = tx [(2, trailing), (6, trailing)]
junk = tx [(2, F [] "\xff\xfe"), (5, F [] (bs 33_000 0)), (7, F [] "")]
-- `small` with no script witness: the same body, so the same tx-id, under another witness set.
forged = tx [(i, if i == 6 then f5 else f) | (i, f) <- smallFields]
-- `small` with a script-witness hash of 31 bytes.
short = small {witnessOverride = Just (commitmentOf small 7, BS.take 31 (commitmentOf small 6), commitmentOf small 8)}

data Carry = Inline | Raw | Certified
  deriving stock (Eq)

-- | The field's carriage and reference inputs: inline, one raw UTxO, or a certificate and its chunks.
carry :: Carry -> Source -> Integer -> F -> (Data, [TxInInfo])
carry Inline _ _ f = (inlineC f.bytes, [])
carry Raw _ _ f = (rawC 0, [rawIn 0 (B f.bytes)])
carry Certified s fi _ = let (refs, c) = chunkedRefs s fi in (c, refs)

-- | Every door: each field of the small transaction inline and raw, each field of the large one certified.
doors :: [(String, Carry, Source, Integer, F)]
doors =
  [(n <> " field " <> show fi, how, small, fi, f) | (fi, f) <- smallFields, (n, how) <- [("inline", Inline), ("raw", Raw)]]
    <> [("certified field " <> show fi, Certified, large, fi, f) | (fi, f) <- largeFields]

variable :: Integer -> Bool
variable fi = stride fi == 0

lastOf :: F -> Integer
lastOf f = count f - 1

-- Expected values ---------------------------------------------------------------

summaryD :: F -> Integer -> Bool -> Integer -> Data
summaryD f fi provisional readAt =
  Constr 0 [boolD provisional, I (count f), I (stride fi), I (total f), I (headerWidth f), B (if readAt >= 0 then f.items !! fromInteger readAt else "")]

walkAt, grammarAt :: Source -> Integer -> F -> Integer -> ByteString
walkAt s fi f next = walkCheckpoint s.txId fi (total f) (count f) next (offsets f !! fromInteger next)
grammarAt s fi f next = grammarCheckpoint s.txId fi (commitmentOf s fi) (total f) (count f) next (offsets f !! fromInteger next)

openedD :: Data -> ByteString -> Data
openedD view checkpoint = Constr 0 [view, B checkpoint]

-- | The probes' fold step: every item, its index and the order.
tally :: Integer -> (Integer, ByteString) -> Integer
tally state (i, item) = state * 31 + (i + 1) * (size item + 1) + BS.foldl' (\n b -> n * 256 + toInteger b) 0 (BS.take 2 item)

-- Openings ----------------------------------------------------------------------

data Side = Body | Witness
  deriving stock (Eq)

sideOf :: Integer -> Side
sideOf fi = if fi >= 6 then Witness else Body

-- | An opening and its anchor, each part of which a case may change.
data O = O
  { opening :: Side
  , anchor :: Side
  , from :: Source
  -- ^ the redeemer's compact bytes, witness set and certificate
  , anchored :: Source
  -- ^ the thread's tx-id and witness-set hash
  , compactKind :: Integer
  , anchorKind :: Integer
  , how :: Carry
  , fi :: Integer
  , f :: F
  }

std :: Carry -> Source -> Integer -> F -> O
std how s fi f = O (sideOf fi) (sideOf fi) s s 0 0 how fi f

-- | The opening, the anchor and the reference inputs.
parts :: O -> (Data, Data, [TxInInfo])
parts o =
  let (carriage, refs) = carry o.how o.from o.fi o.f
      compact = B (compactOf o.compactKind 0 o.from)
      openingD = case o.opening of
        Body -> Constr 0 [compact, carriage]
        Witness -> Constr 1 [compact, witnessD o.from, carriage]
      anchorD = case o.anchor of
        Body -> Constr 0 [B o.anchored.txId, I o.anchorKind]
        Witness -> Constr 1 [B o.anchored.txId, B (witnessHash o.anchored), I o.anchorKind]
   in (openingD, anchorD, refs)

-- | A case of the opening, the anchor, the field index, then what the probe takes after them.
at :: String -> O -> [Data] -> Want -> RefCase
at label o rest w = let (openingD, anchorD, refs) = parts o in RefCase label ([openingD, anchorD, I o.fi] <> rest) refs w

-- | An @Open@ probe's case: the policy and the item to read.
open :: String -> O -> Integer -> Want -> RefCase
open label o readAt = at label o [B fpH, I readAt]

withArgs :: RefCase -> ([Data] -> [Data]) -> RefCase
withArgs c g = RefCase c.name (g c.args) c.refs c.want

withRefs :: RefCase -> ([TxInInfo] -> [TxInInfo]) -> RefCase
withRefs c g = RefCase c.name c.args (g c.refs) c.want

replaceAt :: Int -> a -> [a] -> [a]
replaceAt n x xs = [if i == n then x else y | (i, y) <- zip [0 ..] xs]

-- | Openings every function refuses.
refused :: [(String, O)]
refused =
  [ ("body_opening_is_refused_at_a_witness_field_index", (std Inline small 6 f6) {opening = Body, anchor = Body})
  , ("witness_opening_is_refused_at_a_body_field_index", (std Inline small 2 f2) {opening = Witness, anchor = Witness})
  , ("witness_opening_is_refused_under_a_body_anchor", (std Inline small 6 f6) {anchor = Body})
  , ("body_opening_is_refused_under_a_witness_anchor", (std Inline small 2 f2) {anchor = Witness})
  , ("the anchor of another transaction", (std Inline small 2 f2) {anchored = large})
  , ("forged_witness_set_and_compact_is_refused_under_the_anchor", (std Inline forged 6 f5) {anchored = small})
  , ("a forced compact under a normal anchor", (std Inline small 2 f2) {compactKind = 1})
  , ("a normal compact under a forced anchor", (std Inline small 2 f2) {anchorKind = 1})
  , ("source kind 2", (std Inline small 2 f2) {anchorKind = 2})
  , ("field 9", (std Inline small 8 f8) {fi = 9})
  , ("field -1", (std Inline small 2 f2) {fi = -1})
  , ("the preimage of another field", std Inline small 2 f8)
  , ("a witness hash of 31 bytes", std Inline short 6 f6)
  ]

-- | Openings that hold although something about them is not the usual: the opening and the field it opens.
unusual :: [(String, O, F)]
unusual =
  [ ("forged_witness_set_and_compact_opens_under_its_own_anchor", std Inline forged 6 f5, f5)
  , ("a body opening whose compact carries another witness-set hash", (std Inline forged 2 f2) {anchored = small}, f2)
  , ("a forced source", (std Inline small 2 f2) {compactKind = 1, anchorKind = 1}, f2)
  ]

-- | The @Open@ cases of a function: every door by what it gives, the unusual openings likewise, and the refused ones.
openCases :: (Carry -> Source -> Integer -> F -> Integer -> Want) -> [RefCase]
openCases result =
  [open label (std how s fi f) r (result how s fi f r) | (label, how, s, fi, f) <- doors, let r = lastOf f]
    <> [open label o (-1) (result Inline o.anchored o.fi f (-1)) | (label, o, f) <- unusual]
    <> [open label o (-1) Fails | (label, o) <- refused]

viewCases, wholeCases, walkCases, strideCases, foldCases, committedCases, grammarOpenCases, witnessGrammarCases :: [RefCase]
viewCases =
  openCases (\how _ fi f r -> Returns (summaryD f fi (how == Certified && variable fi) r))
    <> [ open "a certificate without the token" (std Certified large 3 big3) (-1) Fails `withRefs` replaceAt 0 (certIn 0 (certDatum large 3))
       , open "the certificate of another field" (std Certified large 3 big3) (-1) Fails `withRefs` replaceAt 0 (certIn 1 (certDatum large 7))
       , open "a miscounted variable-width field" (std Inline bad 2 trailing) (-1) Fails
       , open "the item past the count" (std Inline small 2 f2) 3 Fails
       ]
wholeCases =
  openCases (\_ _ fi f r -> Returns (summaryD f fi False r))
    <> [ open "a miscounted variable-width field" (std Inline bad 2 trailing) (-1) Fails
       , open "a chunk of other bytes" (std Certified large 2 big2) (-1) Fails `withRefs` replaceAt 1 (rawIn 0 (B (bs k 0)))
       ]
walkCases =
  openCases $ \how s fi f r ->
    if how == Certified && variable fi then Fails else Returns (openedD (summaryD f fi False r) (walkAt s fi f 0))
strideCases =
  openCases $ \how _ fi _ _ -> if how == Certified && variable fi then Fails else Returns (I (stride fi))
foldCases =
  openCases $ \how _ fi f _ ->
    if how == Certified && variable fi then Fails else Returns (I (foldl tally 7 (zip [0 ..] f.items)))
committedCases =
  openCases (\_ _ _ f _ -> Returns (B f.bytes))
    <> [ open "bytes that are no envelope" (std Inline junk 2 (F [] "\xff\xfe")) (-1) (Returns (B "\xff\xfe"))
       , open "no bytes at all" (std Raw junk 7 (F [] "")) (-1) (Returns (B ""))
       , open "bytes past the aggregate bound" (std Raw junk 5 (F [] (bs 33_000 0))) (-1) (Returns (B (bs 33_000 0)))
       , open "a miscounted variable-width field" (std Inline bad 2 trailing) (-1) (Returns (B trailing.bytes))
       ]
grammarOpenCases =
  openCases (\_ s fi f r -> if variable fi then Returns (openedD (summaryD f fi True r) (grammarAt s fi f 0)) else Fails)
    <> [open "a miscounted variable-width field opens provisionally" (std Inline bad 2 trailing) 1 (Returns (openedD (summaryD trailing 2 True 1) (grammarAt bad 2 trailing 0)))]
witnessGrammarCases =
  openCases $ \_ s fi f r ->
    if variable fi && fi >= 6 then Returns (openedD (summaryD f fi True r) (grammarAt s fi f 0)) else Fails

-- Resumes -----------------------------------------------------------------------

-- | A resume: the field index paired with the anchor, the committed digest, the checkpoint, the policy and the read.
resume :: String -> O -> Integer -> ByteString -> ByteString -> Integer -> Want -> RefCase
resume label o paired committed checkpoint readAt w =
  at label o [B committed, B checkpoint, B fpH, I readAt] w `withArgs` replaceAt 2 (I paired)

-- | The positions a case resumes from: the first item, the second, the end.
positions :: F -> [Integer]
positions f = nub [n | n <- [0, 1, count f], n <= count f]

-- | What both kinds of resume share: resuming under another index, half or witness set than the checkpoint's.
crossed :: (ByteString -> ByteString) -> (Source -> Integer -> F -> Integer -> ByteString) -> (F -> Integer -> ByteString -> Data) -> [RefCase]
crossed digest checkpointAt result =
  [ go "a body checkpoint of another field than the index paired" (std Inline small 5 f5) 2 f5 Returns
  , go "a body checkpoint under a witness opening" (std Inline small 2 f2) {opening = Witness, anchor = Witness} 6 f2 Returns
  , go "a body checkpoint under a witness opening whose witness set is malformed" (std Inline short 2 f2) {opening = Witness, anchor = Witness} 6 f2 Returns
  , go "a witness checkpoint under a body opening" (std Inline small 6 f6) {opening = Body, anchor = Body} 2 f6 (const Fails)
  , go "a witness index paired with a body anchor" (std Inline small 2 f2) 7 f2 (const Fails)
  , go "a body index paired with a witness anchor" (std Inline small 6 f6) 2 f6 (const Fails)
  , go "index 100 paired with a witness anchor" (std Inline small 6 f6) 100 f6 Returns
  , go "index -5 paired with a body anchor" (std Inline small 2 f2) (-5) f2 Returns
  , go "a witness checkpoint under a malformed witness set" (std Inline short 6 f6) 6 f6 (const Fails)
  ]
  where
    go label o paired f want =
      let checkpoint = checkpointAt o.from o.fi f 0
       in resume label o paired (digest checkpoint) checkpoint (-1) (want (result f o.fi checkpoint))

grammarResumeCases, walkFromGrammarCases, walkResumeCases, bodyResumeCases :: [RefCase]
grammarResumeCases =
  [ resume (label <> " at item " <> show n) (std how s fi f) fi (grammarDigest cp) cp (lastOf f) (if variable fi then Returns (openedD (summaryD f fi True (lastOf f)) cp) else Fails)
  | (label, how, s, fi, f) <- doors
  , n <- positions f
  , let cp = grammarAt s fi f n
  ]
    <> crossed grammarDigest grammarAt (\f fi cp -> openedD (summaryD f fi True (-1)) cp)
    <> [ resume "a digest of another checkpoint" o 2 (grammarDigest (grammarAt small 2 f2 1)) cp0 (-1) Fails
       , resume "a checkpoint of another transaction" o 2 (grammarDigest other) other (-1) Fails
       , resume "a checkpoint of another declared count" o 2 (grammarDigest miscounted) miscounted (-1) Fails
       , resume "a checkpoint of 86 bytes" o 2 (grammarDigest (BS.init cp0)) (BS.init cp0) (-1) Fails
       ]
  where
    o = std Inline small 2 f2
    cp0 = grammarAt small 2 f2 0
    other = grammarAt large 2 f2 0
    miscounted = grammarCheckpoint small.txId 2 (commitmentOf small 2) (total f2) 2 0 1
walkFromGrammarCases =
  [ resume (label <> " at item " <> show n) (std how s fi f) fi (grammarDigest cp) cp (lastOf f) (if variable fi && n == count f then Returns (openedD (summaryD f fi True (lastOf f)) (walkAt s fi f 0)) else Fails)
  | (label, how, s, fi, f) <- doors
  , n <- positions f
  , let cp = grammarAt s fi f n
  ]
walkResumeCases =
  [ resume (label <> " at item " <> show n) (std how s fi f) fi (walkDigest cp) cp (lastOf f) (Returns (openedD (summaryD f fi (variable fi) (lastOf f)) cp))
  | (label, how, s, fi, f) <- doors
  , n <- positions f
  , let cp = walkAt s fi f n
  ]
    <> crossed walkDigest walkAt (\f fi cp -> openedD (summaryD f fi (variable fi) (-1)) cp)
    <> [ resume "a digest of another checkpoint" o 2 (walkDigest (walkAt small 2 f2 1)) cp0 (-1) Fails
       , resume "a checkpoint of another transaction" o 2 (walkDigest other) other (-1) Fails
       , resume "a checkpoint of 52 bytes" o 2 (walkDigest (BS.init cp0)) (BS.init cp0) (-1) Fails
       ]
  where
    o = std Inline small 2 f2
    cp0 = walkAt small 2 f2 0
    other = walkAt large 2 f2 0
bodyResumeCases =
  [ dropIndex (resume (label <> " at item " <> show n) (std how s fi f) fi (walkDigest cp) cp (lastOf f) (if fi < 6 then Returns (openedD (summaryD f fi (variable fi) (lastOf f)) cp) else Fails))
  | (label, how, s, fi, f) <- doors
  , n <- positions f
  , let cp = walkAt s fi f n
  ]
    <> [ dropIndex (resume "body_resume_opening_refuses_a_witness_field_checkpoint" (std Inline small 6 f6) {opening = Body, anchor = Body} 6 (walkDigest cp6) cp6 (-1) Fails)
       , dropIndex (resume "body_resume_opening_refuses_a_witness_anchor" (std Inline small 2 f2) {anchor = Witness} 2 (walkDigest cp2) cp2 (-1) Fails)
       , dropIndex (resume "body_resume_opening_refuses_a_witness_opening" (std Inline small 2 f2) {opening = Witness} 2 (walkDigest cp2) cp2 (-1) Fails)
       ]
  where
    dropIndex c = c `withArgs` (\a -> take 2 a <> drop 3 a)
    cp6 = walkAt small 6 f6 0
    cp2 = walkAt small 2 f2 0

-- Field grammar certificates ----------------------------------------------------

grammarH, otherH, owner :: ByteString
grammarH = bs 28 0x55
otherH = bs 28 0x56
owner = bs 28 0x66

certName :: TokenName
certName = TokenName "MIDGARD_FIELD_GRAMMAR_CERT"

-- | The offsets of items 0, 16, 32, ..: two bytes each.
waypointsOf :: F -> ByteString
waypointsOf f = mconcat [be 2 (offsets f !! fromInteger i) | i <- [0, 16 .. count f - 1]]

completeD, inProgressD :: Source -> Integer -> F -> Data
completeD s fi f = Constr 1 [B owner, B s.txId, I fi, B (commitmentOf s fi), I (total f), I (count f), B (waypointsOf f)]
inProgressD s fi f = Constr 0 [B owner, B s.txId, I fi, B (commitmentOf s fi), I (total f), B zero32, B (waypointsOf f)]

-- | A certificate UTxO, after every carriage input in ledger order: its credential, its assets and its datum.
grammarIn :: Credential -> [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxInInfo
grammarIn credential assets datum =
  TxInInfo (TxOutRef (TxId (toBuiltin (bs 32 0x50))) 0) (TxOut (Address credential Nothing) (if null assets then adaValue 2_000_000 else value 2_000_000 assets) datum Nothing)

atScript :: ByteString -> Credential
atScript = ScriptCredential . ScriptHash . toBuiltin

inlineD :: Data -> OutputDatum
inlineD = OutputDatum . Datum . dataToBuiltinData

token :: ByteString -> TokenName -> Integer -> [(CurrencySymbol, TokenName, Integer)]
token h name quantity = [(CurrencySymbol (toBuiltin h), name, quantity)]

-- | The certificate of a field, as the validator leaves it.
certificate :: Data -> TxInInfo
certificate = grammarIn (atScript grammarH) (token grammarH certName 1) . inlineD

-- | Reference inputs that are not the certificate the binding asks for, by what is wrong with them.
notCertificates :: Source -> Integer -> F -> [(String, TxInInfo)]
notCertificates s fi f =
  [ ("an in-progress certificate", certificate (inProgressD s fi f))
  , ("a certificate of another transaction", certificate (changed 1 (B zero32)))
  , ("a certificate of another field", certificate (changed 2 (I (fi + 1))))
  , ("a certificate of another commitment", certificate (changed 3 (B zero32)))
  , ("a certificate of another length", certificate (changed 4 (I (total f + 1))))
  , ("the token missing", grammarIn (atScript grammarH) [] complete)
  , ("the token doubled", grammarIn (atScript grammarH) (token grammarH certName 2) complete)
  , ("the token under another policy", grammarIn (atScript grammarH) (token otherH certName 1) complete)
  , ("the token under another name", grammarIn (atScript grammarH) (token grammarH (TokenName "MIDGARD_FIELD_GRAMMAR_CERU") 1) complete)
  , ("a datum by hash", grammarIn (atScript grammarH) (token grammarH certName 1) (OutputDatumHash (DatumHash (toBuiltin zero32))))
  , ("no datum", grammarIn (atScript grammarH) (token grammarH certName 1) NoOutputDatum)
  , ("the fields of a complete certificate under the in-progress constructor", certificate (retagged (completeD s fi f)))
  ]
  where
    complete = inlineD (completeD s fi f)
    changed n x = case completeD s fi f of
      Constr tag fields -> Constr tag (replaceAt n x fields)
      other -> other

-- | A datum under constructor 0, whatever its fields. Only a reference input can carry one: a probe's typed argument refuses it.
retagged :: Data -> Data
retagged = \case
  Constr _ fields -> Constr 0 fields
  other -> other

{- | The token away from the certificate script. S3 (@docs/cross-validator-facts.md@)
says no such UTxO exists, and on it the port drops Aiken's address check: the
port accepts these and the Aiken probe refuses them, so they are pinned on the
port alone and are in no compared set.
-}
elsewhere :: [(String, TxInInfo)]
elsewhere =
  [ ("the token at another script", grammarIn (atScript otherH) (token grammarH certName 1) complete)
  , ("the token at a key", grammarIn (PubKeyCredential (PubKeyHash (toBuiltin grammarH))) (token grammarH certName 1) complete)
  ]
  where
    complete = inlineD (completeD wide 2 many)

-- | @opened_certified_field@: the grammar certificate after the carriage's inputs.
certified :: String -> O -> (O -> TxInInfo) -> Integer -> Want -> RefCase
certified label o cert readAt w =
  let c = at label o [] w
   in RefCase label (c.args <> [I (toInteger (length c.refs)), B fpH, B grammarH, I readAt]) (c.refs <> [cert o]) w

completeOf :: O -> TxInInfo
completeOf o = certificate (completeD o.from o.fi o.f)

certifiedD :: F -> Integer -> Integer -> Data
certifiedD f fi readAt = Constr 0 [summaryD f fi (variable fi) (-1), I (count f), B (if readAt >= 0 then f.items !! fromInteger readAt else "")]

certifiedCases, certifiedTotalCases :: [RefCase]
certifiedCases =
  [certified label (std how s fi f) completeOf (lastOf f) (Returns (certifiedD f fi (lastOf f))) | (label, how, s, fi, f) <- doors]
    <> [certified ("forty items, item " <> show i) (std Inline wide 2 many) completeOf i (Returns (certifiedD many 2 i)) | i <- [0, 15, 16, 17, 31, 32, 39]]
    <> [certified ("forty certified items, item " <> show i) (std Certified large 6 big6) completeOf i (Returns (certifiedD big6 6 i)) | i <- [0, 15, 16, 31, 32, 39]]
    <> [certified label o (const cert) (-1) Fails | (label, cert) <- notCertificates wide 2 many]
    <> [ certified "the item past the count" o completeOf 40 Fails
       , certified "the index past the reference inputs" o completeOf (-1) Fails `withArgs` replaceAt 3 (I 1)
       , certified "a negative index" o completeOf (-1) Fails `withArgs` replaceAt 3 (I (-1))
       , certified "the index of the carriage's input" (std Raw small 2 f2) completeOf (-1) Fails `withArgs` replaceAt 3 (I 0)
       ]
    <> [certified label o' completeOf (-1) Fails | (label, o') <- refused]
  where
    o = std Inline wide 2 many
certifiedTotalCases =
  [certified label (std how s fi f) completeOf (-1) (Returns (I (total f))) | (label, how, s, fi, f) <- take 6 doors <> drop 18 doors]
    <> [certified (label <> ", with only the view read") (std Inline wide 2 many) (const cert) (-1) Fails | (label, cert) <- notCertificates wide 2 many]

-- | @opened_certified_field_item@ and its count: the item index, the route, the two policies.
routed :: String -> O -> Integer -> Maybe (O -> TxInInfo) -> Want -> RefCase
routed label o item route w =
  let c = at label o [] w
      some = Constr 0 [I (toInteger (length c.refs))]
      none = Constr 1 []
   in RefCase label (c.args <> [I item, maybe none (const some) route, B fpH, B grammarH]) (c.refs <> maybe [] (\cert -> [cert o]) route) w

routedItemCases, routedCountCases :: [RefCase]
routedItemCases =
  [routed (label <> ", read directly") (std how s fi f) r Nothing (Returns (B (f.items !! fromInteger r))) | (label, how, s, fi, f) <- doors, let r = lastOf f, r >= 0]
    <> [routed (label <> ", read through the certificate") (std how s fi f) r (Just completeOf) (Returns (B (f.items !! fromInteger r))) | (label, how, s, fi, f) <- doors, let r = lastOf f, r >= 0]
    <> [routed ("forty items through the certificate, item " <> show i) wideOpening i (Just completeOf) (Returns (B (many.items !! fromInteger i))) | i <- [0, 15, 16, 17, 31, 32, 39]]
    <> [routed ("through " <> label) wideOpening 0 (Just (const cert)) Fails | (label, cert) <- notCertificates wide 2 many]
    <> [ routed "directly, the item past the count" wideOpening 40 Nothing Fails
       , routed "through the certificate, the item past the count" wideOpening 40 (Just completeOf) Fails
       , routed "through the certificate, a negative item" wideOpening (-1) (Just completeOf) Fails
       , routed "directly, a negative item" wideOpening (-1) Nothing Fails
       , routed "directly, a miscounted variable-width field" (std Inline bad 2 trailing) 1 Nothing Fails
       , routed "through a certificate, a miscounted variable-width field" (std Inline bad 2 trailing) 1 (Just completeOf) (Returns (B (trailing.items !! 1)))
       ]
    <> [routed (label <> ", directly") o 0 Nothing Fails | (label, o) <- refused]
    <> [routed (label <> ", through the certificate") o 0 (Just completeOf) Fails | (label, o) <- refused]
  where
    wideOpening = std Inline wide 2 many
routedCountCases =
  [routed (label <> ", directly") (std how s fi f) 0 Nothing (if how == Certified && variable fi then Fails else Returns (I (count f))) | (label, how, s, fi, f) <- doors]
    <> [routed (label <> ", through the certificate") (std how s fi f) 0 (Just completeOf) (Returns (I (count f))) | (label, how, s, fi, f) <- doors]
    <> [routed ("through " <> label) (std Inline wide 2 many) 0 (Just (const cert)) Fails | (label, cert) <- notCertificates wide 2 many]
    <> [ routed "directly, a miscounted variable-width field" (std Inline bad 2 trailing) 0 Nothing Fails
       , routed "through a certificate, a miscounted variable-width field" (std Inline bad 2 trailing) 0 (Just completeOf) (Returns (I 3))
       ]
    <> [routed (label <> ", directly") o 0 Nothing Fails | (label, o) <- refused]

-- Handles -----------------------------------------------------------------------

-- | One anchor and two fields: a view of the first and a walk of the second.
handle :: String -> Side -> Side -> Source -> (Integer, Carry, F) -> (Integer, Carry, F) -> Want -> RefCase
handle label openingSide anchorSide s (i1, how1, g1) (i2, how2, g2) w =
  let (c1, refs1) = carry how1 s i1 g1
      (c2, refs2) = carry how2 s i2 g2
      compact = B (compactOf 0 0 s)
      openingD = case openingSide of
        Body -> Constr 0 [compact]
        Witness -> Constr 1 [compact, witnessD s]
      anchorD = case anchorSide of
        Body -> Constr 0 [B s.txId, I 0]
        Witness -> Constr 1 [B s.txId, B (witnessHash s), I 0]
   in RefCase label [openingD, anchorD, I i1, c1, I i2, c2, B fpH] (refs1 <> refs2) w

handleD :: Source -> (Integer, F) -> (Integer, F) -> Data
handleD s (i1, g1) (i2, g2) = Constr 0 [summaryD g1 i1 False (-1), openedD (summaryD g2 i2 False (-1)) (walkAt s i2 g2 0)]

handleCases :: [RefCase]
handleCases =
  [ handle "one_anchor_opens_two_body_fields_against_their_own_commitments" Body Body small (0, Inline, f0) (3, Raw, f3) (Returns (handleD small (0, f0) (3, f3)))
  , handle "one anchor opens two witness-set fields" Witness Witness small (7, Raw, f7) (6, Inline, f6) (Returns (handleD small (7, f7) (6, f6)))
  , handle "one anchor opens the same field twice" Body Body small (2, Inline, f2) (2, Inline, f2) (Returns (handleD small (2, f2) (2, f2)))
  , handle "one_anchor_still_opens_certified_carriage_on_a_body_field_second" Body Body large (2, Inline, big2) (3, Certified, big3) (Returns (handleD large (2, big2) (3, big3)))
  , handle "one_anchor_refuses_a_field_carried_with_another_fields_preimage" Body Body small (0, Inline, f0) (3, Inline, f4) Fails
  , handle "one_anchor_refuses_a_witness_field_on_a_body_handle" Body Body small (6, Inline, f6) (3, Inline, f3) Fails
  , handle "one_anchor_walk_refuses_a_witness_field_on_a_body_handle" Body Body small (0, Inline, f0) (6, Inline, f6) Fails
  , handle "one anchor refuses a body field on a witness handle" Witness Witness small (7, Inline, f7) (2, Inline, f2) Fails
  , handle "a body opening under a witness anchor" Body Witness small (0, Inline, f0) (3, Inline, f3) Fails
  , handle "a witness opening under a body anchor" Witness Body small (7, Inline, f7) (6, Inline, f6) Fails
  ]

-- | The opening of a handle alone, by source kind and validity code.
scalar :: String -> Side -> Integer -> Integer -> Integer -> Source -> Want -> ProbeCase
scalar label side kind anchorKind code anchored w =
  let compact = B (compactOf kind code small)
   in ProbeCase
        label
        ( case side of
            Body -> [Constr 0 [compact], Constr 0 [B anchored.txId, I anchorKind]]
            Witness -> [Constr 1 [compact, witnessD small], Constr 1 [B anchored.txId, B (witnessHash anchored), I anchorKind]]
        )
        w

versionCases, validityCases :: [ProbeCase]
versionCases =
  [ scalar "a normal source" Body 0 0 0 small (Returns (I 1))
  , scalar "a forced source" Body 1 1 0 small (Returns (I 1))
  , scalar "a witness opening" Witness 0 0 0 small (Returns (I 1))
  , scalar "the anchor of another transaction" Body 0 0 0 large Fails
  , scalar "the anchor of another witness set" Witness 0 0 0 forged Fails
  ]
validityCases =
  [ scalar "validity code 0" Body 0 0 0 small (Returns (I 0))
  , scalar "validity code 1" Witness 0 0 1 small (Returns (I 1))
  , scalar "validity code 2" Body 0 0 2 small Fails
  , scalar "a forced source has none" Body 1 1 0 small Fails
  ]

-- The doors of the field-access module --------------------------------------------

-- | A door over the verified compact structures: the source as data, its witness set, the field, the carriage, the policy.
door :: String -> Carry -> Source -> Integer -> F -> [Data] -> Want -> RefCase
door label how s fi f rest w = let (c, refs) = carry how s fi f in RefCase label ([verifiedD s (witnessHash s), witnessD s, I fi, c, B fpH] <> rest) refs w

-- | A door over a commitment: the tx-id, the field, the commitment, the carriage, the policy.
byCommitment :: String -> Carry -> Source -> Integer -> F -> [Data] -> Want -> RefCase
byCommitment label how s fi f rest w = let (c, refs) = carry how s fi f in RefCase label ([B s.txId, I fi, B (commitmentOf s fi), c, B fpH] <> rest) refs w

committedD :: Source -> Integer -> Data -> Data
committedD s fi view = Constr 0 [B (commitmentOf s fi), view]

byCases, wholeDoorCases, wholeByCases, materialisedCases, materialisedByCases, preimageByCases, committedDoorCases, fixedDoorCases :: [RefCase]
byCases =
  [ door (label <> (if resumable then ", resumable" else ", walked")) how s fi f [boolD resumable, I r] (Returns (committedD s fi (summaryD f fi (variable fi && (resumable || how == Certified)) r)))
  | (label, how, s, fi, f) <- doors
  , resumable <- [False, True]
  , let r = lastOf f
  ]
    <> [ door "a miscounted variable-width field, walked" Inline bad 2 trailing [boolD False, I (-1)] Fails
       , door "a miscounted variable-width field, resumable" Inline bad 2 trailing [boolD True, I 1] (Returns (committedD bad 2 (summaryD trailing 2 True 1)))
       , door "a variable-width field short of its count, walked" Inline (tx [(2, short2)]) 2 short2 [boolD False, I (-1)] Fails
       , door "field 9" Inline small 9 f8 [boolD False, I (-1)] Fails
       , door "the preimage of another field" Inline small 2 f8 [boolD True, I (-1)] Fails
       ]
  where
    -- A header of four items over three.
    short2 = F f2.items ("\x84" <> BS.drop 1 f2.bytes)
wholeDoorCases =
  [door label how s fi f [I r] (Returns (summaryD f fi False r)) | (label, how, s, fi, f) <- doors, let r = lastOf f]
    <> witnessSetCases (\f fi -> summaryD f fi False (-1)) [I (-1)]
    <> [ door "a miscounted variable-width field" Inline bad 2 trailing [I (-1)] Fails
       , door "a chunk of other bytes" Certified large 2 big2 [I (-1)] Fails `withRefs` replaceAt 1 (rawIn 0 (B (bs k 0)))
       , door "field 9" Inline small 9 f8 [I (-1)] Fails
       , door "field -1" Inline small (-1) f2 [I (-1)] Fails
       ]
wholeByCases =
  [byCommitment label how s fi f [I r] (Returns (summaryD f fi False r)) | (label, how, s, fi, f) <- doors, let r = lastOf f]
    <> [ byCommitment "field 9" Inline small 9 f8 [I (-1)] Fails
       , byCommitment "the commitment and preimage of field 4 as field 3" Inline small 4 f4 [I 0] (Returns (summaryD f4 3 False 0)) `withArgs` replaceAt 1 (I 3)
       , byCommitment "another commitment" Inline small 2 f2 [I (-1)] Fails `withArgs` replaceAt 2 (B zero32)
       , byCommitment "a miscounted variable-width field" Inline bad 2 trailing [I (-1)] Fails
       ]
materialisedCases =
  [door label how s fi f [I r] (Returns (committedD s fi (summaryD f fi (variable fi) r))) | (label, how, s, fi, f) <- doors, let r = lastOf f]
    <> witnessSetCases (\f fi -> committedD small fi (summaryD f fi (variable fi) (-1))) [I (-1)]
    <> [ door "a miscounted variable-width field" Inline bad 2 trailing [I 1] (Returns (committedD bad 2 (summaryD trailing 2 True 1)))
       , door "a chunk of other bytes" Certified large 2 big2 [I (-1)] Fails `withRefs` replaceAt 1 (rawIn 0 (B (bs k 0)))
       ]
materialisedByCases =
  [byCommitment label how s fi f [I r] (Returns (summaryD f fi (variable fi) r)) | (label, how, s, fi, f) <- doors, let r = lastOf f]
    <> [ byCommitment "field 9" Inline small 9 f8 [I (-1)] Fails
       , byCommitment "field -1" Inline small (-1) f2 [I (-1)] Fails
       ]
preimageByCases =
  [byCommitment label how s fi f [I (-1)] (Returns (B f.bytes)) | (label, how, s, fi, f) <- doors]
    <> [ byCommitment "field 99, inline: the index is not looked at" Inline small 2 f2 [I (-1)] (Returns (B f2.bytes)) `withArgs` replaceAt 1 (I 99)
       , byCommitment "field 99, certified: the certificate names another" Certified large 2 big2 [I (-1)] Fails `withArgs` replaceAt 1 (I 99)
       , byCommitment "another commitment" Raw small 2 f2 [I (-1)] Fails `withArgs` replaceAt 2 (B zero32)
       , byCommitment "bytes that are no envelope" Inline junk 2 (F [] "\xff\xfe") [I (-1)] (Returns (B "\xff\xfe"))
       ]
committedDoorCases =
  [door label how s fi f [I (-1)] (Returns (B f.bytes)) | (label, how, s, fi, f) <- doors]
    <> witnessSetCases (\f _ -> B f.bytes) [I (-1)]
    <> [ door "bytes that are no envelope" Inline junk 2 (F [] "\xff\xfe") [I (-1)] (Returns (B "\xff\xfe"))
       , door "field 9" Inline small 9 f8 [I (-1)] Fails
       , door "field -1" Inline small (-1) f2 [I (-1)] Fails
       , door "a certificate without the token" Certified large 3 big3 [I (-1)] Fails `withRefs` replaceAt 0 (certIn 0 (certDatum large 3))
       , door "three chunks under two indices" Certified large 5 big5 [I (-1)] Fails `withArgs` replaceAt 3 (certifiedC 0 [1, 2])
       ]
fixedDoorCases =
  [door label how s fi f [I r] (if variable fi then Fails else Returns (summaryD f fi False r)) | (label, how, s, fi, f) <- doors, let r = lastOf f]
    <> [ door "fixed_door_accepts_empty_fixed_fields" Inline (tx [(4, f5)]) 4 f5 [I (-1)] (Returns (summaryD f5 4 False (-1)))
       , door "fixed_door_refuses_committed_miscount" Inline (tx [(3, miscounted)]) 3 miscounted [I (-1)] Fails
       , door "a non-canonical wrapper opens" Inline (tx [(3, wrapped)]) 3 wrapped [I (-1)] (Returns (summaryD wrapped 3 False (-1)))
       , door "fixed_door_refuses_noncanonical_item_wrapper" Inline (tx [(3, wrapped)]) 3 wrapped [I 0] Fails
       , door "fixed_door_refuses_item_after_end" Inline small 3 f3 [I 24] Fails
       ]
  where
    miscounted = F f4.items ("\x82" <> BS.drop 1 f4.bytes)
    wrapped = F f4.items ("\x81\x00\x00" <> bs 28 0x44)

-- | What a door over the compact structures does with a witness set that is malformed or of another hash.
witnessSetCases :: (F -> Integer -> Data) -> [Data] -> [RefCase]
witnessSetCases result rest =
  [ door "a malformed witness set is not read for a body field" Inline short 2 f2 rest (Returns (result f2 2))
  , door "a malformed witness set fails a witness-set field" Inline short 8 f8 rest Fails
  , door "field 6 under a witness set of another hash" Inline small 6 f6 rest Fails `withArgs` replaceAt 0 (verifiedD small zero32)
  , door "field 5 under a witness set of another hash" Inline small 5 f5 rest (Returns (result f5 5)) `withArgs` replaceAt 0 (verifiedD small zero32)
  ]

-- Views as data -----------------------------------------------------------------

v2, v3, v3chunked, v3wrapped, v3length :: Data
v2 = wholeD f2.bytes 3 0
v3 = wholeD f3.bytes 24 30
v3chunked = chunkedD (split big3.bytes) (blake <$> split big3.bytes) 600 30
-- Item 6 under the head `59`, and under a length byte of 29.
v3wrapped = wholeD (alter (offsets f3 !! 6) 0x59 f3.bytes) 24 30
v3length = wholeD (alter (offsets f3 !! 6 + 1) 0x1d f3.bytes) 24 30

alter :: Integer -> Integer -> ByteString -> ByteString
alter n x b = BS.take (fromInteger n) b <> BS.singleton (fromInteger x) <> BS.drop (fromInteger n + 1) b

walkedCases, batchCases, encodedItemCases, fixedExtentCases, encodeHeaderCases, strideOfCases, encodePreimageCases :: [ProbeCase]
walkedCases =
  [ ProbeCase "a provisional view is settled" [provisionalD f2.bytes 3 0, I 2] (Returns (summaryD f2 2 False 2))
  , ProbeCase "an empty provisional view" [provisionalD f5.bytes 0 0, I (-1)] (Returns (summaryD f5 5 False (-1)))
  , ProbeCase "forty items" [provisionalD many.bytes 40 0, I 39] (Returns (summaryD many 2 False 39))
  , ProbeCase "a whole view is given back" [v2, I 0] (Returns (summaryD f2 2 False 0))
  , ProbeCase "a whole fixed view is given back" [v3, I 23] (Returns (summaryD f3 3 False 23))
  , ProbeCase "an item after the declared count" [provisionalD trailing.bytes 3 0, I (-1)] Fails
  , ProbeCase "a declared count short of the items" [provisionalD f2.bytes 2 0, I (-1)] Fails
  , ProbeCase "a declared count past the items" [provisionalD f2.bytes 4 0, I (-1)] Fails
  ]
batchCases =
  [ProbeCase ("a batch of " <> show n <> " from " <> show start) [v3, I start, I n] (Returns (itemsD f3 start n)) | (start, n) <- [(0, 1), (0, 24), (5, 3), (23, 1)]]
    <> [ProbeCase ("certified, a batch of " <> show n <> " from " <> show start) [v3chunked, I start, I n] (Returns (itemsD big3 start n)) | (start, n) <- [(0, 2), (504, 3), (598, 2)]]
    <> [ ProbeCase "address witnesses" [wholeD f7.bytes 2 103, I 0, I 2] (Returns (itemsD f7 0 2))
       , ProbeCase "no item" [v3, I 0, I 0] Fails
       , ProbeCase "a negative count" [v3, I 0, I (-1)] Fails
       , ProbeCase "a negative start" [v3, I (-1), I 1] Fails
       , ProbeCase "past the count" [v3, I 23, I 2] Fails
       , ProbeCase "a variable-width view" [v2, I 0, I 1] Fails
       , ProbeCase "a stride that wraps 8 bytes" [wholeD (fieldOf [bs 8 1, bs 8 2]) 2 10, I 0, I 1] Fails
       , ProbeCase "a wrapper under another head, in the batch" [v3wrapped, I 5, I 3] Fails
       , ProbeCase "a wrapper under another head, before the batch" [v3wrapped, I 7, I 2] (Returns (itemsD f3 7 2))
       , ProbeCase "a wrapper under another head, after the batch" [v3wrapped, I 0, I 6] (Returns (itemsD f3 0 6))
       , ProbeCase "a wrapper of another length, last of the batch" [v3length, I 4, I 3] Fails
       , ProbeCase "a chunk that is not its digest's, in the batch" [badChunk, I 0, I 1] Fails
       , ProbeCase "a chunk that is not its digest's, outside the batch" [badChunk, I 598, I 2] (Returns (itemsD big3 598 2))
       ]
  where
    itemsD f start n = List [B item | item <- take (fromInteger n) (drop (fromInteger start) f.items)]
    badChunk = chunkedD (split big3.bytes) (zero32 : drop 1 (blake <$> split big3.bytes)) 600 30
encodedItemCases =
  [ ProbeCase "the first item with its wrapper" [v3, I 0] (Returns (B (encItem (f3.items !! 0))))
  , ProbeCase "the last item with its wrapper" [v3, I 23] (Returns (B (encItem (f3.items !! 23))))
  , ProbeCase "certified, the last item" [v3chunked, I 599] (Returns (B (encItem (big3.items !! 599))))
  , ProbeCase "t235_encoded_item_observer_does_not_erase_bad_wrapper_bytes" [v3wrapped, I 6] (Returns (B ("\x59\x1c" <> f3.items !! 6)))
  , ProbeCase "t235_encoded_item_observer_still_refuses_out_of_domain_index" [v3, I 24] Fails
  , ProbeCase "a negative index" [v3, I (-1)] Fails
  , ProbeCase "a variable-width view" [v2, I 0] Fails
  , ProbeCase "a provisional view" [provisionalD f2.bytes 3 0, I 0] Fails
  ]
fixedExtentCases =
  [ProbeCase ("item " <> show i) [v3, I i] (Returns (List [I (fst (extentOf f3 i)), I 28])) | i <- [0, 6, 23]]
    <> [ ProbeCase "an address witness" [wholeD f7.bytes 2 103, I 1] (Returns (List [I (fst (extentOf f7 1)), I 101]))
       , ProbeCase "fixed_door_refuses_negative_item_index" [v3, I (-1)] Fails
       , ProbeCase "fixed_door_refuses_item_after_end" [v3, I 24] Fails
       , ProbeCase "a wrapper under another head" [v3wrapped, I 6] Fails
       , ProbeCase "a wrapper of another length" [v3length, I 6] Fails
       , ProbeCase "a variable-width view" [v2, I 0] Fails
       ]
encodeHeaderCases =
  [ProbeCase (show n) [I n] (Returns (B (arrayHeader (fromInteger n)))) | n <- [0, 23, 24, 255, 256, 65_535]]
    <> [ProbeCase "-1" [I (-1)] Fails, ProbeCase "65536" [I 65_536] Fails]
strideOfCases =
  [ProbeCase ("field " <> show fi) [I fi] (Returns (I (stride fi))) | fi <- [0 .. 8]]
    <> [ProbeCase "field 9" [I 9] Fails, ProbeCase "field -1" [I (-1)] Fails]
encodePreimageCases =
  [ ProbeCase "no item" [List []] (Returns (B "\x80"))
  , ProbeCase "items under every head" [List (B <$> sizes)] (Returns (B (fieldOf sizes)))
  , ProbeCase "forty items" [List (B <$> many.items)] (Returns (B many.bytes))
  , ProbeCase "three hundred items" [List (B <$> replicate 300 "\x01")] (Returns (B (fieldOf (replicate 300 "\x01"))))
  ]
  where
    sizes = [bs n 0x5a | n <- [0, 1, 23, 24, 255, 256, 1000]]

-- The certificate reader ----------------------------------------------------------

bindingD :: Source -> Integer -> F -> Data
bindingD s fi f = Constr 0 [B s.txId, I fi, B (commitmentOf s fi), I (total f)]

bindCases, extentCases, itemCases :: [ProbeCase]
bindCases =
  [ ProbeCase "a complete certificate" [completeD wide 2 many, bindingD wide 2 many] (Returns (I 40))
  , ProbeCase "a complete certificate of an empty field" [completeD small 5 f5, bindingD small 5 f5] (Returns (I 0))
  , ProbeCase "an in-progress certificate" [inProgressD wide 2 many, bindingD wide 2 many] Fails
  , ProbeCase "another transaction" [completeD wide 2 many, bindingD large 2 many] Fails
  , ProbeCase "another field" [completeD wide 2 many, bindingD wide 8 many] Fails
  , ProbeCase "another commitment" [completeD wide 2 many, Constr 0 [B wide.txId, I 2, B zero32, I (total many)]] Fails
  , ProbeCase "another length" [completeD wide 2 many, Constr 0 [B wide.txId, I 2, B (commitmentOf wide 2), I (total many - 1)]] Fails
  ]

-- | An item through a certificate bound in the probe: the view, the certificate, its binding, the index.
through :: String -> Data -> Data -> F -> Integer -> Want -> ProbeCase
through label view cert f i = ProbeCase label [view, cert, bindingD wide 2 f, I i]

extentCases = readsOf (\f i -> let (o, l) = extentOf f i in List [I o, I l])
itemCases = readsOf (\f i -> B (f.items !! fromInteger i))

readsOf :: (F -> Integer -> Data) -> [ProbeCase]
readsOf result =
  [through (label <> ", item " <> show i) view (completeD wide 2 f) f i (Returns (result f i)) | (label, view, f) <- views, i <- [0, 15, 16, 17, 31, 32, lastOf f], i <= lastOf f]
    <> [ through "a negative item" wholeMany (completeD wide 2 many) many (-1) Fails
       , through "the item past the count" wholeMany (completeD wide 2 many) many 40 Fails
       , through "a view of another length" (wholeD (many.bytes <> "\x40") 40 0) (completeD wide 2 many) many 0 Fails
       , through "an item the bytes hold and the certificate does not count" wholeMany (counting 39) many 39 Fails
       , through "the last item the certificate counts" wholeMany (counting 39) many 38 (Returns (result many 38))
       , through "a certificate short of waypoints, before the first gap" wholeMany shortOfWaypoints many 15 (Returns (result many 15))
       , through "a certificate short of waypoints, past it" wholeMany shortOfWaypoints many 16 Fails
       ]
  where
    wholeMany = wholeD many.bytes 40 0
    views =
      [ ("a whole view", wholeMany, many)
      , ("a provisional view", provisionalD many.bytes 40 0, many)
      , ("a chunked view", chunkedD (split big6.bytes) (blake <$> split big6.bytes) 40 0, big6)
      , ("a fixed-stride view", v3, f3)
      ]
    shortOfWaypoints = Constr 1 [B owner, B wide.txId, I 2, B (commitmentOf wide 2), I (total many), I 40, B (BS.take 2 (waypointsOf many))]
    counting n = Constr 1 [B owner, B wide.txId, I 2, B (commitmentOf wide 2), I (total many), I n, B (waypointsOf many)]

-- | @certified_field_grammar_at@: the index, the policy, the binding; the reference inputs are the case's.
found :: String -> Integer -> [TxInInfo] -> Want -> RefCase
found label index refs = RefCase label [I index, B grammarH, bindingD wide 2 many] refs

atCases :: [RefCase]
atCases =
  [ found "the certificate alone" 0 [complete] (Returns (I 40))
  , found "the certificate after two other inputs" 2 [rawIn 0 (B "\x80"), rawIn 1 (I 5), complete] (Returns (I 40))
  , found "the index of another input" 0 [rawIn 0 (B "\x80"), complete] Fails
  , found "the index past the inputs" 1 [complete] Fails
  , found "a negative index" (-1) [complete] Fails
  ]
    <> [found label 0 [cert] Fails | (label, cert) <- notCertificates wide 2 many]
  where
    complete = certificate (completeD wide 2 many)

-- Ports -------------------------------------------------------------------------

type Port = forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData)

int :: Term s PInteger -> Term s PData
int = pforgetData . pdata

listD :: Term s (PBuiltinList PData) -> Term s PData
listD xs = punsafeBuiltin PLC.ListData # xs

intsD :: [Term s PInteger] -> Term s PData
intsD = listD . foldr (\x rest -> pcons # int x # rest) (pcon PNil)

-- | A @NativeTxAnchorV1@ given as data. The port takes the anchor's half when a script is built: each half is a branch here.
panchorOf :: Term s PData -> (Anchor s -> Term s PData) -> Term s PData
panchorOf d k =
  pconstr d $ \tag fields ->
    pcaseInt tag [k (BodyAnchor (pbytes 0 fields) (pint 1 fields)), k (WitnessAnchor (pbytes 0 fields) (pbytes 1 fields) (pint 2 fields))]

-- | A @NativeTxOpeningV1@ given as data, likewise.
ptxOpeningOf :: Term s PData -> (TxOpening s -> Term s PData) -> Term s PData
ptxOpeningOf d k =
  pconstr d $ \tag fields ->
    pcaseInt tag [k (BodyTxOpening (pbytes 0 fields)), k (WitnessTxOpening (pbytes 0 fields) (pat 1 fields))]

ptally :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger
ptally state i item = state * 31 + (i + 1) * (plengthBS # item + 1) + pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 0 # 2 # item)

-- | An @Open@ probe: the opening, the anchor, the field index, the reference inputs, the policy, the read.
openPort :: (forall s. Term s PData -> Anchor s -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData) -> Port
openPort g = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor -> g (pat 0 a) anchor (pint 2 a) refs (pbytes 3 a) (pint 4 a)

viewPort, wholePort, walkPort, stridePort, foldPort, committedPort, grammarOpenPort, witnessGrammarPort :: Port
viewPort = openPort $ \o an fi refs policy r -> popenedFieldView o an fi refs policy $ \view -> psummary view r
wholePort = openPort $ \o an fi refs policy r -> popenedWholeFieldView o an fi refs policy $ \view -> psummary view r
walkPort = openPort $ \o an fi refs policy r ->
  popenedFieldWalk o an fi refs policy $ \view wc -> pconstrOf 0 [psummary view r, pbytesD (pencodeFieldWalkCheckpoint wc)]
stridePort = openPort $ \o an fi refs policy _ -> popenedFieldWalk o an fi refs policy $ \view _ -> int view.fvStride
foldPort = openPort $ \o an fi refs policy _ ->
  popenedFieldWalk o an fi refs policy $ \view wc -> pfoldOpenedField (view, wc) 7 ptally int
committedPort = openPort $ \o an fi refs policy _ -> pbytesD (popenedCommittedPreimage o an fi refs policy)
grammarOpenPort = openPort $ \o an fi refs policy r ->
  popenedFieldGrammarCertification o an fi refs policy $ \view gc -> pconstrOf 0 [psummary view r, pbytesD (pencodeFieldGrammarCheckpoint gc)]
-- `opened_witness_field_grammar_certification` is the opening under a witness anchor, and nothing under a body anchor.
witnessGrammarPort = openPort $ \o an fi refs policy r -> case an of
  BodyAnchor {} -> perror
  WitnessAnchor {} ->
    popenedFieldGrammarCertification o an fi refs policy $ \view gc -> pconstrOf 0 [psummary view r, pbytesD (pencodeFieldGrammarCheckpoint gc)]

-- | A @Resume@ probe: the opening, the anchor, the field index, the digest, the checkpoint, the policy, the read.
walkResumePort, grammarResumePort, walkFromGrammarPort, bodyResumePort :: Port
walkResumePort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor ->
  presumeOpenedFieldWalk (pat 0 a) anchor (pint 2 a) (pbytes 3 a) (pbytes 4 a) refs (pbytes 5 a) $ \view wc ->
    pconstrOf 0 [psummary view (pint 6 a), pbytesD (pencodeFieldWalkCheckpoint wc)]
grammarResumePort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor ->
  presumeOpenedFieldGrammarCertification (pat 0 a) anchor (pint 2 a) (pbytes 3 a) (pbytes 4 a) refs (pbytes 5 a) $ \view gc ->
    pconstrOf 0 [psummary view (pint 6 a), pbytesD (pencodeFieldGrammarCheckpoint gc)]
walkFromGrammarPort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor ->
  popenedCertifiedFieldWalkFromGrammar (pat 0 a) anchor (pint 2 a) (pbytes 3 a) (pbytes 4 a) refs (pbytes 5 a) $ \view wc ->
    pconstrOf 0 [psummary view (pint 6 a), pbytesD (pencodeFieldWalkCheckpoint wc)]
bodyResumePort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor ->
  presumeOpenedBodyFieldWalk (pat 0 a) anchor (pbytes 2 a) (pbytes 3 a) refs (pbytes 4 a) $ \view wc ->
    pconstrOf 0 [psummary view (pint 5 a), pbytesD (pencodeFieldWalkCheckpoint wc)]

-- | The opening, the anchor, the field index, the certificate's index, the two policies, the read.
certifiedPort, certifiedTotalPort, routedItemPort, routedCountPort, handlePort :: Port
certifiedPort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor ->
  popenedCertifiedField (pat 0 a) anchor (pint 2 a) (pint 3 a) refs (pbytes 4 a) (pbytes 5 a) $ \view grammar ->
    plet (pint 6 a) $ \r ->
      pconstrOf 0 [psummary view (-1), int (pcertifiedFieldItemCount grammar), pbytesD (pif (0 #<= r) (pcertifiedFieldItemAt view grammar r) (pconstant ""))]
-- Reads only the view's length.
certifiedTotalPort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor ->
  popenedCertifiedField (pat 0 a) anchor (pint 2 a) (pint 3 a) refs (pbytes 4 a) (pbytes 5 a) $ \view _ -> int view.fvTotal
routedItemPort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor ->
  pbytesD (popenedCertifiedFieldItem (pat 0 a) anchor (pint 2 a) (pint 3 a) (pat 4 a) refs (pbytes 5 a) (pbytes 6 a))
routedCountPort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor ->
  int (popenedCertifiedFieldItemCount (pat 0 a) anchor (pint 2 a) (pat 4 a) refs (pbytes 5 a) (pbytes 6 a))
handlePort = plam $ \a refs -> panchorOf (pat 1 a) $ \anchor -> ptxOpeningOf (pat 0 a) $ \opening ->
  panchoredNativeTx opening anchor $ \handle ->
    panchoredFieldView handle (pint 2 a) (pat 3 a) refs (pbytes 6 a) $ \first ->
      panchoredFieldWalk handle (pint 4 a) (pat 5 a) refs (pbytes 6 a) $ \second wc ->
        pconstrOf 0 [psummary first (-1), pconstrOf 0 [psummary second (-1), pbytesD (pencodeFieldWalkCheckpoint wc)]]

versionPort, validityPort :: Term s (PBuiltinList PData :--> PData)
versionPort = plam $ \a -> panchorOf (pat 1 a) $ \anchor -> ptxOpeningOf (pat 0 a) $ \opening ->
  panchoredNativeTx opening anchor $ \_ -> int (pconstant anchoredNativeTxVersion)
validityPort = plam $ \a -> panchorOf (pat 1 a) $ \anchor -> ptxOpeningOf (pat 0 a) $ \opening ->
  panchoredNativeTx opening anchor $ \handle -> int (punanchoredValidityCodeOf handle)

-- | A source given as data with its witness set, for a materialising door.
psourceOf :: Term s (PBuiltinList PData) -> (Doors.Source s -> Term s PData) -> Term s PData
psourceOf a k = pverifiedOf (pat 0 a) $ \verified -> k (Compact verified (Just (pat 1 a)))

byPort, committedDoorPort, preimageByPort :: Port
byPort = plam $ \a refs ->
  pverifiedOf (pat 0 a) $ \verified ->
    pwitnessSetOf (pat 1 a) $ \ws ->
      pfieldViewBy AnyField (pconstr (pat 5 a) (\tag _ -> tag #== 1)) verified ws (pint 2 a) (pat 3 a) refs (pbytes 4 a) $ \commitment view ->
        pconstrOf 0 [pbytesD commitment, psummary view (pint 6 a)]
committedDoorPort = plam $ \a refs -> psourceOf a $ \s -> pbytesD (pmaterialisedFieldPreimage s (pint 2 a) (pat 3 a) refs (pbytes 4 a))
preimageByPort = plam $ \a refs ->
  pbytesD (pmaterialisedFieldPreimage (Commitment (pbytes 0 a) (pbytes 2 a)) (pint 1 a) (pat 3 a) refs (pbytes 4 a))

-- | A materialising door over the compact structures, with or without its commitment in the result.
compactPort :: Envelope -> Bool -> Port
compactPort envelope withCommitment = plam $ \a refs -> psourceOf a $ \s ->
  pmaterialisedFieldView envelope s (pint 2 a) (pat 3 a) refs (pbytes 4 a) $ \commitment view ->
    if withCommitment then pconstrOf 0 [pbytesD commitment, psummary view (pint 5 a)] else psummary view (pint 5 a)

-- | A materialising door over a commitment.
commitmentPort :: Envelope -> Port
commitmentPort envelope = plam $ \a refs ->
  pmaterialisedFieldView envelope (Commitment (pbytes 0 a) (pbytes 2 a)) (pint 1 a) (pat 3 a) refs (pbytes 4 a) $ \_ view -> psummary view (pint 5 a)

walkedPort, batchPort, encodedItemPort, fixedExtentPort, encodeHeaderPort, strideOfPort, encodePreimagePort :: Term s (PBuiltinList PData :--> PData)
walkedPort = plam $ \a -> pviewOf (pat 0 a) $ \view -> pwalkedFieldView view $ \walked -> psummary walked (pint 1 a)
batchPort = plam $ \a -> pviewOf (pat 0 a) $ \view -> listD (pfixedStrideItemBatch view (pint 1 a) (pint 2 a))
encodedItemPort = plam $ \a -> pviewOf (pat 0 a) $ \view -> pbytesD (pfieldFixedEncodedItemAt view (pint 1 a))
-- `field_fixed_item_extent` is the general extent on a fixed-stride view.
fixedExtentPort = plam $ \a -> pviewOf (pat 0 a) $ \view -> pguard (0 #< view.fvStride) $ pfieldItemExtent view (pint 1 a) $ \o l -> intsD [o, l]
encodeHeaderPort = plam $ \a -> pbytesD (pencodeFieldArrayHeader # pint 0 a)
strideOfPort = plam $ \a -> int (pfieldStride (pint 0 a))
encodePreimagePort = plam $ \a -> pbytesD (pencodeFieldPreimage # pitems 0 a)

-- | A binding given as data: the tx-id, the field index, the field hash and the total length.
pbound :: Term s PData -> Term s PData -> (CertifiedFieldGrammar s -> Term s PData) -> Term s PData
pbound cert binding k =
  plet (pconstrFields binding) $ \fields -> pbindCertifiedFieldGrammar cert (pbytes 0 fields) (pint 1 fields) (pbytes 2 fields) (pint 3 fields) k

bindPort, extentPort, itemPort :: Term s (PBuiltinList PData :--> PData)
bindPort = plam $ \a -> pbound (pat 0 a) (pat 1 a) $ \grammar -> int (pcertifiedFieldItemCount grammar)
extentPort = plam $ \a -> pviewOf (pat 0 a) $ \view -> pbound (pat 1 a) (pat 2 a) $ \grammar ->
  pcertifiedFieldItemExtent view grammar (pint 3 a) $ \o l -> intsD [o, l]
itemPort = plam $ \a -> pviewOf (pat 0 a) $ \view -> pbound (pat 1 a) (pat 2 a) $ \grammar ->
  pbytesD (pcertifiedFieldItemAt view grammar (pint 3 a))

atPort :: Port
atPort = plam $ \a refs ->
  plet (pconstrFields (pat 2 a)) $ \fields ->
    pcertifiedFieldGrammarAt refs (pint 0 a) (pbytes 1 a) (pbytes 0 fields) (pint 1 fields) (pbytes 2 fields) (pint 3 fields) $ \grammar ->
      int (pcertifiedFieldItemCount grammar)

-- Sizes -------------------------------------------------------------------------

{- | Each function compiled alone, for one half of the field table: a script
takes its anchor's half when it is built. The probes' own ports hold both
halves and the adapters, so their sizes say nothing of a script's.
-}
sizes :: TestTree
sizes =
  testCaseInfo "sizes of the functions alone, in bytes" . pure . unlines $
    [printf "%-64s %6d" label (SBS.length (serialiseScript script)) | (label, script) <- entries]
  where
    seen :: FieldView s -> Term s PData
    seen view = int (view.fvTotal + view.fvDeclared)
    halves :: String -> (forall s. Anchor s -> Term s PData -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PData) -> [(String, Script)]
    halves label g =
      [ (label <> ", body anchor", compiled $ plam $ \t kind o fi refs policy -> g (BodyAnchor t kind) o fi refs policy)
      , (label <> ", witness anchor", compiled $ plam $ \t h kind o fi refs policy -> g (WitnessAnchor t h kind) o fi refs policy)
      ]
    resumes :: String -> (forall s. Anchor s -> Term s PData -> Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PData) -> [(String, Script)]
    resumes label g =
      [ (label <> ", body anchor", compiled $ plam $ \t kind o fi committed cp refs policy -> g (BodyAnchor t kind) o fi committed cp refs policy)
      , (label <> ", witness anchor", compiled $ plam $ \t h kind o fi committed cp refs policy -> g (WitnessAnchor t h kind) o fi committed cp refs policy)
      ]
    entries :: [(String, Script)]
    entries =
      concat
        [ halves "anchored_native_tx alone (the compact decode and the tx-id)" (\an o _ _ _ -> pfieldOpening an o $ \opening _ -> panchoredNativeTx opening an $ \_ -> int 0)
        , halves "opened_field_view" (\an o fi refs policy -> popenedFieldView o an fi refs policy seen)
        , halves "opened_field_walk" (\an o fi refs policy -> popenedFieldWalk o an fi refs policy $ \_ wc -> int wc.wcItemCount)
        , halves "fold_opened_field" (\an o fi refs policy -> popenedFieldWalk o an fi refs policy $ \view wc -> pfoldOpenedField (view, wc) 7 ptally int)
        , halves "opened_whole_field_view" (\an o fi refs policy -> popenedWholeFieldView o an fi refs policy seen)
        , halves "opened_committed_preimage" (\an o fi refs policy -> pbytesD (popenedCommittedPreimage o an fi refs policy))
        , halves "opened_field_grammar_certification" (\an o fi refs policy -> popenedFieldGrammarCertification o an fi refs policy $ \_ gc -> int gc.gcDeclared)
        , resumes "resume_opened_field_walk" (\an o fi committed cp refs policy -> presumeOpenedFieldWalk o an fi committed cp refs policy $ \_ wc -> int wc.wcNext)
        , resumes "resume_opened_field_grammar_certification" (\an o fi committed cp refs policy -> presumeOpenedFieldGrammarCertification o an fi committed cp refs policy $ \_ gc -> int gc.gcNext)
        , resumes "opened_certified_field_walk_from_grammar" (\an o fi committed cp refs policy -> popenedCertifiedFieldWalkFromGrammar o an fi committed cp refs policy $ \_ wc -> int wc.wcItemCount)
        , halves "opened_certified_field" (\an o fi refs policy -> popenedCertifiedField o an fi 0 refs policy policy $ \view grammar -> int (view.fvTotal + pcertifiedFieldItemCount grammar))
        , halves "opened_certified_field_item" (\an o fi refs policy -> pbytesD (popenedCertifiedFieldItem o an fi 0 (pat 0 refs) refs policy policy))
        , halves "opened_certified_field_item_count" (\an o fi refs policy -> int (popenedCertifiedFieldItemCount o an fi (pat 0 refs) refs policy policy))
        ,
          [ ("certified_field_grammar_at", compiled $ plam $ \refs i policy t fi h total -> pcertifiedFieldGrammarAt refs i policy t fi h total $ \grammar -> int (pcertifiedFieldItemCount grammar))
          , ("the view adapter alone", compiled $ plam $ \view -> pviewOf view seen)
          , ( "certified_field_item_at, with the view adapter and the binding"
            , compiled $ plam $ \view cert t fi h total i -> pviewOf view $ \v -> pbindCertifiedFieldGrammar cert t fi h total $ \grammar -> pbytesD (pcertifiedFieldItemAt v grammar i)
            )
          , ("fixed_stride_item_batch, with the view adapter", compiled $ plam $ \view start n -> pviewOf view $ \v -> listD (pfixedStrideItemBatch v start n))
          , ("authenticated_whole_field_view_by_commitment", compiled $ plam $ \t fi h c refs policy -> pmaterialisedFieldView EnvelopeWalked (Commitment t h) fi c refs policy $ \_ view -> seen view)
          , ("authenticated_materialised_resumable_field_view_by_commitment", compiled $ plam $ \t fi h c refs policy -> pmaterialisedFieldView EnvelopeProvisional (Commitment t h) fi c refs policy $ \_ view -> seen view)
          , ("authenticated_materialised_field_preimage_by_commitment", compiled $ plam $ \t fi h c refs policy -> pbytesD (pmaterialisedFieldPreimage (Commitment t h) fi c refs policy))
          , ("encode_field_preimage", compiled $ plam $ \items -> pbytesD (pencodeFieldPreimage # items))
          ]
        ]

-- | A port's result on arguments, evaluated on its own; nothing when it fails.
portAlone :: Script -> [Data] -> Maybe Data
portAlone script arguments = case evalScript (applyArguments script arguments) of
  (Right (Script (UPLC.Program _ _ (UPLC.Constant _ (PLC.Some (PLC.ValueOf PLC.DefaultUniData result))))), _, _) -> Just result
  _ -> Nothing

-- The suite ---------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "field opening, the rest of the field doors and the grammar certificate reader"
    [ sizes
    , testCase "empty_field_commitment_matches_the_producer" $ emptyFieldCommitment @?= blake "\x80"
    , testGroup
        "ProvenRedundant S3: the port alone accepts the token away from the script"
        [ testCase label $ portAlone (compiled (plam $ \a refs -> atPort # (pasList # a) # (pasList # refs))) [List [I 0, B grammarH, bindingD wide 2 many], List [toData cert]] @?= Just (I 40)
        | (label, cert) <- elsewhere
        ]
    , testGroup
        "field_grammar_certificate_v1"
        [ reader "bind_certified_field_grammar" bindPort bindCases
        , readerWith "certified_field_grammar_at" atPort atCases
        , reader "certified_field_item_extent" extentPort extentCases
        , reader "certified_field_item_at" itemPort itemCases
        ]
    , testGroup
        "native_tx_field_access_v1"
        [ doorWith "authenticated_field_view_with_commitment_by" byPort byCases
        , doorWith "authenticated_whole_field_view" (compactPort EnvelopeWalked False) wholeDoorCases
        , doorWith "authenticated_whole_field_view_by_commitment" (commitmentPort EnvelopeWalked) wholeByCases
        , doorWith "authenticated_materialised_resumable_field_view_with_commitment" (compactPort EnvelopeProvisional True) materialisedCases
        , doorWith "authenticated_materialised_resumable_field_view_by_commitment" (commitmentPort EnvelopeProvisional) materialisedByCases
        , doorWith "authenticated_materialised_field_preimage_by_commitment" preimageByPort preimageByCases
        , doorWith "authenticated_committed_preimage" committedDoorPort committedDoorCases
        , doorWith "authenticated_whole_fixed_field_view" (compactPort EnvelopeFixed False) fixedDoorCases
        , access "walked_field_view" walkedPort walkedCases
        , access "fixed_stride_item_batch" batchPort batchCases
        , access "field_fixed_encoded_item_at" encodedItemPort encodedItemCases
        , access "field_fixed_item_extent" fixedExtentPort fixedExtentCases
        , access "encode_field_array_header" encodeHeaderPort encodeHeaderCases
        , access "field_stride" strideOfPort strideOfCases
        , access "encode_field_preimage" encodePreimagePort encodePreimageCases
        ]
    , testGroup
        "field_opening_v1"
        [ openingWith "opened_field_view" viewPort viewCases
        , openingWith "opened_whole_field_view" wholePort wholeCases
        , openingWith "opened_field_walk" walkPort walkCases
        , openingWith "opened_field_walk_stride" stridePort strideCases
        , openingWith "fold_opened_field" foldPort foldCases
        , openingWith "opened_committed_preimage" committedPort committedCases
        , openingWith "opened_field_grammar_certification" grammarOpenPort grammarOpenCases
        , openingWith "opened_witness_field_grammar_certification" witnessGrammarPort witnessGrammarCases
        , openingWith "resume_opened_field_walk" walkResumePort walkResumeCases
        , openingWith "resume_opened_body_field_walk" bodyResumePort bodyResumeCases
        , openingWith "resume_opened_field_grammar_certification" grammarResumePort grammarResumeCases
        , openingWith "opened_certified_field_walk_from_grammar" walkFromGrammarPort walkFromGrammarCases
        , openingWith "opened_certified_field" certifiedPort certifiedCases
        , openingWith "opened_certified_field_total" certifiedTotalPort certifiedTotalCases
        , openingWith "opened_certified_field_item" routedItemPort routedItemCases
        , openingWith "opened_certified_field_item_count" routedCountPort routedCountCases
        , openingWith "anchored_fields" handlePort handleCases
        , handleOf "anchored_native_tx_version" versionPort versionCases
        , handleOf "unanchored_validity_code_of" validityPort validityCases
        ]
    ]
  where
    title :: Text -> Text -> Text
    title file function = file <> "." <> function <> ".mint"
    reader function = probe ledger (title "field_grammar_certificate_v1" function)
    readerWith function = probeWithInputs ledger (title "field_grammar_certificate_v1" function)
    access function = probe ledger (title "native_tx_field_access_v1_doors" function)
    doorWith function = probeWithInputs ledger (title "native_tx_field_access_v1_doors" function)
    handleOf function = probe ledger (title "field_opening_v1" function)
    openingWith function = probeWithInputs ledger (title "field_opening_v1" function)
