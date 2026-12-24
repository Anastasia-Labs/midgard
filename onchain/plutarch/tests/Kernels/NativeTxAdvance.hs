{- | "Midgard.Lib.NativeTx.MachineWalk.Advance" against §10.4 and §10.5 of
@native_tx_machine_walk_v1@, through the probes of
@native_tx_machine_walk_v1_advance.ak@.

A checkpoint is opaque in Aiken, so each walk case takes its position through
a committed resume in both builds and compares the advanced position as its
wire form.

Expected values come from a model in this file, which parses the §5.1 heads of
a field's raw bytes and follows the Aiken text of each function (so it also
says what a malformed field does), and from the vectors of
@native-tx-machine-walk-v1.test.ak@, built here by the §5.1 encoder.
-}
module Kernels.NativeTxAdvance (tests) where

import Control.Monad (guard)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.List (nub)
import Data.Text (Text)
import Kernels.NativeTxSupport
import Kernels.ProbeInputs (RefCase (..), probeWithInputs)
import Midgard.Lib.Data (pat, pconstrFields, pconstrOf, pevaluated, pnonEmpty)
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance
import Midgard.Lib.NativeTx.MachineWalk.Opening
import Midgard.Scripts (compiled)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude
import Plutarch.Script (Script, serialiseScript)
import PlutusLedgerApi.V3 (CurrencySymbol (CurrencySymbol), Data (B, Constr, I), ScriptPurpose (Minting), TokenName (TokenName), TxInInfo)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCaseInfo)
import Testing.Differential (Case (..), Expect (AikenDefect), Ledger, differential)
import Testing.Probe (ProbeCase (..), Want (..), probe)
import Testing.Tx (Tx (..), emptyTx, mintingContext)
import Text.Printf (printf)

-- The model ---------------------------------------------------------------------

data Carry = Inline | Raw | Certified

-- | A field of a transaction as it is carried, and the tier-3 chunk whose bytes are not the certified ones.
data Walked = Walked
  { field :: Integer
  , raw :: ByteString
  , carry :: Carry
  , bad :: Maybe Integer
  }

-- | A walk's next index and offset.
data Pos = Pos {next :: Integer, offset :: Integer}
  deriving stock (Show)

size :: ByteString -> Integer
size = toInteger . BS.length

byte :: ByteString -> Integer -> Integer
byte b i = toInteger (BS.index b (fromInteger i))

strideOf :: Walked -> Integer
strideOf w = [40, 40, 0, 30, 30, 0, 0, 103, 0] !! fromInteger w.field

total :: Walked -> Integer
total w = size w.raw

-- | The §5.1 array header's width and count (every field here has a minimal one).
header :: Walked -> (Integer, Integer)
header w = case byte w.raw 0 of
  t
    | t < 0x98 -> (1, t - 0x80)
    | t == 0x98 -> (2, byte w.raw 1)
    | otherwise -> (3, byte w.raw 1 * 256 + byte w.raw 2)

count :: Walked -> Integer
count = snd . header

-- | Whether the view reads a range: inside the bytes, and under tier 3 in chunks that hash to their digests.
readable :: Walked -> Integer -> Integer -> Bool
readable w o l =
  o >= 0 && l >= 0 && o + l <= total w && (l == 0 || all ((/= w.bad) . Just) [o `div` chunk .. (o + l - 1) `div` chunk])
  where
    chunk = toInteger k

-- | @field_item_header_at@: the payload offset and length of a minimal §5.1 head.
headAt :: Walked -> Integer -> Maybe (Integer, Integer)
headAt w o
  | not (readable w o 1) = Nothing
  | 0x40 <= t && t <= 0x57 = Just (o + 1, t - 0x40)
  | t == 0x58 && readable w (o + 1) 1 && byte w.raw (o + 1) >= 24 = Just (o + 2, byte w.raw (o + 1))
  | t == 0x59 && readable w (o + 1) 2 && two >= 256 = Just (o + 3, two)
  | otherwise = Nothing
  where
    t = byte w.raw o
    two = byte w.raw (o + 1) * 256 + byte w.raw (o + 2)

-- | @walk_next_extent@.
extentM :: Walked -> Pos -> Maybe ((Integer, Integer), Pos)
extentM w p = do
  (payload, l) <- headAt w p.offset
  guard (strideOf w == 0 || l == strideOf w - 2)
  let end = payload + l
  guard (end <= total w)
  guard (p.next + 1 < count w || end == total w)
  pure ((payload, l), Pos (p.next + 1) end)

-- | @walk_next@.
nextM :: Walked -> Pos -> Maybe (ByteString, Pos)
nextM w p = do
  ((payload, l), q) <- extentM w p
  guard (readable w payload l)
  pure (BS.take (fromInteger l) (BS.drop (fromInteger payload) w.raw), q)

-- | @walk_fold@.
foldM :: Walked -> Pos -> Integer -> Integer -> (Integer -> Integer -> ByteString -> Integer) -> Maybe (Integer, Pos)
foldM w start budget initial f = guard (budget >= 0) >> go start budget initial
  where
    go p left state
      | left == 0 || p.next == count w = Just (state, p)
      | otherwise = nextM w p >>= \(item, q) -> go q (left - 1) (f state p.next item)

-- | @walk_skip@.
skipM :: Walked -> Pos -> Integer -> Maybe Pos
skipM w p n = do
  guard (n >= 0 && p.next + n <= count w)
  if strideOf w > 0
    then pure (Pos (p.next + n) (fst (header w) + strideOf w * (p.next + n)))
    else go p n
  where
    go q left = if left <= 0 then Just q else nextM w q >>= \(_, r) -> go r (left - 1)

-- | The probes' step: every item, its index and the order.
tally :: Integer -> Integer -> ByteString -> Integer
tally state i item = state * 31 + (i + 1) * (size item + 1) + BS.foldl' (\n b -> n * 256 + toInteger b) 0 (BS.take 2 item)

-- | What a resumable door and @checkpoint_is_bound_to_view@ accept: the positions a case may start from.
resumable :: Walked -> Pos -> Bool
resumable w p =
  total w <= 32_768
    && (case w.carry of Certified -> total w > toInteger k; _ -> True)
    && (if s > 0 then h + s * n == total w else h + n <= total w && (case w.carry of Certified -> readable w 0 3; _ -> True))
    && 0 <= p.next
    && p.next <= n
    && h <= p.offset
    && if p.next == n
      then p.offset == total w
      else
        if s > 0
          then p.offset == h + s * p.next
          else maybe False (\(payload, l) -> payload + l <= total w) (headAt w p.offset)
  where
    (h, n) = header w
    s = strideOf w

-- Arguments ---------------------------------------------------------------------

src :: Walked -> Source
src w = source [(w.field, w.raw)]

txOf :: Walked -> ByteString
txOf = txIdOf . src

wire :: Walked -> Pos -> ByteString
wire w p = walkCheckpoint (txOf w) w.field (total w) (count w) p.next p.offset

-- | The carriage and the reference inputs: under tier 3 the certificate, then the chunks.
carried :: Walked -> (Data, [TxInInfo])
carried w = case w.carry of
  Inline -> (inlineC w.raw, [])
  Raw -> (rawC 0, [rawIn 0 (B w.raw)])
  Certified ->
    let chunks = split w.raw
     in ( certifiedC 0 [1 .. toInteger (length chunks)]
        , certIn 1 (certDatum (src w) w.field) : [rawIn i (B (if Just i == w.bad then BS.map (xor 0xff) c else c)) | (i, c) <- zip [0 ..] chunks]
        )

-- | The probes' @At@: the source, how the position is taken, the committed digest, the checkpoint and the carriage.
atArg :: Walked -> Integer -> ByteString -> ByteString -> (Data, [TxInInfo])
atArg w how committed checkpoint =
  let (c, refs) = carried w
      s = src w
   in (Constr 0 [verifiedD s (witnessHash s), witnessD s, I how, B committed, B checkpoint, c, B fpH], refs)

-- | A position taken by @resume_field_walk_from_commitment@.
resumed :: String -> Walked -> Pos -> (Data, [TxInInfo])
resumed label w p
  | resumable w p = atArg w 0 (walkDigest (wire w p)) (wire w p)
  | otherwise = error (label <> ": no resume gives " <> show p)

-- Fields ------------------------------------------------------------------------

inline, rawField, certified :: Integer -> ByteString -> Walked
inline fi b = Walked fi b Inline Nothing
rawField fi b = Walked fi b Raw Nothing
certified fi b = Walked fi b Certified Nothing

inputItem :: ByteString -> Integer -> ByteString
inputItem t n = "\x82\x58\x20" <> t <> "\x19" <> be 2 n

-- | The wrapper offset of every item of a well-formed field, the total last.
offsets :: [ByteString] -> [Integer]
offsets items = scanl (+) (size (arrayHeader (length items))) (size . encItem <$> items)

-- | The position at item @n@ of a well-formed field.
atItem :: [ByteString] -> Integer -> Pos
atItem items n = Pos n (offsets items !! fromInteger n)

variableItems, inputs3, hashes24, witnesses2, bigVariable, bigPayload, bigHashes, bigWitnesses :: [ByteString]
variableItems = [bs 5 0x01, bs 24 0x02, bs 300 0x03, "", bs 23 0x05, bs 255 0x06, bs 256 0x07]
inputs3 = [inputItem (bs 32 (fromInteger n)) n | n <- [0, 23, 65_535]]
hashes24 = [bs 28 (fromIntegral n) | n <- [1 .. 24 :: Int]]
witnesses2 = [bs 101 0x77, bs 101 0x78]
-- The three-byte head of item 15 starts on the last byte of chunk 0.
bigVariable = bs 1101 0x10 : [bs 1000 (fromIntegral n) | n <- [1 .. 19 :: Int]]
-- The head of item 15 is in chunk 0 and its payload runs into chunk 1.
bigPayload = [bs 1000 (fromIntegral n) | n <- [1 .. 20 :: Int]]
-- Item 504 has its wrapper in chunk 0 and its payload across the boundary.
bigHashes = [bs 28 (fromIntegral (n `mod` 251)) | n <- [1 .. 600 :: Int]]
bigWitnesses = [bs 101 (fromIntegral n) | n <- [1 .. 200 :: Int]]

-- | @script_item@ and @walk_preimage@ of the Aiken tests: field 6, twenty items of 6 to 12 bytes.
scriptItem :: Integer -> ByteString
scriptItem i = "\x82\x03" <> encItem (bs (4 + fromInteger (i `mod` 7)) 0x44)

scriptItems :: [ByteString]
scriptItems = scriptItem <$> [0 .. 19]

-- | @miswrapped_stride_preimage@: two 40-byte slots of field 0, the first under the given head.
miswrapped :: ByteString -> ByteString
miswrapped h = "\x82" <> h <> BS.take (40 - BS.length h) (bs 64 0x44) <> "\x58\x26" <> inputItem (bs 32 0x44) 0

-- | The largest field: 32,765 empty items in 32,768 bytes.
largest :: ByteString
largest = "\x99\x7f\xfd" <> bs 32_765 0x40

-- | Where each case starts: a label, the field and a position a resume gives.
starts :: [(String, Walked, Pos)]
starts =
  [("variable field 2, item " <> show n, inline 2 (fieldOf variableItems), atItem variableItems n) | n <- [0 .. 7]]
    <> [("raw field 8, item " <> show n, rawField 8 (fieldOf [bs 40 0x08, "\x09"]), atItem [bs 40 0x08, "\x09"] n) | n <- [0 .. 2]]
    <> [("inputs of field 0, item " <> show n, inline 0 (fieldOf inputs3), atItem inputs3 n) | n <- [0 .. 3]]
    <> [("raw inputs of field 1, item " <> show n, rawField 1 (fieldOf inputs3), atItem inputs3 n) | n <- [0, 3]]
    <> [("24 hashes of field 3, item " <> show n, inline 3 (fieldOf hashes24), atItem hashes24 n) | n <- [0, 23, 24]]
    <> [("witnesses of field 7, item " <> show n, inline 7 (fieldOf witnesses2), atItem witnesses2 n) | n <- [0, 1, 2]]
    <> [ ("an empty field 5", inline 5 "\x80", Pos 0 1)
       , ("an empty field 0", inline 0 "\x80", Pos 0 1)
       , ("an empty item ending the field", inline 2 "\x81\x40", Pos 0 1)
       ]
    <> [("scripts of field 6, item " <> show n, inline 6 (fieldOf scriptItems), atItem scriptItems n) | n <- [0, 1, 5, 8, 19, 20]]
    <> [("tier 3 variable, item " <> show n, certified 2 (fieldOf bigVariable), atItem bigVariable n) | n <- [0, 14, 15, 19, 20]]
    <> [("tier 3 hashes, item " <> show n, certified 3 (fieldOf bigHashes), atItem bigHashes n) | n <- [0, 503, 504, 599, 600]]
    <> [("tier 3 witnesses, item " <> show n, certified 7 (fieldOf bigWitnesses), atItem bigWitnesses n) | n <- [0, 147, 200]]
    <> [("tier 3 variable with chunk 1 spoilt, item " <> show n, (certified 2 (fieldOf bigPayload)) {bad = Just 1}, atItem bigPayload n) | n <- [14, 15, 20]]
    <> [("tier 3 hashes with chunk 1 spoilt, item " <> show n, (certified 3 (fieldOf bigHashes)) {bad = Just 1}, atItem bigHashes n) | n <- [0, 503, 504, 505, 600]]
    <> [("tier 3 hashes with chunk 0 spoilt, item " <> show n, (certified 3 (fieldOf bigHashes)) {bad = Just 0}, atItem bigHashes n) | n <- [0, 600]]
    <> [ ("a 59 head cut by the end", inline 2 "\x82\x41\xaa\x59\x01", Pos 0 1)
       , ("a 58 head cut by the end", inline 2 "\x82\x41\xaa\x58", Pos 0 1)
       , ("a middle item running past the end", inline 2 "\x83\x41\xaa\x45\x01\x02", Pos 0 1)
       , ("a last item running past the end", inline 2 "\x82\x41\xaa\x45\x01\x02", Pos 0 1)
       , ("a byte after the last item", inline 2 "\x81\x41\xaa\x00", Pos 0 1)
       , ("three declared and two present, item 0", inline 2 "\x83\x41\xaa\x41\xbb", Pos 0 1)
       , ("three declared and two present, item 1", inline 2 "\x83\x41\xaa\x41\xbb", Pos 1 3)
       , ("a second item of a non-minimal head", inline 2 "\x82\x41\xbb\x58\x01\xaa", Pos 0 1)
       , -- `short_final_advance_preimage`, resumed at the 41 head inside item 0.
         ("a last item ending before the total", inline 6 "\x82\x44\xaa\x41\xcc\xdd\x43\xee\xff\x99", Pos 1 3)
       , -- `overrunning_item_preimage`.
         ("an item whose payload opens with a head", inline 6 "\x82\x44\xaa\xbb\xcc\xdd\x45\x58\x20\x11\x22\x33", Pos 0 1)
       , ("a fixed slot under 58 20", inline 0 (miswrapped "\x58\x20"), Pos 0 1)
       , ("a fixed slot under 57", inline 0 (miswrapped "\x57"), Pos 0 1)
       , ("the largest field, last item", inline 2 largest, Pos 32_764 32_767)
       , ("the largest field, complete", inline 2 largest, Pos 32_765 32_768)
       ]

-- Cases -------------------------------------------------------------------------

int :: Term s PInteger -> Term s PData
int = pforgetData . pdata

returnsOr :: (a -> Data) -> Maybe a -> Want
returnsOr f = maybe Fails (Returns . f)

-- | One case per start.
-- Note: 'pcertifiedView' verifies every Tier-3 chunk digest once at door opening
-- rather than lazily per range read, so any start with a spoilt chunk (@w.bad /= Nothing@)
-- always fails immediately on open.
each :: (Walked -> Pos -> Want) -> [RefCase]
each want =
  [ RefCase label [a] refs (case w.bad of Just _ -> Fails; Nothing -> want w p)
  | (label, w, p) <- starts
  , let (a, refs) = resumed label w p
  ]

-- | One case per start and count: the given ones and those about the items left.
counted :: [Integer] -> (Walked -> Pos -> Integer -> Want) -> [RefCase]
counted fixed want =
  [ RefCase (label <> ", by " <> show n) [a, I n] refs (case w.bad of Just _ -> Fails; Nothing -> want w p n)
  | (label, w, p) <- starts
  , let (a, refs) = resumed label w p
  , let left = count w - p.next
  , n <- nub (fixed <> [left, left + 1])
  ]

readersCases, extentCases, extentTxIdCases, nextCases, nextTxIdCases, foldCases, foldTxIdCases, skipCases, skipTxIdCases :: [RefCase]
readersCases = each $ \w p ->
  Returns (Constr 0 [boolD (p.next == count w), I (count w - p.next), I w.field, I p.next, B (txOf w)])
extentCases = each $ \w p -> returnsOr (\((o, l), q) -> Constr 0 [I o, I l, B (wire w q)]) (extentM w p)
extentTxIdCases = each $ \w p -> returnsOr (const (B (txOf w))) (extentM w p)
nextCases = each $ \w p -> returnsOr (\(item, q) -> Constr 0 [B item, B (wire w q)]) (nextM w p)
nextTxIdCases = each $ \w p -> returnsOr (const (B (txOf w))) (nextM w p)
foldCases = counted [-1, 0, 1, 2] $ \w p n -> returnsOr (\(state, q) -> Constr 0 [I state, B (wire w q)]) (foldM w p n 7 tally)
foldTxIdCases = counted [-1, 1] $ \w p n -> returnsOr (const (B (txOf w))) (foldM w p n 0 (\state _ _ -> state + 1))
skipCases = counted [-1, 0, 1] $ \w p n -> returnsOr (B . wire w) (skipM w p n)
skipTxIdCases = counted [-1, 1] $ \w p n -> returnsOr (const (B (txOf w))) (skipM w p n)

{- | The vectors of @native-tx-machine-walk-v1.test.ak@ whose expectation is a
literal there, with the positions given by the §5.1 encoder.
-}
vectors :: (Text -> (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData)) -> [RefCase] -> TestTree) -> [TestTree]
vectors walk =
  [ walk
      "walk_next"
      nextPort
      [ scripts "variable_width_skip_to_index_1: the item at 1" 1 [] (Returns (Constr 0 [B (scriptItem 1), B (wire scriptField (at 2))]))
      , scripts "variable_width_skip_to_index_19: the item at 19" 19 [] (Returns (Constr 0 [B (scriptItem 19), B (wire scriptField (at 20))]))
      , scripts "walk_next_refuses_to_step_past_the_end" 20 [] Fails
      , vector "walk_next_refuses_a_final_advance_that_misses_the_end" (inline 6 "\x82\x44\xaa\x41\xcc\xdd\x43\xee\xff\x99") (Pos 1 3) [] Fails
      , vector "walk_next_refuses_a_wrapper_whose_length_misses_the_stride" (inline 0 (miswrapped "\x58\x20")) (Pos 0 1) [] Fails
      , vector "walk_next_refuses_a_one_byte_wrapper_on_a_fixed_stride_field" (inline 0 (miswrapped "\x57")) (Pos 0 1) [] Fails
      ]
  , walk
      "walk_skip"
      skipPort
      [ scripts "variable_width_skip_to_index_1" 0 [I 1] (Returns (B (wire scriptField (at 1))))
      , scripts "variable_width_skip_to_index_19" 0 [I 19] (Returns (B (wire scriptField (at 19))))
      , scripts "walk_next_item_index_counts_the_items_consumed: 5 to 8" 5 [I 3] (Returns (B (wire scriptField (at 8))))
      , scripts "walk_skip_refuses_to_pass_the_item_count" 0 [I 21] Fails
      , vector "walk_skip_refuses_to_pass_the_item_count_on_a_fixed_stride_field" inputs64 (Pos 0 2) [I 65] Fails
      , vector "a fixed-stride skip to the count" inputs64 (Pos 0 2) [I 64] (Returns (B (wire inputs64 (Pos 64 2_562))))
      , vector "walk_skip_refuses_a_negative_relocation" inputs64 (Pos 0 2) [I (-1)] Fails
      , vector "a negative relocation from item 1" inputs64 (Pos 1 42) [I (-1)] Fails
      ]
  , walk
      "walk_fold"
      foldPort
      [ scripts "walk_fold_refuses_a_negative_budget" 0 [I (-1)] Fails
      , scripts "walk_next_item_index_counts_the_items_consumed: 1 to 5" 1 [I 4] (Returns (Constr 0 [I (foldl (\s i -> tally s i (scriptItem i)) 7 [1 .. 4]), B (wire scriptField (at 5))]))
      , scripts "walk_next_item_index_counts_the_items_consumed: 8 to the end" 8 [I 12] (Returns (Constr 0 [I (foldl (\s i -> tally s i (scriptItem i)) 7 [8 .. 19]), B (wire scriptField (at 20))]))
      ]
  , walk
      "walk_next_extent"
      extentPort
      [ vector "next_extent_preserves_the_authenticated_checkpoint_and_payload" inputs64 (Pos 0 2) [] (Returns (Constr 0 [I 4, I 38, B (wire inputs64 (Pos 1 42))]))
      , vector "next_extent_refuses_an_exhausted_checkpoint" (inline 0 "\x80") (Pos 0 1) [] Fails
      ]
  , walk
      "walk_readers"
      readersPort
      [ scripts ("walk_next_item_index_counts_the_items_consumed: at " <> show n) n [] (Returns (Constr 0 [boolD (n == 20), I (20 - n), I 6, I n, B (txOf scriptField)]))
      | n <- [0, 1, 5, 8, 20]
      ]
  ]
  where
    scriptField = inline 6 (fieldOf scriptItems)
    at = atItem scriptItems
    inputs64 = inline 0 (fieldOf [inputItem (bs 32 0x44) n | n <- [0 .. 63]])
    vector label w p more want = let (a, refs) = resumed label w p in RefCase label (a : more) refs want
    scripts label n = vector label scriptField (at n)

{- | A field of field 2 declaring no item, with an empty item after its header,
and the grammar position at its end: what
@open_certified_field_walk_from_grammar_commitment@ turns into a walk already
at its count and one byte before the total. No certification reaches that
grammar position (from the header a field of no items is not complete and has
no next item), so its digest is one no step commits.
-}
pastCount :: Walked
pastCount = inline 2 "\x80\x40"

pastCountAt :: (Data, [TxInInfo])
pastCountAt = atArg pastCount 1 (grammarDigest checkpoint) checkpoint
  where
    checkpoint = grammarCheckpoint (txOf pastCount) 2 (blake pastCount.raw) 2 0 0 2

pastCountCase :: String -> [Data] -> Want -> RefCase
pastCountCase label more = RefCase ("a walk at its count before the end: " <> label) (fst pastCountAt : more) (snd pastCountAt)

-- Ports -------------------------------------------------------------------------

type Port = forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData)

-- | The probes' @position@: a committed resume, or the walk a complete grammar position opens.
pposition :: Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> (FieldView s -> FieldWalkCheckpoint s -> Term s PData) -> Term s PData
pposition arguments refs f =
  plet (pconstrFields (pat 0 arguments)) $ \a ->
    pverifiedOf (pat 0 a) $ \verified ->
      pwitnessSetOf (pat 1 a) $ \ws ->
        pif
          (pint 2 a #== 0)
          (presumeFieldWalkFromCommitment verified ws (pbytes 3 a) (pbytes 4 a) (pat 5 a) refs (pbytes 6 a) f)
          (popenCertifiedFieldWalkFromGrammarCommitment verified ws (pbytes 3 a) (pbytes 4 a) (pat 5 a) refs (pbytes 6 a) f)

wireOf :: FieldWalkCheckpoint s -> Term s PData
wireOf wc = pbytesD (pencodeFieldWalkCheckpoint wc)

ptally :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger
ptally state i item = state * 31 + (i + 1) * (plengthBS # item + 1) + pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 0 # 2 # item)

readersPort, extentPort, extentTxIdPort, nextPort, nextTxIdPort, foldPort, foldTxIdPort, skipPort, skipTxIdPort :: Port
readersPort = plam $ \a refs -> pposition a refs $ \_ wc ->
  pconstrOf 0 [pbool (pwalkIsComplete wc), int (pwalkRemaining wc), int wc.wcFieldIndex, int wc.wcNext, pbytesD wc.wcTxId]
extentPort = plam $ \a refs -> pposition a refs $ \view wc ->
  pwalkNextExtent view wc $ \o l advanced -> pconstrOf 0 [int o, int l, wireOf advanced]
extentTxIdPort = plam $ \a refs -> pposition a refs $ \view wc ->
  pwalkNextExtent view wc $ \_ _ advanced -> pbytesD advanced.wcTxId
nextPort = plam $ \a refs -> pposition a refs $ \view wc ->
  pwalkNext view wc $ \item advanced -> pconstrOf 0 [pbytesD item, wireOf advanced]
nextTxIdPort = plam $ \a refs -> pposition a refs $ \view wc ->
  pwalkNext view wc $ \_ advanced -> pbytesD advanced.wcTxId
foldPort = plam $ \a refs -> pposition a refs $ \view wc ->
  pwalkFold view wc (pint 1 a) 7 ptally $ \state advanced -> pconstrOf 0 [int state, wireOf advanced]
foldTxIdPort = plam $ \a refs -> pposition a refs $ \view wc ->
  pwalkFold view wc (pint 1 a) (pconstant @PInteger 0) (\state _ _ -> state + 1) $ \_ advanced -> pbytesD advanced.wcTxId
skipPort = plam $ \a refs -> pposition a refs $ \view wc -> pwalkSkip view wc (pint 1 a) wireOf
skipTxIdPort = plam $ \a refs -> pposition a refs $ \view wc -> pwalkSkip view wc (pint 1 a) $ \advanced -> pbytesD advanced.wcTxId

-- Spend inputs ------------------------------------------------------------------

inputs296, inputs400 :: ByteString
-- `spend_input_preimage`: the 296 inputs of the Aiken tests.
inputs296 = fieldOf [inputItem (bs 32 0x44) n | n <- [0 .. 295]]
-- Two chunks; input 378 lies across them.
inputs400 = fieldOf [inputItem (bs 32 (fromInteger (n `mod` 256))) n | n <- [0 .. 399]]

inputD :: ByteString -> Integer -> Data
inputD t n = Constr 0 [B t, I n]

-- | Views given as data, an index, and the input there when there is one.
inputAtCases :: [(String, Data, Integer, Maybe (ByteString, Integer))]
inputAtCases =
  [ ("spend_input_lookup_at_index_0", wholeD inputs296 296 40, 0, Just (bs 32 0x44, 0))
  , ("spend_input_lookup_at_index_295", wholeD inputs296 296 40, 295, Just (bs 32 0x44, 295))
  , ("spend_input_at_refuses_an_out_of_range_index", wholeD inputs296 296 40, 296, Nothing)
  , ("index -1", wholeD inputs296 296 40, -1, Nothing)
  , ("spend_input_at_refuses_a_variable_width_view_of_input_shaped_items", wholeD two 2 0, 0, Nothing)
  , ("the same items under the input stride", wholeD two 2 40, 1, Just (bs 32 0x44, 1))
  , ("a view of stride 30", wholeD (fieldOf hashes24) 24 30, 0, Nothing)
  , ("a view of stride 103", wholeD (fieldOf witnesses2) 2 103, 0, Nothing)
  , ("a slot under 58 20", wholeD (miswrapped "\x58\x20") 2 40, 0, Nothing)
  , ("the canonical slot beside it", wholeD (miswrapped "\x58\x20") 2 40, 1, Just (bs 32 0x44, 0))
  , ("an item that is an array of three", wholeD (fieldOf ["\x83" <> BS.drop 1 (inputItem zero32 1)]) 1 40, 0, Nothing)
  , ("an item with an index head 18", wholeD (fieldOf [BS.take 35 (inputItem zero32 1) <> "\x18\x00\x01"]) 1 40, 0, Nothing)
  , ("an empty field", wholeD "\x80" 0 40, 0, Nothing)
  , ("chunked, input 0", chunked id, 0, Just (bs 32 0, 0))
  , ("chunked, input 378 across the chunks", chunked id, 378, Just (bs 32 122, 378))
  , ("chunked, input 399", chunked id, 399, Just (bs 32 143, 399))
  , ("chunked, input 400", chunked id, 400, Nothing)
  , ("chunked with a digest of other bytes, input 0", chunked (const zero32), 0, Just (bs 32 0, 0))
  , ("chunked with a digest of other bytes, input 378", chunked (const zero32), 378, Nothing)
  ]
  where
    two = fieldOf [inputItem (bs 32 0x44) n | n <- [0, 1]]
    chunked second = case split inputs400 of
      [c0, c1] -> chunkedD [c0, c1] [blake c0, second (blake c1)] 400 40
      _ -> error "inputs400 is not two chunks"

inputCountCases :: [ProbeCase]
inputCountCases =
  [ ProbeCase "spend_input_extent_is_pure_arithmetic: 296 inputs" [wholeD inputs296 296 40] (Returns (I 296))
  , ProbeCase "spend_input_count_refuses_a_variable_width_view" [wholeD (fieldOf [inputItem (bs 32 0x44) n | n <- [0, 1]]) 2 0] Fails
  , ProbeCase "an empty field" [wholeD "\x80" 0 40] (Returns (I 0))
  , ProbeCase "a view of stride 30" [wholeD (fieldOf hashes24) 24 30] Fails
  , ProbeCase "a chunked view" [chunkedD (split inputs400) (blake <$> split inputs400) 400 40] (Returns (I 400))
  , ProbeCase "a provisional view of the input stride" [provisionalD inputs296 296 40] Fails
  ]

-- Sizes -------------------------------------------------------------------------

{- | The bytes of each function compiled alone, over a view and a position
given as data: the view adapter of "Kernels.NativeTxSupport" is counted in
every row and given first.
-}
sizes :: TestTree
sizes =
  testCaseInfo "sizes of the functions alone, in bytes" . pure . unlines $
    [printf "%-44s %6d" label (SBS.length (serialiseScript script)) | (label, script) <- entries]
  where
    walked :: (forall s. FieldView s -> FieldWalkCheckpoint s -> Term s PInteger -> Term s PData) -> Script
    walked f = compiled $ plam $ \view t fi size' n i o x -> pviewOf view $ \v -> f v (FieldWalkCheckpoint t fi size' n i o) x
    sumOf :: FieldWalkCheckpoint s -> Term s PData
    sumOf wc = int (wc.wcNext + wc.wcOffset)
    entries :: [(String, Script)]
    entries =
      [ ("the view adapter and a position alone", walked (\v wc _ -> int (v.fvTotal + wc.wcNext + wc.wcOffset)))
      , ("walk_is_complete and walk_remaining", walked (\_ wc _ -> int (pif (pwalkIsComplete wc) 0 (pwalkRemaining wc))))
      , ("walk_next_extent", walked (\v wc _ -> pwalkNextExtent v wc $ \o l advanced -> pconstrOf 0 [int (o + l), sumOf advanced]))
      , ("walk_next", walked (\v wc _ -> pwalkNext v wc $ \item advanced -> pconstrOf 0 [pbytesD item, sumOf advanced]))
      , ("walk_fold", walked (\v wc x -> pwalkFold v wc x 7 ptally $ \state advanced -> pconstrOf 0 [int state, sumOf advanced]))
      , ("walk_skip", walked (\v wc x -> pwalkSkip v wc x sumOf))
      , ("spend_input_at", compiled $ plam $ \view i -> pviewOf view $ \v -> pspendInputAt v i $ \input -> pconstrOf 0 [pbytesD input.inputTxId, int input.inputOutputIndex])
      , ("spend_input_count", compiled $ plam $ \view -> pviewOf view $ \v -> int (pspendInputCount v))
      ]

{- | 'pastCount' under a probe that reads no wire form: the port refuses.
-}
stepAtCount :: Ledger -> Text -> Port -> Data -> TestTree
stepAtCount ledger title port expected =
  differential
    ledger
    title
    ( compiled $ plam $ \ctx ->
        plet (pconstrFields ctx) $ \parts ->
          pnonEmpty (pconstrFields (pat 1 parts)) $ \_ arguments ->
            pevaluated (port # arguments # (pasList # pat 1 (pconstrFields (pat 0 parts)))) (pconstant @PUnit ())
    )
    [ Case
        { name = "a walk at its count before the end is refused"
        , params = []
        , scriptContext =
            mintingContext
              emptyTx
                { mint = [(policy, TokenName "t", 1)]
                , referenceInputs = snd pastCountAt
                , redeemers = [(Minting policy, Constr 0 [Constr 0 [expected], fst pastCountAt])]
                }
              policy
        , expect = AikenDefect "walk_next_extent holds the item to the count so checkpoints stay in range"
        }
    ]
  where
    policy = CurrencySymbol "\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa"

-- Tests -------------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "native_tx_machine_walk_v1, advancing"
    [ sizes
    , walk "walk_readers" readersPort (pastCountCase "complete" [] (Returns (Constr 0 [boolD True, I 0, I 2, I 0, B (txOf pastCount)])) : readersCases)
    , walk "walk_next_extent" extentPort (pastCountCase "no wire form of the step" [] Fails : extentCases)
    , walk "walk_next_extent_tx_id" extentTxIdPort extentTxIdCases
    , walk "walk_next" nextPort (pastCountCase "no wire form of the step" [] Fails : nextCases)
    , walk "walk_next_tx_id" nextTxIdPort nextTxIdCases
    , walk "walk_fold" foldPort (pastCountCase "nothing to fold" [I 1] (Returns (Constr 0 [I 7, B (wire pastCount (Pos 0 1))])) : foldCases)
    , walk "walk_fold_tx_id" foldTxIdPort foldTxIdCases
    , walk "walk_skip" skipPort ([pastCountCase "a skip of none" [I 0] (Returns (B (wire pastCount (Pos 0 1)))), pastCountCase "a skip of one" [I 1] Fails] <> skipCases)
    , walk "walk_skip_tx_id" skipTxIdPort skipTxIdCases
    , testGroup "the vectors of the Aiken tests" (vectors walk)
    , testGroup
        "the step Aiken takes at the count"
        [ stepAtCount ledger (title "walk_next_extent_tx_id") extentTxIdPort (B (txOf pastCount))
        , stepAtCount ledger (title "walk_next_tx_id") nextTxIdPort (B (txOf pastCount))
        ]
    , probe
        ledger
        (title "spend_input_at")
        (plam $ \a -> pviewOf (pat 0 a) $ \v -> pspendInputAt v (pint 1 a) $ \input -> pconstrOf 0 [pbytesD input.inputTxId, int input.inputOutputIndex])
        [ProbeCase label [view, I i] (returnsOr (uncurry inputD) found) | (label, view, i, found) <- inputAtCases]
    , probe
        ledger
        (title "spend_input_at_output_index")
        (plam $ \a -> pviewOf (pat 0 a) $ \v -> pspendInputAt v (pint 1 a) $ \input -> int input.inputOutputIndex)
        [ProbeCase label [view, I i] (returnsOr (I . snd) found) | (label, view, i, found) <- inputAtCases]
    , probe ledger (title "spend_input_count") (plam $ \a -> pviewOf (pat 0 a) $ \v -> int (pspendInputCount v)) inputCountCases
    ]
  where
    title :: Text -> Text
    title function = "native_tx_machine_walk_v1_advance." <> function <> ".mint"
    walk :: Text -> Port -> [RefCase] -> TestTree
    walk function = probeWithInputs ledger (title function)
