{- | "Midgard.Lib.NativeTx.FieldAccess.Views",
"Midgard.Lib.NativeTx.MachineWalk.Opening" and
"Midgard.Lib.NativeTx.Components" against @native_tx_field_access_v1@,
@native_tx_machine_walk_v1@ and the native-transaction components, through
the probes of @tests/fixtures/aiken-kernel-probes@.

Expected values: the golden vectors of @native-tx-field-access-v1-golden.test.ak@
(the empty and one-item commitments, the extents of its four views, the spend
inputs) and otherwise a model: the §5.1 encoder of "Kernels.NativeTxSupport"
gives each field's items, header width, offsets and length, and the §10.3
encoders the checkpoints.
-}
module Kernels.NativeTx (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Text (Text)
import Kernels.NativeTxSupport
import Kernels.ProbeInputs (RefCase (..), probeWithInputs)
import Midgard.Lib.Data (pat, pconstrOf)
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..), pdecodeDefiniteBytesAt, pdecodeMidgardTxInputCbor)
import Midgard.Lib.NativeTx.FieldAccess.Views
import Midgard.Lib.NativeTx.MachineWalk.Opening
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script, serialiseScript)
import PlutusLedgerApi.V3 (Data (B, Constr, I, List), TxInInfo)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCaseInfo)
import Text.Printf (printf)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

-- Fields ------------------------------------------------------------------------

-- | A field by its items, or by raw bytes with the items they hold.
data F = F {items :: [ByteString], bytes :: ByteString}

field :: [ByteString] -> F
field is = F is (fieldOf is)

headerWidth :: F -> Integer
headerWidth f = toInteger (BS.length (arrayHeader (length f.items)))

total :: F -> Integer
total f = toInteger (BS.length f.bytes)

-- | The wrapper offset of every item, the total last.
offsets :: F -> [Integer]
offsets f = toInteger <$> scanl (+) (BS.length (arrayHeader (length f.items))) (BS.length . encItem <$> f.items)

inputItem :: Integer -> ByteString
inputItem n = "\x82\x58\x20" <> bs 32 (fromInteger n) <> "\x19" <> be 2 n

f0, f2, f3, f5, f6, f7, f8, big2, big3, big7 :: F
f0 = field [inputItem n | n <- [0, 23, 65_535]]
f2 = field [bs 5 0x01, bs 24 0x02, bs 300 0x03]
f3 = field [bs 28 (fromIntegral n) | n <- [1 .. 24 :: Int]]
f5 = field []
f6 = field [bs 3 0x06, "", bs 23 0x16]
f7 = field [bs 101 0x77, bs 101 0x78]
f8 = field [bs 40 0x08]
big2 = field [bs 1000 (fromIntegral n) | n <- [1 .. 20 :: Int]]
big3 = field [bs 28 (fromIntegral n) | n <- [1 .. 600 :: Int]]
big7 = field [bs 101 (fromIntegral n) | n <- [1 .. 200 :: Int]]

stride :: Integer -> Integer
stride i = [40, 40, 0, 30, 30, 0, 0, 103, 0] !! fromInteger i

src :: [(Integer, F)] -> Source
src fs = source [(i, f.bytes) | (i, f) <- fs]

everyField :: Source
everyField = src [(0, f0), (2, f2), (3, f3), (5, f5), (6, f6), (7, f7), (8, f8)]

tier3 :: Source
tier3 = src [(2, big2), (3, big3), (7, big7)]

summaryD :: F -> Integer -> Bool -> Integer -> Data
summaryD f fi provisional readAt =
  Constr
    0
    [ boolD provisional
    , I (toInteger (length f.items))
    , I (stride fi)
    , I (total f)
    , I (headerWidth f)
    , B (if readAt >= 0 then f.items !! fromInteger readAt else "")
    ]

openedD :: Source -> F -> Integer -> Bool -> Integer -> Data
openedD s f fi provisional readAt = Constr 0 [B (commitmentOf s fi), summaryD f fi provisional readAt]

-- | A door's arguments: the source as verified data, its witness set, the field, the carriage, the policy, the read.
doorArgs :: Source -> Integer -> Data -> Integer -> [Data]
doorArgs s fi carriage readAt = [verifiedD s (witnessHash s), witnessD s, I fi, carriage, B fpH, I readAt]

-- | The field's carriage and reference inputs: inline, one raw UTxO, or certified chunks.
data Carry = Inline | Raw | Certified

carry :: Carry -> Source -> Integer -> F -> (Data, [TxInInfo])
carry Inline _ _ f = (inlineC f.bytes, [])
carry Raw _ _ f = (rawC 0, [rawIn 0 (B f.bytes)])
carry Certified s fi _ = let (refs, c) = chunkedRefs s fi in (c, refs)

doorCase :: String -> Carry -> Source -> Integer -> F -> Integer -> Want -> RefCase
doorCase label how s fi f readAt w = let (c, refs) = carry how s fi f in RefCase label (doorArgs s fi c readAt) refs w

-- | The cases every door shares, by which fields it serves and how it opens a variable-width one.
doorCases :: Bool -> (Integer -> Bool) -> (Source -> F -> Integer -> Bool -> Integer -> Data) -> [RefCase]
doorCases resumable serves result =
  [ doorCase (name <> " field " <> show fi <> " read " <> show r) how s fi f r (if serves fi then Returns (result s f fi (resumable && stride fi == 0) r) else Fails)
  | (fi, f) <- [(0, f0), (2, f2), (3, f3), (5, f5), (6, f6), (7, f7), (8, f8)]
  , (name, how) <- [("inline", Inline), ("raw", Raw)]
  , r <- if null f.items then [-1] else [-1, toInteger (length f.items) - 1]
  , let s = everyField
  ]
    <> [ doorCase ("certified field " <> show fi <> " read " <> show r) Certified tier3 fi f r (if serves fi then Returns (result tier3 f fi (stride fi == 0) r) else Fails)
       | (fi, f) <- [(2, big2), (3, big3), (7, big7)]
       , r <- [-1, 0, 15, toInteger (length f.items) - 1]
       ]
    <> [ doorCase "the preimage of another field" Inline everyField 2 f8 (-1) Fails
       , doorCase "field 9" Inline everyField 9 f8 (-1) Fails
       , doorCase "field -1" Inline everyField (-1) f8 (-1) Fails
       , doorCase "a raw read past the reference inputs" Raw everyField 2 f2 (-1) Fails `withArgs` (\a -> replaceAt 3 (rawC 1) a)
       , doorCase "a raw read at a negative index" Raw everyField 2 f2 (-1) Fails `withArgs` (\a -> replaceAt 3 (rawC (-1)) a)
       , withRefs [rawIn 0 (I 5)] (doorCase "a raw datum that is not bytes" Raw everyField 2 f2 (-1) Fails)
       , withRefs [rawIn 0 (B f8.bytes)] (doorCase "a raw datum of other bytes" Raw everyField 2 f2 (-1) Fails)
       , doorCase "field 6 under a witness set of another hash" Inline everyField 6 f6 (-1) Fails `withArgs` replaceAt 0 (verifiedD everyField zero32)
       , doorCase "field 5 under a witness set of another hash" Inline everyField 5 f5 (-1) (if serves 5 then Returns (result everyField f5 5 resumable (-1)) else Fails) `withArgs` replaceAt 0 (verifiedD everyField zero32)
       , doorCase "a 31-byte witness hash" Inline (everyField {witnessOverride = Just (zero32, BS.take 31 zero32, zero32)}) 8 f8 (-1) Fails
       , doorCase "the item read past the count" Inline everyField 2 f2 3 Fails
       ]
    <> malformed
    <> certified
    <> boundaries
  where
    withArgs c f = RefCase c.name (f c.args) c.refs c.want
    withRefs rs c = RefCase c.name c.args rs c.want
    malformedCase label fi f w = RefCase label (doorArgs (src [(fi, f)]) fi (inlineC f.bytes) (-1)) [] (if serves fi then w else Fails)
    walkedOr r = if resumable then r else Fails
    malformed =
      [ malformedCase "an aggregate of 32,769 bytes" 2 (field [bs 32_765 0x01]) Fails
      , malformedCase "an aggregate of 32,768 bytes" 2 (field [bs 32_764 0x01]) (Returns (result (src [(2, field [bs 32_764 0x01])]) (field [bs 32_764 0x01]) 2 resumable (-1)))
      , malformedCase "a header 98 01" 2 (F [bs 1 1] ("\x98\x01" <> encItem (bs 1 1))) Fails
      , malformedCase "a header 99 00ff" 2 (F [] ("\x99\x00\xff")) Fails
      , malformedCase "a header 9a" 2 (F [] ("\x9a\x00\x00\x00\x01\x40")) Fails
      , malformedCase "a header that is not an array" 2 (F [] "\x40") Fails
      , malformedCase "a fixed field of two items declaring three" 0 (F [] ("\x83" <> mconcat (encItem . inputItem <$> [0, 1]))) Fails
      , malformedCase "a fixed field with a trailing byte" 3 (F [] (f3.bytes <> "\x00")) Fails
      , malformedCase "a variable field of three items declaring four" 2 (F [] ("\x84" <> BS.drop 1 f2.bytes)) (walkedOr (Returns (provisional ("\x84" <> BS.drop 1 f2.bytes) 4)))
      , malformedCase "a variable field with a trailing byte" 2 (F [] (f2.bytes <> "\x00")) (walkedOr (Returns (provisional (f2.bytes <> "\x00") 3)))
      , malformedCase "a variable field declaring more items than bytes" 2 (F [] ("\x98\x20" <> BS.replicate 20 0x40)) Fails
      , malformedCase "a variable item of a non-minimal head" 2 (F [] ("\x81\x58\x01\x00")) (walkedOr (Returns (provisional "\x81\x58\x01\x00" 1)))
      ]
    provisional p declared =
      Constr 0 [B (blake p), Constr 0 [boolD True, I declared, I 0, I (toInteger (BS.length p)), I 1, B ""]]
    certified =
      [ RefCase name (doorArgs s fi c (-1)) refs (if serves fi then w else Fails)
      | (name, s, fi, c, refs, w) <-
          [ ("a certificate without the token", tier3, 2, c2, certIn 0 (certDatum tier3 2) : chunks2, Fails)
          , ("a certificate holding two tokens", tier3, 2, c2, certIn 2 (certDatum tier3 2) : chunks2, Fails)
          , ("a certificate of another transaction", tier3, 2, c2, certIn 1 (setAt 1 (B zero32) (certDatum tier3 2)) : chunks2, Fails)
          , ("a certificate of another field", tier3, 2, c2, certIn 1 (setAt 2 (I 3) (certDatum tier3 2)) : chunks2, Fails)
          , ("a certificate of another hash", tier3, 2, c2, certIn 1 (setAt 3 (B zero32) (certDatum tier3 2)) : chunks2, Fails)
          , ("a certificate with an extra digest", tier3, 2, c2, certIn 1 (onDigests (<> [B zero32]) (certDatum tier3 2)) : chunks2, Fails)
          , ("a missing chunk index", tier3, 2, certifiedC 0 [1], refs2, Fails)
          , ("an extra chunk index", tier3, 2, certifiedC 0 [1, 2, 2], refs2, Fails)
          , ("chunks in the wrong order", tier3, 2, certifiedC 0 [2, 1], refs2, Fails)
          , ("a certificate index of -1", tier3, 2, certifiedC (-1) [1, 2], refs2, Fails)
          , ("a certificate index past the inputs", tier3, 2, certifiedC 3 [1, 2], refs2, Fails)
          , ("a certificate of K bytes", kSource, 2, certifiedC 0 [1], kRefs, Fails)
          , -- Tier-3 chunks (at most 3, <= 32,768 B) are verified once at door
            -- opening so reads do not re-hash chunks per byte/range.
            ("a second chunk of other bytes, not read", tier3, 2, c2, certIn 1 (certDatum tier3 2) : rawIn 0 (B (BS.take k big2.bytes)) : [rawIn 1 (B (BS.map (+ 1) (BS.drop k big2.bytes)))], Fails)
          , ("a first chunk of other bytes", tier3, 2, c2, certIn 1 (certDatum tier3 2) : rawIn 0 (B (BS.map (+ 1) (BS.take k big2.bytes))) : drop 1 chunks2, Fails)
          , ("a fixed field's chunk of other bytes, not read", tier3, 3, c3, certIn 1 (certDatum tier3 3) : [rawIn n (B (BS.map (+ 1) ch)) | (n, ch) <- zip [0 ..] (split big3.bytes)], Fails)
          ]
      ]
      where
        (refs2, c2) = chunkedRefs tier3 2
        chunks2 = drop 1 refs2
        (_, c3) = chunkedRefs tier3 3
        kField = F [] (BS.take k ("\x81\x59\x3b\x29" <> BS.replicate k 0x01))
        kSource = src [(2, kField)]
        kRefs = certIn 1 (certDatum kSource 2) : chunkIns kField.bytes
    setAt n x (Constr i fs) = Constr i [if j == n then x else y | (j, y) <- zip [0 :: Int ..] fs]
    setAt _ _ d = d
    onDigests f (Constr i fs) = Constr i (take 5 fs <> [case fs !! 5 of List ds -> List (f ds); d -> d])
    onDigests _ d = d
    tier3Case label fi s refs readAt w = RefCase label (doorArgs s fi c readAt) refs' (if serves fi then w else Fails)
      where
        (refs0, c) = chunkedRefs s fi
        refs' = if null refs then refs0 else refs
    tier3Returns label fi f readAt = let s = src [(fi, f)] in tier3Case label fi s [] readAt (Returns (result s f fi (stride fi == 0) readAt))
    boundaries =
      [ let s = src [(3, big3)]; (refs, _) = chunkedRefs s 3 in tier3Case "a last chunk one byte short" 3 s (take 2 refs <> [rawIn 1 (B (BS.init (split big3.bytes !! 1)))]) (-1) Fails
      , let f = field [bs 28 (fromIntegral (n `mod` 251)) | n <- [1 .. 1100 :: Int]] in tier3Case "a certified total of 33,003 bytes" 3 (src [(3, f)]) [] (-1) Fails
      , let f = F [] (big3.bytes <> "\x00") in tier3Case "a fixed-stride total off the stride" 3 (src [(3, f)]) [] (-1) Fails
      , tier3Returns "stride 103 with 255 items" 7 (field [bs 101 (fromIntegral n) | n <- [1 .. 255 :: Int]]) 254
      , tier3Returns "stride 103 with 256 items" 7 (field [bs 101 (fromIntegral n) | n <- [1 .. 256 :: Int]]) 255
      , tier3Returns "a field of three chunks" 2 (field (replicate 31 (bs 1000 0x31))) 30
      , tier3Returns "an item over three chunks" 2 (field [bs 15_094 1, bs 15_200 2, bs 10 3]) 1
      , tier3Returns "a total of K + 1" 2 (field [bs 15_145 1]) 0
      , tier3Returns "a total of 2K" 2 (field [bs 30_292 1]) 0
      , tier3Returns "an item ending on a chunk boundary" 2 (field [bs 15_144 1, bs 5 2]) 0
      ]

-- | The bytes with one byte changed (incremented).
alterAt :: Int -> ByteString -> ByteString
alterAt n b = BS.take n b <> BS.singleton (BS.index b n + 1) <> BS.drop (n + 1) b

replaceAt :: Int -> a -> [a] -> [a]
replaceAt n x xs = [if i == n then x else y | (i, y) <- zip [0 ..] xs]

-- | Wraps a door for its probe: the summary, or the commitment and the summary.
doorPort :: Half -> Door -> Bool -> (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData))
doorPort half door withCommitment = plam $ \a refs ->
  pverifiedOf (pat 0 a) $ \verified ->
    pwitnessSetOf (pat 1 a) $ \ws ->
      pfieldView half door verified ws (pint 2 a) (pat 3 a) refs (pbytes 4 a) $ \commitment view ->
        if withCommitment then pconstrOf 0 [pbytesD commitment, psummary view (pint 5 a)] else psummary view (pint 5 a)

-- | The body door takes no witness set: its arguments skip it.
bodyPort :: (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData))
bodyPort = plam $ \a refs ->
  pverifiedOf (pat 0 a) $ \verified ->
    pauthenticatedResumableBodyFieldViewWithCommitment verified (pint 1 a) (pat 2 a) refs (pbytes 3 a) $ \commitment view ->
      pconstrOf 0 [pbytesD commitment, psummary view (pint 4 a)]

dropWitness :: RefCase -> RefCase
dropWitness c = RefCase c.name (take 1 c.args <> drop 2 c.args) c.refs c.want

-- Accessors ---------------------------------------------------------------------

-- | The views of @native-tx-field-access-v1-golden.test.ak@.
walkView, inputsView, hashView, witnessView :: Data
walkView = wholeD (fieldOf ["\x22", bs 24 0x41, bs 300 0x60]) 3 0
inputsView = wholeD f0.bytes 3 40
hashView = wholeD f3.bytes 24 30
witnessView = wholeD f7.bytes 2 103

chunkedView :: F -> Integer -> Data
chunkedView f st = chunkedD (split f.bytes) (blake <$> split f.bytes) (toInteger (length f.items)) st

extentCases :: [ProbeCase]
extentCases =
  [ ProbeCase "golden variable walk, item 0" [walkView, I 0] (extent 2 1)
  , ProbeCase "golden variable walk, item 1" [walkView, I 1] (extent 5 24)
  , ProbeCase "golden variable walk, item 2" [walkView, I 2] (extent 32 300)
  , ProbeCase "golden spend inputs, item 0" [inputsView, I 0] (extent 3 38)
  , ProbeCase "golden spend inputs, item 2" [inputsView, I 2] (extent 83 38)
  , ProbeCase "golden two-byte header, item 0" [hashView, I 0] (extent 4 28)
  , ProbeCase "golden two-byte header, item 23" [hashView, I 23] (extent 694 28)
  , ProbeCase "golden address witnesses, item 1" [witnessView, I 1] (extent 106 101)
  , ProbeCase "item 3 of 3" [walkView, I 3] Fails
  , ProbeCase "item -1" [walkView, I (-1)] Fails
  , ProbeCase "a fixed item with wrapper 58 25" [wholeD ("\x81\x58\x25" <> bs 38 0) 1 40, I 0] Fails
  , ProbeCase "a fixed item with wrapper 59 0026" [wholeD ("\x81\x59\x00\x26" <> bs 38 0) 1 40, I 0] Fails
  , ProbeCase "a fixed item past the bytes" [wholeD ("\x82\x58\x26" <> bs 38 0) 2 40, I 1] Fails
  , ProbeCase "a fixed item whose wrapper is the last byte" [wholeD ("\x82\x58\x26" <> bs 38 0 <> "\x58") 2 40, I 1] Fails
  , ProbeCase "a variable item of a non-minimal head" [wholeD "\x81\x58\x01\x00" 1 0, I 0] Fails
  , ProbeCase "a variable item of head 5a" [wholeD "\x81\x5a\x00\x00\x00\x01\x00" 1 0, I 0] Fails
  , ProbeCase "a variable item after a head past the bytes" [wholeD "\x82\x45\x00" 2 0, I 1] Fails
  , ProbeCase "a provisional view" [provisionalD f2.bytes 3 0, I 2] (extent 36 300)
  , ProbeCase "a chunked variable view, straddling" [chunkedView big2 0, I 15] (Returns (List [I (15 * 1003 + 1 + 3), I 1000]))
  , ProbeCase "a chunked fixed view" [chunkedView big3 30, I 599] (extent (3 + 599 * 30 + 2) 28)
  ]
  where
    extent o l = Returns (List [I o, I l])

itemAtCases :: [ProbeCase]
itemAtCases =
  [ ProbeCase ("golden variable walk, item " <> show n) [walkView, I n] (Returns (B (["\x22", bs 24 0x41, bs 300 0x60] !! fromInteger n))) | n <- [0, 1, 2]
  ]
    <> [ ProbeCase ("golden spend inputs, item " <> show n) [inputsView, I n] (Returns (B (f0.items !! fromInteger n))) | n <- [0, 1, 2]
       ]
    <> [ ProbeCase "item 3 of 3" [inputsView, I 3] Fails
       , ProbeCase "a fixed item whose payload runs past the bytes" [wholeD ("\x81\x58\x26" <> bs 37 0) 1 40, I 0] Fails
       , ProbeCase "a variable item whose payload runs past the bytes" [wholeD "\x81\x43\x00" 1 0, I 0] Fails
       , ProbeCase "an empty item" [wholeD "\x81\x40" 1 0, I 0] (Returns (B ""))
       , ProbeCase "a chunked item straddling the chunks" [chunkedView big2 0, I 15] (Returns (B (big2.items !! 15)))
       , ProbeCase "a chunked item in the first chunk" [chunkedView big2 0, I 2] (Returns (B (big2.items !! 2)))
       , ProbeCase "a chunked item in the second chunk" [chunkedView big2 0, I 19] (Returns (B (big2.items !! 19)))
       , ProbeCase "a chunked item, the second chunk's digest wrong" [badSecond, I 2] (Returns (B (big2.items !! 2)))
       , ProbeCase "a chunked item, read in the second chunk, its digest wrong" [badSecond, I 19] Fails
       , ProbeCase "a chunked item, the first chunk's digest wrong" [chunkedD (split big2.bytes) (zero32 : drop 1 (blake <$> split big2.bytes)) 20 0, I 19] Fails
       , ProbeCase "a chunked item past the chunks" [chunkedD (take 1 (split big2.bytes)) (take 1 (blake <$> split big2.bytes)) 20 0, I 19] Fails
       , ProbeCase "a chunked fixed item" [chunkedView big3 30, I 504] (Returns (B (big3.items !! 504)))
       , ProbeCase "a two-byte item head straddling the chunks" [straddleHead, I 1] (Returns (B (bs 300 0x02)))
       ]
  where
    badSecond = chunkedD (split big2.bytes) (take 1 (blake <$> split big2.bytes) <> [zero32]) 20 0
    -- Item 1's `59 01 2c` head starts two bytes before chunk 1, so its length straddles.
    straddleHead =
      let first = bs (k - 6) 0x01
          p = "\x82\x59" <> be 2 (toInteger (BS.length first)) <> first <> encItem (bs 300 0x02)
       in chunkedD (split p) (blake <$> split p) 2 0

countCases :: [ProbeCase]
countCases =
  [ ProbeCase "a whole view" [walkView] (Returns (I 3))
  , ProbeCase "a fixed whole view" [hashView] (Returns (I 24))
  , ProbeCase "a provisional view" [provisionalD f2.bytes 3 0] Fails
  , ProbeCase "a chunked variable view" [chunkedView big2 0] Fails
  , ProbeCase "a chunked fixed view" [chunkedView big3 30] (Returns (I 600))
  ]

strideCases :: [ProbeCase]
strideCases =
  [ ProbeCase "whole" [inputsView] (Returns (I 40))
  , ProbeCase "provisional" [provisionalD f2.bytes 3 0] (Returns (I 0))
  , ProbeCase "chunked" [chunkedView big7 103] (Returns (I 103))
  ]

readRangeCases :: [ProbeCase]
readRangeCases =
  [ ProbeCase "a whole range" [small, I 1, I 2] (Returns (B "\x41\xaa"))
  , ProbeCase "an empty range at the end" [small, I 4, I 0] (Returns (B ""))
  , ProbeCase "a whole range past the end" [small, I 3, I 2] Fails
  , ProbeCase "an empty range past the end" [small, I 5, I 0] Fails
  , ProbeCase "a negative offset" [small, I (-1), I 1] Fails
  , ProbeCase "a negative length" [small, I 1, I (-1)] Fails
  , ProbeCase "a chunked range across a boundary" [chunkedView big2 0, I (toInteger k - 2), I 4] (Returns (B (slice (k - 2) 4 big2.bytes)))
  , ProbeCase "a chunked range of exactly the first chunk" [chunkedView big2 0, I 0, I (toInteger k)] (Returns (B (slice 0 k big2.bytes)))
  , ProbeCase "a chunked range at the start of the second chunk" [chunkedView big2 0, I (toInteger k), I 1] (Returns (B (slice k 1 big2.bytes)))
  , ProbeCase "a chunked range over three chunks" [chunkedView three 0, I (toInteger k - 1), I (toInteger k + 2)] (Returns (B (slice (k - 1) (k + 2) three.bytes)))
  , ProbeCase "a chunked range past the end" [chunkedView big2 0, I (total big2), I 1] Fails
  , ProbeCase "an empty chunked range under wrong digests" [chunkedD (split big2.bytes) [zero32, zero32] 20 0, I 0, I 0] (Returns (B ""))
  , ProbeCase "a chunked range under a wrong digest" [chunkedD (split big2.bytes) [zero32, zero32] 20 0, I 0, I 1] Fails
  ]
  where
    small = wholeD "\x82\x41\xaa\x40" 2 0
    three = field (replicate 31 (bs 1000 0x31))
    slice o l = BS.take l . BS.drop o

-- Walks -------------------------------------------------------------------------

walkOpenedD :: Source -> F -> Integer -> Bool -> Integer -> ByteString -> Data
walkOpenedD _ f fi provisional readAt cp = Constr 0 [summaryD f fi provisional readAt, B cp]

grammarAt :: Source -> Integer -> F -> Integer -> ByteString
grammarAt s fi f n = grammarCheckpoint (txIdOf s) fi (commitmentOf s fi) (total f) (toInteger (length f.items)) n (offsets f !! fromInteger n)

walkAt :: Source -> Integer -> F -> Integer -> ByteString
walkAt s fi f n = walkCheckpoint (txIdOf s) fi (total f) (toInteger (length f.items)) n (offsets f !! fromInteger n)

openingCases :: (Integer -> Bool) -> [RefCase]
openingCases serves =
  [ doorCase (name <> " field " <> show fi) how s fi f (-1) (if serves fi then Returns (walkOpenedD s f fi True (-1) (grammarAt s fi f 0)) else Fails)
  | (fi, f) <- [(0, f0), (2, f2), (5, f5), (6, f6), (7, f7), (8, f8)]
  , (name, how) <- [("inline", Inline), ("raw", Raw)]
  , let s = everyField
  ]
    <> [ doorCase "certified field 2" Certified tier3 2 big2 3 (if serves 2 then Returns (walkOpenedD tier3 big2 2 True 3 (grammarAt tier3 2 big2 0)) else Fails)
       , doorCase "certified field 3" Certified tier3 3 big3 (-1) Fails
       , doorCase "field 9" Inline everyField 9 f8 (-1) Fails
       ]

-- | A resume's arguments: source, witness set, digest, checkpoint, carriage, policy, read.
resumeArgs :: Source -> ByteString -> ByteString -> Data -> Integer -> [Data]
resumeArgs s committed cp carriage readAt = [verifiedD s (witnessHash s), witnessD s, B committed, B cp, carriage, B fpH, I readAt]

resumeCase :: String -> Source -> F -> ByteString -> ByteString -> Integer -> Want -> RefCase
resumeCase label s f committed cp readAt = RefCase label (resumeArgs s committed cp (inlineC f.bytes) readAt) []

grammarResumeCases :: [RefCase]
grammarResumeCases =
  [ resumeCase ("field 2 at item " <> show n) everyField f2 (grammarDigest cp) cp (-1) (Returns (walkOpenedD everyField f2 2 True (-1) cp))
  | n <- [0 .. 3]
  , let cp = grammarAt everyField 2 f2 n
  ]
    <> [ resumeCase "field 6 at item 2" everyField f6 (grammarDigest cp6) cp6 1 (Returns (walkOpenedD everyField f6 6 True 1 cp6))
       , RefCase "certified field 2 at item 16" (resumeArgs tier3 (grammarDigest cpBig) cpBig certified2 0) refs2 (Returns (walkOpenedD tier3 big2 2 True 0 cpBig))
       , bad "another digest" (grammarDigest (grammarAt everyField 2 f2 2)) cp1
       , bad "a checkpoint of another transaction" `on` grammarCheckpoint zero32 2 (commitmentOf everyField 2) (total f2) 3 1 (offsets f2 !! 1)
       , bad "a checkpoint of another commitment" `on` grammarCheckpoint (txIdOf everyField) 2 zero32 (total f2) 3 1 (offsets f2 !! 1)
       , bad "a checkpoint of another total" `on` grammarCheckpoint (txIdOf everyField) 2 (commitmentOf everyField 2) (total f2 + 1) 3 1 (offsets f2 !! 1)
       , bad "a checkpoint of another count" `on` grammarCheckpoint (txIdOf everyField) 2 (commitmentOf everyField 2) (total f2) 4 1 (offsets f2 !! 1)
       , bad "a checkpoint inside the header" `on` grammarCheckpoint (txIdOf everyField) 2 (commitmentOf everyField 2) (total f2) 3 0 0
       , bad "a checkpoint complete before the end" `on` grammarCheckpoint (txIdOf everyField) 2 (commitmentOf everyField 2) (total f2) 3 3 (offsets f2 !! 2)
       , bad "a checkpoint past its count" `on` grammarCheckpoint (txIdOf everyField) 2 (commitmentOf everyField 2) (total f2) 3 4 (total f2)
       , bad "a checkpoint past its total" `on` grammarCheckpoint (txIdOf everyField) 2 (commitmentOf everyField 2) (total f2) 3 2 (total f2 + 1)
       , bad "a checkpoint at an item running past the end" `on` grammarCheckpoint (txIdOf everyField) 2 (commitmentOf everyField 2) (total f2) 3 2 (total f2 - 2)
       , bad "a checkpoint of field 9" `on` grammarCheckpoint (txIdOf everyField) 9 (commitmentOf everyField 2) (total f2) 3 1 (offsets f2 !! 1)
       , bad "a checkpoint of field 0" `on` grammarCheckpoint (txIdOf everyField) 0 (commitmentOf everyField 0) (total f0) 3 1 (offsets f0 !! 1)
       , bad "a checkpoint with head 59 at 37" `on` (BS.take 37 cp1 <> "\x59" <> BS.drop 38 cp1)
       , bad "a checkpoint with head 42 at 71" `on` (BS.take 71 cp1 <> "\x42" <> BS.drop 72 cp1)
       , bad "a checkpoint of 88 bytes" `on` (cp1 <> "\x00")
       , bad "a checkpoint with a scalar over 65,535" `on` (BS.take 76 cp1 <> "\x01\x00\x03" <> BS.drop 79 cp1)
       , bad "a checkpoint with array head 86" `on` ("\x86" <> BS.drop 1 cp1)
       , -- A position inside an item that happens to read as a head.
         resumeCase "a checkpoint at a head inside an item" everyField' f2' (grammarDigest inner) inner (-1) (Returns (walkOpenedD everyField' f2' 2 True (-1) inner))
       ]
    <> [ bad ("a checkpoint with byte " <> show n <> " changed") `on` alterAt n cp1
       | n <- [1, 2, 35, 38, 75, 79, 83]
       ]
  where
    cp1 = grammarAt everyField 2 f2 1
    cp6 = grammarAt everyField 6 f6 2
    (refs2, certified2) = chunkedRefs tier3 2
    cpBig = grammarAt tier3 2 big2 16
    bad label committed cp = resumeCase label everyField f2 committed cp (-1) Fails
    on f cp = f (grammarDigest cp) cp
    -- Item 0's payload is `41 00`: from offset 2 it reads as a one-byte item.
    f2' = field ["\x41\x00", bs 5 0x01]
    everyField' = src [(2, f2')]
    inner = grammarCheckpoint (txIdOf everyField') 2 (commitmentOf everyField' 2) (total f2') 2 1 2

certifyCases :: [RefCase]
certifyCases =
  [ certify ("field 2 from " <> show from <> " by " <> show budget) everyField f2 from budget (Returns (B (grammarAt everyField 2 f2 (min 3 (from + budget)))))
  | from <- [0, 1, 3]
  , budget <- [0, 1, 2, 3, 10]
  ]
    <> [ certify "a budget of -1" everyField f2 0 (-1) Fails
       , certify "a complete checkpoint, a budget of -1" everyField f2 3 (-1) Fails
       , certify "big field 2 by 20" tier3' big2 0 20 (Returns (B (grammarAt tier3' 2 big2 20)))
       , certifyRaw "three items declaring four" short 0 4 Fails
       , certifyRaw "three items declaring four, by 2" short 0 2 (Returns (B (grammarCheckpoint (txIdOf shortSource) 2 (blake short) (len short) 4 2 (offsets f2 !! 2))))
       , certifyRaw "a trailing byte" trailing 0 3 Fails
       , certifyRaw "a trailing byte, by 2" trailing 0 2 (Returns (B (grammarCheckpoint (txIdOf trailingSource) 2 (blake trailing) (len trailing) 3 2 (offsets f2 !! 2))))
       , certifyRaw "an item running past the end" past 0 1 Fails
       , certifyRaw "a non-minimal item head" nonMinimal 0 1 Fails
       , RefCase "certified big field 2 from 16 by 2" (certifyArgs tier3 big2 16 2 certified2) refs2 (Returns (B (grammarAt tier3 2 big2 18)))
       ]
  where
    tier3' = src [(2, big2)]
    certifyArgs s f from budget c = let cp = grammarAt s 2 f from in [verifiedD s (witnessHash s), witnessD s, B (grammarDigest cp), B cp, c, B fpH, I budget]
    certify label s f from budget = RefCase label (certifyArgs s f from budget (inlineC f.bytes)) []
    (refs2, certified2) = chunkedRefs tier3 2
    len = toInteger . BS.length
    rawSource p = source [(2, p)]
    certifyRaw label p from budget =
      let s = rawSource p
          hl = if BS.take 1 p == "\x98" then 2 else 1
          declared = case BS.unpack (BS.take 1 p) of
            [h] | h >= 0x80 && h <= 0x97 -> toInteger h - 0x80
            _ -> 0
          cp = grammarCheckpoint (txIdOf s) 2 (blake p) (len p) declared from hl
       in RefCase label [verifiedD s (witnessHash s), witnessD s, B (grammarDigest cp), B cp, inlineC p, B fpH, I budget] []
    short = "\x84" <> BS.drop 1 f2.bytes
    shortSource = rawSource short
    trailing = f2.bytes <> "\x00"
    trailingSource = rawSource trailing
    past = "\x82\x45\x00\x00\x40"
    nonMinimal = "\x81\x58\x01\x00"

certifiedWalkCases :: [RefCase]
certifiedWalkCases =
  [ resumeCase "a complete position" everyField f2 (grammarDigest done) done 1 (Returns (walkOpenedD everyField f2 2 True 1 (walkAt everyField 2 f2 0)))
  , resumeCase "an incomplete position" everyField f2 (grammarDigest mid) mid (-1) Fails
  , RefCase "a complete certified position" (resumeArgs tier3 (grammarDigest bigDone) bigDone certified2 19) refs2 (Returns (walkOpenedD tier3 big2 2 True 19 (walkAt tier3 2 big2 0)))
  ]
  where
    done = grammarAt everyField 2 f2 3
    mid = grammarAt everyField 2 f2 2
    bigDone = grammarAt tier3 2 big2 20
    (refs2, certified2) = chunkedRefs tier3 2

walkOpenCases :: [RefCase]
walkOpenCases =
  [ doorCase (name <> " field " <> show fi) how everyField fi f 0 (Returns (walkOpenedD everyField f fi False 0 (walkAt everyField fi f 0)))
  | (fi, f) <- [(0, f0), (2, f2), (3, f3), (6, f6), (7, f7), (8, f8)]
  , (name, how) <- [("inline", Inline), ("raw", Raw)]
  ]
    <> [ doorCase "an empty field" Inline everyField 5 f5 (-1) (Returns (walkOpenedD everyField f5 5 False (-1) (walkAt everyField 5 f5 0)))
       , doorCase "certified field 3" Certified tier3 3 big3 7 (Returns (walkOpenedD tier3 big3 3 False 7 (walkAt tier3 3 big3 0)))
       , doorCase "certified field 2" Certified tier3 2 big2 (-1) Fails
       , doorCase "field 9" Inline everyField 9 f8 (-1) Fails
       ]

-- | `open_field_walk` with a continuation that reads only the offset: the count is still checked.
walkOffsetCases :: [RefCase]
walkOffsetCases = [doorCase "certified field 2, the offset alone read" Certified tier3 2 big2 (-1) Fails]

grammarHashCases :: [RefCase]
grammarHashCases =
  [ doorCase ("field " <> show fi <> " " <> name) how s fi f 0 (Returns (B (grammarDigest (grammarAt s fi f 0))))
  | (fi, f, s, name, how) <- [(2, f2, everyField, "inline", Inline), (6, f6, everyField, "raw", Raw), (2, big2, tier3, "certified", Certified)]
  ]
    `withArgsAll` take 5

withArgsAll :: [RefCase] -> ([Data] -> [Data]) -> [RefCase]
withArgsAll cs f = [RefCase c.name (f c.args) c.refs c.want | c <- cs]

hashCases :: [RefCase]
hashCases =
  [ RefCase ("field " <> show fi) (take 5 (doorArgs everyField fi (inlineC f.bytes) 0)) [] (Returns (B (walkDigest (walkAt everyField fi f 0))))
  | (fi, f) <- [(0, f0), (2, f2), (7, f7)]
  ]

walkResumeCases :: [RefCase]
walkResumeCases =
  [ resumeCase ("field 0 at item " <> show n) everyField f0 (walkDigest cp) cp (-1) (Returns (walkOpenedD everyField f0 0 False (-1) cp))
  | n <- [0 .. 3]
  , let cp = walkAt everyField 0 f0 n
  ]
    <> [ resumeCase ("field 2 at item " <> show n) everyField f2 (walkDigest cp) cp 0 (Returns (walkOpenedD everyField f2 2 True 0 cp))
       | n <- [0 .. 3]
       , let cp = walkAt everyField 2 f2 n
       ]
    <> [ RefCase "certified field 2 at item 16" (resumeArgs tier3 (walkDigest cpBig) cpBig certified2 (-1)) refs2 (Returns (walkOpenedD tier3 big2 2 True (-1) cpBig))
       , bad "another digest" f0 (walkDigest (walkAt everyField 0 f0 2)) (walkAt everyField 0 f0 1)
       , bad "another transaction" f0 `on` walkCheckpoint zero32 0 (total f0) 3 1 (offsets f0 !! 1)
       , bad "another total" f0 `on` walkCheckpoint (txIdOf everyField) 0 (total f0 + 40) 3 1 (offsets f0 !! 1)
       , bad "another count" f0 `on` walkCheckpoint (txIdOf everyField) 0 (total f0) 2 1 (offsets f0 !! 1)
       , bad "a fixed offset off the stride" f0 `on` walkCheckpoint (txIdOf everyField) 0 (total f0) 3 1 (offsets f0 !! 1 + 1)
       , bad "an offset inside the header" f2 `on` walkCheckpoint (txIdOf everyField) 2 (total f2) 3 0 0
       , bad "complete before the end" f2 `on` walkCheckpoint (txIdOf everyField) 2 (total f2) 3 3 (offsets f2 !! 2)
       , bad "an item running past the end" f2 `on` walkCheckpoint (txIdOf everyField) 2 (total f2) 3 2 (total f2 - 2)
       , bad "a checkpoint of field 9" f2 `on` walkCheckpoint (txIdOf everyField) 9 (total f2) 3 1 (offsets f2 !! 1)
       , bad "a checkpoint of 52 bytes" f2 `on` BS.take 52 (walkAt everyField 2 f2 1)
       , bad "a checkpoint with head 44 at 41" f2 `on` let cp = walkAt everyField 2 f2 1 in BS.take 41 cp <> "\x44" <> BS.drop 42 cp
       , bad "a checkpoint with a count over 65,535" f2 `on` let cp = walkAt everyField 2 f2 1 in BS.take 42 cp <> "\x01\x00\x03" <> BS.drop 45 cp
       , bad "a checkpoint with a total of 0" f5 `on` walkCheckpoint (txIdOf everyField) 5 0 0 0 0
       , bad "a next index past the count" f2 `on` walkCheckpoint (txIdOf everyField) 2 (total f2) 3 4 (offsets f2 !! 1)
       ]
    <> [ bad ("a checkpoint with byte " <> show n <> " changed") f2 `on` alterAt n (walkAt everyField 2 f2 1)
       | n <- [0, 1, 2, 35, 37, 45, 49]
       ]
  where
    (refs2, certified2) = chunkedRefs tier3 2
    cpBig = walkAt tier3 2 big2 16
    bad label f committed cp = resumeCase label everyField f committed cp (-1) Fails
    on f cp = f (walkDigest cp) cp

bodyResumeCases :: [RefCase]
bodyResumeCases =
  [ dropWitness (resumeCase "field 2 at item 1" everyField f2 (walkDigest cp2) cp2 (-1) (Returns (walkOpenedD everyField f2 2 True (-1) cp2)))
  , dropWitness (resumeCase "field 0 at item 2" everyField f0 (walkDigest cp0) cp0 1 (Returns (walkOpenedD everyField f0 0 False 1 cp0)))
  , dropWitness (resumeCase "field 6 at item 1" everyField f6 (walkDigest cp6) cp6 (-1) Fails)
  ]
  where
    cp2 = walkAt everyField 2 f2 1
    cp0 = walkAt everyField 0 f0 2
    cp6 = walkAt everyField 6 f6 1

grammarOpenPort :: Half -> (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData))
grammarOpenPort half = plam $ \a refs ->
  pverifiedOf (pat 0 a) $ \verified ->
    pwitnessSetOf (pat 1 a) $ \ws ->
      (case half of WitnessField -> popenWitnessFieldGrammarCertification; _ -> popenFieldGrammarCertification) verified ws (pint 2 a) (pat 3 a) refs (pbytes 4 a) $ \view gc ->
        pconstrOf 0 [psummary view (pint 5 a), pbytesD (pencodeFieldGrammarCheckpoint gc)]

resumePort ::
  (forall s r. Verified s -> WitnessSet s -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> (FieldView s -> c s -> Term s r) -> Term s r) ->
  (forall s. c s -> Term s PByteString) ->
  (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData))
resumePort resume encode = plam $ \a refs ->
  pverifiedOf (pat 0 a) $ \verified ->
    pwitnessSetOf (pat 1 a) $ \ws ->
      resume verified ws (pbytes 2 a) (pbytes 3 a) (pat 4 a) refs (pbytes 5 a) $ \view cp ->
        pconstrOf 0 [psummary view (pint 6 a), pbytesD (encode cp)]

-- Components --------------------------------------------------------------------

inputCases :: [ProbeCase]
inputCases =
  [ProbeCase ("golden spend input " <> show n) [B (inputItem n)] (Returns (Constr 0 [B (bs 32 (fromInteger n)), I n])) | n <- [0, 23, 65_535]]
    <> [ ProbeCase "a 59 0020 head" [B ("\x82\x59\x00\x20" <> zero32 <> "\x19\x00\x01")] Fails
       , ProbeCase "37 bytes" [B (BS.take 37 (inputItem 1))] Fails
       , ProbeCase "an array of three" [B ("\x83" <> BS.drop 1 (inputItem 1))] Fails
       , ProbeCase "an index head 18" [B (BS.take 35 (inputItem 1) <> "\x18\x00\x01")] Fails
       , ProbeCase "a 33-byte tx-id head" [B ("\x82\x58\x21" <> BS.drop 3 (inputItem 1))] Fails
       ]

definiteBytesCases :: [ProbeCase]
definiteBytesCases =
  [ ProbeCase label [B b, I offset] (maybe Fails (\(next, payload) -> Returns (Constr 0 [I next, B payload])) expected)
  | (label, b, offset, expected) <-
      [ ("a short head", "\x43\x01\x02\x03", 0, Just (4, "\x01\x02\x03"))
      , ("an empty string", "\x40", 0, Just (1, ""))
      , ("58 18", "\x58\x18" <> bs 24 9, 0, Just (26, bs 24 9))
      , ("a non-minimal 58 01", "\x58\x01\xaa", 0, Just (3, "\xaa"))
      , ("a non-minimal 59 0002", "\x00\x59\x00\x02\xaa\xbb", 1, Just (6, "\xaa\xbb"))
      , ("5a", "\x5a\x00\x00\x00\x02\xaa\xbb", 0, Just (7, "\xaa\xbb"))
      , ("a payload cut short", "\x45\x01\x02", 0, Just (6, "\x01\x02"))
      , ("a head 5b", "\x5b\x00", 0, Nothing)
      , ("a head 60", "\x60", 0, Nothing)
      , ("a head 3f", "\x3f", 0, Nothing)
      , ("a 58 head at the end", "\x58", 0, Nothing)
      , ("a 5a head cut short", "\x5a\x00\x00\x00", 0, Nothing)
      , ("an offset past the end", "\x40", 1, Nothing)
      , ("an offset of -1", "\x40", -1, Nothing)
      ]
  ]

{- | The bytes of each function compiled alone. The source, the witness set
and a view given as data are read by the adapters of
"Kernels.NativeTxSupport", which are counted; a door's result is its
commitment, total and count.
-}
sizes :: TestTree
sizes =
  testCaseInfo "sizes of the functions alone, in bytes" . pure . unlines $
    [printf "%-60s %6d" label (SBS.length (serialiseScript script)) | (label, script) <- entries]
  where
    opened :: Term s PByteString -> FieldView s -> Term s PData
    opened c v = pconstrOf 0 [pbytesD c, pforgetData (pdata (v.fvTotal + v.fvDeclared))]
    doorAlone half door = compiled $ plam $ \verified ws fi carriage refs policy ->
      pverifiedOf verified $ \v -> pwitnessSetOf ws $ \w -> pfieldView half door v w fi carriage refs policy opened
    withView :: (forall s. FieldView s -> Term s PData) -> Script
    withView f = compiled $ plam $ \view -> pviewOf view f
    encodedWith :: (forall s. Verified s -> WitnessSet s -> Term s PData) -> Script
    encodedWith f = compiled $ plam $ \verified ws -> pverifiedOf verified $ \v -> pwitnessSetOf ws $ \w -> f v w
    entries :: [(String, Script)]
    entries =
      [ ("the adapters alone (source, witness set)", encodedWith (\v _ -> pbytesD v.verifiedTxId))
      , ("authenticated_field_view_with_commitment", doorAlone AnyField Walked)
      , ("authenticated_resumable_field_view_with_commitment", doorAlone AnyField Resumable)
      , ("authenticated_resumable_body_field_view_with_commitment", doorAlone BodyField Resumable)
      , ("authenticated_resumable_witness_field_view_with_commitment", doorAlone WitnessField Resumable)
      , ("the view adapter alone", withView (\v -> pforgetData (pdata v.fvTotal)))
      , ("field_item_at", compiled $ plam $ \view i -> pviewOf view $ \v -> pbytesD (pfieldItemAt v i))
      , ("field_item_count", withView (\v -> pforgetData (pdata (pfieldItemCount v))))
      , ("field_item_extent", compiled $ plam $ \view i -> pviewOf view $ \v -> pfieldItemExtent v i $ \o l -> pforgetData (pdata (o + l)))
      , ( "open_field_grammar_certification"
        , compiled $ plam $ \verified ws fi carriage refs policy -> pverifiedOf verified $ \v -> pwitnessSetOf ws $ \w ->
            popenFieldGrammarCertification v w fi carriage refs policy $ \_ gc -> pbytesD (pencodeFieldGrammarCheckpoint gc)
        )
      , ( "resume_field_grammar_certification_from_commitment"
        , compiled $ plam $ \verified ws committed cp carriage refs policy -> pverifiedOf verified $ \v -> pwitnessSetOf ws $ \w ->
            presumeFieldGrammarCertificationFromCommitment v w committed cp carriage refs policy $ \_ gc -> pforgetData (pdata gc.gcNext)
        )
      , ( "certify_field_grammar (a view and a position as data)"
        , compiled $ plam $ \view fi t c total declared next offset budget -> pviewOf view $ \v ->
            pcertifyFieldGrammarBudget v (FieldGrammarCheckpoint t fi c total declared next offset) budget $ \gc -> pforgetData (pdata gc.gcOffset)
        )
      , ( "open_certified_field_walk_from_grammar_commitment"
        , compiled $ plam $ \verified ws committed cp carriage refs policy -> pverifiedOf verified $ \v -> pwitnessSetOf ws $ \w ->
            popenCertifiedFieldWalkFromGrammarCommitment v w committed cp carriage refs policy $ \_ wc -> pforgetData (pdata wc.wcItemCount)
        )
      , ( "open_field_walk"
        , compiled $ plam $ \verified ws fi carriage refs policy -> pverifiedOf verified $ \v -> pwitnessSetOf ws $ \w ->
            popenFieldWalk v w fi carriage refs policy $ \_ wc -> pforgetData (pdata wc.wcItemCount)
        )
      , ( "resume_field_walk_from_commitment"
        , compiled $ plam $ \verified ws committed cp carriage refs policy -> pverifiedOf verified $ \v -> pwitnessSetOf ws $ \w ->
            presumeFieldWalkFromCommitment v w committed cp carriage refs policy $ \_ wc -> pforgetData (pdata wc.wcNext)
        )
      , ( "encode_field_walk_checkpoint and its hash"
        , compiled $ plam $ \t fi total count next offset -> pbytesD (pfieldWalkCheckpointHash (FieldWalkCheckpoint t fi total count next offset))
        )
      , ("decode_midgard_tx_input_cbor", compiled $ plam $ \b -> pdecodeMidgardTxInputCbor b $ \i -> pconstrOf 0 [pbytesD i.inputTxId, pforgetData (pdata i.inputOutputIndex)])
      , ("decode_definite_bytes_at", compiled $ plam $ \b o -> pdecodeDefiniteBytesAt b o $ \next payload -> pconstrOf 0 [pforgetData (pdata next), pbytesD payload])
      ]

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "native_tx_field_access_v1, native_tx_machine_walk_v1"
    [ sizes
    , door "authenticated_field_view" (doorPort AnyField Walked False) (summaryOnly <$> doorCases False (const True) openedD)
    , door "authenticated_field_view_with_commitment" (doorPort AnyField Walked True) (doorCases False (const True) openedD)
    , door "authenticated_resumable_field_view_with_commitment" (doorPort AnyField Resumable True) (doorCases True (const True) openedD)
    , door "authenticated_resumable_body_field_view_with_commitment" bodyPort (dropWitness <$> doorCases True (< 6) openedD)
    , door "authenticated_resumable_witness_field_view_with_commitment" (doorPort WitnessField Resumable True) (doorCases True (>= 6) openedD)
    , access "field_item_at" (plam $ \a -> pviewOf (pat 0 a) $ \v -> pbytesD (pfieldItemAt v (pint 1 a))) itemAtCases
    , access "field_item_count" (plam $ \a -> pviewOf (pat 0 a) $ \v -> pforgetData (pdata (pfieldItemCount v))) countCases
    , access "field_item_extent" (plam $ \a -> pviewOf (pat 0 a) $ \v -> pfieldItemExtent v (pint 1 a) $ \o l -> plistData # (pconsBuiltin # pforgetData (pdata o) # (pconsBuiltin # pforgetData (pdata l) # pcon PNil))) extentCases
    , access "field_view_stride" (plam $ \a -> pviewOf (pat 0 a) $ \v -> pforgetData (pdata v.fvStride)) strideCases
    , walk "open_field_grammar_certification" (grammarOpenPort AnyField) (openingCases (\fi -> stride fi == 0))
    , walk "open_witness_field_grammar_certification" (grammarOpenPort WitnessField) (openingCases (\fi -> fi >= 6 && stride fi == 0))
    , walk "resume_field_grammar_certification_from_commitment" (resumePort presumeFieldGrammarCertificationFromCommitment pencodeFieldGrammarCheckpoint) grammarResumeCases
    , walk
        "certify_field_grammar"
        ( plam $ \a refs ->
            pverifiedOf (pat 0 a) $ \verified ->
              pwitnessSetOf (pat 1 a) $ \ws ->
                presumeFieldGrammarCertificationFromCommitment verified ws (pbytes 2 a) (pbytes 3 a) (pat 4 a) refs (pbytes 5 a) $ \view gc ->
                  pcertifyFieldGrammarBudget view gc (pint 6 a) $ \gc' -> pbytesD (pencodeFieldGrammarCheckpoint gc')
        )
        certifyCases
    , walk "open_certified_field_walk_from_grammar_commitment" (resumePort popenCertifiedFieldWalkFromGrammarCommitment pencodeFieldWalkCheckpoint) certifiedWalkCases
    , walk
        "open_field_walk"
        ( plam $ \a refs ->
            pverifiedOf (pat 0 a) $ \verified ->
              pwitnessSetOf (pat 1 a) $ \ws ->
                popenFieldWalk verified ws (pint 2 a) (pat 3 a) refs (pbytes 4 a) $ \view wc ->
                  pconstrOf 0 [psummary view (pint 5 a), pbytesD (pencodeFieldWalkCheckpoint wc)]
        )
        walkOpenCases
    , walk
        "open_field_walk"
        ( plam $ \a refs ->
            pverifiedOf (pat 0 a) $ \verified ->
              pwitnessSetOf (pat 1 a) $ \ws ->
                popenFieldWalk verified ws (pint 2 a) (pat 3 a) refs (pbytes 4 a) $ \_ wc -> pforgetData (pdata wc.wcOffset)
        )
        walkOffsetCases
    , walk
        "field_grammar_checkpoint_hash"
        ( plam $ \a refs ->
            pverifiedOf (pat 0 a) $ \verified ->
              pwitnessSetOf (pat 1 a) $ \ws ->
                popenFieldGrammarCertification verified ws (pint 2 a) (pat 3 a) refs (pbytes 4 a) $ \_ gc -> pbytesD (pfieldGrammarCheckpointHash gc)
        )
        grammarHashCases
    , access "field_read_range" (plam $ \a -> pviewOf (pat 0 a) $ \v -> pbytesD (v.fvRead # pint 1 a # pint 2 a)) readRangeCases
    , walk
        "field_walk_checkpoint_hash"
        ( plam $ \a refs ->
            pverifiedOf (pat 0 a) $ \verified ->
              pwitnessSetOf (pat 1 a) $ \ws ->
                popenFieldWalk verified ws (pint 2 a) (pat 3 a) refs (pbytes 4 a) $ \_ wc -> pbytesD (pfieldWalkCheckpointHash wc)
        )
        hashCases
    , walk "resume_field_walk_from_commitment" (resumePort presumeFieldWalkFromCommitment pencodeFieldWalkCheckpoint) walkResumeCases
    , walk
        "resume_body_field_walk_from_commitment"
        ( plam $ \a refs ->
            pverifiedOf (pat 0 a) $ \verified ->
              presumeBodyFieldWalkFromCommitment verified (pbytes 1 a) (pbytes 2 a) (pat 3 a) refs (pbytes 4 a) $ \view wc ->
                pconstrOf 0 [psummary view (pint 5 a), pbytesD (pencodeFieldWalkCheckpoint wc)]
        )
        bodyResumeCases
    , probe
        ledger
        "native_tx_components.decode_midgard_tx_input_cbor.mint"
        (plam $ \a -> pdecodeMidgardTxInputCbor (pbytes 0 a) $ \input -> pconstrOf 0 [pbytesD input.inputTxId, pforgetData (pdata input.inputOutputIndex)])
        inputCases
    , probe
        ledger
        "native_tx_components.decode_definite_bytes_at.mint"
        (plam $ \a -> pdecodeDefiniteBytesAt (pbytes 0 a) (pint 1 a) $ \next payload -> pconstrOf 0 [pforgetData (pdata next), pbytesD payload])
        definiteBytesCases
    ]
  where
    door :: Text -> (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData)) -> [RefCase] -> TestTree
    door function = probeWithInputs ledger ("native_tx_field_access_v1." <> function <> ".mint")
    walk :: Text -> (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData)) -> [RefCase] -> TestTree
    walk function = probeWithInputs ledger ("native_tx_machine_walk_v1." <> function <> ".mint")
    access function = probe ledger ("native_tx_field_access_v1." <> function <> ".mint")
    -- `authenticated_field_view` gives the summary alone.
    summaryOnly c = RefCase c.name c.args c.refs $ case c.want of
      Returns (Constr 0 [_, summary]) -> Returns summary
      w -> w
