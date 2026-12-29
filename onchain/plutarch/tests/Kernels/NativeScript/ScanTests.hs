{- | @native_script_scan_v1@ against its probes. Expected values come from a
transcription of the Aiken functions over "Kernels.Cbor.Model"'s head reader
(the model below re-checks every well-formedness condition where the port
checks only the ones that can change), from the native-script model of
"Kernels.NativeScript.Model" for the two drivers, and from the Aiken test's
cross-language golden.
-}
module Kernels.NativeScript.ScanTests (
  tests,
  -- * Shared with the worst-case measurements
  wide,
  deep,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cbor.Batch (probes, withCost)
import Kernels.Cbor.Model (headAt, minimalHead, serialise)
import Kernels.NativeScript.Model
import Midgard.Lib.Data (pat, pcaseList, pconstr, pconstrFields, pconstrOf, pfieldsN, (#&&))
import Midgard.Lib.NativeScript.Scan
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Probe (ProbeCase (..), Want (..))

-- The model --------------------------------------------------------------------------

type Tok = (Integer, Integer, Integer, Integer, ByteString, Integer)

data Frame = Frame ByteString Integer Integer Integer Integer Integer

data Control = Control Integer Integer Integer Integer Integer ByteString Integer Integer

data Step = Adv Control | Inv | NodeLim | DepthLim

len :: ByteString -> Integer
len = toInteger . BS.length

slice :: Integer -> Integer -> ByteString -> ByteString
slice o n = BS.take (fromInteger n) . BS.drop (fromInteger o)

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

ser :: Integer -> ByteString
ser = serialise . I

encBytes :: ByteString -> ByteString
encBytes b = minimalHead 2 (len b) <> b

limit :: Integer
limit = 16_384

headerM :: ByteString -> Integer -> Maybe (Integer, Integer, Integer)
headerM chunk itemLength = do
  (o1, outer) <- headAt chunk 0 4
  if outer /= 2
    then Nothing
    else do
      (o2, language) <- headAt chunk o1 0
      (o3, n) <- headAt chunk o2 2
      if language `elem` [0, 3, 128] && o3 + n == itemLength then Just (language, o3, n) else Nothing

tokenHeadM :: ByteString -> Integer -> Maybe (Integer, Integer, Integer)
tokenHeadM w off = do
  (o1, outer) <- headAt w off 4
  (o2, tag) <- headAt w o1 0
  Just (outer, tag, o2)

sigPayloadM, atLeastPayloadM :: ByteString -> Integer -> Integer -> Maybe Tok
sigPayloadM w off abs' = case headAt w off 2 of
  Just (n, 28) | n + 28 <= len w -> Just (0, abs' + n + 28 - off, 0, 0, slice n 28 w, 0)
  _ -> Nothing
atLeastPayloadM w off abs' = do
  (a, required) <- headAt w off 0
  (n, c) <- headAt w a 4
  if c <= limit then Just (3, abs' + n - off, c, required, "", 0) else Nothing

allOrAnyPayloadM, timelockPayloadM :: ByteString -> Integer -> Integer -> Integer -> Maybe Tok
allOrAnyPayloadM w off abs' kind
  | kind /= 1 && kind /= 2 = Nothing
  | otherwise = do
      (n, c) <- headAt w off 4
      if c <= limit then Just (kind, abs' + n - off, c, 0, "", 0) else Nothing
timelockPayloadM w off abs' kind
  | kind /= 4 && kind /= 5 = Nothing
  | otherwise = (\(n, s) -> (kind, abs' + n - off, 0, 0, "", s)) <$> headAt w off 0

-- | @token_at_v1@ as Aiken writes it: the general head reads, then the kind's checks.
tokenAtM :: ByteString -> Integer -> Integer -> Maybe Tok
tokenAtM w off abs' = do
  (outer, tag, n) <- tokenHeadM w off
  case tag of
    0 -> case headAt w n 2 of
      Just (k, 28) | outer == 2 && k + 28 <= len w -> Just (0, abs' + k + 28 - off, 0, 0, slice k 28 w, 0)
      _ -> Nothing
    _
      | tag == 1 || tag == 2 -> do
          (cn, c) <- headAt w n 4
          if outer == 2 && c <= limit then Just (tag, abs' + cn - off, c, 0, "", 0) else Nothing
      | tag == 3 -> do
          (a, required) <- headAt w n 0
          (cn, c) <- headAt w a 4
          if outer == 3 && c <= limit then Just (3, abs' + cn - off, c, required, "", 0) else Nothing
      | tag == 4 || tag == 5 -> do
          (sn, s) <- headAt w n 0
          if outer == 2 then Just (tag, abs' + sn - off, 0, 0, "", s) else Nothing
      | otherwise -> Nothing

frameWfM :: Frame -> Bool
frameWfM (Frame t k c r v q) =
  len t `elem` [0, 32] && 1 <= k && k <= 3 && 0 < c && c <= limit && 0 < r && r <= c && 0 <= v && v <= c - r && (if k == 3 then q >= 0 else q == 0)

hashFrameM :: Frame -> Maybe ByteString
hashFrameM f@(Frame t k c r v q)
  | frameWfM f = Just (blake ("MidgardNativeScriptScanFrameV1" <> minimalHead 4 6 <> encBytes t <> foldMap ser [k, c, r, v, q]))
  | otherwise = Nothing

frameForTokenM :: Tok -> ByteString -> Maybe Frame
frameForTokenM (k, _, c, q, _, _) t
  | 1 <= k && k <= 3 && 0 < c && c <= limit = Just (Frame t k c c 0 q)
  | otherwise = Nothing

emptyContainerM :: Tok -> Maybe Bool
emptyContainerM (k, _, c, q, _, _)
  | c /= 0 = Nothing
  | k == 1 = Just True
  | k == 2 = Just False
  | k == 3 = Just (q == 0)
  | otherwise = Nothing

data FrameResult = Pending Frame | Complete ByteString Bool

applyChildM :: Frame -> Bool -> Maybe FrameResult
applyChildM f@(Frame t k c r v q) child
  | not (frameWfM f) = Nothing
  | r == 1 = Just (Complete t (if k == 1 then v' == c else if k == 2 then v' > 0 else v' >= q))
  | otherwise = Just (Pending (Frame t k c (r - 1) v' q))
  where
    v' = v + if child then 1 else 0

controlWfM :: Control -> Bool
controlWfM (Control v stage start cursor end root d n) =
  and
    [ v == 1
    , 0 <= stage && stage <= 3
    , start >= 0
    , end > start
    , cursor >= start
    , cursor <= end
    , 0 <= d && d <= limit
    , 0 <= n && n <= limit
    , if d == 0 then root == "" else len root == 32
    , case stage of
        0 -> cursor < end
        1 -> d > 0 && len root == 32
        2 -> d == 0 && root == ""
        _ -> cursor == end && d == 0 && root == "" && n > 0
    ]

encodeM :: Control -> Maybe ByteString
encodeM c@(Control _ stage start cursor end root d n)
  | controlWfM c = Just (minimalHead 4 8 <> ser 1 <> foldMap ser [stage, start, cursor, end] <> encBytes root <> ser d <> ser n)
  | otherwise = Nothing

advancedM :: Control -> Step
advancedM c = if controlWfM c then Adv c else Inv

tokenStepM :: Control -> ByteString -> Integer -> Maybe Step
tokenStepM c@(Control v stage start cursor end root d n) w wo
  | not (controlWfM c && stage == 0 && wo >= 0 && wo < len w) = Nothing
  | otherwise = Just $ case tokenAtM w wo cursor of
      Nothing -> Inv
      Just tok@(k, next, count, _, _, _)
        | next <= cursor || next > end -> Inv
        | n + 1 > limit -> NodeLim
        | 1 <= k && k <= 3 && count > 0 ->
            if d + 1 > limit
              then DepthLim
              else case frameForTokenM tok root >>= hashFrameM of
                Nothing -> Inv
                Just h -> advancedM (Control v stage start next end h (d + 1) (n + 1))
        | otherwise -> advancedM (Control v (if d > 0 then 1 else 2) start next end root d (n + 1))

frameStepM :: Control -> Frame -> Maybe Step
frameStepM c@(Control v stage start cursor end root d n) f
  | not (controlWfM c && stage == 1 && frameWfM f && hashFrameM f == Just root) = Nothing
  | otherwise = case applyChildM f False of
      Just (Pending next) -> advancedM . (\h -> Control v 0 start cursor end h d n) <$> hashFrameM next
      Just (Complete t _) -> Just (advancedM (Control v (if d - 1 > 0 then 1 else 2) start cursor end t (d - 1) n))
      Nothing -> Nothing

finalizeM :: Control -> Maybe Step
finalizeM c@(Control v stage start cursor end root d n)
  | not (controlWfM c && stage == 2) = Nothing
  | cursor == end && n > 0 = Just (advancedM (Control v 3 start cursor end root d n))
  | otherwise = Just Inv

terminalM :: Control -> Bool
terminalM c@(Control _ stage _ _ _ _ _ _) = controlWfM c && stage == 3

-- As Data -------------------------------------------------------------------------------

tokD :: Tok -> Data
tokD (k, n, c, q, key', s) = Constr 0 [I k, I n, I c, I q, B key', I s]

frameD :: Frame -> Data
frameD (Frame t k c r v q) = Constr 0 [B t, I k, I c, I r, I v, I q]

controlD :: Control -> Data
controlD (Control v stage start cursor end root d n) = Constr 0 [I v, I stage, I start, I cursor, I end, B root, I d, I n]

stepD :: Step -> Data
stepD = \case
  Adv c -> Constr 0 [controlD c]
  Inv -> Constr 1 []
  NodeLim -> Constr 2 []
  DepthLim -> Constr 3 []

opt :: (a -> Data) -> Maybe a -> Data
opt f = maybe none (some . f)

orFails :: Maybe Data -> Want
orFails = maybe Fails Returns

-- Ports as the probes see them ------------------------------------------------------------

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n a = pasByteStr # pat n a

num :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
num n a = pasInt # pat n a

flag :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
flag n a = pconstr (pat n a) $ \i _ -> i #== 1

intT :: Term s PInteger -> Term s PData
intT = pforgetData . pdata

bytesT :: Term s PByteString -> Term s PData
bytesT = pforgetData . pdata

boolT :: Term s PBool -> Term s PData
boolT b = pif b (pconstrOf 1 []) (pconstrOf 0 [])

optT :: (Term s a -> Term s PData) -> Term s (PMaybe a) -> Term s PData
optT f m = pmatch m $ \case
  PJust x -> pconstrOf 0 [f x]
  PNothing -> pconstrOf 1 []

tokT :: Term s PNativeScriptTokenV1 -> Term s PData
tokT t = pmatch t $ \(PNativeScriptTokenV1 k n c q key' s) -> pconstrOf 0 [intT k, intT n, intT c, intT q, bytesT key', intT s]

tokOf :: Term s PData -> Term s PNativeScriptTokenV1
tokOf d = pfieldsN 6 (pconstrFields d) $ \fs _ -> case fs of
  [k, n, c, q, key', s] -> pcon (PNativeScriptTokenV1 (pasInt # k) (pasInt # n) (pasInt # c) (pasInt # q) (pasByteStr # key') (pasInt # s))
  _ -> perror

frameT :: Term s PNativeScriptFrameV1 -> Term s PData
frameT f = pmatch f $ \(PNativeScriptFrameV1 t k c r v q) -> pconstrOf 0 [bytesT t, intT k, intT c, intT r, intT v, intT q]

controlT :: Term s PStructureControlV1 -> Term s PData
controlT c = pmatch c $ \(PStructureControlV1 v stage start cursor end root d n) ->
  pconstrOf 0 [intT v, intT stage, intT start, intT cursor, intT end, bytesT root, intT d, intT n]

controlOf :: Term s PData -> Term s PStructureControlV1
controlOf d = pfieldsN 8 (pconstrFields d) $ \fs _ -> case fs of
  [v, stage, start, cursor, end, root, dp, n] ->
    pcon (PStructureControlV1 (pasInt # v) (pasInt # stage) (pasInt # start) (pasInt # cursor) (pasInt # end) (pasByteStr # root) (pasInt # dp) (pasInt # n))
  _ -> perror

stepT :: Term s PStructureStepV1 -> Term s PData
stepT r = pmatch r $ \case
  PStructureAdvanced c -> pconstrOf 0 [controlT c]
  PStructureInvalid -> pconstrOf 1 []
  PStructureNodeLimit -> pconstrOf 2 []
  PStructureDepthLimit -> pconstrOf 3 []

-- | The staged driver of the probe's @staged@, on the port.
stagedT :: Term s (PByteString :--> PInteger :--> PData)
stagedT = plam $ \payload pauseAt ->
  ( pfix $ \self -> plam $ \c0 frames step ->
      plet (pif (step #== pauseAt) (pdecodeStructureControlV1 # (pencodeStructureControlV1 # c0)) c0) $ \c ->
        pmatch c $ \(PStructureControlV1 _ stage _ cursor _ root d _) ->
          let go next fs = self # next # fs # (step + 1)
              stepped r k = pmatch r $ \case
                PNothing -> perror
                PJust result -> pmatch result $ \case
                  PStructureAdvanced next -> k next
                  _ -> stepT result
           in pif (stage #== 3) (stepT (pcon (PStructureAdvanced c))) $
                pif
                  (stage #== 0)
                  ( stepped (pstructureTokenStepV1 # c # payload # cursor) $ \next ->
                      pmatch next $ \(PStructureControlV1 _ _ _ _ _ _ d' _) ->
                        pif
                          (d #< d')
                          ( pmatch (ptokenAtV1 # payload # cursor # cursor) $ \case
                              PNothing -> perror
                              PJust tok -> pmatch (pframeForTokenV1 # tok # root) $ \case
                                PNothing -> perror
                                PJust f -> go next (pcon (PSCons f frames))
                          )
                          (go next frames)
                  )
                  ( pif
                      (stage #== 1)
                      ( pmatch frames $ \case
                          PSNil -> perror
                          PSCons f rest -> stepped (pstructureFrameStepV1 # c # f) $ \next ->
                            pmatch next $ \(PStructureControlV1 _ stage' _ _ _ _ _ _) ->
                              pif
                                (stage' #== 0)
                                ( pmatch (papplyChildV1 # f # pconstant False) $ \case
                                    PJust fr -> pmatch fr $ \case
                                      PNativeFramePending pending -> go next (pcon (PSCons pending rest))
                                      _ -> perror
                                    PNothing -> perror
                                )
                                (go next rest)
                      )
                      (stepped (pfinalizeStructureV1 # c) $ \next -> go next frames)
                  )
  )
    # (pinitialStructureControlV1 # 0 # (plengthBS # payload))
    # pcon PSNil
    # 0

-- | The probe's @evaluate@ driver (@eval_token@ and @unwind@ as one loop), on the port.
evaluateT :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PInteger :--> PData)
evaluateT = plam $ \payload signers start end ->
  plet (plengthBS # payload) $ \size ->
    let malformed = pconstrOf 1 []
        member k = (pfix $ \self -> plam $ \xs -> pcaseList xs (pconstant False) (\x rest -> pif (pasByteStr # x #== k) (pconstant True) (self # rest))) # signers
     in ( pfix $ \self -> plam $ \unwinding cursor stack d n valid ->
            let unwindTo v = self # pconstant True # v
             in pif
                  unwinding
                  ( pmatch stack $ \case
                      PSNil -> pif (cursor #== size) (pconstrOf 0 [boolT valid]) malformed
                      PSCons f rest -> pmatch (papplyChildV1 # f # valid) $ \case
                        PNothing -> malformed
                        PJust fr -> pmatch fr $ \case
                          PNativeFramePending pending -> self # pconstant False # cursor # pcon (PSCons pending rest) # d # n # valid
                          PNativeFrameComplete _ completed -> self # pconstant True # cursor # rest # (d - 1) # n # completed
                  )
                  ( pmatch (ptokenAtV1 # payload # cursor # cursor) $ \case
                      PNothing -> malformed
                      PJust tok -> pmatch tok $ \(PNativeScriptTokenV1 kind next count _ key' slot) ->
                        plet (n + 1) $ \n' ->
                          pif (pconstant @PInteger maxNativeScriptNodes #< n') (pconstrOf 2 []) $
                            pif (size #< next) malformed $
                              pif
                                (1 #<= kind #&& kind #<= 3 #&& 0 #< count)
                                ( pif (pconstant @PInteger maxNativeScriptDepth #< d + 1) (pconstrOf 3 []) $
                                    pmatch (pframeForTokenV1 # tok # pconstant "") $ \case
                                      PNothing -> malformed
                                      PJust f ->
                                        pif
                                          (plengthBS # (phashFrameV1 # f) #== 32)
                                          (self # pconstant False # next # pcon (PSCons f stack) # (d + 1) # n' # valid)
                                          perror
                                )
                                ( let leaf v = unwindTo next # stack # d # n' # v
                                   in pif (kind #== 0) (leaf (member key')) $
                                        pif (kind #== 4) (leaf (0 #<= start #&& slot #<= start)) $
                                          pif (kind #== 5) (leaf (0 #<= end #&& end #<= slot)) $
                                            pmatch (pemptyContainerResultV1 # tok) $ \case
                                              PNothing -> malformed
                                              PJust v -> leaf v
                                )
                  )
        )
          # pconstant False
          # 0
          # pcon PSNil
          # 0
          # 0
          # pconstant False

-- Inputs --------------------------------------------------------------------------------

k1, k2, k3 :: ByteString
k1 = key 1
k2 = key 2
k3 = key 3

-- | The Aiken test's cross-language script and its terminal control.
crossLanguage, crossLanguageTerminal :: ByteString
crossLanguage = "\x83\x03\x01\x82\x82\x00\x58\x1c" <> BS.replicate 28 0x44 <> "\x82\x05\x18\x2a"
crossLanguageTerminal = "\x88\x01\x03\x00\x18\x28\x18\x28\x40\x00\x03"

nested :: Script
nested = All [Any [Sig k1, Sig k2], AtLeast 2 [Sig k1, Sig k3, After 100]]

-- | One of every node kind, and at every place a compound has children.
shapes :: [Script]
shapes =
  [ Sig k1
  , After 0
  , After 4_294_967_296
  , Before 23
  , Before 24
  , All []
  , Any []
  , AtLeast 0 []
  , AtLeast 1 []
  , nested
  , All [Sig k2, After 5, Before 500, Any [], AtLeast 0 []]
  , AtLeast 18_446_744_073_709_551_615 [Sig k1]
  , Any [All [AtLeast 1 [Before 7, Sig k3]]]
  , All (repeated 24 (After 1))
  , nestedAlls 20 (Sig k1)
  , Sig poison
  ]

{- | @wide_payload_n(n)@ and @deep_payload(budget)@ of
@native-script-payload-vectors-v1.ak@: one @all@ over @n@ @after 0@ leaves;
@(budget - 3) / 3@ single-child @all@ nodes around one.
-}
wide :: Int -> ByteString
wide n = "\x82\x01" <> minimalHead 4 (toInteger n) <> BS.concat (replicate n "\x82\x04\x00")

deep :: Int -> ByteString
deep budget = BS.concat (replicate ((budget - 3) `div` 3) "\x82\x01\x81") <> "\x82\x04\x00"

-- | Bytes of a small script, each changed several ways, each cut short, one added.
mutants :: ByteString -> [(String, ByteString)]
mutants b =
  [ ("byte " <> show i <> " set to " <> show v, BS.take i b <> BS.singleton v <> BS.drop (i + 1) b)
  | i <- [0 .. BS.length b - 1]
  , v <- [0x00, 0x01, 0x18, 0x81, 0x83, 0xff, BS.index b i + 1]
  , v /= BS.index b i
  ]
    <> [("cut to " <> show n <> " bytes", BS.take n b) | n <- [1 .. BS.length b - 1]]
    <> [("a byte after", b <> "\x00")]

-- | A small script that has every node kind.
small :: Script
small = AtLeast 1 [Sig k1, All [After 24], Any [Before 300]]

ctx :: Ctx
ctx = Ctx [k1] 200 300

sweep :: [(Script, Ctx)]
sweep = runGen 20_261_221 (mapM (const ((,) <$> genScript 32 5 <*> genCtx)) [1 :: Int .. 300])

controls :: [Control]
controls =
  [ Control v stage start cursor end root d n
  | (v, stage, start, cursor, end, root, d, n) <-
      [ (1, 0, 0, 0, 10, "", 0, 0)
      , (2, 0, 0, 0, 10, "", 0, 0)
      , (1, -1, 0, 0, 10, "", 0, 0)
      , (1, 4, 0, 10, 10, "", 0, 1)
      , (1, 0, -1, 0, 10, "", 0, 0)
      , (1, 0, 5, 5, 5, "", 0, 0)
      , (1, 0, 5, 4, 10, "", 0, 0)
      , (1, 0, 0, 11, 10, "", 0, 0)
      , (1, 0, 0, 10, 10, "", 0, 0)
      , (1, 0, 0, 3, 10, h32, 1, 1)
      , (1, 0, 0, 3, 10, h32, limit, limit)
      , (1, 0, 0, 3, 10, h32, limit + 1, 1)
      , (1, 0, 0, 3, 10, "", 0, limit + 1)
      , (1, 0, 0, 3, 10, "", 0, -1)
      , (1, 0, 0, 3, 10, h32, -1, 0)
      , (1, 0, 0, 3, 10, BS.take 31 h32, 1, 1)
      , (1, 0, 0, 3, 10, h32, 0, 1)
      , (1, 0, 0, 3, 10, "", 1, 1)
      , (1, 1, 0, 3, 10, h32, 1, 1)
      , (1, 1, 0, 10, 10, h32, 1, 1)
      , (1, 1, 0, 3, 10, "", 0, 1)
      , (1, 2, 0, 3, 10, "", 0, 1)
      , (1, 2, 0, 10, 10, "", 0, 0)
      , (1, 2, 0, 10, 10, h32, 1, 1)
      , (1, 3, 0, 10, 10, "", 0, 1)
      , (1, 3, 0, 9, 10, "", 0, 1)
      , (1, 3, 0, 10, 10, "", 0, 0)
      , (1, 3, 0, 10, 10, h32, 1, 1)
      , (1, 3, 7, 18_446_744_073_709_551_620, 18_446_744_073_709_551_620, "", 0, 9)
      , (1, 0, 65_536, 65_536, 4_294_967_296, "", 0, 0)
      ]
  ]
  where
    h32 = BS.replicate 32 0x5a

frames :: [Frame]
frames =
  [ Frame t k c r v q
  | t <- ["", BS.replicate 32 0x77, BS.replicate 31 0x77]
  , (k, c, r, v, q) <-
      [ (1, 2, 2, 0, 0)
      , (1, 2, 1, 1, 0)
      , (1, 2, 1, 2, 0)
      , (2, 3, 1, 0, 0)
      , (2, 3, 3, 0, 0)
      , (3, 3, 2, 1, 2)
      , (3, 3, 1, 2, 5)
      , (3, 1, 1, 0, 18_446_744_073_709_551_616)
      , (3, 2, 2, 0, -1)
      , (1, 2, 2, 0, 1)
      , (0, 2, 2, 0, 0)
      , (4, 2, 2, 0, 0)
      , (1, 0, 0, 0, 0)
      , (1, 2, 0, 0, 0)
      , (1, 2, 3, 0, 0)
      , (1, 2, 2, -1, 0)
      , (1, limit, limit, 0, 0)
      , (1, limit + 1, 1, 0, 0)
      , (2, 300, 70, 200, 0)
      ]
  ]

tokens :: [Tok]
tokens =
  [ (k, 9, c, q, "", 0)
  | k <- [0 .. 6]
  , (c, q) <- [(0, 0), (0, 1), (1, 0), (2, 3), (limit, 0), (limit + 1, 0)]
  ]
    <> [(0, 40, 0, 0, k1, 0), (4, 5, 0, 0, "", 100)]

{- | Windows with tokens of every kind at several offsets and absolute bases,
the cut and malformed forms beside them.
-}
windows :: [(ByteString, Integer)]
windows =
  [(encode s, 0) | s <- shapes]
    <> [("\x00\x00" <> encode s <> "\xff", 2) | s <- take 6 shapes]
    <> [(b, 0) | (_, b) <- take 120 (mutants (encode small))]
    <> [ ("\x82\x00\x58\x1b" <> BS.replicate 27 1, 0)
       , ("\x82\x00\x59\x00\x1c" <> BS.replicate 28 1, 0)
       , ("\x83\x00\x58\x1c" <> BS.replicate 28 1, 0)
       , ("\x82\x03\x00\x80", 0)
       , ("\x82\x01\x99\x40\x00", 0)
       , ("\x82\x01\x99\x40\x01", 0)
       , ("\x82\x02\x9f\xff", 0)
       , ("\x82\x18\x01\x80", 0)
       , ("\x82\x06\x00", 0)
       , ("\x82\x04\x1b\xff\xff\xff\xff\xff\xff\xff\xff", 0)
       , ("\x82\x04\x3b\x00", 0)
       , ("\x98\x02\x00\x00", 0)
       , ("\x82", 0)
       , ("", 0)
       ]

offsets :: ByteString -> Integer -> [Integer]
offsets w o = [o, o - 1, o + 2, len w, -1]

-- Families ------------------------------------------------------------------------------

headerCases :: [ProbeCase]
headerCases =
  [ ProbeCase (hex chunk <> " at " <> show l) [B chunk, I l] (Returns (opt (\(a, b, c) -> Constr 0 [I a, I b, I c]) (headerM chunk l)))
  | (chunk, ls) <-
      [ ("\x82\x00\x43\x01\x02\x03", [6, 5, 7])
      , ("\x82\x03\x41\xaa", [4])
      , ("\x82\x18\x80\x40", [4])
      , ("\x82\x01\x40", [3])
      , ("\x82\x02\x40", [3])
      , ("\x82\x18\x03\x40", [4])
      , ("\x82\x19\x00\x80\x40", [5])
      , ("\x82\x18\x81\x40", [4])
      , ("\x83\x00\x40", [3])
      , ("\x98\x02\x00\x40", [4])
      , ("\x82\x00\x59\x01\x00", [260, 5])
      , ("\x82\x00\x59\x00\x10", [20])
      , ("\x82\x00\x5f\x41\x01\xff", [6])
      , ("\x82\x00\x58", [2])
      , ("\x82\x00", [2])
      , ("\x82\x18", [2])
      , ("\x82\x18\x80", [3])
      , ("\x82", [1])
      , ("", [0])
      , ("\x82\x00\x58\x20" <> BS.replicate 30 7, [36, 34])
      ]
  , l <- ls
  ]

tokenHeadCases :: [ProbeCase]
tokenHeadCases =
  [ ProbeCase (hex w <> " at " <> show o) [B w, I o] (Returns (opt (\(a, b, c) -> Constr 0 [I a, I b, I c]) (tokenHeadM w o)))
  | (w, o0) <- windows
  , o <- offsets w o0
  ]

wellFormedHeadCases :: [ProbeCase]
wellFormedHeadCases =
  [ ProbeCase ("outer " <> show outer <> ", tag " <> show tag) [Constr 0 [I outer, I tag, I 2]] (Returns (bool (0 <= tag && tag <= 5 && outer == (if tag == 3 then 3 else 2))))
  | outer <- [0 .. 4]
  , tag <- [-1 .. 6]
  ]

payloadCases :: (ByteString -> Integer -> Integer -> Maybe Tok) -> [(ByteString, Integer)] -> [ProbeCase]
payloadCases model ws =
  [ ProbeCase (hex w <> " at " <> show o <> " from " <> show a) [B w, I o, I a] (Returns (opt tokD (model w o a)))
  | (w, o0) <- ws
  , o <- offsets w o0
  , a <- [o, o + 1_000]
  ]

kindPayloadCases :: (ByteString -> Integer -> Integer -> Integer -> Maybe Tok) -> [(ByteString, Integer)] -> [ProbeCase]
kindPayloadCases model ws =
  [ ProbeCase (hex w <> " at " <> show o <> " as kind " <> show k) [B w, I o, I (o + 7), I k] (Returns (opt tokD (model w o (o + 7) k)))
  | (w, o0) <- ws
  , o <- offsets w o0
  , k <- [0 .. 6]
  ]

-- | Payloads after the two-byte node head, as the phase-A callers read them.
payloads :: [(ByteString, Integer)]
payloads = [(w, o + 2) | (w, o) <- windows]

frameCases :: (Frame -> Want) -> [ProbeCase]
frameCases want = [ProbeCase (describeFrame f) [frameD f] (want f) | f <- frames]

describeFrame :: Frame -> String
describeFrame (Frame t k c r v q) = "tail of " <> show (BS.length t) <> ", " <> show (k, c, r, v, q)

describeControl :: Control -> String
describeControl (Control v stage start cursor end root d n) = show (v, stage, start, cursor, end) <> " root of " <> show (BS.length root) <> " " <> show (d, n)

controlCases :: (Control -> Want) -> [ProbeCase]
controlCases want = [ProbeCase (describeControl c) [controlD c] (want c) | c <- controls]

-- | Controls on the cross-language script before each of its steps, and the frames the steps reveal.
crossSteps :: [(String, Control, [Frame])]
crossSteps =
  [ ("the root token", Control 1 0 0 0 l "" 0 0, [])
  , ("the signature", Control 1 0 0 4 l rootHash 1 1, [])
  , ("the signature's fold", Control 1 1 0 36 l rootHash 1 2, [root])
  , ("the timelock", Control 1 0 0 36 l afterOne 1 2, [])
  , ("the timelock's fold", Control 1 1 0 40 l afterOne 1 3, [Frame "" 3 2 1 0 1])
  , ("the finalize", Control 1 2 0 40 l "" 0 3, [])
  ]
  where
    l = len crossLanguage
    root = Frame "" 3 2 2 0 1
    rootHash = maybe "" id (hashFrameM root)
    afterOne = maybe "" id (hashFrameM (Frame "" 3 2 1 0 1))

tokenStepCases :: [ProbeCase]
tokenStepCases =
  [ ProbeCase (name' <> ", window at " <> show wo) [controlD c, B w, I wo] (Returns (opt stepD (tokenStepM c w wo)))
  | (name', c, w, wos) <-
      [(n, c, crossLanguage, [cur c, -1, len crossLanguage]) | (n, c@(Control _ 0 _ _ _ _ _ _), _) <- crossSteps]
        <> [ ("a leaf at the node bound", Control 1 0 0 0 3 "" 0 (limit - 1), "\x82\x04\x00", [0])
           , ("a leaf past the node bound", Control 1 0 0 0 3 "" 0 limit, "\x82\x04\x00", [0])
           , ("a container at the depth bound", Control 1 0 0 0 6 h 1 1, "\x82\x01\x81\x82\x04\x00", [0])
           , ("a container at the depth limit", Control 1 0 0 0 6 h (limit - 1) 1, "\x82\x01\x81\x82\x04\x00", [0])
           , ("a container past the depth limit", Control 1 0 0 0 6 h limit 1, "\x82\x01\x81\x82\x04\x00", [0])
           , ("a container whose children would start at the end", Control 1 0 0 0 3 "" 0 0, "\x82\x01\x81", [0])
           , ("a container ending past the end", Control 1 0 0 0 2 "" 0 0, "\x82\x01\x81\x82\x04\x00", [0])
           , ("an empty container at depth 0", Control 1 0 0 0 3 "" 0 0, "\x82\x01\x80", [0])
           , ("a leaf at depth 2", Control 1 0 10 10 13 h 2 4, "\x82\x05\x01", [0])
           , ("a token from a window offset", Control 1 0 100 120 140 "" 0 0, "\x00\x00\x00\x82\x04\x18\x40", [3])
           , ("a malformed token", Control 1 0 0 0 3 "" 0 0, "\x82\x07\x00", [0])
           , ("a frame-stage control", Control 1 1 0 0 3 h 1 1, "\x82\x04\x00", [0])
           , ("a control that is not well formed", Control 2 0 0 0 3 "" 0 0, "\x82\x04\x00", [0])
           , ("the cursor at the end", Control 1 0 0 3 3 "" 0 1, "\x82\x04\x00", [0])
           ]
        <> [("a mutant: " <> n, Control 1 0 0 0 (len b) "" 0 0, b, [0]) | (n, b) <- take 80 (mutants (encode small)), not (BS.null b)]
  , wo <- wos
  ]
  where
    cur (Control _ _ _ c _ _ _ _) = c
    h = BS.replicate 32 0x31

frameStepCases :: [ProbeCase]
frameStepCases =
  [ ProbeCase name' [controlD c, frameD f] (Returns (opt stepD (frameStepM c f)))
  | (name', c, f) <-
      [(n <> " with its frame", c, f) | (n, c, [f]) <- crossSteps]
        <> [(n <> " with another frame", c, Frame "" 3 2 1 1 1) | (n, c, [_]) <- crossSteps]
        <> [ ("a completed frame emptying the stack with a tail", Control 1 1 0 3 10 (hf tailed) 1 1, tailed)
           , ("a completed frame leaving a frame with no tail", Control 1 1 0 3 10 (hf bare) 2 1, bare)
           , ("a completed frame leaving a frame", Control 1 1 0 3 10 (hf tailed) 2 1, tailed)
           , ("a pending frame with the cursor at the end", Control 1 1 0 10 10 (hf pending) 1 1, pending)
           , ("a pending frame", Control 1 1 0 9 10 (hf pending) 1 1, pending)
           , ("a frame that is not well formed", Control 1 1 0 3 10 (BS.replicate 32 1) 1 1, Frame "" 1 2 3 0 0)
           , ("a token-stage control", Control 1 0 0 3 10 (hf bare) 1 1, bare)
           ]
  ]
  where
    hf f = maybe "" id (hashFrameM f)
    tailed = Frame (BS.replicate 32 0x42) 2 1 1 0 0
    bare = Frame "" 1 3 1 2 0
    pending = Frame "" 3 3 2 0 3

finalizeCases :: [ProbeCase]
finalizeCases = controlCases (\c -> Returns (opt stepD (finalizeM c)))

stagedCases :: [ProbeCase]
stagedCases =
  [ ProbeCase (label <> ", paused before step " <> show p) [B b, I p] (Returns (stepD (staged b)))
  | (label, b, pauses) <-
      [("the cross-language script", crossLanguage, [-1 .. 6])]
        <> [(show s, encode s, [-1 .. 2 * nodes s]) | s <- [nested, Any [All [AtLeast 1 [Before 7, Sig k3]]], AtLeast 0 [], Sig k1]]
        <> [(show s, encode s, [-1]) | s <- shapes]
        <> [("a mutant: " <> n, b, [-1]) | (n, b) <- mutants (encode small)]
  , p <- pauses
  ]
  where
    staged b = case parse b of
      Just s -> Adv (Control 1 3 0 (len b) (len b) "" 0 (nodes s))
      Nothing -> Inv

evaluateCases :: [ProbeCase]
evaluateCases =
  [ ProbeCase label [B b, List (map B c.signers), I c.start, I c.end] (Returns (verdict c b))
  | (label, b, c) <-
      [(show s, encode s, c) | s <- shapes, c <- contexts]
        <> [("a mutant: " <> n, b, ctx) | (n, b) <- mutants (encode small)]
        <> [("sweep " <> show i, encode s, c) | (i, (s, c)) <- zip [1 :: Int ..] sweep]
  ]
  where
    verdict c b = maybe (Constr 1 []) (\s -> Constr 0 [bool (eval c s)]) (parse b)
    contexts = [ctx, Ctx [] (-1) (-1), Ctx [k1, k2, k3] 0 23, Ctx [k3] 24 4_294_967_296]

hex :: ByteString -> String
hex b = concatMap (\w -> [digits !! fromIntegral (w `div` 16), digits !! fromIntegral (w `mod` 16)]) (BS.unpack (BS.take 12 b)) <> if BS.length b > 12 then "..(" <> show (BS.length b) <> ")" else ""
  where
    digits = "0123456789abcdef"

-- Tests ---------------------------------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "native_script_scan_v1"
    [ testCase "the model reads back what it writes, and the shapes are where they claim" $
        assertBool "a model disagreement" $
          and [parse (encode s) == Just s | s <- shapes <> map fst sweep]
            && encodeM (Control 1 3 0 40 40 "" 0 3) == Just crossLanguageTerminal
            && parse crossLanguage == Just (AtLeast 1 [Sig (BS.replicate 28 0x44), Before 42])
            && BS.length (wide 5_445) == 16_340
            && BS.length (deep 16_341) == 16_341
    , probes "native_script_scan_v1.versioned_script_header_v1.mint" (plam $ \a -> optT headerT (pversionedScriptHeaderV1 # str 0 a # num 1 a)) [("cases", withCost 3 headerCases)]
    , probes "native_script_scan_v1.token_head_at_v1.mint" (plam $ \a -> optT headT (ptokenHeadAtV1 # str 0 a # num 1 a)) [("cases", withCost 2 tokenHeadCases)]
    , probes
        "native_script_scan_v1.token_head_is_well_formed_v1.mint"
        (plam $ \a -> boolT (ptokenHeadIsWellFormedV1 # headOf (pat 0 a)))
        [("cases", withCost 2 wellFormedHeadCases)]
    , probes "native_script_scan_v1.signature_payload_at_v1.mint" (plam $ \a -> optT tokT (psignaturePayloadAtV1 # str 0 a # num 1 a # num 2 a)) [("cases", withCost 2 (payloadCases sigPayloadM payloads))]
    , probes "native_script_scan_v1.all_or_any_payload_at_v1.mint" (plam $ \a -> optT tokT (pallOrAnyPayloadAtV1 # str 0 a # num 1 a # num 2 a # num 3 a)) [("cases", withCost 2 (kindPayloadCases allOrAnyPayloadM payloads))]
    , probes "native_script_scan_v1.at_least_payload_at_v1.mint" (plam $ \a -> optT tokT (patLeastPayloadAtV1 # str 0 a # num 1 a # num 2 a)) [("cases", withCost 2 (payloadCases atLeastPayloadM payloads))]
    , probes "native_script_scan_v1.timelock_payload_at_v1.mint" (plam $ \a -> optT tokT (ptimelockPayloadAtV1 # str 0 a # num 1 a # num 2 a # num 3 a)) [("cases", withCost 2 (kindPayloadCases timelockPayloadM payloads))]
    , probes "native_script_scan_v1.token_at_v1.mint" (plam $ \a -> optT tokT (ptokenAtV1 # str 0 a # num 1 a # num 2 a)) [("cases", withCost 6 (payloadCases tokenAtM windows))]
    , probes
        "native_script_scan_v1.hash_frame_v1.mint"
        (plam $ \a -> bytesT (phashFrameV1 # pframeFromData (pat 0 a)))
        [("cases", withCost 2 (frameCases (maybe Fails (Returns . B) . hashFrameM)))]
    , probes
        "native_script_scan_v1.frame_for_token_v1.mint"
        (plam $ \a -> optT frameT (pframeForTokenV1 # tokOf (pat 0 a) # str 1 a))
        [("cases", withCost 2 [ProbeCase (show (k, c, q) <> " over " <> show (BS.length t)) [tokD tok, B t] (Returns (opt frameD (frameForTokenM tok t))) | tok@(k, _, c, q, _, _) <- tokens, t <- ["", BS.replicate 32 3]])]
    , probes
        "native_script_scan_v1.empty_container_result_v1.mint"
        (plam $ \a -> optT boolT (pemptyContainerResultV1 # tokOf (pat 0 a)))
        [("cases", withCost 2 [ProbeCase (show (k, c, q)) [tokD tok] (Returns (opt bool (emptyContainerM tok))) | tok@(k, _, c, q, _, _) <- tokens])]
    , probes
        "native_script_scan_v1.apply_child_v1.mint"
        (plam $ \a -> optT frameResultT (papplyChildV1 # pframeFromData (pat 0 a) # flag 1 a))
        [("cases", withCost 2 [ProbeCase (describeFrame f <> ", child " <> show v) [frameD f, bool v] (Returns (opt frameResultD (applyChildM f v))) | f <- frames, v <- [False, True]])]
    , probes "native_script_scan_v1.structure_control_is_well_formed_v1.mint" (plam $ \a -> boolT (pstructureControlIsWellFormedV1 # controlOf (pat 0 a))) [("cases", withCost 2 (controlCases (Returns . bool . controlWfM)))]
    , probes "native_script_scan_v1.initial_structure_control_v1.mint" (plam $ \a -> controlT (pinitialStructureControlV1 # num 0 a # num 1 a)) [("cases", withCost 1 initialCases)]
    , probes
        "native_script_scan_v1.initial_start_offset.mint"
        (plam $ \a -> pmatch (pinitialStructureControlV1 # num 0 a # num 1 a) $ \(PStructureControlV1 _ _ start _ _ _ _ _) -> intT start)
        [("only the start read", [ProbeCase n [I s, I t] (if s >= 0 && t > 0 then Returns (I s) else Fails) | ProbeCase n [I s, I t] _ <- initialCases])]
    , probes
        "native_script_scan_v1.encode_structure_control_v1.mint"
        (plam $ \a -> bytesT (pencodeStructureControlV1 # controlOf (pat 0 a)))
        [ ("golden", [ProbeCase "cost: the cross-language terminal" [controlD (Control 1 3 0 40 40 "" 0 3)] (Returns (B crossLanguageTerminal))])
        , ("cases", withCost 2 (controlCases (maybe Fails (Returns . B) . encodeM)))
        ]
    , probes
        "native_script_scan_v1.structure_control_from_data_v1.mint"
        (plam $ \a -> controlT (pstructureControlFromDataV1 # pat 0 a))
        [("cases", withCost 2 fromDataCases)]
    , probes
        "native_script_scan_v1.decode_structure_control_v1.mint"
        (plam $ \a -> controlT (pdecodeStructureControlV1 # str 0 a))
        [("cases", withCost 3 decodeCases)]
    , probes
        "native_script_scan_v1.structure_token_step_v1.mint"
        (plam $ \a -> optT stepT (pstructureTokenStepV1 # controlOf (pat 0 a) # str 1 a # num 2 a))
        [("cases", withCost 4 tokenStepCases)]
    , probes
        "native_script_scan_v1.structure_frame_step_v1.mint"
        (plam $ \a -> optT stepT (pstructureFrameStepV1 # controlOf (pat 0 a) # pframeFromData (pat 1 a)))
        [("cases", withCost 2 frameStepCases)]
    , probes "native_script_scan_v1.finalize_structure_v1.mint" (plam $ \a -> optT stepT (pfinalizeStructureV1 # controlOf (pat 0 a))) [("cases", withCost 2 finalizeCases)]
    , probes "native_script_scan_v1.structure_terminal_is_exact_v1.mint" (plam $ \a -> boolT (pstructureTerminalIsExactV1 # controlOf (pat 0 a))) [("cases", withCost 2 (controlCases (Returns . bool . terminalM)))]
    , probes
        "native_script_scan_v1.staged_scan.mint"
        (plam $ \a -> stagedT # str 0 a # num 1 a)
        [ ("scripts, paused before every step", withCost 2 stagedCases)
        , ( "worst cases"
          , [ ProbeCase ("cost: " <> shape <> ", " <> show (nodes' :: Int) <> " nodes") [B b, I (-1)] (Returns (stepD (Adv (Control 1 3 0 (len b) (len b) "" 0 (toInteger nodes')))))
            | nodes' <- [64, 256, 1_024]
            , (shape, b) <- [("wide", wide (nodes' - 1)), ("deep", deep (3 * nodes'))]
            ]
          )
        ]
    , probes
        "native_script_scan_v1.evaluate.mint"
        (plam $ \a -> evaluateT # str 0 a # (pasList # pat 1 a) # num 2 a # num 3 a)
        [ ("every shape, mutants of a small script, and a sweep of 300", withCost 3 evaluateCases)
        , ( "worst cases"
          , [ ProbeCase "cost: wide, 5,446 nodes" [B (wide 5_445), List [], I 0, I 0] (Returns (Constr 0 [bool True]))
            , ProbeCase "cost: deep, 5,447 nodes" [B (deep 16_341), List [], I 0, I 0] (Returns (Constr 0 [bool True]))
            ]
          )
        ]
    ]
  where
    headerT h = pmatch h $ \(PVersionedScriptHeaderV1 l o n) -> pconstrOf 0 [intT l, intT o, intT n]
    headT h = pmatch h $ \(PNativeScriptTokenHeadV1 o t n) -> pconstrOf 0 [intT o, intT t, intT n]
    headOf d = pfieldsN 3 (pconstrFields d) $ \fs _ -> case fs of
      [o, t, n] -> pcon (PNativeScriptTokenHeadV1 (pasInt # o) (pasInt # t) (pasInt # n))
      _ -> perror
    frameResultT r = pmatch r $ \case
      PNativeFramePending f -> pconstrOf 0 [frameT f]
      PNativeFrameComplete t v -> pconstrOf 1 [bytesT t, boolT v]
    frameResultD = \case
      Pending f -> Constr 0 [frameD f]
      Complete t v -> Constr 1 [B t, bool v]

initialCases :: [ProbeCase]
initialCases =
  [ ProbeCase ("start " <> show s <> ", length " <> show t) [I s, I t] (orFails (controlD <$> c))
  | s <- [-1, 0, 5, 18_446_744_073_709_551_616]
  , t <- [-1, 0, 1, 40]
  , let c = let x = Control 1 0 s s (s + t) "" 0 0 in if controlWfM x then Just x else Nothing
  ]

fromDataCases :: [ProbeCase]
fromDataCases =
  [ProbeCase ("the list of " <> describeControl c) [asList c] (orFails (if controlWfM c then Just (controlD c) else Nothing)) | c <- controls]
    <> [ ProbeCase "seven items" [List (take 7 items)] Fails
       , ProbeCase "nine items" [List (items <> [I 0])] Fails
       , ProbeCase "a root that is an integer" [List (take 5 items <> [I 0] <> drop 6 items)] Fails
       , ProbeCase "a stage that is bytes" [List (take 1 items <> [B ""] <> drop 2 items)] Fails
       , ProbeCase "a constructor" [Constr 0 items] Fails
       ]
  where
    asList c = case controlD c of
      Constr _ fs -> List fs
      d -> d
    items = case asList (Control 1 0 0 0 10 "" 0 0) of
      List fs -> fs
      _ -> []

decodeCases :: [ProbeCase]
decodeCases =
  [ ProbeCase "the cross-language terminal" [B crossLanguageTerminal] (Returns (controlD (Control 1 3 0 40 40 "" 0 3)))
  ]
    <> [ProbeCase ("the encoding of " <> describeControl c) [B b] (Returns (controlD c)) | c <- controls, Just b <- [encodeM c]]
    <> [ ProbeCase "a non-minimal integer" [B "\x88\x01\x03\x00\x18\x28\x18\x28\x40\x00\x18\x03"] Fails
       , ProbeCase "a byte after" [B (crossLanguageTerminal <> "\x00")] Fails
       , ProbeCase "an indefinite array" [B ("\x9f" <> BS.drop 1 crossLanguageTerminal <> "\xff")] Fails
       , ProbeCase "a terminal with no node" [B "\x88\x01\x03\x00\x18\x28\x18\x28\x40\x00\x00"] Fails
       , ProbeCase "a root of 32 bytes at depth 0" [B ("\x88\x01\x03\x00\x18\x28\x18\x28\x58\x20" <> BS.replicate 32 1 <> "\x00\x03")] Fails
       , ProbeCase "a root of 65 bytes" [B ("\x88\x01\x00\x00\x00\x0a\x58\x41" <> BS.replicate 65 1 <> "\x01\x01")] Fails
       , ProbeCase "seven items" [B "\x87\x01\x03\x00\x18\x28\x18\x28\x40\x00"] Fails
       , ProbeCase "not CBOR" [B "\x88\x01"] Fails
       , ProbeCase "the empty bytes" [B ""] Fails
       , ProbeCase "a version of 2" [B "\x88\x02\x03\x00\x18\x28\x18\x28\x40\x00\x03"] Fails
       , ProbeCase "a non-minimal stage" [B "\x88\x01\x18\x03\x00\x18\x28\x18\x28\x40\x00\x03"] Fails
       , ProbeCase "a stage of 4" [B "\x88\x01\x04\x00\x18\x28\x18\x28\x40\x00\x03"] Fails
       , ProbeCase "a non-minimal root length" [B ("\x88\x01\x01\x00\x01\x0a\x59\x00\x20" <> BS.replicate 32 1 <> "\x01\x01")] Fails
       , ProbeCase "a chunked root" [B ("\x88\x01\x01\x00\x01\x0a\x5f\x58\x20" <> BS.replicate 32 1 <> "\xff\x01\x01")] Fails
       , ProbeCase "a root of 31 bytes" [B ("\x88\x01\x01\x00\x01\x0a\x58\x1f" <> BS.replicate 31 1 <> "\x01\x01")] Fails
       , ProbeCase "a bignum with leading zero" [B "\x88\x01\x00\x03\x04\xc2\x4a\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00\x40\x00\x00"] Fails
       , ProbeCase "a bignum below 2^64" [B "\x88\x01\x00\x03\x04\xc2\x41\x0a\x40\x00\x00"] Fails
       , ProbeCase "a bignum depth" [B ("\x88\x01\x01\x00\x01\x0a\x58\x20" <> BS.replicate 32 1 <> "\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00\x01")] Fails
       , ProbeCase "a bignum end, as serialiseData writes it" [B (fst bignum)] (Returns (controlD (snd bignum)))
       , ProbeCase "a chunked >64B bignum end, as serialiseData writes it" [B (fst bigChunked)] (Returns (controlD (snd bigChunked)))
       ]
  where
    bignum = let c = Control 1 0 3 4 18_446_744_073_709_551_616 "" 0 0 in (maybe "" id (encodeM c), c)
    bigChunked = let c = Control 1 0 3 4 (2 ^ (520 :: Integer)) "" 0 0 in (maybe "" id (encodeM c), c)
