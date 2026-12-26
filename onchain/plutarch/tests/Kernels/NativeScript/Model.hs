{- | An independent model of Cardano native scripts for the native-script
kernel's tests, sharing nothing with the port or the Aiken code:

* 'Script' and 'encode': the six constructors and their canonical CBOR
  (@[0, key]@, @[1, [..]]@, @[2, [..]]@, @[3, n, [..]]@, @[4, slot]@,
  @[5, slot]@, every head in its shortest form);
* 'parse': the inverse on a whole byte string, through the head model of
  "Kernels.Cbor.Model";
* 'eval': the ledger's rules (@evalTimelock@): a signature holds when the key
  is a signer, @all@ of nothing holds and @any@ of nothing does not, @atLeast m@
  holds when at least @m@ children hold, @after t@ when the interval has a
  lower bound of at least @t@, @before t@ when it has an upper bound of at most
  @t@; a negative bound is an open side;
* the Aiken records as @Data@, and a deterministic generator.
-}
module Kernels.NativeScript.Model (
  Script (..),
  Ctx (..),
  encode,
  parse,
  eval,
  nodes,
  depth,
  key,
  poison,
  -- * Aiken records as Data
  bool,
  some,
  none,
  int,
  bytes,
  -- * Generation
  Gen,
  runGen,
  genScript,
  genCtx,
  -- * Shapes
  nestedAlls,
  repeated,
) where

import Control.Monad (replicateM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cbor.Model (headAt, minimalHead)
import PlutusLedgerApi.V3 (Data (B, Constr, I))

data Script
  = Sig ByteString
  | All [Script]
  | Any [Script]
  | AtLeast Integer [Script]
  | After Integer
  | Before Integer
  deriving stock (Eq, Show)

-- | The signers and the validity interval's bounds, a negative one being open.
data Ctx = Ctx {signers :: [ByteString], start :: Integer, end :: Integer}
  deriving stock (Show)

encode :: Script -> ByteString
encode = \case
  Sig k -> "\x82\x00" <> minimalHead 2 28 <> k
  All xs -> "\x82\x01" <> children xs
  Any xs -> "\x82\x02" <> children xs
  AtLeast m xs -> "\x83\x03" <> minimalHead 0 m <> children xs
  After t -> "\x82\x04" <> minimalHead 0 t
  Before t -> "\x82\x05" <> minimalHead 0 t
  where
    children xs = minimalHead 4 (toInteger (length xs)) <> foldMap encode xs

-- | The script the bytes are, all of them read.
parse :: ByteString -> Maybe Script
parse b = case node 0 of
  Just (s, o) | o == toInteger (BS.length b) -> Just s
  _ -> Nothing
  where
    node o = do
      (o1, arity) <- headAt b o 4
      (o2, tag) <- headAt b o1 0
      case (arity, tag) of
        (2, 0) -> do
          (o3, n) <- headAt b o2 2
          if n == 28 && o3 + 28 <= toInteger (BS.length b) then Just (Sig (BS.take 28 (BS.drop (fromInteger o3) b)), o3 + 28) else Nothing
        (2, 1) -> list All o2
        (2, 2) -> list Any o2
        (3, 3) -> do
          (o3, m) <- headAt b o2 0
          list (AtLeast m) o3
        (2, 4) -> (\(o3, t) -> (After t, o3)) <$> headAt b o2 0
        (2, 5) -> (\(o3, t) -> (Before t, o3)) <$> headAt b o2 0
        _ -> Nothing
    list k o = do
      (o', n) <- headAt b o 4
      (xs, o'') <- many n o'
      Just (k xs, o'')
    many :: Integer -> Integer -> Maybe ([Script], Integer)
    many 0 o = Just ([], o)
    many n o = do
      (x, o') <- node o
      (xs, o'') <- many (n - 1) o'
      Just (x : xs, o'')

eval :: Ctx -> Script -> Bool
eval c = \case
  Sig k -> k `elem` c.signers
  All xs -> all (eval c) xs
  Any xs -> any (eval c) xs
  AtLeast m xs -> m <= toInteger (length (filter (eval c) xs))
  After t -> c.start >= 0 && t <= c.start
  Before t -> c.end >= 0 && c.end <= t

nodes :: Script -> Integer
nodes = \case
  All xs -> 1 + sum (map nodes xs)
  Any xs -> 1 + sum (map nodes xs)
  AtLeast _ xs -> 1 + sum (map nodes xs)
  _ -> 1

-- | @native_script_v1@'s depth: a leaf and a childless compound are 1.
depth :: Script -> Integer
depth = \case
  All xs -> 1 + maximum (0 : map depth xs)
  Any xs -> 1 + maximum (0 : map depth xs)
  AtLeast _ xs -> 1 + maximum (0 : map depth xs)
  _ -> 1

-- | Key @i@: 28 bytes of @i@ (1 to 9 for signers).
key :: Int -> ByteString
key i = BS.replicate 28 (fromIntegral (i * 17))

-- | The key on which the probes' signer predicate fails.
poison :: ByteString
poison = BS.replicate 28 0xee

-- Aiken records ---------------------------------------------------------------------

bool :: Bool -> Data
bool b = Constr (if b then 1 else 0) []

some :: Data -> Data
some x = Constr 0 [x]

none :: Data
none = Constr 1 []

int :: Integer -> Data
int = I

bytes :: ByteString -> Data
bytes = B

-- Generation ------------------------------------------------------------------------

-- | A linear congruential generator, so that the sweep is the same on every run.
newtype Gen a = Gen (Integer -> (a, Integer))

instance Functor Gen where
  fmap f (Gen g) = Gen $ \s -> let (a, s') = g s in (f a, s')

instance Applicative Gen where
  pure a = Gen (a,)
  Gen f <*> Gen g = Gen $ \s -> let (h, s') = f s; (a, s'') = g s' in (h a, s'')

instance Monad Gen where
  Gen g >>= k = Gen $ \s -> let (a, s') = g s; Gen h = k a in h s'

runGen :: Integer -> Gen a -> a
runGen seed (Gen g) = fst (g seed)

below :: Integer -> Gen Integer
below n = Gen $ \s -> let s' = (s * 6_364_136_223_846_793_005 + 1_442_695_040_888_963_407) `mod` (2 ^ (64 :: Int)) in ((s' `div` 65_536) `mod` n, s')

oneOf :: [a] -> Gen a
oneOf xs = (xs !!) . fromInteger <$> below (toInteger (length xs))

-- | Slots near the interval bounds 'genCtx' picks, so both sides of each are hit.
slot :: Gen Integer
slot = oneOf [0, 1, 99, 100, 101, 199, 200, 201, 299, 300, 301, 1_000, 65_536, 4_294_967_296]

-- | A script of at most @budget@ nodes and the given depth.
genScript :: Integer -> Integer -> Gen Script
genScript budget levels = do
  k <- if levels <= 1 || budget < 2 then below 3 else below 7
  case k of
    0 -> Sig . key . fromInteger <$> (1 +) <$> below 5
    1 -> After <$> slot
    2 -> Before <$> slot
    _ -> do
      n <- below (min 5 budget)
      xs <- spread (budget - 1) n
      case k of
        3 -> pure (All xs)
        4 -> pure (Any xs)
        _ -> do
          m <- oneOf [0, 0, 1, 1, 2, 2, n, max 0 (n - 1), n + 1, 33, 4_294_967_296]
          pure (AtLeast m xs)
  where
    spread left n = do
      xs <- replicateM (fromInteger n) (genScript (max 1 ((left - 1) `div` max 1 n)) (levels - 1))
      pure xs

genCtx :: Gen Ctx
genCtx = do
  mask <- below 32
  let keys = [key i | i <- [1 .. 5], odd (mask `div` (2 ^ (i - 1)))]
  s <- oneOf [-1, 0, 100, 200, 300]
  e <- oneOf [-1, 100, 200, 300, 1_000]
  pure (Ctx keys s e)

-- Shapes ----------------------------------------------------------------------------

-- | @count@ single-child @all@ nodes around @inner@.
nestedAlls :: Int -> Script -> Script
nestedAlls count inner = iterate (\s -> All [s]) inner !! count

repeated :: Int -> Script -> [Script]
repeated = replicate
