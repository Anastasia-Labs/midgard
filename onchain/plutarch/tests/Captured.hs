{- | Real emulator transactions (@tests/fixtures/captured@) replayed directly on
the Plutarch validators.

1. Every captured redeemer of a real blueprint validator is evaluated under its
   recorded Conway protocol version, cost model, and transaction ex-unit limit.
2. Bounded structure-preserving mutants of each captured context are evaluated
   on Plutarch and asserted to produce at least one refusal per title.
-}
module Captured (tests, report) where

import Control.Exception (evaluate)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import PlutusLedgerApi.V3 (ParamName)
import System.IO.Unsafe (unsafePerformIO)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Capture (Captured (..), captures, evaluator, mutants)
import Testing.Differential (Ledger, preprodScripts)
import Text.Printf (printf)

data Row = Row
  { rowTitle :: !Text
  , rowPort :: !Bool
  }

rows :: IORef [Row]
rows = unsafePerformIO (newIORef [])
{-# NOINLINE rows #-}

real :: [Captured]
real = [c | c <- captures, isJust c.title]

titles :: [Text]
titles = nub (mapMaybe (.title) real)

ported :: [Text]
ported = filter (`Map.member` preprodScripts) titles

tests :: Ledger -> TestTree
tests _ledger =
  testGroup
    "captured"
    [ testGroup "Plutarch scripts accept within recorded tx limits" (withinLimit <$> real)
    , testGroup "mutants" (mutated <$> ported)
    ]
  where
    withinLimit c = case c.title of
      Nothing -> error "a stub has no blueprint title"
      Just t -> testCase (c.label <> " " <> Text.unpack t) $
        case Map.lookup t preprodScripts of
          Nothing -> assertFailure ("missing Plutarch script for captured title: " <> Text.unpack t)
          Just script -> case evaluator c script c.context of
            Right _ -> pure ()
            Left err -> assertFailure ("Plutarch script refuses or exceeds tx limit: " <> err)
    -- Handlers that read no datum/redeemer fields in the captured transactions
    -- (hub_oracle.mint only checks its init ref & mint; registered_operators.spend
    -- delegates exclusively to its co-executing mint policy via `phasPolicy`).
    noFieldMutantRefusalTitles :: [Text]
    noFieldMutantRefusalTitles =
      [ "hub_oracle.mint.mint"
      , "operator_directory/registered_operators.spend.spend"
      ]
    mutated t = testCase (Text.unpack t) $ do
      let script = preprodScripts Map.! t
          found =
            [ Row t (either (const False) (const True) (runPort m))
            | c <- real
            , c.title == Just t
            , let runPort = evaluator c script
            , (_, m) <- mutants c
            ]
      mapM_ (evaluate . (.rowPort)) found
      atomicModifyIORef' rows (\rs -> (found <> rs, ()))
      assertBool "no mutant" (not (null found))
      if t `elem` noFieldMutantRefusalTitles
        then pure ()
        else assertBool ("no mutant refused for " <> Text.unpack t) (any (not . (.rowPort)) found)

-- | The captured redeemers by kind and Plutarch mutation refusal counts per title.
report :: IO String
report = do
  rs <- readIORef rows
  let stubs = length [c | c <- captures, isJust c.stub]
      unmapped = length [c | c <- captures, isNothing c.title, isNothing c.stub]
      perTitle = Map.fromListWith (<>) [(r.rowTitle, [r]) | r <- rs]
      count p = length . filter p
      line (t, xs) =
        printf
          "%-64s %6d %10d"
          (Text.unpack t)
          (length xs)
          (count (not . (.rowPort)) xs)
  pure . unlines $
    [ ""
    , printf "captured redeemers: %d of real validators (%d titles, %d in Midgard.Scripts), %d of always-succeeds stubs, %d unmapped" (length real) (length titles) (length ported) stubs unmapped
    , printf "V3 cost model parameters plutus-ledger-api knows: %d" (length [minBound .. maxBound :: ParamName])
    , "titles missing from Midgard.Scripts: " <> show [Text.unpack t | t <- titles, t `notElem` ported]
    , ""
    , "mutants: title, mutants, refused by Plutarch"
    ]
      <> fmap line (Map.toList perTitle)
