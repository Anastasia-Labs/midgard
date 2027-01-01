import Test.Tasty

import Midgard.Scripts (MidgardScripts, readPlutarchScripts)

import Spec.Operators qualified as Operators
import Spec.Scheduler qualified as Scheduler

tests :: MidgardScripts -> TestTree
tests ms = testGroup "tests" [Operators.tests ms, Scheduler.tests ms]

main :: IO ()
main = do
  ms <- readPlutarchScripts
  defaultMain $ tests ms
