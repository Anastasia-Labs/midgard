{- | The native-script kernel against its Aiken module @native_script_scan_v1@,
through the probes of @tests/fixtures/aiken-kernel-probes@ in
"Kernels.NativeScript.ScanTests".
-}
module Kernels.NativeScript (tests) where

import Kernels.NativeScript.ScanTests qualified as Scan
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)

tests :: Ledger -> TestTree
tests _ = testGroup "native-script kernel" [Scan.tests]
