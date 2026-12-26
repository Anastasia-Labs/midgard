{-# LANGUAGE OverloadedStrings #-}

{- | Kernel probe test suite for @K086-vm-shared@:

* "Midgard.FaultProof.ValidationMachine.SharedExt" (remaining live functions
  completing 100% of @validation-machine/shared.ak@) against
  @vm_shared_ext_v1.ak@ (22 probes);
* "Midgard.FaultProof.ValidationMachine.WitnessCore" (K086 slice of
  @validation-machine/witness.ak@ + @native-scripts.ak:25-38@),
  "Midgard.FaultProof.ValidationMachine.ScriptIntegrity" (100% of
  @validation-machine/script-integrity.ak@ + K086 landed-dep entries of
  @validation-machine/one-step.ak@) against @vm_script_integrity_v1.ak@
  (21 probes).
-}
module Kernels.VmShared (tests) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Kernels.NativeTxSupport (
  boolD,
  bs,
  fpH,
  inlineC,
  pbool,
  pbytes,
  pbytesD,
  pint,
 )
import Kernels.VmSharedModel
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.ScriptIntegrity (
  pverifyCanonicalDecodeOneStepV1,
  pverifyScriptIntegrity,
  pverifyScriptIntegrityAuthentication,
  pverifyScriptIntegrityAuthenticationSemanticsV1,
  pverifyScriptIntegrityCompact,
  pverifyScriptIntegrityCompactSemanticsV1,
  pverifyScriptIntegrityFinalize,
  pverifyScriptIntegrityFinalizeSemanticsV1,
  pverifyScriptIntegrityWitnessSet,
  pverifyScriptIntegrityWitnessSetSemanticsV1,
  reasonScriptIntegrityHashMismatch,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  pappendScriptExecution,
  pcekMachineStateHash,
  pcurrentScriptPurposeLeaf,
  pfinalizeCekObserverItemsV1,
  pinputSignerAuthorization,
  pminAdaLovelaceV1,
  pmintAssetLeafHash,
  poutputMeetsMinAdaV1,
  ppaymentCredentialSignerAuthorization,
  pprependCekObserverItemV1,
  pprependMintAssetSummary,
  ppurposeKindToRedeemerTag,
  predeemerPointerMatchesPurposeV1,
  predeemerTagForPurposeKindV1,
  pscriptDiscoveryBit,
  pscriptDiscoveryBitmapHas,
  pscriptDiscoveryBitmapInsert,
  psignerFrontierMatches,
  psignerMembershipIsValid,
  psignerNonMembershipIsValid,
  pvalidityIntervalContainsSlot,
  pvalidityIntervalIsMalformed,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  pdecodeFrontierPeaks,
  pencodeCekWitnessV1,
  pencodeNativeScriptsControlV1,
  pencodeScriptIntegrityCompactWitnessV1,
  pencodeScriptIntegrityFinalizeWitnessV1,
  pencodeScriptIntegrityWitnessSetWitnessV1,
  pencodeScriptIntegrityWitnessV1,
  pnativeResolvedContextDataIsWellFormed,
  pnativeScriptsControlFromData,
  pnativeScriptsControlFromWitness,
  pnativeScriptsControlIsWellFormed,
  pnativeScriptsControlToData,
  pscriptIntegrityControlAndStage,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  pconstrTag,
  phaseCanonicalDecode,
  phaseCek,
  phaseScriptIntegrity,
  phaseTerminal,
  sourceKindForced,
  sourceKindNormal,
  verdictPending,
  verdictRejected,
 )
import Midgard.Lib.Data (pat, pconstrFields, pconstrOf)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..))
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (..), TxInInfo)
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (Port (..), ProbeCase (..), Want (..), probe, probeWith)
import Testing.Tx qualified as Tx

-- Local probe-with-reference-inputs harness -----------------------------------

data RefCase = RefCase
  { rcName :: String
  , rcArgs :: [Data]
  , rcRefs :: [TxInInfo]
  , rcWant :: Want
  }

probeRefs ::
  Ledger ->
  Text ->
  (forall s. Term s (PBuiltinList PData :--> PBuiltinList PData :--> PData)) ->
  [RefCase] ->
  TestTree
probeRefs ledger title port cases =
  probeWith
    ledger
    title
    Port
      { opening = \ctx k ->
          plet (pconstrFields ctx) $ \parts ->
            plet (pasList # pat 1 (pconstrFields (pat 0 parts))) $ \references ->
              k (pconstrFields (pat 1 parts)) (\arguments -> port # arguments # references)
      , alone = Just (compiled $ plam $ \arguments references -> port # (pasList # arguments) # (pasList # references))
      }
    [(ProbeCase c.rcName c.rcArgs c.rcWant, \tx -> tx {Tx.referenceInputs = c.rcRefs}) | c <- cases]

-- Plutarch probe adapters -----------------------------------------------------

pbodyFromData :: Term s PData -> NativeTxBodyCompact s
pbodyFromData d =
  let b = pconstrFields d
   in NativeTxBodyCompact
        { spendInputsHash = pbytes 0 b
        , referenceInputsHash = pbytes 1 b
        , outputsHash = pbytes 2 b
        , fee = pint 3 b
        , validityIntervalStart = pint 4 b
        , validityIntervalEnd = pint 5 b
        , requiredObserversHash = pbytes 6 b
        , requiredSignersHash = pbytes 7 b
        , mintHash = pbytes 8 b
        , scriptIntegrityHash = pbytes 9 b
        , auxiliaryDataHash = pbytes 10 b
        , networkId = pint 11 b
        }

pboolArg :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
pboolArg i args = pconstrTag (pat i args) #== 1

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K086 validation-machine shared-ext, witness-core, and script-integrity kernels"
    [ sharedExtMinAdaValidityTests ledger
    , sharedExtSignerTests ledger
    , sharedExtDiscoveryTests ledger
    , sharedExtMintCekTests ledger
    , witnessCoreTests ledger
    , scriptIntegrityTests ledger
    , oneStepTests ledger
    ]

-- 1. Min-Ada & validity intervals (4 probes) ----------------------------------

sharedExtMinAdaValidityTests :: Ledger -> TestTree
sharedExtMinAdaValidityTests ledger =
  testGroup
    "validation_machine/shared (min-Ada & validity)"
    [ probe
        ledger
        "vm_shared_ext_v1.min_ada_lovelace_v1.mint"
        (plam $ \args -> pforgetData (pdata (pminAdaLovelaceV1 # pint 0 args # pint 1 args)))
        [ ProbeCase "zero output bytes" [I 4310, I 0] (Returns (I 689_600))
        , ProbeCase "100-byte output" [I 4310, I 100] (Returns (I 1_120_600))
        , ProbeCase "zero coins per byte" [I 0, I 500] (Returns (I 0))
        , ProbeCase "16384-byte max output" [I 4310, I 16_384] (Returns (I 71_304_640))
        , ProbeCase "cost: 100-byte output" [I 4310, I 100] (Returns (I 1_120_600))
        ]
    , probe
        ledger
        "vm_shared_ext_v1.output_meets_min_ada_v1.mint"
        (plam $ \args -> pbool (poutputMeetsMinAdaV1 # pint 0 args # pint 1 args # pint 2 args))
        [ ProbeCase "exact threshold -> True" [I 4310, I 100, I 1_120_600] (Returns (boolD True))
        , ProbeCase "1 below threshold -> False" [I 4310, I 100, I 1_120_599] (Returns (boolD False))
        , ProbeCase "above threshold -> True" [I 4310, I 100, I 2_000_000] (Returns (boolD True))
        , ProbeCase "zero coins/byte and zero lovelace -> True" [I 0, I 200, I 0] (Returns (boolD True))
        , ProbeCase "cost: exact threshold" [I 4310, I 100, I 1_120_600] (Returns (boolD True))
        ]
    , probe
        ledger
        "vm_shared_ext_v1.validity_interval_is_malformed.mint"
        (plam $ \args -> pbool (pvalidityIntervalIsMalformed # pint 0 args # pint 1 args))
        [ ProbeCase "both unbounded (-1, -1) -> False" [I (-1), I (-1)] (Returns (boolD False))
        , ProbeCase "start unbounded (-1, 10) -> False" [I (-1), I 10] (Returns (boolD False))
        , ProbeCase "end unbounded (10, -1) -> False" [I 10, I (-1)] (Returns (boolD False))
        , ProbeCase "strictly increasing (10, 11) -> False" [I 10, I 11] (Returns (boolD False))
        , ProbeCase "equal (10, 10) -> True" [I 10, I 10] (Returns (boolD True))
        , ProbeCase "inverted (12, 10) -> True" [I 12, I 10] (Returns (boolD True))
        , ProbeCase "zero bounds (0, 0) -> True" [I 0, I 0] (Returns (boolD True))
        , ProbeCase "unbounded start with zero end (-1, 0) -> False" [I (-1), I 0] (Returns (boolD False))
        , ProbeCase "cost: equal bounds" [I 10, I 10] (Returns (boolD True))
        ]
    , probe
        ledger
        "vm_shared_ext_v1.validity_interval_contains_slot.mint"
        (plam $ \args -> pbool (pvalidityIntervalContainsSlot (pbodyFromData (pat 0 args)) (pint 1 args)))
        [ ProbeCase "unbounded (-1, -1) contains 0 -> True" [txBodyCompactD (-1) (-1), I 0] (Returns (boolD True))
        , ProbeCase "lower inclusive (10, -1) at 10 -> True" [txBodyCompactD 10 (-1), I 10] (Returns (boolD True))
        , ProbeCase "lower inclusive (10, -1) at 9 -> False" [txBodyCompactD 10 (-1), I 9] (Returns (boolD False))
        , ProbeCase "upper exclusive (-1, 20) at 19 -> True" [txBodyCompactD (-1) 20, I 19] (Returns (boolD True))
        , ProbeCase "upper exclusive (-1, 20) at 20 -> False" [txBodyCompactD (-1) 20, I 20] (Returns (boolD False))
        , ProbeCase "bounded (10, 20) at 9 -> False" [txBodyCompactD 10 20, I 9] (Returns (boolD False))
        , ProbeCase "bounded (10, 20) at 10 -> True" [txBodyCompactD 10 20, I 10] (Returns (boolD True))
        , ProbeCase "bounded (10, 20) at 19 -> True" [txBodyCompactD 10 20, I 19] (Returns (boolD True))
        , ProbeCase "bounded (10, 20) at 20 -> False" [txBodyCompactD 10 20, I 20] (Returns (boolD False))
        , ProbeCase "cost: bounded inside" [txBodyCompactD 10 20, I 15] (Returns (boolD True))
        ]
    ]

-- 2. Signer frontiers & authorization (5 probes) ------------------------------

sharedExtSignerTests :: Ledger -> TestTree
sharedExtSignerTests ledger =
  let s0 = h28 0x20
      s1 = h28 0x40
      s2 = h28 0x60
      below = h28 0x10
      mid01 = h28 0x30
      mid12 = h28 0x50
      above = h28 0x70

      leaves = signerLeafHash <$> [s0, s1, s2]
      peaks3 = buildPeaks leaves
      comm3 = frontierCommitment 3 peaks3
      sib0 = merkleProofSiblings leaves 0
      sib1 = merkleProofSiblings leaves 1
      sib2 = merkleProofSiblings leaves 2

      peaks1 = buildPeaks [signerLeafHash s0]
      comm1 = frontierCommitment 1 peaks1
      comm0 = frontierCommitment 0 []

      badPeaksHeight = [(1, h32 0xaa)]
      badPeaksShort = [(0, bs 31 0xaa)]
      badSib = [h32 0xff]
   in testGroup
        "validation_machine/shared (signers)"
        [ probe
            ledger
            "vm_shared_ext_v1.signer_frontier_matches.mint"
            (plam $ \args -> pbool (psignerFrontierMatches # pint 0 args # pbytes 1 args # (pasList # pat 2 args)))
            [ ProbeCase "empty frontier -> True" [I 0, B comm0, peaksD []] (Returns (boolD True))
            , ProbeCase "1-signer frontier -> True" [I 1, B comm1, peaksD peaks1] (Returns (boolD True))
            , ProbeCase "3-signer frontier -> True" [I 3, B comm3, peaksD peaks3] (Returns (boolD True))
            , ProbeCase "wrong commitment -> False" [I 3, B (h32 0xee), peaksD peaks3] (Returns (boolD False))
            , ProbeCase "wrong count -> False" [I 2, B comm3, peaksD peaks3] (Returns (boolD False))
            , ProbeCase "malformed peak height -> False" [I 1, B comm1, peaksD badPeaksHeight] (Returns (boolD False))
            , ProbeCase "short peak hash -> False" [I 1, B comm1, peaksD badPeaksShort] (Returns (boolD False))
            , ProbeCase "negative count -> False" [I (-1), B comm0, peaksD []] (Returns (boolD False))
            , ProbeCase "cost: 3-signer frontier" [I 3, B comm3, peaksD peaks3] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.signer_membership_is_valid.mint"
            ( plam $ \args ->
                pbool
                  ( psignerMembershipIsValid
                      # pbytes 0 args
                      # pint 1 args
                      # pbytes 2 args
                      # (pasList # pat 3 args)
                      # pint 4 args
                      # (pasList # pat 5 args)
                  )
            )
            [ ProbeCase "idx 0 valid -> True" [B s0, I 3, B comm3, peaksD peaks3, I 0, List (B <$> sib0)] (Returns (boolD True))
            , ProbeCase "idx 1 valid -> True" [B s1, I 3, B comm3, peaksD peaks3, I 1, List (B <$> sib1)] (Returns (boolD True))
            , ProbeCase "idx 2 valid -> True" [B s2, I 3, B comm3, peaksD peaks3, I 2, List (B <$> sib2)] (Returns (boolD True))
            , ProbeCase "wrong index -> False" [B s0, I 3, B comm3, peaksD peaks3, I 1, List (B <$> sib1)] (Returns (boolD False))
            , ProbeCase "wrong signer hash -> False" [B mid01, I 3, B comm3, peaksD peaks3, I 0, List (B <$> sib0)] (Returns (boolD False))
            , ProbeCase "short 27B signer hash -> False" [B (bs 27 0x20), I 3, B comm3, peaksD peaks3, I 0, List (B <$> sib0)] (Returns (boolD False))
            , ProbeCase "wrong commitment -> False" [B s0, I 3, B (h32 0xee), peaksD peaks3, I 0, List (B <$> sib0)] (Returns (boolD False))
            , ProbeCase "wrong sibling -> False" [B s0, I 3, B comm3, peaksD peaks3, I 0, List (B <$> badSib)] (Returns (boolD False))
            , ProbeCase "out-of-range idx 3 -> False" [B s0, I 3, B comm3, peaksD peaks3, I 3, List []] (Returns (boolD False))
            , ProbeCase "negative idx -1 -> False" [B s0, I 3, B comm3, peaksD peaks3, I (-1), List []] (Returns (boolD False))
            , ProbeCase "cost: idx 1 in 3-signer frontier" [B s1, I 3, B comm3, peaksD peaks3, I 1, List (B <$> sib1)] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.signer_non_membership_is_valid.mint"
            ( plam $ \args ->
                pbool
                  ( psignerNonMembershipIsValid
                      # pbytes 0 args
                      # pint 1 args
                      # pbytes 2 args
                      # pat 3 args
                  )
            )
            [ ProbeCase "NoSignerSetProof -> False" [B mid01, I 3, B comm3, noSignerProofD] (Returns (boolD False))
            , ProbeCase "SignerMembershipProof -> False" [B s0, I 3, B comm3, signerMembershipProofD peaks3 0 sib0] (Returns (boolD False))
            , ProbeCase "EmptySignerSetProof empty -> True" [B below, I 0, B comm0, emptySignerSetProofD []] (Returns (boolD True))
            , ProbeCase "EmptySignerSetProof non-empty -> False" [B below, I 3, B comm3, emptySignerSetProofD peaks3] (Returns (boolD False))
            , ProbeCase "EmptySignerSetProof bad comm -> False" [B below, I 0, B (h32 0xee), emptySignerSetProofD []] (Returns (boolD False))
            , ProbeCase "SignerBelowFirstProof valid -> True" [B below, I 3, B comm3, signerBelowFirstProofD peaks3 s0 sib0] (Returns (boolD True))
            , ProbeCase "SignerBelowFirstProof equal -> False" [B s0, I 3, B comm3, signerBelowFirstProofD peaks3 s0 sib0] (Returns (boolD False))
            , ProbeCase "SignerBelowFirstProof greater -> False" [B mid01, I 3, B comm3, signerBelowFirstProofD peaks3 s0 sib0] (Returns (boolD False))
            , ProbeCase "SignerBelowFirstProof bad proof -> False" [B below, I 3, B comm3, signerBelowFirstProofD peaks3 s0 badSib] (Returns (boolD False))
            , ProbeCase "SignerAboveLastProof valid -> True" [B above, I 3, B comm3, signerAboveLastProofD peaks3 s2 sib2] (Returns (boolD True))
            , ProbeCase "SignerAboveLastProof equal -> False" [B s2, I 3, B comm3, signerAboveLastProofD peaks3 s2 sib2] (Returns (boolD False))
            , ProbeCase "SignerAboveLastProof less -> False" [B mid12, I 3, B comm3, signerAboveLastProofD peaks3 s2 sib2] (Returns (boolD False))
            , ProbeCase "SignerAboveLastProof count 0 -> False" [B above, I 0, B comm0, signerAboveLastProofD [] s2 []] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof 0..1 valid -> True" [B mid01, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 sib1] (Returns (boolD True))
            , ProbeCase "SignerBetweenProof 1..2 valid -> True" [B mid12, I 3, B comm3, signerBetweenProofD peaks3 1 s1 sib1 s2 sib2] (Returns (boolD True))
            , ProbeCase "SignerBetweenProof equal lower -> False" [B s0, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 sib1] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof equal upper -> False" [B s1, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 sib1] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof target below lower -> False" [B below, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 sib1] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof target above upper -> False" [B above, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 sib1] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof lowerIdx out of range -> False" [B mid12, I 3, B comm3, signerBetweenProofD peaks3 2 s1 sib1 s2 sib2] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof negative lowerIdx -> False" [B mid01, I 3, B comm3, signerBetweenProofD peaks3 (-1) s0 sib0 s1 sib1] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof bad lower sibling -> False" [B mid01, I 3, B comm3, signerBetweenProofD peaks3 0 s0 badSib s1 sib1] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof bad upper sibling -> False" [B mid01, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 badSib] (Returns (boolD False))
            , ProbeCase "SignerBetweenProof short upper hash -> False" [B mid01, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 (bs 27 0x40) sib1] (Returns (boolD False))
            , ProbeCase "cost: SignerBetweenProof 0..1" [B mid01, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 sib1] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.payment_credential_signer_authorization.mint"
            ( plam $ \args ->
                ppaymentCredentialSignerAuthorization
                  # pat 0 args
                  # pint 1 args
                  # pbytes 2 args
                  # pat 3 args
            )
            [ ProbeCase "ScriptCredential + NoSignerSetProof -> Authorized" [scriptCredD (h28 0x99), I 3, B comm3, noSignerProofD] (Returns authAuthorizedD)
            , ProbeCase "ScriptCredential + EmptySignerSetProof -> Malformed" [scriptCredD (h28 0x99), I 0, B comm0, emptySignerSetProofD []] (Returns authMalformedD)
            , ProbeCase "PubKey + valid membership -> Authorized" [pubKeyCredD s1, I 3, B comm3, signerMembershipProofD peaks3 1 sib1] (Returns authAuthorizedD)
            , ProbeCase "PubKey + invalid membership -> Malformed" [pubKeyCredD s1, I 3, B comm3, signerMembershipProofD peaks3 1 badSib] (Returns authMalformedD)
            , ProbeCase "PubKey + valid non-membership -> Missing" [pubKeyCredD mid01, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 sib1] (Returns authMissingD)
            , ProbeCase "PubKey + NoSignerSetProof -> Malformed" [pubKeyCredD mid01, I 3, B comm3, noSignerProofD] (Returns authMalformedD)
            , ProbeCase "cost: PubKey non-membership Missing" [pubKeyCredD mid01, I 3, B comm3, signerBetweenProofD peaks3 0 s0 sib0 s1 sib1] (Returns authMissingD)
            ]
        , probe
            ledger
            "vm_shared_ext_v1.input_signer_authorization.mint"
            ( plam $ \args ->
                pinputSignerAuthorization
                  # pint 0 args
                  # pat 1 args
                  # pint 2 args
                  # pbytes 3 args
                  # pat 4 args
            )
            [ ProbeCase "forced + NoSignerSetProof -> Authorized" [I 1, midgardAddrD (pubKeyCredD s0), I 3, B comm3, noSignerProofD] (Returns authAuthorizedD)
            , ProbeCase "forced + non-NoSignerSetProof -> Malformed" [I 1, midgardAddrD (pubKeyCredD s0), I 0, B comm0, emptySignerSetProofD []] (Returns authMalformedD)
            , ProbeCase "normal + PubKey valid -> Authorized" [I 0, midgardAddrD (pubKeyCredD s0), I 3, B comm3, signerMembershipProofD peaks3 0 sib0] (Returns authAuthorizedD)
            , ProbeCase "normal + PubKey below-first -> Missing" [I 0, midgardAddrD (pubKeyCredD below), I 3, B comm3, signerBelowFirstProofD peaks3 s0 sib0] (Returns authMissingD)
            , ProbeCase "normal + ScriptCredential -> Authorized" [I 0, midgardAddrD (scriptCredD (h28 0x99)), I 3, B comm3, noSignerProofD] (Returns authAuthorizedD)
            , ProbeCase "invalid source_kind 2 -> Fails" [I 2, midgardAddrD (pubKeyCredD s0), I 3, B comm3, noSignerProofD] Fails
            , ProbeCase "invalid source_kind -1 -> Fails" [I (-1), midgardAddrD (pubKeyCredD s0), I 3, B comm3, noSignerProofD] Fails
            , ProbeCase "cost: normal PubKey valid membership" [I 0, midgardAddrD (pubKeyCredD s0), I 3, B comm3, signerMembershipProofD peaks3 0 sib0] (Returns authAuthorizedD)
            ]
        ]

-- 3. Script discovery & redeemer mapping (8 probes) ---------------------------

sharedExtDiscoveryTests :: Ledger -> TestTree
sharedExtDiscoveryTests ledger =
  let eLeaf0 = executionLeafHash 0 (h32 0x10) (h32 0x11) ""
      eLeaf1 = executionLeafHash 3 (h32 0x20) (h32 0x21) (h32 0x22)
      eLeaf2 = executionLeafHash 128 (h32 0x30) (h32 0x31) (h32 0x32)
      eLeaf3 = executionLeafHash 3 (h32 0x40) (h32 0x41) (h32 0x42)

      p0 = []
      p1 = appendLeafPeaks p0 eLeaf0
      p2 = appendLeafPeaks p1 eLeaf1
      p3 = appendLeafPeaks p2 eLeaf2
      p4 = appendLeafPeaks p3 eLeaf3

      disc0 = discoveryControlD 0 0 (h28 0x51) "spend-subj" 0 p0
      disc2 = discoveryControlD 1 2 (h28 0x52) "mint-subj" 2 p2
      disc3 = discoveryControlD 2 3 (h28 0x53) "" 3 p3
      discRecv = discoveryControlD 3 4 (h28 0x54) "recv-subj" 0 p0
      discBadKind = discoveryControlD 4 0 (h28 0x51) "" 0 p0
      discNegIdx = discoveryControlD 0 (-1) (h28 0x51) "" 0 p0
      discShortHash = discoveryControlD 0 0 (bs 27 0x51) "" 0 p0
   in testGroup
        "validation_machine/shared (discovery & redeemers)"
        [ probe
            ledger
            "vm_shared_ext_v1.script_discovery_bit.mint"
            (plam $ \args -> pforgetData (pdata (pscriptDiscoveryBit # pint 0 args)))
            [ ProbeCase "bit 0 -> 1" [I 0] (Returns (I 1))
            , ProbeCase "bit 1 -> 2" [I 1] (Returns (I 2))
            , ProbeCase "bit 5 -> 32" [I 5] (Returns (I 32))
            , ProbeCase "bit 10 -> 1024" [I 10] (Returns (I 1024))
            , ProbeCase "bit 32 -> 2^32" [I 32] (Returns (I 4_294_967_296))
            , ProbeCase "bit 64 -> 2^64" [I 64] (Returns (I 18_446_744_073_709_551_616))
            , ProbeCase "negative -1 -> Fails" [I (-1)] Fails
            , ProbeCase "cost: bit 32" [I 32] (Returns (I 4_294_967_296))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.script_discovery_bitmap_has.mint"
            (plam $ \args -> pbool (pscriptDiscoveryBitmapHas # pint 0 args # pint 1 args))
            [ ProbeCase "empty bitmap bit 0 -> False" [I 0, I 0] (Returns (boolD False))
            , ProbeCase "5 has bit 0 -> True" [I 5, I 0] (Returns (boolD True))
            , ProbeCase "5 has bit 1 -> False" [I 5, I 1] (Returns (boolD False))
            , ProbeCase "5 has bit 2 -> True" [I 5, I 2] (Returns (boolD True))
            , ProbeCase "2^20 has bit 20 -> True" [I (2 ^ (20 :: Int)), I 20] (Returns (boolD True))
            , ProbeCase "2^20 has bit 19 -> False" [I (2 ^ (20 :: Int)), I 19] (Returns (boolD False))
            , ProbeCase "negative -1 has bit 0 -> True" [I (-1), I 0] (Returns (boolD True))
            , ProbeCase "negative -2 has bit 0 -> False" [I (-2), I 0] (Returns (boolD False))
            , ProbeCase "negative -2 has bit 1 -> True" [I (-2), I 1] (Returns (boolD True))
            , ProbeCase "negative index -> Fails" [I 5, I (-1)] Fails
            , ProbeCase "cost: bit 20" [I (2 ^ (20 :: Int)), I 20] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.script_discovery_bitmap_insert.mint"
            (plam $ \args -> pforgetData (pdata (pscriptDiscoveryBitmapInsert # pint 0 args # pint 1 args)))
            [ ProbeCase "insert 0 into 0 -> 1" [I 0, I 0] (Returns (I 1))
            , ProbeCase "insert 2 into 1 -> 5" [I 1, I 2] (Returns (I 5))
            , ProbeCase "idempotent insert 2 into 5 -> 5" [I 5, I 2] (Returns (I 5))
            , ProbeCase "insert 20 into 5 -> 5 + 2^20" [I 5, I 20] (Returns (I (5 + 2 ^ (20 :: Int))))
            , ProbeCase "negative -2 insert 0 -> -1" [I (-2), I 0] (Returns (I (-1)))
            , ProbeCase "negative -1 insert 0 -> -1" [I (-1), I 0] (Returns (I (-1)))
            , ProbeCase "negative index -> Fails" [I 0, I (-1)] Fails
            , ProbeCase "cost: insert 20 into 5" [I 5, I 20] (Returns (I (5 + 2 ^ (20 :: Int))))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.append_script_execution.mint"
            ( plam $ \args ->
                pappendScriptExecution
                  # pat 0 args
                  # pbytes 1 args
                  # pbytes 2 args
                  # pint 3 args
                  # pbytes 4 args
            )
            [ ProbeCase "append native (0 -> 1)" [disc0, B (h32 0x10), B (h32 0x11), I 0, B ""] (Returns (builtFrontierD 1 p1))
            , ProbeCase "append MidgardV1 (2 -> 3)" [disc2, B (h32 0x30), B (h32 0x31), I 128, B (h32 0x32)] (Returns (builtFrontierD 3 p3))
            , ProbeCase "append PlutusV3 carry merge (3 -> 4)" [disc3, B (h32 0x40), B (h32 0x41), I 3, B (h32 0x42)] (Returns (builtFrontierD 4 p4))
            , ProbeCase "invalid language tag 2 -> Fails" [disc0, B (h32 0x10), B (h32 0x11), I 2, B ""] Fails
            , ProbeCase "short purpose leaf 31B -> Fails" [disc0, B (bs 31 0x10), B (h32 0x11), I 0, B ""] Fails
            , ProbeCase "invalid 1B redeemer leaf -> Fails" [disc0, B (h32 0x10), B (h32 0x11), I 3, B "\x01"] Fails
            , ProbeCase "cost: carry merge 3 -> 4" [disc3, B (h32 0x40), B (h32 0x41), I 3, B (h32 0x42)] (Returns (builtFrontierD 4 p4))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.current_script_purpose_leaf.mint"
            (plam $ \args -> pbytesD (pcurrentScriptPurposeLeaf # pat 0 args))
            [ ProbeCase "kind 0 spend" [disc0] (Returns (B (purposeLeafHash 0 0 (h28 0x51) "spend-subj")))
            , ProbeCase "kind 1 mint" [disc2] (Returns (B (purposeLeafHash 1 2 (h28 0x52) "mint-subj")))
            , ProbeCase "kind 2 observe empty subject" [disc3] (Returns (B (purposeLeafHash 2 3 (h28 0x53) "")))
            , ProbeCase "kind 3 receive" [discRecv] (Returns (B (purposeLeafHash 3 4 (h28 0x54) "recv-subj")))
            , ProbeCase "invalid kind 4 -> Fails" [discBadKind] Fails
            , ProbeCase "negative index -> Fails" [discNegIdx] Fails
            , ProbeCase "short 27B script hash -> Fails" [discShortHash] Fails
            , ProbeCase "cost: kind 1 mint" [disc2] (Returns (B (purposeLeafHash 1 2 (h28 0x52) "mint-subj")))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.redeemer_tag_for_purpose_kind_v1.mint"
            ( plam $ \args ->
                pmatch (predeemerTagForPurposeKindV1 # pint 0 args) $ \case
                  PJust n -> pconstrOf 0 [pforgetData (pdata n)]
                  PNothing -> pconstrOf 1 []
            )
            [ ProbeCase "kind 0 -> Some(0)" [I 0] (Returns (optionD (Just (I 0))))
            , ProbeCase "kind 1 -> Some(1)" [I 1] (Returns (optionD (Just (I 1))))
            , ProbeCase "kind 2 -> Some(3)" [I 2] (Returns (optionD (Just (I 3))))
            , ProbeCase "kind 3 -> Some(6)" [I 3] (Returns (optionD (Just (I 6))))
            , ProbeCase "kind -1 -> None" [I (-1)] (Returns (optionD Nothing))
            , ProbeCase "kind 4 -> None" [I 4] (Returns (optionD Nothing))
            , ProbeCase "kind 99 -> None" [I 99] (Returns (optionD Nothing))
            , ProbeCase "cost: kind 2" [I 2] (Returns (optionD (Just (I 3))))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.redeemer_pointer_matches_purpose_v1.mint"
            (plam $ \args -> pbool (predeemerPointerMatchesPurposeV1 # pint 0 args # pint 1 args # pint 2 args # pint 3 args))
            [ ProbeCase "spend matches (0, 5, 0, 5)" [I 0, I 5, I 0, I 5] (Returns (boolD True))
            , ProbeCase "mint matches (1, 0, 1, 0)" [I 1, I 0, I 1, I 0] (Returns (boolD True))
            , ProbeCase "observe matches (2, 3, 3, 3)" [I 2, I 3, I 3, I 3] (Returns (boolD True))
            , ProbeCase "receive matches (3, 2, 6, 2)" [I 3, I 2, I 6, I 2] (Returns (boolD True))
            , ProbeCase "wrong tag (2, 3, 2, 3) -> False" [I 2, I 3, I 2, I 3] (Returns (boolD False))
            , ProbeCase "wrong index (0, 5, 0, 4) -> False" [I 0, I 5, I 0, I 4] (Returns (boolD False))
            , ProbeCase "invalid kind 4 -> False" [I 4, I 0, I 0, I 0] (Returns (boolD False))
            , ProbeCase "negative kind -1 -> False" [I (-1), I 0, I 0, I 0] (Returns (boolD False))
            , ProbeCase "cost: receive match" [I 3, I 2, I 6, I 2] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.purpose_kind_to_redeemer_tag.mint"
            (plam $ \args -> pforgetData (pdata (ppurposeKindToRedeemerTag # pint 0 args)))
            [ ProbeCase "kind 0 -> 0" [I 0] (Returns (I 0))
            , ProbeCase "kind 1 -> 1" [I 1] (Returns (I 1))
            , ProbeCase "kind 2 -> 3" [I 2] (Returns (I 3))
            , ProbeCase "kind 3 -> 6" [I 3] (Returns (I 6))
            , ProbeCase "kind -1 -> Fails" [I (-1)] Fails
            , ProbeCase "kind 4 -> Fails" [I 4] Fails
            , ProbeCase "cost: kind 3" [I 3] (Returns (I 6))
            ]
        ]

-- 4. Mint leaves & CEK data helpers (5 probes) --------------------------------

sharedExtMintCekTests :: Ledger -> TestTree
sharedExtMintCekTests ledger =
  let obs1 = h28 0x71
      obs2 = h28 0x72
      seqList1 = prependCekObserverItemModel obs1 True emptyDataListSummaryModel
      seqList2 = prependCekObserverItemModel obs2 True seqList1
      seqMap1 = prependCekObserverItemModel obs1 False emptyDataPairSummaryModel
      seqMap2 = prependCekObserverItemModel obs2 False seqMap1

      mint1 = prependMintAssetSummaryModel "" 1 emptyDataPairSummaryModel
      mint2 = prependMintAssetSummaryModel (bs 32 0xaa) (-500) mint1
      mintBig = prependMintAssetSummaryModel (bs 70 0xbb) (2 ^ (70 :: Int) + 7) emptyDataPairSummaryModel
   in testGroup
        "validation_machine/shared (mint & CEK data)"
        [ probe
            ledger
            "vm_shared_ext_v1.mint_asset_leaf_hash.mint"
            (plam $ \args -> pbytesD (pmintAssetLeafHash # pbytes 0 args # pbytes 1 args # pint 2 args))
            [ ProbeCase "empty asset name + qty 1" [B (h28 0x11), B "", I 1] (Returns (B (mintAssetLeafHashModel (h28 0x11) "" 1)))
            , ProbeCase "32B asset name + negative qty" [B (h28 0x22), B (bs 32 0xaa), I (-500)] (Returns (B (mintAssetLeafHashModel (h28 0x22) (bs 32 0xaa) (-500))))
            , ProbeCase "large positive qty" [B (h28 0x33), B "TOK", I 1_000_000_000_000] (Returns (B (mintAssetLeafHashModel (h28 0x33) "TOK" 1_000_000_000_000)))
            , ProbeCase "27B policy -> Fails" [B (bs 27 0x11), B "", I 1] Fails
            , ProbeCase "33B asset name -> Fails" [B (h28 0x11), B (bs 33 0xaa), I 1] Fails
            , ProbeCase "zero quantity -> Fails" [B (h28 0x11), B "TOK", I 0] Fails
            , ProbeCase "cost: 32B asset name + negative qty" [B (h28 0x22), B (bs 32 0xaa), I (-500)] (Returns (B (mintAssetLeafHashModel (h28 0x22) (bs 32 0xaa) (-500))))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.cek_machine_state_hash.mint"
            (plam $ \args -> pbytesD (pcekMachineStateHash # pat 0 args))
            [ ProbeCase "mode 0 initial" [machineStateD 0 0 (h32 0x01) (h32 0x02) (h32 0x03) 0 0 0] (Returns (B (cekMachineStateHashModel 0 0 (h32 0x01) (h32 0x02) (h32 0x03) 0 0 0)))
            , ProbeCase "mode 8 terminal" [machineStateD 8 5 (h32 0x11) (h32 0x22) (h32 0x33) 42 500_000 120_000] (Returns (B (cekMachineStateHashModel 8 5 (h32 0x11) (h32 0x22) (h32 0x33) 42 500_000 120_000)))
            , ProbeCase "mode 9 -> Fails" [machineStateD 9 0 (h32 0x01) (h32 0x02) (h32 0x03) 0 0 0] Fails
            , ProbeCase "mode -1 -> Fails" [machineStateD (-1) 0 (h32 0x01) (h32 0x02) (h32 0x03) 0 0 0] Fails
            , ProbeCase "short 31B focus root -> Fails" [machineStateD 0 0 (bs 31 0x01) (h32 0x02) (h32 0x03) 0 0 0] Fails
            , ProbeCase "cost: mode 8 terminal" [machineStateD 8 5 (h32 0x11) (h32 0x22) (h32 0x33) 42 500_000 120_000] (Returns (B (cekMachineStateHashModel 8 5 (h32 0x11) (h32 0x22) (h32 0x33) 42 500_000 120_000)))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.prepend_cek_observer_item_v1.mint"
            (plam $ \args -> pprependCekObserverItemV1 # pbytes 0 args # pboolArg 1 args # pat 2 args)
            [ ProbeCase "midgard list onto empty" [B obs1, boolD True, dataSeqSummaryD emptyDataListSummaryModel] (Returns (dataSeqSummaryD seqList1))
            , ProbeCase "midgard list onto 1-item" [B obs2, boolD True, dataSeqSummaryD seqList1] (Returns (dataSeqSummaryD seqList2))
            , ProbeCase "cardano map onto empty" [B obs1, boolD False, dataSeqSummaryD emptyDataPairSummaryModel] (Returns (dataSeqSummaryD seqMap1))
            , ProbeCase "cardano map onto 1-item" [B obs2, boolD False, dataSeqSummaryD seqMap1] (Returns (dataSeqSummaryD seqMap2))
            , ProbeCase "short 27B observer hash -> Fails" [B (bs 27 0x71), boolD True, dataSeqSummaryD emptyDataListSummaryModel] Fails
            , ProbeCase "long 29B observer hash -> Fails" [B (bs 29 0x71), boolD False, dataSeqSummaryD emptyDataPairSummaryModel] Fails
            , ProbeCase "cost: cardano map observer" [B obs2, boolD False, dataSeqSummaryD seqMap1] (Returns (dataSeqSummaryD seqMap2))
            , ProbeCase "cost: midgard list observer" [B obs2, boolD True, dataSeqSummaryD seqList1] (Returns (dataSeqSummaryD seqList2))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.finalize_cek_observer_items_v1.mint"
            (plam $ \args -> pfinalizeCekObserverItemsV1 # pat 0 args # pboolArg 1 args)
            [ ProbeCase "midgard list empty" [dataSeqSummaryD emptyDataListSummaryModel, boolD True] (Returns (dataSummaryD (finalizeCekObserverItemsModel emptyDataListSummaryModel True)))
            , ProbeCase "midgard list 2 items" [dataSeqSummaryD seqList2, boolD True] (Returns (dataSummaryD (finalizeCekObserverItemsModel seqList2 True)))
            , ProbeCase "cardano map empty" [dataSeqSummaryD emptyDataPairSummaryModel, boolD False] (Returns (dataSummaryD (finalizeCekObserverItemsModel emptyDataPairSummaryModel False)))
            , ProbeCase "cardano map 2 items" [dataSeqSummaryD seqMap2, boolD False] (Returns (dataSummaryD (finalizeCekObserverItemsModel seqMap2 False)))
            , ProbeCase "cost: cardano map 2 items" [dataSeqSummaryD seqMap2, boolD False] (Returns (dataSummaryD (finalizeCekObserverItemsModel seqMap2 False)))
            ]
        , probe
            ledger
            "vm_shared_ext_v1.prepend_mint_asset_summary.mint"
            (plam $ \args -> pprependMintAssetSummary # pbytes 0 args # pint 1 args # pat 2 args)
            [ ProbeCase "empty name + qty 1 onto empty" [B "", I 1, dataSeqSummaryD emptyDataPairSummaryModel] (Returns (dataSeqSummaryD mint1))
            , ProbeCase "32B name + neg qty onto 1-item" [B (bs 32 0xaa), I (-500), dataSeqSummaryD mint1] (Returns (dataSeqSummaryD mint2))
            , ProbeCase "70B chunked name + >64-bit qty" [B (bs 70 0xbb), I (2 ^ (70 :: Int) + 7), dataSeqSummaryD emptyDataPairSummaryModel] (Returns (dataSeqSummaryD mintBig))
            , ProbeCase "cost: 32B name + neg qty" [B (bs 32 0xaa), I (-500), dataSeqSummaryD mint1] (Returns (dataSeqSummaryD mint2))
            ]
        ]

-- 5. WitnessCore & native_scripts K086 slice (11 probes) ----------------------

witnessCoreTests :: Ledger -> TestTree
witnessCoreTests ledger =
  let fx = mkTxFixture sourceKindNormal [(8, field [bs 40 0x81])] Nothing
      ctrl = mkDefaultControl fx
      ctrlEmpty =
        ctrl
          { ncResolvedInputCount = 0
          , ncSpendInputCount = 0
          , ncResolvedItemPeaks = []
          , ncSourceCount = 0
          , ncSourcePeaks = []
          , ncRedeemerCount = 0
          , ncRedeemerPeaks = []
          , ncPurposeCount = 0
          , ncPurposePeaks = []
          , ncOutputCount = 0
          , ncOutputPeaks = []
          , ncOutputDescriptorPeaks = []
          , ncMintCount = 0
          , ncMintPeaks = []
          , ncExecutionCount = 0
          , ncExecutionPeaks = []
          , ncExecutionCursor = 0
          , ncLanguageBitmap = 0
          }
      ctrlCbor = encodeNativeControlModel ctrl
      ctrl24Cbor = "\x98\x18" <> BS.drop 2 (BS.take (BS.length ctrlCbor - 34) ctrlCbor)
      ctrl26Cbor = "\x98\x1a" <> BS.drop 2 ctrlCbor <> "\x00"

      peaks3 = buildPeaks [h32 0x11, h32 0x12, h32 0x13]
      w0 = encodeScriptIntegrityW0 ctrl
      w2 = encodeScriptIntegrityW2 ctrl fx.fxScriptIntegrityHash fx.fxWitnessSetHash
      w99 = "\x82" <> defBytes ctrlCbor <> cborInt 99
      w1Elem = "\x81" <> defBytes ctrlCbor
   in testGroup
        "validation_machine/witness & native_scripts (K086 slice)"
        [ probe
            ledger
            "vm_script_integrity_v1.decode_frontier_peaks.mint"
            (plam $ \args -> plistData # (pdecodeFrontierPeaks # pat 0 args))
            [ ProbeCase "empty peaks" [rawPeaksD []] (Returns (peaksD []))
            , ProbeCase "1 peak" [rawPeaksD [(0, h32 0x11)]] (Returns (peaksD [(0, h32 0x11)]))
            , ProbeCase "2 peaks (3 leaves)" [rawPeaksD peaks3] (Returns (peaksD peaks3))
            , ProbeCase "3-element peak -> Fails" [List [List [I 0, B (h32 0x11), I 9]]] Fails
            , ProbeCase "1-element peak -> Fails" [List [List [I 0]]] Fails
            , ProbeCase "non-list -> Fails" [I 42] Fails
            , ProbeCase "wrong field type -> Fails" [List [List [B "", B (h32 0x11)]]] Fails
            , ProbeCase "cost: 2 peaks" [rawPeaksD peaks3] (Returns (peaksD peaks3))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.native_scripts_control_from_witness.mint"
            (plam $ \args -> pnativeScriptsControlFromWitness (pbytes 0 args) pnativeScriptsControlToData)
            [ ProbeCase "valid 25-field control" [B ctrlCbor] (Returns (nativeControlD ctrl))
            , ProbeCase "empty-peaks control" [B (encodeNativeControlModel ctrlEmpty)] (Returns (nativeControlD ctrlEmpty))
            , ProbeCase "24-field control -> Fails" [B ctrl24Cbor] Fails
            , ProbeCase "26-field control -> Fails" [B ctrl26Cbor] Fails
            , ProbeCase "invalid CBOR -> Fails" [B "\xff"] Fails
            , ProbeCase "cost: 25-field control" [B ctrlCbor] (Returns (nativeControlD ctrl))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.encode_native_scripts_control_v1.mint"
            (plam $ \args -> pnativeScriptsControlFromData (pat 0 args) (pbytesD . pencodeNativeScriptsControlV1))
            [ ProbeCase "populated control" [nativeControlD ctrl] (Returns (B ctrlCbor))
            , ProbeCase "empty-peaks control" [nativeControlD ctrlEmpty] (Returns (B (encodeNativeControlModel ctrlEmpty)))
            , ProbeCase "cost: populated control" [nativeControlD ctrl] (Returns (B ctrlCbor))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.native_resolved_context_is_well_formed.mint"
            (plam $ \args -> pbool (pnativeResolvedContextDataIsWellFormed # pat 0 args))
            [ ProbeCase "valid (spend=1, resolved=2) -> True" [nativeControlD ctrl] (Returns (boolD True))
            , ProbeCase "empty (spend=0, resolved=0) -> True" [nativeControlD ctrlEmpty] (Returns (boolD True))
            , ProbeCase "negative spend -> False" [nativeControlD ctrl {ncSpendInputCount = -1}] (Returns (boolD False))
            , ProbeCase "spend > resolved -> False" [nativeControlD ctrl {ncSpendInputCount = 3}] (Returns (boolD False))
            , ProbeCase "malformed resolved peaks -> False" [nativeControlD ctrl {ncResolvedItemPeaks = []}] (Returns (boolD False))
            , ProbeCase "cost: valid resolved context" [nativeControlD ctrl] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.native_scripts_control_is_well_formed.mint"
            (plam $ \args -> pnativeScriptsControlFromData (pat 0 args) (pbool . pnativeScriptsControlIsWellFormed))
            [ ProbeCase "valid default control -> True" [nativeControlD ctrl] (Returns (boolD True))
            , ProbeCase "valid empty control -> True" [nativeControlD ctrlEmpty] (Returns (boolD True))
            , ProbeCase "short schedule hash 31B -> False" [nativeControlD ctrl {ncResolutionScheduleHash = bs 31 0x77}] (Returns (boolD False))
            , ProbeCase "short signer commitment 31B -> False" [nativeControlD ctrl {ncSignerFrontierCommitment = bs 31 0x00}] (Returns (boolD False))
            , ProbeCase "negative signer_count -> False" [nativeControlD ctrl {ncSignerCount = -1}] (Returns (boolD False))
            , ProbeCase "spend > resolved -> False" [nativeControlD ctrl {ncSpendInputCount = 3}] (Returns (boolD False))
            , ProbeCase "mint_count 16385 > max -> False" [nativeControlD ctrl {ncMintCount = 16_385}] (Returns (boolD False))
            , ProbeCase "execution_count /= purpose_count -> False" [nativeControlD ctrl {ncExecutionCount = 1, ncExecutionPeaks = buildPeaks [h32 0x91], ncExecutionCursor = 1}] (Returns (boolD False))
            , ProbeCase "execution_cursor > execution_count -> False" [nativeControlD ctrl {ncExecutionCursor = 3}] (Returns (boolD False))
            , ProbeCase "language_bitmap 4 -> False" [nativeControlD ctrl {ncLanguageBitmap = 4}] (Returns (boolD False))
            , ProbeCase "language_bitmap -1 -> False" [nativeControlD ctrl {ncLanguageBitmap = -1}] (Returns (boolD False))
            , ProbeCase "bad output_descriptor_peaks -> False" [nativeControlD ctrl {ncOutputDescriptorPeaks = []}] (Returns (boolD False))
            , ProbeCase "cost: valid default control" [nativeControlD ctrl] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.encode_script_integrity_witness_v1.mint"
            (plam $ \args -> pnativeScriptsControlFromData (pat 0 args) (pbytesD . pencodeScriptIntegrityWitnessV1))
            [ ProbeCase "stage 0 witness" [nativeControlD ctrl] (Returns (B w0))
            , ProbeCase "cost: stage 0 witness" [nativeControlD ctrl] (Returns (B w0))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.encode_script_integrity_compact_witness_v1.mint"
            (plam $ \args -> pnativeScriptsControlFromData (pat 0 args) (pbytesD . pencodeScriptIntegrityCompactWitnessV1))
            [ ProbeCase "stage 1 witness" [nativeControlD ctrl] (Returns (B (encodeScriptIntegrityW1 ctrl)))
            , ProbeCase "cost: stage 1 witness" [nativeControlD ctrl] (Returns (B (encodeScriptIntegrityW1 ctrl)))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.encode_script_integrity_witness_set_witness_v1.mint"
            ( plam $ \args ->
                pnativeScriptsControlFromData (pat 0 args) $ \c ->
                  pbytesD (pencodeScriptIntegrityWitnessSetWitnessV1 c (pbytes 1 args) (pbytes 2 args))
            )
            [ ProbeCase "stage 2 witness" [nativeControlD ctrl, B fx.fxScriptIntegrityHash, B fx.fxWitnessSetHash] (Returns (B w2))
            , ProbeCase "short 31B sih -> Fails" [nativeControlD ctrl, B (bs 31 0x01), B fx.fxWitnessSetHash] Fails
            , ProbeCase "short 31B wsh -> Fails" [nativeControlD ctrl, B fx.fxScriptIntegrityHash, B (bs 31 0x02)] Fails
            , ProbeCase "cost: stage 2 witness" [nativeControlD ctrl, B fx.fxScriptIntegrityHash, B fx.fxWitnessSetHash] (Returns (B w2))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.encode_script_integrity_finalize_witness_v1.mint"
            ( plam $ \args ->
                pnativeScriptsControlFromData (pat 0 args) $ \c ->
                  pbytesD (pencodeScriptIntegrityFinalizeWitnessV1 c (pbytes 1 args) (pbytes 2 args))
            )
            [ ProbeCase "stage 3 witness" [nativeControlD ctrl, B fx.fxScriptIntegrityHash, B fx.fxRedeemerWitsHash] (Returns (B (encodeScriptIntegrityW3 ctrl fx.fxScriptIntegrityHash fx.fxRedeemerWitsHash)))
            , ProbeCase "short 31B sih -> Fails" [nativeControlD ctrl, B (bs 31 0x01), B fx.fxRedeemerWitsHash] Fails
            , ProbeCase "short 31B redHash -> Fails" [nativeControlD ctrl, B fx.fxScriptIntegrityHash, B (bs 31 0x02)] Fails
            , ProbeCase "cost: stage 3 witness" [nativeControlD ctrl, B fx.fxScriptIntegrityHash, B fx.fxRedeemerWitsHash] (Returns (B (encodeScriptIntegrityW3 ctrl fx.fxScriptIntegrityHash fx.fxRedeemerWitsHash)))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.encode_cek_witness_v1.mint"
            ( plam $ \args ->
                pnativeScriptsControlFromData (pat 0 args) $ \c ->
                  pbytesD
                    ( pencodeCekWitnessV1
                        c
                        (pbytes 1 args)
                        (pint 2 args)
                        (pint 3 args)
                        (pint 4 args)
                        (pbytes 5 args)
                        (pint 6 args)
                        (pint 7 args)
                        (pbytes 8 args)
                        (pint 9 args)
                        (pint 10 args)
                    )
            )
            [ ProbeCase
                "initial CEK witness"
                [nativeControlD ctrl, B "", I 0, I 0, I 0, B "", I 0, I 0, B "", I (-1), I (-1)]
                (Returns (B (encodeCekWitnessModel ctrl "" 0 0 0 "" 0 0 "" (-1) (-1))))
            , ProbeCase
                "active CEK witness (pins prog_hash before cpu/mem limits)"
                [nativeControlD ctrl, B "\x80", I 1, I 500, I 200, B (h32 0x44), I 1_000_000, I 500_000, B (h28 0x55), I 2, I 3]
                (Returns (B (encodeCekWitnessModel ctrl "\x80" 1 500 200 (h32 0x44) 1_000_000 500_000 (h28 0x55) 2 3)))
            , ProbeCase "execCur < 0 -> Fails" [nativeControlD ctrl, B "", I (-1), I 0, I 0, B "", I 0, I 0, B "", I (-1), I (-1)] Fails
            , ProbeCase "execCur > execution_count -> Fails" [nativeControlD ctrl, B "", I 3, I 0, I 0, B "", I 0, I 0, B "", I (-1), I (-1)] Fails
            , ProbeCase "completed_cpu < 0 -> Fails" [nativeControlD ctrl, B "", I 0, I (-1), I 0, B "", I 0, I 0, B "", I (-1), I (-1)] Fails
            , ProbeCase "completed_memory < 0 -> Fails" [nativeControlD ctrl, B "", I 0, I 0, I (-1), B "", I 0, I 0, B "", I (-1), I (-1)] Fails
            , ProbeCase "active_state_hash 31B -> Fails" [nativeControlD ctrl, B "", I 0, I 0, I 0, B (bs 31 0x44), I 0, I 0, B "", I (-1), I (-1)] Fails
            , ProbeCase "cpu_limit < 0 -> Fails" [nativeControlD ctrl, B "", I 0, I 0, I 0, B "", I (-1), I 0, B "", I (-1), I (-1)] Fails
            , ProbeCase "mem_limit < 0 -> Fails" [nativeControlD ctrl, B "", I 0, I 0, I 0, B "", I 0, I (-1), B "", I (-1), I (-1)] Fails
            , ProbeCase "program_script_hash 27B -> Fails" [nativeControlD ctrl, B "", I 0, I 0, I 0, B "", I 0, I 0, B (bs 27 0x55), I (-1), I (-1)] Fails
            , ProbeCase
                "cost: active CEK witness"
                [nativeControlD ctrl, B "\x80", I 1, I 500, I 200, B (h32 0x44), I 1_000_000, I 500_000, B (h28 0x55), I 2, I 3]
                (Returns (B (encodeCekWitnessModel ctrl "\x80" 1 500 200 (h32 0x44) 1_000_000 500_000 (h28 0x55) 2 3)))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.script_integrity_control_and_stage.mint"
            ( plam $ \args ->
                pscriptIntegrityControlAndStage (pbytes 0 args) $ \c stg ->
                  pconstrOf 0 [pnativeScriptsControlToData c, pforgetData (pdata stg)]
            )
            [ ProbeCase "stage 0 (2-element)" [B w0] (Returns (controlAndStageD ctrl 0))
            , ProbeCase "stage 2 (4-element)" [B w2] (Returns (controlAndStageD ctrl 2))
            , ProbeCase "stage 99" [B w99] (Returns (controlAndStageD ctrl 99))
            , ProbeCase "1-element list -> Fails" [B w1Elem] Fails
            , ProbeCase "invalid inner control -> Fails" [B ("\x82" <> defBytes "\xff" <> "\x00")] Fails
            , ProbeCase "cost: stage 2 control and stage" [B w2] (Returns (controlAndStageD ctrl 2))
            ]
        ]

-- 6. ScriptIntegrity verifiers (5 probes) -------------------------------------

scriptIntegrityTests :: Ledger -> TestTree
scriptIntegrityTests ledger =
  let fxNormal = mkTxFixture sourceKindNormal [(8, field [bs 40 0x81])] Nothing
      fxForced = mkTxFixture sourceKindForced [(8, field [bs 40 0x81])] Nothing
      ctxHash = hashValidationContext defaultCtxCbor

      mkState fx phase pc wr verdict rejHash =
        StateSpec
          { stTxId = fx.fxTxId
          , stTxComm = fx.fxTxComm
          , stCtxHash = ctxHash
          , stSourceKind = fx.fxSourceKind
          , stPriorRoot = h32 0xaa
          , stPhase = phase
          , stPc = pc
          , stWorkRoot = wr
          , stVerdict = verdict
          , stRejHash = rejHash
          }

      ctrlN = mkDefaultControl fxNormal
      ctrlF = mkDefaultControl fxForced

      -- Stage 0 -> Stage 1
      w0N = encodeScriptIntegrityW0 ctrlN
      w1N = encodeScriptIntegrityW1 ctrlN
      pre0N = stateD (mkState fxNormal phaseScriptIntegrity 10 (hashWorkWitness phaseScriptIntegrity 10 w0N) verdictPending noRejectionCodeHash)
      post1N = stateD (mkState fxNormal phaseScriptIntegrity 11 (hashWorkWitness phaseScriptIntegrity 11 w1N) verdictPending noRejectionCodeHash)
      w0F = encodeScriptIntegrityW0 ctrlF
      w1F = encodeScriptIntegrityW1 ctrlF
      pre0F = stateD (mkState fxForced phaseScriptIntegrity 10 (hashWorkWitness phaseScriptIntegrity 10 w0F) verdictPending noRejectionCodeHash)
      post1F = stateD (mkState fxForced phaseScriptIntegrity 11 (hashWorkWitness phaseScriptIntegrity 11 w1F) verdictPending noRejectionCodeHash)
      w0Indef = "\x9f" <> BS.drop 1 w0N <> "\xff"

      -- Stage 1 -> Stage 2
      w2N = encodeScriptIntegrityW2 ctrlN fxNormal.fxScriptIntegrityHash fxNormal.fxWitnessSetHash
      pre1N = stateD (mkState fxNormal phaseScriptIntegrity 11 (hashWorkWitness phaseScriptIntegrity 11 w1N) verdictPending noRejectionCodeHash)
      post2N = stateD (mkState fxNormal phaseScriptIntegrity 12 (hashWorkWitness phaseScriptIntegrity 12 w2N) verdictPending noRejectionCodeHash)
      w2F = encodeScriptIntegrityW2 ctrlF fxForced.fxScriptIntegrityHash fxForced.fxWitnessSetHash
      pre1F = stateD (mkState fxForced phaseScriptIntegrity 11 (hashWorkWitness phaseScriptIntegrity 11 w1F) verdictPending noRejectionCodeHash)
      post2F = stateD (mkState fxForced phaseScriptIntegrity 12 (hashWorkWitness phaseScriptIntegrity 12 w2F) verdictPending noRejectionCodeHash)
      w1Indef = "\x9f" <> BS.drop 1 w1N <> "\xff"

      -- Stage 2 -> Stage 3
      w3N = encodeScriptIntegrityW3 ctrlN fxNormal.fxScriptIntegrityHash fxNormal.fxRedeemerWitsHash
      pre2N = stateD (mkState fxNormal phaseScriptIntegrity 12 (hashWorkWitness phaseScriptIntegrity 12 w2N) verdictPending noRejectionCodeHash)
      post3N = stateD (mkState fxNormal phaseScriptIntegrity 13 (hashWorkWitness phaseScriptIntegrity 13 w3N) verdictPending noRejectionCodeHash)
      w2Indef = "\x9f" <> BS.drop 1 w2N <> "\xff"
      w2ShortSih = "\x84" <> defBytes (encodeNativeControlModel ctrlN) <> "\x02" <> defBytes (bs 31 0x01) <> defBytes fxNormal.fxWitnessSetHash
      w2ShortWsh = "\x84" <> defBytes (encodeNativeControlModel ctrlN) <> "\x02" <> defBytes fxNormal.fxScriptIntegrityHash <> defBytes (bs 31 0x02)
      w2BadWsh = encodeScriptIntegrityW2 ctrlN fxNormal.fxScriptIntegrityHash (h32 0xee)

      -- Stage 3 -> Cek (for each language_bitmap 0..3) & Stage 3 mismatch -> Terminal Rejected
      mkFinalizeMatch bmp =
        let c = ctrlN {ncLanguageBitmap = bmp}
            expHash = expectedScriptIntegrityHashModel fxNormal.fxRedeemerWitsHash bmp
            w3 = encodeScriptIntegrityW3 c expHash fxNormal.fxRedeemerWitsHash
            wCek = encodeCekWitnessModel c "" 0 0 0 "" 0 0 "" (-1) (-1)
            pre = stateD (mkState fxNormal phaseScriptIntegrity 13 (hashWorkWitness phaseScriptIntegrity 13 w3) verdictPending noRejectionCodeHash)
            post = stateD (mkState fxNormal phaseCek 14 (hashWorkWitness phaseCek 14 wCek) verdictPending noRejectionCodeHash)
         in (pre, w3, post)

      (pre3B0, w3B0, postCekB0) = mkFinalizeMatch 0
      (pre3B1, w3B1, postCekB1) = mkFinalizeMatch 1
      (pre3B2, w3B2, postCekB2) = mkFinalizeMatch 2
      (pre3B3, w3B3, postCekB3) = mkFinalizeMatch 3

      mismatchSih = h32 0xde
      w3Mismatch = encodeScriptIntegrityW3 ctrlN mismatchSih fxNormal.fxRedeemerWitsHash
      pre3Mismatch = stateD (mkState fxNormal phaseScriptIntegrity 13 (hashWorkWitness phaseScriptIntegrity 13 w3Mismatch) verdictPending noRejectionCodeHash)
      rejReason = Constr reasonScriptIntegrityHashMismatch []
      rejWitness = "\x84\x02" <> serialiseDataBS rejReason <> defBytes (h32 0xaa) <> "\x41\x80"
      postRejExact =
        stateD
          ( mkState
              fxNormal
              phaseTerminal
              14
              (hashWorkWitness phaseTerminal 14 rejWitness)
              verdictRejected
              (hashRejectionCode rejReason)
          )
      postRejWrongReason =
        stateD
          ( mkState
              fxNormal
              phaseTerminal
              14
              (hashWorkWitness phaseTerminal 14 ("\x84\x02" <> serialiseDataBS (Constr 0 []) <> defBytes (h32 0xaa) <> "\x41\x80"))
              verdictRejected
              (hashRejectionCode (Constr 0 []))
          )
      w3Indef = "\x9f" <> BS.drop 1 w3B1 <> "\xff"
      ctrlBadBmp = ctrlN {ncLanguageBitmap = 4}
      w3BadBmp = encodeScriptIntegrityW3 ctrlBadBmp fxNormal.fxScriptIntegrityHash fxNormal.fxRedeemerWitsHash
      w3BadBmpWrongStage = "\x84" <> defBytes (encodeNativeControlModel ctrlBadBmp) <> "\x02" <> defBytes fxNormal.fxScriptIntegrityHash <> defBytes fxNormal.fxRedeemerWitsHash

      wStage4 = "\x82" <> defBytes (encodeNativeControlModel ctrlN) <> "\x04"
      wStageNeg = "\x82" <> defBytes (encodeNativeControlModel ctrlN) <> cborInt (-1)
   in testGroup
        "validation_machine/script_integrity"
        [ probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity_authentication.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrityAuthentication # pat 0 args # pat 1 args # pat 2 args))
            [ ProbeCase "normal tx stage 0 -> stage 1" [pre0N, transitionD w0N post1N, noAuxD] (Returns (boolD True))
            , ProbeCase "forced tx stage 0 -> stage 1" [pre0F, transitionD w0F post1F, noAuxD] (Returns (boolD True))
            , ProbeCase "non-NoAux -> False" [pre0N, transitionD w0N post1N, otherAuxD] (Returns (boolD False))
            , ProbeCase "wrong stage 1 -> False" [pre0N, transitionD w1N post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "cursor /= count -> False" [pre0N, transitionD (encodeScriptIntegrityW0 ctrlN {ncExecutionCursor = 1}) post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "malformed resolved context -> False" [pre0N, transitionD (encodeScriptIntegrityW0 ctrlN {ncSpendInputCount = 3}) post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "wrong tx commitment -> False" [stateD (mkState fxNormal phaseScriptIntegrity 10 (hashWorkWitness phaseScriptIntegrity 10 w0N) verdictPending noRejectionCodeHash) {stTxComm = h32 0xee}, transitionD w0N post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "wrong ctx hash -> False" [stateD (mkState fxNormal phaseScriptIntegrity 10 (hashWorkWitness phaseScriptIntegrity 10 w0N) verdictPending noRejectionCodeHash) {stCtxHash = h32 0xee}, transitionD w0N post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "non-canonical indefinite witness -> False" [pre0N, transitionD w0Indef post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "wrong post phase -> False" [pre0N, transitionD w0N (stateD (mkState fxNormal phaseCek 11 (hashWorkWitness phaseScriptIntegrity 11 w1N) verdictPending noRejectionCodeHash)), noAuxD] (Returns (boolD False))
            , ProbeCase "wrong post work_root -> False" [pre0N, transitionD w0N post2N, noAuxD] (Returns (boolD False))
            , ProbeCase "cost: normal stage 0" [pre0N, transitionD w0N post1N, noAuxD] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity_compact.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrityCompact # pat 0 args # pat 1 args # pat 2 args))
            [ ProbeCase "normal tx stage 1 -> stage 2" [pre1N, transitionD w1N post2N, noAuxD] (Returns (boolD True))
            , ProbeCase "forced tx stage 1 -> stage 2" [pre1F, transitionD w1F post2F, noAuxD] (Returns (boolD True))
            , ProbeCase "wrong tx_id -> Fails" [stateD (mkState fxNormal phaseScriptIntegrity 11 (hashWorkWitness phaseScriptIntegrity 11 w1N) verdictPending noRejectionCodeHash) {stTxId = h32 0xee}, transitionD w1N post2N, noAuxD] Fails
            , ProbeCase "wrong tx_id + wrong stage 0 -> Fails" [stateD (mkState fxNormal phaseScriptIntegrity 11 (hashWorkWitness phaseScriptIntegrity 11 w0N) verdictPending noRejectionCodeHash) {stTxId = h32 0xee}, transitionD w0N post2N, noAuxD] Fails
            , ProbeCase "non-NoAux -> False" [pre1N, transitionD w1N post2N, otherAuxD] (Returns (boolD False))
            , ProbeCase "wrong stage 0 -> False" [pre1N, transitionD w0N post2N, noAuxD] (Returns (boolD False))
            , ProbeCase "non-canonical indefinite witness -> False" [pre1N, transitionD w1Indef post2N, noAuxD] (Returns (boolD False))
            , ProbeCase "wrong post phase -> False" [pre1N, transitionD w1N (stateD (mkState fxNormal phaseCek 12 (hashWorkWitness phaseScriptIntegrity 12 w2N) verdictPending noRejectionCodeHash)), noAuxD] (Returns (boolD False))
            , ProbeCase "wrong post work_root -> False" [pre1N, transitionD w1N post3N, noAuxD] (Returns (boolD False))
            , ProbeCase "cost: normal stage 1" [pre1N, transitionD w1N post2N, noAuxD] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity_witness_set.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrityWitnessSet # pat 0 args # pat 1 args # pat 2 args))
            [ ProbeCase "valid stage 2 -> stage 3" [pre2N, transitionD w2N post3N, noAuxD] (Returns (boolD True))
            , ProbeCase "non-NoAux -> False" [pre2N, transitionD w2N post3N, otherAuxD] (Returns (boolD False))
            , ProbeCase "wrong stage 1 -> False" [pre2N, transitionD ("\x84" <> defBytes (encodeNativeControlModel ctrlN) <> "\x01" <> defBytes fxNormal.fxScriptIntegrityHash <> defBytes fxNormal.fxWitnessSetHash) post3N, noAuxD] (Returns (boolD False))
            , ProbeCase "bad witness_set CBOR + wrong stage 1 -> False" [pre2N, transitionD ("\x84" <> defBytes (encodeNativeControlModel ctrlN {ncWitnessSetCbor = "\xff"}) <> "\x01" <> defBytes fxNormal.fxScriptIntegrityHash <> defBytes fxNormal.fxWitnessSetHash) post3N, noAuxD] (Returns (boolD False))
            , ProbeCase "short 31B sih -> False" [pre2N, transitionD w2ShortSih post3N, noAuxD] (Returns (boolD False))
            , ProbeCase "short 31B wsh -> False" [pre2N, transitionD w2ShortWsh post3N, noAuxD] (Returns (boolD False))
            , ProbeCase "mismatched witness_set_hash -> False" [pre2N, transitionD w2BadWsh post3N, noAuxD] (Returns (boolD False))
            , ProbeCase "non-canonical indefinite witness -> False" [pre2N, transitionD w2Indef post3N, noAuxD] (Returns (boolD False))
            , ProbeCase "wrong post phase -> False" [pre2N, transitionD w2N (stateD (mkState fxNormal phaseCek 13 (hashWorkWitness phaseScriptIntegrity 13 w3N) verdictPending noRejectionCodeHash)), noAuxD] (Returns (boolD False))
            , ProbeCase "wrong post work_root -> False" [pre2N, transitionD w2N post2N, noAuxD] (Returns (boolD False))
            , ProbeCase "2-element witness -> Fails" [pre2N, transitionD w1N post3N, noAuxD] Fails
            , ProbeCase "cost: stage 2 witness set" [pre2N, transitionD w2N post3N, noAuxD] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity_finalize.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrityFinalize # pat 0 args # pat 1 args # pat 2 args))
            [ ProbeCase "bitmap 0 (none) match -> Cek" [pre3B0, transitionD w3B0 postCekB0, noAuxD] (Returns (boolD True))
            , ProbeCase "bitmap 1 (PlutusV3) match -> Cek" [pre3B1, transitionD w3B1 postCekB1, noAuxD] (Returns (boolD True))
            , ProbeCase "bitmap 2 (MidgardV1) match -> Cek" [pre3B2, transitionD w3B2 postCekB2, noAuxD] (Returns (boolD True))
            , ProbeCase "bitmap 3 (both) match -> Cek" [pre3B3, transitionD w3B3 postCekB3, noAuxD] (Returns (boolD True))
            , ProbeCase "hash mismatch -> Terminal Rejected(39)" [pre3Mismatch, transitionD w3Mismatch postRejExact, noAuxD] (Returns (boolD True))
            , ProbeCase "hash mismatch claiming Cek -> False" [pre3Mismatch, transitionD w3Mismatch postCekB1, noAuxD] (Returns (boolD False))
            , ProbeCase "hash mismatch wrong rejection reason -> False" [pre3Mismatch, transitionD w3Mismatch postRejWrongReason, noAuxD] (Returns (boolD False))
            , ProbeCase "hash match claiming rejection -> False" [pre3B1, transitionD w3B1 postRejExact, noAuxD] (Returns (boolD False))
            , ProbeCase "non-NoAux -> False" [pre3B1, transitionD w3B1 postCekB1, otherAuxD] (Returns (boolD False))
            , ProbeCase "non-canonical indefinite witness -> False" [pre3B1, transitionD w3Indef postCekB1, noAuxD] (Returns (boolD False))
            , ProbeCase "invalid language_bitmap 4 -> Fails" [pre3B1, transitionD w3BadBmp postCekB1, noAuxD] Fails
            , ProbeCase "invalid language_bitmap 4 with wrong stage 2 -> False" [pre3B1, transitionD w3BadBmpWrongStage postCekB1, noAuxD] (Returns (boolD False))
            , ProbeCase "cost: bitmap 3 match -> Cek" [pre3B3, transitionD w3B3 postCekB3, noAuxD] (Returns (boolD True))
            , ProbeCase "cost: hash mismatch -> Reject" [pre3Mismatch, transitionD w3Mismatch postRejExact, noAuxD] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrity # pat 0 args # pat 1 args # pat 2 args))
            [ ProbeCase "dispatch stage 0 -> True" [pre0N, transitionD w0N post1N, noAuxD] (Returns (boolD True))
            , ProbeCase "dispatch stage 1 -> True" [pre1N, transitionD w1N post2N, noAuxD] (Returns (boolD True))
            , ProbeCase "dispatch stage 2 -> True" [pre2N, transitionD w2N post3N, noAuxD] (Returns (boolD True))
            , ProbeCase "dispatch stage 3 match -> True" [pre3B1, transitionD w3B1 postCekB1, noAuxD] (Returns (boolD True))
            , ProbeCase "dispatch stage 3 mismatch -> True" [pre3Mismatch, transitionD w3Mismatch postRejExact, noAuxD] (Returns (boolD True))
            , ProbeCase "unknown stage 4 -> False" [pre0N, transitionD wStage4 post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "unknown stage -1 -> False" [pre0N, transitionD wStageNeg post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "stage 0 wrong commitment -> False" [stateD (mkState fxNormal phaseScriptIntegrity 10 (hashWorkWitness phaseScriptIntegrity 10 w0N) verdictPending noRejectionCodeHash) {stTxComm = h32 0xee}, transitionD w0N post1N, noAuxD] (Returns (boolD False))
            , ProbeCase "cost: dispatch stage 0" [pre0N, transitionD w0N post1N, noAuxD] (Returns (boolD True))
            , ProbeCase "cost: dispatch stage 3 match" [pre3B1, transitionD w3B1 postCekB1, noAuxD] (Returns (boolD True))
            ]
        ]

-- 7. One-step semantic entries (5 probes) -------------------------------------

oneStepTests :: Ledger -> TestTree
oneStepTests ledger =
  let f0 = field ["\x82\x58\x20" <> h32 0x01 <> "\x19\x00\x00", "\x82\x58\x20" <> h32 0x02 <> "\x19\x00\x05"]
      f8 = field [bs 40 0x81]
      fx = mkTxFixture sourceKindNormal [(0, f0), (8, f8)] Nothing
      ctxHash = hashValidationContext defaultCtxCbor

      mkState phase pc wr verdict rejHash =
        StateSpec
          { stTxId = fx.fxTxId
          , stTxComm = fx.fxTxComm
          , stCtxHash = ctxHash
          , stSourceKind = fx.fxSourceKind
          , stPriorRoot = h32 0xaa
          , stPhase = phase
          , stPc = pc
          , stWorkRoot = wr
          , stVerdict = verdict
          , stRejHash = rejHash
          }

      -- CanonicalDecode one-step fixtures
      wCdEmpty5 = encodeFieldScanW fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 5 0 0 (-1) 0
      wCdField6 = encodeFieldScanW fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 6 0 0 (-1) 0
      preCdEmpty = stateD (mkState phaseCanonicalDecode 5 (hashWorkWitness phaseCanonicalDecode 5 wCdEmpty5) verdictPending noRejectionCodeHash)
      postCdEmpty = stateD (mkState phaseCanonicalDecode 6 (hashWorkWitness phaseCanonicalDecode 6 wCdField6) verdictPending noRejectionCodeHash)

      wCdF0I0 = encodeFieldScanW fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 0 0 0 (-1) 0
      wCdF0I1 = encodeFieldScanW fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 0 1 0 2 41
      preCdItem = stateD (mkState phaseCanonicalDecode 0 (hashWorkWitness phaseCanonicalDecode 0 wCdF0I0) verdictPending noRejectionCodeHash)
      postCdItem = stateD (mkState phaseCanonicalDecode 1 (hashWorkWitness phaseCanonicalDecode 1 wCdF0I1) verdictPending noRejectionCodeHash)

      -- ScriptIntegrity one-step fixtures
      ctrl = mkDefaultControl fx
      w0 = encodeScriptIntegrityW0 ctrl
      w1 = encodeScriptIntegrityW1 ctrl
      w2 = encodeScriptIntegrityW2 ctrl fx.fxScriptIntegrityHash fx.fxWitnessSetHash
      w3 = encodeScriptIntegrityW3 ctrl fx.fxScriptIntegrityHash fx.fxRedeemerWitsHash
      wCek = encodeCekWitnessModel ctrl "" 0 0 0 "" 0 0 "" (-1) (-1)

      pre0 = stateD (mkState phaseScriptIntegrity 20 (hashWorkWitness phaseScriptIntegrity 20 w0) verdictPending noRejectionCodeHash)
      post1 = stateD (mkState phaseScriptIntegrity 21 (hashWorkWitness phaseScriptIntegrity 21 w1) verdictPending noRejectionCodeHash)
      pre1 = post1
      post2 = stateD (mkState phaseScriptIntegrity 22 (hashWorkWitness phaseScriptIntegrity 22 w2) verdictPending noRejectionCodeHash)
      pre2 = post2
      post3 = stateD (mkState phaseScriptIntegrity 23 (hashWorkWitness phaseScriptIntegrity 23 w3) verdictPending noRejectionCodeHash)
      pre3 = post3
      postCek = stateD (mkState phaseCek 24 (hashWorkWitness phaseCek 24 wCek) verdictPending noRejectionCodeHash)

      w3Mismatch = encodeScriptIntegrityW3 ctrl (h32 0xde) fx.fxRedeemerWitsHash
      pre3Mis = stateD (mkState phaseScriptIntegrity 23 (hashWorkWitness phaseScriptIntegrity 23 w3Mismatch) verdictPending noRejectionCodeHash)
      rejReason = Constr reasonScriptIntegrityHashMismatch []
      rejWitness = "\x84\x02" <> serialiseDataBS rejReason <> defBytes (h32 0xaa) <> "\x41\x80"
      postRej =
        stateD
          ( mkState
              phaseTerminal
              24
              (hashWorkWitness phaseTerminal 24 rejWitness)
              verdictRejected
              (hashRejectionCode rejReason)
          )

      doorPort f = plam $ \args refs -> f (MachineFieldDoor refs) args
   in testGroup
        "validation_machine/one_step (K086 slice)"
        [ probeRefs
            ledger
            "vm_script_integrity_v1.verify_canonical_decode_one_step_v1.mint"
            ( doorPort $ \mkDoor args ->
                pbool (pverifyCanonicalDecodeOneStepV1 (mkDoor (pbytes 2 args)) (pat 0 args) (pat 1 args))
            )
            [ RefCase "empty field 5 -> field 6 -> True" [preCdEmpty, evidenceD (transitionD wCdEmpty5 postCdEmpty) noAuxD, B fpH] [] (Returns (boolD True))
            , RefCase "field 0 item 0 -> item 1 -> True" [preCdItem, evidenceD (transitionD wCdF0I0 postCdItem) (fieldItemAuxD (inlineC f0.fBytes)), B fpH] [] (Returns (boolD True))
            , RefCase "wrong pre phase -> False" [stateD (mkState phaseScriptIntegrity 5 (hashWorkWitness phaseScriptIntegrity 5 wCdEmpty5) verdictPending noRejectionCodeHash), evidenceD (transitionD wCdEmpty5 postCdEmpty) noAuxD, B fpH] [] (Returns (boolD False))
            , RefCase "bad structural pre.work_root -> False" [stateD (mkState phaseCanonicalDecode 5 (h32 0xee) verdictPending noRejectionCodeHash), evidenceD (transitionD wCdEmpty5 postCdEmpty) noAuxD, B fpH] [] (Returns (boolD False))
            , RefCase "bad structural post.pc -> False" [preCdEmpty, evidenceD (transitionD wCdEmpty5 (stateD (mkState phaseCanonicalDecode 7 (hashWorkWitness phaseCanonicalDecode 6 wCdField6) verdictPending noRejectionCodeHash))) noAuxD, B fpH] [] (Returns (boolD False))
            , RefCase "bad semantic post.work_root -> False" [preCdEmpty, evidenceD (transitionD wCdEmpty5 (stateD (mkState phaseCanonicalDecode 6 (h32 0xee) verdictPending noRejectionCodeHash))) noAuxD, B fpH] [] (Returns (boolD False))
            , RefCase "cost: field 0 item 0 one-step" [preCdItem, evidenceD (transitionD wCdF0I0 postCdItem) (fieldItemAuxD (inlineC f0.fBytes)), B fpH] [] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity_authentication_semantics_v1.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrityAuthenticationSemanticsV1 # pat 0 args # pat 1 args))
            [ ProbeCase "valid stage 0 one-step -> True" [pre0, transitionD w0 post1] (Returns (boolD True))
            , ProbeCase "wrong pre phase -> False" [stateD (mkState phaseCanonicalDecode 20 (hashWorkWitness phaseCanonicalDecode 20 w0) verdictPending noRejectionCodeHash), transitionD w0 post1] (Returns (boolD False))
            , ProbeCase "bad pre.work_root -> False" [stateD (mkState phaseScriptIntegrity 20 (h32 0xee) verdictPending noRejectionCodeHash), transitionD w0 post1] (Returns (boolD False))
            , ProbeCase "wrong post.pc -> False" [pre0, transitionD w0 (stateD (mkState phaseScriptIntegrity 22 (hashWorkWitness phaseScriptIntegrity 21 w1) verdictPending noRejectionCodeHash))] (Returns (boolD False))
            , ProbeCase "wrong stage 1 -> False" [stateD (mkState phaseScriptIntegrity 20 (hashWorkWitness phaseScriptIntegrity 20 w1) verdictPending noRejectionCodeHash), transitionD w1 post1] (Returns (boolD False))
            , ProbeCase "cost: stage 0 semantics" [pre0, transitionD w0 post1] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity_compact_semantics_v1.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrityCompactSemanticsV1 # pat 0 args # pat 1 args))
            [ ProbeCase "valid stage 1 one-step -> True" [pre1, transitionD w1 post2] (Returns (boolD True))
            , ProbeCase "wrong pre phase -> False" [stateD (mkState phaseCanonicalDecode 21 (hashWorkWitness phaseCanonicalDecode 21 w1) verdictPending noRejectionCodeHash), transitionD w1 post2] (Returns (boolD False))
            , ProbeCase "bad pre.work_root -> False" [stateD (mkState phaseScriptIntegrity 21 (h32 0xee) verdictPending noRejectionCodeHash), transitionD w1 post2] (Returns (boolD False))
            , ProbeCase "wrong stage 0 -> False" [stateD (mkState phaseScriptIntegrity 21 (hashWorkWitness phaseScriptIntegrity 21 w0) verdictPending noRejectionCodeHash), transitionD w0 post2] (Returns (boolD False))
            , ProbeCase "cost: stage 1 semantics" [pre1, transitionD w1 post2] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity_witness_set_semantics_v1.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrityWitnessSetSemanticsV1 # pat 0 args # pat 1 args))
            [ ProbeCase "valid stage 2 one-step -> True" [pre2, transitionD w2 post3] (Returns (boolD True))
            , ProbeCase "wrong pre phase -> False" [stateD (mkState phaseCanonicalDecode 22 (hashWorkWitness phaseCanonicalDecode 22 w2) verdictPending noRejectionCodeHash), transitionD w2 post3] (Returns (boolD False))
            , ProbeCase "bad pre.work_root -> False" [stateD (mkState phaseScriptIntegrity 22 (h32 0xee) verdictPending noRejectionCodeHash), transitionD w2 post3] (Returns (boolD False))
            , ProbeCase "bad witness_set_hash -> False" [stateD (mkState phaseScriptIntegrity 22 (hashWorkWitness phaseScriptIntegrity 22 (encodeScriptIntegrityW2 ctrl fx.fxScriptIntegrityHash (h32 0xee))) verdictPending noRejectionCodeHash), transitionD (encodeScriptIntegrityW2 ctrl fx.fxScriptIntegrityHash (h32 0xee)) post3] (Returns (boolD False))
            , ProbeCase "cost: stage 2 semantics" [pre2, transitionD w2 post3] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_script_integrity_v1.verify_script_integrity_finalize_semantics_v1.mint"
            (plam $ \args -> pbool (pverifyScriptIntegrityFinalizeSemanticsV1 # pat 0 args # pat 1 args))
            [ ProbeCase "valid stage 3 match -> Cek -> True" [pre3, transitionD w3 postCek] (Returns (boolD True))
            , ProbeCase "valid stage 3 mismatch -> Terminal Rejected(39) -> True" [pre3Mis, transitionD w3Mismatch postRej] (Returns (boolD True))
            , ProbeCase "wrong pre phase -> False" [stateD (mkState phaseCanonicalDecode 23 (hashWorkWitness phaseCanonicalDecode 23 w3) verdictPending noRejectionCodeHash), transitionD w3 postCek] (Returns (boolD False))
            , ProbeCase "bad pre.work_root -> False" [stateD (mkState phaseScriptIntegrity 23 (h32 0xee) verdictPending noRejectionCodeHash), transitionD w3 postCek] (Returns (boolD False))
            , ProbeCase "mismatch claiming Cek -> False" [pre3Mis, transitionD w3Mismatch postCek] (Returns (boolD False))
            , ProbeCase "cost: stage 3 match semantics" [pre3, transitionD w3 postCek] (Returns (boolD True))
            , ProbeCase "cost: stage 3 mismatch semantics" [pre3Mis, transitionD w3Mismatch postRej] (Returns (boolD True))
            ]
        ]
