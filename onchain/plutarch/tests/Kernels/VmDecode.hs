{-# LANGUAGE OverloadedStrings #-}

{- | Kernel probe test suite for @K085-vm-decode@:

* "Midgard.FaultProof.ValidationMachine.FieldDoor" (100% of
  @validation-machine-field-door-v1.ak@ + K085 field-slot helpers of
  @validation-machine/shared.ak@) against @vm_field_door_v1.ak@ (14 probes);
* "Midgard.FaultProof.ValidationMachine.CanonicalDecodeStaging" (100% of
  @canonical-decode-item-staging-v1.ak@) and
  "Midgard.FaultProof.ValidationMachine.CanonicalDecode" (K085 slice of
  @validation-machine/witness.ak@ + remaining 393 live lines completing 100% of
  @validation-machine/canonical-decode.ak@) against @vm_canonical_decode_v1.ak@
  (19 probes).
-}
module Kernels.VmDecode (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Kernels.NativeTxSupport (
  Source (..),
  boolD,
  bs,
  chunkedRefs,
  commitmentOf,
  fpH,
  inlineC,
  pbool,
  pbytes,
  pbytesD,
  pint,
  pverifiedOf,
  pviewOf,
  rawC,
  rawIn,
  verifiedD,
  witnessD,
  witnessHash,
  zero32,
 )
import Kernels.VmDecodeModel
import Midgard.FaultProof.ValidationMachine.CanonicalDecode (
  CanonicalDecodeControl (..),
  pbindCanonicalDecodeItemSourceV1,
  pcanonicalDecodeControlFromWitness,
  pcanonicalDecodeControlIsBound,
  pcanonicalItemOrderIsValid,
  pobserveCanonicalDecodeItemRoutedV1,
  pobserveCanonicalDecodeItemV1,
  pverifyCanonicalDecode,
  pverifyCanonicalDecodeEmptySemanticsV1,
  pverifyCanonicalDecodeItemFromSourceV1,
  pverifyCanonicalDecodeItemObservationV1,
  pverifyCanonicalDecodeItemSuccessorV1,
  reasonFieldItemWidthIllegal,
  reasonFieldPreimageLengthMismatch,
 )
import Midgard.FaultProof.ValidationMachine.CanonicalDecodeStaging (
  pauthenticate,
  pauthenticatedIsWellFormed,
  pobserve,
  pobservedIsWellFormed,
  pprepare,
  ppreparedIsWellFormed,
  pverify,
  pverifiedIsWellFormed,
 )
import Midgard.FaultProof.ValidationMachine.FieldDoor (
  MachineFieldDoor (..),
  MachineFieldItem (..),
  pcanonicalArgumentHeaderSize,
  pmachineFieldCount,
  pmachineFieldItemBytes,
  pmachineFieldItemChunk,
  pmachineFieldItemCommitment,
  pmachineFieldItemCount,
  pmachineFieldItemLength,
  pmachineFixedFieldItemBytes,
  pmachineFixedFieldItemCount,
  popenMachineCertifiedFieldItem,
  popenMachineCertifiedFieldPayloadByCommitment,
  popenMachineFieldItem,
  popenMachineFixedFieldItem,
  popenMachineFixedFieldTailItem,
  popenMachineVariableFieldItem,
  popenMachineVariableFieldItemByCommitment,
  ptransactionFieldCommitment,
  ptransactionFieldItemEncodedLength,
  ptransactionFieldPreimageLength,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseCanonicalDecode,
  phaseCompactBinding,
  phaseStaticLedgerRules,
  phaseTerminal,
  sourceKindForced,
  sourceKindNormal,
  verdictPending,
  verdictRejected,
 )
import Midgard.Lib.Data (pat, pconstrFields, pconstrOf, pfieldsN)
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
 )
import Midgard.Lib.NativeTx.Compact.Source (NativeTxFieldPreimageLengthsV1 (..))
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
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

psummarizeItem :: MachineFieldItem s -> Term s PData
psummarizeItem item =
  pconstrOf
    0
    [ pforgetData (pdata (pmachineFieldItemCount item))
    , pforgetData (pdata (pmachineFieldItemLength item))
    , pbytesD (pmachineFieldItemBytes item)
    , pforgetData (pdata item.mfiFieldIndex)
    , pforgetData (pdata item.mfiItemIndex)
    ]

psummarizeFixed :: MachineFieldItem s -> Term s PData
psummarizeFixed item =
  pconstrOf
    0
    [ pforgetData (pdata (pmachineFixedFieldItemCount item))
    , pforgetData (pdata (pmachineFieldItemLength item))
    , pbytesD (pmachineFixedFieldItemBytes item)
    , pforgetData (pdata item.mfiItemIndex)
    ]

pcontrolToData :: CanonicalDecodeControl s -> Term s PData
pcontrolToData c =
  pconstrOf
    0
    [ pbytesD c.cdcCompactCbor
    , pbytesD c.cdcWitnessSetCompactCbor
    , pbytesD c.cdcFieldPreimageLengthsCbor
    , pbytesD c.cdcContextCbor
    , pforgetData (pdata c.cdcFieldIndex)
    , pforgetData (pdata c.cdcItemIndex)
    , pforgetData (pdata c.cdcChunkIndex)
    , pforgetData (pdata c.cdcItemCount)
    , pforgetData (pdata c.cdcEncodedLength)
    ]

pcontrolFromData :: Term s PData -> (CanonicalDecodeControl s -> Term s r) -> Term s r
pcontrolFromData d k =
  pfieldsN 9 (pconstrFields d) $ \case
    [compactD, wsD, lengthsD, ctxD, fIdxD, iIdxD, cIdxD, cntD, encLenD] -> \_ ->
      k
        CanonicalDecodeControl
          { cdcCompactCbor = pasByteStr # compactD
          , cdcWitnessSetCompactCbor = pasByteStr # wsD
          , cdcFieldPreimageLengthsCbor = pasByteStr # lengthsD
          , cdcContextCbor = pasByteStr # ctxD
          , cdcFieldIndex = pasInt # fIdxD
          , cdcItemIndex = pasInt # iIdxD
          , cdcChunkIndex = pasInt # cIdxD
          , cdcItemCount = pasInt # cntD
          , cdcEncodedLength = pasInt # encLenD
          }
    _ -> \_ -> error "pfieldsN 9 binds nine fields"

plengthsFromData :: Term s PData -> NativeTxFieldPreimageLengthsV1 s
plengthsFromData d =
  let fs = pconstrFields d
   in NativeTxFieldPreimageLengthsV1
        { spendInputs = pint 0 fs
        , referenceInputs = pint 1 fs
        , outputs = pint 2 fs
        , requiredObservers = pint 3 fs
        , requiredSigners = pint 4 fs
        , mint = pint 5 fs
        , addressWitnesses = pint 6 fs
        , scriptWitnesses = pint 7 fs
        , redeemers = pint 8 fs
        }

pcompactFromData :: Term s PData -> TxCompactView s
pcompactFromData d =
  let fs = pconstrFields d
      b = pconstrFields (pat 0 fs)
   in TxCompactView
        { body =
            NativeTxBodyCompact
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
        , witnessSetHash = pbytes 1 fs
        , validityCode = pcon PNothing
        }

pwitnessCompactFromData :: Term s PData -> NativeTxWitnessSetCompact s
pwitnessCompactFromData d =
  let fs = pconstrFields d
   in NativeTxWitnessSetCompact
        { addrTxWitsHash = pbytes 0 fs
        , scriptTxWitsHash = pbytes 1 fs
        , redeemerTxWitsHash = pbytes 2 fs
        }

pmachineItemFromData :: Term s PData -> (MachineFieldItem s -> Term s r) -> Term s r
pmachineItemFromData d k =
  pfieldsN 5 (pconstrFields d) $ \case
    [viewD, fiD, iiD, offD, lenD] -> \_ ->
      pviewOf viewD $ \view ->
        k
          MachineFieldItem
            { mfiView = view
            , mfiFieldIndex = pasInt # fiD
            , mfiItemIndex = pasInt # iiD
            , mfiItemOffset = pasInt # offD
            , mfiItemLength = pasInt # lenD
            }
    _ -> \_ -> error "pfieldsN 5 binds five fields"

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K085 validation-machine field-door and canonical-decode kernels"
    [ fieldSlotSharedTests ledger
    , fieldDoorTests ledger
    , stagingTests ledger
    , witnessControlTests ledger
    , canonicalDecodeTests ledger
    ]

-- 1. Field-slot shared helpers (4 probes) -------------------------------------

fieldSlotSharedTests :: Ledger -> TestTree
fieldSlotSharedTests ledger =
  let lengthsVals = [121, 81, 338, 61, 31, 1, 34, 310, 43] :: [Integer]
      -- In NativeTxFieldPreimageLengthsV1 record: index 6 = addr (310), index 7 = script (34)
      lengthsD =
        Constr 0 (I <$> [121, 81, 338, 61, 31, 1, 310, 34, 43])
      hashes = [h32 (fromIntegral (0x10 + i)) | i <- [0 .. 8 :: Int]]
      compactD =
        Constr
          0
          [ Constr
              0
              [ B (hashes !! 0)
              , B (hashes !! 1)
              , B (hashes !! 2)
              , I 200_000
              , I (-1)
              , I (-1)
              , B (hashes !! 3)
              , B (hashes !! 4)
              , B (hashes !! 5)
              , B zero32
              , B zero32
              , I 1
              ]
          , B zero32
          , Constr 0 [I 1]
          ]
      -- NativeTxWitnessSetCompact: [addr (field 7), script (field 6), redeemers (field 8)]
      wsD = Constr 0 [B (hashes !! 7), B (hashes !! 6), B (hashes !! 8)]
   in testGroup
        "validation_machine/shared field-slot helpers"
        [ probe
            ledger
            "vm_field_door_v1.canonical_argument_header_size.mint"
            (plam $ \args -> pforgetData (pdata (pcanonicalArgumentHeaderSize # pint 0 args)))
            ( [ ProbeCase ("boundary " <> show v) [I v] (Returns (I (canonicalArgHeaderSize v)))
              | v <- [0, 1, 23, 24, 255, 256, 65_535, 65_536, 4_294_967_295, 4_294_967_296, 10_000_000_000]
              ]
                <> [ ProbeCase "negative -1 fails" [I (-1)] Fails
                   , ProbeCase "cost: 2-byte boundary 256" [I 256] (Returns (I 3))
                   ]
            )
        , probe
            ledger
            "vm_field_door_v1.transaction_field_preimage_length.mint"
            (plam $ \args -> pforgetData (pdata (ptransactionFieldPreimageLength (plengthsFromData (pat 0 args)) (pint 1 args))))
            ( [ ProbeCase ("field " <> show fi) [lengthsD, I fi] (Returns (I (lengthsVals !! fromInteger fi)))
              | fi <- [0 .. 8]
              ]
                <> [ ProbeCase "field -1 fails" [lengthsD, I (-1)] Fails
                   , ProbeCase "field 9 fails" [lengthsD, I 9] Fails
                   , ProbeCase "cost: field 7 (address witnesses)" [lengthsD, I 7] (Returns (I 310))
                   ]
            )
        , probe
            ledger
            "vm_field_door_v1.transaction_field_commitment.mint"
            (plam $ \args -> pbytesD (ptransactionFieldCommitment (pcompactFromData (pat 0 args)) (pwitnessCompactFromData (pat 1 args)) (pint 2 args)))
            ( [ ProbeCase ("field " <> show fi) [compactD, wsD, I fi] (Returns (B (hashes !! fromInteger fi)))
              | fi <- [0 .. 8]
              ]
                <> [ ProbeCase "field -1 fails" [compactD, wsD, I (-1)] Fails
                   , ProbeCase "field 9 fails" [compactD, wsD, I 9] Fails
                   , ProbeCase "cost: field 6 (script witnesses)" [compactD, wsD, I 6] (Returns (B (hashes !! 6)))
                   ]
            )
        , probe
            ledger
            "vm_field_door_v1.transaction_field_item_encoded_length.mint"
            ( plam $ \args ->
                pmatch (ptransactionFieldItemEncodedLength # pint 0 args # pint 1 args) $ \case
                  PJust n -> pconstrOf 0 [pforgetData (pdata n)]
                  PNothing -> pconstrOf 1 []
            )
            [ ProbeCase "field 0 len 38 -> Some 40" [I 0, I 38] (Returns (optionD (Just (I 40))))
            , ProbeCase "field 2 len 0 -> Some 1" [I 2, I 0] (Returns (optionD (Just (I 1))))
            , ProbeCase "field 2 len 16384 (exact cap) -> Some 16387" [I 2, I 16_384] (Returns (optionD (Just (I 16_387))))
            , ProbeCase "field 2 len 16385 (over cap) -> None" [I 2, I 16_385] (Returns (optionD Nothing))
            , ProbeCase "field 5 len 0 (empty mint) -> None" [I 5, I 0] (Returns (optionD Nothing))
            , ProbeCase "field 5 len 1 -> Some 2" [I 5, I 1] (Returns (optionD (Just (I 2))))
            , ProbeCase "field 6 len 0 (empty script allowed) -> Some 1" [I 6, I 0] (Returns (optionD (Just (I 1))))
            , ProbeCase "field 7 len 101 -> Some 103" [I 7, I 101] (Returns (optionD (Just (I 103))))
            , ProbeCase "field 8 len 300 -> Some 303" [I 8, I 300] (Returns (optionD (Just (I 303))))
            , ProbeCase "negative len -1 fails" [I 0, I (-1)] Fails
            , ProbeCase "cost: field 2 at cap 16384" [I 2, I 16_384] (Returns (optionD (Just (I 16_387))))
            ]
        ]

-- 2. Machine field door (10 probes) -------------------------------------------

fieldDoorTests :: Ledger -> TestTree
fieldDoorTests ledger =
  let fxSmall = mkTxFixture sourceKindNormal [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, f8)] Nothing
      fxBig = mkTxFixture sourceKindNormal [(2, f2BigChunked), (6, f6LargeTier3)] Nothing
      fxMany = mkTxFixture sourceKindNormal [(2, f2Many)] Nothing
      fxBad = mkTxFixture sourceKindNormal [(2, f2Trailing)] Nothing
      sSmall = fxSmall.fxSource
      sBig = fxBig.fxSource
      sMany = fxMany.fxSource
      sBad = fxBad.fxSource
      vSmall = verifiedD sSmall (witnessHash sSmall)
      wSmall = witnessD sSmall
      vBig = verifiedD sBig (witnessHash sBig)
      wBig = witnessD sBig
      vMany = verifiedD sMany (witnessHash sMany)
      wMany = witnessD sMany
      vBad = verifiedD sBad (witnessHash sBad)
      wBad = witnessD sBad
      -- Wrong witness set (forged)
      wForged = Constr 0 [B (h32 0xff), B (h32 0xff), B (h32 0xff)]
      -- Tier-3 certified refs for f6LargeTier3
      (t3Refs6, t3Carr6) = chunkedRefs sBig 6
      -- Grammar certs
      gCertMany = grammarCertIn grammarH 1 (grammarCompleteD sMany.txId 2 f2Many)
      gCertBad = grammarCertIn grammarH 1 (grammarCompleteD sBad.txId 2 f2Trailing)
      gCertF0 = grammarCertIn grammarH 1 (grammarCompleteD sSmall.txId 0 f0)
      gCertT3_6 = grammarCertIn grammarH 1 (grammarCompleteD sBig.txId 6 f6LargeTier3)
      gCertInProg = grammarCertIn grammarH 1 (grammarInProgressD sMany.txId 2 f2Many)
      gCertNoTok = grammarCertIn grammarH 0 (grammarCompleteD sMany.txId 2 f2Many)
      itemSum f fi ii =
        let payload = f.fItems !! fromInteger ii
         in itemSummaryD (fCount f) (toInteger (BS.length payload)) payload fi ii
      fixedSum f ii =
        let payload = f.fItems !! fromInteger ii
         in fixedItemSummaryD (fCount f) (toInteger (BS.length payload)) payload ii
      doorPort f = plam $ \args refs -> f (MachineFieldDoor refs) args
   in testGroup
        "validation_machine_field_door_v1"
        [ probeRefs
            ledger
            "vm_field_door_v1.open_machine_field_item.mint"
            ( doorPort $ \mkDoor args ->
                pverifiedOf (pat 0 args) $ \verified ->
                  popenMachineFieldItem (mkDoor (pbytes 5 args)) verified (pat 1 args) (pint 2 args) (pint 3 args) (pat 4 args) psummarizeItem
            )
            [ RefCase "inline field 0 item 1" [vSmall, wSmall, I 0, I 1, inlineC f0.fBytes, B fpH] [] (Returns (itemSum f0 0 1))
            , RefCase "raw field 2 item 2" [vSmall, wSmall, I 2, I 2, rawC 0, B fpH] [rawIn 0 (B f2.fBytes)] (Returns (itemSum f2 2 2))
            , RefCase "inline field 7 item 2 (witness set)" [vSmall, wSmall, I 7, I 2, inlineC f7.fBytes, B fpH] [] (Returns (itemSum f7 7 2))
            , RefCase "tier-3 certified field 6 item 39" [vBig, wBig, I 6, I 39, t3Carr6, B fpH] t3Refs6 (Returns (itemSum f6LargeTier3 6 39))
            , RefCase "reject: item index out of range" [vSmall, wSmall, I 2, I 3, inlineC f2.fBytes, B fpH] [] Fails
            , RefCase "reject: forged witness set on field 6" [vSmall, wForged, I 6, I 0, inlineC f6.fBytes, B fpH] [] Fails
            , RefCase "reject: wrong field preimage" [vSmall, wSmall, I 2, I 0, inlineC f6.fBytes, B fpH] [] Fails
            , RefCase "reject: trailing miscounted variable field" [vBad, wBad, I 2, I 0, inlineC f2Trailing.fBytes, B fpH] [] Fails
            , RefCase "cost: inline field 2 item 2" [vSmall, wSmall, I 2, I 2, inlineC f2.fBytes, B fpH] [] (Returns (itemSum f2 2 2))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.open_machine_variable_field_item.mint"
            ( doorPort $ \mkDoor args ->
                pverifiedOf (pat 0 args) $ \verified ->
                  popenMachineVariableFieldItem (mkDoor (pbytes 6 args)) (pbytes 7 args) (pat 5 args) verified (pat 1 args) (pint 2 args) (pint 3 args) (pat 4 args) psummarizeItem
            )
            [ RefCase "WalkFieldItem on variable field 2 item 35" [vMany, wMany, I 2, I 35, inlineC f2Many.fBytes, walkRouteD, B fpH, B grammarH] [] (Returns (itemSum f2Many 2 35))
            , RefCase "WalkFieldItem on fixed field 0 item 1 (accepted)" [vSmall, wSmall, I 0, I 1, inlineC f0.fBytes, walkRouteD, B fpH, B grammarH] [] (Returns (itemSum f0 0 1))
            , RefCase "CertifiedFieldItem on 40-item field 2 item 35" [vMany, wMany, I 2, I 35, inlineC f2Many.fBytes, certRouteD 0, B fpH, B grammarH] [gCertMany] (Returns (itemSum f2Many 2 35))
            , RefCase "CertifiedFieldItem on tier-3 field 6 item 35" [vBig, wBig, I 6, I 35, t3Carr6, certRouteD (toInteger (length t3Refs6)), B fpH, B grammarH] (t3Refs6 <> [gCertT3_6]) (Returns (itemSum f6LargeTier3 6 35))
            , RefCase "reject: CertifiedFieldItem on fixed field 0" [vSmall, wSmall, I 0, I 0, inlineC f0.fBytes, certRouteD 0, B fpH, B grammarH] [gCertF0] Fails
            , RefCase "reject: CertifiedFieldItem with InProgress cert" [vMany, wMany, I 2, I 0, inlineC f2Many.fBytes, certRouteD 0, B fpH, B grammarH] [gCertInProg] Fails
            , RefCase "reject: CertifiedFieldItem without grammar token" [vMany, wMany, I 2, I 0, inlineC f2Many.fBytes, certRouteD 0, B fpH, B grammarH] [gCertNoTok] Fails
            , RefCase "cost: CertifiedFieldItem on 40-item field 2 item 35" [vMany, wMany, I 2, I 35, inlineC f2Many.fBytes, certRouteD 0, B fpH, B grammarH] [gCertMany] (Returns (itemSum f2Many 2 35))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.open_machine_variable_field_item_by_commitment.mint"
            ( doorPort $ \mkDoor args ->
                popenMachineVariableFieldItemByCommitment (mkDoor (pbytes 6 args)) (pbytes 7 args) (pat 5 args) (pbytes 0 args) (pbytes 1 args) (pint 2 args) (pint 3 args) (pat 4 args) psummarizeItem
            )
            [ RefCase "WalkFieldItem by commitment on field 2 item 1" [B sSmall.txId, B (commitmentOf sSmall 2), I 2, I 1, inlineC f2.fBytes, walkRouteD, B fpH, B grammarH] [] (Returns (itemSum f2 2 1))
            , RefCase "CertifiedFieldItem by commitment on 40-item field 2 item 17" [B sMany.txId, B (commitmentOf sMany 2), I 2, I 17, inlineC f2Many.fBytes, certRouteD 0, B fpH, B grammarH] [gCertMany] (Returns (itemSum f2Many 2 17))
            , RefCase "reject: wrong commitment" [B sSmall.txId, B zero32, I 2, I 0, inlineC f2.fBytes, walkRouteD, B fpH, B grammarH] [] Fails
            , RefCase "reject: CertifiedFieldItem on fixed field 0" [B sSmall.txId, B (commitmentOf sSmall 0), I 0, I 0, inlineC f0.fBytes, certRouteD 0, B fpH, B grammarH] [gCertF0] Fails
            , RefCase "cost: CertifiedFieldItem by commitment item 17" [B sMany.txId, B (commitmentOf sMany 2), I 2, I 17, inlineC f2Many.fBytes, certRouteD 0, B fpH, B grammarH] [gCertMany] (Returns (itemSum f2Many 2 17))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.open_machine_certified_field_item.mint"
            ( doorPort $ \mkDoor args ->
                pverifiedOf (pat 0 args) $ \verified ->
                  popenMachineCertifiedFieldItem (mkDoor (pbytes 6 args)) (pbytes 7 args) (pint 5 args) verified (pat 1 args) (pint 2 args) (pint 3 args) (pat 4 args) psummarizeItem
            )
            [ RefCase "certified 40-item field 2 item 0" [vMany, wMany, I 2, I 0, inlineC f2Many.fBytes, I 0, B fpH, B grammarH] [gCertMany] (Returns (itemSum f2Many 2 0))
            , RefCase "certified 40-item field 2 item 39" [vMany, wMany, I 2, I 39, inlineC f2Many.fBytes, I 0, B fpH, B grammarH] [gCertMany] (Returns (itemSum f2Many 2 39))
            , RefCase "reject: fixed field 0" [vSmall, wSmall, I 0, I 0, inlineC f0.fBytes, I 0, B fpH, B grammarH] [gCertF0] Fails
            , RefCase "reject: wrong grammar policy" [vMany, wMany, I 2, I 0, inlineC f2Many.fBytes, I 0, B fpH, B otherH] [gCertMany] Fails
            , RefCase "cost: certified field 2 item 39" [vMany, wMany, I 2, I 39, inlineC f2Many.fBytes, I 0, B fpH, B grammarH] [gCertMany] (Returns (itemSum f2Many 2 39))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.open_machine_certified_field_payload_by_commitment.mint"
            ( doorPort $ \mkDoor args ->
                popenMachineCertifiedFieldPayloadByCommitment (mkDoor (pbytes 6 args)) (pbytes 7 args) (pint 5 args) (pbytes 0 args) (pbytes 1 args) (pint 2 args) (pint 3 args) (pat 4 args) $ \cnt payload ->
                  pconstrOf 0 [pforgetData (pdata cnt), pbytesD payload]
            )
            [ RefCase "certified payload field 2 item 32" [B sMany.txId, B (commitmentOf sMany 2), I 2, I 32, inlineC f2Many.fBytes, I 0, B fpH, B grammarH] [gCertMany] (Returns (payloadResultD 40 (f2Many.fItems !! 32)))
            , RefCase "certified payload tier-3 field 6 item 16" [B sBig.txId, B (commitmentOf sBig 6), I 6, I 16, t3Carr6, I (toInteger (length t3Refs6)), B fpH, B grammarH] (t3Refs6 <> [gCertT3_6]) (Returns (payloadResultD 40 (f6LargeTier3.fItems !! 16)))
            , RefCase "certified payload miscounted trailing field (cert settles)" [B sBad.txId, B (commitmentOf sBad 2), I 2, I 1, inlineC f2Trailing.fBytes, I 0, B fpH, B grammarH] [gCertBad] (Returns (payloadResultD 3 (f2Trailing.fItems !! 1)))
            , RefCase "reject: fixed field 0" [B sSmall.txId, B (commitmentOf sSmall 0), I 0, I 0, inlineC f0.fBytes, I 0, B fpH, B grammarH] [gCertF0] Fails
            , RefCase "reject: field 9 out of range" [B sMany.txId, B (commitmentOf sMany 2), I 9, I 0, inlineC f2Many.fBytes, I 0, B fpH, B grammarH] [gCertMany] Fails
            , RefCase "cost: certified payload field 2 item 32" [B sMany.txId, B (commitmentOf sMany 2), I 2, I 32, inlineC f2Many.fBytes, I 0, B fpH, B grammarH] [gCertMany] (Returns (payloadResultD 40 (f2Many.fItems !! 32)))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.machine_field_count.mint"
            ( doorPort $ \mkDoor args ->
                pverifiedOf (pat 0 args) $ \verified ->
                  pforgetData (pdata (pmachineFieldCount (mkDoor (pbytes 4 args)) verified (pat 1 args) (pint 2 args) (pat 3 args)))
            )
            [ RefCase "field 0 count = 3" [vSmall, wSmall, I 0, inlineC f0.fBytes, B fpH] [] (Returns (I 3))
            , RefCase "field 5 empty count = 0" [vSmall, wSmall, I 5, inlineC f5.fBytes, B fpH] [] (Returns (I 0))
            , RefCase "field 6 tier-3 count = 40" [vBig, wBig, I 6, t3Carr6, B fpH] t3Refs6 (Returns (I 40))
            , RefCase "reject: trailing miscounted field" [vBad, wBad, I 2, inlineC f2Trailing.fBytes, B fpH] [] Fails
            , RefCase "cost: field 2 count" [vSmall, wSmall, I 2, inlineC f2.fBytes, B fpH] [] (Returns (I 3))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.machine_field_item_chunk.mint"
            ( doorPort $ \mkDoor args ->
                pverifiedOf (pat 0 args) $ \verified ->
                  popenMachineFieldItem (mkDoor (pbytes 5 args)) verified (pat 1 args) (pint 2 args) (pint 3 args) (pat 4 args) $ \item ->
                    pbytesD (pmachineFieldItemChunk item (pint 6 args))
            )
            [ RefCase "4500B item chunk 0 (4095B)" [vBig, wBig, I 2, I 0, inlineC f2BigChunked.fBytes, B fpH, I 0] [] (Returns (B (BS.take 4095 (head f2BigChunked.fItems))))
            , RefCase "4500B item chunk 1 (405B)" [vBig, wBig, I 2, I 0, inlineC f2BigChunked.fBytes, B fpH, I 1] [] (Returns (B (BS.drop 4095 (head f2BigChunked.fItems))))
            , RefCase "20B item chunk 0" [vBig, wBig, I 2, I 1, inlineC f2BigChunked.fBytes, B fpH, I 0] [] (Returns (B (f2BigChunked.fItems !! 1)))
            , RefCase "reject: chunk 2 out of range" [vBig, wBig, I 2, I 0, inlineC f2BigChunked.fBytes, B fpH, I 2] [] Fails
            , RefCase "reject: negative chunk -1" [vBig, wBig, I 2, I 0, inlineC f2BigChunked.fBytes, B fpH, I (-1)] [] Fails
            , RefCase "cost: 4500B item chunk 1" [vBig, wBig, I 2, I 0, inlineC f2BigChunked.fBytes, B fpH, I 1] [] (Returns (B (BS.drop 4095 (head f2BigChunked.fItems))))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.machine_field_item_commitment.mint"
            ( doorPort $ \mkDoor args ->
                pverifiedOf (pat 0 args) $ \verified ->
                  popenMachineFieldItem (mkDoor (pbytes 5 args)) verified (pat 1 args) (pint 2 args) (pint 3 args) (pat 4 args) $ \item ->
                    pbytesD (pmachineFieldItemCommitment item)
            )
            [ RefCase "single-chunk field 2 item 1" [vSmall, wSmall, I 2, I 1, inlineC f2.fBytes, B fpH] [] (Returns (B (boundedItemCommitment 2 1 (f2.fItems !! 1))))
            , RefCase "empty payload field 6 item 1" [vSmall, wSmall, I 6, I 1, inlineC f6.fBytes, B fpH] [] (Returns (B (boundedItemCommitment 6 1 "")))
            , RefCase "2-chunk 4500B field 2 item 0" [vBig, wBig, I 2, I 0, inlineC f2BigChunked.fBytes, B fpH] [] (Returns (B (boundedItemCommitment 2 0 (head f2BigChunked.fItems))))
            , RefCase "cost: 2-chunk 4500B commitment" [vBig, wBig, I 2, I 0, inlineC f2BigChunked.fBytes, B fpH] [] (Returns (B (boundedItemCommitment 2 0 (head f2BigChunked.fItems))))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.open_machine_fixed_field_item.mint"
            ( doorPort $ \mkDoor args ->
                pverifiedOf (pat 0 args) $ \verified ->
                  popenMachineFixedFieldItem (mkDoor (pbytes 5 args)) verified (pat 1 args) (pint 2 args) (pint 3 args) (pat 4 args) psummarizeFixed
            )
            [ RefCase "fixed field 0 item 2" [vSmall, wSmall, I 0, I 2, inlineC f0.fBytes, B fpH] [] (Returns (fixedSum f0 2))
            , RefCase "fixed field 3 item 1 (raw)" [vSmall, wSmall, I 3, I 1, rawC 0, B fpH] [rawIn 0 (B f3.fBytes)] (Returns (fixedSum f3 1))
            , RefCase "fixed field 7 item 0 (witness set)" [vSmall, wSmall, I 7, I 0, inlineC f7.fBytes, B fpH] [] (Returns (fixedSum f7 0))
            , RefCase "reject: variable field 2 refused" [vSmall, wSmall, I 2, I 0, inlineC f2.fBytes, B fpH] [] Fails
            , RefCase "reject: variable field 6 refused" [vSmall, wSmall, I 6, I 0, inlineC f6.fBytes, B fpH] [] Fails
            , RefCase "reject: item index out of range" [vSmall, wSmall, I 0, I 3, inlineC f0.fBytes, B fpH] [] Fails
            , RefCase "cost: fixed field 7 item 0" [vSmall, wSmall, I 7, I 0, inlineC f7.fBytes, B fpH] [] (Returns (fixedSum f7 0))
            ]
        , probeRefs
            ledger
            "vm_field_door_v1.open_machine_fixed_field_tail_item.mint"
            ( doorPort $ \mkDoor args ->
                pverifiedOf (pat 0 args) $ \verified ->
                  popenMachineFixedFieldTailItem (mkDoor (pbytes 5 args)) verified (pat 1 args) (pint 2 args) (pint 3 args) (pat 4 args) psummarizeFixed
            )
            [ RefCase "field 0 seen 0 -> item 2" [vSmall, wSmall, I 0, I 0, inlineC f0.fBytes, B fpH] [] (Returns (fixedSum f0 2))
            , RefCase "field 0 seen 2 -> item 0" [vSmall, wSmall, I 0, I 2, inlineC f0.fBytes, B fpH] [] (Returns (fixedSum f0 0))
            , RefCase "field 1 seen 1 -> item 0" [vSmall, wSmall, I 1, I 1, inlineC f1.fBytes, B fpH] [] (Returns (fixedSum f1 0))
            , RefCase "reject: seen == count (index -1)" [vSmall, wSmall, I 0, I 3, inlineC f0.fBytes, B fpH] [] Fails
            , RefCase "reject: negative seen (index == count)" [vSmall, wSmall, I 0, I (-1), inlineC f0.fBytes, B fpH] [] Fails
            , RefCase "reject: variable field 2 refused" [vSmall, wSmall, I 2, I 0, inlineC f2.fBytes, B fpH] [] Fails
            , RefCase "cost: field 0 seen 0" [vSmall, wSmall, I 0, I 0, inlineC f0.fBytes, B fpH] [] (Returns (fixedSum f0 2))
            ]
        ]

-- 3. Staging (`canonical_decode_item_staging_v1`, 8 probes) -------------------

stagingTests :: Ledger -> TestTree
stagingTests ledger =
  let preOk =
        stateD $
          StateSpec
            { stTxId = h32 0x01
            , stTxComm = h32 0x02
            , stCtxHash = h32 0x03
            , stSourceKind = sourceKindNormal
            , stPriorRoot = h32 0x04
            , stPhase = phaseCanonicalDecode
            , stPc = 0
            , stWorkRoot = h32 0x05
            , stVerdict = verdictPending
            , stRejHash = noRejectionCodeHash
            }
      preBadPhase =
        stateD $
          StateSpec
            { stTxId = h32 0x01
            , stTxComm = h32 0x02
            , stCtxHash = h32 0x03
            , stSourceKind = sourceKindNormal
            , stPriorRoot = h32 0x04
            , stPhase = phaseStaticLedgerRules
            , stPc = 0
            , stWorkRoot = h32 0x05
            , stVerdict = verdictPending
            , stRejHash = noRejectionCodeHash
            }
      baseOk = preparedStateD (resolutionStateD preOk (h32 0xaa) (h32 0xbb)) (h32 0xcc)
      baseBad = preparedStateD (resolutionStateD preBadPhase (h32 0xaa) (h32 0xbb)) (h32 0xcc)
      trans = transitionD "\x80" preOk
      authOk = Constr 0 [I 1, baseOk, trans]
      authBadVer = Constr 0 [I 2, baseOk, trans]
      authBadPhase = Constr 0 [I 1, baseBad, trans]
      src = sourceD (h32 0x10) 40
      prepOk = Constr 0 [I 1, authOk, src]
      prepBadVer = Constr 0 [I 2, authOk, src]
      prepBadInner = Constr 0 [I 1, authBadVer, src]
      obs = observationD 3 38 True
      obsOk = Constr 0 [I 1, prepOk, obs]
      obsBadVer = Constr 0 [I 0, prepOk, obs]
      obsBadInner = Constr 0 [I 1, prepBadInner, obs]
      prf = proofD 3 True 41
      verOk = Constr 0 [I 1, obsOk, prf]
      verBadVer = Constr 0 [I 9, obsOk, prf]
      verBadInner = Constr 0 [I 1, obsBadInner, prf]
   in testGroup
        "canonical_decode_item_staging_v1"
        [ probe
            ledger
            "vm_canonical_decode_v1.staging_authenticate.mint"
            (plam $ \args -> pauthenticate # pat 0 args # pat 1 args)
            [ ProbeCase "accept CanonicalDecode phase" [baseOk, trans] (Returns authOk)
            , ProbeCase "reject non-CanonicalDecode phase" [baseBad, trans] Fails
            , ProbeCase "cost: authenticate" [baseOk, trans] (Returns authOk)
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.staging_authenticated_is_well_formed.mint"
            (plam $ \args -> pbool (pauthenticatedIsWellFormed # pat 0 args))
            [ ProbeCase "valid -> True" [authOk] (Returns (boolD True))
            , ProbeCase "bad version -> False" [authBadVer] (Returns (boolD False))
            , ProbeCase "bad phase -> False" [authBadPhase] (Returns (boolD False))
            , ProbeCase "cost: authenticated_is_well_formed" [authOk] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.staging_prepare.mint"
            (plam $ \args -> pprepare # pat 0 args # pat 1 args)
            [ ProbeCase "prepare valid" [authOk, src] (Returns prepOk)
            , ProbeCase "prepare does not check input" [authBadPhase, src] (Returns (Constr 0 [I 1, authBadPhase, src]))
            , ProbeCase "cost: prepare" [authOk, src] (Returns prepOk)
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.staging_prepared_is_well_formed.mint"
            (plam $ \args -> pbool (ppreparedIsWellFormed # pat 0 args))
            [ ProbeCase "valid -> True" [prepOk] (Returns (boolD True))
            , ProbeCase "bad outer version -> False" [prepBadVer] (Returns (boolD False))
            , ProbeCase "bad inner authenticated -> False" [prepBadInner] (Returns (boolD False))
            , ProbeCase "cost: prepared_is_well_formed" [prepOk] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.staging_observe.mint"
            (plam $ \args -> pobserve # pat 0 args # pat 1 args)
            [ ProbeCase "observe valid" [prepOk, obs] (Returns obsOk)
            , ProbeCase "cost: observe" [prepOk, obs] (Returns obsOk)
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.staging_observed_is_well_formed.mint"
            (plam $ \args -> pbool (pobservedIsWellFormed # pat 0 args))
            [ ProbeCase "valid -> True" [obsOk] (Returns (boolD True))
            , ProbeCase "bad outer version -> False" [obsBadVer] (Returns (boolD False))
            , ProbeCase "bad nested inner -> False" [obsBadInner] (Returns (boolD False))
            , ProbeCase "cost: observed_is_well_formed" [obsOk] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.staging_verify.mint"
            (plam $ \args -> pverify # pat 0 args # pat 1 args)
            [ ProbeCase "verify valid" [obsOk, prf] (Returns verOk)
            , ProbeCase "cost: verify" [obsOk, prf] (Returns verOk)
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.staging_verified_is_well_formed.mint"
            (plam $ \args -> pbool (pverifiedIsWellFormed # pat 0 args))
            [ ProbeCase "valid -> True" [verOk] (Returns (boolD True))
            , ProbeCase "bad outer version -> False" [verBadVer] (Returns (boolD False))
            , ProbeCase "bad deep inner -> False" [verBadInner] (Returns (boolD False))
            , ProbeCase "cost: verified_is_well_formed" [verOk] (Returns (boolD True))
            ]
        ]

-- 4. Witness control (`validation_machine/witness` K085 slice, 2 probes) ------

witnessControlTests :: Ledger -> TestTree
witnessControlTests ledger =
  let fx = mkTxFixture sourceKindNormal [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, f8)] Nothing
      fxForced = mkTxFixture sourceKindForced [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, f8)] Nothing
      wCan = encodeFieldScanW fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 2 1 0 3 41
      wIndef = encodeFieldScanWIndef fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 2 1 0 3 41
      wForced = encodeFieldScanW fxForced.fxCompactCbor fxForced.fxWitnessSetCbor fxForced.fxLengthsCbor defaultCtxCbor 0 0 0 (-1) 0
      ctrl = controlD fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 2 1 0 3 41
      ctrlForced = controlD fxForced.fxCompactCbor fxForced.fxWitnessSetCbor fxForced.fxLengthsCbor defaultCtxCbor 0 0 0 (-1) 0
      mkPre f w =
        stateD $
          StateSpec
            { stTxId = f.fxTxId
            , stTxComm = f.fxTxComm
            , stCtxHash = hashValidationContext defaultCtxCbor
            , stSourceKind = f.fxSourceKind
            , stPriorRoot = h32 0x77
            , stPhase = phaseCanonicalDecode
            , stPc = 3
            , stWorkRoot = hashWorkWitness phaseCanonicalDecode 3 w
            , stVerdict = verdictPending
            , stRejHash = noRejectionCodeHash
            }
      preN = mkPre fx wCan
      preF = mkPre fxForced wForced
      trCan = transitionD wCan preN
      trIndef = transitionD wIndef preN
      trForced = transitionD wForced preF
   in testGroup
        "validation_machine/witness CanonicalDecode control"
        [ probe
            ledger
            "vm_canonical_decode_v1.canonical_decode_control_from_witness.mint"
            (plam $ \args -> pcanonicalDecodeControlFromWitness (pbytes 0 args) pcontrolToData)
            [ ProbeCase "canonical 9-element witness" [B wCan] (Returns ctrl)
            , ProbeCase "indefinite-list 9-element witness accepted" [B wIndef] (Returns ctrl)
            , ProbeCase "forced initial witness (-1 item_count)" [B wForced] (Returns ctrlForced)
            , ProbeCase "reject: trailing byte" [B (wCan <> "\x00")] Fails
            , ProbeCase "reject: 8-element list" [B ("\x88" <> defBytes fx.fxCompactCbor <> defBytes fx.fxWitnessSetCbor <> defBytes fx.fxLengthsCbor <> defBytes defaultCtxCbor <> "\x00\x00\x00\x00")] Fails
            , ProbeCase "reject: wrong element type (int for compact)" [B ("\x89\x00" <> defBytes fx.fxWitnessSetCbor <> defBytes fx.fxLengthsCbor <> defBytes defaultCtxCbor <> "\x00\x00\x00\x20\x00")] Fails
            , ProbeCase "cost: canonical 9-element witness" [B wCan] (Returns ctrl)
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.canonical_decode_control_is_bound.mint"
            ( plam $ \args ->
                pcontrolFromData (pat 2 args) $ \c ->
                  pbool (pcanonicalDecodeControlIsBound (pat 0 args) (pat 1 args) c)
            )
            [ ProbeCase "normal bound control -> True" [preN, trCan, ctrl] (Returns (boolD True))
            , ProbeCase "forced bound control -> True" [preF, trForced, ctrlForced] (Returns (boolD True))
            , ProbeCase "non-canonical indefinite witness -> False" [preN, trIndef, ctrl] (Returns (boolD False))
            , ProbeCase "wrong pre.tx_commitment -> False" [stateD (StateSpec fx.fxTxId (h32 0x99) (hashValidationContext defaultCtxCbor) sourceKindNormal (h32 0x77) phaseCanonicalDecode 3 (h32 0x01) verdictPending noRejectionCodeHash), trCan, ctrl] (Returns (boolD False))
            , ProbeCase "wrong pre.ctx_hash -> False" [stateD (StateSpec fx.fxTxId fx.fxTxComm (h32 0x99) sourceKindNormal (h32 0x77) phaseCanonicalDecode 3 (h32 0x01) verdictPending noRejectionCodeHash), trCan, ctrl] (Returns (boolD False))
            , ProbeCase "out-of-range field_index = 9 -> False" [preN, trCan, controlD fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 9 0 0 (-1) 0] (Returns (boolD False))
            , ProbeCase "out-of-range item_count = -2 -> False" [preN, trCan, controlD fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 0 0 0 (-2) 0] (Returns (boolD False))
            , ProbeCase "out-of-range encoded_length = -1 -> False" [preN, trCan, controlD fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 0 0 0 (-1) (-1)] (Returns (boolD False))
            , ProbeCase "cost: normal bound control" [preN, trCan, ctrl] (Returns (boolD True))
            ]
        ]

-- 5. CanonicalDecode verifiers (9 probes) -------------------------------------

canonicalDecodeTests :: Ledger -> TestTree
canonicalDecodeTests ledger =
  let priorRoot = h32 0x77
      ctxHash = hashValidationContext defaultCtxCbor
      fxStd = mkTxFixture sourceKindNormal [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, f8)] Nothing
      fxForced = mkTxFixture sourceKindForced [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, f8)] Nothing
      -- Field 8 empty (to test empty field 8 -> CompactBinding)
      fxEmpty8 = mkTxFixture sourceKindNormal [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, field [])] Nothing
      -- Field 5 empty but declared length = 5 (/= 1 -> FieldPreimageLengthMismatch)
      fxEmpty5BadLen = mkTxFixture sourceKindNormal [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, f8)] (Just [fTotal f0, fTotal f1, fTotal f2, fTotal f3, fTotal f4, 5, fTotal f6, fTotal f7, fTotal f8])
      -- Field 8 non-empty with declared length off by 1 -> FieldPreimageLengthMismatch on last item
      fxField8BadLen = mkTxFixture sourceKindNormal [(0, f0), (1, f1), (2, f2), (3, f3), (4, f4), (5, f5), (6, f6), (7, f7), (8, f8)] (Just [fTotal f0, fTotal f1, fTotal f2, fTotal f3, fTotal f4, fTotal f5, fTotal f6, fTotal f7, fTotal f8 + 1])
      -- Field 2 oversized (> 16384B) -> FieldItemWidthIllegal
      fxOversized2 = mkTxFixture sourceKindNormal [(2, f2Oversized)] Nothing
      -- Field 5 with empty item -> FieldItemWidthIllegal
      fxEmptyItem5 = mkTxFixture sourceKindNormal [(5, f5WithEmpty)] Nothing
      -- Field 7 bad order -> item_order_is_valid = False -> FieldItemWidthIllegal
      fxBadOrder7 = mkTxFixture sourceKindNormal [(7, f7BadOrder)] Nothing
      -- Field 0 bad order & duplicate
      fxBadOrder0 = mkTxFixture sourceKindNormal [(0, f0BadOrder)] Nothing
      fxDup0 = mkTxFixture sourceKindNormal [(0, f0Duplicate)] Nothing
      -- 40-item field 2 for routed certified observation
      fxMany = mkTxFixture sourceKindNormal [(2, f2Many)] Nothing
      gCertMany = grammarCertIn grammarH 1 (grammarCompleteD fxMany.fxTxId 2 f2Many)

      mkState :: TxFixture -> Integer -> Integer -> ByteString -> Integer -> ByteString -> StateSpec
      mkState f phase pc workRoot verdict rejHash =
        StateSpec
          { stTxId = f.fxTxId
          , stTxComm = f.fxTxComm
          , stCtxHash = ctxHash
          , stSourceKind = f.fxSourceKind
          , stPriorRoot = priorRoot
          , stPhase = phase
          , stPc = pc
          , stWorkRoot = workRoot
          , stVerdict = verdict
          , stRejHash = rejHash
          }

      mkScanState :: TxFixture -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> (Data, ByteString)
      mkScanState f pc fi ii ci cnt enc =
        let w = encodeFieldScanW f.fxCompactCbor f.fxWitnessSetCbor f.fxLengthsCbor defaultCtxCbor fi ii ci cnt enc
         in (stateD (mkState f phaseCanonicalDecode pc (hashWorkWitness phaseCanonicalDecode pc w) verdictPending noRejectionCodeHash), w)

      mkCompactBindingPost :: TxFixture -> Integer -> Data
      mkCompactBindingPost f pc =
        let w = encodeCompactBindingW f.fxTxId f.fxTxComm f.fxCompactCbor f.fxWitnessSetCbor f.fxLengthsCbor defaultCtxCbor
         in stateD (mkState f phaseCompactBinding pc (hashWorkWitness phaseCompactBinding pc w) verdictPending noRejectionCodeHash)

      mkRejPost :: TxFixture -> Integer -> Data -> Data
      mkRejPost f pc reason =
        let w = encodeTerminalRejW reason priorRoot
         in stateD (mkState f phaseTerminal pc (hashWorkWitness phaseTerminal pc w) verdictRejected (hashRejectionCode reason))

      -- Short-key < 35B pin for canonical_item_order_is_valid (PORT-STATE.md:925-926 / canonical-decode.ak:184)
      -- Stride for field 7 is 103. Build a 220-byte buffer holding two 20-byte payloads 103 bytes apart.
      shortP0 = "\x82\x58\x20" <> bs 17 0x01 -- vkey slice [3..20) has 17 bytes
      shortP1 = "\x82\x58\x20" <> bs 17 0x02 -- vkey slice [3..20) has 17 bytes
      (shortLo, shortHi) =
        if blake2b224 (BS.drop 3 shortP0) <= blake2b224 (BS.drop 3 shortP1)
          then (shortP0, shortP1)
          else (shortP1, shortP0)
      shortBufOk = bs 5 0x00 <> shortLo <> bs (103 - 20) 0x00 <> shortHi <> bs 50 0x00
      shortBufBad = bs 5 0x00 <> shortHi <> bs (103 - 20) 0x00 <> shortLo <> bs 50 0x00
      shortItemOk = wholeItemD shortBufOk 2 103 7 1 (5 + 103) 20
      shortItemBad = wholeItemD shortBufBad 2 103 7 1 (5 + 103) 20

      -- Normal field 0 / 7 items for canonical_item_order_is_valid
      (off0_1, len0_1) = fExtentOf f0 1
      (off0Dup_1, len0Dup_1) = fExtentOf f0Duplicate 1
      (off0Bad_1, len0Bad_1) = fExtentOf f0BadOrder 1
      (off7_1, len7_1) = fExtentOf f7 1
      (off7_2, len7_2) = fExtentOf f7 2
      (off7Bad_1, len7Bad_1) = fExtentOf f7BadOrder 1
      (off7Dup_1, len7Dup_1) = fExtentOf f7Duplicate 1

      -- Pre/post pairs for CanonicalDecode steps
      (preF0I0, wF0I0) = mkScanState fxStd 0 0 0 0 (-1) 0
      (postF0I1, _) = mkScanState fxStd 1 0 1 0 3 (1 + 40)
      (preF0I1, wF0I1) = mkScanState fxStd 1 0 1 0 3 41
      (postF0I2, _) = mkScanState fxStd 2 0 2 0 3 81
      (preF0I2, wF0I2) = mkScanState fxStd 2 0 2 0 3 81
      (postF1I0, _) = mkScanState fxStd 3 1 0 0 (-1) 0

      (preF5Empty, wF5Empty) = mkScanState fxStd 10 5 0 0 (-1) 0
      (postF6Start, _) = mkScanState fxStd 11 6 0 0 (-1) 0
      (preF8Empty, wF8Empty) = mkScanState fxEmpty8 15 8 0 0 (-1) 0
      postF8EmptyCB = mkCompactBindingPost fxEmpty8 16
      (preF5EmptyBad, wF5EmptyBad) = mkScanState fxEmpty5BadLen 10 5 0 0 (-1) 0
      postF5EmptyRej = mkRejPost fxEmpty5BadLen 11 (Constr reasonFieldPreimageLengthMismatch [I 5])

      (preF8Last, wF8Last) = mkScanState fxStd 20 8 0 0 (-1) 0
      postF8LastCB = mkCompactBindingPost fxStd 21
      (preF8BadLen, wF8BadLen) = mkScanState fxField8BadLen 20 8 0 0 (-1) 0
      postF8BadLenRej = mkRejPost fxField8BadLen 21 (Constr reasonFieldPreimageLengthMismatch [I 8])

      (preOver2, wOver2) = mkScanState fxOversized2 4 2 0 0 (-1) 0
      postOver2Rej = mkRejPost fxOversized2 5 (Constr reasonFieldItemWidthIllegal [I 2, I 0])
      (preEmpty5Item, wEmpty5Item) = mkScanState fxEmptyItem5 6 5 1 0 2 (1 + 1 + 10)
      postEmpty5ItemRej = mkRejPost fxEmptyItem5 7 (Constr reasonFieldItemWidthIllegal [I 5, I 1])
      (preBad7, wBad7) = mkScanState fxBadOrder7 8 7 1 0 3 (1 + 103)
      postBad7Rej = mkRejPost fxBadOrder7 9 (Constr reasonFieldItemWidthIllegal [I 7, I 1])

      (preMany35, wMany35) = mkScanState fxMany 40 2 35 0 40 2000
      (preForcedF0, wForcedF0) = mkScanState fxForced 0 0 0 0 (-1) 0
      (postForcedF0I1, _) = mkScanState fxForced 1 0 1 0 3 41

      -- Big bignum (> 2^64) in item_index/encoded_length to test bind_canonical_decode_item_source_v1 bignum parser!
      bigNum = 2 ^ (70 :: Integer) + 12345 :: Integer
      (preBigInt, wBigInt) = mkScanState fxStd 5 2 bigNum 0 (-1) bigNum

      srcF0 = sourceD (blake2b256 f0.fBytes) (fTotal f0)
      srcF8 = sourceD (blake2b256 f8.fBytes) (fTotal f8)
      srcF8BadLen = sourceD (blake2b256 f8.fBytes) (fTotal f8 + 1)
      srcEmpty = sourceD emptyFieldCommitment 1
      srcOver2 = sourceD (blake2b256 f2Oversized.fBytes) (fTotal f2Oversized)
      srcEmpty5Item = sourceD (blake2b256 f5WithEmpty.fBytes) (fTotal f5WithEmpty)
      srcBad7 = sourceD (blake2b256 f7BadOrder.fBytes) (fTotal f7BadOrder)

      doorPort f = plam $ \args refs -> f (MachineFieldDoor refs) args
   in testGroup
        "validation_machine/canonical_decode"
        [ probe
            ledger
            "vm_canonical_decode_v1.canonical_item_order_is_valid.mint"
            (plam $ \args -> pmachineItemFromData (pat 0 args) (pbool . pcanonicalItemOrderIsValid))
            [ ProbeCase "item_index 0 always True (field 7)" [wholeItemD f7BadOrder.fBytes 3 103 7 0 3 101] (Returns (boolD True))
            , ProbeCase "unordered field 2 always True" [wholeItemD f2.fBytes 3 0 2 2 10 300] (Returns (boolD True))
            , ProbeCase "field 0 ascending -> True" [wholeItemD f0.fBytes 3 40 0 1 off0_1 len0_1] (Returns (boolD True))
            , ProbeCase "field 0 equal (repeats allowed) -> True" [wholeItemD f0Duplicate.fBytes 2 40 0 1 off0Dup_1 len0Dup_1] (Returns (boolD True))
            , ProbeCase "field 0 descending -> False" [wholeItemD f0BadOrder.fBytes 2 40 0 1 off0Bad_1 len0Bad_1] (Returns (boolD False))
            , ProbeCase "field 7 distinct ascending vkey hash -> True" [wholeItemD f7.fBytes 3 103 7 1 off7_1 len7_1] (Returns (boolD True))
            , ProbeCase "field 7 same vkey ascending payload -> True" [wholeItemD f7.fBytes 3 103 7 2 off7_2 len7_2] (Returns (boolD True))
            , ProbeCase "field 7 descending vkey hash -> False" [wholeItemD f7BadOrder.fBytes 3 103 7 1 off7Bad_1 len7Bad_1] (Returns (boolD False))
            , ProbeCase "field 7 duplicate payload -> False" [wholeItemD f7Duplicate.fBytes 2 103 7 1 off7Dup_1 len7Dup_1] (Returns (boolD False))
            , ProbeCase "canonical-decode.ak:184 pin: short field-7 item (<35B) ascending clamped vkey -> True" [shortItemOk] (Returns (boolD True))
            , ProbeCase "canonical-decode.ak:184 pin: short field-7 item (<35B) descending clamped vkey -> False" [shortItemBad] (Returns (boolD False))
            , ProbeCase "cost: field 7 same vkey ascending" [wholeItemD f7.fBytes 3 103 7 2 off7_2 len7_2] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.bind_canonical_decode_item_source_v1.mint"
            (plam $ \args -> pbindCanonicalDecodeItemSourceV1 # pat 0 args # pat 1 args)
            [ ProbeCase "normal field 0 item 0" [preF0I0, transitionD wF0I0 postF0I1] (Returns srcF0)
            , ProbeCase "forced field 0 item 0" [preForcedF0, transitionD wForcedF0 postForcedF0I1] (Returns srcF0)
            , ProbeCase "field 8 item 0" [preF8Last, transitionD wF8Last postF8LastCB] (Returns srcF8)
            , ProbeCase "bignum (>=2^64) item_index/encoded_length" [preBigInt, transitionD wBigInt postF0I1] (Returns (sourceD (blake2b256 f2.fBytes) (fTotal f2)))
            , ProbeCase "reject: non-canonical indefinite witness" [preF0I0, transitionD (encodeFieldScanWIndef fxStd.fxCompactCbor fxStd.fxWitnessSetCbor fxStd.fxLengthsCbor defaultCtxCbor 0 0 0 (-1) 0) postF0I1] Fails
            , ProbeCase "reject: non-minimal byte-string head on lengths" [preF0I0, transitionD ("\x89" <> defBytes fxStd.fxCompactCbor <> defBytes fxStd.fxWitnessSetCbor <> "\x58" <> BS.singleton (fromIntegral (BS.length fxStd.fxLengthsCbor)) <> fxStd.fxLengthsCbor <> defBytes defaultCtxCbor <> "\x00\x00\x00\x20\x00") postF0I1] Fails
            , ProbeCase "reject: trailing byte on witness" [preF0I0, transitionD (wF0I0 <> "\x00") postF0I1] Fails
            , ProbeCase "reject: field_index 9 out of range" [preF0I0, transitionD (encodeFieldScanW fxStd.fxCompactCbor fxStd.fxWitnessSetCbor fxStd.fxLengthsCbor defaultCtxCbor 9 0 0 (-1) 0) postF0I1] Fails
            , ProbeCase "reject: wrong pre.tx_commitment" [stateD (mkState fxStd phaseCanonicalDecode 0 (h32 0x01) verdictPending noRejectionCodeHash) {stTxComm = h32 0x99}, transitionD wF0I0 postF0I1] Fails
            , ProbeCase "reject: wrong pre.ctx_hash" [stateD (mkState fxStd phaseCanonicalDecode 0 (h32 0x01) verdictPending noRejectionCodeHash) {stCtxHash = h32 0x99}, transitionD wF0I0 postF0I1] Fails
            , ProbeCase "cost: normal field 0 source bind" [preF0I0, transitionD wF0I0 postF0I1] (Returns srcF0)
            ]
        , probeRefs
            ledger
            "vm_canonical_decode_v1.observe_canonical_decode_item_v1.mint"
            ( doorPort $ \mkDoor args ->
                pobserveCanonicalDecodeItemV1 (mkDoor (pbytes 3 args)) (pat 0 args) (pat 1 args) (pat 2 args)
            )
            [ RefCase "observe field 0 item 0 (inline)" [preF0I0, transitionD wF0I0 postF0I1, inlineC f0.fBytes, B fpH] [] (Returns (observationD 3 38 True))
            , RefCase "observe field 0 item 1 (raw)" [preF0I1, transitionD wF0I1 postF0I2, rawC 0, B fpH] [rawIn 0 (B f0.fBytes)] (Returns (observationD 3 38 True))
            , RefCase "observe field 7 bad order -> order=False" [preBad7, transitionD wBad7 postBad7Rej, inlineC f7BadOrder.fBytes, B fpH] [] (Returns (observationD 3 101 False))
            , RefCase "observe field 0 duplicate -> order=True" [fst (mkScanState fxDup0 1 0 1 0 2 41), transitionD (snd (mkScanState fxDup0 1 0 1 0 2 41)) postF0I2, inlineC f0Duplicate.fBytes, B fpH] [] (Returns (observationD 2 38 True))
            , RefCase "observe field 0 descending -> order=False" [fst (mkScanState fxBadOrder0 1 0 1 0 2 41), transitionD (snd (mkScanState fxBadOrder0 1 0 1 0 2 41)) postF0I2, inlineC f0BadOrder.fBytes, B fpH] [] (Returns (observationD 2 38 False))
            , RefCase "reject: wrong field preimage" [preF0I0, transitionD wF0I0 postF0I1, inlineC f1.fBytes, B fpH] [] Fails
            , RefCase "cost: observe field 0 item 1" [preF0I1, transitionD wF0I1 postF0I2, inlineC f0.fBytes, B fpH] [] (Returns (observationD 3 38 True))
            ]
        , probeRefs
            ledger
            "vm_canonical_decode_v1.observe_canonical_decode_item_routed_v1.mint"
            ( doorPort $ \mkDoor args ->
                pobserveCanonicalDecodeItemRoutedV1 (mkDoor (pbytes 4 args)) (pbytes 5 args) (pat 3 args) (pat 0 args) (pat 1 args) (pat 2 args)
            )
            [ RefCase "WalkFieldItem on fixed field 0 item 0" [preF0I0, transitionD wF0I0 postF0I1, inlineC f0.fBytes, walkRouteD, B fpH, B grammarH] [] (Returns (observationD 3 38 True))
            , RefCase "WalkFieldItem on 40-item field 2 item 35" [preMany35, transitionD wMany35 postF0I1, inlineC f2Many.fBytes, walkRouteD, B fpH, B grammarH] [] (Returns (observationD 40 (toInteger (BS.length (f2Many.fItems !! 35))) True))
            , RefCase "CertifiedFieldItem on 40-item field 2 item 35" [preMany35, transitionD wMany35 postF0I1, inlineC f2Many.fBytes, certRouteD 0, B fpH, B grammarH] [gCertMany] (Returns (observationD 40 (toInteger (BS.length (f2Many.fItems !! 35))) True))
            , RefCase "reject: CertifiedFieldItem on fixed field 0" [preF0I0, transitionD wF0I0 postF0I1, inlineC f0.fBytes, certRouteD 0, B fpH, B grammarH] [grammarCertIn grammarH 1 (grammarCompleteD fxStd.fxTxId 0 f0)] Fails
            , RefCase "cost: CertifiedFieldItem on 40-item field 2 item 35" [preMany35, transitionD wMany35 postF0I1, inlineC f2Many.fBytes, certRouteD 0, B fpH, B grammarH] [gCertMany] (Returns (observationD 40 (toInteger (BS.length (f2Many.fItems !! 35))) True))
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.verify_canonical_decode_item_observation_v1.mint"
            (plam $ \args -> pverifyCanonicalDecodeItemObservationV1 # pat 0 args # pat 1 args # pat 2 args)
            [ ProbeCase "first item valid (header 1 + 40 = 41)" [transitionD wF0I0 postF0I1, srcF0, observationD 3 38 True] (Returns (proofD 3 True 41))
            , ProbeCase "continuing item valid (41 + 40 = 81)" [transitionD wF0I1 postF0I2, srcF0, observationD 3 38 True] (Returns (proofD 3 True 81))
            , ProbeCase "order invalid -> item_encoding_is_valid=False" [transitionD wBad7 postBad7Rej, srcBad7, observationD 3 101 False] (Returns (proofD 3 False 0))
            , ProbeCase "order invalid with negative item_length still returns False (not fail)" [transitionD wBad7 postBad7Rej, srcBad7, observationD 3 (-5) False] (Returns (proofD 3 False 0))
            , ProbeCase "field 2 oversized 16385 -> item_encoding_is_valid=False" [transitionD wOver2 postOver2Rej, srcOver2, observationD 1 16_385 True] (Returns (proofD 1 False 0))
            , ProbeCase "field 5 empty item -> item_encoding_is_valid=False" [transitionD wEmpty5Item postEmpty5ItemRej, srcEmpty5Item, observationD 2 0 True] (Returns (proofD 2 False 0))
            , ProbeCase "reject: empty_field_commitment source" [transitionD wF0I0 postF0I1, srcEmpty, observationD 3 38 True] Fails
            , ProbeCase "reject: first item with obs.item_count == 0" [transitionD wF0I0 postF0I1, srcF0, observationD 0 38 True] Fails
            , ProbeCase "reject: continuing item count mismatch" [transitionD wF0I1 postF0I2, srcF0, observationD 4 38 True] Fails
            , ProbeCase "reject: non-zero chunk_index" [transitionD (encodeFieldScanW fxStd.fxCompactCbor fxStd.fxWitnessSetCbor fxStd.fxLengthsCbor defaultCtxCbor 0 0 1 (-1) 0) postF0I1, srcF0, observationD 3 38 True] Fails
            , ProbeCase "cost: first item valid" [transitionD wF0I0 postF0I1, srcF0, observationD 3 38 True] (Returns (proofD 3 True 41))
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.verify_canonical_decode_item_successor_v1.mint"
            (plam $ \args -> pbool (pverifyCanonicalDecodeItemSuccessorV1 # pat 0 args # pat 1 args # pat 2 args # pat 3 args))
            [ ProbeCase "advance to next item in same field -> True" [preF0I0, transitionD wF0I0 postF0I1, srcF0, proofD 3 True 41] (Returns (boolD True))
            , ProbeCase "last item field 0 -> field 1 start -> True" [preF0I2, transitionD wF0I2 postF1I0, srcF0, proofD 3 True (fTotal f0)] (Returns (boolD True))
            , ProbeCase "last item field 8 -> CompactBinding -> True" [preF8Last, transitionD wF8Last postF8LastCB, srcF8, proofD 1 True (fTotal f8)] (Returns (boolD True))
            , ProbeCase "length mismatch on last item -> FieldPreimageLengthMismatch -> True" [preF8BadLen, transitionD wF8BadLen postF8BadLenRej, srcF8BadLen, proofD 1 True (fTotal f8)] (Returns (boolD True))
            , ProbeCase "illegal item width -> FieldItemWidthIllegal -> True" [preOver2, transitionD wOver2 postOver2Rej, srcOver2, proofD 1 False 0] (Returns (boolD True))
            , ProbeCase "wrong successor work_root -> False" [preF0I0, transitionD wF0I0 postF0I2, srcF0, proofD 3 True 41] (Returns (boolD False))
            , ProbeCase "wrong rejection phase (advancing instead of rejecting) -> False" [preF8BadLen, transitionD wF8BadLen postF8LastCB, srcF8BadLen, proofD 1 True (fTotal f8)] (Returns (boolD False))
            , ProbeCase "cost: last item field 8 -> CompactBinding" [preF8Last, transitionD wF8Last postF8LastCB, srcF8, proofD 1 True (fTotal f8)] (Returns (boolD True))
            ]
        , probeRefs
            ledger
            "vm_canonical_decode_v1.verify_canonical_decode_item_from_source_v1.mint"
            ( doorPort $ \mkDoor args ->
                pbool (pverifyCanonicalDecodeItemFromSourceV1 (mkDoor (pbytes 4 args)) (pat 0 args) (pat 1 args) (pat 2 args) (pat 3 args))
            )
            [ RefCase "field 0 item 0 -> item 1 -> True" [preF0I0, transitionD wF0I0 postF0I1, srcF0, inlineC f0.fBytes, B fpH] [] (Returns (boolD True))
            , RefCase "field 0 last item -> field 1 -> True" [preF0I2, transitionD wF0I2 postF1I0, srcF0, inlineC f0.fBytes, B fpH] [] (Returns (boolD True))
            , RefCase "field 8 last item -> CompactBinding -> True" [preF8Last, transitionD wF8Last postF8LastCB, srcF8, inlineC f8.fBytes, B fpH] [] (Returns (boolD True))
            , RefCase "field 8 length mismatch -> Terminal Rejected -> True" [preF8BadLen, transitionD wF8BadLen postF8BadLenRej, srcF8BadLen, inlineC f8.fBytes, B fpH] [] (Returns (boolD True))
            , RefCase "field 2 oversized -> FieldItemWidthIllegal -> True" [preOver2, transitionD wOver2 postOver2Rej, srcOver2, inlineC f2Oversized.fBytes, B fpH] [] (Returns (boolD True))
            , RefCase "field 5 empty item -> FieldItemWidthIllegal -> True" [preEmpty5Item, transitionD wEmpty5Item postEmpty5ItemRej, srcEmpty5Item, inlineC f5WithEmpty.fBytes, B fpH] [] (Returns (boolD True))
            , RefCase "field 7 bad order -> FieldItemWidthIllegal -> True" [preBad7, transitionD wBad7 postBad7Rej, srcBad7, inlineC f7BadOrder.fBytes, B fpH] [] (Returns (boolD True))
            , RefCase "inconsistent source (empty commitment) returns False (not fail)" [preF0I0, transitionD wF0I0 postF0I1, srcEmpty, inlineC f0.fBytes, B fpH] [] (Returns (boolD False))
            , RefCase "cost: field 0 item 0 -> item 1" [preF0I0, transitionD wF0I0 postF0I1, srcF0, inlineC f0.fBytes, B fpH] [] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_canonical_decode_v1.verify_canonical_decode_empty_semantics_v1.mint"
            (plam $ \args -> pbool (pverifyCanonicalDecodeEmptySemanticsV1 # pat 0 args # pat 1 args))
            [ ProbeCase "empty field 5 len=1 -> field 6 start -> True" [preF5Empty, transitionD wF5Empty postF6Start] (Returns (boolD True))
            , ProbeCase "empty field 8 len=1 -> CompactBinding -> True" [preF8Empty, transitionD wF8Empty postF8EmptyCB] (Returns (boolD True))
            , ProbeCase "empty field 5 len=5 -> FieldPreimageLengthMismatch -> True" [preF5EmptyBad, transitionD wF5EmptyBad postF5EmptyRej] (Returns (boolD True))
            , ProbeCase "non-empty field 0 -> False" [preF0I0, transitionD wF0I0 postF1I0] (Returns (boolD False))
            , ProbeCase "non-canonical indefinite witness returns False (not fail)" [preF5Empty, transitionD (encodeFieldScanWIndef fxStd.fxCompactCbor fxStd.fxWitnessSetCbor fxStd.fxLengthsCbor defaultCtxCbor 5 0 0 (-1) 0) postF6Start] (Returns (boolD False))
            , ProbeCase "wrong cursor (item_index=1) -> False" [preF5Empty, transitionD (encodeFieldScanW fxStd.fxCompactCbor fxStd.fxWitnessSetCbor fxStd.fxLengthsCbor defaultCtxCbor 5 1 0 (-1) 0) postF6Start] (Returns (boolD False))
            , ProbeCase "cost: empty field 5 -> field 6" [preF5Empty, transitionD wF5Empty postF6Start] (Returns (boolD True))
            ]
        , probeRefs
            ledger
            "vm_canonical_decode_v1.verify_canonical_decode.mint"
            ( doorPort $ \mkDoor args ->
                pbool (pverifyCanonicalDecode (mkDoor (pbytes 3 args)) (pat 0 args) (pat 1 args) (pat 2 args))
            )
            [ RefCase "NoAuxiliaryWitness empty field 5 -> True" [preF5Empty, transitionD wF5Empty postF6Start, noAuxD, B fpH] [] (Returns (boolD True))
            , RefCase "TransactionFieldItemWitness field 0 item 0 -> True" [preF0I0, transitionD wF0I0 postF0I1, fieldItemAuxD (inlineC f0.fBytes), B fpH] [] (Returns (boolD True))
            , RefCase "TransactionFieldItemWitness forced field 0 item 0 -> True" [preForcedF0, transitionD wForcedF0 postForcedF0I1, fieldItemAuxD (inlineC f0.fBytes), B fpH] [] (Returns (boolD True))
            , RefCase "TransactionFieldItemWitness field 8 last -> CompactBinding -> True" [preF8Last, transitionD wF8Last postF8LastCB, fieldItemAuxD (inlineC f8.fBytes), B fpH] [] (Returns (boolD True))
            , RefCase "TransactionFieldItemWitness field 7 bad order -> FieldItemWidthIllegal -> True" [preBad7, transitionD wBad7 postBad7Rej, fieldItemAuxD (inlineC f7BadOrder.fBytes), B fpH] [] (Returns (boolD True))
            , RefCase "unsupported auxiliary constructor -> False" [preF0I0, transitionD wF0I0 postF0I1, otherAuxD, B fpH] [] (Returns (boolD False))
            , RefCase "reject: malformed witness fails even on unsupported aux" [preF0I0, transitionD "\xff" postF0I1, otherAuxD, B fpH] [] Fails
            , RefCase "reject: TransactionFieldItemWitness with non-canonical witness fails" [preF0I0, transitionD (encodeFieldScanWIndef fxStd.fxCompactCbor fxStd.fxWitnessSetCbor fxStd.fxLengthsCbor defaultCtxCbor 0 0 0 (-1) 0) postF0I1, fieldItemAuxD (inlineC f0.fBytes), B fpH] [] Fails
            , RefCase "cost: TransactionFieldItemWitness field 0 item 0" [preF0I0, transitionD wF0I0 postF0I1, fieldItemAuxD (inlineC f0.fBytes), B fpH] [] (Returns (boolD True))
            ]
        ]
