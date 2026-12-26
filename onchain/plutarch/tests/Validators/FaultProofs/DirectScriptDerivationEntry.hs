{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for the @direct_script_derivation@ entry batch
(P028 @script_integrity_hash_mismatch@ + P034 @receive_purpose_language@ +
byte-identical @direct_script_derivation/step_01.main@) against the Aiken build.
-}
module Validators.FaultProofs.DirectScriptDerivationEntry (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Word (Word8)
import Kernels.NativeTxSupport (blake, fieldOf, grammarCheckpoint, grammarDigest, inlineC, walkCheckpoint, walkDigest)
import Midgard.FaultProof.ReceivePurposeLanguage (receivePurposePlutusV3ForbiddenReasonTag)
import Midgard.FaultProof.ScriptIntegrityHashMismatch (scriptIntegrityHashMismatchReasonTag)
import Midgard.Lib.ScriptLanguageViews (canonicalCostModelView, emptyScriptIntegrityHash)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Closing (..),
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  finalizeCases,
  none,
  purposeCases,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

-- Protocol identities & helpers -----------------------------------------------

sihCat4, rplCat4 :: [Word8]
sihCat4 = [0, 0, 0, 0x39]
rplCat4 = [0, 0, 0, 0x3a]

otherHash :: ByteString
otherHash = hash28 0x56

scriptHashA :: ByteString
scriptHashA = hash28 0x33

rootA :: ByteString
rootA = bytes 32 0x44

-- | Independent Haskell model of @expected_script_integrity_hash@.
expectedSihM :: ByteString -> Integer -> ByteString
expectedSihM redHash = \case
  0 -> emptyScriptIntegrityHash
  1 -> blake ("\x82\x58\x20" <> redHash <> "\xa1\x02" <> canonicalCostModelView)
  2 -> blake ("\x82\x58\x20" <> redHash <> "\xa1\x18\x80" <> canonicalCostModelView)
  3 -> blake ("\x82\x58\x20" <> redHash <> "\xa2\x02" <> canonicalCostModelView <> "\x18\x80" <> canonicalCostModelView)
  b -> error ("invalid bitmap: " <> show b)

-- | Wire constructors matching Aiken types.
sourceBoundD :: Data -> Data -> ByteString -> Data
sourceBoundD subj hdr compact = Constr 0 [subj, hdr, B compact]

boundV1D :: Data -> ByteString -> Bool -> ByteString -> Data
boundV1D subj compact netMismatch preRoot =
  Constr 0 [subj, B compact, Constr 0 [boolD netMismatch], B preRoot]

sourceIndexD :: ByteString -> Integer -> Data
sourceIndexD r n = Constr 0 [B r, I n]

boundIndexD :: Data -> Data -> Data
boundIndexD b idx = Constr 0 [b, idx]

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD b fieldIdx phaseTag cpHash = Constr 0 [b, I fieldIdx, Constr phaseTag [], B cpHash]

factsD :: Integer -> Data -> Bool -> Data
factsD bitmap probeOpt reached = Constr 0 [I bitmap, probeOpt, boolD reached]

allPurposesStateD :: Data -> Data -> Data -> Bool -> Data
allPurposesStateD cur srcIdx fcts comp = Constr 0 [cur, srcIdx, fcts, boolD comp]

coordD :: Integer -> Integer -> Data
coordD k i = Constr 0 [I k, I i]

purposeV1D :: Data -> ByteString -> Data
purposeV1D coord sh = Constr 0 [coord, B sh, B sh]

sourceV1D :: Integer -> ByteString -> Data
sourceV1D lang sh = Constr 0 [I 6, I 2, B "\x02", I lang, B sh, I 8, B rootA]

selectionV1D :: Data -> Data -> Data -> Data -> Data
selectionV1D b srcIdx coord purpOpt = Constr 0 [b, srcIdx, coord, purpOpt]

sourceSelectionV1D :: Data -> Data -> Data
sourceSelectionV1D sel srcOpt = Constr 0 [sel, srcOpt]

decisionV1D :: Data -> Bool -> Data
decisionV1D auth missing = Constr 0 [auth, boolD missing]

claimContextD :: Data -> Data -> Data
claimContextD bi obs = Constr 0 [bi, obs, Constr 0 []]

finalStateD :: Data -> Data -> Data
finalStateD ctx claim = Constr 0 [ctx, claim]

-- Reasons
rSihMismatch :: Data
rSihMismatch = Constr scriptIntegrityHashMismatchReasonTag []

rReceiveForbidden :: Integer -> Integer -> Data
rReceiveForbidden k i = Constr receivePurposePlutusV3ForbiddenReasonTag [I k, I i]

rPlutusFailed :: Integer -> Integer -> Data
rPlutusFailed k i = Constr 41 [I k, I i]

rValueNotPreserved, rNetworkIdMismatch :: Data
rValueNotPreserved = Constr 46 []
rNetworkIdMismatch = Constr 5 []

rOutputBelowMinAda, rUnusedRedeemer :: Integer -> Data
rOutputBelowMinAda i = Constr 45 [I i]
rUnusedRedeemer i = Constr 34 [I i]

rRedeemerMissing :: Integer -> Integer -> Data
rRedeemerMissing k i = Constr 32 [I k, I i]

-- | Simple redeemer witness item CBOR (array of 4: tag=6 Receive, idx=0, data=00, exunits=[1,2]).
receiveRedeemerItem :: ByteString
receiveRedeemerItem = "\x84\x06\x00\x41\x00\x82\x01\x02"

-- | Initial walk checkpoint digest for field 0 (spend inputs).
initialSpendWalkHash :: ByteString -> [ByteString] -> ByteString
initialSpendWalkHash tid items =
  let raw = fieldOf items
      n = toInteger (length items)
      hdrLen = if n < 24 then 1 else if n < 256 then 2 else 3
   in walkDigest (walkCheckpoint tid 0 (toInteger (BS.length raw)) n 0 hdrLen)

-- | Initial grammar checkpoint digest for field 8 (redeemers).
initialRedeemerGrammarHash :: ByteString -> [ByteString] -> ByteString
initialRedeemerGrammarHash tid items =
  let raw = fieldOf items
      n = toInteger (length items)
      hdrLen = if n < 24 then 1 else if n < 256 then 2 else 3
   in grammarDigest (grammarCheckpoint tid 8 (blake raw) (toInteger (BS.length raw)) n 0 hdrLen)

diffValidator :: Ledger -> Text -> [Case] -> [Case] -> TestTree
diffValidator ledger title spendCases elseCases =
  testGroup
    (show title)
    [ differentialPort ledger (title <> ".spend") spendCases
    , differentialPort ledger (title <> ".else") elseCases
    ]

-- Tests -----------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "direct_script_derivation entry batch (P028 + P034)"
    [ scriptIntegrityHashMismatchTests ledger
    , directScriptDerivationStep01AliasTests ledger
    , receivePurposeLanguageTests ledger
    ]

-- 1. P028: script_integrity_hash_mismatch -------------------------------------

scriptIntegrityHashMismatchTests :: Ledger -> TestTree
scriptIntegrityHashMismatchTests ledger =
  testGroup
    "script_integrity_hash_mismatch (P028)"
    [ diffValidator
        ledger
        "fraud_proofs/script_integrity_hash_mismatch/step_01.main"
        (step01Cases sihCat4)
        (purposeCases (step1Params threadCs))
    , diffValidator
        ledger
        "fraud_proofs/script_integrity_hash_mismatch/family_entry.main"
        sihFamilyEntryCases
        (purposeCases (sihEntryParams threadCs))
    , diffValidator
        ledger
        "fraud_proofs/script_integrity_hash_mismatch/terminal.main"
        sihTerminalCases
        (purposeCases (sihTerminalParams roles))
    ]

-- Byte-identical alias verification for direct_script_derivation/step_01.main
directScriptDerivationStep01AliasTests :: Ledger -> TestTree
directScriptDerivationStep01AliasTests ledger =
  diffValidator
    ledger
    "fraud_proofs/direct_script_derivation/step_01.main"
    (step01Cases rplCat4)
    (purposeCases (step1Params threadCs))

-- Shared step_01 cases --------------------------------------------------------

step01Cases :: [Word8] -> [Case]
step01Cases cat4 =
  [ spend params "AcceptedSource: direct phas -> SourceBoundV1" Accept accTx (wrapSource (acceptedSourceArg accIncl))
  , spend params "AcceptedSource: published chunk -> SourceBoundV1" Accept chunkTx (wrapSource (acceptedSourceArg chunkIncl))
  , spend params "AcceptedSource: ignores prior thread state (Some)" Accept accWithPriorTx (wrapSource (acceptedSourceArg accWithPriorIncl))
  , spend params "AcceptedSource: wrong next_step_hash refused" Reject accWrongNextTx (wrapSource (acceptedSourceArg accWrongNextIncl))
  , spend params "AcceptedSource: forged compact_cbor in SourceBoundV1 refused" Reject accForgedCompactTx (wrapSource (acceptedSourceArg accForgedCompactIncl))
  , spend params "AcceptedSource: validity_code == 1 refused" Reject accInvalidCodeTx (wrapSource (acceptedSourceArg accInvalidCodeIncl))
  , spend params "ForcedSource: valid leaf -> SourceBoundV1" Accept forcedValidTx (wrapSource forcedValidSrc)
  , spend params "ForcedSource: rejected leaf (ScriptIntegrityHashMismatch) -> SourceBoundV1" Accept forcedRejTx (wrapSource forcedRejSrc)
  , spend params "ForcedSource: wrong next_step_hash refused" Reject forcedWrongNextTx (wrapSource forcedWrongNextSrc)
  , spend params "ForcedSource: forged compact_cbor in SourceBoundV1 refused" Reject forcedForgedCompactTx (wrapSource forcedForgedCompactSrc)
  , spend params "ForcedSource: header forced root mismatch refused" Reject forcedBadRootTx (wrapSource forcedBadRootSrc)
  , spend params "ForcedSource: header forced count mismatch refused" Reject forcedBadCountTx (wrapSource forcedBadCountSrc)
  , spend params "ForcedSource: wrong header (not thread's) refused" Reject forcedWrongHeaderTx (wrapSource forcedWrongHeaderSrc)
  , spend params "ForcedSource: swapped key/value in membership refused" Reject forcedSwappedTx (wrapSource forcedSwappedSrc)
  , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only field 0 (source) is read; trailing field is unread and reaches no output") accTx (Constr 1 [Constr 0 [acceptedSourceArg accIncl, I 7]])
  , spend params "ShapeOnly: Args wrong constructor tag" (ShapeOnly "one-constructor Args record has no arm to select; field 0 (source) is still checked") accTx (Constr 1 [Constr 1 [acceptedSourceArg accIncl]])
  ]
    <> continueCases "AcceptedSource" params threadCs accName accTx (acceptedContinueRed tfBase txPhasRoot wrapSource)
    <> cancelCases step1Params accName none
  where
    params = step1Params threadCs
    wrapSource s = Constr 1 [Constr 0 [s]]

    tfBase = mkTxFixture baseBody
    txPhasRoot = singleLeafRoot tfBase.tfTxId tfBase.tfNormalSource
    hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 1_500 44 155_381
    accName = threadNameFor cat4 hdrAcc
    accExpected = sourceBoundD (acceptedSubject tfBase.tfTxId) hdrAcc tfBase.tfCompactNormal

    (accTx, accIncl) = acceptedBlockTx cat4 hdrAcc tfBase txPhasRoot none accExpected
    (chunkTx, chunkIncl) = acceptedChunkedBlockTx cat4 hdrAcc tfBase txPhasRoot none accExpected
    (accWithPriorTx, accWithPriorIncl) = acceptedBlockTx cat4 hdrAcc tfBase txPhasRoot (some (I 42)) accExpected
    accWrongNextTx = accTx {outputs = [nextOut otherHash accName (stepDatum (some accExpected))]}
    accWrongNextIncl = accIncl
    (accForgedCompactTx, accForgedCompactIncl) = acceptedBlockTx cat4 hdrAcc tfBase txPhasRoot none (sourceBoundD (acceptedSubject tfBase.tfTxId) hdrAcc tfBase.tfCompactForced)

    tfBadCode = mkTxFixture baseBody {bValidityCode = 1}
    badCodePhasRoot = singleLeafRoot tfBadCode.tfTxId tfBadCode.tfNormalSource
    hdrBadCode = headerDataFor badCodePhasRoot 1 emptyRoot 0 1_500 44 155_381
    (accInvalidCodeTx, accInvalidCodeIncl) = acceptedBlockTx cat4 hdrBadCode tfBadCode badCodePhasRoot none (sourceBoundD (acceptedSubject tfBadCode.tfTxId) hdrBadCode tfBadCode.tfCompactNormal)

    -- Forced leaves
    key0 = Constr 0 [B (bytes 32 0x74), I 17]
    srcKey0 = serialise key0
    leafValid = forcedLeaf tfBase Nothing
    (fRootValid, fMemValid) = forcedMembership key0 leafValid
    hdrForcedValid = headerDataFor emptyRoot 0 fRootValid 1 1_500 44 155_381
    fNameValid = threadNameFor cat4 hdrForcedValid
    fExpValid = sourceBoundD (forcedSubject tfBase.tfTxId srcKey0 Nothing) hdrForcedValid tfBase.tfCompactForced
    (forcedValidTx, forcedValidSrc) = forcedContinueTx cat4 hdrForcedValid fMemValid none fExpValid

    leafRej = forcedLeaf tfBase (Just rSihMismatch)
    (fRootRej, fMemRej) = forcedMembership key0 leafRej
    hdrForcedRej = headerDataFor emptyRoot 0 fRootRej 1 1_500 44 155_381
    fExpRej = sourceBoundD (forcedSubject tfBase.tfTxId srcKey0 (Just rSihMismatch)) hdrForcedRej tfBase.tfCompactForced
    (forcedRejTx, forcedRejSrc) = forcedContinueTx cat4 hdrForcedRej fMemRej none fExpRej

    forcedWrongNextTx = forcedValidTx {outputs = [nextOut otherHash fNameValid (stepDatum (some fExpValid))]}
    forcedWrongNextSrc = forcedSourceArg 0 0 hdrForcedValid fMemValid
    (forcedForgedCompactTx, forcedForgedCompactSrc) = forcedContinueTx cat4 hdrForcedValid fMemValid none (sourceBoundD (forcedSubject tfBase.tfTxId srcKey0 Nothing) hdrForcedValid tfBase.tfCompactNormal)

    hdrBadRoot = headerDataFor emptyRoot 0 (bytes 32 0xaa) 1 1_500 44 155_381
    (forcedBadRootTx, forcedBadRootSrc) = forcedContinueTx cat4 hdrBadRoot fMemValid none (sourceBoundD (forcedSubject tfBase.tfTxId srcKey0 Nothing) hdrBadRoot tfBase.tfCompactForced)

    -- Header commits forced_transactions_root with count=1 while forced_transaction_count=2
    hdrBadCount = case hdrForcedValid of
      Constr 0 fs -> Constr 0 (take 10 fs <> [I 2] <> drop 11 fs)
      _ -> error "header"
    (forcedBadCountTx, forcedBadCountSrc) = forcedContinueTx cat4 hdrBadCount fMemValid none (sourceBoundD (forcedSubject tfBase.tfTxId srcKey0 Nothing) hdrBadCount tfBase.tfCompactForced)

    forcedWrongHeaderTx = forcedValidTx
    forcedWrongHeaderSrc = forcedSourceArg 0 0 hdrBadCount fMemValid

    hdrSwapped = headerDataFor emptyRoot 0 (singleLeafRoot (serialise leafValid) (serialise key0)) 1 1_500 44 155_381
    fMemBadSwap = Constr 0 [B (singleLeafRoot (serialise leafValid) (serialise key0)), key0, leafValid, List []]
    (forcedSwappedTx, forcedSwappedSrc) = forcedContinueTx cat4 hdrSwapped fMemBadSwap none fExpValid

-- P028 family_entry cases -----------------------------------------------------

sihEntryParams :: CurrencySymbol -> [Data]
sihEntryParams thread = [B scanHash, B nextHash, B (symbolBytes thread), B fpPolicy]

sihFamilyEntryCases :: [Case]
sihFamilyEntryCases =
  [ spend params "non-empty spends (normal) -> spend_scan_hash (complete=False)" Accept nonEmptyTx (entryRed 0 0 spendOpening)
  , spend params "empty spends (normal) -> mint_grammar_hash (complete=True)" Accept emptySpendsTx (entryRed 0 0 emptyOpening)
  , spend params "non-empty spends (forced source_kind=1) -> spend_scan_hash" Accept forcedNonEmptyTx (entryRed 0 0 forcedSpendOpening)
  , spend params "non-empty spends routed to mint_grammar_hash refused" Reject nonEmptyWrongRouteTx (entryRed 0 0 spendOpening)
  , spend params "empty spends routed to spend_scan_hash refused" Reject emptyWrongRouteTx (entryRed 0 0 emptyOpening)
  , spend params "forged probe = Some(hash) refused" Reject forgedProbeTx (entryRed 0 0 spendOpening)
  , spend params "forged language_bitmap = 1 refused" Reject forgedBitmapTx (entryRed 0 0 spendOpening)
  , spend params "forged source_index refused" Reject forgedIdxTx (entryRed 0 0 spendOpening)
  , spend params "opening with wrong compact bytes refused" Reject nonEmptyTx (entryRed 0 0 (bodyOpening tfEmpty.tfCompactNormal (inlineC (tfNonEmpty.tfFields !! 0))))
  , spend params "witness opening (tag 1) under body anchor refused" Reject nonEmptyTx (entryRed 0 0 (witnessOpening tfNonEmpty.tfCompactNormal tfNonEmpty.tfWitnessSetData (inlineC (tfNonEmpty.tfFields !! 0))))
  , spend params "thread with None state refused" Reject (nonEmptyTx {inputs = [threadIn tName (stepDatum none)]}) (entryRed 0 0 spendOpening)
  , spend params "Args wrong constructor tag refused" Reject nonEmptyTx (Constr 1 [Constr 1 [I 0, I 0, spendOpening]])
  , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only input_index, output_index and opening are read; trailing field is unread") nonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, spendOpening, I 9]])
  ]
    <> continueCases "family_entry" params threadCs tName nonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in entryRed i o spendOpening)
    <> cancelCases sihEntryParams tName (some biNonEmpty)
  where
    params = sihEntryParams threadCs
    entryRed i o op = Constr 1 [Constr 0 [I i, I o, op]]
    tName = BS.pack sihCat4 <> bytes 28 0x61
    srcIdx = sourceIndexD (singleLeafRoot scriptHashA (serialise (sourceV1D 3 scriptHashA))) 1

    tfNonEmpty = mkTxFixture baseBody
    biNonEmpty = boundIndexD (boundV1D (acceptedSubject tfNonEmpty.tfTxId) tfNonEmpty.tfCompactNormal False rootA) srcIdx
    spendOpening = bodyOpening tfNonEmpty.tfCompactNormal (inlineC (tfNonEmpty.tfFields !! 0))
    openNonEmpty =
      allPurposesStateD
        (cursorD (boundV1D (acceptedSubject tfNonEmpty.tfTxId) tfNonEmpty.tfCompactNormal False rootA) 0 1 (initialSpendWalkHash tfNonEmpty.tfTxId baseBody.bInputs))
        srcIdx
        (factsD 0 none False)
        False

    tfEmpty = mkTxFixture baseBody {bInputs = []}
    biEmpty = boundIndexD (boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA) srcIdx
    emptyOpening = bodyOpening tfEmpty.tfCompactNormal (inlineC (tfEmpty.tfFields !! 0))
    openEmpty =
      allPurposesStateD
        (cursorD (boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA) 0 1 (initialSpendWalkHash tfEmpty.tfTxId []))
        srcIdx
        (factsD 0 none False)
        True

    biForced = boundIndexD (boundV1D (forcedSubject tfNonEmpty.tfTxId "\x00" Nothing) tfNonEmpty.tfCompactForced False rootA) srcIdx
    forcedSpendOpening = bodyOpening tfNonEmpty.tfCompactForced (inlineC (tfNonEmpty.tfFields !! 0))
    openForced =
      allPurposesStateD
        (cursorD (boundV1D (forcedSubject tfNonEmpty.tfTxId "\x00" Nothing) tfNonEmpty.tfCompactForced False rootA) 0 1 (initialSpendWalkHash tfNonEmpty.tfTxId baseBody.bInputs))
        srcIdx
        (factsD 0 none False)
        False

    mkTx inSt target outSt =
      emptyTx
        { inputs = [threadIn tName (stepDatum (some inSt))]
        , outputs = [nextOut target tName (stepDatum (some outSt))]
        , signatories = [prover]
        }

    nonEmptyTx = mkTx biNonEmpty scanHash openNonEmpty
    emptySpendsTx = mkTx biEmpty nextHash openEmpty
    forcedNonEmptyTx = mkTx biForced scanHash openForced
    nonEmptyWrongRouteTx = mkTx biNonEmpty nextHash openNonEmpty
    emptyWrongRouteTx = mkTx biEmpty scanHash openEmpty
    forgedProbeTx =
      mkTx
        biNonEmpty
        scanHash
        (allPurposesStateD (cursorD (boundV1D (acceptedSubject tfNonEmpty.tfTxId) tfNonEmpty.tfCompactNormal False rootA) 0 1 (initialSpendWalkHash tfNonEmpty.tfTxId baseBody.bInputs)) srcIdx (factsD 0 (some (B scriptHashA)) False) False)
    forgedBitmapTx =
      mkTx
        biNonEmpty
        scanHash
        (allPurposesStateD (cursorD (boundV1D (acceptedSubject tfNonEmpty.tfTxId) tfNonEmpty.tfCompactNormal False rootA) 0 1 (initialSpendWalkHash tfNonEmpty.tfTxId baseBody.bInputs)) srcIdx (factsD 1 none False) False)
    forgedIdxTx =
      mkTx
        biNonEmpty
        scanHash
        (allPurposesStateD (cursorD (boundV1D (acceptedSubject tfNonEmpty.tfTxId) tfNonEmpty.tfCompactNormal False rootA) 0 1 (initialSpendWalkHash tfNonEmpty.tfTxId baseBody.bInputs)) (sourceIndexD emptyRoot 0) (factsD 0 none False) False)

-- P028 terminal cases ---------------------------------------------------------

sihTerminalParams :: Roles -> [Data]
sihTerminalParams r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

sihTerminalCases :: [Case]
sihTerminalCases =
  [ -- Wrongful acceptance, normal (A-N)
    fin "A-N: arbitrary SIH with bitmap 3 convicts" Accept (mkState accSubj tfArb 3 2 True) tfArb.tfWitnessSetCbor
  , fin "A-N: honest SIH(3) with bitmap 3 refused" Reject (mkState accSubj tfHon3 3 2 True) tfHon3.tfWitnessSetCbor
  , fin "A-N: honest SIH(1) missing MidgardV1 with bitmap 3 convicts" Accept (mkState accSubj tfHon1 3 2 True) tfHon1.tfWitnessSetCbor
  , fin "A-N: honest SIH(2) missing PlutusV3 with bitmap 3 convicts" Accept (mkState accSubj tfHon2 3 2 True) tfHon2.tfWitnessSetCbor
  , fin "A-N: honest SIH(0) with bitmap 3 convicts" Accept (mkState accSubj tfHon0 3 2 True) tfHon0.tfWitnessSetCbor
  , fin "A-N: honest SIH(1) with bitmap 1 refused" Reject (mkState accSubj tfHon1 1 2 True) tfHon1.tfWitnessSetCbor
  , fin "A-N: honest SIH(2) with bitmap 2 refused" Reject (mkState accSubj tfHon2 2 2 True) tfHon2.tfWitnessSetCbor
  , fin "A-N: honest SIH(0) with bitmap 0 refused" Reject (mkState accSubj tfHon0 0 2 True) tfHon0.tfWitnessSetCbor
  , fin "A-N: arbitrary SIH with bitmap 0 convicts" Accept (mkState accSubj tfArb 0 2 True) tfArb.tfWitnessSetCbor
  , -- Wrongful acceptance, forced (A-F)
    fin "A-F: arbitrary SIH with bitmap 0 convicts" Accept (mkForcedState Nothing False tfArb 0 2 True) tfArb.tfWitnessSetCbor
  , fin "A-F: honest SIH(0) with bitmap 0 refused" Reject (mkForcedState Nothing False tfHon0 0 2 True) tfHon0.tfWitnessSetCbor
  , fin "A-F: honest SIH(1) with bitmap 0 convicts" Accept (mkForcedState Nothing False tfHon1 0 2 True) tfHon1.tfWitnessSetCbor
  , -- Wrongful rejection, forced (R-F)
    fin "R-F: ScriptIntegrityHashMismatch when no mismatch (honest SIH(0)) convicts" Accept (mkForcedState (Just rSihMismatch) False tfHon0 0 2 True) tfHon0.tfWitnessSetCbor
  , fin "R-F: ScriptIntegrityHashMismatch when mismatch holds refused" Reject (mkForcedState (Just rSihMismatch) False tfArb 0 2 True) tfArb.tfWitnessSetCbor
  , fin "R-F: later reason (ValueNotPreserved) with mismatch convicts" Accept (mkForcedState (Just rValueNotPreserved) False tfArb 0 2 True) tfArb.tfWitnessSetCbor
  , fin "R-F: later reason (ValueNotPreserved) without mismatch refused" Reject (mkForcedState (Just rValueNotPreserved) False tfHon0 0 2 True) tfHon0.tfWitnessSetCbor
  , fin "R-F: later reason (ReceivePurposePlutusV3Forbidden) with mismatch convicts" Accept (mkForcedState (Just (rReceiveForbidden 3 0)) False tfArb 0 2 True) tfArb.tfWitnessSetCbor
  , fin "R-F: earlier reason (UnusedRedeemer) with mismatch refused" Reject (mkForcedState (Just (rUnusedRedeemer 0)) False tfArb 0 2 True) tfArb.tfWitnessSetCbor
  , fin "R-F: earlier reason (NetworkIdMismatch, body_network_mismatch=False) refused" Reject (mkForcedState (Just rNetworkIdMismatch) False tfArb 0 2 True) tfArb.tfWitnessSetCbor
  , fin "R-F: earlier reason (NetworkIdMismatch, body_network_mismatch=True) refused" Reject (mkForcedState (Just rNetworkIdMismatch) True tfArb 0 2 True) tfArb.tfWitnessSetCbor
  , -- Guards & boundary refusals
    fin "refuses well-formed uncommitted witness_set_compact_cbor" Reject (mkState accSubj tfArb 3 2 True) ("\x83\x58\x20" <> rootA <> "\x58\x20" <> rootA <> "\x58\x20" <> rootA)
  , fin "refuses malformed witness_set_compact_cbor" Reject (mkState accSubj tfArb 3 2 True) (bytes 103 0x00)
  , fin "refuses unfinished walk (complete = False)" Reject (mkState accSubj tfArb 3 2 False) tfArb.tfWitnessSetCbor
  , fin "refuses wrong cursor field_index (0 instead of 2)" Reject (mkState accSubj tfArb 3 0 True) tfArb.tfWitnessSetCbor
  , fin "refuses wrong cursor field_index (5 instead of 2)" Reject (mkState accSubj tfArb 3 5 True) tfArb.tfWitnessSetCbor
  , fin "refuses invalid language_bitmap 4" Reject (mkState accSubj tfArb 4 2 True) tfArb.tfWitnessSetCbor
  , fin "refuses invalid language_bitmap -1" Reject (mkState accSubj tfArb (-1) 2 True) tfArb.tfWitnessSetCbor
  , fin "refuses non-canonical subject (version 2)" Reject (mkState (const (Constr 0 [I 2, I 0, I 0, B tfArb.tfTxId, B "", none])) tfArb 3 2 True) tfArb.tfWitnessSetCbor
  , fin "refuses normal source_kind with forced 0x83 compact_cbor" Reject (allPurposesStateD (cursorD (boundV1D (acceptedSubject tfArb.tfTxId) tfArb.tfCompactForced False rootA) 2 1 rootA) srcIdx (factsD 3 none False) True) tfArb.tfWitnessSetCbor
  , -- Open submitter (no prover signature required on finalize)
    spend params "finalize open to any submitter (no signatories)" Accept baseFinTx (termRed (inputAt baseFinTx) (outputAtAddr roles.proofAddress baseFinTx) baseFpIdx tfArb.tfWitnessSetCbor)
  , -- ShapeOnly
    spend params "ShapeOnly: Continue with extra field" (ShapeOnly "only field 0 (Args) is read; extra field is unread") baseFinTx (Constr 1 [Constr 0 [I (inputAt baseFinTx), I (outputAtAddr roles.proofAddress baseFinTx), I baseFpIdx, B tfArb.tfWitnessSetCbor], I 9])
  , spend params "ShapeOnly: Args with extra 5th field" (ShapeOnly "only the 4 fields of Args are read; trailing field is unread") baseFinTx (Constr 1 [Constr 0 [I (inputAt baseFinTx), I (outputAtAddr roles.proofAddress baseFinTx), I baseFpIdx, B tfArb.tfWitnessSetCbor, I 9]])
  ]
    <> finalizeChecks params tName (some baseConvictState) [] (\i o m -> termRed i o m tfArb.tfWitnessSetCbor)
    <> cancelCases (\t -> sihTerminalParams roles {threadPolicy = t}) tName (some baseConvictState)
  where
    params = sihTerminalParams roles
    tName = BS.pack sihCat4 <> bytes 28 0x62
    srcIdx = sourceIndexD emptyRoot 0

    redHash = blake (fieldOf [])
    tfArb = mkTxFixture baseBody {bScriptIntegrityHash = nonEmptySih}
    tfHon0 = mkTxFixture baseBody {bScriptIntegrityHash = expectedSihM redHash 0}
    tfHon1 = mkTxFixture baseBody {bScriptIntegrityHash = expectedSihM redHash 1}
    tfHon2 = mkTxFixture baseBody {bScriptIntegrityHash = expectedSihM redHash 2}
    tfHon3 = mkTxFixture baseBody {bScriptIntegrityHash = expectedSihM redHash 3}

    accSubj tf = acceptedSubject tf.tfTxId
    mkState mkSubj tf bitmap fIdx comp =
      allPurposesStateD
        (cursorD (boundV1D (mkSubj tf) tf.tfCompactNormal False rootA) fIdx 1 rootA)
        srcIdx
        (factsD bitmap none False)
        comp
    mkForcedState mReason netMis tf bitmap fIdx comp =
      allPurposesStateD
        (cursorD (boundV1D (forcedSubject tf.tfTxId "\x00" mReason) tf.tfCompactForced netMis rootA) fIdx 1 rootA)
        srcIdx
        (factsD bitmap none False)
        comp

    baseConvictState = mkState accSubj tfArb 3 2 True
    baseFinTx = finalizeBaseTx tName (some baseConvictState) []
    baseFpIdx = redeemerAt baseFinTx (Minting roles.proofPolicy)
    termRed i o m wits = Constr 1 [Constr 0 [I i, I o, I m, B wits]]
    fin label expect st wits =
      let tx = finalizeBaseTx tName (some st) []
       in spend params label expect tx (termRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) wits)

-- 2. P034: receive_purpose_language -------------------------------------------

receivePurposeLanguageTests :: Ledger -> TestTree
receivePurposeLanguageTests ledger =
  testGroup
    "receive_purpose_language (P034)"
    [ diffValidator
        ledger
        "fraud_proofs/receive_purpose_language/family_entry.main"
        rplFamilyEntryCases
        (purposeCases (rplEntryParams threadCs))
    , diffValidator
        ledger
        "fraud_proofs/receive_purpose_language/lookup.main"
        rplLookupCases
        (purposeCases (rplLookupParams threadCs))
    , diffValidator
        ledger
        "fraud_proofs/receive_purpose_language/terminal.main"
        (finalizeCases rplClosing <> cancelCases (\t -> rplTerminalParams roles {threadPolicy = t}) rplTermName (some rplBaseConvict))
        (purposeCases (rplTerminalParams roles))
    ]

-- P034 family_entry cases -----------------------------------------------------

rplEntryParams :: CurrencySymbol -> [Data]
rplEntryParams thread = [B scanHash, B terminalHash, B (symbolBytes thread)]

rplFamilyEntryCases :: [Case]
rplFamilyEntryCases =
  [ spend params "Observe -> receive_start_hash with unchanged BoundIndexV1" Accept obsTx (obsRed 0 0)
  , spend params "Observe routed to terminal_hash refused" Reject obsWrongHashTx (obsRed 0 0)
  , spend params "Observe altering BoundIndexV1 refused" Reject obsAlteredTx (obsRed 0 0)
  , spend params "Contradict non-receive kind (0, 0) -> terminal_hash ImpossiblePurpose" Accept contrKindTx (contrRed 0 0)
  , spend params "Contradict negative receive index (3, -1) -> terminal_hash ImpossiblePurpose" Accept contrNegTx (contrRed 0 0)
  , spend params "Contradict valid receive coordinate (3, 0) refused" Reject contrValidRecvTx (contrRed 0 0)
  , spend params "Contradict with accepted subject (None reason) refused" Reject contrNoneReasonTx (contrRed 0 0)
  , spend params "Contradict with another reason (ValueNotPreserved) refused" Reject contrOtherReasonTx (contrRed 0 0)
  , spend params "Contradict routed to receive_start_hash refused" Reject contrWrongHashTx (contrRed 0 0)
  , spend params "Contradict altering FinalStateV1 claim (NotRequired) refused" Reject contrAlteredTx (contrRed 0 0)
  , spend params "thread with None state refused" Reject (obsTx {inputs = [threadIn tName (stepDatum none)]}) (obsRed 0 0)
  , spend params "invalid ActionV1 tag 2 refused" Reject obsTx (Constr 1 [Constr 2 [I 0, I 0]])
  , spend params "ShapeOnly: Observe extra trailing field" (ShapeOnly "only input_index and output_index are read") obsTx (Constr 1 [Constr 0 [I 0, I 0, I 9]])
  ]
    <> continueCases "Observe" params threadCs tName obsTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in obsRed i o)
    <> cancelCases rplEntryParams tName (some biAcc)
  where
    params = rplEntryParams threadCs
    tName = BS.pack rplCat4 <> bytes 28 0x71
    obsRed i o = Constr 1 [Constr 0 [I i, I o]]
    contrRed i o = Constr 1 [Constr 1 [I i, I o]]

    srcEmpty = sourceIndexD emptyRoot 0
    srcOne = sourceIndexD (singleLeafRoot scriptHashA (serialise (sourceV1D 3 scriptHashA))) 1
    biOf mReason idx = boundIndexD (boundV1D (maybe (acceptedSubject rootA) (forcedSubject rootA "\x00" . Just) mReason) "" False rootA) idx

    biAcc = biOf Nothing srcEmpty
    biKind0 = biOf (Just (rReceiveForbidden 0 0)) srcEmpty
    biNeg = biOf (Just (rReceiveForbidden 3 (-1))) srcEmpty
    biValidRecv = biOf (Just (rReceiveForbidden 3 0)) srcEmpty
    biOther = biOf (Just rValueNotPreserved) srcEmpty

    contrExpected bi k i = finalStateD (claimContextD bi none) (Constr 1 [coordD k i])
    mkTx inSt target outSt =
      emptyTx
        { inputs = [threadIn tName (stepDatum (some inSt))]
        , outputs = [nextOut target tName (stepDatum (some outSt))]
        , signatories = [prover]
        }

    obsTx = mkTx biAcc scanHash biAcc
    obsWrongHashTx = mkTx biAcc terminalHash biAcc
    obsAlteredTx = mkTx biAcc scanHash (biOf Nothing srcOne)
    contrKindTx = mkTx biKind0 terminalHash (contrExpected biKind0 0 0)
    contrNegTx = mkTx biNeg terminalHash (contrExpected biNeg 3 (-1))
    contrValidRecvTx = mkTx biValidRecv terminalHash (contrExpected biValidRecv 3 0)
    contrNoneReasonTx = mkTx biAcc terminalHash (contrExpected biAcc 0 0)
    contrOtherReasonTx = mkTx biOther terminalHash (contrExpected biOther 0 0)
    contrWrongHashTx = mkTx biKind0 scanHash (contrExpected biKind0 0 0)
    contrAlteredTx = mkTx biKind0 terminalHash (finalStateD (claimContextD biKind0 none) (Constr 0 []))

-- P034 lookup cases -----------------------------------------------------------

rplLookupParams :: CurrencySymbol -> [Data]
rplLookupParams thread = [B terminalHash, B scanHash, B (symbolBytes thread), B fpPolicy]

rplLookupCases :: [Case]
rplLookupCases =
  [ -- Resolve (arm 0)
    spend params "Resolve: absent purpose -> terminal ImpossiblePurpose" Accept resolveTx (resolveRed 0 0)
  , spend params "Resolve: present purpose refused" Reject resolvePresentTx (resolveRed 0 0)
  , spend params "Resolve: routed to claimed_grammar_hash refused" Reject resolveWrongHashTx (resolveRed 0 0)
  , -- Lookup (arm 1)
    spend params "Lookup: absent source -> terminal SourceAbsent" Accept lookupAbsentTx (lookupRed 0 0 none (List []))
  , spend params "Lookup: native source (tag 0) -> terminal SourcePresent" Accept lookupNativeTx (lookupRed 0 0 (some srcNative) (List []))
  , spend params "Lookup: MidgardV1 source (tag 128) -> terminal SourcePresent" Accept lookupMidgardTx (lookupRed 0 0 (some srcMidgard) (List []))
  , spend params "Lookup: PlutusV3 source (tag 3) refused (must use LookupScan)" Reject lookupV3RefusedTx (lookupRed 0 0 (some srcV3) (List []))
  , spend params "Lookup: hiding present PlutusV3 source as None refused" Reject lookupHideV3Tx (lookupRed 0 0 none (List []))
  , spend params "Lookup: absent purpose refused" Reject lookupNoPurposeTx (lookupRed 0 0 none (List []))
  , spend params "Lookup: invalid coordinate (kind 4) refused" Reject lookupBadKindTx (lookupRed 0 0 none (List []))
  , spend params "Lookup: invalid coordinate (index -1) refused" Reject lookupBadIdxTx (lookupRed 0 0 none (List []))
  , spend params "Lookup: actual.coordinate /= selection.coordinate refused" Reject lookupCoordMismatchTx (lookupRed 0 0 none (List []))
  , spend params "Lookup: source.script_hash /= actual.script_hash refused" Reject lookupWrongHashSrcTx (lookupRed 0 0 (some (sourceV1D 0 (hash28 0x77))) (List []))
  , spend params "Lookup: script_hash not 28 bytes refused" Reject lookupShortHashTx (lookupRed 0 0 none (List []))
  , spend params "Lookup: routed to claimed_grammar_hash refused" Reject lookupWrongRouteTx (lookupRed 0 0 none (List []))
  , -- LookupScan (arm 2)
    spend params "LookupScan: PlutusV3 (normal, 1 redeemer) -> claimed_grammar_hash" Accept scanNormalTx (scanRed 0 0 (some srcV3) (List []) redOpeningNormal)
  , spend params "LookupScan: PlutusV3 (forced, 0 redeemers) -> claimed_grammar_hash" Accept scanForcedTx (scanRed 0 0 (some srcV3) (List []) redOpeningForced)
  , spend params "LookupScan: native source (tag 0) refused" Reject scanNativeTx (scanRed 0 0 (some srcNative) (List []) redOpeningNormal)
  , spend params "LookupScan: MidgardV1 source (tag 128) refused" Reject scanMidgardTx (scanRed 0 0 (some srcMidgard) (List []) redOpeningNormal)
  , spend params "LookupScan: absent source (None) refused" Reject scanAbsentTx (scanRed 0 0 none (List []) redOpeningNormal)
  , spend params "LookupScan: body opening (tag 0) under witness anchor refused" Reject scanNormalTx (scanRed 0 0 (some srcV3) (List []) (bodyOpening tfRed.tfCompactNormal (inlineC (tfRed.tfFields !! 8))))
  , spend params "LookupScan: mismatched witness_set_hash in opening refused" Reject scanNormalTx (scanRed 0 0 (some srcV3) (List []) (witnessOpening tfRedOther.tfCompactNormal tfRedOther.tfWitnessSetData (inlineC (tfRedOther.tfFields !! 8))))
  , spend params "LookupScan: routed to terminal_hash refused" Reject scanWrongRouteTx (scanRed 0 0 (some srcV3) (List []) redOpeningNormal)
  , spend params "invalid ActionV1 tag 3 refused" Reject resolveTx (Constr 1 [Constr 3 [I 0, I 0]])
  , spend params "ShapeOnly: Lookup None with extra field (canonicalised to Constr 1 [])" (ShapeOnly "None source option is canonicalised to Constr 1 [] in output state; extra field is unread") lookupAbsentTx (lookupRed 0 0 (Constr 1 [I 9]) (List []))
  ]
    <> continueCases "Lookup" params threadCs tName lookupNativeTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx) in lookupRed i o (some srcNative) (List []))
    <> cancelCases rplLookupParams tName (some selAbsent)
  where
    params = rplLookupParams threadCs
    tName = BS.pack rplCat4 <> bytes 28 0x72
    resolveRed i o = Constr 1 [Constr 0 [I i, I o]]
    lookupRed i o s p = Constr 1 [Constr 1 [I i, I o, s, p]]
    scanRed i o s p op = Constr 1 [Constr 2 [I i, I o, s, p, op]]

    srcNative = sourceV1D 0 scriptHashA
    srcV3 = sourceV1D 3 scriptHashA
    srcMidgard = sourceV1D 128 scriptHashA

    idxEmpty = sourceIndexD emptyRoot 0
    idxOf s = sourceIndexD (singleLeafRoot scriptHashA (serialise s)) 1

    tfRed = mkTxFixture baseBody {bRedeemers = [receiveRedeemerItem]}
    tfRedOther = mkTxFixture baseBody {bRedeemers = [receiveRedeemerItem, receiveRedeemerItem]}
    tfForcedEmpty = mkTxFixture baseBody {bRedeemers = []}

    bNormal = boundV1D (acceptedSubject tfRed.tfTxId) tfRed.tfCompactNormal False rootA
    bForced = boundV1D (forcedSubject tfForcedEmpty.tfTxId "\x00" Nothing) tfForcedEmpty.tfCompactForced False rootA

    c30 = coordD 3 0
    selWith b idx c pOpt = selectionV1D b idx c pOpt
    ctxOf b idx = claimContextD (boundIndexD b idx) none

    selNoPurpose = selWith bNormal idxEmpty c30 none
    selAbsent = selWith bNormal idxEmpty c30 (some (purposeV1D c30 scriptHashA))
    selNative = selWith bNormal (idxOf srcNative) c30 (some (purposeV1D c30 scriptHashA))
    selMidgard = selWith bNormal (idxOf srcMidgard) c30 (some (purposeV1D c30 scriptHashA))
    selV3 = selWith bNormal (idxOf srcV3) c30 (some (purposeV1D c30 scriptHashA))
    selV3Forced = selWith bForced (idxOf srcV3) c30 (some (purposeV1D c30 scriptHashA))

    mkTx inSt target outSt =
      emptyTx
        { inputs = [threadIn tName (stepDatum (some inSt))]
        , outputs = [nextOut target tName (stepDatum (some outSt))]
        , signatories = [prover]
        }

    expResolve = finalStateD (ctxOf bNormal idxEmpty) (Constr 1 [c30])
    resolveTx = mkTx selNoPurpose terminalHash expResolve
    resolvePresentTx = mkTx selAbsent terminalHash expResolve
    resolveWrongHashTx = mkTx selNoPurpose scanHash expResolve

    expAbsent = finalStateD (ctxOf bNormal idxEmpty) (Constr 2 [sourceSelectionV1D selAbsent none])
    expNative = finalStateD (ctxOf bNormal (idxOf srcNative)) (Constr 4 [sourceSelectionV1D selNative (some srcNative)])
    expMidgard = finalStateD (ctxOf bNormal (idxOf srcMidgard)) (Constr 4 [sourceSelectionV1D selMidgard (some srcMidgard)])
    expV3Lookup = finalStateD (ctxOf bNormal (idxOf srcV3)) (Constr 4 [sourceSelectionV1D selV3 (some srcV3)])

    lookupAbsentTx = mkTx selAbsent terminalHash expAbsent
    lookupNativeTx = mkTx selNative terminalHash expNative
    lookupMidgardTx = mkTx selMidgard terminalHash expMidgard
    lookupV3RefusedTx = mkTx selV3 terminalHash expV3Lookup
    lookupHideV3Tx = mkTx selV3 terminalHash (finalStateD (ctxOf bNormal (idxOf srcV3)) (Constr 2 [sourceSelectionV1D selV3 none]))
    lookupNoPurposeTx = mkTx selNoPurpose terminalHash expAbsent
    lookupBadKindTx = mkTx (selWith bNormal idxEmpty (coordD 4 0) (some (purposeV1D (coordD 4 0) scriptHashA))) terminalHash expAbsent
    lookupBadIdxTx = mkTx (selWith bNormal idxEmpty (coordD 3 (-1)) (some (purposeV1D (coordD 3 (-1)) scriptHashA))) terminalHash expAbsent
    lookupCoordMismatchTx = mkTx (selWith bNormal idxEmpty c30 (some (purposeV1D (coordD 3 1) scriptHashA))) terminalHash expAbsent
    lookupWrongHashSrcTx = mkTx selNative terminalHash expNative
    lookupShortHashTx = mkTx (selWith bNormal idxEmpty c30 (some (purposeV1D c30 (bytes 27 0x33)))) terminalHash expAbsent
    lookupWrongRouteTx = mkTx selAbsent scanHash expAbsent

    redOpeningNormal = witnessOpening tfRed.tfCompactNormal tfRed.tfWitnessSetData (inlineC (tfRed.tfFields !! 8))
    redOpeningForced = witnessOpening tfForcedEmpty.tfCompactForced tfForcedEmpty.tfWitnessSetData (inlineC (tfForcedEmpty.tfFields !! 8))

    mkScanOut b idx sel src tid items =
      let auth = sourceSelectionV1D sel (some src)
          cur = cursorD b 8 0 (initialRedeemerGrammarHash tid items)
          ptrSt = Constr 0 [cur, c30, boolD False, boolD False]
          scanSt = Constr 0 [auth, ptrSt]
       in Constr 0 [ctxOf b idx, scanSt]

    expScanNormal = mkScanOut bNormal (idxOf srcV3) selV3 srcV3 tfRed.tfTxId [receiveRedeemerItem]
    expScanForced = mkScanOut bForced (idxOf srcV3) selV3Forced srcV3 tfForcedEmpty.tfTxId []

    scanNormalTx = mkTx selV3 scanHash expScanNormal
    scanForcedTx = mkTx selV3Forced scanHash expScanForced
    scanNativeTx = mkTx selNative scanHash (mkScanOut bNormal (idxOf srcNative) selNative srcNative tfRed.tfTxId [receiveRedeemerItem])
    scanMidgardTx = mkTx selMidgard scanHash (mkScanOut bNormal (idxOf srcMidgard) selMidgard srcMidgard tfRed.tfTxId [receiveRedeemerItem])
    scanAbsentTx = mkTx selAbsent scanHash expScanNormal
    scanWrongRouteTx = mkTx selV3 terminalHash expScanNormal

-- P034 terminal cases ---------------------------------------------------------

rplTerminalParams :: Roles -> [Data]
rplTerminalParams r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

rplTermName :: ByteString
rplTermName = BS.pack rplCat4 <> bytes 28 0x73

rplFinal :: Maybe Data -> Data -> Data
rplFinal mReason claim =
  let subj = maybe (acceptedSubject rootA) (forcedSubject rootA "\x00" . Just) mReason
      b = boundV1D subj "" False rootA
      bi = boundIndexD b (sourceIndexD rootA 1)
   in finalStateD (claimContextD bi none) claim

rplSel :: Integer -> Integer -> Data -> Data
rplSel k i srcOpt =
  let c = coordD k i
      b = boundV1D (acceptedSubject rootA) "" False rootA
      idx = sourceIndexD rootA 1
   in sourceSelectionV1D (selectionV1D b idx c (some (purposeV1D c scriptHashA))) srcOpt

rplPresent, rplAbsent :: Integer -> Integer -> Data
rplPresent k i = Constr 5 [decisionV1D (rplSel k i (some (sourceV1D 3 scriptHashA))) False]
rplAbsent k i = Constr 6 [decisionV1D (rplSel k i (some (sourceV1D 3 scriptHashA))) True]

rplOtherLang :: Integer -> Data
rplOtherLang lang = Constr 4 [rplSel 3 1 (some (sourceV1D lang scriptHashA))]

rplNoSource :: Data
rplNoSource = Constr 2 [rplSel 3 1 none]

rplBaseConvict :: Data
rplBaseConvict = rplFinal Nothing (rplPresent 3 1)

rplClosing :: Closing
rplClosing =
  Closing
    { parameters = rplTerminalParams
    , threadName = rplTermName
    , established =
        [ ("A-N: PlutusV3 receive with redeemer convicts", rplBaseConvict)
        , ("R-F: recorded arm (3,1) without redeemer convicts", rplFinal (Just (rReceiveForbidden 3 1)) (rplAbsent 3 1))
        , ("R-F: recorded arm (3,1) on native source (0) convicts", rplFinal (Just (rReceiveForbidden 3 1)) (rplOtherLang 0))
        , ("R-F: recorded arm (3,1) on MidgardV1 source (128) convicts", rplFinal (Just (rReceiveForbidden 3 1)) (rplOtherLang 128))
        , ("R-F: recorded arm (3,1) on absent source convicts", rplFinal (Just (rReceiveForbidden 3 1)) rplNoSource)
        , ("R-F: recorded arm (3,4) past last receive purpose convicts", rplFinal (Just (rReceiveForbidden 3 4)) (Constr 1 [coordD 3 4]))
        , ("R-F: recorded arm at non-receive kind (0,0) convicts", rplFinal (Just (rReceiveForbidden 0 0)) (Constr 1 [coordD 0 0]))
        , ("R-F: recorded arm at negative receive index (3,-1) convicts", rplFinal (Just (rReceiveForbidden 3 (-1))) (Constr 1 [coordD 3 (-1)]))
        , ("R-F: recorded arm at later receive purpose (3,2) over (3,1) convicts", rplFinal (Just (rReceiveForbidden 3 2)) (rplPresent 3 1))
        , ("R-F: PlutusExecutionFailed at same purpose (3,1) follows ReceiveLanguage -> convicts", rplFinal (Just (rPlutusFailed 3 1)) (rplPresent 3 1))
        , ("R-F: PlutusExecutionFailed at later purpose (3,2) convicts", rplFinal (Just (rPlutusFailed 3 2)) (rplPresent 3 1))
        , ("R-F: ValueNotPreserved (phase 12 > 11) convicts", rplFinal (Just rValueNotPreserved) (rplPresent 3 1))
        , ("R-F: OutputBelowMinAda (phase 12 > 11) convicts", rplFinal (Just (rOutputBelowMinAda 0)) (rplPresent 3 1))
        ]
    , refused =
        [ ("A-N: absent redeemer does not convict", rplFinal Nothing (rplAbsent 3 1))
        , ("A-N: native source (0) does not convict", rplFinal Nothing (rplOtherLang 0))
        , ("A-N: MidgardV1 source (128) does not convict", rplFinal Nothing (rplOtherLang 128))
        , ("A-N: absent source does not convict", rplFinal Nothing rplNoSource)
        , ("A-N: ImpossiblePurpose does not convict", rplFinal Nothing (Constr 1 [coordD 3 4]))
        , ("R-F: recorded arm (3,1) with present redeemer is established", rplFinal (Just (rReceiveForbidden 3 1)) (rplPresent 3 1))
        , ("R-F: recorded arm at earlier receive purpose (3,0) is admitted", rplFinal (Just (rReceiveForbidden 3 0)) (rplPresent 3 1))
        , ("R-F: PlutusExecutionFailed at earlier spend (0,0) is admitted", rplFinal (Just (rPlutusFailed 0 0)) (rplPresent 3 1))
        , ("R-F: PlutusExecutionFailed at earlier receive (3,0) is admitted", rplFinal (Just (rPlutusFailed 3 0)) (rplPresent 3 1))
        , ("R-F: earlier ScriptIntegrityHashMismatch (phase 10) is admitted", rplFinal (Just rSihMismatch) (rplPresent 3 1))
        , ("R-F: earlier RedeemerMissing (phase 8) is admitted", rplFinal (Just (rRedeemerMissing 3 1)) (rplPresent 3 1))
        , ("R-F: earlier UnusedRedeemer (phase 8) is admitted", rplFinal (Just (rUnusedRedeemer 0)) (rplPresent 3 1))
        , ("R-F: earlier NetworkIdMismatch is admitted", rplFinal (Just rNetworkIdMismatch) (rplPresent 3 1))
        , ("R-F: ValueNotPreserved with RedeemerAbsent does not convict", rplFinal (Just rValueNotPreserved) (rplAbsent 3 1))
        , ("R-F: ValueNotPreserved with SourcePresent(0) does not convict", rplFinal (Just rValueNotPreserved) (rplOtherLang 0))
        , ("R-F: ValueNotPreserved with SourceAbsent does not convict", rplFinal (Just rValueNotPreserved) rplNoSource)
        , ("R-F: ValueNotPreserved with ImpossiblePurpose does not convict", rplFinal (Just rValueNotPreserved) (Constr 1 [coordD 3 4]))
        , ("disallowed fact: NotRequired refused", rplFinal Nothing (Constr 0 []))
        , ("disallowed fact: NativeSource refused", rplFinal Nothing (Constr 3 [rplSel 3 1 (some (sourceV1D 0 scriptHashA))]))
        , ("disallowed fact: RedeemerRepeated refused", rplFinal Nothing (Constr 7 []))
        , ("disallowed fact: RedeemerOutOfRange refused", rplFinal Nothing (Constr 8 []))
        , ("non-canonical subject (version 2) refused on RedeemerPresent", finalStateD (claimContextD (boundIndexD (boundV1D (Constr 0 [I 2, I 0, I 0, B rootA, B "", none]) "" False rootA) (sourceIndexD rootA 1)) none) (rplPresent 3 1))
        ]
    }
