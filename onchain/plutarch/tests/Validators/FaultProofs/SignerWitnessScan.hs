{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for the @signer_witness_scan@ family (P016:
@scan@ and @terminal@) against the Aiken build.
-}
module Validators.FaultProofs.SignerWitnessScan (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (arrayHeader, walkCheckpoint, walkDigest)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (Closing (..), Roles (..), bytes, cancelCases, continueCases, finalizeCases, none, purposeCases, roles, some, stepDatum)
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 29]

protReason :: Data
protReason = Constr 29 [I 0]

badWit, validWit, matchKeyBadSigWit :: ByteString
badWit = witnessItem otherVkey badSig
validWit = witnessItem validVkey validSig
matchKeyBadSigWit = witnessItem validVkey badSig

txEmpty, txFound0, txBadSigMatch, txExact32, txLoop33Found, txLoop33Absent :: TxFixture
txEmpty = mkTxFixture baseBody {bAddrWits = []}
txFound0 = mkTxFixture baseBody {bAddrWits = [badWit, validWit]}
txBadSigMatch = mkTxFixture baseBody {bAddrWits = [matchKeyBadSigWit]}
txExact32 = mkTxFixture baseBody {bAddrWits = replicate 32 badWit}
txLoop33Found = mkTxFixture baseBody {bAddrWits = replicate 32 badWit <> [validWit]}
txLoop33Absent = mkTxFixture baseBody {bAddrWits = replicate 33 badWit}

scanState :: Data -> ByteString -> ByteString -> ByteString -> Data
scanState subject wsHash cred cpHash = Constr 0 [subject, B wsHash, B cred, B cpHash]

verdictState :: Data -> Bool -> Bool -> Data
verdictState subject req pres = Constr 0 [subject, boolD req, boolD pres]

scanParams :: CurrencySymbol -> [Data]
scanParams thread = [B terminalHash, B (symbolBytes thread), B fpPolicy]

scanCases :: [Case]
scanCases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = scanParams threadCs
      mkRed inIdx outIdx opening cpOpt = Constr 1 [Constr 0 [I inIdx, I outIdx, opening, cpOpt]]
      mkTx inSt outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      run label expect inSt outTarget outSt opening cpOpt =
        let tx = mkTx inSt outTarget outSt
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) opening cpOpt)
      openNorm tf = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (Constr 0 [B (tf.tfFields !! 7)])
      openForc tf = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (Constr 0 [B (tf.tfFields !! 7)])
      accSub = acceptedSubject txFound0.tfTxId
      forSub = forcedSubject txFound0.tfTxId "\x81" (Just protReason)
      -- 33-witness loop checkpoint after batch 1 (32 items)
      f7LoopFound = txLoop33Found.tfFields !! 7
      hdr33 = toInteger (BS.length (arrayHeader 33))
      total33 = toInteger (BS.length f7LoopFound)
      cp32 = walkCheckpoint txLoop33Found.tfTxId 7 total33 33 32 (hdr33 + 32 * 103)
      cpHash32 = walkDigest cp32
      cpWrong = walkCheckpoint txLoop33Found.tfTxId 7 total33 33 31 (hdr33 + 31 * 103)
      inOpenFound = scanState accSub txFound0.tfWitnessSetHash validVkeyHash ""
      outFound = verdictState accSub True True
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          (mkTx inOpenFound terminalHash outFound)
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx)
             in mkRed i o (openNorm txFound0) none
          )
   in [ run "open: 0 witnesses -> terminal (present=False)" Accept (scanState accSub txEmpty.tfWitnessSetHash validVkeyHash "") terminalHash (verdictState accSub True False) (openNorm txEmpty) none
      , run "open: valid Ed25519 signer at index 1 -> terminal (present=True)" Accept inOpenFound terminalHash outFound (openNorm txFound0) none
      , run "open: forced source valid signer -> terminal (present=True)" Accept (scanState forSub txFound0.tfWitnessSetHash validVkeyHash "") terminalHash (verdictState forSub True True) (openForc txFound0) none
      , run "open: matching vkey hash with bad signature -> terminal (present=False)" Accept (scanState accSub txBadSigMatch.tfWitnessSetHash validVkeyHash "") terminalHash (verdictState accSub True False) (openNorm txBadSigMatch) none
      , run "open: exact 32-witness batch without signer -> terminal (present=False)" Accept (scanState accSub txExact32.tfWitnessSetHash validVkeyHash "") terminalHash (verdictState accSub True False) (openNorm txExact32) none
      , run "open: 33 witnesses (first batch of 32) -> loops to ownScript with checkpoint hash" Accept (scanState accSub txLoop33Found.tfWitnessSetHash validVkeyHash "") ownScript (scanState accSub txLoop33Found.tfWitnessSetHash validVkeyHash cpHash32) (openNorm txLoop33Found) none
      , run "resume: 33rd witness valid signer -> terminal (present=True)" Accept (scanState accSub txLoop33Found.tfWitnessSetHash validVkeyHash cpHash32) terminalHash (verdictState accSub True True) (openNorm txLoop33Found) (some (B cp32))
      , run "resume: 33rd witness absent -> terminal (present=False)" Accept (scanState accSub txLoop33Absent.tfWitnessSetHash validVkeyHash cpHash32) terminalHash (verdictState accSub True False) (openNorm txLoop33Absent) (some (B cp32))
      , run "resume: missing checkpoint_cbor (None) rejected" Reject (scanState accSub txLoop33Found.tfWitnessSetHash validVkeyHash cpHash32) terminalHash (verdictState accSub True True) (openNorm txLoop33Found) none
      , run "resume: mismatched checkpoint_cbor digest rejected" Reject (scanState accSub txLoop33Found.tfWitnessSetHash validVkeyHash cpHash32) terminalHash (verdictState accSub True True) (openNorm txLoop33Found) (some (B cpWrong))
      , run "open: forged witness_set_hash rejected" Reject (scanState accSub (bytes 32 0xee) validVkeyHash "") terminalHash outFound (openNorm txFound0) none
      , run "open: body opening rejected on witness anchor" Reject inOpenFound terminalHash outFound (bodyOpening txFound0.tfCompactNormal (Constr 0 [B (txFound0.tfFields !! 7)])) none
      , run "open: wrong output verdict (present=False when found) rejected" Reject inOpenFound terminalHash (verdictState accSub True False) (openNorm txFound0) none
      ]
        <> cancelCases scanParams name (some inOpenFound)
        <> continueSkeleton

blueprintOrder3 :: Roles -> [Data]
blueprintOrder3 r = [B (symbolBytes r.proofPolicy), toData (r.proofAddress :: Address), B (symbolBytes r.threadPolicy)]

terminalClosing :: Closing
terminalClosing =
  let tid = bytes 32 0xd3
      accSub = acceptedSubject tid
      forSub = forcedSubject tid "\x81" (Just protReason)
      badSub = Constr 0 [I 1, I 1, I 1, B tid, B "", some protReason]
   in Closing
        { parameters = blueprintOrder3
        , threadName = BS.pack cat4 <> hash28 0x5a
        , established =
            [ ("accepted: required=True, present=False", verdictState accSub True False)
            , ("forced rejection: required=True, present=True", verdictState forSub True True)
            , ("forced rejection: required=False, present=False", verdictState forSub False False)
            , ("forced rejection: required=False, present=True", verdictState forSub False True)
            ]
        , refused =
            [ ("accepted: required=True, present=True", verdictState accSub True True)
            , ("accepted: required=False, present=False", verdictState accSub False False)
            , ("accepted: required=False, present=True", verdictState accSub False True)
            , ("forced rejection: required=True, present=False", verdictState forSub True False)
            , ("non-canonical subject (empty source_key)", verdictState badSub True True)
            , ("invalid Bool constructor tag 2", Constr 0 [accSub, Constr 2 [], boolD False])
            ]
        }

terminalCases :: [Case]
terminalCases =
  cancelCases (\thread -> terminalClosing.parameters roles {threadPolicy = thread}) terminalClosing.threadName (some (snd (head terminalClosing.established)))
    <> finalizeCases terminalClosing

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "signer_witness_scan"
    [ differentialPort ledger "fraud_proofs/signer_witness_scan/scan.main.spend" scanCases
    , differentialPort ledger "fraud_proofs/signer_witness_scan/scan.main.else" (purposeCases (scanParams threadCs))
    , differentialPort ledger "fraud_proofs/signer_witness_scan/terminal.main.spend" terminalCases
    , differentialPort ledger "fraud_proofs/signer_witness_scan/terminal.main.else" (purposeCases (terminalClosing.parameters roles))
    ]
