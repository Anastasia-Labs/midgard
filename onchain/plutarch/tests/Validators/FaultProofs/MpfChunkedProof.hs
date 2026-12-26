{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @fraud_proofs/mpf_chunked_proof/challenge@ (P049:
@mint@, @spend@, and @else@) against the Aiken build.
-}
module Validators.FaultProofs.MpfChunkedProof (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.NativeTxSupport (blake)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (bytes, inline, none, ownRef, prover, refAt, wallet)
import Validators.FaultProofs.SubjectFixture (
  blake224,
  cs,
  emptyRoot,
  hash28,
  headerDataFor,
  hubHash,
  hubRef,
  nextHash,
  scriptAddress,
  serialise,
  singleLeafRoot,
  sqHash,
  tn,
 )

chalHash :: ByteString
chalHash = hash28 0x88

chalCs :: CurrencySymbol
chalCs = cs chalHash

chalParams :: [Data]
chalParams = [B hubHash]

chalLovelace :: Integer
chalLovelace = 50_000_000

nonceRef, spentChalRef, dupChalRef, chunkRef0, blockRefLocal :: TxOutRef
nonceRef = ownRef
spentChalRef = TxOutRef (TxId (toBuiltin (blake "spent-chal"))) 0
dupChalRef = TxOutRef (TxId (toBuiltin (blake "dup-chal"))) 1
chunkRef0 = TxOutRef (TxId (toBuiltin (blake "chunk-0"))) 0
blockRefLocal = refAt 0x22 0

threadNonce :: ByteString
threadNonce = blake (serialise (toData nonceRef))

targetKey, targetValBytes, targetValHash, txPhasRoot :: ByteString
targetKey = blake "mpf-target-key"
targetValBytes = "mpf-target-value-source-bytes"
targetValHash = blake targetValBytes
txPhasRoot = singleLeafRoot targetKey targetValBytes

hdrData :: Data
hdrData = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381

hdrHash :: ByteString
hdrHash = blake224 (serialise hdrData)

hubRefInLocal :: TxInInfo
hubRefInLocal =
  TxInInfo hubRef $
    TxOut
      (scriptAddress hubHash)
      (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)])
      (inline (Constr 0 hubFields))
      Nothing
  where
    misc = hash28 0x58
    hubFields =
      fmap B [misc, misc, misc, misc, sqHash, misc, misc, misc, misc, misc]
        <> replicate 11 (toData (scriptAddress misc))
        <> [B misc, B misc, toData (scriptAddress misc)]

blockRefInLocal :: Data -> TxInInfo
blockRefInLocal header =
  let hh = blake224 (serialise header)
   in TxInInfo blockRefLocal $
        TxOut
          (scriptAddress sqHash)
          (value 2_000_000 [(cs sqHash, tn ("MBLC" <> hh), 1)])
          (inline (Constr 0 [Constr 1 [Constr 0 [header, I 1_700_000_000_000, B (bytes 32 0xdc), none, none]], none]))
          Nothing

proverBytes :: ByteString
proverBytes = case prover of PubKeyHash b -> fromBuiltin b

mkChallenge :: ByteString -> ByteString -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Data
mkChallenge owner hh domTag key valHash expRoot cnt modeTag =
  Constr 0 [B owner, B hh, Constr domTag [], B key, B valHash, B expRoot, I cnt, Constr modeTag []]

honestChallenge :: Data
honestChallenge = mkChallenge proverBytes hdrHash 2 targetKey targetValHash txPhasRoot 1 0

nonceIn :: TxInInfo
nonceIn = TxInInfo nonceRef (TxOut wallet (adaValue 100_000_000) NoOutputDatum Nothing)

chalVal :: ByteString -> Value
chalVal assetName = value chalLovelace [(chalCs, tn assetName, 1)]

chalOut :: ByteString -> Data -> Maybe ScriptHash -> TxOut
chalOut assetName chalDat refScr =
  TxOut (scriptAddress chalHash) (chalVal assetName) (inline chalDat) refScr

chalIn :: TxOutRef -> ByteString -> Data -> TxInInfo
chalIn oref assetName chalDat = TxInInfo oref (chalOut assetName chalDat Nothing)

rewardOut :: ByteString -> Integer -> TxOut
rewardOut owner love =
  TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin owner))) Nothing) (adaValue love) NoOutputDatum Nothing

mkMintCase :: String -> Expect -> Tx -> Data -> Case
mkMintCase label expect tx red =
  let tx' = tx {redeemers = (Minting chalCs, red) : tx.redeemers}
   in Case label chalParams (mintingContext tx' chalCs) expect

mkSpendCase :: String -> Expect -> TxOutRef -> Maybe Data -> Tx -> Data -> Case
mkSpendCase label expect oref mDat tx red =
  let tx' =
        tx
          { inputs =
              [ if txInInfoOutRef i == oref
                  then i {txInInfoResolved = (txInInfoResolved i) {txOutDatum = maybe NoOutputDatum inline mDat}}
                  else i
              | i <- tx.inputs
              ]
          , redeemers = (Spending oref, red) : tx.redeemers
          }
   in Case label chalParams (spendingContext tx' oref) expect

initRed :: Integer -> Integer -> Integer -> Integer -> Integer -> Data
initRed ni oi hi bi dom = Constr 0 [I ni, I oi, I hi, I bi, Constr dom []]

burnRed :: Integer -> Data
burnRed ci = Constr 1 [I ci]

finRed :: [Integer] -> Data
finRed idxs = Constr 0 [List (I <$> idxs)]

mintCases :: [Case]
mintCases =
  let refs = [hubRefInLocal, blockRefInLocal hdrData]
      baseInitTx out m =
        emptyTx
          { inputs = [nonceIn]
          , referenceInputs = refs
          , outputs = [out]
          , mint = m
          }
      goodMint = [(chalCs, tn threadNonce, 1)]
      goodOut = chalOut threadNonce honestChallenge Nothing
      forgedName = blake "forged-nonce"
      badBurnIn =
        TxInInfo spentChalRef $
          TxOut (scriptAddress nextHash) (chalVal threadNonce) (inline honestChallenge) Nothing
      goodBurnTx inp m =
        emptyTx
          { inputs = [inp]
          , mint = m
          }
      goodChalIn = chalIn spentChalRef threadNonce honestChallenge
   in [ mkMintCase "InitChallenge: honest header-bound thread" Accept (baseInitTx goodOut goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: foreign header hash rejected" Reject (baseInitTx (chalOut threadNonce (mkChallenge proverBytes (hash28 0xee) 2 targetKey targetValHash txPhasRoot 1 0) Nothing) goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: wrong expected_root rejected" Reject (baseInitTx (chalOut threadNonce (mkChallenge proverBytes hdrHash 2 targetKey targetValHash (blake "bad-root") 1 0) Nothing) goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: wrong leaf_count rejected" Reject (baseInitTx (chalOut threadNonce (mkChallenge proverBytes hdrHash 2 targetKey targetValHash txPhasRoot 2 0) Nothing) goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: substituted redeemer domain rejected" Reject (baseInitTx goodOut goodMint) (initRed 0 0 0 1 3)
      , mkMintCase "InitChallenge: substituted datum domain rejected" Reject (baseInitTx (chalOut threadNonce (mkChallenge proverBytes hdrHash 3 targetKey targetValHash txPhasRoot 1 0) Nothing) goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: variable-length 28B target_key accepted" Accept (baseInitTx (chalOut threadNonce (mkChallenge proverBytes hdrHash 2 (hash28 0x11) targetValHash txPhasRoot 1 0) Nothing) goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: malformed challenge datum (empty 0B target_key) rejected" Reject (baseInitTx (chalOut threadNonce (mkChallenge proverBytes hdrHash 2 BS.empty targetValHash txPhasRoot 1 0) Nothing) goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: non-nonce asset name rejected" Reject (baseInitTx (chalOut forgedName honestChallenge Nothing) [(chalCs, tn forgedName, 1)]) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: minted quantity 2 rejected" Reject (baseInitTx goodOut [(chalCs, tn threadNonce, 2)]) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: output off own script address rejected" Reject (baseInitTx (TxOut (scriptAddress nextHash) (chalVal threadNonce) (inline honestChallenge) Nothing) goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "InitChallenge: output carrying reference script rejected" Reject (baseInitTx (chalOut threadNonce honestChallenge (Just (ScriptHash (toBuiltin nextHash)))) goodMint) (initRed 0 0 0 1 2)
      , mkMintCase "BurnChallenge: burns thread token with own UTxO" Accept (goodBurnTx goodChalIn [(chalCs, tn threadNonce, -1)]) (burnRed 0)
      , mkMintCase "BurnChallenge: input off thread address rejected" Reject (goodBurnTx badBurnIn [(chalCs, tn threadNonce, -1)]) (burnRed 0)
      , mkMintCase "BurnChallenge: retiring foreign token name rejected" Reject (goodBurnTx goodChalIn [(chalCs, tn forgedName, -1)]) (burnRed 0)
      , mkMintCase "BurnChallenge: burn quantity -2 rejected" Reject (goodBurnTx goodChalIn [(chalCs, tn threadNonce, -2)]) (burnRed 0)
      ]

spendCases :: [Case]
spendCases =
  let burnMint = [(chalCs, tn threadNonce, -1)]
      baseSpendTx chal extraIns refs outs m =
        emptyTx
          { inputs = chalIn spentChalRef threadNonce chal : extraIns
          , referenceInputs = refs
          , outputs = outs
          , mint = m
          }
      goodOuts = [rewardOut proverBytes chalLovelace]
      -- Published 1-chunk NonMembership proof with a single Leaf diverging at nibble 0
      targetPath0 = BS.head (blake targetKey) `div` 16
      absentKey =
        case [k | w <- [0 .. 255], let k = blake ("absent-" <> BS.singleton w), BS.head (blake k) `div` 16 /= targetPath0] of
          k : _ -> k
          [] -> error "MpfChunkedProof test: no non-colliding absentKey"
      absentPath = blake absentKey
      absentValHash = blake "absent-leaf-val"
      absentRoot = blake (BS.cons 0xff absentPath <> absentValHash)
      nonMemChal = mkChallenge proverBytes hdrHash 2 targetKey targetValHash absentRoot 1 1
      leafStep = Constr 2 [I 0, B absentPath, B absentValHash]
      chunkIn =
        TxInInfo chunkRef0 $
          TxOut (scriptAddress nextHash) (adaValue 2_000_000) (inline (Constr 0 [List [leafStep]])) Nothing
      nonMemCases =
        [ mkSpendCase "Finalize: 1-chunk published NonMembership proof" Accept spentChalRef (Just nonMemChal) (baseSpendTx nonMemChal [] [chunkIn] goodOuts burnMint) (finRed [0])
        , mkSpendCase "Finalize: 1-chunk NonMembership wrong root rejected" Reject spentChalRef (Just (mkChallenge proverBytes hdrHash 2 targetKey targetValHash (blake "wrong") 1 1)) (baseSpendTx (mkChallenge proverBytes hdrHash 2 targetKey targetValHash (blake "wrong") 1 1) [] [chunkIn] goodOuts burnMint) (finRed [0])
        ]
      emptyNonMemChal = mkChallenge proverBytes hdrHash 2 targetKey targetValHash emptyRoot 0 1
      dupIn = chalIn dupChalRef threadNonce honestChallenge
   in [ mkSpendCase "Finalize: 0-step Membership proof" Accept spentChalRef (Just honestChallenge) (baseSpendTx honestChallenge [] [] goodOuts burnMint) (finRed [])
      , mkSpendCase "Finalize: 0-step empty-trie NonMembership proof" Accept spentChalRef (Just emptyNonMemChal) (baseSpendTx emptyNonMemChal [] [] goodOuts burnMint) (finRed [])
      , mkSpendCase "Finalize: split reward outputs summing to own lovelace" Accept spentChalRef (Just honestChallenge) (baseSpendTx honestChallenge [] [] [rewardOut proverBytes (chalLovelace - 10), rewardOut proverBytes 10] burnMint) (finRed [])
      , mkSpendCase "Finalize: unburnt thread token rejected" Reject spentChalRef (Just honestChallenge) (baseSpendTx honestChallenge [] [] goodOuts mempty) (finRed [])
      , mkSpendCase "Finalize: re-minted thread token (+1) rejected" Reject spentChalRef (Just honestChallenge) (baseSpendTx honestChallenge [] [] goodOuts [(chalCs, tn threadNonce, 1)]) (finRed [])
      , mkSpendCase "Finalize: reward paid to wrong owner rejected" Reject spentChalRef (Just honestChallenge) (baseSpendTx honestChallenge [] [] [rewardOut (hash28 0x77) chalLovelace] burnMint) (finRed [])
      , mkSpendCase "Finalize: underpaid reward (-1 lovelace) rejected" Reject spentChalRef (Just honestChallenge) (baseSpendTx honestChallenge [] [] [rewardOut proverBytes (chalLovelace - 1)] burnMint) (finRed [])
      , mkSpendCase "Finalize: second input with same thread token rejected" Reject spentChalRef (Just honestChallenge) (baseSpendTx honestChallenge [dupIn] [] goodOuts burnMint) (finRed [])
      , mkSpendCase "Finalize: unverified proof (wrong value hash) rejected" Reject spentChalRef (Just (mkChallenge proverBytes hdrHash 2 targetKey (blake "bad-val") txPhasRoot 1 0)) (baseSpendTx (mkChallenge proverBytes hdrHash 2 targetKey (blake "bad-val") txPhasRoot 1 0) [] [] goodOuts burnMint) (finRed [])
      , mkSpendCase "Finalize: missing spend datum rejected" Reject spentChalRef Nothing (baseSpendTx honestChallenge [] [] goodOuts burnMint) (finRed [])
      ]
        <> nonMemCases

elseCases :: [Case]
elseCases =
  let cred = ScriptCredential (ScriptHash (toBuiltin chalHash))
      rwTx = emptyTx {withdrawals = [(cred, 0)], redeemers = [(Rewarding cred, I 0)]}
      cert = TxCertRegStaking cred Nothing
      certTx = emptyTx {certs = [cert], redeemers = [(Certifying 0 cert, I 0)]}
   in [ Case "else: rewarding purpose rejected" chalParams (rewardingContext rwTx cred) Reject
      , Case "else: certifying purpose rejected" chalParams (certifyingContext certTx 0) Reject
      ]

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "mpf_chunked_proof"
    [ differentialPort ledger "fraud_proofs/mpf_chunked_proof/challenge.main.mint" mintCases
    , differentialPort ledger "fraud_proofs/mpf_chunked_proof/challenge.main.spend" spendCases
    , differentialPort ledger "fraud_proofs/mpf_chunked_proof/challenge.main.else" elseCases
    ]
