{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module Kernels.MpfProof (tests) where

import Data.Bits (shiftR, testBit, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.Word (Word8)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pconstrOf, pfieldsN)
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.Mpf.Chunked (
  digestByteCount,
  headerHashByteCount,
  maximumChunkCount,
  maximumChunkDatumByteCount,
  maximumChunkProofStepCount,
  pchallengeDatumIsWellFormed,
  pchallengeMatchesHeader,
  pchunkDatumAt,
  pchunkDatumIsWellFormed,
  pchunkIndicesAreWellFormed,
  pconcatenatePublishedSteps,
  pheaderCountedCommitmentData,
  pproofReachesChallengedTerminal,
  pverifyPublishedProof,
 )
import Midgard.Lib.Mpf.Proof (
  pcommittedRoot,
  pdeleteRootPairedFold,
  pdoesNotHave,
  pforkNeighborIsWellFormed,
  phas,
  phasValueHash,
  pinsertRoot,
  pinsertRootPairedFold,
  plibraryRoot,
  pproofHasAtMostSteps,
  pterminalBranchKeepsTwoChildren,
  pterminalLeafNeighborIsCanonical,
  pupdateRootPairedFold,
 )
import Plutarch.Prelude
import PlutusLedgerApi.V3 (
  Address (Address),
  Credential (ScriptCredential),
  Data (B, Constr, I, List),
  Datum (Datum),
  DatumHash (DatumHash),
  OutputDatum (NoOutputDatum, OutputDatum, OutputDatumHash),
  ScriptHash (ScriptHash),
  TxId (TxId),
  TxInInfo (TxInInfo),
  TxOut (TxOut),
  TxOutRef (TxOutRef),
  dataToBuiltinData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), adaValue)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "Midgard.Lib.Mpf.{Proof,Chunked}"
    [ testCase "protocol constants match mpf-chunked-proof-v1.ak" $ do
        digestByteCount @?= 32
        headerHashByteCount @?= 28
        maximumChunkProofStepCount @?= 16
        maximumChunkDatumByteCount @?= 2_304
        maximumChunkCount @?= 8
    , -- mpf_proof_v1 (13 probes)
      probe
        ledger
        "mpf_proof_v1.fork_neighbor_is_well_formed.mint"
        (plam $ \args -> pargs2 args $ \ncD nbD -> pboolData (pforkNeighborIsWellFormed # (pasInt # ncD) # nbD))
        forkNeighborCases
    , probe
        ledger
        "mpf_proof_v1.terminal_leaf_neighbor_is_canonical.mint"
        ( plam $ \args -> pargs4 args $ \pD kD cD ncD ->
            pboolData (pterminalLeafNeighborIsCanonical # (pasByteStr # pD) # (pasByteStr # kD) # (pasInt # cD) # (pasInt # ncD))
        )
        terminalLeafCases
    , probe
        ledger
        "mpf_proof_v1.terminal_branch_keeps_two_children.mint"
        ( plam $ \args -> pargs2 args $ \nbD opD ->
            pboolData (pterminalBranchKeepsTwoChildren # (pasByteStr # nbD) # (pasByteStr # opD))
        )
        terminalBranchCases
    , probe
        ledger
        "mpf_proof_v1.has.mint"
        ( plam $ \args -> pargs4 args $ \rD kD vD pD ->
            pboolData (phas # (pasByteStr # rD) # (pasByteStr # kD) # (pasByteStr # vD) # (pasList # pD))
        )
        hasCases
    , probe
        ledger
        "mpf_proof_v1.has_value_hash.mint"
        ( plam $ \args -> pargs4 args $ \rD kD vhD pD ->
            pboolData (phasValueHash # (pasByteStr # rD) # (pasByteStr # kD) # (pasByteStr # vhD) # (pasList # pD))
        )
        hasValueHashCases
    , probe
        ledger
        "mpf_proof_v1.library_root.mint"
        (plam $ \args -> plet (pasByteStr # pat 0 args) $ \r -> pforgetData (pdata (plibraryRoot r)))
        libraryRootCases
    , probe
        ledger
        "mpf_proof_v1.committed_root.mint"
        (plam $ \args -> pforgetData (pdata (pcommittedRoot # (pasByteStr # pat 0 args))))
        committedRootCases
    , probe
        ledger
        "mpf_proof_v1.does_not_have.mint"
        ( plam $ \args -> pargs3 args $ \rD kD pD ->
            pboolData (pdoesNotHave # (pasByteStr # rD) # (pasByteStr # kD) # (pasList # pD))
        )
        doesNotHaveCases
    , probe
        ledger
        "mpf_proof_v1.insert_root.mint"
        ( plam $ \args -> pargs4 args $ \rD kD vD pD ->
            pmaybeBytesData (pinsertRoot # (pasByteStr # rD) # (pasByteStr # kD) # (pasByteStr # vD) # (pasList # pD))
        )
        insertCases
    , probe
        ledger
        "mpf_proof_v1.insert_root_paired_fold.mint"
        ( plam $ \args -> pargs4 args $ \rD kD vD pD ->
            pmaybeBytesData (pinsertRootPairedFold # (pasByteStr # rD) # (pasByteStr # kD) # (pasByteStr # vD) # (pasList # pD))
        )
        insertCases
    , probe
        ledger
        "mpf_proof_v1.update_root_paired_fold.mint"
        ( plam $ \args -> pargs5 args $ \rD kD ovD nvD pD ->
            pmaybeBytesData (pupdateRootPairedFold # (pasByteStr # rD) # (pasByteStr # kD) # (pasByteStr # ovD) # (pasByteStr # nvD) # (pasList # pD))
        )
        updateCases
    , probe
        ledger
        "mpf_proof_v1.delete_root_paired_fold.mint"
        ( plam $ \args -> pargs5 args $ \rD kD vD pD opD ->
            pmaybeBytesData (pdeleteRootPairedFold # (pasByteStr # rD) # (pasByteStr # kD) # (pasByteStr # vD) # (pasList # pD) # (pasByteStr # opD))
        )
        deleteCases
    , probe
        ledger
        "mpf_proof_v1.proof_has_at_most_steps.mint"
        ( plam $ \args -> pargs2 args $ \pD mD ->
            pboolData (pproofHasAtMostSteps # (pasList # pD) # (pasInt # mD))
        )
        maxStepsCases
    , -- mpf_chunked_proof_v1 (9 probes)
      probe
        ledger
        "mpf_chunked_proof_v1.header_counted_commitment.mint"
        (plam $ \args -> pargs2 args $ \hD dD -> pheaderCountedCommitmentData # hD # dD)
        headerCountedCommitmentCases
    , probe
        ledger
        "mpf_chunked_proof_v1.challenge_matches_header.mint"
        ( plam $ \args -> pargs4 args $ \cD hD hhD dD ->
            pboolData (pchallengeMatchesHeader # cD # hD # (pasByteStr # hhD) # dD)
        )
        challengeMatchesHeaderCases
    , probe
        ledger
        "mpf_chunked_proof_v1.challenge_datum_is_well_formed.mint"
        (plam $ \args -> pboolData (pchallengeDatumIsWellFormed # pat 0 args))
        challengeWellFormedCases
    , probe
        ledger
        "mpf_chunked_proof_v1.chunk_datum_is_well_formed.mint"
        (plam $ \args -> pboolData (pchunkDatumIsWellFormed # pat 0 args))
        chunkWellFormedCases
    , probe
        ledger
        "mpf_chunked_proof_v1.chunk_indices_are_well_formed.mint"
        (plam $ \args -> pboolData (pchunkIndicesAreWellFormed # (pasList # pat 0 args)))
        chunkIndicesCases
    , probeWith
        ledger
        "mpf_chunked_proof_v1.chunk_datum_at.mint"
        ( ofTransaction $ \txFields args ->
            pmaybeData (pchunkDatumAt # (pasList # pat txReferenceInputs txFields) # (pasInt # pat 0 args))
        )
        chunkDatumAtCases
    , probeWith
        ledger
        "mpf_chunked_proof_v1.concatenate_published_steps.mint"
        ( ofTransaction $ \txFields args ->
            pmaybeListData (pconcatenatePublishedSteps # (pasList # pat txReferenceInputs txFields) # (pasList # pat 0 args))
        )
        concatStepsCases
    , probe
        ledger
        "mpf_chunked_proof_v1.proof_reaches_challenged_terminal.mint"
        ( plam $ \args -> pargs2 args $ \cD pD ->
            pboolData (pproofReachesChallengedTerminal # cD # (pasList # pD))
        )
        reachesTerminalCases
    , probeWith
        ledger
        "mpf_chunked_proof_v1.verify_published_proof.mint"
        ( ofTransaction $ \txFields args ->
            pargs2 args $ \cD redD ->
              pboolData (pverifyPublishedProof # (pasList # pat txReferenceInputs txFields) # cD # redD)
        )
        verifyPublishedCases
    ]

-- Probe argument unpackers & Data encoders ------------------------------------

pargs2 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s a) -> Term s a
pargs2 xs k = pfieldsN 2 xs $ \fs _ -> case fs of [a, b] -> k a b; _ -> perror

pargs3 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s PData -> Term s a) -> Term s a
pargs3 xs k = pfieldsN 3 xs $ \fs _ -> case fs of [a, b, c] -> k a b c; _ -> perror

pargs4 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s a) -> Term s a
pargs4 xs k = pfieldsN 4 xs $ \fs _ -> case fs of [a, b, c, d] -> k a b c d; _ -> perror

pargs5 :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s a) -> Term s a
pargs5 xs k = pfieldsN 5 xs $ \fs _ -> case fs of [a, b, c, d, e] -> k a b c d e; _ -> perror

pboolData :: Term s PBool -> Term s PData
pboolData b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pmaybeBytesData :: Term s (PMaybe PByteString) -> Term s PData
pmaybeBytesData m = pmatch m $ \case
  PJust bs -> pconstrOf 0 [pforgetData (pdata bs)]
  PNothing -> pconstant (Constr 1 [])

pmaybeData :: Term s (PMaybe PData) -> Term s PData
pmaybeData m = pmatch m $ \case
  PJust d -> pconstrOf 0 [d]
  PNothing -> pconstant (Constr 1 [])

pmaybeListData :: Term s (PMaybe (PBuiltinList PData)) -> Term s PData
pmaybeListData m = pmatch m $ \case
  PJust xs -> pconstrOf 0 [plistData # xs]
  PNothing -> pconstant (Constr 1 [])

-- Independent Haskell MPF model -----------------------------------------------

hex :: ByteString -> ByteString
hex s = case B16.decode s of
  Right out -> out
  Left err -> error ("bad hex: " <> err)

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

blake256 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

boolD :: Bool -> Data
boolD False = Constr 0 []
boolD True = Constr 1 []

optD :: Maybe Data -> Data
optD Nothing = Constr 1 []
optD (Just x) = Constr 0 [x]

combineM :: ByteString -> ByteString -> ByteString
combineM a b = blake256 (a <> b)

nullHashM, nullHash2M, nullHash4M, nullHash8M :: ByteString
nullHashM = bs 32 0
nullHash2M = combineM nullHashM nullHashM
nullHash4M = combineM nullHash2M nullHash2M
nullHash8M = combineM nullHash4M nullHash4M

nibbleM :: ByteString -> Int -> Int
nibbleM b i =
  let w = fromIntegral (BS.index b (i `div` 2)) :: Int
   in if even i then w `div` 16 else w `mod` 16

nibblesM :: ByteString -> Int -> Int -> ByteString
nibblesM b from to
  | from >= to = BS.empty
  | otherwise = BS.pack [fromIntegral (nibbleM b i) | i <- [from .. to - 1]]

suffixM :: ByteString -> Int -> ByteString
suffixM path cur
  | even cur = BS.cons 0xff (BS.drop (cur `div` 2) path)
  | otherwise = BS.cons 0x10 (BS.cons (fromIntegral (nibbleM path cur)) (BS.drop ((cur + 1) `div` 2) path))

withNibbleChanged :: ByteString -> Int -> ByteString
withNibbleChanged b pos =
  let off = pos `div` 2
      old = BS.index b off
      rep =
        if even pos
          then (((old `shiftR` 4) + 1) .&. 0x0f) * 16 + (old .&. 0x0f)
          else (old .&. 0xf0) + ((old + 1) .&. 0x0f)
   in BS.take off b <> BS.singleton rep <> BS.drop (off + 1) b

merkleTreeM :: [ByteString] -> ByteString
merkleTreeM [h] = h
merkleTreeM hs = merkleTreeM (pairUp hs)
  where
    pairUp (x : y : rest) = combineM x y : pairUp rest
    pairUp _ = []

merkle16M :: Int -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
merkle16M nib node s8 s4 s2 s1 =
  let p = if testBit nib 0 then combineM s1 node else combineM node s1
      f = if testBit nib 1 then combineM s2 p else combineM p s2
      e = if testBit nib 2 then combineM s4 f else combineM f s4
   in if testBit nib 3 then combineM s8 e else combineM e s8

sparse16M :: Int -> ByteString -> Int -> ByteString -> ByteString
sparse16M me meH oth othH =
  let slots = [if i == me then meH else if i == oth then othH else nullHashM | i <- [0 .. 15]]
   in merkleTreeM slots

-- | MPF proof step constructors as Plutus Data.
branchD :: Integer -> ByteString -> Data
branchD skip nbs = Constr 0 [I skip, B nbs]

neighborD :: Integer -> ByteString -> ByteString -> Data
neighborD nib pref root = Constr 0 [I nib, B pref, B root]

forkD :: Integer -> Integer -> ByteString -> ByteString -> Data
forkD skip nib pref root = Constr 1 [I skip, neighborD nib pref root]

leafD :: Integer -> ByteString -> ByteString -> Data
leafD skip k v = Constr 2 [I skip, B k, B v]

-- | Independent model of including & excluding roots for well-formed steps.
includingRootM :: ByteString -> ByteString -> Int -> [Data] -> ByteString
includingRootM path vh cur [] = combineM (suffixM path cur) vh
includingRootM path vh cur (step : rest) = case step of
  Constr 0 [I skip, B nbs] ->
    let nc = cur + 1 + fromIntegral skip
        below = includingRootM path vh nc rest
     in combineM
          (nibblesM path cur (nc - 1))
          (merkle16M (nibbleM path (nc - 1)) below (BS.take 32 nbs) (BS.take 32 (BS.drop 32 nbs)) (BS.take 32 (BS.drop 64 nbs)) (BS.take 32 (BS.drop 96 nbs)))
  Constr 1 [I skip, Constr 0 [I nib, B pref, B root]] ->
    let nc = cur + 1 + fromIntegral skip
        below = includingRootM path vh nc rest
     in combineM (nibblesM path cur (nc - 1)) (sparse16M (nibbleM path (nc - 1)) below (fromIntegral nib) (combineM pref root))
  Constr 2 [I skip, B k, B v] ->
    let nc = cur + 1 + fromIntegral skip
        below = includingRootM path vh nc rest
     in combineM (nibblesM path cur (nc - 1)) (sparse16M (nibbleM path (nc - 1)) below (nibbleM k (nc - 1)) (combineM (suffixM k nc) v))
  _ -> error "includingRootM: bad step"

excludingRootM :: ByteString -> Int -> [Data] -> ByteString
excludingRootM _ _ [] = nullHashM
excludingRootM path cur [Constr 1 [I skip, Constr 0 [I nib, B pref, B root]]] =
  combineM (nibblesM path cur (cur + fromIntegral skip) <> BS.cons (fromIntegral nib) pref) root
excludingRootM _ cur [Constr 2 [_, B k, B v]] = combineM (suffixM k cur) v
excludingRootM path cur (step : rest) = case step of
  Constr 0 [I skip, B nbs] ->
    let nc = cur + 1 + fromIntegral skip
        below = excludingRootM path nc rest
     in combineM
          (nibblesM path cur (nc - 1))
          (merkle16M (nibbleM path (nc - 1)) below (BS.take 32 nbs) (BS.take 32 (BS.drop 32 nbs)) (BS.take 32 (BS.drop 64 nbs)) (BS.take 32 (BS.drop 96 nbs)))
  Constr 1 [I skip, Constr 0 [I nib, B pref, B root]] ->
    let nc = cur + 1 + fromIntegral skip
        below = excludingRootM path nc rest
     in combineM (nibblesM path cur (nc - 1)) (sparse16M (nibbleM path (nc - 1)) below (fromIntegral nib) (combineM pref root))
  Constr 2 [I skip, B k, B v] ->
    let nc = cur + 1 + fromIntegral skip
        below = excludingRootM path nc rest
     in combineM (nibblesM path cur (nc - 1)) (sparse16M (nibbleM path (nc - 1)) below (nibbleM k (nc - 1)) (combineM (suffixM k nc) v))
  _ -> error "excludingRootM: bad step"

-- Branch opening fixture (mirror of mpf-branch-opening-fixture.ak) ------------

slotKey :: Int -> ByteString
slotKey s =
  [ "\x00", "\x42", "\x19", "\x0f", "\x0b", "\x0a", "\x04", "\x1f"
  , "\x07", "\x0e", "\x13", "\x02", "\x0d", "\x16", "\x01", "\x05"
  ]
    !! s

slotPath :: Int -> ByteString
slotPath = blake256 . slotKey

leafAt :: ByteString -> Int -> ByteString -> ByteString
leafAt p cur val = combineM (suffixM p cur) (blake256 val)

childrenOf :: [(Int, ByteString)] -> [ByteString]
childrenOf entries = [maybe nullHashM id (lookup i entries) | i <- [0 .. 15]]

slotChildren :: [Int] -> [ByteString]
slotChildren slots = childrenOf [(s, leafAt (slotPath s) 1 (slotKey s)) | s <- slots]

slotsRoot :: [Int] -> ByteString
slotsRoot [s] = leafAt (slotPath s) 0 (slotKey s)
slotsRoot ss = combineM BS.empty (merkleTreeM (slotChildren ss))

groupStarts :: Int -> [(Int, Int)]
groupStarts me =
  [ (if me < 8 then 8 else 0, 8)
  , ((me `div` 8) * 8 + if me `mod` 8 < 4 then 4 else 0, 4)
  , ((me `div` 4) * 4 + if me `mod` 4 < 2 then 2 else 0, 2)
  , (if even me then me + 1 else me - 1, 1)
  ]

runSlice :: [a] -> Int -> Int -> [a]
runSlice xs start cnt = take cnt (drop start xs)

neighborsOf :: [ByteString] -> Int -> ByteString
neighborsOf hs me = BS.concat [merkleTreeM (runSlice hs st cnt) | (st, cnt) <- groupStarts me]

openingOf :: [ByteString] -> Int -> ByteString
openingOf hs me =
  let occupied = [(st, cnt) | (st, cnt) <- groupStarts me, any (/= nullHashM) (runSlice hs st cnt)]
   in case occupied of
        [(st, cnt)] | cnt > 1 -> go st cnt BS.empty
        _ -> BS.empty
  where
    go st sz sides =
      let half = sz `div` 2
          lHas = any (/= nullHashM) (runSlice hs st half)
          rHas = any (/= nullHashM) (runSlice hs (st + half) half)
       in if lHas && rHas
            then sides <> merkleTreeM (runSlice hs st half) <> merkleTreeM (runSlice hs (st + half) half)
            else
              if half == 1
                then BS.empty
                else
                  if lHas
                    then go st half (sides <> "\x00")
                    else go (st + half) half (sides <> "\x01")

-- Common fixtures & Aiken golden vectors --------------------------------------

keyFix, valFix, valNextFix, absValFix :: ByteString
keyFix = "\x01\x02\x03"
valFix = "\x04\x05\x06"
valNextFix = "\x0d\x0e\x0f"
absValFix = "\x0a\x0b\x0c"

singletonRoot :: ByteString
singletonRoot = leafAt (blake256 keyFix) 0 valFix

-- Fruits vector from mpf-proof-v1.test.ak:663-687
fruitsRoot, fruitsAbsentKey :: ByteString
fruitsRoot = hex "657ba71331b58ff290847f747f81ab44e5f6716c9c0a1b7936ab3db9b3e5a425"
fruitsAbsentKey = "apple[uid: 58]"

fruitsAbsenceProof :: [Data]
fruitsAbsenceProof =
  [ branchD 0 (hex "670cd8fe3049bf2f9c5cbcd01f747da8ac8feafac5c531858ec6bae229170e32f69f145e31d2dc69b65adb5fc2c9d9e87c48210d874d2a2d613793ca90ed906e25069a7a1fd46757d09286b9ee4f67753a06fc706f938d01b200791fd9518f4279519b8cdfbd053e5a86cf28a781debae71638cd77f85aad4b88869373d9dcfd")
  , leafD 0 (hex "5cddcd30a0a388cf6feb3fd6e112c96e9daf23e3a9c8a334e7044650471aaa9e") (hex "f429821ddf89c9df3c7fbb5aa6fadb6c246d75ceede53173ce59d70dde375d14")
  , leafD 0 (hex "5e7ccfedd44c90423b191ecca1eb21dfbac865d561bace8c0f3e94ae7edf4440") (hex "7c3715aba2db74d565a6ce6cc72f20d9cb4652ddb29efe6268be15b105e40911")
  ]

-- Prefix vectors from mpf-prefix-fixture.ak
forkVecBefore, forkVecAfter, forkVecKey, forkVecVal, droppedForkPrefixRoot :: ByteString
forkVecBefore = hex "a3cb6c7cc11c8ab91629b7fa17089818c9751c5a9a0f256b0449acc17a6fb5b7"
forkVecAfter = hex "aae9218b732ed0dd511191290953ea78b87bf1d3a9e53fa0d2753fe678c9ba9b"
forkVecKey = hex "abababababababababababababababababababababababababababab001f"
forkVecVal = "\x01"
droppedForkPrefixRoot = hex "c8aa9e6b96398745d8c5ec972fc6a0f3baaf7cbe154b9fcd5ae642d8ffa82f36"

forkVecProof :: [Data]
forkVecProof =
  [ branchD 0 (hex "bd3871c02105e5ec24751ba8fb1a5e6d285cdcc8399993a0ca82b26f5ae179d65fed1c2681e29bbb4baed7e7d2a0f618637b48308f351ef786980f3dcdf001205318b031fecedfbfb987a7db1e2fcbb1c1d1c82dbf31e099558ddab0e96e3d38c73adabe2c5d1f9741c04a9dc2e856e29ecb6b96346905f7fb7b266b7865c857")
  , branchD 0 (hex "42a0d1b9e50273451d2a93f195a000843d6a0c114672d0b5fadbf8fce300fb90b6be92c2f492c9bce1b8ecac7b530487537b2f448a80be834ad7a21df127a5468fe7d543b2434538a0c6d78fae96ed7f767ed36752ce7c1f54242d57eeaaf059cec5360efb71d228292cdf2b52f551f199b32bda593c4a4745a9b94aa17f8c9a")
  , forkD 1 8 BS.empty (hex "2f425ececd6ad91ad57238470324c4623ff0bcd1b51f6393ce0105874e651ccb")
  ]

leafVecBefore, leafVecAfter, leafVecKey, leafVecVal :: ByteString
leafVecBefore = hex "fd518b514bd5dc0c85159d10ceecac77613825d793b5025290291b458fcbd41f"
leafVecAfter = hex "3e090fbdb93ef5cbeb10616c4f7238e36149d89d9974620230c304e36f7a517b"
leafVecKey = hex "abcd"
leafVecVal = "\x01"

leafVecProof :: [Data]
leafVecProof =
  [ leafD 1 (hex "9706e52f00c679e548b5155af5026f5af4130d7a15c990a791fff8d652c464f5") (bs 32 0x11)
  , branchD 0 (bs 128 0x22)
  ]

-- Terminal neighbour fixtures from mpf-terminal-neighbour.test.ak
kA, kB, kC, kD, vA, vB, vC, vD :: ByteString
kA = "\x04"
kB = "\x01\x06"
kC = "\x05"
kD = "\x00\x00\x71"
vA = "\x0a"
vB = "\x0b"
vC = "\x0c"
vD = "\x0d"

pA, pB, pC, pD :: ByteString
pA = blake256 kA
pB = blake256 kB
pC = blake256 kC
pD = blake256 kD

aAndB, onlyB, aBC, bAndC, aAndD, onlyD :: ByteString
aAndB = includingRootM pA (blake256 vA) 0 [leafD 1 pB (blake256 vB)]
onlyB = leafAt pB 0 vB
aBC = includingRootM pA (blake256 vA) 0 [leafD 0 pC (blake256 vC), leafD 0 pB (blake256 vB)]
bAndC = excludingRootM pA 0 [leafD 0 pC (blake256 vC), leafD 0 pB (blake256 vB)]
aAndD = includingRootM pA (blake256 vA) 0 [leafD 3 pD (blake256 vD)]
onlyD = leafAt pD 0 vD

-- Synthetic adversarial Branch steps (mirror of mpf-chunked-proof-v1.test.ak)
branchNeighbors :: Integer -> ByteString
branchNeighbors seed =
  let a = blake256 (serialised (I seed))
      b = blake256 a
      c = blake256 b
      d = blake256 c
   in a <> b <> c <> d

advBranchSteps :: Int -> [Data]
advBranchSteps n = [branchD 0 (branchNeighbors (fromIntegral i)) | i <- reverse [0 .. n - 1]]

-- Probe cases: mpf_proof_v1 (13 probes) ---------------------------------------

forkNeighborCases :: [ProbeCase]
forkNeighborCases =
  [ ProbeCase "cost: max remaining 62B prefix at next_cursor 1" [I 1, nb (bs 62 0x0f)] (Returns (boolD True))
  , ProbeCase "cost: empty prefix at deepest next_cursor 63" [I 63, nb BS.empty] (Returns (boolD True))
  , ProbeCase "all 16 nibble values 0x00..0x0f accepted" [I 1, nb (BS.pack [0 .. 15])] (Returns (boolD True))
  , ProbeCase "nibble 0 and 15 accepted" [I 1, neighborD 0 BS.empty (bs 32 0xaa)] (Returns (boolD True))
  , ProbeCase "overlong 63B prefix at next_cursor 1 rejected" [I 1, nb (bs 63 0x0f)] (Returns (boolD False))
  , ProbeCase "next_cursor 64 with empty prefix rejected" [I 64, nb BS.empty] (Returns (boolD False))
  , ProbeCase "nibble -1 rejected" [I 1, neighborD (-1) BS.empty (bs 32 0xaa)] (Returns (boolD False))
  , ProbeCase "nibble 16 rejected" [I 1, neighborD 16 BS.empty (bs 32 0xaa)] (Returns (boolD False))
  , ProbeCase "31B root rejected" [I 1, neighborD 1 BS.empty (bs 31 0xaa)] (Returns (boolD False))
  , ProbeCase "33B root rejected" [I 1, neighborD 1 BS.empty (bs 33 0xaa)] (Returns (boolD False))
  , ProbeCase "non-nibble 0x10 at start rejected" [I 1, nb ("\x10" <> bs 61 0x0f)] (Returns (boolD False))
  , ProbeCase "non-nibble 0x10 at middle rejected" [I 1, nb (bs 31 0x00 <> "\x10" <> bs 30 0x0f)] (Returns (boolD False))
  , ProbeCase "non-nibble 0xf0 at end rejected" [I 1, nb (bs 61 0x00 <> "\xf0")] (Returns (boolD False))
  ]
  where
    nb pref = neighborD 1 pref (blake256 valFix)

terminalLeafCases :: [ProbeCase]
terminalLeafCases =
  [ ProbeCase "cost: skip 0 (empty span [0,0)) always True" [B pA, B (withNibbleChanged pA 0), I 0, I 1] (Returns (boolD True))
  , ProbeCase "cost: odd-to-odd span [1,7) matching" [B pA, B (withNibbleChanged pA 7), I 1, I 8] (Returns (boolD True))
  , ProbeCase "cost: even-to-even span [0,8) matching" [B pA, B (withNibbleChanged pA 8), I 0, I 9] (Returns (boolD True))
  , ProbeCase "even-to-odd span [0,3) matching (a vs d)" [B pA, B pD, I 0, I 4] (Returns (boolD True))
  , ProbeCase "odd-to-even span [1,6) matching" [B pA, B (withNibbleChanged pA 6), I 1, I 7] (Returns (boolD True))
  , ProbeCase "single odd nibble [1,2) mismatch" [B pA, B (withNibbleChanged pA 1), I 1, I 3] (Returns (boolD False))
  , ProbeCase "single even nibble [0,1) mismatch" [B pA, B (withNibbleChanged pA 0), I 0, I 2] (Returns (boolD False))
  , ProbeCase "odd-to-odd span [1,7) mismatch at start (nibble 1)" [B pA, B (withNibbleChanged pA 1), I 1, I 8] (Returns (boolD False))
  , ProbeCase "odd-to-odd span [1,7) mismatch in middle (nibble 4)" [B pA, B (withNibbleChanged pA 4), I 1, I 8] (Returns (boolD False))
  , ProbeCase "odd-to-odd span [1,7) mismatch at end (nibble 6)" [B pA, B (withNibbleChanged pA 6), I 1, I 8] (Returns (boolD False))
  , ProbeCase "even-to-odd span [0,3) mismatch at nibble 2" [B pA, B (withNibbleChanged pD 2), I 0, I 4] (Returns (boolD False))
  ]

terminalBranchCases :: [ProbeCase]
terminalBranchCases =
  [ ProbeCase "cost: two occupied groups (n1 + n8) ignores empty opening" [B (nb [5, 4, 12] 5), B BS.empty] (Returns (boolD True))
  , ProbeCase "two occupied groups ignores garbage opening" [B (nb [5, 4, 12] 5), B "\xde\xad\xbe\xef"] (Returns (boolD True))
  , ProbeCase "cost: lone n2 opened at depth 0 (slots 6,7)" [B (nb [5, 6, 7] 5), B (op [5, 6, 7] 5)] (Returns (boolD True))
  , ProbeCase "cost: lone n4 opened at depth 1 left (slots 0,1)" [B (nb [5, 0, 1] 5), B (op [5, 0, 1] 5)] (Returns (boolD True))
  , ProbeCase "lone n4 opened at depth 1 right (slots 2,3)" [B (nb [5, 2, 3] 5), B (op [5, 2, 3] 5)] (Returns (boolD True))
  , ProbeCase "cost: lone n8 opened at depth 2 left-right (cross-lang golden 10,11)" [B (nb [5, 10, 11] 5), B crossLangOpening] (Returns (boolD True))
  , ProbeCase "lone n8 opened at depth 2 right-right (slots 14,15)" [B (nb [5, 14, 15] 5), B (op [5, 14, 15] 5)] (Returns (boolD True))
  , ProbeCase "lone n8 non-zero side byte 0x02 acts as right" [B (nb [5, 10, 11] 5), B ("\x00\x02" <> BS.drop 2 crossLangOpening)] (Returns (boolD True))
  , ProbeCase "no other children rejected" [B (nullHash8M <> nullHash4M <> nullHash2M <> nullHashM), B BS.empty] (Returns (boolD False))
  , ProbeCase "lone n1 rejected with empty opening" [B (nb [5, 4] 5), B BS.empty] (Returns (boolD False))
  , ProbeCase "lone n1 rejected with forged 64B opening" [B (nb [5, 4] 5), B (bs 64 0x11)] (Returns (boolD False))
  , ProbeCase "lone n8 single child (slot 8) null right half rejected" [B (nb [5, 8] 5), B ("\x00\x00" <> h8 <> nullHashM)] (Returns (boolD False))
  , ProbeCase "lone n8 single child (slot 9) null left half rejected" [B (nb [5, 9] 5), B ("\x00\x00" <> nullHashM <> h9)] (Returns (boolD False))
  , ProbeCase "lone n8 opening with wrong side byte rejected" [B (nb [5, 8, 9] 5), B ("\x01\x00" <> h8 <> h9)] (Returns (boolD False))
  , ProbeCase "lone n8 opening with swapped halves rejected" [B (nb [5, 8, 9] 5), B ("\x00\x00" <> h9 <> h8)] (Returns (boolD False))
  , ProbeCase "lone n8 opening too deep (depth 3 below single slot) rejected" [B (nb [5, 8, 9] 5), B ("\x00\x00\x00" <> h8 <> h9)] (Returns (boolD False))
  , ProbeCase "lone n2 opening below single slot (depth 1) rejected" [B (nbBelow 6), B ("\x00" <> l1 <> l2)] (Returns (boolD False))
  , ProbeCase "lone n8 short opening rejected" [B (nb [5, 8, 9] 5), B (BS.drop 1 (op [5, 8, 9] 5))] (Returns (boolD False))
  ]
  where
    nb slots me = neighborsOf (slotChildren slots) me
    op slots me = openingOf (slotChildren slots) me
    crossLangOpening = hex "000124ad99ebbc63b632ebc3667337d6acf7309b9129dd2991caa9422f307381c91d9b61e4dff12c06adfb269d41e9cc73eb8592229e3f7bba464971d09ef9387a92"
    h8 = leafAt (slotPath 8) 1 (slotKey 8)
    h9 = leafAt (slotPath 9) 1 (slotKey 9)
    l1 = blake256 "\x01"
    l2 = blake256 "\x02"
    nbBelow slot = neighborsOf (childrenOf [(5, l1), (slot, combineM l1 l2)]) 5

hasCases :: [ProbeCase]
hasCases =
  [ ProbeCase "cost: singleton empty proof" [B singletonRoot, B keyFix, B valFix, List []] (Returns (boolD True))
  , ProbeCase "cost: 3-step prefix fork vector" [B forkVecBefore, B forkVecKey, B forkVecVal, List forkVecProof] (Returns (boolD True))
  , ProbeCase "cost: 2-step prefix leaf vector" [B leafVecBefore, B leafVecKey, B leafVecVal, List leafVecProof] (Returns (boolD True))
  , ProbeCase "cost: 16-step adversarial Branch proof" [B r16, B keyFix, B valFix, List s16] (Returns (boolD True))
  , ProbeCase "wrong root returns False" [B nullHashM, B keyFix, B valFix, List []] (Returns (boolD False))
  , ProbeCase "non-32B root returns False" [B "\x01\x02", B keyFix, B valFix, List []] (Returns (boolD False))
  , ProbeCase "same-nibble fork returns False (total, no abort)" [B nullHashM, B keyFix, B valFix, List [forkD 0 (fromIntegral (nibbleM (blake256 keyFix) 0)) BS.empty nullHashM]] (Returns (boolD False))
  , ProbeCase "oversized skip 64 returns False" [B nullHashM, B keyFix, B valFix, List [forkD 64 1 BS.empty nullHashM]] (Returns (boolD False))
  , ProbeCase "negative skip -1 returns False" [B nullHashM, B keyFix, B valFix, List [branchD (-1) (bs 128 0x11)]] (Returns (boolD False))
  , ProbeCase "bad branch width 127B returns False" [B nullHashM, B keyFix, B valFix, List [branchD 0 (bs 127 0x11)]] (Returns (boolD False))
  , ProbeCase "bad fork prefix byte 0x10 returns False" [B nullHashM, B keyFix, B valFix, List [forkD 0 ((fromIntegral (nibbleM (blake256 keyFix) 0) + 1) `mod` 16) "\x10" nullHashM]] (Returns (boolD False))
  , ProbeCase "deep fork prefix past path (32B at skip 31) returns False" [B deepInc32, B kA, B vA, List [deepStep32]] (Returns (boolD False))
  , ProbeCase "short leaf key 31B returns False" [B nullHashM, B keyFix, B valFix, List [leafD 0 (bs 31 0xaa) (bs 32 0xbb)]] (Returns (boolD False))
  , ProbeCase "equal leaf nibble returns False" [B singletonRoot, B keyFix, B valFix, List [leafD 0 (blake256 keyFix) (blake256 valFix)]] (Returns (boolD False))
  , ProbeCase "65-step proof (>64 nibbles) returns False" [B r16, B keyFix, B valFix, List (advBranchSteps 65)] (Returns (boolD False))
  ]
  where
    s16 = advBranchSteps 16
    r16 = includingRootM (blake256 keyFix) (blake256 valFix) 0 s16
    (deepInc32, _, deepStep32) = deepForkFix 32

hasValueHashCases :: [ProbeCase]
hasValueHashCases =
  [ ProbeCase "cost: singleton empty proof" [B singletonRoot, B keyFix, B (blake256 valFix), List []] (Returns (boolD True))
  , ProbeCase "cost: 16-step adversarial Branch proof" [B r16, B keyFix, B (blake256 valFix), List s16] (Returns (boolD True))
  , ProbeCase "wrong value_hash returns False" [B singletonRoot, B keyFix, B (blake256 absValFix), List []] (Returns (boolD False))
  , ProbeCase "non-32B value_hash returns False" [B singletonRoot, B keyFix, B "\x01\x02", List []] (Returns (boolD False))
  , ProbeCase "non-32B root returns False" [B "\x01\x02", B keyFix, B (blake256 valFix), List []] (Returns (boolD False))
  ]
  where
    s16 = advBranchSteps 16
    r16 = includingRootM (blake256 keyFix) (blake256 valFix) 0 s16

libraryRootCases :: [ProbeCase]
libraryRootCases =
  [ ProbeCase "cost: empty_merkle_tree_root -> null_hash" [B emptyMerkleTreeRoot] (Returns (B nullHashM))
  , ProbeCase "cost: non-empty root unchanged" [B fruitsRoot] (Returns (B fruitsRoot))
  , ProbeCase "null_hash unchanged" [B nullHashM] (Returns (B nullHashM))
  ]

committedRootCases :: [ProbeCase]
committedRootCases =
  [ ProbeCase "cost: null_hash -> empty_merkle_tree_root" [B nullHashM] (Returns (B emptyMerkleTreeRoot))
  , ProbeCase "cost: non-empty root unchanged" [B fruitsRoot] (Returns (B fruitsRoot))
  , ProbeCase "empty_merkle_tree_root unchanged" [B emptyMerkleTreeRoot] (Returns (B emptyMerkleTreeRoot))
  ]

doesNotHaveCases :: [ProbeCase]
doesNotHaveCases =
  [ ProbeCase "cost: empty_merkle_tree_root sentinel" [B emptyMerkleTreeRoot, B keyFix, List []] (Returns (boolD True))
  , ProbeCase "null_hash empty trie" [B nullHashM, B keyFix, List []] (Returns (boolD True))
  , ProbeCase "cost: populated fruits 3-step absence proof" [B fruitsRoot, B fruitsAbsentKey, List fruitsAbsenceProof] (Returns (boolD True))
  , ProbeCase "cost: 3-step prefix fork absence" [B forkVecAfter, B forkVecKey, List forkVecProof] (Returns (boolD True))
  , ProbeCase "dropped fork prefix root rejected" [B droppedForkPrefixRoot, B forkVecKey, List forkVecProof] (Returns (boolD False))
  , ProbeCase "unproven root with empty proof rejected" [B (bs 32 0x11), B keyFix, List []] (Returns (boolD False))
  , ProbeCase "present singleton rejected" [B singletonRoot, B keyFix, List [leafD 0 (blake256 keyFix) (blake256 valFix)]] (Returns (boolD False))
  , ProbeCase "inflated terminal leaf skip rejected" [B onlyB, B kA, List [leafD 2 pB (blake256 vB)]] (Returns (boolD False))
  , ProbeCase "odd-cursor fork masquerade rejected" [B bAndC, B kA, List [leafD 0 pC (blake256 vC), oddForkMasq pB vB]] (Returns (boolD False))
  , ProbeCase "non-32B root rejected" [B "\xaa", B keyFix, List []] (Returns (boolD False))
  , ProbeCase "bad branch width rejected" [B nullHashM, B keyFix, List [branchD 0 "\x00"]] (Returns (boolD False))
  ]

deepForkFix :: Int -> (ByteString, ByteString, Data)
deepForkFix prefLen =
  let nbNib = (nibbleM pA 31 + 1) `mod` 16
      pref = bs prefLen 0x00
      r = blake256 "\x0d"
      inc = combineM (nibblesM pA 0 31) (sparse16M (nibbleM pA 31) (leafAt pA 32 vA) nbNib (combineM pref r))
      exc = combineM (nibblesM pA 0 31 <> BS.cons (fromIntegral nbNib) pref) r
   in (inc, exc, forkD 31 (fromIntegral nbNib) pref r)

oddForkMasq :: ByteString -> ByteString -> Data
oddForkMasq p v = forkD 0 0 (BS.drop 1 (suffixM p 1)) (blake256 v)

insertCases :: [ProbeCase]
insertCases =
  [ ProbeCase "cost: empty_merkle_tree_root sentinel -> singleton" [B emptyMerkleTreeRoot, B keyFix, B valFix, List []] (Returns (optD (Just (B singletonRoot))))
  , ProbeCase "null_hash -> singleton" [B nullHashM, B keyFix, B valFix, List []] (Returns (optD (Just (B singletonRoot))))
  , ProbeCase "cost: 3-step prefix fork vector" [B forkVecAfter, B forkVecKey, B forkVecVal, List forkVecProof] (Returns (optD (Just (B forkVecBefore))))
  , ProbeCase "cost: 2-step prefix leaf vector" [B leafVecAfter, B leafVecKey, B leafVecVal, List leafVecProof] (Returns (optD (Just (B leafVecBefore))))
  , ProbeCase "terminal leaf with skip 1 (only_b -> a_and_b)" [B onlyB, B kA, B vA, List [leafD 1 pB (blake256 vB)]] (Returns (optD (Just (B aAndB))))
  , ProbeCase "odd-cursor terminal leaf (b_and_c -> a_b_and_c)" [B bAndC, B kA, B vA, List [leafD 0 pC (blake256 vC), leafD 0 pB (blake256 vB)]] (Returns (optD (Just (B aBC))))
  , ProbeCase "longer skip 3 terminal leaf (only_d -> a_and_d)" [B onlyD, B kA, B vA, List [leafD 3 pD (blake256 vD)]] (Returns (optD (Just (B aAndD))))
  , ProbeCase "deep fork prefix 31 accepted" [B deepExc31, B kA, B vA, List [deepStep31]] (Returns (optD (Just (B deepInc31))))
  , ProbeCase "cost: 16-step adversarial Branch insert" [B exc16, B keyFix, B valFix, List s16] (Returns (optD (Just (B inc16))))
  , ProbeCase "dropped fork prefix root returns None" [B droppedForkPrefixRoot, B forkVecKey, B forkVecVal, List forkVecProof] (Returns (optD Nothing))
  , ProbeCase "inflated terminal leaf skip returns None" [B onlyB, B kA, B vA, List [leafD 2 pB (blake256 vB)]] (Returns (optD Nothing))
  , ProbeCase "odd-cursor fork masquerade returns None" [B bAndC, B kA, B vA, List [leafD 0 pC (blake256 vC), oddForkMasq pB vB]] (Returns (optD Nothing))
  , ProbeCase "deep fork prefix 32 past path returns None" [B deepExc32, B kA, B vA, List [deepStep32]] (Returns (optD Nothing))
  , ProbeCase "wrong predecessor returns None" [B singletonRoot, B keyFix, B valFix, List []] (Returns (optD Nothing))
  , ProbeCase "non-32B root returns None" [B "\x01\x02", B keyFix, B valFix, List []] (Returns (optD Nothing))
  , ProbeCase "bad skip 64 returns None" [B nullHashM, B keyFix, B valFix, List [forkD 64 1 BS.empty nullHashM]] (Returns (optD Nothing))
  , ProbeCase "bad branch width returns None" [B nullHashM, B keyFix, B valFix, List [branchD 0 "\x00"]] (Returns (optD Nothing))
  , ProbeCase "65-step proof returns None" [B exc16, B keyFix, B valFix, List (advBranchSteps 65)] (Returns (optD Nothing))
  ]
  where
    (deepInc31, deepExc31, deepStep31) = deepForkFix 31
    (_, deepExc32, deepStep32) = deepForkFix 32
    s16 = advBranchSteps 16
    exc16 = excludingRootM (blake256 keyFix) 0 s16
    inc16 = includingRootM (blake256 keyFix) (blake256 valFix) 0 s16

updateCases :: [ProbeCase]
updateCases =
  [ ProbeCase "cost: singleton empty proof update" [B singletonRoot, B keyFix, B valFix, B valNextFix, List []] (Returns (optD (Just (B singletonNext))))
  , ProbeCase "cost: 3-step prefix fork update" [B forkVecBefore, B forkVecKey, B forkVecVal, B valNextFix, List forkVecProof] (Returns (optD (Just (B forkNext))))
  , ProbeCase "cost: 2-step prefix leaf update" [B leafVecBefore, B leafVecKey, B leafVecVal, B valNextFix, List leafVecProof] (Returns (optD (Just (B leafNext))))
  , ProbeCase "cost: 16-step adversarial Branch update" [B inc16, B keyFix, B valFix, B valNextFix, List s16] (Returns (optD (Just (B next16))))
  , ProbeCase "wrong predecessor returns None" [B nullHashM, B keyFix, B valFix, B valNextFix, List []] (Returns (optD Nothing))
  , ProbeCase "wrong old_value returns None" [B singletonRoot, B keyFix, B absValFix, B valNextFix, List []] (Returns (optD Nothing))
  , ProbeCase "non-32B root returns None" [B "\x01", B keyFix, B valFix, B valNextFix, List []] (Returns (optD Nothing))
  , ProbeCase "bad branch width returns None" [B singletonRoot, B keyFix, B valFix, B valNextFix, List [branchD 0 "\x00"]] (Returns (optD Nothing))
  , ProbeCase "65-step proof returns None" [B inc16, B keyFix, B valFix, B valNextFix, List (advBranchSteps 65)] (Returns (optD Nothing))
  ]
  where
    singletonNext = leafAt (blake256 keyFix) 0 valNextFix
    forkNext = includingRootM (blake256 forkVecKey) (blake256 valNextFix) 0 forkVecProof
    leafNext = includingRootM (blake256 leafVecKey) (blake256 valNextFix) 0 leafVecProof
    s16 = advBranchSteps 16
    inc16 = includingRootM (blake256 keyFix) (blake256 valFix) 0 s16
    next16 = includingRootM (blake256 keyFix) (blake256 valNextFix) 0 s16

deleteCases :: [ProbeCase]
deleteCases =
  [ ProbeCase "cost: singleton empty proof -> Some null_hash" [B singletonRoot, B keyFix, B valFix, List [], B BS.empty] (Returns (optD (Just (B nullHashM))))
  , ProbeCase "cost: 3-step prefix fork delete" [B forkVecBefore, B forkVecKey, B forkVecVal, List forkVecProof, B BS.empty] (Returns (optD (Just (B forkVecAfter))))
  , ProbeCase "cost: 2-step prefix leaf delete" [B leafVecBefore, B leafVecKey, B leafVecVal, List leafVecProof, B BS.empty] (Returns (optD (Just (B leafVecAfter))))
  , ProbeCase "terminal leaf with skip 1 (a_and_b -> only_b)" [B aAndB, B kA, B vA, List [leafD 1 pB (blake256 vB)], B BS.empty] (Returns (optD (Just (B onlyB))))
  , ProbeCase "tampered terminal leaf key (nibble 0) returns None" [B aAndB, B kA, B vA, List [leafD 1 ("\x7a" <> BS.drop 1 pB) (blake256 vB)], B BS.empty] (Returns (optD Nothing))
  , ProbeCase "odd-cursor terminal leaf delete (a_b_and_c -> b_and_c)" [B aBC, B kA, B vA, List [leafD 0 pC (blake256 vC), leafD 0 pB (blake256 vB)], B BS.empty] (Returns (optD (Just (B bAndC))))
  , ProbeCase "longer skip 3 terminal leaf delete (a_and_d -> only_d)" [B aAndD, B kA, B vA, List [leafD 3 pD (blake256 vD)], B BS.empty] (Returns (optD (Just (B onlyD))))
  , ProbeCase "tampered longer skip (nibble 2) returns None" [B aAndD, B kA, B vA, List [leafD 3 (withNibbleChanged pD 2) (blake256 vD)], B BS.empty] (Returns (optD Nothing))
  , ProbeCase "deep fork prefix 31 accepted" [B deepInc31, B kA, B vA, List [deepStep31], B BS.empty] (Returns (optD (Just (B deepExc31))))
  , ProbeCase "deep fork prefix 32 refused" [B deepInc32, B kA, B vA, List [deepStep32], B BS.empty] (Returns (optD Nothing))
  , ProbeCase "cost: terminal Branch two groups (slots 4,12)" [B (slotsRoot [5, 4, 12]), B (slotKey 5), B (slotKey 5), List [branchD 0 (neighborsOf (slotChildren [5, 4, 12]) 5)], B BS.empty] (Returns (optD (Just (B (slotsRoot [4, 12])))))
  , ProbeCase "cost: terminal Branch lone n8 opened depth 2 (slots 10,11)" [B (slotsRoot [5, 10, 11]), B (slotKey 5), B (slotKey 5), List [branchD 0 (neighborsOf (slotChildren [5, 10, 11]) 5)], B (openingOf (slotChildren [5, 10, 11]) 5)] (Returns (optD (Just (B (slotsRoot [10, 11])))))
  , ProbeCase "terminal Branch lone n4 opened depth 1 (slots 0,1)" [B (slotsRoot [5, 0, 1]), B (slotKey 5), B (slotKey 5), List [branchD 0 (neighborsOf (slotChildren [5, 0, 1]) 5)], B (openingOf (slotChildren [5, 0, 1]) 5)] (Returns (optD (Just (B (slotsRoot [0, 1])))))
  , ProbeCase "terminal Branch lone n2 opened depth 0 (slots 6,7)" [B (slotsRoot [5, 6, 7]), B (slotKey 5), B (slotKey 5), List [branchD 0 (neighborsOf (slotChildren [5, 6, 7]) 5)], B (openingOf (slotChildren [5, 6, 7]) 5)] (Returns (optD (Just (B (slotsRoot [6, 7])))))
  , ProbeCase "terminal Branch single-child masquerade (slot 12) refused" [B (slotsRoot [5, 12]), B (slotKey 5), B (slotKey 5), List [branchD 0 (neighborsOf (slotChildren [5, 12]) 5)], B BS.empty] (Returns (optD Nothing))
  , ProbeCase "terminal Branch single-child masquerade (slot 4 / n1) refused" [B (slotsRoot [5, 4]), B (slotKey 5), B (slotKey 5), List [branchD 0 (neighborsOf (slotChildren [5, 4]) 5)], B BS.empty] (Returns (optD Nothing))
  , ProbeCase "terminal Branch lone n8 with wrong opening refused" [B (slotsRoot [5, 8, 9]), B (slotKey 5), B (slotKey 5), List [branchD 0 (neighborsOf (slotChildren [5, 8, 9]) 5)], B BS.empty] (Returns (optD Nothing))
  , ProbeCase "cost: non-terminal Branch exempt from two-children rule (golden)" [B twoFrameBefore, B (slotKey 5), B (slotKey 5), List [branchD 0 twoFrameNeighbors, leafD 0 (blake256 "\x00\x0a") (blake256 "\x00\x0a")], B BS.empty] (Returns (optD (Just (B twoFrameAfter))))
  , ProbeCase "wrong predecessor returns None" [B nullHashM, B keyFix, B valFix, List [], B BS.empty] (Returns (optD Nothing))
  , ProbeCase "non-32B root returns None" [B "\x01", B keyFix, B valFix, List [], B BS.empty] (Returns (optD Nothing))
  , ProbeCase "65-step proof returns None" [B singletonRoot, B keyFix, B valFix, List (advBranchSteps 65), B BS.empty] (Returns (optD Nothing))
  ]
  where
    (deepInc31, deepExc31, deepStep31) = deepForkFix 31
    (deepInc32, _, deepStep32) = deepForkFix 32
    twoFrameBefore = hex "deea504f5dd62d0f93f1d187a6108222fec6169d866ee5f98beb7f5113c01a0b"
    twoFrameAfter = hex "9a08e7fa845a1c0024c7e3f9d04b94e507b98b573e48b7b690746c9af9a4ad3c"
    twoFrameNeighbors = hex "2ab79ee3f8c7b358e94d8f1fc9cbf21ccf39362e19a522bb89366e5446fde48585c09af929492a871e4fae32d9d5c36e352471cd659bcdb61de08f1722acc3b10eb923b0cbd24df54401d998531feead35a47a99f4deed205de4af81120f97610000000000000000000000000000000000000000000000000000000000000000"

maxStepsCases :: [ProbeCase]
maxStepsCases =
  [ ProbeCase "cost: 0 steps <= 0" [List [], I 0] (Returns (boolD True))
  , ProbeCase "0 steps <= -1 is False" [List [], I (-1)] (Returns (boolD False))
  , ProbeCase "cost: 16 steps <= 16" [List (advBranchSteps 16), I 16] (Returns (boolD True))
  , ProbeCase "16 steps <= 15 is False" [List (advBranchSteps 16), I 15] (Returns (boolD False))
  , ProbeCase "3 steps <= 16 is True" [List (advBranchSteps 3), I 16] (Returns (boolD True))
  ]

-- Chunked proof fixtures & independent models ---------------------------------

domainD :: Integer -> Data
domainD tag = Constr tag []

commitModel :: Integer -> ByteString -> Integer -> ByteString
commitModel dom phasR cnt
  | cnt == 0 && phasR == emptyMerkleTreeRoot = emptyMerkleTreeRoot
  | otherwise = blake256 ("MidgardRootCountV1" <> serialised (domainD dom) <> phasR <> serialised (I cnt))

-- | Build a HeaderV1 with distinct counted roots & counts for all 7 domains.
distinctHeaderD :: Data
distinctHeaderD =
  Constr
    0
    [ B emptyMerkleTreeRoot -- 0: prev_utxos_root
    , B emptyMerkleTreeRoot -- 1: utxos_root
    , B (commitModel 0 (bs 32 0x10) 10) -- 2: withdrawals_root (dom 0)
    , B (commitModel 1 (bs 32 0x11) 11) -- 3: forced_transactions_root (dom 1)
    , B (commitModel 2 (bs 32 0x12) 12) -- 4: transactions_root (dom 2)
    , B (commitModel 3 (bs 32 0x13) 13) -- 5: deposits_root (dom 3)
    , B (commitModel 4 (bs 32 0x14) 14) -- 6: transition_trace_root (dom 4 -> field 14!)
    , B (commitModel 5 (bs 32 0x15) 15) -- 7: event_to_step_root (dom 5 -> field 13!)
    , B (commitModel 6 (bs 32 0x16) 16) -- 8: validation_traces_root (dom 6)
    , I 10 -- 9: withdrawal_count
    , I 11 -- 10: forced_transaction_count
    , I 12 -- 11: l2_transaction_count
    , I 13 -- 12: deposit_count
    , I 15 -- 13: total_event_count (dom 5!)
    , I 14 -- 14: transition_step_count (dom 4!)
    , I 16 -- 15: validation_trace_count
    , I 1_000
    , I 2_000
    , I 10
    , I 0
    , I 44
    , I 155_381
    , I 0
    , B (bs 28 0x00)
    , B (bs 28 0x26)
    , I 1
    ]

emptyHeaderD :: Data
emptyHeaderD =
  Constr
    0
    [ B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , B emptyMerkleTreeRoot
    , I 0
    , I 0
    , I 0
    , I 0
    , I 0
    , I 0
    , I 0
    , I 1_000
    , I 2_000
    , I 10
    , I 0
    , I 44
    , I 155_381
    , I 0
    , B (bs 28 0x00)
    , B (bs 28 0x26)
    , I 1
    ]

ownerFix, hdrHashFix, targetKeyFix, absNbKeyFix, targetValHashFix, absNbValHashFix, chunkHolderHash :: ByteString
ownerFix = bs 28 0x11
hdrHashFix = bs 28 0x22
targetKeyFix = bs 32 0x33
absNbKeyFix = bs 32 0x44
targetValHashFix = bs 32 0x55
absNbValHashFix = bs 32 0x66
chunkHolderHash = bs 28 0x77

challengeD :: ByteString -> ByteString -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Data
challengeD own hh dom tk tvh er cnt mode =
  Constr 0 [B own, B hh, domainD dom, B tk, B tvh, B er, I cnt, Constr mode []]

memChallenge :: ByteString -> Data
memChallenge er = challengeD ownerFix hdrHashFix 2 targetKeyFix targetValHashFix er 1_000 0

nonMemChallenge :: ByteString -> Integer -> Data
nonMemChallenge er cnt = challengeD ownerFix hdrHashFix 2 targetKeyFix targetValHashFix er cnt 1

chunkDatumD :: [Data] -> Data
chunkDatumD steps = Constr 0 [List steps]

-- | Build a TxInInfo with deterministic TxOutRef ordering (index 0, 1, 2, ...).
refInputWith :: Integer -> OutputDatum -> TxInInfo
refInputWith idx od =
  TxInInfo
    (TxOutRef (TxId (Builtins.toBuiltin (bs 32 0x10))) idx)
    (TxOut (Address (ScriptCredential (ScriptHash (Builtins.toBuiltin chunkHolderHash))) Nothing) (adaValue 2_000_000) od Nothing)

chunkRef :: Integer -> [Data] -> TxInInfo
chunkRef idx steps = refInputWith idx (OutputDatum (Datum (dataToBuiltinData (chunkDatumD steps))))

publishRefs :: [Data] -> [TxInInfo]
publishRefs = go 0
  where
    go _ [] = []
    go i xs =
      let (h, t) = splitAt 16 xs
       in chunkRef i h : go (i + 1) t

withRefs :: [TxInInfo] -> Tx -> Tx
withRefs refs tx = tx {referenceInputs = refs}

finalizeD :: [Integer] -> Data
finalizeD idxs = Constr 0 [List (I <$> idxs)]

-- Probe cases: mpf_chunked_proof_v1 (9 probes) --------------------------------

headerCountedCommitmentCases :: [ProbeCase]
headerCountedCommitmentCases =
  [ ProbeCase "cost: domain 0 Withdrawals" [distinctHeaderD, domainD 0] (Returns (List [B (commitModel 0 (bs 32 0x10) 10), I 10]))
  , ProbeCase "domain 1 ForcedTransactionsV1" [distinctHeaderD, domainD 1] (Returns (List [B (commitModel 1 (bs 32 0x11) 11), I 11]))
  , ProbeCase "domain 2 TransactionsV1" [distinctHeaderD, domainD 2] (Returns (List [B (commitModel 2 (bs 32 0x12) 12), I 12]))
  , ProbeCase "domain 3 Deposits" [distinctHeaderD, domainD 3] (Returns (List [B (commitModel 3 (bs 32 0x13) 13), I 13]))
  , ProbeCase "cost: domain 4 TransitionTrace (swapped field 14)" [distinctHeaderD, domainD 4] (Returns (List [B (commitModel 4 (bs 32 0x14) 14), I 14]))
  , ProbeCase "cost: domain 5 EventToStep (swapped field 13)" [distinctHeaderD, domainD 5] (Returns (List [B (commitModel 5 (bs 32 0x15) 15), I 15]))
  , ProbeCase "domain 6 ValidationTraces" [distinctHeaderD, domainD 6] (Returns (List [B (commitModel 6 (bs 32 0x16) 16), I 16]))
  ]

challengeMatchesHeaderCases :: [ProbeCase]
challengeMatchesHeaderCases =
  [ ProbeCase "cost: matching domain 4 TransitionTrace" [ch 4 (bs 32 0x14) 14, distinctHeaderD, B hdrHashFix, domainD 4] (Returns (boolD True))
  , ProbeCase "cost: matching domain 5 EventToStep" [ch 5 (bs 32 0x15) 15, distinctHeaderD, B hdrHashFix, domainD 5] (Returns (boolD True))
  , ProbeCase "matching empty domain 2 count 0" [ch 2 emptyMerkleTreeRoot 0, emptyHeaderD, B hdrHashFix, domainD 2] (Returns (boolD True))
  , ProbeCase "wrong header_hash returns False" [ch 4 (bs 32 0x14) 14, distinctHeaderD, B (bs 28 0x99), domainD 4] (Returns (boolD False))
  , ProbeCase "challenge domain mismatch returns False" [ch 5 (bs 32 0x14) 14, distinctHeaderD, B hdrHashFix, domainD 4] (Returns (boolD False))
  , ProbeCase "wrong expected_root returns False" [ch 4 (bs 32 0x99) 14, distinctHeaderD, B hdrHashFix, domainD 4] (Returns (boolD False))
  , ProbeCase "wrong expected_leaf_count returns False" [ch 4 (bs 32 0x14) 15, distinctHeaderD, B hdrHashFix, domainD 4] (Returns (boolD False))
  ]
  where
    ch dom phasR cnt = challengeD ownerFix hdrHashFix dom targetKeyFix targetValHashFix phasR cnt 0

challengeWellFormedCases :: [ProbeCase]
challengeWellFormedCases =
  [ ProbeCase "cost: valid Membership challenge" [memChallenge (bs 32 0xaa)] (Returns (boolD True))
  , ProbeCase "cost: valid NonMembership empty trie (count 0)" [nonMemChallenge emptyMerkleTreeRoot 0] (Returns (boolD True))
  , ProbeCase "Membership with count 0 rejected" [challengeD ownerFix hdrHashFix 2 targetKeyFix targetValHashFix (bs 32 0xaa) 0 0] (Returns (boolD False))
  , ProbeCase "NonMembership with count -1 rejected" [nonMemChallenge emptyMerkleTreeRoot (-1)] (Returns (boolD False))
  , ProbeCase "32B proof_owner rejected" [challengeD targetKeyFix hdrHashFix 2 targetKeyFix targetValHashFix (bs 32 0xaa) 1 0] (Returns (boolD False))
  , ProbeCase "32B challenged_header_hash rejected" [challengeD ownerFix targetKeyFix 2 targetKeyFix targetValHashFix (bs 32 0xaa) 1 0] (Returns (boolD False))
  , ProbeCase "28B target_key accepted" [challengeD ownerFix hdrHashFix 2 ownerFix targetValHashFix (bs 32 0xaa) 1 0] (Returns (boolD True))
  , ProbeCase "38B outref target_key accepted" [challengeD ownerFix hdrHashFix 2 (bs 38 0x55) targetValHashFix (bs 32 0xaa) 1 0] (Returns (boolD True))
  , ProbeCase "0B empty target_key rejected" [challengeD ownerFix hdrHashFix 2 "" targetValHashFix (bs 32 0xaa) 1 0] (Returns (boolD False))
  , ProbeCase "28B target_value_hash rejected" [challengeD ownerFix hdrHashFix 2 targetKeyFix ownerFix (bs 32 0xaa) 1 0] (Returns (boolD False))
  , ProbeCase "28B expected_root rejected" [challengeD ownerFix hdrHashFix 2 targetKeyFix targetValHashFix ownerFix 1 0] (Returns (boolD False))
  ]

chunkWellFormedCases :: [ProbeCase]
chunkWellFormedCases =
  [ ProbeCase "cost: 1 Branch step" [chunkDatumD (advBranchSteps 1)] (Returns (boolD True))
  , ProbeCase "cost: 16 wide Branch steps (2230B <= 2304B)" [chunkDatumD (advBranchSteps 16)] (Returns (boolD True))
  , ProbeCase "0 steps rejected" [chunkDatumD []] (Returns (boolD False))
  , ProbeCase "17 steps rejected" [chunkDatumD (advBranchSteps 17)] (Returns (boolD False))
  , ProbeCase "16 steps exceeding 2304B (oversized neighbors) rejected" [chunkDatumD (replicate 16 (branchD 0 (bs 150 0xaa)))] (Returns (boolD False))
  ]

chunkIndicesCases :: [ProbeCase]
chunkIndicesCases =
  [ ProbeCase "cost: empty indices" [List []] (Returns (boolD True))
  , ProbeCase "cost: 8 indices (max)" [List (I <$> [0 .. 7])] (Returns (boolD True))
  , ProbeCase "9 indices rejected" [List (I <$> [0 .. 8])] (Returns (boolD False))
  ]

chunkDatumAtCases :: [(ProbeCase, Tx -> Tx)]
chunkDatumAtCases =
  [ (ProbeCase "cost: valid chunk at index 0" [I 0] (Returns (optD (Just (chunkDatumD s3)))), withRefs refs)
  , (ProbeCase "cost: valid chunk at index 1" [I 1] (Returns (optD (Just (chunkDatumD s1)))), withRefs refs)
  , (ProbeCase "negative index -1 returns None" [I (-1)] (Returns (optD Nothing)), withRefs refs)
  , (ProbeCase "out-of-range index 2 returns None" [I 2] (Returns (optD Nothing)), withRefs refs)
  , (ProbeCase "NoDatum returns None" [I 0] (Returns (optD Nothing)), withRefs [refInputWith 0 NoOutputDatum])
  , (ProbeCase "DatumHash returns None" [I 0] (Returns (optD Nothing)), withRefs [refInputWith 0 (OutputDatumHash (DatumHash (Builtins.toBuiltin (bs 32 0xaa))))])
  , (ProbeCase "empty chunk returns None" [I 0] (Returns (optD Nothing)), withRefs [chunkRef 0 []])
  , (ProbeCase "17-step chunk returns None" [I 0] (Returns (optD Nothing)), withRefs [chunkRef 0 (advBranchSteps 17)])
  , (ProbeCase "16-step chunk exceeding 2304B returns None" [I 0] (Returns (optD Nothing)), withRefs [chunkRef 0 (replicate 16 (branchD 0 (bs 150 0xaa)))])
  , (ProbeCase "foreign inline datum fails" [I 0] Fails, withRefs [refInputWith 0 (OutputDatum (Datum (dataToBuiltinData (B targetKeyFix))))])
  ]
  where
    s3 = advBranchSteps 3
    s1 = advBranchSteps 1
    refs = [chunkRef 0 s3, chunkRef 1 s1]

concatStepsCases :: [(ProbeCase, Tx -> Tx)]
concatStepsCases =
  [ (ProbeCase "cost: empty indices -> Some []" [List []] (Returns (optD (Just (List [])))), withRefs [])
  , (ProbeCase "cost: 2 chunks concatenated (32 steps)" [List [I 0, I 1]] (Returns (optD (Just (List s32)))), withRefs refs32)
  , (ProbeCase "out-of-range index returns None" [List [I 0, I 2]] (Returns (optD Nothing)), withRefs refs32)
  , (ProbeCase "empty chunk returns None" [List [I 0, I 1]] (Returns (optD Nothing)), withRefs [chunkRef 0 [], chunkRef 1 s3])
  , (ProbeCase "NoDatum chunk returns None" [List [I 0]] (Returns (optD Nothing)), withRefs [refInputWith 0 NoOutputDatum])
  , (ProbeCase "foreign inline datum fails" [List [I 0]] Fails, withRefs [refInputWith 0 (OutputDatum (Datum (dataToBuiltinData (B targetKeyFix))))])
  ]
  where
    s3 = advBranchSteps 3
    s32 = advBranchSteps 32
    refs32 = publishRefs s32

reachesTerminalCases :: [ProbeCase]
reachesTerminalCases =
  [ ProbeCase "cost: Membership 3-step valid" [memChallenge rMem3, List s3] (Returns (boolD True))
  , ProbeCase "cost: NonMembership empty sentinel" [nonMemChallenge emptyMerkleTreeRoot 0, List []] (Returns (boolD True))
  , ProbeCase "cost: NonMembership 6-step populated" [nonMemChallenge rNonMem6 1_000, List sNonMem6] (Returns (boolD True))
  , ProbeCase "Membership wrong root returns False" [memChallenge nullHashM, List s3] (Returns (boolD False))
  , ProbeCase "NonMembership present key returns False" [nonMemChallenge rMem3 1_000, List s3] (Returns (boolD False))
  ]
  where
    tp = blake256 targetKeyFix
    s3 = advBranchSteps 3
    rMem3 = includingRootM tp targetValHashFix 0 s3
    sNonMem6 = advBranchSteps 5 <> [leafD 0 (blake256 absNbKeyFix) absNbValHashFix]
    rNonMem6 = excludingRootM tp 0 sNonMem6

verifyPublishedCases :: [(ProbeCase, Tx -> Tx)]
verifyPublishedCases =
  [ (ProbeCase "cost: single-chunk 3-step Membership" [memChallenge rMem3, finalizeD [0]] (Returns (boolD True)), withRefs refs3)
  , (ProbeCase "cost: depth-32 2-chunk adversarial Membership" [memChallenge rMem32, finalizeD [0, 1]] (Returns (boolD True)), withRefs refs32)
  , (ProbeCase "cost: depth-18 2-chunk NonMembership" [nonMemChallenge rNM18 1_000, finalizeD [0, 1]] (Returns (boolD True)), withRefs refsNM18)
  , (ProbeCase "cost: empty-sentinel NonMembership (0 chunks)" [nonMemChallenge emptyMerkleTreeRoot 0, finalizeD []] (Returns (boolD True)), withRefs [])
  , (ProbeCase "singleton Membership (0 chunks)" [memChallenge rMem0, finalizeD []] (Returns (boolD True)), withRefs [])
  , (ProbeCase "populated 6-step 1-chunk NonMembership" [nonMemChallenge rNM6 1_000, finalizeD [0]] (Returns (boolD True)), withRefs refsNM6)
  , (ProbeCase "missing step rejected" [memChallenge rMem32, finalizeD [0, 1]] (Returns (boolD False)), withRefs (publishRefs (take 31 s32)))
  , (ProbeCase "reordered chunks [1,0] rejected" [memChallenge rMem32, finalizeD [1, 0]] (Returns (boolD False)), withRefs refs32)
  , (ProbeCase "duplicated chunk index [0,1,1] rejected" [memChallenge rMem32, finalizeD [0, 1, 1]] (Returns (boolD False)), withRefs refs32)
  , (ProbeCase "substituted step rejected" [memChallenge rMem32, finalizeD [0, 1]] (Returns (boolD False)), withRefs (publishRefs (take 31 s32 <> [branchD 0 (branchNeighbors 999)])))
  , (ProbeCase "trailing step after absence terminal rejected" [nonMemChallenge rNM18 1_000, finalizeD [0, 1, 2]] (Returns (boolD False)), withRefs (refsNM18 <> [chunkRef 2 (advBranchSteps 1)]))
  , (ProbeCase "DatumHash chunk rejected" [memChallenge rMem3, finalizeD [0]] (Returns (boolD False)), withRefs [refInputWith 0 (OutputDatumHash (DatumHash (Builtins.toBuiltin (bs 32 0xaa))))])
  , (ProbeCase "NoDatum chunk rejected" [memChallenge rMem3, finalizeD [0]] (Returns (boolD False)), withRefs [refInputWith 0 NoOutputDatum])
  , (ProbeCase "foreign inline datum fails" [memChallenge rMem3, finalizeD [0]] Fails, withRefs [refInputWith 0 (OutputDatum (Datum (dataToBuiltinData (B targetKeyFix))))])
  , (ProbeCase "empty chunk rejected" [memChallenge rMem3, finalizeD [0, 1]] (Returns (boolD False)), withRefs [chunkRef 0 [], chunkRef 1 s3])
  , (ProbeCase "17-step oversized chunk rejected" [memChallenge rMem17, finalizeD [0]] (Returns (boolD False)), withRefs [chunkRef 0 (advBranchSteps 17)])
  , (ProbeCase "80 steps (>64 path ceiling) rejected" [memChallenge rMem3, finalizeD [0 .. 4]] (Returns (boolD False)), withRefs (publishRefs (advBranchSteps 80)))
  , (ProbeCase "9 chunks (>8 bound) rejected" [memChallenge rMem9, finalizeD [0 .. 8]] (Returns (boolD False)), withRefs [chunkRef (fromIntegral i) [s] | (i, s) <- zip [0 .. 8 :: Int] s9])
  , (ProbeCase "empty order against deep root rejected" [memChallenge rMem3, finalizeD []] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "out-of-range index [1] rejected" [memChallenge rMem3, finalizeD [1]] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "negative index [-1] rejected" [memChallenge rMem3, finalizeD [-1]] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "wrong root rejected" [memChallenge rMem3, finalizeD [0, 1]] (Returns (boolD False)), withRefs refs32)
  , (ProbeCase "wrong target_key rejected" [challengeD ownerFix hdrHashFix 2 absNbKeyFix targetValHashFix rMem3 1_000 0, finalizeD [0]] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "wrong target_value_hash rejected" [challengeD ownerFix hdrHashFix 2 targetKeyFix absNbValHashFix rMem3 1_000 0, finalizeD [0]] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "present key rejected as NonMembership" [nonMemChallenge rMem3 1_000, finalizeD [0]] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "0B empty target_key rejected" [challengeD ownerFix hdrHashFix 2 "" targetValHashFix rMem3 1_000 0, finalizeD [0]] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "bad val_hash width in challenge rejected" [challengeD ownerFix hdrHashFix 2 targetKeyFix ownerFix rMem3 1_000 0, finalizeD [0]] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "38B outref target_key 1-chunk Membership accepted" [challengeD ownerFix hdrHashFix 2 outRefKeyFix targetValHashFix rOutRef3 1_000 0, finalizeD [0]] (Returns (boolD True)), withRefs refs3)
  , (ProbeCase "Membership against count 0 rejected" [challengeD ownerFix hdrHashFix 2 targetKeyFix targetValHashFix rMem3 0 0, finalizeD [0]] (Returns (boolD False)), withRefs refs3)
  , (ProbeCase "unproven root with 0 chunks rejected as NonMembership" [nonMemChallenge (bs 32 0x11) 0, finalizeD []] (Returns (boolD False)), withRefs [])
  ]
  where
    tp = blake256 targetKeyFix
    outRefKeyFix = bs 38 0x55
    rOutRef3 = includingRootM (blake256 outRefKeyFix) targetValHashFix 0 s3
    divLeaf = leafD 0 (blake256 absNbKeyFix) absNbValHashFix
    rMem0 = includingRootM tp targetValHashFix 0 []
    s3 = advBranchSteps 3
    rMem3 = includingRootM tp targetValHashFix 0 s3
    refs3 = publishRefs s3
    s9 = advBranchSteps 9
    rMem9 = includingRootM tp targetValHashFix 0 s9
    rMem17 = includingRootM tp targetValHashFix 0 (advBranchSteps 17)
    s32 = advBranchSteps 32
    rMem32 = includingRootM tp targetValHashFix 0 s32
    refs32 = publishRefs s32
    sNM6 = advBranchSteps 5 <> [divLeaf]
    rNM6 = excludingRootM tp 0 sNM6
    refsNM6 = publishRefs sNM6
    sNM18 = advBranchSteps 17 <> [divLeaf]
    rNM18 = excludingRootM tp 0 sNM18
    refsNM18 = publishRefs sNM18
