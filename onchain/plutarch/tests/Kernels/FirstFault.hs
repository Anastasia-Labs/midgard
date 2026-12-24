{- | "Midgard.FaultProof.FirstFault" and "Midgard.FaultProof.Substrate"
against @midgard/fraud_proofs/first_fault_v1@ and
@midgard/fraud_proofs/proof_thread_substrate_v1@, through the probes of
@tests/fixtures/aiken-kernel-probes@.

Expected values come from two places: rows of @first-fault-v1.test.ak@ and
@first-fault-later-v1.test.ak@ with the verdict those tests assert, and the
model below, a transcription of the Aiken source into plain Haskell over a
grid of reasons, positions and claims ('Nothing' where Aiken fails).
-}
module Kernels.FirstFault (tests) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Maybe (isJust)
import Midgard.FaultProof.FirstFault
import Midgard.FaultProof.Substrate (psubjectIsCanonical)
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrFields, pconstrOf, pguard, pisBare, pisEmpty)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..))
import Midgard.Lib.NativeTx.MachineWalk (pbe2)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script, serialiseScript)
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCaseInfo)
import Text.Printf (printf)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

-- The model ---------------------------------------------------------------------

-- | A rejection reason: constructor index and integer fields.
data R = R Integer [Integer]
  deriving stock (Eq, Show)

reasonD :: R -> Data
reasonD (R t fs) = Constr t (I <$> fs)

-- | The field count of each reason constructor.
arity :: Integer -> Int
arity t
  | t `elem` [2, 4, 5, 6, 14, 15, 17, 39, 46] = 0
  | t `elem` [1, 18, 19, 20, 21, 22, 31, 32, 35, 36, 37, 38, 40, 41, 42, 43] = 2
  | t == 3 = 4
  | t == 48 = 3
  | otherwise = 1

phaseOf :: Bool -> R -> Maybe Integer
phaseOf mismatch (R t fs)
  | t <= 1 = Just 0
  | t == 5 = Just (if mismatch then 2 else 8)
  | t == 6 = Just 2
  | t `elem` [2, 3, 4] = Just 3
  | t `elem` [7, 8] = Just 4
  | t `elem` [9 .. 13] = Just 5
  | t `elem` [14, 15, 16] = Just 6
  | t `elem` [17 .. 23] = Just 7
  | t `elem` [24 .. 34] || t == 47 = Just 8
  | t `elem` [35 .. 38] = Just 9
  | t == 39 = Just 10
  | t `elem` [40, 41] = Just 11
  | t `elem` [42 .. 46] = Just 12
  | t == 48 = case fs of
      (0 : _) -> Just 5
      (1 : _) -> Just 8
      _ -> Nothing
  | otherwise = Nothing

data Subject = Subject
  { sVersion :: Integer
  , sDirection :: Integer
  , sKind :: Integer
  , sTx :: ByteString
  , sKey :: ByteString
  , sReason :: Maybe R
  }

txId32 :: ByteString
txId32 = BS.pack [0 .. 31]

rejected :: R -> Subject
rejected r = Subject 1 1 1 txId32 "\x00" (Just r)

accepted :: Subject
accepted = Subject 1 0 0 txId32 "" Nothing

subjectD :: Subject -> Data
subjectD s = Constr 0 [I s.sVersion, I s.sDirection, I s.sKind, B s.sTx, B s.sKey, maybe (Constr 1 []) (\r -> Constr 0 [reasonD r]) s.sReason]

isCanonical :: Subject -> Bool
isCanonical s =
  s.sVersion == 1
    && BS.length s.sTx == 32
    && case s.sKind of
      0 -> s.sDirection == 0 && s.sKey == "" && s.sReason == Nothing
      1 -> BS.length s.sKey > 0 && (if s.sDirection == 0 then s.sReason == Nothing else s.sDirection == 1 && isJust s.sReason)
      _ -> False

data Canon = CItem Integer Integer | CEnd Integer

data Res = Res {rKind :: Integer, rRaw :: Integer, rOut :: ByteString, rSub :: Integer}

-- | @point@ of the Aiken tests: an out-ref of tx @00..1f@ at an output index.
point :: Integer -> Integer -> Integer -> Integer -> Res
point kind raw index sub = Res kind raw ("\x82\x58\x20" <> txId32 <> "\x19" <> BS.pack [fromInteger (index `div` 256), fromInteger (index `mod` 256)]) sub

data Purp = Purp {pKind :: Integer, pIndex :: Integer, pSub :: Integer}

-- | An observed position: a canonical item or a resolution position.
data Obs = OCanon Integer Integer | ORes Res

data Claimed = NotRequired | Reopened Res | OutOfDomain Integer Integer

resD :: Res -> Data
resD p = Constr 0 [I p.rKind, I p.rRaw, B p.rOut, I p.rSub]

coordD :: Integer -> Integer -> Data
coordD kind index = Constr 0 [I kind, I index]

purpD :: Purp -> Data
purpD p = Constr 0 [coordD p.pKind p.pIndex, Constr p.pSub []]

obsD :: Obs -> Data
obsD = \case
  OCanon f i -> Constr 0 [Constr 0 [I f, I i]]
  ORes p -> Constr 1 [resD p]

claimedD :: Claimed -> Data
claimedD = \case
  NotRequired -> Constr 0 []
  Reopened p -> Constr 1 [resD p]
  OutOfDomain kind index -> Constr 3 [I kind, I index]

isNotRequired :: Claimed -> Bool
isNotRequired = \case
  NotRequired -> True
  _ -> False

leafAdmits :: Subject -> Maybe Bool -> Obs -> Claimed -> Maybe Bool
leafAdmits s ctx obs claimed = do
  guard (isCanonical s)
  case obs of
    OCanon f i -> do
      guard (ctx == Nothing && isNotRequired claimed)
      pure (canonical s.sReason (CItem f i))
    ORes p -> ctx >>= \c -> resolution s.sReason p c claimed
  where
    notRequired v = guard (isNotRequired claimed) >> pure v
    canonical reason observed = case reason of
      Just (R 1 [f, i]) -> precedesCanon (CItem f i) observed
      Just (R 0 [f]) -> precedesCanon (CEnd f) observed
      _ -> False
    fieldOfC = \case
      CItem f _ -> f
      CEnd f -> f
    precedesCanon l r
      | fieldOfC l /= fieldOfC r = fieldOfC l < fieldOfC r
      | otherwise = case (l, r) of
          (CItem _ a, CItem _ b) -> a <= b
          (CItem {}, CEnd {}) -> True
          (CEnd {}, CItem {}) -> False
          _ -> True
    resolution reason observed c cl = case reason of
      Nothing -> notRequired False
      Just r -> do
        ph <- phaseOf c r
        if ph < 7
          then notRequired True
          else
            if ph > 7
              then notRequired False
              else
                if r == R 17 []
                  then notRequired True
                  else do
                    (kind, index) <- resolutionCoordinate r
                    case cl of
                      OutOfDomain sk ii -> guard (sk == kind && ii == index) >> pure False
                      Reopened pt -> do
                        sub <- resolutionSubcheck r
                        guard (pt.rKind == kind && pt.rRaw == index && pt.rSub == sub)
                        resPrecedes pt observed
                      _ -> Nothing
    resPrecedes l r = do
      let ok p = p.rKind `elem` [0, 1] && p.rRaw >= 0 && BS.length p.rOut == 38 && p.rSub >= 0 && p.rSub <= 5
      guard (ok l && ok r)
      case compare l.rOut r.rOut of
        LT -> pure True
        GT -> pure False
        EQ -> guard (l.rKind == r.rKind && l.rRaw == r.rRaw) >> pure (l.rSub <= r.rSub)

validCoord :: Integer -> Integer -> Bool
validCoord kind index = kind >= 0 && kind <= 3 && index >= 0

purposePrecedes :: Purp -> Purp -> Maybe Bool
purposePrecedes l r = do
  guard (validCoord l.pKind l.pIndex && validCoord r.pKind r.pIndex)
  pure $ if l.pKind /= r.pKind then l.pKind < r.pKind else if l.pIndex /= r.pIndex then l.pIndex < r.pIndex else l.pSub == 0 || r.pSub == 1

resolutionCoordinate :: R -> Maybe (Integer, Integer)
resolutionCoordinate = \case
  R t [k', i] | t `elem` [18 .. 22] -> Just (k', i)
  R 23 [i] -> Just (0, i)
  _ -> Nothing

resolutionSubcheck :: R -> Maybe Integer
resolutionSubcheck (R t _) = if t >= 18 && t <= 23 then Just (t - 18) else Nothing

purposeCoordinate :: R -> Maybe (Integer, Integer)
purposeCoordinate = \case
  R t [kind, index] | t `elem` [31, 32] -> Just (kind, index)
  _ -> Nothing

-- | Later positions; a value position's asset is 0 for a mint asset.
data Later = LAudit Integer Integer | LExec Integer Integer Integer | LIntegrity | LCek Integer Integer Integer | LValue Integer Integer Integer

laterD :: Later -> Data
laterD = \case
  LAudit kind index -> Constr 0 [Constr kind [I index]]
  LExec kind index sub -> Constr 1 [Constr 0 [coordD kind index, Constr sub []]]
  LIntegrity -> Constr 2 []
  LCek kind index sub -> Constr 3 [Constr 0 [coordD kind index, Constr sub []]]
  LValue kind index asset -> Constr 4 [valueD kind index asset]

valueD :: Integer -> Integer -> Integer -> Data
valueD kind index asset = Constr kind (if kind == 2 then [I index] else [I index, I asset])

laterAdmits :: Subject -> Bool -> Later -> Maybe Bool
laterAdmits s c obs = do
  guard (isCanonical s)
  guard valid
  case s.sReason of
    Nothing -> pure False
    Just r -> do
      ph <- phaseOf c r
      if ph /= observedPhase then pure (ph < observedPhase) else same r
  where
    valid = case obs of
      LAudit _ i -> i >= 0
      LExec kind i _ -> validCoord kind i
      LIntegrity -> True
      LCek kind i _ -> validCoord kind i
      LValue _ i a -> i >= 0 && a >= 0
    observedPhase = case obs of
      LAudit {} -> 8
      LExec {} -> 9
      LIntegrity -> 10
      LCek {} -> 11
      LValue {} -> 12
    coordPrecedes (lk, li) (rk, ri) b = do
      guard (validCoord lk li && validCoord rk ri)
      pure $ if lk /= rk then lk < rk else if li /= ri then li < ri else b
    same r = case obs of
      LAudit kind index -> case r of
        R 33 [x] -> audit 0 x kind index
        R 34 [x] -> audit 1 x kind index
        _ -> pure True
      LExec kind index sub -> case r of
        R t [rk, ri] | t `elem` [35, 36, 37] -> coordPrecedes (rk, ri) (kind, index) True
        R 38 [rk, ri] -> coordPrecedes (rk, ri) (kind, index) (sub == 1)
        _ -> Nothing
      LIntegrity -> pure True
      LCek kind index sub -> case r of
        R 40 [rk, ri] -> coordPrecedes (rk, ri) (kind, index) True
        R 41 [rk, ri] -> coordPrecedes (rk, ri) (kind, index) (sub == 1)
        _ -> Nothing
      LValue kind index asset -> do
        (ls, lm, ln) <- case r of
          R 42 [i, a] -> guard (i >= 0 && a >= 0) >> pure (0, i, a)
          R 45 [o] -> guard (o >= 0) >> pure (1, o, -1)
          R 43 [o, a] -> guard (o >= 0 && a >= 0) >> pure (1, o, a)
          R 44 [m] -> guard (m >= 0) >> pure (2, m, 0)
          R 46 [] -> pure (3, 0, 0)
          _ -> Nothing
        pure $ if ls /= kind then ls < kind else if lm /= index then lm < index else ln <= asset
    audit :: Integer -> Integer -> Integer -> Integer -> Maybe Bool
    audit lk li rk ri = do
      guard (li >= 0 && ri >= 0)
      pure $ case (lk, rk) of
        (0, 0) -> li <= ri
        (0, _) -> True
        (_, 0) -> False
        _ -> li <= ri

-- Values ------------------------------------------------------------------------

-- | One reason of every constructor, its integer fields @n, n + 1, ..@.
everyReason :: Integer -> [R]
everyReason n = [R t (take (arity t) [n ..]) | t <- [0 .. 47]] <> [R 48 [0, n, 1], R 48 [1, n, 1]]

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

ctxD :: Bool -> Data
ctxD b = Constr 0 [boolD b]

verdictOf :: Maybe Bool -> Want
verdictOf = maybe Fails (Returns . boolD)

-- Ports as the probes see them --------------------------------------------------

pboolD :: Term s PBool -> Term s PData
pboolD b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pintD :: Term s PInteger -> Term s PData
pintD = pforgetData . pdata

-- | A @Bool@ given as data.
pboolOf :: Term s PData -> Term s PBool
pboolOf d = pconstr d (\tag _ -> tag #== 1)

-- | @NetworkOrderContextV1@'s one field.
pcontextOf :: Term s PData -> Term s PBool
pcontextOf d = pboolOf (pat 0 (pconstrFields d))

-- | A fieldless constructor's index, -1 for any other shape (so that equality with a constructor stays exact).
penumOf :: Term s PData -> Term s PInteger
penumOf d = pconstr d (\tag fields -> pif (pisEmpty fields) tag (-1))

pcoordinate :: Term s PData -> PurposeCoordinate s
pcoordinate d = let fs = pconstrFields d in PurposeCoordinate (pasInt # pat 0 fs) (pasInt # pat 1 fs)

ppurposePosition :: Term s PData -> PurposeFaultPosition s
ppurposePosition d = let fs = pconstrFields d in PurposeFaultPosition (pcoordinate (pat 0 fs)) (penumOf (pat 1 fs))

presolutionPosition :: Term s PData -> ResolutionPosition s
presolutionPosition d = let fs = pconstrFields d in ResolutionPosition (pasInt # pat 0 fs) (pasInt # pat 1 fs) (pasByteStr # pat 2 fs) (pasInt # pat 3 fs)

{- | The claim as the input-existence terminal passes it, from the claim as
data: refused where that caller could not have built it (a claim other than
@NotRequired@ for a reason without a resolution coordinate, or one at another
coordinate or sub-check), which is where the Aiken function fails on it.
-}
pclaimedRef :: Term s PData -> Term s PData -> Term s (PMaybe PByteString)
pclaimedRef subject claimed =
  pconstr (pat 5 (pconstrFields subject)) $ \option some ->
    pconstr claimed $ \claim fields ->
      let none = pguard (claim #== 0 #&& pisEmpty fields) (pcon PNothing)
       in pif (option #== 1) none $
            presolutionCoordinateOfReason (pat 0 some) none $ \kind index ->
              pif
                (claim #== 3)
                (pguard (pasInt # pat 0 fields #== kind #&& pasInt # pat 1 fields #== index) (pcon PNothing))
                ( pguard (claim #== 1) $
                    plet (pconstrFields (pat 0 fields)) $ \point ->
                      pguard (pasInt # pat 0 point #== kind #&& pasInt # pat 1 point #== index #&& pasInt # pat 3 point #== presolutionSubcheckOfReason (pat 0 some)) $
                        pcon (PJust (pasByteStr # pat 2 point))
                )

-- | The two live pairings; any other (a canonical claim, a missing context, a field end) is the probe's failure.
pleafAdmitsFaultOf :: Term s (PBuiltinList PData) -> Term s PBool
pleafAdmitsFaultOf a =
  plet (pat 0 a) $ \subject ->
    plet (pat 3 a) $ \claimed ->
      pconstr (pat 1 a) $ \contextTag contextFields ->
        pconstr (pat 2 a) $ \observedTag observedFields ->
          let observed = pat 0 observedFields
           in pif
                (observedTag #== 0)
                ( pguard (contextTag #== 1 #&& pisBare 0 # claimed) $
                    pconstr observed $ \item fields -> pguard (item #== 0) (pleafAdmitsFault subject (CanonicalFault (pasInt # pat 0 fields) (pasInt # pat 1 fields)))
                )
                ( pguard (observedTag #== 1 #&& contextTag #== 0) $
                    -- Bound first, as the caller builds it before the call.
                    plet (pclaimedRef subject claimed) $ \ref ->
                      pleafAdmitsFault subject (ResolutionFault (pcontextOf (pat 0 contextFields)) (presolutionPosition observed) ref)
                )

{- | @leaf_admits_fault_v1@ on a resolution position whose out-ref is
@encode_midgard_tx_input@ of an input, bound before the call as a caller must
(the encoder fails on a tx-id that is not 32 bytes or an index outside 0 to
65,535). Arguments: subject, context, source kind, input index, the input,
sub-check, claim.
-}
pleafAdmitsOfInputOf :: Term s (PBuiltinList PData) -> Term s PBool
pleafAdmitsOfInputOf a =
  plet (pat 0 a) $ \subject ->
    plet (pconstrFields (pat 4 a)) $ \input ->
      plet (pasByteStr # pat 0 input) $ \inputTx ->
        plet (pasInt # pat 1 input) $ \inputIndex ->
          plet (pguard (plengthBS # inputTx #== 32 #&& 0 #<= inputIndex #&& inputIndex #<= 65_535) (pconstant "\x82\x58\x20" <> inputTx <> pconstant "\x19" <> pbe2 # inputIndex)) $ \outRef ->
            plet (pclaimedRef subject (pat 6 a)) $ \ref ->
              pleafAdmitsFault subject (ResolutionFault (pcontextOf (pat 1 a)) (ResolutionPosition (pasInt # pat 2 a) (pasInt # pat 3 a) outRef (pasInt # pat 5 a)) ref)

pleafAdmitsLaterFaultOf :: Term s (PBuiltinList PData) -> Term s PBool
pleafAdmitsLaterFaultOf a =
  plet (pat 0 a) $ \subject ->
    plet (pcontextOf (pat 1 a)) $ \context ->
      pconstr (pat 2 a) $ \tag fields ->
        let inner = pat 0 fields
            admits = pleafAdmitsLaterFault subject context
            execution make = let fs = pconstrFields inner in admits (make (pcoordinate (pat 0 fs)) (penumOf (pat 1 fs)))
         in pcaseInt
              tag
              [ pconstr inner $ \kind fs -> admits (UnusedAuditFault (UnusedAuditPosition kind (pasInt # pat 0 fs)))
              , execution (\c s -> ExecutionFault (ExecutionFaultPosition c s))
              , admits ScriptIntegrityFault
              , execution (\c s -> CekFault (CekFaultPosition c s))
              , pconstr inner $ \kind fs -> admits (ValueFault (ValueFaultPosition kind (pasInt # pat 0 fs) (pif (kind #== 2) 0 (pasInt # pat 1 fs))))
              ]

-- Cases -------------------------------------------------------------------------

networkCases :: [ProbeCase]
networkCases =
  [ ProbeCase "an untagged body" [compact 255, header 0] (Returns (ctxD False))
  , ProbeCase "the expected network" [compact 1, header 1] (Returns (ctxD False))
  , ProbeCase "another network" [compact 0, header 1] (Returns (ctxD True))
  , ProbeCase "255 expected, 1 in the body" [compact 1, header 255] (Returns (ctxD True))
  ]
  where
    compact n = Constr 0 [Constr 0 ([B "", B "", B "", I 0, I 0, I 0, B "", B "", B "", B "", B ""] <> [I n]), B "", Constr 1 []]
    header n = Constr 0 (replicate 9 (B "") <> [I 0 | _ <- [9 .. 18 :: Int]] <> [I n, I 0, I 0, I 0, B "", B "", I 1])

phaseCases :: [ProbeCase]
phaseCases =
  [ ProbeCase (show r <> ", mismatch " <> show c) [reasonD r, ctxD c] (maybe Fails (Returns . I) (phaseOf c r))
  | r <- everyReason 0
  , c <- [False, True]
  , let (R t _) = r
  , not c || t == 5
  ]
    <> [ ProbeCase "a Plutus item of kind 2" [reasonD (R 48 [2, 0, 1]), ctxD False] Fails
       , ProbeCase "a Plutus item of kind -1" [reasonD (R 48 [-1, 0, 1]), ctxD False] Fails
       , -- static_rules_precede_input_sets_despite_wire_tag_order
         ProbeCase "a mismatched network before empty inputs (test)" [reasonD (R 5 []), ctxD True] (Returns (I 2))
       ]

resolutionCoordinateCases :: [ProbeCase]
resolutionCoordinateCases =
  [ ProbeCase (show r) [reasonD r] (Returns (List (maybe [] (\(a, b) -> [I a, I b]) (resolutionCoordinate r))))
  | r <- everyReason 4
  ]

resolutionSubcheckCases :: [ProbeCase]
resolutionSubcheckCases =
  [ProbeCase (show r) [reasonD r] (maybe Fails (Returns . I) (resolutionSubcheck r)) | r <- everyReason 1]

purposeCoordinateCases :: [ProbeCase]
purposeCoordinateCases =
  [ ProbeCase (show r) [reasonD r] (Returns (maybe (Constr 1 []) (\(a, b) -> Constr 0 [coordD a b]) (purposeCoordinate r)))
  | r <- everyReason 2 <> [R 31 [-1, 9], R 32 [3, -4]]
  ]

coordinateValidCases :: [ProbeCase]
coordinateValidCases =
  [ProbeCase (show (kind, index)) [coordD kind index] (Returns (boolD (validCoord kind index))) | kind <- [-1, 0, 3, 4], index <- [-1, 0, 7]]

purposePrecedesCases :: [ProbeCase]
purposePrecedesCases =
  [ ProbeCase (show (lk, li, ls, rk, ri, rs)) [purpD l, purpD r] (verdictOf (purposePrecedes l r))
  | (lk, li) <- [(0, 0), (0, 1), (1, 0), (3, 5), (-1, 0), (4, 0), (0, -1)]
  , (rk, ri) <- [(0, 0), (0, 1), (2, 0)]
  , ls <- [0, 1]
  , rs <- [0, 1]
  , let l = Purp lk li ls
  , let r = Purp rk ri rs
  ]

subjectCases :: [ProbeCase]
subjectCases =
  [ ProbeCase label [subjectD s] (Returns (boolD (isCanonical s)))
  | (label, s) <-
      [ ("a rejection", rejected (R 2 []))
      , ("an acceptance", accepted)
      , ("a forced acceptance", (rejected (R 2 [])) {sDirection = 0, sReason = Nothing})
      , ("version 2", (rejected (R 2 [])) {sVersion = 2})
      , ("a 31-byte transaction id", (rejected (R 2 [])) {sTx = BS.take 31 txId32})
      , ("an acceptance with a source key", accepted {sKey = "\x01"})
      , ("an acceptance of direction 1", accepted {sDirection = 1})
      , ("an acceptance with a reason", accepted {sReason = Just (R 2 [])})
      , ("a forced subject with no source key", (rejected (R 2 [])) {sKey = ""})
      , ("a forced acceptance with a reason", (rejected (R 2 [])) {sDirection = 0})
      , ("a rejection with no reason", (rejected (R 2 [])) {sReason = Nothing})
      , ("direction 2", (rejected (R 2 [])) {sDirection = 2})
      , ("source kind 2", (rejected (R 2 [])) {sKind = 2})
      , ("source kind -1", accepted {sKind = -1})
      ]
  ]

valuePositionCases :: [ProbeCase]
valuePositionCases =
  [ ProbeCase (show r) [reasonD r] (Returns (position r))
  | r <- everyReason 3
  ]
  where
    position = \case
      R 42 [i, a] -> Constr 0 [Constr 0 [I i, I a]]
      R 43 [o, a] -> Constr 0 [Constr 1 [I o, I a]]
      R 44 [m] -> Constr 0 [Constr 2 [I m]]
      _ -> Constr 1 []

leafCase :: String -> Subject -> Maybe Bool -> Obs -> Claimed -> Want -> ProbeCase
leafCase label s ctx obs claimed = ProbeCase label [subjectD s, maybe (Constr 1 []) (\c -> Constr 0 [ctxD c]) ctx, obsD obs, claimedD claimed]

modelLeaf :: String -> Subject -> Maybe Bool -> Obs -> Claimed -> ProbeCase
modelLeaf label s ctx obs claimed = leafCase label s ctx obs claimed (verdictOf (leafAdmits s ctx obs claimed))

-- | Rows of @first-fault-v1.test.ak@, with the verdict the test asserts.
leafRows :: [ProbeCase]
leafRows =
  [ row "canonical_item_precedes_same_field_terminal_length_check" (rejected (R 0 [4])) Nothing (OCanon 4 200) NotRequired (Just False)
  , row "canonical_earlier_field_end_precedes_later_field_item" (rejected (R 0 [3])) Nothing (OCanon 4 0) NotRequired (Just True)
  , row "resolve_earlier_input_later_subcheck_precedes_later_input_absence" (rejected (R 18 [1, 0])) ok (ORes (point 0 7 1 5)) (Reopened (point 1 0 2 0)) (Just False)
  , row "resolve_later_input_earlier_subcheck_cannot_refute_earlier_input" (rejected (R 22 [1, 7])) ok (ORes (point 0 0 2 0)) (Reopened (point 1 7 1 4)) (Just True)
  , row "resolve_same_input_absence_precedes_signer_check" (rejected (R 23 [9])) ok (ORes (point 0 9 2 0)) (Reopened (point 0 9 2 5)) (Just False)
  , row "resolve_true_first_fault_is_admitted" (rejected (R 18 [1, 8])) ok (ORes (point 1 8 3 0)) (Reopened (point 1 8 3 0)) (Just True)
  , row "resolve_reference_kind_does_not_override_smaller_spend_outref" (rejected (R 18 [1, 0])) ok (ORes (point 0 20 1 0)) (Reopened (point 1 0 2 0)) (Just False)
  , row "resolve_raw_index_does_not_override_actual_outref" (rejected (R 18 [0, 0])) ok (ORes (point 1 200 1 0)) (Reopened (point 0 0 2 0)) (Just False)
  , row "resolve_wrong_claimed_raw_coordinate_is_refused" (rejected (R 18 [0, 3])) ok (ORes (point 1 0 1 0)) (Reopened (point 0 4 2 0)) Nothing
  , row "resolve_wrong_claimed_subcheck_is_refused" (rejected (R 18 [0, 3])) ok (ORes (point 1 0 1 0)) (Reopened (point 0 3 2 5)) Nothing
  , row "resolve_validity_precedes_any_input_without_claimed_item" (rejected (R 17 [])) ok (ORes (point 0 0 1 0)) NotRequired (Just True)
  , row "resolve_earlier_phase_is_admitted_without_claimed_item" (rejected (R 8 [0])) ok (ORes (point 0 0 1 0)) NotRequired (Just True)
  , row "resolve_later_phase_does_not_admit_earlier_input_fault" (rejected (R 25 [0])) ok (ORes (point 0 0 1 0)) NotRequired (Just False)
  , row "n7_resolution_leaf_without_claimed_receipt_refuses" (rejected (R 18 [0, 0])) ok (ORes (point 0 0 1 0)) NotRequired Nothing
  , row "n7_unused_resolution_receipt_on_earlier_phase_refuses" (rejected (R 8 [0])) ok (ORes (point 0 0 1 0)) (Reopened (point 0 0 1 0)) Nothing
  , row "n7_out_of_domain_receipt_does_not_admit" (rejected (R 21 [1, 5])) ok (ORes (point 1 0 9 5)) (OutOfDomain 1 5) (Just False)
  , row "n7_out_of_domain_receipt_for_other_coordinate_refuses" (rejected (R 18 [1, 5])) ok (ORes (point 0 0 1 0)) (OutOfDomain 1 4) Nothing
  , row "n7_out_of_domain_receipt_for_other_field_refuses" (rejected (R 23 [5])) ok (ORes (point 0 0 1 0)) (OutOfDomain 1 5) Nothing
  , row "n7_out_of_domain_receipt_on_validity_leaf_refuses" (rejected (R 17 [])) ok (ORes (point 0 0 1 0)) (OutOfDomain 0 0) Nothing
  ]
  where
    ok = Just False
    row label s ctx obs claimed expected = leafCase label s ctx obs claimed (verdictOf expected)

leafGrid :: [ProbeCase]
leafGrid = canonicalGrid <> resolutionGrid <> subjectGrid
  where
    canonicalGrid =
      [ modelLeaf ("canonical " <> show r <> " item " <> show (f, i)) (rejected r) Nothing (OCanon f i) NotRequired
      | r <- [R 0 [3], R 0 [4], R 1 [4, 2], R 1 [4, 200], R 1 [3, 9], R 2 [], R 24 [0], R 48 [0, 0, 1], R 48 [5, 0, 1]]
      , (f, i) <- [(4, 2), (4, 3), (4, 0), (3, 5), (5, 0)]
      ]
        <> [modelLeaf "canonical, an accepted leaf" accepted Nothing (OCanon 0 0) NotRequired]
    resolutionReasons = [R 8 [0], R 16 [0], R 2 [], R 25 [0], R 17 [], R 18 [0, 3], R 19 [1, 0], R 20 [1, 7], R 21 [1, 5], R 22 [0, 2], R 23 [9], R 5 [], R 48 [0, 1, 1], R 48 [1, 1, 1], R 48 [2, 1, 1]]
    resolutionGrid =
      [ modelLeaf ("resolution " <> show r <> " mismatch " <> show c <> " " <> name <> " at " <> show obsIndex) (rejected r) (Just c) (ORes observed) cl
      | r <- resolutionReasons
      , c <- [False, True]
      , obsIndex <- [2, 3]
      , let observed = point 1 8 obsIndex 1
      , (name, cl) <- claimsFor r
      ]
        <> [ modelLeaf ("resolution, an accepted leaf, " <> name) accepted (Just False) (ORes (point 0 0 1 0)) cl
           | (name, cl) <- [("no claim", NotRequired), ("a claim", OutOfDomain 0 0)]
           ]
        <> [ modelLeaf ("resolution, observed " <> name) (rejected (R 18 [0, 3])) (Just False) (ORes o) (Reopened (point 0 3 2 0))
           | (name, o) <- [("source kind 2", (point 1 8 3 1) {rKind = 2}), ("index -1", (point 1 8 3 1) {rRaw = -1}), ("out-ref of 37 bytes", (point 1 8 3 1) {rOut = BS.take 37 (point 0 0 0 0).rOut}), ("sub-check 6", (point 1 8 3 1) {rSub = 6}), ("sub-check -1", (point 1 8 3 1) {rSub = -1}), ("the same out-ref at another position", point 1 4 2 0), ("the same position", point 0 3 2 0), ("the same out-ref, a later sub-check", point 0 3 2 1)]
           ]
        <> [ modelLeaf ("resolution, reopened " <> name) (rejected (R 19 [1, 4])) (Just False) (ORes (point 0 0 2 0)) (Reopened p)
           | (name, p) <- [("of 39 bytes", (point 1 4 1 1) {rOut = (point 1 4 1 1).rOut <> "\x00"}), ("source kind 3", (point 1 4 1 1) {rKind = 3}), ("at the observed out-ref", point 1 4 2 1)]
           ]
        <> [ modelLeaf ("resolution, a recorded " <> show r <> " reopened") (rejected r) (Just False) (ORes (point 0 0 2 0)) (Reopened (point kind index 1 0))
           | r@(R _ [kind, index]) <- [R 18 [2, 0], R 18 [0, -1]]
           ]
    claimsFor r =
      [("no claim", NotRequired)]
        <> case resolutionCoordinate r of
          Just (kind, index) ->
            [ ("out of domain", OutOfDomain kind index)
            , ("out of domain elsewhere", OutOfDomain kind (index + 1))
            , ("reopened before", Reopened (point kind index 1 sub))
            , ("reopened after", Reopened (point kind index 9 sub))
            , ("reopened at a later sub-check", Reopened (point kind index 3 sub))
            , ("reopened with another sub-check", Reopened (point kind index 1 ((sub + 1) `mod` 6)))
            , ("reopened elsewhere", Reopened (point kind (index + 1) 1 sub))
            ]
            where
              sub = maybe 0 id (resolutionSubcheck r)
          Nothing -> [("out of domain", OutOfDomain 0 0), ("reopened", Reopened (point 0 0 1 0))]
    subjectGrid =
      [ modelLeaf "a non-canonical subject, canonical" (rejected (R 0 [3])) {sTx = "\x00"} Nothing (OCanon 4 0) NotRequired
      , modelLeaf "a non-canonical subject, resolution" (rejected (R 8 [0])) {sVersion = 0} (Just False) (ORes (point 0 0 1 0)) NotRequired
      ]

-- | Cases of @leaf_admits_fault_v1@ whose observed out-ref is encoded from an input before the call.
ofInputCases :: [ProbeCase]
ofInputCases =
  [ ProbeCase label [subjectD (rejected r), ctxD False, I 1, I 8, Constr 0 [B tx, I index], I 0, claimedD claim] w
  | (label, r, tx, index, claim, w) <-
      [ ("a later phase, an input that encodes", R 25 [0], txId32, 3, NotRequired, Returns (boolD False))
      , ("a later phase, a 31-byte tx-id", R 25 [0], BS.take 31 txId32, 3, NotRequired, Fails)
      , ("a later phase, index 65,536", R 25 [0], txId32, 65_536, NotRequired, Fails)
      , ("an earlier phase, index -1", R 8 [0], txId32, -1, NotRequired, Fails)
      , ("a reopened input before it", R 18 [1, 8], txId32, 3, Reopened (point 1 8 2 0), modelOf (R 18 [1, 8]) (point 1 8 2 0))
      , ("a reopened input after it", R 18 [1, 8], txId32, 3, Reopened (point 1 8 4 0), modelOf (R 18 [1, 8]) (point 1 8 4 0))
      ]
  ]
  where
    modelOf r p = verdictOf (leafAdmits (rejected r) (Just False) (ORes (point 1 8 3 0)) (Reopened p))

laterCase :: String -> Subject -> Later -> Want -> ProbeCase
laterCase label s obs = ProbeCase label [subjectD s, ctxD False, laterD obs]

laterPositions :: [(String, Later)]
laterPositions =
  [ ("witness 2", LAudit 0 2)
  , ("redeemer 3", LAudit 1 3)
  , ("scan 1 2", LExec 1 2 0)
  , ("evaluation 1 2", LExec 1 2 1)
  , ("integrity", LIntegrity)
  , ("receive 3 0", LCek 3 0 0)
  , ("run 0 4", LCek 0 4 1)
  , ("input 1 2", LValue 0 1 2)
  , ("output 1 2", LValue 1 1 2)
  , ("mint 4", LValue 2 4 0)
  ]

laterReasons :: [R]
laterReasons =
  [R 0 [0], R 31 [3, 9], R 24 [0], R 5 []]
    <> [R 33 [i] | i <- [1, 2, 3]]
    <> [R 34 [i] | i <- [2, 3, 4]]
    <> [R t [k', i] | t <- [35, 38], (k', i) <- [(0, 5), (1, 1), (1, 2), (1, 3), (2, 0)]]
    <> [R 39 []]
    <> [R t [k', i] | t <- [40, 41], (k', i) <- [(0, 4), (0, 5), (3, 0), (1, 0)]]
    <> [R 42 [i, a] | (i, a) <- [(0, 9), (1, 1), (1, 2), (1, 3), (2, 0)]]
    <> [R 43 [o, a] | (o, a) <- [(1, 1), (1, 2), (1, 3), (0, 9)]]
    <> [R 45 [o] | o <- [0, 1, 2]]
    <> [R 44 [m] | m <- [3, 4, 5]]
    <> [R 46 []]

-- | Rows of @first-fault-later-v1.test.ak@ (its twin table among them), with the verdict the test asserts.
laterRows :: [ProbeCase]
laterRows =
  [ row "twin: missing redeemer, witness 0" (R 32 [3, 9]) (LAudit 0 0) (Just True)
  , row "twin: unused witness 3, witness 2" (R 33 [3]) (LAudit 0 2) (Just False)
  , row "twin: unused witness 2, witness 2" (R 33 [2]) (LAudit 0 2) (Just True)
  , row "twin: unused redeemer 0, witness 7" (R 34 [0]) (LAudit 0 7) (Just False)
  , row "twin: unused witness 9, redeemer 0" (R 33 [9]) (LAudit 1 0) (Just True)
  , row "twin: unused redeemer 4, redeemer 3" (R 34 [4]) (LAudit 1 3) (Just False)
  , row "twin: native malformed, redeemer 9" (R 35 [0, 0]) (LAudit 1 9) (Just False)
  , row "twin: unused redeemer 9, scan 0 0" (R 34 [9]) (LExec 0 0 0) (Just True)
  , row "twin: native false 1 2, scan 1 2" (R 38 [1, 2]) (LExec 1 2 0) (Just False)
  , row "negative_observed_witness_refuses" (R 33 [0]) (LAudit 0 (-1)) Nothing
  , row "negative_recorded_redeemer_refuses" (R 34 [-1]) (LAudit 1 0) Nothing
  , row "negative_recorded_redeemer_refuses_against_witness" (R 34 [-1]) (LAudit 0 0) Nothing
  , row "unknown_observed_execution_kind_refuses" (R 38 [0, 0]) (LExec 4 0 0) Nothing
  , row "negative_recorded_execution_index_refuses" (R 38 [0, -1]) (LExec 0 0 0) Nothing
  , row "negative_observed_cek_index_refuses" (R 41 [0, 0]) (LCek 0 (-1) 1) Nothing
  , row "negative_observed_asset_refuses" (R 42 [0, 0]) (LValue 0 0 (-1)) Nothing
  , row "negative_recorded_min_ada_output_refuses" (R 45 [-1]) (LValue 1 0 0) Nothing
  , row "negative_observed_mint_refuses" (R 46 []) (LValue 2 (-1) 0) Nothing
  , row "invalid_observed_position_refuses_even_for_an_earlier_leaf" (R 0 [0]) (LExec 4 0 0) Nothing
  , row "negative_observed_audit_refuses_for_a_later_phase_leaf" (R 46 []) (LAudit 1 (-1)) Nothing
  , row "mint_asset_precedes_preservation" (R 46 []) (LValue 2 4 0) (Just False)
  , row "a negative recorded input asset, same stage" (R 42 [1, -1]) (LValue 0 1 2) Nothing
  , row "a negative recorded input asset, another stage" (R 42 [1, -1]) (LValue 1 1 2) Nothing
  , row "a negative recorded output asset, same stage" (R 43 [1, -1]) (LValue 1 1 2) Nothing
  , row "a negative recorded output asset, another stage" (R 43 [1, -1]) (LValue 2 4 0) Nothing
  , row "a negative recorded mint index" (R 44 [-1]) (LValue 2 4 0) Nothing
  , laterCase "invalid_observed_position_refuses_even_for_an_accepted_leaf" accepted (LValue 0 (-1) 0) Fails
  , -- Not an Aiken row: a recorded coordinate of an earlier phase is not checked.
    row "a negative recorded redeemer before an execution" (R 34 [-1]) (LExec 0 0 0) (Just True)
  ]
  where
    row label r obs expected = laterCase label (rejected r) obs (verdictOf expected)

laterGrid :: [ProbeCase]
laterGrid =
  [ laterCase (show r <> " " <> name) (rejected r) obs (verdictOf (laterAdmits (rejected r) False obs))
  | r <- laterReasons
  , (name, obs) <- laterPositions
  ]
    <> [laterCase ("an accepted leaf, " <> name) accepted obs (verdictOf (laterAdmits accepted False obs)) | (name, obs) <- laterPositions]
    <> [ ProbeCase "a mismatched network before a witness audit" [subjectD (rejected (R 5 [])), ctxD True, laterD (LAudit 0 0)] (verdictOf (laterAdmits (rejected (R 5 [])) True (LAudit 0 0)))
       , ProbeCase "a Plutus item of kind 3" [subjectD (rejected (R 48 [3, 0, 1])), ctxD False, laterD LIntegrity] Fails
       , laterCase "a non-canonical subject" (rejected (R 46 [])) {sTx = "\x00"} (LValue 2 0 0) Fails
       ]

{- | The bytes of each function compiled alone, its arguments as plain terms
(a position's scalars, the subject and claim as data): what a script pays to
carry it, without the probe's reading of its redeemer.
-}
sizes :: TestTree
sizes =
  testCaseInfo "sizes of the functions alone, in bytes" . pure . unlines $
    [printf "%-52s %6d" label (SBS.length (serialiseScript script)) | (label, script) <- entries]
  where
    entries :: [(String, Script)]
    entries =
      [ ("leaf_admits_fault, CanonicalFault", compiled $ plam $ \subject f i -> pleafAdmitsFault subject (CanonicalFault f i))
      , ("leaf_admits_fault, ResolutionFault", compiled $ plam $ \subject c sk ii out sub claimed -> pleafAdmitsFault subject (ResolutionFault c (ResolutionPosition sk ii out sub) claimed))
      , ("leaf_admits_later_fault, UnusedAuditFault", compiled $ plam $ \subject c kind index -> pleafAdmitsLaterFault subject c (UnusedAuditFault (UnusedAuditPosition kind index)))
      , ("leaf_admits_later_fault, ExecutionFault", compiled $ plam $ \subject c kind index sub -> pleafAdmitsLaterFault subject c (ExecutionFault (ExecutionFaultPosition (PurposeCoordinate kind index) sub)))
      , ("leaf_admits_later_fault, ScriptIntegrityFault", compiled $ plam $ \subject c -> pleafAdmitsLaterFault subject c ScriptIntegrityFault)
      , ("leaf_admits_later_fault, CekFault", compiled $ plam $ \subject c kind index sub -> pleafAdmitsLaterFault subject c (CekFault (CekFaultPosition (PurposeCoordinate kind index) sub)))
      , ("leaf_admits_later_fault, ValueFault", compiled $ plam $ \subject c kind index asset -> pleafAdmitsLaterFault subject c (ValueFault (ValueFaultPosition kind index asset)))
      , ("leaf_admits_phase", compiled $ plam $ \subject c ph -> pleafAdmitsPhase subject c ph)
      , ("leaf_admits_phase_exclusive", compiled $ plam $ \subject c ph -> pleafAdmitsPhaseExclusive subject c ph)
      , ("phase_of_reason_v1", compiled pphaseOfReason)
      , ("purpose_position_precedes_or_equals_v1", compiled $ plam $ \a b c d e f -> ppurposePositionPrecedesOrEquals (PurposeFaultPosition (PurposeCoordinate a b) c) (PurposeFaultPosition (PurposeCoordinate d e) f))
      , ("purpose_coordinate_is_valid_v1", compiled $ plam $ \a b -> ppurposeCoordinateIsValid (PurposeCoordinate a b))
      , ("resolution_coordinate_of_reason_v1 (to a sum)", compiled $ plam $ \r -> presolutionCoordinateOfReason r (-1) (\kind index -> kind * 65_536 + index))
      , ("resolution_subcheck_of_reason_v1", compiled $ plam $ \r -> presolutionSubcheckOfReason r)
      , ("purpose_coordinate_of_reason_v1 (to a sum)", compiled $ plam $ \r -> ppurposeCoordinateOfReason r (-1) (\c -> c.pcKind * 65_536 + c.pcIndex))
      , ("value_position_of_reason_v1 (to a sum)", compiled $ plam $ \r -> pvaluePositionOfReason r (-1) (\p -> p.vfKind + p.vfIndex + p.vfAsset))
      , ("network_order_context_v1", compiled $ plam $ \n header -> pnetworkOrderContext (NativeTxBodyCompact perror perror perror perror perror perror perror perror perror perror perror n) header)
      , ("subject_is_canonical_v1", compiled psubjectIsCanonical)
      ]

leafAdmitsPhaseCases :: Bool -> [ProbeCase]
leafAdmitsPhaseCases exclusive =
  [ ProbeCase (show r <> " mismatch=" <> show c <> " obs=" <> show obs) [subjectD (rejected r), ctxD c, I obs] (verdictOf (admits c (Just r) obs))
  | r <- [R 0 [0], R 1 [2, 0], R 5 [], R 6 [], R 2 [], R 8 [0], R 12 [0], R 15 [], R 17 [], R 18 [0, 0], R 25 [0], R 35 [0, 0], R 39 [], R 41 [0, 0], R 46 [], R 48 [0, 0, 1], R 48 [1, 0, 1]]
  , c <- [False, True]
  , obs <- [0, 2, 7, 8, 12]
  ]
    <> [ ProbeCase ("accepted obs=" <> show obs) [subjectD accepted, ctxD False, I obs] (Returns (boolD False))
       | obs <- [0, 2, 12]
       ]
    <> [ ProbeCase "non-canonical subject fails" [subjectD (rejected (R 6 [])) {sTx = "\x00"}, ctxD False, I 2] Fails
       , ProbeCase "invalid Plutus item kind fails" [subjectD (rejected (R 48 [2, 0, 1])), ctxD False, I 8] Fails
       ]
  where
    cmp = if exclusive then (<) else (<=)
    admits _ Nothing _ = Just False
    admits c (Just r) obs = (`cmp` obs) <$> phaseOf c r

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "first_fault_v1"
    [ sizes
    , run "network_order_context" (plam $ \a -> pconstrOf 0 [pboolD (pnetworkOrderContext (bodyOf (pat 0 a)) (pconstrFields (pat 1 a)))]) networkCases
    , run "phase_of_reason" (plam $ \a -> pintD (pphaseOfReason # pat 0 a # pcontextOf (pat 1 a))) phaseCases
    , run
        "resolution_coordinate_of_reason"
        (plam $ \a -> presolutionCoordinateOfReason (pat 0 a) (pconstant (List [])) (\kind index -> plistData # (pconsBuiltin # pintD kind # (pconsBuiltin # pintD index # pcon PNil))))
        resolutionCoordinateCases
    , run "resolution_subcheck_of_reason" (plam $ \a -> pintD (presolutionSubcheckOfReason (pat 0 a))) resolutionSubcheckCases
    , run
        "purpose_coordinate_of_reason"
        (plam $ \a -> ppurposeCoordinateOfReason (pat 0 a) (pconstant (Constr 1 [])) (\c -> pconstrOf 0 [pconstrOf 0 [pintD c.pcKind, pintD c.pcIndex]]))
        purposeCoordinateCases
    , run "purpose_coordinate_is_valid" (plam $ \a -> pboolD (ppurposeCoordinateIsValid (pcoordinate (pat 0 a)))) coordinateValidCases
    , run "purpose_position_precedes_or_equals" (plam $ \a -> pboolD (ppurposePositionPrecedesOrEquals (ppurposePosition (pat 0 a)) (ppurposePosition (pat 1 a)))) purposePrecedesCases
    , run "leaf_admits_fault" (plam $ \a -> pboolD (pleafAdmitsFaultOf a)) (leafRows <> leafGrid)
    , run "leaf_admits_resolution_fault_of_input" (plam $ \a -> pboolD (pleafAdmitsOfInputOf a)) ofInputCases
    , run
        "value_position_of_reason"
        (plam $ \a -> pvaluePositionOfReason (pat 0 a) (pconstant (Constr 1 [])) (\p -> pconstrOf 0 [pvalueD p]))
        valuePositionCases
    , run "leaf_admits_later_fault" (plam $ \a -> pboolD (pleafAdmitsLaterFaultOf a)) (laterRows <> laterGrid)
    , run "leaf_admits_phase" (plam $ \a -> pboolD (pleafAdmitsPhase (pat 0 a) (pcontextOf (pat 1 a)) (pasInt # pat 2 a))) (leafAdmitsPhaseCases False)
    , run "leaf_admits_phase_exclusive" (plam $ \a -> pboolD (pleafAdmitsPhaseExclusive (pat 0 a) (pcontextOf (pat 1 a)) (pasInt # pat 2 a))) (leafAdmitsPhaseCases True)
    , probe ledger "proof_thread_substrate_v1.subject_is_canonical.mint" (plam $ \a -> pboolD (psubjectIsCanonical # pat 0 a)) subjectCases
    ]
  where
    run function = probe ledger ("first_fault_v1." <> function <> ".mint")
    bodyOf compact =
      let body = pconstrFields (pat 0 (pconstrFields compact))
       in NativeTxBodyCompact perror perror perror perror perror perror perror perror perror perror perror (pasInt # pat 11 body)
    pvalueD p =
      pforgetData
        ( pconstrBuiltin
            # p.vfKind
            # pif (p.vfKind #== 2) (pconsBuiltin # pintD p.vfIndex # pcon PNil) (pconsBuiltin # pintD p.vfIndex # (pconsBuiltin # pintD p.vfAsset # pcon PNil))
        )
