{- | The traversal precedence of
@onchain/aiken/lib/midgard/fraud-proofs/first-fault-v1.ak@
(@fraud_proofs/first_fault_v1@): whether a leaf's recorded rejection reason
comes at or before an observed fault in the machine's order.

The subject (@VerdictSubjectV1@) and the reason inside it arrive as @Data@
and are read by position; an observed position is built by its caller and is
a Haskell value: the variant of @FaultPositionV1@ or @LaterFaultPositionV1@ is
fixed where the script is written, so a script compiles only the branch it
uses, and the position's scalars are terms. A sub-check or kind that Aiken
holds as a constructor is its index here (named in each record).

A position's terms are evaluated where this module reads them, which can be
later than in Aiken, where the caller builds the position before the call:
@leaf_admits_fault@ reads a resolution position's out-ref only when the
claimed input is compared with it, and a canonical item's index only when the
fields are equal. A caller whose term can fail (an out-ref from
@encode_midgard_tx_input@, which fails on a tx-id that is not 32 bytes or an
index outside 0 to 65,535) binds it with @plet@ before the call: otherwise a
leaf of a phase after resolve-inputs returns false (which convicts) where the
Aiken build aborts.

Aiken checks the subject once per function it passes through
(@leaf_admits_fault_v1@ and again @leaf_admits_canonical_fault_v1@ or
@leaf_admits_resolution_fault_v1@); it is the same pure check of the same
value, and it is made once here. Likewise a coordinate the function has
already found valid is not checked again where Aiken repeats the check.

Probe agreement holds on values of the Aiken types. On other data the reads
fail or take the constructor index alone, where an Aiken @when@ may take
another branch; the subject is thread state a step wrote, and a reason is the
operator's committed verdict, decoded at commit.
-}
module Midgard.FaultProof.FirstFault (
  -- * Positions
  ResolutionPosition (..),
  PurposeCoordinate (..),
  PurposeFaultPosition (..),
  FaultPosition (..),
  UnusedAuditPosition (..),
  ExecutionFaultPosition (..),
  CekFaultPosition (..),
  ValueFaultPosition (..),
  LaterFaultPosition (..),

  -- * Constants
  inputAbsenceSubcheck,

  -- * Reasons
  pnetworkOrderContext,
  pphaseOf,
  pphaseOfReason,
  presolutionCoordinateOfReason,
  presolutionSubcheckOfReason,
  ppurposeCoordinateOfReason,
  pvaluePositionOfReason,

  -- * Order
  ppurposeCoordinateIsValid,
  ppurposePositionPrecedesOrEquals,
  pleafAdmitsFault,
  pleafAdmitsLaterFault,
  pleafAdmitsPhase,
  pleafAdmitsPhaseExclusive,
  pbindPhaseReason,
  pterminalPhaseContradictionV1,
  pterminalPhaseContradictionByTagV1,
) where

import Data.ByteString qualified as BS
import Midgard.FaultProof.Substrate (pcanonicalSubject)
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pfieldsN, pguard, pinvert, pisBare, pnonEmpty, (#&&), (#/=), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..))
import Plutarch.Prelude hiding ((#&&), (#||))

-- Positions ---------------------------------------------------------------------

-- | @ResolutionPositionV1@.
data ResolutionPosition s = ResolutionPosition
  { rpSourceKind :: Term s PInteger
  , rpInputIndex :: Term s PInteger
  , rpOutRef :: Term s PByteString
  , rpSubcheck :: Term s PInteger
  }

-- | @PurposeCoordinateV1@.
data PurposeCoordinate s = PurposeCoordinate
  { pcKind :: Term s PInteger
  , pcIndex :: Term s PInteger
  }

-- | @PurposeFaultPositionV1@; the sub-check is 0 for @SourceRequired@, 1 for @RedeemerRequired@.
data PurposeFaultPosition s = PurposeFaultPosition
  { pfCoordinate :: PurposeCoordinate s
  , pfSubcheck :: Term s PInteger
  }

{- | @FaultPositionV1@ with the context and claim its callers pass, for the
two variants called.

* @CanonicalFault field item@ is @CanonicalFault(CanonicalItem{..})@ with no
  context and the claim @NotRequired@.
* @ResolutionFault mismatch position claimedRef@: the context's
  @body_network_mismatch@, and the claim as
  @input-existence-v1/terminal.ak:72-93@ builds it from the reason: no claim
  for a reason without a resolution coordinate, and otherwise one at the
  reason's own coordinate and sub-check, @ResolutionOutOfDomain@ (@PNothing@)
  or @ResolutionReopened@ with the claimed input's out-ref (@PJust@).
-}
data FaultPosition s
  = CanonicalFault (Term s PInteger) (Term s PInteger)
  | ResolutionFault (Term s PBool) (ResolutionPosition s) (Term s (PMaybe PByteString))

-- | @UnusedAuditPositionV1@: kind 0 for @UnusedWitnessAudit@, 1 for @UnusedRedeemerAudit@.
data UnusedAuditPosition s = UnusedAuditPosition
  { uaKind :: Term s PInteger
  , uaIndex :: Term s PInteger
  }

-- | @ExecutionFaultPositionV1@; the sub-check is 0 for @NativeScriptScan@, 1 for @NativeScriptEvaluation@.
data ExecutionFaultPosition s = ExecutionFaultPosition
  { efCoordinate :: PurposeCoordinate s
  , efSubcheck :: Term s PInteger
  }

-- | @CekFaultPositionV1@; the sub-check is 0 for @ReceiveLanguage@, 1 for @ScriptRun@.
data CekFaultPosition s = CekFaultPosition
  { cfCoordinate :: PurposeCoordinate s
  , cfSubcheck :: Term s PInteger
  }

{- | @ValueFaultPositionV1@: kind 0 for @InputAssetFault@, 1 for
@OutputAssetFault@, 2 for @MintAssetFault@; the index is the input, output or
mint index and the asset is 0 for a mint asset.
-}
data ValueFaultPosition s = ValueFaultPosition
  { vfKind :: Term s PInteger
  , vfIndex :: Term s PInteger
  , vfAsset :: Term s PInteger
  }

-- | @LaterFaultPositionV1@.
data LaterFaultPosition s
  = UnusedAuditFault (UnusedAuditPosition s)
  | ExecutionFault (ExecutionFaultPosition s)
  | ScriptIntegrityFault
  | CekFault (CekFaultPosition s)
  | ValueFault (ValueFaultPosition s)

-- Constants ---------------------------------------------------------------------

-- | @input_absence_subcheck@; the others are a reason's index less 18.
inputAbsenceSubcheck :: Integer
inputAbsenceSubcheck = 0

-- Reasons -----------------------------------------------------------------------

{- | @network_order_context_v1@'s @body_network_mismatch@: the body's network
id (@NativeTxBodyCompact@) against @expected_network_id@ of the header,
whose fields are given by position.
-}
pnetworkOrderContext :: NativeTxBodyCompact s -> Term s (PBuiltinList PData) -> Term s PBool
pnetworkOrderContext body header =
  plet body.networkId $ \network -> network #/= 255 #&& network #/= pasInt # pat 19 header

{- | The phase of each reason by constructor index. 13 marks
@NetworkIdMismatch@ (2 or 8 by the context) and 14 @PlutusScriptUndecodable@
(5 or 8 by its item kind).
-}
phaseTable :: BS.ByteString
phaseTable
  | BS.length table == 49 = table
  | otherwise = error "a phase per reason"
  where
    table =
      BS.pack $
        [0, 0, 3, 3, 3, 13, 2, 4, 4]
          <> replicate 5 5
          <> replicate 3 6
          <> replicate 7 7
          <> replicate 11 8
          <> replicate 4 9
          <> [10, 11, 11]
          <> replicate 5 12
          <> [8, 14]

-- | @phase_of_reason_v1@ of a reason's constructor index and fields.
pphaseOf :: Term s (PInteger :--> PBuiltinList PData :--> PBool :--> PInteger)
pphaseOf = phoistAcyclic $ plam $ \tag fields mismatch ->
  plet (pbyteAt (pconstant phaseTable) tag) $ \phase ->
    pif (phase #< 13) phase $
      pif (phase #== 13) (pif mismatch 2 8) $
        plet (pasInt # pnonEmpty fields const) $ \itemKind -> pcaseInt itemKind [5, 8]

-- | @phase_of_reason_v1@, given @body_network_mismatch@.
pphaseOfReason :: Term s (PData :--> PBool :--> PInteger)
pphaseOfReason = phoistAcyclic $ plam $ \reason mismatch -> pconstr reason $ \tag fields -> pphaseOf # tag # fields # mismatch

{- | @resolution_coordinate_of_reason_v1@: @None@, or the source kind and
input index of a resolve-inputs reason (18 to 23; @SpendInputSignerMissing@
names source kind 0).
-}
presolutionCoordinateOfReason :: Term s PData -> Term s r -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
presolutionCoordinateOfReason reason none some =
  pconstr reason $ \tag fields ->
    pif (17 #< tag #&& tag #< 24) (coordinateOfResolution tag fields some) none

coordinateOfResolution :: Term s PInteger -> Term s (PBuiltinList PData) -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
coordinateOfResolution tag fields k =
  pnonEmpty fields $ \first rest ->
    plet (pasInt # first) $ \firstInt ->
      pif (tag #== 23) (k 0 firstInt) (plet (pasInt # pnonEmpty rest const) $ \index -> k firstInt index)

-- | @resolution_subcheck_of_reason_v1@: 0 to 5 for reasons 18 to 23; any other fails.
presolutionSubcheckOfReason :: Term s PData -> Term s PInteger
presolutionSubcheckOfReason reason = pconstr reason $ \tag _ -> pguard (17 #< tag #&& tag #< 24) (tag - 18)

-- | @purpose_coordinate_of_reason_v1@: the coordinate of @ScriptSourceMissing@ (31) or @RedeemerMissing@ (32).
ppurposeCoordinateOfReason :: Term s PData -> Term s r -> (PurposeCoordinate s -> Term s r) -> Term s r
ppurposeCoordinateOfReason reason none some =
  pconstr reason $ \tag fields ->
    pif (tag #== 31 #|| tag #== 32) (pcoordinateOf fields some) none

pcoordinateOf :: Term s (PBuiltinList PData) -> (PurposeCoordinate s -> Term s r) -> Term s r
pcoordinateOf fields k =
  pfieldsN 2 fields $ \case
    [kind, index] -> \_ -> plet (pasInt # kind) $ \kindInt -> plet (pasInt # index) $ \indexInt -> k (PurposeCoordinate kindInt indexInt)
    _ -> error "two fields"

{- | @value_position_of_reason_v1@: the position of an input (42), output (43)
or mint (44) asset accumulation limit.
-}
pvaluePositionOfReason :: Term s PData -> Term s r -> (ValueFaultPosition s -> Term s r) -> Term s r
pvaluePositionOfReason reason none some =
  pconstr reason $ \tag fields ->
    pif
      (41 #< tag #&& tag #< 45)
      ( pnonEmpty fields $ \index rest ->
          plet (pasInt # index) $ \indexInt ->
            plet (pif (tag #== 44) 0 (pasInt # pnonEmpty rest const)) $ \asset -> some (ValueFaultPosition (tag - 42) indexInt asset)
      )
      none

-- Order -------------------------------------------------------------------------

-- | @purpose_coordinate_is_valid_v1@.
ppurposeCoordinateIsValid :: PurposeCoordinate s -> Term s PBool
ppurposeCoordinateIsValid c = 0 #<= c.pcKind #&& c.pcKind #<= 3 #&& 0 #<= c.pcIndex

-- | The position with its terms bound.
withPurpose :: PurposeFaultPosition s -> (PurposeFaultPosition s -> Term s r) -> Term s r
withPurpose p k =
  plet p.pfCoordinate.pcKind $ \kind ->
    plet p.pfCoordinate.pcIndex $ \index ->
      plet p.pfSubcheck $ \subcheck -> k (PurposeFaultPosition (PurposeCoordinate kind index) subcheck)

{- | @purpose_position_precedes_or_equals_v1@: both coordinates valid, then
(kind, index), then @SourceRequired@ before @RedeemerRequired@.
-}
ppurposePositionPrecedesOrEquals :: PurposeFaultPosition s -> PurposeFaultPosition s -> Term s PBool
ppurposePositionPrecedesOrEquals leftTerms rightTerms =
  withPurpose leftTerms $ \left ->
    withPurpose rightTerms $ \right ->
      pguard (ppurposeCoordinateIsValid left.pfCoordinate #&& ppurposeCoordinateIsValid right.pfCoordinate) $
        pcoordinateOrder left.pfCoordinate right.pfCoordinate (left.pfSubcheck #== 0 #|| right.pfSubcheck #== 1)

-- | (kind, index) lexicographically, the given verdict at one coordinate.
pcoordinateOrder :: PurposeCoordinate s -> PurposeCoordinate s -> Term s PBool -> Term s PBool
pcoordinateOrder left right same =
  pif
    (left.pcKind #/= right.pcKind)
    (left.pcKind #< right.pcKind)
    (pif (left.pcIndex #/= right.pcIndex) (left.pcIndex #< right.pcIndex) same)

{- | @leaf_admits_fault_v1@ for its two live callers.

The claim's checks against the reason are not made: each caller builds the
claim from the reason (see 'FaultPosition'), so @claimed == NotRequired@
holds wherever Aiken expects it, and a reopened or out-of-domain claim is at
the reason's coordinate and sub-check.
-}
pleafAdmitsFault :: Term s PData -> FaultPosition s -> Term s PBool
pleafAdmitsFault subject observed =
  pcanonicalSubject subject $ \reason -> case observed of
    CanonicalFault field item -> pcanonical reason field item
    ResolutionFault mismatch position claimedRef -> presolution reason position mismatch claimedRef

{- | @leaf_admits_canonical_fault_v1@ against an observed item: a canonical
reason (0 or 1) at or before it, by field, then an item by index before the
field's end.
-}
pcanonical :: Term s PData -> Term s PInteger -> Term s PInteger -> Term s PBool
pcanonical reason observedField observedItem =
  pconstr reason $ \option some ->
    pif (option #== 1) (pconstant False) $
      pconstr (pat 0 some) $ \tag fields ->
        pif (1 #< tag) (pconstant False) $
          plet (pasInt # pnonEmpty fields const) $ \field ->
            plet observedField $ \other ->
              pif (field #== other) (tag #== 1 #&& pasInt # pat 1 fields #<= observedItem) (field #< other)

{- | @leaf_admits_resolution_fault_v1@. A reason before the resolve-inputs
phase admits, one after it does not, and so does the validity check at its
start. Any other resolve-inputs reason admits nothing when the claim is out of
domain, and is otherwise compared at its coordinate and sub-check, with the
claimed input's out-ref, against the observed position.
-}
presolution :: Term s PData -> ResolutionPosition s -> Term s PBool -> Term s (PMaybe PByteString) -> Term s PBool
presolution reason observed mismatch claimedRef =
  pconstr reason $ \option some ->
    pif (option #== 1) (pconstant False) $
      plet (pat 0 some) $ \r ->
        pconstr r $ \tag fields ->
          plet (pphaseOf # tag # fields # mismatch) $ \phase ->
            pif (phase #< 7) (pconstant True) $
              pif (7 #< phase) (pconstant False) $
                -- `r == ValidityIntervalExcludesBlockSlot`, a comparison with a constant.
                pif (pisBare 17 # r) (pconstant True) $
                  -- 17 with fields has no coordinate: `expect Some(..)` fails.
                  pguard (17 #< tag) $
                    coordinateOfResolution tag fields $ \kind index ->
                      pmatch claimedRef $ \case
                        PNothing -> pconstant False
                        PJust ref -> presolutionPrecedes kind index ref (tag - 18) observed

{- | @resolution_position_precedes_or_equals_v1@ of the reason's position,
given by its parts (its sub-check is 0 to 5 by construction), and the
observed one: both in range, then by out-ref; one out-ref at two positions
fails, and at one position the sub-checks decide.
-}
presolutionPrecedes :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> ResolutionPosition s -> Term s PBool
presolutionPrecedes leftKind leftIndex leftRefTerm leftSub right =
  plet leftRefTerm $ \leftRef ->
    plet right.rpSourceKind $ \rightKind ->
      plet right.rpInputIndex $ \rightIndex ->
        plet right.rpOutRef $ \rightRef ->
          plet right.rpSubcheck $ \rightSub ->
            let inRange kind index ref = (kind #== 0 #|| kind #== 1) #&& 0 #<= index #&& plengthBS # ref #== 38
             in pguard (inRange leftKind leftIndex leftRef #&& inRange rightKind rightIndex rightRef #&& 0 #<= rightSub #&& rightSub #<= 5) $
                  pif (leftRef #< rightRef) (pconstant True) $
                    pif
                      (leftRef #== rightRef)
                      (pguard (leftKind #== rightKind #&& leftIndex #== rightIndex) (leftSub #<= rightSub))
                      (pconstant False)

-- | Hoisted core of 'pleafAdmitsPhase' and 'pleafAdmitsPhaseExclusive'.
pleafAdmitsPhaseImpl :: Term s (PData :--> PBool :--> PInteger :--> PBool)
pleafAdmitsPhaseImpl = phoistAcyclic $ plam $ \subject mismatch observedPhase ->
  pcanonicalSubject subject $ \reason ->
    pconstr reason $ \option some ->
      pif (option #== 1) (pconstant False) (pphaseOfReason # pat 0 some # mismatch #<= observedPhase)

{- | Whether a canonical @VerdictSubjectV1@'s recorded rejection reason has
phase @<= observedPhase@ (always @False@ for an accepted leaf).
-}
pleafAdmitsPhase :: Term s PData -> Term s PBool -> Term s PInteger -> Term s PBool
pleafAdmitsPhase subject mismatch observedPhase =
  pleafAdmitsPhaseImpl # subject # mismatch # observedPhase

{- | Strict-phase variant of 'pleafAdmitsPhase': whether the recorded rejection
reason has phase @< observedPhase@ (for first-in-phase checks where even later
reasons of the same phase are preceded).
-}
pleafAdmitsPhaseExclusive :: Term s PData -> Term s PBool -> Term s PInteger -> Term s PBool
pleafAdmitsPhaseExclusive subject mismatch observedPhase =
  pleafAdmitsPhaseImpl # subject # mismatch # (observedPhase - 1)

-- | Guard @subject@ to be canonical and either Direction A (@None@), exact
-- Direction B (@Some(exactReason)@), or a Direction-B compound fault whose
-- recorded rejection reason belongs to a strictly later phase than @myPhase@.
pbindPhaseReasonImpl :: Term s (PData :--> PData :--> PInteger :--> PData)
pbindPhaseReasonImpl = phoistAcyclic $ plam $ \subject exactReason myPhase ->
  pguard
    ( pcanonicalSubject subject $ \reasonOpt ->
        pconstr reasonOpt $ \opt some ->
          opt #== 1
            #|| plet
              (pat 0 some)
              (\r -> r #== exactReason #|| myPhase #< pphaseOfReason # r # pconstant True)
    )
    subject

pbindPhaseReason :: Term s PData -> Term s PData -> Integer -> Term s PData
pbindPhaseReason subject exactReason myPhase =
  pbindPhaseReasonImpl # subject # exactReason # pconstant myPhase

-- | Terminal contradiction for a single-fault phase: Direction A requires
-- @faultHolds@; exact-reason Direction B requires @not faultHolds@; strictly
-- later-phase Direction B (compound fault) requires @faultHolds@.
pterminalPhaseContradictionImpl :: Term s (PData :--> PData :--> PInteger :--> PBool :--> PBool)
pterminalPhaseContradictionImpl = phoistAcyclic $ plam $ \subject exactReason myPhase faultHolds ->
  pcanonicalSubject subject $ \reasonOpt ->
    pconstr reasonOpt $ \opt some ->
      pif
        (opt #== 1)
        faultHolds
        ( plet (pat 0 some) $ \r ->
            pif
              (r #== exactReason)
              (pinvert faultHolds)
              (faultHolds #&& myPhase #< pphaseOfReason # r # pconstant True)
        )

pterminalPhaseContradictionV1 :: Term s PData -> Term s PData -> Integer -> Term s PBool -> Term s PBool
pterminalPhaseContradictionV1 subject exactReason myPhase faultHolds =
  pterminalPhaseContradictionImpl # subject # exactReason # pconstant myPhase # faultHolds

-- | Tag-matched variant of 'pterminalPhaseContradictionV1' (for families whose
-- exact rejection reason carries a coordinate verified in an earlier step).
pterminalPhaseContradictionByTagV1 :: Term s PData -> Integer -> Integer -> Term s PBool -> Term s PBool
pterminalPhaseContradictionByTagV1 subject exactTag myPhase faultHolds =
  pcanonicalSubject subject $ \reasonOpt ->
    pconstr reasonOpt $ \opt some ->
      pif
        (opt #== 1)
        faultHolds
        ( plet (pat 0 some) $ \r ->
            pif
              (pconstr r (\rTag _ -> rTag #== pconstant exactTag))
              (pinvert faultHolds)
              (faultHolds #&& pconstant myPhase #< pphaseOfReason # r # pconstant True)
        )

-- Later faults ------------------------------------------------------------------

-- | The position with its terms bound: Aiken reads all of them first, in @later_fault_position_is_valid_v1@.
withLater :: LaterFaultPosition s -> (LaterFaultPosition s -> Term s r) -> Term s r
withLater position k = case position of
  UnusedAuditFault p -> plet p.uaKind $ \kind -> plet p.uaIndex $ \index -> k (UnusedAuditFault (UnusedAuditPosition kind index))
  ExecutionFault p -> coordinate p.efCoordinate $ \c -> plet p.efSubcheck $ \sub -> k (ExecutionFault (ExecutionFaultPosition c sub))
  ScriptIntegrityFault -> k ScriptIntegrityFault
  CekFault p -> coordinate p.cfCoordinate $ \c -> plet p.cfSubcheck $ \sub -> k (CekFault (CekFaultPosition c sub))
  ValueFault p -> plet p.vfKind $ \kind -> plet p.vfIndex $ \index -> plet p.vfAsset $ \asset -> k (ValueFault (ValueFaultPosition kind index asset))
  where
    coordinate c f = plet c.pcKind $ \kind -> plet c.pcIndex $ \index -> f (PurposeCoordinate kind index)

-- | @later_fault_position_is_valid_v1@ (a mint asset's 0 passes the asset test).
platerFaultPositionIsValid :: LaterFaultPosition s -> Term s PBool
platerFaultPositionIsValid = \case
  UnusedAuditFault p -> 0 #<= p.uaIndex
  ExecutionFault p -> ppurposeCoordinateIsValid p.efCoordinate
  ScriptIntegrityFault -> pconstant True
  CekFault p -> ppurposeCoordinateIsValid p.cfCoordinate
  ValueFault p -> 0 #<= p.vfIndex #&& 0 #<= p.vfAsset

-- | @later_fault_phase_v1@.
laterFaultPhase :: LaterFaultPosition s -> Term s PInteger
laterFaultPhase = \case
  UnusedAuditFault _ -> 8
  ExecutionFault _ -> 9
  ScriptIntegrityFault -> 10
  CekFault _ -> 11
  ValueFault _ -> 12

{- | @leaf_admits_later_fault_v1@: a canonical subject and a valid observed
position, then false for an accepted leaf and otherwise
@reason_precedes_or_equals_later_fault_v1@.
-}
pleafAdmitsLaterFault :: Term s PData -> Term s PBool -> LaterFaultPosition s -> Term s PBool
pleafAdmitsLaterFault subject mismatch observedTerms =
  pcanonicalSubject subject $ \reason ->
    withLater observedTerms $ \observed ->
      pguard (platerFaultPositionIsValid observed) $
        pconstr reason $ \option some ->
          pif (option #== 1) (pconstant False) $
            pconstr (pat 0 some) $ \tag fields ->
              plet (pphaseOf # tag # fields # mismatch) $ \phase ->
                plet (laterFaultPhase observed) $ \observedPhase ->
                  pif (phase #/= observedPhase) (phase #< observedPhase) (psamePhase tag fields observed)

{- | @reason_precedes_or_equals_later_fault_v1@ once both are in the observed
phase. The observed position is valid, so only the recorded side's
coordinates are checked.
-}
psamePhase :: forall s. Term s PInteger -> Term s (PBuiltinList PData) -> LaterFaultPosition s -> Term s PBool
psamePhase tag fields = \case
  -- Unused witness (33) before unused redeemer (34), each by ordinal; any
  -- other script-sources reason is earlier than both audits.
  UnusedAuditFault p ->
    let recorded :: Integer -> Term s PBool
        recorded kind =
          plet (pasInt # pnonEmpty fields const) $ \index ->
            pguard (0 #<= index) (pif (p.uaKind #== pconstant kind) (index #<= p.uaIndex) (pconstant (kind == 0)))
     in pif (tag #== 33) (recorded 0) (pif (tag #== 34) (recorded 1) (pconstant True))
  -- 35 to 37 are the scan (0), 38 the evaluation (1).
  ExecutionFault p -> precedes p.efCoordinate (tag #/= 38 #|| p.efSubcheck #== 1)
  ScriptIntegrityFault -> pconstant True
  -- 40 is the receive-language check (0), 41 the run (1).
  CekFault p -> precedes p.cfCoordinate (tag #== 40 #|| p.cfSubcheck #== 1)
  ValueFault p -> pvalueKeyOfReason tag fields $ \stage major minor ->
    pif (stage #/= p.vfKind) (stage #< p.vfKind) (pif (major #/= p.vfIndex) (major #< p.vfIndex) (minor #<= p.vfAsset))
  where
    precedes observed same =
      pcoordinateOf fields $ \recorded ->
        pguard (ppurposeCoordinateIsValid recorded) (pcoordinateOrder recorded observed same)

{- | @value_key_of_reason_v1@ for reasons 42 to 46, each bound: (stage, major,
minor), every index at least 0. Any other reason fails.
-}
pvalueKeyOfReason :: Term s PInteger -> Term s (PBuiltinList PData) -> (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pvalueKeyOfReason tag fields k =
  plet (tag - 42) $ \arm ->
    plet (pcaseInt arm [0, 1, 2, 1, 3]) $ \stage ->
      plet (pif (arm #== 4) 0 (plet (pasInt # pnonEmpty fields const) $ \major -> pguard (0 #<= major) major)) $ \major ->
        let asset = plet (pasInt # pat 1 fields) $ \minor -> pguard (0 #<= minor) minor
         in plet (pcaseInt arm [asset, asset, 0, -1, 0]) $ \minor -> k stage major minor
