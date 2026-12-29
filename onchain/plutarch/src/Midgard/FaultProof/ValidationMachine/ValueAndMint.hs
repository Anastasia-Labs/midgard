{- | Validation-machine @ValueAndMint@ phase verifiers (K099): ports 100% of
@onchain/aiken/lib/midgard/validation-machine/value-and-mint.ak@ (1,297 lines /
846 live lines) plus @verify_value_and_mint_one_step_v1@ from
@validation-machine/one-step.ak:212-221@.

Optimization notes:
* 'pvalueAndMintControlFromWitnessRaw' decodes the 11-element work witness once
  and preserves the raw @native_control_cbor@ and @value_accumulator_cbor@.
  'pvalueAndMintVerifiedBodyWithRaw' encodes 'NativeScriptsControl' once into
  @defEncNative@ to authenticate the pre-state work witness, then passes
  @defEncNative@ (and @rawAccCbor@ when unmodified) straight into the successor
  encoder—eliminating a full second 25-field + 8-frontier re-encode on every
  @ValueAndMint@ step.
* 'pverifyAssetFoldClaim' checks the mutation outcome directly against
  @claim.outcome@ without allocating an intermediate @ValueAccumulatorUpdateV1@
  wrapper, and 'pverifyValueAndMint*AssetDispatch' reuses
  'pencodeValueAccumulatorData' on @ValueAccumulatorUpdated@.
* Stage-0 initial-accumulator equality compares @rawAccCbor@ directly against
  the 38-byte canonical encoding of 'pinitialValueAccumulator'.
-}
module Midgard.FaultProof.ValidationMachine.ValueAndMint (
  -- * Rejection reason tags (@rejection_reason_v1@)
  reasonInputAssetAccumulationLimit,
  reasonOutputAssetAccumulationLimit,
  reasonMintAssetAccumulationLimit,
  reasonOutputBelowMinAda,
  reasonValueNotPreserved,

  -- * Auxiliary witness tags (@validation_machine/machine_types@)
  auxResolvedInputReplayWitness,
  auxValueInputAssetWitness,
  auxValueOutputAssetWitness,
  auxValueMintAssetWitness,
  auxValueOutputDescriptorWitness,

  -- * Pure asset-fold engine (@value-and-mint.ak:38-133, 1047-1086@)
  papplyValueAssetMutation,
  pverifyAssetFoldClaim,

  -- * Per-kind semantic verifiers (@value-and-mint.ak:747-1043@)
  pverifyValueAndMintBeginSemanticsV1,
  pverifyValueAndMintReplayBeginSemanticsV1,
  pverifyValueAndMintReplayInputSemanticsV1,
  pverifyValueAndMintReplayAssetSemanticsV1,
  pverifyValueAndMintReplayFinishSemanticsV1,
  pverifyValueAndMintOutputDescriptorSemanticsV1,
  pverifyValueAndMintOutputAssetSemanticsV1,
  pverifyValueAndMintOutputFinishSemanticsV1,
  pverifyValueAndMintMintAssetSemanticsV1,
  pverifyValueAndMintMintFinishSemanticsV1,
  pverifyValueAndMintFinalizeSemanticsV1,

  -- * Yield-dispatched asset verifiers (@value-and-mint.ak:1188-1297@)
  pverifyValueAndMintReplayAssetDispatch,
  pverifyValueAndMintOutputAssetDispatch,
  pverifyValueAndMintMintAssetDispatch,

  -- * Aggregate & one-step verifiers (@value-and-mint.ak:651-678@, @one-step.ak:212-221@)
  pverifyValueAndMint,
  pverifyValueAndMintOneStepV1,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env (..))
import Midgard.FaultProof.ValidationMachine.CanonicalDecode (auxNoAuxiliaryWitness)
import Midgard.FaultProof.ValidationMachine.Shared (
  pacceptedSuccessorIsExact,
  pdefiniteBytes,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  pmintAssetLeafHash,
  poutputMeetsMinAdaV1,
  unsetReasonCoordinate,
  valueMapMaximumProofSteps,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  NativeScriptsControl (..),
  maxDistinctAssetCount,
  pencodeNativeScriptsControlV1,
  pnativeScriptsControlFromWitness,
  pnativeScriptsControlIsWellFormed,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  pemptyResolutionScheduleHash,
  presolutionScheduleNodeHash,
  pserInt,
  pserInts,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPostResolve (
  ValueAccumulator (..),
  ValueAndMintControl (..),
  pencodeValueAccumulatorData,
  pencodeValueAccumulatorV1,
  pvalueAccumulatorFromCbor,
  pvalueAccumulatorFromData,
  pvalueAccumulatorToData,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  pconstrTag,
  phaseValueAndMint,
  phashValidationContext,
  phashWorkWitness,
  pstructuralTransitionIsValid,
 )
import Midgard.Lib.Cbor.Deserialise (pdecode)
import Midgard.Lib.Data (
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisBare,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (
  PCommitment (..),
  pdecodeCommitment,
  pverifyAssetMembership,
 )
import Midgard.Lib.Mpf.Proof (
  pinsertOrUpdateRootPairedFold,
  pproofHasAtMostSteps,
 )
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  TxCompactView (..),
 )
import Midgard.Lib.NativeTx.Compact.Source (
  pdecodeTxCompactViewV1,
  ptxProofCommitmentV1,
 )
import Midgard.Lib.ScriptProof (
  poutputDescriptorLeafHash,
  presolvedContextItemLeafHash,
 )
import Midgard.Lib.ValidationMerkle (pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))

-- Constants -------------------------------------------------------------------

reasonInputAssetAccumulationLimit, reasonOutputAssetAccumulationLimit :: Integer
reasonMintAssetAccumulationLimit, reasonOutputBelowMinAda, reasonValueNotPreserved :: Integer
reasonInputAssetAccumulationLimit = 42
reasonOutputAssetAccumulationLimit = 43
reasonMintAssetAccumulationLimit = 44
reasonOutputBelowMinAda = 45
reasonValueNotPreserved = 46

auxResolvedInputReplayWitness, auxValueInputAssetWitness, auxValueOutputAssetWitness :: Integer
auxValueMintAssetWitness, auxValueOutputDescriptorWitness :: Integer
auxResolvedInputReplayWitness = 7
auxValueInputAssetWitness = 24
auxValueOutputAssetWitness = 25
auxValueMintAssetWitness = 26
auxValueOutputDescriptorWitness = 34

-- | Canonical CBOR of @initial_value_accumulator()@: @[0, 0^32, 0, 0]@.
initialAccCbor :: ByteString
initialAccCbor = "\x84\x00\x58\x20" <> noRejectionCodeHash <> "\x00\x00"

pnoRejHash :: Term s PByteString
pnoRejHash = phoistAcyclic $ pconstant noRejectionCodeHash

pboolFromData :: Term s PData -> Term s PBool
pboolFromData d = pconstr d $ \tag fs ->
  pnoMore fs $ pcaseInt tag [pconstant False, pconstant True]

-- Pure asset-fold engine (@value-and-mint.ak:38-133, 1047-1086@) --------------

pupdateValueAssetDeltaRoot ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PBool ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PMaybe PByteString)
pupdateValueAssetDeltaRoot root unit qtyDelta wasPresent oldDelta proof =
  pif
    (pinvert wasPresent #&& oldDelta #/= 0)
    (pcon PNothing)
    ( pinsertOrUpdateRootPairedFold
        # wasPresent
        # root
        # unit
        # pif wasPresent (pserInt # oldDelta) (pconstant "")
        # (pserInt # (oldDelta + qtyDelta))
        # proof
    )

-- | @validation_machine/value_and_mint.apply_value_asset_mutation@.
-- Takes @ValueAccumulatorV1@ and @ValueAssetMutationWitnessV1@ as @Data@;
-- returns @ValueAccumulatorUpdateV1@ as @Data@.
papplyValueAssetMutation ::
  Term s (PData :--> PByteString :--> PInteger :--> PData :--> PData)
papplyValueAssetMutation = phoistAcyclic $ plam $ \accD unit qtyDelta mutD ->
  pvalueAccumulatorFromData accD $ \acc ->
    pwithAssetMutation
      acc
      unit
      qtyDelta
      mutD
      (pconstant (Constr 1 []))
      (pconstant (Constr 2 []))
      (\nextAcc -> pconstrOf 0 [pvalueAccumulatorToData nextAcc])

-- | Internal continuation-based asset mutation avoiding intermediate wrappers.
pwithAssetMutation ::
  ValueAccumulator s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s r ->
  Term s r ->
  (ValueAccumulator s -> Term s r) ->
  Term s r
pwithAssetMutation acc unit qtyDelta mutD onLimit onInvalid onUpdated =
  pif
    (pconstant maxDistinctAssetCount #<= acc.vaAssetEntryCount)
    onLimit
    ( pfieldsN 3 (pconstrFields mutD) $ \case
        [wasPresD, oldDeltaD, proofD] -> \_ ->
          plet (plengthBS # unit) $ \uLen ->
            plet (pasList # proofD) $ \proof ->
              pif
                ( uLen #< 28
                    #|| 60 #< uLen
                    #|| qtyDelta #== 0
                    #|| pinvert (pproofHasAtMostSteps # proof # pconstant valueMapMaximumProofSteps)
                )
                onInvalid
                ( plet (pboolFromData wasPresD) $ \wasPres ->
                    plet (pasInt # oldDeltaD) $ \oldDelta ->
                      pmatch (pupdateValueAssetDeltaRoot acc.vaAssetRoot unit qtyDelta wasPres oldDelta proof) $ \case
                        PNothing -> onInvalid
                        PJust nextRoot ->
                          plet (oldDelta + qtyDelta) $ \nextDelta ->
                            plet
                              ( pif
                                  (oldDelta #== 0 #&& nextDelta #/= 0)
                                  (acc.vaNonzeroAssetCount + 1)
                                  (pif (oldDelta #/= 0 #&& nextDelta #== 0) (acc.vaNonzeroAssetCount - 1) acc.vaNonzeroAssetCount)
                              )
                              $ \nextNonzero ->
                                pif
                                  (nextNonzero #< 0)
                                  onInvalid
                                  ( onUpdated
                                      ValueAccumulator
                                        { vaLovelaceDelta = acc.vaLovelaceDelta
                                        , vaAssetRoot = nextRoot
                                        , vaAssetEntryCount = acc.vaAssetEntryCount + 1
                                        , vaNonzeroAssetCount = nextNonzero
                                        }
                                  )
                )
        _ -> \_ -> error "pfieldsN 3 binds three fields"
    )

-- | @validation_machine/value_and_mint.verify_asset_fold_claim@.
-- Single-instantiated so 'pdecodeCommitment', 'pverifyAssetMembership', and
-- 'pwithAssetMutation' appear once in the compiled yield script.
-- @expectDesc@ enforces @Some@ vs @None@ on field 6 in the same @descOptD@ unpack.
pverifyAssetFoldClaim :: Term s (PData :--> PBool :--> PBool :--> PBool)
pverifyAssetFoldClaim = phoistAcyclic $ plam $ \claimD expectDesc negateQty ->
  pfieldsN 7 (pconstrFields claimD) $ \case
    [policyD, nameD, qtyD, mutD, preAccD, outcomeD, descOptD] -> \_ ->
      pconstr outcomeD $ \outTag outFs ->
        pif
          (outTag #== 2)
          (pnoMore outFs (pconstant False))
          ( plet (outTag #== 1) $ \expectLimit ->
              pguard (outTag #== 0 #|| expectLimit) $
                plet (pasByteStr # policyD) $ \policyId ->
                  plet (pasByteStr # nameD) $ \assetName ->
                    plet (pasInt # qtyD) $ \qty ->
                      let descOk =
                            pconstr descOptD $ \dTag dFs ->
                              pcaseInt
                                dTag
                                [ -- 0: Some(AssetDescriptorClaim)
                                  expectDesc
                                    #&& ( pnonEmpty dFs $ \d moreD ->
                                            pnoMore moreD $
                                              pfieldsN 5 (pconstrFields d) $ \case
                                                [descCborD, assetIdxD, peaksD, sibsD, assetCntD] -> \_ ->
                                                  pmatch (pdecodeCommitment # (pasByteStr # descCborD)) $ \desc ->
                                                    desc.assetCount #== pasInt # assetCntD
                                                      #&& pverifyAssetMembership
                                                        desc
                                                        (pasInt # assetIdxD)
                                                        policyId
                                                        assetName
                                                        qty
                                                        (pasList # peaksD)
                                                        (pasList # sibsD)
                                                _ -> \_ -> error "pfieldsN 5 binds five fields"
                                        )
                                , -- 1: None
                                  pnoMore dFs (pinvert expectDesc)
                                ]
                       in descOk
                            #&& pvalueAccumulatorFromData
                              preAccD
                              ( \preAcc ->
                                  plet (pif negateQty (0 - qty) qty) $ \qtyDelta ->
                                    pwithAssetMutation
                                      preAcc
                                      (policyId <> assetName)
                                      qtyDelta
                                      mutD
                                      (expectLimit #&& pnoMore outFs (pconstant True))
                                      (pconstant False)
                                      ( \nextAcc ->
                                          pinvert expectLimit
                                            #&& pnonEmpty
                                              outFs
                                              (\expectedAccD moreO -> pnoMore moreO (pvalueAccumulatorMatches nextAcc expectedAccD))
                                      )
                              )
          )
    _ -> \_ -> error "pfieldsN 7 binds seven fields"

-- Unlike the trusted control decoder, equality also requires the tag and exact arity.
pvalueAccumulatorMatches :: ValueAccumulator s -> Term s PData -> Term s PBool
pvalueAccumulatorMatches acc d =
  pconstr d $ \tag fields ->
    pfieldsN 4 fields $ \case
      [love, root, entries, nonzero] -> \rest ->
        tag #== 0
          #&& pisEmpty rest
          #&& pasInt # love #== acc.vaLovelaceDelta
          #&& pasByteStr # root #== acc.vaAssetRoot
          #&& pasInt # entries #== acc.vaAssetEntryCount
          #&& pasInt # nonzero #== acc.vaNonzeroAssetCount
      _ -> \_ -> perror

-- Control decoding, verification & raw-prefix encoding ------------------------

pvalueAndMintControlFromWitnessRaw ::
  Term s PByteString ->
  (Term s PByteString -> Term s PByteString -> ValueAndMintControl s -> Term s r) ->
  Term s r
pvalueAndMintControlFromWitnessRaw witnessCborTerm k =
  plet witnessCborTerm $ \witnessCbor ->
    plet (pdecode # (plengthBS # witnessCbor) # witnessCbor) $ \decoded ->
      pfieldsN 11 (pasList # decoded) $ \case
        [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10] -> \more ->
          pnoMore more $
            plet (pasByteStr # f0) $ \rawNat ->
              plet (pasByteStr # f10) $ \rawAcc ->
                pnativeScriptsControlFromWitness rawNat $ \natCtrl ->
                  pvalueAccumulatorFromCbor rawAcc $ \acc ->
                    plet pasByteStr $ \unB ->
                      plet pasInt $ \unI ->
                        plet (unI # f1) $ \stage ->
                          plet (unB # f2) $ \replaySched ->
                            plet (unI # f3) $ \replayCur ->
                              plet (unI # f4) $ \replayAssetCur ->
                                plet (unB # f5) $ \replayValHash ->
                                  plet (unB # f6) $ \replayRemSched ->
                                    plet (unI # f7) $ \outCur ->
                                      plet (unI # f8) $ \outAssetCur ->
                                        plet (unI # f9) $ \mintCur ->
                                          k
                                            rawNat
                                            rawAcc
                                            ValueAndMintControl
                                              { vmcNativeControl = natCtrl
                                              , vmcStage = stage
                                              , vmcReplayScheduleHash = replaySched
                                              , vmcReplayCursor = replayCur
                                              , vmcReplayAssetCursor = replayAssetCur
                                              , vmcReplayValueHash = replayValHash
                                              , vmcReplayRemainingScheduleHash = replayRemSched
                                              , vmcOutputCursor = outCur
                                              , vmcOutputAssetCursor = outAssetCur
                                              , vmcMintCursor = mintCur
                                              , vmcValueAccumulator = acc
                                              }
        _ -> \_ -> error "pfieldsN 11 binds eleven fields"

pencodeValueAndMintRawFn ::
  Term
    s
    ( PByteString
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
    )
pencodeValueAndMintRawFn = phoistAcyclic $
  plam $ \defEncNative stage repSched repCur repAssetCur repValHash repRemSched outCur outAssetCur mintCur accCbor ->
    ( (pconstant "\x8b" <> defEncNative)
        <> (pserInt # stage <> pconstant "\x58\x20" <> repSched)
    )
      <> ( (pserInts [repCur, repAssetCur] <> pconstant "\x58\x20" <> repValHash <> pconstant "\x58\x20" <> repRemSched)
             <> (pserInts [outCur, outAssetCur, mintCur] <> pdefiniteBytes # accCbor)
         )

-- | Encode a @ValueAndMintControlV1@ reusing pre-encoded @pdefiniteBytes # encNative@
-- and already-encoded @accCbor@. All three 32-byte hashes are proven length 32.
pencodeValueAndMintRaw ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString
pencodeValueAndMintRaw defEncNative stage repSched repCur repAssetCur repValHash repRemSched outCur outAssetCur mintCur accCbor =
  pencodeValueAndMintRawFn
    # defEncNative
    # stage
    # repSched
    # repCur
    # repAssetCur
    # repValHash
    # repRemSched
    # outCur
    # outAssetCur
    # mintCur
    # accCbor

psuccessorIsExactRaw ::
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PBool
psuccessorIsExactRaw prePc claimedSucc nextWitness =
  pats [7, 9] (pconstrFields claimedSucc) $ \case
    [postPhaseD, postWorkRootD] ->
      pconstrTag postPhaseD #== pconstant phaseValueAndMint
        #&& pasByteStr # postWorkRootD #== phashWorkWitness # pconstant phaseValueAndMint # (prePc + 1) # nextWitness
    _ -> perror

-- | Shared control verification (@value-and-mint.ak:687-740@).
-- Encodes @NativeScriptsControl@ once and hands @(body, prePc, claimedSucc,
-- defEncNative, rawAcc, control, controlOk)@ to @k@.
pwithVerifiedValueAndMint ::
  Term s PData ->
  Term s PData ->
  ( NativeTxBodyCompact s ->
    Term s PInteger ->
    Term s PData ->
    Term s PByteString ->
    Term s PByteString ->
    ValueAndMintControl s ->
    Term s PBool ->
    Term s PBool
  ) ->
  Term s PBool
pwithVerifiedValueAndMint pre witness k =
  pfieldsN 2 (pconstrFields witness) $ \case
    [workWitnessD, claimedSucc] -> \_ ->
      plet (pasByteStr # workWitnessD) $ \workWitnessCbor ->
        pvalueAndMintControlFromWitnessRaw workWitnessCbor $ \_ rawAcc c ->
          pats [3, 4, 5, 8] (pconstrFields pre) $ \case
            [preTxCommD, preCtxHashD, preSrcKindD, prePcD] ->
              plet (pconstrTag preSrcKindD) $ \srcKind ->
                let nc = c.vmcNativeControl
                 in pdecodeTxCompactViewV1 srcKind nc.nscCompactCbor $ \view ->
                        plet (pdefiniteBytes # pencodeNativeScriptsControlV1 nc) $ \defEncNative ->
                          let controlOk =
                                ptxProofCommitmentV1 srcKind nc.nscCompactCbor nc.nscWitnessSetCompactCbor nc.nscFieldPreimageLengthsCbor #== pasByteStr # preTxCommD
                                  #&& phashValidationContext nc.nscContextCbor #== pasByteStr # preCtxHashD
                                  #&& pnativeScriptsControlIsWellFormed nc
                                  #&& nc.nscExecutionCursor #== nc.nscExecutionCount
                                  #&& plengthBS # c.vmcReplayScheduleHash #== 32
                                  #&& plengthBS # c.vmcReplayValueHash #== 32
                                  #&& plengthBS # c.vmcReplayRemainingScheduleHash #== 32
                                  #&& 0 #<= c.vmcReplayCursor
                                  #&& c.vmcReplayCursor #<= nc.nscResolvedInputCount
                                  #&& 0 #<= c.vmcReplayAssetCursor
                                  #&& c.vmcReplayAssetCursor #<= pconstant maxDistinctAssetCount
                                  #&& ( (c.vmcStage #== 2 #&& 0 #< c.vmcReplayAssetCursor)
                                          #|| (c.vmcStage #== 3 #&& 0 #< c.vmcOutputAssetCursor)
                                          #|| (c.vmcReplayValueHash #== pnoRejHash)
                                      )
                                  #&& 0 #<= c.vmcOutputCursor
                                  #&& c.vmcOutputCursor #<= nc.nscOutputCount
                                  #&& 0 #<= c.vmcOutputAssetCursor
                                  #&& c.vmcOutputAssetCursor #<= pconstant maxDistinctAssetCount
                                  #&& 0 #<= c.vmcMintCursor
                                  #&& c.vmcMintCursor #<= nc.nscMintCount
                                  #&& 0 #<= c.vmcStage
                                  #&& c.vmcStage #<= 5
                                  #&& ( workWitnessCbor
                                          #== pencodeValueAndMintRaw
                                            defEncNative
                                            c.vmcStage
                                            c.vmcReplayScheduleHash
                                            c.vmcReplayCursor
                                            c.vmcReplayAssetCursor
                                            c.vmcReplayValueHash
                                            c.vmcReplayRemainingScheduleHash
                                            c.vmcOutputCursor
                                            c.vmcOutputAssetCursor
                                            c.vmcMintCursor
                                            rawAcc
                                      )
                           in k view.body (pasInt # prePcD) claimedSucc defEncNative rawAcc c controlOk
            _ -> perror
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- Stage bodies (@value-and-mint.ak:150-649@) ----------------------------------

pstageZeroBody ::
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PBool
pstageZeroBody prePc claimedSucc defEncNative rawAcc c =
  let resSched = c.vmcNativeControl.nscResolutionScheduleHash
   in c.vmcReplayScheduleHash #== pemptyResolutionScheduleHash
        #&& c.vmcReplayCursor #== 0
        #&& c.vmcReplayAssetCursor #== 0
        #&& c.vmcReplayValueHash #== pnoRejHash
        #&& c.vmcReplayRemainingScheduleHash #== pemptyResolutionScheduleHash
        #&& c.vmcOutputCursor #== 0
        #&& c.vmcOutputAssetCursor #== 0
        #&& c.vmcMintCursor #== 0
        #&& rawAcc #== pconstant initialAccCbor
        #&& pinvert (resSched #== pemptyResolutionScheduleHash)
        #&& psuccessorIsExactRaw
          prePc
          claimedSucc
          ( pencodeValueAndMintRaw
              defEncNative
              1
              resSched
              c.vmcReplayCursor
              c.vmcReplayAssetCursor
              c.vmcReplayValueHash
              resSched
              c.vmcOutputCursor
              c.vmcOutputAssetCursor
              c.vmcMintCursor
              rawAcc
          )

pstageOneBody ::
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PBool
pstageOneBody prePc claimedSucc defEncNative rawAcc c =
  psuccessorIsExactRaw
    prePc
    claimedSucc
    ( pencodeValueAndMintRaw
        defEncNative
        2
        c.vmcReplayScheduleHash
        c.vmcReplayCursor
        c.vmcReplayAssetCursor
        c.vmcReplayValueHash
        c.vmcReplayRemainingScheduleHash
        c.vmcOutputCursor
        c.vmcOutputAssetCursor
        c.vmcMintCursor
        rawAcc
    )

preplayFinishBody ::
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PBool
preplayFinishBody prePc claimedSucc defEncNative rawAcc c =
  c.vmcReplayAssetCursor #== 0
    #&& c.vmcReplayValueHash #== pnoRejHash
    #&& psuccessorIsExactRaw
      prePc
      claimedSucc
      ( pencodeValueAndMintRaw
          defEncNative
          3
          c.vmcReplayScheduleHash
          c.vmcReplayCursor
          c.vmcReplayAssetCursor
          c.vmcReplayValueHash
          c.vmcReplayRemainingScheduleHash
          c.vmcOutputCursor
          c.vmcOutputAssetCursor
          c.vmcMintCursor
          rawAcc
      )

preplayInputBody ::
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
preplayInputBody prePc claimedSucc defEncNative rawAcc c srcKind itemIdx key nextSched valBytes siblings =
  let nc = c.vmcNativeControl
      completeWith nextAccCbor =
        pencodeValueAndMintRaw
          defEncNative
          c.vmcStage
          c.vmcReplayScheduleHash
          (c.vmcReplayCursor + 1)
          0
          pnoRejHash
          nextSched
          c.vmcOutputCursor
          c.vmcOutputAssetCursor
          c.vmcMintCursor
          nextAccCbor
   in presolutionScheduleNodeHash # srcKind # itemIdx # key # nextSched #== c.vmcReplayRemainingScheduleHash
        #&& pverifyMembership
          # nc.nscResolvedInputCount
          # nc.nscResolvedItemPeaks
          # c.vmcReplayCursor
          # presolvedContextItemLeafHash srcKind c.vmcReplayCursor key valBytes
          # siblings
        #&& psuccessorIsExactRaw
          prePc
          claimedSucc
          ( pif
              (srcKind #== 1)
              (completeWith rawAcc)
              ( pmatch (pdecodeCommitment # valBytes) $ \desc ->
                  plet
                    ( pencodeValueAccumulatorV1
                        c.vmcValueAccumulator {vaLovelaceDelta = c.vmcValueAccumulator.vaLovelaceDelta + desc.lovelace}
                    )
                    $ \nextAccCbor ->
                      pif
                        (desc.assetCount #== 0)
                        (completeWith nextAccCbor)
                        ( pencodeValueAndMintRaw
                            defEncNative
                            c.vmcStage
                            c.vmcReplayScheduleHash
                            c.vmcReplayCursor
                            1
                            (pblake2b_256 # valBytes)
                            c.vmcReplayRemainingScheduleHash
                            c.vmcOutputCursor
                            c.vmcOutputAssetCursor
                            c.vmcMintCursor
                            nextAccCbor
                        )
              )
          )

preplayAssetSuccessor ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
preplayAssetSuccessor pre prePc claimedSucc defEncNative c nextSched assetCnt outcomeD =
  pconstr outcomeD $ \oTag oFs ->
    pcaseInt
      oTag
      [ -- 0: ValueAccumulatorUpdated(nextAccD)
        pnonEmpty oFs $ \nextAccD moreO ->
          pnoMore moreO $
            plet (pencodeValueAccumulatorData # nextAccD) $ \nextAccCbor ->
              plet (c.vmcReplayAssetCursor #== assetCnt) $ \done ->
                psuccessorIsExactRaw
                  prePc
                  claimedSucc
                  ( pencodeValueAndMintRaw
                      defEncNative
                      c.vmcStage
                      c.vmcReplayScheduleHash
                      (pif done (c.vmcReplayCursor + 1) c.vmcReplayCursor)
                      (pif done 0 (c.vmcReplayAssetCursor + 1))
                      (pif done pnoRejHash c.vmcReplayValueHash)
                      (pif done nextSched c.vmcReplayRemainingScheduleHash)
                      c.vmcOutputCursor
                      c.vmcOutputAssetCursor
                      c.vmcMintCursor
                      nextAccCbor
                  )
      , -- 1: ValueAccumulatorAssetLimitExceeded
        pnoMore oFs $
          prejectedSuccessorIsExact
            # pre
            # claimedSucc
            # pconstrOf
              reasonInputAssetAccumulationLimit
              [pconstant (I unsetReasonCoordinate), pforgetData (pdata (c.vmcReplayAssetCursor - 1))]
      , -- 2: ValueAccumulatorMutationInvalid
        pnoMore oFs (pconstant False)
      ]

preplayAssetBody ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
preplayAssetBody pre prePc claimedSucc defEncNative c srcKind itemIdx key nextSched descCbor assetIdx policyId assetName qty peaks sibs mutD =
  srcKind #== 0
    #&& presolutionScheduleNodeHash # srcKind # itemIdx # key # nextSched #== c.vmcReplayRemainingScheduleHash
    #&& pblake2b_256 # descCbor #== c.vmcReplayValueHash
    #&& assetIdx #== c.vmcReplayAssetCursor - 1
    #&& pmatch
      (pdecodeCommitment # descCbor)
      ( \desc ->
          pverifyAssetMembership desc assetIdx policyId assetName qty peaks sibs
            #&& pwithAssetMutation
              c.vmcValueAccumulator
              (policyId <> assetName)
              qty
              mutD
              ( prejectedSuccessorIsExact
                  # pre
                  # claimedSucc
                  # pconstrOf
                    reasonInputAssetAccumulationLimit
                    [pconstant (I unsetReasonCoordinate), pforgetData (pdata (c.vmcReplayAssetCursor - 1))]
              )
              (pconstant False)
              ( \nextAcc ->
                  plet (pencodeValueAccumulatorV1 nextAcc) $ \nextAccCbor ->
                    plet (c.vmcReplayAssetCursor #== desc.assetCount) $ \done ->
                      psuccessorIsExactRaw
                        prePc
                        claimedSucc
                        ( pencodeValueAndMintRaw
                            defEncNative
                            c.vmcStage
                            c.vmcReplayScheduleHash
                            (pif done (c.vmcReplayCursor + 1) c.vmcReplayCursor)
                            (pif done 0 (c.vmcReplayAssetCursor + 1))
                            (pif done pnoRejHash c.vmcReplayValueHash)
                            (pif done nextSched c.vmcReplayRemainingScheduleHash)
                            c.vmcOutputCursor
                            c.vmcOutputAssetCursor
                            c.vmcMintCursor
                            nextAccCbor
                        )
              )
      )

poutputFinishBody ::
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PBool
poutputFinishBody prePc claimedSucc defEncNative rawAcc c =
  c.vmcOutputAssetCursor #== 0
    #&& c.vmcReplayValueHash #== pnoRejHash
    #&& psuccessorIsExactRaw
      prePc
      claimedSucc
      ( pencodeValueAndMintRaw
          defEncNative
          4
          c.vmcReplayScheduleHash
          c.vmcReplayCursor
          c.vmcReplayAssetCursor
          c.vmcReplayValueHash
          c.vmcReplayRemainingScheduleHash
          c.vmcOutputCursor
          c.vmcOutputAssetCursor
          c.vmcMintCursor
          rawAcc
      )

poutputDescriptorBody ::
  Env ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
poutputDescriptorBody env pre prePc claimedSucc defEncNative c outIdx descCbor siblings =
  let nc = c.vmcNativeControl
   in outIdx #== c.vmcOutputCursor
        #&& pverifyMembership
          # nc.nscOutputCount
          # nc.nscOutputDescriptorPeaks
          # outIdx
          # poutputDescriptorLeafHash outIdx descCbor
          # siblings
        #&& pmatch
          (pdecodeCommitment # descCbor)
          ( \desc ->
              pif
                (pinvert (poutputMeetsMinAdaV1 # pconstant env.coinsPerUtxoByte # desc.totalLength # desc.lovelace))
                ( prejectedSuccessorIsExact
                    # pre
                    # claimedSucc
                    # pconstrOf reasonOutputBelowMinAda [pforgetData (pdata c.vmcOutputCursor)]
                )
                ( plet
                    ( pencodeValueAccumulatorV1
                        c.vmcValueAccumulator {vaLovelaceDelta = c.vmcValueAccumulator.vaLovelaceDelta - desc.lovelace}
                    )
                    $ \nextAccCbor ->
                      plet (desc.assetCount #== 0) $ \noAssets ->
                        psuccessorIsExactRaw
                          prePc
                          claimedSucc
                          ( pencodeValueAndMintRaw
                              defEncNative
                              c.vmcStage
                              c.vmcReplayScheduleHash
                              c.vmcReplayCursor
                              c.vmcReplayAssetCursor
                              (pif noAssets c.vmcReplayValueHash (pblake2b_256 # descCbor))
                              c.vmcReplayRemainingScheduleHash
                              (pif noAssets (c.vmcOutputCursor + 1) c.vmcOutputCursor)
                              (pif noAssets c.vmcOutputAssetCursor 1)
                              c.vmcMintCursor
                              nextAccCbor
                          )
                )
          )

poutputAssetSuccessor ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
poutputAssetSuccessor pre prePc claimedSucc defEncNative c assetCnt outcomeD =
  pconstr outcomeD $ \oTag oFs ->
    pcaseInt
      oTag
      [ -- 0: ValueAccumulatorUpdated(nextAccD)
        pnonEmpty oFs $ \nextAccD moreO ->
          pnoMore moreO $
            plet (pencodeValueAccumulatorData # nextAccD) $ \nextAccCbor ->
              plet (c.vmcOutputAssetCursor #== assetCnt) $ \done ->
                psuccessorIsExactRaw
                  prePc
                  claimedSucc
                  ( pencodeValueAndMintRaw
                      defEncNative
                      c.vmcStage
                      c.vmcReplayScheduleHash
                      c.vmcReplayCursor
                      c.vmcReplayAssetCursor
                      (pif done pnoRejHash c.vmcReplayValueHash)
                      c.vmcReplayRemainingScheduleHash
                      (pif done (c.vmcOutputCursor + 1) c.vmcOutputCursor)
                      (pif done 0 (c.vmcOutputAssetCursor + 1))
                      c.vmcMintCursor
                      nextAccCbor
                  )
      , -- 1: ValueAccumulatorAssetLimitExceeded
        pnoMore oFs $
          prejectedSuccessorIsExact
            # pre
            # claimedSucc
            # pconstrOf
              reasonOutputAssetAccumulationLimit
              [pforgetData (pdata c.vmcOutputCursor), pforgetData (pdata (c.vmcOutputAssetCursor - 1))]
      , -- 2: ValueAccumulatorMutationInvalid
        pnoMore oFs (pconstant False)
      ]

poutputAssetBody ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
poutputAssetBody pre prePc claimedSucc defEncNative c outIdx descCbor assetIdx policyId assetName qty peaks sibs mutD =
  outIdx #== c.vmcOutputCursor
    #&& assetIdx #== c.vmcOutputAssetCursor - 1
    #&& pblake2b_256 # descCbor #== c.vmcReplayValueHash
    #&& pmatch
      (pdecodeCommitment # descCbor)
      ( \desc ->
          pverifyAssetMembership desc assetIdx policyId assetName qty peaks sibs
            #&& pwithAssetMutation
              c.vmcValueAccumulator
              (policyId <> assetName)
              (0 - qty)
              mutD
              ( prejectedSuccessorIsExact
                  # pre
                  # claimedSucc
                  # pconstrOf
                    reasonOutputAssetAccumulationLimit
                    [pforgetData (pdata c.vmcOutputCursor), pforgetData (pdata (c.vmcOutputAssetCursor - 1))]
              )
              (pconstant False)
              ( \nextAcc ->
                  plet (pencodeValueAccumulatorV1 nextAcc) $ \nextAccCbor ->
                    plet (c.vmcOutputAssetCursor #== desc.assetCount) $ \done ->
                      psuccessorIsExactRaw
                        prePc
                        claimedSucc
                        ( pencodeValueAndMintRaw
                            defEncNative
                            c.vmcStage
                            c.vmcReplayScheduleHash
                            c.vmcReplayCursor
                            c.vmcReplayAssetCursor
                            (pif done pnoRejHash c.vmcReplayValueHash)
                            c.vmcReplayRemainingScheduleHash
                            (pif done (c.vmcOutputCursor + 1) c.vmcOutputCursor)
                            (pif done 0 (c.vmcOutputAssetCursor + 1))
                            c.vmcMintCursor
                            nextAccCbor
                        )
              )
      )

pmintFinishBody ::
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PBool
pmintFinishBody prePc claimedSucc defEncNative rawAcc c =
  psuccessorIsExactRaw
    prePc
    claimedSucc
    ( pencodeValueAndMintRaw
        defEncNative
        5
        c.vmcReplayScheduleHash
        c.vmcReplayCursor
        c.vmcReplayAssetCursor
        c.vmcReplayValueHash
        c.vmcReplayRemainingScheduleHash
        c.vmcOutputCursor
        c.vmcOutputAssetCursor
        c.vmcMintCursor
        rawAcc
    )

pmintAssetSuccessor ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PData ->
  Term s PBool
pmintAssetSuccessor pre prePc claimedSucc defEncNative c outcomeD =
  pconstr outcomeD $ \oTag oFs ->
    pcaseInt
      oTag
      [ -- 0: ValueAccumulatorUpdated(nextAccD)
        pnonEmpty oFs $ \nextAccD moreO ->
          pnoMore moreO $
            psuccessorIsExactRaw
              prePc
              claimedSucc
              ( pencodeValueAndMintRaw
                  defEncNative
                  c.vmcStage
                  c.vmcReplayScheduleHash
                  c.vmcReplayCursor
                  c.vmcReplayAssetCursor
                  c.vmcReplayValueHash
                  c.vmcReplayRemainingScheduleHash
                  c.vmcOutputCursor
                  c.vmcOutputAssetCursor
                  (c.vmcMintCursor + 1)
                  (pencodeValueAccumulatorData # nextAccD)
              )
      , -- 1: ValueAccumulatorAssetLimitExceeded
        pnoMore oFs $
          prejectedSuccessorIsExact
            # pre
            # claimedSucc
            # pconstrOf reasonMintAssetAccumulationLimit [pforgetData (pdata c.vmcMintCursor)]
      , -- 2: ValueAccumulatorMutationInvalid
        pnoMore oFs (pconstant False)
      ]

pmintAssetBody ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  ValueAndMintControl s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
pmintAssetBody pre prePc claimedSucc defEncNative c mintIdx policyId assetName qty sibs mutD =
  let nc = c.vmcNativeControl
   in mintIdx #== c.vmcMintCursor
        #&& plengthBS # policyId #== 28
        #&& plengthBS # assetName #<= 32
        #&& qty #/= 0
        #&& pverifyMembership
          # nc.nscMintCount
          # nc.nscMintPeaks
          # mintIdx
          # (pmintAssetLeafHash # policyId # assetName # qty)
          # sibs
        #&& pwithAssetMutation
          c.vmcValueAccumulator
          (policyId <> assetName)
          qty
          mutD
          ( prejectedSuccessorIsExact
              # pre
              # claimedSucc
              # pconstrOf reasonMintAssetAccumulationLimit [pforgetData (pdata c.vmcMintCursor)]
          )
          (pconstant False)
          ( \nextAcc ->
              psuccessorIsExactRaw
                prePc
                claimedSucc
                ( pencodeValueAndMintRaw
                    defEncNative
                    c.vmcStage
                    c.vmcReplayScheduleHash
                    c.vmcReplayCursor
                    c.vmcReplayAssetCursor
                    c.vmcReplayValueHash
                    c.vmcReplayRemainingScheduleHash
                    c.vmcOutputCursor
                    c.vmcOutputAssetCursor
                    (c.vmcMintCursor + 1)
                    (pencodeValueAccumulatorV1 nextAcc)
                )
          )

pstageFiveBody ::
  Term s PData ->
  Term s PData ->
  ValueAndMintControl s ->
  NativeTxBodyCompact s ->
  Term s PBool
pstageFiveBody pre claimedSucc c body =
  let nc = c.vmcNativeControl
      acc = c.vmcValueAccumulator
   in c.vmcReplayAssetCursor #== 0
        #&& c.vmcReplayValueHash #== pnoRejHash
        #&& c.vmcReplayRemainingScheduleHash #== pemptyResolutionScheduleHash
        #&& c.vmcOutputCursor #== nc.nscOutputCount
        #&& c.vmcOutputAssetCursor #== 0
        #&& c.vmcMintCursor #== nc.nscMintCount
        #&& pif
          ((acc.vaLovelaceDelta - body.fee) #/= 0 #|| acc.vaNonzeroAssetCount #/= 0)
          (prejectedSuccessorIsExact # pre # claimedSucc # pconstant (Constr reasonValueNotPreserved []))
          (pacceptedSuccessorIsExact # pre # claimedSucc)

-- Per-kind semantic verifiers (@value-and-mint.ak:747-1043@) ------------------

-- | @validation_machine/value_and_mint.verify_value_and_mint_begin_semantics_v1@.
pverifyValueAndMintBeginSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyValueAndMintBeginSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative rawAcc c ok ->
    ok #&& c.vmcStage #== 0 #&& pstageZeroBody prePc claimedSucc defEncNative rawAcc c

-- | @validation_machine/value_and_mint.verify_value_and_mint_replay_begin_semantics_v1@.
pverifyValueAndMintReplayBeginSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyValueAndMintReplayBeginSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative rawAcc c ok ->
    ok #&& c.vmcStage #== 1 #&& pstageOneBody prePc claimedSucc defEncNative rawAcc c

-- | @validation_machine/value_and_mint.verify_value_and_mint_replay_input_semantics_v1@.
pverifyValueAndMintReplayInputSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyValueAndMintReplayInputSemanticsV1 pre witness srcKind itemIdx key nextSched valBytes siblings =
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative rawAcc c ok ->
    ok
      #&& c.vmcStage #== 2
      #&& pinvert (c.vmcReplayRemainingScheduleHash #== pemptyResolutionScheduleHash)
      #&& c.vmcReplayAssetCursor #== 0
      #&& preplayInputBody prePc claimedSucc defEncNative rawAcc c srcKind itemIdx key nextSched valBytes siblings

-- | @validation_machine/value_and_mint.verify_value_and_mint_replay_asset_semantics_v1@.
pverifyValueAndMintReplayAssetSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
pverifyValueAndMintReplayAssetSemanticsV1 pre witness srcKind itemIdx key nextSched descCbor assetIdx policyId assetName qty peaks sibs mutD =
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative _ c ok ->
    ok
      #&& c.vmcStage #== 2
      #&& pinvert (c.vmcReplayRemainingScheduleHash #== pemptyResolutionScheduleHash)
      #&& 0 #< c.vmcReplayAssetCursor
      #&& preplayAssetBody pre prePc claimedSucc defEncNative c srcKind itemIdx key nextSched descCbor assetIdx policyId assetName qty peaks sibs mutD

-- | @validation_machine/value_and_mint.verify_value_and_mint_replay_finish_semantics_v1@.
pverifyValueAndMintReplayFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyValueAndMintReplayFinishSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative rawAcc c ok ->
    ok
      #&& c.vmcStage #== 2
      #&& c.vmcReplayRemainingScheduleHash #== pemptyResolutionScheduleHash
      #&& preplayFinishBody prePc claimedSucc defEncNative rawAcc c

-- | @validation_machine/value_and_mint.verify_value_and_mint_output_descriptor_semantics_v1@.
pverifyValueAndMintOutputDescriptorSemanticsV1 ::
  Env ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyValueAndMintOutputDescriptorSemanticsV1 env pre witness outIdx descCbor siblings =
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative _ c ok ->
    ok
      #&& c.vmcStage #== 3
      #&& c.vmcOutputCursor #< c.vmcNativeControl.nscOutputCount
      #&& c.vmcOutputAssetCursor #== 0
      #&& poutputDescriptorBody env pre prePc claimedSucc defEncNative c outIdx descCbor siblings

-- | @validation_machine/value_and_mint.verify_value_and_mint_output_asset_semantics_v1@.
pverifyValueAndMintOutputAssetSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
pverifyValueAndMintOutputAssetSemanticsV1 pre witness outIdx descCbor assetIdx policyId assetName qty peaks sibs mutD =
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative _ c ok ->
    ok
      #&& c.vmcStage #== 3
      #&& c.vmcOutputCursor #< c.vmcNativeControl.nscOutputCount
      #&& 0 #< c.vmcOutputAssetCursor
      #&& poutputAssetBody pre prePc claimedSucc defEncNative c outIdx descCbor assetIdx policyId assetName qty peaks sibs mutD

-- | @validation_machine/value_and_mint.verify_value_and_mint_output_finish_semantics_v1@.
pverifyValueAndMintOutputFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyValueAndMintOutputFinishSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative rawAcc c ok ->
    ok
      #&& c.vmcStage #== 3
      #&& c.vmcOutputCursor #== c.vmcNativeControl.nscOutputCount
      #&& poutputFinishBody prePc claimedSucc defEncNative rawAcc c

-- | @validation_machine/value_and_mint.verify_value_and_mint_mint_asset_semantics_v1@.
pverifyValueAndMintMintAssetSemanticsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
pverifyValueAndMintMintAssetSemanticsV1 pre witness mintIdx policyId assetName qty sibs mutD =
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative _ c ok ->
    ok
      #&& c.vmcStage #== 4
      #&& c.vmcMintCursor #< c.vmcNativeControl.nscMintCount
      #&& pmintAssetBody pre prePc claimedSucc defEncNative c mintIdx policyId assetName qty sibs mutD

-- | @validation_machine/value_and_mint.verify_value_and_mint_mint_finish_semantics_v1@.
pverifyValueAndMintMintFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyValueAndMintMintFinishSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative rawAcc c ok ->
    ok
      #&& c.vmcStage #== 4
      #&& c.vmcMintCursor #== c.vmcNativeControl.nscMintCount
      #&& pmintFinishBody prePc claimedSucc defEncNative rawAcc c

-- | @validation_machine/value_and_mint.verify_value_and_mint_finalize_semantics_v1@.
pverifyValueAndMintFinalizeSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyValueAndMintFinalizeSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  pwithVerifiedValueAndMint pre witness $ \body _ claimedSucc _ _ c ok ->
    ok #&& c.vmcStage #== 5 #&& pstageFiveBody pre claimedSucc c body

-- Yield-dispatched asset verifiers (@value-and-mint.ak:1188-1297@) ------------

-- | @validation_machine/value_and_mint.verify_value_and_mint_replay_asset_dispatch@.
pverifyValueAndMintReplayAssetDispatch ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PBool
pverifyValueAndMintReplayAssetDispatch pre witness srcKind itemIdx key nextSched claimD =
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative _ c ok ->
    pats [4, 5, 6] (pconstrFields claimD) $ \case
      [preAccD, outcomeD, descOptD] ->
        pconstr descOptD $ \dTag dFs ->
          pguard (dTag #== 0) $
            pnonEmpty dFs $ \d moreD ->
              pnoMore moreD $
                pats [0, 1, 4] (pconstrFields d) $ \case
                  [descCborD, assetIdxD, assetCntD] ->
                    ok
                      #&& c.vmcStage #== 2
                      #&& pinvert (c.vmcReplayRemainingScheduleHash #== pemptyResolutionScheduleHash)
                      #&& 0 #< c.vmcReplayAssetCursor
                      #&& pvalueAccumulatorMatches c.vmcValueAccumulator preAccD
                      #&& srcKind #== 0
                      #&& presolutionScheduleNodeHash # srcKind # itemIdx # key # nextSched #== c.vmcReplayRemainingScheduleHash
                      #&& pblake2b_256 # (pasByteStr # descCborD) #== c.vmcReplayValueHash
                      #&& pasInt # assetIdxD #== c.vmcReplayAssetCursor - 1
                      #&& preplayAssetSuccessor pre prePc claimedSucc defEncNative c nextSched (pasInt # assetCntD) outcomeD
                  _ -> perror
      _ -> perror

-- | @validation_machine/value_and_mint.verify_value_and_mint_output_asset_dispatch@.
pverifyValueAndMintOutputAssetDispatch ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
pverifyValueAndMintOutputAssetDispatch pre witness outIdx claimD =
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative _ c ok ->
    pats [4, 5, 6] (pconstrFields claimD) $ \case
      [preAccD, outcomeD, descOptD] ->
        pconstr descOptD $ \dTag dFs ->
          pguard (dTag #== 0) $
            pnonEmpty dFs $ \d moreD ->
              pnoMore moreD $
                pats [0, 1, 4] (pconstrFields d) $ \case
                  [descCborD, assetIdxD, assetCntD] ->
                    ok
                      #&& c.vmcStage #== 3
                      #&& c.vmcOutputCursor #< c.vmcNativeControl.nscOutputCount
                      #&& 0 #< c.vmcOutputAssetCursor
                      #&& pvalueAccumulatorMatches c.vmcValueAccumulator preAccD
                      #&& outIdx #== c.vmcOutputCursor
                      #&& pasInt # assetIdxD #== c.vmcOutputAssetCursor - 1
                      #&& pblake2b_256 # (pasByteStr # descCborD) #== c.vmcReplayValueHash
                      #&& poutputAssetSuccessor pre prePc claimedSucc defEncNative c (pasInt # assetCntD) outcomeD
                  _ -> perror
      _ -> perror

-- | @validation_machine/value_and_mint.verify_value_and_mint_mint_asset_dispatch@.
pverifyValueAndMintMintAssetDispatch ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PBool
pverifyValueAndMintMintAssetDispatch pre witness mintIdx siblings claimD =
  pwithVerifiedValueAndMint pre witness $ \_ prePc claimedSucc defEncNative _ c ok ->
    pfieldsN 7 (pconstrFields claimD) $ \case
      [policyD, nameD, qtyD, _, preAccD, outcomeD, descOptD] -> \_ ->
        let nc = c.vmcNativeControl
         in ok
              #&& c.vmcStage #== 4
              #&& c.vmcMintCursor #< nc.nscMintCount
              #&& pvalueAccumulatorMatches c.vmcValueAccumulator preAccD
              #&& pconstr
                descOptD
                (\dTag dFs -> pcaseInt dTag [pconstant False, pnoMore dFs (pconstant True)])
              #&& mintIdx #== c.vmcMintCursor
              #&& plet (pasByteStr # policyD) (\policyId ->
                    plet (pasByteStr # nameD) $ \assetName ->
                      plet (pasInt # qtyD) $ \qty ->
                        plengthBS # policyId #== 28
                          #&& plengthBS # assetName #<= 32
                          #&& qty #/= 0
                          #&& pverifyMembership
                            # nc.nscMintCount
                            # nc.nscMintPeaks
                            # mintIdx
                            # (pmintAssetLeafHash # policyId # assetName # qty)
                            # siblings
                          #&& pmintAssetSuccessor pre prePc claimedSucc defEncNative c outcomeD
                  )
      _ -> \_ -> error "pfieldsN 7 binds seven fields"

-- Aggregate & one-step verifiers (@value-and-mint.ak:651-678@, @one-step.ak:212-221@)

pisNoAux :: Term s PData -> Term s PBool
pisNoAux aux = pisBare auxNoAuxiliaryWitness # aux

-- | @validation_machine/value_and_mint.verify_value_and_mint@.
pverifyValueAndMint :: Env -> Term s (PData :--> PData :--> PData :--> PBool)
pverifyValueAndMint env = phoistAcyclic $ plam $ \pre witness auxiliary ->
  pwithVerifiedValueAndMint pre witness $ \body prePc claimedSucc defEncNative rawAcc c ok ->
    ok
      #&& pcaseInt
        c.vmcStage
        [ -- stage 0
          pisNoAux auxiliary #&& pstageZeroBody prePc claimedSucc defEncNative rawAcc c
        , -- stage 1
          pisNoAux auxiliary #&& pstageOneBody prePc claimedSucc defEncNative rawAcc c
        , -- stage 2
          pif
            (c.vmcReplayRemainingScheduleHash #== pemptyResolutionScheduleHash)
            (pisNoAux auxiliary #&& preplayFinishBody prePc claimedSucc defEncNative rawAcc c)
            ( pif
                (c.vmcReplayAssetCursor #== 0)
                ( pconstr auxiliary $ \aTag aFs ->
                    pguard (aTag #== pconstant auxResolvedInputReplayWitness) $
                      pfieldsN 7 aFs $ \case
                        [skD, iiD, keyD, nsD, valD, _, sibsD] -> \_ ->
                          preplayInputBody
                            prePc
                            claimedSucc
                            defEncNative
                            rawAcc
                            c
                            (pasInt # skD)
                            (pasInt # iiD)
                            (pasByteStr # keyD)
                            (pasByteStr # nsD)
                            (pasByteStr # valD)
                            (pasList # sibsD)
                        _ -> \_ -> error "pfieldsN 7 binds seven fields"
                )
                ( pconstr auxiliary $ \aTag aFs ->
                    pguard (aTag #== pconstant auxValueInputAssetWitness) $
                      pfieldsN 12 aFs $ \case
                        [skD, iiD, keyD, nsD, descD, aiD, polD, nmD, qtyD, pksD, sibsD, mutD] -> \_ ->
                          preplayAssetBody
                            pre
                            prePc
                            claimedSucc
                            defEncNative
                            c
                            (pasInt # skD)
                            (pasInt # iiD)
                            (pasByteStr # keyD)
                            (pasByteStr # nsD)
                            (pasByteStr # descD)
                            (pasInt # aiD)
                            (pasByteStr # polD)
                            (pasByteStr # nmD)
                            (pasInt # qtyD)
                            (pasList # pksD)
                            (pasList # sibsD)
                            mutD
                        _ -> \_ -> error "pfieldsN 12 binds twelve fields"
                )
            )
        , -- stage 3
          pif
            (c.vmcOutputCursor #== c.vmcNativeControl.nscOutputCount)
            (pisNoAux auxiliary #&& poutputFinishBody prePc claimedSucc defEncNative rawAcc c)
            ( pif
                (c.vmcOutputAssetCursor #== 0)
                ( pconstr auxiliary $ \aTag aFs ->
                    pguard (aTag #== pconstant auxValueOutputDescriptorWitness) $
                      pfieldsN 3 aFs $ \case
                        [oiD, descD, sibsD] -> \_ ->
                          poutputDescriptorBody env pre prePc claimedSucc defEncNative c (pasInt # oiD) (pasByteStr # descD) (pasList # sibsD)
                        _ -> \_ -> error "pfieldsN 3 binds three fields"
                )
                ( pconstr auxiliary $ \aTag aFs ->
                    pguard (aTag #== pconstant auxValueOutputAssetWitness) $
                      pfieldsN 9 aFs $ \case
                        [oiD, descD, aiD, polD, nmD, qtyD, pksD, sibsD, mutD] -> \_ ->
                          poutputAssetBody
                            pre
                            prePc
                            claimedSucc
                            defEncNative
                            c
                            (pasInt # oiD)
                            (pasByteStr # descD)
                            (pasInt # aiD)
                            (pasByteStr # polD)
                            (pasByteStr # nmD)
                            (pasInt # qtyD)
                            (pasList # pksD)
                            (pasList # sibsD)
                            mutD
                        _ -> \_ -> error "pfieldsN 9 binds nine fields"
                )
            )
        , -- stage 4
          pif
            (c.vmcMintCursor #== c.vmcNativeControl.nscMintCount)
            (pisNoAux auxiliary #&& pmintFinishBody prePc claimedSucc defEncNative rawAcc c)
            ( pconstr auxiliary $ \aTag aFs ->
                pguard (aTag #== pconstant auxValueMintAssetWitness) $
                  pfieldsN 6 aFs $ \case
                    [miD, polD, nmD, qtyD, sibsD, mutD] -> \_ ->
                      pmintAssetBody
                        pre
                        prePc
                        claimedSucc
                        defEncNative
                        c
                        (pasInt # miD)
                        (pasByteStr # polD)
                        (pasByteStr # nmD)
                        (pasInt # qtyD)
                        (pasList # sibsD)
                        mutD
                    _ -> \_ -> error "pfieldsN 6 binds six fields"
            )
        , -- stage 5
          pisNoAux auxiliary #&& pstageFiveBody pre claimedSucc c body
        ]

-- | @validation_machine/one_step.verify_value_and_mint_one_step_v1@.
pverifyValueAndMintOneStepV1 :: Env -> Term s (PData :--> PData :--> PBool)
pverifyValueAndMintOneStepV1 env = phoistAcyclic $ plam $ \pre evidence ->
  pfieldsN 2 (pconstrFields evidence) $ \case
    [transition, auxiliary] -> \_ ->
      pconstrTag (pats [7] (pconstrFields pre) (\case [p] -> p; _ -> perror)) #== pconstant phaseValueAndMint
        #&& pstructuralTransitionIsValid # pre # transition
        #&& pverifyValueAndMint env # pre # transition # auxiliary
    _ -> \_ -> error "pfieldsN 2 binds two fields"
