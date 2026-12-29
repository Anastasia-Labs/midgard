{- | Validation-machine Phase-A and resolution-schedule witness codecs
(K089-vm-witness, Part 1a of @validation-machine/witness.ak@):

* Input sets (@witness.ak:105-140, 719-805@): 'InputSetsControl',
  'pencodeInputSetsScanWitness', 'pinputSetsControlFromWitness',
  'pinputSetsControlIsBound';
* Signatures (@witness.ak:212-259, 806-942@): 'SignaturesControl',
  'pencodeSignaturesScanWitness', 'psignaturesControlFromWitness',
  'psignaturesControlIsBound';
* Phase-A native scripts (@witness.ak:141-211, 943-1335@):
  'PhaseANativeScriptsControl', 'pencodePhaseANativeScriptsScanWitness',
  'pphaseANativeControlFromWitness', 'pphaseANativeControlIsBound',
  'pphaseANativeControlIsBoundCarried', 'pphaseANativePayloadControlIsBound',
  'presetPhaseANativeControl';
* Phase-A script preconditions (@witness.ak:260-303, 1336-1429@):
  'PhaseAScriptPreconditionsControl', 'pencodePhaseAScriptPreconditionsWitness',
  'pphaseAScriptPreconditionsControlFromWitness',
  'pphaseAScriptPreconditionsControlIsBound';
* Resolution schedule & initial resolve-inputs (@witness.ak:304-378, 459-487@):
  'emptyResolutionScheduleHash', 'pemptyResolutionScheduleHash',
  'presolutionScheduleNodeHash', 'ptransactionResolutionScheduleHash',
  'pencodeResolveInputsInitialWitness'.

Optimization notes:
* Consecutive integer fields are serialised in batches via @serialiseData@ on a
  @Data@ list (stripping the @9f..ff@ wrapper), and
  'pencodePhaseANativeScriptsScanWitness' serialises its 17-item prefix and
  2-item suffix directly as @Data@ lists in 3 @serialiseData@ calls instead of
  21 separate calls.
* 'psignaturesControlIsBound' and 'pphaseAScriptPreconditionsControlIsBound'
  already validate all encoder guards as @Bool@ conjuncts before the final
  witness equality check, so they call unchecked re-encoders to avoid repeating
  frontier and range checks.
* 'ptransactionResolutionScheduleHash' sorts unboxed Plutarch SOP schedule items
  with a stable insertion sort (preserving spend-before-reference order on equal
  keys) without boxing intermediate items to @Data@.
-}
module Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  -- * Shared integer batch serialiser
  pserInt,
  pserInts,

  -- * Input sets (@witness.ak:105-140, 719-805@)
  InputSetsControl (..),
  pencodeInputSetsScanWitness,
  pinputSetsControlFromWitness,
  pinputSetsControlFromData,
  pinputSetsControlToData,
  pinputSetsControlIsBound,

  -- * Signatures (@witness.ak:212-259, 806-942@)
  SignaturesControl (..),
  pencodeSignaturesScanWitness,
  psignaturesControlFromWitness,
  psignaturesControlFromData,
  psignaturesControlToData,
  psignaturesControlIsBound,

  -- * Phase-A native scripts (@witness.ak:141-211, 943-1335@)
  PhaseANativeScriptsControl (..),
  pencodePhaseANativeScriptsScanWitness,
  pphaseANativeControlFromWitness,
  pphaseANativeControlFromData,
  pphaseANativeControlToData,
  pphaseANativeControlIsBound,
  pphaseANativeControlIsBoundCarried,
  pphaseANativeContinuationIsBound,
  pphaseANativePayloadControlIsBound,
  presetPhaseANativeControl,
  presetPhaseANativeControlData,

  -- * Phase-A script preconditions (@witness.ak:260-303, 1336-1429@)
  PhaseAScriptPreconditionsControl (..),
  pencodePhaseAScriptPreconditionsWitness,
  pphaseAScriptPreconditionsControlFromWitness,
  pphaseAScriptPreconditionsControlFromData,
  pphaseAScriptPreconditionsControlToData,
  pphaseAScriptPreconditionsControlIsBound,

  -- * Resolution schedule & initial resolve-inputs (@witness.ak:304-378, 459-487@)
  resolutionScheduleDomain,
  emptyResolutionScheduleHash,
  pemptyResolutionScheduleHash,
  presolutionScheduleNodeHash,
  ptransactionResolutionScheduleHash,
  pencodeResolveInputsInitialWitness,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.FaultProof.ValidationMachine.Shared (pdefiniteBytes)
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxAggregateFieldPreimageBytes,
  maxTxSizeDerivedCollectionItemCount,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  NativeScriptsControl (..),
  pdecodeFrontierPeaks,
  pencodeNativeScriptsControlV1,
  pnativeScriptsControlFromWitness,
  pnativeScriptsControlIsWellFormed,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashValidationContext,
 )
import Midgard.Lib.Cbor.Deserialise (pdecode)
import Midgard.Lib.Data (
  pats,
  pcaseList,
  pconsByte,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeScript.Scan (maxNativeScriptDepth, maxNativeScriptNodes)
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
 )
import Midgard.Lib.NativeTx.Compact.Source (ptxProofCommitmentV1)
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Midgard.Lib.ValidationMerkle (
  pencodeFrontier,
  pfrontierCommitment,
  pfrontierIsWellFormed,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins

-- Shared helpers --------------------------------------------------------------

-- | Serialise one integer as Plutus Data CBOR.
pserInt :: Term s (PInteger :--> PByteString)
pserInt = phoistAcyclic $ plam $ \n -> pserialiseData # pforgetData (pdata n)

-- | Serialise a non-empty batch (>= 2) of integers as concatenated CBOR ints.
pserInts :: [Term s PInteger] -> Term s PByteString
pserInts xs =
  plet (pserialiseData # (plistData # foldr (\x acc -> pconsBuiltin # pforgetData (pdata x) # acc) (pcon PNil) xs)) $ \raw ->
    psliceBS # 1 # (plengthBS # raw - 2) # raw

pworkWitnessOf :: Term s PData -> Term s PByteString
pworkWitnessOf w = pats [0] (pconstrFields w) $ \case
  [wwD] -> pasByteStr # wwD
  _ -> perror

pcheckTxAndCtx ::
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
pcheckTxAndCtx pre compact ws lengths ctx =
  pats [3, 4, 5] (pconstrFields pre) $ \case
    [preTxCommD, preCtxHashD, preSrcKindD] ->
      ptxProofCommitmentV1 (pconstrTag preSrcKindD) compact ws lengths #== pasByteStr # preTxCommD
        #&& phashValidationContext ctx #== pasByteStr # preCtxHashD
    _ -> perror

-- 1. Input sets (@witness.ak:105-140, 719-805@) -------------------------------

data InputSetsControl s = InputSetsControl
  { iscCompactCbor :: Term s PByteString
  , iscWitnessSetCompactCbor :: Term s PByteString
  , iscFieldPreimageLengthsCbor :: Term s PByteString
  , iscContextCbor :: Term s PByteString
  , iscSpendCount :: Term s PInteger
  , iscReferenceCount :: Term s PInteger
  , iscSpendSeen :: Term s PInteger
  , iscReferenceSeen :: Term s PInteger
  , iscLastKey :: Term s PByteString
  , iscLastField :: Term s PInteger
  , iscLastItem :: Term s PInteger
  , iscCachedOtherHead :: Term s PByteString
  , iscResolutionScheduleHash :: Term s PByteString
  }

-- | @validation_machine/witness.encode_input_sets_scan_witness@.
pencodeInputSetsScanWitness ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
pencodeInputSetsScanWitness compact ws lengths ctx spendCntTerm refCntTerm spendSeenTerm refSeenTerm lastKey lastField lastItem cachedHead resSchedTerm =
  plet spendCntTerm $ \spendCnt ->
    plet refCntTerm $ \refCnt ->
      plet spendSeenTerm $ \spendSeen ->
        plet refSeenTerm $ \refSeen ->
          plet resSchedTerm $ \resSched ->
            pguard
              ( (-1) #<= spendCnt
                  #&& (-1) #<= refCnt
                  #&& 0 #<= spendSeen
                  #&& 0 #<= refSeen
                  #&& plengthBS # resSched #== 32
              )
              $ plet pdefiniteBytes
              $ \db ->
                ( (pconstant "\x8d" <> db # compact <> db # ws)
                    <> (db # lengths <> db # ctx)
                )
                  <> ( (pserInts [spendCnt, refCnt, spendSeen, refSeen] <> db # lastKey)
                         <> (pserInts [lastField, lastItem] <> db # cachedHead <> pconstant "\x58\x20" <> resSched)
                     )

pinputSetsControlFromItems ::
  Bool ->
  Term s (PBuiltinList PData) ->
  (InputSetsControl s -> Term s r) ->
  Term s r
pinputSetsControlFromItems checkEnd items k =
  pfieldsN 13 items $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12] -> \more ->
      let unpack =
            plet pasByteStr $ \unB ->
              plet pasInt $ \unI ->
                plet (unB # f0) $ \compact ->
                  plet (unB # f1) $ \ws ->
                    plet (unB # f2) $ \lengths ->
                      plet (unB # f3) $ \ctx ->
                        plet (unI # f4) $ \spendCnt ->
                          plet (unI # f5) $ \refCnt ->
                            plet (unI # f6) $ \spendSeen ->
                              plet (unI # f7) $ \refSeen ->
                                plet (unB # f8) $ \lastKey ->
                                  plet (unI # f9) $ \lastField ->
                                    plet (unI # f10) $ \lastItem ->
                                      plet (unB # f11) $ \cachedHead ->
                                        plet (unB # f12) $ \resSched ->
                                          k
                                            InputSetsControl
                                              { iscCompactCbor = compact
                                              , iscWitnessSetCompactCbor = ws
                                              , iscFieldPreimageLengthsCbor = lengths
                                              , iscContextCbor = ctx
                                              , iscSpendCount = spendCnt
                                              , iscReferenceCount = refCnt
                                              , iscSpendSeen = spendSeen
                                              , iscReferenceSeen = refSeen
                                              , iscLastKey = lastKey
                                              , iscLastField = lastField
                                              , iscLastItem = lastItem
                                              , iscCachedOtherHead = cachedHead
                                              , iscResolutionScheduleHash = resSched
                                              }
       in if checkEnd then pnoMore more unpack else unpack
    _ -> \_ -> error "pfieldsN 13 binds thirteen fields"

-- | @validation_machine/witness.input_sets_control_from_witness@.
pinputSetsControlFromWitness ::
  Term s PByteString ->
  (InputSetsControl s -> Term s r) ->
  Term s r
pinputSetsControlFromWitness witnessCborTerm k =
  plet witnessCborTerm $ \witnessCbor ->
    plet (pdecode # (plengthBS # witnessCbor) # witnessCbor) $ \decoded ->
      pinputSetsControlFromItems True (pasList # decoded) k

pinputSetsControlFromData :: Term s PData -> (InputSetsControl s -> Term s r) -> Term s r
pinputSetsControlFromData d = pinputSetsControlFromItems False (pconstrFields d)

pinputSetsControlToData :: InputSetsControl s -> Term s PData
pinputSetsControlToData c =
  pconstrOf
    0
    [ pforgetData (pdata c.iscCompactCbor)
    , pforgetData (pdata c.iscWitnessSetCompactCbor)
    , pforgetData (pdata c.iscFieldPreimageLengthsCbor)
    , pforgetData (pdata c.iscContextCbor)
    , pforgetData (pdata c.iscSpendCount)
    , pforgetData (pdata c.iscReferenceCount)
    , pforgetData (pdata c.iscSpendSeen)
    , pforgetData (pdata c.iscReferenceSeen)
    , pforgetData (pdata c.iscLastKey)
    , pforgetData (pdata c.iscLastField)
    , pforgetData (pdata c.iscLastItem)
    , pforgetData (pdata c.iscCachedOtherHead)
    , pforgetData (pdata c.iscResolutionScheduleHash)
    ]

-- | Check a scan count/seen pair against whether its committed field is empty.
pcountSeenValid :: Term s PBool -> Term s PInteger -> Term s PInteger -> Term s PBool
pcountSeenValid isEmpty count seen =
  pif
    isEmpty
    (count #== 0 #&& seen #== 0)
    (pif (count #== (-1)) (seen #== 0) (0 #< count #&& seen #<= count))

-- | @validation_machine/witness.input_sets_control_is_bound@.
pinputSetsControlIsBound ::
  Term s PData ->
  Term s PData ->
  InputSetsControl s ->
  TxCompactView s ->
  Term s PBool
pinputSetsControlIsBound pre witness c view =
  pcheckTxAndCtx pre c.iscCompactCbor c.iscWitnessSetCompactCbor c.iscFieldPreimageLengthsCbor c.iscContextCbor
    #&& c.iscSpendCount #<= pconstant maxTxSizeDerivedCollectionItemCount
    #&& c.iscReferenceCount #<= pconstant maxTxSizeDerivedCollectionItemCount
    #&& pcountSeenValid (view.body.spendInputsHash #== pconstant emptyFieldCommitment) c.iscSpendCount c.iscSpendSeen
    #&& pcountSeenValid (view.body.referenceInputsHash #== pconstant emptyFieldCommitment) c.iscReferenceCount c.iscReferenceSeen
    #&& (0 #< (c.iscSpendSeen + c.iscReferenceSeen) #|| c.iscResolutionScheduleHash #== pemptyResolutionScheduleHash)
    #&& ( pworkWitnessOf witness
            #== pencodeInputSetsScanWitness
              c.iscCompactCbor
              c.iscWitnessSetCompactCbor
              c.iscFieldPreimageLengthsCbor
              c.iscContextCbor
              c.iscSpendCount
              c.iscReferenceCount
              c.iscSpendSeen
              c.iscReferenceSeen
              c.iscLastKey
              c.iscLastField
              c.iscLastItem
              c.iscCachedOtherHead
              c.iscResolutionScheduleHash
        )

-- 2. Signatures (@witness.ak:212-259, 806-942@) -------------------------------

data SignaturesControl s = SignaturesControl
  { scCompactCbor :: Term s PByteString
  , scWitnessSetCompactCbor :: Term s PByteString
  , scFieldPreimageLengthsCbor :: Term s PByteString
  , scContextCbor :: Term s PByteString
  , scResolutionScheduleHash :: Term s PByteString
  , scStage :: Term s PInteger
  , scAddressCount :: Term s PInteger
  , scRequiredCount :: Term s PInteger
  , scAddressSeen :: Term s PInteger
  , scRequiredSeen :: Term s PInteger
  , scPreviousSignerHash :: Term s PByteString
  , scSignerCount :: Term s PInteger
  , scSignerPeaks :: Term s (PBuiltinList PData)
  , scFirstInvalidWitnessIndex :: Term s PInteger
  }

pencodeSignaturesScanWitnessUnchecked ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString
pencodeSignaturesScanWitnessUnchecked compact ws lengths ctx resSched stage addrCnt reqCnt addrSeen reqSeen prevSigner sigCnt sigPeaks firstInv =
  plet pdefiniteBytes $ \db ->
    ( (pconstant "\x8e" <> db # compact <> db # ws)
        <> (db # lengths <> db # ctx <> pconstant "\x58\x20" <> resSched)
    )
      <> ( (pserInts [stage, addrCnt, reqCnt, addrSeen, reqSeen] <> db # prevSigner)
             <> (pserInt # sigCnt <> pencodeFrontier # sigPeaks <> pserInt # firstInv)
         )

-- | @validation_machine/witness.encode_signatures_scan_witness@.
pencodeSignaturesScanWitness ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString
pencodeSignaturesScanWitness compact ws lengths ctx resSchedTerm stageTerm addrCntTerm reqCntTerm addrSeenTerm reqSeenTerm prevSignerTerm sigCntTerm sigPeaksTerm firstInvTerm =
  plet resSchedTerm $ \resSched ->
    plet stageTerm $ \stage ->
      plet addrCntTerm $ \addrCnt ->
        plet reqCntTerm $ \reqCnt ->
          plet addrSeenTerm $ \addrSeen ->
            plet reqSeenTerm $ \reqSeen ->
              plet prevSignerTerm $ \prevSigner ->
                plet sigCntTerm $ \sigCnt ->
                  plet sigPeaksTerm $ \sigPeaks ->
                    plet firstInvTerm $ \firstInv ->
                      pguard
                        ( plengthBS # resSched #== 32
                            #&& 0 #<= stage
                            #&& stage #<= 2
                            #&& (-1) #<= addrCnt
                            #&& (-1) #<= reqCnt
                            #&& 0 #<= addrSeen
                            #&& 0 #<= reqSeen
                            #&& plet (plengthBS # prevSigner) (\l -> l #== 0 #|| l #== 28)
                            #&& 0 #<= sigCnt
                            #&& pfrontierIsWellFormed # sigCnt # sigPeaks
                            #&& (-1) #<= firstInv
                        )
                        $ pencodeSignaturesScanWitnessUnchecked
                          compact
                          ws
                          lengths
                          ctx
                          resSched
                          stage
                          addrCnt
                          reqCnt
                          addrSeen
                          reqSeen
                          prevSigner
                          sigCnt
                          sigPeaks
                          firstInv

psignaturesControlFromItems ::
  Bool ->
  Term s (PBuiltinList PData) ->
  (SignaturesControl s -> Term s r) ->
  Term s r
psignaturesControlFromItems decodePeaks items k =
  pfieldsN 14 items $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13] -> \more ->
      let unpack =
            plet pasByteStr $ \unB ->
              plet pasInt $ \unI ->
                plet (unB # f0) $ \compact ->
                  plet (unB # f1) $ \ws ->
                    plet (unB # f2) $ \lengths ->
                      plet (unB # f3) $ \ctx ->
                        plet (unB # f4) $ \resSched ->
                          plet (unI # f5) $ \stage ->
                            plet (unI # f6) $ \addrCnt ->
                              plet (unI # f7) $ \reqCnt ->
                                plet (unI # f8) $ \addrSeen ->
                                  plet (unI # f9) $ \reqSeen ->
                                    plet (unB # f10) $ \prevSigner ->
                                      plet (unI # f11) $ \sigCnt ->
                                        plet ((if decodePeaks then pdecodeFrontierPeaks else pasList) # f12) $ \sigPeaks ->
                                          plet (unI # f13) $ \firstInv ->
                                            k
                                              SignaturesControl
                                                { scCompactCbor = compact
                                                , scWitnessSetCompactCbor = ws
                                                , scFieldPreimageLengthsCbor = lengths
                                                , scContextCbor = ctx
                                                , scResolutionScheduleHash = resSched
                                                , scStage = stage
                                                , scAddressCount = addrCnt
                                                , scRequiredCount = reqCnt
                                                , scAddressSeen = addrSeen
                                                , scRequiredSeen = reqSeen
                                                , scPreviousSignerHash = prevSigner
                                                , scSignerCount = sigCnt
                                                , scSignerPeaks = sigPeaks
                                                , scFirstInvalidWitnessIndex = firstInv
                                                }
       in if decodePeaks then pnoMore more unpack else unpack
    _ -> \_ -> error "pfieldsN 14 binds fourteen fields"

-- | @validation_machine/witness.signatures_control_from_witness@.
psignaturesControlFromWitness ::
  Term s PByteString ->
  (SignaturesControl s -> Term s r) ->
  Term s r
psignaturesControlFromWitness witnessCborTerm k =
  plet witnessCborTerm $ \witnessCbor ->
    plet (pdecode # (plengthBS # witnessCbor) # witnessCbor) $ \decoded ->
      psignaturesControlFromItems True (pasList # decoded) k

psignaturesControlFromData :: Term s PData -> (SignaturesControl s -> Term s r) -> Term s r
psignaturesControlFromData d = psignaturesControlFromItems False (pconstrFields d)

psignaturesControlToData :: SignaturesControl s -> Term s PData
psignaturesControlToData c =
  pconstrOf
    0
    [ pforgetData (pdata c.scCompactCbor)
    , pforgetData (pdata c.scWitnessSetCompactCbor)
    , pforgetData (pdata c.scFieldPreimageLengthsCbor)
    , pforgetData (pdata c.scContextCbor)
    , pforgetData (pdata c.scResolutionScheduleHash)
    , pforgetData (pdata c.scStage)
    , pforgetData (pdata c.scAddressCount)
    , pforgetData (pdata c.scRequiredCount)
    , pforgetData (pdata c.scAddressSeen)
    , pforgetData (pdata c.scRequiredSeen)
    , pforgetData (pdata c.scPreviousSignerHash)
    , pforgetData (pdata c.scSignerCount)
    , plistData # c.scSignerPeaks
    , pforgetData (pdata c.scFirstInvalidWitnessIndex)
    ]

-- | @validation_machine/witness.signatures_control_is_bound@.
psignaturesControlIsBound ::
  Term s PData ->
  Term s PData ->
  SignaturesControl s ->
  TxCompactView s ->
  NativeTxWitnessSetCompact s ->
  Term s PBool
psignaturesControlIsBound pre witness c view wsCompact =
  pcheckTxAndCtx pre c.scCompactCbor c.scWitnessSetCompactCbor c.scFieldPreimageLengthsCbor c.scContextCbor
    #&& plengthBS # c.scResolutionScheduleHash #== 32
    #&& 0 #<= c.scStage
    #&& c.scStage #<= 2
    #&& (-1) #<= c.scAddressCount
    #&& c.scAddressCount #<= pconstant maxTxSizeDerivedCollectionItemCount
    #&& (-1) #<= c.scRequiredCount
    #&& c.scRequiredCount #<= pconstant maxTxSizeDerivedCollectionItemCount
    #&& 0 #<= c.scAddressSeen
    #&& 0 #<= c.scRequiredSeen
    #&& pcountSeenValid (wsCompact.addrTxWitsHash #== pconstant emptyFieldCommitment) c.scAddressCount c.scAddressSeen
    #&& pcountSeenValid (view.body.requiredSignersHash #== pconstant emptyFieldCommitment) c.scRequiredCount c.scRequiredSeen
    #&& 0 #<= c.scSignerCount
    #&& c.scSignerCount #<= c.scAddressSeen
    #&& pfrontierIsWellFormed # c.scSignerCount # c.scSignerPeaks
    #&& (-1) #<= c.scFirstInvalidWitnessIndex
    #&& (0 #< c.scAddressSeen #|| c.scFirstInvalidWitnessIndex #== (-1))
    #&& pif
      (c.scStage #== 0)
      ( c.scRequiredSeen #== 0
          #&& pif
            (c.scAddressSeen #== 0)
            (c.scPreviousSignerHash #== pconstant "" #&& c.scSignerCount #== 0)
            (plengthBS # c.scPreviousSignerHash #== 28 #&& 0 #< c.scSignerCount)
      )
      ( 0 #<= c.scAddressCount
          #&& c.scAddressSeen #== c.scAddressCount
          #&& c.scPreviousSignerHash #== pconstant ""
          #&& pif (c.scStage #== 2) (0 #<= c.scRequiredCount #&& c.scRequiredSeen #== c.scRequiredCount) (pconstant True)
      )
    #&& ( pworkWitnessOf witness
            #== pencodeSignaturesScanWitnessUnchecked
              c.scCompactCbor
              c.scWitnessSetCompactCbor
              c.scFieldPreimageLengthsCbor
              c.scContextCbor
              c.scResolutionScheduleHash
              c.scStage
              c.scAddressCount
              c.scRequiredCount
              c.scAddressSeen
              c.scRequiredSeen
              c.scPreviousSignerHash
              c.scSignerCount
              c.scSignerPeaks
              c.scFirstInvalidWitnessIndex
        )

-- 3. Phase-A native scripts (@witness.ak:141-211, 943-1335@) ------------------

data PhaseANativeScriptsControl s = PhaseANativeScriptsControl
  { pnscCompactCbor :: Term s PByteString
  , pnscWitnessSetCompactCbor :: Term s PByteString
  , pnscFieldPreimageLengthsCbor :: Term s PByteString
  , pnscContextCbor :: Term s PByteString
  , pnscResolutionScheduleHash :: Term s PByteString
  , pnscStage :: Term s PInteger
  , pnscScriptCount :: Term s PInteger
  , pnscScriptSeen :: Term s PInteger
  , pnscContainsNonNativeScript :: Term s PInteger
  , pnscItemLength :: Term s PInteger
  , pnscItemCommitment :: Term s PByteString
  , pnscCursor :: Term s PInteger
  , pnscStackRoot :: Term s PByteString
  , pnscStackDepth :: Term s PInteger
  , pnscNodeCount :: Term s PInteger
  , pnscResult :: Term s PInteger
  , pnscSignerCount :: Term s PInteger
  , pnscSignerPeaks :: Term s (PBuiltinList PData)
  , pnscContinuationCbor :: Term s PByteString
  , pnscPurposeKind :: Term s PInteger
  , pnscPurposeIndex :: Term s PInteger
  }

pencodePhaseANativeScriptsScanWitnessUnchecked ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString
pencodePhaseANativeScriptsScanWitnessUnchecked
  compact
  ws
  lengths
  ctx
  resSched
  stage
  scriptCnt
  scriptSeen
  containsNonNat
  itemLen
  itemComm
  cursor
  stackRoot
  stackDepth
  nodeCnt
  res
  sigCnt
  sigPeaks
  contCbor
  purpKind
  purpIdx =
    let cons = pconsBuiltin
        prefixList =
          foldr
            (\d acc -> cons # d # acc)
            (pcon PNil)
            [ pforgetData (pdata compact)
            , pforgetData (pdata ws)
            , pforgetData (pdata lengths)
            , pforgetData (pdata ctx)
            , pforgetData (pdata resSched)
            , pforgetData (pdata stage)
            , pforgetData (pdata scriptCnt)
            , pforgetData (pdata scriptSeen)
            , pforgetData (pdata containsNonNat)
            , pforgetData (pdata itemLen)
            , pforgetData (pdata itemComm)
            , pforgetData (pdata cursor)
            , pforgetData (pdata stackRoot)
            , pforgetData (pdata stackDepth)
            , pforgetData (pdata nodeCnt)
            , pforgetData (pdata res)
            , pforgetData (pdata sigCnt)
            ]
        suffixList =
          cons # pforgetData (pdata purpKind) # (cons # pforgetData (pdata purpIdx) # pcon PNil)
     in plet (pserialiseData # (plistData # prefixList)) $ \prefixRaw ->
          plet (pserialiseData # (plistData # suffixList)) $ \suffixRaw ->
            (psliceBS # 0 # (plengthBS # prefixRaw - 1) # prefixRaw)
              <> (pconstant "\x82" <> pencodeFrontier # sigPeaks <> (pserialiseData # pforgetData (pdata contCbor)))
              <> (psliceBS # 1 # (plengthBS # suffixRaw - 1) # suffixRaw)

{- | @validation_machine/witness.encode_phase_a_native_scripts_scan_witness@.
Uses indefinite array @9f .. ff@ and Plutus Data @serialiseData@ for every byte
string (matching @witness.ak:180-210@ verbatim, including >64B chunked strings).
-}
pencodePhaseANativeScriptsScanWitness ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString
pencodePhaseANativeScriptsScanWitness
  compact
  ws
  lengths
  ctx
  resSchedTerm
  stageTerm
  scriptCntTerm
  scriptSeenTerm
  containsNonNatTerm
  itemLenTerm
  itemCommTerm
  cursorTerm
  stackRootTerm
  stackDepthTerm
  nodeCntTerm
  resTerm
  sigCntTerm
  sigPeaks
  contCbor
  purpKind
  purpIdx =
    plet resSchedTerm $ \resSched ->
      plet stageTerm $ \stage ->
        plet scriptCntTerm $ \scriptCnt ->
          plet scriptSeenTerm $ \scriptSeen ->
            plet containsNonNatTerm $ \containsNonNat ->
              plet itemLenTerm $ \itemLen ->
                plet itemCommTerm $ \itemComm ->
                  plet cursorTerm $ \cursor ->
                    plet stackRootTerm $ \stackRoot ->
                      plet stackDepthTerm $ \stackDepth ->
                        plet nodeCntTerm $ \nodeCnt ->
                          plet resTerm $ \res ->
                            plet sigCntTerm $ \sigCnt ->
                              pguard
                                ( plengthBS # resSched #== 32
                                    #&& 0 #<= stage
                                    #&& stage #<= 8
                                    #&& (-1) #<= scriptCnt
                                    #&& 0 #<= scriptSeen
                                    #&& (containsNonNat #== 0 #|| containsNonNat #== 1)
                                    #&& 0 #<= itemLen
                                    #&& plet (plengthBS # itemComm) (\l -> l #== 0 #|| l #== 32)
                                    #&& 0 #<= cursor
                                    #&& plet (plengthBS # stackRoot) (\l -> l #== 0 #|| l #== 32)
                                    #&& 0 #<= stackDepth
                                    #&& 0 #<= nodeCnt
                                    #&& (-1) #<= res
                                    #&& res #<= 1
                                    #&& 0 #<= sigCnt
                                )
                                $ pencodePhaseANativeScriptsScanWitnessUnchecked
                                  compact
                                  ws
                                  lengths
                                  ctx
                                  resSched
                                  stage
                                  scriptCnt
                                  scriptSeen
                                  containsNonNat
                                  itemLen
                                  itemComm
                                  cursor
                                  stackRoot
                                  stackDepth
                                  nodeCnt
                                  res
                                  sigCnt
                                  sigPeaks
                                  contCbor
                                  purpKind
                                  purpIdx

-- | @validation_machine/witness.phase_a_native_control_from_witness@.
pphaseANativeControlFromWitness ::
  Term s PByteString ->
  (PhaseANativeScriptsControl s -> Term s r) ->
  Term s r
pphaseANativeControlFromWitness witnessCborTerm k =
  plet witnessCborTerm $ \witnessCbor ->
    plet (pdecode # (plengthBS # witnessCbor) # witnessCbor) $ \decoded ->
      pfieldsN 20 (pasList # decoded) $ \case
        [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19] -> \more ->
          pnoMore more $
            pfieldsN 2 (pasList # f17) $ \case
              [sigPeaksD, contCborD] -> \moreInner ->
                pnoMore moreInner $
                  plet pasByteStr $ \unB ->
                    plet pasInt $ \unI ->
                      plet (unB # f0) $ \compact ->
                        plet (unB # f1) $ \ws ->
                          plet (unB # f2) $ \lengths ->
                            plet (unB # f3) $ \ctx ->
                              plet (unB # f4) $ \resSched ->
                                plet (unI # f5) $ \stage ->
                                  plet (unI # f6) $ \scriptCnt ->
                                    plet (unI # f7) $ \scriptSeen ->
                                      plet (unI # f8) $ \containsNonNat ->
                                        plet (unI # f9) $ \itemLen ->
                                          plet (unB # f10) $ \itemComm ->
                                            plet (unI # f11) $ \cursor ->
                                              plet (unB # f12) $ \stackRoot ->
                                                plet (unI # f13) $ \stackDepth ->
                                                  plet (unI # f14) $ \nodeCnt ->
                                                    plet (unI # f15) $ \res ->
                                                      plet (unI # f16) $ \sigCnt ->
                                                        plet (pdecodeFrontierPeaks # sigPeaksD) $ \sigPeaks ->
                                                          plet (unB # contCborD) $ \contCbor ->
                                                            plet (unI # f18) $ \purpKind ->
                                                              plet (unI # f19) $ \purpIdx ->
                                                                k
                                                                  PhaseANativeScriptsControl
                                                                    { pnscCompactCbor = compact
                                                                    , pnscWitnessSetCompactCbor = ws
                                                                    , pnscFieldPreimageLengthsCbor = lengths
                                                                    , pnscContextCbor = ctx
                                                                    , pnscResolutionScheduleHash = resSched
                                                                    , pnscStage = stage
                                                                    , pnscScriptCount = scriptCnt
                                                                    , pnscScriptSeen = scriptSeen
                                                                    , pnscContainsNonNativeScript = containsNonNat
                                                                    , pnscItemLength = itemLen
                                                                    , pnscItemCommitment = itemComm
                                                                    , pnscCursor = cursor
                                                                    , pnscStackRoot = stackRoot
                                                                    , pnscStackDepth = stackDepth
                                                                    , pnscNodeCount = nodeCnt
                                                                    , pnscResult = res
                                                                    , pnscSignerCount = sigCnt
                                                                    , pnscSignerPeaks = sigPeaks
                                                                    , pnscContinuationCbor = contCbor
                                                                    , pnscPurposeKind = purpKind
                                                                    , pnscPurposeIndex = purpIdx
                                                                    }
              _ -> \_ -> error "pfieldsN 2 binds two fields"
        _ -> \_ -> error "pfieldsN 20 binds twenty fields"

pphaseANativeControlFromData :: Term s PData -> (PhaseANativeScriptsControl s -> Term s r) -> Term s r
pphaseANativeControlFromData d k =
  pfieldsN 21 (pconstrFields d) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20] -> \_ ->
      plet pasByteStr $ \unB ->
        plet pasInt $ \unI ->
          plet (unB # f0) $ \compact ->
            plet (unB # f1) $ \ws ->
              plet (unB # f2) $ \lengths ->
                plet (unB # f3) $ \ctx ->
                  plet (unB # f4) $ \resSched ->
                    plet (unI # f5) $ \stage ->
                      plet (unI # f6) $ \scriptCnt ->
                        plet (unI # f7) $ \scriptSeen ->
                          plet (unI # f8) $ \containsNonNat ->
                            plet (unI # f9) $ \itemLen ->
                              plet (unB # f10) $ \itemComm ->
                                plet (unI # f11) $ \cursor ->
                                  plet (unB # f12) $ \stackRoot ->
                                    plet (unI # f13) $ \stackDepth ->
                                      plet (unI # f14) $ \nodeCnt ->
                                        plet (unI # f15) $ \res ->
                                          plet (unI # f16) $ \sigCnt ->
                                            plet (pasList # f17) $ \sigPeaks ->
                                              plet (unB # f18) $ \contCbor ->
                                                plet (unI # f19) $ \purpKind ->
                                                  plet (unI # f20) $ \purpIdx ->
                                                    k
                                                      PhaseANativeScriptsControl
                                                        { pnscCompactCbor = compact
                                                        , pnscWitnessSetCompactCbor = ws
                                                        , pnscFieldPreimageLengthsCbor = lengths
                                                        , pnscContextCbor = ctx
                                                        , pnscResolutionScheduleHash = resSched
                                                        , pnscStage = stage
                                                        , pnscScriptCount = scriptCnt
                                                        , pnscScriptSeen = scriptSeen
                                                        , pnscContainsNonNativeScript = containsNonNat
                                                        , pnscItemLength = itemLen
                                                        , pnscItemCommitment = itemComm
                                                        , pnscCursor = cursor
                                                        , pnscStackRoot = stackRoot
                                                        , pnscStackDepth = stackDepth
                                                        , pnscNodeCount = nodeCnt
                                                        , pnscResult = res
                                                        , pnscSignerCount = sigCnt
                                                        , pnscSignerPeaks = sigPeaks
                                                        , pnscContinuationCbor = contCbor
                                                        , pnscPurposeKind = purpKind
                                                        , pnscPurposeIndex = purpIdx
                                                        }
    _ -> \_ -> error "pfieldsN 21 binds twenty-one fields"

pphaseANativeControlToData :: PhaseANativeScriptsControl s -> Term s PData
pphaseANativeControlToData c =
  pconstrOf
    0
    [ pforgetData (pdata c.pnscCompactCbor)
    , pforgetData (pdata c.pnscWitnessSetCompactCbor)
    , pforgetData (pdata c.pnscFieldPreimageLengthsCbor)
    , pforgetData (pdata c.pnscContextCbor)
    , pforgetData (pdata c.pnscResolutionScheduleHash)
    , pforgetData (pdata c.pnscStage)
    , pforgetData (pdata c.pnscScriptCount)
    , pforgetData (pdata c.pnscScriptSeen)
    , pforgetData (pdata c.pnscContainsNonNativeScript)
    , pforgetData (pdata c.pnscItemLength)
    , pforgetData (pdata c.pnscItemCommitment)
    , pforgetData (pdata c.pnscCursor)
    , pforgetData (pdata c.pnscStackRoot)
    , pforgetData (pdata c.pnscStackDepth)
    , pforgetData (pdata c.pnscNodeCount)
    , pforgetData (pdata c.pnscResult)
    , pforgetData (pdata c.pnscSignerCount)
    , plistData # c.pnscSignerPeaks
    , pforgetData (pdata c.pnscContinuationCbor)
    , pforgetData (pdata c.pnscPurposeKind)
    , pforgetData (pdata c.pnscPurposeIndex)
    ]

-- | Shared body for 'pphaseANativeControlIsBound' and 'pphaseANativeControlIsBoundCarried'.
pphaseANativeControlBoundCore ::
  Bool ->
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  NativeTxWitnessSetCompact s ->
  Term s PBool
pphaseANativeControlBoundCore validateContinuation pre witness c wsCompact =
  plet (pinvert (c.pnscContinuationCbor #== pconstant "")) $ \isLate ->
    pcheckTxAndCtx pre c.pnscCompactCbor c.pnscWitnessSetCompactCbor c.pnscFieldPreimageLengthsCbor c.pnscContextCbor
      #&& plengthBS # c.pnscResolutionScheduleHash #== 32
      #&& 0 #<= c.pnscStage
      #&& c.pnscStage #<= 8
      #&& (-1) #<= c.pnscScriptCount
      #&& c.pnscScriptCount #<= pconstant maxTxSizeDerivedCollectionItemCount
      #&& 0 #<= c.pnscScriptSeen
      #&& pif
        isLate
        ( let late =
                0 #< c.pnscStage
                  #&& c.pnscScriptCount #== 1
                  #&& c.pnscScriptSeen #== 0
                  #&& c.pnscContainsNonNativeScript #== 0
           in if validateContinuation
                then pnativeScriptsControlFromWitness c.pnscContinuationCbor $ \natCtrl ->
                  late #&& pphaseANativeContinuationIsBound c natCtrl
                else late
        )
        (pcountSeenValid (wsCompact.scriptTxWitsHash #== pconstant emptyFieldCommitment) c.pnscScriptCount c.pnscScriptSeen)
      #&& (c.pnscContainsNonNativeScript #== 0 #|| c.pnscContainsNonNativeScript #== 1)
      #&& 0 #<= c.pnscSignerCount
      #&& c.pnscSignerCount #<= pconstant maxTxSizeDerivedCollectionItemCount
      #&& pfrontierIsWellFormed # c.pnscSignerCount # c.pnscSignerPeaks
      #&& 0 #<= c.pnscItemLength
      #&& c.pnscItemLength #<= pconstant maxAggregateFieldPreimageBytes
      #&& 0 #<= c.pnscCursor
      #&& c.pnscCursor #<= c.pnscItemLength
      #&& 0 #<= c.pnscStackDepth
      #&& c.pnscStackDepth #<= pconstant maxNativeScriptDepth
      #&& 0 #<= c.pnscNodeCount
      #&& c.pnscNodeCount #<= pconstant maxNativeScriptNodes
      #&& (-1) #<= c.pnscResult
      #&& c.pnscResult #<= 1
      #&& pif
        (c.pnscStage #== 0)
        ( c.pnscItemLength #== 0
            #&& c.pnscItemCommitment #== pconstant ""
            #&& c.pnscCursor #== 0
            #&& c.pnscStackRoot #== pconstant ""
            #&& c.pnscStackDepth #== 0
            #&& c.pnscNodeCount #== 0
            #&& c.pnscResult #== (-1)
        )
        ( 0 #< c.pnscScriptCount
            #&& c.pnscScriptSeen #< c.pnscScriptCount
            #&& 0 #< c.pnscItemLength
            #&& plengthBS # c.pnscItemCommitment #== 32
            #&& pif
              (c.pnscStackRoot #== pconstant "")
              (c.pnscStackDepth #== 0)
              (plengthBS # c.pnscStackRoot #== 32 #&& 0 #< c.pnscStackDepth)
            #&& pif (c.pnscStage #== 2) (0 #<= c.pnscResult) (c.pnscResult #== (-1))
        )
      #&& ( pworkWitnessOf witness
              #== pencodePhaseANativeScriptsScanWitnessUnchecked
                c.pnscCompactCbor
                c.pnscWitnessSetCompactCbor
                c.pnscFieldPreimageLengthsCbor
                c.pnscContextCbor
                c.pnscResolutionScheduleHash
                c.pnscStage
                c.pnscScriptCount
                c.pnscScriptSeen
                c.pnscContainsNonNativeScript
                c.pnscItemLength
                c.pnscItemCommitment
                c.pnscCursor
                c.pnscStackRoot
                c.pnscStackDepth
                c.pnscNodeCount
                c.pnscResult
                c.pnscSignerCount
                c.pnscSignerPeaks
                c.pnscContinuationCbor
                c.pnscPurposeKind
                c.pnscPurposeIndex
          )

-- | Check the inner continuation, leaving the decoded control available
-- to the advance step for its canonical successor.
pphaseANativeContinuationIsBound :: PhaseANativeScriptsControl s -> NativeScriptsControl s -> Term s PBool
pphaseANativeContinuationIsBound c natCtrl =
  c.pnscResolutionScheduleHash #== pblake2b_256 # c.pnscContinuationCbor
    #&& pnativeScriptsControlIsWellFormed natCtrl
    #&& c.pnscContinuationCbor #== pencodeNativeScriptsControlV1 natCtrl
    #&& natCtrl.nscCompactCbor #== c.pnscCompactCbor
    #&& natCtrl.nscWitnessSetCompactCbor #== c.pnscWitnessSetCompactCbor
    #&& natCtrl.nscFieldPreimageLengthsCbor #== c.pnscFieldPreimageLengthsCbor
    #&& natCtrl.nscContextCbor #== c.pnscContextCbor
    #&& natCtrl.nscExecutionCursor #< natCtrl.nscExecutionCount
    #&& natCtrl.nscSignerCount #== c.pnscSignerCount
    #&& natCtrl.nscSignerFrontierCommitment #== pfrontierCommitment # c.pnscSignerCount # c.pnscSignerPeaks

-- | @validation_machine/witness.phase_a_native_control_is_bound@.
pphaseANativeControlIsBound ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  NativeTxWitnessSetCompact s ->
  Term s PBool
pphaseANativeControlIsBound = pphaseANativeControlBoundCore True

-- | @validation_machine/witness.phase_a_native_control_is_bound_carried@.
pphaseANativeControlIsBoundCarried ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  NativeTxWitnessSetCompact s ->
  Term s PBool
pphaseANativeControlIsBoundCarried = pphaseANativeControlBoundCore False

-- | @validation_machine/witness.phase_a_native_payload_control_is_bound@.
pphaseANativePayloadControlIsBound ::
  Term s PData ->
  Term s PData ->
  PhaseANativeScriptsControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
pphaseANativePayloadControlIsBound pre witness c minStage maxStage =
  plet (pinvert (c.pnscContinuationCbor #== pconstant "")) $ \isLate ->
    pcheckTxAndCtx pre c.pnscCompactCbor c.pnscWitnessSetCompactCbor c.pnscFieldPreimageLengthsCbor c.pnscContextCbor
      #&& plengthBS # c.pnscResolutionScheduleHash #== 32
      #&& minStage #<= c.pnscStage
      #&& c.pnscStage #<= maxStage
      #&& 0 #< c.pnscScriptCount
      #&& c.pnscScriptCount #<= pconstant maxTxSizeDerivedCollectionItemCount
      #&& 0 #<= c.pnscScriptSeen
      #&& c.pnscScriptSeen #< c.pnscScriptCount
      #&& pif
        isLate
        ( 0 #< c.pnscStage
            #&& c.pnscScriptCount #== 1
            #&& c.pnscScriptSeen #== 0
            #&& c.pnscContainsNonNativeScript #== 0
        )
        (pconstant True)
      #&& (c.pnscContainsNonNativeScript #== 0 #|| c.pnscContainsNonNativeScript #== 1)
      #&& 0 #<= c.pnscSignerCount
      #&& c.pnscSignerCount #<= pconstant maxTxSizeDerivedCollectionItemCount
      #&& pfrontierIsWellFormed # c.pnscSignerCount # c.pnscSignerPeaks
      #&& 0 #< c.pnscItemLength
      #&& plengthBS # c.pnscItemCommitment #== 32
      #&& c.pnscItemLength #<= pconstant maxAggregateFieldPreimageBytes
      #&& 0 #<= c.pnscCursor
      #&& c.pnscCursor #<= c.pnscItemLength
      #&& 0 #<= c.pnscStackDepth
      #&& c.pnscStackDepth #<= pconstant maxNativeScriptDepth
      #&& 0 #<= c.pnscNodeCount
      #&& c.pnscNodeCount #<= pconstant maxNativeScriptNodes
      #&& c.pnscResult #== (-1)
      #&& pif
        (c.pnscStackRoot #== pconstant "")
        (c.pnscStackDepth #== 0)
        (plengthBS # c.pnscStackRoot #== 32 #&& 0 #< c.pnscStackDepth)
      -- Keep stage in 0..8 checked through the encoder in case minStage/maxStage exceed 0..8.
      #&& ( pworkWitnessOf witness
              #== pguard
                (0 #<= c.pnscStage #&& c.pnscStage #<= 8)
                ( pencodePhaseANativeScriptsScanWitnessUnchecked
                    c.pnscCompactCbor
                    c.pnscWitnessSetCompactCbor
                    c.pnscFieldPreimageLengthsCbor
                    c.pnscContextCbor
                    c.pnscResolutionScheduleHash
                    c.pnscStage
                    c.pnscScriptCount
                    c.pnscScriptSeen
                    c.pnscContainsNonNativeScript
                    c.pnscItemLength
                    c.pnscItemCommitment
                    c.pnscCursor
                    c.pnscStackRoot
                    c.pnscStackDepth
                    c.pnscNodeCount
                    c.pnscResult
                    c.pnscSignerCount
                    c.pnscSignerPeaks
                    c.pnscContinuationCbor
                    c.pnscPurposeKind
                    c.pnscPurposeIndex
                )
          )

-- | @validation_machine/witness.reset_phase_a_native_control@.
presetPhaseANativeControl ::
  PhaseANativeScriptsControl s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  PhaseANativeScriptsControl s
presetPhaseANativeControl c scriptCnt scriptSeen containsNonNat =
  c
    { pnscStage = 0
    , pnscScriptCount = scriptCnt
    , pnscScriptSeen = scriptSeen
    , pnscContainsNonNativeScript = containsNonNat
    , pnscItemLength = 0
    , pnscItemCommitment = pconstant ""
    , pnscCursor = 0
    , pnscStackRoot = pconstant ""
    , pnscStackDepth = 0
    , pnscNodeCount = 0
    , pnscResult = -1
    }

-- | Data-level @reset_phase_a_native_control@ without unboxing preserved fields.
presetPhaseANativeControlData ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData)
presetPhaseANativeControlData = phoistAcyclic $ plam $ \ctrlD scriptCntD scriptSeenD containsNonNatD ->
  pfieldsN 21 (pconstrFields ctrlD) $ \case
    [f0, f1, f2, f3, f4, _, _, _, _, _, _, _, _, _, _, _, f16, f17, f18, f19, f20] -> \_ ->
      plet (pconstant (I 0)) $ \zeroD ->
        plet (pconstant (B "")) $ \emptyD ->
          pconstrOf
            0
            [ f0
            , f1
            , f2
            , f3
            , f4
            , zeroD
            , scriptCntD
            , scriptSeenD
            , containsNonNatD
            , zeroD
            , emptyD
            , zeroD
            , emptyD
            , zeroD
            , zeroD
            , pconstant (I (-1))
            , f16
            , f17
            , f18
            , f19
            , f20
            ]
    _ -> \_ -> error "pfieldsN 21 binds twenty-one fields"

-- 4. Phase-A script preconditions (@witness.ak:260-303, 1336-1429@) -----------

data PhaseAScriptPreconditionsControl s = PhaseAScriptPreconditionsControl
  { pspcCompactCbor :: Term s PByteString
  , pspcWitnessSetCompactCbor :: Term s PByteString
  , pspcFieldPreimageLengthsCbor :: Term s PByteString
  , pspcContextCbor :: Term s PByteString
  , pspcResolutionScheduleHash :: Term s PByteString
  , pspcSignerCount :: Term s PInteger
  , pspcSignerFrontierCommitment :: Term s PByteString
  , pspcContainsNonNativeScript :: Term s PInteger
  , pspcObserverCount :: Term s PInteger
  , pspcObserverSeen :: Term s PInteger
  , pspcPreviousObserver :: Term s PByteString
  }

pencodePhaseAScriptPreconditionsWitnessUnchecked ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PBool ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString
pencodePhaseAScriptPreconditionsWitnessUnchecked compact ws lengths ctx resSched sigCnt sigComm hasNonNat obsCnt obsSeen prevObs =
  plet pdefiniteBytes $ \db ->
    ( (pconstant "\x8b" <> db # compact <> db # ws)
        <> (db # lengths <> db # ctx <> pconstant "\x58\x20" <> resSched)
    )
      <> ( (pserInt # sigCnt <> pconstant "\x58\x20" <> sigComm)
             <> (pif hasNonNat (pconstant "\x01") (pconstant "\x00") <> db # prevObs <> pserInts [obsCnt, obsSeen])
         )

{- | @validation_machine/witness.encode_phase_a_script_preconditions_witness@.
Note wire order: @previous_observer@ is encoded before @observer_count@ and
@observer_seen@ (matching @witness.ak:299-301@).
-}
pencodePhaseAScriptPreconditionsWitness ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PBool ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString
pencodePhaseAScriptPreconditionsWitness compact ws lengths ctx resSchedTerm sigCntTerm sigCommTerm hasNonNat obsCntTerm obsSeenTerm prevObsTerm =
  plet resSchedTerm $ \resSched ->
    plet sigCntTerm $ \sigCnt ->
      plet sigCommTerm $ \sigComm ->
        plet obsCntTerm $ \obsCnt ->
          plet obsSeenTerm $ \obsSeen ->
            plet prevObsTerm $ \prevObs ->
              pguard
                ( plengthBS # resSched #== 32
                    #&& 0 #<= sigCnt
                    #&& plengthBS # sigComm #== 32
                    #&& 0 #<= obsCnt
                    #&& 0 #<= obsSeen
                    #&& plet (plengthBS # prevObs) (\l -> l #== 0 #|| l #== 28)
                )
                $ pencodePhaseAScriptPreconditionsWitnessUnchecked
                  compact
                  ws
                  lengths
                  ctx
                  resSched
                  sigCnt
                  sigComm
                  hasNonNat
                  obsCnt
                  obsSeen
                  prevObs

-- | @validation_machine/witness.phase_a_script_preconditions_control_from_witness@.
pphaseAScriptPreconditionsControlFromWitness ::
  Term s PByteString ->
  (PhaseAScriptPreconditionsControl s -> Term s r) ->
  Term s r
pphaseAScriptPreconditionsControlFromWitness witnessCborTerm k =
  plet witnessCborTerm $ \witnessCbor ->
    plet (pdecode # (plengthBS # witnessCbor) # witnessCbor) $ \decoded ->
      pfieldsN 11 (pasList # decoded) $ \case
        [f0, f1, f2, f3, f4, f5, f6, f7, prevObsD, obsCntD, obsSeenD] -> \more ->
          pnoMore more $
            plet pasByteStr $ \unB ->
              plet pasInt $ \unI ->
                plet (unB # f0) $ \compact ->
                  plet (unB # f1) $ \ws ->
                    plet (unB # f2) $ \lengths ->
                      plet (unB # f3) $ \ctx ->
                        plet (unB # f4) $ \resSched ->
                          plet (unI # f5) $ \sigCnt ->
                            plet (unB # f6) $ \sigComm ->
                              plet (unI # f7) $ \containsNonNat ->
                                plet (unI # obsCntD) $ \obsCnt ->
                                  plet (unI # obsSeenD) $ \obsSeen ->
                                    plet (unB # prevObsD) $ \prevObs ->
                                      k
                                        PhaseAScriptPreconditionsControl
                                          { pspcCompactCbor = compact
                                          , pspcWitnessSetCompactCbor = ws
                                          , pspcFieldPreimageLengthsCbor = lengths
                                          , pspcContextCbor = ctx
                                          , pspcResolutionScheduleHash = resSched
                                          , pspcSignerCount = sigCnt
                                          , pspcSignerFrontierCommitment = sigComm
                                          , pspcContainsNonNativeScript = containsNonNat
                                          , pspcObserverCount = obsCnt
                                          , pspcObserverSeen = obsSeen
                                          , pspcPreviousObserver = prevObs
                                          }
        _ -> \_ -> error "pfieldsN 11 binds eleven fields"

pphaseAScriptPreconditionsControlFromData ::
  Term s PData ->
  (PhaseAScriptPreconditionsControl s -> Term s r) ->
  Term s r
pphaseAScriptPreconditionsControlFromData d k =
  pfieldsN 11 (pconstrFields d) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, obsCntD, obsSeenD, prevObsD] -> \_ ->
      plet pasByteStr $ \unB ->
        plet pasInt $ \unI ->
          plet (unB # f0) $ \compact ->
            plet (unB # f1) $ \ws ->
              plet (unB # f2) $ \lengths ->
                plet (unB # f3) $ \ctx ->
                  plet (unB # f4) $ \resSched ->
                    plet (unI # f5) $ \sigCnt ->
                      plet (unB # f6) $ \sigComm ->
                        plet (unI # f7) $ \containsNonNat ->
                          plet (unI # obsCntD) $ \obsCnt ->
                            plet (unI # obsSeenD) $ \obsSeen ->
                              plet (unB # prevObsD) $ \prevObs ->
                                k
                                  PhaseAScriptPreconditionsControl
                                    { pspcCompactCbor = compact
                                    , pspcWitnessSetCompactCbor = ws
                                    , pspcFieldPreimageLengthsCbor = lengths
                                    , pspcContextCbor = ctx
                                    , pspcResolutionScheduleHash = resSched
                                    , pspcSignerCount = sigCnt
                                    , pspcSignerFrontierCommitment = sigComm
                                    , pspcContainsNonNativeScript = containsNonNat
                                    , pspcObserverCount = obsCnt
                                    , pspcObserverSeen = obsSeen
                                    , pspcPreviousObserver = prevObs
                                    }
    _ -> \_ -> error "pfieldsN 11 binds eleven fields"

pphaseAScriptPreconditionsControlToData :: PhaseAScriptPreconditionsControl s -> Term s PData
pphaseAScriptPreconditionsControlToData c =
  pconstrOf
    0
    [ pforgetData (pdata c.pspcCompactCbor)
    , pforgetData (pdata c.pspcWitnessSetCompactCbor)
    , pforgetData (pdata c.pspcFieldPreimageLengthsCbor)
    , pforgetData (pdata c.pspcContextCbor)
    , pforgetData (pdata c.pspcResolutionScheduleHash)
    , pforgetData (pdata c.pspcSignerCount)
    , pforgetData (pdata c.pspcSignerFrontierCommitment)
    , pforgetData (pdata c.pspcContainsNonNativeScript)
    , pforgetData (pdata c.pspcObserverCount)
    , pforgetData (pdata c.pspcObserverSeen)
    , pforgetData (pdata c.pspcPreviousObserver)
    ]

-- | @validation_machine/witness.phase_a_script_preconditions_control_is_bound@.
pphaseAScriptPreconditionsControlIsBound ::
  Term s PData ->
  Term s PData ->
  PhaseAScriptPreconditionsControl s ->
  Term s PByteString ->
  Term s PBool
pphaseAScriptPreconditionsControlIsBound pre witness c observerCommitment =
  pcheckTxAndCtx pre c.pspcCompactCbor c.pspcWitnessSetCompactCbor c.pspcFieldPreimageLengthsCbor c.pspcContextCbor
    #&& plengthBS # c.pspcResolutionScheduleHash #== 32
    #&& 0 #<= c.pspcSignerCount
    #&& plengthBS # c.pspcSignerFrontierCommitment #== 32
    #&& (c.pspcContainsNonNativeScript #== 0 #|| c.pspcContainsNonNativeScript #== 1)
    #&& 0 #<= c.pspcObserverCount
    #&& c.pspcObserverCount #<= pconstant maxTxSizeDerivedCollectionItemCount
    #&& 0 #<= c.pspcObserverSeen
    #&& pif
      (observerCommitment #== pconstant emptyFieldCommitment)
      ( c.pspcObserverCount #== 0
          #&& c.pspcObserverSeen #== 0
          #&& c.pspcPreviousObserver #== pconstant ""
      )
      ( pif
          (c.pspcObserverCount #== 0)
          (c.pspcObserverSeen #== 0 #&& c.pspcPreviousObserver #== pconstant "")
          ( 0 #< c.pspcObserverCount
              #&& c.pspcObserverSeen #<= c.pspcObserverCount
              #&& pif
                (c.pspcObserverSeen #== 0)
                (c.pspcPreviousObserver #== pconstant "")
                (plengthBS # c.pspcPreviousObserver #== 28)
          )
      )
    #&& ( pworkWitnessOf witness
            #== pencodePhaseAScriptPreconditionsWitnessUnchecked
              c.pspcCompactCbor
              c.pspcWitnessSetCompactCbor
              c.pspcFieldPreimageLengthsCbor
              c.pspcContextCbor
              c.pspcResolutionScheduleHash
              c.pspcSignerCount
              c.pspcSignerFrontierCommitment
              (c.pspcContainsNonNativeScript #== 1)
              c.pspcObserverCount
              c.pspcObserverSeen
              c.pspcPreviousObserver
        )

-- 5. Resolution schedule & initial resolve-inputs (@witness.ak:304-378, 459-487@)

resolutionScheduleDomain :: ByteString
resolutionScheduleDomain = "MidgardInputResolutionScheduleV1"

-- | @validation_machine/witness.empty_resolution_schedule_hash@.
emptyResolutionScheduleHash :: ByteString
emptyResolutionScheduleHash =
  Builtins.fromBuiltin (Builtins.blake2b_256 (Builtins.toBuiltin resolutionScheduleDomain))

pemptyResolutionScheduleHash :: Term s PByteString
pemptyResolutionScheduleHash = pconstant emptyResolutionScheduleHash

-- | @validation_machine/witness.resolution_schedule_node_hash@.
presolutionScheduleNodeHash ::
  Term s (PInteger :--> PInteger :--> PByteString :--> PByteString :--> PByteString)
presolutionScheduleNodeHash = phoistAcyclic $ plam $ \sourceKind itemIdx key nextHash ->
  pguard ((sourceKind #== 0 #|| sourceKind #== 1) #&& plengthBS # nextHash #== 32) $
    pblake2b_256
      # ( pconstant resolutionScheduleDomain
            <> pconsByte # sourceKind # (pserInt # itemIdx <> pdefiniteBytes # key <> nextHash)
        )

-- | Unboxed Plutarch SOP list for stable sorting in 'ptransactionResolutionScheduleHash'.
data PScheduledList (s :: S)
  = PSchedNil
  | PSchedCons (Term s PInteger) (Term s PInteger) (Term s PByteString) (Term s PScheduledList)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PScheduledList instance PlutusType PScheduledList

-- | @validation_machine/witness.transaction_resolution_schedule_hash@.
ptransactionResolutionScheduleHash ::
  Term s (PBuiltinList PData :--> PBuiltinList PData :--> PByteString)
ptransactionResolutionScheduleHash = phoistAcyclic $ plam $ \spendInputs refInputs ->
  let insert = pfix $ \self -> plam $ \sk idx key sorted ->
        pmatch sorted $ \case
          PSchedNil -> pcon (PSchedCons sk idx key (pcon PSchedNil))
          PSchedCons hSk hIdx hKey tl ->
            pif
              (key #<= hKey)
              (pcon (PSchedCons sk idx key sorted))
              (pcon (PSchedCons hSk hIdx hKey (self # sk # idx # key # tl)))
      collect = pfix $ \self -> plam $ \srcKind idx xs acc ->
        pcaseList xs acc $ \inputD rest ->
          pfieldsN 2 (pconstrFields inputD) $ \case
            [txIdD, outIdxD] -> \_ ->
              plet (pencodeMidgardTxInput (pasByteStr # txIdD) (pasInt # outIdxD)) $ \key ->
                self # srcKind # (idx + 1) # rest # (insert # srcKind # idx # key # acc)
            _ -> \_ -> error "pfieldsN 2 binds two fields"
      foldHash = pfix $ \self -> plam $ \xs ->
        pmatch xs $ \case
          PSchedNil -> pemptyResolutionScheduleHash
          PSchedCons srcKind itemIdx key tl ->
            pblake2b_256
              # ( pconstant resolutionScheduleDomain
                    <> pconsByte # srcKind # (pserInt # itemIdx <> pconstant "\x58\x26" <> key <> (self # tl))
                )
   in foldHash # (collect # 1 # 0 # refInputs # (collect # 0 # 0 # spendInputs # pcon PSchedNil))

-- | @validation_machine/witness.encode_resolve_inputs_initial_witness@.
pencodeResolveInputsInitialWitness ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
pencodeResolveInputsInitialWitness compact ws lengths ctx cursorTerm remSchedTerm sigCntTerm sigCommTerm resSchedTerm =
  plet cursorTerm $ \cursor ->
    plet remSchedTerm $ \remSched ->
      plet sigCntTerm $ \sigCnt ->
        plet sigCommTerm $ \sigComm ->
          plet resSchedTerm $ \resSched ->
            pguard
              ( 0 #<= cursor
                  #&& plengthBS # remSched #== 32
                  #&& 0 #<= sigCnt
                  #&& plengthBS # sigComm #== 32
                  #&& plengthBS # resSched #== 32
              )
              $ plet pdefiniteBytes
              $ \db ->
                ( (pconstant "\x8a" <> db # compact <> db # ws)
                    <> (db # lengths <> db # ctx)
                )
                  <> ( (pserInt # cursor <> pconstant "\x58\x20" <> remSched)
                         <> (pserInt # sigCnt <> pconstant "\x58\x20" <> sigComm)
                         <> (pconstant "\x41\x00\x58\x20" <> resSched)
                     )
