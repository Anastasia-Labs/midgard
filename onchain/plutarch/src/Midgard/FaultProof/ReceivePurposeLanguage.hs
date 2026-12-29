{-# LANGUAGE DuplicateRecordFields #-}

{- | Receive-purpose-language fault-proof family (P034): ports
@onchain/aiken/lib/midgard/fraud-proofs/receive-purpose-language/{entry,lookup,terminal}.ak@
and all three validators under
@onchain/aiken/validators/fraud-proofs/receive-purpose-language/@:

* @family_entry.main@: hands @BoundIndexV1@ unchanged to the shared receive
  route (@Observe@), or routes a leaf recording
  @ReceivePurposePlutusV3Forbidden@ at a non-receive / negative coordinate
  directly to @terminal@ (@Contradict@).
* @lookup.main@: resolves an out-of-range receive ordinal (@Resolve@), decides
  an absent or non-PlutusV3 source by MPF lookup alone (@Lookup@), or opens
  the shared claimed field-8 pointer scan for a PlutusV3 source (@LookupScan@).
* @terminal.main@: closes the thread into a fraud proof when the final
  receive-language fact contradicts the committed leaf under phase-11
  @CekFault(_, ReceiveLanguage)@ precedence.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ and
@demo/midgard-sdk/src/fraud-proof/@ decode only step datums
(@DirectClaimFinalDatum@, etc.), never any spend redeemer. All written output
datums match the canonical wire layout exactly, and every spend redeemer is
read by position (D1).
-}
module Midgard.FaultProof.ReceivePurposeLanguage (
  -- * Constants
  receivePurposePlutusV3ForbiddenReasonTag,

  -- * Rule helpers
  pcontradictionV1,
  presolveV1,
  plookupV1,
  plookupScanV1,
  pconvictsV1,

  -- * Validators
  receivePurposeLanguageFamilyEntry,
  receivePurposeLanguageLookup,
  receivePurposeLanguageTerminal,
) where

import Midgard.FaultProof.DirectScriptDerivation.Claim (pclaimedContext)
import Midgard.FaultProof.DirectScriptDerivation.Core (
  plutusV3LanguageTag,
  pvalidSelectionCoordinateV1,
  ppurposeWorkersLookupV1,
  ppurposeWorkersPresentLookupV1,
  predeemerInitialScanV1,
  purposeReceive,
 )
import Midgard.FaultProof.FirstFault (
  CekFaultPosition (CekFaultPosition),
  LaterFaultPosition (CekFault),
  PurposeCoordinate (PurposeCoordinate),
  pleafAdmitsLaterFault,
 )
import Midgard.FaultProof.Step (Move (..), finalizer, indexedStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.Mpf.Proof (pdoesNotHaveFast, phasFast)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | Constructor index of @RejectionReasonV1.ReceivePurposePlutusV3Forbidden@ (phase 11).
receivePurposePlutusV3ForbiddenReasonTag :: Integer
receivePurposePlutusV3ForbiddenReasonTag = 40

-- | @receive_purpose_language/entry.contradiction_v1(bound)@.
pcontradictionV1 :: Term s PData -> Term s PData
pcontradictionV1 boundIndexD =
  let subject = pat 0 (pconstrFields (pat 0 (pconstrFields boundIndexD)))
   in pconstr (pat 5 (pconstrFields subject)) $ \optTag optFields ->
        pguard (optTag #== 0) $
          pconstr (pat 0 optFields) $ \rTag rFields ->
            pguard (rTag #== pconstant receivePurposePlutusV3ForbiddenReasonTag) $
              pfieldsN 2 rFields $ \case
                [kindD, idxD] -> \_ ->
                  pguard (pasInt # kindD #/= pconstant purposeReceive #|| pasInt # idxD #< 0) $
                    pconstrOf
                      0
                      [ pclaimedContext boundIndexD
                      , pconstrOf 1 [pconstrOf 0 [kindD, idxD]] -- ImpossiblePurpose { coordinate }
                      ]
                _ -> error "pfieldsN 2 binds two fields"

{- | @fraud_proofs/receive_purpose_language/family_entry.main@.

Parameters in blueprint order: @receive_start_hash@, @terminal_hash@,
@thread_policy@, @ctx@.
-}
receivePurposeLanguageFamilyEntry ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
receivePurposeLanguageFamilyEntry = plam $ \receiveStartHashD terminalHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \arm _ boundIndex move ->
        pcaseInt
          arm
          [ -- 0: Observe
            move.nextHash #== pasByteStr # receiveStartHashD #&& move.nextState #== boundIndex
          , -- 1: Contradict
            move.nextHash #== pasByteStr # terminalHashD #&& move.nextState #== pcontradictionV1 boundIndex
          ]
    )
    ctx

-- | @receive_purpose_language/lookup.context_of_v1(selection)@.
pcontextOfSelection :: Term s PData -> Term s PData
pcontextOfSelection selectionD =
  pats [0, 1] (pconstrFields selectionD) $ \case
    [boundD, sourceIndexD] -> pclaimedContext (pconstrOf 0 [boundD, sourceIndexD])
    _ -> perror

-- | @receive_purpose_language/lookup.resolve_v1(selection)@.
presolveV1 :: Term s PData -> Term s PData
presolveV1 selectionD =
  pats [0, 1, 2, 3] (pconstrFields selectionD) $ \case
    [boundD, sourceIndexD, coordD, purposeOptD] ->
      pguard (pisNone # purposeOptD) $
        pconstrOf
          0
          [ pclaimedContext (pconstrOf 0 [boundD, sourceIndexD])
          , pconstrOf 1 [coordD] -- ImpossiblePurpose { coordinate }
          ]
    _ -> perror

-- | @receive_purpose_language/lookup.lookup_v1(selection, source, proof)@.
plookupV1 :: Term s PData -> Term s PData -> Term s (PBuiltinList PData) -> Term s PData
plookupV1 selectionD sourceOptD proof =
  ppurposeWorkersLookupV1 selectionD sourceOptD proof $ \authenticated mSrc ->
    let claim = case mSrc of
          Nothing -> pconstrOf 2 [authenticated] -- SourceAbsent
          Just srcD ->
            pguard (pasInt # pat 3 (pconstrFields srcD) #/= pconstant plutusV3LanguageTag) $
              pconstrOf 4 [authenticated] -- SourcePresent
     in pconstrOf 0 [pcontextOfSelection selectionD, claim]

-- | @receive_purpose_language/lookup.lookup_scan_v1(selection, source, proof, opening, refs, certPolicy)@.
plookupScanV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
plookupScanV1 selectionD sourceOptD proof opening refs certPolicy =
  ppurposeWorkersPresentLookupV1 selectionD sourceOptD proof $ \authenticated srcD ->
    pguard (pasInt # pat 3 (pconstrFields srcD) #== pconstant plutusV3LanguageTag) $
      predeemerInitialScanV1 authenticated selectionD opening refs certPolicy $ \scanState ->
        pconstrOf 0 [pcontextOfSelection selectionD, scanState]

{- | @fraud_proofs/receive_purpose_language/lookup.main@.

Parameters in blueprint order: @terminal_hash@, @claimed_grammar_hash@,
@thread_policy@, @certificate_policy@, @ctx@.
-}
receivePurposeLanguageLookup ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
receivePurposeLanguageLookup = plam $ \terminalHashD claimedGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest selection move ->
        pif
          (arm #== 0)
          ( -- 0: Resolve
            move.nextHash #== pasByteStr # terminalHashD #&& move.nextState #== presolveV1 selection
          )
          ( pguard (arm #== 1 #|| arm #== 2) $
              pats [0, 1, 2, 3] (pconstrFields selection) $ \case
                [boundD, sourceIndexD, coordD, purposeOptD] ->
                  pconstr purposeOptD $ \pTag pFields ->
                    pguard (pTag #== 0) $
                      pnonEmpty pFields $ \actualD _ ->
                        pats [0, 1] (pconstrFields actualD) $ \case
                          [actualCoordD, scriptHashD] ->
                            plet (pasByteStr # scriptHashD) $ \scriptHash ->
                              pguard (pvalidSelectionCoordinateV1 coordD actualCoordD #&& plengthBS # scriptHash #== 28) $
                                plet (pasByteStr # pat 0 (pconstrFields sourceIndexD)) $ \root ->
                                  plet (pclaimedContext (pconstrOf 0 [boundD, sourceIndexD])) $ \contextD ->
                                    pfieldsN 2 rest $ \case
                                      [sourceOptD, proofD] -> \afterProof ->
                                        plet (pasList # proofD) $ \proof ->
                                          plet
                                            ( plam $ \srcD ->
                                                pguard (pasByteStr # pat 4 (pconstrFields srcD) #== scriptHash) $
                                                  phasFast root scriptHash (pserialiseData # srcD) proof $
                                                    pasInt # pat 3 (pconstrFields srcD)
                                            )
                                            $ \verifyPresentLang ->
                                              pconstr sourceOptD $ \sTag sFields ->
                                                pif
                                                  (arm #== 1)
                                                  ( -- 1: Lookup { source, proof }
                                                    move.nextHash #== pasByteStr # terminalHashD
                                                      #&& move.nextState
                                                        #== pconstrOf
                                                          0
                                                          [ contextD
                                                          , pcaseInt
                                                              sTag
                                                              [ -- Some(source)
                                                                pnonEmpty sFields $ \srcD _ ->
                                                                  pguard (verifyPresentLang # srcD #/= pconstant plutusV3LanguageTag) $
                                                                    pconstrOf 4 [pconstrOf 0 [selection, pconstrOf 0 [srcD]]]
                                                              , -- None
                                                                pdoesNotHaveFast root scriptHash proof $
                                                                  pconstrOf 2 [pconstrOf 0 [selection, pconstant (Constr 1 [])]]
                                                              ]
                                                          ]
                                                  )
                                                  ( -- 2: LookupScan { source, proof, opening }
                                                    pguard (sTag #== 0) $
                                                      pnonEmpty sFields $ \srcD _ ->
                                                        pnonEmpty afterProof $ \openingD _ ->
                                                          pguard (verifyPresentLang # srcD #== pconstant plutusV3LanguageTag) $
                                                            plet (pconstrOf 0 [selection, pconstrOf 0 [srcD]]) $ \authenticated ->
                                                              predeemerInitialScanV1
                                                                authenticated
                                                                selection
                                                                openingD
                                                                (pasList # move.field txReferenceInputs)
                                                                (pasByteStr # certPolicyD)
                                                                $ \scanState ->
                                                                  move.nextHash #== pasByteStr # claimedGrammarHashD
                                                                    #&& move.nextState #== pconstrOf 0 [contextD, scanState]
                                                  )
                                      _ -> error "pfieldsN 2 binds two fields"
                          _ -> perror
                _ -> perror
          )
    )
    ctx

{- | @receive_purpose_language/terminal.convicts_v1(state)@.

@body_network_mismatch@ is passed as @False@ to 'pleafAdmitsLaterFault':
@NetworkIdMismatch@ has phase 2 or 8, and both precede phase 11
(@CekFault@) identically.
-}
pconvictsV1 :: Term s PData -> Term s PBool
pconvictsV1 stateD =
  pfieldsN 2 (pconstrFields stateD) $ \case
    [contextD, claimD] -> \_ ->
      pconstr claimD $ \factTag factFields ->
        let selCoord selD = pat 2 (pconstrFields (pat 0 (pconstrFields selD)))
            decCoord decD = selCoord (pat 0 (pconstrFields decD))
            coordD =
              pcaseInt
                factTag
                [ perror -- 0: NotRequired
                , pat 0 factFields -- 1: ImpossiblePurpose
                , selCoord (pat 0 factFields) -- 2: SourceAbsent
                , perror -- 3: NativeSource
                , selCoord (pat 0 factFields) -- 4: SourcePresent
                , decCoord (pat 0 factFields) -- 5: RedeemerPresent
                , decCoord (pat 0 factFields) -- 6: RedeemerAbsent
                ]
         in plet coordD $ \coordinate ->
              pfieldsN 2 (pconstrFields coordinate) $ \case
                [coordKindD, coordIdxD] -> \_ ->
                  plet (factTag #== 5) $ \forbidden ->
                    plet (pat 0 (pconstrFields (pat 0 (pconstrFields (pat 0 (pconstrFields contextD)))))) $ \subject ->
                      plet
                        ( pconstr (pat 5 (pconstrFields subject)) $ \optTag optFields ->
                            optTag #== 0
                              #&& pconstr
                                (pat 0 optFields)
                                ( \rTag rFields ->
                                    rTag #== pconstant receivePurposePlutusV3ForbiddenReasonTag
                                      #&& pfieldsN
                                        2
                                        rFields
                                        ( \case
                                            [kD, iD] -> \_ ->
                                              -- Contradict copies a non-receive index without decoding it.
                                              let other = pconstant False
                                                  integer = pchooseData # iD # other # other # other # pconstant True # other
                                               in pasInt # kD #== pasInt # coordKindD
                                                    #&& pif integer (pasInt # iD #== pasInt # coordIdxD) (iD #== coordIdxD)
                                            _ -> error "pfieldsN 2 binds two fields"
                                        )
                                )
                        )
                        $ \namesCoordinate ->
                          pif
                            namesCoordinate
                            (pinvert forbidden)
                            ( forbidden
                                #&& pinvert
                                  ( pleafAdmitsLaterFault
                                      subject
                                      (pconstant False)
                                      (CekFault (CekFaultPosition (PurposeCoordinate (pasInt # coordKindD) (pasInt # coordIdxD)) 0))
                                  )
                            )
                _ -> error "pfieldsN 2 binds two fields"
    _ -> error "pfieldsN 2 binds two fields"

{- | @fraud_proofs/receive_purpose_language/terminal.main@.

Parameters in blueprint order: @fraud_policy@, @fraud_address@,
@thread_policy@, @ctx@.
-}
receivePurposeLanguageTerminal ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
receivePurposeLanguageTerminal = finalizer $ \thread ->
  pconstr thread.state $ \opt fields -> pcaseInt opt [pconvictsV1 (pat 0 fields)]
