{-# LANGUAGE DuplicateRecordFields #-}

{- | Shared core helpers for the @direct_script_derivation@ fault-proof families
(@onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/@):

* 'directScriptDerivationStep01': step 01 (@step-01.ak@), byte-identical across
  @fraud_proofs/direct_script_derivation/step_01.main@ and
  @fraud_proofs/script_integrity_hash_mismatch/step_01.main@. Opens an accepted
  or forced @VerdictSubjectV1@ and commits @SourceBoundV1 { subject, header,
  compact_cbor }@ without linking @cbor_deserialise@ on the accepted arm.
* 'pdecodeTxCompactViewV1': exact port of @decode_tx_compact_view_v1@ (without
  re-hashing the transaction body into @tx_id@).
* Cursor opening helpers ('pcursorInitialWalkV1', 'pcursorInitialRedeemersV1'),
  source-index & purpose-workers lookup ('psourceIndexLookupV1',
  'ppurposeWorkersLookupV1'), redeemer scan opener ('predeemerInitialScanV1'),
  and all-purposes walk opener/result ('pallPurposesInitialV1',
  'pallPurposesResultV1') reused across @script_integrity_hash_mismatch@,
  @receive_purpose_language@, and all downstream direct-derivation lanes.
-}
module Midgard.FaultProof.DirectScriptDerivation.Core (
  -- * Purpose & language constants
  purposeSpend,
  purposeMint,
  purposeObserve,
  purposeReceive,
  plutusV3LanguageTag,
  midgardV1LanguageTag,
  plutusV3LanguageBit,
  midgardV1LanguageBit,

  -- * Step 01
  directScriptDerivationStep01,

  -- * Compact transaction view decode
  TxCompactDecoded (..),
  pdecodeTxCompactViewV1,

  -- * Purpose & cursor helpers
  ppurposeCoordinateIsValidV1,
  pmatchesCoordinateV1,
  pvalidSelectionCoordinateV1,
  pcursorInitialWalkV1,
  pcursorInitialRedeemersV1,

  -- * Source index & purpose-workers lookup
  psourceIndexLookupV1,
  ppurposeWorkersLookupV1,
  ppurposeWorkersPresentLookupV1,

  -- * Redeemer scan & all-purposes scan boundaries
  predeemerInitialScanV1,
  pallPurposesInitialV1,
  pallPurposesResultV1,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor, WitnessAnchor),
  outputsFieldIndex,
  popenedFieldGrammarCertification,
  popenedFieldWalk,
  redeemersFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (popenAcceptedSubjectV1Of, popenForcedSubjectV1)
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
  pisEmpty,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.Mpf.Proof (pdoesNotHave, phas)
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Compact (pcanonicalUintEndFrom)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete)
import Midgard.Lib.NativeTx.MachineWalk.Opening (pfieldGrammarCheckpointHash, pfieldWalkCheckpointHash)
import Midgard.Lib.NativeTx.SerialisedData (pdataBytes)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Constants -------------------------------------------------------------------

purposeSpend, purposeMint, purposeObserve, purposeReceive :: Integer
purposeSpend = 0
purposeMint = 1
purposeObserve = 2
purposeReceive = 3

plutusV3LanguageTag, midgardV1LanguageTag :: Integer
plutusV3LanguageTag = 3
midgardV1LanguageTag = 128

plutusV3LanguageBit, midgardV1LanguageBit :: Integer
plutusV3LanguageBit = 1
midgardV1LanguageBit = 2

hash32Head :: ByteString
hash32Head = "\x58\x20"

-- Step 01 ---------------------------------------------------------------------

{- | @fraud_proofs/direct_script_derivation/step_01.main@ and byte-identical
@fraud_proofs/script_integrity_hash_mismatch/step_01.main@.

Parameters in blueprint order: @next_step_hash@, @computation_thread_policy@,
@hub_oracle@, @ctx@.

On @AcceptedSource@, 'nativeTxContinue' has already verified that @ntx.source@
starts with the 40-byte canonical @L2TransactionSourceV1@ prefix followed by
@compact_cbor@ as a Plutus @Data@ byte string, so @compact_cbor@ is read
directly with 'pdataBytes' at offset 40 without linking @cbor_deserialise@.
-}
directScriptDerivationStep01 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
directScriptDerivationStep01 env = plam $ \nextStepHashData threadPolicy hubOracle ctx ->
  plet (pasByteStr # nextStepHashData) $ \nextStepHash ->
    plet (plam $ \nextHash nextState expected -> nextHash #== nextStepHash #&& nextState #== expected) $ \finish ->
      classicStep
        threadPolicy
        [txReferenceInputs]
        ( \args continue ->
            pconstr (pat 0 (pconstrFields args)) $ \srcTag srcFields ->
              pcaseInt
                srcTag
                [ -- 0: AcceptedSource { inclusion }
                  nativeTxContinue env hubOracle (pat 0 srcFields) continue $ \ntx ->
                    pmatch (pdataBytes # ntx.source # 40) $ \(PPair compact _) ->
                      finish
                        # ntx.move.nextHash
                        # ntx.move.nextState
                        # pconstrOf
                          0
                          [ popenAcceptedSubjectV1Of ntx.txId ntx.view
                          , pforgetData (pconstrBuiltin # 0 # ntx.header)
                          , pB compact
                          ]
                , -- 1: ForcedSource { input_index, output_index, header, membership }
                  pfieldsN 4 srcFields $ \case
                    [inputIndex, outputIndex, header, membership] -> \_ ->
                      continue (pasInt # inputIndex) (pasInt # outputIndex) $ \move ->
                        popenForcedSubjectV1 move.thread.name header membership $ \subject _ ->
                          let compactD = pat 0 (pconstrFields (pat 1 (pconstrFields (pat 2 (pconstrFields membership)))))
                           in finish
                                # move.nextHash
                                # move.nextState
                                # pconstrOf 0 [subject, header, compactD]
                    _ -> error "pfieldsN 4 binds four fields"
                ]
        )
        ctx

-- Compact transaction view decode ---------------------------------------------

-- | Decoded slices of @decode_tx_compact_view_v1@ used by direct-derivation steps.
data TxCompactDecoded s = TxCompactDecoded
  { tcdScriptIntegrityHash :: Term s PByteString
  , tcdWitnessSetHash :: Term s PByteString
  }

pvalidityBoundEnd :: Term s (PByteString :--> PInteger :--> PInteger)
pvalidityBoundEnd = phoistAcyclic $ plam $ \bytes offset ->
  pif (pbyteAt bytes offset #== 32) (offset + 1) (pcanonicalUintEndFrom # bytes # offset)

{- | @decode_tx_compact_view_v1(source_kind_of_anchor(sourceKind), compactCbor)@.
Validates the exact canonical envelope and body structure without re-hashing
the body to @tx_id@ (matching Aiken's @decode_tx_compact_view_v1@).
-}
pdecodeTxCompactViewV1 ::
  Term s PInteger ->
  Term s PByteString ->
  (TxCompactDecoded s -> Term s r) ->
  Term s r
pdecodeTxCompactViewV1 sourceKindTerm compactTerm k =
  plet sourceKindTerm $ \sourceKind ->
    plet compactTerm $ \compact ->
      pguard (pbytesAre compact 37 hash32Head) $
        pguard (pbytesAre compact 71 hash32Head) $
          plet (pcanonicalUintEndFrom # compact # 105) $ \afterFee ->
            plet (pvalidityBoundEnd # compact # (pvalidityBoundEnd # compact # afterFee)) $ \hashes ->
              pguard (pbytesAre compact hashes hash32Head) $
                pguard (pbytesAre compact (hashes + 34) hash32Head) $
                  pguard (pbytesAre compact (hashes + 68) hash32Head) $
                    pguard (pbytesAre compact (hashes + 102) hash32Head) $
                      pguard (pbytesAre compact (hashes + 136) hash32Head) $
                        plet (hashes + 170) $ \networkAt ->
                          plet (pbyteAt compact networkAt) $ \network ->
                            plet
                              ( pif
                                  (network #<= 1)
                                  (networkAt + 1)
                                  (pguard (network #== 24) (pguard (pbyteAt compact (networkAt + 1) #== 255) (networkAt + 2)))
                              )
                              $ \bodyEnd ->
                                pguard
                                  ( psliceBS # 0 # 5 # compact
                                      #== pcaseInt
                                        sourceKind
                                        [ pguard (pbyteAt compact (bodyEnd + 34) #<= 1) (pconstant "\x84\x01\x8c\x58\x20")
                                        , pconstant "\x83\x01\x8c\x58\x20"
                                        ]
                                  )
                                  $ pguard (plengthBS # compact #== bodyEnd + 35 - sourceKind)
                                  $ pguard (pbytesAre compact bodyEnd hash32Head)
                                  $ k
                                    TxCompactDecoded
                                      { tcdScriptIntegrityHash = psliceBS # (hashes + 104) # 32 # compact
                                      , tcdWitnessSetHash = psliceBS # (bodyEnd + 2) # 32 # compact
                                      }

-- Purpose & cursor helpers ----------------------------------------------------

-- | @purpose.coordinate_is_valid_v1(coordinate)@.
ppurposeCoordinateIsValidV1 :: Term s (PData :--> PBool)
ppurposeCoordinateIsValidV1 = phoistAcyclic $ plam $ \coordD ->
  pvalidCoordinate coordD (\_ _ -> pconstant True)

pvalidCoordinate :: Term s PData -> (Term s PInteger -> Term s PInteger -> Term s PBool) -> Term s PBool
pvalidCoordinate coordD k =
  pfieldsN 2 (pconstrFields coordD) $ \case
    [kindD, idxD] -> \_ ->
      plet (pasInt # kindD) $ \kind ->
        plet (pasInt # idxD) $ \idx ->
          0 #<= kind #&& kind #<= pconstant purposeReceive #&& 0 #<= idx #&& k kind idx
    _ -> error "pfieldsN 2 binds two fields"

-- | Match a PurposeCoordinateV1 against its parts without constructing Data.
pmatchesCoordinateV1 :: Term s PInteger -> Term s PInteger -> Term s PData -> Term s PBool
pmatchesCoordinateV1 kind idx actual = matches # kind # idx # actual
  where
    matches = phoistAcyclic $ plam $ \k i d ->
      pconstr d $ \tag fields ->
        pfieldsN 2 fields $ \case
          [kindD, idxD] -> \rest ->
            tag #== 0 #&& pisEmpty rest #&& pasInt # kindD #== k #&& pasInt # idxD #== i
          _ -> \_ -> perror

-- | Decode the selection once for both the range check and the purpose match.
pvalidSelectionCoordinateV1 :: Term s PData -> Term s PData -> Term s PBool
pvalidSelectionCoordinateV1 coord actual =
  pvalidCoordinate coord (\kind idx -> pmatchesCoordinateV1 kind idx actual)

{- | Fixed-stride body-field arm of @cursor.initial_with_completion_v1@ (e.g.
field 0 spend inputs). Avoids linking grammar-certification code when the
field's stride is statically nonzero.
-}
pcursorInitialWalkV1 ::
  Term s PData ->
  Integer ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
pcursorInitialWalkV1 boundD fieldIndex opening refs certPolicy k =
  pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
    [sourceKindD, txIdD] ->
      popenedFieldWalk
        opening
        (BodyAnchor (pasByteStr # txIdD) (pasInt # sourceKindD))
        (pconstant fieldIndex)
        refs
        certPolicy
        $ \_ position ->
          plet (pwalkIsComplete position) $ \complete ->
            k
              ( pconstrOf
                  0
                  [ boundD
                  , pI (pconstant fieldIndex)
                  , pconstant (Constr 1 []) -- Walking
                  , pB (pfieldWalkCheckpointHash position)
                  ]
              )
              complete
    _ -> perror

-- | @cursor.initial_redeemers_v1(bound, opening, refs, certPolicy)@ (cursor only).
pcursorInitialRedeemersV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s r) ->
  Term s r
pcursorInitialRedeemersV1 boundD opening refs certPolicy k =
  pats [0, 1] (pconstrFields boundD) $ \case
    [subjectD, compactCborD] ->
      pats [2, 3] (pconstrFields subjectD) $ \case
        [sourceKindD, txIdD] ->
          plet (pasInt # sourceKindD) $ \sourceKind ->
            pdecodeTxCompactViewV1 sourceKind (pasByteStr # compactCborD) $ \compact ->
              popenedFieldGrammarCertification
                opening
                (WitnessAnchor (pasByteStr # txIdD) compact.tcdWitnessSetHash sourceKind)
                (pconstant redeemersFieldIndex)
                refs
                certPolicy
                $ \_ position ->
                  k $
                    pconstrOf
                      0
                      [ boundD
                      , pconstant (I redeemersFieldIndex)
                      , pconstant (Constr 0 []) -- Certifying
                      , pB (pfieldGrammarCheckpointHash position)
                      ]
        _ -> perror
    _ -> perror

-- Source index & purpose-workers lookup ---------------------------------------

{- | @source_index.lookup_v1(state, script_hash, selected, proof)@, returning
the canonical @Option<SourceV1>@ (@Constr 1 []@ or @Constr 0 [srcD]@) and
passing @Maybe (Term s PData)@ to the continuation so callers satisfy Claim O3
(never echoing an uncast redeemer option).
-}
psourceIndexLookupV1 ::
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Maybe (Term s PData) -> Term s r) ->
  Term s r
psourceIndexLookupV1 sourceIndexD scriptHashTerm sourceOptD proof k =
  plet scriptHashTerm $ \scriptHash ->
    pguard (plengthBS # scriptHash #== 28) $
      plet (pasByteStr # pat 0 (pconstrFields sourceIndexD)) $ \root ->
        pconstr sourceOptD $ \sTag sFields ->
          pcaseInt
            sTag
            [ -- 0: Some(source)
              pnonEmpty sFields $ \srcD _ ->
                pguard
                  ( pasByteStr # pat 4 (pconstrFields srcD) #== scriptHash
                      #&& phas # root # scriptHash # (pserialiseData # srcD) # proof
                  )
                  (k (pconstrOf 0 [srcD]) (Just srcD))
            , -- 1: None
              pguard
                (pdoesNotHave # root # scriptHash # proof)
                (k (pconstant (Constr 1 [])) Nothing)
            ]

-- | Common selection validation shared by both lookup arms.
pvalidateSelectionForLookup ::
  Term s PData ->
  (Term s PData -> Term s PByteString -> Term s r) ->
  Term s r
pvalidateSelectionForLookup selectionD k =
  pats [1, 2, 3] (pconstrFields selectionD) $ \case
    [sourceIndexD, coordD, purposeOptD] ->
      pconstr purposeOptD $ \pTag pFields ->
        pguard (pTag #== 0) $
          pnonEmpty pFields $ \actualD _ ->
            pats [0, 1] (pconstrFields actualD) $ \case
              [actualCoordD, scriptHashD] ->
                pguard (pvalidSelectionCoordinateV1 coordD actualCoordD) $
                  k sourceIndexD (pasByteStr # scriptHashD)
              _ -> perror
    _ -> perror

{- | @purpose_workers.lookup_v1(selection, source, proof)@, yielding canonical
@SourceSelectionV1@ and @Maybe (Term s PData)@ for the authenticated @SourceV1@.
-}
ppurposeWorkersLookupV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Maybe (Term s PData) -> Term s r) ->
  Term s r
ppurposeWorkersLookupV1 selectionD sourceOptD proof k =
  pvalidateSelectionForLookup selectionD $ \sourceIndexD scriptHash ->
    psourceIndexLookupV1 sourceIndexD scriptHash sourceOptD proof $ \canonOpt mSrc ->
      k (pconstrOf 0 [selectionD, canonOpt]) mSrc

{- | Present-source specialization of 'ppurposeWorkersLookupV1' (for @LookupScan@
where @None@ is refused and @pdoesNotHave@ is never needed).
-}
ppurposeWorkersPresentLookupV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
ppurposeWorkersPresentLookupV1 selectionD sourceOptD proof k =
  pvalidateSelectionForLookup selectionD $ \sourceIndexD scriptHash ->
    pguard (plengthBS # scriptHash #== 28) $
      pconstr sourceOptD $ \sTag sFields ->
        pguard (sTag #== 0) $
          pnonEmpty sFields $ \srcD _ ->
            pguard
              ( pasByteStr # pat 4 (pconstrFields srcD) #== scriptHash
                  #&& phas # (pasByteStr # pat 0 (pconstrFields sourceIndexD)) # scriptHash # (pserialiseData # srcD) # proof
              )
              (k (pconstrOf 0 [selectionD, pconstrOf 0 [srcD]]) srcD)

-- Redeemer scan & all-purposes scan boundaries --------------------------------

{- | @redeemer_scan.initial_scan_v1@ for a @SourceSelectionV1@ whose @selection@
and present redeemer-bearing @source@ have already been checked by
'ppurposeWorkersPresentLookupV1' and the caller's language-tag guard.
-}
predeemerInitialScanV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s r) ->
  Term s r
predeemerInitialScanV1 authenticatedD selectionD opening refs certPolicy k =
  pats [0, 2] (pconstrFields selectionD) $ \case
    [boundD, coordD] ->
      pcursorInitialRedeemersV1 boundD opening refs certPolicy $ \cursorD ->
        k $
          pconstrOf
            0
            [ authenticatedD
            , pconstrOf
                0
                [ cursorD
                , coordD
                , pconstant (Constr 0 []) -- found: False
                , pconstant (Constr 0 []) -- complete: False
                ]
            ]
    _ -> perror

{- | @all_purposes_scan.initial_v1(source, probe, opening, refs, certPolicy)@,
passing @(stateData, completeBool)@ to the continuation.
-}
pallPurposesInitialV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
pallPurposesInitialV1 boundIndexD probeOptD opening refs certPolicy k =
  pfieldsN 2 (pconstrFields boundIndexD) $ \case
    [boundD, sourceIndexD] -> \_ ->
      pcursorInitialWalkV1 boundD spendInputsFieldIndex opening refs certPolicy $ \cursorD complete ->
        k
          ( pconstrOf
              0
              [ cursorD
              , sourceIndexD
              , pconstrOf 0 [pconstant (I 0), probeOptD, pconstant (Constr 0 [])]
              , pboolData complete
              ]
          )
          complete
    _ -> error "pfieldsN 2 binds two fields"

{- | @all_purposes_scan.result_v1(state)@: verifies @state.complete == True@ and
@state.cursor.field_index == outputs_field_index@ (2), then passes
@(bound, sourceIndex, facts)@ to the continuation.
-}
pallPurposesResultV1 ::
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pallPurposesResultV1 stateD k =
  pfieldsN 4 (pconstrFields stateD) $ \case
    [cursorD, sourceIndexD, factsD, completeD] -> \_ ->
      pguard (pfromBoolData # completeD) $
        pats [0, 1] (pconstrFields cursorD) $ \case
          [boundD, fieldIdxD] ->
            pguard (pasInt # fieldIdxD #== pconstant outputsFieldIndex) $
              k boundD sourceIndexD factsD
          _ -> perror
    _ -> error "pfieldsN 4 binds four fields"
