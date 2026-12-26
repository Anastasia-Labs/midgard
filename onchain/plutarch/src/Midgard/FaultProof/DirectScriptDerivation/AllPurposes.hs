{-# LANGUAGE DuplicateRecordFields #-}

{- | All-purposes execution walk and body-field grammar helpers for the
@direct_script_derivation@ family (P054):

* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/all-purposes-scan.ak@
  (@execution_v1@, @admit_execution_v1@, @spend_script_hash_v1@,
  @take_spends_batch_v1@, @resolve_spends_v1@, @open_next_v1@, @certify_v1@,
  @mint_policy_v1@, @advance_mint_v1@, @advance_observers_v1@,
  @advance_receive_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/purpose.ak@
  (@protected_script_credential_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/receive.ak@
  (@next_output_credential_v1@)
* Body-only variable-field grammar opening and certification helpers for fields
  2 (@outputs@) and 5 (@mint@), avoiding witness-set code linkage.

Reusable by @P054-dsd-all_purposes@ and downstream DSD families (@P058@,
@P059@, @P065@).
-}
module Midgard.FaultProof.DirectScriptDerivation.AllPurposes (
  -- * Body-field grammar helpers (fields 2 and 5)
  pcursorInitialBodyCertV1,
  pcursorCertifyBodyV1,
  pbodyGrammarStepV1,

  -- * Output receive credential and mint policy helpers
  pnextOutputCredentialV1,
  pmintPolicyV1,

  -- * All-purposes walk state transitions (@all-purposes-scan.ak@)
  ptakeSpendsBatchV1,
  presolveSpendsV1,
  popenNextWalkV1,
  padvanceMintV1,
  padvanceObserversV1,
  padvanceReceiveV1,
) where

import Midgard.FaultProof.DirectScriptDerivation.Core (
  midgardV1LanguageBit,
  midgardV1LanguageTag,
  pcursorInitialWalkV1,
  plutusV3LanguageBit,
  plutusV3LanguageTag,
 )
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (pcursorAfterWalkV1)
import Midgard.FaultProof.DirectScriptDerivation.Source (pcursorResumeBodyV1)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  mintFieldIndex,
  outputsFieldIndex,
  popenedFieldGrammarCertification,
  requiredObserversFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.MintDeclaredAssetLimit (ppolicyHeaderV1)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.Lib.Data (
  (#&&),
  (#||),
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pguardNot,
  pisEmpty,
  pnonEmpty,
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCanonicalSchema)
import Midgard.Lib.Mpf.Proof (phas)
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Compact (pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..), pdecodeMidgardTxInputCbor)
import Midgard.Lib.NativeTx.Components.Decode (MidgardAddress (..), pdecodeMidgardAddressBytes)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (Resumable),
  FieldView (..),
  Half (BodyField),
  Verified (Verified),
  noWitnessSet,
  pfieldItemHeaderAt,
  pfieldView,
  pprovisionalFieldItemCount,
 )
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete, pwalkNext, pwalkNextExtent)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  pcertifyFieldGrammarBudget,
  pdecodeFieldGrammarCheckpoint,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  pwalkAtStartWithCount,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (Constr, I))

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

-- Body-field grammar helpers (fields 2 and 5) ---------------------------------

pgrammarCheckpointHashFn ::
  Term s (PByteString :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pgrammarCheckpointHashFn = phoistAcyclic $ plam $ \txId fieldIdx commitment total declared next offset ->
  pfieldGrammarCheckpointHash (FieldGrammarCheckpoint txId fieldIdx commitment total declared next offset)

{- | @cursor.initial_with_completion_v1@ specialized to a variable-width body
field (2 @outputs@ or 5 @mint@): always starts in @Certifying@ phase with
@complete = False@, linking no witness-set code.
-}
pcursorInitialBodyCertV1 ::
  Integer ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s r) ->
  Term s r
pcursorInitialBodyCertV1 fieldIndex boundD opening refs certPolicy k =
  pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
    [sourceKindD, txIdD] ->
      popenedFieldGrammarCertification
        opening
        (BodyAnchor (pasByteStr # txIdD) (pasInt # sourceKindD))
        (pconstant fieldIndex)
        refs
        certPolicy
        $ \_ position ->
          k $
            pconstrOf
              0
              [ boundD
              , pconstant (I fieldIndex)
              , pconstant (Constr 0 []) -- Certifying
              , pB (pfieldGrammarCheckpointHash position)
              ]
    _ -> perror

{- | @cursor.certify_with_completion_at_v1@ specialized to a variable-width body
field (2 @outputs@ or 5 @mint@), using the body-only door so no witness-set
decoding is linked. Calls @k nextCursor isWalking complete@.
-}
pcursorCertifyBodyV1 ::
  Term s PData ->
  Integer ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s PBool -> Term s r) ->
  Term s r
pcursorCertifyBodyV1 cursorD fieldIndex openingD cpBytesTerm budgetTerm refs certPolicy k =
  plet budgetTerm $ \budget ->
    pguard (0 #< budget) $
      pfieldsN 4 (pconstrFields cursorD) $ \case
        [boundD, fieldIdxD, phaseD, cpHashD] -> \_ ->
          pguard (pasInt # fieldIdxD #== pconstant fieldIndex #&& pconstr phaseD (\t _ -> t #== 0)) $
            pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
              [sourceKindD, txIdD] ->
                plet (pasByteStr # txIdD) $ \txId ->
                  plet cpBytesTerm $ \cpBytes ->
                    pdecodeFieldGrammarCheckpoint cpBytes $ \gc ->
                      pguard
                        ( gc.gcFieldIndex #== pconstant fieldIndex
                            #&& gc.gcTxId #== txId
                            #&& pblake2b_256 # (pconstant grammarCheckpointDomain <> cpBytes) #== pasByteStr # cpHashD
                        )
                        $ pconstr openingD $ \oTag oFields ->
                          pguard (oTag #== 0) $
                            pfieldsN 2 oFields $ \case
                              [compactD, carriageD] -> \_ ->
                                pverifyTxCompactCborV1 (pasInt # sourceKindD) txId (pasByteStr # compactD) $ \compactView ->
                                  pfieldView BodyField Resumable (Verified txId compactView) noWitnessSet (pconstant fieldIndex) carriageD refs certPolicy $ \commitment view ->
                                    plet (pprovisionalFieldItemCount view) $ \declared ->
                                      pguard
                                        ( gc.gcCommitment #== commitment
                                            #&& gc.gcTotal #== view.fvTotal
                                            #&& gc.gcDeclared #== declared
                                            #&& view.fvHeaderLen #<= gc.gcOffset
                                            #&& pif
                                              (gc.gcNext #== declared)
                                              (gc.gcOffset #== gc.gcTotal)
                                              (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
                                        )
                                        $ pcertifyFieldGrammarBudget view gc budget $ \advanced ->
                                          plet (plam $ \nextCursor isWalking complete -> k nextCursor isWalking complete) $ \done ->
                                            pif
                                              (pfieldGrammarIsComplete advanced)
                                              ( let semantic = pwalkAtStartWithCount txId (pconstant fieldIndex) view declared
                                                 in done
                                                      # pconstrOf 0 [boundD, pconstant (I fieldIndex), pconstant (Constr 1 []), pB (pfieldWalkCheckpointHash semantic)]
                                                      # pconstant True
                                                      # pwalkIsComplete semantic
                                              )
                                              ( done
                                                  # pconstrOf 0 [boundD, pconstant (I fieldIndex), pconstant (Constr 0 []), pB (pfieldGrammarCheckpointHash advanced)]
                                                  # pconstant False
                                                  # pconstant False
                                              )
                              _ -> \_ -> perror
              _ -> perror
        _ -> \_ -> perror

{- | Combined @Open@ (arm 0) and @Certify@ (arm 1) step for a variable-width
body field (@mint_field_index@ 5 or @outputs_field_index@ 2), sharing a single
compiled copy of 'pverifyTxCompactCborV1' and 'pfieldView' ('BodyField',
'Resumable') across both arms. Calls @k nextStateD isWalking complete@.
-}
pbodyGrammarStepV1 ::
  Integer ->
  Integer ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s PBool -> Term s r) ->
  Term s r
pbodyGrammarStepV1 prevField targetField arm rest stateD refs certPolicy k =
  pfieldsN 4 (pconstrFields stateD) $ \case
    [cursorD, sourceIndexD, factsD, completeD] -> \_ ->
      pfieldsN 4 (pconstrFields cursorD) $ \case
        [boundD, curFieldIdxD, curPhaseD, curCpHashD] -> \_ ->
          pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
            [sourceKindD, txIdD] ->
              plet (pasByteStr # txIdD) $ \txId ->
                plet (pasInt # sourceKindD) $ \sourceKind ->
                  plet (plam $ \nextCursor isWalking complete -> k (pconstrOf 0 [nextCursor, sourceIndexD, factsD, pboolData complete]) isWalking complete) $ \done ->
                    plet
                      ( plam $ \openingD onOpened ->
                          pconstr openingD $ \oTag oFields ->
                            pguard (oTag #== 0) $
                              pfieldsN 2 oFields $ \case
                                [compactD, carriageD] -> \_ ->
                                  pverifyTxCompactCborV1 sourceKind txId (pasByteStr # compactD) $ \compactView ->
                                    pfieldView BodyField Resumable (Verified txId compactView) noWitnessSet (pconstant targetField) carriageD refs certPolicy $ \commitment view ->
                                      plet (pprovisionalFieldItemCount view) $ \declared ->
                                        onOpened # commitment # view.fvHeaderLen # view.fvTotal # declared # view.fvRead # view.fvByteAt
                                _ -> \_ -> perror
                      )
                      $ \openBodyResumable ->
                        pcaseInt
                          arm
                          [ -- 0: Open { opening }
                            pguard (pfromBoolData # completeD #&& pasInt # curFieldIdxD #== pconstant prevField) $
                              openBodyResumable
                                # pat 0 rest
                                # plam
                                  ( \commitment headerLen total declared _ _ ->
                                      let gcHash = pgrammarCheckpointHashFn # txId # pconstant targetField # commitment # total # declared # 0 # headerLen
                                       in done
                                            # pconstrOf 0 [boundD, pconstant (I targetField), pconstant (Constr 0 []), pB gcHash]
                                            # pconstant False
                                            # pconstant False
                                  )
                          , -- 1: Certify { opening, checkpoint_bytes, budget }
                            pfieldsN 3 rest $ \case
                              [openingD, cpBytesD, budgetD] -> \_ ->
                                plet (pasInt # budgetD) $ \budget ->
                                  pguard (0 #< budget #&& pasInt # curFieldIdxD #== pconstant targetField #&& pconstr curPhaseD (\t _ -> t #== 0)) $
                                    plet (pasByteStr # cpBytesD) $ \cpBytes ->
                                      pdecodeFieldGrammarCheckpoint cpBytes $ \gc ->
                                        pguard
                                          ( gc.gcFieldIndex #== pconstant targetField
                                              #&& gc.gcTxId #== txId
                                              #&& pblake2b_256 # (pconstant grammarCheckpointDomain <> cpBytes) #== pasByteStr # curCpHashD
                                          )
                                          $ openBodyResumable
                                            # openingD
                                            # plam
                                              ( \commitment headerLen total declared readRange byteAt ->
                                                  let view = FieldView 0 declared headerLen total (pconstant True) readRange byteAt
                                                   in pguard
                                                        ( gc.gcCommitment #== commitment
                                                            #&& gc.gcTotal #== total
                                                            #&& gc.gcDeclared #== declared
                                                            #&& headerLen #<= gc.gcOffset
                                                            #&& pif
                                                              (gc.gcNext #== declared)
                                                              (gc.gcOffset #== gc.gcTotal)
                                                              (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
                                                        )
                                                        $ pcertifyFieldGrammarBudget view gc budget $ \advanced ->
                                                          pif
                                                            (pfieldGrammarIsComplete advanced)
                                                            ( let semantic = pwalkAtStartWithCount txId (pconstant targetField) view declared
                                                               in done
                                                                    # pconstrOf 0 [boundD, pconstant (I targetField), pconstant (Constr 1 []), pB (pfieldWalkCheckpointHash semantic)]
                                                                    # pconstant True
                                                                    # pwalkIsComplete semantic
                                                            )
                                                            ( let gcHash =
                                                                    pgrammarCheckpointHashFn
                                                                      # txId
                                                                      # pconstant targetField
                                                                      # commitment
                                                                      # total
                                                                      # declared
                                                                      # advanced.gcNext
                                                                      # advanced.gcOffset
                                                               in done
                                                                    # pconstrOf 0 [boundD, pconstant (I targetField), pconstant (Constr 0 []), pB gcHash]
                                                                    # pconstant False
                                                                    # pconstant False
                                                            )
                                              )
                              _ -> \_ -> perror
                          ]
            _ -> perror
        _ -> \_ -> perror
    _ -> \_ -> perror

-- Output receive credential & mint policy helpers -----------------------------

{- | @purpose.protected_script_credential_v1(prefix)@: validates map head
@0xa2..0xa4@, key @0x00@, definite 1-byte-length byte-string head @0x58@,
slices @min(byte_at(prefix, 3), len(prefix) - 4)@ bytes, and decodes the
Midgard address. Calls @onSome paymentHash@ when @address.protected &&
address.paymentIsScript@, else @onNone@.

Exact parity with @purpose.ak:184@ (@PORT-STATE.md@ obligation):
@decode_definite_bytes_at(prefix, 2)@ uses clamping @slice_len@ and discards
the end offset, so a truncated item whose declared length exceeds @29@ or @57@
but whose remaining prefix length is exactly @29@ or @57@ bytes is accepted
identically to Aiken. (In protocol context, malformed outputs are governed by
earlier shared first-fault ordering; canonical outputs always have declared
length 29 or 57 with @4 + len <= 61@.)
-}
pprotectedScriptCredentialV1 ::
  Term s PByteString ->
  Term s r ->
  (Term s PByteString -> Term s r) ->
  Term s r
pprotectedScriptCredentialV1 prefixTerm onNone onSome =
  plet prefixTerm $ \prefix ->
    plet (pbyteAt prefix 0) $ \tag ->
      pguard (162 #<= tag #&& tag #<= 164 #&& pbytesAre prefix 1 "\x00\x58") $
        pdecodeMidgardAddressBytes (psliceBS # 4 # pbyteAt prefix 3 # prefix) $ \addr ->
          pif (addr.protected #&& addr.paymentIsScript) (onSome addr.paymentHash) onNone

-- | @receive.next_output_credential_v1(view, position)@.
pnextOutputCredentialV1 ::
  FieldView s ->
  FieldWalkCheckpoint s ->
  (FieldWalkCheckpoint s -> Term s r) ->
  (Term s PByteString -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
pnextOutputCredentialV1 view position onNone onSome =
  pwalkNextExtent view position $ \itemOff itemLen advanced ->
    plet (view.fvRead # itemOff # pif (itemLen #< 61) itemLen 61) $ \prefix ->
      pprotectedScriptCredentialV1 prefix (onNone advanced) (`onSome` advanced)

-- | @all_purposes_scan.mint_policy_v1(view, position)@.
pmintPolicyV1 ::
  FieldView s ->
  FieldWalkCheckpoint s ->
  (Term s PByteString -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
pmintPolicyV1 view position k =
  pwalkNextExtent view position $ \itemOff itemLen advanced ->
    plet (view.fvRead # itemOff # pif (itemLen #< 41) itemLen 41) $ \prefix ->
      ppolicyHeaderV1 prefix $ \policyId _ _ -> k policyId advanced

-- Execution admission & spend credential resolution ---------------------------

{- | @all_purposes_scan.execution_v1(index_root, script_hash, witness)@:
authenticates @witness.source@ against @index_root@ under @script_hash@ and
passes @witness.source.language_tag@ to @k@.
-}
pexecutionV1 ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  (Term s PInteger -> Term s r) ->
  Term s r
pexecutionV1 indexRoot scriptHash witnessD k =
  pfieldsN 2 (pconstrFields witnessD) $ \case
    [srcD, proofD] -> \_ ->
      pats [3, 4] (pconstrFields srcD) $ \case
        [langTagD, srcHashD] ->
          pguard
            ( pasByteStr # srcHashD #== scriptHash
                #&& phas # indexRoot # scriptHash # (pserialiseData # srcD) # (pasList # proofD)
            )
            (k (pasInt # langTagD))
        _ -> perror
    _ -> \_ -> perror

{- | @all_purposes_scan.admit_execution_v1@ over unpacked @FactsV1@ components:
updates @(language_bitmap, probe_reached)@ for one resolved execution.
-}
padmitExecutionV1 ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PBool ->
  Term s PByteString ->
  Term s PBool ->
  (Term s PInteger -> Term s PBool -> Term s r) ->
  Term s r
padmitExecutionV1 langTagTerm scriptHash bitmap hasProbe probeHash reached k =
  plet langTagTerm $ \langTag ->
    plet
      ( pif
          (langTag #== pconstant plutusV3LanguageTag)
          (pif (pmod # bitmap # 2 #== 0) (bitmap + pconstant plutusV3LanguageBit) bitmap)
          ( pif
              (langTag #== pconstant midgardV1LanguageTag)
              (pif (bitmap #< pconstant midgardV1LanguageBit) (bitmap + pconstant midgardV1LanguageBit) bitmap)
              bitmap
          )
      )
      $ \nextBitmap ->
        plet (reached #|| (hasProbe #&& probeHash #== scriptHash)) $ \nextReached ->
          k nextBitmap nextReached

padmitWitnessV1 ::
  Term s PByteString ->
  Term s PBool ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PBool ->
  Term s PByteString ->
  Term s PData ->
  (Term s PInteger -> Term s PBool -> Term s r) ->
  Term s r
padmitWitnessV1 indexRoot hasProbe probeHash bitmap reached scriptHashTerm witnessD k =
  plet scriptHashTerm $ \scriptHash ->
    pexecutionV1 indexRoot scriptHash witnessD $ \langTag ->
      padmitExecutionV1 langTag scriptHash bitmap hasProbe probeHash reached k

-- | Unpack @FactsV1@ once outside a fold loop so @probe@ is decoded only once.
pwithFactsV1 ::
  Term s PData ->
  (Term s PInteger -> Term s PBool -> Term s PByteString -> Term s PBool -> Term s PData -> Term s r) ->
  Term s r
pwithFactsV1 factsD k =
  pfieldsN 3 (pconstrFields factsD) $ \case
    [bitmapD, probeOptD, reachedD] -> \_ ->
      pconstr probeOptD $ \pTag pFields ->
        plet (pTag #== 0) $ \hasProbe ->
          plet (pif hasProbe (pasByteStr # pnonEmpty pFields const) (pconstant "")) $ \probeHash ->
            k (pasInt # bitmapD) hasProbe probeHash (pfromBoolData # reachedD) probeOptD
    _ -> \_ -> perror

{- | @all_purposes_scan.spend_script_hash_v1@: validates @item@ as a canonical
@MidgardTxInput@ (whose CBOR bytes equal @ledger_outref_key@), authenticates
@descriptor_cbor@ under @event_pre_root@, validates it with
'pdecodeCanonicalSchema' (which already enforces 'pisCanonicalAddress' on
@desc.address@), checks @desc.outputIndex == inp.inputOutputIndex@, and calls
@onSome paymentHash@ if script-locked or @onNone@ if key-locked.
-}
pspendScriptHashV1 ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s r ->
  (Term s PByteString -> Term s r) ->
  Term s r
pspendScriptHashV1 eventPreRoot itemTerm descBytesTerm proof onNone onSome =
  plet itemTerm $ \item ->
    pdecodeMidgardTxInputCbor item $ \inp ->
      plet descBytesTerm $ \descBytes ->
        pguard (phas # eventPreRoot # item # descBytes # proof) $
          pmatch (pdecodeCanonicalSchema # descBytes) $ \desc ->
            pguard (desc.outputIndex #== inp.inputOutputIndex) $
              plet desc.address $ \addr ->
                -- `pdecodeCanonicalSchema` guarantees `pisCanonicalAddress addr`:
                -- high nibble is 6/7 (29 B) or 0..3 (57 B), odd iff script payment.
                pif
                  (pmod # (pdiv # pbyteAt addr 0 # 16) # 2 #== 1)
                  (onSome (psliceBS # 1 # 28 # addr))
                  onNone

-- All-purposes walk state transitions -----------------------------------------

-- | Walk exactly @count@ (@> 0@) items from @position@, failing if fewer remain.
ptakeSpendsExact ::
  FieldView s ->
  FieldWalkCheckpoint s ->
  Term s PInteger ->
  (Term s (PBuiltinList PData) -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
ptakeSpendsExact view position count k =
  pmatch
    ( ( pfix $ \self -> plam $ \left next offset ->
          pif
            (left #== 0)
            (pcon (PPair (pcon PNil) (pcon (PPair next offset))))
            ( pwalkNext view position {wcNext = next, wcOffset = offset} $ \item advanced ->
                pmatch (self # (left - 1) # advanced.wcNext # advanced.wcOffset) $ \(PPair rest endPos) ->
                  pcon (PPair (pconsBuiltin # pB item # rest) endPos)
            )
      )
        # count
        # position.wcNext
        # position.wcOffset
    )
    $ \(PPair items endPos) ->
      pmatch endPos $ \(PPair endNext endOff) ->
        k items position {wcNext = endNext, wcOffset = endOff}

-- | @all_purposes_scan.take_spends_batch_v1@.
ptakeSpendsBatchV1 ::
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
ptakeSpendsBatchV1 stateD resumeHash opening cpBytes countTerm refs certPolicy =
  plet countTerm $ \count ->
    pguard (0 #< count) $
      pfieldsN 4 (pconstrFields stateD) $ \case
        [cursorD, sourceIndexD, factsD, _] -> \_ ->
          pcursorResumeBodyV1 cursorD (pconstant spendInputsFieldIndex) opening cpBytes refs certPolicy $ \boundD _ view position ->
            ptakeSpendsExact view position count $ \pending advanced ->
              let nextState =
                    pconstrOf
                      0
                      [ pcursorAfterWalkV1 boundD spendInputsFieldIndex advanced
                      , sourceIndexD
                      , factsD
                      , pboolData (pwalkIsComplete advanced)
                      ]
               in pconstrOf 0 [pB resumeHash, nextState, plistToData # pending]
        _ -> \_ -> perror

{- | @all_purposes_scan.resolve_spends_v1@, passing
@(nextStateD, resumeHashD, completeBool)@ to the continuation.
-}
presolveSpendsV1 ::
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PData -> Term s PBool -> Term s r) ->
  Term s r
presolveSpendsV1 pendingSpendsD witnesses k =
  pfieldsN 3 (pconstrFields pendingSpendsD) $ \case
    [resumeHashD, stateD, pendingD] -> \_ ->
      pfieldsN 4 (pconstrFields stateD) $ \case
        [cursorD, sourceIndexD, factsD, completeD] -> \_ ->
          plet (pasByteStr # pat 3 (pconstrFields (pat 0 (pconstrFields cursorD)))) $ \eventPreRoot ->
            plet (pasByteStr # pat 0 (pconstrFields sourceIndexD)) $ \indexRoot ->
              pwithFactsV1 factsD $ \initBitmap hasProbe probeHash initReached probeOptD ->
                pmatch
                  ( ( pfix $ \self -> plam $ \bitmap reached items ws ->
                        pcaseList
                          items
                          (pguard (pisEmpty ws) (pcon (PPair bitmap reached)))
                          ( \itemD restP ->
                              pnonEmpty ws $ \wD restW ->
                                pfieldsN 3 (pconstrFields wD) $ \case
                                  [descCborD, proofD, execOptD] -> \_ ->
                                    pspendScriptHashV1
                                      eventPreRoot
                                      (pasByteStr # itemD)
                                      (pasByteStr # descCborD)
                                      (pasList # proofD)
                                      ( pguard (execOptD #== pconstant (Constr 1 [])) $
                                          self # bitmap # reached # restP # restW
                                      )
                                      ( \scriptHash ->
                                          pconstr execOptD $ \eTag eFields ->
                                            pguard (eTag #== 0) $
                                              pnonEmpty eFields $ \execD _ ->
                                                padmitWitnessV1 indexRoot hasProbe probeHash bitmap reached scriptHash execD $ \nb nr ->
                                                  self # nb # nr # restP # restW
                                      )
                                  _ -> \_ -> perror
                          )
                    )
                      # initBitmap
                      # initReached
                      # (pasList # pendingD)
                      # witnesses
                  )
                  $ \(PPair finalBitmap finalReached) ->
                    k
                      ( pconstrOf
                          0
                          [ cursorD
                          , sourceIndexD
                          , pconstrOf 0 [pI finalBitmap, probeOptD, pboolData finalReached]
                          , completeD
                          ]
                      )
                      resumeHashD
                      (pfromBoolData # completeD)
        _ -> \_ -> perror
    _ -> \_ -> perror

{- | @all_purposes_scan.open_next_v1@ specialized to opening a fixed-stride
body field (e.g. @mint_field_index@ 5 -> @required_observers_field_index@ 3),
passing @(nextStateD, completeBool)@.
-}
popenNextWalkV1 ::
  Term s PData ->
  Integer ->
  Integer ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
popenNextWalkV1 stateD prevField nextField opening refs certPolicy k =
  pfieldsN 4 (pconstrFields stateD) $ \case
    [cursorD, sourceIndexD, factsD, completeD] -> \_ ->
      pats [0, 1] (pconstrFields cursorD) $ \case
        [boundD, curFieldIdxD] ->
          pguard (pfromBoolData # completeD #&& pasInt # curFieldIdxD #== pconstant prevField) $
            pcursorInitialWalkV1 boundD nextField opening refs certPolicy $ \nextCursor complete ->
              k (pconstrOf 0 [nextCursor, sourceIndexD, factsD, pboolData complete]) complete
        _ -> perror
    _ -> \_ -> perror

-- | Common driver for @advance_mint_v1@, @advance_observers_v1@, and @advance_receive_v1@.
padvanceBodyFieldV1 ::
  Integer ->
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  ( Term s PByteString ->
    Term s PBool ->
    Term s PByteString ->
    FieldView s ->
    FieldWalkCheckpoint s ->
    Term s PInteger ->
    Term s PBool ->
    Term s PData ->
    (Term s PInteger -> Term s PBool -> FieldWalkCheckpoint s -> Term s (PPair (PPair PInteger PBool) (PPair PInteger PInteger))) ->
    Term s (PPair (PPair PInteger PBool) (PPair PInteger PInteger))
  ) ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
padvanceBodyFieldV1 fieldIndex stateD opening cpBytes witnessesTerm refs certPolicy stepWitness k =
  plet witnessesTerm $ \witnesses ->
    pguardNot (pisEmpty witnesses) $
      pfieldsN 4 (pconstrFields stateD) $ \case
        [cursorD, sourceIndexD, factsD, _] -> \_ ->
          pcursorResumeBodyV1 cursorD (pconstant fieldIndex) opening cpBytes refs certPolicy $ \boundD _ view position ->
            plet (pasByteStr # pat 0 (pconstrFields sourceIndexD)) $ \indexRoot ->
              pwithFactsV1 factsD $ \initBitmap hasProbe probeHash initReached probeOptD ->
                pmatch
                  ( ( pfix $ \self -> plam $ \bitmap reached next offset ws ->
                        pcaseList
                          ws
                          (pcon (PPair (pcon (PPair bitmap reached)) (pcon (PPair next offset))))
                          ( \wD restW ->
                              let here = position {wcNext = next, wcOffset = offset}
                               in stepWitness indexRoot hasProbe probeHash view here bitmap reached wD $ \nb nr advanced ->
                                    self # nb # nr # advanced.wcNext # advanced.wcOffset # restW
                          )
                    )
                      # initBitmap
                      # initReached
                      # position.wcNext
                      # position.wcOffset
                      # witnesses
                  )
                  $ \(PPair factsRes posRes) ->
                    pmatch factsRes $ \(PPair finalBitmap finalReached) ->
                      pmatch posRes $ \(PPair endNext endOff) ->
                        let finalPos = position {wcNext = endNext, wcOffset = endOff}
                         in plet (pwalkIsComplete finalPos) $ \complete ->
                              k
                                ( pconstrOf
                                    0
                                    [ pcursorAfterWalkV1 boundD fieldIndex finalPos
                                    , sourceIndexD
                                    , pconstrOf 0 [pI finalBitmap, probeOptD, pboolData finalReached]
                                    , pboolData complete
                                    ]
                                )
                                complete
        _ -> \_ -> perror

-- | @all_purposes_scan.advance_mint_v1@, passing @(nextStateD, completeBool)@.
padvanceMintV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
padvanceMintV1 stateD opening cpBytes witnesses refs certPolicy =
  padvanceBodyFieldV1 mintFieldIndex stateD opening cpBytes witnesses refs certPolicy $
    \indexRoot hasProbe probeHash view here bitmap reached wD cont ->
      pmintPolicyV1 view here $ \policyId advanced ->
        padmitWitnessV1 indexRoot hasProbe probeHash bitmap reached policyId wD $ \nb nr ->
          cont nb nr advanced

-- | @all_purposes_scan.advance_observers_v1@, passing @(nextStateD, completeBool)@.
padvanceObserversV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
padvanceObserversV1 stateD opening cpBytes witnesses refs certPolicy =
  padvanceBodyFieldV1 requiredObserversFieldIndex stateD opening cpBytes witnesses refs certPolicy $
    \indexRoot hasProbe probeHash view here bitmap reached wD cont ->
      pwalkNext view here $ \scriptHash advanced ->
        padmitWitnessV1 indexRoot hasProbe probeHash bitmap reached scriptHash wD $ \nb nr ->
          cont nb nr advanced

-- | @all_purposes_scan.advance_receive_v1@, passing @(nextStateD, completeBool)@.
padvanceReceiveV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
padvanceReceiveV1 stateD opening cpBytes witnesses refs certPolicy =
  padvanceBodyFieldV1 outputsFieldIndex stateD opening cpBytes witnesses refs certPolicy $
    \indexRoot hasProbe probeHash view here bitmap reached wOptD cont ->
      pnextOutputCredentialV1
        view
        here
        ( \advanced ->
            pguard (wOptD #== pconstant (Constr 1 [])) $
              cont bitmap reached advanced
        )
        ( \scriptHash advanced ->
            pconstr wOptD $ \eTag eFields ->
              pguard (eTag #== 0) $
                pnonEmpty eFields $ \execD _ ->
                  padmitWitnessV1 indexRoot hasProbe probeHash bitmap reached scriptHash execD $ \nb nr ->
                    cont nb nr advanced
        )
