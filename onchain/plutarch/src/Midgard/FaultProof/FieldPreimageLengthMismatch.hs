{-# LANGUAGE DuplicateRecordFields #-}

{- | Field-preimage-length-mismatch fault-proof family (P036): ports
@onchain/aiken/lib/midgard/fraud-proofs/field-preimage-length-mismatch/rule.ak@
and all four validators under
@onchain/aiken/validators/fraud-proofs/field-preimage-length-mismatch/@:

* @step_01.main@: either authenticates an accepted L2 transaction and writes
  @BoundSource { subject, source_cbor }@ to @step_02_accepted@, or records
  @PendingForced@ to @step_02_forced@.
* @step_02_accepted.main@: parses the canonical @L2TransactionSourceV1@ bytes
  directly (avoiding full @cbor_deserialise@), opens the claimed field preimage,
  and writes @State { subject, field_index, declared_length, actual_length }@
  to @step_03@.
* @step_02_forced.main@: opens the forced leaf against the challenged header
  either in-domain (@AuthenticateForced@) or out-of-domain
  (@AuthenticateForcedOutOfDomain@) and writes @step_03.State@.
* @step_03.main@: finalizer checking @terminal_contradiction_v1@ against
  @decisive_fault_holds_v1@.

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/field-preimage-length-mismatch/@ never decodes
any of the four spend redeemers; all written output datums match the canonical
layout, and spend redeemers are read by position (D1).
-}
module Midgard.FaultProof.FieldPreimageLengthMismatch (
  fieldPreimageLengthMismatchReasonTag,
  fieldPreimageLengthMismatchStep01,
  fieldPreimageLengthMismatchStep02Accepted,
  fieldPreimageLengthMismatchStep02Forced,
  fieldPreimageLengthMismatchStep03,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.CanonicalDecodability.Rule (pclaimedPreimage)
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep, finalizer)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenAcceptedSubjectV1Of,
  popenForcedSubjectV1,
  popenedRejectionReasonV1,
  psubjectIsCanonical,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Blake2bTrace (initialChaining256, pblake2b256CompressBlocks)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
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
import Midgard.Lib.NativeTx.Codec (pbytesAre)
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
  ValidationSourceKind (Normal),
  pdecodeNativeTxWitnessSetCompact,
 )
import Midgard.Lib.NativeTx.Compact.Source (
  NativeTxFieldPreimageLengthsV1 (..),
  pdecodeNativeTxFieldPreimageLengthsV1,
  pdecodeTxCompactViewV1Of,
 )
import Midgard.Lib.NativeTx.FieldAccess (maxTransactionAggregateFieldBytes)
import Midgard.Lib.NativeTx.FieldAccess.Views (Verified (..), fieldCount)
import Midgard.Lib.NativeTx.SerialisedData (pdataBytes)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- | Constructor index of @RejectionReasonV1.FieldPreimageLengthMismatch { field_index }@.
fieldPreimageLengthMismatchReasonTag :: Integer
fieldPreimageLengthMismatchReasonTag = 0

pfieldPreimageLengthAt :: NativeTxFieldPreimageLengthsV1 s -> Term s PInteger -> Term s PInteger
pfieldPreimageLengthAt lens fieldIdx =
  pguard (0 #<= fieldIdx #&& fieldIdx #< pconstant fieldCount) $
    pcaseInt
      fieldIdx
      [ lens.spendInputs
      , lens.referenceInputs
      , lens.outputs
      , lens.requiredObservers
      , lens.requiredSigners
      , lens.mint
      , lens.scriptWitnesses
      , lens.addressWitnesses
      , lens.redeemers
      ]

pauthenticatedLengthEvidence ::
  Verified s ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pauthenticatedLengthEvidence verified lengthsCbor claim refs certPolicy k =
  pdecodeNativeTxFieldPreimageLengthsV1 lengthsCbor $ \lens ->
    pclaimedPreimage verified claim refs certPolicy $ \fieldIdx preimage ->
      plet (plengthBS # preimage) $ \actualLen ->
        pguard (fieldIdx #< pconstant fieldCount) $
          k fieldIdx (pfieldPreimageLengthAt lens fieldIdx) actualLen

-- | @field_preimage_length_mismatch/step_01.main@.
-- Parameters: @accepted_step_02_validator_script_hash@, @forced_step_02_validator_script_hash@,
-- @computation_thread_token_policy_id@, @hub_oracle@.
fieldPreimageLengthMismatchStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
fieldPreimageLengthMismatchStep01 env = plam $ \accStep02Hash forcedStep02Hash threadPolicy hub ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \args cont ->
        pconstr args $ \argTag argFields ->
          pcaseInt
            argTag
            [ -- 0: BindAccepted { inclusion, claim: _ }
              nativeTxContinue env hub (pat 0 argFields) cont $ \ntx ->
                pguard (pisNone # ntx.move.thread.state) $
                  ntx.move.nextHash #== pasByteStr # accStep02Hash
                    #&& ntx.move.nextState
                      #== pconstrOf 0 [popenAcceptedSubjectV1Of ntx.txId ntx.view, pB ntx.source]
            , -- 1: RecordForced { input_index, output_index }
              pfieldsN 2 argFields $ \case
                [inIdxD, outIdxD] -> \_ ->
                  cont (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pguard (pisNone # move.thread.state) $
                      move.nextHash #== pasByteStr # forcedStep02Hash
                        #&& move.nextState #== pconstant (Constr 1 [])
                _ -> \_ -> perror
            ]
    )
    ctx

-- | @field_preimage_length_mismatch/step_02_accepted.main@.
-- Parameters: @step_03_validator_script_hash@, @computation_thread_token_policy_id@,
-- @field_preimage_certificate_policy_id@.
--
-- Supports two @Continue@ arms:
--
-- * Arm 0 (@AuthenticateAccepted { input_index, output_index, claim }@):
--   materialises the claimed field preimage (inline, RawUtxo, or Tier-3
--   certified including > 32,768 B) and advances to @step_03@.
-- * Arm 1 (@ProveOversizedAccepted@): resumable multi-hop Blake2b-256 self-loop
--   for arbitrarily large (> 32,768 B) committed field preimages. Starts from
--   @BoundSource@ (tag 0) with @[inIdx, outIdx, fieldIdx, totalLength, batchBytes]@,
--   self-loops on @Constr 2 [subject, fieldIdx, declLen, expectedComm, cv, cursor, totalLength]@
--   with @[inIdx, outIdx, batchBytes]@, and finishes to @step_03@ once
--   @nextCur == totalLength@ and the digest matches @expectedComm@.
fieldPreimageLengthMismatchStep02Accepted :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fieldPreimageLengthMismatchStep02Accepted = plam $ \step03HashData threadPolicy certPolicyData ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \args cont ->
        pconstr args $ \argTag argFields ->
          pnonEmpty argFields $ \inIdxD afterIn ->
            pnonEmpty afterIn $ \outIdxD restArgs ->
              cont (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                plet (pasByteStr # step03HashData) $ \step03Hash ->
                  plet
                    ( plam $ \subject fieldIdxD declLenD expectedCommD totalLenD cv0 cur0 batchBytes ->
                        plet (pasInt # totalLenD) $ \totalLen ->
                          pblake2b256CompressBlocks cv0 cur0 totalLen batchBytes $ \nextCv nextCur ->
                            pif
                              (nextCur #== totalLen)
                              ( pguard (psliceBS # 0 # 32 # nextCv #== pasByteStr # expectedCommD) $
                                  move.nextHash #== step03Hash
                                    #&& move.nextState #== pconstrOf 0 [subject, fieldIdxD, declLenD, totalLenD]
                              )
                              ( move.nextHash #== move.thread.ownHash
                                  #&& move.nextState
                                    #== pconstrOf 2 [subject, fieldIdxD, declLenD, expectedCommD, pB nextCv, pI nextCur, totalLenD]
                              )
                    )
                    $ \runBatch ->
                      pconstr move.thread.state $ \optTag optFields ->
                        pguard (optTag #== 0) $
                          pconstr (pat 0 optFields) $ \stTag stFields ->
                            pif
                              (stTag #== 0)
                              ( pfieldsN 2 stFields $ \case
                                  [subject, sourceCborD] -> \_ ->
                                    plet (pasByteStr # pat 3 (pconstrFields subject)) $ \txId ->
                                      plet (pasByteStr # sourceCborD) $ \source ->
                                        -- Canonical CBOR of L2TransactionSourceV1 { tx_id, NativeTxProofSourceV1 { ... } }
                                        pguard (psliceBS # 0 # 40 # source #== (pconstant "\xd8\x79\x9f\x58\x20" <> txId <> pconstant "\xd8\x79\x9f")) $
                                          pmatch (pdataBytes # source # 40) $ \(PPair compact afterCompact) ->
                                            pmatch (pdataBytes # source # afterCompact) $ \(PPair witnessSet afterWs) ->
                                              pmatch (pdataBytes # source # afterWs) $ \(PPair lengths end) ->
                                                pguard (plengthBS # source #== end + 2 #&& pbytesAre source end "\xff\xff") $
                                                  -- S5: BoundSource is written solely by step_01 after pverifyNativeTxProofSourceV1.
                                                  pdecodeTxCompactViewV1Of Normal compact $ \view ->
                                                    pdecodeNativeTxFieldPreimageLengthsV1 lengths $ \lens ->
                                                      pcaseInt
                                                        argTag
                                                        [ -- 0: AuthenticateAccepted { inIdx, outIdx, claim }
                                                          pnonEmpty restArgs $ \claim _ ->
                                                            pguard (move.nextHash #== step03Hash) $
                                                              pclaimedPreimage
                                                                (Verified txId view)
                                                                claim
                                                                (pasList # move.field txReferenceInputs)
                                                                (pasByteStr # certPolicyData)
                                                                $ \fieldIdx preimage ->
                                                                  pguard (fieldIdx #< pconstant fieldCount) $
                                                                    move.nextState
                                                                      #== pconstrOf
                                                                        0
                                                                        [ subject
                                                                        , pI fieldIdx
                                                                        , pI (pfieldPreimageLengthAt lens fieldIdx)
                                                                        , pI (plengthBS # preimage)
                                                                        ]
                                                        , -- 1: ProveOversizedAccepted (Start) { inIdx, outIdx, fieldIdx, totalLength, batchBytes }
                                                          pfieldsN 3 restArgs $ \case
                                                            [fieldIdxD, totalLenD, batchBytesD] -> \_ ->
                                                              pguard (pconstant maxTransactionAggregateFieldBytes #< (pasInt # totalLenD)) $
                                                                plet (pasInt # fieldIdxD) $ \fieldIdx ->
                                                                  plet (pfieldPreimageLengthAt lens fieldIdx) $ \declLen ->
                                                                    plet
                                                                      ( pif
                                                                          (fieldIdx #< 6)
                                                                          ( pcaseInt
                                                                              fieldIdx
                                                                              [ view.body.spendInputsHash
                                                                              , view.body.referenceInputsHash
                                                                              , view.body.outputsHash
                                                                              , view.body.requiredObserversHash
                                                                              , view.body.requiredSignersHash
                                                                              , view.body.mintHash
                                                                              ]
                                                                          )
                                                                          ( -- S5: witnessSet hash was verified by step_01 via pverifyNativeTxProofSourceV1.
                                                                            pdecodeNativeTxWitnessSetCompact witnessSet $ \ws ->
                                                                              pcaseInt
                                                                                (fieldIdx - 6)
                                                                                [ ws.scriptTxWitsHash
                                                                                , ws.addrTxWitsHash
                                                                                , ws.redeemerTxWitsHash
                                                                                ]
                                                                          )
                                                                      )
                                                                      $ \expectedComm ->
                                                                        runBatch
                                                                          # subject
                                                                          # fieldIdxD
                                                                          # pI declLen
                                                                          # pB expectedComm
                                                                          # totalLenD
                                                                          # pconstant initialChaining256
                                                                          # 0
                                                                          # (pasByteStr # batchBytesD)
                                                            _ -> \_ -> perror
                                                        ]
                                  _ -> \_ -> perror
                              )
                              ( pguard (stTag #== 2 #&& argTag #== 1) $
                                  pfieldsN 7 stFields $ \case
                                    [subject, fieldIdxD, declLenD, expectedCommD, cvD, cursorD, totalLenD] -> \_ ->
                                      pnonEmpty restArgs $ \batchBytesD _ ->
                                        runBatch
                                          # subject
                                          # fieldIdxD
                                          # declLenD
                                          # expectedCommD
                                          # totalLenD
                                          # (pasByteStr # cvD)
                                          # (pasInt # cursorD)
                                          # (pasByteStr # batchBytesD)
                                    _ -> \_ -> perror
                              )
    )
    ctx

-- | @field_preimage_length_mismatch/step_02_forced.main@.
-- Parameters: @step_03_validator_script_hash@, @computation_thread_token_policy_id@,
-- @field_preimage_certificate_policy_id@.
--
-- Supports three @Continue@ arms:
--
-- * Arm 1 (@AuthenticateForced@): materialises the claimed field preimage and
--   advances to @step_03@ (allowing Dir-A, exact Dir-B, later-field Dir-B, or
--   later-phase Dir-B compound faults).
-- * Arm 2 (@AuthenticateForcedOutOfDomain@): rejects an out-of-range
--   @FieldPreimageLengthMismatch(field_index)@ refusal.
-- * Arm 3 (@ProveOversizedForced@): resumable multi-hop Blake2b-256 self-loop
--   for arbitrarily large (> 32,768 B) forced-tx committed field preimages.
fieldPreimageLengthMismatchStep02Forced :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fieldPreimageLengthMismatchStep02Forced = plam $ \step03HashData threadPolicy certPolicyData ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \args cont ->
        pconstr args $ \argTag argFields ->
          plet (pasByteStr # step03HashData) $ \step03Hash ->
            let allowForcedDirB subject fieldIdx fieldIdxD =
                  pif
                    (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
                    ( plet (popenedRejectionReasonV1 # subject) $ \reason ->
                        reason #== pconstrOf fieldPreimageLengthMismatchReasonTag [fieldIdxD]
                          #|| pinvert (pleafAdmitsPhase subject (pconstant True) 0)
                          #|| pconstr reason (\rTag rFs -> rTag #== pconstant fieldPreimageLengthMismatchReasonTag #&& fieldIdx #< pasInt # pat 0 rFs)
                    )
                    (pconstant True)
                expectPending move k =
                  pguard (move.nextHash #== step03Hash) $
                    pconstr move.thread.state $ \optTag optFields ->
                      pguard (optTag #== 0) $
                        pconstr (pat 0 optFields) $ \stTag _ ->
                          pguard (stTag #== 1) k
             in pif
                  (argTag #== 1)
                  ( -- 1: AuthenticateForced { input_index, output_index, header, membership, claim }
                    pfieldsN 5 argFields $ \case
                      [inIdxD, outIdxD, header, membership, claim] -> \_ ->
                        cont (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                          expectPending move $
                            popenForcedSubjectV1 move.thread.name header membership $ \subject view ->
                              plet (pasByteStr # pat 3 (pconstrFields subject)) $ \txId ->
                                plet (pasByteStr # pat 2 (pconstrFields (pat 1 (pconstrFields (pat 2 (pconstrFields membership)))))) $ \lengths ->
                                  pauthenticatedLengthEvidence
                                    (Verified txId view)
                                    lengths
                                    claim
                                    (pasList # move.field txReferenceInputs)
                                    (pasByteStr # certPolicyData)
                                    $ \fieldIdx declLen actLen ->
                                      plet (pI fieldIdx) $ \fieldIdxD ->
                                        pguard
                                          (allowForcedDirB subject fieldIdx fieldIdxD)
                                          (move.nextState #== pconstrOf 0 [subject, fieldIdxD, pI declLen, pI actLen])
                      _ -> \_ -> perror
                  )
                  ( pif
                      (argTag #== 2)
                      ( -- 2: AuthenticateForcedOutOfDomain { input_index, output_index, header, membership }
                        pfieldsN 4 argFields $ \case
                          [inIdxD, outIdxD, header, membership] -> \_ ->
                            cont (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                              expectPending move $
                                popenForcedSubjectV1 move.thread.name header membership $ \subject _ ->
                                  pconstr (popenedRejectionReasonV1 # subject) $ \rTag rFields ->
                                    pguard (rTag #== pconstant fieldPreimageLengthMismatchReasonTag) $
                                      plet (pat 0 rFields) $ \fieldIdxD ->
                                        plet (pasInt # fieldIdxD) $ \fieldIdx ->
                                          pguard (fieldIdx #< 0 #|| pconstant fieldCount #<= fieldIdx) $
                                            move.nextState #== pconstrOf 0 [subject, fieldIdxD, pconstant (I 0), pconstant (I 0)]
                          _ -> \_ -> perror
                      )
                      ( -- 3: ProveOversizedForced (Start from PendingForced tag 1, Step on Streaming tag 2)
                        pguard (argTag #== 3) $
                          pnonEmpty argFields $ \inIdxD afterIn ->
                            pnonEmpty afterIn $ \outIdxD restArgs ->
                              cont (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                                plet
                                  ( plam $ \subject fieldIdxD declLenD expectedCommD totalLenD cv0 cur0 batchBytes ->
                                      plet (pasInt # totalLenD) $ \totalLen ->
                                        pblake2b256CompressBlocks cv0 cur0 totalLen batchBytes $ \nextCv nextCur ->
                                          pif
                                            (nextCur #== totalLen)
                                            ( pguard (psliceBS # 0 # 32 # nextCv #== pasByteStr # expectedCommD) $
                                                move.nextHash #== step03Hash
                                                  #&& move.nextState #== pconstrOf 0 [subject, fieldIdxD, declLenD, totalLenD]
                                            )
                                            ( move.nextHash #== move.thread.ownHash
                                                #&& move.nextState
                                                  #== pconstrOf 2 [subject, fieldIdxD, declLenD, expectedCommD, pB nextCv, pI nextCur, totalLenD]
                                            )
                                  )
                                  $ \runBatch ->
                                    pconstr move.thread.state $ \optTag optFields ->
                                      pguard (optTag #== 0) $
                                        pconstr (pat 0 optFields) $ \stTag stFields ->
                                          pif
                                            (stTag #== 1)
                                            ( -- Start: [header, membership, fieldIdx, totalLength, batchBytes]
                                              pfieldsN 5 restArgs $ \case
                                                [header, membership, fieldIdxD, totalLenD, batchBytesD] -> \_ ->
                                                  pguard (pconstant maxTransactionAggregateFieldBytes #< pasInt # totalLenD) $
                                                    popenForcedSubjectV1 move.thread.name header membership $ \subject view ->
                                                      plet (pasInt # fieldIdxD) $ \fieldIdx ->
                                                        pguard (allowForcedDirB subject fieldIdx fieldIdxD) $
                                                          let srcFields = pconstrFields (pat 1 (pconstrFields (pat 2 (pconstrFields membership))))
                                                           in plet (pasByteStr # pat 1 srcFields) $ \witnessSet ->
                                                                plet (pasByteStr # pat 2 srcFields) $ \lengths ->
                                                                  pdecodeNativeTxFieldPreimageLengthsV1 lengths $ \lens ->
                                                                    plet (pfieldPreimageLengthAt lens fieldIdx) $ \declLen ->
                                                                      plet
                                                                        ( pif
                                                                            (fieldIdx #< 6)
                                                                            ( pcaseInt
                                                                                fieldIdx
                                                                                [ view.body.spendInputsHash
                                                                                , view.body.referenceInputsHash
                                                                                , view.body.outputsHash
                                                                                , view.body.requiredObserversHash
                                                                                , view.body.requiredSignersHash
                                                                                , view.body.mintHash
                                                                                ]
                                                                            )
                                                                            ( pdecodeNativeTxWitnessSetCompact witnessSet $ \ws ->
                                                                                pcaseInt
                                                                                  (fieldIdx - 6)
                                                                                  [ ws.scriptTxWitsHash
                                                                                  , ws.addrTxWitsHash
                                                                                  , ws.redeemerTxWitsHash
                                                                                  ]
                                                                            )
                                                                        )
                                                                        $ \expectedComm ->
                                                                          runBatch
                                                                            # subject
                                                                            # fieldIdxD
                                                                            # pI declLen
                                                                            # pB expectedComm
                                                                            # totalLenD
                                                                            # pconstant initialChaining256
                                                                            # 0
                                                                            # (pasByteStr # batchBytesD)
                                                _ -> \_ -> perror
                                            )
                                            ( -- Step: [batchBytes]
                                              pguard (stTag #== 2) $
                                                pfieldsN 7 stFields $ \case
                                                  [subject, fieldIdxD, declLenD, expectedCommD, cvD, cursorD, totalLenD] -> \_ ->
                                                    pnonEmpty restArgs $ \batchBytesD _ ->
                                                      runBatch
                                                        # subject
                                                        # fieldIdxD
                                                        # declLenD
                                                        # expectedCommD
                                                        # totalLenD
                                                        # (pasByteStr # cvD)
                                                        # (pasInt # cursorD)
                                                        # (pasByteStr # batchBytesD)
                                                  _ -> \_ -> perror
                                            )
                      )
                  )
    )
    ctx

-- | @field_preimage_length_mismatch/step_03.main@.
-- Parameters: @fraud_proof_token_policy_id@, @fraud_proof_token_address@,
-- @computation_thread_token_policy_id@.
fieldPreimageLengthMismatchStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fieldPreimageLengthMismatchStep03 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) $
      pfieldsN 4 (pconstrFields (pat 0 optFields)) $ \case
        [subjectD, fieldIdxD, declD, actD] -> \_ ->
          pguard (psubjectIsCanonical # subjectD) $
            plet (pasInt # fieldIdxD) $ \fieldIdx ->
              plet
                ( pif
                    (fieldIdx #< 0 #|| pconstant fieldCount #<= fieldIdx)
                    (pconstant False)
                    ( plet (pasInt # declD) $ \decl ->
                        plet (pasInt # actD) $ \act ->
                          pguard (0 #<= decl #&& 0 #<= act) (decl #/= act)
                    )
                )
                $ \faultHolds ->
                  pif
                    (pasInt # pat 1 (pconstrFields subjectD) #== pconstant directionWrongfulRejection)
                    ( plet (popenedRejectionReasonV1 # subjectD) $ \reason ->
                        pif
                          (reason #== pconstrOf fieldPreimageLengthMismatchReasonTag [fieldIdxD])
                          (pinvert faultHolds)
                          ( faultHolds
                              #&& ( pinvert (pleafAdmitsPhase subjectD (pconstant True) 0)
                                      #|| pconstr reason (\rTag rFs -> rTag #== pconstant fieldPreimageLengthMismatchReasonTag #&& fieldIdx #< pasInt # pat 0 rFs)
                                  )
                          )
                    )
                    faultHolds
        _ -> \_ -> perror
