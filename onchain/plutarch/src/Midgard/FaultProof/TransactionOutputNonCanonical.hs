{-# LANGUAGE DuplicateRecordFields #-}

{- | Transaction-output-non-canonical fault-proof family (P062):
ports @onchain/aiken/lib/midgard/fraud-proofs/transaction-output-non-canonical/rule.ak@
and all five validators under
@onchain/aiken/validators/fraud-proofs/transaction-output-non-canonical/@:

* @step_01.main@: opens an accepted or forced @VerdictSubjectV1@ and binds
  @output_index@ into @BoundOutputV1@.
* @step_02.main@: opens field 2 (walked or grammar-certified); either certifies
  coordinate absence and routes @absent_output_state_v1@ to @step_04@, or
  commits the output's length, hash and 4,095-byte chunk hashes into
  @OutputScanStateV1@ and routes to @step_03@.
* @step_03.main@: advances the resumable ledger-output envelope scan one step
  per transaction; loops to self while scanning, routes canonical outputs with
  an inline datum to @step_03_datum@, and routes non-canonical or datum-less
  canonical outputs to @step_04@.
* @step_03_datum.main@: advances the resumable canonical Plutus Data stream over
  the inline datum span with a revealed stack authenticated against
  @stack_root@; loops to self on pause and routes canonical/non-canonical
  terminals to @step_04@.
* @step_04.main@: closes the thread into a fraud-proof token when the terminal
  outcome contradicts the subject's direction.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/transaction-output-non-canonical/@
decodes only the step datums (@BoundOutputV1@, @OutputScanStateV1@,
@DatumScanStateV1@), never any of the five spend redeemers. Every written output
datum matches the canonical constructor and field layout exactly, and every
spend redeemer is read by position (D1).
-}
module Midgard.FaultProof.TransactionOutputNonCanonical (
  -- * Constants
  maxOutputBytes,
  outcomeScanning,
  outcomeCanonical,
  outcomeNonCanonical,
  outcomeAbsent,
  scanChunkBytes,
  scanWindowBytes,
  outputNonCanonicalReasonTag,

  -- * Rule helpers (also reused by @min_ada@)
  pbindOutputV1,
  pabsentOutputStateV1,
  pinitialScanV1,
  pstateIsWellFormedV1,
  pterminalContradictionStateV1,

  -- * Validators
  transactionOutputNonCanonicalStep01,
  transactionOutputNonCanonicalStep02,
  transactionOutputNonCanonicalStep03,
  transactionOutputNonCanonicalStep03Datum,
  transactionOutputNonCanonicalStep04,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  outputsFieldIndex,
  popenedCertifiedFieldItem,
  popenedCertifiedFieldItemCount,
 )
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase, pnetworkOrderContext)
import Midgard.FaultProof.Step (Move (..), finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  popenedRejectionReasonV1,
  psubjectIsCanonical,
  pterminalContradictionV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.CanonicalPlutusData (emptyStackRoot, prunV1, pstackRoot)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropList,
  pfieldsN,
  pguard,
  pinvert,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Scan (
  PScanControl,
  pcontrolIsWellFormed,
  pfinishWellFormed,
  pfromControlData,
  pstepWellFormed,
  pterminalIsExactWellFormed,
  ptoControlData,
  stageOptionalField,
 )
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))

-- Constants -------------------------------------------------------------------

maxOutputBytes, outcomeScanning, outcomeCanonical, outcomeNonCanonical, outcomeAbsent :: Integer
maxOutputBytes = 16_384
outcomeScanning = 0
outcomeCanonical = 1
outcomeNonCanonical = 2
outcomeAbsent = 3

scanChunkBytes, scanWindowBytes :: Integer
scanChunkBytes = 4_095
scanWindowBytes = 8_190

-- | Constructor index of @RejectionReasonV1.OutputNonCanonical { output_index }@.
outputNonCanonicalReasonTag :: Integer
outputNonCanonicalReasonTag = 25

-- | Compile-time @Data@ encoding of @ledger_output_scan_v1.initial_control_v1()@.
initialControlData :: Data
initialControlData =
  Constr
    0
    [ I 1
    , I 0
    , I 0
    , I 0
    , I 0
    , B ""
    , I 0
    , I 0
    , I 0
    , I 0
    , I 0
    , B ""
    , B ""
    , B ""
    , I 0
    , List []
    , I (-1)
    , I 0
    , I 0
    , I (-1)
    , I (-1)
    , I (-1)
    , I 0
    ]

-- Shared helpers --------------------------------------------------------------

pminInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminInt a b = plet a $ \a' -> plet b $ \b' -> pif (a' #< b') a' b'

pchunkAt ::
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pchunkAt idx hashes k =
  pguard (0 #<= idx) $
    pnonEmpty (pif (idx #== 0) hashes (pdropList # idx # hashes)) k

{- | Verify @window@'s length and 1- or 2-chunk blake2b-256 digests against
@chunkHashes@ starting at @chunkIndex@.
-}
pverifyWindow ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PBool
pverifyWindow chunkHashes chunkIndex currentLength nextLength window =
  plet (currentLength + nextLength) $ \windowLength ->
    plengthBS # window #== windowLength
      #&& pchunkAt chunkIndex chunkHashes
        ( \currHashD afterCurr ->
            pif
              (nextLength #== 0)
              (pblake2b_256 # window #== pasByteStr # currHashD)
              ( pblake2b_256 # (psliceBS # 0 # currentLength # window) #== pasByteStr # currHashD
                  #&& pnonEmpty
                    afterCurr
                    ( \nextHashD _ ->
                        pblake2b_256 # (psliceBS # currentLength # nextLength # window) #== pasByteStr # nextHashD
                    )
              )
        )

-- | Single-pass check that @hashes@ has exact length @remaining@ and every element is 32 bytes.
pvalidChunkHashes :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pvalidChunkHashes = phoistAcyclic $ pfix $ \self -> plam $ \remaining hashes ->
  pcaseList
    hashes
    (remaining #== 0)
    ( \h rest ->
        0 #< remaining
          #&& plengthBS # (pasByteStr # h) #== 32
          #&& self # (remaining - 1) # rest
    )

-- | Common well-formedness checks of @OutputScanStateV1@ (all fields except @outcome@).
pcoreWellFormed ::
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PScanControl ->
  Term s PBool
pcoreWellFormed subjectD outputIndex itemLength itemHash chunkHashes control =
  psubjectIsCanonical # subjectD
    #&& 0 #<= outputIndex
    #&& 0 #<= itemLength
    #&& itemLength #<= pconstant maxOutputBytes
    #&& plengthBS # itemHash #== 32
    #&& pvalidChunkHashes # (pdiv # (itemLength + pconstant (scanChunkBytes - 1)) # pconstant scanChunkBytes) # chunkHashes
    #&& pcontrolIsWellFormed # control

-- | @chunk_hashes_v1(item, offset, total)@ for multi-chunk items (@itemLength > 4095@).
pchunkHashes :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PData)
pchunkHashes = phoistAcyclic $ plam $ \item total ->
  pfix $ \self -> plam $ \offset ->
    pif
      (total #<= offset)
      (pcon PNil)
      ( pconsBuiltin
          # pforgetData (pdata (pblake2b_256 # (psliceBS # offset # pconstant scanChunkBytes # item)))
          # (self # (offset + pconstant scanChunkBytes))
      )

{- | Whether a canonical forced-rejection @subject@ cites a rejection reason
strictly AFTER @OutputNonCanonical(outputIndex)@ in the L2 validation machine:
any Phase 9..12 reason, or a Phase 8 reason that runs strictly after
@OutputNonCanonical(outputIndex)@.
-}
pisAfterOutputNonCanonical :: Term s (PData :--> PInteger :--> PBool :--> PBool)
pisAfterOutputNonCanonical = phoistAcyclic $ plam $ \subject outputIndex bodyMismatch ->
  pinvert (pleafAdmitsPhase subject bodyMismatch 8)
    #|| pconstr
      (popenedRejectionReasonV1 # subject)
      ( \rTag rFs ->
          pif
            (rTag #== pconstant outputNonCanonicalReasonTag)
            (outputIndex #< pasInt # pnonEmpty rFs const)
            ( pif
                (26 #<= rTag #&& rTag #<= 29)
                (outputIndex #<= pasInt # pnonEmpty rFs const)
                ( pif
                    (rTag #== 48)
                    ( pnonEmpty rFs $ \kindD afterKind ->
                        pasInt # kindD #== 1 #&& outputIndex #<= pasInt # pnonEmpty afterKind const
                    )
                    ( pif
                        (rTag #== 5)
                        (pinvert bodyMismatch #&& outputIndex #== 0)
                        ((30 #<= rTag #&& rTag #<= 34) #|| rTag #== 47)
                    )
                )
            )
      )

-- Rule functions --------------------------------------------------------------

{- | @bind_output_v1(subject, output_index)@ with @body_network_mismatch@ context:
binds exact @OutputNonCanonical { output_index }@ on wrongful rejection (any
coordinate), a strictly later compound-fault reason (requiring @output_index >= 0@),
or any @output_index >= 0@ on wrongful acceptance.
-}
pbindOutputWithContextV1 :: Term s (PData :--> PData :--> PBool :--> PData)
pbindOutputWithContextV1 = phoistAcyclic $ plam $ \subject outputIndexD bodyMismatch ->
  plet (pasInt # outputIndexD) $ \outputIndex ->
    pguard
      ( pif
          (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
          ( popenedRejectionReasonV1 # subject #== pconstrOf outputNonCanonicalReasonTag [outputIndexD]
              #|| (0 #<= outputIndex #&& pisAfterOutputNonCanonical # subject # outputIndex # bodyMismatch)
          )
          (0 #<= outputIndex)
      )
      (pconstrOf 0 [subject, outputIndexD])

{- | @bind_output_v1(subject, output_index)@ assuming no body network mismatch. -}
pbindOutputV1 :: Term s (PData :--> PData :--> PData)
pbindOutputV1 = phoistAcyclic $ plam $ \subject outputIndexD ->
  pbindOutputWithContextV1 # subject # outputIndexD # pconstant False

-- | @absent_output_state_v1(bound)@ given @bound.subject@ and @bound.output_index@.
pabsentOutputStateV1 :: Term s PData -> Term s PData -> Term s PData
pabsentOutputStateV1 subject outputIndexD =
  pforgetData $
    pconstrBuiltin
      # 0
      # ( pconsBuiltin
            # subject
            # ( pconsBuiltin
                  # outputIndexD
                  # pconstant @(PBuiltinList PData) [I 0, B "", List [], initialControlData, I outcomeAbsent]
              )
        )

-- | @initial_scan_v1(bound, item)@ given @bound.subject@, @bound.output_index@, and @item@.
pinitialScanV1 :: Term s (PData :--> PData :--> PByteString :--> PData)
pinitialScanV1 = phoistAcyclic $ plam $ \subject outputIndexD item ->
  plet (plengthBS # item) $ \itemLength ->
    pguard (itemLength #<= pconstant maxOutputBytes) $
      plet (pforgetData (pdata (pblake2b_256 # item))) $ \itemHashD ->
        plet
          ( pif
              (itemLength #== 0)
              (pcon PNil)
              ( pif
                  (itemLength #<= pconstant scanChunkBytes)
                  (pconsBuiltin # itemHashD # pcon PNil)
                  (pchunkHashes # item # itemLength # 0)
              )
          )
          $ \chunkHashes ->
            pforgetData $
              pconstrBuiltin
                # 0
                # ( pconsBuiltin
                      # subject
                      # ( pconsBuiltin
                            # outputIndexD
                            # ( pconsBuiltin
                                  # pforgetData (pdata itemLength)
                                  # ( pconsBuiltin
                                        # itemHashD
                                        # (pconsBuiltin # (plistData # chunkHashes) # pconstant @(PBuiltinList PData) [initialControlData, I outcomeScanning])
                                    )
                              )
                        )
                  )

-- | @state_is_well_formed_v1(state)@.
pstateIsWellFormedV1 :: Term s (PData :--> PBool)
pstateIsWellFormedV1 = phoistAcyclic $ plam $ \state ->
  pfieldsN 7 (pconstrFields state) $ \case
    [subjectD, outputIndexD, itemLengthD, itemHashD, chunkHashesD, controlD, outcomeD] -> \_ ->
      plet (pasInt # itemLengthD) $ \itemLength ->
        plet (pfromControlData controlD) $ \control ->
          plet (pasInt # outcomeD) $ \outcome ->
            pcoreWellFormed subjectD (pasInt # outputIndexD) itemLength (pasByteStr # itemHashD) (pasList # chunkHashesD) control
              #&& pif
                (outcome #== pconstant outcomeCanonical)
                (pterminalIsExactWellFormed # control # itemLength)
                (outcome #== pconstant outcomeScanning #|| outcome #== pconstant outcomeNonCanonical)
    _ -> \_ -> perror

{- | Core of @advance_scan_v1@: when @checkWellFormed@ is @True@, validates
@state_is_well_formed_v1@ before advancing; when @False@, assumes the caller
already validated well-formedness in the same transaction (e.g. steps 2..4 of
@min_ada@'s scan batch). Continuation receives @(nextControlMaybe, mkScan)@
where @mkScan@ rebuilds @OutputScanStateV1@ with updated @(controlD, outcomeD)@.
-}
padvanceScanCore ::
  Bool ->
  Term s PData ->
  -- | window @Data@ (unwrapped only when a byte-reading step runs)
  Term s PData ->
  -- | non-canonical (scan failed): receives rebuilt terminal @OutputScanStateV1@
  (Term s PData -> Term s r) ->
  -- | canonical terminal: receives @(nextScan, nextControl)@
  (Term s PData -> Term s PScanControl -> Term s r) ->
  -- | still scanning: receives rebuilt @OutputScanStateV1@
  (Term s PData -> Term s r) ->
  Term s r
padvanceScanCore checkWellFormed state windowD onNonCanon onCanon onScanning =
  pfieldsN 7 (pconstrFields state) $ \case
    [subjectD, outputIndexD, itemLengthD, itemHashD, chunkHashesD, controlD, outcomeD] -> \_ ->
      plet (pasInt # itemLengthD) $ \itemLength ->
        plet (pasList # chunkHashesD) $ \chunkHashes ->
          plet (pfromControlData controlD) $ \control ->
            let wfOk =
                  if checkWellFormed
                    then
                      pasInt # outcomeD #== pconstant outcomeScanning
                        #&& pcoreWellFormed subjectD (pasInt # outputIndexD) itemLength (pasByteStr # itemHashD) chunkHashes control
                    else pasInt # outcomeD #== pconstant outcomeScanning
             in pguard wfOk $
                  plet (plam $ \ctrlD outD -> pconstrOf 0 [subjectD, outputIndexD, itemLengthD, itemHashD, chunkHashesD, ctrlD, outD]) $ \mkScan ->
                    pnonEmpty (pto control) $ \_ after0 ->
                      pnonEmpty after0 $ \stageD after1 ->
                        pnonEmpty after1 $ \cursorD _ ->
                          plet (pasInt # stageD) $ \stage ->
                            plet (pasInt # cursorD) $ \cursor ->
                              let nextMaybe =
                                    pif
                                      (stage #== pconstant stageOptionalField #&& cursor #== itemLength)
                                      (pfinishWellFormed # control # itemLength)
                                      ( pif
                                          (cursor #< itemLength)
                                          ( plet (pdiv # cursor # pconstant scanChunkBytes) $ \chunkIndex ->
                                              plet (chunkIndex * pconstant scanChunkBytes) $ \chunkStart ->
                                                plet (itemLength - chunkStart) $ \remAfterStart ->
                                                  plet (pminInt (pconstant scanChunkBytes) remAfterStart) $ \currentLength ->
                                                    plet (remAfterStart - currentLength) $ \remAfterCurr ->
                                                      plet
                                                        ( pif
                                                            (stage #<= pconstant stageOptionalField #&& 0 #< remAfterCurr)
                                                            (pminInt (pconstant scanChunkBytes) remAfterCurr)
                                                            0
                                                        )
                                                        $ \nextLength ->
                                                          plet (pasByteStr # windowD) $ \window ->
                                                            pguard (pverifyWindow chunkHashes chunkIndex currentLength nextLength window) $
                                                              pstepWellFormed # control # itemLength # window # (cursor - chunkStart)
                                          )
                                          (pcon PNothing)
                                      )
                               in pmatch nextMaybe $ \case
                                    PNothing -> onNonCanon (mkScan # controlD # pconstant (I outcomeNonCanonical))
                                    PJust nextControl ->
                                      pif
                                        (pterminalIsExactWellFormed # nextControl # itemLength)
                                        (onCanon (mkScan # ptoControlData nextControl # pconstant (I outcomeCanonical)) nextControl)
                                        (onScanning (mkScan # ptoControlData nextControl # pconstant (I outcomeScanning)))
    _ -> \_ -> perror

-- | @terminal_contradiction_v1(state)@ for @OutputScanStateV1@.
pterminalContradictionStateV1 :: Term s (PData :--> PBool)
pterminalContradictionStateV1 = phoistAcyclic $ plam $ \state ->
  pfieldsN 7 (pconstrFields state) $ \case
    [subjectD, outputIndexD, itemLengthD, itemHashD, chunkHashesD, controlD, outcomeD] -> \_ ->
      plet (pasInt # outcomeD) $ \outcome ->
        plet (pconstrOf outputNonCanonicalReasonTag [outputIndexD]) $ \exactReason ->
          pif
            (outcome #== pconstant outcomeAbsent)
            ( pterminalContradictionV1 # subjectD # pconstant False
                #&& popenedRejectionReasonV1 # subjectD #== exactReason
            )
            ( plet (pasInt # itemLengthD) $ \itemLength ->
                plet (pfromControlData controlD) $ \control ->
                  plet (pasInt # outputIndexD) $ \outputIndex ->
                    pguard
                      ( pcoreWellFormed subjectD outputIndex itemLength (pasByteStr # itemHashD) (pasList # chunkHashesD) control
                          #&& pif
                            (outcome #== pconstant outcomeCanonical)
                            (pterminalIsExactWellFormed # control # itemLength)
                            (outcome #== pconstant outcomeNonCanonical)
                      )
                      ( plet (outcome #== pconstant outcomeNonCanonical) $ \isNonCanon ->
                          pif
                            (pasInt # pat 1 (pconstrFields subjectD) #== pconstant directionWrongfulAcceptance)
                            isNonCanon
                            ( pif
                                (popenedRejectionReasonV1 # subjectD #== exactReason)
                                (pinvert isNonCanon)
                                (isNonCanon #&& pisAfterOutputNonCanonical # subjectD # outputIndex # pconstant False)
                            )
                      )
            )
    _ -> \_ -> perror

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/transaction_output_non_canonical/step_01.main@.
Parameters, in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
transactionOutputNonCanonicalStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transactionOutputNonCanonicalStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  psubjectStep01
    env
    False
    step02Hash
    threadPolicy
    hub
    (\src -> pbindOutputWithContextV1 # src.ssSubject # pat 0 src.ssExtraArgs # pnetworkOrderContext src.ssView.body src.ssHeaderFields)
    ctx

{- | @fraud_proofs/transaction_output_non_canonical/step_02.main@.
Parameters, in blueprint order: @step_03_validator_script_hash@,
@step_04_validator_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@, @field_grammar_certificate_policy_id@.
-}
transactionOutputNonCanonicalStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
transactionOutputNonCanonicalStep02 = plam $ \step03HashData step04HashData threadPolicy certPolicyData grammarPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest bound move ->
        pfieldsN 3 rest $ \case
          [opening, grammarRefD, coordAbsentD] -> \_ ->
            pats [0, 1] (pconstrFields bound) $ \case
              [subject, boundOutputIndexD] ->
                pats [2, 3] (pconstrFields subject) $ \case
                  [kindD, txIdD] ->
                    plet (pasInt # boundOutputIndexD) $ \boundOutputIndex ->
                      plet (pasList # move.field txReferenceInputs) $ \refs ->
                        plet (pasByteStr # certPolicyData) $ \certPolicy ->
                          plet (pasByteStr # grammarPolicyData) $ \grammarPolicy ->
                            let anchor = BodyAnchor (pasByteStr # txIdD) (pasInt # kindD)
                             in pif
                                  (pfromBoolData # coordAbsentD)
                                  ( pguard
                                      ( boundOutputIndex #< 0
                                          #|| popenedCertifiedFieldItemCount
                                            opening
                                            anchor
                                            (pconstant outputsFieldIndex)
                                            grammarRefD
                                            refs
                                            certPolicy
                                            grammarPolicy
                                          #<= boundOutputIndex
                                      )
                                      ( move.nextHash #== pasByteStr # step04HashData
                                          #&& move.nextState #== pabsentOutputStateV1 subject boundOutputIndexD
                                      )
                                  )
                                  ( plet
                                      ( pinitialScanV1
                                          # subject
                                          # boundOutputIndexD
                                          # popenedCertifiedFieldItem
                                            opening
                                            anchor
                                            (pconstant outputsFieldIndex)
                                            boundOutputIndex
                                            grammarRefD
                                            refs
                                            certPolicy
                                            grammarPolicy
                                      )
                                      $ \scanState ->
                                        move.nextHash #== pasByteStr # step03HashData
                                          #&& move.nextState #== scanState
                                  )
                  _ -> perror
              _ -> perror
          _ -> error "pfieldsN 3 binds three fields"
    )
    ctx

{- | @fraud_proofs/transaction_output_non_canonical/step_03.main@.
Parameters, in blueprint order: @step_03_datum_validator_script_hash@,
@step_04_validator_script_hash@, @computation_thread_token_policy_id@.
-}
transactionOutputNonCanonicalStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transactionOutputNonCanonicalStep03 = plam $ \step03DatumHashData step04HashData threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest state move ->
        plet (plam $ \target expected -> move.nextHash #== target #&& move.nextState #== expected) $ \routeTo ->
          padvanceScanCore
            True
            state
            (pat 0 rest)
            (\nonCanonScan -> routeTo # (pasByteStr # step04HashData) # nonCanonScan)
            ( \canonScan nextControl ->
                plet (pat 16 (pto nextControl)) $ \datumOffsetD ->
                  pif
                    (0 #<= pasInt # datumOffsetD)
                    ( routeTo
                        # (pasByteStr # step03DatumHashData)
                        # pconstrOf 0 [canonScan, datumOffsetD, pconstant (B emptyStackRoot)]
                    )
                    (routeTo # (pasByteStr # step04HashData) # canonScan)
            )
            (\scanningScan -> routeTo # move.thread.ownHash # scanningScan)
    )
    ctx

{- | @fraud_proofs/transaction_output_non_canonical/step_03_datum.main@.
Parameters, in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@.
-}
transactionOutputNonCanonicalStep03Datum :: Term s (PData :--> PData :--> PData :--> PUnit)
transactionOutputNonCanonicalStep03Datum = plam $ \step04HashData threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest datumState move ->
        pfieldsN 4 rest $ \case
          [windowD, revealedD, tailRootD, nodeBudgetD] -> \_ ->
            pats [0, 1, 2] (pconstrFields datumState) $ \case
              [scanD, cursorD, stackRootD] ->
                plet (pasList # revealedD) $ \revealed ->
                  plet (pasByteStr # tailRootD) $ \tailRoot ->
                    pguard (pstackRoot # revealed # tailRoot #== pasByteStr # stackRootD) $
                      pfieldsN 6 (pconstrFields scanD) $ \case
                        [subjectD, outputIndexD, itemLengthD, itemHashD, chunkHashesD, controlD] -> \_ ->
                          pnonEmpty (pdropList # 16 # pconstrFields controlD) $ \datumStartD afterStart ->
                            plet (pasInt # datumStartD) $ \datumStart ->
                              plet (datumStart + pasInt # pat 0 afterStart) $ \datumEnd ->
                                plet (pasInt # itemLengthD) $ \itemLength ->
                                  plet (pasInt # cursorD) $ \cursor ->
                                    plet (pdiv # pminInt cursor (itemLength - 1) # pconstant scanChunkBytes) $ \chunkIndex ->
                                      plet (chunkIndex * pconstant scanChunkBytes) $ \base ->
                                        plet (itemLength - base) $ \remAfterBase ->
                                          plet (pminInt (pconstant scanChunkBytes) remAfterBase) $ \currentLength ->
                                            plet (base + currentLength) $ \currentEnd ->
                                              plet
                                                ( pif
                                                    (currentEnd #< datumEnd)
                                                    (pminInt (pconstant scanChunkBytes) (itemLength - currentEnd))
                                                    0
                                                )
                                                $ \nextLength ->
                                                  plet (pasByteStr # windowD) $ \window ->
                                                    pguard (pverifyWindow (pasList # chunkHashesD) chunkIndex currentLength nextLength window) $
                                                      plet (datumEnd #<= currentEnd + nextLength) $ \full ->
                                                        plet (datumEnd - base) $ \datumEndRel ->
                                                          plet
                                                            ( pif
                                                                (full #&& datumEndRel #< currentLength + nextLength)
                                                                (psliceBS # 0 # datumEndRel # window)
                                                                window
                                                            )
                                                            $ \bytes ->
                                                              plet (plam $ \target expected -> move.nextHash #== target #&& move.nextState #== expected) $ \routeTo ->
                                                                prunV1
                                                                  bytes
                                                                  full
                                                                  (datumStart - base)
                                                                  (cursor - base)
                                                                  revealed
                                                                  tailRoot
                                                                  (pasInt # nodeBudgetD)
                                                                  (routeTo # (pasByteStr # step04HashData) # scanD)
                                                                  ( routeTo
                                                                      # (pasByteStr # step04HashData)
                                                                      # pconstrOf 0 [subjectD, outputIndexD, itemLengthD, itemHashD, chunkHashesD, controlD, pconstant (I outcomeNonCanonical)]
                                                                  )
                                                                  ( \offset frames _left ->
                                                                      routeTo
                                                                        # move.thread.ownHash
                                                                        # pconstrOf
                                                                          0
                                                                          [ scanD
                                                                          , pforgetData (pdata (base + offset))
                                                                          , pforgetData (pdata (pstackRoot # frames # tailRoot))
                                                                          ]
                                                                  )
                        _ -> \_ -> perror
              _ -> perror
          _ -> error "pfieldsN 4 binds four fields"
    )
    ctx

{- | @fraud_proofs/transaction_output_non_canonical/step_04.main@.
Parameters, in blueprint order: @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @computation_thread_token_policy_id@.
-}
transactionOutputNonCanonicalStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transactionOutputNonCanonicalStep04 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) (pterminalContradictionStateV1 # pat 0 optFields)
