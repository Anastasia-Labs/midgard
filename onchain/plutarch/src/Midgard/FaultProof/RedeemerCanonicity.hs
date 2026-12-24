{-# LANGUAGE DuplicateRecordFields #-}

{- | Redeemer-canonicity fault-proof family (P053): ports
@onchain/aiken/lib/midgard/fraud-proofs/redeemer-canonicity/rule.ak@ and all
four validators under
@onchain/aiken/validators/fraud-proofs/redeemer-canonicity/@:

* @step_01.main@: opens an accepted or forced @VerdictSubjectV1@ and binds
  @(witness_set_hash, redeemer_index)@ into @BoundRedeemerV1@. On a wrongful
  rejection, binds either @PlutusExecutionFailed@ (arm 41) with
  @redeemer_index == -1@ or @RedeemerMalformed@ (arm 24) at @redeemer_index@.
* @step_02.main@: opens field 8 (walked or grammar-certified) under a
  'WitnessAnchor'; either verifies coordinate absence against the authenticated
  field-8 item count and routes @TerminalStateV1 { bound, canonical: True }@ to
  @step_03@, or checks the redeemer item envelope (@data_span_v1@) and commits
  the non-empty data span's 4,095-byte chunk hashes into @DataScanStateV1@ for
  @step_02_data@ (or @TerminalStateV1 { bound, canonical: False }@ to @step_03@
  when the envelope is malformed or the data span is empty).
* @step_02_data.main@: advances the resumable canonical Plutus Data stream over
  the redeemer data span with a revealed stack authenticated against
  @stack_root@; loops to self on pause and routes canonical/non-canonical
  @TerminalStateV1@ to @step_03@.
* @step_03.main@: closes the thread into a fraud-proof token when
  @terminal_contradiction_v1(bound.subject, !canonical)@ holds.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/redeemer-canonicity/@
decodes only step datums (@BoundRedeemerV1@, @DataScanStateV1@,
@TerminalStateV1@), never any of the four spend redeemers. Every written output
datum matches the canonical constructor and field layout byte for byte, and
spend redeemers are read by position (D1).
-}
module Midgard.FaultProof.RedeemerCanonicity (
  -- * Constants
  dataChunkBytes,
  executionFailedRedeemerIndex,
  redeemerMalformedReasonTag,
  plutusExecutionFailedReasonTag,

  -- * Rule helpers
  pbindRedeemerV1,
  pclaimedCoordinateAbsentV1,
  pdataSpanV1,

  -- * Validators
  redeemerCanonicityStep01,
  redeemerCanonicityStep02,
  redeemerCanonicityStep02Data,
  redeemerCanonicityStep03,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (WitnessAnchor),
  popenedCertifiedFieldItem,
  popenedCertifiedFieldItemCount,
  redeemersFieldIndex,
 )
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase)
import Midgard.FaultProof.Step (Move (..), finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenedRejectionReasonV1,
  psubjectIsCanonical,
  pterminalContradictionV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.CanonicalPlutusData (emptyStackRoot, prunV1, pstackRoot)
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropList,
  pevaluated,
  pfieldsN,
  pguard,
  pinvert,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

dataChunkBytes :: Integer
dataChunkBytes = 4_095

executionFailedRedeemerIndex :: Integer
executionFailedRedeemerIndex = -1

redeemerMalformedReasonTag, plutusExecutionFailedReasonTag :: Integer
redeemerMalformedReasonTag = 24
plutusExecutionFailedReasonTag = 41

-- Shared helpers --------------------------------------------------------------

pminInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminInt a b = plet a $ \a' -> plet b $ \b' -> pif (a' #< b') a' b'

pchunkAt ::
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pchunkAt idx hashes k =
  pnonEmpty (pif (idx #<= 0) hashes (pdropList # idx # hashes)) k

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

-- | @chunk_hashes_v1(span, offset, total)@ for multi-chunk spans (@dataLength > 4095@).
pchunkHashes :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PData)
pchunkHashes = phoistAcyclic $ plam $ \spanBytes total ->
  pfix $ \self -> plam $ \offset ->
    pif
      (total #<= offset)
      (pcon PNil)
      ( pconsBuiltin
          # pB (pblake2b_256 # (psliceBS # offset # pconstant dataChunkBytes # spanBytes))
          # (self # (offset + pconstant dataChunkBytes))
      )

-- Rule helpers ----------------------------------------------------------------

{- | @bind_redeemer_v1(subject, witness_set_hash, redeemer_index)@.
@witness_set_hash@ comes from 'TxCompactView' (already verified 32 bytes by
@pverifyTxCompactCborV1@). @redeemerIndexD@ comes from the spend redeemer and
is forced to @Int@ before writing into @BoundRedeemerV1@.
-}
pbindRedeemerV1 :: Term s (PData :--> PByteString :--> PData :--> PData)
pbindRedeemerV1 = phoistAcyclic $ plam $ \subject witnessSetHash redeemerIndexD ->
  plet (pasInt # redeemerIndexD) $ \redeemerIndex ->
    pevaluated redeemerIndex $
      pguard
        ( pif
            (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
            ( plet (popenedRejectionReasonV1 # subject) $ \reason ->
                pconstr reason $ \tag _ ->
                  pif
                    (tag #== pconstant redeemerMalformedReasonTag)
                    (reason #== pconstrOf redeemerMalformedReasonTag [redeemerIndexD])
                    ( pif
                        (tag #== pconstant plutusExecutionFailedReasonTag)
                        (pconstant executionFailedRedeemerIndex #<= redeemerIndex)
                        (0 #<= redeemerIndex)
                    )
            )
            (pconstant True)
        )
        (pconstrOf 0 [subject, pB witnessSetHash, redeemerIndexD])

{- | @claimed_coordinate_absent_v1(bound, count)@ given @bound.subject@,
@bound.redeemer_index@, and the authenticated field-8 item @count@.
-}
pclaimedCoordinateAbsentV1 :: Term s PData -> Term s PInteger -> Term s PInteger -> Term s PBool
pclaimedCoordinateAbsentV1 subjectD redeemerIndex count =
  pconstr (pat 5 (pconstrFields subjectD)) $ \optTag optFields ->
    pif
      (optTag #== 0 #&& pconstr (pat 0 optFields) (\rTag _ -> rTag #== pconstant plutusExecutionFailedReasonTag))
      (redeemerIndex #== pconstant executionFailedRedeemerIndex #&& count #== 0)
      (redeemerIndex #< 0 #|| count #<= redeemerIndex)

{- | @data_span_v1(item)@ combined with the @length > 0@ check from
@open_item_v1@: returns @PJust (PPair start len)@ for a canonical field-8
redeemer envelope @[purpose, pointer, bytes(data), [mem, steps]]@ whose data
span is non-empty and ends cleanly at @len(item)@, and @PNothing@ otherwise.

Canonical CBOR fixes the single-byte encodings of array(4) (@0x84@), supported
purpose tags (@0, 1, 3, 6@), and array(2) (@0x82@), and every valid envelope
has at least 7 bytes.
-}
pdataSpanV1 :: Term s (PByteString :--> PMaybe (PPair PInteger PInteger))
pdataSpanV1 = phoistAcyclic $ plam $ \item ->
  plet (plengthBS # item) $ \len ->
    pif
      (7 #<= len #&& pbyteAt item 0 #== 0x84)
      ( plet (pbyteAt item 1) $ \purposeByte ->
          pif
            (purposeByte #== 0 #|| purposeByte #== 1 #|| purposeByte #== 3 #|| purposeByte #== 6)
            ( pmatch (pheadAtMajor 0 item 2) $ \case
                PNoCborHeadV1 -> pcon PNothing
                PCborHeadV1 ptrNext _ ->
                  pmatch (pheadAtMajor 2 item ptrNext) $ \case
                    PNoCborHeadV1 -> pcon PNothing
                    PCborHeadV1 dataStart dataLen ->
                      plet (dataStart + dataLen) $ \exUnitsOff ->
                        pif
                          (exUnitsOff #< len #&& pbyteAt item exUnitsOff #== 0x82)
                          ( pmatch (pheadAtMajor 0 item (exUnitsOff + 1)) $ \case
                              PNoCborHeadV1 -> pcon PNothing
                              PCborHeadV1 memNext _ ->
                                pmatch (pheadAtMajor 0 item memNext) $ \case
                                  PNoCborHeadV1 -> pcon PNothing
                                  PCborHeadV1 stepsNext _ ->
                                    pif
                                      (stepsNext #== len #&& 0 #< dataLen)
                                      (pcon (PJust (pcon (PPair dataStart dataLen))))
                                      (pcon PNothing)
                          )
                          (pcon PNothing)
            )
            (pcon PNothing)
      )
      (pcon PNothing)

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/redeemer_canonicity/step_01.main@.

Parameters in blueprint order: @step_02_hash@, @computation_thread_policy@,
@hub_oracle@.
-}
redeemerCanonicityStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
redeemerCanonicityStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  psubjectStep01
    env
    False
    step02Hash
    threadPolicy
    hub
    (\src -> pbindRedeemerV1 # src.ssSubject # src.ssView.witnessSetHash # pat 0 src.ssExtraArgs)
    ctx

{- | @fraud_proofs/redeemer_canonicity/step_02.main@.

Parameters in blueprint order: @step_02_data_hash@, @step_03_hash@,
@computation_thread_policy@, @certificate_policy@,
@grammar_certificate_policy@.
-}
redeemerCanonicityStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
redeemerCanonicityStep02 = plam $ \step02DataHashD step03HashD threadPolicy certPolicyD grammarPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest bound move ->
        pfieldsN 3 rest $ \case
          [openingD, coordAbsentD, grammarRefD] -> \_ ->
            pfieldsN 3 (pconstrFields bound) $ \case
              [subjectD, witnessSetHashD, redeemerIdxD] -> \_ ->
                pats [2, 3] (pconstrFields subjectD) $ \case
                  [kindD, txIdD] ->
                    plet (pasInt # redeemerIdxD) $ \redeemerIndex ->
                      plet (pasList # move.field txReferenceInputs) $ \refs ->
                        plet (pasByteStr # certPolicyD) $ \certPolicy ->
                          plet (pasByteStr # grammarPolicyD) $ \grammarPolicy ->
                            let anchor = WitnessAnchor (pasByteStr # txIdD) (pasByteStr # witnessSetHashD) (pasInt # kindD)
                             in pif
                                  (pfromBoolData # coordAbsentD)
                                  ( -- Strictly evaluate the authenticated count first, matching Aiken's
                                    -- call to claimed_coordinate_absent_v1(bound, opened_certified_field_item_count(...)).
                                    plet
                                      ( popenedCertifiedFieldItemCount
                                          openingD
                                          anchor
                                          (pconstant redeemersFieldIndex)
                                          grammarRefD
                                          refs
                                          certPolicy
                                          grammarPolicy
                                      )
                                      $ \count ->
                                        pguard (pclaimedCoordinateAbsentV1 subjectD redeemerIndex count) $
                                          move.nextHash #== pasByteStr # step03HashD
                                            #&& move.nextState #== pconstrOf 0 [bound, pconstant (Constr 1 [])]
                                  )
                                  ( plet
                                      ( popenedCertifiedFieldItem
                                          openingD
                                          anchor
                                          (pconstant redeemersFieldIndex)
                                          redeemerIndex
                                          grammarRefD
                                          refs
                                          certPolicy
                                          grammarPolicy
                                      )
                                      $ \item ->
                                        pmatch (pdataSpanV1 # item) $ \case
                                          PNothing ->
                                            move.nextHash #== pasByteStr # step03HashD
                                              #&& move.nextState #== pconstrOf 0 [bound, pconstant (Constr 0 [])]
                                          PJust spanPair ->
                                            pmatch spanPair $ \(PPair dataStart dataLen) ->
                                              plet (psliceBS # dataStart # dataLen # item) $ \spanBytes ->
                                                plet
                                                  ( pif
                                                      (dataLen #<= pconstant dataChunkBytes)
                                                      (pconsBuiltin # pB (pblake2b_256 # spanBytes) # pcon PNil)
                                                      (pchunkHashes # spanBytes # dataLen # 0)
                                                  )
                                                  $ \chunkHashes ->
                                                    move.nextHash #== pasByteStr # step02DataHashD
                                                      #&& move.nextState
                                                        #== pconstrOf
                                                          0
                                                          [ bound
                                                          , pI dataLen
                                                          , plistData # chunkHashes
                                                          , pconstant (I 0)
                                                          , pconstant (B emptyStackRoot)
                                                          ]
                                  )
                  _ -> perror
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/redeemer_canonicity/step_02_data.main@.

Parameters in blueprint order: @step_03_hash@, @computation_thread_policy@.
-}
redeemerCanonicityStep02Data :: Term s (PData :--> PData :--> PData :--> PUnit)
redeemerCanonicityStep02Data = plam $ \step03HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest scanState move ->
        pfieldsN 4 rest $ \case
          [windowD, revealedD, tailRootD, nodeBudgetD] -> \_ ->
            pfieldsN 5 (pconstrFields scanState) $ \case
              [boundD, dataLenD, chunkHashesD, cursorD, stackRootD] -> \_ ->
                plet (pasList # revealedD) $ \revealed ->
                  plet (pasByteStr # tailRootD) $ \tailRoot ->
                    pguard (pstackRoot # revealed # tailRoot #== pasByteStr # stackRootD) $
                      plet (pasInt # dataLenD) $ \dataLen ->
                        plet (pasInt # cursorD) $ \cursor ->
                          plet (pdiv # pminInt cursor (dataLen - 1) # pconstant dataChunkBytes) $ \chunkIndex ->
                            plet (chunkIndex * pconstant dataChunkBytes) $ \base ->
                              plet (pminInt (pconstant dataChunkBytes) (dataLen - base)) $ \currentLen ->
                                plet (dataLen - base - currentLen) $ \restLen ->
                                  plet (pminInt (pconstant dataChunkBytes) restLen) $ \nextLen ->
                                    plet (pasByteStr # windowD) $ \window ->
                                      pguard (pverifyWindow (pasList # chunkHashesD) chunkIndex currentLen nextLen window) $
                                        plet (plam $ \target expected -> move.nextHash #== target #&& move.nextState #== expected) $ \routeTo ->
                                          prunV1
                                            window
                                            (nextLen #== restLen)
                                            (negate base)
                                            (cursor - base)
                                            revealed
                                            tailRoot
                                            (pasInt # nodeBudgetD)
                                            (routeTo # (pasByteStr # step03HashD) # pconstrOf 0 [boundD, pconstant (Constr 1 [])])
                                            (routeTo # (pasByteStr # step03HashD) # pconstrOf 0 [boundD, pconstant (Constr 0 [])])
                                            ( \offset frames _left ->
                                                routeTo
                                                  # move.thread.ownHash
                                                  # pconstrOf
                                                    0
                                                    [ boundD
                                                    , dataLenD
                                                    , chunkHashesD
                                                    , pI (base + offset)
                                                    , pB (pstackRoot # frames # tailRoot)
                                                    ]
                                            )
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/redeemer_canonicity/step_03.main@.

Parameters in blueprint order: @fraud_policy@, @fraud_address@,
@computation_thread_policy@.
-}
redeemerCanonicityStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
redeemerCanonicityStep03 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) $
      pfieldsN 2 (pconstrFields (pat 0 optFields)) $ \case
        [boundD, canonD] -> \_ ->
          pats [0, 2] (pconstrFields boundD) $ \case
            [subjectD, redeemerIdxD] ->
              plet (pfromBoolData # canonD) $ \isCanon ->
                pif
                  (pasInt # pat 1 (pconstrFields subjectD) #== pconstant directionWrongfulRejection)
                  ( pguard (psubjectIsCanonical # subjectD) $
                      pif
                        isCanon
                        ( plet (popenedRejectionReasonV1 # subjectD) $ \reason ->
                            pif
                              (pconstr reason (\rTag _ -> rTag #== pconstant plutusExecutionFailedReasonTag))
                              (pasInt # redeemerIdxD #== pconstant executionFailedRedeemerIndex)
                              (reason #== pconstrOf redeemerMalformedReasonTag [redeemerIdxD])
                        )
                        (0 #<= pasInt # redeemerIdxD #&& pinvert (pleafAdmitsPhase subjectD (pconstant True) 8))
                  )
                  (pterminalContradictionV1 # subjectD # pinvert isCanon)
            _ -> perror
        _ -> \_ -> perror
