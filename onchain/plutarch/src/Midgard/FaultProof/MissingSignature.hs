{-# LANGUAGE DuplicateRecordFields #-}

{- | Missing-signature fault-proof family (P044): ports all six active validators
under @onchain/aiken/validators/fraud-proofs/missing-signature/@ and their
companion state/redeemer modules under
@onchain/aiken/lib/midgard/fraud-proofs/missing-signature/@:

* @step_01.main@ ('missingSignatureStep01'): 4-arm custom redeemer
  (@Cancel@, @Continue(NativeTxInclusionCarriage | NativeTxInclusionArgs)@,
  @ForcedDispatch@, @ForcedAcceptedContinue@)
* @step_02.main@ ('missingSignatureStep02'): opens field 4 (@required_signers@)
  via the body-only door (using @srcKind = 0@ for 2-field normal state or
  @srcKind@ from 3-field state for forced acceptance), extracts
  @bad_required_signer_hash_index@, and hands the 28-byte
  @missing_required_signer_hash@ directly to @step_04@ with an empty walk
  checkpoint (@""@) (carrying @srcKind = 1@ as a 5th field for forced tx)
* @step_04.main@ ('missingSignatureStep04'): bounded 32-item @Scan@ / @Finalize@
  walk over field 7 (@address_witnesses@) proving no witness carries a valid
  Ed25519 signature for @missing_required_signer_hash@ (short-circuiting on
  @blake2b_224(vk) /= missing_hash@ so absent signers pay zero Ed25519 checks,
  while convicting both unrevealable signer hashes and forged-signature decoys;
  supports both 4-field normal state and 5-field forced-accepted state)
* @forced_step.main@ ('missingSignatureForcedStep'): opens the forced leaf via
  'popenForcedSubjectV1' and binds @RequiredSignerUnsigned { signer_index }@
* @forced_signer.main@ ('missingSignatureForcedSigner'): opens field 4 on the
  forced transaction, recording @None@ for an out-of-range @signer_index@ or
  @Some(hash)@ otherwise
* @forced_witness.main@ ('missingSignatureForcedWitness'): finalizes either an
  impossible coordinate (@None@) or a valid Ed25519 signature at
  @witness_index@ in field 7 (@Some(hash)@)

Aiken's @step_03.main@ (which required the challenger to reveal a 32-byte
verification-key preimage of @missing_required_signer_hash@) is retired:
connecting @step_02@ directly to @step_04@ closes both the unrevealable-hash
unconvictable-fraud hole and the forged-signature decoy hole.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/missing-signature/@
encodes spend redeemers via @Data.to@ and decodes only step datums, never
spend redeemers. Spend redeemers are read by position (D1), and all six
validators enforce D2 same-name sibling-thread uniqueness via 'pthreadInput'.
-}
module Midgard.FaultProof.MissingSignature (
  -- * Constants
  requiredSignerUnsignedReasonTag,
  witnessScanBatchSize,

  -- * Validators (P044)
  missingSignatureStep01,
  missingSignatureStep02,
  missingSignatureStep04,
  missingSignatureForcedStep,
  missingSignatureForcedSigner,
  missingSignatureForcedWitness,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor, WitnessAnchor),
  addressWitnessesFieldIndex,
  popenedFieldView,
  requiredSignersFieldIndex,
 )
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
import Midgard.FaultProof.Substrate.Proof (directionWrongfulAcceptance, popenForcedSubjectV1)
import Midgard.FaultProof.Thread (
  Mover (ProverOnly),
  Thread (..),
  ValueRule (Preserve),
  pcancels,
  pcontinues,
  pthreadInput,
 )
import Midgard.Lib.Context (
  pindexFrom0,
  pscriptContext,
  pscriptHashOf,
  txInputs,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txSignatories,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pguardNot,
  pinvert,
  pisEmpty,
  pisNone,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbytesAre)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..), pfieldItemAt, pfieldItemCount)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkFold)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldWalkCheckpoint (..),
  checkpointDomain,
  pcheckpointIsBoundToView,
  pdecodeFieldWalkCheckpoint,
  pfieldWalkCheckpointHash,
  pwalkAtStart,
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

-- | Constructor index of @RejectionReasonV1.RequiredSignerUnsigned@.
requiredSignerUnsignedReasonTag :: Integer
requiredSignerUnsignedReasonTag = 8

-- | Fixed scan batch size in @missing_signature/step_04@.
witnessScanBatchSize :: Integer
witnessScanBatchSize = 32

pverifyEd25519 :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature

-- 1. missing_signature/step_01.main -------------------------------------------

{- | @fraud_proofs/missing_signature/step_01.main@.

Parameters in blueprint order: @step_02_validator_script_hash@,
@forced_step_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@.
-}
missingSignatureStep01 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
missingSignatureStep01 env = plam $ \step02HashD forcedStepHashD threadPolicyD hubOracleD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pnonEmpty purposeFields $ \ownRef afterRef ->
          pnonEmpty (pconstrFields (pat 0 (pconstrFields (pat 0 afterRef)))) $ \proverData afterProver ->
            pats [txInputs, txReferenceInputs, txOutputs, txSignatories, txRedeemers] tx $ \case
              [inputsD, refsD, outputsD, sigsD, redeemersD] ->
                plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
                  plet (pasList # inputsD) $ \inputs ->
                    plet (pasList # outputsD) $ \outputs ->
                      plet (pasList # sigsD) $ \signatories ->
                        let fieldOf i
                              | i == txReferenceInputs = refsD
                              | i == txRedeemers = redeemersD
                              | otherwise = error ("missingSignatureStep01: unexpected tx field " <> show i)
                         in plet
                              ( plam $ \inIdx outIdx k ->
                                  pthreadInput threadPolicy ownRef inputs inIdx $ \addr ada name ->
                                    plet (pasByteStr # proverData) $ \prover ->
                                      let thread = Thread {ownHash = pscriptHashOf addr, name, prover, state = pat 0 afterProver}
                                       in pcontinues ProverOnly Preserve threadPolicy thread ada signatories inputs (pconstant (I 0)) (pindexFrom0 outIdx outputs) $ \nextHash nextState ->
                                            k # addr # name # prover # nextHash # nextState
                              )
                              $ \run ->
                                let runContinue inIdx outIdx k =
                                      run # inIdx # outIdx # plam (\addr name prover nextHash nextState ->
                                        let thread = Thread {ownHash = pscriptHashOf addr, name, prover, state = pat 0 afterProver}
                                         in k Move {thread, nextHash, nextState, field = fieldOf})
                                 in pcheck $
                                    pconstr redeemer $ \arm armFs ->
                                      pcaseInt
                                        arm
                                        [ -- 0: Cancel { input_index, computation_thread_mint_redeemer_index }
                                          pfieldsN 2 armFs $ \case
                                            [inIdxD, mintRedIdxD] -> \_ ->
                                              pthreadInput threadPolicy ownRef inputs (pasInt # inIdxD) $ \addr _ name ->
                                                let thread = Thread {ownHash = pscriptHashOf addr, name, prover = pasByteStr # proverData, state = pat 0 afterProver}
                                                 in pcancels threadPolicy thread signatories (pasMap # redeemersD) (pasInt # mintRedIdxD)
                                            _ -> \_ -> perror
                                        , -- 1: Continue(NativeTxInclusionCarriage | legacy NativeTxInclusionArgs)
                                          plet (pat 0 armFs) $ \payload ->
                                            let carriage =
                                                  pconstr payload $ \pTag pFs ->
                                                    pif
                                                      (pTag #== 0 #&& pnonEmpty pFs (\_ rest -> pinvert (pisEmpty rest)))
                                                      (pconstrOf 0 [payload])
                                                      payload
                                             in nativeTxContinue env hubOracleD carriage runContinue $ \ntx ->
                                                  pmatch
                                                    ntx.view.validityCode
                                                    ( \case
                                                        PJust code -> code #== 0
                                                        PNothing -> pconstant False
                                                    )
                                                    #&& ntx.move.nextHash #== pasByteStr # step02HashD
                                                    #&& ntx.move.nextState #== pconstrOf 0 [pB ntx.txId, pB ntx.view.witnessSetHash]
                                        , -- 2: ForcedDispatch { input_index, output_index }
                                          pfieldsN 2 armFs $ \case
                                            [inIdxD, outIdxD] -> \_ ->
                                              runContinue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                                                pisNone # move.thread.state
                                                  #&& move.nextHash #== pasByteStr # forcedStepHashD
                                                  #&& move.nextState #== pconstant (I 1)
                                            _ -> \_ -> perror
                                        , -- 3: ForcedAcceptedContinue { input_index, output_index, header, membership }
                                          pfieldsN 4 armFs $ \case
                                            [inIdxD, outIdxD, headerD, membershipD] -> \_ ->
                                              runContinue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                                                pisNone # move.thread.state
                                                  #&& popenForcedSubjectV1
                                                    move.thread.name
                                                    headerD
                                                    membershipD
                                                    ( \subject view ->
                                                        pats [1, 3] (pconstrFields subject) $ \case
                                                          [dirD, txIdD] ->
                                                            pasInt # dirD #== pconstant directionWrongfulAcceptance
                                                              #&& move.nextHash #== pasByteStr # step02HashD
                                                              #&& move.nextState #== pconstrOf 0 [txIdD, pB view.witnessSetHash, pconstant (I 1)]
                                                          _ -> perror
                                                    )
                                            _ -> \_ -> perror
                                        ]
              _ -> perror
      ]

-- 2. missing_signature/step_02.main -------------------------------------------

{- | @fraud_proofs/missing_signature/step_02.main@.

Parameters in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
missingSignatureStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
missingSignatureStep02 = plam $ \step04HashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 2 rest $ \case
          [openingD, badIdxD] -> \_ ->
            pfieldsN 2 (pconstrFields state) $ \case
              [txIdD, wsHashD] -> \afterWs ->
                plet
                  ( pcaseList
                      afterWs
                      0
                      (\srcKindD more -> pnoMore more (pasInt # srcKindD))
                  )
                  $ \srcKind ->
                    popenedFieldView
                      openingD
                      (BodyAnchor (pasByteStr # txIdD) srcKind)
                      (pconstant requiredSignersFieldIndex)
                      (pasList # move.field txReferenceInputs)
                      (pasByteStr # certPolicyD)
                      $ \view ->
                        plet (pfieldItemAt view (pasInt # badIdxD)) $ \missingHash ->
                          move.nextHash #== pasByteStr # step04HashD
                            #&& move.nextState
                              #== pif
                                (srcKind #== 0)
                                (pconstrOf 0 [pB missingHash, txIdD, wsHashD, pconstant (B "")])
                                (pconstrOf 0 [pB missingHash, txIdD, wsHashD, pconstant (B ""), pconstant (I 1)])
              _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 3. missing_signature/step_04.main -------------------------------------------

{- | @fraud_proofs/missing_signature/step_04.main@.

Parameters in blueprint order: @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@.
-}
missingSignatureStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
missingSignatureStep04 = plam $ \proofPolicy proofAddress threadPolicy certPolicyD ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pconstr finish.thread.state $ \optTag optFs ->
          pguard (optTag #== 0) $
            pfieldsN 4 (pconstrFields (pat 0 optFs)) $ \case
              [missingHashD, txIdD, wsHashD, cpHashD] -> \afterCp ->
                plet
                  ( pcaseList
                      afterCp
                      0
                      (\srcKindD more -> pnoMore more (pasInt # srcKindD))
                  )
                  $ \srcKind ->
                    plet (pasByteStr # missingHashD) $ \missingHash ->
                      plet (pasByteStr # txIdD) $ \txId ->
                        plet (pasByteStr # wsHashD) $ \wsHash ->
                          plet (pasByteStr # cpHashD) $ \cpHash ->
                            plet (pasList # finish.field txReferenceInputs) $ \refs ->
                              plet (pasByteStr # certPolicyD) $ \certPolicy ->
                                pnonEmpty finish.arguments $ \outIdxD afterOut ->
                                  pconstr finish.payload $ \actTag _ ->
                                    plet (actTag #== 1) $ \isFin ->
                                      pguard (isFin #|| actTag #== 0) $
                                        plet (pif isFin (pnonEmpty afterOut (\_ rest -> rest)) afterOut) $ \walkArgs ->
                                          pfieldsN 2 walkArgs $ \case
                                            [openingD, cpOptD] -> \_ ->
                                              plet
                                                ( plam $ \fvRead fvByteAt wcTotal wcItemCount wcNext wcOffset ->
                                                    let view = FieldView (pconstant 103) wcItemCount 0 wcTotal (pconstant False) fvRead fvByteAt
                                                        cp = FieldWalkCheckpoint txId (pconstant addressWitnessesFieldIndex) wcTotal wcItemCount wcNext wcOffset
                                                     in plet (wcItemCount - wcNext) $ \remaining ->
                                                          pguard (pif isFin (remaining #<= pconstant witnessScanBatchSize) (pconstant witnessScanBatchSize #< remaining)) $
                                                            pwalkFold
                                                              view
                                                              cp
                                                              (pif isFin remaining (pconstant witnessScanBatchSize))
                                                              (pconstant @PUnit ())
                                                              ( \_ _ item ->
                                                                  -- Fixed stride 103 enforces 101-byte payload; exact layout is 82 58 20 <32B vk> 58 40 <64B sig>.
                                                                  pguard (pbytesAre item 0 "\x82\x58\x20") $
                                                                    pguard (pbytesAre item 35 "\x58\x40") $
                                                                      plet (psliceBS # 3 # 32 # item) $ \vk ->
                                                                        pif
                                                                          (pblake2b_224 # vk #== missingHash)
                                                                          (pguardNot (pverifyEd25519 # vk # txId # (psliceBS # 37 # 64 # item)) (pconstant @PUnit ()))
                                                                          (pconstant @PUnit ())
                                                              )
                                                              $ \_ nextCp ->
                                                                pif
                                                                  isFin
                                                                  (finish.closes (pasInt # outIdxD) (pasInt # pat 0 afterOut))
                                                                  ( finish.moves ProverOnly Preserve (pasInt # outIdxD) $ \nextHash nextState ->
                                                                      nextHash #== finish.thread.ownHash
                                                                        #&& nextState
                                                                          #== pif
                                                                            (srcKind #== 0)
                                                                            (pconstrOf 0 [missingHashD, txIdD, wsHashD, pB (pfieldWalkCheckpointHash nextCp)])
                                                                            (pconstrOf 0 [missingHashD, txIdD, wsHashD, pB (pfieldWalkCheckpointHash nextCp), pconstant (I 1)])
                                                                  )
                                                )
                                                $ \finishWalk ->
                                                  let anchor = WitnessAnchor txId wsHash srcKind
                                                      field = pconstant addressWitnessesFieldIndex
                                                   in popenedFieldView openingD anchor field refs certPolicy $ \view ->
                                                        let consume cp = finishWalk # view.fvRead # view.fvByteAt # cp.wcTotal # cp.wcItemCount # cp.wcNext # cp.wcOffset
                                                         in pif
                                                              (cpHash #== pconstant "")
                                                              (pguard (pisNone # cpOptD) $ pwalkAtStart txId field view consume)
                                                              ( pconstr cpOptD $ \tag fields ->
                                                                  pguard (tag #== 0) $
                                                                    plet (pasByteStr # pat 0 fields) $ \bytes ->
                                                                      pdecodeFieldWalkCheckpoint bytes $ \cp ->
                                                                        pguard
                                                                          ( pblake2b_256 # (pconstant checkpointDomain <> bytes) #== cpHash
                                                                              #&& cp.wcTxId #== txId
                                                                              #&& pcheckpointIsBoundToView view cp
                                                                          )
                                                                          (consume cp)
                                                              )
                                            _ -> \_ -> perror
              _ -> \_ -> perror
    )
    ctx

-- 5. missing_signature/forced_step.main ---------------------------------------

{- | @fraud_proofs/missing_signature/forced_step.main@.

Parameters in blueprint order: @forced_signer_validator_script_hash@,
@computation_thread_token_policy_id@.
-}
missingSignatureForcedStep :: Term s (PData :--> PData :--> PData :--> PUnit)
missingSignatureForcedStep = plam $ \forcedSignerHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest state move ->
        pguard (pasInt # state #== 1) $
          pfieldsN 2 rest $ \case
            [headerD, membershipD] -> \_ ->
              popenForcedSubjectV1 move.thread.name headerD membershipD $ \subject view ->
                pats [3, 4, 5] (pconstrFields subject) $ \case
                  [txIdD, srcKeyD, rejOptD] ->
                    pconstr rejOptD $ \oTag oFs ->
                      pguard (oTag #== 0) $
                        pconstr (pat 0 oFs) $ \rTag rFs ->
                          pguard (rTag #== pconstant requiredSignerUnsignedReasonTag) $
                            pnonEmpty rFs $ \signerIdxD moreR ->
                              pnoMore moreR $
                                move.nextHash #== pasByteStr # forcedSignerHashD
                                  #&& move.nextState #== pconstrOf 0 [txIdD, pB view.witnessSetHash, srcKeyD, signerIdxD]
                  _ -> perror
            _ -> \_ -> perror
    )
    ctx

-- 6. missing_signature/forced_signer.main -------------------------------------

{- | @fraud_proofs/missing_signature/forced_signer.main@.

Parameters in blueprint order: @forced_witness_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
missingSignatureForcedSigner :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
missingSignatureForcedSigner = plam $ \forcedWitnessHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 4 (pconstrFields state) $ \case
          [txIdD, wsHashD, srcKeyD, signerIdxD] -> \_ ->
            popenedFieldView
              (pat 0 rest)
              (BodyAnchor (pasByteStr # txIdD) 1)
              (pconstant requiredSignersFieldIndex)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
              $ \view ->
                plet (pasInt # signerIdxD) $ \signerIdx ->
                  plet
                    ( pif
                        (signerIdx #< 0 #|| pfieldItemCount view #<= signerIdx)
                        (pconstant (Constr 1 []))
                        (pconstrOf 0 [pB (pfieldItemAt view signerIdx)])
                    )
                    $ \reqHashOpt ->
                      move.nextHash #== pasByteStr # forcedWitnessHashD
                        #&& move.nextState #== pconstrOf 0 [txIdD, wsHashD, srcKeyD, signerIdxD, reqHashOpt]
          _ -> \_ -> perror
    )
    ctx

-- 7. missing_signature/forced_witness.main ------------------------------------

{- | @fraud_proofs/missing_signature/forced_witness.main@.

Parameters in blueprint order: @computation_thread_token_policy_id@,
@fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@field_preimage_certificate_policy_id@.
-}
missingSignatureForcedWitness :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
missingSignatureForcedWitness = plam $ \threadPolicy proofPolicy proofAddress certPolicyD ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pfieldsN 4 finish.arguments $ \case
          [outIdxD, fpRedIdxD, openingOptD, witIdxD] -> \_ ->
            finish.closes (pasInt # outIdxD) (pasInt # fpRedIdxD)
              #&& pconstr
                finish.thread.state
                ( \optTag optFs ->
                    pguard (optTag #== 0) $
                      pats [0, 1, 4] (pconstrFields (pat 0 optFs)) $ \case
                        [txIdD, wsHashD, reqHashOptD] ->
                          pconstr reqHashOptD $ \hTag hFs ->
                            pcaseInt
                              hTag
                              [ -- 0: Some(required_signer_hash)
                                pconstr openingOptD $ \opTag opFs ->
                                  pguard (opTag #== 0) $
                                    plet (pasByteStr # txIdD) $ \txId ->
                                      popenedFieldView
                                        (pat 0 opFs)
                                        (WitnessAnchor txId (pasByteStr # wsHashD) 1)
                                        (pconstant addressWitnessesFieldIndex)
                                        (pasList # finish.field txReferenceInputs)
                                        (pasByteStr # certPolicyD)
                                        $ \view ->
                                          plet (pfieldItemAt view (pasInt # witIdxD)) $ \item ->
                                            -- Fixed stride 103 enforces 101-byte payload; exact layout is 82 58 20 <32B vk> 58 40 <64B sig>.
                                            pguard (pbytesAre item 0 "\x82\x58\x20" #&& pbytesAre item 35 "\x58\x40") $
                                              plet (psliceBS # 3 # 32 # item) $ \vk ->
                                                pblake2b_224 # vk #== pasByteStr # pat 0 hFs
                                                  #&& pverifyEd25519 # vk # txId # (psliceBS # 37 # 64 # item)
                              , -- 1: None (impossible coordinate)
                                pisNone # openingOptD #&& pasInt # witIdxD #== 0
                              ]
                        _ -> perror
                )
          _ -> \_ -> perror
    )
    ctx
