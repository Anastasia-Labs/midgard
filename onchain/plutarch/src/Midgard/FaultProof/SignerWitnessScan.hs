{-# LANGUAGE DuplicateRecordFields #-}

{- | Shared signer-witness scan family (P016):
ports @onchain/aiken/validators/fraud-proofs/signer-witness-scan/scan.ak@,
@terminal.ak@, and @onchain/aiken/lib/midgard/fraud-proofs/signer-witness-scan-v1/state.ak@.
-}
module Midgard.FaultProof.SignerWitnessScan (
  witnessScanBatchSize,
  signerWitnessScan,
  signerWitnessScanTerminal,
) where

import Midgard.FaultProof.FieldOpening (
  Anchor (WitnessAnchor),
  addressWitnessesFieldIndex,
  popenedFieldWalk,
  presumeOpenedFieldWalk,
 )
import Midgard.FaultProof.Step (Move (..), finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (pterminalContradictionV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Components.Decode (MidgardAddressWitness (..), pdecodeMidgardAddressWitnessCbor)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkFold, pwalkRemaining)
import Midgard.Lib.NativeTx.MachineWalk.Opening (FieldWalkCheckpoint (..), pfieldWalkCheckpointHash)
import Plutarch.Builtin.Crypto (pblake2b_224)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (Constr))

-- | @witness_scan_batch_size@: witnesses visited per scan transaction.
witnessScanBatchSize :: Integer
witnessScanBatchSize = 32

pverifyEd25519 :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature

{- | @signer_witness_scan/scan@. Parameters, in blueprint order:
@terminal_hash@, @thread_policy@, @certificate_policy@.
-}
signerWitnessScan :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
signerWitnessScan = plam $ \terminalHashData threadPolicy certPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest scan move ->
        pfieldsN 2 rest $ \case
          [opening, cpCborD] -> \_ ->
            pats [0, 1, 2, 3] (pconstrFields scan) $ \case
              [subject, wsHashD, targetCredD, cpHashD] ->
                pats [2, 3] (pconstrFields subject) $ \case
                  [kindD, txIdD] ->
                    plet (pasByteStr # txIdD) $ \txId ->
                      plet (pasByteStr # targetCredD) $ \targetCred ->
                        plet (pasByteStr # cpHashD) $ \cpHash ->
                          plet (pasList # move.field txReferenceInputs) $ \refs ->
                            plet (pasByteStr # certPolicyData) $ \certPolicy ->
                              let anchor = WitnessAnchor txId (pasByteStr # wsHashD) (pasInt # kindD)
                                  signerFold found _ item =
                                    pif
                                      found
                                      (pconstant True)
                                      ( pdecodeMidgardAddressWitnessCbor item $ \w ->
                                          pblake2b_224 # w.verificationKey #== targetCred
                                            #&& pverifyEd25519 # w.verificationKey # txId # w.signature
                                      )
                               in plet
                                    ( plam $ \stride readRange byteAt fieldIdx total count next offset ->
                                        let view = FieldView stride count 0 total (pconstant False) readRange byteAt
                                            wc = FieldWalkCheckpoint txId fieldIdx total count next offset
                                         in plet (pwalkRemaining wc) $ \remaining ->
                                              plet
                                                ( pif
                                                    (pconstant witnessScanBatchSize #< remaining)
                                                    (pconstant witnessScanBatchSize)
                                                    remaining
                                                )
                                                $ \budget ->
                                                  pwalkFold view wc budget (pconstant False) signerFold $ \signerPresent nextWc ->
                                                    pif
                                                      (signerPresent #|| pwalkRemaining nextWc #== 0)
                                                      ( move.nextHash #== pasByteStr # terminalHashData
                                                          #&& move.nextState
                                                          #== pconstrOf 0 [subject, pconstant (Constr 1 []), pboolData signerPresent]
                                                      )
                                                      ( move.nextHash #== move.thread.ownHash
                                                          #&& move.nextState
                                                          #== pconstrOf
                                                            0
                                                            [ subject
                                                            , wsHashD
                                                            , targetCredD
                                                            , pforgetData (pdata (pfieldWalkCheckpointHash nextWc))
                                                            ]
                                                      )
                                    )
                                    $ \runBatch ->
                                      let invoke view wc =
                                            runBatch
                                              # view.fvStride
                                              # view.fvRead
                                              # view.fvByteAt
                                              # wc.wcFieldIndex
                                              # wc.wcTotal
                                              # wc.wcItemCount
                                              # wc.wcNext
                                              # wc.wcOffset
                                       in pif
                                            (cpHash #== mempty)
                                            (popenedFieldWalk opening anchor (pconstant addressWitnessesFieldIndex) refs certPolicy invoke)
                                            ( pconstr cpCborD $ \cpTag cpFields ->
                                                pguard (cpTag #== 0) $
                                                  presumeOpenedFieldWalk
                                                    opening
                                                    anchor
                                                    (pconstant addressWitnessesFieldIndex)
                                                    cpHash
                                                    (pasByteStr # pat 0 cpFields)
                                                    refs
                                                    certPolicy
                                                    invoke
                                            )
                  _ -> perror
              _ -> perror
          _ -> error "pfieldsN 2 binds two fields"
    )
    ctx

{- | @signer_witness_scan/terminal@. Parameters, in blueprint order:
@fraud_proof_policy@, @fraud_proof_address@, @thread_policy@.
-}
signerWitnessScanTerminal :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
signerWitnessScanTerminal = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) $
      pats [0, 1, 2] (pconstrFields (pat 0 optFields)) $ \case
        [subject, signerRequiredD, signerPresentD] ->
          pterminalContradictionV1
            # subject
            # (pfromBoolData # signerRequiredD #&& pinvert (pfromBoolData # signerPresentD))
        _ -> perror
