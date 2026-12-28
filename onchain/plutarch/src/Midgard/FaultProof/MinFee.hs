{-# LANGUAGE DuplicateRecordFields #-}

{- | Min-fee fault-proof family (P024):
ports @onchain/aiken/validators/fraud-proofs/min-fee/step-01.ak@ and @step-02.ak@.
-}
module Midgard.FaultProof.MinFee (
  minFeeStep01,
  minFeeStep02,
) where

import Midgard.Lib.ProtocolParams (pfindProtocolParamsFees)
import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  addressWitnessesFieldIndex,
  mintFieldIndex,
  outputsFieldIndex,
  redeemersFieldIndex,
  referenceInputsFieldIndex,
  requiredObserversFieldIndex,
  requiredSignersFieldIndex,
  scriptWitnessesFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase, pnetworkOrderContext)
import Midgard.FaultProof.Step (Final (..), Finish (..), finalStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  popenedRejectionReasonV1,
  psubjectIsCanonical,
 )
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
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
  pverifyTxCompactCborV1,
 )
import Midgard.Lib.NativeTx.Compact.Source (
  NativeTxFieldPreimageLengthsV1 (..),
  pledgerTxSizeV1,
  pminFeeLovelaceV1,
 )
import Midgard.Lib.NativeTx.FieldAccess (pcertifiedTotal, prawCarriageBytes)
import Midgard.Lib.NativeTx.FieldAccess.Doors (pwitnessSetData)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | @FeeBelowMinimum@ constructor of @RejectionReasonV1@.
feeBelowMinimumReason :: Data
feeBelowMinimumReason = Constr 6 []

-- | Encode a 'NativeTxBodyCompact' as Plutus @Data@.
pbodyCompactData :: NativeTxBodyCompact s -> Term s PData
pbodyCompactData b =
  pconstrOf
    0
    [ pforgetData (pdata b.spendInputsHash)
    , pforgetData (pdata b.referenceInputsHash)
    , pforgetData (pdata b.outputsHash)
    , pforgetData (pdata b.fee)
    , pforgetData (pdata b.validityIntervalStart)
    , pforgetData (pdata b.validityIntervalEnd)
    , pforgetData (pdata b.requiredObserversHash)
    , pforgetData (pdata b.requiredSignersHash)
    , pforgetData (pdata b.mintHash)
    , pforgetData (pdata b.scriptIntegrityHash)
    , pforgetData (pdata b.auxiliaryDataHash)
    , pforgetData (pdata b.networkId)
    ]

-- | Allow Direction A, exact @FeeBelowMinimum@ Direction B, or Direction B
-- citing a strictly later phase than Phase 2 (excluding Phase 0 and Phase-2
-- body @NetworkIdMismatch@).
pbindMinFeeSubject :: Term s (PData :--> PBool :--> PData)
pbindMinFeeSubject = phoistAcyclic $ plam $ \subject bodyNetMismatch ->
  pguard
    ( pasInt # pat 1 (pconstrFields subject) #/= pconstant directionWrongfulRejection
        #|| popenedRejectionReasonV1 # subject #== pconstant feeBelowMinimumReason
        #|| pinvert (pleafAdmitsPhase subject bodyNetMismatch 2)
    )
    subject

{- | @min_fee/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@, @hub_oracle@,
@protocol_params_policy_id@.

On @ForcedSource@, reuses the already-verified 'TxCompactView' returned by
'popenForcedSubjectV1' instead of decoding @compact_cbor@ a second time.
-}
minFeeStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
minFeeStep01 env = plam $ \step02Hash threadPolicy hub protocolPolicyD ctx ->
  plet
    ( plam $ \subject bodyNetMismatch bodyData wsHash txId refs ->
        pfindProtocolParamsFees (pasByteStr # protocolPolicyD) refs $ \minFeeAD minFeeBD ->
            pconstrOf
              0
              [ pbindMinFeeSubject # subject # bodyNetMismatch
              , pconstrOf 0 [bodyData, pforgetData (pdata wsHash)]
              , pforgetData (pdata txId)
              , minFeeAD
              , minFeeBD
              ]
    )
    $ \mkState ->
      psubjectStep01
        env
        False
        step02Hash
        threadPolicy
        hub
        ( \src ->
            mkState
              # src.ssSubject
              # pnetworkOrderContext env src.ssView.body
              # pbodyCompactData src.ssView.body
              # src.ssView.witnessSetHash
              # src.ssTxId
              # src.ssReferenceInputs
        )
        ctx

{- | @min_fee/step_02@. Parameters, in blueprint order:
@fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.

Verifies @witness_set@ against @verified.witnessSetHash@ once before reading
all nine committed field-preimage lengths (0..8), instead of re-encoding and
re-hashing @witness_set@ three times for fields 6, 7 and 8.
-}
minFeeStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
minFeeStep02 = plam $ \proofPolicy proofAddress threadPolicy certPolicyData ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pfieldsN 5 finish.arguments $ \case
          [outputIndex, proofIndex, compactD, witnessSetD, carriagesD] -> \_ ->
            finish.closes (pasInt # outputIndex) (pasInt # proofIndex)
              #&& pconstr finish.thread.state
                ( \optTag optFields ->
                    pguard (optTag #== 0) $
                      pats [0, 1, 2, 3, 4] (pconstrFields (pat 0 optFields)) $ \case
                        [subject, badTxD, badTxIdD, minFeeAD, minFeeBD] ->
                          pguard (psubjectIsCanonical # subject) $
                            pats [1, 2, 3] (pconstrFields subject) $ \case
                              [dirD, kindD, subTxIdD] ->
                                plet (pasByteStr # badTxIdD) $ \badTxId ->
                                  plet (pasInt # dirD #== pconstant directionWrongfulAcceptance) $ \isAcc ->
                                    pguard (pasByteStr # subTxIdD #== badTxId) $
                                      plet (pif isAcc (pconstant False) (popenedRejectionReasonV1 # subject #== pconstant feeBelowMinimumReason)) $ \isFeeReason ->
                                        pguard (isAcc #|| isFeeReason #|| pinvert (pleafAdmitsPhase subject (pconstant False) 2)) $
                                          pfieldsN 9 (pasList # carriagesD) $ \case
                                            [c0, c1, c2, c3, c4, c5, c6, c7, c8] -> \afterCarriages ->
                                              pnoMore afterCarriages $
                                                pats [0, 1] (pconstrFields badTxD) $ \case
                                                  [badBodyD, badWsHashD] ->
                                                    pverifyTxCompactCborV1 (pasInt # kindD) badTxId (pasByteStr # compactD) $ \view ->
                                                      pguard (view.witnessSetHash #== pasByteStr # badWsHashD) $
                                                        pwitnessSetData witnessSetD $ \ws wsEncoding ->
                                                          pguard (pblake2b_256 # wsEncoding #== view.witnessSetHash) $
                                                            plet (pasList # finish.field txReferenceInputs) $ \refs ->
                                                              plet (pasByteStr # certPolicyData) $ \certPolicy ->
                                                                plet
                                                                  ( plam $ \fieldIndex expected carriage ->
                                                                      pconstr carriage $ \tier fields ->
                                                                        pcaseInt
                                                                          tier
                                                                          [ plet (pasByteStr # pnonEmpty fields const) $ \b ->
                                                                              pguard (pblake2b_256 # b #== expected) (plengthBS # b)
                                                                          , plet (prawCarriageBytes refs (pasInt # pnonEmpty fields const)) $ \b ->
                                                                              pguard (pblake2b_256 # b #== expected) (plengthBS # b)
                                                                          , pnonEmpty fields $ \certIdx _ ->
                                                                              pcertifiedTotal certPolicy badTxId fieldIndex expected refs (pasInt # certIdx) const
                                                                          ]
                                                                  )
                                                                  $ \fieldLen ->
                                                                    let lengths =
                                                                          NativeTxFieldPreimageLengthsV1
                                                                            { spendInputs = fieldLen # pconstant spendInputsFieldIndex # view.body.spendInputsHash # c0
                                                                            , referenceInputs = fieldLen # pconstant referenceInputsFieldIndex # view.body.referenceInputsHash # c1
                                                                            , outputs = fieldLen # pconstant outputsFieldIndex # view.body.outputsHash # c2
                                                                            , requiredObservers = fieldLen # pconstant requiredObserversFieldIndex # view.body.requiredObserversHash # c3
                                                                            , requiredSigners = fieldLen # pconstant requiredSignersFieldIndex # view.body.requiredSignersHash # c4
                                                                            , mint = fieldLen # pconstant mintFieldIndex # view.body.mintHash # c5
                                                                            , scriptWitnesses = fieldLen # pconstant scriptWitnessesFieldIndex # ws.scriptTxWitsHash # c6
                                                                            , addressWitnesses = fieldLen # pconstant addressWitnessesFieldIndex # ws.addrTxWitsHash # c7
                                                                            , redeemers = fieldLen # pconstant redeemersFieldIndex # ws.redeemerTxWitsHash # c8
                                                                            }
                                                                     in pats [3, 4, 5, 11] (pconstrFields badBodyD) $ \case
                                                                          [feeD, startD, endD, netIdD] ->
                                                                            plet (pasInt # feeD) $ \fee ->
                                                                              let badBody =
                                                                                    NativeTxBodyCompact
                                                                                      { spendInputsHash = perror
                                                                                      , referenceInputsHash = perror
                                                                                      , outputsHash = perror
                                                                                      , fee
                                                                                      , validityIntervalStart = pasInt # startD
                                                                                      , validityIntervalEnd = pasInt # endD
                                                                                      , requiredObserversHash = perror
                                                                                      , requiredSignersHash = perror
                                                                                      , mintHash = perror
                                                                                      , scriptIntegrityHash = perror
                                                                                      , auxiliaryDataHash = perror
                                                                                      , networkId = pasInt # netIdD
                                                                                      }
                                                                                  canonicalSize = pledgerTxSizeV1 badBody lengths
                                                                                  minFee = pminFeeLovelaceV1 (pasInt # minFeeAD) (pasInt # minFeeBD) canonicalSize
                                                                                  belowMin = fee #< minFee
                                                                               in pif isFeeReason (pinvert belowMin) belowMin
                                                                          _ -> perror
                                                  _ -> perror
                                            _ -> error "pfieldsN 9 binds nine fields"
                              _ -> perror
                        _ -> perror
                )
          _ -> error "pfieldsN 5 binds five fields"
    )
    ctx
