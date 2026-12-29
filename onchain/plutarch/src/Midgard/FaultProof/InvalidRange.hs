{-# LANGUAGE DuplicateRecordFields #-}

{- | Invalid-range fault-proof family (P020):
ports @onchain/aiken/validators/fraud-proofs/invalid-range/step-01.ak@,
@step-02.ak@, and @onchain/aiken/lib/midgard/fraud-proofs/invalid-range/rule.ak@.
-}
module Midgard.FaultProof.InvalidRange (
  invalidRangeStep01,
  invalidRangeStep02,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase, pleafAdmitsPhaseExclusive, pnetworkOrderContext)
import Midgard.FaultProof.Step (finalizer)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), psubjectStep01WithBlockTime)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  popenedRejectionReasonV1,
  psubjectIsCanonical,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pguard,
  pinvert,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.ProtocolParams (pblockSlotFromTime, pfindProtocolParamsSlotConfig)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | @posix_time_none@: @-1@ represents an absent validity bound.
posixTimeNone :: Integer
posixTimeNone = -1

-- | @ValidityIntervalMalformed@ and @ValidityIntervalExcludesBlockSlot@.
validityIntervalMalformedReason, validityIntervalExcludesBlockSlotReason :: Data
validityIntervalMalformedReason = Constr 4 []
validityIntervalExcludesBlockSlotReason = Constr 17 []

{- | @normalize_native_validity_range(lower, exclusive_upper)@ as Plutus @Data@:
@0 ClosedRange [lower, upper]@, @1 FromNegInf [upper]@, @2 ToPosInf [lower]@,
@3 Always []@, @4 InvalidRange []@.
-}
pnormalizeRangeData :: Term s (PInteger :--> PInteger :--> PData)
pnormalizeRangeData = phoistAcyclic $ plam $ \lower exclUpper ->
  pif
    (lower #== pconstant posixTimeNone)
    ( pif
        (exclUpper #== pconstant posixTimeNone)
        (pconstant (Constr 3 []))
        (pconstrOf 1 [pforgetData (pdata (exclUpper - 1))])
    )
    ( pif
        (exclUpper #== pconstant posixTimeNone)
        (pconstrOf 2 [pforgetData (pdata lower)])
        ( plet (exclUpper - 1) $ \upper ->
            pif
              (upper #< lower)
              (pconstant (Constr 4 []))
              (pconstrOf 0 [pforgetData (pdata lower), pforgetData (pdata upper)])
        )
    )

-- | Reject Phase-2 body @NetworkIdMismatch@ on Direction B before discarding
-- the compiled network id; all other Direction-B reasons have
-- @bodyMismatch@-independent phases and are checked against @FirstFault@ in @step_02@.
pbindInvalidRangeSubject :: Term s (PData :--> PBool :--> PData)
pbindInvalidRangeSubject = phoistAcyclic $ plam $ \subject bodyNetMismatch ->
  pguard
    ( pasInt # pat 1 (pconstrFields subject) #/= pconstant directionWrongfulRejection
        #|| pinvert (bodyNetMismatch #&& pconstr (popenedRejectionReasonV1 # subject) (\rTag _ -> rTag #== 5))
    )
    subject

{- | @invalid_range/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@, @hub_oracle@, @protocol_params_policy_id@.
-}
invalidRangeStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
invalidRangeStep01 env = plam $ \step02Hash threadPolicy hub paramsD ctx ->
  plet
    ( plam $ \subject bodyNetMismatch refs timeD lower exclUpper ->
        pconstrOf
          0
          [ pbindInvalidRangeSubject # subject # bodyNetMismatch
          , pforgetData (pdata (pblockSlotFromTime # pfindProtocolParamsSlotConfig (pasByteStr # paramsD) refs # (pasInt # timeD)))
          , pnormalizeRangeData # lower # exclUpper
          ]
    )
    $ \mkState ->
      psubjectStep01WithBlockTime
        env
        True
        step02Hash
        threadPolicy
        hub
        ( \src ->
            mkState
              # src.ssSubject
              # pnetworkOrderContext env src.ssView.body
              # src.ssReferenceInputs
              # src.ssBlockTimeD
              # src.ssView.body.validityIntervalStart
              # src.ssView.body.validityIntervalEnd
        )
        ctx

{- | @invalid_range/step_02@. Parameters, in blueprint order:
@fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@computation_thread_token_policy_id@.
-}
invalidRangeStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
invalidRangeStep02 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) $
      pats [0, 1, 2] (pconstrFields (pat 0 optFields)) $ \case
        [subject, slotD, rangeD] ->
          pguard (psubjectIsCanonical # subject) $
            plet (pasInt # slotD) $ \slot ->
              pconstr rangeD $ \rangeTag rangeFields ->
                plet
                  ( pcaseInt
                      rangeTag
                      [ -- 0: ClosedRange { lower, upper }
                        pnonEmpty rangeFields $ \lowerD afterLower ->
                          slot #< pasInt # lowerD #|| pasInt # pat 0 afterLower #< slot
                      , -- 1: FromNegInf { upper }
                        pasInt # pat 0 rangeFields #< slot
                      , -- 2: ToPosInf { lower }
                        slot #< pasInt # pat 0 rangeFields
                      , -- 3: Always
                        pconstant False
                      , -- 4: InvalidRange
                        pconstant False
                      ]
                  )
                  $ \excludesSlot ->
                    pif
                      (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulAcceptance)
                      (rangeTag #== 4 #|| excludesSlot)
                      ( plet (popenedRejectionReasonV1 # subject) $ \reason ->
                          pif
                            (reason #== pconstant validityIntervalMalformedReason)
                            (rangeTag #/= 4)
                            ( pif
                                (reason #== pconstant validityIntervalExcludesBlockSlotReason)
                                (pinvert excludesSlot)
                                ( (rangeTag #== 4 #&& pinvert (pleafAdmitsPhase subject (pconstant False) 3))
                                    #|| (excludesSlot #&& pinvert (pleafAdmitsPhaseExclusive subject (pconstant False) 7))
                                )
                            )
                      )
        _ -> perror
