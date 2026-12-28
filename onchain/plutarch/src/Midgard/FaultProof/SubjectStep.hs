{-# LANGUAGE DuplicateRecordFields #-}

{- | Shared step-01 skeleton for fault-proof families that open a canonical
@VerdictSubjectV1@ from either an accepted L2 transaction (@AcceptedSource@,
constructor 0, via @pass_native_tx_to_next_step_carried@) or a forced
transaction leaf (@ForcedSource@, constructor 1, via @continue@ +
@open_forced_subject_v1@).
-}
module Midgard.FaultProof.SubjectStep (
  SubjectSource (..),
  psubjectStep01,
  pbindOpenedOptionalReason,
  pboolData,
  pfromBoolData,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenAcceptedSubjectV1Of,
  popenForcedSubjectV1,
  popenedRejectionReasonV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pconstr,
  pconstrFields,
  pfieldsN,
  pguard,
  pisNone,
  pnoMore,
  pnonEmpty,
  (#/=),
  (#||),
  (#&&),
 )
import Midgard.Lib.NativeTx.Compact (TxCompactView)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | Authenticated values produced by either arm of @SourceV1@.
data SubjectSource s = SubjectSource
  { ssHeaderFields :: Term s (PBuiltinList PData)
  -- ^ fields of the challenged @HeaderV1@
  , ssSubject :: Term s PData
  -- ^ canonical @VerdictSubjectV1@ opened by this step
  , ssTxId :: Term s PByteString
  -- ^ 32-byte transaction id
  , ssReferenceInputs :: Term s (PBuiltinList PData)
  , ssView :: TxCompactView s
  -- ^ verified compact view of the transaction
  , ssExtraArgs :: Term s (PBuiltinList PData)
  -- ^ any @Args@ fields after the leading @source@ field
  }

{- | Step-01 body for an @AcceptedSource | ForcedSource@ family.

Parameters match the Aiken blueprint order: @step_02_hash@, @thread_policy@,
@hub_oracle@, @ctx@. When @requireNoPriorState@ is @True@, both arms enforce
@expect None = input_state@ (matching @invalid_range/step_01@ and
@invalid_signature/step_01@).
-}
psubjectStep01 ::
  Env ->
  Bool ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (SubjectSource s -> Term s PData) ->
  Term s PData ->
  Term s PUnit
psubjectStep01 env requireNoPriorState step02HashData threadPolicy hub buildState ctx =
  plet (pasByteStr # step02HashData) $ \step02Hash ->
    plet (plam $ \nextHash nextState expected -> nextHash #== step02Hash #&& nextState #== expected) $ \finish ->
      classicStep
        threadPolicy
        [txReferenceInputs]
        ( \args continue ->
            pnonEmpty (pconstrFields args) $ \source extraArgs ->
              pconstr source $ \srcTag srcFields ->
                pcaseInt
                  srcTag
                  [ -- 0: AcceptedSource { inclusion }
                    nativeTxContinue env hub (pat 0 srcFields) continue $ \ntx ->
                      guardPrior ntx.move $
                        plet (popenAcceptedSubjectV1Of ntx.txId ntx.view) $ \subject ->
                          finish
                            # ntx.move.nextHash
                            # ntx.move.nextState
                            # buildState
                              SubjectSource
                                { ssHeaderFields = ntx.header
                                , ssSubject = subject
                                , ssTxId = ntx.txId
                                , ssReferenceInputs = pasList # ntx.move.field txReferenceInputs
                                , ssView = ntx.view
                                , ssExtraArgs = extraArgs
                                }
                  , -- 1: ForcedSource { input_index, output_index, header, membership }
                    pfieldsN 4 srcFields $ \case
                      [inputIndex, outputIndex, header, membership] -> \_ ->
                        continue (pasInt # inputIndex) (pasInt # outputIndex) $ \move ->
                          guardPrior move $
                            popenForcedSubjectV1 move.thread.name header membership $ \subject view ->
                              finish
                                # move.nextHash
                                # move.nextState
                                # buildState
                                  SubjectSource
                                    { ssHeaderFields = pconstrFields header
                                    , ssSubject = subject
                                    , ssTxId = pasByteStr # pat 3 (pconstrFields subject)
                                    , ssReferenceInputs = pasList # move.field txReferenceInputs
                                    , ssView = view
                                    , ssExtraArgs = extraArgs
                                    }
                      _ -> error "pfieldsN 4 binds four fields"
                  ]
        )
        ctx
  where
    guardPrior move
      | requireNoPriorState = pguard (pisNone # move.thread.state)
      | otherwise = id

{- | Bind a freshly opened @VerdictSubjectV1@ to @expectedReason@ whenever its
direction is wrongful rejection; wrongful acceptance passes untouched.
-}
pbindOpenedOptionalReason :: Term s (PData :--> PData :--> PData)
pbindOpenedOptionalReason = phoistAcyclic $ plam $ \subject expectedReason ->
  pguard
    ( pasInt # pat 1 (pconstrFields subject) #/= pconstant directionWrongfulRejection
        #|| popenedRejectionReasonV1 # subject #== expectedReason
    )
    subject

-- | Encode a @PBool@ as Plutus @Data@ (@False = Constr 0 []@, @True = Constr 1 []@).
pboolData :: Term s PBool -> Term s PData
pboolData b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

-- | Decode a Plutus @Data@ @Bool@ (@Constr 0 []@ or @Constr 1 []@; fails otherwise).
pfromBoolData :: Term s (PData :--> PBool)
pfromBoolData = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fields ->
    pnoMore fields (pcaseInt tag [pconstant False, pconstant True])
