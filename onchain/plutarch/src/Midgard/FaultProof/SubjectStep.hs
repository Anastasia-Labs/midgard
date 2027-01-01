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
  psubjectStep01WithBlockTime,
  pbindOpenedOptionalReason,
  pboolData,
  pfromBoolData,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Common (phash28)
import Midgard.FaultProof.NativeTx (nativeTxContinueWith, pchallengedBlock, pchallengedBlockPayload, pwithSourceParts)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenAcceptedSubjectV1Of,
  popenedRejectionReasonV1,
  pwithForcedSubjectParts,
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
import Midgard.Lib.LinkedList (pnodeKey)
import Midgard.Lib.NativeTx.Compact (TxCompactView)
import Midgard.Lib.NativeTx.Compact.Source (pverifyTxProofSourceV1)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | Authenticated values produced by either arm of @SourceV1@.
data SubjectSource s = SubjectSource
  { ssHeaderFields :: Term s (PBuiltinList PData)
  -- ^ fields of the challenged @HeaderV1@
  , ssBlockTimeD :: Term s PData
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
psubjectStep01 = subjectStep False

-- | Invalid range needs the queue node even for forced transactions.
psubjectStep01WithBlockTime ::
  Env ->
  Bool ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (SubjectSource s -> Term s PData) ->
  Term s PData ->
  Term s PUnit
psubjectStep01WithBlockTime = subjectStep True

subjectStep ::
  Bool ->
  Env ->
  Bool ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (SubjectSource s -> Term s PData) ->
  Term s PData ->
  Term s PUnit
subjectStep withTime env requireNoPriorState step02HashData threadPolicy hub buildState ctx =
  plet (pasByteStr # step02HashData) $ \step02Hash ->
    let runWith openBlock =
          classicStep
            threadPolicy
            [txReferenceInputs]
            ( \args continue ->
                pnonEmpty (pconstrFields args) $ \source extraArgs ->
                  pconstr source $ \srcTag srcFields ->
                    -- Source tags match the compact verifier's normal/forced kinds.
                    -- Share verification before constructing the view, whose fields
                    -- are lazy Haskell projections, not a single on-chain term.
                    plet
                      ( plam $ \nextHash nextState refs header time txId compact witnessSet lengths forcedSubject ->
                          pverifyTxProofSourceV1 srcTag txId compact witnessSet lengths $ \view _ ->
                            plet (pif (srcTag #== 0) (popenAcceptedSubjectV1Of txId view) forcedSubject) $ \subject ->
                              nextHash #== step02Hash
                                #&& nextState #== buildState (SubjectSource header (pforce time) subject txId refs view extraArgs)
                      )
                      $ \finish ->
                        let opened move header time txId compact witnessSet lengths subject =
                              guardPrior move $
                                finish
                                  # move.nextHash
                                  # move.nextState
                                  # (pasList # move.field txReferenceInputs)
                                  # header
                                  # pdelay time
                                  # txId
                                  # compact
                                  # witnessSet
                                  # lengths
                                  # subject
                         in pcaseInt
                              srcTag
                              [ nativeTxContinueWith openBlock pwithSourceParts env (pat 0 srcFields) continue $ \move header time txId _ (compact, witnesses, lengths) ->
                                  opened move header time txId compact witnesses lengths (pconstant (Constr 1 []))
                              , pfieldsN 2 srcFields $ \case
                                  [inputIndex, outputIndex] -> \fields ->
                                    continue (pasInt # inputIndex) (pasInt # outputIndex) $ \move ->
                                      let forced header time membership =
                                            pwithForcedSubjectParts header membership $ \subject txId compact witnesses lengths ->
                                              opened move (pconstrFields header) time txId compact witnesses lengths subject
                                       in if withTime
                                            then pfieldsN 3 fields $ \case
                                              [hubIdx, nodeIdx, membership] -> \_ ->
                                                openBlock (pasList # move.field txReferenceInputs) (pasInt # hubIdx) (pasInt # nodeIdx) move.thread.name $ \header time ->
                                                  forced header time membership
                                              _ -> const perror
                                            else pnonEmpty fields $ \header more ->
                                              pguard (phash28 header #== pnodeKey 4 move.thread.name) $
                                                forced header perror (pat 0 more)
                                  _ -> const perror
                              ]
            )
            ctx
     in if withTime
          then
            plet (pasByteStr # hub) $ \hubBytes ->
              plet (plam $ \refs hubIdx nodeIdx name -> pchallengedBlockPayload hubBytes refs hubIdx nodeIdx name) $ \loadPayload ->
                runWith $ \refs hubIdx nodeIdx name k ->
                  pnonEmpty (pconstrFields (loadPayload # refs # hubIdx # nodeIdx # name)) $ \header more ->
                    k header (pat 0 more)
          else runWith (pchallengedBlock (pasByteStr # hub))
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
