{- | The parts of @onchain/aiken/lib/midgard/fraud-proofs/proof-thread-substrate-v1.ak@
(@fraud_proofs/proof_thread_substrate_v1@) that the first-fault order
reaches: the constants and @subject_is_canonical_v1@.

A @VerdictSubjectV1@ arrives as @Data@ (thread state) and is read by
position: version, direction, source kind, transaction id, source key,
rejection reason.
-}
module Midgard.FaultProof.Substrate (
  version,
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  psubjectIsCanonical,
  pcanonicalSubject,
) where

import Midgard.Lib.Data (pat, pconstr, pconstrFields, pfieldsN, pguard, pisNone, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @version@.
version :: Integer
version = 1

-- | @direction_wrongful_acceptance@ and @direction_wrongful_rejection@.
directionWrongfulAcceptance, directionWrongfulRejection :: Integer
directionWrongfulAcceptance = 0
directionWrongfulRejection = 1

-- | @subject_is_canonical_v1@.
psubjectIsCanonical :: Term s (PData :--> PBool)
psubjectIsCanonical = phoistAcyclic $ plam $ \subject ->
  pfieldsN 6 (pconstrFields subject) $ \fields _ -> case fields of
    [versionD, direction, sourceKind, txId, sourceKey, reason] ->
      pasInt # versionD #== pconstant version
        #&& plengthBS # (pasByteStr # txId) #== 32
        #&& plet (pasInt # sourceKind) (\kind -> pif (kind #== 0) (accepted direction sourceKey reason) (kind #== 1 #&& forced direction sourceKey reason))
    _ -> perror
  where
    -- `source_key == #""` and `rejection_reason == None` compare with constants: exact.
    accepted direction sourceKey reason =
      pasInt # direction #== pconstant directionWrongfulAcceptance
        #&& pasByteStr # sourceKey #== pconstant ""
        #&& pisNone # reason
    forced direction sourceKey reason =
      0 #< plengthBS # (pasByteStr # sourceKey)
        #&& plet
          (pasInt # direction)
          ( \d ->
              pif
                (d #== pconstant directionWrongfulAcceptance)
                (pisNone # reason)
                -- `when rejection_reason is { Some(_) -> True, None -> False }`.
                (d #== pconstant directionWrongfulRejection #&& pconstr reason (\tag _ -> tag #== 0))
          )

{- | @expect subject_is_canonical_v1(subject)@, then the subject's
@rejection_reason@ (an @Option@ as @Data@).
-}
pcanonicalSubject :: Term s PData -> (Term s PData -> Term s r) -> Term s r
pcanonicalSubject subjectTerm k =
  plet subjectTerm $ \subject ->
    pguard (psubjectIsCanonical # subject) (k (pat 5 (pconstrFields subject)))
