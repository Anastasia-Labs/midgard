{- | The rule of the committed-field-shape fault proof: port of
@onchain/aiken/lib/midgard/fraud-proofs/committed-field-shape/rule.ak@
(@docs/spec/midgard-tx.md@ §12.8).

Once §12.7's §5.1 walk over a committed field preimage ends in an envelope
verdict, 'pshapeVerdictAfterWalk' renders the slot's shape verdict:

- 0 admissible (a §5.1 envelope within §5.4's byte bound whose items match
  the slot's §7.4 fixed stride, or at a walk-derived slot);
- 1 not an envelope (§12.7's fault, deferred rather than convicted);
- 2 above @max_transaction_aggregate_field_bytes@ (§5.4, checked before
  stride);
- 3 wrong fixed-stride arithmetic (@header_len + stride * count /= total@).

@is_committed_field_shape_violation_v1@ is the family's last step,
'Midgard.Validators.FaultProofs.Finalizers.committedFieldShapeStep02'.
-}
module Midgard.FaultProof.CommittedFieldShape.Rule (
  pshapeVerdictAfterWalk,
) where

import Midgard.Lib.Data (pcaseInt, (#/=), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.FieldAccess (fieldStrides, maxTransactionAggregateFieldBytes)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @shape_verdict_after_walk_v1@ with @minimal_array_header_v1@: the shape
verdict for slot @fieldIndex@ over @preimage@ once §12.7's walk ends in
@envelopeVerdict@.

Unlike Aiken, which looks up @field_stride(field_index)@ before checking
@envelope_verdict@, this looks up the stride only once the envelope is
grammatical and within the aggregate byte bound: step 1 has already bounded
@fieldIndex@ to 0..8 inside @pclaimedPreimage@.
-}
pshapeVerdictAfterWalk ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger
pshapeVerdictAfterWalk fieldIndex preimage envelopeVerdict =
  pif (envelopeVerdict #/= 0) 1 $
    plet (plengthBS # preimage) $ \total ->
      plet
        ( plam $ \headerLen count ->
            pif (pconstant maxTransactionAggregateFieldBytes #< total) 2 $
              plet (pcaseInt fieldIndex (pconstant <$> fieldStrides)) $ \stride ->
                pif (stride #== 0 #|| headerLen + stride * count #== total) 0 3
        )
        $ \decide ->
          pif (total #== 0) 1 $
            plet (pbyteAt preimage 0) $ \tag ->
              pif (tag #< 128) 1 $
                pif (tag #< 152) (decide # 1 # (tag - 128)) $
                  pif
                    (tag #== 152)
                    ( pif (total #< 2) 1 $
                        plet (pbyteAt preimage 1) $ \count ->
                          pif (count #< 24) 1 (decide # 2 # count)
                    )
                    ( pif
                        (tag #== 153)
                        ( pif (total #< 3) 1 $
                            plet (pbyteAt preimage 1 * 256 + pbyteAt preimage 2) $ \count ->
                              pif (count #< 256) 1 (decide # 3 # count)
                        )
                        1
                    )
