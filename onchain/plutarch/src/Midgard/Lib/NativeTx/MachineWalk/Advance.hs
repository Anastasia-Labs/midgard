{- | §10.4 and §10.5 of @onchain/aiken/lib/midgard/native-tx-machine-walk-v1.ak@
(@native_tx_machine_walk_v1@): advancing a walk (@walk_is_complete@ to
@walk_skip_by_walking@) and the spend-input shortcut (@spend_input_at@,
@spend_input_count@), on the checkpoint records of
"Midgard.Lib.NativeTx.MachineWalk.Opening".

@walk_field_index@, @walk_next_item_index@ and @walk_tx_id@ are the record
fields 'wcFieldIndex', 'wcNext' and 'wcTxId'.

Every function takes records of typed terms and reads no @Data@, so there is no
ill-typed input here: a view comes from a door and a checkpoint from an
opening, a resume or an advance. A checkpoint is advanced over the view it was
opened or resumed with; the total and the count it carries are then the view's.

An advance runs its checks and binds the new index and offset before the
continuation, whatever the continuation reads, as Aiken builds the record in
full. Its result keeps what the encoders of @Opening@ rely on: the next index
within the count and the offset within the total (see each function), with the
count and the total unchanged.
-}
module Midgard.Lib.NativeTx.MachineWalk.Advance (
  -- * Reading a position
  pwalkIsComplete,
  pwalkRemaining,

  -- * Advancing
  pwalkNextExtent,
  pwalkNext,
  pwalkFold,
  pwalkSkip,

  -- * Spend and reference inputs
  pspendInputAt,
  pspendInputCount,
) where

import Midgard.Lib.Data (pguard, (#&&), (#||))
import Midgard.Lib.NativeTx.Components (MidgardTxInput, pdecodeMidgardTxInputCbor)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  FieldView (..),
  fixedItemWrapperBytes,
  pfieldItemAt,
  pfieldItemCount,
  pfieldItemHeaderAt,
  spendInputStride,
 )
import Midgard.Lib.NativeTx.MachineWalk.Opening (FieldWalkCheckpoint (..))
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @walk_is_complete@.
pwalkIsComplete :: FieldWalkCheckpoint s -> Term s PBool
pwalkIsComplete wc = wc.wcNext #== wc.wcItemCount

-- | @walk_remaining@: the items still to visit.
pwalkRemaining :: FieldWalkCheckpoint s -> Term s PInteger
pwalkRemaining wc = wc.wcItemCount - wc.wcNext

{- | @walk_next_extent@: the payload offset and length of the item at the
position, and the position one past it. The head at the offset must decode; on
a fixed-stride field its length must be the stride's; the item must end within
the total, and at it exactly when it is the last.

The item must also be one of the count: Aiken does not ask, and steps a
position already at its count when a head is found there and the item ends the
field, to a next index past the count that its encoder then refuses. Such a
position sits before the end of a field declaring no item, and comes only from
@open_certified_field_walk_from_grammar_commitment@ over a grammar position no
certification reaches. Refusing the step is what keeps the next index within
the count here; the offset is within the total by the end check.
-}
pwalkNextExtent ::
  FieldView s ->
  FieldWalkCheckpoint s ->
  (Term s PInteger -> Term s PInteger -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
pwalkNextExtent view wc k =
  pfieldItemHeaderAt view wc.wcOffset $ \payload len ->
    pguard (view.fvStride #== 0 #|| len #== view.fvStride - pconstant fixedItemWrapperBytes) $
      plet (payload + len) $ \end ->
        plet (wc.wcNext + 1) $ \reached ->
          pguard
            ( pif
                (reached #< wc.wcItemCount)
                (end #<= wc.wcTotal)
                (reached #== wc.wcItemCount #&& end #== wc.wcTotal)
            )
            $ k payload len wc {wcNext = reached, wcOffset = end}

{- | @walk_next@: the item at the position and the position one past it. The
item is read before the continuation, as Aiken builds the pair in full: under
tier 3 the read is what checks the chunks the payload lies in.
-}
pwalkNext :: FieldView s -> FieldWalkCheckpoint s -> (Term s PByteString -> FieldWalkCheckpoint s -> Term s r) -> Term s r
pwalkNext view wc k =
  pwalkNextExtent view wc $ \payload len advanced ->
    plet (view.fvRead # payload # len) $ \item -> k item advanced

{- | @walk_fold@: at most @budget@ items from the position, each folded into
the state with its index. A negative budget fails; no budget or a complete
position returns the state and the position as they are. Every item is read
and every step applied whether or not the step or the continuation uses them.
The result is the given position or one 'pwalkNext' gave.
-}
pwalkFold ::
  FieldView s ->
  FieldWalkCheckpoint s ->
  Term s PInteger ->
  Term s a ->
  (Term s a -> Term s PInteger -> Term s PByteString -> Term s a) ->
  (Term s a -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
pwalkFold view wc budgetTerm initial step k =
  plet budgetTerm $ \budget ->
    pguard (0 #<= budget) $
      ( pfix $ \self -> plam $ \left state next offset ->
          let here = wc {wcNext = next, wcOffset = offset}
           in pif
                (left #== 0 #|| pwalkIsComplete here)
                (k state here)
                (pwalkNext view here $ \item advanced -> self # (left - 1) # step state next item # advanced.wcNext # advanced.wcOffset)
      )
        # budget
        # initial
        # wc.wcNext
        # wc.wcOffset

{- | @walk_skip@ with @walk_skip_by_walking@: the position @count@ items on.
A negative count or a target past the count fails. On a fixed-stride field the
offset is arithmetic and nothing is read: the target is within the count, so
the offset is within the total (the door held the view's header, stride and
count to it) and at it when the target is the count. Otherwise every item
between is stepped over by 'pwalkNext', payload read included.
-}
pwalkSkip :: FieldView s -> FieldWalkCheckpoint s -> Term s PInteger -> (FieldWalkCheckpoint s -> Term s r) -> Term s r
pwalkSkip view wc countTerm k =
  plet countTerm $ \count ->
    plet (wc.wcNext + count) $ \target ->
      pguard (0 #<= count #&& target #<= wc.wcItemCount) $
        plet (plam $ \next offset -> k wc {wcNext = next, wcOffset = offset}) $ \done ->
          pif
            (0 #< view.fvStride)
            (done # target # (view.fvHeaderLen + view.fvStride * target))
            ( ( pfix $ \self -> plam $ \left next offset ->
                  pif
                    (left #== 0)
                    (done # next # offset)
                    (pwalkNext view wc {wcNext = next, wcOffset = offset} $ \_ advanced -> self # (left - 1) # advanced.wcNext # advanced.wcOffset)
              )
                # count
                # wc.wcNext
                # wc.wcOffset
            )

{- | @spend_input_at@: the input at an index of a field-0 or field-1 view,
located by arithmetic. The view must have the input stride; the wrapper is
held to it and the 38 bytes decoded before the continuation. Aiken's width
check is the decoder's.
-}
pspendInputAt :: FieldView s -> Term s PInteger -> (MidgardTxInput s -> Term s r) -> Term s r
pspendInputAt view index k =
  pguard (view.fvStride #== pconstant spendInputStride) $
    pdecodeMidgardTxInputCbor (pfieldItemAt view index) k

{- | @spend_input_count@: the count of a view with the input stride. The term
fails for any other view: bind it where Aiken calls the function.
-}
pspendInputCount :: FieldView s -> Term s PInteger
pspendInputCount view = pguard (view.fvStride #== pconstant spendInputStride) (pfieldItemCount view)
