{- | @onchain/aiken/lib/midgard/fraud-proofs/field-opening-v1.ak@
(@fraud_proofs/field_opening_v1@): how a step after its family's first
reaches one of the nine committed fields of the transaction its thread
disputes.

The thread's 'Anchor' and the half it anchors are known when a script is
built: @NativeTxAnchorV1@ is a Haskell value here, and a caller whose anchor
depends on a field index read on chain branches on it itself. The redeemer's
@FieldOpeningV1@ is @Data@, read by position: its constructor must be the
anchor's half (0 with a body anchor, 1 with a witness anchor).

What every opening binds: the compact bytes of the opening must re-derive the
anchor's tx-id; under a witness anchor their @witness_set_hash@ must be the
anchored one, and the opening's witness set must hash to it before any of its
commitments is read; the view is then held to the commitment at the field
index of those structures. The caller must hold the anchor from its thread's
state, written by the family's first step from the structure the block
committed, and must pass the field index as its own literal or from thread
state, never from a redeemer.

Aiken's pairing (@field_pairs_with@: the half the anchor was paid under is
the half the field lives in) is held by the door wherever the door opens the
field index given: under a body anchor that is the body-only door and under a
witness anchor the witness-only one, each of which refuses the other half's
indices. It is a guard of its own ('ppaired') only where the door would not
refuse: a resume, whose door opens the field the checkpoint names, and the
materialising doors under a witness anchor.

@opened_witness_field_grammar_certification@ is
'popenedFieldGrammarCertification' under a 'WitnessAnchor' (the Aiken function
skips the pairing, and the witness-only door refuses what the pairing would);
@anchored_body_tx@ is 'panchoredNativeTx' of a 'BodyTxOpening';
@source_kind_of_anchor@ is the source kind of
`Compact.pverifyTxCompactCborV1`, which refuses any kind but 0 and 1.

Lazy calls, for the callers' placement: in @opened_certified_field_item@ and
@opened_certified_field_item_count@ the certificate is read and bound only on
the @Some@ arm, after the door; every other call here runs on every path.
-}
module Midgard.FaultProof.FieldOpening (
  -- * §2.5's field table
  spendInputsFieldIndex,
  referenceInputsFieldIndex,
  outputsFieldIndex,
  requiredObserversFieldIndex,
  requiredSignersFieldIndex,
  mintFieldIndex,
  scriptWitnessesFieldIndex,
  addressWitnessesFieldIndex,
  redeemersFieldIndex,
  firstWitnessSetFieldIndex,

  -- * Anchors and handles
  bindAcceptedOrRecordForced,
  Anchor (..),
  TxOpening (..),
  Anchored,
  pfieldOpening,
  panchoredNativeTx,
  anchoredNativeTxVersion,
  punanchoredValidityCodeOf,
  panchoredFieldView,
  panchoredFieldWalk,

  -- * One field
  popenedFieldView,
  popenedFieldWalk,
  presumeOpenedFieldWalk,
  presumeOpenedBodyFieldWalk,
  popenedWholeFieldView,
  popenedCommittedPreimage,
  pfoldOpenedField,

  -- * Through a field grammar certificate
  popenedCertifiedField,
  popenedByRoute,
  popenedCertifiedFieldItem,
  popenedCertifiedFieldItemCount,

  -- * Grammar certification in the thread
  popenResumable,
  popenResumableView,
  presumeGrammarAt,
  presumeGrammarView,
  pbodyGrammarCursor,
  pcertifyBodyGrammar,
  popenedFieldGrammarCertification,
  presumeOpenedFieldGrammarCertification,
  popenedCertifiedFieldWalkFromGrammar,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.SubjectStep (pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (popenAcceptedSubjectV1Of)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pfieldsN, pguard, pisNone, pnonEmpty, (#&&))
import Midgard.Lib.NativeTx.Compact (TxCompactView (..), pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.FieldAccess.Doors (Envelope (..), Source (..), pfieldViewBy, pmaterialisedFieldPreimage, pmaterialisedFieldView)
import Midgard.Lib.NativeTx.FieldAccess.Views (Door (..), FieldView (..), Half (..), Verified (..), WitnessSet, noWitnessSet, pfieldItemAt, pfieldItemCount, pfieldView, pprovisionalFieldItemCount, punreadWitnessSet, pwitnessSetFromData, pwitnessSetFromDataLazy)
import Midgard.Lib.NativeTx.FieldGrammarCertificateReader (CertifiedFieldGrammar, pcertifiedFieldGrammarAt, pcertifiedFieldItemAt, pcertifiedFieldItemCount)
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkFold, pwalkIsComplete)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint,
  pcertifyFieldGrammarBudget,
  pdecodeFieldGrammarCheckpoint,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  popenCertifiedFieldWalkFromGrammarCommitment,
  presumeBodyFieldWalkFromCommitment,
  presumeFieldGrammarCertificationFromCommitment,
  presumeFieldWalkFromCommitment,
  pwalkAtStart,
  pwalkAtStartWithCount,
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- §2.5's field table ------------------------------------------------------------

spendInputsFieldIndex, referenceInputsFieldIndex, outputsFieldIndex, requiredObserversFieldIndex, requiredSignersFieldIndex, mintFieldIndex :: Integer
spendInputsFieldIndex = 0
referenceInputsFieldIndex = 1
outputsFieldIndex = 2
requiredObserversFieldIndex = 3
requiredSignersFieldIndex = 4
mintFieldIndex = 5

scriptWitnessesFieldIndex, addressWitnessesFieldIndex, redeemersFieldIndex :: Integer
scriptWitnessesFieldIndex = 6
addressWitnessesFieldIndex = 7
redeemersFieldIndex = 8

-- | @first_witness_set_field_index@: fields 0 to 5 are the body's, 6 to 8 the witness set's.
firstWitnessSetFieldIndex :: Integer
firstWitnessSetFieldIndex = scriptWitnessesFieldIndex

-- | Bind an accepted transaction now, or leave its forced counterpart
-- pending. The next step needs either the source or the witness-set hash.
bindAcceptedOrRecordForced ::
  Env ->
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  (NativeTxMove s -> Term s PByteString) ->
  Term s PData ->
  Term s PUnit
bindAcceptedOrRecordForced env hub threadPolicy acceptedHash forcedHash evidence =
  classicStep threadPolicy [txReferenceInputs] $ \args continue ->
    pconstr args $ \arm fields ->
      pcaseInt
        arm
        [ nativeTxContinue env hub (pat 0 fields) continue $ \ntx ->
            pguard (pisNone # ntx.move.thread.state) $
              ntx.move.nextHash #== acceptedHash
                #&& ntx.move.nextState #== pconstrOf 0 [popenAcceptedSubjectV1Of ntx.txId ntx.view, pB (evidence ntx)]
        , pnonEmpty fields $ \input rest ->
            pnonEmpty rest $ \output _ ->
              continue (pasInt # input) (pasInt # output) $ \move ->
                pguard (pisNone # move.thread.state) $
                  move.nextHash #== forcedHash #&& pisNone # move.nextState
        ]

-- Anchors and handles -----------------------------------------------------------

{- | @NativeTxAnchorV1@, from thread state: the tx-id and the source kind,
and for the witness-set fields the @witness_set_hash@, which the tx-id does
not commit.
-}
data Anchor s
  = -- | the tx-id and the source kind
    BodyAnchor (Term s PByteString) (Term s PInteger)
  | -- | the tx-id, the witness-set hash and the source kind
    WitnessAnchor (Term s PByteString) (Term s PByteString) (Term s PInteger)

{- | @NativeTxOpeningV1@: the compact bytes, and for the witness-set fields
the witness set as the redeemer's @Data@. Both are the prover's.
-}
data TxOpening s
  = BodyTxOpening (Term s PByteString)
  | WitnessTxOpening (Term s PByteString) (Term s PData)

{- | @AnchoredNativeTxV1@: compact structures checked against the thread's
anchor. Only 'panchoredNativeTx' gives one. The witness set stays @Data@
until a field is opened, as Aiken encodes it at each door.
-}
data Anchored s = Anchored
  { anchoredVerified :: Verified s
  , anchoredWitnessSet :: Maybe (Term s PData)
  }

{- | A @FieldOpeningV1@ for an anchor: the transaction half and the carriage
(@tx_opening_of@ and @carriage_of@). A constructor that is not the anchor's
half fails, as @anchored_native_tx@ fails the pair. Fields after the carriage
are not looked at.
-}
pfieldOpening :: Anchor s -> Term s PData -> (TxOpening s -> Term s PData -> Term s r) -> Term s r
pfieldOpening anchor opening k =
  pconstr opening $ \tag fields ->
    pnonEmpty fields $ \compact rest -> case anchor of
      BodyAnchor {} -> pguard (tag #== 0) $ k (BodyTxOpening (pasByteStr # compact)) (pnonEmpty rest const)
      WitnessAnchor {} ->
        pguard (tag #== 1) $
          pnonEmpty rest $ \witnessSet afterWitnessSet ->
            k (WitnessTxOpening (pasByteStr # compact) witnessSet) (pnonEmpty afterWitnessSet const)

{- | @anchored_native_tx@: the compact bytes must re-derive the anchor's
tx-id under its source kind (0 normal, 1 forced, any other fails), and under
a witness anchor their @witness_set_hash@ must be the anchored one. An
opening of one half under an anchor of the other fails. All of it runs before
the continuation.

It binds the compact structures to the thread's transaction; nothing per
field. The caller must hold the anchor from thread state.
-}
panchoredNativeTx :: TxOpening s -> Anchor s -> (Anchored s -> Term s r) -> Term s r
panchoredNativeTx (BodyTxOpening compact) (BodyAnchor txIdTerm kind) k =
  plet txIdTerm $ \txId ->
    pverifyTxCompactCborV1 kind txId compact $ \view -> k (Anchored (Verified txId view) Nothing)
panchoredNativeTx (WitnessTxOpening compact witnessSetTerm) (WitnessAnchor txIdTerm witnessSetHash kind) k =
  plet txIdTerm $ \txId ->
    pverifyTxCompactCborV1 kind txId compact $ \view ->
      -- The tx-id commits the body alone: the hash must come from the thread.
      pguard (view.witnessSetHash #== witnessSetHash) $
        plet witnessSetTerm $ \witnessSet -> k (Anchored (Verified txId view) (Just witnessSet))
panchoredNativeTx _ _ _ = perror

-- | @anchored_native_tx_version@: 1, the only version a verified compact structure has.
anchoredNativeTxVersion :: Integer
anchoredNativeTxVersion = 1

{- | @unanchored_validity_code_of@: the validity code in the compact bytes,
which the anchor does NOT cover; a forced source has none and fails. The term
fails then: bind it where Aiken calls the function.
-}
punanchoredValidityCodeOf :: Anchored s -> Term s PInteger
punanchoredValidityCodeOf anchored =
  pmatch anchored.anchoredVerified.verifiedCompact.validityCode $ \case
    PJust code -> code
    PNothing -> perror

{- | @field_pairs_with@, as a guard: the half the handle was opened under is
the half the field index lies in. An index below 0 pairs with a body handle
and one above 8 with a witness handle, as in Aiken.
-}
ppaired :: Anchored s -> Term s PInteger -> Term s r -> Term s r
ppaired anchored fieldIndex = pguard $ case anchored.anchoredWitnessSet of
  Nothing -> fieldIndex #< pconstant firstWitnessSetFieldIndex
  Just _ -> pconstant (firstWitnessSetFieldIndex - 1) #< fieldIndex

-- | The door half a handle opens its own half's fields through.
phalf :: Anchored s -> (Half -> WitnessSet s -> Term s r) -> Term s r
phalf anchored k = case anchored.anchoredWitnessSet of
  Nothing -> k BodyField noWitnessSet
  Just witnessSet -> pwitnessSetFromData witnessSet (k WitnessField)

-- | The source of a materialising door for a handle.
psource :: Anchored s -> Source s
psource anchored = Compact anchored.anchoredVerified anchored.anchoredWitnessSet

{- | @anchored_field_view@: the walked door of the handle's half at the field,
which refuses a field of the other half. It binds the view to the commitment
at that index of the anchored structures.
-}
panchoredFieldView ::
  Anchored s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> Term s r) ->
  Term s r
panchoredFieldView anchored fieldIndexTerm carriage refs policy k =
  phalf anchored $ \half witnessSet ->
    pfieldView half Walked anchored.anchoredVerified witnessSet fieldIndexTerm carriage refs policy $ \_ view -> k view

{- | @anchored_field_walk@: 'panchoredFieldView' and the walk at item 0. A
view whose count is provisional (a variable-width field under tier 3) fails
before the continuation, whatever it reads.
-}
panchoredFieldWalk ::
  Anchored s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
panchoredFieldWalk anchored fieldIndexTerm carriage refs policy k =
  plet fieldIndexTerm $ \fieldIndex ->
    panchoredFieldView anchored fieldIndex carriage refs policy $ \view ->
      -- Twin of `Opening.popenFieldWalk`, which fixes the any-field door: fold into it.
      pwalkAtStart anchored.anchoredVerified.verifiedTxId fieldIndex view (k view)

-- | A single-field opening for an anchor, and the anchor paid: the handle and the carriage.
popened :: Term s PData -> Anchor s -> (Anchored s -> Term s PData -> Term s r) -> Term s r
popened opening anchor k =
  pfieldOpening anchor opening $ \tx carriage -> panchoredNativeTx tx anchor $ \anchored -> k anchored carriage

-- One field ---------------------------------------------------------------------

-- | @opened_field_view@: 'panchoredNativeTx' then 'panchoredFieldView' for a single-field opening.
popenedFieldView ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> Term s r) ->
  Term s r
popenedFieldView opening anchor fieldIndex refs policy k =
  popened opening anchor $ \anchored carriage -> panchoredFieldView anchored fieldIndex carriage refs policy k

-- | @opened_field_walk@: 'panchoredNativeTx' then 'panchoredFieldWalk'.
popenedFieldWalk ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
popenedFieldWalk opening anchor fieldIndex refs policy k =
  popened opening anchor $ \anchored carriage -> panchoredFieldWalk anchored fieldIndex carriage refs policy k

{- | The witness set for a resume through the any-field door, whose field
index is the checkpoint's (byte 36 of either checkpoint form). For a body
field Aiken's door does not look at the witness set, malformed or not, so
validation and encoding are deferred until a witness-set field is opened.
For a witness-set field a body handle fails in 'pcommitmentFor'.
-}
presumedWitnessSet :: Anchored s -> (WitnessSet s -> Term s r) -> Term s r
presumedWitnessSet anchored k = case anchored.anchoredWitnessSet of
  Nothing -> k punreadWitnessSet
  Just witnessSet -> pwitnessSetFromDataLazy witnessSet k

{- | @resume_opened_field_walk@: the anchor and the pairing for the field
index given, then the walk resumed from the bytes whose digest is the
committed one.

The view is of the field the CHECKPOINT names, held to that field's
commitment; the field index given is only paired with the anchor's half, as
in Aiken. The caller must hold the committed digest from thread state: it is
what ties the checkpoint's field to the one the thread walks.
-}
presumeOpenedFieldWalk ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
presumeOpenedFieldWalk opening anchor fieldIndex committed checkpointTerm refs policy k =
  plet checkpointTerm $ \checkpoint ->
    popened opening anchor $ \anchored carriage ->
      ppaired anchored fieldIndex $ case anchored.anchoredWitnessSet of
        Nothing -> presumeBodyFieldWalkFromCommitment anchored.anchoredVerified committed checkpoint carriage refs policy k
        Just _ ->
          presumedWitnessSet anchored $ \witnessSet ->
            presumeFieldWalkFromCommitment anchored.anchoredVerified witnessSet committed checkpoint carriage refs policy k

{- | @resume_opened_body_field_walk@: a body opening under a body anchor (any
other pair fails), and the walk resumed through the body-only door for the
field the checkpoint names. No field index is paired.
-}
presumeOpenedBodyFieldWalk ::
  Term s PData ->
  Anchor s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
presumeOpenedBodyFieldWalk opening anchor committed checkpoint refs policy k = case anchor of
  BodyAnchor {} ->
    popened opening anchor $ \anchored carriage ->
      presumeBodyFieldWalkFromCommitment anchored.anchoredVerified committed checkpoint carriage refs policy k
  WitnessAnchor {} -> perror

{- | @opened_whole_field_view@: the field materialised under every tier and
its envelope walked to the exact end, so its count is authenticated.
-}
popenedWholeFieldView ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> Term s r) ->
  Term s r
popenedWholeFieldView opening anchor fieldIndexTerm refs policy k =
  plet fieldIndexTerm $ \fieldIndex ->
    popened opening anchor $ \anchored carriage ->
      ppaired anchored fieldIndex $
        pmaterialisedFieldView EnvelopeWalked (psource anchored) fieldIndex carriage refs policy $ \_ view -> k view

{- | @opened_committed_preimage@: the field's flat bytes, held to its
commitment and to nothing about their shape. The term fails when a check
does: bind it where Aiken calls the function.
-}
popenedCommittedPreimage ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString
popenedCommittedPreimage opening anchor fieldIndexTerm refs policy =
  plet fieldIndexTerm $ \fieldIndex ->
    popened opening anchor $ \anchored carriage ->
      ppaired anchored fieldIndex $
        pmaterialisedFieldPreimage (psource anchored) fieldIndex carriage refs policy

{- | @fold_opened_field@: every item of an opened field folded in order, the
budget the field's authenticated count, and the walk complete at the end. A
view whose count is provisional fails.

The view and the position must be the pair one opening gave: completion is a
property of the position alone.
-}
pfoldOpenedField ::
  (FieldView s, FieldWalkCheckpoint s) ->
  Term s a ->
  (Term s a -> Term s PInteger -> Term s PByteString -> Term s a) ->
  (Term s a -> Term s r) ->
  Term s r
pfoldOpenedField (view, checkpoint) state step k =
  pwalkFold view checkpoint (pfieldItemCount view) state step $ \folded final ->
    pguard (pwalkIsComplete final) (k folded)

-- Through a field grammar certificate -------------------------------------------

{- | The certificate at a reference input, bound to the field a handle just
opened: the handle's tx-id, the field index, the commitment the door
extracted and the view's length.
-}
pcertifiedFor ::
  Anchored s ->
  Term s PInteger ->
  Term s PByteString ->
  FieldView s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (CertifiedFieldGrammar s -> Term s r) ->
  Term s r
pcertifiedFor anchored fieldIndex fieldHash view grammarRef refs grammarPolicy =
  pcertifiedFieldGrammarAt refs grammarRef grammarPolicy anchored.anchoredVerified.verifiedTxId fieldIndex fieldHash view.fvTotal

{- | @opened_certified_field@: the field through the resumable door (a
variable-width count stays provisional) and the field grammar certificate at
reference input @grammarRef@, bound to this transaction, field, commitment
and length. The certificate is found and bound before the continuation,
whatever the continuation reads.
-}
popenedCertifiedField ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  (FieldView s -> CertifiedFieldGrammar s -> Term s r) ->
  Term s r
popenedCertifiedField opening anchor fieldIndexTerm grammarRef refsTerm policy grammarPolicy k =
  plet fieldIndexTerm $ \fieldIndex ->
    plet refsTerm $ \refs ->
      popened opening anchor $ \anchored carriage ->
        phalf anchored $ \half witnessSet ->
          pfieldView half Resumable anchored.anchoredVerified witnessSet fieldIndex carriage refs policy $ \fieldHash view ->
            pcertifiedFor anchored fieldIndex fieldHash view grammarRef refs grammarPolicy (k view)

{- | The door both certified-item routes share: resumable for @Some@ (a
grammar certificate at that reference input), walked for @None@. The route is
an @Option<Int>@ as @Data@; the continuation gets the index for @Some@.
-}
popenedByRoute ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  (FieldView s -> Term s r) ->
  (FieldView s -> CertifiedFieldGrammar s -> Term s r) ->
  Term s r
popenedByRoute opening anchor fieldIndexTerm route refsTerm policy grammarPolicy direct certified =
  plet fieldIndexTerm $ \fieldIndex ->
    plet refsTerm $ \refs ->
      pconstr route $ \routeTag routeFields ->
        plet (routeTag #== 0) $ \some ->
          popened opening anchor $ \anchored carriage ->
            phalf anchored $ \half witnessSet ->
              pfieldViewBy half some anchored.anchoredVerified witnessSet fieldIndex carriage refs policy $ \fieldHash view ->
                pif
                  some
                  (pcertifiedFor anchored fieldIndex fieldHash view (pasInt # pnonEmpty routeFields const) refs grammarPolicy (certified view))
                  (direct view)

{- | @opened_certified_field_item@: the payload of an item. @None@: the walked
door and @field_item_at@. @Some(i)@: the resumable door, the certificate at
reference input @i@ bound as 'popenedCertifiedField' binds it, and the item
through its waypoints. The term fails when a check does: bind it where Aiken
calls the function.
-}
popenedCertifiedFieldItem ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString
popenedCertifiedFieldItem opening anchor fieldIndex itemIndexTerm route refs policy grammarPolicy =
  plet itemIndexTerm $ \itemIndex ->
    popenedByRoute
      opening
      anchor
      fieldIndex
      route
      refs
      policy
      grammarPolicy
      (\view -> pfieldItemAt view itemIndex)
      (\view certified -> pcertifiedFieldItemAt view certified itemIndex)

{- | @opened_certified_field_item_count@: the item count. @None@:
@field_item_count@ of the walked door's view, which refuses a variable-width
field under tier 3. @Some(i)@: the count the bound certificate records. The
term fails when a check does: bind it where Aiken calls the function.
-}
popenedCertifiedFieldItemCount ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger
popenedCertifiedFieldItemCount opening anchor fieldIndex route refs policy grammarPolicy =
  popenedByRoute opening anchor fieldIndex route refs policy grammarPolicy pfieldItemCount (\_ certified -> pcertifiedFieldItemCount certified)

-- Grammar certification in the thread -------------------------------------------

-- | Open a half known at build time. Also pass the carriage to callers
-- that distinguish certified bytes from a whole preimage.
popenResumable ::
  Anchor s ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PByteString -> FieldView s -> Term s r) ->
  Term s r
popenResumable anchor opening field refs policy k =
  popened opening anchor $ \anchored carriage ->
    phalf anchored $ \half witnessSet ->
      pfieldView half Resumable anchored.anchoredVerified witnessSet field carriage refs policy (k carriage)

type OpenView r =
  PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PBool :--> (PInteger :--> PInteger :--> PByteString) :--> (PInteger :--> PInteger) :--> r

-- | Pass the view across a shared UPLC lambda without reopening the field.
popenResumableView ::
  Anchor s ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s (OpenView r) ->
  Term s r
popenResumableView anchor opening field refs policy next =
  popenResumable anchor opening field refs policy $ \_ commitment view ->
    next # commitment # view.fvStride # view.fvDeclared # view.fvHeaderLen # view.fvTotal # view.fvProvisional # view.fvRead # view.fvByteAt

-- | Bind the decoded checkpoint to the reopened field. Each continuation
-- must either require exact completion or certify with a positive budget.
-- The latter reads the next header and checks its end in the walk itself.
pgrammarMatchesView :: Term s PByteString -> FieldView s -> FieldGrammarCheckpoint s -> Term s PBool
pgrammarMatchesView commitment view gc =
  gc.gcCommitment #== commitment
    #&& gc.gcTotal #== view.fvTotal
    #&& gc.gcDeclared #== view.fvDeclared
    #&& view.fvHeaderLen #<= gc.gcOffset

pgrammarDigest :: Term s PByteString -> Term s PByteString
pgrammarDigest bytes = pblake2b_256 # (pconstant grammarCheckpointDomain <> bytes)

-- | Authenticate the checkpoint before opening the field it names.
-- The caller must advance with a positive budget or check completion.
presumeGrammarView ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PInteger :--> OpenView r :--> r) ->
  (FieldView s -> FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
presumeGrammarView txId committed bytes open k =
  pdecodeFieldGrammarCheckpoint bytes $ \gc ->
    pguard (pgrammarDigest bytes #== committed #&& gc.gcTxId #== txId) $
      open # gc.gcFieldIndex # plam
        ( \commitment stride declared headerLen total provisional readRange byteAt ->
            let view = FieldView stride declared headerLen total provisional readRange byteAt
             in pguard
                  (pgrammarMatchesView commitment view {fvDeclared = pprovisionalFieldItemCount view} gc)
                  -- Reuse the bound values instead of slicing the bytes again.
                  (k view gc {gcCommitment = commitment, gcTotal = total})
        )

-- | Resume a field already opened by a fixed-index witness step.
-- The caller must advance with a positive budget or check completion.
presumeGrammarAt ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  FieldView s ->
  Term s PByteString ->
  Term s PByteString ->
  (FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
presumeGrammarAt txId field commitment view committed bytes k =
  pdecodeFieldGrammarCheckpoint bytes $ \gc ->
    pguard
      ( pgrammarDigest bytes #== committed
          #&& gc.gcTxId #== txId
          #&& gc.gcFieldIndex #== field
          #&& pgrammarMatchesView commitment view gc
      )
      (k gc)

-- | The certification-only step opens the field directly. The two-arm
-- step supplies its shared door instead. Both give a provisional count.
pcertifyBodyGrammar ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  ((Term s PByteString -> FieldView s -> Term s r) -> Term s r) ->
  (Term s PByteString -> FieldView s -> FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
pcertifyBodyGrammar txId field digest bytes budget open k =
  pdecodeFieldGrammarCheckpoint bytes $ \gc ->
    pguard (0 #< budget #&& gc.gcFieldIndex #== field #&& gc.gcTxId #== txId #&& pgrammarDigest bytes #== digest) $
      open $ \commitment view ->
        pguard (pgrammarMatchesView commitment view gc)
          $ pcertifyFieldGrammarBudget view gc budget (k commitment view)

-- | Open or certify a variable-width body field. Both arms share one door
-- and one continuation. Families supply their own state around the cursor.
pbodyGrammarCursor ::
  Integer ->
  Integer ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PData -> Term s PBool -> Term s PBool -> Term s r) ->
  Term s r
pbodyGrammarCursor prev target arm rest cursor completeD refs policy k =
  pfieldsN 4 (pconstrFields cursor) $ \case
    [bound, current, phase, digest] -> \_ ->
      pats [2, 3] (pconstrFields (pat 0 (pconstrFields bound))) $ \case
        [kindD, txIdD] ->
          plet (pasByteStr # txIdD) $ \txId ->
            plet (pasInt # kindD) $ \kind ->
              plet (plam (k bound)) $ \done ->
                let field = pconstant target
                    next tag hash = pconstrOf 0 [bound, pconstant (I target), pconstant (Constr tag []), pB hash]
                    certifying commitment total declared index offset =
                      let hash = pgrammarCheckpointHashFn # txId # field # commitment # total # declared # index # offset
                       in done # next 0 hash # pconstant False # pconstant False
                    open opening onOpened =
                      popenResumable (BodyAnchor txId kind) opening field refs policy $ \_ commitment view ->
                        plet (pprovisionalFieldItemCount view) $ \declared ->
                          onOpened # commitment # view.fvHeaderLen # view.fvTotal # declared # view.fvRead # view.fvByteAt
                 in plet (plam open) $ \openBody ->
                      pcaseInt
                        arm
                        [ pguard (pfromBoolData # completeD #&& pasInt # current #== pconstant prev) $
                            openBody # pat 0 rest # plam (\commitment headerLen total declared _ _ -> certifying commitment total declared 0 headerLen)
                        , pfieldsN 3 rest $ \case
                            [opening, bytesD, budgetD] -> \_ ->
                              plet (pasInt # budgetD) $ \budget ->
                                pguard (pasInt # current #== field #&& pconstr phase (\t _ -> t #== 0)) $
                                  plet (pasByteStr # bytesD) $ \bytes ->
                                    let reopen use =
                                          openBody # opening # plam
                                            (\commitment headerLen total declared readRange byteAt ->
                                              use commitment (FieldView 0 declared headerLen total (pconstant True) readRange byteAt)
                                            )
                                     in pcertifyBodyGrammar txId field (pasByteStr # digest) bytes budget reopen $ \commitment view advanced ->
                                          pif
                                            (pfieldGrammarIsComplete advanced)
                                            ( let walk = pwalkAtStartWithCount txId field view view.fvDeclared
                                               in done # next 1 (pfieldWalkCheckpointHash walk) # pconstant True # pwalkIsComplete walk
                                            )
                                            (certifying commitment view.fvTotal view.fvDeclared advanced.gcNext advanced.gcOffset)
                            _ -> \_ -> perror
                        ]
        _ -> perror
    _ -> \_ -> perror

pgrammarCheckpointHashFn ::
  Term s (PByteString :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pgrammarCheckpointHashFn = phoistAcyclic $ plam $ \txId fieldIdx commitment total declared next offset ->
  pfieldGrammarCheckpointHash (FieldGrammarCheckpoint txId fieldIdx commitment total declared next offset)

{- | @opened_field_grammar_certification@: the field through the resumable
door, which must leave its count provisional, and the grammar position at
item 0, carrying the commitment the door extracted.
-}
popenedFieldGrammarCertification ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
popenedFieldGrammarCertification opening anchor fieldIndexTerm refs policy k =
  plet fieldIndexTerm $ \fieldIndex ->
    popened opening anchor $ \anchored carriage ->
      phalf anchored $ \half witnessSet ->
        -- Twin of `Opening.openGrammar` (private there): fold into it.
        pfieldView half Resumable anchored.anchoredVerified witnessSet fieldIndex carriage refs policy $ \commitment view ->
          plet (pprovisionalFieldItemCount view) $ \declared ->
            k view (FieldGrammarCheckpoint anchored.anchoredVerified.verifiedTxId fieldIndex commitment view.fvTotal declared 0 view.fvHeaderLen)

{- | @resume_opened_field_grammar_certification@: the anchor and the pairing
for the field index given, then the grammar position resumed from the bytes
whose digest is the committed one, for the field the CHECKPOINT names (see
'presumeOpenedFieldWalk').
-}
presumeOpenedFieldGrammarCertification ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldGrammarCheckpoint s -> Term s r) ->
  Term s r
presumeOpenedFieldGrammarCertification opening anchor fieldIndex committed checkpointTerm refs policy k =
  plet checkpointTerm $ \checkpoint ->
    popened opening anchor $ \anchored carriage ->
      ppaired anchored fieldIndex $
        presumedWitnessSet anchored $ \witnessSet ->
          presumeFieldGrammarCertificationFromCommitment anchored.anchoredVerified witnessSet committed checkpoint carriage refs policy k

{- | @opened_certified_field_walk_from_grammar@: a resumed grammar position
that is complete, turned into the walk at item 0 with the certified count.
-}
popenedCertifiedFieldWalkFromGrammar ::
  Term s PData ->
  Anchor s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
popenedCertifiedFieldWalkFromGrammar opening anchor fieldIndex committed checkpointTerm refs policy k =
  plet checkpointTerm $ \checkpoint ->
    popened opening anchor $ \anchored carriage ->
      ppaired anchored fieldIndex $
        presumedWitnessSet anchored $ \witnessSet ->
          popenCertifiedFieldWalkFromGrammarCommitment anchored.anchoredVerified witnessSet committed checkpoint carriage refs policy k
