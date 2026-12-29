{- | The native-script scan of @onchain/aiken/lib/midgard/native-script-scan-v1.ak@
(@midgard/native_script_scan_v1@): the canonical node readers of a Cardano
native script's CBOR, the frame algebra a caller folds child verdicts with,
and the staged structure machine whose state between transactions is a
control record (@NativeScriptStructureControlV1@) and a hash chain of frames.

Records are Plutarch SOP structs, built strictly as Aiken builds them; an
@Option@ is 'PMaybe'. The one-shot predicate
(@payload_structure_is_canonical_v1@ and its two helpers) is reached from no
validator and is not ported.

A node is read only in its shortest form: an array head @82@ or @83@, a tag
byte 0 to 5, then the payload. The token readers below check those bytes
directly instead of reading two general heads: @head_at_v1@ admits exactly
these spellings for an array of two or three and a tag of 0 to 5, and every
other spelling of the head or the tag gives no token in the Aiken function.

Values of the Aiken types only: a frame or a control built by a caller from
anything but these functions is taken as it is, read by position.

For the caller lanes:

* Each owes a ShapeOnly case for a redeemer frame with an extra field: the
  frame hash is computed over a canonical re-encoding of the fields read, so
  padding cannot change a hash.
* The ledger decodes an @atLeast@ threshold as a signed @Int@, so L1 accepts a
  negative @m@ (always satisfied), while this scan reads major type 0 only and
  refuses it. Whether Midgard's transaction format admits such a script
  (@docs/spec/midgard-tx.md@ §5.3) decides whether a native-script fraud proof
  could convict a script L1 accepts; not settled here.
-}
module Midgard.Lib.NativeScript.Scan (
  -- * Constants
  signatureNode,
  allNode,
  atLeastNode,
  afterNode,
  beforeNode,
  maxNativeScriptNodes,
  maxNativeScriptDepth,
  stageToken,
  stageFrame,
  stageFinalize,
  stageTerminal,

  -- * Records
  PVersionedScriptHeaderV1 (..),
  PNativeScriptTokenHeadV1 (..),
  PNativeScriptTokenV1 (..),
  PNativeScriptFrameV1 (..),
  PNativeFrameResultV1 (..),
  PStructureControlV1 (..),
  PStructureStepV1 (..),

  -- * Node readers
  pversionedScriptHeaderV1,
  ptokenHeadAtV1,
  ptokenHeadIsWellFormedV1,
  psignaturePayloadAtV1,
  pallOrAnyPayloadAtV1,
  patLeastPayloadAtV1,
  ptimelockPayloadAtV1,
  ptokenAtV1,

  -- * Frames
  pframeFromData,
  phashFrameV1,
  phashFrameUnchecked,
  pframeForTokenV1,
  pemptyContainerResultV1,
  papplyChildV1,
  papplyChildUnchecked,

  -- * The staged structure machine
  pstructureControlIsWellFormedV1,
  pinitialStructureControlV1,
  pencodeStructureControlV1,
  pstructureControlFromDataV1,
  pdecodeStructureControlV1,
  pstructureTokenStepV1,
  pstructureFrameStepV1,
  pfinalizeStructureV1,
  pstructureTerminalIsExactV1,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), PCborNonNeg (..), pheadAtMajor, preadCanonicalNonNeg)
import Midgard.Lib.Data (pcaseInt, pconsByte, pconstrFields, pfieldsN, pguard, pinvert, pnoMore, (#&&), (#/=), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Builtin.ByteString (pintegerToByteString, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants -----------------------------------------------------------------------

signatureNode, allNode, atLeastNode, afterNode, beforeNode :: Integer
signatureNode = 0
allNode = 1
atLeastNode = 3
afterNode = 4
beforeNode = 5

maxNativeScriptNodes, maxNativeScriptDepth :: Integer
maxNativeScriptNodes = 16_384
maxNativeScriptDepth = 16_384

stageToken, stageFrame, stageFinalize, stageTerminal :: Integer
stageToken = 0
stageFrame = 1
stageFinalize = 2
stageTerminal = 3

-- | @frame_domain@, ASCII @MidgardNativeScriptScanFrameV1@.
frameDomain :: ByteString
frameDomain = "MidgardNativeScriptScanFrameV1"

-- Records -------------------------------------------------------------------------

-- | @VersionedScriptHeaderV1 { language_tag, payload_offset, payload_length }@.
data PVersionedScriptHeaderV1 (s :: S) = PVersionedScriptHeaderV1 (Term s PInteger) (Term s PInteger) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PVersionedScriptHeaderV1 instance PlutusType PVersionedScriptHeaderV1

-- | @NativeScriptTokenHeadV1 { outer_length, tag, next_offset }@.
data PNativeScriptTokenHeadV1 (s :: S) = PNativeScriptTokenHeadV1 (Term s PInteger) (Term s PInteger) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PNativeScriptTokenHeadV1 instance PlutusType PNativeScriptTokenHeadV1

-- | @NativeScriptTokenV1 { kind, next_offset, child_count, required, key_hash, slot }@.
data PNativeScriptTokenV1 (s :: S)
  = PNativeScriptTokenV1 (Term s PInteger) (Term s PInteger) (Term s PInteger) (Term s PInteger) (Term s PByteString) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PNativeScriptTokenV1 instance PlutusType PNativeScriptTokenV1

-- | @NativeScriptFrameV1 { tail, kind, child_count, remaining, valid_count, required }@.
data PNativeScriptFrameV1 (s :: S)
  = PNativeScriptFrameV1 (Term s PByteString) (Term s PInteger) (Term s PInteger) (Term s PInteger) (Term s PInteger) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PNativeScriptFrameV1 instance PlutusType PNativeScriptFrameV1

-- | @NativeFrameResultV1@: @NativeFramePending { frame }@ or @NativeFrameComplete { tail, valid }@.
data PNativeFrameResultV1 (s :: S)
  = PNativeFramePending (Term s PNativeScriptFrameV1)
  | PNativeFrameComplete (Term s PByteString) (Term s PBool)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PNativeFrameResultV1 instance PlutusType PNativeFrameResultV1

{- | @NativeScriptStructureControlV1 { version, stage, start_offset, cursor,
end_offset, stack_root, stack_depth, node_count }@.
-}
data PStructureControlV1 (s :: S)
  = PStructureControlV1
      (Term s PInteger)
      (Term s PInteger)
      (Term s PInteger)
      (Term s PInteger)
      (Term s PInteger)
      (Term s PByteString)
      (Term s PInteger)
      (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PStructureControlV1 instance PlutusType PStructureControlV1

-- | @NativeScriptStructureStepResultV1@.
data PStructureStepV1 (s :: S)
  = PStructureAdvanced (Term s PStructureControlV1)
  | PStructureInvalid
  | PStructureNodeLimit
  | PStructureDepthLimit
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PStructureStepV1 instance PlutusType PStructureStepV1

-- Local helpers ---------------------------------------------------------------------

none :: Term s (PMaybe a)
none = pcon PNothing

some :: Term s a -> Term s (PMaybe a)
some = pcon . PJust

byte :: Term s PInteger -> Term s PByteString -> Term s PByteString
byte b rest = pconsByte # b # rest

withHead :: Integer -> Term s PByteString -> Term s PInteger -> Term s r -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
withHead major bytes offset onNone onSome = pmatch (pheadAtMajor major bytes offset) $ \case
  PCborHeadV1 next value -> onSome next value
  PNoCborHeadV1 -> onNone

token :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s (PMaybe PNativeScriptTokenV1)
token kind next count required key slot = some (pcon (PNativeScriptTokenV1 kind next count required key slot))

{- | @cbor.serialise@ of an integer that is not negative: its shortest
major-type-0 head below @2^64@, the bignum @serialiseData@ writes from there.
It is @Midgard.Lib.NativeTx.Codec.pcborUint@ with a bignum fallback, and
@Midgard.Lib.ScriptProof.pserialiseNat@ is its twin: one shared writer is owed.
-}
puint :: Term s (PInteger :--> PByteString)
puint = phoistAcyclic $ plam $ \n ->
  pif (n #< 24) (byte n (pconstant "")) $
    pif (n #< 256) (byte 24 (byte n (pconstant ""))) $
      pif (n #< 65_536) (byte 25 (byte (pquot # n # 256) (byte (prem # n # 256) (pconstant "")))) $
        pif (n #< 4_294_967_296) (byte 26 (pintegerToByteString # pmostSignificantFirst # 4 # n)) $
          pif
            (n #< 18_446_744_073_709_551_616)
            (byte 27 (pintegerToByteString # pmostSignificantFirst # 8 # n))
            (pserialiseData # pforgetData (pdata n))

{- | @encode_definite_bytes@ of a root or tail that is empty or 32 bytes long,
after a constant prefix.
-}
prootBytes :: ByteString -> Term s PByteString -> Term s PByteString
prootBytes prefix root = pif (root #== pconstant "") (pconstant (prefix <> "\x40")) (pconstant (prefix <> "\x58\x20") <> root)

-- Node readers ----------------------------------------------------------------------

{- | @versioned_script_header_v1(first_chunk, item_length)@: the item's
@[language, payload]@ head, a language of 0, 3 or 128 and a payload byte
string ending exactly at @item_length@. The array head is the byte @82@ and
the language one of @00@, @03@, @18 80@: the only spellings @head_at_v1@
admits for those values.
-}
pversionedScriptHeaderV1 :: Term s (PByteString :--> PInteger :--> PMaybe PVersionedScriptHeaderV1)
pversionedScriptHeaderV1 = phoistAcyclic $ plam $ \chunk itemLength ->
  plet (plengthBS # chunk) $ \len ->
    plet
      ( plam $ \language at -> withHead 2 chunk at none $ \start n ->
          pif (start + n #== itemLength) (some (pcon (PVersionedScriptHeaderV1 language start n))) none
      )
      $ \payload ->
        pif
          (1 #< len #&& pbyteAt chunk 0 #== 0x82)
          ( plet (pbyteAt chunk 1) $ \first ->
              pif
                (first #== 0 #|| first #== 3)
                (payload # first # 2)
                (pif (first #== 0x18 #&& 2 #< len #&& pbyteAt chunk 2 #== 0x80) (payload # 128 # 3) none)
          )
          none

-- | @token_head_at_v1(window, window_offset)@: an array head and an unsigned tag after it.
ptokenHeadAtV1 :: Term s (PByteString :--> PInteger :--> PMaybe PNativeScriptTokenHeadV1)
ptokenHeadAtV1 = phoistAcyclic $ plam $ \window offset ->
  withHead 4 window offset none $ \afterOuter outer ->
    withHead 0 window afterOuter none $ \next tag -> some (pcon (PNativeScriptTokenHeadV1 outer tag next))

-- | @token_head_is_well_formed_v1(head)@: a tag of 0 to 5 and the arity it needs.
ptokenHeadIsWellFormedV1 :: Term s (PNativeScriptTokenHeadV1 :--> PBool)
ptokenHeadIsWellFormedV1 = phoistAcyclic $ plam $ \h -> pmatch h $ \(PNativeScriptTokenHeadV1 outer tag _) ->
  0 #<= tag #&& tag #<= 5 #&& outer #== pif (tag #== 3) 3 2

{- The payload readers take the bytes, the payload's offset in them and
@base@, the absolute offset of the bytes' first byte (Aiken's
@absolute_offset - window_offset@): a token's @next_offset@ is @base@ plus the
offset after its payload. -}

-- | A signature payload: exactly @58 1c@ and 28 bytes, all inside the bytes.
sigAt :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s (PMaybe PNativeScriptTokenV1)
sigAt w p base =
  pif
    (0 #<= p #&& p + 30 #<= plengthBS # w #&& pbyteAt w p #== 0x58 #&& pbyteAt w (p + 1) #== 0x1c)
    (token 0 (base + p + 30) 0 0 (psliceBS # (p + 2) # 28 # w) 0)
    none

containerAt :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s (PMaybe PNativeScriptTokenV1)
containerAt w p base kind = withHead 4 w p none $ \next n ->
  pif (n #<= pconstant maxNativeScriptNodes) (token kind (base + next) n 0 (pconstant "") 0) none

atLeastAt :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s (PMaybe PNativeScriptTokenV1)
atLeastAt w p base = withHead 0 w p none $ \afterRequired required ->
  withHead 4 w afterRequired none $ \next n ->
    pif (n #<= pconstant maxNativeScriptNodes) (token 3 (base + next) n required (pconstant "") 0) none

timelockAt :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s (PMaybe PNativeScriptTokenV1)
timelockAt w p base kind = withHead 0 w p none $ \next slot -> token kind (base + next) 0 0 (pconstant "") slot

-- | @signature_payload_at_v1(window, window_offset, absolute_offset)@.
psignaturePayloadAtV1 :: Term s (PByteString :--> PInteger :--> PInteger :--> PMaybe PNativeScriptTokenV1)
psignaturePayloadAtV1 = phoistAcyclic $ plam $ \w off abs' -> sigAt w off (abs' - off)

-- | @all_or_any_payload_at_v1(window, window_offset, absolute_offset, kind)@.
pallOrAnyPayloadAtV1 :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PMaybe PNativeScriptTokenV1)
pallOrAnyPayloadAtV1 = phoistAcyclic $ plam $ \w off abs' kind ->
  pif (kind #== 1 #|| kind #== 2) (containerAt w off (abs' - off) kind) none

-- | @at_least_payload_at_v1(window, window_offset, absolute_offset)@.
patLeastPayloadAtV1 :: Term s (PByteString :--> PInteger :--> PInteger :--> PMaybe PNativeScriptTokenV1)
patLeastPayloadAtV1 = phoistAcyclic $ plam $ \w off abs' -> atLeastAt w off (abs' - off)

-- | @timelock_payload_at_v1(window, window_offset, absolute_offset, kind)@.
ptimelockPayloadAtV1 :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PMaybe PNativeScriptTokenV1)
ptimelockPayloadAtV1 = phoistAcyclic $ plam $ \w off abs' kind ->
  pif (kind #== 4 #|| kind #== 5) (timelockAt w off (abs' - off) kind) none

{- | @token_at_v1(window, window_offset, absolute_offset)@: one whole node head
and payload. Total: every refusal is 'PNothing'.
-}
ptokenAtV1 :: Term s (PByteString :--> PInteger :--> PInteger :--> PMaybe PNativeScriptTokenV1)
ptokenAtV1 = phoistAcyclic $ plam $ \w off abs' ->
  pif
    (0 #<= off #&& off + 1 #< plengthBS # w)
    ( plet (pbyteAt w off) $ \outer -> plet (pbyteAt w (off + 1)) $ \tag ->
        plet (abs' - off) $ \base ->
          let p = off + 2
           in pif
                (outer #== 0x82)
                ( pif (tag #== 0) (sigAt w p base) $
                    pif (tag #== 1 #|| tag #== 2) (containerAt w p base tag) $
                      pif (tag #== 4 #|| tag #== 5) (timelockAt w p base tag) none
                )
                (pif (outer #== 0x83 #&& tag #== 3) (atLeastAt w p base) none)
    )
    none

-- Frames ------------------------------------------------------------------------------

{- | A frame from the @Data@ of the Aiken record, read by position: the
fields' kinds are checked by the reads, the constructor index and any further
field are not. A frame a caller reads from its redeemer is held to the stored
stack root by 'phashFrameV1' (or by 'pstructureFrameStepV1'), which commits
every value read here, so the unread parts change no result.
-}
pframeFromData :: Term s PData -> Term s PNativeScriptFrameV1
pframeFromData d =
  pfieldsN 6 (pconstrFields d) $ \fields _ -> case fields of
    [t, k, c, r, v, q] -> pcon (PNativeScriptFrameV1 (pasByteStr # t) (pasInt # k) (pasInt # c) (pasInt # r) (pasInt # v) (pasInt # q))
    _ -> perror

frameWf ::
  Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PBool
frameWf t k c r v q = frameWfT # t # k # c # r # v # q

-- | The frame checks as one shared function: four of the functions below make them.
frameWfT :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PBool)
frameWfT = phoistAcyclic $ plam $ \tail' kind count remaining valid required ->
  1 #<= kind
    #&& kind #<= 3
    #&& 0 #< count
    #&& count #<= pconstant maxNativeScriptNodes
    #&& 0 #< remaining
    #&& remaining #<= count
    #&& 0 #<= valid
    #&& valid #<= count - remaining
    #&& pif (kind #== 3) (0 #<= required) (required #== 0)
    #&& plet (plengthBS # tail') (\n -> n #== 0 #|| n #== 32)

{- | @hash_frame_v1@ without its well-formedness check, for a frame whose fields
are known to pass it: a tail of 0 or 32 bytes, a kind of 1 to 3.
-}
hashFrame :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString
hashFrame t k c r v q = hashFrameT # t # k # c # r # v # q

hashFrameT :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
hashFrameT = phoistAcyclic $ plam $ \tail' kind count remaining valid required ->
  pblake2b_256
    # ( prootBytes (frameDomain <> "\x86") tail'
          <> byte kind (puint # count <> (puint # remaining <> (puint # valid <> puint # required)))
      )

-- | @hash_frame_v1(frame)@: fails on a frame that is not well formed.
phashFrameV1 :: Term s (PNativeScriptFrameV1 :--> PByteString)
phashFrameV1 = phoistAcyclic $ plam $ \f -> pmatch f $ \(PNativeScriptFrameV1 t k c r v q) ->
  pguard (frameWf t k c r v q) (hashFrame t k c r v q)

{- | @hash_frame_v1(frame)@ without its well-formedness check, for frames
guaranteed well-formed by construction (e.g. 'pframeForTokenV1' or
'papplyChildUnchecked').
-}
phashFrameUnchecked :: Term s (PNativeScriptFrameV1 :--> PByteString)
phashFrameUnchecked = phoistAcyclic $ plam $ \f -> pmatch f $ \(PNativeScriptFrameV1 t k c r v q) ->
  hashFrame t k c r v q

-- | @frame_for_token_v1(token, tail)@.
pframeForTokenV1 :: Term s (PNativeScriptTokenV1 :--> PByteString :--> PMaybe PNativeScriptFrameV1)
pframeForTokenV1 = phoistAcyclic $ plam $ \tok tail' -> pmatch tok $ \(PNativeScriptTokenV1 kind _ count required _ _) ->
  pif
    (1 #<= kind #&& kind #<= 3 #&& 0 #< count #&& count #<= pconstant maxNativeScriptNodes)
    (some (pcon (PNativeScriptFrameV1 tail' kind count count 0 required)))
    none

-- | @empty_container_result_v1(token)@.
pemptyContainerResultV1 :: Term s (PNativeScriptTokenV1 :--> PMaybe PBool)
pemptyContainerResultV1 = phoistAcyclic $ plam $ \tok -> pmatch tok $ \(PNativeScriptTokenV1 kind _ count required _ _) ->
  pif (count #/= 0) none $
    pif (kind #== 1) (some (pconstant True)) $
      pif (kind #== 2) (some (pconstant False)) $
        pif (kind #== 3) (some (required #== 0)) none

applyChildFields ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool ->
  Term s PNativeFrameResultV1
applyChildFields t kind count remaining valid required childValid =
  plet (pif childValid (valid + 1) valid) $ \valid' ->
    pif
      (remaining #== 1)
      ( pcon . PNativeFrameComplete t $
          pif (kind #== 1) (valid' #== count) (pif (kind #== 2) (0 #< valid') (required #<= valid'))
      )
      (pcon (PNativeFramePending (pcon (PNativeScriptFrameV1 t kind count (remaining - 1) valid' required))))

{- | @apply_child_v1(frame, child_valid)@. A caller that revealed the frame
holds it to the committed stack root with 'phashFrameV1' first; on any other
well-formed frame this folds the child into that frame.
-}
papplyChildV1 :: Term s (PNativeScriptFrameV1 :--> PBool :--> PMaybe PNativeFrameResultV1)
papplyChildV1 = phoistAcyclic $ plam $ \f childValid -> pmatch f $ \(PNativeScriptFrameV1 t kind count remaining valid required) ->
  pif
    (frameWf t kind count remaining valid required)
    (some (applyChildFields t kind count remaining valid required childValid))
    none

{- | @apply_child_v1(frame, child_valid)@ without its well-formedness check,
for frames already verified by 'phashFrameV1' or guaranteed well-formed by
'pframeForTokenV1' / 'papplyChildUnchecked'.
-}
papplyChildUnchecked :: Term s (PNativeScriptFrameV1 :--> PBool :--> PNativeFrameResultV1)
papplyChildUnchecked = phoistAcyclic $ plam $ \f childValid -> pmatch f $ \(PNativeScriptFrameV1 t kind count remaining valid required) ->
  applyChildFields t kind count remaining valid required childValid

-- The staged structure machine -------------------------------------------------------

{- | The well-formedness conditions shared by every stage: the version, the
offsets, the bounds, and a root that is empty exactly when the stack is.
-}
controlWf ::
  Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PBool
controlWf v start cursor end root depth nodes = controlWfT # v # start # cursor # end # root # depth # nodes

controlWfT :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PBool)
controlWfT = phoistAcyclic $ plam $ \version start cursor end root depth nodes ->
  version #== 1
    #&& 0 #<= start
    #&& start #< end
    #&& start #<= cursor
    #&& cursor #<= end
    #&& 0 #<= depth
    #&& depth #<= pconstant maxNativeScriptDepth
    #&& 0 #<= nodes
    #&& nodes #<= pconstant maxNativeScriptNodes
    #&& plet (plengthBS # root) (\n -> pif (depth #== 0) (n #== 0) (n #== 32))

{- | The stage's own condition, given 'controlWf' (which already ties the root
to the depth): token, a byte left to read; frame, an open frame; finalize, none
open; terminal, none open, every byte read and at least one node.
-}
stageWf :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PBool
stageWf stage cursor end depth nodes =
  pif (stage #== 0) (cursor #< end) $
    pif (stage #== 1) (0 #< depth) $
      pif (stage #== 2) (depth #== 0) $
        stage #== 3 #&& cursor #== end #&& depth #== 0 #&& 0 #< nodes

-- | Failing 'stageWf' for guarded callers: direct 0..3 @case@ with no prior range tests.
stageWfFail :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PBool
stageWfFail stage cursor end depth nodes =
  pcaseInt
    stage
    [ cursor #< end
    , 0 #< depth
    , depth #== 0
    , cursor #== end #&& depth #== 0 #&& 0 #< nodes
    ]

-- | @structure_control_is_well_formed_v1(control)@.
pstructureControlIsWellFormedV1 :: Term s (PStructureControlV1 :--> PBool)
pstructureControlIsWellFormedV1 = phoistAcyclic $ plam $ \c -> pmatch c $ \(PStructureControlV1 v stage start cursor end root depth nodes) ->
  controlWf v start cursor end root depth nodes #&& stageWf stage cursor end depth nodes

{- | @initial_structure_control_v1(start_offset, total_length)@: fails unless
the start is not negative and the length positive, which is what the
well-formedness check comes to for this control.
-}
pinitialStructureControlV1 :: Term s (PInteger :--> PInteger :--> PStructureControlV1)
pinitialStructureControlV1 = phoistAcyclic $ plam $ \start total ->
  pguard (0 #<= start #&& 0 #< total) $
    pcon (PStructureControlV1 1 (pconstant stageToken) start start (start + total) (pconstant "") 0 0)

-- | The encoding of a well-formed control: its version is 1 and its stage 0 to 3.
encodeControl :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString
encodeControl stage start cursor end root depth nodes =
  pconstant "\x88\x01"
    <> byte stage (puint # start <> (puint # cursor <> (puint # end <> (prootBytes "" root <> (puint # depth <> puint # nodes)))))

-- | @encode_structure_control_v1(control)@: fails on a control that is not well formed.
pencodeStructureControlV1 :: Term s (PStructureControlV1 :--> PByteString)
pencodeStructureControlV1 = phoistAcyclic $ plam $ \c -> pmatch c $ \(PStructureControlV1 v stage start cursor end root depth nodes) ->
  pguard (controlWf v start cursor end root depth nodes #&& stageWfFail stage cursor end depth nodes) $
    encodeControl stage start cursor end root depth nodes

fromData :: Term s PData -> (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
fromData d k =
  pfieldsN 8 (pasList # d) $ \fields rest -> pnoMore rest $ case fields of
    [v, stage, start, cursor, end, root, depth, nodes] ->
      plet (pasInt # v) $ \v' -> plet (pasInt # stage) $ \stage' -> plet (pasInt # start) $ \start' ->
        plet (pasInt # cursor) $ \cursor' -> plet (pasInt # end) $ \end' -> plet (pasByteStr # root) $ \root' ->
          plet (pasInt # depth) $ \depth' -> plet (pasInt # nodes) $ \nodes' ->
            pguard
              (controlWf v' start' cursor' end' root' depth' nodes' #&& stageWfFail stage' cursor' end' depth' nodes')
              (k v' stage' start' cursor' end' root' depth' nodes')
    _ -> perror

{- | @structure_control_from_data_v1(data)@: a list of exactly eight items,
seven integers and the root's bytes, that is a well-formed control; anything
else fails.
-}
pstructureControlFromDataV1 :: Term s (PData :--> PStructureControlV1)
pstructureControlFromDataV1 = phoistAcyclic $ plam $ \d -> fromData d $ \v stage start cursor end root depth nodes ->
  pcon (PStructureControlV1 v stage start cursor end root depth nodes)

{- | @decode_structure_control_v1(control_cbor)@: parses the exact canonical
8-element CBOR array emitted by 'pencodeStructureControlV1' directly without
linking @cbor_deserialise@ or re-encoding; anything else fails. A caller holds
the bytes to its stored commitment first: the decoder only says the bytes are
a control, not that they are this thread's.
-}
pdecodeStructureControlV1 :: Term s (PByteString :--> PStructureControlV1)
pdecodeStructureControlV1 = phoistAcyclic $ plam $ \bytes ->
  plet (plengthBS # bytes) $ \len ->
    pguard (9 #<= len #&& psliceBS # 0 # 2 # bytes #== pconstant "\x88\x01") $
      plet (pbyteAt bytes 2) $ \stage ->
        pmatch (preadCanonicalNonNeg # bytes # len # 3) $ \(PCborNonNeg afterStart start) ->
          pmatch (preadCanonicalNonNeg # bytes # len # afterStart) $ \(PCborNonNeg afterCursor cursor) ->
            pmatch (preadCanonicalNonNeg # bytes # len # afterCursor) $ \(PCborNonNeg afterEnd end) ->
              pguard (afterEnd #< len) $
                plet (pbyteAt bytes afterEnd) $ \rb ->
                  plet
                    ( plam $ \afterRoot root ->
                        withHead 0 bytes afterRoot perror $ \afterDepth depth ->
                          withHead 0 bytes afterDepth perror $ \afterNodes nodes ->
                            pguard
                              ( afterNodes #== len
                                  #&& controlWf 1 start cursor end root depth nodes
                                  #&& stageWfFail stage cursor end depth nodes
                              )
                              (pcon (PStructureControlV1 1 stage start cursor end root depth nodes))
                    )
                    $ \finish ->
                      pif
                        (rb #== 0x40)
                        (finish # (afterEnd + 1) # pconstant "")
                        ( pguard (rb #== 0x58 #&& afterEnd + 34 #<= len #&& pbyteAt bytes (afterEnd + 1) #== 0x20) $
                            finish # (afterEnd + 34) # (psliceBS # (afterEnd + 2) # 32 # bytes)
                        )

advanced :: Term s PStructureControlV1 -> Term s (PMaybe PStructureStepV1)
advanced c = some (pcon (PStructureAdvanced c))

stepTo :: PStructureStepV1 s -> Term s (PMaybe PStructureStepV1)
stepTo = some . pcon

{- | @structure_token_step_v1(control, window, window_offset)@: reads the node
at the cursor from the window (@window_offset@ is the cursor's place in it).
'PNothing' when the control is not a well-formed token-stage control or the
offset is outside the window.

The caller must hold the control to its stored commitment (the encoding's
hash) and the window to the item's commitment before the call: this function
trusts both, and on a control or window that is not the thread's it scans
those bytes from that state.

Aiken re-checks the whole well-formedness of the control it builds
(@advanced_structure_v1@). From a well-formed token-stage control only one of
those conditions can fail: after a container is pushed, the stage stays token
and its cursor may have reached the end. A completed leaf or empty container
always gives a well-formed control. Only that condition is checked again.
-}
pstructureTokenStepV1 :: Term s (PStructureControlV1 :--> PByteString :--> PInteger :--> PMaybe PStructureStepV1)
pstructureTokenStepV1 = phoistAcyclic $ plam $ \c window offset -> pmatch c $ \(PStructureControlV1 v stage start cursor end root depth nodes) ->
  pif
    (stage #== 0 #&& cursor #< end #&& controlWf v start cursor end root depth nodes #&& 0 #<= offset #&& offset #< plengthBS # window)
    ( pmatch (ptokenAtV1 # window # offset # cursor) $ \case
        PNothing -> stepTo PStructureInvalid
        PJust tok -> pmatch tok $ \(PNativeScriptTokenV1 kind next count required _ _) ->
          -- Aiken also refuses `next <= cursor`, which cannot hold: a token ends after its two-byte head.
          pif (end #< next) (stepTo PStructureInvalid) $
            plet (nodes + 1) $ \nodes' ->
              pif (pconstant maxNativeScriptNodes #< nodes') (stepTo PStructureNodeLimit) $
                pif
                  (1 #<= kind #&& kind #<= 3 #&& 0 #< count)
                  ( plet (depth + 1) $ \depth' ->
                      pif (pconstant maxNativeScriptDepth #< depth') (stepTo PStructureDepthLimit) $
                        -- `frame_for_token_v1` gives a frame for every such token: the readers hold a
                        -- child count to the node bound. The frame is well formed, its tail being
                        -- the root of a well-formed control.
                        pif
                          (next #< end)
                          (advanced (pcon (PStructureControlV1 v 0 start next end (hashFrame root kind count count 0 required) depth' nodes')))
                          (stepTo PStructureInvalid)
                  )
                  (advanced (pcon (PStructureControlV1 v (pif (0 #< depth) 1 2) start next end root depth nodes')))
    )
    none

{- | @structure_frame_step_v1(control, frame)@: the revealed top frame, which
must hash to the control's root, records one more completed child. 'PNothing'
when the control is not a well-formed frame-stage control, the frame is not
well formed or does not hash to the root.

The caller holds the control to its stored commitment first; the frame needs
no other check, the hash comparison here being the one that binds it.

Of the well-formedness conditions Aiken re-checks on the result, a pending
frame can fail only the token stage's (a byte left at the cursor), and a
completed one only the tie of the root to the depth: the tail must be empty
exactly when the stack becomes empty. Only those are checked again.
-}
pstructureFrameStepV1 :: Term s (PStructureControlV1 :--> PNativeScriptFrameV1 :--> PMaybe PStructureStepV1)
pstructureFrameStepV1 = phoistAcyclic $ plam $ \c f -> pmatch c $ \(PStructureControlV1 v stage start cursor end root depth nodes) ->
  pmatch f $ \(PNativeScriptFrameV1 t kind count remaining valid required) ->
    pif
      ( stage #== 1
          #&& 0 #< depth
          #&& controlWf v start cursor end root depth nodes
          #&& frameWf t kind count remaining valid required
          #&& hashFrame t kind count remaining valid required #== root
      )
      ( pif
          (remaining #== 1)
          ( plet (depth - 1) $ \depth' ->
              pif
                (pif (depth' #== 0) (t #== pconstant "") (pinvert (t #== pconstant "")))
                (advanced (pcon (PStructureControlV1 v (pif (0 #< depth') 1 2) start cursor end t depth' nodes)))
                (stepTo PStructureInvalid)
          )
          ( pif
              (cursor #< end)
              (advanced (pcon (PStructureControlV1 v 0 start cursor end (hashFrame t kind count (remaining - 1) valid required) depth nodes)))
              (stepTo PStructureInvalid)
          )
      )
      none

{- | @finalize_structure_v1(control)@: a finalize-stage control becomes the
terminal when every byte was read and there was a node. 'PNothing' for a
control that is not a well-formed finalize-stage one. As for the steps, the
caller holds the control to its stored commitment first.
-}
pfinalizeStructureV1 :: Term s (PStructureControlV1 :--> PMaybe PStructureStepV1)
pfinalizeStructureV1 = phoistAcyclic $ plam $ \c -> pmatch c $ \(PStructureControlV1 v stage start cursor end root depth nodes) ->
  pif
    (stage #== 2 #&& depth #== 0 #&& controlWf v start cursor end root depth nodes)
    ( pif
        (cursor #== end #&& 0 #< nodes)
        (advanced (pcon (PStructureControlV1 v 3 start cursor end root depth nodes)))
        (stepTo PStructureInvalid)
    )
    none

-- | @structure_terminal_is_exact_v1(control)@.
pstructureTerminalIsExactV1 :: Term s (PStructureControlV1 :--> PBool)
pstructureTerminalIsExactV1 = phoistAcyclic $ plam $ \c -> pmatch c $ \(PStructureControlV1 v stage start cursor end root depth nodes) ->
  stage #== 3 #&& cursor #== end #&& depth #== 0 #&& 0 #< nodes #&& controlWf v start cursor end root depth nodes
