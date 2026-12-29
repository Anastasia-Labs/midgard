{- | The resumable scan of a Midgard transaction output's bytes, of
@onchain/aiken/lib/midgard/ledger-output-scan-v1.ak@
(@midgard/ledger_output_scan_v1@): one step per token of the output map
(@docs/spec/midgard-tx.md@ §5.5) or per stretch of a datum or reference-script
payload, with the facts read so far carried in a control record.

A control is 'PScanControl': the 23-element @PBuiltinList PData@ of the Aiken
record's fields (its @Constr 0@ fields without the outer constructor tag). Aiken
assembles that record by hand from raw reads (@control_fields_v1@), so the
compiled record keeps each item as it came and an item of the wrong kind fails
where it is first read, not where the control is decoded. Keeping the list
directly matches Aiken's runtime representation, makes datum conversion O(1)
('pfromControlData', 'ptoControlData'), makes 'pinitialControl' a single
compile-time constant, and lets every step and 'pfinishWellFormed' share the
untouched suffix of the 23 fields without unpacking or rebuilding them.

A step never fails on a control of the Aiken type that is well formed: every
refusal of the output's bytes is 'PNothing', which callers read as "this
output is not canonical".

Sizes. A step adds to @cardano_value_size@ the number of bytes its token
took, where Aiken adds the lengths of the token's parts encoded again. They
are equal: the canonical CBOR readers admit only the shortest head, which is
the one @cbor.serialise@, @encode_definite_bytes@ and @major_head_length@ give
for the same argument. For the same reason, @step_asset@ hashes the raw
@asset_name ‖ quantity@ slice from the window directly instead of re-encoding
them, and appends to the already well-formed frontier without re-walking it.

What a step checks of its result. Aiken checks every control a step builds
with @control_is_well_formed@ and three conditions on the cursor. From a
well-formed control a step can break only four of those, which are checked
('landing', 'sized', and at each site): the cursor may pass the end of the
output, the value size may pass its cap, a third optional field may be counted,
and the count of policies left may go below zero. The others hold by
construction:

* version: never written.
* stage: every step writes a constant from 0 to 7 or keeps it.
* cursor not negative, not before the old one: a token ends after its first
  byte, which is at the cursor; a payload step adds a positive count.
* progress (cursor moved or stage changed): as above, and the one step that
  takes no byte moves stage 4 to 7.
* map entry count: written once, from a head held to 2 to 4.
* address: written once, after checking the canonical 29- or 57-byte header.
* lovelace, asset count per policy, payload left, datum and script lengths:
  arguments of heads, so not negative; a payload step takes off at most what
  is left.
* value size not negative: only added to.
* policy-asset cursor: set to 0 or raised by one.
* policies: the current one is written from bytes held to 28, cleared, or
  kept; the previous one takes the current one, which the asset step holds to
  28 bytes first.
* previous asset name: a name held to 32 bytes, or cleared.
* frontier: carrying a 32-byte leaf into a well-formed frontier of fewer than
  @2^32 - 1@ leaves yields the well-formed frontier of one more.
* datum span: an offset from a cursor (not negative) with a length held
  above zero.
* reference script: a language held to 0, 3 or 128, an item offset one past
  the cursor and a payload offset at least three past that.
-}
module Midgard.Lib.LedgerOutput.Scan (
  -- * Constants
  version,
  stageRequiredFields,
  stageValueHeader,
  stagePolicyHeader,
  stageAsset,
  stageOptionalField,
  stageDatumPayload,
  stageReferenceScriptPayload,
  stageTerminal,
  initialControlCbor,

  -- * The control
  PScanControl (..),
  PScanControlFields (..),
  pfromControlData,
  ptoControlData,
  pwithScanControl,
  pwithScanPosition,
  pinitialControl,
  pcontrolIsWellFormed,
  pencodeControl,
  pcontrolFromData,
  pdecodeWrittenControl,

  -- * The scan
  pstep,
  pstepWellFormed,
  pstepHeaders,
  pstepHeadersWellFormed,
  pstepAssets,
  pstepAssetsWellFormed,
  pstepOptional,
  pstepOptionalWellFormed,
  pfinish,
  pfinishWellFormed,
  pterminalIsExact,
  pterminalIsExactWellFormed,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.Cbor.Deserialise (envelopeBound, pdecode)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pconsByte, pconstrFields, pdropList, pfieldsN, pguard, pnoMore, pnonEmpty, (#&&), (#||))
import Midgard.Lib.LedgerOutput (pisCanonicalAddress)
import Midgard.Lib.LedgerOutput.Commitment (maxCardanoValueCborBytes)
import Midgard.Lib.NativeTx.Codec (pbyteAt, pcborUint)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (maximumLeafCount, pencodeFrontier, pfrontierIsWellFormed)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -----------------------------------------------------------------------

-- | @version@.
version :: Integer
version = 1

stageRequiredFields, stageValueHeader, stagePolicyHeader, stageAsset, stageOptionalField, stageDatumPayload, stageReferenceScriptPayload, stageTerminal :: Integer
stageRequiredFields = 0
stageValueHeader = 1
stagePolicyHeader = 2
stageAsset = 3
stageOptionalField = 4
stageDatumPayload = 5
stageReferenceScriptPayload = 6
stageTerminal = 7

-- | @initial_control_cbor_v1@: 'pencodeControl' of 'pinitialControl', which the tests hold it to.
initialControlCbor :: ByteString
initialControlCbor = "\x97\x01\x00\x00\x00\x00\x40\x00\x00\x00\x00\x00\x40\x40\x40\x00\x80\x20\x00\x00\x20\x20\x20\x00"

-- | A payload step stops at each multiple of this many bytes: @bounded_item_v1.chunk_bytes@.
chunkBytes :: Integer
chunkBytes = 4_095

uint64Bound :: Integer
uint64Bound = 18_446_744_073_709_551_616

-- Twin of Midgard.Lib.LedgerOutput.Commitment.assetLeafPrefix (private there).
assetLeafPrefix :: ByteString
assetLeafPrefix = "MidgardLedgerOutputAssetLeafV1\x83\x58\x1c"

-- Twin of Midgard.Lib.ValidationMerkle.branchDomain (private there).
branchDomain :: ByteString
branchDomain = "MidgardValidationMerkleBranchV1"

-- The control ---------------------------------------------------------------------

{- | @LedgerOutputScanControlV1@ as its 23-element @PBuiltinList PData@ of
fields (item 15 is @ListData@ of @FrontierPeak@ constructors; every other item
is the @Data@ of an integer or byte string).
-}
newtype PScanControl (s :: S) = PScanControl (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PScanControl)

-- | Named view of all 23 fields of a 'PScanControl' for callers that read many fields.
data PScanControlFields (s :: S) = PScanControlFields
  { controlVersion :: Term s PData
  , stage :: Term s PData
  , cursor :: Term s PData
  , mapEntryCount :: Term s PData
  , optionalFieldCount :: Term s PData
  , address :: Term s PData
  , lovelace :: Term s PData
  , cardanoValueSize :: Term s PData
  , policyRemaining :: Term s PData
  , assetRemaining :: Term s PData
  , policyAssetCursor :: Term s PData
  , previousPolicy :: Term s PData
  , currentPolicy :: Term s PData
  , previousAssetName :: Term s PData
  , assetCount :: Term s PData
  , assetPeaks :: Term s (PBuiltinList PData)
  , datumOffset :: Term s PData
  , datumLength :: Term s PData
  , payloadRemaining :: Term s PData
  , referenceScriptLanguage :: Term s PData
  , referenceScriptItemOffset :: Term s PData
  , referenceScriptOffset :: Term s PData
  , referenceScriptLength :: Term s PData
  }

-- | Zero-copy conversion from a @Constr 0 [23 items]@ datum or redeemer.
pfromControlData :: Term s PData -> Term s PScanControl
pfromControlData d = pcon (PScanControl (pconstrFields d))

-- | Zero-copy conversion to a @Constr 0 [23 items]@ datum or redeemer.
ptoControlData :: Term s PScanControl -> Term s PData
ptoControlData c = pforgetData (pconstrBuiltin # 0 # pto c)

-- | Stage and cursor of an already decoded or locally constructed control.
pwithScanPosition :: Term s PScanControl -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pwithScanPosition control k =
  pats [1, 2] (pto control) $ \case
    [stageD, cursorD] -> k (pasInt # stageD) (pasInt # cursorD)
    _ -> perror

-- | Unpacks all 23 fields of a 'PScanControl' in one list walk.
pwithScanControl :: Term s PScanControl -> (PScanControlFields s -> Term s r) -> Term s r
pwithScanControl control k =
  pfieldsN 23 (pto control) $ \fs _ -> case fs of
    [v, st, cu, entries, opt, addr, coin, vsz, prem, arem, pac, ppol, cpol, pan, acnt, peaks, doff, dlen, payrem, rlang, ritem, roff, rlen] ->
      k
        PScanControlFields
          { controlVersion = v
          , stage = st
          , cursor = cu
          , mapEntryCount = entries
          , optionalFieldCount = opt
          , address = addr
          , lovelace = coin
          , cardanoValueSize = vsz
          , policyRemaining = prem
          , assetRemaining = arem
          , policyAssetCursor = pac
          , previousPolicy = ppol
          , currentPolicy = cpol
          , previousAssetName = pan
          , assetCount = acnt
          , assetPeaks = pasList # peaks
          , datumOffset = doff
          , datumLength = dlen
          , payloadRemaining = payrem
          , referenceScriptLanguage = rlang
          , referenceScriptItemOffset = ritem
          , referenceScriptOffset = roff
          , referenceScriptLength = rlen
          }
    _ -> perror

-- | Hoisted @MkCons@ on @Data@ so list updates never re-force the builtin.
pconsD :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pconsD = phoistAcyclic pconsBuiltin

consAll :: [Term s PData] -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
consAll xs tailList = foldr (\x acc -> pconsD # x # acc) tailList xs

int :: Term s PData -> Term s PInteger
int d = pasInt # d

bytes :: Term s PData -> Term s PByteString
bytes d = pasByteStr # d

intD :: Integer -> Term s PData
intD = pconstant . PD.I

noBytes :: Term s PData
noBytes = pconstant (PD.B "")

none :: Term s (PMaybe a)
none = pcon PNothing

someList :: Term s (PBuiltinList PData) -> Term s (PMaybe PScanControl)
someList = pcon . PJust . pcon . PScanControl

-- | The result when the condition holds, and no result otherwise.
provided :: Term s PBool -> Term s (PMaybe a) -> Term s (PMaybe a)
provided condition result = pif condition result none

-- | Balanced concatenation of byte-string chunks (reduces bytes copied by @appendByteString@).
catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

-- | @initial_control_v1@: a single compile-time constant list.
pinitialControl :: Term s PScanControl
pinitialControl =
  pcon . PScanControl $
    pconstant @(PBuiltinList PData)
      [ PD.I version
      , PD.I stageRequiredFields
      , PD.I 0
      , PD.I 0
      , PD.I 0
      , PD.B ""
      , PD.I 0
      , PD.I 0
      , PD.I 0
      , PD.I 0
      , PD.I 0
      , PD.B ""
      , PD.B ""
      , PD.B ""
      , PD.I 0
      , PD.List []
      , PD.I (-1)
      , PD.I 0
      , PD.I 0
      , PD.I (-1)
      , PD.I (-1)
      , PD.I (-1)
      , PD.I 0
      ]

-- | Empty, or 28 bytes.
pemptyOrHash :: Term s (PData :--> PBool)
pemptyOrHash = phoistAcyclic $ plam $ \d -> plet (bytes d) $ \b -> b #== pconstant "" #|| plengthBS # b #== 28

{- | @control_is_well_formed@, walking the 23-element list in the exact order
of the Aiken conjunction: a field is unwrapped only when the conjunction
reaches it, so an ill-kinded field fails there and is never touched after an
earlier false conjunct. On a control of the Aiken type it never fails.
-}
pcontrolIsWellFormed :: Term s (PScanControl :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \control ->
  pnonEmpty (pto control) $ \f0 r1 ->
    int f0 #== pconstant version
      #&& pnonEmpty r1
        ( \f1 r2 ->
            plet (int f1) (\n -> 0 #<= n #&& n #<= pconstant stageTerminal)
              #&& pnonEmpty r2
                ( \f2 r3 ->
                    0 #<= int f2
                      #&& pnonEmpty r3
                        ( \f3 r4 ->
                            plet (int f3) (\n -> n #== 0 #|| 2 #<= n #&& n #<= 4)
                              #&& pnonEmpty r4
                                ( \f4 r5 ->
                                    plet (int f4) (\n -> 0 #<= n #&& n #<= 2)
                                      #&& pnonEmpty r5
                                        ( \f5 r6 ->
                                            plet (bytes f5) (\a -> a #== pconstant "" #|| pisCanonicalAddress # a)
                                              #&& pnonEmpty r6
                                                ( \f6 r7 ->
                                                    0 #<= int f6
                                                      #&& pnonEmpty r7
                                                        ( \f7 r8 ->
                                                            plet (int f7) (\n -> 0 #<= n #&& n #<= pconstant maxCardanoValueCborBytes)
                                                              #&& pnonEmpty r8
                                                                ( \f8 r9 ->
                                                                    0 #<= int f8
                                                                      #&& pnonEmpty r9
                                                                        ( \f9 r10 ->
                                                                            0 #<= int f9
                                                                              #&& pnonEmpty r10
                                                                                ( \f10 r11 ->
                                                                                    0 #<= int f10
                                                                                      #&& pnonEmpty r11
                                                                                        ( \f11 r12 ->
                                                                                            pemptyOrHash # f11
                                                                                              #&& pnonEmpty r12
                                                                                                ( \f12 r13 ->
                                                                                                    pemptyOrHash # f12
                                                                                                      #&& pnonEmpty r13
                                                                                                        ( \f13 r14 ->
                                                                                                            plengthBS # bytes f13 #<= 32
                                                                                                              #&& pnonEmpty r14
                                                                                                                ( \f14 r15 ->
                                                                                                                    pnonEmpty r15 $ \f15 r16 ->
                                                                                                                      plet (int f14) (\n -> 0 #<= n #&& pfrontierIsWellFormed # n # (pasList # f15))
                                                                                                                        #&& pnonEmpty r16
                                                                                                                          ( \f16 r17 ->
                                                                                                                              plet (int f16) $ \dOff ->
                                                                                                                                -1 #<= dOff
                                                                                                                                  #&& pnonEmpty r17
                                                                                                                                    ( \f17 r18 ->
                                                                                                                                        plet (int f17) (\dLen -> pif (dOff #== -1) (dLen #== 0) (0 #<= dLen))
                                                                                                                                          #&& pnonEmpty r18
                                                                                                                                            ( \f18 r19 ->
                                                                                                                                                0 #<= int f18
                                                                                                                                                  #&& pnonEmpty r19
                                                                                                                                                    ( \f19 r20 ->
                                                                                                                                                        plet (int f19) $ \language ->
                                                                                                                                                          plet (language #== -1) $ \noScript ->
                                                                                                                                                            (noScript #|| language #== 0 #|| language #== 3 #|| language #== 128)
                                                                                                                                                              #&& pnonEmpty r20
                                                                                                                                                                ( \f20 r21 ->
                                                                                                                                                                    plet (int f20) $ \item ->
                                                                                                                                                                      -1 #<= item
                                                                                                                                                                        #&& pnonEmpty r21
                                                                                                                                                                          ( \f21 r22 ->
                                                                                                                                                                              plet (int f21) $ \offset ->
                                                                                                                                                                                -1 #<= offset
                                                                                                                                                                                  #&& pnonEmpty r22
                                                                                                                                                                                    ( \f22 _ ->
                                                                                                                                                                                        plet (int f22) $ \len ->
                                                                                                                                                                                          0 #<= len
                                                                                                                                                                                            #&& pif
                                                                                                                                                                                              noScript
                                                                                                                                                                                              (item #== -1 #&& offset #== -1 #&& len #== 0)
                                                                                                                                                                                              (0 #<= item #&& item #< offset)
                                                                                                                                                                                    )
                                                                                                                                                                          )
                                                                                                                                                                )
                                                                                                                                                    )
                                                                                                                                            )
                                                                                                                                    )
                                                                                                                          )
                                                                                                                )
                                                                                                        )
                                                                                                )
                                                                                        )
                                                                                )
                                                                        )
                                                                )
                                                        )
                                                )
                                        )
                                )
                        )
                )
        )

-- The wire form -------------------------------------------------------------------

{- | @cbor.serialise@ of a non-negative integer field: its shortest head below
@2^64@, and @serialiseData@ for a bignum.
-}
pnonNegField :: Term s (PData :--> PByteString)
pnonNegField = phoistAcyclic $ plam $ \d ->
  plet (int d) $ \n ->
    pif (n #< pconstant uint64Bound) (pcborUint # n) (pserialiseData # d)

{- | @encode_definite_bytes@ of a byte-string field of a well-formed control
(at most 57 bytes, so its head is always 1 or 2 bytes).
-}
pshortBytesField :: Term s (PData :--> PByteString)
pshortBytesField = phoistAcyclic $ plam $ \d ->
  plet (bytes d) $ \b ->
    plet (plengthBS # b) $ \len ->
      pif (len #<= 23) (pconsByte # (64 + len) # b) (pconsByte # 0x58 # (pconsByte # len # b))

{- | @encode_control_v1@: a control that is not well formed fails. In a
well-formed control, stage and the two map counts are single bytes, value size
is at most 5,000, asset count is below @2^32@, absent datum is @0x20 0x00@,
and absent reference script is @0x20 0x20 0x20 0x00@.
-}
pencodeControl :: Term s (PScanControl :--> PByteString)
pencodeControl = phoistAcyclic $ plam $ \control ->
  pguard (pcontrolIsWellFormed # control) $
    pfieldsN 23 (pto control) $ \fs _ -> case fs of
      [_, st, cu, entries, opt, addr, coin, vsz, prem, arem, pac, ppol, cpol, pan, acnt, peaks, doff, dlen, payrem, rlang, ritem, roff, rlen] ->
        catBS
          [ pconstant "\x97\x01" <> (pconsByte # int st # (pnonNegField # cu))
          , pconsByte # int entries # (pconsByte # int opt # (pshortBytesField # addr))
          , pnonNegField # coin
          , pcborUint # int vsz
          , pnonNegField # prem
          , pnonNegField # arem
          , pnonNegField # pac
          , pshortBytesField # ppol
          , pshortBytesField # cpol
          , pshortBytesField # pan
          , pcborUint # int acnt
          , pencodeFrontier # (pasList # peaks)
          , pif (int doff #< 0) (pconstant "\x20\x00") (pnonNegField # doff <> pnonNegField # dlen)
          , pnonNegField # payrem
          , plet (int rlang) $ \lang ->
              pif
                (lang #< 0)
                (pconstant "\x20\x20\x20\x00")
                ( catBS
                    [ pif (lang #== 128) (pconstant "\x18\x80") (pconsByte # lang # pconstant "")
                    , pnonNegField # ritem
                    , pnonNegField # roff
                    , pnonNegField # rlen
                    ]
                )
          ]
      _ -> perror

-- | @decode_peak_items@: each item a list of exactly two, of any kind, as the peak it spells.
ppeaksFromItems :: Term s (PBuiltinList PData :--> PBuiltinList PData)
ppeaksFromItems = phoistAcyclic $ pfix $ \self -> plam $ \items ->
  pcaseList items (pcon PNil) $ \item more ->
    plet (pasList # item) $ \pair ->
      pfieldsN 2 pair $ \_ rest ->
        pnoMore rest $ pconsD # pforgetData (pconstrBuiltin # 0 # pair) # (self # more)

{- | @control_fields_v1@: the control a list of exactly 23 items spells, with
no check of its domain and none of the kind of an integer or byte string. A
list of another length, peaks that are not a list and a peak that is not a
list of two fail. Items 16..22 are reused directly after checking their count.
-}
pcontrolFields :: Term s (PData :--> PScanControl)
pcontrolFields = phoistAcyclic $ plam $ \d ->
  pfieldsN 15 (pasList # d) $ \front after15 ->
    pnonEmpty after15 $ \peaksD rest16 ->
      pfieldsN 7 rest16 $ \_ end ->
        pnoMore end $
          plet (plistData # (ppeaksFromItems # (pasList # peaksD))) $ \peaks' ->
            pcon (PScanControl (consAll front (pconsD # peaks' # rest16)))

-- | @control_from_data_v1@: 'pcontrolFields', then the domain; a control outside it fails.
pcontrolFromData :: Term s (PData :--> PScanControl)
pcontrolFromData = phoistAcyclic $ plam $ \d ->
  plet (pcontrolFields # d) $ \control -> pguard (pcontrolIsWellFormed # control) control

{- | @decode_written_control_v1@: the control read back from bytes
'pencodeControl' wrote, through the envelope decoder, with no check of its
domain or of its items' kinds.

The caller must have held the bytes to what a step of its own thread stored:
'pencodeControl' writes only well-formed controls, and that is all that makes
the result fit for 'pstepWellFormed', 'pfinishWellFormed' and
'pterminalIsExactWellFormed'. On other bytes this fails for anything that is
not one item spelling 23 items with well-shaped peaks, and otherwise returns
whatever they spell.
-}
pdecodeWrittenControl :: Term s (PByteString :--> PScanControl)
pdecodeWrittenControl = phoistAcyclic $ plam $ \controlCbor ->
  pcontrolFields # (pdecode # pconstant envelopeBound # controlCbor)

-- Frontier carry ------------------------------------------------------------------

{- | Appends a 32-byte leaf to a frontier already known to be well formed for
@count < 2^32 - 1@ (checked by the caller).
-}
pappendCarry :: Term s (PInteger :--> PInteger :--> PByteString :--> PBuiltinList PData :--> PBuiltinList PData)
pappendCarry = phoistAcyclic $ pfix $ \self -> plam $ \remaining height carry rest ->
  pif
    (pmod # remaining # 2 #== 0)
    (pconsD # pforgetData (pconstrBuiltin # 0 # (pconsD # pI height # (pconsD # pB carry # pcon PNil))) # rest)
    ( pnonEmpty rest $ \p more ->
        pnonEmpty (pconstrFields p) $ \_ afterHeight ->
          self
            # (pdiv # remaining # 2)
            # (height + 1)
            # (pblake2b_256 # (pconstant branchDomain <> (pasByteStr # pat 0 afterHeight) <> carry))
            # more
    )

-- Tokens --------------------------------------------------------------------------

withHead :: Integer -> Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s (PMaybe a)) -> Term s (PMaybe a)
withHead major window offset k = pmatch (pheadAtMajor major window offset) $ \case
  PCborHeadV1 next value -> k next value
  PNoCborHeadV1 -> none

-- | What a step reads: the leading three fields, the tail from index 3, the cursor, output length, window, window length, and window offset.
data Reading s = Reading
  { versionD :: Term s PData
  , stageD :: Term s PData
  , afterStage :: Term s (PBuiltinList PData)
  , rest3 :: Term s (PBuiltinList PData)
  , at :: Term s PInteger
  , total :: Term s PInteger
  , window :: Term s PByteString
  , windowLen :: Term s PInteger
  , offset :: Term s PInteger
  }

-- | @absolute_offset@ of a place in the window.
absolute :: Reading s -> Term s PInteger -> Term s PInteger
absolute r local = r.at + local - r.offset

{- | The control a token step gives when its token ends inside the output
(Aiken's @next.cursor <= total_length@).
-}
landing :: Reading s -> Term s PInteger -> (Term s PData -> Term s (PBuiltinList PData)) -> Term s (PMaybe PScanControl)
landing r next build = plet (absolute r next) $ \cursor' -> provided (cursor' #<= r.total) (someList (build (pI cursor')))

-- | @step_required_fields@: map head 2..4, key 0, canonical 29- or 57-byte address.
required :: Reading s -> Term s (PMaybe PScanControl)
required r =
  provided (r.offset + 33 #<= r.windowLen) $
    plet (pbyteAt r.window r.offset - 0xa0) $ \entries ->
      provided (2 #<= entries #&& entries #<= 4 #&& pbyteAt r.window (r.offset + 1) #== 0 #&& pbyteAt r.window (r.offset + 2) #== 0x58) $
        plet (pbyteAt r.window (r.offset + 3)) $ \addrLen ->
          plet (pbyteAt r.window (r.offset + 4)) $ \hdr ->
            plet (r.offset + 4 + addrLen) $ \next ->
              provided
                ( pif
                    (addrLen #== 29)
                    (95 #< hdr #&& hdr #< 128)
                    (addrLen #== 57 #&& hdr #< 64 #&& next #<= r.windowLen)
                )
                $ landing r next
                $ \cursor' ->
                  pfieldsN 3 r.rest3 $ \fs rest6 -> case fs of
                    [_, f4, _] -> consAll [r.versionD, intD stageValueHeader, cursor', pI entries, f4, pB (psliceBS # (r.offset + 4) # addrLen # r.window)] rest6
                    _ -> perror

{- | @step_value_header@: key 1 (@0x01@), array of two (@0x82@), coin and policy map head.
The size is the coin's head alone for a value without assets, and otherwise
everything from the array head on (at most 15 bytes here).
-}
valueHeader :: Reading s -> Term s (PMaybe PScanControl)
valueHeader r =
  provided (pbyteAt r.window r.offset #== 1 #&& r.offset + 1 #< r.windowLen #&& pbyteAt r.window (r.offset + 1) #== 0x82) $
    plet (r.offset + 2) $ \coinAt ->
      withHead 0 r.window coinAt $ \policiesAt coin ->
        withHead 5 r.window policiesAt $ \next policies ->
          provided (policies #<= pconstant maximumLeafCount) $
            landing r next $ \cursor' ->
              pfieldsN 6 r.rest3 $ \fs rest9 -> case fs of
                [f3, f4, f5, _, _, _] ->
                  plet (policies #== 0) $ \noPolicies ->
                    consAll
                      [ r.versionD
                      , pif noPolicies (intD stageOptionalField) (intD stagePolicyHeader)
                      , cursor'
                      , f3
                      , f4
                      , f5
                      , pI coin
                      , pI (pif noPolicies (policiesAt - coinAt) (next - (r.offset + 1)))
                      , pI policies
                      ]
                      rest9
                _ -> perror

{- | The size after a token from the reading's offset to @next@, when it is
within the cap (Aiken's well-formedness of the result).
-}
sized :: Reading s -> Term s PData -> Term s PInteger -> (Term s PData -> Term s (PMaybe a)) -> Term s (PMaybe a)
sized r oldSizeD next k =
  plet (int oldSizeD + next - r.offset) $ \size ->
    provided (size #<= pconstant maxCardanoValueCborBytes) (k (pI size))

{- | @step_policy_header@: a 28-byte policy id (@0x58 0x1c@ + 28 bytes) and the
head of its asset map. The previous policy is empty or 28 bytes and the new one
28, so one comparison is both Aiken's "no previous policy" and its order.
-}
policyHeader :: Reading s -> Term s (PMaybe PScanControl)
policyHeader r =
  provided (r.offset + 30 #<= r.windowLen #&& pbyteAt r.window r.offset #== 0x58 #&& pbyteAt r.window (r.offset + 1) #== 0x1c) $
    withHead 5 r.window (r.offset + 30) $ \next assets ->
      pfieldsN 11 r.rest3 $ \fs rest14 -> case fs of
        [f3, f4, f5, f6, f7, f8, _, _, f11, _, _] ->
          plet (psliceBS # (r.offset + 2) # 28 # r.window) $ \policy ->
            provided
              ( bytes f11 #< policy
                  #&& 0 #< assets
                  #&& assets #<= pconstant maximumLeafCount
                  #&& 0 #< int f8
              )
              $ sized r f7 next
              $ \size ->
                landing r next $ \cursor' ->
                  consAll [r.versionD, intD stageAsset, cursor', f3, f4, f5, f6, size, f8, pI assets, intD 0, f11, pB policy, noBytes] rest14
        _ -> perror

{- | @step_asset@: a 0..32-byte canonical name and a positive quantity under the
current policy, hashed directly from the window bytes and carried into the
frontier. Closing a policy when none is left to close would take the count of
policies below zero, which Aiken refuses as a malformed result.
-}
asset :: Reading s -> Term s (PMaybe PScanControl)
asset r =
  plet
    ( plam $ \nameStart nameLen ->
        withHead 0 r.window (nameStart + nameLen) $ \next quantity ->
          provided (0 #< quantity) $
            pfieldsN 13 r.rest3 $ \fs rest16 -> case fs of
              [f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15] ->
                plet (bytes f12) $ \policy ->
                  provided (plengthBS # policy #== 28) $
                    plet (int f10) $ \index ->
                      plet (psliceBS # nameStart # nameLen # r.window) $ \name ->
                        provided (index #== 0 #|| bytes f13 #< name) $
                          plet (int f9) $ \remaining ->
                            provided (0 #< remaining) $
                              plet (int f14) $ \count ->
                                provided (count #< pconstant maximumLeafCount) $
                                  plet (remaining #== 1) $ \closes ->
                                    plet (int f8) $ \policies ->
                                      provided (pif closes (0 #< policies) (pconstant True)) $
                                        sized r f7 next $ \size ->
                                          landing r next $ \cursor' ->
                                            plet (pblake2b_256 # (pconstant assetLeafPrefix <> policy <> psliceBS # r.offset # (next - r.offset) # r.window)) $ \leaf ->
                                              consAll
                                                [ r.versionD
                                                , pif closes (pif (policies #== 1) (intD stageOptionalField) (intD stagePolicyHeader)) (intD stageAsset)
                                                , cursor'
                                                , f3
                                                , f4
                                                , f5
                                                , f6
                                                , size
                                                , pif closes (pI (policies - 1)) f8
                                                , pI (remaining - 1)
                                                , pif closes (intD 0) (pI (index + 1))
                                                , pif closes f12 f11
                                                , pif closes noBytes f12
                                                , pif closes noBytes (pB name)
                                                , pI (count + 1)
                                                , plistData # (pappendCarry # count # 0 # leaf # (pasList # f15))
                                                ]
                                                rest16
              _ -> perror
    )
    $ \withName ->
      plet (pbyteAt r.window r.offset - 0x40) $ \n ->
        pif
          (n #< 24)
          (provided (0 #<= n) (withName # (r.offset + 1) # n))
          ( provided (n #== 24 #&& r.offset + 1 #< r.windowLen) $
              plet (pbyteAt r.window (r.offset + 1)) $ \len ->
                provided (24 #<= len #&& len #<= 32) (withName # (r.offset + 2) # len)
          )

{- | @step_optional_field@ and @reference_script_header@. With every entry of
the map read, the terminal stage and no byte. Otherwise key 2 opens a datum
(only as the first optional field, fixing Aiken's duplicate-key-2 defect where
@optional_field_count < 2@ accepted a second key 2 in a 4-entry map) and key 3
a reference script, except that key 3 cannot come first of two optional fields.
A third optional field is refused where Aiken refuses the malformed result.
-}
optional :: Reading s -> Term s (PMaybe PScanControl)
optional r =
  pnonEmpty r.rest3 $ \f3 after3 ->
    pnonEmpty after3 $ \f4 rest5 ->
      plet (int f4) $ \count ->
        plet (int f3) $ \entries ->
          pif
            (count + 2 #== entries)
            (someList (pconsD # r.versionD # (pconsD # intD stageTerminal # r.afterStage)))
            ( plet (pbyteAt r.window r.offset) $ \key ->
                plet (r.offset + 1) $ \afterKey ->
                  pif
                    (key #== 2)
                    ( withHead 2 r.window afterKey $ \next len ->
                        provided (0 #< len #&& count #< 1) $
                          landing r next $ \cursor' ->
                            pfieldsN 14 rest5 $ \mid rest19 -> case mid of
                              [f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, _, _, _] ->
                                plet (pI len) $ \lenD ->
                                  consAll
                                    [r.versionD, intD stageDatumPayload, cursor', f3, pI (count + 1), f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, cursor', lenD, lenD]
                                    rest19
                              _ -> perror
                    )
                    ( provided (key #== 3) $
                        pif
                          (entries #== 4 #&& count #== 0)
                          none
                          ( provided (afterKey #< r.windowLen #&& pbyteAt r.window afterKey #== 0x82) $
                              withHead 0 r.window (r.offset + 2) $ \payloadAt language ->
                                withHead 2 r.window payloadAt $ \next len ->
                                  provided ((language #== 0 #|| language #== 3 #|| language #== 128) #&& count #< 2) $
                                    landing r next $ \cursor' ->
                                      pfieldsN 13 rest5 $ \mid _ -> case mid of
                                        [f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17] ->
                                          plet (pI len) $ \lenD ->
                                            consAll
                                              [ r.versionD
                                              , pif (len #== 0) (intD stageTerminal) (intD stageReferenceScriptPayload)
                                              , cursor'
                                              , f3
                                              , pI (count + 1)
                                              , f5
                                              , f6
                                              , f7
                                              , f8
                                              , f9
                                              , f10
                                              , f11
                                              , f12
                                              , f13
                                              , f14
                                              , f15
                                              , f16
                                              , f17
                                              , lenD
                                              , pI language
                                              , pI (absolute r afterKey)
                                              , cursor'
                                              , lenD
                                              ]
                                              (pcon PNil)
                                        _ -> perror
                          )
                    )
            )

{- | @step_payload@: what is left of the payload, up to the end of the
4,095-byte chunk the cursor is in.
-}
payload :: Reading s -> Term s (PMaybe PScanControl)
payload r =
  pfieldsN 16 r.rest3 $ \fs rest19 -> case fs of
    [f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18] ->
      plet (int f18) $ \remaining ->
        provided (0 #< remaining) $
          plet (pconstant chunkBytes - pmod # r.at # pconstant chunkBytes) $ \chunk ->
            plet (pif (remaining #< chunk) remaining chunk) $ \consumed ->
              plet (r.at + consumed) $ \nextCursor ->
                provided (nextCursor #<= r.total) $
                  plet (remaining - consumed) $ \nextRemaining ->
                    someList $
                      consAll
                        [ r.versionD
                        , pif (nextRemaining #== 0) (intD stageOptionalField) r.stageD
                        , pI nextCursor
                        , f3
                        , f4
                        , f5
                        , f6
                        , f7
                        , f8
                        , f9
                        , f10
                        , f11
                        , f12
                        , f13
                        , f14
                        , f15
                        , f16
                        , f17
                        , pI nextRemaining
                        ]
                        rest19
    _ -> perror

-- The scan ------------------------------------------------------------------------

type Step = PScanControl :--> PInteger :--> PByteString :--> PInteger :--> PMaybe PScanControl

{- | The conditions on the cursor and the window that every step starts with,
then the stage's step. @checked@ calls hoisted 'pcontrolIsWellFormed' first.
-}
stepping :: Bool -> (forall s'. Reading s' -> Term s' PInteger -> Term s' (PMaybe PScanControl)) -> Term s Step
stepping checked dispatch = plam $ \control total window offset ->
  let entered =
        pnonEmpty (pto control) $ \v after0 ->
          pnonEmpty after0 $ \st after1 ->
            pnonEmpty after1 $ \cu rest3 ->
              plet (int cu) $ \at ->
                plet (plengthBS # window) $ \wlen ->
                  provided (at #<= total #&& 0 #<= offset #&& offset #< wlen) $
                    dispatch (Reading v st after1 rest3 at total window wlen offset) (int st)
   in if checked then provided (pcontrolIsWellFormed # control) entered else entered

{- | @step_well_formed_v1(control, total_length, window, window_offset)@: one
token read from the window at @window_offset@, which is where the cursor
falls in it, or one stretch of payload, for which the window is not read but
must still hold the offset.

The caller must know the control to be well formed: 'pinitialControl', a
result of a step or of a finish, a control 'pcontrolFromData' gave, or one
'pdecodeWrittenControl' read from bytes its own thread stored. It must have
held the window to the output's commitment at the cursor, and @total_length@
to the output's length.

On any other control this is not the Aiken function. Aiken checks its result
whole, which refuses most malformed controls after the fact; here a field no
step writes is carried unseen, a stage below zero fails and a negative cursor
is not refused. Every caller in the Aiken tree reaches this with a control of
one of the kinds above.
-}
pstepWellFormed :: Term s Step
pstepWellFormed = phoistAcyclic $ stepping False $ \r st ->
  plet st $ \n ->
    pif
      (n #< pconstant stageDatumPayload)
      (pcaseInt n [required r, valueHeader r, policyHeader r, asset r, optional r])
      (provided (n #< pconstant stageTerminal) (payload r))

{- | @step_v1@: 'pstepWellFormed' of a control this checks first; 'PNothing'
for one that is not well formed. It needs nothing of the control's origin
for its own verdict, but the caller still holds the control, the window and
the length to its stored state, or the verdict is of some other output.
-}
pstep :: Term s Step
pstep = phoistAcyclic $ plam $ \control total window offset ->
  provided (pcontrolIsWellFormed # control) (pstepWellFormed # control # total # window # offset)

-- | 'pstepHeaders' for a control already known to be well formed.
pstepHeadersWellFormed :: Term s Step
pstepHeadersWellFormed = phoistAcyclic $ stepping False stepHeadersBody

-- | @step_headers@: 'pstep' at the required-fields and value-header stages only.
pstepHeaders :: Term s Step
pstepHeaders = phoistAcyclic $ stepping True stepHeadersBody

stepHeadersBody :: Reading s -> Term s PInteger -> Term s (PMaybe PScanControl)
stepHeadersBody r st =
  plet st $ \n ->
    pif
      (n #== pconstant stageRequiredFields)
      (required r)
      (provided (n #== pconstant stageValueHeader) (valueHeader r))

-- | 'pstepAssets' for a control already known to be well formed.
pstepAssetsWellFormed :: Term s Step
pstepAssetsWellFormed = phoistAcyclic $ stepping False stepAssetsBody

-- | @step_assets@: 'pstep' at the policy-header and asset stages only.
pstepAssets :: Term s Step
pstepAssets = phoistAcyclic $ stepping True stepAssetsBody

stepAssetsBody :: Reading s -> Term s PInteger -> Term s (PMaybe PScanControl)
stepAssetsBody r st =
  plet st $ \n ->
    pif
      (n #== pconstant stagePolicyHeader)
      (policyHeader r)
      (provided (n #== pconstant stageAsset) (asset r))

-- | 'pstepOptional' for a control already known to be well formed.
pstepOptionalWellFormed :: Term s Step
pstepOptionalWellFormed = phoistAcyclic $ stepping False stepOptionalBody

{- | @step_optional@: 'pstep' at the optional-field stage and the two payload
stages only. One term serves both payload stages.
-}
pstepOptional :: Term s Step
pstepOptional = phoistAcyclic $ stepping True stepOptionalBody

stepOptionalBody :: Reading s -> Term s PInteger -> Term s (PMaybe PScanControl)
stepOptionalBody r st =
  plet st $ \n ->
    pif
      (n #== pconstant stageOptionalField)
      (optional r)
      (provided (n #== pconstant stageDatumPayload #|| n #== pconstant stageReferenceScriptPayload) (payload r))

{- | @finish_well_formed_v1@: the terminal control of one at the
optional-field stage with every entry read, the cursor at the end and no
payload left; 'PNothing' otherwise. It reads no byte of the output and shares
fields 2..22 untouched. The caller knows the control to be well formed, as for
'pstepWellFormed'; only the five fields checked are read.
-}
pfinishWellFormed :: Term s (PScanControl :--> PInteger :--> PMaybe PScanControl)
pfinishWellFormed = phoistAcyclic $ plam $ \control total ->
  pnonEmpty (pto control) $ \v after0 ->
    pnonEmpty after0 $ \st after1 ->
      provided (int st #== pconstant stageOptionalField) $
        pnonEmpty after1 $ \cu after2 ->
          pnonEmpty after2 $ \entries after3 ->
            pnonEmpty after3 $ \opt after4 ->
              provided (int opt + 2 #== int entries #&& int cu #== total) $
                pnonEmpty (pdropList # 13 # after4) $ \payRem _ ->
                  provided (int payRem #== 0) $
                    someList (pconsD # v # (pconsD # intD stageTerminal # after1))

-- | @finish_v1@: 'pfinishWellFormed' of a control this checks first.
pfinish :: Term s (PScanControl :--> PInteger :--> PMaybe PScanControl)
pfinish = phoistAcyclic $ plam $ \control total ->
  provided (pcontrolIsWellFormed # control) (pfinishWellFormed # control # total)

{- | @terminal_is_exact_well_formed_v1@: the terminal stage with the cursor at
the end, an address, a value, nothing open, a datum span inside the output and
a reference script that ends it. The caller knows the control to be well
formed: the conditions 'pcontrolIsWellFormed' decides are not repeated, so on
another control True does not mean the facts are an output's.
-}
pterminalIsExactWellFormed :: Term s (PScanControl :--> PInteger :--> PBool)
pterminalIsExactWellFormed = phoistAcyclic $ plam $ \control total ->
  pnonEmpty (pto control) $ \_ r1 ->
    pnonEmpty r1 $ \f1 r2 ->
      int f1 #== pconstant stageTerminal
        #&& pnonEmpty r2
          ( \f2 r3 ->
              int f2 #== total
                #&& pnonEmpty r3
                  ( \f3 r4 ->
                      plet (int f3) $ \entries ->
                        2 #<= entries
                          #&& pnonEmpty r4
                            ( \f4 r5 ->
                                int f4 + 2 #== entries
                                  #&& pnonEmpty r5
                                    ( \f5 r6 ->
                                        plet (plengthBS # bytes f5) (\n -> n #== 29 #|| n #== 57)
                                          #&& pnonEmpty r6
                                            ( \_ r7 ->
                                                pnonEmpty r7 $ \f7 r8 ->
                                                  0 #< int f7
                                                    #&& pnonEmpty r8
                                                      ( \f8 r9 ->
                                                          int f8 #== 0
                                                            #&& pnonEmpty r9
                                                              ( \f9 r10 ->
                                                                  int f9 #== 0
                                                                    #&& pnonEmpty r10
                                                                      ( \f10 r11 ->
                                                                          int f10 #== 0
                                                                            #&& pnonEmpty r11
                                                                              ( \_ r12 ->
                                                                                  pnonEmpty r12 $ \f12 r13 ->
                                                                                    bytes f12 #== pconstant ""
                                                                                      #&& pnonEmpty r13
                                                                                        ( \f13 r14 ->
                                                                                            bytes f13 #== pconstant ""
                                                                                              #&& pnonEmpty r14
                                                                                                ( \_ r15 ->
                                                                                                    pnonEmpty r15 $ \_ r16 ->
                                                                                                      pnonEmpty r16 $ \f16 r17 ->
                                                                                                        pnonEmpty r17 $ \f17 r18 ->
                                                                                                          pnonEmpty r18 $ \f18 r19 ->
                                                                                                            int f18 #== 0
                                                                                                              #&& plet (int f16) (\dOff -> dOff #== -1 #|| plet (int f17) (\dLen -> 0 #< dLen #&& dOff + dLen #<= total))
                                                                                                              #&& pnonEmpty r19
                                                                                                                ( \f19 r20 ->
                                                                                                                    int f19 #== -1
                                                                                                                      #|| pnonEmpty r20
                                                                                                                        ( \_ r21 ->
                                                                                                                            pnonEmpty r21 $ \f21 r22 ->
                                                                                                                              pnonEmpty r22 $ \f22 _ ->
                                                                                                                                int f21 + int f22 #== total
                                                                                                                        )
                                                                                                                )
                                                                                                )
                                                                                        )
                                                                              )
                                                                      )
                                                              )
                                                      )
                                            )
                                    )
                            )
                  )
          )

-- | @terminal_is_exact_v1@: well formed, and 'pterminalIsExactWellFormed'.
pterminalIsExact :: Term s (PScanControl :--> PInteger :--> PBool)
pterminalIsExact = phoistAcyclic $ plam $ \control total ->
  pcontrolIsWellFormed # control #&& pterminalIsExactWellFormed # control # total
