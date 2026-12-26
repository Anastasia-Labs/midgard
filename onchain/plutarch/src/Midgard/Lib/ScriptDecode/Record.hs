{- | The readers of a script-decode record of
@onchain/aiken/lib/midgard/script-decode-v1.ak@ (@midgard/script_decode_v1@):
@ScriptDecodeRecordV1@ is @Decoded { script_hash, language, program_version,
term_root, phase2_class }@ (0) or @Refused { script_hash, language, class,
bit_offset }@ (1).

A record is read by position (D1), where Aiken casts the whole datum: it is
held only under the token named by its script hash, which
@script_decode_v1@'s @Finish@ mints onto a record it has checked field by
field, so no other shape can stand under that token. Probe agreement holds on
well-formed records; on a datum of another shape under the token the port
reads on where Aiken fails.

They belong in "Midgard.Lib.ScriptDecode.Machine".
-}
module Midgard.Lib.ScriptDecode.Record (
  phase2None,
  precordScriptHash,
  precordAt,
  pitemRecordClass,
) where

import Midgard.Lib.Context (pindex, pinlineDatum, pinput, poutput, pquantityIn)
import Midgard.Lib.Data (pat, pconstr, pconstrFields, pguard, pnonEmpty)
import Midgard.Lib.ScriptDecode.Machine (pscriptHash)
import Plutarch.Prelude

-- | @phase2_none@.
phase2None :: Integer
phase2None = 0

-- | @record_script_hash_v1@: the first field of either constructor.
precordScriptHash :: Term s PData -> Term s PByteString
precordScriptHash record = pasByteStr # pat 0 (pconstrFields record)

{- | @record_at_v1@: the first continuation for a negative index (@None@), the
second with the record at that reference input (@Some@). An index past the
reference inputs, a datum that is not inline, and an output that does not hold
exactly one token of the script-decode policy named by the record's script
hash fail.

For a negative index nothing but the index is evaluated: a caller whose
reference inputs or policy term can fail binds it before the call.
-}
precordAt ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PByteString ->
  Term s r ->
  (Term s PData -> Term s r) ->
  Term s r
precordAt referenceInputs index scriptDecodePolicy none some =
  plet index $ \index ->
    pif (index #< 0) none $
      pinput (pindex # index # referenceInputs) $ \_ output ->
        poutput output $ \_ value datum _ ->
          plet (pinlineDatum datum) $ \record ->
            pguard (pquantityIn # scriptDecodePolicy # precordScriptHash record # value #== 1) (some record)

{- | @item_record_class_v1@ of a record that is there: 0 for @Decoded@, the
refusal class for @Refused@. The record's script hash must be the hash of the
language tag and the item's bytes from the payload offset on, or the call
fails; so does a language tag that is no byte. Aiken takes the option and
fails on @None@: the caller gives 'precordAt' a failing first continuation.
-}
pitemRecordClass :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s PInteger
pitemRecordClass item payloadOffset languageTag record =
  plet item $ \item ->
    plet payloadOffset $ \offset ->
      pconstr record $ \constructor fields ->
        pnonEmpty fields $ \scriptHash afterHash ->
          pguard (pasByteStr # scriptHash #== pscriptHash languageTag (psliceBS # offset # (plengthBS # item - offset) # item)) $
            pif (constructor #== 0) 0 (pasInt # pat 1 afterHash)
