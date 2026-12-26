{- | Port of @onchain/aiken/validators/field-preimage-certificate.ak@: the
transaction-shape wrapper around the §8.6 certification predicate of
"Midgard.Lib.NativeTx.Carriage".

One script for the @mint@ and @spend@ handlers; every other purpose fails.
The policy id and the spend credential are the same hash. @Certify@ mints the
one certificate token into an output at this script whose inline datum the
content check proves; @Retire@ only burns. The spend releases a certificate
UTxO to its datum's owner when no output keeps the token.
-}
module Midgard.Validators.FieldPreimageCertificate (fieldPreimageCertificate) where

import Midgard.Lib.Context (
  pfindInput,
  pindexFrom0,
  pinlineDatum,
  pisSingleToken,
  pnoReferenceScript,
  poutput,
  pquantityIn,
  pscriptContext,
  pscriptHashOf,
  pscriptUnstaked,
  psignedBy,
  ptokens,
  ptokensPresent,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pguard, pisEmpty, pnonEmpty, punpair)
import Midgard.Lib.NativeTx.Carriage (pverifyFieldPreimageCertificateV1)
import Midgard.Lib.NativeTx.FieldAccess (fieldPreimageCertificateAssetName, pfieldPreimageCertificateV1)
import Plutarch.Prelude

-- | @field_preimage_certificate@. No parameters.
fieldPreimageCertificate :: Term s (PData :--> PUnit)
fieldPreimageCertificate = plam $ \ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ plet (pasByteStr # pat 0 purposeFields) $ \own ->
          -- D1: the constructor selects the arm; Retire's fields are not read.
          pconstr redeemer $ \arm fields -> pcaseInt arm [pcertify own tx fields, pretire own tx]
      , pspend tx purposeFields
      ]

assetName :: Term s PByteString
assetName = pconstant fieldPreimageCertificateAssetName

{- | @Certify { source_kind, compact_cbor, witness_set_compact_cbor,
chunk_ref_input_indices, output_index }@.
-}
pcertify :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pcertify own tx fields =
  pats [1, 2, 4] tx $ \case
    [referenceInputs, outputs, mint] ->
      pats [0 .. 4] fields $ \case
        [sourceKind, compactCbor, witnessSetCbor, chunkIndices, outputIndex] ->
          poutput (pindexFrom0 (pasInt # outputIndex) (pasList # outputs)) $ \address value datum referenceScript ->
            -- At this script, with no stake credential and no reference script.
            pguard (pscriptUnstaked # own # address) $
              pguard (pnoReferenceScript referenceScript) $
                pconstr (pinlineDatum datum) $ \tag certificateFields ->
                  pfieldPreimageCertificateV1 certificateFields $ \certificate rest ->
                    -- A write (`expect certificate: FieldPreimageCertificateV1`):
                    -- constructor 0 and exactly six fields. The certificate
                    -- readers (`native_tx_field_access_v1.certified_chunks`, the
                    -- fault-proof steps and `user_events/tx_order_v1`) take a
                    -- token of this policy as proof of the datum and read it by
                    -- position; a datum of another shape would be refused by
                    -- every reader that casts it. The kind of each field is
                    -- fixed by its read in the content check.
                    pguard (tag #== 0) $
                      pguard (pisEmpty rest) $
                        -- Exactly one token of this policy is minted, the
                        -- constant name in quantity one. L15: the policy is in
                        -- the mint field.
                        pguard (pisSingleToken # assetName # 1 # (ptokensPresent # own # (pasMap # mint))) $
                          -- The output holds exactly that of this policy. L3: the
                          -- first entry of its value is Ada.
                          pguard (pnonEmpty (pasMap # value) (\_ assets -> pisSingleToken # assetName # 1 # (ptokens # own # assets))) $
                            pverifyFieldPreimageCertificateV1
                              (pasInt # sourceKind)
                              certificate
                              (pasByteStr # compactCbor)
                              (pasByteStr # witnessSetCbor)
                              (pasList # referenceInputs)
                              (pasList # chunkIndices)
        _ -> perror
    _ -> perror

{- | @Retire@: every quantity of this policy in the mint field is negative. L15:
the policy is in the mint field; L7: it holds at least one name.
-}
pretire :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PUnit
pretire own tx = pallBurned # (ptokensPresent # own # (pasMap # pat 4 tx))

pallBurned :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PUnit)
pallBurned = phoistAcyclic $ pfix $ \self -> plam $ \tokens ->
  pcaseList tokens (pconstant ()) $ \entry rest ->
    punpair entry $ \_ quantity -> pguard (pasInt # quantity #< 0) (self # rest)

{- | The spend: @expect Some(certificate) = datum@, the spent input's script
hash as the policy, no output holding the token, and the datum's owner among
the signatories. The datum is read by position: only @owner@ (D1).
-}
pspend :: Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pspend tx purposeFields =
  pnonEmpty purposeFields $ \ownRef afterRef ->
    pconstr (pat 0 afterRef) $ \optionTag optionFields ->
      pguard (optionTag #== 0) $
        pats [0, 2, 8] tx $ \case
          [inputs, outputs, signatories] ->
            -- L15: the spent input is in the inputs and pays to this script.
            plet (pscriptHashOf (pat 0 (pconstrFields (pfindInput # ownRef # (pasList # inputs))))) $ \own ->
              pguard (pnoToken # own # (pasList # outputs)) $
                pcheck (psignedBy # (pasByteStr # pat 0 (pconstrFields (pat 0 optionFields))) # (pasList # signatories))
          _ -> perror

-- | Whether no output holds the certificate token of the policy.
pnoToken :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoToken = phoistAcyclic $ plam $ \own ->
  pfix $ \self -> plam $ \outputs ->
    pcaseList outputs (pconstant True) $ \output rest ->
      pif (pquantityIn # own # assetName # pat 1 (pconstrFields output) #== 0) (self # rest) (pconstant False)
