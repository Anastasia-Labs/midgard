{- | The descriptor of a decoded output, of
@onchain/aiken/lib/midgard/ledger-output-descriptor-v1.ak@
(@midgard/ledger_output_descriptor_v1@): @assemble@, the one function of the
module a fraud-proof script reaches, in the form its one caller needs.
@build_v1@ and @ledger_value_v1@, which decode the output first, are reached
by none and are not here.

With it, the two encoders of @fraud_proofs/native_tx/components@ it calls.
-}
module Midgard.Lib.LedgerOutput.Descriptor (
  passemble,

  -- * @fraud_proofs/native_tx/components@
  pencodeMidgardAddress,
  pencodeMidgardVersionedScript,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cbor.BoundedItem (pfromBytes)
import Midgard.Lib.Data (pat, pats, pconstr, pconstrFields, pguard, (#&&), (#||))
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), maxOutputIndex, outputFieldIndex, pdescriptorIsWellFormed, poutputItemCommitment)
import Midgard.Lib.LedgerOutput.Commitment qualified as Commitment
import Midgard.Lib.ScriptDecode.Machine (pconsByte, pscriptHash)
import Midgard.Lib.ScriptDecode.Summary (pbytesHead, pcborUint)
import Midgard.Lib.ScriptProof (planguageTag)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusTx.Builtins qualified as Builtins

-- fraud_proofs/native_tx/components ------------------------------------------------
--
-- Both encoders move to "Midgard.Lib.NativeTx.Components" in the library fold.

{- | @encode_midgard_address@ of the @Data@ of a @MidgardAddress@, read by
position: the header byte (the address type from the two credentials, the
network id, bit 3 for @protected@), the payment hash and the stake hash if
there is one. A network id outside 0 to 7 and a hash that is not 28 bytes fail.
-}
pencodeMidgardAddress :: Term s (PData :--> PByteString)
pencodeMidgardAddress = phoistAcyclic $ plam $ \addressD ->
  pats [0, 1, 2, 3] (pconstrFields addressD) $ \case
    [protectedD, networkD, paymentD, stakeD] ->
      plet (pasInt # networkD) $ \network ->
        pguard (0 #<= network #&& network #<= 7) $
          -- A credential's index is 1 for a script; a Bool's is 1 for True; an option's is 1 for None.
          pconstr paymentD $ \paymentScript paymentFields ->
            pconstr protectedD $ \protected _ ->
              pconstr stakeD $ \noStake stakeFields ->
                plet (network + 8 * protected) $ \low ->
                  pif
                    (noStake #== 1)
                    (pconsByte # ((6 + paymentScript) * 16 + low) # hash28 (pat 0 paymentFields))
                    ( pconstr (pat 0 stakeFields) $ \stakeScript stakeHashFields ->
                        pconsByte
                          # ((paymentScript + 2 * stakeScript) * 16 + low)
                          # (hash28 (pat 0 paymentFields) <> hash28 (pat 0 stakeHashFields))
                    )
    _ -> perror
  where
    -- @midgard_credential_hash@: @expect_h28@ of the credential's hash, an inline
    -- guard until the library has one shared CBOR head writer and hash item.
    hash28 :: Term s PData -> Term s PByteString
    hash28 d = plet (pasByteStr # d) $ \h -> pguard (plengthBS # h #== 28) h

{- | @encode_midgard_versioned_script@ of a language tag (0, 3 or 128, by
'planguageTag') and the script's bytes: @82@, the tag, the bytes under their head.

The bytes under their head are appended to what comes before them, as in
Aiken: the machine's @appendByteString@ refuses an argument over 65,536 bytes,
so both fail from script bytes of 65,534, and another order of the appends
would fail at another length.
-}
pencodeMidgardVersionedScript :: Term s (PInteger :--> PByteString :--> PByteString)
pencodeMidgardVersionedScript = phoistAcyclic $ plam $ \tag scriptBytes ->
  pconsByte # 0x82 # (pcborUint # tag) <> (pbytesHead # (plengthBS # scriptBytes) <> scriptBytes)

-- The descriptor ------------------------------------------------------------------

-- | @frontier_commitment(0, empty_frontier())@: the commitment to no asset.
emptyFrontierCommitment :: ByteString
emptyFrontierCommitment = Builtins.fromBuiltin (Builtins.blake2b_256 (Builtins.toBuiltin ("MidgardValidationMerkleFrontierV1\x00\x80" :: ByteString)))

{- | @assemble(output_index, output, output_cbor, cardano_tx_out,
midgard_tx_out, cardano_spend_datum)@ for an output whose value is EMPTY: no
coin and no asset, so the descriptor has lovelace 0, asset count 0, the
commitment to the empty frontier and a Cardano value size of 1.

That is the one live call, @fraud-proofs/transition-trace/output-pipeline.ak:175@:
it assembles the decode of @metadata_skeleton@, whose value is the constant
@01 82 00 a0@, and then overwrites the length, the item commitment and the four
value fields from the scan's facts. A caller with a value that is not empty
needs @fold_assets@ and @cardano_value_size@ ported; they are not here.

The output is given by the two parts still read: the @Data@ of its
@MidgardAddress@ and of its optional reference script. Whoever supplies them
owes this:

* they are decoded from the same bytes that are passed as the output's CBOR,
  and that decode runs, and fails, before this function is applied (in Aiken
  it is an argument of @assemble@);
* the address is constructor 0 with four fields (a Bool, the network id, the
  payment credential, an optional stake credential), a credential being
  constructor 0 (key) or 1 (script) over a byte-string hash;
* the script reference is an option of constructor 0 with a language of
  constructor 0 to 2 and the script's bytes;
* each summary is constructor 0 with exactly three fields.

@PNothing@ for an index outside 0 to 65,535 and for a descriptor outside the
domain: a native reference script over 16,384 bytes, a summary that is not
well formed. An address 'pencodeMidgardAddress' refuses fails.
-}
passemble ::
  Term
    s
    ( PInteger
        :--> PData
        :--> PData
        :--> PByteString
        :--> PData
        :--> PData
        :--> PData
        :--> PMaybe PCommitment
    )
passemble = phoistAcyclic $ plam $ \index addressD scriptRef outputCbor s1 s2 s3 ->
  pif (index #< 0 #|| pconstant maxOutputIndex #< index) (pcon PNothing) $
    plet
      ( plam $ \language hash scriptTotal scriptItem ->
          plet
            ( pcon
                PCommitment
                  { descriptorVersion = pconstant Commitment.version
                  , outputIndex = index
                  , totalLength = plengthBS # outputCbor
                  , itemCommitment = poutputItemCommitment index outputCbor
                  , address = pencodeMidgardAddress # addressD
                  , lovelace = 0
                  , assetCount = 0
                  , assetFrontierCommitment = pconstant emptyFrontierCommitment
                  , cardanoValueSize = 1
                  , referenceScriptLanguage = language
                  , referenceScriptHash = hash
                  , referenceScriptTotalLength = scriptTotal
                  , referenceScriptItemCommitment = scriptItem
                  , cardanoTxOut = s1
                  , midgardTxOut = s2
                  , cardanoSpendDatum = s3
                  }
            )
            $ \descriptor -> pif (pdescriptorIsWellFormed # descriptor) (pcon (PJust descriptor)) (pcon PNothing)
      )
      $ \finish ->
        -- @reference_script_facts@.
        pconstr scriptRef $ \absent fields ->
          pif
            (absent #== 1)
            (finish # (-1) # pconstant "" # 0 # pconstant "")
            ( pats [0, 1] (pconstrFields (pat 0 fields)) $ \case
                [languageD, bytesD] ->
                  plet (planguageTag languageD) $ \tag ->
                    plet (pasByteStr # bytesD) $ \scriptBytes ->
                      plet (pencodeMidgardVersionedScript # tag # scriptBytes) $ \scriptCbor ->
                        finish
                          # tag
                          # pscriptHash tag scriptBytes
                          # (plengthBS # scriptCbor)
                          # (pfromBytes # pconstant outputFieldIndex # index # scriptCbor)
                _ -> perror
            )
