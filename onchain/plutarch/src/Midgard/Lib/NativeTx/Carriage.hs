{- | The parts of @onchain/aiken/lib/midgard/native-tx-carriage-v1.ak@
(@native_tx_carriage_v1@) that the field-preimage certificate reaches: the
§8.6 certification predicate.
-}
module Midgard.Lib.NativeTx.Carriage (
  pverifyFieldPreimageCertificateV1,
) where

import Midgard.Lib.Data (pguard)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..), pdecodeNativeTxWitnessSetCompact, pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.FieldAccess (
  FieldPreimageCertificateV1 (..),
  chunkBytesK,
  pchunkWalk,
  pfieldCommitment,
  pfieldCommitmentAt,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude

{- | @verify_field_preimage_certificate_v1@, with the chunks named by their
reference-input indices instead of read beforehand (Aiken maps
@raw_carriage_bytes@ over the indices in the handler; the walk here reads each
chunk where it checks it).

Unit when the certificate is the one the supplied compact structures and
chunks prove; the script fails otherwise.
-}
pverifyFieldPreimageCertificateV1 ::
  Term s PInteger ->
  FieldPreimageCertificateV1 s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pverifyFieldPreimageCertificateV1 sourceKind cert compactCbor witnessSetTerm referenceInputs chunkIndices =
  plet witnessSetTerm $ \witnessSetCbor ->
    -- The owner must be a spendable key hash or the output is dead.
    pguard (plengthBS # (pasByteStr # cert.certOwner) #== 28) $
      pverifyTxCompactCborV1 sourceKind (pasByteStr # cert.certTxId) compactCbor $ \view ->
        pguard (pblake2b_256 # witnessSetCbor #== view.witnessSetHash) $
          -- Decoded for every field index, 0 to 5 included, as the Aiken build does.
          pdecodeNativeTxWitnessSetCompact witnessSetCbor $ \witnessSet ->
            plet (pfieldCommitmentAt view.body witnessSet (pasInt # cert.certFieldIndex)) $ \expected ->
              pguard (pasByteStr # cert.certFieldHash #== expected) $
                plet (pasInt # cert.certTotalLength) $ \total ->
                  -- §8.4's tier boundary (no aggregate cap here so > 32,768 B
                  -- fraudulent field preimages remain certifiable for fault proofs).
                  pguard (pconstant chunkBytesK #< total) $
                    pif
                      ( pfieldCommitment (pprovenChunks # referenceInputs # total # chunkIndices # (pasList # cert.certChunkDigests))
                          #== expected
                      )
                      (pconstant ())
                      perror

{- | The mint's walk ('pchunkWalk'): the concatenation of the chunks the
indices name, each chunk's @blake2b_256@ its digest. With the walk's count
and length checks that is Aiken's conjunction of @chunk_count ==
expected_chunk_count(total_length)@, @list.length(chunks) == chunk_count@,
@chunk_lengths_match@ and @list.map(chunks, blake2b_256) == chunk_digests@.
-}
pprovenChunks ::
  Term s (PBuiltinList PData :--> PInteger :--> PBuiltinList PData :--> PBuiltinList PData :--> PByteString)
pprovenChunks =
  pchunkWalk
    (pasByteStr #)
    (\chunk k -> k (plengthBS # chunk))
    (\chunk digest rest -> pguard (pblake2b_256 # chunk #== pasByteStr # digest) rest)
    (<>)
    id
