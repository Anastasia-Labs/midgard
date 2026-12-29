{- | What the fraud-proof scripts reach of
@onchain/aiken/lib/midgard/ledger-output-v1.ak@ (@midgard/ledger_output_v1@):
the asset-count guardrail and the canonical address bytes.
@decode_canonical_output@ is reached by no fraud-proof script and is not here.

@asset_key_precedes(left, right)@ has no function here: it is
@less_than_bytearray@, so a caller writes @left #< right@ on the two byte
strings. Aiken calls it on two policy ids or on two asset names, never on a
concatenation of the two.
-}
module Midgard.Lib.LedgerOutput (
  maxDistinctAssetCount,
  CanonicalAddress (..),
  pisCanonicalAddress,
  pcanonicalAddress,
) where

import Midgard.Lib.Data ((#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @max_distinct_asset_count@.
maxDistinctAssetCount :: Integer
maxDistinctAssetCount = 16_384

{- | @MidgardAddress@ as @decode_canonical_address_bytes@ gives it, each part
read from the bytes when it is used. No part can fail on bytes
'pisCanonicalAddress' holds for, so a caller may read any of them, or none.

The payment credential is @ScriptCredential(paymentHash)@ when
@paymentIsScript@ and @PubKeyCredential(paymentHash)@ otherwise; the stake
credential is @None@ unless @hasStake@, and then likewise.
-}
data CanonicalAddress s = CanonicalAddress
  { protected :: Term s PBool
  , networkId :: Term s PInteger
  , paymentIsScript :: Term s PBool
  , paymentHash :: Term s PByteString
  , hasStake :: Term s PBool
  , stakeIsScript :: Term s PBool
  , stakeHash :: Term s PByteString
  }

{- | Whether @decode_canonical_address_bytes@ gives @Some@: 29 bytes under an
enterprise header (type 6 or 7) or 57 bytes under a base header (type 0 to 3).
The network nibble is not constrained. It never fails.
-}
pisCanonicalAddress :: Term s (PByteString :--> PBool)
pisCanonicalAddress = phoistAcyclic $ plam $ \bytes ->
  plet (plengthBS # bytes) $ \len ->
    pif
      (len #== 29)
      (plet (pbyteAt bytes 0) $ \h -> 95 #< h #&& h #< 128)
      (len #== 57 #&& pbyteAt bytes 0 #< 64)

{- | @decode_canonical_address_bytes@: @none@ for bytes that are not a
canonical address, otherwise the continuation on its parts.
-}
pcanonicalAddress :: Term s PByteString -> Term s r -> (CanonicalAddress s -> Term s r) -> Term s r
pcanonicalAddress bytesTerm none some =
  plet bytesTerm $ \bytes ->
    pif
      (pisCanonicalAddress # bytes)
      ( plet (pbyteAt bytes 0) $ \header ->
          plet (pdiv # header # 16) $ \kind ->
            plet (pmod # header # 16) $ \nibble ->
              plet (8 #<= nibble) $ \prot ->
                some
                  CanonicalAddress
                    { protected = prot
                    , networkId = pif prot (nibble - 8) nibble
                    , paymentIsScript = pmod # kind # 2 #== 1
                    , paymentHash = psliceBS # 1 # 28 # bytes
                    , hasStake = kind #< 4
                    , stakeIsScript = kind #== 2 #|| kind #== 3
                    , stakeHash = psliceBS # 29 # 28 # bytes
                    }
      )
      none
