{- | The readers of @onchain/aiken/lib/midgard/fraud-proofs/native-tx/components.ak@
(@fraud_proofs/native_tx/components@) that the walk reaches, with
@decode_definite_bytes_at@ of "Midgard.Lib.NativeTx.Codec" re-exported.
-}
module Midgard.Lib.NativeTx.Components (
  midgardTxInputItemBytes,
  MidgardTxInput (..),
  pdecodeDefiniteBytesAt,
  pdecodeMidgardTxInputCbor,
) where

import Midgard.Lib.Data (pguard, (#&&))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre, pdecodeDefiniteBytesAt)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @midgard_tx_input_item_bytes@.
midgardTxInputItemBytes :: Integer
midgardTxInputItemBytes = 38

-- | @MidgardTxInput@.
data MidgardTxInput s = MidgardTxInput
  { inputTxId :: Term s PByteString
  , inputOutputIndex :: Term s PInteger
  }

{- | @decode_midgard_tx_input_cbor@: exactly 38 bytes, @82@, a 32-byte tx-id
and the fixed @19 XXXX@ output index. Of the heads @decode_definite_bytes_at@
reads, only @58 20@ leaves the index where 38 bytes end it (@59 0020@ and
@5a 00000020@ run past them), so the bytes are @82 58 20@, the tx-id, @19@
and the index.
-}
pdecodeMidgardTxInputCbor :: Term s PByteString -> (MidgardTxInput s -> Term s r) -> Term s r
pdecodeMidgardTxInputCbor bytesTerm k =
  plet bytesTerm $ \bytes ->
    pguard (plengthBS # bytes #== pconstant midgardTxInputItemBytes #&& pbytesAre bytes 0 "\x82\x58\x20" #&& pbyteAt bytes 35 #== 25) $
      k (MidgardTxInput (psliceBS # 3 # 32 # bytes) (pbyteAt bytes 36 * 256 + pbyteAt bytes 37))
