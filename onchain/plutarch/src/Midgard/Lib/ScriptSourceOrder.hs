{- | The order of script sources of
@onchain/aiken/lib/midgard/script-source-order-v1.ak@
(@midgard/script_source_order_v1@).
-}
module Midgard.Lib.ScriptSourceOrder (
  pscriptSourcePhysicalIndex,
) where

import Midgard.Lib.Data (pguard, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @script_source_physical_index@: where the source a lookup visits at
@source_cursor@ sits in the source frontier. The frontier holds the inline
scripts first, then the reference scripts; a lookup visits the reference
scripts first. An inline count outside 0 to the source count and a cursor
outside the sources fail.
-}
pscriptSourcePhysicalIndex :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
pscriptSourcePhysicalIndex inlineCount sourceCount sourceCursor =
  plet inlineCount $ \inline ->
    plet sourceCount $ \sources ->
      plet sourceCursor $ \cursor ->
        pguard (0 #<= inline #&& inline #<= sources #&& 0 #<= cursor #&& cursor #< sources) $
          plet (sources - inline) $ \references ->
            pif (cursor #< references) (inline + cursor) (cursor - references)
