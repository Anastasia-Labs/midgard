{- | Complete flat chunk-tree rooting and staged-operand binding of
@onchain/aiken/lib/midgard/cek-staged-blob-v1.ak@ (K158 — completes 100% of
@cek-staged-blob-v1.ak@ together with "Midgard.Lib.CekStagedBlob", leaving
only @cek-staged-arm-v1@, @cek-staged-product-v1@, @cek-serialise-loop-v1@,
and @cek-write-bits-loop-v1@ for K159):

* re-exports 'chunkBytes', 'pchunkRoot', 'pconcatBalanced' from
  "Midgard.Lib.CekStagedBlob";
* 'pconcatBalancedBS' (unboxed byte-string list balanced concatenation);
* 'pbranchRoot' (re-exporting 'Midgard.Lib.ScriptDecode.Summary.phashBlobBranch');
* 'pflatRoot', 'pflatRootOfPieces', 'pcollectRuns', 'poperandChunks',
  'pbindOperandWith', 'pbindOperand'.

Every exported function keeps every validation check of @cek-staged-blob-v1.ak@:
1–3 chunks per staging output under @Constr 0 [List [B ...]]@ inline datum,
strict ledger-order reference-input walk, canonical multi-chunk shape (every
non-final chunk 4,095 bytes; final chunk non-empty and at most 4,095 bytes),
and exact flat-tree branch lengths.
-}
module Midgard.Lib.Cek.Staged.Blob (
  -- * Re-exports from "Midgard.Lib.CekStagedBlob"
  chunkBytes,
  pchunkRoot,
  pconcatBalanced,

  -- * Unboxed balanced concatenation & flat chunk-tree roots
  pconcatBalancedBS,
  pbranchRoot,
  pflatRoot,
  pflatRootOfPieces,

  -- * Staged reference-input runs & operand binding
  pcollectRuns,
  poperandChunks,
  pbindOperandWith,
  pbindOperand,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.CekStagedBlob (chunkBytes, pchunkRoot, pconcatBalanced)
import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, poutRefEq)
import Midgard.Lib.Data (
  pat,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pguard,
  pnoMore,
  pnonEmpty,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (phashBlobBranch)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants --------------------------------------------------------------------

fullChunkPrefix :: ByteString
fullChunkPrefix = "MidgardCekBlobChunkV1\x59\x0f\xff"

pfullChunkRoot :: Term s PByteString -> Term s PByteString
pfullChunkRoot chunk = pblake2b_256 # (pconstant fullChunkPrefix <> chunk)

-- Unboxed balanced concatenation -----------------------------------------------

{- | Balanced pairwise concatenation over native @PBuiltinList PByteString@,
avoiding @B@-data boxing in staged integer/blob loops.
-}
pconcatBalancedBS :: Term s (PBuiltinList PByteString :--> PByteString)
pconcatBalancedBS = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pconstant "") $ \x rest ->
    pcaseList rest x (\_ _ -> self # (pairs # xs))
  where
    pairs :: Term s (PBuiltinList PByteString :--> PBuiltinList PByteString)
    pairs = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pcon PNil) $ \l rest ->
        pcaseList rest (pconsBuiltin # l # pcon PNil) $ \r more ->
          pconsBuiltin # (l <> r) # (self # more)

-- Flat chunk-tree roots --------------------------------------------------------

-- | @cek_staged_blob_v1.branch_root_v1(left, right, byte_length)@.
pbranchRoot :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
pbranchRoot = phashBlobBranch

pfoldTree :: Term s (PBuiltinList PByteString :--> PInteger :--> PInteger :--> PByteString)
pfoldTree = phoistAcyclic $ pfix $ \self -> plam $ \nodes width total ->
  pnonEmpty nodes $ \h t ->
    pcaseList
      t
      h
      (\_ _ -> self # (foldLevel # nodes # 0 # width # total) # (width + width) # total)
  where
    foldLevel :: Term s (PBuiltinList PByteString :--> PInteger :--> PInteger :--> PInteger :--> PBuiltinList PByteString)
    foldLevel = pfix $ \self -> plam $ \xs start width total ->
      pcaseList xs (pcon PNil) $ \l rest ->
        pcaseList
          rest
          (pconsBuiltin # l # pcon PNil)
          ( \r more ->
              plet (start + width + width) $ \next ->
                plet (pif (next #< total) next total) $ \end ->
                  pconsBuiltin # (pbranchRoot # l # r # (end - start)) # (self # more # next # width # total)
          )

-- | @cek_staged_blob_v1.flat_root_v1(bytes)@.
pflatRoot :: Term s (PByteString :--> PByteString)
pflatRoot = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \total ->
    pif
      (total #<= pconstant chunkBytes)
      (pchunkRoot # bs)
      (pfoldTree # (sliceRoots # bs # 0 # total) # pconstant chunkBytes # total)
  where
    sliceRoots :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PByteString)
    sliceRoots = pfix $ \self -> plam $ \bs off total ->
      pif
        (off #< total)
        ( plet (off + pconstant chunkBytes) $ \next ->
            pconsBuiltin
              # pif
                (next #<= total)
                (pfullChunkRoot (psliceBS # off # pconstant chunkBytes # bs))
                (pchunkRoot # (psliceBS # off # (total - off) # bs))
              # (self # bs # next # total)
        )
        (pcon PNil)

-- | @cek_staged_blob_v1.flat_root_of_pieces_v1(pieces)@.
pflatRootOfPieces :: Term s (PBuiltinList PByteString :--> PByteString)
pflatRootOfPieces = phoistAcyclic $ plam $ \pieces ->
  pmatch (pieceChunkRoots # pieces # pconstant "" # 0) $ \case
    PPair roots len ->
      pcaseList
        roots
        (pchunkRoot # pconstant "")
        (\_ _ -> pfoldTree # roots # pconstant chunkBytes # len)
  where
    pieceChunkRoots :: Term s (PBuiltinList PByteString :--> PByteString :--> PInteger :--> PPair (PBuiltinList PByteString) PInteger)
    pieceChunkRoots = pfix $ \self -> plam $ \ps carry carryLen ->
      pcaseList
        ps
        ( pif
            (0 #< carryLen)
            (pcon (PPair (pconsBuiltin # (pchunkRoot # carry) # pcon PNil) carryLen))
            (pcon (PPair (pcon PNil) 0))
        )
        ( \piece rest ->
            plet (plengthBS # piece) $ \size ->
              plet (pconstant chunkBytes - carryLen) $ \missing ->
                pif
                  (size #< missing)
                  (self # rest # (carry <> piece) # (carryLen + size))
                  ( pmatch (pieceTailRoots self # piece # missing # size # rest) $ \case
                      PPair roots len ->
                        pcon
                          ( PPair
                              (pconsBuiltin # pfullChunkRoot (carry <> (psliceBS # 0 # missing # piece)) # roots)
                              (len + pconstant chunkBytes)
                          )
                  )
        )
    pieceTailRoots ::
      Term s (PBuiltinList PByteString :--> PByteString :--> PInteger :--> PPair (PBuiltinList PByteString) PInteger) ->
      Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PByteString :--> PPair (PBuiltinList PByteString) PInteger)
    pieceTailRoots pcr = pfix $ \self -> plam $ \piece off size rest ->
      plet (size - off) $ \rem' ->
        pif
          (pconstant chunkBytes #<= rem')
          ( pmatch (self # piece # (off + pconstant chunkBytes) # size # rest) $ \case
              PPair roots len ->
                pcon
                  ( PPair
                      (pconsBuiltin # pfullChunkRoot (psliceBS # off # pconstant chunkBytes # piece) # roots)
                      (len + pconstant chunkBytes)
                  )
          )
          (pcr # rest # (psliceBS # off # rem' # piece) # rem')

-- Staged reference-input runs & operand binding --------------------------------

prunChunks :: Term s (PData :--> PBuiltinList PByteString)
prunChunks = phoistAcyclic $ plam $ \resolved ->
  pconstr (pinlineDatum (pat 2 (pconstrFields resolved))) $ \ctor fs ->
    pguard (ctor #== 0) $
      pnonEmpty fs $ \itemsD moreF ->
        pnoMore moreF $
          pnonEmpty (pasList # itemsD) $ \c1 r1 ->
            pcaseList
              r1
              (pconsBuiltin # (pasByteStr # c1) # pcon PNil)
              ( \c2 r2 ->
                  pcaseList
                    r2
                    (pconsBuiltin # (pasByteStr # c1) # (pconsBuiltin # (pasByteStr # c2) # pcon PNil))
                    ( \c3 r3 ->
                        pnoMore r3 $
                          pconsBuiltin
                            # (pasByteStr # c1)
                            # (pconsBuiltin # (pasByteStr # c2) # (pconsBuiltin # (pasByteStr # c3) # pcon PNil))
                    )
              )

{- | @cek_staged_blob_v1.collect_runs_v1(reference_inputs, refs)@.
Walks @reference_inputs@ once, finding every @OutputReference@ in @refs@ in
strict order and extracting its 1–3 chunks.
-}
pcollectRuns :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList (PBuiltinList PByteString))
pcollectRuns = phoistAcyclic $ pfix $ \self -> plam $ \refInputs refs ->
  pcaseList refs (pcon PNil) $ \wanted restRefs ->
    ( pfix $ \seek -> plam $ \inps ->
        pnonEmpty inps $ \inp later ->
          pinput inp $ \ref resolved ->
            pif
              (poutRefEq # ref # wanted)
              (pconsBuiltin # (prunChunks # resolved) # (self # later # restRefs))
              (seek # later)
    )
      # refInputs

pappendBS :: Term s (PBuiltinList PByteString :--> PBuiltinList PByteString :--> PBuiltinList PByteString)
pappendBS = phoistAcyclic $ pfix $ \self -> plam $ \xs ys ->
  pcaseList xs ys (\h t -> pconsBuiltin # h # (self # t # ys))

-- | @cek_staged_blob_v1.operand_chunks_v1(runs, indices)@.
poperandChunks :: Term s (PBuiltinList (PBuiltinList PByteString) :--> PBuiltinList PData :--> PBuiltinList PByteString)
poperandChunks = phoistAcyclic $ plam $ \runs ->
  pfix $ \self -> plam $ \idxs ->
    pcaseList idxs (pcon PNil) $ \idxD rest ->
      pappendBS # pindexFrom0 (pasInt # idxD) runs # (self # rest)

phashOperandChunks :: Term s (PBuiltinList PByteString :--> PPair (PBuiltinList PByteString) PInteger)
phashOperandChunks = phoistAcyclic $ pfix $ \self -> plam $ \chunks ->
  pnonEmpty chunks $ \c rest ->
    pcaseList
      rest
      ( plet (plengthBS # c) $ \len ->
          pguard (0 #< len) $
            pcon (PPair (pconsBuiltin # (pchunkRoot # c) # pcon PNil) len)
      )
      ( \_ _ ->
          pguard (plengthBS # c #== pconstant chunkBytes) $
            pmatch (self # rest) $ \case
              PPair roots len ->
                pcon (PPair (pconsBuiltin # pfullChunkRoot c # roots) (len + pconstant chunkBytes))
      )

-- | CPS form of @cek_staged_blob_v1.bind_operand_v1(runs, indices)@, avoiding Data boxing.
pbindOperandWith ::
  Term s (PBuiltinList (PBuiltinList PByteString)) ->
  Term s (PBuiltinList PData) ->
  (Term s PByteString -> Term s PInteger -> Term s (PBuiltinList PByteString) -> Term s r) ->
  Term s r
pbindOperandWith runs idxs k =
  plet (poperandChunks # runs # idxs) $ \chunks ->
    pnonEmpty chunks $ \only rest ->
      pcaseList
        rest
        (k (pchunkRoot # only) (plengthBS # only) chunks)
        ( \_ _ ->
            pmatch (phashOperandChunks # chunks) $ \case
              PPair roots len ->
                k (pfoldTree # roots # pconstant chunkBytes # len) len chunks
        )

-- | Data-returning @cek_staged_blob_v1.bind_operand_v1(runs, indices)@ -> @StagedOperandV1@.
pbindOperand :: Term s (PBuiltinList (PBuiltinList PByteString) :--> PBuiltinList PData :--> PData)
pbindOperand = phoistAcyclic $ plam $ \runs idxs ->
  pbindOperandWith runs idxs $ \root len chunks ->
    pconstrOf 0 [pB root, pI len, plistData # (boxBS # chunks)]
  where
    boxBS :: Term s (PBuiltinList PByteString :--> PBuiltinList PData)
    boxBS = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pcon PNil) (\h t -> pconsBuiltin # pB h # (self # t))
