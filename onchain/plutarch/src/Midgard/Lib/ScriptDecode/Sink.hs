{- | The streaming sinks of @lib/midgard/script-decode-bits-v1.ak@ and the
blob frontier of @cek-blob-frontier-v1.ak@ they push into.

@BlobSink { frontier, pending }@ commits a byte stream: full 4,095-byte
chunks enter the frontier, the rest waits. @MagSink@ commits an integer's
magnitude, short (up to 64 bytes) or streamed as canonical CBOR.

@append_chunk_v1@ and @finalize_v1@ re-check that the frontier is well formed
on every call. The port does not: a frontier here is either the empty one or
the result of these appends (C4, @docs/cross-validator-facts.md@), so every
check holds.
-}
module Midgard.Lib.ScriptDecode.Sink (
  pappendPeak,
  paggregate,
  pflushChunks,
  pemptySink,
  psinkLength,
  psinkPush,
  psinkRoot,
  pmagNew,
  pmagPush,
  pmagFinish,
) where

import Data.ByteString qualified as BS
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pconstr, pconstrFields, pconstrOf, pnonEmpty, (#&&), (#||))
import Midgard.Lib.ScriptDecode.Exec (pB, pI, pbitLength8, pbool, pboolOf, pcountSetBits, pindexByte, pmkPair, ppow2)
import Midgard.Lib.ScriptDecode.Machine (pconsByte)
import Midgard.Lib.ScriptDecode.Summary (phashBlobBranch, phashBlobChunk, pintegerMemory, pintegerNode, pintegerSummary)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

maxChunk :: Integer
maxChunk = 4095

-- | @empty_sink()@: an empty frontier and nothing pending.
pemptySink :: Term s PData
pemptySink = pconstant (PD.Constr 0 [PD.Constr 0 [PD.I 0, PD.I 0, PD.List []], PD.B ""])

-- | @drop(bytes, n)@.
pdropBytes :: Term s PInteger -> Term s PByteString -> Term s PByteString
pdropBytes n b = psliceBS # n # (plengthBS # b - n) # b

-- | @sink_length@: the frontier's bytes and the pending ones.
psinkLength :: Term s (PData :--> PInteger)
psinkLength = phoistAcyclic $ plam $ \sink ->
  pats [0, 1] (pconstrFields sink) $ \case
    [frontier, pending] -> pasInt # pat 1 (pconstrFields frontier) + plengthBS # (pasByteStr # pending)
    _ -> perror

{- | @merge_peak(peaks, Peak { height, root, byte_length })@, the appended
peak given by its parts.
-}
pmergePeak :: Term s (PBuiltinList PData :--> PInteger :--> PByteString :--> PInteger :--> PBuiltinList PData)
pmergePeak = phoistAcyclic $ pfix $ \self -> plam $ \peaks height root len ->
  pcaseList peaks (pconsBuiltin # peak height root len # pcon PNil) $ \left rest ->
    pats [0, 1, 2] (pconstrFields left) $ \case
      [leftHeight, leftRoot, leftLength] ->
        pif
          (pasInt # leftHeight #== height)
          ( plet (pasInt # leftLength + len) $ \merged ->
              self # rest # (height + 1) # (phashBlobBranch # (pasByteStr # leftRoot) # root # merged) # merged
          )
          (pconsBuiltin # peak height root len # peaks)
      _ -> perror
  where
    peak height root len = pconstrOf 0 [pI height, pB root, pI len]

-- | Append a chunk whose hash and length the caller has established.
pappendPeak :: Term s PInteger -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
pappendPeak count len peaks root size =
  pconstrOf
    0
    [ pI (count + 1)
    , pI (len + size)
    , pforgetData (pdata (pmergePeak # peaks # 0 # root # size))
    ]

-- | Drain full chunks. Each consumer chooses how to check a chunk and
-- whether to commit the last short chunk or carry it to the next window.
pflushChunks ::
  (Term s PData -> Term s PByteString -> Term s PData) ->
  (Term s PData -> Term s PByteString -> Term s PInteger -> Term s r) ->
  Term s (PData :--> PByteString :--> r)
pflushChunks append finish = pfix $ \self -> plam $ \frontier pending ->
  plet (plengthBS # pending) $ \size ->
    pif
      (pconstant maxChunk #<= size)
      ( self
          # append frontier (psliceBS # 0 # pconstant maxChunk # pending)
          # (psliceBS # pconstant maxChunk # (size - pconstant maxChunk) # pending)
      )
      (finish frontier pending size)

-- | @flush_sink(frontier, pending)@.
pflushSink :: Term s (PData :--> PByteString :--> PData)
pflushSink = phoistAcyclic $ pflushChunks append (\frontier pending _ -> pconstrOf 0 [frontier, pB pending])
  where
    append frontier bytes =
      pats [0, 1, 2] (pconstrFields frontier) $ \case
        [count, len, peaks] ->
          plet bytes $ \chunk ->
            plet (plengthBS # chunk) $ \size ->
              pappendPeak (pasInt # count) (pasInt # len) (pasList # peaks) (phashBlobChunk # chunk) size
        _ -> perror

-- | @sink_push(sink, bytes)@.
psinkPush :: Term s (PData :--> PByteString :--> PData)
psinkPush = phoistAcyclic $ plam $ \sink b ->
  pats [0, 1] (pconstrFields sink) $ \case
    [frontier, pending] -> pflushSink # frontier # (pasByteStr # pending <> b)
    _ -> perror

{- | @sink_root@: the blob root of everything pushed, the pending bytes
appended as the last chunk (an empty one when nothing was pushed).
-}
psinkRoot :: Term s (PData :--> PByteString)
psinkRoot = phoistAcyclic $ plam $ \sink ->
  pats [0, 1] (pconstrFields sink) $ \case
    [frontier, pendingD] ->
      pats [0, 1, 2] (pconstrFields frontier) $ \case
        [countD, _, peaksD] ->
          plet (pasByteStr # pendingD) $ \pending ->
            plet (plengthBS # pending) $ \plen ->
              plet (pasInt # countD) $ \count ->
                plet (pasList # peaksD) $ \peaks ->
                  pnonEmpty
                    ( pif
                        (0 #< plen #|| count #== 0)
                        (pmergePeak # peaks # 0 # (phashBlobChunk # pending) # plen)
                        peaks
                    )
                    paggregate
        _ -> perror
    _ -> perror

-- | @aggregate_peaks(right, left).root@: the peaks folded from the right; only the root is read.
paggregate :: Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString
paggregate right left =
  pats [1, 2] (pconstrFields right) $ \case
    [rootD, lenD] ->
      ( pfix $ \self -> plam $ \root len peaks ->
          pcaseList peaks root $ \peak rest ->
            pats [1, 2] (pconstrFields peak) $ \case
              [leftRoot, leftLength] ->
                plet (pasInt # leftLength + len) $ \merged ->
                  self # (phashBlobBranch # (pasByteStr # leftRoot) # root # merged) # merged # rest
              _ -> perror
      )
        # (pasByteStr # rootD)
        # (pasInt # lenD)
        # left
    _ -> perror

-- Magnitude sink -----------------------------------------------------------------

-- | @mag_new(negative)@: @MagShort { negative, #"" }@.
pmagNew :: Term s PBool -> Term s PData
pmagNew negative = pconstrOf 0 [pbool negative, pB (pconstant "")]

-- | @strip_zeros@.
pstripZeros :: Term s (PByteString :--> PByteString)
pstripZeros = phoistAcyclic $ pfix $ \self -> plam $ \b ->
  pif (plengthBS # b #== 0) b $
    pif (pindexByte # b # 0 #== 0) (self # pdropBytes 1 b) b

-- | @all_ones@.
pallOnes :: Term s PByteString -> Term s PBool
pallOnes b = pcountSetBits # b #== 8 * plengthBS # b

{- | @long_push@ with @flush_magnitude@: the @MagLong@ after @part ++ bytes@
is flushed in 64-byte CBOR chunks.
-}
plongPush :: Term s (PData :--> PData :--> PByteString :--> PInteger :--> PData :--> PBool :--> PByteString :--> PData)
plongPush = phoistAcyclic $ plam $ \negative sink part total first ones b ->
  ( pfix $ \flush -> plam $ \s p ->
      pif
        (plengthBS # p #< 64)
        (pconstrOf 1 [negative, s, pB p, pI (total + plengthBS # b), first, pbool (ones #&& pallOnes b)])
        (flush # (psinkPush # s # (pconstant (BS.pack [0x58, 0x40]) <> psliceBS # 0 # 64 # p)) # pdropBytes 64 p)
  )
    # sink
    # (part <> b)

-- | @mag_push(mag, bytes)@.
pmagPush :: Term s (PData :--> PByteString :--> PData)
pmagPush = phoistAcyclic $ plam $ \mag b ->
  pconstr mag $ \tag fields ->
    pcaseInt
      tag
      [ pats [0, 1] fields $ \case
          [negative, magnitudeD] ->
            plet (pasByteStr # magnitudeD) $ \magnitude ->
              plet (pif (plengthBS # magnitude #== 0) (pstripZeros # b) (magnitude <> b)) $ \joined ->
                pif
                  (plengthBS # joined #<= 64)
                  (pconstrOf 0 [negative, pB joined])
                  ( plongPush
                      # negative
                      # (psinkPush # pemptySink # pif (pboolOf negative) (pconstant (BS.pack [0xc3, 0x5f])) (pconstant (BS.pack [0xc2, 0x5f])))
                      # (psliceBS # 0 # 1 # joined)
                      # 1
                      # pI (pindexByte # joined # 0)
                      # pconstant True
                      # pdropBytes 1 joined
                  )
          _ -> perror
      , pats [0, 1, 2, 3, 4, 5] fields $ \case
          [negative, sink, part, total, first, ones] ->
            plongPush # negative # sink # (pasByteStr # part) # (pasInt # total) # first # pboolOf ones # b
          _ -> perror
      ]

{- | @mag_finish(mag)@: the integer's summary and its memory size in words,
as a pair of @Data@.
-}
pmagFinish :: Term s (PData :--> PBuiltinPair PData PData)
pmagFinish = phoistAcyclic $ plam $ \mag ->
  pconstr mag $ \tag fields ->
    pcaseInt
      tag
      [ pats [0, 1] fields $ \case
          [negative, magnitudeD] ->
            plet (pasByteStr # magnitudeD) $ \magnitude ->
              plet (pif (plengthBS # magnitude #== 0) 0 (pbyteStringToInteger # pmostSignificantFirst # magnitude)) $ \m ->
                plet (pif (pboolOf negative) (-1 - m) m) $ \value ->
                  pmkPair # (pintegerSummary # value) # pI (pintegerMemory # value)
          _ -> perror
      , pats [0, 1, 2, 3, 4, 5] fields $ \case
          [negative, sink, partD, totalD, firstD, ones] ->
            plet (pasByteStr # partD) $ \part ->
              plet (plengthBS # part) $ \remainder ->
                plet (part <> pconstant (BS.singleton 0xff)) $ \closing ->
                  plet (psinkPush # sink # pif (remainder #== 0) closing (pif (remainder #< 24) (pconsByte # (64 + remainder) # closing) (pconsByte # 88 # (pconsByte # remainder # closing)))) $ \closed ->
                    plet (psinkLength # closed) $ \cborLength ->
                      plet (pasInt # firstD) $ \first ->
                        plet (pbitLength8 # first) $ \firstBits ->
                          plet (pif (pboolOf negative #&& pboolOf ones #&& first #== ppow2 # firstBits - 1) 1 0) $ \carry ->
                            plet (pdiv # (8 * (pasInt # totalD - 1) + firstBits + carry - 1) # 64 + 1) $ \words ->
                              pmkPair # (pintegerNode # (psinkRoot # closed) # cborLength # (4 + words)) # pI words
          _ -> perror
      ]
