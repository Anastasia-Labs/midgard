{- | The windowed reader of canonical Plutus data of
@onchain/aiken/lib/midgard/data-serialise-walk-v1.ak@
(@data_serialise_walk_v1@): the walk of "Midgard.Lib.DataWalk.Summary" over a
value whose bytes arrive in windows, one per transaction, and the flat-tree
frontier its long leaves and its caller hash chunks into.

The two walks differ in five things:

* a map's entry count: the summary walk refuses a map of more entries than
  half the bytes left (@2 * count <= end - next@); this walk does not, its
  window holding only part of the value;
* an indefinite byte string, and the indefinite magnitude of a tag 2 or 3
  integer: the summary walk reads it whole in one step; this walk streams it
  over as many steps and windows as it needs, each step taking chunks until
  one more 4,095-byte chunk of the leaf's committed bytes is held (the content
  of a byte string, the whole CBOR of an integer) and pausing before a chunk
  the window does not hold whole;
* the @Leaf@ frame such a leaf is streamed through, which only this walk has;
* a last chunk of 1 to 23 bytes behind a @58@ head: the summary walk refuses
  it, this walk reads it and counts the byte. No such walk passes
  @advance_serialise_v1@'s exit: the leaf's committed CBOR length is then
  that of no value and the root of every ancestor changes with it, so only
  hops of a walk that cannot finish are accepted;
* the size of a leaf: the summary walk fails above 16,384 bytes of content
  or of an integer's CBOR; this walk summarises a leaf of any length.

Beside the frames of the summary walk there is @Leaf@,
@Constr 6 [parent, tag, leaf, pending, length, CBOR length, all ff]@. A
frontier is @Constr 0 [count, length, peaks]@ and a peak
@Constr 0 [height, root, length]@, smallest first.

On state no walk writes the port fails where the Aiken walk hashes it as
given, as in the summary walk, and here also for a leaf root that is not 32
bytes.
-}
module Midgard.Lib.DataWalk.Serialise (
  emptyFrontier,
  pappendChunk,
  pappendChunks,
  pfrontierRoot,
  pbytesLeaf,
  prun,
) where

import Midgard.Lib.CekStagedBlob (chunkBytes, pchunkRoot)
import Midgard.Lib.Data (pat, pats, pcaseList, pconstrFields, pconstrOf, pguard, pinvert, pnonEmpty, (#&&), (#/=), (#||))
import Midgard.Lib.DataWalk.Summary (Adv, Env (..), Variant (..), magnitudeMemory, pallOnes, pbyteAtOr, pbytesNode, pwalk)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI, pbool, pboolOf)
import Midgard.Lib.ScriptDecode.Summary (phashBlobBranch, pintegerNode)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I, List))

-- The frontier ------------------------------------------------------------------

-- | @empty_frontier@: no chunk.
emptyFrontier :: Term s PData
emptyFrontier = pconstant (Constr 0 [I 0, I 0, List []])

{- | @merge(peaks, node)@, the node given by its parts.

Twin of the unexported @pmergePeak@ of "Midgard.Lib.ScriptDecode.Sink"; to be
folded after landing.
-}
pmerge :: Term s (PBuiltinList PData :--> PInteger :--> PByteString :--> PInteger :--> PBuiltinList PData)
pmerge = phoistAcyclic $ pfix $ \self -> plam $ \peaks height root len ->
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

{- | @append_chunk(frontier, chunk)@: appends a chunk of 1 to 4,095 bytes.
Fails for an empty or a longer chunk, and when a chunk before it was not full
(the frontier's length is not 4,095 times its count). The peaks' roots are
hashed as given: the caller takes the frontier from state it has checked.

Twin of the unexported, unchecked @pappendChunk@ of
"Midgard.Lib.ScriptDecode.Sink"; a fold follows.
-}
pappendChunk :: Term s (PData :--> PByteString :--> PData)
pappendChunk = phoistAcyclic $ plam $ \frontier chunk ->
  plet (plengthBS # chunk) $ \size ->
    pats [0, 1, 2] (pconstrFields frontier) $ \case
      [countD, lenD, peaks] ->
        plet (pasInt # countD) $ \count ->
          plet (pasInt # lenD) $ \len ->
            pguard (0 #< size #&& len #== count * pconstant chunkBytes) $
              pconstrOf
                0
                [ pI (count + 1)
                , pI (len + size)
                , pforgetData (pdata (pmerge # (pasList # peaks) # 0 # (pchunkRoot # chunk) # size))
                ]
      _ -> perror

-- | @append_chunks(frontier, chunks)@: appends the chunks, @B@ items, in order.
pappendChunks :: Term s (PData :--> PBuiltinList PData :--> PData)
pappendChunks = phoistAcyclic $ pfix $ \self -> plam $ \frontier chunks ->
  pcaseList chunks frontier $ \chunk rest -> self # (pappendChunk # frontier # (pasByteStr # chunk)) # rest

{- | @frontier_root(frontier)@: the flat root of the appended chunks' bytes.
Fails for a frontier of no chunk. The peaks are hashed as given, and a lone
peak's root is returned as it is: the caller takes the frontier from state
it has checked, or from 'pappendChunk' over such state.

Its fold is the unexported @paggregate@ of "Midgard.Lib.ScriptDecode.Sink";
to be folded after landing.
-}
pfrontierRoot :: Term s (PData :--> PByteString)
pfrontierRoot = phoistAcyclic $ plam $ \frontier ->
  pnonEmpty (pasList # pat 2 (pconstrFields frontier)) $ \smallest rest ->
    pats [1, 2] (pconstrFields smallest) $ \case
      [rootD, lenD] ->
        ( pfix $ \self -> plam $ \root len peaks ->
            pcaseList peaks root $ \left more ->
              pats [1, 2] (pconstrFields left) $ \case
                [leftRoot, leftLength] ->
                  plet (pasInt # leftLength + len) $ \merged ->
                    self # (phashBlobBranch # (pasByteStr # leftRoot) # root # merged) # merged # more
                _ -> perror
        )
          # (pasByteStr # rootD)
          # (pasInt # lenD)
          # rest
      _ -> perror

{- | @flush(leaf, pending, last)@: the full chunks of @pending@ enter the
leaf, and what is left too when @last@; gives the leaf and what stays pending.

Twin of the unexported @pflushSink@ of "Midgard.Lib.ScriptDecode.Sink", which
never takes the rest; a fold follows.
-}
pflush :: Term s (PData :--> PByteString :--> PBool :--> (PData :--> PByteString :--> r) :--> r)
pflush = phoistAcyclic $ plam $ \leaf0 pending0 final k ->
  ( pfix $ \self -> plam $ \leaf pending ->
      plet (plengthBS # pending) $ \size ->
        pif
          (pconstant chunkBytes #<= size)
          ( self
              # (pappendChunk # leaf # (psliceBS # 0 # pconstant chunkBytes # pending))
              # (psliceBS # pconstant chunkBytes # (size - pconstant chunkBytes) # pending)
          )
          (pif (final #&& 0 #< size) (k # (pappendChunk # leaf # pending) # pconstant "") (k # leaf # pending))
  )
    # leaf0
    # pending0

-- Leaves ------------------------------------------------------------------------

{- | @bytes_leaf(root, length, cbor_length)@: the summary of a byte string of
@length@ bytes whose content has flat root @root@ and whose CBOR has
@cbor_length@ bytes. Fails for a root that is not 32 bytes and for a length
outside 64 bits, where the Aiken function hashes them as given: no caller has
either, a root being a frontier's and a length a count of bytes read.
-}
pbytesLeaf :: Term s (PByteString :--> PInteger :--> PInteger :--> PData)
pbytesLeaf = phoistAcyclic $ plam $ \root len cborLength ->
  pguard (plengthBS # root #== 32) (pbytesNode # root # len # cborLength)

{- | @reach@: how far one leaf step reads from @start@: the offset after the
last chunk it takes (or after the break), the content bytes taken and whether
the break was read. It takes chunks while the leaf's committed bytes, @held@
before the first, stay below one chunk, and stops before a chunk the window
does not hold whole, a last short chunk counting only with its break. A
malformed chunk is @none@.
-}
preach :: Term s (PByteString :--> PInteger :--> PBool :--> PInteger :--> PInteger :--> PDelayed r :--> (PInteger :--> PInteger :--> PBool :--> r) :--> r)
preach = phoistAcyclic $ plam $ \bytes end isBytes held start none k ->
  ( pfix $ \self -> plam $ \at got ->
      let stop = k # at # got # pconstant False
       in plet (pbyteAtOr bytes end at) $ \first ->
            pif (first #== 0xff) (k # (at + 1) # got # pconstant True) $
              pif (first #< 0) stop $
                plet (first #== 0x58) $ \wide ->
                  plet (pif wide (pbyteAtOr bytes end (at + 1)) (pif (0x41 #<= first #&& first #<= 0x57) (first - 0x40) (-2))) $ \size ->
                    plet (pif wide (at + 2) (at + 1)) $ \content ->
                      -- The second head byte is past the window.
                      pif (size #== -1) stop $
                        pif (size #< 1 #|| 64 #< size) (pforce none) $
                          plet (content + size) $ \after ->
                            pif
                              (size #== 64)
                              ( pif (end #< after) stop $
                                  plet (got + 64) $ \taken ->
                                    pif
                                      (pconstant chunkBytes #<= held + pif isBytes taken (after - start))
                                      (k # after # taken # pconstant False)
                                      (self # after # taken)
                              )
                              -- A short chunk is the last: it is taken with its break.
                              ( pif (end #<= after) stop $
                                  pif (pbyteAt bytes after #== 0xff) (k # (after + 1) # (got + size) # pconstant True) (pforce none)
                              )
  )
    # start
    # 0

-- | @contents@: the content of the chunks in @[at, to)@, in order.
pcontents :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString)
pcontents = phoistAcyclic $ plam $ \bytes from to ->
  ( pfix $ \self -> plam $ \at ->
      pif (to #<= at) (pconstant "") $
        plet (pbyteAt bytes at) $ \first ->
          pif (first #== 0xff) (pconstant "") $
            pif
              (first #== 0x58)
              (plet (pbyteAt bytes (at + 1)) $ \size -> psliceBS # (at + 2) # size # bytes <> self # (at + 2 + size))
              (plet (first - 0x40) $ \size -> psliceBS # (at + 1) # size # bytes <> self # (at + 1 + size))
  )
    # from

{- | @stream@: one step of a leaf at an offset: the chunks up to one more
committed chunk, or up to and including the break. Refused when it can take
no chunk, when a magnitude starts with a zero byte, and when the leaf ends
with at most 64 bytes. The leaf is flushed before any of these is decided, as
the Aiken step does, so a frontier that refuses a chunk fails the script.
-}
pstream :: Env s r -> Term s (Adv r :--> PInteger :--> PData :--> PInteger :--> PData :--> PByteString :--> PInteger :--> PInteger :--> PBool :--> PBuiltinList PData :--> r)
pstream env = plam $ \next at parent tag leaf pending len cborLength allOnes stack ->
  plet (tag #== 0) $ \isBytes ->
    preach
      # env.bytes
      # env.end
      # isBytes
      # (plengthBS # pending)
      # at
      # pdelay env.refused
      # plam
        ( \after got done ->
            pif (after #== at) env.refused $
              plet (pif (isBytes #|| allOnes #|| len #== 0) (pcontents # env.bytes # at # after) (pconstant "")) $ \content ->
                pflush
                  # leaf
                  # (pending <> pif isBytes content (psliceBS # at # (after - at) # env.bytes))
                  # done
                  # plam
                    ( \flushed left ->
                        plet (len + got) $ \size ->
                          plet (cborLength + after - at) $ \cbor ->
                            let stillOnes = allOnes #&& pallOnes # content
                             in pif (pinvert (0 #< len #|| isBytes #|| (0 #< plengthBS # content #&& pbyteAt content 0 #/= 0))) env.refused $
                                  pif
                                    done
                                    -- An indefinite string is canonical only past 64 bytes.
                                    ( pif (size #<= 64) env.refused $
                                        plet (pfrontierRoot # flushed) $ \root ->
                                          env.complete
                                            # next
                                            # pif
                                              isBytes
                                              (pbytesLeaf # root # size # cbor)
                                              (pguard (plengthBS # root #== 32) (pintegerNode # root # cbor # magnitudeMemory tag size stillOnes))
                                            # after
                                            # parent
                                            # stack
                                    )
                                    (next # after # pconstrOf 6 [parent, pI tag, flushed, pB left, pI size, pI cbor, pbool stillOnes] # stack)
                    )
        )

windowed :: Variant
windowed =
  Variant
    { mapFits = False
    , reader = \env k ->
        plet (pstream env) $ \stream ->
          k
            ( \next tag at start frame stack ->
                stream
                  # next
                  # start
                  # frame
                  # tag
                  # emptyFrontier
                  -- An integer's leaf commits its whole CBOR, from the tag byte.
                  # pif (tag #== 0) (pconstant "") (psliceBS # at # (start - at) # env.bytes)
                  # 0
                  # (start - at)
                  # (tag #/= 2)
                  # stack
            )
            ( Just $ \next at fs stack ->
                pats [0, 1, 2, 3, 4, 5, 6] fs $ \case
                  [parent, tag, leaf, pending, len, cborLength, allOnes] ->
                    stream # next # at # parent # (pasInt # tag) # leaf # (pasByteStr # pending) # (pasInt # len) # (pasInt # cborLength) # pboolOf allOnes # stack
                  _ -> perror
            )
    }

pwalkWindowed :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PData :--> PBuiltinList PData :--> Adv r :--> (PData :--> r) :--> PDelayed r :--> r)
pwalkWindowed = phoistAcyclic (pwalk windowed)

{- | @run(bytes, at, frame, stack, end, steps)@: up to @steps@ steps over the
window @bytes[at, end)@ from a frame and a stack (top first), ending in one of

* @advanced offset frame stack@ (@Advanced@): the steps are spent;
* @finished summary@ (@Finished@): the value is summarised and ends at @end@;
* @refused@ (@Refused@): the bytes are not canonical, or a step needs bytes
  the window does not hold.

The caller must have taken @frame@ from the state it stores and held @stack@,
above the root of what it did not reveal, to the stack root stored with it
('Midgard.Lib.DataWalk.Summary.pchain'), as @advance_serialise_v1@ does. A
frame or an entry that fails that check is read by position: it fails, or
gives a summary of bytes that were never read.

No steps (@steps@ 0) gives the offset, frame and stack back and reads
nothing; a negative count never runs out. Every other step reads at least a
byte or pops an entry, a leaf step that can take no chunk being refused. The
frame and the stack are evaluated before a result is given; only the result
taken is. Fails when a fold finds the stack empty, when a frontier refuses a
chunk, and when a leaf ends over a frontier of no chunk.
-}
prun ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  -- | advanced: the offset, the frame and the stack
  (Term s PInteger -> Term s PData -> Term s (PBuiltinList PData) -> Term s r) ->
  -- | finished
  (Term s PData -> Term s r) ->
  -- | refused
  Term s r ->
  Term s r
prun bytes at frame stack end steps advanced finished refused =
  pwalkWindowed # bytes # end # steps # at # frame # stack # plam advanced # plam finished # pdelay refused
