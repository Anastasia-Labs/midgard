{- | The resumable reader of canonical Plutus data of
@onchain/aiken/lib/midgard/canonical-plutus-data-stream-v1.ak@
(@canonical_plutus_data_stream_v1@), with the constants it takes from
@canonical_plutus_data_v1@.

A span of bytes is canonical when it is exactly what @serialiseData@ writes
for a value the ledger's decoder reads back: integers below @2^64@ in magnitude
under their shortest head and larger ones as a tag 2 or 3 over a magnitude of
at least nine bytes with no leading zero; byte strings of up to 64 bytes
definite and longer ones in 64-byte chunks (@5f@, full chunks, a last chunk of
1 to 63 bytes if any, @ff@); the empty list as @80@ and every other list
indefinite; definite maps; constructors as tags 121 to 127, 1280 to 1400, or
102 over @[alternative >= 128, fields]@, the alternative an unsigned integer
below @2^64@.

The reader takes the span one node at a time over a window of it. The open
containers are a stack of frames, top first, each the @Data@ of a
@StreamFrameV1@:

* @ListFrame { started }@, @Constr 0 [Bool]@: an indefinite list;
* @MapFrame { remaining }@, @Constr 1 [Int]@: keys and values still to read;
* @ChunksFrame { seen, leading }@, @Constr 2 [Int, Bool]@: an indefinite byte
  string after @seen@ full chunks, @leading@ for a bignum magnitude whose
  first chunk must not start with a zero byte.

Between transactions only the stack's hash chain is stored ('pstackRoot').

Frames are read by position. A frame this module did not write is not
refused as such: another constructor index or a field of another kind fails
the script, a @Bool@ with an index other than 1 reads as false, and further
fields are not looked at. A caller therefore holds the frames it is given to
a stored root with 'pstackRoot', as the three Aiken callers do: the preimage
of a link is @serialiseData(frame) ‖ root of the rest@, one whole CBOR item
and then the rest, so the frames under a root are the ones that were hashed
into it, and those were written here.
-}
module Midgard.Lib.CanonicalPlutusData (
  emptyStackRoot,
  pstackRoot,
  prunV1,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pcaseInt, pcaseList, pconstr, pconstrOf, pinvert, pnonEmpty, (#&&), (#/=), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- | @empty_stack_root@: the hash chain of no open container.
emptyStackRoot :: ByteString
emptyStackRoot = ""

{- | @max_node_read_bytes@: the most bytes one node reads from its first byte
on, a bignum's @c2 58 40@ and 64 bytes of magnitude.
-}
maxNodeReadBytes :: Integer
maxNodeReadBytes = 67

{- | @stack_root_v1@: the hash chain of the frames, top first, above a tail
root: @blake2b_256(serialiseData(frame) ‖ root of the rest)@, and the tail
root itself under no frame. The frames are hashed as given, whatever they are.
-}
pstackRoot :: Term s (PBuiltinList PData :--> PByteString :--> PByteString)
pstackRoot = phoistAcyclic $ pfix $ \self -> plam $ \frames tailRoot ->
  pcaseList frames tailRoot $ \frame rest ->
    pblake2b_256 # (pserialiseData # frame <> self # rest # tailRoot)

{- | @run_v1@: reads up to @budget@ nodes of the span from @offset@ in
@bytes@, and gives one of three results:

* @canonical@: the span is one canonical item and nothing else;
* @nonCanonical@: it is not;
* @paused offset frames left@: undecided; resume at the offset (in the
  window) with these frames above the tail root. @left@ is the budget not
  spent, so Aiken's @nodes@ is @budget - left@.

@bytes@ is a window of the span, cut at the span's end when @full@; when not,
the span goes on past it and the run pauses before a node that starts within
67 bytes of the window's end. @rootStart@ is the offset of the span's first
byte in the window, negative once the window has moved past it. @frames@ are
the revealed open containers above @tailRoot@; with frames hidden under a
tail root that is not empty the run pauses when the revealed ones are closed.
The caller must already have held @frames@ above @tailRoot@ to the stored root
with 'pstackRoot': without that check forged well-typed frames flip the verdict.

Only the result taken is evaluated. Fails, as the Aiken function does, when a
node is to be read at a negative offset. The whole reader is one shared
function, so a script with two calls pays for it once.
-}
prunV1 ::
  Term s PByteString ->
  Term s PBool ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PInteger ->
  -- | canonical
  Term s r ->
  -- | not canonical
  Term s r ->
  -- | paused: the offset, the frames and the budget left
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PInteger -> Term s r) ->
  Term s r
prunV1 bytes full rootStart offset frames tailRoot budget canonical nonCanonical paused =
  prun # bytes # full # rootStart # offset # frames # tailRoot # budget # pdelay canonical # pdelay nonCanonical # plam paused

-- | What follows a head: the offset after it and its argument.
type Then r = PInteger :--> PInteger :--> r

-- | The reader's loop: the offset, the frames and the budget left.
type Loop r = PInteger :--> PBuiltinList PData :--> PInteger :--> r

listUnstarted, listStarted, chunksOpen, chunksLeading, false :: Term s PData
listUnstarted = pconstant (Constr 0 [Constr 0 []])
listStarted = pconstant (Constr 0 [Constr 1 []])
chunksOpen = pconstant (Constr 2 [I 0, Constr 0 []])
chunksLeading = pconstant (Constr 2 [I 0, Constr 1 []])
false = pconstant (Constr 0 [])

int :: Term s PInteger -> Term s PData
int = pforgetData . pdata

-- | A @Bool@ read by its constructor index.
ptrue :: Term s PData -> Term s PBool
ptrue d = pconstr d $ \index _ -> index #== 1

-- | Major type 2: a byte string's first byte, @40@ to @5f@.
pisBytes :: Term s PInteger -> Term s PBool
pisBytes first = pdiv # first # 32 #== 2

prun ::
  Term
    s
    ( PByteString
        :--> PBool
        :--> PInteger
        :--> PInteger
        :--> PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PDelayed r
        :--> PDelayed r
        :--> Loop r
        :--> r
    )
prun = phoistAcyclic $ plam $ \bytes full rootStart offset frames tailRoot budget canonical refused paused ->
  plet (plengthBS # bytes) $ \limit ->
    plet (pif full limit (limit - pconstant maxNodeReadBytes)) $ \lastStart ->
      plet (pheadAt bytes limit refused) $ \headAt ->
        plet (pitemAt bytes limit refused headAt) $ \item ->
          ( pfix $ \self -> plam $ \o fs left ->
              let next o' fs' = self # o' # fs' # (left - 1)
                  pause = paused # o # fs # left
                  spent = left #<= 0 #|| lastStart #< o
               in pcaseList
                    fs
                    ( pif
                        (tailRoot #== pconstant emptyStackRoot)
                        ( pif
                            (rootStart #< o)
                            -- The root item is complete: nothing may follow it.
                            (pif (full #&& o #== limit) (pforce canonical) (pforce refused))
                            (pif spent pause (item # self # o # fs # left))
                        )
                        -- The open containers are under the revealed frames.
                        pause
                    )
                    $ \frame rest ->
                      pif spent pause $
                        pconstr frame $ \kind fields ->
                          pcaseInt
                            kind
                            [ -- ListFrame: `9f ff` is not canonical.
                              pif
                                (o #< limit)
                                ( plet (ptrue (pnonEmpty fields const)) $ \started ->
                                    pif
                                      (pbyteAt bytes o #== 0xff)
                                      (pif started (next (o + 1) rest) (pforce refused))
                                      (item # self # o # pif started fs (pconsBuiltin # listStarted # rest) # left)
                                )
                                (pforce refused)
                            , -- MapFrame
                              plet (pasInt # pnonEmpty fields const) $ \remaining ->
                                pif
                                  (remaining #== 0)
                                  (next o rest)
                                  (item # self # o # (pconsBuiltin # pconstrOf 1 [int (remaining - 1)] # rest) # left)
                            , -- ChunksFrame: a full chunk, a shorter last chunk with its
                              -- break, or the break after at least two full chunks.
                              pnonEmpty fields $ \seenD afterSeen ->
                                pif
                                  (o #< limit)
                                  ( plet (pbyteAt bytes o) $ \first ->
                                      pif
                                        (first #== 0xff)
                                        (pif (2 #<= pasInt # seenD) (next (o + 1) rest) (pforce refused))
                                        ( pif
                                            (pisBytes first)
                                            ( headAt # o # first # plam (\past len ->
                                                pif
                                                  (len #== 64)
                                                  ( plet (past + 64) $ \end ->
                                                      pif
                                                        (end #<= limit #&& (pinvert (ptrue (pnonEmpty afterSeen const)) #|| pbyteAt bytes past #/= 0))
                                                        (next end (pconsBuiltin # pconstrOf 2 [int (pasInt # seenD + 1), false] # rest))
                                                        (pforce refused)
                                                  )
                                                  ( plet (past + len) $ \end ->
                                                      pif
                                                        (0 #< len #&& len #< 64 #&& 1 #<= pasInt # seenD #&& end #< limit #&& pbyteAt bytes end #== 0xff)
                                                        (next (end + 1) rest)
                                                        (pforce refused)
                                                  ))
                                            )
                                            (pforce refused)
                                        )
                                  )
                                  (pforce refused)
                            ]
          )
            # offset
            # frames
            # budget

{- | @head@ and @wide_head@: a head at an offset whose first byte is given,
in its shortest form only: the offset after it and its argument go to the
continuation. Additional information 28 to 31 is refused, the indefinite
forms with it: their callers look for @5f@ and @9f@ first.
-}
pheadAt :: Term s PByteString -> Term s PInteger -> Term s (PDelayed r) -> Term s (PInteger :--> PInteger :--> Then r :--> r)
pheadAt bytes limit refused = plam $ \o first k ->
  let wide width least =
        plet (o + width) $ \end ->
          pif
            (end #< limit)
            ( plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (o + 1) # width # bytes)) $ \value ->
                pif (least #<= value) (k # (end + 1) # value) (pforce refused)
            )
            (pforce refused)
   in plet (pmod # first # 32) $ \additional ->
        pif (additional #< 24) (k # (o + 1) # additional) $
          pif
            (additional #< 28)
            ( pcaseInt
                (additional - 24)
                [ plet (o + 1) $ \at ->
                    pif
                      (at #< limit)
                      (plet (pbyteAt bytes at) $ \value -> pif (24 #<= value) (k # (o + 2) # value) (pforce refused))
                      (pforce refused)
                , wide 2 0x100
                , wide 4 0x1_0000
                , wide 8 0x1_0000_0000
                ]
            )
            (pforce refused)

{- | @item@, with @list_open@, @generic_constr@ and @magnitude@: one item at
an offset. A leaf is read whole; a container pushes its frame. It is given
the loop and the budget left, and goes on with one node less.
-}
pitemAt ::
  Term s PByteString ->
  Term s PInteger ->
  Term s (PDelayed r) ->
  Term s (PInteger :--> PInteger :--> Then r :--> r) ->
  Term s (Loop r :--> Loop r)
pitemAt bytes limit refused headAt = plam $ \self o fs left ->
  let next o' fs' = self # o' # fs' # (left - 1)
      no = pforce refused
      -- A list, or a constructor's fields: exactly `80` when empty, else `9f`.
      listOpen at =
        pif
          (at #< limit)
          ( plet (pbyteAt bytes at) $ \first ->
              pif (first #== 0x80) (next (at + 1) fs) $
                pif (first #== 0x9f) (next (at + 1) (pconsBuiltin # listUnstarted # fs)) no
          )
          no
      -- After `d8 66`: `82`, an unsigned alternative of at least 128, the fields.
      genericConstr at =
        pif
          (at + 1 #< limit #&& pbyteAt bytes at #== 0x82)
          ( plet (pbyteAt bytes (at + 1)) $ \alternativeHead ->
              pif
                (alternativeHead #< 32)
                (headAt # (at + 1) # alternativeHead # plam (\past alternative -> pif (128 #<= alternative) (listOpen past) no))
                no
          )
          no
      -- A bignum's magnitude: a byte string of 9 to 64 bytes, or a chunked
      -- one, with no leading zero byte.
      magnitude at =
        pif
          (at #< limit)
          ( plet (pbyteAt bytes at) $ \first ->
              pif
                (pisBytes first)
                ( pif (first #== 0x5f) (next (at + 1) (pconsBuiltin # chunksLeading # fs)) $
                    headAt # at # first # plam (\past len ->
                      plet (past + len) $ \end ->
                        pif (9 #<= len #&& len #<= 64 #&& end #<= limit #&& pbyteAt bytes past #/= 0) (next end fs) no)
                )
                no
          )
          no
   in pif
        (o #< limit)
        ( plet (pbyteAt bytes o) $ \first ->
            let integer = headAt # o # first # plam (\past _ -> next past fs)
             in pcaseInt
                  (pdiv # first # 32)
                  [ integer
                  , integer
                  , pif (first #== 0x5f) (next (o + 1) (pconsBuiltin # chunksOpen # fs)) $
                      headAt # o # first # plam (\past len ->
                        plet (past + len) $ \end ->
                          pif (len #<= 64 #&& end #<= limit) (next end fs) no)
                  , no
                  , listOpen o
                  , headAt # o # first # plam (\past entries ->
                      next past (pif (entries #== 0) fs (pconsBuiltin # pconstrOf 1 [int (2 * entries)] # fs)))
                  , headAt # o # first # plam (\past tag ->
                      pif ((121 #<= tag #&& tag #<= 127) #|| (1280 #<= tag #&& tag #<= 1400)) (listOpen past) $
                        pif (tag #== 102) (genericConstr past) $
                          pif (tag #== 2 #|| tag #== 3) (magnitude past) no)
                  , no
                  ]
        )
        no
