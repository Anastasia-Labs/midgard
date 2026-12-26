{- | The reader of a Data constant's CBOR inside a script's Flat bytes
(@lib/midgard/script-decode-v1.ak@, "Data constants": @open_chunk@,
@take_byte@, @take_uint@, @head_from@, @read_head@, @take_slice@, and the
chunk walk of @skim_from@ and @trail_from@).

The CBOR is read in place from the Flat byte string that holds it: a read
position is a byte @p@ of the Flat bytes and the bytes @left@ in the current
Flat chunk (0 when a chunk's length byte comes next), so a head or a slice
can straddle two chunks. Heads may be non-minimal; additional information 28
to 30 is invalid and 31 gives the argument -1.

Every read ends in one of two continuations: @ok@ with what it read and the
position after it, or @stop # class # bit@: @class 16@ at the bit after a
zero chunk byte (the CBOR ran past the end of the byte string), @class 3@ at
a chunk that runs past the Flat bytes or a missing one, and class 0 for an
invalid head (the caller skims). These are Aiken's @GotEnd@,
@GotTruncated@ and @GotInvalid@ as @data_stop@ turns them into refusals.
-}
module Midgard.Lib.ScriptDecode.DataCbor (
  maxDataBytesChunk,
  skimChunksPerTick,
  classInvalidData,
  PStop,
  PHeadOk,
  ptakeByte,
  pheadFrom,
  preadHead,
  ptakeSlice,
  pchunksEnd,
) where

import Midgard.Lib.ScriptDecode.Exec (classFlatTruncated, pindexByte, ppow2)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude

-- | @max_data_bytes_chunk@: the most bytes of a definite byte string or of one chunk.
maxDataBytesChunk :: Integer
maxDataBytesChunk = 64

-- | @skim_chunks_per_tick@.
skimChunksPerTick :: Integer
skimChunksPerTick = 32

-- | @class_invalid_data@. Owed to "Midgard.Lib.ScriptDecode.Exec", which exports the other classes.
classInvalidData :: Integer
classInvalidData = 16

-- | A read that stops: the refusal class (0 for invalid CBOR) and its bit.
type PStop = PInteger :--> PInteger :--> PData

-- | A head read: major type, additional information, argument, then the position after it.
type PHeadOk = PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PData

truncatedAt, endAt :: Term s PStop -> Term s PInteger -> Term s PData
truncatedAt stop p = stop # pconstant classFlatTruncated # (8 * p)
endAt stop p = stop # pconstant classInvalidData # (8 * p + 8)

{- | @open_chunk@: the current chunk when bytes are left in it, else the next
one, whose length byte is at @p@: @ok # position # left@.
-}
openChunk :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s PData) -> Term s PStop -> Term s PData
openChunk window len p left ok stop =
  pif (0 #< left) (ok p left) $
    pif (len #<= p) (truncatedAt stop p) $
      plet (pindexByte # window # p) $ \n ->
        pif (n #== 0) (endAt stop p) $
          pif (len #< p + 1 + n) (truncatedAt stop p) (ok (p + 1) n)

-- | @take_byte@: @ok # byte # position # left@.
ptakeByte :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> (PInteger :--> PInteger :--> PInteger :--> PData) :--> PStop :--> PData)
ptakeByte = phoistAcyclic $ plam $ \window len p left ok stop ->
  openChunk window len p left (\q l -> ok # (pindexByte # window # q) # (q + 1) # (l - 1)) stop

{- | @take_uint@ from 0: @width@ bytes big-endian, a byte at a time, as they
may straddle chunks.
-}
ptakeUint :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> (PInteger :--> PInteger :--> PInteger :--> PData) :--> PStop :--> PData)
ptakeUint = phoistAcyclic $ plam $ \window len width p0 left0 ok stop ->
  ( pfix $ \self -> plam $ \w acc p left ->
      pif (w #== 0) (ok # acc # p # left) $
        ptakeByte # window # len # p # left # plam (\b q l -> self # (w - 1) # (acc * 256 + b) # q # l) # stop
  )
    # width
    # 0
    # p0
    # left0

-- | @head_from@: the head whose initial byte was read, the argument -1 for additional information 31.
pheadFrom :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PHeadOk :--> PStop :--> PData)
pheadFrom = phoistAcyclic $ plam $ \window len initial p left ok stop ->
  plet (pdiv # initial # 32) $ \major ->
    plet (initial - 32 * major) $ \additional ->
      pif (additional #< 24) (ok # major # additional # additional # p # left) $
        pif (additional #== 31) (ok # major # additional # (-1) # p # left) $
          pif (27 #< additional) (stop # 0 # 0) $
            plet (ppow2 # (additional - 24)) $ \width ->
              -- An argument inside the current chunk is read in one go.
              pif
                (width #<= left)
                ( ok
                    # major
                    # additional
                    # pif (width #== 1) (pindexByte # window # p) (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # p # width # window))
                    # (p + width)
                    # (left - width)
                )
                (ptakeUint # window # len # width # p # left # plam (\v q l -> ok # major # additional # v # q # l) # stop)

-- | @read_head@.
preadHead :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PHeadOk :--> PStop :--> PData)
preadHead = phoistAcyclic $ plam $ \window len p left ok stop ->
  ptakeByte # window # len # p # left # plam (\initial q l -> pheadFrom # window # len # initial # q # l # ok # stop) # stop

-- | @take_slice@: up to @remaining@ bytes of the current chunk, @ok # bytes # position # left@.
ptakeSlice :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> (PByteString :--> PInteger :--> PInteger :--> PData) :--> PStop :--> PData)
ptakeSlice = phoistAcyclic $ plam $ \window len p left remaining ok stop ->
  openChunk window len p left (\q l -> plet (pif (remaining #< l) remaining l) $ \n -> ok # (psliceBS # q # n # window) # (q + n) # (l - n)) stop

{- | The chunk walk of @skim_from@ and @trail_from@: from the chunk head at
@p@, up to @budget@ chunks are stepped over. @atEnd # p@ at a zero byte at
@p@, @paused # p@ when the budget is spent first, and @stop@ with class 3
at a chunk that runs past the Flat bytes or a missing one.
-}
pchunksEnd :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> (PInteger :--> PData) :--> (PInteger :--> PData) :--> PStop :--> PData)
pchunksEnd = phoistAcyclic $ plam $ \window len p0 budget0 atEnd paused stop ->
  ( pfix $ \self -> plam $ \p budget ->
      pif (budget #== 0) (paused # p) $
        pif (len #<= p) (truncatedAt stop p) $
          plet (pindexByte # window # p) $ \n ->
            pif (n #== 0) (atEnd # p) $
              pif (len #< p + 1 + n) (truncatedAt stop p) (self # (p + 1 + n) # (budget - 1))
  )
    # p0
    # budget0
