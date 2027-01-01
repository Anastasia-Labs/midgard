{- | The resumable summariser of canonical Plutus data of
@onchain/aiken/lib/midgard/data-summary-walk-v1.ak@
(@data_summary_walk_v1@): it reads a span of bytes left to right and gives the
@DataSummaryV1@ that @cek_data_v1.semantic_data_summary_v1@ gives the decoded
value, or refuses a span @serialiseData@ does not write.

The reader is shared with "Midgard.Lib.DataWalk.Serialise", which reads the
same grammar through windows; that module's header lists what the two walks
do differently ('Variant').

Frames, stack entries and summaries are the @Data@ of their Aiken records,
read by position:

* @Root@ @Constr 0 []@, @ListItems@ @Constr 1 []@, @ConstrFields@
  @Constr 2 [constructor]@, @LargeConstrFields@
  @Constr 3 [index root, index CBOR length, index memory]@, @MapEntries@
  @Constr 4 [remaining]@, @Folding@ @Constr 5 [open frame, folded sequence]@;
* an entry is @Item@ @Constr 0 [summary]@ or @Parent@ @Constr 1 [frame]@.

Node hashes are those of "Midgard.Lib.CekData", in its checked forms, where
the Aiken walk encodes a preimage with @serialiseData@. The two agree on every
state a walk writes: its roots are hashes, its lengths and memories those of
bytes it read, its small constructors at most 127. On a frame or an entry no
walk writes (a root that is not 32 bytes, a length or memory outside 64 bits,
a count outside 32, a @ConstrFields@ over 127 or below 0) the port fails where
the Aiken walk hashes the value as given. A frame of another constructor is
read as one that holds items; a field of another kind fails. Switching to the
unchecked forms (about 4-5% of the CPU on values that are mostly containers)
needs a recorded fact that every frame, entry and frontier these walks read
was written by a walk step; its one untraced premise is that only the
thread's own steps write the state datum under its token. It is left to the
first @transition_trace@ or @validation_trace@ family lane.
-}
module Midgard.Lib.DataWalk.Summary (
  -- * The walk
  rootFrame,
  emptyStackRoot,
  pchain,
  pcborHeadAt,
  presume,

  -- * The reader, for "Midgard.Lib.DataWalk.Serialise"
  Adv,
  Env (..),
  Variant (..),
  pwalk,
  pbyteAtOr,
  pbytesNode,
  pallOnes,
  magnitudeMemory,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.CanonicalPlutusData (emptyStackRoot, pstackRoot)
import Midgard.Lib.CekData (
  dataNodeDomain,
  emptyDataListRoot,
  emptyDataPairRoot,
  pboundedBlobRoot,
  pemptyDataListSummary,
  plargeConstrDataSummaryFromCbor,
  plistDataSummary,
  pmapDataSummary,
  pprependDataListSummary,
  pprependDataPairSummary,
  psmallConstrDataSummary,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pguard, pnonEmpty, (#&&), (#/=), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (pbytesMemory, pcborUint, pdataNode, phashBlobChunk, pintegerNode)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))
import PlutusTx.Builtins qualified as Builtins

-- Constants ---------------------------------------------------------------------

-- | The @Root@ frame, with which @start(offset)@ begins a walk over 'emptyStackRoot'.
rootFrame :: Term s PData
rootFrame = pconstant (Constr 0 [])

listItems, foldingNoEntries :: Term s PData
listItems = pconstant (Constr 1 [])
foldingNoEntries = pconstant (Constr 5 [Constr 4 [I 0], Constr 0 [B emptyDataPairRoot, I 0, I 0, I 0]])

{- | The summaries of @List []@ and @Map []@: a sequence node (@85 03@ or
@85 02@) of no items under the empty root, one byte of CBOR, four of memory.
-}
emptyListSummary, emptyMapSummary :: Term s PData
emptyListSummary = pconstant (emptySequence "\x85\x03" emptyDataListRoot)
emptyMapSummary = pconstant (emptySequence "\x85\x02" emptyDataPairRoot)

emptySequence :: ByteString -> ByteString -> Data
emptySequence header root =
  Constr 0 [B (blake (dataNodeDomain <> header <> "\x00\x58\x20" <> root <> "\x01\x04")), I 1, I 4]
  where
    blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

maxUint64 :: Integer
maxUint64 = 18_446_744_073_709_551_615

-- Entries -----------------------------------------------------------------------

{- | @chain(entries, base)@: the hash chain of the entries, top first, above
@base@: @blake2b_256(serialiseData(entry) ‖ chain of the rest)@, and @base@
under none. The entries are hashed as given, whatever they are. It is the
chain of "Midgard.Lib.CanonicalPlutusData" and of both walks.
-}
pchain :: Term s (PBuiltinList PData :--> PByteString :--> PByteString)
pchain = pstackRoot

itemEntry, parentEntry :: Term s PData -> Term s PData
itemEntry summary = pconstrOf 0 [summary]
parentEntry frame = pconstrOf 1 [frame]

push :: Term s PData -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
push entry stack = pconsBuiltin # entry # stack

-- Bytes -------------------------------------------------------------------------

-- | @byte_at(bytes, at, end)@: the byte at an offset below @end@, else -1.
pbyteAtOr :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger
pbyteAtOr bytes end at = pif (at #< end) (pbyteAt bytes at) (-1)

{- | @head@ given the byte at @at@ (-1 at or past @end@): a head in its
shortest form gives its major type, its argument (-1 for an indefinite one)
and the offset after it; any other gives @none@.

A reader beside @pheadAt@ of "Midgard.Lib.CanonicalPlutusData", which gives
no major type and refuses the indefinite forms; a fold follows.
-}
pcborHeadOf :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PDelayed r :--> (PInteger :--> PInteger :--> PInteger :--> r) :--> r)
pcborHeadOf = phoistAcyclic $ plam $ \bytes end at first none some ->
  pif (first #< 0) (pforce none) $
    plet (pdiv # first # 32) $ \major ->
      plet (pmod # first # 32) $ \info ->
        pif (info #< 24) (some # major # info # (at + 1)) $
          pif
            (info #<= 27)
            ( plet (info - 24) $ \width ->
                plet (pcaseInt width [1, 2, 4, 8]) $ \size ->
                  plet (at + 1 + size) $ \next ->
                    pif
                      (next #<= end)
                      ( plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (at + 1) # size # bytes)) $ \value ->
                          -- At least 24 and more than half of its width.
                          pif (pcaseInt width [24, 256, 65536, 4_294_967_296] #<= value) (some # major # value # next) (pforce none)
                      )
                      (pforce none)
            )
            (pif (info #== 31) (some # major # (-1) # (at + 1)) (pforce none))

{- | @head(bytes, at, end)@: the minimal CBOR head at an offset. @none@ when
the offset is at or past @end@, the head runs past it, its argument is not in
the shortest form, or its additional information is 28 to 30. Fails, as the
Aiken function does, at a negative offset and at one past the bytes themselves
when @end@ is past them.
-}
pcborHeadAt ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s r ->
  -- | the major type, the argument and the offset after the head
  (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pcborHeadAt bytes at end none some =
  pcborHeadOf # bytes # end # at # pbyteAtOr bytes end at # pdelay none # plam some

{- | Whether every byte is @ff@ (true of no bytes): the first is, and each
equals the one before it.
-}
pallOnes :: Term s (PByteString :--> PBool)
pallOnes = phoistAcyclic $ plam $ \b ->
  plet (plengthBS # b - 1) $ \most ->
    most #< 0 #|| (pbyteAt b 0 #== 255 #&& psliceBS # 0 # most # b #== psliceBS # 1 # most # b)

-- Nodes -------------------------------------------------------------------------

{- | A @BytesData@ summary with its CBOR length given, where @pbytesSummary@
of "Midgard.Lib.ScriptDecode.Summary" computes the canonical one. The lengths
fail outside 64 bits; the root is not checked.

Twin of @pbytesSummary@ of "Midgard.Lib.ScriptDecode.Summary"; a fold follows.
-}
pbytesNode :: Term s (PByteString :--> PInteger :--> PInteger :--> PData)
pbytesNode = phoistAcyclic $ plam $ \root len cborLength ->
  plet (4 + pbytesMemory # len) $ \memory ->
    pdataNode
      (pconstant "\x85\x05\x58\x20" <> root <> pcborUint # len <> pcborUint # cborLength <> pcborUint # memory)
      cborLength
      memory

{- | @magnitude_memory@: @4 +@ the words of a tag 2 or 3 integer whose
magnitude has @len@ bytes and no leading zero. Tag 3 holds one more than its
magnitude, which needs a further word only when every byte is @ff@ and they
fill their words. @allOnes@ is evaluated only for tag 3.
-}
magnitudeMemory :: Term s PInteger -> Term s PInteger -> Term s PBool -> Term s PInteger
magnitudeMemory tag len allOnes =
  4 + pdiv # (len + 7) # 8 + pif (tag #== 3 #&& allOnes #&& pmod # len # 8 #== 0) 1 0

{- | @finish(open, folded)@: the summary of a closed container over its
folded items. Fails for a frame that holds no items (@Root@, @Folding@, a
leaf).
-}
pfinish :: Term s (PData :--> PData :--> PData)
pfinish = phoistAcyclic $ plam $ \open folded ->
  pconstr open $ \kind fs ->
    pcaseInt
      kind
      [ perror
      , plistDataSummary # folded
      , psmallConstrDataSummary # (pasInt # pnonEmpty fs const) # folded
      , pats [0, 1, 2] fs $ \case
          [root, len, memory] -> plargeConstrDataSummaryFromCbor # (pasByteStr # root) # (pasInt # len) # (pasInt # memory) # folded
          _ -> perror
      , pmapDataSummary # folded
      ]

-- The reader --------------------------------------------------------------------

-- | Where a step leaves the walk: the offset, the frame and the stack.
type Adv r = PInteger :--> PData :--> PBuiltinList PData :--> r

-- | What a step reads from and ends in.
data Env s r = Env
  { bytes :: Term s PByteString
  , end :: Term s PInteger
  , complete :: Term s (Adv r :--> PData :--> Adv r)
  -- ^ @complete@: hands a completed item's summary, ending at an offset, to
  -- a frame over a stack; the first argument is where an unfinished walk goes on.
  , refused :: Term s r
  }

{- | What the two walks do differently. @reader@ is given the environment and
binds what it shares, then gives:

* how an indefinite byte string is read: where the walk goes on, the tag (0
  for a byte string, 2 or 3 for a magnitude), the offset of the item, the
  offset after @5f@, the frame and the stack;
* the step of a @Leaf@ frame, if the walk has one: where the walk goes on,
  the offset, the frame's fields and the stack.
-}
data Variant = Variant
  { mapFits :: Bool
  -- ^ Whether a map's entries must fit the bytes left, one byte each.
  , reader ::
      forall s r.
      Env s r ->
      ( (Term s (Adv r) -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s (PBuiltinList PData) -> Term s r) ->
        Maybe (Term s (Adv r) -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s r) ->
        Term s r
      ) ->
      Term s r
  }

{- | @run(bytes, at, frame, stack, end, steps)@ of either walk: up to @steps@
steps from an offset, a frame and a stack (top first), ending in one of

* @advanced offset frame stack@: the steps are spent (at once and unchanged
  for 0 steps; a negative count never runs out);
* @finished summary@: the value is summarised and ends at @end@;
* @refused@: the bytes are not canonical, or a step needs bytes past @end@.

The frame and the stack are evaluated before a result is given, whichever is
read. Fails when a fold finds the stack empty, or a @Parent@ under a map's
last value: the caller restored too little.
-}
pwalk :: Variant -> Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PData :--> PBuiltinList PData :--> Adv r :--> (PData :--> r) :--> PDelayed r :--> r)
pwalk (Variant mapFits reader) = plam $ \bytes end steps offset frame0 stack0 advanced finished refused ->
  let no = pforce refused
      byteAt = pbyteAtOr bytes end
      headAt at first some = pcborHeadOf # bytes # end # at # first # refused # plam some
   in plet
        ( plam $ \next summary after frame stack ->
            pconstr frame $ \kind fs ->
              pif (kind #== 0) (pif (after #== end) (finished # summary) no) $
                plet (push (itemEntry summary) stack) $ \pushed ->
                  pif
                    (kind #== 4)
                    ( plet (pasInt # pnonEmpty fs const) $ \remaining ->
                        next # after # pif (remaining #== 1) foldingNoEntries (pconstrOf 4 [pI (remaining - 1)]) # pushed
                    )
                    (next # after # frame # pushed)
        )
        $ \complete ->
          reader Env {bytes, end, complete, refused = no} $ \indefinite leafStep ->
            plet
              -- @fields@: a constructor's field list, which @opened@ will read.
              ( plam $ \next at opened frame stack ->
                  plet (byteAt at) $ \first ->
                    pif (first #== 0x80) (complete # next # (pfinish # opened # pemptyDataListSummary) # (at + 1) # frame # stack) $
                      pif (first #== 0x9f) (next # (at + 1) # opened # push (parentEntry frame) stack) no
              )
              $ \fields ->
                let
                  -- A definite byte string of at most 64 bytes after its head.
                  definite at len k = pif (len #<= 64 #&& at + len #<= end) (k (psliceBS # at # len # bytes) (at + len)) no
                  integerLeaf at after memory = pintegerNode # (phashBlobChunk # (psliceBS # at # (after - at) # bytes)) # (after - at) # memory
                  fold next at fs stack =
                    pnonEmpty fs $ \open afterOpen ->
                      plet (pnonEmpty afterOpen const) $ \folded ->
                        -- An empty stack: the caller restored too little.
                        pnonEmpty stack $ \entry rest ->
                          pconstr entry $ \entryKind entryFields ->
                            plet (pnonEmpty entryFields const) $ \held ->
                              pif
                                (entryKind #== 0)
                                ( pif
                                    (pconstr open (\kind _ -> kind #== 4))
                                    -- A map pushes its keys and values in pairs.
                                    ( pnonEmpty rest $ \keyEntry below ->
                                        pconstr keyEntry $ \keyKind keyFields ->
                                          pguard (keyKind #== 0) $
                                            next # at # pconstrOf 5 [open, pprependDataPairSummary # pnonEmpty keyFields const # held # folded] # below
                                    )
                                    (next # at # pconstrOf 5 [open, pprependDataListSummary # held # folded] # rest)
                                )
                                -- The suspended parent: `9f ff` is not canonical.
                                ( pif
                                    (pasInt # pat 1 (pconstrFields folded) #== 0)
                                    no
                                    (complete # next # (pfinish # open # folded) # at # held # rest)
                                )
                  tagged next at after tag frame stack =
                    pif
                      ((121 #<= tag #&& tag #<= 127) #|| (1280 #<= tag #&& tag #<= 1400))
                      (fields # next # after # pconstrOf 2 [pI (pif (tag #<= 127) (tag - 121) (tag - 1273))] # frame # stack)
                      $ pif
                        (tag #== 102)
                        ( pif
                            (byteAt after #== 0x82)
                            ( plet (after + 1) $ \indexAt ->
                                headAt indexAt (byteAt indexAt) $ \major index past ->
                                  pif
                                    (major #== 0 #&& 128 #<= index)
                                    ( plet (past - indexAt) $ \indexLength ->
                                        -- An index below 2^64 is one word.
                                        fields
                                          # next
                                          # past
                                          # pconstrOf 3 [pB (phashBlobChunk # (psliceBS # indexAt # indexLength # bytes)), pI indexLength, pconstant (I 5)]
                                          # frame
                                          # stack
                                    )
                                    no
                            )
                            no
                        )
                      $ pif
                        (tag #== 2 #|| tag #== 3)
                        ( headAt after (byteAt after) $ \major len past ->
                            pif
                              (major #== 2)
                              ( pif (len #< 0) (indefinite next tag at past frame stack) $
                                  definite past len $ \magnitude finish ->
                                    plet (plengthBS # magnitude) $ \size ->
                                      pif
                                        (9 #<= size #&& pbyteAt magnitude 0 #/= 0)
                                        (complete # next # integerLeaf at finish (magnitudeMemory tag size (pallOnes # magnitude)) # finish # frame # stack)
                                        no
                              )
                              no
                        )
                        no
                  item next at kind frame stack =
                    plet (byteAt at) $ \first ->
                      pif (first #== 0xff) (pif (1 #<= kind #&& kind #<= 3) (next # (at + 1) # pconstrOf 5 [frame, pemptyDataListSummary] # stack) no) $
                        pif (first #== 0x9f) (next # (at + 1) # listItems # push (parentEntry frame) stack) $
                          pif (first #== 0x80) (complete # next # emptyListSummary # (at + 1) # frame # stack) $
                            headAt at first $ \major value after ->
                              let integer =
                                    pif (value #< 0) no $
                                      complete # next # integerLeaf at after (pif (major #== 1 #&& value #== pconstant maxUint64) 6 5) # after # frame # stack
                               in pcaseInt
                                    major
                                    [ integer
                                    , integer
                                    , pif (value #< 0) (indefinite next 0 at after frame stack) $
                                        definite after value $ \content finish ->
                                          complete # next # (pbytesNode # (phashBlobChunk # content) # (plengthBS # content) # (finish - at)) # finish # frame # stack
                                    , no
                                    , no
                                    , pif (value #== 0) (complete # next # emptyMapSummary # after # frame # stack) $
                                        pif
                                          (if mapFits then 0 #< value #&& 2 * value #<= end - after else 0 #< value)
                                          (next # after # pconstrOf 4 [pI (2 * value)] # push (parentEntry frame) stack)
                                          no
                                    , tagged next at after value frame stack
                                    , no
                                    ]
                 in
                  ( pfix $ \self -> plam $ \left at frame stack ->
                      pif (left #== 0) (advanced # at # frame # stack) $
                        plet (self # (left - 1)) $ \next ->
                          pconstr frame $ \kind fs ->
                            pif (kind #== 5) (fold next at fs stack) $
                              case leafStep of
                                Just leaf -> pif (kind #== 6) (leaf next at fs stack) (item next at kind frame stack)
                                Nothing -> item next at kind frame stack
                  )
                    # steps
                    # offset
                    # frame0
                    # stack0

{- | The summary walk reads an indefinite byte string whole: @chunks@ and
@last_chunk@, full chunks of 64 bytes under @58 40@, then a last one of 1 to
64 and the break, more than 64 bytes in all. The content, or an integer's
CBOR, of over 16,384 bytes fails (@bounded_blob_root_v1@), a magnitude with a
leading zero byte being refused first.
-}
whole :: Variant
whole =
  Variant
    { mapFits = True
    , reader = \env k ->
        plet
          ( plam $ \next tag at start frame stack ->
              plet
                ( plam $ \content after ->
                    plet (plengthBS # content) $ \size ->
                      pif (size #<= 64) env.refused $
                        pif
                          (tag #== 0)
                          (env.complete # next # (pbytesNode # (pboundedBlobRoot # content) # size # (after - at)) # after # frame # stack)
                          ( pif (pbyteAt content 0 #== 0) env.refused $
                              plet (after - at) $ \cborLength ->
                                env.complete
                                  # next
                                  # (pintegerNode # (pboundedBlobRoot # (psliceBS # at # cborLength # env.bytes)) # cborLength # magnitudeMemory tag size (pallOnes # content))
                                  # after
                                  # frame
                                  # stack
                          )
                )
                $ \done ->
                  ( pfix $ \self -> plam $ \o content ->
                      pif
                        (o + 66 #< env.end #&& psliceBS # o # 2 # env.bytes #== pconstant "\x58\x40")
                        ( plet (content <> psliceBS # (o + 2) # 64 # env.bytes) $ \joined ->
                            plet (o + 66) $ \after ->
                              pif (pbyteAt env.bytes after #== 0xff) (done # joined # (after + 1)) (self # after # joined)
                        )
                        ( pcborHeadAt env.bytes o env.end env.refused $ \major len past ->
                            plet (past + len) $ \after ->
                              pif
                                (major #== 2 #&& 1 #<= len #&& len #<= 64 #&& pbyteAtOr env.bytes env.end after #== 0xff)
                                (done # (content <> psliceBS # past # len # env.bytes) # (after + 1))
                                env.refused
                        )
                  )
                    # start
                    # pconstant ""
          )
          $ \chunked -> k (\next tag at start frame stack -> chunked # next # tag # at # start # frame # stack) Nothing
    }

pwalkWhole :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PData :--> PBuiltinList PData :--> Adv r :--> (PData :--> r) :--> PDelayed r :--> r)
pwalkWhole = phoistAcyclic (pwalk whole)

{- | @resume(walk, bytes, end, restore, base, steps)@: advances a walk over
@bytes[offset, end)@ by up to @steps@ steps and gives one of

* @walking offset frame stackRoot@: the checkpoint to store (@Walking@);
* @summarised summary@: the span is one canonical item (@Summarised@);
* @unreadable@: it is not (@Unreadable@).

@offset@, @frame@ and @stackRoot@ are the fields of the stored @Walk@, or the
offset of the span, 'rootFrame' and 'emptyStackRoot' to start one.

The caller must have taken those three from the checkpoint its own state
commits (or be starting the walk), and @bytes@ from the hash that state
commits, with @end@ within them. @restore@ (top first) and @base@ are a
witness: they are held here to @stackRoot@ and the script fails when they do
not chain to it, as when a fold needs an entry under them. A frame no walk
wrote, under a checkpoint the caller did not check, fails or is read by
position as the module's note says.

No steps (@steps@ 0) gives the same checkpoint back and reads nothing; every
other step reads at least a byte or pops an entry, or the walk ends. Only the
result taken is evaluated, after the frame and the stack root.
-}
presume ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PInteger ->
  -- | walking: the offset, the frame and the stack root
  (Term s PInteger -> Term s PData -> Term s PByteString -> Term s r) ->
  -- | summarised
  (Term s PData -> Term s r) ->
  -- | unreadable
  Term s r ->
  Term s r
presume bytes end offset frame stackRoot restore base steps walking summarised unreadable =
  plet base $ \under ->
    plet restore $ \entries ->
      pguard (pchain # entries # under #== stackRoot) $
        pwalkWhole
          # bytes
          # end
          # steps
          # offset
          # frame
          # entries
          # plam (\at next stack -> plet (pchain # stack # under) $ \root -> walking at next root)
          # plam summarised
          # pdelay unreadable
