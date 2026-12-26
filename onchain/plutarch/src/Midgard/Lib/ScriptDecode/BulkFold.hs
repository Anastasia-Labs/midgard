{- | The FOLD decoders of @lib/midgard/script-decode-bulk-v1.ak@
(@fold_decoder_v1@, @fold_node@, @fold_kind@, @fold_list@, @fold_items_from@,
@fold_run_v1@, @fold_loop@, @scanned_string@ with @scanned_chunks@): re-decoding
a run of list elements that a scan already accepted, to prepend their summaries
into the list's sequence without metering or re-checking what the scan checked.

Each shape compiles once into its decoder closure before a run folds over its
elements, and a fixed-leaf element type (@PFixedS@: unit, pairs of units)
folds the whole run in a single tail-recursive hash loop with a precomputed
node prefix and no bit reads. A nested list of fixed leaves scans its cons
bits and hashes directly as in "Midgard.Lib.ScriptDecode.BulkOnce".
-}
module Midgard.Lib.ScriptDecode.BulkFold (
  PSeqK,
  PRunFolder,
  pnoRunFolder,
  pcompileFoldRun,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.ScriptDecode.Bulk (preadBit)
import Midgard.Lib.ScriptDecode.BulkOnce (pfillerEnd, pvalueOnce, pzigzag)
import Midgard.Lib.ScriptDecode.BulkSummary (
  PSumShape (..),
  emptyBytesEntry,
  listNodeHead,
  pbytesEntry,
  pintegerEntry,
  plastRoot,
  plistEntry,
  ppairEntry,
  pprependRoot,
  pshapeS,
 )
import Midgard.Lib.ScriptDecode.Exec (pI, paligned, pindexByte)
import Midgard.Lib.ScriptDecode.Summary (pintegerMemory)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | Continuation receiving @(root, length, payloadCborLength, dataMemory)@.
type PSeqK = PByteString :--> PInteger :--> PInteger :--> PInteger :--> PData

{- | A compiled run folder for one element type: takes @(startBit, count,
root, length, payload, dataMemory, k)@ and prepends the @count@ elements
starting at the cons bit @startBit@ onto that sequence, last element first.
-}
type PRunFolder = PInteger :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PSeqK :--> PData

-- | Continuation receiving @(after, entry, cborLength, dataMemory)@.
type PFoldOk = PInteger :--> PByteString :--> PInteger :--> PInteger :--> PData

-- | An unmetered fold decoder: @(origin, position, ok)@.
type PFoldDec = PInteger :--> PInteger :--> PFoldOk :--> PData

bytes :: [Integer] -> ByteString
bytes = BS.pack . fmap fromInteger

-- | Placeholder carried when no run folder has been compiled yet.
pnoRunFolder :: Term s PRunFolder
pnoRunFolder = phoistAcyclic $ plam $ \_ _ _ _ _ _ _ -> perror

-- | @fold_decoder_v1@ combined with @fold_run_v1@ for one element type.
pcompileFoldRun :: Term s (PByteString :--> PInteger :--> PData :--> PRunFolder)
pcompileFoldRun = phoistAcyclic $ plam $ \window flatBits element ->
  plet (pshapeS # element) $ \shape ->
    -- Bind the default branch once: `PSumShape` has ten constructors.
    plet (pdelay (pfoldRunLoop # (pcompileFold # window # flatBits # shape))) $ \general ->
      pmatch shape $ \case
        -- Every element of a fixed-leaf run has the same entry and sizes, so
        -- prepending `count` copies in reverse order is a tail-recursive loop.
        PFixedS e c d _ ->
          plet (pconstant listNodeHead <> e <> pconstant (bytes [0x58, 0x20])) $ \prefix ->
            plam $ \_ count root0 len0 payload0 d0 k ->
              ( pfix $ \go -> plam $ \i root len payload dataSum ->
                  pif
                    (i #== 0)
                    (k # root # len # payload # dataSum)
                    ( plet (len + 1) $ \len' ->
                        plet (payload + c) $ \payload' ->
                          plet (dataSum + d) $ \dataSum' ->
                            go
                              # (i - 1)
                              # (pblake2b_256 # (prefix <> root <> pserialiseData # pI len' <> pserialiseData # pI payload' <> pserialiseData # pI dataSum'))
                              # len'
                              # payload'
                              # dataSum'
                    )
              )
                # count
                # root0
                # len0
                # payload0
                # d0
        -- A one-bit fixed-leaf choice (Bool, Pair Unit Bool, Pair Bool Unit)
        -- has stride 2 bits per element (cons bit + payload bit), so folding
        -- backwards from the last element runs tail-recursively with no stack.
        PBitS zero one ->
          pmatch zero $ \case
            PFixedS e0 c0 d0 _ ->
              pmatch one $ \case
                PFixedS e1 c1 d1 _ ->
                  plet (flatBits + 7) $ \top ->
                    plet (pconstant listNodeHead <> e0 <> pconstant (bytes [0x58, 0x20])) $ \pre0 ->
                      plet (pconstant listNodeHead <> e1 <> pconstant (bytes [0x58, 0x20])) $ \pre1 ->
                        plam $ \start count root0 len0 payload0 data0 k ->
                          ( pfix $ \go -> plam $ \pos i root len payload dataSum ->
                              pif
                                (i #== 0)
                                (k # root # len # payload # dataSum)
                                ( plet (preadBit # window # (top - pos)) $ \b ->
                                    plet (len + 1) $ \len' ->
                                      plet (payload + pif b c1 c0) $ \payload' ->
                                        plet (dataSum + pif b d1 d0) $ \dataSum' ->
                                          go
                                            # (pos - 2)
                                            # (i - 1)
                                            # (pblake2b_256 # (pif b pre1 pre0 <> root <> pserialiseData # pI len' <> pserialiseData # pI payload' <> pserialiseData # pI dataSum'))
                                            # len'
                                            # payload'
                                            # dataSum'
                                )
                          )
                            # (start + 2 * count - 1)
                            # count
                            # root0
                            # len0
                            # payload0
                            # data0
                _ -> pforce general
            _ -> pforce general
        _ -> pforce general

-- | @fold_run_v1@ / @fold_loop@ over a compiled element decoder.
pfoldRunLoop :: Term s (PFoldDec :--> PRunFolder)
pfoldRunLoop = phoistAcyclic $ plam $ \elemDec ->
  pfix $ \self -> plam $ \pos count root0 len0 payload0 d0 k ->
    pif (count #== 0) (k # root0 # len0 # payload0 # d0) $
      plet (pos + 1) $ \start ->
        elemDec # start # start #$ plam $ \after headE cbor d ->
          self # after # (count - 1) # root0 # len0 # payload0 # d0 #$ plam $ \root len payload dataSum ->
            plet (len + 1) $ \len' ->
              plet (payload + cbor) $ \payload' ->
                plet (dataSum + d) $ \dataSum' ->
                  k # (pblake2b_256 # (pconstant listNodeHead <> headE <> pconstant (bytes [0x58, 0x20]) <> root <> pserialiseData # pI len' <> pserialiseData # pI payload' <> pserialiseData # pI dataSum')) # len' # payload' # dataSum'

-- | @fold_node@ and @fold_kind@ over a summarised shape.
pcompileFold :: Term s (PByteString :--> PInteger :--> PSumShape :--> PFoldDec)
pcompileFold = phoistAcyclic $ plam $ \window flatBits ->
  plet (flatBits + 7) $ \top ->
    plet (pdiv # flatBits # 8) $ \flatLength ->
      plet (plam $ \_ _ _ -> perror) $ \stopped ->
        -- Both bytes and UTF-8 strings use `scanned_string`, whose only
        -- difference between them is constant memory, which folds ignore.
        plet (plam $ \origin _ ok -> pscannedBytes # window # flatLength # origin # ok) $ \bytesDec ->
          let bit p = preadBit # window # (top - p)
           in pfix $ \compile -> plam $ \shape ->
                pmatch shape $ \case
                  PFixedS e c d _ -> plam $ \_ pos ok -> ok # pos # e # c # d
                  -- `unmetered_bit`: reads only bits the scan already checked.
                  PBitS zero one ->
                    plet (compile # zero) $ \z ->
                      plet (compile # one) $ \o ->
                        plam $ \origin pos ok -> pif (bit pos) o z # origin # (pos + 1) # ok
                  PIntegerS -> plam $ \origin _ ok -> pintegerFold # window # flatBits # origin # ok
                  PBytesS -> bytesDec
                  PStringS -> bytesDec
                  PValueS ->
                    plam $ \origin _ ok ->
                      pvalueOnce False
                        # window
                        # flatBits
                        # origin
                        # pconstant 1_000_000_000
                        # plam (\after e c d _ _ -> ok # after # e # c # d)
                        # plam (\_ -> perror)
                  -- `fold_list` with `fold_items_from`.
                  PListS element _ ->
                    plet
                      ( pdelay $
                          plet (compile # element) $ \elemDec ->
                            plam $ \origin _ ok ->
                              ( pfix $ \items -> plam $ \p k ->
                                  plet (p + 1) $ \start ->
                                    elemDec # start # start #$ plam $ \middle h c d ->
                                      pif
                                        (bit middle)
                                        ( items # middle #$ plam $ \after root len payload dataSum ->
                                            plet (len + 1) $ \len' ->
                                              plet (payload + c) $ \payload' ->
                                                plet (dataSum + d) $ \dataSum' ->
                                                  k # after # (pprependRoot # h # root # len' # payload' # dataSum') # len' # payload' # dataSum'
                                        )
                                        (k # (middle + 1) # (plastRoot # h) # 1 # c # d)
                              )
                                # origin
                                #$ plam
                                $ \after root len payload d ->
                                  plet (2 + payload) $ \c ->
                                    ok # after # (plistEntry # root # len # c # d) # c # (4 + d)
                      )
                      $ \general ->
                        pmatch element $ \case
                          PFixedS e c d _ ->
                            plet (plastRoot # e) $ \lastR ->
                              plet (pconstant listNodeHead <> e <> pconstant (bytes [0x58, 0x20])) $ \prefix ->
                                plam $ \origin _ ok ->
                                  ( pfix $ \scan -> plam $ \middle ->
                                      pif
                                        (bit middle)
                                        (scan # (middle + 1))
                                        ( plet (middle - origin) $ \n ->
                                            ( pfix $ \go -> plam $ \root len payload dataSum ->
                                                pif
                                                  (len #== n)
                                                  ( plet (2 + payload) $ \cbor ->
                                                      ok # (middle + 1) # (plistEntry # root # len # cbor # dataSum) # cbor # (4 + dataSum)
                                                  )
                                                  ( plet (len + 1) $ \len' ->
                                                      plet (payload + c) $ \payload' ->
                                                        plet (dataSum + d) $ \dataSum' ->
                                                          go
                                                            # (pblake2b_256 # (prefix <> root <> pserialiseData # pI len' <> pserialiseData # pI payload' <> pserialiseData # pI dataSum'))
                                                            # len'
                                                            # payload'
                                                            # dataSum'
                                                  )
                                            )
                                              # lastR
                                              # 1
                                              # c
                                              # d
                                        )
                                  )
                                    # (origin + 1)
                          _ -> pforce general
                  PPairS first second stops ->
                    pif
                      stops
                      stopped
                      ( plet (compile # first) $ \firstDec ->
                          plet (compile # second) $ \secondDec ->
                            plam $ \origin _ ok ->
                              firstDec # origin # origin #$ plam $ \middle a ac ad ->
                                secondDec # middle # middle #$ plam $ \after b bc bd ->
                                  plet (ac + bc) $ \payload ->
                                    plet (ad + bd) $ \d ->
                                      ok # after # (ppairEntry # a # b # payload # d) # (4 + payload) # (4 + d)
                      )
                  PWrapS inner wrap wc wd _ _ ->
                    plet (compile # inner) $ \innerDec ->
                      plam $ \origin pos ok ->
                        innerDec # origin # pos #$ plam $ \after e c d ->
                          ok # after # (wrap # e # c # d) # (c + wc) # (d + wd)
                  PStopS -> stopped

-- | @integer_decoder(window, flat_bits, True)@ under @unmetered@.
pintegerFold :: Term s (PByteString :--> PInteger :--> PInteger :--> PFoldOk :--> PData)
pintegerFold = phoistAcyclic $ plam $ \window flatBits origin ok ->
  plet (paligned # window # origin # 20) $ \aligned ->
    ( pfix $ \self -> plam $ \group acc scale ->
        plet (origin + 8 * group + 8) $ \after ->
          pif (flatBits #< after) perror $
            plet (pindexByte # aligned # group) $ \v ->
              plet (acc + pmod # v # 128 * scale) $ \acc' ->
                pif
                  (128 #<= v)
                  (pif (group #== 19) perror (self # (group + 1) # acc' # (128 * scale)))
                  ( plet (pzigzag acc') $ \n ->
                      pintegerEntry # n # (pintegerMemory # n) #$ plam $ \e c d -> ok # after # e # c # d
                  )
    )
      # 0
      # 0
      # 1

-- | @scanned_string@ with @scanned_chunks@: unchecked byte string or UTF-8 string.
pscannedBytes :: Term s (PByteString :--> PInteger :--> PInteger :--> PFoldOk :--> PData)
pscannedBytes = phoistAcyclic $ plam $ \window flatLength origin ok ->
  plet (pfillerEnd # window # flatLength # origin) $ \index ->
    pif
      (pindexByte # window # index #== 0)
      (ok # (8 * index + 8) # pconstant emptyBytesEntry # 1 # 5)
      ( ( pfix $ \self -> plam $ \i acc ->
            plet (pindexByte # window # i) $ \n ->
              pif
                (n #== 0)
                (pbytesEntry # acc #$ plam $ \e c d -> ok # (8 * i + 8) # e # c # d)
                (self # (i + 1 + n) # (acc <> psliceBS # (i + 1) # n # window))
        )
          # index
          # pconstant ""
      )
