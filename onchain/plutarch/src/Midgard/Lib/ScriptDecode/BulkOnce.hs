{- | The ONCE decoders of @lib/midgard/script-decode-bulk-v1.ak@
(@compile_once_v1@ with @once_node@, @once_kind@, @once_list@ and
@items_from@; @integer_decoder@ and @byte_string@ with @chunks@ with
summaries; @value_constant@ with @v_currencies@, @v_tokens@ and @v_key@):
one value of a summarised shape, decoded with summaries and metered in units,
for one tick.

Each shape compiles once into its decoder closure before a list runs over
its elements, so nested lists and pairs never re-dispatch on the shape per
element. A list whose element is a fixed leaf (@PFixedS@: unit, pairs of
units) scans its cons bits in a single-index loop and folds its identical
entries with a precomputed node prefix.

A decoder gets the bit where the value began (@origin@), the current bit
(the same outside a shape's bit table) and the units left. It gives @ok@ the
position after the value, its entry, CBOR length, Data memory and constant
memory, and the units left; or @stop@ the steps (@Within@, as @Data@) from
the value down to where it stopped.
-}
module Midgard.Lib.ScriptDecode.BulkOnce (
  POk,
  PStop,
  ponce,

  -- * Its decoders by kind (the fold decoders share the first two)
  pintegerOnce,
  pvalueOnce,
  pbyteStringOnce,
  pfillerEnd,
  pzigzag,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Data (pconstrOf, (#/=), (#||))
import Midgard.Lib.ScriptDecode.Bulk (pfillerEnd, preadBit)
import Midgard.Lib.ScriptDecode.BulkSummary
import Midgard.Lib.ScriptDecode.BytesStep (putf8Push)
import Midgard.Lib.ScriptDecode.Exec (pI, paligned, pindexByte)
import Midgard.Lib.ScriptDecode.Summary (pbytesMemory, pintegerMemory)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- | @ok(after, entry, cbor, data, memory, left)@.
type POk = PInteger :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PData

-- | @stop(path)@, the path as @Within@s in @Data@.
type PStop = PBuiltinList PData :--> PData

-- | @Decoder@: @origin@, @position@, @units@, @ok@, @stop@.
type PDecoder = PInteger :--> PInteger :--> PInteger :--> POk :--> PStop :--> PData

bytes :: [Integer] -> ByteString
bytes = BS.pack . fmap fromInteger

-- | @string_units@, @currency_units@, @token_units@, @max_string_bytes@, @max_key_bytes@.
stringUnits, currencyUnits, tokenUnits, maxStringBytes, maxKeyBytes :: Integer
stringUnits = 10
currencyUnits = 16
tokenUnits = 16
maxStringBytes = 4095
maxKeyBytes = 32

-- | A quantity's natural zigzags into @min_quantity..max_quantity@ when it is below this.
quantityBound :: Integer
quantityBound = 2 ^ (128 :: Integer)

pnilD :: Term s (PBuiltinList PData)
pnilD = pcon PNil

pemptyPairs :: Term s PByteString
pemptyPairs = pconstant emptyPairsRoot

{- | @compile_once_v1(window, flat_bits, kind)@ compiled and run: the value of a
summarised shape from @origin@ at bit @position@ with @units@.
-}
ponce :: Term s (PByteString :--> PInteger :--> PSumShape :--> PDecoder)
ponce = phoistAcyclic $ plam $ \window flatBits ->
  plet (flatBits + 7) $ \top ->
    plet (pdiv # flatBits # 8) $ \flatLength ->
      plet (plam $ \_ _ _ _ stop -> stop # pnilD) $ \stopped ->
        let bit p = preadBit # window # (top - p)
         in pfix $ \compile -> plam $ \shape ->
              pmatch shape $ \case
                PFixedS e c d m -> plam $ \_ position units ok _ -> ok # position # e # c # d # m # units
                -- `metered_bit`.
                PBitS zero one ->
                  plet (compile # zero) $ \z ->
                    plet (compile # one) $ \o ->
                      plam $ \origin position units ok stop ->
                        pif (flatBits #<= position) (stop # pnilD) $
                          pif (bit position) o z # origin # (position + 1) # units # ok # stop
                PIntegerS -> plam $ \origin _ units ok stop -> pintegerOnce # window # flatBits # origin # units # ok # stop
                PBytesS -> plam $ \origin _ units ok stop -> pbyteStringOnce # window # flatLength # pconstant False # origin # units # ok # stop
                PStringS -> plam $ \origin _ units ok stop -> pbyteStringOnce # window # flatLength # pconstant True # origin # units # ok # stop
                PValueS -> plam $ \origin _ units ok stop -> pvalueOnce True # window # flatBits # origin # units # ok # stop
                -- `once_list` with `items_from`.
                PListS element array ->
                  -- Bind the default branch once: `PSumShape` has ten constructors.
                  plet
                    ( pdelay $
                        plet (compile # element) $ \elemDec ->
                          plam $ \origin _ units ok stop ->
                            plet (units - 1) $ \base ->
                              plet (plam $ \at count memory now path -> stop # (pconsBuiltin # pconstrOf 0 [pI count, pI memory, pI (base - now), pI at] # path)) $ \level ->
                                ( pfix $ \items -> plam $ \p left count before k ->
                                    pif (left #< 2) (level # p # count # before # left # pnilD) $
                                      plet (p + 1) $ \start ->
                                        elemDec
                                          # start
                                          # start
                                          # (left - 2)
                                          # plam
                                            ( \middle h c d m rest ->
                                                plet (before + m) $ \before' ->
                                                  pif (flatBits #<= middle) (level # middle # (count + 1) # before' # rest # pnilD) $
                                                    pif
                                                      (bit middle)
                                                      ( items
                                                          # middle
                                                          # rest
                                                          # (count + 1)
                                                          # before'
                                                          # plam
                                                            ( \after root len payload dataSum memory final ->
                                                                plet (len + 1) $ \len' ->
                                                                  plet (payload + c) $ \payload' ->
                                                                    plet (dataSum + d) $ \dataSum' ->
                                                                      k # after # (pprependRoot # h # root # len' # payload' # dataSum') # len' # payload' # dataSum' # memory # final
                                                            )
                                                      )
                                                      (k # (middle + 1) # (plastRoot # h) # 1 # c # d # before' # rest)
                                            )
                                          # plam (\path -> level # p # count # before # left # path)
                                )
                                  # origin
                                  # base
                                  # 0
                                  # 0
                                  # plam
                                    ( \after root len payload d memory left ->
                                        plet (2 + payload) $ \c ->
                                          ok # after # (plistEntry # root # len # c # d) # c # (4 + d) # pif array len memory # left
                                    )
                    )
                    $ \general ->
                      pmatch element $ \case
                        -- Fixed-leaf elements take no bits and share one entry:
                        -- scan cons bits (trailing zero byte terminates at flatBits)
                        -- and fold directly.
                        PFixedS e c d m ->
                          plet (plastRoot # e) $ \lastR ->
                            plet (pconstant listNodeHead <> e <> pconstant (bytes [0x58, 0x20])) $ \prefix ->
                              plam $ \origin _ units ok stop ->
                                plet (units - 1) $ \base ->
                                  let stopAt middle =
                                        plet (middle - origin) $ \cnt ->
                                          stop # (pconsBuiltin # pconstrOf 0 [pI cnt, pI (cnt * m), pI (2 * cnt), pI middle] # pnilD)
                                   in pif (base #< 2) (stop # (pconsBuiltin # pconstrOf 0 [pI 0, pI 0, pI 0, pI origin] # pnilD)) $
                                        plet (origin + pdiv # base # 2) $ \maxEnd ->
                                          ( pfix $ \scan -> plam $ \middle ->
                                              pif
                                                (bit middle)
                                                (pif (middle #== maxEnd) (stopAt middle) (scan # (middle + 1)))
                                                ( pif (flatBits #<= middle) (stopAt middle) $
                                                    plet (middle - origin) $ \n ->
                                                      plet (base - 2 * n) $ \rest ->
                                                        ( pfix $ \go -> plam $ \root len payload dataSum ->
                                                            pif
                                                              (len #== n)
                                                              ( plet (2 + payload) $ \cbor ->
                                                                  ok # (middle + 1) # (plistEntry # root # len # cbor # dataSum) # cbor # (4 + dataSum) # pif array len (n * m) # rest
                                                              )
                                                              ( plet (len + 1) $ \len' ->
                                                                  plet (payload + c) $ \payload' ->
                                                                    plet (dataSum + d) $ \dataSum' ->
                                                                      go # (pblake2b_256 # (prefix <> root <> pserialiseData # pI len' <> pserialiseData # pI payload' <> pserialiseData # pI dataSum')) # len' # payload' # dataSum'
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
                          plam $ \origin _ units ok stop ->
                            pif (units #< 3) (stop # pnilD) $
                              firstDec
                                # origin
                                # origin
                                # (units - 3)
                                # plam
                                  ( \middle a ac ad am left ->
                                      secondDec
                                        # middle
                                        # middle
                                        # left
                                        # plam
                                          ( \after b bc bd bm rest ->
                                              plet (ac + bc) $ \payload ->
                                                plet (ad + bd) $ \d ->
                                                  ok # after # (ppairEntry # a # b # payload # d) # (4 + payload) # (4 + d) # (am + bm) # rest
                                          )
                                        # plam (\path -> stop # (pconsBuiltin # pconstrOf 2 [pI middle, pI am] # path))
                                  )
                                # plam (\path -> stop # (pconsBuiltin # pconstant (PD.Constr 1 []) # path))
                    )
                PWrapS inner wrap wc wd lu lm ->
                  plet (compile # inner) $ \innerDec ->
                    plam $ \origin position units ok stop ->
                      innerDec
                        # origin
                        # position
                        # (units - lu)
                        # plam (\after e c d m left -> ok # after # (wrap # e # c # d) # (c + wc) # (d + wd) # (m + lm) # left)
                        # stop
                PStopS -> stopped

-- Integers --------------------------------------------------------------------

-- | @zigzag@ (a copy of the one in "Midgard.Lib.ScriptDecode.TermStep", which does not export it).
pzigzag :: Term s PInteger -> Term s PInteger
pzigzag z = plet (pdiv # z # 2) $ \half -> pif (pmod # z # 2 #== 0) half (negate half - 1)

{- | @natural@: a Flat natural of at most 20 groups from bit @position@; @k@
gets the position after it, its group count and its value. A copy of
@pquantity@ of "Midgard.Lib.ScriptDecode.Bulk", which does not export it.
-}
pnaturalAt :: Term s (PByteString :--> PInteger :--> PInteger :--> PStop :--> (PInteger :--> PInteger :--> PInteger :--> PData) :--> PData)
pnaturalAt = phoistAcyclic $ plam $ \window flatBits position stop k ->
  plet (paligned # window # position # 20) $ \aligned ->
    ( pfix $ \self -> plam $ \group acc scale ->
        plet (position + 8 * group + 8) $ \after ->
          pif (flatBits #< after) (stop # pnilD) $
            plet (pindexByte # aligned # group) $ \v ->
              plet (acc + pmod # v # 128 * scale) $ \acc' ->
                pif
                  (128 #<= v)
                  (pif (group #== 19) (stop # pnilD) (self # (group + 1) # acc' # (128 * scale)))
                  (k # after # (group + 1) # acc')
    )
      # 0
      # 0
      # 1

-- | @integer_decoder(window, flat_bits, True)@ from the origin.
pintegerOnce :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> POk :--> PStop :--> PData)
pintegerOnce = phoistAcyclic $ plam $ \window flatBits origin units ok stop ->
  pnaturalAt # window # flatBits # origin # stop #$ plam $ \after groups acc ->
    plet (units - 5 - groups) $ \left ->
      pif (left #< 0) (stop # pnilD) $
        plet (pzigzag acc) $ \n ->
          plet (pintegerMemory # n) $ \memory ->
            pintegerEntry # n # memory #$ plam $ \e c d -> ok # after # e # c # d # memory # left

-- Byte strings ----------------------------------------------------------------

{- | @byte_string@ with @chunks@ and summaries, a string when @string@: the
filler, its chunks and the empty chunk ending them.
-}
pbyteStringOnce :: Term s (PByteString :--> PInteger :--> PBool :--> PInteger :--> PInteger :--> POk :--> PStop :--> PData)
pbyteStringOnce = phoistAcyclic $ plam $ \window flatLength string origin units ok stop ->
  plet (pfillerEnd # window # flatLength # origin) $ \index ->
    pif (index #< 0 #|| flatLength #<= index) (stop # pnilD) $
      pif
        (pindexByte # window # index #== 0)
        ( plet (units - 2) $ \left ->
            pif (left #< 0) (stop # pnilD) (ok # (8 * index + 8) # pconstant emptyBytesEntry # 1 # 5 # pif string 0 1 # left)
        )
        ( ( pfix $ \self -> plam $ \i acc total utf8 left ->
              pif (flatLength #<= i) (stop # pnilD) $
                plet (pindexByte # window # i) $ \n ->
                  pif
                    (n #== 0)
                    ( pif (utf8 #/= 0) (stop # pnilD) $
                        pbytesEntry # acc #$ plam $ \e c d ->
                          ok # (8 * i + 8) # e # c # d # pif string (pdiv # total # 4) (pbytesMemory # total) # left
                    )
                    $ plet (left - pif (i #== index) 0 1 - pif string n (pdiv # n # 32))
                    $ \left' ->
                      -- A chunk running past the Flat bytes leaves the next
                      -- chunk head past them, where the check above stops.
                      pif (left' #< 0 #|| pconstant maxStringBytes #< total + n) (stop # pnilD) $
                        plet (psliceBS # (i + 1) # n # window) $ \chunk ->
                          plet (pif string (putf8Push # utf8 # chunk) 0) $ \utf8' ->
                            pif (utf8' #< 0) (stop # pnilD) (self # (i + 1 + n) # (acc <> chunk) # (total + n) # utf8' # left')
          )
            # index
            # pconstant ""
            # 0
            # 0
            # (units - pconstant stringUnits)
        )

-- Values ----------------------------------------------------------------------

{- | @v_key@ with @v_chunks@: a Value key from bit @position@, its chunks
charged a unit each past the first and, with @check@, at most 32 bytes; @k@
gets the key, the position after it and the units left. A copy of @pkey@ of
"Midgard.Lib.ScriptDecode.Bulk" (which does not export it), taking @check@.
-}
pkey :: Bool -> Term s (PByteString :--> PInteger :--> PStop :--> PInteger :--> PInteger :--> (PByteString :--> PInteger :--> PInteger :--> PData) :--> PData)
pkey True = phoistAcyclic $ plam $ \window flatLength stop position units k ->
  plet (pfillerEnd # window # flatLength # position) $ \index ->
    pif (index #< 0) (stop # pnilD) $
      ( pfix $ \self -> plam $ \i acc left ->
          pif (flatLength #<= i) (stop # pnilD) $
            plet (pindexByte # window # i) $ \n ->
              pif (n #== 0) (k # acc # (8 * i + 8) # left) $
                plet (pif (i #== index) left (left - 1)) $ \left' ->
                  pif (left' #< 0 #|| pconstant maxKeyBytes #< plengthBS # acc + n) (stop # pnilD) $
                    self # (i + 1 + n) # (acc <> psliceBS # (i + 1) # n # window) # left'
      )
        # index
        # pconstant ""
        # units
pkey False = phoistAcyclic $ plam $ \window flatLength _ position units k ->
  plet (pfillerEnd # window # flatLength # position) $ \index ->
    ( pfix $ \self -> plam $ \i acc ->
        plet (pindexByte # window # i) $ \n ->
          pif (n #== 0) (k # acc # (8 * i + 8) # units) $
            self # (i + 1 + n) # (acc <> psliceBS # (i + 1) # n # window)
    )
      # index
      # pconstant ""

{- | @value_constant(window, flat_bits, origin, units, check, ok, stop)@: a
non-empty Value from its first cons bit, with its summary. Without @check@
(a Value a scan decoded, C4) it leaves bounds, unit metering, key order and
quantities unchecked.
-}
pvalueOnce :: Bool -> Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> POk :--> PStop :--> PData)
pvalueOnce check = phoistAcyclic $ plam $ \window flatBits origin units ok stop ->
  plet (flatBits + 7) $ \top ->
    plet (pkey check # window # (pdiv # flatBits # 8) # stop) $ \key ->
      let bit p = preadBit # window # (top - p)
          guardBound pos cont =
            if check then pif (flatBits #<= pos) (stop # pnilD) cont else cont
          spend cost left cont =
            if check
              then plet (left - pconstant cost) $ \left' -> pif (left' #< 0) (stop # pnilD) (cont left')
              else cont left
          ordered first previous next cont =
            if check then pif (first #|| previous #< next) cont (stop # pnilD) else cont
          -- `v_tokens`: `k` gets the root of the entries, their count, the
          -- sums of their CBOR lengths and Data memories, the position after
          -- them and the units left.
          tokens = pfix $ \self -> plam $ \previous first position left k ->
            guardBound position $
              pif
                (bit position)
                ( spend tokenUnits left $ \left' ->
                    key # (position + 1) # left' #$ plam $ \token after left'' ->
                      ordered first previous token $
                        pnaturalAt # window # flatBits # after # stop #$ plam $ \after' groups acc ->
                          ( if check
                              then \cont ->
                                plet (left'' - groups) $ \left3 ->
                                  pif (left3 #< 0 #|| acc #== 0 #|| pconstant quantityBound #<= acc) (stop # pnilD) (cont left3)
                              else ($ left'')
                          )
                            $ \left3 ->
                              plet (pzigzag acc) $ \n ->
                                self # token # pconstant False # after' # left3 #$ plam $ \tl count payload d after'' left4 ->
                                  pbytesEntry # token #$ plam $ \ke kc kd ->
                                    pintegerEntry # n # (pintegerMemory # n) #$ plam $ \ve vc vd ->
                                      plet (count + 1) $ \count' ->
                                        plet (kc + vc + payload) $ \payload' ->
                                          plet (kd + vd + d) $ \d' ->
                                            k # (pprependPairRoot # ke # ve # tl # count' # payload' # d') # count' # payload' # d' # after'' # left4
                )
                ((if check then pif first (stop # pnilD) else id) (k # pemptyPairs # 0 # 0 # 0 # (position + 1) # left))
       in -- `v_currencies`: `k` also gets the token count.
          ( pfix $ \self -> plam $ \previous first position left k ->
              guardBound position $
                pif
                  (bit position)
                  ( spend currencyUnits left $ \left' ->
                      key # (position + 1) # left' #$ plam $ \currency after left'' ->
                        ordered first previous currency $
                          tokens # pconstant "" # pconstant True # after # left'' #$ plam $ \tokensRoot count tokensPayload tokensData after' left3 ->
                            self # currency # pconstant False # after' # left3 #$ plam $ \tl len payload d total after'' left4 ->
                              pbytesEntry # currency #$ plam $ \ke kc kd ->
                                plet (pmapCborLength # count # tokensPayload) $ \vc ->
                                  plet (len + 1) $ \len' ->
                                    plet (kc + vc + payload) $ \payload' ->
                                      plet (kd + 4 + tokensData + d) $ \d' ->
                                        k
                                          # (pprependPairRoot # ke # (pmapEntry # tokensRoot # count # vc # tokensData) # tl # len' # payload' # d')
                                          # len'
                                          # payload'
                                          # d'
                                          # (total + count)
                                          # after''
                                          # left4
                  )
                  (k # pemptyPairs # 0 # 0 # 0 # 0 # (position + 1) # left)
          )
            # pconstant ""
            # pconstant True
            # origin
            # units
            #$ plam
            $ \root count payload d total after left ->
              plet (pmapCborLength # count # payload) $ \c ->
                ok # after # (pmapEntry # root # count # c # d) # c # (4 + d) # total # left
