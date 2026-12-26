{- | The term class of @lib/midgard/script-decode-v1.ak@ (@is_term_control_v1@,
@step_term_v1@): terms, their folds, naturals, magnitudes, constant types and
the final padding. Every other control stops the segment.

The term hashes are those of @lib/midgard/cek-proof-v1.ak@. The Aiken
helpers check that each hash they take is 32 bytes and each count fits 32 or
64 bits; the port does not, since every such value is a hash this decoder
computed or a count bounded by the decoder's own limits (C4,
@docs/cross-validator-facts.md@).
-}
module Midgard.Lib.ScriptDecode.TermStep (
  pisTermControl,
  ptermStep,
  ptermTick,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Data (pats, pconstrOf, pcaseInt, pcaseList, pconstr, pguard, pinvert, pnonEmpty, punpair, (#&&), (#/=), (#||))
import Midgard.Lib.ScriptDecode.Exec
import Midgard.Lib.ScriptDecode.Machine (
  controlCaseFold,
  controlConsBit,
  controlConstrFold,
  controlDone,
  controlFinal,
  controlMagnitude,
  controlNat,
  controlReturn,
  controlTerm,
  controlTypes,
  controlValue,
  controlValueReturn,
  emptyStackRoot,
  pconsByte,
 )
import Midgard.Lib.ScriptDecode.Sink (pmagFinish, pmagNew, pmagPush)
import Midgard.Lib.ScriptDecode.Summary (pcborUint, phashBlobChunk, pintegerMemory, pintegerSummary, pshortBytesSummary)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- | @is_term_control_v1@ on a control's index.
pisTermControl :: Term s PInteger -> Term s PBool
pisTermControl idx = idx #<= pconstant controlTypes #|| idx #== pconstant controlFinal

-- | @step_term_v1@.
ptermStep :: Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
ptermStep = psegment ptermTick

-- Hashes ----------------------------------------------------------------------

bytes :: [Integer] -> ByteString
bytes = BS.pack . fmap fromInteger

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

termDomain, sequenceDomain :: ByteString
termDomain = "MidgardCekTermNodeV1"
sequenceDomain = "MidgardCekSequenceNodeV1"

-- | @blake2b_256(term_node_domain ++ head ++ x)@.
phashTerm :: [Integer] -> Term s PByteString -> Term s PByteString
phashTerm preimageHead x = pblake2b_256 # (pconstant (termDomain <> bytes preimageHead) <> x)

-- | @hash_error_term_v1()@.
errorHash :: ByteString
errorHash = blake (termDomain <> bytes [0x81, 0x06])

-- | @empty_sequence_root_v1@.
emptySequenceRoot :: ByteString
emptySequenceRoot = blake (sequenceDomain <> bytes [0x81, 0x00])

-- | @hash_sequence_node_v1(head, tail, length)@.
psequenceNode :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
psequenceNode = phoistAcyclic $ plam $ \h t len ->
  pblake2b_256 # (pconstant (sequenceDomain <> bytes [0x84, 0x01, 0x58, 0x20]) <> h <> pconstant (bytes [0x58, 0x20]) <> t <> pcborUint # len)

-- Data ------------------------------------------------------------------------

pcontrol :: Integer -> Term s PData
pcontrol i = pconstant (PD.Constr i [])

preturn :: Term s PByteString -> Term s PData
preturn hash = pconstrOf controlReturn [pB hash]


-- | A refusal of the tick's own state.
refusal :: K p s -> Integer -> Term s PInteger -> Term s PData
refusal k cls = k.refuse (pconstant cls)

pread :: Env s -> Term s PInteger -> Integer -> Term s PInteger
pread env position width = preadBits width env.window position

-- | An integer, for the counters of the loops below.
pint :: Term s PInteger -> Term s PInteger
pint = id

-- | @zigzag@.
pzigzag :: Term s PInteger -> Term s PInteger
pzigzag z = plet (pdiv # z # 2) $ \half -> pif (pmod # z # 2 #== 0) half (negate half - 1)

-- The tick --------------------------------------------------------------------

-- | @tick_term_class@.
ptermTick :: Tick NoPart s
ptermTick env k ex idx fields =
  pif
    (idx #<= pconstant controlTypes)
    ( plet (pdelay (pfold k ex idx fields)) $ \fold ->
        pcaseInt idx [pnat env k ex fields, pmagnitude env k ex fields, pterm env k ex, preturnTick k ex fields, pconsBitTick env k ex, pforce fold, pforce fold, ptypes env k ex fields]
    )
    (pif (idx #== pconstant controlFinal) (pfinal env k ex fields) (k.finish ex))

-- | @read_word64@ from bit @c@: @ok # value # next@, or @bad # class # position@.
pword64 :: Term s (PByteString :--> PInteger :--> PInteger :--> (PInteger :--> PInteger :--> PData) :--> (PInteger :--> PInteger :--> PData) :--> PData)
pword64 = phoistAcyclic $ plam $ \window flatBits c ok bad ->
  ( pfix $ \self -> plam $ \position group acc scale ->
      pif (flatBits #< position + 8) (bad # pconstant classFlatTruncated # position) $
        plet (pread8 # window # position) $ \v ->
          plet (pmod # v # 128) $ \payload ->
            pif (pint group #== 9 #&& (128 #<= v #|| 1 #< payload)) (bad # pconstant classWordOverflow # (position + 8)) $
              pif
                (128 #<= v)
                (self # (position + 8) # (group + 1) # (acc + payload * scale) # (scale * 128))
                (ok # (acc + payload * scale) # (position + 8))
  )
    # c
    # 0
    # 0
    # 1

-- | @tick_term@.
pterm :: Env s -> K NoPart s -> Ex NoPart s -> Term s PData
pterm env k ex =
  plet ex.cursor $ \cursor ->
    pif (pinvert (phave env cursor 4)) (refusal k classFlatTruncated cursor) $
      plet (cursor + 4) $ \c ->
        let word ok = pword64 # env.window # env.flatBits # c # plam ok # plam (\cls p -> k.refuse cls p)
            descend frame = k.next (ppush ex (pcontrol frame)) {cursor = c, control = pcontrol controlTerm}
            beforeV110 = refusal k classConstrCaseBeforeV110 c
         in plet (pread env cursor 4) $ \tag ->
              pif (9 #< tag) (refusal k classUnknownTermTag c) $
                pcaseInt
                  tag
                  [ word $ \value next ->
                    k.next
                      ex
                        { open =
                            pif
                              (pboolOf ex.open)
                              ex.open
                              (pbool (ex.depth #== 0 #&& (value #== 0 #|| ex.binders #< value)))
                        , cursor = next
                        , control = preturn (phashTerm [0x82, 0x00] (pcborUint # value))
                        }
                , descend frameDelay
                , k.next (ppush ex (pcontrol frameLambda)) {binders = ex.binders + 1, cursor = c, control = pcontrol controlTerm}
                , descend frameApplyFunction
                , k.go c (pconstant (PD.Constr controlTypes [PD.I 0, PD.I 1, PD.I 0, PD.Constr 0 [], PD.List []]))
                , descend frameForce
                , k.go c (preturn (pconstant errorHash))
                , pif (pinvert (phave env c 7)) (refusal k classFlatTruncated c) $
                    plet (pread env c 7) $ \builtinTag ->
                      pif
                        (100 #< builtinTag)
                        (refusal k classUnavailableBuiltin (c + 7))
                        (k.go (c + 7) (preturn (phashTerm [0x82, 0x07] (pcborUint # builtinTag))))
                , -- C4: version is 9*major + 3*minor + patch with each component in 0..2,
                  -- so < 12 is exact for < 1.1.0.
                  pif (ex.version #< 12) beforeV110 $
                    word $ \value next ->
                      k.next (ppush ex (pconstrOf frameConstrFields [pI value, pI 0])) {depth = ex.depth + 1, cursor = next, control = pcontrol controlConsBit}
                , pif (ex.version #< 12) beforeV110 $
                    k.next (ppush ex (pcontrol frameCaseScrutinee)) {depth = ex.depth + 1, cursor = c, control = pcontrol controlTerm}
                ]

-- | @tick_return@.
preturnTick :: K NoPart s -> Ex NoPart s -> Term s (PBuiltinList PData) -> Term s PData
preturnTick k ex fields =
  pnonEmpty fields $ \hashD _ ->
    plet (pasByteStr # hashD) $ \hash ->
      ppop
        ex
        ( pif
            (ex.hashed #== pconstant emptyStackRoot)
            (k.go ex.cursor (pconstrD controlFinal fields))
            (k.finish ex)
        )
        $ \frame popped ->
          pconstr frame $ \frameIdx frameFields ->
            let wrap h = k.next popped {control = preturn (phashTerm h hash)}
                child tag count = ppush (ppush popped (pconstrD frameTermChild fields)) (pconstrOf tag [tag', pI (pasInt # count + 1)])
                  where
                    tag' = pnonEmpty frameFields const
             in pcaseInt
                  frameIdx
                  [ wrap [0x82, 0x01, 0x58, 0x20]
                  , k.next popped {binders = popped.binders - 1, control = preturn (phashTerm [0x82, 0x02, 0x58, 0x20] hash)}
                  , wrap [0x82, 0x05, 0x58, 0x20]
                  , k.next (ppush popped (pconstrD frameApplyArgument fields)) {control = pcontrol controlTerm}
                  , pnonEmpty frameFields $ \function _ ->
                      k.next popped {control = preturn (phashTerm [0x83, 0x03, 0x58, 0x20] (pasByteStr # function <> pconstant (bytes [0x58, 0x20]) <> hash))}
                  , k.next (ppush popped (pconstrOf frameCaseBranches [hashD, pI 0])) {control = pcontrol controlConsBit}
                  , pats [0, 1] frameFields $ \case
                      [_, count] -> k.next (child frameConstrFields count) {control = pcontrol controlConsBit}
                      _ -> perror
                  , pats [0, 1] frameFields $ \case
                      [_, count] -> k.next (child frameCaseBranches count) {control = pcontrol controlConsBit}
                      _ -> perror
                  ]

-- | @tick_cons_bit@.
pconsBitTick :: Env s -> K NoPart s -> Ex NoPart s -> Term s PData
pconsBitTick env k ex =
  plet ex.cursor $ \cursor ->
    pif (pinvert (phave env cursor 1)) (refusal k classFlatTruncated cursor) $
      pif (pread env cursor 1 #== 1) (k.go (cursor + 1) (pcontrol controlTerm)) $
        ppop ex (k.finish ex) $ \frame popped ->
          pconstr frame $ \frameIdx frameFields ->
            pats [0, 1] frameFields $ \case
              [first, count] ->
                let fold control = k.next popped {cursor = cursor + 1, control = pconstrOf control [first, count, pB (pconstant emptySequenceRoot), pI 0]}
                 in pif
                      (frameIdx #== pconstant frameConstrFields)
                      ( pif
                          (1024 #< pasInt # count)
                          (refusal k classConstrFieldsOverLimit (cursor + 1))
                          (fold controlConstrFold)
                      )
                      (pguard (frameIdx #== pconstant frameCaseBranches) (fold controlCaseFold))
              _ -> perror

{- | @tick_constr_fold@ and @tick_case_fold@ (control @idx@): the term's hash
once every child is folded, else the next child folded into the sequence root.
The first field is the constr's tag or the case's scrutinee.
-}
pfold :: K NoPart s -> Ex NoPart s -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData
pfold k ex idx fields =
  pats [0, 1, 2, 3] fields $ \case
    [first, remainingD, rootD, lengthD] ->
      plet (pasInt # remainingD) $ \remaining ->
        plet (pasInt # lengthD) $ \len ->
          plet (pasByteStr # rootD) $ \root ->
            pif
              (remaining #== 0)
              ( k.next
                  ex
                    { depth = ex.depth - 1
                    , control =
                        preturn
                          ( phashTerm
                              []
                              ( pif
                                  (idx #== pconstant controlConstrFold)
                                  (pconstant (bytes [0x84, 0x08]) <> pcborUint # (pasInt # first))
                                  (pconstant (bytes [0x84, 0x09, 0x58, 0x20]) <> pasByteStr # first)
                                  <> pcborUint # len
                                  <> pconstant (bytes [0x58, 0x20])
                                  <> root
                              )
                          )
                    }
              )
              $ ppop ex (k.finish ex)
              $ \frame popped ->
                pconstr frame $ \frameIdx frameFields ->
                  pguard (frameIdx #== pconstant frameTermChild) $
                    plet (len + 1) $ \len' ->
                      k.next
                        popped
                          { control =
                              pforgetData
                                ( pconstrBuiltin
                                    # idx
                                    # foldr
                                      (\x xs -> pconsBuiltin # x # xs)
                                      (pcon PNil)
                                      [first, pI (remaining - 1), pB (psequenceNode # (pasByteStr # pnonEmpty frameFields const) # root # len'), pI len']
                                )
                          }
    _ -> perror

-- | @tick_final@.
pfinal :: Env s -> K NoPart s -> Ex NoPart s -> Term s (PBuiltinList PData) -> Term s PData
pfinal env k ex fields =
  plet (pnextSetBit # env.window # ex.cursor # env.flatLength) $ \q ->
    pif (q #< 0) (refusal k classFlatTruncated env.flatBits) $
      pif (q + 1 #/= env.flatBits) (refusal k classFlatBadPadding (q + 1)) $
        pif env.trailing (refusal k classCborTrailingBytes env.flatBits) $
          k.go env.flatBits (pconstrD controlDone fields)

-- Naturals --------------------------------------------------------------------

minQuantity, maxQuantity :: Integer
minQuantity = -170141183460469231731687303715884105728
maxQuantity = 170141183460469231731687303715884105727

-- | @tick_nat@ with @nat_loop@: up to ten 8-bit groups a tick.
pnat :: Env s -> K NoPart s -> Ex NoPart s -> Term s (PBuiltinList PData) -> Term s PData
pnat env k ex fields =
  pats [0, 1, 2, 3, 4, 5] fields $ \case
    [purpose, start, groupsD, accD, scaleD, bigD] ->
      -- The tick's ten groups, read from one aligned slice: group `10 - budget`.
      plet (paligned # env.window # ex.cursor # 10) $ \aligned ->
      ( pfix $ \self -> plam $ \position groups acc scale big budget ->
          pif
            (pint budget #== 0)
            (k.go position (pconstrOf controlNat [purpose, start, pI groups, pI acc, pI scale, pbool big]))
            $ pif (pinvert (phave env position 8)) (prefuse env k ex {cursor = position} classFlatTruncated position)
            $ plet (pindexByte # aligned # (10 - budget))
            $ \v ->
              plet (pmod # v # 128) $ \payload ->
                plet (groups #< 20) $ \exact ->
                  plet (pif exact (acc + payload * scale) acc) $ \acc' ->
                    plet (big #|| pinvert exact #&& 0 #< payload) $ \big' ->
                      pif
                        (128 #<= v)
                        (self # (position + 8) # (groups + 1) # acc' # pif exact (scale * 128) scale # big' # (budget - 1))
                        (pnatDone env k ex purpose start (position + 8) (groups + 1) acc' big')
      )
        # ex.cursor
        # (pasInt # groupsD)
        # (pasInt # accD)
        # (pasInt # scaleD)
        # pboolOf bigD
        # 10
    _ -> perror

-- | @nat_done@, the state moved to @cursor@.
pnatDone :: Env s -> K NoPart s -> Ex NoPart s -> Term s PData -> Term s PData -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PBool -> Term s PData
pnatDone env k ex purpose start cursor groups acc big =
  plet cursor $ \cursor' ->
    let moved = ex {cursor = cursor'}
     in pconstr purpose $ \purposeIdx purposeFields ->
          pcaseInt
            purposeIdx
            [ pnonEmpty purposeFields $ \indexD _ ->
                plet (pasInt # indexD) $ \index ->
                  plet (ex.version + pif (big #|| 2 #< acc) 2 acc * pcaseInt index [9, 3, 1]) $ \version ->
                    pif
                      (index #== 2)
                      (k.next moved {version, control = pcontrol controlTerm})
                      ( k.next
                          moved
                            { version
                            , control = pconstrOf controlNat [pconstrOf 0 [pI (index + 1)], pI cursor', pI 0, pI 0, pI 1, pfalse]
                            }
                      )
            , pif
                big
                ( k.go
                    cursor'
                    ( pconstrOf
                        controlMagnitude
                        [start, pI groups, pI 0, pmagNew (pmod # pread env (pasInt # start + 1) 7 # 2 #== 1)]
                    )
                )
                ( plet (pzigzag acc) $ \n ->
                    k.go cursor' (pconstrOf controlValueReturn [pintegerSummary # n, pI (pintegerMemory # n)])
                )
            , pnonEmpty purposeFields $ \tokenD _ ->
                plet (pzigzag acc) $ \n ->
                  pif (big #|| n #< pconstant minQuantity #|| pconstant maxQuantity #< n) (prefuse env k moved classNonCanonicalValue cursor') $
                    ppop moved (k.finish ex) $ \frame popped ->
                      pconstr frame $ \frameIdx frameFields ->
                        pguard (frameIdx #== pconstant frameAssetInner) $
                          pats [0, 1, 2, 3] frameFields $ \case
                            [currency, count, previous, invalid] ->
                              k.next
                                ( ppush
                                    (ppush popped (pconstrOf framePairEntry [pshortBytesSummary # (pasByteStr # tokenD), pintegerSummary # n]))
                                    (pconstrOf frameAssetInner [currency, pI (pasInt # count + 1), previous, pbool (pboolOf invalid #|| n #== 0)])
                                )
                                  { control = pcontrol 12
                                  }
                            _ -> perror
            ]

-- | @tick_magnitude@: up to 32 bytes of the magnitude a tick, then its summary.
pmagnitude :: Env s -> K NoPart s -> Ex NoPart s -> Term s (PBuiltinList PData) -> Term s PData
pmagnitude env k ex fields =
  pats [0, 1, 2, 3] fields $ \case
    [startD, groupsD, emittedD, magnitude] ->
      plet (pasInt # groupsD) $ \groups ->
        plet (pasInt # emittedD) $ \emitted ->
          plet (pdiv # (7 * groups + 6) # 8) $ \total ->
            pif
              (total #<= emitted)
              (punpair (pmagFinish # magnitude) $ \summary words -> k.go ex.cursor (pconstrOf controlValueReturn [summary, words]))
              ( plet (pif (emitted + 32 #< total) (emitted + 32) total) $ \upto ->
                  k.go
                    ex.cursor
                    ( pconstrOf
                        controlMagnitude
                        [startD, groupsD, pI upto, pmagPush # magnitude # (pmagnitudeBytes # env.window # (pasInt # startD) # groups # total # emitted # upto)]
                    )
              )
    _ -> perror

{- | @magnitude_bytes(start, groups, total, from, to, #"")@: bytes @from@ to
@to - 1@ of the magnitude @z >> 1@ of the natural at @start@, most
significant first (@magnitude_byte@, @group_payload@).
-}
pmagnitudeBytes :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pmagnitudeBytes = phoistAcyclic $ plam $ \window start groups total from to ->
  plet (8 * (total - to) + 1) $ \k0 ->
    plet (pdiv # k0 # 7) $ \minI ->
      plet (k0 - 7 * minI) $ \bit0 ->
        plet (groups - minI) $ \remGroups ->
          plet (bit0 + 8 * (to - from)) $ \bitEnd ->
            plet (paligned # window # (start + 8 * minI) # pif (remGroups #< 38) remGroups 38) $ \aligned ->
              let payload j = pif (remGroups #<= j) 0 (pmod # (pindexByte # aligned # j) # 128)
                  byteAt bit =
                    plet (pdiv # bit # 7) $ \j0 ->
                      pmod # (pdiv # (payload j0 + 128 * payload (j0 + 1)) # (ppow2 # (bit - 7 * j0))) # 256
               in ( pfix $ \self -> plam $ \bit tail ->
                      pif (bitEnd #<= bit) tail $
                        self # (bit + 8) # (pconsByte # byteAt bit # tail)
                  )
                    # bit0
                    # pconstant ""

-- Constant types --------------------------------------------------------------

-- | @tick_types@ with @types_loop@ and @kind_step@: up to eight tags a tick.
ptypes :: Env s -> K NoPart s -> Ex NoPart s -> Term s (PBuiltinList PData) -> Term s PData
ptypes env k ex fields =
  pats [0, 1, 2, 3, 4] fields $ \case
    [countD, pendingD, topD, badD, tagsD] ->
      ( pfix $ \self -> plam $ \c count pending top bad tags budget ->
          pif
            (pint budget #== 0)
            (k.go c (pconstrOf controlTypes [pI count, pI pending, pI top, pbool bad, pdataList tags]))
            $ pif (pinvert (phave env c 1)) (refusal k classFlatTruncated c)
            $ plet (pread8 # env.window # c)
            $ \v ->
            pif
              (v #< 128)
              ( plet (c + 1) $ \after ->
                  pif (bad #|| pending #/= 0) (refusal k classUnknownConstantType after) $
                    pif (32 #< count) (refusal k classConstantTypeTooLarge after) $
                      plet (preverse # tags # pcon PNil) $ \ordered ->
                        k.next
                          (ppush ex (pconstrOf frameConstant [pB (phashBlobChunk # (pserialiseData # pdataList ordered))]))
                            { cursor = after
                            , control = pconstrOf controlValue [pparseType # ordered # plam const]
                            }
              )
            $ pif (pinvert (phave env (c + 1) 4)) (refusal k classFlatTruncated (c + 1))
            $ plet (pmod # (pdiv # v # 8) # 16)
            $ \tag ->
              -- `kind_step`: once bad, the counts stay as they are.
              plet
                ( bad
                    #|| pending #== 0
                    #|| pif
                      (tag #== 7)
                      (top #== 2)
                      ( pif
                          (tag #== 5 #|| tag #== 12)
                          (top #/= 1)
                          (pif (tag #== 6) (top #/= 2) (tag #== 14 #|| tag #== 15 #|| top #/= 0))
                      )
                )
                $ \bad' ->
                  self
                    # (c + 5)
                    # (count + 1)
                    # pif bad' pending (pif (tag #== 6) (pending + 1) (pif (tag #== 7 #|| tag #== 5 #|| tag #== 12) pending (pending - 1)))
                    # pif bad' top (pif (tag #== 7) (top + 1) 0)
                    # bad'
                    # pif (tag #/= 7 #&& count + 1 #<= 32) (pconsBuiltin # pI tag # tags) tags
                    # (budget - 1)
      )
        # ex.cursor
        # (pasInt # countD)
        # (pasInt # pendingD)
        # (pasInt # topD)
        # pboolOf badD
        # (pasList # tagsD)
        # 8
    _ -> perror

pdataList :: Term s (PBuiltinList PData) -> Term s PData
pdataList xs = punsafeBuiltin PLC.ListData # xs

-- | The elements of the first list, in reverse, in front of the second.
preverse :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PBuiltinList PData)
preverse = phoistAcyclic $ pfix $ \self -> plam $ \xs ys ->
  pcaseList xs ys $ \x rest -> self # rest # (pconsBuiltin # x # ys)

{- | @parse_type@ in continuation-passing form: @k # type # rest@. A tag the
grammar has no type for fails, as @expect tag == 13@ does.
-}
pparseType :: Term s (PBuiltinList PData :--> (PData :--> PBuiltinList PData :--> PData) :--> PData)
pparseType = phoistAcyclic $ pfix $ \self -> plam $ \tags k ->
  pnonEmpty tags $ \tagD rest ->
    let leaf i = k # pconstant (PD.Constr i []) # rest
        wrap i = self # rest # plam (\inner after -> k # pconstrOf i [inner] # after)
     in pcaseInt
          (pasInt # tagD)
          [ leaf 0
          , leaf 1
          , leaf 2
          , leaf 3
          , leaf 4
          , wrap 5
          , self # rest # plam (\first middle -> self # middle # plam (\second after -> k # pconstrOf 6 [first, second] # after))
          , perror
          , leaf 7
          , leaf 8
          , leaf 9
          , leaf 10
          , wrap 11
          , leaf 12
          ]
