{- | The Data class of @lib/midgard/script-decode-v1.ak@ (@is_data_control_v1@,
@step_data_v1@, @tick_data@): the CBOR of a Data constant read in place from
its Flat byte string under Cardano's @decodeData@ rules, one item, chunk,
fold entry or run of skipped chunks a tick, each finished item summarised as
@cek_data_v1@ does. Every other control stops the segment.

The machine, its control and its frames are read by position (C4,
@docs/cross-validator-facts.md@): in a Walk every machine a staker steps is
reachable, so its frames were pushed by a step. In particular a fold pops
the entries its container pushed, which are pair entries under a map and
items under a list, so the frame's kind is not checked again; and the fields
a frame or mode carries are written back as given.

The summaries are built here without the range checks of @cek_data_v1@'s
constructors (32-byte roots, 32-bit counts, the constructor's bounds): every
root is a hash this step computed, every count and length is bounded by the
bytes of one script, a constructor index comes from a tag (0 to 127) or
from a CBOR head of at most eight bytes (below 2^64), and each constructor
below is only reached on its own range.
-}
module Midgard.Lib.ScriptDecode.DataStep (
  pisDataControl,
  pdataStep,
  pdataTick,

  -- * Summaries without checks
  pprependItem,
  pprependPair,
  psummaryOf,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.CekData (dataListNodeDomain, dataNodeDomain, dataPairNodeDomain, emptyDataPairRoot, pemptyDataListSummary, pemptyDataPairSummary)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, punpair, (#&&), (#/=), (#||))
import Midgard.Lib.ScriptDecode.DataCbor (classInvalidData, maxDataBytesChunk, pchunksEnd, pheadFrom, preadHead, ptakeByte, ptakeSlice, skimChunksPerTick)
import Midgard.Lib.ScriptDecode.Exec
import Midgard.Lib.ScriptDecode.Machine (controlData, controlRefused, controlValueReturn)
import Midgard.Lib.ScriptDecode.Sink (pemptySink, pmagFinish, pmagNew, pmagPush, psinkLength, psinkPush, psinkRoot)
import Midgard.Lib.ScriptDecode.Summary (pbytesSummary, pcborUint, pdataNode, phashBlobChunk, pintegerSummary)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- | @is_data_control_v1@ on a control's index.
pisDataControl :: Term s PInteger -> Term s PBool
pisDataControl idx = idx #== pconstant controlData

-- | @step_data_v1@.
pdataStep :: Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
pdataStep = psegment pdataTick

-- Owed exports ----------------------------------------------------------------
-- Frame indices owed to "Midgard.Lib.ScriptDecode.Exec", beside the ones it exports.

-- | @FValueItem@, @FDataList@, @FDataMap@.
frameValueItem, frameDataList, frameDataMap :: Integer
frameValueItem = 11
frameDataList = 18
frameDataMap = 19

-- DataMode ----------------------------------------------------------------------

-- | @DataMode@ indices: @DItem@, @DBytes@, @DBignum@, @DFold@, @DSkim@, @DTrail@.
modeItem, modeBytes, modeFold, modeSkim, modeTrail :: Integer
modeItem = 0
modeBytes = 1
modeFold = 3
modeSkim = 4
modeTrail = 5

cborBreak :: Integer
cborBreak = 255

-- | The @CData@ control at a read position in a mode.
pcdata :: Term s (PInteger :--> PInteger :--> PData :--> PData)
pcdata = phoistAcyclic $ plam $ \p l mode -> pconstrOf controlData [pconstrOf 0 [pI p, pI l], mode]

pitem :: Term s PData
pitem = pconstant (PD.Constr modeItem [])

pnone :: Term s PData
pnone = pconstant (PD.Constr 1 [])

-- Summaries ---------------------------------------------------------------------
-- Unchecked twins of @prepend_data_list_summary_v1@ (= @bulk.prepend_v1@),
-- @prepend_data_pair_summary_v1@, @list_data_summary_v1@,
-- @small_constr_data_summary_v1@, @large_constr_data_summary_v1@ and
-- @map_data_summary_v1@. "Midgard.Lib.CekData" keeps the unchecked
-- prepends private (@prependList False@, @prependPair False@) and exports only
-- checked summary constructors; see the module note for why no check here can
-- fail. Owed: fold these, 'blake', 'hashHead' and 'emptyMapSummary' into
-- "Midgard.Lib.CekData" (@prependList False@, @prependPair False@,
-- @smallPreimage@, @largePreimage@, @sequencePreimage@, @headerLength@).

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

hashHead :: ByteString
hashHead = BS.pack [0x58, 0x20]

-- | @map_data_summary_v1(empty_data_pair_summary_v1())@.
emptyMapSummary :: PD.Data
emptyMapSummary = PD.Constr 0 [PD.B (blake (dataNodeDomain <> BS.pack [0x85, 0x02, 0x00] <> hashHead <> emptyDataPairRoot <> BS.pack [0x01, 0x04])), PD.I 1, PD.I 4]

-- | A sequence summary of a list or pair node whose encoding, after its domain, is @body@.
psequence :: ByteString -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PData
psequence domain body n payload memory =
  pconstrOf 0 [pB (pblake2b_256 # (pconstant domain <> body)), pI n, pI payload, pI memory]

-- | @prepend_data_list_summary_v1(head, tail)@.
pprependItem :: Term s (PData :--> PData :--> PData)
pprependItem = phoistAcyclic $ plam $ \headS seqS ->
  pats [0, 1, 2] (pconstrFields headS) $ \case
    [hr, hcD, hmD] ->
      pats [0, 1, 2, 3] (pconstrFields seqS) $ \case
        [tr, tn, tp, tm] ->
          plet (pasInt # hcD) $ \hc ->
            plet (pasInt # hmD) $ \hm ->
              plet (pasInt # tn + 1) $ \n ->
                plet (hc + pasInt # tp) $ \payload ->
                  plet (hm + pasInt # tm) $ \memory ->
                    psequence
                      dataListNodeDomain
                      ( pconstant (BS.singleton 0x87 <> hashHead)
                          <> pasByteStr # hr
                          <> pcborUint # hc
                          <> pcborUint # hm
                          <> pconstant hashHead
                          <> pasByteStr # tr
                          <> pcborUint # n
                          <> pcborUint # payload
                          <> pcborUint # memory
                      )
                      n
                      payload
                      memory
        _ -> perror
    _ -> perror

-- | @prepend_data_pair_summary_v1(key, value, tail)@.
pprependPair :: Term s (PData :--> PData :--> PData :--> PData)
pprependPair = phoistAcyclic $ plam $ \keyS valueS seqS ->
  pats [0, 1, 2] (pconstrFields keyS) $ \case
    [kr, kcD, kmD] ->
      pats [0, 1, 2] (pconstrFields valueS) $ \case
        [vr, vcD, vmD] ->
          pats [0, 1, 2, 3] (pconstrFields seqS) $ \case
            [tr, tn, tp, tm] ->
              plet (pasInt # kcD) $ \kc ->
                plet (pasInt # kmD) $ \km ->
                  plet (pasInt # vcD) $ \vc ->
                    plet (pasInt # vmD) $ \vm ->
                      plet (pasInt # tn + 1) $ \n ->
                        plet (kc + vc + pasInt # tp) $ \payload ->
                          plet (km + vm + pasInt # tm) $ \memory ->
                            psequence
                              dataPairNodeDomain
                              ( pconstant (BS.singleton 0x8a <> hashHead)
                                  <> pasByteStr # kr
                                  <> pcborUint # kc
                                  <> pcborUint # km
                                  <> pconstant hashHead
                                  <> pasByteStr # vr
                                  <> pcborUint # vc
                                  <> pcborUint # vm
                                  <> pconstant hashHead
                                  <> pasByteStr # tr
                                  <> pcborUint # n
                                  <> pcborUint # payload
                                  <> pcborUint # memory
                              )
                              n
                              payload
                              memory
            _ -> perror
        _ -> perror
    _ -> perror

{- | The summary of a container over a sequence: a map for @c@ below -1
(@map_data_summary_v1@), a list for -1 (@constr_summary@ of a plain list,
@list_data_summary_v1@), else the constructor @c@ (@small_constr_data_summary_v1@
to 127, @large_constr_data_summary_v1@ above, @c@ below 2^64).
-}
psummaryOf :: Term s (PInteger :--> PData :--> PData)
psummaryOf = phoistAcyclic $ plam $ \c seqS ->
  pats [0, 1, 2, 3] (pconstrFields seqS) $ \case
    [root, nD, payloadD, memD] ->
      plet (pasInt # nD) $ \n ->
        plet (pasInt # payloadD) $ \payload ->
          plet (4 + pasInt # memD) $ \memory ->
            let tailOf cborLength = pcborUint # n <> pconstant hashHead <> pasByteStr # root <> pcborUint # cborLength <> pcborUint # memory
             in pif
                  (c #< -1)
                  ( plet (pif (n #< 24) 1 (pif (n #<= 255) 2 (pif (n #<= 65535) 3 5)) + payload) $ \cborLength ->
                      pdataNode (pconstant (BS.pack [0x85, 0x02]) <> tailOf cborLength) cborLength memory
                  )
                  ( plet (pif (n #== 0) 1 (2 + payload)) $ \fieldsLength ->
                      pif
                        (c #< 0)
                        (pdataNode (pconstant (BS.pack [0x85, 0x03]) <> tailOf fieldsLength) fieldsLength memory)
                        ( pif
                            (c #<= 127)
                            ( plet (pif (c #<= 6) 2 3 + fieldsLength) $ \cborLength ->
                                pdataNode (pconstant (BS.pack [0x86, 0x00]) <> pcborUint # c <> tailOf cborLength) cborLength memory
                            )
                            -- The constructor's CBOR is that of an integer below
                            -- 2^64, whose memory is one word: 4 + 1.
                            ( plet (pcborUint # c) $ \encoded ->
                                plet (plengthBS # encoded) $ \encodedLength ->
                                  plet (3 + encodedLength + fieldsLength) $ \cborLength ->
                                    pdataNode
                                      ( pconstant (BS.pack [0x88, 0x01] <> hashHead)
                                          <> phashBlobChunk # encoded
                                          <> pcborUint # encodedLength
                                          <> pconstant (BS.singleton 0x05)
                                          <> tailOf cborLength
                                      )
                                      cborLength
                                      memory
                            )
                        )
                  )
    _ -> perror

-- The tick ----------------------------------------------------------------------

-- | @tick_data_class@.
pdataTick :: Tick NoPart s
pdataTick env k ex idx fields = pif (idx #== pconstant controlData) (ptickData env k ex fields) (k.finish ex)

-- | Hoisted @trail_from@ helper: skips Flat chunks after a finished root item,
-- then returns @CValueReturn@. Keeping this hoisted avoids allocating a @trail@
-- closure on the ~99% of ticks that never pop @FDataRoot@.
ptrailStep ::
  Term
    s
    ( PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> (PInteger :--> PData :--> PData)
        :--> (PData :--> PData)
        :--> PData
    )
ptrailStep = phoistAcyclic $ plam $ \flat flatLen baseBits curCursor p summary finishAt nextCtl ->
  pchunksEnd
    # flat
    # flatLen
    # p
    # pconstant skimChunksPerTick
    # plam (\q -> finishAt # (8 * q + 8) # pconstrOf controlValueReturn [summary, pat 2 (pconstrFields summary)])
    # plam (\q -> nextCtl # (pcdata # q # 0 # pconstrOf modeTrail [summary]))
    # plam (\cls bit -> finishAt # curCursor # pconstrOf controlRefused [pI cls, pI (baseBits + bit)])

-- | The closures a tick shares between its modes.
data Shared s = Shared
  { skim :: Term s PData
  -- ^ @skim(ex, origin)@.
  , stop :: Term s (PInteger :--> PInteger :--> PData)
  -- ^ @data_stop@: a refusal of the tick's own state, or class 0 to skim.
  , jump :: Term s (PBuiltinList PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PByteString :--> PData :--> PData)
  -- ^ The next tick from the tick's state with these frames and this control.
  , deliver :: Term s (PInteger :--> PInteger :--> PData :--> PData)
  -- ^ @deliver(ex, source, summary)@.
  , flat :: Term s PByteString
  , flatLen :: Term s PInteger
  }

-- | The next tick from a state, as @jump@ takes it.
pjumpFrom :: Shared s -> Ex NoPart s -> Term s PData -> Term s PData
pjumpFrom sh e control = sh.jump # e.mem # e.revealed # e.hashed # control

-- | The next tick from the tick's state with a frame pushed.
ppushThen :: Shared s -> Ex NoPart s -> Term s PData -> Term s PData -> Term s PData
ppushThen sh e frame control = sh.jump # (pconsBuiltin # frame # e.mem) # e.revealed # e.hashed # control

-- | @close_list(ex, origin, source, summary, break_after)@ inlined at its two
-- cold call sites (empty @DItem@ list and finished @DFold@ list) so normal ticks
-- allocate no @closeList@ closure.
pcloseList :: Shared s -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData -> Term s PData
pcloseList sh p l summary breakD =
  pif
    (pboolOf breakD)
    (ptakeByte # sh.flat # sh.flatLen # p # l # plam (\b q r -> pif (b #== pconstant cborBreak) (sh.deliver # q # r # summary) sh.skim) # sh.stop)
    (sh.deliver # p # l # summary)

{- | @tick_data@. Every read of this tick starts at the control's source, so
the @origin@ of @skim@ and @data_stop@ is always that source.

Fast-paths @DFold@ (@remaining > 0@) before unpacking @sourceD@ or allocating
any per-tick closures, and keeps @trail@ and @closeList@ out of the per-tick
preamble while preserving O(1) @pcaseInt@ dispatch for the remaining modes.
-}
ptickData :: Env s -> K NoPart s -> Ex NoPart s -> Term s (PBuiltinList PData) -> Term s PData
ptickData env k ex fields =
  pats [0, 1] fields $ \case
    [sourceD, modeD] ->
      pconstr modeD $ \m mf ->
        pif
          (m #== pconstant modeFold #&& 0 #< pasInt # pat 1 (pconstrFields (pat 0 mf)))
          ( pats [0, 1] mf $ \case
              [foldD, nextD] ->
                pats [0, 1, 2] (pconstrFields foldD) $ \case
                  [pairsD, remainingD, sequenceD] ->
                    ppop ex (k.finish ex) $ \frame popped ->
                      plet (pconstrFields frame) $ \entry ->
                        -- C4: the fold pops only entries its container pushed:
                        -- pair entries under a map, items under a list.
                        k.next
                          popped
                            { control =
                                pconstrOf
                                  controlData
                                  [ sourceD
                                  , pconstrOf
                                      modeFold
                                      [ pconstrOf
                                          0
                                          [ pairsD
                                          , pI (pasInt # remainingD - 1)
                                          , pif
                                              (pboolOf pairsD)
                                              (pats [0, 1] entry $ \case [key, value] -> pprependPair # key # value # sequenceD; _ -> perror)
                                              (pprependItem # pat 0 entry # sequenceD)
                                          ]
                                      , nextD
                                      ]
                                  ]
                            }
                  _ -> perror
              _ -> perror
          )
          $ pats [0, 1] (pconstrFields sourceD)
          $ \case
            [posD, leftD] ->
              plet (pasInt # posD) $ \pos ->
                plet (pasInt # leftD) $ \left ->
                  plet (pdelay (k.go ex.cursor (pconstrOf controlData [sourceD, pconstant (PD.Constr modeSkim [])]))) $ \skimD ->
                    plet (plam $ \cls bit -> pif (cls #== 0) (pforce skimD) (k.refuse cls bit)) $ \stop ->
                      plet (plam $ \m' r h control -> k.next ex {mem = m', revealed = r, hashed = h, control}) $ \jump ->
                        let sh0 = Shared {skim = pforce skimD, stop, jump, deliver = perror, flat = env.window, flatLen = env.flatLength}
                         in plet (pdeliver sh0 env k ex) $ \deliver ->
                              let sh = sh0 {deliver}
                               in pif
                                    (m #== pconstant modeItem)
                                    (pdataItem sh k ex pos left)
                                    $ pif
                                      (m #<= 2)
                                      (pstrings sh k ex pos left m mf)
                                      $ pcaseInt
                                        (m - pconstant modeFold)
                                        [ pdataFoldFinish sh pos left mf
                                        , pchunksEnd
                                            # sh.flat
                                            # sh.flatLen
                                            # (pos + left)
                                            # pconstant skimChunksPerTick
                                            # plam (\q -> k.refuse (pconstant classInvalidData) (8 * q + 8))
                                            # plam (\q -> k.go ex.cursor (pcdata # q # 0 # pconstant (PD.Constr modeSkim [])))
                                            # stop
                                        , ptrailStep
                                            # env.window
                                            # env.flatLength
                                            # env.baseBits
                                            # ex.cursor
                                            # pos
                                            # pat 0 mf
                                            # plam (\c' ctl -> k.finish ex {cursor = c', control = ctl})
                                            # plam (k.go ex.cursor)
                                        ]
            _ -> perror
    _ -> perror

-- | @deliver@: a finished item to the frame below it.
pdeliver :: Shared s -> Env s -> K NoPart s -> Ex NoPart s -> Term s (PInteger :--> PInteger :--> PData :--> PData)
pdeliver sh env k ex =
  plam $ \p l summary ->
    ppop ex (k.finish ex) $ \frame popped ->
      pconstr frame $ \tag ff ->
        pcaseInt
          (tag - pconstant frameDataRoot)
          [ ptrailStep
              # env.window
              # env.flatLength
              # env.baseBits
              # ex.cursor
              # (p + l)
              # summary
              # plam (\c' ctl -> k.finish popped {cursor = c', control = ctl})
              # (sh.jump # popped.mem # popped.revealed # popped.hashed)
          , pats [0, 1, 2, 3] ff $ \case
              [remainingD, countD, constructorD, breakD] ->
                plet (pasInt # countD + 1) $ \count ->
                  plet (pconsBuiltin # pconstrOf frameValueItem [summary] # popped.mem) $ \m ->
                    let pushed = popped {mem = m}
                     in pif
                          (pasInt # remainingD #== count)
                          (pjumpFrom sh pushed (pcdata # p # l # pconstrOf modeFold [pconstrOf 0 [pfalse, pI count, pemptyDataListSummary], pconstrOf 0 [constructorD, breakD]]))
                          (ppushThen sh pushed (pconstrOf frameDataList [remainingD, pI count, constructorD, breakD]) (pcdata # p # l # pitem))
              _ -> perror
          , pats [0, 1, 2] ff $ \case
              [remainingD, countD, keyD] ->
                pconstr keyD $ \keyTag keyFields ->
                  pif
                    (keyTag #== 1)
                    (ppushThen sh popped (pconstrOf frameDataMap [remainingD, countD, pconstrOf 0 [summary]]) (pcdata # p # l # pitem))
                    ( plet (pasInt # countD + 1) $ \count ->
                        plet (pconsBuiltin # pconstrOf framePairEntry [pat 0 keyFields, summary] # popped.mem) $ \m ->
                          let pushed = popped {mem = m}
                           in pif
                                (pasInt # remainingD #== count)
                                (pjumpFrom sh pushed (pcdata # p # l # pconstrOf modeFold [pconstrOf 0 [ptrue, pI count, pemptyDataPairSummary], pnone]))
                                (ppushThen sh pushed (pconstrOf frameDataMap [remainingD, pI count, pnone]) (pcdata # p # l # pitem))
                    )
              _ -> perror
          ]

-- | @DBytes@ and @DBignum@ (mode @m@, 1 or 2): a slice of the string, or its end.
pstrings :: Shared s -> K NoPart s -> Ex NoPart s -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData
pstrings sh k ex pos left m mf =
  pats [0, 1, 2] mf $ \case
    [accD, remainingD, indefiniteD] ->
      plet (m #== 2) $ \big ->
        let to p l acc n = k.go ex.cursor (pcdata # p # l # pforgetData (pconstrBuiltin # m # (pconsBuiltin # acc # (pconsBuiltin # pI n # (pconsBuiltin # indefiniteD # pcon PNil)))))
         in plet (pasInt # remainingD) $ \remaining ->
              pif
                (0 #< remaining)
                ( ptakeSlice
                    # sh.flat
                    # sh.flatLen
                    # pos
                    # left
                    # remaining
                    # plam (\piece p l -> to p l (pif big (pmagPush # accD # piece) (psinkPush # accD # piece)) (remaining - plengthBS # piece))
                    # sh.stop
                )
                ( plet
                    ( plam $ \p l ->
                        sh.deliver
                          # p
                          # l
                          # pif big (punpair (pmagFinish # accD) const) (pbytesSummary # (psinkLength # accD) # (psinkRoot # accD))
                    )
                    $ \finish ->
                      pif
                        (pboolOf indefiniteD)
                        -- `next_chunk`: the next chunk's head, or the break.
                        ( ptakeByte
                            # sh.flat
                            # sh.flatLen
                            # pos
                            # left
                            # plam
                              ( \initial p l ->
                                  pif (initial #== pconstant cborBreak) (finish # p # l) $
                                    pheadFrom
                                      # sh.flat
                                      # sh.flatLen
                                      # initial
                                      # p
                                      # l
                                      # plam (\major _ n q r -> pif (major #/= 2 #|| n #< 0 #|| pconstant maxDataBytesChunk #< n) sh.skim (to q r accD n))
                                      # sh.stop
                              )
                            # sh.stop
                        )
                        (finish # pos # left)
                )
    _ -> perror

-- | @DFold@ when @remaining == 0@: emit the container's summary using already-unpacked @pos@ and @left@.
pdataFoldFinish :: Shared s -> Term s PInteger -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData
pdataFoldFinish sh pos left mf =
  pats [0, 1] mf $ \case
    [foldD, nextD] ->
      plet (pat 2 (pconstrFields foldD)) $ \sequenceD ->
        pconstr nextD $ \nextTag nextFields ->
          pif
            (nextTag #== 0)
            ( pats [0, 1] nextFields $ \case
                [constructorD, breakD] -> pcloseList sh pos left (psummaryOf # (pasInt # constructorD) # sequenceD) breakD
                _ -> perror
            )
            (sh.deliver # pos # left # (psummaryOf # (-2) # sequenceD))
    _ -> perror

-- | @DItem@: the next item's head, or a break.
pdataItem :: Shared s -> K NoPart s -> Ex NoPart s -> Term s PInteger -> Term s PInteger -> Term s PData
pdataItem sh k ex pos left =
  ptakeByte # sh.flat # sh.flatLen # pos # left # plam (\initial p l -> pif (initial #== pconstant cborBreak) (pdataBreak sh k ex p l) (pheadFrom # sh.flat # sh.flatLen # initial # p # l # dataHead # sh.stop)) # sh.stop
  where
    skim = sh.skim
    to p l mode = k.go ex.cursor (pcdata # p # l # mode)
    -- `open_list`: an empty list or constructor closes at once.
    openList =
      plam $ \p l argument constructor breakD ->
        pif
          (argument #== 0)
          (pcloseList sh p l (psummaryOf # constructor # pemptyDataListSummary) breakD)
          (ppushThen sh ex (pconstrOf frameDataList [pI argument, pconstant (PD.I 0), pI constructor, breakD]) (pcdata # p # l # pitem))
    dataHead = plam $ \major additional argument p l ->
      plet openList $ \openListT ->
        let integer value = pif (argument #< 0) skim (sh.deliver # p # l # (pintegerSummary # value))
            -- `open_fields`: the fields list after a constructor tag.
            openFields q r constructor breakD =
              preadHead # sh.flat # sh.flatLen # q # r # plam (\fieldsMajor _ n q' r' -> pif (fieldsMajor #/= 4) skim (openListT # q' # r' # n # constructor # breakD)) # sh.stop
         in pcaseInt
              major
              [ integer argument
              , integer (-1 - argument)
              , pif
                  (pconstant maxDataBytesChunk #< argument)
                  skim
                  (to p l (pconstrOf modeBytes [pemptySink, pI (pif (argument #< 0) 0 argument), pbool (argument #< 0)]))
              , skim
              , openListT # p # l # argument # (-1) # pfalse
              , pif
                  (argument #== 0)
                  (sh.deliver # p # l # pconstant emptyMapSummary)
                  (ppushThen sh ex (pconstrOf frameDataMap [pI argument, pconstant (PD.I 0), pnone]) (pcdata # p # l # pitem))
              , -- `data_tagged`: a bignum, a tag 102 constructor, a compact constructor tag.
                pif (argument #< 0) skim $
                  pif
                    (additional #== 2 #|| additional #== 3)
                    ( preadHead
                        # sh.flat
                        # sh.flatLen
                        # p
                        # l
                        # plam
                          ( \stringMajor _ n q r ->
                              pif
                                (stringMajor #/= 2 #|| pconstant maxDataBytesChunk #< n)
                                skim
                                (to q r (pconstrOf 2 [pmagNew (additional #== 3), pI (pif (n #< 0) 0 n), pbool (n #< 0)]))
                          )
                        # sh.stop
                    )
                    $ pif
                      (argument #== 102)
                      ( preadHead
                          # sh.flat
                          # sh.flatLen
                          # p
                          # l
                          # plam
                            ( \arrayMajor _ n q r ->
                                pif
                                  (arrayMajor #/= 4 #|| (n #/= 2 #&& n #/= -1))
                                  skim
                                  ( preadHead
                                      # sh.flat
                                      # sh.flatLen
                                      # q
                                      # r
                                      # plam (\indexMajor _ index q' r' -> pif (indexMajor #/= 0 #|| index #< 0) skim (openFields q' r' index (pbool (n #< 0))))
                                      # sh.stop
                                  )
                            )
                          # sh.stop
                      )
                    $ pif
                      (121 #<= argument #&& argument #<= 127)
                      (openFields p l (argument - 121) pfalse)
                    $ pif
                      (1280 #<= argument #&& argument #<= 1400)
                      (openFields p l (argument - 1273) pfalse)
                      skim
              , skim
              ]

{- | @data_break@: a break closes an indefinite list or a map between
entries; anywhere else the constant is invalid.
-}
pdataBreak :: Shared s -> K NoPart s -> Ex NoPart s -> Term s PInteger -> Term s PInteger -> Term s PData
pdataBreak sh k ex p l =
  ppop ex (k.finish ex) $ \frame popped ->
    pconstr frame $ \tag ff ->
      let foldOf pairs countD empty next = pjumpFrom sh popped (pcdata # p # l # pconstrOf modeFold [pconstrOf 0 [pairs, countD, empty], next])
       in pif
            (tag #== pconstant frameDataList)
            ( pats [0, 1, 2, 3] ff $ \case
                [remainingD, countD, constructorD, breakD] ->
                  pif (pasInt # remainingD #< 0) (foldOf pfalse countD pemptyDataListSummary (pconstrOf 0 [constructorD, breakD])) sh.skim
                _ -> perror
            )
            ( pif
                (tag #== pconstant frameDataMap)
                ( pats [0, 1, 2] ff $ \case
                    [remainingD, countD, keyD] ->
                      pif
                        (pasInt # remainingD #< 0 #&& pconstr keyD (\keyTag _ -> keyTag #== 1))
                        (foldOf ptrue countD pemptyDataPairSummary pnone)
                        sh.skim
                    _ -> perror
                )
                sh.skim
            )
