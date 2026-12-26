{- | The fold class of @lib/midgard/script-decode-v1.ak@
(@is_fold_control_v1@, @step_fold_v1@ with @run_fold@, @tick_const_fold@,
@fold_more@, @fold_entry@, @entry_units@): folding the revealed items, pair
entries and scanned runs of a constant list or Value into its sequence summary,
then closing the container and climbing through the frames above it. Every
other control stops the segment.

@run_fold@ keeps the fold decoders it compiled in a closure from tick to tick.
Here the loop carries one for the active @NextList@ (compiled lazily on the
first @FValueRun@ popped and kept while the fold pauses on the same list);
climbing into an outer list resets the carried decoder so the outer element
type compiles fresh.

The machine, its control and its frames are read by position (C4,
@docs/cross-validator-facts.md@): in a Walk every machine a staker steps is
reachable and every frame it pops was pushed by a step. Sequence roots are
blake2b outputs, counts and lengths stay below @2^32@, currency keys fit one
blob chunk, and @Fold.pairs@, @FAssetOuter.previous@ and @NextAssetOuter.total@
are carried as given where Aiken reads and writes them again.
-}
module Midgard.Lib.ScriptDecode.FoldStep (
  FoldPart,
  pnoFolder,
  pisFoldControl,
  pfoldStep,
  pfoldTick,
) where

import Midgard.Lib.Data (pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pguard, pinvert, pnonEmpty, (#&&), (#/=), (#||))
import Midgard.Lib.ScriptDecode.BulkFold (PRunFolder, pcompileFoldRun, pnoRunFolder)
import Midgard.Lib.ScriptDecode.BulkSummary (
  pbytesEntry,
  plistEntry,
  pmapCborLength,
  pmapEntry,
  pprependPairRoot,
  pprependRoot,
  psummaryOf,
  pwithEntry,
 )
import Midgard.Lib.ScriptDecode.Exec
import Midgard.Lib.ScriptDecode.Machine (
  controlAssetOuterBit,
  controlConstFold,
  controlValueReturn,
 )
import Midgard.Lib.ScriptDecode.ValueStep (pclimb, pvalueOf)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- | @FValueItem@, @FValueRun@ (not exported by "Midgard.Lib.ScriptDecode.Exec").
frameValueItem, frameValueRun :: Integer
frameValueItem = 11
frameValueRun = 20

-- | @units_per_tick@, @fold_pair_units@, @fold_item_units@, @list_close_units@.
unitsPerTick, foldPairUnits, foldItemUnits, listCloseUnits :: Integer
unitsPerTick = 512
foldPairUnits = 12
foldItemUnits = 8
listCloseUnits = 32

{- | What the loop carries: whether it holds the compiled run folder for the
current @NextList@'s element type, and that folder.
-}
type FoldPart = Carry PBool :*: Carry PRunFolder

-- | No compiled run folder.
pnoFolder :: FoldPart s
pnoFolder = Carry (pconstant False) :*: Carry pnoRunFolder

-- | @is_fold_control_v1@ on a control's index.
pisFoldControl :: Term s PInteger -> Term s PBool
pisFoldControl idx = idx #== pconstant controlConstFold

-- | @step_fold_v1@.
pfoldStep :: Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
pfoldStep = prunTicks pfoldTick pmachineOfEx pnoFolder

-- | @cek_data_v1.map_data_summary_v1@ without C4-redundant range checks.
pmapSummary :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PData
pmapSummary root len payload d =
  plet (pmapCborLength # len # payload) $ \cbor ->
    psummaryOf (pmapEntry # root # len # cbor # d) cbor (4 + d)

-- | @run_fold@ / @tick_const_fold@.
pfoldTick :: Tick FoldPart s
pfoldTick env k ex idx fields =
  pif (idx #/= pconstant controlConstFold) (k.finish ex) $
    pats [0, 1] fields $ \case
      [foldD, nextD] ->
        pats [0, 1, 2] (pconstrFields foldD) $ \case
          [pairsD, remainingD, seqD] ->
            pats [0, 1, 2, 3] (pconstrFields seqD) $ \case
              [rootD, lenD, payloadD, dataMemD] ->
                pconstr nextD $ \nextIdx nextFields ->
                  plet (pasInt # remainingD) $ \remaining ->
                    plet (pasByteStr # rootD) $ \root0 ->
                      plet (pasInt # lenD) $ \len0 ->
                        plet (pasInt # payloadD) $ \payload0 ->
                          plet (pasInt # dataMemD) $ \dataMem0 ->
                            plet
                              ( plam $ \m r h root len payload d units ->
                                  pats [1, 2, 3] nextFields $ \case
                                    [arrayD, countD, memD] ->
                                      plet (pif (len #== 0) 1 (2 + payload)) $ \cbor ->
                                        pclimb pnoFolder env k ex
                                          # pconstant False
                                          # ex.cursor
                                          # m
                                          # r
                                          # h
                                          # pvalueOf (psummaryOf (plistEntry # root # len # cbor # d) cbor (4 + d)) (pif (pboolOf arrayD) (pasInt # countD) (pasInt # memD))
                                          # units
                                    _ -> perror
                              )
                              $ \closeList ->
                                pif
                                  (0 #< remaining)
                                  ( let Carry held0 :*: Carry cached0 = ex.part
                                     in ( pfix $ \go -> plam $ \first m r h rem' root len payload d units hasF f ->
                                            let st = ex {mem = m, revealed = r, hashed = h, part = Carry hasF :*: Carry f}
                                             in plet
                                                  ( pdelay $
                                                      k.next
                                                        st
                                                          { control =
                                                              pconstrOf
                                                                controlConstFold
                                                                [ pconstrOf 0 [pairsD, pI rem', pconstrOf 0 [pB root, pI len, pI payload, pI d]]
                                                                , nextD
                                                                ]
                                                          }
                                                  )
                                                  $ \held ->
                                                    pif
                                                      (pinvert first #&& rem' #== 0)
                                                      ( pif
                                                          (nextIdx #== 0 #&& pconstant listCloseUnits #<= units)
                                                          (closeList # m # r # h # root # len # payload # d # (units - pconstant listCloseUnits))
                                                          (pforce held)
                                                      )
                                                      $ ppop st (pif first (k.finish ex) (pforce held))
                                                      $ \frame popped ->
                                                        pconstr frame $ \frameIdx frameFields ->
                                                          pif
                                                            (frameIdx #== pconstant frameValueItem)
                                                            ( pif (pinvert first #&& units #< pconstant foldItemUnits) (pforce held) $
                                                                pnonEmpty frameFields $ \summary _ ->
                                                                  pwithEntry # summary #$ plam $ \he hc hd ->
                                                                    plet (len + 1) $ \len' ->
                                                                      plet (hc + payload) $ \payload' ->
                                                                        plet (hd + d) $ \d' ->
                                                                          go # pconstant False # popped.mem # popped.revealed # popped.hashed # (rem' - 1) # (pprependRoot # he # root # len' # payload' # d') # len' # payload' # d' # (units - pconstant foldItemUnits) # hasF # f
                                                            )
                                                            $ pif
                                                              (frameIdx #== pconstant framePairEntry)
                                                              ( pif (pinvert first #&& units #< pconstant foldPairUnits) (pforce held) $
                                                                  pats [0, 1] frameFields $ \case
                                                                    [keyS, valS] ->
                                                                      pwithEntry # keyS #$ plam $ \ke kc kd ->
                                                                        pwithEntry # valS #$ plam $ \ve vc vd ->
                                                                          plet (len + 1) $ \len' ->
                                                                            plet (kc + vc + payload) $ \payload' ->
                                                                              plet (kd + vd + d) $ \d' ->
                                                                                go # pconstant False # popped.mem # popped.revealed # popped.hashed # (rem' - 1) # (pprependPairRoot # ke # ve # root # len' # payload' # d') # len' # payload' # d' # (units - pconstant foldPairUnits) # hasF # f
                                                                    _ -> perror
                                                              )
                                                            $ pif
                                                              (frameIdx #== pconstant frameValueRun)
                                                              ( pats [0, 1, 2] frameFields $ \case
                                                                  [startD, countD, runUnitsD] ->
                                                                    plet (pasInt # runUnitsD) $ \cost ->
                                                                      pif (pinvert first #&& units #< cost) (pforce held) $
                                                                        pguard (nextIdx #== 0) $
                                                                          pnonEmpty nextFields $ \element _ ->
                                                                            plet (pif hasF f (pcompileFoldRun # env.window # env.flatBits # element)) $ \folder ->
                                                                              plet (pasInt # countD) $ \cnt ->
                                                                                folder # (pasInt # startD) # cnt # root # len # payload # d #$ plam $ \root' len' payload' d' ->
                                                                                  go # pconstant False # popped.mem # popped.revealed # popped.hashed # (rem' - cnt) # root' # len' # payload' # d' # (units - cost) # pconstant True # folder
                                                                  _ -> perror
                                                              )
                                                              perror
                                        )
                                          # pconstant True
                                          # ex.mem
                                          # ex.revealed
                                          # ex.hashed
                                          # remaining
                                          # root0
                                          # len0
                                          # payload0
                                          # dataMem0
                                          # pconstant unitsPerTick
                                          # held0
                                          # cached0
                                  )
                                  ( pcaseInt
                                      nextIdx
                                      [ -- NextList
                                        closeList # ex.mem # ex.revealed # ex.hashed # root0 # len0 # payload0 # dataMem0 # pconstant (unitsPerTick - listCloseUnits)
                                      , -- NextAssetInner
                                        ppop ex (k.finish ex) $ \frame popped ->
                                          pconstr frame $ \frameIdx frameFields ->
                                            pguard (frameIdx #== pconstant frameAssetOuter) $
                                              pats [0, 1, 2] nextFields $ \case
                                                [currencyD, countD, invalidD] ->
                                                  pats [0, 1, 2, 3] frameFields $ \case
                                                    [outerCountD, previousD, outerInvalidD, totalD] ->
                                                      plet (pasInt # countD) $ \cnt ->
                                                        pbytesEntry # (pasByteStr # currencyD) #$ plam $ \ke kc kd ->
                                                          plet (pconstrOf framePairEntry [psummaryOf ke kc kd, pmapSummary root0 len0 payload0 dataMem0]) $ \pairF ->
                                                            plet (pconstrOf frameAssetOuter [pI (pasInt # outerCountD + 1), previousD, pbool (pboolOf outerInvalidD #|| pboolOf invalidD #|| cnt #== 0), pI (pasInt # totalD + cnt)]) $ \outerF ->
                                                              k.finish (ppush (ppush popped pairF) outerF) {control = pconstant (PD.Constr controlAssetOuterBit [])}
                                                    _ -> perror
                                                _ -> perror
                                      , -- NextAssetOuter
                                        pats [0, 1] nextFields $ \case
                                          [invalidD, totalD] ->
                                            pif
                                              (pboolOf invalidD)
                                              (k.refuse (pconstant classNonCanonicalValue) ex.cursor)
                                              (k.finish ex {control = pconstrOf controlValueReturn [pmapSummary root0 len0 payload0 dataMem0, totalD]})
                                          _ -> perror
                                      ]
                                  )
              _ -> perror
          _ -> perror
      _ -> perror
