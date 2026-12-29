{- | The list class of @lib/midgard/script-decode-v1.ak@ (@is_list_control_v1@,
@step_list_v1@ with @run_list@): the cons bits of constant lists, whose
elements are scanned in bulk (@tick_list_bit@, @descend@, @node_value@), and
of Values (@tick_asset_outer_bit@, @tick_asset_inner_bit@). Every other
control stops the segment.

@run_list@ keeps the scan decoders it compiled in a closure from tick to
tick. Here the loop carries one: a cons bit with a non-empty run, which ends
at the cons bit of the same list, hands its decoder to the next tick. The
nil bit and the asset bits keep the part they were given, but end at a fold
or a filler, which ends the segment; every other way to a cons bit is a
descent, which hands on no decoder. So a decoder is compiled at most once per
run of ticks over one list (see 'ListPart').

The machine, its control and its frames are read by position. The frame a
bit pops is checked to be of its kind, and the fields of it the next control
or frame holds are carried as given, where Aiken reads them and writes them
again; a Bool field of another constructor is written back as @False@ there
(C4, @docs/cross-validator-facts.md@): every machine a staker steps in a Walk
is reachable, so its element type is one @parse_type@ built and every frame
it pops was pushed by a step.
-}
module Midgard.Lib.ScriptDecode.ListStep (
  ListPart,
  pnoDecoder,
  pisListControl,
  plistStep,
  plistTick,
) where

import Midgard.Lib.Data (pats, pconstr, pconstrOf, pguard, pnonEmpty, (#&&))
import Midgard.Lib.ScriptDecode.Bulk (
  PDec,
  emptyListSummary,
  emptyPairSummary,
  pbit,
  pcompile,
  pdescend,
  pfixedValue,
  pnodeValue,
  pscanRun,
  pshapeOf,
  pstoppedDec,
 )
import Midgard.Lib.ScriptDecode.Exec
import Midgard.Lib.ScriptDecode.Machine (
  controlAssetInnerBit,
  controlAssetOuterBit,
  controlConstFold,
  controlFiller,
  controlListBit,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

{- | What the loop carries: whether it holds the scan decoder of the element
type of the @CListBit@ control it arrives at, and that decoder. Only a cons
bit that ends at the cons bit of the same list says it does.
-}
type ListPart = Carry PBool :*: Carry PDec

-- | No decoder.
pnoDecoder :: ListPart s
pnoDecoder = Carry (pconstant False) :*: Carry pstoppedDec

-- | @is_list_control_v1@ on a control's index.
pisListControl :: Term s PInteger -> Term s PBool
pisListControl idx = pconstant controlListBit #<= idx #&& idx #<= pconstant controlAssetInnerBit

-- | @step_list_v1@.
plistStep :: Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
plistStep = prunTicks plistTick pmachineOfEx pnoDecoder

-- | @CConstFold { Fold { pairs, remaining, sequence }, next }@.
pconstFold :: Bool -> Term s PData -> PD.Data -> Term s PData -> Term s PData
pconstFold pairs remaining sequence next =
  pconstrOf controlConstFold [pconstrOf 0 [pconstant (PD.Constr (if pairs then 1 else 0) []), remaining, pconstant sequence], next]

-- | @run_list@'s dispatch.
plistTick :: Tick ListPart s
plistTick env k ex idx fields =
  pif
    (idx #== pconstant controlListBit)
    (plistBit env k ex fields)
    ( pif
        (idx #== pconstant controlAssetOuterBit)
        ( passetBit env k ex frameAssetOuter 2 [0, 2, 3] $ \case
            [count, invalid, total] -> (count, pconstrOf 2 [invalid, total])
            _ -> (perror, perror)
        )
        ( pif
            (idx #== pconstant controlAssetInnerBit)
            ( passetBit env k ex frameAssetInner 3 [0, 1, 3] $ \case
                [currency, count, invalid] -> (count, pconstrOf 1 [currency, count, invalid])
                _ -> (perror, perror)
            )
            (k.finish ex)
        )
    )

{- | @tick_asset_outer_bit@ and @tick_asset_inner_bit@: a set bit starts the
next key (of @BytesPurpose@ @purpose@), a clear one folds the entries under
the asset frame. @entries@ gives, from the frame's fields at @indices@, its
count and the fold's @next@.
-}
passetBit :: Env s -> K ListPart s -> Ex ListPart s -> Integer -> Integer -> [Integer] -> ([Term s PData] -> (Term s PData, Term s PData)) -> Term s PData
passetBit env k ex frameTag purpose indices entries =
  plet ex.cursor $ \cursor ->
    pif (env.flatBits #< cursor + 1) (k.refuse (pconstant classFlatTruncated) cursor) $
      pif (pbit env cursor) (k.go (cursor + 1) (pconstant (PD.Constr controlFiller [PD.Constr purpose []]))) $
        ppop ex (k.finish ex) $ \frame popped ->
          pconstr frame $ \frameIdx frameFields ->
            pguard (frameIdx #== pconstant frameTag) $
              pats indices frameFields $ \xs ->
                let (count, next) = entries xs
                 in k.next popped {cursor = cursor + 1, control = pconstFold True count emptyPairSummary next}

{- | @tick_list_bit@: at a cons bit the run of elements that decode in bulk,
or, when none does, the next element descended into; at the nil bit the
list's fold.
-}
plistBit :: Env s -> K ListPart s -> Ex ListPart s -> Term s (PBuiltinList PData) -> Term s PData
plistBit env k ex fields =
  pnonEmpty fields $ \element _ ->
    plet ex.cursor $ \cursor ->
      pif (env.flatBits #< cursor + 1) (k.refuse (pconstant classFlatTruncated) cursor) $
        -- The frame under a list's cons bit is its `FValueList`.
        let withList f =
              ppop ex (k.finish ex) $ \frame popped ->
                pconstr frame $ \frameIdx frameFields ->
                  pguard (frameIdx #== pconstant frameValueList) $
                    pats [1, 2, 3] frameFields $ \case
                      [array, count, memory] -> f popped array count memory
                      _ -> perror
         in pif
              (pbit env cursor)
              ( let Carry held :*: Carry carried = ex.part
                 in plet (pif held carried (pcompile # env.window # env.flatBits # env.flatLength # (pshapeOf # element))) $ \scan ->
                      pscanRun # env.window # (env.flatBits + 7) # scan # cursor #$ plam $ \run after runMemory spent path ->
                        pif
                          (run #== 0)
                          (pdescendList env k ex (cursor + 1) element path)
                          $ withList
                          $ \popped array count memory ->
                            k.next
                              ( ppush
                                  (ppush popped (pconstrOf frameValueRun [pI cursor, pI run, pI spent]))
                                  (pconstrOf frameValueList [element, array, pI (pasInt # count + run), pI (pasInt # memory + runMemory)])
                              )
                                { cursor = after
                                , part = Carry (pconstant True) :*: Carry scan
                                }
              )
              $ withList
              $ \popped array count memory ->
                k.next
                  popped
                    { cursor = cursor + 1
                    , control = pconstFold False count emptyListSummary (pconstrOf 0 [element, array, count, memory])
                    }

{- | @descend@ from bit @cursor@ into a value of type @ty@ along @path@, the
steps of a scan that stopped in it, with @descend_list@ and @node_value@.
Every machine it ends at carries no decoder.
-}
pdescendList :: Env s -> K ListPart s -> Ex ListPart s -> Term s PInteger -> Term s PData -> Term s (PBuiltinList PData) -> Term s PData
pdescendList env k ex cursor ty path =
  plet (plam $ \c m control -> k.next ex {cursor = c, mem = m, control, part = pnoDecoder}) $ \moveTo ->
    plet
      ( pnodeValue
          env
          k
          ex
          moveTo
          -- A unit, or a pair of values no bits encode, never stops a scan;
          -- a bool's scan, one bit, stops only at or past the end of the bits.
          (\_ _ -> perror)
          (\c m -> prefuse env k ex {cursor = c, mem = m} classFlatTruncated c)
      )
      $ \node ->
        pdescend pfixedValue moveTo node # cursor # ex.mem # ty # path
