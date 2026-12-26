{- | The value class of @lib/midgard/script-decode-v1.ak@
(@is_value_control_v1@, @step_value_v1@ with @tick_value_class@): a constant
value decoded in bulk where its bits allow (@tick_value@, @piece@), as one
node otherwise (@node_value@, @descend@), and returned to the frames above it
(@tick_value_return@, @climb@, @ascend@). Every other control stops the
segment.

The machine, its control and its frames are read by position: in a Walk
every machine a staker steps is reachable and every frame it pops was pushed
by a step (C4, @docs/cross-validator-facts.md@). The Bool and type fields of
a popped frame are carried as given where Aiken reads and writes them again,
and the hashes of @hash_constant_value_v1@ are not checked to be 32 bytes:
the type hash is one @tick_types@ pushed and the summary's root one a step
computed.
-}
module Midgard.Lib.ScriptDecode.ValueStep (
  pisValueControl,
  pvalueStep,
  pvalueTick,
  pclimb,
  pvalueOf,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Data (pats, pcaseInt, pcaseList, pconstr, pconstrFields, pconstrOf, pinvert, pnonEmpty, punpair, (#&&), (#||))
import Midgard.Lib.ScriptDecode.Bulk (pnoBits, preadBit)
import Midgard.Lib.ScriptDecode.BulkOnce (ponce)
import Midgard.Lib.ScriptDecode.BulkSummary (plistOfOne, ppairEntry, ppairSummary, pshapeS, psummaryOf, pwithEntry, trueSummary, unitSummary, PSumShape (..))
import Midgard.Lib.ScriptDecode.Exec
import Midgard.Lib.ScriptDecode.Machine (
  controlAssetOuterBit,
  controlConstFold,
  controlFiller,
  controlListBit,
  controlNat,
  controlReturn,
  controlValue,
  controlValueReturn,
 )
import Midgard.Lib.ScriptDecode.Summary (pcborUint)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Local copies of what "Midgard.Lib.ScriptDecode.Exec" does not export, as in
-- "Midgard.Lib.ScriptDecode.ListStep".

-- | @class_bls_constant@.
classBlsConstant :: Integer
classBlsConstant = 14

-- | @FValueList@, @FValueItem@, @FValuePairFirst@, @FValuePairSecond@, @FValueRun@.
frameValueList, frameValueItem, frameValuePairFirst, frameValuePairSecond, frameValueRun :: Integer
frameValueList = 10
frameValueItem = 11
frameValuePairFirst = 12
frameValuePairSecond = 13
frameValueRun = 20

-- | @units_per_tick@, @list_close_units@, @pair_units@.
unitsPerTick, listCloseUnits, pairUnits :: Integer
unitsPerTick = 512
listCloseUnits = 32
pairUnits = 3

bytes :: [Integer] -> ByteString
bytes = BS.pack . fmap fromInteger

-- | @is_value_control_v1@ on a control's index.
pisValueControl :: Term s PInteger -> Term s PBool
pisValueControl idx = idx #== pconstant controlValue #|| idx #== pconstant controlValueReturn

-- | @step_value_v1@.
pvalueStep :: Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
pvalueStep = psegment pvalueTick

pbare :: Integer -> Term s PData
pbare i = pconstant (PD.Constr i [])

-- | The bit at @position@ of the Flat bytes.
pbit :: Env s -> Term s PInteger -> Term s PBool
pbit env position = preadBit # env.window # (env.flatBits + 7 - position)

-- | @tick_value_class@.
pvalueTick :: Tick NoPart s
pvalueTick env k ex idx fields =
  plet (pclimb NoPart env k ex) $ \climb ->
    pif
      (idx #== pconstant controlValue)
      (pnonEmpty fields $ \ty _ -> ptickValue env k ex climb ty)
      ( pif
          (idx #== pconstant controlValueReturn)
          -- `tick_value_return`: `climb` with a whole tick's units, a missing
          -- frame ending the segment where it is. Aiken reads the summary and
          -- memory only when a frame pops (its one use is in that branch).
          (climb # pconstant True # ex.cursor # ex.mem # ex.revealed # ex.hashed # fields # pconstant unitsPerTick)
          (k.finish ex)
      )

-- Returning a value -----------------------------------------------------------

-- | @climb@: whether it is @tick_value_return@'s, the state's cursor, pushed
-- and revealed frames and root below, @CValueReturn@'s fields (the summary
-- and constant memory) and the units.
type PClimb = PBool :--> PInteger :--> PBuiltinList PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PByteString :--> PBuiltinList PData :--> PInteger :--> PData

{- | @climb@ with @ascend@: the decoded value with this summary and constant
memory returned to the frames above it while the units last and the frames
are revealed. @returning@ is @tick_value_return@'s first pop, where a missing
frame leaves the machine as it is (@None@); elsewhere it holds the value
(@CValueReturn@).
-}
pclimb :: Part p => p s -> Env s -> K p s -> Ex p s -> Term s PClimb
pclimb reset env k ex = pfix $ \self -> plam $ \returning c m r h value units ->
  let st = ex {cursor = c, mem = m, revealed = r, hashed = h, part = reset}
   in plet (pdelay (pconstrD controlValueReturn value)) $ \held ->
        pif (units #< 0) (k.next st {control = pforce held}) $
          ppop st (pif returning (k.finish ex) (k.finish st {control = pforce held})) $ \frame p ->
            pats [0, 1] value $ \case
              [s, memoryD] ->
                plet (pasInt # memoryD) $ \memory ->
                  plet (plam $ \c' s' memory' units' -> self # pconstant False # c' # p.mem # p.revealed # p.hashed # pvalueOf s' memory' # units') $ \climb ->
                    -- The state after the pop at another cursor, frames and control.
                    plet (plam $ \c' m' control -> k.next p {cursor = c', mem = m', control}) $ \moveTo ->
                      pascend env c p.mem frame s memoryD memory units climb moveTo
              _ -> perror

-- | @CValueReturn@'s fields.
pvalueOf :: Term s PData -> Term s PInteger -> Term s (PBuiltinList PData)
pvalueOf s memory = pconsBuiltin # s # (pconsBuiltin # pI memory # pcon PNil)

{- | @ascend@ of the value with summary @s@ and constant memory @memory@ (as
given, @memoryD@) to @frame@, popped from the state at bit @c@ whose pushed
frames are now @m@, with @units@ left. @climb@ returns another value from
there, @moveTo@ goes on from there at a cursor, frames and control.
-}
pascend ::
  Env s ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PInteger :--> PData :--> PInteger :--> PInteger :--> PData) ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData) ->
  Term s PData
pascend env c m frame s memoryD memory units climb moveTo =
  let push frame' = pconsBuiltin # frame' # m
   in pconstr frame $ \frameIdx frameFields ->
        pcaseInt frameIdx $
          replicate 9 perror
            <> [ -- FConstant
                 pnonEmpty frameFields $ \typeHash _ ->
                   pats [0, 1] (pconstrFields s) $ \case
                     [root, cborLength] ->
                       moveTo # c # m # pconstrOf controlReturn [pB (pconstantTerm (pasByteStr # typeHash) (pasByteStr # root) (pasInt # cborLength) memory)]
                     _ -> perror
               , -- FValueList
                 pats [0, 1, 2, 3] frameFields $ \case
                   [element, array, countD, totalD] ->
                     plet (pasInt # countD) $ \count ->
                       plet (pasInt # totalD + memory) $ \total ->
                         pif
                           (pconstant listCloseUnits #<= units #&& phave env c 1 #&& pinvert (pbit env c))
                           ( pwithEntry # s #$ plam $ \e sc sd ->
                               plistOfOne e sc sd $ \listSummary root ->
                                 pif
                                   (count #== 0)
                                   (climb # (c + 1) # listSummary # pif (pboolOf array) 1 total # (units - pconstant listCloseUnits))
                                   ( moveTo
                                       # (c + 1)
                                       # m
                                       # pconstrOf
                                         controlConstFold
                                         [ pconstrOf 0 [pfalse, countD, pconstrOf 0 [pB root, pI 1, pI sc, pI sd]]
                                         , pconstrOf 0 [element, array, pI (count + 1), pI total]
                                         ]
                                   )
                           )
                           ( moveTo
                               # c
                               # (pconsBuiltin # pconstrOf frameValueList [element, array, pI (count + 1), pI total] # push (pconstrOf frameValueItem [s]))
                               # pconstrOf controlListBit [element]
                           )
                   _ -> perror
               , perror
               , -- FValuePairFirst
                 pnonEmpty frameFields $ \second _ ->
                   moveTo # c # push (pconstrOf frameValuePairSecond [s, memoryD]) # pconstrOf controlValue [second]
               , -- FValuePairSecond
                 pats [0, 1] frameFields $ \case
                   [first, firstMemory] -> climb # c # (ppairSummary # first # s) # (pasInt # firstMemory + memory) # (units - pconstant pairUnits)
                   _ -> perror
               ]

termDomain, valueDomain :: ByteString
termDomain = "MidgardCekTermNodeV1"
valueDomain = "MidgardCekValueNodeV1"

{- | @hash_constant_term_v1(hash_constant_value_v1(type_hash, root,
cbor_length, root, memory))@. The lengths are serialised as Aiken's
@expect_uint64@ allows them (a negative one or one of @2^64@ fails here too);
the hashes are not checked to be 32 bytes (C4).
-}
pconstantTerm :: Term s PByteString -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString
pconstantTerm typeHash root cborLength memory =
  pblake2b_256
    # ( pconstant (termDomain <> bytes [0x82, 0x04, 0x58, 0x20])
          <> pblake2b_256
            # ( pconstant (valueDomain <> bytes [0x86, 0x00, 0x58, 0x20])
                  <> typeHash
                  <> pconstant (bytes [0x58, 0x20])
                  <> root
                  <> pcborUint # cborLength
                  <> pconstant (bytes [0x58, 0x20])
                  <> root
                  <> pcborUint # memory
              )
      )

-- Decoding a value ------------------------------------------------------------

{- | @tick_value@ with @piece@: the value of @ty@ at the cursor in bulk with a
whole tick's units, a pair component by component; the first component that
does not decode here goes on as one node under the frames of the pairs it is
in, or, when the decode began at the value with a whole tick's units
(@full@), from where its decode stopped.
-}
ptickValue :: Env s -> K NoPart s -> Ex NoPart s -> Term s PClimb -> Term s PData -> Term s PData
ptickValue env k ex climb topTy =
  plet (plam $ \c m control -> k.next ex {cursor = c, mem = m, control, part = NoPart}) $ \moveTo ->
    plet (pnodeValue env k ex moveTo) $ \node ->
      plet (ponce # env.window # env.flatBits) $ \once ->
        ( pfix $ \piece -> plam $ \c ty shape units full m ok ->
            plet (pdelay (node # c # m # ty)) $ \asNode ->
              plet
                ( plam $ \s ->
                    once
                      # s
                      # c
                      # c
                      # units
                      # ok
                      # plam (\path -> pif full (pdescend pfixedValueS moveTo node # c # m # ty # path) (pforce asNode))
                )
                $ \general ->
                  pif (units #< 0) (pforce asNode) $
                    -- `leaf_v1` from the cursor.
                    ( pfix $ \leaf -> plam $ \s position ->
                        pmatch s $ \case
                          PFixedS e cb d mm -> ok # position # e # cb # d # mm # units
                          PBitS zero one ->
                            pif (env.flatBits #<= position) (pforce asNode) $
                              leaf # pif (pbit env position) one zero # (position + 1)
                          PPairS firstShape secondShape _ ->
                            pats [0, 1] (pconstrFields ty) $ \case
                              [first, second] ->
                                piece
                                  # c
                                  # first
                                  # firstShape
                                  # (units - pconstant pairUnits)
                                  # full
                                  # (pconsBuiltin # pconstrOf frameValuePairFirst [second] # m)
                                  # plam
                                    ( \middle a ac ad am left ->
                                        piece
                                          # middle
                                          # second
                                          # secondShape
                                          # left
                                          # pconstant False
                                          # (pconsBuiltin # pconstrOf frameValuePairSecond [psummaryOf a ac ad, pI am] # m)
                                          # plam
                                            ( \after b bc bd bm rest ->
                                                plet (ac + bc) $ \payload ->
                                                  plet (ad + bd) $ \d ->
                                                    ok # after # (ppairEntry # a # b # payload # d) # (4 + payload) # (4 + d) # (am + bm) # rest
                                            )
                                    )
                              _ -> perror
                          PIntegerS -> general # s
                          PBytesS -> general # s
                          PStringS -> general # s
                          PValueS -> general # s
                          PListS {} -> general # s
                          PWrapS {} -> general # s
                          PStopS -> general # s
                    )
                      # shape
                      # c
        )
          # ex.cursor
          # topTy
          # (pshapeS # topTy)
          # pconstant unitsPerTick
          # pconstant True
          # ex.mem
          # plam (\after e c d memory left -> climb # pconstant False # after # ex.mem # ex.revealed # ex.hashed # pvalueOf (psummaryOf e c d) memory # left)

{- | @fixed_value@ of a type no bits encode (@no_bits@): the summary and
constant memory of its fixed shape, as a pair of @Data@.
-}
pfixedValueS :: Term s (PData :--> PBuiltinPair PData PData)
pfixedValueS = phoistAcyclic $ plam $ \ty ->
  pmatch (pshapeS # ty) $ \case
    PFixedS e c d m -> pmkPair # psummaryOf e c d # pI m
    _ -> perror

-- | @descend@ with @descend_list@ over a given @fixedValue@, @moveTo@ and @node@.
pdescend ::
  Term s (PData :--> PBuiltinPair PData PData) ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData) ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData) ->
  Term s (PInteger :--> PBuiltinList PData :--> PData :--> PBuiltinList PData :--> PData)
pdescend fixedValue moveTo node =
  pfix $ \self -> plam $ \c m ty path ->
    pconstr ty $ \tag tyFields ->
      let push frame = pconsBuiltin # frame # m
          -- `descend_list`: the frames of the list the path is in, its
          -- decoded elements as a run, then on down or at its cons bit.
          list = pnonEmpty tyFields $ \e _ ->
            pcaseList path (node # c # m # ty) $ \step rest ->
              pconstr step $ \stepTag stepFields ->
                pif
                  (stepTag #== 0)
                  ( pats [0, 1, 2, 3] stepFields $ \case
                      [count, memory, units, atD] ->
                        plet (pconsBuiltin # pconstrOf frameValueList [e, pbool (tag #== 11), count, memory] # pif (0 #< pasInt # count) (push (pconstrOf frameValueRun [pI c, count, units])) m) $ \held ->
                          plet (pasInt # atD) $ \at ->
                            pcaseList rest (moveTo # at # held # pconstrOf controlListBit [e]) (\_ _ -> self # (at + 1) # held # e # rest)
                      _ -> perror
                  )
                  (node # c # m # ty)
       in pif (tag #== 5 #|| tag #== 11) list $
            pif
              (tag #== 6)
              -- The pair's components no bits encode, then the path.
              ( pats [0, 1] tyFields $ \case
                  [a, b] ->
                    pif (pnoBits # a) (punpair (fixedValue # a) $ \s memory -> self # c # push (pconstrOf frameValuePairSecond [s, memory]) # b # path) $
                      pif (pnoBits # b) (self # c # push (pconstrOf frameValuePairFirst [b]) # a # path) $
                        pcaseList path (node # c # m # ty) $ \step rest ->
                          pconstr step $ \stepTag _ ->
                            pif (stepTag #== 1) (self # c # push (pconstrOf frameValuePairFirst [b]) # a # rest) (node # c # m # ty)
                  _ -> perror
              )
              (node # c # m # ty)

-- | @node_value@: one node of a value of @ty@ at @cursor@ over @mem@.
pnodeValue :: Env s -> K p s -> Ex p s -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData) -> Term s (PInteger :--> PBuiltinList PData :--> PData :--> PData)
pnodeValue env k ex moveTo = plam $ \c m ty ->
  pconstr ty $ \tag tyFields ->
    let push frame = pconsBuiltin # frame # m
        refuse cls = prefuse env k ex {cursor = c, mem = m} cls c
     in -- Each is written once and taken at two or more indices.
        plet (pdelay (refuse classBlsConstant)) $ \bls ->
          plet (pdelay (pnonEmpty tyFields $ \e _ -> moveTo # c # push (pconstrOf frameValueList [e, pbool (tag #== 11), pI 0, pI 0]) # pconstrOf controlListBit [e])) $ \list ->
            pif (12 #< tag) (pforce bls) $
              pcaseInt
                tag
                [ moveTo # c # m # pconstrOf controlNat [pbare 1, pI c, pI 0, pI 0, pI 1, pfalse]
                , moveTo # c # m # pconstant (PD.Constr controlFiller [PD.Constr 0 []])
                , moveTo # c # m # pconstant (PD.Constr controlFiller [PD.Constr 1 []])
                , moveTo # c # m # pconstant (PD.Constr controlValueReturn [unitSummary, PD.I 1])
                , pif
                    (phave env c 1)
                    (moveTo # (c + 1) # m # pconstrOf controlValueReturn [pif (pbit env c) (pconstant trueSummary) (pconstant unitSummary), pI 1])
                    (refuse classFlatTruncated)
                , pforce list
                , pats [0, 1] tyFields $ \case
                    [a, b] -> moveTo # c # push (pconstrOf frameValuePairFirst [b]) # pconstrOf controlValue [a]
                    _ -> perror
                , moveTo # c # m # pconstant (PD.Constr controlFiller [PD.Constr 4 []])
                , pforce bls
                , pforce bls
                , pforce bls
                , pforce list
                , moveTo # c # push (pconstant (PD.Constr frameAssetOuter [PD.I 0, PD.Constr 1 [], PD.Constr 0 [], PD.I 0])) # pbare controlAssetOuterBit
                ]
