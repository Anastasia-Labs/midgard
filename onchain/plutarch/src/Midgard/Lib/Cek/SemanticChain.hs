{- | CEK semantic-chain, core/selection witness decoders, and selection yield
dispatcher (K158 — part 1 of 2 of the remaining CEK staged & chain kernels):

* @onchain/aiken/lib/midgard/cek-semantic-chain.ak@ (100% — 352 lines):
  'pwitnessIsBound', 'pcontinueCore', 'pcoreGroup', 'pdecodeBuiltinSuccess',
  'psemanticGroup', 'psemanticItem', 'pmapItem', 'pcontinueLoop';
* @onchain/aiken/lib/midgard/cek-core-witness.ak@ (100% — 84 lines):
  'pdecodeCompute';
* @onchain/aiken/lib/midgard/cek-selection-witness.ak@ (100% — 53 lines):
  'pdecodeSelectionAuxiliary';
* @onchain/aiken/lib/midgard/cek-selection-yield.ak@ (100% — 58 lines):
  'authenticateRole', 'successorRole', 'puniqueSelectionDispatch'.

Invariants & design notes:

* **D2 (same-name sibling-thread uniqueness)**: both 'pcontinueCore' and
  'pcontinueLoop' route through 'Midgard.FaultProof.Thread.pthreadInput',
  enforcing that no second input holds a thread token with the same name
  (which Aiken's @common.continue_validation_trace@ omits).
* **L10 (unique spend redeemer per output reference)**:
  'puniqueSelectionDispatch' reuses
  'Midgard.FaultProof.ValidationTrace.Yields.puniquePhaseADispatch', stopping
  at the first matching @Spend(output_reference)@ entry in @tx.redeemers@.
* **Zero-reallocation witness validation**: 'pdecodeCompute' and
  'pdecodeSelectionAuxiliary' enforce every constructor tag, exact arity, and
  field type check of their Aiken decoders via 'pevaluated' and return the
  validated @Data@ unchanged without reallocating the outer constructor.
* **D1**: on-chain readers ('pcontinueCore', 'pcontinueLoop',
  'puniqueSelectionDispatch') read typed ledger/thread records by position;
  untrusted redeemer witness decoders ('pdecodeCompute',
  'pdecodeSelectionAuxiliary', 'pdecodeBuiltinSuccess') validate every field.
-}
module Midgard.Lib.Cek.SemanticChain (
  -- * CEK semantic chain (@cek_semantic_chain@)
  pwitnessIsBound,
  pcontinueCoreUnpacked,
  pcoreGroup,
  pcoreGroupV2,
  pdecodeBuiltinSuccess,
  psemanticGroup,
  psemanticGroupV2,
  psemanticItem,
  psemanticItemFast,
  pmapItem,
  pmapItemFast,
  pcontinueLoopUnpacked,

  -- * Core & selection witness decoders (@cek_core_witness@, @cek_selection_witness@)
  pdecodeCompute,
  pdecodeSelectionAuxiliary,

  -- * Selection yield dispatcher (@cek_selection_yield@)
  authenticateRole,
  successorRole,
  puniqueSelectionDispatch,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.Thread (Mover (ProverOnly))
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueValidationTraceUnpacked,
 )
import Midgard.FaultProof.ValidationTrace.Yields (puniquePhaseADispatch)
import Midgard.Lib.Context (pscriptHashOf)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Role constants (@cek_selection_yield@) ---------------------------------------

authenticateRole :: ByteString
authenticateRole = "V1VtCekSelAuthYield"

successorRole :: ByteString
successorRole = "V1VtCekSelSuccYield"

-- Primitive validation helpers -------------------------------------------------

pvalidInt :: Term s PData -> Term s a -> Term s a
pvalidInt d = pevaluated (pasInt # d)

pvalidBytes :: Term s PData -> Term s a -> Term s a
pvalidBytes d = pevaluated (pasByteStr # d)

pvalidBytesList :: Term s (PData :--> PUnit)
pvalidBytesList = phoistAcyclic $ plam $ \xs ->
  ( pfix $ \self -> plam $ \ys ->
      pcaseList ys (pconstant ()) $ \h t ->
        pvalidBytes h (self # t)
  )
    # (pasList # xs)

pvalidDataSummary :: Term s (PData :--> PUnit)
pvalidDataSummary = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [rD, clD, mD] -> \more ->
          pnoMore more $ pvalidBytes rD $ pvalidInt clD $ pvalidInt mD (pconstant ())
        _ -> \_ -> perror

pvalidValueWitness :: Term s (PData :--> PUnit)
pvalidValueWitness = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pcaseInt
      tag
      [ -- 0: ConstantValue(ConstantWitnessV1 { type_cbor, payload_cbor })
        pnonEmpty fs $ \cw more ->
          pnoMore more $
            pconstr cw $ \ct cfs ->
              pguard (ct #== 0) $
                pfieldsN 2 cfs $ \case
                  [tD, pD] -> \cm -> pnoMore cm $ pvalidBytes tD $ pvalidBytes pD (pconstant ())
                  _ -> \_ -> perror
      , -- 1: SemanticConstantValue { type_cbor, payload: DataSummaryV1, memory }
        pfieldsN 3 fs $ \case
          [tD, pD, mD] -> \more ->
            pnoMore more $ pvalidBytes tD $ pevaluated (pvalidDataSummary # pD) $ pvalidInt mD (pconstant ())
          _ -> \_ -> perror
      , -- 2: OpaqueValue(ByteArray)
        pnonEmpty fs $ \bD more -> pnoMore more $ pvalidBytes bD (pconstant ())
      , -- 3: BlsMillerLoopValue(ByteArray)
        pnonEmpty fs $ \bD more -> pnoMore more $ pvalidBytes bD (pconstant ())
      ]

pvalidValueWitnessList :: Term s (PData :--> PUnit)
pvalidValueWitnessList = phoistAcyclic $ plam $ \xs ->
  ( pfix $ \self -> plam $ \ys ->
      pcaseList ys (pconstant ()) $ \h t ->
        pevaluated (pvalidValueWitness # h) (self # t)
  )
    # (pasList # xs)

-- Validation-trace continuation (@ProverOnly@ + @inputHash@ for @continue_loop@) -

pcontinueCoreTraceUnpacked ::
  Env ->
  Term
    s
    ( PByteString
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PBuiltinList PData
        :--> (PByteString :--> PByteString :--> PData :--> PBool)
        :--> PBool
    )
pcontinueCoreTraceUnpacked env = phoistAcyclic $ plam $ \threadPolicy proverD expiryHeaderD inputIndex outputIndex ownOutRef txFields k ->
  pcontinueValidationTraceUnpacked env ProverOnly threadPolicy proverD expiryHeaderD inputIndex outputIndex ownOutRef txFields $ \inAddr _ _ outHash outState ->
    k # pscriptHashOf inAddr # outHash # outState

-- CEK semantic chain (@cek_semantic_chain@) ------------------------------------

-- | @cek_semantic_chain.witness_is_bound(bound, witness)@.
pwitnessIsBound :: Term s (PData :--> PData :--> PBool)
pwitnessIsBound = plam $ \bound witness ->
  pblake2b_256 # (pserialiseData # witness) #== (pasByteStr # pat 3 (pconstrFields bound))

-- | @cek_semantic_chain.continue_core@ taking already-unpacked @(proverD, expiryHeaderD, bound)@
-- from 'pwithVtSpendUnpacked' (zero re-unpack of @StepDatum@).
pcontinueCoreUnpacked ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pcontinueCoreUnpacked env nextScriptHash threadPolicy proverD expiryHeaderD bound action expectedProgress nextFacts ownOutRef txFields =
  pfieldsN 8 (pconstrFields bound) $ \case
    [f0, f1, f2, f3, f4, f5, progD, _] -> \_ ->
      plet (pasInt # progD) $ \prog ->
        pguard (prog #== expectedProgress) $
          pfieldsN 3 (pconstrFields action) $ \case
            [inIdxD, outIdxD, witness] -> \_ ->
              pguard (pblake2b_256 # (pserialiseData # witness) #== pasByteStr # f3) $
                plet (pconstrOf 0 [f0, f1, f2, f3, f4, f5, pI (prog + 1), nextFacts]) $ \nextBound ->
                  pcontinueCoreTraceUnpacked env
                    # threadPolicy
                    # proverD
                    # expiryHeaderD
                    # (pasInt # inIdxD)
                    # (pasInt # outIdxD)
                    # ownOutRef
                    # txFields
                    # plam (\_ outHash outState -> outHash #== nextScriptHash #&& outState #== nextBound)
            _ -> \_ -> perror
    _ -> \_ -> perror

coreGroupWith :: Bool -> Term s (PInteger :--> PData :--> PInteger)
coreGroupWith extended = phoistAcyclic $ plam $ \mode witness ->
  pconstr witness $ \arm fs ->
    pcaseInt
      mode
      [ -- 0: mode_compute
        pguard ((0 #<= arm #&& arm #<= 10) #|| arm #== 40) 0
      , -- 1: mode_return
        pif
          (arm #== 41)
          ( if extended
              then
                pcaseList
                  fs
                  11
                  ( \_ rest ->
                      pcaseList
                        rest
                        11
                        ( \mat _ ->
                            pconstr mat (\mt _ -> pcaseInt mt [11, 15])
                        )
                  )
              else 11
          )
          (pguard (13 #<= arm #&& arm #<= 27) 1)
      , -- 2: mode_lookup
        pguard (arm #== 11 #|| arm #== 12) 1
      , -- 3: mode_builtin
        pif
          (30 #<= arm #&& arm #<= 39)
          ( pcaseInt
              (arm - 30)
              [ -- 30: ExecuteBuiltinDirect
                pfieldsN 3 fs $ \case
                  [tagD, _, _] -> \more ->
                    pnoMore more $
                      plet (pasInt # tagD) $ \tag ->
                        pif
                          (86 #< tag)
                          13
                          (pif (29 #<= tag #&& tag #<= 69 #&& tag #/= 52 #&& tag #/= 53) 4 3)
                  _ -> \_ -> perror
              , 5 -- 31: ExecuteBuiltinSemantic
              , 6 -- 32: StartBuiltinMapConversion
              , perror -- 33
              , perror -- 34
              , perror -- 35
              , 7 -- 36: ExecuteBuiltinSemanticFailure
              , -- 37: ExecuteBuiltinBlsFinal (direct <=20 leaves -> 8; staged Constr 2 [] -> 16)
                if extended
                  then
                    pfieldsN 5 fs $ \case
                      [_, _, lD, rD, _] -> \more ->
                        pnoMore more $
                          pconstr lD $ \lt lfs ->
                            pif
                              (lt #== 2)
                              ( pnoMore lfs $
                                  pconstr rD $ \rt rfs ->
                                    pguard (rt #== 2) (pnoMore rfs 16)
                              )
                              8
                      _ -> \_ -> perror
                  else 8
              , -- 38: ExecuteBuiltinFailure
                pfieldsN 2 fs $ \case
                  [tagD, _] -> \more ->
                    pnoMore more $
                      plet (pasInt # tagD) $ \tag ->
                        pif
                          (tag #== 59 #|| tag #== 66)
                          12
                          (pif (86 #< tag) 14 9)
                  _ -> \_ -> perror
              , 10 -- 39: ExecuteBuiltinTypeFailure
              ]
          )
          perror
      , perror -- 4: mode_halt_success
      , perror -- 5: mode_halt_error
      , -- 6: mode_case_select
        pguard (arm #== 28) 1
      , -- 7: mode_case_apply
        pguard (arm #== 29) 1
      , -- 8: mode_semantic_builtin
        pguard (33 #<= arm #&& arm #<= 35) 2
      ]

-- | @cek_semantic_chain.core_group(mode, witness)@.
pcoreGroup :: Term s (PInteger :--> PData :--> PInteger)
pcoreGroup = coreGroupWith False

{- | Validator-internal @core_group(mode, witness)@ extending 'pcoreGroup' so
@ReturnCaseConstant@ (mode 1, arm 41) routes @material = Constr 1 []@ to
group 15 (@cek_core_semantic_memory_loop@) while keeping empty or
@Constr 0 [...]@ material on group 11 (@cek_core_arm_case_constant@).
-}
pcoreGroupV2 :: Term s (PInteger :--> PData :--> PInteger)
pcoreGroupV2 = coreGroupWith True

-- | @cek_semantic_chain.decode_builtin_success(arm, raw)@.
pdecodeBuiltinSuccess :: Term s (PInteger :--> PData :--> PData)
pdecodeBuiltinSuccess = phoistAcyclic $ plam $ \arm raw ->
  pfieldsN 3 (pconstrFields raw) $ \case
    [tagD, argsD, resD] -> \rest ->
      plet
        ( pcaseList
            rest
            (pguard (arm #== 30) (pconstant (Constr 0 [])))
            ( \mat more ->
                pnoMore more $
                  pguard (arm #== 31 #|| arm #== 32) mat
            )
        )
        $ \mat ->
          pvalidInt tagD $
            pevaluated (pvalidValueWitnessList # argsD) $
              pevaluated (pvalidValueWitness # resD) $
                pconstrOf 0 [tagD, argsD, resD, mat]
    _ -> \_ -> perror

-- | @cek_semantic_chain.semantic_group(tag)@.
psemanticGroup :: Term s (PInteger :--> PInteger)
psemanticGroup = phoistAcyclic $ plam $ \tag ->
  pif
    (tag #< 29)
    ( pif
        (tag #< 10)
        ( pguard (0 #<= tag) $
            pif (2 #<= tag #&& tag #<= 6) 9 8
        )
        (pguard (tag #<= 25) 7)
    )
    ( pif
        (tag #<= 51)
        ( pcaseInt
            (tag - 29)
            [ 0 -- 29
            , 0 -- 30
            , 1 -- 31
            , 1 -- 32
            , 2 -- 33
            , 2 -- 34
            , 1 -- 35
            , 3 -- 36
            , 4 -- 37
            , perror -- 38
            , 5 -- 39
            , 5 -- 40
            , 5 -- 41
            , 4 -- 42
            , perror -- 43
            , 5 -- 44
            , 5 -- 45
            , 5 -- 46
            , 6 -- 47
            , 6 -- 48
            , 6 -- 49
            , 6 -- 50
            , 10 -- 51
            ]
        )
        ( pif
            (tag #== 53)
            7
            ( pguard (71 #<= tag #&& tag #<= 86) $
                pcaseInt
                  (tag - 71)
                  [ 7 -- 71
                  , 7 -- 72
                  , 11 -- 73
                  , 11 -- 74
                  , 7 -- 75
                  , 7 -- 76
                  , 7 -- 77
                  , 7 -- 78
                  , 7 -- 79
                  , 12 -- 80
                  , perror -- 81
                  , 11 -- 82
                  , 11 -- 83
                  , 7 -- 84
                  , 7 -- 85
                  , 7 -- 86
                  ]
            )
        )
    )

{- | Validator-internal @semantic_group(tag)@ extending 'psemanticGroup' with
O(1) semantic routes (@trace@ 28 -> 3, @lengthOfArray@ 89 -> 2,
@listToArray@ 90 -> 2, @valueData@ 98 -> 5) and Wave-5 PV11 multi-step loop
slots (@92, 93@ -> 13 @cek_core_staged_msm_loop@; @88, 91@ -> 14
@cek_core_staged_pv11_seq_loop@; @94, 95, 100@ -> 15
@cek_core_staged_pv11_value_coin_loop@; @87@ -> 16 @cek_core_staged_expmod_gcd@;
@96, 97, 99@ -> 17 @cek_core_staged_pv11_value_map_loop@), with zero extra
branches on existing hot tags.
-}
psemanticGroupV2 :: Term s (PInteger :--> PInteger)
psemanticGroupV2 = phoistAcyclic $ plam $ \tag ->
  pif
    (tag #< 29)
    ( pif
        (tag #< 10)
        ( pguard (0 #<= tag) $
            pif (2 #<= tag #&& tag #<= 6) 9 8
        )
        (pif (tag #<= 25) 7 (pguard (tag #== 28) 3))
    )
    ( pif
        (tag #<= 51)
        ( pcaseInt
            (tag - 29)
            [ 0 -- 29
            , 0 -- 30
            , 1 -- 31
            , 1 -- 32
            , 2 -- 33
            , 2 -- 34
            , 1 -- 35
            , 3 -- 36
            , 4 -- 37
            , perror -- 38
            , 5 -- 39
            , 5 -- 40
            , 5 -- 41
            , 4 -- 42
            , perror -- 43
            , 5 -- 44
            , 5 -- 45
            , 5 -- 46
            , 6 -- 47
            , 6 -- 48
            , 6 -- 49
            , 6 -- 50
            , 10 -- 51
            ]
        )
        ( pif
            (tag #== 53 #|| tag #== 60 #|| tag #== 67)
            7
            ( pif
                (71 #<= tag #&& tag #<= 86)
                ( pcaseInt
                    (tag - 71)
                    [ 7 -- 71
                    , 7 -- 72
                    , 11 -- 73
                    , 11 -- 74
                    , 7 -- 75
                    , 7 -- 76
                    , 7 -- 77
                    , 7 -- 78
                    , 7 -- 79
                    , 12 -- 80
                    , perror -- 81
                    , 11 -- 82
                    , 11 -- 83
                    , 7 -- 84
                    , 7 -- 85
                    , 7 -- 86
                    ]
                )
                ( pguard (87 #<= tag) $
                    pcaseInt
                      (tag - 87)
                      [ 16 -- 87 expModInteger (cek_core_staged_expmod_gcd)
                      , 14 -- 88 dropList (cek_core_staged_pv11_seq_loop)
                      , 2 -- 89 lengthOfArray (O(1) cek_core_semantic_list_select)
                      , 2 -- 90 listToArray (O(1) cek_core_semantic_list_select)
                      , 14 -- 91 indexArray (cek_core_staged_pv11_seq_loop)
                      , 13 -- 92 G1_multiScalarMul (cek_core_staged_msm_loop)
                      , 13 -- 93 G2_multiScalarMul (cek_core_staged_msm_loop)
                      , 15 -- 94 insertCoin (cek_core_staged_pv11_value_coin_loop)
                      , 15 -- 95 lookupCoin (cek_core_staged_pv11_value_coin_loop)
                      , 17 -- 96 unionValue (cek_core_staged_pv11_value_map_loop)
                      , 17 -- 97 valueContains (cek_core_staged_pv11_value_map_loop)
                      , 5 -- 98 valueData (O(1) cek_core_semantic_data_scalar)
                      , 17 -- 99 unValueData (cek_core_staged_pv11_value_map_loop)
                      , 15 -- 100 scaleValue (cek_core_staged_pv11_value_coin_loop)
                      ]
                )
            )
        )
    )

-- | @cek_semantic_chain.semantic_item(bound, witness)@.
psemanticItem :: Term s (PData :--> PData :--> PData)
psemanticItem = phoistAcyclic $ plam $ \bound witness ->
  pats [4, 7] (pconstrFields bound) $ \case
    [armD, factsD] ->
      plet (pdecodeBuiltinSuccess # (pasInt # armD) # witness) $ \raw ->
        pconstr factsD $ \fTag fFs ->
          pguard (fTag #== 0) $
            pfieldsN 3 fFs $ \case
              [rootsD, argsD, resD] -> \more ->
                pnoMore more $
                  pconstr rootsD $ \rTag rFs ->
                    pguard (rTag #== 0) $
                      pfieldsN 4 rFs $ \case
                        [arD, acD, rrD, brD] -> \rm ->
                          pnoMore rm $
                            pvalidBytes arD $
                              pvalidInt acD $
                                pvalidBytes rrD $
                                  pvalidBytes brD $
                                    pevaluated (pvalidValueWitnessList # argsD) $
                                      pevaluated (pvalidValueWitness # resD) $
                                        pats [0, 3] (pconstrFields raw) $ \case
                                          [tagD, matD] -> pconstrOf 0 [tagD, argsD, resD, matD]
                                          _ -> perror
                        _ -> \_ -> perror
              _ -> \_ -> perror
    _ -> perror

-- | Validator-internal @semantic_item@ for @cek_core_semantic_*@ (progress 3):
-- reads @tag@ and @material@ from the already-bound witness and compacted
-- @(arguments, result)@ directly from trusted on-chain @bound.facts@, avoiding
-- redundant @pvalidValueWitness*@ walks and 4-field constructor allocation.
psemanticItemFast ::
  Term s PData ->
  Term s PData ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
psemanticItemFast bound witness k =
  pats [4, 7] (pconstrFields bound) $ \case
    [armD, factsD] ->
      pfieldsN 3 (pconstrFields witness) $ \case
        [tagD, _, _] -> \rest ->
          pnonEmpty rest $ \matD moreW ->
            pnoMore moreW $
              pguard (plet (pasInt # armD) (\arm -> arm #== 31 #|| arm #== 32)) $
                pconstr factsD $ \fTag fFs ->
                  pguard (fTag #== 0) $
                    pfieldsN 3 fFs $ \case
                      [_, argsD, resD] -> \moreF ->
                        pnoMore moreF (k (pasInt # tagD) (pasList # argsD) resD matD)
                      _ -> \_ -> perror
        _ -> \_ -> perror
    _ -> perror

-- | @cek_semantic_chain.map_item(bound, witness)@.
pmapItem :: Term s (PData :--> PData :--> PData)
pmapItem = phoistAcyclic $ plam $ \bound witness ->
  pats [4, 7] (pconstrFields bound) $ \case
    [armD, factsD] ->
      plet (pdecodeBuiltinSuccess # (pasInt # armD) # witness) $ \raw ->
        pconstr factsD $ \fTag fFs ->
          pguard (fTag #== 0) $
            pfieldsN 3 fFs $ \case
              [argsD, resD, _] -> \more ->
                pnoMore more $
                  pevaluated (pvalidValueWitnessList # argsD) $
                    pevaluated (pvalidValueWitness # resD) $
                      pats [0, 3] (pconstrFields raw) $ \case
                        [tagD, matD] -> pconstrOf 0 [tagD, argsD, resD, matD]
                        _ -> perror
              _ -> \_ -> perror
    _ -> perror

-- | CPS validator specialization of 'pmapItem': reads @tag@ and @material@ from
-- the already-bound witness and compacted @(arguments, result)@ directly from
-- trusted on-chain @bound.facts@ without redundant @pvalidValueWitness*@ walks
-- or 4-field constructor allocation.
pmapItemFast ::
  Term s PData ->
  Term s PData ->
  (Term s PInteger -> Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pmapItemFast bound witness k =
  pats [4, 7] (pconstrFields bound) $ \case
    [armD, factsD] ->
      pfieldsN 3 (pconstrFields witness) $ \case
        [tagD, _, _] -> \rest ->
          pnonEmpty rest $ \matD moreW ->
            pnoMore moreW $
              pguard (plet (pasInt # armD) (\arm -> arm #== 31 #|| arm #== 32)) $
                pconstr factsD $ \fTag fFs ->
                  pguard (fTag #== 0) $
                    pfieldsN 3 fFs $ \case
                      [argsD, resD, thirdD] -> \moreF ->
                        pnoMore moreF (k (pasInt # tagD) argsD resD matD thirdD)
                      _ -> \_ -> perror
        _ -> \_ -> perror
    _ -> perror

-- | @cek_semantic_chain.continue_loop@ taking already-unpacked @(proverD, expiryHeaderD, bound)@
-- from 'pwithVtSpendUnpacked' (zero re-unpack of @StepDatum@).
pcontinueLoopUnpacked ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s (PMaybe (PPair PInteger PData)) -> Term s PInteger -> Term s (PMaybe PData)) ->
  Term s PBool
pcontinueLoopUnpacked env nextScriptHash threadPolicy proverD expiryHeaderD bound action expectedProgress ownOutRef txFields advance =
  pfieldsN 4 (pconstrFields action) $ \case
    [inIdxD, outIdxD, witness, endD] -> \_ ->
      pfieldsN 8 (pconstrFields bound) $ \case
        [f0, f1, f2, f3, f4, f5, progD, factsD] -> \_ ->
          plet (pasInt # endD) $ \end ->
            let run inner from =
                  pmatch (advance inner from end) $ \case
                    PNothing ->
                      plet (pasInt # progD) $ \prog ->
                        pguard (prog #== expectedProgress) $
                          pguard (pblake2b_256 # (pserialiseData # witness) #== pasByteStr # f3) $
                            plet (pconstrOf 0 [f0, f1, f2, f3, f4, f5, pI (prog + 1), inner]) $ \nextBound ->
                              pcontinueCoreTraceUnpacked env
                                # threadPolicy
                                # proverD
                                # expiryHeaderD
                                # (pasInt # inIdxD)
                                # (pasInt # outIdxD)
                                # ownOutRef
                                # txFields
                                # plam (\_ outHash outState -> outHash #== nextScriptHash #&& outState #== nextBound)
                    PJust nextState ->
                      pguard (pasInt # progD #== expectedProgress) $
                        pguard (pblake2b_256 # (pserialiseData # witness) #== pasByteStr # f3) $
                          plet
                            (pconstrOf 0 [f0, f1, f2, f3, f4, f5, progD, pconstrOf 1 [inner, pI end, nextState]])
                            $ \nextBound ->
                              pcontinueCoreTraceUnpacked env
                                # threadPolicy
                                # proverD
                                # expiryHeaderD
                                # (pasInt # inIdxD)
                                # (pasInt # outIdxD)
                                # ownOutRef
                                # txFields
                                # plam (\inHash outHash outState -> outHash #== inHash #&& outState #== nextBound)
             in pconstr factsD $ \ctor ffs ->
                  pif
                    (ctor #== 1)
                    ( pfieldsN 3 ffs $ \case
                        [inner, cursorD, st] -> \more ->
                          pnoMore more $
                            run inner (pcon (PJust (pcon (PPair (pasInt # cursorD) st))))
                        _ -> \_ -> perror
                    )
                    (run factsD (pcon PNothing))
        _ -> \_ -> perror
    _ -> \_ -> perror

-- Core witness decoder (@cek_core_witness@) ------------------------------------

-- | @cek_core_witness.decode_compute(raw)@.
pdecodeCompute :: Term s (PData :--> PData)
pdecodeCompute = phoistAcyclic $ plam $ \raw ->
  pconstr raw $ \tag fs ->
    let oneInt = pnonEmpty fs $ \a m -> pnoMore m $ pvalidInt a raw
        oneBytes = pnonEmpty fs $ \a m -> pnoMore m $ pvalidBytes a raw
     in pif
          (tag #== 40)
          oneBytes
          ( pcaseInt
              tag
              [ oneInt -- 0: ComputeVariable { index }
              , oneBytes -- 1: ComputeConstant { value_root }
              , oneBytes -- 2: ComputeLambda { body }
              , oneBytes -- 3: ComputeDelay { body }
              , -- 4: ComputeApplication { function, argument }
                pfieldsN 2 fs $ \case
                  [fD, aD] -> \m -> pnoMore m $ pvalidBytes fD $ pvalidBytes aD raw
                  _ -> \_ -> perror
              , oneBytes -- 5: ComputeForce { term }
              , pnoMore fs raw -- 6: ComputeError
              , oneInt -- 7: ComputeBuiltin { tag }
              , oneInt -- 8: ComputeConstrEmpty { tag }
              , -- 9: ComputeConstrNonEmpty { tag, terms_count, first_term, remaining_terms_root }
                pfieldsN 4 fs $ \case
                  [tD, cD, fD, rD] -> \m ->
                    pnoMore m $ pvalidInt tD $ pvalidInt cD $ pvalidBytes fD $ pvalidBytes rD raw
                  _ -> \_ -> perror
              , -- 10: ComputeCase { scrutinee, branches_count, branches_root }
                pfieldsN 3 fs $ \case
                  [sD, cD, rD] -> \m ->
                    pnoMore m $ pvalidBytes sD $ pvalidInt cD $ pvalidBytes rD raw
                  _ -> \_ -> perror
              ]
          )

-- Selection witness decoder (@cek_selection_witness@) --------------------------

pvalidFrontierPeaks :: Term s (PData :--> PUnit)
pvalidFrontierPeaks = phoistAcyclic $ plam $ \xs ->
  ( pfix $ \self -> plam $ \ys ->
      pcaseList ys (pconstant ()) $ \h t ->
        pconstr h $ \pt pfs ->
          pguard (pt #== 0) $
            pfieldsN 2 pfs $ \case
              [htD, hashD] -> \pm -> pnoMore pm $ pvalidInt htD $ pvalidBytes hashD (self # t)
              _ -> \_ -> perror
  )
    # (pasList # xs)

pvalidChunkProof :: Term s (PData :--> PUnit)
pvalidChunkProof = phoistAcyclic $ plam $ \cp ->
  pconstr cp $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 8 fs $ \case
        [vD, fiD, iiD, tlD, ciD, chD, frD, sibD] -> \more ->
          pnoMore more $
            pvalidInt vD $
              pvalidInt fiD $
                pvalidInt iiD $
                  pvalidInt tlD $
                    pvalidInt ciD $
                      pvalidBytes chD $
                        pevaluated (pvalidFrontierPeaks # frD) $
                          pevaluated (pvalidBytesList # sibD) (pconstant ())
        _ -> \_ -> perror

-- | @cek_selection_witness.decode_selection_auxiliary(data)@.
pdecodeSelectionAuxiliary :: Term s (PData :--> PData)
pdecodeSelectionAuxiliary = phoistAcyclic $ plam $ \raw ->
  pconstr raw $ \tag fs ->
    pguard (tag #== 11) $
      pfieldsN 16 fs $ \case
        [eiD, ltD, pkD, piD, shD, subD, psD, siD, okD, skD, stlD, sicD, ssD, rlD, esD, fcpD] -> \more ->
          pnoMore more $
            pvalidInt eiD $
              pvalidInt ltD $
                pvalidInt pkD $
                  pvalidInt piD $
                    pvalidBytes shD $
                      pvalidBytes subD $
                        pevaluated (pvalidBytesList # psD) $
                          pvalidInt siD $
                            pvalidInt okD $
                              pvalidBytes skD $
                                pvalidInt stlD $
                                  pvalidBytes sicD $
                                    pevaluated (pvalidBytesList # ssD) $
                                      pvalidBytes rlD $
                                        pevaluated (pvalidBytesList # esD) $
                                          pevaluated (pvalidChunkProof # fcpD) raw
        _ -> \_ -> perror

-- Selection yield dispatcher (@cek_selection_yield@) ---------------------------

{- | @cek_selection_yield.unique_dispatch(dispatcher_script_hash, inputs, redeemers)@.
Reuses 'puniquePhaseADispatch' (L10 first-match spend redeemer lookup) and
unwraps @Continue(action)@ (constructor 1, 1 field), handing
@(datum, action, output_reference)@ to @k@.
-}
puniqueSelectionDispatch ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
puniqueSelectionDispatch dispatcherHash inputs redeemers k =
  puniquePhaseADispatch dispatcherHash inputs redeemers $ \datumData redeemerData ref ->
    pconstr redeemerData $ \rTag rFs ->
      pguard (rTag #== 1) $
        pnonEmpty rFs $ \action more ->
          pnoMore more (k datumData action ref)
