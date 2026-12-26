{-# LANGUAGE DuplicateRecordFields #-}

{- | Receive-purpose output pass and sorted declaration verification for the
@direct_script_derivation@ family (P060):

* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/receive.ak@
  (@initial_outputs_v1@, @admit_output_v1@, @advance_outputs_v1@,
  @finish_outputs_v1@, @initial_declaration_v1@, @advance_declaration_v1@,
  @declaration_is_complete_v1@, @selected_purpose_v1@)

Reuses 'pcursorInitialBodyCertV1' and 'pnextOutputCredentialV1' from
"Midgard.FaultProof.DirectScriptDerivation.AllPurposes". Reusable directly by
@P060-dsd-main@ and downstream @P065+P066@ (@claim_receive@) lanes.
-}
module Midgard.FaultProof.DirectScriptDerivation.Receive (
  pinitialOutputsV1,
  padmitOutputV1,
  padvanceOutputsV1,
  pfinishOutputsV1,
  pinitialDeclarationV1,
  padvanceDeclarationV1,
  pfinishReceiveDeclarationV1,
) where

import Midgard.FaultProof.DirectScriptDerivation.AllPurposes (
  pcursorInitialBodyCertV1,
  pnextOutputCredentialV1,
 )
import Midgard.FaultProof.DirectScriptDerivation.Core (purposeReceive)
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (pcursorAfterWalkV1)
import Midgard.FaultProof.DirectScriptDerivation.Source (pcursorResumeBodyV1)
import Midgard.FaultProof.FieldOpening (outputsFieldIndex)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.Lib.Data (
  (#&&),
  (#||),
  pat,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pguardNot,
  pinvert,
  pisEmpty,
  pnonEmpty,
 )
import Midgard.Lib.Mpf.Proof (emptyMerkleTreeRoot, phas, pinsertRoot, pinsertRootPairedFold)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete)
import Midgard.Lib.NativeTx.MachineWalk.Opening (FieldWalkCheckpoint (..))
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- | @receive.initial_outputs_v1@ (state only).
pinitialOutputsV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pinitialOutputsV1 boundIndexD opening refs certPolicy =
  pfieldsN 2 (pconstrFields boundIndexD) $ \case
    [boundD, sourceIndexD] -> \_ ->
      pcursorInitialBodyCertV1 outputsFieldIndex boundD opening refs certPolicy $ \cursorD ->
        pconstrOf
          0
          [ cursorD
          , sourceIndexD
          , pconstant (B emptyMerkleTreeRoot)
          , pconstant (I 0)
          , pconstant (Constr 0 []) -- complete: False
          ]
    _ -> \_ -> perror

{- | @receive.admit_output_v1@ for a present protected script credential
(@Some(scriptHash)@). A @None@ credential is checked directly by callers via
@witnessD #== Constr 0 []@.
-}
padmitOutputV1 ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  (Term s PByteString -> Term s PInteger -> Term s r) ->
  Term s r
padmitOutputV1 root count outIdx scriptHash witnessD k =
  pconstr witnessD $ \wTag wFields ->
    pcaseInt
      wTag
      [ -- 0: NoCredential
        perror
      , -- 1: FirstCredential { proof }
        pmatch (pinsertRoot # root # scriptHash # (pserialiseData # pI outIdx) # (pasList # pat 0 wFields)) $ \case
          PJust newRoot -> k newRoot (count + 1)
          PNothing -> perror
      , -- 2: RepeatedCredential { first_output_index, proof }
        pfieldsN 2 wFields $ \case
          [firstIdxD, proofD] -> \_ ->
            plet (pasInt # firstIdxD) $ \firstIdx ->
              pguard
                ( 0 #<= firstIdx
                    #&& firstIdx #< outIdx
                    #&& phas # root # scriptHash # (pserialiseData # pI firstIdx) # (pasList # proofD)
                )
                (k root count)
          _ -> \_ -> perror
      ]

-- | @receive.advance_outputs_v1@ (state only).
padvanceOutputsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
padvanceOutputsV1 stateD opening cpBytes witnessesTerm refs certPolicy =
  plet witnessesTerm $ \witnesses ->
    pguardNot (pisEmpty witnesses) $
      pfieldsN 5 (pconstrFields stateD) $ \case
        [cursorD, sourceIndexD, rootD, countD, completeD] -> \_ ->
          pguard (pinvert (pfromBoolData # completeD)) $
            pcursorResumeBodyV1 cursorD (pconstant outputsFieldIndex) opening cpBytes refs certPolicy $ \boundD _ view position ->
              pmatch
                ( ( pfix $ \self -> plam $ \root count next offset ws ->
                      pcaseList
                        ws
                        (pcon (PPair (pcon (PPair root count)) (pcon (PPair next offset))))
                        ( \wD restW ->
                            let here = position {wcNext = next, wcOffset = offset}
                             in pnextOutputCredentialV1
                                  view
                                  here
                                  ( \advanced ->
                                      pguard (wD #== pconstant (Constr 0 [])) $
                                        self # root # count # advanced.wcNext # advanced.wcOffset # restW
                                  )
                                  ( \scriptHash advanced ->
                                      padmitOutputV1 root count next scriptHash wD $ \newRoot newCount ->
                                        self # newRoot # newCount # advanced.wcNext # advanced.wcOffset # restW
                                  )
                        )
                  )
                    # (pasByteStr # rootD)
                    # (pasInt # countD)
                    # position.wcNext
                    # position.wcOffset
                    # witnesses
                )
                $ \(PPair mapRes posRes) ->
                  pmatch mapRes $ \(PPair finalRoot finalCount) ->
                    pmatch posRes $ \(PPair endNext endOff) ->
                      let finalPos = position {wcNext = endNext, wcOffset = endOff}
                       in pconstrOf
                            0
                            [ pcursorAfterWalkV1 boundD outputsFieldIndex finalPos
                            , sourceIndexD
                            , pB finalRoot
                            , pI finalCount
                            , pboolData (pwalkIsComplete finalPos)
                            ]
        _ -> \_ -> perror

{- | @receive.finish_outputs_v1@: independently reopens field 2 and checks walk
exhaustion without trusting @state.complete@, passing
@(boundD, sourceIndexD, outputRootD, expectedCountD)@ to @k@.
-}
pfinishOutputsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pfinishOutputsV1 stateD opening cpBytes refs certPolicy k =
  pfieldsN 5 (pconstrFields stateD) $ \case
    [cursorD, sourceIndexD, rootD, countD, _] -> \_ ->
      pcursorResumeBodyV1 cursorD (pconstant outputsFieldIndex) opening cpBytes refs certPolicy $ \boundD _ _ position ->
        pguard (pwalkIsComplete position) $
          k boundD sourceIndexD rootD countD
    _ -> \_ -> perror

-- | @receive.initial_declaration_v1@ after 'pfinishOutputsV1'.
pinitialDeclarationV1 ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData
pinitialDeclarationV1 boundD sourceIndexD outputRootD expectedCountD targetOrdOptD =
  pconstrOf
    0
    [ boundD
    , sourceIndexD
    , outputRootD
    , expectedCountD
    , pconstant (B emptyMerkleTreeRoot)
    , pconstant (I 0)
    , pconstant (B "")
    , targetOrdOptD
    , pconstant (Constr 1 []) -- selected: None
    ]

-- | @receive.advance_declaration_v1(state, entries)@.
padvanceDeclarationV1 ::
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData
padvanceDeclarationV1 stateD entriesTerm =
  plet entriesTerm $ \entries ->
    pguardNot (pisEmpty entries) $
      pfieldsN 9 (pconstrFields stateD) $ \case
        [boundD, sourceIndexD, outputRootD, expectedCountD, declRootD, declCountD, prevCredD, targetOrdOptD, selectedD] -> \_ ->
          plet (pasInt # expectedCountD) $ \expectedCount ->
            pconstr targetOrdOptD $ \tTag tFields ->
              plet (tTag #== 0) $ \hasTarget ->
                plet (pif hasTarget (pasInt # pnonEmpty tFields const) (-1)) $ \targetOrd ->
                  pmatch
                    ( ( pfix $ \self -> plam $ \declRoot declCount prevCred sel es ->
                          pcaseList
                            es
                            (pcon (PPair (pcon (PPair declRoot declCount)) (pcon (PPair prevCred sel))))
                            ( \eD restE ->
                                pfieldsN 3 (pconstrFields eD) $ \case
                                  [shD, firstIdxD, proofD] -> \_ ->
                                    plet (pasByteStr # shD) $ \sh ->
                                      plet (pasInt # firstIdxD) $ \firstIdx ->
                                        pguard
                                          ( declCount #< expectedCount
                                              #&& plengthBS # sh #== 28
                                              #&& 0 #<= firstIdx
                                              #&& (declCount #== 0 #|| prevCred #< sh)
                                          )
                                          $ pmatch (pinsertRootPairedFold # declRoot # sh # (pserialiseData # pI firstIdx) # (pasList # proofD))
                                          $ \case
                                            PJust nextRoot ->
                                              let nextSel =
                                                    pif
                                                      (hasTarget #&& declCount #== targetOrd)
                                                      ( pconstrOf
                                                          0
                                                          [ pconstrOf
                                                              0
                                                              [ pconstrOf
                                                                  0
                                                                  [ pconstrOf 0 [pconstant (I purposeReceive), pI declCount]
                                                                  , pB sh
                                                                  , pB sh
                                                                  ]
                                                              , pI firstIdx
                                                              ]
                                                          ]
                                                      )
                                                      sel
                                               in self # nextRoot # (declCount + 1) # sh # nextSel # restE
                                            PNothing -> perror
                                  _ -> \_ -> perror
                            )
                      )
                        # (pasByteStr # declRootD)
                        # (pasInt # declCountD)
                        # (pasByteStr # prevCredD)
                        # selectedD
                        # entries
                    )
                    $ \(PPair rcRes psRes) ->
                      pmatch rcRes $ \(PPair finalRoot finalCount) ->
                        pmatch psRes $ \(PPair finalPrev finalSel) ->
                          pconstrOf
                            0
                            [ boundD
                            , sourceIndexD
                            , outputRootD
                            , expectedCountD
                            , pB finalRoot
                            , pI finalCount
                            , pB finalPrev
                            , targetOrdOptD
                            , finalSel
                            ]
        _ -> \_ -> perror

{- | @Finish@ arm of @receive_declaration.main@: verifies @target_ordinal =
Some(index)@ (@index >= 0@) and @declaration_is_complete_v1(state)@, then
emits @SelectionV1@.
-}
pfinishReceiveDeclarationV1 :: Term s PData -> Term s PData
pfinishReceiveDeclarationV1 stateD =
  pfieldsN 9 (pconstrFields stateD) $ \case
    [boundD, sourceIndexD, outputRootD, expectedCountD, declRootD, declCountD, _, targetOrdOptD, selectedD] -> \_ ->
      pconstr targetOrdOptD $ \tTag tFields ->
        pguard (tTag #== 0) $
          plet (pasInt # pnonEmpty tFields const) $ \idx ->
            pguard
              ( 0 #<= idx
                  #&& pasInt # declCountD #== pasInt # expectedCountD
                  #&& pasByteStr # declRootD #== pasByteStr # outputRootD
              )
              $ let purposeOptD =
                      pconstr selectedD $ \sTag sFields ->
                        pcaseInt
                          sTag
                          [ pconstrOf 0 [pat 0 (pconstrFields (pnonEmpty sFields const))]
                          , pconstant (Constr 1 [])
                          ]
                 in pconstrOf
                      0
                      [ boundD
                      , sourceIndexD
                      , pconstrOf 0 [pconstant (I purposeReceive), pI idx]
                      , purposeOptD
                      ]
    _ -> \_ -> perror
