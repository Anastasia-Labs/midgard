{-# LANGUAGE DuplicateRecordFields #-}

{- | Mint-item-non-canonical fault-proof family (P043):
ports @onchain/aiken/lib/midgard/fraud-proofs/mint-item-non-canonical/{rule,scan,field-scan}.ak@
and all four validators under
@onchain/aiken/validators/fraud-proofs/mint-item-non-canonical/@:

* @step_01.main@: opens an accepted or forced @VerdictSubjectV1@; routes a
  forced rejection carrying @MintItemMalformed@ straight to @step_04@ with
  @outcome_unreachable@ (3), and routes accepted or valid forced transactions
  with @item_index >= 0@ to @step_02@ as @BoundItemV1@.
* @step_02.main@: opens the committed field-5 preimage (<= 32 KiB) and walks
  up to 32 item envelopes per transaction (@field_scan.advance@), extracting
  the target item's span and predecessor policy id (if any); self-loops until
  all items are certified, then emits @MintScanStateV1@ with 4,095-byte chunk
  hashes for @step_03@.
* @step_03.main@: verifies @state_is_well_formed_v1@, authenticates the 1- or
  2-chunk sliding window (when @cursor < item_length@), and advances the total
  §5.6 parser (@scan.advance@: header at stage 0, or up to 32 asset entries
  stopping before a third chunk); self-loops while scanning and routes
  canonical (1) or non-canonical (2) outcomes to @step_04@.
* @step_04.main@: closes the thread into a fraud proof when the terminal
  outcome contradicts the subject's direction (bypassing well-formedness on
  @outcome_unreachable@ as in Aiken).

Off-chain decoder audit: @demo/midgard-fault-proofs/src/mint-item-non-canonical/@
encodes spend redeemers and never decodes them. All written output datums match
the canonical constructor and field layout exactly, and every spend redeemer is
read by position (D1).
-}
module Midgard.FaultProof.MintItemNonCanonical (
  -- * Constants
  maxItemBytes,
  outcomeScanning,
  outcomeCanonical,
  outcomeNonCanonical,
  outcomeUnreachable,
  scanChunkBytes,
  scanTerminal,
  mintItemMalformedReasonTag,

  -- * Validators
  mintItemNonCanonicalStep01,
  mintItemNonCanonicalStep02,
  mintItemNonCanonicalStep03,
  mintItemNonCanonicalStep04,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (Anchor (BodyAnchor), mintFieldIndex, popenedCommittedPreimage)
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep, finalizer, indexedStep)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  popenAcceptedSubjectV1Of,
  popenForcedSubjectV1,
  psubjectIsCanonical,
  pterminalContradictionV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropList,
  pfieldsN,
  pguard,
  pinvert,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.FieldAccess (pdecodeArrayHeader)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))

-- Constants -------------------------------------------------------------------

maxItemBytes, outcomeScanning, outcomeCanonical, outcomeNonCanonical, outcomeUnreachable :: Integer
maxItemBytes = 32_768
outcomeScanning = 0
outcomeCanonical = 1
outcomeNonCanonical = 2
outcomeUnreachable = 3

scanChunkBytes, scanTerminal :: Integer
scanChunkBytes = 4_095
scanTerminal = 2

-- | Constructor index of @RejectionReasonV1.MintItemMalformed { policy_index }@.
mintItemMalformedReasonTag :: Integer
mintItemMalformedReasonTag = 47

policyPrefix :: ByteString
policyPrefix = "\x82\x58\x1c"

-- Helpers ---------------------------------------------------------------------

pminInt :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminInt a b = plet a $ \a' -> plet b $ \b' -> pif (a' #< b') a' b'

-- | Chunk hashes of @item@ in 4,095-byte slices, matching @chunk_hashes_v1@.
pchunkHashesV1 :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PData)
pchunkHashesV1 = phoistAcyclic $ plam $ \item ->
  pfix $ \self -> plam $ \offset total ->
    pif
      (total #<= offset)
      (pconstant @(PBuiltinList PData) [])
      ( plet (pminInt (pconstant scanChunkBytes) (total - offset)) $ \len ->
          pconsBuiltin
            # pB (pblake2b_256 # (psliceBS # offset # len # item))
            # (self # (offset + len) # total)
      )

-- | Count chunk hashes while asserting every entry is a 32-byte ByteString.
pcountHash32List :: Term s (PBuiltinList PData :--> PInteger :--> PInteger)
pcountHash32List = phoistAcyclic $ pfix $ \self -> plam $ \xs acc ->
  pcaseList xs acc $ \h rest ->
    pif (plengthBS # (pasByteStr # h) #== 32) (self # rest # (acc + 1)) (-1)

-- | @mint_item_non_canonical/rule.state_is_well_formed_v1(state)@.
pstateIsWellFormedV1 :: Term s (PData :--> PBool)
pstateIsWellFormedV1 = phoistAcyclic $ plam $ \stateD ->
  pfieldsN 7 (pconstrFields stateD) $ \case
    [subjectD, itemIdxD, itemLenD, itemHashD, chunkHashesD, controlD, outcomeD] -> \_ ->
      plet (pasInt # itemLenD) $ \itemLen ->
        plet (pasInt # outcomeD) $ \outcome ->
          pfieldsN 5 (pconstrFields controlD) $ \case
            [stageD, cursorD, remD, prevPolD, _] -> \_ ->
              plet (pasInt # stageD) $ \stage ->
                plet (pasInt # cursorD) $ \cursor ->
                  plet (pasInt # remD) $ \rem ->
                    plet (plengthBS # (pasByteStr # prevPolD)) $ \prevPolLen ->
                      psubjectIsCanonical # subjectD
                        #&& 0 #<= pasInt # itemIdxD
                        #&& 0 #< itemLen
                        #&& itemLen #<= pconstant maxItemBytes
                        #&& plengthBS # (pasByteStr # itemHashD) #== 32
                        #&& pcountHash32List # (pasList # chunkHashesD) # 0
                        #== pdiv # (itemLen + pconstant (scanChunkBytes - 1)) # pconstant scanChunkBytes
                        #&& 0 #<= stage
                        #&& stage #<= pconstant scanTerminal
                        #&& 0 #<= cursor
                        #&& cursor #<= itemLen
                        #&& 0 #<= rem
                        #&& (prevPolLen #== 0 #|| prevPolLen #== 28)
                        #&& ( outcome #== pconstant outcomeScanning
                                #|| outcome #== pconstant outcomeCanonical
                                #|| outcome #== pconstant outcomeNonCanonical
                            )
                        #&& ( outcome #/= pconstant outcomeCanonical
                                #|| (stage #== pconstant scanTerminal #&& cursor #== itemLen #&& rem #== 0)
                            )
            _ -> error "pfieldsN 5 binds five fields"
    _ -> error "pfieldsN 7 binds seven fields"

-- Step 01 ---------------------------------------------------------------------

{- | @fraud_proofs/mint_item_non_canonical/step_01.main@.

Parameters in blueprint order: @step_02_validator_script_hash@,
@step_04_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@, @ctx@.
-}
mintItemNonCanonicalStep01 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
mintItemNonCanonicalStep01 env = plam $ \step02HashD step04HashD threadPolicy hub ctx ->
  plet (pasByteStr # step02HashD) $ \step02Hash ->
    classicStep
      threadPolicy
      [txReferenceInputs]
      ( \args continue ->
          pfieldsN 2 (pconstrFields args) $ \case
            [sourceD, itemIndexD] -> \_ ->
              plet
                ( plam $ \nextHash nextState subject ->
                    pguard (0 #<= pasInt # itemIndexD) $
                      nextHash #== step02Hash
                        #&& nextState #== pconstrOf 0 [subject, itemIndexD, pconstant (Constr 1 [])]
                )
                $ \routeBound ->
                  pconstr sourceD $ \srcTag srcFields ->
                    pcaseInt
                      srcTag
                      [ -- 0: AcceptedSource { inclusion }
                        nativeTxContinue env hub (pat 0 srcFields) continue $ \ntx ->
                          routeBound # ntx.move.nextHash # ntx.move.nextState # popenAcceptedSubjectV1Of ntx.txId ntx.view
                      , -- 1: ForcedSource { input_index, output_index, header, membership }
                        pfieldsN 4 srcFields $ \case
                          [inIdxD, outIdxD, header, membership] -> \_ ->
                            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                              popenForcedSubjectV1 move.thread.name header membership $ \subject _ ->
                                pif
                                  (pasInt # pat 1 (pconstrFields subject) #== pconstant directionWrongfulRejection)
                                  ( pconstr (pat 5 (pconstrFields subject)) $ \rOptTag rOptFs ->
                                      pguard (rOptTag #== 0) $
                                        pconstr (pat 0 rOptFs) $ \rTag _ ->
                                          pif
                                            (rTag #== pconstant mintItemMalformedReasonTag)
                                            ( move.nextHash #== pasByteStr # step04HashD
                                                #&& move.nextState
                                                #== pconstrOf
                                                  0
                                                  [ subject
                                                  , pconstant (I 0)
                                                  , pconstant (I 0)
                                                  , pconstant (B "")
                                                  , pconstant (List [])
                                                  , pconstant (Constr 0 [I 0, I 0, I 0, B "", Constr 1 []])
                                                  , pconstant (I outcomeUnreachable)
                                                  ]
                                            )
                                            (routeBound # move.nextHash # move.nextState # subject)
                                  )
                                  (routeBound # move.nextHash # move.nextState # subject)
                          _ -> error "pfieldsN 4 binds four fields"
                      ]
            _ -> error "pfieldsN 2 binds two fields"
      )
      ctx

-- Step 02 ---------------------------------------------------------------------

{- | @fraud_proofs/mint_item_non_canonical/step_02.main@.

Parameters in blueprint order: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@,
@ctx@.
-}
mintItemNonCanonicalStep02 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintItemNonCanonicalStep02 = plam $ \step03HashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest boundD move ->
        pguard (arm #== 0) $
          pfieldsN 3 (pconstrFields boundD) $ \case
            [subjectD, itemIndexD, cursorOptD] -> \_ ->
              pats [2, 3] (pconstrFields subjectD) $ \case
                [sourceKindD, txIdD] ->
                  plet
                    ( popenedCommittedPreimage
                        (pat 0 rest)
                        (BodyAnchor (pasByteStr # txIdD) (pasInt # sourceKindD))
                        (pconstant mintFieldIndex)
                        (pasList # move.field txReferenceInputs)
                        (pasByteStr # certPolicyD)
                    )
                    $ \field ->
                      plet (plengthBS # field) $ \total ->
                        pguard (total #<= pconstant maxItemBytes) $
                          pdecodeArrayHeader field $ \headerLen countTerm ->
                            plet countTerm $ \count ->
                              plet (pasInt # itemIndexD) $ \selectedIndex ->
                                pguard (0 #<= selectedIndex #&& selectedIndex #< count) $
                                  plet (selectedIndex - 1) $ \prevSelected ->
                                    plet
                                      ( pfix $ \self -> plam $ \idx off itemOff itemLen prevPol bud ->
                                          pmatch (pheadAtMajor 2 field off) $ \case
                                            PNoCborHeadV1 -> perror
                                            PCborHeadV1 payOff len ->
                                              plet (payOff + len) $ \nextOff ->
                                                plet (idx + 1) $ \nextIdx ->
                                                  plet (nextIdx #== count) $ \isLast ->
                                                    pguard (pif isLast (nextOff #== total) (nextOff #< total)) $
                                                      plet
                                                        ( pif
                                                            (idx #== prevSelected)
                                                            ( pguard (31 #<= len #&& psliceBS # payOff # 3 # field #== pconstant policyPrefix) $
                                                                psliceBS # (payOff + 3) # 28 # field
                                                            )
                                                            prevPol
                                                        )
                                                        $ \prevPol' ->
                                                          plet (idx #== selectedIndex) $ \isSelected ->
                                                            plet (pif isSelected payOff itemOff) $ \itemOff' ->
                                                              plet (pif isSelected len itemLen) $ \itemLen' ->
                                                                pif
                                                                  isLast
                                                                  ( pguard (0 #< itemLen' #&& itemLen' #<= pconstant maxItemBytes) $
                                                                      plet (psliceBS # itemOff' # itemLen' # field) $ \item ->
                                                                        move.nextHash #== pasByteStr # step03HashD
                                                                          #&& move.nextState
                                                                          #== pconstrOf
                                                                            0
                                                                            [ subjectD
                                                                            , itemIndexD
                                                                            , pI itemLen'
                                                                            , pB (pblake2b_256 # item)
                                                                            , pforgetData (pdata (pchunkHashesV1 # item # 0 # itemLen'))
                                                                            , pconstrOf
                                                                                0
                                                                                [ pconstant (I 0)
                                                                                , pconstant (I 0)
                                                                                , pconstant (I 0)
                                                                                , pB prevPol'
                                                                                , pconstant (Constr 1 [])
                                                                                ]
                                                                            , pconstant (I outcomeScanning)
                                                                            ]
                                                                  )
                                                                  ( pif
                                                                      (bud #== 1)
                                                                      ( move.nextHash #== move.thread.ownHash
                                                                          #&& move.nextState
                                                                          #== pconstrOf
                                                                            0
                                                                            [ subjectD
                                                                            , itemIndexD
                                                                            , pconstrOf 0 [pconstrOf 0 [pI nextIdx, pI nextOff, pI itemOff', pI itemLen', pB prevPol']]
                                                                            ]
                                                                      )
                                                                      (self # nextIdx # nextOff # itemOff' # itemLen' # prevPol' # (bud - 1))
                                                                  )
                                      )
                                      $ \walk ->
                                        pconstr cursorOptD $ \cTag cFs ->
                                          pcaseInt
                                            cTag
                                            [ pfieldsN 5 (pconstrFields (pat 0 cFs)) $ \case
                                                [niD, noD, ioD, ilD, ppD] -> \_ ->
                                                  plet (pasInt # niD) $ \idx0 ->
                                                    pguard (idx0 #< count) $
                                                      walk # idx0 # (pasInt # noD) # (pasInt # ioD) # (pasInt # ilD) # (pasByteStr # ppD) # pconstant @PInteger 32
                                                _ -> error "pfieldsN 5 binds five fields"
                                            , walk # 0 # headerLen # 0 # 0 # mempty # pconstant @PInteger 32
                                            ]
                _ -> perror
            _ -> error "pfieldsN 3 binds three fields"
    )
    ctx

-- Step 03 ---------------------------------------------------------------------

{- | Authenticate the 1- or 2-chunk sliding window of @advance_scan_v1@.
Returns @True@ iff @window@ has length @currentLength + nextLength@ and its
chunk slices match @chunkHashes[chunkIndex]@ (and @chunkHashes[chunkIndex + 1]@
when @nextLength > 0@).
-}
pverifyMintWindow ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PBool
pverifyMintWindow chunkHashes chunkIndex currentLength nextLength windowLength window =
  plengthBS # window #== windowLength
    #&& pnonEmpty (pif (chunkIndex #== 0) chunkHashes (pdropList # chunkIndex # chunkHashes))
      ( \currHashD afterCurr ->
          pif
            (nextLength #== 0)
            (pblake2b_256 # window #== pasByteStr # currHashD)
            ( pblake2b_256 # (psliceBS # 0 # currentLength # window) #== pasByteStr # currHashD
                #&& pnonEmpty
                  afterCurr
                  (\nextHashD _ -> pblake2b_256 # (psliceBS # currentLength # nextLength # window) #== pasByteStr # nextHashD)
            )
      )

{- | @fraud_proofs/mint_item_non_canonical/step_03.main@.

Parameters in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@, @ctx@.
-}
mintItemNonCanonicalStep03 ::
  Term s (PData :--> PData :--> PData :--> PUnit)
mintItemNonCanonicalStep03 = plam $ \step04HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \arm rest stateD move ->
        pguard (arm #== 0) $
          pfieldsN 7 (pconstrFields stateD) $ \case
            [subjectD, itemIdxD, itemLenD, itemHashD, chunkHashesD, controlD, outcomeD] -> \_ ->
              pguard (pstateIsWellFormedV1 # stateD #&& pasInt # outcomeD #== pconstant outcomeScanning) $
                plet (pasInt # itemLenD) $ \itemLen ->
                  plet (pasByteStr # step04HashD) $ \step04Hash ->
                    plet
                      ( plam $ \nextHash nextCtrl nextOutcome ->
                          move.nextHash #== nextHash
                            #&& move.nextState
                            #== pconstrOf 0 [subjectD, itemIdxD, itemLenD, itemHashD, chunkHashesD, nextCtrl, pI nextOutcome]
                      )
                      $ \emit ->
                        let emitNonCanon = emit # step04Hash # controlD # pconstant outcomeNonCanonical
                         in pfieldsN 5 (pconstrFields controlD) $ \case
                              [stageD, cursorD, remD, prevPolD, prevAssetOptD] -> \_ ->
                                plet (pasInt # cursorD) $ \cursor0 ->
                                  pif
                                    (itemLen #<= cursor0)
                                    emitNonCanon
                                    ( plet (pasByteStr # pat 0 rest) $ \window ->
                                        plet (pdiv # cursor0 # pconstant scanChunkBytes) $ \chunkIndex ->
                                          plet (chunkIndex * pconstant scanChunkBytes) $ \chunkStart ->
                                            plet (itemLen - chunkStart) $ \remAfterStart ->
                                              plet (pif (pconstant scanChunkBytes #< remAfterStart) (pconstant scanChunkBytes) remAfterStart) $ \currentLength ->
                                                plet (remAfterStart - currentLength) $ \remAfterCurr ->
                                                  plet (pif (pconstant scanChunkBytes #< remAfterCurr) (pconstant scanChunkBytes) remAfterCurr) $ \nextLength ->
                                                    plet (currentLength + nextLength) $ \windowLen ->
                                                    pguard (pverifyMintWindow (pasList # chunkHashesD) chunkIndex currentLength nextLength windowLen window) $
                                                      plet (pasInt # stageD) $ \stage0 ->
                                                        pif
                                                          (stage0 #== 0)
                                                          -- Stage 0: header
                                                          ( pif
                                                              (31 #<= windowLen #&& psliceBS # 0 # 3 # window #== pconstant policyPrefix)
                                                              ( pmatch (pheadAtMajor 5 window 31) $ \case
                                                                  PNoCborHeadV1 -> emitNonCanon
                                                                  PCborHeadV1 nextOff val ->
                                                                    plet (pasByteStr # prevPolD) $ \prevPol ->
                                                                      pif
                                                                        ( val #<= 4_294_967_295
                                                                            #&& 0 #< val
                                                                            #&& nextOff #< itemLen
                                                                            #&& (prevPol #== mempty #|| prevPol #< psliceBS # 3 # 28 # window)
                                                                        )
                                                                        ( emit
                                                                            # move.thread.ownHash
                                                                            # pconstrOf 0 [pconstant (I 1), pI nextOff, pI val, prevPolD, prevAssetOptD]
                                                                            # pconstant outcomeScanning
                                                                        )
                                                                        emitNonCanon
                                                              )
                                                              emitNonCanon
                                                          )
                                                          -- Stage 1+: assets (up to 32 entries, stop before a 3rd chunk)
                                                          ( plet
                                                              ( pfix $ \self -> plam $ \rm hasPrev prevA off bud ->
                                                                  pmatch (pheadAtMajor 2 window off) $ \case
                                                                    PNoCborHeadV1 -> emitNonCanon
                                                                    PCborHeadV1 nameStart nameLen ->
                                                                      plet (nameStart + nameLen) $ \qtyOff ->
                                                                          pif
                                                                            (nameLen #<= 32 #&& qtyOff #<= windowLen)
                                                                            ( let finishQty = plam $ \qNext ->
                                                                                    plet (psliceBS # nameStart # nameLen # window) $ \nameVal ->
                                                                                      plet (rm - 1) $ \newRm ->
                                                                                        plet (newRm #== 0) $ \isLast ->
                                                                                          pif
                                                                                            ( (pif hasPrev (prevA #< nameVal) (pconstant True))
                                                                                                #&& pif isLast (qNext #== remAfterStart) (qNext #< remAfterStart)
                                                                                            )
                                                                                            ( pif
                                                                                                (isLast #|| bud #== 1 #|| pconstant scanChunkBytes #<= qNext)
                                                                                                ( emit
                                                                                                    # pif isLast step04Hash move.thread.ownHash
                                                                                                    # pconstrOf 0 [pI (pif isLast (pconstant scanTerminal) 1), pI (chunkStart + qNext), pI newRm, prevPolD, pconstrOf 0 [pB nameVal]]
                                                                                                    # pif isLast (pconstant outcomeCanonical) (pconstant outcomeScanning)
                                                                                                )
                                                                                                (self # newRm # pconstant True # nameVal # qNext # (bud - 1))
                                                                                            )
                                                                                            emitNonCanon
                                                                               in pmatch (pheadAtMajor 0 window qtyOff) $ \case
                                                                                    PCborHeadV1 qNext qVal ->
                                                                                      pif (qVal #== 0) emitNonCanon (finishQty # qNext)
                                                                                    PNoCborHeadV1 ->
                                                                                      pmatch (pheadAtMajor 1 window qtyOff) $ \case
                                                                                        PCborHeadV1 qNext _ -> finishQty # qNext
                                                                                        PNoCborHeadV1 -> emitNonCanon
                                                                            )
                                                                            emitNonCanon
                                                              )
                                                              $ \assetLoop ->
                                                                pconstr prevAssetOptD $ \paTag paFs ->
                                                                  pcaseInt
                                                                    paTag
                                                                    [ assetLoop # (pasInt # remD) # pconstant True # (pasByteStr # pat 0 paFs) # (cursor0 - chunkStart) # pconstant @PInteger 32
                                                                    , assetLoop # (pasInt # remD) # pconstant False # mempty # (cursor0 - chunkStart) # pconstant @PInteger 32
                                                                    ]
                                                          )
                                    )
                              _ -> error "pfieldsN 5 binds five fields"
            _ -> error "pfieldsN 7 binds seven fields"
    )
    ctx

-- Step 04 ---------------------------------------------------------------------

{- | @fraud_proofs/mint_item_non_canonical/step_04.main@.

Parameters in blueprint order: @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @computation_thread_token_policy_id@, @ctx@.
-}
mintItemNonCanonicalStep04 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintItemNonCanonicalStep04 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFs ->
    pcaseInt
      optTag
      [ plet (pat 0 optFs) $ \stateD ->
          pats [0, 6] (pconstrFields stateD) $ \case
            [subjectD, outcomeD] ->
              plet (pasInt # outcomeD) $ \outcome ->
                pif
                  (outcome #== pconstant outcomeUnreachable)
                  (pterminalContradictionV1 # subjectD # pconstant False)
                  ( pstateIsWellFormedV1 # stateD
                      #&& outcome #== pconstant outcomeNonCanonical
                      #&& pif
                        (pasInt # pat 1 (pconstrFields subjectD) #== pconstant directionWrongfulAcceptance)
                        (pconstant True)
                        (pinvert (pleafAdmitsPhase subjectD (pconstant True) 8))
                  )
            _ -> perror
      ]
