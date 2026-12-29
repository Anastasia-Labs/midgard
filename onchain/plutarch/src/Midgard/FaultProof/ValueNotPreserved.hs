{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Classic steps 01–03 and shared domain helpers for the @value_not_preserved@
fault-proof family (P068+P069), beside the already-landed @step_04@ finalizer in
"Midgard.Validators.FaultProofs.Finalizers" and the thirteen union validators in
"Midgard.FaultProof.ValueNotPreserved.Union":

* @fraud_proofs/value_not_preserved/step_01.main@ ('valueNotPreservedStep01')
* @fraud_proofs/value_not_preserved/step_02.main@ ('valueNotPreservedStep02')
* @fraud_proofs/value_not_preserved/step_03.main@ ('valueNotPreservedStep03')

Off-chain decoder audit: @demo/midgard-fault-proofs/src/value-not-preserved/@
decodes no spend redeemers. All validators enforce D2 same-name sibling-thread
uniqueness via "Midgard.FaultProof.Step" / 'Midgard.FaultProof.Thread.pthreadInput'.
-}
module Midgard.FaultProof.ValueNotPreserved (
  -- * Constants & shared helpers
  valueNotPreservedReasonTag,
  pfraudCategoryIsValueNotPreserved,
  pclaimedAssetIsWellFormed,
  papplyContribution,
  pterminalClaimHolds,

  -- * Classic step validators (01–03)
  valueNotPreservedStep01,
  valueNotPreservedStep02,
  valueNotPreservedStep03,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  TxOpening (BodyTxOpening),
  mintFieldIndex,
  outputsFieldIndex,
  panchoredFieldView,
  panchoredFieldWalk,
  panchoredNativeTx,
  pfoldOpenedField,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.Thread (Mover (ProverOnly), Thread (..), ValueRule (Preserve), pcancels, pcontinues, pthreadInput)
import Midgard.Lib.Context (pindexFrom0, pscriptContext, pscriptHashOf, txInputs, txOutputs, txRedeemers, txReferenceInputs, txSignatories)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisEmpty,
  pisNone,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (
  PCommitment (..),
  passetLeafHash,
  pdecodeCanonicalSchema,
 )
import Midgard.Lib.Mpf (Collapse (Never), pcombine, plibraryRoot, pnullHash, psuffix, pwalk)
import Midgard.Lib.Mpf.Proof qualified as MpfProof
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Components (midgardTxInputItemBytes)
import Midgard.Lib.NativeTx.Components.Decode (MidgardTxOutput (..), pdecodeMidgardTxOutputCbor)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..), pfieldItemAt, spendInputStride)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputCount)
import Midgard.Lib.NativeTx.Preimages (pdecodeMintPolicyItemCbor)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (pfrontierCommitment, pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (I))

-- Constants & shared helpers --------------------------------------------------

-- | @value_not_preserved_fraud_category_id@ (@00000019@).
valueNotPreservedCategoryId :: ByteString
valueNotPreservedCategoryId = BS.pack [0x00, 0x00, 0x00, 0x19]

-- | Constructor index of @RejectionReasonV1.ValueNotPreserved@.
valueNotPreservedReasonTag :: Integer
valueNotPreservedReasonTag = 46

-- | @fraud_category_is_value_not_preserved_v1(thread_name)@.
pfraudCategoryIsValueNotPreserved :: Term s PByteString -> Term s PBool
pfraudCategoryIsValueNotPreserved name =
  plengthBS # name #== 32 #&& psliceBS # 0 # 4 # name #== pconstant valueNotPreservedCategoryId

-- | @claimed_asset_is_well_formed_v1(claimed_asset)@.
pclaimedAssetIsWellFormed :: Term s PData -> Term s PBool
pclaimedAssetIsWellFormed assetD =
  pconstr assetD $ \tag fs ->
    pcaseInt
      tag
      [ -- 0: AdaAsset
        pnoMore fs (pconstant True)
      , -- 1: TokenAsset { policy_id, asset_name }
        pfieldsN 2 fs $ \case
          [polD, nmD] -> \rest ->
            pnoMore rest (plengthBS # (pasByteStr # polD) #== 28 #&& plengthBS # (pasByteStr # nmD) #<= 32)
          _ -> \_ -> perror
      ]

{- | @union.apply_contribution(root, unit, quantity, old_delta, proof, opening)@.
Only nonzero deltas are stored in the MPF trie; deleting the last entry returns
the empty trie root.
-}
papplyContribution ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString
papplyContribution root unit qtyTerm oldDeltaTerm proof opening =
  plet unit $ \u ->
    plet (plengthBS # u) $ \uLen ->
      plet qtyTerm $ \qty ->
        plet oldDeltaTerm $ \oldDelta ->
          pguard (28 #<= uLen #&& uLen #<= 60 #&& qty #/= 0) $
            plet
              ( plam $ \isIns isDel target oldVH newVH ->
                  pguard (plengthBS # target #== 32) $
                    pmatch (MpfProof.pwalkMutatePair isIns isDel (pblake2b_256 # u) oldVH newVH opening proof) $ \case
                      MpfProof.PNoPair -> perror
                      MpfProof.PSomePair pr su -> pguard (pr #== target) su
              )
              $ \run ->
                pif
                  (oldDelta #== 0)
                  (plet (plibraryRoot root) $ \target -> run # pconstant True # pconstant False # target # mempty # (pblake2b_256 # (pserialiseData # pI qty)))
                  ( plet (oldDelta + qty) $ \nextDelta ->
                      plet (pblake2b_256 # (pserialiseData # pI oldDelta)) $ \oldVH ->
                        pif
                          (nextDelta #== 0)
                          (run # pconstant False # pconstant True # root # oldVH # mempty)
                          (run # pconstant False # pconstant False # root # oldVH # (pblake2b_256 # (pserialiseData # pI nextDelta)))
                  )

-- | @union.terminal_claim_holds(balance, witness)@.
pterminalClaimHolds :: Term s PData -> Term s PData -> Term s PBool
pterminalClaimHolds balanceD witnessOptD =
  pfieldsN 5 (pconstrFields balanceD) $ \case
    [_txIdD, claimD, _preRootD, lovelaceDeltaD, assetDeltaRootD] -> \_ ->
      pconstr claimD $ \cTag cFs ->
        pif
          (cTag #== 1)
          -- 1: ForcedConservation
          ( pisNone # witnessOptD
              #&& pasInt # lovelaceDeltaD #== 0
              #&& pasByteStr # assetDeltaRootD #== pnullHash
          )
          -- 0: AcceptedImbalance | 2: ForcedAcceptedImbalance { asset, direction }
          ( pguard (cTag #== 0 #|| cTag #== 2) $
              pfieldsN 2 cFs $ \case
                [assetD, dirD] -> \_ ->
                  let withFinalDelta k =
                        pconstr assetD $ \aTag aFs ->
                          pcaseInt
                            aTag
                            [ -- 0: AdaAsset
                              pguard (pisNone # witnessOptD) (k (pasInt # lovelaceDeltaD))
                            , -- 1: TokenAsset { policy_id, asset_name }
                              pfieldsN 2 aFs $ \case
                                [polD, nmD] -> \_ ->
                                  pconstr witnessOptD $ \wTag wFs ->
                                    pguard (wTag #== 0) $
                                      pfieldsN 2 (pconstrFields (pat 0 wFs)) $ \case
                                        [deltaD, proofD] -> \_ ->
                                          pguard
                                            ( MpfProof.phas
                                                # (pasByteStr # assetDeltaRootD)
                                                # (pasByteStr # polD <> pasByteStr # nmD)
                                                # (pserialiseData # deltaD)
                                                # (pasList # proofD)
                                            )
                                            (k (pasInt # deltaD))
                                        _ -> \_ -> perror
                                _ -> \_ -> perror
                            ]
                   in withFinalDelta $ \finalDelta ->
                        pif (pconstr dirD (\dTag _ -> dTag #== 0)) (finalDelta #< 0) (0 #< finalDelta)
                _ -> \_ -> perror
          )
    _ -> \_ -> perror

-- =============================================================================
-- 1. step_01.main
--    params: step_02_hash, thread_policy, hub_oracle,
--            accepted_source_hash, forced_source_hash (Env-parameterized)

valueNotPreservedStep01 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedStep01 env = plam $ \step02HashD threadPolicy hubOracle accSrcHashD forSrcHashD ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pconstr action $ \arm args ->
          pcaseInt
            arm
            [ -- 0: Args { tx_inclusion, claimed_asset, claimed_direction }
              pfieldsN 3 args $ \case
                [txInclD, assetD, dirD] -> \_ ->
                  nativeTxContinue env hubOracle (pconstrOf 0 [txInclD]) continue $ \ntx ->
                    pmatch ntx.view.validityCode $ \case
                      PNothing -> pconstant False
                      PJust code ->
                        code #== 0
                          #&& pclaimedAssetIsWellFormed assetD
                          #&& ntx.move.nextHash #== pasByteStr # step02HashD
                          #&& ntx.move.nextState
                            #== pconstrOf
                              0
                              [ pB ntx.txId
                              , assetD
                              , dirD
                              , pI ntx.view.body.fee
                              , pat 0 ntx.header
                              , pconstant (I 0)
                              , pconstant (I 0)
                              ]
                _ -> \_ -> perror
            , -- 1: LaunchUnion { input_index, output_index, claim }
              pfieldsN 3 args $ \case
                [inIdxD, outIdxD, claimD] -> \_ ->
                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pisNone # move.thread.state
                      #&& move.nextState #== claimD
                      #&& pconstr claimD
                        ( \cTag cFs ->
                            plet
                              ( plam $ \destHashD ->
                                  -- Validate stored output datum shape (D1 output rule): well-formed asset and direction tag 0/1.
                                  pfieldsN 2 cFs $ \case
                                    [assetD, dirD] -> \rest ->
                                      pnoMore rest $
                                        pclaimedAssetIsWellFormed assetD
                                          #&& pconstr dirD (\dTag dFs -> pnoMore dFs (dTag #== 0 #|| dTag #== 1))
                                          #&& move.nextHash #== pasByteStr # destHashD
                                    _ -> \_ -> perror
                              )
                              $ \validImbalance ->
                                pcaseInt
                                  cTag
                                  [ -- 0: AcceptedImbalance { asset, direction }
                                    validImbalance # accSrcHashD
                                  , -- 1: ForcedConservation
                                    pnoMore cFs (move.nextHash #== pasByteStr # forSrcHashD)
                                  , -- 2: ForcedAcceptedImbalance { asset, direction }
                                    validImbalance # forSrcHashD
                                  ]
                        )
                _ -> \_ -> perror
            ]
    )
    ctx

-- =============================================================================
-- 2. step_02.main
--    params: step_03_hash, thread_policy, field_cert_policy

-- | @step_02.spent_input_claimed_quantity_v1@.
-- The raw 38-byte input item is validated against @decode_midgard_tx_input_cbor@'s
-- exact canonical shape (@82 58 20 <32-byte txId> 19 <2-byte idx>@) and hashed
-- directly, avoiding a redundant decode-and-reencode round-trip.
pspentInputClaimedQty ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PInteger
pspentInputClaimedQty prevRoot rawInpTerm witnessD assetD =
  plet rawInpTerm $ \rawInp ->
    pguard (plengthBS # rawInp #== pconstant midgardTxInputItemBytes #&& pbytesAre rawInp 0 "\x82\x58\x20" #&& pbyteAt rawInp 35 #== 25) $
      pfieldsN 4 (pconstrFields witnessD) $ \case
        [descCborD, proofD, peaksD, openingsD] -> \_ ->
          plet (pasByteStr # descCborD) $ \descCbor ->
            plet (pblake2b_256 # rawInp) $ \path ->
              pguard
                ( pwalk
                    Never
                    path
                    (\odd' q -> pcombine (psuffix path odd' q) (pblake2b_256 # descCbor))
                    # pconstant False
                    # 0
                    # (pasList # proofD)
                    #== plibraryRoot prevRoot
                )
                $ pmatch (pdecodeCanonicalSchema # descCbor)
                $ \desc ->
                  pconstr assetD $ \aTag aFs ->
                    pcaseInt
                      aTag
                      [ -- 0: AdaAsset
                        pguard (pisEmpty (pasList # openingsD) #&& pisEmpty (pasList # peaksD)) desc.lovelace
                      , -- 1: TokenAsset { policy_id, asset_name }
                        pfieldsN 2 aFs $ \case
                          [polD, nmD] -> \_ ->
                            plet (pasByteStr # polD) $ \targetPol ->
                              plet (pasByteStr # nmD) $ \targetNm ->
                                plet (pasList # openingsD) $ \openings ->
                                  pcaseList
                                    openings
                                    (pguard (0 #== desc.assetCount) (0 :: Term _ PInteger))
                                    $ \_ _ ->
                                      plet (pasList # peaksD) $ \peaks ->
                                        -- Check frontier commitment once before the walk (identical to Aiken on every leaf,
                                        -- and skipped on empty openings matching Aiken's [] base case).
                                        pguard (pfrontierCommitment # desc.assetCount # peaks #== desc.assetFrontierCommitment) $
                                          let go = pfix $ \self -> plam $ \ops idx acc ->
                                                pcaseList
                                                  ops
                                                  (pguard (idx #== desc.assetCount) acc)
                                                  $ \opD rest ->
                                                    pfieldsN 4 (pconstrFields opD) $ \case
                                                      [oPolD, oNmD, oQtyD, oSibsD] -> \_ ->
                                                        plet (pasByteStr # oPolD) $ \oPol ->
                                                          plet (pasByteStr # oNmD) $ \oNm ->
                                                            plet (pasInt # oQtyD) $ \oQty ->
                                                              pguard
                                                                (pverifyMembership # desc.assetCount # peaks # idx # (passetLeafHash # oPol # oNm # oQty) # (pasList # oSibsD))
                                                                $ let contrib = pif (oPol #== targetPol #&& oNm #== targetNm) oQty 0
                                                                   in self # rest # (idx + 1) # (acc + contrib)
                                                      _ -> \_ -> perror
                                           in go # openings # 0 # 0
                          _ -> \_ -> perror
                      ]
        _ -> \_ -> perror

valueNotPreservedStep02 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedStep02 = plam $ \step03HashD threadPolicyD certPolicyD ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pnonEmpty purposeFields $ \ownRef afterRef ->
          pnonEmpty (pconstrFields (pat 0 (pconstrFields (pat 0 afterRef)))) $ \proverData afterProver ->
            plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
              pconstr redeemer $ \arm armFields ->
                pcheck $
                  pcaseInt
                    arm
                    [ -- 0: Cancel { input_index, computation_thread_mint_redeemer_index }
                      -- Read only inputs/signatories/redeemers on Cancel to keep Cancel memory below Aiken.
                      pats [txInputs, txSignatories, txRedeemers] tx $ \case
                        [inputsD, sigsD, redsD] ->
                          pnonEmpty armFields $ \inIdxD afterIn ->
                            pthreadInput threadPolicy ownRef (pasList # inputsD) (pasInt # inIdxD) $ \addr _ name ->
                              pcancels
                                threadPolicy
                                Thread {ownHash = pscriptHashOf addr, name, prover = pasByteStr # proverData, state = pat 0 afterProver}
                                (pasList # sigsD)
                                (pasMap # redsD)
                                (pasInt # pat 0 afterIn)
                        _ -> perror
                    , -- 1: Continue(FoldInput | FinishInputs)
                      pats [txInputs, txReferenceInputs, txOutputs, txSignatories] tx $ \case
                        [inputsD, refsD, outputsD, sigsD] ->
                          let withParts body = plet (plam body) $ \k ->
                                pconstr (pat 0 armFields) $ \actArm args ->
                                  pcaseInt
                                    actArm
                                    [ -- 0: FoldInput(FoldArgs { input_index, output_index, spend_inputs_opening, value_witness })
                                      pfieldsN 4 (pconstrFields (pat 0 args)) $ \case
                                        [inIdxD, outIdxD, openingD, witnessD] -> \_ -> k # pconstant True # inIdxD # outIdxD # openingD # witnessD
                                        _ -> \_ -> perror
                                    , -- 1: FinishInputs { input_index, output_index, spend_inputs_opening }
                                      pfieldsN 3 args $ \case
                                        [inIdxD, outIdxD, openingD] -> \_ -> k # pconstant False # inIdxD # outIdxD # openingD # pconstant (I 0)
                                        _ -> \_ -> perror
                                    ]
                           in withParts $ \isFold inIdxD outIdxD openingD witnessD ->
                                plet (pasList # inputsD) $ \inputs ->
                                  pthreadInput threadPolicy ownRef inputs (pasInt # inIdxD) $ \addr ada name ->
                                    plet (pasByteStr # proverData) $ \prover ->
                                      plet (pscriptHashOf addr) $ \ownHash ->
                                        let thread = Thread {ownHash, name, prover, state = pat 0 afterProver}
                                         in pcontinues
                                              ProverOnly
                                              Preserve
                                              threadPolicy
                                              thread
                                              ada
                                              (pasList # sigsD)
                                              inputs
                                              (pconstant (I 0))
                                              (pindexFrom0 (pasInt # outIdxD) (pasList # outputsD))
                                              $ \nextHash nextState ->
                                                pconstr thread.state $ \optTag optFs ->
                                                  pguard (optTag #== 0) $
                                                    pfieldsN 7 (pconstrFields (pat 0 optFs)) $ \case
                                                      [badTxIdD, assetD, dirD, feeD, prevRootD, cursorD, deltaD] -> \_ ->
                                                        pconstr openingD $ \oTag oFs ->
                                                          pguard (oTag #== 0) $
                                                            pfieldsN 2 oFs $ \case
                                                              [compactD, carriageD] -> \_ ->
                                                                panchoredNativeTx (BodyTxOpening (pasByteStr # compactD)) (BodyAnchor (pasByteStr # badTxIdD) 0) $ \anchored ->
                                                                  panchoredFieldView anchored (pconstant spendInputsFieldIndex) carriageD (pasList # refsD) (pasByteStr # certPolicyD) $ \view ->
                                                                    plet (pasInt # cursorD) $ \cursor ->
                                                                      pif
                                                                        isFold
                                                                        ( pguard (view.fvStride #== pconstant spendInputStride) $
                                                                            plet (pspentInputClaimedQty (pasByteStr # prevRootD) (pfieldItemAt view cursor) witnessD assetD) $ \qty ->
                                                                              nextHash #== ownHash
                                                                                #&& nextState
                                                                                  #== pconstrOf
                                                                                    0
                                                                                    [ badTxIdD
                                                                                    , assetD
                                                                                    , dirD
                                                                                    , feeD
                                                                                    , prevRootD
                                                                                    , pI (cursor + 1)
                                                                                    , pI (pasInt # deltaD + qty)
                                                                                    ]
                                                                        )
                                                                        ( cursor #== pspendInputCount view
                                                                            #&& nextHash #== pasByteStr # step03HashD
                                                                            #&& nextState #== pconstrOf 0 [badTxIdD, assetD, dirD, feeD, deltaD]
                                                                        )
                                                              _ -> \_ -> perror
                                                      _ -> \_ -> perror
                        _ -> perror
                    ]
      ]

-- =============================================================================
-- 3. step_03.main
--    params: step_04_hash, thread_policy, field_cert_policy

-- | Sum matching asset entries in a decoded output's @(B unit, I qty)@ pair list.
psumOutputPairs ::
  Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PInteger :--> PInteger)
psumOutputPairs = phoistAcyclic $ pfix $ \self -> plam $ \targetUnit pairs acc ->
  pcaseList pairs acc $ \pair rest ->
    punpair pair $ \unitD qtyD ->
      self # targetUnit # rest # pif (pasByteStr # unitD #== targetUnit) (acc + pasInt # qtyD) acc

-- | Sum matching asset entries in a decoded mint item's @(B name, I qty)@ pair list.
psumMintPairs ::
  Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PInteger :--> PInteger)
psumMintPairs = phoistAcyclic $ pfix $ \self -> plam $ \targetNm pairs acc ->
  pcaseList pairs acc $ \pair rest ->
    punpair pair $ \nmD qtyD ->
      self # targetNm # rest # pif (pasByteStr # nmD #== targetNm) (acc + pasInt # qtyD) acc

valueNotPreservedStep03 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedStep03 = plam $ \step04HashD threadPolicy certPolicyD ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pfieldsN 5 (pconstrFields action) $ \case
          [inIdxD, outIdxD, compactD, outCarriageD, mintCarriageOptD] -> \_ ->
            continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              pconstr move.thread.state $ \optTag optFs ->
                pguard (optTag #== 0) $
                  pfieldsN 5 (pconstrFields (pat 0 optFs)) $ \case
                    [badTxIdD, assetD, dirD, feeD, deltaD] -> \_ ->
                      plet (pasList # move.field txReferenceInputs) $ \refs ->
                        plet (pasByteStr # certPolicyD) $ \certPolicy ->
                          panchoredNativeTx (BodyTxOpening (pasByteStr # compactD)) (BodyAnchor (pasByteStr # badTxIdD) 0) $ \anchored ->
                            panchoredFieldWalk anchored (pconstant outputsFieldIndex) outCarriageD refs certPolicy $ \outView outCp ->
                              let withFinalDelta k =
                                    pconstr assetD $ \aTag aFs ->
                                      pcaseInt
                                        aTag
                                        [ -- 0: AdaAsset
                                          pfoldOpenedField
                                            (outView, outCp)
                                            (pasInt # deltaD)
                                            (\acc _ outItem -> pdecodeMidgardTxOutputCbor outItem (\o -> acc - o.lovelace))
                                            $ \afterOut ->
                                              pguard (pisNone # mintCarriageOptD) $ k (afterOut - pasInt # feeD)
                                        , -- 1: TokenAsset { policy_id, asset_name }
                                          pfieldsN 2 aFs $ \case
                                            [polD, nmD] -> \_ ->
                                              plet (pasByteStr # polD) $ \pol ->
                                                plet (pasByteStr # nmD) $ \nm ->
                                                  plet (pol <> nm) $ \targetUnit ->
                                                    pfoldOpenedField
                                                      (outView, outCp)
                                                      (pasInt # deltaD)
                                                      (\acc _ outItem -> pdecodeMidgardTxOutputCbor outItem (\o -> acc - psumOutputPairs # targetUnit # o.assets # 0))
                                                      $ \afterOut ->
                                                        pconstr mintCarriageOptD $ \mTag mFs ->
                                                          pguard (mTag #== 0) $
                                                            panchoredFieldWalk anchored (pconstant mintFieldIndex) (pat 0 mFs) refs certPolicy $ \mintView mintCp ->
                                                              pfoldOpenedField
                                                                (mintView, mintCp)
                                                                afterOut
                                                                ( \acc _ mintItem ->
                                                                    pdecodeMintPolicyItemCbor mintItem $ \itemPol pairs ->
                                                                      pif (itemPol #== pol) (acc + psumMintPairs # nm # pairs # 0) acc
                                                                )
                                                                k
                                            _ -> \_ -> perror
                                        ]
                               in withFinalDelta $ \finalDelta ->
                                    move.nextHash #== pasByteStr # step04HashD
                                      #&& move.nextState #== pconstrOf 0 [badTxIdD, assetD, dirD, pI finalDelta]
                    _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx
