{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace CEK context finalization validators (P092: 6 validators /
12 handlers, all @Env@-free):

* @fraud_proofs/validation_trace/cek_context_finalize_authenticate.main@
  ('vtCekContextFinalizeAuthenticate')
* @fraud_proofs/validation_trace/cek_context_finalize_midgard.main@
  ('vtCekContextFinalizeMidgard')
* @fraud_proofs/validation_trace/cek_context_finalize_mint.main@
  ('vtCekContextFinalizeMint')
* @fraud_proofs/validation_trace/cek_context_finalize_observe.main@
  ('vtCekContextFinalizeObserve')
* @fraud_proofs/validation_trace/cek_context_finalize_spend.main@
  ('vtCekContextFinalizeSpend')
* @fraud_proofs/validation_trace/cek_context_finalize_withdraw.main@
  ('vtCekContextFinalizeWithdraw')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/one-step-context-finalize.ts@
reads @ContextControl@ and auxiliary evidence only and never decodes spend
redeemers. All 5 reachable spend validators route through
'pcontinueValidationTrace' (@ProverOnly@) and enforce D2 same-name
sibling-thread uniqueness; unread trailing fields on @ContextAction@ are D1
@ShapeOnly@.

Note on @cek_context_finalize_observe.main@: its Aiken body calls
@script_purpose_summary_v1(3, script_hash, subject, False)@, which
unconditionally returns @None@, so no transaction can ever be accepted by it.
-}
module Midgard.FaultProof.ValidationTrace.CekContextFinalize (
  vtCekContextFinalizeAuthenticate,
  vtCekContextFinalizeMidgard,
  vtCekContextFinalizeMint,
  vtCekContextFinalizeObserve,
  vtCekContextFinalizeSpend,
  vtCekContextFinalizeWithdraw,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.CekContext (
  pauxiliaryIsBound,
  pfinalized,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCekContext (
  cekRedeemerContextDomain,
  pemptyDataSummaryV1,
  pencodeDataSequenceSummaryV1,
  pdataSequenceSummaryIsWellFormed,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (pwithVtContextStep, pwithVtSpendUnpacked)
import Midgard.Lib.CekData (
  pboundedBlobRoot,
  pbytesDataSummary,
  pemptyDataListSummary,
  pprependDataListSummary,
  psmallConstrDataSummary,
 )
import Midgard.Lib.Context (pindexFrom0)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
 )
import Midgard.Lib.ScriptContext (
  pcardanoSpendScriptInfoFromDescriptor,
  pscriptPurposeSummary,
 )
import Midgard.Lib.ScriptDecode.Exec (pI)
import Midgard.Lib.ScriptProof (presolvedContextItemLeafHash)
import Midgard.Lib.ValidationMerkle (pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Shared spend skeleton -------------------------------------------------------

-- | Shared finalizer skeleton for @midgard@, @mint@, @spend@, and @withdraw@:
-- validates @stage == 10@, caller predicate on @(langTag, purposeKind)@,
-- @auxiliary_is_bound@, computes @script_info@, and checks @settle_script_hash@
-- + 'pfinalized'.
pfinalizeSummaryValidator ::
  Env ->
  ( forall s.
    Term s PInteger ->
    Term s PInteger ->
    Term s PByteString ->
    Term s PByteString ->
    Term s PData ->
    Term s (PMaybe PData)
  ) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
pfinalizeSummaryValidator env deriveInfo = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ pendingD auxD outHash outState ->
    plet (pat 0 (pconstrFields pendingD)) $ \stagedD ->
      pats [0, 1] (pconstrFields stagedD) $ \case
        [boundD, contextD] ->
          pats [0, 1, 3, 5, 6] (pconstrFields contextD) $ \case
            [stageD, langD, purpKindD, shD, subjD] ->
              pguard (pasInt # stageD #== 10 #&& (pauxiliaryIsBound # boundD # auxD)) $
                pmatch (deriveInfo (pasInt # langD) (pasInt # purpKindD) (pasByteStr # shD) (pasByteStr # subjD) auxD) $ \case
                  PNothing -> perror
                  PJust infoD ->
                    outHash #== pasByteStr # settleHashD
                      #&& outState #== pfinalized # pendingD # stagedD # infoD
            _ -> perror
        _ -> perror

-- | Direct 28-byte @DataSummaryV1@ without linking 'pdecodeMidgardTxInputCbor'.
phash28Sum :: Term s PByteString -> Term s PData
phash28Sum h = pbytesDataSummary # 28 # (pboundedBlobRoot # h)

psmall1 :: Integer -> Term s PData -> Term s PData
psmall1 tag x = psmallConstrDataSummary # pconstant tag # (pprependDataListSummary # x # pemptyDataListSummary)

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/validation_trace/cek_context_finalize_authenticate.main@.

Parameters: @summary_script_hashes@, @computation_thread_policy_id@.
-}
vtCekContextFinalizeAuthenticate :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextFinalizeAuthenticate env = plam $ \summaryHashesD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ stagedD auxD outHash outState ->
    pats [0, 1, 2] (pconstrFields stagedD) $ \case
      [boundD, contextD, nativeD] ->
        pats [0, 1, 3, 4, 6, 8] (pconstrFields contextD) $ \case
          [stageD, langD, purpKindD, purpIdxD, subjD, redCtxHashD] ->
            pguard (pasInt # stageD #== 10 #&& (pauxiliaryIsBound # boundD # auxD)) $
              plet (pasInt # langD #== 128) $ \midgard ->
                plet (pasInt # purpKindD) $ \purpKind ->
                  plet
                    ( pif
                        (pinvert midgard #&& purpKind #== 0)
                        ( pconstr auxD $ \aTag aFs ->
                            pguard (aTag #== 20) $
                              pfieldsN 5 aFs $ \case
                                [redeemersD, idxD, keyD, descD, sibsD] -> \more ->
                                  pnoMore more $
                                    plet (pasInt # idxD) $ \idx ->
                                      plet (pasByteStr # keyD) $ \key ->
                                        pats [3, 5] (pconstrFields nativeD) $ \case
                                          [resCntD, resPeaksD] ->
                                            pguard
                                              ( idx #== (pasInt # purpIdxD)
                                                  #&& key #== (pasByteStr # subjD)
                                                  #&& pverifyMembership
                                                    # (pasInt # resCntD)
                                                    # (pasList # resPeaksD)
                                                    # idx
                                                    # presolvedContextItemLeafHash 0 idx key (pasByteStr # descD)
                                                    # (pasList # sibsD)
                                              )
                                              redeemersD
                                          _ -> perror
                                _ -> \_ -> error "pfieldsN 5 binds five fields"
                        )
                        ( pconstr auxD $ \aTag aFs ->
                            pguard (aTag #== 19) $
                              pnonEmpty aFs $ \redeemersD more ->
                                pnoMore more redeemersD
                        )
                    )
                    $ \redeemersD ->
                      plet (pasInt # pat 8 (pconstrFields nativeD)) $ \redCnt ->
                        pconstr redeemersD $ \rTag rFs ->
                          pguard (rTag #== 0) $
                            pfieldsN 7 rFs $ \case
                              [cursorD, mapItemsD, scanHashD, redLeafD, actPurpD, curRedD, purpBoundD] -> \more ->
                                pnoMore more $
                                  plet (pasInt # cursorD) $ \cursor ->
                                    plet (pasInt # purpBoundD) $ \purpBound ->
                                      pconstr curRedD $ \crTag crFs ->
                                        pguard (crTag #== 0) $
                                          pfieldsN 3 crFs $ \case
                                            [crRootD, crLenD, crMemD] -> \moreCr ->
                                              pnoMore moreCr $
                                                plet (pasByteStr # crRootD) $ \crRoot ->
                                                  plet (pasInt # crLenD) $ \crLen ->
                                                    plet (pasInt # crMemD) $ \crMem ->
                                                      let wfOk =
                                                            cursor #== redCnt
                                                              #&& 0 #<= cursor
                                                              #&& 0 #<= purpBound
                                                              #&& (pdataSequenceSummaryIsWellFormed # mapItemsD)
                                                              #&& (pasInt # pat 1 (pconstrFields mapItemsD)) #<= cursor
                                                              #&& pasByteStr # scanHashD #== pconstant ""
                                                              #&& pasByteStr # redLeafD #== pconstant ""
                                                              #&& actPurpD #== pemptyDataSummaryV1
                                                              #&& plengthBS # crRoot #== 32
                                                              #&& 0 #<= crLen
                                                              #&& 0 #<= crMem
                                                          -- Since active_scan_hash == "", active_redeemer_leaf == "",
                                                          -- and active_purpose == empty_data_summary_v1(), their
                                                          -- canonical CBOR bytes are the constant "\x40\x40\x83\x40\x00\x00".
                                                          hashOk =
                                                            pblake2b_256
                                                              # ( pconstant (cekRedeemerContextDomain <> "\x87")
                                                                    <> (pserialiseData # pI cursor)
                                                                    <> (pencodeDataSequenceSummaryV1 # mapItemsD)
                                                                    <> pconstant "\x40\x40\x83\x40\x00\x00\x83\x58\x20"
                                                                    <> crRoot
                                                                    <> (pserialiseData # pI crLen)
                                                                    <> (pserialiseData # pI crMem)
                                                                    <> (pserialiseData # pI purpBound)
                                                                )
                                                              #== (pasByteStr # redCtxHashD)
                                                       in pguard (wfOk #&& hashOk) $
                                                            plet (pif midgard 4 purpKind) $ \route ->
                                                              pguard (0 #<= route) $
                                                                outHash #== pasByteStr # pindexFrom0 route (pasList # summaryHashesD)
                                                                  #&& outState #== pconstrOf 0 [stagedD, mapItemsD, curRedD]
                                            _ -> \_ -> error "pfieldsN 3 binds three fields"
                              _ -> \_ -> error "pfieldsN 7 binds seven fields"
          _ -> perror
      _ -> perror

{- | @fraud_proofs/validation_trace/cek_context_finalize_midgard.main@.

Parameters: @settle_script_hash@, @computation_thread_policy_id@.
-}
vtCekContextFinalizeMidgard :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextFinalizeMidgard env =
  pfinalizeSummaryValidator env $ \lang purpKind sh subj _ ->
    pguard (lang #== 128) $ pscriptPurposeSummary # purpKind # sh # subj # pconstant True

{- | @fraud_proofs/validation_trace/cek_context_finalize_mint.main@.

Parameters: @settle_script_hash@, @computation_thread_policy_id@.
-}
vtCekContextFinalizeMint :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextFinalizeMint env =
  pfinalizeSummaryValidator env $ \lang purpKind sh _ _ ->
    pguard (lang #/= 128 #&& purpKind #== 1 #&& plengthBS # sh #== 28) $
      pcon (PJust (psmall1 0 (phash28Sum sh)))

{- | @fraud_proofs/validation_trace/cek_context_finalize_observe.main@.

Parameters: @settle_script_hash@, @computation_thread_policy_id@.
Rejects all @Continue@ steps (@script_purpose_summary_v1(3, _, _, False)@ is
always @None@) while still allowing expired threads to release via
@rTag == 0@ ('pwithVtSpendUnpacked').
-}
vtCekContextFinalizeObserve :: Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextFinalizeObserve = plam $ \_ threadPolicyD ctx ->
  pwithVtSpendUnpacked (pasByteStr # threadPolicyD) ctx $ \_ _ _ _ _ _ -> perror

{- | @fraud_proofs/validation_trace/cek_context_finalize_spend.main@.

Parameters: @settle_script_hash@, @computation_thread_policy_id@.
-}
vtCekContextFinalizeSpend :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextFinalizeSpend env =
  pfinalizeSummaryValidator env $ \lang purpKind _ subj auxD ->
    pguard (lang #/= 128 #&& purpKind #== 0) $
      pconstr auxD $ \aTag aFs ->
        pguard (aTag #== 20) $
          pfieldsN 5 aFs $ \case
            [_, _, _, descD, _] -> \more ->
              pnoMore more $ pcardanoSpendScriptInfoFromDescriptor # subj # (pasByteStr # descD)
            _ -> \_ -> error "pfieldsN 5 binds five fields"

{- | @fraud_proofs/validation_trace/cek_context_finalize_withdraw.main@.

Parameters: @settle_script_hash@, @computation_thread_policy_id@.
-}
vtCekContextFinalizeWithdraw :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextFinalizeWithdraw env =
  pfinalizeSummaryValidator env $ \lang purpKind sh _ _ ->
    pguard (lang #/= 128 #&& purpKind #== 2 #&& plengthBS # sh #== 28) $
      pcon (PJust (psmall1 2 (psmall1 1 (phash28Sum sh))))
