{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Port of the @mint_authorization@ fault-proof family (P077+P078:
@lib/midgard/fraud-proofs/mint-authorization/{mint-scan,witness-scan,evaluate}.ak@
and the six unported validators beside the already-landed @step_05@ finalizer in
"Midgard.Validators.FaultProofs.Finalizers"):

* @fraud_proofs/mint_authorization/step_01.main@ ('mintAuthorizationStep01')
* @fraud_proofs/mint_authorization/step_02.main@ ('mintAuthorizationStep02')
* @fraud_proofs/mint_authorization/step_03.main@ ('mintAuthorizationStep03')
* @fraud_proofs/mint_authorization/step_04.main@ ('mintAuthorizationStep04')
* @fraud_proofs/mint_authorization/evaluate.main@ ('mintAuthorizationEvaluate')
* @fraud_proofs/mint_authorization/witness_scan.main@ ('mintAuthorizationWitnessScan')

Off-chain decoder audit: @demo/midgard-fault-proofs/src/mint-authorization/@
decodes only step datums and @Proof@, never spend redeemers. All six validators
enforce D2 same-name sibling-thread uniqueness via "Midgard.FaultProof.Step" /
'Midgard.FaultProof.Thread.pthreadInput'. Helpers are plain non-hoisted lambdas
so the @Cancel@ arm pays zero thunk allocation for @Continue@-only code.
-}
module Midgard.FaultProof.MintAuthorization (
  -- * Constants
  mintScanBatchSize,
  witnessScanBatchSize,
  evaluateMaxOps,
  maxChunkBytes,
  maxWitnessChunks,
  maxEvaluateChunks,

  -- * Validators
  mintAuthorizationStep01,
  mintAuthorizationStep02,
  mintAuthorizationStep03,
  mintAuthorizationStep04,
  mintAuthorizationEvaluate,
  mintAuthorizationWitnessScan,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Env (Env)
import Midgard.FaultProof.Common (phash28)
import Midgard.FaultProof.FieldOpening (
  Anchor (..),
  addressWitnessesFieldIndex,
  mintFieldIndex,
  pfoldOpenedField,
  popenedCommittedPreimage,
  popenedFieldView,
  referenceInputsFieldIndex,
  scriptWitnessesFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.MintAuthorization.Engine (
  PNativeScriptVerdictV1 (..),
  directionScriptAbsent,
  directionScriptUnsatisfied,
  pevaluateNativeScriptV1,
 )
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Move (..), classicStep, indexedStep)
import Midgard.FaultProof.StructuredDataCarriage (presolve)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (EventPreState (..), peventPreStateV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LinkedList (pnodeKey)
import Midgard.Lib.Mpf.Proof qualified as MpfProof
import Midgard.Lib.NativeScript.Scan (
  PNativeFrameResultV1 (..),
  PNativeScriptTokenV1 (..),
  PVersionedScriptHeaderV1 (..),
  afterNode,
  allNode,
  atLeastNode,
  beforeNode,
  maxNativeScriptDepth,
  maxNativeScriptNodes,
  papplyChildV1,
  pemptyContainerResultV1,
  pframeForTokenV1,
  pframeFromData,
  phashFrameV1,
  ptokenAtV1,
  pversionedScriptHeaderV1,
  signatureNode,
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Codec.Heads (
  pdecodeCanonicalBytesAt,
  pdecodeCanonicalIntAt,
  pdecodeCanonicalMapHeaderAt,
 )
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  TxCompactView (..),
  pverifyTxCompactCborV1,
 )
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.FieldAccess (
  maxTransactionAggregateFieldBytes,
  pdecodeArrayHeader,
  pfieldCommitment,
 )
import Midgard.Lib.NativeTx.FieldAccess.Doors (
  Source (..),
  pmaterialisedFieldPreimage,
  pwitnessSetData,
 )
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (..),
  Half (..),
  Verified (..),
  pfieldItemCount,
  pfieldView,
  pwitnessSet,
 )
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputAt)
import Midgard.Lib.NativeTx.MachineWalk.Opening (pwalkAtStart)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Machine (pscriptHash)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- Constants -------------------------------------------------------------------

mintScanBatchSize, witnessScanBatchSize, evaluateMaxOps :: Integer
mintScanBatchSize = 32
witnessScanBatchSize = 16
evaluateMaxOps = 16

maxChunkBytes, maxWitnessChunks, maxEvaluateChunks :: Integer
maxChunkBytes = 15_148
maxWitnessChunks = 3
maxEvaluateChunks = 5

-- | @ledger_state.L2TransactionEventKey@ constructor index in @EventKey@.
l2TransactionEventKeyTag :: Integer
l2TransactionEventKeyTag = 2

-- Shared low-level helpers (non-hoisted for zero Cancel cost) -----------------

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

paddrWitnessKeyHash101 :: Term s PByteString -> Term s PByteString
paddrWitnessKeyHash101 item =
  pguard (plengthBS # item #== 101 #&& pbytesAre item 0 "\x82\x58\x20" #&& pbytesAre item 35 "\x58\x40") $
    pblake2b_224 # (psliceBS # 3 # 32 # item)

pversionedScriptHashCanonical :: Term s PByteString -> Term s PByteString
pversionedScriptHashCanonical item =
  pmatch (pversionedScriptHeaderV1 # item # (plengthBS # item)) $ \case
    PNothing -> perror
    PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 lang payOff payLen) ->
      pscriptHash lang (psliceBS # payOff # payLen # item)

{- | Single-pass chunk loader for @evaluate.chunks@ / @evaluate.raw_chunks@:
reads @1 .. maxChunks@ reference inputs whose inline datums are non-empty byte
strings of at most @maxChunkBytes@, returning the concatenated payload and the
ordered @List<ByteArray>@ of their Blake2b-256 digests (as @PBuiltinList PData@).
-}
preadChunksAndHashes ::
  forall s r.
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  (Term s PByteString -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
preadChunksAndHashes maxChunks indices refs k =
  let go :: Term s (PBuiltinList PData :--> PInteger :--> PPair PByteString (PBuiltinList PData))
      go = pfix $ \self -> plam $ \xs count ->
        pcaseList
          xs
          (pguard (0 #< count #&& count #<= maxChunks) (pcon (PPair (pconstant "") (pcon PNil))))
          $ \idxD rest ->
            pinput (pindexFrom0 (pasInt # idxD) refs) $ \_ output ->
              plet (pasByteStr # pinlineDatum (pat 2 (pconstrFields output))) $ \part ->
                plet (plengthBS # part) $ \len ->
                  pguard (0 #< len #&& len #<= pconstant maxChunkBytes) $
                    pmatch (self # rest # (count + 1)) $ \(PPair tailBytes tailHashes) ->
                      pcon (PPair (part <> tailBytes) (pconsBuiltin # pB (pblake2b_256 # part) # tailHashes))
   in pmatch (go # indices # 0) $ \(PPair bytes hashes) -> k bytes hashes

{- | Single-pass chunk loader + authenticator for @evaluate.authenticate_payload@
and @witness_scan.authenticate@: checks count in @[1 .. maxChunks]@, each chunk
length in @[1 .. maxChunkBytes]@, exact lockstep match against @expectedHashes@,
and exact concatenated length @expectedLen@.
-}
pauthenticateChunks ::
  forall s.
  Integer ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString
pauthenticateChunks maxChunks indices expectedHashes expectedLen refs =
  let go :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PByteString :--> PByteString)
      go = pfix $ \self -> plam $ \idxs hs count acc ->
        pcaseList
          idxs
          (pguard (pisEmpty hs #&& 0 #< count #&& count #<= pconstant maxChunks #&& plengthBS # acc #== expectedLen) acc)
          $ \idxD restIdx ->
            pnonEmpty hs $ \hD restH ->
              pinput (pindexFrom0 (pasInt # idxD) refs) $ \_ output ->
                plet (pasByteStr # pinlineDatum (pat 2 (pconstrFields output))) $ \part ->
                  plet (plengthBS # part) $ \len ->
                    pguard (0 #< len #&& len #<= pconstant maxChunkBytes #&& pblake2b_256 # part #== pasByteStr # hD) $
                      self # restIdx # restH # (count + 1) # (acc <> part)
   in go # indices # expectedHashes # 0 # pconstant ""

-- Step 01 (@validators/fraud-proofs/mint-authorization/step-01.ak@) -----------

{- | @fraud_proofs/mint_authorization/step_01.main@.

Parameters in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
mintAuthorizationStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintAuthorizationStep01 env = plam $ \step02HashD threadPolicy hubOracle ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        nativeTxContinue
          env
          hubOracle
          (pat 0 (pconstrFields action))
          continue
          ( \ntx ->
              pmatch ntx.view.validityCode (\case PJust code -> code #== 0; PNothing -> pconstant False)
                #&& ntx.move.nextHash #== pasByteStr # step02HashD
                #&& pconstr
                  ntx.move.nextState
                  ( \tag fs ->
                      tag #== 0
                        #&& pfieldsN
                          4
                          fs
                          ( \case
                              [txIdD, wsHashD, startD, endD] -> \extra ->
                                pnoMore extra $
                                  pasByteStr # txIdD #== ntx.txId
                                    #&& pasByteStr # wsHashD #== ntx.view.witnessSetHash
                                    #&& pasInt # startD #== ntx.view.body.validityIntervalStart
                                    #&& pasInt # endD #== ntx.view.body.validityIntervalEnd
                              _ -> \_ -> perror
                          )
                  )
          )
    )
    ctx

-- Step 02 (@validators/fraud-proofs/mint-authorization/step-02.ak@) -----------

data PMintScanCtrl (s :: S) = PMintScanCtrl
  { msItemCount :: Term s PInteger
  , msItemIndex :: Term s PInteger
  , msCursor :: Term s PInteger
  , msItemEnd :: Term s PInteger
  , msRemAssets :: Term s PInteger
  , msPrevAsset :: Term s (PMaybe PByteString)
  , msPolicyId :: Term s PByteString
  , msSelectedComplete :: Term s PBool
  }
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PMintScanCtrl instance PlutusType PMintScanCtrl

pmintScanCtrlFromData :: Term s PData -> Term s PMintScanCtrl
pmintScanCtrlFromData ctrlD =
  pfieldsN 8 (pconstrFields ctrlD) $ \case
    [cntD, idxD, curD, endD, remD, prevOptD, polD, doneD] -> \_ ->
      plet
        ( pconstr prevOptD $ \pTag pFs ->
            pcaseInt pTag [pcon (PJust (pasByteStr # pat 0 pFs)), pcon PNothing]
        )
        $ \prevOpt ->
          pcon $
            PMintScanCtrl
              (pasInt # cntD)
              (pasInt # idxD)
              (pasInt # curD)
              (pasInt # endD)
              (pasInt # remD)
              prevOpt
              (pasByteStr # polD)
              (pfromBoolData # doneD)
    _ -> \_ -> perror

pmintScanAdvance ::
  forall s.
  Term s PMintScanCtrl ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PMintScanCtrl
pmintScanAdvance ctrl bytes policyIdx batch =
  plet (plengthBS # bytes) $ \totalLen ->
    pmatch ctrl $ \(PMintScanCtrl itemCnt initIdx initCur initEnd initRem initPrev initPol initDone) ->
      let loop ::
            Term
              s
              ( PInteger
                  :--> PInteger
                  :--> PInteger
                  :--> PInteger
                  :--> PMaybe PByteString
                  :--> PByteString
                  :--> PBool
                  :--> PInteger
                  :--> PMintScanCtrl
              )
          loop = pfix $ \self -> plam $ \idx cur itemEnd remAssets prevAsset polId selDone remaining ->
            pif
              (remaining #== 0 #|| idx #== itemCnt)
              (pcon (PMintScanCtrl itemCnt idx cur itemEnd remAssets prevAsset polId selDone))
              ( pif
                  (0 #< remAssets)
                  ( pdecodeCanonicalBytesAt bytes cur $ \afterName assetName ->
                      pguard
                        ( plengthBS # assetName #<= 32
                            #&& pmatch prevAsset (\case PNothing -> pconstant True; PJust prev -> prev #< assetName)
                        )
                        $ pdecodeCanonicalIntAt bytes afterName $ \afterQty qty ->
                          pguard (qty #/= 0 #&& afterQty #<= itemEnd) $
                            plet (remAssets - 1) $ \left ->
                              pguard (left #/= 0 #|| afterQty #== itemEnd) $
                                plet (left #== 0) $ \finished ->
                                  self
                                    # pif finished (idx + 1) idx
                                    # afterQty
                                    # itemEnd
                                    # left
                                    # pcon (PJust assetName)
                                    # polId
                                    # finished
                                    # (remaining - 1)
                  )
                  ( pguard (idx #< itemCnt) $
                      pdecodeCanonicalBytesAt bytes cur $ \next item ->
                        pguard (next #<= totalLen) $
                          pif
                            (idx #== policyIdx)
                            ( pguard (pinvert selDone) $
                                plet (next - plengthBS # item) $ \start ->
                                  pguard (pbyteAt bytes start #== 130) $
                                    pdecodeCanonicalBytesAt bytes (start + 1) $ \afterPol newPol ->
                                      pguard (plengthBS # newPol #== 28) $
                                        pdecodeCanonicalMapHeaderAt bytes afterPol $ \afterMap assetCnt ->
                                          pguard (0 #< assetCnt #&& afterMap #< next) $
                                            self # idx # afterMap # next # assetCnt # pcon PNothing # newPol # selDone # (remaining - 1)
                            )
                            (self # (idx + 1) # next # itemEnd # remAssets # prevAsset # polId # selDone # (remaining - 1))
                  )
              )
       in loop # initIdx # initCur # initEnd # initRem # initPrev # initPol # initDone # batch

{- | @fraud_proofs/mint_authorization/step_02.main@.

Parameters in blueprint order: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
mintAuthorizationStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintAuthorizationStep02 = plam $ \step03HashD threadPolicy certPolD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm args stateD move ->
        pconstr stateD $ \sTag sFs ->
          plet (pasByteStr # pat 0 sFs) $ \badTxId ->
            plet (pasList # move.field txReferenceInputs) $ \refs ->
              plet (pcaseInt arm [pat 5 args, pat 1 args, pat 0 args]) $ \mintOpening ->
                plet
                  (popenedCommittedPreimage mintOpening (BodyAnchor badTxId 0) (pconstant mintFieldIndex) refs (pasByteStr # certPolD))
                  $ \bytes ->
                    plet (plengthBS # bytes) $ \totalLen ->
                      plet
                        ( plam $ \wsHash valStart valEnd priorRoot polIdx dir fieldHash ctrl ->
                            pmatch ctrl $ \(PMintScanCtrl _ initCur _ _ _ _ _ _) ->
                              pmatch (pmintScanAdvance ctrl bytes polIdx (pconstant mintScanBatchSize)) $
                                \(PMintScanCtrl nCnt nIdx nCur nEnd nRem nPrev nPol nDone) ->
                                  pif
                                    (nIdx #== nCnt #&& nCur #== totalLen #&& nRem #== 0 #&& nDone #&& plengthBS # nPol #== 28)
                                    ( move.nextHash #== pasByteStr # step03HashD
                                        #&& pconstr
                                          move.nextState
                                          ( \t fs ->
                                              t #== 0
                                                #&& pfieldsN
                                                  7
                                                  fs
                                                  ( \case
                                                      [oPol, oDir, oTx, oWs, oStart, oEnd, oRoot] -> \ex ->
                                                        pnoMore ex $
                                                          pasByteStr # oPol #== nPol
                                                            #&& pasInt # oDir #== dir
                                                            #&& pasByteStr # oTx #== badTxId
                                                            #&& pasByteStr # oWs #== wsHash
                                                            #&& pasInt # oStart #== valStart
                                                            #&& pasInt # oEnd #== valEnd
                                                            #&& pasByteStr # oRoot #== priorRoot
                                                      _ -> \_ -> perror
                                                  )
                                          )
                                    )
                                    ( -- Every step of mint_scan.advance strictly increases cursor; checking
                                      -- nCur /= initCur is exact for `next != control` (and guards progress).
                                      nCur #/= initCur
                                        #&& nIdx #< nCnt
                                        #&& move.nextHash #== move.thread.ownHash
                                        #&& pconstr
                                          move.nextState
                                          ( \t fs ->
                                              t #== 1
                                                #&& pfieldsN
                                                  9
                                                  fs
                                                  ( \case
                                                      [oTx, oWs, oStart, oEnd, oRoot, oPolIdx, oDir, oFH, oCtrl] -> \ex ->
                                                        pnoMore ex $
                                                          pasByteStr # oTx #== badTxId
                                                            #&& pasByteStr # oWs #== wsHash
                                                            #&& pasInt # oStart #== valStart
                                                            #&& pasInt # oEnd #== valEnd
                                                            #&& pasByteStr # oRoot #== priorRoot
                                                            #&& pasInt # oPolIdx #== polIdx
                                                            #&& pasInt # oDir #== dir
                                                            #&& pasByteStr # oFH #== fieldHash
                                                            #&& pconstr
                                                              oCtrl
                                                              ( \cTag cFs ->
                                                                  cTag #== 0
                                                                    #&& pfieldsN
                                                                      8
                                                                      cFs
                                                                      ( \case
                                                                          [cCnt, cIdx, cCur, cEnd, cRem, cPrev, cPol, cDone] -> \exC ->
                                                                            pnoMore exC $
                                                                              pasInt # cCnt #== nCnt
                                                                                #&& pasInt # cIdx #== nIdx
                                                                                #&& pasInt # cCur #== nCur
                                                                                #&& pasInt # cEnd #== nEnd
                                                                                #&& pasInt # cRem #== nRem
                                                                                #&& pconstr
                                                                                  cPrev
                                                                                  ( \pTag pFs ->
                                                                                      pmatch nPrev $ \case
                                                                                        PNothing -> pTag #== 1 #&& pisEmpty pFs
                                                                                        PJust prevBS ->
                                                                                          pTag #== 0
                                                                                            #&& pnonEmpty pFs (\pD exP -> pnoMore exP (pasByteStr # pD #== prevBS))
                                                                                  )
                                                                                #&& pasByteStr # cPol #== nPol
                                                                                #&& cDone #== pboolData nDone
                                                                          _ -> \_ -> perror
                                                                      )
                                                              )
                                                      _ -> \_ -> perror
                                                  )
                                          )
                                    )
                        )
                        $ \runScan ->
                          pif
                            (arm #== 2)
                            ( pguard (sTag #== 1) $
                                pfieldsN 9 sFs $ \case
                                  [_, wsHashD, valStartD, valEndD, priorRootD, polIdxD, dirD, fieldHashD, ctrlD] -> \_ ->
                                    plet (pasByteStr # fieldHashD) $ \fieldHash ->
                                      pguard (pfieldCommitment bytes #== fieldHash) $
                                        runScan
                                          # (pasByteStr # wsHashD)
                                          # (pasInt # valStartD)
                                          # (pasInt # valEndD)
                                          # (pasByteStr # priorRootD)
                                          # (pasInt # polIdxD)
                                          # (pasInt # dirD)
                                          # fieldHash
                                          # pmintScanCtrlFromData ctrlD
                                  _ -> \_ -> perror
                            )
                            ( pguard (sTag #== 0) $
                                pfieldsN 4 sFs $ \case
                                  [_, wsHashD, valStartD, valEndD] -> \_ ->
                                    let runClaim headerD evProofD tsProofD polIdxD dirD =
                                          plet (pasInt # dirD) $ \dir ->
                                            plet (pasInt # polIdxD) $ \polIdx ->
                                              pguard
                                                ( phash28 headerD #== pnodeKey 4 move.thread.name
                                                    #&& (dir #== pconstant directionScriptAbsent #|| dir #== pconstant directionScriptUnsatisfied)
                                                    #&& totalLen #<= pconstant maxTransactionAggregateFieldBytes
                                                )
                                                $ pdecodeArrayHeader bytes $ \initCur itemCnt ->
                                                  pguard (0 #<= polIdx #&& polIdx #< itemCnt) $
                                                    peventPreStateV1 headerD (pconstrOf l2TransactionEventKeyTag [pB badTxId]) evProofD tsProofD $ \eps ->
                                                      runScan
                                                        # (pasByteStr # wsHashD)
                                                        # (pasInt # valStartD)
                                                        # (pasInt # valEndD)
                                                        # eps.preRoot
                                                        # polIdx
                                                        # dir
                                                        # pfieldCommitment bytes
                                                        # pcon (PMintScanCtrl itemCnt 0 initCur 0 0 (pcon PNothing) (pconstant "") (pconstant False))
                                     in pif
                                          (arm #== 0)
                                          ( pfieldsN 5 args $ \case
                                              [hD, evD, tsD, piD, dirD] -> \_ -> runClaim hD evD tsD piD dirD
                                              _ -> \_ -> perror
                                          )
                                          ( pconstr (presolve # pat 0 args # refs) $ \cTag cFs ->
                                              pguard (cTag #== 0) $
                                                pfieldsN 5 cFs $ \case
                                                  [hD, evD, tsD, piD, dirD] -> \_ -> runClaim hD evD tsD piD dirD
                                                  _ -> \_ -> perror
                                          )
                                  _ -> \_ -> perror
                            )
    )
    ctx

-- Step 03 (@validators/fraud-proofs/mint-authorization/step-03.ak@) -----------

pexpectStep04State ::
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
pexpectStep04State stD policyId badTxId priorRoot fieldIdx cursor =
  pconstr stD $ \t fs ->
    t #== 0
      #&& pfieldsN
        5
        fs
        ( \case
            [oPol, oTx, oRoot, oFIdx, oCur] -> \ex ->
              pnoMore ex $
                pasByteStr # oPol #== policyId
                  #&& pasByteStr # oTx #== badTxId
                  #&& pasByteStr # oRoot #== priorRoot
                  #&& pasInt # oFIdx #== fieldIdx
                  #&& pasInt # oCur #== cursor
            _ -> \_ -> perror
        )

pexpectStep05State :: Term s PData -> Term s PByteString -> Term s PInteger -> Term s PBool
pexpectStep05State stD policyId dir =
  pconstr stD $ \t fs ->
    t #== 0
      #&& pfieldsN
        2
        fs
        ( \case
            [oPol, oDir] -> \ex ->
              pnoMore ex (pasByteStr # oPol #== policyId #&& pasInt # oDir #== dir)
            _ -> \_ -> perror
        )

{- | @fraud_proofs/mint_authorization/step_03.main@.

Parameters in blueprint order: @step_04_validator_script_hash@,
@step_05_validator_script_hash@, @evaluate_validator_script_hash@,
@witness_scan_validator_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@.

Note: constructor 2 (@StartUnsatisfied@) places @script_length@ at field 0 and
@(input_index, output_index)@ at fields 1 and 2, whereas constructors 0, 1, 3
place @(input_index, output_index)@ at fields 0 and 1. All four arms share one
compiled @WitnessAnchor@ verification, one walked-field door (arms 0 & 1), and
one materialised-preimage door (arms 2 & 3).
-}
mintAuthorizationStep03 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
mintAuthorizationStep03 = plam $ \step04HashD step05HashD evalHashD witScanHashD threadPolicy certPolD ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \payload continue ->
        pconstr payload $ \arm fs ->
          pguard (0 #<= arm #&& arm #<= 3) $
            plet (pif (arm #== 2) (pat 1 fs) (pat 0 fs)) $ \inIdxD ->
              plet (pif (arm #== 2) (pat 2 fs) (pat 1 fs)) $ \outIdxD ->
                continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                  pconstr move.thread.state $ \optTag optFs ->
                    pguard (optTag #== 0) $
                      pfieldsN 7 (pconstrFields (pat 0 optFs)) $ \case
                        [polD, dirD, txIdD, wsHashD, startD, endD, priorRootD] -> \_ ->
                          plet (arm #== 0 #|| arm #== 3) $ \isDirA ->
                            pguard (pasInt # dirD #== pif isDirA (pconstant directionScriptAbsent) (pconstant directionScriptUnsatisfied)) $
                              plet (pasByteStr # polD) $ \policyId ->
                                plet (pasByteStr # txIdD) $ \badTxId ->
                                  plet (pasList # move.field txReferenceInputs) $ \refs ->
                                    plet (pasByteStr # certPolD) $ \certPol ->
                                      plet (pif (arm #== 0) (pat 2 fs) (pif (arm #== 2) (pat 4 fs) (pat 3 fs))) $ \openingD ->
                                        pconstr openingD $ \oTag oFs ->
                                          pguard (oTag #== 1) $
                                            pfieldsN 3 oFs $ \case
                                              [compactD, wsDataD, carriage] -> \_ ->
                                                pverifyTxCompactCborV1 0 badTxId (pasByteStr # compactD) $ \cView ->
                                                  pguard (cView.witnessSetHash #== pasByteStr # wsHashD) $
                                                    let verified = Verified badTxId cView
                                                        fieldIdx = pif isDirA (pconstant scriptWitnessesFieldIndex) (pconstant addressWitnessesFieldIndex)
                                                     in pif
                                                          (arm #< 2)
                                                          ( pwitnessSetData wsDataD $ \_ wsEnc ->
                                                              pwitnessSet wsEnc $ \ws ->
                                                                pfieldView WitnessField Walked verified ws fieldIdx carriage refs certPol $ \_ view ->
                                                                  pwalkAtStart badTxId fieldIdx view $ \chk ->
                                                                    pif
                                                                      (arm #== 0)
                                                                      ( -- 0: WitnessAbsence
                                                                        pfoldOpenedField
                                                                          (view, chk)
                                                                          (pconstant False)
                                                                          (\found _ item -> found #|| pversionedScriptHashCanonical item #== policyId)
                                                                          $ \present ->
                                                                            pinvert present
                                                                              #&& move.nextHash #== pasByteStr # step04HashD
                                                                              #&& pexpectStep04State
                                                                                move.nextState
                                                                                policyId
                                                                                badTxId
                                                                                (pasByteStr # priorRootD)
                                                                                (pconstant referenceInputsFieldIndex)
                                                                                0
                                                                      )
                                                                      ( -- 1: EvaluateUnsatisfied
                                                                        plet (pasByteStr # pat 2 fs) $ \scriptBytes ->
                                                                          pguard (pscriptHash 0 scriptBytes #== policyId) $
                                                                            pfoldOpenedField
                                                                              (view, chk)
                                                                              (pcon PNil)
                                                                              (\acc _ item -> pconsBuiltin # paddrWitnessKeyHash101 item # acc)
                                                                              $ \signerHashes ->
                                                                                pmatch (pevaluateNativeScriptV1 # scriptBytes # signerHashes # (pasInt # startD) # (pasInt # endD)) $ \case
                                                                                  PScriptEvaluated sat ->
                                                                                    pinvert sat
                                                                                      #&& move.nextHash #== pasByteStr # step05HashD
                                                                                      #&& pexpectStep05State move.nextState policyId (pconstant directionScriptUnsatisfied)
                                                                                  _ -> pconstant False
                                                                      )
                                                          )
                                                          ( -- 2: StartUnsatisfied / 3: StartAbsence
                                                            plet (pmaterialisedFieldPreimage (Compact verified (Just wsDataD)) fieldIdx carriage refs certPol) $ \committed ->
                                                              plet (pif (arm #== 2) (pat 3 fs) (pat 2 fs)) $ \chunkIdxsD ->
                                                                preadChunksAndHashes (pif (arm #== 2) (pconstant maxEvaluateChunks) (pconstant maxWitnessChunks)) (pasList # chunkIdxsD) refs $ \raw chunkHashes ->
                                                                  plet (plengthBS # raw) $ \rawLen ->
                                                                    pif
                                                                      (arm #== 3)
                                                                      ( -- 3: StartAbsence -> witness_scan.State
                                                                        pguard (0 #< rawLen #&& rawLen #<= 32_768 #&& raw #== committed) $
                                                                          pdecodeArrayHeader raw $ \cursor itemCnt ->
                                                                            move.nextHash #== pasByteStr # witScanHashD
                                                                              #&& pconstr
                                                                                move.nextState
                                                                                ( \t oFs' ->
                                                                                    t #== 0
                                                                                      #&& pfieldsN
                                                                                        8
                                                                                        oFs'
                                                                                        ( \case
                                                                                            [oPol, oTx, oRoot, oFLen, oHashes, oCur, oIdx, oCnt] -> \ex ->
                                                                                              pnoMore ex $
                                                                                                pasByteStr # oPol #== policyId
                                                                                                  #&& pasByteStr # oTx #== badTxId
                                                                                                  #&& pasByteStr # oRoot #== pasByteStr # priorRootD
                                                                                                  #&& pasInt # oFLen #== rawLen
                                                                                                  #&& oHashes #== plistToData # chunkHashes
                                                                                                  #&& pasInt # oCur #== cursor
                                                                                                  #&& pasInt # oIdx #== 0
                                                                                                  #&& pasInt # oCnt #== itemCnt
                                                                                            _ -> \_ -> perror
                                                                                        )
                                                                                )
                                                                      )
                                                                      ( -- 2: StartUnsatisfied -> evaluate.State
                                                                        plet (pasInt # pat 0 fs) $ \scriptLen ->
                                                                          plet (rawLen - scriptLen) $ \signerLen ->
                                                                            pguard
                                                                              ( 0 #< scriptLen
                                                                                  #&& scriptLen #<= 32_768
                                                                                  #&& 0 #< signerLen
                                                                                  #&& signerLen #<= 32_768
                                                                                  #&& pscriptHash 0 (psliceBS # 0 # scriptLen # raw) #== policyId
                                                                              )
                                                                              $ plet (psliceBS # scriptLen # signerLen # raw) $ \signerBytes ->
                                                                                pguard (signerBytes #== committed) $
                                                                                  pdecodeArrayHeader signerBytes $ \hdrLen signerCnt ->
                                                                                    pguard (signerLen #== hdrLen + 103 * signerCnt) $
                                                                                      move.nextHash #== pasByteStr # evalHashD
                                                                                        #&& pconstr
                                                                                          move.nextState
                                                                                          ( \t oFs' ->
                                                                                              t #== 0
                                                                                                #&& pfieldsN
                                                                                                  15
                                                                                                  oFs'
                                                                                                  ( \case
                                                                                                      [oPol, oSLen, oRLen, oSStart, oSCnt, oSIdx, oHashes, oSHashes, oVStart, oVEnd, oCur, oNodes, oSRoot, oSDepth, oRes] -> \ex ->
                                                                                                        pnoMore ex $
                                                                                                          pasByteStr # oPol #== policyId
                                                                                                            #&& pasInt # oSLen #== scriptLen
                                                                                                            #&& pasInt # oRLen #== rawLen
                                                                                                            #&& pasInt # oSStart #== scriptLen + hdrLen
                                                                                                            #&& pasInt # oSCnt #== signerCnt
                                                                                                            #&& pasInt # oSIdx #== 0
                                                                                                            #&& oHashes #== plistToData # chunkHashes
                                                                                                            #&& pisEmpty (pasList # oSHashes)
                                                                                                            #&& pasInt # oVStart #== pasInt # startD
                                                                                                            #&& pasInt # oVEnd #== pasInt # endD
                                                                                                            #&& pasInt # oCur #== 0
                                                                                                            #&& pasInt # oNodes #== 0
                                                                                                            #&& pasByteStr # oSRoot #== pconstant ""
                                                                                                            #&& pasInt # oSDepth #== 0
                                                                                                            #&& pasInt # oRes #== (-1)
                                                                                                      _ -> \_ -> perror
                                                                                                  )
                                                                                          )
                                                                      )
                                                          )
                                              _ -> \_ -> perror
                        _ -> \_ -> perror
    )
    ctx

-- Step 04 (@validators/fraud-proofs/mint-authorization/step-04.ak@) -----------

{- | @fraud_proofs/mint_authorization/step_04.main@.

Parameters in blueprint order: @step_05_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
mintAuthorizationStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintAuthorizationStep04 = plam $ \step05HashD threadPolicy certPolD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm args stateD move ->
        pfieldsN 5 (pconstrFields stateD) $ \case
          [polD, txIdD, priorRootD, fieldIdxD, curD] -> \_ ->
            plet (pasByteStr # polD) $ \policyId ->
              plet (pasByteStr # txIdD) $ \badTxId ->
                plet (pasByteStr # priorRootD) $ \priorRoot ->
                  plet (pasInt # fieldIdxD) $ \fieldIdx ->
                    plet (pasInt # curD) $ \cursor ->
                      popenedFieldView
                        (pat 0 args)
                        (BodyAnchor badTxId 0)
                        fieldIdx
                        (pasList # move.field txReferenceInputs)
                        (pasByteStr # certPolD)
                        $ \view ->
                          plet (pfieldItemCount view) $ \itemCount ->
                            pcaseInt
                              arm
                              [ -- 0: ResolveNext
                                pfieldsN 3 args $ \case
                                  [_, descCborD, proofD] -> \_ ->
                                    pguard (0 #<= cursor #&& cursor #< itemCount) $
                                      pspendInputAt view cursor $ \(MidgardTxInput inTxId inIdx) ->
                                        plet (pasByteStr # descCborD) $ \descCbor ->
                                          pguard (MpfProof.phas # priorRoot # pencodeMidgardTxInput inTxId inIdx # descCbor # (pasList # proofD)) $
                                            pmatch (pdecodeCommitment # descCbor) $ \desc ->
                                              (desc.referenceScriptLanguage #== (-1) #|| pinvert (desc.referenceScriptHash #== policyId))
                                                #&& move.nextHash #== move.thread.ownHash
                                                #&& pexpectStep04State move.nextState policyId badTxId priorRoot fieldIdx (cursor + 1)
                                  _ -> \_ -> perror
                              , -- 1: AdvanceComplete
                                cursor #== itemCount
                                  #&& pif
                                    (fieldIdx #== pconstant referenceInputsFieldIndex)
                                    ( move.nextHash #== move.thread.ownHash
                                        #&& pexpectStep04State move.nextState policyId badTxId priorRoot (pconstant spendInputsFieldIndex) 0
                                    )
                                    ( move.nextHash #== pasByteStr # step05HashD
                                        #&& pexpectStep05State move.nextState policyId (pconstant directionScriptAbsent)
                                    )
                              ]
          _ -> \_ -> perror
    )
    ctx

-- Evaluate (@validators/fraud-proofs/mint-authorization/evaluate.ak@) ---------

data PEvalLoopState (s :: S) = PEvalLoopState
  { evSignerIdx :: Term s PInteger
  , evSignerHashes :: Term s (PBuiltinList PData)
  , evCursor :: Term s PInteger
  , evNodeCount :: Term s PInteger
  , evStackRoot :: Term s PByteString
  , evStackDepth :: Term s PInteger
  , evResult :: Term s PInteger
  }
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PEvalLoopState instance PlutusType PEvalLoopState

plistHasDataBS :: Term s (PBuiltinList PData :--> PByteString :--> PBool)
plistHasDataBS = pfix $ \self -> plam $ \xs target ->
  pcaseList xs (pconstant False) $ \h tl ->
    pif (pasByteStr # h #== target) (pconstant True) (self # tl # target)

{- | @fraud_proofs/mint_authorization/evaluate.main@.

Parameters in blueprint order: @step_05_validator_script_hash@,
@computation_thread_token_policy_id@.
-}
mintAuthorizationEvaluate :: Term s (PData :--> PData :--> PData :--> PUnit)
mintAuthorizationEvaluate = plam $ \step05HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm args stateD move ->
        pfieldsN 15 (pconstrFields stateD) $ \case
          [polD, sLenD, rLenD, sStartD, sCntD, sIdxD, chunkHashesD, sHashesD, vStartD, vEndD, curD, nodesD, sRootD, sDepthD, resD] -> \_ ->
            plet (pasByteStr # polD) $ \policyId ->
              plet (pasInt # sLenD) $ \scriptLen ->
                plet (pasInt # sCntD) $ \signerCnt ->
                  plet (pasInt # sIdxD) $ \initSIdx ->
                    plet (pasInt # curD) $ \initCur ->
                      plet (pasByteStr # sRootD) $ \initRoot ->
                        plet (pasInt # sDepthD) $ \initDepth ->
                          plet (pasInt # resD) $ \initRes ->
                            pcaseInt
                              arm
                              [ -- 0: Advance { chunk_reference_indices, operations }
                                pfieldsN 2 args $ \case
                                  [chunkIdxsD, opsD] -> \_ ->
                                    plet (pasInt # rLenD) $ \rawLen ->
                                      plet (pasInt # sStartD) $ \signerStart ->
                                        plet (pasInt # vStartD) $ \valStart ->
                                          plet (pasInt # vEndD) $ \valEnd ->
                                            plet (pauthenticateChunks maxEvaluateChunks (pasList # chunkIdxsD) (pasList # chunkHashesD) rawLen (pasList # move.field txReferenceInputs)) $ \bytes ->
                                              plet plistHasDataBS $ \hasSigner ->
                                                let runOps = pfix $ \self -> plam $ \ops count sIdx sHashes cur nodes sRoot sDepth res ->
                                                      pcaseList
                                                        ops
                                                        (pguard (0 #< count #&& count #<= pconstant @PInteger evaluateMaxOps) (pcon (PEvalLoopState sIdx sHashes cur nodes sRoot sDepth res)))
                                                        $ \opD restOps ->
                                                          pconstr opD $ \opTag opFs ->
                                                            pcaseInt
                                                              opTag
                                                              [ -- 0: Token
                                                                pguard (sIdx #== signerCnt #&& res #== (-1) #&& cur #< scriptLen) $
                                                                  pmatch (ptokenAtV1 # bytes # cur # cur) $ \case
                                                                    PNothing -> perror
                                                                    PJust tok -> pmatch tok $ \(PNativeScriptTokenV1 kind nextOff childCount _ keyHash slot) ->
                                                                      plet (nodes + 1) $ \nextNodes ->
                                                                        pguard (nextOff #<= scriptLen #&& nextNodes #<= pconstant maxNativeScriptNodes) $
                                                                          pif
                                                                            (pconstant allNode #<= kind #&& kind #<= pconstant atLeastNode #&& 0 #< childCount)
                                                                            ( pmatch (pframeForTokenV1 # tok # sRoot) $ \case
                                                                                PNothing -> perror
                                                                                PJust frame ->
                                                                                  plet (sDepth + 1) $ \nextDepth ->
                                                                                    pguard (nextDepth #<= pconstant maxNativeScriptDepth) $
                                                                                      self # restOps # (count + 1) # sIdx # sHashes # nextOff # nextNodes # (phashFrameV1 # frame) # nextDepth # res
                                                                            )
                                                                            ( plet
                                                                                ( pif
                                                                                    (kind #== pconstant signatureNode)
                                                                                    (hasSigner # sHashes # keyHash)
                                                                                    ( pif
                                                                                        (kind #== pconstant afterNode)
                                                                                        (0 #<= valStart #&& slot #<= valStart)
                                                                                        ( pif
                                                                                            (kind #== pconstant beforeNode)
                                                                                            (0 #<= valEnd #&& valEnd #<= slot)
                                                                                            ( pmatch (pemptyContainerResultV1 # tok) $ \case
                                                                                                PNothing -> perror
                                                                                                PJust valid -> valid
                                                                                            )
                                                                                        )
                                                                                    )
                                                                                )
                                                                                $ \valid ->
                                                                                  self # restOps # (count + 1) # sIdx # sHashes # nextOff # nextNodes # sRoot # sDepth # pif valid 1 0
                                                                            )
                                                              , -- 1: Frame { frame }
                                                                pguard (sIdx #== signerCnt #&& (res #== 0 #|| res #== 1) #&& 0 #< sDepth) $
                                                                  plet (pframeFromData (pat 0 opFs)) $ \parent ->
                                                                    pguard (phashFrameV1 # parent #== sRoot) $
                                                                      pmatch (papplyChildV1 # parent # (res #== 1)) $ \case
                                                                        PNothing -> perror
                                                                        PJust applied -> pmatch applied $ \case
                                                                          PNativeFramePending nextFrame ->
                                                                            self # restOps # (count + 1) # sIdx # sHashes # cur # nodes # (phashFrameV1 # nextFrame) # sDepth # (-1)
                                                                          PNativeFrameComplete tailRoot valid ->
                                                                            self # restOps # (count + 1) # sIdx # sHashes # cur # nodes # tailRoot # (sDepth - 1) # pif valid 1 0
                                                              , -- 2: Signer
                                                                pguard (sIdx #< signerCnt #&& cur #== 0 #&& nodes #== 0 #&& res #== (-1)) $
                                                                  plet (signerStart + sIdx * 103) $ \off ->
                                                                    pguard (pbytesAre bytes off "\x58\x65") $
                                                                      plet (paddrWitnessKeyHash101 (psliceBS # (off + 2) # 101 # bytes)) $ \kh ->
                                                                        self # restOps # (count + 1) # (sIdx + 1) # (pconsBuiltin # pB kh # sHashes) # cur # nodes # sRoot # sDepth # res
                                                              ]
                                                 in pmatch (runOps # (pasList # opsD) # 0 # initSIdx # (pasList # sHashesD) # initCur # (pasInt # nodesD) # initRoot # initDepth # initRes) $
                                                      \(PEvalLoopState fSIdx fSHashes fCur fNodes fRoot fDepth fRes) ->
                                                        move.nextHash #== move.thread.ownHash
                                                          #&& move.nextState
                                                            #== pconstrOf
                                                              0
                                                              [ polD
                                                              , sLenD
                                                              , rLenD
                                                              , sStartD
                                                              , sCntD
                                                              , pI fSIdx
                                                              , chunkHashesD
                                                              , plistToData # fSHashes
                                                              , vStartD
                                                              , vEndD
                                                              , pI fCur
                                                              , pI fNodes
                                                              , pB fRoot
                                                              , pI fDepth
                                                              , pI fRes
                                                              ]
                                  _ -> \_ -> perror
                              , -- 1: Finalize
                                initSIdx #== signerCnt
                                  #&& initCur #== scriptLen
                                  #&& initRoot #== pconstant ""
                                  #&& initDepth #== 0
                                  #&& initRes #== 0
                                  #&& move.nextHash #== pasByteStr # step05HashD
                                  #&& pexpectStep05State move.nextState policyId (pconstant directionScriptUnsatisfied)
                              ]
          _ -> \_ -> perror
    )
    ctx

-- Witness scan (@validators/fraud-proofs/mint-authorization/witness-scan.ak@) -

{- | @fraud_proofs/mint_authorization/witness_scan.main@.

Parameters in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@.
-}
mintAuthorizationWitnessScan :: Term s (PData :--> PData :--> PData :--> PUnit)
mintAuthorizationWitnessScan = plam $ \step04HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm args stateD move ->
        pfieldsN 8 (pconstrFields stateD) $ \case
          [polD, txIdD, priorRootD, fieldLenD, chunkHashesD, curD, idxD, cntD] -> \_ ->
            plet (pasByteStr # polD) $ \policyId ->
              plet (pasInt # fieldLenD) $ \fieldLen ->
                plet (pasInt # curD) $ \initCur ->
                  plet (pasInt # idxD) $ \initIdx ->
                    plet (pasInt # cntD) $ \itemCnt ->
                      pcaseInt
                        arm
                        [ -- 0: Advance { chunk_reference_indices }
                          pguard (initIdx #< itemCnt) $
                            plet (pauthenticateChunks maxWitnessChunks (pasList # pat 0 args) (pasList # chunkHashesD) fieldLen (pasList # move.field txReferenceInputs)) $ \bytes ->
                              let loop = pfix $ \self -> plam $ \cur idx rem' ->
                                    pif
                                      (rem' #== 0 #|| idx #== itemCnt)
                                      (pcon (PPair cur idx))
                                      ( pguard (idx #< itemCnt) $
                                          pdecodeCanonicalBytesAt bytes cur $ \next item ->
                                            pguard (next #<= fieldLen #&& pinvert (pversionedScriptHashCanonical item #== policyId)) $
                                              self # next # (idx + 1) # (rem' - 1)
                                      )
                               in pmatch (loop # initCur # initIdx # pconstant @PInteger witnessScanBatchSize) $ \(PPair nextCur nextIdx) ->
                                    move.nextHash #== move.thread.ownHash
                                      #&& pconstr
                                        move.nextState
                                        ( \t fs ->
                                            t #== 0
                                              #&& pfieldsN
                                                8
                                                fs
                                                ( \case
                                                    [oPol, oTx, oRoot, oFLen, oHashes, oCur, oIdx, oCnt] -> \ex ->
                                                      pnoMore ex $
                                                        pasByteStr # oPol #== policyId
                                                          #&& pasByteStr # oTx #== pasByteStr # txIdD
                                                          #&& pasByteStr # oRoot #== pasByteStr # priorRootD
                                                          #&& pasInt # oFLen #== fieldLen
                                                          #&& oHashes #== chunkHashesD
                                                          #&& pasInt # oCur #== nextCur
                                                          #&& pasInt # oIdx #== nextIdx
                                                          #&& pasInt # oCnt #== itemCnt
                                                    _ -> \_ -> perror
                                                )
                                        )
                        , -- 1: Finalize
                          initIdx #== itemCnt
                            #&& initCur #== fieldLen
                            #&& move.nextHash #== pasByteStr # step04HashD
                            #&& pexpectStep04State move.nextState policyId (pasByteStr # txIdD) (pasByteStr # priorRootD) (pconstant referenceInputsFieldIndex) 0
                        ]
          _ -> \_ -> perror
    )
    ctx
