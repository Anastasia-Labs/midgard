{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Terminal descriptor fact checkers, descriptor-yield dispatch, and
step-yield dispatch/witness/attestation helpers (K127-lo-proof, Part 1 of 2):

* @onchain/aiken/lib/midgard/ledger-output-proof-descriptor.ak@ (100%):
  'pterminalScan', 'pvalueSummaryIsPinned', 'pdatumSummaryIsPinned',
  'preferenceScriptIsPinned', 'pscanFactsArePinned'.
* @onchain/aiken/lib/midgard/ledger-output-descriptor-yield.ak@ (100%):
  'PDescriptorClaim', 'pdispatchDescriptor'.
* @onchain/aiken/lib/midgard/ledger-output-proof-yield.ak@ (100%):
  'PClaim', 'pdispatchStage', 'pdispatchAttestation', 'pspanAttachWitness',
  'pwindowWitness', 'pchunkWitness', 'pvalueWitness', 'pnativeWitness',
  'prejectionClassMarker', 'prejectionClassOf', 'pattest'.

Optimisations over the Aiken sources:

* 'pscanFactsArePinned' computes @address_summary@ and @reference_script_field@
  directly from 'Midgard.Lib.LedgerOutput.pcanonicalAddress' and
  'Midgard.Lib.CekData.psmallConstrDataSummary' / 'pshortBytesSummary' without
  allocating intermediate @Data@ or linking @psemanticDataSummary@, and shares
  both the @[value, datum, refScript]@ tail and (for unprotected addresses) the
  entire @tx_out_summary@ between @cardano_tx_out@ and @midgard_tx_out@.
* 'pvalueSummaryIsPinned', 'pdatumSummaryIsPinned', and
  'preferenceScriptIsPinned' compare @DataSummaryV1@ field-by-field
  ('psameSummary') without @equalsData@ and avoid re-running
  @control_is_well_formed@ on sub-controls just validated by @control_from_data@.
-}
module Midgard.Lib.LedgerOutput.Proof.Descriptor (
  -- * Descriptor fact verification (@midgard/ledger_output_proof_descriptor@)
  pterminalScan,
  pvalueSummaryIsPinned,
  pdatumSummaryIsPinned,
  preferenceScriptIsPinned,
  pscanFactsArePinned,

  -- * Descriptor yield dispatch (@midgard/ledger_output_descriptor_yield@)
  PDescriptorClaim (..),
  pdispatchDescriptor,
  pdispatchDescriptorDeserialise,

  -- * Step yield dispatch, witnesses & attestation (@midgard/ledger_output_proof_yield@)
  PClaim (..),
  pdispatchStage,
  pdispatchAttestation,
  pspanAttachWitness,
  pwindowWitness,
  pchunkWitness,
  pvalueWitness,
  pnativeWitness,
  prejectionClassMarker,
  prejectionClassOf,
  pattest,
) where

import Data.ByteString qualified as BS
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.FaultProof.ValidationMachine.WitnessCore (pdecodeFrontierPeaks)
import Midgard.FaultProof.ValidationTrace.Yields (pfindSpendRedeemer, puniqueSemanticDispatchV1)
import Midgard.Lib.Blake2bTrace qualified as Blake2b
import Midgard.Lib.Cbor.BoundedItem (pchunkCount, pcommitment)
import Midgard.Lib.CekData (
  emptyDataListRoot,
  pemptyDataListSummary,
  pprependDataListSummary,
  psameSummary,
  psmallConstrDataSummary,
 )
import Midgard.Lib.CekData.Traverse qualified as Traverse
import Midgard.Lib.Context (pinput)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pevaluated,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  pnoMore,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.LedgerOutput (CanonicalAddress (..), pcanonicalAddress)
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Proof.Control (
  outputFieldIndex,
  pfactDigest,
  preferenceScriptFactPayload,
  stageTerminal,
 )
import Midgard.Lib.LedgerOutput.Proof.Raw (
  PFrame (..),
  pencode,
  pfact,
  popen,
  popenDeserialise,
 )
import Midgard.Lib.LedgerOutput.Proof.Stages (PStepResult (..))
import Midgard.Lib.LedgerOutput.Scan qualified as Scan
import Midgard.Lib.LedgerOutput.Value qualified as Value
import Midgard.Lib.NativeScript.Scan qualified as NativeScan
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Summary (pshortBytesSummary)
import Midgard.Lib.ValidationMerkle (pfrontierCommitment, pfrontierIsWellFormed)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- | Unpack @Some(inner)@ (@Constr 0 [inner]@); anything else fails.
pinnerOf :: Term s PData -> Term s PData
pinnerOf optD =
  pconstr optD $ \tag fs ->
    pguard (tag #== 0) $
      pnonEmpty fs $ \v more -> pnoMore more v

-- | Check @raw.fact(frame, role) == Some(expected)@.
pfactEquals :: Term s (PFrame :--> PInteger :--> PByteString :--> PBool)
pfactEquals = phoistAcyclic $ plam $ \frame role expected ->
  pmatch (pfact # frame # role) $ \case
    PNothing -> pconstant False
    PJust h -> h #== expected

-- Descriptor fact verification (@midgard/ledger_output_proof_descriptor@) ------

-- | @ledger_output_proof_descriptor.terminal_scan(control)@.
pterminalScan :: Term s (PFrame :--> Scan.PScanControl)
pterminalScan = phoistAcyclic $ plam $ \frame ->
  pats [1, 3, 5] (pto frame) $ \case
    [stD, lenD, scanD] ->
      pguard (pasInt # stD #== pconstant stageTerminal) $
        plet (pasInt # lenD) $ \totalLen ->
          plet (Scan.pcontrolFromData # scanD) $ \scanC ->
            pguard
              ( pasInt # pat 2 (pto scanC) #<= totalLen
                  #&& Scan.pterminalIsExactWellFormed # scanC # totalLen
              )
              scanC
    _ -> perror

-- | @ledger_output_proof_descriptor.value_summary_is_pinned(control, claimed)@.
pvalueSummaryIsPinned :: Term s (PFrame :--> PData :--> PBool)
pvalueSummaryIsPinned = phoistAcyclic $ plam $ \frame claimed ->
  plet (pterminalScan # frame) $ \scanC ->
    plet (Value.pcontrolFromData # pinnerOf (pat 6 (pto frame))) $ \valC ->
      pmatch valC $ \vc ->
        pguard (pasInt # vc.assetRemaining #<= pasInt # pat 14 (pto scanC)) $
          pif
            (pasInt # vc.stage #== pconstant Value.stageTerminal)
            ( pconstr vc.result $ \t fs ->
                t #== 0 #&& psameSummary # pat 0 fs # claimed
            )
            (pconstant False)

-- | @ledger_output_proof_descriptor.datum_summary_is_pinned(control, claimed)@.
pdatumSummaryIsPinned :: Term s (PFrame :--> PData :--> PBool)
pdatumSummaryIsPinned = phoistAcyclic $ plam $ \frame claimedOpt ->
  plet (pterminalScan # frame) $ \scanC ->
    pats [16, 17] (pto scanC) $ \case
      [dOffD, dLenD] ->
        plet (pasInt # dOffD) $ \dOff ->
          plet (pat 7 (pto frame)) $ \datOptD ->
            pif
              (dOff #== -1)
              (pisNone # datOptD #&& pisNone # claimedOpt)
              ( plet (Traverse.pcontrolFromData # pinnerOf datOptD) $ \datC ->
                  pats [1, 2, 3, 8] (pto datC) $ \case
                    [dcStD, dcStartD, dcLenD, dcResD] ->
                      plet (pasInt # dLenD) $ \dLen ->
                        pguard
                          ( pasInt # dcStartD #== dOff
                              #&& pasInt # dcLenD #== dLen
                              #&& 0 #< dLen
                              #&& pasInt # dcStD #== pconstant Traverse.stageTerminal
                          )
                          $ pconstr dcResD
                          $ \rt rfs ->
                            rt #== 0
                              #&& pconstr
                                claimedOpt
                                (\ct cfs -> ct #== 0 #&& psameSummary # pat 0 rfs # pat 0 cfs)
                    _ -> perror
              )
      _ -> perror

-- | @ledger_output_proof_descriptor.reference_script_is_pinned(control, descriptor_cbor)@.
preferenceScriptIsPinned :: Term s (PFrame :--> PByteString :--> PBool)
preferenceScriptIsPinned = phoistAcyclic $ plam $ \frame descCbor ->
  pmatch (pdecodeCommitment # descCbor) $ \desc ->
    plet (pterminalScan # frame) $ \scanC ->
      pats [2, 3, 8, 9, 10, 11] (pto frame) $ \case
        [outIdxD, lenD, refCntD, refPeaksD, hashOptD, natOptD] ->
          pats [19, 20, 21, 22] (pto scanC) $ \case
            [rLangD, rItemOffD, rOffD, rLenD] ->
              plet (pasInt # rLangD) $ \lang ->
                plet (pasInt # refCntD) $ \refCnt ->
                  plet (pdecodeFrontierPeaks # refPeaksD) $ \refPeaks ->
                    pif
                      (lang #== -1)
                      ( desc.referenceScriptLanguage #== -1
                          #&& desc.referenceScriptHash #== pconstant ""
                          #&& desc.referenceScriptTotalLength #== 0
                          #&& desc.referenceScriptItemCommitment #== pconstant ""
                          #&& refCnt #== 0
                          #&& pisEmpty refPeaks
                          #&& pisNone # hashOptD
                          #&& pisNone # natOptD
                      )
                      ( plet (pasInt # lenD - pasInt # rItemOffD) $ \itemLen ->
                          plet (Blake2b.p224ControlFromData # pinnerOf hashOptD) $ \hashC ->
                            plet (pasInt # rLenD) $ \rLen ->
                              plet
                                ( pif
                                    (lang #== 0)
                                    ( plet (NativeScan.pstructureControlFromDataV1 # pinnerOf natOptD) $ \natC ->
                                        pmatch natC $ \(NativeScan.PStructureControlV1 _ _ nStart _ nEnd _ _ _) ->
                                          plet (pasInt # rOffD) $ \rOff ->
                                            nStart #== rOff
                                              #&& nEnd #== rOff + rLen
                                              #&& NativeScan.pstructureTerminalIsExactV1 # natC
                                    )
                                    (pisNone # natOptD)
                                )
                                $ \natPinned ->
                                  pats [1, 3, 4] (pto hashC) $ \case
                                    [hStD, hTotD, hCvD] ->
                                      pasInt # hStD #== pconstant Blake2b.stageTerminal
                                        #&& 0 #< itemLen
                                        #&& refCnt #== pchunkCount # itemLen
                                        #&& pfrontierIsWellFormed # refCnt # refPeaks
                                        #&& pasInt # hTotD #== rLen + 1
                                        #&& natPinned
                                        #&& desc.referenceScriptLanguage #== lang
                                        #&& desc.referenceScriptHash #== psliceBS # 0 # 28 # (pasByteStr # hCvD)
                                        #&& desc.referenceScriptTotalLength #== itemLen
                                        #&& desc.referenceScriptItemCommitment
                                          #== pcommitment
                                            # pconstant outputFieldIndex
                                            # (pasInt # outIdxD)
                                            # itemLen
                                            # refPeaks
                                    _ -> perror
                      )
            _ -> perror
        _ -> perror

-- | Direct summary of @PubKeyCredential(h)@ / @ScriptCredential(h)@ without allocating @Data@.
pcredSummary :: Term s (PBool :--> PByteString :--> PData)
pcredSummary = phoistAcyclic $ plam $ \isScript hash ->
  psmallConstrDataSummary
    # pif isScript 1 0
    # (pprependDataListSummary # (pshortBytesSummary # hash) # pemptyDataListSummary)

emptyConstrSummaryData :: Integer -> PD.Data
emptyConstrSummaryData c =
  let root =
        Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin $
          "MidgardCekDataNodeV1\x86\x00"
            <> BS.singleton (fromIntegral c)
            <> "\x00\x58\x20"
            <> emptyDataListRoot
            <> "\x03\x04"
   in PD.Constr 0 [PD.B root, PD.I 3, PD.I 4]

-- | Compile-time empty-fields @Constr 0 []@, @Constr 1 []@ summaries.
pconstr0Empty, pconstr1Empty :: Term s PData
pconstr0Empty = pconstant (emptyConstrSummaryData 0)
pconstr1Empty = pconstant (emptyConstrSummaryData 1)

-- | @ledger_output_proof_descriptor.scan_facts_are_pinned(control, descriptor_cbor, claimed_value_summary, claimed_datum_summary)@.
pscanFactsArePinned :: Term s (PFrame :--> PByteString :--> PData :--> PData :--> PBool)
pscanFactsArePinned = phoistAcyclic $ plam $ \frame descCbor valSumD datSumOptD ->
  pmatch (pdecodeCommitment # descCbor) $ \desc ->
    plet (pterminalScan # frame) $ \scanC ->
      pats [2, 3, 4] (pto frame) $ \case
        [outIdxD, lenD, commD] ->
          pats [5, 6, 7, 14, 15, 19] (pto scanC) $ \case
            [addrD, lovD, valSzD, aCntD, aPeaksD, rLangD] ->
              plet (pasByteStr # addrD) $ \addrBs ->
                pcanonicalAddress addrBs perror $ \addr ->
                  plet
                    ( pconstr datSumOptD $ \dt dfs ->
                        pif
                          (dt #== 1)
                          pconstr0Empty
                          (psmallConstrDataSummary # 2 # (pprependDataListSummary # pat 0 dfs # pemptyDataListSummary))
                    )
                    $ \datumField ->
                      plet
                        ( pconstr datSumOptD $ \dt dfs ->
                            pif
                              (dt #== 1)
                              pconstr1Empty
                              (psmallConstrDataSummary # 0 # (pprependDataListSummary # pat 0 dfs # pemptyDataListSummary))
                        )
                        $ \spendDatum ->
                          plet
                            ( pif
                                (pasInt # rLangD #== -1)
                                pconstr1Empty
                                (psmallConstrDataSummary # 0 # (pprependDataListSummary # (pshortBytesSummary # desc.referenceScriptHash) # pemptyDataListSummary))
                            )
                            $ \refScriptField ->
                              plet (pasInt # aCntD) $ \aCnt ->
                                pfactEquals # frame # 2 # (pfactDigest # (pconsBuiltin # datSumOptD # pcon PNil))
                                  #&& pfactEquals # frame # 3 # (pfactDigest # (pconsBuiltin # valSumD # pcon PNil))
                                  #&& pfactEquals # frame # 1 # (pfactDigest # (preferenceScriptFactPayload # pcon desc))
                                  #&& desc.descriptorVersion #== 1
                                  #&& desc.outputIndex #== pasInt # outIdxD
                                  #&& desc.totalLength #== pasInt # lenD
                                  #&& desc.itemCommitment #== pasByteStr # commD
                                  #&& desc.address #== addrBs
                                  #&& desc.lovelace #== pasInt # lovD
                                  #&& desc.assetCount #== aCnt
                                  #&& desc.assetFrontierCommitment #== pfrontierCommitment # aCnt # (pasList # aPeaksD)
                                  #&& desc.cardanoValueSize #== pasInt # valSzD
                                  #&& psameSummary # desc.cardanoSpendDatum # spendDatum
                                  #&& plet
                                    ( pprependDataListSummary
                                        # valSumD
                                        # ( pprependDataListSummary
                                              # datumField
                                              # (pprependDataListSummary # refScriptField # pemptyDataListSummary)
                                          )
                                    )
                                    ( \txOutTail ->
                                        plet
                                          ( pprependDataListSummary
                                              # (pcredSummary # addr.paymentIsScript # addr.paymentHash)
                                              # ( pprependDataListSummary
                                                    # pif
                                                      addr.hasStake
                                                      ( psmallConstrDataSummary
                                                          # 0
                                                          # ( pprependDataListSummary
                                                                # ( psmallConstrDataSummary
                                                                      # 0
                                                                      # (pprependDataListSummary # (pcredSummary # addr.stakeIsScript # addr.stakeHash) # pemptyDataListSummary)
                                                                  )
                                                                # pemptyDataListSummary
                                                            )
                                                      )
                                                      pconstr1Empty
                                                    # pemptyDataListSummary
                                                )
                                          )
                                          $ \addrFields ->
                                            plet (psmallConstrDataSummary # 0 # (pprependDataListSummary # (psmallConstrDataSummary # 0 # addrFields) # txOutTail)) $ \cardanoOut ->
                                              psameSummary # desc.cardanoTxOut # cardanoOut
                                                #&& pif
                                                  addr.protected
                                                  (psameSummary # desc.midgardTxOut # (psmallConstrDataSummary # 0 # (pprependDataListSummary # (psmallConstrDataSummary # 1 # addrFields) # txOutTail)))
                                                  (psameSummary # desc.midgardTxOut # cardanoOut)
                                    )
            _ -> perror
        _ -> perror

-- Descriptor yield dispatch (@midgard/ledger_output_descriptor_yield@) ---------

-- | @ledger_output_descriptor_yield.DescriptorClaim@.
data PDescriptorClaim (s :: S) = PDescriptorClaim
  { dcControl :: Term s PFrame
  , dcDescriptorCbor :: Term s PByteString
  , dcClaimedValueSummary :: Term s PData
  , dcClaimedDatumSummary :: Term s PData
  }
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PDescriptorClaim instance PlutusType PDescriptorClaim

-- | Validate @DataSummaryV1@ shape: @Constr 0 [B, I, I]@.
pcheckDataSummary :: Term s (PData :--> PUnit)
pcheckDataSummary = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [rD, clD, mD] -> \more ->
          pnoMore more $
            pevaluated (pasByteStr # rD) $
              pevaluated (pasInt # clD) $
                pevaluated (pasInt # mD) (pconstant ())
        _ -> \_ -> perror

-- | Validate @Option<DataSummaryV1>@ shape.
pcheckOptDataSummary :: Term s (PData :--> PUnit)
pcheckOptDataSummary = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pcaseInt
      tag
      [ pnonEmpty fs $ \v more -> pnoMore more (pcheckDataSummary # v)
      , pnoMore fs (pconstant ())
      ]

pdispatchDescriptorWith ::
  Term s (PByteString :--> PFrame) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  (PDescriptorClaim s -> Term s r) ->
  Term s r
pdispatchDescriptorWith openFn dispatcherHashes txFields k =
  puniqueSemanticDispatchV1 dispatcherHashes txFields $ \_ _ extra ->
    pfieldsN 7 extra $ \case
      [descD, _, ctrlD, valSumD, datSumD, _, _] -> \more ->
        pnoMore more $
          pevaluated (pcheckDataSummary # valSumD) $
            pevaluated (pcheckOptDataSummary # datSumD) $
              k
                PDescriptorClaim
                  { dcControl = openFn # (pasByteStr # ctrlD)
                  , dcDescriptorCbor = pasByteStr # descD
                  , dcClaimedValueSummary = valSumD
                  , dcClaimedDatumSummary = datSumD
                  }
      _ -> \_ -> perror

{- | @ledger_output_descriptor_yield.dispatch(dispatcher_script_hashes, tx)@.
Takes @txFields@ (unpacked transaction info fields).
-}
pdispatchDescriptor ::
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  (PDescriptorClaim s -> Term s r) ->
  Term s r
pdispatchDescriptor = pdispatchDescriptorWith popen

{- | Variant of 'pdispatchDescriptor' using 'popenDeserialise' for descriptor
yields that already link @Cbor.Deserialise.pdecode@ via 'pdecodeCommitment'.
-}
pdispatchDescriptorDeserialise ::
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  (PDescriptorClaim s -> Term s r) ->
  Term s r
pdispatchDescriptorDeserialise = pdispatchDescriptorWith popenDeserialise

-- Step yield dispatch, witnesses & attestation (@midgard/ledger_output_proof_yield@) --

-- | @ledger_output_proof_yield.Claim@.
data PClaim (s :: S) = PClaim
  { clWitness :: Term s PData
  , clControl :: Term s PFrame
  , clNextControlCbor :: Term s PByteString
  , clClaimedScalar :: Term s PData
  }
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PClaim instance PlutusType PClaim

-- | Check whether @address@ pays to a script whose hash is in @hashes@.
paddrInDispatchers :: Term s (PBuiltinList PData :--> PData :--> PBool)
paddrInDispatchers = phoistAcyclic $ plam $ \hashes addr ->
  pconstr (pat 0 (pconstrFields addr)) $ \cTag cFs ->
    cTag #== 1
      #&& plet (pasByteStr # pat 0 cFs)
        ( \h ->
            ( pfix $ \self -> plam $ \xs ->
                pcaseList xs (pconstant False) $ \hd tl ->
                  pif (pasByteStr # hd #== h) (pconstant True) (self # tl)
            )
              # hashes
        )

-- | Shared 9-field step action extractor (@ledger_output_proof_yield.dispatch_action@).
pdispatchAction ::
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (PClaim s -> Term s PInteger -> Term s r) ->
  Term s r
pdispatchAction dispatchers inputs redeemers k =
  plet dispatchers $ \hashes ->
    let noneLeft = pfix $ \self -> plam $ \xs ->
          pcaseList xs (pconstant True) $ \inp rest ->
            pinput inp $ \_ resolved ->
              pinvert (paddrInDispatchers # hashes # pat 0 (pconstrFields resolved)) #&& self # rest
        findOne = pfix $ \self -> plam $ \xs ->
          pnonEmpty xs $ \inp rest ->
            pinput inp $ \ref resolved ->
              pnonEmpty (pconstrFields resolved) $ \addr afterAddr ->
                pif
                  (paddrInDispatchers # hashes # addr)
                  ( pguard (noneLeft # rest) $
                      pconstr (pat 1 afterAddr) $ \dTag _ ->
                        pguard (dTag #== 2) $
                          pconstr (pfindSpendRedeemer # ref # redeemers) $ \rTag rFs ->
                            pguard (rTag #== 1) $
                              pnonEmpty rFs $ \action rMore ->
                                pnoMore rMore $
                                  pconstr action $ \aTag aFs ->
                                    pguard (aTag #== 0) $
                                      pfieldsN 9 aFs $ \case
                                        [_, _, _, witD, ctrlD, nextD, scalarD, roleD, _] -> \aMore ->
                                          pnoMore aMore $
                                            k
                                              PClaim
                                                { clWitness = witD
                                                , clControl = popen # (pasByteStr # ctrlD)
                                                , clNextControlCbor = pasByteStr # nextD
                                                , clClaimedScalar = scalarD
                                                }
                                              (pasInt # roleD)
                                        _ -> \_ -> perror
                  )
                  (self # rest)
     in findOne # inputs

-- | @ledger_output_proof_yield.dispatch(dispatchers, expected_role, inputs, redeemers)@.
pdispatchStage ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (PClaim s -> Term s r) ->
  Term s r
pdispatchStage dispatchers expectedRole inputs redeemers k =
  pdispatchAction dispatchers inputs redeemers $ \claim role ->
    pguard (role #== expectedRole) (k claim)

-- | @ledger_output_proof_yield.dispatch_attestation(dispatchers, inputs, redeemers)@.
pdispatchAttestation ::
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (PClaim s -> Term s r) ->
  Term s r
pdispatchAttestation dispatchers inputs redeemers k =
  pdispatchAction dispatchers inputs redeemers $ \claim _ -> k claim

-- | Validate @List<ByteArray>@ shape.
pcheckBytesList :: Term s (PData :--> PUnit)
pcheckBytesList = phoistAcyclic $ plam $ \d ->
  ( pfix $ \self -> plam $ \xs ->
      pcaseList xs (pconstant ()) $ \h t ->
        pevaluated (pasByteStr # h) (self # t)
  )
    # (pasList # d)

-- | Validate @List<FrontierPeak>@ shape: each item @Constr 0 [Int, Bytes]@.
pcheckFrontierPeaks :: Term s (PData :--> PUnit)
pcheckFrontierPeaks = phoistAcyclic $ plam $ \d ->
  ( pfix $ \self -> plam $ \xs ->
      pcaseList xs (pconstant ()) $ \h t ->
        pconstr h $ \pTag pFs ->
          pguard (pTag #== 0) $
            pfieldsN 2 pFs $ \case
              [hD, bD] -> \pMore ->
                pnoMore pMore $ pevaluated (pasInt # hD) $ pevaluated (pasByteStr # bD) (self # t)
              _ -> \_ -> perror
  )
    # (pasList # d)

-- | Validate @bounded_item_v1.ChunkProofV1@ (@Constr 0 [Int, Int, Int, Int, Int, Bytes, List<FrontierPeak>, List<Bytes>]@).
pcheckChunkProof :: Term s (PData :--> PUnit)
pcheckChunkProof = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 8 fs $ \case
        [f0, f1, f2, f3, f4, f5, f6, f7] -> \more ->
          pnoMore more $
            pevaluated (pasInt # f0) $
              pevaluated (pasInt # f1) $
                pevaluated (pasInt # f2) $
                  pevaluated (pasInt # f3) $
                    pevaluated (pasInt # f4) $
                      pevaluated (pasByteStr # f5) $
                        pevaluated (pcheckFrontierPeaks # f6) $
                          pcheckBytesList # f7
        _ -> \_ -> perror

-- | Validate @Option<ChunkProofV1>@.
pcheckOptChunkProof :: Term s (PData :--> PUnit)
pcheckOptChunkProof = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pcaseInt
      tag
      [ pnonEmpty fs $ \v more -> pnoMore more (pcheckChunkProof # v)
      , pnoMore fs (pconstant ())
      ]

-- | Validate @NativeScriptFrameV1@ (@Constr 0 [Bytes, Int, Int, Int, Int, Int]@).
pcheckNativeFrame :: Term s (PData :--> PUnit)
pcheckNativeFrame = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 6 fs $ \case
        [f0, f1, f2, f3, f4, f5] -> \more ->
          pnoMore more $
            pevaluated (pasByteStr # f0) $
              pevaluated (pasInt # f1) $
                pevaluated (pasInt # f2) $
                  pevaluated (pasInt # f3) $
                    pevaluated (pasInt # f4) $
                      pevaluated (pasInt # f5) (pconstant ())
        _ -> \_ -> perror

-- | @ledger_output_proof_yield.span_attach_witness(data)@.
pspanAttachWitness :: Term s (PData :--> PData)
pspanAttachWitness = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pguard (tag #== 5) $
      pfieldsN 2 fs $ \case
        [c1, c2] -> \more ->
          pnoMore more $
            pevaluated (pcheckChunkProof # c1) $
              pevaluated (pcheckOptChunkProof # c2) d
        _ -> \_ -> perror

-- | @ledger_output_proof_yield.window_witness(data)@.
pwindowWitness :: Term s (PData :--> PData)
pwindowWitness = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pif
      (tag #== 0)
      (pnoMore fs d)
      ( pguard (tag #== 6) $
          pnonEmpty fs $ \bD more ->
            pnoMore more (pevaluated (pasByteStr # bD) d)
      )

-- | @ledger_output_proof_yield.chunk_witness(data)@.
pchunkWitness :: Term s (PData :--> PData)
pchunkWitness = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pcaseInt
      tag
      [ pnoMore fs d
      , pfieldsN 2 fs $ \case
          [c1, c2] -> \more ->
            pnoMore more $
              pevaluated (pcheckChunkProof # c1) $
                pevaluated (pcheckOptChunkProof # c2) d
          _ -> \_ -> perror
      ]

-- | @ledger_output_proof_yield.value_witness(data)@.
pvalueWitness :: Term s (PData :--> PData)
pvalueWitness = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pif
      (tag #== 0)
      (pnoMore fs d)
      ( pguard (tag #== 2) $
          pfieldsN 4 fs $ \case
            [polD, assetD, qtyD, sibsD] -> \more ->
              pnoMore more $
                pevaluated (pasByteStr # polD) $
                  pevaluated (pasByteStr # assetD) $
                    pevaluated (pasInt # qtyD) $
                      pevaluated (pcheckBytesList # sibsD) d
            _ -> \_ -> perror
      )

-- | @ledger_output_proof_yield.native_witness(data)@.
pnativeWitness :: Term s (PData :--> PData)
pnativeWitness = phoistAcyclic $ plam $ \d ->
  pconstr d $ \tag fs ->
    pif
      (tag #== 4)
      ( pnonEmpty fs $ \fD more ->
          pnoMore more (pevaluated (pcheckNativeFrame # fD) d)
      )
      (pchunkWitness # d)

-- | @ledger_output_proof_yield.rejection_class_marker(result)@.
prejectionClassMarker :: Term s (PStepResult :--> PByteString)
prejectionClassMarker = phoistAcyclic $ plam $ \res ->
  pmatch res $ \case
    PAdvanced _ -> perror
    PInvalidOutput -> pconstant "\x00"
    PInvalidReferenceScript -> pconstant "\x01"
    PNativeScriptNodeLimit -> pconstant "\x02"
    PNativeScriptDepthLimit -> pconstant "\x03"

-- | @ledger_output_proof_yield.rejection_class_of(next_control_cbor)@.
prejectionClassOf :: Term s (PByteString :--> PMaybe PInteger)
prejectionClassOf = phoistAcyclic $ plam $ \bs ->
  pif
    (plengthBS # bs #== 1)
    ( plet (pbyteAt bs 0) $ \cls ->
        pguard (cls #<= 3) (pcon (PJust cls))
    )
    (pcon PNothing)

-- | @ledger_output_proof_yield.attest(claim, result)@.
pattest :: Term s (PByteString :--> PMaybe PStepResult :--> PBool)
pattest = phoistAcyclic $ plam $ \nextControlCbor resOpt ->
  pmatch resOpt $ \case
    PNothing -> pconstant False
    PJust res ->
      pmatch res $ \case
        PAdvanced nextFrame -> pencode # nextFrame #== nextControlCbor
        PInvalidOutput -> nextControlCbor #== pconstant "\x00"
        PInvalidReferenceScript -> nextControlCbor #== pconstant "\x01"
        PNativeScriptNodeLimit -> nextControlCbor #== pconstant "\x02"
        PNativeScriptDepthLimit -> nextControlCbor #== pconstant "\x03"
