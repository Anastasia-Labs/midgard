{- | PlutusV3 and MidgardV1 script-context semantic summaries from
@onchain/aiken/lib/midgard/script-context-v1.ak@.

Every @DataSummaryV1@ and @DataSequenceSummaryV1@ is its Plutus @Data@
representation (@Constr 0 [...]@), matching "Midgard.Lib.CekData". Every
@L1SlotConfigV1@ and @MidgardTxOutput@ is read by position from its @Data@.

Optimisations over the Aiken source:

* Compile-time @DataSummaryV1@ and @DataSequenceSummaryV1@ constants for empty
  lists, empty maps, @None@, @NoOutputDatum@, @Bool@, @NegInf@/@PosInf@
  interval bounds, @always@ intervals, and the 4-element constant suffix of
  Cardano @TxInfo@ tails.
* Fixed-shape summaries ('pfeeSummary', 'ptransactionIdSummary',
  'pvalidityIntervalSummary', 'pscriptPurposeSummary', 'pprependSigner',
  'pledgerOutputSummariesOfAuthenticatedParts')
  hash their known structure directly instead of building intermediate @Data@
  and linking the general semantic summary function.
* 'pprependResolvedDescriptorTxInInfo' decodes @input_cbor@ once rather than
  twice and relies on 'pverifyMembership' already enforcing frontier
  well-formedness.
-}
module Midgard.Lib.ScriptContext (
  -- * Authenticated output summaries
  pledgerOutputSummariesOfAuthenticatedParts,

  -- * Input, descriptor and signer items
  pprependResolvedDescriptorTxInInfo,
  pprependOutputDescriptor,
  pprependSigner,

  -- * Slot mapping, validity interval, scalar fields and purposes
  pslotToPosixTime,
  pvalidityIntervalSummary,
  pfeeSummary,
  ptransactionIdSummary,
  pscriptPurposeSummary,

  -- * Transaction info and script context assembly
  ptxInfoTailFieldsSummary,
  ptxInfoFromTailSummary,
  pcardanoSpendScriptInfoFromDescriptor,
  pscriptContextSummary,
) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.CekData (
  dataListNodeDomain,
  dataNodeDomain,
  emptyDataListRoot,
  emptyDataPairRoot,
  pboundedBlobRoot,
  pemptyDataListSummary,
  plistDataSummary,
  pmapDataSummary,
  pprependDataListSummary,
  psmallConstrDataSummary,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pguard,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..), pdecodeMidgardTxInputCbor)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Midgard.Lib.ScriptDecode.Machine (pscriptHash)
import Midgard.Lib.ScriptDecode.Summary (pbytesSummary, pintegerMemory, pintegerNode, pintegerSummary)
import Midgard.Lib.ScriptProof (planguageTag, poutputDescriptorLeafHash, presolvedContextItemLeafHash, psignerLeafHash)
import Midgard.Lib.ValidationMerkle (pfrontierCommitment, pfrontierIsWellFormed, pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- Compile-time DataSummaryV1 & DataSequenceSummaryV1 constants --------------------

blakeH :: ByteString -> ByteString
blakeH = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

cborUintH :: Integer -> ByteString
cborUintH n
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = BS.pack [0x19, fromInteger (n `shiftR` 8), fromInteger n]
  | n < 4_294_967_296 = BS.pack [0x1a, fromInteger (n `shiftR` 24), fromInteger (n `shiftR` 16), fromInteger (n `shiftR` 8), fromInteger n]
  | otherwise =
      BS.pack
        [ 0x1b
        , fromInteger (n `shiftR` 56)
        , fromInteger (n `shiftR` 48)
        , fromInteger (n `shiftR` 40)
        , fromInteger (n `shiftR` 32)
        , fromInteger (n `shiftR` 24)
        , fromInteger (n `shiftR` 16)
        , fromInteger (n `shiftR` 8)
        , fromInteger n
        ]

data SumH = SumH !ByteString !Integer !Integer

data SeqH = SeqH !ByteString !Integer !Integer !Integer

sumDataH :: SumH -> PD.Data
sumDataH (SumH r len mem) = PD.Constr 0 [PD.B r, PD.I len, PD.I mem]

seqDataH :: SeqH -> PD.Data
seqDataH (SeqH r len pay mem) = PD.Constr 0 [PD.B r, PD.I len, PD.I pay, PD.I mem]

emptyListSeqH :: SeqH
emptyListSeqH = SeqH emptyDataListRoot 0 0 0

prependListH :: SumH -> SeqH -> SeqH
prependListH (SumH hr hl hm) (SeqH tr tl tp tm) =
  let len = tl + 1
      pay = hl + tp
      mem = hm + tm
      root =
        blakeH
          ( dataListNodeDomain
              <> "\x87\x58\x20"
              <> hr
              <> cborUintH hl
              <> cborUintH hm
              <> "\x58\x20"
              <> tr
              <> cborUintH len
              <> cborUintH pay
              <> cborUintH mem
          )
   in SeqH root len pay mem

fieldsSeqH :: [SumH] -> SeqH
fieldsSeqH = foldr prependListH emptyListSeqH

smallConstrH :: Integer -> [SumH] -> SumH
smallConstrH c fs =
  let SeqH fRoot fLen fPay fMem = fieldsSeqH fs
      fieldsLen = if fLen == 0 then 1 else 2 + fPay
      cborLen = (if c <= 6 then 2 else 3) + fieldsLen
      mem = 4 + fMem
      root =
        blakeH
          ( dataNodeDomain
              <> "\x86\x00"
              <> cborUintH c
              <> cborUintH fLen
              <> "\x58\x20"
              <> fRoot
              <> cborUintH cborLen
              <> cborUintH mem
          )
   in SumH root cborLen mem

emptyListSumH, emptyMapSumH, noneSumH, noOutputDatumSumH :: SumH
emptyListSumH =
  let root = blakeH (dataNodeDomain <> "\x85\x03\x00\x58\x20" <> emptyDataListRoot <> "\x01\x04")
   in SumH root 1 4
emptyMapSumH =
  let root = blakeH (dataNodeDomain <> "\x85\x02\x00\x58\x20" <> emptyDataPairRoot <> "\x01\x04")
   in SumH root 1 4
noneSumH = smallConstrH 1 []
noOutputDatumSumH = smallConstrH 0 []

boolFalseSumH, boolTrueSumH, negInfBoundSumH, posInfBoundSumH, alwaysIntervalSumH :: SumH
boolFalseSumH = smallConstrH 0 []
boolTrueSumH = smallConstrH 1 []
negInfBoundSumH = smallConstrH 0 [smallConstrH 0 [], boolTrueSumH]
posInfBoundSumH = smallConstrH 0 [smallConstrH 2 [], boolTrueSumH]
alwaysIntervalSumH = smallConstrH 0 [negInfBoundSumH, posInfBoundSumH]

cardanoTailConst4H :: SeqH
cardanoTailConst4H = fieldsSeqH [emptyMapSumH, emptyListSumH, noneSumH, noneSumH]

emptyListSummary, emptyMapSummary, noneSummary, noOutputDatumSummary :: Term s PData
emptyListSummary = pconstant (sumDataH emptyListSumH)
emptyMapSummary = pconstant (sumDataH emptyMapSumH)
noneSummary = pconstant (sumDataH noneSumH)
noOutputDatumSummary = pconstant (sumDataH noOutputDatumSumH)

boolFalseSummary, boolTrueSummary, negInfBoundSummary, posInfBoundSummary, alwaysIntervalSummary :: Term s PData
boolFalseSummary = pconstant (sumDataH boolFalseSumH)
boolTrueSummary = pconstant (sumDataH boolTrueSumH)
negInfBoundSummary = pconstant (sumDataH negInfBoundSumH)
posInfBoundSummary = pconstant (sumDataH posInfBoundSumH)
alwaysIntervalSummary = pconstant (sumDataH alwaysIntervalSumH)

cardanoTailConst4 :: Term s PData
cardanoTailConst4 = pconstant (seqDataH cardanoTailConst4H)

-- Summary building blocks ---------------------------------------------------------

smallConstr :: Term s PInteger -> [Term s PData] -> Term s PData
smallConstr c fs =
  psmallConstrDataSummary # c # foldr (\x acc -> pprependDataListSummary # x # acc) pemptyDataListSummary fs

-- | Direct @DataSummaryV1@ of a 28-byte @ByteArray@ (always 1 blob chunk).
phash28Summary :: Term s (PByteString :--> PData)
phash28Summary = phoistAcyclic $ plam $ \h ->
  pbytesSummary # 28 # (pblake2b_256 # (pconstant "MidgardCekBlobChunkV1\x58\x1c" <> h))

-- | Direct @DataSummaryV1@ of a 32-byte @ByteArray@ (always 1 blob chunk).
phash32Summary :: Term s (PByteString :--> PData)
phash32Summary = phoistAcyclic $ plam $ \h ->
  pbytesSummary # 32 # (pblake2b_256 # (pconstant "MidgardCekBlobChunkV1\x58\x20" <> h))

-- | Direct @DataSummaryV1@ of any bounded @ByteArray@ (up to 16,384 bytes).
pbytesDataSummaryOf :: Term s (PByteString :--> PData)
pbytesDataSummaryOf = phoistAcyclic $ plam $ \b ->
  pbytesSummary # (plengthBS # b) # (pboundedBlobRoot # b)

-- | Direct @DataSummaryV1@ of any integer whose CBOR fits 16,384 bytes.
pboundedIntegerSummary :: Term s (PInteger :--> PData)
pboundedIntegerSummary = phoistAcyclic $ plam $ \n ->
  plet (pserialiseData # pI n) $ \encoded ->
    pintegerNode # (pboundedBlobRoot # encoded) # (plengthBS # encoded) # (4 + pintegerMemory # n)

txOutRefSummary :: MidgardTxInput s -> Term s PData
txOutRefSummary inp = smallConstr 0 [phash32Summary # inp.inputTxId, pintegerSummary # inp.inputOutputIndex]

-- | Builds a 3-tuple @(a, b, c)@ in Aiken's Data representation (@List [a, b, c]@).
tripleData :: Term s PData -> Term s PData -> Term s PData -> Term s PData
tripleData a b c = plistData # (pconsBuiltin # a # (pconsBuiltin # b # (pconsBuiltin # c # pcon PNil)))

-- ledger_output_summaries_of_authenticated_parts_v1 -----------------------------

pcredentialSummaryFromData :: Term s (PData :--> PData)
pcredentialSummaryFromData = phoistAcyclic $ plam $ \credD ->
  pconstr credD $ \tag fs ->
    pnonEmpty fs $ \hD _ -> smallConstr tag [pbytesDataSummaryOf # (pasByteStr # hD)]

{- | @ledger_output_summaries_of_authenticated_parts_v1(output, value, datum)@:
returns the 3-tuple @(cardano_tx_out, midgard_tx_out, spend_datum)@ as Data @List@.
Does not read @output.value@ or @output.datum_cbor@.

Shares both @addrFields@ and the 3-element @[valSum, datumFieldSum, refSum]@
tail between @cardano_tx_out@ and @midgard_tx_out@ for protected outputs.
-}
pledgerOutputSummariesOfAuthenticatedParts :: Term s (PData :--> PData :--> PData :--> PData)
pledgerOutputSummariesOfAuthenticatedParts = phoistAcyclic $ plam $ \outputD valSum datumOptD ->
  pats [0, 3] (pconstrFields outputD) $ \case
    [addrD, scriptRefOptD] ->
      pats [0, 2, 3] (pconstrFields addrD) $ \case
        [protD, payD, stakeD] ->
          plet
            ( pprependDataListSummary
                # (pcredentialSummaryFromData # payD)
                # ( pprependDataListSummary
                      # ( pconstr stakeD $ \tag fs ->
                            pif
                              (tag #== 1)
                              noneSummary
                              (pnonEmpty fs $ \credD _ -> smallConstr 0 [smallConstr 0 [pcredentialSummaryFromData # credD]])
                        )
                      # pemptyDataListSummary
                  )
            )
            $ \addrFields ->
              plet
                ( pconstr scriptRefOptD $ \tag fs ->
                    pif
                      (tag #== 1)
                      noneSummary
                      ( pnonEmpty fs $ \scriptD _ ->
                          pats [0, 1] (pconstrFields scriptD) $ \case
                            [langD, bytesD] -> smallConstr 0 [phash28Summary # pscriptHash (planguageTag langD) (pasByteStr # bytesD)]
                            _ -> perror
                      )
                )
                $ \refSum ->
                  plet
                    ( plam $ \datumFieldSum spendDatumSum ->
                        plet
                          ( pprependDataListSummary
                              # valSum
                              # ( pprependDataListSummary
                                    # datumFieldSum
                                    # (pprependDataListSummary # refSum # pemptyDataListSummary)
                                )
                          )
                          $ \txOutTail ->
                            plet (psmallConstrDataSummary # 0 # (pprependDataListSummary # (psmallConstrDataSummary # 0 # addrFields) # txOutTail)) $ \cardanoOut ->
                              plet
                                ( pconstr protD $ \protTag _ ->
                                    pif
                                      (protTag #== 1)
                                      (psmallConstrDataSummary # 0 # (pprependDataListSummary # (psmallConstrDataSummary # 1 # addrFields) # txOutTail))
                                      cardanoOut
                                )
                                $ \midgardOut ->
                                  tripleData cardanoOut midgardOut spendDatumSum
                    )
                    $ \buildWith ->
                      pconstr datumOptD $ \tag fs ->
                        pif
                          (tag #== 1)
                          (buildWith # noOutputDatumSummary # noneSummary)
                          ( pnonEmpty fs $ \dSum _ ->
                              buildWith # smallConstr 2 [dSum] # smallConstr 0 [dSum]
                          )
        _ -> perror
    _ -> perror

-- prepend_resolved_descriptor_tx_in_info_v1 -------------------------------------

seqLength :: Term s PData -> Term s PInteger
seqLength seqD = pasInt # pat 1 (pconstrFields seqD)

-- | @prepend_resolved_descriptor_tx_in_info_v1@.
pprependResolvedDescriptorTxInInfo ::
  Term
    s
    ( PInteger
        :--> PBuiltinList PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
        :--> PData
        :--> PMaybe PData
    )
pprependResolvedDescriptorTxInInfo = phoistAcyclic $ plam $ \resolvedCount resolvedPeaks spendCount sourceKind itemIndex inputCbor descriptorCbor siblings midgardEnc tailSeq ->
  pdecodeMidgardTxInputCbor inputCbor $ \inp ->
    pmatch (pdecodeCommitment # descriptorCbor) $ \desc ->
      plet (pif (sourceKind #== 0) spendCount (resolvedCount - spendCount)) $ \collCount ->
        plet (pif (sourceKind #== 0) 0 spendCount) $ \collOffset ->
          pif
            ( 0 #<= resolvedCount
                #&& 0 #<= spendCount
                #&& spendCount #<= resolvedCount
                #&& (sourceKind #== 0 #|| sourceKind #== 1)
                #&& desc.outputIndex #== inp.inputOutputIndex
                #&& itemIndex #== collOffset + collCount - seqLength tailSeq - 1
                #&& pverifyMembership
                  # resolvedCount
                  # resolvedPeaks
                  # itemIndex
                  # presolvedContextItemLeafHash sourceKind itemIndex inputCbor descriptorCbor
                  # siblings
            )
            ( plet (pif midgardEnc desc.midgardTxOut desc.cardanoTxOut) $ \outSum ->
                pcon (PJust (pprependDataListSummary # smallConstr 0 [txOutRefSummary inp, outSum] # tailSeq))
            )
            (pcon PNothing)

-- prepend_output_descriptor_v1 --------------------------------------------------

-- | @prepend_output_descriptor_v1@.
pprependOutputDescriptor ::
  Term
    s
    ( PInteger
        :--> PBuiltinList PData
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
        :--> PData
        :--> PMaybe PData
    )
pprependOutputDescriptor = phoistAcyclic $ plam $ \outputCount outputPeaks outputIndex descriptorCbor siblings midgardEnc tailSeq ->
  pmatch (pdecodeCommitment # descriptorCbor) $ \desc ->
    pif
      ( 0 #<= outputCount
          #&& desc.outputIndex #== outputIndex
          #&& outputIndex #== outputCount - seqLength tailSeq - 1
          #&& pverifyMembership
            # outputCount
            # outputPeaks
            # outputIndex
            # poutputDescriptorLeafHash outputIndex descriptorCbor
            # siblings
      )
      (pcon (PJust (pprependDataListSummary # pif midgardEnc desc.midgardTxOut desc.cardanoTxOut # tailSeq)))
      (pcon PNothing)

-- prepend_signer_v1 -------------------------------------------------------------

-- | @prepend_signer_v1@.
pprependSigner ::
  Term
    s
    ( PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PData
        :--> PMaybe PData
    )
pprependSigner = phoistAcyclic $ plam $ \signerCount commitment peaks signerIndex signerHash siblings tailSeq ->
  pif
    ( plengthBS # commitment #== 32
        #&& plengthBS # signerHash #== 28
        #&& pfrontierIsWellFormed # signerCount # peaks
        #&& pfrontierCommitment # signerCount # peaks #== commitment
        #&& signerIndex #== signerCount - seqLength tailSeq - 1
        #&& pverifyMembership # signerCount # peaks # signerIndex # psignerLeafHash signerHash # siblings
    )
    (pcon (PJust (pprependDataListSummary # (phash28Summary # signerHash) # tailSeq)))
    (pcon PNothing)

-- slot_to_posix_time_v1 ---------------------------------------------------------

-- | @slot_to_posix_time_v1(slot_config, slot)@.
pslotToPosixTime :: Term s (PData :--> PInteger :--> PInteger)
pslotToPosixTime = phoistAcyclic $ plam $ \slotConfigD slot ->
  pats [0, 1, 2] (pconstrFields slotConfigD) $ \case
    [zeroTimeD, zeroSlotD, slotLenD] ->
      pasInt # zeroTimeD + (slot - pasInt # zeroSlotD) * pasInt # slotLenD
    _ -> perror

-- validity_interval_summary_v1 --------------------------------------------------

-- | @validity_interval_summary_v1(slot_config, start, end)@.
pvalidityIntervalSummary :: Term s (PData :--> PInteger :--> PInteger :--> PData)
pvalidityIntervalSummary = phoistAcyclic $ plam $ \slotConfigD start end ->
  pif
    (start #< 0 #&& end #< 0)
    alwaysIntervalSummary
    ( plet
        ( pif
            (start #< 0)
            negInfBoundSummary
            (smallConstr 0 [smallConstr 1 [pboundedIntegerSummary # (pslotToPosixTime # slotConfigD # start)], boolTrueSummary])
        )
        $ \lower ->
          plet
            ( pif
                (end #< 0)
                posInfBoundSummary
                (smallConstr 0 [smallConstr 1 [pboundedIntegerSummary # (pslotToPosixTime # slotConfigD # end)], boolFalseSummary])
            )
            $ \upper ->
              smallConstr 0 [lower, upper]
    )

-- fee_summary_v1 ----------------------------------------------------------------

-- | @fee_summary_v1(fee)@.
pfeeSummary :: Term s (PInteger :--> PData)
pfeeSummary = pboundedIntegerSummary

-- transaction_id_summary_v1 -----------------------------------------------------

-- | @transaction_id_summary_v1(transaction_id)@: fails when not 32 bytes.
ptransactionIdSummary :: Term s (PByteString :--> PData)
ptransactionIdSummary = phoistAcyclic $ plam $ \txId ->
  pguard (plengthBS # txId #== 32) (phash32Summary # txId)

-- script_purpose_summary_v1 -----------------------------------------------------

-- | @script_purpose_summary_v1(purpose_kind, script_hash, subject, midgard_encoding)@.
pscriptPurposeSummary :: Term s (PInteger :--> PByteString :--> PByteString :--> PBool :--> PMaybe PData)
pscriptPurposeSummary = phoistAcyclic $ plam $ \purposeKind scriptHash subject midgardEnc ->
  pif
    (plengthBS # scriptHash #== 28)
    ( pif
        (purposeKind #== 0)
        ( pdecodeMidgardTxInputCbor subject $ \inp ->
            plet (txOutRefSummary inp) $ \outRefSum ->
              pcon $
                PJust $
                  pif
                    midgardEnc
                    (smallConstr 1 [phash28Summary # scriptHash, outRefSum])
                    (smallConstr 1 [outRefSum])
        )
        ( pif
            (purposeKind #== 1)
            (pcon (PJust (smallConstr 0 [phash28Summary # scriptHash])))
            ( pif
                (purposeKind #== 2)
                ( plet (phash28Summary # scriptHash) $ \shSum ->
                    pcon (PJust (smallConstr 2 [pif midgardEnc shSum (smallConstr 1 [shSum])]))
                )
                ( pif
                    (purposeKind #== 3 #&& midgardEnc)
                    (pcon (PJust (smallConstr 3 [phash28Summary # scriptHash])))
                    (pcon PNothing)
                )
            )
        )
    )
    (pcon PNothing)

-- tx_info_tail_fields_summary_v1 ------------------------------------------------

prependAll :: [Term s PData] -> Term s PData -> Term s PData
prependAll xs tailSeq = foldr (\x acc -> pprependDataListSummary # x # acc) tailSeq xs

-- | @tx_info_tail_fields_summary_v1@.
ptxInfoTailFieldsSummary :: Term s (PBool :--> PData :--> PData :--> PData :--> PData :--> PByteString :--> PData)
ptxInfoTailFieldsSummary = phoistAcyclic $ plam $ \midgardEnc observers signers mint redeemerItems txId ->
  plet (plistDataSummary # signers) $ \signerList ->
    plet (pmapDataSummary # redeemerItems) $ \redeemerMap ->
      plet (ptransactionIdSummary # txId) $ \txIdSum ->
        pif
          midgardEnc
          (prependAll [observers, signerList, mint, redeemerMap, txIdSum] pemptyDataListSummary)
          (prependAll [signerList, redeemerMap, emptyMapSummary, txIdSum] cardanoTailConst4)

-- tx_info_from_tail_summary_v1 --------------------------------------------------

-- | @tx_info_from_tail_summary_v1@.
ptxInfoFromTailSummary ::
  Term
    s
    ( PData
        :--> PBool
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PData
        :--> PData
        :--> PData
    )
ptxInfoFromTailSummary = phoistAcyclic $ plam $ \slotConfig midgardEnc inputs refInputs outputs fee valStart valEnd observers mint tailFields ->
  plet (plistDataSummary # inputs) $ \inputList ->
    plet (plistDataSummary # refInputs) $ \refList ->
      plet (plistDataSummary # outputs) $ \outputList ->
        plet (pfeeSummary # fee) $ \feeSum ->
          plet (pvalidityIntervalSummary # slotConfig # valStart # valEnd) $ \validity ->
            psmallConstrDataSummary
              # 0
              # pif
                midgardEnc
                (prependAll [inputList, refList, outputList, feeSum, validity] tailFields)
                (prependAll [inputList, refList, outputList, feeSum, mint, emptyListSummary, observers, validity] tailFields)

-- cardano_spend_script_info_from_descriptor_v1 ----------------------------------

-- | @cardano_spend_script_info_from_descriptor_v1(subject, descriptor_cbor)@.
pcardanoSpendScriptInfoFromDescriptor :: Term s (PByteString :--> PByteString :--> PMaybe PData)
pcardanoSpendScriptInfoFromDescriptor = phoistAcyclic $ plam $ \subject descriptorCbor ->
  pdecodeMidgardTxInputCbor subject $ \inp ->
    pmatch (pdecodeCommitment # descriptorCbor) $ \desc ->
      pif
        (desc.outputIndex #== inp.inputOutputIndex)
        (pcon (PJust (smallConstr 1 [txOutRefSummary inp, desc.cardanoSpendDatum])))
        (pcon PNothing)

-- script_context_summary_v1 -----------------------------------------------------

-- | @script_context_summary_v1(tx_info, redeemer, script_info)@.
pscriptContextSummary :: Term s (PData :--> PData :--> PData :--> PData)
pscriptContextSummary = phoistAcyclic $ plam $ \txInfo redeemer scriptInfo ->
  smallConstr 0 [txInfo, redeemer, scriptInfo]
