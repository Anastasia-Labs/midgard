{- | PlutusV3 and MidgardV1 script-context Data and semantic-summary assembly of
@onchain/aiken/lib/midgard/script-context-v1.ak@ (@midgard/script_context_v1@)
and the bounded-collection guardrail of @bounded-collection-v1.ak@.

Every @DataSummaryV1@ and @DataSequenceSummaryV1@ is its Plutus @Data@
representation (@Constr 0 [...]@), matching "Midgard.Lib.CekData". Every
@L1SlotConfigV1@ and @MidgardTxOutput@ is read by position from its @Data@.

Optimisations over the Aiken source:

* Direct single-pass canonical output decoding ('pdecodeCanonicalOutput')
  validates the exact wire image of @encode_midgard_tx_output@ in one scan over
  the bytes while building the script-context @Value@ map and checking the
  optional inline datum via @pdeserialise@ + @serialiseData@ equality, avoiding
  both double @deserialise_envelope@ passes and the full @encode_midgard_tx_output@
  round-trip.
* Compile-time @DataSummaryV1@ and @DataSequenceSummaryV1@ constants for empty
  lists, empty maps, @None@, @NoOutputDatum@, @Bool@, @0@, @NegInf@/@PosInf@
  interval bounds, @always@ intervals, and the 4-element constant suffix of
  Cardano @TxInfo@ tails.
* Fixed-shape summaries ('pfeeSummary', 'ptransactionIdSummary',
  'pvalidityIntervalSummary', 'pscriptPurposeSummary', 'pprependSigner',
  'pobserverCollectionSummary', 'pledgerOutputSummariesOfAuthenticatedParts')
  hash their known structure directly instead of building intermediate @Data@
  and linking 'psemanticDataSummary'.
* 'pobserverCollectionSummary' unpacks and validates 28-byte hashes up front,
  merge-sorts and deduplicates in O(n log n), and hashes directly.
* 'pprependResolvedDescriptorTxInInfo' decodes @input_cbor@ once rather than
  twice and relies on 'pverifyMembership' already enforcing frontier
  well-formedness.
-}
module Midgard.Lib.ScriptContext (
  -- * Bounded collection constants (@bounded_collection_v1@)
  boundedCollectionVersion,
  maxTxSizeDerivedItemCount,

  -- * Output reconstruction and summaries
  ptxOutData,
  ptxOutSummary,
  pledgerOutputSummaries,
  pledgerOutputSummariesOfAuthenticatedParts,
  pspendDatumSummary,

  -- * Input, descriptor, signer and observer items
  ptxInInfoData,
  pprependResolvedDescriptorTxInInfo,
  pprependOutputDescriptor,
  pprependSigner,
  pobserverCollectionSummary,

  -- * Slot mapping, validity interval, scalar fields and purposes
  pslotToPosixTime,
  pvalidityIntervalSummary,
  pfeeSummary,
  ptransactionIdSummary,
  pscriptPurposeSummary,

  -- * Transaction info and script context assembly
  ptxInfoTailFieldsSummary,
  ptxInfoFromTailSummary,
  ptxInfoSummary,
  pcardanoScriptInfoSummary,
  pcardanoSpendScriptInfoFromDescriptor,
  pscriptContextSummary,
) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.Cbor.Deserialise (pdeserialise)
import Midgard.Lib.CekData (
  dataListNodeDomain,
  dataNodeDomain,
  emptyDataListRoot,
  emptyDataPairRoot,
  pboundedBlobRoot,
  pemptyDataListSummary,
  pemptyDataPairSummary,
  plistDataSummary,
  pmapDataSummary,
  pprependDataListSummary,
  pprependDataPairSummary,
  psemanticDataSummary,
  psmallConstrDataSummary,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconsPair,
  pconstr,
  pconstrFields,
  pconstrOf,
  pguard,
  pmapData,
  pnilPairs,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput (CanonicalAddress (..), pcanonicalAddress, pisCanonicalAddress)
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..), pdecodeMidgardTxInputCbor)
import Midgard.Lib.NativeTx.Components.Decode (pmkPairData)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Machine (pscriptHash)
import Midgard.Lib.ScriptDecode.Summary (pbytesSummary, pintegerMemory, pintegerNode, pintegerSummary)
import Midgard.Lib.ScriptProof (planguageTag, poutputDescriptorLeafHash, presolvedContextItemLeafHash, psignerLeafHash)
import Midgard.Lib.ValidationMerkle (pfrontierCommitment, pfrontierIsWellFormed, pverifyMembership)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD
import PlutusTx.Builtins qualified as Builtins

-- Constants -----------------------------------------------------------------------

boundedCollectionVersion, maxTxSizeDerivedItemCount :: Integer
boundedCollectionVersion = 1
maxTxSizeDerivedItemCount = 16_384

maxOutputCanonicalCborBytes :: Integer
maxOutputCanonicalCborBytes = 16_384

uint64Bound :: Integer
uint64Bound = 18_446_744_073_709_551_616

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

boolFalseSumH, boolTrueSumH, negInfBoundSumH, posInfBoundSumH, alwaysIntervalSumH, int0SumH :: SumH
boolFalseSumH = smallConstrH 0 []
boolTrueSumH = smallConstrH 1 []
negInfBoundSumH = smallConstrH 0 [smallConstrH 0 [], boolTrueSumH]
posInfBoundSumH = smallConstrH 0 [smallConstrH 2 [], boolTrueSumH]
alwaysIntervalSumH = smallConstrH 0 [negInfBoundSumH, posInfBoundSumH]
int0SumH =
  let chunkRoot = blakeH "MidgardCekBlobChunkV1\x41\x00"
      root = blakeH (dataNodeDomain <> "\x84\x04\x58\x20" <> chunkRoot <> "\x01\x05")
   in SumH root 1 5

cardanoTailConst4H :: SeqH
cardanoTailConst4H = fieldsSeqH [emptyMapSumH, emptyListSumH, noneSumH, noneSumH]

emptyListSummary, emptyMapSummary, noneSummary, noOutputDatumSummary :: Term s PData
emptyListSummary = pconstant (sumDataH emptyListSumH)
emptyMapSummary = pconstant (sumDataH emptyMapSumH)
noneSummary = pconstant (sumDataH noneSumH)
noOutputDatumSummary = pconstant (sumDataH noOutputDatumSumH)

boolFalseSummary, boolTrueSummary, negInfBoundSummary, posInfBoundSummary, alwaysIntervalSummary, int0Summary :: Term s PData
boolFalseSummary = pconstant (sumDataH boolFalseSumH)
boolTrueSummary = pconstant (sumDataH boolTrueSumH)
negInfBoundSummary = pconstant (sumDataH negInfBoundSumH)
posInfBoundSummary = pconstant (sumDataH posInfBoundSumH)
alwaysIntervalSummary = pconstant (sumDataH alwaysIntervalSumH)
int0Summary = pconstant (sumDataH int0SumH)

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

txOutRefData :: MidgardTxInput s -> Term s PData
txOutRefData inp = pconstrOf 0 [pB inp.inputTxId, pI inp.inputOutputIndex]

txOutRefSummary :: MidgardTxInput s -> Term s PData
txOutRefSummary inp = smallConstr 0 [phash32Summary # inp.inputTxId, pintegerSummary # inp.inputOutputIndex]

-- | Builds a 3-tuple @(a, b, c)@ in Aiken's Data representation (@List [a, b, c]@).
tripleData :: Term s PData -> Term s PData -> Term s PData -> Term s PData
tripleData a b c = plistData # (pconsBuiltin # a # (pconsBuiltin # b # (pconsBuiltin # c # pcon PNil)))

-- Direct single-pass canonical output decoder -------------------------------------

data PCborNonNegOpt (s :: S)
  = PCborNonNeg (Term s PInteger) (Term s PInteger)
  | PNoCborNonNeg
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PCborNonNegOpt instance PlutusType PCborNonNegOpt

-- | Reads a chunked bignum payload after @0x5f@ up to @0xff@ (chunks <= 64B), never failing.
preadChunkedPayloadOpt :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PCborNonNegOpt)
preadChunkedPayloadOpt = phoistAcyclic $ pfix $ \self -> plam $ \bs len off acc ->
  pif
    (off #< len)
    ( pif
        (pbyteAt bs off #== 0xff)
        (pcon (PCborNonNeg (off + 1) (pbyteStringToInteger # pmostSignificantFirst # acc)))
        ( pmatch (pheadAtMajor 2 bs off) $ \case
            PCborHeadV1 start width ->
              plet (start + width) $ \next ->
                pif
                  (width #<= 64 #&& next #<= len)
                  (self # bs # len # next # (acc <> psliceBS # start # width # bs))
                  (pcon PNoCborNonNeg)
            PNoCborHeadV1 -> pcon PNoCborNonNeg
        )
    )
    (pcon PNoCborNonNeg)

-- | Total canonical non-negative integer reader matching @cbor.serialise(n)@ for @n >= 0@.
preadCanonicalNonNegOpt :: Term s (PByteString :--> PInteger :--> PInteger :--> PCborNonNegOpt)
preadCanonicalNonNegOpt = phoistAcyclic $ plam $ \bs len off ->
  pif
    (off #< len)
    ( pif
        (pbyteAt bs off #== 0xc2)
        ( plet (off + 1) $ \bodyOff ->
            pif
              (bodyOff #< len)
              ( pmatch
                  ( pif
                      (pbyteAt bs bodyOff #== 0x5f)
                      (preadChunkedPayloadOpt # bs # len # (bodyOff + 1) # pconstant "")
                      ( pmatch (pheadAtMajor 2 bs bodyOff) $ \case
                          PCborHeadV1 start width ->
                            plet (start + width) $ \next ->
                              pif
                                (width #<= 64 #&& next #<= len)
                                (pcon (PCborNonNeg next (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # start # width # bs))))
                                (pcon PNoCborNonNeg)
                          PNoCborHeadV1 -> pcon PNoCborNonNeg
                      )
                  )
                  $ \case
                    PCborNonNeg next val ->
                      pif
                        (pconstant uint64Bound #<= val #&& pserialiseData # pI val #== psliceBS # off # (next - off) # bs)
                        (pcon (PCborNonNeg next val))
                        (pcon PNoCborNonNeg)
                    PNoCborNonNeg -> pcon PNoCborNonNeg
              )
              (pcon PNoCborNonNeg)
        )
        ( pmatch (pheadAtMajor 0 bs off) $ \case
            PCborHeadV1 next val -> pcon (PCborNonNeg next val)
            PNoCborHeadV1 -> pcon PNoCborNonNeg
        )
    )
    (pcon PNoCborNonNeg)

data PAssetMapRes (s :: S)
  = PAssetMapRes (Term s PInteger) (Term s (PBuiltinList (PBuiltinPair PData PData)))
  | PNoAssetMap
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PAssetMapRes instance PlutusType PAssetMapRes

-- | Reads @remaining@ canonical @(asset_name, qty)@ entries with strictly increasing names <= 32B and @qty > 0@.
preadAssetQuantities :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PBool :--> PByteString :--> PAssetMapRes)
preadAssetQuantities = phoistAcyclic $ pfix $ \self -> plam $ \bs len off remCount hasPrev prevName ->
  pif
    (remCount #== 0)
    (pcon (PAssetMapRes off pnilPairs))
    ( pmatch (pheadAtMajor 2 bs off) $ \case
        PCborHeadV1 nameStart nameLen ->
          plet (nameStart + nameLen) $ \afterName ->
            pif
              (nameLen #<= 32 #&& afterName #<= len)
              ( plet (psliceBS # nameStart # nameLen # bs) $ \name ->
                  pif
                    (pif hasPrev (prevName #< name) (pconstant True))
                    ( pmatch (preadCanonicalNonNegOpt # bs # len # afterName) $ \case
                        PCborNonNeg afterQty qty ->
                          pif
                            (0 #< qty)
                            ( pmatch (self # bs # len # afterQty # (remCount - 1) # pconstant True # name) $ \case
                                PAssetMapRes endOff restPairs ->
                                  pcon (PAssetMapRes endOff (pconsPair # (pmkPairData # pB name # pI qty) # restPairs))
                                PNoAssetMap -> pcon PNoAssetMap
                            )
                            (pcon PNoAssetMap)
                        PNoCborNonNeg -> pcon PNoAssetMap
                    )
                    (pcon PNoAssetMap)
              )
              (pcon PNoAssetMap)
        PNoCborHeadV1 -> pcon PNoAssetMap
    )

-- | Reads @remaining@ canonical @(policy_id, asset_map)@ entries with strictly increasing 28B policies and non-empty asset maps.
preadPolicyAssets :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PBool :--> PByteString :--> PAssetMapRes)
preadPolicyAssets = phoistAcyclic $ pfix $ \self -> plam $ \bs len off remCount hasPrev prevPolicy ->
  pif
    (remCount #== 0)
    (pcon (PAssetMapRes off pnilPairs))
    ( pif
        (off + 30 #<= len #&& pbyteAt bs off #== 0x58 #&& pbyteAt bs (off + 1) #== 0x1c)
        ( plet (psliceBS # (off + 2) # 28 # bs) $ \policyId ->
            pif
              (pif hasPrev (prevPolicy #< policyId) (pconstant True))
              ( pmatch (pheadAtMajor 5 bs (off + 30)) $ \case
                  PCborHeadV1 qStart qCount ->
                    pif
                      (0 #< qCount)
                      ( pmatch (preadAssetQuantities # bs # len # qStart # qCount # pconstant False # pconstant "") $ \case
                          PAssetMapRes afterPolicy qPairs ->
                            pmatch (self # bs # len # afterPolicy # (remCount - 1) # pconstant True # policyId) $ \case
                              PAssetMapRes endOff restPolicies ->
                                pcon (PAssetMapRes endOff (pconsPair # (pmkPairData # pB policyId # (pmapData # qPairs)) # restPolicies))
                              PNoAssetMap -> pcon PNoAssetMap
                          PNoAssetMap -> pcon PNoAssetMap
                      )
                      (pcon PNoAssetMap)
                  PNoCborHeadV1 -> pcon PNoAssetMap
              )
              (pcon PNoAssetMap)
        )
        (pcon PNoAssetMap)
    )

data PDecodedOutput (s :: S)
  = PDecodedOutput
      (Term s PByteString)
      (Term s PInteger)
      (Term s (PBuiltinList (PBuiltinPair PData PData)))
      (Term s (PMaybe PData))
      (Term s (PMaybe PByteString))
  | PNoDecodedOutput
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PDecodedOutput instance PlutusType PDecodedOutput

data PDatumRead (s :: S)
  = PDatumRead (Term s PInteger) (Term s PData)
  | PNoDatum
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PDatumRead instance PlutusType PDatumRead

data PScriptRead (s :: S)
  = PScriptRead (Term s PInteger) (Term s PByteString)
  | PNoScript
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PScriptRead instance PlutusType PScriptRead

-- | Reads a canonical definite byte-string wrapper holding canonical Plutus Data.
preadCanonicalDatum :: Term s (PByteString :--> PInteger :--> PInteger :--> PDatumRead)
preadCanonicalDatum = phoistAcyclic $ plam $ \bs len off ->
  pmatch (pheadAtMajor 2 bs off) $ \case
    PCborHeadV1 start width ->
      plet (start + width) $ \next ->
        pif
          (next #<= len)
          ( plet (psliceBS # start # width # bs) $ \datumCbor ->
              pmatch (pdeserialise # datumCbor) $ \case
                PJust datum ->
                  pif
                    (pserialiseData # datum #== datumCbor)
                    (pcon (PDatumRead next datum))
                    (pcon PNoDatum)
                PNothing -> pcon PNoDatum
          )
          (pcon PNoDatum)
    PNoCborHeadV1 -> pcon PNoDatum

-- | Reads a canonical versioned reference script (@[0|3|128, bytes]@) and hashes it.
preadCanonicalScript :: Term s (PByteString :--> PInteger :--> PInteger :--> PScriptRead)
preadCanonicalScript = phoistAcyclic $ plam $ \bs len off ->
  pif
    (off + 2 #< len #&& pbyteAt bs off #== 0x82)
    ( plet (pbyteAt bs (off + 1)) $ \tByte ->
        let finish lang tagNext =
              pmatch (pheadAtMajor 2 bs tagNext) $ \case
                PCborHeadV1 start width ->
                  plet (start + width) $ \next ->
                    pif
                      (next #<= len)
                      (pcon (PScriptRead next (pscriptHash lang (psliceBS # start # width # bs))))
                      (pcon PNoScript)
                PNoCborHeadV1 -> pcon PNoScript
         in pif
              (tByte #== 0 #|| tByte #== 3)
              (finish tByte (off + 2))
              ( pif
                  (tByte #== 0x18 #&& pbyteAt bs (off + 2) #== 0x80)
                  (finish 128 (off + 3))
                  (pcon PNoScript)
              )
    )
    (pcon PNoScript)

{- | Single-pass canonical Midgard output decoder: accepts exactly the image of
@encode_midgard_tx_output@ within 16,384 bytes with canonical address, sorted
value, canonical Plutus Data inline datum, and valid versioned reference script.
-}
pdecodeCanonicalOutput :: Term s (PByteString :--> PDecodedOutput)
pdecodeCanonicalOutput = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    pif
      (len #<= pconstant maxOutputCanonicalCborBytes #&& 34 #<= len)
      ( plet (pbyteAt bs 0) $ \hdr ->
          pif
            (0xa2 #<= hdr #&& hdr #<= 0xa4 #&& pbyteAt bs 1 #== 0 #&& pbyteAt bs 2 #== 0x58)
            ( plet (pbyteAt bs 3) $ \addrLen ->
                plet (4 + addrLen) $ \off1 ->
                  pif
                    ((addrLen #== 29 #|| addrLen #== 57) #&& off1 + 3 #<= len #&& pbyteAt bs off1 #== 1 #&& pbyteAt bs (off1 + 1) #== 0x82)
                    ( plet (psliceBS # 4 # addrLen # bs) $ \addrBytes ->
                        pif
                          (pisCanonicalAddress # addrBytes)
                          ( pmatch (preadCanonicalNonNegOpt # bs # len # (off1 + 2)) $ \case
                              PCborNonNeg afterLove lovelace ->
                                pmatch (pheadAtMajor 5 bs afterLove) $ \case
                                  PCborHeadV1 mapStart policyCount ->
                                    pmatch (preadPolicyAssets # bs # len # mapStart # policyCount # pconstant False # pconstant "") $ \case
                                      PAssetMapRes afterVal assetPairs ->
                                        let done datum scriptHash =
                                              pcon (PDecodedOutput addrBytes lovelace assetPairs datum scriptHash)
                                         in pif
                                              (hdr #== 0xa2)
                                              (pif (afterVal #== len) (done (pcon PNothing) (pcon PNothing)) (pcon PNoDecodedOutput))
                                              ( pif
                                                  (afterVal #< len)
                                                  ( plet (pbyteAt bs afterVal) $ \k2 ->
                                                      pif
                                                        (hdr #== 0xa3)
                                                        ( pif
                                                            (k2 #== 2)
                                                            ( pmatch (preadCanonicalDatum # bs # len # (afterVal + 1)) $ \case
                                                                PDatumRead end datum ->
                                                                  pif (end #== len) (done (pcon (PJust datum)) (pcon PNothing)) (pcon PNoDecodedOutput)
                                                                PNoDatum -> pcon PNoDecodedOutput
                                                            )
                                                            ( pif
                                                                (k2 #== 3)
                                                                ( pmatch (preadCanonicalScript # bs # len # (afterVal + 1)) $ \case
                                                                    PScriptRead end sh ->
                                                                      pif (end #== len) (done (pcon PNothing) (pcon (PJust sh))) (pcon PNoDecodedOutput)
                                                                    PNoScript -> pcon PNoDecodedOutput
                                                                )
                                                                (pcon PNoDecodedOutput)
                                                            )
                                                        )
                                                        -- hdr == 0xa4: key 2 then key 3.
                                                        ( pif
                                                            (k2 #== 2)
                                                            ( pmatch (preadCanonicalDatum # bs # len # (afterVal + 1)) $ \case
                                                                PDatumRead afterDatum datum ->
                                                                  pif
                                                                    (afterDatum #< len #&& pbyteAt bs afterDatum #== 3)
                                                                    ( pmatch (preadCanonicalScript # bs # len # (afterDatum + 1)) $ \case
                                                                        PScriptRead end sh ->
                                                                          pif (end #== len) (done (pcon (PJust datum)) (pcon (PJust sh))) (pcon PNoDecodedOutput)
                                                                        PNoScript -> pcon PNoDecodedOutput
                                                                    )
                                                                    (pcon PNoDecodedOutput)
                                                                PNoDatum -> pcon PNoDecodedOutput
                                                            )
                                                            (pcon PNoDecodedOutput)
                                                        )
                                                  )
                                                  (pcon PNoDecodedOutput)
                                              )
                                      PNoAssetMap -> pcon PNoDecodedOutput
                                  PNoCborHeadV1 -> pcon PNoDecodedOutput
                              PNoCborNonNeg -> pcon PNoDecodedOutput
                          )
                          (pcon PNoDecodedOutput)
                    )
                    (pcon PNoDecodedOutput)
            )
            (pcon PNoDecodedOutput)
      )
      (pcon PNoDecodedOutput)

-- Address & value conversion from decoded output ----------------------------------

paddressDataFromBytes :: Term s (PByteString :--> PBool :--> PData)
paddressDataFromBytes = phoistAcyclic $ plam $ \addrBytes midgardEnc ->
  pcanonicalAddress addrBytes perror $ \a ->
    let cred isScript h = pforgetData (pconstrBuiltin # pif isScript 1 0 # (pconsBuiltin # pB h # pcon PNil))
        stake =
          pif
            a.hasStake
            (pconstrOf 0 [pconstrOf 0 [cred a.stakeIsScript a.stakeHash]])
            (pconstant (PD.Constr 1 []))
     in pforgetData
          ( pconstrBuiltin
              # pif (midgardEnc #&& a.protected) 1 0
              # (pconsBuiltin # cred a.paymentIsScript a.paymentHash # (pconsBuiltin # stake # pcon PNil))
          )

paddressSummaryFromBytes :: Term s (PByteString :--> PBool :--> PData)
paddressSummaryFromBytes = phoistAcyclic $ plam $ \addrBytes midgardEnc ->
  pcanonicalAddress addrBytes perror $ \a ->
    let credSum isScript h = smallConstr (pif isScript 1 0) [phash28Summary # h]
        stakeSum =
          pif
            a.hasStake
            (smallConstr 0 [smallConstr 0 [credSum a.stakeIsScript a.stakeHash]])
            noneSummary
     in smallConstr (pif (midgardEnc #&& a.protected) 1 0) [credSum a.paymentIsScript a.paymentHash, stakeSum]

pscriptValueData :: Term s (PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PData)
pscriptValueData = phoistAcyclic $ plam $ \lovelace assetPairs ->
  pmapData
    # pif
      (lovelace #== 0)
      assetPairs
      ( pconsPair
          # (pmkPairData # pB (pconstant "") # (pmapData # (pconsPair # (pmkPairData # pB (pconstant "") # pI lovelace) # pnilPairs)))
          # assetPairs
      )

-- 1. tx_out_data_v1 ---------------------------------------------------------------

-- | @tx_out_data_v1(output_cbor, midgard_encoding)@.
ptxOutData :: Term s (PByteString :--> PBool :--> PMaybe PData)
ptxOutData = phoistAcyclic $ plam $ \outputCbor midgardEnc ->
  pmatch (pdecodeCanonicalOutput # outputCbor) $ \case
    PNoDecodedOutput -> pcon PNothing
    PDecodedOutput addrBytes lovelace assetPairs decDatum decScriptHash ->
      let datumD = pmatch decDatum $ \case
            PNothing -> pconstant (PD.Constr 0 [])
            PJust d -> pconstrOf 2 [d]
          refScriptD = pmatch decScriptHash $ \case
            PNothing -> pconstant (PD.Constr 1 [])
            PJust sh -> pconstrOf 0 [pB sh]
       in pcon $
            PJust $
              pconstrOf
                0
                [ paddressDataFromBytes # addrBytes # midgardEnc
                , pscriptValueData # lovelace # assetPairs
                , datumD
                , refScriptD
                ]

-- 2. tx_out_summary_v1 ------------------------------------------------------------

-- | @tx_out_summary_v1(output_cbor, midgard_encoding)@.
ptxOutSummary :: Term s (PByteString :--> PBool :--> PMaybe PData)
ptxOutSummary = phoistAcyclic $ plam $ \outputCbor midgardEnc ->
  pmatch (pdecodeCanonicalOutput # outputCbor) $ \case
    PNoDecodedOutput -> pcon PNothing
    PDecodedOutput addrBytes lovelace assetPairs decDatum decScriptHash ->
      let datumFieldSum = pmatch decDatum $ \case
            PNothing -> noOutputDatumSummary
            PJust d -> smallConstr 2 [psemanticDataSummary # d]
          refScriptSum = pmatch decScriptHash $ \case
            PNothing -> noneSummary
            PJust sh -> smallConstr 0 [phash28Summary # sh]
       in pcon $
            PJust $
              smallConstr
                0
                [ paddressSummaryFromBytes # addrBytes # midgardEnc
                , psemanticDataSummary # (pscriptValueData # lovelace # assetPairs)
                , datumFieldSum
                , refScriptSum
                ]

-- 3. ledger_output_summaries_v1 ---------------------------------------------------

-- | @ledger_output_summaries_v1(output_cbor)@: returns @PMaybe@ of the 3-tuple Data list.
pledgerOutputSummaries :: Term s (PByteString :--> PMaybe PData)
pledgerOutputSummaries = phoistAcyclic $ plam $ \outputCbor ->
  pmatch (pdecodeCanonicalOutput # outputCbor) $ \case
    PNoDecodedOutput -> pcon PNothing
    PDecodedOutput addrBytes lovelace assetPairs decDatum decScriptHash ->
      plet (psemanticDataSummary # (pscriptValueData # lovelace # assetPairs)) $ \valSum ->
        let refScriptSum = pmatch decScriptHash $ \case
              PNothing -> noneSummary
              PJust sh -> smallConstr 0 [phash28Summary # sh]
         in plet refScriptSum $ \refSum ->
              let buildWith datumFieldSum spendDatumSum =
                    plet (smallConstr 0 [paddressSummaryFromBytes # addrBytes # pconstant False, valSum, datumFieldSum, refSum]) $ \cardanoOut ->
                      plet (pbyteAt addrBytes 0) $ \hdr ->
                        plet
                          ( pif
                              (8 #<= pmod # hdr # 16)
                              (smallConstr 0 [paddressSummaryFromBytes # addrBytes # pconstant True, valSum, datumFieldSum, refSum])
                              cardanoOut
                          )
                          $ \midgardOut ->
                            pcon (PJust (tripleData cardanoOut midgardOut spendDatumSum))
               in pmatch decDatum $ \case
                    PNothing -> buildWith noOutputDatumSummary noneSummary
                    PJust d ->
                      plet (psemanticDataSummary # d) $ \dSum ->
                        buildWith (smallConstr 2 [dSum]) (smallConstr 0 [dSum])

-- 4. ledger_output_summaries_of_authenticated_parts_v1 ----------------------------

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

-- 5. tx_in_info_data_v1 -----------------------------------------------------------

-- | @tx_in_info_data_v1(input_cbor, output_cbor, midgard_encoding)@.
ptxInInfoData :: Term s (PByteString :--> PByteString :--> PBool :--> PMaybe PData)
ptxInInfoData = phoistAcyclic $ plam $ \inputCbor outputCbor midgardEnc ->
  pdecodeMidgardTxInputCbor inputCbor $ \inp ->
    pmatch (ptxOutData # outputCbor # midgardEnc) $ \case
      PNothing -> pcon PNothing
      PJust outD -> pcon (PJust (pconstrOf 0 [txOutRefData inp, outD]))

-- 6. prepend_resolved_descriptor_tx_in_info_v1 ------------------------------------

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

-- 7. prepend_output_descriptor_v1 -------------------------------------------------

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

-- 8. prepend_signer_v1 ------------------------------------------------------------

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

-- 9. observer_collection_summary_v1 -----------------------------------------------

data PUnpackedObservers (s :: S)
  = PUnpackedOk (Term s (PBuiltinList PByteString))
  | PUnpackedBad
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PUnpackedObservers instance PlutusType PUnpackedObservers

-- | Unpacks observer hashes and checks every item is 28 bytes in one walk.
punpackObservers28 :: Term s (PBuiltinList PData :--> PUnpackedObservers)
punpackObservers28 = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon (PUnpackedOk (pcon PNil))) $ \xD rest ->
    plet (pasByteStr # xD) $ \h ->
      pif
        (plengthBS # h #== 28)
        ( pmatch (self # rest) $ \case
            PUnpackedOk ys -> pcon (PUnpackedOk (pconsBuiltin # h # ys))
            PUnpackedBad -> pcon PUnpackedBad
        )
        (pcon PUnpackedBad)

pmergeUnique :: Term s (PBuiltinList PByteString :--> PBuiltinList PByteString :--> PBuiltinList PByteString)
pmergeUnique = phoistAcyclic $ pfix $ \self -> plam $ \xs ys ->
  pcaseList xs ys $ \x xRest ->
    pcaseList ys xs $ \y yRest ->
      pif
        (x #< y)
        (pconsBuiltin # x # (self # xRest # ys))
        ( pif
            (y #< x)
            (pconsBuiltin # y # (self # xs # yRest))
            (pconsBuiltin # x # (self # xRest # yRest))
        )

data PSplitBS (s :: S) = PSplitBS (Term s (PBuiltinList PByteString)) (Term s (PBuiltinList PByteString))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PSplitBS instance PlutusType PSplitBS

psplitAlt :: Term s (PBuiltinList PByteString :--> PSplitBS)
psplitAlt = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon (PSplitBS (pcon PNil) (pcon PNil))) $ \x rest ->
    pmatch (self # rest) $ \(PSplitBS a b) ->
      pcon (PSplitBS (pconsBuiltin # x # b) a)

psortUnique :: Term s (PBuiltinList PByteString :--> PBuiltinList PByteString)
psortUnique = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) $ \_ rest ->
    pcaseList rest xs $ \_ _ ->
      pmatch (psplitAlt # xs) $ \(PSplitBS left right) ->
        pmergeUnique # (self # left) # (self # right)

pfoldMidgardObservers :: Term s (PBuiltinList PByteString :--> PData)
pfoldMidgardObservers = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs pemptyDataListSummary $ \h rest ->
    pprependDataListSummary # (phash28Summary # h) # (self # rest)

pfoldCardanoObservers :: Term s (PBuiltinList PByteString :--> PData)
pfoldCardanoObservers = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs pemptyDataPairSummary $ \h rest ->
    pprependDataPairSummary # smallConstr 1 [phash28Summary # h] # int0Summary # (self # rest)

-- | @observer_collection_summary_v1(observers, midgard_encoding)@.
pobserverCollectionSummary :: Term s (PBuiltinList PData :--> PBool :--> PMaybe PData)
pobserverCollectionSummary = phoistAcyclic $ plam $ \observers midgardEnc ->
  pmatch (punpackObservers28 # observers) $ \case
    PUnpackedBad -> pcon PNothing
    PUnpackedOk hashes ->
      plet (psortUnique # hashes) $ \canonical ->
        plet (pif midgardEnc (pfoldMidgardObservers # canonical) (pfoldCardanoObservers # canonical)) $ \seqSum ->
          pif
            (seqLength seqSum #<= pconstant maxTxSizeDerivedItemCount)
            (pcon (PJust (pif midgardEnc (plistDataSummary # seqSum) (pmapDataSummary # seqSum))))
            (pcon PNothing)

-- 10. slot_to_posix_time_v1 -------------------------------------------------------

-- | @slot_to_posix_time_v1(slot_config, slot)@.
pslotToPosixTime :: Term s (PData :--> PInteger :--> PInteger)
pslotToPosixTime = phoistAcyclic $ plam $ \slotConfigD slot ->
  pats [0, 1, 2] (pconstrFields slotConfigD) $ \case
    [zeroTimeD, zeroSlotD, slotLenD] ->
      pasInt # zeroTimeD + (slot - pasInt # zeroSlotD) * pasInt # slotLenD
    _ -> perror

-- 11. validity_interval_summary_v1 ------------------------------------------------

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

-- 12. fee_summary_v1 --------------------------------------------------------------

-- | @fee_summary_v1(fee)@.
pfeeSummary :: Term s (PInteger :--> PData)
pfeeSummary = pboundedIntegerSummary

-- 13. transaction_id_summary_v1 ---------------------------------------------------

-- | @transaction_id_summary_v1(transaction_id)@: fails when not 32 bytes.
ptransactionIdSummary :: Term s (PByteString :--> PData)
ptransactionIdSummary = phoistAcyclic $ plam $ \txId ->
  pguard (plengthBS # txId #== 32) (phash32Summary # txId)

-- 14. script_purpose_summary_v1 ---------------------------------------------------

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

-- 15. tx_info_tail_fields_summary_v1 ----------------------------------------------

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

-- 16. tx_info_from_tail_summary_v1 ------------------------------------------------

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

-- 17. tx_info_summary_v1 ----------------------------------------------------------

-- | @tx_info_summary_v1@.
ptxInfoSummary ::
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
        :--> PByteString
        :--> PData
    )
ptxInfoSummary = phoistAcyclic $ plam $ \slotConfig midgardEnc inputs refInputs outputs fee valStart valEnd observers signers mint redeemerItems txId ->
  ptxInfoFromTailSummary
    # slotConfig
    # midgardEnc
    # inputs
    # refInputs
    # outputs
    # fee
    # valStart
    # valEnd
    # observers
    # mint
    # (ptxInfoTailFieldsSummary # midgardEnc # observers # signers # mint # redeemerItems # txId)

-- 18. spend_datum_summary_v1 ------------------------------------------------------

-- | @spend_datum_summary_v1(output_cbor)@.
pspendDatumSummary :: Term s (PByteString :--> PMaybe PData)
pspendDatumSummary = phoistAcyclic $ plam $ \outputCbor ->
  pmatch (pdecodeCanonicalOutput # outputCbor) $ \case
    PNoDecodedOutput -> pcon PNothing
    PDecodedOutput _ _ _ decDatum _ ->
      pmatch decDatum $ \case
        PNothing -> pcon (PJust noneSummary)
        PJust d -> pcon (PJust (smallConstr 0 [psemanticDataSummary # d]))

-- 19. cardano_script_info_summary_v1 ----------------------------------------------

-- | @cardano_script_info_summary_v1(purpose_kind, script_hash, subject, spend_output_cbor)@.
pcardanoScriptInfoSummary :: Term s (PInteger :--> PByteString :--> PByteString :--> PData :--> PMaybe PData)
pcardanoScriptInfoSummary = phoistAcyclic $ plam $ \purposeKind scriptHash subject spendOutputOptD ->
  pconstr spendOutputOptD $ \optTag optFields ->
    pif
      (purposeKind #== 0)
      ( pguard (optTag #== 0) $
          pnonEmpty optFields $ \outCborD _ ->
            pdecodeMidgardTxInputCbor subject $ \inp ->
              pmatch (pspendDatumSummary # (pasByteStr # outCborD)) $ \case
                PNothing -> pcon PNothing
                PJust datumSum -> pcon (PJust (smallConstr 1 [txOutRefSummary inp, datumSum]))
      )
      ( pif
          (optTag #== 1)
          (pscriptPurposeSummary # purposeKind # scriptHash # subject # pconstant False)
          (pcon PNothing)
      )

-- 20. cardano_spend_script_info_from_descriptor_v1 --------------------------------

-- | @cardano_spend_script_info_from_descriptor_v1(subject, descriptor_cbor)@.
pcardanoSpendScriptInfoFromDescriptor :: Term s (PByteString :--> PByteString :--> PMaybe PData)
pcardanoSpendScriptInfoFromDescriptor = phoistAcyclic $ plam $ \subject descriptorCbor ->
  pdecodeMidgardTxInputCbor subject $ \inp ->
    pmatch (pdecodeCommitment # descriptorCbor) $ \desc ->
      pif
        (desc.outputIndex #== inp.inputOutputIndex)
        (pcon (PJust (smallConstr 1 [txOutRefSummary inp, desc.cardanoSpendDatum])))
        (pcon PNothing)

-- 21. script_context_summary_v1 ---------------------------------------------------

-- | @script_context_summary_v1(tx_info, redeemer, script_info)@.
pscriptContextSummary :: Term s (PData :--> PData :--> PData :--> PData)
pscriptContextSummary = phoistAcyclic $ plam $ \txInfo redeemer scriptInfo ->
  smallConstr 0 [txInfo, redeemer, scriptInfo]
