{-# LANGUAGE DuplicateRecordFields #-}

{- | Redeemer item proof state machine and descriptor wrapper of:

* @onchain/aiken/lib/midgard/redeemer-item-proof-v1.ak@ (100%)
* @onchain/aiken/lib/midgard/script-sources-descriptor.ak@ (100%)

Optimizations over the Aiken source:

* 'pinitialControlHash' fuses the 33-byte domain, array header @0x90@,
  @version = 1@, and the 9-byte empty-descriptor + @None@ tail into compile-time
  constants.
* 'pdecodeControlV1' parses the canonical definite-length wire encoding directly
  and delegates any present traversal directly to "Midgard.Lib.CekData.Traverse"'s
  'Traverse.pdecodeControl', avoiding @cbor_deserialise@ linkage and
  re-encoding round-trips while matching Aiken's exact acceptance set (including
  bignums up to @dataBound = 64@ bytes).
* 'pdescriptorControlIsWellFormedV1', 'phashDescriptorControlV1', and
  'pdescriptorStepV1' never link "Midgard.Lib.CekData.Traverse".
-}
module Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem (
  -- * Constants
  version,
  redeemerFieldIndex,
  modeDescriptor,
  modeData,
  stageHeader,
  stageTail,
  stageData,
  stageTerminal,
  maxHeaderSpan,
  maxTailSpan,
  controlDomain,

  -- * Validation & construction (@redeemer-item-proof-v1.ak@)
  pstageDataOuterFieldsAreWellFormedV1,
  pouterFieldsAreWellFormed,
  pcontrolIsWellFormed,
  pinitialControlV1,
  pinitialControlHash,
  pencodeControlV1,
  phashOuterWithCheckedOptionalTraversal,
  pstageDataOuterControlPrefixV1,
  pstageDataSomeTraversalHashPrefixV1,
  phashStageDataFromAuthenticatedPrefixV1,
  phashStageDataOuterWithCheckedTraversalV1,
  pdecodeControlV1,
  phashControlV1,
  pdescriptorV1,
  pfinalizeV1,
  pnextSourceSpanV1,
  pprevalidatedNextSourceSpan,
  pauthenticateSourceWindow,
  pprevalidatedOpenHeader,
  pprevalidatedOpenTail,
  pstepV1,

  -- * Descriptor-mode fast path (@redeemer-item-proof-v1.ak@)
  pdescriptorControlIsWellFormedV1,
  phashDescriptorControlV1,
  pdescriptorStepV1,

  -- * Descriptor wrapper (@script-sources-descriptor.ak@)
  pdescriptorFullControl,
  pdescriptorAuxiliary,
  pdescriptorNarrowControl,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cbor.BoundedItem qualified as BoundedItem
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.CekData.Traverse qualified as Traverse
import Midgard.Lib.Data (
  (#&&),
  (#/=),
  (#||),
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisEmpty,
  pnoMore,
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

version, redeemerFieldIndex :: Integer
version = 1
redeemerFieldIndex = 8

modeDescriptor, modeData :: Integer
modeDescriptor = 0
modeData = 1

stageHeader, stageTail, stageData, stageTerminal :: Integer
stageHeader = 0
stageTail = 1
stageData = 2
stageTerminal = 3

maxHeaderSpan, maxTailSpan :: Integer
maxHeaderSpan = 28
maxTailSpan = 19

controlDomain :: ByteString
controlDomain = "MidgardRedeemerItemProofControlV1"

-- Internal helpers ------------------------------------------------------------

psupportedPurposeTag :: Term s PInteger -> Term s PBool
psupportedPurposeTag tag = tag #== 0 #|| tag #== 1 #|| tag #== 3 #|| tag #== 6

pisNone :: Term s PData -> Term s PBool
pisNone optD = pconstr optD (\t fs -> t #== 1 #&& pisEmpty fs)

-- | Unpacked 16 raw Data fields of @RedeemerItemProofControlV1@.
data ControlFields s = ControlFields
  { cfVer :: Term s PData
  , cfMode :: Term s PData
  , cfStage :: Term s PData
  , cfItemIdx :: Term s PData
  , cfItemCnt :: Term s PData
  , cfTotLen :: Term s PData
  , cfComm :: Term s PData
  , cfExpTag :: Term s PData
  , cfExpPtr :: Term s PData
  , cfPurpTag :: Term s PData
  , cfPtrIdx :: Term s PData
  , cfDataOff :: Term s PData
  , cfDataLen :: Term s PData
  , cfExMem :: Term s PData
  , cfExSteps :: Term s PData
  , cfTrav :: Term s PData
  }

withControl :: Term s PData -> (ControlFields s -> Term s r) -> Term s r
withControl ctrlD k =
  pfieldsN 16 (pconstrFields ctrlD) $ \case
    [v, m, st, ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es, tr] -> \_ ->
      k (ControlFields v m st ii ic tl cm et ep pt pi' doff dlen em es tr)
    _ -> \_ -> perror

-- | @opened_descriptor_is_well_formed@ on already-unboxed fields.
popenedDescriptorWf ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
popenedDescriptorWf totLen expTag expPtr purpTag ptrIdx dataOff dataLen =
  plet (totLen - dataOff - dataLen) $ \tailLen ->
    psupportedPurposeTag purpTag
      #&& 0 #<= ptrIdx
      #&& 0 #< dataOff
      #&& 0 #< dataLen
      #&& dataOff + dataLen #< totLen
      #&& 0 #< tailLen
      #&& tailLen #<= pconstant maxTailSpan
      #&& pif (expTag #== (-1)) (pconstant True) (purpTag #== expTag #&& ptrIdx #== expPtr)

-- | Common prefix checks shared by 'pstageDataOuterFieldsAreWellFormedV1' and 'pouterFieldsAreWellFormed'.
pexpectedIsValid :: Term s PInteger -> Term s PInteger -> Term s PBool
pexpectedIsValid expTag expPtr =
  (expTag #== (-1) #&& expPtr #== (-1))
    #|| (psupportedPurposeTag expTag #&& 0 #<= expPtr)

-- | Checks @stage_data_outer_fields_are_well_formed_v1@ on unpacked fields.
pstageDataOuterWfFields :: ControlFields s -> Term s PBool
pstageDataOuterWfFields c =
  plet (pasInt # c.cfItemIdx) $ \itemIdx ->
    plet (pasInt # c.cfTotLen) $ \totLen ->
      plet (pasInt # c.cfExpTag) $ \expTag ->
        plet (pasInt # c.cfExpPtr) $ \expPtr ->
          plet (pasInt # c.cfDataOff) $ \dataOff ->
            plet (pasInt # c.cfDataLen) $ \dataLen ->
              pasInt # c.cfVer #== pconstant version
                #&& pasInt # c.cfMode #== pconstant modeData
                #&& pasInt # c.cfStage #== pconstant stageData
                #&& 0 #<= itemIdx
                #&& itemIdx #< pasInt # c.cfItemCnt
                #&& 0 #< totLen
                #&& plengthBS # (pasByteStr # c.cfComm) #== 32
                #&& pexpectedIsValid expTag expPtr
                #&& popenedDescriptorWf totLen expTag expPtr (pasInt # c.cfPurpTag) (pasInt # c.cfPtrIdx) dataOff dataLen
                #&& 0 #<= pasInt # c.cfExMem
                #&& 0 #<= pasInt # c.cfExSteps
                #&& pconstr
                  c.cfTrav
                  ( \tTag tFields ->
                      tTag #== 0
                        #&& pats [2, 3] (pconstrFields (pat 0 tFields))
                          ( \case
                              [srcStartD, srcLenD] ->
                                pasInt # srcStartD #== dataOff #&& pasInt # srcLenD #== dataLen
                              _ -> perror
                          )
                  )

-- | @redeemer_item_proof_v1.stage_data_outer_fields_are_well_formed_v1@.
pstageDataOuterFieldsAreWellFormedV1 :: Term s (PData :--> PBool)
pstageDataOuterFieldsAreWellFormedV1 = phoistAcyclic $ plam $ \ctrlD ->
  withControl ctrlD pstageDataOuterWfFields

-- | @redeemer_item_proof_v1.outer_fields_are_well_formed@ on unpacked fields.
pouterWfFields :: ControlFields s -> Term s PBool
pouterWfFields c =
  plet (pasInt # c.cfMode) $ \mode ->
    plet (pasInt # c.cfStage) $ \stage ->
      plet (pasInt # c.cfItemIdx) $ \itemIdx ->
        plet (pasInt # c.cfTotLen) $ \totLen ->
          plet (pasInt # c.cfExpTag) $ \expTag ->
            plet (pasInt # c.cfExpPtr) $ \expPtr ->
              pasInt # c.cfVer #== pconstant version
                #&& (mode #== pconstant modeDescriptor #|| mode #== pconstant modeData)
                #&& pconstant stageHeader #<= stage
                #&& stage #<= pconstant stageTerminal
                #&& 0 #<= itemIdx
                #&& itemIdx #< pasInt # c.cfItemCnt
                #&& 0 #< totLen
                #&& plengthBS # (pasByteStr # c.cfComm) #== 32
                #&& pexpectedIsValid expTag expPtr
                #&& pif
                  (stage #== pconstant stageHeader)
                  ( pasInt # c.cfPurpTag #== (-1)
                      #&& pasInt # c.cfPtrIdx #== (-1)
                      #&& pasInt # c.cfDataOff #== 0
                      #&& pasInt # c.cfDataLen #== 0
                      #&& pasInt # c.cfExMem #== (-1)
                      #&& pasInt # c.cfExSteps #== (-1)
                      #&& pisNone c.cfTrav
                  )
                  ( plet (pasInt # c.cfDataOff) $ \dataOff ->
                      plet (pasInt # c.cfDataLen) $ \dataLen ->
                        popenedDescriptorWf totLen expTag expPtr (pasInt # c.cfPurpTag) (pasInt # c.cfPtrIdx) dataOff dataLen
                          #&& pif
                            (stage #== pconstant stageTail)
                            ( pasInt # c.cfExMem #== (-1)
                                #&& pasInt # c.cfExSteps #== (-1)
                                #&& pisNone c.cfTrav
                            )
                            ( 0 #<= pasInt # c.cfExMem
                                #&& 0 #<= pasInt # c.cfExSteps
                                #&& pif
                                  (stage #== pconstant stageData)
                                  ( mode #== pconstant modeData
                                      #&& pconstr
                                        c.cfTrav
                                        ( \tTag tFields ->
                                            tTag #== 0
                                              #&& pats [2, 3] (pconstrFields (pat 0 tFields))
                                                ( \case
                                                    [sStartD, sLenD] -> pasInt # sStartD #== dataOff #&& pasInt # sLenD #== dataLen
                                                    _ -> perror
                                                )
                                        )
                                  )
                                  ( pif
                                      (mode #== pconstant modeDescriptor)
                                      (pisNone c.cfTrav)
                                      ( pconstr
                                          c.cfTrav
                                          ( \tTag tFields ->
                                              tTag #== 0
                                                #&& pats [1, 2, 3, 8] (pconstrFields (pat 0 tFields))
                                                  ( \case
                                                      [tStageD, sStartD, sLenD, resD] ->
                                                        pasInt # tStageD #== pconstant Traverse.stageTerminal
                                                          #&& pasInt # sStartD #== dataOff
                                                          #&& pasInt # sLenD #== dataLen
                                                          #&& pconstr resD (\rTag _ -> rTag #== 0)
                                                      _ -> perror
                                                  )
                                          )
                                      )
                                  )
                            )
                  )

-- | @redeemer_item_proof_v1.outer_fields_are_well_formed@.
pouterFieldsAreWellFormed :: Term s (PData :--> PBool)
pouterFieldsAreWellFormed = phoistAcyclic $ plam $ \ctrlD ->
  withControl ctrlD pouterWfFields

-- | @redeemer_item_proof_v1.control_is_well_formed@.
pcontrolIsWellFormed :: Term s (PData :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \ctrlD ->
  withControl ctrlD $ \c ->
    pouterWfFields c
      #&& pconstr
        c.cfTrav
        ( \tTag tFields ->
            pif
              (tTag #== 1)
              (pconstant True)
              (Traverse.pcontrolIsWellFormed # Traverse.pfromTraverseData (pat 0 tFields))
        )

-- | Shared initial-control parameter validation.
pinitialParamsValid ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
pinitialParamsValid mode itemIdx itemCnt totLen comm expTag expPtr =
  (mode #== pconstant modeDescriptor #|| mode #== pconstant modeData)
    #&& 0 #<= itemIdx
    #&& itemIdx #< itemCnt
    #&& 0 #< totLen
    #&& plengthBS # comm #== 32
    #&& pexpectedIsValid expTag expPtr

-- | @redeemer_item_proof_v1.initial_control_v1@.
pinitialControlV1 ::
  Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PData)
pinitialControlV1 = phoistAcyclic $ plam $ \mode itemIdx itemCnt totLen comm expTag expPtr ->
  pguard (pinitialParamsValid mode itemIdx itemCnt totLen comm expTag expPtr) $
    pconstrOf
      0
      [ pconstant (I version)
      , pI mode
      , pconstant (I stageHeader)
      , pI itemIdx
      , pI itemCnt
      , pI totLen
      , pB comm
      , pI expTag
      , pI expPtr
      , pconstant (I (-1))
      , pconstant (I (-1))
      , pconstant (I 0)
      , pconstant (I 0)
      , pconstant (I (-1))
      , pconstant (I (-1))
      , pconstant (Constr 1 [])
      ]

-- | @redeemer_item_proof_v1.initial_control_hash@.
pinitialControlHash ::
  Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PByteString)
pinitialControlHash = phoistAcyclic $ plam $ \mode itemIdx itemCnt totLen comm expTag expPtr ->
  pguard (pinitialParamsValid mode itemIdx itemCnt totLen comm expTag expPtr) $
    pblake2b_256
      # ( pconstant (controlDomain <> "\x90\x01")
            <> (pserialiseData # pI mode)
            <> pconstant "\x00"
            <> (pserialiseData # pI itemIdx)
            <> (pserialiseData # pI itemCnt)
            <> (pserialiseData # pI totLen)
            <> pconstant "\x58\x20"
            <> comm
            <> (pserialiseData # pI expTag)
            <> (pserialiseData # pI expPtr)
            <> pconstant "\x20\x20\x00\x00\x20\x20\xd8\x7a\x80"
        )

-- | Canonical 15-field CBOR prefix of an already-validated control (where @item_commitment@ is 32 bytes).
pencodeControlPrefixUnchecked :: ByteString -> ControlFields s -> Term s PByteString
pencodeControlPrefixUnchecked lead c =
  pconstant lead
    <> (pserialiseData # c.cfVer)
    <> (pserialiseData # c.cfMode)
    <> (pserialiseData # c.cfStage)
    <> (pserialiseData # c.cfItemIdx)
    <> (pserialiseData # c.cfItemCnt)
    <> (pserialiseData # c.cfTotLen)
    <> pconstant "\x58\x20"
    <> (pasByteStr # c.cfComm)
    <> (pserialiseData # c.cfExpTag)
    <> (pserialiseData # c.cfExpPtr)
    <> (pserialiseData # c.cfPurpTag)
    <> (pserialiseData # c.cfPtrIdx)
    <> (pserialiseData # c.cfDataOff)
    <> (pserialiseData # c.cfDataLen)
    <> (pserialiseData # c.cfExMem)
    <> (pserialiseData # c.cfExSteps)

-- | Encodes @Option<DataTraverseControlV1>@ after outer validation.
pencodeOptTraversal :: Term s PData -> Term s PByteString
pencodeOptTraversal travOptD =
  pconstr travOptD $ \tTag tFields ->
    pif
      (tTag #== 1)
      (pconstant "\xd8\x7a\x80")
      ( pconstant "\xd8\x79\x9f"
          <> (Traverse.pencodeControl # Traverse.pfromTraverseData (pat 0 tFields))
          <> pconstant "\xff"
      )

-- | @redeemer_item_proof_v1.encode_control_v1@.
pencodeControlV1 :: Term s (PData :--> PByteString)
pencodeControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pguard (pcontrolIsWellFormed # ctrlD) $
    withControl ctrlD $ \c ->
      pencodeControlPrefixUnchecked "\x90" c <> pencodeOptTraversal c.cfTrav

-- | @redeemer_item_proof_v1.hash_outer_with_checked_optional_traversal@.
phashOuterWithCheckedOptionalTraversal :: Term s (PData :--> PByteString :--> PByteString)
phashOuterWithCheckedOptionalTraversal = phoistAcyclic $ plam $ \ctrlD optTravCbor ->
  withControl ctrlD $ \c ->
    pguard (pouterWfFields c) $
      pblake2b_256 # (pencodeControlPrefixUnchecked (controlDomain <> "\x90") c <> optTravCbor)

-- | @redeemer_item_proof_v1.stage_data_outer_control_prefix_v1@.
pstageDataOuterControlPrefixV1 :: Term s (PData :--> PByteString)
pstageDataOuterControlPrefixV1 = phoistAcyclic $ plam $ \ctrlD ->
  withControl ctrlD $ \c ->
    pguard (pstageDataOuterWfFields c) $
      pencodeControlPrefixUnchecked "\x90" c

-- | @redeemer_item_proof_v1.stage_data_some_traversal_hash_prefix_v1@.
pstageDataSomeTraversalHashPrefixV1 :: Term s (PData :--> PByteString)
pstageDataSomeTraversalHashPrefixV1 = phoistAcyclic $ plam $ \ctrlD ->
  withControl ctrlD $ \c ->
    pguard (pstageDataOuterWfFields c) $
      pencodeControlPrefixUnchecked (controlDomain <> "\x90") c <> pconstant "\xd8\x79\x9f"

-- | @redeemer_item_proof_v1.hash_stage_data_from_authenticated_prefix_v1@.
phashStageDataFromAuthenticatedPrefixV1 :: Term s (PByteString :--> PByteString :--> PByteString)
phashStageDataFromAuthenticatedPrefixV1 = phoistAcyclic $ plam $ \prefix checkedTravCbor ->
  pblake2b_256 # (prefix <> checkedTravCbor <> pconstant "\xff")

-- | @redeemer_item_proof_v1.hash_stage_data_outer_with_checked_traversal_v1@.
phashStageDataOuterWithCheckedTraversalV1 :: Term s (PData :--> PByteString :--> PByteString)
phashStageDataOuterWithCheckedTraversalV1 = phoistAcyclic $ plam $ \ctrlD checkedTravCbor ->
  phashStageDataFromAuthenticatedPrefixV1 # (pstageDataSomeTraversalHashPrefixV1 # ctrlD) # checkedTravCbor

-- | Direct canonical CBOR decoder for a non-negative integer (including >=9B bignums @0xc2@).
pdecodeCanonNat :: Term s (PByteString :--> PInteger :--> PPair PInteger PInteger)
pdecodeCanonNat = phoistAcyclic $ plam $ \bytes off ->
  plet (pbyteAt bytes off) $ \b ->
    pif
      (b #< 24)
      (pcon (PPair (off + 1) b))
      ( pif
          (b #== 0xc2)
          ( pmatch (pheadAtMajor 2 bytes (off + 1)) $ \case
              PCborHeadV1 payloadOff len ->
                pguard (9 #<= len #&& payloadOff + len #<= plengthBS # bytes) $
                  plet (psliceBS # payloadOff # len # bytes) $ \magBytes ->
                    pguard (pbyteAt magBytes 0 #/= 0) $
                      pcon (PPair (payloadOff + len) (pbyteStringToInteger # pmostSignificantFirst # magBytes))
              PNoCborHeadV1 -> perror
          )
          ( pmatch (pheadAtMajor 0 bytes off) $ \case
              PCborHeadV1 nextOff val -> pcon (PPair nextOff val)
              PNoCborHeadV1 -> perror
          )
      )

-- | Direct canonical CBOR decoder for an integer in @{-1} U [0, ..)@.
pdecodeCanonNeg1OrNat :: Term s (PByteString :--> PInteger :--> PPair PInteger PInteger)
pdecodeCanonNeg1OrNat = phoistAcyclic $ plam $ \bytes off ->
  pif (pbyteAt bytes off #== 0x20) (pcon (PPair (off + 1) (-1))) (pdecodeCanonNat # bytes # off)

withPair :: Term s (PPair a b) -> (Term s a -> Term s b -> Term s r) -> Term s r
withPair p k = pmatch p $ \(PPair x y) -> k x y

-- | @redeemer_item_proof_v1.decode_control_v1@.
pdecodeControlV1 :: Term s (PByteString :--> PData)
pdecodeControlV1 = phoistAcyclic $ plam $ \bytes ->
  plet (plengthBS # bytes) $ \totalBytes ->
    pguard (pbytesAre bytes 0 "\x90\x01") $
      plet (pbyteAt bytes 2) $ \mode ->
        plet (pbyteAt bytes 3) $ \stage ->
          withPair (pdecodeCanonNat # bytes # 4) $ \o4 itemIdx ->
            withPair (pdecodeCanonNat # bytes # o4) $ \o5 itemCnt ->
              withPair (pdecodeCanonNat # bytes # o5) $ \o6 totLen ->
                pguard (o6 + 34 #<= totalBytes #&& pbytesAre bytes o6 "\x58\x20") $
                  plet (psliceBS # (o6 + 2) # 32 # bytes) $ \comm ->
                    withPair (pdecodeCanonNeg1OrNat # bytes # (o6 + 34)) $ \o8 expTag ->
                      withPair (pdecodeCanonNeg1OrNat # bytes # o8) $ \o9 expPtr ->
                        withPair (pdecodeCanonNeg1OrNat # bytes # o9) $ \o10 purpTag ->
                          withPair (pdecodeCanonNeg1OrNat # bytes # o10) $ \o11 ptrIdx ->
                            withPair (pdecodeCanonNat # bytes # o11) $ \o12 dataOff ->
                              withPair (pdecodeCanonNat # bytes # o12) $ \o13 dataLen ->
                                withPair (pdecodeCanonNeg1OrNat # bytes # o13) $ \o14 exMem ->
                                  withPair (pdecodeCanonNeg1OrNat # bytes # o14) $ \o15 exSteps ->
                                    plet (totalBytes - o15) $ \remLen ->
                                      plet
                                        ( pif
                                            (remLen #== 3 #&& pbytesAre bytes o15 "\xd8\x7a\x80")
                                            (pconstant (Constr 1 []))
                                            ( pguard (4 #<= remLen #&& pbytesAre bytes o15 "\xd8\x79\x9f" #&& pbyteAt bytes (totalBytes - 1) #== 0xff) $
                                                pconstrOf
                                                  0
                                                  [ Traverse.ptoTraverseData
                                                      (Traverse.pdecodeControl # (psliceBS # (o15 + 3) # (remLen - 4) # bytes))
                                                  ]
                                            )
                                        )
                                        $ \travOptD ->
                                          plet
                                            ( pconstrOf
                                                0
                                                [ pconstant (I version)
                                                , pI mode
                                                , pI stage
                                                , pI itemIdx
                                                , pI itemCnt
                                                , pI totLen
                                                , pB comm
                                                , pI expTag
                                                , pI expPtr
                                                , pI purpTag
                                                , pI ptrIdx
                                                , pI dataOff
                                                , pI dataLen
                                                , pI exMem
                                                , pI exSteps
                                                , travOptD
                                                ]
                                            )
                                            $ \ctrlD ->
                                              pguard (pouterFieldsAreWellFormed # ctrlD) ctrlD

-- | @redeemer_item_proof_v1.hash_control_v1@.
phashControlV1 :: Term s (PData :--> PByteString)
phashControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pguard (pcontrolIsWellFormed # ctrlD) $
    withControl ctrlD $ \c ->
      pblake2b_256 # (pencodeControlPrefixUnchecked (controlDomain <> "\x90") c <> pencodeOptTraversal c.cfTrav)

-- | @redeemer_item_proof_v1.descriptor_v1@.
pdescriptorV1 :: Term s (PData :--> PMaybe PData)
pdescriptorV1 = phoistAcyclic $ plam $ \ctrlD ->
  pif
    (pcontrolIsWellFormed # ctrlD)
    ( withControl ctrlD $ \c ->
        pif
          (pconstant stageData #<= pasInt # c.cfStage)
          ( pcon
              ( PJust
                  ( pconstrOf
                      0
                      [ c.cfItemIdx
                      , c.cfItemCnt
                      , c.cfTotLen
                      , c.cfComm
                      , c.cfPurpTag
                      , c.cfPtrIdx
                      , c.cfDataOff
                      , c.cfDataLen
                      , c.cfExMem
                      , c.cfExSteps
                      ]
                  )
              )
          )
          (pcon PNothing)
    )
    (pcon PNothing)

-- | @redeemer_item_proof_v1.finalize_v1@.
pfinalizeV1 :: Term s (PData :--> PMaybe PData)
pfinalizeV1 = phoistAcyclic $ plam $ \ctrlD ->
  pif
    (pcontrolIsWellFormed # ctrlD)
    ( withControl ctrlD $ \c ->
        pif
          (pasInt # c.cfMode #== pconstant modeData #&& pasInt # c.cfStage #== pconstant stageTerminal)
          ( pconstr c.cfTrav $ \tTag tFields ->
              pif (tTag #== 1) (pcon PNothing) (Traverse.pfinalize # Traverse.pfromTraverseData (pat 0 tFields))
          )
          (pcon PNothing)
    )
    (pcon PNothing)

-- | @redeemer_item_proof_v1.prevalidated_next_source_span@.
pprevalidatedNextSourceSpan :: Term s (PData :--> PMaybe PData)
pprevalidatedNextSourceSpan = phoistAcyclic $ plam $ \ctrlD ->
  withControl ctrlD $ \c ->
    plet (pasInt # c.cfStage) $ \stage ->
      pif
        (stage #== pconstant stageHeader)
        ( plet (pasInt # c.cfTotLen) $ \totLen ->
            pcon (PJust (pconstrOf 0 [pconstant (I 0), pI (pif (totLen #< pconstant maxHeaderSpan) totLen (pconstant maxHeaderSpan))]))
        )
        ( pif
            (stage #== pconstant stageTail)
            ( plet (pasInt # c.cfDataOff + pasInt # c.cfDataLen) $ \tailStart ->
                pcon (PJust (pconstrOf 0 [pI tailStart, pI (pasInt # c.cfTotLen - tailStart)]))
            )
            ( pif
                (stage #== pconstant stageData)
                ( pconstr c.cfTrav $ \tTag tFields ->
                    pif (tTag #== 1) (pcon PNothing) (Traverse.pprevalidatedNextSourceSpan # Traverse.pfromTraverseData (pat 0 tFields))
                )
                (pcon PNothing)
            )
        )

-- | @redeemer_item_proof_v1.next_source_span_v1@.
pnextSourceSpanV1 :: Term s (PData :--> PMaybe PData)
pnextSourceSpanV1 = phoistAcyclic $ plam $ \ctrlD ->
  pif (pcontrolIsWellFormed # ctrlD) (pprevalidatedNextSourceSpan # ctrlD) (pcon PNothing)

-- | @chunk_proof_matches(control, proof, chunk_index)@.
pchunkProofMatches ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PBool
pchunkProofMatches itemIdx totLen itemComm proofD chunkIdx =
  pats [1, 2, 3, 4] (pconstrFields proofD) $ \case
    [pfFieldD, pfItemD, pfTotD, pfChunkD] ->
      pasInt # pfFieldD #== pconstant redeemerFieldIndex
        #&& pasInt # pfItemD #== itemIdx
        #&& pasInt # pfTotD #== totLen
        #&& pasInt # pfChunkD #== chunkIdx
        #&& BoundedItem.pverifyChunk # itemComm # proofD
    _ -> perror

-- | @authenticated_span@ on unpacked control fields + span integers.
pauthenticatedSpan ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s (PMaybe PByteString)
pauthenticatedSpan itemIdx totLen itemComm absStart spanLen firstProofD nextProofOptD =
  pif
    (spanLen #<= 0 #|| absStart #< 0 #|| totLen #< absStart + spanLen)
    (pcon PNothing)
    ( plet (pdiv # absStart # pconstant BoundedItem.chunkBytes) $ \firstIdx ->
        plet (pdiv # (absStart + spanLen - 1) # pconstant BoundedItem.chunkBytes) $ \lastIdx ->
          plet (absStart - firstIdx * pconstant BoundedItem.chunkBytes) $ \localStart ->
            pif
              (pchunkProofMatches itemIdx totLen itemComm firstProofD firstIdx)
              ( plet (pasByteStr # pat 5 (pconstrFields firstProofD)) $ \firstChunk ->
                  pif
                    (lastIdx #== firstIdx)
                    ( pif
                        (pisNone nextProofOptD)
                        (pcon (PJust (psliceBS # localStart # spanLen # firstChunk)))
                        (pcon PNothing)
                    )
                    ( pconstr nextProofOptD $ \nTag nFields ->
                        pif
                          (nTag #== 0)
                          ( plet (pat 0 nFields) $ \nextProofD ->
                              pif
                                (pchunkProofMatches itemIdx totLen itemComm nextProofD lastIdx)
                                ( plet (pasByteStr # pat 5 (pconstrFields nextProofD)) $ \nextChunk ->
                                    pcon (PJust (psliceBS # localStart # spanLen # (firstChunk <> nextChunk)))
                                )
                                (pcon PNothing)
                          )
                          (pcon PNothing)
                    )
              )
              (pcon PNothing)
    )

-- | @redeemer_item_proof_v1.authenticate_source_window@.
-- Returns @Data@ encoding @Option<Option<ByteArray>>@.
pauthenticateSourceWindow :: Term s (PData :--> PData :--> PData :--> PData)
pauthenticateSourceWindow = phoistAcyclic $ plam $ \ctrlD spanOptD witnessD ->
  pats [3, 5, 6] (pconstrFields ctrlD) $ \case
    [itemIdxD, totLenD, itemCommD] ->
      pats [1, 2] (pconstrFields witnessD) $ \case
        [chunkProofOptD, nextChunkProofOptD] ->
          pconstr spanOptD $ \sTag sFields ->
            pif
              (sTag #== 1)
              ( pif
                  (pisNone chunkProofOptD #&& pisNone nextChunkProofOptD)
                  (pconstant (Constr 0 [Constr 1 []]))
                  (pconstant (Constr 1 []))
              )
              ( pfieldsN 2 (pconstrFields (pat 0 sFields)) $ \case
                  [absStartD, spanLenD] -> \_ ->
                    plet (pasInt # absStartD) $ \absStart ->
                      plet (pasInt # spanLenD) $ \spanLen ->
                        plet (pasInt # totLenD) $ \totLen ->
                          pconstr chunkProofOptD $ \cTag cFields ->
                            pif
                              (cTag #== 1)
                              ( pif
                                  (spanLen #== 0 #&& 0 #<= absStart #&& absStart #<= totLen #&& pisNone nextChunkProofOptD)
                                  (pconstant (Constr 0 [Constr 0 [B ""]]))
                                  (pconstant (Constr 1 []))
                              )
                              ( pmatch
                                  ( pauthenticatedSpan
                                      (pasInt # itemIdxD)
                                      totLen
                                      (pasByteStr # itemCommD)
                                      absStart
                                      spanLen
                                      (pat 0 cFields)
                                      nextChunkProofOptD
                                  )
                                  $ \case
                                    PNothing -> pconstant (Constr 1 [])
                                    PJust bs -> pconstrOf 0 [pconstrOf 0 [pB bs]]
                              )
                  _ -> \_ -> perror
              )
        _ -> perror
    _ -> perror

-- | Shared header parser parameterized by the validator predicate on the next control.
popenHeaderWith ::
  (Term s PData -> Term s PBool) ->
  Term s PData ->
  Term s PByteString ->
  Term s PData
popenHeaderWith validate ctrlD sourceBytes =
  let invalid = pconstant (Constr 1 [])
   in pmatch (pheadAtMajor 4 sourceBytes 0) $ \case
        PNoCborHeadV1 -> invalid
        PCborHeadV1 o1 outerVal ->
          pif (outerVal #/= 4) invalid $
            pmatch (pheadAtMajor 0 sourceBytes o1) $ \case
              PNoCborHeadV1 -> invalid
              PCborHeadV1 o2 purpVal ->
                pmatch (pheadAtMajor 0 sourceBytes o2) $ \case
                  PNoCborHeadV1 -> invalid
                  PCborHeadV1 o3 ptrVal ->
                    pmatch (pheadAtMajor 2 sourceBytes o3) $ \case
                      PNoCborHeadV1 -> invalid
                      PCborHeadV1 dataOff dataLen ->
                        withControl ctrlD $ \c ->
                          plet
                            ( pconstrOf
                                0
                                [ c.cfVer
                                , c.cfMode
                                , pconstant (I stageTail)
                                , c.cfItemIdx
                                , c.cfItemCnt
                                , c.cfTotLen
                                , c.cfComm
                                , c.cfExpTag
                                , c.cfExpPtr
                                , pI purpVal
                                , pI ptrVal
                                , pI dataOff
                                , pI dataLen
                                , c.cfExMem
                                , c.cfExSteps
                                , c.cfTrav
                                ]
                            )
                            $ \nextCtrl ->
                              pif (validate nextCtrl) (pconstrOf 0 [nextCtrl]) invalid

-- | @redeemer_item_proof_v1.prevalidated_open_header@.
pprevalidatedOpenHeader :: Term s (PData :--> PByteString :--> PData)
pprevalidatedOpenHeader = phoistAcyclic $ plam $ \ctrlD sourceBytes ->
  popenHeaderWith (pcontrolIsWellFormed #) ctrlD sourceBytes

-- | Shared tail parser taking the successor builder @(memory, steps) -> StepResult@.
popenTailWith ::
  Term s PByteString ->
  (Term s PInteger -> Term s PInteger -> Term s PData) ->
  Term s PData
popenTailWith sourceBytes onPair =
  let invalid = pconstant (Constr 1 [])
   in pmatch (pheadAtMajor 4 sourceBytes 0) $ \case
        PNoCborHeadV1 -> invalid
        PCborHeadV1 o1 outerVal ->
          pif (outerVal #/= 2) invalid $
            pmatch (pheadAtMajor 0 sourceBytes o1) $ \case
              PNoCborHeadV1 -> invalid
              PCborHeadV1 o2 memVal ->
                pmatch (pheadAtMajor 0 sourceBytes o2) $ \case
                  PNoCborHeadV1 -> invalid
                  PCborHeadV1 o3 stepsVal ->
                    pif (o3 #/= plengthBS # sourceBytes) invalid (onPair memVal stepsVal)

-- | @redeemer_item_proof_v1.prevalidated_open_tail@.
pprevalidatedOpenTail :: Term s (PData :--> PByteString :--> PData)
pprevalidatedOpenTail = phoistAcyclic $ plam $ \ctrlD sourceBytes ->
  popenTailWith sourceBytes $ \memVal stepsVal ->
    withControl ctrlD $ \c ->
      plet (pasInt # c.cfMode #== pconstant modeData) $ \isData ->
        plet
          ( pconstrOf
              0
              [ c.cfVer
              , c.cfMode
              , pif isData (pconstant (I stageData)) (pconstant (I stageTerminal))
              , c.cfItemIdx
              , c.cfItemCnt
              , c.cfTotLen
              , c.cfComm
              , c.cfExpTag
              , c.cfExpPtr
              , c.cfPurpTag
              , c.cfPtrIdx
              , c.cfDataOff
              , c.cfDataLen
              , pI memVal
              , pI stepsVal
              , pif
                  isData
                  (pconstrOf 0 [Traverse.ptoTraverseData (Traverse.pinitialControl # (pasInt # c.cfDataOff) # (pasInt # c.cfDataLen))])
                  (pconstant (Constr 1 []))
              ]
          )
          $ \nextCtrl ->
            pif (pcontrolIsWellFormed # nextCtrl) (pconstrOf 0 [nextCtrl]) (pconstant (Constr 1 []))

-- | @redeemer_item_proof_v1.step_v1@.
pstepV1 :: Term s (PData :--> PData :--> PMaybe PData)
pstepV1 = phoistAcyclic $ plam $ \ctrlD witnessD ->
  pif
    (pcontrolIsWellFormed # ctrlD)
    ( plet
        ( pmatch (pprevalidatedNextSourceSpan # ctrlD) $ \case
            PNothing -> pconstant (Constr 1 [])
            PJust spD -> pconstrOf 0 [spD]
        )
        $ \spanOptD ->
          pconstr (pauthenticateSourceWindow # ctrlD # spanOptD # witnessD) $ \aTag aFields ->
            pif
              (aTag #== 1)
              (pcon PNothing)
              ( plet (pat 0 aFields) $ \srcBytesOptD ->
                  plet (pat 0 (pconstrFields witnessD)) $ \actionD ->
                    withControl ctrlD $ \c ->
                      plet (pasInt # c.cfStage) $ \stage ->
                        pconstr actionD $ \actTag actFields ->
                          pif
                            (stage #== pconstant stageHeader)
                            ( pif
                                (actTag #== 0)
                                ( pconstr srcBytesOptD $ \sbTag sbFields ->
                                    pguard (sbTag #== 0) $
                                      pcon (PJust (pprevalidatedOpenHeader # ctrlD # (pasByteStr # pat 0 sbFields)))
                                )
                                (pcon PNothing)
                            )
                            ( pif
                                (stage #== pconstant stageTail)
                                ( pif
                                    (actTag #== 1)
                                    ( pconstr srcBytesOptD $ \sbTag sbFields ->
                                        pguard (sbTag #== 0) $
                                          pcon (PJust (pprevalidatedOpenTail # ctrlD # (pasByteStr # pat 0 sbFields)))
                                    )
                                    (pcon PNothing)
                                )
                                ( pif
                                    (stage #== pconstant stageData)
                                    ( pconstr c.cfTrav $ \trTag trFields ->
                                        pguard (trTag #== 0) $
                                          plet (pat 0 trFields) $ \travD ->
                                            plet (Traverse.pfromTraverseData travD) $ \trav ->
                                              pif
                                                (pasInt # pat 1 (pconstrFields travD) #== pconstant Traverse.stageTerminal)
                                                ( pif
                                                    (actTag #== 3 #&& pisNone srcBytesOptD)
                                                    ( plet
                                                        ( pconstrOf
                                                            0
                                                            [ c.cfVer
                                                            , c.cfMode
                                                            , pconstant (I stageTerminal)
                                                            , c.cfItemIdx
                                                            , c.cfItemCnt
                                                            , c.cfTotLen
                                                            , c.cfComm
                                                            , c.cfExpTag
                                                            , c.cfExpPtr
                                                            , c.cfPurpTag
                                                            , c.cfPtrIdx
                                                            , c.cfDataOff
                                                            , c.cfDataLen
                                                            , c.cfExMem
                                                            , c.cfExSteps
                                                            , c.cfTrav
                                                            ]
                                                        )
                                                        $ \nextCtrl ->
                                                          pif (pcontrolIsWellFormed # nextCtrl) (pcon (PJust (pconstrOf 0 [nextCtrl]))) (pcon PNothing)
                                                    )
                                                    (pcon PNothing)
                                                )
                                                ( pif
                                                    (actTag #== 2)
                                                    ( plet (pat 0 actFields) $ \travActD ->
                                                        pmatch (Traverse.pstep # trav # srcBytesOptD # travActD) $ \case
                                                          PNothing ->
                                                            pif
                                                              (Traverse.punreadable # trav # srcBytesOptD # travActD)
                                                              (pcon (PJust (pconstant (Constr 1 []))))
                                                              (pcon PNothing)
                                                          PJust nextTrav ->
                                                            plet
                                                              ( pconstrOf
                                                                  0
                                                                  [ c.cfVer
                                                                  , c.cfMode
                                                                  , c.cfStage
                                                                  , c.cfItemIdx
                                                                  , c.cfItemCnt
                                                                  , c.cfTotLen
                                                                  , c.cfComm
                                                                  , c.cfExpTag
                                                                  , c.cfExpPtr
                                                                  , c.cfPurpTag
                                                                  , c.cfPtrIdx
                                                                  , c.cfDataOff
                                                                  , c.cfDataLen
                                                                  , c.cfExMem
                                                                  , c.cfExSteps
                                                                  , pconstrOf 0 [Traverse.ptoTraverseData nextTrav]
                                                                  ]
                                                              )
                                                              $ \nextCtrl ->
                                                                pif (pcontrolIsWellFormed # nextCtrl) (pcon (PJust (pconstrOf 0 [nextCtrl]))) (pcon PNothing)
                                                    )
                                                    (pcon PNothing)
                                                )
                                    )
                                    (pcon PNothing)
                                )
                            )
              )
    )
    (pcon PNothing)

-- Descriptor-mode fast path (zero Traverse linkage) ---------------------------

-- | @redeemer_item_proof_v1.descriptor_control_is_well_formed_v1@.
pdescriptorControlIsWellFormedV1 :: Term s (PData :--> PBool)
pdescriptorControlIsWellFormedV1 = phoistAcyclic $ plam $ \ctrlD ->
  withControl ctrlD $ \c ->
    plet (pasInt # c.cfStage) $ \stage ->
      pasInt # c.cfMode #== pconstant modeDescriptor
        #&& pisNone c.cfTrav
        #&& (stage #== pconstant stageHeader #|| stage #== pconstant stageTail #|| stage #== pconstant stageTerminal)
        #&& pouterWfFields c

-- | @redeemer_item_proof_v1.hash_descriptor_control_v1@.
phashDescriptorControlV1 :: Term s (PData :--> PByteString)
phashDescriptorControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pguard (pdescriptorControlIsWellFormedV1 # ctrlD) $
    withControl ctrlD $ \c ->
      pblake2b_256 # (pencodeControlPrefixUnchecked (controlDomain <> "\x90") c <> pconstant "\xd8\x7a\x80")

-- | @redeemer_item_proof_v1.descriptor_step_v1@.
pdescriptorStepV1 :: Term s (PData :--> PBool :--> PData :--> PData :--> PMaybe PData)
pdescriptorStepV1 = phoistAcyclic $ plam $ \ctrlD openTail chunkProofD nextChunkProofOptD ->
  withControl ctrlD $ \c ->
    plet (pif openTail (pconstant stageTail) (pconstant stageHeader)) $ \expectedStage ->
      pif
        (pdescriptorControlIsWellFormedV1 # ctrlD #&& pasInt # c.cfStage #== expectedStage)
        ( plet (pasInt # c.cfTotLen) $ \totLen ->
            plet (pasInt # c.cfDataOff + pasInt # c.cfDataLen) $ \tailStart ->
              plet (pif openTail tailStart 0) $ \absStart ->
                plet
                  ( pif
                      openTail
                      (totLen - tailStart)
                      (pif (totLen #< pconstant maxHeaderSpan) totLen (pconstant maxHeaderSpan))
                  )
                  $ \spanLen ->
                    pmatch
                      ( pauthenticatedSpan
                          (pasInt # c.cfItemIdx)
                          totLen
                          (pasByteStr # c.cfComm)
                          absStart
                          spanLen
                          chunkProofD
                          nextChunkProofOptD
                      )
                      $ \case
                        PNothing -> pcon PNothing
                        PJust bytes ->
                          pcon $
                            PJust $
                              pif
                                openTail
                                ( popenTailWith bytes $ \memVal stepsVal ->
                                    plet
                                      ( pconstrOf
                                          0
                                          [ c.cfVer
                                          , c.cfMode
                                          , pconstant (I stageTerminal)
                                          , c.cfItemIdx
                                          , c.cfItemCnt
                                          , c.cfTotLen
                                          , c.cfComm
                                          , c.cfExpTag
                                          , c.cfExpPtr
                                          , c.cfPurpTag
                                          , c.cfPtrIdx
                                          , c.cfDataOff
                                          , c.cfDataLen
                                          , pI memVal
                                          , pI stepsVal
                                          , pconstant (Constr 1 [])
                                          ]
                                      )
                                      $ \nextCtrl ->
                                        pif (pdescriptorControlIsWellFormedV1 # nextCtrl) (pconstrOf 0 [nextCtrl]) (pconstant (Constr 1 []))
                                )
                                (popenHeaderWith (pdescriptorControlIsWellFormedV1 #) ctrlD bytes)
        )
        (pcon PNothing)

-- Descriptor wrapper (script-sources-descriptor.ak) ---------------------------

-- | @script_sources_descriptor.full_control@.
pdescriptorFullControl :: Term s (PData :--> PData)
pdescriptorFullControl = phoistAcyclic $ plam $ \descCtrlD ->
  pfieldsN 15 (pconstrFields descCtrlD) $ \case
    [v, m, st, ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es] -> \_ ->
      pconstrOf 0 [v, m, st, ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es, pconstant (Constr 1 [])]
    _ -> \_ -> perror

-- | @script_sources_descriptor.auxiliary@.
pdescriptorAuxiliary :: Term s (PData :--> PData)
pdescriptorAuxiliary = phoistAcyclic $ plam $ \claimD ->
  pfieldsN 5 (pconstrFields claimD) $ \case
    [ctrlD, openTailD, chunkProofD, nextChunkOptD, _] -> \_ ->
      let actD =
            pconstr openTailD $ \bTag _ ->
              pcaseInt bTag [pconstant (Constr 0 []), pconstant (Constr 1 [])]
       in pconstrOf
            18
            [ pconstant (Constr 1 [])
            , pdescriptorFullControl # ctrlD
            , pconstrOf 0 [actD, pconstrOf 0 [chunkProofD], nextChunkOptD]
            ]
    _ -> \_ -> perror

-- | @script_sources_descriptor.narrow_control@.
pdescriptorNarrowControl :: Term s (PData :--> PData)
pdescriptorNarrowControl = phoistAcyclic $ plam $ \fullCtrlD ->
  pfieldsN 16 (pconstrFields fullCtrlD) $ \case
    [v, m, st, ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es, tr] -> \rest ->
      pnoMore rest $
        pguard (pisNone tr) $
          pconstrOf 0 [v, m, st, ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es]
    _ -> \_ -> perror
