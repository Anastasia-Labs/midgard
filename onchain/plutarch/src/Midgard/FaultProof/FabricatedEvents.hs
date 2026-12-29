{- | Port of the @fabricated_deposit@ (P056) and @fabricated_withdrawal@ (P057)
fault-proof families (@step_01@–@step_04@, 8 validators total):

* @onchain/aiken/validators/fraud-proofs/fabricated-deposit/step-0{1,2,3,4}.ak@
* @onchain/aiken/validators/fraud-proofs/fabricated-withdrawal/step-0{1,2,3,4}.ak@

Both families share the same 4-step pipeline and differ only by catalogue
category id (@0x0000000b@ vs @0x0000000c@), header counted-root slot and domain
(@deposits_root@/@DepositsRootDomain@ vs @withdrawals_root@/@WithdrawalsRootDomain@),
hub oracle event policy/address fields, @order_facts.Kind@, and the content
commitment (@DepositInfo@ vs @WithdrawalContentV1 { body, signature }@,
excluding operator-owned @WithdrawalInfo.validity@ per decision 0007).
-}
module Midgard.FaultProof.FabricatedEvents (
  fabricatedDepositCategoryId,
  fabricatedWithdrawalCategoryId,
  maxEventLeafBytes,
  fabricatedDepositStep01,
  fabricatedDepositStep02,
  fabricatedDepositStep03,
  fabricatedDepositStep04,
  fabricatedWithdrawalStep01,
  fabricatedWithdrawalStep02,
  fabricatedWithdrawalStep03,
  fabricatedWithdrawalStep04,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Env (Env (..))
import Midgard.FaultProof.Common (prequireCompletedFraudWitness)
import Midgard.FaultProof.Inclusion (pverifyMembershipByHashCarried)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep, indexedStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Cbor.Deserialise (pdeserialise)
import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, poutput, poutRefEq, txOutputs, txRedeemers, txReferenceInputs, txValidRange)
import Midgard.Lib.Data (
  pat,
  pats,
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
 )
import Midgard.Lib.EventHistory (
  pauthenticatedAbsence,
  pcapturePermitted,
  pcaptureRefs,
  peligible,
  poutRefToNonce,
 )
import Midgard.Lib.Hub (phubFields, phubStateQueue)
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.NativeTx.FieldAccess (prawCarriageBytes)
import Midgard.Lib.TransitionTrace (
  depositsRootDomain,
  pcommitCountedRootHashOf,
  pverifyRootMembershipWithBytesOf,
  withdrawalsRootDomain,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (..))

-- Category ids ----------------------------------------------------------------

fabricatedDepositCategoryId, fabricatedWithdrawalCategoryId :: ByteString
fabricatedDepositCategoryId = BS.pack [0, 0, 0, 0x0b]
fabricatedWithdrawalCategoryId = BS.pack [0, 0, 0, 0x0c]

-- | Hard L1 impossibility upper bound in bytes on any authentic @DepositInfo@
-- or @WithdrawalInfo@ leaf (Cardano L1 @maxTxSize = 16,384 B@; any authentic
-- event is created inside an L1 transaction, so no deployment's valid
-- @max_payload_bytes@ can exceed this). Any committed leaf exceeding this bound
-- is provably fabricated and maps to the empty sentinel @""@ hash without CBOR
-- deserialisation.
maxEventLeafBytes :: Integer
maxEventLeafBytes = 16_384

-- Internal helpers ------------------------------------------------------------

pbData :: Term s (PByteString :--> PData)
pbData = punsafeBuiltin PLC.BData

pchooseDataB :: Term s (PData :--> a :--> a :--> a :--> a :--> a :--> a)
pchooseDataB = pforce (punsafeBuiltin PLC.ChooseData)

pisDataConstr :: Term s PData -> Term s PBool
pisDataConstr d =
  pchooseDataB # d # pconstant True # pconstant False # pconstant False # pconstant False # pconstant False

pisDataBytes :: Term s PData -> Term s PBool
pisDataBytes d =
  pchooseDataB # d # pconstant False # pconstant False # pconstant False # pconstant False # pconstant True

pconcatRawChunks :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PByteString)
pconcatRawChunks = phoistAcyclic $ plam $ \refs ->
  pfix $ \self -> plam $ \indices ->
    pnonEmpty indices $ \idxD more ->
      plet (prawCarriageBytes refs (pasInt # idxD)) $ \chunk ->
        pcaseList more chunk (\_ _ -> chunk <> self # more)

-- | Read raw leaf bytes or an inline-datum Plutus Data leaf from @ValueBytesCarriage@:
-- * @Constr 0 [B bytes]@: inline raw leaf bytes
-- * @Constr 1 [List chunkRefIndices]@: concatenated raw bytes from ref-input inline datums
-- * @Constr 2 [I refIdx]@: ref-input inline datum serialised via native @serialiseData@ (zero UPLC CBOR parse)
pwithValueCarriage ::
  EventFamily ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  (Term s PByteString -> Term s PByteString -> Term s PBool) ->
  Term s PBool
pwithValueCarriage fam refs valCarriageD k =
  plet (plam k) $ \onCarriage ->
    pconstr valCarriageD $ \vTag vFs ->
      plet (pat 0 vFs) $ \payload ->
        pif
          (vTag #== 2)
          ( pinput (pindexFrom0 (pasInt # payload) refs) $ \_ refOut ->
              poutput refOut $ \_ _ datumD _ ->
                plet (pinlineDatum datumD) $ \valData ->
                  plet (pserialiseData # valData) $ \valBytes ->
                    onCarriage # (pblake2b_256 # valBytes) # infoHashOfValue fam valData valBytes
          )
          ( plet (pcaseInt vTag [pasByteStr # payload, pconcatRawChunks # refs # (pasList # payload)]) $ \bs ->
              plet (pblake2b_256 # bs) $ \vh ->
                onCarriage # vh # infoHashOfValueBytes fam bs vh
          )

data EventFamily = EventFamily
  { categoryId :: ByteString
  , rootDomain :: Integer
  , headerRootField :: Integer
  , headerCountField :: Integer
  , hubPolicyField :: Integer
  , hubAddrField :: Integer
  , orderKindTag :: Integer
  , infoHashOfValue :: forall s. Term s PData -> Term s PByteString -> Term s PByteString
  , infoHashOfValueBytes :: forall s. Term s PByteString -> Term s PByteString -> Term s PByteString
  , infoHashOfEvent :: forall s. Term s PData -> Term s PByteString
  }

depositFamily :: EventFamily
depositFamily =
  EventFamily
    { categoryId = fabricatedDepositCategoryId
    , rootDomain = depositsRootDomain
    , headerRootField = 5
    , headerCountField = 11
    , hubPolicyField = 7
    , hubAddrField = 17
    , orderKindTag = 0
    , infoHashOfValue = \_ valueBytes -> pblake2b_256 # valueBytes
    , infoHashOfValueBytes = \valueBytes valHash ->
        pif (pconstant maxEventLeafBytes #< plengthBS # valueBytes) mempty valHash
    , infoHashOfEvent = \infoData -> pblake2b_256 # (pserialiseData # infoData)
    }

withdrawalFamily :: EventFamily
withdrawalFamily =
  EventFamily
    { categoryId = fabricatedWithdrawalCategoryId
    , rootDomain = withdrawalsRootDomain
    , headerRootField = 2
    , headerCountField = 8
    , hubPolicyField = 8
    , hubAddrField = 18
    , orderKindTag = 1
    , infoHashOfValue = \valueData _ -> pwithdrawalContentHashTotal # valueData
    , infoHashOfValueBytes = \valueBytes _ ->
        pif
          (pconstant maxEventLeafBytes #< plengthBS # valueBytes)
          mempty
          ( pmatch (pdeserialise # valueBytes) $ \case
              PNothing -> mempty
              PJust valueData ->
                pif (pserialiseData # valueData #== valueBytes) (pwithdrawalContentHashTotal # valueData) mempty
          )
    , infoHashOfEvent = pwithdrawalContentHash
    }

-- | Total canonical @WithdrawalValidity@ shape check:
-- @Constr vTag vFs@ with @0 <= vTag <= 7@; if @vTag == 2@ (@SpentWithdrawalUtxo@),
-- @vFs@ has exact 1 field @[B txId32]@ (@length == 32@), else @vFs@ is empty.
pisCanonicalWithdrawalValidity :: Term s PData -> Term s PBool
pisCanonicalWithdrawalValidity valD =
  pisDataConstr valD
    #&& pconstr
      valD
      ( \vTag vFs ->
          0 #<= vTag
            #&& vTag #<= 7
            #&& pif
              (vTag #== 2)
              ( pcaseList vFs (pconstant False) $ \txIdD rest ->
                  pisEmpty rest #&& pisDataBytes txIdD #&& plengthBS # (pasByteStr # txIdD) #== 32
              )
              (pisEmpty vFs)
      )

-- | Total canonical @WithdrawalInfo@ content hash for committed leaves:
-- requires exact @Constr 0 [body, sig, valD]@ with canonical @WithdrawalValidity@.
-- Returns empty @""@ sentinel on any malformed/non-canonical leaf so @step_03@
-- convicts unconditionally against any 32-byte authentic L1 hash.
pwithdrawalContentHashTotal :: Term s (PData :--> PByteString)
pwithdrawalContentHashTotal = phoistAcyclic $ plam $ \infoData ->
  pif
    (pisDataConstr infoData)
    ( pconstr infoData $ \tag fs ->
        pif
          (tag #== 0)
          ( pcaseList fs mempty $ \body r1 ->
              pcaseList r1 mempty $ \sig r2 ->
                pcaseList r2 mempty $ \valD r3 ->
                  pif
                    (pisEmpty r3 #&& pisCanonicalWithdrawalValidity valD)
                    (pblake2b_256 # (pserialiseData # pconstrOf 0 [body, sig]))
                    mempty
          )
          mempty
    )
    mempty

-- | @blake2b_256(serialiseData(WithdrawalContentV1 { body, signature }))@ for
-- authentic L1 events already validated by @order_facts@.
pwithdrawalContentHash :: Term s PData -> Term s PByteString
pwithdrawalContentHash infoData =
  pnonEmpty (pconstrFields infoData) $ \body afterBody ->
    pblake2b_256 # (pserialiseData # pconstrOf 0 [body, pat 0 afterBody])

-- | @length(name) == 32 && take(name, 4) == categoryId@.
pisCategoryName :: ByteString -> Term s PByteString -> Term s PBool
pisCategoryName catId name =
  plengthBS # name #== 32 #&& psliceBS # 0 # 4 # name #== pconstant catId

-- Parameterised steps ---------------------------------------------------------

-- | @fabricated_{deposit,withdrawal}/step_01.main.spend@
--
-- Supports two @Continue@ arms:
--
-- * Arm 0 (@Constr 0 [inputIdx, outputIdx, hubRefIdx, sqRefIdx, membership]@):
--   inline @RootMembershipProof@.
-- * Arm 1 (@Constr 1 [inputIdx, outputIdx, hubRefIdx, sqRefIdx, keyData, valCarriage, mpfCarriage]@):
--   carried leaf bytes (@InlineValueBytes(0) | RefChunkValueBytes(1)@) and
--   carried counted membership by value hash (@Constr 0 [B phasRoot32, InlineProof(0) | PublishedChunkProof(1)]@)
--   supporting oversized leaves (> 5,000 B) and 64-depth chunked MPF proofs.
fabricatedEventStep01 ::
  EventFamily ->
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedEventStep01 fam env =
  plam $ \step02HashData threadPolicyData hubOracleData ctx ->
    classicStep
      threadPolicyData
      [txReferenceInputs, txValidRange]
      ( \payload continue ->
          pconstr payload $ \arm args ->
            pfieldsN 4 args $ \case
              [inputIdxD, outputIdxD, hubRefIdxD, sqRefIdxD] -> \afterCommon ->
                continue (pasInt # inputIdxD) (pasInt # outputIdxD) $ \move ->
                  plet move.thread.name $ \name ->
                    pisCategoryName fam.categoryId name
                      #&& plet (pasList # move.field txReferenceInputs)
                        ( \refs ->
                            plet (phubStateQueue (pasByteStr # hubOracleData) refs (pasInt # hubRefIdxD)) $ \stateQueue ->
                              pinput (pindexFrom0 (pasInt # sqRefIdxD) refs) $ \_ sqOut ->
                                pnodeInfo stateQueue (pconstant "MBLC") 4 sqOut $ \_ _ sqTokenName sqPayload _ _ ->
                                  plet (pnodeKey 4 sqTokenName) $ \headerHash ->
                                    headerHash #== psliceBS # 4 # 28 # name
                                      #&& pnonEmpty (pconstrFields sqPayload)
                                        ( \headerData afterHeader ->
                                            plet (pat 0 afterHeader) $ \blockTimeD ->
                                              pats [fam.headerRootField, fam.headerCountField, 12, 13] (pconstrFields headerData) $ \case
                                                [rootD, countD, startTimeD, endTimeD] ->
                                                  pclosedBounds env.maxValidityRangeLength (move.field txValidRange) $ \lower upper ->
                                                    pcapturePermitted env # (pasInt # endTimeD) # (pasInt # blockTimeD) # lower # upper
                                                      #&& plet
                                                        ( plam $ \keyData infoHash ->
                                                            move.nextHash #== pasByteStr # step02HashData
                                                              #&& move.nextState
                                                                #== pconstrOf
                                                                  0
                                                                  [ pbData # stateQueue
                                                                  , pbData # headerHash
                                                                  , startTimeD
                                                                  , endTimeD
                                                                  , blockTimeD
                                                                  , keyData
                                                                  , pbData # infoHash
                                                                  ]
                                                        )
                                                        ( \finishWith ->
                                                            pcaseInt
                                                              arm
                                                              [ -- 0: Inline RootMembershipProof (5-field Args)
                                                                pnonEmpty afterCommon $ \membership _ ->
                                                                  pats [4, 5] (pconstrFields membership) $ \case
                                                                    [keyData, valueData] ->
                                                                      plet (pserialiseData # valueData) $ \valueBytes ->
                                                                        pverifyRootMembershipWithBytesOf fam.rootDomain
                                                                          # membership
                                                                          # (pasByteStr # rootD)
                                                                          # (pasInt # countD)
                                                                          # (pserialiseData # keyData)
                                                                          # valueBytes
                                                                          #&& finishWith # keyData # infoHashOfValue fam valueData valueBytes
                                                                    _ -> perror
                                                              , -- 1: Carried leaf bytes/Data + carried membership-by-hash
                                                                pfieldsN 3 afterCommon $ \case
                                                                  [keyData, valCarriageD, mpfCarriageD] -> \_ ->
                                                                    pwithValueCarriage fam refs valCarriageD $ \valHash infoHash ->
                                                                      plet (pasByteStr # rootD) $ \expectedRoot ->
                                                                        plet (pasInt # countD) $ \expectedCount ->
                                                                          pconstr mpfCarriageD $ \mTag mFs ->
                                                                            pguard (mTag #== 0) $
                                                                              pfieldsN 2 mFs $ \case
                                                                                [phasRootD, mpfByHashD] -> \_ ->
                                                                                  plet (pasByteStr # phasRootD) $ \phasRoot ->
                                                                                    0 #< expectedCount
                                                                                      #&& pinvert (phasRoot #== pconstant emptyMerkleTreeRoot)
                                                                                      #&& pinvert (expectedRoot #== pconstant emptyMerkleTreeRoot)
                                                                                      #&& plengthBS # phasRoot #== 32
                                                                                      #&& expectedRoot #== pcommitCountedRootHashOf fam.rootDomain # phasRoot # expectedCount
                                                                                      #&& pverifyMembershipByHashCarried
                                                                                        env
                                                                                        mpfByHashD
                                                                                        phasRoot
                                                                                        (pserialiseData # keyData)
                                                                                        valHash
                                                                                        (pasMap # move.field txRedeemers)
                                                                                      #&& finishWith # keyData # infoHash
                                                                                _ -> \_ -> perror
                                                                  _ -> \_ -> perror
                                                              ]
                                                        )
                                                _ -> perror
                                        )
                        )
              _ -> const perror
      )
      ctx

-- | @fabricated_{deposit,withdrawal}/step_02.main.spend@
fabricatedEventStep02 ::
  EventFamily ->
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedEventStep02 fam env =
  plam $ \step03HashData threadPolicyData hubOracleData retentionAddress inlineLimitData maxPayloadBytesData ctx ->
    indexedStep
      threadPolicyData
      [txReferenceInputs, txValidRange]
      ( \_ afterIndexes state move ->
          pfieldsN 7 (pconstrFields state) $ \case
            [sqPolicyD, hdrHashD, startD, endD, blockTimeD, committedIdD, committedHashD] -> \_ ->
              pconstr (pat 0 afterIndexes) $ \evTag evFields ->
                pnonEmpty evFields $ \hubRefIdxD afterHub ->
                  plet (pasList # move.field txReferenceInputs) $ \refs ->
                    pats [4, fam.hubPolicyField, fam.hubAddrField] (phubFields (pasByteStr # hubOracleData) refs (pasInt # hubRefIdxD)) $ \case
                      [authSqD, authPolicyD, authAddrD] ->
                        pasByteStr # authSqD #== pasByteStr # sqPolicyD
                          #&& pclosedBounds env.maxValidityRangeLength (move.field txValidRange)
                            ( \lower upper ->
                                pcapturePermitted env # (pasInt # endD) # (pasInt # blockTimeD) # lower # upper
                                  #&& plet
                                    ( pcaseInt
                                        evTag
                                        [ -- AbsentIdentity { hub_ref_input_index, history_ref_input_index }
                                          pinput (pindexFrom0 (pasInt # pat 0 afterHub) refs) $ \_ histOut ->
                                            -- L2: no reference input is also a spent input (docs/ledger-invariants.md).
                                            pguard
                                              (pauthenticatedAbsence # histOut # (pasByteStr # authPolicyD) # authAddrD # poutRefToNonce committedIdD)
                                              (pconstant (Constr 0 []))
                                        , -- PresentEvent { hub_ref_input_index, event_ref_input_index, external_ref_input_index }
                                          pnonEmpty afterHub $ \eventRefIdxD afterEvent ->
                                            pconstrOf
                                              1
                                              [ pcaptureRefs
                                                  # refs
                                                  # (pasByteStr # authPolicyD)
                                                  # authAddrD
                                                  # retentionAddress
                                                  # pconstant (Constr fam.orderKindTag [])
                                                  # committedIdD
                                                  # (pasInt # inlineLimitData)
                                                  # (pasInt # maxPayloadBytesData)
                                                  # (pasInt # eventRefIdxD)
                                                  # pat 0 afterEvent
                                              ]
                                        ]
                                    )
                                    ( \verdict ->
                                        move.nextHash #== pasByteStr # step03HashData
                                          #&& move.nextState
                                            #== pconstrOf
                                              0
                                              [ sqPolicyD
                                              , hdrHashD
                                              , startD
                                              , endD
                                              , blockTimeD
                                              , committedIdD
                                              , committedHashD
                                              , verdict
                                              ]
                                    )
                            )
                      _ -> perror
            _ -> const perror
      )
      ctx

-- | @fabricated_{deposit,withdrawal}/step_03.main.spend@
fabricatedEventStep03 ::
  EventFamily ->
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
fabricatedEventStep03 fam env =
  plam $ \step04HashData threadPolicyData ctx ->
    indexedStep
      threadPolicyData
      [txValidRange]
      ( \_ afterIndexes state move ->
          pfieldsN 8 (pconstrFields state) $ \case
            [sqPolicyD, hdrHashD, startD, endD, blockTimeD, committedIdD, committedHashD, verdictD] -> \_ ->
              plet (pasInt # endD) $ \headerEnd ->
                pclosedBounds env.maxValidityRangeLength (move.field txValidRange) $ \lower upper ->
                  pcapturePermitted env # headerEnd # (pasInt # blockTimeD) # lower # upper
                    #&& pconstr verdictD
                      ( \vTag vFields ->
                          pconstr (pat 0 afterIndexes) $ \aTag aFields ->
                            plet
                              ( pcaseInt
                                  vTag
                                  [ -- IdentityAbsent (0) -> NoAuthenticContent (0)
                                    pcaseInt aTag [pconstant (Constr 0 []), perror]
                                  , -- EventObserved { commitment } (1) -> RetainedEventData { payload, original_assets } (1)
                                    pcaseInt
                                      aTag
                                      [ perror
                                      , pnonEmpty aFields $ \payloadD afterPayload ->
                                          plet (pat 0 afterPayload) $ \origAssetsD ->
                                            pats [1, 2, 3, 4, 5] (pconstrFields (pat 0 vFields)) $ \case
                                              [kindD, commEventId, inclTimeD, payloadHashD, assetsHashD] ->
                                                pconstr payloadD $ \pTag pFields ->
                                                  pnonEmpty pFields $ \eventD _ ->
                                                    pnonEmpty (pconstrFields eventD) $ \eventIdD afterEventId ->
                                                      pguard
                                                        ( pconstr kindD (\kTag kFields -> pnoMore kFields (kTag #== pconstant fam.orderKindTag))
                                                            #&& poutRefEq # commEventId # committedIdD
                                                            #&& pTag #== pconstant fam.orderKindTag
                                                            #&& poutRefEq # eventIdD # commEventId
                                                            #&& pblake2b_256 # (pserialiseData # payloadD) #== pasByteStr # payloadHashD
                                                            #&& pblake2b_256 # (pserialiseData # origAssetsD) #== pasByteStr # assetsHashD
                                                        )
                                                        $ pif
                                                          (peligible # (pasInt # inclTimeD) # (pasInt # startD) # headerEnd)
                                                          ( plet (infoHashOfEvent fam (pat 0 afterEventId)) $ \authenticHash ->
                                                              pguard (pinvert (authenticHash #== pasByteStr # committedHashD)) $
                                                                pconstrOf 1 [committedHashD, pbData # authenticHash, inclTimeD]
                                                          )
                                                          (pconstrOf 2 [inclTimeD])
                                              _ -> perror
                                      ]
                                  ]
                              )
                              ( \fault ->
                                  move.nextHash #== pasByteStr # step04HashData
                                    #&& move.nextState
                                      #== pconstrOf 0 [sqPolicyD, hdrHashD, startD, endD, committedIdD, fault]
                              )
                      )
            _ -> const perror
      )
      ctx

-- | @fabricated_{deposit,withdrawal}/step_04.main.spend@
fabricatedEventStep04 ::
  EventFamily ->
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedEventStep04 fam env =
  plam $ \proofPolicy proofAddress threadPolicy ctx ->
    finalStep
      Final {proofPolicy, proofAddress, threadPolicy}
      [txReferenceInputs, txValidRange]
      ( \finish ->
          pfieldsN 3 finish.arguments $ \case
            [outputIdxD, proofRedIdxD, completedWitnessD] -> \_ ->
              finish.closes (pasInt # outputIdxD) (pasInt # proofRedIdxD)
                #&& pconstr finish.thread.state
                  ( \optTag optFields ->
                      pguard (optTag #== 0) $
                        pfieldsN 6 (pconstrFields (pat 0 optFields)) $ \case
                          [sqPolicyD, hdrHashD, startD, endD, _committedIdD, faultD] -> \_ ->
                            plet finish.thread.name $ \name ->
                              pisCategoryName fam.categoryId name
                                #&& pasByteStr # hdrHashD #== psliceBS # 4 # 28 # name
                                #&& pconstr
                                  faultD
                                  ( \fTag fFields ->
                                      pcaseInt
                                        fTag
                                        [ -- NonexistentIdentity
                                          pconstant True
                                        , -- MismatchedContent { committed_hash, authentic_hash, event_inclusion_time }
                                          pfieldsN 3 fFields $ \case
                                            [cHashD, aHashD, inclD] -> \_ ->
                                              plet (pasInt # inclD) $ \incl ->
                                                pinvert (pasByteStr # cHashD #== pasByteStr # aHashD)
                                                  #&& pasInt # startD #< incl
                                                  #&& incl #<= pasInt # endD
                                            _ -> const perror
                                        , -- IneligibleEvent { event_inclusion_time }
                                          pinvert (peligible # (pasInt # pat 0 fFields) # (pasInt # startD) # (pasInt # endD))
                                        ]
                                  )
                                #&& prequireCompletedFraudWitness
                                  env
                                  (pasByteStr # sqPolicyD)
                                  name
                                  completedWitnessD
                                  (pasList # finish.field txOutputs)
                                  (pasList # finish.field txReferenceInputs)
                                  (finish.field txValidRange)
                          _ -> const perror
                  )
            _ -> const perror
      )
      ctx

-- Exported validators ---------------------------------------------------------

fabricatedDepositStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedDepositStep01 = fabricatedEventStep01 depositFamily

fabricatedDepositStep02 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedDepositStep02 = fabricatedEventStep02 depositFamily

fabricatedDepositStep03 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
fabricatedDepositStep03 = fabricatedEventStep03 depositFamily

fabricatedDepositStep04 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedDepositStep04 = fabricatedEventStep04 depositFamily

fabricatedWithdrawalStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedWithdrawalStep01 = fabricatedEventStep01 withdrawalFamily

fabricatedWithdrawalStep02 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedWithdrawalStep02 = fabricatedEventStep02 withdrawalFamily

fabricatedWithdrawalStep03 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
fabricatedWithdrawalStep03 = fabricatedEventStep03 withdrawalFamily

fabricatedWithdrawalStep04 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fabricatedWithdrawalStep04 = fabricatedEventStep04 withdrawalFamily
