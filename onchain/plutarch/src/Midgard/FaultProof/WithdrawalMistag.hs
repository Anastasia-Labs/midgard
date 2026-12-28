{-# LANGUAGE DuplicateRecordFields #-}

{- | Withdrawal-mistag fault-proof family (P046): ports
@onchain/aiken/validators/fraud-proofs/withdrawal-mistag/step-0{1,2,3,4,5}.ak@
and @onchain/aiken/lib/midgard/fraud-proofs/withdrawal-mistag/step-0{1,2,3,4,5}.ak@.
-}
module Midgard.FaultProof.WithdrawalMistag (
  withdrawalMistagStep01,
  withdrawalMistagStep02,
  withdrawalMistagStep03,
  withdrawalMistagStep04,
  withdrawalMistagStep05,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env (..))
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep, indexedStep)
import Midgard.FaultProof.StructuredDataCarriage (presolve)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.BridgedAsset (bridgedL1PolicyDomainV1, psortUniquePolicies)
import Midgard.Lib.Context (pindexFrom0, pinput, txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconsPair,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnilPairs,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.LedgerOutput (CanonicalAddress (..), pcanonicalAddress)
import Midgard.Lib.LedgerOutput.Commitment (
  maxCardanoValueCborBytes,
  maxOutputIndex,
  passetLeafHash,
  version,
 )
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Midgard.Lib.Mpf.Proof (pdoesNotHaveFast, phasFast)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Midgard.Lib.TransitionTrace (
  peventCount,
  eventToStepRootDomain,
  pverifyIndexedTraceProof,
  pverifyRootMembershipWithBytesOf,
  withdrawalsRootDomain,
 )
import Midgard.Lib.ValidationMerkle (pbuildFrontier, pfrontierCommitment)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Constants -------------------------------------------------------------------

withdrawalMistagCategoryId :: ByteString
withdrawalMistagCategoryId = "\x00\x00\x00\x14"

withdrawalSignatureDomain :: ByteString
withdrawalSignatureDomain = "MidgardWithdrawalV1"

maximumWithdrawalAssetCount :: Integer
maximumWithdrawalAssetCount = 100

minAdaOutputOverheadBytes :: Integer
minAdaOutputOverheadBytes = 160

pverifyEd25519 :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature

pmkPairData :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPairData = punsafeBuiltin PLC.MkPairData

pcategoryIsWithdrawalMistag :: Term s PByteString -> Term s PBool
pcategoryIsWithdrawalMistag name =
  plengthBS # name #== 32
    #&& psliceBS # 0 # 4 # name #== pconstant withdrawalMistagCategoryId

pchallengedHeaderHash :: Term s PByteString -> Term s PByteString
pchallengedHeaderHash name = psliceBS # 4 # 28 # name

-- Step 1 ----------------------------------------------------------------------

{- | @withdrawal_mistag/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@.
-}
withdrawalMistagStep01 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
withdrawalMistagStep01 = plam $ \step02Hash threadPolicy hubOracle ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \args cont ->
        pfieldsN 5 (pconstrFields args) $ \case
          [inIdxD, outIdxD, hubRefIdxD, nodeRefIdxD, payloadEv] -> \_ ->
            cont (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
              plet (pasList # move.field txReferenceInputs) $ \refs ->
                plet (presolve # payloadEv # refs) $ \payload ->
                  pguard (pcategoryIsWithdrawalMistag move.thread.name) $
                    plet (phubStateQueue (pasByteStr # hubOracle) refs (pasInt # hubRefIdxD)) $ \stateQueue ->
                      pinput (pindexFrom0 (pasInt # nodeRefIdxD) refs) $ \_ node ->
                        pnodeInfo stateQueue (pconstant "MBLC") 4 node $ \_ _ blockName nodePayload _ _ ->
                          plet (pnodeKey 4 blockName) $ \headerHash ->
                            pguard (headerHash #== pchallengedHeaderHash move.thread.name) $
                              plet (pconstrFields (pat 0 (pconstrFields nodePayload))) $ \header ->
                                pats [2, 6, 7, 8, 9, 10, 11] header $ \case
                                  [wRootD, traceRootD, eventRootD, wCountD, fc, l2, dep] ->
                                    plet (pat 0 (pconstrFields payload)) $ \committedWithdrawal ->
                                      pats [4, 5] (pconstrFields committedWithdrawal) $ \case
                                        [wKeyD, wValD] ->
                                          plet (pserialiseData # wValD) $ \wInfoBytes ->
                                            pguard
                                              ( pverifyRootMembershipWithBytesOf
                                                  withdrawalsRootDomain
                                                  # committedWithdrawal
                                                  # (pasByteStr # wRootD)
                                                  # (pasInt # wCountD)
                                                  # (pserialiseData # wKeyD)
                                                  # wInfoBytes
                                              )
                                              $ plet (pconstr (pat 2 (pconstrFields wValD)) (\vTag _ -> vTag #== 0))
                                              $ \claimedValid ->
                                                move.nextHash #== pasByteStr # step02Hash
                                                  #&& move.nextState
                                                    #== pconstrOf
                                                      0
                                                      [ pB headerHash
                                                      , wKeyD
                                                      , pB (pblake2b_256 # wInfoBytes)
                                                      , pboolData claimedValid
                                                      , eventRootD
                                                      , pI (peventCount wCountD fc l2 dep)
                                                      , traceRootD
                                                      ]
                                        _ -> perror
                                  _ -> perror
          _ -> error "pfieldsN 5 binds five fields"
    )
    ctx

-- Step 2 ----------------------------------------------------------------------

{- | @withdrawal_mistag/step_02@. Parameters, in blueprint order:
@step_03_validator_script_hash@, @computation_thread_token_policy_id@.
-}
withdrawalMistagStep02 :: Term s (PData :--> PData :--> PData :--> PUnit)
withdrawalMistagStep02 = plam $ \step03Hash threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ args state move ->
        plet (presolve # pat 0 args # (pasList # move.field txReferenceInputs)) $ \payload ->
          pats [0, 1, 2] (pconstrFields payload) $ \case
            [wInfoD, eventToStepD, transitionStepD] ->
              pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields state) $ \case
                [hdrHashD, wIdD, wInfoHashD, claimedValidD, eventRootD, eventCountD, traceRootD] ->
                  pguard (pblake2b_256 # (pserialiseData # wInfoD) #== pasByteStr # wInfoHashD) $
                    plet (pconstrOf 0 [wIdD]) $ \eventKey ->
                      pats [4, 5] (pconstrFields eventToStepD) $ \case
                        [eKeyD, eValD] ->
                          pats [0, 1] (pconstrFields eValD) $ \case
                            [stepIdxD, ePhaseD] ->
                              pats [4, 5] (pconstrFields transitionStepD) $ \case
                                [tKeyD, tValD] ->
                                  pats [1, 2, 3, 4] (pconstrFields tValD) $ \case
                                    [tStepIdxD, tEventKeyD, tPhaseD, preUtxosRootD] ->
                                      plet (pasInt # stepIdxD) $ \stepIdx ->
                                        plet (pasInt # eventCountD) $ \eventCount ->
                                          pverifyRootMembershipWithBytesOf
                                            eventToStepRootDomain
                                            # eventToStepD
                                            # (pasByteStr # eventRootD)
                                            # eventCount
                                            # (pserialiseData # eKeyD)
                                            # (pserialiseData # eValD)
                                            #&& pverifyIndexedTraceProof # transitionStepD # (pasByteStr # traceRootD) # eventCount
                                            #&& eKeyD #== eventKey
                                            #&& pconstr ePhaseD (\t _ -> t #== 0)
                                            #&& pasInt # tKeyD #== stepIdx
                                            #&& pasInt # tStepIdxD #== stepIdx
                                            #&& tEventKeyD #== eventKey
                                            #&& pconstr tPhaseD (\t _ -> t #== 0)
                                            #&& move.nextHash #== pasByteStr # step03Hash
                                            #&& move.nextState #== pconstrOf 0 [hdrHashD, wIdD, wInfoHashD, claimedValidD, preUtxosRootD]
                                    _ -> perror
                                _ -> perror
                            _ -> perror
                        _ -> perror
                _ -> perror
            _ -> perror
    )
    ctx

-- Step 3 ----------------------------------------------------------------------

-- | Direct CBOR head argument reader (ai = h - base in 0..3; >= 4 fails in case).
preadArg64 :: Term s (PByteString :--> PInteger :--> PInteger :--> PPair PInteger PInteger)
preadArg64 = phoistAcyclic $ plam $ \bytes i off ->
  let wide n = pcon (PPair (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (off + 1) # pconstant n # bytes)) (off + pconstant (n + 1)))
   in pcaseInt
        i
        [ pcon (PPair (pbyteAt bytes (off + 1)) (off + 2))
        , pcon (PPair (pbyteAt bytes (off + 1) * 256 + pbyteAt bytes (off + 2)) (off + 3))
        , wide 4
        , wide 8
        ]

-- | Read a Plutus-Data CBOR byte string (definite or indefinite, chunk bound 64).
preadBytes64 :: Term s (PByteString :--> PInteger :--> PPair PByteString PInteger)
preadBytes64 = phoistAcyclic $ plam $ \bytes off ->
  plet (pbyteAt bytes off) $ \h ->
    pif
      (h #< 0x58)
      (pguard (0x40 #<= h) $ plet (h - 0x40) $ \w -> pcon (PPair (psliceBS # (off + 1) # w # bytes) (off + 1 + w)))
      ( pif
          (h #== 0x5f)
          ( ( pfix $ \self -> plam $ \o acc ->
                plet (pbyteAt bytes o) $ \c ->
                  pif
                    (c #== 0xff)
                    (pcon (PPair acc (o + 1)))
                    ( pif
                        (c #< 0x58)
                        (pguard (0x40 #<= c) $ plet (c - 0x40) $ \w -> self # (o + 1 + w) # (acc <> psliceBS # (o + 1) # w # bytes))
                        ( pmatch (preadArg64 # bytes # (c - 0x58) # o) $ \(PPair w start) ->
                            pguard (w #<= 64) (self # (start + w) # (acc <> psliceBS # start # w # bytes))
                        )
                    )
            )
              # (off + 1)
              # mempty
          )
          ( pmatch (preadArg64 # bytes # (h - 0x58) # off) $ \(PPair w start) ->
              pguard (w #<= 64) (pcon (PPair (psliceBS # start # w # bytes) (start + w)))
          )
      )

-- | Read a Plutus-Data CBOR integer (unsigned, negative, or 0xc2/0xc3 bignum with bound 64).
preadInt64 :: Term s (PByteString :--> PInteger :--> PPair PInteger PInteger)
preadInt64 = phoistAcyclic $ plam $ \bytes off ->
  plet (pbyteAt bytes off) $ \h ->
    pif
      (h #< 0x18)
      (pcon (PPair h (off + 1)))
      ( pif
          (h #< 0x20)
          (preadArg64 # bytes # (h - 0x18) # off)
          ( pif
              (h #< 0x38)
              (pcon (PPair (0x1f - h) (off + 1)))
              ( pif
                  (h #< 0x40)
                  (pmatch (preadArg64 # bytes # (h - 0x38) # off) $ \(PPair v next) -> pcon (PPair (pconstant (-1) - v) next))
                  ( pguard (h #== 0xc2 #|| h #== 0xc3) $
                      pmatch (preadBytes64 # bytes # (off + 1)) $ \(PPair mag next) ->
                        plet (pbyteStringToInteger # pmostSignificantFirst # mag) $ \n ->
                          pcon (PPair (pif (h #== 0xc2) n (pconstant (-1) - n)) next)
                  )
              )
          )
      )

-- | Zero-allocation skipper for @n@ Plutus-Data CBOR items (bound 64).
pskipNData64 :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pskipNData64 = phoistAcyclic $ plam $ \bytes ->
  plet
    ( pfix $ \go -> plam $ \o ->
        plet (pbyteAt bytes o) $ \c ->
          pif
            (c #== 0xff)
            (o + 1)
            ( pif
                (c #< 0x58)
                (pguard (0x40 #<= c) (go # (o + 1 + c - 0x40)))
                (pmatch (preadArg64 # bytes # (c - 0x58) # o) $ \(PPair w s) -> pguard (w #<= 64) (go # (s + w)))
            )
    )
    $ \skipChunks ->
      plet
        ( plam $ \o ->
            plet (pbyteAt bytes o) $ \h ->
              pif
                (h #< 0x58)
                (pguard (0x40 #<= h) (o + 1 + h - 0x40))
                ( pif
                    (h #== 0x5f)
                    (skipChunks # (o + 1))
                    (pmatch (preadArg64 # bytes # (h - 0x58) # o) $ \(PPair w s) -> pguard (w #<= 64) (s + w))
                )
        )
        $ \skipBytes ->
          plet
            ( pfix $ \go -> plam $ \item n o ->
                pif (n #== 0) o (go # item # (n - 1) # (item # o))
            )
            $ \skipN ->
              plet
                ( pfix $ \go -> plam $ \step o ->
                    pif (pbyteAt bytes o #== 0xff) (o + 1) (go # step # (step # o))
                )
                $ \skipIndef ->
                  plet
                    ( plam $ \item o ->
                        plet (pbyteAt bytes o) $ \h ->
                          pif
                            (h #== 0x9f)
                            (skipIndef # item # (o + 1))
                            ( pif
                                (h #< 0x98)
                                (pguard (0x80 #<= h) (skipN # item # (h - 0x80) # (o + 1)))
                                (pmatch (preadArg64 # bytes # (h - 0x98) # o) $ \(PPair n s) -> skipN # item # n # s)
                            )
                    )
                    $ \skipList ->
                      plet
                        ( plam $ \item t o ->
                            pif
                              (t #== 102)
                              ( plet
                                  ( plam $ \indef o1 ->
                                      plet (pbyteAt bytes o1) $ \h ->
                                        plet
                                          ( pif
                                              (h #< 0x18)
                                              (o1 + 1)
                                              (pmatch (preadArg64 # bytes # (h - 0x18) # o1) $ \(PPair _ s) -> s)
                                          )
                                          $ \o2 ->
                                            plet (skipList # item # o2) $ \o3 ->
                                              pif indef (pguard (pbyteAt bytes o3 #== 0xff) (o3 + 1)) o3
                                  )
                                  $ \body ->
                                    plet (pbyteAt bytes o) $ \h ->
                                      pif
                                        (h #== 0x82)
                                        (body # pconstant False # (o + 1))
                                        ( pif
                                            (h #== 0x9f)
                                            (body # pconstant True # (o + 1))
                                            ( pguard (0x98 #<= h) $
                                                pmatch (preadArg64 # bytes # (h - 0x98) # o) $ \(PPair n o1) ->
                                                  pguard (n #== 2) (body # pconstant False # o1)
                                            )
                                        )
                              )
                              (pguard (121 #<= t #&& t #<= 127) (skipList # item # o))
                        )
                        $ \smallTag ->
                          plet
                            ( pfix $ \self -> plam $ \off ->
                                plet (pbyteAt bytes off) $ \h ->
                                  pif
                                    (h #== 0xd8)
                                    (smallTag # self # pbyteAt bytes (off + 1) # (off + 2))
                                    ( pif
                                        (h #< 0x40)
                                        ( plet (pif (h #< 0x20) h (h - 0x20)) $ \u ->
                                            pif (u #< 0x18) (off + 1) (pmatch (preadArg64 # bytes # (u - 0x18) # off) $ \(PPair _ s) -> s)
                                        )
                                        ( pif
                                            (h #< 0x80)
                                            (skipBytes # off)
                                            ( pif
                                                (h #< 0xa0)
                                                (skipList # self # off)
                                                ( pif
                                                    (h #< 0xc0)
                                                    ( pif
                                                        (h #< 0xb8)
                                                        (plet (h - 0xa0) $ \n -> skipN # self # (n + n) # (off + 1))
                                                        ( pif
                                                            (h #== 0xbf)
                                                            (skipIndef # (plam $ \o -> self # (self # o)) # (off + 1))
                                                            (pmatch (preadArg64 # bytes # (h - 0xb8) # off) $ \(PPair n s) -> skipN # self # (n + n) # s)
                                                        )
                                                    )
                                                    ( pif
                                                        (h #< 0xd8)
                                                        (pguard (h #== 0xc2 #|| h #== 0xc3) (skipBytes # (off + 1)))
                                                        ( pmatch (preadArg64 # bytes # (h - 0xd8) # off) $ \(PPair t o) ->
                                                            pif (t #< 128) (smallTag # self # t # o) (pguard (1280 #<= t #&& t #<= 1400) (skipList # self # o))
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                            )
                            $ \item -> plam $ \n o -> skipN # item # n # o

psignatureMatchesBodyBytes :: Term s PData -> Term s PByteString -> Term s PByteString -> Term s PBool
psignatureMatchesBodyBytes sigData l2Owner bodyCbor =
  pnonEmpty (pasList # sigData) $ \vkD rest ->
    pnonEmpty rest $ \sigD _ ->
      plet (pasByteStr # vkD) $ \vk ->
        plet (pasByteStr # sigD) $ \sig ->
          plengthBS # vk #== 32
            #&& plengthBS # sig #== 64
            #&& pblake2b_224 # vk #== l2Owner
            #&& pverifyEd25519 # vk # (pblake2b_256 # (pconstant withdrawalSignatureDomain <> bodyCbor)) # sig

{- | @withdrawal_mistag/step_03@. Parameters, in blueprint order:
@step_04_validator_script_hash@, @computation_thread_token_policy_id@.
-}
withdrawalMistagStep03 :: Term s (PData :--> PData :--> PData :--> PUnit)
withdrawalMistagStep03 = plam $ \step04Hash threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ args state move ->
        plet (presolve # pat 0 args # (pasList # move.field txReferenceInputs)) $ \payload ->
          pats [0, 1] (pconstrFields payload) $ \case
            [wInfoD, evidenceD] ->
              pats [0, 1, 2, 3, 4] (pconstrFields state) $ \case
                [hdrHashD, wIdD, wInfoHashD, claimedValidD, preUtxosRootD] ->
                  pconstr wInfoD $ \wiTag wiFields ->
                    pguard (wiTag #== 0) $
                      pfieldsN 3 wiFields $ \case
                        [bodyD, sigD, valD] -> \_ ->
                          plet (pserialiseData # bodyD) $ \bodyCbor ->
                            plet
                              ( pconstant "\xd8\x79\x9f"
                                  <> bodyCbor
                                  <> (pserialiseData # sigD)
                                  <> (pserialiseData # valD)
                                  <> pconstant "\xff"
                              )
                              $ \infoCbor ->
                                pguard (pblake2b_256 # infoCbor #== pasByteStr # wInfoHashD) $
                                  pats [0, 1] (pconstrFields bodyD) $ \case
                                    [l2OutrefD, l2OwnerD] ->
                                      pats [0, 1] (pconstrFields l2OutrefD) $ \case
                                        [txIdD, outIdxD] ->
                                          plet (pasInt # outIdxD) $ \expectedOutIdx ->
                                            plet (pencodeMidgardTxInput (pasByteStr # txIdD) expectedOutIdx) $ \key ->
                                              plet (pB (pblake2b_256 # bodyCbor)) $ \wBodyHashD ->
                                                plet (pasByteStr # preUtxosRootD) $ \preRoot ->
                                                  plet
                                                    ( pconstr evidenceD $ \evTag evFields ->
                                                        pcaseInt
                                                          evTag
                                                          [ -- 0: PresentLedgerOutput { descriptor_cbor, membership_proof }
                                                            pats [0, 1] evFields $ \case
                                                              [descCborD, proofD] ->
                                                                plet (pasByteStr # descCborD) $ \descCbor ->
                                                                  phasFast preRoot key descCbor (pasList # proofD) $
                                                                    plet (pbyteAt descCbor 0) $ \h0 ->
                                                                      pmatch
                                                                        ( pif
                                                                            (h0 #== 0x90)
                                                                            (pcon (PPair (pconstant False) 1))
                                                                            ( pif
                                                                                (h0 #== 0x9f)
                                                                                (pcon (PPair (pconstant True) 1))
                                                                                ( pguard (0x98 #<= h0) $
                                                                                    pmatch (preadArg64 # descCbor # (h0 - 0x98) # 0) $ \(PPair n s) ->
                                                                                      pguard (n #== 16) (pcon (PPair (pconstant False) s))
                                                                                )
                                                                            )
                                                                        )
                                                                        $ \(PPair indef o0) ->
                                                                          pmatch (preadInt64 # descCbor # o0) $ \(PPair v o1) ->
                                                                            pmatch (preadInt64 # descCbor # o1) $ \(PPair dOutIdx o2) ->
                                                                              pmatch (preadInt64 # descCbor # o2) $ \(PPair totalLen o3) ->
                                                                                pmatch (preadBytes64 # descCbor # o3) $ \(PPair itemComm o4) ->
                                                                                  pmatch (preadBytes64 # descCbor # o4) $ \(PPair addrBs o5) ->
                                                                                    pmatch (preadInt64 # descCbor # o5) $ \(PPair love o6) ->
                                                                                      pmatch (preadInt64 # descCbor # o6) $ \(PPair assetCnt o7) ->
                                                                                        pmatch (preadBytes64 # descCbor # o7) $ \(PPair frontBs o8) ->
                                                                                          pmatch (preadInt64 # descCbor # o8) $ \(PPair valSize o9) ->
                                                                                            plet (pskipNData64 # descCbor # 7 # o9) $ \oEnd ->
                                                                                              plet (pif indef (pguard (pbyteAt descCbor oEnd #== 0xff) (oEnd + 1)) oEnd) $ \finalOff ->
                                                                                                pguard
                                                                                                  ( finalOff #== plengthBS # descCbor
                                                                                                      #&& v #== pconstant version
                                                                                                      #&& 0 #<= dOutIdx
                                                                                                      #&& dOutIdx #<= pconstant maxOutputIndex
                                                                                                      #&& 0 #<= totalLen
                                                                                                      #&& plengthBS # itemComm #== 32
                                                                                                      #&& 0 #<= assetCnt
                                                                                                      #&& 0 #<= valSize
                                                                                                      #&& valSize #<= pconstant maxCardanoValueCborBytes
                                                                                                      #&& dOutIdx #== expectedOutIdx
                                                                                                  )
                                                                                                  $ plet
                                                                                                    ( pif
                                                                                                        (pconstant maximumWithdrawalAssetCount #< assetCnt)
                                                                                                        (pconstant False)
                                                                                                        ( pcanonicalAddress addrBs perror $ \addr ->
                                                                                                            plet (pasByteStr # l2OwnerD) $ \l2Owner ->
                                                                                                              pinvert addr.paymentIsScript
                                                                                                                #&& addr.paymentHash #== l2Owner
                                                                                                                #&& psignatureMatchesBodyBytes sigD l2Owner bodyCbor
                                                                                                        )
                                                                                                    )
                                                                                                  $ \ownerSigValid ->
                                                                                                    pconstrOf
                                                                                                      0
                                                                                                      [ hdrHashD
                                                                                                      , wIdD
                                                                                                      , wBodyHashD
                                                                                                      , claimedValidD
                                                                                                      , pconstant (Constr 1 [])
                                                                                                      , pboolData ownerSigValid
                                                                                                      , pI valSize
                                                                                                      , pI love
                                                                                                      , pI assetCnt
                                                                                                      , pB frontBs
                                                                                                      ]
                                                              _ -> perror
                                                          , -- 1: AbsentLedgerOutput { non_membership_proof }
                                                            pdoesNotHaveFast preRoot key (pasList # pat 0 evFields) $
                                                              pconstrOf
                                                                0
                                                                [ hdrHashD
                                                                , wIdD
                                                                , wBodyHashD
                                                                , claimedValidD
                                                                , pconstant (Constr 0 [])
                                                                , pconstant (Constr 0 [])
                                                                , pconstant (I 0)
                                                                , pconstant (I 0)
                                                                , pconstant (I 0)
                                                                , pconstant (B "")
                                                                ]
                                                          ]
                                                    )
                                                    $ \expectedState ->
                                                      move.nextHash #== pasByteStr # step04Hash
                                                        #&& move.nextState #== expectedState
                                        _ -> perror
                                    _ -> perror
                        _ -> error "pfieldsN 3 binds three fields"
                _ -> perror
            _ -> perror
    )
    ctx

-- Step 4 ----------------------------------------------------------------------

type ValuePairs = PBuiltinList (PBuiltinPair PData PData)

pcborBytesHeadLen :: Term s PInteger -> Term s PInteger
pcborBytesHeadLen len =
  pif (len #< 24) 1 $
    pif (len #<= 255) 2 $
      pif (len #<= 65_535) 3 $
        pif (len #<= 4_294_967_295) 5 9

ppointerWordLen :: Term s (PInteger :--> PInteger)
ppointerWordLen = phoistAcyclic $ pfix $ \self -> plam $ \v ->
  pguard (0 #<= v) $ pif (v #< 128) 1 (1 + self # (pdiv # v # 128))

paddressPayloadLen :: Term s PData -> Term s PInteger
paddressPayloadLen addrD =
  29
    + pconstr
      (pat 1 (pconstrFields addrD))
      ( \optTag optFields ->
          pcaseInt
            optTag
            [ pconstr (pat 0 optFields) $ \scTag scFields ->
                pcaseInt
                  scTag
                  [ 28
                  , pats [0, 1, 2] scFields $ \case
                      [slotD, txIdxD, certIdxD] ->
                        ppointerWordLen # (pasInt # slotD)
                          + ppointerWordLen # (pasInt # txIdxD)
                          + ppointerWordLen # (pasInt # certIdxD)
                      _ -> perror
                  ]
            , 0
            ]
      )

pdatumOptionLen :: Term s PData -> Term s PInteger
pdatumOptionLen datumD =
  pconstr datumD $ \dTag dFields ->
    pcaseInt
      dTag
      [ 0
      , pguard (plengthBS # (pasByteStr # pat 0 dFields) #== 32) 37
      , plet (plengthBS # (pserialiseData # pat 0 dFields)) $ \n ->
          5 + pcborBytesHeadLen n + n
      ]

pvalidateTokensAscending :: Term s (ValuePairs :--> PByteString :--> PBool :--> PInteger :--> PInteger :--> PInteger)
pvalidateTokensAscending = phoistAcyclic $ pfix $ \self -> plam $ \tokens prevName hasPrev count limit ->
  pcaseList
    tokens
    (pif hasPrev count (-1))
    $ \entry rest ->
      punpair entry $ \nameD qtyD ->
        plet (count + 1) $ \next ->
          plet (pasByteStr # nameD) $ \name ->
            pif
              ( limit #< next
                  #|| pasInt # qtyD #<= 0
                  #|| 32 #< plengthBS # name
                  #|| (hasPrev #&& pinvert (prevName #< name))
              )
              (-1)
              (self # rest # name # pconstant True # next # limit)

pscanL2Value ::
  Term
    s
    ( ValuePairs
        :--> PBool
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> ValuePairs
        :--> PMaybe ValuePairs
    )
pscanL2Value = phoistAcyclic $ pfix $ \self -> plam $ \entries seenAda lovelace assetCnt outLove outAssetCnt projected ->
  pcaseList
    entries
    (pif (lovelace #== outLove #&& assetCnt #== outAssetCnt) (pcon (PJust projected)) (pcon PNothing))
    $ \entry rest ->
      punpair entry $ \polD tokensD ->
        plet (pasByteStr # polD) $ \pol ->
          pif
            (pol #== pconstant "")
            ( pif
                seenAda
                (pcon PNothing)
                ( pcaseList (pasMap # tokensD) (pcon PNothing) $ \tok tokRest ->
                    pcaseList
                      tokRest
                      ( punpair tok $ \nameD qtyD ->
                          plet (pasInt # qtyD) $ \qty ->
                            pif
                              (pasByteStr # nameD #== pconstant "" #&& 0 #< qty #&& qty #== outLove)
                              (self # rest # pconstant True # qty # assetCnt # outLove # outAssetCnt # projected)
                              (pcon PNothing)
                      )
                      (\_ _ -> pcon PNothing)
                )
            )
            ( pif
                (plengthBS # pol #/= 28)
                (pcon PNothing)
                ( plet (pvalidateTokensAscending # (pasMap # tokensD) # pconstant "" # pconstant False # assetCnt # outAssetCnt) $ \nextCnt ->
                    pif
                      (nextCnt #< 0)
                      (pcon PNothing)
                      ( plet (pblake2b_224 # (pconstant bridgedL1PolicyDomainV1 <> pol)) $ \bridgedPol ->
                          self
                            # rest
                            # seenAda
                            # lovelace
                            # nextCnt
                            # outLove
                            # outAssetCnt
                            # (pconsPair # (pmkPairData # pB bridgedPol # tokensD) # projected)
                      )
                )
            )

pcollectPolicyLeaves :: Term s (ValuePairs :--> PBuiltinList PData)
pcollectPolicyLeaves = phoistAcyclic $ pfix $ \self -> plam $ \policies ->
  pcaseList policies (pcon PNil) $ \entry restPol ->
    punpair entry $ \polD tokensD ->
      plet (pasByteStr # polD) $ \pol ->
        ( pfix $ \goTok -> plam $ \toks ->
            pcaseList toks (self # restPol) $ \tok restTok ->
              punpair tok $ \nameD qtyD ->
                pconsBuiltin # pB (passetLeafHash # pol # (pasByteStr # nameD) # (pasInt # qtyD)) # (goTok # restTok)
        )
          # (pasMap # tokensD)

poutputValueMatchesPairs :: Term s PData -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PBool
poutputValueMatchesPairs l2ValueD outLove outAssetCnt outFrontier =
  pif
    (pconstant maximumWithdrawalAssetCount #< outAssetCnt #|| outAssetCnt #< 0)
    (pconstant False)
    ( pmatch (pscanL2Value # (pasMap # l2ValueD) # pconstant False # 0 # 0 # outLove # outAssetCnt # pnilPairs) $ \case
        PNothing -> pconstant False
        PJust projected ->
          pbuildFrontier (pcollectPolicyLeaves # (psortUniquePolicies # projected)) $ \_ peaks ->
            pfrontierCommitment # outAssetCnt # peaks #== outFrontier
    )

{- | @withdrawal_mistag/step_04@. Parameters, in blueprint order:
@step_05_validator_script_hash@, @computation_thread_token_policy_id@.
-}
withdrawalMistagStep04 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
withdrawalMistagStep04 env = plam $ \step05Hash threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ args state move ->
        plet (presolve # pat 0 args # (pasList # move.field txReferenceInputs)) $ \payload ->
          plet (pat 0 (pconstrFields payload)) $ \bodyD ->
            pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9] (pconstrFields state) $ \case
              [hdrHashD, wIdD, wBodyHashD, claimedValidD, outPresD, ownerSigD, valSizeD, outLoveD, outAssetCntD, outFrontD] ->
                pguard (pblake2b_256 # (pserialiseData # bodyD) #== pasByteStr # wBodyHashD) $
                  pats [2, 3, 4] (pconstrFields bodyD) $ \case
                    [l2ValueD, l1AddrD, l1DatumD] ->
                      plet (pasInt # valSizeD) $ \valSize ->
                        plet (paddressPayloadLen l1AddrD) $ \addrLen ->
                          plet (3 + pcborBytesHeadLen addrLen + addrLen + valSize + pdatumOptionLen l1DatumD) $ \exactBytes ->
                            plet (pconstant env.coinsPerUtxoByte * (pconstant minAdaOutputOverheadBytes + exactBytes)) $ \reqLove ->
                              plet (pfromBoolData # claimedValidD) $ \claimedValid ->
                                plet (pasInt # outLoveD) $ \outLove ->
                                  plet
                                    ( pif
                                        (pinvert (pfromBoolData # outPresD) #|| pinvert (pfromBoolData # ownerSigD))
                                        (pconstant False)
                                        ( 0 #< valSize
                                            #&& valSize #<= pconstant maxCardanoValueCborBytes
                                            #&& reqLove #<= outLove
                                            #&& poutputValueMatchesPairs l2ValueD outLove (pasInt # outAssetCntD) (pasByteStr # outFrontD)
                                        )
                                    )
                                    $ \actualValid ->
                                      pguard (pinvert (claimedValid #== actualValid)) $
                                        move.nextHash #== pasByteStr # step05Hash
                                          #&& move.nextState
                                            #== pconstrOf
                                              0
                                              [ hdrHashD
                                              , wIdD
                                              , claimedValidD
                                              , pboolData actualValid
                                              , pI exactBytes
                                              , pI reqLove
                                              ]
                    _ -> perror
              _ -> perror
    )
    ctx

-- Step 5 ----------------------------------------------------------------------

{- | @withdrawal_mistag/step_05@, the finalizer. Parameters, in blueprint order:
@computation_thread_token_policy_id@, @fraud_proof_token_policy_id@,
@fraud_proof_token_address@.
-}
withdrawalMistagStep05 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
withdrawalMistagStep05 = plam $ \threadPolicy proofPolicy proofAddress ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \finish ->
        pats [0, 1] finish.arguments $ \case
          [outIdxD, proofIdxD] ->
            finish.closes (pasInt # outIdxD) (pasInt # proofIdxD)
              #&& pconstr
                finish.thread.state
                ( \optTag optFields ->
                    pcaseInt
                      optTag
                      [ pats [0, 2, 3, 4, 5] (pconstrFields (pat 0 optFields)) $ \case
                          [hdrHashD, claimedD, actualD, exactBytesD, reqLoveD] ->
                            pcategoryIsWithdrawalMistag finish.thread.name
                              #&& pasByteStr # hdrHashD #== pchallengedHeaderHash finish.thread.name
                              #&& pinvert (pfromBoolData # claimedD #== pfromBoolData # actualD)
                              #&& 0 #< pasInt # exactBytesD
                              #&& 0 #<= pasInt # reqLoveD
                          _ -> perror
                      ]
                )
          _ -> perror
    )
    ctx
