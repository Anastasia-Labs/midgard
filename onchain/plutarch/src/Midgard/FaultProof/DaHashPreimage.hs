{-# LANGUAGE DuplicateRecordFields #-}

{- | The first step of the @da_hash_preimage@ fault proof (with the already
landed finalizer @da_hash_preimage/step_02@ in
"Midgard.Validators.FaultProofs.Finalizers", the whole family): binds one raw
committed @(committed_tx_id, committed_leaf_value)@ leaf of the block's
@transactions_root@ without the source-codec precondition and writes its total
'adjudicate' verdict (@0 MalformedSource@, @1 KeyMismatch@,
@2 MalformedProofSource@, @3 DerivedIdMismatch@, @4 NoViolation@).

Ports @onchain/aiken/validators/fraud-proofs/da-hash-preimage/step-01.ak@ and
@onchain/aiken/lib/midgard/fraud-proofs/da-hash-preimage/rule.ak@. Instead of
deserialising arbitrary CBOR to @Data@ and re-encoding to compare, each layer
parses the exact canonical CBOR grammar directly: Plutus @serialiseData@ for
@L2TransactionSourceV1@ (definite @0..64@ bytes or 64-byte chunked indefinite
bytes), the canonical V1 compact transaction wire, the fixed 103-byte witness-set
compact, and the 9-uint64 field-preimage lengths array.
-}
module Midgard.FaultProof.DaHashPreimage (
  maxValidSourceLeafBytes,
  daHashPreimageStep01,
  padjudicateCommittedSourceLeaf,
) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Env (Env)
import Midgard.FaultProof.Inclusion (pphasMembershipRaw, pverifyMembershipByHashCarried)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Blake2bTrace (initialChaining256, pblake2b256CompressBlocks)
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.Cbor.Deserialise (pdeserialise)
import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, poutput, txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropList,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.FieldAccess (maxTransactionAggregateFieldBytes, prawCarriageBytes)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptLanguageViews (emptyScriptIntegrityHash)
import Midgard.Lib.TransitionTrace (
  depositsRootDomain,
  eventToStepRootDomain,
  forcedTransactionsV1RootDomain,
  pcommitCountedRootHash,
  transactionsV1RootDomain,
  transitionTraceRootDomain,
  withdrawalsRootDomain,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (Constr))

{- | Upper bound on any valid canonical @L2TransactionSourceV1@ leaf:
40 B framing + at most 352 B compact + 109 B witness set + at most 87 B lengths
+ 2 B break bytes = 590 B. Any committed leaf strictly larger than 592 bytes is
provably @MalformedSource@ (Verdict 0).
-}
maxValidSourceLeafBytes :: Integer
maxValidSourceLeafBytes = 592

{- | Authenticate hub oracle, state-queue block node against @threadName@, and
the counted root & count of @rootDomain@ (0..5: withdrawals, forced,
transactions, deposits, transition_trace, event_to_step).
-}
pauthHeaderForRootDomain ::
  Term
    s
    ( PByteString
        :--> PBuiltinList PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PBool
    )
pauthHeaderForRootDomain = phoistAcyclic $ plam $ \hub refs hubIdx nodeIdx name rootDomain phasRoot ->
  plet (phubStateQueue hub refs hubIdx) $ \stateQueue ->
    pinput (pindexFrom0 nodeIdx refs) $ \_ node ->
      pnodeInfo stateQueue (pconstant "MBLC") 4 node $ \_ _ blockName payload _ _ ->
        pnodeKey 4 blockName #== pnodeKey 4 name
          #&& plet
            (pcaseInt rootDomain [6, 6, 6, 6, 7, 5])
            ( \gap ->
                pnonEmpty (pdropList # (rootDomain + 2) # pconstrFields (pat 0 (pconstrFields payload))) $ \rootD afterRoot ->
                  plet (pasInt # pat 0 (pdropList # gap # afterRoot)) $ \count ->
                    0 #< count
                      #&& pinvert (phasRoot #== pconstant emptyMerkleTreeRoot)
                      #&& pasByteStr # rootD #== pcommitCountedRootHash # rootDomain # phasRoot # count
            )

pverifyDomainMembership ::
  Env ->
  Term
    s
    ( PByteString
        :--> PBuiltinList PData
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PByteString
        :--> PInteger
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PBool
    )
pverifyDomainMembership env = phoistAcyclic $ plam $ \hub refs redeemers threadName rootDomain hubIdxD nodeIdxD keyD valHashD rootD membershipByHashD ->
  plet (pasByteStr # rootD) $ \root ->
    pauthHeaderForRootDomain
      # hub
      # refs
      # (pasInt # hubIdxD)
      # (pasInt # nodeIdxD)
      # threadName
      # rootDomain
      # root
      #&& pverifyMembershipByHashCarried
        env
        membershipByHashD
        root
        (pasByteStr # keyD)
        (pasByteStr # valHashD)
        redeemers

pconcatRawChunks :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PByteString)
pconcatRawChunks = phoistAcyclic $ plam $ \refs ->
  pfix $ \self -> plam $ \indices ->
    pnonEmpty indices $ \idxD more ->
      plet (prawCarriageBytes refs (pasInt # idxD)) $ \chunk ->
        pcaseList more chunk (\_ _ -> chunk <> self # more)

-- | Map Arm-3 @domainTag@ (0..4) to @(HeaderV1 RootDomain, maxValidBytes)@.
-- 0: deposits (domain 3, hdr 5/12, 16,384 B hard L1 maxTxSize bound)
-- 1: withdrawals (domain 0, hdr 2/9, 16,384 B hard L1 maxTxSize bound)
-- 2: forced (domain 1, hdr 3/10, 1,024 B)
-- 3: transition_trace (domain 4, hdr 6/14, 512 B)
-- 4: event_to_step (domain 5, hdr 7/13, 64 B)
pcountedDomainInfo :: Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pcountedDomainInfo domainTag k =
  plet
    ( pcaseInt
        domainTag
        [ pconstant depositsRootDomain
        , pconstant withdrawalsRootDomain
        , pconstant forcedTransactionsV1RootDomain
        , pconstant transitionTraceRootDomain
        , pconstant eventToStepRootDomain
        ]
    )
    $ \rootDomain ->
      plet (pcaseInt domainTag [16_384, 16_384, 1_024, 512, 64]) $ \maxValid ->
        k rootDomain maxValid

{- | @da_hash_preimage/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@.

Supports four @Continue@ arms:

* Arm 0 (@NativeTxInclusionArgs@): standard inline leaf via @phas@.
* Arm 1 (@OversizedLeafChunks@): membership by @val_hash@ plus concatenation of
  raw reference-input chunks; leaves exceeding 'maxValidSourceLeafBytes' emit
  Verdict 0 directly without scanning.
* Arm 2 (@OversizedLeafBlake2b@): resumable multi-hop Blake2b-256 self-loop for
  arbitrarily large (> 592 B) committed @transactions_root@ leaves; finishes to
  @step_02@ with Verdict 0 once the streamed digest equals @val_hash@.
* Arm 3 (@MalformedCountedRootLeaf@): NIFP-08 + malformed @OperatorVerdictV1@
  adjudicator for the 5 non-@transactions_root@ counted header tries
  (@domainTag@ 0: deposits, 1: withdrawals, 2: forced, 3: transition_trace,
  4: event_to_step):
  - @subArm 0@ (bounded/chunked): concatenates ref-input chunks, verifies
    @blake2b_256 == val_hash@, convicts with Verdict 0 if @len > maxValidBytes@,
    fails 'pdeserialise', is non-canonical Data CBOR, or fails the domain's
    minimal outer schema check.
  - @subArm 1@ (streaming Blake2b-256): proves @len > maxValidBytes@ for
    arbitrarily large leaves (reusing Arm 2's @Constr 1@ self-loop state),
    finishing to @step_02@ with Verdict 0.
-}
daHashPreimageStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
daHashPreimageStep01 env = plam $ \next threadPolicy hub ->
  classicStep threadPolicy [txReferenceInputs] $ \args continue ->
    pconstr args $ \argTag argFields ->
      pnonEmpty argFields $ \inIdxD afterIn ->
        pnonEmpty afterIn $ \outIdxD restArgs ->
          continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
            plet (pasByteStr # next) $ \nextScriptHash ->
              plet
                ( plam $ \valHashD totalLenD cv0 cur0 batchBytes ->
                    plet (pasInt # totalLenD) $ \totalLen ->
                      pblake2b256CompressBlocks cv0 cur0 totalLen batchBytes $ \nextCv nextCur ->
                        pif
                          (nextCur #== totalLen)
                          ( pguard (psliceBS # 0 # 32 # nextCv #== pasByteStr # valHashD) $
                              move.nextHash #== nextScriptHash
                                #&& move.nextState #== pconstant (Constr 0 [Constr 0 []])
                          )
                          ( move.nextHash #== move.thread.ownHash
                              #&& move.nextState #== pconstrOf 1 [valHashD, pB nextCv, pI nextCur, totalLenD]
                          )
                )
                $ \runBatch ->
                  plet
                    ( plam $ \optFields batchBytesD ->
                        pconstr (pat 0 optFields) $ \stTag stFields ->
                          pguard (stTag #== 1) $
                            pfieldsN 4 stFields $ \case
                              [valHashD, cvD, curD, totalLenD] -> \_ ->
                                runBatch # valHashD # totalLenD # (pasByteStr # cvD) # (pasInt # curD) # (pasByteStr # batchBytesD)
                              _ -> \_ -> perror
                    )
                    $ \stepBatch ->
                      pcaseInt
                        argTag
                        [ -- 0: NativeTxInclusionArgs { .. }
                          pfieldsN 6 restArgs $ \case
                            [hubIdxD, nodeIdxD, txIdD, leafValD, rootD, proof] -> \_ ->
                              pguard (pisNone # move.thread.state) $
                                plet (pasByteStr # txIdD) $ \committedTxId ->
                                  plet (pasByteStr # leafValD) $ \committedLeafValue ->
                                    plet (pasByteStr # rootD) $ \root ->
                                      pauthHeaderForRootDomain
                                        # (pasByteStr # hub)
                                        # (pasList # move.field txReferenceInputs)
                                        # (pasInt # hubIdxD)
                                        # (pasInt # nodeIdxD)
                                        # move.thread.name
                                        # pconstant transactionsV1RootDomain
                                        # root
                                        #&& pphasMembershipRaw env root committedTxId committedLeafValue proof (pasMap # move.field txRedeemers)
                                        #&& move.nextHash #== nextScriptHash
                                        #&& plet
                                          (padjudicateCommittedSourceLeaf # committedTxId # committedLeafValue)
                                          (\verdict -> move.nextState #== pconstrOf 0 [pforgetData (pconstrBuiltin # verdict # pcon PNil)])
                            _ -> \_ -> perror
                        , -- 1: OversizedLeafChunks { .. }
                          pfieldsN 7 restArgs $ \case
                            [hubIdxD, nodeIdxD, txIdD, valHashD, rootD, membershipByHashD, chunkRefIndicesD] -> \_ ->
                              pguard (pisNone # move.thread.state) $
                                pguard (move.nextHash #== nextScriptHash) $
                                  pguard
                                    ( pverifyDomainMembership env
                                        # (pasByteStr # hub)
                                        # (pasList # move.field txReferenceInputs)
                                        # (pasMap # move.field txRedeemers)
                                        # move.thread.name
                                        # pconstant transactionsV1RootDomain
                                        # hubIdxD
                                        # nodeIdxD
                                        # txIdD
                                        # valHashD
                                        # rootD
                                        # membershipByHashD
                                    )
                                    $ plet (pconcatRawChunks # (pasList # move.field txReferenceInputs) # (pasList # chunkRefIndicesD))
                                    $ \fullBytes ->
                                      pguard (pblake2b_256 # fullBytes #== pasByteStr # valHashD) $
                                        plet
                                          ( pif
                                              (pconstant maxValidSourceLeafBytes #< plengthBS # fullBytes)
                                              0
                                              (padjudicateCommittedSourceLeaf # (pasByteStr # txIdD) # fullBytes)
                                          )
                                          (\verdict -> move.nextState #== pconstrOf 0 [pforgetData (pconstrBuiltin # verdict # pcon PNil)])
                            _ -> \_ -> perror
                        , -- 2: OversizedLeafBlake2b (Start on None, Step on Some(Constr 1 [..]))
                          pconstr move.thread.state $ \optTag optFields ->
                            pcaseInt
                              optTag
                              [ -- 0: Some(Constr 1 [valHash, cv, cursor, totalLength]) -> Step
                                pnonEmpty restArgs $ \batchBytesD _ ->
                                  stepBatch # optFields # batchBytesD
                              , -- 1: None -> Start
                                pfieldsN 8 restArgs $ \case
                                  [hubIdxD, nodeIdxD, txIdD, valHashD, rootD, membershipByHashD, totalLenD, batchBytesD] -> \_ ->
                                    pguard (pconstant maxValidSourceLeafBytes #< (pasInt # totalLenD)) $
                                      pguard
                                        ( pverifyDomainMembership env
                                            # (pasByteStr # hub)
                                            # (pasList # move.field txReferenceInputs)
                                            # (pasMap # move.field txRedeemers)
                                            # move.thread.name
                                            # pconstant transactionsV1RootDomain
                                            # hubIdxD
                                            # nodeIdxD
                                            # txIdD
                                            # valHashD
                                            # rootD
                                            # membershipByHashD
                                        )
                                        $ runBatch # valHashD # totalLenD # pconstant initialChaining256 # 0 # (pasByteStr # batchBytesD)
                                  _ -> \_ -> perror
                              ]
                        , -- 3: MalformedCountedRootLeaf { subArm, .. }
                          pnonEmpty restArgs $ \subArmD afterSubArm ->
                            pcaseInt
                              (pasInt # subArmD)
                              [ -- subArm 0: bounded/chunked leaf on None -> Verdict 0
                                pfieldsN 8 afterSubArm $ \case
                                  [domainTagD, hubIdxD, nodeIdxD, keyD, valHashD, rootD, membershipByHashD, chunkRefIndicesD] -> \_ ->
                                    pguard (pisNone # move.thread.state) $
                                      pguard (move.nextHash #== nextScriptHash #&& move.nextState #== pconstant (Constr 0 [Constr 0 []])) $
                                        plet (pasInt # domainTagD) $ \domainTag ->
                                          pcountedDomainInfo domainTag $ \rootDomain maxValid ->
                                            pguard
                                              ( pverifyDomainMembership env
                                                  # (pasByteStr # hub)
                                                  # (pasList # move.field txReferenceInputs)
                                                  # (pasMap # move.field txRedeemers)
                                                  # move.thread.name
                                                  # rootDomain
                                                  # hubIdxD
                                                  # nodeIdxD
                                                  # keyD
                                                  # valHashD
                                                  # rootD
                                                  # membershipByHashD
                                              )
                                              $ plet (pconcatRawChunks # (pasList # move.field txReferenceInputs) # (pasList # chunkRefIndicesD))
                                              $ \fullBytes ->
                                                pguard (pblake2b_256 # fullBytes #== pasByteStr # valHashD) $
                                                  maxValid #< plengthBS # fullBytes
                                                    #|| pmatch
                                                      (pdeserialise # fullBytes)
                                                      ( \case
                                                          PNothing -> pconstant True
                                                          PJust valData ->
                                                            pinvert (pserialiseData # valData #== fullBytes #&& pisValidCountedRootLeaf # domainTag # valData)
                                                      )
                                  _ -> \_ -> perror
                              , -- subArm 1: streaming Blake2b-256 oversized leaf (Start on None, Step on Some(Constr 1 [..]))
                                pconstr move.thread.state $ \optTag optFields ->
                                  pcaseInt
                                    optTag
                                    [ -- 0: Some(Constr 1 [valHash, cv, cur, totalLen]) -> Step
                                      pnonEmpty afterSubArm $ \batchBytesD _ ->
                                        stepBatch # optFields # batchBytesD
                                    , -- 1: None -> Start
                                      pfieldsN 9 afterSubArm $ \case
                                        [domainTagD, hubIdxD, nodeIdxD, keyD, valHashD, rootD, membershipByHashD, totalLenD, batchBytesD] -> \_ ->
                                          plet (pasInt # domainTagD) $ \domainTag ->
                                            pcountedDomainInfo domainTag $ \rootDomain maxValid ->
                                              pguard (maxValid #< pasInt # totalLenD) $
                                                pguard
                                                  ( pverifyDomainMembership env
                                                      # (pasByteStr # hub)
                                                      # (pasList # move.field txReferenceInputs)
                                                      # (pasMap # move.field txRedeemers)
                                                      # move.thread.name
                                                      # rootDomain
                                                      # hubIdxD
                                                      # nodeIdxD
                                                      # keyD
                                                      # valHashD
                                                      # rootD
                                                      # membershipByHashD
                                                  )
                                                  $ runBatch # valHashD # totalLenD # pconstant initialChaining256 # 0 # (pasByteStr # batchBytesD)
                                        _ -> \_ -> perror
                                    ]
                              , -- subArm 2: ref-input inline Data leaf (zero UPLC CBOR parse) -> Verdict 0
                                pfieldsN 8 afterSubArm $ \case
                                  [domainTagD, hubIdxD, nodeIdxD, keyD, valHashD, rootD, membershipByHashD, dataRefIdxD] -> \_ ->
                                    pguard (pisNone # move.thread.state) $
                                      pguard (move.nextHash #== nextScriptHash #&& move.nextState #== pconstant (Constr 0 [Constr 0 []])) $
                                        plet (pasInt # domainTagD) $ \domainTag ->
                                          pcountedDomainInfo domainTag $ \rootDomain _ ->
                                            plet (pasList # move.field txReferenceInputs) $ \refs ->
                                              pguard
                                                ( pverifyDomainMembership env
                                                    # (pasByteStr # hub)
                                                    # refs
                                                    # (pasMap # move.field txRedeemers)
                                                    # move.thread.name
                                                    # rootDomain
                                                    # hubIdxD
                                                    # nodeIdxD
                                                    # keyD
                                                    # valHashD
                                                    # rootD
                                                    # membershipByHashD
                                                )
                                                $ pinput (pindexFrom0 (pasInt # dataRefIdxD) refs)
                                                $ \_ refOut ->
                                                  poutput refOut $ \_ _ datumD _ ->
                                                    plet (pinlineDatum datumD) $ \valData ->
                                                      pblake2b_256 # (pserialiseData # valData) #== pasByteStr # valHashD
                                                        #&& pinvert (pisValidCountedRootLeaf # domainTag # valData)
                                  _ -> \_ -> perror
                              ]
                        ]

-- Total adjudication ----------------------------------------------------------

{- | Verdict tag of @rule.adjudicate_committed_source_leaf_v1@:
@0@ @MalformedSource@, @1@ @KeyMismatch@, @2@ @MalformedProofSource@,
@3@ @DerivedIdMismatch@, @4@ @NoViolation@.
-}
padjudicateCommittedSourceLeaf :: Term s (PByteString :--> PByteString :--> PInteger)
padjudicateCommittedSourceLeaf = phoistAcyclic $ plam $ \committedTxId leafBytes ->
  plet (plengthBS # leafBytes) $ \len ->
    pif
      (42 #<= len #&& psliceBS # 0 # 5 # leafBytes #== pconstant "\xd8\x79\x9f\x58\x20" #&& psliceBS # 37 # 3 # leafBytes #== pconstant "\xd8\x79\x9f")
      ( pmatch (preadDataBytes # leafBytes # len # 40) $ \case
          PNoBytes -> 0
          PReadBytes compact afterCompact ->
            pmatch (preadDataBytes # leafBytes # len # afterCompact) $ \case
              PNoBytes -> 0
              PReadBytes witnessSet afterWitness ->
                pmatch (preadDataBytes # leafBytes # len # afterWitness) $ \case
                  PNoBytes -> 0
                  PReadBytes lengths end ->
                    pif
                      (end + 2 #== len #&& psliceBS # end # 2 # leafBytes #== pconstant "\xff\xff")
                      ( plet (psliceBS # 5 # 32 # leafBytes) $ \embeddedTxId ->
                          pif
                            (embeddedTxId #== committedTxId)
                            ( pmatch (pinspectCompact # compact) $ \case
                                PBadCompact -> 2
                                PGoodCompact derivedTxId witnessSetHash ->
                                  pif
                                    ( pisCanonicalWitnessSet # witnessSet
                                        #&& pblake2b_256 # witnessSet #== witnessSetHash
                                        #&& pisCanonicalFieldLengths # lengths
                                    )
                                    (pif (derivedTxId #== embeddedTxId) 4 3)
                                    2
                            )
                            1
                      )
                      0
      )
      0

-- Canonical Plutus Data ByteString reader -------------------------------------

data PReadBytes (s :: S) = PReadBytes (Term s PByteString) (Term s PInteger) | PNoBytes
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PReadBytes instance PlutusType PReadBytes

{- | Reads one canonical Plutus @serialiseData (B bs)@ starting at @off@ within
@bs@ of length @len@: definite @0..64@ bytes (@0x40..0x57@ or @0x58 n@ for
@24 <= n <= 64@), or indefinite @0x5f@ with @k >= 1@ 64-byte chunks followed by
either @0xff@ (only when @k >= 2@) or one final @1..63@-byte definite chunk and
@0xff@.
-}
preadDataBytes :: Term s (PByteString :--> PInteger :--> PInteger :--> PReadBytes)
preadDataBytes = phoistAcyclic $ plam $ \bs len off ->
  pif
    (off #< len)
    ( plet (pbyteAt bs off) $ \b0 ->
        pif
          (b0 #== 0x5f)
          (preadFirstChunk # bs # len # (off + 1))
          (preadDefiniteAtMost64 # bs # len # off # b0)
    )
    (pcon PNoBytes)

preadDefiniteAtMost64 :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PReadBytes)
preadDefiniteAtMost64 = phoistAcyclic $ plam $ \bs len off b0 ->
  pif
    (0x40 #<= b0 #&& b0 #<= 0x57)
    ( plet (b0 - 0x40) $ \n ->
        plet (off + 1 + n) $ \next ->
          pif (next #<= len) (pcon (PReadBytes (psliceBS # (off + 1) # n # bs) next)) (pcon PNoBytes)
    )
    ( pif
        (b0 #== 0x58 #&& off + 1 #< len)
        ( plet (pbyteAt bs (off + 1)) $ \n ->
            plet (off + 2 + n) $ \next ->
              pif (24 #<= n #&& n #<= 64 #&& next #<= len) (pcon (PReadBytes (psliceBS # (off + 2) # n # bs) next)) (pcon PNoBytes)
        )
        (pcon PNoBytes)
    )

-- | First chunk after @0x5f@ must be a full 64-byte chunk (@0x58 0x40 <64B>@).
preadFirstChunk :: Term s (PByteString :--> PInteger :--> PInteger :--> PReadBytes)
preadFirstChunk = phoistAcyclic $ plam $ \bs len off ->
  pif
    (off + 66 #< len #&& psliceBS # off # 2 # bs #== pconstant "\x58\x40")
    (preadMoreChunks # bs # len # (off + 66) # (psliceBS # (off + 2) # 64 # bs) # pconstant False)
    (pcon PNoBytes)

{- | Subsequent chunks after the first 64-byte chunk. @allowBreak@ is @False@
after only 1 chunk (since 64 bytes encodes definitely, not chunked) and @True@
from 2 chunks onward.
-}
preadMoreChunks :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PBool :--> PReadBytes)
preadMoreChunks = phoistAcyclic $ pfix $ \self -> plam $ \bs len off acc allowBreak ->
  pif
    (off #< len)
    ( plet (pbyteAt bs off) $ \b0 ->
        pif
          (b0 #== 0xff)
          (pif allowBreak (pcon (PReadBytes acc (off + 1))) (pcon PNoBytes))
          ( pif
              (b0 #== 0x58 #&& off + 1 #< len)
              ( plet (pbyteAt bs (off + 1)) $ \n ->
                  pif
                    (n #== 64)
                    ( plet (off + 66) $ \next ->
                        pif (next #< len) (self # bs # len # next # (acc <> psliceBS # (off + 2) # 64 # bs) # pconstant True) (pcon PNoBytes)
                    )
                    ( plet (off + 2 + n) $ \afterChunk ->
                        pif
                          (24 #<= n #&& n #< 64 #&& afterChunk #< len #&& pbyteAt bs afterChunk #== 0xff)
                          (pcon (PReadBytes (acc <> psliceBS # (off + 2) # n # bs) (afterChunk + 1)))
                          (pcon PNoBytes)
                    )
              )
              ( pif
                  (0x41 #<= b0 #&& b0 #<= 0x57)
                  ( plet (b0 - 0x40) $ \n ->
                      plet (off + 1 + n) $ \afterChunk ->
                        pif
                          (afterChunk #< len #&& pbyteAt bs afterChunk #== 0xff)
                          (pcon (PReadBytes (acc <> psliceBS # (off + 1) # n # bs) (afterChunk + 1)))
                          (pcon PNoBytes)
                  )
                  (pcon PNoBytes)
              )
          )
    )
    (pcon PNoBytes)

-- Canonical compact, witness-set and field-lengths inspectors -----------------

data PCompactInspection (s :: S) = PGoodCompact (Term s PByteString) (Term s PByteString) | PBadCompact
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PCompactInspection instance PlutusType PCompactInspection

phashTag :: Term s PByteString
phashTag = phoistAcyclic $ pconstant "\x58\x20"

phasHashAt :: Term s PByteString -> Term s PInteger -> Term s PBool
phasHashAt bs off = psliceBS # off # 2 # bs #== phashTag

-- | Reads a canonical validity bound: @-1@ (@0x20@) or canonical uint64.
preadBoundEnd :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
preadBoundEnd = phoistAcyclic $ plam $ \bs len off ->
  pif
    (off #< len)
    ( pif
        (pbyteAt bs off #== 0x20)
        (off + 1)
        ( pmatch (pheadAtMajor 0 bs off) $ \case
            PCborHeadV1 next _ -> next
            PNoCborHeadV1 -> -1
        )
    )
    (-1)

-- | @rule.inspect_compact_v1@.
pinspectCompact :: Term s (PByteString :--> PCompactInspection)
pinspectCompact = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    pif
      ( 314 #<= len
          #&& psliceBS # 0 # 3 # bs #== pconstant "\x84\x01\x8c"
          #&& phasHashAt bs 3
          #&& phasHashAt bs 37
          #&& phasHashAt bs 71
      )
      ( pmatch (pheadAtMajor 0 bs 105) $ \case
          PNoCborHeadV1 -> pcon PBadCompact
          PCborHeadV1 afterFee _ ->
            plet (preadBoundEnd # bs # len # afterFee) $ \afterStart ->
              pif
                (0 #<= afterStart)
                ( plet (preadBoundEnd # bs # len # afterStart) $ \afterEnd ->
                    pif
                      ( 0 #<= afterEnd
                          #&& afterEnd + 170 #< len
                          #&& phasHashAt bs afterEnd
                          #&& phasHashAt bs (afterEnd + 34)
                          #&& phasHashAt bs (afterEnd + 68)
                          #&& phasHashAt bs (afterEnd + 102)
                          -- NIFP-05: auxiliary_data_hash must equal blake2b_256(0xf6) (emptyNullHash).
                          #&& psliceBS # (afterEnd + 136) # 34 # bs #== pconstant ("\x58\x20" <> emptyScriptIntegrityHash)
                      )
                      ( plet (afterEnd + 170) $ \netOff ->
                          plet
                            ( plet (pbyteAt bs netOff) $ \nb ->
                                pif
                                  (nb #<= 1)
                                  (netOff + 1)
                                  (pif (nb #== 0x18 #&& netOff + 1 #< len #&& pbyteAt bs (netOff + 1) #== 0xff) (netOff + 2) (-1))
                            )
                            $ \bodyEnd ->
                              pif
                                ( 0 #<= bodyEnd
                                    #&& bodyEnd + 35 #== len
                                    #&& phasHashAt bs bodyEnd
                                    #&& pbyteAt bs (bodyEnd + 34) #<= 1
                                )
                                ( pcon
                                    ( PGoodCompact
                                        (pblake2b_256 # (pconstant "MidgardNativeTxBodyV1\x01" <> psliceBS # 2 # (bodyEnd - 2) # bs))
                                        (psliceBS # (bodyEnd + 2) # 32 # bs)
                                    )
                                )
                                (pcon PBadCompact)
                      )
                      (pcon PBadCompact)
                )
                (pcon PBadCompact)
      )
      (pcon PBadCompact)

-- | @rule.witness_set_is_canonical_v1@: @0x83@ followed by three 32-byte hashes.
pisCanonicalWitnessSet :: Term s (PByteString :--> PBool)
pisCanonicalWitnessSet = phoistAcyclic $ plam $ \bs ->
  plengthBS # bs #== 103
    #&& pbyteAt bs 0 #== 0x83
    #&& phasHashAt bs 1
    #&& phasHashAt bs 35
    #&& phasHashAt bs 69

-- | @rule.field_lengths_are_canonical_v1@: @0x89@ followed by 9 canonical uint64s.
pisCanonicalFieldLengths :: Term s (PByteString :--> PBool)
pisCanonicalFieldLengths = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    10 #<= len
      #&& pbyteAt bs 0 #== 0x89
      #&& (pcheckUints # bs # len # 1 # 9)

pcheckUints :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PBool)
pcheckUints = phoistAcyclic $ pfix $ \self -> plam $ \bs len off remCount ->
  pif
    (remCount #== 0)
    (off #== len)
    ( pmatch (pheadAtMajor 0 bs off) $ \case
        PCborHeadV1 next val ->
          val #<= pconstant maxTransactionAggregateFieldBytes
            #&& self # bs # len # next # (remCount - 1)
        PNoCborHeadV1 -> pconstant False
    )

-- Total schema checks for Arm 3 (NIFP-08 + malformed OperatorVerdictV1) -------

pchooseData5 :: Term s (PData :--> a :--> a :--> a :--> a :--> a :--> a)
pchooseData5 = pforce (punsafeBuiltin PLC.ChooseData)

pisDataConstr, pisDataList, pisDataInt, pisDataBytes :: Term s PData -> Term s PBool
pisDataConstr d = pchooseData5 # d # pconstant True # pconstant False # pconstant False # pconstant False # pconstant False
pisDataList d = pchooseData5 # d # pconstant False # pconstant False # pconstant True # pconstant False # pconstant False
pisDataInt d = pchooseData5 # d # pconstant False # pconstant False # pconstant False # pconstant True # pconstant False
pisDataBytes d = pchooseData5 # d # pconstant False # pconstant False # pconstant False # pconstant False # pconstant True

pisConstrWith :: Term s PData -> (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PBool) -> Term s PBool
pisConstrWith d k = pisDataConstr d #&& pconstr d k

pisBytesLen :: Term s PData -> Term s PInteger -> Term s PBool
pisBytesLen d n = pisDataBytes d #&& plengthBS # (pasByteStr # d) #== n

pisNonNegInt :: Term s PData -> Term s PBool
pisNonNegInt d = pisDataInt d #&& 0 #<= pasInt # d

phasLen :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
phasLen = phoistAcyclic $ pfix $ \self -> plam $ \n xs ->
  pcaseList xs (n #== 0) (\_ rest -> 0 #< n #&& self # (n - 1) # rest)

pallIntWithLen :: Term s (PInteger :--> PBuiltinList PData :--> PBool)
pallIntWithLen = phoistAcyclic $ pfix $ \self -> plam $ \n xs ->
  pcaseList xs (n #== 0) (\x rest -> 0 #< n #&& pisDataInt x #&& self # (n - 1) # rest)

-- | Exact field arity of each of the 49 @RejectionReasonV1@ constructors (0..48).
reasonArityTable :: BS.ByteString
reasonArityTable
  | BS.length t == 49 = t
  | otherwise = error "49 rejection reason arities"
  where
    arityOf :: Integer -> Word8
    arityOf r
      | r `elem` [2, 4, 5, 6, 14, 15, 17, 39, 46] = 0
      | r `elem` [1, 18, 19, 20, 21, 22, 31, 32, 35, 36, 37, 38, 40, 41, 42, 43] = 2
      | r == 3 = 4
      | r == 48 = 3
      | otherwise = 1
    t = BS.pack (arityOf <$> [0 .. 48])

-- | Total minimal canonical outer schema check for the 5 non-transactions
-- counted header tries (@domainTag@ 0..4). Never fails on malformed @PData@.
pisValidCountedRootLeaf :: Term s (PInteger :--> PData :--> PBool)
pisValidCountedRootLeaf = phoistAcyclic $ plam $ \domainTag valData ->
  pisConstrWith valData $ \tag fs ->
    tag #== 0
      #&& pcaseInt
        domainTag
        [ -- 0: DepositInfo = Constr 0 [l2_address, l2_network_id, l2_datum]
          pcaseList fs (pconstant False) $ \addrD r1 ->
            pcaseList r1 (pconstant False) $ \netD r2 ->
              pcaseList r2 (pconstant False) $ \datD r3 ->
                pisEmpty r3
                  #&& pisConstrWith addrD (\aTag aFs -> aTag #== 0 #&& phasLen # 2 # aFs)
                  #&& pisDataInt netD
                  #&& plet (pasInt # netD) (\n -> n #== 0 #|| n #== 1)
                  #&& pisConstrWith datD (\oTag oFs -> pif (oTag #== 0) (phasLen # 1 # oFs) (oTag #== 1 #&& pisEmpty oFs))
        , -- 1: WithdrawalInfo = Constr 0 [body, signature, validity]
          pcaseList fs (pconstant False) $ \bodyD r1 ->
            pcaseList r1 (pconstant False) $ \sigD r2 ->
              pcaseList r2 (pconstant False) $ \valD r3 ->
                pisEmpty r3
                  #&& pisConstrWith bodyD (\bTag bFs -> bTag #== 0 #&& phasLen # 5 # bFs)
                  #&& pisDataList sigD
                  #&& pcaseList
                    (pasList # sigD)
                    (pconstant False)
                    (\vk s1 -> pisDataBytes vk #&& pcaseList s1 (pconstant False) (\sg s2 -> pisDataBytes sg #&& pisEmpty s2))
                  #&& pisConstrWith
                    valD
                    ( \vTag vFs ->
                        0 #<= vTag
                          #&& vTag #<= 7
                          #&& pif
                            (vTag #== 2)
                            (pcaseList vFs (pconstant False) $ \txD rest -> pisEmpty rest #&& pisBytesLen txD 32)
                            (pisEmpty vFs)
                    )
        , -- 2: ForcedInclusionTxV1 = Constr 0 [B(32), Constr 0 [B, B, B], OperatorVerdictV1]
          pcaseList fs (pconstant False) $ \txD r1 ->
            pcaseList r1 (pconstant False) $ \srcD r2 ->
              pcaseList r2 (pconstant False) $ \verD r3 ->
                pisEmpty r3
                  #&& pisBytesLen txD 32
                  #&& pisConstrWith
                    srcD
                    ( \sTag sFs ->
                        sTag #== 0
                          #&& pcaseList sFs (pconstant False)
                            ( \b0 s1 ->
                                pisDataBytes b0
                                  #&& pcaseList s1 (pconstant False)
                                    ( \b1 s2 ->
                                        pisDataBytes b1
                                          #&& pcaseList s2 (pconstant False) (\b2 s3 -> pisDataBytes b2 #&& pisEmpty s3)
                                    )
                            )
                    )
                  #&& pisConstrWith
                    verD
                    ( \vTag vFs ->
                        pif
                          (vTag #== 0)
                          (pisEmpty vFs)
                          ( vTag #== 1
                              #&& pcaseList vFs (pconstant False)
                                ( \reasonD moreV ->
                                    pisEmpty moreV
                                      #&& pisConstrWith
                                        reasonD
                                        ( \rTag rFs ->
                                            0 #<= rTag
                                              #&& rTag #<= 48
                                              #&& pallIntWithLen # (pbyteAt (pconstant reasonArityTable) rTag) # rFs
                                              #&& ( rTag #/= 48
                                                      #|| pcaseList rFs (pconstant False) (\kD _ -> plet (pasInt # kD) (\k -> k #== 0 #|| k #== 1))
                                                  )
                                        )
                                )
                          )
                    )
        , -- 3: TransitionStepV1 = Constr 0 [I 1, I stepIdx, eventKey, phase, B(32), B(32), I preFees, I postFees]
          pcaseList fs (pconstant False) $ \verD r1 ->
            pcaseList r1 (pconstant False) $ \idxD r2 ->
              pcaseList r2 (pconstant False) $ \evKeyD r3 ->
                pcaseList r3 (pconstant False) $ \phaseD r4 ->
                  pcaseList r4 (pconstant False) $ \preD r5 ->
                    pcaseList r5 (pconstant False) $ \postD r6 ->
                      pcaseList r6 (pconstant False) $ \preFD r7 ->
                        pcaseList r7 (pconstant False) $ \postFD r8 ->
                          pisEmpty r8
                            #&& pisDataInt verD
                            #&& pasInt # verD #== 1
                            #&& pisNonNegInt idxD
                            #&& pisConstrWith
                              evKeyD
                              ( \kTag kFs ->
                                  0 #<= kTag
                                    #&& kTag #<= 3
                                    #&& pcaseList kFs (pconstant False)
                                      ( \kf kRest ->
                                          pisEmpty kRest
                                            #&& pif (kTag #== 2) (pisBytesLen kf 32) (pisConstrWith kf (\oTag oFs -> oTag #== 0 #&& phasLen # 2 # oFs))
                                      )
                                    #&& pisConstrWith phaseD (\pTag pFs -> pTag #== kTag #&& pisEmpty pFs)
                              )
                            #&& pisBytesLen preD 32
                            #&& pisBytesLen postD 32
                            #&& pisNonNegInt preFD
                            #&& pisNonNegInt postFD
        , -- 4: EventToStepValue = Constr 0 [I stepIdx, phase]
          pcaseList fs (pconstant False) $ \idxD r1 ->
            pcaseList r1 (pconstant False) $ \phaseD r2 ->
              pisEmpty r2
                #&& pisNonNegInt idxD
                #&& pisConstrWith phaseD (\pTag pFs -> 0 #<= pTag #&& pTag #<= 3 #&& pisEmpty pFs)
        ]
