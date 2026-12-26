{-# LANGUAGE DuplicateRecordFields #-}

{- | Delegated and carried MPF inclusion helpers for fault-proof steps:

* @onchain/aiken/lib/midgard/fraud-proofs/chunked-inclusion-v1.ak@
  ('absentValueHash', 'pdelegatedChunkMembership', 'pdelegatedChunkNonMembership')
* @onchain/aiken/lib/midgard/fraud-proofs/counted-membership-carriage-v1.ak@
  ('pverifyCarriedCountedMembershipV1', 'pverifyCarriedCountedMembershipV1Of')
* @onchain/aiken/lib/midgard/fraud-proofs/source-carriage-v1.ak@
  ('pcarriageCompactCborV1', 'pverifiedSourceCompactCbor')
* The unlanded helpers of @onchain/aiken/lib/midgard/fraud-proofs/common.ak@:
  'pphasMembershipRaw', 'pverifyMembershipCarried',
  'pverifyNonMembershipCarried', 'pverifyNativeTxInStateQueueNode',
  'pdirectNativeTxStep', 'pdirectNativeTxContinue', 'pcommittedLeafStep', and
  'pcommittedLeafContinue'.
-}
module Midgard.FaultProof.Inclusion (
  -- * @chunked_inclusion_v1@
  absentValueHash,
  pabsentValueHash,
  pdelegatedChunkMembership,
  pdelegatedChunkNonMembership,

  -- * @common@ membership & non-membership carriage
  pphasMembershipRaw,
  pverifyMembershipCarried,
  pverifyMembershipByHashCarried,
  pverifyNonMembershipCarried,

  -- * @counted_membership_carriage_v1@
  pverifyCarriedCountedMembershipV1,
  pverifyCarriedCountedMembershipV1Of,

  -- * @source_carriage_v1@
  pcarriageCompactCborV1,
  pverifiedSourceCompactCbor,

  -- * @common@ native-tx & committed-leaf step helpers
  CommittedLeafMove (..),
  pblockHeader,
  pverifyNativeTxInStateQueueNode,
  pdirectNativeTxStep,
  pdirectNativeTxContinue,
  pcommittedLeafStep,
  pcommittedLeafContinue,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Env (Env (..))
import Midgard.FaultProof.NativeTx (NativeTxMove (..), pcountedRoot, pexcludesNonMembership, transactionsV1RootDomain)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Context (pindexFrom0, pinput, prewardingRedeemer, txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pfieldsN, pguard, pinvert, pnoMore, pnonEmpty, (#&&))
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Midgard.Lib.Mpf (Collapse (Never), emptyMerkleTreeRoot, pcombine, psuffix, pwalk)
import Midgard.Lib.NativeTx.Codec (pbytesAre)
import Midgard.Lib.NativeTx.Compact (TxCompactView)
import Midgard.Lib.NativeTx.Compact.Source (pverifyNativeTxProofSourceV1)
import Midgard.Lib.NativeTx.SerialisedData (pdataBytes)
import Midgard.Lib.TransitionTrace (pcommitCountedRootHash, pcommitCountedRootHashOf)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- chunked_inclusion_v1 --------------------------------------------------------

-- | @chunked_inclusion_v1.absent_value_hash@: 32 zero bytes.
absentValueHash :: ByteString
absentValueHash = BS.replicate 32 0

-- | 'absentValueHash' as a hoisted Plutarch constant.
pabsentValueHash :: Term s PByteString
pabsentValueHash = phoistAcyclic $ pconstant absentValueHash

{- | Shared claim checker for 'pdelegatedChunkMembership' (@absent = False@)
and 'pdelegatedChunkNonMembership' (@absent = True@). Fails if the verifier
withdrawal is absent or its redeemer is not a 5-field @ChunkedProofClaim@ with
a fieldless @Membership@ (0) or @NonMembership@ (1) mode constructor; returns
@False@ on a well-typed claim mismatch.
-}
pdelegatedChunkClaim ::
  Term
    s
    ( PBool
        :--> PByteString
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PData
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PBool
    )
pdelegatedChunkClaim = phoistAcyclic $ plam $ \absent verifier redeemers carriage root key valueHash ->
  pconstr (prewardingRedeemer # verifier # redeemers) $ \tag fields ->
    pguard (tag #== 0) $
      pfieldsN 5 fields $ \case
        [mode, rootData, keyData, hashData, claimed] -> \rest ->
          pnoMore rest $
            pconstr mode (\modeTag modeFields -> pnoMore modeFields (pcaseInt modeTag [pinvert absent, absent]))
              #&& pasByteStr # rootData #== root
              #&& pasByteStr # keyData #== key
              #&& pasByteStr # hashData #== valueHash
              #&& claimed #== pat 0 (pconstrFields carriage)
        _ -> const perror

-- | @chunked_inclusion_v1.delegated_chunk_membership@.
pdelegatedChunkMembership ::
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
pdelegatedChunkMembership verifier redeemers carriage root key value =
  pdelegatedChunkClaim # pconstant False # verifier # redeemers # carriage # root # key # (pblake2b_256 # value)

-- | @chunked_inclusion_v1.delegated_chunk_non_membership@.
pdelegatedChunkNonMembership ::
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
pdelegatedChunkNonMembership verifier redeemers carriage root key =
  pdelegatedChunkClaim # pconstant True # verifier # redeemers # carriage # root # key # pabsentValueHash

-- common: membership & non-membership carriage --------------------------------

{- | @common/utils.plutarch_phas_raw@: the @phas@ withdrawal's redeemer is a
list whose first four elements are @root@, @key@, @value@ as bytes and @proof@
as equal @Data@. Returns @True@ on match and fails the script otherwise, as in
Aiken.
-}
pphasMembershipRaw ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pphasMembershipRaw env root key value proof redeemers =
  pnonEmpty (pasList # (prewardingRedeemer # pconstant env.phasValidatorHash # redeemers)) $ \rootData afterRoot ->
    pnonEmpty afterRoot $ \keyData afterKey ->
      pnonEmpty afterKey $ \valueData afterValue ->
        pnonEmpty afterValue $ \proofData _ ->
          pguard
            ( pasByteStr # rootData #== root
                #&& pasByteStr # keyData #== key
                #&& pasByteStr # valueData #== value
                #&& proofData #== proof
            )
            (pconstant True)

{- | @common.verify_membership_carried@: @RedeemerCarriedMembership@ (0)
verifies via @plutarch_phas_raw@ (fails on mismatch); @PublishedChunkMembership@
(1) verifies via @delegated_chunk_membership@.
-}
pverifyMembershipCarried ::
  Env ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pverifyMembershipCarried env carriage root key value redeemers =
  pconstr carriage $ \arm fields ->
    pcaseInt
      arm
      [ pphasMembershipRaw env root key value (pat 0 fields) redeemers
      , pdelegatedChunkMembership (pconstant env.mpfChunkedVerifyValidatorHash) redeemers (pat 0 fields) root key value
      ]

pverifyMembershipByHashInline ::
  Term s (PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
pverifyMembershipByHashInline = phoistAcyclic $ plam $ \root key valHash proof ->
  plengthBS # valHash #== 32
    #&& plet
      (pblake2b_256 # key)
      ( \path ->
          pwalk Never path (\odd q -> pcombine (psuffix path odd q) valHash) # pconstant False # 0 # proof
            #== root
      )

{- | MPF membership verification by pre-hashed value digest @valHash@ (32 bytes),
avoiding materialising an oversized leaf in a single redeemer:

* Tag 0 (@InlineProof(mpf_proof)@): single-pass inline 'pwalk' ('Never').
* Tag 1 (@PublishedChunkProof(carriage)@): delegated @mpf_chunked_verify@
  withdrawal via 'pdelegatedChunkClaim'.
-}
pverifyMembershipByHashCarried ::
  Env ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pverifyMembershipByHashCarried env carriage root key valHash redeemers =
  pconstr carriage $ \arm fields ->
    pcaseInt
      arm
      [ pverifyMembershipByHashInline # root # key # valHash # (pasList # pat 0 fields)
      , pdelegatedChunkClaim
          # pconstant False
          # pconstant env.mpfChunkedVerifyValidatorHash
          # redeemers
          # pat 0 fields
          # root
          # key
          # valHash
      ]

{- | @common.verify_non_membership_carried@: @RedeemerCarriedNonMembership@ (0)
verifies via @plutarch_pexcludes_raw@ (fails on mismatch);
@PublishedChunkNonMembership@ (1) verifies via @delegated_chunk_non_membership@.
-}
pverifyNonMembershipCarried ::
  Env ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pverifyNonMembershipCarried env carriage root key redeemers =
  pconstr carriage $ \arm fields ->
    pcaseInt
      arm
      [ pexcludesNonMembership env root key (pat 0 fields) redeemers
      , pdelegatedChunkNonMembership (pconstant env.mpfChunkedVerifyValidatorHash) redeemers (pat 0 fields) root key
      ]

-- counted_membership_carriage_v1 ----------------------------------------------

{- | @counted_membership_carriage_v1.verify_carried_counted_membership_v1@ for
a runtime @RootDomain@ tag (0..6). @witness@ is
@CarriedCountedMembershipV1 { phas_root, key, value, carriage }@. Short-circuits
before inspecting @redeemers@ when @expectedCount <= 0@, @phas_root@ is the
empty sentinel, or the counted-root digest does not match.
-}
pverifyCarriedCountedMembershipV1 ::
  Env ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pverifyCarriedCountedMembershipV1 env witness expectedDomain expectedRoot expectedCount keyBytes valueBytes redeemers =
  pats [0, 3] (pconstrFields witness) $ \case
    [phasRootData, carriage] ->
      0 #< expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pinvert (phasRoot #== pconstant emptyMerkleTreeRoot)
                #&& expectedRoot #== pcommitCountedRootHash # expectedDomain # phasRoot # expectedCount
                #&& pverifyMembershipCarried env carriage phasRoot keyBytes valueBytes redeemers
          )
    _ -> perror

{- | @counted_membership_carriage_v1.verify_carried_counted_membership_v1@ for
a compile-time @RootDomain@ tag (0..6).
-}
pverifyCarriedCountedMembershipV1Of ::
  Env ->
  Integer ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pverifyCarriedCountedMembershipV1Of env domain witness expectedRoot expectedCount keyBytes valueBytes redeemers =
  pats [0, 3] (pconstrFields witness) $ \case
    [phasRootData, carriage] ->
      0 #< expectedCount
        #&& plet (pasByteStr # phasRootData)
          ( \phasRoot ->
              pinvert (phasRoot #== pconstant emptyMerkleTreeRoot)
                #&& expectedRoot #== pcommitCountedRootHashOf domain # phasRoot # expectedCount
                #&& pverifyMembershipCarried env carriage phasRoot keyBytes valueBytes redeemers
          )
    _ -> perror

-- source_carriage_v1 ----------------------------------------------------------

{- | @source_carriage_v1.carriage_compact_cbor_v1@: extracts
@l2_transaction_source_cbor@ from either arm of @NativeTxInclusionCarriage@,
decodes it with 'pdecode' ('dataBound'), and reads @source.compact_cbor@ by
position. Matches Aiken on every valid or invalid CBOR payload.
-}
pcarriageCompactCborV1 :: Term s (PData :--> PByteString)
pcarriageCompactCborV1 = phoistAcyclic $ plam $ \carriage ->
  pconstr carriage $ \route carriageFields ->
    plet (pcaseInt route [pat 0 carriageFields, pat 0 carriageFields]) $ \args ->
      plet (pdecode # pconstant dataBound # (pasByteStr # pat 5 (pconstrFields args))) $ \value ->
        pasByteStr # pat 0 (pconstrFields (pat 1 (pconstrFields value)))

{- | Fast projection of @source.compact_cbor@ from an @l2_transaction_source_cbor@
bytestring already authenticated as a canonical @L2TransactionSourceV1@ leaf
(e.g. from @NativeTxMove.source@ after 'Midgard.FaultProof.NativeTx.nativeTxContinue'
or 'pdirectNativeTxContinue'). Reads the byte string directly at offset 40
without re-running the general CBOR Data decoder.
-}
pverifiedSourceCompactCbor :: Term s (PByteString :--> PByteString)
pverifiedSourceCompactCbor = phoistAcyclic $ plam $ \sourceBytes ->
  pmatch (pdataBytes # sourceBytes # 40) $ \(PPair compact _) -> compact

-- common: native-tx & committed-leaf step helpers -----------------------------

{- | What a @da-hash-preimage@-style step receives from 'pcommittedLeafStep' /
'pcommittedLeafContinue': the skeleton's 'Move', the disputed block's
@HeaderV1@ fields (bound, read by position), and the raw committed leaf
@(committedTxId, committedLeafValue)@ without running the source codec.
-}
data CommittedLeafMove s = CommittedLeafMove
  { move :: Move s
  , header :: Term s (PBuiltinList PData)
  , committedTxId :: Term s PByteString
  , committedLeafValue :: Term s PByteString
  }

{- | @common.authenticated_block_header@: authenticates the hub oracle and
state-queue block node against the thread token's 28-byte header hash, and
verifies that @transactions_phas_root@ hashes to @header.transactions_root@
under @TransactionsV1RootDomain@ and @header.l2_transaction_count@.
-}
pblockHeader ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  (Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pblockHeader hub refs hubIndex nodeIndex name root k =
  plet (phubStateQueue hub refs hubIndex) $ \stateQueue ->
    pinput (pindexFrom0 nodeIndex refs) $ \_ node ->
      pnodeInfo stateQueue (pconstant "MBLC") 4 node $ \_ _ blockName payload _ _ ->
        pguard (pnodeKey 4 blockName #== pnodeKey 4 name) $
          plet (pconstrFields (pat 0 (pconstrFields payload))) $ \header ->
            pats [4, 11] header $ \case
              [committedRoot, count] ->
                pguard (pcountedRoot transactionsV1RootDomain # root # (pasInt # count) #== pasByteStr # committedRoot) (k header)
              _ -> perror

{- | Canonical @L2TransactionSourceV1@ source check using landed K011
'pverifyNativeTxProofSourceV1'.
-}
pverifiedSource :: Term s PByteString -> Term s PByteString -> (TxCompactView s -> Term s r) -> Term s r
pverifiedSource txId source k =
  pguard (psliceBS # 0 # 40 # source #== (pconstant "\xd8\x79\x9f\x58\x20" <> txId <> pconstant "\xd8\x79\x9f")) $
    pmatch (pdataBytes # source # 40) $ \(PPair compact afterCompact) ->
      pmatch (pdataBytes # source # afterCompact) $ \(PPair witnessSet afterWitnessSet) ->
        pmatch (pdataBytes # source # afterWitnessSet) $ \(PPair lengths end) ->
          pguard (plengthBS # source #== end + 2 #&& pbytesAre source end "\xff\xff") $
            pverifyNativeTxProofSourceV1 txId compact witnessSet lengths (\view _ -> k view)

{- | @common.verify_native_tx_in_state_queue_node_with@: verifies the canonical
@L2TransactionSourceV1@ source leaf, authenticates the block header and raw
transactions root, runs @membershipCheck root txId source@, and hands the
header fields and verified compact view to @k@.
-}
pverifyNativeTxInStateQueueNode ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  (Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PBool) ->
  (Term s (PBuiltinList PData) -> TxCompactView s -> Term s r) ->
  Term s r
pverifyNativeTxInStateQueueNode txId source root threadName hub hubIndex nodeIndex refs membershipCheck k =
  pverifiedSource txId source $ \view ->
    pblockHeader hub refs hubIndex nodeIndex threadName root $ \header ->
      pguard (membershipCheck root txId source) (k header view)

{- | A step whose @Continue@ payload is @NativeTxInclusionArgs@ directly
(without @NativeTxInclusionCarriage@), verifying via @plutarch_phas_raw@.
-}
pdirectNativeTxStep ::
  Env ->
  Term s PData ->
  Term s PData ->
  [Integer] ->
  (NativeTxMove s -> Term s PBool) ->
  Term s PData ->
  Term s PUnit
pdirectNativeTxStep env threadPolicy hub reads family =
  classicStep threadPolicy (txReferenceInputs : reads) $ \args continue ->
    pdirectNativeTxContinue env hub args continue family

{- | @common.pass_native_tx_to_next_step@, for an arm of a 'classicStep'
callback whose payload is @NativeTxInclusionArgs@. The script must ask
'classicStep' for 'txReferenceInputs'.
-}
pdirectNativeTxContinue ::
  Env ->
  Term s PData ->
  Term s PData ->
  (Term s PInteger -> Term s PInteger -> (Move s -> Term s PBool) -> Term s PBool) ->
  (NativeTxMove s -> Term s PBool) ->
  Term s PBool
pdirectNativeTxContinue env hub args continue family =
  pats [0, 1, 2, 3, 4, 5, 6, 7] (pconstrFields args) $ \case
    [inputIndex, outputIndex, hubIndex, nodeIndex, txIdData, sourceData, rootData, proof] ->
      continue (pasInt # inputIndex) (pasInt # outputIndex) $ \move ->
        plet (pasByteStr # txIdData) $ \txId ->
          plet (pasByteStr # sourceData) $ \source ->
            plet (pasByteStr # rootData) $ \root ->
              pverifyNativeTxInStateQueueNode
                txId
                source
                root
                move.thread.name
                (pasByteStr # hub)
                (pasInt # hubIndex)
                (pasInt # nodeIndex)
                (pasList # move.field txReferenceInputs)
                (\r k v -> pphasMembershipRaw env r k v proof (pasMap # move.field txRedeemers))
                (\header view -> family NativeTxMove {move, header, txId, source, view})
    _ -> perror

{- | A step whose @Continue@ payload is @NativeTxInclusionArgs@ and whose
evidence is a raw committed transactions leaf without the source-codec
precondition (@common.pass_committed_transactions_leaf_to_next_step@).
-}
pcommittedLeafStep ::
  Env ->
  Term s PData ->
  Term s PData ->
  [Integer] ->
  (CommittedLeafMove s -> Term s PBool) ->
  Term s PData ->
  Term s PUnit
pcommittedLeafStep env threadPolicy hub reads family =
  classicStep threadPolicy (txReferenceInputs : reads) $ \args continue ->
    pcommittedLeafContinue env hub args continue family

{- | @common.pass_committed_transactions_leaf_to_next_step@, for an arm of a
'classicStep' callback. The script must ask 'classicStep' for 'txReferenceInputs'.
-}
pcommittedLeafContinue ::
  Env ->
  Term s PData ->
  Term s PData ->
  (Term s PInteger -> Term s PInteger -> (Move s -> Term s PBool) -> Term s PBool) ->
  (CommittedLeafMove s -> Term s PBool) ->
  Term s PBool
pcommittedLeafContinue env hub args continue family =
  pats [0, 1, 2, 3, 4, 5, 6, 7] (pconstrFields args) $ \case
    [inputIndex, outputIndex, hubIndex, nodeIndex, txIdData, leafValueData, rootData, proof] ->
      continue (pasInt # inputIndex) (pasInt # outputIndex) $ \move ->
        plet (pasByteStr # txIdData) $ \committedTxId ->
          plet (pasByteStr # leafValueData) $ \committedLeafValue ->
            plet (pasByteStr # rootData) $ \root ->
              pblockHeader
                (pasByteStr # hub)
                (pasList # move.field txReferenceInputs)
                (pasInt # hubIndex)
                (pasInt # nodeIndex)
                move.thread.name
                root
                $ \header ->
                  pphasMembershipRaw env root committedTxId committedLeafValue proof (pasMap # move.field txRedeemers)
                    #&& family CommittedLeafMove {move, header, committedTxId, committedLeafValue}
    _ -> perror
