{-# LANGUAGE DuplicateRecordFields #-}

{- | The first step of a fault proof whose evidence is a native transaction of
the disputed block: @pass_native_tx_to_next_step_carried@ of
@onchain/aiken/lib/midgard/fraud-proofs/common.ak@, with
@verify_native_tx_in_state_queue_node_with@, @authenticated_block_header@ and
the two membership routes (@plutarch_phas_raw@ and
@chunked_inclusion_v1.delegated_chunk_membership@).

The thread moves through 'classicStep'. The evidence is a
@NativeTxInclusionCarriage@: @RedeemerCarriedInclusion(args)@ (0) or
@PublishedChunkInclusion(args)@ (1), each args record carrying @input_index@,
@output_index@, @hub_ref_input_index@, @state_queue_node_ref_input_index@,
@native_tx_id@, @l2_transaction_source_cbor@ and @transactions_phas_root@,
then the membership proof (0) or the ordered chunk indices (1). The fields
are read by position (D1); only the last is read differently per route.

A script whose @Continue@ payload is the carriage is 'nativeTxStep'. One that
wraps the carriage in its own redeemer, or has other arms, calls
'nativeTxContinue' on that arm inside its own 'classicStep'.
-}
module Midgard.FaultProof.NativeTx (
  NativeTxMove (..),
  nativeTxStep,
  nativeTxContinue,
  nativeTxContinueWith,
  pblockHeader,
  pchallengedBlock,
  pchallengedBlockPayload,
  pcountedRoot,
  transactionsV1RootDomain,
  pexcludesNonMembership,
) where

import Midgard.Env (Env (..))
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (pindexFrom0, pinput, prewardingRedeemer, txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pfieldsN, pguard, pisEmpty, pnoMore, pnonEmpty, (#&&))
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.NativeTx.Codec (Bounds (AtMost), Major (Prefixed), TwoBytes (Converted), pbyteAt, pbytesAre, pcborHeadWith)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..), ValidationSourceKind (Normal), pcanonicalUintEndFrom, pdecodeNativeTxWitnessSetCompact, pverifyTxCompactCborV1Of)
import Midgard.Lib.NativeTx.SerialisedData (pdataBytes)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusTx.Builtins qualified as Builtins

{- | What the family's transition is given: the skeleton's 'Move', the fields
of the disputed block's @HeaderV1@ (bound, read by position), the native
transaction's id (@native_tx_id@, bound), the leaf value
(@l2_transaction_source_cbor@, bound) and its verified compact view.
-}
data NativeTxMove s = NativeTxMove
  { move :: Move s
  , blockTimeD :: Term s PData
  , header :: Term s (PBuiltinList PData)
  , txId :: Term s PByteString
  , source :: Term s PByteString
  , view :: TxCompactView s
  }

{- | A step whose @Continue@ payload is the carriage. Takes the profile, the
thread policy and hub oracle parameters, the further transaction fields the
family reads, and the family's transition.
-}
nativeTxStep :: Env -> Term s PData -> Term s PData -> [Integer] -> (NativeTxMove s -> Term s PBool) -> Term s PData -> Term s PUnit
nativeTxStep env threadPolicy hub reads family =
  classicStep threadPolicy (txReferenceInputs : reads) $ \carriage continue ->
    nativeTxContinue env hub carriage continue family

{- | @pass_native_tx_to_next_step_carried@, for an arm of a 'classicStep'
callback: takes the profile, the hub oracle parameter, the carriage, the
continuation the skeleton gave the callback, and the family's transition.
The script must ask 'classicStep' for 'txReferenceInputs'.
-}
nativeTxContinue ::
  Env ->
  Term s PData ->
  Term s PData ->
  (Term s PInteger -> Term s PInteger -> (Move s -> Term s PBool) -> Term s PBool) ->
  (NativeTxMove s -> Term s PBool) ->
  Term s PBool
nativeTxContinue env hub = nativeTxContinueWith (pchallengedBlock (pasByteStr # hub)) env

{- | Like 'nativeTxContinue', with a caller-supplied block-node opener so a
validator whose other arms also open the challenged block can share one
compiled closure across arms without penalizing single-arm validators.
-}
nativeTxContinueWith ::
  (Term s (PBuiltinList PData) -> Term s PInteger -> Term s PInteger -> Term s PByteString -> (Term s PData -> Term s PData -> Term s PBool) -> Term s PBool) ->
  Env ->
  Term s PData ->
  (Term s PInteger -> Term s PInteger -> (Move s -> Term s PBool) -> Term s PBool) ->
  (NativeTxMove s -> Term s PBool) ->
  Term s PBool
nativeTxContinueWith openBlock env carriage continue family =
  pconstr carriage $ \route carriageFields ->
    pats [0, 1, 2, 3, 4, 5, 6, 7] (pconstrFields (pat 0 carriageFields)) $ \case
      [inputIndex, outputIndex, hubIndex, nodeIndex, txIdData, sourceData, rootData, opening] ->
        continue (pasInt # inputIndex) (pasInt # outputIndex) $ \move ->
          plet (pasByteStr # txIdData) $ \txId ->
            plet (pasByteStr # sourceData) $ \source ->
              plet (pasByteStr # rootData) $ \root ->
                plet (pasList # move.field txReferenceInputs) $ \refs ->
                  let redeemers = pasMap # move.field txRedeemers
                      membership =
                        pcaseInt
                          route
                          [ pphasMembership env root txId source opening redeemers
                          , pchunkMembership env root txId source opening redeemers
                          ]
                   in pverifiedSource txId source $ \view ->
                        pblockHeaderWith openBlock refs (pasInt # hubIndex) (pasInt # nodeIndex) move.thread.name root $ \header blockTimeD ->
                          membership #&& family NativeTxMove {move, header, blockTimeD, txId, source, view}
      _ -> perror

-- The source ------------------------------------------------------------------

{- | @verify_native_tx_in_state_queue_node_with@ up to the block: the leaf
value is the canonical CBOR of @L2TransactionSourceV1 { tx_id,
NativeTxProofSourceV1 { compact_cbor, witness_set_compact_cbor,
field_preimage_lengths_cbor } }@ with that tx-id, and the proof source it
holds verifies (@verify_native_tx_proof_source_v1@).

Aiken decodes the leaf, casts it and requires it to re-serialise to the same
bytes. That accepts exactly the bytes @serialiseData@ gives for a value of
that shape, which is what is parsed here: @d8 79 9f@ (constructor 0, an
indefinite list), the 32-byte id as @58 20@, the inner record's head, three
byte strings as 'pdataBytes' reads them, two breaks, the end. An id of another
length fails Aiken's tx-id hash check and fails here.
-}
pverifiedSource :: Term s PByteString -> Term s PByteString -> (TxCompactView s -> Term s PBool) -> Term s PBool
pverifiedSource txId source k =
  pguard (psliceBS # 0 # 40 # source #== (pconstant "\xd8\x79\x9f\x58\x20" <> txId <> pconstant "\xd8\x79\x9f")) $
    pmatch (pdataBytes # source # 40) $ \(PPair compact afterCompact) ->
      pmatch (pdataBytes # source # afterCompact) $ \(PPair witnessSet afterWitnessSet) ->
        pmatch (pdataBytes # source # afterWitnessSet) $ \(PPair lengths end) ->
          pguard (plengthBS # source #== end + 2 #&& pbytesAre source end "\xff\xff") $
            pverifyTxCompactCborV1Of Normal txId compact $ \view ->
              pguard (pblake2b_256 # witnessSet #== view.witnessSetHash) $
                -- Decoded although nothing of it is read: the Aiken build
                -- decodes it too (`_witness_set` is bound from a pair).
                pdecodeNativeTxWitnessSetCompact witnessSet $ \_ ->
                  pguard (pfieldPreimageLengths # lengths) (k view)

{- | @decode_native_tx_field_preimage_lengths_v1@, whose result Aiken forces
for its checks only: @89@, nine canonical unsigned integers, the end. The
exact-end check is what makes 'pcanonicalUintEndFrom' sound here.
-}
pfieldPreimageLengths :: Term s (PByteString :--> PBool)
pfieldPreimageLengths = phoistAcyclic $ plam $ \bytes ->
  pbyteAt bytes 0 #== 0x89 #&& go (9 :: Int) bytes 1
  where
    go 0 bytes offset = plengthBS # bytes #== offset
    go n bytes offset = plet (pcanonicalUintEndFrom # bytes # offset) $ \next -> go (n - 1) bytes next

-- The block -------------------------------------------------------------------

{- | @authenticated_block_header@: the hub oracle at the index names the state
queue ('phubStateQueue'); the reference input at the node index is a block
node of it ('pnodeInfo') whose key is the thread token's name after its
four-byte category id; and the raw root is the one behind the header's counted
@transactions_root@. The header's fields are read by position (the commit
that wrote the node checked their shape).
-}
pblockHeader ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  (Term s (PBuiltinList PData) -> Term s PData -> Term s r) ->
  Term s r
pblockHeader hub = pblockHeaderWith (pchallengedBlock hub)

pblockHeaderWith ::
  (Term s (PBuiltinList PData) -> Term s PInteger -> Term s PInteger -> Term s PByteString -> (Term s PData -> Term s PData -> Term s r) -> Term s r) ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  (Term s (PBuiltinList PData) -> Term s PData -> Term s r) ->
  Term s r
pblockHeaderWith openBlock refs hubIndex nodeIndex name root k =
  openBlock refs hubIndex nodeIndex name $ \headerD blockTimeD ->
    plet (pconstrFields headerD) $ \header ->
      pats [4, 10] header $ \case
        [committedRoot, count] ->
          pguard (pcountedRoot transactionsV1RootDomain # root # (pasInt # count) #== pasByteStr # committedRoot) (k header blockTimeD)
        _ -> perror

-- | Authenticated @StateQueueNode@ payload for the challenged block.
pchallengedBlockPayload ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData
pchallengedBlockPayload hub refs hubIndex nodeIndex name =
  plet (phubStateQueue hub refs hubIndex) $ \stateQueue ->
    pinput (pindexFrom0 nodeIndex refs) $ \_ node ->
      pnodeInfo stateQueue (pconstant "MBLC") 4 node $ \_ _ blockName payload _ _ ->
        pguard (pnodeKey 4 blockName #== pnodeKey 4 name) payload

-- | Both values come from the same authenticated queue node.
pchallengedBlock ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
pchallengedBlock hub refs hubIndex nodeIndex name k =
  pnonEmpty (pconstrFields (pchallengedBlockPayload hub refs hubIndex nodeIndex name)) $ \header more ->
    k header (pat 0 more)

{- | @commit_counted_root(domain, root, count)@ for the @RootDomain@ of the
given constructor index: the empty root for an empty tree, otherwise
@blake2b_256(counted_root_tag ++ serialise(domain) ++ root ++
serialise(count))@.
-}
pcountedRoot :: Integer -> Term s (PByteString :--> PInteger :--> PByteString)
pcountedRoot domain = phoistAcyclic $ plam $ \root count ->
  pif
    (count #== 0 #&& root #== pconstant emptyMerkleTreeRoot)
    (pconstant emptyMerkleTreeRoot)
    (pblake2b_256 # (pconstant prefix <> root <> pcborInteger count))
  where
    prefix = "MidgardRootCountV1" <> Builtins.fromBuiltin (Builtins.serialiseData (Builtins.mkConstr domain []))

-- | @TransactionsV1RootDomain@.
transactionsV1RootDomain :: Integer
transactionsV1RootDomain = 2


{- | @cbor.serialise@ of an integer: the minimal head from 0 to 65,535, the
builtin for anything else.
-}
pcborInteger :: Term s PInteger -> Term s PByteString
pcborInteger n =
  plet n $ \n ->
    let serialised = pserialiseData # pforgetData (pdata n)
     in pif (n #< 0) serialised (pcborHeadWith (Prefixed 0) Converted AtMost (const serialised) n)

-- Membership ------------------------------------------------------------------

{- | @plutarch_phas_raw@: the phas withdrawal's redeemer is a list whose first
four elements are the root, the key and the value as bytes, and the proof as
@Data@ equal to the carried one (as Aiken compares it).

Aiken fails the script on a mismatch; this returns False. No verdict
differs: the one caller conjoins the result into the step's verdict, whose
False fails the script. A guard here would cost every step of the phas route
one more @case@ and a constant.
-}
pphasMembership ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pphasMembership env root key value proof redeemers =
  pnonEmpty (pasList # (prewardingRedeemer # pconstant env.phasValidatorHash # redeemers)) $ \rootData afterRoot ->
    pnonEmpty afterRoot $ \keyData afterKey ->
      pnonEmpty afterKey $ \valueData afterValue ->
        pnonEmpty afterValue $ \proofData _ ->
          pasByteStr # rootData #== root
            #&& pasByteStr # keyData #== key
            #&& pasByteStr # valueData #== value
            #&& proofData #== proof

{- | @plutarch_pexcludes_raw@: the pexcludes withdrawal's redeemer is a list
whose first three elements are the root and the key as bytes and the proof as
@Data@ equal to the carried one (as Aiken compares it). As the Aiken function,
it is true or fails the script; it is never false. A root or key element that
is not bytes fails here by the read and in Aiken by the comparison.
-}
pexcludesNonMembership ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pexcludesNonMembership env root key proof redeemers =
  pnonEmpty (pasList # (prewardingRedeemer # pconstant env.pexcludesValidatorHash # redeemers)) $ \rootData afterRoot ->
    pnonEmpty afterRoot $ \keyData afterKey ->
      pnonEmpty afterKey $ \proofData _ ->
        pguard
          ( pasByteStr # rootData #== root
              #&& pasByteStr # keyData #== key
              #&& proofData #== proof
          )
          (pconstant True)

{- | @delegated_chunk_membership@: the chunked verifier's redeemer is exactly
@ChunkedProofClaim { Membership, root, key, blake2b_256(value), indices }@,
the indices equal as @Data@ to the carried ones. Aiken casts the claim and
compares it with @==@; that is the comparison by parts here, field count
included.
-}
pchunkMembership ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pchunkMembership env root key value indices redeemers =
  pconstr (prewardingRedeemer # pconstant env.mpfChunkedVerifyValidatorHash # redeemers) $ \tag fields ->
    pguard (tag #== 0) $
      pfieldsN 5 fields $ \case
        [mode, rootData, keyData, hashData, claimed] -> \rest ->
          pnoMore rest $
            pconstr mode (\modeTag modeFields -> modeTag #== 0 #&& pisEmpty modeFields)
              #&& pasByteStr # rootData #== root
              #&& pasByteStr # keyData #== key
              #&& pasByteStr # hashData #== pblake2b_256 # value
              #&& claimed #== indices
        _ -> const perror
