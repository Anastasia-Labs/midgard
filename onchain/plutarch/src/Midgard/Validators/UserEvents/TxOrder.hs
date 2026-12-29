{- | Port of @onchain/aiken/validators/user-events/tx-order-v1.ak@, with the
parts of @lib/midgard/user-events.ak@, @user-events/tx-order-v1.ak@,
@user-events/witness.ak@, @native-tx-field-access-v1.ak@,
@fraud-proofs/native-tx/compact.ak@, @codec.ak@ and @preimages.ak@,
@mint-order.ak@, @common/mmr.ak@, @transition-trace.ak@ and
@aiken/merkle_patricia_forestry@ it reaches.

Two scripts. 'txOrderMint' authenticates a new forced-inclusion order (its
NFT, its UTxO and the availability of the transaction it commits to) or burns
an order's NFT. 'txOrderSpend' settles an order against a merged block: the
order is a member of the block's forced-transactions root, under whatever
verdict the operator recorded, and its value less the NFT goes to the refund
address and datum the order names. There is no other way to spend an order.
-}
module Midgard.Validators.UserEvents.TxOrder (txOrderMint, txOrderSpend) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (digitToInt)
import Midgard.Env (Env (eventWaitDuration, maxEventValidityRangeLength, plutusVersion, userEventsWitnessScriptPrefix))
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisSingleToken,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  pquantityIn,
  pscriptContext,
  ptokensPresent,
  pwithdrawalOf,
 )
import Midgard.Lib.Data (
  (#&&),
  (#/=),
  (#||),
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  punpair,
 )
import Midgard.Lib.Hub (phubFields)
import Midgard.Lib.Interval (pclosedUpperBound)
import Midgard.Lib.LinkedList (pelementInfo, pnftOf)
import Midgard.Lib.Mpf (emptyMerkleTreeRoot, pcombine, pmerkle16, psparse16)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.FieldAccess (
  FieldPreimageCertificateV1 (..),
  chunkBytesK,
  fieldPreimageCertificateAssetName,
  maxTransactionAggregateFieldBytes,
  pfieldPreimageCertificateV1,
  prawCarriageBytes,
 )
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Builtin.Value (pinsertCoin, plookupCoin, punValueData, pvalueData)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusTx.Builtins qualified as Builtins

-- Protocol constants -------------------------------------------------------------

fromHex :: String -> ByteString
fromHex (a : b : rest) = BS.cons (fromIntegral (digitToInt a * 16 + digitToInt b)) (fromHex rest)
fromHex _ = BS.empty

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | @native_tx_field_access_v1.empty_field_commitment@: @blake2b_256(#"80")@.
emptyFieldCommitment :: Term s PByteString
emptyFieldCommitment = pconstant (blake (BS.singleton 0x80))

-- | @empty_script_integrity_hash@: @blake2b_256(#"f6")@.
emptyNullHash :: Term s PByteString
emptyNullHash = pconstant (blake (BS.singleton 0xf6))

-- The spend validator -------------------------------------------------------------

{- | @user_events/tx_order_v1.spend@. Parameter: @hub_oracle@. Every purpose
but spending fails.

The redeemer is read by position: @input_index@, @output_index@,
@hub_ref_input_index@, @confirmed_state_ref_input_index@,
@burn_redeemer_index@, @block_proof@, @membership@, @validity_override@.
-}
txOrderSpend :: Term s (PData :--> PData :--> PUnit)
txOrderSpend = plam $ \hubOracle ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pnonEmpty purposeFields $ \ownRef afterRef ->
          pats [0, 1, 2, 6, 9] tx $ \case
            [inputs, refsD, outputs, withdrawalsD, redeemers] ->
              pats [0, 1, 2, 3, 4, 5, 6, 7] (pconstrFields redeemer) $ \case
                [inputIndex, outputIndex, hubIndex, stateIndex, burnIndex, blockProof, membership, verdict] ->
                  plet (pasList # refsD) $ \refs ->
                    -- 1. The hub oracle names the state queue (field 4), the
                    --    deposit and withdrawal history policies (fields 7, 8),
                    --    and the tx-order policy (field 9).
                    pats [4, 7, 8, 9] (phubFields (pasByteStr # hubOracle) refs (pasInt # hubIndex)) $ \case
                      [stateQueuePolicy, depositPolicy, withdrawalPolicy, orderPolicyD] ->
                        plet (pasByteStr # orderPolicyD) $ \orderPolicy ->
                          -- 2. The order's datum: `Some`, read by position.
                          --    The mint fixed its shape.
                          pconstr (pat 0 afterRef) $ \someTag someFields ->
                            pats [0, 3, 4] (pconstrFields (pcaseInt someTag [pat 0 someFields])) $ \case
                              [event, refundAddress, refundDatum] ->
                                -- 3. The burn: the redeemer at the index is the
                                --    tx-order policy's, and is `BurnEventNFT`.
                                punpair (pindexFrom0 (pasInt # burnIndex) (pasMap # redeemers)) $ \burnPurpose burnRedeemer ->
                                  pconstr burnPurpose $ \purposeTag burnPurposeFields ->
                                    pconstr (pat 0 (pconstrFields burnRedeemer)) $ \burnTag burnFields ->
                                      plet (pasByteStr # pat 0 burnFields) $ \burnName ->
                                        -- 4. `one_to_one`: the input at the index is
                                        --    the one being spent.
                                        pinput (pindexFrom0 (pasInt # inputIndex) (pasList # inputs)) $ \inputRef ownOutput ->
                                          poutput (pindexFrom0 (pasInt # outputIndex) (pasList # outputs)) $ \address value datum referenceScript ->
                                            pats [0, 1, 2] (pconstrFields membership) $ \case
                                              [phasRootD, countD, proof] ->
                                                plet (pasByteStr # phasRootD) $ \phasRoot ->
                                                  plet (pasInt # countD) $ \count ->
                                                    pats [0, 1] (pconstrFields event) $ \case
                                                      [orderId, payload] ->
                                                        pats [0, 2] (pconstrFields payload) $ \case
                                                          [txId, source] ->
                                                            pcheck $
                                                              purposeTag #== 0
                                                                #&& pasByteStr # pat 0 burnPurposeFields #== orderPolicy
                                                                #&& burnTag #== 1
                                                                #&& poutRefEq # ownRef # inputRef
                                                                -- C2: no history or retirement operation can run without its
                                                                -- observer withdrawal (docs/cross-validator-facts.md); forbid
                                                                -- both history observer withdrawals so a tx-order refund output
                                                                -- cannot overlap a history-retirement refund output.
                                                                #&& plet
                                                                  (pasMap # withdrawalsD)
                                                                  ( \withdrawals ->
                                                                      pisEmpty withdrawals
                                                                        #|| pinvert
                                                                          ( pwithdrawalOf # (pasByteStr # depositPolicy) # withdrawals
                                                                              #|| pwithdrawalOf # (pasByteStr # withdrawalPolicy) # withdrawals
                                                                          )
                                                                  )
                                                                -- 5. The refund output. A write: the address
                                                                --    and datum the order names, no reference
                                                                --    script, the order's value less its NFT.
                                                                #&& pnoReferenceScript referenceScript
                                                                #&& address #== refundAddress
                                                                #&& datum #== refundDatum
                                                                -- Common case (ADA + single order NFT): skip PV11 Value
                                                                -- builtins and compare `[adaEntry]` directly; multi-asset
                                                                -- or qty > 1 orders use PV11 BuiltinValue.
                                                                #&& plet
                                                                  (pat 1 (pconstrFields ownOutput))
                                                                  ( \ownValue ->
                                                                      pnonEmpty (pasMap # ownValue) $ \adaEntry afterAda ->
                                                                        pnonEmpty afterAda $ \second afterSecond ->
                                                                          pif
                                                                            ( pisEmpty afterSecond
                                                                                #&& punpair
                                                                                  second
                                                                                  ( \pol tokMapD ->
                                                                                      pasByteStr # pol #== orderPolicy
                                                                                        #&& pnonEmpty
                                                                                          (pasMap # tokMapD)
                                                                                          ( \tokEntry afterTok ->
                                                                                              pisEmpty afterTok
                                                                                                #&& punpair
                                                                                                  tokEntry
                                                                                                  (\nm qty -> pasByteStr # nm #== burnName #&& pasInt # qty #== 1)
                                                                                          )
                                                                                  )
                                                                            )
                                                                            ( pnonEmpty (pasMap # value) $ \outAda outRest ->
                                                                                pisEmpty outRest #&& padaOf adaEntry #== padaOf outAda
                                                                            )
                                                                            ( plet (punValueData # ownValue) $ \ownBv ->
                                                                                plet (plookupCoin # orderPolicy # burnName # ownBv) $ \qty ->
                                                                                  0 #< qty
                                                                                    #&& pvalueData
                                                                                      # (pinsertCoin # orderPolicy # burnName # (qty - 1) # ownBv)
                                                                                      #== value
                                                                            )
                                                                  )
                                                                -- 6. `counted_root_is_consistent` for a
                                                                --    positive count.
                                                                #&& 0 #< count
                                                                #&& pinvert (phasRoot #== pconstant emptyMerkleTreeRoot)
                                                                -- 7. The block is in the confirmed state's MMR
                                                                --    and commits to that counted root.
                                                                #&& pblockProof
                                                                  # pconfirmedMmrRoot (pasByteStr # stateQueuePolicy) (pindexFrom0 (pasInt # stateIndex) refs)
                                                                  # pconstrFields blockProof
                                                                  # ( pblake2b_256
                                                                        # ( pconstant (countedRootTag <> forcedTransactionsDomain)
                                                                              <> phasRoot
                                                                              <> pserialiseData # countD
                                                                          )
                                                                    )
                                                                -- 8. `mpf.has`: the order id maps to the forced
                                                                --    leaf with the redeemer's verdict. The proof's
                                                                --    root is a hash, so `from_root`'s 32 bytes
                                                                --    are the equality's.
                                                                #&& pincluding
                                                                  # (pblake2b_256 # (pserialiseData # orderId))
                                                                  # (pblake2b_256 # (pserialiseData # pconstrOf 0 [txId, source, verdict]))
                                                                  # 0
                                                                  # (pasList # proof)
                                                                  #== phasRoot
                                                          _ -> perror
                                                      _ -> perror
                                              _ -> perror
                              _ -> perror
                      _ -> perror
                _ -> perror
            _ -> perror
      ]

-- | @transition_trace.counted_root_tag@.
countedRootTag :: ByteString
countedRootTag = "MidgardRootCountV1"

-- | @cbor.serialise(ForcedTransactionsV1RootDomain)@: @Constr 1 []@.
forcedTransactionsDomain :: ByteString
forcedTransactionsDomain = fromHex "d87a80"

{- | @state_queue.get_confirmed_state(..).mmr_root@: the output holds Ada and
the state queue's root NFT; its confirmed state is read by position.
-}
pconfirmedMmrRoot :: Term s PByteString -> Term s PData -> Term s PByteString
pconfirmedMmrRoot stateQueuePolicy input =
  pinput input $ \_ output ->
    pelementInfo
      stateQueuePolicy
      (pconstant "MIDGARD_CONFIRMED_STATE")
      (pconstant "MBLC")
      4
      output
      (\_ _ state _ _ -> pasByteStr # pat 7 (pconstrFields state))
      (\_ _ _ _ _ _ -> perror)

-- MMR (lib/midgard/common/mmr.ak) -------------------------------------------------

phash3 :: ByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
phash3 tag left right = pblake2b_256 # (pconstant tag <> left <> right)

{- | @mmr.mmr_verify_leaf@ with the leaf's forced-transactions root held to the
given value: both roots are 32 bytes, and the leaf climbs its peak and bags
into the expected MMR root. Arguments: the expected MMR root, the fields of
the @EventBlockProof@, the forced-transactions root.
-}
pblockProof :: Term s (PByteString :--> PBuiltinList PData :--> PByteString :--> PBool)
pblockProof = phoistAcyclic $ plam $ \mmrRoot proof wanted ->
  pats [0, 1, 2, 3, 4, 5] proof $ \case
    [withdrawalsD, forcedD, pathBits, siblings, prefixPeaks, tailBag] ->
      plet (pasByteStr # withdrawalsD) $ \withdrawals ->
        plet (pasByteStr # forcedD) $ \forced ->
          -- The forced root's 32 bytes are those of the hash it equals.
          plengthBS # withdrawals #== 32
            -- `root != empty_merkle_tree_root`, `root == commit_counted_root(..)`.
            #&& pinvert (forced #== pconstant emptyMerkleTreeRoot)
            #&& forced #== wanted
            #&& pfoldPeaks
              # (pasList # prefixPeaks)
              # phash3
                "\x02"
                (pclimb # phash3 "\x00" withdrawals forced # (pasInt # pathBits) # (pasList # siblings))
                (pasByteStr # tailBag)
              #== mmrRoot
    _ -> perror

-- | @mmr.climb_merkle@.
pclimb :: Term s (PByteString :--> PInteger :--> PBuiltinList PData :--> PByteString)
pclimb = phoistAcyclic $ pfix $ \self -> plam $ \node bits siblings ->
  pcaseList siblings (pguard (bits #== 0) node) $ \siblingD rest ->
    plet (pasByteStr # siblingD) $ \sibling ->
      plet (pdiv # bits # 2) $ \half ->
        self
          # pif (half + half #== bits) (phash3 "\x01" node sibling) (phash3 "\x01" sibling node)
          # half
          # rest

-- | @mmr.fold_prefix_peaks@.
pfoldPeaks :: Term s (PBuiltinList PData :--> PByteString :--> PByteString)
pfoldPeaks = phoistAcyclic $ pfix $ \self -> plam $ \peaks acc ->
  pcaseList peaks acc $ \peak rest -> phash3 "\x02" (pasByteStr # peak) (self # rest # acc)

-- Merkle Patricia Forestry (aiken/merkle_patricia_forestry) ------------------------

-- | @helpers.nibble@.
pnibble :: Term s (PByteString :--> PInteger :--> PInteger)
pnibble = phoistAcyclic $ plam $ \bytes index ->
  plet (pbyteAt bytes (pdiv # index # 2)) $ \byte ->
    pif (pmod # index # 2 #== 0) (pdiv # byte # 16) (pmod # byte # 16)

-- | @helpers.nibbles@.
pnibbles :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString)
pnibbles = phoistAcyclic $ pfix $ \self -> plam $ \path start end ->
  pif (end #<= start) (pconstant "") (pconsByte # (pnibble # path # start) # (self # path # (start + 1) # end))

-- | @bytearray.drop@.
pdropBytes :: Term s PInteger -> Term s PByteString -> Term s PByteString
pdropBytes n bytes = psliceBS # n # (plengthBS # bytes - n) # bytes

-- | @helpers.suffix@.
psuffix :: Term s (PByteString :--> PInteger :--> PByteString)
psuffix = phoistAcyclic $ plam $ \path cursor ->
  pif
    (pmod # cursor # 2 #== 0)
    (pconsByte # 0xff # pdropBytes (pdiv # cursor # 2) path)
    (pconsByte # 0x10 # (pconsByte # (pnibble # path # cursor) # pdropBytes (pdiv # (cursor + 1) # 2) path))

{- | @do_fork@: the step's neighbour is on another nibble than the path's.
Arguments: path, cursor, next cursor, the root below, then the neighbour's
nibble, prefix and root.
-}
pfork ::
  Term
    s
    (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PInteger :--> PByteString :--> PByteString :--> PByteString)
pfork = phoistAcyclic $ plam $ \path cursor next root neighborNibble neighborPrefix neighborRoot ->
  plet (pnibble # path # next) $ \branch ->
    pguard (branch #/= neighborNibble) $
      pcombine
        (pnibbles # path # cursor # next)
        (psparse16 # branch # root # neighborNibble # pcombine neighborPrefix neighborRoot)

{- | @do_including@: the root a membership proof gives for a hashed key and a
hashed value. A step is @Branch { skip, neighbors }@ (0), @Fork { skip,
neighbor: Neighbor { nibble, prefix, root } }@ (1) or @Leaf { skip, key,
value }@ (2), read by position.
-}
pincluding :: Term s (PByteString :--> PByteString :--> PInteger :--> PBuiltinList PData :--> PByteString)
pincluding = phoistAcyclic $ pfix $ \self -> plam $ \path value cursor proof ->
  pcaseList proof (pcombine (psuffix # path # cursor) value) $ \step steps ->
    pconstr step $ \tag fields ->
      pnonEmpty fields $ \skip afterSkip ->
        plet (cursor + pasInt # skip) $ \next ->
          plet (self # path # value # (next + 1) # steps) $ \root ->
            pcaseInt
              tag
              [ plet (pasByteStr # pat 0 afterSkip) $ \neighbors ->
                  pcombine
                    (pnibbles # path # cursor # next)
                    ( pmerkle16
                        # (pnibble # path # next)
                        # root
                        # (psliceBS # 0 # 32 # neighbors)
                        # (psliceBS # 32 # 32 # neighbors)
                        # (psliceBS # 64 # 32 # neighbors)
                        # (psliceBS # 96 # 32 # neighbors)
                    )
              , pats [0, 1, 2] (pconstrFields (pat 0 afterSkip)) $ \case
                  [nibble, prefix, neighborRoot] ->
                    pfork # path # cursor # next # root # (pasInt # nibble) # (pasByteStr # prefix) # (pasByteStr # neighborRoot)
                  _ -> perror
              , pnonEmpty afterSkip $ \keyD afterKey ->
                  plet (pasByteStr # keyD) $ \key ->
                    pfork
                      # path
                      # cursor
                      # next
                      # root
                      # (pnibble # key # next)
                      # (psuffix # key # (next + 1))
                      # (pasByteStr # pat 0 afterKey)
              ]

-- The mint validator --------------------------------------------------------------

{- | @user_events/tx_order_v1.mint@. Parameters: @hub_oracle@,
@field_preimage_certificate_policy_id@. Every purpose but minting fails.

The redeemer is @MintRedeemer { event, material_carriage }@; @event@ is
@AuthenticateEvent { nonce_input_index, event_output_index,
hub_ref_input_index, witness_registration_redeemer_index }@ (0) or
@BurnEventNFT { nonce_asset_name, witness_unregistration_redeemer_index }@ (1).
-}
txOrderMint :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
txOrderMint env = plam $ \hubOracle certificatePolicy ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ plet (pasByteStr # pat 0 purposeFields) $ \own ->
          -- The redeemer's whole shape is kept: constructor 0 with exactly
          -- two fields here, exactly four or two fields in the event, and
          -- exactly one, one or two in each carriage entry, every field of
          -- its kind (each is read). The sequencer decodes this redeemer from
          -- L1 history with a strict schema and marks an order whose redeemer
          -- does not decode as malformed; such an order is never ingested and
          -- holds the commit horizon before its inclusion time, so one order
          -- minted under a redeemer of another shape would stop block
          -- production.
          pfields0 2 redeemer $ \case
            [event, carriageD] ->
              plet (pasList # carriageD) $ \carriage ->
                pconstr event $ \arm fields ->
                  pcheck $
                    pcaseInt
                      arm
                      [ pauthenticate env (pasByteStr # hubOracle) (pasByteStr # certificatePolicy) own tx fields carriage
                      , pburn env own tx fields carriage
                      ]
            _ -> perror
      ]

{- | @apply_prehashed_param(plutus_version, prefix, nonce)@: the hash of the
witness script applied to the nonce.
-}
pwitnessHash :: Env -> Term s PByteString -> Term s PByteString
pwitnessHash env nonce =
  pblake2b_224
    # ( pconstant (BS.cons (fromInteger env.plutusVersion) env.userEventsWitnessScriptPrefix)
          <> nonce
          <> pconstant "\x00\x01"
      )

{- | @validate_witness_redeemer@: the redeemer at the index (never a negative
one) publishes a certificate with the given constructor (0 registers, 1
deregisters) for the witness script's credential, and is exactly
@MintOrBurn { target_policy: own }@. The witness script reads the same
redeemer.
-}
pwitnessed ::
  Integer ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pwitnessed certificateKind witness own index redeemers =
  punpair (pindexFrom0 index redeemers) $ \purpose witnessRedeemer ->
    pconstr purpose $ \purposeTag purposeFields ->
      pguard (purposeTag #== 3) $
        pconstr (pat 1 purposeFields) $ \certificateTag certificateFields ->
          pconstr (pat 0 certificateFields) $ \credentialTag credentialFields ->
            certificateTag #== pconstant certificateKind
              #&& credentialTag #== 1
              #&& pasByteStr # pat 0 credentialFields #== witness
              #&& pconstr
                witnessRedeemer
                ( \tag fields ->
                    tag #== 0
                      #&& pnonEmpty fields (\target more -> pisEmpty more #&& pasByteStr # target #== own)
                )

{- | @BurnEventNFT@: no carriage, exactly one token of the given name burned
under this policy, and the witness script of that name deregistered.
-}
pburn ::
  Env ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pburn env own tx fields carriage =
  pexactly 2 fields $ \case
    [nameD, witnessIndex] ->
      plet (pasByteStr # nameD) $ \name ->
        pats [4, 9] tx $ \case
          [mint, redeemers] ->
            pisEmpty carriage
              -- L15: this policy is in the mint field.
              #&& pisSingleToken # name # pconstant (-1) # (ptokensPresent # own # (pasMap # mint))
              #&& pwitnessed 1 (pwitnessHash env name) own (pasInt # witnessIndex) (pasMap # redeemers)
          _ -> perror
    _ -> perror

-- | @Constr 0@ with exactly this many fields.
pfields0 :: Int -> Term s PData -> ([Term s PData] -> Term s b) -> Term s b
pfields0 count d k = pconstr d $ \tag fields -> pguard (tag #== 0) (pexactly count fields k)

-- | Exactly this many elements.
pexactly :: Int -> Term s (PBuiltinList PData) -> ([Term s PData] -> Term s b) -> Term s b
pexactly count fields k = pfieldsN count fields (\xs rest -> pnoMore rest (k xs))

-- | Exactly one field, which satisfies the predicate.
ponly :: Term s (PBuiltinList PData) -> (Term s PData -> Term s PBool) -> Term s PBool
ponly fields predicate = pnonEmpty fields $ \x more -> pisEmpty more #&& predicate x

-- | A @Credential@: a key (0) or a script (1), with one hash of 28 bytes.
pcredential28 :: Term s (PData :--> PBool)
pcredential28 = phoistAcyclic $ plam $ \credential ->
  pconstr credential $ \tag fields ->
    tag #<= 1 #&& ponly fields (\hash -> plengthBS # (pasByteStr # hash) #== 28)

{- | @AuthenticateEvent@.

The order output is a write. The scheduler reads its inclusion time and its
NFT by position, the spend validator its event, refund address and refund
datum, and the omission and fraud-proof families cast the whole datum, so the
datum is held to exactly @OptimisticDatum<TxOrderEventV1>@, with a refund
address and datum the ledger can pay to: an order of another shape could be
minted and then never settled, its funds locked.
-}
pauthenticate ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pauthenticate env hub certificatePolicy own tx fields carriage =
  pexactly 4 fields $ \case
    [nonceIndex, outputIndex, hubIndex, witnessIndex] ->
      pats [0, 1, 2, 4, 7, 9] tx $ \case
        [inputs, refsD, outputs, mint, range, redeemers] ->
          plet (pasList # refsD) $ \refs ->
            -- 1. The nonce: the hash of the output reference of the input at
            --    the index.
            pnonEmpty (pconstrFields (pindexFrom0 (pasInt # nonceIndex) (pasList # inputs))) $ \nonceRef _ ->
              plet (pblake2b_256 # (pserialiseData # nonceRef)) $ \nonce ->
                plet (pwitnessHash env nonce) $ \witness ->
                  poutput (pindexFrom0 (pasInt # outputIndex) (pasList # outputs)) $ \address value datum referenceScript ->
                    -- OptimisticDatum { event, inclusion_time, witness,
                    --   refund_address, refund_datum }
                    pfields0 5 (pinlineDatum datum) $ \case
                      [event, inclusionTime, datumWitness, refundAddress, refundDatum] ->
                        -- TxOrderEventV1 { id, tx }
                        pfields0 2 event $ \case
                          [orderId, payload] ->
                            -- TxOrderPayloadV1 { tx_id, transaction_commitment,
                            --   submitted_source }
                            pfields0 3 payload $ \case
                              [txId, commitment, source] ->
                                -- ForcedTxProofSourceV1 { compact_cbor,
                                --   witness_set_compact_cbor,
                                --   field_preimage_lengths_cbor }
                                pfields0 3 source $ \case
                                  [compact, witnessSet, lengths] ->
                                    -- 2. Exactly one token, named by the nonce, is
                                    --    minted. L15: this policy is in the mint field.
                                    pisSingleToken # nonce # 1 # (ptokensPresent # own # (pasMap # mint))
                                      -- 3. The nonce's witness script is registered.
                                      #&& pwitnessed 0 witness own (pasInt # witnessIndex) (pasMap # redeemers)
                                      -- 4. The order output: at the hub's tx-order
                                      --    address (field 19), no reference script,
                                      --    Ada and the NFT alone.
                                      #&& pnoReferenceScript referenceScript
                                      #&& address #== pat 19 (phubFields hub refs (pasInt # hubIndex))
                                      #&& pnftOf own value (\_ name -> name #== nonce)
                                      -- 5. Its datum: the order id is the nonce
                                      --    input, the inclusion time is the end of
                                      --    a closed validity range plus the wait,
                                      --    the witness is the nonce's script.
                                      #&& pfields0
                                        2
                                        orderId
                                        ( \case
                                            [idTx, idIndex] ->
                                              pnonEmpty (pconstrFields nonceRef) $ \refTx afterRefTx ->
                                                pasByteStr # idTx #== pasByteStr # refTx
                                                  #&& pasInt # idIndex #== pasInt # pat 0 afterRefTx
                                            _ -> perror
                                        )
                                      #&& pasInt # inclusionTime
                                        #== pclosedUpperBound env.maxEventValidityRangeLength range + pconstant env.eventWaitDuration
                                      #&& pasByteStr # datumWitness #== witness
                                      -- 6. `admitted_order_datum`: the refund
                                      --    address is a 28-byte credential with no
                                      --    stake part or an inline 28-byte one; the
                                      --    refund datum is none, a 32-byte hash or
                                      --    inline data.
                                      #&& pfields0
                                        2
                                        refundAddress
                                        ( \case
                                            [payment, stake] ->
                                              pcredential28 # payment
                                                #&& pconstr
                                                  stake
                                                  ( \tag stakeFields ->
                                                      pcaseInt
                                                        tag
                                                        [ ponly stakeFields $ \inline ->
                                                            pfields0 1 inline $ \case
                                                              [credential] -> pcredential28 # credential
                                                              _ -> perror
                                                        , pisEmpty stakeFields
                                                        ]
                                                  )
                                            _ -> perror
                                        )
                                      #&& pconstr
                                        refundDatum
                                        ( \tag datumFields ->
                                            pcaseInt
                                              tag
                                              [ pisEmpty datumFields
                                              , ponly datumFields (\hash -> plengthBS # (pasByteStr # hash) #== 32)
                                              , ponly datumFields (\_ -> pconstant True)
                                              ]
                                        )
                                      -- 7. The transaction the order commits to is
                                      --    available and admissible.
                                      #&& pmaterial
                                        certificatePolicy
                                        refs
                                        carriage
                                        txId
                                        (pasByteStr # commitment)
                                        compact
                                        witnessSet
                                        lengths
                                  _ -> perror
                              _ -> perror
                          _ -> perror
                      _ -> perror
        _ -> perror
    _ -> perror

-- Canonical CBOR heads ------------------------------------------------------------

{- | The big-endian integer in @count@ bytes from @start@; the script fails
when they are not all there. Every caller has read the byte before @start@.
-}
pbe :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pbe = phoistAcyclic $ plam $ \bytes start count ->
  pguard (start + count #<= plengthBS # bytes) $
    pbyteStringToInteger # pmostSignificantFirst # (psliceBS # start # count # bytes)

{- | A minimal CBOR head at an offset: the offset past it and its argument.
@base@ is the major type's first tag; @widest@ is the largest additional
value the reader admits (25 a two-byte argument, 26 four, 27 eight). The
argument must not fit a narrower head. One reader for
@decode_canonical_uint_at@ (0, 27), the negative half of
@decode_canonical_int_at@ (32, 27), @decode_canonical_bytes_at@ (64, 26),
@decode_canonical_map_header_at@ (160, 26), @decode_field_array_header_at@
(128, 25) and @item_header_at@ (64, 25).
-}
pcanonicalHead ::
  Term s (PInteger :--> PInteger :--> PByteString :--> PInteger :--> (PInteger :--> PInteger :--> r) :--> r)
pcanonicalHead = phoistAcyclic $ plam $ \base widest bytes offset k ->
  plet (pbyteAt bytes offset - base) $ \additional ->
    pif
      (additional #<= 23)
      (pguard (0 #<= additional) (k # (offset + 1) # additional))
      ( pguard (additional #<= widest) $
          plet (offset + 1) $ \start ->
            plet
              ( pcaseInt
                  (additional - 24)
                  [ pbyteAt bytes start
                  , pbe2 # bytes # start
                  , pbe # bytes # start # 4
                  , pbe # bytes # start # 8
                  ]
              )
              $ \argument ->
                pguard (pcaseInt (additional - 24) [24, 0x100, 0x1_0000, 0x1_0000_0000] #<= argument) $
                  k # (start + pcaseInt (additional - 24) [1, 2, 4, 8]) # argument
      )

-- | @decode_canonical_int_at@.
pcanonicalInt :: Term s (PByteString :--> PInteger :--> (PInteger :--> PInteger :--> r) :--> r)
pcanonicalInt = phoistAcyclic $ plam $ \bytes offset k ->
  pif
    (pbyteAt bytes offset #<= 27)
    (pcanonicalHead # 0 # 27 # bytes # offset # k)
    (pcanonicalHead # 32 # 27 # bytes # offset # plam (\next argument -> k # next # (pconstant (-1) - argument)))

{- | The big-endian integer in the two bytes from @start@, as Aiken reads it:
@at * 256 + at@. A byte that is not there fails the script.
-}
pbe2 :: Term s (PByteString :--> PInteger :--> PInteger)
pbe2 = phoistAcyclic $ plam $ \bytes start ->
  pbyteAt bytes start * 256 + pbyteAt bytes (start + 1)

-- | The 32-byte hash under the head @58 20@ at an offset.
phash32 :: Term s (PByteString :--> PInteger :--> PByteString)
phash32 = phoistAcyclic $ plam $ \bytes offset ->
  pguard (psliceBS # offset # 2 # bytes #== pconstant "\x58\x20") $
    psliceBS # (offset + 2) # 32 # bytes

-- Order material (verify_order_material, forced_tx_is_admissible_v1) ----------------

-- | @native_tx_body_v1_domain@ and the serialised version 1.
bodyIdPrefix :: ByteString
bodyIdPrefix = "MidgardNativeTxBodyV1\x01"

-- | The domain of @forced_tx_proof_commitment_v1@, the version byte and the
-- head of the three-element source array.
forcedSourcePrefix :: ByteString
forcedSourcePrefix = "MidgardForcedTxProofSourceV1\x01\x83"

{- | @forced_tx_is_admissible_v1(verify_order_material(..))@.

The compact transaction, its witness set and its nine declared lengths decode
canonically and to their ends; the transaction id and the order's commitment
are their hashes; every field with material is carried, in field order and to
the last entry, and its preimage is the committed one, of the declared length,
with a count that agrees with its bytes; and the transaction is one the forced
path admits.

The compact transaction is @83 01@, the body, then the witness-set hash; the
body is @8c@, three hashes, the fee, the two validity bounds, five hashes and
the network id. A body that decodes is 313 to 338 bytes with its envelope and
the lengths 10 to 82, which fixes the heads of their byte strings in the
commitment's preimage.
-}
pmaterial ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pmaterial certificatePolicy refs carriage txIdD commitment compactD witnessSetD lengthsD =
  plet (pasByteStr # txIdD) $ \txId ->
    plet (pasByteStr # compactD) $ \compact ->
      plet (pasByteStr # witnessSetD) $ \witnessSet ->
        plet (pasByteStr # lengthsD) $ \lengths ->
          plet (plengthBS # compact) $ \compactLength ->
            plet (plengthBS # lengths) $ \lengthsLength ->
      -- The fee is decoded and not read.
      pcanonicalHead # 0 # 27 # compact # 105 #$ plam $ \afterFee _ ->
        pcanonicalInt # compact # afterFee #$ plam $ \afterStart start ->
          pcanonicalInt # compact # afterStart #$ plam $ \afterEnd end ->
            pcanonicalHead # 0 # 27 # compact # (afterEnd + 170) #$ plam $ \afterNetwork network ->
              plet (phash32 # compact # 3) $ \spendInputs ->
                plet (phash32 # compact # afterEnd) $ \observers ->
                  plet
                    ( plam $ \expected stride declared index entry rule ->
                        popened certificatePolicy refs txId expected stride declared index entry rule
                    )
                    $ \open ->
                      psliceBS # 0 # 3 # compact #== pconstant "\x83\x01\x8c"
                        #&& afterNetwork + 34 #== compactLength
                        -- `expect_validity_bound`, and rule 7: no upper bound.
                        #&& pconstant (-1) #<= start
                        #&& end #== pconstant (-1)
                        -- `expect_network_id`.
                        #&& (network #<= 1 #|| network #== 255)
                        #&& pblake2b_256 # (pconstant bodyIdPrefix <> psliceBS # 2 # (compactLength - 36) # compact) #== txId
                        -- The witness set: `83` and three hashes.
                        #&& plengthBS # witnessSet #== 103
                        #&& pbyteAt witnessSet 0 #== 0x83
                        #&& pblake2b_256 # witnessSet #== phash32 # compact # afterNetwork
                        #&& pblake2b_256
                          # ( pconstant (forcedSourcePrefix <> "\x59\x01")
                                <> pconsByte # (compactLength - 256) # compact
                                <> pconstant "\x58\x67"
                                <> witnessSet
                                <> pif
                                  (lengthsLength #<= 23)
                                  (pconsByte # (64 + lengthsLength) # lengths)
                                  (pconsByte # 0x58 # (pconsByte # lengthsLength # lengths))
                            )
                          #== commitment
                        -- Rule 3: no auxiliary data, and not a script
                        -- integrity hash, observers and the absent network
                        -- id together.
                        #&& phash32 # compact # (afterEnd + 136) #== emptyNullHash
                        #&& ( phash32 # compact # (afterEnd + 102) #== emptyNullHash
                                #|| observers #== emptyFieldCommitment
                                #|| network #/= 255
                            )
                        -- The nine fields, each with its declared length.
                        #&& pbyteAt lengths 0 #== 0x89
                        #&& pfieldsFrom
                          open
                          lengths
                          lengthsLength
                          0
                          [ -- Rule 3: at least one spend input. Rule 4.
                            (spendInputs, 40, Present pinputItems)
                          , (phash32 # compact # 37, 40, Optional pinputItems)
                          , -- Rules 1 and 5.
                            (phash32 # compact # 71, 0, Optional (pvariableItems # poutputAdmissible))
                          , (observers, 30, Optional phash28Items)
                          , (phash32 # compact # (afterEnd + 34), 30, Optional phash28Items)
                          , -- Rule 6.
                            (phash32 # compact # (afterEnd + 68), 0, Optional (plam $ \bytes start -> pmintItems # bytes # (plengthBS # bytes) # start # pconstant ""))
                          , -- Rule 1: native scripts only.
                            (phash32 # witnessSet # 35, 0, Optional (pvariableItems # pscriptNative))
                          , (phash32 # witnessSet # 1, 103, Optional pwitnessItems)
                          , -- Rule 1: no redeemers.
                            (phash32 # witnessSet # 69, 0, Absent)
                          ]
                        # 1
                        # carriage

-- | Whether the forced path needs a field, takes it or leaves it, or refuses it.
data Field s
  = -- | The field must hold material, which satisfies the rule.
    Present (Term s (PByteString :--> PInteger :--> PBool))
  | -- | An empty field is admitted; material satisfies the rule.
    Optional (Term s (PByteString :--> PInteger :--> PBool))
  | -- | The field must be empty.
    Absent

{- | @authenticate_material_fields@ with each field's admission rule: for each
field, in order, its declared length is the next canonical unsigned integer of
the lengths; an empty commitment declares one byte and takes no carriage; any
other takes the next carriage entry and opens it. The lengths and the
carriage are both used up exactly. A carriage entry past the last would let
two redeemers authenticate one order.
-}
pfieldsFrom ::
  Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PData :--> (PByteString :--> PInteger :--> PBool) :--> PBool) ->
  Term s PByteString ->
  Term s PInteger ->
  Integer ->
  [(Term s PByteString, Integer, Field s)] ->
  Term s (PInteger :--> PBuiltinList PData :--> PBool)
pfieldsFrom _ _ lengthsLength _ [] = plam $ \offset entries -> pisEmpty entries #&& offset #== lengthsLength
pfieldsFrom open lengths lengthsLength index ((commitmentTerm, stride, field) : more) = plam $ \offset entries ->
  pcanonicalHead # 0 # 27 # lengths # offset #$ plam $ \next declared ->
    plet (pfieldsFrom open lengths lengthsLength (index + 1) more) $ \rest ->
      plet commitmentTerm $ \commitment ->
        let opened rule =
              pnonEmpty entries $ \entry remaining ->
                open # commitment # pconstant stride # declared # pconstant index # entry # rule #&& rest # next # remaining
         in pif
              (commitment #== emptyFieldCommitment)
              ( case field of
                  Present _ -> pconstant False
                  _ -> declared #== 1 #&& rest # next # entries
              )
              ( case field of
                  Present rule -> opened rule
                  Optional rule -> opened rule
                  Absent -> pconstant False
              )

{- | @authenticated_whole_field_view_by_commitment@ and the declared length:
the preimage a carriage entry names, which hashes to the commitment, is at
most the field bound and exactly the declared length, whose item count agrees
with its bytes (by the stride for a fixed-width field, by walking the items
for the others), and which satisfies the field's admission rule from the item
offset @headerEnd@. A carriage is @Inline { preimage }@ (0), @RawUtxo {
ref_input_index }@ (1) or @Certified { cert_ref_input_index,
chunk_ref_input_indices }@ (2).

The witness-set fields need no second hash of the witness set: the three
hashes were read out of the very bytes whose hash is the compact
transaction's @witness_set_hash@.
-}
popened ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s (PByteString :--> PInteger :--> PBool) ->
  Term s PBool
popened certificatePolicy refs txId expected stride declared index entry rule =
  pconstr entry $ \tag fields ->
    plet
      ( pcaseInt
          tag
          [ pexactly 1 fields $ \case
              [inline] -> pasByteStr # inline
              _ -> perror
          , pexactly 1 fields $ \case
              [index'] -> prawBytes # refs # index'
              _ -> perror
          , pcertified certificatePolicy refs txId expected index fields
          ]
      )
      $ \preimage ->
        plet (plengthBS # preimage) $ \total ->
          pblake2b_256 # preimage #== expected
            #&& total #<= pconstant maxTransactionAggregateFieldBytes
            #&& total #== declared
            #&& pcanonicalHead
              # 128
              # 25
              # preimage
              # 0
              # plam
                ( \headerEnd count ->
                    pif
                      (0 #< stride)
                      (headerEnd + stride * count #== total)
                      (pwalkToEnd # preimage # headerEnd # count #== total)
                      #&& rule # preimage # headerEnd
                )

{- | 'prawCarriageBytes' as one shared function, for the two sites that read
raw carriage. Nothing authenticates the input; the bytes are checked by hash.
-}
prawBytes :: Term s (PBuiltinList PData :--> PData :--> PByteString)
prawBytes = phoistAcyclic $ plam $ \refs index -> prawCarriageBytes refs (pasInt # index)

{- | @certified_chunks@, joined. The reference input at the certificate index
holds exactly one certificate token, which the certificate policy lets exist
only on an output whose inline datum it proved; that datum is read by
position: @tx_id@ (1), @field_index@ (2), @field_hash@ (3), @total_length@ (4)
and @chunk_digests@ (5). It is this transaction's and this field's, its length
is past one chunk and within the field bound, and it names as many digests,
and the carriage as many chunks, as that length splits into. Every chunk but
the last is a full one and the last holds the rest.
-}
pcertified ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString
pcertified certificatePolicy refs txId expected index fields =
  pexactly 2 fields $ \fields' ->
    plet (pasInt # head fields') $ \certificateIndex ->
      plet (pasList # (fields' !! 1)) $ \chunkIndices ->
        pinput (pindexFrom0 certificateIndex refs) $ \_ output ->
          poutput output $ \_ value datum _ ->
            pfieldPreimageCertificateV1 (pconstrFields (pinlineDatum datum)) $ \certificate _ ->
              plet (pasInt # certificate.certTotalLength) $ \total ->
                plet (pdiv # (total + pconstant (chunkBytesK - 1)) # pconstant chunkBytesK) $ \chunkCount ->
                  pguard
                    ( pquantityIn # certificatePolicy # pconstant fieldPreimageCertificateAssetName # value #== 1
                        #&& pasByteStr # certificate.certTxId #== txId
                        #&& pasInt # certificate.certFieldIndex #== index
                        #&& pasByteStr # certificate.certFieldHash #== expected
                        #&& pconstant chunkBytesK #< total
                        -- The joined chunks are exactly this long, and the
                        -- opened field is held to the field bound.
                        #&& plength # (pasList # certificate.certChunkDigests) #== chunkCount
                        #&& plength # chunkIndices #== chunkCount
                    )
                    $ pjoinChunks # refs # chunkIndices # total

{- | The chunks at the given reference inputs, joined in order:
@chunk_lengths_match@ holds every chunk but the last to the chunk size and the
last to what remains.
-}
pjoinChunks :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PByteString)
pjoinChunks = phoistAcyclic $ pfix $ \self -> plam $ \refs indices remaining ->
  pnonEmpty indices $ \index rest ->
    plet (prawBytes # refs # index) $ \chunk ->
      pcaseList rest (pguard (plengthBS # chunk #== remaining) chunk) $ \_ _ ->
        pguard (plengthBS # chunk #== pconstant chunkBytesK) $
          chunk <> self # refs # rest # (remaining - pconstant chunkBytesK)

{- | @walk_to_end@: the offset past the given number of byte-string items,
each under a minimal head of at most two argument bytes.
-}
pwalkToEnd :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pwalkToEnd = phoistAcyclic $ plam $ \bytes ->
  pfix $ \self -> plam $ \offset remaining ->
    pif (remaining #<= 0) offset $
      plet (pbyteAt bytes offset) $ \tag ->
        self
          # pif
            (tag #< 88)
            (pguard (64 #<= tag) (offset + tag - 63))
            ( pif
                (tag #== 88)
                (plet (pbyteAt bytes (offset + 1)) $ \size -> pguard (24 #<= size) (offset + 2 + size))
                (pguard (tag #== 89) (plet (pbe2 # bytes # (offset + 1)) $ \size -> pguard (256 #<= size) (offset + 3 + size)))
            )
          # (remaining - 1)

{- | Every item of a fixed-width field, from an offset to the field's end,
passes a check at its own offset. The field's count already agrees with its
length, so the walk lands on the end.
-}
pitemsEvery ::
  Integer ->
  (Term s PByteString -> Term s PInteger -> Term s PBool) ->
  Term s (PByteString :--> PInteger :--> PBool)
pitemsEvery stride check = plam $ \bytes start ->
  plet (plengthBS # bytes) $ \end ->
    ( pfix $ \self -> plam $ \offset ->
        pif
          (offset #== end)
          (pconstant True)
          (pif (check bytes offset) (self # (offset + pconstant stride)) (pconstant False))
    )
      # start

{- | @input_items_from@: every input item is @58 26@, then @82 58 20@ before
the transaction id, with the output index under the head @19@.
-}
pinputItems :: Term s (PByteString :--> PInteger :--> PBool)
pinputItems = phoistAcyclic $ pitemsEvery 40 $ \bytes offset ->
  psliceBS # offset # 5 # bytes #== pconstant "\x58\x26\x82\x58\x20"
    #&& pbyteAt bytes (offset + 37) #== 0x19

-- | @hash28_items_from@: every item is a 28-byte string.
phash28Items :: Term s (PByteString :--> PInteger :--> PBool)
phash28Items = phoistAcyclic $ pitemsEvery 30 $ \bytes offset ->
  psliceBS # offset # 2 # bytes #== pconstant "\x58\x1c"

{- | @address_witness_items_from@: every witness item is @58 65@, then
@82 58 20@ before the key, with the signature under the head @58 40@.
-}
pwitnessItems :: Term s (PByteString :--> PInteger :--> PBool)
pwitnessItems = phoistAcyclic $ pitemsEvery 103 $ \bytes offset ->
  psliceBS # offset # 5 # bytes #== pconstant "\x58\x65\x82\x58\x20"
    #&& psliceBS # (offset + 37) # 2 # bytes #== pconstant "\x58\x40"

-- | @head_width@, with the major type's first tag.
pheadWidth :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pheadWidth = phoistAcyclic $ plam $ \bytes offset base ->
  plet (pbyteAt bytes offset - base) $ \additional ->
    pif (additional #< 24) (pguard (0 #<= additional) 1) (pcaseInt (additional - 24) [2, 3, 5, 9])

-- | @head_argument@.
pheadArgument :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pheadArgument = phoistAcyclic $ plam $ \bytes offset width ->
  pif (width #== 1) (pmod # (pbyteAt bytes offset) # 32) $
    pif (width #== 2) (pbyteAt bytes (offset + 1)) $
      pif (width #== 3) (pbe2 # bytes # (offset + 1)) (pbe # bytes # (offset + 1) # (width - 1))

-- | @skip_bytes@.
pskipBytes :: Term s (PByteString :--> PInteger :--> PInteger)
pskipBytes = phoistAcyclic $ plam $ \bytes offset ->
  plet (pbyteAt bytes offset) $ \tag ->
    pif (tag #< 0x58) (offset + tag - 0x3f) $
      pif (tag #== 0x58) (offset + 2 + pbyteAt bytes (offset + 1)) $
        plet (pheadWidth # bytes # offset # 64) $ \width ->
          offset + width + pheadArgument # bytes # offset # width

-- | @skip_unsigned@.
pskipUnsigned :: Term s (PByteString :--> PInteger :--> PInteger)
pskipUnsigned = phoistAcyclic $ plam $ \bytes offset ->
  pif (pbyteAt bytes offset #< 24) (offset + 1) (offset + pheadWidth # bytes # offset # 0)

{- | @skip_assets@: the offset past a number of assets, each a name and a
quantity. Short and 1-byte-length names and all unsigned quantity heads are
stepped over in place.
-}
pskipAssets :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pskipAssets = phoistAcyclic $ plam $ \bytes ->
  pfix $ \self -> plam $ \offset count ->
    pif (count #== 0) offset $
      plet (pbyteAt bytes offset) $ \tag ->
        plet
          ( pif
              (tag #< 0x58)
              (offset + tag - 0x3f)
              (pif (tag #== 0x58) (offset + 2 + pbyteAt bytes (offset + 1)) (pskipBytes # bytes # offset))
          )
          $ \quantity ->
            self
              # pif
                (pbyteAt bytes quantity #< 24)
                (quantity + 1)
                (quantity + pcaseInt (pbyteAt bytes quantity - 24) [2, 3, 5, 9])
              # (count - 1)

{- | The offset past a map head at @offset@ and the entries it counts, handed
to a skipper: the shared tail of @skip_value@ and @skip_policies@.
-}
pskipMap ::
  Term s (PByteString :--> PInteger :--> PInteger :--> PInteger) ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger
pskipMap skipper bytes offset =
  plet (pheadWidth # bytes # offset # 160) $ \width ->
    skipper # bytes # (offset + width) # (pheadArgument # bytes # offset # width)

-- | @skip_policies@.
pskipPolicies :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pskipPolicies = phoistAcyclic $ pfix $ \self -> plam $ \bytes offset count ->
  pif
    (count #== 0)
    offset
    (self # bytes # plet (pskipBytes # bytes # offset) (pskipMap pskipAssets bytes) # (count - 1))

{- | @output_is_admissible@: the output item @[start, end)@ is a two-entry map
whose value, which runs to the item's end, is at most 5,000 bytes; or a
three-entry map whose value @[coin, assets]@ is at most 5,000 bytes and whose
third key is the datum's.
-}
poutputAdmissible :: Term s (PByteString :--> PInteger :--> PInteger :--> PBool)
poutputAdmissible = phoistAcyclic $ plam $ \bytes start end ->
  plet (pbyteAt bytes start) $ \mapHead ->
    plet (pskipBytes # bytes # (start + 2) + 1) $ \value ->
      pif
        (mapHead #== 0xa2)
        (end - value #<= 5000)
        ( mapHead #== 0xa3
            #&& pguard
              (pbyteAt bytes value #== 0x82)
              ( plet (plet (pskipUnsigned # bytes # (value + 1)) (pskipMap pskipPolicies bytes)) $ \valueEnd ->
                  valueEnd - value #<= 5000 #&& pbyteAt bytes valueEnd #== 2
              )
        )

{- | @script_is_native@: the script item @[start, end)@ is @82 00@ and a
byte string under a minimal head, running to the item's end.
-}
pscriptNative :: Term s (PByteString :--> PInteger :--> PInteger :--> PBool)
pscriptNative = phoistAcyclic $ plam $ \bytes start end ->
  psliceBS # start # 2 # bytes #== pconstant "\x82\x00"
    #&& plet
      (start + 2)
      ( \headOffset ->
          plet (pbyteAt bytes headOffset) $ \tag ->
            -- A tag below 40 never lands on the end: that needs tag 3f on
            -- an empty payload, where the byte read is the next item's head.
            pif (tag #< 0x58) (headOffset + tag - 0x3f #== end) $
              pif
                (tag #== 0x58)
                (plet (pbyteAt bytes (headOffset + 1)) $ \size -> 24 #<= size #&& headOffset + 2 + size #== end)
                ( tag #== 0x59
                    #&& plet (pbe2 # bytes # (headOffset + 1)) (\size -> 256 #<= size #&& headOffset + 3 + size #== end)
                )
      )

{- | @variable_items_admitted@: every item of a variable-width field, from the
offset to the field's end, passes the rule. The field's walk already proved
every item head.
-}
pvariableItems ::
  Term s ((PByteString :--> PInteger :--> PInteger :--> PBool) :--> PByteString :--> PInteger :--> PBool)
pvariableItems = phoistAcyclic $ plam $ \admits bytes start ->
  plet (plengthBS # bytes) $ \end ->
    ( pfix $ \self -> plam $ \offset ->
        pif
          (offset #== end)
          (pconstant True)
          ( plet (pbyteAt bytes offset) $ \tag ->
              plet (pskipBytes # bytes # offset) $ \itemEnd ->
                admits # bytes # (offset + pif (tag #< 0x58) 1 (pif (tag #== 0x58) 2 3)) # itemEnd
                  #&& self # itemEnd
          )
    )
      # start

{- | @mint_items_from@: every mint item is @82@, a 28-byte policy id after the
previous item's, and a non-empty map of assets that ends with the item. The
first item follows the empty policy id, which sorts before every 28-byte one.
-}
pmintItems :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PBool)
pmintItems = phoistAcyclic $ pfix $ \self -> plam $ \bytes end offset previous ->
  pif
    (offset #== end)
    (pconstant True)
    ( plet (pbyteAt bytes offset) $ \tag ->
        plet (pskipBytes # bytes # offset) $ \itemEnd ->
          plet (offset + pif (tag #< 0x58) 1 (pif (tag #== 0x58) 2 3)) $ \start ->
            pguard (pbyteAt bytes start #== 0x82) $
              pcanonicalHead # 64 # 26 # bytes # (start + 1) #$ plam $ \policyStart policyLength ->
                plet (psliceBS # policyStart # policyLength # bytes) $ \policy ->
                  pcanonicalHead # 160 # 26 # bytes # (policyStart + policyLength) #$ plam $ \assets count ->
                    plengthBS # policy #== 28
                      #&& 0 #< count
                      #&& previous #< policy
                      #&& pmintAssets # bytes # itemEnd # assets # count # pconstant True # pconstant ""
                      #&& self # bytes # end # itemEnd # policy
    )

{- | @mint_assets_are_valid@: each of the remaining assets is a name of at
most 32 bytes after the previous one and a non-zero quantity, both canonical,
and the last ends with the item.
-}
pmintAssets ::
  Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PBool :--> PByteString :--> PBool)
pmintAssets = phoistAcyclic $ pfix $ \self -> plam $ \bytes end offset remaining first previous ->
  pcanonicalHead # 64 # 26 # bytes # offset #$ plam $ \nameStart nameLength ->
    plet (psliceBS # nameStart # nameLength # bytes) $ \name ->
      pcanonicalInt # bytes # (nameStart + nameLength) #$ plam $ \next quantity ->
        plengthBS # name #<= 32
          #&& quantity #/= 0
          #&& (first #|| previous #< name)
          #&& pif
            (remaining #== 1)
            (next #== end)
            (next #< end #&& self # bytes # end # next # (remaining - 1) # pconstant False # name)
