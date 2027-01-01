{- | Shared constants, UTxO locators, and datum validators for the upgradable
@midgard_protocol_params@ UTxO and its rewarding updater validators.

Datum layout (@MidgardProtocolParams@, constructor 0, exact 8 fields):

0. @updater_script_hash@: 28-byte script hash of the active rewarding validator
   (index 0 for O(1) access in @protocol_params.spend@).
1. @updater_data@: opaque @Data@ owned by the active rewarding validator
   (initially @MultisigConfig { owners, threshold }@, replaceable by arbitrary
   governance configuration when @updater_script_hash@ is upgraded).
2. @min_fee_a@: L2 linear fee coefficient (@0 <= x < 2^64@).
3. @min_fee_b@: L2 fixed fee intercept (@0 <= x < 2^64@).
4. @pending_fee_update@: @Option<ScheduledFeeUpdate>@ where
   @ScheduledFeeUpdate = Constr 0 [min_fee_a, min_fee_b, activates_at]@
   (each field in @[0, 2^64)@).
5. @l1_slot_config@: @L1SlotConfigV1 { zero_time, zero_slot, slot_length }@.
6. @protocol_treasury_credential@: @Credential@ (@VerificationKey@ or @Script@
   wrapping a 28-byte hash).
7. @operator_allow_list@: @Option<List<PubKeyHash>>@ (last field; @None@ means
   permissionless, @Some(keys)@ is a strictly ascending unique list of 28-byte
   key hashes, possibly empty to pause new registrations).
-}
module Midgard.Lib.ProtocolParams (
  protocolParamsName,
  ponlyOutputWithProtocolParamsNft,
  pfindInputWithProtocolParamsNft,
  pfindProtocolParamsDatum,
  pfindProtocolParamsFees,
  pfindProtocolParamsSlotConfig,
  pfindProtocolParamsTreasury,
  pfindProtocolParamsAllowList,
  padmitsOperator,
  pfindProtocolParamsFeesAndSlotConfig,
  pblockSlotFromTime,
  psortedKeys28Len,
  pcheckProtocolParamsDatum,
) where

import Midgard.Lib.Context (pinlineDatum, pinput, poutput, pquantityIn)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstrFields,
  pcaseInt,
  pcaseList,
  pconstr,
  pevaluated,
  pfieldsN,
  pguard,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- | Singleton NFT asset name for the @midgard_protocol_params@ UTxO.
protocolParamsName :: Term s PByteString
protocolParamsName = pconstant "MIDGARD_PROTOCOL_PARAMS"

-- | Exclusive uint64 upper bound, @2^64@.
word64Bound :: Term s PInteger
word64Bound = pconstant 18_446_744_073_709_551_616

-- | Exclusive JS safe-integer upper bound, @2^53@ (@Number.MAX_SAFE_INTEGER + 1@).
safeIntBound :: Term s PInteger
safeIntBound = pconstant 9_007_199_254_740_992

-- | Whether an integer lies in @[0, 2^64)@.
pinWord64 :: Term s (PInteger :--> PBool)
pinWord64 = phoistAcyclic $ plam $ \x -> 0 #<= x #&& x #< word64Bound

-- | Whether an integer lies in @[0, 2^53)@ (exact JS safe-integer range).
pinSafeInt :: Term s (PInteger :--> PBool)
pinSafeInt = phoistAcyclic $ plam $ \x -> 0 #<= x #&& x #< safeIntBound

{- | The unique output holding the @MIDGARD_PROTOCOL_PARAMS@ NFT in quantity 1.
An output holding any other nonzero quantity of it, a second output holding
it, or no output holding it fails.
-}
ponlyOutputWithProtocolParamsNft :: Term s (PByteString :--> PBuiltinList PData :--> PData)
ponlyOutputWithProtocolParamsNft = phoistAcyclic $ plam $ \policy outputs ->
  plet (plam $ \output -> poutput output $ \_ value _ _ -> pquantityIn # policy # protocolParamsName # value) $ \quantityOf ->
    plet
      ( pfix $ \self -> plam $ \remaining ->
          pcaseList remaining (pconstant True) $ \output rest ->
            pif (quantityOf # output #== 0) (self # rest) (pconstant False)
      )
      $ \noneAfter ->
        ( pfix $ \self -> plam $ \remaining ->
            pnonEmpty remaining $ \output rest ->
              plet (quantityOf # output) $ \quantity ->
                pif
                  (quantity #== 0)
                  (self # rest)
                  (pguard (quantity #== 1 #&& noneAfter # rest) output)
        )
          # outputs

{- | The resolved output of the input holding the
@MIDGARD_PROTOCOL_PARAMS@ NFT in quantity 1. Fails when no input holds
it. Because the NFT is minted once (one-shot @init_ref@) and never burned, at
most one UTxO in the ledger holds it.
-}
pfindInputWithProtocolParamsNft :: Term s (PByteString :--> PBuiltinList PData :--> PData)
pfindInputWithProtocolParamsNft = phoistAcyclic $ plam $ \policy ->
  pfix $ \self -> plam $ \inputs ->
    pnonEmpty inputs $ \input rest ->
      pinput input $ \_ resolved ->
        pif
          (poutput resolved (\_ value _ _ -> pquantityIn # policy # protocolParamsName # value #== 1))
          resolved
          (self # rest)

{- | The inline datum of the input holding the @MIDGARD_PROTOCOL_PARAMS@ NFT in
quantity 1, unpacking @TxOut@ once. Fails when no input holds the NFT. Under
@S7@, the NFT is unique and always carries a validated inline
@MidgardProtocolParams@ datum.
-}
pfindProtocolParamsDatum :: Term s (PByteString :--> PBuiltinList PData :--> PData)
pfindProtocolParamsDatum = phoistAcyclic $ plam $ \policy ->
  pfix $ \self -> plam $ \inputs ->
    pnonEmpty inputs $ \input rest ->
      pinput input $ \_ resolved ->
        poutput resolved $ \_ value datum _ ->
          pif
            (pquantityIn # policy # protocolParamsName # value #== 1)
            (pinlineDatum datum)
            (self # rest)

-- | S7 authenticates the inline datum. Only the active fees are needed.
pfindProtocolParamsFees ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PData -> Term s a) ->
  Term s a
pfindProtocolParamsFees policy refs k =
  pats [2, 3] (pconstrFields (pfindProtocolParamsDatum # policy # refs)) $ \case
    [a, b] -> k a b
    _ -> perror

pfindProtocolParamsSlotConfig :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PData
pfindProtocolParamsSlotConfig policy refs =
  pat 5 (pconstrFields (pfindProtocolParamsDatum # policy # refs))

pfindProtocolParamsTreasury :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PData
pfindProtocolParamsTreasury policy refs =
  pat 6 (pconstrFields (pfindProtocolParamsDatum # policy # refs))

pfindProtocolParamsAllowList :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PData
pfindProtocolParamsAllowList policy refs =
  pat 7 (pconstrFields (pfindProtocolParamsDatum # policy # refs))

-- | S7 guarantees sorted keys, so the first larger key ends the search.
padmitsOperator :: Term s (PByteString :--> PData :--> PBool)
padmitsOperator = phoistAcyclic $ plam $ \operator opt ->
  pconstr opt $ \tag fields ->
    pif
      (tag #== 1)
      (pconstant True)
      ( ( pfix $ \self -> plam $ \keys ->
            pcaseList keys (pconstant False) $ \keyD more ->
              plet (pasByteStr # keyD) $ \key ->
                operator #== key #|| (key #< operator #&& self # more)
        )
          # (pasList # pat 0 fields)
      )

pfindProtocolParamsFeesAndSlotConfig ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PData -> Term s PData -> Term s a) ->
  Term s a
pfindProtocolParamsFeesAndSlotConfig policy refs k =
  pats [2, 3, 5] (pconstrFields (pfindProtocolParamsDatum # policy # refs)) $ \case
    [a, b, cfg] -> k a b cfg
    _ -> perror

-- | Floor division also covers slots before the configured origin.
pblockSlotFromTime :: Term s (PData :--> PInteger :--> PInteger)
pblockSlotFromTime = phoistAcyclic $ plam $ \cfg blockTime ->
  pats [0, 1, 2] (pconstrFields cfg) $ \case
    [timeD, slotD, lengthD] ->
      pasInt # slotD + pdiv # (blockTime - pasInt # timeD) # (pasInt # lengthD)
    _ -> perror

pvalidSlotConfig :: Term s (PData :--> PBool)
pvalidSlotConfig = phoistAcyclic $ plam $ \cfg ->
  pconstr cfg $ \tag fields ->
    pguard (tag #== 0) $
      pfieldsN 3 fields $ \case
        [timeD, slotD, lengthD] -> \more ->
          plet (pasInt # lengthD) $ \len ->
            pisEmpty more
              #&& pinSafeInt # (pasInt # timeD)
              #&& pinSafeInt # (pasInt # slotD)
              #&& 0 #< len
              #&& len #< safeIntBound
        _ -> const perror

{- | Strictly ascending unique list of 28-byte key hashes, returning its length
(@0@ for empty). Fails on non-28-byte, unsorted, or duplicate keys.
-}
psortedKeys28Len :: Term s (PBuiltinList PData :--> PInteger)
psortedKeys28Len = phoistAcyclic $ plam $ \keys ->
  pcaseList keys 0 $ \firstData rest ->
    plet (pasByteStr # firstData) $ \first ->
      pguard (plengthBS # first #== 28) $
        ( pfix $ \self -> plam $ \prev remaining len ->
            pcaseList remaining len $ \keyData more ->
              plet (pasByteStr # keyData) $ \key ->
                pguard (plengthBS # key #== 28 #&& prev #< key) $
                  self # key # more # (len + 1)
        )
          # first
          # rest
          # 1

{- | Exact @Credential@: @VerificationKey(28B)@ (constructor 0) or
@Script(28B)@ (constructor 1), with exactly one field.
-}
pvalidCredential28 :: Term s (PData :--> PBool)
pvalidCredential28 = phoistAcyclic $ plam $ \cred ->
  pconstr cred $ \tag fields ->
    (tag #== 0 #|| tag #== 1)
      #&& pnonEmpty fields (\hashD more -> pisEmpty more #&& plengthBS # (pasByteStr # hashD) #== 28)

{- | Exact @Option<ScheduledFeeUpdate>@ where
@ScheduledFeeUpdate = Constr 0 [min_fee_a, min_fee_b, activates_at]@ with each
field in @[0, 2^64)@.
-}
pvalidPendingFee :: Term s (PData :--> PBool)
pvalidPendingFee = phoistAcyclic $ plam $ \opt ->
  pconstr opt $ \tag fields ->
    pcaseInt
      tag
      [ pnonEmpty fields $ \sched more ->
          pisEmpty more
            #&& pconstr
              sched
              ( \sTag sFields ->
                  sTag #== 0
                    #&& pfieldsN
                      3
                      sFields
                      ( \case
                          [feeAD, feeBD, activatesAtD] -> \sMore ->
                            pisEmpty sMore
                              #&& pinWord64 # (pasInt # feeAD)
                              #&& pinWord64 # (pasInt # feeBD)
                              #&& pinWord64 # (pasInt # activatesAtD)
                          _ -> const (pconstant False)
                      )
              )
      , pisEmpty fields
      ]

-- | Exact @Option<List<PubKeyHash>>@ with strictly ascending unique 28-byte keys.
pvalidAllowList :: Term s (PData :--> PBool)
pvalidAllowList = phoistAcyclic $ plam $ \opt ->
  pconstr opt $ \tag fields ->
    pcaseInt
      tag
      [ pnonEmpty fields (\keysD more -> pisEmpty more #&& pevaluated (psortedKeys28Len # (pasList # keysD)) (pconstant True))
      , pisEmpty fields
      ]

{- | Validates an inline @MidgardProtocolParams@ datum in full (constructor 0,
exact 8 fields, every field validated except opaque @updater_data@) and hands
@(updater_script_hash, updater_data, min_fee_a, min_fee_b, pending_fee_update)@
to @k@ so callers never unpack the 8 fields twice.
-}
pcheckProtocolParamsDatum ::
  Term s PData ->
  (Term s PByteString -> Term s PData -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s PBool) ->
  Term s PBool
pcheckProtocolParamsDatum datum k =
  pconstr datum $ \tag fields ->
    pguard (tag #== 0) $
      pfieldsN 8 fields $ \case
        [updaterHashD, updaterDataD, feeAD, feeBD, pendingD, slotConfigD, treasuryD, allowListD] -> \more ->
          pnoMore more $
            plet (pasByteStr # updaterHashD) $ \updaterHash ->
              plet (pasInt # feeAD) $ \feeA ->
                plet (pasInt # feeBD) $ \feeB ->
                  plengthBS # updaterHash #== 28
                    #&& pinWord64 # feeA
                    #&& pinWord64 # feeB
                    #&& pvalidPendingFee # pendingD
                    #&& pvalidSlotConfig # slotConfigD
                    #&& pvalidCredential28 # treasuryD
                    #&& pvalidAllowList # allowListD
                    #&& k updaterHash updaterDataD feeA feeB pendingD
        _ -> const (pconstant False)
