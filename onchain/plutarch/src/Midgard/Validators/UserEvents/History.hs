{- | Port of @onchain/aiken/validators/user-events/history.ak@: one script per
event kind (deposit, withdrawal) with five handlers. Spending and minting
defer to the script's own zero withdrawal; the withdraw-zero observer checks
each list operation over the complete set of list inputs and the exact policy
mint, and keeps the two kinds' output claims apart.

Nodes this script writes under its policy, and their readers:

* every node is @Link { position, next, protected_until, payload }@ at the
  list's enterprise address, with no reference script, holding exactly its one
  list token;
* @Root@ carries @RootContent@, a node @Key(key)@ carries @Filler@ or
  @Order { facts }@.

They are read by position by @scheduler.spend@ (@porderInclusionTime@), by
the retirement observer (@retirement.retire_data@), by the retention validator
(@node_role.authenticated_absence@) and by the fraud-proof families
(@order_facts.capture_payload@, which casts the facts and the payload). Every
arm that writes one checks its shape exactly, so those readers can trust it. A
node this script spends is read by position: it was written by this script.
-}
module Midgard.Validators.UserEvents.History (history) where

import Data.ByteString qualified as BS
import Midgard.Env (Env (..))
import Midgard.Lib.Cast (Shape (..), pcast, pthen)
import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  plovelace,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  pscriptContext,
  pscriptHashOf,
  pzeroWithdrawalOf,
  txInputs,
  txMint,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txSignatories,
  txValidRange,
  txWithdrawals,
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
  pconstr,
  pconstrFields,
  pdropStatic,
  pguard,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  punpair,
 )
import Midgard.Lib.Interval (pclosedBounds)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as D
import PlutusTx.Builtins qualified as PlutusTx

-- Library constants -----------------------------------------------------------

-- | @ordering.max_protection_time@
maxProtectionTime :: Integer
maxProtectionTime = 9_223_372_036_854_775_807

{- | Serialised lengths the funding rules need, worked out once here.
@serialiseData@ encodes a constructor's fields, a list and a map with lengths
that add up, so the length of a value or datum whose shape the script has
checked exactly is these constants plus the lengths of its variable parts. A
one-byte @I 0@ stands for each variable part and is taken off again.
-}
cborLength :: D.Data -> Integer
cborLength = PlutusTx.lengthOfByteString . PlutusTx.serialiseData . PlutusTx.dataToBuiltinData

zeros :: Int -> D.Data
zeros n = D.B (BS.replicate n 0)

-- | @InlineDatum(Link { ..node, next: Some(#"ff" x 32), protected_until: max })@
worstLink :: D.Data -> D.Data -> Integer
worstLink position payload =
  cborLength (D.Constr 2 [D.Constr 0 [position, D.Constr 0 [D.B (BS.replicate 32 0xff)], D.I maxProtectionTime, payload]])

-- | The root's (key "", payload @RootContent@) and a filler's (32-byte key, 28-byte refund key).
rootWorstLength, fillerWorstLength :: Integer
rootWorstLength = worstLink (D.Constr 0 []) (D.Constr 0 [])
fillerWorstLength = worstLink (D.Constr 1 [zeros 32]) (D.Constr 1 [zeros 28])

{- | An Order's, without its event id, inclusion time, location and structural
lovelace.
-}
orderWorstBase :: Integer
orderWorstBase = worstLink (D.Constr 1 [zeros 32]) (D.Constr 2 [D.Constr 0 [D.I 0, D.I 0, D.I 0, D.I 0, zeros 28]]) - 4

{- | A value of lovelace and one token of the own policy (a 28-byte script
hash) with a name of the given length, without the lovelace.
-}
nodeValueBase :: Int -> Integer
nodeValueBase nameLength = cborLength (D.Map [(D.B "", D.Map [(D.B "", D.I 0)]), (zeros 28, D.Map [(zeros nameLength, D.I 1)])]) - 1

-- | The own policy's entry @(policy, [(32-byte key, 1)])@ in a value.
ownEntryLength :: Integer
ownEntryLength = cborLength (D.Map [(zeros 28, D.Map [(zeros 32, D.I 1)])]) - 1

-- | A lovelace-only value, without the lovelace.
lovelaceValueBase :: Integer
lovelaceValueBase = cborLength (D.Map [(D.B "", D.Map [(D.B "", D.I 0)])]) - 1

{- | @Inline { payload }@ without the payload; @External { 32-byte hash }@;
@EventData@ with a 32-byte key and a 28-byte credential, without its payload.
-}
inlineLocationBase, externalLocationLength, eventDataBase :: Integer
inlineLocationBase = cborLength (D.Constr 0 [D.I 0]) - 1
externalLocationLength = cborLength (D.Constr 1 [zeros 32])
eventDataBase = cborLength (D.Constr 0 [zeros 32, D.I 0, D.Constr 0 [zeros 28]]) - 1

-- | @NoDatum@ and @DatumHash(32 bytes)@.
noDatumLength, datumHashLength :: Integer
noDatumLength = cborLength (D.Constr 0 [])
datumHashLength = cborLength (D.Constr 1 [zeros 32])

-- The validator ---------------------------------------------------------------

type Entries = PBuiltinList (PBuiltinPair PData PData)

data Params s = Params
  { hubOracle :: Term s PData
  , kind :: Term s PData
  , retention :: Term s PData
  , retireObserver :: Term s PData
  , oneShot :: Term s PData
  , duration :: Term s PData
  , inlineLimit :: Term s PData
  , maxBytes :: Term s PData
  , maxNodes :: Term s PData
  }

data Ctx s = Ctx
  { scriptUnstaked :: Term s (PByteString :--> PData :--> PBool)
  , tokens :: Term s (PByteString :--> Entries :--> Entries)
  , singleToken :: Term s (PByteString :--> PInteger :--> Entries :--> PBool)
  , onlyAsset :: Term s (PByteString :--> PByteString :--> Entries :--> PBool)
  , intLength :: Term s (PInteger :--> PInteger)
  , ownInputs :: Term s (PByteString :--> PBuiltinList PData :--> PInteger)
  , writtenLink :: Term s WrittenLink
  , others :: Term s (PByteString :--> PByteString :--> Entries :--> Entries :--> PInteger :--> (PBuiltinList PInteger :--> PInteger :--> PUnit) :--> PUnit)
  , distinct :: Term s (PBuiltinList PInteger :--> PInteger :--> PInteger :--> PBool)
  , rewardingRedeemer :: Term s (PByteString :--> Entries :--> PData)
  , inputs :: Term s (PBuiltinList PData)
  , refs :: Term s (PBuiltinList PData)
  , outputs :: Term s (PBuiltinList PData)
  , mint :: Term s Entries
  , withdrawals :: Term s Entries
  , range :: Term s PData
  , signatories :: Term s (PBuiltinList PData)
  , redeemers :: Term s Entries
  }

{- | @user_events/history.history@: spend, mint, withdraw and publish; every
other purpose fails. Parameters, in blueprint order: @hub_oracle@, @kind@,
@retention_address@, @retirement_observer@, @one_shot@,
@protection_duration@, @inline_limit@, @max_payload_bytes@,
@max_payload_nodes@. They are trusted and read where used.
-}
history :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
history env = plam $ \hubOracle kind retention retireObserver oneShot duration inlineLimit maxBytes maxNodes ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ -- Minting: [policy]. The own observer withdraws zero.
        pcheck (pzeroWithdrawalOf # (pasByteStr # pat 0 purposeFields) # (pasMap # pat txWithdrawals tx))
      , pspend tx redeemer (pat 0 purposeFields)
      , pobserve env Params {..} tx redeemer (pat 0 purposeFields)
      , -- Publish: [index, certificate]. Only a registration
        -- (`RegisterCredential`, constructor 0).
        pcheck (pconstr (pat 1 purposeFields) (\tag _ -> tag #== 0))
      ]

{- | Spending: the redeemer is the index of the own input, and the observer of
its payment credential withdraws zero. The own input pays to this script, so
its credential is @Script(own hash)@; L8: the withdrawal walk stops at the
first key credential.
-}
pspend :: Term s (PBuiltinList PData) -> Term s PData -> Term s PData -> Term s PUnit
pspend tx redeemer ownRef =
  pnonEmpty tx $ \inputsD afterInputs ->
    -- `at_8x` fails on a negative index and past the end.
    pinput (pindexFrom0 (pasInt # redeemer) (pasList # inputsD)) $ \ref resolved ->
      pguard (poutRefEq # ref # ownRef) $
        pcheck (pzeroWithdrawalOf # pscriptHashOf (pat 0 (pconstrFields resolved)) # (pasMap # pat 5 afterInputs))

-- | The observer: @Initialize@ (0) or @Apply@ (1).
pobserve :: Env -> Params s -> Term s (PBuiltinList PData) -> Term s PData -> Term s PData -> Term s PUnit
pobserve env p tx redeemer credential =
  pconstr credential $ \credentialTag credentialFields ->
    pguard (credentialTag #== 1) $
      plet (pasByteStr # pat 0 credentialFields) $ \own ->
        pats [txInputs, txReferenceInputs, txOutputs, txMint, txWithdrawals, txValidRange, txSignatories, txRedeemers] tx $ \case
          [inputsD, refsD, outputsD, mintD, withdrawalsD, range, signatoriesD, redeemersD] ->
            pwithCtx inputsD refsD outputsD mintD withdrawalsD range signatoriesD redeemersD $ \t ->
              -- The redeemer is read by position (D1); its constructor
              -- selects the arm.
              pconstr redeemer $ \tag fields ->
                pcaseInt tag [pinitialize env p t own fields, papply env p t own fields]
          _ -> perror

{- | The transaction's fields the observer reads, and the helpers more than one
arm uses. The helpers are bound here, when the observer runs, rather than
hoisted: a hoisted term is evaluated whatever the purpose, and spending runs
once per list input.
-}
pwithCtx ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  (Ctx s -> Term s PUnit) ->
  Term s PUnit
pwithCtx inputsD refsD outputsD mintD withdrawalsD range signatoriesD redeemersD k =
  plet (pasList # inputsD) $ \inputs ->
    plet (pasList # outputsD) $ \outputs ->
      plet lscriptUnstaked $ \scriptUnstaked ->
        plet ltokens $ \tokens ->
          plet lisSingleToken $ \singleToken ->
            plet (lisOnlyAsset singleToken) $ \onlyAsset ->
              plet pintLength $ \intLength ->
                plet pownInputs $ \ownInputs ->
                  plet (pwrittenLink scriptUnstaked) $ \writtenLink ->
                    plet prewardingRedeemer $ \rewardingRedeemer ->
                      plet (pothers rewardingRedeemer) $ \others ->
                        plet pdistinct $ \distinct ->
                          k
                            Ctx
                              { scriptUnstaked
                              , tokens
                              , singleToken
                              , onlyAsset
                              , intLength
                              , ownInputs
                              , writtenLink
                              , others
                              , distinct
                              , rewardingRedeemer
                              , inputs
                              , refs = pasList # refsD
                              , outputs
                              , mint = pasMap # mintD
                              , withdrawals = pasMap # withdrawalsD
                              , range
                              , signatories = pasList # signatoriesD
                              , redeemers = pasMap # redeemersD
                              }

-- Initialize ------------------------------------------------------------------

{- | @Initialize { nonce_input_index, root_output_index }@
(@admission.initialize@, @mutation.initialize@): the one-shot is spent, no list
input is, and the root is written with exactly one root token minted.
-}
pinitialize :: Env -> Params s -> Ctx s -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s PUnit
pinitialize env p t own fields =
  pnonEmpty fields $ \nonceIndexD afterNonce ->
    pguard (pinput (pindexFrom0 (pasInt # nonceIndexD) t.inputs) (\ref _ -> poutRefEq # ref # p.oneShot)) $
      pguard (t.ownInputs # own # t.inputs #== 0) $
        pprotection env p t $ \_ _ protectedUntil ->
          pcheck $
            t.writtenLink # own # pindexFrom0 (pasInt # pat 0 afterNonce) t.outputs #$ plam $ \value position next protectedUntilD payload ->
              -- Written: exactly `Link { Root, None, protected_until,
              -- RootContent }`. Every later operation splices from the root.
              pisUnit 0 position
                #&& pisUnit 1 next
                #&& pasInt # protectedUntilD #== protectedUntil
                #&& pvalidProtection protectedUntil
                #&& pisUnit 0 payload
                #&& t.singleToken # pconstant "" # 1 # (t.tokens # own # t.mint)
                -- `valid_filler_value(value, policy, "")`; it implies the
                -- token check of `authenticate`.
                #&& pnonEmpty
                  (pasMap # value)
                  ( \adaEntry rest ->
                      plet (padaOf adaEntry) $ \ada ->
                        0 #< ada
                          #&& t.onlyAsset # own # pconstant "" # rest
                          -- `node_is_funded`
                          #&& pfunded env ada (pconstant (nodeValueBase 0 + rootWorstLength) + t.intLength # ada)
                  )

-- Apply -----------------------------------------------------------------------

{- | @Apply { hub_reference_index, operation }@: the hub oracle names this
script's policy and its enterprise address as the list of its kind, then the
operation runs. The hub datum is read by position.
-}
papply :: Env -> Params s -> Ctx s -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s PUnit
papply env p t own fields =
  pnonEmpty fields $ \hubIndexD afterHubIndex ->
    plet (pasInt # hubIndexD) $ \hubIndex ->
      -- Hub fields 7 (deposit), 8 (withdrawal), 17 (deposit_addr), 18
      -- (withdrawal_addr). Only the own kind's address is read.
      pnonEmpty (pdropStatic 7 (phubFields t.onlyAsset # (pasByteStr # p.hubOracle) # t.refs # hubIndex)) $ \depositPolicy afterDeposit ->
        pnonEmpty afterDeposit $ \withdrawalPolicy afterWithdrawal ->
          plet (pdropStatic 8 afterWithdrawal) $ \fromAddress17 ->
            plet (pconstr p.kind (\tag _ -> tag)) $ \kindTag ->
              plet (kindTag #== 0) $ \isDeposit ->
                pguard
                  ( pasByteStr # pif isDeposit depositPolicy withdrawalPolicy #== own
                      -- `== address.from_script(own)`, compared by its parts.
                      #&& t.scriptUnstaked # own # pif isDeposit (pat 0 fromAddress17) (pat 1 fromAddress17)
                  )
                  $ plet (pasByteStr # pif isDeposit withdrawalPolicy depositPolicy)
                  $ \other ->
                    pconstr (pat 0 afterHubIndex) $ \operation operationFields ->
                      pif
                        (operation #== 4)
                        (pretireOrders p t own other hubIndex operationFields)
                        (pmutate env p t own other kindTag operation operationFields)

-- | The helpers only the list mutations use, bound when one runs.
data Mut s = Mut
  { spent :: Term s SpentNode
  , continued :: Term s Continued
  , admitOrder :: Term s AdmitOrder
  , refundPaid :: Term s (PByteString :--> PData :--> PByteString :--> PByteString :--> PData :--> PBool)
  , lower :: Term s PInteger
  , upper :: Term s PInteger
  , protectedUntil :: Term s PInteger
  }

{- | The four list mutations. @InsertFiller@ (0) and @InsertOrder@ (1) read the
same fields 0 to 2 and share one insert; @PromoteFiller@ (2) and
@ReclaimFiller@ (3). Each claims two outputs, fields 1 and 2 (fields 2 and 3
for @ReclaimFiller@), checked against the other kind's claims first. Any other
operation fails.
-}
pmutate :: Env -> Params s -> Ctx s -> Term s PByteString -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PUnit
pmutate env p t own other kindTag operation fields =
  pnonEmpty fields $ \f0 afterF0 ->
    pnonEmpty afterF0 $ \f1 afterF1 ->
      pnonEmpty afterF1 $ \f2 afterF2 ->
        plet (operation #== 3) $ \isReclaim ->
          plet (pasInt # pif isReclaim f2 f1) $ \claimA ->
            plet (pasInt # pif isReclaim (pat 0 afterF2) f2) $ \claimB ->
              -- The pairs of claims are distinct, so `predecessor_output_index
              -- != new_output_index`, `refund_output_index !=
              -- order_output_index` and `predecessor_output_index !=
              -- refund_output_index` hold.
              pexclusive t own other claimA claimB
                `pthen` pprotection env p t (\lower upper protectedUntil ->
                  plet (pspentNode t) $ \spent ->
                    plet (pcontinued t.writtenLink) $ \continued ->
                      plet (padmit env t.intLength t.singleToken t.onlyAsset) $ \admitOrder ->
                        plet (ppaysRefund t.onlyAsset) $ \refundPaid ->
                          let m = Mut {spent, continued, admitOrder, refundPaid, lower, upper, protectedUntil}
                           in pcheck $
                                pvalidProtection protectedUntil
                                  #&& pif
                                    (operation #<= 1)
                                    (pinsertOp env p t m own kindTag operation (pasInt # f0) claimA claimB afterF2)
                                    ( pcaseInt
                                        (operation - 2)
                                        [ ppromoteOp p t m own kindTag (pasInt # f0) claimA claimB afterF2
                                        , plet (pasInt # f0) $ \predIn -> preclaimOp t m own predIn (pasInt # f1) claimA claimB
                                        ]
                                    ))

{- | @InsertFiller { predecessor_input_index, predecessor_output_index,
filler_output_index }@ and @InsertOrder { .., order_output_index,
nonce_input_index, external_reference_index }@: @mutation.insert@, then the
filler's or the order's own rules. @rest@ holds the fields after the third.
-}
pinsertOp :: Env -> Params s -> Ctx s -> Mut s -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PBool
pinsertOp env p t m own kindTag operation predIn predOut newOut rest =
  pinput (pindexFrom0 predIn t.inputs) $ \_ predOutput ->
    pnode m own predOutput $ \pred ->
      t.writtenLink # own # pindexFrom0 newOut t.outputs #$ plam $ \value position next protectedUntilD payload ->
        plet (pkeyOf position) $ \key ->
          plengthBS # key #== 32
            #&& pasInt # protectedUntilD #== m.protectedUntil
            #&& pred.prot #<= m.lower
            #&& t.ownInputs # own # t.inputs #== 1
            #&& t.singleToken # key # 1 # (t.tokens # own # t.mint)
            -- `contains_gap`
            #&& (pred.posTag #== 0 #|| pred.name #< key)
            #&& pcaseInt pred.nextTag [key #< pred.nextKey, pconstant True]
            -- `node.next == predecessor.next`, written exactly. The rest of
            -- the new node's `valid_link` follows from the predecessor's and
            -- the gap.
            #&& psameNext next pred.nextTag pred.nextKey
            -- `preserves_predecessor(.., Some(key), protected_until)`
            #&& m.continued # own # pred.value # pred.posTag # pred.name # pred.payload # pindexFrom0 predOut t.outputs # 0 # key # m.protectedUntil
            -- The new node's tokens are checked with its value.
            #&& pcaseInt
              operation
              [ -- Written: `Filler { refund_key }`, exactly one field. The
                -- retention validator and a later promotion or reclaim read it.
                pconstr payload (\tag refundFields -> tag #== 1 #&& pnonEmpty refundFields (\refundKey more -> pisEmpty more #&& plengthBS # (pasByteStr # refundKey) #== 28))
                  -- `valid_filler_value`, which implies the token check of
                  -- `authenticate`, then `node_is_funded`.
                  #&& pnonEmpty
                    (pasMap # value)
                    ( \adaEntry assets ->
                        plet (padaOf adaEntry) $ \ada ->
                          0 #< ada
                            #&& t.onlyAsset # own # key # assets
                            #&& pfunded env ada (pconstant (nodeValueBase 32 + fillerWorstLength) + t.intLength # ada)
                    )
              , pnonEmpty rest $ \nonceD afterNonce ->
                  m.admitOrder # kindTag # own # t.inputs # t.refs # p.retention # (pasInt # p.inlineLimit) # (pasInt # p.maxBytes) # (pasInt # p.maxNodes) # m.upper # value # key # payload # (pasInt # nonceD) # pat 0 afterNonce
              ]

{- | @PromoteFiller { filler_input_index, order_output_index,
refund_output_index, nonce_input_index, external_reference_index }@
(@mutation.replace@): the written Order replaces the spent filler at its key;
@admit@; the filler's lovelace is refunded.
-}
ppromoteOp :: Params s -> Ctx s -> Mut s -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PBool
ppromoteOp p t m own kindTag fillerIn orderOut refundOut rest =
  pinput (pindexFrom0 fillerIn t.inputs) $ \_ spentOutput ->
    pnode m own spentOutput $ \before ->
      t.writtenLink # own # pindexFrom0 orderOut t.outputs #$ plam $ \value position next protectedUntilD payload ->
        before.posTag #== 1
          #&& pasInt # protectedUntilD #== m.protectedUntil
          #&& before.prot #<= m.lower
          #&& t.ownInputs # own # t.inputs #== 1
          #&& pisEmpty (t.tokens # own # t.mint)
          -- Same position and successor, written exactly.
          #&& psamePosition position 1 before.name
          #&& psameNext next before.nextTag before.nextKey
          -- The filler, read by position: `Filler { refund_key }`.
          #&& pconstr
            before.payload
            ( \tag refundFields ->
                tag #== 1
                  #&& plet
                    (pasByteStr # pat 0 refundFields)
                    ( \refundKey ->
                        pnonEmpty rest (\nonceD afterNonce -> m.admitOrder # kindTag # own # t.inputs # t.refs # p.retention # (pasInt # p.inlineLimit) # (pasInt # p.maxBytes) # (pasInt # p.maxNodes) # m.upper # value # before.name # payload # (pasInt # nonceD) # pat 0 afterNonce)
                          #&& m.refundPaid # own # before.value # before.name # refundKey # pindexFrom0 refundOut t.outputs
                    )
            )

{- | @ReclaimFiller { predecessor_input_index, filler_input_index,
predecessor_output_index, refund_output_index }@ (@admission.reclaim_filler@,
@mutation.remove@).
-}
preclaimOp :: Ctx s -> Mut s -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PBool
preclaimOp t m own predIn fillerIn predOut refundOut =
  pinput (pindexFrom0 predIn t.inputs) $ \_ predOutput ->
    pinput (pindexFrom0 fillerIn t.inputs) $ \_ removedOutput ->
      pnode m own predOutput $ \pred ->
        pnode m own removedOutput $ \removed ->
          removed.posTag #== 1
            #&& pred.prot #<= m.lower
            #&& removed.prot #<= m.lower
            -- `exact_inputs` with both references: L1, two indices name the
            -- same input only when equal.
            #&& predIn #/= fillerIn
            #&& t.ownInputs # own # t.inputs #== 2
            #&& pred.nextTag #== 0
            #&& pred.nextKey #== removed.name
            #&& t.singleToken # removed.name # (-1) # (t.tokens # own # t.mint)
            #&& m.continued # own # pred.value # pred.posTag # pred.name # pred.payload # pindexFrom0 predOut t.outputs # removed.nextTag # pif (removed.nextTag #== 0) removed.nextKey (pconstant "") # m.protectedUntil
            -- The filler, read by position: `Filler { refund_key }`.
            #&& pconstr
              removed.payload
              ( \tag refundFields ->
                  tag #== 1
                    #&& plet
                      (pasByteStr # pat 0 refundFields)
                      ( \refundKey ->
                          psigned refundKey t.signatories
                            #&& m.refundPaid # own # removed.value # removed.name # refundKey # pindexFrom0 refundOut t.outputs
                      )
              )

{- | @RetireOrders { predecessor_output_indices, funds_output_indices,
structural_refund_output_indices }@: the retirement observer withdraws zero
and its redeemer names the same hub reference and claims the same outputs, in
order. The claims of both kinds are distinct and inside the outputs. The
retirement observer checks the retirement itself.
-}
pretireOrders :: Params s -> Ctx s -> Term s PByteString -> Term s PByteString -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PUnit
pretireOrders p t own other hubIndex fields =
  pats [0, 1, 2] fields $ \case
    [predsD, fundsD, structuralD] ->
      plet (pasByteStr # p.retireObserver) $ \retire ->
        pguard (pzeroWithdrawalOf # retire # t.withdrawals) $
          plet (pforce (punsafeBuiltin PLC.LengthOfArray) # (pforce (punsafeBuiltin PLC.ListToArray) # t.outputs)) $ \outputCount ->
            t.others # own # other # t.withdrawals # t.redeemers # outputCount
              #$ plam
              $ \others otherCount ->
                -- `retirement.Args { hub_reference_index, action }`, read by
                -- position as the retirement observer reads it.
                pconstr (t.rewardingRedeemer # retire # t.redeemers) $ \argsTag args ->
                  pguard (argsTag #== 0) $
                    pnonEmpty args $ \argsHubIndex afterArgsHubIndex ->
                      pguard (pasInt # argsHubIndex #== hubIndex) $
                        pconstr (pat 0 afterArgsHubIndex) $ \actionTag action ->
                          -- [confirmed_reference_index, segments, ..]
                          pnonEmpty action $ \_ afterConfirmed ->
                            pnonEmpty afterConfirmed $ \segmentsD afterSegments ->
                              plet (plam $ \claimed count -> pcheck (t.distinct # claimed # count # outputCount)) $ \done ->
                                pmatchPredecessors # (pasList # segmentsD) # (pasList # predsD) # outputCount # others # otherCount
                                  #$ plam
                                  $ \claimed count ->
                                    pcaseInt
                                      actionTag
                                      [ -- AbsorbDeposits { .., structural_refund_output_indices,
                                        --   consolidated_reserve_output_index }
                                        pnonEmpty (pasList # fundsD) $ \only afterOnly ->
                                          plet (pasInt # only) $ \reserveOut ->
                                            pguard (pisEmpty afterOnly #&& reserveOut #== pasInt # pat 1 afterSegments #&& pinRange reserveOut outputCount) $
                                              pmatchRefunds # (pasList # pat 0 afterSegments) # (pasList # structuralD) # outputCount # (pconsBuiltin # reserveOut # claimed) # (count + 1) # done
                                      , -- SettleWithdrawals { .., items, block_proofs }: no
                                        -- structural refunds, and the reserve output is not read.
                                        pguard (pisEmpty (pasList # structuralD)) $
                                          pmatchFunds # (pasList # pat 0 afterSegments) # (pasList # fundsD) # outputCount # claimed # count # done
                                      ]
    _ -> perror

-- Structural mutations --------------------------------------------------------

-- | A node this script spends, read by position.
data Node s = Node
  { posTag :: Term s PInteger
  -- ^ 0 for @Root@, 1 for @Key@
  , name :: Term s PByteString
  -- ^ the token name: @""@ for the root, the key otherwise
  , nextTag :: Term s PInteger
  -- ^ 0 for @Some@, 1 for @None@
  , nextKey :: Term s PByteString
  -- ^ read only when 'nextTag' is 0
  , prot :: Term s PInteger
  , payload :: Term s PData
  , value :: Term s PData
  }

type SpentNode = PByteString :--> PData :--> (PInteger :--> PByteString :--> PInteger :--> PBuiltinList PData :--> PInteger :--> PData :--> PData :--> PBool) :--> PBool

-- | 'pspentNode' through its bound form.
pnode :: Mut s -> Term s PByteString -> Term s PData -> (Node s -> Term s PBool) -> Term s PBool
pnode m own output k =
  m.spent # own # output #$ plam $ \posTag name nextTag nextFields prot payload value ->
    k Node {posTag, name, nextTag, nextKey = pasByteStr # pat 0 nextFields, prot, payload, value}

{- | @ordering.authenticate@ of an output this transaction spends. Its datum is
read by position (the cast is not repeated: this script wrote it); its address,
reference script, @valid_link@ and token checks are kept. Passes on the
position's tag and token name, the successor's tag and fields, the protection,
the payload and the value.
-}
pspentNode :: Ctx s -> Term s SpentNode
pspentNode t = plam $ \own output k ->
  poutput output $ \address value datum referenceScript ->
    pguard (t.scriptUnstaked # own # address #&& pnoReferenceScript referenceScript) $
      pnonEmpty (pconstrFields (pinlineDatum datum)) $ \positionD afterPosition ->
        pnonEmpty afterPosition $ \nextD afterNext ->
          pnonEmpty afterNext $ \protD afterProt ->
            pconstr positionD $ \posTag positionFields ->
              pconstr nextD $ \nextTag nextFields ->
                plet (pcaseInt posTag [pconstant "", pasByteStr # pat 0 positionFields]) $ \name ->
                  plet (pasInt # protD) $ \prot ->
                    pguard
                      ( -- `valid_link`
                        0 #<= prot
                          #&& prot #<= pconstant maxProtectionTime
                          #&& (posTag #== 0 #|| plengthBS # name #== 32)
                          #&& pcaseInt nextTag [plet (pasByteStr # pat 0 nextFields) (\successor -> plengthBS # successor #== 32 #&& (posTag #== 0 #|| name #< successor)), pconstant True]
                          -- The policy's tokens are exactly [(name, 1)]. L3: the
                          -- Ada entry is first.
                          #&& pnonEmpty (pasMap # value) (\_ rest -> t.singleToken # name # 1 # (t.tokens # own # rest))
                      )
                      $ k # posTag # name # nextTag # nextFields # prot # pat 0 afterProt # value

type WrittenLink = PByteString :--> PData :--> (PData :--> PData :--> PData :--> PData :--> PData :--> PBool) :--> PBool

{- | An output this transaction writes as a node: at the list's enterprise
address, with no reference script and an inline datum of exactly
@Link { position, next, protected_until, payload }@. Passes on the value and
the four fields; each caller fixes their shape.
-}
pwrittenLink :: Term s (PByteString :--> PData :--> PBool) -> Term s WrittenLink
pwrittenLink scriptUnstaked = plam $ \own output k ->
  poutput output $ \address value datum referenceScript ->
    pguard (scriptUnstaked # own # address #&& pnoReferenceScript referenceScript) $
      pconstr (pinlineDatum datum) $ \tag fields ->
        pguard (tag #== 0) $
          pnonEmpty fields $ \position f1 ->
            pnonEmpty f1 $ \next f2 ->
              pnonEmpty f2 $ \protectedUntil f3 ->
                pnonEmpty f3 $ \payload f4 ->
                  pnoMore f4 $ k # value # position # next # protectedUntil # payload

type Continued = PByteString :--> PData :--> PInteger :--> PByteString :--> PData :--> PData :--> PInteger :--> PByteString :--> PInteger :--> PBool

{- | @ordering.preserves_predecessor@: the continued predecessor is the spent
one (value, position tag and name, payload) with only its successor and
protection replaced, and the same value. Its tokens and the rest of its
@valid_link@ follow from the spent node's, given the caller's checks of the
successor and of the protection. The successor's key is read only for
@Some@ (0).
-}
pcontinued :: Term s WrittenLink -> Term s Continued
pcontinued writtenLink = plam $ \own predValue predTag predName predPayload output nextTag nextKey protectedUntil ->
  writtenLink # own # output #$ plam $ \value position next protectedUntilD payload ->
    -- Both values are ledger-built; compared as `Data`, as Aiken does.
    value #== predValue
      #&& psamePosition position predTag predName
      #&& psameNext next nextTag nextKey
      #&& pasInt # protectedUntilD #== protectedUntil
      #&& payload #== predPayload

-- | The key of a written position, which must be exactly @Key(bytes)@.
pkeyOf :: Term s PData -> Term s PByteString
pkeyOf position =
  pconstr position $ \tag fields ->
    pguard (tag #== 1) $ pnonEmpty fields $ \key more -> pnoMore more (pasByteStr # key)

-- | A written position is exactly @Root@ (0) or @Key(name)@ (1), as expected.
psamePosition :: Term s PData -> Term s PInteger -> Term s PByteString -> Term s PBool
psamePosition position expectedTag expectedName =
  pconstr position $ \tag fields ->
    tag #== expectedTag
      #&& pcaseInt tag [pisEmpty fields, pnonEmpty fields (\key more -> pisEmpty more #&& pasByteStr # key #== expectedName)]

-- | A written successor is exactly @Some(key)@ (0) or @None@ (1), as expected.
psameNext :: Term s PData -> Term s PInteger -> Term s PByteString -> Term s PBool
psameNext next expectedTag expectedKey =
  pconstr next $ \tag fields ->
    tag #== expectedTag
      #&& pcaseInt tag [pnonEmpty fields (\key more -> pisEmpty more #&& pasByteStr # key #== expectedKey), pisEmpty fields]

-- | Whether a @Data@ is exactly the constructor with this index and no field.
pisUnit :: Integer -> Term s PData -> Term s PBool
pisUnit index d = pconstr d $ \tag fields -> tag #== pconstant index #&& pisEmpty fields

{- | @mutation.protection@: the inclusive bounds of a closed range at most
@max_validity_range_length@ long, and the protection every written node gets.
-}
pprotection :: Env -> Params s -> Ctx s -> (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pprotection env p t k =
  pclosedBounds env.maxValidityRangeLength t.range $ \lower upper ->
    plet (upper + pasInt # p.duration) $ \protectedUntil -> k lower upper protectedUntil

-- | The protection bound of @valid_link@.
pvalidProtection :: Term s PInteger -> Term s PBool
pvalidProtection protectedUntil = 0 #<= protectedUntil #&& protectedUntil #<= pconstant maxProtectionTime

{- | The number of inputs at the list's payment credential, @Script(own)@, of
any stake credential (@mutation.exact_inputs@ compares the count; each input
the operation names is a node, so at that credential).
-}
pownInputs :: Term s (PByteString :--> PBuiltinList PData :--> PInteger)
pownInputs = plam $ \own inputs ->
  ( pfix $ \self -> plam $ \remaining count ->
      pcaseList remaining count $ \input rest ->
        pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields (pat 1 (pconstrFields input)))))) $ \tag fields ->
          self # rest # pif (pasByteStr # pat 0 fields #== own #&& tag #== 1) (count + 1) count
  )
    # inputs
    # 0

-- Filler refund ---------------------------------------------------------------

{- | @funding.pays_filler_refund@: the filler holds lovelace and its token only,
and the refund output pays all its lovelace to the refund key's enterprise
address, with no datum and no reference script.
-}
ppaysRefund :: Term s (PByteString :--> PByteString :--> Entries :--> PBool) -> Term s (PByteString :--> PData :--> PByteString :--> PByteString :--> PData :--> PBool)
ppaysRefund onlyAsset = plam $ \own fillerValue key refundKey refund ->
  plengthBS # refundKey #== 28
    #&& pnonEmpty
      (pasMap # fillerValue)
      ( \adaEntry rest ->
          plet (padaOf adaEntry) $ \ada ->
            0 #< ada
              #&& onlyAsset # own # key # rest
              #&& poutput
                refund
                ( \address refundValue datum referenceScript ->
                    pnonEmpty
                      (pconstrFields address)
                      ( \credential afterCredential ->
                          pconstr credential (\tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== refundKey)
                            #&& pconstr (pat 0 afterCredential) (\tag _ -> tag #== 1)
                      )
                      -- `NoDatum` is constructor 0.
                      #&& pconstr datum (\tag _ -> tag #== 0)
                      #&& pnoReferenceScript referenceScript
                      -- L3: the Ada entry is first.
                      #&& pnonEmpty (pasMap # refundValue) (\refundAda more -> pisEmpty more #&& padaOf refundAda #== ada)
                )
      )

-- Admission of an Order -------------------------------------------------------

{- | @order_facts.admit@ of the Order written at the order output, with value
@value@, key @key@ and payload @content@ (the caller has checked the link
around it). Arguments: the kind's constructor index, the own policy, the
inputs, the reference inputs, the retention address, the inline limit, the
payload byte and node limits, the range's upper bound, the order's value, key
and content, the nonce input index and @external_reference_index@.

Written: @Order { facts }@ and @Facts@ exactly, and an inline payload exactly
of the kind's payload type, every field of its kind; an external payload's
shape is fixed too (see its branch).
-}
type AdmitOrder =
  PInteger
    :--> PByteString
    :--> PBuiltinList PData
    :--> PBuiltinList PData
    :--> PData
    :--> PInteger
    :--> PInteger
    :--> PInteger
    :--> PInteger
    :--> PData
    :--> PByteString
    :--> PData
    :--> PInteger
    :--> PData
    :--> PBool

padmit :: Env -> Term s (PInteger :--> PInteger) -> Term s (PByteString :--> PInteger :--> Entries :--> PBool) -> Term s (PByteString :--> PByteString :--> Entries :--> PBool) -> Term s AdmitOrder
padmit env intLength singleToken onlyAsset
  -- An accepted deposit holds at most `max_tokens_allowed_in_deposits` assets
  -- with the Ada entry, so its value has at most that many entries plus the
  -- own policy's: below 24, the CBOR head of the value's map and of the
  -- original's is one byte, which the deposit's length arithmetic relies on.
  | env.maxTokensAllowedInDeposits >= 23 = error "Midgard.Validators.UserEvents.History: max_tokens_allowed_in_deposits must be below 23"
  | otherwise = plam $ \kindTag own inputs refs retention inlineLimit maxBytes maxNodes upper value key content nonceIndex external ->
  plet pnodes $ \nodesOf ->
    plet pdecodableCredential $ \credentialOk ->
      plet (pdecodableAddress credentialOk) $ \addressOk ->
        plet ppayableDatumLength $ \datumLength ->
          padmitWith Admit {envOf = env, singleTokenOf = singleToken, onlyAssetOf = onlyAsset, lengthOf = intLength, nodesOf, credentialOk, addressOk, datumLength} kindTag own inputs refs retention inlineLimit maxBytes maxNodes upper value key content nonceIndex external

-- | The helpers 'padmit' binds once for its parts.
data Admit s = Admit
  { envOf :: Env
  , singleTokenOf :: Term s (PByteString :--> PInteger :--> Entries :--> PBool)
  , onlyAssetOf :: Term s (PByteString :--> PByteString :--> Entries :--> PBool)
  , lengthOf :: Term s (PInteger :--> PInteger)
  , nodesOf :: Term s (PData :--> PInteger :--> PInteger)
  , credentialOk :: Term s (PData :--> PBool)
  , addressOk :: Term s (PData :--> PBool)
  , datumLength :: Term s (PData :--> PInteger)
  }

padmitWith ::
  Admit s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
padmitWith a kindTag own inputs refs retention inlineLimit maxBytes maxNodes upper value key content nonceIndex external =
  -- `Order { facts }` (2), then `Facts { event_id, inclusion_time,
  -- location, structural_lovelace, structural_refund_key }`.
  pconstr content $ \contentTag contentFields ->
    pguard (contentTag #== 2) $
      pnonEmpty contentFields $ \facts afterFacts ->
        pnoMore afterFacts $
          pconstr facts $ \factsTag factsFields ->
            pguard (factsTag #== 0) $
              pnonEmpty factsFields $ \eventId f1 ->
                pnonEmpty f1 $ \inclusionD f2 ->
                  pnonEmpty f2 $ \location f3 ->
                    pnonEmpty f3 $ \structuralD f4 ->
                      pnonEmpty f4 $ \refundKeyD f5 ->
                        pnoMore f5 $
                          pinput (pindexFrom0 nonceIndex inputs) $ \nonceRef _ ->
                            plet (pserialiseData # eventId) $ \eventIdBytes ->
                              plet (pasInt # inclusionD) $ \inclusion ->
                                plet (pasInt # structuralD) $ \structural ->
                                  plet (plovelace value) $ \ada ->
                                    pguard
                                      ( -- `event_id` is exactly the nonce input's reference.
                                        pisPair eventId
                                          #&& poutRefEq # eventId # nonceRef
                                          -- `from_node`: the key is the nonce.
                                          #&& pblake2b_256 # eventIdBytes #== key
                                          #&& inclusion #== upper + pconstant a.envOf.eventWaitDuration
                                          #&& plengthBS # (pasByteStr # refundKeyD) #== 28
                                          -- `order_assets`; its token check is
                                          -- implied by the key being the nonce.
                                          #&& 0 #<= structural
                                          #&& structural #<= ada
                                      )
                                      $ plet
                                        ( plam $ \payload payloadLength locationLength ->
                                            -- `bounded_payload`
                                            pguard (payloadLength #<= maxBytes) $
                                              plet (pconstant orderWorstBase + plengthBS # eventIdBytes + a.lengthOf # inclusion + locationLength + a.lengthOf # structural) $ \worstLength ->
                                                pcaseInt
                                                  kindTag
                                                  [ pdeposit a own value key ada structural worstLength nonceRef payload
                                                  , pwithdrawal a own value key ada structural worstLength nonceRef payload
                                                  ]
                                        )
                                      $ \opened ->
                                        pconstr location $ \locationTag locationFields ->
                                          pnonEmpty locationFields $ \locationField more ->
                                            pnoMore more $
                                              pcaseInt
                                                locationTag
                                                [ -- Inline { payload }: no external reference.
                                                  plet (plengthBS # (pserialiseData # locationField)) $ \payloadLength ->
                                                    pguard
                                                      ( pconstr external (\tag _ -> tag #== 1)
                                                          #&& payloadLength #<= inlineLimit
                                                          #&& a.nodesOf # locationField # 0 #<= maxNodes
                                                      )
                                                      $ opened # locationField # payloadLength # (pconstant inlineLocationBase + payloadLength)
                                                , -- External { storage_datum_hash }. The retained datum is a
                                                  -- reference input's, but the order pins it by its hash for
                                                  -- good, so its shape is fixed here: `EventData` exactly and the
                                                  -- payload exactly of the kind's type. Without that, a
                                                  -- withdrawal could be admitted with an `l2_value` the
                                                  -- retirement cannot pay, or a deposit that the fraud-proof
                                                  -- capture (`order_facts.capture_payload`, which casts) cannot
                                                  -- open, so an operator who leaves it out of L2 is never proven
                                                  -- at fault.
                                                  pconstr external $ \externalTag externalFields ->
                                                    pguard (externalTag #== 0) $
                                                      pretained a refs (pasInt # pat 0 externalFields) retention key (pasByteStr # locationField) maxNodes $ \payload payloadLength ->
                                                        opened # payload # payloadLength # pconstant externalLocationLength
                                                ]

{- | @retained_data.authenticate@ with the rest of the external branch of
@admit@: the reference input at the index sits at the retention address with
no reference script, and its inline datum is exactly @EventData { event_key,
event_payload, reclaim_auth }@ with the order's key, a decodable credential
and the hash the order pins. Passes on the payload and its serialised length.
L2: a reference input is never a spent input.
-}
pretained ::
  Admit s ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  (Term s PData -> Term s PInteger -> Term s PBool) ->
  Term s PBool
pretained a refs index retention key storageHash maxNodes k =
  pinput (pindexFrom0 index refs) $ \_ retained ->
    poutput retained $ \address _ datum referenceScript ->
      -- A ledger-built address and a parameter, compared as `Data`.
      pguard (address #== retention #&& pnoReferenceScript referenceScript) $
        plet (pinlineDatum datum) $ \raw ->
          pconstr raw $ \tag fields ->
            pguard (tag #== 0) $
              pnonEmpty fields $ \eventKey f1 ->
                pnonEmpty f1 $ \payload f2 ->
                  pnonEmpty f2 $ \reclaimAuth f3 ->
                    pnoMore f3 $
                      plet (pserialiseData # raw) $ \rawBytes ->
                        pguard
                          ( pasByteStr # eventKey #== key
                              #&& a.credentialOk # reclaimAuth
                              #&& pblake2b_256 # rawBytes #== storageHash
                              #&& a.nodesOf # payload # 0 #<= maxNodes
                          )
                          -- The key is 32 bytes and the credential exactly
                          -- `Constr t [28 bytes]`, so the payload is the rest.
                          $ k payload (plengthBS # rawBytes - pconstant eventDataBase)

{- | The deposit rules of @admit@: the payload is exactly @DepositPayload {
DepositEvent { id, DepositInfo { l2_address, l2_network_id, l2_datum } } }@
naming the order's event, with a decodable address on network 0 or 1; the
original assets (the order's value without its token and structural lovelace)
hold at most ten assets and fund a plain output; the order funds its node.
-}
pdeposit ::
  Admit s ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pdeposit a own value key ada structural worstLength nonceRef payload =
  pconstr payload $ \payloadTag payloadFields ->
    pguard (payloadTag #== 0) $
      pnonEmpty payloadFields $ \event more ->
        pnoMore more $
          pconstr event $ \eventTag eventFields ->
            pguard (eventTag #== 0) $
              pnonEmpty eventFields $ \eventIdD e1 ->
                pnonEmpty e1 $ \info e2 ->
                  pnoMore e2 $
                    pconstr info $ \infoTag infoFields ->
                      pguard (infoTag #== 0) $
                        pnonEmpty infoFields $ \l2Address i1 ->
                          pnonEmpty i1 $ \networkD i2 ->
                            pnonEmpty i2 $ \l2Datum i3 ->
                              pnoMore i3 $
                                plet (pasInt # networkD) $ \network ->
                                  pnonEmpty (pasMap # value) $ \_ assets ->
                                    plet (plengthBS # (pserialiseData # value)) $ \valueLength ->
                                      plet (ada - structural) $ \net ->
                                        plet (pdepositAssets a.singleTokenOf # own # key # assets # 0 # pconstant False) $ \tokens ->
                                            -- `payload_id(payload) == facts.event_id`
                                            pisPair eventIdD
                                              #&& poutRefEq # eventIdD # nonceRef
                                              #&& pcast (SConstrs [[SData], []]) l2Datum
                                              `pthen` ( (network #== 0 #|| network #== 1)
                                                          #&& a.addressOk # l2Address
                                                          -- `node_is_funded`
                                                          #&& pfunded a.envOf ada (valueLength + worstLength)
                                                          -- `list.length(assets.flatten(original))`: the
                                                          -- original keeps the Ada entry, since it must
                                                          -- fund an output (below).
                                                          #&& 1 + tokens #<= pconstant a.envOf.maxTokensAllowedInDeposits
                                                          -- `deposit_is_funded(original)`. The original
                                                          -- is the value without the own policy's entry
                                                          -- and with `net` lovelace; a zero `net` fails
                                                          -- here whatever its length. The asset limit
                                                          -- keeps both maps under 24 entries, so their
                                                          -- CBOR heads are one byte (see `padmit`).
                                                          #&& pfunded
                                                            a.envOf
                                                            net
                                                            ( valueLength
                                                                - pconstant ownEntryLength
                                                                - a.lengthOf # ada
                                                                + a.lengthOf # net
                                                                + pconstant noDatumLength
                                                            )
                                                      )

{- | The assets after the Ada entry of a deposit order's value: the own policy
holds exactly @[(key, 1)]@; the number of assets under other policies.
-}
pdepositAssets :: Term s (PByteString :--> PInteger :--> Entries :--> PBool) -> Term s (PByteString :--> PByteString :--> Entries :--> PInteger :--> PBool :--> PInteger)
pdepositAssets singleToken = pfix $ \self -> plam $ \own key entries tokens found ->
  pcaseList entries (pguard found tokens) $ \entry rest ->
    punpair entry $ \policy assets ->
      pif
        (pasByteStr # policy #== own)
        (pguard (singleToken # key # 1 # (pasMap # assets)) (self # own # key # rest # tokens # pconstant True))
        (self # own # key # rest # (tokens + pforce (punsafeBuiltin PLC.LengthOfArray) # (pforce (punsafeBuiltin PLC.ListToArray) # (pasMap # assets))) # found)

{- | The withdrawal rules of @admit@: no structural lovelace; the order holds
lovelace and its token only; the payload is exactly @WithdrawalPayload {
WithdrawalEvent { id, WithdrawalInfo { WithdrawalBody { .. }, signature,
WithdrawalIsValid } }, refund_address, refund_datum }@ naming the order's
event, with the decodable fields @admit@ lists; @withdrawal_is_funded@; the
order funds its node.
-}
pwithdrawal ::
  Admit s ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pwithdrawal a own value key ada structural worstLength nonceRef payload =
  pconstr payload $ \payloadTag payloadFields ->
    pguard (payloadTag #== 1 #&& structural #== 0) $
      pnonEmpty payloadFields $ \event p1 ->
        pnonEmpty p1 $ \refundAddress p2 ->
          pnonEmpty p2 $ \refundDatum p3 ->
            pnoMore p3 $
              pconstr event $ \eventTag eventFields ->
                pguard (eventTag #== 0) $
                  pnonEmpty eventFields $ \eventIdD e1 ->
                    pnonEmpty e1 $ \info e2 ->
                      pnoMore e2 $
                        pconstr info $ \infoTag infoFields ->
                          pguard (infoTag #== 0) $
                            pnonEmpty infoFields $ \body i1 ->
                              pnonEmpty i1 $ \signature i2 ->
                                pnonEmpty i2 $ \validity i3 ->
                                  pnoMore i3 $
                                    pconstr body $ \bodyTag bodyFields ->
                                      pguard (bodyTag #== 0) $
                                        pnonEmpty bodyFields $ \l2Outref b1 ->
                                          pnonEmpty b1 $ \owner b2 ->
                                            pnonEmpty b2 $ \l2Value b3 ->
                                              pnonEmpty b3 $ \l1Address b4 ->
                                                pnonEmpty b4 $ \l1Datum b5 ->
                                                  pnoMore b5 $
                                                    pconstr l2Outref $ \outrefTag outrefFields ->
                                                      pnonEmpty outrefFields $ \l2TxId o1 ->
                                                        pnonEmpty o1 $ \l2IndexD o2 ->
                                                          pnoMore o2 $
                                                            plet (pasInt # l2IndexD) $ \l2Index ->
                                                              plet (ptargetLovelace # l2Value) $ \target ->
                                                                pcast (STuple [SBytes, SBytes]) signature
                                                                  `pthen` ( -- `output.value == from_lovelace(..) + (policy, key, 1)`
                                                                            pnonEmpty (pasMap # value) (\_ rest -> a.onlyAssetOf # own # key # rest)
                                                                              -- `node_is_funded`; the value's length follows from its shape.
                                                                              #&& pfunded a.envOf ada (pconstant (nodeValueBase 32) + a.lengthOf # ada + worstLength)
                                                                              -- `payload_id(payload) == facts.event_id`
                                                                              #&& pisPair eventIdD
                                                                              #&& poutRefEq # eventIdD # nonceRef
                                                                              #&& pisUnit 0 validity
                                                                              #&& outrefTag #== 0
                                                                              #&& plengthBS # (pasByteStr # l2TxId) #== 32
                                                                              #&& 0 #<= l2Index
                                                                              #&& l2Index #<= 65_535
                                                                              #&& plengthBS # (pasByteStr # owner) #== 28
                                                                              #&& a.addressOk # l1Address
                                                                              #&& a.addressOk # refundAddress
                                                                              -- `withdrawal_is_funded`: the locked value is
                                                                              -- the order's lovelace alone.
                                                                              #&& ada #<= target
                                                                              #&& pfunded a.envOf ada (pconstant lovelaceValueBase + a.lengthOf # ada + a.datumLength # refundDatum)
                                                                              -- `from_asset_list` keeps every entry, so
                                                                              -- the target serialises to the same length.
                                                                              #&& pfunded a.envOf target (plengthBS # (pserialiseData # l2Value) + a.datumLength # l1Datum)
                                                                          )

{- | @assets.lovelace_of(assets.from_asset_list(pairs))@ where every quantity
of the result is non-negative: no policy appears twice, each holds at least one
asset, names ascend strictly and every quantity is positive. Any other value
fails.
-}
ptargetLovelace :: Term s (PData :--> PInteger)
ptargetLovelace = plam $ \d ->
  ( pfix $ \self -> plam $ \entries lovelace ->
      pcaseList entries lovelace $ \entry rest ->
        punpair entry $ \policyD assetsD ->
          plet (pasByteStr # policyD) $ \policy ->
            plet (pasMap # assetsD) $ \assets ->
              pguard (pnoPolicy # policy # rest #&& pascendingPositive # assets) $
                self
                  # rest
                  -- A "" name sorts first.
                  # pif (policy #== pconstant "") (pnonEmpty assets (\first _ -> punpair first (\nameD quantity -> pif (pasByteStr # nameD #== pconstant "") (pasInt # quantity) 0))) lovelace
  )
    # (pasMap # d)
    # 0

-- | Whether no entry has this policy.
pnoPolicy :: Term s (PByteString :--> Entries :--> PBool)
pnoPolicy = pfix $ \self -> plam $ \policy entries ->
  pcaseList entries (pconstant True) $ \entry rest ->
    punpair entry $ \other _ -> pinvert (pasByteStr # other #== policy) #&& self # policy # rest

-- | A non-empty asset map with strictly ascending names and positive quantities.
pascendingPositive :: Term s (Entries :--> PBool)
pascendingPositive = plam $ \assets ->
  pnonEmpty assets $ \first rest ->
    punpair first $ \firstName firstQuantity ->
      0 #< pasInt # firstQuantity
        #&& ( pfix $ \self -> plam $ \previous remaining ->
                pcaseList remaining (pconstant True) $ \entry more ->
                  punpair entry $ \nameD quantity ->
                    plet (pasByteStr # nameD) $ \name ->
                      previous #< name #&& 0 #< pasInt # quantity #&& self # name # more
            )
          # (pasByteStr # firstName)
          # rest

{- | An exact @Address@ that @decodable_address@ accepts: credentials of 28
bytes and a stake credential absent or inline.
-}
pdecodableAddress :: Term s (PData :--> PBool) -> Term s (PData :--> PBool)
pdecodableAddress decodableCredential = plam $ \address ->
  pconstr address $ \tag fields ->
    tag #== 0
      #&& pnonEmpty
        fields
        ( \credential afterCredential ->
            pnonEmpty afterCredential $ \stake more ->
              pisEmpty more
                #&& decodableCredential # credential
                #&& pconstr
                  stake
                  ( \stakeTag stakeFields ->
                      pcaseInt
                        stakeTag
                        [ -- Some(Inline(credential)); a pointer is refused.
                          pnonEmpty stakeFields $ \inner rest ->
                            pisEmpty rest
                              #&& pconstr inner (\innerTag innerFields -> innerTag #== 0 #&& pnonEmpty innerFields (\c rest' -> pisEmpty rest' #&& decodableCredential # c))
                        , pisEmpty stakeFields
                        ]
                  )
        )

-- | An exact credential, key (0) or script (1), of 28 bytes.
pdecodableCredential :: Term s (PData :--> PBool)
pdecodableCredential = plam $ \credential ->
  pconstr credential $ \tag fields ->
    let hash28 = pnonEmpty fields (\hash more -> pisEmpty more #&& plengthBS # (pasByteStr # hash) #== 28)
     in pcaseInt tag [hash28, hash28]

{- | The serialised length of an exact @Datum@ that @payable_datum@ accepts: no
datum, a 32-byte hash, or an inline datum.
-}
ppayableDatumLength :: Term s (PData :--> PInteger)
ppayableDatumLength = plam $ \datum ->
  pconstr datum $ \tag fields ->
    pcaseInt
      tag
      [ pnoMore fields (pconstant noDatumLength)
      , pnonEmpty fields $ \hash more -> pnoMore more (pguard (plengthBS # (pasByteStr # hash) #== 32) (pconstant datumHashLength))
      , pnonEmpty fields $ \_ more -> pnoMore more (plengthBS # (pserialiseData # datum))
      ]

-- | A constructor of index 0 with exactly two fields (an output reference, whose fields the caller reads).
pisPair :: Term s PData -> Term s PBool
pisPair d = pconstr d $ \tag fields -> tag #== 0 #&& pnonEmpty fields (\_ more -> pnonEmpty more (\_ rest -> pisEmpty rest))

{- | @data_budget.within_nodes@'s count: @count@ plus the nodes of a @Data@,
every constructor, map, list, integer and bytestring, and every map key.
-}
pnodes :: Term s (PData :--> PInteger :--> PInteger)
pnodes = pfix $ \self ->
  let each = pfix $ \go -> plam $ \xs count -> pcaseList xs count (\x rest -> go # rest # (self # x # count))
      eachEntry = pfix $ \go -> plam $ \entries count -> pcaseList entries count (\entry rest -> punpair entry (\k v -> go # rest # (self # v # (self # k # count))))
   in plam $ \d count ->
        pforce $
          pchooseData
            # d
            # pdelay (each # pconstrFields d # (count + 1))
            # pdelay (eachEntry # (pasMap # d) # (count + 1))
            # pdelay (each # (pasList # d) # (count + 1))
            # pdelay (count + 1)
            # pdelay (count + 1)

{- | @minimum_output_lovelace@ is at most the lovelace, for an output whose value
and datum serialise to @size@ bytes together.
-}
pfunded :: Env -> Term s PInteger -> Term s PInteger -> Term s PBool
pfunded env lovelace size = pconstant env.coinsPerUtxoByte * (256 + size) #<= lovelace

{- | The serialised length of an integer, or of a count's CBOR head: one byte
below 24, then 2, 3, 5 and 9 bytes; anything else is serialised.
-}
pintLength :: Term s (PInteger :--> PInteger)
pintLength = plam $ \n ->
  pif
    (0 #<= n #&& n #< 18_446_744_073_709_551_616)
    (pif (n #< 24) 1 (pif (n #< 256) 2 (pif (n #< 65_536) 3 (pif (n #< 4_294_967_296) 5 9))))
    (plengthBS # (pserialiseData # (piData # n)))

-- Output claims ---------------------------------------------------------------

{- | @output_claims.exclusive@ for an operation claiming two outputs: both are
outputs of the transaction and distinct from each other and from the other
kind's claims.
-}
pexclusive :: Ctx s -> Term s PByteString -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PUnit
pexclusive t own other a b =
  plet (pforce (punsafeBuiltin PLC.LengthOfArray) # (pforce (punsafeBuiltin PLC.ListToArray) # t.outputs)) $ \outputCount ->
    pguard (pinRange a outputCount #&& pinRange b outputCount) $
      t.others # own # other # t.withdrawals # t.redeemers # outputCount
        #$ plam
        $ \others count ->
          pcheck $
            pif
              (count #== 0)
              (a #/= b)
              (t.distinct # (pconsBuiltin # a # (pconsBuiltin # b # others)) # (count + 2) # outputCount)

{- | @resolve_other_outputs_data@ with @collect_bounded_ints@: the other kind's
claims, each inside the outputs. When its observer withdraws, it withdraws
zero and its redeemer is read by position, as it reads it itself. Arguments:
own policy, other policy, withdrawals, redeemers, output count, continuation.
-}
pothers :: Term s (PByteString :--> Entries :--> PData) -> Term s (PByteString :--> PByteString :--> Entries :--> Entries :--> PInteger :--> (PBuiltinList PInteger :--> PInteger :--> PUnit) :--> PUnit)
pothers rewardingRedeemer = plam $ \own other withdrawals redeemers outputCount k ->
  pguard (pinvert (own #== other)) $
    -- C2: with no withdrawal by the other kind's observer, nothing of the
    -- other kind is in the transaction: no mint of its policy, no input at
    -- its script or holding its token (docs/cross-validator-facts.md). It
    -- claims no output.
    plet (pdelay (k # pconstant [] # 0)) $ \absent ->
      -- L8: script credentials come first, so the walk stops at the first key.
      ( pfix $ \self -> plam $ \remaining ->
          pcaseList remaining (pforce absent) $ \entry rest ->
            punpair entry $ \credential amount ->
              pconstr credential $ \tag fields ->
                pcaseInt
                  tag
                  [ pforce absent
                  , pif
                      (pasByteStr # pat 0 fields #== other)
                      (pguard (pasInt # amount #== 0) (pclaimsOf # (rewardingRedeemer # other # redeemers) # outputCount # k))
                      (self # rest)
                  ]
      )
        # withdrawals

{- | @observer_outputs@ of an @Observe@ redeemer, each index inside the
outputs. The positions are those the observer reads for its own claims.
-}
pclaimsOf :: Term s (PData :--> PInteger :--> (PBuiltinList PInteger :--> PInteger :--> PUnit) :--> PUnit)
pclaimsOf = plam $ \observer outputCount k ->
  let claim d acc count next =
        plet (pasInt # d) $ \index -> pguard (pinRange index outputCount) (next (pconsBuiltin # index # acc) (count + 1))
      two fields i j =
        pats [i, j] fields $ \case
          [x, y] -> claim x (pconstant []) 0 $ \acc count -> claim y acc count $ \acc' count' -> k # acc' # count'
          _ -> perror
   in pconstr observer $ \tag fields ->
        pcaseInt
          tag
          [ -- Initialize { nonce_input_index, root_output_index }
            claim (pat 1 fields) (pconstant []) 0 $ \acc count -> k # acc # count
          , -- Apply { hub_reference_index, operation }
            pconstr (pat 1 fields) $ \operation operationFields ->
              pcaseInt
                operation
                [ two operationFields 1 2
                , two operationFields 1 2
                , two operationFields 1 2
                , two operationFields 2 3
                , pats [0, 1, 2] operationFields $ \case
                    [preds, funds, structural] -> plet pbounded $ \bounded ->
                      bounded # (pasList # preds) # outputCount # pconstant [] # 0
                        #$ plam
                        $ \acc count ->
                          bounded # (pasList # funds) # outputCount # acc # count
                            #$ plam
                            $ \acc' count' -> bounded # (pasList # structural) # outputCount # acc' # count' # k
                    _ -> perror
                ]
          ]

-- | @collect_bounded_ints@ onto an accumulator.
pbounded :: Term s (PBuiltinList PData :--> PInteger :--> PBuiltinList PInteger :--> PInteger :--> (PBuiltinList PInteger :--> PInteger :--> PUnit) :--> PUnit)
pbounded = pfix $ \self -> plam $ \xs outputCount acc count k ->
  pcaseList xs (k # acc # count) $ \x rest ->
    plet (pasInt # x) $ \index ->
      pguard (pinRange index outputCount) (self # rest # outputCount # (pconsBuiltin # index # acc) # (count + 1) # k)

-- | @distinct_bounded_outputs@: the indices, already inside the outputs, are distinct.
pdistinct :: Term s (PBuiltinList PInteger :--> PInteger :--> PInteger :--> PBool)
pdistinct = plam $ \indices total outputCount ->
  plet
    ( pif
        (outputCount #<= 320)
        (pconstant (BS.replicate 40 0))
        (preplicateByte # (pdiv # (outputCount + 7) # 8) # 0)
    )
    $ \base -> pcountSetBits # (pwriteBits # base # indices # pconstant True) #== total

pinRange :: Term s PInteger -> Term s PInteger -> Term s PBool
pinRange index outputCount = 0 #<= index #&& index #< outputCount

{- | @match_and_collect_preds_raw@: segment by segment, the retirement
segment's @predecessor_output_index@ (field 1) is the next claimed one.
-}
pmatchPredecessors :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PInteger :--> PInteger :--> (PBuiltinList PInteger :--> PInteger :--> PUnit) :--> PUnit)
pmatchPredecessors = pfix $ \self -> plam $ \segments expected outputCount acc count k ->
  pcaseList segments (pguard (pisEmpty expected) (k # acc # count)) $ \segment restSegments ->
    pnonEmpty expected $ \claimedD restExpected ->
      plet (pasInt # claimedD) $ \claimed ->
        pconstr segment $ \segmentTag segmentFields ->
          pguard (segmentTag #== 0 #&& pasInt # pat 1 segmentFields #== claimed #&& pinRange claimed outputCount) $
            self # restSegments # restExpected # outputCount # (pconsBuiltin # claimed # acc) # (count + 1) # k

{- | @match_and_collect_dep_refunds_raw@: the retirement's refund indices, with
each @-1@ skipped, are the claimed ones.
-}
pmatchRefunds :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PInteger :--> PInteger :--> (PBuiltinList PInteger :--> PInteger :--> PUnit) :--> PUnit)
pmatchRefunds = pfix $ \self -> plam $ \refunds expected outputCount acc count k ->
  pcaseList refunds (pguard (pisEmpty expected) (k # acc # count)) $ \refundD rest ->
    plet (pasInt # refundD) $ \refund ->
      pif
        (refund #== -1)
        (self # rest # expected # outputCount # acc # count # k)
        ( pnonEmpty expected $ \claimedD restExpected ->
            pguard (refund #== pasInt # claimedD #&& pinRange refund outputCount) $
              self # rest # restExpected # outputCount # (pconsBuiltin # refund # acc) # (count + 1) # k
        )

{- | @match_and_collect_wd_funds_raw@: item by item, the retirement item's
@funds_output_index@ (field 0) is the next claimed one.
-}
pmatchFunds :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PInteger :--> PInteger :--> (PBuiltinList PInteger :--> PInteger :--> PUnit) :--> PUnit)
pmatchFunds = pfix $ \self -> plam $ \items expected outputCount acc count k ->
  pcaseList items (pguard (pisEmpty expected) (k # acc # count)) $ \item restItems ->
    pnonEmpty expected $ \claimedD restExpected ->
      plet (pasInt # claimedD) $ \claimed ->
        pguard (pasInt # pat 0 (pconstrFields item) #== claimed #&& pinRange claimed outputCount) $
          self # restItems # restExpected # outputCount # (pconsBuiltin # claimed # acc) # (count + 1) # k

-- Private copies --------------------------------------------------------------
-- Of `Midgard.Validators.Reserve`; candidates for the shared library.

{- | The fields of the hub oracle datum in the reference input at the index
(@value_data.hub_oracle_fields@): the input sits at @Script(hub_oracle)@, its
value apart from Ada is the one hub oracle token, and its datum is inline with
constructor 0. A negative index fails, as @at_8x@ does.
-}
phubFields :: Term s (PByteString :--> PByteString :--> Entries :--> PBool) -> Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PData)
phubFields onlyAsset = plam $ \hubOracle refs index ->
  pinput (pindexFrom0 index refs) $ \_ hub ->
    poutput hub $ \address value datum _ ->
      pguard
        ( pscriptHashOf address #== hubOracle
            -- L3: the Ada entry is first; L4, L5: the rest compared by entries.
            #&& pnonEmpty (pasMap # value) (\_ rest -> onlyAsset # hubOracle # pconstant "MIDGARD_HUB_ORACLE" # rest)
        )
        $ pconstr (pinlineDatum datum)
        $ \tag hubFields -> pguard (tag #== 0) hubFields

{- | The redeemer of @Withdraw(Script(hash))@, compared by its parts (the
ledger builds the purpose). The script fails when there is none. L17: only a
withdrawal from a Plutus script has a redeemer, so the credential tag is always
script (1) and is not read.
-}
prewardingRedeemer :: Term s (PByteString :--> Entries :--> PData)
prewardingRedeemer = pfix $ \self -> plam $ \wanted redeemers ->
  pnonEmpty redeemers $ \entry rest ->
    punpair entry $ \purpose redeemer ->
      pconstr purpose $ \tag fields ->
        pif
          (tag #== 2 #&& pasByteStr # pat 0 (pconstrFields (pat 0 fields)) #== wanted)
          redeemer
          (self # wanted # rest)

-- Un-hoisted copies of `Midgard.Lib.Context` helpers ------------------------------
-- A hoisted term is bound at the script's root and evaluated whatever the
-- purpose. These are bound in the withdraw branch only, so spending, which runs
-- once per list input, does not pay for them. The bodies are the library's.

lscriptUnstaked :: Term s (PByteString :--> PData :--> PBool)
lscriptUnstaked = plam $ \hash address ->
  pnonEmpty (pconstrFields address) $ \credential afterCredential ->
    pconstr credential (\tag fields -> tag #== 1 #&& pasByteStr # pat 0 fields #== hash)
      #&& pconstr (pat 0 afterCredential) (\tag _ -> tag #== 1)

ltokens :: Term s (PByteString :--> Entries :--> Entries)
ltokens = pfix $ \self -> plam $ \wanted policies ->
  pcaseList policies (pcon PNil) $ \entry rest ->
    punpair entry $ \policy assets ->
      pif (pasByteStr # policy #== wanted) (pasMap # assets) (self # wanted # rest)

lisSingleToken :: Term s (PByteString :--> PInteger :--> Entries :--> PBool)
lisSingleToken = plam $ \name quantity assets ->
  pcaseList assets (pconstant False) $ \entry rest ->
    punpair entry $ \tokenName tokenQuantity ->
      pisEmpty rest #&& pasByteStr # tokenName #== name #&& pasInt # tokenQuantity #== quantity

-- | L4, L5: a ledger value has no empty policy map and no repeated key.
lisOnlyAsset :: Term s (PByteString :--> PInteger :--> Entries :--> PBool) -> Term s (PByteString :--> PByteString :--> Entries :--> PBool)
lisOnlyAsset singleToken = plam $ \policy name rest ->
  pcaseList rest (pconstant False) $ \entry more ->
    pisEmpty more
      #&& punpair entry (\entryPolicy assets -> pasByteStr # entryPolicy #== policy #&& singleToken # name # 1 # (pasMap # assets))

-- | Whether a key hash is among the signatories.
psigned :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PBool
psigned wanted signatories =
  ( pfix $ \self -> plam $ \remaining ->
      pcaseList remaining (pconstant False) $ \signatory rest ->
        pif (pasByteStr # signatory #== wanted) (pconstant True) (self # rest)
  )
    # signatories

-- Builtins without a wrapper ----------------------------------------------------

piData :: Term s (PInteger :--> PData)
piData = punsafeBuiltin PLC.IData

pwriteBits :: Term s (PByteString :--> PBuiltinList PInteger :--> PBool :--> PByteString)
pwriteBits = punsafeBuiltin PLC.WriteBits

pcountSetBits :: Term s (PByteString :--> PInteger)
pcountSetBits = punsafeBuiltin PLC.CountSetBits

preplicateByte :: Term s (PInteger :--> PInteger :--> PByteString)
preplicateByte = punsafeBuiltin PLC.ReplicateByte
