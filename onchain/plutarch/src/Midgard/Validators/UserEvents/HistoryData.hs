{- | Port of @retention@ in @onchain/aiken/validators/user-events/history-data.ak@,
with @lib/midgard/event-history/retained-data.ak@ (@owner_authorized@) and
@node-role.ak@ (@authenticated_absence@).

The spending validator of the retention address of one event kind. A retained
datum is reclaimed by its owner once the kind's history list proves, by a
referenced node, that no Order for the datum's key is in the list.
-}
module Midgard.Validators.UserEvents.HistoryData (historyDataRetention) where

import Data.ByteString qualified as BS
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisSingleToken,
  poutput,
  pscriptContext,
  psignedBy,
  ptokens,
 )
import Midgard.Lib.Data (
  (#&&),
  (#||),
  pat,
  pats,
  pcaseInt,
  pcheck,
  pconstr,
  pconstrFields,
  pdropStatic,
  pnonEmpty,
 )
import Midgard.Validators.UserEvents.HistoryRetirement (phasZeroWithdrawal, phubFields)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @user_events/history_data.retention@. Parameters, in blueprint order:
@hub_oracle@ and @kind@ (@Deposit@ or @Withdrawal@). Only the @spend@ purpose
is handled; every other purpose fails.
-}
historyDataRetention :: Term s (PData :--> PData :--> PData :--> PUnit)
historyDataRetention = plam $ \hubOracle kind ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , preclaim (pasByteStr # hubOracle) kind tx redeemer (pat 1 purposeFields)
      ]

preclaim :: Term s PByteString -> Term s PData -> Term s (PBuiltinList PData) -> Term s PData -> Term s PData -> Term s PUnit
preclaim hubOracle kind tx redeemer datum =
  -- `expect Some(data) = datum`: the ledger passes `Some` (constructor 0)
  -- with the datum, or `None`, which has no field to read. EventData {
  -- event_key, event_payload, reclaim_auth } is read by position.
  pats [0, 2] (pconstrFields (pat 0 (pconstrFields datum))) $ \case
    [eventKey, reclaimAuth] ->
      pnonEmpty tx $ \_ afterInputs ->
        pnonEmpty afterInputs $ \refsD afterRefs ->
          -- afterRefs: outputs, fee, mint, certificates, withdrawals,
          -- validity range, signatories, ...
          pats [4, 6] afterRefs $ \case
            [withdrawals, signatories] ->
              plet (pasList # refsD) $ \refs ->
                -- Reclaim { absence_reference_index, hub_reference_index }
                pnonEmpty (pconstrFields redeemer) $ \absenceIndexD afterAbsenceIndex ->
                  plet (pasInt # pat 0 afterAbsenceIndex) $ \hubIndex ->
                    -- Hub oracle fields 7 (deposit), 8 (withdrawal).
                    -- S8: list address (fields 17, 18) is guaranteed by the node's NFT.
                    pnonEmpty (pdropStatic 7 (phubFields # hubOracle # refs # hubIndex)) $ \depositPolicy after7 ->
                      pnonEmpty after7 $ \withdrawalPolicy _ ->
                        -- `kind`: Deposit is constructor 0, Withdrawal 1.
                        plet (pconstr kind (\tag _ -> tag #== 0)) $ \isDeposit ->
                          plet (pasInt # absenceIndexD) $ \absenceIndex ->
                            -- `list.at`: a negative index fails. L2: a reference
                            -- input is never also spent, which is what
                            -- `!list.any(tx.inputs, ..)` refuses.
                            pinput (pindexFrom0 absenceIndex refs) $ \_ witness ->
                              pcheck
                                ( pownerAuthorized reclaimAuth (pasList # signatories) (pasMap # withdrawals)
                                    #&& pabsent
                                      # witness
                                      # (pasByteStr # pif isDeposit depositPolicy withdrawalPolicy)
                                      # (pasByteStr # eventKey)
                                )
            _ -> perror
    _ -> perror

{- | @retained_data.owner_authorized@: a key credential signs, or a script
credential withdraws exactly zero. The credential is read by position.
-}
pownerAuthorized :: Term s PData -> Term s (PBuiltinList PData) -> Term s (PBuiltinList (PBuiltinPair PData PData)) -> Term s PBool
pownerAuthorized credential signatories withdrawals =
  pconstr credential $ \tag fields ->
    plet (pasByteStr # pat 0 fields) $ \hash ->
      pcaseInt tag [psignedBy # hash # signatories, phasZeroWithdrawal # hash # withdrawals]

{- | @node_role.authenticated_absence@: the witness is a node of the list,
authenticated by its NFT under the policy (S8 guarantees the list's enterprise
address, no reference script, inline Link with valid protection, 32-byte keys
with @key < successor@, and @Root <=> RootContent@ / @Key <=> Filler|Order@),
and either the target falls in the gap after it, or the witness is a filler at
the target itself.
-}
pabsent :: Term s (PData :--> PByteString :--> PByteString :--> PBool)
pabsent = phoistAcyclic $ plam $ \witness policy target ->
  poutput witness $ \_ value datum _ ->
    -- Link { position, next, protected_until, payload }
    pats [0, 1, 3] (pconstrFields (pinlineDatum datum)) $ \case
      [position, next, payload] ->
        plet (plengthBS # target #== 32) $ \validTarget ->
          -- L3: the Ada entry is first, so the tail is the non-Ada assets.
          -- The NFT of the position: `assets.tokens(value, policy) == [(name, 1)]`.
          pnonEmpty (pasMap # value) $ \_ nonAda ->
            plet (ptokens # policy # nonAda) $ \tokens ->
              let nft name = pisSingleToken # name # 1 # tokens
               in pconstr next $ \nextTag nextFields ->
                pconstr payload $ \contentTag _ ->
                  pconstr position $ \positionTag positionFields ->
                    pcaseInt
                      positionTag
                      [ -- Root: S8 guarantees RootContent; only a gap proves absence.
                        nft (pconstant BS.empty)
                          #&& validTarget
                          #&& pcaseInt
                            nextTag
                            [ target #< pasByteStr # pat 0 nextFields
                            , pconstant True
                            ]
                      , -- Key(key): S8 guarantees 32-byte key/successor, Filler/Order
                        -- content, and key < successor.
                        plet (pasByteStr # pat 0 positionFields) $ \key ->
                          let filler = contentTag #== 1 #&& key #== target
                           in nft key
                                #&& pcaseInt
                                  nextTag
                                  [ validTarget #&& key #< target #&& target #< pasByteStr # pat 0 nextFields #|| filler
                                  , validTarget #&& key #< target #|| filler
                                  ]
                      ]
      _ -> pconstant False
