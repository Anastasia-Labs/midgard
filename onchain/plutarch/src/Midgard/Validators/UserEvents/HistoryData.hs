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
  pnoReferenceScript,
  poutput,
  pscriptContext,
  psignedBy,
  ptokens,
 )
import Midgard.Lib.Data (
  (#&&),
  (#/=),
  (#||),
  pat,
  pats,
  pcaseInt,
  pcheck,
  pconstr,
  pconstrFields,
  pdropStatic,
  pguard,
  pisEmpty,
  pnonEmpty,
 )
import Midgard.Validators.UserEvents.HistoryRetirement (maxProtectionTime, phasZeroWithdrawal, phubFields)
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
                    -- Hub oracle fields 7 (deposit), 8 (withdrawal), 17
                    -- (deposit_addr) and 18 (withdrawal_addr).
                    pnonEmpty (pdropStatic 7 (phubFields # hubOracle # refs # hubIndex)) $ \depositPolicy after7 ->
                      pnonEmpty after7 $ \withdrawalPolicy after8 ->
                        pnonEmpty (pdropStatic 8 after8) $ \depositAddress after17 ->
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
                                        # pif isDeposit depositAddress (pat 0 after17)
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

{- | @node_role.authenticated_absence@: the witness is a node of the list
(@ordering.authenticate@: the list address, no reference script, an inline
link that @valid_link@ accepts, and exactly the position's NFT under the
policy), whose content fits its position, and either the target falls in the
gap after it, or the witness is a filler at the target itself.

The link is read by position (D1); its position, successor and content are
read by constructor index, and a node's content must not be @RootContent@,
which is constructor 0.
-}
pabsent :: Term s (PData :--> PByteString :--> PData :--> PByteString :--> PBool)
pabsent = phoistAcyclic $ plam $ \witness policy listAddress target ->
  poutput witness $ \address value datum referenceScript ->
    pguard (address #== listAddress #&& pnoReferenceScript referenceScript) $
      -- Link { position, next, protected_until, payload }
      pats [0, 1, 2, 3] (pconstrFields (pinlineDatum datum)) $ \case
        [position, next, protectedD, payload] ->
          plet (pasInt # protectedD) $ \protectedUntil ->
            pguard (0 #<= protectedUntil #&& protectedUntil #<= pconstant maxProtectionTime) $
              plet (plengthBS # target #== 32) $ \validTarget ->
                -- L3: the Ada entry is first, so the tail is the non-Ada assets.
                -- The NFT of the position: `assets.tokens(value, policy) == [(name, 1)]`.
                pnonEmpty (pasMap # value) $ \_ nonAda ->
                  plet (ptokens # policy # nonAda) $ \tokens ->
                    let nft name = pisSingleToken # name # 1 # tokens
                     in pconstr next $ \nextTag nextFields ->
                      pconstr payload $ \contentTag contentFields ->
                        pconstr position $ \positionTag positionFields ->
                          pcaseInt
                            positionTag
                            [ -- Root: its content is exactly `RootContent`, and only a gap
                              -- proves absence.
                              contentTag #== 0
                                #&& pisEmpty contentFields
                                #&& nft (pconstant BS.empty)
                                #&& pcaseInt
                                  nextTag
                                  [ plet (pasByteStr # pat 0 nextFields) $ \successor ->
                                      plengthBS # successor #== 32 #&& validTarget #&& target #< successor
                                  , validTarget
                                  ]
                            , -- Key(key): its content is a filler or an order.
                              plet (pasByteStr # pat 0 positionFields) $ \key ->
                                let filler = contentTag #== 1 #&& key #== target
                                 in plengthBS # key #== 32
                                      #&& contentTag #/= 0
                                      #&& nft key
                                      #&& pcaseInt
                                        nextTag
                                        [ plet (pasByteStr # pat 0 nextFields) $ \successor ->
                                            plengthBS # successor #== 32
                                              #&& key #< successor
                                              #&& (validTarget #&& key #< target #&& target #< successor #|| filler)
                                        , validTarget #&& key #< target #|| filler
                                        ]
                            ]
        _ -> pconstant False
