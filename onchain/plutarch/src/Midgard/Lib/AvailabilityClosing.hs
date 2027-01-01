{- | What the close and timeout yields of the availability challenge share
(@validate_close_challenge@ and @validate_timeout_challenge@ of
@onchain/aiken/lib/midgard/availability-challenge-validation.ak@): the spent
challenge record and terminal accumulator, the burn of their tokens, the
node's challenge status and the challenger's payment.
-}
module Midgard.Lib.AvailabilityClosing (
  Challenge (..),
  pchallenge,
  pchallenged,
  prefund,
) where

import Midgard.Lib.Availability (pchallengeSuffix)
import Midgard.Lib.Context (padaOf, pindexFrom0, pinlineDatum, pinput, pisOnlyAsset, pnoReferenceScript, poutput, ptokens)
import Midgard.Lib.Data (pat, pats, pconstr, pconstrFields, pdropStatic, pguard, pisEmpty, pnonEmpty, punpair, (#&&), (#/=))
import Plutarch.Prelude hiding ((#&&), (#||))

-- The record and its terminal accumulator ---------------------------------------

-- | What both yields read of the spent record and terminal accumulator.
data Challenge s = Challenge
  { chCommitment :: Term s PData
  -- ^ The record's commitment, as stored: the bytes hashed into the node.
  , chHeaderHash :: Term s PByteString
  , chName :: Term s PByteString
  -- ^ The challenge asset name.
  , chChallenger :: Term s PByteString
  , chTimedOut :: Term s PData
  -- ^ The terminal's @has_timed_out_tranche@.
  , chTerminalDeadline :: Term s PData
  , chRemaining :: Term s PInteger
  -- ^ The terminal's @remaining_challenger_lovelace@, which is its lovelace.
  , chTerminalRest :: Term s (PBuiltinList PData)
  -- ^ The terminal's fields after the remaining lovelace: @detached@.
  }

{- | The checks the close and timeout yields share, on the record and the
terminal accumulator they spend and on the burn:

- @tx.fee > 0@ and @record_input_index != terminal_accumulator_input_index@;
- S6 (@docs/cross-validator-facts.md@): @DACH@ and @DACT@ tokens are minted
  exclusively by one-shot @OpenChallenge@ at @from_script(own policy)@ with
  no reference script, 32-byte @DACH@ name, exact lovelace balances, canonical
  commitment, and identical @di@, @hh@, @name@, @deadline@, @challenger@
  preserved across @SettleTranche@ and @DetachTerminal@. Authenticating each
  input by its sole policy token (@pisOnlyAsset@) therefore establishes those
  invariants without re-checking them;
- the terminal has settled every tranche (@next == count@, where @count@ is
  computed in O(1) as @ceil(full_payload_length / tranche_length)@);
- the policy's mint is exactly the burn of both tokens.

Both datums are read by position (D1).
-}
pchallenge ::
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PInteger ->
  (Challenge s -> Term s b) ->
  Term s b
pchallenge own geometry inputs recordIndex terminalIndex mint fee k =
  pguard (0 #< fee #&& recordIndex #/= terminalIndex) $
    -- `list.at` refuses a negative index, here and below.
    pinput (pindexFrom0 recordIndex inputs) $ \_ record ->
      poutput record $ \_ recordValue recordDatum _ ->
        pnonEmpty (pconstrFields (pinlineDatum recordDatum)) $ \commitmentD afterCommitment ->
          pnonEmpty afterCommitment $ \nameD afterName ->
            pnonEmpty afterName $ \challengerD _ ->
              plet (pasByteStr # nameD) $ \name ->
                plet (pasByteStr # challengerD) $ \challenger ->
                  -- S6: DACH token authentication alone establishes script
                  -- address, 32-byte name, exact record lovelace, and
                  -- canonical commitment. L3: the Ada entry is first.
                  pguard (pnonEmpty (pasMap # recordValue) (\_ recordAssets -> pisOnlyAsset # own # name # recordAssets)) $
                    plet (pconstant "DACT" <> pchallengeSuffix name) $ \terminalName ->
                      pcommitment geometry commitmentD $ \headerHash count ->
                        pinput (pindexFrom0 terminalIndex inputs) $ \_ terminal ->
                          poutput terminal $ \_ terminalValue terminalDatum _ ->
                            pterminal (pinlineDatum terminalDatum) $ \next timedOut deadline remaining terminalRest ->
                              -- S6: DACT token authentication establishes
                              -- script address, no reference script, Ada ==
                              -- remaining, and matching di/hh/name/challenger.
                              pguard
                                ( pnonEmpty (pasMap # terminalValue) (\_ terminalAssets -> pisOnlyAsset # own # terminalName # terminalAssets)
                                    #&& pasInt # next #== count
                                    #&& pburnsBoth own name terminalName mint
                                )
                                $ k
                                  Challenge
                                    { chCommitment = commitmentD
                                    , chHeaderHash = headerHash
                                    , chName = name
                                    , chChallenger = challenger
                                    , chTimedOut = timedOut
                                    , chTerminalDeadline = deadline
                                    , chRemaining = remaining
                                    , chTerminalRest = terminalRest
                                    }

{- | The terminal's fields needed by close and timeout: next tranche index (3),
the has-timed-out flag (5), the response deadline (6), the remaining lovelace
(8, unwrapped), and the rest (9: @detached@).
-}
pterminal ::
  Term s PData ->
  ( Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PInteger ->
    Term s (PBuiltinList PData) ->
    Term s b
  ) ->
  Term s b
pterminal datum k =
  pnonEmpty (pdropStatic 3 (pconstrFields datum)) $ \next r3 ->
    pnonEmpty (pdropStatic 1 r3) $ \timedOut r5 ->
      pnonEmpty r5 $ \deadline r6 ->
        pnonEmpty (pdropStatic 1 r6) $ \remaining rest ->
          plet (pasInt # remaining) $ \remaining' ->
            k next timedOut deadline remaining' rest

{- | @mint_pairs(tx.mint, own policy) == [Pair(challenge, -1), Pair(terminal, -1)]@:
the policy's entry in the mint field is exactly these two burns, in this order.
-}
pburnsBoth :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList (PBuiltinPair PData PData)) -> Term s PBool
pburnsBoth own name terminalName mint =
  pnonEmpty (ptokens # own # mint) $ \first afterFirst ->
    pnonEmpty afterFirst $ \second rest ->
      pisEmpty rest
        #&& punpair first (\n q -> pasByteStr # n #== name #&& pasInt # q #== -1)
        #&& punpair second (\n q -> pasByteStr # n #== terminalName #&& pasInt # q #== -1)

{- | The header hash and tranche count of a commitment from an authenticated
challenge record.

S6 (@docs/cross-validator-facts.md@): @OpenChallenge@ checked
@commitment_is_canonical_v1(commitment, parameters)@ and
@deployment_identity == hub_oracle_policy_id@ when minting the immutable
@DACH@ token, so @tranche_descriptors@ has
@ceil(full_payload_length / tranche_length)@ canonical entries and no walk or
re-check is needed here.
-}
pcommitment ::
  Term s PData ->
  Term s PData ->
  (Term s PByteString -> Term s PInteger -> Term s b) ->
  Term s b
pcommitment geometry commitment k =
  pats [2, 3] (pconstrFields commitment) $ \case
    [hhD, payloadD] ->
      plet (pasByteStr # hhD) $ \hh ->
        plet (pasInt # pat 1 (pconstrFields geometry)) $ \tranche ->
          k hh (pdiv # (pasInt # payloadD + tranche - 1) # tranche)
    _ -> perror

-- The state-queue node ----------------------------------------------------------

{- | A challenge status, compared exactly with @Some(Challenged { name })@
(constructor 0) or @Some(Published { terminal_commitment })@ (constructor 1).
-}
pchallenged :: Term s (PInteger :--> PByteString :--> PData :--> PBool)
pchallenged = phoistAcyclic $ plam $ \tag bytes status ->
  pconstr status $ \optionTag optionFields ->
    optionTag #== 0
      #&& pnonEmpty optionFields (\inner more ->
        pisEmpty more
          #&& pconstr inner (\innerTag innerFields ->
            innerTag #== tag #&& pnonEmpty innerFields (\b rest -> pisEmpty rest #&& pasByteStr # b #== bytes)))

-- The challenger's output -------------------------------------------------------

{- | @exact_enterprise_ada_output@: the output at the index (never a negative
one) is at the owner's key with no stake credential, holds exactly the given
lovelace and nothing else (L3: the Ada entry is first), with no datum and no
reference script. This is the challenger's payment; nothing reads it after.
-}
prefund :: Term s (PBuiltinList PData) -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PBool
prefund outputs index owner lovelace =
  poutput (pindexFrom0 index outputs) $ \address value datum referenceScript ->
    pnonEmpty (pconstrFields address) (\credential afterCredential ->
      pconstr credential (\tag fields -> tag #== 0 #&& pasByteStr # pnonEmpty fields const #== owner)
        #&& pconstr (pnonEmpty afterCredential const) (\stakeTag _ -> stakeTag #== 1))
      #&& pnonEmpty (pasMap # value) (\ada rest -> pisEmpty rest #&& padaOf ada #== lovelace)
      -- NoDatum is constructor 0.
      #&& pconstr datum (\tag _ -> tag #== 0)
      #&& pnoReferenceScript referenceScript
