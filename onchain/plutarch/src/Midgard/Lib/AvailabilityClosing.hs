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

import Midgard.Lib.Context (padaOf, pindexFrom0, pinlineDatum, pinput, pisOnlyAsset, pnoReferenceScript, poutput, pscriptUnstaked, ptokens)
import Midgard.Lib.Data (pat, pats, pconstr, pconstrFields, pguard, pisEmpty, pnonEmpty, punpair, (#&&), (#/=))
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
  , chRecordRest :: Term s (PBuiltinList PData)
  -- ^ The record's fields after the challenger: @opened_at@, @response_deadline@.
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
- @authenticated_challenge_record@: the record input sits at
  @from_script(own policy)@ and holds exactly @challenge_record_lovelace@ and
  the one token its datum names, with an inline datum;
- the terminal input sits at @from_script(own policy)@ with no reference
  script and holds its remaining lovelace and its token, named
  @terminal_accumulator_asset_name_v1@ of the challenge (a 32-byte name);
- the terminal names the deployment (@hub_oracle_policy_id@) and the
  commitment's header, the challenge and the challenger, and has settled every
  tranche (S6: @OpenChallenge@ checked @commitment_is_canonical_v1@ and
  @deployment_identity == hub_oracle_policy_id@ when minting the immutable
  @DACH@ token, so the commitment's tranche count is read in O(1) as
  @ceil(full_payload_length / tranche_length)@);
- the policy's mint is exactly the burn of both tokens.

Both datums are read by position (D1): the record was written by the open,
the terminal by the open, the settle yield or @DetachTerminal@, under the
tokens checked here.
-}
pchallenge ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PInteger ->
  (Challenge s -> Term s b) ->
  Term s b
pchallenge own hub geometry recordLovelace inputs recordIndex terminalIndex mint fee k =
  pguard (0 #< fee #&& recordIndex #/= terminalIndex) $
    -- `list.at` refuses a negative index, here and below.
    pinput (pindexFrom0 recordIndex inputs) $ \_ record ->
      poutput record $ \recordAddress recordValue recordDatum _ ->
        pnonEmpty (pconstrFields (pinlineDatum recordDatum)) $ \commitmentD afterCommitment ->
          pnonEmpty afterCommitment $ \nameD afterName ->
            pnonEmpty afterName $ \challengerD recordRest ->
              plet (pasByteStr # nameD) $ \name ->
                plet (pasByteStr # challengerD) $ \challenger ->
                  pnonEmpty (pasMap # recordValue) $ \recordAda recordAssets ->
                    -- `terminal_accumulator_asset_name_v1` expects a 32-byte name.
                    pguard
                      ( plengthBS # name #== 32
                          #&& pscriptUnstaked # own # recordAddress
                          -- L3: the Ada entry is first, so the rest is the value
                          -- without lovelace.
                          #&& padaOf recordAda #== recordLovelace
                          #&& pisOnlyAsset # own # name # recordAssets
                      )
                      $ plet (pconstant "DACT" <> psliceBS # 4 # 28 # name)
                      $ \terminalName ->
                        pcommitment geometry commitmentD $ \headerHash count ->
                          pinput (pindexFrom0 terminalIndex inputs) $ \_ terminal ->
                            poutput terminal $ \terminalAddress terminalValue terminalDatum terminalScript ->
                              pterminal (pinlineDatum terminalDatum) $ \di hh tName next timedOut deadline tChallenger remaining terminalRest ->
                                pnonEmpty (pasMap # terminalValue) $ \terminalAda terminalAssets ->
                                  pguard
                                    ( pscriptUnstaked # own # terminalAddress
                                        #&& pnoReferenceScript terminalScript
                                        #&& padaOf terminalAda #== remaining
                                        #&& pisOnlyAsset # own # terminalName # terminalAssets
                                        -- The commitment's identity is the hub parameter.
                                        #&& pasByteStr # di #== hub
                                        #&& pasByteStr # hh #== headerHash
                                        #&& pasByteStr # tName #== name
                                        #&& pasInt # next #== count
                                        #&& pasByteStr # tChallenger #== challenger
                                        #&& pburnsBoth own name terminalName mint
                                    )
                                    $ k
                                      Challenge
                                        { chCommitment = commitmentD
                                        , chHeaderHash = headerHash
                                        , chName = name
                                        , chChallenger = challenger
                                        , chRecordRest = recordRest
                                        , chTimedOut = timedOut
                                        , chTerminalDeadline = deadline
                                        , chRemaining = remaining
                                        , chTerminalRest = terminalRest
                                        }

{- | The terminal's fields up to the remaining lovelace, and the rest:
deployment identity, header hash, challenge name, next tranche index, the
has-timed-out flag, the response deadline, the challenger, the remaining
lovelace (unwrapped). The folded accumulator is not read.
-}
pterminal ::
  Term s PData ->
  ( Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PInteger ->
    Term s (PBuiltinList PData) ->
    Term s b
  ) ->
  Term s b
pterminal datum k =
  pnonEmpty (pconstrFields datum) $ \di r0 ->
    pnonEmpty r0 $ \hh r1 ->
      pnonEmpty r1 $ \name r2 ->
        pnonEmpty r2 $ \next r3 ->
          pnonEmpty r3 $ \_folded r4 ->
            pnonEmpty r4 $ \timedOut r5 ->
              pnonEmpty r5 $ \deadline r6 ->
                pnonEmpty r6 $ \challenger r7 ->
                  pnonEmpty r7 $ \remaining rest ->
                    plet (pasInt # remaining) $ \remaining' ->
                      k di hh name next timedOut deadline challenger remaining' rest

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
