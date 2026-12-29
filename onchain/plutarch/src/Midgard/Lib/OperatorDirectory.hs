{- | What the three operator-directory policies share
(@onchain/aiken/lib/midgard/operator-directory.ak@): the lists' names, the
@Init@ arm, and the slashing checks of the active and retired directories.

The directories are linked lists ("Midgard.Lib.LinkedList") ascending or
descending by key, each with a root NFT and a four-byte node prefix.
-}
module Midgard.Lib.OperatorDirectory (
  -- * Names
  registeredRoot,
  registeredPrefix,
  activeRoot,
  activePrefix,
  retiredRoot,
  retiredPrefix,
  directoryPrefixLength,

  -- * Arms
  pinitArm,

  -- * Slashing
  pbadState,
  plostDefense,
  peconomics,

  -- * Bounty
  pbounty,
  pnotPaid,
  ppaysTo,
) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (padaOf, pindexFrom0, pinlineDatum, pinput, pmintPurpose, poutput, pquantity, pquantityIn, ptokens)
import Midgard.Lib.Data (pat, pats, pcaseList, pcheck, pconstr, pconstrFields, pinvert, pisEmpty, pnonEmpty, punpair, (#&&))
import Midgard.Lib.Hub (hubName)
import Midgard.Lib.LinkedList (pinit)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Midgard.Lib.ProtocolParams (pfindProtocolParamsTreasury)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Names -----------------------------------------------------------------------

registeredRoot, registeredPrefix, activeRoot, activePrefix, retiredRoot, retiredPrefix :: Term s PByteString
registeredRoot = pconstant "MIDGARD_REGISTERED_OPERATORS"
registeredPrefix = pconstant "MREG"
activeRoot = pconstant "MIDGARD_ACTIVE_OPERATORS"
activePrefix = pconstant "MACT"
retiredRoot = pconstant "MIDGARD_RETIRED_OPERATORS"
retiredPrefix = pconstant "MRET"

-- | Every directory's node prefix is four bytes.
directoryPrefixLength :: Integer
directoryPrefixLength = 4

-- Arms ------------------------------------------------------------------------

{- | @operator_directory.init@, the @Init { output_index }@ arm: one hub-oracle
token is minted, and the root goes to the output at the index (never a
negative one) holding @B ""@ ('pinit' checks the whole root datum). Aiken
checks no address here. Takes the hub policy, the list policy, the root key,
the transaction's fields and the redeemer's.
-}
pinitArm :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pinitArm hub ownPolicy root tx fields =
  pats [2, 4] tx $ \case
    [outputsD, mintD] ->
      plet (pasMap # mintD) $ \mint ->
        pinit
          (pquantity # hubName # (ptokens # hub # mint) #== 1)
          ownPolicy
          root
          (pindexFrom0 (pasInt # pat 0 fields) (pasList # outputsD))
          mint
          -- `root_data == env.empty_data`, the empty bytes. Data of another
          -- kind fails here and is unequal in Aiken.
          (\_ _ rootData _ -> pcheck (plengthBS # (pasByteStr # rootData) #== 0))
    _ -> perror

-- Slashing --------------------------------------------------------------------

{- | @SlashOperatorForBadState { state_queue_redeemer_index }@: the redeemer at
the index is @Mint(hub.state_queue)@'s, @RemoveFraudulentBlockHeader@
(constructor 3) with @fraudulent_operator@ (field 1) the slashed operator and
@slashing_approach@ (field 3) the directory's: the constructor index given,
@SlashActiveOperator@ (0) or @SlashRetiredOperator@ (1). Read by position: the
state-queue policy runs (its redeemer exists: L10, L17) and reads the rest.
-}
pbadState :: Integer -> Term s PByteString -> Term s (PBuiltinList (PBuiltinPair PData PData)) -> Term s PInteger -> Term s PByteString -> Term s PBool
pbadState slashingApproach stateQueue redeemers index slashed =
  punpair (pindexFrom0 index redeemers) $ \purpose redeemer ->
    pmintPurpose stateQueue purpose
      #&& pconstr
        redeemer
        ( \tag rFields ->
            tag #== 3
              #&& pats
                [1, 3]
                rFields
                ( \case
                    [operator, approach] -> pasByteStr # operator #== slashed #&& pconstr approach (\approachTag _ -> approachTag #== pconstant slashingApproach)
                    _ -> perror
                )
        )

{- | @SlashOperatorForLostDefense { receipt_index }@: the input at the index
(never a negative one) holds one receipt token named @blake2b_256(case_id ++
defender_vkh)@ (32 and 28 bytes), the defender is the slashed operator, the
token is burned, and the reward is paid exactly to the treasury when the
outcome is @NeitherClaimValid@, else to the bounty claimant's key.

The receipt datum (@LostDefenseReceiptV1 { case_id, defender_vkh, outcome,
bounty_claimant }@) is read by position: the token authenticates it, and the
thread close that minted the token wrote it.
-}
plostDefense ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PBool
plostDefense env receiptPolicy protocolParams refs inputs outputs mint index slashed =
  pinput (pindexFrom0 index inputs) $ \_ receipt ->
    poutput receipt $ \_ value datum _ ->
      pats [0, 1, 2, 3] (pconstrFields (pinlineDatum datum)) $ \case
        [caseIdD, defenderD, outcome, claimant] ->
          plet (pasByteStr # caseIdD) $ \caseId ->
            plet (pasByteStr # defenderD) $ \defender ->
              -- `thread_token_name`'s length checks.
              plengthBS # caseId #== 32
                #&& plengthBS # defender #== 28
                #&& plet
                  (pblake2b_256 # (caseId <> defender))
                  ( \name ->
                      pquantityIn # receiptPolicy # name # value #== 1
                        #&& defender #== slashed
                        #&& pquantity # name # (ptokens # receiptPolicy # mint) #== -1
                        -- `receipt.outcome == NeitherClaimValid`, exactly
                        -- `Constr 2 []`.
                        #&& pconstr
                          outcome
                          ( \outcomeTag outcomeFields ->
                              pif
                                (outcomeTag #== 2 #&& pisEmpty outcomeFields)
                                ( pconstr (pfindProtocolParamsTreasury protocolParams refs) $ \credTag credFs ->
                                    pbounty env # credTag # (pasByteStr # pat 0 credFs) # outputs
                                )
                                (pbounty env # 0 # (pasByteStr # claimant) # outputs)
                          )
                  )
        _ -> perror

{- | @fraudulent_operator_slash_economics_are_exact_v1@: the fee is what the
node holds beyond the reward, at least the inactivity-tranche penalty, capped
at the penalty.
-}
peconomics :: Env -> Term s PInteger -> Term s PInteger -> Term s PBool
peconomics env lovelace fee =
  plet (lovelace - pconstant env.fraudProverReward) $ \beyond ->
    pif
      (beyond #< pconstant env.slashingPenalty)
      (pconstant (env.slashingPenalty - env.inactivitySlashingPenalty) #<= beyond #&& fee #== beyond)
      (fee #== pconstant env.slashingPenalty)

-- Bounty ------------------------------------------------------------------------

{- | @bounty_routing_is_exact_v1@ for the payee @Address { credential, None }@
(credential constructor 0 a key, 1 a script) and @fraud_prover_reward@:
exactly one output pays it, and that output is exactly the reward in lovelace,
with no other asset, no datum and no reference script. No such output is
accepted only for a zero reward. The ledger builds the outputs, so the
address is compared by its parts.
-}
pbounty :: Env -> Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PBool)
pbounty env = phoistAcyclic $ pfix $ \self -> plam $ \credentialTag hash outputs ->
  (if env.fraudProverReward == 0 then (`pcaseList` pconstant True) else pnonEmpty) outputs $ \output rest ->
    poutput output $ \address value datum referenceScript ->
      pif
        (ppaysTo # credentialTag # hash # address)
        ( -- L3: the Ada entry is first; `without_lovelace == zero` is an
          -- empty rest.
          pnonEmpty (pasMap # value) (\ada others -> pisEmpty others #&& padaOf ada #== pconstant env.fraudProverReward)
            #&& pconstr datum (\datumTag _ -> datumTag #== 0)
            #&& pconstr referenceScript (\scriptTag _ -> scriptTag #== 1)
            #&& pnotPaid # credentialTag # hash # rest
        )
        (self # credentialTag # hash # rest)

-- | No output pays to @Address { Constr tag [B hash], None }@.
pnotPaid :: Term s (PInteger :--> PByteString :--> PBuiltinList PData :--> PBool)
pnotPaid = phoistAcyclic $ pfix $ \self -> plam $ \credentialTag hash outputs ->
  pcaseList outputs (pconstant True) $ \output rest ->
    pinvert (ppaysTo # credentialTag # hash # pat 0 (pconstrFields output)) #&& self # credentialTag # hash # rest

-- | Whether a ledger-built address is @Address { Constr tag [B hash], None }@.
ppaysTo :: Term s (PInteger :--> PByteString :--> PData :--> PBool)
ppaysTo = phoistAcyclic $ plam $ \credentialTag hash address ->
  pnonEmpty (pconstrFields address) $ \credential afterCredential ->
    pconstr credential $ \tag cFields ->
      pasByteStr # pat 0 cFields #== hash
        #&& tag #== credentialTag
        #&& pconstr (pat 0 afterCredential) (\stakeTag _ -> stakeTag #== 1)
