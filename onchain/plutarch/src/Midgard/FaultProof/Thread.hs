{- | The checks every fault-proof step script shares: the port of the step
skeleton in @onchain/aiken/lib/midgard/fraud-proofs/common.ak@ (@cancel@,
@continue_with_value_rule@, @finalize@, @validate_input_and_provide_output@,
the value rules and @mover_is_authorized@).

A step script spends the UTxO holding a computation thread token. It cancels
the thread, moves it to the next step, or closes it into a fraud proof token.

Each step is compiled alone, so what is shared here is shared in Haskell: the
checks are functions from terms to terms and a builder
("Midgard.FaultProof.Step") places each where its script needs it. Arguments
documented as bound are used more than once and must be variables.

All four entry points ('pthreadInput', 'pcancels', 'pcontinues', 'pfinalizes')
and both 'Mover' and 'ValueRule' variants are compared against the Aiken build
across the ported fault-proof and validation-trace suites.
-}
module Midgard.FaultProof.Thread (
  Thread (..),
  ValueRule (..),
  Mover (..),
  pthreadInput,
  psoleTokenName,
  pcancels,
  pcontinues,
  pfinalizes,
) where

import Midgard.Lib.Context (
  padaOf,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  psignedBy,
 )
import Midgard.Lib.Data (pat, pcaseList, pconstr, pconstrFields, pguard, pisEmpty, pnoMore, pnonEmpty, punpair, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | What a step knows of the thread it spends once 'pthreadInput' has passed.
@name@ is bound. @ownHash@ and @state@ are computed where they are used: a
family that reads one more than once binds it. So is @prover@ in a finalizer,
which reads it as bytes only to cancel; a step that moves the thread on binds
it.
-}
data Thread s = Thread
  { ownHash :: Term s PByteString
  -- ^ the script hash of the spent thread UTxO, which is this script's
  , name :: Term s PByteString
  -- ^ the thread token's asset name: fraud category id, then header hash
  , prover :: Term s PByteString
  -- ^ @fraud_prover@ of the spent step datum
  , state :: Term s PData
  -- ^ @data@ of the spent step datum, an @Option@ of the family's state
  }

{- | How the continued output's lovelace may relate to the spent thread's.
@ThreadFee cap@ is @thread_fee@: when the thread is the transaction's only
input it may pay up to @min(fee, cap)@ of the fee.
-}
data ValueRule = Preserve | ThreadFee Integer

-- | Who may move the thread: anyone, or only its prover, whose key must sign.
data Mover = Anyone | ProverOnly

{- | The spent thread UTxO (@validate_input_and_provide_output@, and step 2 of
@cancel@): the input at the index is the one this script spends, and besides
Ada it holds exactly one token, one unit of the thread policy. Gives the
input's address, its Ada entry and the token's name, bound.

`Script(input_script_hash)` is not checked. L15: the output a spending script
runs for has that script's hash as its payment credential.
-}
pthreadInput ::
  -- | the thread policy, bound
  Term s PByteString ->
  -- | the output reference this script spends
  Term s PData ->
  -- | the transaction's inputs, bound
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  (Term s PData -> Term s (PBuiltinPair PData PData) -> Term s PByteString -> Term s b) ->
  Term s b
pthreadInput policy ownRef inputs index k =
  plet index $ \index ->
    pinput (pindexFrom0 index inputs) $ \ref resolved ->
      pguard (poutRefEq # ref # ownRef) $
        pnonEmpty (pconstrFields resolved) $ \address afterAddress ->
          -- L3: the Ada entry is first, so the rest is the value without Ada.
          pnonEmpty (pasMap # pat 0 afterAddress) $ \ada assets ->
            plet (psoleTokenName # policy # assets) $ \name ->
              -- No other input holds a token of the thread policy under this
              -- thread's name. Threads of one name may coexist, and spent
              -- together one burn or one continued output would satisfy them
              -- all while a token leaves the step scripts; a detached token
              -- mints a fraud proof. The Aiken skeleton lacks this check
              -- (PORT-STATE, "Aiken defects the port does not copy").
              pguard (pnoOtherHolder # policy # name # index # inputs) $
                k address ada name

{- | Whether no input other than the one at @skip@ holds a token of the policy
under the name. The skipped input is the spent thread itself, already verified
to hold one unit of @(policy, name)@. L4: a value's policies ascend after its
Ada entry (L3), so an input without the policy costs the walk to the first
policy not below it.
-}
pnoOtherHolder :: Term s (PByteString :--> PByteString :--> PInteger :--> PBuiltinList PData :--> PBool)
pnoOtherHolder = phoistAcyclic $ plam $ \policy name skip inputs ->
  -- `inputs` holds at least the verified thread input at `skip`, so a
  -- single-input transaction has no other holder.
  pnonEmpty inputs $ \_ more ->
    pcaseList more (pconstant True) $ \_ _ ->
      plet
        ( pfix $ \goAssets -> plam $ \assets ->
            pcaseList assets (pconstant False) $ \entry rest ->
              punpair entry $ \entryPolicy tokens ->
                plet (pasByteStr # entryPolicy) $ \entryPolicy ->
                  pif
                    (entryPolicy #< policy)
                    (goAssets # rest)
                    ( entryPolicy #== policy
                        #&& ( pfix $ \goTok -> plam $ \ts ->
                                pcaseList ts (pconstant False) $ \token restTok ->
                                  punpair token $ \tokenName _ ->
                                    pif (pasByteStr # tokenName #== name) (pconstant True) (goTok # restTok)
                            )
                          # (pasMap # tokens)
                    )
        )
        $ \holds ->
          ( pfix $ \self -> plam $ \s ins ->
              pcaseList ins (pconstant True) $ \input rest ->
                pif
                  (s #== 0)
                  (self # (-1) # rest)
                  ( pnonEmpty (pasMap # pat 1 (pconstrFields (pat 1 (pconstrFields input)))) $ \_ assets ->
                      pif (holds # assets) (pconstant False) (self # (s - 1) # rest)
                  )
          )
            # skip
            # inputs

{- | The name of the one asset a value holds besides Ada, which must be one
unit of the given policy (@get_single_asset_from_value_apart_from_ada@ with the
policy and quantity checks its callers make). Anything else fails the script.
-}
psoleTokenName :: Term s (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> PByteString)
psoleTokenName = phoistAcyclic $ plam $ \policy assets ->
  pnonEmpty assets $ \entry more ->
    pnoMore more $
      punpair entry $ \entryPolicy tokens ->
        pnonEmpty (pasMap # tokens) $ \token moreTokens ->
          pnoMore moreTokens $
            punpair token $ \name quantity ->
              pguard
                (pasByteStr # entryPolicy #== policy #&& pasInt # quantity #== 1)
                (pasByteStr # name)

{- | The redeemer at an index of the transaction's redeemers, which must be
that of the given minting policy (@get_redeemer_at@ with @Mint(policy)@).
-}
pmintRedeemerAt :: Term s (PByteString :--> PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PData)
pmintRedeemerAt = phoistAcyclic $ plam $ \policy index redeemers ->
  punpair (pindexFrom0 index redeemers) $ \purpose redeemer ->
    pconstr purpose $ \tag fields ->
      pguard (tag #== 0 #&& pasByteStr # pat 0 fields #== policy) redeemer

{- | @cancel@, after 'pthreadInput': the thread policy runs
@BurnForCancellation@ (constructor 2) for the spent token's name, and the
prover signs. The burn itself is the thread policy's check.
-}
pcancels ::
  -- | the thread policy
  Term s PByteString ->
  Thread s ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  -- | @computation_thread_mint_redeemer_index@
  Term s PInteger ->
  Term s PBool
pcancels policy thread signatories redeemers index =
  pconstr (pmintRedeemerAt # policy # index # redeemers) (\tag fields -> tag #== 2 #&& pasByteStr # pat 0 fields #== thread.name)
    #&& psignedBy # thread.prover # signatories

pvalueRule ::
  ValueRule ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
pvalueRule Preserve _ _ spent kept = spent #<= kept
pvalueRule (ThreadFee cap) inputs fee spent kept =
  plet spent $ \spent ->
    plet kept $ \kept ->
      -- The inputs hold at least the thread.
      pnonEmpty inputs $ \_ more ->
        pcaseList
          more
          (plet (pasInt # fee) $ \paid -> spent - kept #<= pif (paid #<= pconstant cap) paid (pconstant cap))
          (\_ _ -> spent #<= kept)

{- | @continue_with_value_rule@ with @mover_is_authorized@, after
'pthreadInput': the output goes to a script, holds besides Ada exactly the
thread token, keeps the lovelace the rule asks for, has no reference script,
and carries inline the step datum of the same prover with a state. The
continuation gets the output's script hash and its state, both computed where
they are used.
-}
pcontinues ::
  Mover ->
  ValueRule ->
  -- | the thread policy
  Term s PByteString ->
  Thread s ->
  -- | the Ada entry of the spent thread
  Term s (PBuiltinPair PData PData) ->
  Term s (PBuiltinList PData) ->
  -- | the transaction's inputs and fee, read by 'ThreadFee' alone
  Term s (PBuiltinList PData) ->
  Term s PData ->
  -- | the output at the redeemer's index
  Term s PData ->
  (Term s PByteString -> Term s PData -> Term s PBool) ->
  Term s PBool
pcontinues mover rule policy thread spentAda signatories inputs fee output k =
  poutput output $ \address value datum referenceScript ->
    pconstr (pat 0 (pconstrFields address)) $ \credential credentialFields ->
      pnonEmpty (pasMap # value) $ \ada assets ->
        -- The datum is a write under the thread token: the next step reads it
        -- by position and a cancellation needs its prover. It is exactly
        -- `StepDatum { fraud_prover, data: Some(state) }`, or the thread could
        -- be left with a datum no step can read and the prover's funds locked.
        pconstr (pinlineDatum datum) $ \datumTag datumFields ->
          pnonEmpty datumFields $ \prover afterProver ->
            pnonEmpty afterProver $ \stateOption afterState ->
              pconstr stateOption $ \optionTag optionFields ->
                pnonEmpty optionFields $ \state afterInner ->
                  signed
                    #&& (credential #== 1)
                    #&& pvalueRule rule inputs fee (padaOf spentAda) (padaOf ada)
                    #&& (psoleTokenName # policy # assets #== thread.name)
                    #&& pnoReferenceScript referenceScript
                    #&& (datumTag #== 0 #&& pisEmpty afterState)
                    #&& (pasByteStr # prover #== thread.prover)
                    #&& (optionTag #== 0 #&& pisEmpty afterInner)
                    #&& k (pasByteStr # pat 0 credentialFields) state
  where
    signed = case mover of
      Anyone -> pconstant True
      ProverOnly -> psignedBy # thread.prover # signatories

{- | @finalize@, after 'pthreadInput': the output is at the fraud proof
address with at least the thread's lovelace, holds besides Ada exactly one
fraud proof token of the thread token's name, has no reference script and
carries inline the proof datum of the thread's prover; and the fraud proof
policy runs with a redeemer naming the thread token. That policy checks the
mint and the thread token's burn.
-}
pfinalizes ::
  -- | the fraud proof policy, bound
  Term s PByteString ->
  -- | the fraud proof address
  Term s PData ->
  -- | the thread token's name
  Term s PByteString ->
  -- | @fraud_prover@ of the spent step datum, as it is stored
  Term s PData ->
  -- | the Ada entry of the spent thread
  Term s (PBuiltinPair PData PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  -- | the output at the redeemer's index
  Term s PData ->
  -- | @fraud_proof_mint_redeemer_index@
  Term s PInteger ->
  Term s PBool
pfinalizes proofPolicy proofAddress name prover spentAda redeemers output index =
  poutput output $ \address value datum referenceScript ->
    pnonEmpty (pasMap # value) $ \ada assets ->
      (address #== proofAddress)
        #&& (padaOf spentAda #<= padaOf ada)
        #&& (psoleTokenName # proofPolicy # assets #== name)
        #&& pnoReferenceScript referenceScript
        -- The datum is a write under the fraud proof token, which nothing
        -- spends again: the block removal reads its prover by position to pay
        -- the reward. It is exactly `Datum { fraud_prover }`. Aiken builds
        -- that datum from the stored prover without reading it, so the two
        -- are compared as Data: a thread whose prover is not bytes closes.
        #&& pconstr
          (pinlineDatum datum)
          ( \tag fields ->
              tag #== 0 #&& pnonEmpty fields (\written more -> pisEmpty more #&& written #== prover)
          )
        -- The redeemer's name is read by position (D1).
        #&& (pasByteStr # pat 0 (pconstrFields (pmintRedeemerAt # proofPolicy # index # redeemers)) #== name)
