{-# LANGUAGE DuplicateRecordFields #-}

{- | The builders of the fault-proof step scripts. A builder takes what a
script chooses statically as Haskell values (the mover, the value rule, the
transaction fields its family reads, the family's own check) and gives the
script's body, so a script compiles only what it uses.

A script is its parameters around a builder:

> plam $ \proofPolicy proofAddress threadPolicy ctx ->
>   finalStep Final {proofPolicy, proofAddress, threadPolicy} predicate ctx

Both arms of the step redeemer are @StepRedeemer@ of
@onchain/aiken/lib/midgard/computation-thread.ak@: @Cancel { input_index,
computation_thread_mint_redeemer_index }@ and @Continue(args)@. Only the
fields used are read (D1). Any purpose but spending fails.

All builders ('finalStep', 'finalizer', 'threadStep', 'classicStep',
'indexedStep') and both 'Mover' and 'ValueRule' variants are compared against
the Aiken build across the ported fault-proof and validation-trace suites.
-}
module Midgard.FaultProof.Step (
  Final (..),
  Finish (..),
  finalStep,
  finalizer,
  Move (..),
  classicStep,
  indexedStep,
  nestedScanFlatFinishStep,
  scanToStep,
) where

import Data.List (nub, sort)
import Midgard.FaultProof.Thread (Mover (..), Thread (..), ValueRule (..), pcancels, pcontinues, pfinalizes, pthreadInput)
import Midgard.Lib.Context (pindexFrom0, pscriptContext, pscriptHashOf, txFee, txInputs, txOutputs, txRedeemers, txReferenceInputs, txSignatories)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcheck, pconstr, pconstrFields, pdropList, pfieldsN, pguard, pnonEmpty, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

-- | What every step reads of its spending context before it looks at the arm.
data Spend s = Spend
  { ownRef :: Term s PData
  , datumProver :: Term s PData
  -- ^ @fraud_prover@ as it is stored
  , datumState :: Term s PData
  -- ^ computed where it is used
  , redeemer :: Term s PData
  , txField :: Integer -> Term s PData
  -- ^ a transaction field among those asked for, bound
  }

{- | The spending purpose, the step datum and the asked transaction fields,
which are bound in one walk of the transaction whichever arm runs.
-}
pspend :: [Integer] -> Term s PData -> (Spend s -> Term s PUnit) -> Term s PUnit
pspend fields ctx k =
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pnonEmpty purposeFields $ \ownRef afterRef ->
          -- `expect Some(step_datum) = datum`, which `cancel` makes too:
          -- `None` has no field.
          pnonEmpty (pconstrFields (pat 0 (pconstrFields (pat 0 afterRef)))) $ \proverData afterProver ->
            pats wanted tx $ \bound ->
              k
                Spend
                  { ownRef
                  , datumProver = proverData
                  , datumState = pat 0 afterProver
                  , redeemer
                  , txField = \i ->
                      case lookup i (zip wanted bound) of
                        Just x -> x
                        Nothing -> error $ "a step reads transaction field " <> show i <> " without asking for it"
                  }
      ]
  where
    wanted = sort (nub fields)

{- | Like 'pspend', but reads only 'txInputs' and 'txSignatories' (plus
'txRedeemers' when @continueReads@ asks for it) before the arm branch,
leaving 'txRedeemers' to @Cancel@ and @txOutputs : continueReads@ to
@Continue@.
-}
pspendSplit ::
  [Integer] ->
  Term s PData ->
  ( Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    (((Integer -> Term s PData) -> Term s PBool) -> Term s PBool) ->
    Term s PUnit
  ) ->
  Term s PUnit
pspendSplit continueReads ctx k =
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , pnonEmpty purposeFields $ \ownRef afterRef ->
          pnonEmpty (pconstrFields (pat 0 (pconstrFields (pat 0 afterRef)))) $ \proverData afterProver ->
            pnonEmpty tx $ \inputsD afterInputs ->
              pnonEmpty (pdropList # 7 # afterInputs) $ \sigsD afterSigs ->
                let bindSharedRedeemers cont
                      | shareRedeemers = pnonEmpty afterSigs $ \redsD afterReds -> cont redsD (Just (redsD, afterReds))
                      | otherwise = cont (pat 0 afterSigs) Nothing
                 in bindSharedRedeemers $ \cancelRedeemers sharedReds ->
                      let withContinueFields cont =
                            pats [i - 1 | i <- beforeSigs] afterInputs $ \boundBefore ->
                              let bindAfter contAfter = case sharedReds of
                                    Just (redsD, afterReds) ->
                                      pats [i - 10 | i <- afterRedsWanted] afterReds $ \boundAfter ->
                                        contAfter ((txRedeemers, redsD) : zip afterRedsWanted boundAfter)
                                    Nothing ->
                                      pats [i - 9 | i <- afterSigsWanted] afterSigs $ \boundAfter ->
                                        contAfter (zip afterSigsWanted boundAfter)
                               in bindAfter $ \boundAfterPairs ->
                                    let table =
                                          [(txInputs, inputsD), (txSignatories, sigsD)]
                                            <> zip beforeSigs boundBefore
                                            <> boundAfterPairs
                                        txField i = case lookup i table of
                                          Just x -> x
                                          Nothing
                                            | i == txRedeemers -> pat 0 afterSigs
                                            | otherwise -> error $ "a step reads transaction field " <> show i <> " without asking for it"
                                     in cont txField
                       in k ownRef proverData (pat 0 afterProver) redeemer inputsD sigsD cancelRedeemers withContinueFields
      ]
  where
    wanted = sort (nub (txOutputs : continueReads))
    shareRedeemers = txRedeemers `elem` wanted
    beforeSigs = [i | i <- wanted, i > txInputs, i < txSignatories]
    afterSigsWanted = [i | i <- wanted, i > txSignatories]
    afterRedsWanted = [i | i <- wanted, i > txRedeemers]

-- | The parameters of a finalizer, as the script receives them.
data Final s = Final
  { proofPolicy :: Term s PData
  , proofAddress :: Term s PData
  , threadPolicy :: Term s PData
  }

{- | What a family's @Continue@ arm is given in a step that can close the
thread. The spent thread has passed 'pthreadInput' already.
-}
data Finish s = Finish
  { thread :: Thread s
  , payload :: Term s PData
  -- ^ the @Continue@ payload, for a family whose payload has several
  -- constructors
  , arguments :: Term s (PBuiltinList PData)
  -- ^ the payload's fields after the leading @input_index@, bound
  , field :: Integer -> Term s PData
  -- ^ a transaction field the family asked for, or one of the skeleton's
  -- (inputs, outputs, signatories, redeemers), as @Data@, bound
  , closes :: Term s PInteger -> Term s PInteger -> Term s PBool
  -- ^ @finalize@, given @output_index@ and
  -- @fraud_proof_mint_redeemer_index@. An arm calls it once.
  , moves :: Mover -> ValueRule -> Term s PInteger -> (Term s PByteString -> Term s PData -> Term s PBool) -> Term s PBool
  -- ^ @continue_with_value_rule@, given @output_index@, for a script that
  -- also has arms moving the thread on; the continuation gets the
  -- successor's script hash and state. 'ThreadFee' needs the fee asked for.
  }

{- | A step that can close the thread: @Cancel@ through @cancel@, and
@Continue(payload)@ handed to the family, which takes its own arguments apart
and calls 'closes' (or, on an arm that moves the thread on, 'moves') with the
indexes, beside whatever it checks itself.

The family names the transaction fields it reads. In every such script the
payload's first field is @input_index@, whatever its constructor, as it is in
@Cancel@: the spent thread is checked once, before the arm is entered.
-}
finalStep :: Final s -> [Integer] -> (Finish s -> Term s PBool) -> Term s PData -> Term s PUnit
finalStep params reads family ctx =
  pspend ([txInputs, txOutputs, txSignatories, txRedeemers] <> reads) ctx $ \spend ->
    plet (pasByteStr # params.threadPolicy) $ \threadPolicy ->
      plet (pasMap # spend.txField txRedeemers) $ \redeemers ->
        plet (pasList # spend.txField txInputs) $ \inputs ->
          pconstr spend.redeemer $ \arm armFields ->
            pnonEmpty (pcaseInt arm [armFields, pconstrFields (pat 0 armFields)]) $ \inputIndex arguments ->
              pthreadInput threadPolicy spend.ownRef inputs (pasInt # inputIndex) $ \address ada name ->
                let thread = Thread {ownHash = pscriptHashOf address, name, prover = pasByteStr # spend.datumProver, state = spend.datumState}
                    signatories = pasList # spend.txField txSignatories
                    outputAt index = plet index $ \index -> pindexFrom0 index (pasList # spend.txField txOutputs)
                 in pcheck $
                      pcaseInt
                        arm
                        [ pcancels threadPolicy thread signatories redeemers (pasInt # pat 0 arguments)
                        , family
                            Finish
                              { thread
                              , payload = pat 0 armFields
                              , arguments
                              , field = spend.txField
                              , closes = \outputIndex proofIndex ->
                                  plet (pasByteStr # params.proofPolicy) $ \proofPolicy ->
                                    pfinalizes proofPolicy params.proofAddress name spend.datumProver ada redeemers (outputAt outputIndex) proofIndex
                              , moves = \mover rule outputIndex k ->
                                  plet thread.prover $ \prover ->
                                    pcontinues mover rule threadPolicy thread {prover} ada signatories inputs (spend.txField txFee) (outputAt outputIndex) k
                              }
                        ]

{- | What a family's transition is given once the skeleton has passed. The
successor's hash and state are computed where they are used.
-}
data Move s = Move
  { thread :: Thread s
  , nextHash :: Term s PByteString
  -- ^ the script hash the continued output pays to
  , nextState :: Term s PData
  -- ^ the state inside the continued output's step datum
  , field :: Integer -> Term s PData
  -- ^ a transaction field the family asked for, or one of the skeleton's
  -- (inputs, outputs, signatories, redeemers), as @Data@, bound
  }

{- | A step that moves the thread on: @Cancel@ through @cancel@ and
@Continue(args)@ through @continue_with_value_rule@.

The family names the transaction fields its transition reads, and takes its
arguments apart itself: it is given the @Continue@ payload and a continuation
to call with the input index, the output index and its transition.
-}
threadStep ::
  Mover ->
  ValueRule ->
  -- | the thread policy parameter
  Term s PData ->
  [Integer] ->
  (Term s PData -> (Term s PInteger -> Term s PInteger -> (Move s -> Term s PBool) -> Term s PBool) -> Term s PBool) ->
  Term s PData ->
  Term s PUnit
threadStep mover rule threadPolicyData reads continue ctx =
  pspendSplit ([txFee | ThreadFee _ <- [rule]] <> reads) ctx $
    \ownRef proverData datumState redeemer inputsD sigsD cancelRedeemers withContinueFields ->
      plet (pasByteStr # threadPolicyData) $ \threadPolicy ->
        plet (pasList # inputsD) $ \inputs ->
          plet (pasList # sigsD) $ \signatories ->
            plet (pasByteStr # proverData) $ \prover ->
              plet
                ( plam $ \index k ->
                    pthreadInput threadPolicy ownRef inputs index $ \address ada name ->
                      k # address # ada # name
                )
                $ \spent ->
                  pconstr redeemer $ \arm armFields ->
                    pcheck $
                      pcaseInt
                        arm
                        [ pnonEmpty armFields $ \inputIndex afterInput ->
                            spent # (pasInt # inputIndex) # plam
                              ( \address _ name ->
                                  let thread = Thread {ownHash = pscriptHashOf address, name, prover, state = datumState}
                                   in pcancels threadPolicy thread signatories (pasMap # cancelRedeemers) (pasInt # pat 0 afterInput)
                              )
                        , withContinueFields $ \txField ->
                            plet
                              ( plam $ \inputIndex outputIndex k ->
                                  spent # inputIndex # plam
                                    ( \address ada name ->
                                        let thread = Thread {ownHash = pscriptHashOf address, name, prover, state = datumState}
                                         in pcontinues
                                              mover
                                              rule
                                              threadPolicy
                                              thread
                                              ada
                                              signatories
                                              inputs
                                              (txField txFee)
                                              (pindexFrom0 outputIndex (pasList # txField txOutputs))
                                              (\nextHash nextState -> k # address # name # nextHash # nextState)
                                    )
                              )
                              $ \stepContinue ->
                                continue (pat 0 armFields) $ \inputIndex outputIndex transition ->
                                  stepContinue # inputIndex # outputIndex # plam
                                    ( \address name nextHash nextState ->
                                        let thread = Thread {ownHash = pscriptHashOf address, name, prover, state = datumState}
                                         in transition Move {thread, nextHash, nextState, field = txField}
                                    )
                        ]

-- | A step through @common.continue@: the prover moves it and no lovelace leaves.
classicStep ::
  Term s PData ->
  [Integer] ->
  (Term s PData -> (Term s PInteger -> Term s PInteger -> (Move s -> Term s PBool) -> Term s PBool) -> Term s PBool) ->
  Term s PData ->
  Term s PUnit
classicStep = threadStep ProverOnly Preserve

{- | A classic step whose @Continue@ payload is a record led by @input_index@
and @output_index@, and whose thread already has a state (@expect Some(state) =
input_state@). The family names the transaction fields its transition reads.
The transition gets the payload's constructor index, the payload's fields
after the two indexes, and the state.
-}
indexedStep ::
  Term s PData ->
  [Integer] ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Move s -> Term s PBool) ->
  Term s PData ->
  Term s PUnit
indexedStep threadPolicyData reads transition ctx =
  pspendSplit reads ctx $
    \ownRef proverData datumState redeemer inputsD sigsD cancelRedeemers withContinueFields ->
      plet (pasByteStr # threadPolicyData) $ \threadPolicy ->
        plet (pasList # inputsD) $ \inputs ->
          plet (pasList # sigsD) $ \signatories ->
            plet (pasByteStr # proverData) $ \prover ->
              pconstr redeemer $ \arm armFields ->
                pnonEmpty (pcaseInt arm [armFields, pconstrFields (pat 0 armFields)]) $ \inputIndex arguments ->
                  pthreadInput threadPolicy ownRef inputs (pasInt # inputIndex) $ \address ada name ->
                    let thread = Thread {ownHash = pscriptHashOf address, name, prover, state = datumState}
                     in pcheck $
                          pcaseInt
                            arm
                            [ pcancels threadPolicy thread signatories (pasMap # cancelRedeemers) (pasInt # pat 0 arguments)
                            , pnonEmpty arguments $ \outputIndex restArgs ->
                                withContinueFields $ \txField ->
                                  pcontinues
                                    ProverOnly
                                    Preserve
                                    threadPolicy
                                    thread
                                    ada
                                    signatories
                                    inputs
                                    (txField txFee)
                                    (plet (pasInt # outputIndex) $ \outputIndex -> pindexFrom0 outputIndex (pasList # txField txOutputs))
                                    ( \nextHash nextState ->
                                        pconstr datumState $ \option optionFields ->
                                          pguard (option #== 0) $
                                            pnonEmpty optionFields $ \state _ ->
                                              pconstr (pat 0 armFields) $ \payloadArm _ ->
                                                transition payloadArm restArgs state Move {thread, nextHash, nextState, field = txField}
                                    )
                            ]

type Advance s =
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData

-- | Scan nests the two indexes in ProgressArgsV1. Finish carries them
-- directly. Select the fields before entering the thread transition once.
nestedScanFlatFinishStep ::
  Term s PData ->
  Term s PData ->
  Advance s ->
  (Term s PData -> Move s -> Term s PBool) ->
  Term s PData ->
  Term s PUnit
nestedScanFlatFinishStep threadPolicy certPolicy advance finish =
  classicStep threadPolicy [txReferenceInputs] $ \action continue ->
    pconstr action $ \arm args ->
      plet (pcaseInt arm [pconstrFields (pnonEmpty args const), args]) $ \fields ->
        pnonEmpty fields $ \input afterInput ->
          pnonEmpty afterInput $ \output rest ->
            continue (pasInt # input) (pasInt # output) $ \move ->
              pconstr move.thread.state $ \tag fields' ->
                pguard (tag #== 0) $
                  pnonEmpty fields' $ \state _ ->
                    pif
                      (arm #== 0)
                      ( pfieldsN 3 rest $ \case
                          [opening, checkpoint, budget] -> \_ ->
                            move.nextHash #== move.thread.ownHash
                              #&& move.nextState
                                #== advance state opening (pasByteStr # checkpoint) (pasInt # budget) (pasList # move.field txReferenceInputs) (pasByteStr # certPolicy)
                          _ -> \_ -> perror
                      )
                      (finish state move)

-- | A scan whose finish arm has a fixed successor.
scanToStep ::
  Advance s ->
  (Term s PData -> Term s PData) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
scanToStep advance finish = plam $ \nextHash threadPolicy certPolicy ctx ->
  nestedScanFlatFinishStep threadPolicy certPolicy advance
    (\state move -> move.nextHash #== pasByteStr # nextHash #&& move.nextState #== finish state)
    ctx

{- | @Continue(Args { input_index, output_index,
fraud_proof_mint_redeemer_index })@: @finalize@, then the family's check.
-}
finalizer :: (Thread s -> Term s PBool) -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
finalizer established = plam $ \proofPolicy proofAddress threadPolicy ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \finish ->
        pnonEmpty finish.arguments (\outputIndex afterOutput -> finish.closes (pasInt # outputIndex) (pasInt # pat 0 afterOutput))
          #&& established finish.thread
    )
    ctx
