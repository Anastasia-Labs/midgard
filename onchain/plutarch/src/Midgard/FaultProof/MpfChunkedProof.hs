{- | Chunked MPF proof challenge thread (P049): port of
@onchain/aiken/validators/fraud-proofs/mpf-chunked-proof/challenge.ak@.

A single script serving as both the challenge thread's minting policy
(@InitChallenge@, @BurnChallenge@) and spending validator
(@FinalizeProofRedeemer@), parameterized by @hub_oracle_script_hash@.
-}
module Midgard.FaultProof.MpfChunkedProof (
  mpfChunkedProofChallenge,
) where

import Midgard.Lib.Context (
  padaOf,
  pfindInput,
  pindexFrom0,
  pinlineDatum,
  pinput,
  plovelace,
  pnoReferenceScript,
  poutput,
  pquantityIn,
  pscriptContext,
  pscriptHashOf,
  ptokens,
  txInputs,
  txMint,
  txOutputs,
  txReferenceInputs,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pguard,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
 )
import Midgard.Lib.Hub (phubStateQueue)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Midgard.Lib.Mpf.Chunked (
  pchallengeDatumIsWellFormed,
  pchallengeMatchesHeader,
  pverifyPublishedProof,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @sole_thread_token(value, policy)@: fails unless @policy@ holds one asset entry.
psoleThreadToken ::
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PByteString -> Term s PInteger -> Term s r) ->
  Term s r
psoleThreadToken policy entries k =
  pnonEmpty (ptokens # policy # entries) $ \entry rest ->
    pnoMore rest $
      punpair entry $ \nameD qtyD ->
        k (pasByteStr # nameD) (pasInt # qtyD)

-- | Count inputs carrying a positive quantity of @(policy, name)@.
pcountTokenInputs :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PInteger)
pcountTokenInputs = phoistAcyclic $ plam $ \policy name ->
  pfix $ \self -> plam $ \inputs ->
    pcaseList inputs 0 $ \inp rest ->
      pinput inp $ \_ out ->
        poutput out $ \_ val _ _ ->
          pif (0 #< pquantityIn # policy # name # val) (1 + self # rest) (self # rest)

-- | Sum lovelace paid to outputs with @VerificationKey(owner)@ payment credential.
ppaidToOwner :: Term s (PByteString :--> PBuiltinList PData :--> PInteger)
ppaidToOwner = phoistAcyclic $ plam $ \owner ->
  pfix $ \self -> plam $ \outs ->
    pcaseList outs 0 $ \out rest ->
      poutput out $ \addr val _ _ ->
        pconstr (pat 0 (pconstrFields addr)) $ \credTag credFields ->
          pif
            (credTag #== 0 #&& pasByteStr # pat 0 credFields #== owner)
            (plovelace val + self # rest)
            (self # rest)

{- | @fraud_proofs/mpf_chunked_proof/challenge.main@. Parameter:
@hub_oracle_script_hash@. Handles @mint@ (purpose 0) and @spend@ (purpose 1);
every other purpose fails.
-}
mpfChunkedProofChallenge :: Term s (PData :--> PData :--> PUnit)
mpfChunkedProofChallenge = plam $ \hubOracle ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ -- 0: Minting
        plet (pasByteStr # pat 0 purposeFields) $ \ownPolicy ->
          pconstr redeemer $ \arm fields ->
            pcaseInt
              arm
              [ -- 0: InitChallenge { nonce_input_index, challenge_output_index,
                --   hub_oracle_ref_input_index, challenged_block_ref_input_index,
                --   challenged_root_domain }
                pats [0, 1, 2, 3, 4] fields $ \case
                  [nonceIdxD, chalOutIdxD, hubRefIdxD, blockRefIdxD, domain] ->
                    pats [txInputs, txReferenceInputs, txOutputs, txMint] tx $ \case
                      [inputsD, refsD, outputsD, mintD] ->
                        plet (pasList # refsD) $ \refs ->
                          plet (phubStateQueue (pasByteStr # hubOracle) refs (pasInt # hubRefIdxD)) $ \stateQueue ->
                            pinput (pindexFrom0 (pasInt # blockRefIdxD) refs) $ \_ node ->
                              pnodeInfo stateQueue (pconstant "MBLC") 4 node $ \_ _ blockName payload _ _ ->
                                plet (pat 0 (pconstrFields payload)) $ \header ->
                                  plet (pnodeKey 4 blockName) $ \headerHash ->
                                    pinput (pindexFrom0 (pasInt # nonceIdxD) (pasList # inputsD)) $ \nonceOutRef _ ->
                                      plet (pblake2b_256 # (pserialiseData # nonceOutRef)) $ \nonce ->
                                        psoleThreadToken ownPolicy (pasMap # mintD) $ \mintedName mintedQty ->
                                          poutput (pindexFrom0 (pasInt # chalOutIdxD) (pasList # outputsD)) $ \outAddr outVal outDatum outRefScript ->
                                            pguard (pnoReferenceScript outRefScript) $
                                              plet (pinlineDatum outDatum) $ \challenge ->
                                                pcheck $
                                                  mintedName #== nonce
                                                    #&& mintedQty #== 1
                                                    #&& pscriptHashOf outAddr #== ownPolicy
                                                    #&& pquantityIn # ownPolicy # nonce # outVal #== 1
                                                    #&& pchallengeDatumIsWellFormed # challenge
                                                    #&& pchallengeMatchesHeader # challenge # header # headerHash # domain
                      _ -> perror
                  _ -> perror
              , -- 1: BurnChallenge { challenge_input_index }
                pats [txInputs, txMint] tx $ \case
                  [inputsD, mintD] ->
                    pinput (pindexFrom0 (pasInt # pat 0 fields) (pasList # inputsD)) $ \_ chalOut ->
                      poutput chalOut $ \inAddr chalVal _ _ ->
                        psoleThreadToken ownPolicy (pasMap # mintD) $ \burntName burntQty ->
                          pcheck $
                            pscriptHashOf inAddr #== ownPolicy
                              #&& burntQty #== (-1)
                              #&& pquantityIn # ownPolicy # burntName # chalVal #== 1
                  _ -> perror
              ]
      , -- 1: Spending
        pnonEmpty purposeFields $ \ownOutRef afterRef ->
          pconstr (pat 0 afterRef) $ \dTag dFields ->
            pguard (dTag #== 0) $
              plet (pat 0 dFields) $ \challenge ->
                pats [txInputs, txReferenceInputs, txOutputs, txMint] tx $ \case
                  [inputsD, refsD, outputsD, mintD] ->
                    plet (pasList # inputsD) $ \inputs ->
                      poutput (pfindInput # ownOutRef # inputs) $ \ownAddr ownVal _ _ ->
                        plet (pscriptHashOf ownAddr) $ \ownScriptHash ->
                          -- L3: Ada is the first entry of a UTxO value; skip it once for both lovelace and tokens.
                          pnonEmpty (pasMap # ownVal) $ \adaEntry ownAssets ->
                            psoleThreadToken ownScriptHash ownAssets $ \threadName threadQty ->
                              psoleThreadToken ownScriptHash (pasMap # mintD) $ \burntName burntQty ->
                                pcheck $
                                  threadQty #== 1
                                    #&& burntName #== threadName
                                    #&& burntQty #== (-1)
                                    #&& pcountTokenInputs # ownScriptHash # threadName # inputs #== 1
                                    #&& pverifyPublishedProof # (pasList # refsD) # challenge # redeemer
                                    #&& padaOf adaEntry #<= ppaidToOwner # (pasByteStr # pat 0 (pconstrFields challenge)) # (pasList # outputsD)
                  _ -> perror
      ]
