{- | Port of the @mint@ validator of
@onchain/aiken/validators/computation-thread.ak@, with the layouts of
@lib/midgard/computation-thread.ak@.

A computation thread token is minted into the first step of a fraud proof
(@Init@) and burned when the thread ends: by its last step, beside the mint of
a fraud proof token (@Success@), or by a cancellation (@BurnForCancellation@).
Its asset name is the fraud category id followed by the header hash of the
block the thread disputes.
-}
module Midgard.Validators.ComputationThread (computationThreadMint) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisOnlyAsset,
  pisSingleToken,
  pnoReferenceScript,
  poutput,
  pscriptContext,
  pscriptHashOf,
  psignedBy,
  ptokensPresent,
  txMint,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txSignatories,
 )
import Midgard.Lib.Data ((#&&), pat, pats, pcaseInt, pcheck, pconstr, pconstrFields, pguard, pisEmpty, pnonEmpty, punpair)
import Midgard.Lib.LinkedList (pnodeInfo, pnodeKey)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- Library constants -----------------------------------------------------------

catalogueName, hubName, blockPrefix :: Term s PByteString
catalogueName = pconstant "MIDGARD_FRAUD_PROOF_CATALOGUE"
hubName = pconstant "MIDGARD_HUB_ORACLE"
blockPrefix = pconstant "MBLC"

{- | @computation_thread.mint@. Parameters, in blueprint order:
@fraud_proof_catalogue_script_hash@ and @hub_oracle_script_hash@. The profile
gives @plutarch_phas_validator_hash@. Any purpose but minting fails.
-}
computationThreadMint :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
computationThreadMint env = plam $ \catalogue hub ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ -- The redeemer is read by position (D1): the constructor selects the
        -- arm, and each arm reads the fields it uses.
        pconstr redeemer $ \arm fields ->
          pcaseInt
            arm
            [ pinit env (pasByteStr # catalogue) (pasByteStr # hub) (pasByteStr # pat 0 purposeFields) tx fields
            , -- Success { burning_token_asset_name }: the policy's own mint is
              -- exactly that name burned once. The rest is checked by the last
              -- step and by the fraud proof policy, which reads this redeemer
              -- by its constructor. L15: the policy is in the mint field.
              pcheck
                ( pisSingleToken
                    # (pasByteStr # pat 0 fields)
                    # (-1)
                    # (ptokensPresent # (pasByteStr # pat 0 purposeFields) # (pasMap # pat txMint tx))
                )
            , -- BurnForCancellation { burning_token_asset_name }: the whole
              -- mint is that name of this policy burned once. L15: this policy
              -- is in the mint field, so a mint of one policy is this one's.
              pcheck (ponlyMint # (pasByteStr # pat 0 fields) # (-1) # (pasMap # pat txMint tx))
            ]
      ]

{- | @Init@. Fields: the first step output's index, the fraud category id, the
fraud category (the first step's script hash), its membership proof, and the
reference input indices of the catalogue, the hub oracle and the disputed
block.
-}
pinit ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pinit env catalogue hub own tx fields =
  pats [0, 1, 2, 3, 4, 5, 6] fields $ \case
    [outputIndex, categoryIdData, categoryData, proof, catalogueIndex, hubIndex, blockIndex] ->
      pats [txReferenceInputs, txOutputs, txMint, txSignatories, txRedeemers] tx $ \case
        [refsData, outputsData, mintData, signatoriesData, redeemersData] ->
          plet (pasList # refsData) $ \refs ->
            plet (pasByteStr # categoryIdData) $ \categoryId ->
              plet (pasByteStr # categoryData) $ \category ->
                -- 1 and 2. The catalogue's root, and the phas withdrawal that
                -- proves the category under it.
                plet (pasByteStr # pauthenticDatum catalogue catalogueName (pindexFrom0 (pasInt # catalogueIndex) refs)) $ \root ->
                  -- 3. The state queue policy, field 4 of the hub datum, which
                  -- is read by position.
                  plet (pasByteStr # pat 4 (pconstrFields (phubDatum hub (pindexFrom0 (pasInt # hubIndex) refs)))) $ \stateQueue ->
                    -- 4. The disputed block: a node of the state queue, whose
                    -- key is its header hash. Only the element's constructor
                    -- and its NFT name are read.
                    pinput (pindexFrom0 (pasInt # blockIndex) refs) $ \_ block ->
                      pnodeInfo stateQueue blockPrefix 4 block $ \_ _ blockName _ _ _ ->
                        plet (categoryId <> pnodeKey 4 blockName) $ \name ->
                          -- 5 to 8. The first step output.
                          poutput (pindexFrom0 (pasInt # outputIndex) (pasList # outputsData)) $ \address value datum referenceScript ->
                            pnonEmpty (pasMap # value) $ \_ assets ->
                              -- A write under the thread token: every step reads
                              -- this datum by position, the first step takes its
                              -- state as `None` and a cancellation needs its
                              -- prover. It is exactly `StepDatum { fraud_prover,
                              -- data: None }`, as Aiken's cast and pattern
                              -- require, so the thread can always be stepped or
                              -- cancelled.
                              pconstr (pinlineDatum datum) $ \datumTag datumFields ->
                                pnonEmpty datumFields $ \prover afterProver ->
                                  pnonEmpty afterProver $ \state afterState ->
                                    pcheck
                                      ( pscriptHashOf address #== category
                                          #&& pisOnlyAsset # own # name # assets
                                          #&& pnoReferenceScript referenceScript
                                          #&& datumTag #== 0
                                          #&& pisEmpty afterState
                                          #&& pconstr state (\stateTag stateFields -> stateTag #== 1 #&& pisEmpty stateFields)
                                          -- 9. The prover signs.
                                          #&& psignedBy # (pasByteStr # prover) # (pasList # signatoriesData)
                                          -- 10. The token is the whole mint.
                                          #&& ponlyMint # name # 1 # (pasMap # mintData)
                                          #&& pmembership env root categoryId category proof (pasMap # redeemersData)
                                      )
        _ -> perror
    _ -> perror

{- | @utils.plutarch_phas@: the phas withdrawal's redeemer is a list whose
first four elements are the root, the CBOR of the key, the CBOR of the value
and the proof. The proof is compared as @Data@, as Aiken does.

L10 and L17: a redeemer under @Withdraw@ exists only for a withdrawal of the
transaction, and a Plutus script's withdrawal runs it, so phas checks the
membership in this transaction.
-}
pmembership ::
  Env ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pmembership env root key category proof redeemers =
  pnonEmpty (pasList # (pphasRedeemer env # redeemers)) $ \rootData afterRoot ->
    pnonEmpty afterRoot $ \keyData afterKey ->
      pnonEmpty afterKey $ \valueData afterValue ->
        pnonEmpty afterValue $ \proofData _ ->
          pasByteStr # rootData #== root
            #&& pasByteStr # keyData #== pcborBytes # key
            #&& pasByteStr # valueData #== pcborBytes # category
            #&& proofData #== proof

-- Helpers not in the library --------------------------------------------------

{- | The redeemer of the phas withdrawal (@get_unique_withdraw_redeemer@): the
first entry whose purpose is @Withdraw@ (index 2) of a credential with that
hash. The credential's kind is not read. L17: a key credential's withdrawal
has no redeemer, so a match is the script's. The script fails when there is
none.
-}
pphasRedeemer :: Env -> Term s (PBuiltinList (PBuiltinPair PData PData) :--> PData)
pphasRedeemer env = phoistAcyclic $ pfix $ \self -> plam $ \redeemers ->
  pnonEmpty redeemers $ \entry rest ->
    punpair entry $ \purpose redeemer ->
      pconstr purpose $ \tag fields ->
        pif
          (tag #== 2 #&& pasByteStr # pat 0 (pconstrFields (pat 0 fields)) #== pconstant env.phasValidatorHash)
          redeemer
          (self # rest)

{- | @cbor.serialise@ of a bytestring as @Data@, built without @serialiseData@:
up to 64 bytes it is the definite-length head (@0x40 + n@ below 24, else
@0x58 n@) and the bytes. Longer bytestrings are chunked by the encoder, so
those are serialised by the builtin.
-}
pcborBytes :: Term s (PByteString :--> PByteString)
pcborBytes = phoistAcyclic $ plam $ \b ->
  plet (plengthBS # b) $ \n ->
    -- Both heads are below 256, so the coercion to a byte is exact.
    pif
      (n #< 24)
      (pconsBS # punsafeCoerce (n + 64) # b)
      ( pif
          (n #<= 64)
          (pconstant "\x58" <> (pconsBS # punsafeCoerce n # b))
          -- Reached only by a key over 64 bytes, so a thread token name over 32
          -- bytes, which the ledger refuses; kept for want of a recorded fact.
          (pserialiseData # pforgetData (pdata b))
      )

{- | @utils.get_authentic_input_with_nft_at@ and the inline datum: the input's
value is Ada and exactly one token, of this policy and name, in quantity one.
The address is not checked, as in Aiken.
-}
pauthenticDatum :: Term s PByteString -> Term s PByteString -> Term s PData -> Term s PData
pauthenticDatum policy name input =
  pinput input $ \_ output ->
    poutput output $ \_ value datum _ ->
      -- L3: the Ada entry is first.
      pguard (pnonEmpty (pasMap # value) (\_ assets -> pisOnlyAsset # policy # name # assets)) (pinlineDatum datum)

{- | @hub.get_datum@ without the datum's shape check: the input pays to
@Script(hub)@ and its value is Ada and one hub oracle token. The datum is
inline; the caller reads it by position.
-}
phubDatum :: Term s PByteString -> Term s PData -> Term s PData
phubDatum hub input =
  pinput input $ \_ output ->
    poutput output $ \address value datum _ ->
      pguard
        ( pscriptHashOf address #== hub
            #&& pnonEmpty (pasMap # value) (\_ assets -> pisOnlyAsset # hub # hubName # assets)
        )
        (pinlineDatum datum)

{- | Whether a mint field holds one policy with exactly one asset, of this name
and quantity. Called by a minting script for its own mint: L15, its policy is
in the field, so the one policy is its own.
-}
ponlyMint :: Term s (PByteString :--> PInteger :--> PBuiltinList (PBuiltinPair PData PData) :--> PBool)
ponlyMint = phoistAcyclic $ plam $ \name quantity mint ->
  pnonEmpty mint $ \entry rest ->
    pisEmpty rest #&& punpair entry (\_ tokens -> pisSingleToken # name # quantity # (pasMap # tokens))
