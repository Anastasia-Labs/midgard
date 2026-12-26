{- | Port of the @spend@ and @mint@ validators of
@onchain/aiken/validators/fee-accounts.ak@, with
@onchain/aiken/lib/midgard/fee-accounts.ak@.

Fee accounts are a linked list: the root holds the NFT
@MIDGARD_FEE_ACCOUNTS@ and the data @B ""@; each node holds
@MFEE ++ operator@ and @NodeData { accrued_lovelace }@ (@Constr 0 [I n]@).
The state queue's merge credits a block's fees to its producer's node, with
@CreditFees@ (spend) on an existing node or @CreateAndCredit@ (mint) on a new
one; the merge yield binds the credited amount to the block's total.

A spent element's datum is read by position (PORT-STATE, D1). An element
output the transaction creates is checked to be an @Element@ of two fields
whose data has one field, and its link to be @Some(bytes)@ or @None@, as
Aiken's cast to @Element<Data, Data>@ does: every later reader of the list
reads it by position.
-}
module Midgard.Validators.FeeAccounts (feeAccountsSpend, feeAccountsMint) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Context (
  pcredentialEq,
  phasPolicy,
  pindex,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pnoReferenceScript,
  poutput,
  poutRefEq,
  pquantity,
  prewardingRedeemer,
  pscriptContext,
  psignedBy,
  ptokens,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pguard, pguardNot, pisEmpty, pnonEmpty, punpair, pwrapsInt, (#&&))
import Midgard.Lib.Hub (hubName)
import Midgard.Lib.LinkedList (
  pauthenticateElement,
  pbeforeLink,
  pcreatedElement,
  pcreatedLinkEq,
  pcreatedLinkIs,
  pdeinitByHub,
  pinit,
  pinNamespace,
  pisOnlyMintUnderPolicy,
  plinkIs,
  plistElement,
  pnftOf,
  pnodeKey,
  psingularAuthenticInput,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- Names -----------------------------------------------------------------------

rootName, nodePrefix :: Term s PByteString
rootName = pconstant "MIDGARD_FEE_ACCOUNTS"
nodePrefix = pconstant "MFEE"

nodePrefixLength :: Integer
nodePrefixLength = 4

-- | @MergeToConfirmedStateV1@ in @state_queue.MintRedeemer@.
mergeArm :: Integer
mergeArm = 5

-- Spend -----------------------------------------------------------------------

{- | @fee_accounts.spend@. Every purpose but spending fails.

Parameters, in blueprint order: @fee_accounts_policy_id@,
@state_queue_policy_id@, @reserve_observer_script_hash@.
-}
feeAccountsSpend :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
feeAccountsSpend = plam $ \feePolicyData sqPolicyData reserveData ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ perror
      , plet (pasByteStr # feePolicyData) $ \feePolicy ->
          pconstr redeemer $ \arm fields ->
            pcaseInt
              arm
              [ -- ListStateTransition: some token of the list policy is minted
                -- or burned, so the mint policy checks the list change. L7: the
                -- mint field has no empty policy map, so the policy's presence
                -- is `!dict.is_empty(tokens)` (docs/ledger-invariants.md).
                pcheck (phasPolicy # feePolicy # (pasMap # pat 4 tx))
              , pcreditFees feePolicy (pasByteStr # sqPolicyData) (pat 0 purposeFields) tx fields
              , pclaimFees feePolicy (pasByteStr # reserveData) (pat 0 purposeFields) tx fields
              ]
      ]

{- | @CreditFees { credited_amount, fee_account_output_index,
state_queue_mint_redeemer_index }@: the state queue's merge redeemer names
this input in a @CreditExistingFeeAccount@ credit, and the node continues with
@credited_amount@ added to its balance.
-}
pcreditFees ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pcreditFees feePolicy sqPolicy ownRef tx fields =
  pats [0, 2, 4, 9] tx $ \case
    [inputsData, outputsData, mintData, redeemersData] ->
      pats [0, 1, 2] fields $ \case
        [credited, outputIndex, sqIndex] ->
          pupdateElement
            feePolicy
            (pownCredit # ownRef # (pasList # inputsData) # (pmergeCredits sqPolicy (pasMap # redeemersData) (pasInt # sqIndex)))
            (pasList # outputsData)
            (pasInt # outputIndex)
            (pasMap # mintData)
            $ \_ _ change old new referenceScript ->
              pcheck
                ( 0 #<= change
                    #&& pnoReferenceScript referenceScript
                    -- `expect NodeData { accrued_lovelace } = input_data`, read
                    -- by position (D1): the spent node's datum.
                    #&& pwrapsInt # (pasInt # pat 0 (pconstrFields old) + pasInt # credited) # new
                )
        _ -> perror
    _ -> perror

{- | The spent output of the input named by the first
@CreditExistingFeeAccount@ credit whose input is this one. The index is read
with the builtin @drop_list@, as Aiken's @list.find@ reads it, so a negative
index reads the first input; the found index is then refused if negative, as
@list.at@ in @one_to_one@ refuses it. No such credit fails.

Each credit is read by its constructor index and first field only (D1).
@state_queue.mint@, which runs, and the merge yield read the same redeemer;
the yield refuses a credit of any other constructor.
-}
pownCredit :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData :--> PData)
pownCredit = phoistAcyclic $ plam $ \ownRef inputs ->
  pfix $ \self -> plam $ \credits ->
    pnonEmpty credits $ \credit rest ->
      pconstr credit $ \tag fields ->
        pif
          (tag #== 0)
          ( plet (pasInt # pat 0 fields) $ \index ->
              pinput (pindex # index # inputs) $ \ref spent ->
                pif (poutRefEq # ref # ownRef) (pguard (0 #<= index) spent) (self # rest)
          )
          (self # rest)

{- | @utils.get_redeemer_at(redeemers, Mint(state_queue_policy_id), index)@,
then @expect MergeToConfirmedStateV1 { fee_credits, .. }@: the merge's fee
credits. @list.at@ refuses a negative index. The purpose is compared by its
parts (the ledger builds it); the redeemer is read by constructor index and
field position (D1), @state_queue.mint@ running with it.
-}
pmergeCredits ::
  Term s PByteString ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PInteger ->
  Term s (PBuiltinList PData)
pmergeCredits sqPolicy redeemers index =
  punpair (pindexFrom0 index redeemers) $ \purpose redeemer ->
    pguard (pconstr purpose (\tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== sqPolicy)) $
      pconstr redeemer $ \tag fields -> pguard (tag #== pconstant mergeArm) (pasList # pat 5 fields)

{- | @ClaimFees { fee_account_output_index }@: the reserve observer's
@ClaimL2Fees@ redeemer names this input and authorises exactly its balance,
the operator signs, and the node continues with a zero balance.
-}
pclaimFees ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
pclaimFees feePolicy reserveHash ownRef tx fields =
  pats [0, 2, 4, 8, 9] tx $ \case
    [inputsData, outputsData, mintData, signatories, redeemersData] ->
      -- `expect ClaimL2Fees { fee_account_input_index, authorized_fee_lovelace, .. }`,
      -- read by constructor index and position (D1). The reserve observer
      -- runs with this redeemer (L17) and reads the rest itself.
      pconstr (prewardingRedeemer # reserveHash # (pasMap # redeemersData)) $ \observerArm observerFields ->
        pguard (observerArm #== 2) $
          pats [1, 3] observerFields $ \case
            [inputIndex, authorized] ->
              -- `one_to_one`: `list.at` refuses a negative index, and the
              -- input there is this one.
              pinput (pindexFrom0 (pasInt # inputIndex) (pasList # inputsData)) $ \ref spent ->
                pguard (poutRefEq # ref # ownRef) $
                  pupdateElement
                    feePolicy
                    spent
                    (pasList # outputsData)
                    (pasInt # pat 0 fields)
                    (pasMap # mintData)
                    $ \tag name change old new referenceScript ->
                      -- `expect Some(operator) = m_key`: a node.
                      pguard (tag #== 1) $
                        -- `expect NodeData { accrued_lovelace } = input_data`,
                        -- read by position (D1).
                        plet (pasInt # pat 0 (pconstrFields old)) $ \accrued ->
                          pcheck
                            ( 0 #<= change
                                #&& pnoReferenceScript referenceScript
                                #&& 0 #< accrued
                                #&& pasInt # authorized #== accrued
                                #&& pwrapsInt # 0 # new
                                #&& psignedBy # pnodeKey nodePrefixLength name # (pasList # signatories)
                            )
            _ -> perror
    _ -> perror

{- | @spend_for_updating_elements_data@ of @linked_list/advanced@, run with the
fee list's names, from the spent output of the element input onwards: no token
of the list policy is minted or burned, the output at the index (never a
negative one) is the continued element, and 'pupdate' holds.
-}
pupdateElement ::
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PData -> Term s PData -> Term s PData -> Term s PUnit) ->
  Term s PUnit
pupdateElement policy spent outputs outputIndex mint k =
  -- L7: the mint field has no empty policy map, so the policy's absence is
  -- `dict.is_empty(tokens)` (docs/ledger-invariants.md).
  pguardNot (phasPolicy # policy # mint) $
    pupdate policy rootName nodePrefix nodePrefixLength spent (pindexFrom0 outputIndex outputs) k

-- Mint ------------------------------------------------------------------------

{- | @fee_accounts.mint@. Every purpose but minting fails.

Parameters, in blueprint order: @hub_oracle_script_hash@,
@state_queue_policy_id@.
-}
feeAccountsMint :: Term s (PData :--> PData :--> PData :--> PUnit)
feeAccountsMint = plam $ \hubData sqPolicyData ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ plet (pasByteStr # pat 0 purposeFields) $ \ownPolicy ->
          pconstr redeemer $ \arm fields ->
            pcaseInt
              arm
              [ -- Init { output_index }
                pinitArm (pasByteStr # hubData) ownPolicy tx fields
              , -- Deinit: one hub-oracle token is burned and the empty
                -- list's root with it.
                pdeinitByHub (pasByteStr # hubData) ownPolicy rootName tx
              , pcreateAndCredit (pasByteStr # sqPolicyData) ownPolicy tx fields
              , pcloseEmptyAccount ownPolicy tx fields
              ]
      ]

{- | @Init@: one hub-oracle token is minted, and the root goes to the output at
the redeemer's index (never a negative one), with no reference script, at a
script address with no stake credential, holding @B ""@.
-}
pinitArm :: Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pinitArm hub ownPolicy tx fields =
  pats [2, 4] tx $ \case
    [outputsData, mintData] ->
      plet (pasMap # mintData) $ \mint ->
        pinit
          (pquantity # hubName # (ptokens # hub # mint) #== 1)
          ownPolicy
          rootName
          (pindexFrom0 (pasInt # pat 0 fields) (pasList # outputsData))
          mint
          ( \address _ rootData referenceScript ->
              pcheck
                ( pnoReferenceScript referenceScript
                    #&& pnonEmpty
                      (pconstrFields address)
                      (\credential afterCredential -> pconstr credential (\tag _ -> tag #== 1) #&& pconstr (pat 0 afterCredential) (\tag _ -> tag #== 1))
                    -- `root_data == env.empty_data`, the empty bytes. Data of
                    -- another kind fails here and is unequal in Aiken.
                    #&& plengthBS # (pasByteStr # rootData) #== 0
                )
          )
    _ -> perror

{- | @CreateAndCredit { operator, credited_amount, anchor_element_output_index,
inserted_node_output_index, state_queue_mint_redeemer_index }@: the state
queue's merge redeemer has exactly one credit, a @CreateAndCreditFeeAccount@,
and the operator's node is inserted in ascending order with
@credited_amount@ as its balance, at the anchor's address.
-}
pcreateAndCredit :: Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pcreateAndCredit sqPolicy ownPolicy tx fields =
  pats [0, 2, 4, 9] tx $ \case
    [inputsData, outputsData, mintData, redeemersData] ->
      pats [0, 1, 2, 3, 4] fields $ \case
        [operator, credited, anchorIndex, insertedIndex, sqIndex] ->
          -- `fee_credits: [CreateAndCreditFeeAccount { .. }]`: one credit, of
          -- that constructor. Its field is read by the merge yield (D1).
          pguard
            ( pnonEmpty
                (pmergeCredits sqPolicy (pasMap # redeemersData) (pasInt # sqIndex))
                (\credit rest -> pisEmpty rest #&& pconstr credit (\tag _ -> tag #== 1))
            )
            $ plet (pasList # outputsData)
            $ \outputs ->
              pinsertAscending
                ownPolicy
                rootName
                nodePrefix
                nodePrefixLength
                -- `list.at` refuses a negative index.
                (pindexFrom0 (pasInt # anchorIndex) outputs)
                (pindexFrom0 (pasInt # insertedIndex) outputs)
                (pasList # inputsData)
                (pasMap # mintData)
                $ \change key payload anchorReferenceScript insertedReferenceScript ->
                  pcheck
                    ( pnoReferenceScript anchorReferenceScript
                        #&& pnoReferenceScript insertedReferenceScript
                        #&& 0 #<= change
                        #&& key #== pasByteStr # operator
                        #&& pwrapsInt # (pasInt # credited) # payload
                    )
        _ -> perror
    _ -> perror

{- | @CloseEmptyAccount { anchor_element_input_outref,
anchor_element_output_index }@: a node with a zero balance is removed, its
operator signing.
-}
pcloseEmptyAccount :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pcloseEmptyAccount ownPolicy tx fields =
  pats [0, 2, 4, 8] tx $ \case
    [inputsData, outputsData, mintData, signatories] ->
      pnonEmpty fields $ \anchorRef afterAnchorRef ->
        premove
          ownPolicy
          rootName
          nodePrefix
          nodePrefixLength
          anchorRef
          -- `list.at` refuses a negative index.
          (pindexFrom0 (pasInt # pat 0 afterAnchorRef) (pasList # outputsData))
          (pasList # inputsData)
          (pasMap # mintData)
          $ \change key payload referenceScript ->
            pcheck
              ( pnoReferenceScript referenceScript
                  #&& 0 #<= change
                  #&& psignedBy # key # (pasList # signatories)
                  -- `expect NodeData { accrued_lovelace: 0 } = removed_data`,
                  -- read by position (D1): the removed node's datum.
                  #&& pasInt # pat 0 (pconstrFields payload) #== 0
              )
    _ -> perror

-- Linked list -----------------------------------------------------------------
--
-- The fee list's own variants of the operations of `Midgard.Lib.LinkedList`,
-- run with the list's policy, root key and node prefix. 'pinsertAscending'
-- requires the new node's whole address to be the anchor's, the fee list's
-- rule, where Aiken's helper (and the library's 'pinsert') compares payment
-- credentials only; 'premove' does not pass the removed node's lovelace on.
-- Addresses of spent and created elements are both built by the ledger and are
-- compared as whole `Data`, as Aiken's `==` does (PORT-STATE, cost consequence 5).

{- | The checks of @spend_for_updating_elements_data@ after its
@one_to_one@ lookup, given the element input's spent output and the continued
output: both are authentic elements; the address, NFT name, link and
constructor are kept; a root's NFT is the root key and a node's is in the
namespace. The continuation gets the constructor index (0 root, 1 node), the
NFT name, the lovelace change, the old and new payloads and the continued
output's reference script.
-}
pupdate ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Integer ->
  Term s PData ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PData -> Term s PData -> Term s PData -> Term s b) ->
  Term s b
pupdate policy rootKey prefix prefixLength spent continued k =
  pauthenticateElement policy spent $ \address lovelace name datum _ ->
    pauthenticateElement policy continued $ \continuedAddress continuedLovelace continuedName continuedDatum continuedReferenceScript ->
      pnonEmpty (pconstrFields datum) $ \elementData afterData ->
        pconstr elementData $ \tag payloadFields ->
          pcreatedElement continuedDatum $ \_ continuedTag continuedPayload continuedLink ->
            pguard
              ( address #== continuedAddress
                  #&& name #== continuedName
                  #&& pcreatedLinkEq # continuedLink # pat 0 afterData
                  #&& tag #== continuedTag
                  #&& pcaseInt tag [name #== rootKey, pinNamespace prefix prefixLength name]
              )
              $ k tag name (continuedLovelace - lovelace) (pat 0 payloadFields) continuedPayload continuedReferenceScript

{- | @insert_ascending@ (@insert_ordered@ with @Less@ and
@common_insertion_validations@): the one authentic list input is the anchor;
the continued anchor keeps its address, NFT and data and links to the new
node; the new node is a @Node@ in the namespace, is the only asset the policy
mints, once, and links to the anchor's old successor; the new key is above a
node anchor's key and below the old successor's. The continuation gets the
anchor's lovelace change, the new key, the new node's payload and the
reference scripts of the continued anchor and of the new node.

The new node's whole address must be the continued anchor's: the
@CreateAndCredit@ check @inserted_output.address == anchor_output.address@,
made here where both addresses are at hand. It implies Aiken's own
requirement that the new node's payment credential is the anchor's. A caller
that allows another stake part would compare the payment credentials instead.
-}
pinsertAscending ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Integer ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PInteger -> Term s PByteString -> Term s PData -> Term s PData -> Term s PData -> Term s b) ->
  Term s b
pinsertAscending policy rootKey prefix prefixLength continuedAnchor newNode inputs mint k =
  psingularAuthenticInput policy inputs $ \anchorInput anchorLovelace anchorName anchorDatum ->
    pauthenticateElement policy continuedAnchor $ \continuedAddress continuedLovelace continuedName continuedDatum continuedReferenceScript ->
      pauthenticateElement policy newNode $ \newAddress _ newName newDatum newReferenceScript ->
        pcreatedElement continuedDatum $ \continuedData continuedTag _ continuedLink ->
          pcreatedElement newDatum $ \_ newTag newPayload newLink ->
            -- The spent anchor, by position.
            pnonEmpty (pconstrFields anchorDatum) $ \anchorData afterAnchorData ->
              plet (pat 0 afterAnchorData) $ \anchorLink ->
                plet (pnodeKey prefixLength newName) $ \newKey ->
                  pguard
                    ( pinput anchorInput (\_ output -> pat 0 (pconstrFields output)) #== continuedAddress
                        #&& newAddress #== continuedAddress
                        #&& anchorName #== continuedName
                        #&& anchorData #== continuedData
                        #&& pinNamespace prefix prefixLength newName
                        #&& pisOnlyMintUnderPolicy policy newName 1 mint
                        #&& pcreatedLinkIs # newKey # continuedLink
                        #&& pcreatedLinkEq # newLink # anchorLink
                        #&& newTag #== 1
                        #&& pbeforeLink # newKey # anchorLink
                        #&& pcaseInt
                          continuedTag
                          [ anchorName #== rootKey
                          , pinNamespace prefix prefixLength anchorName #&& pnodeKey prefixLength anchorName #< newKey
                          ]
                    )
                    $ k (continuedLovelace - anchorLovelace) newKey newPayload continuedReferenceScript newReferenceScript

{- | @remove@: the two authentic list inputs ('pdualInputs') are the anchor,
named by its output reference, and the removed node; the continued anchor
keeps its address, NFT and data and links to the removed node's successor; the
removed node is a @Node@ in the namespace whose NFT is the only asset the
policy burns, once; the anchor linked to it; a root anchor's NFT is the root
key and a node anchor's is in the namespace. The continuation gets the
anchor's lovelace change, the removed key, the removed node's payload and the
continued anchor's reference script. Both spent datums are read by position.
-}
premove ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Integer ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PInteger -> Term s PByteString -> Term s PData -> Term s PData -> Term s PUnit) ->
  Term s PUnit
premove policy rootKey prefix prefixLength anchorRef continuedAnchor inputs mint k =
  pmatch (pdualInputs # policy # anchorRef # inputs) $ \case
    PDTwo _ anchorAddress anchorLovelace anchorName anchorDatum removedName removedDatum ->
      pauthenticateElement policy continuedAnchor $ \continuedAddress continuedLovelace continuedName continuedDatum continuedReferenceScript ->
        pcreatedElement continuedDatum $ \continuedData continuedTag _ continuedLink ->
          pnonEmpty (pconstrFields anchorDatum) $ \anchorData afterAnchorData ->
            pnonEmpty (pconstrFields removedDatum) $ \removedData afterRemovedData ->
              pconstr removedData $ \removedTag removedPayloadFields ->
                plet (pnodeKey prefixLength removedName) $ \removedKey ->
                  pguard
                    ( pinNamespace prefix prefixLength removedName
                        #&& continuedAddress #== anchorAddress
                        #&& continuedName #== anchorName
                        #&& continuedData #== anchorData
                        #&& removedTag #== 1
                        #&& pisOnlyMintUnderPolicy policy removedName (-1) mint
                        #&& plinkIs # removedKey # pat 0 afterAnchorData
                        #&& pcreatedLinkEq # continuedLink # pat 0 afterRemovedData
                        #&& pcaseInt continuedTag [anchorName #== rootKey, pinNamespace prefix prefixLength anchorName]
                    )
                    $ k (continuedLovelace - anchorLovelace) removedKey (pat 0 removedPayloadFields) continuedReferenceScript
    _ -> perror

{- | The state of @validate_dual_authentic_inputs_helper@'s fold, which runs
from the last input to the first: no list input yet; one (output reference,
address, payment credential, lovelace, NFT name, inline datum); or two, with
their payment credential, the anchor's address, lovelace, NFT name and datum,
and the other's NFT name and datum.
-}
data PDual (s :: S)
  = PDNone
  | PDOne (Term s PData) (Term s PData) (Term s PData) (Term s PInteger) (Term s PByteString) (Term s PData)
  | PDTwo (Term s PData) (Term s PData) (Term s PInteger) (Term s PByteString) (Term s PData) (Term s PByteString) (Term s PData)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PDual instance PlutusType PDual

{- | @validate_dual_authentic_inputs_helper@, fold for fold. From the last
input back: the first input whose value is Ada and exactly one policy, the
list's, is the first list input (its one token has quantity one and its datum
is inline). After it, inputs at other payment credentials are ignored, and the
first at its credential must be a list input too; the one of the two whose
output reference is the anchor's is the anchor. After both, no input may sit
at that credential. Anything else fails.

The callback Aiken runs when the second input is found is run by the caller
on the result instead; every check is a failure, so the order does not change
the verdict.
-}
pdualInputs :: Term s (PByteString :--> PData :--> PBuiltinList PData :--> PDual)
pdualInputs = phoistAcyclic $ pfix $ \self -> plam $ \policy anchorRef inputs ->
  pcaseList inputs (pcon PDNone) $ \input rest ->
    plet (self # policy # anchorRef # rest) $ \state ->
      pinput input $ \ref output ->
        poutput output $ \address value datum _ ->
          pmatch state $ \case
            PDNone ->
              -- L3: the Ada entry is first.
              pnonEmpty (pasMap # value) $ \ada assets ->
                pcaseList assets state $ \entry more ->
                  pif
                    (pisEmpty more #&& punpair entry (\entryPolicy _ -> pasByteStr # entryPolicy #== policy))
                    ( plistElement ada entry datum $ \lovelace name datum' ->
                        pcon (PDOne ref address (pnonEmpty (pconstrFields address) const) lovelace name datum')
                    )
                    state
            PDOne firstRef firstAddress credential firstLovelace firstName firstDatum ->
              pif
                (pcredentialEq # credential # pnonEmpty (pconstrFields address) const)
                ( pnftOf policy value $ \lovelace name ->
                    plet (pinlineDatum datum) $ \datum' ->
                      pif
                        (poutRefEq # firstRef # anchorRef)
                        (pcon (PDTwo credential firstAddress firstLovelace firstName firstDatum name datum'))
                        ( pguard
                            (poutRefEq # ref # anchorRef)
                            (pcon (PDTwo credential address lovelace name datum' firstName firstDatum))
                        )
                )
                state
            PDTwo credential _ _ _ _ _ _ ->
              pguardNot (pcredentialEq # credential # pnonEmpty (pconstrFields address) const) state
