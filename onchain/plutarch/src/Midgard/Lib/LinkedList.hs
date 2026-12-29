{- | Port of the linked-list library the Midgard validators use:
@aiken_design_patterns/linked_list@ and @linked_list/internal@ at v1.7.0.

A list element is a UTxO holding Ada and exactly one NFT of the list policy,
with an inline datum

> Element { data: Root { data } | Node { data }, link: Option<NodeKey> }
> = Constr 0 [Constr 0 [root data] | Constr 1 [node data], Constr 0 [B key] | Constr 1 []]

The root NFT is named by the root key; a node NFT is the node prefix followed
by the node key, and a link names the next node by its key alone.

Aiken's helpers cast every element datum they read to @Element<Data, Data>@.
Here a spent or referenced element's datum is read by position, taking only
what the caller uses (PORT-STATE, D1); an element output the transaction
creates is checked where its shape matters (see 'pinit').

The Aiken helpers return a reader that is later run with the policy and the
root key or node namespace (@run_root_with@, @run_element_with@). Here those
are plain arguments, and the caller's checks are a continuation.
-}
module Midgard.Lib.LinkedList (
  -- * The element datum
  pelement,
  pisNoLink,
  pnodeKey,
  pinNamespace,

  -- * Links
  plinkIs,
  pbelowLink,
  pbeforeLink,
  pexactLinkEq,

  -- * Element outputs the transaction creates
  pcreatedElement,
  pcreatedLinkEq,
  pcreatedLinkIs,

  -- * Authentication
  pnftOf,
  pauthenticateElement,
  pelementInfo,
  pnodeInfo,
  pisOnlyMintUnderPolicy,
  psingularAuthenticInput,
  plistElement,
  PDual (..),
  pdualInputs,

  -- * Operations
  pinit,
  pdeinit,
  pdeinitByHub,
  Order (..),
  pinsert,
  premove,
  pnotMember,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP

import Midgard.Lib.Context (padaOf, pcredentialEq, pindexFrom0, pinlineDatum, pinput, pisSingleToken, poutRefEq, poutput, pquantity, ptokens, ptokensPresent)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pconstr, pconstrFields, pguard, pguardNot, pisEmpty, pnoMore, pnonEmpty, punpair, pwrapsBytes, (#&&))
import Midgard.Lib.Hub (hubName)
import Plutarch.Prelude hiding ((#&&), (#||))

-- The element datum -----------------------------------------------------------

{- | The constructor index of an element's data (0 root, 1 node), its payload
and its link, read by position. Nothing else of the datum is looked at.
-}
pelement :: Term s PData -> (Term s PInteger -> Term s PData -> Term s PData -> Term s b) -> Term s b
pelement datum k =
  pnonEmpty (pconstrFields datum) $ \elementData afterData ->
    pconstr elementData $ \tag payloadFields ->
      k tag (pat 0 payloadFields) (pat 0 afterData)

-- | Whether a link is @None@ (@Constr 1 []@), read by its constructor index.
pisNoLink :: Term s PData -> Term s PBool
pisNoLink link = pconstr link $ \tag _ -> tag #== 1

{- | A node's key: its NFT name without the prefix of the given length
(@bytearray.drop@).
-}
pnodeKey :: Integer -> Term s PByteString -> Term s PByteString
pnodeKey prefixLength name =
  -- L18: a 32-byte slice reaches the end of any ledger asset name.
  psliceBS # pconstant prefixLength # 32 # name

-- | Whether an asset name is in the node namespace (@bytearray.take@ of the prefix length).
pinNamespace :: Term s PByteString -> Integer -> Term s PByteString -> Term s PBool
pinNamespace prefix prefixLength name = psliceBS # 0 # pconstant prefixLength # name #== prefix

-- Links -----------------------------------------------------------------------

-- | Whether the link of a spent element, read by position, is @Some(key)@.
plinkIs :: Term s (PByteString :--> PData :--> PBool)
plinkIs = phoistAcyclic $ plam $ \key link ->
  pconstr link $ \tag fields -> tag #== 0 #&& pasByteStr # pat 0 fields #== key

{- | The key is below the key a link names; @None@ names none. A link of
another constructor fails the script.
-}
pbelowLink :: Term s (PByteString :--> PData :--> PBool)
pbelowLink = phoistAcyclic $ plam $ \operator link ->
  pconstr link $ \tag fields -> pcaseInt tag [operator #< pasByteStr # pat 0 fields, pconstant True]

{- | @key_fits_between@'s check against the next key, for an ascending list:
the key is below the link's key, or the link is @None@. The link's shape is
checked by the caller. As 'pbelowLink', but a link of any constructor other
than @Some@ passes.
-}
pbeforeLink :: Term s (PByteString :--> PData :--> PBool)
pbeforeLink = phoistAcyclic $ plam $ \key link -> pbeforeLinkIn True key link

-- | Whether the first key comes before the second in the list's order.
pprecedes :: Bool -> Term s PByteString -> Term s PByteString -> Term s PBool
pprecedes ascending a b = if ascending then a #< b else b #< a

{- | @key_fits_between@'s check against the next key: the key comes before the
link's key, or the link is @None@.
-}
pbeforeLinkIn :: Bool -> Term s PByteString -> Term s PData -> Term s PBool
pbeforeLinkIn ascending key link =
  pconstr link $ \tag fields -> pif (tag #== 0) (pprecedes ascending key (pasByteStr # pat 0 fields)) (pconstant True)

{- | @a == b@ for two links after Aiken's casts of both to
@Option<ByteArray>@: both @Constr 0 [B x]@ with the same bytes, or both
@Constr 1 []@. Links of different constructors fail the script.
-}
pexactLinkEq :: Term s (PData :--> PData :--> PBool)
pexactLinkEq = phoistAcyclic $ plam $ \a b ->
  pconstr a $ \tagA fieldsA ->
    pconstr b $ \tagB fieldsB ->
      pguard (tagA #== tagB) $
        pcaseInt
          tagA
          [ pnonEmpty fieldsA $ \x restA ->
              pnonEmpty fieldsB $ \y restB ->
                pisEmpty restA #&& pisEmpty restB #&& pasByteStr # x #== pasByteStr # y
          , pisEmpty fieldsA #&& pisEmpty fieldsB
          ]

-- Element outputs the transaction creates ---------------------------------------

{- | The datum of an element output the transaction creates, with the shape
@authenticate_element_utxo_and_get_info@'s cast to @Element<Data, Data>@
fixes: @Constr 0@ with exactly two fields, its data with exactly one. Passes
the element data, its constructor index (callers select 0 or 1 and fail on
anything else), the payload and the link. The link's shape is checked where it
is compared ('pcreatedLinkEq', 'pcreatedLinkIs').

Kept on writes: every reader of the list reads an element by position.
-}
pcreatedElement :: Term s PData -> (Term s PData -> Term s PInteger -> Term s PData -> Term s PData -> Term s b) -> Term s b
pcreatedElement datum k =
  pconstr datum $ \tag fields ->
    pnonEmpty fields $ \elementData afterData ->
      pnonEmpty afterData $ \link afterLink ->
        pconstr elementData $ \dataTag dataFields ->
          pnonEmpty dataFields $ \payload afterPayload ->
            pguard (tag #== 0 #&& pisEmpty afterLink #&& pisEmpty afterPayload) $
              k elementData dataTag payload link

{- | @created == spent@ for two links, the first of an element output, which
must be exactly @Some(bytes)@ (@Constr 0 [B _]@) or @None@ (@Constr 1 []@),
the second of a spent element, read by position.
-}
pcreatedLinkEq :: Term s (PData :--> PData :--> PBool)
pcreatedLinkEq = phoistAcyclic $ plam $ \created spent ->
  pconstr created $ \createdTag createdFields ->
    pconstr spent $ \spentTag spentFields ->
      createdTag #== spentTag
        #&& pcaseInt
          createdTag
          [ pnonEmpty createdFields (\x rest -> pisEmpty rest #&& pasByteStr # x #== pasByteStr # pat 0 spentFields)
          , pisEmpty createdFields
          ]

-- | Whether the link of an element output is exactly @Some(key)@.
pcreatedLinkIs :: Term s (PByteString :--> PData :--> PBool)
pcreatedLinkIs = pwrapsBytes

-- Authentication --------------------------------------------------------------

{- | @utils.get_lovelace_and_single_nft_name@: the value is Ada and exactly one
token, of the given policy, in quantity one. Passes the lovelace and the token
name on. L3: the Ada entry is first (docs/ledger-invariants.md).
-}
pnftOf :: Term s PByteString -> Term s PData -> (Term s PInteger -> Term s PByteString -> Term s b) -> Term s b
pnftOf policy value k =
  pnonEmpty (pasMap # value) $ \ada rest ->
    pnonEmpty rest $ \entry more ->
      pnoMore more $
        punpair entry $ \entryPolicy names ->
          pnonEmpty (pasMap # names) $ \token moreNames ->
            pnoMore moreNames $
              punpair token $ \name quantity ->
                pguard (pasByteStr # entryPolicy #== policy #&& pasInt # quantity #== 1) $
                  plet (pasByteStr # name) $ \name' -> k (padaOf ada) name'

{- | @authenticate_element_utxo_and_get_info@ without the datum cast: an output
holding Ada and one NFT of the list policy, with an inline datum. Passes the
address, lovelace, NFT name, datum and reference script on.
-}
pauthenticateElement ::
  Term s PByteString ->
  Term s PData ->
  (Term s PData -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s PData -> Term s b) ->
  Term s b
pauthenticateElement policy output k =
  poutput output $ \address value datum referenceScript ->
    pnftOf policy value $ \lovelace name ->
      plet (pinlineDatum datum) $ \datum' -> k address lovelace name datum' referenceScript

{- | @get_element_info@ run with the list's policy, root key and node prefix:
an authentic element, then for a root its NFT name is the root key, and for a
node its NFT name starts with the prefix. The root continuation gets the
address, lovelace, root data, link and reference script; the node one gets the
NFT name (the key with its prefix, see 'pnodeKey') before the data.
-}
pelementInfo ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Integer ->
  Term s PData ->
  (Term s PData -> Term s PInteger -> Term s PData -> Term s PData -> Term s PData -> Term s b) ->
  (Term s PData -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s PData -> Term s PData -> Term s b) ->
  Term s b
pelementInfo policy rootKey prefix prefixLength output onRoot onNode =
  pauthenticateElement policy output $ \address lovelace name datum referenceScript ->
    pelement datum $ \tag payload link ->
      pcaseInt
        tag
        [ pguard (name #== rootKey) $ onRoot address lovelace payload link referenceScript
        , pguard (psliceBS # 0 # pconstant prefixLength # name #== prefix) $
            onNode address lovelace name payload link referenceScript
        ]

-- | 'pelementInfo' for a caller that accepts only a node; a root fails.
pnodeInfo ::
  Term s PByteString ->
  Term s PByteString ->
  Integer ->
  Term s PData ->
  (Term s PData -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s PData -> Term s PData -> Term s b) ->
  Term s b
pnodeInfo policy prefix prefixLength output =
  pelementInfo policy perror prefix prefixLength output (\_ _ _ _ _ -> perror)

{- | @is_only_mint_under_policy@: the policy's mint is exactly one asset, with
this name and quantity. L15: called for the minting script's own policy, which
is in the mint field, so Aiken's @expect Some@ of its entry always holds;
'ptokensPresent' fails the script otherwise.
-}
pisOnlyMintUnderPolicy ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PBool
pisOnlyMintUnderPolicy policy name quantity mint =
  pisSingleToken # name # quantity # (ptokensPresent # policy # mint)

{- | Whether an input's value is a list element candidate: after the Ada entry
(L3), exactly one policy, the list's. This is the shape
@validate_singular_authentic_input_helper@ classifies by.
-}
pcandidate :: Term s (PByteString :--> PData :--> PBool)
pcandidate = phoistAcyclic $ plam $ \policy input ->
  pinput input $ \_ output ->
    poutput output $ \_ value _ _ ->
      pnonEmpty (pasMap # value) $ \_ rest ->
        pcaseList rest (pconstant False) $ \entry more ->
          pisEmpty more #&& punpair entry (\entryPolicy _ -> pasByteStr # entryPolicy #== policy)

{- | The one candidate input. Aiken folds from the last input: it takes the
last candidate, then fails at any earlier one. So the transaction has exactly
one candidate, which is what this walk checks.
-}
psingularCandidate :: Term s (PByteString :--> PBuiltinList PData :--> PData)
psingularCandidate = phoistAcyclic $ pfix $ \self -> plam $ \policy inputs ->
  pnonEmpty inputs $ \input rest ->
    pif
      (pcandidate # policy # input)
      (pguard (pnoCandidate # policy # rest) input)
      (self # policy # rest)

pnoCandidate :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoCandidate = phoistAcyclic $ pfix $ \self -> plam $ \policy inputs ->
  pcaseList inputs (pconstant True) $ \input rest ->
    pif (pcandidate # policy # input) (pconstant False) (self # policy # rest)

{- | @validate_singular_authentic_input@: the one candidate input holds one
token of its policy, in quantity one, and has an inline datum. Passes the
input, its lovelace, the NFT name and the datum on. No candidate fails.
-}
psingularAuthenticInput ::
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  (Term s PData -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s b) ->
  Term s b
psingularAuthenticInput policy inputs k =
  plet (psingularCandidate # policy # inputs) $ \input ->
    pinput input $ \_ output ->
      poutput output $ \_ value datum _ ->
        pnonEmpty (pasMap # value) $ \ada rest ->
          pnonEmpty rest $ \entry _ ->
            punpair entry $ \_ names ->
              pnonEmpty (pasMap # names) $ \token moreNames ->
                pnoMore moreNames $
                  punpair token $ \name quantity ->
                    pguard (pasInt # quantity #== 1) $
                      plet (pasByteStr # name) $ \name' ->
                        plet (pinlineDatum datum) $ \datum' ->
                          k input (padaOf ada) name' datum'

{- | @internal_input_processor_validator@: the list policy's entry holds one
token, in quantity one, and the datum is inline. Passes the lovelace, the NFT
name and the datum on.
-}
plistElement ::
  Term s (PBuiltinPair PData PData) ->
  Term s (PBuiltinPair PData PData) ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s PData -> Term s b) ->
  Term s b
plistElement ada entry datum k =
  punpair entry $ \_ names ->
    pnonEmpty (pasMap # names) $ \token moreNames ->
      pnoMore moreNames $
        punpair token $ \name quantity ->
          pguard (pasInt # quantity #== 1) $
            plet (padaOf ada) $ \lovelace ->
              plet (pasByteStr # name) $ \name' ->
                plet (pinlineDatum datum) $ \datum' -> k lovelace name' datum'

{- | The state of @validate_dual_authentic_inputs_helper@'s fold, which runs
from the last input to the first: no list input yet; one (output reference,
address, payment credential, lovelace, NFT name, inline datum); or two, with
their payment credential, the anchor's address, lovelace, NFT name and datum,
and the other's lovelace, NFT name and datum.
-}
data PDual (s :: S)
  = PDNone
  | PDOne (Term s PData) (Term s PData) (Term s PData) (Term s PInteger) (Term s PByteString) (Term s PData)
  | PDTwo (Term s PData) (Term s PData) (Term s PInteger) (Term s PByteString) (Term s PData) (Term s PInteger) (Term s PByteString) (Term s PData)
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
                        (pcon (PDTwo credential firstAddress firstLovelace firstName firstDatum lovelace name datum'))
                        ( pguard
                            (poutRefEq # ref # anchorRef)
                            (pcon (PDTwo credential address lovelace name datum' firstLovelace firstName firstDatum))
                        )
                )
                state
            PDTwo credential _ _ _ _ _ _ _ ->
              pguardNot (pcredentialEq # credential # pnonEmpty (pconstrFields address) const) state

-- Operations ------------------------------------------------------------------

{- | @init@ run with the list's policy and root key. Requires the one-time
authorisation, an authentic element output whose NFT is the root key, a mint
of exactly that NFT under the policy, and a datum that is exactly
@Element { data: Root { data }, link: None }@. Passes the address, lovelace,
root data and reference script to the caller's checks.

The datum's shape is checked in full because this output is a new list root:
every later reader of the root (the state queue's commit, merge and
confirmed-state readers) casts the whole element, so a root with another shape
would refuse all of them and the list could never be used or closed.
-}
pinit ::
  Term s PBool ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PData -> Term s PInteger -> Term s PData -> Term s PData -> Term s b) ->
  Term s b
pinit nonceValidated policy rootKey output mint k =
  pguard nonceValidated $
    pauthenticateElement policy output $ \address lovelace name datum referenceScript ->
      pguard (name #== rootKey #&& pisOnlyMintUnderPolicy policy rootKey 1 mint) $
        pconstr datum $ \elementTag elementFields ->
          pnonEmpty elementFields $ \elementData afterData ->
            pnonEmpty afterData $ \link afterLink ->
              pnoMore afterLink $
                pconstr elementData $ \dataTag dataFields ->
                  pnonEmpty dataFields $ \rootData afterRootData ->
                    pguard
                      ( elementTag #== 0
                          #&& dataTag #== 0
                          #&& pisEmpty afterRootData
                          #&& pconstr link (\linkTag linkFields -> linkTag #== 1 #&& pisEmpty linkFields)
                      )
                      $ k address lovelace rootData referenceScript

{- | @deinit@ run with the list's policy and root key: the one authentic list
input is the root, its NFT is the root key and is the only asset the policy
burns, once, and its link is @None@. Passes the input, its lovelace and the
root data to the caller's checks.

The spent root's datum is read by position (D1): its data constructor and its
link constructor, nothing else.
-}
pdeinit ::
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PData -> Term s PInteger -> Term s PData -> Term s b) ->
  Term s b
pdeinit policy rootKey inputs mint k =
  psingularAuthenticInput policy inputs $ \input lovelace name datum ->
    pelement datum $ \tag rootData link ->
      pguard
        ( tag #== 0
            #&& name #== rootKey
            #&& pisOnlyMintUnderPolicy policy rootKey (-1) mint
            #&& pisNoLink link
        )
        $ k input lovelace rootData

{- | The @Deinit@ arm of a list policy the hub oracle gates
(@operator_directory.deinit@, @fee_accounts@): one hub-oracle token is burned
and the empty list's root with it. Takes the hub policy, the list policy, the
root key and the transaction's fields.

The hub token sits at @Script(hub_oracle)@, which has no spend handler,
wherever a reader authenticates it, so on a working deployment it cannot be
spent and this arm cannot succeed; it is ported as written.
-}
pdeinitByHub :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s PUnit
pdeinitByHub hub ownPolicy root tx =
  pats [0, 4] tx $ \case
    [inputsD, mintD] ->
      plet (pasMap # mintD) $ \mint ->
        pguard (pquantity # hubName # (ptokens # hub # mint) #== -1) $
          pdeinit ownPolicy root (pasList # inputsD) mint (\_ _ _ -> pconstant ())
    _ -> perror

{- | The key order 'pinsert' keeps. 'AscendingShared' is 'Ascending' with the
check against the next key made by the hoisted 'pbeforeLink' instead of in
place: the same verdicts, another script.
-}
data Order = Ascending | AscendingShared | Descending

{- | @insert_ascending@ or @insert_descending@: @insert_ordered@ and
@common_insertion_validations@, run with the list's policy, root key, node
prefix and its length. The one authentic list input is the anchor; the
continued anchor keeps its whole address, NFT and data and links to the new
node; the new node shares the anchor's payment credential, is a @Node@ in the
namespace, is the only asset the policy mints, once, and links to the anchor's
old successor; the new key comes after a node anchor's key and before the old
successor's. The continuation gets the anchor's constructor index (0 root, 1
node), its lovelace change, and the new node's lovelace, key, payload and link.
-}
pinsert ::
  Order ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Integer ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  (Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s PData -> Term s b) ->
  Term s b
pinsert order policy root prefix prefixLength continuedAnchor newNode inputs mint k =
  psingularAuthenticInput policy inputs $ \anchorInput anchorLovelace anchorName anchorDatum ->
    pauthenticateElement policy continuedAnchor $ \continuedAddress continuedLovelace continuedName continuedDatum _ ->
      pauthenticateElement policy newNode $ \newAddress newLovelace newName newDatum _ ->
        pcreatedElement continuedDatum $ \continuedData continuedTag _ continuedLink ->
          pcreatedElement newDatum $ \_ newTag newPayload newLink ->
            -- The spent anchor, by position.
            pnonEmpty (pconstrFields anchorDatum) $ \anchorData afterAnchorData ->
              plet (pat 0 afterAnchorData) $ \anchorLink ->
                plet (pnodeKey prefixLength newName) $ \newKey ->
                  plet (pinput anchorInput (\_ output -> pat 0 (pconstrFields output))) $ \anchorAddress ->
                    pguard
                      ( anchorAddress #== continuedAddress
                          #&& pcredentialEq # pat 0 (pconstrFields anchorAddress) # pat 0 (pconstrFields newAddress)
                          #&& anchorName #== continuedName
                          #&& anchorData #== continuedData
                          #&& pinNamespace prefix prefixLength newName
                          #&& pisOnlyMintUnderPolicy policy newName 1 mint
                          #&& pcreatedLinkIs # newKey # continuedLink
                          #&& pcreatedLinkEq # newLink # anchorLink
                          #&& newTag #== 1
                          #&& beforeLink newKey anchorLink
                          #&& pcaseInt
                            continuedTag
                            [ anchorName #== root
                            , pinNamespace prefix prefixLength anchorName #&& pprecedes ascending (pnodeKey prefixLength anchorName) newKey
                            ]
                      )
                      $ k continuedTag (continuedLovelace - anchorLovelace) newLovelace newKey newPayload newLink
  where
    ascending = case order of
      Descending -> False
      _ -> True
    beforeLink key link = case order of
      AscendingShared -> pbeforeLink # key # link
      _ -> pbeforeLinkIn ascending key link

{- | @remove@, run with the list's policy, root key, node prefix and its
length: the two authentic list inputs ('pdualInputs') are the anchor, named by
its output reference, and the removed node; the continued anchor keeps its
address, NFT and data and links to the removed node's successor; the removed
node is a @Node@ in the namespace whose NFT is the only asset the policy
burns, once; the anchor linked to it; a root anchor's NFT is the root key and
a node anchor's is in the namespace. The continuation gets the anchor's
constructor index and NFT name, its lovelace change, and the removed node's
lovelace, key, payload and link. Both spent datums are read by position.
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
  (Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s PData -> Term s PUnit) ->
  Term s PUnit
premove policy root prefix prefixLength anchorRef continuedAnchor inputs mint k =
  pmatch (pdualInputs # policy # anchorRef # inputs) $ \case
    PDTwo _ anchorAddress anchorLovelace anchorName anchorDatum removedLovelace removedName removedDatum ->
      pauthenticateElement policy continuedAnchor $ \continuedAddress continuedLovelace continuedName continuedDatum _ ->
        pcreatedElement continuedDatum $ \continuedData continuedTag _ continuedLink ->
          pnonEmpty (pconstrFields anchorDatum) $ \anchorData afterAnchorData ->
            pnonEmpty (pconstrFields removedDatum) $ \removedData afterRemovedData ->
              pconstr removedData $ \removedTag removedPayloadFields ->
                plet (pnodeKey prefixLength removedName) $ \removedKey ->
                  plet (pat 0 afterRemovedData) $ \removedLink ->
                    pguard
                      ( pinNamespace prefix prefixLength removedName
                          #&& continuedAddress #== anchorAddress
                          #&& continuedName #== anchorName
                          #&& continuedData #== anchorData
                          #&& removedTag #== 1
                          #&& pisOnlyMintUnderPolicy policy removedName (-1) mint
                          #&& plinkIs # removedKey # pat 0 afterAnchorData
                          #&& pcreatedLinkEq # continuedLink # removedLink
                          #&& pcaseInt continuedTag [anchorName #== root, pinNamespace prefix prefixLength anchorName]
                      )
                      $ k continuedTag anchorName (continuedLovelace - anchorLovelace) removedLovelace removedKey (pat 0 removedPayloadFields) removedLink
    _ -> perror

{- | @operator_is_not_a_member@ of an ascending list with the given node prefix
length; the function takes the list's policy, root name and node prefix, the
key, the reference inputs and an index. The reference input at the index
(never a negative one) is an authentic element of the list whose key is below
the given one (a root has none) and whose link, if any, is above it. Its datum
is read by position.
-}
pnotMember :: Integer -> Term s (PByteString :--> PByteString :--> PByteString :--> PByteString :--> PBuiltinList PData :--> PInteger :--> PBool)
pnotMember prefixLength = phoistAcyclic $ plam $ \policy root prefix operator refs index ->
  pinput (pindexFrom0 index refs) $ \_ element ->
    pelementInfo
      policy
      root
      prefix
      prefixLength
      element
      (\_ _ _ link _ -> pbelowLink # operator # link)
      (\_ _ name _ link _ -> pnodeKey prefixLength name #< operator #&& pbelowLink # operator # link)
