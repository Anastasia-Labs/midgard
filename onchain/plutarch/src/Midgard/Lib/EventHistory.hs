{- | Port of the live @onchain/aiken/lib/midgard/event-history/*@ modules:
@horizon@, @ordering@, @node-role@, @retained-data@, @funding@, @order-facts@,
and @proof-evidence@, together with @user_events.out_ref_to_nonce@.
-}
module Midgard.Lib.EventHistory (
  -- * Nonce derivation (@user_events@)
  poutRefToNonce,

  -- * Temporal predicates (@horizon@)
  peligible,
  pcapturedAfterCoverage,
  pcapturePermitted,
  pretirementPermitted,
  pmutationPermitted,

  -- * Ordering and list authentication (@ordering@)
  maxProtectionTime,
  pvalidKey,
  pprecedes,
  pvalidLink,
  pcontainsGap,
  ptokenName,
  pauthenticateLink,
  pauthenticateLinkWith,

  -- * Role-checked absence (@node_role@)
  pauthenticatedAbsence,

  -- * Prepublished external data (@retained_data@)
  pdatumHash,
  pauthenticateRetainedData,
  pauthenticateRetainedRef,

  -- * Structural funding projection (@funding@)
  porderAssets,

  -- * Order facts, capture, and reopening (@order_facts@)
  pfromNode,
  preferenced,
  ppayloadId,
  popenPayload,
  pcommitment,
  pmatchesKind,
  pwithdrawalInfoMatches,
  pcapturePayload,
  pcapturePayloadWith,
  pcaptureOpen,
  pcaptureOpenWith,
  pcapture,
  pcaptureRefs,
  popens,
  preopen,
  pfromAssetList,

  -- * Current list evidence (@proof_evidence@)
  pabsence,
  ppresence,
) where

import Midgard.Env (Env (..))
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisSingleToken,
  pnoReferenceScript,
  poutRefEq,
  poutput,
  pspendsRef,
  ptokens,
  txReferenceInputs,
  txValidRange,
 )
import Midgard.Lib.Data (
  (#&&),
  (#/=),
  (#||),
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconsPair,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pguardNot,
  pisEmpty,
  pisNone,
  pmapData,
  pnilPairs,
  pnoMore,
  pnonEmpty,
  punpair,
 )
import Midgard.Lib.Interval (pclosedBounds)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

type Entries = PBuiltinList (PBuiltinPair PData PData)

-- Builtins --------------------------------------------------------------------

pbData :: Term s (PByteString :--> PData)
pbData = punsafeBuiltin PLC.BData

piData :: Term s (PInteger :--> PData)
piData = punsafeBuiltin PLC.IData

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

pmkPairData :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPairData = punsafeBuiltin PLC.MkPairData

plistOf :: [Term s PData] -> Term s PData
plistOf xs = plistToData # foldr (\x acc -> pconsBuiltin # x # acc) (pcon PNil) xs

-- Nonce derivation (midgard/user_events) --------------------------------------

-- | @user_events.out_ref_to_nonce@: @blake2b_256(cbor.serialise(out_ref))@.
poutRefToNonce :: Term s PData -> Term s PByteString
poutRefToNonce outRef = pblake2b_256 # (pserialiseData # outRef)

-- Temporal predicates (midgard/event_history/horizon) -------------------------

-- | @horizon.eligible@: @0 <= start < end@ and @start < inclusion <= end@.
peligible :: Term s (PInteger :--> PInteger :--> PInteger :--> PBool)
peligible = plam $ \inclusionTime startTime endTime ->
  0 #<= startTime
    #&& startTime #< endTime
    #&& startTime #< inclusionTime
    #&& inclusionTime #<= endTime

-- | @horizon.captured_after_coverage@: @0 <= header_end < lower <= upper@.
pcapturedAfterCoverage :: Term s (PInteger :--> PInteger :--> PInteger :--> PBool)
pcapturedAfterCoverage = plam $ \headerEnd lower upper ->
  0 #<= headerEnd
    #&& headerEnd #< lower
    #&& lower #<= upper

-- | @horizon.capture_permitted@: coverage half plus merge-maturity clock half.
pcapturePermitted :: Env -> Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PBool)
pcapturePermitted env = plam $ \headerEnd blockTime lower upper ->
  pcapturedAfterCoverage # headerEnd # lower # upper
    #&& upper #< blockTime + pconstant env.blockMaturityDurationV1

-- | @horizon.retirement_permitted@: @0 < inclusion_time <= authenticated_finalized_end@.
pretirementPermitted :: Term s (PInteger :--> PInteger :--> PBool)
pretirementPermitted = plam $ \inclusionTime finalizedEnd ->
  0 #< inclusionTime #&& inclusionTime #<= finalizedEnd

-- | @horizon.mutation_permitted@: @protected_until <= lower@.
pmutationPermitted :: Term s PInteger -> Term s PInteger -> Term s PBool
pmutationPermitted protectedUntil lower = protectedUntil #<= lower

-- Ordering and list authentication (midgard/event_history/ordering) -----------

-- | @ordering.max_protection_time@.
maxProtectionTime :: Integer
maxProtectionTime = 9_223_372_036_854_775_807

-- | @ordering.valid_key@: a 32-byte ordering key.
pvalidKey :: Term s PByteString -> Term s PBool
pvalidKey key = plengthBS # key #== 32

-- | @ordering.precedes@: valid 32-byte key strictly after @position@.
pprecedes :: Term s (PData :--> PByteString :--> PBool)
pprecedes = phoistAcyclic $ plam $ \position key ->
  plengthBS # key #== 32
    #&& pconstr
      position
      ( \tag fields ->
          pcaseInt
            tag
            [ pconstant True
            , plet (pasByteStr # pat 0 fields) $ \predKey ->
                plengthBS # predKey #== 32 #&& predKey #< key
            ]
      )

-- | @ordering.valid_link@: bounded protection time, valid position and ordered successor.
pvalidLink :: Term s (PData :--> PBool)
pvalidLink = phoistAcyclic $ plam $ \link ->
  pnonEmpty (pconstrFields link) $ \posD f1 ->
    pnonEmpty f1 $ \nextD f2 ->
      plet (pasInt # pat 0 f2) $ \prot ->
        0 #<= prot
          #&& prot #<= pconstant maxProtectionTime
          #&& pconstr
            posD
            ( \posTag posFields ->
                pcaseInt
                  posTag
                  [ pconstr nextD $ \nextTag nextFields ->
                      pcaseInt nextTag [plengthBS # (pasByteStr # pat 0 nextFields) #== 32, pconstant True]
                  , plet (pasByteStr # pat 0 posFields) $ \key ->
                      plengthBS # key #== 32
                        #&& pconstr
                          nextD
                          ( \nextTag nextFields ->
                              pcaseInt
                                nextTag
                                [ plet (pasByteStr # pat 0 nextFields) $ \nextKey ->
                                    plengthBS # nextKey #== 32 #&& key #< nextKey
                                , pconstant True
                                ]
                          )
                  ]
            )

-- | @ordering.contains_gap@: valid 32-byte target strictly inside @(position, next)@.
pcontainsGap :: Term s (PData :--> PByteString :--> PBool)
pcontainsGap = phoistAcyclic $ plam $ \link target ->
  plengthBS # target #== 32
    #&& pnonEmpty
      (pconstrFields link)
      ( \posD f1 ->
          pconstr posD (\posTag posFields -> pcaseInt posTag [pconstant True, pasByteStr # pat 0 posFields #< target])
            #&& pconstr (pat 0 f1) (\nextTag nextFields -> pcaseInt nextTag [target #< pasByteStr # pat 0 nextFields, pconstant True])
      )

-- | @ordering.token_name@: @""@ for @Root@, the key bytes for @Key(key)@.
ptokenName :: Term s PData -> Term s PByteString
ptokenName position =
  pconstr position $ \tag fields -> pcaseInt tag [pconstant "", pasByteStr # pat 0 fields]

{- | @ordering.authenticate@, passing the authenticated link datum, output
value, position tag and token name, successor tag and fields, and link payload
to a continuation without re-unwrapping the link.
-}
pauthenticateLinkWith ::
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s r) ->
  Term s r
pauthenticateLinkWith output policy address k =
  poutput output $ \outAddr val datum refScript ->
    -- PORT-STATE cost consequence 5: ledger-built addresses compared as Data.
    pguard (outAddr #== address #&& pnoReferenceScript refScript) $
      plet (pinlineDatum datum) $ \linkData ->
        pconstr linkData $ \linkTag linkFields ->
          pguard (linkTag #== 0) $
            pfieldsN 4 linkFields $ \case
              [posD, nextD, protD, payloadD] -> \extra ->
                pnoMore extra $
                  plet (pasInt # protD) $ \prot ->
                    pguard (0 #<= prot #&& prot #<= pconstant maxProtectionTime) $
                      pconstr posD $ \posTag posFields ->
                        plet
                          ( pcaseInt
                              posTag
                              [ pnoMore posFields (pconstant "")
                              , pnonEmpty posFields $ \keyD more ->
                                  pnoMore more $
                                    plet (pasByteStr # keyD) $ \key ->
                                      pguard (plengthBS # key #== 32) key
                              ]
                          )
                          $ \name ->
                            pconstr nextD $ \nextTag nextFields ->
                              pguard
                                ( pcaseInt
                                    nextTag
                                    [ pnonEmpty nextFields $ \nextKeyD more ->
                                        pnoMore more $
                                          plet (pasByteStr # nextKeyD) $ \nextKey ->
                                            plengthBS # nextKey #== 32 #&& (posTag #== 0 #|| name #< nextKey)
                                    , pisEmpty nextFields
                                    ]
                                    -- L3: the Ada entry is first; `policy` is a
                                    -- 28-byte script hash, never Ada's empty policy.
                                    #&& pnonEmpty (pasMap # val) (\_ rest -> pisSingleToken # name # 1 # (ptokens # policy # rest))
                                )
                                $ k linkData val posTag name nextTag nextFields payloadD
              _ -> \_ -> perror

-- | @ordering.authenticate@: authenticates a history node output and returns its @Link<Data>@.
pauthenticateLink :: Term s (PData :--> PByteString :--> PData :--> PData)
pauthenticateLink = phoistAcyclic $ plam $ \output policy address ->
  pauthenticateLinkWith output policy address (\linkData _ _ _ _ _ _ -> linkData)

-- Role-checked absence (midgard/event_history/node_role) ----------------------

{- | @node_role.authenticated_absence@: authenticates the list node, eagerly
decodes @Content<Data>@ and enforces the @Root@/@Key@ role invariant before
evaluating the strict gap or equal-key filler branches.
-}
pauthenticatedAbsence :: Term s (PData :--> PByteString :--> PData :--> PByteString :--> PBool)
pauthenticatedAbsence = phoistAcyclic $ plam $ \output policy address target ->
  pauthenticateLinkWith output policy address $ \_ _ posTag name nextTag nextFields payloadD ->
    pconstr payloadD $ \contentTag contentFields ->
      pevaluated
        ( pcaseInt
            contentTag
            [ pnoMore contentFields (pconstant @PUnit ())
            , pnonEmpty contentFields $ \refundKeyD more ->
                pnoMore more (pevaluated (pasByteStr # refundKeyD) (pconstant @PUnit ()))
            , pnonEmpty contentFields $ \_ more -> pnoMore more (pconstant @PUnit ())
            ]
        )
        $ pguard (pif (posTag #== 0) (contentTag #== 0) (contentTag #/= 0))
        $ pif
          ( plengthBS # target #== 32
              #&& (posTag #== 0 #|| name #< target)
              #&& pcaseInt nextTag [target #< pasByteStr # pat 0 nextFields, pconstant True]
          )
          (pconstant True)
          -- When contentTag == 1 (Filler), the eager role guard above already
          -- ensures posTag == 1 (Key(name)) with length name == 32.
          (contentTag #== 1 #&& name #== target)

-- Prepublished external data (midgard/event_history/retained_data) ------------

-- | @retained_data.datum_hash@: @blake2b_256(cbor.serialise(data))@.
pdatumHash :: Term s PData -> Term s PByteString
pdatumHash evData = pblake2b_256 # (pserialiseData # evData)

-- | Validate an @EventData@ output against retention address, key, and datum hash.
pauthenticateRetainedOutput ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData
pauthenticateRetainedOutput output retentionAddress eventKey expectedHash =
  poutput output $ \outAddr _ datum refScript ->
    pguard (outAddr #== retentionAddress #&& pnoReferenceScript refScript) $
      plet (pinlineDatum datum) $ \raw ->
        pconstr raw $ \tag fields ->
          pguard (tag #== 0) $
            pfieldsN 3 fields $ \case
              [eventKeyD, _, reclaimAuth] -> \extra ->
                pnoMore extra $
                  pconstr reclaimAuth $ \credTag credFields ->
                    pguard
                      ( (credTag #== 0 #|| credTag #== 1)
                          #&& pnonEmpty credFields (\hashD more -> pisEmpty more #&& pevaluated (pasByteStr # hashD) (pconstant True))
                          #&& pasByteStr # eventKeyD #== eventKey
                          #&& pblake2b_256 # (pserialiseData # raw) #== expectedHash
                      )
                      raw
              _ -> \_ -> perror

{- | @retained_data.authenticate@ against a transaction's @reference_inputs@.
L2: no reference input is also a spent input (docs/ledger-invariants.md), so
the @spent_inputs@ scan is omitted here.
-}
pauthenticateRetainedRef ::
  Term s (PBuiltinList PData :--> PInteger :--> PData :--> PByteString :--> PByteString :--> PData)
pauthenticateRetainedRef = phoistAcyclic $ plam $ \refs index retentionAddress eventKey expectedHash ->
  pguard (plengthBS # eventKey #== 32) $
    pinput (pindexFrom0 index refs) $ \_ output ->
      pauthenticateRetainedOutput output retentionAddress eventKey expectedHash

-- | Internal L2 variant for callers whose @eventKey@ is already a 32-byte blake2b-256 hash.
pauthenticateRetainedRefHashed ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData
pauthenticateRetainedRefHashed refs index retentionAddress eventKey expectedHash =
  pinput (pindexFrom0 index refs) $ \_ output ->
    pauthenticateRetainedOutput output retentionAddress eventKey expectedHash

{- | Full standalone @retained_data.authenticate@, checking explicit disjointness
from @spent_inputs@ for callers not backed by a ledger @TxInfo@.
-}
pauthenticateRetainedData ::
  Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PData :--> PByteString :--> PByteString :--> PData)
pauthenticateRetainedData = phoistAcyclic $ plam $ \refs spentInputs index retentionAddress eventKey expectedHash ->
  pguard (plengthBS # eventKey #== 32) $
    pinput (pindexFrom0 index refs) $ \ref output ->
      pguardNot (pspendsRef # ref # spentInputs) $
        pauthenticateRetainedOutput output retentionAddress eventKey expectedHash

-- Structural funding projection (midgard/event_history/funding) ---------------

-- | Drop the unique @(policy, [(key, 1)])@ entry from a sorted policy map, sharing its tail.
pdropPolicy :: Term s (PByteString :--> PByteString :--> Entries :--> Entries)
pdropPolicy = phoistAcyclic $ pfix $ \self -> plam $ \policy key entries ->
  pnonEmpty entries $ \entry rest ->
    punpair entry $ \entryPolicy tokens ->
      pif
        (pasByteStr # entryPolicy #== policy)
        (pguard (pisSingleToken # key # 1 # (pasMap # tokens)) rest)
        (pconsPair # entry # (self # policy # key # rest))

{- | @funding.order_assets@: removes the unique structural list token
@(policy, key, 1)@ and subtracts @structural_lovelace@ (removing the Ada entry
when reduced to zero) in a single pass.
-}
porderAssets :: Term s (PData :--> PByteString :--> PByteString :--> PInteger :--> PData)
porderAssets = phoistAcyclic $ plam $ \value policy key structuralLovelace ->
  pguard (0 #<= structuralLovelace) $
    plet (pasMap # value) $ \entries ->
      pnonEmpty entries $ \firstEntry rest ->
        punpair firstEntry $ \firstPolicy firstTokens ->
          pif
            (pasByteStr # firstPolicy #== pconstant "")
            ( pnonEmpty (pasMap # firstTokens) $ \adaCoin _ ->
                punpair adaCoin $ \_ adaData ->
                  plet (pasInt # adaData) $ \ada ->
                    pguard (structuralLovelace #<= ada) $
                      plet (pdropPolicy # policy # key # rest) $ \withoutPolicy ->
                        pmapData
                          # pif
                            (structuralLovelace #== 0)
                            (pconsPair # firstEntry # withoutPolicy)
                            ( plet (ada - structuralLovelace) $ \remaining ->
                                pif
                                  (remaining #== 0)
                                  withoutPolicy
                                  ( pconsPair
                                      # (pmkPairData # firstPolicy # (pmapData # (pconsPair # (pmkPairData # firstPolicy # (piData # remaining)) # pnilPairs)))
                                      # withoutPolicy
                                  )
                            )
            )
            ( pguard (structuralLovelace #== 0) $
                pmapData # (pdropPolicy # policy # key # entries)
            )

-- Order facts, capture, and reopening (midgard/event_history/order_facts) -----

-- | Top-level shape check of @Payload@: @DepositPayload(1)@ or @WithdrawalPayload(3)@.
pcheckPayloadHead :: Term s PData -> Term s a -> Term s a
pcheckPayloadHead payload rest =
  pconstr payload $ \tag fields ->
    pcaseInt
      tag
      [ pnonEmpty fields (\_ more -> pnoMore more rest)
      , pfieldsN 3 fields (\_ more -> pnoMore more rest)
      ]

-- | Shared body of @order_facts.from_node@, given unpacked link parts.
pfromNodePartsWith ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PInteger -> Term s r) ->
  Term s r
pfromNodePartsWith posTag key content k =
  pguard (posTag #== 1) $
    pconstr content $ \cTag cFields ->
      pguard (cTag #== 2) $
        pnonEmpty cFields $ \facts afterFacts ->
          pnoMore afterFacts $
            pconstr facts $ \fTag fFields ->
              pguard (fTag #== 0) $
                pfieldsN 5 fFields $ \case
                  [eventId, inclTimeD, location, structLoveD, refundKeyD] -> \extra ->
                    pnoMore extra $
                      pconstr eventId $ \oTag oFields ->
                        pguard (oTag #== 0) $
                          pfieldsN 2 oFields $ \case
                            [txIdD, outIdxD] -> \oExtra ->
                              pnoMore oExtra $
                                pevaluated (pasByteStr # txIdD) $
                                  pevaluated (pasInt # outIdxD) $
                                    pguard (poutRefToNonce eventId #== key) $
                                      pevaluated (pasInt # inclTimeD) $
                                        plet (pasInt # structLoveD) $ \structLove ->
                                          pevaluated (pasByteStr # refundKeyD) $
                                            pevaluated
                                              ( pconstr location $ \lTag lFields ->
                                                  pnonEmpty lFields $ \lVal lExtra ->
                                                    pnoMore lExtra $
                                                      pcaseInt
                                                        lTag
                                                        [ pcheckPayloadHead lVal (pconstant @PUnit ())
                                                        , pevaluated (pasByteStr # lVal) (pconstant @PUnit ())
                                                        ]
                                              )
                                              (k facts eventId inclTimeD location structLove)
                            _ -> \_ -> perror
                  _ -> \_ -> perror

-- | @order_facts.from_node@: extracts and binds immutable @Facts@ from an Order @Link<Data>@.
pfromNode :: Term s (PData :--> PData)
pfromNode = phoistAcyclic $ plam $ \node ->
  pats [0, 3] (pconstrFields node) $ \case
    [posD, payloadD] ->
      pconstr posD $ \posTag posFields ->
        pguard (posTag #== 1) $
          pnonEmpty posFields $ \keyD more ->
            pnoMore more $
              pfromNodePartsWith posTag (pasByteStr # keyD) payloadD (\facts _ _ _ _ -> facts)
    _ -> perror

-- | @order_facts.referenced@: authenticates an Order reference input and returns its @Facts@.
preferenced :: Term s (PBuiltinList PData :--> PInteger :--> PByteString :--> PData :--> PData)
preferenced = phoistAcyclic $ plam $ \refs nodeRefIdx policy listAddress ->
  pinput (pindexFrom0 nodeRefIdx refs) $ \_ output ->
    pauthenticateLinkWith output policy listAddress $ \_ _ posTag name _ _ payloadD ->
      pfromNodePartsWith posTag name payloadD (\facts _ _ _ _ -> facts)

-- | @order_facts.payload_id@: the @OutputReference@ of a @DepositPayload@ or @WithdrawalPayload@.
ppayloadId :: Term s PData -> Term s PData
ppayloadId payload =
  pconstr payload $ \tag fields ->
    plet (pat 0 (pconstrFields (pat 0 fields))) $ \evId ->
      pcaseInt tag [evId, evId]

{- | Open a payload from unpacked @Facts@ fields (@eventId@, @location@), using a
caller-supplied @eventKey@ (evaluated only on the @External@ branch) and
@refs@ (@tx.reference_inputs@; L2 guarantees disjointness from @tx.inputs@).
-}
popenPayloadParts ::
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PData
popenPayloadParts refs eventId location retentionAddress inlineLimit maxPayloadBytes extRefIdx eventKey =
  pconstr location $ \lTag lFields ->
    pcaseInt
      lTag
      [ plet (pat 0 lFields) $ \payload ->
          pguard (pisNone # extRefIdx) $
            plet (plengthBS # (pserialiseData # payload)) $ \len ->
              pguard
                ( len #<= inlineLimit
                    #&& len #<= maxPayloadBytes
                    #&& poutRefEq # ppayloadId payload # eventId
                )
                payload
      , pconstr extRefIdx $ \eTag eFields ->
          pguard (eTag #== 0) $
            pnonEmpty eFields $ \idxD more ->
              pnoMore more $
                -- L2: no reference input is also a spent input (docs/ledger-invariants.md).
                plet (pauthenticateRetainedRefHashed refs (pasInt # idxD) retentionAddress eventKey (pasByteStr # pat 0 lFields)) $ \evData ->
                  plet (pat 1 (pconstrFields evData)) $ \payload ->
                    pcheckPayloadHead payload $
                      pguard
                        ( plengthBS # (pserialiseData # payload) #<= maxPayloadBytes
                            #&& poutRefEq # ppayloadId payload # eventId
                        )
                        payload
      ]

-- | @order_facts.open_payload@: resolves an inline or externally retained payload.
popenPayload ::
  Term s (PData :--> PBuiltinList PData :--> PData :--> PInteger :--> PInteger :--> PData :--> PData)
popenPayload = phoistAcyclic $ plam $ \facts txFields retentionAddress inlineLimit maxPayloadBytes extRefIdx ->
  pats [0, 2] (pconstrFields facts) $ \case
    [eventId, location] ->
      popenPayloadParts
        (pasList # pat txReferenceInputs txFields)
        eventId
        location
        retentionAddress
        inlineLimit
        maxPayloadBytes
        extRefIdx
        (poutRefToNonce eventId)
    _ -> perror

-- | @order_facts.commitment@: builds a @Commitment@ from authenticated facts, payload, and original assets.
pcommitment :: Term s (PByteString :--> PData :--> PData :--> PData :--> PData :--> PData)
pcommitment = phoistAcyclic $ plam $ \policy kind facts payload originalAssets ->
  pnonEmpty (pconstrFields facts) $ \eventId afterEventId ->
    pconstrOf
      0
      [ pbData # policy
      , kind
      , eventId
      , pat 0 afterEventId
      , pbData # (pblake2b_256 # (pserialiseData # payload))
      , pbData # (pblake2b_256 # (pserialiseData # originalAssets))
      ]

-- | @order_facts.matches_kind@: @DepositPayload@ (0) with @Deposit@ (0), @WithdrawalPayload@ (1) with @Withdrawal@ (1).
pmatchesKind :: Term s PData -> Term s PData -> Term s PBool
pmatchesKind payload kind =
  pconstr payload $ \pTag _ ->
    pconstr kind $ \kTag _ ->
      pTag #== kTag

-- | Equality of two @WithdrawalSignature = Pair<VerificationKey, Signature>@ values (@List [B, B]@).
psameSig :: Term s PData -> Term s PData -> Term s PBool
psameSig a b =
  pnonEmpty (pasList # a) $ \a0 aRest ->
    pnonEmpty (pasList # b) $ \b0 bRest ->
      pasByteStr # a0 #== pasByteStr # b0
        #&& pasByteStr # pat 0 aRest #== pasByteStr # pat 0 bRest

-- | @order_facts.withdrawal_info_matches@: fails on non-withdrawal payloads; ignores operator @validity@.
pwithdrawalInfoMatches :: Term s (PData :--> PData :--> PBool)
pwithdrawalInfoMatches = phoistAcyclic $ plam $ \payload committed ->
  pconstr payload $ \tag fields ->
    pguard (tag #== 1) $
      pnonEmpty (pconstrFields (pat 1 (pconstrFields (pat 0 fields)))) $ \body afterBody ->
        pnonEmpty (pconstrFields committed) $ \cBody afterCBody ->
          body #== cBody #&& psameSig (pat 0 afterBody) (pat 0 afterCBody)

{- | CPS core of @order_facts.capture_payload@ given @refs@ (@tx.reference_inputs@).
L2 guarantees no reference input is also a spent input; the authenticated node's
key is already verified equal to @out_ref_to_nonce(facts.event_id)@ and reused
for external lookup and asset removal without re-hashing @target@.
-}
pcapturePayloadRefsWith ::
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PByteString -> Term s PData -> Term s PData -> Term s PInteger -> Term s r) ->
  Term s r
pcapturePayloadRefsWith refs policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx k =
  pinput (pindexFrom0 nodeRefIdx refs) $ \_ output ->
    pauthenticateLinkWith output policy listAddress $ \_ val posTag key _ _ payloadD ->
      pfromNodePartsWith posTag key payloadD $ \facts eventId inclTimeD location structLove ->
        pguard (poutRefEq # eventId # target) $
          plet (popenPayloadParts refs eventId location retentionAddress inlineLimit maxPayloadBytes extRefIdx key) $ \payload ->
            pguard (pmatchesKind payload kind) $
              k facts payload val key eventId inclTimeD structLove

-- | CPS form of @order_facts.capture_payload@ taking @txFields@.
pcapturePayloadWith ::
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pcapturePayloadWith txFields policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx k =
  pcapturePayloadRefsWith
    (pasList # pat txReferenceInputs txFields)
    policy
    listAddress
    retentionAddress
    kind
    target
    inlineLimit
    maxPayloadBytes
    nodeRefIdx
    extRefIdx
    (\facts payload val _ _ _ _ -> k facts payload val)

-- | @order_facts.capture_payload@ returning the 3-tuple @(Facts, Payload, Value)@ as @Data@.
pcapturePayload ::
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PData
    )
pcapturePayload = phoistAcyclic $ plam $ \txFields policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx ->
  pcapturePayloadWith
    txFields
    policy
    listAddress
    retentionAddress
    kind
    target
    inlineLimit
    maxPayloadBytes
    nodeRefIdx
    extRefIdx
    (\facts payload val -> plistOf [facts, payload, val])

-- | CPS core of @order_facts.capture_open@ given @refs@.
pcaptureOpenRefsWith ::
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pcaptureOpenRefsWith refs policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx k =
  pcapturePayloadRefsWith refs policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx $
    \_ payload val key eventId inclTimeD structLove ->
      plet (porderAssets # val # policy # key # structLove) $ \origAssets ->
        let comm =
              pconstrOf
                0
                [ pbData # policy
                , kind
                , eventId
                , inclTimeD
                , pbData # (pblake2b_256 # (pserialiseData # payload))
                , pbData # (pblake2b_256 # (pserialiseData # origAssets))
                ]
         in k comm payload origAssets

-- | CPS form of @order_facts.capture_open@ taking @txFields@.
pcaptureOpenWith ::
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pcaptureOpenWith txFields policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx =
  pcaptureOpenRefsWith (pasList # pat txReferenceInputs txFields) policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx

-- | @order_facts.capture_open@ returning the 3-tuple @(Commitment, Payload, Value)@ as @Data@.
pcaptureOpen ::
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PData
    )
pcaptureOpen = phoistAcyclic $ plam $ \txFields policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx ->
  pcaptureOpenWith
    txFields
    policy
    listAddress
    retentionAddress
    kind
    target
    inlineLimit
    maxPayloadBytes
    nodeRefIdx
    extRefIdx
    (\comm payload origAssets -> plistOf [comm, payload, origAssets])

-- | @order_facts.capture@ returning the authenticated @Commitment@.
pcapture ::
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PData
    )
pcapture = phoistAcyclic $ plam $ \txFields policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx ->
  pcaptureOpenWith
    txFields
    policy
    listAddress
    retentionAddress
    kind
    target
    inlineLimit
    maxPayloadBytes
    nodeRefIdx
    extRefIdx
    (\comm _ _ -> comm)

-- | @order_facts.capture@ taking @reference_inputs@ directly (for callers that already unpacked @tx@).
pcaptureRefs ::
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PData
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PData
    )
pcaptureRefs = phoistAcyclic $ plam $ \refs policy listAddress retentionAddress kind target inlineLimit maxPayloadBytes nodeRefIdx extRefIdx ->
  pcaptureOpenRefsWith
    refs
    policy
    listAddress
    retentionAddress
    kind
    target
    inlineLimit
    maxPayloadBytes
    nodeRefIdx
    extRefIdx
    (\comm _ _ -> comm)

-- | @order_facts.opens@: checks kind, event id, payload hash, and original assets hash.
popens :: Term s (PData :--> PData :--> PData :--> PBool)
popens = phoistAcyclic $ plam $ \retained payload originalAssets ->
  pats [1, 2, 4, 5] (pconstrFields retained) $ \case
    [kind, eventId, payloadHash, assetsHash] ->
      pmatchesKind payload kind
        #&& poutRefEq # ppayloadId payload # eventId
        #&& pblake2b_256 # (pserialiseData # payload) #== pasByteStr # payloadHash
        #&& pblake2b_256 # (pserialiseData # originalAssets) #== pasByteStr # assetsHash
    _ -> perror

-- | Strictly ascending, non-empty inner asset map with non-zero quantities.
pvalidInnerAssets :: Term s (Entries :--> PBool)
pvalidInnerAssets = phoistAcyclic $ plam $ \assets ->
  pnonEmpty assets $ \first rest ->
    punpair first $ \name0 qty0 ->
      pasInt # qty0 #/= 0
        #&& ( pfix $ \self -> plam $ \prev remaining ->
                pcaseList remaining (pconstant True) $ \entry more ->
                  punpair entry $ \nameD qtyD ->
                    plet (pasByteStr # nameD) $ \name ->
                      prev #< name #&& pasInt # qtyD #/= 0 #&& self # name # more
            )
          # (pasByteStr # name0)
          # rest

-- | Insert a policy entry into a strictly ascending policy list, failing on duplicates.
pinsertPolicy :: Term s (PByteString :--> PBuiltinPair PData PData :--> Entries :--> Entries)
pinsertPolicy = phoistAcyclic $ pfix $ \self -> plam $ \policy entry acc ->
  pcaseList acc (pconsPair # entry # pnilPairs) $ \headEntry rest ->
    punpair headEntry $ \headPolicyD _ ->
      plet (pasByteStr # headPolicyD) $ \headPolicy ->
        pif
          (policy #< headPolicy)
          (pconsPair # entry # acc)
          (pguard (headPolicy #< policy) (pconsPair # headEntry # (self # policy # entry # rest)))

{- | @assets.from_asset_list@ over raw @Data@: rejects non-map data, empty inner
asset maps, non-ascending inner asset names, zero quantities, and duplicate
policies, and sorts outer policies in ascending byte order.
-}
pfromAssetList :: Term s (PData :--> PData)
pfromAssetList = phoistAcyclic $ plam $ \raw ->
  pmapData
    # ( ( pfix $ \self -> plam $ \entries ->
            pcaseList entries pnilPairs $ \entry rest ->
              punpair entry $ \policyD innerD ->
                plet (pasByteStr # policyD) $ \policy ->
                  pguard (pvalidInnerAssets # (pasMap # innerD)) $
                    pinsertPolicy # policy # entry # (self # rest)
        )
          # (pasMap # raw)
      )

-- | @order_facts.reopen@: verifies @opens@ and reconstructs a canonical @Value@.
preopen :: Term s (PData :--> PData :--> PData :--> PData)
preopen = phoistAcyclic $ plam $ \retained payload originalAssets ->
  pguard (popens # retained # payload # originalAssets) (pfromAssetList # originalAssets)

-- Current list evidence (midgard/event_history/proof_evidence) ----------------

{- | @proof_evidence.absence@: bounded short validity range within the capture
horizon, plus authenticated absence of @out_ref_to_nonce(target)@ in the
referenced list node. L2: no reference input is also a spent input.
-}
pabsence ::
  Env ->
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PBool
    )
pabsence env = phoistAcyclic $ plam $ \txFields policy listAddress target headerEnd blockTime histRefIdx ->
  pats [txReferenceInputs, txValidRange] txFields $ \case
    [refsD, validRange] ->
      pclosedBounds env.maxValidityRangeLength validRange $ \lower upper ->
        pguard (pcapturePermitted env # headerEnd # blockTime # lower # upper) $
          -- L2: no reference input is also a spent input (docs/ledger-invariants.md).
          pinput (pindexFrom0 histRefIdx (pasList # refsD)) $ \_ output ->
            pauthenticatedAbsence # output # policy # listAddress # poutRefToNonce target
    _ -> perror

{- | @proof_evidence.presence@: bounded short validity range within the capture
horizon, plus @order_facts.capture@ against the pinned @Parameters@.
-}
ppresence ::
  Env ->
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PInteger
        :--> PData
        :--> PData
    )
ppresence env = phoistAcyclic $ plam $ \txFields policy listAddress kind target headerEnd blockTime params eventRefIdx extRefIdx ->
  pats [txReferenceInputs, txValidRange] txFields $ \case
    [refsD, validRange] ->
      pclosedBounds env.maxValidityRangeLength validRange $ \lower upper ->
        pguard (pcapturePermitted env # headerEnd # blockTime # lower # upper) $
          pfieldsN 3 (pconstrFields params) $ \case
            [retentionAddress, inlineLimitD, maxPayloadBytesD] -> \_ ->
              pcaptureOpenRefsWith
                (pasList # refsD)
                policy
                listAddress
                retentionAddress
                kind
                target
                (pasInt # inlineLimitD)
                (pasInt # maxPayloadBytesD)
                eventRefIdx
                extRefIdx
                (\comm _ _ -> comm)
            _ -> \_ -> perror
    _ -> perror
