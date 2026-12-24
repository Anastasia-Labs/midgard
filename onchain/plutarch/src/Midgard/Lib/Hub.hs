{- | The hub oracle and the correction lock, as the validators read them.

The hub oracle UTxO sits at @Script(hub_oracle)@ and holds Ada and the one
token @MIDGARD_HUB_ORACLE@ of the hub policy; its datum lists the other
scripts of the deployment and is read by position (PORT-STATE, D1). The
correction lock is the token @MIDGARD_CORRECTION_LOCK@ of the same policy.
-}
module Midgard.Lib.Hub (
  -- * The hub oracle
  hubName,
  phubFieldsOf,
  phubFields,
  phubFieldsShared,
  phubStateQueue,

  -- * The correction lock
  lockName,
  phasLock,
  puniqueLockInput,
  pnoLockInput,
  preferencesIdle,
) where

import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, pisOnlyAsset, pnoReferenceScript, poutput, pquantityIn, pscriptHashOf, pscriptUnstaked)
import Midgard.Lib.Data (pat, pcaseList, pconstr, pconstrFields, pguard, pisEmpty, pnonEmpty, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

hubName, lockName :: Term s PByteString
hubName = pconstant "MIDGARD_HUB_ORACLE"
lockName = pconstant "MIDGARD_CORRECTION_LOCK"

-- The hub oracle ----------------------------------------------------------------

{- | @hub.get_datum@ of an input or reference input
(@utils.get_authentic_input_of@): it pays to @Script(hub)@ and holds Ada and
exactly the hub token; its inline datum's fields, read by position (D1).
-}
phubFieldsOf :: Term s PByteString -> Term s PData -> Term s (PBuiltinList PData)
phubFieldsOf hub input =
  pinput input $ \_ output ->
    poutput output $ \address value datum _ ->
      pguard
        ( pscriptHashOf address #== hub
            -- L3: the Ada entry is first.
            #&& pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # hub # hubName # rest)
        )
        $ pconstrFields (pinlineDatum datum)

-- | 'phubFieldsOf' the reference input at the index (never a negative one).
phubFields :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PInteger -> Term s (PBuiltinList PData)
phubFields hub refs index = phubFieldsOf hub (pindexFrom0 index refs)

-- | 'phubFields' as one shared function, for a script that reads the hub at several sites.
phubFieldsShared :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PData)
phubFieldsShared = phoistAcyclic $ plam phubFields

{- | @hub.get_datum(..).state_queue@: the reference input at the index (never a
negative one) sits at @Script(hub)@ and holds, apart from Ada, the one hub
oracle token; field 4 of its datum, read by position (D1).
-}
phubStateQueue :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PInteger -> Term s PByteString
phubStateQueue hub refs index =
  pinput (pindexFrom0 index refs) $ \_ hubOutput ->
    poutput hubOutput $ \address value datum _ ->
      -- L3: the Ada entry is first.
      pguard
        ( pscriptHashOf address #== hub
            #&& pnonEmpty (pasMap # value) (\_ rest -> pisOnlyAsset # hub # hubName # rest)
        )
        (pasByteStr # pat 4 (pconstrFields (pinlineDatum datum)))

-- The correction lock -----------------------------------------------------------

-- | @correction_lock.output_has_token@: the value holds exactly one lock token.
phasLock :: Term s (PByteString :--> PData :--> PBool)
phasLock = phoistAcyclic $ plam $ \hub output ->
  poutput output $ \_ value _ _ -> pquantityIn # hub # lockName # value #== 1

{- | @correction_lock.unique_input@ without its dedicated-output check: the
resolved output of the one input holding exactly one lock token. None, or
more than one, fails.
-}
puniqueLockInput :: Term s (PByteString :--> PBuiltinList PData :--> PData)
puniqueLockInput = phoistAcyclic $ pfix $ \self -> plam $ \hub inputs ->
  pnonEmpty inputs $ \input rest ->
    plet (pinput input (\_ output -> output)) $ \output ->
      pif
        (phasLock # hub # output)
        (pguard (pnoLockInput # hub # rest) output)
        (self # hub # rest)

-- | No input holds exactly one lock token.
pnoLockInput :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoLockInput = phoistAcyclic $ pfix $ \self -> plam $ \hub inputs ->
  pcaseList inputs (pconstant True) $ \input rest ->
    pif (phasLock # hub # pinput input (\_ output -> output)) (pconstant False) (self # hub # rest)

{- | @correction_lock.references_idle@: exactly one reference input holds the
correction-lock token with quantity one, and that input sits at
@Script(lock)@ with no stake credential, holds Ada and that token only, has
no reference script and the inline datum @Idle@ (@Constr 0 []@).
-}
preferencesIdle :: Term s (PByteString :--> PByteString :--> PBuiltinList PData :--> PBool)
preferencesIdle = phoistAcyclic $ plam $ \hub lock refs ->
  ( pfix $ \self -> plam $ \found remaining ->
      pcaseList remaining found $ \ref rest ->
        pinput ref $ \_ out ->
          pnonEmpty (pconstrFields out) $ \address afterAddress ->
            pnonEmpty afterAddress $ \value afterValue ->
              pif
                (pquantityIn # hub # lockName # value #== 1)
                ( pif
                    found
                    (pconstant False)
                    ( pnonEmpty afterValue $ \datum afterDatum ->
                        pscriptUnstaked # lock # address
                          -- L3: the Ada entry is first, so the rest is the value
                          -- without lovelace (docs/ledger-invariants.md).
                          #&& pnonEmpty (pasMap # value) (\_ assets -> pisOnlyAsset # hub # lockName # assets)
                          #&& pnoReferenceScript (pat 0 afterDatum)
                          -- `decode_datum(output) == Idle`: the cast then the
                          -- comparison accept exactly `Constr 0 []`.
                          #&& pconstr (pinlineDatum datum) (\tag lockFields -> tag #== 0 #&& pisEmpty lockFields)
                          #&& self # pconstant True # rest
                    )
                )
                (self # found # rest)
  )
    # pconstant False
    # refs
