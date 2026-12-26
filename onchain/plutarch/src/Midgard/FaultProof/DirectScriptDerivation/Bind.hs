{-# LANGUAGE DuplicateRecordFields #-}

{- | Event-step binding and event pre-state opening for the
@direct_script_derivation@ family (P059):

* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/bind.ak@
  (@select_event_v1@, @event_pre_root_v1@)

Reuses 'psubjectEventStepIndexV1' and 'psubjectSelectedEventPreStateV1' from
"Midgard.FaultProof.Substrate.Proof" and validates @compact_cbor@ via
@decode_tx_compact_view_v1@ without re-hashing the transaction body to @tx_id@.
-}
module Midgard.FaultProof.DirectScriptDerivation.Bind (
  pdecodeTxCompactNetworkIdV1,
  pselectEventV1,
  peventPreRootV1,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.SubjectStep (pboolData)
import Midgard.FaultProof.Substrate.Proof (
  EventPreState (..),
  psubjectEventStepIndexV1,
  psubjectSelectedEventPreStateV1,
 )
import Midgard.Lib.Data (
  (#&&),
  (#/=),
  pat,
  pcaseInt,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Compact (pcanonicalUintEndFrom)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))

hash32Head :: ByteString
hash32Head = "\x58\x20"

pvalidityBoundEnd :: Term s (PByteString :--> PInteger :--> PInteger)
pvalidityBoundEnd = phoistAcyclic $ plam $ \bytes offset ->
  pif (pbyteAt bytes offset #== 32) (offset + 1) (pcanonicalUintEndFrom # bytes # offset)

{- | @decode_tx_compact_view_v1(source_kind_of_anchor(sourceKind), compactCbor)@,
returning only the decoded body @network_id@ (@0@, @1@, or @255@) after running
every structural check of @decode_tx_compact_view_v1@.
-}
pdecodeTxCompactNetworkIdV1 :: Term s (PInteger :--> PByteString :--> PInteger)
pdecodeTxCompactNetworkIdV1 = phoistAcyclic $ plam $ \sourceKind compact ->
  pguard (pbytesAre compact 37 hash32Head) $
    pguard (pbytesAre compact 71 hash32Head) $
      plet (pcanonicalUintEndFrom # compact # 105) $ \afterFee ->
        plet (pvalidityBoundEnd # compact # (pvalidityBoundEnd # compact # afterFee)) $ \hashes ->
          pguard (pbytesAre compact hashes hash32Head) $
            pguard (pbytesAre compact (hashes + 34) hash32Head) $
              pguard (pbytesAre compact (hashes + 68) hash32Head) $
                pguard (pbytesAre compact (hashes + 102) hash32Head) $
                  pguard (pbytesAre compact (hashes + 136) hash32Head) $
                    plet (hashes + 170) $ \networkAt ->
                      plet (pbyteAt compact networkAt) $ \network ->
                        plet
                          ( pif
                              (network #<= 1)
                              (networkAt + 1)
                              (pguard (network #== 24) (pguard (pbyteAt compact (networkAt + 1) #== 255) (networkAt + 2)))
                          )
                          $ \bodyEnd ->
                            pguard
                              ( psliceBS # 0 # 5 # compact
                                  #== pcaseInt
                                    sourceKind
                                    [ pguard (pbyteAt compact (bodyEnd + 34) #<= 1) (pconstant "\x84\x01\x8c\x58\x20")
                                    , pconstant "\x83\x01\x8c\x58\x20"
                                    ]
                              )
                              $ pguard (plengthBS # compact #== bodyEnd + 35 - sourceKind)
                              $ pguard (pbytesAre compact bodyEnd hash32Head)
                              $ pif (network #<= 1) network 255

-- | @bind.select_event_v1(source, event_opening, redeemers)@.
pselectEventV1 ::
  Env ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PData
pselectEventV1 env sourceD eventOpeningD redeemers =
  pfieldsN 3 (pconstrFields sourceD) $ \case
    [subjectD, headerD, compactCborD] -> \_ ->
      plet (psubjectEventStepIndexV1 env headerD subjectD eventOpeningD redeemers) $ \stepIdx ->
        pconstrOf 0 [subjectD, headerD, compactCborD, pI stepIdx]
    _ -> \_ -> perror

-- | @bind.event_pre_root_v1(selected, transition_opening, redeemers)@.
peventPreRootV1 ::
  Env ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PData
peventPreRootV1 env selectedD transitionOpeningD redeemers =
  pfieldsN 4 (pconstrFields selectedD) $ \case
    [subjectD, headerD, compactCborD, stepIdxD] -> \_ ->
      psubjectSelectedEventPreStateV1 env headerD subjectD (pasInt # stepIdxD) transitionOpeningD redeemers $ \pre ->
        plet (pdecodeTxCompactNetworkIdV1 # (pasInt # pat 2 (pconstrFields subjectD)) # (pasByteStr # compactCborD)) $ \network ->
          plet (network #/= 255 #&& network #/= pasInt # pat 19 (pconstrFields headerD)) $ \mismatch ->
            pconstrOf 0 [subjectD, compactCborD, pconstrOf 0 [pboolData mismatch], pB pre.preRoot]
    _ -> \_ -> perror
