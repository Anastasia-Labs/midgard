{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Split ledger-output-proof span-attach step of
@onchain/aiken/lib/midgard/ledger-output-proof-span.ak@ (100%, K128):

* 'pdemandedSpan': @ledger_output_proof_span.demanded_span(control)@.
* 'pattach': @ledger_output_proof_span.attach(control, witness)@.

Checks window coverage directly via 'Raw.pspanWindow' without allocating an
intermediate @Option<LedgerOutputSpanWindowV1>@ wrapper.
-}
module Midgard.Lib.LedgerOutput.Proof.Span (
  pdemandedSpan,
  pattach,
) where

import Midgard.Lib.Blake2bTrace qualified as Blake2b
import Midgard.Lib.Cbor.BoundedItem (pchunkCount)
import Midgard.Lib.Data (
  pat,
  pconstr,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.LedgerOutput.Proof.Control (
  pattachWindowLength,
  pauthenticatedOutputSpanForOutput,
  preferenceScriptChunkSpan,
  pscriptHashContentSpan,
  stageDatumTraversal,
  stageReferenceScriptCommitment,
  stageScriptHash,
 )
import Midgard.Lib.LedgerOutput.Proof.Datum qualified as Datum
import Midgard.Lib.LedgerOutput.Proof.Raw (
  PFrame,
  pbytes,
  pinteger,
  pitem,
  preplace,
  pspanWindow,
  pspanWindowData,
  spanWindowIndex,
 )
import Midgard.Lib.LedgerOutput.Proof.Stages (PStepResult (..), pfactsEmpty)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

scanRefScriptItemOffsetIndex, scanRefScriptOffsetIndex :: Integer
scanRefScriptItemOffsetIndex = 20
scanRefScriptOffsetIndex = 21

pscanInteger :: Term s PFrame -> Integer -> Term s PInteger
pscanInteger frame idx = pasInt # pat idx (pasList # (pitem # frame # 5))

-- | @ledger_output_proof_span.demanded_span(control)@.
pdemandedSpan :: Term s (PFrame :--> PMaybe (PPair PInteger PInteger))
pdemandedSpan = phoistAcyclic $ plam $ \frame ->
  plet (pinteger # frame # 1) $ \stage ->
    pif
      (stage #== pconstant stageDatumTraversal)
      ( pmatch (Datum.pnextSourceSpan # frame) $ \case
          PNothing -> pcon PNothing
          PJust sp ->
            pmatch sp $ \(PPair _ len) ->
              pif (0 #< len) (pcon (PJust sp)) (pcon PNothing)
      )
      ( pif
          (stage #== pconstant stageReferenceScriptCommitment)
          ( plet (pscanInteger frame scanRefScriptItemOffsetIndex) $ \itemOff ->
              plet (pinteger # frame # 3 - itemOff) $ \itemLen ->
                plet (pinteger # frame # 8) $ \chunkIdx ->
                  pif
                    (chunkIdx #== pchunkCount # itemLen)
                    (pcon PNothing)
                    (pcon (PJust (preferenceScriptChunkSpan # itemOff # itemLen # chunkIdx)))
          )
          ( pguard (stage #== pconstant stageScriptHash) $
              pconstr (pitem # frame # 10) $ \hTag hFs ->
                pguard (hTag #== 0) $
                  pnonEmpty hFs $ \hashData hMore ->
                    pnoMore hMore $
                      pfieldsN 4 (pasList # hashData) $ \case
                        [_, hStageD, curD, totLenD] -> \_ ->
                          pif
                            (pasInt # hStageD #== pconstant Blake2b.stageReady)
                            ( plet (pscriptHashContentSpan # pscanInteger frame scanRefScriptOffsetIndex # (pasInt # curD) # (pasInt # totLenD)) $ \sp ->
                                pmatch sp $ \(PPair _ len) ->
                                  pif (0 #< len) (pcon (PJust sp)) (pcon PNothing)
                            )
                            (pcon PNothing)
                        _ -> \_ -> perror
          )
      )

-- | @ledger_output_proof_span.attach(control, witness)@.
pattach :: Term s (PFrame :--> PData :--> PMaybe PStepResult)
pattach = phoistAcyclic $ plam $ \frame witness ->
  pguard (pfactsEmpty # frame) $
    pconstr witness $ \wTag wFs ->
      pguard (wTag #== 5) $
        pfieldsN 2 wFs $ \case
          [chunkProofD, nextChunkProofD] -> \wMore ->
            pnoMore wMore $
              pmatch (pdemandedSpan # frame) $ \case
                PNothing -> pcon PNothing
                PJust sp ->
                  pmatch sp $ \(PPair start len) ->
                    plet
                      ( pspanWindow frame (pconstant False) $ \ws wl _ ->
                          0 #< len #&& ws #<= start #&& start + len #<= ws + wl
                      )
                      $ \alreadyCovered ->
                        pif
                          alreadyCovered
                          (pcon PNothing)
                          ( plet (pinteger # frame # 3) $ \totalLen ->
                              plet (pattachWindowLength # totalLen # start) $ \winLen ->
                                pmatch
                                  ( pauthenticatedOutputSpanForOutput
                                      # (pinteger # frame # 2)
                                      # totalLen
                                      # (pbytes # frame # 4)
                                      # start
                                      # winLen
                                      # pconstrOf 1 [chunkProofD, nextChunkProofD]
                                  )
                                  $ \case
                                    PNothing -> pcon PNothing
                                    PJust bs ->
                                      pcon . PJust . pcon . PAdvanced $
                                        preplace
                                          # frame
                                          # pconstant spanWindowIndex
                                          # (pspanWindowData # start # winLen # (pblake2b_256 # bs))
                          )
          _ -> \_ -> perror
