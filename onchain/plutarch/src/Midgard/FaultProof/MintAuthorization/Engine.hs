{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Port of @onchain/aiken/lib/midgard/fraud-proofs/mint-authorization/engine.ak@
(@midgard/fraud_proofs/mint_authorization/engine@): shared mint-item policy
reader and total in-step native-script evaluator used by @native_script_invalid@
(P075+P076) and @mint_authorization@ (P077+P078).

Helpers are plain (non-hoisted) lambdas so validators calling them only inside
@Continue@ pay zero thunk allocation on the @Cancel@ arm.
-}
module Midgard.FaultProof.MintAuthorization.Engine (
  -- * Direction constants
  directionScriptAbsent,
  directionScriptUnsatisfied,

  -- * Total native-script evaluator
  PNativeScriptVerdictV1 (..),
  pevaluateNativeScriptV1,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Data (pcaseList, (#&&))
import Midgard.Lib.NativeScript.Scan (
  PNativeFrameResultV1 (..),
  PNativeScriptFrameV1,
  PNativeScriptTokenV1 (..),
  afterNode,
  allNode,
  atLeastNode,
  beforeNode,
  maxNativeScriptDepth,
  maxNativeScriptNodes,
  papplyChildV1,
  pemptyContainerResultV1,
  pframeForTokenV1,
  ptokenAtV1,
  signatureNode,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- Direction constants ---------------------------------------------------------

directionScriptAbsent, directionScriptUnsatisfied :: Integer
directionScriptAbsent = 0
directionScriptUnsatisfied = 1

-- Total native-script evaluator -----------------------------------------------

-- | @NativeScriptVerdictV1@.
data PNativeScriptVerdictV1 (s :: S)
  = PScriptEvaluated (Term s PBool)
  | PScriptMalformed
  | PScriptNodeLimit
  | PScriptDepthLimit
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PNativeScriptVerdictV1 instance PlutusType PNativeScriptVerdictV1

-- | Unboxed in-step frame stack (avoids Plutus @Data@ list boxing).
data PEvalFrameStack (s :: S)
  = PEvNoFrame
  | PEvFrameOn (Term s PNativeScriptFrameV1) (Term s PEvalFrameStack)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PEvalFrameStack instance PlutusType PEvalFrameStack

plistHasBS :: Term s (PBuiltinList PByteString :--> PByteString :--> PBool)
plistHasBS = pfix $ \self -> plam $ \items target ->
  pcaseList items (pconstant False) $ \hd tl ->
    pif (hd #== target) (pconstant True) (self # tl # target)

{- | @evaluate_native_script_v1(payload, signer_hashes, validity_interval_start,
validity_interval_end)@. Total over prover-supplied bytes, driving the frozen
"Midgard.Lib.NativeScript.Scan" primitives with an explicit unboxed frame stack.
-}
pevaluateNativeScriptV1 ::
  forall s.
  Term s (PByteString :--> PBuiltinList PByteString :--> PInteger :--> PInteger :--> PNativeScriptVerdictV1)
pevaluateNativeScriptV1 = plam $ \payload signers valStart valEnd ->
  plet (plengthBS # payload) $ \payLen ->
    pif
      (payLen #== 0)
      (pcon PScriptMalformed)
      ( plet plistHasBS $ \hasSigner ->
          let -- Mutually recursive evalToken/unwind fused through a single pfix
              -- over a Bool flag: False = evalToken, True = unwind.
              loop :: Term s (PBool :--> PInteger :--> PEvalFrameStack :--> PInteger :--> PInteger :--> PBool :--> PNativeScriptVerdictV1)
              loop = pfix $ \self -> plam $ \unwinding cursor stack depth nodes valid ->
                pif
                  unwinding
                  ( pmatch stack $ \case
                      PEvNoFrame ->
                        pif
                          (cursor #== payLen)
                          (pcon (PScriptEvaluated valid))
                          (pcon PScriptMalformed)
                      PEvFrameOn frame rest ->
                        pmatch (papplyChildV1 # frame # valid) $ \case
                          PNothing -> pcon PScriptMalformed
                          PJust res -> pmatch res $ \case
                            PNativeFramePending pending ->
                              self # pconstant False # cursor # pcon (PEvFrameOn pending rest) # depth # nodes # pconstant False
                            PNativeFrameComplete _ completed ->
                              self # pconstant True # cursor # rest # (depth - 1) # nodes # completed
                  )
                  ( pmatch (ptokenAtV1 # payload # cursor # cursor) $ \case
                      PNothing -> pcon PScriptMalformed
                      PJust tok -> pmatch tok $ \(PNativeScriptTokenV1 kind nextOff childCount _ keyHash slot) ->
                        plet (nodes + 1) $ \nextNodes ->
                          pif
                            (pconstant maxNativeScriptNodes #< nextNodes)
                            (pcon PScriptNodeLimit)
                            ( pif
                                (payLen #< nextOff)
                                (pcon PScriptMalformed)
                                ( pif
                                    (pconstant allNode #<= kind #&& kind #<= pconstant atLeastNode #&& 0 #< childCount)
                                    ( plet (depth + 1) $ \nextDepth ->
                                        pif
                                          (pconstant maxNativeScriptDepth #< nextDepth)
                                          (pcon PScriptDepthLimit)
                                          ( pmatch (pframeForTokenV1 # tok # pconstant "") $ \case
                                              PNothing -> pcon PScriptMalformed
                                              PJust frame ->
                                                self # pconstant False # nextOff # pcon (PEvFrameOn frame stack) # nextDepth # nextNodes # pconstant False
                                          )
                                    )
                                    ( pif
                                        (kind #== pconstant signatureNode)
                                        (self # pconstant True # nextOff # stack # depth # nextNodes # (hasSigner # signers # keyHash))
                                        ( pif
                                            (kind #== pconstant afterNode)
                                            (self # pconstant True # nextOff # stack # depth # nextNodes # (0 #<= valStart #&& slot #<= valStart))
                                            ( pif
                                                (kind #== pconstant beforeNode)
                                                (self # pconstant True # nextOff # stack # depth # nextNodes # (0 #<= valEnd #&& valEnd #<= slot))
                                                ( pmatch (pemptyContainerResultV1 # tok) $ \case
                                                    PNothing -> pcon PScriptMalformed
                                                    PJust empValid -> self # pconstant True # nextOff # stack # depth # nextNodes # empValid
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                  )
           in loop # pconstant False # 0 # pcon PEvNoFrame # 0 # 0 # pconstant False
      )
