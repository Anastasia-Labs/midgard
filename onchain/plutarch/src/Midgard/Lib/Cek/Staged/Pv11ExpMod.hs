{- | Single-hop semantic verification for PV11 @expModInteger@ (tag 87) over
compacted @SemanticConstantValue@ operands:

* 'pverifyExpModSuccess': arm 31 (group 5, progress 3) compacted-operand
  success verifier. Supports both:
  1. **1-node O(1) @m == 1@ short-circuit** (@dn = [modNode]@, @sp = [rawMod]@):
     proves @expModInteger(b, e, 1) == 0@ for arbitrarily large compacted @b@
     and @e@ (even @> 10 KB@) without revealing @b@ or @e@ bytes;
  2. **3-node full execution** (@dn = [baseNode, expNode, modNode]@,
     @sp = [rawBase, rawExp, rawMod]@): authenticates all three operands via
     'pcanonicalIntegerLeaf', enforces @0 < m < 2^8191@ (and @b, e@ in
     @[-2^8191, 2^8191 - 1]@ when @m > 1@), evaluates 'pexpModInteger',
     verifies @result@, and enforces the exact PV11 @expModInteger@ budget on
     @bound.post@.
* 'pverifyExpModGcdFailure': arm 36 (group 7, progress 1) non-invertible
  negative-exponent failure verifier (@e < 0 && gcd(b, m) > 1@ with
  @1 < m < 2^8191@ and @b, e@ in @[-2^8191, 2^8191 - 1]@). Prover supplies
  @dn = [baseNode, expNode, modNode]@ and @sp = [rawBase, rawExp, rawMod, rawD]@
  (combined @<= 4,240 B@); the validator checks the 3 'pcanonicalIntegerLeaf'
  commitments, all range bounds, @e < 0@, @1 < d && b mod d == 0 && m mod d == 0@,
  and the exact PV11 @expModInteger@ failure budget on @bound.post@ in O(1)
  (2 @modInteger@ calls, zero multi-hop Euclidean loop).
-}
module Midgard.Lib.Cek.Staged.Pv11ExpMod (
  pexpModBudget,
  pverifyExpModSuccess,
  pverifyExpModGcdFailure,
) where

import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  ppostBoundHalt,
  ppostBoundReturn,
 )
import Midgard.Lib.Cek.Budget (psaturated)
import Midgard.Lib.Cek.Builtin.Scalar (
  pcanonicalIntegerLeaf,
  poutsideSignedBound,
  ppowerOf256,
 )
import Midgard.Lib.Cek.Constant (integerType, pdecodeConstantPayload)
import Midgard.Lib.CekData (
  pboundedBlobRoot,
  pintegerMemory,
  psameSummary,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.ScriptDecode.Exec (pI)
import Midgard.Lib.ScriptDecode.Summary (phashBlobChunk, pintegerNode)
import Plutarch.Builtin.Integer (pexpModInteger)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Shared helpers ---------------------------------------------------------------

-- | Exact PV11 budget for @expModInteger@ (tag 87) from @(baseMem, expMem, modMem)@.
pexpModBudget :: Term s (PInteger :--> PInteger :--> PInteger :--> (PInteger :--> PInteger :--> r) :--> r)
pexpModBudget = phoistAcyclic $ plam $ \x y z k ->
  plet (607153 + 231697 * y * z + 53144 * y * z * z) $ \cost ->
    k # (psaturated # pif (z #< x) (cost + pdiv # cost # 2) cost) # (psaturated # z)

-- | Extract @(DataSummaryV1, integerMemory)@ from an @IntegerConstant@
-- (@ConstantValue@ tag 0 or @SemanticConstantValue@ tag 1).
pwithIntArg :: Term s (PData :--> (PData :--> PInteger :--> r) :--> r)
pwithIntArg = phoistAcyclic $ plam $ \val k ->
  pconstr val $ \ctor fs ->
    pcaseInt
      ctor
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [tcD, pcD] ->
              pguard (pasByteStr # tcD #== pconstant integerType) $
                plet (pasByteStr # pcD) $ \raw ->
                  plet (pasInt # (pdecodeConstantPayload # raw)) $ \n ->
                    plet (pintegerMemory # n) $ \mem ->
                      k # (pintegerNode # (pboundedBlobRoot # raw) # (plengthBS # raw) # (4 + mem)) # mem
            _ -> perror
      , pfieldsN 3 fs $ \case
          [tcD, summary, memD] -> \more ->
            pnoMore more $
              pats [0, 1, 2] (pconstrFields summary) $ \case
                [rD, clD, smD] ->
                  plet (pasInt # smD) $ \sumMem ->
                    plet (pasInt # memD) $ \mem ->
                      pguard
                        ( pasByteStr # tcD #== pconstant integerType
                            #&& plengthBS # (pasByteStr # rD) #== 32
                            #&& 0 #< pasInt # clD
                            #&& 5 #<= sumMem
                            #&& mem #== sumMem - 4
                        )
                        (k # summary # mem)
                _ -> perror
          _ -> \_ -> perror
      ]

-- | Unpack 3 @IntegerConstant@ arguments into @(bSum, bMem, eSum, eMem, mSum, mMem)@.
withThreeIntArgs ::
  Term s (PBuiltinList PData) ->
  ( Term s PData ->
    Term s PInteger ->
    Term s PData ->
    Term s PInteger ->
    Term s PData ->
    Term s PInteger ->
    Term s r
  ) ->
  Term s r
withThreeIntArgs args k =
  pfieldsN 3 args $ \case
    [baseV, expV, modV] -> \aMore ->
      pnoMore aMore $
        pwithIntArg # baseV # plam
          ( \bSum bMem ->
              pwithIntArg # expV # plam
                ( \eSum eMem ->
                    pwithIntArg # modV # plam
                      (\mSum mMem -> k bSum bMem eSum eMem mSum mMem)
                )
          )
    _ -> \_ -> perror

-- | Unpack scalar material with constructor tag @expectedTag@ requiring empty
-- @list_nodes@ and @pair_nodes@.
withScalarMaterial ::
  Integer ->
  Term s PData ->
  (Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
withScalarMaterial expectedTag mat k =
  pconstr mat $ \mTag mFs ->
    pguard (mTag #== pconstant expectedTag) $
      pfieldsN 4 mFs $ \case
        [dnD, lnD, pnD, spD] -> \mMore ->
          pnoMore mMore $
            pnoMore (pasList # lnD) $
              pnoMore (pasList # pnD) $
                k (pasList # dnD) (pasList # spD)
        _ -> \_ -> perror

-- | Check @resVal@ matches @IntegerConstant(expected)@ where @0 <= expected < 2^8191@
-- (so @serialiseData (I expected)@ is always a single blob chunk @<= 4,095 B@).
presultIsBoundedInt :: Term s (PData :--> PInteger :--> PBool)
presultIsBoundedInt = phoistAcyclic $ plam $ \resVal expected ->
  pconstr resVal $ \ctor fs ->
    pcaseInt
      ctor
      [ plet (pat 0 fs) $ \w ->
          pats [0, 1] (pconstrFields w) $ \case
            [tcD, pcD] ->
              pasByteStr # tcD #== pconstant integerType
                #&& pasInt # (pdecodeConstantPayload # (pasByteStr # pcD)) #== expected
            _ -> perror
      , pfieldsN 3 fs $ \case
          [tcD, summary, memD] -> \more ->
            pnoMore more $
              plet (pserialiseData # pI expected) $ \enc ->
                plet (pintegerMemory # expected) $ \m ->
                  pasByteStr # tcD #== pconstant integerType
                    #&& pasInt # memD #== m
                    #&& psameSummary # summary # (pintegerNode # (phashBlobChunk # enc) # (plengthBS # enc) # (4 + m))
          _ -> \_ -> perror
      ]

-- Arm 31 success & Arm 36 gcd-failure verifiers --------------------------------

-- | Verify compacted-operand @expModInteger@ (tag 87, arm 31, group 5, progress 3).
pverifyExpModSuccess :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyExpModSuccess = phoistAcyclic $ plam $ \bound facts witness ->
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 31) $
      pfieldsN 4 wFs $ \case
        [tagD, _, _, mat] -> \wMore ->
          pnoMore wMore $
            pguard (pasInt # tagD #== 87) $
              pconstr facts $ \fTag fFs ->
                pguard (fTag #== 0) $
                  pfieldsN 3 fFs $ \case
                    [roots, argsD, resVal] -> \fMore ->
                      pnoMore fMore $
                        withThreeIntArgs (pasList # argsD) $ \bSum bMem eSum eMem mSum mMem ->
                          withScalarMaterial 0 mat $ \dn sp ->
                            plet
                              ( plam $ \expectedRes ->
                                  presultIsBoundedInt # resVal # expectedRes
                                    #&& pexpModBudget
                                      # bMem
                                      # eMem
                                      # mMem
                                      # plam (\bCpu bMem' -> ppostBoundReturn # bound # (pasByteStr # pat 2 (pconstrFields roots)) # bCpu # bMem')
                              )
                              $ \finish ->
                                pnonEmpty dn $ \n0 rdn1 ->
                                  pcaseList
                                    rdn1
                                    -- 1-node O(1) m == 1 short-circuit (arbitrary-size b, e)
                                    ( pnonEmpty sp $ \rawModD rsp ->
                                        pnoMore rsp $
                                          plet (pcanonicalIntegerLeaf # mSum # n0 # (pasByteStr # rawModD)) $ \m ->
                                            pguard (m #== 1) (finish # 0)
                                    )
                                    -- 3-node full execution for 1 <= m < 2^8191
                                    ( \n1 rdn2 ->
                                        pnonEmpty rdn2 $ \n2 rdn3 ->
                                          pnoMore rdn3 $
                                            pfieldsN 3 sp $ \case
                                              [rawBaseD, rawExpD, rawModD] -> \rsp ->
                                                pnoMore rsp $
                                                  plet (pcanonicalIntegerLeaf # bSum # n0 # (pasByteStr # rawBaseD)) $ \b ->
                                                    plet (pcanonicalIntegerLeaf # eSum # n1 # (pasByteStr # rawExpD)) $ \e ->
                                                      plet (pcanonicalIntegerLeaf # mSum # n2 # (pasByteStr # rawModD)) $ \m ->
                                                        plet (ppowerOf256 # 1024) $ \bound1024 ->
                                                          pguard (0 #< m #&& pinvert (poutsideSignedBound # m # bound1024)) $
                                                            pif
                                                              (m #== 1)
                                                              (finish # 0)
                                                              ( pguard
                                                                  ( pinvert (poutsideSignedBound # b # bound1024)
                                                                      #&& pinvert (poutsideSignedBound # e # bound1024)
                                                                  )
                                                                  (finish # (pexpModInteger # b # e # m))
                                                              )
                                              _ -> \_ -> perror
                                    )
                    _ -> \_ -> perror
        _ -> \_ -> perror

-- | Verify 1-hop @expModInteger@ negative-exponent @gcd(b, m) > 1@ failure
-- (tag 87, arm 36, group 7, progress 1, @mat = Constr 1 [dn, [], [], sp]@
-- matching @cek_core_semantic_failure_roots@ slot 7).
pverifyExpModGcdFailure :: Term s (PData :--> PData :--> PBool)
pverifyExpModGcdFailure = phoistAcyclic $ plam $ \bound witness ->
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 36) $
      pfieldsN 3 wFs $ \case
        [tagD, argsD, mat] -> \wMore ->
          pnoMore wMore $
            pguard (pasInt # tagD #== 87) $
              withThreeIntArgs (pasList # argsD) $ \bSum bMem eSum eMem mSum mMem ->
                withScalarMaterial 1 mat $ \dn sp ->
                  pfieldsN 3 dn $ \case
                    [baseNode, expNode, modNode] -> \rdn ->
                      pnoMore rdn $
                        pfieldsN 4 sp $ \case
                          [rawBaseD, rawExpD, rawModD, rawDivD] -> \rsp ->
                            pnoMore rsp $
                              plet (pcanonicalIntegerLeaf # bSum # baseNode # (pasByteStr # rawBaseD)) $ \b ->
                                plet (pcanonicalIntegerLeaf # eSum # expNode # (pasByteStr # rawExpD)) $ \e ->
                                  plet (pcanonicalIntegerLeaf # mSum # modNode # (pasByteStr # rawModD)) $ \m ->
                                    plet (pasInt # (pdecodeConstantPayload # (pasByteStr # rawDivD))) $ \d ->
                                      plet (ppowerOf256 # 1024) $ \bound1024 ->
                                        pguard
                                          ( 1 #< m
                                              #&& pinvert (poutsideSignedBound # m # bound1024)
                                              #&& pinvert (poutsideSignedBound # b # bound1024)
                                              #&& pinvert (poutsideSignedBound # e # bound1024)
                                              #&& e #< 0
                                              #&& 1 #< d
                                              #&& pmod # b # d #== 0
                                              #&& pmod # m # d #== 0
                                          )
                                          $ pexpModBudget
                                            # bMem
                                            # eMem
                                            # mMem
                                            # plam (\bCpu bMem' -> ppostBoundHalt # bound # bCpu # bMem')
                          _ -> \_ -> perror
                    _ -> \_ -> perror
        _ -> \_ -> perror
