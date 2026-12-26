{- | Staged product & division column loop of
@onchain/aiken/lib/midgard/cek-staged-product-v1.ak@ (K159 — part of the final
4 CEK staged modules completing 100% of all @cek-*@ kernels):

* 'padvanceProduct': @cek_staged_product_v1.advance_product_v1@ for
  @multiplyInteger@ (2), @divideInteger@ (3), @quotientInteger@ (4),
  @remainderInteger@ (5), and @modInteger@ (6), taking
  @PMaybe (PPair PInteger PData)@ and returning @PMaybe PData@ so it plugs
  directly into 'Midgard.Lib.Cek.SemanticChain.pcontinueLoop' without
  intermediate @Option@/@Pair@ Data boxing.

Key optimisations over Aiken:

* Hoisted Plutarch-level CPS helpers ('pintegerLimbs', 'pclaimedWith') and
  @plet@-bound local lambdas eliminate AST continuation duplication.
* Uses PV11 @pdropList@ (O(1) builtin) for column slicing instead of Aiken's
  O(n) recursive @list.drop@.
* Computes @base = 2^4096@ via @byteStringToInteger(True, consByte(1, replicateByte(512, 0)))@
  instead of 9 multiplications or embedding a 513-byte literal.
* On the first hop of a staged claimed result, 'pbindOperandWith' supplies both
  the bound hash/length and the chunk pieces in a single pass instead of walking
  @runs@ twice.
* Computes the claimed result's top-limb index once outside the column loop and
  only constructs the @2^(8 * topBytes)@ power-of-256 test value when
  @negative && length % 8 == 0@.
* Unboxed column state @(carry, borrow, order, increment)@ across columns
  within a hop, only boxing @ProductStateV1@ on hop exit.
-}
module Midgard.Lib.Cek.Staged.Product (
  padvanceProduct,
) where

import Midgard.Lib.Cek.SemanticChain (pdecodeBuiltinSuccess)
import Midgard.Lib.Cek.Staged.Arm (
  integerTypeCbor,
  pbindIntegerWith,
  psameSummary,
  pwithSemanticConstant,
  pwithStagedMaterial,
 )
import Midgard.Lib.Cek.Staged.Blob (
  pbindOperandWith,
  pcollectRuns,
  pconcatBalancedBS,
  pflatRoot,
  poperandChunks,
 )
import Midgard.Lib.Cek.Staged.Integer (
  limbBytes,
  pfullHeadsHold,
  pintegerLeafFromCbor,
  pparseIntegerCborBulk,
  ppayloads,
  ptoLimbs,
 )
import Midgard.Lib.Context (pindexFrom0)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropList,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- Low-level helpers ------------------------------------------------------------

pbytesToInteger :: Term s (PBool :--> PByteString :--> PInteger)
pbytesToInteger = punsafeBuiltin PLC.ByteStringToInteger

preplicateByte :: Term s PInteger -> Term s PInteger -> Term s PByteString
preplicateByte count byte = punsafeBuiltin PLC.ReplicateByte # count # byte

pbyteAt :: Term s PByteString -> Term s PInteger -> Term s PInteger
pbyteAt bs idx = punsafeBuiltin PLC.IndexByteString # bs # idx

pminI, pmaxI :: Term s PInteger -> Term s PInteger -> Term s PInteger
pminI l r = pif (l #< r) l r
pmaxI l r = pif (r #< l) l r

plistLen :: Term s (PBuiltinList PInteger :--> PInteger)
plistLen = phoistAcyclic $ plam $ \xs ->
  (pfix $ \self -> plam $ \ys acc -> pcaseList ys acc (\_ rest -> self # rest # (acc + 1))) # xs # 0

plistReverse :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger)
plistReverse = phoistAcyclic $ plam $ \xs ->
  (pfix $ \self -> plam $ \ys acc -> pcaseList ys acc (\h rest -> self # rest # (pconsBuiltin # h # acc))) # xs # pcon PNil

-- | @window_v1(pieces, from, size)@.
pwindow :: Term s (PBuiltinList PByteString :--> PInteger :--> PInteger :--> PByteString)
pwindow = phoistAcyclic $ pfix $ \self -> plam $ \pieces from sz ->
  pnonEmpty pieces $ \piece rest ->
    plet (plengthBS # piece) $ \len ->
      pif
        (len #<= from)
        (self # rest # (from - len) # sz)
        ( pif
            (from + sz #<= len)
            (psliceBS # from # sz # piece)
            (psliceBS # from # (len - from) # piece <> (self # rest # 0 # (sz - len + from)))
        )

-- | @source_pieces_v1(runs, operands, source)@.
psourcePieces ::
  Term s (PBuiltinList (PBuiltinList PByteString) :--> PBuiltinList PData :--> PData :--> PBuiltinList PByteString)
psourcePieces = phoistAcyclic $ plam $ \runs operands src ->
  pconstr src $ \ctor fs ->
    pcaseInt
      ctor
      [ pfieldsN 1 fs $ \case
          [bsD] -> \more -> pnoMore more (pconsBuiltin # (pasByteStr # bsD) # pcon PNil)
          _ -> \_ -> perror
      , pfieldsN 1 fs $ \case
          [opD] -> \more -> pnoMore more (poperandChunks # runs # (pasList # pindexFrom0 (pasInt # opD) operands))
          _ -> \_ -> perror
      ]

-- | @plus_one_v1(base, limbs)@.
pplusOne :: Term s (PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger)
pplusOne = phoistAcyclic $ plam $ \base ->
  pfix $ \self -> plam $ \limbs ->
    pcaseList
      limbs
      (pconsBuiltin # 1 # pcon PNil)
      ( \limb rest ->
          plet (limb + 1) $ \next ->
            pif
              (next #== base)
              (pconsBuiltin # 0 # (self # rest))
              (pconsBuiltin # next # rest)
      )

-- | Hoisted @integer_v1@: passes unboxed @(negative, magnitude_limbs)@ to @k@.
pintegerLimbs ::
  Term
    s
    ( PInteger
        :--> PBuiltinList (PBuiltinList PByteString)
        :--> PBuiltinList PData
        :--> PMaybe PData
        :--> PData
        :--> PBool
        :--> PBool
        :--> (PBool :--> PBuiltinList PInteger :--> r)
        :--> r
    )
pintegerLimbs = phoistAcyclic $ plam $ \base runs operands mVal src first bounded k ->
  plet
    ( plam $ \canon ->
        pmatch canon $ \case
          PPair neg arg ->
            plet (ptoLimbs # arg) $ \limbs ->
              k # neg # pif neg (pplusOne # base # limbs) limbs
    )
    $ \withCanon ->
      plet (pdelay (withCanon # (pparseIntegerCborBulk # (pconcatBalancedBS # (psourcePieces # runs # operands # src))))) $ \readAgain ->
        pmatch mVal $ \case
          PNothing -> pforce readAgain
          PJust val ->
            pif
              first
              ( pbindIntegerWith # runs # operands # val # src # bounded # plam
                  ( \_ mCanon ->
                      pmatch mCanon $ \case
                        PNothing -> perror
                        PJust canon -> withCanon # canon
                  )
              )
              (pforce readAgain)

-- Claimed result unpacking & window reading ------------------------------------

-- | Hoisted @claimed_v1(runs, operands, result, source, first)@ in CPS form.
pclaimedWith ::
  Term
    s
    ( PBuiltinList (PBuiltinList PByteString)
        :--> PBuiltinList PData
        :--> PData
        :--> PData
        :--> PBool
        :--> (PBool :--> PInteger :--> PBuiltinList PByteString :--> PInteger :--> PInteger :--> PInteger :--> r)
        :--> r
    )
pclaimedWith = phoistAcyclic $ plam $ \runs operands res src first k ->
  pwithSemanticConstant # res # plam
    ( \typeCbor payload mem ->
        plet
          ( plam $ \pieces ->
              plet (pasInt # pat 1 (pconstrFields payload)) $ \sz ->
                pif
                  (sz #< 71)
                  ( pmatch (pparseIntegerCborBulk # (pconcatBalancedBS # pieces)) $ \case
                      PPair neg arg ->
                        k # neg # (plengthBS # arg) # (pconsBuiltin # arg # pcon PNil) # (-1) # 0 # mem
                  )
                  ( plet (pwindow # pieces # 0 # 2) $ \opening ->
                      plet (sz - 3) $ \between ->
                        plet (pquot # (between - 2) # 66) $ \full ->
                          plet (2 + 66 * full) $ \lastAt ->
                            plet (between - 66 * full) $ \lastSeg ->
                              plet (pwindow # pieces # lastAt # 2) $ \hd ->
                                plet
                                  ( plam $ \tailLen tailAt ->
                                      pguard
                                        ( pwindow # pieces # (sz - 1) # 1 #== pconstant "\xff"
                                            #&& 0 #< pbyteAt (pwindow # pieces # 4 # 1) 0
                                        )
                                        $ plet
                                          ( pif
                                              (opening #== pconstant "\xc3\x5f")
                                              (pconstant True)
                                              (pguard (opening #== pconstant "\xc2\x5f") (pconstant False))
                                          )
                                          $ \neg ->
                                            k # neg # (64 * full + tailLen) # pieces # full # tailAt # mem
                                  )
                                  $ \finish ->
                                    pif
                                      (lastSeg #<= 24)
                                      (pguard (pbyteAt hd 0 #== 0x3f + lastSeg) (finish # (lastSeg - 1) # (lastAt + 1)))
                                      ( pguard
                                          ( pbyteAt hd 0 #== 0x58
                                              #&& pbyteAt hd 1 #== lastSeg - 2
                                              #&& 26 #<= lastSeg
                                              #&& lastSeg #<= 66
                                          )
                                          (finish # (lastSeg - 2) # (lastAt + 2))
                                      )
                  )
          )
          $ \withPieces ->
            pif
              first
              ( pguard (typeCbor #== pconstant integerTypeCbor) $
                  pconstr src $ \ctor fs ->
                    pcaseInt
                      ctor
                      [ -- InlineOperand: check leaf and reuse [bytes]
                        pfieldsN 1 fs $ \case
                          [bsD] -> \more ->
                            pnoMore more $
                              plet (pasByteStr # bsD) $ \bs ->
                                pguard (psameSummary # payload # (pintegerLeafFromCbor # (pflatRoot # bs) # (plengthBS # bs) # mem)) $
                                  withPieces # (pconsBuiltin # bs # pcon PNil)
                          _ -> \_ -> perror
                      , -- StagedOperand: bind operand once and reuse chunks directly!
                        pfieldsN 1 fs $ \case
                          [opD] -> \more ->
                            pnoMore more $
                              pbindOperandWith runs (pasList # pindexFrom0 (pasInt # opD) operands) $ \root len chunks ->
                                pguard (psameSummary # payload # (pintegerLeafFromCbor # root # len # mem)) $
                                  withPieces # chunks
                          _ -> \_ -> perror
                      ]
              )
              (withPieces # (psourcePieces # runs # operands # src))
    )

-- | @argument_bytes_v1(claimed, from, to)@.
pargumentBytes ::
  Term s (PBuiltinList PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pargumentBytes = phoistAcyclic $ plam $ \pieces full tailAt from to ->
  pif
    (full #< 0)
    ( pnonEmpty pieces $ \arg more ->
        pnoMore more (psliceBS # from # (to - from) # arg)
    )
    ( plet (64 * full) $ \split ->
        plet
          ( pif
              (from #< split)
              ( plet (pquot # from # 64) $ \firstSeg ->
                  plet (pminI to split) $ \upto ->
                    plet (pquot # (upto + 63) # 64 - firstSeg) $ \segs ->
                      plet (pwindow # pieces # (66 * firstSeg) # (66 * segs + 2)) $ \cbor ->
                        pguard (pfullHeadsHold # cbor # segs) $
                          psliceBS # (from - 64 * firstSeg) # (upto - from) # (pconcatBalancedBS # (ppayloads # cbor # 0 # segs # pcon PNil))
              )
              (pconstant "")
          )
          $ \front ->
            pif
              (split #< to)
              ( plet (pmaxI from split) $ \start ->
                  front <> (pwindow # pieces # (tailAt + start - split) # (to - start))
              )
              front
    )

-- | @claimed_limbs_v1(claimed, first, end)@.
pclaimedLimbs ::
  Term s (PBuiltinList PByteString :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PInteger :--> PBuiltinList PInteger)
pclaimedLimbs = phoistAcyclic $ plam $ \pieces len full tailAt firstCol endCol ->
  plet (len - pconstant limbBytes * firstCol) $ \to ->
    pif
      (to #<= 0)
      (pcon PNil)
      (ptoLimbs # (pargumentBytes # pieces # full # tailAt # pmaxI 0 (len - pconstant limbBytes * endCol) # to))

-- Column arithmetic ------------------------------------------------------------

pdot :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger :--> PInteger :--> PInteger :--> PInteger)
pdot = phoistAcyclic $ pfix $ \self -> plam $ \x yRev count total ->
  pif
    (count #== 0)
    total
    ( pnonEmpty x $ \l xRest ->
        pnonEmpty yRev $ \r yRest ->
          self # xRest # yRest # (count - 1) # (total + l * r)
    )

-- | @column_v1(hop, k)@ using O(1) @pdropList@.
pcolumn ::
  Term s (PBuiltinList PInteger :--> PInteger :--> PBuiltinList PInteger :--> PInteger :--> PInteger :--> PInteger)
pcolumn = phoistAcyclic $ plam $ \x xCount yRev yCount k ->
  plet (pmaxI 0 (k - yCount + 1)) $ \low ->
    plet (pminI k (xCount - 1)) $ \high ->
      pif
        (high #< low)
        0
        (pdot # (pdropList # low # x) # (pdropList # (yCount - 1 - k + low) # yRev) # (high - low + 1) # 0)

-- | Hoisted head/tail split for limb lists: @(0, [])@ on empty.
psplitLimb :: Term s (PBuiltinList PInteger :--> (PInteger :--> PBuiltinList PInteger :--> r) :--> r)
psplitLimb = phoistAcyclic $ plam $ \xs k -> pcaseList xs (k # 0 # pcon PNil) (\h t -> k # h # t)

-- | @words_v1@ evaluated only at the top limb, computing @all_ones@ lazily.
pwordsMatch :: Term s (PInteger :--> PBool :--> PInteger :--> PInteger :--> PInteger :--> PBool)
pwordsMatch = phoistAcyclic $ plam $ \len neg words spelled top ->
  words
    #== pif
      ( neg
          #&& prem # len # 8 #== 0
          #&& spelled #== (pbytesToInteger # pconstant True # (pconsByte # 1 # preplicateByte (len - pconstant limbBytes * top) 0))
      )
      (pquot # len # 8 + 1)
      (pif (len #== 0) 1 (pquot # (len + 7) # 8))

-- | @columns_v1@ over columns @[cursor, end)@ with unboxed state.
pcolumnsLoop ::
  Term
    s
    ( PInteger
        :--> PInteger
        :--> PBuiltinList PInteger
        :--> PInteger
        :--> PBuiltinList PInteger
        :--> PInteger
        :--> PBool
        :--> PBool
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PBool
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PBuiltinList PInteger
        :--> PBuiltinList PInteger
        :--> PBuiltinList PInteger
        :--> (PInteger :--> PInteger :--> PInteger :--> PInteger :--> r)
        :--> r
    )
pcolumnsLoop = phoistAcyclic $ plam $ \base tag x xCount yRev yCount hasClaimed claimNeg claimLen claimWords claimTop reversed end ->
  pfix $ \self -> plam $ \k carry borrow order inc dividend divisor claimed kont ->
    pif
      (k #== end)
      (kont # carry # borrow # order # inc)
      ( plet (pcolumn # x # xCount # yRev # yCount # k + carry) $ \val ->
          plet
            ( plam $ \newCarry low ->
                psplitLimb # dividend # plam
                  ( \a divRest ->
                      psplitLimb # divisor # plam
                        ( \b dvrRest ->
                            plet
                              ( plam $ \limb newBorrow newOrder ->
                                  psplitLimb # claimed # plam
                                    ( \cLimb cRest ->
                                        pif
                                          hasClaimed
                                          ( plet (cLimb + inc) $ \spelled ->
                                              plet (pif (spelled #== base) 1 0) $ \newInc ->
                                                pguard
                                                  ( limb #== pif (spelled #== base) 0 spelled
                                                      #&& (k #/= claimTop #|| pwordsMatch # claimLen # claimNeg # claimWords # spelled # claimTop)
                                                  )
                                                  (self # (k + 1) # newCarry # newBorrow # newOrder # newInc # divRest # dvrRest # cRest # kont)
                                          )
                                          (self # (k + 1) # newCarry # newBorrow # newOrder # 0 # divRest # dvrRest # cRest # kont)
                                    )
                              )
                              $ \withLimb ->
                                pif
                                  (tag #== 2)
                                  (withLimb # low # 0 # 0)
                                  ( plet (pif reversed (low - a - borrow) (a - low - borrow)) $ \diff ->
                                      plet (pif (diff #< 0) 1 0) $ \newBorrow ->
                                        plet (pif (diff #< 0) (diff + base) diff) $ \remLimb ->
                                          withLimb
                                            # remLimb
                                            # newBorrow
                                            # pif (b #< remLimb) 1 (pif (remLimb #< b) (-1) order)
                                  )
                        )
                  )
            )
            $ \withLow ->
              pif
                (val #< base)
                (withLow # 0 # val)
                (plet (pquot # val # base) $ \newCarry -> withLow # newCarry # (val - newCarry * base))
      )

-- Public entry point -----------------------------------------------------------

{- | @cek_staged_product_v1.advance_product_v1(arm, inner, witness,
reference_inputs, from, end)@.
-}
padvanceProduct ::
  Term
    s
    ( PInteger
        :--> PData
        :--> PData
        :--> PBuiltinList PData
        :--> PMaybe (PPair PInteger PData)
        :--> PInteger
        :--> PMaybe PData
    )
padvanceProduct = phoistAcyclic $ plam $ \arm inner witness refInputs fromOpt end ->
  pats [0, 3] (pconstrFields (pdecodeBuiltinSuccess # arm # witness)) $ \case
    [tagD, mat] ->
      plet (pasInt # tagD) $ \tag ->
        pconstr inner $ \fCtor fFs ->
          pguard (fCtor #== 0) $
            pfieldsN 3 fFs $ \case
              [_, argsD, resVal] -> \fMore ->
                pnoMore fMore $
                  pwithStagedMaterial # mat # plam
                    ( \refs operands sources ->
                        plet (pmatch fromOpt (\case PNothing -> pconstant True; PJust _ -> pconstant False)) $ \first ->
                          plet (pbytesToInteger # pconstant True # (pconsByte # 1 # preplicateByte 512 0)) $ \base ->
                            pfieldsN 2 (pasList # argsD) $ \case
                              [aVal, bVal] -> \aMore ->
                                pnoMore aMore $
                                  pfieldsN 2 sources $ \case
                                    [aSrc, bSrc] -> \more ->
                                      plet (pcollectRuns # refInputs # refs) $ \runs ->
                                        pintegerLimbs # base # runs # operands # pcon (PJust aVal) # aSrc # first # pconstant True # plam
                                          ( \aNeg aMag ->
                                              pintegerLimbs # base # runs # operands # pcon (PJust bVal) # bSrc # first # pconstant True # plam
                                                ( \bNeg bMag ->
                                                    plet (plistLen # aMag) $ \aCount ->
                                                      plet (plistLen # bMag) $ \bCount ->
                                                        plet (pinvert (aNeg #== bNeg)) $ \signsDiffer ->
                                                          plet
                                                            ( plam $ \xMag mClaimedSrc reversed sign ->
                                                                plet (plistLen # xMag) $ \xCount ->
                                                                  plet (pmaxI 1 (pif (tag #== 2) (aCount + bCount) (pmaxI aCount (xCount + bCount)))) $ \count ->
                                                                    plet
                                                                      ( plam $ \hasClaimed claimNeg claimLen claimPieces claimFull claimTailAt claimWords ->
                                                                          plet
                                                                            ( plam $ \cursor carry borrow order inc ->
                                                                                pguard (cursor #< end #&& end #<= count) $
                                                                                  plet (pif hasClaimed (pquot # (claimLen + pconstant limbBytes - 1) # pconstant limbBytes - 1) (-1)) $ \claimTop ->
                                                                                    pcolumnsLoop
                                                                                      # base
                                                                                      # tag
                                                                                      # xMag
                                                                                      # xCount
                                                                                      # (plistReverse # bMag)
                                                                                      # bCount
                                                                                      # hasClaimed
                                                                                      # claimNeg
                                                                                      # claimLen
                                                                                      # claimWords
                                                                                      # claimTop
                                                                                      # reversed
                                                                                      # end
                                                                                      # cursor
                                                                                      # carry
                                                                                      # borrow
                                                                                      # order
                                                                                      # inc
                                                                                      # (pdropList # cursor # aMag)
                                                                                      # (pdropList # cursor # bMag)
                                                                                      # pif
                                                                                        hasClaimed
                                                                                        (pclaimedLimbs # claimPieces # claimLen # claimFull # claimTailAt # cursor # end)
                                                                                        (pcon PNil)
                                                                                      # plam
                                                                                        ( \aCarry aBorrow aOrder aInc ->
                                                                                            pif
                                                                                              (end #== count)
                                                                                              ( pguard
                                                                                                  ( aInc #== 0
                                                                                                      #&& (tag #== 2 #|| (aBorrow #== 0 #&& aOrder #== (-1)))
                                                                                                  )
                                                                                                  (pcon PNothing)
                                                                                              )
                                                                                              (pcon (PJust (pconstrOf 0 [pI aCarry, pI aBorrow, pI aOrder, pI aInc])))
                                                                                        )
                                                                            )
                                                                            $ \runWithState ->
                                                                              pmatch fromOpt $ \case
                                                                                PNothing ->
                                                                                  runWithState # 0 # 0 # 0 # 0 # pif (hasClaimed #&& claimNeg) 1 0
                                                                                PJust pair ->
                                                                                  pmatch pair $ \case
                                                                                    PPair fromCursor fromStateData ->
                                                                                      pconstr fromStateData $ \sCtor sFs ->
                                                                                        pguard (sCtor #== 0) $
                                                                                          pfieldsN 4 sFs $ \case
                                                                                            [cD, bD, oD, iD] -> \sMore ->
                                                                                              pnoMore sMore $
                                                                                                runWithState # fromCursor # (pasInt # cD) # (pasInt # bD) # (pasInt # oD) # (pasInt # iD)
                                                                                            _ -> \_ -> perror
                                                                      )
                                                                      $ \runCols ->
                                                                        pmatch mClaimedSrc $ \case
                                                                          PNothing -> runCols # pconstant False # pconstant False # 0 # pcon PNil # (-1) # 0 # 0
                                                                          PJust cSrc ->
                                                                            pclaimedWith # runs # operands # resVal # cSrc # first # plam
                                                                              ( \cNeg cLen cPieces cFull cTailAt cWords ->
                                                                                  pguard
                                                                                    ( cLen #<= pconstant limbBytes * count
                                                                                        #&& (0 #< cLen #|| cWords #== 1)
                                                                                        #&& ((cNeg #== sign) #|| (pinvert cNeg #&& cLen #== 0))
                                                                                    )
                                                                                    (runCols # pconstant True # cNeg # cLen # cPieces # cFull # cTailAt # cWords)
                                                                              )
                                                            )
                                                            $ \continueWith ->
                                                              pif
                                                                (tag #== 2)
                                                                ( pnonEmpty more $ \resSrc rest ->
                                                                    pnoMore rest $
                                                                      continueWith # aMag # pcon (PJust resSrc) # pconstant False # signsDiffer
                                                                )
                                                                ( pnonEmpty more $ \qSrc rest ->
                                                                    plet (tag #== 3 #|| tag #== 4) $ \isQuot ->
                                                                      pintegerLimbs
                                                                        # base
                                                                        # runs
                                                                        # operands
                                                                        # pif isQuot (pcon (PJust resVal)) (pcon PNothing)
                                                                        # qSrc
                                                                        # first
                                                                        # pconstant False
                                                                        # plam
                                                                          ( \qNeg qMag ->
                                                                              pguard (pisEmpty qMag #|| qNeg #== signsDiffer) $
                                                                                pif
                                                                                  isQuot
                                                                                  (pnoMore rest (continueWith # qMag # pcon PNothing # (tag #== 3 #&& signsDiffer) # pconstant False))
                                                                                  ( pnonEmpty rest $ \resSrc rest2 ->
                                                                                      pnoMore rest2 $
                                                                                        pif
                                                                                          (tag #== 5)
                                                                                          (continueWith # qMag # pcon (PJust resSrc) # pconstant False # aNeg)
                                                                                          (pguard (tag #== 6) (continueWith # qMag # pcon (PJust resSrc) # signsDiffer # bNeg))
                                                                                  )
                                                                          )
                                                                )
                                                )
                                          )
                                    _ -> \_ -> perror
                              _ -> \_ -> perror
                    )
              _ -> \_ -> perror
    _ -> perror
