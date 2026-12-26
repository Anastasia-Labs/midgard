{- | Canonical integer CBOR readers/writers (per-segment and bulk) and
512-byte limb arithmetic (K158 — part 1 of 2 of the remaining CEK staged
kernels):

* @onchain/aiken/lib/midgard/cek-staged-integer-v1.ak@ (100% — 588 lines):
  'limbBytes', 'plimbBase', 'pparseCanonicalIntegerCbor',
  'pencodeCanonicalIntegerCbor', 'pmagnitudeWords', 'pintegerLeafFromCbor',
  'ptoLimbs', 'pfromLimbs', 'paddLimbs', 'psubLimbs', 'pcmpMagnitude',
  'psignedLimbs', 'paddSigned', 'psubtractSigned', 'pproductColumns',
  'pcarryColumns', 'pmulLimbs', 'pintegerCborFromMagnitude';
* @onchain/aiken/lib/midgard/cek-staged-integer-cbor-v1.ak@ (100% — 334 lines):
  'pfullHeadsHold', 'ppayloads', 'pparseIntegerCborBulk',
  'pencodeIntegerCborPieces', 'pencodeIntegerCborBulk',
  'pintegerCborPiecesFromMagnitude', 'pintegerCborFromMagnitudeBulk',
  'pcompareCanonicalIntegers'.

Exact handoff for K159 (remaining 4 staged modules):
@cek-staged-arm-v1.ak@, @cek-staged-product-v1.ak@,
@cek-serialise-loop-v1.ak@, @cek-write-bits-loop-v1.ak@.

Key optimisations over Aiken:

* All limb lists use native unwrapped @PBuiltinList PInteger@, all piece lists
  use @PBuiltinList PByteString@ with 'pconcatBalancedBS', and
  @CanonicalIntegerV1@ / @SignedLimbsV1@ pass unboxed @PPair@ values internally
  (eliminating Data boxing in every loop).
* @Ordering@ is represented as an integer tag (@0@ Less, @1@ Equal, @2@ Greater),
  so negating an ordering is @2 - ord@.
* 'pmagnitudeWords' walks @0xff@ windows by offset without copying the tail of
  32 KiB bignums, and skips slicing entirely when @size <= 8192@.
* 'plimbBase' and the 66-byte bulk mask/head templates are built via
  @replicateByte@ rather than embedding hundreds of literal zero bytes.
-}
module Midgard.Lib.Cek.Staged.Integer (
  -- * Constants & Data adapters
  limbBytes,
  plimbBase,
  pcanonicalToData,
  pwithCanonicalData,
  psignedToData,
  pwithSignedData,
  porderingToData,
  punboxIntList,
  pboxIntList,
  punboxBSList,
  pboxBSList,

  -- * Canonical integer CBOR & limb arithmetic (@cek_staged_integer_v1@)
  pparseCanonicalIntegerCbor,
  pencodeCanonicalIntegerCbor,
  pmagnitudeWords,
  pintegerLeafFromCbor,
  ptoLimbs,
  pfromLimbs,
  paddLimbs,
  psubLimbs,
  pcmpMagnitude,
  psignedLimbs,
  paddSigned,
  psubtractSigned,
  pproductColumns,
  pcarryColumns,
  pmulLimbs,
  pintegerCborFromMagnitude,

  -- * Bulk integer CBOR & comparison (@cek_staged_integer_cbor_v1@)
  pfullHeadsHold,
  ppayloads,
  pparseIntegerCborBulk,
  pencodeIntegerCborPieces,
  pencodeIntegerCborBulk,
  pintegerCborPiecesFromMagnitude,
  pintegerCborFromMagnitudeBulk,
  pcompareCanonicalIntegers,
) where

import Midgard.Lib.Cek.Staged.Blob (pconcatBalancedBS)
import Midgard.Lib.CekData (phashDataNode)
import Midgard.Lib.Data (
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.ByteString (
  pbyteStringToInteger,
  pintegerToByteString,
  pmostSignificantFirst,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants & low-level helpers ------------------------------------------------

limbBytes :: Integer
limbBytes = 512

segmentBytes :: Integer
segmentBytes = 64

segmentSpan :: Integer
segmentSpan = 66

preplicateByte :: Term s PInteger -> Term s PInteger -> Term s PByteString
preplicateByte count byte = punsafeBuiltin PLC.ReplicateByte # count # byte

pbyteAt :: Term s PByteString -> Term s PInteger -> Term s PInteger
pbyteAt bs idx = punsafeBuiltin PLC.IndexByteString # bs # idx

-- | @2^(8 * 512)@, compile-time constant matching Aiken's constant-folded @limb_base@.
plimbBase :: Term s PInteger
plimbBase = pconstant ((2 :: Integer) ^ (8 * limbBytes))

pboolToData :: Term s PBool -> Term s PData
pboolToData b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pdataToBool :: Term s PData -> Term s PBool
pdataToBool d = pconstr d $ \tag _ -> tag #== 1

-- | Encode an unboxed @CanonicalIntegerV1@ (@PPair PBool PByteString@) as @Data@.
pcanonicalToData :: Term s (PPair PBool PByteString) -> Term s PData
pcanonicalToData ci = pmatch ci $ \case
  PPair neg arg -> pconstrOf 0 [pboolToData neg, pB arg]

-- | Decode @CanonicalIntegerV1@ @Data@ into @PPair PBool PByteString@.
pwithCanonicalData :: Term s PData -> (Term s (PPair PBool PByteString) -> Term s r) -> Term s r
pwithCanonicalData d k =
  pfieldsN 2 (pconstrFields d) $ \case
    [negD, argD] -> \_ -> k (pcon (PPair (pdataToBool negD) (pasByteStr # argD)))
    _ -> \_ -> perror

-- | Unbox @PBuiltinList PData@ of @I@ to @PBuiltinList PInteger@.
punboxIntList :: Term s (PBuiltinList PData :--> PBuiltinList PInteger)
punboxIntList = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) (\h t -> pconsBuiltin # (pasInt # h) # (self # t))

-- | Box @PBuiltinList PInteger@ to @PBuiltinList PData@ of @I@.
pboxIntList :: Term s (PBuiltinList PInteger :--> PBuiltinList PData)
pboxIntList = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) (\h t -> pconsBuiltin # pI h # (self # t))

-- | Unbox @PBuiltinList PData@ of @B@ to @PBuiltinList PByteString@.
punboxBSList :: Term s (PBuiltinList PData :--> PBuiltinList PByteString)
punboxBSList = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) (\h t -> pconsBuiltin # (pasByteStr # h) # (self # t))

-- | Box @PBuiltinList PByteString@ to @PBuiltinList PData@ of @B@.
pboxBSList :: Term s (PBuiltinList PByteString :--> PBuiltinList PData)
pboxBSList = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) (\h t -> pconsBuiltin # pB h # (self # t))

-- | Encode an unboxed @SignedLimbsV1@ (@PPair PBool (PBuiltinList PInteger)@) as @Data@.
psignedToData :: Term s (PPair PBool (PBuiltinList PInteger)) -> Term s PData
psignedToData sl = pmatch sl $ \case
  PPair neg mag -> pconstrOf 0 [pboolToData neg, plistData # (pboxIntList # mag)]

-- | Decode @SignedLimbsV1@ @Data@ into @PPair PBool (PBuiltinList PInteger)@.
pwithSignedData :: Term s PData -> (Term s (PPair PBool (PBuiltinList PInteger)) -> Term s r) -> Term s r
pwithSignedData d k =
  pfieldsN 2 (pconstrFields d) $ \case
    [negD, magD] -> \_ -> k (pcon (PPair (pdataToBool negD) (punboxIntList # (pasList # magD))))
    _ -> \_ -> perror

-- | Convert integer ordering (@0@ Less, @1@ Equal, @2@ Greater) to Aiken @Ordering@ @Data@.
porderingToData :: Term s PInteger -> Term s PData
porderingToData ord = punsafeBuiltin PLC.ConstrData # ord # (pcon PNil :: Term s (PBuiltinList PData))

-- Canonical integer CBOR (@cek_staged_integer_v1@) -----------------------------

pdefiniteBytesHead :: Term s (PInteger :--> PByteString)
pdefiniteBytesHead = phoistAcyclic $ plam $ \size ->
  pif
    (size #< 24)
    (pconsByte # (0x40 + size) # pconstant "")
    (pconsByte # 0x58 # (pconsByte # size # pconstant ""))

-- | @cek_staged_integer_v1.parse_canonical_integer_cbor_v1(cbor)@.
pparseCanonicalIntegerCbor :: Term s (PByteString :--> PPair PBool PByteString)
pparseCanonicalIntegerCbor = phoistAcyclic $ plam $ \cbor ->
  plet (plengthBS # cbor) $ \len ->
    plet (pbyteAt cbor 0) $ \initial ->
      pif
        (initial #< 0x40)
        ( plet (0x20 #<= initial) $ \neg' ->
            plet (pif neg' (initial - 0x20) initial) $ \addl ->
              plet
                ( plam $ \extra minimum' ->
                    pguard (len #== 1 + extra) $
                      plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 1 # extra # cbor)) $ \val ->
                        pguard (minimum' #<= val) $
                          pintegerToByteString # pmostSignificantFirst # 0 # val
                )
                $ \smallArg ->
                  let arg =
                        pif
                          (addl #< 24)
                          (pguard (len #== 1) (pintegerToByteString # pmostSignificantFirst # 0 # addl))
                          ( pif
                              (addl #== 24)
                              (smallArg # 1 # 24)
                              ( pif
                                  (addl #== 25)
                                  (smallArg # 2 # 256)
                                  ( pif
                                      (addl #== 26)
                                      (smallArg # 4 # 65536)
                                      (pguard (addl #== 27) (smallArg # 8 # 4294967296))
                                  )
                              )
                          )
                   in pcon (PPair neg' arg)
        )
        ( pif
            (initial #== 0xc2)
            (pcon (PPair (pconstant False) (bignumArg # cbor # len)))
            (pguard (initial #== 0xc3) (pcon (PPair (pconstant True) (bignumArg # cbor # len))))
        )
  where
    indefSegs :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PByteString)
    indefSegs = pfix $ \self -> plam $ \cbor off breakAt ->
      plet (pbyteAt cbor off) $ \hd ->
        pif
          (hd #== 0x58)
          ( plet (pbyteAt cbor (off + 1)) $ \sz ->
              pif
                (sz #== pconstant segmentBytes)
                ( plet (psliceBS # (off + 2) # pconstant segmentBytes # cbor) $ \seg ->
                    plet (off + 2 + pconstant segmentBytes) $ \next ->
                      pif
                        (next #== breakAt)
                        (pconsBuiltin # seg # pcon PNil)
                        (pconsBuiltin # seg # (self # cbor # next # breakAt))
                )
                ( pguard (24 #<= sz #&& sz #< pconstant segmentBytes #&& off + 2 + sz #== breakAt) $
                    pconsBuiltin # (psliceBS # (off + 2) # sz # cbor) # pcon PNil
                )
          )
          ( pguard (0x40 #< hd #&& hd #< 0x58) $
              plet (hd - 0x40) $ \sz ->
                pguard (off + 1 + sz #== breakAt) $
                  pconsBuiltin # (psliceBS # (off + 1) # sz # cbor) # pcon PNil
          )
    bignumArg :: Term s (PByteString :--> PInteger :--> PByteString)
    bignumArg = plam $ \cbor len ->
      plet (pbyteAt cbor 1) $ \hd ->
        plet
          ( pif
              (hd #== 0x5f)
              ( plet (len - 1) $ \breakAt ->
                  pguard (pbyteAt cbor breakAt #== 0xff) $
                    plet (pconcatBalancedBS # (indefSegs # cbor # 2 # breakAt)) $ \joined ->
                      pguard (pconstant segmentBytes #< (plengthBS # joined)) joined
              )
              ( pif
                  (hd #== 0x58)
                  ( plet (pbyteAt cbor 2) $ \sz ->
                      pguard (24 #<= sz #&& sz #<= pconstant segmentBytes #&& len #== 3 + sz) $
                        psliceBS # 3 # sz # cbor
                  )
                  ( pguard (0x49 #<= hd #&& hd #< 0x58 #&& len #== hd - 0x3e) $
                      psliceBS # 2 # (hd - 0x40) # cbor
                  )
              )
          )
          $ \arg ->
            pguard (0 #< pbyteAt arg 0) arg

-- | @cek_staged_integer_v1.encode_canonical_integer_cbor_v1(integer)@.
pencodeCanonicalIntegerCbor :: Term s (PPair PBool PByteString :--> PByteString)
pencodeCanonicalIntegerCbor = phoistAcyclic $ plam $ \ci ->
  pmatch ci $ \case
    PPair neg arg ->
      plet (plengthBS # arg) $ \size ->
        pif
          (size #<= 8)
          ( plet (pbyteStringToInteger # pmostSignificantFirst # arg) $ \val ->
              pserialiseData # pI (pif neg (negate val - 1) val)
          )
          ( plet (pif neg 0xc3 0xc2) $ \tag ->
              pif
                (size #<= pconstant segmentBytes)
                (pconsByte # tag # (pdefiniteBytesHead # size <> arg))
                (pconsByte # tag # (pconsByte # 0x5f # (pconcatBalancedBS # (encodeSegs # arg # 0 # size))))
          )
  where
    encodeSegs :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PByteString)
    encodeSegs = pfix $ \self -> plam $ \arg off size ->
      plet (size - off) $ \rem' ->
        pif
          (pconstant segmentBytes #< rem')
          ( pconsBuiltin
              # (pconstant "\x58\x40" <> (psliceBS # off # pconstant segmentBytes # arg))
              # (self # arg # (off + pconstant segmentBytes) # size)
          )
          ( pconsBuiltin
              # (pdefiniteBytesHead # rem' <> (psliceBS # off # rem' # arg))
              # (pconsBuiltin # pconstant "\xff" # pcon PNil)
          )

-- | @cek_staged_integer_v1.magnitude_words_v1(integer)@.
pmagnitudeWords :: Term s (PPair PBool PByteString :--> PInteger)
pmagnitudeWords = phoistAcyclic $ plam $ \ci ->
  pmatch ci $ \case
    PPair neg arg ->
      plet (plengthBS # arg) $ \size ->
        pif
          (neg #&& (prem # size # 8 #== 0) #&& allFf arg size)
          (pquot # size # 8 + 1)
          (pif (size #== 0) 1 (pquot # (size + 7) # 8))
  where
    allFf bs size =
      pif
        (size #<= 8192)
        (bs #== preplicateByte size 0xff)
        (allFfFrom # bs # 0 # size)
    allFfFrom :: Term s (PByteString :--> PInteger :--> PInteger :--> PBool)
    allFfFrom = pfix $ \self -> plam $ \bs off rem' ->
      pif
        (rem' #<= 8192)
        ((psliceBS # off # rem' # bs) #== preplicateByte rem' 0xff)
        ( ((psliceBS # off # 8192 # bs) #== preplicateByte 8192 0xff)
            #&& (self # bs # (off + 8192) # (rem' - 8192))
        )

-- | @cek_staged_integer_v1.integer_leaf_from_cbor_v1(cbor_root, cbor_length, words)@.
pintegerLeafFromCbor :: Term s (PByteString :--> PInteger :--> PInteger :--> PData)
pintegerLeafFromCbor = phoistAcyclic $ plam $ \cborRoot cborLen words' ->
  plet (4 + words') $ \mem ->
    plet (pconstrOf 4 [pB cborRoot, pI cborLen, pI mem]) $ \node ->
      pconstrOf 0 [pB (phashDataNode # node), pI cborLen, pI mem]

-- Limb conversions & arithmetic (@cek_staged_integer_v1@) ----------------------

-- | @cek_staged_integer_v1.to_limbs_v1(magnitude)@.
ptoLimbs :: Term s (PByteString :--> PBuiltinList PInteger)
ptoLimbs = phoistAcyclic $ plam $ \mag ->
  limbsBelow # mag # (plengthBS # mag)
  where
    limbsBelow :: Term s (PByteString :--> PInteger :--> PBuiltinList PInteger)
    limbsBelow = pfix $ \self -> plam $ \bs end ->
      pif
        (pconstant limbBytes #< end)
        ( plet (end - pconstant limbBytes) $ \next ->
            pconsBuiltin
              # (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # next # pconstant limbBytes # bs))
              # (self # bs # next)
        )
        ( pif
            (0 #< end)
            (pconsBuiltin # (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # 0 # end # bs)) # pcon PNil)
            (pcon PNil)
        )

preverseInts :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger)
preverseInts = phoistAcyclic $ plam $ \xs -> go # xs # pcon PNil
  where
    go :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger)
    go = pfix $ \self -> plam $ \ys acc ->
      pcaseList ys acc (\h t -> self # t # (pconsBuiltin # h # acc))

-- | @cek_staged_integer_v1.from_limbs_v1(limbs)@.
pfromLimbs :: Term s (PBuiltinList PInteger :--> PByteString)
pfromLimbs = phoistAcyclic $ plam $ \limbs ->
  bytesFromTop # (preverseInts # limbs)
  where
    encodeRest :: Term s (PBuiltinList PInteger :--> PBuiltinList PByteString)
    encodeRest = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pcon PNil) $ \h t ->
        pconsBuiltin # (pintegerToByteString # pmostSignificantFirst # pconstant limbBytes # h) # (self # t)
    bytesFromTop :: Term s (PBuiltinList PInteger :--> PByteString)
    bytesFromTop = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pconstant "") $ \top rest ->
        pif
          (top #== 0)
          (self # rest)
          (pconcatBalancedBS # (pconsBuiltin # (pintegerToByteString # pmostSignificantFirst # 0 # top) # (encodeRest # rest)))

-- | @cek_staged_integer_v1.add_limbs_v1(left, right)@.
paddLimbs :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger)
paddLimbs = phoistAcyclic $ plam $ \left right -> addWithCarry # plimbBase # left # right # 0
  where
    addWithCarry :: Term s (PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger :--> PInteger :--> PBuiltinList PInteger)
    addWithCarry = pfix $ \self -> plam $ \base l r carry ->
      pcaseList
        l
        ( pcaseList
            r
            (pif (carry #== 0) (pcon PNil) (pconsBuiltin # carry # pcon PNil))
            (\_ _ -> pif (carry #== 0) r (self # base # r # pcon PNil # carry))
        )
        ( \x xs ->
            pcaseList
              r
              ( pif
                  (carry #== 0)
                  l
                  ( plet (x + carry) $ \s ->
                      pif
                        (s #< base)
                        (pconsBuiltin # s # xs)
                        (pconsBuiltin # (s - base) # (self # base # xs # pcon PNil # 1))
                  )
              )
              ( \y ys ->
                  plet (x + y + carry) $ \s ->
                    pif
                      (s #< base)
                      (pconsBuiltin # s # (self # base # xs # ys # 0))
                      (pconsBuiltin # (s - base) # (self # base # xs # ys # 1))
              )
        )

pushLimb :: Term s PInteger -> Term s (PBuiltinList PInteger) -> Term s (PBuiltinList PInteger)
pushLimb limb rest =
  plet limb $ \l ->
    plet rest $ \r ->
      pif (l #== 0 #&& pisEmpty r) (pcon PNil) (pconsBuiltin # l # r)

-- | @cek_staged_integer_v1.sub_limbs_v1(left, right)@.
psubLimbs :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger)
psubLimbs = phoistAcyclic $ plam $ \left right -> subWithBorrow # plimbBase # left # right # 0
  where
    subWithBorrow :: Term s (PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger :--> PInteger :--> PBuiltinList PInteger)
    subWithBorrow = pfix $ \self -> plam $ \base l r borrow ->
      pcaseList
        r
        ( pif
            (borrow #== 0)
            l
            ( pnonEmpty l $ \x xs ->
                pif
                  (0 #< x)
                  (pushLimb (x - 1) xs)
                  (pushLimb (base - 1) (self # base # xs # pcon PNil # 1))
            )
        )
        ( \y ys ->
            pnonEmpty l $ \x xs ->
              plet (x - y - borrow) $ \diff ->
                pif
                  (0 #<= diff)
                  (pushLimb diff (self # base # xs # ys # 0))
                  (pushLimb (diff + base) (self # base # xs # ys # 1))
        )

-- | @cek_staged_integer_v1.cmp_magnitude_v1(left, right)@ -> @0@ Less, @1@ Equal, @2@ Greater.
pcmpMagnitude :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger :--> PInteger)
pcmpMagnitude = phoistAcyclic $ pfix $ \self -> plam $ \l r ->
  pcaseList
    l
    (pif (pisEmpty r) 1 0)
    ( \x xs ->
        pcaseList
          r
          2
          ( \y ys ->
              plet (self # xs # ys) $ \higher ->
                pif
                  (higher #== 1)
                  (pif (x #< y) 0 (pif (y #< x) 2 1))
                  higher
          )
    )

-- | @cek_staged_integer_v1.signed_limbs_v1(integer)@.
psignedLimbs :: Term s (PPair PBool PByteString :--> PPair PBool (PBuiltinList PInteger))
psignedLimbs = phoistAcyclic $ plam $ \ci ->
  pmatch ci $ \case
    PPair neg arg ->
      plet (ptoLimbs # arg) $ \limbs ->
        pif
          neg
          (pcon (PPair (pconstant True) (paddLimbs # limbs # (pconsBuiltin # 1 # pcon PNil))))
          (pcon (PPair (pconstant False) limbs))

-- | @cek_staged_integer_v1.add_signed_v1(left, right)@.
paddSigned :: Term s (PPair PBool (PBuiltinList PInteger) :--> PPair PBool (PBuiltinList PInteger) :--> PPair PBool (PBuiltinList PInteger))
paddSigned = phoistAcyclic $ plam $ \l r ->
  pmatch l $ \case
    PPair lNeg lMag ->
      pmatch r $ \case
        PPair rNeg rMag ->
          pif
            (lNeg #== rNeg)
            (pcon (PPair lNeg (paddLimbs # lMag # rMag)))
            ( plet (pcmpMagnitude # lMag # rMag) $ \ord ->
                pif
                  (ord #== 2)
                  (pcon (PPair lNeg (psubLimbs # lMag # rMag)))
                  ( pif
                      (ord #== 0)
                      (pcon (PPair rNeg (psubLimbs # rMag # lMag)))
                      (pcon (PPair (pconstant False) (pcon PNil)))
                  )
            )

-- | @cek_staged_integer_v1.subtract_signed_v1(left, right)@.
psubtractSigned :: Term s (PPair PBool (PBuiltinList PInteger) :--> PPair PBool (PBuiltinList PInteger) :--> PPair PBool (PBuiltinList PInteger))
psubtractSigned = phoistAcyclic $ plam $ \l r ->
  pmatch r $ \case
    PPair rNeg rMag ->
      pif
        (pisEmpty rMag)
        l
        (paddSigned # l # pcon (PPair (pif rNeg (pconstant False) (pconstant True)) rMag))

-- | @cek_staged_integer_v1.product_columns_v1(left, right)@.
pproductColumns :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger)
pproductColumns = phoistAcyclic $ pfix $ \self -> plam $ \l r ->
  pcaseList l (pcon PNil) $ \x xs ->
    pnonEmpty r $ \y0 ys0 ->
      pconsBuiltin # (x * y0) # (addCols # (scaleRow # x # ys0) # (self # xs # r))
  where
    scaleRow :: Term s (PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger)
    scaleRow = pfix $ \self -> plam $ \x ys ->
      pcaseList ys (pcon PNil) (\y rest -> pconsBuiltin # (x * y) # (self # x # rest))
    addCols :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger)
    addCols = pfix $ \self -> plam $ \a b ->
      pcaseList a b $ \x xs ->
        pcaseList b a $ \y ys ->
          pconsBuiltin # (x + y) # (self # xs # ys)

-- | @cek_staged_integer_v1.carry_columns_v1(columns, carry)@.
pcarryColumns :: Term s (PBuiltinList PInteger :--> PInteger :--> PBuiltinList PInteger)
pcarryColumns = phoistAcyclic $ plam $ \cols carry0 ->
  go # plimbBase # cols # carry0
  where
    go :: Term s (PInteger :--> PBuiltinList PInteger :--> PInteger :--> PBuiltinList PInteger)
    go = pfix $ \self -> plam $ \base cols carry ->
      pcaseList
        cols
        ( pif
            (carry #== 0)
            (pcon PNil)
            ( pif
                (carry #< base)
                (pconsBuiltin # carry # pcon PNil)
                (self # base # (pconsBuiltin # carry # pcon PNil) # 0)
            )
        )
        ( \col rest ->
            plet (col + carry) $ \val ->
              pif
                (val #< base)
                (pushLimb val (self # base # rest # 0))
                ( plet (pquot # val # base) $ \high ->
                    pushLimb (val - high * base) (self # base # rest # high)
                )
        )

-- | @cek_staged_integer_v1.mul_limbs_v1(left, right)@.
pmulLimbs :: Term s (PBuiltinList PInteger :--> PBuiltinList PInteger :--> PBuiltinList PInteger)
pmulLimbs = phoistAcyclic $ plam $ \l r ->
  pif (pisEmpty r) (pcon PNil) (pcarryColumns # (pproductColumns # l # r) # 0)

-- | @cek_staged_integer_v1.integer_cbor_from_magnitude_v1(integer)@.
pintegerCborFromMagnitude :: Term s (PPair PBool (PBuiltinList PInteger) :--> PByteString)
pintegerCborFromMagnitude = phoistAcyclic $ plam $ \sl ->
  pmatch sl $ \case
    PPair neg mag ->
      pif
        neg
        ( pguard (pif (pisEmpty mag) (pconstant False) (pconstant True)) $
            pencodeCanonicalIntegerCbor # pcon (PPair (pconstant True) (pfromLimbs # (psubLimbs # mag # (pconsBuiltin # 1 # pcon PNil))))
        )
        (pencodeCanonicalIntegerCbor # pcon (PPair (pconstant False) (pfromLimbs # mag)))

-- Bulk integer CBOR & comparison (@cek_staged_integer_cbor_v1@) ----------------

prepeatTo :: Term s (PByteString :--> PInteger :--> PByteString)
prepeatTo = phoistAcyclic $ pfix $ \self -> plam $ \unit len ->
  pif
    (len #<= (plengthBS # unit))
    (psliceBS # 0 # len # unit)
    (self # (unit <> unit) # len)

-- | @cek_staged_integer_cbor_v1.full_heads_hold(cbor, full)@.
pfullHeadsHold :: Term s (PByteString :--> PInteger :--> PBool)
pfullHeadsHold = phoistAcyclic $ plam $ \cbor full ->
  plet (pconstant segmentSpan * full) $ \spanLen ->
    plet (preplicateByte (pconstant segmentBytes) 0) $ \zeros ->
      (pandBS # ptruncation # (psliceBS # 2 # spanLen # cbor) # (prepeatTo # (pconstant "\xff\xff" <> zeros) # spanLen))
        #== (prepeatTo # (pconstant "\x58\x40" <> zeros) # spanLen)

-- | @cek_staged_integer_cbor_v1.payloads(cbor, index, full, tail)@.
ppayloads :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PByteString :--> PBuiltinList PByteString)
ppayloads = phoistAcyclic $ pfix $ \self -> plam $ \cbor idx full tl ->
  pif
    (8 #<= full - idx)
    ( plet (4 + pconstant segmentSpan * idx) $ \at ->
        pconsBuiltin
          # ( ((psliceBS # at # 64 # cbor <> psliceBS # (at + 66) # 64 # cbor) <> (psliceBS # (at + 132) # 64 # cbor <> psliceBS # (at + 198) # 64 # cbor))
                <> ((psliceBS # (at + 264) # 64 # cbor <> psliceBS # (at + 330) # 64 # cbor) <> (psliceBS # (at + 396) # 64 # cbor <> psliceBS # (at + 462) # 64 # cbor))
            )
          # (self # cbor # (idx + 8) # full # tl)
    )
    ( pif
        (idx #< full)
        ( pconsBuiltin
            # (psliceBS # (4 + pconstant segmentSpan * idx) # pconstant segmentBytes # cbor)
            # (self # cbor # (idx + 1) # full # tl)
        )
        tl
    )

-- | @cek_staged_integer_cbor_v1.parse_integer_cbor_bulk_v1(cbor)@.
pparseIntegerCborBulk :: Term s (PByteString :--> PPair PBool PByteString)
pparseIntegerCborBulk = phoistAcyclic $ plam $ \cbor ->
  plet (pbyteAt cbor 0) $ \initial ->
    pif
      (0xc2 #<= initial #&& (pbyteAt cbor 1 #== 0x5f))
      ( pguard (initial #<= 0xc3) $
          pcon (PPair (initial #== 0xc3) (indefArg cbor (plengthBS # cbor)))
      )
      (pparseCanonicalIntegerCbor # cbor)
  where
    indefArg cbor len =
      pguard (pbyteAt cbor (len - 1) #== 0xff) $
        plet (len - 3) $ \between ->
          plet (pquot # (between - 2) # pconstant segmentSpan) $ \full ->
            pguard (1 #<= full) $
              plet (pconstant segmentSpan * full) $ \fullSpan ->
                plet (2 + fullSpan) $ \lastAt ->
                  plet (between - fullSpan) $ \lastLen ->
                    plet (pbyteAt cbor lastAt) $ \hd ->
                      plet
                        ( pif
                            (lastLen #<= 24)
                            ( pguard (hd #== 0x3f + lastLen) $
                                psliceBS # (lastAt + 1) # (lastLen - 1) # cbor
                            )
                            ( plet (lastLen - 2) $ \sz ->
                                pguard
                                  ( hd #== 0x58
                                      #&& 24 #<= sz
                                      #&& sz #<= pconstant segmentBytes
                                      #&& (pbyteAt cbor (lastAt + 1) #== sz)
                                  )
                                  (psliceBS # (lastAt + 2) # sz # cbor)
                            )
                        )
                        $ \finalSeg ->
                          pguard (pfullHeadsHold # cbor # full) $
                            plet (pconcatBalancedBS # (ppayloads # cbor # 0 # full # (pconsBuiltin # finalSeg # pcon PNil))) $ \arg ->
                              pguard (0 #< pbyteAt arg 0) arg

-- | @cek_staged_integer_cbor_v1.encode_integer_cbor_pieces_v1(integer)@.
pencodeIntegerCborPieces :: Term s (PPair PBool PByteString :--> PBuiltinList PByteString)
pencodeIntegerCborPieces = phoistAcyclic $ plam $ \ci ->
  pmatch ci $ \case
    PPair neg arg ->
      plet (plengthBS # arg) $ \size ->
        pif
          (size #<= pconstant segmentBytes)
          (pconsBuiltin # (pencodeCanonicalIntegerCbor # ci) # pcon PNil)
          ( plet (pquot # (size - 1) # pconstant segmentBytes) $ \full ->
              plet (pconstant segmentBytes * full) $ \fullBytes ->
                plet (size - fullBytes) $ \lastLen ->
                  pconsBuiltin
                    # pif neg (pconstant "\xc3\x5f") (pconstant "\xc2\x5f")
                    # ( segments
                          # arg
                          # 0
                          # full
                          # ( pconsBuiltin
                                # (pdefiniteBytesHead # lastLen <> (psliceBS # fullBytes # lastLen # arg <> pconstant "\xff"))
                                # pcon PNil
                            )
                      )
          )
  where
    segAt arg at = pconstant "\x58\x40" <> (psliceBS # at # pconstant segmentBytes # arg)
    segments :: Term s (PByteString :--> PInteger :--> PInteger :--> PBuiltinList PByteString :--> PBuiltinList PByteString)
    segments = pfix $ \self -> plam $ \arg idx full tl ->
      pif
        (8 #<= full - idx)
        ( plet (pconstant segmentBytes * idx) $ \at ->
            pconsBuiltin
              # ( ((segAt arg at <> segAt arg (at + 64)) <> (segAt arg (at + 128) <> segAt arg (at + 192)))
                    <> ((segAt arg (at + 256) <> segAt arg (at + 320)) <> (segAt arg (at + 384) <> segAt arg (at + 448)))
                )
              # (self # arg # (idx + 8) # full # tl)
        )
        ( pif
            (idx #< full)
            (pconsBuiltin # segAt arg (pconstant segmentBytes * idx) # (self # arg # (idx + 1) # full # tl))
            tl
        )

-- | @cek_staged_integer_cbor_v1.encode_integer_cbor_bulk_v1(integer)@.
pencodeIntegerCborBulk :: Term s (PPair PBool PByteString :--> PByteString)
pencodeIntegerCborBulk = phoistAcyclic $ plam $ \ci ->
  pconcatBalancedBS # (pencodeIntegerCborPieces # ci)

-- | @cek_staged_integer_cbor_v1.integer_cbor_pieces_from_magnitude_v1(integer)@.
pintegerCborPiecesFromMagnitude :: Term s (PPair PBool (PBuiltinList PInteger) :--> PBuiltinList PByteString)
pintegerCborPiecesFromMagnitude = phoistAcyclic $ plam $ \sl ->
  pmatch sl $ \case
    PPair neg mag ->
      pif
        neg
        ( pguard (pif (pisEmpty mag) (pconstant False) (pconstant True)) $
            pencodeIntegerCborPieces # pcon (PPair (pconstant True) (pfromLimbs # (psubLimbs # mag # (pconsBuiltin # 1 # pcon PNil))))
        )
        (pencodeIntegerCborPieces # pcon (PPair (pconstant False) (pfromLimbs # mag)))

-- | @cek_staged_integer_cbor_v1.integer_cbor_from_magnitude_bulk_v1(integer)@.
pintegerCborFromMagnitudeBulk :: Term s (PPair PBool (PBuiltinList PInteger) :--> PByteString)
pintegerCborFromMagnitudeBulk = phoistAcyclic $ plam $ \sl ->
  pconcatBalancedBS # (pintegerCborPiecesFromMagnitude # sl)

-- | @cek_staged_integer_cbor_v1.compare_canonical_integers_v1(left, right)@ -> @0@ Less, @1@ Equal, @2@ Greater.
pcompareCanonicalIntegers :: Term s (PPair PBool PByteString :--> PPair PBool PByteString :--> PInteger)
pcompareCanonicalIntegers = phoistAcyclic $ plam $ \l r ->
  pmatch l $ \case
    PPair lNeg lArg ->
      pmatch r $ \case
        PPair rNeg rArg ->
          pif
            (pinvert (lNeg #== rNeg))
            (pif lNeg 0 2)
            ( plet (plengthBS # lArg) $ \lSz ->
                plet (plengthBS # rArg) $ \rSz ->
                  plet
                    ( pif
                        (lSz #< rSz)
                        0
                        ( pif
                            (rSz #< lSz)
                            2
                            (pif (lArg #== rArg) 1 (pif (lArg #< rArg) 0 2))
                        )
                    )
                    $ \ord ->
                      pif lNeg (2 - ord) ord
            )
