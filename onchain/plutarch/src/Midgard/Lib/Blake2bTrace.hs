{- | Resumable Blake2b-512 compression traces of
@onchain/aiken/lib/midgard/blake2b-trace-v1.ak@ (@midgard/blake2b_trace_v1@)
and its 224- and 256-bit specialisations (@blake2b-224-trace-v1.ak@,
@blake2b-256-trace-v1.ak@): one step per block start, per compression round
(12 rounds), and per block finalisation.

A control is 'PBlake2bControl': the 9-element @PBuiltinList PData@ of the
Aiken record's fields (its @Constr 0@ fields without the outer constructor
tag), matching Aiken's runtime representation with O(1) datum conversion
('pfromControlData', 'ptoControlData') and O(1) 'pcontrolData'.

Optimisations over the Aiken source:

* 'pfoldChainingValue' XORs the 64-byte chaining value with both 64-byte halves
  of the working value in two @xorByteString@ calls instead of 16 word-level
  conversions.
* 'papplyRound' unpacks the 16 state words once, reads @sigma@ from a 160-byte
  offset table, keeps @d@ and @b@ in 8-byte little-endian byte strings across
  mixes, uses PV11 @rotateByteString@ for 32/24/16-bit rotations and a single
  compare+add+sub for 63-bit rotation, and uses bounded addition instead of
  @modInteger@.
* 'pencodeControl' writes exact Plutus Data CBOR directly without @serialiseData@
  (except for bignum cursors/lengths at or above @2^64@): 64-byte chaining
  values as @0x58 0x40@, 128-byte active blocks and working values as two
  64-byte chunks inside @0x5f .. 0xff@, and empty active state as @0x40004000@.
* 'pdecodeControl' parses that exact canonical grammar directly instead of
  running the general CBOR decoder and re-encoding to compare, falling back to
  @serialiseData@ comparison only for bignum tag @0xc2@.
* 'pstep' checks 'pcontrolIsWellFormed' on entry and omits the second check on
  its result: every transition from a well-formed control produces a
  well-formed control by construction.
-}
module Midgard.Lib.Blake2bTrace (
  -- * Constants
  version,
  stageReady,
  stageRound,
  stageFinish,
  stageTerminal,
  blockBytes,
  roundCount,
  digestBytes224,
  digestBytes256,

  -- * The control
  PBlake2bControl (..),
  pfromControlData,
  ptoControlData,
  pcontrolData,

  -- * Generic (@midgard/blake2b_trace_v1@)
  pcontrolIsWellFormed,
  pinitialControl,
  pencodeControl,
  pencodeCheckedControl,
  pcontrolFromData,
  pdecodeControl,
  pstep,
  pdigest,

  -- * Blake2b-224 (@midgard/blake2b_224_trace_v1@)
  p224ControlIsWellFormed,
  p224InitialControl,
  p224EncodeControl,
  p224ControlFromData,
  p224DecodeControl,
  p224LoadBlock,
  p224Step,
  p224Digest,

  -- * Blake2b-256 (@midgard/blake2b_256_trace_v1@)
  initialChaining256,
  p256ControlIsWellFormed,
  p256InitialControl,
  p256EncodeControl,
  p256ControlFromData,
  p256DecodeControl,
  p256Step,
  p256Digest,
  pblake2b256CompressBlocks,
) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.CanonicalScan (PCborNonNeg (..), preadCanonicalNonNeg)
import Midgard.Lib.Data (pconsByte, pconstr, pconstrFields, pfieldsN, pguard, pnoMore, pnonEmpty, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pcborUint)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pintegerToByteString, pmostSignificantLast)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as PD

-- Constants -----------------------------------------------------------------------

version, stageReady, stageRound, stageFinish, stageTerminal, blockBytes, roundCount :: Integer
version = 1
stageReady = 0
stageRound = 1
stageFinish = 2
stageTerminal = 3
blockBytes = 128
roundCount = 12

digestBytes224, digestBytes256 :: Integer
digestBytes224 = 28
digestBytes256 = 32

wordModulus, wordMask, halfWord :: Integer
wordModulus = 18_446_744_073_709_551_616
wordMask = 18_446_744_073_709_551_615
halfWord = 9_223_372_036_854_775_808

-- | Blake2b-512 IV in little-endian byte order (64 bytes).
ivLe :: ByteString
ivLe =
  BS.pack
    [ 0x08, 0xc9, 0xbc, 0xf3, 0x67, 0xe6, 0x09, 0x6a
    , 0x3b, 0xa7, 0xca, 0x84, 0x85, 0xae, 0x67, 0xbb
    , 0x2b, 0xf8, 0x94, 0xfe, 0x72, 0xf3, 0x6e, 0x3c
    , 0xf1, 0x36, 0x1d, 0x5f, 0x3a, 0xf5, 0x4f, 0xa5
    , 0xd1, 0x82, 0xe6, 0xad, 0x7f, 0x52, 0x0e, 0x51
    , 0x1f, 0x6c, 0x3e, 0x2b, 0x8c, 0x68, 0x05, 0x9b
    , 0x6b, 0xbd, 0x41, 0xfb, 0xab, 0xd9, 0x83, 0x1f
    , 0x79, 0x21, 0x7e, 0x13, 0x19, 0xcd, 0xe0, 0x5b
    ]

ivLe0, ivLe1to7, ivLe0to3, ivLe4, ivLe5, ivLe6, ivLe6Inv, ivLe7 :: ByteString
ivLe0 = BS.take 8 ivLe
ivLe1to7 = BS.drop 8 ivLe
ivLe0to3 = BS.take 32 ivLe
ivLe4 = BS.take 8 (BS.drop 32 ivLe)
ivLe5 = BS.take 8 (BS.drop 40 ivLe)
ivLe6 = BS.take 8 (BS.drop 48 ivLe)
ivLe6Inv = BS.map (`xor` 0xff) ivLe6
ivLe7 = BS.drop 56 ivLe

initialChainingFor :: Word8 -> ByteString
initialChainingFor digestByte =
  BS.pack
    [ BS.index ivLe 0 `xor` digestByte
    , BS.index ivLe 1
    , BS.index ivLe 2 `xor` 0x01
    , BS.index ivLe 3 `xor` 0x01
    ]
    <> BS.drop 4 ivLe

initialChaining224, initialChaining256 :: ByteString
initialChaining224 = initialChainingFor 28
initialChaining256 = initialChainingFor 32

-- | 10 sigma rows × 16 message byte offsets (@8 * sigma[row][j]@), 160 bytes.
sigmaOffsets :: ByteString
sigmaOffsets =
  BS.pack $
    (8 *)
      <$> [ 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15
          , 14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3
          , 11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4
          , 7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8
          , 9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13
          , 2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9
          , 12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11
          , 13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10
          , 6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5
          , 10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0
          ]

-- Control type --------------------------------------------------------------------

{- | @Blake2bTraceControlV1@ as its 9-element @PBuiltinList PData@ of fields:
@[version, stage, cursor, total_length, chaining_value, active_block,
active_block_length, working_value, round]@.
-}
newtype PBlake2bControl (s :: S) = PBlake2bControl (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PBlake2bControl)

-- | Zero-copy conversion from a @Constr 0 [9 items]@ datum or redeemer.
pfromControlData :: Term s PData -> Term s PBlake2bControl
pfromControlData d = pcon (PBlake2bControl (pconstrFields d))

-- | Zero-copy conversion to a @Constr 0 [9 items]@ datum or redeemer.
ptoControlData :: Term s PBlake2bControl -> Term s PData
ptoControlData c = pforgetData (pconstrBuiltin # 0 # pto c)

-- Low-level builtins & helpers ----------------------------------------------------

pconsD :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pconsD = phoistAcyclic pconsBuiltin

consAll :: [Term s PData] -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
consAll xs tailList = foldr (\x acc -> pconsD # x # acc) tailList xs

pxorBytes :: Term s (PByteString :--> PByteString :--> PByteString)
pxorBytes = phoistAcyclic $ plam $ \a b -> punsafeBuiltin PLC.XorByteString # pconstant @PBool False # a # b

protateBytes :: Term s (PByteString :--> PInteger :--> PByteString)
protateBytes = punsafeBuiltin PLC.RotateByteString

preplicateByte :: Term s (PInteger :--> PInteger :--> PByteString)
preplicateByte = punsafeBuiltin PLC.ReplicateByte

int :: Term s PData -> Term s PInteger
int d = pasInt # d

bytes :: Term s PData -> Term s PByteString
bytes d = pasByteStr # d

intD :: Integer -> Term s PData
intD = pconstant . PD.I

emptyActiveTail :: Term s (PBuiltinList PData)
emptyActiveTail = pconstant @(PBuiltinList PData) [PD.B "", PD.I 0, PD.B "", PD.I 0]

none :: Term s (PMaybe a)
none = pcon PNothing

someList :: Term s (PBuiltinList PData) -> Term s (PMaybe PBlake2bControl)
someList = pcon . PJust . pcon . PBlake2bControl

provided :: Term s PBool -> Term s (PMaybe a) -> Term s (PMaybe a)
provided cond res = pif cond res none

catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

toLE8 :: Term s PInteger -> Term s PByteString
toLE8 n = pintegerToByteString # pmostSignificantLast # 8 # n

fromLE :: Term s PByteString -> Term s PInteger
fromLE bs = pbyteStringToInteger # pmostSignificantLast # bs

-- Digest width specialisation -----------------------------------------------------

data DigestWidth s = Fixed224 | Fixed256 | Dynamic (Term s PInteger)

initialChaining :: DigestWidth s -> Term s PByteString
initialChaining = \case
  Fixed224 -> pconstant initialChaining224
  Fixed256 -> pconstant initialChaining256
  Dynamic d ->
    pxorBytes
      # pconstant ivLe0
      # toLE8 (pmod # (pconstant 16_842_752 + d) # pconstant wordModulus)
      <> pconstant ivLe1to7

digestLenTerm :: DigestWidth s -> Term s PInteger
digestLenTerm = \case
  Fixed224 -> pconstant digestBytes224
  Fixed256 -> pconstant digestBytes256
  Dynamic d -> d

-- Domain predicate ----------------------------------------------------------------

expectedBlockLen :: Term s PInteger -> Term s PInteger -> Term s PInteger
expectedBlockLen total cursor =
  plet (total - cursor) $ \remBytes -> pif (remBytes #< pconstant blockBytes) remBytes (pconstant blockBytes)

emptyActiveCheck :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
emptyActiveCheck ab abl wv rnd =
  bytes ab #== pconstant ""
    #&& int abl #== 0
    #&& bytes wv #== pconstant ""
    #&& int rnd #== 0

wellFormedWith :: DigestWidth s -> Term s PBlake2bControl -> Term s PBool
wellFormedWith width control =
  pnonEmpty (pto control) $ \f0 r1 ->
    int f0 #== pconstant version
      #&& pnonEmpty r1
        ( \f1 r2 ->
            plet (int f1) $ \st ->
              0 #<= st
                #&& st #<= pconstant stageTerminal
                #&& pnonEmpty r2
                  ( \f2 r3 ->
                      plet (int f2) $ \cu ->
                        0 #<= cu
                          #&& pnonEmpty r3
                            ( \f3 r4 ->
                                plet (int f3) $ \tot ->
                                  0 #< tot
                                    #&& cu #<= tot
                                    #&& pnonEmpty r4
                                      ( \f4 r5 ->
                                          plet (bytes f4) $ \cv ->
                                            plengthBS # cv #== 64
                                              #&& (pif (cu #== 0) (cv #== initialChaining width) (pconstant True))
                                              #&& pfieldsN 4 r5
                                                ( \rest _ -> case rest of
                                                    [ab, abl, wv, rnd] ->
                                                      pif
                                                        (st #== pconstant stageReady)
                                                        (cu #< tot #&& pmod # cu # pconstant blockBytes #== 0 #&& emptyActiveCheck ab abl wv rnd)
                                                        ( pif
                                                            (st #== pconstant stageTerminal)
                                                            (cu #== tot #&& emptyActiveCheck ab abl wv rnd)
                                                            ( cu #< tot
                                                                #&& pmod # cu # pconstant blockBytes #== 0
                                                                #&& plet
                                                                  (bytes ab)
                                                                  ( \abBs ->
                                                                      plengthBS # abBs #== pconstant blockBytes
                                                                        #&& plet
                                                                          (int abl)
                                                                          ( \abLen ->
                                                                              abLen #== expectedBlockLen tot cu
                                                                                #&& pif
                                                                                  (abLen #== pconstant blockBytes)
                                                                                  (pconstant True)
                                                                                  ( plet (pconstant blockBytes - abLen) $ \padLen ->
                                                                                      psliceBS # abLen # padLen # abBs #== preplicateByte # padLen # 0
                                                                                  )
                                                                                #&& plengthBS # bytes wv #== pconstant blockBytes
                                                                                #&& plet
                                                                                  (int rnd)
                                                                                  ( \r ->
                                                                                      pif
                                                                                        (st #== pconstant stageRound)
                                                                                        (0 #<= r #&& r #< pconstant roundCount)
                                                                                        (r #== pconstant roundCount)
                                                                                  )
                                                                          )
                                                                  )
                                                            )
                                                        )
                                                    _ -> perror
                                                )
                                      )
                            )
                  )
        )

-- | @control_is_well_formed(control, digest_bytes)@.
pcontrolIsWellFormed :: Term s (PBlake2bControl :--> PInteger :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \control d -> wellFormedWith (Dynamic d) control

-- | @blake2b_224_trace_v1.control_is_well_formed@.
p224ControlIsWellFormed :: Term s (PBlake2bControl :--> PBool)
p224ControlIsWellFormed = phoistAcyclic $ plam $ \control -> wellFormedWith Fixed224 control

-- | @blake2b_256_trace_v1.control_is_well_formed@.
p256ControlIsWellFormed :: Term s (PBlake2bControl :--> PBool)
p256ControlIsWellFormed = phoistAcyclic $ plam $ \control -> wellFormedWith Fixed256 control

-- Initial control -----------------------------------------------------------------

initialWith :: DigestWidth s -> Term s PInteger -> Term s PBlake2bControl
initialWith width tot =
  pguard (0 #< tot) $
    pcon . PBlake2bControl $
      consAll [intD version, intD stageReady, intD 0, pI tot, pB (initialChaining width)] emptyActiveTail

-- | @initial_control_v1(total_length, digest_bytes)@: fails when @total_length <= 0@.
pinitialControl :: Term s (PInteger :--> PInteger :--> PBlake2bControl)
pinitialControl = phoistAcyclic $ plam $ \tot d -> initialWith (Dynamic d) tot

-- | @blake2b_224_trace_v1.initial_control_v1@.
p224InitialControl :: Term s (PInteger :--> PBlake2bControl)
p224InitialControl = phoistAcyclic $ plam $ \tot -> initialWith Fixed224 tot

-- | @blake2b_256_trace_v1.initial_control_v1@.
p256InitialControl :: Term s (PInteger :--> PBlake2bControl)
p256InitialControl = phoistAcyclic $ plam $ \tot -> initialWith Fixed256 tot

-- Wire encoding & Plutus Data view ------------------------------------------------

pnonNegField :: Term s (PData :--> PByteString)
pnonNegField = phoistAcyclic $ plam $ \d ->
  plet (int d) $ \n ->
    pif (n #< pconstant wordModulus) (pcborUint # n) (pserialiseData # d)

-- | Exact Plutus @serialiseData@ encoding of a 128-byte @ByteArray@: two 64-byte chunks in @0x5f .. 0xff@.
pencodeChunked128 :: Term s (PByteString :--> PByteString)
pencodeChunked128 = phoistAcyclic $ plam $ \bs ->
  catBS [pconstant "\x5f\x58\x40", psliceBS # 0 # 64 # bs, pconstant "\x58\x40", psliceBS # 64 # 64 # bs, pconstant "\xff"]

-- | Encodes a control already known to be well formed.
pencodeCheckedControl :: Term s (PBlake2bControl :--> PByteString)
pencodeCheckedControl = phoistAcyclic $ plam $ \control ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [_, stD, cuD, totD, cvD, abD, ablD, wvD, rndD] ->
      plet (int stD) $ \st ->
        catBS
          [ pconstant "\x89\x01" <> (pconsByte # st # (pnonNegField # cuD))
          , pnonNegField # totD
          , pconstant "\x58\x40" <> bytes cvD
          , pif
              (st #== pconstant stageReady #|| st #== pconstant stageTerminal)
              (pconstant "\x40\x00\x40\x00")
              ( plet (int ablD) $ \abLen ->
                  catBS
                    [ pencodeChunked128 # bytes abD
                    , pif (abLen #<= 23) (pconsByte # abLen # pconstant "") (pconsByte # 0x18 # (pconsByte # abLen # pconstant ""))
                    , pencodeChunked128 # bytes wvD
                    , pconsByte # int rndD # pconstant ""
                    ]
              )
          ]
    _ -> perror

-- | @encode_control_v1(control, digest_bytes)@: fails when not well formed.
pencodeControl :: Term s (PBlake2bControl :--> PInteger :--> PByteString)
pencodeControl = phoistAcyclic $ plam $ \control d ->
  pguard (pcontrolIsWellFormed # control # d) (pencodeCheckedControl # control)

-- | @blake2b_224_trace_v1.encode_control_v1@.
p224EncodeControl :: Term s (PBlake2bControl :--> PByteString)
p224EncodeControl = phoistAcyclic $ plam $ \control ->
  pguard (p224ControlIsWellFormed # control) (pencodeCheckedControl # control)

-- | @blake2b_256_trace_v1.encode_control_v1@.
p256EncodeControl :: Term s (PBlake2bControl :--> PByteString)
p256EncodeControl = phoistAcyclic $ plam $ \control ->
  pguard (p256ControlIsWellFormed # control) (pencodeCheckedControl # control)

{- | @control_data_v1(control)@ (also @blake2b_256_trace_v1.control_data_v1@):
Plutus Data list form with field 0 pinned to @version@ (1), without checking
well-formedness.
-}
pcontrolData :: Term s (PBlake2bControl :--> PData)
pcontrolData = phoistAcyclic $ plam $ \control ->
  pnonEmpty (pto control) $ \_ tail8 -> plistData # (pconsD # intD version # tail8)

-- Wire & Data decoding ------------------------------------------------------------

pcheckList9 :: Term s (PData :--> PBlake2bControl)
pcheckList9 = phoistAcyclic $ plam $ \d ->
  plet (pasList # d) $ \xs ->
    pfieldsN 9 xs $ \_ rest -> pnoMore rest (pcon (PBlake2bControl xs))

-- | @control_from_data_v1(data, digest_bytes)@.
pcontrolFromData :: Term s (PData :--> PInteger :--> PBlake2bControl)
pcontrolFromData = phoistAcyclic $ plam $ \d digestBytes ->
  plet (pcheckList9 # d) $ \control -> pguard (pcontrolIsWellFormed # control # digestBytes) control

-- | @blake2b_224_trace_v1.control_from_data_v1@.
p224ControlFromData :: Term s (PData :--> PBlake2bControl)
p224ControlFromData = phoistAcyclic $ plam $ \d ->
  plet (pcheckList9 # d) $ \control -> pguard (p224ControlIsWellFormed # control) control

-- | @blake2b_256_trace_v1.control_from_data_v1@.
p256ControlFromData :: Term s (PData :--> PBlake2bControl)
p256ControlFromData = phoistAcyclic $ plam $ \d ->
  plet (pcheckList9 # d) $ \control -> pguard (p256ControlIsWellFormed # control) control

-- | Reads a Plutus Data chunked 128-byte string (@5f 58 40 <64B> 58 40 <64B> ff@).
preadChunked128 :: Term s (PByteString :--> PInteger :--> PByteString)
preadChunked128 = phoistAcyclic $ plam $ \bs off ->
  pguard
    ( psliceBS # off # 3 # bs #== pconstant "\x5f\x58\x40"
        #&& psliceBS # (off + 67) # 2 # bs #== pconstant "\x58\x40"
        #&& pbyteAt bs (off + 133) #== 0xff
    )
    (psliceBS # (off + 3) # 64 # bs <> psliceBS # (off + 69) # 64 # bs)

decodeControlWith :: DigestWidth s -> Term s PByteString -> Term s PBlake2bControl
decodeControlWith width bs =
  plet (plengthBS # bs) $ \len ->
    pguard (75 #<= len #&& psliceBS # 0 # 2 # bs #== pconstant "\x89\x01") $
      plet (pbyteAt bs 2) $ \st ->
        pguard (st #<= pconstant stageTerminal) $
          pmatch (preadCanonicalNonNeg # bs # len # 3) $ \(PCborNonNeg afterCursor cu) ->
            pmatch (preadCanonicalNonNeg # bs # len # afterCursor) $ \(PCborNonNeg afterTotal tot) ->
              pguard (0 #< tot #&& cu #<= tot #&& afterTotal + 66 #<= len #&& psliceBS # afterTotal # 2 # bs #== pconstant "\x58\x40") $
                plet (psliceBS # (afterTotal + 2) # 64 # bs) $ \cv ->
                  pguard (pif (cu #== 0) (cv #== initialChaining width) (pconstant True)) $
                    plet (afterTotal + 66) $ \afterCv ->
                      pif
                        (st #== pconstant stageReady #|| st #== pconstant stageTerminal)
                        ( pguard
                            ( afterCv + 4 #== len
                                #&& psliceBS # afterCv # 4 # bs #== pconstant "\x40\x00\x40\x00"
                                #&& pif (st #== pconstant stageReady) (cu #< tot #&& pmod # cu # pconstant blockBytes #== 0) (cu #== tot)
                            )
                            (pcon . PBlake2bControl $ consAll [intD version, pI st, pI cu, pI tot, pB cv] emptyActiveTail)
                        )
                        ( pguard (cu #< tot #&& pmod # cu # pconstant blockBytes #== 0) $
                            plet (expectedBlockLen tot cu) $ \abLen ->
                              plet (abLen #<= 23) $ \shortLen ->
                                pguard (afterCv + pif shortLen 270 271 #== len) $
                                  plet (preadChunked128 # bs # afterCv) $ \ab ->
                                    pguard
                                      ( pif
                                          (abLen #== pconstant blockBytes)
                                          (pconstant True)
                                          ( plet (pconstant blockBytes - abLen) $ \padLen ->
                                              psliceBS # abLen # padLen # ab #== preplicateByte # padLen # 0
                                          )
                                      )
                                      $ plet (afterCv + 134)
                                      $ \lenOff ->
                                        pguard
                                          ( pif
                                              shortLen
                                              (pbyteAt bs lenOff #== abLen)
                                              (pbyteAt bs lenOff #== 0x18 #&& pbyteAt bs (lenOff + 1) #== abLen)
                                          )
                                          $ plet (pif shortLen (lenOff + 1) (lenOff + 2))
                                          $ \workOff ->
                                            plet (preadChunked128 # bs # workOff) $ \wv ->
                                              plet (pbyteAt bs (workOff + 134)) $ \rnd ->
                                                pguard (pif (st #== pconstant stageRound) (rnd #< pconstant roundCount) (rnd #== pconstant roundCount)) $
                                                  pcon . PBlake2bControl $
                                                    consAll
                                                      [intD version, pI st, pI cu, pI tot, pB cv, pB ab, pI abLen, pB wv, pI rnd]
                                                      (pcon PNil)
                        )

-- | @decode_control_v1(control_cbor, digest_bytes)@.
pdecodeControl :: Term s (PByteString :--> PInteger :--> PBlake2bControl)
pdecodeControl = phoistAcyclic $ plam $ \bs d -> decodeControlWith (Dynamic d) bs

-- | @blake2b_224_trace_v1.decode_control_v1@.
p224DecodeControl :: Term s (PByteString :--> PBlake2bControl)
p224DecodeControl = phoistAcyclic $ plam $ \bs -> decodeControlWith Fixed224 bs

-- | @blake2b_256_trace_v1.decode_control_v1@.
p256DecodeControl :: Term s (PByteString :--> PBlake2bControl)
p256DecodeControl = phoistAcyclic $ plam $ \bs -> decodeControlWith Fixed256 bs

-- Blake2b-512 compression steps ---------------------------------------------------

-- | Initializes the 128-byte working value from @chaining_value@, counter, and final flag.
pinitWorkingValue :: Term s (PByteString :--> PInteger :--> PBool :--> PByteString)
pinitWorkingValue = phoistAcyclic $ plam $ \cv bytesCompressed isFinal ->
  catBS
    [ cv
    , pconstant ivLe0to3
    , pif
        (bytesCompressed #< pconstant wordModulus)
        ((pxorBytes # pconstant ivLe4 # toLE8 bytesCompressed) <> pconstant ivLe5)
        ( (pxorBytes # pconstant ivLe4 # toLE8 (pmod # bytesCompressed # pconstant wordModulus))
            <> (pxorBytes # pconstant ivLe5 # toLE8 (pmod # (pdiv # bytesCompressed # pconstant wordModulus) # pconstant wordModulus))
        )
    , pif isFinal (pconstant ivLe6Inv) (pconstant ivLe6)
    , pconstant ivLe7
    ]

add64_2 :: Term s PInteger -> Term s PInteger -> Term s PInteger
add64_2 x y = plet (x + y) $ \s -> pif (s #< pconstant wordModulus) s (s - pconstant wordModulus)

add64_3 :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
add64_3 x y z =
  plet (x + y + z) $ \s ->
    pif
      (s #< pconstant wordModulus)
      s
      (plet (s - pconstant wordModulus) $ \s' -> pif (s' #< pconstant wordModulus) s' (s' - pconstant wordModulus))

rotr63 :: Term s PInteger -> Term s PInteger
rotr63 w = pif (w #< pconstant halfWord) (w + w) (w + w - pconstant wordMask)

-- | Output of one Blake2b G mix: integers and 8-byte little-endian encodings.
data PMixOut (s :: S)
  = PMixOut
      (Term s PInteger)
      (Term s PByteString)
      (Term s PInteger)
      (Term s PByteString)
      (Term s PInteger)
      (Term s PByteString)
      (Term s PByteString)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PMixOut instance PlutusType PMixOut

pmix :: Term s (PInteger :--> PInteger :--> PByteString :--> PInteger :--> PByteString :--> PInteger :--> PInteger :--> PMixOut)
pmix = phoistAcyclic $ plam $ \a b bBs c dBs x y ->
  plet (add64_3 a b x) $ \a1 ->
    plet (protateBytes # (pxorBytes # dBs # toLE8 a1) # 32) $ \d1Bs ->
      plet (add64_2 c (fromLE d1Bs)) $ \c1 ->
        plet (protateBytes # (pxorBytes # bBs # toLE8 c1) # 24) $ \b1Bs ->
          plet (add64_3 a1 (fromLE b1Bs) y) $ \a2 ->
            plet (toLE8 a2) $ \a2Bs ->
              plet (protateBytes # (pxorBytes # d1Bs # a2Bs) # 16) $ \d2Bs ->
                plet (add64_2 c1 (fromLE d2Bs)) $ \c2 ->
                  plet (toLE8 c2) $ \c2Bs ->
                    plet (rotr63 (fromLE (pxorBytes # b1Bs # c2Bs))) $ \b2 ->
                      pcon (PMixOut a2 a2Bs b2 (toLE8 b2) c2 c2Bs d2Bs)

pmsgWord :: Term s (PByteString :--> PInteger :--> PInteger)
pmsgWord = phoistAcyclic $ plam $ \message idx ->
  fromLE (psliceBS # pbyteAt (pconstant sigmaOffsets) idx # 8 # message)

-- | One full Blake2b-512 compression round (4 column mixes + 4 diagonal mixes).
papplyRound :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
papplyRound = phoistAcyclic $ plam $ \w message rnd ->
  plet (pif (rnd #< 10) (rnd * 16) ((rnd - 10) * 16)) $ \rowOff ->
    let m j = pmsgWord # message # (rowOff + pconstant j)
        wordAt off = fromLE (psliceBS # pconstant off # 8 # w)
        sliceAt off = psliceBS # pconstant off # 8 # w
     in plet (sliceAt 32) $ \v4Bs ->
          plet (sliceAt 40) $ \v5Bs ->
            plet (sliceAt 48) $ \v6Bs ->
              plet (sliceAt 56) $ \v7Bs ->
                pmatch (pmix # wordAt 0 # fromLE v4Bs # v4Bs # wordAt 64 # sliceAt 96 # m 0 # m 1) $ \(PMixOut a0 _ b0 b0Bs c0 _ d0Bs) ->
                  pmatch (pmix # wordAt 8 # fromLE v5Bs # v5Bs # wordAt 72 # sliceAt 104 # m 2 # m 3) $ \(PMixOut a1 _ b1 b1Bs c1 _ d1Bs) ->
                    pmatch (pmix # wordAt 16 # fromLE v6Bs # v6Bs # wordAt 80 # sliceAt 112 # m 4 # m 5) $ \(PMixOut a2 _ b2 b2Bs c2 _ d2Bs) ->
                      pmatch (pmix # wordAt 24 # fromLE v7Bs # v7Bs # wordAt 88 # sliceAt 120 # m 6 # m 7) $ \(PMixOut a3 _ b3 b3Bs c3 _ d3Bs) ->
                        pmatch (pmix # a0 # b1 # b1Bs # c2 # d3Bs # m 8 # m 9) $ \(PMixOut _ w0 _ w5 _ w10 w15) ->
                          pmatch (pmix # a1 # b2 # b2Bs # c3 # d0Bs # m 10 # m 11) $ \(PMixOut _ w1 _ w6 _ w11 w12) ->
                            pmatch (pmix # a2 # b3 # b3Bs # c0 # d1Bs # m 12 # m 13) $ \(PMixOut _ w2 _ w7 _ w8 w13) ->
                              pmatch (pmix # a3 # b0 # b0Bs # c1 # d2Bs # m 14 # m 15) $ \(PMixOut _ w3 _ w4 _ w9 w14) ->
                                catBS [w0, w1, w2, w3, w4, w5, w6, w7, w8, w9, w10, w11, w12, w13, w14, w15]

-- | Folds the 128-byte working value back into the 64-byte chaining value in two XORs.
pfoldChainingValue :: Term s (PByteString :--> PByteString :--> PByteString)
pfoldChainingValue = phoistAcyclic $ plam $ \cv w ->
  pxorBytes # cv # (pxorBytes # (psliceBS # 0 # 64 # w) # (psliceBS # 64 # 64 # w))

-- | Advances a control already known to be well formed.
pstepChecked :: Term s (PBlake2bControl :--> PData :--> PMaybe PBlake2bControl)
pstepChecked = phoistAcyclic $ plam $ \control blockOpt ->
  pfieldsN 9 (pto control) $ \fs _ -> case fs of
    [vD, stD, cuD, totD, cvD, abD, ablD, wvD, rndD] ->
      plet (int stD) $ \st ->
        pconstr blockOpt $ \optTag optFields ->
          pif
            (st #== pconstant stageReady)
            ( provided (optTag #== 0) $
                pnonEmpty optFields $ \blkD _ ->
                  plet (bytes blkD) $ \blk ->
                    plet (int cuD) $ \cu ->
                      plet (int totD) $ \tot ->
                        plet (expectedBlockLen tot cu) $ \expectedLen ->
                          provided (plengthBS # blk #== expectedLen) $
                            plet (cu + expectedLen) $ \compressed ->
                              plet (blk <> preplicateByte # (pconstant blockBytes - expectedLen) # 0) $ \padded ->
                                someList $
                                  consAll
                                    [ vD
                                    , intD stageRound
                                    , cuD
                                    , totD
                                    , cvD
                                    , pB padded
                                    , pI expectedLen
                                    , pB (pinitWorkingValue # bytes cvD # compressed # (compressed #== tot))
                                    , intD 0
                                    ]
                                    (pcon PNil)
            )
            ( provided (optTag #== 1) $
                pif
                  (st #== pconstant stageRound)
                  ( plet (int rndD) $ \rnd ->
                      plet (rnd + 1) $ \nextRnd ->
                        someList $
                          consAll
                            [ vD
                            , pif (nextRnd #== pconstant roundCount) (intD stageFinish) (intD stageRound)
                            , cuD
                            , totD
                            , cvD
                            , abD
                            , ablD
                            , pB (papplyRound # bytes wvD # bytes abD # rnd)
                            , pI nextRnd
                            ]
                            (pcon PNil)
                  )
                  ( provided (st #== pconstant stageFinish) $
                      plet (int cuD + int ablD) $ \nextCu ->
                        someList $
                          consAll
                            [ vD
                            , pif (nextCu #== int totD) (intD stageTerminal) (intD stageReady)
                            , pI nextCu
                            , totD
                            , pB (pfoldChainingValue # bytes cvD # bytes wvD)
                            ]
                            emptyActiveTail
                  )
            )
    _ -> perror

-- | @step_v1(control, block, digest_bytes)@: @block@ is the @Data@ of @Option<ByteArray>@.
pstep :: Term s (PBlake2bControl :--> PData :--> PInteger :--> PMaybe PBlake2bControl)
pstep = phoistAcyclic $ plam $ \control blockOpt d ->
  provided (pcontrolIsWellFormed # control # d) (pstepChecked # control # blockOpt)

-- | @blake2b_224_trace_v1.step_v1@ specialised to @stageReady@ with @Some(block)@,
-- omitting @papplyRound@ and @pfoldChainingValue@ so block-loading validators
-- do not link the 12-round compression engine.
p224LoadBlock :: Term s (PBlake2bControl :--> PByteString :--> PMaybe PBlake2bControl)
p224LoadBlock = phoistAcyclic $ plam $ \control blk ->
  provided (p224ControlIsWellFormed # control) $
    pfieldsN 5 (pto control) $ \fs _ -> case fs of
      [vD, stD, cuD, totD, cvD] ->
        provided (int stD #== pconstant stageReady) $
          plet (int cuD) $ \cu ->
            plet (int totD) $ \tot ->
              plet (expectedBlockLen tot cu) $ \expectedLen ->
                provided (plengthBS # blk #== expectedLen) $
                  plet (cu + expectedLen) $ \compressed ->
                    plet (blk <> preplicateByte # (pconstant blockBytes - expectedLen) # 0) $ \padded ->
                      someList $
                        consAll
                          [ vD
                          , intD stageRound
                          , cuD
                          , totD
                          , cvD
                          , pB padded
                          , pI expectedLen
                          , pB (pinitWorkingValue # bytes cvD # compressed # (compressed #== tot))
                          , intD 0
                          ]
                          (pcon PNil)
      _ -> perror

-- | @blake2b_224_trace_v1.step_v1@.
p224Step :: Term s (PBlake2bControl :--> PData :--> PMaybe PBlake2bControl)
p224Step = phoistAcyclic $ plam $ \control blockOpt ->
  provided (p224ControlIsWellFormed # control) (pstepChecked # control # blockOpt)

-- | @blake2b_256_trace_v1.step_v1@.
p256Step :: Term s (PBlake2bControl :--> PData :--> PMaybe PBlake2bControl)
p256Step = phoistAcyclic $ plam $ \control blockOpt ->
  provided (p256ControlIsWellFormed # control) (pstepChecked # control # blockOpt)

-- Digest extraction ---------------------------------------------------------------

digestWith :: DigestWidth s -> Term s PBool -> Term s PBlake2bControl -> Term s (PMaybe PByteString)
digestWith width wf control =
  provided wf $
    pfieldsN 5 (pto control) $ \fs _ -> case fs of
      [_, stD, _, _, cvD] ->
        provided (int stD #== pconstant stageTerminal) $
          pcon (PJust (psliceBS # 0 # digestLenTerm width # bytes cvD))
      _ -> perror

-- | @digest_v1(control, digest_bytes)@.
pdigest :: Term s (PBlake2bControl :--> PInteger :--> PMaybe PByteString)
pdigest = phoistAcyclic $ plam $ \control d ->
  digestWith (Dynamic d) (pcontrolIsWellFormed # control # d) control

-- | @blake2b_224_trace_v1.digest_v1@.
p224Digest :: Term s (PBlake2bControl :--> PMaybe PByteString)
p224Digest = phoistAcyclic $ plam $ \control ->
  digestWith Fixed224 (p224ControlIsWellFormed # control) control

-- | @blake2b_256_trace_v1.digest_v1@.
p256Digest :: Term s (PBlake2bControl :--> PMaybe PByteString)
p256Digest = phoistAcyclic $ plam $ \control ->
  digestWith Fixed256 (p256ControlIsWellFormed # control) control

-- Multi-block resumable Blake2b-256 compression -----------------------------------

papply12Rounds :: Term s (PByteString :--> PInteger :--> PByteString :--> PByteString)
papply12Rounds = phoistAcyclic $ plam $ \block ->
  pfix $ \self -> plam $ \rnd w ->
    pif (rnd #== pconstant roundCount) w (self # (rnd + 1) # (papplyRound # w # block # rnd))

pcompress128 :: Term s (PByteString :--> PByteString :--> PInteger :--> PBool :--> PByteString)
pcompress128 = phoistAcyclic $ plam $ \cv block compressed isFinal ->
  pfoldChainingValue # cv # (papply12Rounds # block # pconstant @PInteger 0 # (pinitWorkingValue # cv # compressed # isFinal))

pblake2b256CompressBlocksPair ::
  Term s (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PPair PByteString PInteger)
pblake2b256CompressBlocksPair = phoistAcyclic $ plam $ \cv0 cur0 totalLen batch ->
  plet (plengthBS # batch) $ \batchLen ->
    pguard
      ( plengthBS # cv0 #== 64
          #&& 0 #<= cur0
          #&& cur0 #< totalLen
          #&& pmod # cur0 # pconstant blockBytes #== 0
          #&& 0 #< batchLen
          #&& cur0 + batchLen #<= totalLen
      )
      $ let go = pfix $ \self -> plam $ \off cur cv ->
              pif
                (off #== batchLen)
                (pcon (PPair cv cur))
                ( plet (cur + pconstant blockBytes) $ \nextFull ->
                    pif
                      (nextFull #< totalLen)
                      ( pguard (pconstant blockBytes #<= batchLen - off) $
                          plet (pcompress128 # cv # (psliceBS # off # pconstant blockBytes # batch) # nextFull # pconstant False) $ \cv' ->
                            self # (off + pconstant blockBytes) # nextFull # cv'
                      )
                      ( plet (batchLen - off) $ \remBytes ->
                          pguard (cur + remBytes #== totalLen) $
                            plet (psliceBS # off # remBytes # batch <> preplicateByte # (pconstant blockBytes - remBytes) # 0) $ \padded ->
                              pcon (PPair (pcompress128 # cv # padded # totalLen # pconstant True) totalLen)
                      )
                )
         in go # pconstant @PInteger 0 # cur0 # cv0

{- | Multi-block Blake2b-256 compression loop for resumable preimage proofs.
Validates @plengthBS cv0 == 64@, @0 <= cur0 < totalLen@, @cur0 mod 128 == 0@,
@0 < plengthBS batch@, and @cur0 + plengthBS batch <= totalLen@, then compresses
each 128-byte block in @batch@ (zero-padding a non-empty final block of
@1..128@ bytes with @isFinal = True@ iff @cur + remBytes == totalLen@) and
passes @(nextCv, nextCursor)@ to the continuation.
-}
pblake2b256CompressBlocks ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  (Term s PByteString -> Term s PInteger -> Term s r) ->
  Term s r
pblake2b256CompressBlocks cv0 cur0 totalLen batch k =
  pmatch (pblake2b256CompressBlocksPair # cv0 # cur0 # totalLen # batch) $ \(PPair nextCv nextCur) ->
    k nextCv nextCur
