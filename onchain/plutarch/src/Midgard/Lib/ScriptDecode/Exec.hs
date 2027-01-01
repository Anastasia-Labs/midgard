{- | The machine core of @onchain/aiken/lib/midgard/script-decode-v1.ak@ that
every class stepper shares: the decode environment, the bit reader, the frame
stack and its root, and the segment runner (@segment@ with @run_class@,
@open_reveals@, @stack_root_of@, @machine_of@).

A segment opens the revealed frames against the machine's stack root, runs
ticks of one class while fuel lasts, and writes the machine it stops at. A
class supplies one 'Tick': given the control's index and fields it either
moves to a next state ('next'), stops the segment where it is (@None@ in the
Aiken source: a control of another class, or a frame the step has not been
shown), or finishes at a state of its own ('finish', for a refusal).

The machine, its control and its frames are read by position: in a Walk
every machine a staker steps is reachable (C4, @docs/cross-validator-facts.md@).
-}
module Midgard.Lib.ScriptDecode.Exec (
  -- * Environment
  Env (..),
  penv,

  -- * Execution state
  Part (..),
  NoPart (..),
  Carry (..),
  (:*:) (..),
  Ex (..),
  K (..),
  Tick,
  psegment,
  prunTicks,
  pmachineOfEx,
  ppush,
  ppop,
  prefuse,

  -- * Bits
  pindexByte,
  ppow2,
  paligned,
  pread8,
  preadBits,
  phave,
  pbitLength8,
  pnextSetBit,

  -- * Data
  pI,
  pB,
  pbool,
  pboolOf,
  pfalse,
  ptrue,
  pconstrD,
  pmkPair,
  pcountSetBits,
  pzigzag,

  -- * Frame constructor indices, @Frame@
  frameDelay,
  frameLambda,
  frameForce,
  frameApplyFunction,
  frameApplyArgument,
  frameCaseScrutinee,
  frameConstrFields,
  frameCaseBranches,
  frameTermChild,
  frameConstant,
  frameValueList,
  frameValueItem,
  frameValuePairFirst,
  frameValuePairSecond,
  frameAssetOuter,
  frameAssetInner,
  framePairEntry,
  frameDataRoot,
  frameDataList,
  frameDataMap,
  frameValueRun,

  -- * Refusal classes
  classCborTrailingBytes,
  classFlatTruncated,
  classFlatBadPadding,
  classUnknownTermTag,
  classConstrCaseBeforeV110,
  classUnavailableBuiltin,
  classConstrFieldsOverLimit,
  classWordOverflow,
  classUnknownConstantType,
  classConstantTypeTooLarge,
  classBlsConstant,
  classInvalidUtf8,
  classInvalidData,
  classNonCanonicalValue,
) where

import Data.ByteString qualified as BS
import Midgard.Lib.Data (pats, pcaseList, pconsPair, pconstr, pconstrFields, pconstrOf, pguard, pnilPairs, punpair)
import Midgard.Lib.ScriptDecode.Machine (
  controlRefused,
  machineBinders,
  machineConstrCaseDepth,
  machineControl,
  machineCursor,
  machineOpenTerm,
  machineStackRoot,
  machineVersion,
  stackDomain,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Data.Kind (Type)
import Plutarch.Internal.Term (plam')
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as PD

-- Refusal classes -------------------------------------------------------------

classCborTrailingBytes, classFlatTruncated, classFlatBadPadding, classUnknownTermTag, classConstrCaseBeforeV110, classUnavailableBuiltin :: Integer
classCborTrailingBytes = 2
classFlatTruncated = 3
classFlatBadPadding = 4
classUnknownTermTag = 6
classConstrCaseBeforeV110 = 7
classUnavailableBuiltin = 8

classConstrFieldsOverLimit, classWordOverflow, classUnknownConstantType, classConstantTypeTooLarge, classBlsConstant, classInvalidUtf8, classInvalidData, classNonCanonicalValue :: Integer
classConstrFieldsOverLimit = 9
classWordOverflow = 10
classUnknownConstantType = 12
classConstantTypeTooLarge = 13
classBlsConstant = 14
classInvalidUtf8 = 15
classInvalidData = 16
classNonCanonicalValue = 17

-- Frames ----------------------------------------------------------------------

frameDelay, frameLambda, frameForce, frameApplyFunction, frameApplyArgument, frameCaseScrutinee, frameConstrFields :: Integer
frameDelay = 0
frameLambda = 1
frameForce = 2
frameApplyFunction = 3
frameApplyArgument = 4
frameCaseScrutinee = 5
frameConstrFields = 6

frameCaseBranches, frameTermChild, frameConstant, frameValueList, frameValueItem, frameValuePairFirst, frameValuePairSecond :: Integer
frameCaseBranches = 7
frameTermChild = 8
frameConstant = 9
frameValueList = 10
frameValueItem = 11
frameValuePairFirst = 12
frameValuePairSecond = 13

frameAssetOuter, frameAssetInner, framePairEntry, frameDataRoot, frameDataList, frameDataMap, frameValueRun :: Integer
frameAssetOuter = 14
frameAssetInner = 15
framePairEntry = 16
frameDataRoot = 17
frameDataList = 18
frameDataMap = 19
frameValueRun = 20

-- Data ------------------------------------------------------------------------

pI :: Term s PInteger -> Term s PData
pI n = punsafeBuiltin PLC.IData # n

pB :: Term s PByteString -> Term s PData
pB b = punsafeBuiltin PLC.BData # b

pfalse, ptrue :: Term s PData
pfalse = pconstant (PD.Constr 0 [])
ptrue = pconstant (PD.Constr 1 [])

-- | An Aiken @Bool@ as @Data@.
pbool :: Term s PBool -> Term s PData
pbool b = pif b ptrue pfalse

-- | An Aiken @Bool@ read from @Data@: constructor 1 is @True@.
pboolOf :: Term s PData -> Term s PBool
pboolOf d = pconstr d $ \tag _ -> tag #== 1

-- | @Constr tag fields@ from a list already built.
pconstrD :: Integer -> Term s (PBuiltinList PData) -> Term s PData
pconstrD tag fields = pforgetData (pconstrBuiltin # pconstant tag # fields)

pmkPair :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPair = punsafeBuiltin PLC.MkPairData

pcountSetBits :: Term s (PByteString :--> PInteger)
pcountSetBits = punsafeBuiltin PLC.CountSetBits

-- | @zigzag@: decodes a Flat zigzag-encoded natural into a signed integer.
pzigzag :: Term s PInteger -> Term s PInteger
pzigzag z = plet (pdiv # z # 2) $ \half -> pif (pmod # z # 2 #== 0) half (negate half - 1)

-- Environment -----------------------------------------------------------------

{- | @DecodeEnv@: the Flat bytes followed by one zero byte, their length in
bytes and bits, the bit offset of the Flat bytes in the script, and whether
bytes follow the CBOR byte string.
-}
data Env s = Env
  { window :: Term s PByteString
  , flatLength :: Term s PInteger
  , flatBits :: Term s PInteger
  , baseBits :: Term s PInteger
  , trailing :: Term s PBool
  }

-- | @decode_env_at_v1(script_bytes, flat_start, flat_length, byte_length)@.
penv :: Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> (Env s -> Term s r) -> Term s r
penv bytes flatStart len byteLength k =
  plet (psliceBS # flatStart # len # bytes <> pconstant (BS.singleton 0)) $ \window ->
    plet (8 * len) $ \flatBits ->
      plet (8 * flatStart) $ \baseBits ->
        plet (flatStart + len #< byteLength) $ \trailing ->
          k Env {window, flatLength = len, flatBits, baseBits, trailing}

-- Bits ------------------------------------------------------------------------

-- | The byte at an index, as an integer.
pindexByte :: Term s (PByteString :--> PInteger :--> PInteger)
pindexByte = punsafeBuiltin PLC.IndexByteString

-- | @pow2_small@: @2^e@ for @0 <= e <= 16@.
ppow2 :: Term s (PInteger :--> PInteger)
ppow2 = phoistAcyclic $ plam $ \e ->
  pif
    (e #< 8)
    (pindexByte # table # e)
    (pif (e #< 16) (256 * (pindexByte # table # (e - 8))) 65536)
  where
    table = pconstant (BS.pack [1, 2, 4, 8, 16, 32, 64, 128])

-- | @shiftByteString@: the bits moved towards the first byte, zeros filled in.
pshiftBytes :: Term s (PByteString :--> PInteger :--> PByteString)
pshiftBytes = punsafeBuiltin PLC.ShiftByteString

{- | @count@ bytes of the window from bit @position@: byte @i@ holds the 8
bits at @position + 8 * i@. Bytes past the window read as zero.
-}
paligned :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString)
paligned = phoistAcyclic $ plam $ \window position count ->
  pshiftBytes # (psliceBS # (pdiv # position # 8) # (count + 1) # window) # (pmod # position # 8)

-- | The 8 bits from bit @position@, first bit most significant.
pread8 :: Term s (PByteString :--> PInteger :--> PInteger)
pread8 = phoistAcyclic $ plam $ \window position -> pindexByte # (paligned # window # position # 1) # 0

{- | @read_bits(window, position, width)@ for a width of 1 to 8 known here:
the top @width@ of the 8 bits from @position@.
-}
preadBits :: Integer -> Term s PByteString -> Term s PInteger -> Term s PInteger
preadBits width window position
  | width == 8 = pread8 # window # position
  | otherwise = pdiv # (pread8 # window # position) # pconstant (2 ^ (8 - width))

-- | @have@: whether @width@ bits from @position@ lie in the Flat bytes.
phave :: Env s -> Term s PInteger -> Term s PInteger -> Term s PBool
phave env position width = position + width #<= env.flatBits

-- | @bit_length8@: the significant bits of a byte.
pbitLength8 :: Term s (PInteger :--> PInteger)
pbitLength8 = phoistAcyclic $ plam $ \b ->
  pif
    (16 #<= b)
    (pif (64 #<= b) (pif (128 #<= b) 8 7) (pif (32 #<= b) 6 5))
    (pif (4 #<= b) (pif (8 #<= b) 4 3) (pif (2 #<= b) 2 (pif (1 #<= b) 1 0)))

{- | @next_set_bit@: the position of the first set bit at or after @position@
in the first @flat_length@ bytes of the window, or -1 for @None@.
-}
pnextSetBit :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pnextSetBit = phoistAcyclic $ plam $ \window position len ->
  plet (pdiv # position # 8) $ \index ->
    pif (len #<= index) (-1) $
      plet (pmod # (pindexByte # window # index) # (ppow2 # (8 - pmod # position # 8))) $ \masked ->
        pif
          (0 #< masked)
          (index * 8 + 8 - pbitLength8 # masked)
          ( plet (pfirstNonzero # window # (index + 1) # len) $ \found ->
              pif (found #< 0) (-1) (found * 8 + 8 - pbitLength8 # (pindexByte # window # found))
          )

-- | @first_nonzero_byte@ with @search_nonzero@, -1 for @None@.
pfirstNonzero :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pfirstNonzero = phoistAcyclic $ plam $ \window low high ->
  pif (high #<= low) (-1) $
    pif (0 #< pindexByte # window # low) low $
      pif (pcountSetBits # (psliceBS # low # (high - low) # window) #== 0) (-1) $
        ( pfix $ \search -> plam $ \lo hi ->
            pif (hi - lo #== 1) lo $
              plet (pdiv # (lo + hi) # 2) $ \middle ->
                pif
                  (0 #< pcountSetBits # (psliceBS # lo # (middle - lo) # window))
                  (search # lo # middle)
                  (search # middle # hi)
        )
          # low
          # high

-- Execution state -------------------------------------------------------------

{- | What a class carries from tick to tick beside the machine. In the Aiken
source the list and fold classes keep their compiled decoders in a closure
@run_list@ and @run_fold@ pass along; here they ride in the loop as arguments
whose number and types the part's instance fixes. 'NoPart' adds none, so the
term and bytes classes pay nothing for it.
-}
class Part p where
  -- | The loop's type after its fixed arguments.
  type Carried p (r :: S -> Type) :: S -> Type

  -- | The loop body as a function of the part's arguments.
  pabsPart :: (p s -> Term s r) -> Term s (Carried p r)

  -- | The loop applied to a part.
  pappPart :: Term s (Carried p r) -> p s -> Term s r

-- | No part.
data NoPart (s :: S) = NoPart

instance Part NoPart where
  type Carried NoPart r = r
  pabsPart f = f NoPart
  pappPart t _ = t

-- | One term of the part.
newtype Carry (a :: S -> Type) (s :: S) = Carry (Term s a)

instance Part (Carry a) where
  type Carried (Carry a) r = a :--> r
  pabsPart f = plam' $ \x -> f (Carry x)
  pappPart t (Carry x) = t # x

-- | Two parts side by side.
data (p :*: q) (s :: S) = p s :*: q s

instance (Part p, Part q) => Part (p :*: q) where
  type Carried (p :*: q) r = Carried p (Carried q r)
  pabsPart f = pabsPart $ \x -> pabsPart $ \y -> f (x :*: y)
  pappPart t (x :*: y) = pappPart (pappPart t x) y

{- | @Exec@. @mem@ holds the frames this segment pushed, top first;
@revealed@ the revealed frames not yet popped, each with the root of the
stack below it; @hashed@ the root of everything below @mem@. @open@ is the
machine's open-term flag as @Data@. @part@ is the class's own part.
-}
data Ex p s = Ex
  { cursor :: Term s PInteger
  , version :: Term s PInteger
  , binders :: Term s PInteger
  , depth :: Term s PInteger
  , open :: Term s PData
  , mem :: Term s (PBuiltinList PData)
  , revealed :: Term s (PBuiltinList (PBuiltinPair PData PData))
  , hashed :: Term s PByteString
  , control :: Term s PData
  , part :: p s
  }

{- | What a tick does next: tick again from a state, or end the segment at one.
@go cursor control@ ticks again from the tick's own state at a new cursor and
control; @refuse class position@ ends at that state refused.
-}
data K p s = K
  { next :: Ex p s -> Term s PData
  , finish :: Ex p s -> Term s PData
  , go :: Term s PInteger -> Term s PData -> Term s PData
  , refuse :: Term s PInteger -> Term s PInteger -> Term s PData
  }

{- | One tick of a class: the state, its control's index and fields. A tick
that takes no step (@None@) is @finish@ of the state it was given.
-}
type Tick p s = Env s -> K p s -> Ex p s -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData

ppush :: Ex p s -> Term s PData -> Ex p s
ppush ex frame = ex {mem = pconsBuiltin # frame # ex.mem}

{- | @pop@: the top frame and the state without it, from the pushed frames
first and then the revealed ones; @none@ when neither holds one.
-}
ppop :: Ex p s -> Term s PData -> (Term s PData -> Ex p s -> Term s PData) -> Term s PData
ppop ex none some =
  plet (plam $ \frame m r h -> some frame ex {mem = m, revealed = r, hashed = h}) $ \k ->
    pcaseList
      ex.mem
      ( pcaseList ex.revealed none $ \p rest ->
          punpair p $ \frame below -> k # frame # ex.mem # rest # (pasByteStr # below)
      )
      (\frame rest -> k # frame # rest # ex.revealed # ex.hashed)

-- | @refuse@ of a state other than the tick's own: refused with @class@ at bit @position@.
prefuse :: Env s -> K p s -> Ex p s -> Integer -> Term s PInteger -> Term s PData
prefuse env k ex cls position = k.finish ex {control = prefused env (pconstant cls) position}

-- | @CRefused { class, offset }@ at bit @position@ of the Flat bytes.
prefused :: Env s -> Term s PInteger -> Term s PInteger -> Term s PData
prefused env cls position = pconstrOf controlRefused [pI cls, pI (env.baseBits + position)]

-- | @push_stack_root@: @blake2b_256(stack_domain ++ cbor(frame) ++ below)@.
ppushRoot :: Term s (PData :--> PByteString :--> PByteString)
ppushRoot = phoistAcyclic $ plam $ \frame below ->
  pblake2b_256 # (pconstant stackDomain <> pserialiseData # frame <> below)

-- | @stack_root_of(frames, base)@.
pstackRootOf :: Term s (PBuiltinList PData :--> PByteString :--> PByteString)
pstackRootOf = phoistAcyclic $ pfix $ \self -> plam $ \frames base ->
  pcaseList frames base $ \frame rest -> ppushRoot # frame # (self # rest # base)

{- | @open_reveals(frames, base)@ in CPS: passes the opened stack root and the
list pairing each revealed frame with the root below it, threading the root
directly as 'PByteString' with no dummy head pair or @unBData@ round-trip.
-}
popenReveals ::
  Term
    s
    ( PBuiltinList PData
        :--> PByteString
        :--> (PByteString :--> PBuiltinList (PBuiltinPair PData PData) :--> r)
        :--> r
    )
popenReveals = phoistAcyclic $ plam $ \frames base k ->
  ( pfix $ \self -> plam $ \fs kont ->
      pcaseList fs (kont # base # pnilPairs) $ \frame rest ->
        self # rest #$ plam $ \below opened ->
          kont # (ppushRoot # frame # below) # (pconsPair # (pmkPair # frame # pB below) # opened)
  )
    # frames
    # k

-- | @machine_of(done, stack_root_of(done.mem, done.hashed))@ as @Data@.
pmachineOf :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PData :--> PBuiltinList PData :--> PByteString :--> PData :--> PData)
pmachineOf = phoistAcyclic $ plam $ \c v b d o m h ctl ->
  pconstrOf 0 [pI c, pI v, pI b, pI d, o, pB (pstackRootOf # m # h), ctl]

{- | @segment@ with @run_class@: the machine a class reaches from @machine@,
revealing @reveals@ (top first) over the root @base@, in up to @fuel@ ticks.
The revealed frames must open to the machine's stack root.
-}
psegment :: Tick NoPart s -> Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
psegment tick = prunTicks tick pmachineOfEx NoPart

-- | The machine a state stands for.
pmachineOfEx :: Ex p s -> Term s PData
pmachineOfEx ex = pmachineOf # ex.cursor # ex.version # ex.binders # ex.depth # ex.open # ex.mem # ex.hashed # ex.control

{- | 'psegment' for a class carrying a part, from its initial value, with the
state it ends at given to @done@ (which a prover's view also reads the frames
from).
-}
prunTicks :: Part p => Tick p s -> (Ex p s -> Term s PData) -> p s -> Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
prunTicks tick done initial env machine reveals base fuel =
  pats [machineCursor, machineVersion, machineBinders, machineConstrCaseDepth, machineOpenTerm, machineStackRoot, machineControl] (pconstrFields machine) $ \case
    [cursorD, versionD, bindersD, depthD, openD, rootD, controlD] ->
      popenReveals # reveals # base #$ plam $ \opened revealed ->
        plet (pasByteStr # rootD) $ \root ->
          pguard (opened #== root) $
            pappPart (loop # fuel # (pasInt # cursorD) # (pasInt # versionD) # (pasInt # bindersD) # (pasInt # depthD) # openD # pcon PNil # revealed # root # controlD) initial
    _ -> perror
  where
    loop = pfix $ \self -> plam $ \fuel c v b d o m r h ctl -> pabsPart $ \part ->
      let ex = Ex c v b d o m r h ctl part
          next e = pappPart (self # (fuel - 1) # e.cursor # e.version # e.binders # e.depth # e.open # e.mem # e.revealed # e.hashed # e.control) e.part
       in pif (fuel #<= 0) (done ex) $
            -- One closure each for the two continuations most sites take,
            -- so a site applies two arguments, not the loop's ten.
            plet (plam $ \c' ctl' -> next ex {cursor = c', control = ctl'}) $ \go ->
              plet (plam $ \cls position -> done ex {control = prefused env cls position}) $ \refuse ->
                punpair (pasConstr # ctl) $ \idx fields ->
                  tick env K {next, finish = done, go = \c' ctl' -> go # c' # ctl', refuse = \cls position -> refuse # cls # position} ex idx fields
