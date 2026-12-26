{- | What the class stakers' cases share: Flat bits, machines and frames as
@Data@, a prover that steps a machine with the port's own tick (Aiken then
has to accept the link it produces), and the withdrawal that carries the
staker's redeemer.
-}
module Validators.ScriptDecode.StakeFixtures (
  -- * Bytes and hashes
  bs,
  blake256,
  blake224,
  serialised,
  mh,
  emptyRoot,
  stackRoot,

  -- * Flat
  Bit,
  bitsOf,
  word,
  pack,
  padded,
  wrap,

  -- * Machines
  false,
  true,
  bool,
  some,
  none,
  machineAt,
  ctl,
  frame,

  -- * Stepping
  Stepper,
  stepper,
  Run (..),
  runOf,
  runOfScript,
  runDatum,
  Seg (..),
  step,
  walkSegments,

  -- * Transactions
  txIdOf,
  scriptCred,
  inline,
  walletIn,
  stakerH,
  coordinatorH,
  stakerHashes,
  runRef,
  refData,
  link,
  stakeRedeemer,
  stakeTx,
  stakeTxWith,
  stakeCase,
  purposeCases,
  Sample (..),
  guardCases,
  expectControl,
  controlOf,
  coordinatorWalk,
) where

import Data.Bits (shiftL, testBit, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (foldl')
import Data.Word (Word8)
import Midgard.Lib.Data (pconstrOf, pcaseList, punpair)
import Midgard.Lib.ScriptDecode.Exec (Ex (..), NoPart (..), Tick, penv, pmachineOfEx, prunTicks)
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Prelude
import Plutarch.Script (Script (Script))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Testing.Differential (Case (..), Expect (..))
import Testing.Tx
import UntypedPlutusCore qualified as UPLC

-- Bytes and hashes ------------------------------------------------------------

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

blake256, blake224 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin
blake224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

-- | @machine_hash_v1@.
mh :: Data -> ByteString
mh = blake256 . serialised

emptyRoot :: ByteString
emptyRoot = blake256 "MidgardScriptDecodeStackV1"

-- | @stack_root_of(frames, base)@.
stackRoot :: [Data] -> ByteString -> ByteString
stackRoot frames base = foldr (\f below -> blake256 ("MidgardScriptDecodeStackV1" <> serialised f <> below)) base frames

-- Flat ------------------------------------------------------------------------

type Bit = Bool

-- | @value@ in @width@ bits, most significant first.
bitsOf :: Int -> Integer -> [Bit]
bitsOf width value = [testBit value i | i <- [width - 1, width - 2 .. 0]]

-- | A Flat natural (a @Word64@ too): little-endian 7-bit groups, a set top bit on each but the last.
word :: Integer -> [Bit]
word n
  | n < 128 = bitsOf 8 n
  | otherwise = bitsOf 8 (128 + n `mod` 128) <> word (n `div` 128)

-- | Bits packed into bytes, the last byte filled with zero bits.
pack :: [Bit] -> ByteString
pack bits = BS.pack (go bits)
  where
    go [] = []
    go xs = let (h, t) = splitAt 8 xs in byte (take 8 (h <> repeat False)) : go t
    byte = foldl' (\acc b -> acc `shiftL` 1 .|. (if b then 1 else 0)) 0

-- | Bits closed with Flat's final padding: zero bits then a one at the end of a byte.
padded :: [Bit] -> ByteString
padded bits = pack (bits <> replicate ((7 - length bits) `mod` 8) False <> [True])

-- | A CBOR byte string around @flat@, with a minimal head.
wrap :: ByteString -> ByteString
wrap flat
  | n < 24 = BS.cons (64 + fromIntegral n) flat
  | n < 256 = BS.pack [0x58, fromIntegral n] <> flat
  | otherwise = BS.pack [0x59, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)] <> flat
  where
    n = BS.length flat

-- Machines --------------------------------------------------------------------

false, true, none :: Data
false = Constr 0 []
true = Constr 1 []
none = Constr 1 []

bool :: Bool -> Data
bool b = if b then true else false

some :: Data -> Data
some x = Constr 0 [x]

-- | A control.
ctl :: Integer -> [Data] -> Data
ctl = Constr

-- | A frame.
frame :: Integer -> [Data] -> Data
frame = Constr

{- | A machine at @cursor@ whose stack is @frames@ (top first) over an empty
stack: binders, depth, version and the open flag as given.
-}
machineAt :: Integer -> Integer -> Integer -> Integer -> Bool -> [Data] -> Data -> Data
machineAt cursor version binders depth open frames control =
  Constr 0 [I cursor, I version, I binders, I depth, bool open, B (stackRoot frames emptyRoot), control]

-- Stepping --------------------------------------------------------------------

-- | A compiled prover of one class.
newtype Stepper = Stepper Script

{- | The port's segment of a class, also returning the frames above the base
after it (the pushed ones, then the revealed ones not popped), as Aiken's
@step_revealing_v1@ does.
-}
stepper :: (forall s. Tick NoPart s) -> Stepper
stepper tick = Stepper $ compiled $ plam $ \bytes flatStart flatLength byteLength machine reveals base fuel ->
  penv (pasByteStr # bytes) (pasInt # flatStart) (pasInt # flatLength) (pasInt # byteLength) $ \env ->
    prunTicks tick done NoPart env machine (pasList # reveals) (pasByteStr # base) (pasInt # fuel)
  where
    done ex = pconstrOf 0 [pmachineOfEx ex, punsafeBuiltin PLC.ListData # (pframes # ex.mem # ex.revealed)]
    pframes :: Term s (PBuiltinList PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList PData)
    pframes = pfix $ \self -> plam $ \m r ->
      pcaseList m (pcaseList r (pcon PNil) (\p rest -> punpair p $ \f _ -> pconsBuiltin # f # (self # m # rest))) $ \f rest ->
        pconsBuiltin # f # (self # rest # r)

-- | The run a staker steps: its language and script bytes, and where the Flat bytes lie.
data Run = Run
  { language :: Integer
  , script :: ByteString
  , flatStart :: Integer
  , flatLength :: Integer
  }

-- | A run of a wrapped script: the Flat bytes after the CBOR head.
runOf :: ByteString -> Run
runOf flat = Run 3 (wrap flat) (toInteger (BS.length (wrap flat) - BS.length flat)) (toInteger (BS.length flat))

-- | A run of whole script bytes: the Flat bytes inside its CBOR byte string.
runOfScript :: Integer -> ByteString -> Run
runOfScript lang b = Run lang b (1 + width) flatLength
  where
    additional = toInteger (BS.head b) - 64
    width
      | additional < 24 = 0
      | additional == 24 = 1
      | additional == 25 = 2
      | additional == 26 = 4
      | otherwise = 8
    flatLength
      | width == 0 = additional
      | otherwise = BS.foldl' (\acc w -> acc * 256 + toInteger w) 0 (BS.take (fromInteger width) (BS.drop 1 b))

-- | A segment: the machine, the revealed frames, their base and the fuel.
data Seg = Seg
  { machine :: Data
  , reveals :: [Data]
  , base :: ByteString
  , fuel :: Integer
  }

-- | The machine the port reaches from a segment, and the frames above its base after it.
step :: Stepper -> Run -> Seg -> (Data, [Data])
step (Stepper sc) run seg =
  case evalScript' limit (applyArguments sc args) of
    (Right (Script (UPLC.Program _ _ (UPLC.Constant _ (PLC.Some (PLC.ValueOf PLC.DefaultUniData (Constr 0 [m, List fs])))))), _, _) -> (m, fs)
    (result, _, logs) -> error ("the prover failed: " <> show (either show (const "no machine") result) <> show logs)
  where
    args = [B run.script, I run.flatStart, I run.flatLength, I (toInteger (BS.length run.script)), seg.machine, List seg.reveals, B seg.base, I seg.fuel]
    limit = ExBudget (ExCPU 100_000_000_000) (ExMemory 100_000_000_000)

{- | Segments of up to @fuel@ ticks from a machine whose whole stack is
@frames@, each revealing the whole stack, until the class stops: the last
segment's end is not stepped again.
-}
walkSegments :: Stepper -> Run -> Integer -> Int -> Data -> [Data] -> [(Seg, Data)]
walkSegments stepr run fuel limit = go limit
  where
    go 0 _ _ = []
    go n m frames =
      let seg = Seg m frames emptyRoot fuel
          (m', frames') = step stepr run seg
       in if mh m' == mh m then [] else (seg, m') : go (n - 1) m' frames'

-- Transactions ----------------------------------------------------------------

stakerH, coordinatorH :: ByteString
stakerH = bs 28 0xa0
coordinatorH = bs 28 0x5c

-- | The coordinator's @stakers@: term, value, list, fold, bytes and Data.
stakerHashes :: [ByteString]
stakerHashes = [bs 28 w | w <- [0xa0 .. 0xa5]]

scriptCred :: ByteString -> Credential
scriptCred = ScriptCredential . ScriptHash . toBuiltin

txIdOf :: Word8 -> TxId
txIdOf = TxId . toBuiltin . bs 32

runRef :: TxOutRef
runRef = TxOutRef (txIdOf 0x72) 0

refData :: TxOutRef -> Data
refData (TxOutRef (TxId i) ix) = Constr 0 [B (fromBuiltin i), I ix]

-- | A link at @position@ from one machine to another.
link :: Integer -> Data -> Data -> Data
link position from to = Constr 0 [I position, B (mh from), B (mh to)]

stakeRedeemer :: Data -> [Data] -> [Integer] -> [Data] -> Data
stakeRedeemer run links staging segs = Constr 0 [run, List links, List (I <$> staging), List segs]

segData :: Seg -> Data
segData s = Constr 0 [s.machine, List s.reveals, B s.base, I s.fuel]

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

walletIn :: TxInInfo
walletIn = TxInInfo (TxOutRef (txIdOf 0xfe) 0) (TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (bs 28 0x77)))) Nothing) (adaValue 100_000_000) NoOutputDatum Nothing)

-- | The run datum: the script hash, language, flat start and length, byte length and machine.
runDatum :: Run -> Data -> Data
runDatum run m =
  Constr 0 [B (blake224 (BS.cons (fromInteger run.language) run.script)), I run.language, I run.flatStart, I run.flatLength, I (toInteger (BS.length run.script)), m]

runIn :: Run -> Data -> TxInInfo
runIn run m =
  TxInInfo
    runRef
    ( TxOut
        (Address (scriptCred coordinatorH) Nothing)
        (value 5_000_000 [(CurrencySymbol (toBuiltin coordinatorH), TokenName (toBuiltin (BS.cons 0x52 (blake224 (BS.cons (fromInteger run.language) run.script)))), 1)])
        (inline (runDatum run m))
        Nothing
    )

-- | The script bytes staged in pieces of at most 4,000 bytes.
staging :: ByteString -> [TxInInfo]
staging b = zipWith (\i chunk -> TxInInfo (TxOutRef (txIdOf 0x51) i) (TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (bs 28 0x11)))) Nothing) (adaValue 60_000_000) (inline (Constr 0 [B chunk])) Nothing)) [0 ..] (pieces b)
  where
    pieces x
      | BS.length x <= 4000 = [x]
      | otherwise = BS.take 4000 x : pieces (BS.drop 4000 x)

{- | The withdrawal of the staker for @run@ with the given segments and the
links they reach, positions from 0, given a redeemer built from them.
-}
stakeTxWith :: Run -> [(Seg, Data)] -> ([Data] -> [Integer] -> [Data] -> Data) -> Tx
stakeTxWith run segs redeemerOf =
  emptyTx
    { inputs = [runIn run (maybe (I 0) (\(s, _) -> s.machine) (safeHead segs)), walletIn]
    , referenceInputs = staged
    , withdrawals = [(scriptCred stakerH, 0)]
    , redeemers = [(Rewarding (scriptCred stakerH), redeemerOf links [0 .. toInteger (length staged) - 1] (segData . fst <$> segs))]
    }
  where
    staged = staging run.script
    links = zipWith (\i (s, m') -> link i s.machine m') [0 ..] segs
    safeHead xs = case xs of
      (x : _) -> Just x
      [] -> Nothing

-- | The honest withdrawal for these segments.
stakeTx :: Run -> [(Seg, Data)] -> Tx
stakeTx run segs = stakeTxWith run segs (stakeRedeemer (refData runRef))

stakeCase :: String -> Expect -> Tx -> Case
stakeCase name expect tx = Case name [] (rewardingContext tx (scriptCred stakerH)) expect

-- | The purposes a staker does not handle.
purposeCases :: [Case]
purposeCases =
  [ Case "spend" [] (spendingContext spendTx runRef) Reject
  , Case "mint" [] (mintingContext mintTx (CurrencySymbol (toBuiltin stakerH))) Reject
  , Case "certify" [] (certifyingContext certTx 0) Reject
  ]
  where
    run = runOf (padded [])
    spendTx = emptyTx {inputs = [runIn run (I 0), walletIn], redeemers = [(Spending runRef, Constr 0 [])]}
    mintTx = emptyTx {inputs = [walletIn], mint = [(CurrencySymbol (toBuiltin stakerH), TokenName "x", 1)], redeemers = [(Minting (CurrencySymbol (toBuiltin stakerH)), Constr 0 [])]}
    cert = TxCertRegStaking (scriptCred stakerH) Nothing
    certTx = emptyTx {inputs = [walletIn], certs = [cert], redeemers = [(Certifying 0 cert, Constr 0 [])]}

{- | A Walk of the run along these segments of the term staker, as the
coordinator sees it: the run spent, its successor at the chain's end, and the
staker's withdrawal. The coordinator's context first, the staker's second.
-}
coordinatorWalk :: Run -> [(Seg, Data)] -> (ScriptContext, ScriptContext)
coordinatorWalk run segs = (spendingContext tx runRef, rewardingContext tx (scriptCred stakerH))
  where
    base = stakeTx run segs
    end = snd (last segs)
    h = blake224 (BS.cons (fromInteger run.language) run.script)
    tx =
      base
        { outputs =
            [ TxOut
                (Address (scriptCred coordinatorH) Nothing)
                (value 5_000_000 [(CurrencySymbol (toBuiltin coordinatorH), TokenName (toBuiltin (BS.cons 0x52 h)), 1)])
                (inline (runDatum run end))
                Nothing
            ]
        , redeemers = (Spending runRef, Constr 0 [I 0]) : base.redeemers
        }

-- The stake-level guards ------------------------------------------------------

-- | The control of a machine.
controlOf :: Data -> Data
controlOf = \case
  Constr 0 fs | length fs >= 7 -> fs !! 6
  d -> d

-- | A segment whose machine must reach this control; anything else is an error in the fixture.
expectControl :: String -> Data -> (Seg, Data) -> (Seg, Data)
expectControl name wanted s@(_, m')
  | controlOf m' == wanted = s
  | otherwise = error (name <> ": the step reached " <> show (controlOf m'))

{- | What the stake-level guard cases need of a class: an honest run with one
honest segment from a machine over no frame, a segment of the class over one
revealed frame whose tick pops nothing, and a machine of another class.
-}
data Sample = Sample
  { sampleRun :: Run
  , honest :: (Seg, Data)
  , popless :: (Run, (Seg, Data))
  , otherClass :: Data
  }

withRedeemer :: (Data -> Data) -> Tx -> Tx
withRedeemer f tx = tx {redeemers = [(p, f r) | (p, r) <- tx.redeemers]}

fieldSet :: Int -> Data -> Data -> Data
fieldSet n x (Constr i fs) = Constr i [if k == n then x else f | (k, f) <- zip [0 ..] fs]
fieldSet _ _ d = d

onRun :: (TxOut -> TxOut) -> Tx -> Tx
onRun f tx = tx {inputs = [if txInInfoOutRef i == runRef then i {txInInfoResolved = f (txInInfoResolved i)} else i | i <- tx.inputs]}

{- | The checks @stake@ and @links_hold@ make whatever the class, and the
segment runner's root check, each broken once in the sample's honest
withdrawal.
-}
guardCases :: Stepper -> Sample -> [Case]
guardCases stepr sample =
  [ stakeCase "a link to another machine" Reject (stakeTx run [(seg, fieldSet 0 (I 99) m')])
  , stakeCase "a link from another machine" Reject (withRedeemer (fieldSet 1 (List [Constr 0 [I 0, B (mh m'), B (mh m')]])) sampleTx)
  , -- A tick that pops nothing writes the same machine whatever is revealed:
    -- only the root check refuses the forged frame.
    stakeCase "a forged reveal under a tick that pops nothing" Reject $
      let (r, (s, n)) = sample.popless in stakeTx r [(s {reveals = [Constr 200 []]}, n)]
  , stakeCase "no fuel for the step its link claims" Reject (stakeTx run [(seg {fuel = 0}, m')])
  , stakeCase "no fuel, the machine unchanged" Accept (stakeTx run [(seg {fuel = 0}, seg.machine)])
  , stakeCase "a control of another class" Reject (stakeTx run [(Seg sample.otherClass [] emptyRoot 5, sample.otherClass)])
  , stakeCase "a finished machine" Reject $
      let m = machineAt 0 12 0 0 False [] (Constr 18 [B (bs 32 1)]) in stakeTx run [(Seg m [] emptyRoot 5, m)]
  , stakeCase "a link with no segment" Reject (withRedeemer (fieldSet 1 (List [link 0 seg.machine m', link 1 m' m'])) sampleTx)
  , stakeCase "a segment with no link" Reject (withRedeemer (fieldSet 1 (List [])) sampleTx)
  , -- A byte after the script changes no tick of the sample: only the hash
    -- check refuses it.
    stakeCase "staged bytes of another script" Reject (sampleTx {referenceInputs = [i {txInInfoResolved = (txInInfoResolved i) {txOutDatum = inline (Constr 0 [B (run.script <> "\x00")])}} | i <- sampleTx.referenceInputs]})
  , stakeCase "a staging index past the end" Reject (withRedeemer (fieldSet 2 (List [I 1])) sampleTx)
  , stakeCase "a run that is not an input" Reject (withRedeemer (fieldSet 0 (Constr 0 [B (bs 32 0x99), I 0])) sampleTx)
  , stakeCase "a run datum by hash" Reject (onRun (\o -> o {txOutDatum = OutputDatumHash (DatumHash (toBuiltin (bs 32 0x0d)))}) sampleTx)
  , stakeCase "a second segment whose link is wrong" Reject $
      let s2 = Seg m' [] emptyRoot 1
          n2 = fst (step stepr run s2)
       in withRedeemer (fieldSet 1 (List [link 0 seg.machine m', link 1 m' (fieldSet 0 (I 1) n2)])) (stakeTx run [(seg, m'), (s2, n2)])
  , stakeCase "a redeemer with a fifth field" Accept (withRedeemer (\case Constr i fs -> Constr i (fs <> [I 5]); d -> d) sampleTx)
  , stakeCase "a link and a segment with a fourth and fifth field" Accept $
      withRedeemer (\case Constr i [r, List [Constr 0 l], s, List [Constr 0 g]] -> Constr i [r, List [Constr 0 (l <> [I 1])], s, List [Constr 0 (g <> [I 1])]]; d -> d) sampleTx
  , stakeCase
      "a run datum with a seventh field"
      (ShapeOnly "the staker reads the run's hash, language, flat start, flat length and byte length by position; a seventh field reaches no check and no output")
      (onRun (\o -> o {txOutDatum = extended (txOutDatum o)}) sampleTx)
  , stakeCase
      "a run reference with a third field"
      (ShapeOnly "the staker finds the run by its id and index, which name the same input; nothing else reads the reference here")
      (withRedeemer (fieldSet 0 (Constr 0 [B (bs 32 0x72), I 0, I 1])) sampleTx)
  ]
  where
    run = sample.sampleRun
    (seg, m') = sample.honest
    sampleTx = stakeTx run [sample.honest]
    extended = \case
      OutputDatum (Datum d) -> case builtinDataToData d of
        Constr i fs -> inline (Constr i (fs <> [I 7]))
        x -> inline x
      x -> x
