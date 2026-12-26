{- | What the availability-challenge validator and its yields share of
@onchain/aiken/lib/midgard/availability-challenge.ak@: the positions of the
parameters, the hashes and names, the exact-record predicates for datums a
transaction writes, and the tranche descriptors of a commitment.
-}
module Midgard.Lib.Availability (
  -- * Constants
  fullPayloadMaxBytes,
  paramGeometry,
  paramMaxPublicationFee,
  paramMaxSettlementFee,
  paramChallengeRecordLovelace,

  -- * Records and hashes
  pversion,
  phashData,
  pisRecord,
  pisBytes,
  pisInt,
  pisUnit,
  psameBool,
  pchallengeSuffix,

  -- * Commitments
  Descriptor (..),
  pdescriptor,
  pcanonicalDescriptor,
  ptrancheStart,
  pgeometryIs,
) where

import Midgard.Lib.Data (pcaseInt, pconstr, pconstrOf, pguard, pisEmpty, pnoMore, pnonEmpty, (#&&))
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data (Data (I))

-- Constants of availability-challenge.ak ----------------------------------------

fullPayloadMaxBytes :: Integer
fullPayloadMaxBytes = 64 * 1024 * 1024

-- ParametersV1 field positions.
paramGeometry, paramMaxPublicationFee, paramMaxSettlementFee, paramChallengeRecordLovelace :: Integer
paramGeometry = 0
paramMaxPublicationFee = 4
paramMaxSettlementFee = 5
paramChallengeRecordLovelace = 11

-- Records and hashes ----------------------------------------------------------

-- | @commitment_version_v1@ as @Data@.
pversion :: Term s PData
pversion = pconstant (I 1)

-- | @hash_domain_and_data@: @blake2b_256(domain ++ serialise_data(data))@.
phashData :: Term s PByteString -> Term s PData -> Term s PByteString
phashData domain d = pblake2b_256 # (domain <> pserialiseData # d)

{- | A datum the transaction writes is exactly a constructor with these fields:
the index, the field count and each field by its predicate.
-}
pisRecord :: Integer -> [Term s PData -> Term s PBool] -> Term s PData -> Term s PBool
pisRecord tag checks d = pconstr d $ \t fields -> t #== pconstant tag #&& go checks fields
  where
    go [] fields = pisEmpty fields
    go (check : rest) fields = pnonEmpty fields $ \field more -> check field #&& go rest more

-- | A field that is these bytes (for a field of bytes, @==@ on the @Data@).
pisBytes :: Term s PByteString -> Term s PData -> Term s PBool
pisBytes b d = pasByteStr # d #== b

-- | A field that is this integer (for a field of an integer, @==@ on the @Data@).
pisInt :: Term s PInteger -> Term s PData -> Term s PBool
pisInt i d = pasInt # d #== i

-- | A field that is exactly @Constr tag []@: a @Bool@, or @None@.
pisUnit :: Term s PInteger -> Term s PData -> Term s PBool
pisUnit tag d = pconstr d $ \t fields -> t #== tag #&& pisEmpty fields

{- | A written @Bool@ field equal to the spent one: the spent one is
constructor 0 or 1, and the written one has that index and no field.
-}
psameBool :: Term s PData -> Term s PData -> Term s PBool
psameBool spent written =
  pconstr spent $ \spentTag _ ->
    pconstr written $ \tag more ->
      pcaseInt spentTag [tag #== 0, tag #== 1] #&& pisEmpty more

{- | @bytearray.drop(name, 4)@ of a 32-byte challenge name: the body of its
tranche and terminal accumulator names.
-}
pchallengeSuffix :: Term s PByteString -> Term s PByteString
pchallengeSuffix name = psliceBS # 4 # 28 # name

-- Commitments -----------------------------------------------------------------

-- | The fields of a @TrancheDescriptorV1@, as @Data@ and unwrapped.
data Descriptor s = Descriptor
  { dIndexD, dStartD, dLengthD :: Term s PData
  , dIndex, dStart, dLength, dCount :: Term s PInteger
  , dCommitment, dTerminal :: Term s PByteString
  }

{- | The six fields of a @TrancheDescriptorV1@, each unwrapped to its kind. With
@exact@ the constructor is 0 and there is no seventh field; without, the
descriptor is read by position.
-}
pdescriptor :: Bool -> Term s PData -> (Descriptor s -> Term s b) -> Term s b
pdescriptor exact d k =
  pconstr d $ \tag fields ->
    (if exact then pguard (tag #== 0) else id) $
      pnonEmpty fields $ \indexD r0 ->
        pnonEmpty r0 $ \startD r1 ->
          pnonEmpty r1 $ \lengthD r2 ->
            pnonEmpty r2 $ \countD r3 ->
              pnonEmpty r3 $ \commitmentD r4 ->
                pnonEmpty r4 $ \terminalD r5 ->
                  (if exact then pnoMore r5 else id) $
                    plet (pasInt # indexD) $ \index ->
                      plet (pasInt # startD) $ \start ->
                        plet (pasInt # lengthD) $ \len ->
                          plet (pasInt # countD) $ \count ->
                            plet (pasByteStr # commitmentD) $ \commitment ->
                              plet (pasByteStr # terminalD) $ \terminal ->
                                k
                                  Descriptor
                                    { dIndexD = indexD
                                    , dStartD = startD
                                    , dLengthD = lengthD
                                    , dIndex = index
                                    , dStart = start
                                    , dLength = len
                                    , dCount = count
                                    , dCommitment = commitment
                                    , dTerminal = terminal
                                    }

{- | One step of @descriptors_are_canonical_v1@: the descriptor at the expected
index and offset covers the next @min(payload - offset, tranche length)@
bytes, a non-empty span, in @ceil(length / chunk length)@ chunks, with 32-byte
chunk commitment and terminal accumulator. The next offset is then
@offset + length@.
-}
pcanonicalDescriptor ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Descriptor s ->
  Term s PBool
pcanonicalDescriptor payload trancheLength chunkLength index offset d =
  plet (payload - offset) $ \remaining ->
    plet (pif (remaining #< trancheLength) remaining trancheLength) $ \expected ->
      0 #< expected
        #&& dIndex d #== index
        #&& dStart d #== offset
        #&& dLength d #== expected
        #&& dCount d #== pdiv # (expected + chunkLength - 1) # chunkLength
        #&& plengthBS # dCommitment d #== 32
        #&& plengthBS # dTerminal d #== 32

{- | @tranche_start_accumulator_v1@ under the commitment's deployment identity
and header hash, given as @Data@ already read as bytes. The descriptor's
fields are read as integers, so their @Data@ is what Aiken serialises.
-}
ptrancheStart :: Term s PData -> Term s PData -> Descriptor s -> Term s PByteString
ptrancheStart diD hhD d =
  phashData
    (pconstant "MidgardDaAvailabilityTrancheStartV1")
    (pconstrOf 0 [pversion, diD, hhD, dIndexD d, dStartD d, dLengthD d])

{- | @commitment.response_geometry == parameters.response_geometry@ by parts:
constructor 0 and exactly the three integers of the parameters' geometry,
which is trusted and of that shape, so this is @==@ on the @Data@.
-}
pgeometryIs :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s PBool
pgeometryIs chunkLength trancheLength maxCount geometry =
  pconstr geometry $ \tag fields ->
    pnonEmpty fields $ \c r0 ->
      pnonEmpty r0 $ \t r1 ->
        pnonEmpty r1 $ \m r2 ->
          tag #== 0
            #&& pisEmpty r2
            #&& pasInt # c #== chunkLength
            #&& pasInt # t #== trancheLength
            #&& pasInt # m #== maxCount
