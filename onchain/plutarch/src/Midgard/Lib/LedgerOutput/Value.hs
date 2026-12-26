{- | The staged fold of an output's value into the summary of its Plutus
@Value@, of @onchain/aiken/lib/midgard/ledger-output-value-v1.ak@
(@midgard/ledger_output_value_v1@): one step per asset leaf, last leaf first,
then one step that adds the coin.

A control is 'PValueControl': the seven fields of the Aiken record as @Data@,
unwrapped where they are read. That is what the compiled Aiken record is: it
keeps the items a decoder hands it without looking at their kind, so an item
of the wrong kind fails the script where it is first read and not where the
control is decoded ('pdecodeWrittenControl' checks shapes only). Every
function here reads the fields in the order the Aiken function does. The
sequence summaries are the @Data@ of @DataSequenceSummaryV1@ and the result
the @Data@ of @Option\<DataSummaryV1\>@, as "Midgard.Lib.CekData" takes them;
a witness is the @Data@ of @LedgerOutputValueWitnessV1@, read by position.

Each function gives the Aiken function's result and fails where it fails, for
every argument of the Aiken types.

@advanced@ is not here: every control a step builds from a well-formed one is
well formed, so 'pstep' checks its argument once and not its result. A step
leaves the stage, the count and the policy in range by its own guards, and
every summary it writes comes from "Midgard.Lib.CekData", whose encodings
refuse a root that is not 32 bytes, a count over 32 bits and a length or memory
over 64.
-}
module Midgard.Lib.LedgerOutput.Value (
  version,
  stageAssets,
  stageFinalize,
  stageTerminal,
  PValueControl (..),
  pcontrolIsWellFormed,
  pinitialControl,
  pencodeControl,
  pcontrolFromData,
  pdecodeWrittenControl,
  pstep,
  pstepWellFormed,
  pfinalize,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.Deserialise (envelopeBound, pdecode)
import Midgard.Lib.CekData (emptyDataPairRoot, pemptyDataPairSummary, pmapDataSummary, pprependDataPairSummary)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pfieldsN, pguard, pinvert, pisEmpty, pnoMore, pnonEmpty, (#&&), (#||))
import Midgard.Lib.LedgerOutput.Commitment (passetLeafHash, pencodeSummary, pisUint64, psummaryFromList, psummaryIsWellFormed)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Midgard.Lib.ScriptDecode.Machine (pconsByte)
import Midgard.Lib.ScriptDecode.Summary (pcborUint, pintegerSummary, pshortBytesSummary)
import Midgard.Lib.ValidationMerkle (pfrontierIsWellFormed, pverifyMembership)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- | @version@.
version :: Integer
version = 1

-- | @stage_assets@, @stage_finalize@ and @stage_terminal@.
stageAssets, stageFinalize, stageTerminal :: Integer
stageAssets = 0
stageFinalize = 1
stageTerminal = 2

uint32Max, uint64Bound :: Integer
uint32Max = 4_294_967_295
uint64Bound = 18_446_744_073_709_551_616

-- | @LedgerOutputValueControlV1@: three integers, a byte string, two sequence summaries and an optional summary.
data PValueControl (s :: S) = PValueControl
  { controlVersion :: Term s PData
  , stage :: Term s PData
  , assetRemaining :: Term s PData
  , currentPolicy :: Term s PData
  , currentAssets :: Term s PData
  , valueEntries :: Term s PData
  , result :: Term s PData
  }
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PValueControl instance PlutusType PValueControl

none :: Term s PData
none = pconstant (PD.Constr 1 [])

int :: Term s PData -> Term s PInteger
int d = pasInt # d

stageData :: Integer -> Term s PData
stageData = pconstant . PD.I

-- The domain ----------------------------------------------------------------------

-- | The root, length, payload length and memory of a sequence summary.
sequenceParts :: Term s PData -> (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s b) -> Term s b
sequenceParts summary k = pats [0, 1, 2, 3] (pconstrFields summary) $ \case
  [root, len, payload, memory] -> k (pasByteStr # root) (pasInt # len) (pasInt # payload) (pasInt # memory)
  _ -> perror

-- | @sequence_is_well_formed@.
psequenceIsWellFormed :: Term s (PData :--> PBool)
psequenceIsWellFormed = phoistAcyclic $ plam $ \summary ->
  sequenceParts summary $ \root len payload memory ->
    plengthBS # root #== 32
      #&& plet len (\n -> 0 #<= n #&& n #<= pconstant uint32Max)
      #&& pisUint64 # payload
      #&& pisUint64 # memory

-- | @empty_pair_sequence@: equal to @empty_data_pair_summary_v1()@, part by part.
pisEmptyPairSequence :: Term s (PData :--> PBool)
pisEmptyPairSequence = phoistAcyclic $ plam $ \summary ->
  sequenceParts summary $ \root len payload memory ->
    root #== pconstant emptyDataPairRoot #&& len #== 0 #&& payload #== 0 #&& memory #== 0

{- | @control_is_well_formed@. On a control of the Aiken type it never fails.
A field of the wrong kind fails it when the conjunction reaches that field,
and is not looked at when an earlier conjunct is already false: each field is
unwrapped where the Aiken conjunction first reads it.
-}
pcontrolIsWellFormed :: Term s (PValueControl :--> PBool)
pcontrolIsWellFormed = phoistAcyclic $ plam $ \control ->
  pmatch control $ \c ->
    int c.controlVersion #== pconstant version
      #&& plet
        (int c.stage)
        ( \stage ->
            0 #<= stage
              #&& stage #<= pconstant stageTerminal
              #&& plet
                (int c.assetRemaining)
                ( \remaining ->
                    0 #<= remaining
                      #&& remaining #<= pconstant uint32Max
                      #&& plet
                        (pasByteStr # c.currentPolicy)
                        ( \policy ->
                            (policy #== pconstant "" #|| plengthBS # policy #== 28)
                              #&& psequenceIsWellFormed # c.currentAssets
                              #&& psequenceIsWellFormed # c.valueEntries
                              #&& pconstr
                                c.result
                                ( \tag fields ->
                                    pif
                                      (tag #== 1)
                                      (pinvert (stage #== pconstant stageTerminal))
                                      (stage #== pconstant stageTerminal #&& psummaryIsWellFormed # pat 0 fields)
                                )
                              #&& pif
                                (stage #== pconstant stageTerminal)
                                ( remaining #== 0
                                    #&& policy #== pconstant ""
                                    #&& pisEmptyPairSequence # c.currentAssets
                                    #&& pisEmptyPairSequence # c.valueEntries
                                )
                                ( (pinvert (policy #== pconstant "") #|| pisEmptyPairSequence # c.currentAssets)
                                    #&& (pinvert (stage #== pconstant stageFinalize) #|| remaining #== 0)
                                )
                        )
                )
        )

{- | @initial_control_v1@: the control before any asset, for a count from 0 to
@2^32 - 1@; any other count fails. The rest of the domain holds by construction.
-}
pinitialControl :: Term s (PInteger :--> PValueControl)
pinitialControl = phoistAcyclic $ plam $ \assetCount ->
  pguard (0 #<= assetCount #&& assetCount #<= pconstant uint32Max) $
    pcon
      PValueControl
        { controlVersion = stageData version
        , stage = stageData stageAssets
        , assetRemaining = pI assetCount
        , currentPolicy = pconstant (PD.B "")
        , currentAssets = pemptyDataPairSummary
        , valueEntries = pemptyDataPairSummary
        , result = none
        }

-- The wire form -------------------------------------------------------------------

-- | @encode_sequence@ of a sequence 'psequenceIsWellFormed' holds for.
pencodeSequence :: Term s (PData :--> PByteString)
pencodeSequence = phoistAcyclic $ plam $ \summary ->
  sequenceParts summary $ \root len payload memory ->
    pconstant "\x84\x58\x20" <> root <> pcborUint # len <> pcborUint # payload <> pcborUint # memory

{- | @encode_control_v1@: a control outside the domain fails. Inside it the
stage is one byte, the policy is empty or 28 bytes, and every integer has a
major type 0 head.
-}
pencodeControl :: Term s (PValueControl :--> PByteString)
pencodeControl = phoistAcyclic $ plam $ \control ->
  pguard (pcontrolIsWellFormed # control) $
    pmatch control $ \c ->
      pconstant "\x87\x01"
        <> pconsByte
          # int c.stage
          # ( pcborUint # int c.assetRemaining
                <> plet (pasByteStr # c.currentPolicy) (\policy -> pif (policy #== pconstant "") (pconstant "\x40") (pconstant "\x58\x1c" <> policy))
                <> pencodeSequence # c.currentAssets
                <> pencodeSequence # c.valueEntries
                <> pconstr
                  c.result
                  ( \tag fields ->
                      pif
                        (tag #== 1)
                        (pconstant "\xd8\x7a\x80")
                        (pconstant "\xd8\x79\x9f" <> pencodeSummary # pat 0 fields <> pconstant "\xff")
                  )
            )

-- | @sequence_from_data@: a list of exactly four items, of any kind, as the summary they spell.
psequenceFromData :: Term s (PData :--> PData)
psequenceFromData = phoistAcyclic $ plam $ \d ->
  plet (pasList # d) $ \items ->
    pfieldsN 4 items $ \_ rest -> pnoMore rest (pforgetData (pconstrBuiltin # 0 # items))

{- | @control_fields_v1@: the control a list of seven items spells, with no
check of its domain and none of the kind of an integer or byte string. A list
of another length, a sequence that is not a list of four, an option that is
neither @Constr 1 []@ nor @Constr 0 [a list of three]@ fail.
-}
pcontrolFields :: Term s (PData :--> PValueControl)
pcontrolFields = phoistAcyclic $ plam $ \d ->
  pfieldsN 7 (pasList # d) $ \items rest -> case items of
    [v, stageD, remaining, policy, assets, entries, resultD] ->
      pnoMore rest $
        pcon
          PValueControl
            { controlVersion = v
            , stage = stageD
            , assetRemaining = remaining
            , currentPolicy = policy
            , currentAssets = psequenceFromData # assets
            , valueEntries = psequenceFromData # entries
            , result =
                pconstr resultD $ \tag fields ->
                  pcaseInt
                    tag
                    [ pnonEmpty fields $ \summary more ->
                        pnoMore more $ pconstrOf 0 [psummaryFromList # (pasList # summary)]
                    , pnoMore fields none
                    ]
            }
    _ -> perror

-- | @control_from_data_v1@: 'pcontrolFields', then the domain; a control outside it fails.
pcontrolFromData :: Term s (PData :--> PValueControl)
pcontrolFromData = phoistAcyclic $ plam $ \d ->
  plet (pcontrolFields # d) $ \control -> pguard (pcontrolIsWellFormed # control) control

{- | @decode_written_control_v1@: the control read back from bytes
'pencodeControl' wrote, through the envelope decoder and with no check of its
domain or of its fields' kinds. The caller relies on the thread that carries
the bytes having no other writer.
-}
pdecodeWrittenControl :: Term s (PByteString :--> PValueControl)
pdecodeWrittenControl = phoistAcyclic $ plam $ \controlCbor ->
  pcontrolFields # (pdecode # pconstant envelopeBound # controlCbor)

-- The fold ------------------------------------------------------------------------

{- | @finalize_current_policy@ of a control's policy, assets and entries: the
entries, with the open policy's assets in front when there is one.
-}
pfinalizeCurrentPolicy :: Term s (PByteString :--> PData :--> PData :--> PData)
pfinalizeCurrentPolicy = phoistAcyclic $ plam $ \policy assets entries ->
  pif
    (policy #== pconstant "")
    entries
    (pprependDataPairSummary # (pshortBytesSummary # policy) # (pmapDataSummary # assets) # entries)

{- | @step_v1(control, asset_count, asset_peaks, lovelace, witness)@.
@PNothing@ for a control outside the domain, a count outside 32 bits or below
what remains, a frontier that is not well formed, a coin outside 64 bits, a
witness of the wrong kind for the stage, an asset out of range and a
membership that does not hold.

It fails, as Aiken does, where a summary it builds overflows (a pair count
over 32 bits, a payload or memory over 64) and for a sibling that is not 32
bytes in a path of the right length.

@bounded_bytes_summary@ and @bounded_integer_summary@ are the one-chunk
summaries of "Midgard.Lib.ScriptDecode.Summary": a name is at most 32 bytes, a
policy 28, and a quantity or coin below @2^64@.
-}
pstepBody ::
  Bool ->
  Term s (PValueControl :--> PInteger :--> PBuiltinList PData :--> PInteger :--> PData :--> PMaybe PValueControl)
pstepBody checkControl = plam $ \control assetCount peaks lovelace witness ->
  pmatch control $ \c ->
    let pre =
          if checkControl
            then
              pcontrolIsWellFormed # control
                #&& 0 #<= assetCount
                #&& assetCount #<= pconstant uint32Max
                #&& int c.assetRemaining #<= assetCount
                #&& pfrontierIsWellFormed # assetCount # peaks
                #&& pisUint64 # lovelace
            else pisUint64 # lovelace
     in pif
          pre
          ( pconstr witness $ \tag fields ->
              plet (int c.assetRemaining) $ \remaining ->
                plet (pasByteStr # c.currentPolicy) $ \currentPolicy ->
                  -- @witness == LedgerOutputValueNoWitness@.
                  let noWitness = tag #== 0 #&& pisEmpty fields
                   in pcaseInt
                        (int c.stage)
                        [ pif
                            (remaining #== 0)
                            (pif noWitness (pcon (PJust (pcon c {stage = stageData stageFinalize}))) (pcon PNothing))
                            ( pif
                                (tag #== 1)
                                ( pats [0, 1, 2, 3] fields $ \case
                                    [policyD, nameD, quantityD, siblings] ->
                                      plet (pasByteStr # policyD) $ \policy ->
                                        plet (pasByteStr # nameD) $ \name ->
                                          plet (pasInt # quantityD) $ \quantity ->
                                            pif
                                              ( plengthBS # policy #== 28
                                                  #&& plengthBS # name #<= 32
                                                  #&& 0 #< quantity
                                                  #&& quantity #< pconstant uint64Bound
                                                  #&& pverifyMembership
                                                    # assetCount
                                                    # peaks
                                                    # (remaining - 1)
                                                    # (passetLeafHash # policy # name # quantity)
                                                    # (pasList # siblings)
                                              )
                                              ( plet (pinvert (policy #== currentPolicy)) $ \changed ->
                                                  pcon . PJust . pcon $
                                                    c
                                                      { assetRemaining = pI (remaining - 1)
                                                      , currentPolicy = policyD
                                                      , currentAssets =
                                                          pprependDataPairSummary
                                                            # (pshortBytesSummary # name)
                                                            # (pintegerSummary # quantity)
                                                            # pif changed pemptyDataPairSummary c.currentAssets
                                                      , valueEntries =
                                                          pif
                                                            changed
                                                            (pfinalizeCurrentPolicy # currentPolicy # c.currentAssets # c.valueEntries)
                                                            c.valueEntries
                                                      }
                                              )
                                              (pcon PNothing)
                                    _ -> perror
                                )
                                (pcon PNothing)
                            )
                        , pif
                            noWitness
                            ( plet (pfinalizeCurrentPolicy # currentPolicy # c.currentAssets # c.valueEntries) $ \policyEntries ->
                                pcon . PJust . pcon $
                                  c
                                    { stage = stageData stageTerminal
                                    , currentPolicy = pconstant (PD.B "")
                                    , currentAssets = pemptyDataPairSummary
                                    , valueEntries = pemptyDataPairSummary
                                    , result =
                                        pconstrOf
                                          0
                                          [ pmapDataSummary
                                              # pif
                                                (lovelace #== 0)
                                                policyEntries
                                                ( plet (pshortBytesSummary # pconstant "") $ \emptyBytes ->
                                                    pprependDataPairSummary
                                                      # emptyBytes
                                                      # (pmapDataSummary # (pprependDataPairSummary # emptyBytes # (pintegerSummary # lovelace) # pemptyDataPairSummary))
                                                      # policyEntries
                                                )
                                          ]
                                    }
                            )
                            (pcon PNothing)
                        , pcon PNothing
                        ]
          )
          (pcon PNothing)

{- | 'pstep' when the caller has already verified 'pcontrolIsWellFormed',
@0 <= assetCount <= uint32Max@, @assetRemaining <= assetCount@, and
@pfrontierIsWellFormed assetCount peaks@. Still checks @pisUint64 lovelace@
(since 'Midgard.Lib.LedgerOutput.Scan.pcontrolIsWellFormed' only checks @0 <= lovelace@).
-}
pstepWellFormed :: Term s (PValueControl :--> PInteger :--> PBuiltinList PData :--> PInteger :--> PData :--> PMaybe PValueControl)
pstepWellFormed = phoistAcyclic (pstepBody False)

pstep :: Term s (PValueControl :--> PInteger :--> PBuiltinList PData :--> PInteger :--> PData :--> PMaybe PValueControl)
pstep = phoistAcyclic (pstepBody True)

{- | @finalize_v1@: the result of a terminal control in the domain, as the
@Data@ of @Option\<DataSummaryV1\>@; @None@ for any other control.
-}
pfinalize :: Term s (PValueControl :--> PData)
pfinalize = phoistAcyclic $ plam $ \control ->
  pmatch control $ \c ->
    pif (pcontrolIsWellFormed # control #&& int c.stage #== pconstant stageTerminal) c.result none
