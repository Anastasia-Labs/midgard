{- | Port of @script_decode_v1@ in @onchain/aiken/validators/script-decode-v1.ak@,
with the parts of @lib/midgard/script-decode-v1.ak@ it reaches
(@initial_run_v1@, @parse_wrapper_v1@, @record_of_v1@).

One script for the @mint@ and @spend@ handlers; every other purpose fails.
@Bind@ opens a run for the hash of the staged bytes, @Walk@ moves a run along
the links the class stakers pass, and @Finish@ with @Close@ burns a finished
run's token and mints its record.

What makes a run real is its token: @"R" ++ H@ of this policy, minted only by
@Bind@ onto an output whose datum @Bind@ fixes, and moved only by @Walk@ onto
an output whose datum @Walk@ fixes. A UTxO paid to this address without it
cannot be spent ('prun'). A record holds the token @H@ and no run token, so it
cannot be spent either.
-}
module Midgard.Validators.ScriptDecode (
  scriptDecode,
  scriptDecodeBytes,
  scriptDecodeData,
  scriptDecodeFold,
  scriptDecodeList,
  scriptDecodeTerm,
  scriptDecodeValue,
) where

import Midgard.Lib.Context (
  pfindInput,
  pindexFrom0,
  pinlineDatum,
  pinput,
  pisSingleToken,
  pnoReferenceScript,
  poutput,
  pquantity,
  pscriptContext,
  pscriptHashOf,
  pscriptUnstaked,
  ptokens,
  ptokensPresent,
 )
import Midgard.Lib.Availability (pisBytes, pisInt, pisRecord)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pevaluated, pguard, pguardNot, pisEmpty, pnonEmpty, punpair, (#&&), (#||))
import Midgard.Lib.ScriptDecode.BytesStep (pbytesStep, pisBytesControl)
import Midgard.Lib.ScriptDecode.DataStep (pdataStep, pisDataControl)
import Midgard.Lib.ScriptDecode.FoldStep (pfoldStep, pisFoldControl)
import Midgard.Lib.ScriptDecode.ListStep (pisListControl, plistStep)
import Midgard.Lib.ScriptDecode.Machine (
  controlDone,
  controlRefused,
  emptyStackRoot,
  languageMidgardV1,
  languagePlutusV3,
  linkFrom,
  linkPosition,
  linkTo,
  machineControl,
  machineOpenTerm,
  machineVersion,
  pmachineHash,
  prunTokenName,
  pscriptHash,
  pstagedBytes,
  runByteLength,
  runFlatLength,
  runFlatStart,
  runLanguage,
  runMachine,
  runScriptHash,
  stakeLinks,
  stakeRun,
 )
import Midgard.Lib.ScriptDecode.Stake (pstake)
import Midgard.Lib.ScriptDecode.TermStep (pisTermControl, ptermStep)
import Midgard.Lib.ScriptDecode.ValueStep (pisValueControl, pvalueStep)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data (Data (B, Constr, I))

{- | @script_decode_v1@. Parameter: @stakers@, the class stakers' script
hashes. Then the script context.
-}
scriptDecode :: Term s (PData :--> PData :--> PUnit)
scriptDecode = plam $ \stakers ctx ->
  pscriptContext ctx $ \tx redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ plet (pasByteStr # pat 0 purposeFields) $ \policy ->
          pconstr redeemer $ \arm fields ->
            pcaseInt arm [pbind policy tx fields, pfinish policy tx fields]
      , pnonEmpty purposeFields $ \ownRef _ ->
          pspend (pasList # stakers) ownRef tx redeemer
      ]

-- Raw builtins ----------------------------------------------------------------

-- | The byte at an index, as an integer.
pindexByte :: Term s (PByteString :--> PInteger :--> PInteger)
pindexByte = punsafeBuiltin PLC.IndexByteString

-- | @bytearray_to_integer(True, bytes)@: big-endian.
pbigEndian :: Term s (PByteString :--> PInteger)
pbigEndian = phoistAcyclic $ plam $ \bytes -> pbyteStringToInteger # pmostSignificantFirst # bytes

-- Shared checks -----------------------------------------------------------------

-- | Whether a resolved output pays to @Script(policy)@, whatever its stake part.
pownCredential :: Term s (PByteString :--> PData :--> PBool)
pownCredential = phoistAcyclic $ plam $ \policy resolved ->
  pconstr (pat 0 (pconstrFields (pat 0 (pconstrFields resolved)))) $ \tag fields ->
    tag #== 1 #&& pasByteStr # pat 0 fields #== policy

-- | @own_inputs(inputs, policy) == []@.
pnoOwnInput :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pnoOwnInput = phoistAcyclic $ pfix $ \self -> plam $ \policy inputs ->
  pcaseList inputs (pconstant True) $ \input rest ->
    pinput input $ \_ resolved ->
      pif (pownCredential # policy # resolved) (pconstant False) (self # policy # rest)

{- | @expect [run_input] = own_inputs(inputs, policy)@: the resolved output of
the one input at @Script(policy)@. None, or a second one, fails.
-}
ponlyOwnInput :: Term s (PByteString :--> PBuiltinList PData :--> PData)
ponlyOwnInput = phoistAcyclic $ pfix $ \self -> plam $ \policy inputs ->
  pnonEmpty inputs $ \input rest ->
    pinput input $ \_ resolved ->
      pif
        (pownCredential # policy # resolved)
        (pguard (pnoOwnInput # policy # rest) resolved)
        (self # policy # rest)

-- | @dict.to_pairs(assets.tokens(value, policy)) == [Pair(name, 1)]@.
pholdsOnly :: Term s (PByteString :--> PByteString :--> PData :--> PBool)
pholdsOnly = phoistAcyclic $ plam $ \policy name value ->
  -- L3: the Ada entry is first; the policy is a script hash, never Ada's.
  pnonEmpty (pasMap # value) $ \_ rest -> pisSingleToken # name # 1 # (ptokens # policy # rest)

{- | @is_own_output@ without its datum: the output sits at @Script(policy)@
with no stake credential, carries no reference script, and holds exactly the
one token @name@ of this policy. The last argument checks the inline datum. A
negative index, one past the end, or a datum that is not inline fails.
-}
pownOutput :: Term s (PByteString :--> PByteString :--> PData :--> (PData :--> PBool) :--> PUnit)
pownOutput = phoistAcyclic $ plam $ \policy name output datumHolds ->
  poutput output $ \address value datum referenceScript ->
    pcheck
      ( pscriptUnstaked # policy # address
          #&& pnoReferenceScript referenceScript
          #&& pholdsOnly # policy # name # value
          #&& datumHolds # pinlineDatum datum
      )

{- | @run_of@: the run an input holds, under exactly its own run token. The
datum is read by position (D1): the continuation gets the script hash, the
run token's name and the fields after the hash, read with 'afterHash'. A
run's datum is written only by 'pbind' and 'pwalk', which fix its shape.
-}
prun ::
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  (Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s b) ->
  Term s b
prun policy value datum k =
  pnonEmpty (pconstrFields (pinlineDatum datum)) $ \scriptHashD rest ->
    plet (pasByteStr # scriptHashD) $ \scriptHash ->
      plet (prunTokenName scriptHash) $ \name ->
        pguard (pholdsOnly # policy # name # value) (k scriptHash name rest)

-- | The position of a run field among the fields after the script hash, the first.
afterHash :: Integer -> Integer
afterHash position
  | runScriptHash == 0 && position > 0 = position - 1
  | otherwise = error "afterHash: the script hash is the run's first field"

-- Bind ------------------------------------------------------------------------

-- | @initial_machine_v1()@.
initialMachine :: Data
initialMachine = machineWith (Constr 0 [Constr 0 [I 0], I 0, I 0, I 0, I 1, Constr 0 []])

-- | The initial machine refused with @class_cbor_not_bytes@ at offset 0.
notBytesMachine :: Data
notBytesMachine = machineWith (Constr 19 [I 1, I 0])

machineWith :: Data -> Data
machineWith control = Constr 0 [I 0, I 0, I 0, I 0, Constr 0 [], B emptyStackRoot, control]

{- | @parse_wrapper_v1@ with @initial_run_v1@: passes the run's flat start,
flat length and machine. A definite CBOR byte string head (major type 2,
additional information at most 27, a non-minimal length accepted) whose
length fits is @Wrapped@; anything else is @NotBytes@.
-}
pwrapper :: Term s PByteString -> Term s PInteger -> Term s (PInteger :--> PInteger :--> PData :--> PBool) -> Term s PBool
pwrapper bytes len k =
  plet (pdelay (k # 0 # 0 # pconstant notBytesMachine)) $ \notBytes ->
    pif (len #== 0) (pforce notBytes) $
      plet (pindexByte # bytes # 0) $ \initial ->
        -- `initial / 32 == 2 && initial % 32 <= 27`.
        pif (64 #<= initial #&& initial #<= 91) (pwrapped (pforce notBytes) initial) (pforce notBytes)
  where
    pwrapped notBytes initial =
      plet (initial - 64) $ \additional ->
        plet (pif (additional #< 24) 0 (pif (additional #== 24) 1 (pif (additional #== 25) 2 (pif (additional #== 26) 4 8)))) $ \width ->
          pif (len #< 1 + width) notBytes $
            plet (pif (width #== 0) additional (pbigEndian # (psliceBS # 1 # width # bytes))) $ \flatLength ->
              pif (len #< 1 + width + flatLength) notBytes (k # (1 + width) # flatLength # pconstant initialMachine)

{- | @Bind { language, staging, run_output }@: a run opened for the hash of the
staged bytes, at the output @run_output@, under the one token this mint
creates.

The run datum is a write, checked exactly: @Constr 0@ with the six fields of
@initial_run_v1@, the machine equal as @Data@ to the initial one. The stakers
cast it as @RunHeader@ (constructor 0, six fields, bytes and four integers)
and every later @Walk@ and @Finish@ reads it by position.
-}
pbind :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pbind policy tx fields =
  pats [0, 1, 2] fields $ \case
    [languageD, stagingD, runOutputD] ->
      pats [0, 1, 2, 4] tx $ \case
        [inputsD, refsD, outputsD, mintD] ->
          plet (pasInt # languageD) $ \language ->
            pguard (language #== pconstant languagePlutusV3 #|| language #== pconstant languageMidgardV1) $
              -- A bind spends no run, so every token of this policy it touches
              -- is the one it mints.
              pguard (pnoOwnInput # policy # (pasList # inputsD)) $
                plet (pstagedBytes # (pasList # refsD) # (pasList # stagingD)) $ \bytes ->
                  plet (pscriptHash language bytes) $ \scriptHash ->
                    plet (prunTokenName scriptHash) $ \name ->
                      -- L15: this policy is in the mint field.
                      pguard (pisSingleToken # name # 1 # (ptokensPresent # policy # (pasMap # mintD))) $
                        plet (pasInt # runOutputD) $ \runOutput ->
                          pownOutput # policy # name # pindexFrom0 runOutput (pasList # outputsD) #$ plam $ \datum ->
                            plet (plengthBS # bytes) $ \len ->
                              pwrapper bytes len $ plam $ \flatStart flatLength machine ->
                                pisRecord
                                  0
                                  [ pisBytes scriptHash
                                  , pisInt language
                                  , pisInt flatStart
                                  , pisInt flatLength
                                  , pisInt len
                                  , (#== machine)
                                  ]
                                  datum
        _ -> perror
    _ -> perror

-- Finish ----------------------------------------------------------------------

{- | @Finish { record_output }@: the one run the transaction spends is
finished; its token is burnt and the record token @H@ minted onto
@record_output@ with the run's verdict.

The record is a write, checked exactly: @Decoded@ is constructor 0 with five
fields, @Refused@ constructor 1 with four, each of its kind. Readers
(@record_at_v1@, the script-decoding fault proofs) cast it in full and trust
it by its token.
-}
pfinish :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
pfinish policy tx fields =
  pats [0, 2, 4] tx $ \case
    [inputsD, outputsD, mintD] ->
      poutput (ponlyOwnInput # policy # (pasList # inputsD)) $ \_ value datum _ ->
        prun policy value datum $ \scriptHash name rest ->
          -- L15: this policy is in the mint field.
          pguard (pfinishMint scriptHash name (ptokensPresent # policy # (pasMap # mintD))) $
            plet (pasInt # pat 0 fields) $ \recordOutput ->
              pownOutput # policy # scriptHash # pindexFrom0 recordOutput (pasList # outputsD) #$ plam $
                precordOf scriptHash rest
    _ -> perror

{- | @minted == [(H, 1), (R ++ H, -1)]@ in either order. L7 sorts the names;
which comes first depends on the first byte of @H@.
-}
pfinishMint :: Term s PByteString -> Term s PByteString -> Term s (PBuiltinList (PBuiltinPair PData PData)) -> Term s PBool
pfinishMint scriptHash name minted =
  pnonEmpty minted $ \first afterFirst ->
    pnonEmpty afterFirst $ \second afterSecond ->
      pisEmpty afterSecond
        #&& punpair
          first
          ( \firstName firstQuantity ->
              punpair second $ \secondName secondQuantity ->
                plet (pasInt # firstQuantity) $ \q ->
                  pif
                    (q #== 1)
                    (pasByteStr # firstName #== scriptHash #&& pasByteStr # secondName #== name #&& pasInt # secondQuantity #== -1)
                    (q #== -1 #&& pasByteStr # firstName #== name #&& pasByteStr # secondName #== scriptHash #&& pasInt # secondQuantity #== 1)
          )

{- | @record_of_v1@ compared with the written record. The run's fields after
its hash are read by position: the language, and the machine's version, open
term flag and control. A control other than @CDone@ or @CRefused@ fails.
-}
precordOf :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PData -> Term s PBool
precordOf scriptHash rest record =
  pats [afterHash runLanguage, afterHash runMachine] rest $ \case
    [languageD, machineD] ->
      plet (pasInt # languageD) $ \language ->
        pats [machineVersion, machineOpenTerm, machineControl] (pconstrFields machineD) $ \case
          [versionD, openTermD, controlD] ->
            pconstr controlD $ \control controlFields ->
              let done = pdecoded language (pasInt # versionD) openTermD (pasByteStr # pat 0 controlFields)
                  refusedRecord = pats [0, 1] controlFields $ \case
                    [classD, offsetD] ->
                      pisRecord 1 [pisBytes scriptHash, pisInt language, pisInt (pasInt # classD), pisInt (pasInt # offsetD)] record
                    _ -> perror
               in pcaseInt
                    control
                    [ if i == controlDone then done else if i == controlRefused then refusedRecord else perror
                    | i <- [0 .. max controlDone controlRefused]
                    ]
          _ -> perror
    _ -> perror
  where
    -- `9 * major + 3 * minor + patch`: the version is available (1.0.0 or
    -- 1.1.0) exactly when it is 9 or 12, under floor or truncating division.
    pdecoded language version openTermD termRoot =
      plet (version #== 9) $ \v100 ->
        plet (version #== 12) $ \v110 ->
          pisRecord
            0
            [ pisBytes scriptHash
            , pisInt language
            , pisInt (pif v100 0 (pif v110 1 (-1)))
            , pisBytes termRoot
            , pisInt
                ( pif
                    (v100 #|| v110)
                    (pif (pconstr openTermD (\tag _ -> tag #== 1)) 11 0)
                    5
                )
            ]
            record

-- Spend -----------------------------------------------------------------------

{- | The spend handler: the spent input must hold a run ('prun'); then
@Walk { run_output }@ or @Close@.
-}
pspend :: Term s (PBuiltinList PData) -> Term s PData -> Term s (PBuiltinList PData) -> Term s PData -> Term s PUnit
pspend stakers ownRef tx redeemer =
  pats [0, 2, 4, 9] tx $ \case
    [inputsD, outputsD, mintD, redeemersD] ->
      plet (pasList # inputsD) $ \inputs ->
        poutput (pfindInput # ownRef # inputs) $ \address value datum _ ->
          -- L15: the spent output pays to this script, so its credential is a
          -- script hash.
          plet (pscriptHashOf address) $ \policy ->
            prun policy value datum $ \scriptHash name rest ->
              pconstr redeemer $ \arm fields ->
                pcaseInt
                  arm
                  [ plet (pasInt # pat 0 fields) $
                      pwalk stakers ownRef inputs (pasList # outputsD) (pasMap # redeemersD) policy scriptHash name rest
                  , -- Close: the run's token is burnt, which runs this policy's
                    -- mint handler; only Finish burns it.
                    pcheck (pquantity # name # (ptokens # policy # (pasMap # mintD)) #== -1)
                  ]
    _ -> perror

{- | @Walk { run_output }@: the stakers' links chain the spent machine's hash
to another, and the successor at @run_output@ is the same run at that
machine.

The successor is a write, checked exactly: @Constr 0@ with six fields, the
first five equal to the spent run's and of their kinds, the machine the
preimage of the chain's end. The stakers cast it as @RunHeader@; the next
@Walk@ and @Finish@ read it by position.
-}
pwalk ::
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PUnit
pwalk stakers ownRef inputs outputs redeemers policy scriptHash name rest runOutput =
  -- One run per transaction: the spent input is the only one at this script
  -- (L15 puts it there). No token of this policy is minted: Bind refuses a
  -- spent run and Finish needs a finished one, whose machine no staker
  -- segment starts from.
  pevaluated (ponlyOwnInput # policy # inputs) $
    pats (afterHash <$> [runLanguage, runFlatStart, runFlatLength, runByteLength, runMachine]) rest $ \case
      [languageD, flatStartD, flatLengthD, byteLengthD, machineD] ->
        plet (pmachineHash machineD) $ \from ->
          plet (pchainEnd stakers ownRef redeemers from) $ \to ->
            pguardNot (to #== from) $
              pownOutput # policy # name # pindexFrom0 runOutput outputs #$ plam $
                pisRecord
                  0
                  [ pisBytes scriptHash
                  , pisInt (pasInt # languageD)
                  , pisInt (pasInt # flatStartD)
                  , pisInt (pasInt # flatLengthD)
                  , pisInt (pasInt # byteLengthD)
                  , \nextMachine -> pmachineHash nextMachine #== to
                  ]
      _ -> perror

-- The segment chain ---------------------------------------------------------------

{- | @chain_end@: the machine hash the stakers' links reach from @from@.

The links of each staker of @stakers@ that has a redeemer under
@Withdraw(Script(staker))@ form one chain; every such redeemer must name the
spent run. A redeemer of any other purpose or script is not read.
-}
pchainEnd ::
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList (PBuiltinPair PData PData)) ->
  Term s PByteString ->
  Term s PByteString
pchainEnd stakers ownRef redeemers from =
  pnonEmpty (pconstrFields ownRef) $ \ownIdD afterId ->
    plet (pasByteStr # ownIdD) $ \ownId ->
      plet (pasInt # pat 0 afterId) $ \ownIndex ->
        pfollow # 0 # from # (pchains stakers ownId ownIndex # redeemers)

{- | The chains, one per staker redeemer, in no particular order: 'pfollow'
takes each position from whichever chain holds it, so the order of the chains
changes nothing.
-}
pchains :: Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s (PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList (PBuiltinList PData))
pchains stakers ownId ownIndex = pfix $ \self -> plam $ \redeemers ->
  pcaseList redeemers (pcon PNil) $ \entry rest ->
    punpair entry $ \purpose redeemer ->
      pconstr purpose $ \purposeTag purposeFields ->
        -- `Withdraw(credential)` is constructor 2 of `ScriptPurpose`.
        pif
          (purposeTag #== 2)
          ( pconstr (pat 0 purposeFields) $ \credentialTag credentialFields ->
              pif
                (credentialTag #== 1)
                -- A `stakers` list naming a script twice gives Aiken's `foldr` two
                -- copies of its chain, which fail on any link, and this port one:
                -- the list is a deployment parameter that names each staker once.
                ( pif
                    (pmember # (pasByteStr # pat 0 credentialFields) # stakers)
                    (pconsBuiltin # plinksOf redeemer # (self # rest))
                    (self # rest)
                )
                (self # rest)
          )
          (self # rest)
  where
    -- `expect [run, links, ..]` with `run == own_ref`: the redeemer's run is
    -- exactly `Constr 0 [B id, I index]`, as the ledger builds `own_ref`.
    plinksOf redeemer =
      pats [stakeRun, stakeLinks] (pconstrFields redeemer) $ \case
        [run, linksD] ->
          pguard
            ( pconstr run $ \runTag runFields ->
                runTag #== 0
                  #&& pnonEmpty
                    runFields
                    ( \idD afterIdD ->
                        pnonEmpty afterIdD $ \indexD afterIndexD ->
                          pisEmpty afterIndexD #&& pasByteStr # idD #== ownId #&& pasInt # indexD #== ownIndex
                    )
            )
            (pasList # linksD)
        _ -> perror

-- | Whether the bytes occur in a list of byte strings.
pmember :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pmember = phoistAcyclic $ pfix $ \self -> plam $ \wanted xs ->
  pcaseList xs (pconstant False) $ \x rest ->
    pif (pasByteStr # x #== wanted) (pconstant True) (self # wanted # rest)

{- | @follow@ with @take_link@: from @position@ 0, the link at each position is
taken from the head of the chain that holds it, starts where the previous
link ends, and moves the hash to its end. The walk ends when every chain is
spent. A chain whose head is at another position when no chain holds the
current one fails, as @take_link@'s @expect Some@ does: so the links tile
positions 0, 1, ... once each, each chain in ascending order.

A link is read by position: @position@, @from@, @to@ (D1: a fourth field
reaches nothing).
-}
pfollow :: Term s (PInteger :--> PByteString :--> PBuiltinList (PBuiltinList PData) :--> PByteString)
pfollow = phoistAcyclic $ pfix $ \self -> plam $ \position from chains ->
  ( pfix $ \scan -> plam $ \remaining skipped ->
      pcaseList
        remaining
        (pguard (pisEmpty skipped) from)
        ( \chain others ->
            pcaseList chain (scan # others # skipped) $ \link more ->
              pats [linkPosition, linkFrom, linkTo] (pconstrFields link) $ \case
                [atD, linkFromD, linkToD] ->
                  pif
                    (pasInt # atD #== position)
                    ( pguard (pasByteStr # linkFromD #== from) $
                        self # (position + 1) # (pasByteStr # linkToD) # (pconsBuiltin # more # (pprepend # skipped # others))
                    )
                    (scan # others # (pconsBuiltin # chain # skipped))
                _ -> perror
        )
  )
    # chains
    # pcon PNil

-- | The elements of the first list, in reverse, in front of the second.
pprepend :: Term s (PBuiltinList (PBuiltinList PData) :--> PBuiltinList (PBuiltinList PData) :--> PBuiltinList (PBuiltinList PData))
pprepend = phoistAcyclic $ pfix $ \self -> plam $ \xs ys ->
  pcaseList xs ys $ \x rest -> self # rest # (pconsBuiltin # x # ys)

-- Class stakers ---------------------------------------------------------------

-- | @script_decode_bytes_v1@: no parameter, then the script context.
scriptDecodeBytes :: Term s (PData :--> PUnit)
scriptDecodeBytes = pstake pisBytesControl pbytesStep

-- | @script_decode_data_v1@: no parameter, then the script context.
scriptDecodeData :: Term s (PData :--> PUnit)
scriptDecodeData = pstake pisDataControl pdataStep

-- | @script_decode_fold_v1@: no parameter, then the script context.
scriptDecodeFold :: Term s (PData :--> PUnit)
scriptDecodeFold = pstake pisFoldControl pfoldStep

-- | @script_decode_list_v1@: no parameter, then the script context.
scriptDecodeList :: Term s (PData :--> PUnit)
scriptDecodeList = pstake pisListControl plistStep

-- | @script_decode_term_v1@: no parameter, then the script context.
scriptDecodeTerm :: Term s (PData :--> PUnit)
scriptDecodeTerm = pstake pisTermControl ptermStep

-- | @script_decode_value_v1@: no parameter, then the script context.
scriptDecodeValue :: Term s (PData :--> PUnit)
scriptDecodeValue = pstake pisValueControl pvalueStep
