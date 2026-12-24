{- | Port of @onchain/aiken/validators/field-grammar-certificate.ak@: the
field grammar certificate, built over one or more transactions by walking a
variable-width field's §5.1 envelope one batch at a time.

One script for the @mint@ and @spend@ handlers; every other purpose fails.
The policy id and the spend credential are the same hash. @Open@ mints the
one token into an output whose datum is the first batch's result; @Advance@
moves it into an output whose datum is the next batch's result; @Retire@
only burns; @Reclaim@ releases a certificate to its owner when no output
keeps the token.

The parameter is the field-preimage certificate policy, which the door needs
for a tier-3 field.
-}
module Midgard.Validators.FieldGrammarCertificate (fieldGrammarCertificate) where

import Midgard.Lib.Context (
  pfindInput,
  pindexFrom0,
  pinlineDatum,
  pisSingleToken,
  plovelace,
  pnoReferenceScript,
  poutput,
  pquantityIn,
  pscriptContext,
  pscriptHashOf,
  pscriptUnstaked,
  psignedBy,
  ptokens,
  ptokensPresent,
  phasPolicy,
 )
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pfieldsN, pguard, pguardNot, pinvert, pisEmpty, pnonEmpty, punpair, (#&&))
import Midgard.Lib.NativeTx.Compact (pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.FieldAccess (ProvisionalView (..), popenMaterialisedResumableField)
import Midgard.Lib.NativeTx.FieldGrammarCertification (fieldGrammarCertificateAssetName, fieldGrammarWaypointInterval, pcertifyFieldGrammar)
import Midgard.Lib.NativeTx.MachineWalk (pgrammarCheckpointHash, pgrammarCheckpointPrefix, presumeGrammarCheckpoint)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @field_grammar_certificate(field_preimage_certificate_policy_id)@.
fieldGrammarCertificate :: Term s (PData :--> PData :--> PUnit)
fieldGrammarCertificate = plam $ \fpPolicyData ctx ->
  plet (pasByteStr # fpPolicyData) $ \fpPolicy ->
    pscriptContext ctx $ \tx redeemer purpose purposeFields ->
      pcaseInt
        purpose
        [ plet (pasByteStr # pat 0 purposeFields) $ \own ->
            -- D1: the constructor selects the arm; Retire's fields are not read.
            pconstr redeemer $ \arm fields -> pcaseInt arm [popen fpPolicy own tx fields, pretire own tx]
        , pspend fpPolicy tx redeemer purposeFields
        ]

assetName :: Term s PByteString
assetName = pconstant fieldGrammarCertificateAssetName

{- | @is_certificate_output@ without the datum: at this script with no stake
credential, no reference script, and exactly one token of this policy, the
constant name. L3: the first entry of the value is Ada.
-}
pisCertificateOutput :: Term s PByteString -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pisCertificateOutput own address value referenceScript =
  pscriptUnstaked # own # address
    #&& pnoReferenceScript referenceScript
    #&& pnonEmpty (pasMap # value) (\_ assets -> pisSingleToken # assetName # 1 # (ptokens # own # assets))

{- | The written datum after its first three fields, against the batch's
result: @datum == InlineDatum(expected)@ by parts. A write under the token,
and the off-chain builders decode it strictly
(@demo/midgard-sdk/src/fraud-proof/field-grammar-certificate.build-unsigned-field-grammar-certificate-programs.ts:182@
among others), so it is exactly @Complete@ (constructor 1) or @InProgress@
(constructor 0) in seven fields of their kinds, each the computed value. The
first three are the caller's.

Takes the constructor index, the fields after the third, the field hash,
the total length, the declared count, the reached index and offset, the
checkpoint prefix (forced only for an incomplete walk), the waypoints and the
batch.
-}
pwrittenTail ::
  Term
    s
    ( PInteger
        :--> PBuiltinList PData
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PDelayed PByteString
        :--> PByteString
        :--> PInteger
        :--> PUnit
    )
pwrittenTail = phoistAcyclic $ plam $ \tag rest fieldHash total declared next offset prefix waypoints batch ->
  pfieldsN 4 rest $ \case
    [writtenHash, writtenTotal, progress, writtenWaypoints] -> \more ->
      pcheck
        ( pisEmpty more
            #&& pasByteStr # writtenHash #== fieldHash
            #&& pasInt # writtenTotal #== total
            #&& pasByteStr # writtenWaypoints #== waypoints
            #&& pif
              (next #== declared)
              (tag #== 1 #&& pasInt # progress #== next)
              -- An incomplete walk covers at least one waypoint interval.
              ( pconstant fieldGrammarWaypointInterval #<= batch
                  #&& tag #== 0
                  #&& pasByteStr # progress #== pgrammarCheckpointHash (pforce prefix) next offset
              )
        )
    _ -> const perror

{- | The tx-id-verified compact structure and the door, shared by both arms:
the field-preimage certificate policy, the source kind, the tx-id, the
compact bytes, the witness-set bytes, the field index, the carriage and the
reference inputs; then the commitment and the view.
-}
pverifiedField ::
  Term
    s
    ( PByteString
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PData
        :--> PBuiltinList PData
        :--> (PByteString :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PUnit)
        :--> PUnit
    )
pverifiedField = phoistAcyclic $ plam $ \fpPolicy sourceKind txId compactCbor witnessSetCbor fieldIndex carriage referenceInputs k ->
  pverifyTxCompactCborV1 sourceKind txId compactCbor $ \view ->
    popenMaterialisedResumableField fpPolicy view txId witnessSetCbor fieldIndex carriage referenceInputs $ \commitment field ->
      k # commitment # field.viewBytes # field.viewTotal # field.viewDeclared # field.viewHeaderLen

-- | The view the door's continuation receives.
withField :: (Term s PByteString -> ProvisionalView s -> Term s PUnit) -> Term s (PByteString :--> PByteString :--> PInteger :--> PInteger :--> PInteger :--> PUnit)
withField k = plam $ \commitment bytes total declared headerLen -> k commitment (ProvisionalView bytes total declared headerLen)

{- | @Open { source_kind, compact_cbor, witness_set_compact_cbor, carriage,
batch, output_index }@.
-}
popen :: Term s PByteString -> Term s PByteString -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PUnit
popen fpPolicy own tx fields =
  pats [1, 2, 4] tx $ \case
    [referenceInputs, outputs, mint] ->
      pats [0 .. 5] fields $ \case
        [sourceKind, compactCbor, witnessSetCbor, carriage, batch, outputIndex] ->
          -- Exactly one token of this policy is minted, the constant name in
          -- quantity one. L15: the policy is in the mint field.
          pguard (pisSingleToken # assetName # 1 # (ptokensPresent # own # (pasMap # mint))) $
            poutput (pindexFrom0 (pasInt # outputIndex) (pasList # outputs)) $ \address value datum referenceScript ->
              pguard (pisCertificateOutput own address value referenceScript) $
                pconstr (pinlineDatum datum) $ \tag datumFields ->
                  -- The owner, tx-id and field index the datum names.
                  pfieldsN 3 datumFields $ \case
                    [ownerData, txIdData, fieldIndexData] -> \rest ->
                      -- The owner must be a key hash, or the deposit is dead.
                      pguard (plengthBS # (pasByteStr # ownerData) #== 28) $
                        plet (pasByteStr # txIdData) $ \txId ->
                          plet (pasInt # fieldIndexData) $ \fieldIndex ->
                            pverifiedField
                              # fpPolicy
                              # (pasInt # sourceKind)
                              # txId
                              # (pasByteStr # compactCbor)
                              # (pasByteStr # witnessSetCbor)
                              # fieldIndex
                              # carriage
                              # (pasList # referenceInputs)
                              #$ withField
                              $ \commitment field ->
                                plet (pasInt # batch) $ \batchCount ->
                                  pcertifyFieldGrammar field 0 field.viewHeaderLen (pconstant "") batchCount $
                                    plam $ \next offset waypoints ->
                                      pwrittenTail
                                        # tag
                                        # rest
                                        # commitment
                                        # field.viewTotal
                                        # field.viewDeclared
                                        # next
                                        # offset
                                        # pdelay (pgrammarCheckpointPrefix txId fieldIndex commitment field.viewTotal field.viewDeclared)
                                        # waypoints
                                        # batchCount
                    _ -> const perror
        _ -> perror
    _ -> perror

{- | @Retire@: every quantity of this policy in the mint field is negative. L15:
the policy is in the mint field; L7: it holds at least one name.
-}
pretire :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PUnit
pretire own tx = pallBurned # (ptokensPresent # own # (pasMap # pat 4 tx))

pallBurned :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PUnit)
pallBurned = phoistAcyclic $ pfix $ \self -> plam $ \tokens ->
  pcaseList tokens (pconstant ()) $ \entry rest ->
    punpair entry $ \_ quantity -> pguard (pasInt # quantity #< 0) (self # rest)

{- | The spend: @expect Some(certificate) = datum@, the spent input's script
hash as the policy, then the arm. The spent datum is read by position (D1).
-}
pspend :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PData -> Term s (PBuiltinList PData) -> Term s PUnit
pspend fpPolicy tx redeemer purposeFields =
  pnonEmpty purposeFields $ \ownRef afterRef ->
    pconstr (pat 0 afterRef) $ \optionTag optionFields ->
      pguard (optionTag #== 0) $
        pats [0, 1, 2, 4, 8] tx $ \case
          [inputs, referenceInputs, outputs, mint, signatories] ->
            -- L15: the spent input is in the inputs and pays to this script.
            plet (pfindInput # ownRef # (pasList # inputs)) $ \ownOutput ->
              plet (pscriptHashOf (pat 0 (pconstrFields ownOutput))) $ \own ->
                plet (pasList # outputs) $ \outputList ->
                  pconstr redeemer $ \arm fields ->
                    pcaseInt
                      arm
                      [ padvance fpPolicy own ownOutput (pat 0 optionFields) (pasList # referenceInputs) outputList mint fields
                      , -- Reclaim: no output keeps the token, and the owner signs.
                        -- D1: Reclaim's fields are not read; the owner is the
                        -- datum's first field whichever its constructor.
                        pguardNot (pheldBy # own # outputList) $
                          pcheck (psignedBy # (pasByteStr # pat 0 (pconstrFields (pat 0 optionFields))) # (pasList # signatories))
                      ]
          _ -> perror

{- | @Advance { source_kind, compact_cbor, witness_set_compact_cbor,
checkpoint, carriage, batch, output_index }@ on an @InProgress@ certificate.
-}
padvance ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PUnit
padvance fpPolicy own ownOutput certificate referenceInputs outputs mint fields =
  pconstr certificate $ \certificateTag certificateFields ->
    -- Only a walk under way advances.
    pguard (certificateTag #== 0) $
      pats [0 .. 6] certificateFields $ \case
        [ownerData, txIdData, fieldIndexData, fieldHashData, totalData, checkpointHashData, waypointsData] ->
          pats [0 .. 6] fields $ \case
            [sourceKind, compactCbor, witnessSetCbor, checkpoint, carriage, batch, outputIndex] ->
              plet (pat 1 (pconstrFields ownOutput)) $ \ownValue ->
                -- Exactly one certificate moves: the spent input holds one
                -- token, nothing of this policy is minted, and the outputs
                -- hold one between them. L3: the Ada entry is first.
                pguard
                  ( pnonEmpty (pasMap # ownValue) (\_ assets -> pisSingleToken # assetName # 1 # (ptokens # own # assets))
                      #&& pinvert (phasPolicy # own # (pasMap # mint))
                      #&& pheldCount # own # outputs #== 1
                  )
                  $ plet (pasByteStr # txIdData)
                  $ \txId ->
                    plet (pasInt # fieldIndexData) $ \fieldIndex ->
                      plet (pasByteStr # fieldHashData) $ \fieldHash ->
                        pverifiedField
                          # fpPolicy
                          # (pasInt # sourceKind)
                          # txId
                          # (pasByteStr # compactCbor)
                          # (pasByteStr # witnessSetCbor)
                          # fieldIndex
                          # carriage
                          # referenceInputs
                          #$ withField
                          $ \commitment field ->
                            -- The checkpoint's commitment is the datum's.
                            pguard (commitment #== fieldHash) $
                              presumeGrammarCheckpoint (pasByteStr # checkpointHashData) (pasByteStr # checkpoint) $ \prefix next offset ->
                                -- S3: the datum's waypoints are those the walk wrote
                                -- with this checkpoint, one entry per interval begun
                                -- (`expect bytearray.length(waypoints) == ...` cannot fail).
                                plet (pasByteStr # waypointsData) $ \waypoints ->
                                  plet (pasInt # batch) $ \batchCount ->
                                    pcertifyFieldGrammar field next offset waypoints batchCount $
                                          plam $ \reached reachedOffset grown ->
                                            poutput (pindexFrom0 (pasInt # outputIndex) outputs) $ \address value datum referenceScript ->
                                              -- The deposit only grows. L3: the Ada entry is first.
                                              pguard (pisCertificateOutput own address value referenceScript #&& plovelace ownValue #<= plovelace value) $
                                                pconstr (pinlineDatum datum) $ \tag datumFields ->
                                                  pfieldsN 3 datumFields $ \case
                                                    [writtenOwner, writtenTxId, writtenFieldIndex] -> \rest ->
                                                      pguard
                                                        ( pasByteStr # writtenOwner #== pasByteStr # ownerData
                                                            #&& pasByteStr # writtenTxId #== txId
                                                            #&& pasInt # writtenFieldIndex #== fieldIndex
                                                        )
                                                        $ pwrittenTail
                                                          # tag
                                                          # rest
                                                          # fieldHash
                                                          # (pasInt # totalData)
                                                          # field.viewDeclared
                                                          # reached
                                                          # reachedOffset
                                                          # pdelay prefix
                                                          # grown
                                                          # batchCount
                                                    _ -> const perror
            _ -> perror
        _ -> perror

-- | The quantity of the certificate token over the outputs.
pheldCount :: Term s (PByteString :--> PBuiltinList PData :--> PInteger)
pheldCount = phoistAcyclic $ plam $ \own ->
  pfix $ \self -> plam $ \outputs ->
    pcaseList outputs 0 $ \output rest ->
      pquantityIn # own # assetName # pat 1 (pconstrFields output) + self # rest

-- | Whether some output holds the certificate token.
pheldBy :: Term s (PByteString :--> PBuiltinList PData :--> PBool)
pheldBy = phoistAcyclic $ plam $ \own ->
  pfix $ \self -> plam $ \outputs ->
    pcaseList outputs (pconstant False) $ \output rest ->
      pif (pquantityIn # own # assetName # pat 1 (pconstrFields output) #== 0) (self # rest) (pconstant True)
