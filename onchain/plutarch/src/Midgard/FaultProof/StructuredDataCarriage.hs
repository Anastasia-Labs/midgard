{- | Port of @onchain/aiken/lib/midgard/fraud-proofs/structured-data-carriage.ak@
(@midgard/fraud_proofs/structured_data_carriage@): reconstructing arbitrary
Plutus @Data@ from either an inline payload (@InlineEvidence@, constructor 0)
or a recursive @EvidenceTree@ (@StructuredEvidence@, constructor 1) whose
leaves reference inline datums of transaction reference inputs.
-}
module Midgard.FaultProof.StructuredDataCarriage (
  presolve,
  presolveTree,
) where

import Midgard.Lib.Context (pinlineDatum, pinput)
import Midgard.Lib.Data (pat, pcaseInt, pcaseList, pconsPair, pconstr, pconstrFields, pmapData, pnilPairs, pnonEmpty, punpair)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B))

{- | @structured_data_carriage.resolve(evidence, references)@: returns the
inline @Data@ for @InlineEvidence(0)@ or resolves the @EvidenceTree@ against
@references@ for @StructuredEvidence(1)@. Any other constructor tag fails.
-}
presolve :: Term s (PData :--> PBuiltinList PData :--> PData)
presolve = phoistAcyclic $ plam $ \evidence references ->
  pconstr evidence $ \tag fields ->
    pcaseInt
      tag
      [ pat 0 fields
      , presolveTree # pat 0 fields # references
      ]

{- | @resolve_tree(tree, references)@ over the seven @EvidenceTree@
constructors:

* 0 @Reference { index }@
* 1 @Constructor { tag, fields }@
* 2 @ListItems { items }@
* 3 @MapItems { items }@
* 4 @BytesParts { parts }@
* 5 @ListParts { parts }@
* 6 @MapParts { parts }@
-}
presolveTree :: Term s (PData :--> PBuiltinList PData :--> PData)
presolveTree = phoistAcyclic $ plam $ \tree references ->
  plet (pforce (punsafeBuiltin PLC.ListToArray) # references) $ \refArr ->
    let go = pfix $ \self -> plam $ \node ->
          pconstr node $ \tag fields ->
            pcaseInt
              tag
              [ -- 0: Reference { index }
                pinput (pforce (punsafeBuiltin PLC.IndexArray) # refArr # (pasInt # pat 0 fields)) $ \_ output ->
                  pinlineDatum (pat 2 (pconstrFields output))
              , -- 1: Constructor { tag, fields }
                pnonEmpty fields $ \ctorTagData afterTag ->
                  pforgetData (pconstrBuiltin # (pasInt # ctorTagData) # (pasList # (self # pat 0 afterTag)))
              , -- 2: ListItems { items }
                plistData # (pmapDataList # self # (pasList # pat 0 fields))
              , -- 3: MapItems { items }
                pmapData # (pmapPairList # self # (pasMap # pat 0 fields))
              , -- 4: BytesParts { parts }
                pcaseList
                  (pasList # pat 0 fields)
                  (pconstant (B ""))
                  (\first rest -> pfoldBytes # self # (pasByteStr # (self # first)) # rest)
              , -- 5: ListParts { parts }
                plistData # (pflatMapDataList # self # (pasList # pat 0 fields))
              , -- 6: MapParts { parts }
                pmapData # (pflatMapPairList # self # (pasList # pat 0 fields))
              ]
     in go # tree

pmapDataList :: Term s ((PData :--> PData) :--> PBuiltinList PData :--> PBuiltinList PData)
pmapDataList = phoistAcyclic $ plam $ \f ->
  pfix $ \self -> plam $ \xs ->
    pcaseList xs (pcon PNil) $ \x rest ->
      pconsBuiltin # (f # x) # (self # rest)

pmapPairList ::
  Term
    s
    ( (PData :--> PData)
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PBuiltinList (PBuiltinPair PData PData)
    )
pmapPairList = phoistAcyclic $ plam $ \f ->
  pfix $ \self -> plam $ \xs ->
    pcaseList xs pnilPairs $ \entry rest ->
      punpair entry $ \k v ->
        pconsPair # (pmkPairData # (f # k) # (f # v)) # (self # rest)

pfoldBytes :: Term s ((PData :--> PData) :--> PByteString :--> PBuiltinList PData :--> PData)
pfoldBytes = phoistAcyclic $ plam $ \f ->
  pfix $ \self -> plam $ \acc xs ->
    pcaseList xs (pforgetData (pdata acc)) $ \part rest ->
      self # (acc <> (pasByteStr # (f # part))) # rest

pflatMapDataList :: Term s ((PData :--> PData) :--> PBuiltinList PData :--> PBuiltinList PData)
pflatMapDataList = phoistAcyclic $ plam $ \f ->
  let append = pfix $ \app -> plam $ \xs ys ->
        pcaseList xs ys $ \x rest -> pconsBuiltin # x # (app # rest # ys)
   in pfix $ \self -> plam $ \parts ->
        pcaseList parts (pcon PNil) $ \part rest ->
          plet (pasList # (f # part)) $ \items ->
            pcaseList rest items $ \_ _ -> append # items # (self # rest)

pflatMapPairList ::
  Term s ((PData :--> PData) :--> PBuiltinList PData :--> PBuiltinList (PBuiltinPair PData PData))
pflatMapPairList = phoistAcyclic $ plam $ \f ->
  let append = pfix $ \app -> plam $ \xs ys ->
        pcaseList xs ys $ \x rest -> pconsPair # x # (app # rest # ys)
   in pfix $ \self -> plam $ \parts ->
        pcaseList parts pnilPairs $ \part rest ->
          plet (pasMap # (f # part)) $ \pairs ->
            pcaseList rest pairs $ \_ _ -> append # pairs # (self # rest)

pmkPairData :: Term s (PData :--> PData :--> PBuiltinPair PData PData)
pmkPairData = punsafeBuiltin PLC.MkPairData
