export {
  type FromTxOptions,
  type ImportedTxInput,
  type UtxoNormalizer,
} from "./imported-tx.normalize-resolved-spend-inputs.js";
export {
  assertExpectedAddrWitnesses,
  decodeFromTxInput,
  importedTxMetadata,
  localUtxoAt,
  localUtxosFromTx,
  referenceOutputsByOutRef,
  type ResolvedReferenceInputContext,
  resolveImportedReferenceInputs,
} from "./imported-tx.resolve-imported-reference-inputs.js";
