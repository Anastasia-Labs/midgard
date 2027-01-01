export {
  type FromTxOptions,
  type ImportedTxInput,
  nativeInputOutRefs,
  type UtxoNormalizer,
} from "./imported-tx.normalize-resolved-spend-inputs.js";
export {
  assertExpectedAddrWitnesses,
  decodeFromTxInput,
  importedTxMetadata,
  localUtxoAt,
  localUtxosFromTx,
  referenceOutputsByOutRef,
  resolveImportedReferenceInputs,
} from "./imported-tx.resolve-imported-reference-inputs.js";
