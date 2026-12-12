export {
  addrWitnessKeyHashes,
  addrWitnessMetadata,
  applyAddrWitnessesToTx,
  decodeAddrWitnesses,
  decodeImportAddrWitnesses,
  type MidgardPartialWitnessBundleV1,
  nonEmptyBytesFromHex,
  normalizeVKeyWitnessInput,
  type PartialWitnessBundleInput,
  signMidgardNativeTx,
  type VKeyWitnessInput,
} from "./witness-bundle.decode-import-addr-witnesses.js";
export {
  assertPartialBundleMatchesTx,
  decodePartialWitnessBundle,
  encodePartialWitnessBundle,
  parsePartialWitnessBundle,
  partialWitnessBundleFromWitnesses,
} from "./witness-bundle.normalize-partial-witness-bundle.js";
export {
  estimatedSignedTxByteLength,
  withEstimatedAddrWitnesses,
} from "./witness-bundle.with-estimated-addr-witnesses.js";
