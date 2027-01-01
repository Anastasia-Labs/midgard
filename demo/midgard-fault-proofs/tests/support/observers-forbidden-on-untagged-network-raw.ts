/**
 * Raw submitters and fixtures for the `observersForbiddenOnUntaggedNetwork`
 * lifecycle. The raw submitters skip the off-chain closure and state guards
 * so an honest verdict or a mutated authentication seam reaches the applied
 * validator and is refused there, never by a builder.
 */

export { witnessSetCompactCborHex } from "./emulator/native-tx.js";
export { mutateCompactSource } from "./observer-order-invalid-raw.mutate-compact-source.js";
export {
  buildAcceptedObserverInclusions,
  buildForcedObserverLeaf,
  compactCborHex,
  type ForcedObserverLeaf,
  transactionIdOf,
} from "./observer-order-invalid-raw.resolve-observer-opening.js";
export {
  mutateCertifiedCarriage,
  mutateRawUtxoCarriage,
} from "./observer-order-invalid-raw.submit-observer-order-invalid-step03-raw.js";
export {
  observerHashes,
  type ObserverShape,
  observerShape,
  submitObserversForbiddenStep01ForcedRaw,
} from "./observers-forbidden-on-untagged-network-raw.submit-observers-forbidden-step01-forced-raw.js";
export { submitObserversForbiddenStep02Raw } from "./observers-forbidden-on-untagged-network-raw.submit-observers-forbidden-step02-raw.js";
