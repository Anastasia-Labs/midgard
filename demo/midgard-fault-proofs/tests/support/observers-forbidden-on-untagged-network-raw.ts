/**
 * Raw submitters and fixtures for the `observersForbiddenOnUntaggedNetwork`
 * lifecycle. The raw submitters skip the off-chain closure and state guards
 * so an honest verdict or a mutated authentication seam reaches the applied
 * validator and is refused there, never by a builder.
 */

export {
  buildAcceptedObserverInclusions,
  buildForcedObserverLeaf,
  compactCborHex,
  type ForcedObserverLeaf,
  observerHashes,
  type ObserverShape,
  observerShape,
  submitObserversForbiddenStep01ForcedRaw,
  transactionIdOf,
  witnessSetCompactCborHex,
} from "./observers-forbidden-on-untagged-network-raw.submit-observers-forbidden-step01-forced-raw.js";
export {
  mutateCertifiedCarriage,
  mutateCompactSource,
  mutateRawUtxoCarriage,
  submitObserversForbiddenStep02Raw,
} from "./observers-forbidden-on-untagged-network-raw.submit-observers-forbidden-step02-raw.js";
