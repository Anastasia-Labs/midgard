/**
 * Shapes, block fixtures and raw submitters for the `observerOrderInvalid`
 * lifecycle. The raw submitters skip the off-chain closure and state guards
 * and expose every prover-supplied value the applied validators authenticate
 * (successor script, field opening, walk checkpoint, successor state, item
 * budget), so an honest verdict or a mutated seam is refused by a validator
 * and never by a builder.
 */

export { witnessSetCompactCborHex } from "./emulator/native-tx.js";
export { mutateCompactSource } from "./observer-order-invalid-raw.mutate-compact-source.js";
export {
  ascendingObservers,
  buildAcceptedObserverInclusions,
  buildForcedObserverLeaf,
  compactCborHex,
  type ForcedObserverLeaf,
  observerAt,
  type ObserverFieldShape,
  observerFieldShape,
  transactionIdOf,
} from "./observer-order-invalid-raw.resolve-observer-opening.js";
export {
  submitObserverOrderInvalidStep01ForcedRaw,
  submitObserverOrderInvalidStep02Raw,
} from "./observer-order-invalid-raw.submit-observer-order-invalid-step02-raw.js";
export {
  mutateCertifiedCarriage,
  mutateRawUtxoCarriage,
  submitObserverOrderInvalidStep03Raw,
  submitObserverOrderInvalidStep04Raw,
} from "./observer-order-invalid-raw.submit-observer-order-invalid-step03-raw.js";
