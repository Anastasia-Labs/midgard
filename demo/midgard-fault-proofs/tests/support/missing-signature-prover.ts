/**
 * Consumer-agnostic proving core for the `missing-signature` family.
 *
 * The core is deliberately a small state-machine over the four step
 * addresses.  Chain state, rather than a local checkpoint, is authoritative:
 * every invocation reconstructs the position from the computation-thread
 * asset name and resumes from the holding address.  An unexpected failure is
 * returned as `stalled`; cancellation remains an explicit prover operation.
 */

import "./missing-signature-prover.assert-evidence-coherent.js";
import "./missing-signature-prover.run-missing-signature-prover.js";
import "./missing-signature-prover.prove-missing-signature-fault.js";
export {
  locateMissingSignatureThread,
  MISSING_SIGNATURE_PROVER_POLICY_DEFAULTS,
  type MissingSignatureFieldCertificates,
  type MissingSignatureProofOutcome,
  type MissingSignatureProverDeps,
  type MissingSignatureProverEvent,
  type MissingSignatureProverEvidence,
  type MissingSignatureProverObservations,
  type MissingSignatureProverPolicy,
  type MissingSignatureReferenceScripts,
  type MissingSignatureSubjectEvidence,
  type MissingSignatureThreadPosition,
} from "./missing-signature-prover.assert-evidence-coherent.js";
export { proveMissingSignatureFault } from "./missing-signature-prover.prove-missing-signature-fault.js";
export { runMissingSignatureProver } from "./missing-signature-prover.run-missing-signature-prover.js";
