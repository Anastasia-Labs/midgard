import type { LucidEvolution } from "@lucid-evolution/lucid";

import type { ResolvedProverSigner } from "../runtime.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  FIELD_PREIMAGE_LENGTH_CONFIG,
  type FieldPreimageLengthLucidBuilders,
  type FieldPreimageLengthReferenceScripts,
  type ManifestBoundFieldPreimageLengthConfig,
  TX_ID,
} from "./config.create-concrete-field-preimage-length-lucid-builders.js";
import type {
  FieldPreimageLengthSubmissionKind,
  PreparedFieldPreimageLengthEvidence,
} from "./workflow.js";

/**
 * Manifest-bound production routing. Direction selects distinct physical
 * scripts at both dispatch and authentication; it can never be supplied by a
 * caller independently of the admitted evidence.
 */
export const createFieldPreimageLengthLucidSubmission = ({
  config,
  builders,
}: {
  readonly config: ManifestBoundFieldPreimageLengthConfig;
  readonly builders: FieldPreimageLengthLucidBuilders;
}): Readonly<{
  submit: (
    action: FieldPreimageLengthSubmissionKind,
    prepared: PreparedFieldPreimageLengthEvidence,
  ) => Promise<LocallyEvaluatedTransaction>;
}> =>
  Object.freeze({
    submit: async (action, prepared) => {
      if (prepared.headerHash !== config.binding.definition.headerHash) {
        throw new Error(
          "field-preimage-length evidence targets a different manifest-bound header",
        );
      }
      const context = Object.freeze({ config, prepared });
      const accepted = prepared.sourceKind === "normal";
      const builder =
        action === "init"
          ? builders.init
          : action === "dispatch"
            ? accepted
              ? builders.dispatchAccepted
              : builders.dispatchForced
            : action === "authenticate"
              ? accepted
                ? builders.authenticateAccepted
                : builders.authenticateForced
              : action === "finalize"
                ? builders.finalize
                : action === "remove"
                  ? builders.remove
                  : action === "cancelDispatch"
                    ? builders.cancelDispatch
                    : action === "cancelAuthentication"
                      ? builders.cancelAuthentication
                      : builders.cancelTerminal;
      const transaction = await builder(context);
      if (!TX_ID.test(transaction.txHash)) {
        throw new Error(
          `field-preimage-length ${action} submitter returned a non-canonical transaction id`,
        );
      }
      return transaction;
    },
  });

/** Builds category contracts from an authenticated binding and checked references. */
export const fieldPreimageLengthConfigFromBinding = (input: {
  readonly binding: ManifestBoundFieldPreimageLengthConfig["binding"];
  readonly lucid: LucidEvolution;
  readonly signer: ResolvedProverSigner;
  readonly referenceScripts: FieldPreimageLengthReferenceScripts;
}): ManifestBoundFieldPreimageLengthConfig => {
  const { binding, referenceScripts } = input;
  const contracts = binding.resolvedContracts.contracts;
  const chain = contracts.fieldPreimageLengthMismatch;
  const certificate = binding.fieldPreimageCertificate;
  if (chain === undefined) {
    throw new Error(
      "field-preimage-length deployment omitted the resolved category chain",
    );
  }
  if (certificate === null) {
    throw new Error(
      "field-preimage-length deployment omitted the field-preimage certificate policy",
    );
  }
  if (
    chain.steps.length !== 4 ||
    chain.steps[0].spendingScriptHash !== chain.firstStep.spendingScriptHash ||
    chain.steps[1].spendingScriptHash !==
      chain.acceptedStep02.spendingScriptHash ||
    chain.steps[2].spendingScriptHash !== chain.forcedStep02.spendingScriptHash
  ) {
    throw new Error(
      "field-preimage-length resolved chain changed its four-script physical topology",
    );
  }
  return Object.freeze({
    schemaVersion: FIELD_PREIMAGE_LENGTH_CONFIG,
    lucid: input.lucid,
    signer: input.signer,
    binding,
    contracts: {
      computationThread: contracts.computationThread,
      fraudProof: contracts.fraudProof,
      fieldPreimageCertificate: {
        policyId: certificate.policyId,
        mintingScript: certificate.mintingScript,
        mintingScriptCBOR: certificate.mintingScript.script,
      },
      fieldPreimageLengthMismatch: chain,
    },
    referenceScripts,
  });
};
