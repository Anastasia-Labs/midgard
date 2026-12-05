import {
  FraudProofComputationThreadStepDatum,
  NonExistentInputStep02ThreadDatum,
  NonExistentInputStep03ThreadDatum,
  NonExistentInputStep04ThreadDatum,
} from "@al-ft/midgard-sdk/fraud-proof";

import { NON_EXISTENT_INPUT_KIND } from "../non-existent-input/wrongful-rejection.js";
import { NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY } from "./complete-replay.detect-double-withdraws.js";
import { defineLinearFamily } from "./family-definition.family-definition.js";
import {
  inputExistenceRemoval,
  WITNESS_ROLES,
} from "./input-existence.capture-removal.js";
import { inputExistenceTransactionPort } from "./input-existence.create-transaction-port.js";
import { inputExistenceFieldCarriageRequirements } from "./input-existence-field-carriage.js";
import {
  admitLedgerAbsenceArtifact,
  inputExistenceProofForStage,
} from "./ledger-absence-artifact.js";

const { actionInput } = inputExistenceRemoval(NON_EXISTENT_INPUT_KIND);

export const NON_EXISTENT_INPUT_FAMILY_DEFINITION = defineLinearFamily({
  category: "nonExistentInput",
  stepDatumSchemas: [
    FraudProofComputationThreadStepDatum,
    NonExistentInputStep02ThreadDatum,
    NonExistentInputStep03ThreadDatum,
    NonExistentInputStep04ThreadDatum,
  ],
  witnessRoles: WITNESS_ROLES,
  fieldPreimageCertificate: true,
  replayer: () => NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY,
  adapter: {
    kind: "linear",
    transactionPort: inputExistenceTransactionPort(NON_EXISTENT_INPUT_KIND),
  },
  fieldCarriage: inputExistenceFieldCarriageRequirements(
    (action) => actionInput(action).stage === "step_02",
  ),
  proofChunk: (context, { action, artifact }) =>
    inputExistenceProofForStage(
      admitLedgerAbsenceArtifact(artifact, context.signer.paymentKeyHash)
        .prepared,
      actionInput(action).stage as string,
    ),
});
