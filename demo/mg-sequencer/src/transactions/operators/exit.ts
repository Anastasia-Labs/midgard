/**
 * Node-side programs behind the operator exit verbs: voluntary and forced
 * retirement, bond recovery, and duplicate-registration slashing. Each program
 * reads the live directory, refuses locally with a plain reason when the
 * ledger would refuse anyway, runs the funding preflight, then builds, signs,
 * and submits through the SDK builder.
 */

export {
  configuredOperatorEconomicsProgram,
  EXIT_VALIDITY_LOOKBACK_SLOTS,
  type ExitValidityWindow,
  exitValidityWindow,
  OPERATOR_TX_VALIDITY_WINDOW_MS,
  type OperatorEconomics,
  type OperatorExitError,
  OperatorExitRefusal,
  type OperatorScriptFamily,
  type OperatorScriptRefs,
  resolveOperatorScriptRefsProgram,
  type RetirementSubmission,
} from "./exit.resolve-operator-script-refs-program.js";
export {
  type BondRecoverySubmission,
  type DuplicateSlashSubmission,
  recoverOperatorBondProgram,
  retireOperatorProgram,
} from "./exit.retire-operator-program.js";
export {
  selectDuplicateRegistration,
  slashDuplicateOperatorProgram,
} from "./exit.slash-duplicate-operator-program.js";
