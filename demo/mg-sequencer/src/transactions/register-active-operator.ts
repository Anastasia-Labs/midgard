/**
 * Operator lifecycle transaction orchestration for register/activate flows.
 * This module is the main off-chain entrypoint for operator-set updates and
 * composes the shared layout and clock helpers extracted from the monolith.
 */

export type { ReferenceScriptCommandName } from "./reference-scripts.js";
export {
  deployReferenceScriptCommandProgram,
  REFERENCE_SCRIPT_COMMAND_NAMES,
} from "./reference-scripts.js";
export {
  activateOperatorProgram,
  activateRegisteredOperatorProgram,
  deregisterOperatorProgram,
  program,
  registerAndActivateOperatorProgram,
  registerOperatorProgram,
} from "./register-active-operator.activate-registered-operator-program.js";
export { OperatorRegistrationRefusal } from "./register-active-operator.to-lifecycle-result.js";
