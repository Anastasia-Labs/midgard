/**
 * Execution-unit costs that production planners and cost estimates rely on.
 *
 * The entries of `script-budgets.json` were measured on the retired Aiken
 * contracts, which is why each is named after an Aiken test (`module/test`).
 * Nothing measures them against the Plutarch contracts, in CI or elsewhere, so
 * an entry is an estimate, not a proven bound. A transaction that is really
 * over a ledger limit fails the emulator test that submits it.
 *
 * An entry with `aboveBasis` records work that does not fit in one L1
 * transaction, and says why.
 */
import table from "./script-budgets.json" with { type: "json" };

/** Memory and CPU execution units. */
type ScriptExecutionUnits = {
  readonly mem: number;
  readonly cpu: number;
};

/**
 * The execution basis every protocol cost is held to: 20% under the supported
 * L1 per-transaction limits (`MIDGARD_CONSENSUS_LIMITS`), the reliability
 * reserve of `docs/spec/protocol-decisions.md#execution-basis`.
 */
export const SCRIPT_BUDGET_BASIS: ScriptExecutionUnits = Object.freeze({
  mem: 13_200_000,
  cpu: 8_000_000_000,
});

// Declarations name the table through this binding, which declaration emit
// spells out as a type; naming the JSON module there would leak its contents
// into the bundled declarations as JavaScript.
const budgets = table.budgets;

type ScriptBudgetName = keyof typeof budgets;

/** The ceiling of one budget. A name the table lacks does not typecheck. */
export const scriptBudget = (name: ScriptBudgetName): ScriptExecutionUnits =>
  budgets[name].ceiling;
