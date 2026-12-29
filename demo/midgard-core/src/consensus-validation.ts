export {
  deriveMidgardTxFieldPreimages,
  type MidgardConsensusViolation,
  type MidgardConsensusViolationCode,
  midgardTxFieldCommitmentsFromSource,
  reconstructMidgardTransaction,
  verifyMidgardTxFieldPreimage,
} from "./consensus-validation.reconstruct-midgard-transaction.js";
export {
  MIDGARD_FORCED_TX_ADMISSION_CHECKS,
  type MidgardForcedTxAdmissionCheck,
  type MidgardForcedTxAdmissionInput,
  MidgardForcedTxAdmissionRefused,
  screenMidgardForcedTxAdmission,
} from "./consensus-validation.screen-midgard-forced-tx-admission.js";
export {
  validateMidgardConsensusTx,
  validateMidgardConsensusTxCbor,
} from "./consensus-validation.validate-midgard-consensus-tx.js";

import { type SCRIPT_BUDGET_BASIS } from "./script-budgets.js";

/** The applied mint succeeded but exceeded the execution basis for one order. */
export class MidgardForcedTxOrderMintCapacityExceeded extends Error {
  readonly _tag = "MidgardForcedTxOrderMintCapacityExceeded";
  readonly retryable = false;

  constructor(
    readonly measured: { readonly mem: bigint; readonly cpu: bigint },
    readonly basis: typeof SCRIPT_BUDGET_BASIS,
  ) {
    super(
      `Forced transaction exceeds the tx-order mint's capacity: measured ${measured.mem} memory units and ${measured.cpu} CPU units (basis ${basis.mem} memory, ${basis.cpu} CPU). Split it into smaller forced transactions.`,
    );
    this.name = this._tag;
  }
}
