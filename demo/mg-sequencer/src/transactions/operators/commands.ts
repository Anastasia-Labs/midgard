/**
 * Service-level entry points for the operator lifecycle CLI verbs and the
 * `/operator/status` endpoint. Each command selects the operator wallet, reads
 * the deployment economics, and delegates to the pure-ish programs in this
 * directory. Local refusals and funding shortfalls surface as
 * `OperatorCommandRefusal` so the CLI can print one line and exit non-zero
 * instead of dumping a fiber trace. A verb whose transaction expired
 * unconfirmed re-plans from fresh chain state once (`rebuildOnTxExpiry`).
 */
import type * as SDK from "@al-ft/midgard-sdk/operators";
import { Effect, Option, Ref } from "effect";

import {
  initialOperatorWatchdogRecord,
  type OperatorWatchdogRecord,
} from "../../fibers/operator-watchdog-policy.js";
import { Globals } from "../../services/globals.globals.js";
import { NodeConfig } from "../../services/index.js";
import { Lucid } from "../../services/lucid.js";
import { MidgardContracts } from "../../services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  activateOperatorProgram,
  activateRegisteredOperatorProgram,
  deregisterOperatorProgram,
  registerOperatorProgram,
} from "../register-active-operator.activate-registered-operator-program.js";
import { OperatorRegistrationRefusal } from "../register-active-operator.to-lifecycle-result.js";
import { rebuildOnTxExpiry } from "../utils.tx-expiry.js";
import {
  configuredOperatorEconomicsProgram,
  OperatorExitRefusal,
} from "./exit.resolve-operator-script-refs-program.js";
import {
  recoverOperatorBondProgram,
  retireOperatorProgram,
} from "./exit.retire-operator-program.js";
import { slashDuplicateOperatorProgram } from "./exit.slash-duplicate-operator-program.js";
import {
  OperatorFundingShortfall,
  OperatorWalletInputsEmpty,
} from "./funding-preflight.js";
import { operatorStatusProgram, type OperatorStatusReport } from "./status.js";
import {
  planTakeoverProgram,
  resolveOwnOperatorKeyHashProgram,
  submitInactivityStrikeProgram,
} from "./takeover.js";

/**
 * A refusal the CLI prints verbatim. Wraps the local refusals of the
 * underlying programs so callers match one class.
 */
export class OperatorCommandRefusal extends Error {
  override readonly name = "OperatorCommandRefusal";
}

export const isOperatorCommandRefusal = (
  error: unknown,
): error is
  | OperatorCommandRefusal
  | OperatorExitRefusal
  | OperatorRegistrationRefusal
  | OperatorFundingShortfall
  | OperatorWalletInputsEmpty =>
  error instanceof OperatorCommandRefusal ||
  error instanceof OperatorExitRefusal ||
  error instanceof OperatorRegistrationRefusal ||
  error instanceof OperatorFundingShortfall ||
  error instanceof OperatorWalletInputsEmpty;

const OPERATOR_KEY_HASH_HEX = /^[0-9a-f]{56}$/;

export const parseOperatorKeyHashOption = (value: string): string => {
  const normalized = value.trim().toLowerCase();
  if (!OPERATOR_KEY_HASH_HEX.test(normalized)) {
    throw new Error(
      "--operator-key-hash must be a 28-byte payment key hash in hex (56 hex characters)",
    );
  }
  return normalized;
};

/**
 * What every verb starts from: the operator wallet selected, the deployment
 * economics, and that wallet's operator key.
 */
const operatorCommandContext = Effect.gen(function* () {
  const lucid = yield* Lucid;
  const contracts = yield* MidgardContracts;
  const economics = yield* configuredOperatorEconomicsProgram;
  yield* lucid.switchToOperatorsMainWallet;
  const ownOperatorKeyHash = yield* resolveOwnOperatorKeyHashProgram(
    lucid.operatorMainAddress,
  );
  return { lucid, contracts, economics, ownOperatorKeyHash };
});

// ---------------------------------------------------------------------------
// Status
// ---------------------------------------------------------------------------

export const operatorStatusCommand = (input: {
  readonly operatorKeyHash?: string;
}): Effect.Effect<
  OperatorStatusReport,
  Error,
  Lucid | MidgardContracts | NodeConfig
> =>
  Effect.gen(function* () {
    const nodeConfig = yield* NodeConfig;
    const { lucid, contracts, ownOperatorKeyHash } =
      yield* operatorCommandContext;
    // A node reports its watchdog's record; the CLI, which runs no watchdog,
    // reports the empty one.
    const globals = yield* Effect.serviceOption(Globals);
    const record: OperatorWatchdogRecord = Option.isSome(globals)
      ? (yield* Ref.get(globals.value.OPERATOR_WATCHDOG)).record
      : initialOperatorWatchdogRecord;
    return yield* operatorStatusProgram(lucid.api, contracts, {
      operatorKeyHash: input.operatorKeyHash ?? ownOperatorKeyHash,
      watchdog: {
        enabled: nodeConfig.OPERATOR_WATCHDOG_ENABLED,
        patienceMs: nodeConfig.OPERATOR_WATCHDOG_PATIENCE_MS,
        record,
      },
    });
  });

// ---------------------------------------------------------------------------
// Entry: register / activate / deregister
// ---------------------------------------------------------------------------

export const registerOperatorCommand = Effect.gen(function* () {
  const { lucid, contracts, economics, ownOperatorKeyHash } =
    yield* operatorCommandContext;
  const result = yield* registerOperatorProgram(
    lucid.api,
    contracts,
    economics.requiredBondLovelace,
    lucid.referenceScriptsApi,
    lucid.referenceScriptsAddress,
  );
  return { ...result, operatorKeyHash: ownOperatorKeyHash };
});

export const activateOperatorCommand = (input: {
  readonly operatorKeyHash?: string;
}) =>
  Effect.gen(function* () {
    const { lucid, contracts, economics, ownOperatorKeyHash } =
      yield* operatorCommandContext;
    const operatorKeyHash = input.operatorKeyHash ?? ownOperatorKeyHash;
    const result =
      operatorKeyHash === ownOperatorKeyHash
        ? yield* activateOperatorProgram(
            lucid.api,
            contracts,
            economics.requiredBondLovelace,
            lucid.referenceScriptsApi,
            lucid.referenceScriptsAddress,
          )
        : yield* activateRegisteredOperatorProgram(
            lucid.api,
            contracts,
            economics.requiredBondLovelace,
            operatorKeyHash,
            lucid.referenceScriptsApi,
            lucid.referenceScriptsAddress,
          );
    return { activateTxHash: result.activateTxHash, operatorKeyHash };
  });

export const deregisterOperatorCommand = Effect.gen(function* () {
  const { lucid, contracts, economics, ownOperatorKeyHash } =
    yield* operatorCommandContext;
  const result = yield* deregisterOperatorProgram(
    lucid.api,
    contracts,
    economics.requiredBondLovelace,
    lucid.referenceScriptsApi,
    lucid.referenceScriptsAddress,
  );
  return { ...result, operatorKeyHash: ownOperatorKeyHash };
});

// ---------------------------------------------------------------------------
// Exit: retire / recover / force-retire / slash duplicate
// ---------------------------------------------------------------------------

export const retireOperatorCommand = rebuildOnTxExpiry(
  "retire-operator",
  Effect.gen(function* () {
    const { lucid, contracts, economics, ownOperatorKeyHash } =
      yield* operatorCommandContext;
    return yield* retireOperatorProgram(
      lucid.api,
      contracts,
      lucid.referenceScriptsAddress,
      { operatorKeyHash: ownOperatorKeyHash, mode: "voluntary", economics },
      { label: "retire-operator" },
    );
  }),
);

export const recoverOperatorBondCommand = rebuildOnTxExpiry(
  "recover-operator-bond",
  Effect.gen(function* () {
    const { lucid, contracts, ownOperatorKeyHash } =
      yield* operatorCommandContext;
    return yield* recoverOperatorBondProgram(
      lucid.api,
      contracts,
      lucid.referenceScriptsAddress,
      { operatorKeyHash: ownOperatorKeyHash },
      { label: "recover-operator-bond" },
    );
  }),
);

export const forceRetireOperatorCommand = (input: {
  readonly operatorKeyHash: string;
}) =>
  rebuildOnTxExpiry(
    "force-retire-operator",
    Effect.gen(function* () {
      const { lucid, contracts, economics } = yield* operatorCommandContext;
      return yield* retireOperatorProgram(
        lucid.api,
        contracts,
        lucid.referenceScriptsAddress,
        {
          operatorKeyHash: input.operatorKeyHash,
          mode: "forced-inactivity",
          economics,
        },
        { label: "force-retire-operator" },
      );
    }),
  );

export const slashDuplicateOperatorCommand = (input: {
  readonly operatorKeyHash: string;
}) =>
  rebuildOnTxExpiry(
    "slash-duplicate-operator",
    Effect.gen(function* () {
      const { lucid, contracts, economics } = yield* operatorCommandContext;
      return yield* slashDuplicateOperatorProgram(
        lucid.api,
        contracts,
        lucid.referenceScriptsAddress,
        { operatorKeyHash: input.operatorKeyHash, economics },
        { label: "slash-duplicate-operator" },
      );
    }),
  );

// ---------------------------------------------------------------------------
// Stalled-operator recovery by hand
// ---------------------------------------------------------------------------

const describeNotYet = (
  plan: Extract<SDK.InactivityTakeoverPlan, { kind: "not-yet" }>,
): string => {
  const waitMs = plan.thresholdMs - plan.nowMs;
  return `Operator ${plan.currentOperator} holds the shift and cannot be struck yet: the inactivity threshold (${plan.thresholdSource}) is ${new Date(Number(plan.thresholdMs)).toISOString()}, ${Math.max(0, Math.ceil(Number(waitMs) / 1000)).toString()} s from now`;
};

export const strikeInactiveOperatorCommand = rebuildOnTxExpiry(
  "strike-inactive-operator",
  Effect.gen(function* () {
    const { lucid, contracts } = yield* operatorCommandContext;
    const planning = yield* planTakeoverProgram(lucid.api, contracts);
    const plan = planning.plan;
    switch (plan.kind) {
      case "no-shift":
        return yield* Effect.fail(
          new OperatorCommandRefusal(
            "The scheduler names no operator; there is no shift to strike",
          ),
        );
      case "no-neglected-event":
        return yield* Effect.fail(
          new OperatorCommandRefusal(
            `Operator ${plan.currentOperator} cannot be struck: no deposit, withdrawal or tx order is undelivered, so the shift has no neglected L1 work`,
          ),
        );
      case "not-yet":
        return yield* Effect.fail(
          new OperatorCommandRefusal(describeNotYet(plan)),
        );
      case "blocked":
        return yield* Effect.fail(
          new OperatorCommandRefusal(
            `No strike can be built against ${plan.currentOperator}: ${plan.reason} (${plan.detail})`,
          ),
        );
      case "strikes-exhausted":
        return yield* Effect.fail(
          new OperatorCommandRefusal(
            `Operator ${plan.currentOperator} already carries ${plan.inactivityStrikes.toString()} of ${plan.maxInactivityStrikes.toString()} strikes; run force-retire-operator --operator-key-hash ${plan.currentOperator} instead`,
          ),
        );
      case "ready":
        return yield* submitInactivityStrikeProgram(
          lucid.api,
          contracts,
          lucid.referenceScriptsAddress,
          { ...planning, plan },
          { label: "strike-inactive-operator", awaitLowerBound: true },
        );
    }
  }),
);
