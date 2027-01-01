/** The funded two-defender case whose silent operator loses its thread, as
 * the lost-defense slash files play it: the defender's node, its receipt,
 * the run to defender-won, and another watcher's slash of the defender. */
import * as SDK from "@al-ft/midgard-sdk/core";
import { getAddressDetails } from "@lucid-evolution/lucid";

import { proofMaterialsAddress } from "../../src/funding/proof-materials-address.js";
import {
  validationTraceCaseBondUnlockMs,
  validationTraceCaseStartedAt,
} from "../../src/validation-trace-dispute/case-origin.js";
import { captureValidationTraceLostDefenseSlash } from "../../src/validation-trace-dispute/lost-defense-slash.js";
import { VALIDATION_TRACE_DEFENDER_WON } from "../../src/validation-trace-dispute/threads.js";
import type { FraudProofWorkflowRunResult } from "../../src/workflow/orchestrator.fraud-proof-workflow-run-result.js";
import { anotherParty } from "./validation-trace-dispute-foreign-verify.js";
import {
  caseUnitOf,
  type FundedMoves,
  type SecondDefense,
  successorWinsItsThread,
} from "./validation-trace-dispute-funded-moves.js";
import type {
  AdapterWrap,
  FundedDispute,
} from "./validation-trace-dispute-funded-runner.js";

export type TwoDefended = FundedMoves & Readonly<{ second: SecondDefense }>;

export const SLASH = "validation-trace-slash-lost-defense:";

/** The defender's operator node, in whichever operator set holds it. */
export const defenderNodes = async ({ scene, defender }: FundedMoves) => {
  const { h } = scene;
  const vkh = defender.vkey;
  return [
    ...(await h.proverLucid.utxosAtWithUnit(
      h.contracts.activeOperators.spendingScriptAddress,
      h.contracts.activeOperators.policyId +
        SDK.ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX +
        vkh,
    )),
    ...(await h.proverLucid.utxosAtWithUnit(
      h.contracts.retiredOperators.spendingScriptAddress,
      h.contracts.retiredOperators.policyId +
        SDK.RETIRED_OPERATOR_NODE_ASSET_NAME_PREFIX +
        vkh,
    )),
  ];
};

/** The defender's lost-defense receipt token. */
export const receiptUnit = ({ scene, unit }: FundedMoves) =>
  scene.chain.award.policyId + unit.slice(56);

/** The case's bond unlock bound, which stands for an active defender's slash deadline. */
export const caseBondUnlock = async (journey: TwoDefended): Promise<bigint> => {
  const headerHash = journey.scene.failing.evidence.headerHash;
  const caseUnit = caseUnitOf(journey);
  return BigInt(
    validationTraceCaseBondUnlockMs(
      validationTraceCaseStartedAt({
        transactions: await journey.dispute.caseHistory.transactions({
          headerHash,
          caseUnit,
        }),
        caseUnit,
      }),
    ),
  );
};

/** A removal whose deployment never published the active-operators
 * reference script: the slash does not build. */
export const unpublishedActiveOperators = <T>(recorded: T): T => {
  const info = (recorded as { deploymentInfo: unknown })
    .deploymentInfo as Readonly<{
    contracts: Readonly<Record<string, object>>;
  }>;
  return {
    ...recorded,
    deploymentInfo: {
      ...info,
      contracts: {
        ...info.contracts,
        activeOperatorsSpend: {
          ...info.contracts.activeOperatorsSpend,
          refScriptUTxO: undefined,
        },
      },
    },
  };
};

/**
 * The successor wins its thread while the operator stays silent past its
 * deadline, and the watcher turns, with `wrap`, until the run is pending
 * for `until` (defender-won), every alarm each turn raised kept.
 */
export const playToDefenderWon = async (
  journey: TwoDefended,
  wrap?: AdapterWrap,
  until = VALIDATION_TRACE_DEFENDER_WON,
) => {
  await successorWinsItsThread(journey);
  return await turnCollecting(journey, wrap, until);
};

/** The watcher turns, with `wrap`, until the run is pending for `until`,
 * every alarm each turn raised kept. */
export const turnCollecting = async (
  { dispute }: TwoDefended,
  wrap?: AdapterWrap,
  until = VALIDATION_TRACE_DEFENDER_WON,
) => {
  const alarms: string[] = [];
  const history: string[] = [];
  for (let turns = 0; turns < 12; turns += 1) {
    const result: FraudProofWorkflowRunResult = await dispute.turn(wrap);
    history.push(
      "reason" in result ? `${result.kind}: ${result.reason}` : result.kind,
    );
    if (result.kind === "pending") {
      alarms.push(...(result.alarms ?? []).map(({ reason }) => reason));
      if (result.reason.startsWith(until)) return { result, alarms, history };
    }
  }
  throw new Error(`the run never reached ${until}: ${history.join("\n")}`);
};

/** The stages the dispute's processes sent that the ledger confirmed,
 * with each transaction's hash. */
export const confirmed = async (dispute: FundedDispute) =>
  (await dispute.confirmed()).map(({ action, txHash }) => ({
    stage: action.stage,
    txHash,
  }));

/** Another watcher's slash of the defender by the receipt at
 * `receiptOutRef`, landed; returns its hash. */
export const landForeignSlash = async (
  journey: TwoDefended,
  receiptOutRef: string,
): Promise<string> => {
  const { scene, dispute } = journey;
  const lucid = await anotherParty(scene);
  const address = await lucid.wallet().address();
  const { transaction } = await captureValidationTraceLostDefenseSlash({
    lucid,
    signer: {
      source: "direct-seed-phrase",
      address,
      paymentKeyHash: getAddressDetails(address).paymentCredential!.hash,
      // Another party's wallet is a base address: derive from its key.
      proofMaterialsAddress: proofMaterialsAddress(
        "Custom",
        getAddressDetails(address).paymentCredential!.hash,
      ),
      selectWallet: () => undefined,
    },
    deployment: dispute.deployment,
    removal: journey.removal.removal,
    receiptOutRef,
  });
  const txHash = await transaction.signed.submit();
  await lucid.awaitTx(txHash);
  return txHash;
};
