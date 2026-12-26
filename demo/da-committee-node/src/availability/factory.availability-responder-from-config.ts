import { openAvailabilityOperationJournal } from "@al-ft/midgard-core/availability-operation-journal";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  type LucidEvolution,
  paymentCredentialOf,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type CommitteeL1ClientConfig } from "../config.committee-config.js";
import { correctionLockValidatorFromDeploymentInfo } from "../l1/deployment.deployment-contract.js";
import { daAttestationValidatorsFromDeployment } from "../l1/deployment.parse-midgard-node-deployment-info.js";
import { committeeAvailabilityReads } from "../l1/follower/availability-reads.js";
import { readChallengeQueueOutputs } from "../l1/follower/challenge-queue-outputs.js";
import { committeeL1Clock, committeeL1NowMs } from "../l1/follower/l1-clock.js";
import type { CommitteeL1Follower } from "../l1/follower/l1-follower.js";
import { selectL1KeySourceWallet } from "../l1/responder-wallet.js";
import {
  availabilityParametersFromConfig,
  availabilityResponderCollateral,
  availabilityResponderOperations,
} from "./factory.availability-responder-operations.js";
import { discoverAvailabilityResponderChallenges } from "./factory.discover-availability-responder-challenges.js";
import {
  heldAvailabilityPayload,
  type HeldBlockReads,
} from "./held-payload.js";
import { runPlainAvailabilityResponderOperation } from "./plain-response-run.js";
import { availabilityResponderReferenceScripts } from "./reference-scripts.js";
import { AvailabilityResponder } from "./responder.js";

/**
 * The availability responder on the committee's
 * L1 follower: every L1 read is the follower's facts or the node's ledger
 * state, and every submit goes to the node's LocalTxSubmission through the
 * follower's provider. Build it once the follower is ready: its first reads
 * (reference scripts, the hub oracle, collateral) need the follower's facts.
 * The responder answers a challenge from the member's held blocks (`blocks`).
 */
export const availabilityResponderFromConfig = async (
  config: CommitteeL1ClientConfig,
  follower: Pick<
    CommitteeL1Follower,
    "source" | "store" | "provider" | "lucid" | "retention"
  >,
  blocks: HeldBlockReads,
): Promise<{
  readonly responder: AvailabilityResponder;
  readonly close: () => void;
}> => {
  if (
    !config.availabilityJournalPath ||
    !config.availabilitySubmitterKeySource
  ) {
    throw new Error(
      "Live availability responder requires DA_AVAILABILITY_JOURNAL_PATH and a dedicated DA_AVAILABILITY_SUBMITTER_KEY_SOURCE",
    );
  }
  const { provider, store: facts } = follower;
  if (facts === null || provider === null)
    throw new Error(
      "Live availability responder requires the committee's L1 follower",
    );
  const reads = committeeAvailabilityReads({
    store: facts,
    readiness: () => follower.source.readiness(),
    ...(follower.retention === null ? {} : { retention: follower.retention }),
  });
  const lucid = await follower.lucid();
  const { slotConfig } = lucid.config();
  if (slotConfig === undefined)
    throw new Error(
      "Live availability responder requires the follower's slot configuration",
    );
  // The only "now" any responder validity or deadline decision is taken at.
  const l1Clock = committeeL1Clock({ slotConfig });
  const actor = await selectAvailabilityResponderWallet(lucid, {
    availabilitySubmitterKeySource: config.availabilitySubmitterKeySource,
  });
  const contracts = daAttestationValidatorsFromDeployment(
    config.midgardNodeDeployment,
  );
  const parameters = availabilityParametersFromConfig(config);
  const referenceScripts = await availabilityResponderReferenceScripts(
    lucid,
    config.midgardNodeDeployment,
  );
  const hubOracle = await Effect.runPromise(
    SDK.fetchHubOracleUTxOProgram(lucid, {
      hubOracleAddress: contracts.hubOracle.spendingScriptAddress,
      hubOraclePolicyId: contracts.hubOracle.policyId,
    }),
  );
  const deployment: SDKDa.DaAvailabilityDeployment = {
    contracts: {
      ...contracts,
      correctionLock: correctionLockValidatorFromDeploymentInfo(
        config.contractDeploymentInfo,
        config.network,
      ),
    },
    hubOraclePolicyId: config.midgardNodeDeployment.hubOraclePolicyId,
    referenceScriptAuthPolicyId:
      config.midgardNodeDeployment.referenceScriptAuthPolicyId,
    parameters,
    referenceScripts,
    hubOracleRefInput: hubOracle.utxo,
  };
  const reportedSkips = new Set<string>();
  // Only collateral comes from this wallet: publication and settlement fees are
  // protected shares of the challenger's on-chain bond.
  await availabilityResponderCollateral(
    lucid,
    [
      parameters.max_close_fee_lovelace,
      parameters.max_publication_fee_lovelace,
      parameters.max_settlement_fee_lovelace,
    ].reduce((maximum, fee) => (fee > maximum ? fee : maximum)),
  );
  const journal = openAvailabilityOperationJournal(
    config.availabilityJournalPath,
  );
  const { readBoundary, assertActuationCurrent, context, reconcile } =
    availabilityResponderOperations({
      lucid,
      reads,
      context: {
        hubOraclePolicyId: config.hubOraclePolicyId,
        actor,
        journal,
        stateQueuePolicyId: deployment.contracts.stateQueue.policyId,
        minimumConfirmationDepth: config.finalityDepth,
        transactionLimits: SDKDa.daAvailabilityOperationLimits(
          lucid,
          deployment.parameters,
        ),
        // The node's LocalTxSubmission, through the follower's provider.
        submit: (signedCbor) => provider.submitTx(signedCbor),
      },
      l1Clock,
    });
  return {
    close: () => journal.close(),
    responder: new AvailabilityResponder({
      payload: (commitment) =>
        heldAvailabilityPayload({
          ...blocks,
          deploymentIdentity: deployment.hubOraclePolicyId,
          commitment,
        }),
      now: () => committeeL1NowMs(l1Clock),
      reconcile,
      discover: async () => {
        await assertActuationCurrent();
        const before = await readBoundary();
        const snapshots = await discoverAvailabilityResponderChallenges(
          lucid,
          deployment,
          (headerHash) =>
            readChallengeQueueOutputs(facts, provider, headerHash),
          (skipped) => {
            // Report a skipped record only once while its outref persists.
            const key = `${skipped.outRef}:${skipped.reason}`;
            if (reportedSkips.has(key)) return;
            reportedSkips.add(key);
            process.stderr.write(
              `${JSON.stringify({ event: "availability_responder_skipped_record", ...skipped })}\n`,
            );
          },
        );
        const after = await readBoundary();
        if (
          before.pointId !== after.pointId ||
          before.generation !== after.generation
        )
          throw new Error(
            "Canonical source changed during availability challenge discovery",
          );
        return snapshots;
      },
      execute: async (action) => {
        const result = await runPlainAvailabilityResponderOperation(
          context,
          lucid,
          deployment,
          action,
          l1Clock,
        );
        if (result.status === "conflict")
          throw new Error(
            "Availability responder transaction conflicts with canonical L1 history",
          );
        return result.status === "confirmed" || result.status === "included"
          ? result.status
          : "pending";
      },
    }),
  };
};

/**
 * The availability responder's startup wallet step: selects its wallet on
 * `lucid` and returns the payment key hash it acts as. Refuses a script credential.
 *
 * The selection holds no UTxO pin. Collateral is read afresh for every build
 * (`availabilityResponderCollateral`), and Lucid finds the keys to sign with
 * in the wallet's UTxOs. Under a pin taken here, collateral that arrived
 * later (a top-up) would be signed without its key, and every step refused
 * until a restart.
 */
export const selectAvailabilityResponderWallet = async (
  lucid: Pick<LucidEvolution, "selectWallet" | "wallet">,
  config: {
    readonly availabilitySubmitterKeySource: string;
  },
): Promise<string> => {
  await selectL1KeySourceWallet(lucid, config.availabilitySubmitterKeySource);
  const actor = paymentCredentialOf(await lucid.wallet().address());
  if (actor.type !== "Key")
    throw new Error("Availability responder requires a payment-key wallet");
  return actor.hash;
};
