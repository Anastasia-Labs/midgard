import { join } from "node:path";
import { setTimeout as pause } from "node:timers/promises";

import { openAvailabilityOperationJournal } from "@al-ft/midgard-core/availability-operation-journal";
import * as SDK from "@al-ft/midgard-sdk/da";
import { type UTxO } from "@lucid-evolution/lucid";
import { type LucidEvolution } from "@lucid-evolution/lucid";
import {
  buildAvailabilityCommandTransaction,
  planAvailabilityCommandAction,
} from "mg-sequencer/commands/availability-challenge";
import { availabilityDeploymentFromManifest } from "mg-sequencer/commands/availability-challenge-deployment";
import { availabilityKupmiosSource } from "mg-sequencer/l1-external/kupmios-availability-source";

import {
  availabilityAttemptRecovery,
  awaitAvailabilityInclusion,
  awaitQuietJournal,
  landAvailabilitySubmission,
  MAX_LAPSED_REPLANS,
  prepareAvailabilityAttempt,
} from "./da-bond-pool-live-port.await-availability-inclusion.js";
import { type AvailabilityRequest } from "./da-bond-pool-live-port.commit-within-ledger-validity.js";
import {
  INCLUSION_TIMEOUT_MS,
  JOURNAL_QUIET_TIMEOUT_MS,
  type LiveJourneyContext,
  MAX_TRANSIENT_RETRIES,
  outRefOf,
  planDaBondPoolChallengerFunding,
  POLL_MS,
  selectDaBondPoolChallengerCoins,
} from "./da-bond-pool-live-port.select-da-bond-pool-challenger-coins.js";
import { describeErrorChain } from "./error-chain.js";

/**
 * Opens the availability journal and returns the journey's availability
 * actions over it. The caller closes the journal.
 */
export const openJourneyAvailability = async ({
  manifest,
  provider,
  source,
  retryTransient,
  availabilityDeployment,
  artifactDirectory,
  challengerLucid,
  challengerAddress,
  challengerKey,
  plan,
  payloadFiles,
  awaitFreshTip,
  awaitActionDepth,
  log,
}: Readonly<{
  manifest: LiveJourneyContext["deployment"]["manifest"];
  provider: LiveJourneyContext["provider"];
  source: ReturnType<typeof availabilityKupmiosSource>;
  retryTransient: <T>(label: string, action: () => Promise<T>) => Promise<T>;
  availabilityDeployment: Awaited<
    ReturnType<typeof availabilityDeploymentFromManifest>
  >;
  artifactDirectory: string;
  challengerLucid: LucidEvolution;
  challengerAddress: string;
  challengerKey: string;
  plan: ReturnType<typeof planDaBondPoolChallengerFunding>;
  /** The payload file of each block the journey publishes, by header hash. */
  payloadFiles: ReadonlyMap<string, string>;
  awaitFreshTip: () => Promise<void>;
  awaitActionDepth: () => Promise<void>;
  log: (line: string) => void;
}>) => {
  const buildContext = {
    daChallengeWindowMs: BigInt(
      manifest.deploymentProfile.timing.da_challenge_window_ms,
    ),
    daVerifierScriptHash: manifest.contracts.daVerifierWithdraw?.scriptHash,
  };
  let canonicalAnchor = await retryTransient("canonical anchor", () =>
    source.readBoundary(),
  );
  const journal = openAvailabilityOperationJournal(
    join(artifactDirectory, "availability-journal.sqlite"),
  );
  const operationContext: SDK.DaAvailabilityOperationContext = {
    hubOraclePolicyId: manifest.contracts.hubOracleMint.scriptHash,
    actor: challengerKey,
    journal,
    stateQueuePolicyId: availabilityDeployment.contracts.stateQueue.policyId,
    minimumConfirmationDepth: manifest.l1Finality.confirmationDepth,
    transactionLimits: SDK.daAvailabilityOperationLimits(
      challengerLucid,
      availabilityDeployment.parameters,
    ),
    assertActuationCurrent: async () => {
      await source.assertCanonicalAncestor(canonicalAnchor);
    },
    observe: source.observe,
    submit: (cbor) => provider.submitTx(cbor),
  };
  const quietJournal = (): Promise<void> =>
    awaitQuietJournal({
      reconcile: () => SDK.reconcileDaAvailabilityOperations(operationContext),
      timeoutMs: JOURNAL_QUIET_TIMEOUT_MS,
      pollMs: POLL_MS,
      wait: pause,
    });
  const awaitIncluded = (txId: string): Promise<void> =>
    awaitAvailabilityInclusion({
      txId,
      reconcile: () => SDK.reconcileDaAvailabilityOperations(operationContext),
      journalRecord: (id) => journal.findTransaction(id) ?? undefined,
      timeoutMs: INCLUSION_TIMEOUT_MS,
      pollMs: POLL_MS,
      wait: pause,
      log,
    });
  const canonicalSnapshot = (headerHash: string) =>
    retryTransient("availability snapshot", async () => {
      for (let attempt = 1; ; attempt += 1) {
        const before = await source.readBoundary();
        const snapshot = await SDK.fetchDaAvailabilityChallengeSnapshot(
          challengerLucid,
          availabilityDeployment,
          headerHash,
        );
        const after = await source.readBoundary();
        if (before.pointId === after.pointId) return snapshot;
        if (attempt >= MAX_TRANSIENT_RETRIES)
          throw new Error(
            "Availability state kept changing during canonical discovery",
          );
      }
    });

  /**
   * Lands one availability action through the journal: reconcile, wait for a
   * fresh ledger tip, snapshot, plan (it must be one of `expected`), build,
   * sign, submit, wait for inclusion, then wait out the action depth. A
   * transaction that lapsed unminted is re-planned from a fresh snapshot
   * (`availabilityAttemptRecovery`); a refused first broadcast of a journaled
   * transaction is waited on, not re-planned (`availabilitySubmissionToAwait`).
   */
  const landAvailability = async (
    headerHash: string,
    requested: AvailabilityRequest,
    expected: readonly SDK.DaAvailabilityTransactionAction[],
    onBuilt?: (
      built: SDK.BuiltDaAvailabilityTransaction,
      snapshot: SDK.DaAvailabilityChallengeSnapshot,
    ) => void,
  ): Promise<
    Readonly<{
      txId: string;
      operation: SDK.DaAvailabilityTransactionAction;
      snapshot: SDK.DaAvailabilityChallengeSnapshot;
    }>
  > => {
    let reconciledOthers = 0;
    let lapses = 0;
    for (let attempt = 1; ; attempt += 1) {
      let built: SDK.BuiltDaAvailabilityTransaction | undefined;
      try {
        canonicalAnchor = await prepareAvailabilityAttempt({
          quietJournal,
          awaitFreshTip,
          readBoundary: () => source.readBoundary(),
        });
        const snapshot = await canonicalSnapshot(headerHash);
        const operation = planAvailabilityCommandAction(
          requested,
          snapshot,
          Date.now(),
        );
        if (!expected.includes(operation))
          throw new Error(
            `Availability ${requested} of ${headerHash} plans ${operation}, expected ${expected.join(" or ")}`,
          );
        const reserved = new Set(journal.reservedOutRefs(challengerKey));
        const coins = selectDaBondPoolChallengerCoins({
          utxos: await challengerLucid.wallet().getUtxos(),
          address: challengerAddress,
          plan,
          reserved,
        });
        const need = (coin: UTxO | undefined, name: string): string => {
          if (coin === undefined)
            throw new Error(
              `The challenger wallet ${challengerAddress} has no ${name} coin for ${operation}`,
            );
          return outRefOf(coin);
        };
        const payloadFile = payloadFiles.get(headerHash);
        const submission = await landAvailabilitySubmission({
          label: `${operation} ${headerHash}`,
          execute: () =>
            SDK.runDaAvailabilityOperation(operationContext, {
              headerHash,
              action: operation,
              completesWorkflow:
                operation === "timeout"
                  ? snapshot.descendant === undefined
                  : undefined,
              build: async () => {
                built = await buildAvailabilityCommandTransaction(
                  challengerLucid,
                  availabilityDeployment,
                  buildContext,
                  snapshot,
                  operation,
                  {
                    headerHash,
                    collateralOutRef: need(coins.collateral, "collateral"),
                    ...(operation === "open"
                      ? { fundingOutRef: need(coins.openFunding, "Open") }
                      : operation === "remove" || operation === "prune"
                        ? { fundingOutRef: need(coins.operating, "operating") }
                        : {}),
                    ...(operation === "publish" && payloadFile !== undefined
                      ? { payloadFile }
                      : {}),
                  },
                  challengerKey,
                  reserved,
                );
                onBuilt?.(built, snapshot);
                return built;
              },
            }),
          builtTxId: () =>
            (built as SDK.BuiltDaAvailabilityTransaction | undefined)?.txId,
          journalRecord: (id) => journal.findTransaction(id) ?? undefined,
          awaitIncluded,
          log,
        });
        if (submission.kind === "reconciled") {
          // The executor reconciled an earlier intent (a finalized anchor
          // still short of its confirmation depth) instead of building.
          reconciledOthers += 1;
          if (reconciledOthers > 60)
            throw new Error(
              `Availability ${requested} of ${headerHash} kept waiting on earlier intents: ${JSON.stringify(submission.result)}`,
            );
          await pause(POLL_MS * 5);
          attempt -= 1;
          continue;
        }
        const { txId } = submission;
        await awaitActionDepth();
        return { txId, operation, snapshot };
      } catch (error) {
        const builtTxId = (
          built as SDK.BuiltDaAvailabilityTransaction | undefined
        )?.txId;
        const recovery = availabilityAttemptRecovery(error, {
          journaled:
            builtTxId !== undefined &&
            journal.findTransaction(builtTxId) !== null,
          lapses,
          attempt,
          maxTransientAttempts: MAX_TRANSIENT_RETRIES,
        });
        if (recovery === "throw") throw error;
        if (recovery === "replan") {
          lapses += 1;
          log(
            `availability ${requested}: ${describeErrorChain(error)}; planning again from a fresh snapshot (${lapses.toString()} of ${MAX_LAPSED_REPLANS.toString()})`,
          );
        } else log(`availability ${requested}: ${String(error)}; retrying`);
        await pause(POLL_MS);
      }
    }
  };
  return { journal, canonicalSnapshot, landAvailability };
};
