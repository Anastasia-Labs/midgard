import { join } from "node:path";

import { depositEventsRetainedBlock } from "@al-ft/midgard-fault-proofs/test-support/transition-trace-retained";
import { getHeaderFromStateQueueDatum } from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/state-queue";
import { type UTxO } from "@lucid-evolution/lucid";
import { type LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { createPublishedWatcherBlockActor } from "mg-challenger/tests/support/published-block-actor";
import { availabilityKupmiosSource } from "mg-sequencer/l1-external/kupmios-availability-source";
import { fetchKupoSpend } from "mg-sequencer/l1-external/kupmios-history";

import { writeJourneyArtifact } from "./artifacts.js";
import { settleExpiredCommitReads } from "./da-bond-pool-live-port.await-availability-inclusion.js";
import {
  commitWithinLedgerValidity,
  type JourneyBlock,
  type LiveDaBondPoolJourneyPort,
} from "./da-bond-pool-live-port.commit-within-ledger-validity.js";
import {
  attestRefusalResult,
  nextJourneyBlockInterval,
} from "./da-bond-pool-live-port.da-bond-pool-apply-refusal.js";
import {
  COMMIT_VALIDITY_ATTEMPTS,
  type LiveJourneyContext,
  MAX_TRANSIENT_RETRIES,
} from "./da-bond-pool-live-port.select-da-bond-pool-challenger-coins.js";

/**
 * Commits the journey's header-only blocks through the published-block actor,
 * onboarding its operator before the first one.
 */
export const createJourneyBlockCommit = ({
  context,
  actor,
  source,
  retryTransient,
  readLucid,
  sortedQueue,
  headerUnit,
  blocks,
  evidenceDirectory,
  awaitFreshTip,
  awaitActionDepth,
  log,
}: Readonly<{
  context: LiveJourneyContext;
  actor: Awaited<ReturnType<typeof createPublishedWatcherBlockActor>>;
  source: ReturnType<typeof availabilityKupmiosSource>;
  retryTransient: <T>(label: string, action: () => Promise<T>) => Promise<T>;
  readLucid: LucidEvolution;
  sortedQueue: () => Promise<readonly SDK.StateQueueUTxO[]>;
  headerUnit: (headerHash: string) => string;
  /** Every block this journey committed, by header hash. */
  blocks: Map<string, JourneyBlock>;
  evidenceDirectory: string;
  awaitFreshTip: () => Promise<void>;
  awaitActionDepth: () => Promise<void>;
  log: (line: string) => void;
}>): LiveDaBondPoolJourneyPort["commitBlock"] => {
  const { deployment } = context;
  const { contracts, chain } = deployment;
  let onboarded = false;
  return async (intent) => {
    if (!onboarded || !(await actor.operatorActive())) {
      // Activation can backdate its lower bound sixty seconds too.
      await awaitFreshTip();
      await actor.onboardOperator();
      onboarded = true;
    }
    type CommitAttempt = Readonly<{
      block: Awaited<ReturnType<typeof depositEventsRetainedBlock>>;
      interval: ReturnType<typeof nextJourneyBlockInterval>;
      txId: string;
    }>;
    // The attempt the actor last signed, to settle it if it expires.
    let signed: (CommitAttempt & Readonly<{ anchor: UTxO }>) | undefined;
    let committedOutcome: CommitAttempt;
    try {
      committedOutcome = await commitWithinLedgerValidity({
        label: `commit ${intent.label}`,
        awaitFreshTip,
        maxAttempts: COMMIT_VALIDITY_ATTEMPTS,
        log,
        settleExpired: async (error) => {
          if (signed === undefined || signed.txId !== error.txHash) throw error;
          const attempt = signed;
          // From its upper bound on the ledger refuses it, so once the tip is
          // there and the node's follower agrees, its absence is final.
          await chain.awaitLedgerTime(error.expiryMs);
          for (let read = 1; ; read += 1) {
            const before = await retryTransient("expired commit", () =>
              source.readBoundary(),
            );
            const headers = await readLucid.utxosAtWithUnit(
              contracts.stateQueue.spendingScriptAddress,
              headerUnit(attempt.block.headerHash),
            );
            // Kupo keeps spent matches, so this names the transaction that
            // spent the anchor.
            const anchorSpend = await fetchKupoSpend({
              kupoUrl: context.kupoUrl,
              outRef: attempt.anchor,
            });
            const after = await retryTransient("expired commit", () =>
              source.readBoundary(),
            );
            const decision = settleExpiredCommitReads({
              txId: attempt.txId,
              stable: before.pointId === after.pointId,
              anchorSpentBy: anchorSpend?.transactionId ?? null,
              headerHolders: headers.map((utxo) => utxo.txHash),
              read,
              maxReads: MAX_TRANSIENT_RETRIES,
            });
            if (decision === "reread") continue;
            if (decision === "adopt")
              return {
                block: attempt.block,
                interval: attempt.interval,
                txId: attempt.txId,
              };
            if (decision === "absent") return undefined;
            // Anything else spent the anchor or holds the header: a conflict,
            // not a lapse.
            log(
              `commit ${intent.label}: expired ${attempt.txId} ${decision}: anchor spent by ${anchorSpend?.transactionId ?? "nothing"}, header held by ${JSON.stringify(headers.map((utxo) => utxo.txHash))}`,
            );
            throw error;
          }
        },
        // The actor pinned the wallet before the commit and never saw it
        // land; drop the pin so the next build reads the live wallet.
        refreshWallet: async () => {
          deployment.operatorLucid.clearUTxOOverride();
        },
        submit: async (attempt) => {
          // The refused attempt spent nothing; drop the pinned wallet view so
          // this build reads the live wallet.
          if (attempt > 1) deployment.operatorLucid.clearUTxOOverride();
          const queue = await sortedQueue();
          const root = queue[0];
          const tail = queue.at(-1);
          if (root === undefined || tail === undefined)
            throw new Error("The state queue has no root");
          let predecessor: {
            headerHash: string;
            utxosRoot: string;
            endTime: bigint;
          };
          if (queue.length === 1) {
            const genesis = (
              await Effect.runPromise(
                SDK.getConfirmedStateFromStateQueueDatum(root.datum),
              )
            ).data;
            // Genesis closes a real interval; the first header must end after it.
            await chain.awaitLedgerTime(Number(genesis.endTime) + 1);
            predecessor = {
              headerHash: genesis.headerHash,
              utxosRoot: genesis.utxoRoot,
              endTime: genesis.endTime,
            };
          } else {
            const key = tail.datum.key;
            if (key === "Empty") throw new Error("The queue tail has no key");
            const header = await Effect.runPromise(
              getHeaderFromStateQueueDatum(tail.datum),
            );
            predecessor = {
              headerHash: key.Key.key,
              utxosRoot: header.utxosRoot,
              endTime: header.endTime,
            };
          }
          const interval = nextJourneyBlockInterval({
            predecessorEndTime: predecessor.endTime,
            nowMs: chain.now(),
          });
          const block = await depositEventsRetainedBlock({
            l1SlotConfig: deployment.manifest.l1SlotConfig,
            operatorVkey: actor.operatorVkey,
            ...interval,
            prevHeaderHash: predecessor.headerHash,
            prevUtxosRoot: predecessor.utxosRoot,
            priorLedger: [],
            events: [],
          });
          const txId = await actor.commit(
            block,
            tail.utxo,
            async ({ txHash }) => {
              signed = { block, interval, txId: txHash, anchor: tail.utxo };
            },
          );
          return { block, interval, txId };
        },
      });
    } catch (error) {
      const refused = attestRefusalResult(error);
      if (refused !== undefined) {
        log(`commit ${intent.label} refused: ${JSON.stringify(refused)}`);
        return refused;
      }
      throw error;
    }
    const { block, txId } = committedOutcome;
    const committed: JourneyBlock = {
      label: intent.label,
      header: block.header,
      headerHash: block.headerHash,
      payloadEnvelopeCbor: Buffer.from(block.payloadEnvelopeCbor),
    };
    blocks.set(block.headerHash, committed);
    await writeJourneyArtifact(
      join(evidenceDirectory, `block-${intent.label}.json`),
      { ...committed, responder: intent.responder, commitTxId: txId },
    );
    log(`commit ${intent.label} ${block.headerHash}: ${txId}`);
    await awaitActionDepth();
    return {
      kind: "committed",
      headerHash: block.headerHash,
      txId,
    };
  };
};
