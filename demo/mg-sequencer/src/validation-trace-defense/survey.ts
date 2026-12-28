/**
 * One look at everything a defending operator answers (every
 * unmerged landed block the node processed, its own and the ones it built
 * on): the cases on those blocks, our thread of each, and our defense
 * material for each case it is needed for.
 *
 * - The targets are the processed landed blocks after the confirmed
 *   frontier: a case on any other header (merged, foreign to our chain, or
 *   never landed) is not ours to answer and is left out.
 * - Material is built for a case we have not defended yet and for a case
 *   whose thread of ours is live (its reveals need it), on the node's store
 *   ledger at the target's parent; a deterministic outcome is kept in
 *   `cache` by case, and an unavailable one is retried at the next survey.
 */
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import {
  recordedValidationTraceDefenders,
  validationTraceThreadTokenName,
} from "@al-ft/midgard-fault-proofs/validation-trace-dispute/defender";
import { postgresDialect } from "@al-ft/midgard-l1-follower";
import { SqlClient } from "@effect/sql";
import { getAddressDetails, type LucidEvolution } from "@lucid-evolution/lucid";
import { Data, Effect } from "effect";

import { followerSqlTx } from "../database/follower-schema.js";
import { landedChain } from "../landed-blocks/ledger.js";
import { type LandedBlockHead, retrieveHeads } from "../landed-blocks/store.js";
import {
  type DiscoveredCase,
  type OurThread,
  type OurThreadFacts,
  readDefenseFactsIn,
  type ValidationTraceDefenseChain,
} from "./discovery.js";
import { readExpirableThread } from "./holders.js";
import {
  type DefenseLedgers,
  type DefenseMaterialWorker,
  type ValidationTraceDefenseOutcome,
  validationTraceDefenseOutcome,
} from "./material.js";

/** A case on one of our targets, with our standing in it. */
export type DefenseCase = DiscoveredCase &
  Readonly<{
    target: LandedBlockHead;
    /** Our thread of the case. */
    thread: OurThreadFacts;
    /**
     * Whether the case's history names us a defender; undefined when the
     * history is incomplete.
     */
    defended: boolean | undefined;
    /** Every defender the case's history names, when it is complete. */
    priorDefenders: readonly string[] | undefined;
    /** Our material, when the case needs it. */
    outcome: ValidationTraceDefenseOutcome | undefined;
  }>;

export type DefenseSurvey = Readonly<{
  point: Readonly<{ slot: number; hash: string }>;
  cases: readonly DefenseCase[];
  /** Our live threads whose case output is gone. */
  orphanThreads: readonly OurThread[];
}>;

/** The follower or the node database could not be read; nothing is decided. */
export class DefenseSurveyFailed extends Data.TaggedError(
  "DefenseSurveyFailed",
)<{ readonly message: string; readonly cause: unknown }> {}

/** Deterministic material by case unit, kept across surveys. */
export type DefenseMaterialCache = Map<string, ValidationTraceDefenseOutcome>;

const needsMaterial = (
  thread: OurThreadFacts,
  defended: boolean | undefined,
): boolean =>
  thread.kind === "live"
    ? thread.thread.at === "game"
    : thread.kind === "none" && defended !== true;

const isExpirableOrLiveOrphan = (standing: OurThreadFacts): boolean =>
  standing.kind === "live" ||
  (standing.kind === "awarded" && standing.thread !== undefined) ||
  (standing.kind === "resolving" && standing.thread !== undefined);

/**
 * When a thread sits at a resolution holder outside the follower's tracked
 * set, confirms its candidate out-ref is still live on the ledger via
 * `lucid.utxosByOutRef` (which works for untracked outputs without scanning).
 */
const confirmUntrackedResolution = async (
  lucid: LucidEvolution | undefined,
  chain: ValidationTraceDefenseChain,
  ourVkh: string,
  thread: OurThread,
): Promise<OurThread> => {
  const { facts, unit } = thread;
  if (
    lucid === undefined ||
    facts.kind !== "resolving" ||
    facts.thread !== undefined ||
    facts.untrackedOutRef === undefined
  )
    return thread;
  try {
    const [utxo] = await lucid.utxosByOutRef([facts.untrackedOutRef]);
    if (utxo === undefined) return { ...thread, facts: { kind: "resolving" } };
    const payment = getAddressDetails(utxo.address).paymentCredential;
    if (payment?.type !== "Script")
      return { ...thread, facts: { kind: "resolving" } };
    const holder = chain.resolutionHolders?.get(payment.hash.toLowerCase());
    if (holder === undefined)
      return { ...thread, facts: { kind: "resolving" } };
    const expirable = readExpirableThread({
      utxo,
      unit,
      ourVkh,
      at: "resolution",
      holderScriptHash: holder.scriptHash,
      holderRole: holder.role,
    });
    return {
      ...thread,
      facts:
        expirable === undefined
          ? { kind: "resolving" }
          : { kind: "resolving", thread: expirable },
    };
  } catch {
    return thread;
  }
};

/** The survey now. */
export const surveyValidationTraceDefense = (
  input: Readonly<{
    chain: ValidationTraceDefenseChain;
    ourVkh: string;
    l1SlotConfig: L1SlotConfig;
    cache: DefenseMaterialCache;
    /** The ledgers the node's store retains, which material is built on. */
    ledgers: DefenseLedgers;
    /** The state queue's policy, which names a block's node token. */
    stateQueuePolicyId: string;
    protocolParamsPolicyId: string;
    /** Optional Lucid client for out-ref confirmation of untracked resolution hops. */
    lucid?: LucidEvolution | undefined;
    /** The worker material is built in; the node's own by default. */
    materialWorker?: DefenseMaterialWorker | undefined;
  }>,
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const facts = yield* sql.withTransaction(
      Effect.flatMap(followerSqlTx, (tx) =>
        Effect.tryPromise(() =>
          readDefenseFactsIn(tx, postgresDialect, {
            chain: input.chain,
            ourVkh: input.ourVkh,
          }),
        ),
      ),
    );
    const resolvedThreads = yield* Effect.tryPromise(() =>
      Promise.all(
        facts.threads.map((thread) =>
          confirmUntrackedResolution(
            input.lucid,
            input.chain,
            input.ourVkh,
            thread,
          ),
        ),
      ),
    );
    const chain = (yield* landedChain(yield* retrieveHeads))?.chain ?? [];
    const targets = new Map(
      chain.map((row, index) => [row.headerHash, { row, index }] as const),
    );
    const threads = new Map(
      resolvedThreads.map((thread) => [thread.unit, thread] as const),
    );
    const cases: DefenseCase[] = [];
    const caseThreadUnits = new Set<string>();
    for (const found of facts.cases) {
      const onChain = targets.get(found.datum.block_header_hash);
      if (onChain === undefined) continue;
      const target = onChain.row;
      const threadUnit =
        input.chain.casePolicyId +
        validationTraceThreadTokenName(found.caseId, input.ourVkh);
      caseThreadUnits.add(threadUnit);
      const thread = threads.get(threadUnit)?.facts ?? {
        kind: "none" as const,
      };
      const priorDefenders =
        found.history === undefined
          ? undefined
          : recordedValidationTraceDefenders({
              transactions: found.history,
              caseUnit: found.caseUnit,
            });
      const defended = priorDefenders?.includes(input.ourVkh);
      let outcome = input.cache.get(found.caseUnit);
      if (outcome === undefined && needsMaterial(thread, defended)) {
        outcome = yield* validationTraceDefenseOutcome({
          target,
          // The chain through the target's parent: every row before it.
          lineage: chain.slice(0, onChain.index),
          ledgers: input.ledgers,
          stateQueuePolicyId: input.stateQueuePolicyId,
          protocolParamsPolicyId: input.protocolParamsPolicyId,
          caseDatum: found.datum,
          point: facts.point,
          l1SlotConfig: input.l1SlotConfig,
          worker: input.materialWorker,
        });
        if (outcome.kind !== "unavailable")
          input.cache.set(found.caseUnit, outcome);
      }
      cases.push({
        ...found,
        target,
        thread,
        defended,
        priorDefenders,
        outcome,
      });
    }
    return {
      point: facts.point,
      cases,
      orphanThreads: resolvedThreads.filter(
        ({ unit, facts: standing }) =>
          !caseThreadUnits.has(unit) && isExpirableOrLiveOrphan(standing),
      ),
    } satisfies DefenseSurvey;
  }).pipe(
    Effect.mapError(
      (cause) =>
        new DefenseSurveyFailed({
          message: "the validation-trace defense survey could not be read",
          cause,
        }),
    ),
  );
