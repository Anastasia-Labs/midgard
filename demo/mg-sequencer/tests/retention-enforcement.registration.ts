import { RETENTION_MS_PER_DAY } from "@al-ft/midgard-core";
import {
  deploymentManifestHubOraclePolicyId,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { SqlClient } from "@effect/sql";
import { Effect, Schedule } from "effect";
import { beforeAll, describe, expect, it, vi } from "vitest";

import {
  retentionCheckExitCode,
  retentionCheckProgram,
} from "../src/commands/retention-check.js";
import { storeSealedBlock } from "../src/da/retained-block.js";
import * as NodeSchema from "../src/database/schema.js";
import {
  retentionSweepAction,
  retentionSweeperFiber,
} from "../src/fibers/retention-sweeper.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import { Lucid } from "../src/services/lucid.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import { makeRetentionL1Queue } from "./helpers/retention-l1-view.js";
import {
  daPayloadFixture,
  dbEnabled,
  deploymentManifest,
  NOW,
  REQUIRED_RETENTION_MS,
  seedPayload,
} from "./retention-enforcement.executable-retention-deadline-alert.js";
import {
  countRows,
  FINAL_THROUGH,
  NOT_FINAL,
  prune,
  remainingHashes,
  seedPublished,
  seedQueueTerminal,
  withSweepServices,
} from "./retention-enforcement.terminal-merge.js";
import {
  deterministicFixtureBytes,
  provideDatabaseLayers,
  resetApplicationTables,
} from "./utils.js";

describe.skipIf(!dbEnabled)("challengeability-aware DA payload pruning", () => {
  beforeAll(async () => {
    await Effect.runPromise(
      provideDatabaseLayers(
        Effect.gen(function* () {
          const sql = yield* SqlClient.SqlClient;
          yield* sql`
              DROP SCHEMA public CASCADE;
              CREATE SCHEMA public;`;
          yield* NodeSchema.ensure;
        }),
      ) as Effect.Effect<void, never, never>,
    );
  }, 120_000);

  const run = <A>(
    effect: Effect.Effect<A, unknown, SqlClient.SqlClient | NodeConfig>,
  ) =>
    Effect.runPromise(
      provideDatabaseLayers(
        Effect.gen(function* () {
          yield* resetApplicationTables;
          const result = yield* effect;
          return result;
        }),
      ) as Effect.Effect<A, never, never>,
    );

  it("the real sweep preserves 119-day merged history promised for 120 days", async () => {
    const changed = {
      ...deploymentManifest,
      da:
        deploymentManifest.da.scheme === "committee-v1"
          ? {
              ...deploymentManifest.da,
              transportProfile: {
                ...deploymentManifest.da.transportProfile,
                retentionDays: 120,
              },
            }
          : deploymentManifest.da,
    };
    const manifest = verifyFinalizedDeploymentManifest(changed);
    const outcome = await run(
      Effect.gen(function* () {
        const expired = yield* seedPublished(
          new Date(NOW.getTime() - 121 * RETENTION_MS_PER_DAY),
          1,
        );
        const retained = yield* seedPublished(
          new Date(NOW.getTime() - 119 * RETENTION_MS_PER_DAY),
          2,
        );
        const latest = yield* seedPublished(NOW, 3);
        yield* withSweepServices(
          retentionSweepAction(
            {
              confirmedHeadHash: latest.headerHash,
              liveQueueHeaderHashes: [],
              finalThroughHeight: 1000,
            },
            NOW,
          ),
          undefined,
          manifest,
        );
        return {
          expired,
          retained,
          latest,
          remaining: yield* remainingHashes,
        };
      }),
    );
    expect(outcome.remaining).not.toContain(
      outcome.expired.headerHash.toString("hex"),
    );
    expect(outcome.remaining).toContain(
      outcome.retained.headerHash.toString("hex"),
    );
    expect(outcome.remaining).toContain(
      outcome.latest.headerHash.toString("hex"),
    );
  });

  it("releases a superseded merged header once a later merge is final, holding the newest", async () => {
    const old = new Date(NOW.getTime() - 40 * RETENTION_MS_PER_DAY);
    const outcome = await run(
      Effect.gen(function* () {
        yield* seedPublished(old);
        const later = yield* seedPublished(old, 2);
        return {
          deleted: yield* prune(),
          remaining: yield* remainingHashes,
          later: later.headerHash.toString("hex"),
        };
      }),
    );
    expect(outcome.deleted).toBe(1);
    expect(outcome.remaining).toEqual([outcome.later]);
  });

  it("retains block_time exactly at the promised history limit and prunes 1ms past it", async () => {
    const cutoff = new Date(NOW.getTime() - 15 * RETENTION_MS_PER_DAY);
    const outcome = await run(
      Effect.gen(function* () {
        const atCutoff = yield* seedPayload("at-cutoff", cutoff);
        yield* seedPayload("past-cutoff", new Date(cutoff.getTime() - 1));
        const deleted = yield* prune();
        return { deleted, remaining: yield* remainingHashes, atCutoff };
      }),
    );
    expect(outcome.deleted).toBe(1);
    expect(outcome.remaining).toEqual([outcome.atCutoff.toString("hex")]);
  });

  it("prunes only past the horizon when there is no terminal outcome", async () => {
    const old = new Date(NOW.getTime() - 40 * RETENTION_MS_PER_DAY);
    const outcome = await run(
      Effect.gen(function* () {
        yield* seedPayload("old", old);
        const young = yield* seedPayload(
          "young",
          new Date(NOW.getTime() - 1_000),
        );
        const deleted = yield* prune();
        return { deleted, remaining: yield* remainingHashes, young };
      }),
    );
    expect(outcome.deleted).toBe(1);
    expect(outcome.remaining).toEqual([outcome.young.toString("hex")]);
  });

  it("prunes past the horizon regardless of a merged outcome or its deployment", async () => {
    const old = new Date(NOW.getTime() - 40 * RETENTION_MS_PER_DAY);
    const outcome = await run(
      Effect.gen(function* () {
        const merged = yield* seedPayload("merged", old);
        yield* seedQueueTerminal(merged, "merged", 1);
        yield* seedPayload("unobserved", old);
        const deleted = yield* prune({ hubOraclePolicyId: undefined });
        return { deleted, remaining: yield* countRows };
      }),
    );
    expect(outcome).toEqual({ deleted: 2, remaining: 0 });
  });

  it("drops only unlanded own seals through the final slot, including a backlog", async () => {
    const outcome = await run(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const later = yield* seedPayload("later", new Date(NOW.getTime() + 1));
        const fetched = yield* seedPayload("fetched", NOW);
        yield* sql`UPDATE node_block_manifests SET origin = 'fetched' WHERE header_hash = ${fetched}`;
        const removed = yield* seedPayload("removed", NOW);
        yield* seedQueueTerminal(removed, "removed", 1);
        for (let index = 0; index < 51; index++)
          yield* seedPayload(`never-landed-${index}`, NOW);
        const deleted = yield* prune({
          view: {
            confirmedHeadHash: Buffer.alloc(28),
            finalThroughTime: NOW,
            finalThroughHeight: FINAL_THROUGH,
          },
        });
        const kept = [later, fetched, removed]
          .map((hash) => hash.toString("hex"))
          .sort();
        return { deleted, kept, remaining: yield* remainingHashes };
      }),
    );
    expect(outcome.deleted).toBe(51);
    expect(outcome.remaining).toEqual(outcome.kept);
  });

  it("retains a merged header inside the horizon", async () => {
    const young = new Date(NOW.getTime() - 1_000);
    const outcome = await run(
      Effect.gen(function* () {
        const merged = yield* seedPayload("young-merged", young);
        yield* seedQueueTerminal(merged, "merged", 1);
        const deleted = yield* prune();
        return { deleted, remaining: yield* remainingHashes, merged };
      }),
    );
    expect(outcome.deleted).toBe(0);
    expect(outcome.remaining).toEqual([outcome.merged.toString("hex")]);
  });

  it("retains young removed headers through the horizon, even after finality", async () => {
    const young = new Date(NOW.getTime() - 1_000);
    const outcome = await run(
      Effect.gen(function* () {
        const removed = yield* seedPayload("removed", young);
        yield* seedQueueTerminal(removed, "removed", 1);
        const recent = yield* seedPayload("removed-recent", young);
        yield* seedQueueTerminal(recent, "removed", 2, NOT_FINAL);
        const withoutDigest = yield* prune({ hubOraclePolicyId: undefined });
        const deleted = yield* prune();
        return {
          withoutDigest,
          deleted,
          remaining: yield* remainingHashes,
          removed,
          recent,
        };
      }),
    );
    expect(outcome.withoutDigest).toBe(0);
    expect(outcome.deleted).toBe(0);
    expect(outcome.remaining).toEqual(
      [outcome.removed.toString("hex"), outcome.recent.toString("hex")].sort(),
    );
  });

  it("keeps a removed header whose newest terminal row is a merge after it was put back", async () => {
    const young = new Date(NOW.getTime() - 1_000);
    const outcome = await run(
      Effect.gen(function* () {
        const header = yield* seedPayload("removed-then-merged", young);
        yield* seedQueueTerminal(header, "removed", 1);
        yield* seedQueueTerminal(header, "merged", 2);
        // A later final merge: the header is no longer the merge boundary.
        yield* seedQueueTerminal(
          deterministicFixtureBytes("later-boundary", 28),
          "merged",
          3,
        );
        return { deleted: yield* prune(), remaining: yield* remainingHashes };
      }),
    );
    expect(outcome.deleted).toBe(0);
    expect(outcome.remaining).toHaveLength(1);
  });

  it("retains the L1 confirmed head and live queue headers even when prunable", async () => {
    const old = new Date(NOW.getTime() - 40 * RETENTION_MS_PER_DAY);
    const outcome = await run(
      Effect.gen(function* () {
        const head = yield* seedPayload("head", old);
        const live = yield* seedPayload("live", old);
        const liveRemoved = yield* seedPayload("live-removed", NOW);
        yield* seedQueueTerminal(liveRemoved, "removed", 1);
        yield* seedPayload("unreferenced", old);
        const deleted = yield* prune({
          view: {
            confirmedHeadHash: head,
            liveQueueHeaderHashes: [live, liveRemoved],
          },
        });
        return {
          deleted,
          remaining: yield* remainingHashes,
          kept: [head, live, liveRemoved]
            .map((hash) => hash.toString("hex"))
            .sort(),
        };
      }),
    );
    expect(outcome.deleted).toBe(1);
    expect(outcome.remaining).toEqual(outcome.kept);
  });

  it("exempts the L1 confirmed head and live queue headers in the retention check", async () => {
    const queue = await makeRetentionL1Queue({
      confirmedHeadHash: deterministicFixtureBytes(
        "retention-check-head",
        28,
      ).toString("hex"),
      liveUtxosRoots: ["71".repeat(32), "72".repeat(32)],
    });
    // Every record is one minute from its deadline, inside the two-minute
    // threshold, so any that the check does not exempt alerts.
    const nearDeadline = new Date(Date.now() - REQUIRED_RETENTION_MS + 60_000);
    const result = await run(
      Effect.gen(function* () {
        const hashes = [
          deterministicFixtureBytes("retention-check-head", 28),
          ...queue.liveHeaderHashes.map((hash) => Buffer.from(hash, "hex")),
        ];
        for (const [index, headerHash] of hashes.entries()) {
          yield* storeSealedBlock({
            ...daPayloadFixture(`check-${index.toString()}`, nearDeadline),
            headerHash: headerHash,
          });
        }
        const control = yield* seedPayload("check-unreferenced", nearDeadline);
        const identity = ContractDeploymentIdentity.make({
          kind: "manifest",
          hubOraclePolicyId:
            deploymentManifestHubOraclePolicyId(deploymentManifest),
        });
        const check = yield* queue
          .provide(retentionCheckProgram(120_000))
          .pipe(Effect.provideService(ContractDeploymentIdentity, identity));
        const unthresholded = yield* queue
          .provide(retentionCheckProgram())
          .pipe(Effect.provideService(ContractDeploymentIdentity, identity));
        return { check, unthresholded, control: control.toString("hex") };
      }),
    );
    expect(result.check.checked).toBe(4);
    expect(result.check.stillChallengeable).toBe(1);
    expect(result.check.alerts.map(({ headerHash }) => headerHash)).toEqual([
      result.control,
    ]);
    // The same records without an operator threshold raise no alert.
    expect(result.unthresholded.stillChallengeable).toBe(1);
    expect(result.unthresholded.alerts).toEqual([]);
    expect(retentionCheckExitCode(result.unthresholded)).toBe(0);
  });

  it("declares block_time NOT NULL, so no row can escape the horizon", async () => {
    const outcome = await run(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const headerHash = yield* seedPayload("null-end", NOW);
        return yield* Effect.either(
          sql`UPDATE node_block_manifests SET block_time = NULL WHERE header_hash = ${headerHash}`,
        );
      }),
    );
    expect(outcome._tag).toBe("Left");
  });

  it("prunes DA payloads with RETENTION_DAYS=0 but leaves the wall-clock tables alone", async () => {
    const old = new Date(NOW.getTime() - 40 * RETENTION_MS_PER_DAY);
    const sweep = (retentionDays: number | undefined) =>
      run(
        Effect.gen(function* () {
          const sql = yield* SqlClient.SqlClient;
          yield* sql`DELETE FROM tx_rejections`;
          yield* seedPayload("split", old);
          yield* sql`INSERT INTO tx_rejections (tx_id, reject_code, created_at) VALUES (${deterministicFixtureBytes("split-rejection", 32)}, 'test', ${old})`;
          yield* withSweepServices(
            retentionSweepAction(
              {
                confirmedHeadHash: deterministicFixtureBytes("head", 28),
                liveQueueHeaderHashes: [],
              },
              NOW,
            ),
            retentionDays,
          );
          const rejections = yield* sql<{
            readonly count: string;
          }>`SELECT COUNT(*)::text AS count FROM tx_rejections`;
          return {
            daPayloads: yield* countRows,
            txRejections: Number(rejections[0]?.count ?? "0"),
          };
        }),
      );
    expect(await sweep(0)).toEqual({ daPayloads: 0, txRejections: 1 });
    expect(await sweep(15)).toEqual({ daPayloads: 0, txRejections: 0 });
    // Unset: the verified manifest's 15-day window applies.
    expect(await sweep(undefined)).toEqual({
      daPayloads: 0,
      txRejections: 0,
    });
  });

  it("dates the sweep at L1 now: a wall clock 10 minutes fast prunes no still-challengeable payload", async () => {
    const tenMinutesMs = 10 * 60_000;
    const remaining = await run(
      Effect.gen(function* () {
        // Challengeable for 5 more minutes at L1 now (NOW), past the
        // horizon on the wall clock (NOW + 10 minutes).
        const kept = yield* seedPayload(
          "fast-clock-kept",
          new Date(NOW.getTime() - REQUIRED_RETENTION_MS + 5 * 60_000),
        );
        // Past both the challenge and promised history limits at L1 now: the sweep did run.
        yield* seedPayload(
          "fast-clock-pruned",
          new Date(NOW.getTime() - 15 * RETENTION_MS_PER_DAY - 60_000),
        );
        vi.useFakeTimers({ toFake: ["Date"] });
        vi.setSystemTime(NOW.getTime() + tenMinutesMs);
        yield* withSweepServices(
          retentionSweeperFiber(Schedule.recurs(0), {
            fetchL1View: Effect.succeed({
              confirmedHeadHash: deterministicFixtureBytes("head", 28),
              liveQueueHeaderHashes: [],
            }),
            l1NowMs: Effect.succeed(NOW.getTime()),
          }),
          0,
        ).pipe(
          Effect.provideService(Lucid, {} as never),
          Effect.provideService(MidgardContracts, {} as never),
          Effect.ensuring(Effect.sync(() => vi.useRealTimers())),
        );
        return { hashes: yield* remainingHashes, kept: kept.toString("hex") };
      }),
    );
    expect(remaining.hashes).toEqual([remaining.kept]);
  });

  it("prunes no DA payload in a sweep without an L1 view", async () => {
    const old = new Date(NOW.getTime() - 40 * RETENTION_MS_PER_DAY);
    const remaining = await run(
      Effect.gen(function* () {
        yield* seedPayload("no-view", old);
        yield* withSweepServices(retentionSweepAction(undefined, NOW), 0);
        return yield* countRows;
      }),
    );
    expect(remaining).toBe(1);
  });
});
