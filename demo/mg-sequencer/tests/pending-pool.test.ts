/**
 * The pending pool: what it answers a submitter, what it refuses, the order
 * it hands txs to validation in, and what it remembers of a judged tx.
 */
import { createHash } from "node:crypto";

import { Effect, Either, Logger } from "effect";
import { describe, expect, it } from "vitest";

import {
  RELOADING_SPENDABLE_VIEW,
  type SpendableView,
  UNKNOWN_SPENDABLE_VIEW,
} from "../src/services/admission-input-claims.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import {
  type AdmissionRequest,
  type AdmissionResult,
  makePendingPool,
  PENDING_POOL_LOST_TX_LOG_SAMPLE_LIMIT,
  PendingPool,
  PendingPoolLive,
  type PendingPoolService,
} from "../src/services/pending-pool.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

const sha = (label: string): Buffer =>
  createHash("sha256").update(label).digest();

const request = (
  label: string,
  options: {
    readonly bytes?: number;
    /** The length of its encoded commit material. */
    readonly materialBytes?: number;
    readonly witnesses?: string;
    readonly spends?: readonly string[];
    readonly produces?: readonly string[];
  } = {},
): AdmissionRequest => {
  const txId = sha(`tx:${label}`);
  return {
    txId,
    txIdHex: txId.toString("hex"),
    txCbor: Buffer.alloc(options.bytes ?? 100, 1),
    txFullHash: sha(`full:${label}:${options.witnesses ?? ""}`),
    spentOutRefs: options.spends ?? [],
    producedOutRefs: options.produces ?? [],
    material: Buffer.alloc(options.materialBytes ?? 0, 2),
  };
};

const poolOf = (maxTxs: number, maxBytes = 1 << 30) =>
  makePendingPool({ maxTxs, maxBytes, retryBaseMs: 100, retryMaxMs: 400 });

const admit = (
  pool: PendingPoolService,
  requests: readonly AdmissionRequest[],
  submitSource: "native" | "peer" = "native",
  spendable: SpendableView = UNKNOWN_SPENDABLE_VIEW,
) => pool.admit(requests, submitSource, spendable);

/** `new`, `duplicate`, or the refusal's tag. */
const outcome = (result: AdmissionResult): string =>
  Either.isRight(result) ? result.right.kind : result.left._tag;

const ids = (txs: readonly { readonly txIdHex: string }[]) =>
  txs.map((tx) => tx.txIdHex);

describe("the pending pool", () => {
  it("takes a tx once, answers the same bytes as a duplicate and other witnesses as a conflict", () => {
    const pool = poolOf(10);
    const tx = request("a");

    const [first] = admit(pool, [tx]);
    expect(first).toMatchObject({
      right: { kind: "new", txIdHex: tx.txIdHex, status: "queued" },
    });
    expect(
      admit(pool, [tx, request("a", { witnesses: "other" })]),
    ).toMatchObject([
      {
        right: {
          kind: "duplicate",
          status: "queued",
          firstSeenAt: Either.getOrThrow(first!).firstSeenAt,
        },
      },
      { left: { _tag: "TxAdmissionConflictError", txIdHex: tx.txIdHex } },
    ]);
    expect(pool.size()).toEqual({ txs: 1, bytes: 100, queued: 1 });
    expect(pool.knows(tx.txId)).toBe(true);
    expect(pool.knows(sha("tx:never"))).toBe(false);
  });

  it("gives each tx of one call its own answer", () => {
    const pool = poolOf(10);
    const results = admit(pool, [
      request("a", { spends: ["in"] }),
      request("b", { spends: ["in"] }),
      request("a", { spends: ["in"] }),
      request("c"),
    ]);
    expect(results.map(outcome)).toEqual([
      "new",
      "AdmissionInputSpentError",
      "duplicate",
      "new",
    ]);
    expect(ids(pool.held())).toEqual(ids([request("a"), request("c")]));
  });

  it("lets users fill four fifths of each bound and peers the rest", () => {
    const rows = poolOf(5);
    const offers = ["a", "b", "c", "d", "e", "f", "g"].map((l) => request(l));
    expect(admit(rows, offers.slice(0, 5)).map(outcome)).toEqual([
      "new",
      "new",
      "new",
      "new",
      "TxAdmissionBacklogFullError",
    ]);
    expect(admit(rows, offers.slice(4), "peer")).toMatchObject([
      { right: { kind: "new" } },
      { left: { backlog: 5, maxBacklog: 5, unit: "rows" } },
      { left: { backlog: 5, maxBacklog: 5, unit: "rows" } },
    ]);
    // A full pool still answers a tx it holds.
    expect(admit(rows, offers.slice(0, 1)).map(outcome)).toEqual(["duplicate"]);

    // A tx's bytes and its material's count together.
    const bytes = poolOf(100, 1_000);
    const big = (label: string) =>
      request(label, { bytes: 200, materialBytes: 100 });
    expect(admit(bytes, [big("a"), big("b"), big("c")])).toMatchObject([
      { right: { kind: "new" } },
      { right: { kind: "new" } },
      { left: { backlog: 600, maxBacklog: 800, unit: "bytes" } },
    ]);
    expect(admit(bytes, [big("c"), big("d")], "peer")).toMatchObject([
      { right: { kind: "new" } },
      { left: { backlog: 900, maxBacklog: 1_000, unit: "bytes" } },
    ]);
    // A tx that does not fit leaves room for a smaller one.
    expect(
      admit(bytes, [request("small", { bytes: 100 })], "peer").map(outcome),
    ).toEqual(["new"]);
    expect(bytes.size()).toEqual({ txs: 4, bytes: 1_000, queued: 4 });
  });

  it("refuses a user's tx whose input a pending tx spends or the ledger does not hold, and never a peer's", () => {
    const pool = poolOf(10);
    const ledger: SpendableView = (outRef) => outRef === "held";

    const parent = request("parent", { spends: ["held"], produces: ["out"] });
    expect(admit(pool, [parent], "native", ledger).map(outcome)).toEqual([
      "new",
    ]);
    expect(
      admit(
        pool,
        [
          request("rival", { spends: ["held"] }),
          request("child", { spends: ["out"] }),
          request("stray", { spends: ["unknown"] }),
        ],
        "native",
        ledger,
      ),
    ).toMatchObject([
      {
        left: {
          _tag: "AdmissionInputSpentError",
          reason: "claimed",
          spentByTxIdHex: parent.txIdHex,
        },
      },
      { right: { kind: "new" } },
      { left: { _tag: "AdmissionInputSpentError", reason: "not_in_ledger" } },
    ]);
    // A ledger view that cannot tell refuses nothing.
    expect(
      admit(pool, [request("blind", { spends: ["unknown"] })]).map(outcome),
    ).toEqual(["new"]);
    expect(
      admit(
        pool,
        [
          request("peer-rival", { spends: ["held"] }),
          request("peer-stray", { spends: ["nowhere"] }),
        ],
        "peer",
        ledger,
      ).map(outcome),
    ).toEqual(["new", "new"]);
  });

  it("frees a judged or forgotten tx's inputs, bytes and row", () => {
    const pool = poolOf(10);
    const spender = (label: string) =>
      request(label, { spends: ["in"], materialBytes: 50 });
    admit(pool, [spender("a")]);
    // A tx validation gave back is still pending, so its input stays claimed.
    pool.giveBack(pool.take(10, 0), 0);
    expect(admit(pool, [spender("b")]).map(outcome)).toEqual([
      "AdmissionInputSpentError",
    ]);

    pool.settle(pool.take(10, 1_000), "rejected");
    expect(pool.size()).toEqual({ txs: 0, bytes: 0, queued: 0 });
    expect(admit(pool, [spender("b")]).map(outcome)).toEqual(["new"]);

    pool.forget(pool.take(10, 0));
    expect(pool.size()).toEqual({ txs: 0, bytes: 0, queued: 0 });
    expect(pool.claimStats()).toEqual({ txs: 0, claims: 0, produced: 0 });
    expect(admit(pool, [spender("c")]).map(outcome)).toEqual(["new"]);
  });

  it("hands txs to validation oldest first, each once", () => {
    const pool = poolOf(10);
    const offers = ["a", "b", "c", "d", "e"].map((l) => request(l));
    admit(pool, offers.slice(0, 3));
    admit(pool, offers.slice(3), "peer");

    const first = pool.take(2, 0);
    expect(ids(first)).toEqual(ids(offers.slice(0, 2)));
    expect(first.map((tx) => tx.submitSource)).toEqual(["native", "native"]);
    expect(pool.size()).toMatchObject({ txs: 5, queued: 3 });
    expect(pool.statusOf(offers[0]!.txId)?.status).toBe("validating");
    expect(pool.statusOf(offers[2]!.txId)?.status).toBe("queued");

    const second = pool.take(10, 0);
    expect(ids(second)).toEqual(ids(offers.slice(2)));
    expect(second.map((tx) => tx.submitSource)).toEqual([
      "native",
      "peer",
      "peer",
    ]);
    expect(pool.take(10, 0)).toEqual([]);
  });

  it("gates newer txs behind delayed given-back txs in strict admission order, doubling delay to a cap", () => {
    const pool = poolOf(10);
    const [a, b, c] = ["a", "b", "c"].map((l) => request(l));
    admit(pool, [a!, b!]);

    let taken = pool.take(10, 0);
    pool.giveBack(taken, 1_000);
    admit(pool, [c!]);
    expect(pool.size()).toMatchObject({ txs: 3, queued: 3 });
    expect(pool.statusOf(a!.txId)?.status).toBe("queued");
    // Before the delay passes, newer queued txs must never overtake returned ones.
    expect(pool.take(10, 1_099)).toEqual([]);

    // 100 ms after the first attempt, then 200, 400, and 400 again.
    let givenBackAt = 1_000;
    for (const delay of [100, 200, 400, 400]) {
      expect(pool.take(10, givenBackAt + delay - 1)).toEqual([]);
      taken = pool.take(2, givenBackAt + delay);
      expect(ids(taken)).toEqual([a!.txIdHex, b!.txIdHex]);
      givenBackAt += 10_000;
      pool.giveBack(taken, givenBackAt);
    }
    // Once returned drains completely in one call, queued txs follow in order.
    expect(ids(pool.take(10, givenBackAt + 400))).toEqual([
      a!.txIdHex,
      b!.txIdHex,
      c!.txIdHex,
    ]);
  });

  it("never skips an unready returned tx for a later ready returned tx, nor overtakes an unwinding newer batch", () => {
    const pool = poolOf(10);
    const [a, b, c] = ["a", "b", "c"].map((l) => request(l));
    admit(pool, [a!, b!, c!]);

    // Pipelined Batch 1 (`a`) and Batch 2 (`b`) while `c` remains in `queue`.
    const batch1 = pool.take(1, 0);
    const batch2 = pool.take(1, 0);
    expect(ids(batch1)).toEqual([a!.txIdHex]);
    expect(ids(batch2)).toEqual([b!.txIdHex]);

    // Batch 1 gives back immediately while Batch 2 is still unwinding from the
    // old epoch: `take` waits until Batch 2 also returns so `c` cannot jump
    // ahead of `b`.
    pool.giveBackImmediate(batch1);
    expect(pool.take(10, 100)).toEqual([]);

    // Now Batch 2 gives back immediately as well: all three take in strict seq order.
    pool.giveBackImmediate(batch2);
    const all = pool.take(10, 100);
    expect(ids(all)).toEqual([a!.txIdHex, b!.txIdHex, c!.txIdHex]);

    // Mixed retry delays inside `returned`: `a` has 100 ms backoff, `b` has 0 ms.
    // `take` must not skip `a` to take `b` or `c`.
    pool.giveBack([all[0]!], 1_000);
    pool.giveBackImmediate([all[1]!]);
    pool.giveBackImmediate([all[2]!]);
    expect(pool.take(10, 1_099)).toEqual([]);
    expect(ids(pool.take(10, 1_100))).toEqual([
      a!.txIdHex,
      b!.txIdHex,
      c!.txIdHex,
    ]);
  });

  it("gives back immediately without escalating retry backoff attempts", () => {
    const pool = poolOf(10);
    const tx = request("a");
    admit(pool, [tx]);

    // Five immediate epoch-fence give-backs stay immediately takeable and do
    // not grow the backoff counter.
    for (let i = 0; i < 5; i += 1) {
      const taken = pool.take(10, 1_000);
      expect(ids(taken)).toEqual([tx.txIdHex]);
      pool.giveBackImmediate(taken);
    }
    // Immediate give-back is even immune to a small backward clock step.
    const taken = pool.take(10, 999);
    expect(ids(taken)).toEqual([tx.txIdHex]);
    // A real failure afterwards starts at base delay (100 ms), not 400 ms.
    pool.giveBack(taken, 2_000);
    expect(pool.take(10, 2_099)).toEqual([]);
    expect(ids(pool.take(10, 2_100))).toEqual([tx.txIdHex]);
  });

  it("refuses native txs with AdmissionLedgerViewReloadingError without indexing producer outputs, while keeping 409 precedence and allowing pending parents and peers", () => {
    const pool = poolOf(10);
    const present: SpendableView = (outRef) =>
      outRef === "held" ? true : "reloading";

    const parent = request("parent", { spends: ["held"], produces: ["p-out"] });
    const bad = request("bad", { spends: ["missing"], produces: ["bad-out"] });
    const grandchild = request("grandchild", { spends: ["bad-out"] });
    const child = request("child", { spends: ["p-out"] });
    const rival = request("rival", { spends: ["missing", "held"] });

    expect(
      admit(
        pool,
        [parent, bad, grandchild, child, rival],
        "native",
        present,
      ).map(outcome),
    ).toEqual([
      "new",
      "AdmissionLedgerViewReloadingError",
      "AdmissionLedgerViewReloadingError",
      "new",
      // Definite 409 (`held` is already claimed by `parent`) beats 503 (`missing`).
      "AdmissionInputSpentError",
    ]);
    // Even under a full reload view, a pending parent's output is admissible
    // and peer gossip is never refused.
    expect(
      admit(
        pool,
        [request("peer-reloading", { spends: ["missing"] })],
        "peer",
        RELOADING_SPENDABLE_VIEW,
      ).map(outcome),
    ).toEqual(["new"]);
  });

  it("ignores a give-back, verdict or forget for a tx it no longer holds as validating", () => {
    const pool = poolOf(10);
    const tx = request("a");
    admit(pool, [tx]);
    const taken = pool.take(10, 0);
    pool.settle(taken, "accepted");

    pool.forget(taken);
    pool.giveBack(taken, 0);
    expect(pool.statusOf(tx.txId)?.status).toBe("accepted");
    expect(pool.size()).toEqual({ txs: 0, bytes: 0, queued: 0 });

    const other = request("b");
    admit(pool, [other]);
    pool.settle(pool.held(), "rejected");
    expect(pool.statusOf(other.txId)?.status).toBe("queued");
  });

  it("answers a judged tx's resubmission with its verdict, and takes a forgotten one as new", () => {
    const pool = poolOf(10);
    const [accepted, rejected, forgotten] = ["a", "b", "c"].map((l) =>
      request(l),
    );
    admit(pool, [accepted!, rejected!, forgotten!]);
    const [first, second, third] = pool.take(10, 0);
    pool.settle([first!], "accepted");
    pool.settle([second!], "rejected");
    pool.forget([third!]);

    expect(pool.statusOf(accepted!.txId)?.status).toBe("accepted");
    expect(pool.statusOf(rejected!.txId)?.status).toBe("rejected");
    expect(pool.statusOf(forgotten!.txId)).toBeUndefined();
    expect(pool.knows(forgotten!.txId)).toBe(false);
    expect(
      admit(pool, [
        accepted!,
        rejected!,
        request("a", { witnesses: "other" }),
        forgotten!,
      ]),
    ).toMatchObject([
      { right: { kind: "duplicate", status: "accepted" } },
      { right: { kind: "duplicate", status: "rejected" } },
      { left: { _tag: "TxAdmissionConflictError" } },
      { right: { kind: "new", status: "queued" } },
    ]);
    expect(pool.size()).toMatchObject({ txs: 1 });
  });

  it("reports the age of the oldest tx still waiting", () => {
    const pool = poolOf(10);
    expect(pool.oldestQueuedAgeMs(Date.now())).toBe(0);
    admit(pool, [request("a"), request("b")]);
    const admittedAt = pool.held()[0]!.admittedAtMs;
    expect(pool.oldestQueuedAgeMs(admittedAt + 250)).toBe(250);

    const taken = pool.take(2, admittedAt);
    expect(pool.oldestQueuedAgeMs(admittedAt + 250)).toBe(0);
    pool.giveBack(taken, admittedAt);
    expect(pool.oldestQueuedAgeMs(admittedAt + 300)).toBe(300);
  });

  it("refuses every tx once it stops accepting, reports isAccepting=false, and still hands out what it holds", () => {
    const pool = poolOf(10);
    const held = request("a");
    expect(pool.isAccepting()).toBe(true);
    admit(pool, [held]);
    pool.stopAccepting();
    expect(pool.isAccepting()).toBe(false);

    expect(admit(pool, [held, request("b")]).map(outcome)).toEqual([
      "AdmissionStoppedError",
      "AdmissionStoppedError",
    ]);
    expect(admit(pool, [request("c")], "peer").map(outcome)).toEqual([
      "AdmissionStoppedError",
    ]);
    expect(ids(pool.take(10, 0))).toEqual([held.txIdHex]);
  });

  it("caps lost tx id log annotations on shutdown while preserving lostCount and lostBytes", async () => {
    const logged: Array<{
      readonly message: unknown;
      readonly annotations: Record<string, unknown>;
    }> = [];
    const captureLogger = Logger.make(({ message, annotations }) => {
      logged.push({
        message,
        annotations: Object.fromEntries(annotations),
      });
    });
    const total = PENDING_POOL_LOST_TX_LOG_SAMPLE_LIMIT + 15;
    await Effect.runPromise(
      Effect.scoped(
        Effect.gen(function* () {
          const pool = yield* PendingPool;
          const batch = Array.from({ length: total }, (_, index) =>
            request(`lost-${index.toString()}`),
          );
          pool.admit(batch, "peer", UNKNOWN_SPENDABLE_VIEW);
        }).pipe(Effect.provide(PendingPoolLive)),
      ).pipe(
        Effect.provideService(
          NodeConfig,
          makeTestNodeConfig({ PENDING_POOL_MAX_TXS: total + 10 }),
        ),
        Effect.provide(Logger.replace(Logger.defaultLogger, captureLogger)),
      ),
    );
    expect(logged).toHaveLength(1);
    expect(logged[0]!.annotations.lostCount).toBe(total);
    expect(Number(logged[0]!.annotations.lostBytes)).toBeGreaterThan(0);
    expect(logged[0]!.annotations.lostTxIdsTruncated).toBe(true);
    expect(logged[0]!.annotations.lostTxIds).toHaveLength(
      PENDING_POOL_LOST_TX_LOG_SAMPLE_LIMIT,
    );
  });
});
