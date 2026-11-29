/**
 * The pending pool: what it answers a submitter, what it refuses, the order
 * it hands txs to validation in, and what it remembers of a judged tx.
 */
import { createHash } from "node:crypto";

import { Either } from "effect";
import { describe, expect, it } from "vitest";

import {
  type SpendableView,
  UNKNOWN_SPENDABLE_VIEW,
} from "../src/services/admission-input-claims.js";
import {
  type AdmissionRequest,
  type AdmissionResult,
  makePendingPool,
  type PendingPoolService,
} from "../src/services/pending-pool.js";

const sha = (label: string): Buffer =>
  createHash("sha256").update(label).digest();

const request = (
  label: string,
  options: {
    readonly bytes?: number;
    /** The length of its encoded Phase A candidate. */
    readonly candidateBytes?: number;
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
    candidate: Buffer.alloc(options.candidateBytes ?? 0, 2),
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
      { right: { kind: "duplicate", status: "queued" } },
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

    // A tx's bytes and its candidate's count together.
    const bytes = poolOf(100, 1_000);
    const big = (label: string) =>
      request(label, { bytes: 200, candidateBytes: 100 });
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
      request(label, { spends: ["in"], candidateBytes: 50 });
    admit(pool, [spender("a")]);
    expect(admit(pool, [spender("b")]).map(outcome)).toEqual([
      "AdmissionInputSpentError",
    ]);

    pool.settle(pool.take(10, 0), "rejected");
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

  it("takes a given-back tx again before newer ones, after a delay that doubles to a cap", () => {
    const pool = poolOf(10);
    const [a, b, c] = ["a", "b", "c"].map((l) => request(l));
    admit(pool, [a!, b!]);

    let taken = pool.take(10, 0);
    pool.giveBack(taken, 1_000);
    admit(pool, [c!]);
    expect(pool.size()).toMatchObject({ txs: 3, queued: 3 });
    expect(pool.statusOf(a!.txId)?.status).toBe("queued");
    // Before the delay only the newer tx is ready.
    expect(ids(pool.take(10, 1_099))).toEqual([c!.txIdHex]);

    // 100 ms after the first attempt, then 200, 400, and 400 again.
    let givenBackAt = 1_000;
    for (const delay of [100, 200, 400, 400]) {
      expect(pool.take(10, givenBackAt + delay - 1)).toEqual([]);
      taken = pool.take(10, givenBackAt + delay);
      expect(ids(taken)).toEqual([a!.txIdHex, b!.txIdHex]);
      givenBackAt += 10_000;
      pool.giveBack(taken, givenBackAt);
    }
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

  it("forgets the oldest verdicts past its memory, and then takes the tx as new", () => {
    const pool = makePendingPool({
      maxTxs: 10,
      maxBytes: 1 << 30,
      retryBaseMs: 1,
      retryMaxMs: 1,
      recentTxIdCapacity: 2,
    });
    const offers = ["a", "b", "c"].map((l) => request(l));
    admit(pool, offers);
    pool.settle(pool.take(10, 0), "accepted");

    expect(pool.knows(offers[0]!.txId)).toBe(false);
    expect(admit(pool, offers).map(outcome)).toEqual([
      "new",
      "duplicate",
      "duplicate",
    ]);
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

  it("refuses every tx once it stops accepting, and still hands out what it holds", () => {
    const pool = poolOf(10);
    const held = request("a");
    admit(pool, [held]);
    pool.stopAccepting();

    expect(admit(pool, [held, request("b")]).map(outcome)).toEqual([
      "AdmissionStoppedError",
      "AdmissionStoppedError",
    ]);
    expect(admit(pool, [request("c")], "peer").map(outcome)).toEqual([
      "AdmissionStoppedError",
    ]);
    expect(ids(pool.take(10, 0))).toEqual([held.txIdHex]);
  });
});
