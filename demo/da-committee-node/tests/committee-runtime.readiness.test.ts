import type { AddressInfo } from "node:net";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { DA_WANTED_HEADERS_MAX } from "@al-ft/midgard-core/da-blob";
import * as SDK from "@al-ft/midgard-sdk/core";
import { beforeAll, describe, expect, it, onTestFinished } from "vitest";

import { createCommitteeApiServer } from "../src/api/server.js";
import {
  committeeReadinessReasons,
  type CommitteeReadinessState,
} from "../src/runtime/committee-readiness.js";
import { Gate } from "./helpers/committee-members.js";
import { until } from "./helpers/member-network-waits.js";
import { newPeer, registryOf } from "./helpers/member-networks.js";
import {
  BACKED_POOL,
  paramsOutput,
  startRuntimeChain,
} from "./helpers/runtime-chain.js";
import { landingHeader, nodeOutput } from "./l1-follower/landing-chain.js";
import { queueOutput } from "./l1-follower/queue-sim-traffic.js";

const TIMEOUT_MS = 120_000;

beforeAll(async () => {
  await ledgerEd25519SignatureReady();
});

const READY: CommitteeReadinessState = {
  l1: [],
  queueTable: { kind: "decoded" },
  memberFault: undefined,
  daParams: { kind: "match" },
  bondPool: BACKED_POOL,
  wantedListFull: false,
};

describe("the committee member's readiness reasons", () => {
  it("names none when every condition holds", () => {
    expect(committeeReadinessReasons(READY)).toEqual([]);
  });

  it.each<[string, Partial<CommitteeReadinessState>, string]>([
    [
      "an unhealthy follower source",
      { l1: [{ reason: "l1_follower_unavailable", detail: "socket gone" }] },
      "l1_follower_unavailable: socket gone",
    ],
    [
      "an undecodable queue row",
      { queueTable: { kind: "undecoded" } },
      "l1_state_queue_unhealthy: invalid_output: the queue table holds a state queue output this node cannot decode",
    ],
    [
      "an unread queue table",
      { queueTable: { kind: "unread", reason: "connection refused" } },
      "l1_state_queue_unhealthy: connection refused",
    ],
    [
      "a member fault",
      { memberFault: "Native MPF owner exited" },
      "committee_member_failed: Native MPF owner exited",
    ],
    [
      "differing DA parameters",
      { daParams: { kind: "mismatch", reason: "threshold differs" } },
      "l1_da_params_mismatch: threshold differs",
    ],
    [
      "unread DA parameters",
      { daParams: { kind: "unread", reason: "no output" } },
      "l1_da_params_unavailable: no output",
    ],
    [
      "a short bond pool",
      { bondPool: { ...BACKED_POOL, backing: 1n, short: true } },
      "da_bond_pool_backing_short: backing=1, required=500000000, checkedAt=2026-12-01T00:00:00.000Z",
    ],
    [
      "a withdrawing bond pool",
      { bondPool: { ...BACKED_POOL, state: "withdrawing", unlockAt: 9n } },
      "da_bond_pool_withdrawing: unlockAt=9, checkedAt=2026-12-01T00:00:00.000Z",
    ],
    [
      "a full wanted list",
      { wantedListFull: true },
      `da_wanted_headers_full: the landing comparison stopped at ${DA_WANTED_HEADERS_MAX.toString()} wanted headers`,
    ],
  ])("names %s, and only that", (_label, failing, reason) => {
    expect(committeeReadinessReasons({ ...READY, ...failing })).toEqual([
      reason,
    ]);
  });
});

const get = async (port: number, path: string) => {
  const response = await fetch(`http://127.0.0.1:${port.toString()}${path}`);
  return { status: response.status, body: (await response.json()) as unknown };
};

describe("the committee runtime's readiness and health", () => {
  it(
    "is ready only while the follower, its queue table, the DA parameters, the bond pool and the landing comparison are",
    async () => {
      const peer = await newPeer();
      let l1Unhealthy = false;
      let pool = BACKED_POOL;
      const node = await startRuntimeChain(peer, registryOf([peer]), {
        l1Readiness: () =>
          l1Unhealthy
            ? [{ reason: "l1_follower_unavailable", detail: "socket gone" }]
            : [],
        readBondPool: async () => pool,
      });
      const reasons = async () => (await node.runtime.readiness()).reasons;
      const statusRead = async () => {
        const before = node.paramsReads();
        await node.status();
        await until(() => node.paramsReads() > before);
      };

      await statusRead();
      expect(await reasons()).toEqual([
        "l1_da_params_unavailable: expected exactly one DA params UTxO, found 0",
      ]);
      await node.land([paramsOutput()]);
      await statusRead();
      expect(await node.runtime.readiness()).toEqual({
        ready: true,
        reasons: [],
        l1Source: [],
        poolReadStartedAt: expect.stringMatching(/^\d{4}-\d\d-\d\dT/u),
      });

      l1Unhealthy = true;
      expect(await reasons()).toEqual(["l1_follower_unavailable: socket gone"]);
      l1Unhealthy = false;

      pool = { ...BACKED_POOL, backing: 1n, short: true };
      await node.runtime.runTick();
      expect(await reasons()).toEqual([
        "da_bond_pool_backing_short: backing=1, required=500000000, checkedAt=2026-12-01T00:00:00.000Z",
      ]);
      pool = BACKED_POOL;
      await node.runtime.runTick();
      expect(await reasons()).toEqual([]);

      const {
        refs: [undecodable],
      } = await node.land([
        queueOutput(
          `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${"ab".repeat(28)}`,
          Buffer.from("00", "hex"),
        ),
      ]);
      expect(await reasons()).toEqual([
        "l1_state_queue_unhealthy: invalid_output: the queue table holds a state queue output this node cannot decode",
      ]);
      // Spent, the row goes in the prune step whose boundary passes the
      // spend.
      const { slot: spentAt } = await node.land([], [undecodable!]);
      do {
        await node.advance(1);
      } while ((await node.prune()).prunedThroughSlot < spentAt);
      expect(await reasons()).toEqual([]);

      const many = Array.from({ length: DA_WANTED_HEADERS_MAX }, (_, index) =>
        landingHeader(index + 1),
      );
      await node.land(many.map((header) => nodeOutput(header)));
      await node.land([nodeOutput(landingHeader(DA_WANTED_HEADERS_MAX + 1))]);
      await node.status();
      await node.runtime.runTick();
      expect(await reasons()).toEqual([
        `da_wanted_headers_full: the landing comparison stopped at ${DA_WANTED_HEADERS_MAX.toString()} wanted headers`,
      ]);
    },
    TIMEOUT_MS,
  );

  it(
    "serves the member's health numbers on /healthz, and a tick hung past the L1 view deadline as unhealthy",
    async () => {
      const peer = await newPeer();
      const pool = new Gate();
      let now = 0;
      const node = await startRuntimeChain(peer, registryOf([peer]), {
        readBondPool: async () => {
          await pool.pass();
          return BACKED_POOL;
        },
        now: () => now,
      });
      const api = createCommitteeApiServer({
        readiness: () => node.runtime.readiness(),
        health: node.runtime.health,
      });
      await api.listen(0, "127.0.0.1");
      onTestFinished(() => api.close());
      const port = (api.address() as AddressInfo).port;
      const numbers = {
        unheldHeaders: { count: 0, comparisonStopped: false },
        lastAttestations: {},
        rejectedBlocks: { count: 0, lastReason: null },
        lastSignedAt: null,
      };

      expect(await get(port, "/healthz")).toEqual({
        status: 200,
        body: { ok: true, member: numbers },
      });

      // The tick the start ran has ended.
      await node.runtime.runTick();
      pool.shut();
      const ticking = node.runtime.runTick();
      now += 600_001;
      expect(await get(port, "/healthz")).toEqual({
        status: 503,
        body: {
          ok: false,
          reason: "committee_tick_hung:600001",
          member: numbers,
        },
      });
      pool.open();
      await ticking;
      expect((await get(port, "/healthz")).status).toBe(200);
    },
    TIMEOUT_MS,
  );
});
