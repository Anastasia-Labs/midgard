import { randomBytes } from "node:crypto";

import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import {
  type BlobCheckResult,
  checkBlob,
  DA_LEAF_ROOTS,
} from "../src/da/blob-check.js";
import { builtCheckWorkerEntry, CheckPool } from "../src/member/check-pool.js";
import { blockOverPayload } from "./helpers.da-blocks.js";
import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";
import { COMMITMENT } from "./helpers/committee-members.js";

/** Small enough that the every-source payload spans several blobs. */
const ENTRIES_PER_BLOB = 3;

/** Each pool's four workers load the built packages before their first job,
 * which takes longer than a unit test on a loaded machine. */
const POOL_TEST_TIMEOUT_MS = 30_000;

let blobs: readonly Buffer[];

beforeAll(async () => {
  ({ blobs } = await blockOverPayload(
    await payloadWithEverySource(),
    ENTRIES_PER_BLOB,
  ));
});

let pools: CheckPool[] = [];

afterEach(async () => {
  const closing = pools;
  pools = [];
  await Promise.all(closing.map((pool) => pool.close()));
});

/** A pool on the built worker, and what its `onFailure` was called with. */
const openPool = () => {
  const failures: Error[] = [];
  const pool = new CheckPool(builtCheckWorkerEntry(), (error) => {
    failures.push(error);
  });
  pools.push(pool);
  return { pool, failures };
};

const commitmentOf = (blobs: readonly Uint8Array[]) => ({
  deploymentIdentity: COMMITMENT.deploymentIdentity,
  headerHash: "ef".repeat(28),
  blobs,
  geometry: COMMITMENT.responseGeometry,
});

/** A blob that owns its whole buffer, so the pool transfers it. */
const ownCopy = (blob: Uint8Array): Uint8Array => new Uint8Array(blob);

const comparable = (result: BlobCheckResult | undefined) =>
  result && {
    ...result,
    requests: DA_LEAF_ROOTS.map((root) =>
      Buffer.from(result.requests[root]).toString("hex"),
    ),
  };

describe("the member's check pool", () => {
  it(
    "checks blobs and builds a commitment on its workers as this thread does",
    async () => {
      const { pool, failures } = openPool();
      expect(blobs.length).toBeGreaterThan(2);

      const results = await Promise.all(
        blobs.map((blob) => pool.checkBlob(ownCopy(blob))),
      );
      const made = await pool.commitment(commitmentOf(blobs.map(ownCopy)));

      expect(results.map(comparable)).toEqual(
        (await Promise.all(blobs.map(checkBlob))).map(comparable),
      );
      expect(
        made.cbor.equals(
          Buffer.from(buildDaCommitmentV1(commitmentOf(blobs)).cbor),
        ),
      ).toBe(true);
      expect(failures).toEqual([]);
    },
    POOL_TEST_TIMEOUT_MS,
  );

  it(
    "takes a blob that owns its whole buffer without copying it",
    async () => {
      const { pool } = openPool();
      const [blob] = blobs;
      const owning = ownCopy(blob!);

      await pool.checkBlob(owning);

      expect(owning.byteLength).toBe(0);
    },
    POOL_TEST_TIMEOUT_MS,
  );

  it(
    "refuses bytes that are no blob, and goes on checking",
    async () => {
      const { pool, failures } = openPool();
      const [blob] = blobs;

      expect(await pool.checkBlob(randomBytes(1_024))).toBeUndefined();
      expect(await pool.checkBlob(ownCopy(blob!))).toBeDefined();
      expect(failures).toEqual([]);
    },
    POOL_TEST_TIMEOUT_MS,
  );

  it(
    "fails once on a job that throws, and rejects the jobs after",
    async () => {
      const { pool, failures } = openPool();

      await expect(
        pool.commitment({
          ...commitmentOf(blobs.map(ownCopy)),
          geometry: { ...COMMITMENT.responseGeometry, chunkByteLength: 0 },
        }),
      ).rejects.toThrow(/chunkByteLength must be a positive/);
      await expect(pool.checkBlob(ownCopy(blobs[0]!))).rejects.toThrow(
        /closed/,
      );

      expect(failures).toHaveLength(1);
      expect(failures[0]!.message).toMatch(/chunkByteLength/);
    },
    POOL_TEST_TIMEOUT_MS,
  );

  it(
    "rejects the open and later jobs once closed, without failing",
    async () => {
      const { pool, failures } = openPool();
      const [blob] = blobs;

      const open = expect(pool.checkBlob(ownCopy(blob!))).rejects.toThrow(
        /closed/,
      );
      await pool.close();

      await open;
      await expect(pool.checkBlob(ownCopy(blob!))).rejects.toThrow(/closed/);
      expect(failures).toEqual([]);
    },
    POOL_TEST_TIMEOUT_MS,
  );
});
