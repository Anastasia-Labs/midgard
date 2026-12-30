/**
 * Pin every test file to its worker's database shard, whatever it imports.
 *
 * The `setupFiles` entry of the node and node-tools Vitest configs. It runs in
 * the worker before each file loads, after Vitest has set `VITEST_POOL_ID`,
 * so no file inherits the `_w0` database the main process's global setup
 * leaves in the environment. It names the shard and connects to nothing, so a
 * `MIDGARD_SKIP_DB_TESTS=1` run, which provisions no shard, needs no Postgres
 * here either.
 */
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterAll, beforeAll } from "vitest";

import { applyMidgardNodeTestEnv } from "./test-env.js";

applyMidgardNodeTestEnv();

// Blob files are durable alongside the manifest database in production.
// Test files must neither share them nor inherit an operator's store.
// Created in `beforeAll` and removed in `afterAll` so reused workers
// (`sharedForksPool`, `isolate: false`) give each test file a fresh directory.
let blobRoot: string | undefined;
beforeAll(() => {
  blobRoot = mkdtempSync(join(tmpdir(), "midgard-test-da-"));
  process.env.DA_BLOB_STORE_PATH = blobRoot;
});
afterAll(() => {
  if (blobRoot !== undefined) {
    rmSync(blobRoot, { recursive: true, force: true });
    blobRoot = undefined;
  }
});
