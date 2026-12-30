import assert from "node:assert/strict";
import { test } from "node:test";

import { readAvailableRamGb } from "../forks-pool.js";
import {
  computeSafeMaxForks,
  isolatedForksPool,
  sharedForksPool,
} from "../vitest.js";

test("computeSafeMaxForks lets an explicit positive integer envVar win", () => {
  assert.equal(
    computeSafeMaxForks({
      envVar: "MIDGARD_TEST_SUITE_FORKS",
      env: {
        MIDGARD_TEST_SUITE_FORKS: " 7 ",
        CI: "true",
        MIDGARD_TEST_MAX_FORKS: "2",
      },
      cpus: 2,
      availableRamGb: 4,
    }),
    7,
  );
  // Invalid values fall back to the computed count.
  for (const bad of ["", "  ", "0", "-3", "1.5", "abc"]) {
    assert.equal(
      computeSafeMaxForks({
        envVar: "MIDGARD_TEST_SUITE_FORKS",
        env: { MIDGARD_TEST_SUITE_FORKS: bad, CI: "true" },
        ciCap: 3,
      }),
      3,
      `invalid override ${JSON.stringify(bad)}`,
    );
  }
});

test("computeSafeMaxForks returns ciCap in CI and respects MIDGARD_TEST_MAX_FORKS", () => {
  assert.equal(
    computeSafeMaxForks({ env: { CI: "true" }, cpus: 32, availableRamGb: 64 }),
    4,
  );
  assert.equal(
    computeSafeMaxForks({
      env: { CI: "1" },
      ciCap: 2,
      cpus: 32,
      availableRamGb: 64,
    }),
    2,
  );
  assert.equal(
    computeSafeMaxForks({
      env: { CI: "true", MIDGARD_TEST_MAX_FORKS: "2" },
      ciCap: 4,
    }),
    2,
  );
});

test("computeSafeMaxForks bounds local concurrency by RAM, CPU, caps, and global cap", () => {
  // RAM-bound: floor((19.5 - 6) / 1.5) = 9 < cpu(16) and maxCap(16).
  assert.equal(
    computeSafeMaxForks({ env: {}, cpus: 32, availableRamGb: 19.5 }),
    9,
  );
  // CPU-bound: floor(8 * 0.5) = 4 < ram(36) and maxCap(16).
  assert.equal(
    computeSafeMaxForks({ env: {}, cpus: 8, availableRamGb: 60 }),
    4,
  );
  // maxCap-bound: both RAM and CPU exceed maxCap=12.
  assert.equal(
    computeSafeMaxForks({ env: {}, cpus: 64, availableRamGb: 128, maxCap: 12 }),
    12,
  );
  // Tight RAM clamps up to minForks.
  assert.equal(
    computeSafeMaxForks({ env: {}, cpus: 32, availableRamGb: 5, minForks: 2 }),
    2,
  );
  // MIDGARD_TEST_MAX_FORKS strictly caps even below minForks.
  assert.equal(
    computeSafeMaxForks({
      env: { MIDGARD_TEST_MAX_FORKS: "1" },
      cpus: 32,
      availableRamGb: 64,
      minForks: 2,
    }),
    1,
  );
});

test("readAvailableRamGb parses /proc/meminfo, honors cgroup v2 limits, and falls back cleanly", () => {
  const gib = readAvailableRamGb((path) => {
    if (path === "/proc/meminfo")
      return "MemTotal:       64626356 kB\nMemAvailable:   20971520 kB\n";
    throw new Error("ENOENT");
  });
  assert.equal(gib, 20);

  // Cgroup v2 limit of 8 GiB with 2 GiB used clamps 20 GiB host MemAvailable to 6 GiB.
  const cgroupCapped = readAvailableRamGb((path) => {
    if (path === "/proc/meminfo") return "MemAvailable:   20971520 kB\n";
    if (path === "/sys/fs/cgroup/memory.max") return String(8 * 1024 ** 3);
    if (path === "/sys/fs/cgroup/memory.current") return String(2 * 1024 ** 3);
    throw new Error("ENOENT");
  });
  assert.equal(cgroupCapped, 6);

  const fallback = readAvailableRamGb(() => {
    throw new Error("ENOENT");
  });
  assert.ok(Number.isFinite(fallback) && fallback > 0);
});

test("sharedForksPool disables isolation and omits cml-memory-reserve.js", () => {
  const pool = sharedForksPool({ maxForks: 6 });
  assert.deepEqual(pool, {
    pool: "forks",
    isolate: false,
    maxWorkers: 6,
    execArgv: ["--max-old-space-size=2048"],
  });
  assert.deepEqual(sharedForksPool({ maxForks: 4, heapMb: 1024 }).execArgv, [
    "--max-old-space-size=1024",
  ]);
});

test("isolatedForksPool keeps isolation and cml-memory-reserve.js preload", () => {
  const pool = isolatedForksPool({ maxForks: 8 });
  assert.equal(pool.pool, "forks");
  assert.equal(pool.isolate, true);
  assert.equal(pool.maxWorkers, 8);
  assert.equal(pool.execArgv[0], "--max-old-space-size=4096");
  assert.match(pool.execArgv[1], /^--import=file:.*cml-memory-reserve\.js$/u);
});
