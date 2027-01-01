import { readFileSync } from "node:fs";
import { availableParallelism, freemem } from "node:os";

/**
 * Worker pool sizing and configuration shared by package `vitest.config.ts`
 * files. Plain JavaScript for the same reason as `vitest.js`: Vite loads
 * configs before any workspace build or TypeScript step runs.
 */

const BYTES_PER_GIB = 1024 ** 3;

const parsePositiveInteger = (raw) => {
  if (raw === undefined) return undefined;
  const trimmed = raw.trim();
  if (trimmed === "") return undefined;
  const parsed = Number(trimmed);
  return Number.isInteger(parsed) && parsed >= 1 ? parsed : undefined;
};

const readCgroupAvailableBytes = (readText) => {
  // Cgroup v2 (`memory.max` / `memory.current`) and v1 (`memory.limit_in_bytes`
  // / `memory.usage_in_bytes`). Unbounded cgroups report "max" or huge values
  // near 2^63, which exceed host RAM and are naturally ignored by Math.min.
  const pairs = [
    ["/sys/fs/cgroup/memory.max", "/sys/fs/cgroup/memory.current"],
    [
      "/sys/fs/cgroup/memory/memory.limit_in_bytes",
      "/sys/fs/cgroup/memory/memory.usage_in_bytes",
    ],
  ];
  for (const [limitPath, usagePath] of pairs) {
    try {
      const rawLimit = readText(limitPath).trim();
      if (rawLimit === "max" || rawLimit === "") continue;
      const limit = Number(rawLimit);
      const usage = Number(readText(usagePath).trim());
      if (Number.isFinite(limit) && limit > 0 && Number.isFinite(usage)) {
        return Math.max(0, limit - usage);
      }
    } catch {
      // File absent on non-Linux or mismatched cgroup version.
    }
  }
  return undefined;
};

/**
 * Available memory in GiB: minimum of host available memory (`/proc/meminfo`
 * `MemAvailable`, falling back to `os.freemem()`) and any active Linux cgroup
 * memory headroom (`limit - current`).
 */
export const readAvailableRamGb = (
  readFile = (path) => readFileSync(path, "utf8"),
) => {
  let hostBytes;
  try {
    const match = /^MemAvailable:\s+(\d+)\s+kB$/mu.exec(
      readFile("/proc/meminfo"),
    );
    if (match !== null) hostBytes = Number(match[1]) * 1024;
  } catch {
    // Non-Linux hosts or restricted /proc fall back to os.freemem().
  }
  hostBytes ??= freemem();
  const cgroupBytes = readCgroupAvailableBytes(readFile);
  const effectiveBytes =
    cgroupBytes === undefined ? hostBytes : Math.min(hostBytes, cgroupBytes);
  return effectiveBytes / BYTES_PER_GIB;
};

/**
 * Compute a RAM- and CPU-bounded Vitest fork count for a suite.
 *
 * Precedence:
 * 1. Explicit `env[envVar]` (positive integer) wins unconditionally.
 * 2. In CI (`CI=true` or `CI=1`), uses `ciCap` (preserving 2-vCPU CI safety).
 * 3. Locally, bounds forks by `floor(max(0, availGb - reserveRamGb) / perForkRssGb)`,
 *    `floor(cpus * cpuFraction)`, and `maxCap`, clamped to `[minForks, maxCap]`.
 * 4. Optional `MIDGARD_TEST_MAX_FORKS` (positive integer) strictly caps the
 *    computed CI/local count so orchestrators running overlapping suites or a
 *    devnet never oversubscribe RAM.
 */
export const computeSafeMaxForks = ({
  envVar,
  perForkRssGb = 1.5,
  maxCap = 16,
  ciCap = 4,
  minForks = 2,
  reserveRamGb = 6,
  cpuFraction = 0.5,
  env = process.env,
  cpus,
  availableRamGb,
} = {}) => {
  const explicit =
    envVar === undefined ? undefined : parsePositiveInteger(env[envVar]);
  if (explicit !== undefined) return explicit;

  const isCi = env.CI === "true" || env.CI === "1";
  let forks;
  if (isCi) {
    forks = ciCap;
  } else {
    const availGb = availableRamGb ?? readAvailableRamGb();
    const hostCpus = cpus ?? availableParallelism();
    const byRam = Math.floor(
      Math.max(0, availGb - reserveRamGb) / perForkRssGb,
    );
    const byCpu = Math.floor(hostCpus * cpuFraction);
    forks = Math.min(maxCap, Math.max(minForks, Math.min(byCpu, byRam)));
  }

  const globalCap = parsePositiveInteger(env.MIDGARD_TEST_MAX_FORKS);
  return globalCap === undefined ? forks : Math.min(forks, globalCap);
};

/**
 * The worker flag that preloads `cml-memory-reserve.js`, which grows
 * cardano-multiplatform-lib's wasm memory once at start-up instead of a
 * page-run at a time. `isolatedForksPool` passes it to every worker; the
 * preload's note has the mechanism.
 */
const cmlMemoryReserveExecArgv = `--import=${
  new URL("./cml-memory-reserve.js", import.meta.url).href
}`;

/**
 * One fresh process per test FILE, for suites that load WASM evaluators
 * (`@lucid-evolution/uplc`, `cardano-multiplatform-lib`) or hold file-scoped
 * native/database state.
 *
 * Wasm linear memory is allocated outside the V8 heap and never shrinks:
 * whatever a file's heaviest journey needed stays resident for the life of the
 * worker. A fresh process per file hands that memory back when the file ends,
 * so one file's peak never becomes the next file's floor.
 *
 * Every worker also preloads `cml-memory-reserve.js`. Re-verified on Node 24
 * (`v24.13.1`, V8 13.6): without the reservation, CML's incremental grows
 * still trigger hundreds of major Mark-Compact GCs per file (236 vs 7 on
 * `input-existence-lifecycle.test.ts`, +43% wall time; 349 vs 7 on
 * `transition-trace-installed-lifecycle.test.ts`, +72% test time). If a run
 * dies on memory, lower `maxForks`: each fork carries its own wasm arenas.
 */
export const isolatedForksPool = ({ maxForks, heapMb = 4096 }) => ({
  pool: "forks",
  isolate: true,
  maxWorkers: maxForks,
  execArgv: [
    `--max-old-space-size=${String(heapMb)}`,
    cmlMemoryReserveExecArgv,
  ],
});

/**
 * Reused fork workers (`isolate: false`) with a smaller V8 heap and without
 * `cml-memory-reserve.js`, for pure or non-WASM suites whose files share no
 * mutable module-level state.
 */
export const sharedForksPool = ({ maxForks, heapMb = 2048 }) => ({
  pool: "forks",
  isolate: false,
  maxWorkers: maxForks,
  execArgv: [`--max-old-space-size=${String(heapMb)}`],
});
