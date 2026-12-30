import { spawn } from "node:child_process";
import {
  createWriteStream,
  existsSync,
  mkdirSync,
  readFileSync,
} from "node:fs";
import { connect } from "node:net";
import { dirname, join, resolve } from "node:path";

import { withResource } from "../contrib/resources.mjs";
import {
  BENCH_RECORD_PREFIX,
  parseBenchRecords,
  verifyBenchStepRecords,
} from "./benchmarks.mjs";
import { formatDuration } from "./format.mjs";
import { createMemoryMonitor } from "./memory.mjs";
import {
  buildDevnetDownStep,
  makeStep,
  pnpmStep,
  suiteStep,
  TEST_POSTGRES_PORT,
  validateOfflinePostgresEnv,
} from "./plan.mjs";
import {
  canonicalPath,
  DEVNET_STACK_SCRIPT,
  removeRunDirWithDockerFallback,
  resolveFreshMidgardExportBin,
  syncDevnetWorktree,
} from "./worktree.mjs";

const probeTcp = (host, port, timeoutMs = 500) =>
  new Promise((done) => {
    const socket = connect({ host, port });
    const finish = (open) => {
      socket.destroy();
      done(open);
    };
    socket.setTimeout(timeoutMs, () => finish(false));
    socket.once("connect", () => finish(true));
    socket.once("error", () => finish(false));
  });

const killProcessGroup = (pid, sig) => {
  try {
    process.kill(-pid, sig);
  } catch {
    try {
      process.kill(pid, sig);
    } catch {
      // Already exited.
    }
  }
};

const signalSinglePid = (pid, sig) => {
  try {
    process.kill(pid, sig);
  } catch {
    // Already exited.
  }
};

export const buildStepEnv = (baseEnv, step) => {
  const merged = { ...baseEnv, ...(step.env ?? {}) };
  for (const key of step.unsetEnv ?? []) {
    delete merged[key];
  }
  return merged;
};

const defaultRunCommand = (
  step,
  { root, env, logPath, signal, echo, memoryMonitor, streamOut },
) =>
  new Promise((done) => {
    const startedAt = performance.now();
    mkdirSync(dirname(logPath), { recursive: true });
    const logStream = createWriteStream(logPath, { flags: "w" });
    const child = spawn(step.argv[0], step.argv.slice(1), {
      cwd: resolve(root, step.cwd ?? "."),
      env: buildStepEnv(env, step),
      detached: process.platform !== "win32",
      stdio: ["ignore", "pipe", "pipe"],
    });
    const trackKey = `${step.id}:${String(child.pid ?? startedAt)}`;
    if (child.pid !== undefined) memoryMonitor?.track(trackKey, child.pid);

    const benchLines = [];
    let stdoutRemainder = "";
    const captureBenchChunk = (text) => {
      if (!step.captureBench) return;
      const combined = stdoutRemainder + text;
      const parts = combined.split(/\r?\n/u);
      stdoutRemainder = parts.pop() ?? "";
      for (const line of parts) {
        if (line.includes(BENCH_RECORD_PREFIX)) benchLines.push(line);
      }
    };

    child.stdout?.on("data", (chunk) => {
      logStream.write(chunk);
      const text = chunk.toString("utf8");
      captureBenchChunk(text);
      if (echo) streamOut(text);
    });
    child.stderr?.on("data", (chunk) => {
      logStream.write(chunk);
      if (echo) streamOut(chunk.toString("utf8"));
    });

    let killTimer;
    const graceMs = step.killGraceMs ?? 5_000;
    const onAbort = () => {
      if (child.pid === undefined) return;
      if (step.gracefulPidSignal) {
        // Give the sharded runner ownership of its graceful Compose teardown
        // before escalating SIGKILL across the full process group.
        signalSinglePid(child.pid, "SIGTERM");
      } else {
        killProcessGroup(child.pid, "SIGTERM");
      }
      killTimer = setTimeout(
        () => killProcessGroup(child.pid, "SIGKILL"),
        graceMs,
      );
      killTimer.unref();
    };
    if (signal?.aborted) onAbort();
    signal?.addEventListener("abort", onAbort, { once: true });

    let finalized = false;
    let spawnError;
    const finalize = (code, termSignal, errorMessage) => {
      if (finalized) return;
      finalized = true;
      if (killTimer !== undefined) clearTimeout(killTimer);
      signal?.removeEventListener("abort", onAbort);
      if (step.captureBench && stdoutRemainder.includes(BENCH_RECORD_PREFIX)) {
        benchLines.push(stdoutRemainder);
      }
      const peakRssMiB = memoryMonitor ? memoryMonitor.finish(trackKey) : null;
      const message = errorMessage ?? spawnError;
      if (message) logStream.write(`\n[spawn error] ${message}\n`);
      logStream.end(() => {
        done({
          exitCode: code ?? 1,
          durationMs: Math.round(performance.now() - startedAt),
          peakRssMiB,
          ...(step.captureBench ? { benchLines } : {}),
          note:
            message ?? (termSignal ? `terminated by ${termSignal}` : undefined),
        });
      });
    };
    child.once("error", (error) => {
      spawnError = error.message;
      finalize(1, null, error.message);
    });
    child.once("close", (code, termSignal) => finalize(code, termSignal));
  });

const EPS = 1e-9;

/**
 * Admits Phase 1 work (devnet track, sequential static/native/Plutarch steps,
 * formatting, and TS package suites) against shared CPU worker slots and RAM
 * headroom so peak concurrency stays within `(resources.cpus, resources.phase1BudgetGb)`.
 */
const runPhase1 = async ({
  track1Job,
  track2Serial,
  track2Format,
  track3,
  resources,
  execStep,
  signal,
}) => {
  let freeGb = resources.phase1BudgetGb;
  let freeWorkers = resources.cpus;
  const running = new Set();

  let wakeResolve;
  let wakePromise = new Promise((done) => {
    wakeResolve = done;
  });
  const wake = () => {
    const resolvePrev = wakeResolve;
    wakePromise = new Promise((done) => {
      wakeResolve = done;
    });
    resolvePrev();
  };

  const pending = [];
  if (track1Job) pending.push(track1Job);
  const serialQueue = [...track2Serial];
  if (serialQueue.length > 0) {
    pending.push({ kind: "track2-serial", step: serialQueue.shift() });
  }
  if (track2Format) {
    pending.push({ kind: "step", step: track2Format });
  }
  for (const suite of track3) {
    pending.push({ kind: "suite", suite });
  }

  const suiteSlots = (suite) => {
    const unitGb = Math.min(suite.perForkGb, resources.phase1BudgetGb);
    return Math.min(
      suite.workers,
      freeWorkers,
      Math.floor((freeGb + EPS) / unitGb),
    );
  };

  const fits = (item) => {
    if (item.kind === "track1") {
      return item.workers <= freeWorkers && item.ramGb <= freeGb + EPS;
    }
    if (item.kind === "step" || item.kind === "track2-serial") {
      const workers = item.step.workers ?? 1;
      const ramGb = item.step.ramGb ?? 0;
      return workers <= freeWorkers && ramGb <= freeGb + EPS;
    }
    const avail = suiteSlots(item.suite);
    if (avail >= Math.min(item.suite.workers, 4)) return true;
    return running.size === 0 && avail >= 1;
  };

  while (running.size > 0 || (pending.length > 0 && !signal?.aborted)) {
    const index = signal?.aborted ? -1 : pending.findIndex(fits);
    if (index === -1) {
      if (running.size === 0) break;
      await wakePromise;
      continue;
    }
    const [item] = pending.splice(index, 1);
    if (item.kind === "track1") {
      let heldWorkers = item.workers;
      const heldGb = item.ramGb;
      freeWorkers -= heldWorkers;
      freeGb -= heldGb;
      const releaseBuildOverhead = (runtimeWorkers) => {
        const target = Math.max(0, Math.min(heldWorkers, runtimeWorkers));
        const delta = heldWorkers - target;
        if (delta > 0) {
          heldWorkers = target;
          freeWorkers += delta;
          wake();
        }
      };
      const completion = item.run(releaseBuildOverhead).finally(() => {
        freeWorkers += heldWorkers;
        freeGb += heldGb;
        running.delete(completion);
        wake();
      });
      running.add(completion);
      continue;
    }
    if (item.kind === "step" || item.kind === "track2-serial") {
      const workers = item.step.workers ?? 1;
      const ramGb = item.step.ramGb ?? 0;
      freeWorkers -= workers;
      freeGb -= ramGb;
      const completion = execStep(item.step).finally(() => {
        freeWorkers += workers;
        freeGb += ramGb;
        running.delete(completion);
        if (
          item.kind === "track2-serial" &&
          serialQueue.length > 0 &&
          !signal?.aborted
        ) {
          // Place the next serial Track 2 step ahead of remaining TS suites.
          pending.unshift({ kind: "track2-serial", step: serialQueue.shift() });
        }
        wake();
      });
      running.add(completion);
      continue;
    }
    const n = suiteSlots(item.suite);
    const job = suiteStep(
      item.suite.pkg,
      n,
      item.suite.perForkGb,
      resources.phase1BudgetGb,
    );
    freeWorkers -= job.workers;
    freeGb -= job.ramGb;
    const completion = execStep(job).finally(() => {
      freeWorkers += job.workers;
      freeGb += job.ramGb;
      running.delete(completion);
      wake();
    });
    running.add(completion);
  }
};

const createSanitizedBaseEnv = (env) => {
  const baseEnv = {
    ...env,
    POSTGRES_HOST: env.POSTGRES_HOST ?? "127.0.0.1",
    POSTGRES_PORT: TEST_POSTGRES_PORT,
    POSTGRES_USER: env.POSTGRES_USER ?? "postgres",
    POSTGRES_PASSWORD: env.POSTGRES_PASSWORD ?? "postgres",
    POSTGRES_DB: env.POSTGRES_DB ?? "postgres",
    NETWORK: env.NETWORK ?? "Preprod",
    MIDGARD_TEST_TIER: "all",
  };
  delete baseEnv.MIDGARD_SKIP_DB_TESTS;
  delete baseEnv.MIDGARD_REAL_BLUEPRINT_PATH;
  delete baseEnv.VITEST_MAX_WORKERS;
  delete baseEnv.MIDGARD_TEST_DATABASE_PREFIX;
  delete baseEnv.SUBMIT_CHECK_BENCH_SHAPE;
  delete baseEnv.SUBMIT_CHECK_BENCH_VARIANT;
  for (const key of Object.keys(baseEnv)) {
    if (/^MIDGARD_[A-Z0-9_]+_FORKS$/u.test(key)) {
      delete baseEnv[key];
    }
  }
  return baseEnv;
};

export const runVerifyPr = async (
  plan,
  {
    root,
    env = process.env,
    say = (text) => process.stdout.write(text),
    runCommand = defaultRunCommand,
    checkPostgres = (host, port) => probeTcp(host, port),
    ensureBlueprintFn,
    checkNativeFn,
    syncDevnetWorktreeFn = syncDevnetWorktree,
    resolveMidgardExportBinFn = resolveFreshMidgardExportBin,
    withWorktreeLeaseFn = withResource,
    hasWorktreeNodeModules = (wt) => existsSync(join(wt, "demo/node_modules")),
    hasWorktreeDevnetDist = (wt) => existsSync(join(wt, DEVNET_STACK_SCRIPT)),
    hasRunEnv = (dir) => existsSync(join(dir, "run.env")),
    cleanupDir = (dir) => removeRunDirWithDockerFallback(dir),
    logDir = resolve(
      root,
      "artifacts",
      `verify-pr-logs-${String(process.pid)}`,
    ),
    echoBench = false,
    signal,
  } = {},
) => {
  const startedAt = performance.now();
  const memoryMonitor = createMemoryMonitor();
  const results = [];
  const benchmarks = [];

  const record = (entry) => {
    results.push(entry);
    const rss =
      typeof entry.peakRssMiB === "number" && entry.peakRssMiB > 0
        ? `, peak ${entry.peakRssMiB.toFixed(0)} MiB`
        : "";
    const note = entry.note ? ` — ${entry.note}` : "";
    say(
      `[${entry.track}] ${entry.status.toUpperCase()} ${entry.id} (${formatDuration(entry.durationMs)}${rss})${note}\n`,
    );
    return entry;
  };

  if (!plan.benchOnly) {
    const portError = validateOfflinePostgresEnv(env);
    if (portError !== null) {
      record({
        phase: "phase0",
        track: "prep",
        id: "prep:postgres-env",
        status: "failed",
        durationMs: 0,
        peakRssMiB: null,
        note: portError,
      });
      return {
        results,
        benchmarks,
        totalDurationMs: Math.round(performance.now() - startedAt),
        memory: memoryMonitor.stop(),
        exitCode: 1,
      };
    }
  }

  const baseEnv = createSanitizedBaseEnv(env);

  // `stepSignal: null` explicitly opts out of abort cancellation (required for
  // guaranteed teardown like `devnet:down` after SIGINT/SIGTERM).
  const execStep = async (
    step,
    { echo = false, stepSignal = signal, stepEnv = baseEnv } = {},
  ) => {
    if (step.optionalSkipReason) {
      return record({
        phase: step.phase,
        track: step.track,
        id: step.id,
        status: "skipped",
        durationMs: 0,
        peakRssMiB: null,
        note: step.optionalSkipReason,
      });
    }
    const allocation = step.workers
      ? ` (${step.workers} workers, ${step.ramGb} GiB)`
      : "";
    say(`[${step.track}] START ${step.id}${allocation}\n`);
    const safeName = step.id.replace(/[^a-zA-Z0-9._-]+/gu, "_");
    const logPath = join(logDir, `${safeName}.log`);
    const effectiveEnv = buildStepEnv(stepEnv, step);
    const outcome = await runCommand(step, {
      root,
      env: effectiveEnv,
      logPath,
      signal: stepSignal === null ? undefined : stepSignal,
      echo,
      memoryMonitor,
      streamOut: say,
    });

    let status = outcome.exitCode === 0 ? "passed" : "failed";
    let note = outcome.note;
    if (step.captureBench) {
      const benchInput =
        outcome.benchLines ??
        outcome.stdout ??
        (existsSync(logPath) ? readFileSync(logPath, "utf8") : "");
      const parsed = parseBenchRecords(benchInput, {
        stepId: step.id,
        treePeakRssMiB: outcome.peakRssMiB,
      });
      benchmarks.push(...parsed.records);
      const verdict = verifyBenchStepRecords(step, {
        records: parsed.records,
        errors: parsed.errors,
        exitCode: outcome.exitCode,
      });
      if (!verdict.ok) {
        status = "failed";
        note = note ? `${note}; ${verdict.reason}` : verdict.reason;
      }
    }

    return record({
      phase: step.phase,
      track: step.track,
      id: step.id,
      status,
      durationMs: outcome.durationMs,
      peakRssMiB: outcome.peakRssMiB ?? null,
      exitCode: outcome.exitCode,
      logPath,
      ...(note ? { note } : {}),
    });
  };

  let devnetStarted = false;
  let teardownPromise = null;
  let worktreeReady = !plan.devnetEnabled;
  let devnetJourneyFailed = false;
  let teardownOk = true;
  let worktreeEnv = baseEnv;

  const teardownDevnet = async () => {
    if (!devnetStarted || !plan.devnetRunDir) return;
    if (teardownPromise !== null) return teardownPromise;
    teardownPromise = (async () => {
      const downStep = buildDevnetDownStep(
        plan.devnetRunDir,
        plan.devnetWorktreeDir,
        { includeL1: hasRunEnv(plan.devnetRunDir) },
      );
      // Pass `null` (not `undefined`) so default-param substitution never
      // re-attaches an already-aborted signal to teardown.
      const outcome = await execStep(downStep, {
        stepSignal: null,
        stepEnv: worktreeEnv,
      });
      teardownOk = outcome.status === "passed";
      if (!devnetJourneyFailed && teardownOk) {
        try {
          cleanupDir(plan.devnetRunDir);
        } catch {
          // Best-effort cleanup of passed ephemeral run dir.
        }
      }
    })();
    return teardownPromise;
  };

  let prepFailed = false;
  let memory;
  try {
    // Phase 0: sequential warm preparation.
    for (const step of plan.phases.phase0) {
      if (signal?.aborted) break;
      if (step.kind === "postgres") {
        const host = baseEnv.POSTGRES_HOST;
        const port = Number(baseEnv.POSTGRES_PORT);
        if (await checkPostgres(host, port)) {
          record({
            phase: step.phase,
            track: step.track,
            id: step.id,
            status: "skipped",
            durationMs: 0,
            peakRssMiB: null,
            note: `reusing Postgres on ${host}:${String(port)}`,
          });
          continue;
        }
        const pgStep = {
          ...step,
          env: {
            ...(step.env ?? {}),
            PGHOST: host,
            PGPORT: TEST_POSTGRES_PORT,
            PGUSER: baseEnv.POSTGRES_USER,
            PGPASSWORD: baseEnv.POSTGRES_PASSWORD,
            PGDATABASE: baseEnv.POSTGRES_DB,
          },
        };
        const res = await execStep(pgStep);
        if (res.status === "failed") {
          prepFailed = true;
          break;
        }
        continue;
      } else if (step.kind === "blueprint") {
        const t0 = performance.now();
        try {
          const ensure =
            ensureBlueprintFn ??
            (await import("../contrib/blueprint.mjs")).requireBlueprint;
          const verdict = await ensure(root, { env: baseEnv, signal });
          record({
            phase: step.phase,
            track: step.track,
            id: step.id,
            status: verdict.action === "none" ? "skipped" : "passed",
            durationMs: Math.round(performance.now() - t0),
            peakRssMiB: null,
            note:
              verdict.action === "none"
                ? "fresh"
                : `${verdict.action}${verdict.from ? ` from ${verdict.from}` : ""}`,
          });
        } catch (error) {
          record({
            phase: step.phase,
            track: step.track,
            id: step.id,
            status: "failed",
            durationMs: Math.round(performance.now() - t0),
            peakRssMiB: null,
            note: error instanceof Error ? error.message : String(error),
          });
          prepFailed = true;
          break;
        }
        continue;
      } else if (step.kind === "native") {
        const check =
          checkNativeFn ?? (await import("../contrib/native.mjs")).checkNative;
        if (check(root, step.packageName).status === "fresh") {
          record({
            phase: step.phase,
            track: step.track,
            id: step.id,
            status: "skipped",
            durationMs: 0,
            peakRssMiB: null,
            note: "fresh",
          });
          continue;
        }
      }
      const res = await execStep(step);
      if (res.status === "failed") {
        prepFailed = true;
        break;
      }
    }

    if (!prepFailed) {
      const executeMainPhases = async (leasedEnv) => {
        worktreeEnv = leasedEnv;
        const { track1, track2, track3 } = plan.phases.phase1;
        const runTrack1 = async (releaseBuildOverhead) => {
          if (track1.length === 0) return;
          try {
            for (let step of track1) {
              if (signal?.aborted) break;
              if (step.kind === "devnet-worktree-sync") {
                const t0 = performance.now();
                try {
                  const syncInfo = await syncDevnetWorktreeFn({
                    root,
                    worktreeDir: plan.devnetWorktreeDir,
                    env: worktreeEnv,
                  });
                  record({
                    phase: step.phase,
                    track: step.track,
                    id: step.id,
                    status: "passed",
                    durationMs: Math.round(performance.now() - t0),
                    peakRssMiB: null,
                    note: `${syncInfo.created ? "created" : "synced"} ${plan.devnetWorktreeDir} (${String(syncInfo.copiedCount)} updated)`,
                  });
                } catch (error) {
                  record({
                    phase: step.phase,
                    track: step.track,
                    id: step.id,
                    status: "failed",
                    durationMs: Math.round(performance.now() - t0),
                    peakRssMiB: null,
                    note:
                      error instanceof Error ? error.message : String(error),
                  });
                  worktreeReady = false;
                  break;
                }
                if (!hasWorktreeNodeModules(plan.devnetWorktreeDir)) {
                  const inst = await execStep(
                    makeStep(
                      "devnet:bootstrap-install",
                      "phase1",
                      "track1:devnet",
                      pnpmStep([
                        "--dir",
                        "demo",
                        "install",
                        "--frozen-lockfile",
                      ]),
                      { cwd: plan.devnetWorktreeDir },
                    ),
                    { stepEnv: worktreeEnv },
                  );
                  if (inst.status === "failed") {
                    worktreeReady = false;
                    break;
                  }
                }
                if (!hasWorktreeDevnetDist(plan.devnetWorktreeDir)) {
                  const built = await execStep(
                    makeStep(
                      "devnet:bootstrap-build",
                      "phase1",
                      "track1:devnet",
                      pnpmStep([
                        "--dir",
                        "demo",
                        "--filter",
                        "midgard-node-tools",
                        "run",
                        "build",
                      ]),
                      { cwd: plan.devnetWorktreeDir },
                    ),
                    { stepEnv: worktreeEnv },
                  );
                  if (built.status === "failed") {
                    worktreeReady = false;
                    break;
                  }
                }
                worktreeReady = true;
                continue;
              }
              if (step.id === "devnet:up") {
                devnetStarted = true;
                const exportBin = resolveMidgardExportBinFn(root, worktreeEnv);
                if (exportBin) {
                  step = {
                    ...step,
                    env: { ...(step.env ?? {}), MIDGARD_EXPORT_BIN: exportBin },
                  };
                }
              }
              const res = await execStep(step, { stepEnv: worktreeEnv });
              if (step.id === "devnet:up") {
                releaseBuildOverhead(plan.resources.devnetRuntimeWorkers);
              }
              if (res.status === "failed") {
                devnetJourneyFailed = true;
                break;
              }
            }
          } finally {
            await teardownDevnet();
          }
        };

        const track2Format =
          track2.find((step) => step.track === "track2:format") ?? null;
        const track2Serial = track2.filter(
          (step) => step.track !== "track2:format",
        );
        const track1Job =
          track1.length > 0
            ? {
                kind: "track1",
                workers: plan.resources.devnetBuildWorkers,
                ramGb: plan.resources.devnetReserveGb,
                run: runTrack1,
              }
            : null;

        await runPhase1({
          track1Job,
          track2Serial,
          track2Format,
          track3,
          resources: plan.resources,
          execStep,
          signal,
        });

        // Phase 2: strictly uncontended fast benchmarks.
        // Gated on devnet teardown success so surviving devnet services never
        // contend with benchmark measurements, while still running after an
        // ordinary journey failure when teardown succeeded.
        for (const step of plan.phases.phase2) {
          if (signal?.aborted) break;
          if (!teardownOk) {
            record({
              phase: step.phase,
              track: step.track,
              id: step.id,
              status: "skipped",
              durationMs: 0,
              peakRssMiB: null,
              note: "skipped: devnet teardown failed",
            });
            continue;
          }
          await execStep(step, { echo: echoBench });
        }

        // Phase 3: release-only sharded 52-family live fault campaign.
        // Gated on BOTH worktree preparation AND devnet teardown success so
        // release verification never runs stale code or collides with a stuck stack.
        for (const step of plan.phases.phase3) {
          if (signal?.aborted) break;
          if (!worktreeReady || !teardownOk) {
            const reason = !worktreeReady
              ? "skipped: devnet worktree preparation failed"
              : "skipped: devnet teardown failed";
            record({
              phase: step.phase,
              track: step.track,
              id: step.id,
              status: "skipped",
              durationMs: 0,
              peakRssMiB: null,
              note: reason,
            });
            continue;
          }
          await execStep(step, { stepEnv: worktreeEnv });
        }
      };

      if (plan.devnetEnabled && plan.devnetWorktreeDir) {
        const resourceId = `verify-pr-worktree:${canonicalPath(plan.devnetWorktreeDir)}`;
        await withWorktreeLeaseFn(resourceId, executeMainPhases, {
          signal,
          env: baseEnv,
        });
      } else {
        await executeMainPhases(baseEnv);
      }
    }
  } finally {
    await teardownDevnet();
    memory = memoryMonitor.stop();
  }

  const failed = results.some((r) => r.status === "failed");
  return {
    results,
    benchmarks,
    totalDurationMs: Math.round(performance.now() - startedAt),
    memory,
    exitCode: failed ? 1 : 0,
  };
};
