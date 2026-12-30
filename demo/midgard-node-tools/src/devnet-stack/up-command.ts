import { existsSync } from "node:fs";

import { ensureChainGenerated, startL1 } from "./chain.js";
import { composeDeps, finishOwedRestore } from "./chaos-restore.js";
import { STABLE_WINDOW_MS, waitStablyReady } from "./chaos-stable.js";
import {
  activeWalletRoles,
  loadDevnetDaBackend,
  preflightUpDaBackend,
  prepareDaAndWatcherForUp,
} from "./da-backend.js";
import { loadCommitteeConfigModule } from "./da-config-loader.js";
import {
  type DeployContext,
  ensureArtifacts,
  ensureDeployed,
  ensureRegistered,
} from "./deploy.js";
import {
  holdRunForResume,
  type LoadedCode,
  runLockPaths,
  type UpOptions,
} from "./fresh-controller.js";
import { ensureFunded } from "./funding.js";
import {
  furtherNodeFundingOutputs,
  loadFurtherNodes,
} from "./further-nodes.js";
import { committeeSize, loadIdentities, walletInfos } from "./identities.js";
import { Journal } from "./journal.js";
import type { Layout, RunEnv } from "./layout.js";
import { lockOwner } from "./lock.js";
import { provisionReserveFloat } from "./reserve-float-chain.js";
import { preflightServiceConfigs, serviceSpecs } from "./services.js";
import {
  backBondPoolOnce,
  devnetBondPool,
  ensureSupervisor,
  runningSupervisor,
  startSupervisor,
  stopSupervisor,
  SUPERVISOR_STOP_MS,
  supervisorRuns,
} from "./stack.js";
import {
  captureWarmSnapshot,
  computeWarmCacheKey,
  shouldCaptureWarmSnapshot,
  tryRestoreWarmSnapshot,
} from "./warm-cache.js";
import { loadWatcherModule } from "./watcher-loader.js";

/** `up` after the build: only ever run by a controller that did not build. */
export const resumeUp = async (
  layout: Layout,
  options: UpOptions,
  code: LoadedCode,
) => {
  const cacheKey =
    options.warmCache === true
      ? computeWarmCacheKey({
          layout,
          furtherNodes: options.furtherNodes ?? 0,
          committeeSize: options.committeeSize ?? 2,
          daBackend: preflightUpDaBackend(
            layout,
            options.daBackend,
            options.committeeSize,
          ),
        })
      : undefined;
  const isFreshRun = !existsSync(layout.runEnv) && !existsSync(layout.runDir);
  let warmRestored = false;
  let run: RunEnv;
  if (cacheKey !== undefined && isFreshRun) {
    const restored = tryRestoreWarmSnapshot(layout, cacheKey);
    if (restored !== undefined) {
      run = restored;
      warmRestored = true;
    } else {
      run = await ensureChainGenerated(layout);
    }
  } else {
    run = await ensureChainGenerated(layout);
  }
  holdRunForResume(layout, code);
  const daBackend = loadDevnetDaBackend(layout, options.daBackend);
  const journal = new Journal(layout.journal);
  const identities = loadIdentities(layout, options.committeeSize);
  const roles = activeWalletRoles(daBackend.scheme, committeeSize(identities));
  const further = loadFurtherNodes(layout, {
    count: options.furtherNodes,
    roles,
    runFunded: journal.get("funding") !== undefined,
  });
  const context: DeployContext = {
    layout,
    run,
    identities,
    artifacts: ensureArtifacts(layout),
    daBackend,
  };
  const watcher = await loadWatcherModule(layout);
  await preflightServiceConfigs(context, {
    watcher,
    committee:
      daBackend.scheme === "celestia-v1"
        ? undefined
        : await loadCommitteeConfigModule(layout),
  });
  if (lockOwner(runLockPaths(layout).drill) === undefined) {
    const owed = await finishOwedRestore(
      composeDeps(layout, run),
      layout.drillsLog,
    );
    if (owed !== undefined)
      console.log(
        `l1: ${owed.undo} ${owed.service}, owed by the interrupted drill ${owed.drill}`,
      );
  }
  console.log(`l1: starting ${run.composeProject}`);
  await startL1(layout, run);
  console.log("l1: ready");
  const funding = await ensureFunded(
    layout,
    run,
    journal,
    walletInfos(identities),
    furtherNodeFundingOutputs(further),
    roles,
  );
  console.log(`funding: confirmed ${funding.txId}`);
  const oneShot = await ensureDeployed(context);
  console.log(
    `deploy: complete (hub oracle ${oneShot.txHash}#${oneShot.outputIndex})`,
  );
  await provisionReserveFloat(layout, run, journal);
  if (shouldCaptureWarmSnapshot({ cacheKey, isFreshRun, warmRestored })) {
    if (daBackend.scheme === "committee-v1") {
      await backBondPoolOnce(devnetBondPool(context, oneShot), journal);
    }
    await captureWarmSnapshot(layout, run, cacheKey!);
  }
  await prepareDaAndWatcherForUp(
    context,
    oneShot,
    journal,
    code.stamp,
    watcher,
  );
  const specs = serviceSpecs(context, oneShot);
  const supervisor = await ensureSupervisor({
    running: () => runningSupervisor(layout),
    runs: () => supervisorRuns(layout, specs, code.stamp),
    stop: () => stopSupervisor(layout, SUPERVISOR_STOP_MS),
    start: async () => startSupervisor(layout),
  });
  const stableWindowMs = options.stableWindowMs ?? STABLE_WINDOW_MS;
  await waitStablyReady(context, oneShot, options.readyTimeoutMs, {
    supervisorPid: supervisor,
    windowMs: stableWindowMs,
  });
  const names = specs.map((spec) => spec.name);
  console.log(
    `services: ready, stable for ${stableWindowMs / 1000} s (${names.join(", ")})`,
  );
  await ensureRegistered(context, oneShot);
};
