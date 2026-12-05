import { rm, writeFile } from "node:fs/promises";
import { join } from "node:path";

import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";
import { afterEach, describe, expect, it } from "vitest";

import { loadStateCorrectionAcceptance } from "../src/commands/e2e-finalize-summary.js";
import {
  REQUIRED_STATE_CORRECTION_GATE_LABELS,
  REQUIRED_STATE_CORRECTION_RECOVERY_DRILL_IDS,
  stateCorrectionAcceptanceEvidence,
} from "../src/commands/e2e-state-correction-acceptance.js";
import { loadStateCorrectionBundle } from "../src/commands/e2e-state-correction-bundle.js";
import {
  createLocalKupmiosStateCorrectionAuthority,
  loadLocalAuthorityDeployment,
} from "../src/commands/e2e-state-correction-local-authority.js";
import { reconcileStateCorrectionIndependentEvidence } from "../src/commands/e2e-state-correction-reconciliation.reconcile-state-correction-independent-evidence.js";
import {
  createLocalKupmiosL1CaptureClient,
  runStateCorrectionAcceptance,
} from "../src/commands/e2e-state-correction-runner.js";
import { setupFullRunFixture } from "./e2e-state-correction-runner.fixture.js";

const tempDirs: string[] = [];

afterEach(async () => {
  await Promise.all(
    tempDirs.splice(0).map((dir) => rm(dir, { recursive: true, force: true })),
  );
});

describe("e2e-state-correction-run release-readiness runner", () => {
  it("produces a complete 52-family + 22-recovery-drill bundle that satisfies all 6 state_correction_* gates under independent reconciliation and live local authority", async () => {
    const fixture = await setupFullRunFixture({ tempDirs });
    const produced = await runStateCorrectionAcceptance({
      runDirectory: fixture.runDirectory,
      deploymentManifestPath: fixture.manifestPath,
      blueprintPath: fixture.blueprintPath,
      outDir: fixture.outDir,
      journeysDir: fixture.journeysDir,
      client: fixture.captureClient,
      runtimeProbe: {
        readPendingFinalizations: async () => 0,
        readWatcherReady: async () => true,
      },
    });

    expect(produced.runId).toBe(fixture.runId);
    expect(produced.hubOraclePolicyId).toBe(fixture.hubOraclePolicyId);
    expect(produced.familyCount).toBe(
      FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.length,
    );
    expect(produced.recoveryDrillCount).toBe(
      REQUIRED_STATE_CORRECTION_RECOVERY_DRILL_IDS.length,
    );

    // Load via both bundle directory and explicit bundle.json path.
    const resolvedFromDir = await loadStateCorrectionBundle(fixture.outDir);
    const resolvedFromFile = await loadStateCorrectionBundle(
      produced.bundlePath,
    );
    expect(resolvedFromDir).toEqual(resolvedFromFile);

    // Independently parse, build live local authority, and reconcile end-to-end.
    const claim = await loadStateCorrectionAcceptance(
      resolvedFromDir.stateCorrectionEvidencePath,
    );
    const authorityDeployment = await loadLocalAuthorityDeployment(
      resolvedFromDir.stateCorrectionIndependentSourcePaths
        .deploymentManifestPath,
    );
    const authority = createLocalKupmiosStateCorrectionAuthority({
      providerFailover: undefined,
      kupoUrl: "http://127.0.0.1:1442",
      ogmiosUrl: "http://127.0.0.1:1337",
      ...authorityDeployment,
      observeDatabase: fixture.liveAuthoritySource.observeDatabase,
      source: fixture.liveAuthoritySource,
    });
    const evidence = await reconcileStateCorrectionIndependentEvidence({
      expectedRunId: fixture.runId,
      claim,
      paths: resolvedFromDir.stateCorrectionIndependentSourcePaths,
      authority,
    });

    expect(evidence.db.map((gate) => gate.label)).toEqual([
      ...REQUIRED_STATE_CORRECTION_GATE_LABELS,
    ]);
    expect(evidence.db.every((gate) => gate.status === "satisfied")).toBe(true);
    expect(evidence.transactions.length).toBeGreaterThan(200);
    expect(
      evidence.transactions.every(
        (tx) =>
          tx.status === "confirmed" &&
          tx.source.startsWith("authenticated-l1:"),
      ),
    ).toBe(true);

    // Verify tampering a single raw proof-token file is rejected fail-closed.
    const tamperedPath = join(
      fixture.outDir,
      "final/raw/kupo-proof-token-doubleSpend.json",
    );
    await writeFile(tamperedPath, "[]\n", "utf8");
    await expect(
      reconcileStateCorrectionIndependentEvidence({
        expectedRunId: fixture.runId,
        claim,
        paths: resolvedFromDir.stateCorrectionIndependentSourcePaths,
        authority,
      }),
    ).rejects.toThrow(/digest mismatch/u);
  }, 120_000);

  it("fails closed when the live state queue is not drained or a family ended in committee-refusal", async () => {
    const undrained = await setupFullRunFixture({
      tempDirs,
      leaveExtraQueuedHeader: true,
    });
    await expect(
      runStateCorrectionAcceptance({
        runDirectory: undrained.runDirectory,
        deploymentManifestPath: undrained.manifestPath,
        blueprintPath: undrained.blueprintPath,
        outDir: undrained.outDir,
        journeysDir: undrained.journeysDir,
        client: undrained.captureClient,
        runtimeProbe: {
          readPendingFinalizations: async () => 0,
          readWatcherReady: async () => true,
        },
      }),
    ).rejects.toThrow(/final live Kupo state queue is not drained/u);

    const refused = await setupFullRunFixture({
      tempDirs,
      refuseOneFamily: true,
    });
    await expect(
      runStateCorrectionAcceptance({
        runDirectory: refused.runDirectory,
        deploymentManifestPath: refused.manifestPath,
        blueprintPath: refused.blueprintPath,
        outDir: refused.outDir,
        journeysDir: refused.journeysDir,
        client: refused.captureClient,
        runtimeProbe: {
          readPendingFinalizations: async () => 0,
          readWatcherReady: async () => true,
        },
      }),
    ).rejects.toThrow(/executionPolicy=committee-refusal/u);
  }, 120_000);

  it("keeps all 6 state_correction_* gates blocked when no bundle is supplied and refuses failover/non-loopback capture endpoints", () => {
    const blocked = stateCorrectionAcceptanceEvidence({
      expectedRunId: "unrun-state-correction",
    });
    expect(blocked.db.map((gate) => gate.label)).toEqual([
      ...REQUIRED_STATE_CORRECTION_GATE_LABELS,
    ]);
    expect(
      blocked.db.every(
        (gate) =>
          gate.status === "blocked" && gate.details?.reason === "not run",
      ),
    ).toBe(true);

    expect(() =>
      createLocalKupmiosL1CaptureClient({
        providerFailover: "true",
        kupoUrl: "http://127.0.0.1:1442",
        ogmiosUrl: "http://127.0.0.1:1337",
      }),
    ).toThrow(/forbids L1 provider failover/u);
    expect(() =>
      createLocalKupmiosL1CaptureClient({
        providerFailover: undefined,
        kupoUrl: "https://remote-kupo.example.com",
        ogmiosUrl: "http://127.0.0.1:1337",
      }),
    ).toThrow(/loopback local Kupmios endpoint/u);
  });
});
