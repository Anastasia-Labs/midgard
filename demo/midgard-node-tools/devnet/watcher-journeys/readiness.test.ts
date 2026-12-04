import { mkdir, mkdtemp, readdir, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";
import { expect, it } from "vitest";

import { readJourneyArtifact, writeJourneyArtifact } from "./artifacts.js";
import { JOURNEY_FIXTURES } from "./catalogue.js";
import { readJourneyReadiness } from "./readiness.js";
import {
  type JourneyEvidenceDeployment,
  readJourneyCanonicalTransactions,
  readJourneyNativeEvidencePath,
} from "./readiness-evidence.read-journey-canonical-transactions.js";

it("reports fixture coverage without creating deployment or runtime state", async () => {
  const directory = await mkdtemp(join(tmpdir(), "journey-readiness-"));
  try {
    const report = await readJourneyReadiness(directory);
    expect(report.counts).toEqual({
      families: 52,
      fixtureReady: 52,
      locallyVerified: JOURNEY_FIXTURES.length,
      liveComplete: 0,
    });
    expect(
      report.families.every((family) =>
        family.pending.includes("deployment_unavailable"),
      ),
    ).toBe(true);
    expect(await readdir(directory)).toEqual([]);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
});

it("resolves shared evidence before anchoring and preserves an older finalized session", async () => {
  const directory = await mkdtemp(join(tmpdir(), "journey-native-path-"));
  try {
    const provisional = join(directory, "new-session", "native-chain.ndjson");
    const finalized = join(directory, "old-session", "native-chain.ndjson");
    await writeJourneyArtifact(join(directory, "result.json"), {
      nativeEvidencePath: provisional,
    });
    expect(await readJourneyNativeEvidencePath(directory)).toBe(provisional);
    await writeJourneyArtifact(
      join(directory, "finalized-evidence-stamp.json"),
      { nativeEvidencePath: finalized },
    );
    expect(await readJourneyNativeEvidencePath(directory)).toBe(finalized);
    await writeJourneyArtifact(join(directory, "result.json"), {
      nativeEvidencePath: join(
        directory,
        "another-session",
        "native-chain.ndjson",
      ),
    });
    expect(await readJourneyNativeEvidencePath(directory)).toBe(finalized);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
});

it("refuses a directory that records no valid native evidence path", async () => {
  const directory = await mkdtemp(join(tmpdir(), "journey-native-path-"));
  try {
    await expect(readJourneyNativeEvidencePath(directory)).rejects.toThrow(
      "No native evidence path is recorded",
    );
    const capture = join(directory, "native-chain.ndjson");
    await writeJourneyArtifact(join(directory, "result.json"), {
      status: "passed",
    });
    await expect(readJourneyNativeEvidencePath(directory)).rejects.toThrow(
      "No native evidence path is recorded",
    );
    for (const nativeEvidencePath of [
      null,
      "",
      "relative/native-chain.ndjson",
      join(directory, "session") + "/../native-chain.ndjson",
      42,
    ]) {
      await writeJourneyArtifact(join(directory, "result.json"), {
        nativeEvidencePath,
      });
      await expect(readJourneyNativeEvidencePath(directory)).rejects.toThrow(
        "invalid native evidence path",
      );
    }
    await writeJourneyArtifact(join(directory, "result.json"), {
      nativeEvidencePath: capture,
    });
    await writeJourneyArtifact(
      join(directory, "finalized-evidence-stamp.json"),
      {},
    );
    await expect(readJourneyNativeEvidencePath(directory)).rejects.toThrow(
      "invalid native evidence path",
    );
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
});

const retained = process.env.MIDGARD_WATCHER_JOURNEY_RUN_DIR;

it.skipIf(retained === undefined)(
  "re-admits the actual retained native capture and its rollback history",
  async () => {
    const chain = await readJourneyCanonicalTransactions(
      await readJourneyNativeEvidencePath(
        join(retained!, "work/journeys/transition-trace"),
      ),
    );
    expect(chain.transactions.size).toBeGreaterThan(0);
    expect(chain.blocks.get(chain.tip.hash)?.blockNo).toBe(chain.tip.blockNo);
  },
);

it.skipIf(retained === undefined)(
  "refuses passing labels, foreign deployments and absent native evidence",
  async () => {
    const directory = await mkdtemp(join(tmpdir(), "journey-evidence-"));
    try {
      const deployment = await readJourneyArtifact<JourneyEvidenceDeployment>(
        join(retained!, "deploymentInfo/live-deployment.json"),
      );
      await mkdir(join(directory, "deploymentInfo"));
      await writeJourneyArtifact(
        join(directory, "deploymentInfo/live-deployment.json"),
        deployment,
      );
      const familyDirectory = join(directory, "work/journeys/zeroInput");
      await mkdir(familyDirectory, { recursive: true });
      for (const claim of [
        { status: "passed" },
        {
          status: "passed",
          category: "zeroInput",
          hubOraclePolicyId: "another-deployment",
        },
        {
          status: "passed",
          category: "zeroInput",
          hubOraclePolicyId: deploymentManifestHubOraclePolicyId(
            deployment.manifest,
          ),
        },
      ]) {
        await writeJourneyArtifact(join(familyDirectory, "result.json"), claim);
        const report = await readJourneyReadiness(directory);
        expect(report.hubOraclePolicyId).toBe(
          deploymentManifestHubOraclePolicyId(deployment.manifest),
        );
        expect(report.counts.liveComplete).toBe(0);
        expect(
          report.families.find(({ category }) => category === "zeroInput")
            ?.pending,
        ).toContain("invalid_live_evidence");
      }
    } finally {
      await rm(directory, { recursive: true, force: true });
    }
  },
);
