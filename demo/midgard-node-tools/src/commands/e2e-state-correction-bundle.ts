import { stat } from "node:fs/promises";
import { dirname, isAbsolute, join, relative, resolve } from "node:path";

import { writeDurableJson } from "../full-stack/journal.js";
import {
  canonicalString,
  exactKeys,
  exactString,
  lowerHex,
  record,
} from "./e2e-state-correction-reconciliation.final-snapshot.js";
import type { StateCorrectionIndependentSourcePaths } from "./e2e-state-correction-reconciliation.js";
import {
  readJson,
  stringArray,
} from "./e2e-state-correction-reconciliation.parse-kupo-matches.js";

export const E2E_STATE_CORRECTION_BUNDLE_SCHEMA_VERSION =
  "midgard-e2e-state-correction-bundle-v1" as const;

export const STATE_CORRECTION_BUNDLE_FILE = "bundle.json";

export type StateCorrectionBundleManifest = {
  readonly schemaVersion: typeof E2E_STATE_CORRECTION_BUNDLE_SCHEMA_VERSION;
  readonly runId: string;
  readonly hubOraclePolicyId: string;
  readonly evidencePath: string;
  readonly deploymentManifestPath: string;
  readonly blueprintPath: string;
  readonly cataloguePath: string;
  readonly parametersPath: string;
  readonly l1ObservationPaths: readonly string[];
  readonly recoveryObservationPaths: readonly string[];
  readonly finalSnapshotPath: string;
};

export type ResolvedStateCorrectionBundle = {
  readonly bundlePath: string;
  readonly runId: string;
  readonly hubOraclePolicyId: string;
  readonly stateCorrectionEvidencePath: string;
  readonly stateCorrectionIndependentSourcePaths: StateCorrectionIndependentSourcePaths;
};

const BUNDLE_KEYS = [
  "schemaVersion",
  "runId",
  "hubOraclePolicyId",
  "evidencePath",
  "deploymentManifestPath",
  "blueprintPath",
  "cataloguePath",
  "parametersPath",
  "l1ObservationPaths",
  "recoveryObservationPaths",
  "finalSnapshotPath",
] as const;

const resolveFromBundle = (bundleDir: string, entryPath: string): string =>
  isAbsolute(entryPath) ? entryPath : resolve(bundleDir, entryPath);

export const parseStateCorrectionBundleManifest = (
  value: unknown,
): StateCorrectionBundleManifest => {
  const field = "state-correction bundle manifest";
  const candidate = record(value, field);
  exactKeys(candidate, BUNDLE_KEYS, field);
  const l1ObservationPaths = stringArray(
    candidate.l1ObservationPaths,
    `${field}.l1ObservationPaths`,
  );
  const recoveryObservationPaths = stringArray(
    candidate.recoveryObservationPaths,
    `${field}.recoveryObservationPaths`,
  );
  if (l1ObservationPaths.length === 0) {
    throw new Error(`${field}.l1ObservationPaths must not be empty`);
  }
  if (recoveryObservationPaths.length === 0) {
    throw new Error(`${field}.recoveryObservationPaths must not be empty`);
  }
  return {
    schemaVersion: exactString(
      candidate.schemaVersion,
      E2E_STATE_CORRECTION_BUNDLE_SCHEMA_VERSION,
      `${field}.schemaVersion`,
    ),
    runId: canonicalString(candidate.runId, `${field}.runId`),
    hubOraclePolicyId: lowerHex(
      candidate.hubOraclePolicyId,
      28,
      `${field}.hubOraclePolicyId`,
    ),
    evidencePath: canonicalString(
      candidate.evidencePath,
      `${field}.evidencePath`,
    ),
    deploymentManifestPath: canonicalString(
      candidate.deploymentManifestPath,
      `${field}.deploymentManifestPath`,
    ),
    blueprintPath: canonicalString(
      candidate.blueprintPath,
      `${field}.blueprintPath`,
    ),
    cataloguePath: canonicalString(
      candidate.cataloguePath,
      `${field}.cataloguePath`,
    ),
    parametersPath: canonicalString(
      candidate.parametersPath,
      `${field}.parametersPath`,
    ),
    l1ObservationPaths,
    recoveryObservationPaths,
    finalSnapshotPath: canonicalString(
      candidate.finalSnapshotPath,
      `${field}.finalSnapshotPath`,
    ),
  };
};

/**
 * Resolves a state-correction bundle directory or `bundle.json` path into the
 * exact evidence and independent source paths `e2e-finalize-summary` verifies.
 * The manifest is only a path index; every referenced artifact is still
 * independently parsed, digest-checked, and re-observed against live Kupmios.
 */
export const loadStateCorrectionBundle = async (
  bundlePathOrDir: string,
): Promise<ResolvedStateCorrectionBundle> => {
  const resolvedInput = resolve(bundlePathOrDir);
  const info = await stat(resolvedInput);
  const bundlePath = info.isDirectory()
    ? join(resolvedInput, STATE_CORRECTION_BUNDLE_FILE)
    : resolvedInput;
  const bundleDir = dirname(bundlePath);
  const manifest = parseStateCorrectionBundleManifest(
    await readJson(bundlePath),
  );
  return {
    bundlePath,
    runId: manifest.runId,
    hubOraclePolicyId: manifest.hubOraclePolicyId,
    stateCorrectionEvidencePath: resolveFromBundle(
      bundleDir,
      manifest.evidencePath,
    ),
    stateCorrectionIndependentSourcePaths: {
      deploymentManifestPath: resolveFromBundle(
        bundleDir,
        manifest.deploymentManifestPath,
      ),
      blueprintPath: resolveFromBundle(bundleDir, manifest.blueprintPath),
      cataloguePath: resolveFromBundle(bundleDir, manifest.cataloguePath),
      parametersPath: resolveFromBundle(bundleDir, manifest.parametersPath),
      l1ObservationPaths: manifest.l1ObservationPaths.map((entry) =>
        resolveFromBundle(bundleDir, entry),
      ),
      recoveryObservationPaths: manifest.recoveryObservationPaths.map((entry) =>
        resolveFromBundle(bundleDir, entry),
      ),
      finalSnapshotPath: resolveFromBundle(
        bundleDir,
        manifest.finalSnapshotPath,
      ),
    },
  };
};

export const writeStateCorrectionBundle = async (input: {
  readonly bundleDir: string;
  readonly runId: string;
  readonly hubOraclePolicyId: string;
  readonly evidencePath: string;
  readonly independentSourcePaths: StateCorrectionIndependentSourcePaths;
}): Promise<string> => {
  const bundleDir = resolve(input.bundleDir);
  const rel = (target: string): string => relative(bundleDir, resolve(target));
  const manifest: StateCorrectionBundleManifest = {
    schemaVersion: E2E_STATE_CORRECTION_BUNDLE_SCHEMA_VERSION,
    runId: input.runId,
    hubOraclePolicyId: input.hubOraclePolicyId,
    evidencePath: rel(input.evidencePath),
    deploymentManifestPath: rel(
      input.independentSourcePaths.deploymentManifestPath,
    ),
    blueprintPath: rel(input.independentSourcePaths.blueprintPath),
    cataloguePath: rel(input.independentSourcePaths.cataloguePath),
    parametersPath: rel(input.independentSourcePaths.parametersPath),
    l1ObservationPaths:
      input.independentSourcePaths.l1ObservationPaths.map(rel),
    recoveryObservationPaths:
      input.independentSourcePaths.recoveryObservationPaths.map(rel),
    finalSnapshotPath: rel(input.independentSourcePaths.finalSnapshotPath),
  };
  const bundlePath = join(bundleDir, STATE_CORRECTION_BUNDLE_FILE);
  await writeDurableJson(bundlePath, manifest);
  return bundlePath;
};
