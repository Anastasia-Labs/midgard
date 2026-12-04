import { createHash } from "node:crypto";
import { mkdir, mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { computeFraudProofReleaseFinalityPolicyDigest } from "@al-ft/midgard-fault-proofs/workflow/release-finality-policy";
import { Effect } from "effect";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import { writeJourneyArtifact } from "./artifacts.js";
import type { JourneyBlock, JourneyCategory } from "./fixture.js";
import { type JourneyEvidenceDeployment } from "./readiness-evidence.read-journey-canonical-transactions.js";
import { verifyJourneyResultEvidence } from "./readiness-evidence.verify-journey-result-evidence.js";
import { JOURNEY_VERIFIED_HEADERS_ARTIFACT } from "./verified-headers.js";

/**
 * The verifier's healthy-block check, on a synthetic run directory holding
 * the artifacts it reads before that check. Stubbed: the finalized-manifest
 * identity check, header hashing (a fake header carries its own hash) and
 * the fault-decision journal audit (it returns one fault decision). An empty
 * native capture makes the verifier stop just after the check, so a run that
 * passes it is told apart by the next refusal.
 */

vi.mock(
  "@al-ft/midgard-core/deployment-manifest-identity",
  async (importOriginal) => ({
    ...(await importOriginal<object>()),
    verifyFinalizedDeploymentManifest: () => {},
  }),
);
vi.mock("@al-ft/midgard-sdk/core", async (importOriginal) => ({
  ...(await importOriginal<object>()),
  hashBlockHeader: (header: { hash: string }) => Effect.succeed(header.hash),
}));
const native = vi.hoisted(() => ({ chain: undefined as unknown }));
vi.mock(
  "./readiness-evidence.read-journey-canonical-transactions.js",
  async (importOriginal) => {
    const original =
      await importOriginal<
        typeof import("./readiness-evidence.read-journey-canonical-transactions.js")
      >();
    return {
      ...original,
      readDecisions: async () => [FAULT],
      readJourneyCanonicalTransactions: async (path: string) =>
        native.chain ?? original.readJourneyCanonicalTransactions(path),
    };
  },
);

const CATEGORY = "invalidOneStepTransition" as JourneyCategory;
const HUB_ORACLE_POLICY_ID = "f0".repeat(28);
const DECISION_DIGEST = "d0".repeat(32);
const sha256 = (bytes: Buffer) =>
  createHash("sha256").update(bytes).digest("hex");

const block = (byte: string, prevHeaderHash = "00".repeat(28)) => {
  const headerHash = byte.repeat(28);
  return {
    header: { hash: headerHash, prevHeaderHash },
    headerHash,
    payloadEnvelopeCbor: Buffer.from(`envelope-${byte}`),
  } as unknown as JourneyBlock;
};

const PREDECESSOR = block("a1");
const CURRENT = block("b2", PREDECESSOR.headerHash);
// A resumed proof adopted a later head, so the successor's parent is not the
// staged predecessor.
const ADOPTED_HEAD = block("c3", PREDECESSOR.headerHash);
const SUCCESSOR = { ...block("d4", ADOPTED_HEAD.headerHash), commitTxHash: "" };
const FAULT = {
  headerHash: CURRENT.headerHash,
  decision: "fault_detected",
  category: CATEGORY,
  decisionDigest: DECISION_DIGEST,
  payloadEnvelopeSha256: sha256(CURRENT.payloadEnvelopeCbor),
};
const TERMINAL = { category: CATEGORY, headerHash: CURRENT.headerHash };
const deployment = {
  manifest: {
    contracts: { hubOracleMint: { scriptHash: HUB_ORACLE_POLICY_ID } },
  },
} as unknown as JourneyEvidenceDeployment;

const verified = (value: JourneyBlock) => ({
  kind: "verification",
  headerHash: value.headerHash,
  outcome: "verified",
  payloadEnvelopeSha256: sha256(value.payloadEnvelopeCbor),
});

let runDirectory: string;
let directory: string;
beforeEach(async () => {
  runDirectory = await mkdtemp(join(tmpdir(), "journey-result-evidence-"));
  directory = join(runDirectory, "journey");
  await mkdir(directory);
  const artifact = (name: string, value: unknown) =>
    writeJourneyArtifact(join(directory, name), value);
  await artifact("result.json", {
    status: "passed",
    category: CATEGORY,
    hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
    completion: TERMINAL,
    successor: SUCCESSOR.headerHash,
    nativeEvidencePath: join(directory, "native-chain.ndjson"),
  });
  await artifact("staged.json", { predecessor: PREDECESSOR, current: CURRENT });
  await artifact("successor.json", SUCCESSOR);
  await artifact("successor-predecessor.json", ADOPTED_HEAD);
  await writeFile(join(directory, "native-chain.ndjson"), "");
});
afterEach(async () => {
  native.chain = undefined;
  await rm(runDirectory, { recursive: true, force: true });
});

const retainVerified = (blocks: readonly JourneyBlock[]) =>
  writeJourneyArtifact(
    join(directory, JOURNEY_VERIFIED_HEADERS_ARTIFACT),
    blocks.map(verified),
  );
const verify = () =>
  verifyJourneyResultEvidence(runDirectory, directory, CATEGORY, deployment);

describe("journey result evidence: healthy blocks", () => {
  it("passes the check with a verified record for each healthy block", async () => {
    await retainVerified([PREDECESSOR, ADOPTED_HEAD, SUCCESSOR]);
    await expect(verify()).rejects.toThrow(
      /No canonical native tip was captured/u,
    );
  });

  it("refuses a run directory without verified-header evidence", async () => {
    await expect(verify()).rejects.toThrow(
      /Healthy predecessor\/successor decision is missing/u,
    );
  });

  it("refuses evidence that lacks the successor's parent", async () => {
    await retainVerified([PREDECESSOR, SUCCESSOR]);
    await expect(verify()).rejects.toThrow(
      /Healthy predecessor\/successor decision is missing/u,
    );
  });
});

/**
 * A release-depth stamp carries the correction the chain held at that depth;
 * the verifier re-checks the proof-token, removal and successor depths in the
 * native capture (stubbed here). Passing that check is told apart by the next refusal: the synthetic
 * capture holds no terminal confirmation block.
 */
describe("journey result evidence: release-depth anchor", () => {
  const depth = DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth;
  const [INIT_TX, PROOF_TX, REMOVAL_TX, SUCCESSOR_TX] = [
    "1a",
    "2b",
    "3c",
    "4d",
  ].map((byte) => byte.repeat(32));
  const included = {
    category: CATEGORY,
    headerHash: CURRENT.headerHash,
    proofToken: { createdByTxHash: PROOF_TX },
    correction: { removalTxHash: REMOVAL_TX },
    observedAt: { blockHash: "5e".repeat(32), slot: 1, confirmationDepth: 1 },
  };
  const anchored = {
    manifest: {
      contracts: { hubOracleMint: { scriptHash: HUB_ORACLE_POLICY_ID } },
      l1Finality: DEPLOYMENT_MANIFEST_L1_FINALITY,
      steps: { initProtocol: { txHash: INIT_TX } },
    },
    initialization: { txHash: INIT_TX },
  } as unknown as JourneyEvidenceDeployment;
  /** Native blocks holding each transaction, at the tip's release depth. */
  const capture = (shallow?: string) => {
    const tip = 100n + BigInt(depth) - 1n;
    native.chain = {
      tip: { hash: "6f".repeat(32), blockNo: tip },
      blocks: new Map(),
      transactions: new Map(
        [INIT_TX, PROOF_TX, REMOVAL_TX, SUCCESSOR_TX].map((hash) => [
          hash,
          { blockNo: hash === shallow ? 101n : 100n },
        ]),
      ),
    };
  };
  const stage = async (terminal: unknown = included) => {
    const artifact = (name: string, value: unknown) =>
      writeJourneyArtifact(join(directory, name), value);
    await artifact("result.json", {
      status: "passed",
      executionPolicy: "authenticated-inclusion",
      category: CATEGORY,
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      completion: included,
      successor: SUCCESSOR.headerHash,
    });
    await artifact("successor.json", {
      ...SUCCESSOR,
      commitTxHash: SUCCESSOR_TX,
    });
    await artifact("finalized-evidence-stamp.json", {
      category: CATEGORY,
      headerHash: CURRENT.headerHash,
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      releaseFinalityPolicyDigest: computeFraudProofReleaseFinalityPolicyDigest(
        DEPLOYMENT_MANIFEST_L1_FINALITY,
      ),
      finalityDepth: depth,
      nativeEvidencePath: join(directory, "native-chain.ndjson"),
      terminal,
    });
    await retainVerified([PREDECESSOR, ADOPTED_HEAD, SUCCESSOR]);
  };
  const verifyAnchored = () =>
    verifyJourneyResultEvidence(runDirectory, directory, CATEGORY, anchored);

  it("accepts a correction whose effects are release-depth deep", async () => {
    await stage();
    capture();
    await expect(verifyAnchored()).rejects.toThrow(
      /Terminal confirmation point is not canonical/u,
    );
  });

  it.each([PROOF_TX, REMOVAL_TX, SUCCESSOR_TX])(
    "refuses a correction with a transaction one block short of release depth (%s)",
    async (shallow) => {
      await stage();
      capture(shallow);
      await expect(verifyAnchored()).rejects.toThrow(
        /insufficient finality depth/u,
      );
    },
  );

  it.each([
    [
      "another header",
      { headerHash: PREDECESSOR.headerHash },
      /another header/u,
    ],
    ["another family", { category: "doubleSpend" }, /another family/u],
  ])("refuses a stamped correction for %s", async (_name, changed, refusal) => {
    await stage({ ...included, ...changed });
    capture();
    await expect(verifyAnchored()).rejects.toThrow(refusal);
  });
});
