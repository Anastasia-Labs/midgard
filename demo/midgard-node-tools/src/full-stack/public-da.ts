import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { join } from "node:path";

import { writeTextFileAtomic } from "@al-ft/midgard-core/atomic-write";
import { verifyFinalizedDeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import { isDaError } from "@al-ft/midgard-da";
import {
  retainedDaPayloadHeaderVerifier,
  type RetainedDaPayloadSource,
} from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  createWatcherRetainedDaRuntime,
  parseWatcherProcessConfig,
} from "mg-challenger";

import { createCelestiaStackBackend, isCelestiaStack } from "./celestia.js";
import { stackPaths } from "./deployment.js";
import { readJsonIfPresent, writeDurableJson } from "./journal.js";
import { poll, type StackProcesses } from "./process.js";
import { verifyStackRelease } from "./release.js";

/** Extracts the canonical on-chain `daCommitment` for `headerHash` from `reconcile da-attested`. */
function extractCanonicalDaCommitment(
  report: unknown,
  headerHash: string,
): string | undefined {
  const parsed = report as {
    status?: string;
    nextAction?: string | null;
    evidence?: readonly {
      kind?: string;
      detail?: {
        decisionReason?: string;
        observations?: readonly {
          datumHeaderHash?: string;
          computedHeaderHash?: string;
          daCommitment?: string;
        }[];
      };
    }[];
  } | null;
  const entry = parsed?.evidence?.find(
    (item) => item.kind === "canonical_l1_da_attestation",
  );
  if (parsed?.status === "blocked") {
    const reason = entry?.detail?.decisionReason ?? "blocked";
    throw new Error(
      `Canonical L1 DA attestation blocked for ${headerHash} (${reason}): ${parsed.nextAction ?? "reconcile L1 view"}`,
    );
  }
  const matches = (entry?.detail?.observations ?? []).filter(
    (obs) =>
      obs.datumHeaderHash === headerHash &&
      obs.computedHeaderHash === headerHash &&
      typeof obs.daCommitment === "string" &&
      obs.daCommitment.length > 0,
  );
  return matches.length === 1 ? matches[0]!.daCommitment : undefined;
}

async function fetchCommittedCelestiaDa(
  processes: StackProcesses,
  manifest: ReturnType<typeof verifyFinalizedDeploymentManifest>,
  headerHash: string,
): Promise<{
  readonly payloadEnvelopeCbor: Buffer;
  readonly sourcePeerId: string;
}> {
  const reader = await createCelestiaStackBackend(processes, "read", manifest);
  const daCommitment = await poll(
    `canonical L1 DA commitment for ${headerHash}`,
    processes.config.timeoutMs,
    async () =>
      extractCanonicalDaCommitment(
        await processes.node(`da-commitment-${headerHash}`, [
          "reconcile",
          "da-attested",
          "--header-hash",
          headerHash,
          "--json",
        ]),
        headerHash,
      ),
  );
  return poll(
    `Celestia DA payload for ${headerHash}`,
    processes.config.timeoutMs,
    async () => {
      try {
        // `reader.fetch()` already verifies envelope integrity and headerHash binding;
        // decode the already-unwrapped inner CBOR once for canonical DaPayloadV1 parity.
        const verified = await reader.fetch({
          headerHash,
          daCommitment: Buffer.from(daCommitment, "hex"),
          challengeStatus: null,
        });
        SDKDa.decodeDaPayload(verified.payloadInnerCbor);
        return {
          payloadEnvelopeCbor: verified.payloadEnvelopeCbor,
          sourcePeerId: verified.source,
        };
      } catch (error) {
        if (isDaError(error) && error.retryable) return undefined;
        throw error;
      }
    },
  );
}

export async function verifyPublicDa(
  processes: StackProcesses,
  headerHash: string,
) {
  if (!/^[0-9a-f]{56}$/.test(headerHash))
    throw new Error("Invalid committed header hash");
  const authority = await verifyStackRelease(processes);
  const path = join(processes.config.runDirectory, `da-${headerHash}`);
  const saved = (await readJsonIfPresent(`${path}.json`)) as
    | {
        headerHash: string;
        peerId?: string;
        sha256: string;
        bytes?: number;
        hubOraclePolicyId: string;
      }
    | undefined;
  if (saved) {
    const digest = createHash("sha256")
      .update(await readFile(`${path}.cbor`))
      .digest("hex");
    if (
      saved.sha256 !== digest ||
      saved.headerHash !== headerHash ||
      saved.hubOraclePolicyId !== authority.deploymentIdentity.hubOraclePolicyId
    )
      throw new Error("Saved public DA bytes changed");
    return saved;
  }
  let payloadEnvelopeCbor: Buffer;
  let sourcePeerId: string;
  if (isCelestiaStack(processes.config)) {
    const manifest = verifyFinalizedDeploymentManifest(
      await readJsonIfPresent(stackPaths(processes).manifest),
    );
    ({ payloadEnvelopeCbor, sourcePeerId } = await fetchCommittedCelestiaDa(
      processes,
      manifest,
      headerHash,
    ));
  } else {
    const processConfig = parseWatcherProcessConfig(
      await readJsonIfPresent(
        join(processes.config.watcher.configDirectory, "watcher-process.json"),
      ),
    );
    const runtime = await createWatcherRetainedDaRuntime({
      watcherConfig: processConfig.watcherConfig,
      deploymentIdentity: authority.deploymentIdentity,
    });
    try {
      const source = runtime.sources[0];
      if (!source) throw new Error("No public DA source");
      const result = await fetchCommittedPublicDa(
        source,
        headerHash,
        processes.config.timeoutMs,
      );
      payloadEnvelopeCbor = result.payloadEnvelopeCbor;
      sourcePeerId = result.sourcePeerId;
    } finally {
      await runtime.close();
    }
  }
  await writeTextFileAtomic(`${path}.cbor`, payloadEnvelopeCbor, {
    mode: 0o600,
  });
  const receipt = {
    headerHash,
    peerId: sourcePeerId,
    sha256: createHash("sha256").update(payloadEnvelopeCbor).digest("hex"),
    bytes: payloadEnvelopeCbor.length,
    hubOraclePolicyId: authority.deploymentIdentity.hubOraclePolicyId,
  };
  await writeDurableJson(`${path}.json`, receipt);
  return receipt;
}

/**
 * Fetches a committed block's payload from public DA, checked to commit to
 * its header. The node reports a block committed before it has handed the
 * payload to the committee, whose store public DA serves, so an answer of
 * not_found from every peer is asked again until `timeoutMs` runs out. Any
 * other failure fails at once: a conflicting, invalid or refused copy is not
 * a delay, and an unreachable server is a stack fault, not a commit race.
 */
export async function fetchCommittedPublicDa(
  source: Pick<RetainedDaPayloadSource, "fetchPayloadByHeaderHash">,
  headerHash: string,
  timeoutMs: number,
) {
  const verifyPayload = retainedDaPayloadHeaderVerifier(headerHash);
  const deadline = Date.now() + timeoutMs;
  for (;;) {
    const result = await source.fetchPayloadByHeaderHash(headerHash, {
      verifyPayload,
    });
    if (result.ok) return result;
    const notStoredYet =
      result.attempts.length > 0 &&
      result.attempts.every((attempt) => attempt.status === "not_found");
    if (!notStoredYet || Date.now() >= deadline)
      throw new Error(
        `Public DA retrieval failed for ${headerHash}: ${JSON.stringify(result.attempts)}`,
      );
    await new Promise((resolve) => setTimeout(resolve, 5_000));
  }
}
