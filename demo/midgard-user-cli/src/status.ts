/**
 * `midgard-user status`: read-only. Prints the record of one submission id,
 * the exact status of each recorded transaction on the user's indexer, the
 * indexed slot and a verdict. Never builds, signs or submits.
 */
import { readdir } from "node:fs/promises";
import { join } from "node:path";

import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import {
  observeUserSubmissionAttempt,
  outputReferenceToPlutusDataCbor,
} from "@al-ft/midgard-sdk/users";

import { type UserCliDeps } from "./deps.js";
import { resolveL1Access } from "./l1-view.js";
import { loadUserDeployment } from "./manifest.js";
import { parseSubmissionId, refuse } from "./options.js";
import { readAttempts, readIntent } from "./record-store.js";
import {
  type CommonOptions,
  manifestPathOf,
  recordDirectoryOf,
  recordRootOf,
} from "./submission.js";

export type StatusOptions = Omit<CommonOptions, "submissionId"> & {
  readonly submissionId?: string;
  readonly kind?: "deposit" | "withdrawal";
  readonly list?: boolean;
  readonly nodeEndpoint?: string;
};

export type StatusVerdict = "confirmed" | "in-flight" | "dead" | "no-attempts";

export type StatusReport = {
  readonly kind: "Deposit" | "Withdrawal";
  readonly submissionId: string;
  readonly recordDirectory: string;
  readonly intent: Readonly<Record<string, unknown>>;
  readonly indexedSlot: number;
  readonly attempts: readonly {
    readonly attempt: number;
    readonly phase: string;
    readonly txHash: string;
    readonly nonce: string;
    readonly eventId: string;
    readonly ttlSlot: number;
    readonly status: string;
  }[];
  readonly l2Status?: Readonly<Record<string, unknown>>;
  readonly verdict: StatusVerdict;
};

export type StatusListItem = Readonly<{
  kind: "Deposit" | "Withdrawal";
  submissionId: string;
  hubOraclePolicyId: string;
  walletAddress: string;
  attemptCount: number;
  latestTxHash?: string;
  latestEventId?: string;
  recordDirectory: string;
}>;

export type StatusListReport = Readonly<{
  recordRoot: string;
  submissions: readonly StatusListItem[];
}>;

export const runStatusList = async (
  options: Omit<CommonOptions, "submissionId">,
  deps: UserCliDeps,
): Promise<StatusListReport> => {
  const root = recordRootOf({ ...options, submissionId: "" }, deps);
  const submissions: StatusListItem[] = [];
  let policyDirs: string[];
  try {
    policyDirs = await readdir(root);
  } catch (cause) {
    if ((cause as { code?: unknown } | null)?.code === "ENOENT") {
      return { recordRoot: root, submissions: [] };
    }
    throw cause;
  }
  for (const policyDir of policyDirs.sort()) {
    const policyPath = join(root, policyDir);
    let entryDirs: string[];
    try {
      entryDirs = await readdir(policyPath);
    } catch {
      continue;
    }
    for (const entryDir of entryDirs.sort()) {
      const dir = join(policyPath, entryDir);
      const intent = await readIntent(dir);
      if (intent === undefined) continue;
      const attempts = await readAttempts(dir);
      const latest = attempts.at(-1);
      submissions.push({
        kind: intent.kind,
        submissionId: intent.submissionId,
        hubOraclePolicyId: intent.hubOraclePolicyId,
        walletAddress: intent.walletAddress,
        attemptCount: attempts.length,
        ...(latest === undefined
          ? {}
          : {
              latestTxHash: latest.txHash,
              latestEventId: outputReferenceToPlutusDataCbor(latest.nonce),
            }),
        recordDirectory: dir,
      });
    }
  }
  return { recordRoot: root, submissions };
};

export const formatStatusList = (report: StatusListReport): string => {
  if (report.submissions.length === 0) {
    return `No recorded submissions under ${report.recordRoot}\n`;
  }
  const lines = [`Recorded submissions under ${report.recordRoot}:`];
  for (const item of report.submissions) {
    lines.push(
      `  [${item.kind}] ${item.submissionId}  attempts=${item.attemptCount.toString()}${item.latestTxHash ? `  tx=${item.latestTxHash}` : ""}${item.latestEventId ? `  eventId=${item.latestEventId}` : ""}`,
    );
  }
  return `${lines.join("\n")}\n`;
};

const fetchOptionalL2Status = async (
  nodeEndpoint: string | undefined,
  kind: "Deposit" | "Withdrawal",
  eventId: string | undefined,
  fetchImpl: typeof fetch,
): Promise<Readonly<Record<string, unknown>> | undefined> => {
  if (!nodeEndpoint || !eventId) return undefined;
  try {
    const base = nodeEndpoint.replace(/\/+$/u, "");
    const url =
      kind === "Deposit"
        ? `${base}/deposit-status?eventId=${encodeURIComponent(eventId)}`
        : `${base}/withdrawal-status?event_id=${encodeURIComponent(eventId)}`;
    const response = await fetchImpl(url);
    if (!response.ok) return undefined;
    const parsed = (await response.json()) as unknown;
    return typeof parsed === "object" && parsed !== null
      ? (parsed as Readonly<Record<string, unknown>>)
      : undefined;
  } catch {
    return undefined;
  }
};

export const runStatus = async (
  options: StatusOptions,
  deps: UserCliDeps,
): Promise<StatusReport> => {
  if (!options.submissionId) {
    return refuse("--submission-id is required unless --list is passed.");
  }
  if (!options.kind) {
    return refuse(
      "--kind <deposit|withdrawal> is required unless --list is passed.",
    );
  }
  const submissionId = parseSubmissionId(options.submissionId);
  const kind = options.kind === "deposit" ? "Deposit" : "Withdrawal";
  const deployment = await loadUserDeployment(manifestPathOf(options, deps));
  const access = resolveL1Access(options, deps.env, deployment.network);
  const directory = recordDirectoryOf(
    { ...options, submissionId },
    deps,
    deployment.hubOraclePolicyId,
    kind,
    submissionId,
  );
  const intent = await readIntent(directory);
  if (intent === undefined)
    return refuse(
      `No ${kind.toLowerCase()} record for --submission-id ${JSON.stringify(submissionId)} under ${directory}.`,
    );
  const recorded = await readAttempts(directory);
  const view = await deps.openL1View({
    access,
    network: deployment.network,
    slotConfig: deployment.slotConfig,
  });
  const indexedSlot = await view.indexedSlot();
  const attempts = [];
  for (const attempt of recorded)
    attempts.push({
      attempt: attempt.attempt,
      phase: attempt.phase,
      txHash: attempt.txHash,
      nonce: outRefLabel(attempt.nonce),
      eventId: outputReferenceToPlutusDataCbor(attempt.nonce),
      ttlSlot: attempt.ttlSlot,
      status: (await observeUserSubmissionAttempt(view.lucid, attempt.txHash))
        .status,
    });
  const latest = attempts.at(-1);
  const verdict: StatusVerdict = attempts.some(
    (attempt) =>
      attempt.phase === "Admission" && attempt.status === "confirmed",
  )
    ? "confirmed"
    : latest === undefined
      ? "no-attempts"
      : latest.status !== "confirmed" && indexedSlot > latest.ttlSlot
        ? "dead"
        : "in-flight";
  const l2Status = await fetchOptionalL2Status(
    options.nodeEndpoint,
    kind,
    latest?.eventId,
    deps.fetch,
  );
  return {
    kind,
    submissionId,
    recordDirectory: directory,
    intent: intent.intent,
    indexedSlot,
    attempts,
    ...(l2Status === undefined ? {} : { l2Status }),
    verdict,
  };
};

const VERDICT_TEXT: Record<StatusVerdict, string> = {
  confirmed: "confirmed: the admission is on L1",
  "in-flight":
    "in flight: the latest transaction may still land; rerun the command with the same --submission-id to follow it",
  dead: "dead: the latest transaction expired unseen; rerun the command with the same --submission-id to build a new one",
  "no-attempts":
    "no transaction recorded yet; rerun the command with the same --submission-id",
};

export const formatStatusReport = (report: StatusReport): string =>
  [
    `${report.kind} ${report.submissionId}`,
    `record: ${report.recordDirectory}`,
    `indexed slot: ${report.indexedSlot.toString()}`,
    ...report.attempts.map(
      (attempt) =>
        `attempt ${attempt.attempt.toString()} ${attempt.phase} ${attempt.txHash} ttl ${attempt.ttlSlot.toString()}: ${attempt.status} (event id ${attempt.eventId})`,
    ),
    ...(report.l2Status === undefined
      ? []
      : [`l2 status: ${JSON.stringify(report.l2Status)}`]),
    VERDICT_TEXT[report.verdict],
    "",
  ].join("\n");
