import type {
  OpenLoopCorpusRow,
  OpenLoopCorpusShape,
} from "mg-sequencer/open-loop-corpus-format";
import { percentileOfUnsorted as percentile } from "mg-sequencer/percentile";

// The row wire format lives on the node side (the stage-B benchmark reads
// corpora too); re-export it so the rest of the tooling keeps one import site
// for corpus rows.
export {
  type OpenLoopCorpusRow,
  type OpenLoopCorpusShape,
  parseOpenLoopCorpusLine,
} from "mg-sequencer/open-loop-corpus-format";

export type OpenLoopWorkloadProfile =
  | "synthetic-admission"
  | "production-end-user";

export type OpenLoopCorpusPlan = {
  readonly rows: readonly OpenLoopCorpusRow[];
  readonly requiredTransactionCount: number;
  readonly selectedTransactionCount: number;
  readonly corpusShape: OpenLoopCorpusShape;
  readonly corpusSliceId: string;
};

export type OpenLoopPlacementProof = {
  readonly processPid: number;
  readonly cwd: string;
  readonly insideMidgardNodeProcess: boolean;
  readonly insideMidgardNodeContainer: boolean;
  readonly validForUpperBoundClaim: boolean;
  readonly notes: readonly string[];
};

export type OpenLoopSubmitRecord = {
  readonly txHash: string;
  readonly scheduledAtMs: number;
  readonly submittedAtMs: number;
  readonly scheduleSlipMs: number;
  readonly latencyMs: number;
  readonly statusCode: number | null;
  readonly responseTxId: string | null;
  readonly error: string | null;
};

export type OpenLoopSubmitSummary = {
  readonly offeredCount: number;
  readonly submittedCount: number;
  readonly failedCount: number;
  readonly targetRateTps: number;
  readonly maxInFlight: number;
  readonly maxObservedInFlight: number;
  readonly startedAtIso: string;
  readonly finishedAtIso: string;
  readonly durationMs: number;
  readonly achievedRateTps: number;
  readonly submittedOfferedRatio: number;
  readonly scheduleSlipMs: {
    readonly p50: number;
    readonly p95: number;
    readonly p99: number;
    readonly max: number;
  };
};

export type NoOpCalibrationSummary = OpenLoopSubmitSummary & {
  readonly endpoint: string;
  readonly minRequiredRateTps: number;
  readonly p95ScheduleSlipLimitMs: number;
  readonly p99ScheduleSlipLimitMs: number;
  readonly passed: boolean;
  readonly eventLoopUtilization?: number;
  readonly cpuUserMicros: number;
  readonly cpuSystemMicros: number;
  readonly notes: readonly string[];
};

// The operator binary, as it appears in a process argv on either path
// convention. The load generator is "inside the node process" only when it
// runs from that binary (or as the `listen` command); this tooling package's
// own `dist/index.js` is a separate process by construction and must not
// disqualify an upper-bound claim.
const OPERATOR_BINARY_PATTERN =
  /(?:^|[\\/])(?:midgard-node|mg-sequencer)[\\/]dist[\\/]index\.js$/;

export const buildOpenLoopPlacementProof = ({
  cwd = process.cwd(),
  env = process.env,
  argv = process.argv,
}: {
  readonly cwd?: string;
  readonly env?: NodeJS.ProcessEnv;
  readonly argv?: readonly string[];
} = {}): OpenLoopPlacementProof => {
  const insideMidgardNodeProcess = argv.some(
    (arg) => arg.includes("listen") || OPERATOR_BINARY_PATTERN.test(arg),
  );
  const insideMidgardNodeContainer =
    env.MIDGARD_NODE_CONTAINER === "1" ||
    env.HOSTNAME?.includes("midgard-node") === true ||
    env.HOSTNAME?.includes("mg-sequencer") === true;
  const notes = [
    ...(insideMidgardNodeProcess ? ["load_generator_inside_node_process"] : []),
    ...(insideMidgardNodeContainer
      ? ["load_generator_inside_midgard_node_container"]
      : []),
  ];
  return {
    processPid: process.pid,
    cwd,
    insideMidgardNodeProcess,
    insideMidgardNodeContainer,
    validForUpperBoundClaim: notes.length === 0,
    notes,
  };
};

export const summarizeOpenLoopSubmissions = ({
  records,
  offeredCount,
  targetRateTps,
  maxInFlight,
  maxObservedInFlight,
  startedAtMs,
  finishedAtMs,
  startedAtIso,
  finishedAtIso,
}: {
  readonly records: readonly OpenLoopSubmitRecord[];
  readonly offeredCount: number;
  readonly targetRateTps: number;
  readonly maxInFlight: number;
  readonly maxObservedInFlight: number;
  readonly startedAtMs: number;
  readonly finishedAtMs: number;
  readonly startedAtIso: string;
  readonly finishedAtIso: string;
}): OpenLoopSubmitSummary => {
  const submittedCount = records.filter(
    (record) => record.statusCode !== null && record.error === null,
  ).length;
  const failedCount = records.length - submittedCount;
  const durationMs = Math.max(1, finishedAtMs - startedAtMs);
  const scheduleSlips = records.map((record) => record.scheduleSlipMs);
  return {
    offeredCount,
    submittedCount,
    failedCount,
    targetRateTps,
    maxInFlight,
    maxObservedInFlight,
    startedAtIso,
    finishedAtIso,
    durationMs,
    achievedRateTps: submittedCount / (durationMs / 1000),
    submittedOfferedRatio:
      offeredCount === 0 ? 0 : submittedCount / offeredCount,
    scheduleSlipMs: {
      p50: percentile(scheduleSlips, 0.5),
      p95: percentile(scheduleSlips, 0.95),
      p99: percentile(scheduleSlips, 0.99),
      max: scheduleSlips.length === 0 ? 0 : Math.max(...scheduleSlips),
    },
  };
};
