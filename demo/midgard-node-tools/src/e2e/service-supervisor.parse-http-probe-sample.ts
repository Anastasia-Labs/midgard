import { type E2EEnvInheritance } from "mg-sequencer/e2e/env";

import type {
  OutputTerminationObservation,
  OutputTerminationSpec,
} from "./logged-child-process.js";
import type { ChildProcessCleanupResult } from "./process-cleanup.js";
import { type RedactedCommand } from "./runner.parse-child-process-cleanup.js";

export const E2E_SERVICE_SUPERVISOR_SCHEMA_VERSION =
  "midgard-e2e-service-supervisor-v1";

export type ServiceErrorClass =
  | "transient_provider"
  | "transient_startup"
  | "restartable_runtime"
  | "fatal_config"
  | "fatal_protocol_or_precondition"
  | "supervisor_failure"
  | "unknown";

export type ServiceErrorClassification = {
  readonly class: ServiceErrorClass;
  readonly reason: string;
  readonly restartable: boolean;
};

export type HttpProbeSample = {
  readonly label: string;
  readonly url: string;
  readonly status:
    | "healthy"
    | "not_ready"
    | "http_error"
    | "timeout"
    | "malformed_json";
  readonly statusCode: number | null;
  readonly latencyMs: number;
  readonly json: unknown | null;
  readonly error: string | null;
};

export type PidFileObservation = {
  readonly path: string;
  readonly status: "absent" | "invalid" | "stale" | "runner_owned" | "foreign";
  readonly pid: number | null;
};

export type HostProcessServiceSpec = {
  readonly service: string;
  readonly command: string;
  readonly args?: readonly string[];
  readonly cwd: string;
  readonly env?: Readonly<Record<string, string | undefined>>;
  readonly envFiles?: readonly string[];
  readonly envInheritance?: E2EEnvInheritance;
  readonly rawLogPath: string;
  readonly maxRestarts?: number;
  readonly restartBackoffMs?: number;
  readonly timeoutMs?: number;
  readonly terminateOnOutput?: OutputTerminationSpec;
  readonly sleep?: (milliseconds: number) => Promise<void>;
};

export type ServiceAttemptSummary = {
  readonly attempt: number;
  readonly pid: number | null;
  readonly startedAt: string;
  readonly finishedAt: string;
  readonly durationMs: number;
  readonly exitCode: number | null;
  readonly signal: NodeJS.Signals | null;
  readonly timedOut: boolean;
  readonly classification: ServiceErrorClassification;
  readonly cleanup: ChildProcessCleanupResult | null;
  readonly outputTermination: OutputTerminationObservation | null;
};

export type ServiceSupervisorSummary = {
  readonly schemaVersion: typeof E2E_SERVICE_SUPERVISOR_SCHEMA_VERSION;
  readonly service: string;
  readonly command: RedactedCommand;
  readonly status:
    | "exited_success"
    | "failed"
    | "restart_budget_exhausted"
    | "timeout"
    | "supervisor_failure";
  readonly rawLogPath: string;
  readonly attempts: readonly ServiceAttemptSummary[];
  readonly restartCount: number;
  readonly terminalClassification: ServiceErrorClassification;
};
