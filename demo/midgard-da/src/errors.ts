export type DaErrorCode =
  | "config"
  | "invalid_input"
  | "payload_too_large"
  | "not_found"
  | "commitment_mismatch"
  | "envelope_invalid"
  | "quorum_not_reached"
  | "pool_under_backed"
  | "transport"
  | "timeout"
  | "aborted"
  | "unsupported";

export type DaAttemptRecord = {
  readonly source: string;
  readonly outcome: "rejected" | "not_found" | "error";
  readonly detail: string;
};

export type DaErrorOptions = {
  readonly retryable?: boolean;
  readonly attempts?: readonly DaAttemptRecord[];
  readonly cause?: unknown;
};

export class DaError extends Error {
  readonly code: DaErrorCode;
  readonly retryable: boolean;
  readonly attempts: readonly DaAttemptRecord[];
  readonly cause?: unknown;

  constructor(
    code: DaErrorCode,
    message: string,
    options: DaErrorOptions = {},
  ) {
    super(message);
    this.name = "DaError";
    this.code = code;
    this.retryable = options.retryable ?? false;
    this.attempts = options.attempts ?? [];
    if (options.cause !== undefined) {
      this.cause = options.cause;
    }
  }
}

export const isDaError = (value: unknown): value is DaError =>
  value instanceof DaError;

export const asAbortError = (signal?: AbortSignal): DaError | null => {
  if (!signal?.aborted) return null;
  const reason = signal.reason;
  const isTimeout = reason instanceof Error && reason.name === "TimeoutError";
  return new DaError(
    isTimeout ? "timeout" : "aborted",
    isTimeout ? "DA operation timed out" : "DA operation was aborted",
    { retryable: isTimeout, cause: reason },
  );
};

export const resolveOperationSignal = (opts?: {
  readonly signal?: AbortSignal;
  readonly timeoutMs?: number;
}): AbortSignal | undefined => {
  if (opts?.timeoutMs !== undefined) {
    if (
      !Number.isFinite(opts.timeoutMs) ||
      !Number.isSafeInteger(opts.timeoutMs) ||
      opts.timeoutMs <= 0
    ) {
      throw new DaError(
        "config",
        `DA timeoutMs must be a positive safe integer, got ${String(opts.timeoutMs)}`,
      );
    }
    const timeoutSignal = AbortSignal.timeout(opts.timeoutMs);
    return opts.signal !== undefined
      ? AbortSignal.any([opts.signal, timeoutSignal])
      : timeoutSignal;
  }
  return opts?.signal;
};
