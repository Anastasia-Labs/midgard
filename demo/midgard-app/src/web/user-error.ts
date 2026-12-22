/** A failure in words a person can act on; everything else is a bug. */
export class UserError extends Error {
  override readonly name = "UserError";
  /** The same action can work after this long. */
  readonly retryAfterMs: number | undefined;

  constructor(message: string, retryAfterMs?: number) {
    super(message);
    this.retryAfterMs = retryAfterMs;
  }
}

/** Nobody answered, so what was asked for may or may not have happened. */
export class NoAnswerError extends UserError {}

export const describeError = (cause: unknown): string =>
  cause instanceof UserError
    ? cause.message
    : "Something went wrong. Please try again.";
