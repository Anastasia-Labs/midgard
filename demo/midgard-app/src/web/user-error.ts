/** A failure in words a person can act on; everything else is a bug. */
export class UserError extends Error {
  override readonly name = "UserError";
}

export const describeError = (cause: unknown): string =>
  cause instanceof UserError
    ? cause.message
    : "Something went wrong. Please try again.";
