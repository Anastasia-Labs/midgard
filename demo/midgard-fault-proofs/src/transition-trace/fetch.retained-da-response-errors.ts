import type { RetainedDaFetchAttemptStatus } from "./fetch.admit-retained-da-provenance.js";

export const statusFromError = (
  error: unknown,
): RetainedDaFetchAttemptStatus => {
  if (error instanceof Error && error.name === "TimeoutError") {
    return "timeout";
  }
  return "transport_error";
};
