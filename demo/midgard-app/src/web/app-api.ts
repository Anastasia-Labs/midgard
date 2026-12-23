/** This site's own API: what the server sees of Cardano. */
import { type ApiError, type AppStatus } from "../shared/api.js";
import { UserError } from "./user-error.js";

const TIMEOUT_MS = 60_000;

export const readStatus = async (): Promise<AppStatus> => {
  let response: Response;
  let answer: unknown;
  try {
    response = await fetch("/api/status", {
      signal: AbortSignal.timeout(TIMEOUT_MS),
    });
    answer = await response.json();
  } catch {
    throw new UserError(
      "This site could not be reached. Check your connection and try again.",
    );
  }
  if (!response.ok) throw new UserError((answer as ApiError).error);
  return answer as AppStatus;
};
