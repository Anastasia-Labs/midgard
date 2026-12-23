/** This site's own API: the faucet, and what the server sees of Cardano. */
import {
  type ApiError,
  type AppStatus,
  type FaucetGrant,
} from "../shared/api.js";
import { formatDuration } from "./format.js";
import { UserError } from "./user-error.js";

const TIMEOUT_MS = 60_000;
/** A shorter wait needs no telling: people try again anyway. */
const WORTH_TELLING_MS = 60_000;

const call = async <T>(path: string, init?: RequestInit): Promise<T> => {
  let response: Response;
  let answer: unknown;
  try {
    response = await fetch(path, {
      signal: AbortSignal.timeout(TIMEOUT_MS),
      ...init,
    });
    answer = await response.json();
  } catch {
    throw new UserError(
      "This site could not be reached. Check your connection and try again.",
    );
  }
  if (response.ok) return answer as T;
  const { error, retryAfterMs = 0 } = answer as ApiError;
  throw new UserError(
    retryAfterMs < WORTH_TELLING_MS
      ? error
      : `${error} Try again in ${formatDuration(retryAfterMs)}.`,
  );
};

export const appApi = {
  status: () => call<AppStatus>("/api/status"),
  faucet: (address: string) =>
    call<FaucetGrant>("/api/faucet", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ address }),
    }),
};
