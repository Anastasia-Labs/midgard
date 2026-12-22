/** This site's own API: preparing and sending Cardano transactions. */
import {
  type ApiError,
  type AppStatus,
  type BuiltTransaction,
  type DepositRequest,
  type FaucetGrant,
  type FaucetRequest,
  type SubmitRequest,
  type WithdrawalRequest,
} from "../shared/api.js";
import { NoAnswerError, UserError } from "./user-error.js";

const TIMEOUT_MS = 60_000;

const call = async <T>(path: string, body?: unknown): Promise<T> => {
  let response: Response;
  let answer: unknown;
  try {
    response = await fetch(path, {
      signal: AbortSignal.timeout(TIMEOUT_MS),
      ...(body === undefined
        ? {}
        : {
            method: "POST",
            headers: { "Content-Type": "application/json" },
            body: JSON.stringify(body),
          }),
    });
    answer = await response.json();
  } catch {
    throw new NoAnswerError(
      "This site could not be reached. Check your connection and try again.",
    );
  }
  if (response.ok) return answer as T;
  const { error, retryAfterMs } = answer as ApiError;
  throw response.status >= 500 && retryAfterMs === undefined
    ? new NoAnswerError(error)
    : new UserError(error, retryAfterMs);
};

export const appApi = {
  status: () => call<AppStatus>("/api/status"),
  buildDeposit: (request: DepositRequest) =>
    call<BuiltTransaction>("/api/deposit", request),
  buildWithdrawal: (request: WithdrawalRequest) =>
    call<BuiltTransaction>("/api/withdrawal", request),
  submit: (request: SubmitRequest) =>
    call<{ readonly txHash: string }>("/api/submit", request),
  faucet: (request: FaucetRequest) => call<FaucetGrant>("/api/faucet", request),
};
