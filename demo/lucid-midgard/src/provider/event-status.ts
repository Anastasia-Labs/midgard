import { parseEventBlockProofJson } from "@al-ft/midgard-core/mmr";

import {
  ProviderCapabilityError,
  ProviderHttpError,
  ProviderPayloadError,
} from "../core/errors.js";
import type { MidgardHeadLevel } from "../core/index.js";
import { isObject } from "./payload.validate-supported-script-languages.js";
import type { MidgardNodeTransport } from "./transport.js";
import type {
  MidgardDepositStatus,
  MidgardEventBlockProof,
  MidgardEventMembershipProof,
  MidgardWithdrawalStatus,
} from "./types.js";

const WITHDRAWAL_STATUS_ENDPOINT = "/withdrawal-status";
const DEPOSIT_STATUS_ENDPOINT = "/deposit-status";

const isLowerHex = (value: unknown): value is string =>
  typeof value === "string" &&
  value.length > 0 &&
  value.length % 2 === 0 &&
  /^[0-9a-f]+$/u.test(value);

const isFixedLowerHex = (value: unknown, bytes: number): value is string =>
  typeof value === "string" &&
  value.length === bytes * 2 &&
  /^[0-9a-f]+$/u.test(value);

const isHeadLevel = (value: unknown): value is MidgardHeadLevel =>
  value === "soft" ||
  value === "landed" ||
  value === "safe" ||
  value === "merged" ||
  value === "final";

const parseMembership = (
  raw: unknown,
  endpoint: string,
): MidgardEventMembershipProof | null => {
  if (raw === null || raw === undefined) return null;
  if (!isObject(raw)) {
    throw new ProviderPayloadError(
      endpoint,
      `Invalid ${endpoint} payload`,
      "membership must be an object or null",
    );
  }
  const { phasRoot, count, proofCbor } = raw;
  if (
    !isFixedLowerHex(phasRoot, 32) ||
    typeof count !== "string" ||
    !/^[1-9][0-9]*$/u.test(count) ||
    !isLowerHex(proofCbor)
  ) {
    throw new ProviderPayloadError(
      endpoint,
      `Invalid ${endpoint} payload`,
      "membership requires 32-byte phasRoot, positive decimal count, and hex proofCbor",
    );
  }
  return {
    phasRoot,
    count: BigInt(count),
    proofCbor,
  };
};

const parseEventBlockProof = (
  raw: unknown,
  endpoint: string,
): MidgardEventBlockProof | null => {
  if (raw === null || raw === undefined) return null;
  try {
    return parseEventBlockProofJson(raw, "mmrProof");
  } catch (cause) {
    throw new ProviderPayloadError(
      endpoint,
      `Invalid ${endpoint} payload`,
      cause instanceof Error ? cause.message : String(cause),
    );
  }
};

const normalizeEventIdHex = (eventIdHex: string, endpoint: string): string => {
  const normalized = eventIdHex.trim().toLowerCase();
  if (!isLowerHex(normalized)) {
    throw new ProviderPayloadError(
      endpoint,
      "eventId must be non-empty even-length hex",
      eventIdHex,
    );
  }
  return normalized;
};

const parseWithdrawalStatusResponse = (
  payload: unknown,
  expectedEventId: string,
  endpoint: string = WITHDRAWAL_STATUS_ENDPOINT,
): MidgardWithdrawalStatus => {
  const invalid = (detail: string) =>
    new ProviderPayloadError(endpoint, `Invalid ${endpoint} payload`, detail);
  if (!isObject(payload)) throw invalid("expected JSON object");
  if (payload.eventId !== expectedEventId) {
    throw invalid(
      `eventId mismatch: expected=${expectedEventId} actual=${String(payload.eventId)}`,
    );
  }
  const status = payload.status;
  if (
    status !== "awaiting" &&
    status !== "projected" &&
    status !== "settled" &&
    status !== "refunded"
  ) {
    throw invalid(`unexpected status ${String(status)}`);
  }
  const headerHash = payload.headerHash ?? null;
  if (headerHash !== null && !isFixedLowerHex(headerHash, 28)) {
    throw invalid("headerHash must be 28-byte lowercase hex or null");
  }
  const withdrawalsRoot = payload.withdrawalsRoot ?? null;
  if (withdrawalsRoot !== null && !isFixedLowerHex(withdrawalsRoot, 32)) {
    throw invalid("withdrawalsRoot must be 32-byte lowercase hex or null");
  }
  const cardanoTxHash = payload.cardanoTxHash ?? null;
  if (cardanoTxHash !== null && !isFixedLowerHex(cardanoTxHash, 32)) {
    throw invalid("cardanoTxHash must be 32-byte lowercase hex or null");
  }
  const inclusionTime = payload.inclusionTime ?? null;
  if (inclusionTime !== null && typeof inclusionTime !== "string") {
    throw invalid("inclusionTime must be ISO string or null");
  }
  const retiredReason = payload.retiredReason ?? null;
  if (
    retiredReason !== null &&
    retiredReason !== "settled" &&
    retiredReason !== "refunded"
  ) {
    throw invalid(`unexpected retiredReason ${JSON.stringify(retiredReason)}`);
  }
  const withdrawalInfoCbor = payload.withdrawalInfoCbor ?? null;
  if (withdrawalInfoCbor !== null && !isLowerHex(withdrawalInfoCbor)) {
    throw invalid("withdrawalInfoCbor must be hex or null");
  }
  const validity = payload.validity ?? null;
  if (validity !== null && typeof validity !== "string") {
    throw invalid("validity must be string or null");
  }
  const validityCbor = payload.validityCbor ?? null;
  if (validityCbor !== null && !isLowerHex(validityCbor)) {
    throw invalid("validityCbor must be hex or null");
  }
  const headLevel = payload.headLevel;
  if (headLevel !== undefined && !isHeadLevel(headLevel)) {
    throw invalid(`invalid headLevel ${JSON.stringify(headLevel)}`);
  }
  return {
    eventId: expectedEventId,
    status,
    cardanoTxHash,
    inclusionTime,
    retiredReason,
    headerHash,
    withdrawalsRoot,
    ...(headLevel === undefined ? {} : { headLevel }),
    withdrawalInfoCbor,
    validity,
    validityCbor,
    membership: parseMembership(payload.membership, endpoint),
    mmrProof: parseEventBlockProof(payload.mmrProof, endpoint),
  };
};

const parseDepositStatusResponse = (
  payload: unknown,
  expectedEventId: string,
  endpoint: string = DEPOSIT_STATUS_ENDPOINT,
): MidgardDepositStatus => {
  const invalid = (detail: string) =>
    new ProviderPayloadError(endpoint, `Invalid ${endpoint} payload`, detail);
  if (!isObject(payload)) throw invalid("expected JSON object");
  if (payload.eventId !== expectedEventId) {
    throw invalid(
      `eventId mismatch: expected=${expectedEventId} actual=${String(payload.eventId)}`,
    );
  }
  const status = payload.status;
  if (
    status !== "awaiting" &&
    status !== "projected" &&
    status !== "consumed"
  ) {
    throw invalid(`unexpected status ${String(status)}`);
  }
  const eventInfo = payload.eventInfo ?? null;
  if (eventInfo !== null && !isLowerHex(eventInfo)) {
    throw invalid("eventInfo must be hex or null");
  }
  const cardanoTxHash = payload.cardanoTxHash ?? null;
  if (cardanoTxHash !== null && !isFixedLowerHex(cardanoTxHash, 32)) {
    throw invalid("cardanoTxHash must be 32-byte lowercase hex or null");
  }
  const inclusionTime = payload.inclusionTime ?? null;
  if (inclusionTime !== null && typeof inclusionTime !== "string") {
    throw invalid("inclusionTime must be string or null");
  }
  const projectedHeaderHash = payload.projectedHeaderHash ?? null;
  if (
    projectedHeaderHash !== null &&
    !isFixedLowerHex(projectedHeaderHash, 28)
  ) {
    throw invalid("projectedHeaderHash must be 28-byte lowercase hex or null");
  }
  const depositsRoot = payload.depositsRoot ?? null;
  if (depositsRoot !== null && !isFixedLowerHex(depositsRoot, 32)) {
    throw invalid("depositsRoot must be 32-byte lowercase hex or null");
  }
  const headLevel = payload.headLevel;
  if (headLevel !== undefined && !isHeadLevel(headLevel)) {
    throw invalid(`invalid headLevel ${JSON.stringify(headLevel)}`);
  }
  return {
    eventId: expectedEventId,
    eventInfo,
    status,
    cardanoTxHash,
    inclusionTime,
    projectedHeaderHash,
    depositsRoot,
    ...(headLevel === undefined ? {} : { headLevel }),
  };
};

const fetchEventStatus = async <T>(
  transport: MidgardNodeTransport,
  endpoint: string,
  queryParam: "event_id" | "eventId",
  eventIdHex: string,
  parse: (payload: unknown, expectedEventId: string, endpoint: string) => T,
): Promise<T | undefined> => {
  const normalized = normalizeEventIdHex(eventIdHex, endpoint);
  const { response, payload } = await transport.requestJson(
    endpoint,
    undefined,
    { [queryParam]: normalized },
  );
  if (response.status === 404) return undefined;
  if (response.ok) return parse(payload, normalized, endpoint);
  if (response.status === 405 || response.status === 501) {
    throw new ProviderCapabilityError(endpoint, `GET ${endpoint} unavailable`);
  }
  throw new ProviderHttpError({
    endpoint,
    statusCode: response.status,
    message: `GET ${endpoint} failed`,
    detail: JSON.stringify(payload ?? null),
    retryable: response.status === 503 || response.status >= 500,
  });
};

export const fetchWithdrawalStatus = (
  transport: MidgardNodeTransport,
  eventIdHex: string,
): Promise<MidgardWithdrawalStatus | undefined> =>
  fetchEventStatus(
    transport,
    WITHDRAWAL_STATUS_ENDPOINT,
    "event_id",
    eventIdHex,
    parseWithdrawalStatusResponse,
  );

export const fetchDepositStatus = (
  transport: MidgardNodeTransport,
  eventIdHex: string,
): Promise<MidgardDepositStatus | undefined> =>
  fetchEventStatus(
    transport,
    DEPOSIT_STATUS_ENDPOINT,
    "eventId",
    eventIdHex,
    parseDepositStatusResponse,
  );
