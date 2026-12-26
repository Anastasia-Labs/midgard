import {
  deriveBridgedL1PolicyId,
  isPolicyIdHex,
} from "@al-ft/midgard-core/bridged-assets";

import {
  ProviderCapabilityError,
  ProviderHttpError,
  ProviderPayloadError,
} from "../core/errors.js";
import { isObject } from "./payload.validate-supported-script-languages.js";
import type { MidgardNodeTransport } from "./transport.js";

const BRIDGED_POLICIES_ENDPOINT = "/bridged-policies";
const BRIDGED_POLICIES_BATCH_LIMIT = 100;

export const parseBridgedPoliciesResponse = (
  payload: unknown,
  endpoint: string = BRIDGED_POLICIES_ENDPOINT,
): Readonly<Record<string, string>> => {
  const invalid = (detail: string) =>
    new ProviderPayloadError(
      endpoint,
      "Invalid /bridged-policies payload",
      detail,
    );
  if (!isObject(payload) || !isObject(payload.policies)) {
    throw invalid("expected { policies: Record<l2PolicyId, l1PolicyId> }");
  }
  const verified: Record<string, string> = {};
  for (const [l2PolicyId, rawL1PolicyId] of Object.entries(payload.policies)) {
    if (
      typeof rawL1PolicyId !== "string" ||
      !isPolicyIdHex(l2PolicyId) ||
      !isPolicyIdHex(rawL1PolicyId) ||
      rawL1PolicyId !== rawL1PolicyId.toLowerCase()
    ) {
      throw invalid(`invalid policy entry ${l2PolicyId}`);
    }
    if (deriveBridgedL1PolicyId(rawL1PolicyId) !== l2PolicyId) {
      throw invalid(
        `L1 policy ${rawL1PolicyId} does not derive bridged L2 policy ${l2PolicyId}`,
      );
    }
    verified[l2PolicyId] = rawL1PolicyId;
  }
  return verified;
};

export const fetchBridgedPolicies = async (
  transport: MidgardNodeTransport,
  l2PolicyIds: readonly string[],
): Promise<Readonly<Record<string, string>>> => {
  if (l2PolicyIds.length === 0) {
    return {};
  }
  const unique: string[] = [];
  const seen = new Set<string>();
  for (const policyId of l2PolicyIds) {
    const normalized = policyId.trim().toLowerCase();
    if (!isPolicyIdHex(normalized)) {
      throw new ProviderPayloadError(
        BRIDGED_POLICIES_ENDPOINT,
        "l2PolicyIds entries must be 28-byte hex strings",
        policyId,
      );
    }
    if (!seen.has(normalized)) {
      seen.add(normalized);
      unique.push(normalized);
    }
  }
  const verified: Record<string, string> = {};
  for (
    let offset = 0;
    offset < unique.length;
    offset += BRIDGED_POLICIES_BATCH_LIMIT
  ) {
    const chunk = unique.slice(offset, offset + BRIDGED_POLICIES_BATCH_LIMIT);
    const { response, payload } = await transport.requestJson(
      BRIDGED_POLICIES_ENDPOINT,
      undefined,
      { l2_policy_id: chunk.join(",") },
    );
    if (response.ok) {
      Object.assign(
        verified,
        parseBridgedPoliciesResponse(payload, BRIDGED_POLICIES_ENDPOINT),
      );
      continue;
    }
    if ([404, 405, 501].includes(response.status)) {
      throw new ProviderCapabilityError(
        BRIDGED_POLICIES_ENDPOINT,
        "GET /bridged-policies unavailable",
      );
    }
    throw new ProviderHttpError({
      endpoint: BRIDGED_POLICIES_ENDPOINT,
      statusCode: response.status,
      message: "GET /bridged-policies failed",
      detail: JSON.stringify(payload ?? null),
      retryable: response.status === 503 || response.status >= 500,
    });
  }
  return verified;
};
