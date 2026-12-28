import { readProtocolParams } from "@al-ft/midgard-sdk/core";
import { HttpServerResponse } from "@effect/platform";
import { Effect } from "effect";

import { NodeConfig } from "../../services/index.js";
import { Lucid } from "../../services/lucid.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../../services/midgard-contracts.make-midgard-contract-runtime.js";
import { internalError500 } from "../listen-response.js";
import * as ProtocolInfoCommand from "../protocol-info.js";

/**
 * `GET /protocol-info`: returns stable public facts needed by external
 * Midgard transaction builders.
 */
export const getProtocolInfoHandler = Effect.gen(function* () {
  const nodeConfig = yield* NodeConfig;
  const lucid = yield* Lucid;
  const deploymentIdentity = yield* ContractDeploymentIdentity;
  const contracts = yield* MidgardContracts;
  const { minFeeA, minFeeB } = yield* Effect.tryPromise(() =>
    readProtocolParams(lucid.api, contracts.protocolParams.policyId),
  );
  const response = yield* Effect.try({
    try: () =>
      ProtocolInfoCommand.encodeProtocolInfo({
        nodeConfig: { ...nodeConfig, MIN_FEE_A: minFeeA, MIN_FEE_B: minFeeB },
        currentSlot: lucid.api.currentSlot(),
        hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
      }),
    catch: (error) => error,
  });
  return yield* HttpServerResponse.json(response);
}).pipe(Effect.catchAll(() => internalError500));

/**
 * `GET /healthz`: liveness endpoint that only confirms the server is running.
 */
export const getHealthHandler = Effect.gen(function* () {
  return yield* HttpServerResponse.json({
    status: "ok",
    now: new Date().toISOString(),
  });
}).pipe(Effect.catchTag("HttpBodyError", () => internalError500));
