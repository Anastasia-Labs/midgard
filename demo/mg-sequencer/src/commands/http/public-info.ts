import { HttpServerResponse } from "@effect/platform";
import { Effect } from "effect";

import { NodeConfig } from "../../services/index.js";
import { Lucid } from "../../services/lucid.js";
import { ContractDeploymentIdentity } from "../../services/midgard-contracts.make-midgard-contract-runtime.js";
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
  const response = yield* Effect.try({
    try: () =>
      ProtocolInfoCommand.encodeProtocolInfo({
        nodeConfig,
        currentSlot: lucid.api.currentSlot(),
        hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
        consensusProfile: deploymentIdentity.consensusProfile,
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
