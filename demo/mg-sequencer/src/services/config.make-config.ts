import { resolveL1ViewFatalMs } from "@al-ft/midgard-core";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import { Config, Context, Data, Effect, Layer, Option } from "effect";

import {
  daBlobStoreConfig,
  daHardeningConfig,
} from "../da/hardening-config.js";
import {
  commitConfig,
  resolveWaitBetweenBlockCommitmentMs,
} from "./config.commit.js";
import { databaseConfig } from "./config.database.js";
import { deploymentConfig } from "./config.deployment.js";
import { ingressConfig } from "./config.ingress.js";
import { l1Config } from "./config.l1.js";
import { mpfConfig } from "./config.mpf.js";
import {
  resolveMinFeeCoefficients,
  validationConfig,
} from "./config.validation.js";

/**
 * The node's settings, one table per concern. Each table reads, defaults and
 * checks its own settings; a setting resolved from another table's is
 * resolved here.
 */
const nodeConfig = Config.all([
  deploymentConfig,
  l1Config,
  validationConfig,
  ingressConfig,
  databaseConfig,
  commitConfig,
  mpfConfig,
  daHardeningConfig,
  daBlobStoreConfig,
]).pipe(
  Config.mapAttempt(
    ([
      deployment,
      l1,
      validation,
      ingress,
      database,
      commit,
      mpf,
      da,
      daBlobStore,
    ]) => {
      return {
        ...deployment,
        ...l1,
        L1_VIEW_FATAL_MS: resolveL1ViewFatalMs({
          value: Option.getOrUndefined(l1.L1_VIEW_FATAL_MS),
          defaultMs: 600_000,
          pollIntervalMs: database.WAIT_BETWEEN_RETENTION_SWEEPS,
          fieldName: "L1_VIEW_FATAL_MS",
        }),
        ...validation,
        ...resolveMinFeeCoefficients({
          minFeeA: validation.MIN_FEE_A,
          minFeeB: validation.MIN_FEE_B,
          profileName: deployment.DEPLOYMENT_PROFILE_NAME,
        }),
        ...ingress,
        ...database,
        ...commit,
        WAIT_BETWEEN_BLOCK_COMMITMENT: resolveWaitBetweenBlockCommitmentMs({
          configured: Option.getOrUndefined(
            commit.WAIT_BETWEEN_BLOCK_COMMITMENT,
          ),
          profileName: deployment.DEPLOYMENT_PROFILE_NAME,
        }),
        ...mpf,
        ...da,
        ...daBlobStore,
      };
    },
  ),
);

/** Fully-decoded runtime configuration required by the node. */
export type NodeConfigDep = Config.Config.Success<typeof nodeConfig>;

/**
 * Loads and normalizes the node's runtime configuration from environment
 * variables. A setting out of range refuses startup.
 */
export const makeConfig: Effect.Effect<NodeConfigDep> =
  Effect.orDie(nodeConfig);

/**
 * Effect service carrying the decoded node configuration.
 */
export class NodeConfig extends Context.Tag("NodeConfig")<
  NodeConfig,
  NodeConfigDep
>() {
  static readonly layer = Layer.effect(NodeConfig, makeConfig);
}

/**
 * Tagged configuration error enriched with the relevant field/value pairs.
 */
export class ConfigError extends Data.TaggedError("ConfigError")<
  SDKCore.GenericErrorFields & {
    readonly fieldsAndValues: [string, string][];
  }
> {}
