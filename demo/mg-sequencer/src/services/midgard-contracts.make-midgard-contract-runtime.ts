import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";
import path from "node:path";

import {
  type DeploymentManifestDaScheme,
  deploymentManifestHubOraclePolicyId,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { type L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type * as SDK from "@al-ft/midgard-sdk/core";
import { Effect, Layer } from "effect";

import { resolveLucidSlotMapping } from "../custom-slot-mapping.js";
import { resolveHousekeepingRetentionDays } from "../database/retention-policy.js";
import {
  defaultDeploymentRunStatePath,
  loadDeploymentRunState,
} from "../e2e/run-state.parse-deployment-run-state.js";
import { disputeBondLovelaceFromEnvironment } from "../environment.js";
import { ConfigError, NodeConfig, type NodeConfigDep } from "./config.js";
import {
  asStartupConfigError,
  FollowerL1ChainParametersLive,
  L1ChainParameters,
} from "./l1-adapter.js";
import { assertDeploymentManifestMatchesConfig } from "./midgard-contracts.assert-deployment-manifest-matches-config.js";
import {
  type HubOracleOneShotOutRef,
  type RealContractDeploymentParameters,
} from "./midgard-contracts.build-real-hub-oracle-validator.js";
import {
  availabilityParametersFromExplicitEnvironment,
  derivedDeploymentL1SlotConfig,
  eventHistoryBoundsFromExplicitEnvironment,
  eventHistoryProtectionDurationFromExplicitEnvironment,
  loadReferenceScriptAuthValidator,
  type MidgardContractRuntimeValue,
  readConfiguredDeploymentManifest,
} from "./midgard-contracts.load-reference-script-auth-validator.js";
import { midgardContractsFromDeploymentManifest } from "./midgard-contracts.midgard-contracts-from-deployment-manifest.js";
import { withRealStateQueueAndOperatorContracts } from "./midgard-contracts.with-real-state-queue-and-operator-contracts.js";
import {
  L1_SLOT_CONFIG_MISMATCH,
  startupStepFailed,
} from "./startup-waiting.js";

/** The startup step a derived bundle's slot mapping is read under. */
const DERIVED_L1_SLOT_MAPPING_STEP = "derived_l1_slot_mapping";

/**
 * Resolves the explicit environment parameters required to derive a fresh
 * deployment's real contracts for `daScheme`. `celestia-v1` omits the
 * committee availability-challenge environment variables and reads only
 * `disputeBondLovelaceFromEnvironment()`.
 */
export const derivedRealContractDeploymentParametersFromEnvironment = ({
  daScheme,
  referenceScriptAuth,
  l1SlotConfig,
  celestiaAuthorityKeyHash,
}: {
  readonly daScheme: DeploymentManifestDaScheme;
  readonly referenceScriptAuth: SDK.MintingValidator;
  readonly l1SlotConfig: L1SlotConfig;
  readonly celestiaAuthorityKeyHash?: string;
}): RealContractDeploymentParameters => {
  const base = {
    referenceScriptAuth,
    eventHistoryBounds: eventHistoryBoundsFromExplicitEnvironment(),
    eventHistoryProtectionDurationMs:
      eventHistoryProtectionDurationFromExplicitEnvironment(),
    l1SlotConfig,
  };
  if (daScheme === "celestia-v1") {
    const authority = (celestiaAuthorityKeyHash ?? "").trim().toLowerCase();
    if (authority.length === 0) {
      throw new Error(
        "Set MIDGARD_CELESTIA_AUTHORITY_KEY_HASH or MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE for celestia-v1",
      );
    }
    return {
      ...base,
      daScheme: "celestia-v1",
      disputeBondLovelace: disputeBondLovelaceFromEnvironment(),
      celestiaAuthorityKeyHash: authority,
    };
  }
  return {
    ...base,
    daScheme: "committee-v1",
    availabilityChallengeParameters:
      availabilityParametersFromExplicitEnvironment(),
  };
};

/**
 * A derived bundle's slot mapping, a keyed chain-parameter read: the
 * `L1ChainParameters` the process provides is opened for this one read and
 * closed (a role's is a node-ledger query with no store).
 * A transient L1 read failure is waited out under `l1_slot_mapping_pending`
 * for at most the L1 node budget (`resolveLucidSlotMapping`); past it the
 * step fails as exhausted, so `listen` exits non-zero and its supervisor's
 * restart is the backoff. A named network whose ledger reports a mapping
 * other than its static one fails the step under `l1_slot_config_mismatch`,
 * which no restart repairs, so `listen` holds unready. Each failure is a
 * `ConfigError` over the step's `StartupStepFailedError`.
 */
const readDerivedL1SlotConfig = (
  nodeConfig: NodeConfigDep,
): Effect.Effect<L1SlotConfig, ConfigError, L1ChainParameters> =>
  Effect.scoped(
    Effect.gen(function* () {
      const access = yield* (yield* L1ChainParameters).open(nodeConfig);
      const ledger = yield* resolveLucidSlotMapping({
        read: access.slotConfig,
      }).pipe(
        Effect.mapError(
          (cause) =>
            new ConfigError({
              message:
                "Failed to read the derived contract bundle's L1 slot mapping",
              cause,
              fieldsAndValues: [["NETWORK", nodeConfig.NETWORK]],
            }),
        ),
      );
      return yield* Effect.try({
        try: () => derivedDeploymentL1SlotConfig(nodeConfig.NETWORK, ledger),
        catch: (cause) =>
          asStartupConfigError(nodeConfig.NETWORK)(
            startupStepFailed({
              step: DERIVED_L1_SLOT_MAPPING_STEP,
              reason: L1_SLOT_CONFIG_MISMATCH,
              cause,
            }),
          ),
      });
    }),
  );

/**
 * Resolves the production validator bundle from node configuration.
 *
 * The effect fails fast if the one-shot hub-oracle parameters are missing so a
 * node cannot boot into an ambiguous real-contract configuration. A finalized
 * manifest carries its slot mapping and never opens L1; a derived bundle
 * reads it as a keyed chain parameter (`readDerivedL1SlotConfig`), the one failure
 * this service reports as a `ConfigError` rather than a defect.
 */
const makeMidgardContractRuntime = Effect.gen(function* () {
  const nodeConfig = yield* NodeConfig;
  const configuredManifest = yield* Effect.try({
    try: () => readConfiguredDeploymentManifest(),
    catch: (cause) =>
      new Error(
        `Failed to read configured deployment manifest: ${formatUnknownError(
          cause,
        )}`,
      ),
  });
  if (configuredManifest !== undefined) {
    yield* Effect.try({
      try: () =>
        assertDeploymentManifestMatchesConfig(
          configuredManifest.manifest,
          configuredManifest.path,
          nodeConfig,
        ),
      catch: (cause) =>
        new Error(
          `Configured deployment manifest cannot be used as contract source: ${formatUnknownError(
            cause,
          )}`,
        ),
    });
    const manifestContracts = yield* Effect.try({
      try: () =>
        midgardContractsFromDeploymentManifest(
          nodeConfig.NETWORK,
          configuredManifest.manifest,
          configuredManifest.path,
        ),
      catch: (cause) =>
        new Error(
          `Failed to derive contracts from configured deployment manifest: ${formatUnknownError(
            cause,
          )}`,
        ),
    });
    const runStatePath = defaultDeploymentRunStatePath();
    const runState = yield* Effect.tryPromise({
      try: () => loadDeploymentRunState(runStatePath),
      catch: (cause) =>
        new Error(
          `Failed to inspect deployment run state at ${runStatePath}: ${formatUnknownError(
            cause,
          )}`,
        ),
    });
    if (runState !== null) {
      yield* Effect.try({
        try: () => {
          const expectedManifestSha256 = createHash("sha256")
            .update(readFileSync(configuredManifest.path))
            .digest("hex");
          if (
            runState.identity.manifestSha256 !== expectedManifestSha256 ||
            runState.identity.manifestPath === undefined ||
            path.resolve(runState.identity.manifestPath) !==
              path.resolve(configuredManifest.path)
          ) {
            throw new Error(
              `deployment run-state manifest binding does not match configured manifest path/hash`,
            );
          }
        },
        catch: (cause) =>
          new Error(
            `Configured deployment manifest cannot use run state ${runStatePath}: ${formatUnknownError(
              cause,
            )}`,
          ),
      });
    }
    const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(
      configuredManifest.manifest,
    );
    yield* Effect.logInfo(
      `🔐 Contract source selected: deployment-manifest path=${configuredManifest.path},hubOraclePolicyId=${hubOraclePolicyId}`,
    );
    const runtime: MidgardContractRuntimeValue = {
      contracts: manifestContracts,
      identity: {
        kind: "manifest",
        hubOraclePolicyId,
        path: configuredManifest.path,
        l1Finality: configuredManifest.manifest.l1Finality,
        manifest: configuredManifest.manifest,
      },
    };
    return runtime;
  }
  // Without a manifest the compiled bundle owns the transport window. Refuse
  // an invalid explicit override now, before a sweep would disable pruning.
  yield* Effect.try({
    try: () =>
      resolveHousekeepingRetentionDays({
        configured: nodeConfig.RETENTION_DAYS,
        manifestRetentionDays: undefined,
      }),
    catch: (cause) =>
      new Error(
        `Derived contract bundle cannot use housekeeping retention: ${formatUnknownError(cause)}`,
      ),
  });
  const oneShotOutRef: HubOracleOneShotOutRef = {
    txHash: nodeConfig.HUB_ORACLE_ONE_SHOT_TX_HASH,
    outputIndex: nodeConfig.HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX,
  };
  const referenceScriptAuth = yield* loadReferenceScriptAuthValidator();
  const l1SlotConfig = yield* readDerivedL1SlotConfig(nodeConfig);
  const daScheme = nodeConfig.MIDGARD_DA_SCHEME ?? "committee-v1";
  const resolvedContracts = yield* withRealStateQueueAndOperatorContracts(
    nodeConfig.NETWORK,
    oneShotOutRef,
    derivedRealContractDeploymentParametersFromEnvironment({
      daScheme,
      referenceScriptAuth,
      l1SlotConfig,
      celestiaAuthorityKeyHash: nodeConfig.MIDGARD_CELESTIA_AUTHORITY_KEY_HASH,
    }),
  );
  yield* Effect.logInfo(
    daScheme === "celestia-v1"
      ? "🔐 Contract source selected: da_scheme=celestia-v1, state_queue=real, da_verifier=real(celestia), hub_oracle=real, deposit=real, tx_order=real, withdrawal=real, settlement=real, reserve=real, payout=real, registered_operators=real, active_operators=real, retired_operators=real, scheduler=real, fraud_proofs.all_registered_chains=real"
      : "🔐 Contract source selected: da_scheme=committee-v1, state_queue=real, da_verifier=real(committee), da_params_governor=real, da_bond_pool=real, hub_oracle=real, deposit=real, tx_order=real, withdrawal=real, settlement=real, reserve=real, payout=real, registered_operators=real, active_operators=real, retired_operators=real, scheduler=real, fraud_proofs.all_registered_chains=real",
  );
  const runtime: MidgardContractRuntimeValue = {
    contracts: resolvedContracts,
    identity: {
      kind: "derived",
      l1SlotConfig,
    },
  };
  return runtime;
}).pipe(
  // The L1 slot mapping read fails as a named startup step; every other
  // refusal here is a configuration defect.
  Effect.catchAll((error) =>
    error instanceof ConfigError ? Effect.fail(error) : Effect.die(error),
  ),
);

class MidgardContractRuntime extends Effect.Service<MidgardContractRuntime>()(
  "MidgardContractRuntime",
  {
    effect: makeMidgardContractRuntime,
    dependencies: [NodeConfig.layer],
  },
) {}

/**
 * Service providing the validator bundle used by the node.
 */
export class MidgardContracts extends Effect.Service<MidgardContracts>()(
  "MidgardContracts",
  {
    effect: Effect.map(MidgardContractRuntime, ({ contracts }) => contracts),
    dependencies: [MidgardContractRuntime.Default],
  },
) {}

/** Identity of the exact contract source selected by {@link MidgardContracts}. */
export class ContractDeploymentIdentity extends Effect.Service<ContractDeploymentIdentity>()(
  "ContractDeploymentIdentity",
  {
    effect: Effect.map(MidgardContractRuntime, ({ identity }) => identity),
    dependencies: [MidgardContractRuntime.Default],
  },
) {}

/**
 * Shared layer so contract bytes and their deployment identity resolve once.
 * It requires `L1ChainParameters`, which a derived bundle reads its slot
 * mapping through (never the node's index, which is built from these
 * contracts): a role provides `FollowerMidgardContractServices`, a command
 * `ToolMidgardContractServices` (`../commands/l1-tool-adapter.ts`).
 */
export const MidgardContractServices = Layer.merge(
  MidgardContracts.Default,
  ContractDeploymentIdentity.Default,
);

/** The contract services of a role process: a derived bundle's slot
 * mapping read from the local node's ledger. */
export const FollowerMidgardContractServices = MidgardContractServices.pipe(
  Layer.provide(FollowerL1ChainParametersLive),
);
