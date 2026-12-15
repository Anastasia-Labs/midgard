import { runDaZstdStartupSelfTest } from "@al-ft/midgard-core/da-compression";
import { resolveCelestiaEnvConfig } from "@al-ft/midgard-da";
import { requireCommitteeMidgardValidators } from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import { DatabaseInitializationError } from "../services/database.js";
import { NodeConfig } from "../services/index.js";
import { Lucid } from "../services/lucid.js";
import type { ContractDeploymentIdentityValue } from "../services/midgard-contracts.load-reference-script-auth-validator.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { resolveSequencerDaPublisher } from "./da-backend.js";
import { fetchDaParamsUtxo } from "./da-params.js";
import { daBlobStoreRoot } from "./hardening-config.js";
import { loadDaProducerPublicationManifestFromEnv } from "./libp2p-producer.parse-da-producer-publication-manifest.js";
export const assertDaThresholdCompatible = (
  transportThreshold: number,
  onChainThreshold: bigint,
): void => {
  if (BigInt(transportThreshold) < onChainThreshold) {
    throw new DatabaseInitializationError({
      message:
        "DA transport threshold is lower than the on-chain attestation threshold",
      cause: `transport_threshold=${transportThreshold.toString()},on_chain_da_threshold=${onChainThreshold.toString()}`,
    });
  }
};

export const assertDaDeploymentIdentityCompatible = (
  daDeploymentFingerprint: string,
  contractIdentity: ContractDeploymentIdentityValue,
): void => {
  if (
    contractIdentity.kind !== "manifest" ||
    contractIdentity.hubOraclePolicyId === undefined
  ) {
    throw new DatabaseInitializationError({
      message:
        "DA publication requires a verified deployment-manifest contract source",
      cause: "selected contract source has no deployment manifest identity",
    });
  }
  if (daDeploymentFingerprint !== contractIdentity.hubOraclePolicyId) {
    throw new DatabaseInitializationError({
      message: "DA and contract deployment manifest identities do not match",
      cause: `da_deployment_fingerprint=${daDeploymentFingerprint},contract_hub_oracle_policy_id=${contractIdentity.hubOraclePolicyId}`,
    });
  }
};

/** The advertised history window is exactly the verified deployment promise. */
const assertDaRetentionCompatible = (
  runtimeRetentionDays: number,
  identity: ContractDeploymentIdentityValue,
): void => {
  const declared =
    identity.manifest?.da.scheme === "committee-v1"
      ? identity.manifest.da.transportProfile.retentionDays
      : undefined;
  if (declared === undefined || runtimeRetentionDays !== declared)
    throw new DatabaseInitializationError({
      message:
        "DA runtime retention does not match the verified deployment manifest",
      cause: `runtime_retention_days=${String(runtimeRetentionDays)},manifest_retention_days=${String(declared)}`,
    });
};

export type DaHardeningStartupPreflight =
  | {
      readonly scheme: "committee-v1";
      readonly manifest: Awaited<
        ReturnType<typeof loadDaProducerPublicationManifestFromEnv>
      >;
    }
  | {
      readonly scheme: "celestia-v1";
    };

/** Performs every local fail-closed check before startup may touch L1. */
export const prepareDaHardeningStartup = Effect.gen(function* () {
  const config = yield* NodeConfig;
  yield* Effect.try({
    try: () => daBlobStoreRoot(config),
    catch: (cause) =>
      new DatabaseInitializationError({
        message: "DA blob storage is not configured",
        cause,
      }),
  });
  yield* Effect.tryPromise({
    try: runDaZstdStartupSelfTest,
    catch: (cause) =>
      new DatabaseInitializationError({
        message:
          "DA zstd startup capability assertion failed; Node.js >=22.15.0 is required",
        cause,
      }),
  });
  const contractIdentity = yield* ContractDeploymentIdentity;
  if (contractIdentity.manifest?.da.scheme === "celestia-v1") {
    yield* Effect.try({
      try: () => resolveCelestiaEnvConfig(process.env, { role: "publish" }),
      catch: (cause) =>
        new DatabaseInitializationError({
          message:
            cause instanceof Error
              ? cause.message
              : "Invalid celestia-v1 DA configuration during startup preflight",
          cause,
        }),
    });
    return {
      scheme: "celestia-v1",
    } satisfies DaHardeningStartupPreflight;
  }
  const manifest = yield* Effect.tryPromise({
    try: () => loadDaProducerPublicationManifestFromEnv(),
    catch: (cause) =>
      new DatabaseInitializationError({
        message: "Failed to load DA manifest for startup threshold assertion",
        cause,
      }),
  });
  yield* Effect.try({
    try: () =>
      assertDaDeploymentIdentityCompatible(
        manifest.deploymentFingerprint,
        contractIdentity,
      ),
    catch: (cause) => cause as DatabaseInitializationError,
  });
  yield* Effect.try({
    try: () =>
      assertDaRetentionCompatible(manifest.retentionDays, contractIdentity),
    catch: (cause) => cause as DatabaseInitializationError,
  });
  return {
    scheme: "committee-v1",
    manifest,
  } satisfies DaHardeningStartupPreflight;
});

/**
 * Runs provider-backed DA checks using the manifest retained by preflight.
 * Its DA params read goes through the follower: run it once the follower
 * has a cursor (`runDaIdentityGatedStartupSequence`).
 */
export const assertDaHardeningProviderStartup = (
  preflight: DaHardeningStartupPreflight,
) =>
  Effect.gen(function* () {
    const lucid = yield* Lucid;
    const contracts = yield* MidgardContracts;
    if (preflight.scheme === "celestia-v1") {
      const deploymentIdentity = yield* ContractDeploymentIdentity;
      const report = yield* Effect.tryPromise({
        try: async () => {
          const publisher = await resolveSequencerDaPublisher({
            contracts,
            deploymentIdentity,
            lucid: lucid.api,
          });
          return publisher.preflight();
        },
        catch: (cause) =>
          new DatabaseInitializationError({
            message: "Failed to run celestia-v1 DA preflight during startup",
            cause,
          }),
      });
      if (!report.ok) {
        return yield* Effect.fail(
          new DatabaseInitializationError({
            message: `celestia-v1 DA preflight failed during startup: ${report.detail}`,
            cause: report,
          }),
        );
      }
      return;
    }
    const { manifest } = preflight;
    const committeeContracts = yield* Effect.try({
      try: () => requireCommitteeMidgardValidators(contracts),
      catch: (cause) =>
        new DatabaseInitializationError({
          message: "committee-v1 DA startup requires committee validators",
          cause,
        }),
    });
    const daParams = yield* fetchDaParamsUtxo(
      lucid.api,
      committeeContracts,
    ).pipe(
      Effect.mapError(
        (cause) =>
          new DatabaseInitializationError({
            message: "Failed to read on-chain DA threshold during startup",
            cause,
          }),
      ),
    );
    yield* Effect.try({
      try: () =>
        assertDaThresholdCompatible(
          manifest.threshold,
          daParams.datum.da_threshold,
        ),
      catch: (cause) => cause as DatabaseInitializationError,
    });
  });

/**
 * The node's startup order around its DA checks: the local DA identity
 * preflight first, so nothing below runs under another deployment's
 * identity; then the database and protocol initialization; then following
 * L1 (`followL1`: the follower started and caught up with the node's tip);
 * then the provider assertions, with what the preflight returned. It
 * returns what `followL1` returned.
 *
 * The provider assertions read the on-chain DA threshold through the node's
 * L1 reader, which answers a protocol address only from the follower's facts
 * (`follower:not_initialized` before its first cursor). Nothing before
 * `followL1` reads L1 through the follower, so a node on a fresh database
 * starts. While `followL1` runs, the follower's intent stage (S6) may resend
 * transactions an earlier run journaled before the assertions pass: a resend
 * publishes nothing to DA. DA publication, block production and every other
 * duty start only after this sequence.
 */
export const runDaIdentityGatedStartupSequence = <
  P,
  F,
  E1,
  R1,
  E2,
  R2,
  E3,
  R3,
  E4,
  R4,
  E5,
  R5,
>({
  localPreflight,
  initializeDatabase,
  initializeProtocol,
  followL1,
  providerAssertions,
}: {
  readonly localPreflight: Effect.Effect<P, E1, R1>;
  readonly initializeDatabase: Effect.Effect<void, E2, R2>;
  readonly initializeProtocol: Effect.Effect<void, E3, R3>;
  readonly followL1: Effect.Effect<F, E4, R4>;
  readonly providerAssertions: (preflight: P) => Effect.Effect<void, E5, R5>;
}): Effect.Effect<F, E1 | E2 | E3 | E4 | E5, R1 | R2 | R3 | R4 | R5> =>
  Effect.gen(function* () {
    const preflight = yield* localPreflight;
    yield* initializeDatabase;
    yield* initializeProtocol;
    const following = yield* followL1;
    yield* providerAssertions(preflight);
    return following;
  });
