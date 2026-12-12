import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type CommitteeL1ReadPort,
  createCelestiaDaBackendFromEnv,
  type DaPublisher,
  type DaReader,
  type DaResponseGeometry,
  DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
  InMemoryDaBackend,
} from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type { LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { ContractDeploymentIdentityValue } from "../services/midgard-contracts.load-reference-script-auth-validator.js";
import { fetchDaParamsUtxo } from "./da-params.js";
let publisherOverride: DaPublisher | undefined;
// Keyed by Lucid: the commit worker builds its Lucid in a scope it can
// rebuild. The environment is read once per process, so it is not a key.
const cachedPublishersByLucid = new WeakMap<
  LucidEvolution,
  Map<string, Promise<DaPublisher>>
>();

/** Test / runtime override hook for injecting a concrete `DaPublisher` (e.g. MockCelestiaServer). */
export const setSequencerDaPublisherOverride = (
  publisher: DaPublisher | undefined,
): void => {
  publisherOverride = publisher;
};

/** An injected publisher owns the whole block, including on a committee
 * deployment in the emulator. Only a live committee needs a seal port. */
export const needsCommitteeSealPort = (
  identity?: ContractDeploymentIdentityValue,
): boolean =>
  publisherOverride === undefined &&
  identity?.manifest?.da.scheme === "committee-v1";

/**
 * Resolves the active deployment's maximum DA envelope byte limit.
 *
 * Uses `manifest.da.maxBlobBytes` (or `DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES` for
 * derived Celestia configs) on `celestia-v1` deployments so commit batch
 * planning, pre-submit guards, and oversize eviction enforce the actual DA
 * backend limit instead of the 64 MiB libp2p committee transport limit.
 */
export const resolveMaxDaEnvelopeBytes = (
  deploymentIdentity?: ContractDeploymentIdentityValue,
  nodeConfig?: Readonly<{ MIDGARD_DA_SCHEME?: "committee-v1" | "celestia-v1" }>,
): number => {
  if (publisherOverride !== undefined) {
    return publisherOverride.maxEnvelopeBytes;
  }
  const manifestDa = deploymentIdentity?.manifest?.da;
  if (manifestDa?.scheme === "celestia-v1") {
    return manifestDa.maxBlobBytes;
  }
  if (
    manifestDa === undefined &&
    nodeConfig?.MIDGARD_DA_SCHEME === "celestia-v1"
  ) {
    return DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES;
  }
  return DA_TRANSPORT_LIMITS.maxPayloadBytes;
};

export const makeCommitteeL1ReadPort = (
  lucid: LucidEvolution,
  contracts: {
    readonly daParamsGovernor: SDK.AuthenticatedValidator;
    readonly daBondPool: SDK.AuthenticatedValidator;
  },
  availabilityParameters: SDKDa.DaAvailabilityParameters,
): CommitteeL1ReadPort => ({
  readCommitContext: async () => {
    const [daParams, pool] = await Promise.all([
      Effect.runPromise(fetchDaParamsUtxo(lucid, contracts)),
      SDKDa.fetchDaBondPool(lucid, {
        policyId: contracts.daBondPool.policyId,
        address: contracts.daBondPool.spendingScriptAddress,
      }),
    ]);
    const status = SDKDa.daBondPoolStatus({
      lovelace: pool.utxo.assets.lovelace ?? 0n,
      datum: pool.datum,
      parameters: availabilityParameters,
    });
    return {
      daParamsOutRef: {
        txHash: daParams.utxo.txHash,
        outputIndex: daParams.utxo.outputIndex,
      },
      committeeVkeysHex: daParams.datum.committee,
      daThreshold: Number(daParams.datum.da_threshold),
      poolOutRef: {
        txHash: pool.utxo.txHash,
        outputIndex: pool.utxo.outputIndex,
      },
      poolStatus: status.state === "bonded" ? "Bonded" : "Withdrawing",
      poolLovelace: pool.utxo.assets.lovelace ?? 0n,
      poolFloorLovelace: availabilityParameters.da_bond_pool_floor_lovelace,
      daBondLovelace: availabilityParameters.da_bond_lovelace,
    };
  },
});

/**
 * A `committee-v1` deployment manifest's response geometry and the
 * availability parameters the bond pool's status is read with. A manifest
 * without them is refused.
 */
export const committeeAvailability = (
  avail: NonNullable<
    ContractDeploymentIdentityValue["manifest"]
  >["availabilityChallenge"],
): {
  readonly responseGeometry: DaResponseGeometry;
  readonly parameters: SDKDa.DaAvailabilityParameters;
} => {
  if (avail === null) {
    throw new Error(
      "committee-v1 deployment manifest is missing availabilityChallenge parameters",
    );
  }
  return {
    responseGeometry: avail.responseGeometry,
    parameters: SDKDa.daAvailabilityParameters({
      responseGeometry: SDKDa.availabilityResponseGeometry(
        avail.responseGeometry,
      ),
      daBondLovelace: BigInt(avail.daBondLovelace),
      daSlashPenaltyLovelace: BigInt(avail.daSlashPenaltyLovelace),
      daBondMinTopUpLovelace: BigInt(avail.daBondMinTopUpLovelace),
      daBondPoolFloorLovelace: BigInt(avail.daBondPoolFloorLovelace),
      challengeRecordLovelace: BigInt(avail.challengeRecordLovelace),
      challengerBondLovelace: BigInt(avail.challengerBondLovelace),
      maxOpenFeeLovelace: BigInt(avail.maxOpenFeeLovelace),
      maxPublicationFeeLovelace: BigInt(avail.maxPublicationFeeLovelace),
      maxSettlementFeeLovelace: BigInt(avail.maxSettlementFeeLovelace),
      maxCloseFeeLovelace: BigInt(avail.maxCloseFeeLovelace),
      maxTimeoutFeeLovelace: BigInt(avail.maxTimeoutFeeLovelace),
    }),
  };
};

const createSequencerDaPublisherUncached = async (input: {
  readonly contracts: Pick<
    SDK.MidgardValidators,
    "daScheme" | "daParamsGovernor" | "daBondPool" | "daVerifier"
  >;
  readonly deploymentIdentity?: ContractDeploymentIdentityValue;
  readonly hubOraclePolicyId?: string;
  readonly lucid: LucidEvolution;
  readonly env: NodeJS.ProcessEnv;
}): Promise<DaPublisher> => {
  const { env } = input;
  const manifest = input.deploymentIdentity?.manifest;
  const deploymentIdentity =
    input.deploymentIdentity?.hubOraclePolicyId ??
    input.hubOraclePolicyId ??
    "00".repeat(28);
  const verifierScriptHash = input.contracts.daVerifier.withdrawalScriptHash;

  if (manifest === undefined) {
    return new InMemoryDaBackend({
      scheme: input.contracts.daScheme ?? "committee-v1",
      deploymentIdentity,
      verifierScriptHash,
    });
  }

  if (manifest.da.scheme === "celestia-v1") {
    return createCelestiaDaBackendFromEnv({
      deploymentIdentity,
      verifierScriptHash,
      authorityKeyHash: manifest.da.authorityKeyHash,
      namespace: Buffer.from(manifest.da.namespaceHex, "hex"),
      maxEnvelopeBytes: manifest.da.maxBlobBytes,
      env,
      role: "publish",
    });
  }

  throw new Error("Committee DA requires the DA thread seal port");
};

/**
 * Resolves and caches the active `@al-ft/midgard-da` `DaPublisher` for the
 * deployment (per `lucid` + deployment identity + scheme, avoiding per-block
 * manifest disk reads and adapter re-allocation).
 */
export const resolveSequencerDaPublisher = async (input: {
  readonly contracts: Pick<
    SDK.MidgardValidators,
    "daScheme" | "daParamsGovernor" | "daBondPool" | "daVerifier"
  >;
  readonly deploymentIdentity?: ContractDeploymentIdentityValue;
  readonly hubOraclePolicyId?: string;
  readonly lucid: LucidEvolution;
  readonly env?: NodeJS.ProcessEnv;
}): Promise<DaPublisher> => {
  if (publisherOverride !== undefined) return publisherOverride;
  const env = input.env ?? process.env;
  // Bypass cache when an explicit custom env object is passed (e.g. tests).
  if (input.env !== undefined) {
    return createSequencerDaPublisherUncached({ ...input, env });
  }
  const manifest = input.deploymentIdentity?.manifest;
  const scheme =
    manifest?.da.scheme ??
    `in-memory:${input.contracts.daScheme ?? "committee-v1"}`;
  const deploymentId =
    input.deploymentIdentity?.hubOraclePolicyId ??
    input.hubOraclePolicyId ??
    "00".repeat(28);
  const slotKey =
    manifest?.da.scheme === "celestia-v1"
      ? `${scheme}:${deploymentId}:${input.contracts.daVerifier.withdrawalScriptHash}:${manifest.da.namespaceHex}:${manifest.da.authorityKeyHash}:${manifest.da.maxBlobBytes.toString()}`
      : `${scheme}:${deploymentId}:${input.contracts.daVerifier.withdrawalScriptHash}`;
  let byKey = cachedPublishersByLucid.get(input.lucid);
  if (byKey === undefined) {
    byKey = new Map();
    cachedPublishersByLucid.set(input.lucid, byKey);
  }
  const existing = byKey.get(slotKey);
  if (existing !== undefined) return existing;
  const created = createSequencerDaPublisherUncached({ ...input, env }).catch(
    (error: unknown) => {
      if (byKey.get(slotKey) === created) byKey.delete(slotKey);
      throw error;
    },
  );
  byKey.set(slotKey, created);
  return created;
};

const celestiaReaderCache = new Map<string, DaReader>();

/**
 * Resolves a keyless `DaReader` when the deployment uses `celestia-v1` (which
 * needs no Cardano L1 provider to read blobs).
 */
export const resolveCelestiaDaReader = (
  identity: ContractDeploymentIdentityValue,
  env?: NodeJS.ProcessEnv,
): DaReader | undefined => {
  const manifest = identity.manifest;
  if (manifest?.da.scheme !== "celestia-v1") return undefined;
  if (publisherOverride?.scheme === "celestia-v1") return publisherOverride;
  const da = manifest.da;
  const deploymentIdentity = identity.hubOraclePolicyId ?? "00".repeat(28);
  const verifierScriptHash = manifest.contracts.daVerifierWithdraw.scriptHash;
  const effectiveEnv = env ?? process.env;
  const build = () =>
    createCelestiaDaBackendFromEnv({
      deploymentIdentity,
      verifierScriptHash,
      namespace: Buffer.from(da.namespaceHex, "hex"),
      maxEnvelopeBytes: da.maxBlobBytes,
      env: effectiveEnv,
      role: "read",
    });
  // Bypass cache when an explicit custom env object is passed (e.g. tests).
  if (env !== undefined) return build();
  const slotKey = `${deploymentIdentity}:${verifierScriptHash}:${da.namespaceHex}:${da.maxBlobBytes.toString()}`;
  const cached = celestiaReaderCache.get(slotKey);
  if (cached !== undefined) return cached;
  const reader = build();
  celestiaReaderCache.set(slotKey, reader);
  return reader;
};

export {
  createDaBlobProducerNode,
  daBlobProducerMembers,
} from "./blob-producer-node.js";
