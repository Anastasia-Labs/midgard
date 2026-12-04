import {
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  decodeDaCapabilitiesResponseCbor,
  decodeDaPayloadByHeaderResponseCbor,
  decodeDaPayloadChunkResponseCbor,
  decodeDaPayloadSubmitResponseCbor,
  encodeDaCapabilitiesRequestCbor,
  encodeDaPayloadByHeaderRequestCbor,
  encodeDaPayloadChunkRequestCbor,
  encodeDaPayloadSubmitRequestCbor,
} from "@al-ft/midgard-core/da-transport";
import {
  CommitteeDaBackend,
  type CommitteeL1ReadPort,
  type CommitteeLibp2pPort,
  createCelestiaDaBackendFromEnv,
  type DaPublisher,
  type DaReader,
  DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
  InMemoryDaBackend,
} from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type { LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { ContractDeploymentIdentityValue } from "../services/midgard-contracts.load-reference-script-auth-validator.js";
import { fetchDaParamsUtxo } from "./da-params.js";
import type {
  DaProducerPublicationManifest,
  DaProducerTransport,
} from "./libp2p-producer.parse-committee-peers.js";
import { loadDaProducerPublicationManifestFromEnv } from "./libp2p-producer.parse-da-producer-publication-manifest.js";
import { getPublicationTransport } from "./libp2p-producer.publication-transport.js";

let publisherOverride: DaPublisher | undefined;
const cachedPublishersByLucid = new WeakMap<
  LucidEvolution,
  Map<string, { readonly envKey: string; readonly value: Promise<DaPublisher> }>
>();

const celestiaEnvKey = (env: NodeJS.ProcessEnv): string =>
  [
    env.CELESTIA_RPC_URL ?? "",
    env.CELESTIA_READ_URLS ?? "",
    env.CELESTIA_AUTH_TOKEN ?? "",
    env.CELESTIA_AUTH_TOKEN_FILE ?? "",
    env.CELESTIA_READ_AUTH_TOKEN ?? "",
    env.CELESTIA_READ_AUTH_TOKEN_FILE ?? "",
    env.CELESTIA_RPC_TIMEOUT_MS ?? "",
    env.CELESTIA_GAS_PRICE ?? "",
  ].join("\0");

/** Test / runtime override hook for injecting a concrete `DaPublisher` (e.g. MockCelestiaServer). */
export const setSequencerDaPublisherOverride = (
  publisher: DaPublisher | undefined,
): void => {
  publisherOverride = publisher;
};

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

const makeCommitteeLibp2pPort = (
  deploymentFingerprint: string,
  manifest: Awaited<
    ReturnType<typeof loadDaProducerPublicationManifestFromEnv>
  >,
  transport: Awaited<ReturnType<typeof getPublicationTransport>>,
): CommitteeLibp2pPort => {
  const peerById = new Map(
    manifest.committeePeers.map((peer) => [peer.peerId, peer]),
  );
  const fpBytes = Buffer.from(deploymentFingerprint, "hex");
  const encodedSubmitByEnvelope = new WeakMap<
    Buffer,
    { readonly headerHash: string; readonly requestCbor: Buffer }
  >();

  const resolvePeer = (peerId: string) => {
    const peer = peerById.get(peerId);
    if (peer === undefined) {
      throw new Error(`Unknown committee peerId ${peerId}`);
    }
    return peer;
  };

  return {
    peers: manifest.committeePeers.map((p) => ({
      peerId: p.peerId,
      signerIndex: p.signerIndex,
      daVkeyHex: p.daVkey,
      multiaddrs: p.multiaddrs,
    })),
    submitPayload: async (peerDesc, req) => {
      const peer = resolvePeer(peerDesc.peerId);
      let cached = encodedSubmitByEnvelope.get(req.payloadEnvelopeCbor);
      if (cached === undefined || cached.headerHash !== req.headerHash) {
        const headerHashBuf = Buffer.from(req.headerHash, "hex");
        const payloadHashBuf = computeDaSha256Hash(req.payloadEnvelopeCbor);
        cached = {
          headerHash: req.headerHash,
          requestCbor: encodeDaPayloadSubmitRequestCbor({
            deploymentFingerprint: fpBytes,
            headerHash: headerHashBuf,
            payloadSchemaVersion: 1,
            mode: "inline",
            payloadHash: payloadHashBuf,
            payloadBytes: req.payloadEnvelopeCbor,
            chunkManifest: null,
          }),
        };
        encodedSubmitByEnvelope.set(req.payloadEnvelopeCbor, cached);
      }
      const responseCbor = await transport.request(
        peer,
        daRequestResponseProtocolId(
          deploymentFingerprint,
          DaRequestResponseProtocol.payloadSubmit,
        ),
        cached.requestCbor,
        manifest.requestTimeoutMs,
      );
      const decoded = decodeDaPayloadSubmitResponseCbor(responseCbor);
      const signatureWitness = decoded.signatureWitness;
      if (
        (decoded.status === "accepted" || decoded.status === "duplicate") &&
        signatureWitness !== null &&
        signatureWitness !== undefined
      ) {
        return {
          accepted: true,
          signatureWitness,
          ...(decoded.availabilityCommitmentCbor === null ||
          decoded.availabilityCommitmentCbor === undefined
            ? {}
            : {
                availabilityCommitmentCbor: decoded.availabilityCommitmentCbor,
              }),
        };
      }
      return {
        accepted: false,
        detail: decoded.reasonCode ?? decoded.status,
        retryable: decoded.status === "deferred",
      };
    },
    fetchPayload: async (peerDesc, headerHash) => {
      const peer = resolvePeer(peerDesc.peerId);
      const headerHashBuf = Buffer.from(headerHash, "hex");
      const requestCbor = encodeDaPayloadByHeaderRequestCbor({
        deploymentFingerprint: fpBytes,
        headerHash: headerHashBuf,
        acceptedPayloadHashes: null,
        maxInlineBytes: manifest.maxInlineResponseBytes,
      });
      const responseCbor = await transport.request(
        peer,
        daRequestResponseProtocolId(
          deploymentFingerprint,
          DaRequestResponseProtocol.payloadByHeader,
        ),
        requestCbor,
        manifest.requestTimeoutMs,
      );
      const decoded = decodeDaPayloadByHeaderResponseCbor(responseCbor);
      if (decoded.status === "found_inline" && decoded.payloadBytes !== null) {
        return decoded.payloadBytes;
      }
      if (
        decoded.status === "found_chunked" &&
        decoded.chunkManifest !== null
      ) {
        const chunkCount = decoded.chunkManifest.chunkHashes.length;
        const chunks: (Buffer | undefined)[] = Array.from({
          length: chunkCount,
        });
        const chunkProtocol = daRequestResponseProtocolId(
          deploymentFingerprint,
          DaRequestResponseProtocol.payloadChunk,
        );
        const payloadHash = decoded.chunkManifest.payloadHash;
        let nextIndex = 0;
        let missingChunk = false;
        const workerCount = Math.min(4, chunkCount);
        await Promise.all(
          Array.from({ length: workerCount }, async () => {
            while (!missingChunk) {
              const idx = nextIndex++;
              if (idx >= chunkCount) return;
              const chunkReq = encodeDaPayloadChunkRequestCbor({
                deploymentFingerprint: fpBytes,
                headerHash: headerHashBuf,
                chunkIndex: idx,
                payloadHash,
              });
              const chunkResp = decodeDaPayloadChunkResponseCbor(
                await transport.request(
                  peer,
                  chunkProtocol,
                  chunkReq,
                  manifest.requestTimeoutMs,
                ),
              );
              if (
                chunkResp.status !== "found" ||
                chunkResp.chunkBytes === null
              ) {
                missingChunk = true;
                return;
              }
              chunks[idx] = chunkResp.chunkBytes;
            }
          }),
        );
        if (missingChunk || chunks.some((chunk) => chunk === undefined)) {
          return null;
        }
        return Buffer.concat(chunks as Buffer[]);
      }
      return null;
    },
    ping: async (peerDesc) => {
      const target = resolvePeer(peerDesc.peerId);
      const reqCbor = encodeDaCapabilitiesRequestCbor({
        deploymentFingerprint: fpBytes,
      });
      const resp = decodeDaCapabilitiesResponseCbor(
        await transport.request(
          target,
          daRequestResponseProtocolId(
            deploymentFingerprint,
            DaRequestResponseProtocol.capabilities,
          ),
          reqCbor,
          manifest.requestTimeoutMs,
        ),
      );
      return resp.transportProtocolVersion >= 1;
    },
  };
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
 * The `committee-v1` publisher over a producer manifest's committee peers and
 * an open producer transport: a node's own, or a drill's that commits as an
 * operator of the same deployment.
 */
export const makeCommitteeDaPublisher = (input: {
  readonly deploymentIdentity: string;
  readonly contracts: Pick<
    SDK.MidgardValidators,
    "daParamsGovernor" | "daBondPool" | "daVerifier"
  >;
  readonly availabilityChallenge: NonNullable<
    ContractDeploymentIdentityValue["manifest"]
  >["availabilityChallenge"];
  readonly maxEnvelopeBytes: number;
  readonly producerManifest: DaProducerPublicationManifest;
  readonly transport: DaProducerTransport;
  readonly lucid: LucidEvolution;
}): CommitteeDaBackend => {
  const { producerManifest, transport } = input;
  const avail = input.availabilityChallenge;
  if (avail === null) {
    throw new Error(
      "committee-v1 deployment manifest is missing availabilityChallenge parameters",
    );
  }
  const { daParamsGovernor, daBondPool } = input.contracts;
  if (daParamsGovernor === undefined || daBondPool === undefined) {
    throw new Error(
      "committee-v1 DA publisher requires daParamsGovernor and daBondPool validators",
    );
  }
  const availabilityParameters = SDKDa.daAvailabilityParameters({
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
  });
  return new CommitteeDaBackend({
    deploymentIdentity: input.deploymentIdentity,
    verifierScriptHash: input.contracts.daVerifier.withdrawalScriptHash,
    responseGeometry: avail.responseGeometry,
    maxEnvelopeBytes: input.maxEnvelopeBytes,
    libp2p: makeCommitteeLibp2pPort(
      producerManifest.deploymentFingerprint,
      producerManifest,
      transport,
    ),
    l1Read: makeCommitteeL1ReadPort(
      input.lucid,
      { daParamsGovernor, daBondPool },
      availabilityParameters,
    ),
  });
};

const createSequencerDaPublisherUncached = async (input: {
  readonly contracts: Pick<
    SDK.MidgardValidators,
    "daParamsGovernor" | "daBondPool" | "daVerifier"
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
      scheme: "celestia-v1",
      deploymentIdentity,
      verifierScriptHash,
    });
  }

  if (manifest.da.scheme === "celestia-v1") {
    return createCelestiaDaBackendFromEnv({
      deploymentIdentity,
      verifierScriptHash,
      namespace: Buffer.from(manifest.da.namespaceHex, "hex"),
      maxEnvelopeBytes: manifest.da.maxBlobBytes,
      env,
      role: "publish",
    });
  }

  const producerManifest = await loadDaProducerPublicationManifestFromEnv(env);
  return makeCommitteeDaPublisher({
    deploymentIdentity,
    contracts: input.contracts,
    availabilityChallenge: manifest.availabilityChallenge,
    maxEnvelopeBytes: manifest.da.transportProfile.limits.maxPayloadBytes,
    producerManifest,
    transport: await getPublicationTransport(producerManifest),
    lucid: input.lucid,
  });
};

/**
 * Resolves and caches the active `@al-ft/midgard-da` `DaPublisher` for the
 * deployment (per `lucid` + deployment identity + scheme, avoiding per-block
 * manifest disk reads and adapter re-allocation).
 */
export const resolveSequencerDaPublisher = async (input: {
  readonly contracts: Pick<
    SDK.MidgardValidators,
    "daParamsGovernor" | "daBondPool" | "daVerifier"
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
  const scheme = manifest?.da.scheme ?? "in-memory";
  const deploymentId =
    input.deploymentIdentity?.hubOraclePolicyId ??
    input.hubOraclePolicyId ??
    "00".repeat(28);
  const slotKey =
    manifest?.da.scheme === "celestia-v1"
      ? `${scheme}:${deploymentId}:${input.contracts.daVerifier.withdrawalScriptHash}:${manifest.da.namespaceHex}:${manifest.da.maxBlobBytes.toString()}`
      : `${scheme}:${deploymentId}:${input.contracts.daVerifier.withdrawalScriptHash}`;
  const envKey =
    manifest?.da.scheme === "celestia-v1" ? celestiaEnvKey(env) : "";
  let byKey = cachedPublishersByLucid.get(input.lucid);
  if (byKey === undefined) {
    byKey = new Map();
    cachedPublishersByLucid.set(input.lucid, byKey);
  }
  const existing = byKey.get(slotKey);
  if (existing !== undefined && existing.envKey === envKey) {
    return existing.value;
  }
  const created = createSequencerDaPublisherUncached({ ...input, env }).catch(
    (error: unknown) => {
      if (byKey.get(slotKey)?.value === created) byKey.delete(slotKey);
      throw error;
    },
  );
  byKey.set(slotKey, { envKey, value: created });
  return created;
};

const celestiaReaderCache = new Map<
  string,
  { readonly envKey: string; readonly reader: DaReader }
>();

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
  const envKey = celestiaEnvKey(effectiveEnv);
  const cached = celestiaReaderCache.get(slotKey);
  if (cached !== undefined && cached.envKey === envKey) return cached.reader;
  const reader = build();
  celestiaReaderCache.set(slotKey, { envKey, reader });
  return reader;
};
