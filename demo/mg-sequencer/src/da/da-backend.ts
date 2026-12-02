import {
  computeDaSha256Hash,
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
  CelestiaDaBackend,
  CommitteeDaBackend,
  type CommitteeL1ReadPort,
  type CommitteeLibp2pPort,
  type DaCommitProof,
  type DaPublisher,
  type DaReader,
  HttpCelestiaRpcAdapter,
  InMemoryDaBackend,
} from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type { LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { ContractDeploymentIdentityValue } from "../services/midgard-contracts.load-reference-script-auth-validator.js";
import { fetchDaParamsUtxo } from "./da-params.js";
import { loadDaProducerPublicationManifestFromEnv } from "./libp2p-producer.parse-da-producer-publication-manifest.js";
import { getPublicationTransport } from "./libp2p-producer.publication-transport.js";

let publisherOverride: DaPublisher | undefined;

/** Test / runtime override hook for injecting a concrete `DaPublisher` (e.g. MockCelestiaServer). */
export const setSequencerDaPublisherOverride = (
  publisher: DaPublisher | undefined,
): void => {
  publisherOverride = publisher;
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
      const headerHashBuf = Buffer.from(req.headerHash, "hex");
      const payloadHashBuf = computeDaSha256Hash(req.payloadEnvelopeCbor);
      const requestCbor = encodeDaPayloadSubmitRequestCbor({
        deploymentFingerprint: fpBytes,
        headerHash: headerHashBuf,
        payloadSchemaVersion: 1,
        mode: "inline",
        payloadHash: payloadHashBuf,
        payloadBytes: req.payloadEnvelopeCbor,
        chunkManifest: null,
      });
      const responseCbor = await transport.request(
        peer,
        daRequestResponseProtocolId(
          deploymentFingerprint,
          DaRequestResponseProtocol.payloadSubmit,
        ),
        requestCbor,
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
        const chunks: Buffer[] = [];
        for (
          let idx = 0;
          idx < decoded.chunkManifest.chunkHashes.length;
          idx++
        ) {
          const chunkReq = encodeDaPayloadChunkRequestCbor({
            deploymentFingerprint: fpBytes,
            headerHash: headerHashBuf,
            chunkIndex: idx,
            payloadHash: decoded.chunkManifest.payloadHash,
          });
          const chunkResp = decodeDaPayloadChunkResponseCbor(
            await transport.request(
              peer,
              daRequestResponseProtocolId(
                deploymentFingerprint,
                DaRequestResponseProtocol.payloadChunk,
              ),
              chunkReq,
              manifest.requestTimeoutMs,
            ),
          );
          if (chunkResp.status !== "found" || chunkResp.chunkBytes === null) {
            return null;
          }
          chunks.push(chunkResp.chunkBytes);
        }
        return Buffer.concat(chunks);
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

const makeCommitteeL1ReadPort = (
  lucid: LucidEvolution,
  contracts: Pick<SDK.MidgardValidators, "daParamsGovernor" | "daBondPool">,
  availabilityParameters: SDKDa.DaAvailabilityParameters,
): CommitteeL1ReadPort => ({
  readCommitContext: async () => {
    const daParams = await Effect.runPromise(
      fetchDaParamsUtxo(lucid, contracts),
    );
    const pool = await SDKDa.fetchDaBondPool(lucid, {
      policyId: contracts.daBondPool.policyId,
      address: contracts.daBondPool.spendingScriptAddress,
    });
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

const makeCelestiaBackendFromEnv = (input: {
  readonly deploymentIdentity: string;
  readonly verifierScriptHash: string;
  readonly namespaceHex: string;
  readonly maxBlobBytes: number;
  readonly env: NodeJS.ProcessEnv;
}): CelestiaDaBackend => {
  const url = input.env.CELESTIA_RPC_URL?.trim();
  if (!url) {
    throw new Error(
      "CELESTIA_RPC_URL is required for celestia-v1 DA deployments",
    );
  }
  const authToken = input.env.CELESTIA_AUTH_TOKEN?.trim() || undefined;
  const timeoutRaw = input.env.CELESTIA_RPC_TIMEOUT_MS?.trim();
  const timeoutMs =
    timeoutRaw !== undefined && timeoutRaw !== ""
      ? Number(timeoutRaw)
      : undefined;
  return new CelestiaDaBackend({
    deploymentIdentity: input.deploymentIdentity,
    verifierScriptHash: input.verifierScriptHash,
    namespace: Buffer.from(input.namespaceHex, "hex"),
    maxEnvelopeBytes: input.maxBlobBytes,
    rpc: new HttpCelestiaRpcAdapter({
      url,
      ...(authToken === undefined ? {} : { authToken }),
      ...(timeoutMs !== undefined && Number.isFinite(timeoutMs)
        ? { timeoutMs }
        : {}),
    }),
  });
};

/**
 * Resolves the active `@al-ft/midgard-da` `DaPublisher` for the deployment:
 * - explicit override (tests / custom wiring),
 * - `celestia-v1` native `CelestiaDaBackend` (via `CELESTIA_RPC_URL`),
 * - `committee-v1` `CommitteeDaBackend` (via libp2p + L1 read ports),
 * - fallback `InMemoryDaBackend` when running in non-manifest emulator mode.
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
    return makeCelestiaBackendFromEnv({
      deploymentIdentity,
      verifierScriptHash,
      namespaceHex: manifest.da.namespaceHex,
      maxBlobBytes: manifest.da.maxBlobBytes,
      env,
    });
  }

  const producerManifest = await loadDaProducerPublicationManifestFromEnv(env);
  const transport = await getPublicationTransport(producerManifest);
  const avail = manifest.availabilityChallenge;
  if (avail === null) {
    throw new Error(
      "committee-v1 deployment manifest is missing availabilityChallenge parameters",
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
    deploymentIdentity,
    verifierScriptHash,
    responseGeometry: avail.responseGeometry,
    maxEnvelopeBytes: manifest.da.transportProfile.limits.maxPayloadBytes,
    libp2p: makeCommitteeLibp2pPort(
      producerManifest.deploymentFingerprint,
      producerManifest,
      transport,
    ),
    l1Read: makeCommitteeL1ReadPort(
      input.lucid,
      input.contracts,
      availabilityParameters,
    ),
  });
};

/**
 * Resolves a keyless `DaReader` when an override is installed or the deployment
 * uses `celestia-v1` (which needs no Cardano L1 provider to read blobs).
 */
export const resolveCelestiaDaReader = (
  identity: ContractDeploymentIdentityValue,
  env: NodeJS.ProcessEnv = process.env,
): DaReader | undefined => {
  if (publisherOverride !== undefined) return publisherOverride;
  const manifest = identity.manifest;
  if (manifest?.da.scheme !== "celestia-v1") return undefined;
  return makeCelestiaBackendFromEnv({
    deploymentIdentity: identity.hubOraclePolicyId ?? "00".repeat(28),
    verifierScriptHash: manifest.contracts.daVerifierWithdraw.scriptHash,
    namespaceHex: manifest.da.namespaceHex,
    maxBlobBytes: manifest.da.maxBlobBytes,
    env,
  });
};

/** Build a fallback structural `DaCommitProof` for explicit/emulator callers without a payload envelope. */
export const fallbackEmulatorDaCommitProof = (
  verifierScriptHash: string,
  headerHash: string,
): DaCommitProof => {
  const daCommitment = SDK.encodeCelestiaDaCommitment(
    1n,
    Buffer.from(headerHash.padEnd(64, "0").slice(0, 64), "hex"),
  );
  return {
    scheme: "celestia-v1",
    daCommitment,
    verifierScriptHash,
    extraRefInputs: [],
    encodeVerifierRedeemer: () =>
      SDK.encodeCelestiaDaVerifierRedeemer({
        headerHash,
        daCommitmentHex: daCommitment.toString("hex"),
      }),
  };
};
