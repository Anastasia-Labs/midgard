import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  daBondManifestAmounts,
  SELECTED_DEPLOYMENT_PROFILE,
} from "@al-ft/midgard-core/deployment-profile";

import {
  type CommitteeConfig,
  LIBP2P_DA_MIN_RETENTION_DAYS,
} from "../src/config.committee-config.js";
import type {
  MidgardAuthenticatedDeployment,
  MidgardNodeDeployment,
} from "../src/l1/deployment.deployment-contract.js";
import type {} from "./global-setup.js";

const minimalAuthenticatedDeployment = ({
  prefix,
  policyId,
  spendingScriptHash,
  spendingScriptAddress,
}: {
  readonly prefix: string;
  readonly policyId: string;
  readonly spendingScriptHash: string;
  readonly spendingScriptAddress: string;
}): MidgardAuthenticatedDeployment => ({
  mint: {
    key: `${prefix}Mint`,
    purpose: "mint",
    script: { type: "Native", script: "00" },
    scriptHash: policyId,
    refScriptOutRef: { txHash: "11".repeat(32), outputIndex: 0 },
  },
  spend: {
    key: `${prefix}Spend`,
    purpose: "spend",
    script: { type: "Native", script: "00" },
    scriptHash: spendingScriptHash,
    refScriptOutRef: { txHash: "22".repeat(32), outputIndex: 0 },
  },
  policyId,
  spendingScriptHash,
  spendingScriptAddress,
});

const minimalStateQueueYields = (): MidgardNodeDeployment["stateQueueYields"] =>
  Object.fromEntries(
    (
      [
        ["commit", "stateQueueCommitWithdraw", "c1"],
        ["unavailableTimeout", "stateQueueUnavailableTimeoutWithdraw", "c3"],
        ["fraudRemoval", "stateQueueFraudRemovalWithdraw", "c4"],
        ["merge", "stateQueueMergeWithdraw", "c5"],
      ] as const
    ).map(([role, key, byte]) => [
      role,
      {
        key,
        purpose: "withdraw",
        script: { type: "Native", script: "00" },
        scriptHash: byte.repeat(28),
        refScriptOutRef: { txHash: byte.repeat(32), outputIndex: 0 },
      },
    ]),
  ) as MidgardNodeDeployment["stateQueueYields"];

const minimalAvailabilityChallengeYields =
  (): MidgardNodeDeployment["availabilityChallengeYields"] =>
    Object.fromEntries(
      (
        [
          ["open", "availabilityChallengeOpenWithdraw", "c2"],
          ["settle", "availabilityChallengeSettleWithdraw", "c3"],
          ["close", "availabilityChallengeCloseWithdraw", "c4"],
          ["timeout", "availabilityChallengeTimeoutWithdraw", "c5"],
        ] as const
      ).map(([role, key, byte]) => [
        role,
        {
          key,
          purpose: "withdraw",
          script: { type: "Native", script: "00" },
          scriptHash: byte.repeat(28),
          refScriptOutRef: { txHash: byte.repeat(32), outputIndex: 0 },
        },
      ]),
    ) as MidgardNodeDeployment["availabilityChallengeYields"];

export const minimalConfig = ({
  manifestPath,
  deploymentInfoPath,
  signerSeed,
  signerPublicKey,
}: {
  readonly manifestPath: string;
  readonly deploymentInfoPath: string;
  readonly signerSeed: string;
  readonly signerPublicKey: string;
}): CommitteeConfig => ({
  network: "Preprod",
  deploymentManifestPath: manifestPath,
  contractDeploymentInfoPath: deploymentInfoPath,
  deploymentFingerprint: "99".repeat(28),
  deploymentManifestSha256: "a".repeat(64),
  deploymentManifest: {},
  contractDeploymentInfo: {},
  availabilityChallenge: {
    responseClasses: {
      smallPayloadMaxBytes: 65_536,
      smallResponseWindowMs:
        SELECTED_DEPLOYMENT_PROFILE.timing.da_small_response_window_ms,
      fullPayloadMaxBytes: 67_108_864,
      fullResponseWindowMs:
        SELECTED_DEPLOYMENT_PROFILE.timing.da_full_response_window_ms,
    },
    responseGeometry: {
      chunkByteLength: 14_020,
      trancheByteLength: 4 * 1024 * 1024,
      maxTrancheCount: 16,
    },
    ...daBondManifestAmounts(),
    challengerBondLovelace: 10_000_000_000,
    maxOpenFeeLovelace: 500_000,
    maxPublicationFeeLovelace: 500_000,
    maxSettlementFeeLovelace: 500_000,
    maxCloseFeeLovelace: 1_000_000,
    maxTimeoutFeeLovelace: 1_200_000,
  },
  midgardNodeDeployment: {
    referenceScriptAuthPolicyId: "f0".repeat(28),
    hubOraclePolicyId: "99".repeat(28),
    correctionLockAddress: "addr_test1correctionlock",
    hubOracle: minimalAuthenticatedDeployment({
      prefix: "hubOracle",
      policyId: "99".repeat(28),
      spendingScriptHash: "97".repeat(28),
      spendingScriptAddress: "addr_test1huboracle",
    }),
    availabilityChallenge: minimalAuthenticatedDeployment({
      prefix: "availabilityChallenge",
      policyId: "96".repeat(28),
      spendingScriptHash: "95".repeat(28),
      spendingScriptAddress: "addr_test1availability",
    }),
    fraudProof: minimalAuthenticatedDeployment({
      prefix: "fraudProof",
      policyId: "98".repeat(28),
      spendingScriptHash: "97".repeat(28),
      spendingScriptAddress: "addr_test1fraudproof",
    }),
    daBondPool: minimalAuthenticatedDeployment({
      prefix: "daBondPool",
      policyId: "5b".repeat(28),
      spendingScriptHash: "5c".repeat(28),
      spendingScriptAddress: "addr_test1dabondpool",
    }),
    daParamsGovernor: minimalAuthenticatedDeployment({
      prefix: "daParamsGovernor",
      policyId: "55".repeat(28),
      spendingScriptHash: "77".repeat(28),
      spendingScriptAddress: "addr_test1daparams",
    }),
    stateQueue: minimalAuthenticatedDeployment({
      prefix: "stateQueue",
      policyId: "44".repeat(28),
      spendingScriptHash: "88".repeat(28),
      spendingScriptAddress: "addr_test1statequeue",
    }),
    availabilityChallengeYields: minimalAvailabilityChallengeYields(),
    stateQueueYields: minimalStateQueueYields(),
  },
  finalityDepth: 2,
  automaticRecoveryMaxDepth: 2,
  daTransport: {
    kind: "libp2p",
    deploymentFingerprint: "99".repeat(28),
    threshold: 1,
    listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
    announceMultiaddrs: [`/ip4/127.0.0.1/tcp/0/p2p/${MINIMAL_LIBP2P_PEER_ID}`],
    bootstrapMultiaddrs: [`/ip4/127.0.0.1/tcp/0/p2p/${MINIMAL_LIBP2P_PEER_ID}`],
    gossip: {
      maxGossipMessageBytes: DA_TRANSPORT_LIMITS.maxGossipMessageBytes,
    },
    limits: {
      maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
      maxInlineResponseBytes: DA_TRANSPORT_LIMITS.maxInlineResponseBytes,
      maxChunkBytes: DA_TRANSPORT_LIMITS.maxChunkBytes,
      maxStreamsPerPeer: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
      requestTimeoutMs: DA_TRANSPORT_LIMITS.requestTimeoutMs,
    },
    retentionDays: LIBP2P_DA_MIN_RETENTION_DAYS,
    producerPeerIds: [],
    peers: [
      {
        signerIndex: 0,
        daVkey: signerPublicKey,
        peerId: MINIMAL_LIBP2P_PEER_ID,
        multiaddrs: [`/ip4/127.0.0.1/tcp/0/p2p/${MINIMAL_LIBP2P_PEER_ID}`],
        roles: ["committee", "retrieval"],
      },
    ],
  },
  signerIndex: 0,
  signerKeySource: `hex:${signerSeed}`,
  // Tests open their own store; this URL is never connected to.
  localState: {
    kind: "database",
    url: "postgresql://unused.invalid/committee",
  },
  blobStorePath: "/unused.invalid/blobs",
  nativeTrieBuilder: {
    binaryPath: "/unused.invalid/architecture-g-owner",
    binarySha256: "00".repeat(32),
  },
  daParams: {
    committeeHex: signerPublicKey,
    committeeSignersHash: "",
    threshold: 1,
  },
  daParamsGovernorPolicyId: "55".repeat(28),
  daParamsGovernorAddress: "addr_test1daparams",
  stateQueuePolicyId: "44".repeat(28),
  stateQueueAddress: "addr_test1statequeue",
  hubOraclePolicyId: "99".repeat(28),
  correctionLockAddress: "addr_test1correctionlock",
  apiHost: "127.0.0.1",
  apiPort: 0,
  pollIntervalMs: 1000,
  l1ViewFatalMs: 3_600_000,
});

const MINIMAL_LIBP2P_PEER_ID =
  "12D3KooWJzVqLz7QpLdfW6M5G2X1L8L6GQ9QJ3uCHZP8X8J6BC8u";
