import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { userNamespaceV0 } from "@al-ft/midgard-da";
import { MockCelestiaServer } from "@al-ft/midgard-da/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKQueue from "@al-ft/midgard-sdk/state-queue";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  resolveCelestiaDaReader,
  resolveSequencerDaPublisher,
} from "../src/da/da-backend.js";
import { buildRealDaVerifierValidator } from "../src/services/midgard-contracts.build-real-hub-oracle-validator.js";
import { TEST_AVAILABILITY_PARAMETERS } from "./helpers/availability-challenge.js";

const makeRealDaPayloadEnvelope = async () => {
  const header: SDK.Header = {
    prevUtxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    utxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transitionTraceRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    eventToStepRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    l2TransactionCount: 0n,
    depositCount: 0n,
    totalEventCount: 0n,
    transitionStepCount: 0n,
    validationTraceCount: 0n,
    startTime: 1_700_000_000_000n,
    endTime: 1_700_000_010_000n,
    blockSlot: 100n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    prevHeaderHash: SDK.GENESIS_HEADER_HASH,
    operatorVkey: "ab".repeat(28),
    protocolVersion: 1n,
  };
  const headerHash = SDKQueue.stateQueueHeaderHash(header);
  const innerBytes = SDKDa.encodeDaPayload({
    version: SDKDa.DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: headerHash,
      header,
      deposits: [],
      withdrawals: [],
      forced_transactions: [],
      transactions: [],
      transaction_preimages: [],
      forced_transaction_preimages: [],
      transition_trace: [],
      event_to_step: [],
      validation_traces: [],
      validation_trace_witnesses: [],
      counts: {
        depositCount: 0n,
        withdrawalCount: 0n,
        forcedTransactionCount: 0n,
        l2TransactionCount: 0n,
        totalEventCount: 0n,
        transitionStepCount: 0n,
        validationTraceCount: 0n,
      },
    },
  });
  const envelope = await wrapDaPayload(innerBytes, {
    mode: "zstd",
    zstdLevel: 3,
  });
  return { headerHash, innerBytes, envelope };
};

describe("modular DA backend (celestia-v1) in mg-sequencer", () => {
  it("resolves CelestiaDaBackend from a celestia-v1 manifest + env, verifies real DaPayloadV1 envelopes, and round-trips via MockCelestiaServer", async () => {
    const server = new MockCelestiaServer();
    await server.start();
    try {
      const celestiaVerifier = await Effect.runPromise(
        buildRealDaVerifierValidator(
          "celestia-v1",
          {
            daParamsGovernor: { policyId: "11".repeat(28) } as never,
            hubOracle: { policyId: "22".repeat(28) } as never,
            daBondPool: { policyId: "33".repeat(28) } as never,
          },
          TEST_AVAILABILITY_PARAMETERS,
        ),
      );

      const namespaceHex = userNamespaceV0(Buffer.from("midgard1")).toString(
        "hex",
      );
      const deploymentIdentity = {
        kind: "manifest" as const,
        hubOraclePolicyId: "22".repeat(28),
        manifest: {
          da: {
            scheme: "celestia-v1" as const,
            namespaceHex,
            maxBlobBytes: 1_800_000,
            envelopeEncoding: "zstd" as const,
            zstdLevel: 3,
          },
          availabilityChallenge: null,
          contracts: {
            daVerifierWithdraw: {
              scriptHash: celestiaVerifier.withdrawalScriptHash,
            },
          },
        },
      };

      // Invalid CELESTIA_RPC_TIMEOUT_MS fails fast.
      await expect(
        resolveSequencerDaPublisher({
          contracts: {
            daParamsGovernor: { policyId: "11".repeat(28) } as never,
            daBondPool: { policyId: "33".repeat(28) } as never,
            daVerifier: celestiaVerifier,
          },
          deploymentIdentity: deploymentIdentity as never,
          lucid: {} as never,
          env: {
            CELESTIA_RPC_URL: server.url,
            CELESTIA_RPC_TIMEOUT_MS: "0",
          },
        }),
      ).rejects.toThrow(/CELESTIA_RPC_TIMEOUT_MS/u);

      const resolved = await resolveSequencerDaPublisher({
        contracts: {
          daParamsGovernor: { policyId: "11".repeat(28) } as never,
          daBondPool: { policyId: "33".repeat(28) } as never,
          daVerifier: celestiaVerifier,
        },
        deploymentIdentity: deploymentIdentity as never,
        lucid: {} as never,
        env: {
          CELESTIA_RPC_URL: server.url,
          CELESTIA_RPC_TIMEOUT_MS: "15000",
        },
      });

      expect(resolved.scheme).toBe("celestia-v1");
      expect(resolved.availabilityChallenge).toBeUndefined();

      const preflight = await resolved.preflight();
      expect(preflight.ok).toBe(true);
      expect(preflight.scheme).toBe("celestia-v1");

      const { headerHash, innerBytes, envelope } =
        await makeRealDaPayloadEnvelope();

      // Embedded header verification is ON by default: mismatched headerHash fails before touching Celestia.
      await expect(
        resolved.publish({
          headerHash: "ff".repeat(28),
          payloadEnvelopeCbor: envelope,
        }),
      ).rejects.toMatchObject({ code: "envelope_invalid" });

      const proof = await resolved.publish({
        headerHash,
        payloadEnvelopeCbor: envelope,
      });

      expect(proof.scheme).toBe("celestia-v1");
      expect(proof.daCommitment.length).toBe(40);
      expect(proof.extraRefInputs).toEqual([]);
      expect(proof.verifierScriptHash).toBe(
        celestiaVerifier.withdrawalScriptHash,
      );

      const redeemerHex = proof.encodeVerifierRedeemer({
        refInputIndexOf: () => {
          throw new Error("celestia-v1 needs no extra ref inputs");
        },
      });
      expect(redeemerHex).toBe(
        SDK.encodeCelestiaDaVerifierRedeemer({
          headerHash,
          daCommitmentHex: proof.daCommitment.toString("hex"),
        }),
      );

      const fetched = await resolved.fetch({
        headerHash,
        daCommitment: proof.daCommitment,
      });
      expect(fetched.payloadEnvelopeCbor.equals(envelope)).toBe(true);
      expect(fetched.payloadInnerCbor.equals(innerBytes)).toBe(true);
      expect(fetched.daCommitment.equals(proof.daCommitment)).toBe(true);
    } finally {
      await server.close();
    }
  });

  it("caches Celestia reader and publisher on process.env and invalidates when CELESTIA_AUTH_TOKEN changes", async () => {
    const server = new MockCelestiaServer({ authToken: "expected-secret" });
    await server.start();
    const prevUrl = process.env.CELESTIA_RPC_URL;
    const prevToken = process.env.CELESTIA_AUTH_TOKEN;
    try {
      const namespaceHex = userNamespaceV0(Buffer.from("midgard2")).toString(
        "hex",
      );
      const deploymentIdentity = {
        kind: "manifest" as const,
        hubOraclePolicyId: "44".repeat(28),
        manifest: {
          da: {
            scheme: "celestia-v1" as const,
            namespaceHex,
            maxBlobBytes: 1_800_000,
            envelopeEncoding: "zstd" as const,
            zstdLevel: 3,
          },
          availabilityChallenge: null,
          contracts: {
            daVerifierWithdraw: { scriptHash: "55".repeat(28) },
          },
        },
      };
      const fakeLucid = {} as never;
      const fakeContracts = {
        daParamsGovernor: { policyId: "11".repeat(28) } as never,
        daBondPool: { policyId: "33".repeat(28) } as never,
        daVerifier: { withdrawalScriptHash: "55".repeat(28) } as never,
      };

      process.env.CELESTIA_RPC_URL = server.url;
      process.env.CELESTIA_AUTH_TOKEN = "wrong-secret";

      const badReader1 = resolveCelestiaDaReader(deploymentIdentity as never);
      const badReader2 = resolveCelestiaDaReader(deploymentIdentity as never);
      expect(badReader1).toBeDefined();
      expect(badReader2).toBe(badReader1);
      expect((await badReader1!.preflight()).ok).toBe(false);

      const badPub1 = await resolveSequencerDaPublisher({
        contracts: fakeContracts,
        deploymentIdentity: deploymentIdentity as never,
        lucid: fakeLucid,
      });
      const badPub2 = await resolveSequencerDaPublisher({
        contracts: fakeContracts,
        deploymentIdentity: deploymentIdentity as never,
        lucid: fakeLucid,
      });
      expect(badPub2).toBe(badPub1);
      expect((await badPub1.preflight()).ok).toBe(false);

      process.env.CELESTIA_AUTH_TOKEN = "expected-secret";

      const goodReader = resolveCelestiaDaReader(deploymentIdentity as never);
      expect(goodReader).toBeDefined();
      expect(goodReader).not.toBe(badReader1);
      expect((await goodReader!.preflight()).ok).toBe(true);

      const goodPub = await resolveSequencerDaPublisher({
        contracts: fakeContracts,
        deploymentIdentity: deploymentIdentity as never,
        lucid: fakeLucid,
      });
      expect(goodPub).not.toBe(badPub1);
      expect((await goodPub.preflight()).ok).toBe(true);
    } finally {
      if (prevUrl === undefined) delete process.env.CELESTIA_RPC_URL;
      else process.env.CELESTIA_RPC_URL = prevUrl;
      if (prevToken === undefined) delete process.env.CELESTIA_AUTH_TOKEN;
      else process.env.CELESTIA_AUTH_TOKEN = prevToken;
      await server.close();
    }
  });
});
