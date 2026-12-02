import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  CelestiaDaBackend,
  HttpCelestiaRpcAdapter,
  userNamespaceV0,
} from "@al-ft/midgard-da";
import { MockCelestiaServer } from "@al-ft/midgard-da/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { describe, expect, it } from "vitest";

import {
  resolveSequencerDaPublisher,
  setSequencerDaPublisherOverride,
} from "../src/da/da-backend.js";
import { buildRealDaVerifierValidator } from "../src/services/midgard-contracts.build-real-hub-oracle-validator.js";
import { TEST_AVAILABILITY_PARAMETERS } from "./helpers/availability-challenge.js";

describe("modular DA backend (celestia-v1) in mg-sequencer", () => {
  it("resolves CelestiaDaBackend against MockCelestiaServer, publishes a DaCommitProof, and verifies round-trip fetch", async () => {
    const server = new MockCelestiaServer();
    await server.start();
    try {
      const celestiaVerifier = await (async () => {
        const { Effect } = await import("effect");
        return Effect.runPromise(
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
      })();

      const namespace = userNamespaceV0(Buffer.from("midgard1"));
      const backend = new CelestiaDaBackend({
        deploymentIdentity: "22".repeat(28),
        verifierScriptHash: celestiaVerifier.withdrawalScriptHash,
        namespace,
        rpc: new HttpCelestiaRpcAdapter({ url: server.url }),
        verifyEmbeddedHeader: false,
      });

      setSequencerDaPublisherOverride(backend);
      try {
        const resolved = await resolveSequencerDaPublisher({
          contracts: {
            daParamsGovernor: { policyId: "11".repeat(28) } as never,
            daBondPool: { policyId: "33".repeat(28) } as never,
            daVerifier: celestiaVerifier,
          },
          hubOraclePolicyId: "22".repeat(28),
          lucid: {} as never,
        });

        expect(resolved.scheme).toBe("celestia-v1");
        expect(resolved.availabilityChallenge).toBeUndefined();

        const preflight = await resolved.preflight();
        expect(preflight.ok).toBe(true);
        expect(preflight.scheme).toBe("celestia-v1");

        const headerHash = "ab".repeat(28);
        const innerBytes = Buffer.from("deadbeefcafebabe", "hex");
        const envelope = await wrapDaPayload(innerBytes, {
          mode: "identity",
        });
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
          newBlockOutputIndex: 0,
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
        expect(SDKDa.buildCelestiaDaVerifierValidator !== undefined).toBe(true);

        const fetched = await resolved.fetch({
          headerHash,
          daCommitment: proof.daCommitment,
        });
        expect(fetched.payloadEnvelopeCbor.equals(envelope)).toBe(true);
        expect(fetched.daCommitment.equals(proof.daCommitment)).toBe(true);
      } finally {
        setSequencerDaPublisherOverride(undefined);
      }
    } finally {
      await server.close();
    }
  });
});
