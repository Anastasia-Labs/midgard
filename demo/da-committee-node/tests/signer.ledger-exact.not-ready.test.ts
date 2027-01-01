import { describe, expect, it, vi } from "vitest";

import {
  loadDaSigner,
  signDaAttestation,
  verifyDaSignatureWitness,
} from "../src/signer.js";
import { commitment } from "./helpers/availability-challenge.js";

/**
 * Until libsodium has initialised there is no Ed25519 answer: the committee's
 * witness checks raise, and none reports a witness as invalid. libsodium here
 * never initialises, and nothing in this file waits for it.
 */
vi.mock(
  "../../midgard-core/node_modules/libsodium-wrappers-sumo",
  async (importOriginal) => {
    const actual = (await importOriginal<{ default: object }>()).default;
    return {
      default: new Proxy(actual, {
        get: (target, key, receiver) =>
          key === "ready"
            ? new Promise<never>(() => undefined)
            : (Reflect.get(target, key, receiver) as unknown),
      }),
    };
  },
);

// The native addon is hidden from this file, so the verifier initialises
// libsodium's WebAssembly build, whose initialisation the mock above sets.
vi.mock("../../midgard-core/node_modules/sodium-native", () => {
  throw new Error("sodium-native is hidden from this file");
});

describe("DA attestation witness verification before libsodium initialises", () => {
  it("raises from the witness check", async () => {
    const signer = await loadDaSigner(`hex:${"00".repeat(31)}01`);
    const signature = signDaAttestation({
      signer,
      signerIndex: 0,
      blockTimeMs: 999n,
      availabilityCommitment: commitment,
    });
    const brokenWitness = `00${"01".repeat(64)}`;

    for (const witnessHex of [signature, brokenWitness]) {
      expect(() =>
        verifyDaSignatureWitness({
          publicKeyHex: signer.publicKeyHex,
          blockTimeMs: 999n,
          availabilityCommitment: commitment,
          witnessHex,
        }),
      ).toThrow();
    }
  });
});
