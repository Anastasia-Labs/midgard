import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";

import {
  loadDaSigner,
  signDaAttestation,
  verifyDaSignatureWitness,
} from "../src/signer.js";
import { commitment } from "./helpers/availability-challenge.js";

/**
 * A failure inside libsodium is a fault of this process, not a verdict on an
 * attestation witness: every committee check raises it, and none reports the
 * witness as invalid because of it.
 */
const injected = vi.hoisted(() => ({ verifyFault: false }));

vi.mock(
  "../../midgard-core/node_modules/sodium-native",
  async (importOriginal) => {
    const actual = (await importOriginal<{ default: object }>()).default;
    return {
      default: new Proxy(actual, {
        get: (target, key, receiver) =>
          key === "crypto_sign_verify_detached" && injected.verifyFault
            ? () => {
                throw new Error("injected libsodium fault");
              }
            : (Reflect.get(target, key, receiver) as unknown),
      }),
    };
  },
);

beforeAll(() => ledgerEd25519SignatureReady());

afterEach(() => {
  injected.verifyFault = false;
});

describe("DA attestation witness verification faults", () => {
  it("raises the verifier's local fault with its cause, and still refuses a wrong witness", async () => {
    const signer = await loadDaSigner("hex:" + "00".repeat(31) + "01");
    const witness = {
      publicKeyHex: signer.publicKeyHex,
      blockTimeMs: 999n,
      availabilityCommitment: commitment,
      witnessHex: signDaAttestation({
        signer,
        signerIndex: 0,
        blockTimeMs: 999n,
        availabilityCommitment: commitment,
      }),
    };
    expect(verifyDaSignatureWitness(witness)).toBe(true);
    injected.verifyFault = true;
    const raised = (() => {
      try {
        verifyDaSignatureWitness(witness);
      } catch (error) {
        return error as Error;
      }
      throw new Error("the witness check returned under a fault");
    })();
    expect(raised.name).toBe("LedgerSignatureVerifierUnavailableError");
    expect(raised.message).toContain("injected libsodium fault");
    expect((raised.cause as Error).message).toBe("injected libsodium fault");

    injected.verifyFault = false;
    const flipped = Buffer.from(witness.witnessHex, "hex");
    flipped[flipped.length - 1] ^= 0x01;
    expect(
      verifyDaSignatureWitness({
        ...witness,
        witnessHex: flipped.toString("hex"),
      }),
    ).toBe(false);
  });
});
