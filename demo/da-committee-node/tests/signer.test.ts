import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  availabilityResponseGeometry,
  buildDaAvailabilityCommitment,
  daAvailabilityAttestationMessage,
} from "@al-ft/midgard-sdk/da";
import { CML, walletFromSeed } from "@lucid-evolution/lucid";
import { blake2b } from "@noble/hashes/blake2.js";
import { beforeAll, describe, expect, it } from "vitest";

import {
  loadDaSigner,
  signDaAttestation,
  validateDaSignerMembership,
  verifyDaSignatureWitness,
} from "../src/signer.js";
import { bytesToHex } from "../src/utils/hex.js";

// The ledger's Ed25519 check is libsodium's, which initialises
// asynchronously; production entry points await it, and so does this file.
beforeAll(() => ledgerEd25519SignatureReady());

const availabilityCommitment = (headerHash: string) =>
  buildDaAvailabilityCommitment({
    deploymentIdentity: "11".repeat(28),
    headerHash,
    payload: Uint8Array.from([1, 2, 3, 4]),
    responseGeometry: availabilityResponseGeometry({
      chunkByteLength: 4095,
      trancheByteLength: 4 * 1024 * 1024,
      maxTrancheCount: 16,
    }),
  });

describe("DA signer", () => {
  it("validates committee membership and produces a stable witness vector", async () => {
    const seed = "00".repeat(31) + "01";
    const signer = await loadDaSigner(`hex:${seed}`);
    const committeeSignersHash = bytesToHex(
      blake2b(Buffer.from(signer.publicKeyHex, "hex"), { dkLen: 32 }),
    );
    const validation = validateDaSignerMembership({
      daParams: {
        committeeHex: signer.publicKeyHex,
        committeeSignersHash,
        threshold: 1,
      },
      signer,
      signerIndex: 0,
    });
    const headerHash = "ab".repeat(28);
    const commitment = availabilityCommitment(headerHash);
    const witness = signDaAttestation({
      signer,
      signerIndex: validation.signerIndex,
      blockTimeMs: 999n,
      availabilityCommitment: commitment,
    });
    expect(witness).toBe(
      "00fac33a325ce181fa6e12141650c6595d6f43cb7c3ce262e997a841af0d537fceab0a0995cf8bfe5e8f0c96512f3f30b4809ad5f6b776ea0bfeff00f46955570f",
    );
    expect(
      verifyDaSignatureWitness({
        publicKeyHex: signer.publicKeyHex,
        blockTimeMs: 999n,
        availabilityCommitment: commitment,
        witnessHex: witness,
      }),
    ).toBe(true);
  });

  it("refuses a signer key at the wrong committee index", async () => {
    const signer = await loadDaSigner(`hex:${"00".repeat(31)}01`);
    expect(() =>
      validateDaSignerMembership({
        daParams: {
          committeeHex: "ff".repeat(32),
          committeeSignersHash: bytesToHex(
            blake2b(Buffer.from("ff".repeat(32), "hex"), { dkLen: 32 }),
          ),
          threshold: 1,
        },
        signer,
        signerIndex: 0,
      }),
    ).toThrow(/does not match/);
  });

  it("loads the Midgard demo Cardano payment key from a seed phrase", async () => {
    const seedPhrase =
      "abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon about";
    const wallet = walletFromSeed(seedPhrase, { network: "Preprod" });
    const cardanoPrivateKey = CML.PrivateKey.from_bech32(wallet.paymentKey);
    const signer = await loadDaSigner(`cardano-seed:${seedPhrase}`);
    const headerHash = "cd".repeat(28);
    const commitment = availabilityCommitment(headerHash);
    const witness = signDaAttestation({
      signer,
      signerIndex: 0,
      blockTimeMs: 999n,
      availabilityCommitment: commitment,
    });

    expect(signer.publicKeyHex).toBe(
      Buffer.from(cardanoPrivateKey.to_public().to_raw_bytes()).toString("hex"),
    );
    expect(witness.slice(2)).toBe(
      cardanoPrivateKey
        .sign(Buffer.from(daAvailabilityAttestationMessage(commitment, 999n)))
        .to_hex(),
    );
  });
});
