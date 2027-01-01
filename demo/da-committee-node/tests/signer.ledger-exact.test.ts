import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { daAvailabilityAttestationMessage } from "@al-ft/midgard-sdk/da";
import { beforeAll, describe, expect, it } from "vitest";

import {
  ledgerEd25519Verdict,
  namedEd25519Vectors,
  ownKeyIdentityRSignature,
  signerPublicKey,
} from "../../midgard-validation/tests/ed25519-ledger-vectors.js";
import {
  loadDaSigner,
  signDaAttestation,
  verifyDaSignatureWitness,
} from "../src/signer.js";
import { commitment } from "./helpers/availability-challenge.js";

/**
 * The committee accepts a DA attestation witness exactly when the on-chain
 * attestation check does: `verify_ed25519_signature` over the attestation
 * message, the committee key and the 64 bytes after the signer index
 * (onchain/aiken/validators/da-verifier.ak).
 */
const SEED = Buffer.from(`${"00".repeat(31)}01`, "hex");
const message = Buffer.from(daAvailabilityAttestationMessage(commitment, 999n));
const publicKeyHex = signerPublicKey(SEED).toString("hex");
const witnessHex = (signature: Buffer): string =>
  `00${signature.toString("hex")}`;

beforeAll(() => ledgerEd25519SignatureReady());

describe("DA attestation witness verification", () => {
  it("accepts the committee member's own witness", async () => {
    const signer = await loadDaSigner("hex:" + SEED.toString("hex"));
    expect(
      verifyDaSignatureWitness({
        publicKeyHex,
        blockTimeMs: 999n,
        availabilityCommitment: commitment,
        witnessHex: signDaAttestation({
          signer,
          signerIndex: 0,
          blockTimeMs: 999n,
          availabilityCommitment: commitment,
        }),
      }),
    ).toBe(true);
  });

  it("refuses the member's own key with R the identity, as the ledger does", async () => {
    const signature = ownKeyIdentityRSignature(SEED, message);
    const vkey = Buffer.from(publicKeyHex, "hex");
    expect(
      ledgerEd25519Verdict({ label: "identity R", vkey, message, signature }),
    ).toBe(false);

    expect(
      verifyDaSignatureWitness({
        publicKeyHex,
        blockTimeMs: 999n,
        availabilityCommitment: commitment,
        witnessHex: witnessHex(signature),
      }),
    ).toBe(false);
  });

  it("answers as the ledger does on every named vector over the attestation message", () => {
    const vectors = namedEd25519Vectors(message).filter(
      ({ vkey, signature }) => vkey.length === 32 && signature.length === 64,
    );
    expect(vectors.length).toBeGreaterThan(100);
    const disagreements = vectors.filter(
      (vector) =>
        verifyDaSignatureWitness({
          publicKeyHex: vector.vkey.toString("hex"),
          blockTimeMs: 999n,
          availabilityCommitment: commitment,
          witnessHex: witnessHex(vector.signature),
        }) !== ledgerEd25519Verdict(vector),
    );
    expect(disagreements.map(({ label }) => label)).toEqual([]);
    expect(
      vectors.some((vector) => ledgerEd25519Verdict(vector)) &&
        vectors.some((vector) => !ledgerEd25519Verdict(vector)),
    ).toBe(true);
  });
});
