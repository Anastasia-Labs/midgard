import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  encodeDaAttestationSignatureWitnesses,
} from "../src/index.js";

describe("da_verifier unit codecs and witness packing", () => {
  it("packs Ed25519 signature witnesses in strictly ascending signer-index order", async () => {
    const packed = await Effect.runPromise(
      encodeDaAttestationSignatureWitnesses([
        { signerIndex: 2, signatureHex: "bb".repeat(64) },
        { signerIndex: 0, signatureHex: "aa".repeat(64) },
      ]),
    );
    expect(packed).toBe(`00${"aa".repeat(64)}02${"bb".repeat(64)}`);

    const dup = await Effect.runPromise(
      Effect.either(
        encodeDaAttestationSignatureWitnesses([
          { signerIndex: 1, signatureHex: "aa".repeat(64) },
          { signerIndex: 1, signatureHex: "bb".repeat(64) },
        ]),
      ),
    );
    expect(dup._tag).toBe("Left");
    if (dup._tag === "Left") {
      expect(dup.left.reason).toBe("duplicate_signature_witness");
    }
  });

  it("round-trips 40-byte Celestia commitments and rejects invalid heights/lengths", () => {
    const shareCommitment = Buffer.alloc(32, 0x7a);
    const encoded = encodeCelestiaDaCommitment(1_234_567n, shareCommitment);
    expect(encoded).toHaveLength(40);
    expect(decodeCelestiaDaCommitment(encoded)).toEqual({
      height: 1_234_567n,
      shareCommitment,
    });
    expect(() => encodeCelestiaDaCommitment(0n, shareCommitment)).toThrow();
    expect(() => encodeCelestiaDaCommitment(1n, Buffer.alloc(31))).toThrow();
    expect(() => decodeCelestiaDaCommitment(Buffer.alloc(39))).toThrow();
    expect(() => decodeCelestiaDaCommitment(Buffer.alloc(40))).toThrow();
  });
});
