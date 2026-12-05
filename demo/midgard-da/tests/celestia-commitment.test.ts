import { describe, expect, it } from "vitest";

import {
  sharesForBlob,
  subtreeWidth,
} from "../src/engine/celestia-commitment.js";
import {
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  shareCommitment,
  shareCommitmentV0,
  userNamespaceV0,
  validateUserNamespace,
} from "../src/index.js";

const b64 = (value: string): Buffer => Buffer.from(value, "base64");

describe("Celestia v0 namespace and sparse share geometry", () => {
  it("computes exact share counts and ADR-013 subtree widths", () => {
    expect(sharesForBlob(1, false)).toBe(1);
    expect(sharesForBlob(478, false)).toBe(1);
    expect(sharesForBlob(479, false)).toBe(2);
    expect(sharesForBlob(478 + 482, false)).toBe(2);
    expect(sharesForBlob(478 + 482 + 1, false)).toBe(3);
    expect(sharesForBlob(458, true)).toBe(1);
    expect(sharesForBlob(459, true)).toBe(2);

    expect(subtreeWidth(1)).toBe(1);
    expect(subtreeWidth(64)).toBe(1);
    expect(subtreeWidth(65)).toBe(2);
    expect(subtreeWidth(129)).toBe(4);
    expect(subtreeWidth(8193)).toBe(128);
  });

  it("validates v0 user namespaces and refuses reserved/malformed ones", () => {
    const ns = userNamespaceV0(Buffer.from("mdl2"));
    expect(ns.length).toBe(29);
    expect(ns.subarray(25).toString("ascii")).toBe("mdl2");
    expect(ns.subarray(0, 25).every((byte) => byte === 0)).toBe(true);
    expect(validateUserNamespace(ns).equals(ns)).toBe(true);

    expect(() => userNamespaceV0(Buffer.alloc(0))).toThrow();
    expect(() => userNamespaceV0(Buffer.alloc(11, 1))).toThrow();
    // Primary reserved range: 0x00 || 0^27 || 0xff
    expect(() => userNamespaceV0(Buffer.from([4]))).toThrow();
    expect(() => userNamespaceV0(Buffer.from([1, 0]))).not.toThrow();

    const wrongVersion = Buffer.from(ns);
    wrongVersion[0] = 1;
    expect(() => validateUserNamespace(wrongVersion)).toThrow();

    const nonZeroPrefix = Buffer.from(ns);
    nonZeroPrefix[5] = 1;
    expect(() => validateUserNamespace(nonZeroPrefix)).toThrow();

    expect(() => validateUserNamespace(ns.subarray(1))).toThrow();
  });

  it("round-trips 40-byte on-chain Celestia DA commitments", () => {
    const shareComm = Buffer.alloc(32, 0x5c);
    const encoded = encodeCelestiaDaCommitment(987_654_321n, shareComm);
    expect(encoded.length).toBe(40);
    expect(decodeCelestiaDaCommitment(encoded)).toEqual({
      height: 987_654_321n,
      shareCommitment: shareComm,
    });
    expect(() => encodeCelestiaDaCommitment(0n, shareComm)).toThrow();
    expect(() => decodeCelestiaDaCommitment(Buffer.alloc(40))).toThrow();
    expect(() => decodeCelestiaDaCommitment(Buffer.alloc(39))).toThrow();
  });
});

describe("Celestia NMT / RFC-6962 share commitment golden vectors (cross-checked with mdl2-da & celestia-types)", () => {
  it("matches celestia-types 1.3.0 sample_blob", () => {
    const namespace = b64("AAAAAAAAAAAAAAAAAAAAAAAAAAAADCBNOWAP3dM=");
    const data = b64("8fIMqAB+kQo7+LLmHaDya8oH73hxem6lQWX1");
    const expected = b64("D6YGsPWdxR8ju2OcOspnkgPG2abD30pSHxsFdiPqnVk=");
    expect(shareCommitmentV0(namespace, data).equals(expected)).toBe(true);
  });

  it("matches official celestia-node OpenRPC v0.34.4 blob example", () => {
    const namespace = b64("AAAAAAAAAAAAAAAAAAAAAAAAAAAAAMJ/xGlNMdE=");
    const data = b64(
      "z8QyNztvogN7NYU27gI+nJgg1vMJtkK3vbduSDz7/8mhmos37I7duH51kkgouxrsdhdOBJ1431OmipNfVedbtwe6zQ06EbJBl/jk4QwwU3S29YBTUZcUfTzXpEJIuMrYzU6YPxN8Zce/KNdsEIy4zxdfxekXpvsgZMBhf83iYgfHvsFAoJmmCp/ORAUoAFf7tJ7cF8RZyA20ftqRa1uhAmktxIb58abpGTG+TNgq3mjyvswECVykJYqGjqNtInyIx2EQOnVp2q69YHkegdoBvoOKzEFigQTdrL2TZBex4MhkrYt7Zf0DQyNMRkCPL/zKYE3bhvXNWMThWCmhD5TOApzirORXKOTB0nxhjDF/aFYkrS+IKBw1KfJ5isldWvmasJBWwRgDuli6Cty67vMMk7fUUTUf0St6rvQeftSoEVlC1xEw46+h5kIXaWiM0g/EzGIAdZHycUFWCSdnt3p7BS5ttEpSf1d6ZbVYYL2y0XguH41k54JqufEMAw9ukmaF0IbN9Jk6fNefV1dsWTdCP6Mz6e+RTCd9DQGqb2VrsvMzx5uVidLD8ND79pvXgL1VzyhJaMTcjSfZK15jOxLwGh1arZc2gyTNiq2pu6wNz0tdJp+fFU+peG8rHN8=",
    );
    const expected = b64("aHlbp+J9yub6hw/uhK6dP8hBLR2mFy78XNRRdLf2794=");
    expect(shareCommitmentV0(namespace, data).equals(expected)).toBe(true);
  });

  it("matches celestia-types share-version-1 signed blob vectors", () => {
    const ns1 = userNamespaceV0(Buffer.from([1, 2, 3, 4, 5]));
    const signer1 = b64("j71qdnFJas04ncZ4/CazBpFlSWE=");
    const expected1 = b64("AUpLKHYnlrfK0cX6DcGyryFMld1nJia+cjkCwXFTFgA=");
    expect(
      shareCommitment(
        ns1,
        Buffer.from("some data to store on blockchain", "ascii"),
        1,
        signer1,
      ).equals(expected1),
    ).toBe(true);

    const ns2 = b64("AAAAAAAAAAAAAAAAAAAAAAAAALwwSWpxCuQb5+A=");
    const signer2 = b64("Yjc3XldhbdYke5i8aSlggYxCCLE=");
    const expected2 = b64("dujykaNN+Ey7ET3QNdPG0g2uveriBvZusA3fLSOdMKU=");
    expect(
      shareCommitment(ns2, b64("lQnnMKE="), 1, signer2).equals(expected2),
    ).toBe(true);
  });

  it("computes deterministic multi-subtree commitments across ADR-013 thresholds", () => {
    const ns = userNamespaceV0(Buffer.from("midgard"));
    const largeBlob = Buffer.alloc(65 * 482, 0x37); // > 64 shares
    const c1 = shareCommitmentV0(ns, largeBlob);
    const c2 = shareCommitmentV0(ns, largeBlob);
    expect(c1.length).toBe(32);
    expect(c1.equals(c2)).toBe(true);
    const flipped = Buffer.from(largeBlob);
    flipped[flipped.length - 1] ^= 0x01;
    expect(shareCommitmentV0(ns, flipped).equals(c1)).toBe(false);
  });
});
