import { describe, expect, it } from "vitest";

import {
  encodeCborArrayRaw,
  encodeCborBytes,
  encodeCborMapRaw,
  encodeCborUnsigned,
} from "../src/codec/cbor.js";
import {
  decodeMidgardAddressBytes,
  decodeMidgardDatum,
  decodeMidgardTxOutput,
  decodeMidgardValue,
  decodeMidgardVersionedScript,
  encodeMidgardAddressText,
  encodeMidgardTxOutput,
  encodeMidgardValue,
  encodeMidgardVersionedScript,
  hashMidgardVersionedScript,
  MIDGARD_PROTECTED_ADDRESS_HEADER_MASK,
  midgardAddressFromText,
  type MidgardTxOutput,
  protectMidgardAddress,
  validateMidgardAddressTextNetwork,
} from "../src/codec/index.js";

const unprotectedAddress =
  "addr1q9ynxme7c0tcmmvgk2tjuv63aw7zk9tk6yqkaqd48ulhkyl5f6v47dp5rc7286z5f57339d0c79khw4y3lwxzm8ywkzs02spk6";

const sampleOutput = (): MidgardTxOutput => ({
  address: midgardAddressFromText(unprotectedAddress),
  value: {
    lovelace: 2_000_000n,
    assets: new Map([
      [
        "00".repeat(28),
        new Map([
          ["", 1n],
          ["746f6b656e", 7n],
        ]),
      ],
    ]),
  },
  datum: {
    kind: "inline",
    cbor: Buffer.from("01", "hex"),
  },
  script_ref: {
    language: "MidgardV1",
    scriptBytes: Buffer.from("010203", "hex"),
  },
});

describe("Midgard output codec", () => {
  it("derives protected state from the address header bit and Bech32 text", () => {
    const unprotectedBytes = midgardAddressFromText(unprotectedAddress);
    const protectedAddress = protectMidgardAddress(unprotectedBytes);
    const protectedText = encodeMidgardAddressText(protectedAddress);

    expect(validateMidgardAddressTextNetwork(protectedAddress)).toBe("addr");
    expect(protectedText).toBe(
      "addr1p9ynxme7c0tcmmvgk2tjuv63aw7zk9tk6yqkaqd48ulhkyl5f6v47dp5rc7286z5f57339d0c79khw4y3lwxzm8ywkzsuegces",
    );
    expect(protectedAddress[0]).toBe(
      unprotectedBytes[0] | MIDGARD_PROTECTED_ADDRESS_HEADER_MASK,
    );
    expect(protectedAddress[0] & 0xf0).toBe(unprotectedBytes[0] & 0xf0);
    expect(
      decodeMidgardAddressBytes(midgardAddressFromText(protectedText)),
    ).toMatchObject({
      protected: true,
      networkId: 1,
    });
  });

  it("rejects old bit-7 protected address headers", () => {
    const oldProtectedBytes = Buffer.from(
      midgardAddressFromText(unprotectedAddress),
    );
    oldProtectedBytes[0] |= 0x80;

    expect(() => decodeMidgardAddressBytes(oldProtectedBytes)).toThrow(
      /Unsupported Midgard address family/,
    );
  });

  it("decodes foreign network nibbles so network-id fraud remains provable", () => {
    const network2 = Buffer.from(midgardAddressFromText(unprotectedAddress));
    network2[0] = (network2[0] & 0xf0) | 0x02;
    expect(decodeMidgardAddressBytes(network2)).toMatchObject({
      protected: false,
      networkId: 2,
    });
    expect(() => validateMidgardAddressTextNetwork(network2)).toThrow(
      /Unsupported Midgard address network id/,
    );
    expect(() => encodeMidgardAddressText(network2)).toThrow(
      /Unsupported Midgard address network id/,
    );

    // Raw nibble 15 carries Midgard's protection bit and decodes to the
    // underlying foreign network 7. It must remain inspectable as fraud.
    const network15 = Buffer.from(midgardAddressFromText(unprotectedAddress));
    network15[0] = (network15[0] & 0xf0) | 0x0f;
    expect(decodeMidgardAddressBytes(network15)).toMatchObject({
      protected: true,
      networkId: 7,
    });
    expect(() => encodeMidgardAddressText(network15)).toThrow(
      /Unsupported Midgard address network id/,
    );
  });

  it("round trips output CBOR byte-exactly", () => {
    const encoded = encodeMidgardTxOutput(sampleOutput());
    const decoded = decodeMidgardTxOutput(encoded);

    expect(encodeMidgardTxOutput(decoded)).toEqual(encoded);
  });

  it("uses the exact Aiken serialiseData framing for inline datums", () => {
    expect(decodeMidgardDatum(Buffer.from("d87b9f182aff", "hex")).cbor).toEqual(
      Buffer.from("d87b9f182aff", "hex"),
    );
    expect(decodeMidgardDatum(Buffer.from("a24111014002", "hex")).cbor).toEqual(
      Buffer.from("a24111014002", "hex"),
    );
    expect(decodeMidgardDatum(Buffer.from("a24002411101", "hex")).cbor).toEqual(
      Buffer.from("a24002411101", "hex"),
    );

    expect(() => decodeMidgardDatum(Buffer.from("d87b81182a", "hex"))).toThrow(
      /not canonical/u,
    );
    expect(() =>
      decodeMidgardDatum(Buffer.from("bf4111014002ff", "hex")),
    ).toThrow(/not canonical/u);
  });

  it("recovers MidgardV1 script-ref version from bytes", () => {
    const encoded = encodeMidgardVersionedScript({
      language: "MidgardV1",
      scriptBytes: Buffer.from("4d494447415244", "hex"),
    });

    expect(decodeMidgardVersionedScript(encoded)).toEqual({
      language: "MidgardV1",
      scriptBytes: Buffer.from("4d494447415244", "hex"),
    });
  });

  it("uses the Cardano PlutusV3 script-ref tag for PlutusV3 payloads", () => {
    const scriptBytes = Buffer.from("010203", "hex");
    const encoded = encodeMidgardVersionedScript({
      language: "PlutusV3",
      scriptBytes,
    });

    expect(encoded.subarray(0, 2).toString("hex")).toBe("8203");
    expect(decodeMidgardVersionedScript(encoded).language).toBe("PlutusV3");
    expect(
      hashMidgardVersionedScript({
        language: "PlutusV3",
        scriptBytes,
      }),
    ).toBe("8b8c11dcad0af38c40d742ed155b4c938acc5507a0ecbcfcea36496a");
  });

  it("pins the MidgardV1 script tag and hash prefix and rejects unknown tags", () => {
    const scriptBytes = Buffer.from("010203", "hex");
    const encoded = encodeMidgardVersionedScript({
      language: "MidgardV1",
      scriptBytes,
    });

    expect(encoded.subarray(0, 3).toString("hex")).toBe("821880");
    expect(
      hashMidgardVersionedScript({
        language: "MidgardV1",
        scriptBytes,
      }),
    ).toBe("760b621a49505853e1f4562d126e185f78483932825e0fb077a1ed80");
    expect(() =>
      decodeMidgardVersionedScript(
        encodeCborArrayRaw([
          encodeCborUnsigned(129n),
          encodeCborBytes(scriptBytes),
        ]),
      ),
    ).toThrow(/Unsupported Midgard versioned script tag/u);
  });

  it("rejects structurally invalid tag-0 native reference-script bytes", () => {
    // The #633 probe: language_tag 0 with payload de ad ff, which is not
    // Midgard native-script CBOR. The staged on-chain machine and this codec
    // reject it; the one-shot `ledger_output_v1.parse_script_ref` accepts it.
    expect(() =>
      decodeMidgardVersionedScript(Buffer.from("820043deadff", "hex")),
    ).toThrow(/Reserved CBOR additional-info value/u);

    const probeOutput = Buffer.from(
      `a300581d60${"aa".repeat(28)}018200a003820043deadff`,
      "hex",
    );
    expect(() => decodeMidgardTxOutput(probeOutput)).toThrow(
      /Reserved CBOR additional-info value/u,
    );
  });

  it("rejects non-canonical value policy ordering", () => {
    const assetMap = (quantity: bigint) =>
      encodeCborMapRaw([
        [encodeCborBytes(Buffer.alloc(0)), encodeCborUnsigned(quantity)],
      ]);
    const nonCanonical = encodeCborArrayRaw([
      encodeCborUnsigned(0n),
      encodeCborMapRaw([
        [encodeCborBytes(Buffer.alloc(28, 2)), assetMap(1n)],
        [encodeCborBytes(Buffer.alloc(28, 1)), assetMap(1n)],
      ]),
    ]);

    expect(() => decodeMidgardValue(nonCanonical)).toThrow(
      /Value policies must be sorted/,
    );
  });

  it("orders asset names by plain bytes, as on Cardano", () => {
    const policyId = "55".repeat(28);
    const encoded = encodeMidgardValue({
      lovelace: 0n,
      assets: new Map([
        [
          policyId,
          new Map([
            ["ff", 1n],
            ["0000", 2n],
          ]),
        ],
      ]),
    });
    expect([
      ...decodeMidgardValue(encoded).assets.get(policyId)!.keys(),
    ]).toStrictEqual(["0000", "ff"]);

    const nonCanonical = encodeCborArrayRaw([
      encodeCborUnsigned(0n),
      encodeCborMapRaw([
        [
          encodeCborBytes(Buffer.alloc(28, 0x55)),
          encodeCborMapRaw([
            [encodeCborBytes(Buffer.from("ff", "hex")), encodeCborUnsigned(1n)],
            [
              encodeCborBytes(Buffer.from("0000", "hex")),
              encodeCborUnsigned(2n),
            ],
          ]),
        ],
      ]),
    ]);
    expect(() => decodeMidgardValue(nonCanonical)).toThrow(
      /sorted by raw asset name bytes/,
    );
  });

  it("decodes an output whose asset names disagree with CBOR key order", () => {
    // "4141" precedes "42" in plain byte order but follows it in CBOR's
    // length-first map-key order; the output decoder must use the former.
    const output: MidgardTxOutput = {
      ...sampleOutput(),
      value: {
        lovelace: 2_000_000n,
        assets: new Map([
          [
            "55".repeat(28),
            new Map([
              ["42", 1n],
              ["4141", 2n],
            ]),
          ],
        ]),
      },
    };
    const decoded = decodeMidgardTxOutput(encodeMidgardTxOutput(output));
    expect([
      ...decoded.value.assets.get("55".repeat(28))!.keys(),
    ]).toStrictEqual(["4141", "42"]);
  });

  it("rejects non-canonical value encoding on decode-to-encode mismatch", () => {
    const nonMinimalCoin = Buffer.from([0x82, 0x18, 0x01, 0xa0]);

    expect(() => decodeMidgardValue(nonMinimalCoin)).toThrow();
  });
});
