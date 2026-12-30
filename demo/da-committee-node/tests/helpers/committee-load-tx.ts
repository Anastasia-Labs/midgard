import {
  createHash,
  createPrivateKey,
  createPublicKey,
  sign,
} from "node:crypto";

import {
  computeHash28,
  computeMidgardNativeTxId,
  computeScriptIntegrityHashForLanguages,
  deriveMidgardNativeTxCompact,
  deriveMidgardNativeTxWitnessSetCompact,
  EMPTY_CBOR_LIST,
  EMPTY_NULL_ROOT,
  encodeCbor,
  encodeCborBytes,
  encodeMidgardFieldPreimageForField,
  encodeMidgardNativeTxCanonical,
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  encodeMidgardVersionedScriptListPreimage,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
} from "@al-ft/midgard-core";

const PKCS8_ED25519_PREFIX = Buffer.from(
  "302e020100300506032b657004220420",
  "hex",
);

const plutus = encodeMidgardVersionedScriptListPreimage([
  {
    language: "PlutusV3",
    scriptBytes: Buffer.from("5101010023259800a518a4d136564004ae69", "hex"),
  },
]);

/** Canonical Plutus Data byte-string CBOR (chunked indefinite at 64B above 64B). */
const encodePlutusBytes = (bytes: Buffer): Buffer => {
  if (bytes.length <= 64) return encodeCborBytes(bytes);
  const chunks: Buffer[] = [Buffer.of(0x5f)];
  for (let offset = 0; offset < bytes.length; offset += 64) {
    chunks.push(encodeCborBytes(bytes.subarray(offset, offset + 64)));
  }
  chunks.push(Buffer.of(0xff));
  return Buffer.concat(chunks);
};

// Deterministic, individually signed DA shapes, without executing a ledger.
// Three transfers, one multi-asset transfer and one script spend per five.
// Give redeemers independent bytes so compression cannot deduplicate them.
// Uses native node:crypto Ed25519 + pure CBOR (byte-for-byte identical to
// CML.PrivateKey/EnterpriseAddress/make_vkey_witness and Data.to).
export function loadTransaction(nonce: number, redeemerBytes: number) {
  const hash = (label: string, length = 32) =>
    createHash("shake256", { outputLength: length })
      .update(`da-load:${nonce}:${label}`)
      .digest();
  const privKey = createPrivateKey({
    key: Buffer.concat([PKCS8_ED25519_PREFIX, hash("key")]),
    format: "der",
    type: "pkcs8",
  });
  const pubDer = createPublicKey(privKey).export({
    format: "der",
    type: "spki",
  });
  const pubRaw = pubDer.subarray(pubDer.length - 32);
  const address = Buffer.concat([Buffer.of(0x60), computeHash28(pubRaw)]);
  const asset = nonce % 5 === 3;
  const script = nonce % 5 === 4;
  const inputs = Array.from({ length: script ? 2 : 1 }, (_, i) =>
    encodeMidgardSpendInputItem({ txId: hash(`input-${i}`), outputIndex: 0 }),
  ).sort(Buffer.compare);
  const outputs = [
    address,
    Buffer.concat([Buffer.from([0x60]), hash("recipient", 28)]),
  ].map((to, index) =>
    encodeMidgardTxOutput({
      address: to,
      value: {
        lovelace: index === 0 ? 89_990_000n : 10_000_000n,
        assets:
          asset && index === 1
            ? new Map([
                [
                  hash("policy", 28).toString("hex"),
                  new Map([[hash("asset", 16).toString("hex"), 1n]]),
                ],
              ])
            : new Map(),
      },
    }),
  );
  const witnesses = {
    addrTxWitsPreimageCbor: EMPTY_CBOR_LIST,
    scriptTxWitsPreimageCbor: script ? plutus : EMPTY_CBOR_LIST,
    redeemerTxWitsPreimageCbor: script
      ? encodeMidgardFieldPreimageForField({
          fieldIndex: 8,
          items: [
            {
              purpose: "Spend",
              index: 0n,
              redeemerCbor: encodePlutusBytes(hash("redeemer", redeemerBytes)),
              executionUnits: { memory: 300_000n, steps: 2_000_000n },
            },
          ],
        })
      : EMPTY_CBOR_LIST,
  };
  const body = {
    spendInputsPreimageCbor: encodeCbor(inputs),
    referenceInputsPreimageCbor: EMPTY_CBOR_LIST,
    outputsPreimageCbor: encodeCbor(outputs),
    fee: 10_000n,
    validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
    validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
    requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
    requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
    mintPreimageCbor: EMPTY_CBOR_LIST,
    scriptIntegrityHash: script
      ? computeScriptIntegrityHashForLanguages(
          deriveMidgardNativeTxWitnessSetCompact(witnesses).redeemerTxWitsHash,
          ["PlutusV3"],
        )
      : EMPTY_NULL_ROOT,
    auxiliaryDataHash: EMPTY_NULL_ROOT,
    networkId: 0n,
  };
  const txId = computeMidgardNativeTxId(
    deriveMidgardNativeTxCompact(body, witnesses, "TxIsValid"),
  );
  const signature = sign(null, txId, privKey);
  const txCbor = encodeMidgardNativeTxCanonical({
    version: MIDGARD_NATIVE_TX_VERSION,
    validity: "TxIsValid",
    body,
    witnessSet: {
      ...witnesses,
      addrTxWitsPreimageCbor: encodeCbor([encodeCbor([pubRaw, signature])]),
    },
  });
  return { txId, txCbor, fee: body.fee };
}
