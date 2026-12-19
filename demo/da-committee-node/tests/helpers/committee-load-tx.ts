import { createHash } from "node:crypto";

import {
  computeMidgardNativeTxId,
  computeScriptIntegrityHashForLanguages,
  deriveMidgardNativeTxCompact,
  deriveMidgardNativeTxWitnessSetCompact,
  EMPTY_CBOR_LIST,
  EMPTY_NULL_ROOT,
  encodeCbor,
  encodeMidgardFieldPreimageForField,
  encodeMidgardNativeTxCanonical,
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  encodeMidgardVersionedScriptListPreimage,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
} from "@al-ft/midgard-core";
import { CML, Data } from "@lucid-evolution/lucid";

const plutus = encodeMidgardVersionedScriptListPreimage([
  {
    language: "PlutusV3",
    scriptBytes: Buffer.from("5101010023259800a518a4d136564004ae69", "hex"),
  },
]);

// Deterministic, individually signed DA shapes, without executing a ledger.
// Three transfers, one multi-asset transfer and one script spend per five.
// Give redeemers independent bytes so compression cannot deduplicate them.
export function loadTransaction(nonce: number, redeemerBytes: number) {
  const hash = (label: string, length = 32) =>
    createHash("shake256", { outputLength: length })
      .update(`da-load:${nonce}:${label}`)
      .digest();
  const signer = CML.PrivateKey.from_normal_bytes(hash("key"));
  const address = Buffer.from(
    CML.EnterpriseAddress.new(
      0,
      CML.Credential.new_pub_key(signer.to_public().hash()),
    )
      .to_address()
      .to_raw_bytes(),
  );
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
              redeemerCbor: Buffer.from(
                Data.to(hash("redeemer", redeemerBytes).toString("hex")),
                "hex",
              ),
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
  const signature = CML.make_vkey_witness(
    CML.TransactionHash.from_raw_bytes(txId),
    signer,
  );
  const txCbor = encodeMidgardNativeTxCanonical({
    version: MIDGARD_NATIVE_TX_VERSION,
    validity: "TxIsValid",
    body,
    witnessSet: {
      ...witnesses,
      addrTxWitsPreimageCbor: encodeCbor([
        Buffer.from(signature.to_cbor_bytes()),
      ]),
    },
  });
  return { txId, txCbor, fee: body.fee };
}
