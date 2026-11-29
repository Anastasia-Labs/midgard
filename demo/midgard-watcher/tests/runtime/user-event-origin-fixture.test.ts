import { assetsToValue, CML } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { createSyntheticUserEventOriginFixture } from "../support/user-event-origin-fixture.create-synthetic-user-event-origin-fixture.js";

const policy = "d1".repeat(28);
const address = CML.Address.from_raw_bytes(
  Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 0xe1)]),
).to_bech32();

const makeTransaction = (inputHashes: readonly string[] = [], fee = 1n) => {
  const inputs = CML.TransactionInputList.new();
  for (const hash of inputHashes) {
    inputs.add(
      CML.TransactionInput.new(CML.TransactionHash.from_hex(hash), 0n),
    );
  }
  const datum = CML.PlutusData.from_cbor_hex("9f01ff");
  const datumHash = CML.hash_plutus_data(datum).to_hex();
  const nativeScript = CML.NativeScript.new_script_all(
    CML.NativeScriptList.new(),
  );
  const script = CML.Script.new_native(nativeScript);
  const outputs = CML.TransactionOutputList.new();
  outputs.add(
    CML.TransactionOutput.new(
      CML.Address.from_bech32(address),
      assetsToValue({ lovelace: 3_000_000n, [`${policy}abcd`]: 7n }),
      CML.DatumOption.new_datum(datum),
      script,
    ),
  );
  outputs.add(
    CML.TransactionOutput.new(
      CML.Address.from_bech32(address),
      CML.Value.from_coin(2_000_000n),
      CML.DatumOption.new_hash(CML.DatumHash.from_hex(datumHash)),
    ),
  );
  const body = CML.TransactionBody.new(inputs, outputs, fee);
  const transaction = CML.Transaction.new(
    body,
    CML.TransactionWitnessSet.new(),
    true,
  );
  return {
    txHash: CML.hash_transaction(body).to_hex(),
    cbor: transaction.to_cbor_hex(),
  };
};

describe("synthetic user-event origin fixture", () => {
  it("keeps all pre-initialization reference heights before the native chain", async () => {
    const template = await createSyntheticUserEventOriginFixture();
    const deployment = template.deployment;
    const initialization = template.activationTransactionCbor;
    await template.close();
    const creating = Array.from({ length: 80 }, (_, index) =>
      makeTransaction([], BigInt(index + 1)),
    );
    const fixture = await createSyntheticUserEventOriginFixture({
      published: {
        deployment,
        transactionCbor: initialization,
        creatingTransactions: creating.map(({ cbor }) => ({
          transactionCbor: cbor,
        })),
      },
    });
    try {
      const referenced = creating.at(-1)!;
      const body = CML.Transaction.from_cbor_hex(
        makeTransaction([], 1000n).cbor,
      ).body();
      const references = CML.TransactionInputList.new();
      references.add(
        CML.TransactionInput.new(
          CML.TransactionHash.from_hex(referenced.txHash),
          0n,
        ),
      );
      body.set_reference_inputs(references);
      const target = await fixture.makeBlock({
        transactions: [
          CML.Transaction.new(
            body,
            CML.TransactionWitnessSet.new(),
            true,
          ).to_cbor_hex(),
        ],
      });
      expect(BigInt(target.parentPoint.blockNo) + 1n).toBe(
        BigInt(target.point.blockNo),
      );
      expect(BigInt(fixture.activationBlock.point.blockNo)).toBeGreaterThan(
        2n * BigInt(creating.length),
      );
    } finally {
      await fixture.close();
    }
  });
});
