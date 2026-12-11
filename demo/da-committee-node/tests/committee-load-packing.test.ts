import { deriveMidgardNativeTxProofSource } from "@al-ft/midgard-core/codec";
import { concatDaBlobs } from "@al-ft/midgard-core/da-blob";
import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  decodeCanonicalTransactionLeaf,
  L2TransactionSource,
} from "@al-ft/midgard-sdk/core";
import { decodeDaBlockView } from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";
import { expect, it } from "vitest";

import { checkBlob } from "../src/da/blob-check.js";
import { cutBlobs } from "./helpers.da-blocks.js";
import { mixedEntries } from "./helpers/committee-load-block.js";

it.each([32, 1152])(
  "pairs compress better with identical committee inputs and SDK reconstruction (%i-byte redeemers)",
  async (size) => {
    const { transactions, entries } = mixedEntries(500, size);
    // One of every workload shape, compared to the general schema encoder
    // and independently derived proof source used by transaction builders.
    for (const { id, bytes } of transactions.slice(0, 5)) {
      const { tx, key, value } = decodeCanonicalTransactionLeaf(bytes);
      const source = deriveMidgardNativeTxProofSource(tx);
      expect(key).toEqual(id);
      expect(value.toString("hex")).toBe(
        aikenSerialisedPlutusDataCbor(
          Data.to(
            {
              tx_id: id.toString("hex"),
              source: {
                compact_cbor: source.compactCbor.toString("hex"),
                witness_set_compact_cbor:
                  source.witnessSetCompactCbor.toString("hex"),
                field_preimage_lengths_cbor:
                  source.fieldPreimageLengthsCbor.toString("hex"),
              },
            },
            L2TransactionSource,
          ),
        ),
      );
    }
    const txs = transactions.map(({ bytes }) => ({
      kind: "transaction" as const,
      tx: bytes,
    }));
    const [paired] = await cutBlobs([...txs, ...entries], Infinity);
    const [grouped] = await cutBlobs(
      [
        ...txs,
        ...entries.filter((e) => e.kind === "transitionStep"),
        ...entries.filter((e) => e.kind === "eventToStep"),
      ],
      Infinity,
    );
    expect(paired!.byteLength).toBeLessThan(grouped!.byteLength);
    const checked = await checkBlob(paired!);
    expect(checked).toEqual(await checkBlob(grouped!));
    const decoded = await decodeDaBlockView(concatDaBlobs([paired!]));
    expect(decoded.transaction_preimages).toHaveLength(txs.length);
    expect(decoded.transition_trace).toHaveLength(txs.length);
    expect(decoded.event_to_step).toHaveLength(txs.length);
    expect(decoded).toEqual(await decodeDaBlockView(concatDaBlobs([grouped!])));
  },
  30_000,
);
