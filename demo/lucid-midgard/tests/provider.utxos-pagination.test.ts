import { describe, expect, it } from "vitest";

import {
  encodeMidgardTxOutput,
  MidgardNodeProvider,
  outRefToCbor,
  ProviderPayloadError,
} from "../src/index.js";
import {
  address,
  encodedUtxo,
  jsonResponse,
  makeProvider,
  outRef,
} from "./provider.protocol-info.js";

describe("MidgardNodeProvider.getUtxos pagination", () => {
  it("follows nextCursor across pages and rejects repeating cursors", async () => {
    const outRef2 = { txHash: "22".repeat(32), outputIndex: 1 };
    const seenCursors: (string | null)[] = [];
    const provider: MidgardNodeProvider = await makeProvider(async (input) => {
      const url = new URL(String(input));
      expect(url.pathname).toBe("/utxos");
      expect(url.searchParams.get("address")).toBe(address);
      const cursor = url.searchParams.get("cursor");
      seenCursors.push(cursor);
      if (cursor === null) {
        return jsonResponse({
          utxos: [encodedUtxo()],
          nextCursor: "cursor-page-2",
        });
      }
      expect(cursor).toBe("cursor-page-2");
      return jsonResponse({
        utxos: [
          {
            outref: outRefToCbor(outRef2).toString("hex"),
            outputCbor: encodeMidgardTxOutput(address, {
              lovelace: 3_000_000n,
            }).toString("hex"),
          },
        ],
        nextCursor: null,
      });
    });

    const utxos = await provider.getUtxos(address);
    expect(seenCursors).toEqual([null, "cursor-page-2"]);
    expect(utxos.map((u) => `${u.txHash}#${u.outputIndex.toString()}`)).toEqual(
      [
        `${outRef.txHash}#${outRef.outputIndex.toString()}`,
        `${outRef2.txHash}#${outRef2.outputIndex.toString()}`,
      ],
    );

    const looping = await makeProvider(async () =>
      jsonResponse({ utxos: [encodedUtxo()], nextCursor: "stuck-cursor" }),
    );
    await expect(looping.getUtxos(address)).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );

    const malformed = await makeProvider(async () =>
      jsonResponse({ utxos: [encodedUtxo()], nextCursor: 123 }),
    );
    await expect(malformed.getUtxos(address)).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
  });
});
