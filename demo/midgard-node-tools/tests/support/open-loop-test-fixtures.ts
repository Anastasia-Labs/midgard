import { writeFile } from "node:fs/promises";
import { join } from "node:path";

import {
  computeMidgardNativeTxId,
  EMPTY_CBOR_LIST,
  EMPTY_NULL_ROOT,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxCanonical,
  encodeMidgardTxOutput,
  materializeMidgardNativeTxFromCanonical,
  MIDGARD_NATIVE_NETWORK_ID_NONE,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
} from "@al-ft/midgard-core/codec";
import { sha256Hex } from "mg-sequencer/sha256";

import { type OpenLoopCorpusRow } from "../../src/commands/stress-open-loop.js";

export const makeTestClock = (stepMs = 10) => {
  let ms = Date.UTC(2026, 0, 1, 0, 0, 0);
  return {
    now: () => {
      const value = new Date(ms);
      ms += stepMs;
      return value;
    },
  };
};

export const makeOpenLoopCorpusRow = (index: number): OpenLoopCorpusRow => {
  const tx = materializeMidgardNativeTxFromCanonical({
    version: MIDGARD_NATIVE_TX_VERSION,
    validity: "TxIsValid",
    body: {
      spendInputsPreimageCbor: EMPTY_CBOR_LIST,
      referenceInputsPreimageCbor: EMPTY_CBOR_LIST,
      outputsPreimageCbor: encodeMidgardFieldPreimage([
        encodeMidgardTxOutput({
          address: Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 0x11)]),
          value: { lovelace: BigInt(1_000_000 + index), assets: new Map() },
        }),
      ]),
      fee: 100_000n,
      validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
      validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
      requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
      requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
      mintPreimageCbor: EMPTY_CBOR_LIST,
      scriptIntegrityHash: EMPTY_NULL_ROOT,
      auxiliaryDataHash: EMPTY_NULL_ROOT,
      networkId: MIDGARD_NATIVE_NETWORK_ID_NONE,
    },
    witnessSet: {
      addrTxWitsPreimageCbor: EMPTY_CBOR_LIST,
      scriptTxWitsPreimageCbor: EMPTY_CBOR_LIST,
      redeemerTxWitsPreimageCbor: EMPTY_CBOR_LIST,
    },
  });
  const cbor = encodeMidgardNativeTxCanonical(tx);
  const txHash = computeMidgardNativeTxId(tx).toString("hex");
  return {
    txHash,
    canonicalCborHex: cbor.toString("hex"),
    canonicalCborSha256: sha256Hex(cbor),
    canonicalCborByteLength: cbor.length,
    senderWalletId: `wallet-${index.toString()}`,
    selectedInputOutref: `${(100 + index).toString(16).padStart(64, "0")}#0`,
    outputOutrefs: [`${txHash}#0`],
    planShape: "fanout",
    parentTxHash: null,
    corpusSliceId: "slice-a",
  };
};

export const writeOpenLoopCorpus = async (
  outDir: string,
  rows: readonly OpenLoopCorpusRow[],
): Promise<string> => {
  const corpusPath = join(outDir, "tx-corpus.ndjson");
  await writeFile(
    corpusPath,
    `${rows.map((row) => JSON.stringify(row)).join("\n")}\n`,
    "utf8",
  );
  return corpusPath;
};
