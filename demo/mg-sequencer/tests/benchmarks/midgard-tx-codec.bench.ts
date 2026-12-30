import fs from "node:fs";
import path from "node:path";

import {
  cardanoTxBytesToMidgardNativeTxCanonicalCbor,
  computeMidgardNativeTxId,
  decodeMidgardNativeTxBodyCompact,
  decodeMidgardNativeTxCompact,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  decodeMidgardNativeTxWitnessSetCompact,
  deriveMidgardNativeTxBodyCompact,
  deriveMidgardNativeTxWitnessSetCompact,
  encodeMidgardNativeTxBodyCompact,
  encodeMidgardNativeTxCanonical,
  encodeMidgardNativeTxCompact,
  encodeMidgardNativeTxWitnessSetCompact,
} from "@al-ft/midgard-core/codec";
import { CML } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  type BenchmarkMeta,
  benchmarkOperation,
  type BenchmarkRunOptions,
  buildBenchmarkMeta,
  emitSequencerBenchmark,
  type OperationStats,
  printOperationTable,
  writeBenchmarkJson,
} from "./benchmark-utils.js";

type TxFixture = {
  readonly cborHex: string;
  readonly txId: string;
};

type Report = {
  meta: BenchmarkMeta & {
    txCount: number;
  };
  config: BenchmarkRunOptions & {
    quickMode: boolean;
  };
  operations: OperationStats[];
};

const BENCHMARK_VERSION = "3.0.0";
const QUICK_MODE = process.env.BENCH_QUICK === "1";
const TX_LIMIT = QUICK_MODE ? 300 : 1200;

const fixturePath = path.resolve(__dirname, "../txs/txs_0.json");
const outputPath = path.resolve(
  __dirname,
  "./output/midgard-tx-codec-benchmark.json",
);

const benchmarkOptions = {
  warmupRuns: QUICK_MODE ? 1 : 2,
  measuredRuns: QUICK_MODE ? 5 : 15,
} as const;

describe("midgard native tx codec benchmark", () => {
  it("measures native serialization, deserialization, conversion, and hashing", async () => {
    const [fixture] = JSON.parse(
      fs.readFileSync(fixturePath, "utf8"),
    ) as readonly TxFixture[];
    // txs_0.json holds one self-transfer; the benchmark runs it TX_LIMIT times.
    const txBytes = Array.from({ length: TX_LIMIT }, () =>
      Buffer.from(fixture!.cborHex, "hex"),
    );

    const nativeCanonicalCbors = txBytes.map((bytes) =>
      cardanoTxBytesToMidgardNativeTxCanonicalCbor(bytes),
    );
    const nativeDecoded = nativeCanonicalCbors.map((bytes) =>
      decodeMidgardNativeTxFullFromCanonicalCbor(bytes),
    );
    const cardano = CML.Transaction.from_cbor_bytes(txBytes[0]!);
    expect(CML.hash_transaction(cardano.body()).to_hex()).toBe(fixture!.txId);
    const encoded = encodeMidgardNativeTxCanonical(nativeDecoded[0]!);
    expect(encoded).toEqual(nativeCanonicalCbors[0]);
    const roundTrip = decodeMidgardNativeTxFullFromCanonicalCbor(encoded);
    expect(computeMidgardNativeTxId(roundTrip)).toEqual(
      computeMidgardNativeTxId(nativeDecoded[0]!),
    );

    const nativeBodyCompactDecoded = nativeDecoded.map((tx) =>
      deriveMidgardNativeTxBodyCompact(tx.body),
    );
    const nativeWitnessCompactDecoded = nativeDecoded.map((tx) =>
      deriveMidgardNativeTxWitnessSetCompact(tx.witnessSet),
    );
    const nativeCompactDecoded = nativeDecoded.map((tx) => tx.compact);
    const nativeBodyCompactBytes = nativeBodyCompactDecoded.map((body) =>
      encodeMidgardNativeTxBodyCompact(body),
    );
    const nativeWitnessCompactBytes = nativeWitnessCompactDecoded.map((wits) =>
      encodeMidgardNativeTxWitnessSetCompact(wits),
    );
    const nativeCompactBytes = nativeCompactDecoded.map((compact) =>
      encodeMidgardNativeTxCompact(compact),
    );

    const canonical = [
      await benchmarkOperation(
        "encode_native_canonical",
        () => {
          for (const tx of nativeDecoded) {
            encodeMidgardNativeTxCanonical(tx);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
      await benchmarkOperation(
        "deserialize_native_full",
        () => {
          for (const bytes of nativeCanonicalCbors) {
            decodeMidgardNativeTxFullFromCanonicalCbor(bytes);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
    ];
    const operations: OperationStats[] = [
      ...canonical,
      await benchmarkOperation(
        "serialize_native_compact",
        () => {
          for (const tx of nativeCompactDecoded) {
            encodeMidgardNativeTxCompact(tx);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
      await benchmarkOperation(
        "deserialize_native_compact",
        () => {
          for (const bytes of nativeCompactBytes) {
            decodeMidgardNativeTxCompact(bytes);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
      await benchmarkOperation(
        "serialize_native_body_compact",
        () => {
          for (const body of nativeBodyCompactDecoded) {
            encodeMidgardNativeTxBodyCompact(body);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
      await benchmarkOperation(
        "deserialize_native_body_compact",
        () => {
          for (const bytes of nativeBodyCompactBytes) {
            decodeMidgardNativeTxBodyCompact(bytes);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
      await benchmarkOperation(
        "serialize_native_witness_compact",
        () => {
          for (const wits of nativeWitnessCompactDecoded) {
            encodeMidgardNativeTxWitnessSetCompact(wits);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
      await benchmarkOperation(
        "deserialize_native_witness_compact",
        () => {
          for (const bytes of nativeWitnessCompactBytes) {
            decodeMidgardNativeTxWitnessSetCompact(bytes);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
      await benchmarkOperation(
        "convert_cardano_to_midgard_native_full",
        () => {
          for (const bytes of txBytes) {
            cardanoTxBytesToMidgardNativeTxCanonicalCbor(bytes);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
      await benchmarkOperation(
        "hash_midgard_native_tx_id",
        () => {
          for (const tx of nativeDecoded) {
            computeMidgardNativeTxId(tx);
          }
        },
        txBytes.length,
        benchmarkOptions,
      ),
    ];

    const report: Report = {
      meta: {
        ...buildBenchmarkMeta(BENCHMARK_VERSION),
        txCount: txBytes.length,
      },
      config: {
        quickMode: QUICK_MODE,
        ...benchmarkOptions,
      },
      operations,
    };

    writeBenchmarkJson(outputPath, report);

    printOperationTable(operations);
    const target = {
      metric: "throughput.value",
      operator: ">=",
      value: 5_000,
    } as const;
    for (const operation of canonical) {
      emitSequencerBenchmark(operation, txBytes.length, target);
    }
    for (const operation of canonical) {
      expect(operation.throughputPerSec, operation.name).toBeGreaterThanOrEqual(
        target.value,
      );
    }
  });
});
