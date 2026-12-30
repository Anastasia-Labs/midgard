import fs from "node:fs";
import path from "node:path";

import {
  cardanoTxBytesToMidgardNativeTxCanonicalCbor,
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardNativeTxCompact,
  encodeMidgardNativeTxCanonical,
} from "@al-ft/midgard-core/codec";
import { runPhaseAValidation } from "@al-ft/midgard-validation/phase-a";
import type { PhaseAResult, QueuedTx } from "@al-ft/midgard-validation/types";
import { Effect } from "effect";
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
    nativeAccepted: number;
    nativeRejected: number;
  };
  config: BenchmarkRunOptions & {
    quickMode: boolean;
    nativeExpectedNetworkId: string;
  };
  operations: OperationStats[];
};

const BENCHMARK_VERSION = "1.0.0";
const QUICK_MODE = process.env.BENCH_QUICK === "1";
const TX_LIMIT = QUICK_MODE ? 300 : 1500;
const EXPECTED_NETWORK_ID = BigInt(process.env.BENCH_NETWORK_ID ?? "0");

const fixturePath = path.resolve(__dirname, "../txs/txs_0.json");
const outputPath = path.resolve(
  __dirname,
  "./output/native-phase-a-benchmark.json",
);
const EMPTY_CBOR_LIST = Buffer.from([0x80]);

const benchmarkOptions = {
  warmupRuns: QUICK_MODE ? 1 : 2,
  measuredRuns: QUICK_MODE ? 5 : 15,
} as const;

describe("synthetic unsigned native Phase A benchmark", () => {
  it("measures synthetic unsigned Phase A throughput", async () => {
    const [fixture] = JSON.parse(
      fs.readFileSync(fixturePath, "utf8"),
    ) as readonly TxFixture[];
    // txs_0.json holds one self-transfer; the benchmark validates it TX_LIMIT
    // times (phase A is per transaction, so repeats are all accepted).
    const txBytes = Array.from({ length: TX_LIMIT }, () =>
      Buffer.from(fixture!.cborHex, "hex"),
    );

    const nativeCanonicalCbors = txBytes.map((bytes) =>
      cardanoTxBytesToMidgardNativeTxCanonicalCbor(bytes),
    );
    const normalizedNative = nativeCanonicalCbors.map((bytes) => {
      const converted = decodeMidgardNativeTxFullFromCanonicalCbor(bytes);
      const normalized = {
        version: converted.version,
        validity: "TxIsValid" as const,
        body: {
          ...converted.body,
          requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
        },
        witnessSet: {
          ...converted.witnessSet,
          addrTxWitsPreimageCbor: EMPTY_CBOR_LIST,
          scriptTxWitsPreimageCbor: EMPTY_CBOR_LIST,
          redeemerTxWitsPreimageCbor: EMPTY_CBOR_LIST,
        },
      };
      return {
        ...normalized,
        compact: deriveMidgardNativeTxCompact(
          normalized.body,
          normalized.witnessSet,
          "TxIsValid",
        ),
      };
    });
    const nativeQueued: QueuedTx[] = normalizedNative.map((tx, i) => ({
      txId: computeMidgardNativeTxId(tx),
      txCbor: encodeMidgardNativeTxCanonical(tx),
      arrivalSeq: BigInt(i),
      createdAt: new Date(0),
    }));

    const validate = () =>
      Effect.runPromise(
        runPhaseAValidation(nativeQueued, {
          expectedNetworkId: EXPECTED_NETWORK_ID,
          minFeeA: 0n,
          minFeeB: 0n,
        }),
      );
    const verify = ({ accepted, rejected }: PhaseAResult) => {
      expect(rejected).toHaveLength(0);
      expect(accepted).toHaveLength(nativeQueued.length);
      expect(
        accepted.every(
          ({ ledgerTx, submission }, i) =>
            submission.arrivalSeq === nativeQueued[i]!.arrivalSeq &&
            ledgerTx.txId.equals(nativeQueued[i]!.txId),
        ),
      ).toBe(true);
    };
    const baselineNative = await validate();
    verify(baselineNative);

    const operation = await benchmarkOperation(
      "phase-a-synthetic-unsigned",
      validate,
      nativeQueued.length,
      benchmarkOptions,
      verify,
    );

    const report: Report = {
      meta: {
        ...buildBenchmarkMeta(BENCHMARK_VERSION),
        txCount: txBytes.length,
        nativeAccepted: baselineNative.accepted.length,
        nativeRejected: baselineNative.rejected.length,
      },
      config: {
        quickMode: QUICK_MODE,
        ...benchmarkOptions,
        nativeExpectedNetworkId: EXPECTED_NETWORK_ID.toString(),
      },
      operations: [operation],
    };

    writeBenchmarkJson(outputPath, report);

    printOperationTable(report.operations);
    const target = {
      metric: "throughput.value",
      operator: ">=",
      value: 2_000,
    } as const;
    emitSequencerBenchmark(operation, nativeQueued.length, target);
    expect(operation.throughputPerSec).toBeGreaterThanOrEqual(target.value);
  });
});
