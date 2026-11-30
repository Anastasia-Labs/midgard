import {
  computeHash32,
  computeMidgardNativeTxId,
  deriveMidgardNativeTxBodyCompact,
  deriveMidgardNativeTxCompact,
  encodeCbor,
  encodeMidgardNativeTxBodyCompact,
  encodeMidgardNativeTxCanonical,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
  type MidgardNativeTxBodyCanonical,
  type MidgardNativeTxFull,
  type MidgardNativeTxWitnessSetCanonical,
} from "@al-ft/midgard-core/codec";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { decodeMidgardSubmittedTxFromCanonicalCbor } from "@al-ft/midgard-validation/ledger-tx/codec";
import { runPhaseAValidation } from "@al-ft/midgard-validation/phase-a";
import {
  adaptiveScriptConcurrency,
  resolveReplayConcurrency,
  runPhaseBValidationWithPatch,
} from "@al-ft/midgard-validation/phase-b";
import {
  PhaseAValidatedTx,
  QueuedTx,
  RejectCodes,
} from "@al-ft/midgard-validation/types";
import { buildPhaseAValidatedTx } from "@al-ft/midgard-validation/validation-candidate";
import { CML } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { sampleValidationQueueWaits } from "../src/fibers/tx-queue-processor.run-phase-afor-batch.js";
import { hasUnseenTxQueueWake } from "../src/fibers/tx-queue-processor.tx-queue-processor-drain-once.js";
import { poolImportCheckEvaluator } from "../src/import-check/evaluator.js";
import { resolveImportCheckBacklogWorkers } from "../src/services/config.import-check.js";
import {
  resolveValidationG4BucketConcurrency,
  resolveValidationWorkerPoolSize,
} from "../src/services/config.validation.js";
import { packPhaseAJob } from "../src/workers/utils/validation-pool.js";
import {
  makeMidgardTxOutput,
  makeOutRefCbor,
} from "./midgard-output-helpers.js";

/**
 * Builds a fixed-width 32-byte hex string for validation tests.
 */
const hex32 = (byte: number) => byte.toString(16).padStart(2, "0").repeat(32);

const outRefFromHash = (txHashHex: string, index: bigint): Buffer =>
  makeOutRefCbor(txHashHex, index);

const makeOutput = (address: string, lovelace: bigint): Buffer =>
  Buffer.from(
    makeMidgardTxOutput(
      CML.Address.from_bech32(address),
      CML.Value.from_coin(lovelace),
    ).to_cbor_bytes(),
  );

const testPrivateKey = CML.PrivateKey.generate_ed25519();
const testPublicKeyHash = testPrivateKey.to_public().hash();
const testAddress = CML.EnterpriseAddress.new(
  0,
  CML.Credential.new_pub_key(testPublicKeyHash),
)
  .to_address()
  .to_bech32();

const EMPTY_CBOR_LIST = Buffer.from([0x80]);
const EMPTY_CBOR_NULL = Buffer.from([0xf6]);
const EMPTY_NULL_ROOT = computeHash32(EMPTY_CBOR_NULL);

describe("validation queue-wait metric sampling", () => {
  it("keeps a bounded uniform sample with endpoints and the exact max", () => {
    const waits = Array.from({ length: 2_048 }, (_, index) => index);
    waits[123] = 99_999;
    const sampled = sampleValidationQueueWaits(waits);
    expect(sampled).toHaveLength(64);
    expect(sampled).toContain(waits[0]);
    expect(sampled).toContain(waits.at(-1));
    expect(sampled).toContain(99_999);
    expect(sampleValidationQueueWaits([3, 1, 2])).toEqual([3, 1, 2]);
  });
});

const encodeByteList = (items: readonly Uint8Array[]): Buffer =>
  Buffer.from(encodeCbor(items.map((item) => Buffer.from(item))));

const makeNativeTx = ({
  spent,
  referenceInputs = [],
  outputs,
  validityIntervalStart,
  validityIntervalEnd,
}: {
  readonly spent: readonly Buffer[];
  readonly referenceInputs?: readonly Buffer[];
  readonly outputs: readonly Buffer[];
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
}): MidgardNativeTxFull => {
  const spendInputsPreimageCbor = encodeByteList(spent);
  const referenceInputsPreimageCbor = encodeByteList(referenceInputs);
  const outputsPreimageCbor = encodeByteList(outputs);
  const body: MidgardNativeTxBodyCanonical = {
    spendInputsPreimageCbor,
    referenceInputsPreimageCbor,
    outputsPreimageCbor,
    fee: 0n,
    validityIntervalStart: validityIntervalStart ?? MIDGARD_POSIX_TIME_NONE,
    validityIntervalEnd: validityIntervalEnd ?? MIDGARD_POSIX_TIME_NONE,
    requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
    requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
    mintPreimageCbor: EMPTY_CBOR_LIST,
    scriptIntegrityHash: EMPTY_NULL_ROOT,
    auxiliaryDataHash: EMPTY_NULL_ROOT,
    networkId: 0n,
  };
  const bodyHash = computeHash32(
    encodeMidgardNativeTxBodyCompact(deriveMidgardNativeTxBodyCompact(body)),
  );
  const witnessSet: MidgardNativeTxWitnessSetCanonical = {
    addrTxWitsPreimageCbor: encodeByteList([
      Buffer.from(
        CML.make_vkey_witness(
          CML.TransactionHash.from_raw_bytes(bodyHash),
          testPrivateKey,
        ).to_cbor_bytes(),
      ),
    ]),
    scriptTxWitsPreimageCbor: EMPTY_CBOR_LIST,
    redeemerTxWitsPreimageCbor: EMPTY_CBOR_LIST,
  };
  return {
    version: MIDGARD_NATIVE_TX_VERSION,
    validity: "TxIsValid",
    body,
    witnessSet,
    compact: deriveMidgardNativeTxCompact(body, witnessSet, "TxIsValid"),
  };
};

// Phase B enforces the min-Ada floor (E_MIN_ADA, R8 of decision 0005) on
// every output, so phase-B candidates must carry a compliant amount: the
// measured floor for these 37-byte outputs is 849,070 lovelace. A smaller
// amount is refused before the behaviour under test (conflict detection,
// validity intervals) is reached. 5M rather than the exact floor: these tests are
// about conflicts and intervals, not the floor's boundary, so the amount
// carries headroom against future fee-parameter or serialized-size drift.
const PHASE_B_COMPLIANT_LOVELACE = 5_000_000n;

const makeCandidate = ({
  arrivalSeq,
  spent,
  referenceInputs = [],
  inputLovelace = PHASE_B_COMPLIANT_LOVELACE,
  validityIntervalStart,
  validityIntervalEnd,
}: {
  readonly arrivalSeq: bigint;
  readonly spent: readonly Buffer[];
  readonly referenceInputs?: readonly Buffer[];
  readonly inputLovelace?: bigint;
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
}): PhaseAValidatedTx => {
  const output = makeOutput(testAddress, inputLovelace);
  const tx = makeNativeTx({
    spent,
    referenceInputs,
    outputs: [output],
    validityIntervalStart,
    validityIntervalEnd,
  });
  const txCbor = encodeMidgardNativeTxCanonical(tx);
  const submittedTx = decodeMidgardSubmittedTxFromCanonicalCbor(txCbor);
  return buildPhaseAValidatedTx({
    sourceKind: "normal",
    ledgerTx: submittedTx.ledgerTx,
    expectedNetworkId: 0n,
    txCbor: submittedTx.txCbor,
    arrivalSeq,
    createdAt: new Date(0),
    redeemerWitnessHash: submittedTx.commitments.redeemerWitnessHash,
  });
};

describe("validation parallelization", () => {
  it("distinguishes auto pool sizing from the explicit inline rollback", () => {
    expect(resolveValidationWorkerPoolSize(undefined, 32)).toBe(4);
    expect(resolveValidationWorkerPoolSize(undefined, 8)).toBe(4);
    expect(resolveValidationWorkerPoolSize(undefined, 4)).toBe(2);
    expect(resolveValidationWorkerPoolSize(undefined, 1)).toBe(1);
    expect(resolveValidationWorkerPoolSize(0, 8)).toBe(0);
    expect(resolveValidationWorkerPoolSize(3, 8)).toBe(3);
    expect(() => resolveValidationWorkerPoolSize(-1, 8)).toThrow(
      "non-negative safe integer",
    );
  });

  it("scales default G4 bucket concurrency with the worker pool size", () => {
    expect(resolveValidationG4BucketConcurrency(undefined, 30)).toBe(30);
    expect(resolveValidationG4BucketConcurrency(undefined, 6)).toBe(8);
    expect(resolveValidationG4BucketConcurrency(undefined, 0)).toBe(8);
    expect(resolveValidationG4BucketConcurrency(4, 30)).toBe(4);
    expect(() => resolveValidationG4BucketConcurrency(0, 30)).toThrow(
      "positive safe integer",
    );
  });

  it("scales default import-check backlog workers and replay concurrency with host capacity", () => {
    expect(resolveImportCheckBacklogWorkers(undefined, 1)).toBe(1);
    expect(resolveImportCheckBacklogWorkers(undefined, 2)).toBe(1);
    expect(resolveImportCheckBacklogWorkers(undefined, 6)).toBe(2);
    expect(resolveImportCheckBacklogWorkers(undefined, 14)).toBe(4);
    expect(resolveImportCheckBacklogWorkers(undefined, 30)).toBe(10);
    expect(resolveImportCheckBacklogWorkers(3, 30)).toBe(3);
    expect(() => resolveImportCheckBacklogWorkers(0, 30)).toThrow(
      "positive safe integer",
    );

    expect(resolveReplayConcurrency(undefined, 16)).toBe(14);
    expect(resolveReplayConcurrency(undefined, 2)).toBe(1);
    expect(resolveReplayConcurrency(undefined, 64)).toBe(32);
    expect(resolveReplayConcurrency("6", 16)).toBe(6);
    expect(() => resolveReplayConcurrency("0", 16)).toThrow(
      "positive safe integer",
    );

    expect(adaptiveScriptConcurrency(12, 1)).toBe(12);
    expect(adaptiveScriptConcurrency(12, 4)).toBe(3);
    expect(adaptiveScriptConcurrency(12, 20)).toBe(1);

    const pooled = poolImportCheckEvaluator({
      poolSize: 6,
      importCheckBacklogShare: 2,
      evaluateImportCheck: () =>
        Effect.succeed({ kind: "accepted", budget: { cpu: 0n, memory: 0n } }),
    });
    expect(pooled?.backlogShare).toBe(2);
    expect(pooled?.importConcurrency).toBe(5);
  });

  it("packs an isolated transferable arena and rejects corrupt tx ids", () => {
    const tx = {
      txId: Buffer.alloc(32, 0x11),
      txCbor: Buffer.from("010203", "hex"),
      arrivalSeq: 9n,
      createdAt: new Date(1234),
    };
    const request = packPhaseAJob(7, [tx]);
    expect(request.txs[0]).toStrictEqual({
      txIdOffset: 0,
      cborOffset: 32,
      cborLength: 3,
      arrivalSeq: 9n,
      createdAtMs: 1234,
    });
    expect(Buffer.from(request.arena, 0, 32)).toStrictEqual(tx.txId);
    expect(Buffer.from(request.arena, 32, 3)).toStrictEqual(tx.txCbor);
    expect(() => packPhaseAJob(8, [{ ...tx, txId: Buffer.alloc(31) }])).toThrow(
      "must be 32 bytes",
    );
  });

  it("cannot lose a coalesced wake while two drain loops finalize", () => {
    const loopAHandled = 41n;
    const loopBHandled = 41n;
    const generationAfterWake = 42n;
    expect(hasUnseenTxQueueWake(loopAHandled, generationAfterWake)).toBe(true);
    expect(hasUnseenTxQueueWake(loopBHandled, generationAfterWake)).toBe(true);
    // Whichever finalizer reserves the replacement loop handles generation 42;
    // the other may coalesce without stranding the durable row.
    expect(hasUnseenTxQueueWake(generationAfterWake, generationAfterWake)).toBe(
      false,
    );
  });
  it("keeps phase-A verdicts and order stable across concurrency levels", async () => {
    const queued: QueuedTx[] = Array.from({ length: 64 }, (_, index) => {
      const spent = outRefFromHash(hex32(index + 1), 0n);
      const nativeTx = makeNativeTx({
        spent: [spent],
        outputs: [makeOutput(testAddress, 10n)],
      });
      const nativeTxBytes = encodeMidgardNativeTxCanonical(nativeTx);
      return {
        txId: computeMidgardNativeTxId(nativeTx),
        txCbor: nativeTxBytes,
        arrivalSeq: BigInt(index),
        createdAt: new Date(0),
      };
    });
    queued.push({
      txId: Buffer.alloc(32, 0xff),
      txCbor: Buffer.from("80", "hex"),
      arrivalSeq: BigInt(queued.length),
      createdAt: new Date(0),
    });

    const baseConfig = {
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
    };

    const serial = await Effect.runPromise(
      runPhaseAValidation(queued, {
        ...baseConfig,
        concurrency: 1,
      }),
    );
    const parallel = await Effect.runPromise(
      runPhaseAValidation(queued, {
        ...baseConfig,
        concurrency: 32,
      }),
    );

    expect(
      parallel.accepted.map((tx) => tx.ledgerTx.txId.toString("hex")),
    ).toStrictEqual(
      serial.accepted.map((tx) => tx.ledgerTx.txId.toString("hex")),
    );
    expect(parallel.rejected.map((tx) => tx.code)).toStrictEqual(
      serial.rejected.map((tx) => tx.code),
    );
  });

  it("does not accept conflicting txs across parallel phase-B buckets", async () => {
    const spentX = outRefFromHash(hex32(0x01), 0n);
    const spentZ = outRefFromHash(hex32(0x02), 0n);
    const preState = new Map<string, Buffer>([
      [
        spentX.toString("hex"),
        makeOutput(testAddress, PHASE_B_COMPLIANT_LOVELACE),
      ],
      [
        spentZ.toString("hex"),
        makeOutput(testAddress, PHASE_B_COMPLIANT_LOVELACE),
      ],
    ]);

    const txA = makeCandidate({
      arrivalSeq: 0n,
      spent: [spentX],
    });
    const txB = makeCandidate({
      arrivalSeq: 1n,
      spent: [spentX],
      referenceInputs: [spentZ],
    });
    const txC = makeCandidate({
      arrivalSeq: 2n,
      spent: [spentZ],
    });

    const { accepted, rejected } = await Effect.runPromise(
      runPhaseBValidationWithPatch([txA, txB, txC], preState, {
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        nowCardanoSlotNo: 0n,
        bucketConcurrency: 8,
      }),
    );

    expect(
      accepted.map((tx) => tx.ledgerTx.txId.toString("hex")),
    ).toStrictEqual([
      txA.ledgerTx.txId.toString("hex"),
      txC.ledgerTx.txId.toString("hex"),
    ]);
    expect(rejected).toHaveLength(1);
    expect(rejected[0].txId.toString("hex")).toBe(
      txB.ledgerTx.txId.toString("hex"),
    );
    expect([RejectCodes.DoubleSpend, RejectCodes.InputNotFound]).toContain(
      rejected[0].code,
    );
  });

  it("evaluates validity intervals against the current Cardano slot number", async () => {
    const spent = outRefFromHash(hex32(0x03), 0n);
    const preState = new Map<string, Buffer>([
      [
        spent.toString("hex"),
        makeOutput(testAddress, PHASE_B_COMPLIANT_LOVELACE),
      ],
    ]);

    const expired = makeCandidate({
      arrivalSeq: 0n,
      spent: [spent],
      validityIntervalEnd: 120n,
    });
    const active = makeCandidate({
      arrivalSeq: 1n,
      spent: [spent],
      validityIntervalStart: 120n,
      validityIntervalEnd: 121n,
    });

    const { accepted: expiredAccepted, rejected: expiredRejected } =
      await Effect.runPromise(
        runPhaseBValidationWithPatch([expired], preState, {
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          nowCardanoSlotNo: 120n,
          bucketConcurrency: 1,
        }),
      );
    expect(expiredAccepted).toHaveLength(0);
    expect(expiredRejected).toHaveLength(1);
    expect(expiredRejected[0].code).toBe(RejectCodes.ValidityIntervalMismatch);
    expect(expiredRejected[0].detail).toBe("120 >= 120");

    const { accepted: activeAccepted, rejected: activeRejected } =
      await Effect.runPromise(
        runPhaseBValidationWithPatch([active], preState, {
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          nowCardanoSlotNo: 120n,
          bucketConcurrency: 1,
        }),
      );
    expect(
      activeAccepted.map((tx) => tx.ledgerTx.txId.toString("hex")),
    ).toStrictEqual([active.ledgerTx.txId.toString("hex")]);
    expect(activeRejected).toHaveLength(0);
  });
});
