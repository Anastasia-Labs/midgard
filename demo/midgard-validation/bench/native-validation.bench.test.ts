/**
 * Throughput benchmarks for the shared native Rust V1 validation & block-replay
 * engine (`checkBatchStatelessAsync`, `replayBlockNativeAsync`).
 *
 * Targets on the 16-core / 32-thread development host:
 *   (a) Stateless batch check (1-in/1-out Ed25519 transfers): >= 30,000 TPS
 *   (b) 100,000-tx mixed-transfer block replay (0% scripts):  < 1.5 s
 *   (c) 100,000-tx replay with 20% real Plutus V3 scripts:    < 8.0 s
 */
import { generateKeyPairSync, sign } from "node:crypto";

import {
  computeMidgardNativeTxId,
  computeScriptIntegrityHashForLanguages,
  EMPTY_NULL_ROOT,
  encodeCbor,
  encodeMidgardNativeTxCanonical,
  encodeMidgardVersionedScriptListPreimage,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
  midgardFieldCommitment,
  type MidgardNativeTxBodyCanonical,
} from "@al-ft/midgard-core/codec";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { blake2b } from "@noble/hashes/blake2.js";
import { describe, expect, it } from "vitest";

import { encodeMidgardCekCardanoFlatProgram } from "../src/cek-program.cardano-flat.js";
import {
  checkBatchStatelessAsync,
  hasNativeBatchValidator,
  nativeValidationInfo,
  packBlockEvents,
  packTxBatch,
  packUtxoSnapshot,
  replayBlockNativeAsync,
} from "../src/index.js";
import { MidgardRedeemerTag } from "../src/midgard-redeemers.js";
import { UPLCConst } from "../src/uplc-constant.js";
import {
  Application,
  Builtin,
  Lambda,
  UPLCProgram,
  UPLCVar,
} from "../src/uplc-term.js";
import {
  EMPTY_CBOR_LIST,
  encodeByteList,
  FUNDED_OUTPUT_LOVELACE,
  hashScriptWitness,
  makeOutput,
  makeProtectedScriptOutput,
  makeRedeemersCbor,
  plutusV3ScriptWitness,
} from "../tests/validation-fixtures.js";

const L1_SLOT_CONFIG = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;
const TAG_BLAKE2B_256 = 20;
const TAG_SERIALISE_DATA = 51;

const makeOutRef = (index: number): Buffer => {
  const buf = Buffer.alloc(38);
  buf[0] = 0x82;
  buf[1] = 0x58;
  buf[2] = 0x20;
  buf.writeUInt32BE(0x5a_a5_00_01, 3);
  buf.writeUInt32BE(index >>> 0, 31);
  buf[35] = 0x19;
  buf.writeUInt16BE(0, 36);
  return buf;
};

const makeFastSigner = () => {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const rawPub = publicKey
    .export({ format: "der", type: "spki" })
    .subarray(-32);
  const keyHash = Buffer.from(blake2b(rawPub, { dkLen: 28 }));
  // Enterprise PubKey address on network 0: header 0x60 + 28-byte keyHash
  const address = Buffer.concat([Buffer.from([0x60]), keyHash]);
  const signWitnessItem = (txId: Buffer): Buffer => {
    const sig = sign(null, txId, privateKey);
    // Canonical CBOR [h'<32B vkey>', h'<64B sig>']: 0x82 0x58 0x20 <32> 0x58 0x40 <64>
    const item = Buffer.allocUnsafe(1 + 2 + 32 + 2 + 64);
    item[0] = 0x82;
    item[1] = 0x58;
    item[2] = 0x20;
    rawPub.copy(item, 3);
    item[35] = 0x58;
    item[36] = 0x40;
    sig.copy(item, 37);
    return item;
  };
  return { rawPub, keyHash, address, signWitnessItem };
};

const buildPlutusV3ContextHashingScript = () => {
  const flatCbor = encodeCbor(
    Buffer.from(
      encodeMidgardCekCardanoFlatProgram(
        new UPLCProgram(
          [1, 1, 0],
          new Lambda(
            new Application(
              new Lambda(UPLCConst.unit),
              new Application(
                new Builtin(TAG_BLAKE2B_256),
                new Application(
                  new Builtin(TAG_SERIALISE_DATA),
                  new UPLCVar(0),
                ),
              ),
            ),
          ),
        ),
      ),
    ),
  );
  const witness = plutusV3ScriptWitness(flatCbor);
  const hashHex = hashScriptWitness(witness);
  const scriptTxWitsPreimageCbor = encodeMidgardVersionedScriptListPreimage([
    witness,
  ]);
  const redeemerTxWitsPreimageCbor = makeRedeemersCbor([
    {
      tag: MidgardRedeemerTag.Spend,
      index: 0n,
      exUnits: [5_000_000n, 500_000_000n],
    },
  ]);
  const scriptIntegrityHash = computeScriptIntegrityHashForLanguages(
    midgardFieldCommitment(redeemerTxWitsPreimageCbor),
    ["PlutusV3"],
  );
  return {
    witness,
    hashHex,
    scriptTxWitsPreimageCbor,
    redeemerTxWitsPreimageCbor,
    scriptIntegrityHash,
  };
};

const generateDataset = (count: number, plutusEveryN: number) => {
  const signer = makeFastSigner();
  const transferPreOutput = makeOutput(FUNDED_OUTPUT_LOVELACE, signer.address);
  const transferPostOutput = makeOutput(
    FUNDED_OUTPUT_LOVELACE - 10n,
    signer.address,
  );
  const outputsPreimageTransfer = encodeByteList([transferPostOutput]);
  const outputsHash = midgardFieldCommitment(outputsPreimageTransfer);
  const emptyFieldHash = midgardFieldCommitment(EMPTY_CBOR_LIST);

  const plutus = buildPlutusV3ContextHashingScript();
  const plutusPreOutput = makeProtectedScriptOutput(
    plutus.hashHex,
    FUNDED_OUTPUT_LOVELACE,
  );

  const txCbors = new Array<Buffer>(count);
  const utxos = new Array<[Buffer, Buffer]>(count);

  for (let i = 0; i < count; i += 1) {
    const outRef = makeOutRef(i);
    const isPlutus = plutusEveryN > 0 && i % plutusEveryN === 0;
    const spendInputsPreimageCbor = encodeByteList([outRef]);

    const body: MidgardNativeTxBodyCanonical = {
      spendInputsPreimageCbor,
      referenceInputsPreimageCbor: EMPTY_CBOR_LIST,
      outputsPreimageCbor: outputsPreimageTransfer,
      fee: 10n,
      validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
      validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
      requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
      requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
      mintPreimageCbor: EMPTY_CBOR_LIST,
      scriptIntegrityHash: isPlutus
        ? plutus.scriptIntegrityHash
        : EMPTY_NULL_ROOT,
      auxiliaryDataHash: EMPTY_NULL_ROOT,
      networkId: 0n,
    };

    const bodyCompact = {
      spendInputsHash: midgardFieldCommitment(body.spendInputsPreimageCbor),
      referenceInputsHash: emptyFieldHash,
      outputsHash,
      fee: body.fee,
      validityIntervalStart: body.validityIntervalStart,
      validityIntervalEnd: body.validityIntervalEnd,
      requiredObserversHash: emptyFieldHash,
      requiredSignersHash: emptyFieldHash,
      mintHash: emptyFieldHash,
      scriptIntegrityHash: body.scriptIntegrityHash,
      auxiliaryDataHash: body.auxiliaryDataHash,
      networkId: body.networkId,
    };
    const txId = computeMidgardNativeTxId({
      version: MIDGARD_NATIVE_TX_VERSION,
      transactionBody: bodyCompact,
    });

    const addrTxWitsPreimageCbor = isPlutus
      ? EMPTY_CBOR_LIST
      : encodeByteList([signer.signWitnessItem(txId)]);

    const txCbor = encodeMidgardNativeTxCanonical({
      version: MIDGARD_NATIVE_TX_VERSION,
      body,
      witnessSet: {
        addrTxWitsPreimageCbor,
        scriptTxWitsPreimageCbor: isPlutus
          ? plutus.scriptTxWitsPreimageCbor
          : EMPTY_CBOR_LIST,
        redeemerTxWitsPreimageCbor: isPlutus
          ? plutus.redeemerTxWitsPreimageCbor
          : EMPTY_CBOR_LIST,
      },
      validity: "TxIsValid",
    });

    txCbors[i] = txCbor;
    utxos[i] = [outRef, isPlutus ? plutusPreOutput : transferPreOutput];
  }

  return { txCbors, utxos };
};

const targets = {
  "stateless-100k": { metric: "throughput", operator: ">=", value: 30_000 },
  "replay-transfers-100k": {
    metric: "durationMs",
    operator: "<",
    value: 1_500,
  },
  "replay-plutus20-100k": { metric: "durationMs", operator: "<", value: 8_000 },
} as const;

// Each sample times one prepacked batch. Packing is reported separately.
const report = (
  workload: keyof typeof targets,
  packMs: number,
  durationMs: number,
) => {
  const operations = 100_000;
  const tps = (operations / durationMs) * 1_000;
  const target = targets[workload];
  const passed =
    target.metric === "throughput"
      ? tps >= target.value
      : durationMs < target.value;
  const result = {
    suite: "native-validation",
    workload,
    operations,
    samples: 1,
    durationMs,
    throughput: { value: tps, unit: "tx/s" },
    latencyMs: { p50: null, p95: null, p99: null },
    memory: {
      scope: "process",
      rssMiB: process.memoryUsage().rss / 2 ** 20,
      hwmMiB: process.resourceUsage().maxRSS / 1024,
    },
    target,
    status: passed ? "passed" : "failed",
  };
  console.log(`[bench] ${workload} packMs=${packMs.toFixed(1)}`);
  console.log(`VERIFY_PR_BENCH ${JSON.stringify(result)}`);
  return tps;
};

describe("native Rust V1 validation & block replay throughput benchmarks", () => {
  it("meets all three throughput targets (stateless >= 30k TPS, 100k transfer replay < 1.5s, 100k 20% PlutusV3 replay < 8.0s)", async () => {
    expect(hasNativeBatchValidator()).toBe(true);
    const info = nativeValidationInfo();
    console.log("[bench] nativeValidationInfo:", JSON.stringify(info));

    // Warm up Rayon pool once with a tiny batch.
    const warm = generateDataset(64, 5);
    await checkBatchStatelessAsync(
      warm.txCbors.map((txCbor) => ({ txCbor })),
      { expectedNetworkId: 0n, minFeeA: 0n, minFeeB: 0n },
    );

    // (a) + (b) 100,000 signed 1-in/1-out Ed25519 transfers (0% scripts)
    const genStart = performance.now();
    const transfers = generateDataset(100_000, 0);
    const genMs = performance.now() - genStart;
    console.log(
      `[bench] generated 100,000 real Ed25519 transfers in ${genMs.toFixed(0)} ms`,
    );

    const packStart = performance.now();
    const transferInputs = transfers.txCbors.map((txCbor) => ({ txCbor }));
    const packedTransfers = packTxBatch(transferInputs);
    const packEventsStart = performance.now();
    const packedTransferEvents = packBlockEvents(transferInputs);
    const packedTransferUtxos = packUtxoSnapshot(transfers.utxos);
    const transferPackMs = performance.now() - packEventsStart;

    // Benchmark (a): Stateless batch check TPS (100,000 Ed25519 transfers)
    const tStateless0 = performance.now();
    const statelessRes = await checkBatchStatelessAsync(packedTransfers, {
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
    });
    const statelessMs = performance.now() - tStateless0;
    expect(statelessRes).toHaveLength(100_000);
    expect(statelessRes.every((r) => r.ok)).toBe(true);
    const statelessTps = report(
      "stateless-100k",
      packEventsStart - packStart,
      statelessMs,
    );

    // Benchmark (b): 100,000-tx mixed-transfer block replay (0% scripts)
    const tReplay0 = performance.now();
    const transferReplay = await replayBlockNativeAsync(
      packedTransferEvents,
      packedTransferUtxos,
      {
        expectedNetworkId: 0n,
        minFeeA: 0n,
        minFeeB: 0n,
        nowCardanoSlotNo: 100n,
        l1SlotConfig: L1_SLOT_CONFIG,
        includeNetDeltas: true,
        includeStepDeltas: false,
        failFastOnNormalReject: true,
      },
    );
    const transferReplayMs = performance.now() - tReplay0;
    expect(transferReplay.blockOk).toBe(true);
    expect(transferReplay.verdicts).toHaveLength(100_000);
    expect(transferReplay.totalFees).toBe(1_000_000n);
    expect(transferReplay.netDeletedOutRefs).toHaveLength(100_000);
    expect(transferReplay.netUpsertedUtxos).toHaveLength(100_000);
    report("replay-transfers-100k", transferPackMs, transferReplayMs);

    // (c) 100,000-tx block replay with 20% (20,000) real Plutus V3 scripts
    const genPlutus0 = performance.now();
    const mixedPlutus = generateDataset(100_000, 5);
    console.log(
      `[bench] generated 100,000 txs (20% real PlutusV3) in ${(performance.now() - genPlutus0).toFixed(0)} ms`,
    );
    const packMixedStart = performance.now();
    const packedMixedEvents = packBlockEvents(
      mixedPlutus.txCbors.map((txCbor) => ({ txCbor })),
    );
    const packedMixedUtxos = packUtxoSnapshot(mixedPlutus.utxos);

    const tMixed0 = performance.now();
    const mixedReplay = await replayBlockNativeAsync(
      packedMixedEvents,
      packedMixedUtxos,
      {
        expectedNetworkId: 0n,
        minFeeA: 0n,
        minFeeB: 0n,
        nowCardanoSlotNo: 100n,
        l1SlotConfig: L1_SLOT_CONFIG,
        includeNetDeltas: true,
        includeStepDeltas: false,
        failFastOnNormalReject: true,
      },
    );
    const mixedReplayMs = performance.now() - tMixed0;
    expect(mixedReplay.blockOk).toBe(true);
    expect(mixedReplay.verdicts).toHaveLength(100_000);
    expect(mixedReplay.totalFees).toBe(1_000_000n);
    expect(mixedReplay.netDeletedOutRefs).toHaveLength(100_000);
    expect(mixedReplay.netUpsertedUtxos).toHaveLength(100_000);
    expect(mixedReplay.totalCpu).toBeGreaterThan(0n);
    expect(mixedReplay.totalMem).toBeGreaterThan(0n);
    report("replay-plutus20-100k", tMixed0 - packMixedStart, mixedReplayMs);

    // Assert target bounds
    expect(statelessTps).toBeGreaterThanOrEqual(30_000);
    expect(transferReplayMs).toBeLessThan(1_500);
    expect(mixedReplayMs).toBeLessThan(8_000);
  }, 180_000);
});
