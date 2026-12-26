import {
  layerMethod,
  type MethodLayer,
} from "@al-ft/midgard-test-support/method-layer";
import {
  type FuzzRng,
  makeFuzzRng,
} from "@al-ft/midgard-test-support/plutus-data-fuzz";
import { CML, Emulator } from "@lucid-evolution/lucid";

import type {
  CaseTelemetry,
  SubmittedTxTelemetry,
} from "./adversarial-fuzz.types.js";

/** Van Rossem (PV11) per-transaction L1 limits. */
const VAN_ROSSEM_MAX_SIGNED_TX_BYTES = 16_384;
const VAN_ROSSEM_PUBLICATION_TARGET_BYTES = 16_384 - 512;
const VAN_ROSSEM_MAX_MEMORY_UNITS = 16_500_000n;
const VAN_ROSSEM_MAX_CPU_UNITS = 10_000_000_000n;

export type AdversarialFuzzEnvConfig = Readonly<{
  readonly seed: number;
  readonly randomCases: number;
  readonly soakSeconds: number;
  readonly familyFilter: ReadonlySet<string> | null;
}>;

const parseIntEnv = (name: string, fallback: number): number => {
  const raw = process.env[name];
  if (raw === undefined || raw.trim().length === 0) return fallback;
  const parsed = Number.parseInt(raw, 10);
  if (!Number.isSafeInteger(parsed) || parsed < 0) {
    throw new Error(`Invalid ${name}=${raw}: expected non-negative integer`);
  }
  return parsed;
};

export const readAdversarialFuzzConfig = (): AdversarialFuzzEnvConfig => {
  const rawFamilies = process.env.MIDGARD_ADVERSARIAL_FUZZ_FAMILIES?.trim();
  const familyFilter =
    rawFamilies === undefined || rawFamilies.length === 0
      ? null
      : new Set(
          rawFamilies
            .split(",")
            .map((entry) => entry.trim())
            .filter((entry) => entry.length > 0),
        );
  return Object.freeze({
    seed: parseIntEnv("MIDGARD_ADVERSARIAL_FUZZ_SEED", 0x5eed1234),
    randomCases: parseIntEnv("MIDGARD_ADVERSARIAL_FUZZ_CASES", 8),
    soakSeconds: parseIntEnv("MIDGARD_ADVERSARIAL_FUZZ_SECONDS", 0),
    familyFilter,
  });
};

export type ExtendedRng = FuzzRng &
  Readonly<{
    readonly bytes: (length: number) => Buffer;
    readonly hex: (byteLength: number) => string;
    readonly bigintBetween: (min: bigint, maxInclusive: bigint) => bigint;
    readonly shuffle: <T>(items: readonly T[]) => T[];
    readonly fork: (salt: number) => ExtendedRng;
  }>;

export const makeExtendedRng = (seed: number): ExtendedRng => {
  const base = makeFuzzRng(seed >>> 0);
  const bytes = (length: number): Buffer => {
    const out = Buffer.allocUnsafe(length);
    for (let index = 0; index < length; index += 1) {
      out[index] = base.int(256);
    }
    return out;
  };
  const hex = (byteLength: number): string => bytes(byteLength).toString("hex");
  const bigintBetween = (min: bigint, maxInclusive: bigint): bigint => {
    if (maxInclusive < min) {
      throw new Error("bigintBetween requires maxInclusive >= min");
    }
    const span = maxInclusive - min + 1n;
    if (span <= 0xffff_ffffn) {
      return min + BigInt(base.int(Number(span)));
    }
    const hi = BigInt(base.int(0x1_0000_0000));
    const lo = BigInt(base.int(0x1_0000_0000));
    return min + (((hi << 32n) | lo) % span);
  };
  const shuffle = <T>(items: readonly T[]): T[] => {
    const copy = [...items];
    for (let index = copy.length - 1; index > 0; index -= 1) {
      const swap = base.int(index + 1);
      const tmp = copy[index]!;
      copy[index] = copy[swap]!;
      copy[swap] = tmp;
    }
    return copy;
  };
  return {
    ...base,
    bytes,
    hex,
    bigintBetween,
    shuffle,
    fork: (salt: number) =>
      makeExtendedRng(((seed >>> 0) ^ Math.imul(salt | 0, 0x9e3779b1)) >>> 0),
  };
};

const measureSignedTx = (transactionCbor: string): SubmittedTxTelemetry => {
  const transaction = CML.Transaction.from_cbor_hex(transactionCbor);
  const body = transaction.body();
  const witnessSet = transaction.witness_set();
  const redeemers = witnessSet.redeemers();
  const flat = redeemers?.to_flat_format();
  try {
    let memoryUnits = 0n;
    let cpuUnits = 0n;
    for (let index = 0; index < (flat?.len() ?? 0); index += 1) {
      const redeemer = flat!.get(index);
      const exUnits = redeemer.ex_units();
      memoryUnits += exUnits.mem();
      cpuUnits += exUnits.steps();
      exUnits.free();
      redeemer.free();
    }
    const hash = CML.hash_transaction(body);
    const txHash = hash.to_hex();
    hash.free();
    return {
      txHash,
      signedBytes: transactionCbor.length / 2,
      memoryUnits,
      cpuUnits,
      isPublication: memoryUnits === 0n && cpuUnits === 0n,
    };
  } finally {
    flat?.free();
    redeemers?.free();
    witnessSet.free();
    body.free();
    transaction.free();
  }
};

const assertFitsVanRossemLimits = (
  cost: SubmittedTxTelemetry,
  label: string,
): void => {
  if (cost.signedBytes > VAN_ROSSEM_MAX_SIGNED_TX_BYTES) {
    throw new Error(
      `${label} (${cost.txHash}) exceeds Van Rossem max signed tx bytes: ${cost.signedBytes.toString()} > ${VAN_ROSSEM_MAX_SIGNED_TX_BYTES.toString()}`,
    );
  }
  if (
    cost.isPublication &&
    cost.signedBytes > VAN_ROSSEM_PUBLICATION_TARGET_BYTES
  ) {
    throw new Error(
      `${label} (${cost.txHash}) exceeds Van Rossem publication target bytes: ${cost.signedBytes.toString()} > ${VAN_ROSSEM_PUBLICATION_TARGET_BYTES.toString()}`,
    );
  }
  if (cost.memoryUnits > VAN_ROSSEM_MAX_MEMORY_UNITS) {
    throw new Error(
      `${label} (${cost.txHash}) exceeds Van Rossem max memory units: ${cost.memoryUnits.toString()} > ${VAN_ROSSEM_MAX_MEMORY_UNITS.toString()}`,
    );
  }
  if (cost.cpuUnits > VAN_ROSSEM_MAX_CPU_UNITS) {
    throw new Error(
      `${label} (${cost.txHash}) exceeds Van Rossem max CPU units: ${cost.cpuUnits.toString()} > ${VAN_ROSSEM_MAX_CPU_UNITS.toString()}`,
    );
  }
};

export type VanRossemTelemetryGuard = Readonly<{
  readonly beginCapture: (label: string) => void;
  readonly endCapture: () => readonly SubmittedTxTelemetry[];
  readonly restore: () => void;
}>;

/**
 * Layers Van Rossem (PV11) limit enforcement and per-case telemetry recording
 * onto `Emulator.prototype.submitTx`. Every submitted transaction — including
 * setup, operator commit, and every proof step — is checked before reaching
 * the emulator.
 */
export const installVanRossemTelemetryGuard = (): VanRossemTelemetryGuard => {
  let activeLabel = "deployment";
  let captured: SubmittedTxTelemetry[] | null = null;
  const layer: MethodLayer = layerMethod(
    Emulator.prototype,
    "submitTx",
    (next) =>
      async function (this: Emulator, transactionCbor: string) {
        const telemetry = measureSignedTx(transactionCbor);
        assertFitsVanRossemLimits(telemetry, activeLabel);
        const txHash = await next.call(this, transactionCbor);
        captured?.push(telemetry);
        return txHash;
      },
  );
  return {
    beginCapture: (label) => {
      activeLabel = label;
      captured = [];
    },
    endCapture: () => {
      const done = captured ?? [];
      captured = null;
      activeLabel = "idle";
      return done;
    },
    restore: () => {
      captured = null;
      layer.restore();
    },
  };
};

export const formatFuzzFailure = (input: {
  readonly id: string;
  readonly family: string;
  readonly direction: string;
  readonly seed: number;
  readonly rootSeed?: number;
  readonly reproFilter?: string;
  readonly mutationSummary?: string;
  readonly detail: string;
}): string => {
  const reproSeed = input.rootSeed ?? input.seed;
  const reproFilter = input.reproFilter ?? input.id;
  const repro = `MIDGARD_ADVERSARIAL_FUZZ_SEED=${reproSeed.toString()} MIDGARD_ADVERSARIAL_FUZZ_FAMILIES=${reproFilter} node scripts/contrib.mjs test --package mg-challenger --file tests/adversarial-fuzz/adversarial-fuzz.test.ts`;
  return [
    `[adversarial-fuzz FAILURE] id=${input.id} family=${input.family} dir=${input.direction} seed=${input.seed.toString()}${input.rootSeed === undefined ? "" : ` rootSeed=${input.rootSeed.toString()}`}`,
    ...(input.mutationSummary === undefined
      ? []
      : [`  mutation: ${input.mutationSummary}`]),
    `  detail: ${input.detail}`,
    `  repro:  ${repro}`,
  ].join("\n");
};

export const summarizeTelemetry = (
  records: readonly CaseTelemetry[],
): string => {
  if (records.length === 0) return "no cases recorded";
  let peakBytes = 0;
  let peakMem = 0n;
  let peakCpu = 0n;
  let totalProofTxs = 0;
  for (const record of records) {
    totalProofTxs += record.proofTxCount;
    if (record.peakSignedBytes > peakBytes) peakBytes = record.peakSignedBytes;
    if (record.peakMemoryUnits > peakMem) peakMem = record.peakMemoryUnits;
    if (record.peakCpuUnits > peakCpu) peakCpu = record.peakCpuUnits;
  }
  return `cases=${records.length.toString()} proofTxs=${totalProofTxs.toString()} peakBytes=${peakBytes.toString()}/${VAN_ROSSEM_MAX_SIGNED_TX_BYTES.toString()} peakMem=${peakMem.toString()}/${VAN_ROSSEM_MAX_MEMORY_UNITS.toString()} peakCpu=${peakCpu.toString()}/${VAN_ROSSEM_MAX_CPU_UNITS.toString()}`;
};
