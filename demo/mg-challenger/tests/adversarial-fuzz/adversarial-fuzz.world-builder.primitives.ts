import * as CoreCodec from "@al-ft/midgard-core/codec";
import { computeHash32 } from "@al-ft/midgard-core/codec/hash";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type * as SDK from "@al-ft/midgard-sdk/core";
import { encodeMidgardCekCardanoFlatProgram } from "@al-ft/midgard-validation/cek-program";
import {
  EMPTY_CBOR_LIST,
  makeOutput,
  nativeScriptWitness,
  plutusV3ScriptWitness,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { Lambda, UPLCConst, UPLCProgram } from "@al-ft/midgard-validation/uplc";
import { CML } from "@lucid-evolution/lucid";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import type {
  AdversarialBuildContext,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";

export type FuzzKeypair = Readonly<{
  readonly privateKey: CML.PrivateKey;
  readonly keyHash: Buffer;
  readonly keyHashHex: string;
  readonly addressBytes: Buffer;
  readonly addressBech32: string;
  readonly addressData: SDK.AddressData;
}>;

export type FuzzWorld = Readonly<{
  readonly rng: ExtendedRng;
  readonly keys: readonly FuzzKeypair[];
  readonly primaryKey: FuzzKeypair;
  readonly secondaryKey: FuzzKeypair;
  readonly predecessorLedger: readonly CanonicalLedgerEntry[];
  readonly pubkeyEntries: readonly CanonicalLedgerEntry[];
  readonly multiAssetEntry: CanonicalLedgerEntry;
  readonly nativeScriptWitness: Buffer;
  readonly nativeScriptHash: Buffer;
  readonly nativeScriptEntry: CanonicalLedgerEntry;
  readonly plutusV3Witness: Buffer;
  readonly plutusV3Hash: Buffer;
  readonly plutusV3Entry: CanonicalLedgerEntry;
  readonly protectedEntry: CanonicalLedgerEntry;
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
}>;

export const alignToSlotEnd = (
  l1SlotConfig: L1SlotConfig,
  minUnixTimeMs: bigint,
): bigint => {
  const zeroTime = BigInt(l1SlotConfig.zeroTime);
  const slotLength = BigInt(l1SlotConfig.slotLength);
  if (minUnixTimeMs < zeroTime) return zeroTime + slotLength - 1n;
  const slotIndex = (minUnixTimeMs - zeroTime) / slotLength;
  return zeroTime + (slotIndex + 1n) * slotLength - 1n;
};

export const computeBlockWindow = async (
  ctx: AdversarialBuildContext,
  inclusionTimesMs: readonly number[],
): Promise<
  Readonly<{ readonly startTime: bigint; readonly endTime: bigint }>
> => {
  const slotLen = BigInt(ctx.l1SlotConfig.slotLength);
  if (inclusionTimesMs.length === 0) {
    const now = BigInt(ctx.nowMs());
    const minPre =
      ctx.genesisEndTime + 2_000n > now + 30_000n
        ? ctx.genesisEndTime + 2_000n
        : now + 30_000n;
    const startTime = alignToSlotEnd(ctx.l1SlotConfig, minPre);
    const endTime = alignToSlotEnd(ctx.l1SlotConfig, startTime + 30_000n);
    return { startTime, endTime };
  }
  const minInc = BigInt(Math.min(...inclusionTimesMs));
  const maxInc = BigInt(Math.max(...inclusionTimesMs));
  const nowBefore = BigInt(ctx.nowMs());
  if (maxInc + 10_000n - nowBefore > 400_000n) {
    const target = Number(maxInc - 350_000n);
    if (target > Number(nowBefore) && target < Number(minInc) - 30_000) {
      await ctx.advanceToMs(target);
    }
  }
  const now = BigInt(ctx.nowMs());
  const minStart =
    ctx.genesisEndTime + 2_000n > now + 20_000n
      ? ctx.genesisEndTime + 2_000n
      : now + 20_000n;
  let startTime = alignToSlotEnd(ctx.l1SlotConfig, minStart);
  if (startTime >= minInc) {
    startTime = alignToSlotEnd(ctx.l1SlotConfig, minInc - slotLen) - slotLen;
  }
  const endTime = alignToSlotEnd(ctx.l1SlotConfig, maxInc + 5_000n);
  return { startTime, endTime };
};

export const makeSeededKeypair = (seedBytes: Buffer): FuzzKeypair => {
  const normalized =
    seedBytes.length === 32 ? seedBytes : computeHash32(seedBytes);
  const privateKey = CML.PrivateKey.from_normal_bytes(normalized);
  const publicKey = privateKey.to_public();
  let pubKeyHash: CML.Ed25519KeyHash | undefined;
  let credential: CML.Credential | undefined;
  let enterprise: CML.EnterpriseAddress | undefined;
  let address: CML.Address | undefined;
  try {
    pubKeyHash = publicKey.hash();
    const keyHash = Buffer.from(pubKeyHash.to_raw_bytes());
    const keyHashHex = keyHash.toString("hex");
    credential = CML.Credential.new_pub_key(pubKeyHash);
    enterprise = CML.EnterpriseAddress.new(0, credential);
    address = enterprise.to_address();
    const addressData: SDK.AddressData = {
      paymentCredential: { PublicKeyCredential: [keyHashHex] },
      stakeCredential: null,
    };
    return Object.freeze({
      privateKey,
      keyHash,
      keyHashHex,
      addressBytes: Buffer.from(address.to_raw_bytes()),
      addressBech32: address.to_bech32(),
      addressData,
    });
  } finally {
    address?.free();
    enterprise?.free();
    credential?.free();
    pubKeyHash?.free();
    publicKey.free();
  }
};

export const makeEnterpriseAddressBytes = (
  networkTag: 0 | 1,
  keyHash: Buffer,
): Buffer => Buffer.concat([Buffer.from([0x60 | networkTag]), keyHash]);

export const scriptEnterpriseAddress = (scriptHash: Buffer): Buffer => {
  const hash = CML.ScriptHash.from_raw_bytes(scriptHash);
  let credential: CML.Credential | undefined;
  let enterprise: CML.EnterpriseAddress | undefined;
  let address: CML.Address | undefined;
  try {
    credential = CML.Credential.new_script(hash);
    enterprise = CML.EnterpriseAddress.new(0, credential);
    address = enterprise.to_address();
    return Buffer.from(address.to_raw_bytes());
  } finally {
    address?.free();
    enterprise?.free();
    credential?.free();
    hash.free();
  }
};

export const makeMultiAssetOutputCbor = (input: {
  readonly addressBytes: Buffer;
  readonly lovelace: bigint;
  readonly assets?: ReadonlyMap<string, ReadonlyMap<string, bigint>>;
  readonly datumCbor?: Buffer;
  readonly referenceScriptCbor?: Buffer;
}): Buffer => {
  const entries: (readonly [Buffer, Buffer])[] = [
    [
      CoreCodec.encodeCborUnsigned(0n),
      CoreCodec.encodeCborBytes(input.addressBytes),
    ],
    [
      CoreCodec.encodeCborUnsigned(1n),
      CoreCodec.encodeMidgardValue({
        lovelace: input.lovelace,
        assets: input.assets ?? new Map(),
      }),
    ],
  ];
  if (input.datumCbor !== undefined) {
    entries.push([
      CoreCodec.encodeCborUnsigned(2n),
      CoreCodec.encodeCborBytes(
        CoreCodec.encodeMidgardDatum({ kind: "inline", cbor: input.datumCbor }),
      ),
    ]);
  }
  if (input.referenceScriptCbor !== undefined) {
    entries.push([CoreCodec.encodeCborUnsigned(3n), input.referenceScriptCbor]);
  }
  return CoreCodec.encodeCborMapRaw(entries);
};

export const nativeToForcedCbor = (txCbor: Buffer): Buffer => {
  const canonical = CoreCodec.decodeMidgardNativeTxCanonical(txCbor);
  return CoreCodec.encodeMidgardForcedTxCanonical(
    CoreCodec.materializeMidgardForcedTxFromCanonical({
      version: canonical.version,
      body: canonical.body,
      witnessSet: canonical.witnessSet,
    }),
  );
};

export const makeSignedNativeTx = (input: {
  readonly spendInputs: readonly Buffer[];
  readonly referenceInputs?: readonly Buffer[];
  readonly outputs: readonly Buffer[];
  readonly fee?: bigint;
  readonly signers?: readonly CML.PrivateKey[];
  readonly requiredSignerItems?: readonly Buffer[];
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
  readonly mintPreimageCbor?: Buffer;
  readonly scriptWitnesses?: readonly Buffer[];
  readonly redeemerTxWitsPreimageCbor?: Buffer;
  readonly scriptLanguages?: readonly "PlutusV3"[];
  readonly observerItems?: readonly Buffer[];
  readonly scriptDataHashOverride?: Buffer | null;
  readonly networkId?: bigint;
  readonly validity?: CoreCodec.MidgardTxValidity;
}): {
  readonly txId: Buffer;
  readonly txCbor: Buffer;
  readonly forcedCbor: Buffer;
} => {
  const redeemerPreimage = input.redeemerTxWitsPreimageCbor ?? EMPTY_CBOR_LIST;
  const scriptIntegrityHash =
    input.scriptDataHashOverride === null
      ? CoreCodec.EMPTY_NULL_ROOT
      : input.scriptDataHashOverride !== undefined
        ? Buffer.from(input.scriptDataHashOverride)
        : input.scriptLanguages !== undefined &&
            input.scriptLanguages.length > 0
          ? CoreCodec.computeScriptIntegrityHashForLanguages(
              CoreCodec.midgardFieldCommitment(redeemerPreimage),
              input.scriptLanguages,
            )
          : CoreCodec.EMPTY_NULL_ROOT;
  const body: CoreCodec.MidgardNativeTxBodyCanonical = {
    spendInputsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage(
      input.spendInputs,
    ),
    referenceInputsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage(
      input.referenceInputs ?? [],
    ),
    outputsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage(input.outputs),
    fee: input.fee ?? 0n,
    validityIntervalStart:
      input.validityIntervalStart ?? CoreCodec.MIDGARD_POSIX_TIME_NONE,
    validityIntervalEnd:
      input.validityIntervalEnd ?? CoreCodec.MIDGARD_POSIX_TIME_NONE,
    requiredObserversPreimageCbor: CoreCodec.encodeMidgardFieldPreimage(
      input.observerItems ?? [],
    ),
    requiredSignersPreimageCbor: CoreCodec.encodeMidgardFieldPreimage(
      input.requiredSignerItems ?? [],
    ),
    mintPreimageCbor: input.mintPreimageCbor ?? EMPTY_CBOR_LIST,
    scriptIntegrityHash,
    auxiliaryDataHash: CoreCodec.EMPTY_NULL_ROOT,
    networkId: input.networkId ?? CoreCodec.MIDGARD_NATIVE_NETWORK_ID_NONE,
  };
  const version = CoreCodec.MIDGARD_NATIVE_TX_VERSION;
  const validity = input.validity ?? "TxIsValid";
  const bodyHash = CoreCodec.computeMidgardNativeTxId({
    version,
    transactionBody: CoreCodec.deriveMidgardNativeTxBodyCompact(body),
    transactionWitnessSetHash: Buffer.alloc(32),
    validity,
  });
  const signers = input.signers ?? [];
  let addrTxWitsPreimageCbor: Buffer;
  if (signers.length === 0) {
    addrTxWitsPreimageCbor = EMPTY_CBOR_LIST;
  } else {
    const txHash = CML.TransactionHash.from_raw_bytes(bodyHash);
    try {
      addrTxWitsPreimageCbor = CoreCodec.encodeMidgardFieldPreimage(
        signers
          .map((key) => {
            const witness = CML.make_vkey_witness(txHash, key);
            try {
              return Buffer.from(witness.to_cbor_bytes());
            } finally {
              witness.free();
            }
          })
          .sort(CoreCodec.compareMidgardAddressWitnessItems),
      );
    } finally {
      txHash.free();
    }
  }
  const witnessSet: CoreCodec.MidgardNativeTxWitnessSetCanonical = {
    addrTxWitsPreimageCbor,
    scriptTxWitsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage(
      input.scriptWitnesses ?? [],
    ),
    redeemerTxWitsPreimageCbor: redeemerPreimage,
  };
  const full: CoreCodec.MidgardNativeTxFull = {
    version,
    validity,
    compact: CoreCodec.deriveMidgardNativeTxCompact(
      body,
      witnessSet,
      validity,
      version,
    ),
    body,
    witnessSet,
  };
  const txId = CoreCodec.computeMidgardNativeTxId(full);
  return {
    txId,
    txCbor: CoreCodec.encodeMidgardNativeTxCanonical(full),
    forcedCbor: CoreCodec.encodeMidgardForcedTxCanonical(
      CoreCodec.materializeMidgardForcedTxFromCanonical({
        version,
        body,
        witnessSet,
      }),
    ),
  };
};

export const createFuzzWorld = (
  rng: ExtendedRng,
  options?: {
    readonly minFeeA?: bigint;
    readonly minFeeB?: bigint;
    readonly expectedNetworkId?: bigint;
  },
): FuzzWorld => {
  const keys = Array.from({ length: 4 }, () =>
    makeSeededKeypair(rng.bytes(32)),
  );
  const primaryKey = keys[0]!;
  const secondaryKey = keys[1]!;
  const makeOutRef = (index: number): Buffer =>
    CoreCodec.encodeMidgardSpendInputItem({
      txId: rng.bytes(32),
      outputIndex: index,
    });
  const randLovelace = (): bigint => rng.bigintBetween(5_000_000n, 25_000_000n);
  const pubkeyEntries: CanonicalLedgerEntry[] = Array.from(
    { length: 4 },
    (_, index) => ({
      outRef: makeOutRef(index),
      output: makeOutput(randLovelace(), primaryKey.addressBytes),
    }),
  );
  const tokenCount = 3 + rng.int(3);
  const assets = new Map<string, Map<string, bigint>>();
  for (let index = 0; index < tokenCount; index += 1) {
    assets.set(
      rng.hex(28),
      new Map([[rng.hex(4 + rng.int(5)), rng.bigintBetween(1n, 1_000_000n)]]),
    );
  }
  const multiAssetEntry: CanonicalLedgerEntry = {
    outRef: makeOutRef(0),
    output: makeMultiAssetOutputCbor({
      addressBytes: primaryKey.addressBytes,
      lovelace: randLovelace(),
      assets,
    }),
  };
  const nativeVersioned = nativeScriptWitness({
    type: "all",
    scripts: [{ type: "sig", keyHash: primaryKey.keyHash }],
  });
  const nativeScriptWitnessBuf =
    CoreCodec.encodeMidgardVersionedScript(nativeVersioned);
  const nativeScriptHash = Buffer.from(
    CoreCodec.hashMidgardVersionedScript(nativeVersioned),
    "hex",
  );
  const nativeScriptEntry: CanonicalLedgerEntry = {
    outRef: makeOutRef(0),
    output: makeOutput(
      randLovelace(),
      scriptEnterpriseAddress(nativeScriptHash),
    ),
  };
  const flatProgram = encodeMidgardCekCardanoFlatProgram(
    new UPLCProgram([1, 1, 0], new Lambda(UPLCConst.unit)),
  );
  const plutusVersioned = plutusV3ScriptWitness(
    CoreCodec.encodeCbor(flatProgram),
  );
  const plutusV3WitnessBuf =
    CoreCodec.encodeMidgardVersionedScript(plutusVersioned);
  const plutusV3Hash = Buffer.from(
    CoreCodec.hashMidgardVersionedScript(plutusVersioned),
    "hex",
  );
  const plutusV3Entry: CanonicalLedgerEntry = {
    outRef: makeOutRef(0),
    output: makeOutput(randLovelace(), scriptEnterpriseAddress(plutusV3Hash)),
  };
  const protectedEntry: CanonicalLedgerEntry = {
    outRef: makeOutRef(0),
    output: makeOutput(
      randLovelace(),
      CoreCodec.protectMidgardAddress(primaryKey.addressBytes),
    ),
  };
  const predecessorLedger = [
    ...pubkeyEntries,
    multiAssetEntry,
    nativeScriptEntry,
    plutusV3Entry,
    protectedEntry,
  ].sort((left, right) => Buffer.compare(left.outRef, right.outRef));
  return Object.freeze({
    rng,
    keys: Object.freeze(keys),
    primaryKey,
    secondaryKey,
    predecessorLedger: Object.freeze(predecessorLedger),
    pubkeyEntries: Object.freeze(pubkeyEntries),
    multiAssetEntry,
    nativeScriptWitness: nativeScriptWitnessBuf,
    nativeScriptHash,
    nativeScriptEntry,
    plutusV3Witness: plutusV3WitnessBuf,
    plutusV3Hash,
    plutusV3Entry,
    protectedEntry,
    expectedNetworkId: options?.expectedNetworkId ?? 0n,
    minFeeA: options?.minFeeA ?? 0n,
    minFeeB: options?.minFeeB ?? 0n,
  });
};
