import {
  decodeMidgardNativeScript,
  type MidgardValue,
} from "@al-ft/midgard-core/codec";
import type { Address } from "@lucid-evolution/lucid";

import { LedgerColumns, type LedgerEntry } from "./ledger.js";
import type { MidgardForcedTxOutputFault } from "./ledger-tx/codec.locate-forced-tx-item-fault.js";
import type {
  MidgardLedgerOutput,
  MidgardLedgerTx,
} from "./ledger-tx/types.js";
import type { MidgardValueDelta, PhaseAValidatedTx } from "./types.js";

type Bytes = Uint8Array;

type WireVersionedScript =
  | { readonly language: "NativeCardano"; readonly scriptBytes: Bytes }
  | { readonly language: "PlutusV3"; readonly scriptBytes: Bytes }
  | { readonly language: "MidgardV1"; readonly scriptBytes: Bytes };

type WireLedgerOutput = {
  readonly address: Bytes;
  readonly value: MidgardValue;
  readonly datum?: { readonly kind: "inline"; readonly cbor: Bytes };
  readonly scriptRef?: WireVersionedScript;
};

type WireLedgerEntry = {
  readonly txId: Bytes;
  readonly outref: Bytes;
  readonly output: Bytes;
  readonly address: Address;
};

type WireLedgerTx = {
  readonly txId: Bytes;
  readonly validity: MidgardLedgerTx["validity"];
  readonly fee: bigint;
  readonly networkId?: bigint;
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
  readonly auxiliaryDataHash: Bytes;
  readonly scriptIntegrityHash: Bytes;
  readonly spendInputs: ReadonlyArray<{
    readonly txId: Bytes;
    readonly index: bigint;
  }>;
  readonly referenceInputs: ReadonlyArray<{
    readonly txId: Bytes;
    readonly index: bigint;
  }>;
  readonly outputs: readonly WireLedgerOutput[];
  readonly requiredSignerHashes: readonly Bytes[];
  readonly requiredObserverHashes: readonly Bytes[];
  readonly vkeyWitnesses: null;
  readonly witnessKeyHashes: readonly Bytes[];
  readonly scriptWitnesses: ReadonlyArray<{
    readonly index: number;
    readonly hash: Bytes;
    readonly script: WireVersionedScript;
  }>;
  readonly nativeScriptHashes: readonly Bytes[];
  readonly plutusScriptHashes: readonly Bytes[];
  readonly redeemers: ReadonlyArray<{
    readonly tag: number;
    readonly index: bigint;
    readonly dataCbor: Bytes;
    readonly exUnits: { readonly memory: bigint; readonly steps: bigint };
  }>;
  readonly mint: {
    readonly assets: ReadonlyArray<{
      readonly policyId: Bytes;
      readonly assetName: Bytes;
      readonly quantity: bigint;
    }>;
  };
  readonly requiresPlutusEvaluation: boolean;
};

export type WirePhaseACandidateV1 = {
  /** Single contiguous backing buffer transferred across worker IPC. */
  readonly arena: ArrayBuffer;
  readonly ledgerTx: WireLedgerTx;
  readonly submission: {
    readonly sourceKind: "normal" | "forced";
    readonly txCbor: Bytes;
    readonly arrivalSeq: bigint;
    readonly createdAt: Date;
  };
  readonly graph: {
    readonly spentOutRefHexes: readonly string[];
    readonly referenceOutRefHexes: readonly string[];
    readonly produced: readonly WireLedgerEntry[];
  };
  readonly derived: {
    readonly expectedNetworkId: bigint;
    readonly outputSum: MidgardValue;
    readonly mintDelta: MidgardValueDelta;
    readonly witnessKeyHashHexes: readonly string[];
    readonly nativeScriptHashHexes: readonly string[];
    readonly plutusScriptHashHexes: readonly string[];
    readonly requiredObserverHashHexes: readonly string[];
    readonly mintPolicyHashHexes: readonly string[];
    readonly redeemerWitnessHash: Bytes;
    readonly requiresLocalScriptDiscovery: boolean;
  };
  readonly heldOutputFault?: MidgardForcedTxOutputFault;
};

type PhaseACandidateWireFields =
  | "ledgerTx"
  | "submission"
  | "graph"
  | "derived"
  | "heldOutputFault";
const phaseACandidateWireIsExhaustive: Exclude<
  keyof PhaseAValidatedTx,
  PhaseACandidateWireFields
> extends never
  ? true
  : never = true;
void phaseACandidateWireIsExhaustive;

type DerivedWireFields =
  | "expectedNetworkId"
  | "outputSum"
  | "mintDelta"
  | "witnessKeyHashHexes"
  | "nativeScriptHashHexes"
  | "plutusScriptHashHexes"
  | "requiredObserverHashHexes"
  | "mintPolicyHashHexes"
  | "redeemerWitnessHash"
  | "requiresLocalScriptDiscovery";
const derivedWireIsExhaustive: Exclude<
  keyof PhaseAValidatedTx["derived"],
  DerivedWireFields
> extends never
  ? true
  : never = true;
void derivedWireIsExhaustive;

type LedgerTxWireFields =
  | "txId"
  | "validity"
  | "fee"
  | "networkId"
  | "validityIntervalStart"
  | "validityIntervalEnd"
  | "auxiliaryDataHash"
  | "scriptIntegrityHash"
  | "spendInputs"
  | "referenceInputs"
  | "outputs"
  | "requiredSignerHashes"
  | "requiredObserverHashes"
  | "vkeyWitnesses"
  | "witnessKeyHashes"
  | "scriptWitnesses"
  | "nativeScriptHashes"
  | "plutusScriptHashes"
  | "redeemers"
  | "mint"
  | "requiresPlutusEvaluation";

// Adding a semantic ledger field must force an explicit wire-format decision.
const ledgerTxWireIsExhaustive: Exclude<
  keyof MidgardLedgerTx,
  LedgerTxWireFields
> extends never
  ? true
  : never = true;
void ledgerTxWireIsExhaustive;

type ArenaPacker = (value: Buffer) => Uint8Array;

const bufferView = (value: Uint8Array): Buffer =>
  Buffer.from(value.buffer, value.byteOffset, value.byteLength);

const serializeScript = (
  script: MidgardLedgerTx["scriptWitnesses"][number]["script"],
  pack: ArenaPacker,
): WireVersionedScript => ({
  language: script.language,
  scriptBytes: pack(script.scriptBytes),
});

const deserializeScript = (
  script: WireVersionedScript,
): MidgardLedgerTx["scriptWitnesses"][number]["script"] => {
  const scriptBytes = bufferView(script.scriptBytes);
  if (script.language === "NativeCardano") {
    return {
      language: script.language,
      scriptBytes,
      nativeScript: decodeMidgardNativeScript(scriptBytes).script,
    };
  }
  return { language: script.language, scriptBytes };
};

const serializeOutput = (
  output: MidgardLedgerOutput,
  pack: ArenaPacker,
): WireLedgerOutput => ({
  address: pack(output.address),
  value: output.value,
  ...(output.datum === undefined
    ? {}
    : {
        datum: { kind: "inline" as const, cbor: pack(output.datum.cbor) },
      }),
  ...(output.scriptRef === undefined
    ? {}
    : { scriptRef: serializeScript(output.scriptRef, pack) }),
});

const deserializeOutput = (output: WireLedgerOutput): MidgardLedgerOutput => ({
  address: bufferView(output.address),
  value: output.value,
  ...(output.datum === undefined
    ? {}
    : {
        datum: { kind: "inline" as const, cbor: bufferView(output.datum.cbor) },
      }),
  ...(output.scriptRef === undefined
    ? {}
    : { scriptRef: deserializeScript(output.scriptRef) }),
});

const serializeLedgerEntry = (
  entry: LedgerEntry,
  txId: Buffer,
  txIdView: Uint8Array,
  pack: ArenaPacker,
): WireLedgerEntry => ({
  txId:
    entry[LedgerColumns.TX_ID] === txId
      ? txIdView
      : pack(entry[LedgerColumns.TX_ID]),
  outref: pack(entry[LedgerColumns.OUTREF]),
  output: pack(entry[LedgerColumns.OUTPUT]),
  address: entry[LedgerColumns.ADDRESS],
});

const deserializeLedgerEntry = (entry: WireLedgerEntry): LedgerEntry => ({
  [LedgerColumns.TX_ID]: bufferView(entry.txId),
  [LedgerColumns.OUTREF]: bufferView(entry.outref),
  [LedgerColumns.OUTPUT]: bufferView(entry.output),
  [LedgerColumns.ADDRESS]: entry.address,
});

const measureCandidateBytes = (
  candidate: PhaseAValidatedTx,
  omitTxCbor: boolean,
): number => {
  const tx = candidate.ledgerTx;
  let total =
    tx.txId.byteLength +
    tx.auxiliaryDataHash.byteLength +
    tx.scriptIntegrityHash.byteLength +
    candidate.derived.redeemerWitnessHash.byteLength +
    (omitTxCbor ? 0 : candidate.submission.txCbor.byteLength);
  for (const input of tx.spendInputs) total += input.txId.byteLength;
  for (const input of tx.referenceInputs) total += input.txId.byteLength;
  for (const output of tx.outputs) {
    total += output.address.byteLength;
    if (output.datum !== undefined) total += output.datum.cbor.byteLength;
    if (output.scriptRef !== undefined) {
      total += output.scriptRef.scriptBytes.byteLength;
    }
  }
  for (const h of tx.requiredSignerHashes) total += h.byteLength;
  for (const h of tx.requiredObserverHashes) total += h.byteLength;
  for (const h of tx.witnessKeyHashes) total += h.byteLength;
  for (const w of tx.scriptWitnesses) {
    total += w.hash.byteLength + w.script.scriptBytes.byteLength;
  }
  for (const h of tx.nativeScriptHashes) total += h.byteLength;
  for (const h of tx.plutusScriptHashes) total += h.byteLength;
  for (const r of tx.redeemers) total += r.dataCbor.byteLength;
  for (const a of tx.mint.assets) {
    total += a.policyId.byteLength + a.assetName.byteLength;
  }
  for (const entry of candidate.graph.produced) {
    if (entry[LedgerColumns.TX_ID] !== tx.txId) {
      total += entry[LedgerColumns.TX_ID].byteLength;
    }
    total +=
      entry[LedgerColumns.OUTREF].byteLength +
      entry[LedgerColumns.OUTPUT].byteLength;
  }
  return total;
};

export const serializePhaseACandidate = (
  candidate: PhaseAValidatedTx,
  options?: { readonly omitTxCbor?: boolean },
): WirePhaseACandidateV1 => {
  const tx = candidate.ledgerTx;
  const omitTxCbor = options?.omitTxCbor === true;
  const arena = new ArrayBuffer(measureCandidateBytes(candidate, omitTxCbor));
  const arenaBytes = new Uint8Array(arena);
  let offset = 0;
  const pack: ArenaPacker = (value) => {
    const start = offset;
    const len = value.byteLength;
    if (len > 0) {
      arenaBytes.set(value, start);
      offset += len;
    }
    return new Uint8Array(arena, start, len);
  };
  const txIdView = pack(tx.txId);
  return {
    arena,
    ledgerTx: {
      txId: txIdView,
      validity: tx.validity,
      fee: tx.fee,
      networkId: tx.networkId,
      validityIntervalStart: tx.validityIntervalStart,
      validityIntervalEnd: tx.validityIntervalEnd,
      auxiliaryDataHash: pack(tx.auxiliaryDataHash),
      scriptIntegrityHash: pack(tx.scriptIntegrityHash),
      spendInputs: tx.spendInputs.map((input) => ({
        txId: pack(input.txId),
        index: input.index,
      })),
      referenceInputs: tx.referenceInputs.map((input) => ({
        txId: pack(input.txId),
        index: input.index,
      })),
      outputs: tx.outputs.map((output) => serializeOutput(output, pack)),
      requiredSignerHashes: tx.requiredSignerHashes.map(pack),
      requiredObserverHashes: tx.requiredObserverHashes.map(pack),
      vkeyWitnesses: null,
      witnessKeyHashes: tx.witnessKeyHashes.map(pack),
      scriptWitnesses: tx.scriptWitnesses.map((witness) => ({
        index: witness.index,
        hash: pack(witness.hash),
        script: serializeScript(witness.script, pack),
      })),
      nativeScriptHashes: tx.nativeScriptHashes.map(pack),
      plutusScriptHashes: tx.plutusScriptHashes.map(pack),
      redeemers: tx.redeemers.map((redeemer) => ({
        tag: redeemer.tag,
        index: redeemer.index,
        dataCbor: pack(redeemer.dataCbor),
        exUnits: redeemer.exUnits,
      })),
      mint: {
        assets: tx.mint.assets.map((asset) => ({
          policyId: pack(asset.policyId),
          assetName: pack(asset.assetName),
          quantity: asset.quantity,
        })),
      },
      requiresPlutusEvaluation: tx.requiresPlutusEvaluation,
    },
    submission: {
      sourceKind: candidate.submission.sourceKind,
      txCbor: omitTxCbor
        ? new Uint8Array(arena, offset, 0)
        : pack(candidate.submission.txCbor),
      arrivalSeq: candidate.submission.arrivalSeq,
      createdAt: candidate.submission.createdAt,
    },
    graph: {
      spentOutRefHexes: candidate.graph.spentOutRefHexes,
      referenceOutRefHexes: candidate.graph.referenceOutRefHexes,
      produced: candidate.graph.produced.map((entry) =>
        serializeLedgerEntry(entry, tx.txId, txIdView, pack),
      ),
    },
    derived: {
      expectedNetworkId: candidate.derived.expectedNetworkId,
      outputSum: candidate.derived.outputSum,
      mintDelta: candidate.derived.mintDelta,
      witnessKeyHashHexes: candidate.derived.witnessKeyHashHexes,
      nativeScriptHashHexes: candidate.derived.nativeScriptHashHexes,
      plutusScriptHashHexes: candidate.derived.plutusScriptHashHexes,
      requiredObserverHashHexes: candidate.derived.requiredObserverHashHexes,
      mintPolicyHashHexes: candidate.derived.mintPolicyHashHexes,
      redeemerWitnessHash: pack(candidate.derived.redeemerWitnessHash),
      requiresLocalScriptDiscovery:
        candidate.derived.requiresLocalScriptDiscovery,
    },
    ...(candidate.heldOutputFault === undefined
      ? {}
      : { heldOutputFault: candidate.heldOutputFault }),
  } satisfies WirePhaseACandidateV1;
};

export const deserializePhaseACandidate = (
  candidate: Omit<WirePhaseACandidateV1, "arena">,
): PhaseAValidatedTx => ({
  ledgerTx: {
    txId: bufferView(candidate.ledgerTx.txId),
    validity: candidate.ledgerTx.validity,
    fee: candidate.ledgerTx.fee,
    networkId: candidate.ledgerTx.networkId,
    validityIntervalStart: candidate.ledgerTx.validityIntervalStart,
    validityIntervalEnd: candidate.ledgerTx.validityIntervalEnd,
    auxiliaryDataHash: bufferView(candidate.ledgerTx.auxiliaryDataHash),
    scriptIntegrityHash: bufferView(candidate.ledgerTx.scriptIntegrityHash),
    spendInputs: candidate.ledgerTx.spendInputs.map((input) => ({
      txId: bufferView(input.txId),
      index: input.index,
    })),
    referenceInputs: candidate.ledgerTx.referenceInputs.map((input) => ({
      txId: bufferView(input.txId),
      index: input.index,
    })),
    outputs: candidate.ledgerTx.outputs.map(deserializeOutput),
    requiredSignerHashes:
      candidate.ledgerTx.requiredSignerHashes.map(bufferView),
    requiredObserverHashes:
      candidate.ledgerTx.requiredObserverHashes.map(bufferView),
    vkeyWitnesses: [],
    witnessKeyHashes: candidate.ledgerTx.witnessKeyHashes.map(bufferView),
    scriptWitnesses: candidate.ledgerTx.scriptWitnesses.map((witness) => ({
      index: witness.index,
      hash: bufferView(witness.hash),
      script: deserializeScript(witness.script),
    })),
    nativeScriptHashes: candidate.ledgerTx.nativeScriptHashes.map(bufferView),
    plutusScriptHashes: candidate.ledgerTx.plutusScriptHashes.map(bufferView),
    redeemers: candidate.ledgerTx.redeemers.map((redeemer) => ({
      tag: redeemer.tag,
      index: redeemer.index,
      dataCbor: bufferView(redeemer.dataCbor),
      exUnits: redeemer.exUnits,
    })),
    mint: {
      assets: candidate.ledgerTx.mint.assets.map((asset) => ({
        policyId: bufferView(asset.policyId),
        assetName: bufferView(asset.assetName),
        quantity: asset.quantity,
      })),
    },
    requiresPlutusEvaluation: candidate.ledgerTx.requiresPlutusEvaluation,
  },
  submission: {
    sourceKind: candidate.submission.sourceKind,
    txCbor: bufferView(candidate.submission.txCbor),
    arrivalSeq: candidate.submission.arrivalSeq,
    createdAt: candidate.submission.createdAt,
  },
  graph: {
    spentOutRefHexes: candidate.graph.spentOutRefHexes,
    referenceOutRefHexes: candidate.graph.referenceOutRefHexes,
    produced: candidate.graph.produced.map(deserializeLedgerEntry),
  },
  derived: {
    expectedNetworkId: candidate.derived.expectedNetworkId,
    outputSum: candidate.derived.outputSum,
    mintDelta: candidate.derived.mintDelta,
    witnessKeyHashHexes: candidate.derived.witnessKeyHashHexes,
    nativeScriptHashHexes: candidate.derived.nativeScriptHashHexes,
    plutusScriptHashHexes: candidate.derived.plutusScriptHashHexes,
    requiredObserverHashHexes: candidate.derived.requiredObserverHashHexes,
    mintPolicyHashHexes: candidate.derived.mintPolicyHashHexes,
    redeemerWitnessHash: bufferView(candidate.derived.redeemerWitnessHash),
    requiresLocalScriptDiscovery:
      candidate.derived.requiresLocalScriptDiscovery,
  },
  ...(candidate.heldOutputFault === undefined
    ? {}
    : { heldOutputFault: candidate.heldOutputFault }),
});
