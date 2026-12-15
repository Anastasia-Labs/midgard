import type {
  NativeBlockEventInput,
  NativeBlockEventVerdict,
  NativeBlockReplayResult,
  NativeBlockStepDelta,
  NativeExtractedOutRefs,
  NativeScriptExUnits,
  NativeStatefulAccepted,
  NativeStatefulBatchResult,
  NativeStatefulRejected,
  NativeStatelessItemResult,
  NativeUtxoEntry,
} from "./native-validator.wire-pack.js";
import {
  CONSENSUS_PHASE_BY_ID,
  REJECT_CODE_BY_ID,
} from "./native-validator.wire-tags.js";
import { uplcEvaluationError } from "./plutus-script-evaluator.capability-error.js";
import type { RejectSubject } from "./reject-subject.js";
import { RejectCodes, type RejectedTx } from "./types.js";

class WireReader {
  cursor = 0;
  constructor(readonly buf: Buffer) {}

  u8(): number {
    return this.buf.readUInt8(this.cursor++);
  }
  tag(max = 1): number {
    const tag = this.u8();
    if (tag > max) throw new Error(`Unknown native tag ${tag.toString()}`);
    return tag;
  }
  finish(): void {
    if (this.cursor !== this.buf.length)
      throw new Error("Invalid native response length");
  }
  u16(): number {
    const v = this.buf.readUInt16LE(this.cursor);
    this.cursor += 2;
    return v;
  }
  u32(): number {
    const v = this.buf.readUInt32LE(this.cursor);
    this.cursor += 4;
    return v;
  }
  u64(): bigint {
    const v = this.buf.readBigUInt64LE(this.cursor);
    this.cursor += 8;
    return v;
  }
  bytes(len: number): Buffer {
    if (len > this.buf.length - this.cursor)
      throw new Error("Truncated native bytes");
    const slice = this.buf.subarray(this.cursor, this.cursor + len);
    this.cursor += len;
    return Buffer.from(slice);
  }
  readSubject(): RejectSubject | undefined {
    const tag = this.u8();
    switch (tag) {
      case 0:
        return undefined;
      case 1:
        return {
          arm: "FieldItemWidthIllegal",
          fieldIndex: this.u64(),
          itemIndex: this.u64(),
        };
      case 2:
        return {
          arm: "DuplicateInput",
          first: { fieldIndex: this.u64(), itemIndex: this.u64() },
          second: { fieldIndex: this.u64(), itemIndex: this.u64() },
        };
      case 3:
        return { arm: "AddressWitnessSignatureInvalid", index: this.u64() };
      case 4:
        return { arm: "RequiredSignerUnsigned", index: this.u64() };
      case 5:
        return { arm: "WitnessNativeScriptFalse", index: this.u64() };
      case 6:
        return { arm: "WitnessNativeScriptMalformed", index: this.u64() };
      case 7:
        return { arm: "WitnessScriptHeaderMalformed", index: this.u64() };
      case 8:
        return { arm: "ObserverOrderInvalid", index: this.u64() };
      case 9:
        return { arm: "ScriptIntegrityHashMissing" };
      case 10:
        return { arm: "ObserversForbiddenOnUntaggedNetwork" };
      case 11:
        return {
          arm: "InputNotFound",
          sourceKind: this.u64(),
          index: this.u64(),
        };
      case 12:
        return {
          arm: "InputSpentOutputNonCanonical",
          sourceKind: this.u64(),
          index: this.u64(),
        };
      case 13:
        return { arm: "SpendInputSignerMissing", index: this.u64() };
      case 14:
        return { arm: "ProtectedOutputSignerMissing", index: this.u64() };
      case 15:
        return {
          arm: "ScriptSourceMissing",
          purposeKind: this.u64(),
          purposeIndex: this.u64(),
        };
      case 16:
        return {
          arm: "RedeemerMissing",
          purposeKind: this.u64(),
          purposeIndex: this.u64(),
        };
      case 17:
        return { arm: "RedeemerMalformed", index: this.u64() };
      case 18:
        return { arm: "UnusedRedeemer", index: this.u64() };
      case 19:
        return { arm: "UnusedScriptWitness", index: this.u64() };
      case 20:
        return { arm: "ScriptIntegrityHashMismatch" };
      case 21:
        return {
          arm: "ExecutionNativeScriptFalse",
          purposeKind: this.u64(),
          purposeIndex: this.u64(),
        };
      case 22:
        return {
          arm: "ReceivePurposePlutusV3Forbidden",
          purposeKind: this.u64(),
          purposeIndex: this.u64(),
        };
      case 23:
        return {
          arm: "PlutusExecutionFailed",
          purposeKind: this.u64(),
          purposeIndex: this.u64(),
        };
      case 24:
        return { arm: "OutputNonCanonical", index: this.u64() };
      case 25:
        return { arm: "OutputBelowMinAda", index: this.u64() };
      case 26:
        return { arm: "OutputReferenceScriptMalformed", index: this.u64() };
      case 27:
        return { arm: "OutputReferenceScriptNodeLimit", index: this.u64() };
      case 28:
        return { arm: "OutputReferenceScriptDepthLimit", index: this.u64() };
      case 29:
        return {
          arm: "InputAssetAccumulationLimit",
          index: this.u64(),
          assetIndex: this.u64(),
        };
      case 30:
        return {
          arm: "OutputAssetAccumulationLimit",
          index: this.u64(),
          assetIndex: this.u64(),
        };
      case 31:
        return { arm: "MintAssetAccumulationLimit", index: this.u64() };
      case 32:
        return {
          arm: "PlutusScriptUndecodable",
          itemKind: this.u64(),
          index: this.u64(),
          refusalClass: this.u64(),
        };
      default:
        throw new Error(`Unknown native RejectSubject tag ${tag.toString()}`);
    }
  }
  readRejection(txId: Buffer): RejectedTx {
    const codeId = this.u16();
    const code = REJECT_CODE_BY_ID[codeId];
    if (code === undefined) {
      throw new Error(`Unknown native RejectCode id ${codeId.toString()}`);
    }
    const phaseId = this.u8();
    const consensusPhase = CONSENSUS_PHASE_BY_ID[phaseId];
    if (consensusPhase === undefined) {
      throw new Error(`Unknown native ConsensusPhase id ${phaseId.toString()}`);
    }
    const subject = this.readSubject();
    const detailLen = this.u16();
    const detail =
      detailLen === 0xffff
        ? null
        : this.buf.toString("utf8", this.cursor, (this.cursor += detailLen));
    return {
      txId,
      code,
      detail,
      consensusPhase,
      ...(subject !== undefined ? { subject } : {}),
    };
  }
  outRefs(count: number): Buffer[] {
    const refs = new Array<Buffer>(count);
    for (let i = 0; i < count; i++) refs[i] = this.bytes(38);
    return refs;
  }
  netDeltas() {
    const deletedOutRefs = new Array<Buffer>(this.u32());
    for (let i = 0; i < deletedOutRefs.length; i++)
      deletedOutRefs[i] = this.bytes(this.u16());
    const upsertedUtxos = new Array<NativeUtxoEntry>(this.u32());
    for (let i = 0; i < upsertedUtxos.length; i++)
      upsertedUtxos[i] = [this.bytes(this.u16()), this.bytes(this.u32())];
    return { deletedOutRefs, upsertedUtxos };
  }
  readExUnitsList(): NativeScriptExUnits[] {
    const count = this.u32();
    const out = new Array<NativeScriptExUnits>(count);
    for (let i = 0; i < count; i += 1) {
      out[i] = { cpu: this.u64(), mem: this.u64() };
    }
    return out;
  }
}

export const unpackExtractedOutRefs = (
  buf: Buffer,
): NativeExtractedOutRefs[] => {
  const r = new WireReader(buf);
  const count = r.u32();
  const out = new Array<NativeExtractedOutRefs>(count);
  for (let i = 0; i < count; i += 1) {
    const status = r.tag();
    if (status === 0) {
      const spendCount = r.u32();
      const refCount = r.u32();
      const outputCount = r.u32();
      const spendOutRefs = r.outRefs(spendCount);
      const referenceOutRefs = r.outRefs(refCount);
      out[i] = { ok: true, spendOutRefs, referenceOutRefs, outputCount };
    } else {
      out[i] = { ok: false };
    }
  }
  r.finish();
  return out;
};

export const unpackStatelessResults = (
  buf: Buffer,
  includeOutrefs: boolean,
): NativeStatelessItemResult[] => {
  const r = new WireReader(buf);
  const count = r.u32();
  const out = new Array<NativeStatelessItemResult>(count);
  for (let i = 0; i < count; i += 1) {
    const status = r.tag();
    const txId = r.bytes(32);
    if (status === 0) {
      const fee = r.u64();
      const flags = r.tag(7);
      const validityIntervalEnd = (flags & 4) !== 0 ? r.u64() : undefined;
      const spendInputCount = r.u32();
      const referenceInputCount = r.u32();
      const outputCount = r.u32();
      out[i] = {
        ok: true,
        txId,
        fee,
        ...(validityIntervalEnd !== undefined ? { validityIntervalEnd } : {}),
        requiresLocalScriptDiscovery: (flags & 1) !== 0,
        hasHeldOutputFault: (flags & 2) !== 0,
        spendInputCount,
        referenceInputCount,
        outputCount,
        ...(includeOutrefs
          ? {
              spendOutRefs: r.outRefs(spendInputCount),
              referenceOutRefs: r.outRefs(referenceInputCount),
            }
          : {}),
      };
    } else {
      out[i] = { ok: false, rejection: r.readRejection(txId) };
    }
  }
  r.finish();
  return out;
};

export const unpackStatefulBatchResult = (
  buf: Buffer,
): NativeStatefulBatchResult => {
  const r = new WireReader(buf);
  const acceptedCount = r.u32();
  const rejectedCount = r.u32();
  const totalFees = r.u64();
  const totalCpu = r.u64();
  const totalMem = r.u64();
  const accepted = new Array<NativeStatefulAccepted>(acceptedCount);
  for (let i = 0; i < acceptedCount; i += 1) {
    const inputIndex = r.u32();
    const txId = r.bytes(32);
    const fee = r.u64();
    const scriptExUnits = r.readExUnitsList();
    accepted[i] = { inputIndex, txId, fee, scriptExUnits };
  }
  const rejected = new Array<NativeStatefulRejected>(rejectedCount);
  for (let i = 0; i < rejectedCount; i += 1) {
    const inputIndex = r.u32();
    const txId = r.bytes(32);
    rejected[i] = { inputIndex, rejection: r.readRejection(txId) };
  }
  const deltas = r.tag() === 1 ? r.netDeltas() : undefined;
  r.finish();
  return { accepted, rejected, totalFees, totalCpu, totalMem, ...deltas };
};

export type CommittedScriptSummary = Readonly<{
  runs: number;
  cpu: bigint;
  scriptBytes: number;
  scriptHashes: readonly Buffer[];
}>;

export const unpackCommittedNormalImport = (
  buf: Buffer,
  eventCount: number,
) => {
  const r = new WireReader(buf);
  if (!r.bytes(4).equals(Buffer.from("MGIC")))
    throw new Error("expected a committed import");
  const pendingChecks = new Map<number, CommittedScriptSummary>();
  const pending = r.u32();
  let last = -1;
  for (let i = 0; i < pending; i++) {
    const index = r.u32();
    const runs = r.u32();
    const cpu = r.u64();
    const scriptBytes = Number(r.u64());
    const hashes = r.u32();
    if (
      index <= last ||
      hashes === 0 ||
      hashes > runs ||
      !Number.isSafeInteger(scriptBytes) ||
      hashes * 32 > buf.length - r.cursor
    ) {
      throw new Error("invalid committed script summary");
    }
    const scriptHashes = Array.from({ length: hashes }, () => r.bytes(32));
    pendingChecks.set(index, { runs, cpu, scriptBytes, scriptHashes });
    last = index;
  }
  const { verdicts, stepDeltas, firstNormalFaultIndex } =
    readBlockReplayResult(r);
  const accepted = firstNormalFaultIndex ?? eventCount;
  if (
    last >= accepted ||
    verdicts.length !== accepted + Number(firstNormalFaultIndex !== null) ||
    verdicts.length > eventCount ||
    stepDeltas.length !== accepted ||
    verdicts.some(
      (v, i) =>
        v.ok !== i < accepted ||
        (!v.ok && v.rejection.code === RejectCodes.PlutusEvaluationUnavailable),
    )
  ) {
    throw new Error("incomplete committed normal import");
  }
  return { verdicts, stepDeltas, pendingChecks };
};

/** Complete replay reports every event, including forced rejections. Only
 * accepted events produce deltas. Fail-fast and committed imports instead
 * expose a prefix and do not supply completeEvents. */
export const unpackBlockReplayResult = (
  buf: Buffer,
  completeEvents?: readonly NativeBlockEventInput[],
): NativeBlockReplayResult => {
  const result = readBlockReplayResult(new WireReader(buf));
  if (!completeEvents) return result;
  const { verdicts, stepDeltas } = result;
  if (verdicts.length !== completeEvents.length)
    throw new Error("Incomplete native replay");
  let firstFault: number | null = null;
  let step = 0;
  let cpu = 0n;
  let mem = 0n;
  for (const verdict of verdicts) {
    const i = verdict.eventIndex;
    if (!verdict.ok) {
      if (completeEvents[i]!.sourceKind !== "forced") firstFault ??= i;
      continue;
    }
    const delta = stepDeltas[step++];
    if (!delta) throw new Error("Incomplete native step deltas");
    if (delta.eventIndex !== i) throw new Error("Unordered native step deltas");
    for (const units of verdict.scriptExUnits) {
      if (!units.cpu || !units.mem) throw new Error("Missing execution units");
      cpu += units.cpu;
      mem += units.mem;
    }
  }
  if (step !== stepDeltas.length)
    throw new Error("Unexpected native step deltas");
  if (
    firstFault !== result.firstNormalFaultIndex ||
    cpu !== result.totalCpu ||
    mem !== result.totalMem
  )
    throw new Error("Inconsistent native block verdict");
  return result;
};

const readBlockReplayResult = (r: WireReader): NativeBlockReplayResult => {
  const blockOk = r.tag() === 1;
  const rawFault = r.u32();
  const firstNormalFaultIndex = rawFault === 0xffff_ffff ? null : rawFault;
  const totalFees = r.u64();
  const totalCpu = r.u64();
  const totalMem = r.u64();
  const verdictCount = r.u32();
  const verdicts = new Array<NativeBlockEventVerdict>(verdictCount);
  for (let i = 0; i < verdictCount; i += 1) {
    const eventIndex = r.u32();
    if (eventIndex !== i) throw new Error("Unordered native verdicts");
    const status = r.tag(2);
    const txId = r.bytes(32);
    if (status === 0) {
      const fee = r.u64();
      const scriptExUnits = r.readExUnitsList();
      verdicts[i] = { eventIndex, ok: true, txId, fee, scriptExUnits };
    } else if (status === 2) {
      const detail = "UPLC native evaluator panicked";
      verdicts[i] = {
        eventIndex,
        ok: false,
        rejection: {
          txId,
          code: RejectCodes.PlutusEvaluationUnavailable,
          consensusPhase: "cek",
          detail,
        },
        cekUnavailable: uplcEvaluationError(new Error(detail)),
      };
    } else {
      verdicts[i] = {
        eventIndex,
        ok: false,
        rejection: r.readRejection(txId),
      };
    }
  }
  if (
    blockOk !== (firstNormalFaultIndex === null) ||
    (firstNormalFaultIndex !== null &&
      verdicts[firstNormalFaultIndex]?.ok !== false)
  )
    throw new Error("Inconsistent native block verdict");
  const { deletedOutRefs: netDeletedOutRefs, upsertedUtxos: netUpsertedUtxos } =
    r.netDeltas();
  const stepCount = r.u32();
  const stepDeltas = new Array<NativeBlockStepDelta>(stepCount);
  for (let i = 0; i < stepCount; i += 1) {
    const eventIndex = r.u32();
    const deletedOutRefs = r.outRefs(r.u32());
    const insCount = r.u32();
    const insertedUtxos = new Array<[Buffer, Buffer]>(insCount);
    for (let j = 0; j < insCount; j += 1) {
      insertedUtxos[j] = [r.bytes(38), r.bytes(r.u32())];
    }
    stepDeltas[i] = { eventIndex, deletedOutRefs, insertedUtxos };
  }
  r.finish();
  return {
    blockOk,
    firstNormalFaultIndex,
    totalFees,
    totalCpu,
    totalMem,
    verdicts,
    netDeletedOutRefs,
    netUpsertedUtxos,
    stepDeltas,
  };
};
