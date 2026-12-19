import { describe, expect, it } from "vitest";

import {
  unpackBlockReplayResult,
  unpackExtractedOutRefs,
  unpackStatefulBatchResult,
  unpackStatelessResults,
} from "../src/native-validator.wire-unpack.js";
import { MidgardUplcCapabilityError } from "../src/plutus-script-evaluator.capability-error.js";
import { RejectCodes } from "../src/types.js";

const txId = Buffer.alloc(32, 0x43);
const emptyDeltas = Buffer.alloc(12);
const u32 = (n: number): Buffer => {
  const bytes = Buffer.alloc(4);
  bytes.writeUInt32LE(n);
  return bytes;
};

// Only a rejected normal event determines the first normal fault.
const reply = (
  blockOk: number,
  firstFault: number,
  status: number,
  payload = Buffer.alloc(0),
  deltas = emptyDeltas,
) =>
  Buffer.concat([
    Buffer.of(blockOk),
    u32(firstFault),
    Buffer.alloc(24),
    u32(1),
    u32(0),
    Buffer.of(status),
    txId,
    payload,
    deltas,
  ]);

describe("native replay replies", () => {
  it("attributes an interrupted CEK run to its ordered event and transaction", () => {
    const result = unpackBlockReplayResult(reply(0, 0, 2));
    const verdict = result.verdicts[0]!;
    if (verdict.ok) throw new Error("expected no verdict");
    expect(verdict).toMatchObject({
      eventIndex: 0,
      rejection: {
        txId,
        consensusPhase: "cek",
        code: RejectCodes.PlutusEvaluationUnavailable,
        detail: "UPLC native evaluator panicked",
      },
    });
    expect(verdict.cekUnavailable).toBeInstanceOf(MidgardUplcCapabilityError);
    expect(String(verdict.cekUnavailable)).toBe(
      "MidgardUplcCapabilityError: UPLC script evaluation is unavailable",
    );
    expect(verdict.cekUnavailable?.cause).toEqual(
      new Error("UPLC native evaluator panicked"),
    );
  });

  it("never counts a preparation failure, even with an identical message", () => {
    const detail = Buffer.from("UPLC native evaluator panicked");
    const payload = Buffer.concat([
      Buffer.of(21, 0, 11, 0, detail.length, 0),
      detail,
    ]);
    const verdict = unpackBlockReplayResult(reply(0, 0, 1, payload))
      .verdicts[0];
    expect(verdict).toMatchObject({ ok: false, rejection: { txId } });
    expect(verdict).not.toHaveProperty("cekUnavailable");
    expect(
      unpackBlockReplayResult(reply(1, 0xffff_ffff, 1, payload)).blockOk,
    ).toBe(true);
    expect(() =>
      unpackBlockReplayResult(reply(2, 0xffff_ffff, 1, payload)),
    ).toThrow("Unknown native tag 2");
  });

  it("allows an interrupted forced event without hiding a normal fault", () => {
    const forced = { sourceKind: "forced" as const, txCbor: Buffer.alloc(0) };
    const normal = { sourceKind: "normal" as const, txCbor: Buffer.alloc(0) };
    const interrupted = reply(1, 0xffff_ffff, 2);
    const { verdicts } = unpackBlockReplayResult(interrupted, [forced]);
    expect(verdicts[0]?.ok).toBe(false);
    expect(verdicts[0]).toHaveProperty(
      "cekUnavailable",
      expect.any(MidgardUplcCapabilityError),
    );
    expect(() => unpackBlockReplayResult(interrupted, [normal])).toThrow(
      "Inconsistent native block verdict",
    );
    expect(() => unpackBlockReplayResult(reply(0, 0, 2), [forced])).toThrow(
      "Inconsistent native block verdict",
    );
    expect(() =>
      unpackBlockReplayResult(interrupted, [forced, normal]),
    ).toThrow("Incomplete native replay");
  });

  it("binds each complete replay delta to its accepted event and checks execution totals", () => {
    const normal = [{ txCbor: Buffer.alloc(0) }];
    const success = (index: number, cpu: number, mem: number) => {
      const units = Buffer.concat([u32(cpu), u32(0), u32(mem), u32(0)]);
      const bytes = reply(
        1,
        0xffff_ffff,
        0,
        Buffer.concat([Buffer.alloc(8), u32(1), units]),
        Buffer.concat([Buffer.alloc(8), u32(1), u32(index), Buffer.alloc(8)]),
      );
      units.copy(bytes, 13);
      return bytes;
    };
    expect(
      unpackBlockReplayResult(success(0, 2, 3), normal).stepDeltas,
    ).toHaveLength(1);
    expect(() => unpackBlockReplayResult(success(1, 2, 3), normal)).toThrow(
      "Unordered native step deltas",
    );
    expect(() =>
      unpackBlockReplayResult(
        reply(1, 0xffff_ffff, 0, Buffer.alloc(12)),
        normal,
      ),
    ).toThrow("Incomplete native step deltas");
    expect(() => unpackBlockReplayResult(success(0, 0, 3), normal)).toThrow(
      "Missing execution units",
    );
    const contradictory = success(0, 2, 3);
    contradictory.writeUInt32LE(4, 21);
    expect(() => unpackBlockReplayResult(contradictory, normal)).toThrow(
      "Inconsistent native block verdict",
    );
  });

  it("rejects unknown tags, contradictory fault locations and incomplete frames", () => {
    const valid = reply(0, 0, 2);
    const unordered = Buffer.from(valid);
    unordered.writeUInt32LE(1, 33);
    for (const bytes of [
      reply(3, 0xffff_ffff, 0, Buffer.alloc(12)),
      reply(0, 0xffff_ffff, 2),
      reply(0, 0, 0, Buffer.alloc(12)),
      reply(0, 0, 3, Buffer.of(21, 0, 11, 0, 255, 255)),
      reply(0, 1, 2),
      unordered,
      valid.subarray(0, -1),
      Buffer.concat([valid, Buffer.of(0)]),
    ]) {
      expect(() => unpackBlockReplayResult(bytes)).toThrow();
    }
  });

  it("checks native batch status, flag and delta tags before returning data", () => {
    expect(() =>
      unpackExtractedOutRefs(Buffer.concat([u32(1), Buffer.of(2)])),
    ).toThrow("Unknown native tag 2");
    const flags = Buffer.concat([
      u32(1),
      Buffer.alloc(41),
      Buffer.of(8),
      Buffer.alloc(12),
    ]);
    expect(() => unpackStatelessResults(flags, false)).toThrow(
      "Unknown native tag 8",
    );
    const deltas = Buffer.concat([Buffer.alloc(32), Buffer.of(2)]);
    expect(() => unpackStatefulBatchResult(deltas)).toThrow(
      "Unknown native tag 2",
    );
  });
});
