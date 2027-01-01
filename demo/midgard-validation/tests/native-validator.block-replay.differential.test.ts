/**
 * Differential parity tests comparing the native Rust V1 block replay engine
 * (`replayBlockNative` / `replayBlockNativeAsync`) against sequential
 * TypeScript `replayValidationVerdictEvent` execution.
 */
import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { decodeCanonicalTransactionLeaf } from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";
import { beforeAll, describe, expect, it } from "vitest";

import {
  type NativeBlockEventInput,
  replayBlockNative,
  replayBlockNativeAsync,
  replayValidationVerdictEvent,
} from "../src/index.js";
import { MidgardRedeemerTag } from "../src/midgard-redeemers.js";
import {
  ctxV3Script,
  DIFF_L1_SLOT_CONFIG,
  DIFF_NOW_SLOT,
  failingV3Script,
  makeForcedFromNormal,
} from "./native-validator.differential.support.js";
import {
  FUNDED_OUTPUT_LOVELACE,
  hashScriptWitness,
  makeNativeTx,
  makeOutput,
  makeProtectedScriptOutput,
  makeRedeemersCbor,
  outRefFromByte,
  outRefFromTxId,
} from "./validation-fixtures.js";

beforeAll(() => ledgerEd25519SignatureReady());

describe("native Rust V1 block replay differential parity", () => {
  it("executes bound script payments against in-block and protected ledger outputs", async () => {
    const input = outRefFromByte(0x31);
    const amount = FUNDED_OUTPUT_LOVELACE;
    const script = ctxV3Script();
    const hash = hashScriptWitness(script);
    const pay = makeNativeTx({
      networkId: 0n,
      spendInputs: [input],
      outputs: [makeOutput(amount, Buffer.from("70" + hash, "hex"))],
    });
    const spend = makeNativeTx({
      networkId: 0n,
      spendInputs: [outRefFromTxId(pay.txId, 0n)],
      outputs: [makeOutput(amount)],
      scriptWitnesses: [script],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n },
      ]),
    });
    const bound = ({ txId, txCbor }: typeof pay) => ({
      expectedTxId: txId,
      expectedL2SourceValue: decodeCanonicalTransactionLeaf(txCbor).value,
      txCbor,
    });
    const params = {
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
      nowCardanoSlotNo: DIFF_NOW_SLOT,
      l1SlotConfig: DIFF_L1_SLOT_CONFIG,
      includeStepDeltas: true,
      includeNetDeltas: false,
      failFastOnNormalReject: false,
    };
    const parent = [[input, makeOutput(amount)]] as const;
    const chain = [bound(pay), bound(spend)] as const;
    const verified = await replayBlockNativeAsync(chain, parent, params);
    expect(verified.blockOk).toBe(true);
    expect(
      verified.verdicts.map((v) => v.ok && v.scriptExUnits.length),
    ).toEqual([0, 1]);
    expect(verified.stepDeltas[1]!.deletedOutRefs).toEqual([
      verified.stepDeltas[0]!.insertedUtxos[0]![0],
    ]);
    expect(verified.totalCpu).toBeGreaterThan(0n);

    // The same valid script and signature also work with a protected input.
    const protectedParent = [
      [outRefFromTxId(pay.txId, 0n), makeProtectedScriptOutput(hash, amount)],
    ] as const;
    const generic = { blockOk: true, firstNormalFaultIndex: null };
    expect(
      replayBlockNative([bound(spend)], protectedParent, params),
    ).toMatchObject(generic);
    const [{ txCbor, expectedTxId, expectedL2SourceValue }, child] = chain;
    // Optional bindings on one event must not change its accepted successor.
    for (const first of [
      { txCbor, expectedTxId },
      { txCbor, expectedL2SourceValue },
    ]) {
      expect(replayBlockNative([first, child], parent, params)).toMatchObject(
        generic,
      );
    }
    expect(
      replayBlockNative(chain, parent, {
        ...params,
        enforceScriptBudget: false,
      }),
    ).toMatchObject(generic);

    const conflict = makeNativeTx({
      networkId: 0n,
      spendInputs: [input],
      outputs: [makeOutput(amount)],
    });
    const rejected = replayBlockNative(
      [...chain, bound(conflict)],
      parent,
      params,
    );
    expect(rejected).toMatchObject({
      blockOk: false,
      firstNormalFaultIndex: 2,
    });
    expect(rejected.stepDeltas).toHaveLength(2);

    // A PlutusV3 receive is forbidden. Its rejection can be known at
    // preparation time, but the earlier spend still decides the first fault.
    const mixed = (steps: bigint) =>
      makeNativeTx({
        networkId: 0n,
        spendInputs: [protectedParent[0][0]],
        outputs: [protectedParent[0][1]],
        scriptWitnesses: [script],
        scriptLanguages: ["PlutusV3"],
        redeemerTxWitsPreimageCbor: makeRedeemersCbor([
          {
            tag: MidgardRedeemerTag.Spend,
            index: 0n,
            exUnits: [4_000_000n, steps],
          },
          { tag: MidgardRedeemerTag.Receiving, index: 0n },
        ]),
      });
    const short = makeForcedFromNormal(mixed(10n));
    const ordered = replayBlockNative(
      [
        {
          sourceKind: "forced",
          expectedTxId: short.txId,
          txCbor: short.txCbor,
        },
        bound(mixed(1_000_000_000n)),
      ],
      protectedParent,
      params,
    );
    expect(ordered.firstNormalFaultIndex).toBe(1);
    expect(ordered.stepDeltas).toEqual([]);
    expect(ordered.verdicts.map((v) => !v.ok && v.rejection.subject)).toEqual([
      { arm: "PlutusExecutionFailed", purposeKind: 0n, purposeIndex: 0n },
      {
        arm: "ReceivePurposePlutusV3Forbidden",
        purposeKind: 3n,
        purposeIndex: 0n,
      },
    ]);
  });

  it("matches sequential replayValidationVerdictEvent on mixed blocks and fail-fast Plutus faults", async () => {
    const v3 = ctxV3Script();
    const v3H = hashScriptWitness(v3);
    const [u0, u1, u2, u3] = [0x41, 0x42, 0x43, 0x44].map((b) =>
      outRefFromByte(b),
    );
    const preUtxos: [Buffer, Buffer][] = [
      [u0!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [u1!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [u2!, makeProtectedScriptOutput(v3H, FUNDED_OUTPUT_LOVELACE)],
      [u3!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
    ];

    const f0 = makeForcedFromNormal(
      makeNativeTx({
        spendInputs: [u0!],
        outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 25n)],
        fee: 25n,
      }),
    );
    const f1 = makeForcedFromNormal(
      makeNativeTx({
        spendInputs: [u1!],
        outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE / 2n)],
        fee: 0n,
      }),
    );
    const n2 = makeNativeTx({
      spendInputs: [u1!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 10n)],
      fee: 10n,
    });
    const n3 = makeNativeTx({
      spendInputs: [outRefFromTxId(n2.txId, 0n)],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 20n)],
      fee: 10n,
    });
    const n4 = makeNativeTx({
      spendInputs: [u2!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 30n)],
      fee: 30n,
      scriptWitnesses: [v3],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        {
          tag: MidgardRedeemerTag.Spend,
          index: 0n,
          exUnits: [5_000_000n, 500_000_000n],
        },
      ]),
    });

    const events: NativeBlockEventInput[] = [
      { sourceKind: "forced", expectedTxId: f0.txId, txCbor: f0.txCbor },
      { sourceKind: "forced", expectedTxId: f1.txId, txCbor: f1.txCbor },
      { sourceKind: "normal", expectedTxId: n2.txId, txCbor: n2.txCbor },
      { sourceKind: "normal", expectedTxId: n3.txId, txCbor: n3.txCbor },
      { sourceKind: "normal", expectedTxId: n4.txId, txCbor: n4.txCbor },
    ];

    const tsOverlay = new Map<string, Buffer>(
      preUtxos.map(([k, v]) => [k.toString("hex"), v]),
    );
    const tsVerdicts: { readonly ok: boolean; readonly code?: string }[] = [];
    for (const ev of events) {
      const r = await Effect.runPromise(
        replayValidationVerdictEvent({
          canonicalTransactionCbor: Buffer.from(ev.txCbor),
          ledgerWitnessEntries: [],
          resolvedLedgerOutputs: tsOverlay,
          blockTimeMs: 1_700_000_000_000,
          expectedNetworkId: 0n,
          minFeeA: 0n,
          minFeeB: 0n,
          blockSlot: DIFF_NOW_SLOT,
          l1SlotConfig: DIFF_L1_SLOT_CONFIG,
          sourceKind: ev.sourceKind ?? "normal",
        }),
      );
      if (r.verdict === "accepted") {
        tsVerdicts.push({ ok: true });
        for (const del of r.statePatch.deletedOutRefs) tsOverlay.delete(del);
        for (const [k, v] of r.statePatch.upsertedOutRefs) tsOverlay.set(k, v);
      } else {
        tsVerdicts.push({ ok: false, code: r.rejection?.code });
      }
    }

    const replayParams = {
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
      nowCardanoSlotNo: DIFF_NOW_SLOT,
      l1SlotConfig: DIFF_L1_SLOT_CONFIG,
      includeNetDeltas: true,
      includeStepDeltas: true,
      failFastOnNormalReject: true,
    };
    const natSync = replayBlockNative(events, preUtxos, replayParams);
    const natAsync = await replayBlockNativeAsync(
      events,
      preUtxos,
      replayParams,
    );
    expect(natAsync).toStrictEqual(natSync);
    const complete = await replayBlockNativeAsync(events, preUtxos, {
      ...replayParams,
      failFastOnNormalReject: false,
    });
    expect(complete).toStrictEqual(natSync);
    expect(natSync.blockOk).toBe(true);
    expect(natSync.firstNormalFaultIndex).toBeNull();
    expect(natSync.totalFees).toBe(75n);
    expect(natSync.stepDeltas).toHaveLength(4);
    expect(
      natSync.verdicts.map((v) =>
        v.ok ? { ok: true } : { ok: false, code: v.rejection.code },
      ),
    ).toEqual(tsVerdicts);

    const natOverlay = new Map<string, Buffer>(
      preUtxos.map(([k, v]) => [k.toString("hex"), v]),
    );
    for (const del of natSync.netDeletedOutRefs) {
      natOverlay.delete(del.toString("hex"));
    }
    for (const [k, v] of natSync.netUpsertedUtxos) {
      natOverlay.set(Buffer.from(k).toString("hex"), Buffer.from(v));
    }
    const sortEntries = (m: Map<string, Buffer>) =>
      [...m.entries()]
        .map(([k, v]) => [k, v.toString("hex")] as const)
        .sort((a, b) => (a[0] < b[0] ? -1 : a[0] > b[0] ? 1 : 0));
    expect(sortEntries(natOverlay)).toEqual(sortEntries(tsOverlay));

    // Fail-fast Plutus fault at index 5 before a valid tx at index 6
    const failS = failingV3Script();
    const uFail = outRefFromByte(0x45);
    const txFail = makeNativeTx({
      spendInputs: [uFail],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      scriptWitnesses: [failS],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        {
          tag: MidgardRedeemerTag.Spend,
          index: 0n,
          exUnits: [5_000_000n, 500_000_000n],
        },
      ]),
    });
    const txAfter = makeNativeTx({
      spendInputs: [u3!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
    });
    const faultRes = replayBlockNative(
      [...events, { txCbor: txFail.txCbor }, { txCbor: txAfter.txCbor }],
      [
        ...preUtxos,
        [
          uFail,
          makeProtectedScriptOutput(
            hashScriptWitness(failS),
            FUNDED_OUTPUT_LOVELACE,
          ),
        ],
      ],
      replayParams,
    );
    expect(faultRes.blockOk).toBe(false);
    expect(faultRes.firstNormalFaultIndex).toBe(5);
    const fv = faultRes.verdicts[5]!;
    expect(fv.ok).toBe(false);
    if (!fv.ok) {
      expect(fv.rejection.code).toBe("E_PLUTUS_SCRIPT_INVALID");
      expect(fv.rejection.consensusPhase).toBe("cek");
      expect(fv.rejection.subject).toEqual({
        arm: "PlutusExecutionFailed",
        purposeKind: 0n,
        purposeIndex: 0n,
      });
    }
  });

  it("enforces Phase 2 CompactBinding source precedence and non-fail-fast overlay isolation", () => {
    const failS = failingV3Script();
    const [uFail, uGood, uSrc] = [0x61, 0x62, 0x63].map((b) =>
      outRefFromByte(b),
    );
    const preUtxos: [Buffer, Buffer][] = [
      [
        uFail!,
        makeProtectedScriptOutput(
          hashScriptWitness(failS),
          FUNDED_OUTPUT_LOVELACE,
        ),
      ],
      [uGood!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [uSrc!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
    ];

    // Phase 2 CompactBinding (expectedL2SourceValue) must precede Phases 3-7
    // (minFee / networkId / signatures).
    const txWithLaterFaults = makeNativeTx({
      spendInputs: [uSrc!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      fee: 0n,
      networkId: 1n,
    });
    const srcPrecedence = replayBlockNative(
      [
        {
          sourceKind: "normal",
          expectedTxId: txWithLaterFaults.txId,
          expectedL2SourceValue: Buffer.from([0xde, 0xad]),
          txCbor: txWithLaterFaults.txCbor,
        },
      ],
      preUtxos,
      {
        expectedNetworkId: 0n,
        minFeeA: 44n,
        minFeeB: 155_381n,
        nowCardanoSlotNo: DIFF_NOW_SLOT,
        l1SlotConfig: DIFF_L1_SLOT_CONFIG,
        includeNetDeltas: false,
        includeStepDeltas: false,
        failFastOnNormalReject: true,
      },
    );
    expect(srcPrecedence.blockOk).toBe(false);
    expect(srcPrecedence.verdicts).toHaveLength(1);
    const sv = srcPrecedence.verdicts[0]!;
    expect(sv.ok).toBe(false);
    if (!sv.ok) {
      expect(sv.rejection.code).toBe("E_TX_HASH_MISMATCH");
      expect(sv.rejection.consensusPhase).toBe("compactBinding");
      expect(sv.rejection.detail).toBe(
        "foreign transaction preimage source mismatch",
      );
    }

    // With failFastOnNormalReject: false, a Plutus-rejected normal tx must NOT
    // pollute overlay or stepDeltas, and firstNormalFaultIndex must record the
    // FIRST failing normal index (not the last).
    const txFailPlutus = makeNativeTx({
      spendInputs: [uFail!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      scriptWitnesses: [failS],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        {
          tag: MidgardRedeemerTag.Spend,
          index: 0n,
          exUnits: [5_000_000n, 500_000_000n],
        },
      ]),
    });
    const txSpendsRejectedOutput = makeNativeTx({
      spendInputs: [outRefFromTxId(txFailPlutus.txId, 0n)],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
    });
    const txIndependentValid = makeNativeTx({
      spendInputs: [uGood!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 10n)],
      fee: 10n,
    });
    const txSecondSyncFault = makeNativeTx({
      spendInputs: [outRefFromByte(0xfe)],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
    });

    const nonFailFast = replayBlockNative(
      [
        { txCbor: txFailPlutus.txCbor },
        { txCbor: txSpendsRejectedOutput.txCbor },
        { txCbor: txIndependentValid.txCbor },
        { txCbor: txSecondSyncFault.txCbor },
      ],
      preUtxos,
      {
        expectedNetworkId: 0n,
        minFeeA: 0n,
        minFeeB: 0n,
        nowCardanoSlotNo: DIFF_NOW_SLOT,
        l1SlotConfig: DIFF_L1_SLOT_CONFIG,
        includeNetDeltas: false,
        includeStepDeltas: true,
        failFastOnNormalReject: false,
      },
    );
    expect(nonFailFast.blockOk).toBe(false);
    expect(nonFailFast.firstNormalFaultIndex).toBe(0);
    expect(nonFailFast.verdicts).toHaveLength(4);
    expect(nonFailFast.verdicts[0]!.ok).toBe(false);
    expect(nonFailFast.verdicts[1]!.ok).toBe(false);
    if (!nonFailFast.verdicts[1]!.ok) {
      expect(nonFailFast.verdicts[1]!.rejection.code).toBe("E_INPUT_NOT_FOUND");
    }
    expect(nonFailFast.verdicts[2]!.ok).toBe(true);
    expect(nonFailFast.verdicts[3]!.ok).toBe(false);
    expect(nonFailFast.stepDeltas.map((d) => d.eventIndex)).toEqual([2]);
  });
});
