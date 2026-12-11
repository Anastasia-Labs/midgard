/**
 * Differential parity tests comparing the native Rust V1 block replay engine
 * (`replayBlockNative` / `replayBlockNativeAsync`) against sequential
 * TypeScript `replayValidationVerdictEvent` execution.
 */
import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeCbor,
} from "@al-ft/midgard-core/codec";
import {
  decodeMidgardForcedTxFullFromCanonicalCbor,
  encodeMidgardForcedTxCanonical,
} from "@al-ft/midgard-core/codec/forced";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { Effect } from "effect";
import { beforeAll, describe, expect, it } from "vitest";

import { encodeMidgardCekCardanoFlatProgram } from "../src/cek-program.cardano-flat.js";
import {
  type NativeBlockEventInput,
  replayBlockNative,
  replayBlockNativeAsync,
  replayValidationVerdictEvent,
} from "../src/index.js";
import { MidgardRedeemerTag } from "../src/midgard-redeemers.js";
import { UPLCConst } from "../src/uplc-constant.js";
import {
  Application,
  Builtin,
  ErrorUPLC,
  Lambda,
  UPLCProgram,
  UPLCVar,
} from "../src/uplc-term.js";
import {
  FUNDED_OUTPUT_LOVELACE,
  hashScriptWitness,
  makeNativeTx,
  makeOutput,
  makeProtectedScriptOutput,
  makeRedeemersCbor,
  outRefFromByte,
  outRefFromTxId,
  plutusV3ScriptWitness,
} from "./validation-fixtures.js";

beforeAll(() => ledgerEd25519SignatureReady());

const L1_SLOT_CONFIG = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;
const NOW_SLOT = 100n;

const flatCbor = (program: UPLCProgram): Buffer =>
  encodeCbor(Buffer.from(encodeMidgardCekCardanoFlatProgram(program)));

const ctxV3Script = () =>
  plutusV3ScriptWitness(
    flatCbor(
      new UPLCProgram(
        [1, 1, 0],
        new Lambda(
          new Application(
            new Lambda(UPLCConst.unit),
            new Application(
              new Builtin(20), // blake2b_256
              new Application(new Builtin(51), new UPLCVar(0)), // serialiseData
            ),
          ),
        ),
      ),
    ),
  );

const failingV3Script = () =>
  plutusV3ScriptWitness(
    flatCbor(new UPLCProgram([1, 1, 0], new Lambda(new ErrorUPLC()))),
  );

describe("native Rust V1 block replay differential parity", () => {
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

    const toForced = (f: ReturnType<typeof makeNativeTx>) => {
      const full = decodeMidgardNativeTxFullFromCanonicalCbor(f.txCbor);
      const cbor = encodeMidgardForcedTxCanonical({
        version: full.version,
        body: full.body,
        witnessSet: full.witnessSet,
      });
      return {
        txId: computeMidgardNativeTxId(
          decodeMidgardForcedTxFullFromCanonicalCbor(cbor),
        ),
        txCbor: cbor,
      };
    };

    const f0 = toForced(
      makeNativeTx({
        spendInputs: [u0!],
        outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 25n)],
        fee: 25n,
      }),
    );
    const f1 = toForced(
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
          blockSlot: NOW_SLOT,
          l1SlotConfig: L1_SLOT_CONFIG,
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
      nowCardanoSlotNo: NOW_SLOT,
      l1SlotConfig: L1_SLOT_CONFIG,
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
});
