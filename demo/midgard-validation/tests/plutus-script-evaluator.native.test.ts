import { encodeCbor } from "@al-ft/midgard-core";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import * as UPLC from "@lucid-evolution/uplc";
import { Effect } from "effect";
import { afterEach, describe, expect, it } from "vitest";

import { encodeMidgardCekCardanoFlatProgram } from "../src/cek-program.cardano-flat.js";
import { evaluateMidgardCekVerdictAsync } from "../src/phase-b/cek-evaluation.js";
import { encodeMidgardCekPlutusData } from "../src/plutus-data-iterative.encode.js";
import { MidgardUplcCapabilityError } from "../src/plutus-script-evaluator.capability-error.js";
import {
  evaluateStoredMidgardPlutusScript,
  evaluateStoredMidgardPlutusScriptAsync,
  evaluateStoredMidgardPlutusTxBatchAsync,
} from "../src/plutus-script-evaluator.js";
import {
  PINNED_UPLC_SEMANTICS_DIGEST,
  resolveNativeUplcAsyncEvaluator,
  tryLoadNativeUplcEvaluator,
} from "../src/plutus-script-evaluator.native.js";
import {
  buildMidgardScriptContext,
  buildPlutusV3ScriptContext,
  encodeMidgardScriptContextCbor,
  encodePlutusV3ScriptContextCbor,
  encodePlutusV3ScriptInfoCbor,
  encodePlutusV3TxInfoCbor,
  type ScriptContextView,
} from "../src/script-context.js";
import { UPLCConst } from "../src/uplc-constant.js";
import {
  ErrorUPLC,
  Lambda,
  UPLCProgram,
  type UPLCTerm,
} from "../src/uplc-term.js";
import { outRefFromByte } from "./validation-fixtures.js";

const UNIT_CONTEXT = Buffer.from("d87980", "hex");

const script = (term: UPLCTerm): Buffer =>
  encodeCbor(
    Buffer.from(
      encodeMidgardCekCardanoFlatProgram(new UPLCProgram([1, 1, 0], term)),
    ),
  );

const previousMode = process.env.MIDGARD_UPLC_EVALUATOR;
const previousPath = process.env.MIDGARD_UPLC_NATIVE_PATH;

afterEach(() => {
  if (previousMode === undefined) {
    delete process.env.MIDGARD_UPLC_EVALUATOR;
  } else {
    process.env.MIDGARD_UPLC_EVALUATOR = previousMode;
  }
  if (previousPath === undefined) {
    delete process.env.MIDGARD_UPLC_NATIVE_PATH;
  } else {
    process.env.MIDGARD_UPLC_NATIVE_PATH = previousPath;
  }
});

describe("native Rust N-API UPLC evaluator parity and fail-closed boundaries", () => {
  it("matches @lucid-evolution/uplc WASM verdicts and exact budgets when native addon is built", () => {
    const native = tryLoadNativeUplcEvaluator();
    if (native === undefined) {
      // CI lanes without Rust fall back cleanly to WASM.
      return;
    }

    const wasmInfo = JSON.parse(UPLC.uplc_build_info()) as {
      readonly semanticsDigest: string;
      readonly selfTest: string;
    };
    expect(wasmInfo.selfTest).toBe("pass");
    expect(wasmInfo.semanticsDigest).toBe(PINNED_UPLC_SEMANTICS_DIGEST);

    const cases: readonly {
      readonly name: string;
      readonly scriptBytes: Buffer;
      readonly contextCbor: Buffer;
      readonly executionBudget?: {
        readonly cpu: bigint;
        readonly memory: bigint;
      };
    }[] = [
      {
        name: "returns unit",
        scriptBytes: script(new Lambda(UPLCConst.unit)),
        contextCbor: UNIT_CONTEXT,
      },
      {
        name: "errors explicitly",
        scriptBytes: script(new Lambda(new ErrorUPLC())),
        contextCbor: UNIT_CONTEXT,
      },
      {
        name: "returns non-unit",
        scriptBytes: script(new Lambda(UPLCConst.int(42))),
        contextCbor: UNIT_CONTEXT,
      },
      {
        name: "exceeds budget",
        scriptBytes: script(new Lambda(UPLCConst.unit)),
        contextCbor: UNIT_CONTEXT,
        executionBudget: { cpu: 1n, memory: 1n },
      },
      {
        name: "deep nested data argument",
        scriptBytes: script(new Lambda(UPLCConst.unit)),
        contextCbor: Buffer.from("81".repeat(5_000) + "00", "hex"),
      },
    ];

    for (const testCase of cases) {
      const run = {
        scriptBytes: testCase.scriptBytes,
        scriptLanguage: "PlutusV3" as const,
        contextCbor: testCase.contextCbor,
        ...(testCase.executionBudget === undefined
          ? {}
          : { executionBudget: testCase.executionBudget }),
        executionIndex: 0n,
        maxSteps: 1,
      };
      process.env.MIDGARD_UPLC_EVALUATOR = "wasm";
      const wasmVerdict = evaluateStoredMidgardPlutusScript(run);
      process.env.MIDGARD_UPLC_EVALUATOR = "native";
      const nativeVerdict = evaluateStoredMidgardPlutusScript(run);
      expect(nativeVerdict, testCase.name).toStrictEqual(wasmVerdict);
    }
  });

  it("matches sync verdicts bit-for-bit on the off-thread native async pool", async () => {
    const asyncEval = resolveNativeUplcAsyncEvaluator();
    if (asyncEval === undefined) return;

    const runs = [
      {
        scriptBytes: script(new Lambda(UPLCConst.unit)),
        scriptLanguage: "PlutusV3" as const,
        contextCbor: UNIT_CONTEXT,
        executionIndex: 0n,
        maxSteps: 1,
      },
      {
        scriptBytes: script(new Lambda(new ErrorUPLC())),
        scriptLanguage: "PlutusV3" as const,
        contextCbor: UNIT_CONTEXT,
        executionIndex: 1n,
        maxSteps: 1,
      },
      {
        scriptBytes: script(new Lambda(UPLCConst.int(42))),
        scriptLanguage: "PlutusV3" as const,
        contextCbor: UNIT_CONTEXT,
        executionIndex: 2n,
        maxSteps: 1,
      },
      {
        scriptBytes: script(new Lambda(UPLCConst.unit)),
        scriptLanguage: "PlutusV3" as const,
        contextCbor: UNIT_CONTEXT,
        executionBudget: { cpu: 1n, memory: 1n },
        executionIndex: 3n,
        maxSteps: 1,
      },
      {
        scriptBytes: script(new Lambda(UPLCConst.unit)),
        scriptLanguage: "PlutusV3" as const,
        contextCbor: Buffer.from("81".repeat(5_000) + "00", "hex"),
        executionIndex: 4n,
        maxSteps: 1,
      },
    ];

    const expected = runs.map((run) => evaluateStoredMidgardPlutusScript(run));
    const actual = await Promise.all(
      runs.map((run) => evaluateStoredMidgardPlutusScriptAsync(run)),
    );
    expect(actual).toStrictEqual(expected);
  });

  it("fails closed when MIDGARD_UPLC_NATIVE_PATH points to a missing binary or mode is invalid", async () => {
    const unitRun = {
      scriptBytes: script(new Lambda(UPLCConst.unit)),
      scriptLanguage: "PlutusV3" as const,
      contextCbor: UNIT_CONTEXT,
      executionIndex: 0n,
      maxSteps: 1,
    };

    process.env.MIDGARD_UPLC_EVALUATOR = "wasm";
    const wasmAsync = await evaluateStoredMidgardPlutusScriptAsync(unitRun);
    expect(wasmAsync.kind).toBe("accepted");

    process.env.MIDGARD_UPLC_NATIVE_PATH = "/nonexistent/midgard-uplc.node";
    process.env.MIDGARD_UPLC_EVALUATOR = "auto";
    expect(() => evaluateStoredMidgardPlutusScript(unitRun)).toThrow(
      MidgardUplcCapabilityError,
    );
    await expect(
      evaluateStoredMidgardPlutusScriptAsync(unitRun),
    ).rejects.toThrow(MidgardUplcCapabilityError);
    const indeterminate = await Effect.runPromise(
      evaluateMidgardCekVerdictAsync(unitRun),
    );
    expect(indeterminate.kind).toBe("indeterminate");

    delete process.env.MIDGARD_UPLC_NATIVE_PATH;
    process.env.MIDGARD_UPLC_EVALUATOR = "bogus";
    expect(() => evaluateStoredMidgardPlutusScript(unitRun)).toThrow(
      MidgardUplcCapabilityError,
    );
    await expect(
      evaluateStoredMidgardPlutusScriptAsync(unitRun),
    ).rejects.toThrow(MidgardUplcCapabilityError);
  });

  it("memoized ScriptContext CBOR encoding is byte-for-byte identical to full reconstruction", () => {
    const address = Buffer.concat([
      Buffer.from([0x60]),
      Buffer.alloc(28, 0x22),
    ]);
    const outRefHexA = outRefFromByte(0x11).toString("hex");
    const outRefHexB = outRefFromByte(0x22).toString("hex");
    const datumCbor = Buffer.from("d8799f0102ff", "hex");
    const redeemerA = {
      tag: 0 as const,
      index: 0n,
      dataCbor: Buffer.from("d87980", "hex"),
      exUnits: { memory: 100_000n, steps: 50_000_000n },
    };
    const redeemerB = {
      tag: 0 as const,
      index: 1n,
      dataCbor: Buffer.from("01", "hex"),
      exUnits: { memory: 100_000n, steps: 50_000_000n },
    };
    const mintRedeemer = {
      tag: 1 as const,
      index: 0n,
      dataCbor: Buffer.from("40", "hex"),
      exUnits: { memory: 100_000n, steps: 50_000_000n },
    };
    const receiveRedeemer = {
      tag: 4 as const,
      index: 0n,
      dataCbor: Buffer.from("02", "hex"),
      exUnits: { memory: 100_000n, steps: 50_000_000n },
    };
    const refScript = {
      language: "PlutusV3" as const,
      scriptBytes: script(new Lambda(UPLCConst.unit)),
    };
    const policyId = "aa".repeat(28);
    const observerHash = "bb".repeat(28);
    const receiverHash = "ee".repeat(28);
    const view: ScriptContextView = {
      txId: Buffer.alloc(32, 0x33),
      inputs: [
        {
          outRefHex: outRefHexA,
          output: {
            address,
            value: { lovelace: 2_000_000n, assets: new Map() },
            datum: { kind: "inline", cbor: datumCbor },
            script_ref: refScript,
          },
        },
        {
          outRefHex: outRefHexB,
          output: {
            address,
            value: { lovelace: 3_000_000n, assets: new Map() },
          },
        },
      ],
      referenceInputs: [],
      outputs: [
        {
          address,
          value: { lovelace: 4_800_000n, assets: new Map() },
        },
      ],
      fee: 200_000n,
      validityIntervalStart: 100n,
      validityIntervalEnd: 200n,
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      observers: [observerHash],
      signatories: ["cc".repeat(28)],
      mint: new Map([[policyId, new Map([["746f6b656e", 1n]])]]),
      redeemers: [
        {
          purpose: {
            kind: "spend",
            outRefHex: outRefHexA,
            scriptHash: "dd".repeat(28),
          },
          redeemer: redeemerA,
        },
        {
          purpose: {
            kind: "spend",
            outRefHex: outRefHexB,
            scriptHash: "dd".repeat(28),
          },
          redeemer: redeemerB,
        },
        {
          purpose: { kind: "mint", policyId, scriptHash: policyId },
          redeemer: mintRedeemer,
        },
        {
          purpose: { kind: "receive", scriptHash: receiverHash },
          redeemer: receiveRedeemer,
        },
      ],
    };

    const purposes = [
      [
        {
          kind: "spend" as const,
          outRefHex: outRefHexA,
          scriptHash: "dd".repeat(28),
        },
        redeemerA,
      ],
      [
        {
          kind: "spend" as const,
          outRefHex: outRefHexB,
          scriptHash: "dd".repeat(28),
        },
        redeemerB,
      ],
      [{ kind: "mint" as const, policyId, scriptHash: policyId }, mintRedeemer],
      [{ kind: "observe" as const, scriptHash: observerHash }, redeemerA],
    ] as const;

    for (const [purpose, redeemer] of purposes) {
      expect(
        encodePlutusV3ScriptContextCbor(view, purpose, redeemer),
      ).toStrictEqual(
        encodeMidgardCekPlutusData(
          buildPlutusV3ScriptContext(view, purpose, redeemer),
        ),
      );
      expect(
        encodeMidgardScriptContextCbor(view, purpose, redeemer),
      ).toStrictEqual(
        encodeMidgardCekPlutusData(
          buildMidgardScriptContext(view, purpose, redeemer),
        ),
      );
    }
    const receivePurpose = {
      kind: "receive" as const,
      scriptHash: receiverHash,
    };
    expect(
      encodeMidgardScriptContextCbor(view, receivePurpose, receiveRedeemer),
    ).toStrictEqual(
      encodeMidgardCekPlutusData(
        buildMidgardScriptContext(view, receivePurpose, receiveRedeemer),
      ),
    );
  });

  it("matches per-script evaluation in native tx-level redeemer batching", async () => {
    const unitScript = script(new Lambda(UPLCConst.unit));
    const failScript = script(new Lambda(new ErrorUPLC()));
    const address = Buffer.concat([
      Buffer.from([0x60]),
      Buffer.alloc(28, 0x22),
    ]);
    const outRefHex = outRefFromByte(0x11).toString("hex");
    const policyId = "aa".repeat(28);
    const redeemerA = {
      tag: 0 as const,
      index: 0n,
      dataCbor: Buffer.from("d87980", "hex"),
      exUnits: { memory: 100_000n, steps: 50_000_000n },
    };
    const redeemerB = {
      tag: 1 as const,
      index: 0n,
      dataCbor: Buffer.from("01", "hex"),
      exUnits: { memory: 100_000n, steps: 50_000_000n },
    };
    const view: ScriptContextView = {
      txId: Buffer.alloc(32, 0x44),
      inputs: [
        {
          outRefHex,
          output: {
            address,
            value: { lovelace: 2_000_000n, assets: new Map() },
          },
        },
      ],
      referenceInputs: [],
      outputs: [
        { address, value: { lovelace: 1_800_000n, assets: new Map() } },
      ],
      fee: 200_000n,
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      observers: [],
      signatories: [],
      mint: new Map([[policyId, new Map([["746f6b656e", 1n]])]]),
      redeemers: [
        {
          purpose: { kind: "spend", outRefHex, scriptHash: "dd".repeat(28) },
          redeemer: redeemerA,
        },
        {
          purpose: { kind: "mint", policyId, scriptHash: policyId },
          redeemer: redeemerB,
        },
      ],
    };

    const cases = [
      {
        scriptBytes: unitScript,
        purpose: view.redeemers[0]!.purpose,
        redeemer: redeemerA,
      },
      {
        scriptBytes: unitScript,
        purpose: view.redeemers[1]!.purpose,
        redeemer: redeemerB,
      },
      {
        scriptBytes: failScript,
        purpose: view.redeemers[1]!.purpose,
        redeemer: redeemerB,
      },
    ];
    const batch = await evaluateStoredMidgardPlutusTxBatchAsync({
      txInfoCbor: encodePlutusV3TxInfoCbor(view),
      tasks: cases.map((entry) => ({
        scriptLanguage: "PlutusV3" as const,
        scriptBytes: entry.scriptBytes,
        redeemerCbor: entry.redeemer.dataCbor,
        scriptInfoCbor: encodePlutusV3ScriptInfoCbor(view, entry.purpose),
      })),
    });
    // Without the native addon there is no batch to compare.
    if (batch === undefined) return;
    for (let i = 0; i < cases.length; i += 1) {
      const single = await evaluateStoredMidgardPlutusScriptAsync({
        scriptLanguage: "PlutusV3",
        scriptBytes: cases[i]!.scriptBytes,
        contextCbor: encodePlutusV3ScriptContextCbor(
          view,
          cases[i]!.purpose,
          cases[i]!.redeemer,
        ),
        executionIndex: BigInt(i),
        maxSteps: 1,
      });
      expect(batch[i]).toStrictEqual(single);
    }
  });
});
