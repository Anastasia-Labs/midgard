/**
 * Differential parity tests comparing the native Rust V1 stateful batch
 * validator (`validateBatchStateful` / `validateBatchStatefulAsync`) against
 * the TypeScript `ValidationMachineV1` reference (`runPhaseBValidationWithPatch`),
 * including ScriptContext bit-parity on PlutusV3 and MidgardV1 scripts.
 */
import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  encodeMidgardTxOutput,
  hashMidgardVersionedScript,
} from "@al-ft/midgard-core/codec";
import { decodeCanonicalTransactionLeaf } from "@al-ft/midgard-sdk/core";
import { beforeAll, describe, expect, it } from "vitest";

import { MidgardRedeemerTag } from "../src/midgard-redeemers.js";
import { prepareCommittedNormalImportAsync } from "../src/native-validator.js";
import {
  ctxMidgardV1Script,
  ctxV3Script,
  DIFF_L1_SLOT_CONFIG,
  DIFF_NOW_SLOT,
  failingV3Script,
  makeForcedWithBadSecondOutput,
  nonUnitV3Script,
  runDiffStateful,
} from "./native-validator.differential.support.js";
import {
  FUNDED_OUTPUT_LOVELACE,
  hashScriptWitness,
  makeMintPreimageCbor,
  makeNativeTx,
  makeOutput,
  makeProtectedScriptOutput,
  makeRedeemersCbor,
  nativeScriptWitness,
  outRefFromByte,
  outRefFromTxId,
  TEST_ADDRESS_BYTES,
  TEST_SIGNER_HASH,
} from "./validation-fixtures.js";

beforeAll(() => ledgerEd25519SignatureReady());

describe("native Rust V1 Phase-B stateful batch differential parity", () => {
  it("matches TS on chains, double-spends, ref sharing, missing inputs, and descendant cascades", async () => {
    const [u0, u1, u2, u3, u4] = [0x01, 0x02, 0x03, 0x04, 0x05].map((b) =>
      outRefFromByte(b),
    );
    const utxos: [Buffer, Buffer][] = [u0!, u1!, u2!, u3!, u4!].map((k) => [
      k,
      makeOutput(FUNDED_OUTPUT_LOVELACE),
    ]);
    const txA = makeNativeTx({
      spendInputs: [u0!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 10n)],
      fee: 10n,
    });
    const txB = makeNativeTx({
      spendInputs: [outRefFromTxId(txA.txId, 0n)],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 20n)],
      fee: 10n,
    });
    const txD1 = makeNativeTx({
      spendInputs: [u1!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      fee: 0n,
    });
    const txD2 = makeNativeTx({
      spendInputs: [u1!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 1n)],
      fee: 1n,
    });
    const txD2Child = makeNativeTx({
      spendInputs: [outRefFromTxId(txD2.txId, 0n)],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 2n)],
      fee: 1n,
    });
    const txRef1 = makeNativeTx({
      spendInputs: [u3!],
      referenceInputs: [u2!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
    });
    const txRef2 = makeNativeTx({
      spendInputs: [u4!],
      referenceInputs: [u2!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
    });
    const txMissing = makeNativeTx({
      spendInputs: [outRefFromByte(0xfe)],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
    });

    const { natSync } = await runDiffStateful({
      label: "chains-conflicts-cascades",
      txs: [txB, txA, txD1, txD2, txD2Child, txRef1, txRef2, txMissing],
      utxos,
    });
    expect(natSync.accepted).toHaveLength(5);
    expect(natSync.rejected).toHaveLength(3);
  });

  it("matches TS bit-for-bit on PlutusV3 (inline + ref + mint + observe), MidgardV1 (spend + receive), native scripts, and ScriptContext", async () => {
    const v3 = ctxV3Script();
    const v3H = hashScriptWitness(v3);
    const v3HBytes = Buffer.from(v3H, "hex");
    const mg = ctxMidgardV1Script();
    const mgH = hashMidgardVersionedScript(mg);
    const nat = nativeScriptWitness({
      type: "sig",
      keyHash: Buffer.from(TEST_SIGNER_HASH, "hex"),
    });
    const natH = hashScriptWitness(nat);
    const failS = failingV3Script();
    const nonUnitS = nonUnitV3Script();
    const bigBudget: readonly [bigint, bigint] = [5_000_000n, 500_000_000n];

    const [o1, o2, oRef, oMg, oNat, oP1, oP2, oFail, oNonUnit, oOob] = [
      0x21, 0x22, 0x23, 0x24, 0x25, 0x26, 0x27, 0x28, 0x29, 0x2a,
    ].map((b) => outRefFromByte(b));
    const utxos: [Buffer, Buffer][] = [
      [o1!, makeProtectedScriptOutput(v3H, FUNDED_OUTPUT_LOVELACE)],
      [o2!, makeProtectedScriptOutput(v3H, FUNDED_OUTPUT_LOVELACE)],
      [
        oRef!,
        encodeMidgardTxOutput({
          address: TEST_ADDRESS_BYTES,
          value: { lovelace: FUNDED_OUTPUT_LOVELACE, assets: new Map() },
          script_ref: v3,
        }),
      ],
      [oMg!, makeProtectedScriptOutput(mgH, FUNDED_OUTPUT_LOVELACE)],
      [oNat!, makeProtectedScriptOutput(natH, FUNDED_OUTPUT_LOVELACE)],
      [oP1!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [oP2!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [
        oFail!,
        makeProtectedScriptOutput(
          hashScriptWitness(failS),
          FUNDED_OUTPUT_LOVELACE,
        ),
      ],
      [
        oNonUnit!,
        makeProtectedScriptOutput(
          hashScriptWitness(nonUnitS),
          FUNDED_OUTPUT_LOVELACE,
        ),
      ],
      [oOob!, makeProtectedScriptOutput(v3H, FUNDED_OUTPUT_LOVELACE)],
    ];

    const txV3Full = makeNativeTx({
      spendInputs: [o1!],
      outputs: [
        encodeMidgardTxOutput({
          address: TEST_ADDRESS_BYTES,
          value: {
            lovelace: FUNDED_OUTPUT_LOVELACE - 50n,
            assets: new Map([
              [v3H, new Map([[Buffer.from("nft").toString("hex"), 1n]])],
            ]),
          },
        }),
      ],
      fee: 50n,
      networkId: 0n,
      validityIntervalStart: 10n,
      validityIntervalEnd: 200n,
      requiredObserverItems: [v3HBytes],
      mintPreimageCbor: makeMintPreimageCbor(
        new Map([[v3HBytes, new Map([[Buffer.from("nft"), 1n]])]]),
      ),
      scriptWitnesses: [v3],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: bigBudget },
        { tag: MidgardRedeemerTag.Mint, index: 0n, exUnits: bigBudget },
        { tag: MidgardRedeemerTag.Reward, index: 0n, exUnits: bigBudget },
      ]),
    });
    const txV3Ref = makeNativeTx({
      spendInputs: [o2!],
      referenceInputs: [oRef!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      omitVkeyWitness: true,
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: bigBudget },
      ]),
    });
    const txMg = makeNativeTx({
      spendInputs: [oMg!],
      outputs: [makeProtectedScriptOutput(mgH, FUNDED_OUTPUT_LOVELACE)],
      scriptWitnesses: [mg],
      scriptLanguages: ["MidgardV1"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: bigBudget },
        { tag: MidgardRedeemerTag.Receiving, index: 0n, exUnits: bigBudget },
      ]),
    });
    const txNat = makeNativeTx({
      spendInputs: [oNat!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      scriptWitnesses: [nat],
    });
    const txV3Rec = makeNativeTx({
      spendInputs: [oP1!],
      outputs: [makeProtectedScriptOutput(v3H, FUNDED_OUTPUT_LOVELACE)],
      scriptWitnesses: [v3],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Receiving, index: 0n, exUnits: bigBudget },
      ]),
    });
    const txFail = makeNativeTx({
      spendInputs: [oFail!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      scriptWitnesses: [failS],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: bigBudget },
      ]),
    });
    const txNonUnit = makeNativeTx({
      spendInputs: [oNonUnit!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      scriptWitnesses: [nonUnitS],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: bigBudget },
      ]),
    });
    const txOob = makeNativeTx({
      spendInputs: [oOob!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      scriptWitnesses: [v3],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: [10n, 10n] },
      ]),
    });
    const txBadVal = makeNativeTx({
      spendInputs: [oP2!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE - 1n)],
      fee: 0n,
    });

    const { natSync } = await runDiffStateful({
      label: "plutus-v3-midgard-v1-native",
      txs: [
        txV3Full,
        txV3Ref,
        txMg,
        txNat,
        txV3Rec,
        txFail,
        txNonUnit,
        txOob,
        txBadVal,
      ],
      utxos,
    });
    expect(natSync.accepted).toHaveLength(4);
    expect(natSync.rejected).toHaveLength(5);
    expect(natSync.totalCpu).toBeGreaterThan(0n);
    expect(natSync.totalMem).toBeGreaterThan(0n);

    // A committed spend defers both programs, even the one that fails.
    // A later forbidden receive is still a rejection and ends this prefix.
    const twoPrograms = makeNativeTx({
      spendInputs: [o1!, oFail!],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE * 2n)],
      scriptWitnesses: [v3, failS],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: bigBudget },
        { tag: MidgardRedeemerTag.Spend, index: 1n, exUnits: bigBudget },
      ]),
    });
    const prepared = await prepareCommittedNormalImportAsync(
      [twoPrograms, txV3Rec, txMg].map(({ txCbor, txId }) => ({
        sourceKind: "normal",
        expectedTxId: txId,
        expectedL2SourceValue: decodeCanonicalTransactionLeaf(txCbor).value,
        txCbor,
      })),
      utxos,
      {
        expectedNetworkId: 0n,
        minFeeA: 0n,
        minFeeB: 0n,
        nowCardanoSlotNo: DIFF_NOW_SLOT,
        l1SlotConfig: DIFF_L1_SLOT_CONFIG,
      },
    );
    expect(prepared.verdicts).toMatchObject([
      { ok: true },
      {
        ok: false,
        rejection: { subject: { arm: "ReceivePurposePlutusV3Forbidden" } },
      },
    ]);
    expect(prepared.stepDeltas).toHaveLength(1);
    expect([...prepared.pendingChecks]).toEqual([
      [
        0,
        {
          runs: 2,
          cpu: 2n * bigBudget[1],
          scriptBytes: v3.scriptBytes.length + failS.scriptBytes.length,
          scriptHashes: [v3, failS].map(({ scriptBytes }) =>
            createHash("sha256").update(scriptBytes).digest(),
          ),
        },
      ],
    ]);
  });

  it("matches the native CEK context digests for the same PlutusV3 and MidgardV1 transactions", async () => {
    // Three sections hold transaction ID and CBOR, out-ref and output CBOR,
    // then SHA-256 of each script context in transaction and purpose order.
    const [transactions, inputs, expected] = readFileSync(
      new URL(
        "../native/uplc-evaluator/src/context-cases.txt",
        import.meta.url,
      ),
      "utf8",
    )
      .trim()
      .split("\n\n");
    const pairs = (section: string) =>
      section.split("\n").map((line): [Buffer, Buffer] => {
        const [key, value] = line.split(" ");
        return [Buffer.from(key!, "hex"), Buffer.from(value!, "hex")];
      });
    const txs = pairs(transactions!).map(([txId, txCbor]) => ({
      txId,
      txCbor,
    }));
    const { tsEvals } = await runDiffStateful({
      label: "context-digests",
      txs,
      utxos: pairs(inputs!),
    });
    const digests = txs.flatMap(({ txId }) =>
      tsEvals
        .get(txId.toString("hex"))!
        .map(({ contextCbor }) =>
          createHash("sha256").update(contextCbor).digest("hex"),
        ),
    );
    expect(digests).toEqual(expected!.split("\n"));
  });

  it("matches TS on Phase-B rejections: slot, non-canonical UTxO, signer, unused wit/redeemer, SIH, min-ADA, forced held output", async () => {
    const [uSlot, uBad, uNoSig, uMinAda, uWit, uRed, uSih, uForced] = [
      0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38,
    ].map((b) => outRefFromByte(b));
    const v3 = ctxV3Script();
    const utxos: [Buffer, Buffer][] = [
      [uSlot!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [uBad!, Buffer.from([0xa0])],
      [uNoSig!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [uMinAda!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [uWit!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [uRed!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [
        uSih!,
        makeProtectedScriptOutput(
          hashScriptWitness(v3),
          FUNDED_OUTPUT_LOVELACE,
        ),
      ],
      [uForced!, makeOutput(FUNDED_OUTPUT_LOVELACE)],
    ];

    const forcedBadOut = makeForcedWithBadSecondOutput(
      makeNativeTx({
        spendInputs: [uForced!],
        outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
      }),
      FUNDED_OUTPUT_LOVELACE,
    );

    const { natSync } = await runDiffStateful({
      label: "phase-b-rejections",
      txs: [
        makeNativeTx({
          spendInputs: [uSlot!],
          outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
          validityIntervalStart: 101n,
        }),
        makeNativeTx({
          spendInputs: [uBad!],
          outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
        }),
        makeNativeTx({
          spendInputs: [uNoSig!],
          outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
          omitVkeyWitness: true,
        }),
        makeNativeTx({
          spendInputs: [uMinAda!],
          outputs: [makeOutput(100n)],
          fee: FUNDED_OUTPUT_LOVELACE - 100n,
        }),
        makeNativeTx({
          spendInputs: [uWit!],
          outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
          scriptWitnesses: [
            nativeScriptWitness({
              type: "sig",
              keyHash: Buffer.from(TEST_SIGNER_HASH, "hex"),
            }),
          ],
        }),
        makeNativeTx({
          spendInputs: [uRed!],
          outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
          scriptLanguages: ["PlutusV3"],
          redeemerTxWitsPreimageCbor: makeRedeemersCbor([
            {
              tag: MidgardRedeemerTag.Spend,
              index: 0n,
              exUnits: [1_000n, 1_000n],
            },
          ]),
        }),
        makeNativeTx({
          spendInputs: [uSih!],
          outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)],
          scriptWitnesses: [v3],
          scriptLanguages: ["MidgardV1"],
          redeemerTxWitsPreimageCbor: makeRedeemersCbor([
            {
              tag: MidgardRedeemerTag.Spend,
              index: 0n,
              exUnits: [5_000_000n, 500_000_000n],
            },
          ]),
        }),
        {
          txId: forcedBadOut.txId,
          txCbor: forcedBadOut.txCbor,
          sourceKind: "forced",
        },
      ],
      utxos,
    });
    expect(natSync.accepted).toHaveLength(0);
    expect(natSync.rejected).toHaveLength(8);
  });
});
