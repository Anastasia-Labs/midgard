/**
 * Differential parity tests comparing the native Rust V1 stateless validator
 * (`checkBatchStateless` / `checkBatchStatelessAsync` / `verifyEd25519Native`)
 * against the TypeScript reference (`validatePhaseASingle` and the Cardano
 * `verifyEd25519Signature` ledger builtin).
 */
import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeCbor,
  encodeMidgardVersionedScript,
} from "@al-ft/midgard-core/codec";
import {
  decodeMidgardForcedTxFullFromCanonicalCbor,
  encodeMidgardForcedTxCanonical,
} from "@al-ft/midgard-core/codec/forced";
import {
  MIDGARD_CONSENSUS_LIMITS,
  MIDGARD_CONSENSUS_PROFILE,
} from "@al-ft/midgard-core/consensus-profile";
import { beforeAll, describe, expect, it } from "vitest";

import {
  checkBatchStatelessAsync,
  extractBatchOutRefs,
  extractBatchOutRefsAsync,
  hasNativeBatchValidator,
  nativeValidationInfo,
  verifyEd25519Native,
} from "../src/index.js";
import { MidgardRedeemerTag } from "../src/midgard-redeemers.js";
import {
  honestVkeyWitness,
  ledgerEd25519Verdict,
  namedEd25519Vectors,
  ownKeyIdentityRVkeyWitness,
  seededEd25519Corpus,
  TEST_SIGNER_SEED,
} from "./ed25519-ledger-vectors.js";
import {
  assertPhaseAParity,
  type DifferentialPhaseACase,
  makeForcedFromNormal,
  makeForcedWithBadSecondOutput,
  unitV3Script,
} from "./native-validator.differential.support.js";
import {
  encodeByteList,
  encodeRecomputedNativeTx,
  makeMinAdaFundedExactSizeOutputItem,
  makeMintPreimageCbor,
  makeNativeTx,
  makeOutput,
  makeRedeemersCbor,
  nativeScriptWitness,
  outRefFromByte,
  plutusV3ScriptWitness,
  TEST_SIGNER_HASH,
} from "./validation-fixtures.js";

beforeAll(() => ledgerEd25519SignatureReady());

describe("native Rust V1 batch validator: runtime & Ed25519 parity", () => {
  it("loads the compiled native batch validator with full parallelism info", () => {
    expect(hasNativeBatchValidator()).toBe(true);
    const info = nativeValidationInfo();
    expect(info).toBeDefined();
    expect(info!.version).toBe("v1");
    expect(info!.threads).toBeGreaterThanOrEqual(1);
    expect(info!.features).toContain("stateless");
    expect(info!.features).toContain("stateful");
    expect(info!.features).toContain("block_replay");
    expect(info!.features).toContain("cek_unavailable_all_purposes");
  });

  it("matches Cardano verifyEd25519Signature bit-for-bit on all named and 500 seeded vectors", () => {
    const message = Buffer.from("42".repeat(32), "hex");
    const named = namedEd25519Vectors(message);
    expect(named.length).toBeGreaterThan(400);
    for (const vec of named) {
      expect(
        verifyEd25519Native(vec.vkey, vec.message, vec.signature),
        `named: ${vec.label}`,
      ).toBe(ledgerEd25519Verdict(vec));
    }
    let checked = 0;
    for (const vec of seededEd25519Corpus("ed25519-ledger-v1", 500)) {
      checked += 1;
      expect(
        verifyEd25519Native(vec.vkey, vec.message, vec.signature),
        `seeded: ${vec.label}`,
      ).toBe(ledgerEd25519Verdict(vec));
    }
    expect(checked).toBe(500);
  });
});

describe("native Rust V1 Phase-A stateless differential parity", () => {
  it("matches validatePhaseASingle across positive, negative, forced, and adversarial CBOR cases", async () => {
    const signerHashBytes = Buffer.from(TEST_SIGNER_HASH, "hex");
    const basic = makeNativeTx({
      spendInputs: [outRefFromByte(0x01)],
      outputs: [makeOutput(1_500_000n)],
      fee: 100n,
      validityIntervalStart: 10n,
      validityIntervalEnd: 20n,
      networkId: 0n,
    });
    const basicFull = decodeMidgardNativeTxFullFromCanonicalCbor(basic.txCbor);
    const multiAssetMint = makeNativeTx({
      spendInputs: [outRefFromByte(0x02), outRefFromByte(0x03)],
      referenceInputs: [outRefFromByte(0x04)],
      outputs: [makeOutput(2_000_000n), makeOutput(3_000_000n)],
      mintPreimageCbor: makeMintPreimageCbor(
        new Map([
          [Buffer.alloc(28, 0xaa), new Map([[Buffer.from("tok"), 5n]])],
        ]),
      ),
      requiredSignerItems: [signerHashBytes],
      fee: 250n,
    });
    const plutusV3 = makeNativeTx({
      spendInputs: [outRefFromByte(0x05)],
      outputs: [makeOutput(2_000_000n)],
      scriptWitnesses: [unitV3Script()],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        {
          tag: MidgardRedeemerTag.Spend,
          index: 0n,
          exUnits: [1_000_000n, 10_000_000n],
        },
      ]),
    });
    const nativePass = makeNativeTx({
      spendInputs: [outRefFromByte(0x06)],
      outputs: [makeOutput(2_000_000n)],
      scriptWitnesses: [
        nativeScriptWitness({ type: "sig", keyHash: signerHashBytes }),
      ],
    });
    const nativeFail = makeNativeTx({
      spendInputs: [outRefFromByte(0x07)],
      outputs: [makeOutput(2_000_000n)],
      scriptWitnesses: [
        nativeScriptWitness({ type: "sig", keyHash: Buffer.alloc(28, 0xee) }),
      ],
    });
    const forcedValid = makeForcedFromNormal(basic);
    const badSigBuf = Buffer.from(basic.txCbor);
    badSigBuf[badSigBuf.length - 1] = badSigBuf[badSigBuf.length - 1]! ^ 0xff;
    const smallOrderBase = makeNativeTx({
      spendInputs: [outRefFromByte(0x19)],
    });
    const smallOrderFull = decodeMidgardNativeTxFullFromCanonicalCbor(
      smallOrderBase.txCbor,
    );
    const smallOrderSig = encodeRecomputedNativeTx({
      ...smallOrderFull,
      witnessSet: {
        ...smallOrderFull.witnessSet,
        addrTxWitsPreimageCbor: encodeByteList([
          ownKeyIdentityRVkeyWitness(TEST_SIGNER_SEED)(smallOrderBase.txId),
        ]),
      },
    });
    const obsA = Buffer.alloc(28, 0x20);
    const obsB = Buffer.alloc(28, 0x10);
    const observersUntaggedBase = makeNativeTx({
      spendInputs: [outRefFromByte(0x1e)],
      requiredObserverItems: [obsB],
      scriptWitnesses: [unitV3Script()],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: [100n, 100n] },
      ]),
    });
    const observersUntaggedFull = decodeMidgardNativeTxFullFromCanonicalCbor(
      observersUntaggedBase.txCbor,
    );
    const observersUntaggedUnsigned = encodeRecomputedNativeTx({
      ...observersUntaggedFull,
      body: { ...observersUntaggedFull.body, networkId: 255n },
    });
    const observersUntagged = encodeRecomputedNativeTx({
      ...decodeMidgardNativeTxFullFromCanonicalCbor(
        observersUntaggedUnsigned.txCbor,
      ),
      witnessSet: {
        ...observersUntaggedFull.witnessSet,
        addrTxWitsPreimageCbor: encodeByteList([
          honestVkeyWitness(TEST_SIGNER_SEED)(observersUntaggedUnsigned.txId),
        ]),
      },
    });
    const overCapMem =
      BigInt(
        MIDGARD_CONSENSUS_PROFILE.limits
          .minSupportedTransactionExecutionMemoryUnits,
      ) + 1n;
    const overExNormal = makeNativeTx({
      spendInputs: [outRefFromByte(0x1f)],
      scriptWitnesses: [unitV3Script()],
      scriptLanguages: ["PlutusV3"],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        {
          tag: MidgardRedeemerTag.Spend,
          index: 0n,
          exUnits: [overCapMem, 100n],
        },
      ]),
    });
    const overExForced = makeForcedFromNormal(overExNormal);
    const forcedBadOut = makeForcedWithBadSecondOutput(basic, 1_500_000n);
    const oversizedOutputItem = makeMinAdaFundedExactSizeOutputItem(
      MIDGARD_CONSENSUS_LIMITS.maxLedgerOutputPreimageBytes + 1,
    );
    const oversizedNormal = makeNativeTx({
      spendInputs: [outRefFromByte(0x21)],
      outputs: [makeOutput(1_500_000n), oversizedOutputItem],
    });
    const oversizedForced = makeForcedFromNormal(oversizedNormal);
    const oversizedWithField0WidthFault = encodeRecomputedNativeTx({
      ...decodeMidgardNativeTxFullFromCanonicalCbor(oversizedNormal.txCbor),
      body: {
        ...decodeMidgardNativeTxFullFromCanonicalCbor(oversizedNormal.txCbor)
          .body,
        spendInputsPreimageCbor: encodeByteList([Buffer.from([0x01, 0x02])]),
      },
    });
    const badHeaderTx = encodeRecomputedNativeTx({
      ...basicFull,
      witnessSet: {
        ...basicFull.witnessSet,
        scriptTxWitsPreimageCbor: encodeByteList([
          encodeMidgardVersionedScript(
            nativeScriptWitness({ type: "sig", keyHash: signerHashBytes }),
          ).subarray(0, 1),
        ]),
      },
    });
    const badHeaderFull = decodeMidgardNativeTxFullFromCanonicalCbor(
      badHeaderTx.txCbor,
    );
    const badHeaderForcedCbor = encodeMidgardForcedTxCanonical({
      version: badHeaderFull.version,
      body: badHeaderFull.body,
      witnessSet: badHeaderFull.witnessSet,
    });
    const badHeaderForcedTxId = computeMidgardNativeTxId(
      decodeMidgardForcedTxFullFromCanonicalCbor(badHeaderForcedCbor),
    );

    const makeCase = (
      name: string,
      f: { readonly txId: Buffer; readonly txCbor: Buffer },
      sourceKind?: "normal" | "forced",
    ): DifferentialPhaseACase => ({
      name,
      sourceKind,
      expectedTxId: f.txId,
      txCbor: f.txCbor,
    });

    const cases: DifferentialPhaseACase[] = [
      makeCase("normal basic", basic),
      makeCase("multi-asset + mint + ref", multiAssetMint),
      makeCase("PlutusV3 witness", plutusV3),
      makeCase("native witness pass", nativePass),
      makeCase("native witness fail", nativeFail),
      makeCase("forced valid", forcedValid, "forced"),
      {
        name: "tx_id mismatch",
        expectedTxId: Buffer.alloc(32, 0x99),
        txCbor: basic.txCbor,
      },
      makeCase("TxIsInvalid", makeNativeTx({ validity: "TxIsInvalid" })),
      makeCase(
        "aux_data forbidden",
        makeNativeTx({ auxiliaryDataHash: Buffer.alloc(32, 0x55) }),
      ),
      makeCase("network_id mismatch", makeNativeTx({ networkId: 1n })),
      makeCase("empty inputs", makeNativeTx({ spendInputs: [] })),
      makeCase(
        "dup spend",
        makeNativeTx({
          spendInputs: [outRefFromByte(0x10), outRefFromByte(0x10)],
        }),
      ),
      makeCase(
        "dup ref",
        makeNativeTx({
          spendInputs: [outRefFromByte(0x11)],
          referenceInputs: [outRefFromByte(0x12), outRefFromByte(0x12)],
        }),
      ),
      makeCase(
        "spend+ref overlap",
        makeNativeTx({
          spendInputs: [outRefFromByte(0x13)],
          referenceInputs: [outRefFromByte(0x13)],
        }),
      ),
      makeCase(
        "validity start == end",
        makeNativeTx({ validityIntervalStart: 50n, validityIntervalEnd: 50n }),
      ),
      makeCase(
        "validity start > end",
        makeNativeTx({ validityIntervalStart: 60n, validityIntervalEnd: 50n }),
      ),
      makeCase(
        "missing signer",
        makeNativeTx({ requiredSignerItems: [Buffer.alloc(28, 0x77)] }),
      ),
      { name: "corrupted sig", expectedTxId: basic.txId, txCbor: badSigBuf },
      makeCase("small-order R sig", smallOrderSig),
      makeCase(
        "malformed native script",
        encodeRecomputedNativeTx({
          ...basicFull,
          witnessSet: {
            ...basicFull.witnessSet,
            scriptTxWitsPreimageCbor: encodeByteList([
              encodeCbor([0n, Buffer.from([0x82, 0x09, 0x00])]),
            ]),
          },
        }),
      ),
      makeCase(
        "undecodable PlutusV3",
        makeNativeTx({
          spendInputs: [outRefFromByte(0x1b)],
          scriptWitnesses: [
            plutusV3ScriptWitness(encodeCbor(Buffer.from([0x01]))),
          ],
          scriptLanguages: ["PlutusV3"],
          redeemerTxWitsPreimageCbor: makeRedeemersCbor([
            { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: [100n, 100n] },
          ]),
        }),
      ),
      makeCase(
        "observer order invalid",
        makeNativeTx({
          spendInputs: [outRefFromByte(0x1c)],
          requiredObserverItems: [obsA, obsB],
        }),
      ),
      makeCase(
        "missing SIH",
        makeNativeTx({
          spendInputs: [outRefFromByte(0x1d)],
          scriptWitnesses: [unitV3Script()],
          redeemerTxWitsPreimageCbor: makeRedeemersCbor([
            { tag: MidgardRedeemerTag.Spend, index: 0n, exUnits: [100n, 100n] },
          ]),
        }),
      ),
      makeCase("observers untagged network", observersUntagged),
      makeCase("normal over ExUnits cap", overExNormal),
      makeCase("forced over ExUnits cap allowed", overExForced, "forced"),
      makeCase("forced held bad output", forcedBadOut, "forced"),
      makeCase("normal oversized output (>16384B)", oversizedNormal),
      makeCase("forced oversized output (>16384B)", oversizedForced, "forced"),
      makeCase(
        "field-0 width fault + oversized output (>16384B)",
        oversizedWithField0WidthFault,
      ),
      {
        name: "malformed CBOR 0x80",
        expectedTxId: Buffer.alloc(32, 0xaa),
        txCbor: Buffer.from("80", "hex"),
      },
      {
        name: "trailing bytes",
        expectedTxId: basic.txId,
        txCbor: Buffer.concat([basic.txCbor, Buffer.from([0x00])]),
      },
      {
        name: "non-minimal CBOR uint",
        expectedTxId: basic.txId,
        txCbor: Buffer.concat([
          Buffer.from([0x84, 0x18, 0x01]),
          basic.txCbor.subarray(2),
        ]),
      },
      {
        name: "forced bad script header",
        sourceKind: "forced",
        expectedTxId: badHeaderForcedTxId,
        txCbor: badHeaderForcedCbor,
      },
    ];

    const { acceptedCount, rejectedCount, nativeResults } =
      assertPhaseAParity(cases);
    expect(acceptedCount).toBe(7);
    expect(rejectedCount).toBe(cases.length - 7);

    const asyncResults = await checkBatchStatelessAsync(
      cases.map((c) => ({
        sourceKind: c.sourceKind ?? "normal",
        expectedTxId: c.expectedTxId,
        txCbor: c.txCbor,
      })),
      { expectedNetworkId: 0n, minFeeA: 0n, minFeeB: 0n, includeOutrefs: true },
    );
    expect(asyncResults).toStrictEqual(nativeResults);
  });

  it("matches exact min-fee floor for normal and forced (+1 byte) transactions", () => {
    const minFeeA = 44n;
    const minFeeB = 155_381n;
    const probe = makeNativeTx({ fee: 500_000n });
    const normalExactFee = minFeeA * BigInt(probe.txCbor.length) + minFeeB;
    const normalPass = makeNativeTx({ fee: normalExactFee });
    const normalFail = makeNativeTx({ fee: normalExactFee - 1n });
    const forcedProbe = makeForcedFromNormal(probe);
    const forcedExactFee =
      minFeeA * BigInt(forcedProbe.txCbor.length + 1) + minFeeB;
    const forcedPass = makeForcedFromNormal(
      makeNativeTx({ fee: forcedExactFee }),
    );
    const forcedFail = makeForcedFromNormal(
      makeNativeTx({ fee: forcedExactFee - 1n }),
    );

    const { acceptedCount, rejectedCount } = assertPhaseAParity(
      [
        {
          name: "normal exact fee",
          expectedTxId: normalPass.txId,
          txCbor: normalPass.txCbor,
        },
        {
          name: "normal fee - 1",
          expectedTxId: normalFail.txId,
          txCbor: normalFail.txCbor,
        },
        {
          name: "forced exact fee",
          sourceKind: "forced",
          expectedTxId: forcedPass.txId,
          txCbor: forcedPass.txCbor,
        },
        {
          name: "forced fee - 1",
          sourceKind: "forced",
          expectedTxId: forcedFail.txId,
          txCbor: forcedFail.txCbor,
        },
      ],
      { expectedNetworkId: 0n, minFeeA, minFeeB },
    );
    expect(acceptedCount).toBe(2);
    expect(rejectedCount).toBe(2);
  });

  it("extractBatchOutRefs extracts spend/ref out-refs and outputCount without full Phase A", async () => {
    const t0 = makeNativeTx({
      spendInputs: [outRefFromByte(0x51), outRefFromByte(0x52)],
      referenceInputs: [outRefFromByte(0x53)],
      outputs: [makeOutput(1_500_000n), makeOutput(2_000_000n)],
    });
    const tForced = makeForcedFromNormal(t0);
    const inputs = [
      { sourceKind: "normal" as const, txCbor: t0.txCbor },
      { sourceKind: "forced" as const, txCbor: tForced.txCbor },
      { sourceKind: "normal" as const, txCbor: Buffer.from([0x80]) },
    ];
    const sync = extractBatchOutRefs(inputs);
    const asyncRes = await extractBatchOutRefsAsync(inputs);
    expect(asyncRes).toStrictEqual(sync);
    expect(sync).toHaveLength(3);
    expect(sync[0]).toEqual({
      ok: true,
      spendOutRefs: [outRefFromByte(0x51), outRefFromByte(0x52)],
      referenceOutRefs: [outRefFromByte(0x53)],
      outputCount: 2,
    });
    expect(sync[1]).toEqual(sync[0]);
    expect(sync[2]).toEqual({ ok: false });
  });
});
