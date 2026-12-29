import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

import {
  EMPTY_CBOR_LIST,
  EMPTY_NULL_ROOT,
  encodeCbor,
  encodeMidgardForcedTxCanonical,
  encodeMidgardMintPolicyItem,
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  materializeMidgardForcedTxFromCanonical,
  MIDGARD_NATIVE_NETWORK_ID_NONE,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
  SCRIPT_BUDGET_BASIS,
} from "@al-ft/midgard-core";
import { MidgardForcedTxOrderMintCapacityExceeded } from "@al-ft/midgard-core/consensus-validation";
import { describe, expect, it } from "vitest";

import * as SDK from "../src/index.js";

const hubOraclePolicyId = "ab".repeat(28);
const { txOrder, fieldPreimageCertificate } = SDK.buildTxOrderValidators({
  blueprint: SDK.parseFaultProofBlueprint(
    JSON.parse(
      readFileSync(
        process.env.MIDGARD_REAL_BLUEPRINT_PATH ??
          fileURLToPath(
            new URL("../../../onchain/plutarch/plutus.json", import.meta.url),
          ),
        "utf8",
      ),
    ) as unknown,
  ),
  network: "Preprod",
  hubOraclePolicyId,
});
const output = () =>
  encodeMidgardTxOutput({
    address: Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 0x11)]),
    value: { lovelace: 2_000_000n, assets: new Map() },
  });

/** A policy id unique to `index`, ascending with it. */
const policyId = (index: number) =>
  Buffer.concat([
    Buffer.alloc(26, 0x44),
    Buffer.from([index >> 8, index & 0xff]),
  ]);

/** Two-byte asset names, ascending with their index. */
const assetName = (index: number) => Buffer.from([index >> 8, index & 0xff]);

const forcedTx = ({
  outputs = [output()],
  mint = [] as Buffer[],
}: {
  readonly outputs?: readonly Buffer[];
  readonly mint?: readonly Buffer[];
}) =>
  encodeMidgardForcedTxCanonical(
    materializeMidgardForcedTxFromCanonical({
      version: MIDGARD_NATIVE_TX_VERSION,
      body: {
        spendInputsPreimageCbor: encodeCbor([
          encodeMidgardSpendInputItem({
            txId: Buffer.alloc(32, 0x33),
            outputIndex: 0,
          }),
        ]),
        referenceInputsPreimageCbor: EMPTY_CBOR_LIST,
        outputsPreimageCbor: encodeCbor([...outputs]),
        fee: 0n,
        validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
        validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
        requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
        requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
        mintPreimageCbor: encodeCbor([...mint]),
        scriptIntegrityHash: EMPTY_NULL_ROOT,
        auxiliaryDataHash: EMPTY_NULL_ROOT,
        networkId: MIDGARD_NATIVE_NETWORK_ID_NONE,
      },
      witnessSet: {
        addrTxWitsPreimageCbor: EMPTY_CBOR_LIST,
        scriptTxWitsPreimageCbor: EMPTY_CBOR_LIST,
        redeemerTxWitsPreimageCbor: EMPTY_CBOR_LIST,
      },
    }),
  );

const derive = (submittedTxCbor: Buffer) => () =>
  SDK.deriveTxOrderMaterial({ submittedTxCbor, owner: Buffer.alloc(28) });

const singleAssetPolicies = (count: number, pairHead = Buffer.from([0x82])) =>
  Array.from({ length: count }, (_, index) => {
    const item = encodeMidgardMintPolicyItem({
      policyId: policyId(index),
      assets: [{ assetName: Buffer.alloc(0), quantity: 1n }],
    });
    return Buffer.concat([pairHead, item.subarray(1)]);
  });

// The Plutarch bigValue case. Both values are 6 bytes of header and coin,
// 34 of policy and map heads, and 992 five-byte name/quantity pairs.
const bigOutput = (datum: boolean) =>
  encodeMidgardTxOutput({
    address: Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 0x11)]),
    value: {
      lovelace: 65_536n,
      assets: new Map([
        [
          policyId(0).toString("hex"),
          new Map(
            Array.from(
              { length: 992 },
              (_, i) => [assetName(i).toString("hex"), 30n] as const,
            ),
          ),
        ],
      ]),
    },
    ...(datum
      ? { datum: { kind: "inline" as const, cbor: Buffer.from([0]) } }
      : {}),
  });

const input = (submittedTxCbor: Buffer, inlineReserveBytes?: number) => {
  const owner = Buffer.alloc(28);
  const material = SDK.deriveTxOrderMaterial({ submittedTxCbor, owner });
  return {
    material,
    plan: SDK.planTxOrderMaterialCarriage({
      material,
      owner,
      inlineReserveBytes,
    }),
    txOrderMintingScriptCBOR: txOrder.mintingScriptCBOR,
    txOrderPolicyId: txOrder.policyId,
    txOrderAddress: txOrder.spendingScriptAddress,
    hubOraclePolicyId,
    fieldPreimageCertificatePolicyId: fieldPreimageCertificate.policyId,
  };
};

describe("applied tx-order mint budget", () => {
  it("admits two 5,000-byte values with one datum", () => {
    const bytes = forcedTx({ outputs: [bigOutput(false), bigOutput(true)] });
    expect(derive(bytes)).not.toThrow();
    const cost = SDK.assertTxOrderFitsMintBudget(input(bytes));
    expect(cost.mem).toBeLessThan(SCRIPT_BUDGET_BASIS.mem);
    expect(cost.cpu).toBeLessThan(SCRIPT_BUDGET_BASIS.cpu);
  });

  it("measures a minimal inline order and enforces memory and CPU independently", () => {
    const order = input(forcedTx({}));
    expect(order.plan.referenced).toHaveLength(0);
    const cost = SDK.evaluateTxOrderMintBudget(order);
    expect(cost.mem).toBeGreaterThan(0);
    expect(cost.cpu).toBeGreaterThan(0);
    expect(cost.mem).toBeLessThan(SCRIPT_BUDGET_BASIS.mem / 10);
    expect(cost.cpu).toBeLessThan(SCRIPT_BUDGET_BASIS.cpu / 10);
    expect(
      SDK.assertTxOrderFitsMintBudget({ ...order, budgetBasis: cost }),
    ).toEqual(cost);
    for (const unit of ["mem", "cpu"] as const) {
      const basis = { ...cost, [unit]: cost[unit] - 1 };
      expect(() =>
        SDK.assertTxOrderFitsMintBudget({ ...order, budgetBasis: basis }),
      ).toThrow(
        expect.objectContaining({
          measured: { mem: BigInt(cost.mem), cpu: BigInt(cost.cpu) },
          basis,
        }),
      );
    }
  });

  it("resolves both raw inputs when the inline reserve is zero", () => {
    const order = input(forcedTx({}), 0);
    expect(order.plan.referenced.map((f) => f.plan.tier)).toEqual([
      "RawUtxo",
      "RawUtxo",
    ]);
    expect(
      SDK.evaluateTxOrderMintBudget({
        ...order,
        fieldPreimageCertificatePolicyId: undefined,
      }).cpu,
    ).toBeGreaterThan(0);
  });

  it("requires the applied certificate policy to open a two-chunk field", () => {
    const order = input(
      forcedTx({ outputs: Array.from({ length: 4 }, () => bigOutput(false)) }),
    );
    expect(order.plan.referenced.map((f) => f.plan.tier)).toEqual([
      "Certified",
    ]);
    expect(SDK.evaluateTxOrderMintBudget(order).mem).toBeGreaterThan(0);
    expect(() =>
      SDK.evaluateTxOrderMintBudget({
        ...order,
        fieldPreimageCertificatePolicyId: undefined,
      }),
    ).toThrow("fieldPreimageCertificatePolicyId");
    expect(() =>
      SDK.evaluateTxOrderMintBudget({
        ...order,
        fieldPreimageCertificatePolicyId: "00".repeat(28),
      }),
    ).toThrow("tx_order_v1.mint evaluation failed");
  });

  it("reports the full cost of an oversized mint even when it exceeds the basis", () => {
    const order = input(forcedTx({ mint: singleAssetPolicies(500) }));
    const cost = SDK.evaluateTxOrderMintBudget(order);
    expect(cost.mem).toBeGreaterThan(SCRIPT_BUDGET_BASIS.mem);
    expect(() => SDK.assertTxOrderFitsMintBudget(order)).toThrow(
      new MidgardForcedTxOrderMintCapacityExceeded(
        { mem: BigInt(cost.mem), cpu: BigInt(cost.cpu) },
        SCRIPT_BUDGET_BASIS,
      ),
    );
  });

  it.each(["9802", "990002", "9a00000002"])(
    "admits a policy under the minimal pair head and refuses it under %s",
    (head) => {
      expect(derive(forcedTx({ mint: singleAssetPolicies(1) }))).not.toThrow();
      expect(
        derive(
          forcedTx({ mint: singleAssetPolicies(1, Buffer.from(head, "hex")) }),
        ),
      ).toThrow(/^Forced admission refused at mint_items_are_valid\(mint\): /u);
    },
  );
});
