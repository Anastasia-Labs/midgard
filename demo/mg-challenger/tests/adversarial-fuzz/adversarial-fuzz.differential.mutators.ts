import * as CoreCodec from "@al-ft/midgard-core/codec";
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { MidgardRedeemerTag } from "@al-ft/midgard-validation/midgard-redeemers";
import { makeRedeemersCbor } from "@al-ft/midgard-validation/tests/validation-fixtures";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import { makeBalancedOutput } from "./adversarial-fuzz.mutations-early-tx.js";
import { plutusV3IntegrityHash } from "./adversarial-fuzz.mutations-late-helpers.js";
import type {
  AdversarialBuildContext,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import {
  type FuzzWorld,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export type MutableL2Tx = {
  txId: Buffer;
  txCbor: Buffer;
  readonly entry?: CanonicalLedgerEntry;
  readonly kind: "pubkey" | "multiAsset" | "native" | "plutusV3" | "custom";
  mutated: boolean;
  skipReplay?: boolean;
  feeOverride?: bigint;
};

export type MutableForcedTx = {
  readonly txOrderId: SDK.OutputReference;
  readonly txId: Buffer;
  readonly forcedCbor: Buffer;
  verdict: SDK.OperatorVerdict;
};

export type MutableWithdrawal = {
  readonly withdrawalId: SDK.OutputReference;
  readonly withdrawalEvent: SDK.WithdrawalEvent;
  readonly outRef: Buffer;
  applyToLedger?: boolean;
  validityOverride?: SDK.WithdrawalValidity;
};

export type MutableDeposit = {
  readonly depositId: SDK.OutputReference;
  readonly depositEvent: SDK.DepositEvent;
  readonly outRef: Buffer;
  readonly output: Buffer;
};

export type PostAssembleHook = (assembled: {
  readonly view: SDKDa.DaBlockView;
  readonly header: SDK.Header;
}) => Promise<{
  readonly view: SDKDa.DaBlockView;
  readonly header: SDK.Header;
}>;

export type DifferentialBlockState = {
  world: FuzzWorld;
  readonly freePubkey: CanonicalLedgerEntry[];
  readonly freeMultiAsset: CanonicalLedgerEntry[];
  readonly freeNative: CanonicalLedgerEntry[];
  readonly freePlutus: CanonicalLedgerEntry[];
  readonly l2Txs: MutableL2Tx[];
  readonly forcedTxs: MutableForcedTx[];
  readonly withdrawals: MutableWithdrawal[];
  readonly deposits: MutableDeposit[];
  readonly dueDeposits: (MutableDeposit & {
    readonly inclusionTimeMs: number;
  })[];
  readonly dueWithdrawals: {
    readonly withdrawalId: SDK.OutputReference;
    readonly withdrawalEvent: SDK.WithdrawalEvent;
    readonly inclusionTimeMs: number;
    readonly outRef: Buffer;
  }[];
  readonly dueForcedTxOrders: {
    readonly txOrderId: SDK.OutputReference;
    readonly submittedTxCbor: Buffer;
    readonly inclusionTimeMs: number;
  }[];
  readonly inclusionTimesMs: number[];
  readonly postAssembleHooks: PostAssembleHook[];
  readonly deferredSlotBuilds: ((blockSlot: bigint) => void)[];
};

export type DifferentialMutator = Readonly<{
  readonly name: string;
  readonly apply: (
    state: DifferentialBlockState,
    ctx: AdversarialBuildContext,
    rng: ExtendedRng,
  ) => Promise<string>;
}>;

export const entryOutRef = (outRefCbor: Buffer): SDK.OutputReference => {
  const { txId, outputIndex } =
    CoreCodec.decodeMidgardSpendInputItem(outRefCbor);
  return {
    transactionId: Buffer.from(txId).toString("hex"),
    outputIndex: BigInt(outputIndex),
  };
};

export const safeFeeFor = (world: FuzzWorld, estimatedBytes = 2_500n): bigint =>
  world.minFeeA * estimatedBytes + world.minFeeB + 15_000n;

export const takeEntry = (
  pool: CanonicalLedgerEntry[],
  label: string,
): CanonicalLedgerEntry => {
  const next = pool.shift();
  if (next === undefined) {
    throw new Error(`Exhausted differential ${label} pool`);
  }
  return next;
};

export const makePubkeyTxOn = (
  world: FuzzWorld,
  entry: CanonicalLedgerEntry,
  overrides: Partial<Parameters<typeof makeSignedNativeTx>[0]> = {},
) => {
  const fee = overrides.fee ?? safeFeeFor(world);
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [makeBalancedOutput(entry, world.primaryKey.addressBytes, fee)],
    fee,
    signers: [world.primaryKey.privateKey],
    ...overrides,
  });
};

export const makePlutusTxOn = (
  world: FuzzWorld,
  entry: CanonicalLedgerEntry,
  overrides: Partial<Parameters<typeof makeSignedNativeTx>[0]> = {},
) => {
  const fee = overrides.fee ?? safeFeeFor(world);
  const red =
    overrides.redeemerTxWitsPreimageCbor ??
    makeRedeemersCbor([{ tag: Number(MidgardRedeemerTag.Spend), index: 0n }]);
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [makeBalancedOutput(entry, world.primaryKey.addressBytes, fee)],
    fee,
    scriptWitnesses: [world.plutusV3Witness],
    redeemerTxWitsPreimageCbor: red,
    scriptLanguages: ["PlutusV3"],
    scriptDataHashOverride: plutusV3IntegrityHash(red),
    ...overrides,
  });
};

export const replaceOrPushL2 = (
  state: DifferentialBlockState,
  kind: "pubkey" | "plutusV3",
  build: (entry: CanonicalLedgerEntry) => {
    readonly txId: Buffer;
    readonly txCbor: Buffer;
  },
): void => {
  const idx = state.l2Txs.findIndex(
    (t) => !t.mutated && t.kind === kind && t.entry !== undefined,
  );
  if (idx >= 0) {
    const existing = state.l2Txs[idx]!;
    state.l2Txs[idx] = {
      ...build(existing.entry!),
      entry: existing.entry,
      kind,
      mutated: true,
    };
    return;
  }
  const entry = takeEntry(
    kind === "pubkey" ? state.freePubkey : state.freePlutus,
    kind,
  );
  state.l2Txs.push({ ...build(entry), entry, kind, mutated: true });
};

export const l2Mut = (
  name: string,
  kind: "pubkey" | "plutusV3",
  build: (
    w: FuzzWorld,
    e: CanonicalLedgerEntry,
    rng: ExtendedRng,
  ) => readonly [{ readonly txId: Buffer; readonly txCbor: Buffer }, string],
): DifferentialMutator => ({
  name,
  apply: async (state, _ctx, rng) => {
    let detail = name;
    replaceOrPushL2(state, kind, (entry) => {
      const [tx, msg] = build(state.world, entry, rng);
      detail = msg;
      return tx;
    });
    return detail;
  },
});
