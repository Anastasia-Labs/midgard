import * as SDK from "@al-ft/midgard-sdk/core";
import {
  credentialToAddress,
  Data,
  getAddressDetails,
  type UTxO,
} from "@lucid-evolution/lucid";
import {
  type Context,
  Effect,
  Layer,
  Logger,
  LogLevel,
  Ref,
  Schedule,
} from "effect";
import { describe, expect, it } from "vitest";

import { decodeSourceEvents } from "../src/commands/mpf-replay.replay-type-script-reference.js";
import { runOperatorFeeAccountTeardownPhase } from "../src/commands/teardown.fee-accounts.js";
import { l2FeeClaimFiber } from "../src/fibers/l2-fee-claim.js";
import { type TransitionTraceSourceEvent } from "../src/mpf/index.js";
import type { MpfReplayCorpusBlock } from "../src/mpf/replay-corpus.js";
import { NodeConfig } from "../src/services/config.js";
import { Globals } from "../src/services/globals.globals.js";
import {
  IntentJournal,
  type IntentJournalService,
} from "../src/services/intent-journal.js";
import { Lucid } from "../src/services/lucid.js";
import { MidgardContracts } from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import { checkOwnL2FeeClaimReadinessProgram } from "../src/transactions/fee-accounts/claim-l2-fees.js";
import {
  depositEventKey,
  forcedTransactionEventKey,
  l2TransactionEventKey,
  withdrawalEventKey,
} from "./helpers/transition-fixtures.js";
import {
  expectIncrementalTraceMatchesSnapshot,
  initialUtxo,
  noOpEvent,
  output,
  outRef,
} from "./transition-trace-builder.snapshot-trace-oracle.js";

const OPERATOR_ADDR =
  "addr_test1vz2fxv2umyhttkxyxp8x0dlpdt3k6cwng5pxj3jhsydzerspjrlsz";
const RESERVE_ADDR =
  "addr_test1wqag3rt979nep9g2wtdwu8mr4gz6m4kjdpp5zp705km8wys6t2kla";
const FEE_POLICY = "bb".repeat(28);
const FEE_ACCOUNTS_ADDR = credentialToAddress("Preprod", {
  type: "Script",
  hash: FEE_POLICY,
});
const OPERATOR_KEY_HASH =
  getAddressDetails(OPERATOR_ADDR).paymentCredential!.hash.toLowerCase();

const makeRootUtxo = (nextOperator: string | null): UTxO => ({
  txHash: "11".repeat(32),
  outputIndex: 0,
  address: FEE_ACCOUNTS_ADDR,
  assets: {
    lovelace: 2_000_000n,
    [`${FEE_POLICY}${SDK.FEE_ACCOUNTS_ROOT_ASSET_NAME}`]: 1n,
  },
  datum: SDK.encodeLinkedListNodeView({
    key: "Empty",
    next: nextOperator === null ? "Empty" : { Key: { key: nextOperator } },
    data: "",
  }),
});

const makeOwnFeeNodeUtxo = (accrued: bigint): UTxO => ({
  txHash: "22".repeat(32),
  outputIndex: 1,
  address: FEE_ACCOUNTS_ADDR,
  assets: {
    lovelace: 2_000_000n,
    [`${FEE_POLICY}${SDK.feeAccountAssetName(OPERATOR_KEY_HASH)}`]: 1n,
  },
  datum: SDK.encodeFeeAccountNodeDatum(OPERATOR_KEY_HASH, "Empty", accrued),
});

const makeMockLayers = ({
  feeAccountUtxos,
  reserveUtxos = [],
  held = new Set<string>(),
}: {
  readonly feeAccountUtxos: readonly UTxO[];
  readonly reserveUtxos?: readonly UTxO[];
  readonly held?: ReadonlySet<string>;
}) => {
  let walletViewCalls = 0;
  let reserveQueryCalls = 0;

  const fakeApi = {
    config: () => ({ network: "Preprod", protocolParameters: undefined }),
    utxosAtWithPolicy: async (address: string, policyId: string) =>
      address === FEE_ACCOUNTS_ADDR && policyId === FEE_POLICY
        ? [...feeAccountUtxos]
        : [],
    utxosAt: async (address: string) => {
      if (address === RESERVE_ADDR) {
        reserveQueryCalls += 1;
        return [...reserveUtxos];
      }
      return [];
    },
  };

  const lucidLayer = Layer.succeed(Lucid, {
    api: fakeApi,
    operatorMainAddress: OPERATOR_ADDR,
    referenceScriptsAddress: OPERATOR_ADDR,
    switchToOperatorsMainWallet: Effect.void,
  } as unknown as Lucid);

  const contractsLayer = Layer.succeed(MidgardContracts, {
    feeAccounts: {
      spendingScriptAddress: FEE_ACCOUNTS_ADDR,
      policyId: FEE_POLICY,
    },
    reserve: {
      spendingScriptAddress: RESERVE_ADDR,
    },
  } as unknown as MidgardContracts);

  const journalLayer = Layer.succeed(IntentJournal, {
    openPlan: Effect.succeed({ kind: "view", generation: 1 } as const),
    walletView: () => {
      walletViewCalls += 1;
      return Effect.succeed({
        address: OPERATOR_ADDR,
        utxos: [],
        held,
        source: "provider" as const,
      });
    },
  } as unknown as IntentJournalService);

  return {
    layer: Layer.mergeAll(lucidLayer, contractsLayer, journalLayer),
    counters: () => ({ walletViewCalls, reserveQueryCalls }),
  };
};

describe("mpf-replay decodeSourceEvents fee preservation", () => {
  it("preserves serialized fee strings and defaults omitted fees to 0n", () => {
    const l2KeyHex = Data.to(l2TransactionEventKey(1), SDK.EventKey);
    const depKeyHex = Data.to(depositEventKey(2), SDK.EventKey);
    const block = {
      sourceEvents: [
        {
          phase: "L2Transaction",
          eventKeyCbor: l2KeyHex,
          ledgerOps: [],
          fee: "420000",
        },
        { phase: "Deposit", eventKeyCbor: depKeyHex, ledgerOps: [] },
      ],
    } as unknown as MpfReplayCorpusBlock;

    const decoded = decodeSourceEvents(block);
    expect(decoded.map((e) => e.fee)).toEqual([420_000n, 0n]);
  });

  it("accumulates non-zero transition-trace fees and matches the independent snapshot oracle", async () => {
    const sourceEvents: TransitionTraceSourceEvent[] = [
      noOpEvent("Withdrawal", withdrawalEventKey(1)),
      {
        phase: "ForcedTransaction",
        eventKey: forcedTransactionEventKey(2),
        fee: 300_000n,
        ledgerOps: [],
      },
      {
        phase: "L2Transaction",
        eventKey: l2TransactionEventKey(3),
        fee: 750_000n,
        ledgerOps: [
          { type: "delete", key: outRef(10) },
          { type: "insert", key: outRef(11), value: output(11) },
        ],
      },
      {
        phase: "Deposit",
        eventKey: depositEventKey(4),
        fee: 0n,
        ledgerOps: [{ type: "insert", key: outRef(12), value: output(12) }],
      },
    ];
    const result = await Effect.runPromise(
      expectIncrementalTraceMatchesSnapshot({
        initialUtxos: [initialUtxo(10)],
        sourceEvents,
        withdrawalCount: 1,
        forcedTransactionCount: 1,
        l2TransactionCount: 1,
        depositCount: 1,
      }),
    );
    expect(
      result.transitionTraceMembers.map(({ value }) => [
        value.pre_fees_collected,
        value.post_fees_collected,
      ]),
    ).toEqual([
      [0n, 0n],
      [0n, 300_000n],
      [300_000n, 1_050_000n],
      [1_050_000n, 1_050_000n],
    ]);
  });
});

describe("checkOwnL2FeeClaimReadinessProgram & l2FeeClaimFiber", () => {
  it("skips wallet-view and reserve I/O on idle ticks below threshold", async () => {
    const mock = makeMockLayers({
      feeAccountUtxos: [
        makeRootUtxo(OPERATOR_KEY_HASH),
        makeOwnFeeNodeUtxo(10_000_000n),
      ],
    });
    const res = await Effect.runPromise(
      checkOwnL2FeeClaimReadinessProgram(50_000_000n).pipe(
        Effect.provide(mock.layer),
      ),
    );
    expect(res).toEqual({ status: "not_due" });
    expect(mock.counters()).toEqual({
      walletViewCalls: 0,
      reserveQueryCalls: 0,
    });
  });

  it("reports not_due when own fee account is held by an in-flight intent", async () => {
    const ownUtxo = makeOwnFeeNodeUtxo(60_000_000n);
    const mock = makeMockLayers({
      feeAccountUtxos: [makeRootUtxo(OPERATOR_KEY_HASH), ownUtxo],
      held: new Set([`${ownUtxo.txHash}#${ownUtxo.outputIndex.toString()}`]),
    });
    const res = await Effect.runPromise(
      checkOwnL2FeeClaimReadinessProgram(50_000_000n).pipe(
        Effect.provide(mock.layer),
      ),
    );
    expect(res).toEqual({ status: "not_due" });
    expect(mock.counters()).toEqual({
      walletViewCalls: 1,
      reserveQueryCalls: 0,
    });
  });

  it("reports insufficient_reserve_liquidity and logs warning in fiber without taking L1_CONTROL_PLANE", async () => {
    const mock = makeMockLayers({
      feeAccountUtxos: [
        makeRootUtxo(OPERATOR_KEY_HASH),
        makeOwnFeeNodeUtxo(60_000_000n),
      ],
      reserveUtxos: [
        {
          txHash: "33".repeat(32),
          outputIndex: 0,
          address: RESERVE_ADDR,
          assets: { lovelace: 5_000_000n },
        },
      ],
    });
    const readiness = await Effect.runPromise(
      checkOwnL2FeeClaimReadinessProgram(50_000_000n).pipe(
        Effect.provide(mock.layer),
      ),
    );
    expect(readiness).toEqual({
      status: "insufficient_reserve_liquidity",
      accruedLovelace: "60000000",
    });

    const warnings: string[] = [];
    let controlPlaneTouched = false;
    const globalsLayer = Layer.succeed(Globals, {
      L1_CONTROL_PLANE: {
        withPermitsIfAvailable: () => {
          controlPlaneTouched = true;
          return Effect.die("L1_CONTROL_PLANE must not be acquired");
        },
      },
      L1_CONTROL_PLANE_ACTIVITY: Ref.unsafeMake(null),
    } as unknown as Globals);
    const configLayer = Layer.succeed(NodeConfig, {
      FEE_CLAIM_THRESHOLD_LOVELACE: 50_000_000n,
    } as unknown as Context.Tag.Service<typeof NodeConfig>);
    const loggerLayer = Logger.replace(
      Logger.defaultLogger,
      Logger.make(({ logLevel, message }) => {
        if (logLevel === LogLevel.Warning) warnings.push(String(message));
      }),
    );

    await Effect.runPromise(
      l2FeeClaimFiber(Schedule.recurs(0)).pipe(
        Effect.provide(
          Layer.mergeAll(mock.layer, globalsLayer, configLayer, loggerLayer),
        ),
      ),
    );
    expect(controlPlaneTouched).toBe(false);
    expect(
      warnings.some(
        (m) =>
          m.includes("60000000") &&
          m.includes("insufficient clean reserve liquidity"),
      ),
    ).toBe(true);
  });

  it("reports claimable when clean reserve liquidity self-funds the sweep", async () => {
    const mock = makeMockLayers({
      feeAccountUtxos: [
        makeRootUtxo(OPERATOR_KEY_HASH),
        makeOwnFeeNodeUtxo(60_000_000n),
      ],
      reserveUtxos: [
        {
          txHash: "44".repeat(32),
          outputIndex: 0,
          address: RESERVE_ADDR,
          assets: { lovelace: 80_000_000n },
        },
      ],
    });
    const res = await Effect.runPromise(
      checkOwnL2FeeClaimReadinessProgram(50_000_000n).pipe(
        Effect.provide(mock.layer),
      ),
    );
    expect(res).toEqual({ status: "claimable" });
  });
});

describe("runOperatorFeeAccountTeardownPhase", () => {
  it("plans dry-run accurately for absent, empty, and accrued accounts", async () => {
    const mock = makeMockLayers({ feeAccountUtxos: [] });
    const run = (
      ownFeeAccount:
        | { accruedLovelace: string; minAdaLovelace: string }
        | undefined,
    ) =>
      Effect.runPromise(
        runOperatorFeeAccountTeardownPhase({
          ownFeeAccount,
          execute: false,
        }).pipe(Effect.provide(mock.layer)),
      );

    expect((await run(undefined)).status).toBe("skipped");
    const emptyPlan = await run({
      accruedLovelace: "0",
      minAdaLovelace: "2000000",
    });
    expect(emptyPlan.status).toBe("ready");
    expect(emptyPlan.lovelace).toBe("2000000");
    expect(emptyPlan.detail).toContain("close-fee-account");

    const accruedPlan = await run({
      accruedLovelace: "5000000",
      minAdaLovelace: "2000000",
    });
    expect(accruedPlan.status).toBe("ready");
    expect(accruedPlan.lovelace).toBe("7000000");
    expect(accruedPlan.detail).toContain(
      "claim-l2-fees then close-fee-account",
    );
  });

  it("attempts live claim even when inspect snapshot showed 0 accrued and reports live blocked amount", async () => {
    const mock = makeMockLayers({
      feeAccountUtxos: [
        makeRootUtxo(OPERATOR_KEY_HASH),
        makeOwnFeeNodeUtxo(12_000_000n),
      ],
      reserveUtxos: [],
    });
    const result = await Effect.runPromise(
      runOperatorFeeAccountTeardownPhase({
        ownFeeAccount: { accruedLovelace: "0", minAdaLovelace: "2000000" },
        execute: true,
      }).pipe(Effect.provide(mock.layer)),
    );
    expect(result.status).toBe("blocked");
    expect(result.detail).toContain("12000000");
    expect(result.detail).toContain("insufficient clean reserve liquidity");
  });

  it("returns skipped with 0 lovelace if fee account was already closed before execute", async () => {
    const mock = makeMockLayers({ feeAccountUtxos: [makeRootUtxo(null)] });
    const result = await Effect.runPromise(
      runOperatorFeeAccountTeardownPhase({
        ownFeeAccount: { accruedLovelace: "0", minAdaLovelace: "2000000" },
        execute: true,
      }).pipe(Effect.provide(mock.layer)),
    );
    expect(result).toEqual({
      phase: "3b.operator-fee-account",
      status: "skipped",
      lovelace: "0",
      detail: "Operator fee account is already absent on-chain",
    });
  });

  it("blocks when an in-flight intent holds the empty fee account or its anchor", async () => {
    const rootUtxo = makeRootUtxo(OPERATOR_KEY_HASH);
    const mock = makeMockLayers({
      feeAccountUtxos: [rootUtxo, makeOwnFeeNodeUtxo(0n)],
      held: new Set([`${rootUtxo.txHash}#${rootUtxo.outputIndex.toString()}`]),
    });
    const result = await Effect.runPromise(
      runOperatorFeeAccountTeardownPhase({
        ownFeeAccount: { accruedLovelace: "0", minAdaLovelace: "2000000" },
        execute: true,
      }).pipe(Effect.provide(mock.layer)),
    );
    expect(result.status).toBe("blocked");
    expect(result.detail).toContain("already holds the node or its anchor");
  });
});
