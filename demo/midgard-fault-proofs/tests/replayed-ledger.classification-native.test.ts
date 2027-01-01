import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  blockSlotFromTime,
  NAMED_NETWORK_L1_SLOT_CONFIGS,
} from "@al-ft/midgard-core/l1-slot-config";
import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import { LedgerNotRetained } from "../src/ledger-store/index.js";
import { LedgerValue } from "../src/ledger-store/ledger.js";
import {
  type NativeKvLedgerStoreHandle,
  openNativeKvLedgerStore,
} from "../src/ledger-store/native-kv.js";
import {
  type BlockReplayMaterial,
  createReplayedLedger,
  type ReplayedLedgerSource,
} from "../src/replayed-ledger.js";
import { classifyHeader } from "../src/workflow/header-classifier.classify-header.js";
import { headerDecisionReplayContext } from "../src/workflow/header-classifier.create-header-classifier.js";
import { resolveInputs } from "../src/workflow/replay-transactions.js";
import { outRef } from "./helpers/event-ledger-seeded-blocks.js";
import {
  CHRONOLOGY_OWNER_KEY_HASH,
  chronologyDeposit,
  chronologyDepositEntry,
  signedChronologyTransaction,
} from "./helpers/input-existence-chronology-seed.js";
import {
  replayBudget,
  setup,
  transport,
} from "./support/catalogue-retained-classification.setup.js";
import { entriesOf } from "./support/fixture-ledger.js";
import { oracleLedgerRoot } from "./support/ledger-root-oracle.js";
import {
  blockTimeMs,
  buildReplayPair,
  isMixed,
  mixedReplayBlock,
} from "./support/mixed-replay-block.js";

const blockSlot = blockSlotFromTime(
  NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  BigInt(blockTimeMs),
);

const normalBlock = async (
  scenario:
    | "ordinary"
    | "required signer"
    | "external reference"
    | "stale reference"
    | "created reference"
    | "reference to a predecessor input just spent"
    | "mismatched block time"
    | "expired spend followed by a reference to its input"
    | "expired and underpaid"
    | "held root",
) => {
  const input = chronologyDepositEntry(chronologyDeposit(81));
  const other = chronologyDepositEntry(chronologyDeposit(82));
  const external =
    scenario === "external reference" || scenario === "stale reference";
  const expired =
    scenario === "expired spend followed by a reference to its input";
  const local =
    expired ||
    scenario === "created reference" ||
    scenario === "reference to a predecessor input just spent";
  const untouched = local || scenario === "external reference" ? [other] : [];
  const prior = [input, ...untouched];
  const transaction = signedChronologyTransaction({
    networkId: 0n,
    fee: 0n,
    spendInputs: [input.outRef],
    outputs: [input.output],
    ...(scenario === "required signer"
      ? { requiredSigners: [Buffer.from(CHRONOLOGY_OWNER_KEY_HASH, "hex")] }
      : {}),
    ...(expired || scenario === "expired and underpaid"
      ? { validityIntervalEnd: blockSlot - 1n }
      : {}),
  });
  const created = { outRef: outRef(transaction.txId), output: input.output };
  const transactions = [transaction];
  const states = [scenario === "held root" ? prior : [created, ...untouched]];
  if (external || local) {
    // Spend the first output and read the other deposit, or spend the
    // other deposit and read an output created or spent by the first step.
    const spend = external ? created : other;
    const reference = external
      ? other
      : scenario === "created reference"
        ? created
        : input;
    const child = signedChronologyTransaction({
      networkId: 0n,
      fee: 0n,
      spendInputs: [spend.outRef],
      referenceInputs: [reference.outRef],
      outputs: [spend.output],
    });
    transactions.push(child);
    states.push([
      { outRef: outRef(child.txId), output: spend.output },
      ...(external ? untouched : [created]),
    ]);
  }
  const { block, predecessor, expected } = await buildReplayPair({
    prior,
    transactions,
    minFeeB: scenario === "expired and underpaid" ? 1n : 0n,
    steps: transactions.map(({ txId }, index) => [
      "L2Transaction",
      { L2TransactionEventKey: { tx_id: txId } },
      states[index]!,
    ]),
  });
  const material: BlockReplayMaterial = {
    blockTimeMs:
      scenario === "mismatched block time" ? blockTimeMs - 1_000 : blockTimeMs,
    replayUserEvent: () => Effect.die("no user events"),
    verifyForcedSource: () => Effect.die("no forced orders"),
  };
  return {
    fixture: {
      block,
      predecessor,
      transaction,
      orderKey: { transactionId: "52".repeat(32), outputIndex: 0n },
    },
    prior,
    expected,
    material,
    stale: scenario === "stale reference" ? other : undefined,
  };
};

/** Only the classifier has DA. The keeper can confirm the header without
 * another fetch precisely when it has verified this block in this process. */
const scene = async (
  { store, storage }: NativeKvLedgerStoreHandle,
  scenario:
    | Parameters<typeof normalBlock>[0]
    | Parameters<typeof mixedReplayBlock>[0],
) => {
  const spec = isMixed(scenario)
    ? await mixedReplayBlock(scenario)
    : await normalBlock(scenario);
  const { fixture, prior, expected, material } = spec;
  const { block, predecessor } = fixture;
  const { classifyInput } = await setup(
    fixture,
    "historyOrders" in fixture ? "forced" : "normal",
  );
  const parent = await store.admit(prior, predecessor.header.utxosRoot);
  if ("stale" in spec && spec.stale) {
    // These are the same signed transactions as the external-reference
    // control. Only a different retained root contains the reference.
    const other = spec.stale;
    const branch = [...prior, other];
    await store.admit(branch, await oracleLedgerRoot(branch), {
      current: false,
    });
    const key = other.outRef.toString("hex");
    expect(await storage.readOutputs([key])).toEqual([other.output]);
    expect(
      (await parent.read([other.outRef])).get(key)?.output,
    ).toBeUndefined();
  }
  await storage.verifiedHead.write(predecessor.headerHash);
  const onHeld = vi.fn();
  const keeper = createReplayedLedger({
    store,
    verifiedHead: storage.verifiedHead,
    onHeld,
  });
  const payloadAt = vi.fn<ReplayedLedgerSource["payloadAt"]>(
    async () => undefined,
  );
  const source: ReplayedLedgerSource = {
    protocolFees: async () => ({
      minFeeA: 0n,
      minFeeB: 0n,
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    }),
    headerAt: async (hash) =>
      [block, predecessor].find((item) => item.headerHash === hash)?.header,
    payloadAt,
    materialFor: vi.fn<ReplayedLedgerSource["materialFor"]>(
      async () => material,
    ),
  };
  const head = {
    headerHash: block.headerHash,
    utxosRoot: block.header.utxosRoot,
  };
  const observation = {
    ...classifyInput,
    scratch: store.scratch,
    predecessorLedgerAt: keeper.ledgerAt(source),
  };
  return {
    classify: (assertCurrent: () => void = () => undefined) =>
      classifyHeader({
        ...observation,
        replayTarget: { keeper, source, blockTimeMs, assertCurrent },
      }),
    ordered: () => classifyHeader(observation),
    head,
    prevRoot: predecessor.header.utxosRoot,
    expected,
    materialFor: source.materialFor,
    onHeld,
    payloadAt,
    confirm: () => keeper.ensure(head, source),
  };
};

describe(
  "installed watcher catalogue over a retained native ledger",
  replayBudget,
  () => {
    let directory: string;
    let db: NativeKvLedgerStoreHandle;
    beforeEach(async () => {
      directory = await mkdtemp(join(tmpdir(), "watcher-classification-"));
      db = openNativeKvLedgerStore({ path: join(directory, "ledger") });
    });
    afterEach(async () => {
      transport.raw = undefined;
      await db.close();
      await rm(directory, { recursive: true, force: true });
    });

    it("splits large resolved snapshots at transaction boundaries and reopens the next root", async () => {
      const entry = (id: number) =>
        chronologyDepositEntry(chronologyDeposit(id));
      const first = entry(81),
        second = entry(82),
        reference = entry(83),
        created = entry(84);
      const prior = [first, second, reference];
      const parent = await db.store.admit(prior, await oracleLedgerRoot(prior));
      const steps = [
        { spends: [first.outRef], references: [reference.outRef] },
        {
          spends: [second.outRef],
          references: [reference.outRef, created.outRef],
        },
      ];
      if (!(parent instanceof LedgerValue))
        throw new Error("Expected native ledger");
      const size = (entry: typeof first) =>
        2 + entry.outRef.length + 4 + entry.output.length;
      // One byte short of the three distinct outputs at the parent root.
      const batch = await resolveInputs(
        parent,
        steps,
        0,
        4 + size(first) + size(reference) + size(second) - 1,
      );
      expect(batch.end).toBe(1);
      expect(batch.preState).toEqual([
        [first.outRef, first.output],
        [reference.outRef, reference.output],
      ]);
      const nextEntries = [second, reference, created];
      const next = await parent.apply([
        { type: "delete", outRef: first.outRef },
        { type: "insert", ...created },
      ]);
      if (!(next instanceof LedgerValue))
        throw new Error("Expected next ledger");
      const suffix = await resolveInputs(
        next,
        steps,
        batch.end,
        4 + size(second) + size(reference) + size(created),
      );
      expect(suffix.end).toBe(2);
      expect(suffix.preState).toEqual(
        nextEntries.map(({ outRef, output }) => [outRef, output]),
      );
    });

    it.each([
      "ordinary",
      "required signer",
      "external reference",
      "created reference",
      "accepted forced order followed by a spend of its output",
      "rejected forced order followed by a spend of its second input",
      "withdrawal with map keys of different lengths",
    ] as const)(
      "publishes %s and confirms it without rereading the payload",
      async (scenario) => {
        const s = await scene(db, scenario);
        expect(await s.classify()).toMatchObject({
          decision: "healthy",
          headerHash: s.head.headerHash,
          launchScope: FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
        });
        expect(s.onHeld).toHaveBeenCalledWith(
          s.head.headerHash,
          s.head.utxosRoot,
        );
        const entries = await entriesOf(await db.store.at(s.head.utxosRoot));
        expect(new Set(entries)).toEqual(new Set(s.expected));
        expect(await s.confirm()).toBe(true);
        expect(s.payloadAt).not.toHaveBeenCalled();
      },
    );

    it.each(["mismatched block time", "unconfirmed order"] as const)(
      "falls back to the full classifier without publishing on %s",
      async (scenario) => {
        const s = await scene(db, scenario);
        expect((await s.classify()).decision).toBe("healthy");
        expect(s.onHeld).not.toHaveBeenCalledWith(
          s.head.headerHash,
          s.head.utxosRoot,
        );
        await expect(db.store.at(s.head.utxosRoot)).rejects.toBeInstanceOf(
          LedgerNotRetained,
        );
      },
    );

    it.each([
      ["expired and underpaid", "invalidRange"],
      ["held root", "transitionTrace"],
      ["stale reference", "noReferenceInput"],
      ["reference to a predecessor input just spent", "noReferenceInput"],
      ["wrong forced rejection index", "nonExistentInput"],
      ["wrong deposit", "transitionTrace"],
      ["fabricated deposit", "fabricatedDeposit"],
      ["fabricated withdrawal", "fabricatedWithdrawal"],
      ["invalid withdrawal signature", "withdrawalMistag"],
    ] as const)(
      "proves the first ordered fault for %s",
      async (scenario, category) => {
        const s = await scene(db, scenario);
        const decision = await s.classify();
        expect(decision).toMatchObject({
          decision: "fault_detected",
          category,
          headerHash: s.head.headerHash,
        });
        expect(s.onHeld).not.toHaveBeenCalledWith(
          s.head.headerHash,
          s.head.utxosRoot,
        );
        if (!isMixed(scenario)) expect(s.materialFor).not.toHaveBeenCalled();
        if (scenario === "held root") {
          // The trace agrees with the header. Proving this spend changes
          // the ledger needs the actual predecessor, unlike a broken link.
          expect(
            headerDecisionReplayContext(decision)?.predecessor?.utxosRoot,
          ).toBe(s.prevRoot);
        }
        expect(s.payloadAt).not.toHaveBeenCalled();
      },
    );

    it("keeps later findings when native replay skipped a disputed write", async () => {
      const s = await scene(
        db,
        "expired spend followed by a reference to its input",
      );
      // Native replay leaves the first input unspent. The operator's committed
      // transition consumed it, so the later reference is also a fault. The
      // selected category alone would miss a lost second finding.
      const decision = await s.classify();
      expect(decision).toMatchObject({
        decision: "fault_detected",
        category: "invalidRange",
      });
      expect(decision).toEqual(await s.ordered());
    });

    it("does not remember the header when the source changes during persistence", async () => {
      const s = await scene(db, "ordinary");
      const persist = db.store.persist.bind(db.store);
      let stale = false;
      vi.spyOn(db.store, "persist").mockImplementation(async (...args) => {
        await persist(...args);
        stale = true;
      });
      const decision = s.classify(() => {
        if (stale) throw new Error("watcher source changed during persistence");
      });
      await expect(decision).rejects.toThrow(
        "watcher source changed during persistence",
      );
      expect(s.onHeld).not.toHaveBeenCalledWith(
        s.head.headerHash,
        s.head.utxosRoot,
      );
      // The root exists, but the verified head still needs a replay.
      await db.store.at(s.head.utxosRoot);
      expect(await s.confirm()).toBe(false);
      expect(s.payloadAt).toHaveBeenCalledWith(s.head.headerHash);
    });
  },
);
