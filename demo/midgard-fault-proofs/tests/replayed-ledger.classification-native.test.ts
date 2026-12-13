import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { decodeMidgardNativeTxFullFromCanonicalCbor } from "@al-ft/midgard-core";
import {
  FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
  GENESIS_HEADER_HASH,
} from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import { LedgerNotRetained } from "../src/ledger-store/index.js";
import {
  type NativeKvLedgerStoreHandle,
  openNativeKvLedgerStore,
} from "../src/ledger-store/native-kv.js";
import {
  createReplayedLedger,
  type ReplayedLedgerSource,
} from "../src/replayed-ledger.js";
import { classifyHeader } from "../src/workflow/header-classifier.classify-header.js";
import { headerDecisionReplayContext } from "../src/workflow/header-classifier.create-header-classifier.js";
import { isStructuralTransitionTraceDecision } from "../src/workflow/header-classifier.transition-trace-structural-route.js";
import { buildCanonicalBlockFixture } from "./helpers/canonical-block-evidence-fixture.js";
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
import { fixtureBlockSlot } from "./support/emulator/header-fixtures.js";
import { entriesOf } from "./support/fixture-ledger.js";
import { buildRetainedValidationBlockFixture } from "./support/retained-reason-classifier.build-retained-validation-block-fixture.js";

const blockTimeMs = 1_750_000_000_999;
const blockSlot = fixtureBlockSlot(BigInt(blockTimeMs));

/** Only the classifier has DA. The keeper can confirm the header without
 * another fetch precisely when it has verified this block in this process. */
const scene = async (
  { store, storage }: NativeKvLedgerStoreHandle,
  scenario:
    | "ordinary"
    | "required signer"
    | "mismatched block time"
    | "expired and underpaid"
    | "held root",
) => {
  const input = chronologyDepositEntry(chronologyDeposit(81));
  const predecessor = await buildCanonicalBlockFixture({
    transactions: [],
    utxos: [{ key: input.outRef, value: input.output }],
    prevHeaderHash: GENESIS_HEADER_HASH,
    endTime: BigInt(blockTimeMs - 60_000),
  });
  const transaction = signedChronologyTransaction({
    networkId: 0n,
    fee: 0n,
    spendInputs: [input.outRef],
    outputs: [input.output],
    ...(scenario === "required signer"
      ? { requiredSigners: [Buffer.from(CHRONOLOGY_OWNER_KEY_HASH, "hex")] }
      : {}),
    ...(scenario === "expired and underpaid"
      ? { validityIntervalEnd: blockSlot - 1n }
      : {}),
  });
  const created = { outRef: outRef(transaction.txId), output: input.output };
  const block = await buildRetainedValidationBlockFixture({
    subject: {
      kind: "normal",
      nativeTx: decodeMidgardNativeTxFullFromCanonicalCbor(
        transaction.canonicalCbor,
      ),
    },
    priorLedgerRoot: predecessor.header.utxosRoot,
    prevHeaderHash: predecessor.headerHash,
    blockEndTimeMs: blockTimeMs,
    blockSlot,
    minFeeB: scenario === "expired and underpaid" ? 1n : 0n,
    postLedgerEntries: scenario === "held root" ? [input] : [created],
  });
  const { classifyInput, classifierInput } = await setup(
    {
      block,
      predecessor,
      transaction,
      orderKey: { transactionId: "52".repeat(32), outputIndex: 0n },
    },
    "normal",
  );

  await store.admit([input], predecessor.header.utxosRoot);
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
    headerAt: async (hash) =>
      [block, predecessor].find((item) => item.headerHash === hash)?.header,
    payloadAt,
    materialFor: async () => {
      if (scenario !== "ordinary" && scenario !== "mismatched block time")
        throw new Error(
          "ordered classification must not require keeper material",
        );
      return {
        blockTimeMs:
          scenario === "mismatched block time"
            ? blockTimeMs - 1_000
            : blockTimeMs,
        replayUserEvent: () => Effect.die("no user events"),
        verifyForcedSource: () => Effect.die("no forced orders"),
      };
    },
    l1SlotConfig: classifierInput.l1SlotConfig,
  };
  const head = {
    headerHash: block.headerHash,
    utxosRoot: block.header.utxosRoot,
  };
  const classify = (assertCurrent: () => void = () => undefined) =>
    classifyHeader({
      ...classifyInput,
      scratch: store.scratch,
      predecessorLedgerAt: keeper.ledgerAt(source),
      replayTarget: { keeper, source, blockTimeMs, assertCurrent },
    });
  return {
    classify,
    head,
    prevRoot: predecessor.header.utxosRoot,
    created,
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

    it("publishes the signed spend and confirms it without rereading its payload", async () => {
      const s = await scene(db, "ordinary");
      expect(await s.classify()).toMatchObject({
        decision: "healthy",
        headerHash: s.head.headerHash,
        launchScope: FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
      });
      expect(s.onHeld).toHaveBeenCalledWith(
        s.head.headerHash,
        s.head.utxosRoot,
      );
      expect(await entriesOf(await db.store.at(s.head.utxosRoot))).toEqual([
        s.created,
      ]);
      expect(await s.confirm()).toBe(true);
      expect(s.payloadAt).not.toHaveBeenCalled();
    });

    it.each(["required signer", "mismatched block time"] as const)(
      "falls back to the full classifier without publishing for %s",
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
        if (scenario === "held root") {
          // The trace agrees with the header. Proving this spend changes
          // the ledger needs the actual predecessor, unlike a broken link.
          expect(isStructuralTransitionTraceDecision(decision)).toBe(false);
          expect(
            headerDecisionReplayContext(decision)?.predecessor?.utxosRoot,
          ).toBe(s.prevRoot);
        }
        expect(s.payloadAt).not.toHaveBeenCalled();
      },
    );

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
