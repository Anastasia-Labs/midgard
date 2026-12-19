/**
 * Verifies pure-JS block-replay codec parity against LucidData, batched native
 * MPF `applySteps` root parity, parallel L2 replay + exact
 * first-fault attribution, and event-loop HTTP responsiveness during replay.
 */
import { once } from "node:events";
import { createServer } from "node:http";
import type { AddressInfo } from "node:net";

import {
  aikenSerialisedPlutusDataCbor,
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardNativeTxProofSource,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import { createNativeMpfBatchEngine } from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { decodeDaBlockView } from "@al-ft/midgard-sdk/da";
import { daBlockEnvelope } from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { makeNativeTx } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Cause, Effect, Exit } from "effect";
import { afterAll, beforeAll, describe, expect, it, vi } from "vitest";

import {
  closeBlockReplayWorkerPool,
  decodeOutputReferenceCbor,
  decodeTransitionStepCbor,
  encodeTransitionStepCbor,
  isReplayLocalFault,
  replayBlockEvents,
} from "../src/block-replay.js";
import {
  createLedgerStore,
  createMemoryLedgerStorage,
} from "../src/ledger-store/index.js";
import {
  blockFaultOf,
  FIXTURE_REPLAY_SETTINGS,
  fixtureBlock,
  type FixtureEvent,
  fixtureOutput,
  fundedEntry,
  type LedgerEntry,
} from "./support/block-replay-block.js";

beforeAll(() => ledgerEd25519SignatureReady());
afterAll(() => closeBlockReplayWorkerPool());

describe("pure-JS block-replay codec parity", () => {
  it("matches LucidData byte-for-byte for TransitionStep, OutputReference, and L2TransactionSource (>64B chunked bytes)", async () => {
    const outRef: SDK.OutputReference = {
      transactionId: "ab".repeat(32),
      outputIndex: 42n,
    };
    const outRefHex = LucidData.to(outRef, SDK.OutputReference);
    expect(decodeOutputReferenceCbor(outRefHex)).toEqual(outRef);

    const phases: readonly {
      readonly phase: SDK.TransitionPhase;
      readonly event_key: SDK.EventKey;
    }[] = [
      {
        phase: "Withdrawal",
        event_key: { WithdrawalEventKey: { withdrawal_id: outRef } },
      },
      {
        phase: "ForcedTransaction",
        event_key: { ForcedTransactionEventKey: { tx_order_id: outRef } },
      },
      {
        phase: "L2Transaction",
        event_key: { L2TransactionEventKey: { tx_id: "cd".repeat(32) } },
      },
      {
        phase: "Deposit",
        event_key: { DepositEventKey: { deposit_id: outRef } },
      },
    ];
    for (const [index, sample] of phases.entries()) {
      const step: SDK.TransitionStep = {
        schema_version: 1n,
        step_index: BigInt(index),
        event_key: sample.event_key,
        phase: sample.phase,
        pre_utxos_root: "11".repeat(32),
        post_utxos_root: "22".repeat(32),
        pre_fees_collected: 0n,
        post_fees_collected: 123_456_789_012_345_678_901n,
      };
      const encoded = encodeTransitionStepCbor(step).toString("hex");
      expect(decodeTransitionStepCbor(encoded)).toEqual(step);
      expect(LucidData.from(encoded, SDK.TransitionStep)).toEqual(step);
    }

    // Verify L2TransactionSource matches LucidData + aikenSerialisedPlutusDataCbor
    // on a real signed transaction whose compact CBOR exceeds 64 bytes.
    const parent = [fundedEntry(0x31), fundedEntry(0x32)];
    const block = await fixtureBlock(parent, [
      { phase: "L2Transaction", spend: [parent[0]!.outRef] },
    ]);
    const txCbor = Buffer.from(block.view.transaction_preimages[0]![1], "hex");
    const tx = decodeMidgardNativeTxFullFromCanonicalCbor(txCbor);
    const source = deriveMidgardNativeTxProofSource(tx);
    expect(source.compactCbor.length).toBeGreaterThan(64);
    const expected = aikenSerialisedPlutusDataCbor(
      LucidData.to(
        {
          tx_id: computeMidgardNativeTxId(tx).toString("hex"),
          source: {
            compact_cbor: source.compactCbor.toString("hex"),
            witness_set_compact_cbor:
              source.witnessSetCompactCbor.toString("hex"),
            field_preimage_lengths_cbor:
              source.fieldPreimageLengthsCbor.toString("hex"),
          },
        },
        SDK.L2TransactionSource,
      ),
    );
    expect(SDK.encodeValidatedTransactionRootValue(tx).toString("hex")).toBe(
      expected,
    );
  });
});

describe("parallel L2 replay, batched native MPF applySteps, and event-loop responsiveness", () => {
  // Exceeds the worker threshold when native replay is unavailable.
  const txCount = 80;

  const buildParentAndEvents = (): {
    readonly entries: LedgerEntry[];
    readonly events: FixtureEvent[];
  } => {
    const entries: LedgerEntry[] = [];
    const events: FixtureEvent[] = [];
    for (let i = 0; i < txCount; i += 1) {
      const entry = fundedEntry(0x40 + i);
      entries.push(entry);
      events.push({ phase: "L2Transaction", spend: [entry.outRef] });
    }
    return { entries, events };
  };

  it("attributes a native validator setup failure to the reader", async () => {
    const entries = [fundedEntry(0x31)];
    const block = await fixtureBlock(entries, [
      { phase: "L2Transaction", spend: [entries[0]!.outRef] },
    ]);
    const parent = await createLedgerStore(createMemoryLedgerStorage()).admit(
      entries,
      block.header.prevUtxosRoot,
    );
    vi.stubEnv("MIDGARD_UPLC_EVALUATOR", "unsupported");
    try {
      const exit = await Effect.runPromiseExit(
        replayBlockEvents({
          header: block.header,
          view: block.view,
          parent,
          ...FIXTURE_REPLAY_SETTINGS,
          ...block.material,
        }),
      );
      if (Exit.isSuccess(exit)) throw new Error("the replay succeeded");
      const fault = [...Cause.defects(exit.cause)].find(isReplayLocalFault);
      expect(fault?.message).toContain("MIDGARD_UPLC_EVALUATOR");
    } finally {
      vi.unstubAllEnvs();
    }
  });

  it("replays 80 L2 transactions in parallel with native MPF applySteps while keeping an HTTP server responsive", async () => {
    const { entries, events } = buildParentAndEvents();
    const block = await fixtureBlock(entries, events);
    const transactions = block.view.transaction_preimages.map(([id, tx]) => ({
      id,
      tx,
    }));
    const daBlock = {
      header: block.header,
      transactions,
      transitionTrace: block.view.transition_trace,
      eventToStep: block.view.event_to_step,
    };
    const view = await decodeDaBlockView(await daBlockEnvelope(daBlock));
    const engine = createNativeMpfBatchEngine();
    const server = createServer((_req, res) => {
      res.writeHead(200, { "content-type": "application/json" });
      res.end('{"ok":true}');
    });
    server.listen(0, "127.0.0.1");
    await once(server, "listening");
    const port = (server.address() as AddressInfo).port;
    const probeLatencies: number[] = [];
    let probing = true;
    const probeLoop = (async () => {
      while (probing) {
        const start = performance.now();
        const response = await fetch(`http://127.0.0.1:${port.toString()}/`);
        await response.text();
        probeLatencies.push(performance.now() - start);
        await new Promise((r) => setTimeout(r, 5));
      }
    })();

    try {
      const store = createLedgerStore(createMemoryLedgerStorage(), { engine });
      const parentLedger = await store.admit(
        entries,
        block.header.prevUtxosRoot,
      );
      const stepRoots: string[] = [];
      const exit = await Effect.runPromiseExit(
        replayBlockEvents({
          header: block.header,
          view,
          parent: parentLedger,
          ...FIXTURE_REPLAY_SETTINGS,
          ...block.material,
          onReplayedEvent: ({ root }) => {
            stepRoots.push(root);
          },
        }),
      );
      expect(Exit.isSuccess(exit)).toBe(true);
      if (Exit.isSuccess(exit)) {
        expect(exit.value.root).toBe(block.header.utxosRoot);
      }
      expect(stepRoots).toEqual(block.roots.slice(1));

      // The bad signature at step 70 changes the committed witness, not the
      // transaction id. Rebuild the blobs so the SDK derives its actual leaf.
      const badIndex = 70;
      const bad = makeNativeTx({
        spendInputs: [entries[badIndex]!.outRef],
        outputs: [fixtureOutput()],
        invalidVkeyWitness: true,
      });
      const id = bad.txId.toString("hex");
      expect(id).toBe(transactions[badIndex]!.id);
      const badBytes = await daBlockEnvelope({
        ...daBlock,
        transactions: transactions.map((tx) =>
          tx.id === id ? { id, tx: bad.txCbor.toString("hex") } : tx,
        ),
      });
      const badView = await decodeDaBlockView(badBytes);
      // A matching transaction ID alone cannot bind the witness. Pair the
      // original signed bytes with the changed transaction leaf.
      const mismatched = await Effect.runPromiseExit(
        replayBlockEvents({
          header: block.header,
          view: { ...view, transactions: badView.transactions },
          parent: parentLedger,
          ...FIXTURE_REPLAY_SETTINGS,
          ...block.material,
        }),
      );
      expect(blockFaultOf(mismatched)).toBe(
        "foreign transaction preimage source mismatch",
      );

      const replayed: string[] = [];
      const badExit = await Effect.runPromiseExit(
        replayBlockEvents({
          header: block.header,
          view: badView,
          parent: parentLedger,
          ...FIXTURE_REPLAY_SETTINGS,
          ...block.material,
          onReplayedEvent: ({ root }) => {
            replayed.push(root);
          },
        }),
      );
      expect(blockFaultOf(badExit)).toBe(
        "foreign normal transaction was rejected by replay",
      );
      expect(replayed).toEqual(block.roots.slice(1, badIndex + 1));
    } finally {
      probing = false;
      await probeLoop;
      server.close();
      await engine.close();
    }
    expect(probeLatencies.length).toBeGreaterThan(0);
    expect(Math.max(...probeLatencies)).toBeLessThan(250);
  }, 60_000);
});
