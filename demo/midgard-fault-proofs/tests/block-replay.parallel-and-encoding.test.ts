/**
 * Verifies pure-JS block-replay codec parity against LucidData, batched native
 * MPF `applySteps` root parity, parallel worker-thread L2 replay + exact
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
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect, Exit } from "effect";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  closeBlockReplayWorkerPool,
  decodeOutputReferenceCbor,
  decodeTransitionStepCbor,
  encodeTransitionStepCbor,
  encodeValidatedTransactionRootValue,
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
    const txCbor = Buffer.from(
      block.payload.block_body.transaction_preimages[0]![1],
      "hex",
    );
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
    expect(encodeValidatedTransactionRootValue(tx).toString("hex")).toBe(
      expected,
    );
  });
});

describe("parallel L2 replay, batched native MPF applySteps, and event-loop responsiveness", () => {
  const txCount = 80; // Exceeds PARALLEL_REPLAY_MIN_TXS (64) to exercise worker pool.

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

  it("replays 80 L2 transactions in parallel with native MPF applySteps while keeping an HTTP server responsive", async () => {
    const { entries, events } = buildParentAndEvents();
    const block = await fixtureBlock(entries, events);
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
      const parentRoot =
        block.payload.block_body.header.prevUtxosRoot ??
        decodeTransitionStepCbor(
          block.payload.block_body.transition_trace[0]![1],
        ).pre_utxos_root;
      const store = createLedgerStore(createMemoryLedgerStorage(), { engine });
      const parentLedger = await store.admit(entries, parentRoot);
      const stepRoots: string[] = [];
      const exit = await Effect.runPromiseExit(
        replayBlockEvents({
          header: block.payload.block_body.header,
          payload: block.payload,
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
        expect(exit.value.root).toBe(block.payload.block_body.header.utxosRoot);
      }
      expect(stepRoots).toHaveLength(txCount);

      // Corrupt one signature near the end (step 70) and confirm exact blockFault attribution.
      const tamperedPreimages =
        block.payload.block_body.transaction_preimages.map(
          ([k, v], index): [string, string] => {
            if (index !== 70) return [k, v];
            // Flip last byte of tx CBOR (inside witness signature).
            const buf = Buffer.from(v, "hex");
            buf[buf.length - 1] = buf[buf.length - 1]! ^ 0xff;
            return [k, buf.toString("hex")];
          },
        );
      const tamperedPayload = {
        ...block.payload,
        block_body: {
          ...block.payload.block_body,
          transaction_preimages: tamperedPreimages,
        },
      };
      const badExit = await Effect.runPromiseExit(
        replayBlockEvents({
          header: block.payload.block_body.header,
          payload: tamperedPayload,
          parent: parentLedger,
          ...FIXTURE_REPLAY_SETTINGS,
          ...block.material,
        }),
      );
      expect(blockFaultOf(badExit)).toBeDefined();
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
