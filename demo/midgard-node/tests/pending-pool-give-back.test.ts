/**
 * A validation batch that fails, on a real database through the production
 * queue processor: the txs it took go back to the pending pool unjudged, so
 * a later drain accepts them. The failure is a fault of this node's Ed25519
 * verifier while the batch runs.
 */
import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { Effect, Exit } from "effect";
import { afterEach, beforeAll, expect, it, vi } from "vitest";

import { txQueueProcessorDrainOnce } from "../src/fibers/tx-queue-processor.js";
import {
  buildTransfer,
  l2Output,
  operatorFromSeed,
  type PeerNode,
  startShardNode,
  submitTx,
} from "./helpers/l2-peer-node.js";

const injected = vi.hoisted(() => ({ fault: undefined as Error | undefined }));

vi.mock(
  "../../midgard-core/node_modules/libsodium-wrappers-sumo",
  async (importOriginal) => {
    const actual = (await importOriginal<{ default: object }>()).default;
    return {
      default: new Proxy(actual, {
        get: (target, key, receiver) =>
          key === "crypto_sign_verify_detached" && injected.fault !== undefined
            ? () => {
                throw injected.fault;
              }
            : (Reflect.get(target, key, receiver) as unknown),
      }),
    };
  },
);

const operator = operatorFromSeed(generateSeedPhrase());
const user = operatorFromSeed(generateSeedPhrase());
const funding = l2Output(user, 0x31, 50_000_000n);

let lucid: Awaited<ReturnType<typeof Lucid>>;
let node: PeerNode | undefined;

beforeAll(async () => {
  lucid = await Lucid(new Emulator([]), "Custom");
});

afterEach(async () => {
  injected.fault = undefined;
  await node?.close();
  node = undefined;
});

it("gives a failed batch back to the pool, and the next drain accepts it", async () => {
  node = await startShardNode({
    operator,
    activeOperators: [operator.keyHash],
    lucid,
    config: {
      VALIDATION_RETRY_BACKOFF_BASE_MS: 1,
      VALIDATION_RETRY_BACKOFF_MAX_MS: 1,
    },
  });
  await node.seedLedger([funding]);
  const transfer = await buildTransfer(
    user,
    [funding],
    10_000_000n,
    node.config,
  );
  expect((await submitTx(node.url, transfer.txCbor)).status).toBe(202);

  injected.fault = new Error("injected verifier fault during validation");
  const failed = await node.run(Effect.exit(txQueueProcessorDrainOnce()));
  expect(Exit.isFailure(failed)).toBe(true);
  // Unjudged: still pending, with no verdict stored.
  expect(await node.admissions()).toMatchObject([
    { tx_id: transfer.txId, status: "queued", submit_source: "native" },
  ]);
  expect(await node.mempool()).toEqual([]);

  injected.fault = undefined;
  await node.drain();
  expect(await node.admissions()).toMatchObject([
    { tx_id: transfer.txId, status: "accepted", submit_source: "native" },
  ]);
});
