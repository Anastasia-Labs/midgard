/** A chain of committed blocks that each spend one passing-script seed, for
 * the replayed ledger's tests: every block replays over its parent's ledger
 * and opens its own `utxos_root`, so each has a distinct ledger. The chain
 * starts above a ledger that holds every seed (`base`), as the ledger after a
 * block no fixture header names. */
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  type DaBlock,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { Effect } from "effect";

import { type LedgerEntry } from "../../src/ledger-at.js";
import {
  LedgerNotRetained,
  type LedgerStore,
} from "../../src/ledger-store/index.js";
import type { ReplayedLedgerSource } from "../../src/replayed-ledger.js";
import { oracleLedgerRoot } from "../support/ledger-root-oracle.js";
import {
  depositSeed,
  plutusExecutionBlockFixture,
  scriptCredential,
} from "./plutus-execution-block-fixture.js";

export type ReplayedLedgerChainBlock = Readonly<{
  headerHash: string;
  header: SDK.Header;
  block: DaBlock;
  /** The block's retained-DA payload envelope. */
  payloadEnvelopeCbor: Buffer;
  view: SDKDa.DaBlockView;
  /** The ledger after the block. */
  entries: readonly LedgerEntry[];
}>;

/** Whether `store` still holds the ledger at `root`. */
export const readable = (store: LedgerStore, root: string) =>
  store.at(root).then(
    () => true,
    (error: unknown) => {
      if (error instanceof LedgerNotRetained) return false;
      throw error;
    },
  );

/** The header hash the first block names as its parent. */
export const REPLAYED_LEDGER_CHAIN_PARENT = "11".repeat(28);

const FIRST_SEED_BYTE = 0x30;

const seedOf = (byte: number) => depositSeed(byte, scriptCredential("passing"));

/**
 * `length` blocks in order, each above the one before it, and `forks`: for
 * each index `i` given, one more block above block `i - 1` (the base for 0)
 * that spends another seed than block `i`, so it commits another root.
 */
export const replayedLedgerChain = async (
  length: number,
  forks: readonly number[] = [],
) => {
  const bytes = Array.from(
    { length: length + forks.length },
    (_, index) => FIRST_SEED_BYTE + index,
  );
  const base: readonly LedgerEntry[] = bytes.map(seedOf);
  const build = async (
    seedByte: number,
    parent: { headerHash: string; entries: readonly LedgerEntry[] },
  ): Promise<ReplayedLedgerChainBlock> => {
    const fixture = await plutusExecutionBlockFixture("passing", {
      seedByte,
      predecessorEntries: parent.entries,
      header: { prevHeaderHash: parent.headerHash },
    });
    return {
      headerHash: fixture.evidence.headerHash,
      header: fixture.block.header,
      block: fixture.block,
      payloadEnvelopeCbor: fixture.payloadEnvelopeCbor,
      view: fixture.view,
      entries: fixture.postEntries,
    };
  };
  const blocks: ReplayedLedgerChainBlock[] = [];
  let parent = { headerHash: REPLAYED_LEDGER_CHAIN_PARENT, entries: base };
  for (let index = 0; index < length; index += 1) {
    const block = await build(bytes[index]!, parent);
    blocks.push(block);
    parent = block;
  }
  const forked: ReplayedLedgerChainBlock[] = [];
  for (const [offset, index] of forks.entries()) {
    const below =
      index === 0
        ? { headerHash: REPLAYED_LEDGER_CHAIN_PARENT, entries: base }
        : blocks[index - 1]!;
    forked.push(await build(bytes[length + offset]!, below));
  }
  return {
    base,
    baseRoot: await oracleLedgerRoot(base),
    blocks,
    forks: forked,
  };
};

/**
 * `block` committed under a header that differs in `fields`: the same
 * events under another header hash. With another `utxosRoot` it is a block
 * whose events do not replay to the root it commits; with another
 * `prevHeaderHash` it is the same block above another parent. `entries`
 * stays what its events replay to.
 */
export const replayedLedgerChainBlockWith = async (
  block: ReplayedLedgerChainBlock,
  fields: Partial<Pick<SDK.Header, "utxosRoot" | "prevHeaderHash">>,
): Promise<ReplayedLedgerChainBlock> => {
  const header: SDK.Header = { ...block.header, ...fields };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const changed: DaBlock = { ...block.block, header };
  const payloadEnvelopeCbor = await daBlockEnvelope(changed);
  return {
    ...block,
    headerHash,
    header,
    block: changed,
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
  };
};

/**
 * A source serving `blocks`' headers and payloads, recording each payload
 * request in `asked`; `serves` decides whether a payload is served (a payload
 * not served is not retained yet).
 */
export const replayedLedgerChainSource = (
  blocks: readonly ReplayedLedgerChainBlock[],
  options: Readonly<{
    asked?: string[];
    serves?: (headerHash: string) => boolean;
    onRequest?: (headerHash: string) => void | Promise<void>;
  }> = {},
): ReplayedLedgerSource => {
  const byHash = new Map(blocks.map((block) => [block.headerHash, block]));
  return {
    protocolFees: async () => ({
      minFeeA: 0n,
      minFeeB: 0n,
      l1SlotConfig: { zeroTime: 0, zeroSlot: 0, slotLength: 1000 },
    }),
    headerAt: async (headerHash) => byHash.get(headerHash)?.header,
    payloadAt: async (headerHash) => {
      options.asked?.push(headerHash);
      await options.onRequest?.(headerHash);
      if (options.serves !== undefined && !options.serves(headerHash))
        return undefined;
      const block = byHash.get(headerHash);
      return block === undefined
        ? undefined
        : await SDKDa.decodeDaBlockView(block.payloadEnvelopeCbor);
    },
    // The blocks carry only an L2 transaction.
    materialFor: async ({ header }) => ({
      blockTimeMs: Number(header.endTime),
      replayUserEvent: () => Effect.die("the block has no user event"),
      verifyForcedSource: () => Effect.die("the block has no forced order"),
    }),
  };
};
