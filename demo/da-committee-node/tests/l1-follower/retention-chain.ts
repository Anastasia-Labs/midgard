import { existsSync } from "node:fs";

import { daBlobId } from "@al-ft/midgard-core/da-blob";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type {
  PruneHook,
  PruneResult,
  SqlRow,
  SqlTx,
} from "@al-ft/midgard-l1-follower";
import type { SimOutput } from "@al-ft/midgard-l1-follower/testing";

import { blockRetention } from "../../src/l1/block-retention.js";
import { storePath } from "../helpers/held-blocks.js";
import {
  type LandingBlobs,
  type LandingHeader,
  openLandingChain,
} from "./landing-chain.js";

/** The two retention periods and the slot length they are counted in. */
export type RetentionPeriods = Readonly<{
  retentionDays: number;
  maturityMs: number;
  slotLength: number;
}>;

/** Periods no block of a simulated chain outlives: one day of 1 s slots. */
export const LONG_PERIODS: RetentionPeriods = {
  retentionDays: 1,
  maturityMs: 3_600_000,
  slotLength: 1_000,
};

/**
 * 1.5 maturity periods of 20 s, 30 s in 1 s slots, the longer period: a
 * block is past the horizon 31 slots below the boundary.
 */
export const SHORT_PERIODS: RetentionPeriods = {
  retentionDays: 0,
  maturityMs: 20_000,
  slotLength: 1_000,
};

/** How many slots below the boundary a block passes the horizon at. */
export const SHORT_HORIZON_SLOTS = 31;

export type RetentionChainOptions = Readonly<{
  periods?: RetentionPeriods;
  isNamed?: (blobId: Buffer) => boolean;
  /** The blob store the hook deletes files with; the member's by default. */
  hookBlobs?: (blobs: LandingBlobs) => DaBlobStore;
  /** The hook the follower runs, around the member's retention hook. */
  wrap?: (hook: PruneHook & { kind: "retention" }) => PruneHook;
}>;

/** Where a held block stands. */
export type BlockState = "gone" | "unsettled" | "landed";

/**
 * `tx` with `before` called ahead of each statement with its number from 1,
 * and `after` with the rows it returned.
 */
export const watchedTx = (
  tx: SqlTx,
  before: (statement: number) => void,
  after: (rows: readonly SqlRow[]) => void = () => undefined,
): SqlTx => {
  let statements = 0;
  return {
    query: async (sql, params) => {
      statements += 1;
      before(statements);
      const rows = await tx.query(sql, params);
      after(rows);
      return rows;
    },
    exec: (sql) => {
      statements += 1;
      before(statements);
      return tx.exec(sql);
    },
  };
};

/**
 * A member on the simulated chain whose follower runs its block retention:
 * `openLandingChain` with the retention hook and floor, and reads of where
 * each held block and blob file stands.
 */
export const openRetentionChain = async (
  options: RetentionChainOptions = {},
) => {
  const periods = options.periods ?? LONG_PERIODS;
  const member = await openLandingChain({
    retention: (blobs) => {
      const retention = blockRetention({
        blobs: options.hookBlobs?.(blobs) ?? blobs.store,
        isNamed: options.isNamed ?? (() => false),
        slotTime: async () => ({ slotLength: periods.slotLength }),
        retentionDays: periods.retentionDays,
        maturityMs: periods.maturityMs,
      });
      const hook = retention.hook;
      if (hook.kind !== "retention") throw new Error("not a retention hook");
      return { hook: options.wrap?.(hook) ?? hook, floor: retention.floor };
    },
  });

  let inserted = 0;

  /** Lands `count` empty blocks with a prune step after each; the last step. */
  const advance = async (count: number): Promise<PruneResult> => {
    let last: PruneResult | undefined;
    for (let block = 0; block < count; block += 1) {
      await member.forward([]);
      last = await member.prune();
    }
    if (last === undefined) throw new Error("advance by no block");
    return last;
  };

  return {
    ...member,
    advance,
    /**
     * Lands one block whose one tx creates `outputs`; returns its slot and
     * the outputs' refs.
     */
    land: async (outputs: readonly SimOutput[]) => {
      const { slot, txHashes } = await member.forwardTxs([
        {
          inputs: [member.chain.outsideInput()],
          outputs,
          nonce: member.chain.nonce(),
        },
      ]);
      const [txHash] = txHashes;
      if (txHash === undefined) throw new Error("no tx landed");
      return { slot, refs: outputs.map((_, index) => ({ txHash, index })) };
    },
    /** Lands `count` empty blocks with no prune step. */
    forwardEmpty: async (count: number): Promise<void> => {
      for (let block = 0; block < count; block += 1) await member.forward([]);
    },
    /** Where the block of `header` stands. */
    block: async (header: LandingHeader): Promise<BlockState> => {
      const { rows } = await member.pool.query<{ landed: boolean }>(
        "SELECT landed FROM committee_blocks WHERE header_hash = $1",
        [Buffer.from(header.headerHash, "hex")],
      );
      const row = rows[0];
      return row === undefined ? "gone" : row.landed ? "landed" : "unsettled";
    },
    /** How many blob-list rows name the blob of `header`. */
    blobRows: async (header: LandingHeader): Promise<number> => {
      const { rows } = await member.pool.query<{ n: number }>(
        "SELECT count(*)::int AS n FROM committee_block_blobs WHERE blob_id = $1",
        [daBlobId(header.blob)],
      );
      return rows[0]?.n ?? 0;
    },
    /** Whether the store holds the file of the blob of `header`. */
    file: (header: LandingHeader): boolean =>
      existsSync(storePath(member.blobs.root, daBlobId(header.blob))),
    /**
     * Inserts blocks with no blobs and no queue rows, one per slot of
     * `slots`, each under a header hash of its own.
     */
    insertBlocks: async (
      slots: readonly number[],
      landed: boolean,
    ): Promise<void> => {
      await member.pool.query(
        `INSERT INTO committee_blocks (header_hash, header, commitment, block_slot, landed)
         SELECT decode(lpad(to_hex($2::bigint + n), 56, '0'), 'hex'), '\\x00', '\\x00', s, $3
           FROM unnest($1::bigint[]) WITH ORDINALITY AS u (s, n)`,
        [slots, inserted, landed],
      );
      inserted += slots.length;
    },
    /** How many block rows the member holds. */
    blockCount: async (): Promise<number> => {
      const { rows } = await member.pool.query<{ n: number }>(
        "SELECT count(*)::int AS n FROM committee_blocks",
      );
      return rows[0]?.n ?? 0;
    },
  };
};
