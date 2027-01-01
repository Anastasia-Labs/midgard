import type {
  FactStore,
  OutRef,
  StoredBlock,
  StoredTx,
  View,
} from "@al-ft/midgard-l1-follower";
import type * as SDK from "@al-ft/midgard-sdk/da";

import { AvailabilityResponderAwaitingScanError } from "../../availability/awaiting-scan-error.js";
import type { CommitteeL1Readiness } from "./l1-follower.js";
import { COMMITTEE_QUEUE_TABLE } from "./queue-table.js";
import type { CommitteeL1Retention } from "./retention-pins.js";

/**
 * A read reached a block the follower no longer retains: pruned below its
 * k-deep window with no retention pin keeping it.
 */
export class FollowerPointBeyondRetentionError extends Error {
  override readonly name = "FollowerPointBeyondRetentionError";
}

/** A block on the follower's chain: its slot, hash and height. */
export type FollowerPoint = Readonly<{
  slot: number;
  blockHash: string;
  blockNo: number;
}>;

/**
 * The canonical boundary every responder read is
 * bracketed by: the follower's view. Two boundaries are the same view
 * when their `pointId`, height and `generation` agree.
 */
export type FollowerBoundary = FollowerPoint &
  Readonly<{ pointId: string; generation: number; view: View }>;

/** A boundary a canonical read is bracketed by: a view's tip and generation. */
export type FollowerReadBoundary = FollowerPoint &
  Readonly<{ generation: number }>;

/** A point proof read at `tip`, the boundary it was read under. */
export type FollowerPointProof = Readonly<{
  point: FollowerPoint;
  tip: FollowerPoint;
}>;

export const sameBoundary = (
  a: FollowerBoundary,
  b: FollowerBoundary,
): boolean =>
  a.pointId === b.pointId &&
  a.blockNo === b.blockNo &&
  a.generation === b.generation;

const boundaryOf = (view: View): FollowerBoundary => {
  const blockHash = view.point.hash.toString("hex");
  return {
    pointId: `${view.point.slot.toString()}:${blockHash}`,
    slot: view.point.slot,
    blockHash,
    blockNo: view.height,
    generation: view.generation,
    view,
  };
};

const tipOf = (boundary: FollowerReadBoundary): FollowerPoint => ({
  slot: boundary.slot,
  blockHash: boundary.blockHash,
  blockNo: boundary.blockNo,
});

const outRef = (txHash: string, index: number): OutRef => ({
  txHash: Buffer.from(txHash, "hex"),
  index,
});

/**
 * The transaction's CBOR as it was submitted: `[body, witness set, is_valid,
 * auxiliary data]`, from the exact bytes the follower stored per block. The
 * body bytes are the block's own, so the transaction id is unchanged.
 */
export const storedTransactionCbor = (tx: StoredTx): string =>
  Buffer.concat([
    Buffer.from([0x84]),
    tx.bodyCbor,
    tx.witnessCbor,
    Buffer.from([tx.isValid ? 0xf5 : 0xf4]),
    tx.auxCbor ?? Buffer.from([0xf6]),
  ]).toString("hex");

export type CommitteeAvailabilityReadsInput = Readonly<{
  store: Pick<
    FactStore,
    | "transaction"
    | "currentView"
    | "viewValid"
    | "pointStatus"
    | "spenderOf"
    | "txSpending"
    | "txByHash"
    | "blockAtOrBeforeSlot"
  >;
  /** The follower's readiness reasons: any one holds every read. */
  readiness: () => readonly CommitteeL1Readiness[];
  /** The committee's retention pins; absent, own intents are not pinned. */
  retention?: Pick<CommitteeL1Retention, "add" | "bind">;
}>;

/**
 * The availability responder's own transactions, pinned on the follower so
 * their history outlives a downtime longer than k.
 */
export type CommitteeIntentPins = Readonly<{
  /** Pins `txHash` now: called before it is submitted. */
  add(txHash: string): Promise<void>;
  /** Binds the hashes the journal retains; the pins follow it from then on. */
  bind(retained: () => readonly string[]): void;
}>;

/** The responder reads over the follower's facts. */
export type CommitteeAvailabilityReads = Readonly<{
  /**
   * The follower's view as a boundary. Throws
   * {@link AvailabilityResponderAwaitingScanError} while the follower holds
   * the committee unready, naming its reasons.
   */
  readBoundary: () => Promise<FollowerBoundary>;
  /** Whether work built at `view` is still current. */
  viewValid: (view: View) => Promise<boolean>;
  /**
   * The block `point` on the follower's chain, read under `boundary`: null
   * when it is not on the chain, a throw when the store cannot answer
   * (beyond its retained window, or not initialized) or the view moved.
   */
  canonicalPoint: (
    point: Readonly<{ slot: number; blockHash: string }>,
    boundary: FollowerReadBoundary,
  ) => Promise<FollowerPointProof | null>;
  /**
   * The block on the follower's chain that carries the transaction which
   * put the header's node in the state queue (its first node output), read
   * under `boundary`: null when the follower holds no such node row.
   */
  landingPoint: (
    headerHash: string,
    boundary: FollowerReadBoundary,
  ) => Promise<FollowerPointProof | null>;
  intentPins: CommitteeIntentPins;
  /** The SDK's verified foreign-spend readers over stored spends and txs. */
  foreignSpend: Omit<SDK.DaAvailabilityForeignSpendReaders, "readBoundary">;
}>;

export const committeeAvailabilityReads = (
  input: CommitteeAvailabilityReadsInput,
): CommitteeAvailabilityReads => {
  const { store } = input;
  const readBoundary = async (): Promise<FollowerBoundary> => {
    const blocked = input.readiness();
    if (blocked.length > 0)
      throw new AvailabilityResponderAwaitingScanError(
        blocked.map(({ reason, detail }) => `${reason}: ${detail}`).join("; "),
      );
    const view = await store.currentView();
    if (view === null)
      throw new AvailabilityResponderAwaitingScanError(
        "the follower store is not initialized",
      );
    return boundaryOf(view);
  };
  /** Throws unless the follower's view is still exactly `boundary`. */
  const assertAt = async (boundary: FollowerReadBoundary): Promise<void> => {
    const view = await store.currentView();
    if (
      view === null ||
      view.point.slot !== boundary.slot ||
      view.point.hash.toString("hex") !== boundary.blockHash ||
      view.height !== boundary.blockNo ||
      view.generation !== boundary.generation
    )
      throw new Error("The follower's view moved during a canonical read");
  };
  /** The exact stored block at `slot`, or null. */
  const blockAt = async (slot: number): Promise<StoredBlock | null> => {
    const block = await store.blockAtOrBeforeSlot(slot);
    return block === null || block.slot !== slot ? null : block;
  };
  const pointOf = async (
    point: Readonly<{ slot: number; blockHash: string }>,
  ): Promise<FollowerPoint | null> => {
    const status = await store.pointStatus({
      slot: point.slot,
      hash: Buffer.from(point.blockHash, "hex"),
    });
    if (status.kind === "canonical")
      return {
        slot: point.slot,
        blockHash: point.blockHash,
        blockNo: status.height,
      };
    if (status.kind === "point_not_canonical") return null;
    if (status.kind === "point_beyond_retention")
      throw new FollowerPointBeyondRetentionError(
        `${status.kind}: ${status.detail}`,
      );
    throw new Error(`${status.kind}: ${status.detail}`);
  };
  return {
    readBoundary,
    viewValid: (view) => store.viewValid(view),
    canonicalPoint: async (point, boundary) => {
      await assertAt(boundary);
      const found = await pointOf(point);
      await assertAt(boundary);
      return found === null ? null : { point: found, tip: tipOf(boundary) };
    },
    landingPoint: async (headerHash, boundary) => {
      await assertAt(boundary);
      const rows = await store.transaction("read", (tx) =>
        tx.query(
          `SELECT MIN(created_slot) AS slot FROM ${COMMITTEE_QUEUE_TABLE} WHERE kind = 'node' AND header_hash = ?`,
          [headerHash],
        ),
      );
      const slot = rows[0]?.slot;
      const block =
        slot === null || slot === undefined
          ? null
          : await blockAt(Number(slot));
      const found =
        block === null
          ? null
          : await pointOf({
              slot: block.slot,
              blockHash: block.hash.toString("hex"),
            });
      await assertAt(boundary);
      return found === null ? null : { point: found, tip: tipOf(boundary) };
    },
    intentPins: {
      add: async (txHash) => {
        await input.retention?.add(txHash);
      },
      bind: (retained) => input.retention?.bind(retained),
    },
    foreignSpend: {
      fetchSpend: async (ref) => {
        const target = outRef(ref.txHash, ref.outputIndex);
        const spender = await store.spenderOf(target);
        const spend =
          spender.kind === "spent"
            ? { txHash: spender.txHash, slot: spender.slot }
            : spender.kind === "unknown"
              ? await store.txSpending(target)
              : null;
        if (spend === null) return undefined;
        const block = await blockAt(spend.slot);
        if (block === null) return undefined;
        return {
          transactionId: spend.txHash.toString("hex"),
          point: { slot: block.slot, blockHash: block.hash.toString("hex") },
        };
      },
      // The follower reads a transaction by its hash; the ancestor only
      // names the block before the spend, as the SDK's interface asks.
      fetchAncestor: async (slot) => {
        const block =
          slot > 0 ? await store.blockAtOrBeforeSlot(slot - 1) : null;
        if (block === null)
          throw new Error(`The follower holds no block before slot ${slot}`);
        return { slot: block.slot, blockHash: block.hash.toString("hex") };
      },
      readTransaction: async ({ point, txHash }) => {
        const tx = await store.txByHash(Buffer.from(txHash, "hex"));
        if (tx === null || tx.blockSlot !== point.slot) return undefined;
        const block = await blockAt(tx.blockSlot);
        if (block === null || block.hash.toString("hex") !== point.blockHash)
          return undefined;
        return {
          txHash,
          point: {
            slot: block.slot,
            blockHash: point.blockHash,
            blockNo: block.height,
          },
          cbor: storedTransactionCbor(tx),
        };
      },
    },
  };
};
