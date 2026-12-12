import {
  type Credential,
  credentialToAddress,
  Data,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  ConfirmedState,
  CorrectionLockDatum,
  correctionLockUnit,
  EMPTY_MERKLE_TREE_ROOT,
  type Header,
  LinkedListDatum,
  MMR_EMPTY_ROOT,
  STATE_QUEUE_NODE_ASSET_NAME_PREFIX,
  StateQueueNode,
} from "../src/layers/core.js";
import {
  createDaAvailabilityChallengeSnapshotReader,
  type DaAvailabilityDeployment,
  DaBondPoolDatum,
  daBondPoolUnit,
  fetchDaAvailabilityChallengeSnapshot,
} from "../src/layers/da.js";
import {
  fetchStateQueueTailTargetedProgram,
  STATE_QUEUE_ROOT_ASSET_NAME,
  stateQueueHeaderHash,
  walkStateQueueToTailFromNode,
} from "../src/layers/state-queue.js";

const SQ_POLICY = "11".repeat(28);
const HUB_ORACLE_POLICY = "22".repeat(28);
const AVAIL_POLICY = "33".repeat(28);
const POOL_POLICY = "44".repeat(28);
const LOCK_HASH = "55".repeat(28);
const SQ_ADDRESS = credentialToAddress("Preprod", {
  type: "Script",
  hash: SQ_POLICY,
});
const LOCK_ADDRESS = credentialToAddress("Preprod", {
  type: "Script",
  hash: LOCK_HASH,
});
const AVAIL_ADDRESS = credentialToAddress("Preprod", {
  type: "Script",
  hash: AVAIL_POLICY,
});
const POOL_ADDRESS = credentialToAddress("Preprod", {
  type: "Script",
  hash: POOL_POLICY,
});
const GENESIS_HASH = "00".repeat(28);

const hex28 = (n: number): string => n.toString(16).padStart(56, "0");
const hex32 = (n: number): string => n.toString(16).padStart(64, "0");

const makeHeader = (index: number, prevHeaderHash: string): Header => ({
  prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
  utxosRoot: hex32(index),
  withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
  forcedTransactionsRoot: EMPTY_MERKLE_TREE_ROOT,
  transactionsRoot: EMPTY_MERKLE_TREE_ROOT,
  depositsRoot: EMPTY_MERKLE_TREE_ROOT,
  transitionTraceRoot: EMPTY_MERKLE_TREE_ROOT,
  eventToStepRoot: EMPTY_MERKLE_TREE_ROOT,
  validationTracesRoot: EMPTY_MERKLE_TREE_ROOT,
  withdrawalCount: 0n,
  forcedTransactionCount: 0n,
  l2TransactionCount: 0n,
  depositCount: 0n,
  totalEventCount: 0n,
  transitionStepCount: 0n,
  validationTraceCount: 0n,
  startTime: BigInt(index * 20_000),
  endTime: BigInt((index + 1) * 20_000),
  blockSlot: BigInt(index * 20),
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  totalFees: 0n,
  prevHeaderHash,
  operatorVkey: "ab".repeat(28),
  protocolVersion: 1n,
});

const makeNodeUtxo = (
  index: number,
  header: Header,
  headerHash: string,
  nextHeaderHash: string | null,
): UTxO => ({
  txHash: hex32(index),
  outputIndex: 0,
  address: SQ_ADDRESS,
  assets: {
    lovelace: 2_000_000n,
    [SQ_POLICY + STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash]: 1n,
  },
  datum: Data.to(
    {
      data: {
        Node: {
          data: Data.castTo(
            {
              header,
              block_time: header.endTime,
              da_commitment: hex32(index + 1_000_000),
              availability_challenge: null,
              proven_fraud: null,
            },
            StateQueueNode,
          ),
        },
      },
      link: nextHeaderHash,
    },
    LinkedListDatum,
  ),
});

describe("30,000-UTxO StateQueue targeted lookups", () => {
  it("resolves availability challenge snapshots and tail walks in exact O(1)/O(descendants) unit lookups without calling utxosAt(stateQueueAddress)", async () => {
    // Represent a 30,000-block StateQueue (7-day maturity scale at 1 block / 20s)
    // backed by an O(1) unit-indexed store (matching Kupo/Blockfrost/follower).
    const QUEUE_LEN = 30_000;
    const byUnit = new Map<string, UTxO>();

    // Materialize genuine linked headers around the boundaries we exercise
    // (head: 1..3, interior near tail: 29_989..30_000) and lightweight synthetic
    // UTxO entries for the remaining 29,985 UTxOs so the store genuinely holds
    // 30,001 StateQueue UTxOs.
    const realIndices = new Set<number>([1, 2, 3]);
    for (let i = QUEUE_LEN - 11; i <= QUEUE_LEN; i += 1) {
      realIndices.add(i);
    }

    const headerHashes = new Array<string>(QUEUE_LEN + 1);
    headerHashes[0] = GENESIS_HASH;
    const realHeaders = new Map<number, Header>();

    for (let i = 1; i <= QUEUE_LEN; i += 1) {
      if (realIndices.has(i)) {
        const header = makeHeader(i, headerHashes[i - 1]!);
        realHeaders.set(i, header);
        headerHashes[i] = stateQueueHeaderHash(header);
      } else {
        headerHashes[i] = hex28(i);
      }
    }

    const rootUnit = SQ_POLICY + STATE_QUEUE_ROOT_ASSET_NAME;
    const rootUtxo: UTxO = {
      txHash: hex32(0),
      outputIndex: 0,
      address: SQ_ADDRESS,
      assets: { lovelace: 3_000_000n, [rootUnit]: 1n },
      datum: Data.to(
        {
          data: {
            Root: {
              data: Data.castTo(
                {
                  headerHash: GENESIS_HASH,
                  prevHeaderHash: GENESIS_HASH,
                  utxoRoot: EMPTY_MERKLE_TREE_ROOT,
                  startTime: 0n,
                  endTime: 0n,
                  protocolVersion: 1n,
                  eventBlocksCount: 0n,
                  mmrRoot: MMR_EMPTY_ROOT,
                },
                ConfirmedState,
              ),
            },
          },
          link: headerHashes[1]!,
        },
        LinkedListDatum,
      ),
    };
    byUnit.set(rootUnit, rootUtxo);

    for (let i = 1; i <= QUEUE_LEN; i += 1) {
      const hash = headerHashes[i]!;
      const unit = SQ_POLICY + STATE_QUEUE_NODE_ASSET_NAME_PREFIX + hash;
      const next = i < QUEUE_LEN ? headerHashes[i + 1]! : null;
      const realHeader = realHeaders.get(i);
      if (realHeader !== undefined) {
        byUnit.set(unit, makeNodeUtxo(i, realHeader, hash, next));
      } else {
        byUnit.set(unit, {
          txHash: hex32(i),
          outputIndex: 0,
          address: SQ_ADDRESS,
          assets: { lovelace: 2_000_000n, [unit]: 1n },
        });
      }
    }
    expect(byUnit.size).toBe(QUEUE_LEN + 1);

    const lockUtxo: UTxO = {
      txHash: "aa".repeat(32),
      outputIndex: 0,
      address: LOCK_ADDRESS,
      assets: {
        lovelace: 2_000_000n,
        [correctionLockUnit(HUB_ORACLE_POLICY)]: 1n,
      },
      datum: Data.to("Idle", CorrectionLockDatum),
    };
    const poolUtxo: UTxO = {
      txHash: "bb".repeat(32),
      outputIndex: 0,
      address: POOL_ADDRESS,
      assets: { lovelace: 50_000_000n, [daBondPoolUnit(POOL_POLICY)]: 1n },
      datum: Data.to("Bonded", DaBondPoolDatum),
    };

    let stateQueueFullScans = 0;
    let stateQueueUnitLookups = 0;
    const lucidStub = {
      utxosAt: async (address: string | Credential): Promise<UTxO[]> => {
        if (address === SQ_ADDRESS) {
          stateQueueFullScans += 1;
          throw new Error("Forbidden full utxosAt(stateQueueAddress) scan!");
        }
        if (address === LOCK_ADDRESS) return [lockUtxo];
        if (address === POOL_ADDRESS) return [poolUtxo];
        if (address === AVAIL_ADDRESS) return [];
        return [];
      },
      utxosAtWithUnit: async (
        address: string | Credential,
        unit: string,
      ): Promise<UTxO[]> => {
        if (address === SQ_ADDRESS) {
          stateQueueUnitLookups += 1;
          const hit = byUnit.get(unit);
          return hit === undefined ? [] : [hit];
        }
        return [];
      },
    };

    const deployment = {
      hubOraclePolicyId: HUB_ORACLE_POLICY,
      contracts: {
        stateQueue: {
          spendingScriptAddress: SQ_ADDRESS,
          policyId: SQ_POLICY,
        },
        correctionLock: { spendingScriptAddress: LOCK_ADDRESS },
        availabilityChallenge: {
          spendingScriptAddress: AVAIL_ADDRESS,
          policyId: AVAIL_POLICY,
        },
        daBondPool: {
          spendingScriptAddress: POOL_ADDRESS,
          policyId: POOL_POLICY,
        },
      },
    } as unknown as DaAvailabilityDeployment;

    // 1. Interior header near tail (index 29,990 -> 10 descendants to tail 30,000).
    const targetHash = headerHashes[29_990]!;
    stateQueueUnitLookups = 0;
    const snapInterior = await fetchDaAvailabilityChallengeSnapshot(
      lucidStub,
      deployment,
      targetHash,
    );

    expect(stateQueueFullScans).toBe(0);
    expect(stateQueueUnitLookups).toBe(4); // root, target, predecessor, descendant
    expect(snapInterior.queue?.datum.key).toEqual({
      Key: { key: targetHash },
    });
    expect(snapInterior.predecessor?.datum.key).toEqual({
      Key: { key: headerHashes[29_989]! },
    });
    expect(snapInterior.descendant?.datum.key).toEqual({
      Key: { key: headerHashes[29_991]! },
    });

    // 2. Tail walk from index 29,990 -> reaches block 30,000 (11 nodes inclusive, skips already-known descendant).
    stateQueueUnitLookups = 0;
    const walk = await walkStateQueueToTailFromNode(
      lucidStub,
      { stateQueueAddress: SQ_ADDRESS, stateQueuePolicyId: SQ_POLICY },
      snapInterior.queue!,
      snapInterior.descendant,
    );

    expect(stateQueueFullScans).toBe(0);
    expect(walk.nodesFromStartToTail).toBe(11);
    expect(walk.tail.datum.key).toEqual({
      Key: { key: headerHashes[QUEUE_LEN]! },
    });
    // Descendant 29,991 came from snapshot, so only 29,992..30,000 (9 lookups) were fetched!
    expect(stateQueueUnitLookups).toBe(9);

    // 3. Head header (index 1 -> predecessor is confirmed root, only 3 lookups!).
    stateQueueUnitLookups = 0;
    const snapHead = await fetchDaAvailabilityChallengeSnapshot(
      lucidStub,
      deployment,
      headerHashes[1]!,
    );
    expect(stateQueueFullScans).toBe(0);
    expect(stateQueueUnitLookups).toBe(3); // root, head, descendant
    expect(snapHead.predecessor?.utxo.txHash).toBe(rootUtxo.txHash);
    expect(snapHead.descendant?.datum.key).toEqual({
      Key: { key: headerHashes[2]! },
    });

    // The follower authenticated this ordered prefix at finality.
    // Only its last node and a new live suffix should be fetched.
    const finalized = headerHashes
      .slice(1, QUEUE_LEN - 1)
      .map((headerHash) => ({ headerHash }));
    stateQueueUnitLookups = 0;
    const live = await walkStateQueueToTailFromNode(
      lucidStub,
      { stateQueueAddress: SQ_ADDRESS, stateQueuePolicyId: SQ_POLICY },
      snapHead.queue!,
      snapHead.descendant,
      finalized,
    );
    expect(live.nodesFromStartToTail).toBe(QUEUE_LEN);
    expect(live.tail.datum.key).toEqual({
      Key: { key: headerHashes[QUEUE_LEN]! },
    });
    expect(stateQueueUnitLookups).toBe(3);

    // 4. Tail header (index 30,000 -> descendant undefined, walk does 0 lookups!).
    stateQueueUnitLookups = 0;
    const snapTail = await fetchDaAvailabilityChallengeSnapshot(
      lucidStub,
      deployment,
      headerHashes[QUEUE_LEN]!,
    );
    expect(stateQueueFullScans).toBe(0);
    expect(stateQueueUnitLookups).toBe(3); // root, tail, predecessor
    expect(snapTail.descendant).toBeUndefined();

    stateQueueUnitLookups = 0;
    // The watcher's follower returns all UTxOs at one release point.
    // Check cumulative work across all snapshots, including unneeded rows.
    let assetReads = 0;
    const rows = [...byUnit.values()].map((row) => ({
      ...row,
      get assets() {
        assetReads += 1;
        return row.assets;
      },
    }));
    const captured = {
      availabilityUtxos: [],
      stateQueueUtxos: rows,
      correctionLockUtxos: [lockUtxo],
      poolUtxos: [poolUtxo],
    };
    const read = createDaAvailabilityChallengeSnapshotReader(
      deployment,
      captured,
    );
    const snapshots = await Promise.all(
      [headerHashes[1]!, targetHash, headerHashes[QUEUE_LEN]!].map((hash) =>
        read(hash),
      ),
    );
    expect(assetReads).toBeLessThan(QUEUE_LEN + 128);
    expect(snapshots).toEqual([snapHead, snapInterior, snapTail]);
    for (const invalid of [
      [rootUtxo, { ...rootUtxo, outputIndex: 1 }],
      [{ ...rootUtxo, assets: { ...rootUtxo.assets, [rootUnit]: 2n } }],
    ]) {
      const malformed = createDaAvailabilityChallengeSnapshotReader(
        deployment,
        {
          ...captured,
          stateQueueUtxos: invalid,
        },
      );
      await expect(malformed(targetHash)).rejects.toThrow(
        "Nonunique authenticated unit",
      );
    }

    // A bad prevHeaderHash hint still resolves via the authenticated links.
    const badHint = makeHeader(2, hex28(999));
    const badHintHash = stateQueueHeaderHash(badHint);
    const linked = createDaAvailabilityChallengeSnapshotReader(deployment, {
      ...captured,
      stateQueueUtxos: [
        rootUtxo,
        makeNodeUtxo(1, realHeaders.get(1)!, headerHashes[1]!, badHintHash),
        makeNodeUtxo(2, badHint, badHintHash, null),
      ],
    });
    expect((await linked(badHintHash)).predecessor?.datum.key).toEqual({
      Key: { key: headerHashes[1]! },
    });

    const tailWalk = await walkStateQueueToTailFromNode(
      lucidStub,
      { stateQueueAddress: SQ_ADDRESS, stateQueuePolicyId: SQ_POLICY },
      snapTail.queue!,
      snapTail.descendant,
    );
    expect(stateQueueUnitLookups).toBe(0);
    expect(tailWalk.nodesFromStartToTail).toBe(1);
    expect(tailWalk.tail.utxo.txHash).toBe(snapTail.queue!.utxo.txHash);
  });

  it("resolves state-queue tail via fetchStateQueueTailTargetedProgram using exact utxosAtWithUnit lookups and zero full scans", async () => {
    const emptyRootUnit = SQ_POLICY + STATE_QUEUE_ROOT_ASSET_NAME;
    const emptyRootUtxo: UTxO = {
      txHash: hex32(0),
      outputIndex: 0,
      address: SQ_ADDRESS,
      assets: { lovelace: 3_000_000n, [emptyRootUnit]: 1n },
      datum: Data.to(
        {
          data: {
            Root: {
              data: Data.castTo(
                {
                  headerHash: GENESIS_HASH,
                  prevHeaderHash: GENESIS_HASH,
                  utxoRoot: EMPTY_MERKLE_TREE_ROOT,
                  startTime: 0n,
                  endTime: 0n,
                  protocolVersion: 1n,
                  eventBlocksCount: 0n,
                  mmrRoot: MMR_EMPTY_ROOT,
                },
                ConfirmedState,
              ),
            },
          },
          link: null,
        },
        LinkedListDatum,
      ),
    };

    let unitLookups = 0;
    const emptyStub = {
      utxosAtWithUnit: async (
        address: string | Credential,
        unit: string,
      ): Promise<UTxO[]> => {
        expect(address).toBe(SQ_ADDRESS);
        unitLookups += 1;
        return unit === emptyRootUnit ? [emptyRootUtxo] : [];
      },
    };
    const emptyTail = await Effect.runPromise(
      fetchStateQueueTailTargetedProgram(emptyStub, {
        stateQueueAddress: SQ_ADDRESS,
        stateQueuePolicyId: SQ_POLICY,
      }),
    );
    expect(unitLookups).toBe(1);
    expect(emptyTail.datum.key).toBe("Empty");
    expect(emptyTail.utxo.txHash).toBe(emptyRootUtxo.txHash);
  });
});
