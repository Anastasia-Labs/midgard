import { Data, type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import * as Availability from "./availability-challenge.js";
import {
  auth,
  type DaAvailabilityChallengeSnapshot,
  type DaAvailabilityDeployment,
  datum,
  fail,
  state,
  terminalDatum,
  trancheDatum,
} from "./availability-challenge-transactions.at.js";
import { authenticPool } from "./availability-challenge-transactions.build-close-da-availability-challenge-tx-program.js";
import { authenticateCarrier } from "./availability-challenge-transactions.build-open-da-availability-challenge-tx-program.js";
import {
  assertChallengedNode,
  challenged,
} from "./availability-challenge-transactions.build-publish-da-availability-chunk-tx-program.js";
import { type DaAvailabilitySnapshotUtxos } from "./availability-challenge-transactions.recover-da-availability-commitment-from-apply-tx.js";
import { CorrectionLockDatum, correctionLockUnit } from "./correction-lock.js";
import { daBondPoolUnit } from "./da-bond-pool.js";
import { StateQueueNode } from "./ledger-state.js";
import { STATE_QUEUE_NODE_ASSET_NAME_PREFIX } from "./linked-list.js";
import {
  STATE_QUEUE_ROOT_ASSET_NAME,
  type StateQueueUTxO,
} from "./state-queue.js";

/** Bind lookups to one immutable set of address reads. Keep duplicates and
 * invalid quantities distinct from an absent unit until that unit is asked for. */
export const createDaAvailabilityChallengeSnapshotReader = (
  d: DaAvailabilityDeployment,
  utxos: DaAvailabilitySnapshotUtxos,
) => {
  const indexes = new Map<readonly UTxO[], Map<string, UTxO | null>>();
  const byUnit = (
    list: readonly UTxO[],
    unit: string,
    required = false,
  ): UTxO | undefined => {
    let index = indexes.get(list);
    if (index === undefined) {
      index = new Map();
      for (const output of list) {
        for (const [name, quantity] of Object.entries(output.assets)) {
          if (quantity === 0n) continue;
          index.set(name, quantity === 1n && !index.has(name) ? output : null);
        }
      }
      indexes.set(list, index);
    }
    const match = index.get(unit);
    if (match === null || (required && match === undefined))
      fail(`Nonunique authenticated unit ${unit}`);
    return match ?? undefined;
  };
  return (headerHash: string) => snapshot(d, headerHash, utxos, byUnit);
};

export const daAvailabilityChallengeSnapshotFromUtxos = (
  d: DaAvailabilityDeployment,
  headerHash: string,
  utxos: DaAvailabilitySnapshotUtxos,
): Promise<DaAvailabilityChallengeSnapshot> =>
  createDaAvailabilityChallengeSnapshotReader(d, utxos)(headerHash);

const snapshot = async (
  d: DaAvailabilityDeployment,
  headerHash: string,
  utxos: DaAvailabilitySnapshotUtxos,
  byUnit: (
    list: readonly UTxO[],
    unit: string,
    required?: boolean,
  ) => UTxO | undefined,
): Promise<DaAvailabilityChallengeSnapshot> => {
  const policy = d.contracts.availabilityChallenge.policyId;
  const queueU = byUnit(
    utxos.stateQueueUtxos,
    d.contracts.stateQueue.policyId +
      STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
      headerHash,
  );
  const root = await state(
    byUnit(
      utxos.stateQueueUtxos,
      d.contracts.stateQueue.policyId + STATE_QUEUE_ROOT_ASSET_NAME,
      true,
    )!,
    d,
  );
  const queue = queueU ? await state(queueU, d) : undefined;
  const correctionLock = byUnit(
    utxos.correctionLockUtxos,
    correctionLockUnit(d.hubOraclePolicyId),
    true,
  )!;
  auth(correctionLock, d.contracts.correctionLock.spendingScriptAddress, [
    correctionLockUnit(d.hubOraclePolicyId),
  ]);
  const correctionLockDatum = Data.from(
    datum(correctionLock),
    CorrectionLockDatum,
  );
  const pool =
    utxos.poolUtxos === undefined
      ? undefined
      : byUnit(
          utxos.poolUtxos,
          daBondPoolUnit(d.contracts.daBondPool.policyId),
        );
  const poolDatum = pool ? authenticPool(d, pool) : undefined;
  let predecessor: StateQueueUTxO | undefined;
  let descendant: StateQueueUTxO | undefined;
  const queueNode =
    queue === undefined
      ? undefined
      : Data.castFrom(queue.datum.data, StateQueueNode);
  if (queue && queueNode) {
    if (root.datum.next !== "Empty" && root.datum.next.Key.key === headerHash) {
      predecessor = root;
    } else {
      const hint = byUnit(
        utxos.stateQueueUtxos,
        d.contracts.stateQueue.policyId +
          STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
          queueNode.header.prevHeaderHash,
      );
      if (hint !== undefined) {
        const parsedHint = await state(hint, d).catch(() => undefined);
        if (
          parsedHint &&
          parsedHint.datum.next !== "Empty" &&
          parsedHint.datum.next.Key.key === headerHash
        ) {
          predecessor = parsedHint;
        }
      }
      if (predecessor === undefined) {
        for (const candidate of utxos.stateQueueUtxos) {
          if (
            candidate.address !==
              d.contracts.stateQueue.spendingScriptAddress ||
            candidate.scriptRef != null
          )
            continue;
          const parsed = await state(candidate, d).catch(() => undefined);
          if (
            parsed &&
            parsed.datum.next !== "Empty" &&
            parsed.datum.next.Key.key === headerHash
          ) {
            predecessor = parsed;
            break;
          }
        }
      }
    }
    if (queue.datum.next !== "Empty") {
      const u = byUnit(
        utxos.stateQueueUtxos,
        d.contracts.stateQueue.policyId +
          STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
          queue.datum.next.Key.key,
        true,
      )!;
      descendant = await state(u, d);
    }
  }
  let record: UTxO | undefined,
    r: Availability.DaAvailabilityChallengeRecord | undefined,
    terminal: UTxO | undefined,
    td: Availability.DaAvailabilityTerminalAccumulatorDatum | undefined;
  const tranches: DaAvailabilityChallengeSnapshot["tranches"][number][] = [];
  if (queue && queueNode) {
    const status = queueNode.availability_challenge;
    // Only a Challenged node has a record; an unchallenged one has nothing to read.
    if (status !== null && "Challenged" in status) {
      const name = status.Challenged.challenge_asset_name;
      record = byUnit(utxos.availabilityUtxos, policy + name);
      // A locked removal legitimately outlives the burned record.
      if (!record) {
        const lock = correctionLockDatum;
        if (
          typeof lock !== "object" ||
          lock.Locked.target_header_hash !== headerHash ||
          typeof lock.Locked.correction_identity !== "object" ||
          !("AvailabilityChallenge" in lock.Locked.correction_identity) ||
          lock.Locked.correction_identity.AvailabilityChallenge
            .challenge_asset_name !== name
        )
          fail("Authenticated challenge record is missing");
      } else {
        terminal = byUnit(
          utxos.availabilityUtxos,
          policy +
            Availability.daAvailabilityTerminalAccumulatorAssetName(name),
          true,
        )!;
        r = challenged(d, record, terminal);
        if (r.commitment.header_hash !== headerHash)
          fail("Challenge record deployment/header mismatch");
        assertChallengedNode(queue, r);
        td = terminalDatum(terminal);
        if (
          td.next_tranche_index >
          BigInt(r.commitment.tranche_descriptors.length)
        )
          fail("Terminal tranche cursor exceeds commitment");
        for (
          let i = Number(td.next_tranche_index);
          i < r.commitment.tranche_descriptors.length;
          i++
        ) {
          const u = byUnit(
            utxos.availabilityUtxos,
            policy +
              Availability.daAvailabilityTrancheAssetName({
                challengeAssetName: name,
                trancheIndex: i,
              }),
            true,
          )!;
          const t = trancheDatum(u),
            tv = "Active" in t ? t.Active : t.Receipt;
          if (
            tv.header_hash !== headerHash ||
            tv.deployment_identity !== d.hubOraclePolicyId ||
            tv.descriptor.tranche_index !== BigInt(i) ||
            tv.challenger !== r.challenger ||
            ("Active" in t &&
              t.Active.response_deadline !== r.response_deadline) ||
            Data.to(
              tv.descriptor,
              Availability.DaAvailabilityTrancheDescriptor,
            ) !==
              Data.to(
                r.commitment.tranche_descriptors[i]!,
                Availability.DaAvailabilityTrancheDescriptor,
              )
          )
            fail("Tranche commitment mismatch");
          const index =
            "Active" in t
              ? t.Active.latest_carrier_output_index
              : t.Receipt.terminal_carrier_output_index;
          const carrier =
            index === null
              ? undefined
              : [
                  ...utxos.availabilityUtxos,
                  ...(utxos.carrierUtxos ?? []),
                ].find(
                  (c) =>
                    c.txHash === u.txHash && BigInt(c.outputIndex) === index,
                );
          authenticateCarrier(d, u, t, carrier);
          tranches.push({
            utxo: u,
            datum: t,
            ...(carrier ? { carrier } : {}),
          });
        }
      }
    }
  }
  return {
    headerHash,
    confirmedState: root,
    correctionLock,
    tranches,
    ...(queue ? { queue } : {}),
    ...(predecessor ? { predecessor } : {}),
    ...(descendant ? { descendant } : {}),
    ...(record ? { record } : {}),
    ...(r ? { recordDatum: r } : {}),
    ...(pool ? { pool } : {}),
    ...(poolDatum ? { poolDatum } : {}),
    ...(terminal ? { terminal } : {}),
    ...(td ? { terminalDatum: td } : {}),
  };
};

const dedupeUtxos = (lists: readonly (readonly UTxO[])[]): UTxO[] => {
  const seen = new Set<string>();
  const out: UTxO[] = [];
  for (const list of lists) {
    for (const u of list) {
      const key = `${u.txHash}#${u.outputIndex}`;
      if (seen.has(key)) continue;
      seen.add(key);
      out.push(u);
    }
  }
  return out;
};

export const fetchDaAvailabilityChallengeSnapshot = async (
  lucid: Pick<LucidEvolution, "utxosAt" | "utxosAtWithUnit">,
  d: DaAvailabilityDeployment,
  headerHash: string,
): Promise<DaAvailabilityChallengeSnapshot> => {
  const sqAddr = d.contracts.stateQueue.spendingScriptAddress;
  const sqPolicy = d.contracts.stateQueue.policyId;
  const rootUnit = sqPolicy + STATE_QUEUE_ROOT_ASSET_NAME;
  const targetUnit = sqPolicy + STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash;

  const [
    availabilityUtxos,
    rootUtxos,
    targetUtxos,
    correctionLockUtxos,
    poolUtxos,
  ] = await Promise.all([
    lucid.utxosAt(d.contracts.availabilityChallenge.spendingScriptAddress),
    lucid.utxosAtWithUnit(sqAddr, rootUnit),
    lucid.utxosAtWithUnit(sqAddr, targetUnit),
    lucid.utxosAt(d.contracts.correctionLock.spendingScriptAddress),
    lucid.utxosAt(d.contracts.daBondPool.spendingScriptAddress),
  ]);

  let predecessorUtxos: readonly UTxO[] = [];
  let descendantUtxos: readonly UTxO[] = [];
  const rootUtxo = rootUtxos.length === 1 ? rootUtxos[0] : undefined;
  const targetUtxo = targetUtxos.length === 1 ? targetUtxos[0] : undefined;
  if (rootUtxo !== undefined && targetUtxo !== undefined) {
    const [parsedRoot, parsedTarget] = await Promise.all([
      state(rootUtxo, d).catch(() => undefined),
      state(targetUtxo, d).catch(() => undefined),
    ]);
    if (parsedTarget !== undefined) {
      let prevHeaderHash: string | undefined;
      try {
        prevHeaderHash = Data.castFrom(parsedTarget.datum.data, StateQueueNode)
          .header.prevHeaderHash;
      } catch {
        prevHeaderHash = undefined;
      }
      const needPredecessor =
        prevHeaderHash !== undefined &&
        !(
          parsedRoot !== undefined &&
          parsedRoot.datum.next !== "Empty" &&
          parsedRoot.datum.next.Key.key === headerHash
        );
      const nextKey =
        parsedTarget.datum.next === "Empty"
          ? undefined
          : parsedTarget.datum.next.Key.key;
      [predecessorUtxos, descendantUtxos] = await Promise.all([
        needPredecessor
          ? lucid.utxosAtWithUnit(
              sqAddr,
              sqPolicy + STATE_QUEUE_NODE_ASSET_NAME_PREFIX + prevHeaderHash!,
            )
          : Promise.resolve([]),
        nextKey !== undefined
          ? lucid.utxosAtWithUnit(
              sqAddr,
              sqPolicy + STATE_QUEUE_NODE_ASSET_NAME_PREFIX + nextKey,
            )
          : Promise.resolve([]),
      ]);
    }
  }

  return daAvailabilityChallengeSnapshotFromUtxos(d, headerHash, {
    availabilityUtxos,
    stateQueueUtxos: dedupeUtxos([
      rootUtxos,
      targetUtxos,
      predecessorUtxos,
      descendantUtxos,
    ]),
    correctionLockUtxos,
    poolUtxos,
  });
};
