/**
 * State-queue traffic for the L1 follower's fork simulator: the
 * protocol-init tx (hub oracle, Idle CorrectionLock, queue root),
 * CommitBlockHeader appends shaped as the authenticated observation admits
 * them, DA attestations (a DAAT minted for the tail header, later burned by
 * an apply that re-outputs the node), merges of the oldest header, and
 * third-party payments to the queue and lock addresses that no side may
 * pick up.
 *
 * Every tx is a pure function of the queue it extends: the same queue on
 * another branch yields the same tx, so a rollback followed by the same
 * decision re-lands the identical tx in a different block. No Plutus
 * evaluation, signature or ledger validity is claimed.
 */
import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import type { OutRef } from "@al-ft/midgard-l1-follower";
import type {
  SimChain,
  SimOutput,
  SimTx,
  SimUtxo,
} from "@al-ft/midgard-l1-follower/testing";
import type { WatcherProjectionDeployment } from "@al-ft/midgard-replica/l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data } from "@lucid-evolution/lucid";

import { createSyntheticStateQueueHeader } from "./state-queue-observation-fixture.commit-transaction.js";

export const h28 = (byte: string): string => byte.repeat(28);

export const SIM_WATCHER_DEPLOYMENT: WatcherProjectionDeployment = {
  network: "Preprod",
  stateQueueSpend: h28("61"),
  stateQueueMint: h28("62"),
  correctionLockSpend: h28("63"),
  hubOracleMint: h28("64"),
  fraudProofSpend: h28("65"),
  fraudProofMint: h28("66"),
  availabilityChallengeSpend: h28("68"),
  availabilityChallengeMint: h28("67"),
  daBondPoolSpend: h28("69"),
};

/** The one-shot outref the protocol-init tx spends (outside every branch). */
export const SIM_HUB_ORACLE_ONE_SHOT: OutRef = {
  txHash: Buffer.concat([Buffer.of(0xef), Buffer.alloc(31, 0x01)]),
  index: 0,
};

export const outsideInput = (n: number): OutRef => {
  const txHash = Buffer.alloc(32, 0x02);
  txHash[0] = 0xef;
  txHash.writeUInt32BE(n, 28);
  return { txHash, index: 0 };
};

export const scriptAddress = (hash: string): Buffer =>
  Buffer.concat([Buffer.of(0x70), Buffer.from(hash, "hex")]);

const asset = (
  entries: readonly (readonly [string, string])[],
): ReadonlyMap<string, ReadonlyMap<string, bigint>> => {
  const map = new Map<string, Map<string, bigint>>();
  for (const [policy, name] of [...entries].sort(([a], [b]) =>
    a < b ? -1 : a > b ? 1 : 0,
  )) {
    const names = map.get(policy) ?? new Map<string, bigint>();
    names.set(name, 1n);
    map.set(policy, names);
  }
  return map;
};

export const datum = (cborHex: string): Buffer => Buffer.from(cborHex, "hex");

export const redeemer = (value: SDKStateQueue.StateQueueRedeemer) => [
  {
    purpose: "mint" as const,
    index: 0,
    data: datum(Data.to(value, SDKStateQueue.StateQueueRedeemer)),
  },
];

/** The protocol-init tx: hub oracle (0), Idle CorrectionLock (1), queue root (2). */
export const initTx = (
  deployment: WatcherProjectionDeployment = SIM_WATCHER_DEPLOYMENT,
  /** Where the root output goes (the state-queue address unless set). */
  rootAddress: Buffer = scriptAddress(deployment.stateQueueSpend),
  /** The spent one-shot (a UTxO the model ledger holds, when set). */
  oneShot: OutRef = SIM_HUB_ORACLE_ONE_SHOT,
): SimTx => {
  const { stateQueueMint: sq, hubOracleMint: hub } = deployment;
  return {
    inputs: [oneShot],
    outputs: [
      {
        address: scriptAddress(hub),
        lovelace: 2_000_000n,
        assets: asset([[hub, SDK.HUB_ORACLE_ASSET_NAME]]),
        datum: datum(Data.to(0n)),
      },
      {
        address: scriptAddress(deployment.correctionLockSpend),
        lovelace: 2_000_000n,
        assets: asset([[hub, SDK.CORRECTION_LOCK_ASSET_NAME]]),
        datum: datum(Data.to("Idle", SDK.CorrectionLockDatum)),
      },
      {
        address: rootAddress,
        lovelace: 2_000_000n,
        assets: asset([[sq, SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME]]),
        datum: datum(
          Data.to(
            SDK.nodeViewToLinkedListDatum({
              key: "Empty",
              next: "Empty",
              data: Data.castTo(
                SDK.makeGenesisConfirmedState(0n),
                SDK.ConfirmedState,
              ),
            }),
            SDK.LinkedListDatum,
          ),
        ),
      },
    ],
    mint: asset([
      [sq, SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME],
      [hub, SDK.HUB_ORACLE_ASSET_NAME],
      [hub, SDK.CORRECTION_LOCK_ASSET_NAME],
    ]),
    redeemers: redeemer({ InitV1: { output_index: 2n } }),
    nonce: 900_000,
  };
};

export type QueueState = Readonly<{
  /** Root plus nodes, live on the model chain. */
  length: number;
  /** The root, then each node in link order. */
  ordered: readonly SimUtxo[];
  tail: SimUtxo;
  tailHeaderHash: string | null;
  lock: SimUtxo;
  /** Live DAAT outputs by header hash. */
  attestations: ReadonlyMap<string, SimUtxo>;
}>;

const unitOf = (utxo: SimUtxo, policy: string): string | null => {
  const names = utxo.output.assets?.get(policy);
  return names === undefined ? null : ([...names.keys()][0] ?? null);
};

export const linkOf = (utxo: SimUtxo): string | null =>
  Data.from((utxo.output.datum as Buffer).toString("hex"), SDK.LinkedListDatum)
    .link;

/** The header hash a node utxo carries, or null for the root. */
export const headerOf = (
  utxo: SimUtxo,
  deployment: WatcherProjectionDeployment = SIM_WATCHER_DEPLOYMENT,
): string | null => {
  const unit = unitOf(utxo, deployment.stateQueueMint) as string;
  return unit === SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME
    ? null
    : unit.slice(SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX.length);
};

/** The live queue on the model chain, or null before the init tx. */
export const queueState = (
  chain: SimChain,
  deployment: WatcherProjectionDeployment = SIM_WATCHER_DEPLOYMENT,
  /** Where the init tx put the root, when not at the state-queue address. */
  rootAddress?: Buffer,
): QueueState | null => {
  const sqAddress = scriptAddress(deployment.stateQueueSpend);
  const live = chain.live();
  const queue = live.filter(
    (utxo) =>
      (utxo.output.address.equals(sqAddress) ||
        rootAddress?.equals(utxo.output.address) === true) &&
      unitOf(utxo, deployment.stateQueueMint) !== null,
  );
  const lock = live.find(
    (utxo) =>
      unitOf(utxo, deployment.hubOracleMint) === SDK.CORRECTION_LOCK_ASSET_NAME,
  );
  if (queue.length === 0 || lock === undefined) return null;
  const root = queue.find((utxo) => headerOf(utxo, deployment) === null);
  if (root === undefined) throw new Error("the model queue has no root");
  const byHeader = new Map(
    queue.flatMap((utxo) => {
      const header = headerOf(utxo, deployment);
      return header === null ? [] : [[header, utxo] as const];
    }),
  );
  const ordered: SimUtxo[] = [root];
  for (let next = linkOf(root); next !== null; ) {
    const node = byHeader.get(next);
    if (node === undefined) throw new Error("the model queue is broken");
    ordered.push(node);
    next = linkOf(node);
  }
  if (ordered.length !== queue.length)
    throw new Error("the model queue has unlinked nodes");
  const tail = ordered.at(-1) as SimUtxo;
  const attestations = new Map<string, SimUtxo>();
  return {
    length: queue.length,
    ordered,
    tail,
    tailHeaderHash: headerOf(tail, deployment),
    lock,
    attestations,
  };
};

/** The header a CommitBlockHeader append on top of `state` commits. */
export const commitHeader = (
  state: QueueState,
  fields: Partial<SDK.Header> = {},
): SDK.Header => ({
  ...createSyntheticStateQueueHeader(),
  blockSlot: BigInt(state.length),
  prevHeaderHash: state.tailHeaderHash ?? h28("00"),
  ...fields,
});

/**
 * The CommitBlockHeader append on top of `state`: continued tail (0), new
 * node (1); `funding` adds an operator input (an untracked UTxO).
 */
export const commitTx = (
  state: QueueState,
  deployment: WatcherProjectionDeployment = SIM_WATCHER_DEPLOYMENT,
  funding?: OutRef,
  /** Header fields in place of the synthetic header's. */
  headerFields?: Partial<SDK.Header>,
): SimTx => {
  const header = commitHeader(state, headerFields);
  const headerHash = computeHash28(
    Buffer.from(Data.to(header, SDK.Header), "hex"),
  ).toString("hex");
  const tailDatum = Data.from(
    (state.tail.output.datum as Buffer).toString("hex"),
    SDK.LinkedListDatum,
  );
  const node: SDK.StateQueueNode = {
    proven_fraud: null,
    header,
    block_time: header.endTime,
    da_commitment: computeHash28(Buffer.from(headerHash, "hex"))
      .toString("hex")
      .padEnd(64, "0"),
    availability_challenge: null,
  };
  const nodeUnit = `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${headerHash}`;
  const continued: SimOutput = {
    ...state.tail.output,
    datum: datum(
      Data.to({ ...tailDatum, link: headerHash }, SDK.LinkedListDatum),
    ),
  };
  return {
    inputs: [state.tail.outRef, ...(funding === undefined ? [] : [funding])],
    referenceInputs: [state.lock.outRef],
    outputs: [
      continued,
      {
        address: scriptAddress(deployment.stateQueueSpend),
        lovelace: 2_000_000n,
        assets: asset([[deployment.stateQueueMint, nodeUnit]]),
        datum: datum(
          Data.to(
            SDK.nodeViewToLinkedListDatum({
              key: { Key: { key: headerHash } },
              next: "Empty",
              data: Data.castTo(node, SDK.StateQueueNode),
            }),
            SDK.LinkedListDatum,
          ),
        ),
      },
    ],
    mint: asset([[deployment.stateQueueMint, nodeUnit]]),
    redeemers: redeemer({
      CommitBlockHeader: {
        yield_to_ref_input_index: 0n,
        new_block_output_index: 1n,
        continued_latest_block_output_index: 0n,
        operator: header.operatorVkey,
        scheduler_ref_input_index: 0n,
        active_operator_ref_input_index: 0n,
      },
    }),
    nonce: 900_001 + state.length,
  };
};

export const nonceOf = (outRef: OutRef): number =>
  960_000 + outRef.txHash.readUInt16BE(0) * 8 + outRef.index;

/** Consume a prefix and advance the confirmed root to its last header. */
export const mergeTx = (
  state: QueueState,
  deployment: WatcherProjectionDeployment = SIM_WATCHER_DEPLOYMENT,
  count = 1,
): SimTx => {
  const root = state.ordered[0]!;
  const nodes = state.ordered.slice(1, count + 1);
  const last = nodes.at(-1)!;
  const headers = nodes.map((node) => headerOf(node, deployment)!);
  const datumOf = (node: SimUtxo) =>
    Data.from(
      (node.output.datum as Buffer).toString("hex"),
      SDK.LinkedListDatum,
    );
  const rootDatum = datumOf(root);
  const lastDatum = datumOf(last);
  if (!("Root" in rootDatum.data) || !("Node" in lastDatum.data))
    throw new Error("invalid merge fixture");
  const confirmed = Data.castFrom(rootDatum.data.Root.data, SDK.ConfirmedState);
  const { header } = Data.castFrom(
    lastDatum.data.Node.data,
    SDK.StateQueueNode,
  );
  const inputs = [root.outRef, ...nodes.map((n) => n.outRef)];
  const sorted = [...inputs].sort(
    (a, b) => Buffer.compare(a.txHash, b.txHash) || a.index - b.index,
  );
  return {
    inputs,
    referenceInputs: [state.lock.outRef],
    outputs: [
      {
        ...root.output,
        datum: datum(
          Data.to(
            {
              data: {
                Root: {
                  data: Data.castTo(
                    {
                      ...confirmed,
                      headerHash: headers.at(-1)!,
                      prevHeaderHash: header.prevHeaderHash,
                      utxoRoot: header.utxosRoot,
                      endTime: header.endTime,
                      protocolVersion: 1n,
                    },
                    SDK.ConfirmedState,
                  ),
                },
              },
              link: linkOf(last),
            },
            SDK.LinkedListDatum,
          ),
        ),
      },
    ],
    mint: new Map([
      [
        deployment.stateQueueMint,
        new Map(
          headers.map((hash) => [
            `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${hash}`,
            -1n,
          ]),
        ),
      ],
    ]),
    redeemers: redeemer({
      MergeToConfirmedStateV1: {
        yield_to_ref_input_index: 0n,
        header_input_indices: Buffer.from(
          nodes.map((n) => sorted.indexOf(n.outRef)),
        ).toString("hex"),
        confirmed_state_input_index: BigInt(sorted.indexOf(root.outRef)),
        confirmed_state_output_index: 0n,
        mmr_append_witness: null,
        fee_credits: [],
      },
    }),
    nonce: nonceOf(last.outRef) + 2,
  };
};
