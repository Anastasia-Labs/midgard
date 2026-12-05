import { createHash } from "node:crypto";

import type { OutRef } from "@al-ft/midgard-l1-follower";
import type { SimTx } from "@al-ft/midgard-l1-follower/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data } from "@lucid-evolution/lucid";
import type {
  WatcherObservationAuthority,
  WatcherProjectionDeployment,
} from "mg-challenger/replayed-ledger";

import {
  buildCanonicalDoubleSpendBlock,
  type CanonicalFaultMaterial,
  h28,
  h32,
} from "./e2e-state-correction-runner.recovery-fault-block.js";

export { buildCanonicalDoubleSpendBlock, h28, h32 };
export type { CanonicalFaultMaterial };

export const scriptAddress = (hashHex: string): Buffer =>
  Buffer.concat([Buffer.of(0x70), Buffer.from(hashHex, "hex")]);

const assetMap = (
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

export type SimEventScripts = Readonly<{
  deposit: string;
  withdrawal: string;
  txOrder: string;
  depositHistoryData: string;
  withdrawalHistoryData: string;
}>;

export const makeSimProjectionDeployment = (
  hubOraclePolicyId: string,
): {
  readonly deployment: WatcherProjectionDeployment;
  readonly authority: WatcherObservationAuthority;
  readonly eventScripts: SimEventScripts;
} => {
  const eventScripts: SimEventScripts = {
    deposit: h28(0x70),
    withdrawal: h28(0x71),
    txOrder: h28(0x72),
    depositHistoryData: h28(0x73),
    withdrawalHistoryData: h28(0x74),
  };
  const deployment: WatcherProjectionDeployment = {
    network: "Preprod",
    stateQueueSpend: h28(0x61),
    stateQueueMint: h28(0x62),
    correctionLockSpend: h28(0x63),
    hubOracleMint: hubOraclePolicyId,
    fraudProofSpend: h28(0x65),
    fraudProofMint: h28(0x66),
    availabilityChallengeSpend: h28(0x68),
    availabilityChallengeMint: h28(0x67),
    daBondPoolSpend: h28(0x69),
    followedScripts: Object.values(eventScripts),
  };
  const authority: WatcherObservationAuthority = {
    authorityDigest: createHash("sha256")
      .update(JSON.stringify(deployment))
      .digest("hex"),
    protocolScriptHashes: {
      hubOracleMint: deployment.hubOracleMint,
      stateQueueSpend: deployment.stateQueueSpend,
      stateQueueMint: deployment.stateQueueMint,
      correctionLockSpend: deployment.correctionLockSpend,
      fraudProofSpend: deployment.fraudProofSpend,
      fraudProofMint: deployment.fraudProofMint,
      referenceScriptAuthMint: h28(0x6a),
      daVerifierWithdraw: h28(0x6b),
      availabilityChallengeSpend: deployment.availabilityChallengeSpend!,
      availabilityChallengeMint: deployment.availabilityChallengeMint!,
      daBondPoolSpend: deployment.daBondPoolSpend!,
    },
  };
  return { deployment, authority, eventScripts };
};

export const ONE_SHOT: OutRef = {
  txHash: Buffer.concat([Buffer.of(0xef), Buffer.alloc(31, 0x01)]),
  index: 0,
};

const scriptAddrData = (hash: string): SDK.AddressData => ({
  paymentCredential: { ScriptCredential: [hash] },
  stakeCredential: null,
});

const encodeSimInitRedeemer = (ctx: {
  readonly rootOutputIndex: bigint;
}): Buffer =>
  Buffer.from(
    Data.to(
      { InitV1: { output_index: ctx.rootOutputIndex } },
      SDKStateQueue.StateQueueRedeemer,
    ),
    "hex",
  );

const encodeSimCommitRedeemer = (
  ctx: Readonly<
    Record<
      | "yieldToRefInputIndex"
      | "newBlockOutputIndex"
      | "continuedLatestBlockOutputIndex"
      | "schedulerRefInputIndex"
      | "activeOperatorsInputIndex"
      | "activeOperatorsRedeemerIndex",
      bigint
    >
  >,
  operator: string,
): Buffer =>
  Buffer.from(
    Data.to(
      {
        CommitBlockHeader: {
          yield_to_ref_input_index: ctx.yieldToRefInputIndex,
          new_block_output_index: ctx.newBlockOutputIndex,
          continued_latest_block_output_index:
            ctx.continuedLatestBlockOutputIndex,
          operator,
          scheduler_ref_input_index: ctx.schedulerRefInputIndex,
          active_operators_input_index: ctx.activeOperatorsInputIndex,
          active_operators_redeemer_index: ctx.activeOperatorsRedeemerIndex,
          m_confirmed_state_ref_input_index: null,
          m_head_state_queue_node_ref_input_index: null,
        },
      },
      SDKStateQueue.StateQueueRedeemer,
    ),
    "hex",
  );

export const buildProtocolInitTx = (
  deployment: WatcherProjectionDeployment,
  eventScripts: Pick<SimEventScripts, "deposit" | "withdrawal" | "txOrder">,
  seedInput: OutRef,
): SimTx => {
  const [reg, act, ret, sch, cat, set, pay, res, obs] = [
    0x75, 0x76, 0x77, 0x78, 0x79, 0x7a, 0x7b, 0x7c, 0x7d,
  ].map(h28) as [
    string,
    string,
    string,
    string,
    string,
    string,
    string,
    string,
    string,
  ];
  const hubOracleDatum: SDK.HubOracleDatum = {
    registered_operators: reg,
    active_operators: act,
    retired_operators: ret,
    scheduler: sch,
    state_queue: deployment.stateQueueMint,
    fraud_proof_catalogue: cat,
    fraud_proof: deployment.fraudProofMint,
    deposit: eventScripts.deposit,
    withdrawal: eventScripts.withdrawal,
    tx_order: eventScripts.txOrder,
    settlement: set,
    payout: pay,
    registered_operators_addr: scriptAddrData(reg),
    active_operators_addr: scriptAddrData(act),
    retired_operators_addr: scriptAddrData(ret),
    scheduler_addr: scriptAddrData(sch),
    state_queue_addr: scriptAddrData(deployment.stateQueueSpend),
    fraud_proof_catalogue_addr: scriptAddrData(cat),
    fraud_proof_addr: scriptAddrData(deployment.fraudProofSpend),
    deposit_addr: scriptAddrData(eventScripts.deposit),
    withdrawal_addr: scriptAddrData(eventScripts.withdrawal),
    tx_order_addr: scriptAddrData(eventScripts.txOrder),
    settlement_addr: scriptAddrData(set),
    reserve_addr: scriptAddrData(res),
    payout_addr: scriptAddrData(pay),
    reserve_observer: obs,
  };
  const outputs = [
    {
      address: scriptAddress(deployment.hubOracleMint),
      lovelace: 2_000_000n,
      assets: assetMap([[deployment.hubOracleMint, SDK.HUB_ORACLE_ASSET_NAME]]),
      datum: Buffer.from(Data.to(hubOracleDatum, SDK.HubOracleDatum), "hex"),
    },
    {
      address: scriptAddress(deployment.correctionLockSpend),
      lovelace: 2_000_000n,
      assets: assetMap([
        [deployment.hubOracleMint, SDK.CORRECTION_LOCK_ASSET_NAME],
      ]),
      datum: Buffer.from(Data.to("Idle", SDK.CorrectionLockDatum), "hex"),
    },
    {
      address: scriptAddress(deployment.stateQueueSpend),
      lovelace: 2_000_000n,
      assets: assetMap([
        [deployment.stateQueueMint, SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME],
      ]),
      datum: Buffer.from(
        Data.to(
          SDK.nodeViewToLinkedListDatum({
            key: "Empty",
            next: "Empty",
            data: Data.to([]),
          }),
          SDK.LinkedListDatum,
        ),
        "hex",
      ),
    },
  ];
  return {
    inputs: [seedInput],
    outputs,
    mint: assetMap([
      [deployment.hubOracleMint, SDK.HUB_ORACLE_ASSET_NAME],
      [deployment.hubOracleMint, SDK.CORRECTION_LOCK_ASSET_NAME],
      [deployment.stateQueueMint, SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME],
    ]),
    redeemers: [
      {
        purpose: "mint" as const,
        index: 0,
        data: encodeSimInitRedeemer({
          rootOutputIndex: BigInt(outputs.length - 1),
        }),
      },
    ],
    nonce: 900_000,
  };
};

export const buildCommitFaultTx = (
  deployment: WatcherProjectionDeployment,
  rootOutRef: OutRef,
  lockOutRef: OutRef,
  fault: CanonicalFaultMaterial,
  nonce: number,
): SimTx => {
  const nodeAssetName =
    SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + fault.headerHash;
  const node: SDK.StateQueueNode = {
    proven_fraud: null,
    header: fault.header,
    block_time: fault.header.endTime,
    da_commitment: fault.daCommitment,
    availability_challenge: null,
  };
  const nodeDatum = Data.to(
    SDK.nodeViewToLinkedListDatum({
      key: { Key: { key: fault.headerHash } },
      next: "Empty",
      data: Data.castTo(node, SDK.StateQueueNode),
    }),
    SDK.LinkedListDatum,
  );
  const rootDatum = Data.to(
    SDK.nodeViewToLinkedListDatum({
      key: "Empty",
      next: { Key: { key: fault.headerHash } },
      data: Data.to([]),
    }),
    SDK.LinkedListDatum,
  );
  const outputs = [
    {
      address: scriptAddress(deployment.stateQueueSpend),
      lovelace: 2_000_000n,
      assets: assetMap([
        [deployment.stateQueueMint, SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME],
      ]),
      datum: Buffer.from(rootDatum, "hex"),
    },
    {
      address: scriptAddress(deployment.stateQueueSpend),
      lovelace: 2_000_000n,
      assets: assetMap([[deployment.stateQueueMint, nodeAssetName]]),
      datum: Buffer.from(nodeDatum, "hex"),
    },
  ];
  return {
    inputs: [rootOutRef],
    referenceInputs: [lockOutRef],
    outputs,
    mint: assetMap([[deployment.stateQueueMint, nodeAssetName]]),
    redeemers: [
      {
        purpose: "mint" as const,
        index: 0,
        data: encodeSimCommitRedeemer(
          {
            yieldToRefInputIndex: 0n,
            newBlockOutputIndex: BigInt(outputs.length - 1),
            continuedLatestBlockOutputIndex: 0n,
            schedulerRefInputIndex: 0n,
            activeOperatorsInputIndex: 0n,
            activeOperatorsRedeemerIndex: 0n,
          },
          fault.header.operatorVkey,
        ),
      },
    ],
    nonce,
  };
};
