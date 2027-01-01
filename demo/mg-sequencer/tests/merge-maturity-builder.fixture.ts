import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { credentialToAddress } from "@lucid-evolution/lucid";

export const headerHash = "aa".repeat(28);
export const PRODUCER_VKEY = "11".repeat(28);
export const OTHER_PRODUCER_VKEY = "22".repeat(28);
export const producerWalletAddress = credentialToAddress("Custom", {
  type: "Key",
  hash: PRODUCER_VKEY,
});

export const fetchConfig: SDKStateQueue.StateQueueFetchConfig = {
  stateQueueAddress: "addr_test1statequeue",
  stateQueuePolicyId: "00".repeat(28),
};

export const contracts = {
  stateQueue: {
    mintingScriptCBOR: "",
  },
  hubOracle: { policyId: "44".repeat(28) },
  correctionLock: { spendingScriptAddress: "addr_test1correctionlock" },
} as unknown as SDK.MidgardValidators;

export const makeLink = () =>
  ({
    utxo: { txHash: "bb".repeat(32), outputIndex: 0 },
    datum: { key: { Key: { key: headerHash } }, next: "Empty", data: {} },
    assetName: "",
  }) as SDKStateQueue.StateQueueUTxO;

export const genesisConfirmed = {
  utxo: { txHash: "cc".repeat(32), outputIndex: 0 },
  datum: {
    key: "Empty",
    next: { Key: { key: headerHash } },
    data: SDK.castConfirmedStateToData({
      headerHash: SDK.GENESIS_HEADER_HASH,
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      utxoRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      startTime: 0n,
      endTime: 0n,
      protocolVersion: 0n,
      eventBlocksCount: 0n,
      mmrRoot: "00".repeat(32),
    }),
  },
  assetName: SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME,
} as SDKStateQueue.StateQueueUTxO;
