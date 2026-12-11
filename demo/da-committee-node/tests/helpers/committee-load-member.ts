import { parentPort, workerData } from "node:worker_threads";

import { identityFromSeedHex } from "@al-ft/midgard-core/da-libp2p-identity";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import {
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
  startNativeChild,
} from "@al-ft/midgard-mpf-native";

import {
  DaPeerRegistry,
  type DaPeerRegistryEntry,
} from "../../src/da/libp2p/DaPeerRegistry.js";
import {
  CommitteeMember,
  type CommitteeMemberOptions,
} from "../../src/member/committee-member.js";
import { loadDaSigner } from "../../src/signer.js";
import { PostgresCommitteeStore } from "../../src/store/postgres.postgres-committee-store.js";

export type LoadMember = {
  readonly database: string;
  readonly root: string;
  readonly signerIndex: number;
  readonly seed: string;
  readonly peers: readonly DaPeerRegistryEntry[];
  readonly fingerprint: string;
  readonly commitment: CommitteeMemberOptions["commitment"];
  readonly binaryPath: string;
  readonly binarySha256: string;
  readonly checkWorkerEntry: string;
};

const port = parentPort!;
const input = workerData as LoadMember;
const self = input.peers[input.signerIndex]!;
const signer = await loadDaSigner(`hex:${input.seed}`);
const store = await PostgresCommitteeStore.open(input.database);
const blobs = new DaBlobStore(input.root);
const builder = await startNativeChild({
  options: {
    binaryPath: input.binaryPath,
    binarySha256: input.binarySha256,
    maxFrameBytes: NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
    requestTimeoutMs: NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs,
    nodeCacheBytes: NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
  },
  root: NATIVE_MPF_EMPTY_ROOT,
});
const member = new CommitteeMember({
  network: {
    privateKey: (await identityFromSeedHex(input.seed)).privateKey,
    registry: new DaPeerRegistry(input.peers),
    listenMultiaddrs: [self.multiaddrs[0]!.split("/p2p/")[0]!],
    announceMultiaddrs: self.multiaddrs,
  },
  deploymentFingerprint: input.fingerprint,
  held: store.heldBlocks(blobs),
  blobs,
  signer,
  signerIndex: input.signerIndex,
  commitment: input.commitment,
  builder,
  checkWorkerEntry: new URL(input.checkWorkerEntry),
  inManifestWindow: () => true,
  daParamsVerdict: () => ({ kind: "match" }),
  onFailure: (error) => {
    throw error;
  },
});
await member.start();
port.once("message", () => {
  void (async () => {
    try {
      await member.stop();
    } finally {
      await Promise.all([store.close(), builder.close()]);
      port.close();
    }
  })();
});
port.postMessage(signer.publicKeyHex);
