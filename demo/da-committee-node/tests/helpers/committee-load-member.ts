import { parentPort, workerData } from "node:worker_threads";

import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";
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
import { Backfill } from "../../src/member/backfill.js";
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
const held = store.heldBlocks(blobs);
let backfill: Backfill | undefined;
const member = new CommitteeMember({
  network: {
    privateKey: (await identityFromSeedHex(input.seed)).privateKey,
    registry: new DaPeerRegistry(input.peers),
    listenMultiaddrs: [self.multiaddrs[0]!.split("/p2p/")[0]!],
    announceMultiaddrs: self.multiaddrs,
  },
  deploymentFingerprint: input.fingerprint,
  held,
  alsoNamed: (id) => backfill?.isNamed(id) ?? false,
  blobs,
  signer,
  signerIndex: input.signerIndex,
  commitment: input.commitment,
  builder,
  checkWorkerEntry: new URL(input.checkWorkerEntry),
  manifestSlot: (time) => time / 1000n,
  daParamsVerdict: () => ({ kind: "match" }),
  onFailure: (error) => {
    throw error;
  },
});
await member.start();
type Landed = { headerHash: string; daCommitment: Uint8Array };

// Only the follower's queue rows are simulated. The returning member must
// fetch actual manifests and blobs from peers and hold each commitment.
let tick: NodeJS.Timeout | undefined;
const recover = async (landed: readonly Landed[]) => {
  const missing = new Map(
    landed.map(({ headerHash, daCommitment }) => [
      headerHash,
      Buffer.from(daCommitment),
    ]),
  );
  const verify = async () => {
    let downloaded = 0;
    for (const { headerHash, daCommitment } of landed) {
      const row = await held.lookup(Buffer.from(headerHash, "hex"));
      if (!row || !midgardBlake2b256([row.commitment]).equals(daCommitment))
        throw new Error("recovery did not hold the landed commitment");
      if (row.signature === null) downloaded++;
    }
    port.postMessage(downloaded);
  };
  backfill = new Backfill({
    held,
    blobs,
    network: member.network!,
    member,
    commitment: input.commitment,
    landing: {
      oldestWanted: (count) =>
        Array.from(missing.keys())
          .slice(0, count)
          .map((headerHash, createdSlot) => ({ headerHash, createdSlot })),
      queueRow: async (key) => ({
        createdSlot: 1,
        kind: "unspent",
        daCommitment: missing.get(key)!,
        final: true,
      }),
      removeWanted: (key) => {
        missing.delete(key);
        if (!missing.size) {
          clearInterval(tick);
          void verify();
        }
      },
    },
  });
  tick = setInterval(() => void backfill!.step(), 15_000);
  await backfill.step();
};
port.on("message", (message: "stop" | readonly Landed[]) => {
  if (message !== "stop") {
    void recover(message);
    return;
  }
  clearInterval(tick);
  void (async () => {
    try {
      await member.stop();
      await backfill?.stop();
    } finally {
      await Promise.all([store.close(), builder.close()]);
      port.close();
    }
  })();
});
port.postMessage(signer.publicKeyHex);
