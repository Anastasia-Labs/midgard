import {
  ledgerEd25519SignatureBackend,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import type { DaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import {
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
  type NativeChildRpc,
  startNativeChild,
} from "@al-ft/midgard-mpf-native";

import { deferredAvailabilityResponder } from "./availability/deferred-responder.js";
import { availabilityResponderFromConfig } from "./availability/factory.availability-responder-from-config.js";
import { availabilityParametersFromConfig } from "./availability/factory.availability-responder-operations.js";
import type { LoadedCommitteeConfig } from "./config.committee-config.js";
import { createDaBondPoolChecker } from "./coordinator/pool-monitor.js";
import { type DaPeerRegistry } from "./da/libp2p/DaPeerRegistry.js";
import { followerDaAttestationReader } from "./l1/da-attestation-reader.js";
import {
  type CommitteeFollowerWiring,
  startCommitteeL1Follower,
} from "./l1/follower/l1-follower.js";
import { daAvailabilityCommitmentAuthorityFromConfig } from "./member/commitment-authority.js";
import {
  type CommitteeRuntime,
  type RuntimeL1,
  startCommitteeRuntime,
} from "./runtime/committee-runtime.js";
import type { DaSigner } from "./signer.js";
import { openCommitteeStore } from "./store/factory.js";
import type { PostgresStoreInstanceLockEvents } from "./store/postgres.instance-lock.js";
import type { PostgresCommitteeStore } from "./store/postgres.postgres-committee-store.js";

/** What the node checked and loaded before touching any dependency. */
export type CommitteeNodeLocalSetup = {
  readonly config: LoadedCommitteeConfig;
  readonly signer: DaSigner;
  readonly signerIndex: number;
  readonly daIdentity: DaLibp2pIdentity;
  readonly daPeerRegistry: DaPeerRegistry;
};

const log = (line: string): void => {
  process.stderr.write(`${line}\n`);
};

/** The native trie builder, opened as the sequencer opens its owner: the
 * pinned binary, its default caps, on the empty root. */
const openNativeTrieBuilder = (
  config: LoadedCommitteeConfig,
): Promise<NativeChildRpc> =>
  startNativeChild({
    options: {
      binaryPath: config.nativeTrieBuilder.binaryPath,
      binarySha256: config.nativeTrieBuilder.binarySha256,
      maxFrameBytes: NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
      requestTimeoutMs: NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs,
      nodeCacheBytes: NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
    },
    root: NATIVE_MPF_EMPTY_ROOT,
  });

/**
 * The committee's L1 follower, held on the store's instance lock session:
 * it writes only while this process holds the store. The member cannot run
 * without it, so an unconfigured follower fails the start.
 */
const startCommitteeL1 = async (
  config: LoadedCommitteeConfig,
  store: PostgresCommitteeStore,
  wiring: CommitteeFollowerWiring,
  onExhausted: ((detail: string) => void) | undefined,
): Promise<RuntimeL1> => {
  const follower = await startCommitteeL1Follower(
    config,
    async () => store.instanceLock.followerWriterLease(),
    log,
    onExhausted,
    wiring,
  );
  const facts = follower.store;
  if (facts === null) {
    await follower.stop();
    throw new Error(
      `the committee member needs its L1 follower: ${follower.source
        .readiness()
        .map(({ reason, detail }) => `${reason}: ${detail}`)
        .join("; ")}`,
    );
  }
  const bondPool = createDaBondPoolChecker({
    lucidSource: follower.lucid,
    policyId: config.midgardNodeDeployment.daBondPool.policyId,
    address: config.midgardNodeDeployment.daBondPool.spendingScriptAddress,
    availabilityParameters: availabilityParametersFromConfig(config),
  });
  return {
    store: facts,
    readiness: () => follower.source.readiness(),
    slotTime: () => follower.slotTime(),
    daParams: followerDaAttestationReader(facts, config),
    readBondPool: () => bondPool.checkDaBondPool(),
    // Built on the first drain the follower is ready for.
    responder: (blocks) =>
      config.availabilitySubmitterKeySource === undefined
        ? undefined
        : deferredAvailabilityResponder(follower.source, () =>
            availabilityResponderFromConfig(config, follower, blocks),
          ),
    stop: () => follower.stop(),
  };
};

/**
 * Starts the committee member's runtime: the store under its instance lock,
 * the native trie builder, the follower, the member on the libp2p settings
 * the deployment gives it, backfill, the responder and the tick
 * (`startCommitteeRuntime`). One attempt of the startup retry: on any
 * failure it has stopped what it started.
 *
 * `onFollowerExhausted` hears the follower stop on an exhausted transient
 * budget; `exit` is the process's exit after a member fault.
 */
export const openCommitteeNodeRuntime = async (
  local: CommitteeNodeLocalSetup,
  storeLockEvents: PostgresStoreInstanceLockEvents,
  onFollowerExhausted: ((detail: string) => void) | undefined,
  exit: (code: number) => void,
): Promise<CommitteeRuntime<PostgresCommitteeStore>> => {
  const { config } = local;
  // The ledger's Ed25519 verifier is waited for, bounded where it is
  // defined; its failure fails the startup at once, and the process exits
  // non-zero (`committee_startup_verifier_unavailable`).
  await ledgerEd25519SignatureReady();
  log(
    JSON.stringify({
      event: "committee_ledger_signature_verifier_ready",
      ...ledgerEd25519SignatureBackend(),
    }),
  );
  return startCommitteeRuntime({
    config: { ...config, retentionDays: config.daTransport.retentionDays },
    signer: local.signer,
    signerIndex: local.signerIndex,
    commitment: daAvailabilityCommitmentAuthorityFromConfig(config),
    network: {
      privateKey: local.daIdentity.privateKey,
      registry: local.daPeerRegistry,
      listenMultiaddrs: config.daTransport.listenMultiaddrs,
      announceMultiaddrs: config.daTransport.announceMultiaddrs,
    },
    openStore: () => openCommitteeStore(config.localState, storeLockEvents),
    openBuilder: () => openNativeTrieBuilder(config),
    openHeld: (blobs, store) => store.heldBlocks(blobs),
    startL1: (store, wiring) =>
      startCommitteeL1(config, store, wiring, onFollowerExhausted),
    write: (stream, line) => process[stream].write(line),
    exit,
  });
};
