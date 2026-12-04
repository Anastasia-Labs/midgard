import {
  ledgerEd25519SignatureBackend,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import type { DaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";

import { deferredAvailabilityResponder } from "./availability/deferred-responder.js";
import { availabilityResponderFromConfig } from "./availability/factory.availability-responder-from-config.js";
import { availabilityParametersFromConfig } from "./availability/factory.availability-responder-operations.js";
import { committeePromiseAdmission } from "./availability/promise-admission.js";
import { assertCommitteePromiseEnrollment } from "./availability/promise-profile-selection.js";
import { configuredRetirementBinding } from "./availability/promise-retirement-binding.js";
import type { AvailabilityResponderReport } from "./availability/responder.js";
import type { AvailabilityResponseLoopEnforcement } from "./availability-response-loop.js";
import { CommitteeService } from "./committee-service.committee-service.js";
import type { LoadedCommitteeConfig } from "./config.committee-config.js";
import {
  createDaBondPoolChecker,
  createDaBondPoolWiring,
} from "./coordinator/pool-monitor.js";
import { createDaLibp2pAttestationGossipHandlers } from "./da/libp2p/attestations.create-da-libp2p-attestation-gossip-handlers.js";
import {
  createDaLibp2pAttestationRequestHandlers,
  DaLibp2pAttestationExchange,
} from "./da/libp2p/attestations.da-signature-record-from-attestation.js";
import { StoreBackedDaAttestationProtocol } from "./da/libp2p/attestations.store-backed-da-attestation-protocol.js";
import { DaLibp2pNode } from "./da/libp2p/DaLibp2pNode.js";
import { type DaPeerRegistry } from "./da/libp2p/DaPeerRegistry.js";
import { type PreCommitPayloadSigner } from "./da/libp2p/payload-protocols.validate-limits.js";
import { createDaLibp2pPayloadRequestHandlers } from "./da/libp2p/payload-source.create-da-libp2p-payload-request-handlers.js";
import { createDaLibp2pProofRequestHandlers } from "./da/libp2p/proof-protocols.js";
import { followerDaAttestationReader } from "./l1/da-attestation-reader.js";
import {
  type CommitteeL1Readiness,
  startCommitteeL1Follower,
} from "./l1/follower/l1-follower.js";
import {
  untilCommitteeL1SourceReady,
  untilCommitteeL1SourceSeeded,
} from "./l1/follower/source-wait.js";
import { PeerSignatureCoordinator } from "./peer/coordinator.js";
import { daAvailabilityCommitmentAuthorityFromConfig } from "./peer/signatures.js";
import { resolveRemoteDaAttestationTargets } from "./peer/targets.js";
import type {
  DaCommitteeValidation,
  DaSigner,
  DaSignerValidation,
} from "./signer.js";
import { openCommitteeStore } from "./store/factory.js";
import type { PostgresStoreInstanceLockEvents } from "./store/postgres.instance-lock.js";

/** What the node checked and loaded before touching any dependency. */
export type CommitteeNodeLocalSetup = {
  readonly config: LoadedCommitteeConfig;
  readonly signer?: DaSigner;
  readonly committeeValidation: DaCommitteeValidation;
  readonly signerValidation?: DaSignerValidation;
  readonly daIdentity: DaLibp2pIdentity;
  readonly daPeerRegistry: DaPeerRegistry;
  readonly libp2pPrivateKeySource: string;
};

/** The availability responder a running node drains, and its promise hooks. */
export type CommitteeAvailabilityRuntime = Readonly<{
  responder: Readonly<{ drain: () => Promise<AvailabilityResponderReport> }>;
  close: () => void;
  promiseLoopEnforcement?: AvailabilityResponseLoopEnforcement;
  compactRetainedPromises?: () => Promise<readonly string[]>;
  /** The named retention reasons the last promise compaction held at. */
  retirementHolds?: () => readonly string[];
}>;

/**
 * The startup promise compaction failed: the node starts and reports it on
 * `/readyz` until a retention pass compacts.
 */
export const COMMITTEE_RETIREMENT_COMPACTION_FAILED =
  "committee_retirement_compaction_failed";

/**
 * Opens every dependency of a running committee node (store, its L1
 * follower, coordinators, libp2p) and initializes the service. One attempt of the
 * startup retry: on any failure it closes what it opened and rethrows, so the
 * next attempt starts clean.
 *
 * An adopted promise profile needs the follower ready before its bootstrap
 * scan: while the follower holds the committee (catching up, or a reason
 * only an operator clears, such as `rollback_beyond_k`), the attempt waits
 * and reports the reasons to `onL1Held` on every poll, the process up. The
 * non-adopted responder is built on its first drain the follower is ready for.
 * L1 submission builds its submitter from the follower's facts and the
 * submitter wallet's outputs, so the attempt first waits the same way for the
 * follower to be ready and the own wallets seeded.
 * `onFollowerExhausted` hears the follower stop on an exhausted transient
 * budget (`startCommitteeL1Follower`).
 */
export const openCommitteeNodeRuntime = async (
  local: CommitteeNodeLocalSetup,
  storeLockEvents: PostgresStoreInstanceLockEvents,
  onL1Held?: (reasons: readonly CommitteeL1Readiness[]) => void,
  onFollowerExhausted?: (detail: string) => void,
) => {
  const { config, signer, committeeValidation, signerValidation } = local;
  const { daIdentity, daPeerRegistry } = local;
  const closers: (() => Promise<void> | void)[] = [];
  const close = async (): Promise<void> => {
    for (const closer of closers.splice(0).reverse()) {
      await Promise.resolve()
        .then(closer)
        .catch(() => undefined);
    }
  };
  try {
    // Attestation witnesses are checked with libsodium, as on chain, and
    // nothing here checks one before it has initialised. The wait is
    // bounded where it is defined; its failure fails the startup at once,
    // and the process exits non-zero (`committee_startup_verifier_unavailable`).
    await ledgerEd25519SignatureReady();
    process.stderr.write(
      `${JSON.stringify({ event: "committee_ledger_signature_verifier_ready", ...ledgerEd25519SignatureBackend() })}\n`,
    );
    // The stored records are checked against the L1 origin, and a stored
    // retirement floor re-bound to the member's binding, as the store opens.
    const retirementBinding = await configuredRetirementBinding(config);
    const store = await openCommitteeStore(config.localState, {
      ...storeLockEvents,
      openChecks: {
        ...(config.l1Origin === undefined ? {} : { l1Origin: config.l1Origin }),
        ...(retirementBinding === undefined ? {} : { retirementBinding }),
      },
    });
    closers.push(() => store.close?.());
    await assertCommitteePromiseEnrollment(config, store);
    // The committee's L1 follower, held on the store's instance lock
    // session: it writes only while this process holds the store.
    const follower = await startCommitteeL1Follower(
      config,
      async () => store.instanceLock.followerWriterLease(),
      (line) => process.stderr.write(`${line}\n`),
      () => store.readL1PinTargets(),
      onFollowerExhausted,
    );
    closers.push(() => follower.stop());
    const daChainReader =
      follower.store === null
        ? undefined
        : followerDaAttestationReader(follower.store, config);
    const availabilityCommitmentAuthority =
      daAvailabilityCommitmentAuthorityFromConfig(config);
    const daAttestationProtocol = new StoreBackedDaAttestationProtocol({
      deploymentFingerprint: config.deploymentFingerprint,
      localPeerId: daIdentity.peerId,
      committeeValidation,
      availabilityCommitmentAuthority,
      store,
    });
    const preCommitSignerSlot: { current?: PreCommitPayloadSigner } = {};
    const preCommitSigner: PreCommitPayloadSigner | undefined =
      signer !== undefined &&
      signerValidation !== undefined &&
      config.signerIndex !== undefined
        ? (input) =>
            preCommitSignerSlot.current === undefined
              ? Promise.resolve({
                  ok: false,
                  reasonCode: "node_not_ready",
                  retryAfterMs: 1_000,
                })
              : preCommitSignerSlot.current(input)
        : undefined;
    const requestHandlers = new Map([
      ...createDaLibp2pPayloadRequestHandlers({
        deploymentFingerprint: config.deploymentFingerprint,
        store,
        limits: config.daTransport.limits,
        ...(preCommitSigner === undefined ? {} : { preCommitSigner }),
      }),
      ...createDaLibp2pProofRequestHandlers({
        deploymentFingerprint: config.deploymentFingerprint,
        store,
        limits: config.daTransport.limits,
        accessPolicy: { kind: "manifest_roles", registry: daPeerRegistry },
      }),
      ...createDaLibp2pAttestationRequestHandlers({
        deploymentFingerprint: config.deploymentFingerprint,
        protocol: daAttestationProtocol,
        limits: config.daTransport.limits,
      }),
    ]);
    const daLibp2pNode = new DaLibp2pNode({
      config: config.daTransport,
      registry: daPeerRegistry,
      privateKeySource: local.libp2pPrivateKeySource,
      requestHandlers,
      gossipHandlers: createDaLibp2pAttestationGossipHandlers({
        deploymentFingerprint: config.deploymentFingerprint,
        registry: daPeerRegistry,
        protocol: daAttestationProtocol,
        committeeValidation,
        store,
      }),
      onGossipMessageError: (error) => {
        process.stderr.write(
          `rejected DA gossip message: ${
            error instanceof Error ? error.message : String(error)
          }\n`,
        );
      },
    });
    const daAttestationPeers = resolveRemoteDaAttestationTargets({
      peers: config.daTransport.peers,
      localPeerId: daIdentity.peerId,
      signerIndex: config.signerIndex,
    }).remotePeers;
    const attestationExchange = new DaLibp2pAttestationExchange({
      deploymentFingerprint: config.deploymentFingerprint,
      localPeerId: daIdentity.peerId,
      node: daLibp2pNode,
      registry: daPeerRegistry,
      protocol: daAttestationProtocol,
      committeeValidation,
      store,
      requestTimeoutMs: config.peerRequestTimeoutMs,
    });
    // The pooled DA bond as last read; transitions are JSON events on stderr.
    const daBondPool = createDaBondPoolWiring({
      writeEvent: (event) => {
        process.stderr.write(`${JSON.stringify(event)}\n`);
      },
    });
    const availabilityResponderEnabled =
      config.availabilitySubmitterKeySource !== undefined ||
      config.availabilityPromiseAdoption !== undefined;
    if (config.l1SubmissionEnabled || availabilityResponderEnabled)
      await untilCommitteeL1SourceSeeded(follower.source, {
        ...(onL1Held === undefined ? {} : { onHeld: onL1Held }),
      });
    const daBondPoolChecker = createDaBondPoolChecker({
      lucidSource: follower.lucid,
      policyId: config.midgardNodeDeployment.daBondPool.policyId,
      address: config.midgardNodeDeployment.daBondPool.spendingScriptAddress,
      availabilityParameters: availabilityParametersFromConfig(config),
      hooks: daBondPool.coordinatorHooks,
    });
    const coordinator =
      signer !== undefined &&
      signerValidation !== undefined &&
      config.signerIndex !== undefined &&
      daAttestationPeers.length > 0
        ? new PeerSignatureCoordinator({
            deploymentFingerprint: config.deploymentFingerprint,
            peers: daAttestationPeers,
            localPeerId: daIdentity.peerId,
            signer,
            signerIndex: config.signerIndex,
            signerValidation,
            store,
            attestationExchange,
            requestTimeoutMs: config.peerRequestTimeoutMs,
            retryInitialDelayMs: config.peerRetryInitialDelayMs,
            retryMaxDelayMs: config.peerRetryMaxDelayMs,
            retryMaxAttempts: config.peerRetryMaxAttempts,
          })
        : undefined;
    let actuationReady = config.availabilityPromiseAdoption === undefined;
    let promiseAdmission:
      | ReturnType<typeof committeePromiseAdmission>
      | undefined;
    const service = new CommitteeService({
      config,
      store,
      l1: follower.source,
      get signer() {
        return actuationReady ? signer : undefined;
      },
      get signerValidation() {
        return actuationReady ? signerValidation : undefined;
      },
      get promiseAdmission() {
        return promiseAdmission;
      },
      get coordinator() {
        return actuationReady ? coordinator : undefined;
      },
      daChainReader,
      daLibp2pNode,
      daPeerRegistry,
    });
    preCommitSignerSlot.current = (input) =>
      service.signPreCommitPayload(input);
    await service.initialize();
    if (!actuationReady) {
      await untilCommitteeL1SourceReady(follower.source, {
        ...(onL1Held === undefined ? {} : { onHeld: onL1Held }),
      });
      const bootstrap = await service.tick();
      if (bootstrap.errors.length !== 0 || service.latestL1View() === undefined)
        throw new Error(
          "Adopted committee startup requires a complete healthy unsigned scan",
        );
    }
    const adopted =
      availabilityResponderEnabled &&
      config.availabilityPromiseAdoption !== undefined
        ? await availabilityResponderFromConfig(config, store, follower)
        : undefined;
    if (adopted !== undefined) closers.push(() => adopted.close());
    adopted?.bindRetirementOperationalPins?.(() =>
      service.readRetirementOperationalPins(),
    );
    // Never unguarded: a failed compaction is the named reason the node
    // reports while it runs; the retention pass compacts again.
    let startupCompactionFailure: string | undefined;
    try {
      await adopted?.compactRetainedPromises?.();
    } catch (error) {
      startupCompactionFailure = `${COMMITTEE_RETIREMENT_COMPACTION_FAILED}: ${error instanceof Error ? error.message : String(error)}`;
      process.stderr.write(
        `${JSON.stringify({ event: COMMITTEE_RETIREMENT_COMPACTION_FAILED, detail: startupCompactionFailure })}\n`,
      );
    }
    if (config.availabilityPromiseAdoption !== undefined) {
      if (signerValidation === undefined || adopted === undefined)
        throw new Error(
          "Adopted committee startup has no signing admission authority",
        );
      promiseAdmission = committeePromiseAdmission({
        config,
        store,
        signerValidation,
        source: adopted.promiseAdmissionSource,
      });
    }
    const deferred =
      availabilityResponderEnabled && adopted === undefined
        ? deferredAvailabilityResponder(follower.source, () =>
            availabilityResponderFromConfig(config, store, follower),
          )
        : undefined;
    if (deferred !== undefined) closers.push(() => deferred.close());
    const availabilityRuntime: CommitteeAvailabilityRuntime | undefined =
      adopted ?? deferred;
    actuationReady = true;
    closers.push(() => daLibp2pNode.stop());
    await daLibp2pNode.start();
    return {
      store,
      service,
      l1: follower.source,
      l1Lucid: follower.lucid,
      /** The committee's retention pins on its follower; null when unconfigured. */
      l1Retention: follower.retention,
      startupCompactionFailure,
      daLibp2pNode,
      daBondPoolChecker,
      availabilityRuntime,
      daBondPool,
      close,
    };
  } catch (error) {
    await close();
    throw error;
  }
};
