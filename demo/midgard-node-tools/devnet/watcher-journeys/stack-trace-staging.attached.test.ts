import {
  decodeDaPayloadSubmitRequestCbor,
  encodeDaPayloadSubmitResponseCbor,
} from "@al-ft/midgard-core/da-transport";
import { emptyLedger } from "@al-ft/midgard-fault-proofs/ledger-at";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKOperators from "@al-ft/midgard-sdk/operators";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { paymentCredentialOf } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { DEPOSIT_BLOCK_INTERVAL_MS } from "mg-challenger/tests/support/published-deposit-trace";
import { preparePredecessorDeposits } from "mg-challenger/tests/support/published-deposit-trace.predecessor-deposits";
import { daLocalSigners } from "mg-sequencer/da/local-signers";
import { parseManifestFixture } from "mg-sequencer/tests/da-payload-libp2p-producer.manifest-fixture";
import {
  createPublishedWorkflowDeploymentAccounts,
  publishWorkflowDeployment,
} from "mg-sequencer/tests/helpers/published-workflow-deployment";
import { afterEach, expect, it, vi } from "vitest";

import { stackDaProducer } from "./stack-da-producer.js";
import { stageAttachedTransitionTrace } from "./stack-trace-staging.js";
import {
  stackUserEventFloorOffsetMs,
  stackUserEventGate,
} from "./stack-user-event-floor.js";

afterEach(() => {
  vi.restoreAllMocks();
});

/** An attached stack whose committee is never reached in these cases. */
const attachedStack = {
  daCommitProof: async () => {
    throw new Error("The trace reached a commit");
  },
  shiftWorkMs:
    Number(SDK.MAX_EVENT_VALIDITY_RANGE_LENGTH_MS) +
    SDK.EVENT_WAIT_DURATION_MS +
    DEPOSIT_BLOCK_INTERVAL_MS +
    61_000,
  beforeFaultCommit: async () => {},
  beforeTraceDeposit: async () => {},
};

// On an attached stack the trace reads the tail's ledger inside operator-2's
// shift. The replay must already stand at that tail before the trace
// onboards operator-2, so the read inside the shift only follows the blocks
// appended since.
it("reads the attached stack's tail from the replay before onboarding operator-2", async () => {
  const deployment = await publishWorkflowDeployment({
    accounts: createPublishedWorkflowDeploymentAccounts(),
  });
  vi.spyOn(Date, "now").mockImplementation(() => deployment.emulator.now());
  const events: string[] = [];
  const onStage = (name: string) => {
    events.push(name);
  };
  const onboarded = () => events.includes("operator registration");

  // A tail the replay has no ledger for is refused before any onboarding.
  await expect(
    stageAttachedTransitionTrace(deployment, {
      attachedStack,
      onStage,
      liveTail: {
        ledgerAt: async (headerHash) => {
          events.push(`replay read ${headerHash}`);
          return undefined;
        },
      },
    }),
  ).rejects.toThrow(/has no independently replayed ledger/u);
  expect(onboarded()).toBe(false);

  // The replay answers until operator-2 is onboarded, then stops, so
  // staging ends at its first read inside the shift.
  events.length = 0;
  await expect(
    stageAttachedTransitionTrace(deployment, {
      attachedStack,
      onStage,
      liveTail: {
        ledgerAt: async (headerHash) => {
          events.push(`replay read ${headerHash}`);
          return onboarded() ? undefined : emptyLedger();
        },
      },
    }),
  ).rejects.toThrow(/has no independently replayed ledger/u);
  const reads = events.filter((event) => event.startsWith("replay read "));
  expect(events[0]).toMatch(/^replay read /u);
  expect(events.indexOf("operator registration")).toBeGreaterThan(0);
  // The read inside the shift is of the same tail the replay was brought to.
  expect(reads).toHaveLength(2);
  expect(reads[1]).toBe(reads[0]);
}, 1_800_000);

/** The deployment's user-event timing, as the SDK compiles it. */
const timing = {
  eventTtlMs: SDKUsers.USER_EVENT_TX_TTL_MS,
  eventWaitMs: SDK.EVENT_WAIT_DURATION_MS,
  negligenceTimeoutMs: Number(SDK.USER_EVENTS_NEGLIGENCE_TIMEOUT_MS),
  graceMs: Number(SDK.NEW_SHIFT_INACTIVITY_GRACE_PERIOD_MS),
  shiftDurationMs: Number(SDK.SHIFT_DURATION_MS),
};

// Only the fault's block delivers the trace deposit, so on a stack it waits
// for operator-2's publication floor as every family's own event does. With
// a deposit due after the tail already published, nothing else holds it.
it("builds the trace deposit no earlier than operator-2's floor when a predecessor deposit already exists", async () => {
  const deployment = await publishWorkflowDeployment({
    accounts: createPublishedWorkflowDeploymentAccounts(),
  });
  const { chain, emulator, operatorLucid } = deployment;
  vi.spyOn(Date, "now").mockImplementation(() => emulator.now());
  const operatorVkey = paymentCredentialOf(
    await operatorLucid.wallet().address(),
  ).hash;
  // A deposit after the tail, already due when operator-2's shift starts:
  // the honest predecessor delivers it, and the trace publishes no other.
  const { priorDeposits } = await preparePredecessorDeposits({
    deployment,
    lucid: operatorLucid,
    operatorVkey,
    onStage: () => {},
  });
  expect(priorDeposits).toHaveLength(1);
  const dueMs = priorDeposits[0]!.metadata.inclusionTime;
  await chain.awaitLedgerTime(dueMs + 1_000);
  // Operator-2's shift starts as late as it can: when the trace first reads
  // the scheduler, after onboarding.
  let shiftStartMs: number | undefined;
  const stages: string[] = [];
  const tailsRead: bigint[] = [];
  const gate = stackUserEventGate({
    readAppointment: async () => ({
      operator: operatorVkey,
      startTime: BigInt((shiftStartMs ??= chain.now())),
    }),
    holdOperator2: () =>
      Promise.reject(new Error("This trace never holds operator-2")),
    refresh: () =>
      Promise.reject(new Error("This trace never advances the scheduler")),
    timing,
    commitAllowanceMs: 190_000,
    readUndeliveredEvent: (tailEndTimeMs) => {
      tailsRead.push(tailEndTimeMs);
      return Effect.runPromise(
        SDKOperators.fetchNeglectedUserEventProgram(
          operatorLucid,
          deployment.contracts,
          tailEndTimeMs,
        ),
      );
    },
    now: () => chain.now(),
    wallClock: () => Date.now(),
    awaitLedgerTime: async (timeMs) => {
      await chain.awaitLedgerTime(timeMs);
    },
    onStage: (name) => {
      stages.push(name);
    },
  });
  let builtMs: number | undefined;
  await expect(
    stageAttachedTransitionTrace(deployment, {
      attachedStack: {
        ...attachedStack,
        beforeTraceDeposit: (operator, tailEndTimeMs) =>
          gate.beforeEvent(operator, BigInt(tailEndTimeMs)),
      },
      onStage: (name) => {
        stages.push(name);
        if (name !== "deposit publication") return;
        builtMs = chain.now();
        throw new Error("Stopped once the trace deposit was built");
      },
      liveTail: { ledgerAt: async () => emptyLedger() },
    }),
  ).rejects.toThrow(/Stopped once the trace deposit was built/u);
  expect(stages).not.toContain("honest predecessor deposit publication");
  expect(shiftStartMs).toBeDefined();
  const floorMs = shiftStartMs! + stackUserEventFloorOffsetMs(timing);
  expect(builtMs).toBeGreaterThanOrEqual(floorMs);
  // Another's undelivered event is read past the predecessor deposit, which
  // the honest predecessor delivers before the fault.
  expect(tailsRead).toEqual([BigInt(dueMs)]);
}, 1_800_000);

/**
 * Operator-2's DA producer on a stack whose committee is the deployment's
 * own: each member, reached over the producer protocol, rebuilds the
 * availability commitment from the payload it is sent and signs it, as a
 * committee node does before a commit.
 */
const stackCommitteeProducer = (
  deployment: Awaited<ReturnType<typeof publishWorkflowDeployment>>,
  accounts: ReturnType<typeof createPublishedWorkflowDeploymentAccounts>,
) => {
  // The committee is stored in ascending key order; a witness names its key
  // by that position.
  const members = [
    ...daLocalSigners({
      L1_OPERATOR_SEED_PHRASE: accounts.operator.seedPhrase,
      DA_COSIGNER_SEED_PHRASE: accounts.cosigner.seedPhrase,
      NETWORK: "Preprod",
    }),
  ].sort((a, b) => (a.verificationKeyHex < b.verificationKeyHex ? -1 : 1));
  const manifest = parseManifestFixture();
  const committeePeers = members.map((member, signerIndex) => ({
    ...manifest.committeePeers[signerIndex]!,
    signerIndex,
    daVkey: member.verificationKeyHex,
  }));
  const submitted: string[] = [];
  const producer = stackDaProducer(
    { ...manifest, committeePeers },
    async () => ({
      localPeerId: () => "operator-2-producer",
      sign: () => Buffer.alloc(64),
      publish: async () => ({ recipients: [] }),
      request: async (peer, _protocolId, payload) => {
        const request = decodeDaPayloadSubmitRequestCbor(payload);
        const headerHash = request.headerHash.toString("hex");
        submitted.push(headerHash);
        const signerIndex = committeePeers.findIndex(
          ({ peerId }) => peerId === peer.peerId,
        );
        const commitment = SDKDa.buildDaAvailabilityCommitment({
          deploymentIdentity: deployment.contracts.hubOracle.policyId,
          headerHash,
          payload: request.payloadBytes!,
          responseGeometry: SDKDa.availabilityResponseGeometry(
            deployment.manifest.availabilityChallenge!.responseGeometry,
          ),
        });
        return encodeDaPayloadSubmitResponseCbor({
          status: "accepted",
          headerHash: request.headerHash,
          payloadHash: request.payloadHash,
          reasonCode: null,
          retryAfterMs: null,
          signatureWitness: Buffer.concat([
            Buffer.from([signerIndex]),
            Buffer.from(
              members[signerIndex]!.sign(
                SDKDa.daAvailabilityAttestationMessage(commitment),
              ),
              "hex",
            ),
          ]),
        });
      },
    }),
  );
  return { producer, submitted };
};

// The stack's committee signs only a payload submitted to it. Each of the
// trace's commits carries the proof the node's own committee publisher
// collects from the committee's peers, and the `da_verifier` checks it.
it("commits the trace's blocks with commit proofs from the stack's committee", async () => {
  const accounts = createPublishedWorkflowDeploymentAccounts();
  const deployment = await publishWorkflowDeployment({ accounts });
  vi.spyOn(Date, "now").mockImplementation(() => deployment.emulator.now());
  const { producer, submitted } = stackCommitteeProducer(deployment, accounts);

  // Operator-2's producer key is used only while its node is held stopped.
  await expect(
    producer.commitProof(
      { headerHash: "00".repeat(28), payloadEnvelopeCbor: Buffer.from([1]) },
      deployment,
    ),
  ).rejects.toThrow(/not proven stopped/u);
  expect(submitted).toEqual([]);

  producer.guard({
    assertStopped: async () => ({
      node: "operator-2",
      checkedAt: new Date(0).toISOString(),
      runningServices: [],
      readyz: "connection_refused",
    }),
  });
  const staged = await stageAttachedTransitionTrace(deployment, {
    attachedStack: {
      ...attachedStack,
      daCommitProof: (block) => producer.commitProof(block, deployment),
    },
    liveTail: { ledgerAt: async () => emptyLedger() },
  });
  expect(staged.commits).toHaveLength(2);
  expect([...new Set(submitted)]).toEqual([
    staged.predecessor.headerHash,
    staged.current.headerHash,
  ]);
}, 1_800_000);
