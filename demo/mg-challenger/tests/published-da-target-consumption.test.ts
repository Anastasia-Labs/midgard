import "./support/published-block-actor.create-published-watcher-block-actor.js";
import "./support/published-da-target-consumption.js";
import "./published-da-target-consumption.scenario.js";

import {
  CML,
  credentialToAddress,
  type LucidEvolution,
  toUnit,
} from "@lucid-evolution/lucid";
import { expect, it, vi } from "vitest";

import {
  fraudProofPolicyId,
  fraudProofUnit,
  header,
  headerHash,
  nodeOutput,
  outRef,
  scenario,
  stateQueueAddress,
  stateQueuePolicyId,
  stateQueueUnit,
  transaction,
} from "./published-da-target-consumption.scenario.js";
import { createPublishedWatcherBlockActor } from "./support/published-block-actor.create-published-watcher-block-actor.js";
import type { PublishedWatcherDeployment } from "./support/published-block-actor.is-unanswered-submission.js";
import { reconcilePublishedDaTargetConsumption } from "./support/published-da-target-consumption.js";

it("accepts the authenticated fraud correction of the exact header", async () => {
  const { creating, removal, proof, input } = scenario();
  await expect(reconcilePublishedDaTargetConsumption(input)).resolves.toEqual({
    kind: "corrected",
    headerHash,
    removalTxHash: removal.txHash,
    removedStateQueueOutRef: outRef(creating.txHash, 0),
    fraudProofOutRef: outRef(proof.txHash, proof.outputIndex),
  });
});

it("reconciles the latest indexed consumption when the node moved before removal", async () => {
  const { creating, removal, input } = scenario();
  const earlier = {
    txHash: "cc".repeat(32),
    outputIndex: 3,
    spentByTxHash: creating.txHash,
    spentAtSlot: 10,
  };
  const outcome = await reconcilePublishedDaTargetConsumption({
    ...input,
    consumptions: [input.consumptions[0]!, earlier],
  });
  expect(outcome.removalTxHash).toBe(removal.txHash);
  expect(input.readConfirmedTransaction).not.toHaveBeenCalledWith(
    earlier.txHash,
  );
});

it("rejects an empty consumption index", async () => {
  await expect(
    reconcilePublishedDaTargetConsumption({
      ...scenario().input,
      consumptions: [],
    }),
  ).rejects.toThrow("no indexed consumption");
});

it("rejects a spender that continues the header instead of removing it", async () => {
  const { creating, chain, input } = scenario();
  const moved = transaction({
    inputs: [{ txHash: creating.txHash, outputIndex: 0 }],
    outputs: [nodeOutput()],
  });
  chain.set(moved.txHash, moved.tx.to_cbor_hex());
  await expect(
    reconcilePublishedDaTargetConsumption({
      ...input,
      consumptions: [
        { ...input.consumptions[0]!, spentByTxHash: moved.txHash },
      ],
    }),
  ).rejects.toThrow("without removing it");
});

it("rejects a removal that does not burn the header unit or spend the indexed output", async () => {
  const { creating, chain, input } = scenario();
  const unburned = transaction({
    inputs: [{ txHash: creating.txHash, outputIndex: 0 }],
  });
  const other = transaction({
    inputs: [{ txHash: "dd".repeat(32), outputIndex: 0 }],
    burn: -1n,
  });
  chain.set(unburned.txHash, unburned.tx.to_cbor_hex());
  chain.set(other.txHash, other.tx.to_cbor_hex());
  for (const spentByTxHash of [unburned.txHash, other.txHash])
    await expect(
      reconcilePublishedDaTargetConsumption({
        ...input,
        consumptions: [{ ...input.consumptions[0]!, spentByTxHash }],
      }),
    ).rejects.toThrow("without removing it");
});

it("rejects a removal that references no fraud proof for this header", async () => {
  const { creating, chain, input } = scenario();
  const timeout = transaction({
    inputs: [{ txHash: creating.txHash, outputIndex: 0 }],
    burn: -1n,
  });
  chain.set(timeout.txHash, timeout.tx.to_cbor_hex());
  await expect(
    reconcilePublishedDaTargetConsumption({
      ...input,
      consumptions: [
        { ...input.consumptions[0]!, spentByTxHash: timeout.txHash },
      ],
    }),
  ).rejects.toThrow("referenced no fraud proof");
});

it("rejects a consumed output that never carried this header", async () => {
  const { input } = scenario();
  await expect(
    reconcilePublishedDaTargetConsumption({
      ...input,
      consumptions: [{ ...input.consumptions[0]!, outputIndex: 7 }],
    }),
  ).rejects.toThrow("did not carry state queue header");
});

it("rejects collateral-only inclusion and substituted bodies", async () => {
  const { creating, removal, chain, input } = scenario();
  const invalid = CML.Transaction.new(
    removal.tx.body(),
    removal.tx.witness_set(),
    false,
  );
  chain.set(removal.txHash, invalid.to_cbor_hex());
  await expect(reconcilePublishedDaTargetConsumption(input)).rejects.toThrow(
    "exact valid included body",
  );
  chain.set(removal.txHash, removal.tx.to_cbor_hex());
  chain.set(creating.txHash, removal.tx.to_cbor_hex());
  await expect(reconcilePublishedDaTargetConsumption(input)).rejects.toThrow(
    "exact valid included body",
  );
});

it("fails closed when the authenticated reader is unavailable", async () => {
  const { input } = scenario();
  input.readConfirmedTransaction.mockRejectedValue(
    new Error("Native recorder failed"),
  );
  await expect(reconcilePublishedDaTargetConsumption(input)).rejects.toThrow(
    "Native recorder failed",
  );
});

it("requires the exact native referenced proof output, quantity and four-byte category", async () => {
  for (const assets of [
    { [fraudProofUnit]: 2n },
    { [toUnit(fraudProofPolicyId, "00" + headerHash)]: 1n },
    { [toUnit(fraudProofPolicyId, "0000001c" + "22".repeat(28))]: 1n },
  ])
    await expect(
      reconcilePublishedDaTargetConsumption(scenario(assets).input),
    ).rejects.toThrow("referenced no fraud proof");
  const { input, proof, chain } = scenario();
  chain.set(proof.txHash, transaction({}).tx.to_cbor_hex());
  await expect(reconcilePublishedDaTargetConsumption(input)).rejects.toThrow(
    "Fraud proof reference creation",
  );
});

it("reads the state queue once for a committee-backed commit", async () => {
  const walletAddress = credentialToAddress("Preprod", {
    type: "Key",
    hash: "dd".repeat(28),
  });
  const read = vi
    .fn<LucidEvolution["utxosAtWithUnit"]>()
    .mockResolvedValue([nodeOutput()]);
  const lucid = {
    wallet: () => ({ address: async () => walletAddress }),
    utxosAtWithUnit: read,
  } as unknown as LucidEvolution;
  const deployment = {
    publisherLucid: lucid,
    references: new Map(),
    chain: {},
    contracts: {
      stateQueue: {
        policyId: stateQueuePolicyId,
        spendingScriptAddress: stateQueueAddress,
      },
      activeOperators: { policyId: "aa".repeat(28) },
      scheduler: { policyId: "bb".repeat(28) },
    },
  } as unknown as PublishedWatcherDeployment;
  const actor = await createPublishedWatcherBlockActor({
    deployment,
    lucid,
    daSignerConfig: {} as never,
  });
  const block = { header, headerHash, payloadEnvelopeCbor: Buffer.alloc(0) };
  await expect(actor.attest(block)).resolves.toEqual({
    kind: "attested",
    txHash: nodeOutput().txHash,
  });
  expect(read).toHaveBeenCalledTimes(1);
  expect(read).toHaveBeenCalledWith(stateQueueAddress, stateQueueUnit);
  read.mockResolvedValueOnce([nodeOutput(), nodeOutput()]);
  await expect(actor.attest(block)).rejects.toThrow(
    "Ambiguous published state",
  );
  read.mockResolvedValueOnce([]);
  await expect(actor.attest(block)).rejects.toThrow(
    "Expected one actual published state",
  );
});
