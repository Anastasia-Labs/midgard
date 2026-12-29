import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  Data,
  Emulator,
  generateEmulatorAccount,
  Lucid,
  paymentCredentialOf,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { afterEach, expect, it } from "vitest";

import { writeJourneyArtifact } from "./artifacts.js";
import type { JourneyBlock, JourneyFixtureStage } from "./fixture.js";
import { fixtureJourneyLedgerAt } from "./journey-fixture-ledger.test-support.js";
import { createTransactionJourneyFixture } from "./staging.create-transaction-journey-fixture.js";
import type { JourneyBlockActor } from "./staging.journey-da-path.js";
import { buildRecoveryStageBlocks } from "./staging-recovery.funded-block.test-support.js";
import { stateQueueOutputs } from "./staging-recovery.queue-output.test-support.js";

const directories: string[] = [];
afterEach(async () => {
  await Promise.all(
    directories
      .splice(0)
      .map((directory) => rm(directory, { recursive: true, force: true })),
  );
});

/** Staging of an uncommitted fault, with only chain and actor I/O scripted. */
const openStage = async () => {
  const directory = await mkdtemp(join(tmpdir(), "journey-fault-commit-hook-"));
  directories.push(directory);
  const account = generateEmulatorAccount({ lovelace: 100_000_000n });
  const publisher = generateEmulatorAccount({ lovelace: 100_000_000n });
  const emulator = new Emulator([account, publisher]);
  const lucid = await Lucid(emulator, "Custom");
  lucid.selectWallet.fromSeed(account.seedPhrase);
  const publisherLucid = await Lucid(emulator, "Custom");
  publisherLucid.selectWallet.fromSeed(publisher.seedPhrase);
  const operatorVkey = paymentCredentialOf(account.address).hash;
  const { predecessor, current } = await buildRecoveryStageBlocks({
    operatorVkey,
    address: account.address,
    funded: false,
  });
  const policyId = "ab".repeat(28);
  const protocolParamsPolicyId = "bc".repeat(28);
  const protocolParamsUnit = SDK.protocolParamsUnit(protocolParamsPolicyId);
  const protocolParamsUtxo: UTxO = {
    txHash: "44".repeat(32),
    outputIndex: 0,
    address: account.address,
    assets: { lovelace: 2_000_000n, [protocolParamsUnit]: 1n },
    datum: Data.to(
      {
        updater_script_hash: "00".repeat(28),
        updater_data: Data.castTo(
          { owners: [operatorVkey], threshold: 1n },
          SDK.MultisigConfig,
        ),
        min_fee_a: 0n,
        min_fee_b: 0n,
        pending_fee_update: null,
        l1_slot_config: { zero_time: 0n, zero_slot: 0n, slot_length: 1_000n },
        protocol_treasury_credential: { ScriptCredential: ["00".repeat(28)] },
        operator_allow_list: null,
      },
      SDK.MidgardProtocolParams,
    ),
  };
  const originalUtxoByUnit = lucid.utxoByUnit.bind(lucid);
  lucid.utxoByUnit = (requestedUnit) =>
    requestedUnit === protocolParamsUnit
      ? Promise.resolve(protocolParamsUtxo)
      : originalUtxoByUnit(requestedUnit);
  const commitTxHash = "22".repeat(32);
  const { unit, queueOutput } = stateQueueOutputs({
    policyId,
    address: account.address,
    commitTxHash,
  });
  const committedDa = "cd".repeat(32);
  const outputs = new Map<string, UTxO>([
    [unit(predecessor.headerHash), queueOutput(predecessor, committedDa)],
  ]);
  const rootUnit = toUnit(policyId, SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME);
  outputs.set(rootUnit, {
    txHash: "33".repeat(32),
    outputIndex: 0,
    address: account.address,
    assets: { lovelace: 5_000_000n, [rootUnit]: 1n },
    datum: SDK.encodeLinkedListNodeView({
      key: "Empty",
      next: { Key: { key: predecessor.headerHash } },
      data: 0n,
    }),
  });
  const readOutputs = async (_address: string, requestedUnit: string) => {
    const output = outputs.get(requestedUnit);
    return output === undefined ? [] : [output];
  };
  const actions: string[] = [];
  const actor = {
    operatorVkey,
    operatorActive: async () => false,
    onboardOperator: async () => {
      actions.push("onboard");
    },
    commit: async (block: JourneyBlock) => {
      actions.push("commit");
      outputs.set(unit(block.headerHash), queueOutput(block, committedDa));
      return commitTxHash;
    },
    attest: async (block: JourneyBlock) => {
      const output = outputs.get(unit(block.headerHash));
      if (output === undefined) throw new Error("Missing committed header");
      return { kind: "attested", txHash: output.txHash };
    },
  } as unknown as JourneyBlockActor;
  const { commitTxHash: _, ...draft } = {
    hubOraclePolicyId: "ef".repeat(28),
    predecessor,
    current,
    commitTxHash,
  };
  await writeJourneyArtifact(join(directory, "staged.json"), draft);
  // Staging uses only these deployment ports; no launcher or live configuration is involved.
  const context = {
    runDirectory: directory,
    accounts: {
      operator: { seedPhrase: account.seedPhrase },
      publisher: { seedPhrase: publisher.seedPhrase },
      cosigner: { seedPhrase: publisher.seedPhrase },
    },
    provider: {
      getUtxosWithUnit: readOutputs,
      getUtxosByOutRef: async () => [],
    },
    deployment: {
      manifest: {
        contracts: { hubOracleMint: { scriptHash: draft.hubOraclePolicyId } },
      },
      operatorLucid: lucid,
      publisherLucid,
      chain: {
        now: () => 61_000,
        delaySlots: async () => {},
        awaitLedgerTime: async () => {},
      },
      contracts: {
        stateQueue: { policyId, spendingScriptAddress: account.address },
        protocolParams: {
          policyId: protocolParamsPolicyId,
          spendingScriptAddress: account.address,
        },
      },
    },
  } as unknown as JourneyFixtureStage["context"];
  const fixture = createTransactionJourneyFixture(
    "networkId",
    async () => current,
  );
  return {
    predecessor,
    actions,
    stage: (beforeFaultCommit: JourneyFixtureStage["beforeFaultCommit"]) =>
      fixture.stage({
        context,
        ledgerAt: fixtureJourneyLedgerAt([predecessor, current]),
        directory,
        retain: async () => {},
        readSignedCommitRecovery: async () => {
          throw new Error("No signed commit is recorded");
        },
        onStage: () => {},
        createBlockActor: async () => actor,
        ...(beforeFaultCommit === undefined ? {} : { beforeFaultCommit }),
      }),
  };
};

it("readies our node's work once before the fault's commit, and not again when a resumed staging finds the fault committed", async () => {
  const fixture = await openStage();
  const readied: string[] = [];
  const beforeFaultCommit: JourneyFixtureStage["beforeFaultCommit"] = async ({
    headerHash,
    header,
    ledger,
  }) => {
    fixture.actions.push("ready");
    readied.push(headerHash);
    // The predecessor comes replayed: the ledger our node must show.
    expect(ledger.root).toBe(header.utxosRoot);
    return async () => {
      fixture.actions.push("hand over");
    };
  };

  await fixture.stage(beforeFaultCommit);
  expect(readied).toEqual([fixture.predecessor.headerHash]);
  expect(fixture.actions).toEqual(["onboard", "ready", "hand over", "commit"]);

  await fixture.stage(beforeFaultCommit);
  expect(readied).toEqual([fixture.predecessor.headerHash]);
  expect(fixture.actions).toEqual(["onboard", "ready", "hand over", "commit"]);
});
