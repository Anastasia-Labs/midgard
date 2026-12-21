import "./helpers/availability-challenge.js";
import "./helpers/availability-challenge-emulator.js";

import { readFileSync } from "node:fs";

import * as SDK from "@al-ft/midgard-sdk/da";
import type { UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";
import { parse } from "yaml";

import {
  deployment,
  recordOf,
  resources,
  timeoutResources,
} from "./availability-challenge-sdk-lifecycle.open.js";
import { TEST_AVAILABILITY_PARAMETERS } from "./helpers/availability-challenge.js";
import {
  attestAvailability,
  AVAILABILITY_EMULATOR_PARAMETERS,
  type AvailabilityFixture,
  createAvailabilityFixture,
} from "./helpers/availability-challenge-emulator.js";

const example = parse(
  readFileSync(
    new URL("../config.preprod-public.example.yaml", import.meta.url),
    "utf8",
  ),
) as Record<string, string>;
const lovelace = (name: string) =>
  BigInt(example[`MIDGARD_DA_AVAILABILITY_${name}_LOVELACE`]!);

/** The fee caps and bond a public deployment starts from. */
const parameters: typeof TEST_AVAILABILITY_PARAMETERS = {
  ...TEST_AVAILABILITY_PARAMETERS,
  challenger_bond_lovelace: lovelace("CHALLENGER_BOND"),
  max_open_fee_lovelace: lovelace("MAX_OPEN_FEE"),
  max_publication_fee_lovelace: lovelace("MAX_PUBLICATION_FEE"),
  max_settlement_fee_lovelace: lovelace("MAX_SETTLEMENT_FEE"),
  max_close_fee_lovelace: lovelace("MAX_CLOSE_FEE"),
  max_timeout_fee_lovelace: lovelace("MAX_TIMEOUT_FEE"),
};

/** Submits the transaction and returns its outputs and the least fee the ledger takes for it. */
const land = async (
  f: AvailabilityFixture,
  built: SDK.BuiltDaAvailabilityTransaction,
) => {
  const signed = await built.tx.sign.withWallet().complete();
  const minimumFee = SDK.daAvailabilityLedgerMinFee({
    unsignedCbor: signed.toCBOR(),
    protocolParameters: AVAILABILITY_EMULATOR_PARAMETERS,
    referenceScriptBytes: (
      await f.lucid.utxosByOutRef([...built.referenceOutRefs])
    ).reduce(
      (total, u) => total + BigInt((u.scriptRef?.script.length ?? 0) / 2),
      0n,
    ),
    vkeyWitnessCount: 0,
  });
  const txHash = await signed.submit();
  f.emulator.awaitBlock(1);
  const outputs = await f.lucid.utxosByOutRef(
    built.expectedOutputs.map((_, outputIndex) => ({ txHash, outputIndex })),
  );
  return { minimumFee, outputs };
};

const snapshotOf = (
  f: AvailabilityFixture,
  d: SDK.DaAvailabilityDeployment,
): Promise<SDK.DaAvailabilityChallengeSnapshot> =>
  SDK.fetchDaAvailabilityChallengeSnapshot(f.lucid, d, f.target.headerHash);

const openChallenge = async (f: AvailabilityFixture) => {
  const d = deployment(f);
  const attested = await attestAvailability(f);
  f.lucid.selectWallet.fromPrivateKey(f.challenger.privateKey);
  const amount =
    parameters.challenger_bond_lovelace +
    parameters.challenge_record_lovelace +
    parameters.max_open_fee_lovelace +
    SDK.daAvailabilityOpenQueueTopUpLovelace(
      f.lucid,
      (await snapshotOf(f, d)).queue!,
    );
  const challengerFunding = (
    await f.submit(
      "prepare challenger resources",
      f.lucid.newTx().pay.ToAddress(f.challenger.address, { lovelace: amount }),
      true,
    )
  ).find((u) => u.assets.lovelace === amount)!;
  const { minimumFee } = await land(
    f,
    await Effect.runPromise(
      SDK.buildOpenDaAvailabilityChallengeTxProgram(f.lucid, d, {
        ...(await resources(f, parameters.max_open_fee_lovelace)),
        commitment: attested.commitment,
        queue: attested.queue,
        challengerFunding,
        challenger: f.challengerKey,
        daChallengeWindowMs: f.timing.daChallengeWindowMs,
      }),
    ),
  );
  return { d, minimumFee };
};

const publish = async (
  f: AvailabilityFixture,
  d: SDK.DaAvailabilityDeployment,
  count: number,
) => {
  const s = await snapshotOf(f, d);
  const record = recordOf(s);
  const [tranche] = SDK.planDaAvailabilityPublications({
    commitment: record.commitment,
    payload: f.payload,
    challengeAssetName: record.challenge_asset_name,
  });
  let thread = s.tranches[0]!.utxo;
  let previousCarrier: UTxO | undefined;
  let minimumFee = 0n;
  for (const publication of tranche!.publications.slice(0, count)) {
    const landed = await land(
      f,
      await Effect.runPromise(
        SDK.buildPublishDaAvailabilityChunkTxProgram(f.lucid, d, {
          ...(await resources(
            f,
            parameters.max_publication_fee_lovelace,
            record.response_deadline,
          )),
          thread,
          previousCarrier,
          publication,
        }),
      ),
    );
    [thread, previousCarrier] = landed.outputs as [UTxO, UTxO];
    if (landed.minimumFee > minimumFee) minimumFee = landed.minimumFee;
  }
  return minimumFee;
};

const settleAll = async (
  f: AvailabilityFixture,
  d: SDK.DaAvailabilityDeployment,
) => {
  const s = await snapshotOf(f, d);
  let terminal = s.terminal!;
  let minimumFee = 0n;
  for (const tranche of s.tranches) {
    const landed = await land(
      f,
      await Effect.runPromise(
        SDK.buildSettleDaAvailabilityTrancheTxProgram(f.lucid, d, {
          ...(await resources(f, parameters.max_settlement_fee_lovelace)),
          record: s.record!,
          terminal,
          thread: tranche.utxo,
          carrier: tranche.carrier,
        }),
      ),
    );
    terminal = landed.outputs[0]!;
    if (landed.minimumFee > minimumFee) minimumFee = landed.minimumFee;
  }
  return { minimumFee, terminal, snapshot: s };
};

// The responder, the watcher and the operator command all pay exactly the cap,
// so a cap below the ledger's minimum fee makes that step impossible to submit.
describe("public deployment availability fee caps", () => {
  it("cover opening, answering, settling and timing out a 64 MiB block's challenge", async () => {
    const f = await createAvailabilityFixture(64 * 1024 * 1024, 1, undefined, {
      parameters,
    });
    const { d, minimumFee: open } = await openChallenge(f);
    const publication = await publish(f, d, 25);
    const record = recordOf(await snapshotOf(f, d));
    f.advanceToMs(record.response_deadline + 1_000n);
    const {
      minimumFee: settlement,
      terminal,
      snapshot,
    } = await settleAll(f, d);
    const { minimumFee: timeout } = await land(
      f,
      await Effect.runPromise(
        SDK.buildTimeoutDaAvailabilityChallengeTxProgram(f.lucid, d, {
          ...(await timeoutResources(f)),
          record: snapshot.record!,
          terminal,
          pool: await f.getPool(),
          queue: snapshot.queue!.utxo,
          predecessor: snapshot.confirmedState.utxo,
          descendant: snapshot.descendant!.utxo,
          correctionLock: snapshot.correctionLock,
          headerHash: f.target.headerHash,
          challengeAssetName: record.challenge_asset_name,
          rentRefundAddress: f.responder.address,
        }),
      ),
    );
    expect(open).toBeLessThanOrEqual(parameters.max_open_fee_lovelace);
    expect(publication).toBeLessThanOrEqual(
      parameters.max_publication_fee_lovelace,
    );
    expect(settlement).toBeLessThanOrEqual(
      parameters.max_settlement_fee_lovelace,
    );
    expect(timeout).toBeLessThanOrEqual(parameters.max_timeout_fee_lovelace);
  }, 180_000);

  it("cover closing an answered challenge", async () => {
    const f = await createAvailabilityFixture(undefined, 0, undefined, {
      parameters,
    });
    const { d } = await openChallenge(f);
    await publish(f, d, 2);
    const { terminal, snapshot } = await settleAll(f, d);
    const { minimumFee: close } = await land(
      f,
      await Effect.runPromise(
        SDK.buildCloseDaAvailabilityChallengeTxProgram(f.lucid, d, {
          ...(await resources(f, parameters.max_close_fee_lovelace)),
          record: snapshot.record!,
          terminal,
          queue: snapshot.queue!.utxo,
        }),
      ),
    );
    expect(close).toBeLessThanOrEqual(parameters.max_close_fee_lovelace);
  }, 180_000);
});
