import * as SDK from "@al-ft/midgard-sdk/core";
import {
  Data,
  generateEmulatorAccount,
  paymentCredentialOf,
  type TxSigned,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect, it, vi } from "vitest";

import * as topology from "../src/remove-fraudulent-block.load-state-queue-topology.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { expectRotatedSlashingOutcome } from "./support/expect-rotated-slashing-outcome.js";
import {
  commitSuccessorsBy,
  enrollSuccessor,
  liveSchedulerOf,
  retireOperator,
} from "./support/rotated-successor-operator.js";
import { buildProvedDoubleSpendFixture } from "./support/submit-init/double-spend.js";
import { expectStateQueueHeaderOrder } from "./support/submit-init/queue-assertions.js";
import { submitRemovalForFixture } from "./support/submit-init/removal.js";

/** Change only the operator selection after the removed node's authentic hash
 * has been checked. Both directory and state-queue redeemers then consistently
 * name the wrong operator, while all consumed queue datums stay authentic. */
const withWrongOperatorSelection = async (
  removedHeaderHash: string,
  wrongOperator: string,
  operation: () => Promise<unknown>,
) => {
  const originalHash = topology.requireStateQueueHeaderHash;
  const originalDecode = SDK.getHeaderFromStateQueueDatum;
  let substituteNextSelection = false;
  let substitutions = 0;
  const hashSpy = vi
    .spyOn(topology, "requireStateQueueHeaderHash")
    .mockImplementation(async (node) => {
      const hash = await originalHash(node);
      substituteNextSelection = hash === removedHeaderHash;
      return hash;
    });
  const decodeSpy = vi
    .spyOn(SDK, "getHeaderFromStateQueueDatum")
    .mockImplementation((datum) => {
      const substitute = substituteNextSelection;
      substituteNextSelection = false;
      return Effect.map(originalDecode(datum), (header) => {
        if (!substitute) return header;
        substitutions += 1;
        return { ...header, operatorVkey: wrongOperator };
      });
    });
  try {
    await operation();
  } finally {
    decodeSpy.mockRestore();
    hashSpy.mockRestore();
    expect(
      substitutions,
      "the authenticated removed header operator was substituted",
    ).toBe(1);
  }
};

it("refuses unrelated active retired and absent operators and prunes active and retired rotated descendants", async () => {
  for (const descendantStatus of ["active", "retired"] as const) {
    const fixture = await buildProvedDoubleSpendFixture().catch((error) => {
      throw new Error(`proved fixture: ${String(error)}`);
    });
    const { contracts, emulator, funderLucid } = fixture;
    const rotated = await enrollSuccessor(
      fixture,
      fixture.fraudulentHeader.operatorVkey,
    );
    const retirement = await retireOperator(
      fixture,
      fixture.fraudulentHeader.operatorVkey,
      funderLucid,
    );
    const liveScheduler = liveSchedulerOf(fixture);
    expect(
      Data.from((await liveScheduler()).datum!, SDK.SchedulerDatum),
    ).toEqual({
      ActiveOperator: expect.objectContaining({ operator: rotated.keyHash }),
    });
    const successors = await commitSuccessorsBy(fixture, rotated, 2);
    const honest = await enrollSuccessor(fixture, rotated.keyHash);
    if (descendantStatus === "retired")
      await retireOperator(fixture, rotated.keyHash, rotated.lucid);
    const [honestNode] = await funderLucid.utxosAtWithUnit(
      contracts.activeOperators.spendingScriptAddress,
      honest.activeNodeUnit,
    );
    const queueHashes = [
      fixture.headerHash,
      ...successors.map((s) => s.successorHeaderHash),
    ];
    await expectStateQueueHeaderOrder({
      lucid: funderLucid,
      contracts,
      expectedHeaderHashes: queueHashes,
    });
    const absentOperator = generateEmulatorAccount({ lovelace: 0n });
    for (const wrongOperator of [
      honest.keyHash,
      fixture.fraudulentHeader.operatorVkey,
      paymentCredentialOf(absentOperator.address).hash,
    ]) {
      await withWrongOperatorSelection(
        successors[0]!.successorHeaderHash,
        wrongOperator,
        () =>
          expectOnchainRefusal(() => submitRemovalForFixture(fixture), {
            refusedBy: "state_queue_yields",
            check:
              /expect removed\.header\.operator_vkey == fraudulent_operator/u,
          }),
      );
      await expectStateQueueHeaderOrder({
        lucid: funderLucid,
        contracts,
        expectedHeaderHashes: queueHashes,
      });
      const [continuedHonest] = await funderLucid.utxosAtWithUnit(
        contracts.activeOperators.spendingScriptAddress,
        honest.activeNodeUnit,
      );
      expect(continuedHonest).toEqual(honestNode);
    }
    const signed: TxSigned[] = [];
    const capture = await captureEmulatorSubmission(emulator, () =>
      submitRemovalForFixture(fixture, {
        beforeSubmit: ({ signed: transaction }) => {
          signed.push(transaction);
        },
      }),
    );
    expect(
      capture.result.transactions.map(
        ({ removedOperator, slashingApproach }) => ({
          removedOperator,
          slashingApproach,
        }),
      ),
    ).toEqual([
      {
        removedOperator: rotated.keyHash,
        slashingApproach:
          descendantStatus === "active"
            ? "SlashActiveOperator"
            : "SlashRetiredOperator",
      },
      {
        removedOperator: rotated.keyHash,
        slashingApproach: "OperatorAlreadySlashed",
      },
      {
        removedOperator: fixture.fraudulentHeader.operatorVkey,
        slashingApproach: "SlashRetiredOperator",
      },
    ]);
    expect(signed).toHaveLength(3);
    await expectRotatedSlashingOutcome({
      fixture,
      capture,
      signed,
      honest,
      honestNode,
      rotated,
      retirement,
      liveScheduler,
    });
  }
}, 600_000);
