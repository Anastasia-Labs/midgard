import * as DA from "@al-ft/midgard-sdk/da";
import { Effect } from "effect";
import { expect, it } from "vitest";

import {
  attestAndOpen,
  expireAndSettle,
  recordOf,
  resources,
  snapshot,
  submitBuilt,
  timeoutParams,
} from "./availability-challenge-pool-slash-lifecycle.submit-built.js";
import {
  availabilityDeployment,
  commitAvailabilityBlock,
  createAvailabilityCommitFixture,
} from "./helpers/availability-challenge-emulator.js";

it("refunds a pruned child's open challenge without slashing the pool twice", async () => {
  const fixture = await createAvailabilityCommitFixture();
  const parent = await commitAvailabilityBlock(fixture);
  const child = await commitAvailabilityBlock(fixture);
  const { lucid, parameters } = child;
  const d = availabilityDeployment(parent);
  await attestAndOpen(parent, d);
  const opened = await attestAndOpen(child, d);
  const head = await snapshot(parent, d);
  const terminal = await expireAndSettle(parent, d, head);
  await submitBuilt(
    parent,
    await Effect.runPromise(
      DA.buildTimeoutDaAvailabilityChallengeTxProgram(lucid, d, {
        ...(await timeoutParams(
          parent,
          head,
          terminal,
          await parent.getPool(),
        )),
        descendant: head.descendant!.utxo,
        descendantTerminal: head.descendantTerminal,
      }),
    ),
  );
  const pool = await child.getPool();
  const read = () =>
    DA.fetchDaAvailabilityChallengeSnapshot(
      lucid,
      d,
      child.target.headerHash,
      recordOf(opened).challenge_asset_name,
    );
  const detached = await read();
  expect(detached.queue).toBeUndefined();
  expect(detached.terminalDatum).toEqual({
    ...opened.terminalDatum,
    detached: true,
  });
  expect(detached.terminal!.assets).toEqual(opened.terminal!.assets);
  const settled = await expireAndSettle(child, d, detached);
  expect((await read()).terminalDatum).toMatchObject({
    detached: true,
    has_timed_out_tranche: true,
  });
  const { outputs } = await submitBuilt(
    child,
    await Effect.runPromise(
      DA.buildCloseDaAvailabilityChallengeTxProgram(lucid, d, {
        ...(await resources(child, parameters.max_close_fee_lovelace)),
        record: detached.record!,
        terminal: settled,
      }),
    ),
  );
  expect(outputs).toHaveLength(1);
  expect(outputs[0]!.address).toBe(child.challenger.address);
  expect(outputs[0]!.assets).toEqual({
    lovelace:
      parameters.challenger_bond_lovelace +
      parameters.challenge_record_lovelace -
      parameters.max_settlement_fee_lovelace -
      parameters.max_close_fee_lovelace,
  });
  expect(await child.getPool()).toEqual(pool);
  expect((await read()).record).toBeUndefined();
}, 180_000);
