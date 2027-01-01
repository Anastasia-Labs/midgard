/** Our thread stands at the dispute opener, Inited but not yet Opened,
 * when another prover convicts its own case on the same failing block and
 * removes the block against its record. Open reads the block, so our run
 * cannot carry the thread on. Past rollback recovery of the removal, our
 * run cancels the thread back to our wallet through the opener's Cancel
 * (the thread's lovelace less the cancel's fee), and once the cancel has
 * landed ends resolved by their record: never as our conviction, with no
 * removal of ours. */
import { parseOutRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDK from "@al-ft/midgard-sdk/da";
import { CML, Data } from "@lucid-evolution/lucid";
import { afterAll, beforeAll, describe, expect, it, vi } from "vitest";

import { VALIDATION_TRACE_CASE_OPEN } from "../src/validation-trace-dispute/adapter.js";
import { validationTraceDefenseDeadlineMs } from "../src/validation-trace-dispute/waiting.js";
import { recordCrossBlockRawEmulator } from "./support/cross-block-raw-emulator.js";
import {
  expectResolvedWithReclaim,
  walletLovelace,
} from "./support/own-thread-reclaim-expectations.js";
import {
  type Scene,
  setUpScene,
} from "./support/validation-trace-dispute-open-scene.js";
import {
  fundedSecondProver,
  runTheirRemoval,
  stageOf,
} from "./support/validation-trace-dispute-other-prover.js";
import { recordedRemoval } from "./support/validation-trace-dispute-removal-l1.js";
import {
  makeRunner,
  type Runner,
  runUntil,
} from "./support/validation-trace-dispute-runner.js";
import { RELEASE_FINALITY_POLICY } from "./workflow.make-adapter.js";

const FINAL_DEPTH = RELEASE_FINALITY_POLICY.automaticRecoveryMaxDepth + 2;

/** Our run waits here, its thread at the opener, until the test lets it on. */
const OUR_OPEN_HELD = "our open is held by the test";

describe("validation-trace dispute runner: another prover removes the block while our thread stands at the opener", () => {
  let recorder: ReturnType<typeof recordCrossBlockRawEmulator>;
  let scene: Scene;
  let ours: Runner;
  let theirs: Runner;
  let ourThread: string;
  let theirCase: string;
  const hold = { open: true };

  beforeAll(async () => {
    // Before the scene, so the raw L1 view has the whole history.
    recorder = recordCrossBlockRawEmulator();
    scene = await setUpScene();
    const { h } = scene;
    const { headerHash } = scene.failing.evidence;
    // Another prover, funded from ours, with its own wallet and key.
    const { lucid, signer } = await fundedSecondProver(h);
    const ourRemoval = await recordedRemoval(scene, recorder);
    const theirRemoval = await recordedRemoval(
      scene,
      recorder,
      signer.paymentKeyHash,
    );
    ours = makeRunner(scene, {
      removal: ourRemoval.removal,
      terminalVerifier: ourRemoval.terminalVerifier(headerHash),
      // Our run Inits, then stops short of its Open while the test holds it.
      wrap: (adapter) => ({
        ...adapter,
        observe: async (context) => {
          const observed = await adapter.observe(context);
          return hold.open &&
            observed.kind === "action_required" &&
            observed.action.input.stage === "open"
            ? { kind: "pending", reason: OUR_OPEN_HELD }
            : observed;
        },
      }),
    });
    theirs = makeRunner(scene, {
      prover: { lucid, signer },
      removal: theirRemoval.removal,
      terminalVerifier: theirRemoval.terminalVerifier(headerHash),
    });
    await runUntil(ours, scene.failing, OUR_OPEN_HELD);
    ourThread = (await stageOf(ours, "init"))!.outputs[0]!.outRef;
    await runUntil(theirs, scene.failing, VALIDATION_TRACE_CASE_OPEN);
    theirCase = (await stageOf(theirs, "verify_source"))!.outputs[0]!.outRef;
  }, 1_800_000);

  afterAll(() => recorder?.restore());

  it("cancels our opener thread to our wallet past rollback recovery, then resolves by their record", async () => {
    const { h, chain } = scene;
    const lucid = h.proverLucid;
    const [liveCase] = await lucid.utxosByOutRef([parseOutRefLabel(theirCase)]);
    const deadline = validationTraceDefenseDeadlineMs(
      Data.from(liveCase!.datum!, SDK.Case),
    );
    h.emulator.awaitSlot(
      lucid.unixTimeToSlot(deadline) - lucid.currentSlot() + 1,
    );
    const clock = vi
      .spyOn(Date, "now")
      .mockImplementation(() => h.emulator.now());
    const submit = h.emulator.submitTx.bind(h.emulator);
    try {
      // They convict their case and remove the block against their record.
      const theirResult = await runTheirRemoval(theirs, scene);
      const theirRecord = (await stageOf(theirs, "close"))!.outputs[0]!.outRef;

      // Our thread still stands at the opener, and our run is let on.
      const [thread] = await lucid.utxosByOutRef([parseOutRefLabel(ourThread)]);
      expect(thread?.address).toBe(chain.opener.spendingScriptAddress);
      const threadLovelace = thread!.assets.lovelace!;
      hold.open = false;
      const sent: string[] = [];
      h.emulator.submitTx = async (cbor: string) => {
        sent.push(cbor);
        return await submit(cbor);
      };

      // The removal is still within rollback recovery: nothing is sent.
      expect(await ours.runOnce(scene.failing)).toMatchObject({
        kind: "pending",
        reason: expect.stringContaining(
          `header removal awaits release finality before our thread ${ourThread} is reclaimed`,
        ),
      });
      expect(sent).toEqual([]);

      h.emulator.awaitBlock(FINAL_DEPTH);
      const before = await walletLovelace(lucid);
      // Past the removal's rollback recovery: the opener's Cancel is sent.
      expect((await ours.runOnce(scene.failing)).kind).toBe("pending");
      expect(sent).toHaveLength(1);
      const reclaim = CML.Transaction.from_cbor_hex(sent[0]!);
      const reclaimTxHash = CML.hash_transaction(reclaim.body()).to_hex();

      // Landed in the block that run ended with: the run resolves.
      const result = await ours.runOnce(scene.failing);

      // One transaction of ours: the opener's Cancel of our thread, which
      // paid the thread's lovelace back to our wallet less its fee.
      expect(sent).toHaveLength(1);
      expect(await walletLovelace(lucid)).toBe(
        before + threadLovelace - reclaim.body().fee(),
      );
      expect(await lucid.utxosByOutRef([parseOutRefLabel(ourThread)])).toEqual(
        [],
      );
      expectResolvedWithReclaim(result, ourThread, reclaimTxHash);
      if (result.kind !== "resolved_by_another_record") return;
      expect(result.resolution).toMatchObject({
        removalTxHash: theirResult.terminal.correction.removalTxHash,
        referencedProofTokenOutRef: theirRecord,
      });
    } finally {
      h.emulator.submitTx = submit;
      clock.mockRestore();
    }
  }, 900_000);
});
