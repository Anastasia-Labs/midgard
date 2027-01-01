/**
 * What an event-ledger refusal means to a trace-relative family that reads a
 * block's ledgers through the shared walk (`ledgerBeforeTraceStep`), and
 * which family's finding discharges it:
 *
 * - a rejected normal step changes nothing, and is itself convicted by
 *   l2TxMistag (tests/l2-tx-mistag.test.ts:116);
 * - an absent spend input wants that step's spend-input proof, which
 *   non-existent-input gives (tests/predecessor-replay.test.ts:137);
 * - an absent withdrawal input wants the same, which withdrawal-mistag or
 *   double-withdraw gives at its leaf
 *   (tests/replay-prerequisite.withdrawal-replay-prerequisites.ts:73,93);
 * - a step out of phase order wants its transition proof, which the
 *   transition-trace phase band discharges
 *   (tests/transition-trace-phase-band.test.ts:115); a misplaced deposit's
 *   band fault is structural, so the header classifier seals it before any
 *   family replays the block
 *   (tests/header-classifier.transition-trace-structural-route.test.ts:318);
 * - an output the ledger already holds is refused by name;
 * - an output that is not a canonical ledger entry wants its step's field
 *   shape proof, which transaction-output-non-canonical gives.
 */
import * as SDK from "@al-ft/midgard-sdk/core";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  ledgerBeforeStep,
  ledgerBeforeTraceStep,
} from "../src/event-ledger.ledger.js";
import { canonicalBlockEvidenceFromVerifiedPayload } from "../src/evidence/canonical-block-evidence.js";
import { type LedgerEntry } from "../src/ledger-at.js";
import { detectTransitionTraceFaults } from "../src/transition-trace/detect.detect-single-ledger-transitions.js";
import {
  isStructurallyInconsistent,
  transitionTraceCanonicalDetections,
} from "../src/transition-trace/replay-authority.canonical-detections.js";
import { WITHDRAWAL_MISTAG_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.create-complete-canonical-replay-union.js";
import { NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.detect-double-withdraws.js";
import {
  DOUBLE_WITHDRAW_COMPLETE_CANONICAL_REPLAY,
  L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY,
  NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
  TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
} from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { assertReplayPrerequisiteCovered } from "../src/workflow/replay-prerequisite.js";
import {
  authenticatedHeaderObservation,
  buildFixtureTransaction,
  type FixtureTransactionInput,
  outRefCbor,
} from "./helpers/canonical-block-evidence-fixture.js";
import {
  block,
  NATIVE,
  OTHER,
  prerequisites,
  SPENT,
  type Step,
} from "./helpers/event-ledger-committed-steps.js";
import {
  hex,
  outRef,
  withdrawalOf,
} from "./helpers/event-ledger-seeded-blocks.js";
import { inputExistenceChronologyFixture } from "./helpers/input-existence-chronology-fixture.js";
import { buildForcedAndL2Block } from "./support/transition-trace-phase-band.forced-and-l2-block.js";
import {
  buildPayloadFixture,
  depositEventKey,
  reconstruct,
  withdrawalEventKey,
} from "./transition-trace-challenger.build-payload-fixture.js";
import {
  depositInfo,
  encodedEntry,
  eventToStepEntry,
  outRef as sourceRef,
  withdrawalInfo,
} from "./transition-trace-challenger.native-material.js";

/** An accepted transaction whose reference input carries a native script
 * that does not decode: a native-script-decoding wrongful acceptance. */
const nativeFault = (spend: Buffer = SPENT.outRef): Step => ({
  input: {
    spendInputs: [spend],
    referenceInputs: [NATIVE.outRef],
    outputs: [makeOutput(1_000_000n)],
    fee: 7n,
  },
  applied: true,
});

const rejected = (applied: boolean): Step => ({
  input: { validity: "TxIsInvalid", spendInputs: [OTHER.outRef], fee: 5n },
  applied,
});

describe("a rejected normal step in the event ledger", () => {
  it("changes nothing, so a later native fault stays challengeable, and l2TxMistag convicts the step", async () => {
    const fixture = await block([rejected(false), nativeFault()]);
    expect(
      (await fixture.replay([NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY]))
        .detections,
    ).toMatchObject([
      {
        detectionId: `native-script-decoding:0:${fixture.position(1)}:1:0`,
      },
    ]);
    expect(
      (await fixture.replay([L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY]))
        .detections,
    ).toMatchObject([
      { violationId: "l2-tx-mistag", position: fixture.position(0) },
    ]);
    const { detections, classification } = await fixture.replay([
      NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
      L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY,
    ]);
    expect(detections).toHaveLength(2);
    expect(classification).toMatchObject({
      decision: "fault_detected",
      selected: { violationId: "l2-tx-mistag", position: fixture.position(0) },
    });
  });

  it("gives a rejected step the ledger before it, which its no-op leaves to the next step", async () => {
    const fixture = await block([rejected(false), nativeFault()]);
    const own = await fixture.before(0);
    expect(own.root).toBe(fixture.evidence.header.prevUtxosRoot);
    expect(
      (await own.read([OTHER.outRef])).get(hex(OTHER.outRef))!.output,
    ).toBeDefined();
    expect((await fixture.before(1)).root).toBe(own.root);
  });

  it("refuses a rejected step whose committed root changed, and l2TxMistag's finding at it discharges the refusal", async () => {
    const fixture = await block([rejected(true), nativeFault()]);
    await expect(fixture.before(1)).rejects.toMatchObject({
      reason: "post_root_changed",
      step: 0n,
    });
    expect(
      await prerequisites(() =>
        fixture.replay([NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY]),
      ),
    ).toEqual([
      { eventKey: fixture.key(0), prerequisite: "prior_transition_effect" },
    ]);
    expect(
      (
        await fixture.replay([
          NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
          L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY,
        ])
      ).classification,
    ).toMatchObject({
      decision: "fault_detected",
      selected: { violationId: "l2-tx-mistag", position: fixture.position(0) },
    });
  });
});

describe("an output the event ledger already holds", () => {
  it("is refused by name at its step, never overwritten", async () => {
    const creator: FixtureTransactionInput = {
      spendInputs: [SPENT.outRef],
      outputs: [makeOutput(4_000_000n)],
      fee: 3n,
    };
    const held: LedgerEntry = {
      outRef: outRef(buildFixtureTransaction(creator).txId),
      output: makeOutput(5_000_000n),
    };
    const fixture = await block(
      [{ input: creator, applied: true }, nativeFault(OTHER.outRef)],
      [NATIVE, SPENT, OTHER, held],
    );
    await expect(fixture.before(1)).rejects.toMatchObject({
      reason: "transaction_output_already_present",
      step: 0n,
    });
    expect(
      await prerequisites(() =>
        fixture.replay([NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY]),
      ),
    ).toEqual([
      { eventKey: fixture.key(0), prerequisite: "prior_transition_effect" },
    ]);
  });
});

describe("an output that is not a canonical ledger entry", () => {
  it("wants its step's field-shape proof, which transaction-output-non-canonical gives", async () => {
    const fixture = await block([
      {
        input: {
          spendInputs: [SPENT.outRef],
          outputs: [Buffer.from("a0", "hex")],
          fee: 3n,
        },
        applied: false,
      },
      nativeFault(OTHER.outRef),
    ]);
    await expect(fixture.before(1)).rejects.toMatchObject({
      step: 0n,
      message: expect.stringContaining("not a canonical ledger entry"),
    });
    expect(
      await prerequisites(() =>
        fixture.replay([NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY]),
      ),
    ).toEqual([
      { eventKey: fixture.key(0), prerequisite: "representable_field_shape" },
    ]);
    expect(
      (
        await fixture.replay([
          NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
          TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
        ])
      ).classification,
    ).toMatchObject({
      decision: "fault_detected",
      selected: {
        violationId: "transaction-output-non-canonical",
        position: fixture.position(0),
      },
    });
  });
});

describe("an absent input in the event ledger", () => {
  it("wants the step's spend-input proof, which non-existent-input gives", async () => {
    const fixture = await block([
      {
        input: { spendInputs: [outRefCbor(0xaf, 0n)], fee: 3n },
        applied: true,
      },
      nativeFault(),
    ]);
    await expect(fixture.before(1)).rejects.toMatchObject({
      reason: "transaction_input_absent",
      step: 0n,
    });
    expect(
      await prerequisites(() =>
        fixture.replay([NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY]),
      ),
    ).toEqual([
      { eventKey: fixture.key(0), prerequisite: "present_spend_input" },
    ]);
    expect(
      (
        await fixture.replay([
          NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY,
          NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
        ])
      ).classification,
    ).toMatchObject({
      decision: "fault_detected",
      selected: {
        violationId: "non-existent-input",
        position: fixture.position(0),
      },
    });
  });

  it("wants a payable withdrawal's spend-input proof, which a withdrawal finding at its leaf gives", async () => {
    const withdrawal = withdrawalOf(0x5f, true).committed;
    const fixture = await inputExistenceChronologyFixture(
      "withdrawal_untouched",
      0,
      undefined,
      withdrawal,
    );
    const [failure] = await prerequisites(() =>
      ledgerBeforeTraceStep(
        fixture.evidence.reconstruction,
        fixture.targetStep,
        fixture.predecessor,
      ),
    );
    expect(failure).toEqual({
      eventKey: withdrawal.eventKey,
      prerequisite: "present_spend_input",
    });
    const detections = [
      ...(
        await WITHDRAWAL_MISTAG_COMPLETE_CANONICAL_REPLAY.replay(
          fixture.evidence,
          fixture.context,
        )
      ).detections,
      ...(
        await DOUBLE_WITHDRAW_COMPLETE_CANONICAL_REPLAY.replay(fixture.evidence)
      ).detections,
    ];
    expect(() =>
      assertReplayPrerequisiteCovered(
        fixture.evidence,
        {
          headerHash: fixture.evidence.headerHash,
          eventKeyCbor: Data.to(failure!.eventKey, SDK.EventKey),
          prerequisite: failure!.prerequisite,
        },
        detections,
      ),
    ).not.toThrow();
  });
});

describe("a step out of phase order in the event ledger", () => {
  it("wants the misplaced step's transition proof, which the phase band discharges", async () => {
    const fixture = await buildForcedAndL2Block({ forcedLast: true });
    const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
      observation: authenticatedHeaderObservation(fixture),
      payloadEnvelopeCbor: fixture.payloadEnvelopeCbor,
      daProvenance: {
        trustClass: "public_or_permissionless_da",
        sourceId: "test/event-ledger-phase-order",
        grade: "security",
      },
    });
    const [l2, forced] = [0n, 1n].map(
      (index) => evidence.reconstruction.transitionTrace[Number(index)]!.value,
    );
    expect([l2!.phase, forced!.phase]).toEqual([
      "L2Transaction",
      "ForcedTransaction",
    ]);
    await expect(
      ledgerBeforeStep({
        block: evidence,
        eventKey: forced!.event_key,
        stepIndex: 1n,
      }),
    ).rejects.toMatchObject({ reason: "phase_order_changed", step: 0n });
    const [failure] = await prerequisites(() =>
      ledgerBeforeTraceStep(evidence.reconstruction, 1n),
    );
    expect(failure).toEqual({
      eventKey: l2!.event_key,
      prerequisite: "prior_transition_effect",
    });
    const band = transitionTraceCanonicalDetections(
      evidence,
      await detectTransitionTraceFaults(evidence.reconstruction),
    );
    expect(band.map(({ detectionId }) => detectionId)).toEqual([
      "transition-trace:0:eventToStepMismatch",
      "transition-trace:1:eventToStepMismatch",
    ]);
    expect(() =>
      assertReplayPrerequisiteCovered(
        evidence,
        {
          headerHash: evidence.headerHash,
          eventKeyCbor: Data.to(failure!.eventKey, SDK.EventKey),
          prerequisite: failure!.prerequisite,
        },
        band,
      ),
    ).not.toThrow();
  });
});

describe("a deposit stepped before an earlier phase's event", () => {
  it("wants the deposit's transition proof, and its phase-band fault is structural", async () => {
    const [withdrawalId, depositId] = [sourceRef(21), sourceRef(22)];
    const events = [
      [depositEventKey(depositId), "Deposit"],
      [withdrawalEventKey(withdrawalId), "Withdrawal"],
    ] as const;
    const reconstruction = await reconstruct(
      await buildPayloadFixture({
        withdrawals: [
          encodedEntry({
            key: withdrawalId,
            keySchema: SDK.OutputReference as never,
            value: withdrawalInfo(20),
            valueSchema: SDK.WithdrawalInfoSchema,
          }),
        ],
        deposits: [
          encodedEntry({
            key: depositId,
            keySchema: SDK.OutputReference as never,
            value: depositInfo(40),
            valueSchema: SDK.DepositInfoSchema,
          }),
        ],
        steps: events.map(([event_key, phase], index) => ({
          schema_version: 1n,
          step_index: BigInt(index),
          event_key,
          phase,
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        })),
        eventToStep: events.map(([eventKey, phase], index) =>
          eventToStepEntry(eventKey, { step_index: BigInt(index), phase }),
        ),
      }),
    );
    const [deposit] = events.map(([eventKey]) => eventKey);
    expect(
      await prerequisites(() => ledgerBeforeTraceStep(reconstruction, 1n)),
    ).toEqual([{ eventKey: deposit, prerequisite: "prior_transition_effect" }]);
    // Each step lies in the other's band. Such a block never reaches the
    // replay union: the header classifier seals the band fault first.
    const detections = await detectTransitionTraceFaults(reconstruction);
    expect(
      detections
        .filter(({ invariant }) => invariant === "event_to_step_phase_band")
        .map(({ kind, buildable }) => ({ kind, buildable })),
    ).toEqual(
      [0, 1].map(() => ({ kind: "eventToStepMismatch", buildable: true })),
    );
    expect(isStructurallyInconsistent(detections)).toBe(true);
  });
});
