import { computeHash28, computeMidgardNativeTxId } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type DaBlockEntry,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { canonicalBlockEvidenceFromVerifiedPayload } from "../src/evidence/canonical-block-evidence.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import {
  parseValueConservationDetection,
  prepareValueConservationArtifact,
  VALUE_NOT_PRESERVED_REJECTION_VIOLATION,
  VALUE_NOT_PRESERVED_VIOLATION,
} from "../src/value-not-preserved/replay.js";
import { ConservationClaim } from "../src/value-not-preserved/union-schemas.js";
import { admitCompleteCanonicalReplayPredecessor } from "../src/workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import { VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.create-complete-canonical-replay-union.js";
import {
  authenticatedHeaderObservation,
  buildCanonicalBlockFixture,
} from "./helpers/canonical-block-evidence-fixture.js";
import { buildDecodingBlockFixture } from "./support/native-script-decoding-emulator.build-decoding-block-fixture.js";
import { ledgerAfter, ledgerAtAfter } from "./support/predecessor-ledger.js";
import {
  buildValueNotPreservedFixture,
  vnpOutput,
  vnpOutRef,
  vnpValue,
} from "./support/value-not-preserved-emulator.build-value-not-preserved-fixture.js";
const provenance = {
  trustClass: "public_or_permissionless_da",
  sourceId: "test/value-conservation-retained-da",
  grade: "security",
} as const;
const fixture = async (
  forced: boolean,
  balanced: boolean,
  forcedVerdict: "ForcedTxValid" | "ValueNotPreserved" = "ValueNotPreserved",
) => {
  const value = await buildValueNotPreservedFixture({
    spentInputs: [
      { input: vnpOutRef("11", 0), spentValue: vnpValue(5_000_000n) },
    ],
    outputs: [
      vnpOutput({
        value: vnpValue(
          balanced
            ? 4_000_000n
            : forcedVerdict === "ForcedTxValid"
              ? 104_000_000n
              : 4_000_001n,
        ),
      }),
    ],
  });
  const predecessorFixture = await buildCanonicalBlockFixture({
    transactions: [],
    utxos: value.ledger.spentInputs.map((spent) => ({
      key: Buffer.from(
        SDKFraudProof.encodeMidgardTxInputCanonical(spent.input),
      ),
      value: Buffer.from(spent.outputCbor, "hex"),
    })),
  });
  const base = await buildDecodingBlockFixture({
    operatorVkey: "aa".repeat(28),
    startTime: 1_000_000n,
    priorLedgerRoot: predecessorFixture.header.utxosRoot,
    subject: forced
      ? {
          kind: "forced",
          nativeTx: value.nativeTx,
          orderKey: { transactionId: "bb".repeat(32), outputIndex: 0n },
          verdict:
            forcedVerdict === "ForcedTxValid"
              ? "ForcedTxValid"
              : { ForcedTxInvalid: { reason: "ValueNotPreserved" } },
        }
      : { kind: "normal", nativeTx: value.nativeTx },
  });
  const header = {
    ...base.header,
    prevHeaderHash: predecessorFixture.headerHash,
    prevUtxosRoot: predecessorFixture.header.utxosRoot,
    utxosRoot: predecessorFixture.header.utxosRoot,
  };
  const headerHash = computeHash28(SDK.encodeHeaderCbor(header)).toString(
    "hex",
  );
  const payloadEnvelopeCbor = await daBlockEnvelope({ ...base.block, header });
  const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation(predecessorFixture, {
      header,
      headerHash,
    }),
    payloadEnvelopeCbor,
    daProvenance: provenance,
  });
  const predecessorEvidence = await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation(predecessorFixture),
    payloadEnvelopeCbor: predecessorFixture.payloadEnvelopeCbor,
    daProvenance: provenance,
  });
  const context = {
    predecessor: await admitCompleteCanonicalReplayPredecessor({
      ledgerAt: ledgerAtAfter(predecessorEvidence),
      currentEvidence: evidence,
    }),
  };
  const predecessor = await ledgerAfter(predecessorEvidence);
  return { evidence, predecessor, context };
};
describe("value conservation installed canonical replay", () => {
  it.each([true, false])(
    "authenticates predecessor and detects only the contradiction, forced=%s",
    async (forced) => {
      for (const balanced of [true, false]) {
        const { evidence, predecessor, context } = await fixture(
          forced,
          balanced,
        );
        const decision =
          await VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY.replay(
            evidence,
            context,
          );
        expect(decision.detections).toHaveLength(forced === balanced ? 1 : 0);
        expect(
          await prepareValueConservationArtifact({
            block: evidence,
            predecessor,
            sourceIndex: 0,
            forced,
          }),
        ).toEqual(forced === balanced ? expect.anything() : null);
        await expect(
          prepareValueConservationArtifact({
            block: evidence,
            sourceIndex: 0,
            forced,
          }),
        ).rejects.toThrow("the block starts from a non-empty ledger");
      }
    },
  );

  it("detects ForcedTxValid imbalance with ForcedAcceptedImbalance (Constr 2) and ignores balanced ForcedTxValid", async () => {
    const imbalanced = await fixture(true, false, "ForcedTxValid");
    const imbalancedDecision =
      await VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY.replay(
        imbalanced.evidence,
        imbalanced.context,
      );
    expect(imbalancedDecision.detections).toHaveLength(1);
    const detection = imbalancedDecision.detections[0]!;
    expect(detection.violationId).toBe(VALUE_NOT_PRESERVED_VIOLATION);
    expect(detection.detectionId).toBe(
      `${VALUE_NOT_PRESERVED_VIOLATION}:forced:0`,
    );
    expect(
      parseValueConservationDetection(
        detection.violationId,
        detection.detectionId,
      ),
    ).toEqual({ forced: true, sourceIndex: 0 });
    expect(
      parseValueConservationDetection(
        VALUE_NOT_PRESERVED_VIOLATION,
        `${VALUE_NOT_PRESERVED_VIOLATION}:2`,
      ),
    ).toEqual({ forced: false, sourceIndex: 2 });
    expect(
      parseValueConservationDetection(
        VALUE_NOT_PRESERVED_REJECTION_VIOLATION,
        `${VALUE_NOT_PRESERVED_REJECTION_VIOLATION}:1`,
      ),
    ).toEqual({ forced: true, sourceIndex: 1 });
    const artifact = await prepareValueConservationArtifact({
      block: imbalanced.evidence,
      predecessor: imbalanced.predecessor,
      sourceIndex: 0,
      forced: true,
    });
    expect(artifact).not.toBeNull();
    expect(Data.from(artifact!.claimCbor, ConservationClaim)).toEqual({
      ForcedAcceptedImbalance: {
        asset: "AdaAsset",
        direction: "ClaimedAssetInflated",
      },
    });

    const balanced = await fixture(true, true, "ForcedTxValid");
    const balancedDecision =
      await VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY.replay(
        balanced.evidence,
        balanced.context,
      );
    expect(balancedDecision.detections).toHaveLength(0);
    expect(
      await prepareValueConservationArtifact({
        block: balanced.evidence,
        predecessor: balanced.predecessor,
        sourceIndex: 0,
        forced: true,
      }),
    ).toBeNull();
  });
});

it.each([true, false])(
  "replays an earlier forced spend into the selected pre-state, forced=%s",
  async (forced) => {
    const prior = await buildValueNotPreservedFixture({
      spentInputs: [
        { input: vnpOutRef("11", 0), spentValue: vnpValue(5_000_000n) },
      ],
      outputs: [
        {
          ...vnpOutput({ value: vnpValue(4_000_000n) }),
          address: Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 0x99)]),
        },
      ],
    });
    const next = await buildValueNotPreservedFixture({
      spentInputs: [
        {
          input: {
            tx_id: computeMidgardNativeTxId(prior.nativeTx).toString("hex"),
            output_index: 0n,
          },
          spentValue: vnpValue(4_000_000n),
        },
      ],
      outputs: [
        vnpOutput({ value: vnpValue(forced ? 3_000_000n : 3_000_001n) }),
      ],
    });
    const ledgerFixture = async (value: typeof prior) =>
      await buildCanonicalBlockFixture({
        transactions: [],
        utxos: value.ledger.spentInputs.map((spent) => ({
          key: Buffer.from(
            SDKFraudProof.encodeMidgardTxInputCanonical(spent.input),
          ),
          value: Buffer.from(spent.outputCbor, "hex"),
        })),
      });
    const before = await ledgerFixture(prior);
    const after = await ledgerFixture(next);
    const first = await buildDecodingBlockFixture({
      operatorVkey: "aa".repeat(28),
      startTime: 1_000_000n,
      priorLedgerRoot: before.header.utxosRoot,
      subject: {
        kind: "forced",
        nativeTx: prior.nativeTx,
        orderKey: { transactionId: "aa".repeat(32), outputIndex: 0n },
        verdict: "ForcedTxValid",
      },
    });
    const second = await buildDecodingBlockFixture({
      operatorVkey: "aa".repeat(28),
      startTime: 1_000_000n,
      priorLedgerRoot: after.header.utxosRoot,
      subject: forced
        ? {
            kind: "forced",
            nativeTx: next.nativeTx,
            orderKey: { transactionId: "bb".repeat(32), outputIndex: 0n },
            verdict: { ForcedTxInvalid: { reason: "ValueNotPreserved" } },
          }
        : { kind: "normal", nativeTx: next.nativeTx },
    });
    const predecessor = await ledgerAfter(
      await canonicalBlockEvidenceFromVerifiedPayload({
        observation: authenticatedHeaderObservation(before),
        payloadEnvelopeCbor: before.payloadEnvelopeCbor,
        daProvenance: provenance,
      }),
    );
    for (const corruptPriorEffect of [false, true]) {
      const a = first.block;
      const b = second.block;
      const merge = (
        left: readonly DaBlockEntry[] = [],
        right: readonly DaBlockEntry[] = [],
      ): DaBlockEntry[] =>
        [...left, ...right].sort(([l], [r]) => l.localeCompare(r));
      const firstStep = Data.from(
        first.view.transition_trace[0]![1],
        SDK.TransitionStepSchema,
      );
      const secondStep = Data.from(
        second.view.transition_trace[0]![1],
        SDK.TransitionStepSchema,
      );
      const transition_trace: DaBlockEntry[] = [
        [
          Data.to(0n),
          Data.to(
            {
              ...firstStep,
              post_utxos_root: corruptPriorEffect
                ? before.header.utxosRoot
                : after.header.utxosRoot,
            },
            SDK.TransitionStepSchema,
          ),
        ],
        [
          Data.to(1n),
          Data.to({ ...secondStep, step_index: 1n }, SDK.TransitionStepSchema),
        ],
      ];
      const event_to_step = merge(
        a.eventToStep,
        (b.eventToStep ?? []).map(([key, value]) => [
          key,
          Data.to(
            { ...Data.from(value, SDK.EventToStepValueSchema), step_index: 1n },
            SDK.EventToStepValueSchema,
          ),
        ]),
      );
      const forced_transactions = [
        ...(a.forcedTransactions ?? []),
        ...(b.forcedTransactions ?? []),
      ].sort((l, r) => (l.key < r.key ? -1 : l.key > r.key ? 1 : 0));
      const root = async (
        domain: Parameters<typeof buildCountedRoot>[0],
        entries: readonly DaBlockEntry[],
      ) =>
        (
          await buildCountedRoot(
            domain,
            entries.map(([key, value]) => ({
              key: Buffer.from(key, "hex"),
              value: Buffer.from(value, "hex"),
            })),
          )
        ).root;
      const header = {
        ...second.header,
        prevHeaderHash: before.headerHash,
        prevUtxosRoot: before.header.utxosRoot,
        utxosRoot: after.header.utxosRoot,
        forcedTransactionCount: BigInt(forced_transactions.length),
        totalEventCount: 2n,
        transitionStepCount: 2n,
        forcedTransactionsRoot: await root(
          SDK.ROOT_DOMAINS.forcedTransactionsV1,
          forced_transactions.map(({ key, value }) => [key, value]),
        ),
        transitionTraceRoot: await root(
          SDK.ROOT_DOMAINS.transitionTrace,
          transition_trace,
        ),
        eventToStepRoot: await root(
          SDK.ROOT_DOMAINS.eventToStep,
          event_to_step,
        ),
        // The header pins the validation-trace pair to the empty tree.
        validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        validationTraceCount: 0n,
      };
      const headerHash = computeHash28(SDK.encodeHeaderCbor(header)).toString(
        "hex",
      );
      const payloadEnvelopeCbor = await daBlockEnvelope({
        ...b,
        header,
        forcedTransactions: forced_transactions,
        transitionTrace: transition_trace,
        eventToStep: event_to_step,
      });
      const block = await canonicalBlockEvidenceFromVerifiedPayload({
        observation: authenticatedHeaderObservation(before, {
          header,
          headerHash,
        }),
        payloadEnvelopeCbor,
        daProvenance: provenance,
      });
      const result = prepareValueConservationArtifact({
        block,
        predecessor,
        sourceIndex: forced ? 1 : 0,
        forced,
      });
      if (corruptPriorEffect)
        await expect(result).rejects.toMatchObject({
          name: "CanonicalReplayPrerequisiteError",
          failures: [
            {
              headerHash: block.headerHash,
              eventKeyCbor: Data.to(
                Data.from(transition_trace[0]![1], SDK.TransitionStep)
                  .event_key,
                SDK.EventKey,
              ),
              prerequisite: "prior_transition_effect",
            },
          ],
          detections: [],
        });
      else {
        const artifact = await result;
        expect(artifact).not.toBeNull();
        const step = Data.from(artifact!.transitionCbor, SDK.IndexedTraceProof);
        expect(step.value.step_index).toBe(1n);
        expect(step.value.pre_utxos_root).toBe(after.header.utxosRoot);
        expect(step.value.pre_utxos_root).not.toBe(before.header.utxosRoot);
      }
    }
  },
);
