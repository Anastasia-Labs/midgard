import {
  EMPTY_NULL_ROOT,
  materializeMidgardNativeTxFromCanonical,
  MIDGARD_NATIVE_NETWORK_ID_NONE,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Constr, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { scriptIntegrityHashMissingFieldRequirement } from "../src/script-integrity-hash-missing/actuator.script-integrity-hash-missing-field-requirement.js";
import {
  admitScriptIntegrityHashMissingArtifact,
  testingOnlyScriptIntegrityHashMissingArtifact,
} from "../src/script-integrity-hash-missing/artifact.js";
import {
  prepareScriptIntegrityHashMissingEvidence,
  type ScriptIntegrityHashMissingEvidence,
  scriptIntegrityHashMissingFaultHolds,
  scriptIntegrityHashMissingUsesDirectNonEmptyHash,
} from "../src/script-integrity-hash-missing/family.js";
import { detectScriptIntegrityHashMissingFromReconstruction } from "../src/script-integrity-hash-missing/replay.js";
import { ScriptIntegritySpendRedeemers } from "../src/script-integrity-hash-missing/schemas.js";
import { scriptIntegrityHashMissingUsesDirectRoute } from "../src/script-integrity-hash-missing/staged-plan.js";
import { buildDecodingBlockFixture } from "./support/native-script-decoding-emulator.build-decoding-block-fixture.js";

const TX_ID = "42".repeat(32);
const HEADER = "33".repeat(28);

const acceptedEvidence = (
  overrides: Partial<ScriptIntegrityHashMissingEvidence> = {},
): ScriptIntegrityHashMissingEvidence => ({
  finding: {
    category: "scriptIntegrityHashMissing",
    headerHash: HEADER,
    transactionId: TX_ID,
    direction: "wrongfulAcceptance",
    source: "accepted",
    rejectionReason: null,
  },
  subject: acceptedVerdictSubject(TX_ID),
  nativeTxCompactCbor: "80",
  witnessSetCompactCbor: "80",
  fieldPreimageLengthsCbor: "80",
  scriptWitnessesPreimageCbor: "80",
  redeemersPreimageCbor: "81",
  scriptIntegrityHash: EMPTY_NULL_ROOT.toString("hex"),
  scriptLanguages: [3],
  redeemerCount: 0,
  ...overrides,
});

describe("scriptIntegrityHashMissing V1", () => {
  it("matches canonical Phase-A semantics in both decisive effectful arms", () => {
    expect(scriptIntegrityHashMissingFaultHolds(acceptedEvidence())).toBe(true);
    expect(
      scriptIntegrityHashMissingFaultHolds(
        acceptedEvidence({ scriptLanguages: [0], redeemerCount: 1 }),
      ),
    ).toBe(true);
    expect(
      scriptIntegrityHashMissingFaultHolds(
        acceptedEvidence({ scriptLanguages: [0], redeemerCount: 0 }),
      ),
    ).toBe(false);
    expect(
      scriptIntegrityHashMissingFaultHolds(
        acceptedEvidence({ scriptIntegrityHash: "01".repeat(32) }),
      ),
    ).toBe(false);
  });

  it("refuses one-coordinate and source mutations before submission", () => {
    expect(() =>
      prepareScriptIntegrityHashMissingEvidence(
        acceptedEvidence({
          subject: acceptedVerdictSubject("99".repeat(32)),
        }),
      ),
    ).toThrow(/transaction differs/);
    expect(() =>
      prepareScriptIntegrityHashMissingEvidence(
        acceptedEvidence({
          finding: { ...acceptedEvidence().finding, source: "forced" },
        }),
      ),
    ).toThrow(/source\/direction differs/);
  });

  it("takes the direct route only when both fields fit its item cap and byte budget", () => {
    const small = {
      scriptItemCount: 1,
      redeemerItemCount: 64,
      fieldBytes: 900,
    };
    expect(scriptIntegrityHashMissingUsesDirectRoute(small)).toBe(true);
    // One redeemer past the cap has no direct route however small the bytes.
    expect(
      scriptIntegrityHashMissingUsesDirectRoute({
        ...small,
        redeemerItemCount: 65,
      }),
    ).toBe(false);
    expect(
      scriptIntegrityHashMissingUsesDirectRoute({
        ...small,
        scriptItemCount: 65,
      }),
    ).toBe(false);
    expect(
      scriptIntegrityHashMissingUsesDirectRoute({
        ...small,
        fieldBytes: 15_149,
      }),
    ).toBe(false);
    expect(() =>
      scriptIntegrityHashMissingUsesDirectRoute({
        ...small,
        redeemerItemCount: -1,
      }),
    ).toThrow(/negative/);
  });

  it("covers maximum evidence counts without changing the decisive rule", () => {
    const languages = Array.from({ length: 224 }, (_, index) =>
      index === 223 ? 128 : 0,
    ) as (0 | 128)[];
    expect(
      scriptIntegrityHashMissingFaultHolds(
        acceptedEvidence({ scriptLanguages: languages, redeemerCount: 224 }),
      ),
    ).toBe(true);
    expect(() =>
      scriptIntegrityHashMissingFaultHolds(
        acceptedEvidence({ redeemerCount: -1 }),
      ),
    ).toThrow(/non-negative/);
  });

  it("wires Dir-B non-empty script_integrity_hash to step_03 Arm 2 DirectNonEmptyHash without opening fields 6 or 8", () => {
    const orderKey = { transactionId: "11".repeat(32), outputIndex: 0n };
    const forcedNonEmpty: ScriptIntegrityHashMissingEvidence = {
      finding: {
        category: "scriptIntegrityHashMissing",
        headerHash: HEADER,
        transactionId: TX_ID,
        direction: "wrongfulRejection",
        source: "forced",
        rejectionReason: "ScriptIntegrityHashMissing",
      },
      subject: forcedVerdictSubject({
        transactionId: TX_ID,
        sourceKey: orderKey,
        rejectionReason: "ScriptIntegrityHashMissing",
      }),
      nativeTxCompactCbor: "80",
      witnessSetCompactCbor: "80",
      fieldPreimageLengthsCbor: "80",
      // Malformed fields 6 & 8: DirectNonEmptyHash never opens them.
      scriptWitnessesPreimageCbor: "ff",
      redeemersPreimageCbor: "00",
      scriptIntegrityHash: "01".repeat(32),
      scriptLanguages: [],
      redeemerCount: 0,
      forcedLeaf: {
        eventKey: { ForcedTransactionEventKey: { tx_order_id: orderKey } },
        eventKeyFingerprint: "forced:0",
        leaf: {
          tx_id: TX_ID,
          submitted_source: {
            compact_cbor: "80",
            witness_set_compact_cbor: "80",
            field_preimage_lengths_cbor: "80",
          },
          verdict: {
            ForcedTxInvalid: { reason: "ScriptIntegrityHashMissing" },
          },
        },
        fullTransactionCbor: Buffer.from("80", "hex"),
        membership: {
          key: orderKey,
          value: {
            tx_id: TX_ID,
            submitted_source: {
              compact_cbor: "80",
              witness_set_compact_cbor: "80",
              field_preimage_lengths_cbor: "80",
            },
            verdict: {
              ForcedTxInvalid: { reason: "ScriptIntegrityHashMissing" },
            },
          },
          proof: [],
          phas_root: "00".repeat(32),
        },
      } as never,
    };
    expect(
      scriptIntegrityHashMissingUsesDirectNonEmptyHash(forcedNonEmpty),
    ).toBe(true);
    expect(
      scriptIntegrityHashMissingUsesDirectNonEmptyHash(acceptedEvidence()),
    ).toBe(false);
    expect(
      scriptIntegrityHashMissingUsesDirectNonEmptyHash({
        ...forcedNonEmpty,
        scriptIntegrityHash: EMPTY_NULL_ROOT.toString("hex"),
      }),
    ).toBe(false);

    const artifact = testingOnlyScriptIntegrityHashMissingArtifact({
      detectionId: `script-integrity-hash-missing:forced:0:${TX_ID}:wrongfulRejection`,
      evidence: forcedNonEmpty,
      source: {
        header: {} as never,
        nativeTxCompactCbor: "80",
        witnessSetCompactCbor: "80",
        forcedDirection: 1n,
      },
    });
    const admitted = admitScriptIntegrityHashMissingArtifact(artifact);
    expect(admitted.staged).toBeNull();
    expect(admitted.scriptPlan).toBeNull();
    expect(admitted.redeemerPlan).toBeNull();
    expect(
      scriptIntegrityHashMissingFieldRequirement({
        actionStage: "step_03",
        artifact,
        owner: "00".repeat(28),
      }),
    ).toBeNull();

    const encoded = Data.to(
      {
        Continue: [
          {
            DirectNonEmptyHash: {
              input_index: 0n,
              output_index: 1n,
              native_tx_compact_cbor: "80",
            },
          },
        ],
      } as never,
      ScriptIntegritySpendRedeemers[2] as never,
    );
    const decoded = Data.from(encoded);
    expect(decoded).toEqual(new Constr(1, [new Constr(2, [0n, 1n, "80"])]));
  });

  it("detects Dir-B non-empty script_integrity_hash in replay even when fields 6 and 8 are malformed", async () => {
    const emptyList = Buffer.from("80", "hex");
    const nativeTx = materializeMidgardNativeTxFromCanonical({
      version: MIDGARD_NATIVE_TX_VERSION,
      validity: "TxIsValid",
      body: {
        spendInputsPreimageCbor: emptyList,
        referenceInputsPreimageCbor: emptyList,
        outputsPreimageCbor: emptyList,
        requiredObserversPreimageCbor: emptyList,
        requiredSignersPreimageCbor: emptyList,
        mintPreimageCbor: emptyList,
        scriptIntegrityHash: Buffer.alloc(32, 1),
        auxiliaryDataHash: Buffer.alloc(32),
        fee: 2_000n,
        validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
        validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
        networkId: MIDGARD_NATIVE_NETWORK_ID_NONE,
      },
      witnessSet: {
        addrTxWitsPreimageCbor: emptyList,
        // Valid 1-item byte-list preimage carrying a malformed versioned script `0xff`.
        scriptTxWitsPreimageCbor: Buffer.from("8141ff", "hex"),
        redeemerTxWitsPreimageCbor: emptyList,
      },
    });
    const block = await buildDecodingBlockFixture({
      operatorVkey: "aa".repeat(28),
      startTime: 1_000_000n,
      priorLedgerRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      subject: {
        kind: "forced",
        nativeTx,
        orderKey: { transactionId: "ab".repeat(32), outputIndex: 0n },
        verdict: { ForcedTxInvalid: { reason: "ScriptIntegrityHashMissing" } },
      },
    });
    const detections = detectScriptIntegrityHashMissingFromReconstruction({
      headerHash: block.reconstruction.headerHash,
      reconstruction: block.reconstruction,
    });
    expect(
      detections.map(({ direction, source, transactionId }) => ({
        direction,
        source,
        transactionId,
      })),
    ).toEqual([
      {
        direction: "wrongfulRejection",
        source: "forced",
        transactionId: block.nativeTxId,
      },
    ]);
  });
});
