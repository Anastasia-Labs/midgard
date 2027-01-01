/**
 * The maximum Plutus shapes of `outputReferenceScriptDecoding`, Init → record
 * → conviction on the registered chain, each in an output of exactly the
 * 16,384-byte consensus bound.
 *
 * - The densest Flat there is: version 1.1.0 and then `delay` after `delay`
 *   (four bits each) until the bytes run out, so Cardano refuses it only at
 *   its last bit. Its transaction spends a funded output and is otherwise
 *   valid, so the producer's first fault is the script, at the script-source
 *   phase (8). Recording it walks every node through the script-decode
 *   validator and its class stakers, and step 04 convicts its acceptance;
 *   every transaction is reported with its bytes and execution units.
 * - The shape whose record takes the most Walk transactions: constant lists
 *   nested 6 deep, each level holding an empty list ahead of the deeper list,
 *   the innermost holding 31 unit pair chains of depth 4 over `[()]`.
 *   It decodes, and step 04 convicts a rejection that called it undecodable,
 *   reading the `Decoded` record.
 *
 * The delay chain is recorded after Init, while the thread is open. The
 * Walk-heaviest record outlasts the emulator profile's block maturity on its
 * own, so it is recorded first, from the script alone, as a watcher can once
 * the forced transaction is visible, and the case then runs inside the window.
 * Its harness keeps the reference-script auth policy open for the longest
 * record the Walk gate allows on top of the default window, so the removal
 * references can still be published after it.
 */
import { acceptedVerdictSubject } from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import { prepareOutputReferenceScriptDecodingEvidence } from "../src/output-reference-script-decoding/output-reference-script-decoding.js";
import { plutusItemScriptDecode } from "../src/script-decode/item-record.js";
import {
  recordScriptDecode,
  type ScriptDecodeWalkReport,
} from "../src/script-decode/record.js";
import {
  commitAcceptedBlock,
  createMeasurementRecorder,
  makeOutputReferenceHarness,
  OUTPUT_REFERENCE_CATEGORY_ID,
  OUTPUT_REFERENCE_MAX_OUTPUT_BYTES,
} from "./support/output-reference-script-decoding-emulator.commit-accepted-block.js";
import { publishFamilyReferences } from "./support/output-reference-script-decoding-emulator.commit-forced-block.js";
import { makeOutputReferenceStages } from "./support/output-reference-script-decoding-emulator.make-output-reference-stages.js";
import { scriptDecodeDeploymentOf } from "./support/script-decode-emulator.js";
import {
  createTransactionJournal,
  maximumDelayChainReferenceScript,
  plutusReferenceOutput,
  producerVerdict,
  referenceScriptSubject,
} from "./support/script-decode-plutus-max-shape.js";

const MAX_TX_BYTES = 16_384;
const SCRIPT_SOURCE_PHASE = 8;

/** Every Walk fits the ledger's transaction limits. */
const expectWalksFit = (
  walks: readonly ScriptDecodeWalkReport[],
  limits: { readonly maxTxExMem: bigint; readonly maxTxExSteps: bigint },
) => {
  for (const walk of walks) {
    expect(walk.exUnits.mem).toBeLessThanOrEqual(limits.maxTxExMem);
    expect(walk.exUnits.steps).toBeLessThanOrEqual(limits.maxTxExSteps);
    expect(walk.txBytes).toBeLessThanOrEqual(MAX_TX_BYTES);
  }
};

describe("outputReferenceScriptDecoding Plutus maximum shape", () => {
  it("records the densest Plutus reference script of a 16,384-byte output after Init and convicts its acceptance, the producer's phase-8 first fault, through removal", async () => {
    const script = maximumDelayChainReferenceScript();
    const maximum = plutusReferenceOutput(script);
    expect(maximum).toHaveLength(OUTPUT_REFERENCE_MAX_OUTPUT_BYTES);
    const producerSubject = referenceScriptSubject(maximum);
    const verdict = await producerVerdict(producerSubject);

    const context = await makeOutputReferenceHarness();
    const { emulator, proverLucid } = context.harness;
    const journal = createTransactionJournal(emulator, proverLucid);
    const block = await commitAcceptedBlock(context, [
      producerSubject.nativeTx,
    ]);
    const [subject] = block.subjects;
    if (subject === undefined) throw new Error("accepted subject absent");
    const stages = makeOutputReferenceStages({
      context,
      fraudulentBlockOutRef: block.setup.fraudulentBlockOutRef,
      ...(await publishFamilyReferences(
        context,
        createMeasurementRecorder(),
        "output-reference-plutus-maximum",
      )),
    });
    const evidence = prepareOutputReferenceScriptDecodingEvidence({
      subject: acceptedVerdictSubject(subject.nativeTxId),
      outputIndex: 0n,
      canonicalTransactionCbor: subject.canonicalCbor,
    });
    expect(evidence.outputLength).toBe(OUTPUT_REFERENCE_MAX_OUTPUT_BYTES);
    expect(evidence.carriage).toBe("Certified");
    const decoded = plutusItemScriptDecode(
      Buffer.from(evidence.referenceScriptItemHex, "hex"),
    );
    if (decoded?.record.k !== "refused")
      throw new Error("the maximum script must be refused");
    // Refused at its very last bit: every node is walked.
    expect(decoded.record.bitOffset).toBe(decoded.scriptBytes.length * 8);
    expect(evidence.resultClass).toBe(100 + decoded.record.class);
    // The producer's first fault is the script, at the script-source phase.
    expect(verdict).toEqual({
      verdict: "rejected",
      reason: {
        PlutusScriptUndecodable: {
          item_kind: 1n,
          item_index: 0n,
          class: BigInt(decoded.record.class),
        },
      },
      phase: SCRIPT_SOURCE_PHASE,
    });

    const initialized = await journal.stage("init", () => stages.init());
    const s1 = await journal.stage("step 01", () =>
      stages.step01Accepted(initialized.result, evidence, subject.txInclusion),
    );
    const s2 = await journal.stage("step 02", () =>
      stages.step02(s1.result.nextThreadOutRef, evidence, subject),
    );
    const opened = {
      carriageUtxos: s2.result.carriageUtxos,
      certificateUtxo: s2.result.certificateUtxo,
    };
    const s3 = await journal.stage(
      "step 03",
      () => stages.step03Loop(s2.result.nextThreadOutRef, evidence),
      { summarize: true },
    );

    const recorded = await journal.stage(
      "record",
      () =>
        recordScriptDecode({
          lucid: proverLucid,
          deployment: scriptDecodeDeploymentOf(emulator),
          language: decoded.language,
          scriptBytes: decoded.scriptBytes,
        }),
      { summarize: true },
    );
    expect(recorded.record).toEqual(decoded.record);
    expectWalksFit(recorded.walks, proverLucid.config().protocolParameters!);
    expect(recorded.walks.length).toBeGreaterThan(20);

    const s4 = await journal.stage("step 04", () =>
      stages.step04(
        s3.threadOutRef,
        evidence,
        subject,
        opened,
        recorded.recordUtxo,
      ),
    );
    const s5 = await journal.stage("step 05", () =>
      stages.step05(s4.result.nextThreadOutRef, evidence),
    );
    expect(s5.result.closed).toBe(true);
    const s6 = await journal.stage("step 06 (proof mint)", () =>
      stages.step06(s5.result.nextThreadOutRef, evidence),
    );
    expect(s6.result.fraudProofUnit).toBeTruthy();
    const removal = await journal.stage("removal", () =>
      stages.remove(block.setup.headerHash),
    );
    expect(removal.result.fraudCategoryId).toBe(OUTPUT_REFERENCE_CATEGORY_ID);
    journal.report("kind 1 conviction");
  }, 7_200_000);
});
