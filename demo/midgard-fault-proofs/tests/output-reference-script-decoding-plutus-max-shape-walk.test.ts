/** `outputReferenceScriptDecoding` Plutus maximum-walk shape: records the most
 * Walk-heavy decodable script of a 16,384-byte output and convicts its
 * undecodable rejection through removal. */
import { forcedVerdictSubject } from "@al-ft/midgard-sdk/fraud-proof";
import { scriptDecodeRecordOfScript } from "@al-ft/midgard-validation/script-decode.step-walk";
import { describe, expect, it } from "vitest";

import {
  OutputReferenceScriptResultClasses,
  prepareOutputReferenceScriptDecodingEvidence,
} from "../src/output-reference-script-decoding/output-reference-script-decoding.js";
import { plutusItemScriptDecode } from "../src/script-decode/item-record.js";
import {
  recordScriptDecode,
  type ScriptDecodeWalkReport,
} from "../src/script-decode/record.js";
import {
  createMeasurementRecorder,
  makeOutputReferenceHarness,
  OUTPUT_REFERENCE_CATEGORY_ID,
  OUTPUT_REFERENCE_MAX_OUTPUT_BYTES,
  outputWithPlutusScript,
  subjectTransaction,
} from "./support/output-reference-script-decoding-emulator.commit-accepted-block.js";
import {
  commitForcedBlock,
  publishFamilyReferences,
} from "./support/output-reference-script-decoding-emulator.commit-forced-block.js";
import { makeOutputReferenceStages } from "./support/output-reference-script-decoding-emulator.make-output-reference-stages.js";
import { scriptDecodeDeploymentOf } from "./support/script-decode-emulator.js";
import {
  MAX_RECORD_AUTH_TIMELOCK_MS,
  WALK_CEILING,
} from "./support/script-decode-plutus-max-shape.js";
import { costliestNestedLists } from "./support/script-decode-walk-shapes.js";

const MAX_WALK_INNER = 31;
const MAX_TX_BYTES = 16_384;
const PLUTUS_V3 = 3;

const maxWalkOutputOfLength = (length: number) => {
  const outputOf = (count: number, last: number) =>
    outputWithPlutusScript(costliestNestedLists(count, last));
  let low = 1;
  let high = 140_000;
  while (low < high) {
    const middle = Math.floor((low + high + 1) / 2);
    if (outputOf(middle, MAX_WALK_INNER).length <= length) low = middle;
    else high = middle - 1;
  }
  for (const count of [low + 1, low]) {
    for (let last = MAX_WALK_INNER; last >= 0; last -= 1) {
      const script = costliestNestedLists(count, last);
      const output = outputWithPlutusScript(script);
      if (output.length === length) return { output, script };
    }
  }
  throw new Error(`no max-walk output of ${length.toString()} bytes`);
};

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

describe("outputReferenceScriptDecoding Plutus maximum-walk shape", () => {
  it("records the most Walk-heavy decodable script of a 16,384-byte output and convicts its undecodable rejection by the Decoded record through removal", async () => {
    const context = await makeOutputReferenceHarness({
      referenceScriptAuthTimelockMs: MAX_RECORD_AUTH_TIMELOCK_MS,
    });
    const { emulator, proverLucid } = context.harness;
    const { output: maximum, script } = maxWalkOutputOfLength(
      OUTPUT_REFERENCE_MAX_OUTPUT_BYTES,
    );

    const recorded = await recordScriptDecode({
      lucid: proverLucid,
      deployment: scriptDecodeDeploymentOf(emulator),
      language: PLUTUS_V3,
      scriptBytes: script,
    });
    expect(recorded.record).toEqual(
      scriptDecodeRecordOfScript(PLUTUS_V3, script),
    );
    expect(recorded.record?.k).toBe("decoded");
    expectWalksFit(recorded.walks, proverLucid.config().protocolParameters!);
    expect(recorded.walks.length).toBeGreaterThan(WALK_CEILING / 3);
    expect(recorded.walks.length).toBeLessThanOrEqual(WALK_CEILING);

    const block = await commitForcedBlock(context, [
      {
        nativeTx: subjectTransaction([maximum], 7n),
        reason: {
          PlutusScriptUndecodable: { item_kind: 1n, item_index: 0n, class: 3n },
        } as never,
      },
    ]);
    const [leaf] = block.leaves;
    if (leaf === undefined) throw new Error("forced leaf absent");
    const stages = makeOutputReferenceStages({
      context,
      fraudulentBlockOutRef: block.setup.fraudulentBlockOutRef,
      ...(await publishFamilyReferences(
        context,
        createMeasurementRecorder(),
        "output-reference-plutus-max-walk",
      )),
    });
    const evidence = prepareOutputReferenceScriptDecodingEvidence({
      subject: forcedVerdictSubject({
        transactionId: leaf.transaction.tx_id,
        sourceKey: leaf.membership.key,
        rejectionReason: leaf.reason,
      }),
      outputIndex: 0n,
      canonicalTransactionCbor: leaf.canonicalCbor,
    });
    expect(evidence.outputLength).toBe(OUTPUT_REFERENCE_MAX_OUTPUT_BYTES);
    expect(evidence.resultClass).toBe(
      OutputReferenceScriptResultClasses.NoFault,
    );
    const decoded = plutusItemScriptDecode(
      Buffer.from(evidence.referenceScriptItemHex, "hex"),
    );
    if (decoded === undefined) throw new Error("the item must be Plutus");
    expect(decoded.language).toBe(PLUTUS_V3);
    expect(Buffer.from(decoded.scriptBytes)).toEqual(script);
    expect(decoded.record).toEqual(recorded.record);

    const s1 = await stages.step01Forced(
      stages.threadOf((await stages.init()).result),
      evidence,
      leaf,
      block.header,
    );
    const forcedSource = {
      compactCborHex: leaf.transaction.submitted_source.compact_cbor,
      witnessSetCompactCborHex:
        leaf.transaction.submitted_source.witness_set_compact_cbor,
    };
    const s2 = await stages.step02(
      s1.result.nextThreadOutRef,
      evidence,
      forcedSource,
    );
    const s3 = await stages.step03Loop(s2.result.nextThreadOutRef, evidence);
    const s4 = await stages.step04(
      s3.threadOutRef,
      evidence,
      forcedSource,
      s2.result,
      recorded.recordUtxo,
    );
    const s5 = await stages.step05(s4.result.nextThreadOutRef, evidence);
    expect(s5.result.closed).toBe(true);
    const s6 = await stages.step06(s5.result.nextThreadOutRef, evidence);
    expect(s6.result.fraudProofUnit).toBeTruthy();
    const removal = await stages.remove(block.headerHash);
    expect(removal.result.fraudCategoryId).toBe(OUTPUT_REFERENCE_CATEGORY_ID);
  }, 7_200_000);
});
