import {
  buildMidgardChunkedFieldView,
  computeHash32,
  encodeMidgardNativeTxProofFieldLengths,
  planMidgardFieldCarriage,
  selectMidgardFieldCarriageTier,
  splitMidgardFieldPreimageIntoChunks,
} from "@al-ft/midgard-core";
import {
  acceptedVerdictSubject,
  FieldPreimageLengthStep02AcceptedOversizedStepRedeemerSchema,
  FieldPreimageLengthStep02AcceptedRedeemerSchema,
  FieldPreimageLengthStep02Datum,
  initialBlake2b256ChainingValue,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  certifyFieldPreimageRedeemer,
  deriveFieldPreimageCertification,
} from "@al-ft/midgard-sdk/state-queue";
import { Constr, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { planFieldPreimageLengthOversizedBlake2bBatch } from "../src/field-preimage-length-mismatch/submit-lucid.prove-oversized-accepted.js";
import { prepareFieldPreimageLengthWorkflow } from "../src/field-preimage-length-mismatch/workflow.js";

const OWNER = Buffer.alloc(28, 0x11);
const TX_ID = Buffer.alloc(32, 0x22);
const TX_ID_HEX = TX_ID.toString("hex");
const HEADER_HASH = "33".repeat(28);

describe("oversized (> 32,768 B) field-preimage certification and Arm 1 ProveOversizedAccepted", () => {
  it("keeps default 32,768 B refusal intact while allowing opt-in oversized certification and opening", () => {
    const preimage32769 = Buffer.alloc(32_769, 0x42);
    const preimage46k = Buffer.alloc(46_000, 0x55);
    expect(() => selectMidgardFieldCarriageTier(32_769)).toThrow(
      /aggregate bound/u,
    );
    expect(() => splitMidgardFieldPreimageIntoChunks(preimage32769)).toThrow(
      /aggregate bound/u,
    );
    expect(() =>
      planMidgardFieldCarriage({
        owner: OWNER,
        txId: TX_ID,
        fieldIndex: 2,
        preimage: preimage32769,
      }),
    ).toThrow(/aggregate bound/u);

    expect(
      selectMidgardFieldCarriageTier(46_000, { allowOversized: true }),
    ).toBe("Certified");
    const plan4 = planMidgardFieldCarriage({
      owner: OWNER,
      txId: TX_ID,
      fieldIndex: 2,
      preimage: preimage46k,
      allowOversized: true,
    });
    expect(plan4.tier).toBe("Certified");
    expect(plan4.publications).toHaveLength(4);
    expect(plan4.certificate?.chunkDigests).toHaveLength(4);

    const cert = deriveFieldPreimageCertification(plan4);
    expect(cert.chunkCount).toBe(4);
    const certifyRed = certifyFieldPreimageRedeemer({
      compactCbor: "8401",
      sourceKind: 0n,
      witnessSetCompactCbor: "83",
      chunkRefInputIndices: [0, 1, 2, 3],
      outputIndex: 0,
    });
    expect(certifyRed.length).toBeGreaterThan(0);

    // Variable-width field 2 header with 1 item; verify oversized chunked view opens when opted in.
    const validOversized = Buffer.concat([
      Buffer.from([0x81, 0x59, 0x80, 0x00]),
      Buffer.alloc(32_768, 0xaa),
    ]);
    const validPlan = planMidgardFieldCarriage({
      owner: OWNER,
      txId: TX_ID,
      fieldIndex: 2,
      preimage: validOversized,
      allowOversized: true,
    });
    expect(() =>
      buildMidgardChunkedFieldView({
        fieldIndex: 2,
        txId: TX_ID,
        certificate: validPlan.certificate!,
        chunks: validPlan.publications.map((pub) => pub.bytes),
        expectedCommitment: validPlan.commitment,
      }),
    ).toThrow(/aggregate bound/u);
    const view = buildMidgardChunkedFieldView({
      fieldIndex: 2,
      txId: TX_ID,
      certificate: validPlan.certificate!,
      chunks: validPlan.publications.map((pub) => pub.bytes),
      expectedCommitment: validPlan.commitment,
      allowOversized: true,
    });
    expect(view.view).toBe("Chunked");
    expect(view.count).toBe(1);
  });

  it("encodes Constr 2 OversizedBlake2bState, Arm 1 Start (5 fields), and Arm 1 Step (3 fields)", () => {
    const subject = acceptedVerdictSubject(TX_ID_HEX);
    const stateCbor = Data.to(
      {
        fraud_prover: OWNER.toString("hex"),
        data: {
          OversizedBlake2bState: {
            subject,
            field_index: 2n,
            declared_length: 40n,
            expected_commitment: "aa".repeat(32),
            chaining_value: initialBlake2b256ChainingValue().toString("hex"),
            cursor: 128n,
            total_length: 65_536n,
          },
        },
      },
      FieldPreimageLengthStep02Datum,
    );
    const rawDatum = Data.from(stateCbor) as Constr<unknown>;
    const someState = rawDatum.fields[1] as Constr<unknown>;
    expect(someState.index).toBe(0);
    const innerState = someState.fields[0] as Constr<unknown>;
    expect(innerState.index).toBe(2);
    expect(innerState.fields).toHaveLength(7);

    const startRedCbor = Data.to(
      {
        Continue: [
          {
            ProveOversizedAccepted: {
              input_index: 0n,
              output_index: 0n,
              field_index: 2n,
              total_length: 65_536n,
              batch_bytes: "ab".repeat(128),
            },
          },
        ],
      } as never,
      FieldPreimageLengthStep02AcceptedRedeemerSchema as never,
    );
    const startInner = (Data.from(startRedCbor) as Constr<unknown>)
      .fields[0] as Constr<unknown>;
    expect(startInner.index).toBe(1);
    expect(startInner.fields).toHaveLength(5);

    const stepRedCbor = Data.to(
      {
        Continue: [
          {
            input_index: 0n,
            output_index: 0n,
            batch_bytes: "cd".repeat(256),
          },
        ],
      } as never,
      FieldPreimageLengthStep02AcceptedOversizedStepRedeemerSchema as never,
    );
    const stepInner = (Data.from(stepRedCbor) as Constr<unknown>)
      .fields[0] as Constr<unknown>;
    expect(stepInner.index).toBe(1);
    expect(stepInner.fields).toHaveLength(3);
  });

  it("prepares > 32,768 B wrongfulAcceptance workflow and streams multi-hop Blake2b-256 matching blake2b_256", () => {
    for (const size of [32_769, 65_536]) {
      const preimage = Buffer.alloc(size);
      for (let i = 0; i < size; i += 1) preimage[i] = (i * 19 + 3) & 0xff;
      const prepared = prepareFieldPreimageLengthWorkflow({
        headerHash: HEADER_HASH,
        transactionId: TX_ID_HEX,
        direction: "wrongfulAcceptance",
        sourceKind: "normal",
        fieldIndex: 7,
        fieldPreimageLengthsCbor: encodeMidgardNativeTxProofFieldLengths([
          1, 1, 1, 1, 1, 1, 1, 103, 1,
        ]),
        fieldPreimage: preimage,
      });
      expect(prepared.actualLength).toBe(size);
      expect(prepared.carriage).toBe("Certified");

      const expected = computeHash32(preimage);
      let cv = initialBlake2b256ChainingValue();
      let cursor = 0;
      let digest: Buffer | null = null;
      while (cursor < size) {
        const hop = planFieldPreimageLengthOversizedBlake2bBatch({
          preimage,
          chainingValue: cv,
          cursor,
          batchBytes: 4_096,
        });
        cv = hop.nextChainingValue;
        cursor = hop.nextCursor;
        digest = hop.digest;
      }
      expect(cursor).toBe(size);
      expect(digest?.toString("hex")).toBe(expected.toString("hex"));
    }
  });
});
