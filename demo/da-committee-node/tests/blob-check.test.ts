import {
  decodeMidgardNativeTxCanonical,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxCanonical,
  materializeMidgardNativeTxFromCanonical,
} from "@al-ft/midgard-core/codec";
import { type DaEntry, DaWireError } from "@al-ft/midgard-core/da-blob";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import {
  type BlobCheckReasonCode,
  BlobCheckRefusal,
  checkBlob,
  NO_STEP_INDEX,
} from "../src/da/blob-check.js";
import {
  blobOf,
  definiteFields,
  payloadEntries,
  requestCount,
} from "./helpers.da-blocks.js";
import {
  forcedSubmission,
  outputReferenceKey,
  transferTransactions,
} from "./helpers.da-blocks.transfers.js";
import { makePayloadFixture } from "./helpers.js";

const bytes = (hex: string): Buffer => Buffer.from(hex, "hex");

const expectRefusal = async (
  entries: readonly DaEntry[],
  reasonCode: BlobCheckReasonCode,
): Promise<void> => {
  const refusal = await checkBlob(await blobOf(entries)).then(
    () => undefined,
    (error: unknown) => error,
  );
  expect(refusal).toBeInstanceOf(BlobCheckRefusal);
  expect((refusal as BlobCheckRefusal).reasonCode).toBe(reasonCode);
};

const stepEntry = (step: SDK.TransitionStep, key = step.step_index) =>
  ({
    kind: "transitionStep",
    key: bytes(LucidData.to(key)),
    value: bytes(LucidData.to(step, SDK.TransitionStep)),
  }) satisfies DaEntry;

let transfers: Buffer[];
let fixtureEntries: DaEntry[];
let firstStep: SDK.TransitionStep;
let eventToStep: { readonly key: Buffer; readonly value: Buffer };

beforeAll(async () => {
  transfers = await transferTransactions(1);
  const fixture = await makePayloadFixture(3);
  fixtureEntries = payloadEntries(fixture.payload.block_body);
  firstStep = LucidData.from(
    fixture.payload.block_body.transition_trace[0]![1],
    SDK.TransitionStep,
  );
  const [key, value] = fixture.payload.block_body.event_to_step[0]!;
  eventToStep = { key: bytes(key), value: bytes(value) };
});

describe("checkBlob", () => {
  it("returns a transfer's leaf with its bytes and its input and two outputs", async () => {
    const result = await checkBlob(
      await blobOf([{ kind: "transaction", tx: transfers[0]! }]),
    );
    expect(requestCount(result.requests.transactions)).toBe(1);
    expect(requestCount(result.requests.withdrawals)).toBe(0);
    expect(result.canonicalTransactionBytes).toBe(transfers[0]!.length);
    expect(result.ledgerOperations).toBe(3);
    expect(result.largestStepIndex).toBe(NO_STEP_INDEX);
  });

  it("returns the largest step index of the blob's steps", async () => {
    const result = await checkBlob(await blobOf(fixtureEntries));
    expect(result.largestStepIndex).toBe(2n);
    expect(requestCount(result.requests.transition_trace)).toBe(3);
  });

  it("refuses a malformed blob with the wire error", async () => {
    await expect(checkBlob(bytes("00"))).rejects.toBeInstanceOf(DaWireError);
  });

  it("refuses transaction bytes that do not decode", async () => {
    await expectRefusal(
      [{ kind: "transaction", tx: transfers[0]!.subarray(0, -1) }],
      "transaction_not_canonical",
    );
  });

  it("refuses a malformed output inside a canonical transaction without failing the worker", async () => {
    const tx = decodeMidgardNativeTxCanonical(transfers[0]!);
    const invalid = encodeMidgardNativeTxCanonical({
      ...tx,
      body: {
        ...tx.body,
        outputsPreimageCbor: encodeMidgardFieldPreimage([bytes("00")]),
      },
    });
    await expectRefusal(
      [{ kind: "transaction", tx: invalid }],
      "transaction_not_canonical",
    );
  });

  it("refuses a canonical transaction outside the consensus profile", async () => {
    const tx = decodeMidgardNativeTxFullFromCanonicalCbor(transfers[0]!);
    const invalid = encodeMidgardNativeTxCanonical(
      materializeMidgardNativeTxFromCanonical({
        ...tx,
        validity: "TxIsInvalid",
      }),
    );
    await expectRefusal(
      [{ kind: "transaction", tx: invalid }],
      "transaction_outside_profile",
    );
  });

  it.each(["withdrawal", "deposit"] as const)(
    "refuses a %s key that is not the canonical output reference",
    async (kind) => {
      const key = definiteFields(outputReferenceKey("d1"));
      await expectRefusal(
        [{ kind, key: bytes(key), value: bytes("07") }],
        "source_key_not_canonical",
      );
    },
  );

  it("refuses a forced key that is not the canonical output reference", async () => {
    const forced = forcedSubmission(transfers[0]!, "ForcedTxValid");
    await expectRefusal(
      [
        {
          kind: "forcedTransaction",
          key: bytes(definiteFields(outputReferenceKey("72"))),
          value: bytes(forced.value),
          tx: forced.submission,
        },
      ],
      "source_key_not_canonical",
    );
  });

  const forcedEntry = (value: string, tx: Buffer): DaEntry => ({
    kind: "forcedTransaction",
    key: bytes(outputReferenceKey("72")),
    value: bytes(value),
    tx,
  });

  it("refuses a forced value that is not the canonical forced leaf", async () => {
    const forced = forcedSubmission(transfers[0]!, "ForcedTxValid");
    await expectRefusal(
      [forcedEntry(definiteFields(forced.value), forced.submission)],
      "forced_value_not_canonical",
    );
  });

  it("refuses a forced submission that is not a canonical forced envelope", async () => {
    const forced = forcedSubmission(transfers[0]!, "ForcedTxValid");
    await expectRefusal(
      [forcedEntry(forced.value, transfers[0]!)],
      "forced_envelope_not_canonical",
    );
  });

  /** `hex` with its last byte changed. */
  const changedLastByte = (hex: string): string =>
    `${hex.slice(0, -2)}${(Number.parseInt(hex.slice(-2), 16) ^ 1).toString(16).padStart(2, "0")}`;

  it.each([
    "tx_id",
    "compact_cbor",
    "witness_set_compact_cbor",
    "field_preimage_lengths_cbor",
  ] as const)(
    "refuses a forced leaf whose %s is not its envelope's",
    async (field) => {
      const forced = forcedSubmission(transfers[0]!, "ForcedTxValid");
      const leaf: SDK.ForcedInclusionTxV1 =
        field === "tx_id"
          ? { ...forced.leaf, tx_id: changedLastByte(forced.leaf.tx_id) }
          : {
              ...forced.leaf,
              submitted_source: {
                ...forced.leaf.submitted_source,
                [field]: changedLastByte(forced.leaf.submitted_source[field]),
              },
            };
      await expectRefusal(
        [
          forcedEntry(
            LucidData.to(leaf, SDK.ForcedInclusionTxV1),
            forced.submission,
          ),
        ],
        "forced_binding_mismatch",
      );
    },
  );

  it("refuses a valid-verdict forced transaction whose inputs do not decode", async () => {
    const forced = forcedSubmission(transfers[0]!, "ForcedTxValid", {
      breakInputs: true,
    });
    await expectRefusal(
      [forcedEntry(forced.value, forced.submission)],
      "forced_items_malformed",
    );
  });

  it("passes an invalid-verdict forced transaction whose inputs do not decode, with no ledger operation", async () => {
    const forced = forcedSubmission(
      transfers[0]!,
      { ForcedTxInvalid: { reason: "EmptyInputs" } },
      { breakInputs: true },
    );
    const result = await checkBlob(
      await blobOf([forcedEntry(forced.value, forced.submission)]),
    );
    expect(result.ledgerOperations).toBe(0);
    expect(result.canonicalTransactionBytes).toBe(forced.submission.length + 1);
  });

  it("refuses a step value that is not the canonical transition step", async () => {
    const { key, value } = stepEntry(firstStep);
    await expectRefusal(
      [
        {
          kind: "transitionStep",
          key,
          value: bytes(definiteFields(value.toString("hex"))),
        },
      ],
      "step_not_canonical",
    );
  });

  it("refuses a step of another schema version", async () => {
    await expectRefusal(
      [stepEntry({ ...firstStep, schema_version: 2n })],
      "step_wrong_schema_version",
    );
  });

  it("refuses a step whose key is not its step index", async () => {
    await expectRefusal(
      [stepEntry(firstStep, firstStep.step_index + 1n)],
      "step_key_not_index",
    );
  });

  it("refuses a step with a negative index", async () => {
    await expectRefusal(
      [stepEntry({ ...firstStep, step_index: -1n })],
      "step_index_negative",
    );
  });

  it("refuses an event-to-step key that is not the canonical event key", async () => {
    await expectRefusal(
      [
        {
          kind: "eventToStep",
          key: bytes(definiteFields(eventToStep.key.toString("hex"))),
          value: eventToStep.value,
        },
      ],
      "event_key_not_canonical",
    );
  });

  it("refuses an event-to-step value that is not canonical", async () => {
    await expectRefusal(
      [
        {
          kind: "eventToStep",
          key: eventToStep.key,
          value: bytes(definiteFields(eventToStep.value.toString("hex"))),
        },
      ],
      "event_to_step_not_canonical",
    );
  });
});
