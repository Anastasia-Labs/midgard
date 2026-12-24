import { encodeMidgardNativeTxProofFieldLengths } from "@al-ft/midgard-core";
import { type CommittedFieldClaim } from "@al-ft/midgard-sdk/fraud-proof";

import {
  type PreparedFieldPreimageLengthWorkflow,
  prepareFieldPreimageLengthWorkflow,
} from "../src/field-preimage-length-mismatch/workflow.js";
import { WORKFLOW } from "./field-preimage-length-mismatch-lifecycle.registered-contracts.js";
import { setup } from "./field-preimage-length-mismatch-lifecycle.setup.js";
import { FIELD_PREIMAGE_LENGTH_FORCED_FIELD_INDEX } from "./support/field-preimage-length-mismatch-forced-fixture.js";

export const forcedPrepared = ({
  headerHash,
  transactionId,
  direction,
  declaredLength,
  preimage,
}: {
  readonly headerHash: string;
  readonly transactionId: string;
  readonly direction: "wrongfulAcceptance" | "wrongfulRejection";
  readonly declaredLength: number;
  readonly preimage: Uint8Array;
}): PreparedFieldPreimageLengthWorkflow => ({
  schemaVersion: WORKFLOW,
  headerHash,
  transactionId,
  direction,
  sourceKind: "forced",
  fieldIndex: FIELD_PREIMAGE_LENGTH_FORCED_FIELD_INDEX,
  declaredLength,
  actualLength: preimage.length,
  preimageHex: Buffer.from(preimage).toString("hex"),
  carriage: "Inline",
  evidenceDigest: "00".repeat(32),
});

export const inlineBodyClaim = (
  fieldIndex: number,
  preimage: Uint8Array,
): CommittedFieldClaim => ({
  BodyFieldClaim: {
    field_index: BigInt(fieldIndex),
    carriage: { Inline: { preimage: Buffer.from(preimage).toString("hex") } },
  },
});

export const prepareOverBoundForcedRejection = (
  headerHash: string,
  transactionId: string,
  fieldIndex: number,
) =>
  prepareFieldPreimageLengthWorkflow({
    headerHash,
    transactionId,
    direction: "wrongfulRejection",
    sourceKind: "forced",
    fieldIndex,
    fieldPreimageLengthsCbor: encodeMidgardNativeTxProofFieldLengths([
      32_769, 0, 0, 0, 0, 0, 0, 0, 0,
    ]),
    fieldPreimage: Buffer.alloc(32_769),
    forcedRejectionReason: {
      FieldPreimageLengthMismatch: { field_index: BigInt(fieldIndex) },
    },
  });

/**
 * `setup` over a retained-root forced leaf, exposing that leaf directly. A
 * rejection names `rejectedFieldIndex`; `proofDepth` deepens its membership.
 */
export const forcedSetup = async (
  verdict: "rejected" | "valid",
  mismatch: boolean,
  leaf: {
    readonly rejectedFieldIndex?: bigint;
    readonly proofDepth?: number;
  } = {},
) => {
  const fixture = await setup({
    honestAccepted: true,
    forcedLeaf: { verdict, mismatch, ...leaf },
  });
  if (fixture.familyForced === undefined)
    throw new Error("missing family forced leaf");
  return { ...fixture, forced: fixture.familyForced };
};
