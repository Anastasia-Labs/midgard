import {
  decodeMidgardNativeTxProofFieldLengths,
  encodeMidgardNativeTxProofFieldLengths,
} from "@al-ft/midgard-core/codec";
import { decodeSingleCbor, encodeCbor } from "@al-ft/midgard-core/codec/cbor";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  type DaBlock,
  daBlockEnvelope,
  daBlockTransactionLeaf,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { prepareAcceptedFieldPreimageLengthMismatch } from "../src/field-preimage-length-mismatch/prepare-accepted.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { countedEntriesRoot } from "./helpers/canonical-block-evidence-fixture.js";
import {
  buildPayloadFixture,
  forcedEventKey,
} from "./transition-trace-challenger.build-payload-fixture.js";
import {
  encodedEntry,
  entry,
  eventToStepEntry,
  forcedTx,
  nativeMaterial,
  outRef,
} from "./transition-trace-challenger.native-material.js";

export const fieldLengthForcedFixture = async (multiple = false) => {
  const entries = [81, ...(multiple ? [82] : [])].map((byte) => ({
    key: outRef(byte),
    value: forcedTx(
      byte,
      multiple
        ? {
            ForcedTxInvalid: {
              reason: { FieldPreimageLengthMismatch: { field_index: 0n } },
            },
          }
        : "ForcedTxValid",
    ),
  }));
  return await buildPayloadFixture({
    forcedTransactions: entries.map(({ key, value }) =>
      encodedEntry({
        key,
        keySchema: SDK.OutputReference as never,
        value,
        valueSchema: SDK.ForcedInclusionTxV1Schema,
      }),
    ),
    steps: entries.map(({ key }, index) => ({
      schema_version: 1n,
      step_index: BigInt(index),
      event_key: forcedEventKey(key),
      phase: "ForcedTransaction",
      pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
      post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    })),
    eventToStep: entries.map(({ key }, index) =>
      eventToStepEntry(forcedEventKey(key), {
        step_index: BigInt(index),
        phase: "ForcedTransaction",
      }),
    ),
  });
};

/** Commits a forged vector to L1 while preserving its actual canonical preimage. */
export const forcedLengthMismatchFixture = async () => {
  const fixture = await fieldLengthForcedFixture();
  const forced = fixture.block.forcedTransactions![0]!;
  const leaf = Data.from(
    forced.value,
    SDK.ForcedInclusionTxV1,
  ) as SDK.ForcedInclusionTxV1;
  const lengths = [
    ...decodeMidgardNativeTxProofFieldLengths(
      Buffer.from(leaf.submitted_source.field_preimage_lengths_cbor, "hex"),
    ),
  ];
  lengths[0] = lengths[0]! + 1;
  const changed: SDK.ForcedInclusionTxV1 = {
    ...leaf,
    submitted_source: {
      ...leaf.submitted_source,
      field_preimage_lengths_cbor:
        encodeMidgardNativeTxProofFieldLengths(lengths).toString("hex"),
    },
  };
  return recommitFieldLengthFixture(fixture.header, {
    ...fixture.block,
    forcedTransactions: [
      { ...forced, value: Data.to(changed, SDK.ForcedInclusionTxV1) },
    ],
  });
};

/** Keep the full outer envelope canonical, while retaining opaque inner field bytes. */
export const opaqueForcedLengthMismatchFixture = async (preimage: Buffer) => {
  const fixture = await fieldLengthForcedFixture();
  const forced = fixture.block.forcedTransactions![0]!;
  const envelope = decodeSingleCbor(Buffer.from(forced.tx, "hex")) as unknown[];
  const body = envelope[1] as unknown[];
  body[0] = preimage;
  const changedCbor = encodeCbor(envelope);
  const material = deriveMidgardForcedTxFaultEvidenceMaterial(changedCbor);
  const leaf = Data.from(
    forced.value,
    SDK.ForcedInclusionTxV1,
  ) as SDK.ForcedInclusionTxV1;
  const lengths = [
    ...decodeMidgardNativeTxProofFieldLengths(
      material.proofSource.fieldPreimageLengthsCbor,
    ),
  ];
  lengths[0] = preimage.length + 1;
  const changed: SDK.ForcedInclusionTxV1 = {
    ...leaf,
    tx_id: material.transactionId.toString("hex"),
    submitted_source: {
      compact_cbor: material.proofSource.compactCbor.toString("hex"),
      witness_set_compact_cbor:
        material.proofSource.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        encodeMidgardNativeTxProofFieldLengths(lengths).toString("hex"),
    },
  };
  return recommitFieldLengthFixture(fixture.header, {
    ...fixture.block,
    forcedTransactions: [
      {
        key: forced.key,
        value: Data.to(changed, SDK.ForcedInclusionTxV1),
        tx: changedCbor.toString("hex"),
      },
    ],
  });
};

/** `block` under `header` with its forced and transactions roots rebuilt. */
const recommitFieldLengthFixture = async (
  header: SDK.Header,
  block: DaBlock,
) => {
  const root = async (
    domain: SDK.RootDomain,
    entries: readonly SDKDa.DaPayloadEntry[],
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
  const recommitted: DaBlock = {
    ...block,
    header: {
      ...header,
      forcedTransactionsRoot: await root(
        SDK.ROOT_DOMAINS.forcedTransactionsV1,
        (block.forcedTransactions ?? []).map(({ key, value }) => [key, value]),
      ),
      transactionsRoot: await root(
        SDK.ROOT_DOMAINS.transactionsV1,
        (block.transactions ?? []).map(({ id, tx }) => [
          id,
          daBlockTransactionLeaf(tx),
        ]),
      ),
    },
  };
  const payloadEnvelopeCbor = await daBlockEnvelope(recommitted);
  return {
    block: recommitted,
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
    header: recommitted.header,
    headerHash: await Effect.runPromise(
      SDK.hashBlockHeader(recommitted.header),
    ),
  };
};

export const malformedForcedFixture = async () => {
  const native = nativeMaterial(93);
  const key = outRef(81);
  const forced = forcedTx(81, "ForcedTxValid");
  const fixture = await buildPayloadFixture({
    forcedTransactions: [
      encodedEntry({
        key,
        keySchema: SDK.OutputReference as never,
        value: forced,
        valueSchema: SDK.ForcedInclusionTxV1Schema,
      }),
    ],
    transactions: [
      { id: native.txId, tx: native.canonicalCbor.toString("hex") },
    ],
  });
  const malformedForced = await recommitFieldLengthFixture(fixture.header, {
    ...fixture.block,
    forcedTransactions: fixture.block.forcedTransactions!.map((entry) => ({
      ...entry,
      value: Data.to(
        {
          ...forced,
          submitted_source: {
            ...forced.submitted_source,
            field_preimage_lengths_cbor: "00",
          },
        },
        SDK.ForcedInclusionTxV1,
      ),
    })),
  });
  return malformedForced;
};

/** Open a disputed normal leaf supplied independently of the DA transaction. */
export const acceptedLengthOpening = async () => {
  const material = nativeMaterial(72);
  const lengths = [
    ...decodeMidgardNativeTxProofFieldLengths(
      Buffer.from(material.source.field_preimage_lengths_cbor, "hex"),
    ),
  ];
  lengths[0] = lengths[0]! + 1;
  const source: SDK.L2TransactionSource = {
    tx_id: material.txId,
    source: {
      ...material.source,
      field_preimage_lengths_cbor:
        encodeMidgardNativeTxProofFieldLengths(lengths).toString("hex"),
    },
  };
  const sourceCbor = Data.to(source, SDK.L2TransactionSource);
  const eventKey: SDK.EventKey = {
    L2TransactionEventKey: { tx_id: material.txId },
  };
  const transactions = [
    entry(Buffer.from(material.txId, "hex"), Buffer.from(sourceCbor, "hex")),
  ];
  const honest = await buildPayloadFixture({
    transactions: [
      { id: material.txId, tx: material.canonicalCbor.toString("hex") },
    ],
    steps: [
      {
        schema_version: 1n,
        step_index: 0n,
        event_key: eventKey,
        phase: "L2Transaction",
        pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        pre_fees_collected: 0n,
        post_fees_collected: 0n,
      },
    ],
    eventToStep: [
      eventToStepEntry(eventKey, {
        step_index: 0n,
        phase: "L2Transaction",
      }),
    ],
  });
  // The operator committed a different leaf from the full bytes in DA.
  const header = {
    ...honest.header,
    transactionsRoot: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.transactionsV1,
      transactions,
    ),
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const fixture = { ...honest, header, headerHash };
  const direct = await prepareAcceptedFieldPreimageLengthMismatch({
    headerHash: fixture.headerHash,
    committedTransactionsRoot: fixture.header.transactionsRoot,
    l2TransactionCount: fixture.header.l2TransactionCount,
    entries: transactions,
    transactionId: material.txId,
    canonicalTransactionCbor: material.canonicalCbor,
    fieldIndex: 0,
  });
  return { fixture, direct, lengths, sourceCbor, source };
};
