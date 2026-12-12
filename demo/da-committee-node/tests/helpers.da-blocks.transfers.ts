import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
} from "@al-ft/midgard-core/codec";
import {
  deriveMidgardForcedTxFaultEvidenceMaterial,
  encodeMidgardForcedTxCanonical,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  assetsToValue,
  CML,
  Data as LucidData,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { buildTransferTxWithMinFee } from "mg-sequencer/commands/submit-l2-transfer";
import {
  makeMidgardTxOutput,
  makeOutRefCbor,
} from "mg-sequencer/tests/midgard-output-helpers";

import { withBody } from "./helpers.da-blocks.js";
import { makePayloadFixture } from "./helpers.js";

const SEED =
  "cupboard digital guitar diesel critic will afford salon game dolphin phrase baby dad urban machine barely rack acoustic blood vote misery enemy salute depart";
const FUNDING_TX_HASH = "a1".repeat(32);
const FUNDING_LOVELACE = 10_000_000n;
const TRANSFER_LOVELACE = 2_000_000n;

/**
 * Signed wallet transfers as the sequencer's transfer builder makes them: one
 * spent input, a payment and a change output, one key witness. Each spends
 * its own funding output, so each has its own id.
 */
export const transferTransactions = async (
  count: number,
  firstOutputIndex = 0,
): Promise<Buffer[]> => {
  const wallet = walletFromSeed(SEED, { network: "Preprod" });
  const signer = CML.PrivateKey.from_bech32(wallet.paymentKey);
  const outputCbor = Buffer.from(
    makeMidgardTxOutput(
      CML.Address.from_bech32(wallet.address),
      assetsToValue({ lovelace: FUNDING_LOVELACE }),
    ).to_cbor_bytes(),
  );
  const transfers: Buffer[] = [];
  for (let index = 0; index < count; index += 1) {
    const outputIndex = firstOutputIndex + index;
    const built = await buildTransferTxWithMinFee({
      senderAddress: wallet.address,
      destinationAddress: wallet.address,
      signer,
      availableUtxos: [
        {
          txHash: FUNDING_TX_HASH,
          outputIndex,
          outrefCbor: makeOutRefCbor(FUNDING_TX_HASH, outputIndex),
          outputCbor,
          address: wallet.address,
          assets: { lovelace: FUNDING_LOVELACE },
        },
      ],
      requestedAssets: { lovelace: TRANSFER_LOVELACE },
      network: "Preprod",
      networkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
    });
    transfers.push(built.txCbor);
  }
  return transfers;
};

/** The key a forced transaction is ordered by: an output reference. */
export const outputReferenceKey = (fill: string, outputIndex = 0n): string =>
  LucidData.to(
    { transactionId: fill.repeat(32), outputIndex },
    SDK.OutputReference,
  );

/** The forced submission of `transfer` and its leaf under `verdict`. With
 * `breakInputs`, the submission's spent-input list no longer decodes while
 * the envelope stays canonical. */
export const forcedSubmission = (
  transfer: Buffer,
  verdict: SDK.OperatorVerdict,
  { breakInputs = false }: { readonly breakInputs?: boolean } = {},
) => {
  const normal = decodeMidgardNativeTxFullFromCanonicalCbor(transfer);
  const submission = encodeMidgardForcedTxCanonical(
    materializeMidgardForcedTxFromCanonical(normal),
  );
  if (breakInputs) {
    // The list head of one input becomes a head of two: the list is cut short.
    submission[submission.indexOf(normal.body.spendInputsPreimageCbor)] = 0x82;
  }
  const material = deriveMidgardForcedTxFaultEvidenceMaterial(submission);
  const leaf: SDK.ForcedInclusionTxV1 = {
    tx_id: material.transactionId.toString("hex"),
    submitted_source: {
      compact_cbor: material.proofSource.compactCbor.toString("hex"),
      witness_set_compact_cbor:
        material.proofSource.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        material.proofSource.fieldPreimageLengthsCbor.toString("hex"),
    },
    verdict,
  };
  // The value as the block builder commits it.
  const value = aikenSerialisedPlutusDataCbor(
    LucidData.to(leaf, SDK.ForcedInclusionTxV1),
  );
  return { submission, leaf, value };
};

const sortedByKey = (
  entries: readonly SDKDa.DaPayloadEntry[],
): SDKDa.DaPayloadEntry[] =>
  [...entries].sort(([left], [right]) =>
    left < right ? -1 : left > right ? 1 : 0,
  );

/** A transfer's transactions member as the block builder commits it. */
const transactionSourceEntry = (transfer: Buffer): SDKDa.DaPayloadEntry => [
  computeMidgardNativeTxId(
    decodeMidgardNativeTxFullFromCanonicalCbor(transfer),
  ).toString("hex"),
  SDK.encodeTransactionRootValue(transfer).toString("hex"),
];

/**
 * Today's payload fixture with every kind of source member: wallet transfers
 * beside its fee-only transactions, two deposits, a withdrawal, and a valid
 * and an invalid forced transaction. Its trace and event-to-step members are
 * the fixture's.
 */
export const payloadWithEverySource = async () => {
  const base = await makePayloadFixture(3);
  const body = base.payload.block_body;
  const transfers = await transferTransactions(4);
  const valid = forcedSubmission(transfers[2]!, "ForcedTxValid");
  const invalid = forcedSubmission(transfers[3]!, {
    ForcedTxInvalid: { reason: "EmptyInputs" },
  });
  const forced = [
    [outputReferenceKey("72"), valid] as const,
    [outputReferenceKey("73"), invalid] as const,
  ];
  const opaqueValue = LucidData.to(7n);
  return withBody(base.payload, {
    transactions: sortedByKey([
      ...body.transactions,
      ...transfers.slice(0, 2).map(transactionSourceEntry),
    ]),
    transaction_preimages: sortedByKey([
      ...body.transaction_preimages,
      ...transfers
        .slice(0, 2)
        .map(
          (transfer): SDKDa.DaPayloadEntry => [
            transactionSourceEntry(transfer)[0],
            transfer.toString("hex"),
          ],
        ),
    ]),
    deposits: sortedByKey([
      [outputReferenceKey("d1"), opaqueValue],
      [outputReferenceKey("d2"), opaqueValue],
    ]),
    withdrawals: [[outputReferenceKey("e1"), opaqueValue]],
    forced_transactions: sortedByKey(
      forced.map(([key, { value }]) => [key, value]),
    ),
    forced_transaction_preimages: sortedByKey(
      forced.map(([key, { submission }]) => [key, submission.toString("hex")]),
    ),
  });
};
