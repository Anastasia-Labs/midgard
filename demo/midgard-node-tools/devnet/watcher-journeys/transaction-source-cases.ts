import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  decodeSingleCbor,
  deriveMidgardNativeTxCompact,
  deriveMidgardNativeTxWitnessSetCompact,
  encodeCbor,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxCanonical,
  encodeMidgardNativeTxCompact,
  encodeMidgardNativeTxProofFieldLengths,
  encodeMidgardNativeTxWitnessSetCompact,
  midgardNativeTxProofFieldPreimageLengths,
} from "@al-ft/midgard-core";
import { buildCountedRoot } from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { daBlockEnvelope } from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { CML, Data, walletFromSeed } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { journeyNetwork } from "./journey-network.js";
import {
  buildJourneyTransactionControl,
  type JourneyTransactionInput,
} from "./transaction-cases.js";

export const JOURNEY_TRANSACTION_SOURCE_CATEGORIES = [
  "daHashPreimage",
  "canonicalDecodability",
  "committedFieldShape",
  "l2TxMistag",
  "mintItemNonCanonical",
] as const;
export type JourneyTransactionSourceCategory =
  (typeof JOURNEY_TRANSACTION_SOURCE_CATEGORIES)[number];

/**
 * A decodable policy group whose sole asset carries a zero quantity: the
 * field-5 grammar refuses it, so an accepting operator commits a fault.
 */
const ZERO_QUANTITY_MINT = encodeMidgardFieldPreimage([
  Buffer.from(`82581c${"e3".repeat(28)}a14000`, "hex"),
]);

/**
 * Source-level operator faults. Begin with a valid retained transaction and
 * change the committed source/field itself, retaining exact malformed bytes.
 * Keep those bytes available when ordinary transaction replay cannot decode
 * them; classification must use the committed source and field proofs.
 */
export const buildJourneyTransactionSourceFault = async (
  input: JourneyTransactionInput & {
    category: JourneyTransactionSourceCategory;
  },
) => {
  const { category, ...controlInput } = input;
  const control = await buildJourneyTransactionControl({
    ...controlInput,
    // The watcher prices the committed bytes, so the mint must be paid for.
    addedBytes:
      category === "mintItemNonCanonical"
        ? BigInt(ZERO_QUANTITY_MINT.length)
        : 0n,
  });
  const first = control.view.transaction_preimages[0];
  if (first === undefined)
    throw new Error("Source fixture needs its retained valid transaction");
  const original = decodeMidgardNativeTxFullFromCanonicalCbor(
    Buffer.from(first[1], "hex"),
  );
  const body = {
    ...original.body,
    ...(category === "canonicalDecodability"
      ? { requiredSignersPreimageCbor: Buffer.from("8041", "hex") }
      : {}),
    ...(category === "committedFieldShape"
      ? { requiredSignersPreimageCbor: encodeCbor([Buffer.alloc(27, 0xe4)]) }
      : {}),
    ...(category === "mintItemNonCanonical"
      ? { mintPreimageCbor: ZERO_QUANTITY_MINT }
      : {}),
  };
  const validity =
    category === "l2TxMistag" ? "TxIsInvalid" : original.validity;
  const txId = computeMidgardNativeTxId(
    deriveMidgardNativeTxCompact(body, original.witnessSet, validity),
  ).toString("hex");
  const wallet = walletFromSeed(input.ledgerOwnerSeedPhrase, {
    network: journeyNetwork().network,
  });
  const key = CML.PrivateKey.from_bech32(wallet.paymentKey);
  const witnessSet = {
    ...original.witnessSet,
    addrTxWitsPreimageCbor: encodeCbor([
      SDKFraudProof.encodeMidgardAddressWitnessCanonical({
        verification_key: Buffer.from(key.to_public().to_raw_bytes()).toString(
          "hex",
        ),
        signature: key.sign(Buffer.from(txId, "hex")).to_hex(),
      }),
    ]),
  };
  const compact = deriveMidgardNativeTxCompact(body, witnessSet, validity);
  const source: SDK.L2TransactionSource = {
    // This mismatch only exists in the L1 root. An honest committee must
    // refuse to attest because a normal DA entry supplies only the tx.
    tx_id: category === "daHashPreimage" ? "e5".repeat(32) : txId,
    source: {
      compact_cbor: encodeMidgardNativeTxCompact(compact).toString("hex"),
      witness_set_compact_cbor: encodeMidgardNativeTxWitnessSetCompact(
        deriveMidgardNativeTxWitnessSetCompact(witnessSet),
      ).toString("hex"),
      field_preimage_lengths_cbor: encodeMidgardNativeTxProofFieldLengths(
        midgardNativeTxProofFieldPreimageLengths({ body, witnessSet }),
      ).toString("hex"),
    },
  };
  // The ordinary encoder correctly refuses these malformed fields. Build only
  // the evidence envelope from a known-valid outer structure, preserving the
  // exact bad byte strings inside it.
  const validEnvelope = encodeMidgardNativeTxCanonical({
    version: original.version,
    body: {
      ...body,
      requiredSignersPreimageCbor: original.body.requiredSignersPreimageCbor,
      mintPreimageCbor: original.body.mintPreimageCbor,
    },
    witnessSet,
    validity,
  });
  const outer = decodeSingleCbor(validEnvelope);
  if (!Array.isArray(outer) || !Array.isArray(outer[1]))
    throw new Error("Canonical transaction envelope shape changed");
  outer[1][7] = body.requiredSignersPreimageCbor;
  outer[1][8] = body.mintPreimageCbor;
  const canonicalCbor = encodeCbor(outer);
  const sourceBytes = Buffer.from(
    Data.to(source, SDK.L2TransactionSource),
    "hex",
  );
  const root = await buildCountedRoot(SDK.ROOT_DOMAINS.transactionsV1, [
    { key: Buffer.from(txId, "hex"), value: sourceBytes },
  ]);
  const eventKey: SDK.EventKey = { L2TransactionEventKey: { tx_id: txId } };
  const eventKeyHex = Data.to(eventKey, SDK.EventKey);
  const eventToStep = control.view.event_to_step.map(
    ([, value]): SDKDa.DaPayloadEntry => [eventKeyHex, value],
  );
  const transitions = control.view.transition_trace.map(
    ([key, value]): SDKDa.DaPayloadEntry => [
      key,
      Data.to(
        { ...Data.from(value, SDK.TransitionStep), event_key: eventKey },
        SDK.TransitionStep,
      ),
    ],
  );
  const counted = (
    domain: SDK.RootDomain,
    entries: readonly SDKDa.DaPayloadEntry[],
  ) =>
    buildCountedRoot(
      domain,
      entries.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    );
  // The header keeps the control's pinned validation-trace pair.
  const header = {
    ...control.header,
    transactionsRoot: root.root,
    eventToStepRoot: (await counted(SDK.ROOT_DOMAINS.eventToStep, eventToStep))
      .root,
    transitionTraceRoot: (
      await counted(SDK.ROOT_DOMAINS.transitionTrace, transitions)
    ).root,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const payloadEnvelopeCbor = await daBlockEnvelope({
    header,
    transactions: [{ id: txId, tx: canonicalCbor.toString("hex") }],
    eventToStep,
    transitionTrace: transitions,
  });
  return {
    header,
    headerHash,
    protocolFees: control.protocolFees,
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
    control,
  };
};
