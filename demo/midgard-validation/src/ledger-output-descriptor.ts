import {
  buildMidgardBoundedItem,
  buildMidgardLedgerOutputAssetFrontier,
  buildMidgardLedgerOutputMaterial,
  buildMidgardLedgerOutputScanTrace,
  ensureHash32,
  MIDGARD_LEDGER_OUTPUT_FIELD_INDEX,
  midgardBlake2b,
  type MidgardLedgerOutputDataSummary,
  type MidgardLedgerOutputMaterial,
  type MidgardLedgerOutputReferenceScriptLanguage,
} from "@al-ft/midgard-core";
import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  decodeMidgardVersionedScriptEnvelope,
  encodeMidgardVersionedScript,
  hashMidgardVersionedScript,
  MIDGARD_MAX_OUTPUT_INDEX,
  midgardCardanoValueCborLength,
  MidgardScriptHashPrefixes,
  type MidgardTxOutput,
  MidgardVersionedScriptTags,
} from "@al-ft/midgard-core/codec";

import {
  type MidgardCekDataNodeSummary,
  type MidgardCekDataSummaryMemo,
  summarizeMidgardCekDataTree,
} from "./cek-data-tree.js";
import { plutusDataFromCborIterative } from "./plutus-data-iterative.decode.js";
import { scriptContextTxOutDataByEncoding } from "./script-context.tx-out.js";
import { type Data, DataConstr } from "./uplc-data.js";

const MAX_LEDGER_OUTPUT_INDEX = 65_535n;

// §5.3's out-ref item spells the output index as a fixed CBOR uint16, and
// `decodeMidgardSpendInputItem` is the only door onto those bytes, so a decoded
// index is already inside this descriptor's domain — a per-call range check
// would be a gate that cannot fail. What can still go wrong is the two domains
// drifting apart, so that is what is asserted, once, at load time.
if (MAX_LEDGER_OUTPUT_INDEX !== BigInt(MIDGARD_MAX_OUTPUT_INDEX)) {
  throw new Error(
    "ledger output-index domain has drifted from the §5.3 out-ref index domain",
  );
}

const exactSummary = ({
  root,
  cborLength,
  memory,
}: {
  readonly root: Uint8Array;
  readonly cborLength: bigint;
  readonly memory: bigint;
}): MidgardLedgerOutputDataSummary => ({
  root: ensureHash32(root, "ledger_output_descriptor_v1.semantic_root"),
  cborLength,
  memory,
});

type SharedSummaries = Map<string | bigint, MidgardCekDataNodeSummary>;

/**
 * The three Data summaries the descriptor carries. The two `TxOut` trees and
 * the spend datum share their Data objects and one memo, so value, datum and
 * reference-script option are committed once.
 */
const dataSummaries = (
  output: MidgardTxOutput,
  referenceScriptHash: string | undefined,
  shared?: SharedSummaries,
): Pick<
  MidgardLedgerOutputMaterial["descriptor"],
  "cardanoTxOut" | "midgardTxOut" | "cardanoSpendDatum"
> => {
  const datum =
    output.datum === undefined
      ? undefined
      : plutusDataFromCborIterative(output.datum.cbor);
  const txOut = scriptContextTxOutDataByEncoding(
    output,
    referenceScriptHash,
    datum,
  );
  const memo: MidgardCekDataSummaryMemo = new Map();
  // The address and coin-only value repeat independently, including across
  // different output indices. Reuse only these children's semantic summaries.
  // The protected Midgard address has its own Data object and is folded as usual.
  if (shared !== undefined) {
    const reuse = (key: string | bigint, field: Data) => {
      const hit = shared.get(key);
      if (hit !== undefined) memo.set(field, hit);
      else {
        if (shared.size === MAX_CACHED_OUTPUTS) shared.clear();
        shared.set(key, summarizeMidgardCekDataTree(field, memo));
      }
    };
    const [address, value] = txOut.cardano.fields;
    reuse(Buffer.from(output.address).toString("hex"), address!);
    if (output.value.assets.size === 0) reuse(output.value.lovelace, value!);
  }
  const summary = (value: Data) =>
    exactSummary(summarizeMidgardCekDataTree(value, memo));
  return {
    cardanoTxOut: summary(txOut.cardano),
    midgardTxOut: summary(txOut.midgard),
    cardanoSpendDatum: summary(
      datum === undefined
        ? new DataConstr(1n, [])
        : new DataConstr(0n, [datum]),
    ),
  };
};

const flattenedAssets = (output: MidgardTxOutput) =>
  [...output.value.assets.entries()].flatMap(([policyId, assets]) =>
    [...assets.entries()].map(([assetName, quantity]) => ({
      policyId: Buffer.from(policyId, "hex"),
      assetName: Buffer.from(assetName, "hex"),
      quantity,
    })),
  );

/** A reference script as the ledger descriptor sees it: tag, hash and item bytes. */
type ReferenceScriptItem = {
  readonly language: Exclude<MidgardLedgerOutputReferenceScriptLanguage, -1>;
  readonly hash: string;
  readonly cbor: Buffer;
};

const ledgerOutputMaterial = ({
  outputIndex,
  outputCbor,
  output,
  referenceScript,
  shared,
}: {
  readonly shared?: SharedSummaries | undefined;
  readonly outputIndex: number;
  readonly outputCbor: Uint8Array;
  /** Address, value and datum; any `script_ref` is ignored for `referenceScript`. */
  readonly output: MidgardTxOutput;
  readonly referenceScript: ReferenceScriptItem | undefined;
}): MidgardLedgerOutputMaterial => {
  const assets = buildMidgardLedgerOutputAssetFrontier(flattenedAssets(output));
  const scriptItem =
    referenceScript === undefined
      ? undefined
      : buildMidgardBoundedItem({
          fieldIndex: MIDGARD_LEDGER_OUTPUT_FIELD_INDEX,
          itemIndex: outputIndex,
          bytes: referenceScript.cbor,
        });
  return buildMidgardLedgerOutputMaterial({
    outputIndex,
    outputCbor,
    facts: {
      address: Buffer.from(output.address),
      lovelace: output.value.lovelace,
      assetCount: assets.count,
      assetFrontierCommitment: assets.commitment,
      cardanoValueSize: midgardCardanoValueCborLength(output.value),
      referenceScriptLanguage: referenceScript?.language ?? -1,
      referenceScriptHash: Buffer.from(referenceScript?.hash ?? "", "hex"),
      referenceScriptTotalLength: scriptItem?.bytes.length ?? 0,
      referenceScriptItemCommitment: scriptItem?.commitment ?? Buffer.alloc(0),
      ...dataSummaries(output, referenceScript?.hash, shared),
    },
  });
};

/**
 * Deterministically constructs the compact ledger descriptor from one exact
 * canonical output. This is the off-chain mirror of the bounded Aiken output
 * scan; admission still fails closed unless that scan authenticates every
 * descriptor fact before the value is inserted into the ledger MPF.
 */
export const buildCanonicalMidgardLedgerOutputMaterial = ({
  outputIndex,
  outputCbor,
}: {
  readonly outputIndex: number;
  readonly outputCbor: Uint8Array;
}): MidgardLedgerOutputMaterial => canonicalMaterial(outputIndex, outputCbor);

const canonicalMaterial = (
  outputIndex: number,
  outputCbor: Uint8Array,
  shared?: SharedSummaries,
): MidgardLedgerOutputMaterial => {
  const output = decodeMidgardTxOutput(outputCbor);
  const script = output.script_ref;
  return ledgerOutputMaterial({
    outputIndex,
    outputCbor,
    output,
    shared,
    referenceScript:
      script === undefined
        ? undefined
        : {
            language: Number(
              MidgardVersionedScriptTags[script.language],
            ) as ReferenceScriptItem["language"],
            hash: hashMidgardVersionedScript(script),
            cbor: encodeMidgardVersionedScript(script),
          },
  });
};

const CBOR_MAP_HEADER = 0xa0;
const OUTPUT_SCRIPT_REF_KEY = 0x03;

/**
 * The ledger descriptor of an output whose reference script is a native
 * script, derived from the output bytes without interpreting the script: its
 * hash, length and item commitment are taken over the script bytes exactly as
 * they stand, as the bounded output scan reads them. The rest of the output
 * must decode canonically. For a decodable native script this equals
 * `buildCanonicalMidgardLedgerOutputMaterial`; it exists for fault evidence
 * about outputs whose native script does not decode, and does not make such
 * an output valid.
 */
export const buildOpaqueNativeReferenceScriptLedgerOutputMaterial = ({
  outputIndex,
  outputCbor,
}: {
  readonly outputIndex: number;
  readonly outputCbor: Uint8Array;
}): MidgardLedgerOutputMaterial => {
  const bytes = Buffer.from(outputCbor);
  const scan = buildMidgardLedgerOutputScanTrace(bytes).terminal;
  const itemOffset = scan.referenceScriptItemOffset;
  // The reference script is the output map's last key (3): stripping it
  // leaves the canonical encoding of the same output without one.
  if (
    itemOffset < 1 ||
    scan.referenceScriptOffset + scan.referenceScriptLength !== bytes.length ||
    bytes[itemOffset - 1] !== OUTPUT_SCRIPT_REF_KEY ||
    bytes[0]! < CBOR_MAP_HEADER + 3 ||
    bytes[0]! > CBOR_MAP_HEADER + 4
  )
    throw new Error("output does not end in a reference script");
  const cbor = bytes.subarray(itemOffset);
  const envelope = decodeMidgardVersionedScriptEnvelope(cbor);
  if (envelope.language !== "NativeCardano")
    throw new Error("output reference script is not a native script");
  const output = decodeMidgardTxOutput(
    Buffer.concat([
      Buffer.from([bytes[0]! - 1]),
      bytes.subarray(1, itemOffset - 1),
    ]),
  );
  return ledgerOutputMaterial({
    outputIndex,
    outputCbor: bytes,
    output,
    referenceScript: {
      language: Number(
        MidgardVersionedScriptTags.NativeCardano,
      ) as ReferenceScriptItem["language"],
      hash: Buffer.from(
        midgardBlake2b(
          Buffer.concat([
            Buffer.from([MidgardScriptHashPrefixes.NativeCardano]),
            envelope.scriptBytes,
          ]),
          { dkLen: 28 },
        ),
      ).toString("hex"),
      cbor: Buffer.from(cbor),
    },
  });
};

/**
 * Converts persisted full output material into its compact consensus-ledger
 * value.
 *
 * `decodeMidgardSpendInputItem` is the exact-form gate: it accepts only §5.3's
 * 38-byte fixed-index item and throws on every other shape, which is what these
 * bytes have to be — they are ledger trie keys, the same value on-chain
 * `ledger_outref_key` derives — and the decoded output index is what selects the
 * bounded-item commitment domain below.
 */
export const buildCanonicalMidgardLedgerEntryOutputMaterial = ({
  outRef,
  outputCbor,
}: {
  readonly outRef: Uint8Array;
  readonly outputCbor: Uint8Array;
}): MidgardLedgerOutputMaterial => {
  const decoded = decodeMidgardSpendInputItem(outRef);
  return buildCanonicalMidgardLedgerOutputMaterial({
    outputIndex: decoded.outputIndex,
    outputCbor,
  });
};

// Bound both the number of retained keys and their encoded size, including
// when reconstructing a large snapshot with all-distinct outputs.
const MAX_CACHED_OUTPUTS = 1_024;
const MAX_CACHED_OUTPUT_BYTES = 256;

/** Reuse descriptor work across outputs in a replay batch or submit worker. */
export const createCanonicalMidgardLedgerDescriptorResolver = () => {
  const descriptors = new Map<string, Buffer>();
  const shared: SharedSummaries = new Map();
  return ({
    outRef,
    outputCbor,
  }: {
    readonly outRef: Uint8Array;
    readonly outputCbor: Uint8Array;
  }): Buffer => {
    const { outputIndex } = decodeMidgardSpendInputItem(outRef);
    if (outputCbor.byteLength > MAX_CACHED_OUTPUT_BYTES)
      return canonicalMaterial(outputIndex, outputCbor, shared).descriptorCbor;
    const bytes = Buffer.from(
      outputCbor.buffer,
      outputCbor.byteOffset,
      outputCbor.byteLength,
    );
    const key = `${outputIndex}:${bytes.toString("hex")}`;
    const hit = descriptors.get(key);
    if (hit !== undefined) return Buffer.from(hit);
    const descriptor = canonicalMaterial(
      outputIndex,
      outputCbor,
      shared,
    ).descriptorCbor;
    // Workers outlive a block. A full cache must still admit later outputs.
    if (descriptors.size === MAX_CACHED_OUTPUTS) descriptors.clear();
    descriptors.set(key, Buffer.from(descriptor));
    return descriptor;
  };
};
