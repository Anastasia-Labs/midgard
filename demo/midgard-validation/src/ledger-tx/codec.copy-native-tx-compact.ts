import {
  decodeMidgardNativeByteListPreimage,
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  deriveMidgardNativeTxFaultEvidenceMaterial,
  MIDGARD_NATIVE_NETWORK_ID_NONE,
  MIDGARD_POSIX_TIME_NONE,
  MidgardTxCodecError,
  MidgardTxCodecErrorCodes,
  type MidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";

import type {
  MidgardLedgerOutput,
  MidgardLedgerTx,
  MidgardOutRef,
  MidgardScriptHash,
  MidgardSubmittedTx,
  MidgardTxId,
} from "./types.js";

export const HASH28_LENGTH = 28;

export const failDecode = (message: string, detail?: string): never => {
  throw new MidgardTxCodecError(
    MidgardTxCodecErrorCodes.InvalidFieldType,
    message,
    detail,
  );
};

export type MidgardLedgerTxDecodeStage = "canonical-cbor" | "ledger";

export class MidgardLedgerTxDecodeError extends Error {
  readonly stage: MidgardLedgerTxDecodeStage;
  readonly causeValue: unknown;
  readonly invalidOutput: boolean;
  /** Position of the output that failed to decode, when one item did. */
  readonly invalidOutputIndex: number | undefined;

  constructor(
    stage: MidgardLedgerTxDecodeStage,
    causeValue: unknown,
    invalidOutput = false,
    invalidOutputIndex?: number,
  ) {
    super(`failed to decode Midgard ledger tx at ${stage} stage`);
    this.name = "MidgardLedgerTxDecodeError";
    this.stage = stage;
    this.causeValue = causeValue;
    this.invalidOutput = invalidOutput;
    this.invalidOutputIndex = invalidOutputIndex;
  }
}

export type MidgardProjectedRawScriptWitness = Readonly<{
  index: number;
  languageTag: 0 | 3 | 128;
  scriptBytes: Buffer;
  versionedItemBytes: Buffer;
  hash: MidgardScriptHash;
}>;

export type MidgardRawEnvelopePhaseAProjection = Readonly<{
  canonical:
    | ReturnType<typeof deriveMidgardNativeTxFaultEvidenceMaterial>["canonical"]
    | ReturnType<
        typeof deriveMidgardForcedTxFaultEvidenceMaterial
      >["canonical"];
  transactionId: Buffer;
  scriptWitnesses: readonly MidgardProjectedRawScriptWitness[];
  ledgerTx: Omit<
    MidgardLedgerTx,
    "scriptWitnesses" | "nativeScriptHashes" | "plutusScriptHashes"
  > &
    Readonly<{
      scriptWitnesses: readonly MidgardProjectedRawScriptWitness[];
      nativeScriptHashes: readonly MidgardScriptHash[];
      plutusScriptHashes: readonly MidgardScriptHash[];
    }>;
  canonicalSubmittedTx: MidgardSubmittedTx | null;
}>;

export class MidgardLedgerOutputDecodeError extends Error {
  readonly causeValue: unknown;
  /** Position of the output item that failed, unless the list itself did. */
  readonly outputIndex: number | undefined;

  constructor(causeValue: unknown, outputIndex?: number) {
    super("failed to decode Midgard ledger output");
    this.name = "MidgardLedgerOutputDecodeError";
    this.causeValue = causeValue;
    this.outputIndex = outputIndex;
  }
}

export const copyBuffer = (value: Uint8Array): Buffer => Buffer.from(value);

export const optionalPosixTime = (value: bigint): bigint | undefined =>
  value === MIDGARD_POSIX_TIME_NONE ? undefined : value;

export const optionalNetworkId = (value: bigint): bigint | undefined =>
  value === MIDGARD_NATIVE_NETWORK_ID_NONE ? undefined : value;

/**
 * §5.3 fields 0/1: `82 ‖ 58 20 tx_id(32) ‖ 19 index_be16`, a fixed 38 bytes.
 *
 * A Midgard out-ref has exactly one byte spelling, and this is it — ledger MPF
 * trie keys, field-0/1 preimage items and transition-effect source keys are all
 * these same 38 bytes, so this is the inverse of core's
 * `encodeMidgardSpendInputItem` and of on-chain `decode_midgard_tx_input_cbor`.
 * Every other shape throws (`docs/spec/midgard-tx.md` §5.3): a tolerated
 * 36-byte key would decode and
 * re-encode to different bytes, silently re-keying the row instead of failing.
 */
export const decodeMidgardOutRefBytes = (
  inputBytes: Uint8Array,
): MidgardOutRef => {
  const decoded = decodeMidgardSpendInputItem(inputBytes);
  return {
    txId: Buffer.from(decoded.txId) as MidgardTxId,
    index: BigInt(decoded.outputIndex),
  };
};

export const decodeOutRefList = (
  preimageCbor: Uint8Array,
  fieldName: string,
): MidgardOutRef[] =>
  decodeMidgardNativeByteListPreimage(preimageCbor, fieldName).map(
    decodeMidgardOutRefBytes,
  );

const toLedgerOutput = (output: MidgardTxOutput): MidgardLedgerOutput => ({
  address: output.address,
  value: output.value,
  ...(output.datum === undefined ? {} : { datum: output.datum }),
  ...(output.script_ref === undefined ? {} : { scriptRef: output.script_ref }),
});

export const ledgerOutputToTxOutput = (
  output: MidgardLedgerOutput,
): MidgardTxOutput => ({
  address: output.address,
  value: output.value,
  ...(output.datum === undefined ? {} : { datum: output.datum }),
  ...(output.scriptRef === undefined ? {} : { script_ref: output.scriptRef }),
});

const decodedOutputCborsByTx = new WeakMap<
  MidgardLedgerTx,
  readonly Buffer[]
>();

export const rememberLedgerOutputCbors = (
  tx: MidgardLedgerTx,
  outputCbors: readonly Buffer[],
): void => {
  decodedOutputCborsByTx.set(tx, outputCbors);
};

export const canonicalOutputCborsOf = (
  tx: MidgardLedgerTx,
): readonly Buffer[] | undefined => decodedOutputCborsByTx.get(tx);

/**
 * The field-2 outputs, or the first `outputCount` of them: a forced
 * transaction's outputs from its first non-canonical one on are read only
 * where the machine reads them.
 */
export const decodeOutputsWithCbor = (
  preimageCbor: Uint8Array,
  outputCount?: number,
): {
  readonly outputs: MidgardLedgerOutput[];
  readonly outputCbors: Buffer[];
} => {
  let items: readonly Uint8Array[];
  try {
    items = decodeMidgardNativeByteListPreimage(preimageCbor, "native.outputs");
  } catch (e) {
    throw new MidgardLedgerOutputDecodeError(e);
  }
  const sliced =
    outputCount === undefined ? items : items.slice(0, outputCount);
  const outputs: MidgardLedgerOutput[] = [];
  const outputCbors: Buffer[] = [];
  for (let index = 0; index < sliced.length; index += 1) {
    const outputBytes = sliced[index]!;
    try {
      outputs.push(toLedgerOutput(decodeMidgardTxOutput(outputBytes)));
      outputCbors.push(
        Buffer.isBuffer(outputBytes) ? outputBytes : Buffer.from(outputBytes),
      );
    } catch (e) {
      throw new MidgardLedgerOutputDecodeError(e, index);
    }
  }
  return { outputs, outputCbors };
};

export const decodeOutputs = (
  preimageCbor: Uint8Array,
  outputCount?: number,
): MidgardLedgerOutput[] =>
  decodeOutputsWithCbor(preimageCbor, outputCount).outputs;

export const decodeHashList = (
  preimageCbor: Uint8Array,
  fieldName: string,
): Buffer[] =>
  decodeMidgardNativeByteListPreimage(preimageCbor, fieldName).map(
    (bytes, index) => {
      if (bytes.length !== HASH28_LENGTH) {
        failDecode(
          `${fieldName}[${index}] must be ${HASH28_LENGTH} bytes`,
          `length=${bytes.length}`,
        );
      }
      return copyBuffer(bytes);
    },
  );
