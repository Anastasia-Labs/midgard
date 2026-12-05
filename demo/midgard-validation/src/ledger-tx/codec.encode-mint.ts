import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  EMPTY_NULL_ROOT,
  midgardFieldCommitment,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core/codec";
import {
  decodeMidgardForcedTxFullFromCanonicalCbor,
  type MidgardForcedTxFull,
} from "@al-ft/midgard-core/codec/forced";

import { decodeMidgardRedeemers } from "../midgard-redeemers.js";
import {
  copyBuffer,
  decodeHashList,
  decodeOutputsWithCbor,
  decodeOutRefList,
  MidgardLedgerOutputDecodeError,
  MidgardLedgerTxDecodeError,
  optionalNetworkId,
  optionalPosixTime,
} from "./codec.copy-native-tx-compact.js";
import {
  decodeMint,
  decodeObserverHashes,
  decodeScriptWitnesses,
  decodeVKeyWitnesses,
} from "./codec.encode-vkey-witnesses.js";
import type {
  MidgardLedgerRedeemer,
  MidgardLedgerTx,
  MidgardSubmittedTx,
  MidgardTxId,
} from "./types.js";

/** Field 8 with every redeemer's Data required canonical, for both sources. */
export const decodeRedeemers = (
  preimageCbor: Uint8Array,
): MidgardLedgerRedeemer[] =>
  decodeMidgardRedeemers(preimageCbor, true).map((redeemer) => ({
    tag: redeemer.tag,
    index: redeemer.index,
    dataCbor: Buffer.from(redeemer.dataCborHex, "hex"),
    exUnits: {
      memory: redeemer.exUnits.memory,
      steps: redeemer.exUnits.steps,
    },
  }));

export const expectedRequiresPlutusEvaluation = (
  tx: Pick<
    MidgardLedgerTx,
    "plutusScriptHashes" | "redeemers" | "scriptIntegrityHash"
  >,
): boolean =>
  tx.plutusScriptHashes.length > 0 ||
  tx.redeemers.length > 0 ||
  !Buffer.from(tx.scriptIntegrityHash).equals(EMPTY_NULL_ROOT);

const decodeMidgardLedgerTxFromNativeTx = (
  nativeTx: MidgardNativeTxFull | MidgardForcedTxFull,
  outputCount: number | undefined,
): { readonly ledgerTx: MidgardLedgerTx; readonly outputCbors: Buffer[] } => {
  const vkeyWitnesses = decodeVKeyWitnesses(
    nativeTx.witnessSet.addrTxWitsPreimageCbor,
  );
  const scriptWitnesses = decodeScriptWitnesses(
    nativeTx.witnessSet.scriptTxWitsPreimageCbor,
  );
  const redeemers = decodeRedeemers(
    nativeTx.witnessSet.redeemerTxWitsPreimageCbor,
  );
  const { outputs, outputCbors } = decodeOutputsWithCbor(
    nativeTx.body.outputsPreimageCbor,
    outputCount,
  );
  const ledgerTx: MidgardLedgerTx = {
    txId: computeMidgardNativeTxId(nativeTx.compact) as MidgardTxId,
    ...("validity" in nativeTx ? { validity: nativeTx.validity } : {}),
    fee: nativeTx.body.fee,
    networkId: optionalNetworkId(nativeTx.body.networkId),
    validityIntervalStart: optionalPosixTime(
      nativeTx.body.validityIntervalStart,
    ),
    validityIntervalEnd: optionalPosixTime(nativeTx.body.validityIntervalEnd),
    auxiliaryDataHash: copyBuffer(nativeTx.body.auxiliaryDataHash),
    scriptIntegrityHash: copyBuffer(nativeTx.body.scriptIntegrityHash),
    spendInputs: decodeOutRefList(
      nativeTx.body.spendInputsPreimageCbor,
      "native.spend_inputs",
    ),
    referenceInputs: decodeOutRefList(
      nativeTx.body.referenceInputsPreimageCbor,
      "native.reference_inputs",
    ),
    outputs,
    requiredSignerHashes: decodeHashList(
      nativeTx.body.requiredSignersPreimageCbor,
      "native.required_signers",
    ),
    requiredObserverHashes: decodeObserverHashes(
      nativeTx.body.requiredObserversPreimageCbor,
    ),
    vkeyWitnesses: vkeyWitnesses.vkeyWitnesses,
    witnessKeyHashes: vkeyWitnesses.witnessKeyHashes,
    scriptWitnesses: scriptWitnesses.scriptWitnesses,
    nativeScriptHashes: scriptWitnesses.nativeScriptHashes,
    plutusScriptHashes: scriptWitnesses.plutusScriptHashes,
    redeemers,
    mint: decodeMint(nativeTx.body.mintPreimageCbor),
    requiresPlutusEvaluation: expectedRequiresPlutusEvaluation({
      plutusScriptHashes: scriptWitnesses.plutusScriptHashes,
      redeemers,
      scriptIntegrityHash: nativeTx.body.scriptIntegrityHash,
    }),
  };
  return { ledgerTx, outputCbors };
};

const envelopeFromNativeTx = (
  nativeTx: MidgardNativeTxFull | MidgardForcedTxFull,
  txCbor: Uint8Array,
  sourceKind: "normal" | "forced",
  outputCount: number | undefined,
): MidgardSubmittedTx => {
  const { ledgerTx, outputCbors } = decodeMidgardLedgerTxFromNativeTx(
    nativeTx,
    outputCount,
  );
  return {
    txCbor: Buffer.from(txCbor),
    sourceKind,
    ledgerTx,
    outputCbors,
    commitments: {
      redeemerWitnessHash: midgardFieldCommitment(
        nativeTx.witnessSet.redeemerTxWitsPreimageCbor,
      ),
    },
  };
};

const envelopeOrLedgerDecodeError = (
  nativeTx: MidgardNativeTxFull | MidgardForcedTxFull,
  txCbor: Uint8Array,
  sourceKind: "normal" | "forced",
  outputCount: number | undefined,
): MidgardSubmittedTx => {
  try {
    return envelopeFromNativeTx(nativeTx, txCbor, sourceKind, outputCount);
  } catch (e) {
    throw new MidgardLedgerTxDecodeError(
      "ledger",
      e instanceof MidgardLedgerOutputDecodeError ? e.causeValue : e,
      e instanceof MidgardLedgerOutputDecodeError,
      e instanceof MidgardLedgerOutputDecodeError ? e.outputIndex : undefined,
    );
  }
};

/**
 * `outputCount`, when given, keeps only that many leading outputs in the
 * ledger transaction (see `decodeOutputs`); every commitment still binds the
 * whole transaction.
 */
export const decodeMidgardSubmittedTxFromCanonicalCbor = (
  txCbor: Uint8Array,
  sourceKind: "normal" | "forced" = "normal",
  outputCount?: number,
): MidgardSubmittedTx => {
  let nativeTx: MidgardNativeTxFull | MidgardForcedTxFull;
  try {
    nativeTx = (
      sourceKind === "forced"
        ? decodeMidgardForcedTxFullFromCanonicalCbor
        : decodeMidgardNativeTxFullFromCanonicalCbor
    )(txCbor);
  } catch (e) {
    throw new MidgardLedgerTxDecodeError("canonical-cbor", e);
  }
  return envelopeOrLedgerDecodeError(nativeTx, txCbor, sourceKind, outputCount);
};

/**
 * The normal submitted-tx decode that also hands back the core full decode it
 * runs first, so a caller can run the consensus check
 * (`validateMidgardConsensusTx`) on it instead of decoding the bytes again.
 * It throws exactly what `decodeMidgardSubmittedTxFromCanonicalCbor` throws
 * for the same bytes.
 */
export const decodeMidgardSubmittedNativeTxFromCanonicalCbor = (
  txCbor: Uint8Array,
): {
  readonly nativeTx: MidgardNativeTxFull;
  readonly submittedTx: MidgardSubmittedTx;
} => {
  let nativeTx: MidgardNativeTxFull;
  try {
    nativeTx = decodeMidgardNativeTxFullFromCanonicalCbor(txCbor);
  } catch (e) {
    throw new MidgardLedgerTxDecodeError("canonical-cbor", e);
  }
  return {
    nativeTx,
    submittedTx: envelopeOrLedgerDecodeError(
      nativeTx,
      txCbor,
      "normal",
      undefined,
    ),
  };
};
