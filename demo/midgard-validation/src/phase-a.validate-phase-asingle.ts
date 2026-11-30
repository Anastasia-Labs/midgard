import { type LedgerSignatureVerifierUnavailableError } from "@al-ft/midgard-core";
import { type MidgardNativeTxFull } from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import {
  type MidgardConsensusViolation,
  validateMidgardConsensusTx,
  validateMidgardConsensusTxCbor,
} from "@al-ft/midgard-core/consensus-validation";
import { Effect } from "effect";

import { awaitLedgerEd25519SignatureReady } from "./ledger-ed25519-ready.js";
import { canonicalOutputCborsOf } from "./ledger-tx/codec.copy-native-tx-compact.js";
import {
  decodeMidgardSubmittedNativeTxFromCanonicalCbor,
  decodeMidgardSubmittedTxFromCanonicalCbor,
  locateMidgardForcedTxOutputFault,
  locateMidgardForcedTxWitnessScriptFault,
  type MidgardForcedTxWitnessScriptFault,
  MidgardLedgerTxDecodeError,
  type MidgardRawEnvelopePhaseAProjection,
  projectMidgardMalformedNativeWitnessEnvelopeV1,
  projectMidgardRawEnvelopeForPhaseAV1,
} from "./ledger-tx/codec.js";
import type { MidgardSubmittedTx } from "./ledger-tx/types.js";
import {
  codecErrorDetail,
  consensusProfileRejectCode,
  reject,
  validateInputSets,
  validateRequiredSigners,
  validateValidityInterval,
  verifyVKeyWitnessSignatures,
} from "./phase-a.validate-input-sets.js";
import {
  validateDeclaredExUnits,
  validateRequiredObservers,
  validateScriptEvaluationPreconditions,
  validateWitnessScripts,
} from "./phase-a.validate-script-rules.js";
import {
  PhaseAConfig,
  PhaseAResult,
  PhaseAValidatedTx,
  QueuedTx,
  RejectCodes,
  RejectedTx,
} from "./types.js";
import { buildPhaseAValidatedTx } from "./validation-candidate.js";
import {
  type CanonicalFieldOrderFault,
  canonicalFieldOrderFault,
  canonicalFieldOrderFaultInPreimages,
} from "./validation-machine/canonical-field-order.js";
import {
  oversizedCanonicalOutputIndex,
  oversizedOutputIndexInPreimage,
} from "./validation-machine/canonical-output-bound.js";

/** The first output past the canonical width bound, if the fields derive. */
const oversizedOutputIndex = (
  outputIndex: () => number | undefined,
): number | undefined => {
  try {
    return outputIndex();
  } catch {
    // The canonical decode refuses bytes whose fields do not derive.
    return undefined;
  }
};

/**
 * CanonicalDecode's item refusals, run before the decode's own verdict: fields
 * 0/1/7 out of order, then an output past the width bound. The order walk
 * stops at an item refused for its width, whose verdict follows.
 */
const canonicalItemRefusal = (
  txId: Buffer,
  orderFault: CanonicalFieldOrderFault | undefined,
  oversizedOutput: () => number | undefined,
): RejectedTx | null => {
  if (orderFault !== undefined)
    return reject(
      txId,
      RejectCodes.InvalidFieldType,
      `field[${orderFault.fieldIndex}].item[${orderFault.itemIndex}] is out of canonical order`,
      "canonicalDecode",
      {
        arm: "FieldItemWidthIllegal",
        fieldIndex: BigInt(orderFault.fieldIndex),
        itemIndex: BigInt(orderFault.itemIndex),
      },
    );
  // The canonical scan bounds every item's width before any later phase.
  const outputIndex = oversizedOutputIndex(oversizedOutput);
  return outputIndex !== undefined
    ? reject(
        txId,
        RejectCodes.InvalidFieldType,
        `output[${outputIndex}] exceeds the declared canonical output preimage bound`,
        "canonicalDecode",
        {
          arm: "FieldItemWidthIllegal",
          fieldIndex: 2n,
          itemIndex: BigInt(outputIndex),
        },
      )
    : null;
};

/** The nine field preimages of a decoded tx, in field order. */
const nativeTxFieldPreimages = ({
  body,
  witnessSet,
}: MidgardNativeTxFull): readonly Uint8Array[] => [
  body.spendInputsPreimageCbor,
  body.referenceInputsPreimageCbor,
  body.outputsPreimageCbor,
  body.requiredObserversPreimageCbor,
  body.requiredSignersPreimageCbor,
  body.mintPreimageCbor,
  witnessSet.scriptTxWitsPreimageCbor,
  witnessSet.addrTxWitsPreimageCbor,
  witnessSet.redeemerTxWitsPreimageCbor,
];

/**
 * A forced transaction's projection up to its first faulty script item, or
 * null when a field outside field 6 does not decode either.
 */
const projectScriptPrefix = (
  txCbor: Buffer,
  outputCount: number | undefined,
  scriptCount: number,
): MidgardRawEnvelopePhaseAProjection | null => {
  try {
    return projectMidgardRawEnvelopeForPhaseAV1(txCbor, "forced", {
      outputCount,
      scriptCount,
    });
  } catch {
    return null;
  }
};

/** A field-6 item's fault at its turn in the Phase A native-script scan. */
const scriptItemRejection = (
  txId: Buffer,
  fault: MidgardForcedTxWitnessScriptFault,
): RejectedTx =>
  reject(
    txId,
    RejectCodes.InvalidFieldType,
    `script witness ${fault.itemIndex} is not a canonical versioned script`,
    "phaseANativeScripts",
    {
      arm:
        fault.itemClass === "headerMalformed"
          ? "WitnessScriptHeaderMalformed"
          : "WitnessNativeScriptMalformed",
      index: BigInt(fault.itemIndex),
    },
  );

/**
 * Phase A from the decode on: the decoded tx (or the forced/malformed
 * projection standing in for it) through the static ledger rules to the
 * validated candidate.
 */
const validatePhaseAAfterDecode = (
  queuedTx: QueuedTx,
  config: PhaseAConfig,
  {
    submittedTx,
    rawProjection,
    heldScriptFault,
    heldOutputFault,
    consensusViolation: consensusViolationOf,
  }: {
    readonly submittedTx: MidgardSubmittedTx | null;
    readonly rawProjection: MidgardRawEnvelopePhaseAProjection | null;
    readonly heldScriptFault: MidgardForcedTxWitnessScriptFault | null;
    readonly heldOutputFault:
      | NonNullable<ReturnType<typeof locateMidgardForcedTxOutputFault>>
      | undefined;
    readonly consensusViolation: () => MidgardConsensusViolation | null;
  },
): PhaseAValidatedTx | RejectedTx => {
  const ledgerTx =
    submittedTx !== null ? submittedTx.ledgerTx : rawProjection!.ledgerTx;

  if (!ledgerTx.txId.equals(queuedTx.txId)) {
    return reject(
      queuedTx.txId,
      RejectCodes.TxHashMismatch,
      `queued tx_id ${queuedTx.txId.toString("hex")} != native ${ledgerTx.txId.toString("hex")}`,
      "compactBinding",
    );
  }

  const consensusProfile = config.consensusProfile ?? MIDGARD_CONSENSUS_PROFILE;
  const consensusViolation = consensusViolationOf();
  if (consensusViolation !== null) {
    return reject(
      ledgerTx.txId,
      consensusProfileRejectCode(consensusViolation.code),
      `${consensusViolation.featureId}: ${consensusViolation.detail}`,
    );
  }
  if (
    ledgerTx.networkId !== undefined &&
    ledgerTx.networkId !== config.expectedNetworkId
  ) {
    return reject(
      ledgerTx.txId,
      RejectCodes.NetworkIdMismatch,
      `${ledgerTx.networkId} != ${config.expectedNetworkId}`,
      "staticLedgerRules",
    );
  }

  const minFee =
    config.minFeeA *
      BigInt(
        queuedTx.txCbor.length + (queuedTx.sourceKind === "forced" ? 1 : 0),
      ) +
    config.minFeeB;
  if (ledgerTx.fee < minFee) {
    return reject(
      ledgerTx.txId,
      RejectCodes.MinFee,
      `${ledgerTx.fee} < ${minFee}`,
      "staticLedgerRules",
    );
  }

  let rejection = validateInputSets(ledgerTx);
  if (rejection === null) rejection = validateValidityInterval(ledgerTx);
  if (rejection === null) rejection = validateRequiredSigners(ledgerTx);
  if (rejection === null) rejection = verifyVKeyWitnessSignatures(ledgerTx);
  if (rejection === null) rejection = validateWitnessScripts(ledgerTx);
  if (rejection === null && heldScriptFault !== null)
    rejection = scriptItemRejection(ledgerTx.txId, heldScriptFault);
  if (rejection === null) rejection = validateRequiredObservers(ledgerTx);
  if (rejection === null) {
    rejection = validateScriptEvaluationPreconditions(ledgerTx);
  }
  if (rejection === null && queuedTx.sourceKind !== "forced") {
    rejection = validateDeclaredExUnits(ledgerTx, consensusProfile.limits);
  }
  if (rejection !== null) {
    return rejection;
  }

  if (submittedTx === null) {
    throw new Error(
      "malformed native projection passed its native-script scan",
    );
  }

  // Every output the candidate keeps decoded above, so building it cannot
  // fail on transaction content; a throw here is a defect, not a verdict.
  return buildPhaseAValidatedTx({
    sourceKind: queuedTx.sourceKind ?? "normal",
    ledgerTx: submittedTx.ledgerTx,
    expectedNetworkId: config.expectedNetworkId,
    txCbor: submittedTx.txCbor,
    arrivalSeq: queuedTx.arrivalSeq,
    createdAt: queuedTx.createdAt,
    redeemerWitnessHash: submittedTx.commitments.redeemerWitnessHash,
    heldOutputFault,
  });
};

/**
 * Phase A over the bytes alone: every scan derives what it reads from
 * `queuedTx.txCbor`. `validatePhaseASingle` takes this path for forced
 * transactions and for normal ones that do not decode; for a normal one that
 * decodes it returns the same through `validatePhaseASingleDecoded`.
 */
export const validatePhaseASingleFromBytes = (
  queuedTx: QueuedTx,
  config: PhaseAConfig,
): PhaseAValidatedTx | RejectedTx => {
  const sourceKind = queuedTx.sourceKind ?? "normal";
  const forced = sourceKind === "forced";
  const itemRefusal = canonicalItemRefusal(
    queuedTx.txId,
    canonicalFieldOrderFault(queuedTx.txCbor, sourceKind),
    () => oversizedCanonicalOutputIndex(queuedTx.txCbor, sourceKind),
  );
  if (itemRefusal !== null) return itemRefusal;
  // The tx-order mint admits a forced transaction whose outputs or script
  // items may not decode. The machine reads an output at the ScriptSources
  // output scan and a script item at its turn in the Phase A native-script
  // scan, so each such fault waits for its phase: the decode stops before the
  // first faulty output, which Phase B refuses after input resolution, and
  // the projection before the first faulty script item, refused below after
  // the signatures and the native scripts before it.
  const heldOutputFault = forced
    ? (locateMidgardForcedTxOutputFault(queuedTx.txCbor) ?? undefined)
    : undefined;
  const heldOutputFaultIndex = heldOutputFault?.itemIndex;
  let submittedTx: MidgardSubmittedTx | null = null;
  let rawProjection: MidgardRawEnvelopePhaseAProjection | null = null;
  let heldScriptFault: MidgardForcedTxWitnessScriptFault | null = null;
  try {
    submittedTx = decodeMidgardSubmittedTxFromCanonicalCbor(
      queuedTx.txCbor,
      sourceKind,
      heldOutputFaultIndex,
    );
  } catch (e) {
    const code =
      e instanceof MidgardLedgerTxDecodeError && e.stage === "ledger"
        ? e.invalidOutput
          ? RejectCodes.InvalidOutput
          : RejectCodes.InvalidFieldType
        : RejectCodes.CborDeserialization;
    const outputIndex =
      e instanceof MidgardLedgerTxDecodeError
        ? e.invalidOutputIndex
        : undefined;
    // The envelope authenticates every earlier Phase A field while retaining
    // the malformed native payload for the machine's later native scan.
    const malformedNative =
      code === RejectCodes.InvalidFieldType
        ? projectMidgardMalformedNativeWitnessEnvelopeV1(
            queuedTx.txCbor,
            sourceKind,
            heldOutputFaultIndex,
          )
        : null;
    const scriptFault =
      forced && malformedNative?.malformedScriptIndex == null
        ? locateMidgardForcedTxWitnessScriptFault(queuedTx.txCbor)
        : null;
    if (malformedNative?.malformedScriptIndex != null) {
      rawProjection = malformedNative.projection;
    } else if (scriptFault !== null) {
      rawProjection = projectScriptPrefix(
        queuedTx.txCbor,
        heldOutputFaultIndex,
        scriptFault.itemIndex,
      );
      heldScriptFault = scriptFault;
    }
    if (rawProjection === null) {
      return reject(
        queuedTx.txId,
        scriptFault !== null ? RejectCodes.InvalidFieldType : code,
        codecErrorDetail(e),
        "canonicalDecode",
        scriptFault !== null
          ? scriptItemRejection(queuedTx.txId, scriptFault).subject
          : outputIndex !== undefined
            ? { arm: "OutputNonCanonical", index: BigInt(outputIndex) }
            : undefined,
      );
    }
  }

  return validatePhaseAAfterDecode(queuedTx, config, {
    submittedTx,
    rawProjection,
    heldScriptFault,
    heldOutputFault,
    // Normal admission retains the proof-fit bounds; Flat decoding is separate.
    consensusViolation: () =>
      !forced && rawProjection === null
        ? validateMidgardConsensusTxCbor(queuedTx.txCbor)
        : null,
  });
};

/**
 * Phase A for one queued transaction. A normal transaction is decoded once and
 * checked through `validatePhaseASingleDecoded`; one that does not decode, and
 * every forced transaction, takes `validatePhaseASingleFromBytes`, which
 * derives the refusal (code, detail and subject) from the bytes.
 */
export const validatePhaseASingle = (
  queuedTx: QueuedTx,
  config: PhaseAConfig,
): PhaseAValidatedTx | RejectedTx => {
  if ((queuedTx.sourceKind ?? "normal") === "normal") {
    let decoded:
      | ReturnType<typeof decodeMidgardSubmittedNativeTxFromCanonicalCbor>
      | undefined;
    try {
      decoded = decodeMidgardSubmittedNativeTxFromCanonicalCbor(
        queuedTx.txCbor,
      );
    } catch {
      // The bytes path names the refusal.
    }
    if (decoded !== undefined)
      return validatePhaseASingleDecoded(queuedTx, decoded, config);
  }
  return validatePhaseASingleFromBytes(queuedTx, config);
};

/**
 * Phase A for a normal transaction the caller has already decoded with
 * `decodeMidgardSubmittedNativeTxFromCanonicalCbor(queuedTx.txCbor)`. It
 * returns exactly what `validatePhaseASingleFromBytes(queuedTx, config)`
 * returns for those bytes, without decoding them again: the canonical item
 * scans read the decoded field preimages, which are the ones
 * `deriveMidgardTxFieldPreimages` derives from the same bytes, and the
 * consensus check reads the decoded tx.
 */
export const validatePhaseASingleDecoded = (
  queuedTx: QueuedTx,
  decoded: {
    readonly nativeTx: MidgardNativeTxFull;
    readonly submittedTx: MidgardSubmittedTx;
  },
  config: PhaseAConfig,
  options?: { readonly skipConsensusCheck?: boolean },
): PhaseAValidatedTx | RejectedTx => {
  if (queuedTx.sourceKind === "forced")
    throw new Error("validatePhaseASingleDecoded takes normal transactions");
  const { nativeTx, submittedTx } = decoded;
  const fieldPreimages = nativeTxFieldPreimages(nativeTx);
  const itemRefusal = canonicalItemRefusal(
    queuedTx.txId,
    canonicalFieldOrderFaultInPreimages(fieldPreimages),
    () => oversizedOutputIndexInPreimage(fieldPreimages[2]!),
  );
  if (itemRefusal !== null) return itemRefusal;
  return validatePhaseAAfterDecode(queuedTx, config, {
    submittedTx,
    rawProjection: null,
    heldScriptFault: null,
    heldOutputFault: undefined,
    consensusViolation: () => {
      if (options?.skipConsensusCheck === true) return null;
      const { ledgerTx } = submittedTx;
      const outputCbors = canonicalOutputCborsOf(ledgerTx);
      return validateMidgardConsensusTx(
        nativeTx,
        queuedTx.txCbor.length,
        outputCbors === undefined
          ? undefined
          : {
              spendInputCount: ledgerTx.spendInputs.length,
              referenceInputCount: ledgerTx.referenceInputs.length,
              outputs: ledgerTx.outputs.map((output, index) => ({
                byteLength: outputCbors[index]!.length,
                value: output.value,
              })),
              addressWitnessCount: ledgerTx.vkeyWitnesses.length,
              requiredSignerCount: ledgerTx.requiredSignerHashes.length,
              requiredObserverCount: ledgerTx.requiredObserverHashes.length,
              redeemerCount: ledgerTx.redeemers.length,
              scriptsValidated: true,
            },
      );
    },
  });
};

export const runPhaseAValidation = (
  queuedTxs: readonly QueuedTx[],
  config: PhaseAConfig,
): Effect.Effect<PhaseAResult, LedgerSignatureVerifierUnavailableError> =>
  Effect.gen(function* () {
    yield* awaitLedgerEd25519SignatureReady;
    const orderedResults = yield* Effect.forEach(
      queuedTxs,
      (queuedTx) => Effect.sync(() => validatePhaseASingle(queuedTx, config)),
      {
        concurrency: config.concurrency <= 0 ? "unbounded" : config.concurrency,
      },
    );

    const accepted: PhaseAValidatedTx[] = [];
    const rejected: RejectedTx[] = [];
    for (const item of orderedResults) {
      if ("ledgerTx" in item) {
        accepted.push(item);
      } else {
        rejected.push(item);
      }
    }

    return { accepted, rejected };
  });
