import {
  decodeMidgardAddressWitnessFieldPreimage,
  decodeMidgardFieldPreimage,
  decodeMidgardNativeByteListPreimage,
  decodeMidgardVersionedScript,
  ledgerEd25519SignatureReady,
  MIDGARD_POSIX_TIME_NONE,
  verifyMidgardNativeScript,
} from "@al-ft/midgard-core";
import { MidgardTxCodecError } from "@al-ft/midgard-core/codec";
import {
  committedWithdrawalKeyBytes,
  decodeAddressWitnessPreimage,
  INPUT_NO_IDX_VIOLATION_ID,
  INVALID_SIGNATURE_VIOLATION_ID,
  MIN_ADA_VIOLATION_ID,
  missingSignatureVkeyHash,
  NATIVE_SCRIPT_INVALID_VIOLATION_ID,
  verifyAddressWitness,
  WITHDRAWN_INPUT_VIOLATION_ID,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  MIDGARD_COINS_PER_UTXO_BYTE,
  outputMeetsMinAda,
} from "@al-ft/midgard-validation/value-accounting";

import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { detectInputSetUniquenessForcedReplay } from "../input-set-uniqueness/replay.js";
import {
  INPUT_SET_UNIQUENESS_VIOLATION_ID,
  scanInputSetUniqueness,
} from "../input-set-uniqueness/scan.js";
import { minAdaOutputFacts } from "../min-ada/scan.js";
import { decodeTransactionMaterial } from "../prepare-double-spend.resolve-double-spend-pair.js";
import { detectInputNoIdxViolationsFromTransactions } from "../prepare-input-no-idx.midgard-tx-output-from-canonical-cbor.js";
import { type CanonicalViolationDetection } from "./classification.js";
import { acceptedTransactionSubject, subjectOf } from "./detection-subject.js";

/** Complete positional scan of every committed address witness. */
export const detectInvalidSignatures = async (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> => {
  const transactions = await Promise.all(
    evidence.transactions.map(decodeTransactionMaterial),
  );
  await ledgerEd25519SignatureReady();
  return transactions.flatMap((transaction, transactionIndex) =>
    decodeAddressWitnessPreimage(
      transaction.nativeTx.witnessSet.addrTxWitsPreimageCbor,
    ).flatMap((witness, witnessIndex) =>
      verifyAddressWitness({ txId: transaction.nodeTxId, witness })
        ? []
        : [
            {
              ...acceptedTransactionSubject(transaction.nodeTxId),
              detectionId: `${INVALID_SIGNATURE_VIOLATION_ID}:${transactionIndex.toString()}:${witnessIndex.toString()}:${transaction.nodeTxId}:${witness.verification_key}`,
              headerHash: evidence.headerHash,
              violationId: INVALID_SIGNATURE_VIOLATION_ID,
              position: BigInt(transactionIndex),
              diagnostic: `transaction ${transaction.nodeTxId} carries invalid address witness ${witnessIndex.toString()} for verification key ${witness.verification_key}`,
            },
          ],
    ),
  );
};

/** The witness item's script, or undefined when the item does not decode. */
const decodedWitnessScript = (item: Uint8Array) => {
  try {
    return decodeMidgardVersionedScript(item);
  } catch (cause) {
    if (cause instanceof MidgardTxCodecError) return undefined;
    throw cause;
  }
};

/** Complete evaluation of every well-formed native witness in accepted txs. */
export const detectNativeScriptInvalid = async (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> => {
  const transactions = await Promise.all(
    evidence.transactions.map(decodeTransactionMaterial),
  );
  return transactions.flatMap((transaction, transactionIndex) => {
    if (transaction.nativeTxCompact.validity_code !== 0n) return [];
    const signers = new Set(
      decodeMidgardAddressWitnessFieldPreimage(
        transaction.nativeTx.witnessSet.addrTxWitsPreimageCbor,
      ).map((witness) =>
        missingSignatureVkeyHash(
          Buffer.from(witness.verificationKey).toString("hex"),
        ),
      ),
    );
    const start = transaction.nativeTx.body.validityIntervalStart;
    const end = transaction.nativeTx.body.validityIntervalEnd;
    return decodeMidgardFieldPreimage(
      transaction.nativeTx.witnessSet.scriptTxWitsPreimageCbor,
    ).flatMap((item, scriptIndex) => {
      const script = decodedWitnessScript(item);
      // An item that does not decode is witnessScriptDecoding's to prove.
      if (
        script === undefined ||
        script.language !== "NativeCardano" ||
        verifyMidgardNativeScript(script.nativeScript, {
          validityIntervalStart:
            start === MIDGARD_POSIX_TIME_NONE ? undefined : start,
          validityIntervalEnd:
            end === MIDGARD_POSIX_TIME_NONE ? undefined : end,
          witnessSigners: signers,
        })
      ) {
        return [];
      }
      return [
        {
          ...acceptedTransactionSubject(transaction.nodeTxId),
          detectionId: `${NATIVE_SCRIPT_INVALID_VIOLATION_ID}:${transaction.nodeTxId}:${scriptIndex.toString()}`,
          headerHash: evidence.headerHash,
          violationId: NATIVE_SCRIPT_INVALID_VIOLATION_ID,
          position: BigInt(transactionIndex),
          diagnostic: `accepted transaction ${transaction.nodeTxId} carries false native witness ${scriptIndex.toString()}`,
        },
      ];
    });
  });
};

/** Complete MIN-ADA-TX scan of every accepted transaction output. */
export const detectMinAda = async (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> => {
  const transactions = await Promise.all(
    evidence.transactions.map(decodeTransactionMaterial),
  );
  return transactions.flatMap((transaction, transactionIndex) => {
    if (transaction.nativeTxCompact.validity_code !== 0n) return [];
    return decodeMidgardFieldPreimage(
      transaction.nativeTx.body.outputsPreimageCbor,
    ).flatMap((output, outputIndex) => {
      const facts = minAdaOutputFacts(output);
      return facts !== null &&
        !outputMeetsMinAda(
          MIDGARD_COINS_PER_UTXO_BYTE,
          BigInt(facts.totalLength),
          facts.lovelace,
        )
        ? [
            {
              ...acceptedTransactionSubject(transaction.nodeTxId),
              detectionId: `${MIN_ADA_VIOLATION_ID}:tx:${transaction.nodeTxId}:${outputIndex.toString()}`,
              headerHash: evidence.headerHash,
              violationId: MIN_ADA_VIOLATION_ID,
              position: BigInt(transactionIndex),
              diagnostic: `accepted transaction ${transaction.nodeTxId} output ${outputIndex.toString()} is below the exact min-Ada floor`,
            },
          ]
        : [];
    });
  });
};

export const detectInputNoIdxViolations = async (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> =>
  (await detectInputNoIdxViolationsFromTransactions(evidence.transactions)).map(
    (detection) => ({
      ...acceptedTransactionSubject(detection.badTxId),
      detectionId: `${INPUT_NO_IDX_VIOLATION_ID}:${detection.badTxIndex.toString()}:${detection.badInputsIndex.toString()}:${detection.badTxId}:${detection.producingTxId}:${detection.badInputOutputIndex.toString()}:${detection.producingTxOutputCount.toString()}`,
      headerHash: evidence.headerHash,
      violationId: INPUT_NO_IDX_VIOLATION_ID,
      position: BigInt(detection.badTxIndex),
      diagnostic: `transaction ${detection.badTxId} input ${detection.badInputsIndex.toString()} names output ${detection.badInputOutputIndex.toString()} beyond same-block producer ${detection.producingTxId}'s ${detection.producingTxOutputCount.toString()} outputs`,
    }),
  );

export const detectInputSetUniqueness = async (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> => {
  const transactions = await Promise.all(
    evidence.transactions.map(decodeTransactionMaterial),
  );
  const accepted = transactions.flatMap((transaction, transactionIndex) => {
    if (transaction.nativeTxCompact.validity_code !== 0n) return [];
    const spendInputItemCbors = decodeMidgardNativeByteListPreimage(
      transaction.nativeTx.body.spendInputsPreimageCbor,
      `transaction ${transaction.nodeTxId} spend inputs`,
    ).map((item) => Buffer.from(item).toString("hex"));
    const referenceInputItemCbors = decodeMidgardNativeByteListPreimage(
      transaction.nativeTx.body.referenceInputsPreimageCbor,
      `transaction ${transaction.nodeTxId} reference inputs`,
    ).map((item) => Buffer.from(item).toString("hex"));
    const [claim] = scanInputSetUniqueness({
      spendInputItemCbors,
      referenceInputItemCbors,
    });
    if (claim === undefined) return [];
    const identity =
      claim.kind === "spendReferenceOverlap"
        ? `${claim.kind}:${claim.spendIndex.toString()}:${claim.referenceIndex.toString()}`
        : `${claim.kind}:${claim.firstIndex.toString()}:${claim.secondIndex.toString()}`;
    return [
      {
        ...acceptedTransactionSubject(transaction.nodeTxId),
        detectionId: `${INPUT_SET_UNIQUENESS_VIOLATION_ID}:${transactionIndex.toString()}:${transaction.nodeTxId}:${identity}`,
        headerHash: evidence.headerHash,
        violationId: INPUT_SET_UNIQUENESS_VIOLATION_ID,
        position: BigInt(transactionIndex),
        diagnostic: `accepted transaction ${transaction.nodeTxId} violates input-set uniqueness via ${identity}`,
      },
    ];
  });
  const forced = detectInputSetUniquenessForcedReplay(evidence).map(
    (detection) => ({
      ...subjectOf(detection),
      detectionId: detection.detectionId,
      headerHash: detection.headerHash,
      violationId: detection.violationId,
      position: detection.position,
      diagnostic: `forced transaction ${detection.transactionId} was rejected for DuplicateInput despite a complete authenticated strictly increasing input union`,
    }),
  );
  return [...accepted, ...forced];
};

/** Indexes valid withdrawal leaves by their `l2_outref` (`txId#outputIndex`). */
const indexValidWithdrawalsByOutRef = (
  withdrawals: CanonicalBlockEvidence["reconstruction"]["withdrawals"],
): ReadonlyMap<
  string,
  readonly {
    readonly withdrawal: CanonicalBlockEvidence["reconstruction"]["withdrawals"][number];
    readonly withdrawalIndex: number;
  }[]
> => {
  const byOutRef = new Map<
    string,
    {
      readonly withdrawal: CanonicalBlockEvidence["reconstruction"]["withdrawals"][number];
      readonly withdrawalIndex: number;
    }[]
  >();
  for (
    let withdrawalIndex = 0;
    withdrawalIndex < withdrawals.length;
    withdrawalIndex += 1
  ) {
    const withdrawal = withdrawals[withdrawalIndex]!;
    if (withdrawal.value.validity !== "WithdrawalIsValid") continue;
    const outRef = withdrawal.value.body.l2_outref;
    const key = `${outRef.transactionId}#${outRef.outputIndex.toString()}`;
    const bucket = byOutRef.get(key);
    if (bucket === undefined) {
      byOutRef.set(key, [{ withdrawal, withdrawalIndex }]);
    } else {
      bucket.push({ withdrawal, withdrawalIndex });
    }
  }
  return byOutRef;
};

export const detectWithdrawnTxInputs = async (
  evidence: CanonicalBlockEvidence,
  spec: {
    readonly field: "inputs" | "referenceInputs";
    readonly violationId: string;
    readonly inputLabel: string;
    readonly verb: string;
  },
): Promise<readonly CanonicalViolationDetection[]> => {
  const validWithdrawalsByOutRef = indexValidWithdrawalsByOutRef(
    evidence.reconstruction.withdrawals,
  );
  if (validWithdrawalsByOutRef.size === 0) return [];
  const transactions = await Promise.all(
    evidence.transactions.map(decodeTransactionMaterial),
  );
  const detections: CanonicalViolationDetection[] = [];
  for (
    let transactionIndex = 0;
    transactionIndex < transactions.length;
    transactionIndex += 1
  ) {
    const transaction = transactions[transactionIndex]!;
    if (transaction.nativeTxCompact.validity_code !== 0n) continue;
    const inputs = transaction[spec.field];
    for (let inputIndex = 0; inputIndex < inputs.length; inputIndex += 1) {
      const input = inputs[inputIndex]!;
      const matches = validWithdrawalsByOutRef.get(
        `${input.transactionId}#${input.outputIndex.toString()}`,
      );
      if (matches === undefined) continue;
      for (const { withdrawal, withdrawalIndex } of matches) {
        detections.push({
          ...acceptedTransactionSubject(transaction.nodeTxId),
          detectionId: `${spec.violationId}:${transactionIndex.toString()}:${inputIndex.toString()}:${withdrawalIndex.toString()}:${transaction.nodeTxId}:${committedWithdrawalKeyBytes(withdrawal.key)}`,
          headerHash: evidence.headerHash,
          violationId: spec.violationId,
          position: BigInt(transactionIndex),
          diagnostic: `accepted transaction ${transaction.nodeTxId} ${spec.inputLabel} ${inputIndex.toString()} ${spec.verb} the valid withdrawal leaf at ordinal ${withdrawalIndex.toString()}`,
        });
      }
    }
  }
  return detections;
};

/**
 * Complete same-block scan of every accepted spend input against every
 * authenticated withdrawal leaf. Both roots are reconstructed from the one
 * retained-DA payload before this detector runs.
 */
export const detectWithdrawnInputs = (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> =>
  detectWithdrawnTxInputs(evidence, {
    field: "inputs",
    violationId: WITHDRAWN_INPUT_VIOLATION_ID,
    inputLabel: "spend input",
    verb: "consumes",
  });
