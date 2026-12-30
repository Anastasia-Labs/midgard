import {
  decodeMidgardAddressBytes,
  decodeMidgardAddressWitnessItem,
  decodeMidgardFieldPreimage,
  MidgardTxCodecError,
  MidgardTxCodecErrorCodes,
  selectMidgardFieldCarriageTier,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
  PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
  PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION,
  type VerdictSubject,
  verdictSubjectIsCanonical,
} from "@al-ft/midgard-sdk/fraud-proof";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { claimedItem } from "../evidence/claimed-coordinate.js";
import { nativeScanFields } from "../evidence/scan-transaction.js";
import {
  type SignerWitnessScanEvidence,
  signerWitnessVerdictCloses,
} from "../signer-witness-scan/evidence.js";
import { scanSignerWitnesses } from "../signer-witness-scan/signer-witness-scan.js";

export const PROTECTED_OUTPUT_SIGNER_MISSING_CATEGORY =
  "protectedOutputSignerMissing" as const;
export const PROTECTED_OUTPUT_SIGNER_MISSING_ID = "0000002b" as const;
export const PROTECTED_OUTPUT_SIGNER_MAX_WITNESSES = 318;

const fail = (message: string): never => {
  throw new Error(`${PROTECTED_OUTPUT_SIGNER_MISSING_CATEGORY}: ${message}`);
};

export type ProtectedOutputSignerMissingFinding = Readonly<{
  subject: VerdictSubject;
  /** The claimed position, unbounded like the on-chain coordinate. */
  outputIndex: bigint;
}>;

/**
 * Which physical route step 02 takes. Canonical validation consults the
 * signer frontier only for a protected pub-key output at a position its
 * cursor visits (`protected_output_authorization`); every other coordinate
 * is authorized with no signer, so a forced rejection citing it is wrong
 * without any witness and step 02 writes the terminal verdict directly.
 */
export type ProtectedOutputSignerMissingRoute =
  | "witness_scan"
  | "unprotected_output"
  | "script_credential"
  | "coordinate_out_of_range";

export type ProtectedOutputSignerMissingEvidence =
  ProtectedOutputSignerMissingFinding &
    SignerWitnessScanEvidence &
    Readonly<{
      canonicalTransactionCborHex: string;
      route: ProtectedOutputSignerMissingRoute;
      /**
       * Absent only when the coordinate is negative or past the field-2
       * count.
       */
      outputCborHex?: string;
      outputCarriage: "Inline" | "RawUtxo" | "Certified";
      witnessCarriage: "Inline" | "RawUtxo" | "Certified";
    }>;

/** Narrows scan-route evidence to the fields the scan steps consume. */
export const requireProtectedOutputSignerScanEvidence = (
  evidence: ProtectedOutputSignerMissingEvidence,
): Readonly<{ outputCborHex: string; paymentCredentialHex: string }> => {
  if (
    evidence.route !== "witness_scan" ||
    evidence.outputCborHex === undefined ||
    evidence.paymentCredentialHex === undefined
  )
    return fail("evidence does not take the witness-scan route");
  return {
    outputCborHex: evidence.outputCborHex,
    paymentCredentialHex: evidence.paymentCredentialHex,
  };
};

const exactForcedOutputIndex = (subject: VerdictSubject): bigint => {
  const reason = subject.rejection_reason;
  if (
    reason === null ||
    typeof reason === "string" ||
    !("ProtectedOutputSignerMissing" in reason)
  ) {
    return fail("forced subject has the wrong typed rejection reason");
  }
  return reason.ProtectedOutputSignerMissing.output_index;
};

export const classifyProtectedOutputSignerMissingFinding = ({
  subject,
  outputIndex,
}: ProtectedOutputSignerMissingFinding): void => {
  if (!verdictSubjectIsCanonical(subject))
    return fail("subject is not canonical");
  // A negative coordinate names no output: only a forced rejection can cite
  // one, and step 02 answers it on the out-of-range route.
  if (
    typeof outputIndex !== "bigint" ||
    (outputIndex < 0n &&
      subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION)
  )
    return fail("output coordinate is invalid");
  if (subject.direction === PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION) {
    if (exactForcedOutputIndex(subject) !== outputIndex)
      return fail("reason output coordinate was substituted");
  } else if (
    subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE ||
    subject.rejection_reason !== null
  ) {
    return fail("subject polarity is invalid");
  }
};

/** O(1) prefix twin of Plutarch `pdecodeMidgardTxOutputAddressCbor`. */
export const decodeMidgardTxOutputAddressPrefix = (outputCbor: Uint8Array) => {
  if (
    outputCbor.length < 4 ||
    outputCbor[0]! < 0xa2 ||
    outputCbor[0]! > 0xa4 ||
    outputCbor[1] !== 0x00 ||
    outputCbor[2] !== 0x58
  ) {
    throw new MidgardTxCodecError(
      MidgardTxCodecErrorCodes.SchemaMismatch,
      `${PROTECTED_OUTPUT_SIGNER_MISSING_CATEGORY}: selected output does not carry a canonical address prefix`,
    );
  }
  const addrLen = outputCbor[3]!;
  if (4 + addrLen > outputCbor.length) {
    throw new MidgardTxCodecError(
      MidgardTxCodecErrorCodes.SchemaMismatch,
      `${PROTECTED_OUTPUT_SIGNER_MISSING_CATEGORY}: selected output address prefix is truncated`,
    );
  }
  return decodeMidgardAddressBytes(outputCbor.subarray(4, 4 + addrLen));
};

// Step 02 scans witnesses only for protected outputs with a key credential.
// A forced rejection can contradict any of the three direct routes.
const classifyRoute = (outputCbor: Uint8Array | undefined) => {
  if (outputCbor === undefined)
    return {
      route: "coordinate_out_of_range",
      reason: "output coordinate is out of range",
    } as const;
  const address = decodeMidgardTxOutputAddressPrefix(outputCbor);
  if (!address.protected)
    return {
      route: "unprotected_output",
      reason: "selected output is not protected",
    } as const;
  if (address.paymentCredential.kind !== "PubKey")
    return {
      route: "script_credential",
      reason: "selected protected output does not use a key credential",
    } as const;
  return {
    route: "witness_scan",
    paymentCredentialHex: address.paymentCredential.hash.toString("hex"),
  } as const;
};

type SignerInput = ProtectedOutputSignerMissingFinding & {
  readonly canonicalTransactionCbor: Uint8Array;
};

type OpenedTransaction = Readonly<{
  material: ReturnType<
    typeof deriveMidgardForcedTxFaultEvidenceMaterial | typeof nativeScanFields
  >;
  outputItems: readonly Buffer[];
}>;

/** `opened` is the transaction a scan over all its outputs already holds. */
const inspectSigner = (
  { subject, outputIndex, canonicalTransactionCbor }: SignerInput,
  opened?: OpenedTransaction,
): ProtectedOutputSignerMissingEvidence | string => {
  classifyProtectedOutputSignerMissingFinding({ subject, outputIndex });
  const material =
    opened?.material ??
    (subject.source_kind === 1n
      ? deriveMidgardForcedTxFaultEvidenceMaterial
      : nativeScanFields)(canonicalTransactionCbor);
  if (material.transactionId.toString("hex") !== subject.transaction_id)
    return fail("transaction identity was substituted");
  const outputItems =
    opened?.outputItems ??
    decodeMidgardFieldPreimage(material.fieldPreimages[2]!);
  const outputCbor = claimedItem(outputItems, outputIndex);
  const decision = classifyRoute(outputCbor);
  if (
    decision.route !== "witness_scan" &&
    subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION
  )
    return decision.reason;
  const witnessItems = decodeMidgardFieldPreimage(material.fieldPreimages[7]!);
  if (witnessItems.length > PROTECTED_OUTPUT_SIGNER_MAX_WITNESSES)
    return fail("address-witness frontier exceeds the canonical maximum");
  const scan =
    decision.route === "witness_scan"
      ? scanSignerWitnesses({
          transactionId: subject.transaction_id,
          witnesses: witnessItems.map(decodeMidgardAddressWitnessItem),
          paymentCredentialHex: decision.paymentCredentialHex,
        })
      : { signerPresent: false, checkpoints: Object.freeze([]) };
  const verdict = {
    subject,
    signerRequired: decision.route === "witness_scan",
    signerPresent: scan.signerPresent,
  };
  if (!signerWitnessVerdictCloses(verdict))
    return "authenticated signer state agrees with the operator verdict";
  return Object.freeze({
    ...verdict,
    outputIndex,
    route: decision.route,
    ...(decision.route === "witness_scan"
      ? { paymentCredentialHex: decision.paymentCredentialHex }
      : {}),
    checkpoints: scan.checkpoints,
    canonicalTransactionCborHex: Buffer.from(canonicalTransactionCbor).toString(
      "hex",
    ),
    ...(outputCbor === undefined
      ? {}
      : { outputCborHex: Buffer.from(outputCbor).toString("hex") }),
    witnessSetHashHex: Buffer.from(
      material.compact.transactionWitnessSetHash,
    ).toString("hex"),
    addressWitnessFieldPreimageHex: material.fieldPreimages[7]!.toString("hex"),
    outputCarriage: selectMidgardFieldCarriageTier(
      material.fieldPreimages[2]!.length,
    ),
    witnessCarriage: selectMidgardFieldCarriageTier(
      material.fieldPreimages[7]!.length,
    ),
  });
};

export const prepareProtectedOutputSignerMissingEvidence = (
  input: SignerInput,
): ProtectedOutputSignerMissingEvidence => {
  const result = inspectSigner(input);
  return typeof result === "string" ? fail(result) : result;
};

/** Exhaustive accepted plus exact forced-reason replay over authenticated DA. */
export const detectProtectedOutputSignerMissingCompleteReplay = (
  block: CanonicalBlockEvidence,
): readonly ProtectedOutputSignerMissingEvidence[] => {
  const detections: ProtectedOutputSignerMissingEvidence[] = [];
  const inspect = (
    subject: VerdictSubject,
    transaction: Uint8Array,
    outputIndex: bigint,
    opened?: OpenedTransaction,
  ): void => {
    let result: ProtectedOutputSignerMissingEvidence | string;
    try {
      result = inspectSigner(
        { subject, outputIndex, canonicalTransactionCbor: transaction },
        opened,
      );
    } catch (error) {
      if (error instanceof MidgardTxCodecError) return;
      throw error;
    }
    if (typeof result !== "string") detections.push(result);
  };
  block.transactions.forEach((transaction) => {
    try {
      const material = nativeScanFields(transaction);
      const subject = acceptedVerdictSubject(
        material.transactionId.toString("hex"),
      );
      const outputItems = decodeMidgardFieldPreimage(
        material.fieldPreimages[2]!,
      );
      outputItems.forEach((_output, outputIndex) =>
        inspect(subject, material.bytes, BigInt(outputIndex), {
          material,
          outputItems,
        }),
      );
    } catch (error) {
      if (error instanceof MidgardTxCodecError) return;
      throw error;
    }
  });
  block.reconstruction.forcedTransactions.forEach((forced) => {
    try {
      if (forced.value.verdict === "ForcedTxValid") {
        const material = deriveMidgardForcedTxFaultEvidenceMaterial(
          forced.fullTransactionCbor,
        );
        const subject = forcedVerdictSubject({
          transactionId: forced.value.tx_id,
          sourceKey: forced.key,
          rejectionReason: null,
        });
        const outputItems = decodeMidgardFieldPreimage(
          material.fieldPreimages[2]!,
        );
        outputItems.forEach((_output, outputIndex) =>
          inspect(subject, forced.fullTransactionCbor, BigInt(outputIndex), {
            material,
            outputItems,
          }),
        );
        return;
      }
      const reason = forced.value.verdict.ForcedTxInvalid.reason;
      if (
        typeof reason === "string" ||
        !("ProtectedOutputSignerMissing" in reason)
      )
        return;
      inspect(
        forcedVerdictSubject({
          transactionId: forced.value.tx_id,
          sourceKey: forced.key,
          rejectionReason: reason,
        }),
        forced.fullTransactionCbor,
        reason.ProtectedOutputSignerMissing.output_index,
      );
    } catch (error) {
      if (error instanceof MidgardTxCodecError) return;
      throw error;
    }
  });
  return Object.freeze(detections);
};
