/**
 * The checks every transaction passes before admission, whoever sent
 * it: a user through `/submit` or another operator through `/peer/txs`. Both
 * routes run exactly these. Phase A runs here, once per tx: its candidate
 * travels with the admitted bytes, inside the tx's commit material, and the
 * tx-queue processor judges it against this node's own ledger.
 */
import { LedgerSignatureVerifierUnavailableError } from "@al-ft/midgard-core";
import { computeMidgardNativeTxFullHashFromCanonicalCbor } from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { validateMidgardConsensusTx } from "@al-ft/midgard-core/consensus-validation";
import { LedgerColumns } from "@al-ft/midgard-validation/ledger";
import { validatePhaseASingleDecoded } from "@al-ft/midgard-validation/phase-a";
import {
  type PhaseAValidatedTx,
  RejectCodes,
} from "@al-ft/midgard-validation/types";
import type { SlotConfig } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { canonicalSlotConfigForLucid } from "../../lucid-time.js";
import {
  deriveCommitMaterial,
  encodeCommitMaterial,
} from "../../mpf/commit-material.js";
import { NodeConfig } from "../../services/index.js";
import { wallSlotAt } from "../../services/l1-ledger-tip.js";
import { Lucid } from "../../services/lucid.js";
import { publicSubmissionDiagnostic } from "../listen-public-error-presentation.js";
import {
  decodeSubmitTxCanonicalCbor,
  validateSubmitTxCanonicalCbor,
} from "../listen-utils.js";

/**
 * Everything later stages need about a checked tx, so none of them decodes it
 * again. Plain data, so it can cross a worker boundary.
 */
export type CheckedSubmittedTx = {
  readonly txId: Buffer;
  readonly txIdHex: string;
  /** The submitted canonical bytes; the check does not re-encode them. */
  readonly txCanonicalCbor: Buffer;
  /** `computeMidgardNativeTxFullHashFromCanonicalCbor` of those bytes. */
  readonly txFullHash: Buffer;
  /** The §5.3 outref items (hex) the tx spends, in field order. */
  readonly spentOutRefs: readonly string[];
  /** The §5.3 outref items (hex) of the outputs the tx produces. */
  readonly producedOutRefs: readonly string[];
  readonly fee: bigint;
  readonly byteLength: number;
  readonly source: "native";
  /** The tx's commit material (`encodeCommitMaterial`), which holds its
   * Phase A candidate. */
  readonly material: Buffer;
};

export type SubmittedTxCheck =
  | {
      readonly ok: true;
      readonly normalized: CheckedSubmittedTx;
    }
  | {
      readonly ok: false;
      /** 503 only while the signature verifier cannot answer: retry. */
      readonly status: 400 | 413 | 503;
      readonly body: Readonly<Record<string, unknown>>;
      /** What the node logs about the refusal. */
      readonly log: readonly string[];
    };

/**
 * The node settings the stateless checks read. Plain data, so it
 * can cross a worker boundary with the bytes.
 */
export type SubmittedTxRules = {
  /** The body network id Phase A expects. */
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  /** The L1 slot mapping a tx's validity interval is read in. */
  readonly slotConfig: SlotConfig;
};

/**
 * How long past its validity end a tx must be, by this node's wall clock,
 * before ingress refuses it. It covers a node clock running ahead and the
 * tx-queue processor's L1 slot, which trails wall time by the age of the
 * last tip it saw: a tx inside the margin is admitted and Phase B rules on it.
 */
export const SUBMIT_EXPIRY_CLOCK_MARGIN_MS = 60_000;

/** The rules from this node's config and L1 slot mapping. */
export const submittedTxRules = Effect.gen(function* () {
  const nodeConfig = yield* NodeConfig;
  const lucid = yield* Lucid;
  return {
    expectedNetworkId: nodeConfig.NETWORK === "Mainnet" ? 1n : 0n,
    minFeeA: nodeConfig.MIN_FEE_A,
    minFeeB: nodeConfig.MIN_FEE_B,
    slotConfig: canonicalSlotConfigForLucid(lucid.api),
  } satisfies SubmittedTxRules;
});

/**
 * Phase A, then expiry. Phase A runs on the check's own decode of the bytes
 * and returns what `validatePhaseASingle` returns for them; every Phase A
 * rejection is refused with its code. The candidate when the tx passes.
 */
const statelessRefusal = (
  decoded: Parameters<typeof validatePhaseASingleDecoded>[1],
  rules: SubmittedTxRules,
  nowMs: number,
): Extract<SubmittedTxCheck, { ok: false }> | PhaseAValidatedTx => {
  const { txCbor, ledgerTx } = decoded.submittedTx;
  let verdict: ReturnType<typeof validatePhaseASingleDecoded>;
  try {
    verdict = validatePhaseASingleDecoded(
      {
        txId: ledgerTx.txId,
        txCbor,
        arrivalSeq: 0n,
        createdAt: new Date(nowMs),
      },
      decoded,
      {
        expectedNetworkId: rules.expectedNetworkId,
        minFeeA: rules.minFeeA,
        minFeeB: rules.minFeeB,
        concurrency: 1,
      },
      // `checkSubmittedTransaction` ran it on this decode just before.
      { skipConsensusCheck: true },
    );
  } catch (cause) {
    if (!(cause instanceof LedgerSignatureVerifierUnavailableError))
      throw cause;
    // A local fault, not a verdict on the tx: the sender retries.
    return {
      ok: false,
      status: 503,
      body: { error: "Signature verification is unavailable" },
      log: [cause.message],
    };
  }
  if ("code" in verdict)
    return {
      ok: false,
      status: 400,
      body:
        verdict.detail === null
          ? { error: verdict.code }
          : { error: verdict.code, detail: verdict.detail },
      log: [],
    };
  // Phase B's expiry check, judged early on the wall clock less the margin.
  const pastSlot = wallSlotAt(
    rules.slotConfig,
    nowMs - SUBMIT_EXPIRY_CLOCK_MARGIN_MS,
  );
  const { validityIntervalEnd } = ledgerTx;
  if (
    validityIntervalEnd !== undefined &&
    BigInt(pastSlot) >= validityIntervalEnd
  )
    return {
      ok: false,
      status: 400,
      body: {
        error: RejectCodes.ValidityIntervalMismatch,
        detail: `${pastSlot.toString()} >= ${validityIntervalEnd.toString()}`,
      },
      log: [],
    };
  return verdict;
};

/**
 * Size, canonical form, native normalization, the consensus profile, then
 * the stateless validation checks (`statelessRefusal`). A pure function of
 * the bytes, the rules and the clock.
 */
export const checkSubmittedTransaction = (
  transactionBytes: Uint8Array,
  maxSubmitTxCborBytes: number,
  rules: SubmittedTxRules,
  nowMs: number,
): SubmittedTxCheck => {
  const validation = validateSubmitTxCanonicalCbor(
    transactionBytes,
    Math.min(
      maxSubmitTxCborBytes,
      MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
    ),
  );
  if (!validation.ok)
    return {
      ok: false,
      status: validation.status,
      body: {
        error: publicSubmissionDiagnostic(
          validation.error,
          "E_INVALID_CANONICAL_TX",
        ),
      },
      log: [`Submit rejected: ${validation.error}`],
    };
  const decoded = decodeSubmitTxCanonicalCbor(validation.txCanonicalCbor);
  if (!decoded.ok)
    return {
      ok: false,
      status: 400,
      body: {
        error: publicSubmissionDiagnostic(decoded.error, "E_INVALID_NATIVE_TX"),
      },
      log: [decoded.error, decoded.detail],
    };
  // The consensus check runs on the decode the envelope was built from; its
  // `…Cbor` wrapper would decode the same bytes a second time.
  const proofViolation = validateMidgardConsensusTx(
    decoded.nativeTx,
    validation.byteLength,
    {
      outputs: decoded.submittedTx.ledgerTx.outputs,
      outputCbors: decoded.submittedTx.outputCbors,
      scriptsValidated: true,
    },
  );
  if (proofViolation !== null)
    return {
      ok: false,
      status: 400,
      body: {
        error: proofViolation.code,
        feature: proofViolation.featureId,
        detail: proofViolation.detail,
      },
      log: [],
    };
  const candidate = statelessRefusal(decoded, rules, nowMs);
  if ("ok" in candidate) return candidate;
  const { ledgerTx, txCbor } = decoded.submittedTx;
  return {
    ok: true,
    normalized: {
      txId: ledgerTx.txId,
      txIdHex: ledgerTx.txId.toString("hex"),
      txCanonicalCbor: txCbor,
      txFullHash: computeMidgardNativeTxFullHashFromCanonicalCbor(txCbor),
      spentOutRefs: candidate.graph.spentOutRefHexes,
      producedOutRefs: candidate.graph.produced.map((entry) =>
        entry[LedgerColumns.OUTREF].toString("hex"),
      ),
      fee: ledgerTx.fee,
      byteLength: validation.byteLength,
      source: "native",
      material: encodeCommitMaterial(
        deriveCommitMaterial(candidate, decoded.nativeTx),
      ),
    },
  };
};
